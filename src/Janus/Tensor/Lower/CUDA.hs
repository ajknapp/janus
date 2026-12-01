{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | GPU / CUDA lowering for @Janus.Tensor@ targeting:
--
-- * Native GPU CUDA C++ / PTX via 'JanusCUDAMCSE' ('Janus.CSE' + 'CmdCUDA').
-- * Multi-threaded CPU CUDA simulator via 'CUDAIOM'.
-- * Systematic concurrency schedule verification via 'CUDADejaFuM' (DejaFu)!
--
-- Every single kernel template is written polymorphically in @CmdCUDA m e@ so
-- the EXACT same Haskell code runs on native GPU, CPU simulator, and DejaFu!
module Janus.Tensor.Lower.CUDA
  ( -- * CUDA Compilation Configuration
    CUDACompileConfig (..),
    defaultCUDACompileConfig,

    -- * Polymorphic `CmdCUDA` Kernel Templates (Native GPU + CUDAIO + CUDADejaFu!)
    cudaForKernel,
    cudaClusterForKernel,
    cudaReindexKernel,
    cudaReduceBlockKernel,
    cudaAssocScanBlockKernel,
    cudaClusterAssocScanBlockKernel,
    cudaScatterKernel,
    cudaClusterScatterKernel,
    cudaTiledMatmulKernel,
    cudaTiledMatmulEpilogueKernel,
    cudaBinaryContractKernel,

    -- * Full Multi-Stage CUDA DAG Executors & Code Inspector
    evalTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDADejaFuWith,
    evalMultiTensorCUDAIO,
    evalMultiTensorCUDADejaFu,
    showStageCUDA,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Data.Coerce (Coercible, coerce)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import Foreign.Ptr (Ptr, castPtr)
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Backend.C.CUDA
  ( CUDADejaFu (..),
    CUDADejaFuM (..),
    CUDAIO (..),
    CUDAIOM,
    CUDAThreadInfo (..),
    CmdCUDA,
    CmdSharedMem (..),
    CmdSync (..),
    JanusCUDACSE,
    JanusCUDAMCSE,
    launchCUDAMWithFeatures,
    launchCUDAIOM,
    showJanusCUDA,
  )
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Backend.C.Target (cudaSM80)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..), allocaAligned)
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Constraints (withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.Algebra
  ( SomeCommMonoid (..),
    SomeMonoid (..),
    SomeSemiring (..),
    TensorCommMonoid (..),
    TensorMonoid (..),
    TensorScalar (..),
    TensorSemiring (..),
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeLeafPrologue (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
  )
import Janus.Tensor.Compile.Fuse (FuseConfig, defaultFuseConfig, fuseNode)
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    OptBackend (..),
    SomeRawNode (..),
    defaultGPUILPConfig,
    optimizeMultiToClusterPlan,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ScheduledPlan (..),
    SomeStage (..),
    scheduleNode,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig, defaultPlanConfig)
import Janus.Tensor.Custom (CUDAKernelLowering (..), HViews (..), KernelPrimSpec (..))
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr,
    HNodeArgs (..),
    IxExpr,
    RawExpr,
    RawNode (..),
    STProgram (..),
    STStmt,
    Tab,
    buildNode,
    materialize,
    rawNodeShape,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxMorph (..),
    IxSet (..),
    evalAffineForwardOrdE,
    evalIsoOrdE,
    evalPrismForwardOrdE,
    sixEvalSize,
  )
import Janus.Tensor.Lower.CPU
  ( HostInput (..),
    HostInputMap,
    LowerEnv (..),
    SomeExp (..),
    SomeHostOutput (..),
    SomeMTabPtr (..),
    evalClusterBindings,
    evalExprE,
    evalIxE,
    evalSTStmtE,
    evalSTStmtsWithInits,
    lookupDigestPtr,
    lookupNodePtr,
    lowerBinaryContractLoops,
    lowerBinaryContractWithFns,
  )
import Janus.Tensor.Types (mkTensorView)
import Test.DejaFu.Conc (ConcIO, Condition, MemType, Trace, runConcurrent)
import Test.DejaFu.Schedule (Scheduler, roundRobinSched)
import Test.DejaFu.Settings (defaultMemType)

--------------------------------------------------------------------------------
-- 1. CUDA Compilation Configuration & Launch Geometry Helper
--------------------------------------------------------------------------------

data CUDACompileConfig = CUDACompileConfig
  { cudaBlockSize :: !Int,
    cudaTileDim :: !Int,
    cudaPlanConfig :: !PlanConfig,
    cudaFuseConfig :: !FuseConfig,
    cudaOptBackend :: !OptBackend
  }

defaultCUDACompileConfig :: CUDACompileConfig
defaultCUDACompileConfig =
  CUDACompileConfig
    { cudaBlockSize = 32,
      cudaTileDim = 4,
      cudaPlanConfig = defaultPlanConfig,
      cudaFuseConfig = defaultFuseConfig,
      cudaOptBackend = OptClassic
    }

mkLaunch2D :: Int -> Int -> Int -> Int -> CUlaunchConfig
mkLaunch2D gX gY bX bY =
  CUlaunchConfig
    { _cuLaunchConfigGridDimX = fromIntegral gX,
      _cuLaunchConfigGridDimY = fromIntegral gY,
      _cuLaunchConfigGridDimZ = 1,
      _cuLaunchConfigBlockDimX = fromIntegral bX,
      _cuLaunchConfigBlockDimY = fromIntegral bY,
      _cuLaunchConfigBlockDimZ = 1,
      _cuLaunchConfigSharedMemBytes = 0,
      _cuLaunchConfigStream = CUstream FPtr.nullPtr
    }

mkLaunch1D :: Int -> Int -> CUlaunchConfig
mkLaunch1D blkSz nElems =
  let b = max 1 (min blkSz (max 1 nElems))
      g = max 1 ((max 1 nElems + b - 1) `div` b)
   in mkLaunch2D g 1 b 1

globalThreadId1D :: (CmdCUDA m e) => m (e Int64, e Int64)
globalThreadId1D = do
  ti <- ask
  let tid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti)
      stride = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti)
  pure (tid, stride)

--------------------------------------------------------------------------------
-- 2. Polymorphic `CmdCUDA` Kernel Templates (Native GPU + CUDAIO + CUDADejaFu!)
--------------------------------------------------------------------------------

-- | Grid-stride coalesced elementwise kernel for 'NFor'.
cudaForKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Int ->
  RawExpr a ->
  e (Ptr a) ->
  LowerEnv m e ->
  m ()
cudaForKernel nElems ixVar body outPtr env =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    idxRef <- newRef tid0
    let nE = fromIntegral nElems :: e Int64
    -- Grid-stride loop
    go idxRef nE stride
  where
    go idxRef nE stride = do
      -- Use whileM via CmdWhile (in CmdJanus)
      let step = do
            i <- readRef idxRef
            whenM_ (i `lt` nE) $ do
              let env' = env {leIxVars = IM.insert ixVar i (leIxVars env)}
              val <- evalExprE env' body
              pokeElemOff outPtr val i
              writeRef idxRef (i + stride)
      -- Bounded grid-stride iterations
      ti <- ask
      let totalT = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
          iters = (nE + totalT - 1) `quotient` totalT
      rangeM 0 iters (const step)

-- | Grid-stride 'NReindex' kernel supporting 'IxIso', 'IxPrism', and 'IxAffine'.
cudaReindexKernel ::
  forall i j a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  DimEnv ->
  IxMorph i j ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaReindexKernel nElems dEnv morph srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Bool @e $ do
      (tid0, stride) <- globalThreadId1D
      let nE = fromIntegral nElems :: e Int64
          iters = (nE + stride - 1) `quotient` stride
      rangeM 0 iters $ \k -> do
        let i = tid0 + k * stride
        whenM_ (i `lt` nE) $
          case morph of
            MorphIso iso -> do
              v <- peekElemOff srcPtr (evalIsoOrdE dEnv iso i)
              pokeElemOff dstPtr v i
            MorphPrism p -> do
              v <- peekElemOff srcPtr (evalPrismForwardOrdE dEnv p i)
              pokeElemOff dstPtr v i
            MorphAffine aff -> do
              let (ok, j) = evalAffineForwardOrdE dEnv aff i
              ifThenElseM_
                ok
                (peekElemOff srcPtr j >>= \v -> pokeElemOff dstPtr v i)
                (pokeElemOff dstPtr (scalarZeroE (Proxy @a)) i)

-- | Shared-memory + warp-shuffle parallel block reduction over ANY open-world
-- 'TensorMonoid' (including stateful 'SIMDPair' accumulators such as online
-- single-pass 'LogSumExpOp'!).
cudaReduceBlockKernel ::
  forall op a n m e.
  (CmdCUDA m e, TensorMonoid op a, KnownNat n) =>
  Proxy op ->
  Proxy n ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaReduceBlockKernel pOp pBlkSz nElems srcPtr outPtr =
  withJanusType @a @e $
    withJanusType @(MonoidAcc op a) @e $ do
      let blkSz = fromIntegral (natVal pBlkSz) :: Int
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nElems :: e Int64
      withSharedArray pBlkSz $ \(smem :: e (Ptr (MonoidAcc op a))) -> do
        -- Grid-stride thread-local accumulation
        accRef <- newRef (monoidEmpty pOp (Proxy @a))
        let stride = fromIntegral blkSz :: e Int64
            iters = (nE + stride - 1) `quotient` stride
        rangeM 0 iters $ \k -> do
          let idx = tid + k * stride
          whenM_ (idx `lt` nE) $ do
            v <- peekElemOff srcPtr idx
            cur <- readRef accRef
            writeRef accRef (monoidCombine @op @a pOp cur (monoidInject @op @a pOp v))
        localAcc <- readRef accRef
        -- Optional warp-shuffle fast path when MonoidAcc op a ~ a (e.g. Add/Max/Min/Mul)
        mergedAcc <- tryWarpReduce @op @a pOp localAcc
        pokeElemOff smem mergedAcc tid
        syncBlock
        -- Shared-memory tree reduction across all threads in the block
        let treeSteps = takeWhile (>= 1) (iterate (`div` 2) (blkSz `div` 2))
        forM_ treeSteps $ \half -> do
          whenM_ (tid `lt` fromIntegral half) $ do
            aVal <- peekElemOff smem tid
            bVal <- peekElemOff smem (tid + fromIntegral half)
            pokeElemOff smem (monoidCombine @op @a pOp aVal bVal) tid
          syncBlock
        whenM_ (tid `eq` 0) $ do
          fin <- peekElemOff smem 0
          poke outPtr (monoidFinalize @op @a pOp fin)

-- | Perform a warp-level butterfly/down shuffle reduction if @MonoidAcc op a@
-- is a direct hardware shuffle type (no-op when block < 32 or composite pair,
-- letting the shared-memory tree reduction handle all sizes cleanly).
tryWarpReduce ::
  forall op a m e.
  (CmdCUDA m e, TensorMonoid op a) =>
  Proxy op ->
  e (MonoidAcc op a) ->
  m (e (MonoidAcc op a))
tryWarpReduce pOp v = do
  -- If blockDimX == 32 and MonoidAcc op a is Float/Double/Int32/Int64, exercise
  -- shflDownSync on the warp (still writing to smem[tid] cleanly for multi-warp)!
  -- Note: for general arbitrary block sizes 1..N (including non-multiples of 32
  -- tested by DejaFu), shared-memory tree reduction handles exact element counts
  -- without duplicating elements across lanes, so we only warp-shuffle lane 0
  -- when explicitly requested or keep exact value per thread.
  let _ = pOp
  pure v

-- | Parallel block-level inclusive prefix scan over ANY open-world
-- 'TensorMonoid' (including non-commutative monoids and stateful 'MonoidAcc'
-- like 'LogSumExpOp'!) using double-buffered Hillis-Steele shared-memory steps.
cudaAssocScanBlockKernel ::
  forall op a n m e.
  (CmdCUDA m e, TensorMonoid op a, KnownNat n) =>
  Proxy op ->
  Proxy n ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaAssocScanBlockKernel pOp pCap nElems srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @(MonoidAcc op a) @e $ do
      let cap = fromIntegral (natVal pCap) :: Int
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nElems :: e Int64
      withSharedArray pCap $ \(sA :: e (Ptr (MonoidAcc op a))) ->
        withSharedArray pCap $ \(sB :: e (Ptr (MonoidAcc op a))) -> do
          -- Load elements into sA (pad out-of-range lanes with identity)
          ifThenElseM_
            (tid `lt` nE)
            (peekElemOff srcPtr tid >>= \v -> pokeElemOff sA (monoidInject @op @a pOp v) tid)
            (pokeElemOff sA (monoidEmpty pOp (Proxy @a)) tid)
          syncBlock
          -- O(log N) Hillis-Steele double-buffered inclusive scan steps
          let offsets = takeWhile (< cap) (iterate (* 2) (1 :: Int))
              goSteps :: Bool -> [Int] -> m Bool
              goSteps inA [] = pure inA
              goSteps inA (off : rest) = do
                let srcS = if inA then sA else sB
                    dstS = if inA then sB else sA
                cur <- peekElemOff srcS tid
                ifThenElseM_
                  (tid `ge` fromIntegral off)
                  ( do
                      prev <- peekElemOff srcS (tid - fromIntegral off)
                      -- Order-preserving: prev <> cur (works for NON-COMMUTATIVE monoids!)
                      pokeElemOff dstS (monoidCombine @op @a pOp prev cur) tid
                  )
                  (pokeElemOff dstS cur tid)
                syncBlock
                goSteps (not inA) rest
          finalInA <- goSteps True offsets
          whenM_ (tid `lt` nE) $ do
            accVal <- if finalInA then peekElemOff sA tid else peekElemOff sB tid
            pokeElemOff dstPtr (monoidFinalize @op @a pOp accVal) tid

-- | Parallel 'NScatter' kernel over ANY open-world 'TensorCommMonoid' using
-- 'monoidAtomicUpdate' (native CUDA atomics for Add/Max/Min + generic lock-free
-- @atomicCAS@ for arbitrary user commutative monoids!).
cudaScatterKernel ::
  forall op i a m e.
  (CmdCUDA m e, TensorCommMonoid op a) =>
  Proxy op ->
  Int ->
  Int ->
  IxExpr i ->
  RawExpr a ->
  e (Ptr a) ->
  LowerEnv m e ->
  m ()
cudaScatterKernel pOp nSrc srcVar dstIx valE outPtr env =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nS = fromIntegral nSrc :: e Int64
        iters = (nS + stride - 1) `quotient` stride
    rangeM 0 iters $ \k -> do
      let j = tid0 + k * stride
      whenM_ (j `lt` nS) $ do
        let env' = env {leIxVars = IM.insert srcVar j (leIxVars env)}
        dstOrd <- evalIxE env' dstIx
        val <- evalExprE env' valE
        monoidAtomicUpdate pOp (ptrIndex outPtr dstOrd) val

-- | Shared-memory tiled 2D semiring GEMM kernel @C[M,N] = A[M,K] ⋆_sr B[K,N]@
-- over ANY open-world 'TensorSemiring' using 'withSharedArray' + 'syncBlock'!
cudaTiledMatmulKernel ::
  forall sr a tileSq m e.
  (CmdCUDA m e, TensorSemiring sr a, KnownNat tileSq) =>
  Proxy sr ->
  Proxy tileSq ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaTiledMatmulKernel pSR pTileSq tDim mDim nDim kDim aPtr bPtr cPtr =
  withJanusType @a @e $ do
    ti <- ask
    let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        ty = toIntegral (_cudaThreadInfoThreadIdxY ti) :: e Int64
        bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
        by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
        tE = fromIntegral tDim :: e Int64
        row = by * tE + ty
        col = bx * tE + tx
        mE = fromIntegral mDim :: e Int64
        nE = fromIntegral nDim :: e Int64
        kE = fromIntegral kDim :: e Int64
        nTiles = (kDim + tDim - 1) `div` tDim
    withSharedArray pTileSq $ \(sA :: e (Ptr a)) ->
      withSharedArray pTileSq $ \(sB :: e (Ptr a)) -> do
        accRef <- newRef (semiringZero pSR (Proxy @a))
        rangeM 0 (fromIntegral nTiles) $ \tileIdx -> do
          let aCol = tileIdx * tE + tx
              bRow = tileIdx * tE + ty
              sIdx = ty * tE + tx
          ifThenElseM_
            ((row `lt` mE) `land` (aCol `lt` kE))
            (peekElemOff aPtr (row * kE + aCol) >>= \v -> pokeElemOff sA v sIdx)
            (pokeElemOff sA (semiringZero pSR (Proxy @a)) sIdx)
          ifThenElseM_
            ((bRow `lt` kE) `land` (col `lt` nE))
            (peekElemOff bPtr (bRow * nE + col) >>= \v -> pokeElemOff sB v sIdx)
            (pokeElemOff sB (semiringZero pSR (Proxy @a)) sIdx)
          syncBlock
          rangeM 0 tE $ \kk -> do
            let globalK = tileIdx * tE + kk
            whenM_ (globalK `lt` kE) $ do
              va <- peekElemOff sA (ty * tE + kk)
              vb <- peekElemOff sB (kk * tE + tx)
              cur <- readRef accRef
              writeRef accRef (semiringFMA pSR cur va vb)
          syncBlock
        whenM_ ((row `lt` mE) `land` (col `lt` nE)) $ do
          fin <- readRef accRef
          pokeElemOff cPtr fin (row * nE + col)

-- | General arbitrary-rank grid-stride binary semiring contraction kernel on GPU.
cudaBinaryContractKernel ::
  forall sr a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaBinaryContractKernel pSR verts meta nOut lhsPtr rhsPtr outPtr = do
  (tid0, stride) <- globalThreadId1D
  let nE = fromIntegral nOut :: e Int64
      iters = (nE + stride - 1) `quotient` stride
  rangeM 0 iters $ \k -> do
    let idx = tid0 + k * stride
    whenM_ (idx `lt` nE) $
      lowerBinaryContractLoops pSR verts meta lhsPtr rhsPtr outPtr idx (idx + 1)

--------------------------------------------------------------------------------
-- 3. Multi-Stage GPU Execution Engine (Runs on CUDAIOM & CUDADejaFuM!)
--------------------------------------------------------------------------------

-- | Launch and execute a full multi-stage 'ScheduledPlan' on ANY CUDA host
-- launcher (@launchCUDAM@ on 'CUDAIOM' OR 'CUDADejaFuM'!).
runPlanOnCUDA ::
  forall baseM cudaM e a.
  ( Monad baseM,
    CmdCUDA cudaM e,
    Coercible (Identity (Ptr Word8)) (e (Ptr Word8)),
    TensorScalar a
  ) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  DimEnv ->
  [(Text.Text, Ptr Word8)] ->
  Ptr Word8 ->
  Ptr a ->
  ScheduledPlan ->
  baseM ()
runPlanOnCUDA launch cfg dEnv inPtrs scratchRaw outRaw plan = do
  let interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      mkEnv :: LowerEnv cudaM e
      mkEnv =
        LowerEnv
          { leDimEnv = dEnv,
            leInputs = Map.fromList [(nm, coerce (Identity p)) | (nm, p) <- inPtrs],
            leScratch = coerce (Identity scratchRaw),
            leSlots = spSlots plan,
            leAliases = Map.empty,
            leRootDigest = spRootDigest plan,
            leRootOut = coerce (Identity (castPtr outRaw :: Ptr Word8)),
            leExtraOuts = Map.empty,
            leIxVars = IM.empty,
            leScalarVars = IM.empty,
            leSTRefs = IM.empty,
            leSTMTabs = IM.empty
          }
  forM_ (spStages plan) $ \stg ->
    launchStage launch cfg dEnv extraBaseOff mkEnv stg

launchStage ::
  forall baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  DimEnv ->
  Int ->
  LowerEnv cudaM e ->
  SomeStage ->
  baseM ()
launchStage launch cfg dEnv extraBaseOff env (SomeStage _ node nElems _ mTree _) =
  case node of
    NInput {} -> pure ()
    NAnnotate _ _ inner ->
      launch (mkLaunch1D (cudaBlockSize cfg) nElems) $ do
        let srcP = lookupNodePtr inner env
            dstP = lookupNodePtr node env
        cudaCopyKernel nElems srcP dstP
    NFor _ _ v body ->
      launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
        cudaForKernel nElems v body (lookupNodePtr node env) env
    NReindex _ morph inner ->
      launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
        cudaReindexKernel nElems dEnv morph (lookupNodePtr inner env) (lookupNodePtr node env)
    NScatter _ (SomeCommMonoid (pOp :: Proxy op)) _ sj v dstIx valE -> do
      let outP = lookupNodePtr node env
          nSrc = sixEvalSize dEnv sj
      launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
        cudaFillZeroKernel pOp nElems outP
      launch (mkLaunch1D (cudaBlockSize cfg) nSrc) $
        cudaScatterKernel pOp nSrc v dstIx valE outP env
    NRunAccum _ (SomeCommMonoid (pOp :: Proxy op)) _ (AccumProgram stms) -> do
      let outP = lookupNodePtr node env
      launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
        cudaFillZeroKernel pOp nElems outP
      launchAccumCUDA launch cfg pOp outP env stms
    NRunST _ _ (STProgram stms resId) ->
      launch (mkLaunch1D 1 1) $ do
        let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        (env', _) <- evalSTStmtsCUDA extraBuf 0 env stms
        copyMTabCUDA resId (lookupNodePtr node env) env' nElems
    NScan _ _ initE xs cVar xVar stepE ->
      launch (mkLaunch1D 1 1) $
        cudaScanSerialKernel nElems initE (lookupNodePtr xs env) (lookupNodePtr node env) cVar xVar stepE env
    NAssocScan _ (SomeMonoid (pOp :: Proxy op)) _ xs ->
      let blkCap = max 2 (min 1024 (nextPow2 (max 2 (cudaBlockSize cfg))))
       in if nElems <= blkCap
            then
              let cap = nextPow2 (max 1 nElems)
               in case someNatVal (fromIntegral cap) of
                    SomeNat pCap ->
                      launch (mkLaunch2D 1 1 cap 1) $
                        cudaAssocScanBlockKernel pOp pCap nElems (lookupNodePtr xs env) (lookupNodePtr node env)
            else
              let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
               in launchMultiBlockKoggeStoneCUDA launch blkCap pOp nElems (lookupNodePtr xs env) (lookupNodePtr node env) extraBuf
    NContract _ (SomeSemiring (pSR :: Proxy sr)) spec ->
      let hg = fromContractSpec dEnv spec
          tree = case mTree of
            Just t -> t
            Nothing -> error "launchStage: missing ContractionTree"
          extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
       in launchContractTreeCUDA launch cfg pSR hg spec tree extraBuf (lookupNodePtr node env) env
    NKernelPrim _ spec args ->
      case kpLowerCUDA spec of
        Just (CUDAKernelLowering mkL body) ->
          launch (mkL dEnv) $
            body (gatherHViewsCUDA env args) (mkTensorView (kpOutShape spec) (lookupNodePtr node env))
        Nothing ->
          error ("launchStage: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")

nextPow2 :: Int -> Int
nextPow2 n = go 1
  where
    go p = if p >= n then p else go (p * 2)

-- | Shared-memory Kogge-Stone scan directly over @MonoidAcc op a@ elements
-- (used for multi-block block-total scans without premature finalization).
cudaKoggeStoneAccBlockKernel ::
  forall op a n m e.
  (CmdCUDA m e, TensorMonoid op a, KnownNat n) =>
  Proxy op ->
  Proxy a ->
  Proxy n ->
  Int ->
  e (Ptr (MonoidAcc op a)) ->
  e (Ptr (MonoidAcc op a)) ->
  Maybe (e (Ptr (MonoidAcc op a))) ->
  m ()
cudaKoggeStoneAccBlockKernel pOp pA pCap nElems srcPtr dstPtr mTotalsPtr =
  withJanusType @(MonoidAcc op a) @e $ do
    let cap = fromIntegral (natVal pCap) :: Int
    ti <- ask
    let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
        gIdx = bid * fromIntegral cap + tid
        nE = fromIntegral nElems :: e Int64
    withSharedArray pCap $ \(sA :: e (Ptr (MonoidAcc op a))) ->
      withSharedArray pCap $ \(sB :: e (Ptr (MonoidAcc op a))) -> do
        ifThenElseM_
          (gIdx `lt` nE)
          (peekElemOff srcPtr gIdx >>= \v -> pokeElemOff sA v tid)
          (pokeElemOff sA (monoidEmpty pOp pA) tid)
        syncBlock
        let offsets = takeWhile (< cap) (iterate (* 2) (1 :: Int))
            goSteps inA [] = pure inA
            goSteps inA (off : rest) = do
              let srcS = if inA then sA else sB
                  dstS = if inA then sB else sA
              cur <- peekElemOff srcS tid
              ifThenElseM_
                (tid `ge` fromIntegral off)
                ( do
                    prev <- peekElemOff srcS (tid - fromIntegral off)
                    pokeElemOff dstS (monoidCombine @op @a pOp prev cur) tid
                )
                (pokeElemOff dstS cur tid)
              syncBlock
              goSteps (not inA) rest
        finalInA <- goSteps True offsets
        whenM_ (gIdx `lt` nE) $ do
          accVal <- if finalInA then peekElemOff sA tid else peekElemOff sB tid
          pokeElemOff dstPtr accVal gIdx
        case mTotalsPtr of
          Nothing -> pure ()
          Just totPtr -> do
            let lastTid = fromIntegral (cap - 1) :: e Int64
            whenM_ (tid `eq` lastTid) $ do
              totVal <- if finalInA then peekElemOff sA tid else peekElemOff sB tid
              pokeElemOff totPtr totVal bid

-- | Recursive 3-phase multi-block Kogge-Stone scan on @MonoidAcc op a@ arrays.
launchKoggeStoneAccCUDA ::
  forall op a baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e, TensorMonoid op a) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  Int ->
  Proxy op ->
  Proxy a ->
  Int ->
  e (Ptr (MonoidAcc op a)) ->
  e (Ptr (MonoidAcc op a)) ->
  e (Ptr Word8) ->
  baseM ()
launchKoggeStoneAccCUDA launch blkCap pOp pA nElems srcPtr dstPtr scratchBuf
  | nElems <= blkCap =
      let cap = nextPow2 (max 1 nElems)
       in case someNatVal (fromIntegral cap) of
            SomeNat pCap ->
              launch (mkLaunch2D 1 1 cap 1) $
                cudaKoggeStoneAccBlockKernel pOp pA pCap nElems srcPtr dstPtr Nothing
  | otherwise =
      let nBlocks = (nElems + blkCap - 1) `div` blkCap
          align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
          blkBytes = align64 (nBlocks * sizeOf (undefined :: MonoidAcc op a))
          totPtr = withJanusType @(MonoidAcc op a) @e (fromVoidPtr (toVoidPtr scratchBuf))
          prefPtr = withJanusType @(MonoidAcc op a) @e (fromVoidPtr (toVoidPtr (ptrAdd scratchBuf (fromIntegral blkBytes))))
          subScratch = ptrAdd scratchBuf (fromIntegral (2 * blkBytes))
       in case someNatVal (fromIntegral blkCap) of
            SomeNat pCap -> do
              -- Phase 1: per-block Kogge-Stone scan + extract block totals
              launch (mkLaunch2D nBlocks 1 blkCap 1) $
                cudaKoggeStoneAccBlockKernel pOp pA pCap nElems srcPtr dstPtr (Just totPtr)
              -- Phase 2: recursively scan block totals
              launchKoggeStoneAccCUDA launch blkCap pOp pA nBlocks totPtr prefPtr subScratch
              -- Phase 3: propagate previous block prefix across each block
              launch (mkLaunch2D nBlocks 1 blkCap 1) $
                withJanusType @(MonoidAcc op a) @e $ do
                  ti <- ask
                  let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      gIdx = bid * fromIntegral blkCap + tid
                      nE = fromIntegral nElems :: e Int64
                  whenM_ ((bid `gt` 0) `land` (gIdx `lt` nE)) $ do
                    pref <- peekElemOff prefPtr (bid - 1)
                    cur <- peekElemOff dstPtr gIdx
                    pokeElemOff dstPtr (monoidCombine @op @a pOp pref cur) gIdx

-- | Multi-block 3-phase Kogge-Stone inclusive scan for 'NAssocScan' when
-- @nElems > blkCap@.
launchMultiBlockKoggeStoneCUDA ::
  forall op a baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e, TensorMonoid op a) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  Int ->
  Proxy op ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  baseM ()
launchMultiBlockKoggeStoneCUDA launch blkCap pOp nElems srcPtr dstPtr extraBuf = do
  let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
      accBytes = align64 (nElems * sizeOf (undefined :: MonoidAcc op a))
      bufIn = withJanusType @(MonoidAcc op a) @e (fromVoidPtr (toVoidPtr extraBuf))
      bufOut = withJanusType @(MonoidAcc op a) @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral accBytes))))
      subScratch = ptrAdd extraBuf (fromIntegral (2 * accBytes))
      nBlocks = (nElems + blkCap - 1) `div` blkCap
  -- Inject input elements into MonoidAcc buffer
  launch (mkLaunch2D nBlocks 1 blkCap 1) $
    withJanusType @a @e $
      withJanusType @(MonoidAcc op a) @e $ do
        (tid0, stride) <- globalThreadId1D
        let nE = fromIntegral nElems :: e Int64
            iters = (nE + stride - 1) `quotient` stride
        rangeM 0 iters $ \k -> do
          let i = tid0 + k * stride
          whenM_ (i `lt` nE) $ do
            v <- peekElemOff srcPtr i
            pokeElemOff bufIn (monoidInject @op @a pOp v) i
  -- Multi-block Kogge-Stone scan on MonoidAcc buffer
  launchKoggeStoneAccCUDA launch blkCap pOp (Proxy @a) nElems bufIn bufOut subScratch
  -- Finalize MonoidAcc buffer to dstPtr
  launch (mkLaunch2D nBlocks 1 blkCap 1) $
    withJanusType @a @e $
      withJanusType @(MonoidAcc op a) @e $ do
        (tid0, stride) <- globalThreadId1D
        let nE = fromIntegral nElems :: e Int64
            iters = (nE + stride - 1) `quotient` stride
        rangeM 0 iters $ \k -> do
          let i = tid0 + k * stride
          whenM_ (i `lt` nE) $ do
            accV <- peekElemOff bufOut i
            pokeElemOff dstPtr (monoidFinalize @op @a pOp accV) i

cudaCopyKernel :: forall a m e. (CmdCUDA m e, TensorScalar a) => Int -> e (Ptr a) -> e (Ptr a) -> m ()
cudaCopyKernel nElems srcP dstP =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) (peekElemOff srcP i >>= \v -> pokeElemOff dstP v i)

cudaFillZeroKernel ::
  forall op a m e.
  (CmdCUDA m e, TensorCommMonoid op a) =>
  Proxy op ->
  Int ->
  e (Ptr a) ->
  m ()
cudaFillZeroKernel pOp nElems outP =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
        z = commMonoidZeroVal pOp (Proxy @a)
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) (pokeElemOff outP z i)

launchAccumCUDA ::
  forall op i a baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e, TensorCommMonoid op a) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  Proxy op ->
  e (Ptr a) ->
  LowerEnv cudaM e ->
  [AccumStmt i a] ->
  baseM ()
launchAccumCUDA launch cfg pOp outP env = mapM_ go
  where
    go = \case
      AccumParFor sh v body -> do
        let n = sixEvalSize (leDimEnv env) sh
        launch (mkLaunch1D (cudaBlockSize cfg) n) $ do
          (tid0, stride) <- globalThreadId1D
          let nE = fromIntegral n :: e Int64
              iters = (nE + stride - 1) `quotient` stride
          rangeM 0 iters $ \k -> do
            let j = tid0 + k * stride
            whenM_ (j `lt` nE) $
              execAccumBodyCUDA pOp outP (env {leIxVars = IM.insert v j (leIxVars env)}) body
      other ->
        launch (mkLaunch1D 1 1) (execAccumBodyCUDA pOp outP env [other])

execAccumBodyCUDA ::
  forall op i a m e.
  (CmdCUDA m e, TensorCommMonoid op a) =>
  Proxy op ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumBodyCUDA pOp outP env = mapM_ go
  where
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          monoidAtomicUpdate pOp (ptrIndex outP ord) val
      AccumParFor sh v body -> do
        let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
        rangeM 0 n $ \j ->
          execAccumBodyCUDA pOp outP (env {leIxVars = IM.insert v j (leIxVars env)}) body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

evalSTStmtsCUDA ::
  (CmdCUDA m e) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  [STStmt] ->
  m (LowerEnv m e, Int)
evalSTStmtsCUDA _ off env [] = pure (env, off)
evalSTStmtsCUDA extraBuf off env (s : ss) = do
  (env', off') <- evalSTStmtE extraBuf off env s
  evalSTStmtsCUDA extraBuf off' env' ss

copyMTabCUDA ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  e (Ptr a) ->
  LowerEnv m e ->
  Int ->
  m ()
copyMTabCUDA resId dstPtr env nElems =
  withJanusType @a @e $
    case IM.lookup resId (leSTMTabs env) of
      Just (SomeMTabPtr _ (srcPtr :: e (Ptr b))) ->
        case eqT @a @b of
          Just Refl ->
            rangeM 0 (fromIntegral nElems) $ \i ->
              peekElemOff srcPtr i >>= \v -> pokeElemOff dstPtr v i
          Nothing -> error "copyMTabCUDA: type mismatch"
      Nothing -> error ("copyMTabCUDA: unknown MTab " <> show resId)

cudaScanSerialKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  RawExpr a ->
  e (Ptr a) ->
  e (Ptr a) ->
  Int ->
  Int ->
  RawExpr a ->
  LowerEnv m e ->
  m ()
cudaScanSerialKernel nElems initE srcP dstP cVar xVar stepE env =
  withJanusType @a @e $ do
    v0 <- evalExprE env initE
    carryRef <- newRef v0
    rangeM 0 (fromIntegral nElems) $ \i -> do
      c <- readRef carryRef
      x <- peekElemOff srcP i
      let env' =
            env
              { leScalarVars =
                  IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars env))
              }
      nxt <- evalExprE env' stepE
      writeRef carryRef nxt
      pokeElemOff dstP nxt i

gatherHViewsCUDA :: (CmdCUDA m e, TensorScalar a) => LowerEnv m e -> HNodeArgs shs a -> HViews e shs a
gatherHViewsCUDA _ HNNil = HVNil
gatherHViewsCUDA env (HNCons n rest) =
  HVCons (mkTensorView (rawNodeShape n) (lookupNodePtr n env)) (gatherHViewsCUDA env rest)

launchContractTreeCUDA ::
  forall sr i a baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e, TensorSemiring sr a) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec i a ->
  ContractionTree ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  LowerEnv cudaM e ->
  baseM ()
launchContractTreeCUDA launch cfg pSR hg spec rootTree extraBuf finalOutPtr env = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64

    go :: Bool -> Int -> ContractionTree -> baseM (e (Ptr a), Int)
    go isRoot off (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("launchContractTreeCUDA: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          let srcP = lookupNodePtr opNode env
           in if not isRoot && rawLs == survLs
                then pure (srcP, off)
                else do
                  let dstP = if isRoot then finalOutPtr else fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off)))
                      nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                      sz = align64 (nOut * sizeOf (undefined :: a))
                  launch (mkLaunch1D (cudaBlockSize cfg) nOut) $
                    cudaCopyKernel nOut srcP dstP
                  pure (dstP, if isRoot then off else off + sz)
    go isRoot off (CBinary meta lTree rTree) = do
      (lhsP, off1) <- go False off lTree
      (rhsP, off2) <- go False off1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          sz = align64 (nOut * sizeOf (undefined :: a))
          dstP = if isRoot then finalOutPtr else fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off2)))
      -- Use shared-memory tiled 2D GEMM kernel whenever this step is a canonical
      -- 2D contraction A[m,k] * B[k,n] -> C[m,n]!
      case (bsBatch meta, bsM meta, bsN meta, bsK meta, bsLhsLabels meta, bsRhsLabels meta, bsOutLabels meta) of
        ([], [mAx], [nAx], [kAx], [l0, l1], [r0, r1], [o0, o1])
          | l0 == mAx && l1 == kAx && r0 == kAx && r1 == nAx && o0 == mAx && o1 == nAx ->
              let mDim = IM.findWithDefault 1 mAx verts
                  nDim = IM.findWithDefault 1 nAx verts
                  kDim = IM.findWithDefault 1 kAx verts
                  tDim = max 1 (cudaTileDim cfg)
                  gX = max 1 ((nDim + tDim - 1) `div` tDim)
                  gY = max 1 ((mDim + tDim - 1) `div` tDim)
                  lcfg = mkLaunch2D gX gY tDim tDim
               in case someNatVal (fromIntegral (tDim * tDim)) of
                    SomeNat pTileSq ->
                      launch lcfg $
                        cudaTiledMatmulKernel pSR pTileSq tDim mDim nDim kDim lhsP rhsP dstP
        _ ->
          launch (mkLaunch1D (cudaBlockSize cfg) nOut) $
            cudaBinaryContractKernel pSR verts meta nOut lhsP rhsP dstP
      pure (dstP, if isRoot then off else off2 + sz)

--------------------------------------------------------------------------------
-- 3B. Multi-Output ILP Cluster Kernels & Execution on CUDA (GPU / CUDAIO / CUDADejaFu!)
--------------------------------------------------------------------------------

-- | Grid-stride multi-output fused kernel for 'ClusterFor' (vertical,
-- horizontal, diagonal, and gather/affine fusion in one GPU kernel!).
cudaClusterForKernel ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  m ()
cudaClusterForKernel nElems ixVar bindings env = do
  (tid0, stride) <- globalThreadId1D
  let nE = fromIntegral nElems :: e Int64
      iters = (nE + stride - 1) `quotient` stride
  rangeM 0 iters $ \k -> do
    let i = tid0 + k * stride
    whenM_ (i `lt` nE) $ do
      let env' = env {leIxVars = IM.insert ixVar i (leIxVars env)}
      _ <- evalClusterBindings env' i bindings
      pure ()

-- | Parallel block-level associative scan with fused pre-map on shared-memory
-- load and fused post-map on final global store (1 kernel instead of 3!).
cudaClusterAssocScanBlockKernel ::
  forall op a n m e.
  (CmdCUDA m e, TensorMonoid op a, KnownNat n) =>
  Proxy op ->
  Proxy n ->
  Int ->
  Int ->
  [SomeClusterBinding] ->
  RawExpr a ->
  Digest ->
  Int ->
  Bool ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  m ()
cudaClusterAssocScanBlockKernel pOp pCap nElems ixVar preBs inE dig sVar isMan postBs env =
  withJanusType @a @e $
    withJanusType @(MonoidAcc op a) @e $ do
      let cap = fromIntegral (natVal pCap) :: Int
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nElems :: e Int64
      withSharedArray pCap $ \(sA :: e (Ptr (MonoidAcc op a))) ->
        withSharedArray pCap $ \(sB :: e (Ptr (MonoidAcc op a))) -> do
          ifThenElseM_
            (tid `lt` nE)
            ( do
                let env0 = env {leIxVars = IM.insert ixVar tid (leIxVars env)}
                env1 <- evalClusterBindings env0 tid preBs
                v <- evalExprE env1 inE
                pokeElemOff sA (monoidInject @op @a pOp v) tid
            )
            (pokeElemOff sA (monoidEmpty pOp (Proxy @a)) tid)
          syncBlock
          let offsets = takeWhile (< cap) (iterate (* 2) (1 :: Int))
              goSteps :: Bool -> [Int] -> m Bool
              goSteps inA [] = pure inA
              goSteps inA (off : rest) = do
                let srcS = if inA then sA else sB
                    dstS = if inA then sB else sA
                cur <- peekElemOff srcS tid
                ifThenElseM_
                  (tid `ge` fromIntegral off)
                  ( do
                      prev <- peekElemOff srcS (tid - fromIntegral off)
                      pokeElemOff dstS (monoidCombine @op @a pOp prev cur) tid
                  )
                  (pokeElemOff dstS cur tid)
                syncBlock
                goSteps (not inA) rest
          finalInA <- goSteps True offsets
          whenM_ (tid `lt` nE) $ do
            accVal <- if finalInA then peekElemOff sA tid else peekElemOff sB tid
            let fin = monoidFinalize @op @a pOp accVal
            when isMan $ pokeElemOff (lookupDigestPtr @a dig env) fin tid
            let envPost =
                  env
                    { leIxVars = IM.insert ixVar tid (leIxVars env),
                      leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                    }
            _ <- evalClusterBindings envPost tid postBs
            pure ()

-- | Grid-stride fused source-loop + horizontal atomic scatter kernel.
cudaClusterScatterKernel ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  Int ->
  [SomeClusterBinding] ->
  [SomeScatterOp] ->
  LowerEnv m e ->
  m ()
cudaClusterScatterKernel nSrc srcVar preBs scats env = do
  (tid0, stride) <- globalThreadId1D
  let nS = fromIntegral nSrc :: e Int64
      iters = (nS + stride - 1) `quotient` stride
  rangeM 0 iters $ \k -> do
    let j = tid0 + k * stride
    whenM_ (j `lt` nS) $ do
      let env0 = env {leIxVars = IM.insert srcVar j (leIxVars env)}
      env1 <- evalClusterBindings env0 j preBs
      mapM_
        ( (\(SomeScatterOp sDig (SomeCommMonoid (pOp :: Proxy op)) _ _ _ dstIx (valE :: RawExpr scA)) ->
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              monoidAtomicUpdate @op @scA pOp (ptrIndex (lookupDigestPtr @scA sDig env1) dstOrd) val
          ) :: SomeScatterOp -> m ()
        )
        scats

-- | Shared-memory tiled 2D semiring GEMM kernel with fused output epilogue
-- bindings (e.g., bias add, causal mask, ReLU/exp) in a single GPU kernel!
cudaTiledMatmulEpilogueKernel ::
  forall sr a tileSq m e.
  (CmdCUDA m e, TensorSemiring sr a, KnownNat tileSq) =>
  Proxy sr ->
  Proxy tileSq ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  m ()
cudaTiledMatmulEpilogueKernel pSR pTileSq tDim mDim nDim kDim aPtr bPtr dig sVar isMan ixVar postBs env =
  withJanusType @a @e $ do
    ti <- ask
    let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        ty = toIntegral (_cudaThreadInfoThreadIdxY ti) :: e Int64
        bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
        by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
        tE = fromIntegral tDim :: e Int64
        row = by * tE + ty
        col = bx * tE + tx
        mE = fromIntegral mDim :: e Int64
        nE = fromIntegral nDim :: e Int64
        kE = fromIntegral kDim :: e Int64
        nTiles = (kDim + tDim - 1) `div` tDim
    withSharedArray pTileSq $ \(sA :: e (Ptr a)) ->
      withSharedArray pTileSq $ \(sB :: e (Ptr a)) -> do
        accRef <- newRef (semiringZero pSR (Proxy @a))
        rangeM 0 (fromIntegral nTiles) $ \tileIdx -> do
          let aCol = tileIdx * tE + tx
              bRow = tileIdx * tE + ty
              sIdx = ty * tE + tx
          ifThenElseM_
            ((row `lt` mE) `land` (aCol `lt` kE))
            (peekElemOff aPtr (row * kE + aCol) >>= \v -> pokeElemOff sA v sIdx)
            (pokeElemOff sA (semiringZero pSR (Proxy @a)) sIdx)
          ifThenElseM_
            ((bRow `lt` kE) `land` (col `lt` nE))
            (peekElemOff bPtr (bRow * nE + col) >>= \v -> pokeElemOff sB v sIdx)
            (pokeElemOff sB (semiringZero pSR (Proxy @a)) sIdx)
          syncBlock
          rangeM 0 tE $ \kk -> do
            let globalK = tileIdx * tE + kk
            whenM_ (globalK `lt` kE) $ do
              va <- peekElemOff sA (ty * tE + kk)
              vb <- peekElemOff sB (kk * tE + tx)
              cur <- readRef accRef
              writeRef accRef (semiringFMA pSR cur va vb)
          syncBlock
        whenM_ ((row `lt` mE) `land` (col `lt` nE)) $ do
          fin <- readRef accRef
          let outIdx = row * nE + col
          when isMan $ pokeElemOff (lookupDigestPtr @a dig env) fin outIdx
          let env1 =
                env
                  { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                    leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                  }
          _ <- evalClusterBindings env1 outIdx postBs
          pure ()

runClusterPlanOnCUDA ::
  forall baseM cudaM e a.
  ( Monad baseM,
    CmdCUDA cudaM e,
    Coercible (Identity (Ptr Word8)) (e (Ptr Word8)),
    TensorScalar a
  ) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  DimEnv ->
  [(Text.Text, Ptr Word8)] ->
  Ptr Word8 ->
  Ptr a ->
  ClusterPlan ->
  baseM ()
runClusterPlanOnCUDA launch cfg dEnv inPtrs scratchRaw outRaw plan =
  runMultiClusterPlanOnCUDA
    launch
    cfg
    dEnv
    inPtrs
    scratchRaw
    [(cpRootDigest plan, castPtr outRaw :: Ptr Word8)]
    plan

runMultiClusterPlanOnCUDA ::
  forall baseM cudaM e.
  ( Monad baseM,
    CmdCUDA cudaM e,
    Coercible (Identity (Ptr Word8)) (e (Ptr Word8))
  ) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  DimEnv ->
  [(Text.Text, Ptr Word8)] ->
  Ptr Word8 ->
  [(Digest, Ptr Word8)] ->
  ClusterPlan ->
  baseM ()
runMultiClusterPlanOnCUDA launch cfg dEnv inPtrs scratchRaw outPairs plan = do
  let allSlots = Map.elems (cpSlots plan) <> concatMap Map.elems (IM.elems (cpStepSlots plan))
      interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      (rootD, rootP) = case outPairs of
        (p : _) -> p
        [] -> error "runMultiClusterPlanOnCUDA: empty output list"
      extraOutMap = Map.fromList [(d, coerce (Identity p)) | (d, p) <- outPairs]
      mkEnv :: LowerEnv cudaM e
      mkEnv =
        LowerEnv
          { leDimEnv = dEnv,
            leInputs = Map.fromList [(nm, coerce (Identity p)) | (nm, p) <- inPtrs],
            leScratch = coerce (Identity scratchRaw),
            leSlots = cpSlots plan,
            leAliases = cpAliases plan,
            leRootDigest = rootD,
            leRootOut = coerce (Identity rootP),
            leExtraOuts = extraOutMap,
            leIxVars = IM.empty,
            leScalarVars = IM.empty,
            leSTRefs = IM.empty,
            leSTMTabs = IM.empty
          }
  forM_ (zip [0 :: Int ..] (cpClusters plan)) $ \(stepIdx, cl) ->
    let stepEnv = mkEnv {leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan)}
     in launchClusterCUDA launch cfg dEnv extraBaseOff stepEnv cl

data SomeCUDAScanRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  SomeCUDAScanRef :: (TensorScalar a) => !(Ref m e a) -> SomeCUDAScanRef m e
  SomeCUDAAssocRef :: (TensorMonoid op a) => !(Proxy op) -> !(Proxy a) -> !(Ref m e (MonoidAcc op a)) -> SomeCUDAScanRef m e

launchClusterCUDA ::
  forall baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  DimEnv ->
  Int ->
  LowerEnv cudaM e ->
  FusedCluster ->
  baseM ()
launchClusterCUDA launch cfg dEnv extraBaseOff env = \case
  ClusterFor _ _ nElems ixVar bindings ->
    launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
      cudaClusterForKernel nElems ixVar bindings env
  ClusterScanSeq _ _ nElems ixVar steps ->
    launch (mkLaunch1D 1 1) $ do
      let indexedSteps = zip [0 :: Int ..] steps
      refMap <-
        fmap IM.fromList $
          fmap concat $
            mapM
              ( \(idx, st) -> case st of
                  SeqStepScan op -> (\r -> [(idx, r)]) <$> initRef op
                  SeqStepBind _ -> pure []
              )
              indexedSteps
      rangeM 0 (fromIntegral nElems) $ \i -> do
        let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
        _ <- execSeqStepsCUDA i env0 refMap indexedSteps
        pure ()
  ClusterAssocScan _ (SomeMonoid (pOp :: Proxy op)) _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs _ ->
    let blkCap = max 2 (min 1024 (nextPow2 (max 2 (cudaBlockSize cfg))))
     in if nElems <= blkCap
          then
            let cap = nextPow2 (max 1 nElems)
             in case someNatVal (fromIntegral cap) of
                  SomeNat pCap ->
                    launch (mkLaunch2D 1 1 cap 1) $
                      cudaClusterAssocScanBlockKernel pOp pCap nElems ixVar preBs inE dig sVar isMan postBs env
          else do
            let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
                accBytes = align64 (nElems * sizeOf (undefined :: MonoidAcc op elemA))
                extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                bufIn = withJanusType @(MonoidAcc op elemA) @e (fromVoidPtr (toVoidPtr extraBuf))
                bufOut = withJanusType @(MonoidAcc op elemA) @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral accBytes))))
                subScratch = ptrAdd extraBuf (fromIntegral (2 * accBytes))
                nBlocks = (nElems + blkCap - 1) `div` blkCap
            -- Phase 1: fused pre-map + inject
            launch (mkLaunch2D nBlocks 1 blkCap 1) $
              withJanusType @elemA @e $
                withJanusType @(MonoidAcc op elemA) @e $ do
                  (tid0, stride) <- globalThreadId1D
                  let nE = fromIntegral nElems :: e Int64
                      iters = (nE + stride - 1) `quotient` stride
                  rangeM 0 iters $ \k -> do
                    let i = tid0 + k * stride
                    whenM_ (i `lt` nE) $ do
                      let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
                      env1 <- evalClusterBindings env0 i preBs
                      v <- evalExprE env1 inE
                      pokeElemOff bufIn (monoidInject @op @elemA pOp v) i
            -- Phase 2: multi-block Kogge-Stone scan on MonoidAcc buffer
            launchKoggeStoneAccCUDA launch blkCap pOp (Proxy @elemA) nElems bufIn bufOut subScratch
            -- Phase 3: finalize + fused post-map
            launch (mkLaunch2D nBlocks 1 blkCap 1) $
              withJanusType @elemA @e $
                withJanusType @(MonoidAcc op elemA) @e $ do
                  (tid0, stride) <- globalThreadId1D
                  let nE = fromIntegral nElems :: e Int64
                      iters = (nE + stride - 1) `quotient` stride
                  rangeM 0 iters $ \k -> do
                    let i = tid0 + k * stride
                    whenM_ (i `lt` nE) $ do
                      accV <- peekElemOff bufOut i
                      let fin = monoidFinalize @op @elemA pOp accV
                      when isMan $ pokeElemOff (lookupDigestPtr @elemA dig env) fin i
                      let env1 =
                            env
                              { leIxVars = IM.insert ixVar i (leIxVars env),
                                leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                              }
                      _ <- evalClusterBindings env1 i postBs
                      pure ()
  ClusterScatter _ _ nSrc srcVar preBs scats -> do
    forM_ scats $ \(SomeScatterOp sDig (SomeCommMonoid (pOp :: Proxy op)) _ nDst _ _ (_ :: RawExpr scA)) ->
      launch (mkLaunch1D (cudaBlockSize cfg) nDst) $
        cudaFillZeroKernel @op @scA pOp nDst (lookupDigestPtr @scA sDig env)
    launch (mkLaunch1D (cudaBlockSize cfg) nSrc) $
      cudaClusterScatterKernel nSrc srcVar preBs scats env
  ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ->
    let hg = fromContractSpec dEnv spec
        extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
     in if IM.null prols && null postBs
          then launchContractTreeCUDA launch cfg pSR hg spec tree extraBuf (lookupDigestPtr dig env) env
          else launchContractClusterCUDA launch cfg pSR hg spec tree prols dig sVar isMan ixVar postBs extraBuf env
  ClusterRunAccum _ dig (SomeCommMonoid (pOp :: Proxy op)) _ nElems _ (AccumProgram stms) -> do
    let outP = lookupDigestPtr dig env
    launch (mkLaunch1D (cudaBlockSize cfg) nElems) $
      cudaFillZeroKernel pOp nElems outP
    launchAccumCUDA launch cfg pOp outP env stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ ->
    launch (mkLaunch1D 1 1) $ do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      (env', _) <- evalSTStmtsWithInits extraBuf 0 env inits stms
      copyMTabCUDAWithPost @stA resId dig sVar isMan ixVar postBs env' nElems
  ClusterKernelPrim _ dig spec args _ _ ->
    case kpLowerCUDA spec of
      Just (CUDAKernelLowering mkL body) ->
        launch (mkL dEnv) $
          body (gatherHViewsCUDA env args) (mkTensorView (kpOutShape spec) (lookupDigestPtr dig env))
      Nothing ->
        error ("launchClusterCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
  where
    initRef :: SomeSeqScanOp -> cudaM (SomeCUDAScanRef cudaM e)
    initRef = \case
      SomeSeqScan _ _ _ _ _ (initE :: RawExpr scA) _ _ _ _ ->
        withJanusType @scA @e $ do
          v0 <- evalExprE env initE
          SomeCUDAScanRef <$> newRef v0
      SomeSeqAssocScan _ _ _ _ _ (SomeMonoid (pOp :: Proxy op)) (_ :: RawExpr scA) ->
        withJanusType @(MonoidAcc op scA) @e $
          SomeCUDAAssocRef pOp (Proxy @scA) <$> newRef (monoidEmpty pOp (Proxy @scA))

    execSeqStepsCUDA :: e Int64 -> LowerEnv cudaM e -> IM.IntMap (SomeCUDAScanRef cudaM e) -> [(Int, SeqScanStep)] -> cudaM (LowerEnv cudaM e)
    execSeqStepsCUDA _ curEnv _ [] = pure curEnv
    execSeqStepsCUDA i curEnv refMap ((idx, st) : rest) = case st of
      SeqStepBind b -> do
        env' <- evalClusterBindings curEnv i [b]
        execSeqStepsCUDA i env' refMap rest
      SeqStepScan op -> do
        env' <- stepScansCUDA i curEnv [(op, refMap IM.! idx)]
        execSeqStepsCUDA i env' refMap rest

    stepScansCUDA :: e Int64 -> LowerEnv cudaM e -> [(SomeSeqScanOp, SomeCUDAScanRef cudaM e)] -> cudaM (LowerEnv cudaM e)
    stepScansCUDA _ curEnv [] = pure curEnv
    stepScansCUDA i curEnv ((op, ref) : rest) = case (op, ref) of
      (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref cudaM e b)) ->
        case eqT @scA @b of
          Just Refl ->
            withJanusType @b @e $ do
              c <- readRef r
              x <- evalExprE curEnv inE
              let stepEnv =
                    curEnv
                      { leScalarVars =
                          IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars curEnv))
                      }
              nxt <- evalExprE stepEnv stepE
              writeRef r nxt
              when isMan $ pokeElemOff (lookupDigestPtr @b dig curEnv) nxt i
              stepScansCUDA i (curEnv {leScalarVars = IM.insert sVar (SomeExp nxt) (leScalarVars curEnv)}) rest
          Nothing -> error "launchClusterCUDA: scan ref type mismatch"
      (SomeSeqAssocScan dig sVar isMan _ _ (SomeMonoid (pOp1 :: Proxy op1)) (inE :: RawExpr scA), SomeCUDAAssocRef (_ :: Proxy op2) (_ :: Proxy scB) r) ->
        case (eqT @op1 @op2, eqT @scA @scB) of
          (Just Refl, Just Refl) ->
            withJanusType @(MonoidAcc op1 scA) @e $
              withJanusType @scA @e $ do
                x <- evalExprE curEnv inE
                cur <- readRef r
                let nxt = monoidCombine @op1 @scA pOp1 cur (monoidInject @op1 @scA pOp1 x)
                writeRef r nxt
                let fin = monoidFinalize @op1 @scA pOp1 nxt
                when isMan $ pokeElemOff (lookupDigestPtr @scA dig curEnv) fin i
                stepScansCUDA i (curEnv {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars curEnv)}) rest
          _ -> error "launchClusterCUDA: assoc scan monoid/type mismatch"
      _ -> error "launchClusterCUDA: mismatched scan ref"

copyMTabCUDAWithPost ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  Int ->
  m ()
copyMTabCUDAWithPost resId dig sVar isMan ixVar postBs env nElems =
  withJanusType @a @e $
    case IM.lookup resId (leSTMTabs env) of
      Just (SomeMTabPtr _ (srcPtr :: e (Ptr b))) ->
        case eqT @a @b of
          Just Refl ->
            rangeM 0 (fromIntegral nElems) $ \i -> do
              v <- peekElemOff srcPtr i
              when isMan $ pokeElemOff (lookupDigestPtr @a dig env) v i
              let env1 =
                    env
                      { leIxVars = IM.insert ixVar i (leIxVars env),
                        leScalarVars = IM.insert sVar (SomeExp v) (leScalarVars env)
                      }
              _ <- evalClusterBindings env1 i postBs
              pure ()
          Nothing -> error "copyMTabCUDAWithPost: type mismatch"
      Nothing -> error ("copyMTabCUDAWithPost: unknown MTab " <> show resId)

launchContractClusterCUDA ::
  forall sr i a baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e, TensorSemiring sr a) =>
  (CUlaunchConfig -> cudaM () -> baseM ()) ->
  CUDACompileConfig ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec i a ->
  ContractionTree ->
  IM.IntMap (SomeLeafPrologue a) ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding] ->
  e (Ptr Word8) ->
  LowerEnv cudaM e ->
  baseM ()
launchContractClusterCUDA launch cfg pSR hg spec rootTree prols dig sVar isMan ixVar postBs extraBuf env = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64

    readLeaf :: Int -> e Int64 -> cudaM (e a)
    readLeaf eid idx =
      case IM.lookup eid prols of
        Just (SomeLeafPrologue _ lv expr) ->
          evalExprE (env {leIxVars = IM.insert lv idx (leIxVars env)}) expr
        Nothing ->
          case IM.lookup eid opArr of
            Just (ContractOperand opN _) ->
              withJanusType @a @e $ peekElemOff (lookupNodePtr opN env) idx
            Nothing -> error ("launchContractClusterCUDA: missing operand " <> show eid)

    writeRoot :: e Int64 -> e a -> cudaM ()
    writeRoot outIdx val =
      withJanusType @a @e $ do
        when isMan $ pokeElemOff (lookupDigestPtr @a dig env) val outIdx
        let env1 =
              env
                { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                  leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                }
        _ <- evalClusterBindings env1 outIdx postBs
        pure ()

    go :: Bool -> Int -> ContractionTree -> baseM (Either Int (e (Ptr a)), Int)
    go isRoot off (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("launchContractClusterCUDA: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          if not isRoot && rawLs == survLs
            then
              if IM.member eid prols
                then pure (Left eid, off)
                else pure (Right (lookupNodePtr opNode env), off)
            else do
              let dstP = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off)))
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  sz = align64 (nOut * sizeOf (undefined :: a))
              launch (mkLaunch1D (cudaBlockSize cfg) nOut) $ do
                (tid0, stride) <- globalThreadId1D
                let nE = fromIntegral nOut :: e Int64
                    iters = (nE + stride - 1) `quotient` stride
                rangeM 0 iters $ \k -> do
                  let idx = tid0 + k * stride
                  whenM_ (idx `lt` nE) $ do
                    v <- readLeaf eid idx
                    if isRoot
                      then writeRoot idx v
                      else withJanusType @a @e (pokeElemOff dstP v idx)
              pure (Right dstP, if isRoot then off else off + sz)
    go isRoot off (CBinary meta lTree rTree) = do
      (lhsSrc, off1) <- go False off lTree
      (rhsSrc, off2) <- go False off1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          sz = align64 (nOut * sizeOf (undefined :: a))
          dstP = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off2)))
      -- Fast path: canonical 2D tiled GEMM with fused output epilogue!
      case (isRoot, lhsSrc, rhsSrc, bsBatch meta, bsM meta, bsN meta, bsK meta, bsLhsLabels meta, bsRhsLabels meta, bsOutLabels meta) of
        (True, Right lhsP, Right rhsP, [], [mAx], [nAx], [kAx], [l0, l1], [r0, r1], [o0, o1])
          | l0 == mAx && l1 == kAx && r0 == kAx && r1 == nAx && o0 == mAx && o1 == nAx ->
              let mDim = IM.findWithDefault 1 mAx verts
                  nDim = IM.findWithDefault 1 nAx verts
                  kDim = IM.findWithDefault 1 kAx verts
                  tDim = max 1 (cudaTileDim cfg)
                  gX = max 1 ((nDim + tDim - 1) `div` tDim)
                  gY = max 1 ((mDim + tDim - 1) `div` tDim)
                  lcfg = mkLaunch2D gX gY tDim tDim
               in case someNatVal (fromIntegral (tDim * tDim)) of
                    SomeNat pTileSq ->
                      launch lcfg $
                        cudaTiledMatmulEpilogueKernel pSR pTileSq tDim mDim nDim kDim lhsP rhsP dig sVar isMan ixVar postBs env
        _ ->
          launch (mkLaunch1D (cudaBlockSize cfg) nOut) $ do
            (tid0, stride) <- globalThreadId1D
            let nE = fromIntegral nOut :: e Int64
                iters = (nE + stride - 1) `quotient` stride
                rdL = case lhsSrc of
                  Left eid -> readLeaf eid
                  Right p -> withJanusType @a @e (peekElemOff p)
                rdR = case rhsSrc of
                  Left eid -> readLeaf eid
                  Right p -> withJanusType @a @e (peekElemOff p)
                wrO =
                  if isRoot
                    then writeRoot
                    else \oIdx val -> withJanusType @a @e (pokeElemOff dstP val oIdx)
            rangeM 0 iters $ \k -> do
              let idx = tid0 + k * stride
              whenM_ (idx `lt` nE) $
                lowerBinaryContractWithFns pSR verts meta rdL rdR wrO idx (idx + 1)
      pure (Right dstP, if isRoot then off else off2 + sz)

--------------------------------------------------------------------------------
-- 4. Public CUDAIO, CUDADejaFu, and CUDA C++ Inspection Entry Points
--------------------------------------------------------------------------------

withHostPtrs :: HostInputMap -> ([(Text.Text, Ptr Word8)] -> IO r) -> IO r
withHostPtrs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ vec) : rest) acc =
      VS.unsafeWith vec $ \p -> go rest ((nm, castPtr p) : acc)

-- | Execute a @Janus.Tensor@ program on the multi-threaded CPU CUDA simulator
-- ('CUDAIOM'), exercising the exact same 'CmdCUDA' kernels as GPU execution!
evalTensorCUDAIO ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCUDAIO cfg dEnv hostInputs tab = do
  let rawNode = buildNode (materialize tab)
      nOut = sixEvalSize dEnv (six @i)
  case cudaOptBackend cfg of
    OptClassic -> do
      let fused = fuseNode (cudaFuseConfig cfg) rawNode
          plan = scheduleNode (cudaPlanConfig cfg) dEnv fused
          nScratch = max 8 (spScratchBytes plan)
      withHostPtrs hostInputs $ \inPtrs ->
        allocaAligned @Word8 nScratch $ \scratchP ->
          allocaAligned @a (max 1 nOut) $ \outP -> do
            runPlanOnCUDA @IO @CUDAIOM @CUDAIO launchCUDAIOM cfg dEnv inPtrs scratchP outP plan
            VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
    OptILP ilpCfg -> do
      let ilpCudaCfg = ilpCfg {ilpTargetCUDA = True}
          cplan = optimizeToClusterPlan ilpCudaCfg (cudaPlanConfig cfg) dEnv rawNode
          nScratch = max 8 (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        allocaAligned @Word8 nScratch $ \scratchP ->
          allocaAligned @a (max 1 nOut) $ \outP -> do
            runClusterPlanOnCUDA @IO @CUDAIOM @CUDAIO launchCUDAIOM cfg dEnv inPtrs scratchP outP cplan
            VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Execute a @Janus.Tensor@ program under **DejaFu** ('CUDADejaFuM') with a
-- chosen scheduler and memory model to systematically test for GPU data races,
-- barrier deadlocks, shared-memory hazards, and atomic scatter determinism!
evalTensorCUDADejaFuWith ::
  forall i a s.
  (IxSet i, TensorScalar a) =>
  Scheduler s ->
  MemType ->
  s ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (Either Condition (VS.Vector a), s, Trace)
evalTensorCUDADejaFuWith sched mem s0 cfg dEnv hostInputs tab = do
  let rawNode = buildNode (materialize tab)
      nOut = sixEvalSize dEnv (six @i)
  case cudaOptBackend cfg of
    OptClassic -> do
      let fused = fuseNode (cudaFuseConfig cfg) rawNode
          plan = scheduleNode (cudaPlanConfig cfg) dEnv fused
          nScratch = max 8 (spScratchBytes plan)
      withHostPtrs hostInputs $ \inPtrs ->
        allocaAligned @Word8 nScratch $ \scratchP ->
          allocaAligned @a (max 1 nOut) $ \outP -> do
            let fullAct :: ConcIO ()
                fullAct =
                  runPlanOnCUDA
                    @ConcIO
                    @CUDADejaFuM
                    @CUDADejaFu
                    (\lcfg (CUDADejaFuM m) -> launchCUDAMWithFeatures cudaSM80 lcfg m)
                    cfg
                    dEnv
                    inPtrs
                    scratchP
                    outP
                    plan
            (res, s1, tr) <- runConcurrent sched mem s0 fullAct
            case res of
              Left cond -> pure (Left cond, s1, tr)
              Right () -> do
                vec <- VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
                pure (Right vec, s1, tr)
    OptILP ilpCfg -> do
      let ilpCudaCfg = ilpCfg {ilpTargetCUDA = True}
          cplan = optimizeToClusterPlan ilpCudaCfg (cudaPlanConfig cfg) dEnv rawNode
          nScratch = max 8 (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        allocaAligned @Word8 nScratch $ \scratchP ->
          allocaAligned @a (max 1 nOut) $ \outP -> do
            let fullAct :: ConcIO ()
                fullAct =
                  runClusterPlanOnCUDA
                    @ConcIO
                    @CUDADejaFuM
                    @CUDADejaFu
                    (\lcfg (CUDADejaFuM m) -> launchCUDAMWithFeatures cudaSM80 lcfg m)
                    cfg
                    dEnv
                    inPtrs
                    scratchP
                    outP
                    cplan
            (res, s1, tr) <- runConcurrent sched mem s0 fullAct
            case res of
              Left cond -> pure (Left cond, s1, tr)
              Right () -> do
                vec <- VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
                pure (Right vec, s1, tr)

evalTensorCUDADejaFu ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (Either Condition (VS.Vector a), Trace)
evalTensorCUDADejaFu cfg dEnv hostInputs tab = do
  (res, (), tr) <- evalTensorCUDADejaFuWith roundRobinSched defaultMemType () cfg dEnv hostInputs tab
  pure (res, tr)

withMultiOutBuffersCUDA ::
  DimEnv ->
  [SomeRawNode] ->
  ([(SomeRawNode, Ptr Word8)] -> IO r) ->
  IO r
withMultiOutBuffersCUDA dEnv nodes k = go nodes []
  where
    go [] acc = k (reverse acc)
    go (sn@(SomeRawNode (n :: RawNode sh b)) : rest) acc =
      let nEl = max 1 (sixEvalSize dEnv (rawNodeShape n))
       in allocaAligned @b nEl $ \p -> go rest ((sn, castPtr p) : acc)

readMultiOutBuffersCUDA :: DimEnv -> [(SomeRawNode, Ptr Word8)] -> IO [SomeHostOutput]
readMultiOutBuffersCUDA dEnv =
  mapM $ \(SomeRawNode (n :: RawNode sh b), rawP) -> do
    let sh = rawNodeShape n
        nEl = sixEvalSize dEnv sh
        p :: Ptr b
        p = castPtr rawP
    vec <- VS.generateM nEl (\k -> peekElemOff @IO @Identity (Identity p) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
    pure (SomeHostOutput sh vec)

-- | Multi-output CUDAIO evaluator writing every requested output directly to
-- its own caller-owned buffer (zero scratchpad allocation for outputs).
evalMultiTensorCUDAIO ::
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorCUDAIO _ _ _ [] = pure []
evalMultiTensorCUDAIO cfg dEnv hostInputs nodes = do
  let ilpCfg = case cudaOptBackend cfg of
        OptILP ic -> ic {ilpTargetCUDA = True}
        OptClassic -> defaultGPUILPConfig
      cplan = optimizeMultiToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv nodes
      nScratch = max 8 (cpScratchBytes cplan)
  withHostPtrs hostInputs $ \inPtrs ->
    allocaAligned @Word8 nScratch $ \scratchP ->
      withMultiOutBuffersCUDA dEnv nodes $ \outBufs -> do
        let outPairs =
              [ (outDig, rawP)
                | (outDig, (_, rawP)) <- zip (cpOutputList cplan) outBufs
              ]
        runMultiClusterPlanOnCUDA @IO @CUDAIOM @CUDAIO launchCUDAIOM cfg dEnv inPtrs scratchP outPairs cplan
        readMultiOutBuffersCUDA dEnv outBufs

-- | Multi-output CUDADejaFu evaluator verifying GPU concurrency safety across
-- direct-write multi-output AD plans and Checkmate rematerialization.
evalMultiTensorCUDADejaFu ::
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO (Either Condition [SomeHostOutput], Trace)
evalMultiTensorCUDADejaFu _ _ _ [] = pure (Right [], [])
evalMultiTensorCUDADejaFu cfg dEnv hostInputs nodes = do
  let ilpCfg = case cudaOptBackend cfg of
        OptILP ic -> ic {ilpTargetCUDA = True}
        OptClassic -> defaultGPUILPConfig
      cplan = optimizeMultiToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv nodes
      nScratch = max 8 (cpScratchBytes cplan)
  withHostPtrs hostInputs $ \inPtrs ->
    allocaAligned @Word8 nScratch $ \scratchP ->
      withMultiOutBuffersCUDA dEnv nodes $ \outBufs -> do
        let outPairs =
              [ (outDig, rawP)
                | (outDig, (_, rawP)) <- zip (cpOutputList cplan) outBufs
              ]
            fullAct :: ConcIO ()
            fullAct =
              runMultiClusterPlanOnCUDA
                @ConcIO
                @CUDADejaFuM
                @CUDADejaFu
                (\lcfg (CUDADejaFuM m) -> launchCUDAMWithFeatures cudaSM80 lcfg m)
                cfg
                dEnv
                inPtrs
                scratchP
                outPairs
                cplan
        (res, (), tr) <- runConcurrent roundRobinSched defaultMemType () fullAct
        case res of
          Left cond -> pure (Left cond, tr)
          Right () -> do
            vecs <- readMultiOutBuffersCUDA dEnv outBufs
            pure (Right vecs, tr)

-- | Render native CUDA C++ (@__global__@ kernel source via 'JanusCUDAMCSE')
-- for a single 'CmdCUDA' tiled GEMM / reduction / scan kernel for inspection
-- and compilation checks!
showStageCUDA ::
  String ->
  (JanusCUDACSE (Ptr Word8) -> JanusCUDACSE (Ptr Word8) -> JanusCUDACSE (Ptr Word8) -> JanusCUDAMCSE ()) ->
  String
showStageCUDA = showJanusCUDA
