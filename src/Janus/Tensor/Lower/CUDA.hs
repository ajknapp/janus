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
{-# LANGUAGE TypeOperators #-}

-- | GPU \/ CUDA lowering for @Janus.Tensor@ targeting:
--
-- * **Native GPU CUDA C++ \/ PTX \/ @cuLaunchKernel@** via 'JanusCUDAMCSE'
--   ('evalTensorCUDA', 'evalTensorCUDAOnDevice', 'evalMultiTensorCUDA',
--   'showTensorCUDA') with Rock-cached @nvcc@ + @nvJitLink@ compilation!
-- * **Multi-threaded CPU CUDA simulator** via 'CUDAIOM' ('evalTensorCUDAIO',
--   'evalMultiTensorCUDAIO').
-- * **Systematic concurrency schedule verification** via 'CUDADejaFuM'
--   ('evalTensorCUDADejaFu', 'evalTensorCUDADejaFuWith',
--   'evalMultiTensorCUDADejaFu').
--
-- Every single kernel template is written polymorphically in @CmdCUDA m e@ so
-- the EXACT same Haskell code runs on native GPU hardware, CPU simulator, and
-- DejaFu! Includes Phase-3 MILP-scheduled 2D register-tiled + double-buffered
-- + @cp.async@ GEMMs, CUDA Tensor Core WMMA (TF32 \/ FP16 \/ BF16),
-- bank-conflict-free tiled 2D transposes, Morton Z CTA swizzling, real
-- @__shfl_down_sync@ warp reductions (including 'SIMDPair'), and coalesced
-- 128-bit @float4@\/@double2@ memory streaming.
module Janus.Tensor.Lower.CUDA
  ( -- * CUDA Compilation Configuration
    CUDACompileConfig (..),
    defaultCUDACompileConfig,
    nativeCUDACompileConfig,

    -- * Polymorphic `CmdCUDA` Kernel Templates (Native GPU + CUDAIO + CUDADejaFu!)
    TensorCUDAKernel,
    CUDARunner (..),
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

    -- * Native GPU Execution & Full-Program CUDA C++ Inspection
    evalTensorCUDAOnDevice,
    evalTensorCUDA,
    evalMultiTensorCUDAOnDevice,
    evalMultiTensorCUDA,
    showTensorCUDA,
    showStageCUDA,

    -- * Multi-Stage CPU CUDA Simulator & DejaFu Executors
    evalTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDADejaFuWith,
    evalMultiTensorCUDAIO,
    evalMultiTensorCUDADejaFu,
  )
where

import Control.Concurrent (runInBoundThread)
import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Control.Monad.Writer.Strict (Writer, execWriter, tell)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Kind as K
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, castPtr)
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable (sizeOf), pokeElemOff)
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Backend.C.Build (CBuildConfig)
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
    showJanusCUDAWithBounds,
    withCuDeviceArray,
    withJanusCUDAWithBounds,
  )
import Janus.Backend.C.CUDA.Atomic
  ( CmdAtomicAdd (..),
    CmdAtomicMinMax (..),
  )
import Janus.Backend.C.CUDA.Foreign
  ( CUctx,
    CUdevice,
    CUdeviceptr,
    CUlaunchConfig (..),
    CUstream (..),
    cuCtxSynchronize,
    cuInit,
    cuMemcpyDtoH,
    cuMemcpyHtoD,
    withCuCtx,
    withCuDevice,
  )
import Janus.Backend.C.Hardware
  ( GPUProfile (..),
    HardwareProfile (..),
    MathPrecisionPolicy (..),
    WMMAShape (..),
    a100Profile,
    observeGPUProfile,
  )
import Janus.Backend.C.Target (CUDAFeatures, cudaSM80, observeCUDAFeatures)
import Janus.Command.Cond (CmdCond (..), whenM_)
import qualified Janus.Command.Memory as JM
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..), allocaAligned)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Constraints (withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.Algebra
  ( SomeSemiring (..),
    StandardSR,
    TensorScalar (..),
    TensorSemiring (..),
    TropicalMaxSR,
    TropicalMinSR,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterDeps,
    clusterId,
    clusterInputNames,
    clusterManifestOutputs,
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
import Janus.Tensor.Compile.Layout
  ( TensorLayout (..),
    TriOrder (..),
    layoutIsRowMajor,
    layoutPhysicalSize,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( ClusterSchedule (..),
    GPUMicroSchedule (..),
    TileTraversalOrder (..),
    lookupStepGPUSchedule,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ContractScratchPlan (..),
    ScheduledPlan (..),
    SomeStage (..),
    planContractScratch,
    scheduleNode,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig, defaultPlanConfig)
import Janus.Tensor.Custom (CUDAKernelLowering (..), HShapes (..), HViews (..), KernelPrimSpec (..))
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr,
    HNodeArgs (..),
    IxExpr,
    KernelCall (..),
    MonoidSpec (..),
    RawExpr,
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STSliceOp (..),
    STStmt,
    STTriMask (..),
    STUpdateMode (..),
    Tab,
    buildNode,
    kernelOutDigest,
    materialize,
    rawNodeDigest,
    rawNodeShape,
    stMultiOutDigest,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxIso (..),
    IxKind,
    IxMorph (..),
    IxSet (..),
    SIx,
    evalAffineForwardOrdE,
    evalIsoOrdE,
    evalPrismForwardOrdE,
    isOrdinalIdentityIso,
    sixEvalSize,
  )
import Janus.Tensor.Lower.CPU
  ( HostInput (..),
    HostInputMap,
    LowerEnv (..),
    LoweredMonoid (..),
    SomeExp (..),
    SomeHostOutput (..),
    SomeMTabPtr (..),
    STLowerHooks (..),
    atomicUpdateDigestElemE,
    axisStrides,
    defaultSerialSTHooks,
    digestLayoutInfo,
    evalClusterBindings,
    evalExprE,
    evalIxE,
    evalMonoidEmptyValE,
    evalSTContractUpdateGeneric,
    evalSTReduceSerial,
    evalSTStmtsWithHooks,
    lookupDigestPtr,
    lookupMTabPtr,
    lookupNodePtr,
    lowerBinaryContractLoops,
    lowerBinaryContractWithFns,
    lowerMonoidSpec,
    monoidSpecAtomicUpdate,
    readNodeElemE,
    scalarSubE,
    stStmtsHasParallel,
    writeDigestElemE,
    writeSTRefVal,
  )
import Janus.Tensor.Lower.CPU.BLIS (readPtrWithLayout, writePtrWithLayout)
import Janus.Tensor.Lower.CUDA.Kernels
  ( CUDAIndexMap (..),
    CUDAInputSource (..),
    GemmStrides (..),
    canUseWarpTiledGemmFP32,
    cudaRegTiledGemmKernelFull,
    cudaTiledTransposeBatchedKernelWithIO,
    cudaTiledTransposeKernel,
    cudaVecCopyKernel,
    cudaWMMAGemmTF32MultiWarpWithIO,
    cudaWarpBlockScanAcc,
    cudaWarpReduceVal,
    cudaWarpTiledGemmFP32KernelWithIO,
    gemmStridesToIndexMaps,
    monoidSupportsWarpShfl,
  )
import Janus.Tensor.Lower.Vectorize
  ( Stencil1DMatch (..),
    TiledPermuteNDMatch (..),
    TopReduceMatch (..),
    VecCallbacks (..),
    VecPlan (..),
    VecScalarKind (..),
    analyzeClusterForVec,
    emitClusterForVecStep,
    matchStencil1D,
    matchTiledPermuteND,
    matchTopReduce,
  )
import Janus.Tensor.Types (mkTensorViewWithDims)
import Test.DejaFu.Conc (ConcIO, Condition, MemType, Trace, runConcurrent)
import Test.DejaFu.Schedule (Scheduler, roundRobinSched)
import Test.DejaFu.Settings (defaultMemType)

--------------------------------------------------------------------------------
-- 1. CUDA Compilation Configuration, Launch Geometry, & Universal Runner
--------------------------------------------------------------------------------

data CUDACompileConfig = CUDACompileConfig
  { cudaBlockSize :: !Int,
    cudaTileDim :: !Int,
    cudaPlanConfig :: !PlanConfig,
    cudaFuseConfig :: !FuseConfig,
    cudaOptBackend :: !OptBackend,
    cudaHardwareProfile :: !GPUProfile,
    cudaPrecisionPolicy :: !MathPrecisionPolicy,
    cudaEnableVectorLoads :: !Bool,
    cudaEnableRegisterTiling :: !Bool,
    cudaEnableWMMA :: !Bool,
    cudaScheduleOverride :: !(Maybe ClusterSchedule)
  }

-- | Default configuration tuned for fast CPU CUDA simulation ('CUDAIOM') and
-- DejaFu schedule verification ('CUDADejaFuM') with small block caps.
defaultCUDACompileConfig :: CUDACompileConfig
defaultCUDACompileConfig =
  CUDACompileConfig
    { cudaBlockSize = 32,
      cudaTileDim = 4,
      cudaPlanConfig = defaultPlanConfig,
      cudaFuseConfig = defaultFuseConfig,
      cudaOptBackend = OptClassic,
      cudaHardwareProfile = a100Profile,
      cudaPrecisionPolicy = PrecisionRelaxedAssoc,
      cudaEnableVectorLoads = True,
      cudaEnableRegisterTiling = True,
      cudaEnableWMMA = True,
      cudaScheduleOverride = Nothing
    }

-- | Production configuration tuned for real NVIDIA GPU execution via
-- 'evalTensorCUDA' \/ 'evalTensorCUDAOnDevice' (256-thread CTAs, Phase-1\/2\/3
-- HiGHS ILP optimization calibrated to @gpu@).
nativeCUDACompileConfig :: GPUProfile -> CUDACompileConfig
nativeCUDACompileConfig gpu =
  CUDACompileConfig
    { cudaBlockSize = 256,
      cudaTileDim = 16,
      cudaPlanConfig = defaultPlanConfig,
      cudaFuseConfig = defaultFuseConfig,
      cudaOptBackend = OptILP (defaultGPUILPConfig {ilpHardwareProfile = HWProfileGPU gpu}),
      cudaHardwareProfile = gpu,
      cudaPrecisionPolicy = PrecisionRelaxedAssoc,
      cudaEnableVectorLoads = True,
      cudaEnableRegisterTiling = True,
      cudaEnableWMMA = True,
      cudaScheduleOverride = Nothing
    }

mkLaunch3D :: Int -> Int -> Int -> Int -> Int -> Int -> CUlaunchConfig
mkLaunch3D gX gY gZ bX bY bZ =
  CUlaunchConfig
    { _cuLaunchConfigGridDimX = fromIntegral (max 1 gX),
      _cuLaunchConfigGridDimY = fromIntegral (max 1 gY),
      _cuLaunchConfigGridDimZ = fromIntegral (max 1 gZ),
      _cuLaunchConfigBlockDimX = fromIntegral (max 1 bX),
      _cuLaunchConfigBlockDimY = fromIntegral (max 1 bY),
      _cuLaunchConfigBlockDimZ = fromIntegral (max 1 bZ),
      _cuLaunchConfigSharedMemBytes = 0,
      _cuLaunchConfigStream = CUstream FPtr.nullPtr
    }

mkLaunch2D :: Int -> Int -> Int -> Int -> CUlaunchConfig
mkLaunch2D gX gY bX bY = mkLaunch3D gX gY 1 bX bY 1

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

-- | Uniform device-callable CUDA kernel signature taking device arrays of
-- input pointers, the scratchpad pointer, and device arrays of output pointers.
-- Compiles natively to @__global__ void kernel(uint8_t**, uint8_t*, uint8_t**)@
-- via 'JanusCUDAMCSE' AND executes identically under 'CUDAIOM' & 'CUDADejaFuM'!
type TensorCUDAKernel m e =
  e (Ptr (Ptr Word8)) ->
  e (Ptr Word8) ->
  e (Ptr (Ptr Word8)) ->
  m ()

-- | Backend-agnostic CUDA launch driver decoupling DAG scheduling from
-- native GPU compilation, CUDAIO simulation, DejaFu verification, and CUDA C++
-- source code rendering.
newtype CUDARunner baseM = CUDARunner
  { crLaunch ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      (forall cudaM e. (CmdCUDA cudaM e) => TensorCUDAKernel cudaM e) ->
      baseM ()
  }

-- | Static plan metadata reconstructed into a device-side 'LowerEnv' inside
-- each launched kernel (zero 'Coercible' host-pointer smuggling!).
data CUDAEnvSpec = CUDAEnvSpec
  { cesDimEnv :: !DimEnv,
    cesInputNames :: ![Text.Text],
    cesSlots :: !(Map.Map Digest BufferSlot),
    cesAliases :: !(Map.Map Digest Digest),
    cesRootDigest :: !Digest,
    cesOutputDigests :: ![Digest],
    cesLayouts :: !(Map.Map Digest TensorLayout),
    cesLayoutDims :: !(Map.Map Digest [Int]),
    -- | Optional per-cluster active buffer filters so kernels only load the
    -- global pointer-array entries they actually reference.
    cesActiveInputs :: !(Maybe (Set.Set Text.Text)),
    cesActiveOutputs :: !(Maybe (Set.Set Digest))
  }

-- | Reconstruct 'LowerEnv' inside a device kernel from @(inArr, scratchP, outArr)@.
buildCUDAEnv ::
  forall m e.
  (CmdCUDA m e) =>
  CUDAEnvSpec ->
  e (Ptr (Ptr Word8)) ->
  e (Ptr Word8) ->
  e (Ptr (Ptr Word8)) ->
  m (LowerEnv m e)
buildCUDAEnv spec inArr scratchP outArr =
  withJanusType @(Ptr Word8) @e $ do
    let keepIn nm = maybe True (Set.member nm) (cesActiveInputs spec)
        keepOut dig =
          maybe
            True
            (\s -> Set.member dig s || Set.member (resolveSpecAlias (cesAliases spec) dig) s)
            (cesActiveOutputs spec)
    inPairs <-
      mapM
        ( \(idx, nm) -> do
            p <- JM.peekElemOff inArr (fromIntegral idx)
            pure (nm, p)
        )
        [pair | pair@(_, nm) <- zip [0 :: Int ..] (cesInputNames spec), keepIn nm]
    outPairs <-
      mapM
        ( \(idx, dig) -> do
            p <- JM.peekElemOff outArr (fromIntegral idx)
            pure (dig, p)
        )
        [pair | pair@(_, dig) <- zip [0 :: Int ..] (cesOutputDigests spec), keepOut dig]
    let outMap = Map.fromList outPairs
        rootOutP = Map.findWithDefault scratchP (cesRootDigest spec) outMap
    pure
      LowerEnv
        { leDimEnv = cesDimEnv spec,
          leInputs = Map.fromList inPairs,
          leScratch = scratchP,
          leSlots = cesSlots spec,
          leAliases = cesAliases spec,
          leRootDigest = cesRootDigest spec,
          leRootOut = rootOutP,
          leExtraOuts = outMap,
          leLayouts = cesLayouts spec,
          leLayoutDims = cesLayoutDims spec,
          leIxVars = IM.empty,
          leScalarVars = IM.empty,
          leSTRefs = IM.empty,
          leSTMTabs = IM.empty
        }

-- | Pure host-side buffer handle resolved inside each kernel via 'resolveBufRef'.
data CUDABufRef
  = BufDigest !Digest
  | BufNodeInput !Text.Text
  | BufScratchOff !Int

bufRefOfNode :: Map.Map Digest Digest -> RawNode i a -> CUDABufRef
bufRefOfNode aliases = go
  where
    go :: RawNode j b -> CUDABufRef
    go (NInput _ nm _) = BufNodeInput nm
    go (NAnnotate d _ inner) | Map.member d aliases = go inner
    go (NReindex d (MorphIso iso) inner) | isOrdinalIdentityIso iso && Map.member d aliases = go inner
    go n = BufDigest (rawNodeDigest n)

resolveBufRef ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  LowerEnv m e ->
  CUDABufRef ->
  e (Ptr a)
resolveBufRef env = \case
  BufDigest d -> lookupDigestPtr @a d env
  BufNodeInput nm ->
    withJanusType @a @e $
      case Map.lookup nm (leInputs env) of
        Just rawP -> fromVoidPtr (toVoidPtr rawP)
        Nothing -> error ("CUDA.resolveBufRef: unbound input " <> Text.unpack nm)
  BufScratchOff byteOff ->
    withJanusType @a @e $
      fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral byteOff)))

resolveSpecAlias :: Map.Map Digest Digest -> Digest -> Digest
resolveSpecAlias aliases d =
  case Map.lookup d aliases of
    Just d' | d' /= d -> resolveSpecAlias aliases d'
    _ -> d

specDigestLayoutInfo :: CUDAEnvSpec -> Digest -> Maybe (TensorLayout, [Int])
specDigestLayoutInfo spec dig =
  let d = resolveSpecAlias (cesAliases spec) dig
   in case (Map.lookup d (cesLayouts spec), Map.lookup d (cesLayoutDims spec)) of
        (Just lay, Just dims) | not (layoutIsRowMajor (length dims) lay) -> Just (lay, dims)
        _ -> Nothing

specBufRefLayoutInfo :: CUDAEnvSpec -> CUDABufRef -> Maybe (TensorLayout, [Int])
specBufRefLayoutInfo spec = \case
  BufDigest dig -> specDigestLayoutInfo spec dig
  BufNodeInput _ -> Nothing
  BufScratchOff _ -> Nothing

specPhysicalSize :: CUDAEnvSpec -> Digest -> Int -> Int
specPhysicalSize spec dig nLogical =
  case specDigestLayoutInfo spec dig of
    Just (lay, dims) -> layoutPhysicalSize dims lay
    Nothing -> nLogical

bufRefLayoutInfo :: LowerEnv m e -> CUDABufRef -> Maybe (TensorLayout, [Int])
bufRefLayoutInfo env = \case
  BufDigest dig -> digestLayoutInfo env dig
  BufNodeInput _ -> Nothing
  BufScratchOff _ -> Nothing

readBufRefElemE ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  LowerEnv m e ->
  CUDABufRef ->
  e Int64 ->
  m (e a)
readBufRefElemE env ref =
  readPtrWithLayout (bufRefLayoutInfo env ref) (resolveBufRef @a env ref)

writeBufRefElemE ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  LowerEnv m e ->
  CUDABufRef ->
  e a ->
  e Int64 ->
  m ()
writeBufRefElemE env ref =
  writePtrWithLayout (bufRefLayoutInfo env ref) (resolveBufRef @a env ref)

-- | Helper launching a kernel body that receives the reconstructed 'LowerEnv'
-- with explicit @__launch_bounds__(maxThreadsPerBlock, minBlocksPerSM)@ hints.
launchWithEnvBounds ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  Maybe (Int, Int) ->
  (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> cudaM ()) ->
  baseM ()
launchWithEnvBounds runner envSpec lcfg mBounds body =
  crLaunch runner lcfg mBounds $ \inArr scratchP outArr -> do
    env <- buildCUDAEnv envSpec inArr scratchP outArr
    body env

-- | Helper launching a kernel body that receives the reconstructed 'LowerEnv'.
launchWithEnv ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> cudaM ()) ->
  baseM ()
launchWithEnv runner envSpec lcfg = launchWithEnvBounds runner envSpec lcfg Nothing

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
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
        hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
    rangeHintM hint 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) $ do
        let env' = env {leIxVars = IM.insert ixVar i (leIxVars env)}
        val <- evalExprE env' body
        JM.pokeElemOff outPtr val i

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
              v <- JM.peekElemOff srcPtr (evalIsoOrdE dEnv iso i)
              JM.pokeElemOff dstPtr v i
            MorphPrism p -> do
              v <- JM.peekElemOff srcPtr (evalPrismForwardOrdE dEnv p i)
              JM.pokeElemOff dstPtr v i
            MorphAffine aff -> do
              let (ok, j) = evalAffineForwardOrdE dEnv aff i
              ifThenElseM_
                ok
                (JM.peekElemOff srcPtr j >>= \v -> JM.pokeElemOff dstPtr v i)
                (JM.pokeElemOff dstPtr (scalarZeroE (Proxy @a)) i)

-- | Shared-memory + real @__shfl_down_sync@ warp-shuffle parallel block
-- reduction over ANY reified 'MonoidSpec' (including stateful 'SIMDPair'
-- accumulators such as online single-pass 'LogSumExp'!).
cudaReduceBlockKernel ::
  forall a n m e.
  (CmdCUDA m e, TensorScalar a, KnownNat n) =>
  DimEnv ->
  MonoidSpec a ->
  Proxy n ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaReduceBlockKernel dEnv mon pBlkSz nElems srcPtr outPtr =
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let smemTreeReduce :: Int -> e Int64 -> e (Ptr acc) -> e acc -> m ()
              smemTreeReduce bSz tid smem localAcc = do
                JM.pokeElemOff smem localAcc tid
                syncBlock
                let treeSteps = takeWhile (>= 1) (iterate (`div` 2) (bSz `div` 2))
                forM_ treeSteps $ \half -> do
                  whenM_ (tid `lt` fromIntegral half) $ do
                    aVal <- JM.peekElemOff smem tid
                    bVal <- JM.peekElemOff smem (tid + fromIntegral half)
                    comb <- combineM dEnv aVal bVal
                    JM.pokeElemOff smem comb tid
                  syncBlock
                whenM_ (tid `eq` 0) $ do
                  fin <- JM.peekElemOff smem 0
                  outVal <- finalizeM dEnv fin
                  poke outPtr outVal
          let blkSz = fromIntegral (natVal pBlkSz) :: Int
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              nE = fromIntegral nElems :: e Int64
          withSharedArray pBlkSz $ \(smem :: e (Ptr acc)) -> do
            -- Grid-stride thread-local accumulation
            accRef <- emptyM dEnv >>= newRef
            let stride = fromIntegral blkSz :: e Int64
                iters = (nE + stride - 1) `quotient` stride
            rangeM 0 iters $ \k -> do
              let idx = tid + k * stride
              whenM_ (idx `lt` nE) $ do
                v <- JM.peekElemOff srcPtr idx
                cur <- readRef accRef
                inj <- injectM dEnv v
                nxt <- combineM dEnv cur inj
                writeRef accRef nxt
            localAcc <- readRef accRef
            if blkSz >= 32 && blkSz `mod` 32 == 0
              then do
                -- Warp-shuffle fast path: 32-lane __shfl_down_sync eliminates 5 block barriers!
                (didWarp, warpAcc) <- cudaWarpReduceVal @acc (combineM dEnv) localAcc
                if didWarp
                  then do
                    let laneId = tid `remainder` 32
                        warpId = tid `quotient` 32
                        nWarps = blkSz `div` 32
                    whenM_ (laneId `eq` 0) $
                      JM.pokeElemOff smem warpAcc warpId
                    syncBlock
                    let warpSteps = takeWhile (>= 1) (iterate (`div` 2) (nextPow2 nWarps `div` 2))
                    forM_ warpSteps $ \half -> do
                      whenM_ ((tid `lt` fromIntegral half) `land` ((tid + fromIntegral half) `lt` fromIntegral nWarps)) $ do
                        aVal <- JM.peekElemOff smem tid
                        bVal <- JM.peekElemOff smem (tid + fromIntegral half)
                        comb <- combineM dEnv aVal bVal
                        JM.pokeElemOff smem comb tid
                      syncBlock
                    whenM_ (tid `eq` 0) $ do
                      fin <- JM.peekElemOff smem 0
                      outVal <- finalizeM dEnv fin
                      poke outPtr outVal
                  else smemTreeReduce blkSz tid smem localAcc
              else smemTreeReduce blkSz tid smem localAcc

-- | Parallel block-level inclusive prefix scan over ANY reified 'MonoidSpec'
-- (including non-commutative monoids and stateful 'SIMDPair' accumulators like
-- 'LogSumExp'!) using double-buffered Hillis-Steele shared-memory steps.
cudaAssocScanBlockKernel ::
  forall a n m e.
  (CmdCUDA m e, TensorScalar a, KnownNat n) =>
  DimEnv ->
  MonoidSpec a ->
  Proxy n ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaAssocScanBlockKernel dEnv mon pCap nElems srcPtr dstPtr =
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let cap = fromIntegral (natVal pCap) :: Int
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              nE = fromIntegral nElems :: e Int64
          withSharedArray pCap $ \(sA :: e (Ptr acc)) ->
            withSharedArray pCap $ \(sB :: e (Ptr acc)) -> do
              ifThenElseM_
                (tid `lt` nE)
                (JM.peekElemOff srcPtr tid >>= injectM dEnv >>= \inj -> JM.pokeElemOff sA inj tid)
                (emptyM dEnv >>= \z -> JM.pokeElemOff sA z tid)
              syncBlock
              let offsets = takeWhile (< cap) (iterate (* 2) (1 :: Int))
                  goSteps :: Bool -> [Int] -> m Bool
                  goSteps inA [] = pure inA
                  goSteps inA (off : rest) = do
                    let srcS = if inA then sA else sB
                        dstS = if inA then sB else sA
                    cur <- JM.peekElemOff srcS tid
                    ifThenElseM_
                      (tid `ge` fromIntegral off)
                      ( do
                          prev <- JM.peekElemOff srcS (tid - fromIntegral off)
                          comb <- combineM dEnv prev cur
                          JM.pokeElemOff dstS comb tid
                      )
                      (JM.pokeElemOff dstS cur tid)
                    syncBlock
                    goSteps (not inA) rest
              finalInA <- goSteps True offsets
              whenM_ (tid `lt` nE) $ do
                accVal <- if finalInA then JM.peekElemOff sA tid else JM.peekElemOff sB tid
                fin <- finalizeM dEnv accVal
                JM.pokeElemOff dstPtr fin tid

-- | Parallel 'NScatter' kernel over ANY commutative 'MonoidSpec' using
-- 'monoidSpecAtomicUpdate' (native CUDA atomics for Add\/Max\/Min + generic
-- lock-free @atomicCAS@ for arbitrary user commutative monoids!).
cudaScatterKernel ::
  forall i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  Int ->
  Int ->
  IxExpr i ->
  RawExpr a ->
  e (Ptr a) ->
  LowerEnv m e ->
  m ()
cudaScatterKernel mon nSrc srcVar dstIx valE outPtr env =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nS = fromIntegral nSrc :: e Int64
        iters = (nS + stride - 1) `quotient` stride
        dEnv = leDimEnv env
    rangeM 0 iters $ \k -> do
      let j = tid0 + k * stride
      whenM_ (j `lt` nS) $ do
        let env' = env {leIxVars = IM.insert srcVar j (leIxVars env)}
        dstOrd <- evalIxE env' dstIx
        val <- evalExprE env' valE
        monoidSpecAtomicUpdate dEnv mon (ptrIndex outPtr dstOrd) val

-- | Shared-memory tiled 2D semiring GEMM kernel @C[M,N] = A[M,K] ⋆_sr B[K,N]@.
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
            (JM.peekElemOff aPtr (row * kE + aCol) >>= \v -> JM.pokeElemOff sA v sIdx)
            (JM.pokeElemOff sA (semiringZero pSR (Proxy @a)) sIdx)
          ifThenElseM_
            ((bRow `lt` kE) `land` (col `lt` nE))
            (JM.peekElemOff bPtr (bRow * nE + col) >>= \v -> JM.pokeElemOff sB v sIdx)
            (JM.pokeElemOff sB (semiringZero pSR (Proxy @a)) sIdx)
          syncBlock
          rangeHintM (LoopHint {lhUnroll = Just (min 8 tDim), lhIvdep = True, lhStep = 1}) 0 tE $ \kk -> do
            let globalK = tileIdx * tE + kk
            whenM_ (globalK `lt` kE) $ do
              va <- JM.peekElemOff sA (ty * tE + kk)
              vb <- JM.peekElemOff sB (kk * tE + tx)
              cur <- readRef accRef
              writeRef accRef (semiringFMA pSR cur va vb)
          syncBlock
        whenM_ ((row `lt` mE) `land` (col `lt` nE)) $ do
          fin <- readRef accRef
          JM.pokeElemOff cPtr fin (row * nE + col)

-- | General grid-stride binary semiring contraction kernel for arbitrary rank
-- and arbitrary 'TensorSemiring'.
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
-- 3. Multi-Stage Plan Execution via Universal `CUDARunner`
--------------------------------------------------------------------------------

-- | Collapse a possibly multi-axis group (e.g., 4D attention @[B, H]@ or fused
-- @[M1, M2]@) into a single affine base stride whenever the axes are contiguous
-- in row-major order inside the given operand stride map.
groupContigStride :: IM.IntMap Int -> [Int] -> IM.IntMap Int -> Maybe Int
groupContigStride _ [] _ = Just 0
groupContigStride _ [ax] opS = Just (IM.findWithDefault 0 ax opS)
groupContigStride verts axes opS =
  let strides = [IM.findWithDefault 0 ax opS | ax <- axes]
      dims = [IM.findWithDefault 1 ax verts | ax <- axes]
      ok =
        and
          [ sPrev == sNext * dNext
            | (sPrev, (sNext, dNext)) <- zip strides (drop 1 (zip strides dims))
          ]
   in if ok then Just (last strides) else Nothing

extractGemmStrides :: IM.IntMap Int -> BinaryStepMeta -> Maybe GemmStrides
extractGemmStrides verts meta
  | null (bsM meta) || null (bsN meta) || null (bsK meta) = Nothing
  | otherwise =
      let lhsS = axisStrides verts (bsLhsLabels meta)
          rhsS = axisStrides verts (bsRhsLabels meta)
          outS = axisStrides verts (bsOutLabels meta)
          bDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsBatch meta)
          mDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsM meta)
          nDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsN meta)
          kDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
       in if mDim >= 1 && nDim >= 1 && kDim >= 1
            then do
              sAB <- groupContigStride verts (bsBatch meta) lhsS
              sAM <- groupContigStride verts (bsM meta) lhsS
              sAK <- groupContigStride verts (bsK meta) lhsS
              sBB <- groupContigStride verts (bsBatch meta) rhsS
              sBK <- groupContigStride verts (bsK meta) rhsS
              sBN <- groupContigStride verts (bsN meta) rhsS
              sCB <- groupContigStride verts (bsBatch meta) outS
              sCM <- groupContigStride verts (bsM meta) outS
              sCN <- groupContigStride verts (bsN meta) outS
              pure
                GemmStrides
                  { gsBatch = bDim,
                    gsM = mDim,
                    gsN = nDim,
                    gsK = kDim,
                    gsStrideAB = sAB,
                    gsStrideAM = sAM,
                    gsStrideAK = sAK,
                    gsStrideBB = sBB,
                    gsStrideBK = sBK,
                    gsStrideBN = sBN,
                    gsStrideCB = sCB,
                    gsStrideCM = sCM,
                    gsStrideCN = sCN
                  }
            else Nothing

-- | Detect a square @[M, N]@ or batched @[B, M, N]@ packed-triangular output
-- layout so GPU contraction kernels can skip ~50% of off-triangle CTAs and writes.
detectTriOutCUDA :: CUDAContractGeometry -> Maybe (TensorLayout, [Int]) -> Maybe TriOrder
detectTriOutCUDA geom mLay = case mLay of
  Just (LayoutPackedTriangular [rAx, cAx] bAxs triOrd _ _, dimsC)
    | ccgM geom == ccgN geom
        && length (bsM (ccgMeta geom)) == 1
        && length (bsN (ccgMeta geom)) == 1
        && ( (rAx == 0 && cAx == 1 && null bAxs && length dimsC == 2)
               || (rAx == 1 && cAx == 2 && bAxs == [0] && length dimsC == 3)
           ) ->
        Just triOrd
  _ -> Nothing

data CUDAContractGeometry = CUDAContractGeometry
  { ccgBatch :: !Int,
    ccgM :: !Int,
    ccgN :: !Int,
    ccgK :: !Int,
    ccgGemmStrides :: !(Maybe GemmStrides),
    ccgLhsStrides :: !(IM.IntMap Int),
    ccgRhsStrides :: !(IM.IntMap Int),
    ccgOutStrides :: !(IM.IntMap Int),
    ccgVerts :: !(IM.IntMap Int),
    ccgMeta :: !BinaryStepMeta
  }

extractCUDAContractGeometry :: IM.IntMap Int -> BinaryStepMeta -> Maybe CUDAContractGeometry
extractCUDAContractGeometry verts meta
  | null (bsM meta) || null (bsN meta) || null (bsK meta) = Nothing
  | otherwise =
      let bDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsBatch meta)
          mDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsM meta)
          nDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsN meta)
          kDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
       in if mDim >= 1 && nDim >= 1 && kDim >= 1
            then
              Just
                CUDAContractGeometry
                  { ccgBatch = bDim,
                    ccgM = mDim,
                    ccgN = nDim,
                    ccgK = kDim,
                    ccgGemmStrides = extractGemmStrides verts meta,
                    ccgLhsStrides = axisStrides verts (bsLhsLabels meta),
                    ccgRhsStrides = axisStrides verts (bsRhsLabels meta),
                    ccgOutStrides = axisStrides verts (bsOutLabels meta),
                    ccgVerts = verts,
                    ccgMeta = meta
                  }
            else Nothing

linearizeComposite ::
  forall e.
  (ExpIntegral e Int64, Num (e Int64)) =>
  IM.IntMap Int ->
  [Int] ->
  IM.IntMap Int ->
  e Int64 ->
  e Int64
linearizeComposite _ [] _ _ = 0
linearizeComposite _ [ax] opStrides idx =
  case IM.findWithDefault 0 ax opStrides of
    0 -> 0
    1 -> idx
    s -> idx * fromIntegral s
linearizeComposite verts axes opStrides idx =
  let compS = axisStrides verts axes
   in foldr
        ( \ax acc ->
            let d = IM.findWithDefault 1 ax verts
                cS = IM.findWithDefault 1 ax compS
                oS = IM.findWithDefault 0 ax opStrides
             in if oS == 0 || d <= 1
                  then acc
                  else
                    let q = if cS == 1 then idx else idx `quotient` fromIntegral cS
                        coord = q `remainder` fromIntegral d
                        term = if oS == 1 then coord else coord * fromIntegral oS
                     in acc + term
        )
        (0 :: e Int64)
        axes

geometryIndexMaps ::
  forall e.
  (ExpIntegral e Int64, Num (e Int64)) =>
  CUDAContractGeometry ->
  (CUDAIndexMap e, CUDAIndexMap e)
geometryIndexMaps geom =
  case ccgGemmStrides geom of
    Just gs -> gemmStridesToIndexMaps gs
    Nothing ->
      let verts = ccgVerts geom
          meta = ccgMeta geom
          lhsS = ccgLhsStrides geom
          rhsS = ccgRhsStrides geom
       in ( CUDAIndexMap
              { cimBatchOff = linearizeComposite verts (bsBatch meta) lhsS,
                cimRowOff = linearizeComposite verts (bsM meta) lhsS,
                cimColOff = linearizeComposite verts (bsK meta) lhsS,
                cimAffine = Nothing
              },
            CUDAIndexMap
              { cimBatchOff = linearizeComposite verts (bsBatch meta) rhsS,
                cimRowOff = linearizeComposite verts (bsK meta) rhsS,
                cimColOff = linearizeComposite verts (bsN meta) rhsS,
                cimAffine = Nothing
              }
          )

geometryOutOffset ::
  forall e.
  (ExpIntegral e Int64, Num (e Int64)) =>
  CUDAContractGeometry ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64
geometryOutOffset geom bIdx mIdx nIdx =
  case ccgGemmStrides geom of
    Just gs ->
      bIdx * fromIntegral (gsStrideCB gs)
        + mIdx * fromIntegral (gsStrideCM gs)
        + nIdx * fromIntegral (gsStrideCN gs)
    Nothing ->
      let verts = ccgVerts geom
          meta = ccgMeta geom
          outS = ccgOutStrides geom
       in linearizeComposite verts (bsBatch meta) outS bIdx
            + linearizeComposite verts (bsM meta) outS mIdx
            + linearizeComposite verts (bsN meta) outS nIdx

-- | Optional Split-K accumulation target for 'launchGemmStepCUDAWithIO':
-- direct atomic accumulation into a contiguous output buffer ('SplitKDirect')
-- or 2-stage Split-K atomic accumulation followed by a fused epilogue pass
-- ('SplitKWithEpilogue') with zero extra scratchpad allocation.
data SplitKTarget a
  = SplitKNone
  | SplitKDirect !CUDABufRef
  | SplitKWithEpilogue !CUDABufRef (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> e Int64 -> e a -> cudaM ())

-- | Launch a generalized batched\/transposed\/multi-axis GEMM step with
-- optional virtual 'NFor' operand prologues via multi-warp WMMA TF32 (when
-- eligible and allowed by 'MathPrecisionPolicy'), 128×128 warp-tiled FP32 GEMM,
-- or 2D register-tiled + double-buffered + 16-byte @cp.async@ + generalized
-- Split-K (FP32\/FP64\/Tropical + fused epilogues) + triangular-skipping GEMM!
launchGemmStepCUDAWithIO ::
  forall sr a baseM.
  (Monad baseM, TensorSemiring sr a) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe GPUMicroSchedule ->
  Proxy sr ->
  CUDAContractGeometry ->
  Maybe TriOrder -> -- Optional packed-triangular CTA & cell skipping
  (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> CUDAInputSource cudaM e a) -> -- A source
  (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> CUDAInputSource cudaM e a) -> -- B source
  Maybe CUDABufRef -> -- Optional direct output buffer (enables STG.E.128)
  SplitKTarget a -> -- Optional direct or 2-stage epilogue Split-K target
  (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> e Int64 -> e Int64 -> e Int64 -> e a -> cudaM ()) -> -- writeOut(env, b, m, n, val)
  baseM ()
launchGemmStepCUDAWithIO runner envSpec cfg mSched pSR geom mTriOut mkA mkB mDirectOutRef splitKTarget writeOut = do
  let gpu = cudaHardwareProfile cfg
      trav = maybe TravMortonZ gmsTileTraversal mSched
      bDim = ccgBatch geom
      mDim = ccgM geom
      nDim = ccgN geom
      kDim = ccgK geom
      hasTf32Shape = any (\s -> wmmaElemTag s == "tf32") (gpuWMMAShapes gpu)
      schedAllowsWmma = maybe True (\gs -> isJust (gmsUseWMMA gs)) mSched
      wantWmmaTf32 =
        cudaEnableWMMA cfg
          && cudaPrecisionPolicy cfg == PrecisionAllowTF32
          && hasTf32Shape
          && schedAllowsWmma
          && mDim >= 8
          && nDim >= 8
          && kDim >= 8
      mWarpGS = case (mTriOut, ccgGemmStrides geom) of
        (Nothing, Just gs)
          | cudaBlockSize cfg >= 256
              && cudaEnableVectorLoads cfg
              && maybe 1 gmsSplitK mSched <= 1
              && canUseWarpTiledGemmFP32 gs ->
              Just gs
        _ -> Nothing
  case (wantWmmaTf32, mWarpGS, eqT @sr @StandardSR, eqT @a @Float) of
    (True, _, Just Refl, Just Refl) -> do
      -- Multi-warp CTA WMMA TF32 with register-persistent accumulator across the
      -- entire K-loop: 2x2 warps (128 threads, 32x32) or 4x2 warps (256 threads,
      -- 64x32) when cudaBlockSize permits, scaling down cleanly to 1x1 warp (32
      -- threads) for lightweight CUDAIO / DejaFu simulation configs.
      let maxThr = max 32 (cudaBlockSize cfg)
          (warpsM, warpsN)
            | maxThr >= 256 && mDim >= 64 && nDim >= 32 = (4, 2)
            | maxThr >= 128 && mDim >= 32 && nDim >= 32 = (2, 2)
            | maxThr >= 64 && mDim >= 32 = (2, 1)
            | maxThr >= 64 && nDim >= 32 = (1, 2)
            | otherwise = (1, 1)
          nWarps = warpsM * warpsN
          bmW = 16 * warpsM
          bnW = 16 * warpsN
          bkSteps = if kDim >= 16 && nWarps >= 2 then 2 else 1
          bkW = 8 * bkSteps
          padW = if nWarps >= 2 then 4 else 0
          useDbW = maybe False gmsDoubleBuffer mSched && kDim >= 2 * bkW
          useCpW = maybe False gmsUseCpAsync mSched && useDbW && gpuSupportsCpAsync gpu
          stagesW = if useDbW then 2 else 1
          smemAW = stagesW * bmW * (bkW + padW)
          smemBW = stagesW * bkW * (bnW + padW)
          smemCW = nWarps * 256
          gX = max 1 ((nDim + bnW - 1) `div` bnW)
          gY = max 1 ((mDim + bmW - 1) `div` bmW)
          gZ = max 1 bDim
          lcfg = mkLaunch3D gX gY gZ (32 * nWarps) 1 1
          mWmmaBounds = fmap (\gs -> (32 * nWarps, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched
      case (someNatVal (fromIntegral smemAW), someNatVal (fromIntegral smemBW), someNatVal (fromIntegral smemCW)) of
        (SomeNat pSA, SomeNat pSB, SomeNat pSC) ->
          launchWithEnvBounds runner envSpec lcfg mWmmaBounds $ \env ->
            let (aMap, bMap) = geometryIndexMaps geom
             in cudaWMMAGemmTF32MultiWarpWithIO
                  pSA
                  pSB
                  pSC
                  trav
                  mTriOut
                  warpsM
                  warpsN
                  bkSteps
                  padW
                  useDbW
                  useCpW
                  mDim
                  nDim
                  kDim
                  aMap
                  bMap
                  (mkA env)
                  (mkB env)
                  (writeOut env)
    (False, Just gs, Just Refl, Just Refl) -> do
      let gX = max 1 ((nDim + 127) `div` 128)
          gY = max 1 ((mDim + 127) `div` 128)
          gZ = max 1 bDim
          lcfg = mkLaunch3D gX gY gZ 256 1 1
      launchWithEnvBounds runner envSpec lcfg (Just (256, 2)) $ \env ->
        cudaWarpTiledGemmFP32KernelWithIO
          trav
          gs
          (mkA env)
          (mkB env)
          (fmap (resolveBufRef @Float env) mDirectOutRef)
          (writeOut env)
    _ -> do
      -- Derive register-tiled geometry from Phase-3 GPUMicroSchedule, clamped
      -- by cudaBlockSize cfg so simulator/DejaFu configs stay fast while native
      -- GPU configs unlock full 16x16 (256-thread) register-tiled CTAs, BK=32,
      -- 16-byte cp.async.cg, Split-K (FP32/FP64/Tropical + fused epilogues),
      -- triangular CTA skipping, K-unroll, and __launch_bounds__!
      let maxThreads = max 4 (cudaBlockSize cfg)
          (rawBx, rawBy) = maybe (min 16 (max 2 (cudaTileDim cfg)), min 16 (max 2 (cudaTileDim cfg))) (\(x, y, _) -> (x, y)) (gmsBlockDims <$> mSched)
          (bx, by) = clampBlock2D maxThreads rawBx rawBy
          maxRegT = if maxThreads >= 128 then 8 else 4
          (tmRaw, tnRaw) = case gmsThreadTile <$> mSched of
            Just (t0 : t1 : _) -> (max 1 (min maxRegT t0), max 1 (min maxRegT t1))
            _ -> if maxThreads >= 64 then (4, 4) else (2, 2)
          tm = if mDim < by * tmRaw then max 1 (min tmRaw ((mDim + by - 1) `div` by)) else tmRaw
          tn = if nDim < bx * tnRaw then max 1 (min tnRaw ((nDim + bx - 1) `div` bx)) else tnRaw
          bm = by * tm
          bn = bx * tn
          padRaw = maybe 1 gmsSmemPad mSched
          elemBytes = sizeOf (undefined :: a)
          vec16Elems = if elemBytes > 0 && 16 `mod` elemBytes == 0 then 16 `div` elemBytes else 1
          bkCand = max 4 (min 32 (maybe (max 4 (cudaTileDim cfg)) gmsKTile mSched))
          useDb0 = maybe False gmsDoubleBuffer mSched && kDim >= 2 * bkCand
          useCpCand = maybe False gmsUseCpAsync mSched && useDb0 && gpuSupportsCpAsync gpu
          -- Align smemPad to 16-byte vector width when cp.async.cg is active
          pad =
            if useCpCand && vec16Elems >= 2 && bkCand `mod` vec16Elems == 0 && bn `mod` vec16Elems == 0
              then ((max 1 padRaw + vec16Elems - 1) `div` vec16Elems) * vec16Elems
              else padRaw
          smemBytesFor bkT st = st * (bm * (bkT + pad) + bkT * (bn + pad)) * elemBytes
          bk =
            if smemBytesFor bkCand (if useDb0 then 2 else 1) <= gpuSmemPerBlockBytes gpu
              then bkCand
              else min 16 bkCand
          useDb = maybe False gmsDoubleBuffer mSched && kDim >= 2 * bk && smemBytesFor bk 2 <= gpuSmemPerBlockBytes gpu
          useCpA = maybe False gmsUseCpAsync mSched && useDb && gpuSupportsCpAsync gpu
          unrollK = max 1 (min 8 (maybe (min 8 bk) gmsUnrollK mSched))
          stages = if useDb then 2 else 1
          smemAElems = stages * bm * (bk + pad)
          smemBElems = stages * bk * (bn + pad)
          gX = max 1 ((nDim + bn - 1) `div` bn)
          gY = max 1 ((mDim + bm - 1) `div` bm)
          nKTiles = (kDim + bk - 1) `div` bk
          rawSk = max 1 (min 4 (maybe 1 gmsSplitK mSched))
          mBounds = fmap (\gs -> (bx * by, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched
          splitKContigOk =
            case (mTriOut, ccgGemmStrides geom) of
              (Nothing, Just gs) ->
                rawSk > 1 && nKTiles >= rawSk && gsStrideCM gs == nDim && gsStrideCN gs == 1
              _ -> False
          splitKTargetEff =
            if splitKContigOk then splitKTarget else SplitKNone
          runAtomicSplitK ::
            (forall cudaM e. (CmdCUDA cudaM e) => e (Ptr a) -> e a -> cudaM ()) ->
            SplitKTarget a ->
            baseM ()
          runAtomicSplitK atomicUpd tgt =
            case tgt of
              SplitKNone -> runSingleK
              SplitKDirect accRef -> runSplitKStage1 atomicUpd accRef
              SplitKWithEpilogue accRef epFn -> do
                runSplitKStage1 atomicUpd accRef
                let totalOutElems = bDim * mDim * nDim
                launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) totalOutElems) $ \(env :: LowerEnv cudaM e) ->
                  withJanusType @a @e $ do
                    (tid0, stride) <- globalThreadId1D
                    let nE = fromIntegral totalOutElems
                        iters = (nE + stride - 1) `quotient` stride
                        accPtr = resolveBufRef @a env accRef
                    rangeM 0 iters $ \k -> do
                      let idx = tid0 + k * stride
                      whenM_ (idx `lt` nE) $ do
                        v <- JM.peekElemOff accPtr idx
                        epFn env idx v
          runSplitKStage1 ::
            (forall cudaM e. (CmdCUDA cudaM e) => e (Ptr a) -> e a -> cudaM ()) ->
            CUDABufRef ->
            baseM ()
          runSplitKStage1 atomicUpd accRef = do
            let totalOutElems = bDim * mDim * nDim
                lcfgSk = mkLaunch3D gX gY (max 1 (bDim * rawSk)) bx by 1
            launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) totalOutElems) $ \env ->
              cudaFillValKernel @a (pure (semiringZero pSR (Proxy @a))) totalOutElems (resolveBufRef @a env accRef)
            case (someNatVal (fromIntegral smemAElems), someNatVal (fromIntegral smemBElems)) of
              (SomeNat pSmemA, SomeNat pSmemB) ->
                launchWithEnvBounds runner envSpec lcfgSk mBounds $ \env ->
                  let (aMap, bMap) = geometryIndexMaps geom
                      outPtr = resolveBufRef @a env accRef
                      outBatchStride = fromIntegral (mDim * nDim)
                      outRowStride = fromIntegral nDim
                      atomicWriteOut _ bI mI nI val =
                        let off = bI * outBatchStride + mI * outRowStride + nI
                         in atomicUpd (ptrIndex outPtr off) val
                   in cudaRegTiledGemmKernelFull
                        pSR
                        pSmemA
                        pSmemB
                        trav
                        Nothing
                        bx
                        by
                        tm
                        tn
                        bk
                        unrollK
                        rawSk
                        pad
                        useDb
                        useCpA
                        mDim
                        nDim
                        kDim
                        aMap
                        bMap
                        (mkA env)
                        (mkB env)
                        atomicWriteOut
          runSingleK =
            let lcfg1 = mkLaunch3D gX gY (max 1 bDim) bx by 1
             in case (someNatVal (fromIntegral smemAElems), someNatVal (fromIntegral smemBElems)) of
                  (SomeNat pSmemA, SomeNat pSmemB) ->
                    launchWithEnvBounds runner envSpec lcfg1 mBounds $ \env ->
                      let (aMap, bMap) = geometryIndexMaps geom
                       in cudaRegTiledGemmKernelFull
                            pSR
                            pSmemA
                            pSmemB
                            trav
                            mTriOut
                            bx
                            by
                            tm
                            tn
                            bk
                            unrollK
                            1
                            pad
                            useDb
                            useCpA
                            mDim
                            nDim
                            kDim
                            aMap
                            bMap
                            (mkA env)
                            (mkB env)
                            (\_ bI mI nI val -> writeOut env bI mI nI val)
      case splitKTargetEff of
        SplitKNone -> runSingleK
        _ ->
          case (eqT @sr @StandardSR, eqT @sr @TropicalMaxSR, eqT @sr @TropicalMinSR, eqT @a @Float, eqT @a @Double) of
            (Just Refl, _, _, Just Refl, _) -> runAtomicSplitK (\p v -> atomicAddPtr p v >> pure ()) splitKTargetEff
            (Just Refl, _, _, _, Just Refl) -> runAtomicSplitK (\p v -> atomicAddPtr p v >> pure ()) splitKTargetEff
            (_, Just Refl, _, Just Refl, _) -> runAtomicSplitK (\p v -> atomicMaxPtr p v >> pure ()) splitKTargetEff
            (_, Just Refl, _, _, Just Refl) -> runAtomicSplitK (\p v -> atomicMaxPtr p v >> pure ()) splitKTargetEff
            (_, _, Just Refl, Just Refl, _) -> runAtomicSplitK (\p v -> atomicMinPtr p v >> pure ()) splitKTargetEff
            (_, _, Just Refl, _, Just Refl) -> runAtomicSplitK (\p v -> atomicMinPtr p v >> pure ()) splitKTargetEff
            _ -> runSingleK
  where
    clampBlock2D maxT x0 y0 =
      let go x y
            | x * y <= maxT = (max 1 x, max 1 y)
            | x >= y && x > 1 = go (x `div` 2) y
            | y > 1 = go x (y `div` 2)
            | otherwise = (1, 1)
       in go (max 1 x0) (max 1 y0)

runPlanWithRunner ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  ScheduledPlan ->
  baseM ()
runPlanWithRunner runner cfg dEnv inputNames plan = do
  let interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      envSpec =
        CUDAEnvSpec
          { cesDimEnv = dEnv,
            cesInputNames = inputNames,
            cesSlots = spSlots plan,
            cesAliases = Map.empty,
            cesRootDigest = spRootDigest plan,
            cesOutputDigests = [spRootDigest plan],
            cesLayouts = Map.empty,
            cesLayoutDims = Map.empty,
            cesActiveInputs = Nothing,
            cesActiveOutputs = Nothing
          }
  forM_ (spStages plan) $ \stg ->
    launchStage runner envSpec cfg dEnv extraBaseOff stg

launchStage ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  Int ->
  SomeStage ->
  baseM ()
launchStage runner envSpec _ dEnv extraBaseOff (SomeKernelStage callD call _ _) =
  let spec = kcSpec call
   in case kpLowerCUDA spec of
        Just (CUDAKernelLowering mkL body) ->
          launchWithEnv runner envSpec (mkL dEnv) $ \env ->
            let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
             in body extraBuf (gatherHViewsCUDA env (kcArgs call)) (gatherOutHViewsCUDA env callD (kpOutShapes spec))
        Nothing ->
          error ("launchStage: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
launchStage runner envSpec cfg _ extraBaseOff (SomeSTMultiStage callD call _ _) =
  launchSTBlockCUDA runner envSpec cfg (smcStmts call) $ \hooks blkSz env -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
    (env', _) <- evalSTStmtsWithHooks hooks extraBuf 0 env IM.empty (smcStmts call)
    copySTMultiOutsCUDACoop blkSz callD (smcOuts call) env'
launchStage runner envSpec cfg dEnv extraBaseOff (SomeStage _ node nElems _ mTree _) =
  case node of
    NInput {} -> pure ()
    NAnnotate _ _ inner ->
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env ->
        if cudaEnableVectorLoads cfg
          then cudaVecCopyKernel nElems (lookupNodePtr inner env) (lookupNodePtr node env)
          else cudaCopyKernel nElems (lookupNodePtr inner env) (lookupNodePtr node env)
    NFor _ _ v body ->
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env ->
        cudaForKernel nElems v body (lookupNodePtr node env) env
    NReindex _ morph inner ->
      case morph of
        MorphIso (IsoSwap sa sb)
          | sixEvalSize dEnv sa >= 16 && sixEvalSize dEnv sb >= 16 ->
              let rows = sixEvalSize dEnv sb
                  cols = sixEvalSize dEnv sa
                  tDim = if cudaBlockSize cfg >= 128 then 16 else 8
                  blkRows = min tDim (max 1 (cudaBlockSize cfg `div` tDim))
                  gX = max 1 ((cols + tDim - 1) `div` tDim)
                  gY = max 1 ((rows + tDim - 1) `div` tDim)
                  smemSz = tDim * (tDim + 1)
                  trav = if rows * cols >= 16384 then TravMortonZ else TravRowMajor
               in case someNatVal (fromIntegral smemSz) of
                    SomeNat pSmem ->
                      launchWithEnv runner envSpec (mkLaunch2D gX gY tDim blkRows) $ \env ->
                        cudaTiledTransposeKernel
                          pSmem
                          trav
                          tDim
                          blkRows
                          rows
                          cols
                          (lookupNodePtr inner env)
                          (lookupNodePtr node env)
        _ ->
          launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env ->
            cudaReindexKernel nElems dEnv morph (lookupNodePtr inner env) (lookupNodePtr node env)
    NScatter _ mon _ sj v dstIx valE -> do
      let nSrc = sixEvalSize dEnv sj
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env ->
        cudaFillZeroKernel dEnv mon nElems (lookupNodePtr node env)
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nSrc) $ \env ->
        cudaScatterKernel mon nSrc v dstIx valE (lookupNodePtr node env) env
    NRunAccum _ mon _ (AccumProgram stms) -> do
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env ->
        cudaFillZeroKernel dEnv mon nElems (lookupNodePtr node env)
      launchAccumCUDA runner envSpec cfg dEnv mon (bufRefOfNode (cesAliases envSpec) node) stms
    NRunST _ _ (STProgram stms resId) ->
      launchSTBlockCUDA runner envSpec cfg stms $ \hooks blkSz env -> do
        let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        (env', _) <- evalSTStmtsWithHooks hooks extraBuf 0 env IM.empty stms
        copyMTabCUDACoop blkSz resId (lookupNodePtr node env) env' nElems
    NRunSTOut _ call _ ->
      launchSTBlockCUDA runner envSpec cfg (smcStmts call) $ \hooks blkSz env -> do
        let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        (env', _) <- evalSTStmtsWithHooks hooks extraBuf 0 env IM.empty (smcStmts call)
        copySTMultiOutsCUDACoop blkSz (smcDigest call) (smcOuts call) env'
    NScan _ _ initE xs cVar xVar stepE ->
      launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env ->
        cudaScanSerialKernel nElems initE (lookupNodePtr xs env) (lookupNodePtr node env) cVar xVar stepE env
    NAssocScan _ mon _ (xs :: RawNode scanI scanA) ->
      let blkCap = max 4 (min 1024 (nextPow2 (max 4 (cudaBlockSize cfg))))
       in if nElems <= blkCap
            then
              let cap = nextPow2 (max 1 nElems)
               in case someNatVal (fromIntegral cap) of
                    SomeNat pCap ->
                      launchWithEnv runner envSpec (mkLaunch2D 1 1 cap 1) $ \env ->
                        cudaAssocScanBlockKernel dEnv mon pCap nElems (lookupNodePtr xs env) (lookupNodePtr node env)
            else
              launchMultiBlockKoggeStoneCUDA @scanA
                runner
                envSpec
                dEnv
                blkCap
                mon
                nElems
                (bufRefOfNode (cesAliases envSpec) xs)
                (bufRefOfNode (cesAliases envSpec) node)
                extraBaseOff
    NContract _ (SomeSemiring (pSR :: Proxy sr)) spec ->
      let hg = fromContractSpec dEnv spec
          tree = case mTree of
            Just t -> t
            Nothing -> error "launchStage: missing ContractionTree"
       in launchContractTreeCUDA runner envSpec cfg (cudaScheduleOverride cfg) pSR hg spec tree extraBaseOff (bufRefOfNode (cesAliases envSpec) node)
    NKernelPrim _ call _ ->
      let spec = kcSpec call
       in case kpLowerCUDA spec of
            Just (CUDAKernelLowering mkL body) ->
              launchWithEnv runner envSpec (mkL dEnv) $ \env ->
                let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                 in body extraBuf (gatherHViewsCUDA env (kcArgs call)) (gatherOutHViewsCUDA env (kcDigest call) (kpOutShapes spec))
            Nothing ->
              error ("launchStage: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")

nextPow2 :: Int -> Int
nextPow2 n = go 1
  where
    go p = if p >= n then p else go (p * 2)

cudaKoggeStoneAccBlockKernel ::
  forall acc n m e.
  (CmdCUDA m e, TensorScalar acc, KnownNat n) =>
  m (e acc) ->
  (e acc -> e acc -> m (e acc)) ->
  Proxy n ->
  Int ->
  e (Ptr acc) ->
  e (Ptr acc) ->
  Maybe (e (Ptr acc)) ->
  m ()
cudaKoggeStoneAccBlockKernel emptyM combineM pCap nElems srcPtr =
  cudaKoggeStoneAccBlockKernelWith emptyM combineM pCap nElems (JM.peekElemOff srcPtr)

-- | Generalized block-level Kogge-Stone scan accepting a virtual @readSrc@
-- producer callback (fusing @preBs@ + @injectM@ directly into
-- @__shared__@ without materializing an intermediate accumulator array!).
cudaKoggeStoneAccBlockKernelWith ::
  forall acc n m e.
  (CmdCUDA m e, TensorScalar acc, KnownNat n) =>
  m (e acc) ->
  (e acc -> e acc -> m (e acc)) ->
  Proxy n ->
  Int ->
  (e Int64 -> m (e acc)) ->
  e (Ptr acc) ->
  Maybe (e (Ptr acc)) ->
  m ()
cudaKoggeStoneAccBlockKernelWith emptyM combineM pCap nElems readSrc dstPtr mTotalsPtr =
  withJanusType @acc @e $ do
    let cap = fromIntegral (natVal pCap) :: Int
    ti <- ask
    let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
        gIdx = bid * fromIntegral cap + tid
        nE = fromIntegral nElems :: e Int64
    inRef <- emptyM >>= newRef
    whenM_ (gIdx `lt` nE) $
      readSrc gIdx >>= writeRef inRef
    inVal <- readRef inRef
    accVal <- cudaWarpBlockScanAcc @acc emptyM combineM pCap tid inVal
    whenM_ (gIdx `lt` nE) $
      JM.pokeElemOff dstPtr accVal gIdx
    case mTotalsPtr of
      Nothing -> pure ()
      Just totPtr -> do
        let lastTid = fromIntegral (cap - 1) :: e Int64
        whenM_ (tid `eq` lastTid) $
          JM.pokeElemOff totPtr accVal bid

launchKoggeStoneAccCUDA ::
  forall acc baseM.
  (Monad baseM, TensorScalar acc) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  DimEnv ->
  Int ->
  Proxy acc ->
  (forall m e. (CmdCUDA m e) => DimEnv -> m (e acc)) ->
  (forall m e. (CmdCUDA m e) => DimEnv -> e acc -> e acc -> m (e acc)) ->
  Int ->
  Int -> -- srcOff (bytes in scratch)
  Int -> -- dstOff (bytes in scratch)
  Int -> -- scratchOff (bytes in scratch)
  baseM ()
launchKoggeStoneAccCUDA runner envSpec dEnv blkCap pAcc emptyM combineM nElems srcOff dstOff scratchOff
  | nElems <= blkCap =
      let cap = nextPow2 (max 1 nElems)
       in case someNatVal (fromIntegral cap) of
            SomeNat pCap ->
              launchWithEnv runner envSpec (mkLaunch2D 1 1 cap 1) $ \(env :: LowerEnv cudaM e) ->
                withJanusType @acc @e $
                  let srcP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral srcOff)))
                      dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff)))
                   in cudaKoggeStoneAccBlockKernel @acc (emptyM dEnv) (combineM dEnv) pCap nElems srcP dstP Nothing
  | otherwise =
      let nBlocks = (nElems + blkCap - 1) `div` blkCap
          align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
          blkBytes = align64 (nBlocks * sizeOf (undefined :: acc))
          totOff = scratchOff
          prefOff = scratchOff + blkBytes
          subScratchOff = scratchOff + 2 * blkBytes
       in case someNatVal (fromIntegral blkCap) of
            SomeNat pCap -> do
              launchWithEnv runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) $ \(env :: LowerEnv cudaM e) ->
                withJanusType @acc @e $
                  let srcP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral srcOff)))
                      dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff)))
                      totP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff)))
                   in cudaKoggeStoneAccBlockKernel @acc (emptyM dEnv) (combineM dEnv) pCap nElems srcP dstP (Just totP)
              launchKoggeStoneAccCUDA runner envSpec dEnv blkCap pAcc emptyM combineM nBlocks totOff prefOff subScratchOff
              launchWithEnv runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) $ \(env :: LowerEnv cudaM e) ->
                withJanusType @acc @e $ do
                  let prefP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral prefOff))) :: e (Ptr acc)
                      dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff))) :: e (Ptr acc)
                  ti <- ask
                  let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      gIdx = bid * fromIntegral blkCap + tid
                      nE = fromIntegral nElems :: e Int64
                  whenM_ ((bid `gt` 0) `land` (gIdx `lt` nE)) $ do
                    pref <- JM.peekElemOff prefP (bid - 1)
                    cur <- JM.peekElemOff dstP gIdx
                    comb <- combineM dEnv pref cur
                    JM.pokeElemOff dstP comb gIdx

launchMultiBlockKoggeStoneCUDA ::
  forall a baseM.
  (Monad baseM, TensorScalar a) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  DimEnv ->
  Int ->
  MonoidSpec a ->
  Int ->
  CUDABufRef ->
  CUDABufRef ->
  Int -> -- extraBaseOff
  baseM ()
launchMultiBlockKoggeStoneCUDA runner envSpec dEnv blkCap mon nElems srcRef dstRef extraBaseOff =
  case lowerMonoidSpec mon of
    LoweredMonoid (pAcc :: Proxy acc) emptyM injectM combineM finalizeM -> do
      let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
          nBlocks = (nElems + blkCap - 1) `div` blkCap
          accBytes = align64 (nElems * sizeOf (undefined :: acc))
          blkBytes = align64 (nBlocks * sizeOf (undefined :: acc))
          outOff = extraBaseOff
          totOff = extraBaseOff + accBytes
          prefOff = totOff + blkBytes
          subScratchOff = prefOff + blkBytes
      case someNatVal (fromIntegral blkCap) of
        SomeNat pCap -> do
          -- Pass 1: Fused injectM + block-local Kogge-Stone scan (no inOff buffer!)
          launchWithEnv runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) $ \(env :: LowerEnv cudaM e) ->
            withJanusType @a @e $
              withJanusType @acc @e $
                let srcP = resolveBufRef @a env srcRef
                    dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral outOff)))
                    totP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff)))
                 in cudaKoggeStoneAccBlockKernelWith @acc
                      (emptyM dEnv)
                      (combineM dEnv)
                      pCap
                      nElems
                      (\gIdx -> JM.peekElemOff srcP gIdx >>= injectM dEnv)
                      dstP
                      (Just totP)
          -- Pass 2: Recursive scan of per-block totals
          launchKoggeStoneAccCUDA runner envSpec dEnv blkCap pAcc emptyM combineM nBlocks totOff prefOff subScratchOff
          -- Pass 3: Fused block-prefix add + finalizeM -> final output!
          launchWithEnv runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) $ \(env :: LowerEnv cudaM e) ->
            withJanusType @a @e $
              withJanusType @acc @e $ do
                let prefP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral prefOff))) :: e (Ptr acc)
                    bufOut = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral outOff))) :: e (Ptr acc)
                    dstP = resolveBufRef @a env dstRef
                ti <- ask
                let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                    bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                    gIdx = bid * fromIntegral blkCap + tid
                    nE = fromIntegral nElems :: e Int64
                whenM_ (gIdx `lt` nE) $ do
                  cur <- JM.peekElemOff bufOut gIdx
                  accRef <- newRef cur
                  whenM_ (bid `gt` 0) $ do
                    pref <- JM.peekElemOff prefP (bid - 1)
                    comb <- combineM dEnv pref cur
                    writeRef accRef comb
                  accV <- readRef accRef
                  fin <- finalizeM dEnv accV
                  JM.pokeElemOff dstP fin gIdx

cudaCopyKernel :: forall a m e. (CmdCUDA m e, TensorScalar a) => Int -> e (Ptr a) -> e (Ptr a) -> m ()
cudaCopyKernel nElems srcP dstP =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) (JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i)

cudaFillValKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  m (e a) ->
  Int ->
  e (Ptr a) ->
  m ()
cudaFillValKernel mkZero nElems outP =
  withJanusType @a @e $ do
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
    z <- mkZero
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) (JM.pokeElemOff outP z i)

cudaFillZeroKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  Int ->
  e (Ptr a) ->
  m ()
cudaFillZeroKernel dEnv mon = cudaFillValKernel (evalMonoidEmptyValE dEnv mon)

launchAccumCUDA ::
  forall i a baseM.
  (Monad baseM, TensorScalar a) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  MonoidSpec a ->
  CUDABufRef ->
  [AccumStmt i a] ->
  baseM ()
launchAccumCUDA runner envSpec cfg dEnv mon outRef = mapM_ go
  where
    go = \case
      AccumParFor sh v body -> do
        let n = sixEvalSize dEnv sh
        launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) n) $ \(env :: LowerEnv cudaM e) -> do
          (tid0, stride) <- globalThreadId1D
          let nE = fromIntegral n :: e Int64
              iters = (nE + stride - 1) `quotient` stride
          rangeM 0 iters $ \k -> do
            let j = tid0 + k * stride
            whenM_ (j `lt` nE) $
              execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert v j (leIxVars env)}) body
      other ->
        launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env ->
          execAccumBodyCUDA mon outRef env [other]

execAccumBodyCUDA ::
  forall i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumBodyCUDA mon outRef env = mapM_ go
  where
    dEnv = leDimEnv env
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          case outRef of
            BufDigest dig -> atomicUpdateDigestElemE @a mon env dig ord val
            _ -> monoidSpecAtomicUpdate dEnv mon (ptrIndex (resolveBufRef @a env outRef) ord) val
      AccumParFor sh v body -> do
        let n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
        rangeM 0 n $ \j ->
          execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert v j (leIxVars env)}) body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

-- | Largest power of 2 <= @min 128 (max 1 (cudaBlockSize cfg))@ for
-- cooperative single-CTA 'TensorST' launches.
coopSTBlockDim :: CUDACompileConfig -> Int
coopSTBlockDim cfg = go 1
  where
    cap = min 128 (max 1 (cudaBlockSize cfg))
    go k = if k * 2 <= cap then go (k * 2) else k

-- | Launch a 'TensorST' block on CUDA: single-thread CTA for pure-sequential
-- blocks, or a cooperative multi-thread CTA ('coopSTBlockDim') when the block
-- contains 'STParFor', 'STReduce', or 'STContractUpdate'.
launchSTBlockCUDA ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  [STStmt] ->
  (forall m e. (CmdCUDA m e) => STLowerHooks m e -> Int -> LowerEnv m e -> m ()) ->
  baseM ()
launchSTBlockCUDA runner envSpec cfg stms body =
  let bDim = coopSTBlockDim cfg
   in if stStmtsHasParallel stms && bDim > 1
        then case someNatVal (fromIntegral bDim) of
          SomeNat pBlk ->
            launchWithEnv runner envSpec (mkLaunch2D 1 1 bDim 1) $ \env ->
              body (cudaCoopSTHooks pBlk False) bDim env
        else
          launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env ->
            body defaultSerialSTHooks 1 env

-- | Cooperative multi-thread CTA lowering hooks for 'TensorST' on CUDA.
-- Every thread executes scalar control flow in lockstep; 'STNewMTab',
-- 'STParFor', 'STReduce', and 'STContractUpdate' execute cooperatively across
-- all threads in the CTA with '__syncthreads()' barriers ensuring 100%
-- race-freedom under 'CUDADejaFu'.
cudaCoopSTHooks ::
  forall blk m e.
  (CmdCUDA m e, KnownNat blk) =>
  Proxy blk ->
  Bool ->
  STLowerHooks m e
cudaCoopSTHooks pBlk inPar =
  let blkSz = fromIntegral (natVal pBlk) :: Int
   in STLowerHooks
        { sthNewMTabInit = \n getVal dstPtr ->
            if inPar
              then
                rangeM 0 (fromIntegral n) $ \i ->
                  getVal i >>= \v -> JM.pokeElemOff dstPtr v i
              else do
                ti <- ask
                let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                    stride = fromIntegral blkSz :: e Int64
                    nE = fromIntegral n :: e Int64
                    iters = (nE + stride - 1) `quotient` stride
                syncBlock
                rangeM 0 iters $ \k -> do
                  let i = tid + k * stride
                  whenM_ (i `lt` nE) $
                    getVal i >>= \v -> JM.pokeElemOff dstPtr v i
                syncBlock,
          sthWriteMTab = \dstPtr ord v ->
            if inPar
              then JM.pokeElemOff dstPtr v ord
              else do
                ti <- ask
                let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                syncBlock
                whenM_ (tid `eq` 0) $ JM.pokeElemOff dstPtr v ord
                syncBlock,
          sthParFor = \extraBuf curOff curEnv inits sh v body ->
            if inPar
              then do
                let n = fromIntegral (sixEvalSize (leDimEnv curEnv) sh) :: e Int64
                rangeM 0 n $ \i -> do
                  let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
                  _ <- evalSTStmtsWithHooks (cudaCoopSTHooks pBlk True) extraBuf curOff env1 inits body
                  pure ()
              else do
                ti <- ask
                let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                    stride = fromIntegral blkSz :: e Int64
                    nE = fromIntegral (sixEvalSize (leDimEnv curEnv) sh) :: e Int64
                    iters = (nE + stride - 1) `quotient` stride
                    innerHooks = cudaCoopSTHooks pBlk True
                syncBlock
                rangeM 0 iters $ \k -> do
                  let i = tid + k * stride
                  whenM_ (i `lt` nE) $ do
                    let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
                    _ <- evalSTStmtsWithHooks innerHooks extraBuf curOff env1 inits body
                    pure ()
                syncBlock,
          sthReduce = \mon sh v bodyE rid curEnv ->
            if inPar
              then evalSTReduceSerial mon sh v bodyE rid curEnv
              else cudaCoopSTReduce pBlk mon sh v bodyE rid curEnv,
          sthContractUpdate = \pSR mode sA sB sC tri curEnv ->
            if inPar
              then evalSTContractUpdateGeneric pSR mode sA sB sC tri curEnv
              else cudaCoopSTContractUpdate blkSz pSR mode sA sB sC tri curEnv
        }

cudaCoopSTReduce ::
  forall blk i a m e.
  (CmdCUDA m e, KnownNat blk, TensorScalar a) =>
  Proxy blk ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr a ->
  Int ->
  LowerEnv m e ->
  m ()
cudaCoopSTReduce pBlk mon sh v bodyE rid curEnv =
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let blkSz = fromIntegral (natVal pBlk) :: Int
              dEnv = leDimEnv curEnv
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              stride = fromIntegral blkSz :: e Int64
              nE = fromIntegral (sixEvalSize dEnv sh) :: e Int64
              iters = (nE + stride - 1) `quotient` stride
          withSharedArray pBlk $ \(smem :: e (Ptr acc)) -> do
            accRef <- emptyM dEnv >>= newRef
            rangeM 0 iters $ \k -> do
              let idx = tid + k * stride
              whenM_ (idx `lt` nE) $ do
                val <- evalExprE (curEnv {leIxVars = IM.insert v idx (leIxVars curEnv)}) bodyE
                cur <- readRef accRef
                inj <- injectM dEnv val
                nxt <- combineM dEnv cur inj
                writeRef accRef nxt
            localAcc <- readRef accRef
            syncBlock
            JM.pokeElemOff smem localAcc tid
            syncBlock
            let treeSteps = takeWhile (>= 1) (iterate (`div` 2) (blkSz `div` 2))
            forM_ treeSteps $ \half -> do
              whenM_ (tid `lt` fromIntegral half) $ do
                aVal <- JM.peekElemOff smem tid
                bVal <- JM.peekElemOff smem (tid + fromIntegral half)
                comb <- combineM dEnv aVal bVal
                JM.pokeElemOff smem comb tid
              syncBlock
            finAcc <- JM.peekElemOff smem 0
            syncBlock
            finVal <- finalizeM dEnv finAcc
            writeSTRefVal curEnv rid finVal

cudaCoopSTContractUpdate ::
  forall sr a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Int ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice a ->
  STMTabSlice a ->
  STMTabSlice a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
cudaCoopSTContractUpdate blkSz pSR mode sA sB sC tri curEnv =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      rOffA <- evalExprE curEnv (smsRowOff sA)
      cOffA <- evalExprE curEnv (smsColOff sA)
      ldA <- evalExprE curEnv (smsRowStride sA)
      kE <- evalExprE curEnv (smsCols sA)
      rOffB <- evalExprE curEnv (smsRowOff sB)
      cOffB <- evalExprE curEnv (smsColOff sB)
      ldB <- evalExprE curEnv (smsRowStride sB)
      rOffC <- evalExprE curEnv (smsRowOff sC)
      cOffC <- evalExprE curEnv (smsColOff sC)
      mE <- evalExprE curEnv (smsRows sC)
      nE <- evalExprE curEnv (smsCols sC)
      ldC <- evalExprE curEnv (smsRowStride sC)
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          stride = fromIntegral blkSz :: e Int64
          total = mE * nE
          iters = (total + stride - 1) `quotient` stride
          aPtr = ptrIndex (lookupMTabPtr @a curEnv (smsTabId sA)) (rOffA * ldA + cOffA)
          bPtr = ptrIndex (lookupMTabPtr @a curEnv (smsTabId sB)) (rOffB * ldB + cOffB)
          cPtr = ptrIndex (lookupMTabPtr @a curEnv (smsTabId sC)) (rOffC * ldC + cOffC)
          readSlice op ptr ld r c = do
            let idx = case op of
                  STOpNoTrans -> r * ld + c
                  STOpTrans -> c * ld + r
                  STOpConjTrans -> c * ld + r
            v <- JM.peekElemOff ptr idx
            pure $ case op of
              STOpConjTrans -> scalarConjE (Proxy @a) v
              _ -> v
      syncBlock
      rangeM 0 iters $ \step -> do
        let flat = tid + step * stride
        whenM_ (flat `lt` total) $ do
          let i = flat `quotient` nE
              j = flat `remainder` nE
              inTri = case tri of
                STTriNone -> true
                STTriLower -> j `le` i
                STTriUpper -> j `ge` i
          whenM_ inTri $ do
            accRef <- newRef (semiringZero pSR (Proxy @a))
            rangeM 0 kE $ \k -> do
              va <- readSlice (smsOp sA) aPtr ldA i k
              vb <- readSlice (smsOp sB) bPtr ldB k j
              cur <- readRef accRef
              writeRef accRef (semiringFMA pSR cur va vb)
            res <- readRef accRef
            let cIdx = i * ldC + j
            case mode of
              STAssign -> JM.pokeElemOff cPtr res cIdx
              STAddAssign -> do
                old <- JM.peekElemOff cPtr cIdx
                JM.pokeElemOff cPtr (semiringAdd pSR old res) cIdx
              STSubAssign -> do
                old <- JM.peekElemOff cPtr cIdx
                JM.pokeElemOff cPtr (scalarSubE old res) cIdx
      syncBlock

copyMTabCUDACoop ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Int ->
  e (Ptr a) ->
  LowerEnv m e ->
  Int ->
  m ()
copyMTabCUDACoop blkSz resId dstPtr env nElems =
  withJanusType @a @e $ do
    let srcPtr = lookupMTabPtr @a env resId
    if blkSz <= 1
      then
        rangeM 0 (fromIntegral nElems) $ \i ->
          JM.peekElemOff srcPtr i >>= \v -> JM.pokeElemOff dstPtr v i
      else do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            stride = fromIntegral blkSz :: e Int64
            nE = fromIntegral nElems :: e Int64
            iters = (nE + stride - 1) `quotient` stride
        syncBlock
        rangeM 0 iters $ \k -> do
          let i = tid + k * stride
          whenM_ (i `lt` nE) $
            JM.peekElemOff srcPtr i >>= \v -> JM.pokeElemOff dstPtr v i

copySTMultiOutsCUDACoop ::
  forall outs m e.
  (CmdCUDA m e) =>
  Int ->
  Digest ->
  STOutSpecs outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCUDACoop blkSz callD = go 0
  where
    go :: forall os. Int -> STOutSpecs os -> LowerEnv m e -> m ()
    go _ STONil _ = pure ()
    go k h@(STOCons {}) env = goCons k h env
    goCons ::
      forall j b rs.
      (TensorScalar b) =>
      Int ->
      STOutSpecs ('(j, b) ': rs) ->
      LowerEnv m e ->
      m ()
    goCons k (STOCons sh resId rest) env = do
      let d = stMultiOutDigest callD k
          nEl = sixEvalSize (leDimEnv env) sh
      withJanusType @b @e $ do
        let srcPtr = lookupMTabPtr @b env resId
        if blkSz <= 1
          then
            rangeM 0 (fromIntegral nEl) $ \i -> do
              v <- JM.peekElemOff srcPtr i
              writeDigestElemE @b env d v i
          else do
            ti <- ask
            let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                stride = fromIntegral blkSz :: e Int64
                nE = fromIntegral nEl :: e Int64
                iters = (nE + stride - 1) `quotient` stride
            syncBlock
            rangeM 0 iters $ \step -> do
              let i = tid + step * stride
              whenM_ (i `lt` nE) $ do
                v <- JM.peekElemOff srcPtr i
                writeDigestElemE @b env d v i
        go (k + 1) rest env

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
      x <- JM.peekElemOff srcP i
      let env' =
            env
              { leScalarVars =
                  IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars env))
              }
      nxt <- evalExprE env' stepE
      writeRef carryRef nxt
      JM.pokeElemOff dstP nxt i

gatherHViewsCUDA :: (CmdCUDA m e) => LowerEnv m e -> HNodeArgs specs -> HViews e specs
gatherHViewsCUDA _ HNNil = HVNil
gatherHViewsCUDA env (HNCons n rest) =
  HVCons (mkTensorViewWithDims (rawNodeShape n) (leDimEnv env) (lookupNodePtr n env)) (gatherHViewsCUDA env rest)

gatherOutHViewsCUDA :: forall m e outSpecs. (CmdCUDA m e) => LowerEnv m e -> Digest -> HShapes outSpecs -> HViews e outSpecs
gatherOutHViewsCUDA env callD = go 0
  where
    go :: forall os. Int -> HShapes os -> HViews e os
    go _ HSNil = HVNil
    go k (HSCons sh rest) =
      let d = kernelOutDigest callD k
       in HVCons (mkTensorViewWithDims sh (leDimEnv env) (lookupDigestPtr d env)) (go (k + 1) rest)

launchContractTreeCUDA ::
  forall sr i a baseM.
  (Monad baseM, TensorSemiring sr a) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe ClusterSchedule ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec i a ->
  ContractionTree ->
  Int -> -- extraBaseOff
  CUDABufRef -> -- finalOutRef
  baseM ()
launchContractTreeCUDA runner envSpec cfg mClSched pSR hg spec rootTree extraBaseOff finalOutRef = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    scratchPlan = planContractScratch hg rootTree
    slotRef stId = BufScratchOff (extraBaseOff + IM.findWithDefault 0 stId (cspOffsets scratchPlan))

    go :: Bool -> Int -> ContractionTree -> baseM (CUDABufRef, Int)
    go isRoot st0 (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("launchContractTreeCUDA: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          let srcRef = bufRefOfNode (cesAliases envSpec) opNode
           in if not isRoot && rawLs == survLs
                then pure (srcRef, st0 + 1)
                else do
                  let dstRef = if isRoot then finalOutRef else slotRef st0
                      nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                      rawStrides = axisStrides verts rawLs
                      outStrides = axisStrides verts survLs
                      contracted = nub [v | v <- rawLs, v `notElem` survLs]
                      cStrides = axisStrides verts contracted
                      totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                  let srcCustom = isJust (specBufRefLayoutInfo envSpec srcRef)
                      dstCustom = isJust (specBufRefLayoutInfo envSpec dstRef)
                  launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nOut) $ \(env :: LowerEnv cudaM e) ->
                    let srcP = resolveBufRef @a env srcRef
                        dstP = resolveBufRef @a env dstRef
                     in if rawLs == survLs && not srcCustom && not dstCustom
                          then cudaCopyKernel nOut srcP dstP
                          else withJanusType @a @e $ do
                            (tid0, stride) <- globalThreadId1D
                            let nE = fromIntegral nOut :: e Int64
                                iters = (nE + stride - 1) `quotient` stride
                            rangeM 0 iters $ \k -> do
                              let outIdx = tid0 + k * stride
                              whenM_ (outIdx `lt` nE) $ do
                                let baseSrc =
                                      foldr
                                        ( \v acc ->
                                            let d = IM.findWithDefault 1 v verts
                                                oS = fromIntegral (IM.findWithDefault 1 v outStrides) :: e Int64
                                                rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                                             in acc + ((outIdx `quotient` oS) `remainder` fromIntegral d) * rS
                                        )
                                        (0 :: e Int64)
                                        survLs
                                if null contracted
                                  then readBufRefElemE @a env srcRef baseSrc >>= \val -> writeBufRefElemE @a env dstRef val outIdx
                                  else do
                                    accRef <- newRef (semiringZero pSR (Proxy @a))
                                    rangeM 0 (fromIntegral totalC) $ \cIdx -> do
                                      let cOff =
                                            foldr
                                              ( \v acc ->
                                                  let d = IM.findWithDefault 1 v verts
                                                      cS = fromIntegral (IM.findWithDefault 1 v cStrides) :: e Int64
                                                      rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                                                   in acc + ((cIdx `quotient` cS) `remainder` fromIntegral d) * rS
                                              )
                                              (0 :: e Int64)
                                              contracted
                                      val <- readBufRefElemE @a env srcRef (baseSrc + cOff)
                                      cur <- readRef accRef
                                      writeRef accRef (semiringAdd pSR cur val)
                                    fin <- readRef accRef
                                    writeBufRefElemE @a env dstRef fin outIdx
                  pure (dstRef, st0 + 1)
    go isRoot st0 (CBinary meta lTree rTree) = do
      (lhsRef, st1) <- go False st0 lTree
      (rhsRef, st2) <- go False st1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          dstRef = if isRoot then finalOutRef else slotRef st2
          lhsCustom = isJust (specBufRefLayoutInfo envSpec lhsRef)
          rhsCustom = isJust (specBufRefLayoutInfo envSpec rhsRef)
          dstCustom = isJust (specBufRefLayoutInfo envSpec dstRef)
          stepSched = lookupStepGPUSchedule st2 mClSched
      case (cudaEnableRegisterTiling cfg, extractCUDAContractGeometry verts meta) of
        (True, Just geom) ->
          let mDirectRef = if dstCustom then Nothing else Just dstRef
              mTriOut = detectTriOutCUDA geom (specBufRefLayoutInfo envSpec dstRef)
              skTgt = maybe SplitKNone SplitKDirect mDirectRef
              mkSrc :: forall cudaM e. (CmdCUDA cudaM e) => CUDABufRef -> Bool -> LowerEnv cudaM e -> CUDAInputSource cudaM e a
              mkSrc ref custom env =
                if custom
                  then CUDAVirtual (readBufRefElemE @a env ref)
                  else CUDAPtr (resolveBufRef @a env ref)
           in launchGemmStepCUDAWithIO @sr @a runner envSpec cfg stepSched pSR geom mTriOut (mkSrc lhsRef lhsCustom) (mkSrc rhsRef rhsCustom) mDirectRef skTgt $ \(env :: LowerEnv cudaM e) bIdx mIdx nIdx val ->
                withJanusType @a @e $ do
                  let outOff = geometryOutOffset geom bIdx mIdx nIdx
                  writeBufRefElemE @a env dstRef val outOff
        _ ->
          if not lhsCustom && not rhsCustom && not dstCustom
            then
              launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nOut) $ \env ->
                cudaBinaryContractKernel
                  pSR
                  verts
                  meta
                  nOut
                  (resolveBufRef @a env lhsRef)
                  (resolveBufRef @a env rhsRef)
                  (resolveBufRef @a env dstRef)
            else
              launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nOut) $ \(env :: LowerEnv cudaM e) -> do
                (tid0, stride) <- globalThreadId1D
                let nE = fromIntegral nOut :: e Int64
                    iters = (nE + stride - 1) `quotient` stride
                    rdL = readBufRefElemE @a env lhsRef
                    rdR = readBufRefElemE @a env rhsRef
                    wrO oIdx val = writeBufRefElemE @a env dstRef val oIdx
                rangeM 0 iters $ \k -> do
                  let idx = tid0 + k * stride
                  whenM_ (idx `lt` nE) $
                    lowerBinaryContractWithFns pSR verts meta rdL rdR wrO idx (idx + 1)
      pure (dstRef, st2 + 1)

--------------------------------------------------------------------------------
-- 3B. Multi-Output ILP Cluster Kernels & Execution on CUDA
--------------------------------------------------------------------------------

-- | Grid-stride multi-output fused kernel for 'ClusterFor'.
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
      hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
  rangeHintM hint 0 iters $ \k -> do
    let i = tid0 + k * stride
    whenM_ (i `lt` nE) $ do
      let env' = env {leIxVars = IM.insert ixVar i (leIxVars env)}
      _ <- evalClusterBindings env' i bindings
      pure ()

-- | Parallel block-level associative scan with fused pre-map and post-map.
cudaClusterAssocScanBlockKernel ::
  forall a n m e.
  (CmdCUDA m e, TensorScalar a, KnownNat n) =>
  MonoidSpec a ->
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
cudaClusterAssocScanBlockKernel mon pCap nElems ixVar preBs inE dig sVar isMan postBs env =
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let dEnv = leDimEnv env
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              nE = fromIntegral nElems :: e Int64
          inRef <- emptyM dEnv >>= newRef
          whenM_ (tid `lt` nE) $ do
            let env0 = env {leIxVars = IM.insert ixVar tid (leIxVars env)}
            env1 <- evalClusterBindings env0 tid preBs
            v <- evalExprE env1 inE
            inj <- injectM dEnv v
            writeRef inRef inj
          inVal <- readRef inRef
          accVal <- cudaWarpBlockScanAcc @acc (emptyM dEnv) (combineM dEnv) pCap tid inVal
          whenM_ (tid `lt` nE) $ do
            fin <- finalizeM dEnv accVal
            when isMan $ writeDigestElemE @a env dig fin tid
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
        ( (\(SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scA)) ->
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
          ) :: SomeScatterOp -> m ()
        )
        scats

-- | Shared-memory tiled 2D semiring GEMM kernel with fused output epilogue.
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
            (JM.peekElemOff aPtr (row * kE + aCol) >>= \v -> JM.pokeElemOff sA v sIdx)
            (JM.pokeElemOff sA (semiringZero pSR (Proxy @a)) sIdx)
          ifThenElseM_
            ((bRow `lt` kE) `land` (col `lt` nE))
            (JM.peekElemOff bPtr (bRow * nE + col) >>= \v -> JM.pokeElemOff sB v sIdx)
            (JM.pokeElemOff sB (semiringZero pSR (Proxy @a)) sIdx)
          syncBlock
          rangeHintM (LoopHint {lhUnroll = Just (min 8 tDim), lhIvdep = True, lhStep = 1}) 0 tE $ \kk -> do
            let globalK = tileIdx * tE + kk
            whenM_ (globalK `lt` kE) $ do
              va <- JM.peekElemOff sA (ty * tE + kk)
              vb <- JM.peekElemOff sB (kk * tE + tx)
              cur <- readRef accRef
              writeRef accRef (semiringFMA pSR cur va vb)
          syncBlock
        whenM_ ((row `lt` mE) `land` (col `lt` nE)) $ do
          fin <- readRef accRef
          let outIdx = row * nE + col
          when isMan $ JM.pokeElemOff (lookupDigestPtr @a dig env) fin outIdx
          let env1 =
                env
                  { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                    leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                  }
          _ <- evalClusterBindings env1 outIdx postBs
          pure ()

runMultiClusterPlanWithRunner ::
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  [Digest] ->
  ClusterPlan ->
  baseM ()
runMultiClusterPlanWithRunner runner cfg dEnv inputNames outDigs plan = do
  let allSlots = Map.elems (cpSlots plan) <> concatMap Map.elems (IM.elems (cpStepSlots plan))
      interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      rootD = case outDigs of
        (d : _) -> d
        [] -> cpRootDigest plan
      baseEnvSpec =
        CUDAEnvSpec
          { cesDimEnv = dEnv,
            cesInputNames = inputNames,
            cesSlots = cpSlots plan,
            cesAliases = cpAliases plan,
            cesRootDigest = rootD,
            cesOutputDigests = outDigs,
            cesLayouts = cpLayouts plan,
            cesLayoutDims = cpLayoutDims plan,
            cesActiveInputs = Nothing,
            cesActiveOutputs = Nothing
          }
  forM_ (zip [0 :: Int ..] (cpClusters plan)) $ \(stepIdx, cl) ->
    let aliases = cpAliases plan
        activeIns = clusterInputNames aliases cl
        activeBaseDigs =
          Set.union
            (clusterDeps aliases cl)
            (Set.fromList [d | (d, _, _) <- clusterManifestOutputs cl])
        activeOuts =
          Set.union
            activeBaseDigs
            (Set.fromList [d | (d, d') <- Map.toList aliases, Set.member d' activeBaseDigs])
        stepEnvSpec =
          baseEnvSpec
            { cesSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
              cesActiveInputs = Just activeIns,
              cesActiveOutputs = Just activeOuts
            }
        stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
        clSched = case cudaScheduleOverride cfg of
          Just ov -> Just ov
          Nothing -> IM.lookup (clusterId cl) (cpSchedules plan)
     in launchClusterCUDA runner stepEnvSpec cfg clSched dEnv stepExtraOff cl

data SomeCUDAScanRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  SomeCUDAScanRef :: (TensorScalar a) => !(Ref m e a) -> SomeCUDAScanRef m e
  SomeCUDAAssocRef ::
    (TensorScalar a, TensorScalar acc) =>
    !(Proxy a) ->
    !(e a -> m (e acc)) ->
    !(e acc -> e acc -> m (e acc)) ->
    !(e acc -> m (e a)) ->
    !(Ref m e acc) ->
    SomeCUDAScanRef m e

launchClusterCUDA ::
  forall baseM.
  (Monad baseM) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe ClusterSchedule ->
  DimEnv ->
  Int ->
  FusedCluster ->
  baseM ()
launchClusterCUDA runner envSpec cfg mClSched dEnv extraBaseOff = \case
  ClusterFor _ sh nElems ixVar bindings ->
    let mGpuSched = case mClSched of
          Just (ClusterScheduleGPU gs) -> Just gs
          _ -> Nothing
        specHasCustomLay dig =
          let d = resolveSpecAlias (cesAliases envSpec) dig
           in case (Map.lookup d (cesLayouts envSpec), Map.lookup d (cesLayoutDims envSpec)) of
                (Just lay, Just dims) | not (layoutIsRowMajor (length dims) lay) -> True
                _ -> False
        blkSz = case mGpuSched of
          Just gs ->
            let (bx, _, _) = gmsBlockDims gs
             in max 1 (min (cudaBlockSize cfg) (max (min 32 (cudaBlockSize cfg)) bx))
          Nothing -> cudaBlockSize cfg
        mBounds = fmap (\gs -> (blkSz, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched
        mkVecCB ::
          forall cudaM e.
          (CmdCUDA cudaM e) =>
          LowerEnv cudaM e ->
          VecCallbacks cudaM e
        mkVecCB env =
          VecCallbacks
            { vcEvalScalar = \baseOrd ex -> evalExprE (env {leIxVars = IM.insert ixVar baseOrd (leIxVars env)}) ex,
              vcEvalIx = \baseOrd ix -> evalIxE (env {leIxVars = IM.insert ixVar baseOrd (leIxVars env)}) ix,
              vcReadNode = \nd ord -> readNodeElemE env nd ord,
              vcLookupNodePtr = \nd -> lookupNodePtr nd env,
              vcLookupOutPtr = \d -> lookupDigestPtr d env
            }
        launchVecCUDA ::
          Int ->
          VecPlan ->
          (forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> e Int64 -> cudaM ()) ->
          baseM ()
        launchVecCUDA vInt vp emitStep =
          if vpFlat vp
            then
              let nVec = nElems `div` vInt
                  tailCnt = nElems - nVec * vInt
               in launchWithEnvBounds runner envSpec (mkLaunch1D blkSz (max 1 nVec)) mBounds $ \env -> do
                    (tid0, stride) <- globalThreadId1D
                    let nVecE = fromIntegral nVec
                        iters = (nVecE + stride - 1) `quotient` stride
                    rangeHintM (LoopHint (Just 2) True 1) 0 iters $ \k -> do
                      let vi = tid0 + k * stride
                      whenM_ (vi `lt` nVecE) $
                        emitStep env (vi * fromIntegral vInt)
                    when (tailCnt > 0) $
                      whenM_ (tid0 `lt` fromIntegral tailCnt) $ do
                        let idx = fromIntegral (nVec * vInt) + tid0
                            env' = env {leIxVars = IM.insert ixVar idx (leIxVars env)}
                        _ <- evalClusterBindings env' idx bindings
                        pure ()
            else
              let nOuter = vpOuterDim vp
                  nInner = vpInnerDim vp
                  nVecRow = nInner `div` vInt
                  totalVec = nOuter * nVecRow
                  tailPerRow = nInner - nVecRow * vInt
                  totalTail = nOuter * tailPerRow
               in launchWithEnvBounds runner envSpec (mkLaunch1D blkSz (max 1 totalVec)) mBounds $ \env -> do
                    (tid0, stride) <- globalThreadId1D
                    let totVE = fromIntegral totalVec
                        nVecRowE = fromIntegral nVecRow
                        nInnerE = fromIntegral nInner
                        iters = (totVE + stride - 1) `quotient` stride
                    rangeHintM (LoopHint (Just 2) True 1) 0 iters $ \k -> do
                      let idx = tid0 + k * stride
                      whenM_ (idx `lt` totVE) $ do
                        let row = idx `quotient` nVecRowE
                            q = idx `remainder` nVecRowE
                        emitStep env (row * nInnerE + q * fromIntegral vInt)
                    when (totalTail > 0) $ do
                      let totTE = fromIntegral totalTail
                          tRowE = fromIntegral tailPerRow
                          tIters = (totTE + stride - 1) `quotient` stride
                      rangeM 0 tIters $ \k -> do
                        let tIdx = tid0 + k * stride
                        whenM_ (tIdx `lt` totTE) $ do
                          let row = tIdx `quotient` tRowE
                              c = fromIntegral (nVecRow * vInt) + (tIdx `remainder` tRowE)
                              gIdx = row * nInnerE + c
                              env' = env {leIxVars = IM.insert ixVar gIdx (leIxVars env)}
                          _ <- evalClusterBindings env' gIdx bindings
                          pure ()
        launchScalarFor =
          launchWithEnvBounds runner envSpec (mkLaunch1D blkSz nElems) mBounds $ \env ->
            cudaClusterForKernel nElems ixVar bindings env
     in case matchTiledPermuteND dEnv sh ixVar bindings of
          Just (TiledPermuteNDMatch bDim rows cols srcVar (srcExpr :: RawExpr elemA) dig sVar isMan postBs) ->
            let defaultTDim = if cudaBlockSize cfg >= 128 then 16 else 8
                schedTDim = case mGpuSched >>= \gs -> case gmsGridTile gs of (t : _) | t >= 8 -> Just t; _ -> Nothing of
                  Just t -> min (if cudaBlockSize cfg >= 256 then 32 else 16) t
                  Nothing -> defaultTDim
                tDim = min schedTDim (max 8 (cudaBlockSize cfg))
                maxBlkRows = min tDim (max 1 (cudaBlockSize cfg `div` tDim))
                blkRows = case mGpuSched of
                  Just gs ->
                    let (_, by, _) = gmsBlockDims gs
                     in max 1 (min maxBlkRows by)
                  Nothing -> maxBlkRows
                smemPad = max 1 (maybe 1 gmsSmemPad mGpuSched)
                gX = max 1 ((cols + tDim - 1) `div` tDim)
                gY = max 1 ((rows + tDim - 1) `div` tDim)
                smemSz = tDim * (tDim + smemPad)
                trav = case mGpuSched of
                  Just gs -> gmsTileTraversal gs
                  Nothing -> if bDim * rows * cols >= 16384 then TravMortonZ else TravRowMajor
                mTrBounds = fmap (\gs -> (tDim * blkRows, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched
             in case someNatVal (fromIntegral smemSz) of
                  SomeNat pSmem ->
                    launchWithEnvBounds runner envSpec (mkLaunch3D gX gY bDim tDim blkRows 1) mTrBounds $ \(env :: LowerEnv cudaM e) ->
                      cudaTiledTransposeBatchedKernelWithIO @elemA
                        pSmem
                        trav
                        smemPad
                        tDim
                        blkRows
                        rows
                        cols
                        (CUDAVirtual (\srcOff -> evalExprE (env {leIxVars = IM.insert srcVar srcOff (leIxVars env)}) srcExpr))
                        ( \dstOff val -> do
                            when isMan $ writeDigestElemE @elemA env dig val dstOff
                            let envPost =
                                  env
                                    { leIxVars = IM.insert ixVar dstOff (leIxVars env),
                                      leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                                    }
                            _ <- evalClusterBindings envPost dstOff postBs
                            pure ()
                        )
          Nothing ->
            case (cudaBlockSize cfg >= 32 && maybe True gmsUseShared mGpuSched, matchStencil1D dEnv specHasCustomLay sh nElems ixVar bindings) of
              (True, Just (Stencil1DMatch outN inN _ pad haloSpan (srcNode :: RawNode sIx stA) localVar haloTabId haloBs)) ->
                let stBlk = max 32 (min 256 blkSz)
                    nBlks = max 1 ((outN + stBlk - 1) `div` stBlk)
                    sLen = stBlk + haloSpan
                    mStBounds = fmap (\gs -> (stBlk, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched
                 in case someNatVal (fromIntegral sLen) of
                      SomeNat pHalo ->
                        launchWithEnvBounds runner envSpec (mkLaunch2D nBlks 1 stBlk 1) mStBounds $ \(env :: LowerEnv cudaM e) ->
                          withJanusType @stA @e $
                            withJanusType @Int64 @e $
                              withSharedArray pHalo $ \(sHalo :: e (Ptr stA)) -> do
                                ti <- ask
                                let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                    bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                    tileStart = bx * fromIntegral stBlk
                                    gIdx = tileStart + tx
                                    outNE = fromIntegral outN :: e Int64
                                    inNE = fromIntegral inN :: e Int64
                                    padE = fromIntegral pad :: e Int64
                                    zeroA = scalarZeroE (Proxy @stA)
                                    srcPtr = lookupNodePtr srcNode env
                                    loadAt h = do
                                      let srcPos = tileStart - padE + h
                                      ifThenElseM_
                                        ((srcPos `ge` 0) `land` (srcPos `lt` inNE))
                                        (JM.peekElemOff srcPtr srcPos >>= \v -> JM.pokeElemOff sHalo v h)
                                        (JM.pokeElemOff sHalo zeroA h)
                                -- Cooperatively stage (stBlk + haloSpan) elements into __shared__
                                loadAt tx
                                whenM_ (tx `lt` fromIntegral haloSpan) $
                                  loadAt (fromIntegral stBlk + tx)
                                syncBlock
                                whenM_ (gIdx `lt` outNE) $ do
                                  let envHalo =
                                        env
                                          { leIxVars = IM.insert ixVar gIdx (IM.insert localVar tx (leIxVars env)),
                                            leSTMTabs = IM.insert haloTabId (SomeMTabPtr (rawNodeShape srcNode) sHalo) (leSTMTabs env)
                                          }
                                  _ <- evalClusterBindings envHalo gIdx haloBs
                                  pure ()
              _ ->
                case matchTopReduce dEnv specHasCustomLay bindings of
                  Just (TopReduceMatch mon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs _ _)
                    | LoweredMonoid (pAcc :: Proxy redAcc) emptyM injectM combineM finalizeM <- lowerMonoidSpec mon,
                      redDim >= 32 && cudaBlockSize cfg >= 32 && monoidSupportsWarpShfl pAcc ->
                        if nElems == 1 && redDim >= 64
                          then
                            -- Block-level warp-shuffle + shared-memory tree reduction for
                            -- 1-output / scalar reductions (dot, sumIx, maxIx, logSumExpIx).
                            let redBlk = max 32 (min 256 ((max 32 blkSz `div` 32) * 32))
                                nWarps = redBlk `div` 32
                             in launchWithEnvBounds runner envSpec (mkLaunch2D 1 1 redBlk 1) mBounds $ \(env :: LowerEnv cudaM e) ->
                                  withJanusType @redA @e $
                                    withJanusType @redAcc @e $ do
                                      ti <- ask
                                      let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                          lane = tx `remainder` 32
                                          warpId = tx `quotient` 32
                                          redBlkE = fromIntegral redBlk :: e Int64
                                          redDimE = fromIntegral redDim :: e Int64
                                          iters = (redDimE + redBlkE - 1) `quotient` redBlkE
                                          envOut = env {leIxVars = IM.insert ixVar 0 (leIxVars env)}
                                      accRef <- emptyM dEnv >>= newRef
                                      rangeM 0 iters $ \step -> do
                                        let k = tx + step * redBlkE
                                        whenM_ (k `lt` redDimE) $ do
                                          v <- evalExprE (envOut {leIxVars = IM.insert redVar k (leIxVars envOut)}) body
                                          cur <- readRef accRef
                                          inj <- injectM dEnv v
                                          nxt <- combineM dEnv cur inj
                                          writeRef accRef nxt
                                      wIn <- readRef accRef
                                      (_, wOut) <- cudaWarpReduceVal @redAcc (combineM dEnv) wIn
                                      if nWarps == 1
                                        then
                                          whenM_ (tx `eq` 0) $ do
                                            fin <- finalizeM dEnv wOut
                                            when isMan $ writeDigestElemE @redA envOut dig fin 0
                                            let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                                            _ <- evalClusterBindings envPost 0 postBs
                                            pure ()
                                        else withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr redAcc)) -> do
                                          whenM_ (lane `eq` 0) $
                                            JM.pokeElemOff sWarps wOut warpId
                                          syncBlock
                                          whenM_ (warpId `eq` 0) $ do
                                            bRef <- emptyM dEnv >>= newRef
                                            whenM_ (lane `lt` fromIntegral nWarps) $
                                              JM.peekElemOff sWarps lane >>= writeRef bRef
                                            bIn <- readRef bRef
                                            (_, bOut) <- cudaWarpReduceVal @redAcc (combineM dEnv) bIn
                                            whenM_ (lane `eq` 0) $ do
                                              fin <- finalizeM dEnv bOut
                                              when isMan $ writeDigestElemE @redA envOut dig fin 0
                                              let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                                              _ <- evalClusterBindings envPost 0 postBs
                                              pure ()
                          else
                            -- Warp-per-output __shfl_down_sync reduction (row-wise softmax,
                            -- layerNorm, batched sumIx/maxIx/logSumExpIx!).
                            let warpsPerBlk = max 1 (min 8 (max 32 blkSz `div` 32))
                                redBlk = warpsPerBlk * 32
                                nBlks = max 1 ((nElems + warpsPerBlk - 1) `div` warpsPerBlk)
                             in launchWithEnvBounds runner envSpec (mkLaunch2D nBlks 1 redBlk 1) mBounds $ \(env :: LowerEnv cudaM e) ->
                                  withJanusType @redA @e $
                                    withJanusType @redAcc @e $ do
                                      ti <- ask
                                      let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                          bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                          lane = tx `remainder` 32
                                          warpInBlk = tx `quotient` 32
                                          outI = bx * fromIntegral warpsPerBlk + warpInBlk
                                          redDimE = fromIntegral redDim :: e Int64
                                          iters = (redDimE + 31) `quotient` 32
                                      whenM_ (outI `lt` fromIntegral nElems) $ do
                                        let envOut = env {leIxVars = IM.insert ixVar outI (leIxVars env)}
                                        accRef <- emptyM dEnv >>= newRef
                                        rangeM 0 iters $ \step -> do
                                          let k = lane + step * 32
                                          whenM_ (k `lt` redDimE) $ do
                                            v <- evalExprE (envOut {leIxVars = IM.insert redVar k (leIxVars envOut)}) body
                                            cur <- readRef accRef
                                            inj <- injectM dEnv v
                                            nxt <- combineM dEnv cur inj
                                            writeRef accRef nxt
                                        wIn <- readRef accRef
                                        (_, wOut) <- cudaWarpReduceVal @redAcc (combineM dEnv) wIn
                                        whenM_ (lane `eq` 0) $ do
                                          fin <- finalizeM dEnv wOut
                                          when isMan $ writeDigestElemE @redA envOut dig fin outI
                                          let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                                          _ <- evalClusterBindings envPost outI postBs
                                          pure ()
                  _ ->
                    let allowVec = cudaEnableVectorLoads cfg && maybe True (\gs -> gmsVecLoadWidth gs >= 2) mGpuSched
                        allowFMA = cudaPrecisionPolicy cfg /= PrecisionIEEE
                     in if allowVec
                          then case analyzeClusterForVec dEnv specHasCustomLay sh nElems ixVar bindings of
                            Just vp ->
                              case vpKind vp of
                                VecFloat | (vpFlat vp && nElems >= 16) || (not (vpFlat vp) && vpInnerDim vp >= 8) ->
                                  launchVecCUDA 4 vp (\env bOrd -> emitClusterForVecStep (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB env) bOrd bindings)
                                VecDouble | (vpFlat vp && nElems >= 8) || (not (vpFlat vp) && vpInnerDim vp >= 4) ->
                                  launchVecCUDA 2 vp (\env bOrd -> emitClusterForVecStep (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB env) bOrd bindings)
                                _ -> launchScalarFor
                            Nothing -> launchScalarFor
                          else launchScalarFor
  ClusterScanSeq _ _ nElems ixVar steps ->
    launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env -> do
      let indexedSteps = zip [0 :: Int ..] steps
      refMap <-
        fmap IM.fromList $
          fmap concat $
            mapM
              ( \(idx, st) -> case st of
                  SeqStepScan op -> (\r -> [(idx, r)]) <$> initRef env op
                  SeqStepBind _ -> pure []
              )
              indexedSteps
      rangeM 0 (fromIntegral nElems) $ \i -> do
        let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
        _ <- execSeqStepsCUDA i env0 refMap indexedSteps
        pure ()
  ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs _ ->
    let mGpuSched = case mClSched of
          Just (ClusterScheduleGPU gs) -> Just gs
          _ -> Nothing
        schedBlk = case mGpuSched of
          Just gs ->
            let (bx, _, _) = gmsBlockDims gs
             in max 4 (min (cudaBlockSize cfg) (max (min 32 (cudaBlockSize cfg)) bx))
          Nothing -> cudaBlockSize cfg
        blkCap = max 4 (min 1024 (nextPow2 (max 4 schedBlk)))
        mBounds = fmap (\gs -> (blkCap, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched
     in if nElems <= blkCap
          then
            let cap = nextPow2 (max 1 nElems)
             in case someNatVal (fromIntegral cap) of
                  SomeNat pCap ->
                    launchWithEnvBounds runner envSpec (mkLaunch2D 1 1 cap 1) (fmap (\(_, mb) -> (cap, mb)) mBounds) $ \env ->
                      cudaClusterAssocScanBlockKernel mon pCap nElems ixVar preBs inE dig sVar isMan postBs env
          else
            case lowerMonoidSpec mon of
              LoweredMonoid (pAcc :: Proxy scanAcc) emptyM injectM combineM finalizeM -> do
                let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
                    nBlocks = (nElems + blkCap - 1) `div` blkCap
                    accBytes = align64 (nElems * sizeOf (undefined :: scanAcc))
                    blkBytes = align64 (nBlocks * sizeOf (undefined :: scanAcc))
                    outOff = extraBaseOff
                    totOff = extraBaseOff + accBytes
                    prefOff = totOff + blkBytes
                    subScratchOff = prefOff + blkBytes
                case someNatVal (fromIntegral blkCap) of
                  SomeNat pCap -> do
                    -- Pass 1: Fused preBs + injectM + warp-shuffle/bank-padded block scan
                    launchWithEnvBounds runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) mBounds $ \(env :: LowerEnv cudaM e) ->
                      withJanusType @elemA @e $
                        withJanusType @scanAcc @e $
                          let dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral outOff)))
                              totP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff)))
                              readSrc gIdx = do
                                let env0 = env {leIxVars = IM.insert ixVar gIdx (leIxVars env)}
                                env1 <- evalClusterBindings env0 gIdx preBs
                                v <- evalExprE env1 inE
                                injectM dEnv v
                           in cudaKoggeStoneAccBlockKernelWith @scanAcc (emptyM dEnv) (combineM dEnv) pCap nElems readSrc dstP (Just totP)
                    -- Pass 2: Recursive scan of per-block totals
                    launchKoggeStoneAccCUDA runner envSpec dEnv blkCap pAcc emptyM combineM nBlocks totOff prefOff subScratchOff
                    -- Pass 3: Fused block-prefix add + finalizeM + postBs epilogue
                    -- (eliminating 2nd DRAM pass & 4th kernel!)
                    launchWithEnv runner envSpec (mkLaunch2D nBlocks 1 blkCap 1) $ \(env :: LowerEnv cudaM e) ->
                      withJanusType @elemA @e $
                        withJanusType @scanAcc @e $ do
                          let prefP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral prefOff))) :: e (Ptr scanAcc)
                              bufOut = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral outOff))) :: e (Ptr scanAcc)
                          ti <- ask
                          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                              gIdx = bid * fromIntegral blkCap + tid
                              nE = fromIntegral nElems :: e Int64
                          whenM_ (gIdx `lt` nE) $ do
                            cur <- JM.peekElemOff bufOut gIdx
                            accRef <- newRef cur
                            whenM_ (bid `gt` 0) $ do
                              pref <- JM.peekElemOff prefP (bid - 1)
                              comb <- combineM dEnv pref cur
                              writeRef accRef comb
                            accV <- readRef accRef
                            fin <- finalizeM dEnv accV
                            when isMan $ writeDigestElemE @elemA env dig fin gIdx
                            let env1 =
                                  env
                                    { leIxVars = IM.insert ixVar gIdx (leIxVars env),
                                      leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                                    }
                            _ <- evalClusterBindings env1 gIdx postBs
                            pure ()
  ClusterScatter _ _ nSrc srcVar preBs scats -> do
    forM_ scats $ \(SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scA)) ->
      let physDst = specPhysicalSize envSpec sDig nDst
       in launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) physDst) $ \env ->
            cudaFillZeroKernel @scA dEnv sMon physDst (lookupDigestPtr @scA sDig env)
    launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nSrc) $ \env ->
      cudaClusterScatterKernel nSrc srcVar preBs scats env
  ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ->
    let hg = fromContractSpec dEnv spec
     in if IM.null prols && null postBs
          then launchContractTreeCUDA runner envSpec cfg mClSched pSR hg spec tree extraBaseOff (BufDigest dig)
          else launchContractClusterCUDA runner envSpec cfg mClSched pSR hg spec tree prols dig sVar isMan ixVar postBs extraBaseOff
  ClusterRunAccum _ dig mon _ nElems _ (AccumProgram (stms :: [AccumStmt accI accA])) -> do
    let physElems = specPhysicalSize envSpec dig nElems
    launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) physElems) $ \env ->
      cudaFillZeroKernel @accA dEnv mon physElems (lookupDigestPtr @accA dig env)
    launchAccumCUDA @accI @accA runner envSpec cfg dEnv mon (BufDigest dig) stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ ->
    launchSTBlockCUDA runner envSpec cfg stms $ \hooks blkSz env -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      (env', _) <- evalSTStmtsWithHooks hooks extraBuf 0 env inits stms
      copyMTabCUDAWithPostCoop @stA blkSz resId dig sVar isMan ixVar postBs env' nElems
  ClusterRunSTMulti _ callD call _ inits _ ->
    launchSTBlockCUDA runner envSpec cfg (smcStmts call) $ \hooks blkSz env -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      (env', _) <- evalSTStmtsWithHooks hooks extraBuf 0 env inits (smcStmts call)
      copySTMultiOutsCUDACoop blkSz callD (smcOuts call) env'
  ClusterKernelPrim _ callD call _ argProls _ ->
    let spec = kcSpec call
     in case kpLowerCUDA spec of
          Just (CUDAKernelLowering mkL body) -> do
            let align64 x = ((x + 63) `div` 64) * 64
                planOutsCUDA ::
                  forall os.
                  Int ->
                  Int ->
                  HShapes os ->
                  (StagedCUDAOuts os, IM.IntMap CUDABufRef, Int, baseM ())
                planOutsCUDA _ off HSNil = (SONil, IM.empty, off, pure ())
                planOutsCUDA k off h@(HSCons {}) = planOutsCUDACons k off h
                planOutsCUDACons ::
                  forall sh b rs.
                  (TensorScalar b) =>
                  Int ->
                  Int ->
                  HShapes ('(sh, b) ': rs) ->
                  (StagedCUDAOuts ('(sh, b) ': rs), IM.IntMap CUDABufRef, Int, baseM ())
                planOutsCUDACons k off (HSCons sh rest) =
                  let d = kernelOutDigest callD k
                   in case specDigestLayoutInfo envSpec d of
                        Nothing ->
                          let (rOuts, rMap, off', wbRest) = planOutsCUDA (k + 1) off rest
                           in (SOCons sh d Nothing rOuts, IM.insert k (BufDigest d) rMap, off', wbRest)
                        Just _ ->
                          let nEl = sixEvalSize dEnv sh
                              elemBytes = sizeOf (undefined :: b)
                              outOff = extraBaseOff + off
                              (rOuts, rMap, off', wbRest) = planOutsCUDA (k + 1) (off + align64 (nEl * elemBytes)) rest
                              wbThis =
                                launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nEl) $ \(env :: LowerEnv cudaM e) ->
                                  withJanusType @b @e $ do
                                    let tmpOut = resolveBufRef @b env (BufScratchOff outOff)
                                    (tid0, stride) <- globalThreadId1D
                                    let nE = fromIntegral nEl :: e Int64
                                        iters = (nE + stride - 1) `quotient` stride
                                    rangeM 0 iters $ \idxK -> do
                                      let i = tid0 + idxK * stride
                                      whenM_ (i `lt` nE) $ do
                                        val <- JM.peekElemOff tmpOut i
                                        writeDigestElemE @b env d val i
                           in (SOCons sh d (Just outOff) rOuts, IM.insert k (BufScratchOff outOff) rMap, off', wbThis >> wbRest)
                (stagedOuts, outRefMap, offAfterOuts, writeBackOuts) = planOutsCUDA 0 0 (kpOutShapes spec)
                stageArgsCUDA ::
                  forall specs.
                  Int ->
                  Int ->
                  HNodeArgs specs ->
                  baseM (StagedCUDAArgs specs, Int)
                stageArgsCUDA _ off HNNil = pure (SCNil, off)
                stageArgsCUDA argIdx off (HNCons (argN :: RawNode sh b) rest) =
                  case IM.lookup argIdx argProls of
                    Just (SomeKernelArgPrologue pSh pVar (pExpr :: RawExpr pA) targetOutIdx)
                      | Just Refl <- eqT @pA @b,
                        Just targetRef <- IM.lookup targetOutIdx outRefMap -> do
                          let nEl = sixEvalSize dEnv pSh
                          launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nEl) $ \(env :: LowerEnv cudaM e) ->
                            withJanusType @b @e $ do
                              let outP = resolveBufRef @b env targetRef
                              (tid0, stride) <- globalThreadId1D
                              let nE = fromIntegral nEl :: e Int64
                                  iters = (nE + stride - 1) `quotient` stride
                              rangeM 0 iters $ \k -> do
                                let i = tid0 + k * stride
                                whenM_ (i `lt` nE) $ do
                                  val <- evalExprE (env {leIxVars = IM.insert pVar i (leIxVars env)}) pExpr
                                  JM.pokeElemOff outP val i
                          (restStaged, off') <- stageArgsCUDA (argIdx + 1) off rest
                          pure (SCCons argN (Just targetRef) restStaged, off')
                    _ ->
                      case specDigestLayoutInfo envSpec (rawNodeDigest argN) of
                        Nothing -> do
                          (restStaged, off') <- stageArgsCUDA (argIdx + 1) off rest
                          pure (SCCons argN Nothing restStaged, off')
                        Just _ -> do
                          let nEl = sixEvalSize dEnv (rawNodeShape argN)
                              elemBytes = sizeOf (undefined :: b)
                              dstOff = extraBaseOff + off
                          launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nEl) $ \(env :: LowerEnv cudaM e) ->
                            withJanusType @b @e $ do
                              let tmpPtr = resolveBufRef @b env (BufScratchOff dstOff)
                              (tid0, stride) <- globalThreadId1D
                              let nE = fromIntegral nEl :: e Int64
                                  iters = (nE + stride - 1) `quotient` stride
                              rangeM 0 iters $ \k -> do
                                let i = tid0 + k * stride
                                whenM_ (i `lt` nE) $ do
                                  val <- readNodeElemE env argN i
                                  JM.pokeElemOff tmpPtr val i
                          (restStaged, off') <- stageArgsCUDA (argIdx + 1) (off + align64 (nEl * elemBytes)) rest
                          pure (SCCons argN (Just (BufScratchOff dstOff)) restStaged, off')
            (stagedArgs, offAfterArgs) <- stageArgsCUDA 0 offAfterOuts (kcArgs call)
            let kernelScratchOff = extraBaseOff + offAfterArgs
            launchWithEnv runner envSpec (mkL dEnv) $ \env ->
              let extraBuf = ptrAdd (leScratch env) (fromIntegral kernelScratchOff)
               in body extraBuf (gatherStagedHViewsCUDA env stagedArgs) (gatherStagedOutHViewsCUDA env stagedOuts)
            writeBackOuts
          Nothing ->
            error ("launchClusterCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
  where
    initRef :: forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> SomeSeqScanOp -> cudaM (SomeCUDAScanRef cudaM e)
    initRef env = \case
      SomeSeqScan _ _ _ _ _ (initE :: RawExpr scA) _ _ _ _ ->
        withJanusType @scA @e $ do
          v0 <- evalExprE env initE
          SomeCUDAScanRef <$> newRef v0
      SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr scA) ->
        case lowerMonoidSpec mon of
          LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
            withJanusType @scAcc @e $ do
              v0 <- emptyM dEnv
              SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0

    execSeqStepsCUDA :: forall cudaM e. (CmdCUDA cudaM e) => e Int64 -> LowerEnv cudaM e -> IM.IntMap (SomeCUDAScanRef cudaM e) -> [(Int, SeqScanStep)] -> cudaM (LowerEnv cudaM e)
    execSeqStepsCUDA _ curEnv _ [] = pure curEnv
    execSeqStepsCUDA i curEnv refMap ((idx, st) : rest) = case st of
      SeqStepBind b -> do
        env' <- evalClusterBindings curEnv i [b]
        execSeqStepsCUDA i env' refMap rest
      SeqStepScan op -> do
        env' <- stepScansCUDA i curEnv [(op, refMap IM.! idx)]
        execSeqStepsCUDA i env' refMap rest

    stepScansCUDA :: forall cudaM e. (CmdCUDA cudaM e) => e Int64 -> LowerEnv cudaM e -> [(SomeSeqScanOp, SomeCUDAScanRef cudaM e)] -> cudaM (LowerEnv cudaM e)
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
              when isMan $ writeDigestElemE @b curEnv dig nxt i
              stepScansCUDA i (curEnv {leScalarVars = IM.insert sVar (SomeExp nxt) (leScalarVars curEnv)}) rest
          Nothing -> error "launchClusterCUDA: scan ref type mismatch"
      (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref cudaM e scAcc)) ->
        case eqT @scA @scB of
          Just Refl ->
            withJanusType @scAcc @e $
              withJanusType @scA @e $ do
                x <- evalExprE curEnv inE
                cur <- readRef r
                inj <- injectM x
                nxt <- combineM cur inj
                writeRef r nxt
                fin <- finalizeM nxt
                when isMan $ writeDigestElemE @scA curEnv dig fin i
                stepScansCUDA i (curEnv {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars curEnv)}) rest
          Nothing -> error "launchClusterCUDA: assoc scan monoid/type mismatch"
      _ -> error "launchClusterCUDA: mismatched scan ref"

data StagedCUDAArgs (specs :: [(IxKind, K.Type)]) where
  SCNil :: StagedCUDAArgs '[]
  SCCons :: (TensorScalar a) => !(RawNode sh a) -> !(Maybe CUDABufRef) -> !(StagedCUDAArgs rest) -> StagedCUDAArgs ('(sh, a) ': rest)

gatherStagedHViewsCUDA ::
  forall specs m e.
  (CmdCUDA m e) =>
  LowerEnv m e ->
  StagedCUDAArgs specs ->
  HViews e specs
gatherStagedHViewsCUDA _ SCNil = HVNil
gatherStagedHViewsCUDA env (SCCons (argN :: RawNode sh a) mRef rest) =
  let ptr = case mRef of
        Just ref -> resolveBufRef @a env ref
        Nothing -> lookupNodePtr argN env
   in HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) ptr) (gatherStagedHViewsCUDA env rest)

data StagedCUDAOuts (specs :: [(IxKind, K.Type)]) where
  SONil :: StagedCUDAOuts '[]
  SOCons :: (TensorScalar a) => !(SIx sh) -> !Digest -> !(Maybe Int) -> !(StagedCUDAOuts rest) -> StagedCUDAOuts ('(sh, a) ': rest)

gatherStagedOutHViewsCUDA ::
  forall specs m e.
  (CmdCUDA m e) =>
  LowerEnv m e ->
  StagedCUDAOuts specs ->
  HViews e specs
gatherStagedOutHViewsCUDA _ SONil = HVNil
gatherStagedOutHViewsCUDA env s@(SOCons {}) = gatherCons s
  where
    gatherCons ::
      forall sh a rs.
      (TensorScalar a) =>
      StagedCUDAOuts ('(sh, a) ': rs) ->
      HViews e ('(sh, a) ': rs)
    gatherCons (SOCons sh dig mOff rest) =
      let ptr = case mOff of
            Just off -> resolveBufRef @a env (BufScratchOff off)
            Nothing -> lookupDigestPtr @a dig env
       in HVCons (mkTensorViewWithDims sh (leDimEnv env) ptr) (gatherStagedOutHViewsCUDA env rest)

copyMTabCUDAWithPostCoop ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  Int ->
  m ()
copyMTabCUDAWithPostCoop blkSz resId dig sVar isMan ixVar postBs env nElems =
  withJanusType @a @e $ do
    let srcPtr = lookupMTabPtr @a env resId
        copyOne i = do
          v <- JM.peekElemOff srcPtr i
          when isMan $ writeDigestElemE @a env dig v i
          let env1 =
                env
                  { leIxVars = IM.insert ixVar i (leIxVars env),
                    leScalarVars = IM.insert sVar (SomeExp v) (leScalarVars env)
                  }
          _ <- evalClusterBindings env1 i postBs
          pure ()
    if blkSz <= 1
      then rangeM 0 (fromIntegral nElems) copyOne
      else do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            stride = fromIntegral blkSz :: e Int64
            nE = fromIntegral nElems :: e Int64
            iters = (nE + stride - 1) `quotient` stride
        syncBlock
        rangeM 0 iters $ \step -> do
          let i = tid + step * stride
          whenM_ (i `lt` nE) (copyOne i)

launchContractClusterCUDA ::
  forall sr i a baseM.
  (Monad baseM, TensorSemiring sr a) =>
  CUDARunner baseM ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe ClusterSchedule ->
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
  Int -> -- extraBaseOff
  baseM ()
launchContractClusterCUDA runner envSpec cfg mClSched pSR hg spec rootTree prols dig sVar isMan ixVar postBs extraBaseOff = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    scratchPlan = planContractScratch hg rootTree
    slotRef stId = BufScratchOff (extraBaseOff + IM.findWithDefault 0 stId (cspOffsets scratchPlan))

    readLeaf :: forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> Int -> e Int64 -> cudaM (e a)
    readLeaf env eid idx =
      case IM.lookup eid prols of
        Just (SomeLeafPrologue _ lv expr) ->
          evalExprE (env {leIxVars = IM.insert lv idx (leIxVars env)}) expr
        Nothing ->
          case IM.lookup eid opArr of
            Just (ContractOperand opN _) ->
              readNodeElemE env opN idx
            Nothing -> error ("launchContractClusterCUDA: missing operand " <> show eid)

    writeRoot :: forall cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> e Int64 -> e a -> cudaM ()
    writeRoot env outIdx val =
      withJanusType @a @e $ do
        when isMan $ writeDigestElemE @a env dig val outIdx
        let env1 =
              env
                { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                  leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                }
        _ <- evalClusterBindings env1 outIdx postBs
        pure ()

    go :: Bool -> Int -> ContractionTree -> baseM (Either Int CUDABufRef, Int)
    go isRoot st0 (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("launchContractClusterCUDA: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          if not isRoot && rawLs == survLs
            then
              if IM.member eid prols
                then pure (Left eid, st0 + 1)
                else pure (Right (bufRefOfNode (cesAliases envSpec) opNode), st0 + 1)
            else do
              let dstRef = slotRef st0
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  rawStrides = axisStrides verts rawLs
                  outStrides = axisStrides verts survLs
                  contracted = nub [v | v <- rawLs, v `notElem` survLs]
                  cStrides = axisStrides verts contracted
                  totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
              launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nOut) $ \(env :: LowerEnv cudaM e) ->
                withJanusType @a @e $ do
                  let dstP = resolveBufRef @a env dstRef
                  (tid0, stride) <- globalThreadId1D
                  let nE = fromIntegral nOut :: e Int64
                      iters = (nE + stride - 1) `quotient` stride
                  rangeM 0 iters $ \k -> do
                    let outIdx = tid0 + k * stride
                    whenM_ (outIdx `lt` nE) $ do
                      let baseSrc =
                            foldr
                              ( \v acc ->
                                  let d = IM.findWithDefault 1 v verts
                                      oS = fromIntegral (IM.findWithDefault 1 v outStrides) :: e Int64
                                      rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                                   in acc + ((outIdx `quotient` oS) `remainder` fromIntegral d) * rS
                              )
                              (0 :: e Int64)
                              survLs
                      val <-
                        if null contracted
                          then readLeaf env eid baseSrc
                          else do
                            accRef <- newRef (semiringZero pSR (Proxy @a))
                            rangeM 0 (fromIntegral totalC) $ \cIdx -> do
                              let cOff =
                                    foldr
                                      ( \v acc ->
                                          let d = IM.findWithDefault 1 v verts
                                              cS = fromIntegral (IM.findWithDefault 1 v cStrides) :: e Int64
                                              rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                                           in acc + ((cIdx `quotient` cS) `remainder` fromIntegral d) * rS
                                      )
                                      (0 :: e Int64)
                                      contracted
                              v <- readLeaf env eid (baseSrc + cOff)
                              cur <- readRef accRef
                              writeRef accRef (semiringAdd pSR cur v)
                            readRef accRef
                      if isRoot
                        then writeRoot env outIdx val
                        else JM.pokeElemOff dstP val outIdx
              pure (Right dstRef, st0 + 1)
    go isRoot st0 (CBinary meta lTree rTree) = do
      (lhsSrc, st1) <- go False st0 lTree
      (rhsSrc, st2) <- go False st1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          dstRef = slotRef st2
          stepSched = lookupStepGPUSchedule st2 mClSched
      case (cudaEnableRegisterTiling cfg, extractCUDAContractGeometry verts meta) of
        (True, Just geom) ->
          let mRootLay = specDigestLayoutInfo envSpec dig
              rootCustom = isJust mRootLay
              mTriOut = if isRoot && null postBs then detectTriOutCUDA geom mRootLay else Nothing
              mDirectRef =
                if not isRoot
                  then Just dstRef
                  else if null postBs && isMan && not rootCustom then Just (BufDigest dig) else Nothing
              findInPlacePostBuf :: [SomeClusterBinding] -> Maybe CUDABufRef
              findInPlacePostBuf [] = Nothing
              findInPlacePostBuf [SomeClusterBinding pDig _ pMan _ _ (_ :: RawExpr pT)]
                | pMan,
                  not (isJust (specDigestLayoutInfo envSpec pDig)),
                  Just Refl <- eqT @pT @a =
                    Just (BufDigest pDig)
              findInPlacePostBuf (_ : rest) = findInPlacePostBuf rest
              skTgt =
                if not isRoot
                  then SplitKDirect dstRef
                  else
                    if null postBs
                      then maybe SplitKNone SplitKDirect mDirectRef
                      else
                        if isMan && not rootCustom
                          then
                            SplitKWithEpilogue (BufDigest dig) $ \env off val -> do
                              let env1 = env {leIxVars = IM.insert ixVar off (leIxVars env), leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)}
                              _ <- evalClusterBindings env1 off postBs
                              pure ()
                          else case findInPlacePostBuf postBs of
                            Just outRef ->
                              SplitKWithEpilogue outRef $ \env off val -> do
                                let env1 = env {leIxVars = IM.insert ixVar off (leIxVars env), leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)}
                                _ <- evalClusterBindings env1 off postBs
                                pure ()
                            Nothing -> SplitKNone
              mkSrc :: forall cudaM e. (CmdCUDA cudaM e) => Either Int CUDABufRef -> LowerEnv cudaM e -> CUDAInputSource cudaM e a
              mkSrc (Left eid) env = CUDAVirtual (readLeaf env eid)
              mkSrc (Right ref) env =
                if isJust (specBufRefLayoutInfo envSpec ref)
                  then CUDAVirtual (readBufRefElemE @a env ref)
                  else CUDAPtr (resolveBufRef @a env ref)
           in launchGemmStepCUDAWithIO @sr @a runner envSpec cfg stepSched pSR geom mTriOut (mkSrc lhsSrc) (mkSrc rhsSrc) mDirectRef skTgt $ \(env :: LowerEnv cudaM e) bIdx mIdx nIdx val ->
                let outOff = geometryOutOffset geom bIdx mIdx nIdx
                 in if isRoot
                      then writeRoot env outOff val
                      else withJanusType @a @e (JM.pokeElemOff (resolveBufRef @a env dstRef) val outOff)
        _ ->
          launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nOut) $ \(env :: LowerEnv cudaM e) -> do
            (tid0, stride) <- globalThreadId1D
            let nE = fromIntegral nOut :: e Int64
                iters = (nE + stride - 1) `quotient` stride
                rdL = case lhsSrc of
                  Left eid -> readLeaf env eid
                  Right ref -> readBufRefElemE @a env ref
                rdR = case rhsSrc of
                  Left eid -> readLeaf env eid
                  Right ref -> readBufRefElemE @a env ref
                wrO =
                  if isRoot
                    then writeRoot env
                    else \oIdx val -> withJanusType @a @e (JM.pokeElemOff (resolveBufRef @a env dstRef) val oIdx)
            rangeM 0 iters $ \k -> do
              let idx = tid0 + k * stride
              whenM_ (idx `lt` nE) $
                lowerBinaryContractWithFns pSR verts meta rdL rdR wrO idx (idx + 1)
      pure (Right dstRef, st2 + 1)

--------------------------------------------------------------------------------
-- 4. Public Native GPU, CUDA C++ Inspection, CUDAIO, & CUDADejaFu Entry Points
--------------------------------------------------------------------------------

withHostPtrs :: HostInputMap -> ([(Text.Text, Ptr Word8)] -> IO r) -> IO r
withHostPtrs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ vec) : rest) acc =
      VS.unsafeWith vec $ \p -> go rest ((nm, castPtr p) : acc)

withHostPtrArray :: [Ptr Word8] -> (Ptr (Ptr Word8) -> IO r) -> IO r
withHostPtrArray ptrs k =
  allocaArray (max 1 (length ptrs)) $ \arr -> do
    forM_ (zip [0 :: Int ..] ptrs) $ \(idx, p) ->
      Foreign.Storable.pokeElemOff arr idx p
    k arr

withDeviceInputs :: HostInputMap -> ([(Text.Text, CUdeviceptr)] -> IO r) -> IO r
withDeviceInputs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ (vec :: VS.Vector b)) : rest) acc =
      let nBytes = max 8 (VS.length vec * sizeOf (undefined :: b))
       in withCuDeviceArray nBytes $ \dPtr -> do
            when (VS.length vec > 0) $
              VS.unsafeWith vec $ \hPtr ->
                cuMemcpyHtoD dPtr (castPtr hPtr) (fromIntegral (VS.length vec * sizeOf (undefined :: b)))
            go rest ((nm, dPtr) : acc)

withDevicePtrArray :: [CUdeviceptr] -> (CUdeviceptr -> IO r) -> IO r
withDevicePtrArray dptrs k =
  let n = max 1 (length dptrs)
      nBytes = n * sizeOf (undefined :: CUdeviceptr)
   in withCuDeviceArray nBytes $ \dArr -> do
        allocaArray n $ \hArr -> do
          forM_ (zip [0 :: Int ..] dptrs) $ \(idx, dp) ->
            Foreign.Storable.pokeElemOff hArr idx dp
          cuMemcpyHtoD dArr (castPtr hArr) (fromIntegral nBytes)
        k dArr

withDeviceOutBuffers ::
  DimEnv ->
  [SomeRawNode] ->
  ([(SomeRawNode, Int, CUdeviceptr)] -> IO r) ->
  IO r
withDeviceOutBuffers dEnv nodes k = go nodes []
  where
    go [] acc = k (reverse acc)
    go (sn@(SomeRawNode (n :: RawNode sh b)) : rest) acc =
      let nEl = sixEvalSize dEnv (rawNodeShape n)
          nBytes = max 8 (nEl * sizeOf (undefined :: b))
       in withCuDeviceArray nBytes $ \dOut -> go rest ((sn, nEl, dOut) : acc)

readDeviceOutBuffers :: [(SomeRawNode, Int, CUdeviceptr)] -> IO [SomeHostOutput]
readDeviceOutBuffers =
  mapM $ \(SomeRawNode (n :: RawNode sh b), nEl, dOut) -> do
    let sh = rawNodeShape n
        nBytes = max 1 (nEl * sizeOf (undefined :: b))
    allocaBytes nBytes $ \hPtr -> do
      when (nEl > 0) $
        cuMemcpyDtoH hPtr dOut (fromIntegral (nEl * sizeOf (undefined :: b)))
      let typedP :: Ptr b
          typedP = castPtr hPtr
      vec <- VS.generateM nEl (\k -> JM.peekElemOff @IO @Identity (Identity typedP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
      pure (SomeHostOutput sh vec)

mkNativeGPURunner ::
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  CUdeviceptr ->
  CUdeviceptr ->
  CUdeviceptr ->
  CUDARunner IO
mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr =
  CUDARunner $ \lcfg mBounds kernel ->
    withJanusCUDAWithBounds feats mBounds True dev ctx buildCfg (kernel @JanusCUDAMCSE @JanusCUDACSE) $ \launchFn -> do
      launchFn lcfg dInArr dScratch dOutArr
      cuCtxSynchronize

mkCUDAIORunner :: Ptr (Ptr Word8) -> Ptr Word8 -> Ptr (Ptr Word8) -> CUDARunner IO
mkCUDAIORunner inArr scratchP outArr =
  CUDARunner $ \lcfg _ kernel ->
    launchCUDAIOM lcfg (kernel @CUDAIOM @CUDAIO (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr))

mkCUDADejaFuRunner :: CUDAFeatures -> Ptr (Ptr Word8) -> Ptr Word8 -> Ptr (Ptr Word8) -> CUDARunner ConcIO
mkCUDADejaFuRunner feats inArr scratchP outArr =
  CUDARunner $ \lcfg _ kernel ->
    let CUDADejaFuM act = kernel @CUDADejaFuM @CUDADejaFu (CUDADejaFu inArr) (CUDADejaFu scratchP) (CUDADejaFu outArr)
     in launchCUDAMWithFeatures feats lcfg act

syncCudaILPConfig :: CUDACompileConfig -> ILPConfig -> ILPConfig
syncCudaILPConfig cfg ilpCfg =
  ilpCfg
    { ilpTargetCUDA = True,
      ilpHardwareProfile = HWProfileGPU (cudaHardwareProfile cfg),
      ilpPrecisionPolicy = cudaPrecisionPolicy cfg
    }

-- | Compile and execute a @Janus.Tensor@ program on a real NVIDIA CUDA GPU
-- using an existing @(CUdevice, CUctx)@ via 'JanusCUDAMCSE' + @nvcc@ +
-- @nvJitLink@ + @cuLaunchKernel@!
evalTensorCUDAOnDevice ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCUDAOnDevice dev ctx buildCfg cfg dEnv hostInputs tab = do
  feats <- observeCUDAFeatures dev
  let rawNode = buildNode (materialize tab)
      nOut = sixEvalSize dEnv (six @i)
      outBytes = max 8 (nOut * sizeOf (undefined :: a))
  withDeviceInputs hostInputs $ \inDevPairs ->
    withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
      withCuDeviceArray outBytes $ \dOut ->
        withDevicePtrArray [dOut] $ \dOutArr -> do
          let inNames = map fst inDevPairs
          case cudaOptBackend cfg of
            OptClassic -> do
              let fused = fuseNode (cudaFuseConfig cfg) rawNode
                  plan = scheduleNode (cudaPlanConfig cfg) dEnv fused
                  nScratch = max 8 (spScratchBytes plan)
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runPlanWithRunner runner cfg dEnv inNames plan
            OptILP ilpCfg -> do
              let cplan = optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode
                  nScratch = max 8 (cpScratchBytes cplan)
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiClusterPlanWithRunner runner cfg dEnv inNames [cpRootDigest cplan] cplan
          allocaBytes outBytes $ \hOut -> do
            when (nOut > 0) $
              cuMemcpyDtoH hOut dOut (fromIntegral (nOut * sizeOf (undefined :: a)))
            let typedP :: Ptr a
                typedP = castPtr hOut
            VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity typedP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Compile and execute a @Janus.Tensor@ program on CUDA device 0 (creating a
-- bound OS thread and CUDA context automatically, probing 'observeGPUProfile'
-- to calibrate the hardware profile!).
evalTensorCUDA ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCUDA buildCfg cfg dEnv hostInputs tab =
  runInBoundThread $ do
    cuInit 0
    alloca $ \pctx ->
      withCuDevice 0 $ \dev ->
        withCuCtx pctx 0 dev $ \ctx -> do
          gpu <- observeGPUProfile dev
          let cfg' = cfg {cudaHardwareProfile = gpu}
          evalTensorCUDAOnDevice dev ctx buildCfg cfg' dEnv hostInputs tab

-- | Multi-output native CUDA GPU evaluator writing every requested output
-- directly to its own device buffer.
evalMultiTensorCUDAOnDevice ::
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorCUDAOnDevice _ _ _ _ _ _ [] = pure []
evalMultiTensorCUDAOnDevice dev ctx buildCfg cfg dEnv hostInputs nodes = do
  feats <- observeCUDAFeatures dev
  let ilpCfg = case cudaOptBackend cfg of
        OptILP ic -> syncCudaILPConfig cfg ic
        OptClassic -> syncCudaILPConfig cfg defaultGPUILPConfig
      cplan = optimizeMultiToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv nodes
      nScratch = max 8 (cpScratchBytes cplan)
  withDeviceInputs hostInputs $ \inDevPairs ->
    withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
      withCuDeviceArray nScratch $ \dScratch ->
        withDeviceOutBuffers dEnv nodes $ \outDevBufs ->
          withDevicePtrArray [d | (_, _, d) <- outDevBufs] $ \dOutArr -> do
            let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
            runMultiClusterPlanWithRunner runner cfg dEnv (map fst inDevPairs) (cpOutputList cplan) cplan
            readDeviceOutBuffers outDevBufs

evalMultiTensorCUDA ::
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorCUDA buildCfg cfg dEnv hostInputs nodes =
  runInBoundThread $ do
    cuInit 0
    alloca $ \pctx ->
      withCuDevice 0 $ \dev ->
        withCuCtx pctx 0 dev $ \ctx -> do
          gpu <- observeGPUProfile dev
          let cfg' = cfg {cudaHardwareProfile = gpu}
          evalMultiTensorCUDAOnDevice dev ctx buildCfg cfg' dEnv hostInputs nodes

-- | Render EVERY generated native CUDA C++ (@__global__@ kernel source via
-- 'JanusCUDAMCSE') for any full @Janus.Tensor@ program (Classic or ILP,
-- single-stage or multi-stage)!
showTensorCUDA ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  Tab i (Expr a) ->
  [String]
showTensorCUDA cfg dEnv inputNames tab =
  let feats = gpuCUDAFeatures (cudaHardwareProfile cfg)
      rawNode = buildNode (materialize tab)
      runner :: CUDARunner (Writer [(Int, String)])
      runner =
        CUDARunner $ \_ mBounds kernel ->
          let src = showJanusCUDAWithBounds feats mBounds True "janus_tensor_kernel" (kernel @JanusCUDAMCSE @JanusCUDACSE)
           in tell [(0, src)]
      rendered =
        execWriter $
          case cudaOptBackend cfg of
            OptClassic ->
              let fused = fuseNode (cudaFuseConfig cfg) rawNode
                  plan = scheduleNode (cudaPlanConfig cfg) dEnv fused
               in runPlanWithRunner runner cfg dEnv inputNames plan
            OptILP ilpCfg ->
              let cplan = optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode
               in runMultiClusterPlanWithRunner runner cfg dEnv inputNames [cpRootDigest cplan] cplan
   in map snd rendered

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
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDAIORunner inArr scratchP outArr
                runPlanWithRunner runner cfg dEnv (map fst inPtrs) plan
                VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
    OptILP ilpCfg -> do
      let cplan = optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode
          nScratch = max 8 (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDAIORunner inArr scratchP outArr
                runMultiClusterPlanWithRunner runner cfg dEnv (map fst inPtrs) [cpRootDigest cplan] cplan
                VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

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
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runPlanWithRunner runner cfg dEnv (map fst inPtrs) plan
                (res, s1, tr) <- runConcurrent sched mem s0 fullAct
                case res of
                  Left cond -> pure (Left cond, s1, tr)
                  Right () -> do
                    vec <- VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
                    pure (Right vec, s1, tr)
    OptILP ilpCfg -> do
      let cplan = optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode
          nScratch = max 8 (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runMultiClusterPlanWithRunner runner cfg dEnv (map fst inPtrs) [cpRootDigest cplan] cplan
                (res, s1, tr) <- runConcurrent sched mem s0 fullAct
                case res of
                  Left cond -> pure (Left cond, s1, tr)
                  Right () -> do
                    vec <- VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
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
    vec <- VS.generateM nEl (\k -> JM.peekElemOff @IO @Identity (Identity p) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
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
        OptILP ic -> syncCudaILPConfig cfg ic
        OptClassic -> syncCudaILPConfig cfg defaultGPUILPConfig
      cplan = optimizeMultiToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv nodes
      nScratch = max 8 (cpScratchBytes cplan)
  withHostPtrs hostInputs $ \inPtrs ->
    withHostPtrArray (map snd inPtrs) $ \inArr ->
      allocaAligned @Word8 nScratch $ \scratchP ->
        withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
          withHostPtrArray (map snd outBufs) $ \outArr -> do
            let runner = mkCUDAIORunner inArr scratchP outArr
            runMultiClusterPlanWithRunner runner cfg dEnv (map fst inPtrs) (cpOutputList cplan) cplan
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
        OptILP ic -> syncCudaILPConfig cfg ic
        OptClassic -> syncCudaILPConfig cfg defaultGPUILPConfig
      cplan = optimizeMultiToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv nodes
      nScratch = max 8 (cpScratchBytes cplan)
  withHostPtrs hostInputs $ \inPtrs ->
    withHostPtrArray (map snd inPtrs) $ \inArr ->
      allocaAligned @Word8 nScratch $ \scratchP ->
        withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
          withHostPtrArray (map snd outBufs) $ \outArr -> do
            let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                fullAct = runMultiClusterPlanWithRunner runner cfg dEnv (map fst inPtrs) (cpOutputList cplan) cplan
            (res, (), tr) <- runConcurrent roundRobinSched defaultMemType () fullAct
            case res of
              Left cond -> pure (Left cond, tr)
              Right () -> do
                vecs <- readMultiOutBuffersCUDA dEnv outBufs
                pure (Right vecs, tr)

-- | Render native CUDA C++ (@__global__@ kernel source via 'JanusCUDAMCSE')
-- for a single 'CmdCUDA' kernel for inspection and compilation checks!
showStageCUDA ::
  String ->
  (JanusCUDACSE (Ptr Word8) -> JanusCUDACSE (Ptr Word8) -> JanusCUDACSE (Ptr Word8) -> JanusCUDAMCSE ()) ->
  String
showStageCUDA = showJanusCUDA
