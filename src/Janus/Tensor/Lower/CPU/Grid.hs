{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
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

-- | Single-launch CUDA-emulating Argobots CPU lowering for @Janus.Tensor@.
--
-- Mirrors "Janus.Tensor.Lower.CUDA"'s single cooperative grid kernel on the
-- CPU via "Janus.Backend.C.AbtGrid":
--
-- * Emits **1 @.c@ translation unit**, **1 @.so@ shared library**, **2 C
--   functions** (@janus_local_abt_grid_*@ + @janus_main@), and **1 Argobots
--   entry point** (@janus_abt_launch_grid@) per compiled tensor graph or
--   iterative loop, with **0** nested @janus_abt_parallel_for@ launches.
-- * Uses minimum-barrier wavefront scheduling ("Janus.Tensor.Lower.GridSync")
--   so independent stages and same-size pointwise chains run with zero
--   @syncGrid@ barriers between them.
-- * Preserves full AVX-512 \/ AVX2 \/ SSE2 vectorization
--   ("Janus.Tensor.Lower.Vectorize") and cooperative 5-loop BLIS microkernels
--   ("Janus.Tensor.Lower.CPU.BLIS" via 'gridBLISDispatchSIMD').
-- * Validates and lowers 'TensorST' programs cooperatively across all ULTs in
--   the grid using lockstep replicated 'TRef's and lazy per-'MTab' 'STSyncState'
--   barriers.
module Janus.Tensor.Lower.CPU.Grid
  ( -- * Adaptive CPU Grid Geometry
    CPUGridMode (..),
    planCPUGridModeCluster,

    -- * Grid Execution Context & Wavefront Executors
    CPUGridCoopDict (..),
    CPUGridCtx (..),
    mkCPUGridCtx,
    mkSerialCPUGridCtx,
    execClusterPlanGridCPU,
    execClusterGridCPU,
    evalSTStmtsGridCPU,
    evalSTStmtsGridCPUWithPlan,

    -- * Direct In-Janus Lowering & Host Evaluators (Unified Grid Engine)
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUSIMD,
    lowerPreparedNodeCPUIO,
    lowerNodeCPU,
    lowerNodeCPUWithOverride,
    lowerMultiNodesCPU,
    lowerMultiNodesCPUSIMD,
    lowerTensorCPU,
    lowerTensorCPUSIMD,
    lowerTensorCPUWithScratch,
    evalTensorIO,
    evalTensorDejaFu,
    evalMultiTensorIO,

    -- * Single-Launch C Runners & Source Inspection
    evalTensorCWithTreeGrid,
    evalTensorCPortableGrid,
    evalMultiTensorCGrid,
    evalIterateCGrid,
    showTensorCGrid,
    showTensorCPortableGrid,
  )
where

import Control.Monad (foldM, forM, forM_, replicateM, unless, when)
import Control.Monad.Reader (MonadReader, ask)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS8
import Data.Complex (Complex)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT, typeRep)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr, castPtr)
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Backend.C.AbtGrid
  ( AbtGridDims,
    JanusAbtGridCCSE,
    emitAbtGridLaunchCSEWithHints,
    mkAbtGridDims1D,
    queryAbtNumXstreamsC,
    showJanusAbtGrid,
    withJanusAbtGridCachedByKey,
  )
import Janus.Backend.C.Target (SyncOptHints (..))
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDADejaFu (..),
    CUDAThreadInfo (..),
    CmdSharedMem (..),
    CmdSync (..),
    launchCUDADejaFuM,
  )
import Janus.Backend.C.CUDA.CPUSIMD ()
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    HardwareProfile (..),
    MachineProfile (..),
    MathPrecisionPolicy (..),
    defaultCPUProfile,
    observeDefaultCPUProfile,
    resolveEnvMachineProfile,
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Backend.C.Raw (JanusCMT, JanusCT, PortableC)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory
  ( CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
    allocaAligned,
  )
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, CmdLocalFun (emitLocalFunArgsM_), LocalArgs (..), withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDCmp (..),
    ExpSIMDFloat (..),
    ExpSIMDMask (..),
    ExpSIMDReduce (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.Expression.SpecialMath (ExpSpecialMath)
import Janus.SPMD.Types (ExpPair)
import Janus.Tensor.Algebra
  ( SomeSemiring (..),
    StandardSR,
    TensorScalar (..),
    TensorSemiring (..),
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    RowLocalStep (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    SomeSparsePatch (..),
    SparsePatchMode (..),
    clusterExtraScratchBytes,
    clusterId,
    clusterManifestOutputs,
    clusterRawDeps,
    repackClusterPlanWavefront,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    SomeRawNode (..),
    optimizeMultiToClusterPlan,
  )
import Janus.Tensor.Compile.ILP.LoopModel (solvePhase3LinalgBlockSize)
import Janus.Tensor.Compile.Layout (TensorLayout)
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    TileTraversalOrder (..),
    lookupStepCPUSchedule,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ContractScratchPlan (..),
    ContractStepSrc (..),
    ContractWaveStep (..),
    STMTabPlan (..),
    ScratchPolicy (..),
    analyzeSTMTabPlan,
    emptySTMTabPlan,
    planContractWavefront,
    stMultiDirectOutMap,
  )
import Janus.Tensor.Compile.Verified
  ( StepIdx (..),
    digestAliasesFromMap,
    emptyDigestAliases,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Custom (HShapes (..), HViews (..), KernelPrimSpec (..))
import Janus.Tensor.Foil
  ( ExtEvidence (..),
    Name,
    NameBinder,
    S (..),
    VarRole (..),
    binderId,
    dExtFromVoid,
    nameId,
    unsafeBinderAtId,
    unsafeCoerceBinderScope,
    unsafeNameInScope,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    Expr,
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STSliceOp (..),
    STStmt (..),
    STTriMask (..),
    STUpdateMode (..),
    ScalarBinOp (..),
    Tab,
    assertValidSTStmts,
    buildNode,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    kernelOutDigest,
    materialize,
    mkReduce,
    monoidSpecAccBytes,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    stMultiOutDigest,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxKind (..),
    IxMorph (..),
    IxSet (..),
    SIx (..),
    isOrdinalIdentityIso,
    sixEvalSize,
  )
import Janus.Tensor.Lower.CPU.BLIS
  ( BLISDispatch (..),
    BLISDispatchSIMD (..),
    BLISInput (..),
    BLISOutput (..),
    TriTrans (..),
    TriUplo (..),
    WritebackMode (..),
    blisGemmUpdateGeneric,
    blisGemmUpdateSIMDWithBoundsDispatch,
    blisSyrkUpdateGeneric,
    blisSyrkUpdateSIMDWithBoundsDispatch,
    forkJoinBLISDispatch,
    forkJoinBLISDispatchSIMD,
    gridBLISDispatch,
    gridBLISDispatchSIMD,
    gridDispatchRangeNoSync,
    lowerBLISContractGenericWithIODispatch,
    lowerBLISContractSIMDWithIODispatch,
    lowerBLISTraceSIMDWithIODispatch,
    lowerTiledTransposeBatchedCPUWithIODispatch,
    readPtrWithLayout,
    withPanelBuffer,
    writePtrWithLayout,
  )
import Janus.Tensor.Lower.CPU.Core
  ( AssocScanMode (..),
    CPUFastIO (..),
    CPUSIMDDict (..),
    CompileConfig (..),
    HoistedReduce (..),
    HostInput (..),
    HostInputMap,
    InputMap,
    LowerEnv (..),
    LoweredMonoid (..),
    PreparedNode (..),
    SimdHoistItem (..),
    SomeExp (..),
    SomeHostOutput (..),
    SomeMTabPtr (..),
    SomeRef (..),
    SomeSIxSpec (..),
    SomeTensorView (..),
    STLowerHooks (..),
    StrictFrame (..),
    analyzeSTOutline,
    atomicUpdateDigestElemE,
    atomicAddScalarElemE,
    axisStrides,
    bindRowLocalMTabs,
    bindingsHaveBigReduce,
    bindingsTestIxZero,
    buildCInputMap,
    collectBindingsScalarNodes,
    collectSTMTabShapes,
    compileClusterBindings,
    compileConfigCacheKey,
    compileExpr1,
    compileExprGo,
    compileIx1,
    compileLoweredCombine,
    compileRowLocalBindings,
    compileSimpleSTStmts,
    constFillOfNode,
    copyFrozenMTabWithPost,
    copySTMultiOutsCPU,
    copySlice,
    defaultSerialSTHooks,
    digestLayoutInfo,
    digestPhysicalSize,
    estClusterBindingsWork,
    estExprWork,
    estSTStmtsWork,
    evalClusterBindings,
    evalExprE,
    evalHoistedGuardsCPU,
    evalHoistedLetsCPU,
    evalIxE,
    evalLitE,
    evalMonoidEmptyValE,
    evalSTContractUpdateGeneric,
    evalSTReduceSerial,
    evalSTStmtsWithHooks,
    evalSTStmtsWithPlan,
    exprHasBranch,
    exprTestsIxZero,
    hoistBindingsInvariantReduces,
    hoistBindingsInvariantScalars,
    hoistExprInvariantScalars,
    hoistedReduceMentionsAnyVar,
    hostScratchPolicy,
    invokeKernelCPU,
    isAccumWriteStmt,
    lookupDigestPtr,
    lookupMTabPtr,
    lookupNodePtr,
    lowerAccumSerial,
    lowerAccumSerialDigest,
    lowerBinaryContractWithFns,
    lowerFillZero,
    lowerMonoidSpec,
    monoidSpecAtomicUpdate,
    nodeLayoutInfo,
    peelIxZeroBindings,
    peelIxZeroExpr,
    preloadScalarNodes,
    prepareNodeCPU,
    prepareNodeCPUWithTree,
    preparedScratchBytes,
    readDigestElemE,
    readMultiOutBuffers,
    readNodeElemE,
    resolveEnvAlias,
    runCE,
    scalarSubE,
    scalarAddE,
    serialUpdateDigestElemE,
    sfFst,
    sfSnd,
    shouldUseKoggeStoneCPU,
    splitPreparedNodeInvariant,
    stContractStaticBounds,
    stMultiOutDigestsList,
    stMultiOutSpecsTag,
    tryEvalConstSmallTable,
    tryRunFastClusterBindingsRangeIO,
    tryRunFastSimpleSTParForIO,
    withEnvLocalArgs,
    withHostInputPtrs,
    withMultiOutBuffers,
    withOutlinePtrs,
    withScratchBytes,
    writeDigestElemE,
    writeSTRefVal,
  )
import Janus.Tensor.Lower.GridProgram (execGridWaves, planClusterWaves)
import Janus.Tensor.Lower.GridSync
  ( GridMemRegion (..),
    GridStageAccess (..),
    STAccessLoc (..),
    STSyncState (..),
    STSyncTarget (..),
    exprReadMTabs,
    exprReadsDigestOnlyAtVar,
    spanCoalesceableSerialST,
    iterStepScalarDigestsByName,
    ixReadMTabs,
    resolveDigestAlias,
    stContractAccessLocs,
    stDowngradeSlices,
    stForPreSyncNeeded,
    stHasDirtyW,
    stHasHazardLoc,
    stLocMapFromSet,
    stMultiOutsDirty,
    stMultiOutsNeedCopy,
    stNewMTabAccessLocs,
    stParForAccessLocs,
    stStmtsExitState,
    stSyncAfterLoc,
    stSyncEmpty,
    stSyncJoin,
    stSyncMarkLoc,
    stWhilePreSyncNeeded,
    stmtsReadWriteMTabs,
  )
import Janus.Tensor.Lower.Vectorize
  ( OuterUnswitchPlan (..),
    ReduceVecPlan (..),
    SKMultiRHS (..),
    SKTileSource (..),
    SimdReduceOp (..),
    Stencil1DMatch (..),
    SymbolicKernel2DMatch (..),
    TiledPermuteNDMatch (..),
    TopReduceLet (..),
    TopReduceMatch (..),
    VecCallbacks (..),
    VecPlan (..),
    VecScalarKind (..),
    analyzeClusterForVec,
    analyzeOuterUnswitch,
    analyzeReduceVec,
    emitClusterForVecStep,
    emitReduceBodyVecStep,
    layoutVecCapOf,
    matchStencil1D,
    matchSymbolicKernel2D,
    matchTiledPermuteND,
    matchTopReduce,
    stridedPhysOrdE,
  )
import Janus.Tensor.Types (TensorView (..), mkTensorView, mkTensorViewWithDims)
import Janus.Typed (JanusTyped)
import Test.DejaFu.Conc (Condition, Trace)

--------------------------------------------------------------------------------
-- 1. Adaptive CPU Grid Geometry & Scratch Sizing
--------------------------------------------------------------------------------

-- | Launch geometry for single-grid Argobots CPU execution.
data CPUGridMode
  = -- | Strictly 1 block x 1 thread (takes 0-overhead stack fast path).
    CPUGridSerial
  | -- | @blockDim = 1@, @gridDim = min cap (janus_abt_num_xstreams())@.
    CPUGridFlat !Int
  | -- | @blockDim = blkDim@, @gridDim = min gCap (max 1 (nEs / blkDim))@.
    CPUGridBlocked !Int !Int
  | -- | Explicit @(gridDim, blockDim)@ override (e.g., for oversubscription tests).
    CPUGridExplicit !Int !Int
  deriving (Eq, Ord, Show)


cpuGridSyncHints :: CPUGridMode -> SyncOptHints
cpuGridSyncHints = \case
  CPUGridSerial -> SyncOptHints (Just 1) (Just 1) (Just 1) True 16384
  CPUGridFlat cap ->
    let gCap = max 1 cap
     in SyncOptHints (if gCap <= 1 then Just 1 else Nothing) (Just gCap) (Just 1) True 16384
  CPUGridBlocked gCap bDim ->
    let g = max 1 gCap
     in SyncOptHints (if g <= 1 then Just 1 else Nothing) (Just g) (Just (max 1 bDim)) True 16384
  CPUGridExplicit g b ->
    let g' = max 1 g
     in SyncOptHints (Just g') (Just g') (Just (max 1 b)) True 16384
align64 :: Int -> Int
align64 x
  | x <= 0 = 0
  | otherwise = ((x + 63) `div` 64) * 64

modeMaxThreads :: CPUGridMode -> Int
modeMaxThreads = \case
  CPUGridSerial -> 1
  CPUGridFlat cap -> max 1 cap
  CPUGridBlocked gCap bDim -> max 1 gCap * max 1 bDim
  CPUGridExplicit g b -> max 1 g * max 1 b

modeBlockDim :: CPUGridMode -> Int
modeBlockDim = \case
  CPUGridSerial -> 1
  CPUGridFlat _ -> 1
  CPUGridBlocked _ bDim -> max 1 bDim
  CPUGridExplicit _ b -> max 1 b

combineGridModes :: CPUGridMode -> CPUGridMode -> CPUGridMode
combineGridModes a b = case (a, b) of
  (CPUGridExplicit g b0, _) -> CPUGridExplicit g b0
  (_, CPUGridExplicit g b0) -> CPUGridExplicit g b0
  (CPUGridSerial, x) -> x
  (x, CPUGridSerial) -> x
  (CPUGridBlocked g1 b1, CPUGridBlocked g2 b2) -> CPUGridBlocked (max g1 g2) (max b1 b2)
  (CPUGridBlocked g1 b1, CPUGridFlat c2) -> CPUGridBlocked (max g1 c2) b1
  (CPUGridFlat c1, CPUGridBlocked g2 b2) -> CPUGridBlocked (max c1 g2) b2
  (CPUGridFlat c1, CPUGridFlat c2) -> CPUGridFlat (max c1 c2)

-- | Maximum number of parallel work units exposed by an ST statement list.
stStmtsParUnits :: CompileConfig -> DimEnv -> [STStmt n] -> Int
stStmtsParUnits cfg dEnv stms0 = goList False stms0
  where
    parThresh = ccParallelThreshold cfg
    isTestOverride = parThresh <= 4
    workThresh = if isTestOverride then max 2048 (parThresh * 4) else parThresh * 32
    loopMinN = if isTestOverride then 2 else max 64 (parThresh `div` 4)
    loopWorkThresh = if isTestOverride then max 16384 (parThresh * 32) else parThresh * 256
    newMTabThresh = if isTestOverride then max 1024 parThresh else max 4096 (parThresh * 16)
    tabShapes = collectSTMTabShapes dEnv stms0
    maxTabDim =
      let dims = [max r c | (_, Just (r, c)) <- IM.elems tabShapes]
       in if null dims then 32 else foldl' max 1 dims
    estLoopBoundWork :: [STStmt m] -> Int
    estLoopBoundWork = min 100000 . sum . map goW
      where
        goW :: STStmt m -> Int
        goW = \case
          STNewRef _ e -> 2 + estExprWork dEnv e
          STWriteRef _ e -> 2 + estExprWork dEnv e
          STNewMTab _ sh _ -> min 10000 (sixEvalSize dEnv sh)
          STWriteMTab _ _ _ e -> 4 + estExprWork dEnv e
          STAtomicAddMTab _ _ _ e -> 8 + estExprWork dEnv e
          STFor sh _ b -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goW b)))
          STParFor sh _ b -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goW b)))
          STWhile _ b -> min 100000 (min 32 (max 4 maxTabDim) * max 4 (sum (map goW b)))
          STWhen _ b -> max 4 (sum (map goW b))
          STReduce _ sh _ e _ -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (estExprWork dEnv e))
          STContractUpdate _ _ sA sB sC _ ->
            case stContractStaticBounds dEnv tabShapes sA sB sC of
              (Just m, Just n, Just k) -> m * n * max 1 k
              _ -> 4096
    parFits inLoop n w =
      if inLoop
        then n >= loopMinN && (n >= parThresh || n * w >= loopWorkThresh)
        else n >= 2 && (n >= parThresh || (n >= max 2 (parThresh `div` 4) && n * w >= workThresh))
    goList :: Bool -> [STStmt m] -> Int
    goList inLoop = foldl' max 0 . map (go inLoop)
    go :: Bool -> STStmt m -> Int
    go inLoop = \case
      STParFor sh _ body ->
        let n = sixEvalSize dEnv sh
            w = estLoopBoundWork body
         in if parFits inLoop n w then n else 0
      STReduce _ sh _ bodyE _ ->
        let n = sixEvalSize dEnv sh
            w = estExprWork dEnv bodyE
         in if parFits inLoop n w then n else 0
      STNewRef _ (EReduce _ _ sh _ bodyE) ->
        let n = sixEvalSize dEnv sh
            w = estExprWork dEnv bodyE
         in if parFits inLoop n w then n else 0
      STWriteRef _ (EReduce _ _ sh _ bodyE) ->
        let n = sixEvalSize dEnv sh
            w = estExprWork dEnv bodyE
         in if parFits inLoop n w then n else 0
      STNewMTab _ sh _ ->
        let n = sixEvalSize dEnv sh
         in if n >= newMTabThresh then n else 0
      STContractUpdate _ _ sA sB sC _ ->
        let mnCut = if isTestOverride then max 1024 parThresh else max 2048 (parThresh * 8)
            mnkCut = if isTestOverride then max 32768 (workThresh * 16) else max 65536 (parThresh * 256)
            tabMaxDims s = case IM.lookup (nameId (smsTabId s)) tabShapes of
              Just (_, Just (r, c)) -> Just (max r c)
              Just (sz, Nothing) -> Just (max 1 sz)
              Nothing -> Nothing
            dynFallback = case (tabMaxDims sA, tabMaxDims sB, tabMaxDims sC) of
              (Just dA, Just dB, Just dC) ->
                let mEst = min dA dC
                    nEst = min dB dC
                    kEst = min dA dB
                 in if mEst * nEst <= mnCut && mEst * nEst * max 1 kEst <= mnkCut
                      then 0
                      else max 8 (cpuNumCores (ccHardwareProfile cfg))
              _ -> max 8 (cpuNumCores (ccHardwareProfile cfg))
         in case stContractStaticBounds dEnv tabShapes sA sB sC of
              (Just m, Just n, Just k)
                | m * n <= mnCut && m * n * max 1 k <= mnkCut -> 0
                | otherwise -> max 8 (cpuNumCores (ccHardwareProfile cfg))
              _ -> dynFallback
      STFor sh _ body -> if sixEvalSize dEnv sh > 0 then goList True body else 0
      STWhile _ body -> goList True body
      STWhen _ body -> goList inLoop body
      _ -> 0

stStmtsHasCoopWork :: CompileConfig -> DimEnv -> [STStmt n] -> Bool
stStmtsHasCoopWork cfg dEnv stms =
  ccUseParallel cfg && stStmtsParUnits cfg dEnv stms >= 2

-- | True when a flat CPU loop of size @nElems@ and per-element work @bodyWork@
-- meets the CPU parallelization threshold.
cpuShouldParFor :: CompileConfig -> Int -> Int -> Bool
cpuShouldParFor cfg nElems bodyWork =
  let parThresh = ccParallelThreshold cfg
      isTestOverride = parThresh <= 4
      workThresh = if isTestOverride then max 2048 (parThresh * 4) else parThresh * 32
      minWorkElems = if isTestOverride then 2 else max 64 (parThresh `div` 4)
   in ccUseParallel cfg
        && nElems >= 2
        && (nElems >= parThresh || (nElems >= minWorkElems && nElems * bodyWork >= workThresh))

-- | True when any step of a 'ContractionTree' exceeds the CPU parallelization
-- threshold (matching BLIS's internal parallelization cutoffs).
contractTreeShouldParCPU :: CompileConfig -> Hypergraph -> ContractSpec n i a -> Maybe ContractionTree -> Int -> Bool
contractTreeShouldParCPU cfg hg spec mTree nOut =
  let parThresh = ccParallelThreshold cfg
      workThresh = max 2048 (parThresh * 4)
      verts = hgVerts hg
      opArr = IM.fromList (zip [0 ..] (csOperands spec))
      stepPar = \case
        CLeaf eid survLs ->
          case IM.lookup eid opArr of
            Just (ContractOperand _ rawLs) | rawLs == survLs -> False
            Just (ContractOperand _ rawLs) ->
              let outN = product [IM.findWithDefault 1 v verts | v <- survLs]
                  cN = product [IM.findWithDefault 1 v verts | v <- rawLs, v `notElem` survLs]
               in outN >= parThresh || outN * cN >= workThresh * 4
            Nothing -> True
        CBinary meta l r ->
          let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
              mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
              nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
              kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
              stepOut = bDim * mDim * nDim
              flops = stepOut * max 1 kDim
           in stepOut >= parThresh || flops >= workThresh * 4 || stepPar l || stepPar r
   in ccUseParallel cfg && case mTree of
        Just tr -> stepPar tr
        Nothing ->
          let totOp = foldl' max nOut (IM.elems verts)
           in nOut >= parThresh || totOp * nOut >= workThresh * 4

accumStmtsParUnits :: CompileConfig -> DimEnv -> [AccumStmt n i a] -> Int
accumStmtsParUnits cfg dEnv = foldl' max 0 . map go
  where
    go :: AccumStmt m i a -> Int
    go = \case
      AccumParFor sh _ body ->
        let n = sixEvalSize dEnv sh
         in max (if n >= ccParallelThreshold cfg then n else 0) (accumStmtsParUnits cfg dEnv body)
      AccumWhen _ body -> accumStmtsParUnits cfg dEnv body
      AccumWrite {} -> 0

-- | Inspect an ILP 'ClusterPlan' and select its adaptive 'CPUGridMode'.
planCPUGridModeCluster :: CompileConfig -> DimEnv -> ClusterPlan -> CPUGridMode
planCPUGridModeCluster cfg dEnv cplan =
  case ccCPUGridOverride cfg of
    Just (g, b) -> CPUGridExplicit (max 1 g) (max 1 b)
    Nothing
      | not (ccUseParallel cfg) -> CPUGridSerial
      | otherwise ->
          let capLim = max 64 (2 * max 1 (cpuNumCores (ccHardwareProfile cfg)))
              maxUnits = foldl' max 0 (map clusterParUnits (cpClusters cplan))
              singleRowLocalBlk =
                foldl'
                  max
                  0
                  [ if outerD == 1 && innerD >= parThresh then min 8 (max 2 (innerD `div` 32)) else 0
                    | ClusterRowLocal _ _ _ outerD innerD _ _ _ _ _ _ <- cpClusters cplan
                  ]
           in if singleRowLocalBlk >= 2 && maxUnits < 2
                then CPUGridBlocked 1 singleRowLocalBlk
                else
                  if maxUnits >= 2
                    then CPUGridFlat (min capLim maxUnits)
                    else CPUGridSerial
  where
    parThresh = ccParallelThreshold cfg
    workThresh = max 2048 (parThresh * 4)
    clusterParUnits :: FusedCluster -> Int
    clusterParUnits = \case
      ClusterFor _ cfSh nElems ixVar bindings patches _ ->
        let (hReds, bs1) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
            redU = foldl' max 0 [let rN = sixEvalSize dEnv rSh in if rN >= 1024 then rN else 0 | HoistedReduce _ _ rSh _ _ _ _ <- hReds]
            w = estClusterBindingsWork dEnv bs1
            forU = if nElems >= 2 && (nElems >= parThresh || nElems * w >= workThresh) then nElems else 0
            -- Also catch TopReduce when nElems == 1 and inner reduce is big
            topRedU =
              case matchTopReduce dEnv (const (layoutVecCapOf Nothing)) bindings of
                Just (TopReduceMatch _ _ _ redDim _ _ _ _ _ _ _ _) | redDim >= 1024 -> redDim
                _ -> 0
            symKernU =
              case matchSymbolicKernel2D dEnv (const (layoutVecCapOf Nothing)) cfSh nElems (nameId ixVar) bindings of
                Just sk | skNumI sk >= 2 && (skNumI sk * skNumJ sk * skNumRHS sk >= 2048 || skNumI sk >= parThresh) -> skNumI sk
                _ -> 0
            patchU = foldl' max 0 [if spParamElems p >= parThresh then spParamElems p else 0 | p <- patches]
         in max (max (max (max redU forU) topRedU) symKernU) patchU
      ClusterRowLocal _ _ _ outerD innerD _ _ _ _ _ _ ->
        if outerD >= 2 && outerD * innerD >= parThresh then outerD else 0
      ClusterScanSeq {} -> 0
      ClusterAssocScan _ _ _ nElems _ _ _ _ _ _ _ _ _ _ _ ->
        if shouldUseKoggeStoneCPU cfg nElems then min 32 (max 2 (nElems `div` 256)) else 0
      ClusterScatter _ _ nSrc _ _ scats _ ->
        let dstMax = foldl' max 0 [nDst | SomeScatterOp _ _ _ nDst _ _ _ <- scats]
         in max (if nSrc >= parThresh then nSrc else 0) (if dstMax >= parThresh then dstMax else 0)
      ClusterContract _ _ _ _ _ spec tree nOut _ _ _ _ _ patches _ ->
        let hg = fromContractSpec dEnv spec
            patchU = foldl' max 0 [if spParamElems p >= parThresh then spParamElems p else 0 | p <- patches]
         in max
              ( if contractTreeShouldParCPU cfg hg spec (Just tree) nOut
                  then max 8 (cpuNumCores (ccHardwareProfile cfg))
                  else 0
              )
              patchU
      ClusterRunAccum _ _ _ _ nElems _ (AccumProgram stms) ->
        max (if nElems >= parThresh then nElems else 0) (accumStmtsParUnits cfg dEnv stms)
      ClusterRunST _ _ _ _ _ _ _ _ (STProgram stms _) _ _ _ _ _ -> stStmtsParUnits cfg dEnv stms
      ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ -> stStmtsParUnits cfg dEnv stms
      ClusterKernelPrim {} -> 0
      ClusterIterate _ _ _ _ st diag _ _ _ _ mPreP mLoopP _ ->
        let stSize = sixEvalSize dEnv st
            diagSize = sixEvalSize dEnv diag
            lp = case mLoopP of
              Just p -> p
              Nothing -> error "planCPUGridModeCluster: ClusterIterate missing pre-planned citStepLoopPlan"
            cfgNoOv = cfg {ccCPUGridOverride = Nothing}
            m1 = planCPUGridModeCluster cfgNoOv dEnv lp
            m2 = maybe CPUGridSerial (planCPUGridModeCluster cfgNoOv dEnv) mPreP
            subU = case combineGridModes m1 m2 of
              CPUGridSerial -> 0
              m -> modeMaxThreads m
            copyU = max (if stSize >= parThresh then stSize else 0) (if diagSize >= parThresh then diagSize else 0)
         in max subU copyU

-- | Maximum monoid accumulator byte width across a plan (floored at 64B for
-- cache-line isolation between threads in 'cgcCoopBuf').
exprMaxMonoidBytes :: forall n a. RawExpr n a -> Int
exprMaxMonoidBytes = go
  where
    goH :: forall m ts. HExprArgs m ts -> Int
    goH HANil = 0
    goH (HACons e r) = max (go e) (goH r)
    go :: forall m b. RawExpr m b -> Int
    go = \case
      EReduce _ mon _ _ body -> max (monoidSpecAccBytes mon) (go body)
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> max (go x) (go y)
      ECmp _ _ x y -> max (go x) (go y)
      ESelect _ c t f -> max (go c) (max (go t) (go f))
      EIf _ c t f -> max (go c) (max (go t) (go f))
      ELet _ _ r b -> max (go r) (go b)
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> max (go r) (go i)
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      ERunSTScalar _ (STProgram ss (RawExprS r)) -> max (stStmtsMaxMonoidBytes ss) (go r)
      EGuardedAffine _ _ _ _ b -> go b
      _ -> 0

stStmtsMaxMonoidBytes :: [STStmt n] -> Int
stStmtsMaxMonoidBytes = foldl' max 0 . map go
  where
    go :: STStmt m -> Int
    go = \case
      STNewRef _ e -> exprMaxMonoidBytes e
      STWriteRef _ e -> exprMaxMonoidBytes e
      STWriteMTab _ _ _ e -> exprMaxMonoidBytes e
      STAtomicAddMTab _ _ _ e -> exprMaxMonoidBytes e
      STFor _ _ b -> stStmtsMaxMonoidBytes b
      STParFor _ _ b -> stStmtsMaxMonoidBytes b
      STWhile c b -> max (exprMaxMonoidBytes c) (stStmtsMaxMonoidBytes b)
      STWhen c b -> max (exprMaxMonoidBytes c) (stStmtsMaxMonoidBytes b)
      STReduce mon _ _ b _ -> max (monoidSpecAccBytes mon) (exprMaxMonoidBytes b)
      _ -> 0

clusterPlanMaxMonoidBytes :: CompileConfig -> DimEnv -> ClusterPlan -> Int
clusterPlanMaxMonoidBytes cfg dEnv cplan =
  max 64 (foldl' max 64 (map goCl (cpClusters cplan)))
  where
    goBs :: [SomeClusterBinding l] -> Int
    goBs = foldl' max 0 . map (\(SomeClusterBinding _ _ _ _ _ e) -> exprMaxMonoidBytes e)
    goPatches :: [SomeSparsePatch] -> Int
    goPatches =
      foldl' max 0
        . map
          ( \(SomeSparsePatch {spGuard = mG, spValExpr = vE}) ->
              max (exprMaxMonoidBytes vE) (maybe 0 exprMaxMonoidBytes mG)
          )
    goCl = \case
      ClusterFor _ _ _ _ bs patches _ -> max (goBs bs) (goPatches patches)
      ClusterContract _ _ _ _ _ _ _ _ _ _ _ postBs _ patches _ -> max (goBs postBs) (goPatches patches)
      ClusterRowLocal _ _ _ _ _ _ _ _ _ steps _ -> foldl' max 0 [goBs bs | RowLocalStep _ bs _ <- steps]
      ClusterAssocScan _ mon _ _ _ preBs inE _ _ _ _ postBs _ _ _ ->
        max (monoidSpecAccBytes mon) (max (goBs preBs) (max (exprMaxMonoidBytes inE) (goBs postBs)))
      ClusterRunST _ _ _ _ _ _ _ _ (STProgram ss _) _ _ postBs _ _ ->
        max (stStmtsMaxMonoidBytes ss) (goBs postBs)
      ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ -> stStmtsMaxMonoidBytes stms
      ClusterIterate _ _ _ _ _ _ _ _ _ _ mPreP mLoopP _ ->
        let lp = case mLoopP of
              Just p -> p
              Nothing -> error "clusterPlanMaxMonoidBytes: ClusterIterate missing pre-planned citStepLoopPlan"
         in max
              (clusterPlanMaxMonoidBytes cfg dEnv lp)
              (maybe 64 (clusterPlanMaxMonoidBytes cfg dEnv) mPreP)
      _ -> 64

-- | Estimate static per-slot byte capacity for the 3-slot cooperative BLIS
-- shared panel arena (@packB@, @packA@, @cWork@). Returns @0@ for serial grids
-- or plans without parallel BLIS contractions (zero overhead for non-GEMM plans).
clusterPlanBLISSlotBytes :: CompileConfig -> DimEnv -> CPUGridMode -> ClusterPlan -> Int
clusterPlanBLISSlotBytes cfg dEnv mode cplan
  | modeMaxThreads mode <= 1 = 0
  | otherwise =
      let needBLIS = any clHasParBLIS (cpClusters cplan)
          clHasParBLIS = \case
            ClusterContract _ _ _ _ _ spec tree nOut _ _ _ _ _ _ _ ->
              contractTreeShouldParCPU cfg (fromContractSpec dEnv spec) spec (Just tree) nOut
            ClusterRunST _ _ _ _ _ _ _ _ (STProgram ss _) _ _ _ _ _ ->
              stStmtsHasCoopWork cfg dEnv ss && stHasContract ss
            ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ ->
              stStmtsHasCoopWork cfg dEnv stms && stHasContract stms
            ClusterIterate _ _ _ _ _ _ _ _ _ _ mPre mLp _ ->
              maybe False (any clHasParBLIS . cpClusters) mPre
                || maybe False (any clHasParBLIS . cpClusters) mLp
            _ -> False
          stHasContract :: [STStmt n] -> Bool
          stHasContract = any $ \case
            STContractUpdate {} -> True
            STFor _ _ b -> stHasContract b
            STParFor _ _ b -> stHasContract b
            STWhile _ b -> stHasContract b
            STWhen _ b -> stHasContract b
            _ -> False
       in if needBLIS then max 524288 (modeMaxThreads mode * 32768) else 0

-- | Whether an ST statement list contains any cooperative 'STReduce'.
stStmtsHasReduce :: [STStmt n] -> Bool
stStmtsHasReduce = any $ \case
  STReduce {} -> True
  STFor _ _ b -> stStmtsHasReduce b
  STParFor _ _ b -> stStmtsHasReduce b
  STWhile _ b -> stStmtsHasReduce b
  STWhen _ b -> stStmtsHasReduce b
  _ -> False

-- | Compute @(coopBufOff, slotStride, ptrSlotOff, blisArenaOff, blisSlotBytes, totalScratchBytes)@
-- for the 64B-aligned grid scratch tail appended after plan scratchpad bytes.
-- Allocates 10 banks in @coopBuf@ (2x4 ping-pong for top-level reductions +
-- 2x1 ping-pong for outlined cooperative ST helpers) for 1-barrier cooperative
-- reductions, plus 3 static BLIS shared panel slots when @blisSlotBytes > 0@.
computeGridScratchLayout :: Int -> Int -> Int -> Int -> (Int, Int, Int, Int, Int, Int)
computeGridScratchLayout baseScratchBytes maxThreads maxMonoidBytes blisSlotBytes0 =
  let baseAligned = align64 (max 0 baseScratchBytes)
      slotStride = align64 (max 64 maxMonoidBytes)
      coopBytes = align64 (10 * max 1 maxThreads * slotStride)
      ptrSlotOff = baseAligned + coopBytes
      blisArenaOff = ptrSlotOff + 64
      blisSlotBytes = if blisSlotBytes0 > 0 then align64 blisSlotBytes0 else 0
      totalBytes = blisArenaOff + 3 * blisSlotBytes
   in (baseAligned, slotStride, ptrSlotOff, blisArenaOff, blisSlotBytes, totalBytes)

-- | Resolve host-side launch dimensions for 'emitAbtGridLaunchCSE', querying
-- @janus_abt_num_xstreams()@ dynamically for 'CPUGridFlat' / 'CPUGridBlocked'.
resolveLaunchDimsC :: forall t. CPUGridMode -> JanusCMT t (AbtGridDims t)
resolveLaunchDimsC = \case
  CPUGridSerial -> pure (mkAbtGridDims1D 1 1)
  CPUGridExplicit g b -> pure (mkAbtGridDims1D (fromIntegral (max 1 g)) (fromIntegral (max 1 b)))
  CPUGridFlat cap -> do
    nEs <- queryAbtNumXstreamsC
    let capE = fromIntegral (max 1 cap) :: JanusCT t Int32
        gxI = ifThenElse (nEs `lt` capE) nEs capE
        gxU = toIntegral (ifThenElse (gxI `lt` 1) 1 gxI) :: JanusCT t Word32
    pure (mkAbtGridDims1D gxU 1)
  CPUGridBlocked gCap bDim -> do
    nEs <- queryAbtNumXstreamsC
    let bE = fromIntegral (max 1 bDim) :: JanusCT t Int32
        gCapE = fromIntegral (max 1 gCap) :: JanusCT t Int32
        gRaw = nEs `quotient` bE
        gPos = ifThenElse (gRaw `lt` 1) 1 gRaw
        gClamped = ifThenElse (gPos `lt` gCapE) gPos gCapE
    pure (mkAbtGridDims1D (toIntegral gClamped) (fromIntegral (max 1 bDim)))

--------------------------------------------------------------------------------
-- 2. Grid Execution Context & Primitive Partition / Reduction Combinators
--------------------------------------------------------------------------------

type CmdCPUGrid m e =
  ( CmdParWorker m e,
    CmdSync m,
    CmdSharedMem m e,
    MonadReader (CUDAThreadInfo e) m
  )

-- | Runtime witness that @m@ supports cooperative multi-thread grid barriers,
-- block shared memory, and CUDA thread coordinates ('CUDAThreadInfo').
-- Present for 'JanusAbtGridCCSE' and 'CUDADejaFuM'; 'Nothing' for strictly
-- single-thread host\/embedded 'CmdParWorker' lowering ('IO', 'JanusCMCSE').
data CPUGridCoopDict m e where
  CPUGridCoopDict ::
    (CmdSync m, CmdSharedMem m e, MonadReader (CUDAThreadInfo e) m) =>
    CPUGridCoopDict m e

data CPUGridCtx m e = CPUGridCtx
  { cgcGlobalTid :: !(e Int64),
    cgcNumThreads :: !(e Int64),
    cgcMaxThreads :: !Int,
    cgcBlockDim :: !Int,
    cgcCoop :: !(Maybe (CPUGridCoopDict m e)),
    cgcCoopBuf :: !(e (Ptr Word8)),
    cgcCoopSlotStride :: !Int,
    -- | Byte stride between ping-pong halves of @cgcCoopBuf@.
    cgcCoopHalfBytes :: !Int,
    -- | Ping-pong bank selector (@0@ or @1@) enabling 1-barrier cooperative
    -- reductions instead of 2-barrier gather+release reductions.
    cgcCoopPhase :: !(Maybe (Ref m e Int64)),
    -- | Four per-slot ping-pong phase refs for concurrent wave-parallel
    -- single-bank cooperative reductions across the 8-bank @cgcCoopBuf@.
    cgcCoopSlotPhases :: ![Ref m e Int64],
    cgcPtrSlot :: !(e (Ptr (Ptr Word8))),
    cgcBLISBuf :: !(e (Ptr Word8)),
    cgcBLISSlotBytes :: !Int,
    cgcBLIS :: !(BLISDispatch m e),
    cgcBLISSIMD :: !(Maybe (BLISDispatchSIMD m e))
  }

mkCPUGridCtx ::
  forall m e.
  (CmdCPUGrid m e) =>
  CPUSIMDDict m e ->
  CPUGridMode ->
  e (Ptr Word8) -> -- scratch base
  Int -> -- coopBufOff
  Int -> -- slotStride
  Int -> -- ptrSlotOff
  Int -> -- blisArenaOff
  Int -> -- blisSlotBytes
  m (CPUGridCtx m e)
mkCPUGridCtx simdDict mode scratchPtr coopOff slotStride ptrSlotOff blisArenaOff blisSlotBytes =
  withJanusType @Int64 @e $
    withJanusType @Word8 @e $
      withJanusType @(Ptr Word8) @e $ do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
            tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            gdim = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
            gTid = bid * bdim + tid
            nThr = gdim * bdim
            maxT = modeMaxThreads mode
            blkD = modeBlockDim mode
            coopBuf = ptrAdd scratchPtr (fromIntegral coopOff)
            ptrSlot = fromVoidPtr (toVoidPtr (ptrAdd scratchPtr (fromIntegral ptrSlotOff))) :: e (Ptr (Ptr Word8))
            blisArena = ptrAdd scratchPtr (fromIntegral blisArenaOff)
            (bDisp, mSimdDisp) = case simdDict of
              HasCPUSIMD _ ->
                let dSimd = gridBLISDispatchSIMD maxT gTid nThr ptrSlot blisArena blisSlotBytes
                 in (bdsBase dSimd, Just dSimd)
              NoCPUSIMD ->
                (gridBLISDispatch maxT gTid nThr ptrSlot blisArena blisSlotBytes, Nothing)
        mPhase <- if maxT > 1 then Just <$> newRef (0 :: e Int64) else pure Nothing
        slotPhases <-
          if maxT > 1
            then sequence [newRef (0 :: e Int64), newRef (0 :: e Int64), newRef (0 :: e Int64), newRef (0 :: e Int64)]
            else pure []
        pure
          CPUGridCtx
            { cgcGlobalTid = gTid,
              cgcNumThreads = nThr,
              cgcMaxThreads = maxT,
              cgcBlockDim = blkD,
              cgcCoop = Just CPUGridCoopDict,
              cgcCoopBuf = coopBuf,
              cgcCoopSlotStride = slotStride,
              cgcCoopHalfBytes = 4 * max 1 maxT * slotStride,
              cgcCoopPhase = mPhase,
              cgcCoopSlotPhases = slotPhases,
              cgcPtrSlot = ptrSlot,
              cgcBLISBuf = blisArena,
              cgcBLISSlotBytes = blisSlotBytes,
              cgcBLIS = bDisp,
              cgcBLISSIMD = mSimdDisp
            }

-- | Construct a non-cooperative 'CPUGridCtx' for any 'CmdParWorker' (such as
-- 'IO', 'JanusCMCSE', or 'LinuxX86_64CMCSE') using fork-join BLIS dispatch with
-- @max 1 nWorkers@ workers.
mkForkJoinCPUGridCtx ::
  forall m e.
  (CmdParWorker m e) =>
  Int ->
  CPUSIMDDict m e ->
  e (Ptr Word8) ->
  CPUGridCtx m e
mkForkJoinCPUGridCtx nWorkers0 simdDict scratchPtr =
  withJanusType @Word8 @e $
    withJanusType @(Ptr Word8) @e $
      let nW = max 1 nWorkers0
          ptrSlot = fromVoidPtr (toVoidPtr scratchPtr) :: e (Ptr (Ptr Word8))
          (bDisp, mSimdDisp) = case simdDict of
            HasCPUSIMD _ -> (forkJoinBLISDispatch nW, Just (forkJoinBLISDispatchSIMD nW))
            NoCPUSIMD -> (forkJoinBLISDispatch nW, Nothing)
       in CPUGridCtx
            { cgcGlobalTid = 0,
              cgcNumThreads = 1,
              cgcMaxThreads = 1,
              cgcBlockDim = 1,
              cgcCoop = Nothing,
              cgcCoopBuf = scratchPtr,
              cgcCoopSlotStride = 64,
              cgcCoopHalfBytes = 64,
              cgcCoopPhase = Nothing,
              cgcCoopSlotPhases = [],
              cgcPtrSlot = ptrSlot,
              cgcBLISBuf = scratchPtr,
              cgcBLISSlotBytes = 0,
              cgcBLIS = bDisp,
              cgcBLISSIMD = mSimdDisp
            }

-- | Construct a strictly 1-thread serial 'CPUGridCtx' for any 'CmdParWorker'
-- (such as 'IO', 'JanusCMCSE', or 'LinuxX86_64CMCSE') without requiring
-- 'CmdSync', 'CmdSharedMem', or 'CUDAThreadInfo'.
mkSerialCPUGridCtx ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  e (Ptr Word8) ->
  CPUGridCtx m e
mkSerialCPUGridCtx = mkForkJoinCPUGridCtx 1

-- | Reconstruct a 'CPUGridCtx' inside an outlined cooperative grid helper
-- function from its fresh 'CUDAThreadInfo' and passed scratch pointers.
rebuildCPUGridCtx ::
  forall m e.
  (CmdCPUGrid m e) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  e (Ptr Word8) -> -- coopBuf (dedicated helper 2-bank slice)
  e (Ptr Word8) -> -- ptrSlotRaw
  e (Ptr Word8) -> -- blisArena
  m (CPUGridCtx m e)
rebuildCPUGridCtx simdDict gctx coopBuf ptrSlotRaw blisArena =
  withJanusType @Int64 @e $
    withJanusType @Word8 @e $
      withJanusType @(Ptr Word8) @e $ do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
            tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            gdim = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
            gTid = bid * bdim + tid
            nThr = gdim * bdim
            maxT = cgcMaxThreads gctx
            blkD = cgcBlockDim gctx
            slotStride = cgcCoopSlotStride gctx
            blisSlotBytes = cgcBLISSlotBytes gctx
            ptrSlot = fromVoidPtr (toVoidPtr ptrSlotRaw) :: e (Ptr (Ptr Word8))
            (bDisp, mSimdDisp) = case simdDict of
              HasCPUSIMD _ ->
                let dSimd = gridBLISDispatchSIMD maxT gTid nThr ptrSlot blisArena blisSlotBytes
                 in (bdsBase dSimd, Just dSimd)
              NoCPUSIMD ->
                (gridBLISDispatch maxT gTid nThr ptrSlot blisArena blisSlotBytes, Nothing)
        mPhase <- if maxT > 1 then Just <$> newRef (0 :: e Int64) else pure Nothing
        pure
          CPUGridCtx
            { cgcGlobalTid = gTid,
              cgcNumThreads = nThr,
              cgcMaxThreads = maxT,
              cgcBlockDim = blkD,
              cgcCoop = Just CPUGridCoopDict,
              cgcCoopBuf = coopBuf,
              cgcCoopSlotStride = slotStride,
              cgcCoopHalfBytes = max 1 maxT * slotStride,
              cgcCoopPhase = mPhase,
              cgcCoopSlotPhases = [],
              cgcPtrSlot = ptrSlot,
              cgcBLISBuf = blisArena,
              cgcBLISSlotBytes = blisSlotBytes,
              cgcBLIS = bDisp,
              cgcBLISSIMD = mSimdDisp
            }

-- | Derive a strictly 1-thread serial 'CPUGridCtx' for executing a
-- thread-0-only subgraph (such as a small 'NIterate') inside 'gridLeadOnlyNoSync'
-- with zero internal barriers.
serialCPUGridCtx ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CPUGridCtx m e
serialCPUGridCtx simdDict gctx =
  let (bDisp, mSimdDisp) = case simdDict of
        HasCPUSIMD _ -> (forkJoinBLISDispatch 1, Just (forkJoinBLISDispatchSIMD 1))
        NoCPUSIMD -> (forkJoinBLISDispatch 1, Nothing)
   in gctx
        { cgcGlobalTid = 0,
          cgcNumThreads = 1,
          cgcMaxThreads = 1,
          cgcBlockDim = 1,
          cgcCoop = Nothing,
          cgcCoopPhase = Nothing,
          cgcCoopSlotPhases = [],
          cgcBLIS = bDisp,
          cgcBLISSIMD = mSimdDisp
        }

{-# INLINABLE gridSyncIfMulti #-}
gridSyncIfMulti :: (Applicative m) => CPUGridCtx m e -> m ()
gridSyncIfMulti gctx = case cgcCoop gctx of
  Just CPUGridCoopDict | cgcMaxThreads gctx > 1 -> syncGrid
  _ -> pure ()

{-# INLINABLE gridLeadOnlyNoSync #-}
gridLeadOnlyNoSync :: (CmdJanus m e) => CPUGridCtx m e -> m () -> m ()
gridLeadOnlyNoSync gctx act
  | cgcMaxThreads gctx <= 1 = act
  | otherwise = whenM_ (cgcGlobalTid gctx `eq` 0) act

{-# INLINABLE gridLeadOnlySync #-}
gridLeadOnlySync :: (CmdJanus m e) => CPUGridCtx m e -> m () -> m ()
gridLeadOnlySync gctx act = case cgcCoop gctx of
  Just CPUGridCoopDict | cgcMaxThreads gctx > 1 -> whenM_ (cgcGlobalTid gctx `eq` 0) act >> syncGrid
  _ -> act

-- | Canonical contiguous 1D partition across all ULTs in the grid (NO trailing
-- 'syncGrid'). Every pointwise stage of size @N@ uses this exact mapping so
-- same-@N@ producer -> consumer chains require zero intermediate 'syncGrid'.
{-# INLINABLE gridRangeNoSync #-}
gridRangeNoSync ::
  forall m e.
  (CmdJanus m e) =>
  CPUGridCtx m e ->
  e Int64 ->
  e Int64 ->
  (e Int64 -> e Int64 -> m ()) ->
  m ()
gridRangeNoSync gctx lo hi body
  | cgcMaxThreads gctx <= 1 =
      withJanusType @Int64 @e $
        whenM_ (lo `lt` hi) (body lo hi)
  | otherwise =
      withJanusType @Int64 @e $ do
        let gTid = cgcGlobalTid gctx
            nThr = cgcNumThreads gctx
            total = hi - lo
        whenM_ (total `gt` 0) $ do
          let nChunks = ifThenElse (total `lt` nThr) total nThr
          whenM_ (gTid `lt` nChunks) $ do
            let baseSz = total `quotient` nChunks
                remSz = total `remainder` nChunks
                hasExtra = gTid `lt` remSz
                extraBefore = ifThenElse hasExtra gTid remSz
                cLo = lo + gTid * baseSz + extraBefore
                cHi = cLo + baseSz + ifThenElse hasExtra 1 0
            body cLo cHi

-- | Cooperative 2-barrier race-free monoid reduction across all ULTs in the
-- grid. Returns the exact deterministic finalized value in EVERY ULT.
coopGridReduceMonoid ::
  forall a acc m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar acc) =>
  CPUGridCtx m e ->
  DimEnv ->
  MonoidSpec a ->
  m (e acc) -> -- empty
  (e acc -> e acc -> m (e acc)) -> -- combine
  (e acc -> m (e a)) -> -- finalize
  Int -> -- parDim
  (e Int64 -> e Int64 -> m (e acc)) -> -- reduceSlice [lo, hi)
  m (e a)
coopGridReduceMonoid gctx dEnv mon emptyM combineM finalizeM parDim reduceSlice
  | cgcMaxThreads gctx <= 1 || parDim <= 1 =
      reduceSlice 0 (fromIntegral parDim) >>= finalizeM
  | otherwise =
      withJanusType @a @e $
        withJanusType @acc @e $
          withJanusType @Int64 @e $ do
            let gTid = cgcGlobalTid gctx
                nThr = cgcNumThreads gctx
                parE = fromIntegral parDim :: e Int64
                nActive = ifThenElse (parE `lt` nThr) parE nThr
                strideE = fromIntegral (cgcCoopSlotStride gctx) :: e Int64
                halfBankBytes = fromIntegral (cgcCoopHalfBytes gctx) :: e Int64
                !combFn = compileLoweredCombine dEnv mon (const combineM)
            phaseBaseOff <- case cgcCoopPhase gctx of
              Just phRef -> do
                ph <- readRef phRef
                writeRef phRef (1 - ph)
                pure (ifThenElse (ph `eq` 0) 0 halfBankBytes)
              Nothing -> pure 0
            let slotPtrAt idx = fromVoidPtr (toVoidPtr (ptrAdd (cgcCoopBuf gctx) (phaseBaseOff + idx * strideE))) :: e (Ptr acc)
            whenM_ (gTid `lt` nActive) $ do
              let baseSz = parE `quotient` nActive
                  remSz = parE `remainder` nActive
                  hasExtra = gTid `lt` remSz
                  extraBefore = ifThenElse hasExtra gTid remSz
                  cLo = gTid * baseSz + extraBefore
                  cHi = cLo + baseSz + ifThenElse hasExtra 1 0
              locAcc <- reduceSlice cLo cHi
              poke (slotPtrAt gTid) locAcc
            gridSyncIfMulti gctx
            totRef <- emptyM >>= newRef
            rangeM 0 nActive $ \c -> do
              pv <- peek (slotPtrAt c)
              cur <- readRef totRef
              nxt <- combFn cur pv
              writeRef totRef nxt
            finAcc <- readRef totRef
            when (isNothing (cgcCoopPhase gctx)) (gridSyncIfMulti gctx)
            finalizeM finAcc

--------------------------------------------------------------------------------
-- 3. Cooperative Grid Hoisted Reductions (Single & Batched SIMD)
--------------------------------------------------------------------------------

emptyScalarOpG :: (Fractional (e a), ExpOrd e a) => SimdReduceOp -> e a
emptyScalarOpG = \case
  SimdRedAdd -> 0
  SimdRedMax -> negate (1 / 0)
  SimdRedMin -> 1 / 0

combineScalarOpG :: (Num (e a), ExpOrd e a, ExpCond e, JanusTyped e a) => SimdReduceOp -> e a -> e a -> e a
combineScalarOpG = \case
  SimdRedAdd -> (+)
  SimdRedMax -> \x y -> ifThenElse (x `ge` y) x y
  SimdRedMin -> \x y -> ifThenElse (x `le` y) x y

evalHoistedReducesGridCPU ::
  forall m e.
  (CmdParWorker m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe CPUMicroSchedule ->
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesGridCPU simdDict gctx cfg mCpuSched hrs0 env0 =
  let dEnv0 = leDimEnv env0
      layoutCap0 dig = layoutVecCapOf (digestLayoutInfo env0 dig)
      simdOpOf0 :: MonoidSpec t -> Maybe SimdReduceOp
      simdOpOf0 mon = case msFastKind mon of
        MonoidFastAdd -> Just SimdRedAdd
        MonoidFastMax -> Just SimdRedMax
        MonoidFastMin -> Just SimdRedMin
        _ -> Nothing
      isNonSimdHr (HoistedReduce _ mon rSh rVar body _ _) =
        let redDim = sixEvalSize dEnv0 rSh
         in case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, redDim >= 32) of
              (HasCPUSIMD _, True, True) ->
                isNothing (simdOpOf0 mon) || isNothing (analyzeReduceVec dEnv0 layoutCap0 rSh rVar body)
              _ -> True
      canRotateSlots =
        cgcMaxThreads gctx > 1
          && length (cgcCoopSlotPhases gctx) == 4
          && cgcCoopHalfBytes gctx == 4 * max 1 (cgcMaxThreads gctx) * cgcCoopSlotStride gctx
          && length hrs0 > 1
          && all isNonSimdHr hrs0
   in evalHoistedReducesGridCPURot simdDict gctx cfg mCpuSched canRotateSlots 0 hrs0 env0

evalHoistedReducesGridCPURot ::
  forall m e.
  (CmdParWorker m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe CPUMicroSchedule ->
  Bool ->
  Int ->
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesGridCPURot _ _ _ _ _ _ [] env = pure env
evalHoistedReducesGridCPURot simdDict gctx cfg mCpuSched canRotateSlots !rotIdx (HoistedReduce vid0 (redMon0 :: MonoidSpec redA) rSh0 redVar0 (body0 :: RawExpr bodyL redA) preLets0 guards0 : rest0) env =
  let dEnv = leDimEnv env
      slotBankBytes = max 1 (cgcMaxThreads gctx) * cgcCoopSlotStride gctx
      slotGctx !sIdx =
        let s = sIdx `mod` 4
         in gctx
              { cgcCoopBuf =
                  if s == 0
                    then cgcCoopBuf gctx
                    else withJanusType @Word8 @e (ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * s * slotBankBytes))),
                cgcCoopHalfBytes = slotBankBytes,
                cgcCoopPhase = Just (cgcCoopSlotPhases gctx !! s)
              }
      redDim = sixEvalSize dEnv rSh0
      layoutCap dig = layoutVecCapOf (digestLayoutInfo env dig)
      allowSimd = ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE
      simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
      vwFor elemB =
        let hwDef = max 1 (simdBytes `div` elemB)
         in case mCpuSched of
              Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
              _ -> hwDef
      simdOpOf :: MonoidSpec t -> Maybe SimdReduceOp
      simdOpOf mon = case msFastKind mon of
        MonoidFastAdd -> Just SimdRedAdd
        MonoidFastMax -> Just SimdRedMax
        MonoidFastMin -> Just SimdRedMin
        _ -> Nothing
      mHeadSimd :: Maybe (SimdReduceOp, ReduceVecPlan)
      mHeadSimd =
        case (simdDict, allowSimd && redDim >= 32, simdOpOf redMon0) of
          (HasCPUSIMD _, True, Just op0) ->
            fmap (\rvp -> (op0, rvp)) (analyzeReduceVec dEnv layoutCap rSh0 redVar0 body0)
          _ -> Nothing
   in case mHeadSimd of
        Just (op0, rvp0) ->
          let takeBatch :: Int -> IS.IntSet -> [HoistedReduce] -> ([SimdHoistItem redA], [HoistedReduce])
              takeBatch 0 _ rs = ([], rs)
              takeBatch _ _ [] = ([], [])
              takeBatch remK boundVids (hr@(HoistedReduce v1 (m1 :: MonoidSpec a1) sh1 rv1 b1 pl1 gs1) : rs)
                | null gs1,
                  not (hoistedReduceMentionsAnyVar boundVids hr),
                  Just Refl <- eqT @a1 @redA,
                  sixEvalSize dEnv sh1 == redDim,
                  Just op1 <- simdOpOf m1,
                  Just rvp1 <- analyzeReduceVec dEnv layoutCap sh1 rv1 b1,
                  rvpFlat rvp1 == rvpFlat rvp0,
                  rvpInnerDim rvp1 == rvpInnerDim rvp0 =
                    let (more, tailRs) = takeBatch (remK - 1) (IS.insert v1 boundVids) rs
                     in (SimdHoistItem v1 m1 op1 rv1 b1 pl1 : more, tailRs)
                | otherwise = ([], hr : rs)
              (extraItems, restAfter) =
                if null guards0
                  then takeBatch 3 (IS.singleton vid0) rest0
                  else ([], rest0)
              batchItems = SimdHoistItem vid0 redMon0 op0 redVar0 body0 preLets0 : extraItems
              kBatch = length batchItems
              vSimdEmpty :: forall e0 v. (ExpSIMDArith e0 v redA, Fractional (e0 redA)) => SimdReduceOp -> e0 (SIMDVector e0 v redA)
              vSimdEmpty = \case
                SimdRedAdd -> vzero
                SimdRedMax -> vsplat (negate (1 / 0))
                SimdRedMin -> vsplat (1 / 0)
              vSimdCombine :: forall e0 v. (ExpSIMDArith e0 v redA) => SimdReduceOp -> e0 (SIMDVector e0 v redA) -> e0 (SIMDVector e0 v redA) -> e0 (SIMDVector e0 v redA)
              vSimdCombine = \case
                SimdRedAdd -> vadd
                SimdRedMax -> vmax
                SimdRedMin -> vmin
              vSimdReduce :: forall e0 v. (ExpSIMDReduce e0 v redA) => SimdReduceOp -> e0 (SIMDVector e0 v redA) -> e0 redA
              vSimdReduce = \case
                SimdRedAdd -> vreduceAdd
                SimdRedMax -> vreduceMax
                SimdRedMin -> vreduceMin
              mkRedCB :: LowerEnv m e -> Int -> VecCallbacks m e
              mkRedCB wEnv rv =
                VecCallbacks
                  { vcEvalScalar = \bOrd ex -> evalExprE (wEnv {leIxVars = IM.insert rv bOrd (leIxVars wEnv)}) ex,
                    vcEvalIx = \bOrd ix -> evalIxE (wEnv {leIxVars = IM.insert rv bOrd (leIxVars wEnv)}) ix,
                    vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
                    vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
                    vcLookupOutPtr = \d -> lookupDigestPtr d wEnv,
                    vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnv d) ord,
                    vcAligned16 = const False
                  }
              runSimdBatch ::
                forall v.
                ( CmdParSIMDWorker m e,
                  SIMDShape v redA,
                  KnownNat v,
                  ExpOrd e redA,
                  Fractional (e redA),
                  Floating (e (SIMDVector e v redA)),
                  JanusTyped e (SIMDVector e v redA),
                  ExpSIMDVec e v redA,
                  ExpSIMDMask e v redA,
                  ExpSIMDCmp e v redA,
                  ExpSIMDArith e v redA,
                  ExpSIMDFloat e v redA,
                  ExpSIMDReduce e v redA,
                  CmdSIMDMem m e v redA
                ) =>
                Proxy v ->
                [(SimdHoistItem redA, LowerEnv m e)] ->
                m [e redA]
              runSimdBatch pV batchWithEnvs =
                let vInt = fromIntegral (natVal pV) :: Int
                    vE0 = fromIntegral vInt :: e Int64
                    parDim = if rvpFlat rvp0 then redDim else rvpOuterDim rvp0
                    reduceBatchSlice :: e Int64 -> e Int64 -> m [e redA]
                    reduceBatchSlice lo hi =
                      withJanusType @redA @e $
                        withJanusType @Int64 @e $
                          if rvpFlat rvp0
                            then case batchWithEnvs of
                              [(SimdHoistItem _ _ op rv body _, wEnv)] -> do
                                let redCB = mkRedCB wEnv rv
                                    emptyV = vSimdEmpty @e @v op
                                    len = hi - lo
                                    nVec = len `quotient` vE0
                                    nVec4 = nVec `quotient` 4
                                    v4End = nVec4 * 4
                                    vecEnd = lo + nVec * vE0
                                a0 <- newRef emptyV
                                a1 <- newRef emptyV
                                a2 <- newRef emptyV
                                a3 <- newRef emptyV
                                rangeHintM (LoopHint (Just 2) True 1) 0 nVec4 $ \q -> do
                                  let base = lo + q * 4 * vE0
                                  v0 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv redCB base body
                                  v1 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv redCB (base + vE0) body
                                  v2 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv redCB (base + 2 * vE0) body
                                  v3 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv redCB (base + 3 * vE0) body
                                  readRef a0 >>= \c -> writeRef a0 (vSimdCombine op c v0)
                                  readRef a1 >>= \c -> writeRef a1 (vSimdCombine op c v1)
                                  readRef a2 >>= \c -> writeRef a2 (vSimdCombine op c v2)
                                  readRef a3 >>= \c -> writeRef a3 (vSimdCombine op c v3)
                                c0 <- readRef a0
                                c1 <- readRef a1
                                c2 <- readRef a2
                                c3 <- readRef a3
                                combRef <- newRef (vSimdCombine op (vSimdCombine op c0 c1) (vSimdCombine op c2 c3))
                                rangeM v4End nVec $ \q -> do
                                  vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv redCB (lo + q * vE0) body
                                  readRef combRef >>= \c -> writeRef combRef (vSimdCombine op c vq)
                                vFin <- readRef combRef
                                sAccRef <- newRef (vSimdReduce op vFin)
                                rangeM vecEnd hi $ \k -> do
                                  val <- evalExprE (wEnv {leIxVars = IM.insert rv k (leIxVars wEnv)}) body
                                  cur <- readRef sAccRef
                                  writeRef sAccRef (combineScalarOpG op cur val)
                                sFin <- readRef sAccRef
                                pure [sFin]
                              _ -> do
                                let len = hi - lo
                                    nVec = len `quotient` vE0
                                    vecEnd = lo + nVec * vE0
                                vRefs <- mapM (\(SimdHoistItem _ _ op _ _ _, _) -> newRef (vSimdEmpty @e @v op)) batchWithEnvs
                                let itemPairs = zip batchWithEnvs vRefs
                                rangeHintM (LoopHint (if kBatch == 2 then Just 2 else Nothing) True 1) 0 nVec $ \q -> do
                                  let base = lo + q * vE0
                                  forM_ itemPairs $ \((SimdHoistItem _ _ op rv body _, wEnv), ref) -> do
                                    vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True rv (mkRedCB wEnv rv) base body
                                    cur <- readRef ref
                                    writeRef ref (vSimdCombine op cur vq)
                                sRefs <- mapM (\((SimdHoistItem _ _ op _ _ _, _), ref) -> readRef ref >>= \vF -> newRef (vSimdReduce op vF)) itemPairs
                                let tailPairs = zip batchWithEnvs sRefs
                                rangeM vecEnd hi $ \k ->
                                  forM_ tailPairs $ \((SimdHoistItem _ _ op rv body _, wEnv), sRef) -> do
                                    val <- evalExprE (wEnv {leIxVars = IM.insert rv k (leIxVars wEnv)}) body
                                    cur <- readRef sRef
                                    writeRef sRef (combineScalarOpG op cur val)
                                mapM readRef sRefs
                            else do
                              let innerN = rvpInnerDim rvp0
                                  nVecRow = innerN `div` vInt
                                  vecEndRow = nVecRow * vInt
                                  innerNE = fromIntegral innerN :: e Int64
                              vRefs <- mapM (\(SimdHoistItem _ _ op _ _ _, _) -> newRef (vSimdEmpty @e @v op)) batchWithEnvs
                              sRefs <- mapM (\(SimdHoistItem _ _ op _ _ _, _) -> newRef (emptyScalarOpG @e op)) batchWithEnvs
                              let vPairs = zip batchWithEnvs vRefs
                                  sPairs = zip batchWithEnvs sRefs
                              rangeM lo hi $ \row -> do
                                let rowBase = row * innerNE
                                rangeHintM (LoopHint (if kBatch <= 2 then Just 2 else Nothing) True 1) 0 (fromIntegral nVecRow) $ \q -> do
                                  let base = rowBase + q * vE0
                                  forM_ vPairs $ \((SimdHoistItem _ _ op rv body _, wEnv), ref) -> do
                                    vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True False rv (mkRedCB wEnv rv) base body
                                    cur <- readRef ref
                                    writeRef ref (vSimdCombine op cur vq)
                                when (vecEndRow < innerN) $
                                  rangeM (fromIntegral vecEndRow) innerNE $ \c -> do
                                    let k = rowBase + c
                                    forM_ sPairs $ \((SimdHoistItem _ _ op rv body _, wEnv), sRef) -> do
                                      val <- evalExprE (wEnv {leIxVars = IM.insert rv k (leIxVars wEnv)}) body
                                      cur <- readRef sRef
                                      writeRef sRef (combineScalarOpG op cur val)
                              mapM
                                ( \(SimdHoistItem _ _ op _ _ _, (vRef, sRef)) -> do
                                    vFin <- readRef vRef
                                    sFin <- readRef sRef
                                    pure (combineScalarOpG op (vSimdReduce op vFin) sFin)
                                )
                                (zip batchItems (zip vRefs sRefs))
                 in if cgcMaxThreads gctx > 1 && redDim >= 1024 && parDim >= 2 && ccUseParallel cfg && fmap cmsParallelAxes mCpuSched /= Just []
                      then withJanusType @redA @e $
                        withJanusType @Int64 @e $ do
                          let gTid = cgcGlobalTid gctx
                              nThr = cgcNumThreads gctx
                              parE = fromIntegral parDim :: e Int64
                              nActive = ifThenElse (parE `lt` nThr) parE nThr
                              strideE = fromIntegral (cgcCoopSlotStride gctx) :: e Int64
                              bankBytes = fromIntegral (cgcMaxThreads gctx * cgcCoopSlotStride gctx) :: e Int64
                              halfBankBytes = fromIntegral (cgcCoopHalfBytes gctx) :: e Int64
                          phaseBaseOff <- case cgcCoopPhase gctx of
                            Just phRef -> do
                              ph <- readRef phRef
                              writeRef phRef (1 - ph)
                              pure (ifThenElse (ph `eq` 0) 0 halfBankBytes)
                            Nothing -> pure 0
                          let slotPtrAt bi idx =
                                fromVoidPtr (toVoidPtr (ptrAdd (cgcCoopBuf gctx) (phaseBaseOff + fromIntegral bi * bankBytes + idx * strideE))) :: e (Ptr redA)
                          whenM_ (gTid `lt` nActive) $ do
                            let baseSz = parE `quotient` nActive
                                remSz = parE `remainder` nActive
                                hasExtra = gTid `lt` remSz
                                extraBefore = ifThenElse hasExtra gTid remSz
                                cLo = gTid * baseSz + extraBefore
                                cHi = cLo + baseSz + ifThenElse hasExtra 1 0
                            vals <- reduceBatchSlice cLo cHi
                            forM_ (zip [0 :: Int ..] vals) $ \(bi, s) ->
                              poke (slotPtrAt bi gTid) s
                          gridSyncIfMulti gctx
                          resVals <-
                            forM (zip [0 :: Int ..] batchItems) $ \(bi, SimdHoistItem _ _ op _ _ _) -> do
                              totRef <- newRef (emptyScalarOpG @e op)
                              rangeM 0 nActive $ \c -> do
                                v <- peek (slotPtrAt bi c)
                                cur <- readRef totRef
                                writeRef totRef (combineScalarOpG op cur v)
                              readRef totRef
                          when (isNothing (cgcCoopPhase gctx)) (gridSyncIfMulti gctx)
                          pure resVals
                      else reduceBatchSlice 0 (fromIntegral parDim)
              dispatchSimd :: [(SimdHoistItem redA, LowerEnv m e)] -> m [e redA]
              dispatchSimd batchWithEnvs =
                case (simdDict, eqT @redA @Float, eqT @redA @Double) of
                  (HasCPUSIMD _, Just Refl, _) ->
                    let vw = vwFor 4
                        lim = rvpInnerDim rvp0
                     in if vw >= 16 && lim >= 16
                          then runSimdBatch (Proxy @16) batchWithEnvs
                          else if vw >= 8 && lim >= 8 then runSimdBatch (Proxy @8) batchWithEnvs else runSimdBatch (Proxy @4) batchWithEnvs
                  (HasCPUSIMD _, _, Just Refl) ->
                    let vw = vwFor 8
                        lim = rvpInnerDim rvp0
                     in if vw >= 8 && lim >= 8
                          then runSimdBatch (Proxy @8) batchWithEnvs
                          else if vw >= 4 && lim >= 4 then runSimdBatch (Proxy @4) batchWithEnvs else runSimdBatch (Proxy @2) batchWithEnvs
                  _ ->
                    mapM
                      ( \(it, itEnv) -> case it of
                          SimdHoistItem _ mon _ rv (b :: RawExpr bL redA) _ ->
                            unsafeBinderAtId @IxR @VoidS rv $ \b0 ->
                              evalExprE itEnv (mkReduce mon rSh0 (unsafeCoerceBinderScope @_ @_ @_ @VoidS @bL b0) b)
                      )
                      batchWithEnvs
           in withJanusType @redA @e $ do
                -- Evaluate each batched reduction's preLets in its own isolated
                -- environment so distinct Foil ELet scopes with matching local
                -- binder IDs never clobber one another!
                batchWithEnvs <-
                  mapM
                    (\it@(SimdHoistItem _ _ _ _ _ preLets) -> (\eIt -> (it, eIt)) <$> evalHoistedLetsCPU preLets env)
                    batchItems
                let envHead = case batchWithEnvs of
                      ((_, e0) : _) -> e0
                      [] -> env
                finVals <-
                  if null guards0
                    then dispatchSimd batchWithEnvs
                    else do
                      cond <- evalHoistedGuardsCPU guards0 envHead
                      resRef <- evalMonoidEmptyValE dEnv redMon0 >>= newRef
                      whenM_ cond $ do
                        vs <- dispatchSimd batchWithEnvs
                        case vs of
                          (v0 : _) -> writeRef resRef v0
                          [] -> pure ()
                      vOut <- readRef resRef
                      pure [vOut]
                envBound <-
                  foldM
                    ( \eAcc (SimdHoistItem vid _ _ _ _ _, fv) -> do
                        vBound <- letM fv
                        pure (eAcc {leScalarVars = IM.insert vid (SomeExp vBound) (leScalarVars eAcc)})
                    )
                    env
                    (zip batchItems finVals)
                evalHoistedReducesGridCPURot simdDict gctx cfg mCpuSched canRotateSlots rotIdx restAfter envBound
        Nothing -> withJanusType @redA @e $ do
          envLoc <- evalHoistedLetsCPU preLets0 env
          let gctxUse = if canRotateSlots then slotGctx rotIdx else gctx
              evalOneRed =
                if cgcMaxThreads gctx > 1 && redDim >= 1024 && ccUseParallel cfg
                  then case lowerMonoidSpec redMon0 of
                    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
                      withJanusType @acc @e $ do
                        let !fBody = compileExpr1 envLoc redVar0 body0
                            !combFn = compileLoweredCombine dEnv redMon0 combineM
                        coopGridReduceMonoid gctxUse dEnv redMon0 (emptyM dEnv) (combineM dEnv) (finalizeM dEnv) redDim $ \lo hi -> do
                          accRef <- emptyM dEnv >>= newRef
                          rangeHintM (LoopHint (Just 4) True 1) lo hi $ \i -> do
                            val <- fBody i
                            cur <- readRef accRef
                            inj <- injectM dEnv val
                            nxt <- combFn cur inj
                            writeRef accRef nxt
                          readRef accRef
                  else unsafeBinderAtId @IxR @VoidS redVar0 $ \b0 ->
                    evalExprE envLoc (mkReduce redMon0 rSh0 (unsafeCoerceBinderScope @_ @_ @_ @VoidS @bodyL b0) body0)
          finVal <-
            if null guards0
              then evalOneRed
              else do
                cond <- evalHoistedGuardsCPU guards0 envLoc
                resRef <- evalMonoidEmptyValE dEnv redMon0 >>= newRef
                whenM_ cond (evalOneRed >>= writeRef resRef)
                readRef resRef
          vBound <- letM finVal
          let rotNext = if canRotateSlots && redDim >= 1024 then rotIdx + 1 else rotIdx
          evalHoistedReducesGridCPURot simdDict gctx cfg mCpuSched canRotateSlots rotNext rest0 (env {leScalarVars = IM.insert vid0 (SomeExp vBound) (leScalarVars env)})

--------------------------------------------------------------------------------
-- 4. Cooperative Grid TensorST Execution (Lazy Per-MTab STSyncState)
--------------------------------------------------------------------------------

evalSTContractUpdateGridCPU ::
  forall n sr a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
evalSTContractUpdateGridCPU simdDict gctx cfg pSR mode sA sB sC tri env =
  case ( eqT @sr @StandardSR,
         isJust (eqT @a @Float)
           || isJust (eqT @a @Double)
           || isJust (eqT @a @(Complex Float))
           || isJust (eqT @a @(Complex Double))
       ) of
    (Just Refl, True) ->
      withJanusType @a @e $
        withJanusType @Int64 @e $ do
          rOffA <- evalExprE env (smsRowOff sA)
          cOffA <- evalExprE env (smsColOff sA)
          ldA <- evalExprE env (smsRowStride sA)
          kE <- evalExprE env (smsCols sA)
          rOffB <- evalExprE env (smsRowOff sB)
          cOffB <- evalExprE env (smsColOff sB)
          ldB <- evalExprE env (smsRowStride sB)
          rOffC <- evalExprE env (smsRowOff sC)
          cOffC <- evalExprE env (smsColOff sC)
          mE <- evalExprE env (smsRows sC)
          nE <- evalExprE env (smsCols sC)
          ldC <- evalExprE env (smsRowStride sC)
          let aPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sA))) (rOffA * ldA + cOffA)
              bPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sB))) (rOffB * ldB + cOffB)
              cPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sC))) (rOffC * ldC + cOffC)
              toTrans = \case
                STOpNoTrans -> NoTrans
                STOpTrans -> Trans
                STOpConjTrans -> ConjTrans
              tA = toTrans (smsOp sA)
              tB = toTrans (smsOp sB)
              wbMode = case mode of
                STAssign -> WBStore
                STAddAssign -> WBAccumAdd
                STSubAssign -> WBAccumSub
              usePar = ccUseParallel cfg && cgcMaxThreads gctx > 1
              nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
              elemScalarBytes =
                if isJust (eqT @a @Float) || isJust (eqT @a @(Complex Float)) then 4 else 8
              vwHint = max 4 (cpuSimdBytes (ccHardwareProfile cfg) `div` elemScalarBytes)
              allowSimd = ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE
              isReal = isJust (eqT @a @Float) || isJust (eqT @a @Double)
              isSelfSyrk =
                smsTabId sA == smsTabId sB
                  && rawExprDigest (smsRowOff sA) == rawExprDigest (smsRowOff sB)
                  && rawExprDigest (smsColOff sA) == rawExprDigest (smsColOff sB)
                  && ( (tA == NoTrans && (tB == ConjTrans || (isReal && tB == Trans)))
                         || ((tA == ConjTrans || (isReal && tA == Trans)) && tB == NoTrans)
                     )
              evalStaticInt :: RawExpr n Int64 -> Maybe Int
              evalStaticInt = \case
                ELit _ v -> Just (fromIntegral v)
                EShapeSize _ s -> Just (sixEvalSize (leDimEnv env) s)
                EAnnotate _ _ inner -> evalStaticInt inner
                EBinOp _ BAdd x y -> (+) <$> evalStaticInt x <*> evalStaticInt y
                EBinOp _ BSub x y -> (-) <$> evalStaticInt x <*> evalStaticInt y
                EBinOp _ BMul x y -> (*) <$> evalStaticInt x <*> evalStaticInt y
                EBinOp _ BQuot x y -> do
                  xv <- evalStaticInt x
                  yv <- evalStaticInt y
                  if yv /= 0 then Just (xv `quot` yv) else Nothing
                _ -> Nothing
              mtab2DBounds tid strideE =
                case IM.lookup (nameId tid) (leSTMTabs env) of
                  Just (SomeMTabPtr (SIxProd sRow sCol) _) ->
                    let rDim = sixEvalSize (leDimEnv env) sRow
                        cDim = sixEvalSize (leDimEnv env) sCol
                     in if evalStaticInt strideE == Just cDim
                          then Just (rDim, cDim)
                          else Nothing
                  _ -> Nothing
              mCBounds = mtab2DBounds (smsTabId sC) (smsRowStride sC)
              mABounds = mtab2DBounds (smsTabId sA) (smsRowStride sA)
              maxM = maybe (fst <$> mCBounds) Just (evalStaticInt (smsRows sC))
              maxN = maybe (snd <$> mCBounds) Just (evalStaticInt (smsCols sC))
              maxK =
                maybe
                  ((\(r, c) -> case smsOp sA of STOpNoTrans -> c; _ -> r) <$> mABounds)
                  Just
                  (evalStaticInt (smsCols sA))
              readS op ptr ld r c = do
                let idx = case op of STOpNoTrans -> r * ld + c; _ -> c * ld + r
                v <- peekElemOff ptr idx
                pure $ case op of STOpConjTrans -> scalarConjE (Proxy @a) v; _ -> v
              runGemm bounds mm nn kk pA sldA pB sldB pC sldC =
                case (simdDict, cgcBLISSIMD gctx) of
                  (HasCPUSIMD _, Just dispSimd) | allowSimd ->
                    blisGemmUpdateSIMDWithBoundsDispatch dispSimd bounds usePar nCores vwHint tA tB wbMode mm nn kk pA sldA pB sldB pC sldC
                  _ ->
                    bdLeadOnlyNoSync (cgcBLIS gctx) (blisGemmUpdateGeneric tA tB wbMode mm nn kk pA sldA pB sldB pC sldC)
              parThresh = ccParallelThreshold cfg
              workThresh = max 2048 (parThresh * 4)
              matVecShouldPar =
                usePar
                  && maybe True (>= parThresh) maxM
                  || (usePar && maybe True (>= workThresh) ((*) <$> maxM <*> maxK))
              aliasSelfTri = smsTabId sA == smsTabId sC || smsTabId sB == smsTabId sC
          case tri of
            STTriNone
              | maxN == Just 1 ->
                  let runMatVecRange iLo iHi =
                        rangeM iLo iHi $ \i -> do
                          accRef <- newRef (semiringZero pSR (Proxy @a))
                          rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                            va <- readS (smsOp sA) aPtr ldA i k
                            vb <- readS (smsOp sB) bPtr ldB k 0
                            cur <- readRef accRef
                            writeRef accRef (semiringFMA pSR cur va vb)
                          res <- readRef accRef
                          let cIdx = i * ldC
                          case mode of
                            STAssign -> pokeElemOff cPtr res cIdx
                            STAddAssign -> peekElemOff cPtr cIdx >>= \old -> pokeElemOff cPtr (semiringAdd pSR old res) cIdx
                            STSubAssign -> peekElemOff cPtr cIdx >>= \old -> pokeElemOff cPtr (scalarSubE old res) cIdx
                   in whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $
                        if matVecShouldPar
                          then gridRangeNoSync gctx 0 mE runMatVecRange
                          else gridLeadOnlyNoSync gctx (runMatVecRange 0 mE)
              | otherwise ->
                  runGemm (maxM, maxN, maxK) mE nE kE aPtr ldA bPtr ldB cPtr ldC
            _
              | isSelfSyrk ->
                  let uplo = case tri of STTriLower -> LowerTri; _ -> UpperTri
                   in case (simdDict, cgcBLISSIMD gctx) of
                        (HasCPUSIMD _, Just dispSimd) | allowSimd ->
                          blisSyrkUpdateSIMDWithBoundsDispatch dispSimd (maxM, maxK) usePar nCores vwHint uplo tA wbMode mE kE aPtr ldA cPtr ldC
                        _ ->
                          bdLeadOnlyNoSync (cgcBLIS gctx) (blisSyrkUpdateGeneric uplo tA wbMode mE kE aPtr ldA cPtr ldC)
              | otherwise -> do
                  let nb = solvePhase3LinalgBlockSize (HWProfileCPU (ccHardwareProfile cfg)) 0 (sizeOf (undefined :: a))
                      nbE = fromIntegral nb :: e Int64
                      nBlks = (mE + nbE - 1) `quotient` nbE
                      minI x y = ifThenElse (x `lt` y) x y
                      aRowPtr r = case tA of NoTrans -> ptrIndex aPtr (r * ldA); _ -> ptrIndex aPtr r
                      bColPtr c = case tB of NoTrans -> ptrIndex bPtr c; _ -> ptrIndex bPtr (c * ldB)
                      subBounds = (Just (maybe nb (min nb) maxM), maxN, maxK)
                  rangeM 0 nBlks $ \bi -> do
                    let i0 = bi * nbE
                        curI = minI nbE (mE - i0)
                        curJDiag = minI curI (nE - i0)
                    whenM_ (curJDiag `gt` 0) $
                      bdLeadOnlyNoSync (cgcBLIS gctx) $
                        rangeM 0 curI $ \di -> do
                          let ii = i0 + di
                              (djLo, djHi) = case tri of
                                STTriLower -> (0, minI (di + 1) curJDiag)
                                STTriUpper -> (minI di curJDiag, curJDiag)
                          rangeM djLo djHi $ \dj -> do
                            let jj = i0 + dj
                            accRef <- newRef (semiringZero pSR (Proxy @a))
                            rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                              va <- readS (smsOp sA) aPtr ldA ii k
                              vb <- readS (smsOp sB) bPtr ldB k jj
                              cur <- readRef accRef
                              writeRef accRef (semiringFMA pSR cur va vb)
                            res <- readRef accRef
                            let cIdx = ii * ldC + jj
                            case mode of
                              STAssign -> pokeElemOff cPtr res cIdx
                              STAddAssign -> peekElemOff cPtr cIdx >>= \old -> pokeElemOff cPtr (semiringAdd pSR old res) cIdx
                              STSubAssign -> peekElemOff cPtr cIdx >>= \old -> pokeElemOff cPtr (scalarSubE old res) cIdx
                    when aliasSelfTri (gridSyncIfMulti gctx)
                    case tri of
                      STTriLower ->
                        whenM_ (i0 `gt` 0) $
                          runGemm subBounds curI (minI i0 nE) kE (aRowPtr i0) ldA bPtr ldB (ptrIndex cPtr (i0 * ldC)) ldC
                      STTriUpper -> do
                        let j0 = i0 + curI
                            remN = nE - j0
                        whenM_ (remN `gt` 0) $
                          runGemm subBounds curI remN kE (aRowPtr i0) ldA (bColPtr j0) ldB (ptrIndex cPtr (i0 * ldC + j0)) ldC
                    when aliasSelfTri (gridSyncIfMulti gctx)
    _ -> bdLeadOnlyNoSync (cgcBLIS gctx) (evalSTContractUpdateGeneric pSR mode sA sB sC tri env)

coopGridSTReduce ::
  forall n l i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUGridCtx m e ->
  CompileConfig ->
  MonoidSpec a ->
  SIx i ->
  NameBinder IxR n l ->
  RawExpr l a ->
  Name RefR n ->
  LowerEnv m e ->
  m Bool
coopGridSTReduce gctx cfg mon sh v bodyE rid curEnv =
  let dEnv = leDimEnv curEnv
      nInt = sixEvalSize dEnv sh
      bodyWork = estExprWork dEnv bodyE
      useCoop = cgcMaxThreads gctx > 1 && cpuShouldParFor cfg nInt bodyWork
      vId = binderId v
      ridId = nameId rid
   in if not useCoop
        then evalSTReduceSerial mon sh vId bodyE ridId curEnv >> pure False
        else case lowerMonoidSpec mon of
          LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
            withJanusType @a @e $
              withJanusType @acc @e $ do
                let !fBody = compileExpr1 curEnv vId bodyE
                    !combFn = compileLoweredCombine dEnv mon combineM
                finVal <- coopGridReduceMonoid gctx dEnv mon (emptyM dEnv) (combineM dEnv) (finalizeM dEnv) nInt $ \lo hi -> do
                  accRef <- emptyM dEnv >>= newRef
                  rangeHintM (LoopHint (Just 4) True 1) lo hi $ \i -> do
                    val <- fBody i
                    cur <- readRef accRef
                    inj <- injectM dEnv val
                    nxt <- combFn cur inj
                    writeRef accRef nxt
                  readRef accRef
                writeSTRefVal curEnv ridId finVal
                pure True

evalSTStmtsGridCPU ::
  forall n m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  STSyncState ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  m (LowerEnv m e, Int, STSyncState)
evalSTStmtsGridCPU simdDict gctx cfg syncSt extraBuf extraOff env inits stms = do
  (env', off', syncSt', _) <- evalSTStmtsGridCPUWithPlan emptySTMTabPlan simdDict gctx cfg syncSt extraBuf extraOff env inits IS.empty stms
  pure (env', off', syncSt')

evalSTStmtsGridCPUWithPlan ::
  forall n m e.
  (CmdParWorker m e) =>
  STMTabPlan ->
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  STSyncState ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  IS.IntSet ->
  [STStmt n] ->
  m (LowerEnv m e, Int, STSyncState, IS.IntSet)
evalSTStmtsGridCPUWithPlan _ _ _ _ syncSt _ extraOff env _ aliased [] = pure (env, extraOff, syncSt, aliased)
evalSTStmtsGridCPUWithPlan stPlan simdDict gctx cfg syncSt extraBuf extraOff env inits aliased stms@(s : rest) =
  let !_ = assertValidSTStmts "evalSTStmtsGridCPUWithPlan" stms
      (serialRun, restAfterSerial) = spanCoalesceableSerialST stms
   in if not (null serialRun)
        then do
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
              rMap = stLocMapFromSet STLocThread0 rSet
              wMap = stLocMapFromSet STLocThread0 wSet
          when (stHasHazardLoc syncSt rMap wMap) (gridSyncIfMulti gctx)
          gridLeadOnlyNoSync gctx $ do
            _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf extraOff env inits serialRun
            pure ()
          evalSTStmtsGridCPUWithPlan stPlan simdDict gctx cfg (stSyncAfterLoc syncSt rMap wMap) extraBuf extraOff env inits aliased restAfterSerial
        else do
          (env1, off1, syncSt1, aliased1) <- evalOne s
          evalSTStmtsGridCPUWithPlan stPlan simdDict gctx cfg syncSt1 extraBuf off1 env1 inits aliased1 rest
  where
    syncIfHazardLoc :: STSyncState -> IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> m STSyncState
    syncIfHazardLoc st rMap wMap
      | stHasHazardLoc st rMap wMap = gridSyncIfMulti gctx >> pure stSyncEmpty
      | otherwise = pure st

    runCoopNewMTabInitBody ::
      forall j b.
      (TensorScalar b) =>
      Bool ->
      LowerEnv m e ->
      Int ->
      Int ->
      RawNode n j b ->
      e (Ptr b) ->
      m ()
    runCoopNewMTabInitBody parInit curEnv tid n initNode dstPtr =
      withJanusType @b @e $ do
        let !initElem = case IM.lookup tid inits of
              Just (SomeSTInit _ lv (initExpr :: RawExpr sl c) _) ->
                case eqT @b @c of
                  Just Refl -> compileExpr1 curEnv (nameId lv) initExpr
                  Nothing ->
                    let !pSrc = lookupNodePtr initNode curEnv
                        !mLay = nodeLayoutInfo curEnv initNode
                     in case mLay of
                          Nothing -> peekElemOff pSrc
                          Just lay -> readPtrWithLayout (Just lay) pSrc
              Nothing ->
                case constFillOfNode initNode of
                  Just cVal ->
                    let !litV = evalLitE @e cVal
                     in \_ -> pure litV
                  Nothing ->
                    let !pSrc = lookupNodePtr initNode curEnv
                        !mLay = nodeLayoutInfo curEnv initNode
                     in case mLay of
                          Nothing -> peekElemOff pSrc
                          Just lay -> readPtrWithLayout (Just lay) pSrc
        if parInit
          then gridRangeNoSync gctx 0 (fromIntegral n) $ \lo hi ->
            rangeHintM (LoopHint (Just 4) True 1) lo hi $ \i ->
              initElem i >>= \v -> pokeElemOff dstPtr v i
          else gridLeadOnlyNoSync gctx $
            rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral n) $ \i ->
              initElem i >>= \v -> pokeElemOff dstPtr v i

    compileCoopLoop ::
      forall r m0.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      [STStmt m0] ->
      Maybe (r -> m (), STSyncState)
    compileCoopLoop curSt _ [] = Just (\_ -> pure (), curSt)
    compileCoopLoop curSt dynIx (st : more) = do
      (!act1, st1) <- compileCoopOne curSt dynIx st
      (!actRest, stFin) <- compileCoopLoop st1 dynIx more
      Just (\r -> act1 r >> actRest r, stFin)

    compileCoopOne ::
      forall r m0.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      STStmt m0 ->
      Maybe (r -> m (), STSyncState)
    compileCoopOne curSt dynIx = \case
      STParFor sh pv parBody -> do
        let !nInt = sixEvalSize (leDimEnv env) sh
            !nE = fromIntegral nInt :: e Int64
            !pvId = binderId pv
            !parHere = cpuShouldParFor cfg nInt (estSTStmtsWork (leDimEnv env) parBody)
            !(rMap, wMap) =
              if parHere
                then stParForAccessLocs inits nInt pvId parBody
                else
                  let (rS, wS) = stmtsReadWriteMTabs inits parBody
                   in (stLocMapFromSet STLocThread0 rS, stLocMapFromSet STLocThread0 wS)
            !preSync = when (stHasHazardLoc curSt rMap wMap) (gridSyncIfMulti gctx)
            !nextSt = stSyncAfterLoc curSt rMap wMap
            !dynIx' = IM.insert pvId sfSnd (IM.map (. sfFst) dynIx)
            !parHooks =
              if parHere
                then defaultSerialSTHooks {sthAtomicAddMTab = atomicAddScalarElemE}
                else defaultSerialSTHooks
        !fPar <- compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) (sthAtomicAddMTab parHooks) env dynIx' IM.empty parBody
        Just
          ( \r -> do
              preSync
              if parHere
                then gridRangeNoSync gctx 0 nE $ \lo hi ->
                  rangeHintM (LoopHint Nothing True 1) lo hi $ \i ->
                    fPar (StrictFrame r i)
                else gridLeadOnlyNoSync gctx $
                  rangeHintM (LoopHint Nothing True 1) 0 nE $ \i ->
                    fPar (StrictFrame r i),
            nextSt
          )
      STWriteRef _ (EReduce {}) -> Nothing
      STWriteRef rid (valE :: RawExpr m0 b) ->
        withJanusType @b @e $
          case IM.lookup (nameId rid) (leSTRefs env) of
            Just (SomeRef (ref :: Ref m e c)) ->
              case eqT @b @c of
                Just Refl ->
                  let !fVal = runCE (compileExprGo env dynIx IM.empty valE)
                      !rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs valE)
                      !preSync = when (stHasHazardLoc curSt rMap IM.empty) (gridSyncIfMulti gctx)
                      !nextSt = stDowngradeSlices (stSyncAfterLoc curSt rMap IM.empty)
                   in Just (\r -> preSync >> (fVal r >>= writeRef ref), nextSt)
                Nothing -> error "compileCoopOne(CPUGrid): STRef type mismatch"
            Nothing -> error ("compileCoopOne(CPUGrid): unbound STRef " <> show rid)
      STFor sh fv fBody -> do
        let !nInt = sixEvalSize (leDimEnv env) sh
            !n = fromIntegral nInt :: e Int64
            !dynIx' = IM.insert (binderId fv) sfSnd (IM.map (. sfFst) dynIx)
        if nInt <= 0
          then Just (\_ -> pure (), curSt)
          else do
            let !hoistSync = stForPreSyncNeeded STSyncCPU (leDimEnv env) inits curSt fBody
                !st0 = if hoistSync then stSyncEmpty else stDowngradeSlices curSt
                fixLoop stIn = do
                  (actB, stOut0) <- compileCoopLoop stIn dynIx' fBody
                  let stOut = stDowngradeSlices stOut0
                      nxt = stSyncJoin stIn stOut
                  if nxt == stIn
                    then Just (actB, stOut)
                    else fixLoop nxt
            (!actBody, exitSt) <- fixLoop st0
            Just (\r -> when hoistSync (gridSyncIfMulti gctx) >> rangeM 0 n (\i -> actBody (StrictFrame r i)), exitSt)
      STWhen cond wBody -> do
        let !fCond = runCE (compileExprGo env dynIx IM.empty cond)
            !cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
            !preSync = when (stHasHazardLoc curSt cR IM.empty) (gridSyncIfMulti gctx)
            !stAfterC = stSyncAfterLoc curSt cR IM.empty
        (!actBody, stBody) <- compileCoopLoop stAfterC dynIx wBody
        Just (\r -> preSync >> (fCond r >>= \c -> whenM_ c (actBody r)), stDowngradeSlices (stSyncJoin stAfterC stBody))
      _ -> Nothing

    evalOne :: STStmt n -> m (LowerEnv m e, Int, STSyncState, IS.IntSet)
    evalOne = \case
      STNewRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          r <- newRef (scalarZeroE (Proxy @b))
          let env' = env {leSTRefs = IM.insert (nameId rid) (SomeRef r) (leSTRefs env)}
          didSync <- coopGridSTReduce gctx cfg mon sh v bodyE rid env'
          let stOut = if didSync then stSyncEmpty else stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty)
          pure (env', extraOff, stOut, aliased)
      STNewRef rid (initE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs initE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          v <- evalExprE env initE
          r <- newRef v
          pure (env {leSTRefs = IM.insert (nameId rid) (SomeRef r) (leSTRefs env)}, extraOff, stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty), aliased)
      STWriteRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) -> do
        let rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
        st1 <- syncIfHazardLoc syncSt rMap IM.empty
        didSync <- coopGridSTReduce gctx cfg mon sh v bodyE rid env
        let stOut = if didSync then stSyncEmpty else stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty)
        pure (env, extraOff, stOut, aliased)
      STWriteRef rid (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs valE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          v <- evalExprE env valE
          writeSTRefVal env (nameId rid) v
          pure (env, extraOff, stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty), aliased)
      STNewMTab tid sh (initNode :: RawNode n j b) ->
        withJanusType @b @e $ do
          let tidId = nameId tid
              n = sixEvalSize (leDimEnv env) sh
              szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
              parInit = cpuShouldParFor cfg n 2
              (rInit0, wInit0) = stNewMTabAccessLocs inits tidId n
              (rInit, wInit) =
                if parInit
                  then (rInit0, wInit0)
                  else (IM.map (const STLocThread0) rInit0, IM.singleton tidId STLocThread0)
              runCoopInit dstPtr = do
                st1 <- syncIfHazardLoc syncSt rInit wInit
                runCoopNewMTabInitBody parInit env tidId n initNode dstPtr
                pure (stSyncMarkLoc st1 rInit wInit)
          case IM.lookup tidId (stmpDirectOutIds stPlan) of
            Just outDig | isNothing (digestLayoutInfo env outDig) -> do
              let dstPtr = lookupDigestPtr @b outDig env
                  sameAsSrc =
                    IM.notMember tidId inits
                      && resolveEnvAlias (leAliases env) (rawNodeDigest initNode) == resolveEnvAlias (leAliases env) outDig
                  skipInit = IS.member tidId (stmpSkipInitIds stPlan) || sameAsSrc
              if skipInit
                then pure (env {leSTMTabs = IM.insert tidId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, IS.insert tidId aliased)
                else do
                  st' <- runCoopInit dstPtr
                  pure (env {leSTMTabs = IM.insert tidId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, st', IS.insert tidId aliased)
            _
              | IS.member tidId (stmpReadOnlyIds stPlan),
                IM.notMember tidId inits,
                isNothing (nodeLayoutInfo env initNode) ->
                  let dstPtr = lookupNodePtr initNode env
                   in pure (env {leSTMTabs = IM.insert tidId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, aliased)
              | otherwise -> do
                  let dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
                  if IS.member tidId (stmpSkipInitIds stPlan)
                    then pure (env {leSTMTabs = IM.insert tidId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, syncSt, aliased)
                    else do
                      st' <- runCoopInit dstPtr
                      pure (env {leSTMTabs = IM.insert tidId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, st', aliased)
      STWriteMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let tidId = nameId tid
              rMap = stLocMapFromSet STLocThread0 (IS.union (ixReadMTabs ix) (exprReadMTabs valE))
              wMap = IM.singleton tidId STLocThread0
              p = lookupMTabPtr @b env tidId
          st1 <- syncIfHazardLoc syncSt rMap wMap
          gridLeadOnlyNoSync gctx $ do
            ord <- evalIxE env ix
            v <- evalExprE env valE
            pokeElemOff p v ord
          pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STAtomicAddMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let tidId = nameId tid
              rMap = stLocMapFromSet STLocThread0 (IS.insert tidId (IS.union (ixReadMTabs ix) (exprReadMTabs valE)))
              wMap = IM.singleton tidId STLocThread0
              p = lookupMTabPtr @b env tidId
          st1 <- syncIfHazardLoc syncSt rMap wMap
          gridLeadOnlyNoSync gctx $ do
            ord <- evalIxE env ix
            v <- evalExprE env valE
            old <- peekElemOff p ord
            pokeElemOff p (scalarAddE old v) ord
          pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            n = fromIntegral nInt :: e Int64
            vId = binderId v
        if nInt <= 0
          then pure (env, extraOff, syncSt, aliased)
          else do
            let hoistSync = stForPreSyncNeeded STSyncCPU (leDimEnv env) inits syncSt body
            when hoistSync (gridSyncIfMulti gctx)
            let st0 = if hoistSync then stSyncEmpty else stDowngradeSlices syncSt
                tryCompileFix stIn = do
                  (fBody, stOut0) <- compileCoopLoop stIn (IM.singleton vId id) body
                  let stOut = stDowngradeSlices stOut0
                      nxt = stSyncJoin stIn stOut
                  if nxt == stIn
                    then Just (fBody, stOut)
                    else tryCompileFix nxt
            case tryCompileFix st0 of
              Just (fBody, exitSt) -> do
                rangeM 0 n fBody
                pure (env, extraOff, exitSt, aliased)
              Nothing -> do
                let fixF stIn =
                      let nxt = stSyncJoin stIn (stDowngradeSlices (stStmtsExitState STSyncCPU (leDimEnv env) inits stIn body))
                       in if nxt == stIn then stIn else fixF nxt
                    stLoop = fixF st0
                    exitSt = stDowngradeSlices (stStmtsExitState STSyncCPU (leDimEnv env) inits stLoop body)
                rangeM 0 n $ \i -> do
                  let env' = env {leIxVars = IM.insert vId i (leIxVars env)}
                  _ <- evalSTStmtsGridCPU simdDict gctx cfg stLoop extraBuf extraOff env' inits body
                  pure ()
                pure (env, extraOff, exitSt, aliased)
      STParFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            nE = fromIntegral nInt :: e Int64
            vId = binderId v
            parHere = cpuShouldParFor cfg nInt (estSTStmtsWork (leDimEnv env) body)
            (rMap, wMap) =
              if parHere
                then stParForAccessLocs inits nInt vId body
                else
                  let (rS, wS) = stmtsReadWriteMTabs inits body
                   in (stLocMapFromSet STLocThread0 rS, stLocMapFromSet STLocThread0 wS)
            runSlice lo hi =
              let !parHooks =
                    if parHere
                      then defaultSerialSTHooks {sthAtomicAddMTab = atomicAddScalarElemE}
                      else defaultSerialSTHooks
               in case simdDict of
                    HasCPUSIMD CPUFastIO
                      | Just runFast <- tryRunFastSimpleSTParForIO env vId body ->
                          runFast (runIdentity lo) (runIdentity hi) 1
                    _ ->
                      case compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) (sthAtomicAddMTab parHooks) env (IM.singleton vId id) IM.empty body of
                        Just fBody -> rangeHintM (LoopHint Nothing True 1) lo hi fBody
                        Nothing ->
                          rangeM lo hi $ \i -> do
                            let env1 = env {leIxVars = IM.insert vId i (leIxVars env)}
                            _ <- evalSTStmtsWithHooks parHooks extraBuf extraOff env1 inits body
                            pure ()
        st1 <- syncIfHazardLoc syncSt rMap wMap
        if parHere
          then gridRangeNoSync gctx 0 nE runSlice
          else gridLeadOnlyNoSync gctx (runSlice 0 nE)
        pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STReduce mon sh v bodyE rid -> do
        let rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
        st1 <- syncIfHazardLoc syncSt rMap IM.empty
        didSync <- coopGridSTReduce gctx cfg mon sh v bodyE rid env
        let stOut = if didSync then stSyncEmpty else stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty)
        pure (env, extraOff, stOut, aliased)
      STContractUpdate (SomeSemiring (pSR :: Proxy sr)) mode sA sB sC tri -> do
        let (rMap, wMap) = stContractAccessLocs STSyncCPU mode sA sB sC
        st1 <- syncIfHazardLoc syncSt rMap wMap
        evalSTContractUpdateGridCPU simdDict gctx cfg pSR mode sA sB sC tri env
        pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STWhile cond body -> do
        let !fCond = runCE (compileExprGo env IM.empty IM.empty cond)
            cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
            hoistSync = stWhilePreSyncNeeded STSyncCPU (leDimEnv env) inits syncSt cond body
        when hoistSync (gridSyncIfMulti gctx)
        let st1 = if hoistSync then stSyncEmpty else stDowngradeSlices syncSt
            tryCompileWhile stIn = do
              let stBodyIn = stSyncMarkLoc stIn cR IM.empty
              (fBody, stBodyEnd0) <- compileCoopLoop stBodyIn IM.empty body
              let stBodyEnd = stDowngradeSlices stBodyEnd0
                  needTail = stHasHazardLoc stBodyEnd cR IM.empty
                  stBack = if needTail then stSyncEmpty else stBodyEnd
                  nxt = stSyncJoin stIn stBack
              if nxt == stIn
                then Just (fBody, needTail, stIn)
                else tryCompileWhile nxt
        case tryCompileWhile st1 of
          Just (fBody, needTail, stLoop) -> do
            whileM true $ \cont -> do
              c <- fCond ()
              ifThenElseM_ c (fBody () >> when needTail (gridSyncIfMulti gctx)) (writeRef cont false)
            pure (env, extraOff, stSyncMarkLoc stLoop cR IM.empty, aliased)
          Nothing -> do
            let stepBody stIn =
                  let stBIn = stSyncMarkLoc stIn cR IM.empty
                      stBEnd = stDowngradeSlices (stStmtsExitState STSyncCPU (leDimEnv env) inits stBIn body)
                   in if stHasHazardLoc stBEnd cR IM.empty
                        then stSyncEmpty
                        else stBEnd
                fixW stIn =
                  let nxt = stSyncJoin stIn (stepBody stIn)
                   in if nxt == stIn then stIn else fixW nxt
                stLoop = fixW st1
                stBodyIn = stSyncMarkLoc stLoop cR IM.empty
                stBodyEnd = stDowngradeSlices (stStmtsExitState STSyncCPU (leDimEnv env) inits stBodyIn body)
                needTail = stHasHazardLoc stBodyEnd cR IM.empty
            whileM true $ \cont -> do
              c <- fCond ()
              ifThenElseM_
                c
                ( do
                    _ <- evalSTStmtsGridCPU simdDict gctx cfg stBodyIn extraBuf extraOff env inits body
                    when needTail (gridSyncIfMulti gctx)
                )
                (writeRef cont false)
            pure (env, extraOff, stSyncMarkLoc stLoop cR IM.empty, aliased)
      STWhen cond body -> do
        let cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
        st1 <- syncIfHazardLoc syncSt cR IM.empty
        let stAfterC = stSyncMarkLoc st1 cR IM.empty
            stBodyEnd = stStmtsExitState STSyncCPU (leDimEnv env) inits stAfterC body
        c <- evalExprE env cond
        whenM_ c $ do
          _ <- evalSTStmtsGridCPU simdDict gctx cfg stAfterC extraBuf extraOff env inits body
          pure ()
        pure (env, extraOff, stDowngradeSlices (stSyncJoin stAfterC stBodyEnd), aliased)

copyFrozenMTabWithPostGrid ::
  forall a l m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  CPUGridCtx m e ->
  CompileConfig ->
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
  LowerEnv m e ->
  Int ->
  m ()
copyFrozenMTabWithPostGrid gctx cfg resId dig sVar isMan ixVar postBs env nElems =
  withJanusType @a @e $
    case IM.lookup resId (leSTMTabs env) of
      Just (SomeMTabPtr _ (srcPtr :: e (Ptr b))) ->
        case eqT @a @b of
          Just Refl ->
            let body lo hi =
                  rangeM lo hi $ \i -> do
                    v <- peekElemOff srcPtr i
                    when isMan $ writeDigestElemE @a env dig v i
                    let env1 =
                          env
                            { leIxVars = IM.insert ixVar i (leIxVars env),
                              leScalarVars = IM.insert sVar (SomeExp v) (leScalarVars env)
                            }
                    _ <- evalClusterBindings env1 i postBs
                    pure ()
                nE = fromIntegral nElems :: e Int64
             in if cpuShouldParFor cfg nElems (max 1 (length postBs + 2))
                  then gridRangeNoSync gctx 0 nE body
                  else gridLeadOnlyNoSync gctx (body 0 nE)
          Nothing -> error "copyFrozenMTabWithPostGrid: result MTab element type mismatch"
      Nothing -> error ("copyFrozenMTabWithPostGrid: unknown frozen MTab id " <> show resId)

copySTMultiOutsGrid ::
  forall n outs m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  CPUGridCtx m e ->
  CompileConfig ->
  IS.IntSet ->
  Digest ->
  STOutSpecs n outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsGrid gctx cfg aliasedOuts callD = go 0
  where
    go :: forall os. Int -> STOutSpecs n os -> LowerEnv m e -> m ()
    go _ STONil _ = pure ()
    go !k h@(STOCons {}) env = goCons k h env
    goCons ::
      forall j b rs.
      (TensorScalar b) =>
      Int ->
      STOutSpecs n ('(j, b) ': rs) ->
      LowerEnv m e ->
      m ()
    goCons !k (STOCons sh resId rest) env = do
      let resIdInt = nameId resId
      unless (IS.member resIdInt aliasedOuts) $ do
        let d = stMultiOutDigest callD k
            nEl = sixEvalSize (leDimEnv env) sh
            nE = fromIntegral nEl :: e Int64
        withJanusType @b @e $ do
          let srcPtr = lookupMTabPtr @b env resIdInt
              body lo hi =
                rangeM lo hi $ \i -> do
                  v <- peekElemOff srcPtr i
                  writeDigestElemE @b env d v i
          if cpuShouldParFor cfg nEl 2
            then gridRangeNoSync gctx 0 nE body
            else gridLeadOnlyNoSync gctx (body 0 nE)
      go (k + 1) rest env

--------------------------------------------------------------------------------
-- 5. Cooperative Grid Contractions, Accumulators, and Iterators
--------------------------------------------------------------------------------

lowerContractTreeGridCPU ::
  forall n sr i a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ClusterSchedule ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  e (Ptr Word8) ->
  Maybe Digest ->
  e (Ptr a) ->
  LowerEnv m e ->
  m ()
lowerContractTreeGridCPU simdDict gctx cfg mClSched pSR hg spec rootTree extraBuf mOutDig finalOutPtr env =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      verts = hgVerts hg
      rootOutLabels = case rootTree of
        CLeaf _ survLs -> survLs
        CBinary meta _ _ -> bsOutLabels meta
      rootOutN = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 rootOutLabels
      shouldParTree = contractTreeShouldParCPU cfg hg spec (Just rootTree) rootOutN
      (scratchPlan, waves) = planContractWavefront False hg rootTree
      rootOutLay = mOutDig >>= digestLayoutInfo env
      slotPtr stId =
        let byteOff = IM.findWithDefault 0 stId (cspOffsets scratchPlan)
         in withJanusType @a @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral byteOff))))
      resolveSrc :: ContractStepSrc -> (e (Ptr a), Maybe (TensorLayout, [Int]))
      resolveSrc = \case
        CStepOperand eid ->
          case IM.lookup eid opArr of
            Just (ContractOperand opNode _) -> (lookupNodePtr opNode env, nodeLayoutInfo env opNode)
            Nothing -> error ("lowerContractTreeGridCPU: missing operand " <> show eid)
        CStepBuf stId _ -> (slotPtr stId, Nothing)
      runStep :: Bool -> ContractWaveStep -> m ()
      runStep isParMode = \case
        CWaveLeaf stId _ isRoot eid survLs ->
          case IM.lookup eid opArr of
            Nothing -> error ("lowerContractTreeGridCPU: missing operand " <> show eid)
            Just (ContractOperand opNode rawLs) -> do
              let srcPtr = lookupNodePtr opNode env
                  srcLay = nodeLayoutInfo env opNode
                  dstPtr = if isRoot then finalOutPtr else slotPtr stId
                  dstLay = if isRoot then rootOutLay else Nothing
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  rawStrides = axisStrides verts rawLs
                  outStrides = axisStrides verts survLs
                  contracted = nub [v | v <- rawLs, v `notElem` survLs]
                  cStrides = axisStrides verts contracted
                  totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                  isFastTrace =
                    null survLs
                      && length contracted == 1
                      && totalC >= 4
                      && isNothing srcLay
                      && isNothing dstLay
                      && isJust (eqT @sr @StandardSR)
                      && ( isJust (eqT @a @Float)
                             || isJust (eqT @a @Double)
                             || isJust (eqT @a @(Complex Float))
                             || isJust (eqT @a @(Complex Double))
                         )
                  runLeafRange lo hi =
                    rangeM lo hi $ \outIdx -> do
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
                        then readPtrWithLayout srcLay srcPtr baseSrc >>= \val -> writePtrWithLayout dstLay dstPtr val outIdx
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
                            val <- readPtrWithLayout srcLay srcPtr (baseSrc + cOff)
                            cur <- readRef accRef
                            writeRef accRef (semiringAdd pSR cur val)
                          fin <- readRef accRef
                          writePtrWithLayout dstLay dstPtr fin outIdx
              if isFastTrace
                then
                  let cAx = case contracted of (v0 : _) -> v0; [] -> 0
                      diagStride = IM.findWithDefault 1 cAx rawStrides
                      disp = if isParMode then cgcBLIS gctx else forkJoinBLISDispatch 1
                   in lowerBLISTraceSIMDWithIODispatch
                        disp
                        isParMode
                        (ccParallelThreshold cfg)
                        (if isParMode then cpuNumCores (ccHardwareProfile cfg) else 1)
                        totalC
                        diagStride
                        LANil
                        (BLISInputPtr Nothing)
                        (BLISOutputPtr Nothing)
                        srcPtr
                        dstPtr
                else withJanusType @a @e $
                  if isParMode
                    then gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral nOut) 1 (\_ lo hi -> runLeafRange lo hi)
                    else runLeafRange 0 (fromIntegral nOut)
        CWaveBinary stId _ isRoot meta lSrc rSrc -> do
          let (lhsPtr, lhsLay) = resolveSrc lSrc
              (rhsPtr, rhsLay) = resolveSrc rSrc
              nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
              dstPtr = if isRoot then finalOutPtr else slotPtr stId
              dstLay = if isRoot then rootOutLay else Nothing
              hasK = not (null (bsK meta))
              mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
              nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
              kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
              useBlis =
                ccEnableTiling cfg
                  && hasK
                  && (kDim >= 4 || (mDim >= 2 && nDim >= 2 && kDim >= 2 && (isJust (eqT @a @(Complex Float)) || isJust (eqT @a @(Complex Double)))))
              stepSched = lookupStepCPUSchedule stId mClSched
              usePar = isParMode && (cgcMaxThreads gctx > 1 || bdMaxWorkers (cgcBLIS gctx) > 1)
              nCores = if usePar then cpuNumCores (ccHardwareProfile cfg) else 1
              blisKey :: Bool -> String
              blisKey isSimd =
                let payload =
                      unwords
                        [ show isSimd,
                          show (typeRep pSR),
                          show (typeRep (Proxy @a)),
                          show (usePar, isParMode, nCores, bdMaxWorkers (cgcBLIS gctx)),
                          show (cpuSimdBytes (ccHardwareProfile cfg), clSizeBytes (cpuL2 (ccHardwareProfile cfg)), clSizeBytes (cpuL3 (ccHardwareProfile cfg))),
                          show (ccParallelThreshold cfg, cgcMaxThreads gctx, cgcBlockDim gctx, cgcCoopSlotStride gctx, cgcBLISSlotBytes gctx),
                          show (IM.toAscList verts),
                          show meta,
                          show stepSched,
                          show (lhsLay, rhsLay, dstLay)
                        ]
                 in take 16 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack payload))))
          if useBlis
            then case (ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, simdDict, cgcBLISSIMD gctx) of
              (True, HasCPUSIMD _, Just dispSimdGrid) ->
                case (isParMode, cgcCoop gctx) of
                  (True, Just CPUGridCoopDict) ->
                    withJanusType @a @e $
                      withJanusType @Word8 @e $
                        withJanusType @(Ptr Word8) @e $ do
                          let ptrSlotRaw = fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8)
                              helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                          emitLocalFunArgsM_
                            ("blis_grid_par_" <> blisKey True)
                            ( \_ (LACons fL (LACons fR (LACons fD (LACons fCoop (LACons fPtrSlot (LACons fBlis LANil)))))) -> do
                                gctx' <- rebuildCPUGridCtx simdDict gctx fCoop fPtrSlot fBlis
                                case cgcBLISSIMD gctx' of
                                  Just dSimd ->
                                    lowerBLISContractSIMDWithIODispatch @sr @a
                                      dSimd
                                      usePar
                                      (ccParallelThreshold cfg)
                                      nCores
                                      (cpuSimdBytes (ccHardwareProfile cfg))
                                      (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
                                      (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
                                      stepSched
                                      pSR
                                      verts
                                      meta
                                      LANil
                                      (BLISInputPtr lhsLay)
                                      (BLISInputPtr rhsLay)
                                      (BLISOutputPtr dstLay)
                                      fL
                                      fR
                                      fD
                                  Nothing -> pure ()
                            )
                            (LACons lhsPtr (LACons rhsPtr (LACons dstPtr (LACons helperCoopBuf (LACons ptrSlotRaw (LACons (cgcBLISBuf gctx) LANil))))))
                  _ ->
                    let dispSimd = if isParMode then dispSimdGrid else forkJoinBLISDispatchSIMD 1
                     in withJanusType @a @e $
                          emitLocalFunArgsM_
                            ("blis_grid_seq_" <> blisKey True)
                            ( \_ (LACons fL (LACons fR (LACons fD LANil))) ->
                                lowerBLISContractSIMDWithIODispatch @sr @a
                                  dispSimd
                                  usePar
                                  (ccParallelThreshold cfg)
                                  nCores
                                  (cpuSimdBytes (ccHardwareProfile cfg))
                                  (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
                                  (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
                                  stepSched
                                  pSR
                                  verts
                                  meta
                                  LANil
                                  (BLISInputPtr lhsLay)
                                  (BLISInputPtr rhsLay)
                                  (BLISOutputPtr dstLay)
                                  fL
                                  fR
                                  fD
                            )
                            (LACons lhsPtr (LACons rhsPtr (LACons dstPtr LANil)))
              _ ->
                case (isParMode, cgcCoop gctx) of
                  (True, Just CPUGridCoopDict) ->
                    withJanusType @a @e $
                      withJanusType @Word8 @e $
                        withJanusType @(Ptr Word8) @e $ do
                          let ptrSlotRaw = fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8)
                              helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                          emitLocalFunArgsM_
                            ("blis_grid_gpar_" <> blisKey False)
                            ( \_ (LACons fL (LACons fR (LACons fD (LACons fCoop (LACons fPtrSlot (LACons fBlis LANil)))))) -> do
                                gctx' <- rebuildCPUGridCtx simdDict gctx fCoop fPtrSlot fBlis
                                lowerBLISContractGenericWithIODispatch @sr @a
                                  (cgcBLIS gctx')
                                  usePar
                                  (ccParallelThreshold cfg)
                                  stepSched
                                  pSR
                                  verts
                                  meta
                                  LANil
                                  (BLISInputPtr lhsLay)
                                  (BLISInputPtr rhsLay)
                                  (BLISOutputPtr dstLay)
                                  fL
                                  fR
                                  fD
                            )
                            (LACons lhsPtr (LACons rhsPtr (LACons dstPtr (LACons helperCoopBuf (LACons ptrSlotRaw (LACons (cgcBLISBuf gctx) LANil))))))
                  _ ->
                    let disp = if isParMode then cgcBLIS gctx else forkJoinBLISDispatch 1
                     in withJanusType @a @e $
                          emitLocalFunArgsM_
                            ("blis_grid_gseq_" <> blisKey False)
                            ( \_ (LACons fL (LACons fR (LACons fD LANil))) ->
                                lowerBLISContractGenericWithIODispatch @sr @a
                                  disp
                                  usePar
                                  (ccParallelThreshold cfg)
                                  stepSched
                                  pSR
                                  verts
                                  meta
                                  LANil
                                  (BLISInputPtr lhsLay)
                                  (BLISInputPtr rhsLay)
                                  (BLISOutputPtr dstLay)
                                  fL
                                  fR
                                  fD
                            )
                            (LACons lhsPtr (LACons rhsPtr (LACons dstPtr LANil)))
            else
              let runBin lo hi =
                    lowerBinaryContractWithFns
                      @sr
                      @a
                      pSR
                      verts
                      meta
                      (readPtrWithLayout lhsLay lhsPtr)
                      (readPtrWithLayout rhsLay rhsPtr)
                      (\i v -> writePtrWithLayout dstLay dstPtr v i)
                      lo
                      hi
               in if isParMode
                    then gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral nOut) 1 (\_ lo hi -> runBin lo hi)
                    else runBin 0 (fromIntegral nOut)
      goWavesPar [] = pure ()
      goWavesPar [w] = mapM_ (runStep True) w
      goWavesPar (w : ws) = do
        mapM_ (runStep True) w
        gridSyncIfMulti gctx
        goWavesPar ws
   in if not shouldParTree
        then gridLeadOnlyNoSync gctx (mapM_ (mapM_ (runStep False)) waves)
        else goWavesPar waves

lowerContractClusterGridCPU ::
  forall n l sr i a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ClusterSchedule ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  IM.IntMap (SomeLeafPrologue a) ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
  e (Ptr Word8) ->
  LowerEnv m e ->
  m ()
lowerContractClusterGridCPU simdDict gctx cfg mClSched pSR hg spec rootTree prols dig sVar isMan ixVar postBs extraBuf env =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      verts = hgVerts hg
      rootOutLabels = case rootTree of
        CLeaf _ survLs -> survLs
        CBinary meta _ _ -> bsOutLabels meta
      rootOutN = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 rootOutLabels
      shouldParTree = contractTreeShouldParCPU cfg hg spec (Just rootTree) rootOutN
      (scratchPlan, waves) = planContractWavefront False hg rootTree
      slotPtr stId =
        let byteOff = IM.findWithDefault 0 stId (cspOffsets scratchPlan)
         in withJanusType @a @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral byteOff))))

      writeRootOut ::
        forall m0 e0.
        (CmdParWorker m0 e0) =>
        LowerEnv m0 e0 ->
        e0 Int64 ->
        e0 a ->
        m0 ()
      writeRootOut wEnv outIdx val =
        withJanusType @a @e0 $ do
          when isMan $ writeDigestElemE @a wEnv dig val outIdx
          let wEnv1 =
                wEnv
                  { leIxVars = IM.insert ixVar outIdx (leIxVars wEnv),
                    leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars wEnv)
                  }
          _ <- evalClusterBindings wEnv1 outIdx postBs
          pure ()

      evalLeafAt ::
        forall m0 e0.
        (CmdParWorker m0 e0) =>
        LowerEnv m0 e0 ->
        Int ->
        e0 Int64 ->
        m0 (e0 a)
      evalLeafAt wEnv eid idx =
        case IM.lookup eid prols of
          Just (SomeLeafPrologue _ lv expr _) ->
            evalExprE (wEnv {leIxVars = IM.insert (nameId lv) idx (leIxVars wEnv)}) expr
          Nothing ->
            case IM.lookup eid opArr of
              Just (ContractOperand opN _) -> readNodeElemE wEnv opN idx
              Nothing -> error ("lowerContractClusterGridCPU: missing operand " <> show eid)

      resolveSrc :: ContractStepSrc -> Either Int (e (Ptr a), Maybe (TensorLayout, [Int]))
      resolveSrc = \case
        CStepOperand eid ->
          if IM.member eid prols
            then Left eid
            else case IM.lookup eid opArr of
              Just (ContractOperand opNode _) -> Right (lookupNodePtr opNode env, nodeLayoutInfo env opNode)
              Nothing -> error ("lowerContractClusterGridCPU: missing operand " <> show eid)
        CStepBuf stId _ -> Right (slotPtr stId, Nothing)

      runStep :: Bool -> ContractWaveStep -> m ()
      runStep isParMode = \case
        CWaveLeaf stId _ isRoot eid survLs ->
          case IM.lookup eid opArr of
            Nothing -> error ("lowerContractClusterGridCPU: missing operand " <> show eid)
            Just (ContractOperand opNode rawLs) -> do
              let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  dstPtr = slotPtr stId
                  rawStrides = axisStrides verts rawLs
                  outStrides = axisStrides verts survLs
                  contracted = nub [v | v <- rawLs, v `notElem` survLs]
                  cStrides = axisStrides verts contracted
                  totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                  isFastTrace =
                    null survLs
                      && length contracted == 1
                      && totalC >= 4
                      && isJust (eqT @sr @StandardSR)
                      && ( isJust (eqT @a @Float)
                             || isJust (eqT @a @Double)
                             || isJust (eqT @a @(Complex Float))
                             || isJust (eqT @a @(Complex Double))
                         )
                  runLeafRange lo hi =
                    rangeM lo hi $ \outIdx -> do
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
                      valOut <-
                        if null contracted
                          then evalLeafAt env eid baseSrc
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
                              v <- evalLeafAt env eid (baseSrc + cOff)
                              cur <- readRef accRef
                              writeRef accRef (semiringAdd pSR cur v)
                            readRef accRef
                      if isRoot
                        then writeRootOut env outIdx valOut
                        else pokeElemOff dstPtr valOut outIdx
              if isFastTrace
                then
                  let cAx = case contracted of (v0 : _) -> v0; [] -> 0
                      diagStride = IM.findWithDefault 1 cAx rawStrides
                      disp = if isParMode then cgcBLIS gctx else forkJoinBLISDispatch 1
                   in withEnvLocalArgs env $ \envArgs rebuildEnv ->
                        let (inSrc, srcP) =
                              if IM.member eid prols
                                then
                                  ( BLISInputVirtual (\wEA idx -> evalLeafAt (rebuildEnv wEA) eid idx),
                                    withJanusType @a @e (fromVoidPtr (toVoidPtr (leScratch env)))
                                  )
                                else
                                  ( BLISInputPtr (nodeLayoutInfo env opNode),
                                    lookupNodePtr opNode env
                                  )
                            (outSink, outP) =
                              if isRoot
                                then
                                  if isMan && null postBs
                                    then (BLISOutputPtr (digestLayoutInfo env dig), lookupDigestPtr @a dig env)
                                    else
                                      ( BLISOutputEpilogue (\wEA idx val -> writeRootOut (rebuildEnv wEA) idx val),
                                        withJanusType @a @e (fromVoidPtr (toVoidPtr (leScratch env)))
                                      )
                                else (BLISOutputPtr Nothing, dstPtr)
                         in lowerBLISTraceSIMDWithIODispatch
                              disp
                              isParMode
                              (ccParallelThreshold cfg)
                              (if isParMode then cpuNumCores (ccHardwareProfile cfg) else 1)
                              totalC
                              diagStride
                              envArgs
                              inSrc
                              outSink
                              srcP
                              outP
                else withJanusType @a @e $
                  if isParMode
                    then gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral nOut) 1 (\_ lo hi -> runLeafRange lo hi)
                    else runLeafRange 0 (fromIntegral nOut)
        CWaveBinary stId _ isRoot meta lSrc rSrc -> do
          let lhsSrc = resolveSrc lSrc
              rhsSrc = resolveSrc rSrc
              nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
              dstPtr = slotPtr stId
              hasK = not (null (bsK meta))
              mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
              nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
              kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
              canBlis =
                ccEnableTiling cfg
                  && hasK
                  && (kDim >= 4 || (mDim >= 2 && nDim >= 2 && kDim >= 2 && (isJust (eqT @a @(Complex Float)) || isJust (eqT @a @(Complex Double)))))
              stepSched = lookupStepCPUSchedule stId mClSched
              usePar = isParMode && (cgcMaxThreads gctx > 1 || bdMaxWorkers (cgcBLIS gctx) > 1)
              nCores = if usePar then cpuNumCores (ccHardwareProfile cfg) else 1
              dummyPtr = withJanusType @a @e (fromVoidPtr (toVoidPtr (leScratch env)) :: e (Ptr a))
          if canBlis
            then
              withEnvLocalArgs env $ \envArgs rebuildEnv ->
                let (inA, lP) = case lhsSrc of
                      Left eid -> (BLISInputVirtual (\wEA idx -> evalLeafAt (rebuildEnv wEA) eid idx), dummyPtr)
                      Right (p, mLay) -> (BLISInputPtr mLay, p)
                    (inB, rP) = case rhsSrc of
                      Left eid -> (BLISInputVirtual (\wEA idx -> evalLeafAt (rebuildEnv wEA) eid idx), dummyPtr)
                      Right (p, mLay) -> (BLISInputPtr mLay, p)
                    (outC, oP) =
                      if isRoot
                        then
                          if isMan && null postBs
                            then (BLISOutputPtr (digestLayoutInfo env dig), lookupDigestPtr @a dig env)
                            else (BLISOutputEpilogue (\wEA idx val -> writeRootOut (rebuildEnv wEA) idx val), dummyPtr)
                        else (BLISOutputPtr Nothing, dstPtr)
                 in case (inA, inB, outC, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, simdDict, cgcBLISSIMD gctx) of
                      (BLISInputPtr mLA, BLISInputPtr mLB, BLISOutputPtr mLC, True, HasCPUSIMD _, Just dispSimdGrid) ->
                        let bKey =
                              take 16 . BS8.unpack . B16.encode . SHA256.hash . BS8.pack $
                                unwords
                                  [ "treeSIMD",
                                    show (typeRep pSR),
                                    show (typeRep (Proxy @a)),
                                    show (usePar, isParMode, nCores),
                                    show (cpuSimdBytes (ccHardwareProfile cfg), clSizeBytes (cpuL2 (ccHardwareProfile cfg)), clSizeBytes (cpuL3 (ccHardwareProfile cfg))),
                                    show (ccParallelThreshold cfg, cgcMaxThreads gctx, cgcBlockDim gctx, cgcCoopSlotStride gctx, cgcBLISSlotBytes gctx),
                                    show (IM.toAscList verts),
                                    show meta,
                                    show stepSched,
                                    show (mLA, mLB, mLC)
                                  ]
                         in case (isParMode, cgcCoop gctx) of
                              (True, Just CPUGridCoopDict) ->
                                withJanusType @a @e $
                                  withJanusType @Word8 @e $
                                    withJanusType @(Ptr Word8) @e $ do
                                      let ptrSlotRaw = fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8)
                                          helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                                      emitLocalFunArgsM_
                                        ("blis_tree_par_" <> bKey)
                                        ( \_ (LACons fL (LACons fR (LACons fO (LACons fCoop (LACons fPtrSlot (LACons fBlis LANil)))))) -> do
                                            gctx' <- rebuildCPUGridCtx simdDict gctx fCoop fPtrSlot fBlis
                                            case cgcBLISSIMD gctx' of
                                              Just dSimd ->
                                                lowerBLISContractSIMDWithIODispatch @sr @a
                                                  dSimd
                                                  usePar
                                                  (ccParallelThreshold cfg)
                                                  nCores
                                                  (cpuSimdBytes (ccHardwareProfile cfg))
                                                  (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
                                                  (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
                                                  stepSched
                                                  pSR
                                                  verts
                                                  meta
                                                  LANil
                                                  (BLISInputPtr mLA)
                                                  (BLISInputPtr mLB)
                                                  (BLISOutputPtr mLC)
                                                  fL
                                                  fR
                                                  fO
                                              Nothing -> pure ()
                                        )
                                        (LACons lP (LACons rP (LACons oP (LACons helperCoopBuf (LACons ptrSlotRaw (LACons (cgcBLISBuf gctx) LANil))))))
                              _ ->
                                let dispSimd = if isParMode then dispSimdGrid else forkJoinBLISDispatchSIMD 1
                                 in withJanusType @a @e $
                                      emitLocalFunArgsM_
                                        ("blis_tree_seq_" <> bKey)
                                        ( \_ (LACons fL (LACons fR (LACons fO LANil))) ->
                                            lowerBLISContractSIMDWithIODispatch @sr @a
                                              dispSimd
                                              usePar
                                              (ccParallelThreshold cfg)
                                              nCores
                                              (cpuSimdBytes (ccHardwareProfile cfg))
                                              (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
                                              (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
                                              stepSched
                                              pSR
                                              verts
                                              meta
                                              LANil
                                              (BLISInputPtr mLA)
                                              (BLISInputPtr mLB)
                                              (BLISOutputPtr mLC)
                                              fL
                                              fR
                                              fO
                                        )
                                        (LACons lP (LACons rP (LACons oP LANil)))
                      (_, _, _, True, HasCPUSIMD _, Just dispSimdGrid) ->
                        let dispSimd = if isParMode then dispSimdGrid else forkJoinBLISDispatchSIMD 1
                         in lowerBLISContractSIMDWithIODispatch @sr @a
                              dispSimd
                              usePar
                              (ccParallelThreshold cfg)
                              nCores
                              (cpuSimdBytes (ccHardwareProfile cfg))
                              (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
                              (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
                              stepSched
                              pSR
                              verts
                              meta
                              envArgs
                              inA
                              inB
                              outC
                              lP
                              rP
                              oP
                      (BLISInputPtr mLA, BLISInputPtr mLB, BLISOutputPtr mLC, _, _, _) ->
                        let bKey =
                              take 16 . BS8.unpack . B16.encode . SHA256.hash . BS8.pack $
                                unwords
                                  [ "treeGen",
                                    show (typeRep pSR),
                                    show (typeRep (Proxy @a)),
                                    show (usePar, isParMode, ccParallelThreshold cfg),
                                    show (cgcMaxThreads gctx, cgcBlockDim gctx, cgcCoopSlotStride gctx, cgcBLISSlotBytes gctx),
                                    show (IM.toAscList verts),
                                    show meta,
                                    show stepSched,
                                    show (mLA, mLB, mLC)
                                  ]
                         in case (isParMode, cgcCoop gctx) of
                              (True, Just CPUGridCoopDict) ->
                                withJanusType @a @e $
                                  withJanusType @Word8 @e $
                                    withJanusType @(Ptr Word8) @e $ do
                                      let ptrSlotRaw = fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8)
                                          helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                                      emitLocalFunArgsM_
                                        ("blis_tree_gpar_" <> bKey)
                                        ( \_ (LACons fL (LACons fR (LACons fO (LACons fCoop (LACons fPtrSlot (LACons fBlis LANil)))))) -> do
                                            gctx' <- rebuildCPUGridCtx simdDict gctx fCoop fPtrSlot fBlis
                                            lowerBLISContractGenericWithIODispatch @sr @a
                                              (cgcBLIS gctx')
                                              usePar
                                              (ccParallelThreshold cfg)
                                              stepSched
                                              pSR
                                              verts
                                              meta
                                              LANil
                                              (BLISInputPtr mLA)
                                              (BLISInputPtr mLB)
                                              (BLISOutputPtr mLC)
                                              fL
                                              fR
                                              fO
                                        )
                                        (LACons lP (LACons rP (LACons oP (LACons helperCoopBuf (LACons ptrSlotRaw (LACons (cgcBLISBuf gctx) LANil))))))
                              _ ->
                                let disp = if isParMode then cgcBLIS gctx else forkJoinBLISDispatch 1
                                 in withJanusType @a @e $
                                      emitLocalFunArgsM_
                                        ("blis_tree_gseq_" <> bKey)
                                        ( \_ (LACons fL (LACons fR (LACons fO LANil))) ->
                                            lowerBLISContractGenericWithIODispatch @sr @a
                                              disp
                                              usePar
                                              (ccParallelThreshold cfg)
                                              stepSched
                                              pSR
                                              verts
                                              meta
                                              LANil
                                              (BLISInputPtr mLA)
                                              (BLISInputPtr mLB)
                                              (BLISOutputPtr mLC)
                                              fL
                                              fR
                                              fO
                                        )
                                        (LACons lP (LACons rP (LACons oP LANil)))
                      _ ->
                        let disp = if isParMode then cgcBLIS gctx else forkJoinBLISDispatch 1
                         in lowerBLISContractGenericWithIODispatch @sr @a
                              disp
                              usePar
                              (ccParallelThreshold cfg)
                              stepSched
                              pSR
                              verts
                              meta
                              envArgs
                              inA
                              inB
                              outC
                              lP
                              rP
                              oP
            else
              let rdL = case lhsSrc of
                    Left eid -> evalLeafAt env eid
                    Right (p, mLay) -> readPtrWithLayout mLay p
                  rdR = case rhsSrc of
                    Left eid -> evalLeafAt env eid
                    Right (p, mLay) -> readPtrWithLayout mLay p
                  wrO outIdx val =
                    if isRoot
                      then writeRootOut env outIdx val
                      else withJanusType @a @e (pokeElemOff dstPtr val outIdx)
                  runBin lo hi =
                    lowerBinaryContractWithFns @sr @a pSR verts meta rdL rdR wrO lo hi
               in if isParMode
                    then gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral nOut) 1 (\_ lo hi -> runBin lo hi)
                    else runBin 0 (fromIntegral nOut)

      goWavesPar [] = pure ()
      goWavesPar [w] = mapM_ (runStep True) w
      goWavesPar (w : ws) = do
        mapM_ (runStep True) w
        gridSyncIfMulti gctx
        goWavesPar ws
   in if not shouldParTree
        then gridLeadOnlyNoSync gctx (mapM_ (mapM_ (runStep False)) waves)
        else goWavesPar waves

lowerAccumStmtsGridCPU ::
  forall n i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUGridCtx m e ->
  MonoidSpec a ->
  Either (e (Ptr a)) Digest ->
  Int ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
  m ()
lowerAccumStmtsGridCPU gctx cm target nElems env stms0 = goList stms0
  where
    targetBytes = nElems * sizeOf (undefined :: a)
    goList :: forall m0. [AccumStmt m0 i a] -> m ()
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteStmt s =
          let (writes, afterW) = span isAccumWriteStmt stms
           in do
                gridLeadOnlySync gctx $
                  case target of
                    Left outP -> lowerAccumSerial False cm outP env writes
                    Right dig -> lowerAccumSerialDigest False cm dig env writes
                goList afterW
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = sixEvalSize (leDimEnv env) sh
                  vId = binderId v
              if n <= 0
                then pure ()
                else
                  if n == 1
                    then do
                      lowerAccumStmtsGridCPU gctx cm target nElems (env {leIxVars = IM.insert vId (0 :: e Int64) (leIxVars env)}) body
                      unless (null rest) (gridSyncIfMulti gctx)
                    else
                      if cgcMaxThreads gctx > 1 && n >= 2
                        then do
                          if nElems > 0 && nElems <= 512 && targetBytes <= 4096
                            then
                              gridRangeNoSync gctx 0 (fromIntegral n) $ \lo hi ->
                                withJanusType @a @e $
                                  withStackBytes (max 8 targetBytes) $ \rawPriv -> do
                                    let privPtr = fromVoidPtr (toVoidPtr rawPriv) :: e (Ptr a)
                                    lowerFillZero @a (leDimEnv env) cm privPtr 0 (fromIntegral nElems)
                                    rangeM lo hi $ \j ->
                                      lowerAccumSerial False cm privPtr (env {leIxVars = IM.insert vId j (leIxVars env)}) body
                                    rangeM 0 (fromIntegral nElems) $ \k -> do
                                      pv <- peekElemOff privPtr k
                                      case target of
                                        Left outP -> monoidSpecAtomicUpdate (leDimEnv env) cm (ptrIndex outP k) pv
                                        Right dig -> atomicUpdateDigestElemE @a cm env dig k pv
                            else
                              gridRangeNoSync gctx 0 (fromIntegral n) $ \lo hi ->
                                rangeM lo hi $ \j ->
                                  let env' = env {leIxVars = IM.insert vId j (leIxVars env)}
                                   in case target of
                                        Left outP -> lowerAccumSerial True cm outP env' body
                                        Right dig -> lowerAccumSerialDigest True cm dig env' body
                          unless (null rest) (gridSyncIfMulti gctx)
                        else
                          gridLeadOnlyNoSync gctx $
                            rangeM 0 (fromIntegral n) $ \j ->
                              let env' = env {leIxVars = IM.insert vId j (leIxVars env)}
                               in case target of
                                    Left outP -> lowerAccumSerial False cm outP env' body
                                    Right dig -> lowerAccumSerialDigest False cm dig env' body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

execIterateGridCPU ::
  forall n steps ctxSpecs st diag a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUGridCtx m e ->
  CompileConfig ->
  SIx steps ->
  HNodeArgs n ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode n st a ->
  RawNode VoidS (IxSum st diag) a ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  LowerEnv m e ->
  Maybe (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  m ()
execIterateGridCPU gctx cfg steps ctxs st diag initN stepBody outPtr extraBuf env mRunPre runLoop =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @(Ptr Word8) @e $ do
        let dEnv = leDimEnv env
            nSteps = sixEvalSize dEnv steps
            stSize = sixEvalSize dEnv st
            diagSize = sixEvalSize dEnv diag
            elemB = sizeOf (undefined :: a)
            bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
            initPtr = lookupNodePtr initN env
            parRange nInt body =
              let nE = fromIntegral nInt :: e Int64
               in if cpuShouldParFor cfg nInt 2
                    then gridRangeNoSync gctx 0 nE body
                    else gridLeadOnlyNoSync gctx (body 0 nE)
        if nSteps <= 0
          then when (stSize > 0) $
            parRange stSize $ \lo hi ->
              copySlice initPtr outPtr lo hi
          else do
            let bufARaw = extraBuf
                bufBRaw = ptrAdd extraBuf (fromIntegral bufBytes)
                tBoxRaw = ptrAdd extraBuf (fromIntegral (2 * bufBytes))
                subScratch = ptrAdd extraBuf (fromIntegral (2 * bufBytes + 64))
                bufA = fromVoidPtr (toVoidPtr bufARaw) :: e (Ptr a)
                tBox = fromVoidPtr (toVoidPtr tBoxRaw) :: e (Ptr Int64)
                mStepScalarDigs = iterStepScalarDigestsByName iterStepInputName stepBody
                bindCtxs :: Int -> HNodeArgs n cs -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Text.Text (e (Ptr Word8))
                bindCtxs _ HNNil mp = mp
                bindCtxs !k (HNCons (cn :: RawNode n csh cb) rest) mp =
                  let p = lookupNodePtr cn env
                      rawP = withJanusType @cb @e (fromVoidPtr (toVoidPtr p) :: e (Ptr Word8))
                   in bindCtxs (k + 1) rest (Map.insert (iterCtxInputName k) rawP mp)
                baseInputs = bindCtxs 0 ctxs (Map.insert iterStepInputName tBoxRaw (leInputs env))
                copyStepBodyIfInput inMap dstRaw =
                  case stepBody of
                    NInput _ nm _ -> do
                      let srcRaw =
                            Map.findWithDefault
                              (error ("execIterateGridCPU: missing input " <> Text.unpack nm))
                              nm
                              inMap
                          srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr a)
                          dstP = fromVoidPtr (toVoidPtr dstRaw) :: e (Ptr a)
                      when (stSize + diagSize > 0) $
                        parRange (stSize + diagSize) $ \lo hi ->
                          copySlice srcP dstP lo hi
                    _ -> pure ()
            -- Fuse state copy (initN -> bufA) and step/state-invariant mRunPre
            -- before a SINGLE grid barrier (mRunPre never reads bufA or tBox!).
            when (stSize > 0) $
              parRange stSize $ \lo hi ->
                copySlice initPtr bufA lo hi
            case mRunPre of
              Just runPre ->
                runPre subScratch (Map.insert iterStateInputName bufARaw baseInputs) Map.empty bufBRaw
              Nothing -> pure ()
            gridSyncIfMulti gctx
            curRef <- newRef bufARaw
            nxtRef <- newRef bufBRaw
            let stE = fromIntegral stSize :: e Int64
                diagE = fromIntegral diagSize :: e Int64
            rangeM 0 (fromIntegral nSteps) $ \t -> do
              stepScalars <- case mStepScalarDigs of
                Just digs ->
                  pure (Map.fromSet (\_ -> SomeExp t) digs)
                Nothing -> do
                  gridLeadOnlySync gctx (pokeElemOff tBox t (0 :: e Int64))
                  pure Map.empty
              curRaw <- readRef curRef
              nxtRaw <- readRef nxtRef
              let stepInputs = Map.insert iterStateInputName curRaw baseInputs
              runLoop subScratch stepInputs stepScalars nxtRaw
              copyStepBodyIfInput stepInputs nxtRaw
              gridSyncIfMulti gctx
              when (diagSize > 0) $ do
                let nxtPtr = fromVoidPtr (toVoidPtr nxtRaw) :: e (Ptr a)
                    rowOff = stE + t * diagE
                parRange diagSize $ \kLo kHi ->
                  rangeM kLo kHi $ \k -> do
                    v <- peekElemOff nxtPtr (stE + k)
                    pokeElemOff outPtr v (rowOff + k)
              writeRef curRef nxtRaw
              writeRef nxtRef curRaw
            finRaw <- readRef curRef
            let finPtr = fromVoidPtr (toVoidPtr finRaw) :: e (Ptr a)
            when (stSize > 0) $
              parRange stSize $ \lo hi ->
                copySlice finPtr outPtr lo hi

--------------------------------------------------------------------------------
-- 7. ILP Cluster & Wavefront Grid Execution (Full Vectorize.hs SIMD!)
--------------------------------------------------------------------------------

data SomeGridScanRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  SomeGridScanRef :: (TensorScalar a) => !(Ref m e a) -> SomeGridScanRef m e
  SomeGridAssocRef :: (TensorScalar a, TensorScalar acc) => !Digest -> !(Proxy a) -> !(Ref m e acc) -> !(e a -> m (e acc)) -> !(e acc -> e acc -> m (e acc)) -> !(e acc -> m (e a)) -> SomeGridScanRef m e

execClusterGridCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ClusterSchedule ->
  Maybe ContractionTree ->
  Int ->
  LowerEnv m e ->
  FusedCluster ->
  m ()
-- | KeOps-style 2D L1-tiled CPU lowering for symbolic kernel reductions:
--
-- * Multi-RHS Block-CG (@K V@ for @2 <= P <= 32@): transpose-packs @B_j x P@
--   tiles of @V@ into L1-resident @P x B_j@ panels, evaluates @K(i, j)@ ONCE
--   (with AVX2/AVX-512 + SLEEF SIMD when vectorizable, or L1-tiled @D@-feature
--   loop otherwise) and FMAs across all @P@ accumulators!
-- * General @D@-feature / non-SIMD single-RHS (e.g. @sumIx @D@ or @LogSumExp@):
--   packs all @j@-indexed sources into L1 stack tiles of width @B_j@ and reuses
--   each tile across strips of @B_i = 8@ rows.
{-# INLINABLE lowerSymbolicKernel2DGridCPU #-}
lowerSymbolicKernel2DGridCPU ::
  forall m e.
  ( CmdJanus m e,
    CmdStackArray m e,
    ExpPair e,
    ExpSpecialMath e Float,
    ExpSpecialMath e Double
  ) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  LowerEnv m e ->
  Int -> -- ixVarId
  SymbolicKernel2DMatch ->
  m ()
lowerSymbolicKernel2DGridCPU simdDict gctx cfg env ixVarId (SymbolicKernel2DMatch preLets redMon (_ :: Proxy redA) nI nJ nP tileJ redVar localJVar tileSources tiledBody _ mMulti dig sVar isMan postBs _ _) =
  let dEnv = leDimEnv env
      shouldPar = ccUseParallel cfg && nI >= 2 && (nI * nJ * nP >= 2048 || nI >= ccParallelThreshold cfg)
      stripSz = 8 :: Int
      nTilesJ = (nJ + tileJ - 1) `div` tileJ
      nJE = fromIntegral nJ :: e Int64
      tileJE = fromIntegral tileJ :: e Int64
      nPE = fromIntegral nP :: e Int64
      mulSc :: forall a. (TensorScalar a) => e a -> e a -> e a
      mulSc x y
        | Just Refl <- eqT @a @Double = x * y
        | Just Refl <- eqT @a @Float = x * y
        | Just Refl <- eqT @a @Int64 = x * y
        | Just Refl <- eqT @a @Int32 = x * y
        | otherwise = error "lowerSymbolicKernel2DGridCPU: non-numeric scalar multiply"
      evalPreLetsAt :: LowerEnv m e -> e Int64 -> m (LowerEnv m e)
      evalPreLetsAt baseEnv outIdx =
        foldM
          ( \acc (TopReduceLet vid (rhs :: RawExpr lbN lb)) ->
              withJanusType @lb @e $ do
                v <- evalExprE acc rhs
                pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
          )
          (baseEnv {leIxVars = IM.insert ixVarId outIdx (leIxVars baseEnv)})
          preLets
      withStackTiles ::
        LowerEnv m e ->
        [SKTileSource] ->
        ([(SKTileSource, e (Ptr Word8))] -> LowerEnv m e -> m ()) ->
        m ()
      withStackTiles envCur [] k = k [] envCur
      withStackTiles envCur (src@(SKTileSource tid _ (_ :: Proxy elemB) _ _ _ tElems) : rest) k =
        withJanusType @elemB @e $
          withPanelBuffer @elemB tElems $ \(buf :: e (Ptr elemB)) ->
            case someNatVal (fromIntegral tElems) of
              SomeNat pTE ->
                let envNext = envCur {leSTMTabs = IM.insert tid (SomeMTabPtr (SIxFin pTE) buf) (leSTMTabs envCur)}
                    rawBuf = withJanusType @Word8 @e (fromVoidPtr (toVoidPtr buf))
                 in withStackTiles envNext rest (\pairs eFin -> k ((src, rawBuf) : pairs) eFin)
      packStackTileOne :: e Int64 -> e Int64 -> (SKTileSource, e (Ptr Word8)) -> m ()
      packStackTileOne jBase tileLen (SKTileSource _ srcNode (_ :: Proxy elemB) _ baseOff width _, rawBuf) =
        withJanusType @elemB @e $ do
          let dstPtr :: e (Ptr elemB)
              dstPtr = fromVoidPtr (toVoidPtr rawBuf)
              srcPtr :: e (Ptr elemB)
              srcPtr = lookupNodePtr srcNode env
              wE = fromIntegral width :: e Int64
              totalEl = tileLen * wE
              srcBase = fromIntegral baseOff + jBase * wE
          rangeHintM (LoopHint Nothing True 1) 0 totalEl $ \k -> do
            v <- peekElemOff srcPtr (srcBase + k)
            pokeElemOff dstPtr v k
      packStackTiles :: [(SKTileSource, e (Ptr Word8))] -> e Int64 -> e Int64 -> m ()
      packStackTiles pairs jBase tileLen =
        forM_ pairs (packStackTileOne jBase tileLen)
      runGeneralMulti :: RawExpr mK redA -> Int -> e Int64 -> e Int64 -> m ()
      runGeneralMulti tiledK vTabId rLo rHi =
        withJanusType @redA @e $
          withJanusType @Int64 @e $
            withStackTiles env tileSources $ \tilePairs envTiled ->
              withPanelBuffer @redA (stripSz * nP) $ \(accStrip :: e (Ptr redA)) -> do
                let tileVPtr :: e (Ptr redA)
                    tileVPtr = case [fromVoidPtr (toVoidPtr rb) | (SKTileSource tid _ _ _ _ _ _, rb) <- tilePairs, tid == vTabId] of
                      (p : _) -> p
                      [] -> error "lowerSymbolicKernel2DGridCPU: missing RHS tile buffer"
                    stripSzE = fromIntegral stripSz :: e Int64
                    nStrips = (rHi - rLo + stripSzE - 1) `quotient` stripSzE
                    zVal = scalarZeroE (Proxy @redA)
                rangeM 0 nStrips $ \stIdx -> do
                  let iBase = rLo + stIdx * stripSzE
                      remI = rHi - iBase
                      stripLen = ifThenElse (remI `lt` stripSzE) remI stripSzE
                  rangeM 0 (stripLen * nPE) $ \k -> pokeElemOff accStrip zVal k
                  rangeM 0 (fromIntegral nTilesJ) $ \tIdx -> do
                    let jBase = tIdx * tileJE
                        remJ = nJE - jBase
                        tileLen = ifThenElse (remJ `lt` tileJE) remJ tileJE
                    packStackTiles tilePairs jBase tileLen
                    rangeM 0 stripLen $ \r -> do
                      let rowI = iBase + r
                      wEnvRow <- evalPreLetsAt envTiled (rowI * nPE)
                      accRefs <- replicateM nP (newRef zVal)
                      rangeM 0 tileLen $ \jj -> do
                        let envStep =
                              wEnvRow
                                { leIxVars =
                                    IM.insert localJVar jj
                                      (IM.insert redVar (jBase + jj) (leIxVars wEnvRow))
                                }
                        kVal <- evalExprE envStep tiledK
                        forM_ (zip [0 .. nP - 1] accRefs) $ \(pIdx, accR) -> do
                          vjp <- peekElemOff tileVPtr (jj * nPE + fromIntegral pIdx)
                          cur <- readRef accR
                          writeRef accR (scalarAddE cur (mulSc kVal vjp))
                      forM_ (zip [0 .. nP - 1] accRefs) $ \(pIdx, accR) -> do
                        addV <- readRef accR
                        let idxA = r * nPE + fromIntegral pIdx
                        prev <- peekElemOff accStrip idxA
                        pokeElemOff accStrip (scalarAddE prev addV) idxA
                  rangeM 0 stripLen $ \r -> do
                    let rowI = iBase + r
                    wEnvRow <- evalPreLetsAt env (rowI * nPE)
                    forM_ [0 .. nP - 1] $ \pIdx -> do
                      let outOrd = rowI * nPE + fromIntegral pIdx
                      fin <- peekElemOff accStrip (r * nPE + fromIntegral pIdx)
                      when isMan $ writeDigestElemE @redA wEnvRow dig fin outOrd
                      let envPost =
                            wEnvRow
                              { leIxVars = IM.insert ixVarId outOrd (leIxVars wEnvRow),
                                leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvRow)
                              }
                      _ <- evalClusterBindings envPost outOrd postBs
                      pure ()
      runSimdMulti ::
        forall v mK vIx.
        ( CmdParSIMDWorker m e,
          SIMDShape v redA,
          KnownNat v,
          Fractional (e redA),
          Floating (e (SIMDVector e v redA)),
          JanusTyped e (SIMDVector e v redA),
          ExpSIMDVec e v redA,
          ExpSIMDMask e v redA,
          ExpSIMDCmp e v redA,
          ExpSIMDArith e v redA,
          ExpSIMDFloat e v redA,
          ExpSIMDReduce e v redA,
          CmdSIMDMem m e v redA
        ) =>
        Proxy v ->
        RawExpr mK redA ->
        RawNode VoidS vIx redA ->
        Int ->
        e Int64 ->
        e Int64 ->
        m ()
      runSimdMulti pV rawK vNode vBaseOff rLo rHi =
        withJanusType @redA @e $
          withJanusType @Int64 @e $
            withPanelBuffer @redA (nP * tileJ) $ \(tileV :: e (Ptr redA)) ->
              withPanelBuffer @redA (stripSz * nP) $ \(accStrip :: e (Ptr redA)) -> do
                let vInt = fromIntegral (natVal pV) :: Int
                    vE0 = fromIntegral vInt :: e Int64
                    stripSzE = fromIntegral stripSz :: e Int64
                    nStrips = (rHi - rLo + stripSzE - 1) `quotient` stripSzE
                    vGlobalPtr = lookupNodePtr vNode env
                    zVal = scalarZeroE (Proxy @redA)
                    zVec = vzero @e @v @redA
                rangeM 0 nStrips $ \stIdx -> do
                  let iBase = rLo + stIdx * stripSzE
                      remI = rHi - iBase
                      stripLen = ifThenElse (remI `lt` stripSzE) remI stripSzE
                  rangeM 0 (stripLen * nPE) $ \k -> pokeElemOff accStrip zVal k
                  rangeM 0 (fromIntegral nTilesJ) $ \tIdx -> do
                    let jBase = tIdx * tileJE
                        remJ = nJE - jBase
                        tileLen = ifThenElse (remJ `lt` tileJE) remJ tileJE
                        nVec = tileLen `quotient` vE0
                        vecEnd = nVec * vE0
                    -- Transpose-pack B_j x P -> P x B_j in L1 for unit-stride SIMD loads!
                    rangeHintM (LoopHint Nothing True 1) 0 tileLen $ \jj -> do
                      let srcRow = fromIntegral vBaseOff + (jBase + jj) * nPE
                      forM_ [0 .. nP - 1] $ \pIdx -> do
                        vv <- peekElemOff vGlobalPtr (srcRow + fromIntegral pIdx)
                        pokeElemOff tileV vv (fromIntegral (pIdx * tileJ) + jj)
                    rangeM 0 stripLen $ \r -> do
                      let rowI = iBase + r
                      wEnvRow <- evalPreLetsAt env (rowI * nPE)
                      let redCB =
                            VecCallbacks
                              { vcEvalScalar = \bOrd ex -> evalExprE (wEnvRow {leIxVars = IM.insert redVar bOrd (leIxVars wEnvRow)}) ex,
                                vcEvalIx = \bOrd ix -> evalIxE (wEnvRow {leIxVars = IM.insert redVar bOrd (leIxVars wEnvRow)}) ix,
                                vcReadNode = \nd ord -> readNodeElemE wEnvRow nd ord,
                                vcLookupNodePtr = \nd -> lookupNodePtr nd wEnvRow,
                                vcLookupOutPtr = \d -> lookupDigestPtr d wEnvRow,
                                vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnvRow d) ord,
                                vcAligned16 = const False
                              }
                      vAccs <- replicateM nP (newRef zVec)
                      rangeHintM (LoopHint (Just 2) True 1) 0 nVec $ \q -> do
                        let jOff = q * vE0
                        -- Compute kernel K(i, j..j+V-1) ONCE across all P RHS vectors!
                        kVec <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB (jBase + jOff) rawK
                        forM_ (zip [0 .. nP - 1] vAccs) $ \(pIdx, accR) -> do
                          vVec <- vload (ptrIndex tileV (fromIntegral (pIdx * tileJ) + jOff))
                          cur <- readRef accR
                          writeRef accR (vadd cur (vmul kVec vVec))
                      sAccs <- forM vAccs (\accR -> readRef accR >>= newRef . vreduceAdd)
                      rangeM vecEnd tileLen $ \jj -> do
                        kVal <- evalExprE (wEnvRow {leIxVars = IM.insert redVar (jBase + jj) (leIxVars wEnvRow)}) rawK
                        forM_ (zip [0 .. nP - 1] sAccs) $ \(pIdx, sR) -> do
                          vVal <- peekElemOff tileV (fromIntegral (pIdx * tileJ) + jj)
                          cur <- readRef sR
                          writeRef sR (scalarAddE cur (mulSc kVal vVal))
                      forM_ (zip [0 .. nP - 1] sAccs) $ \(pIdx, sR) -> do
                        addV <- readRef sR
                        let idxA = r * nPE + fromIntegral pIdx
                        prev <- peekElemOff accStrip idxA
                        pokeElemOff accStrip (scalarAddE prev addV) idxA
                  rangeM 0 stripLen $ \r -> do
                    let rowI = iBase + r
                    wEnvRow <- evalPreLetsAt env (rowI * nPE)
                    forM_ [0 .. nP - 1] $ \pIdx -> do
                      let outOrd = rowI * nPE + fromIntegral pIdx
                      fin <- peekElemOff accStrip (r * nPE + fromIntegral pIdx)
                      when isMan $ writeDigestElemE @redA wEnvRow dig fin outOrd
                      let envPost =
                            wEnvRow
                              { leIxVars = IM.insert ixVarId outOrd (leIxVars wEnvRow),
                                leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvRow)
                              }
                      _ <- evalClusterBindings envPost outOrd postBs
                      pure ()
      runGeneralSingle :: e Int64 -> e Int64 -> m ()
      runGeneralSingle rLo rHi =
        case lowerMonoidSpec redMon of
          LoweredMonoid (_ :: Proxy redAcc) emptyM injectM combineM finalizeM ->
            withJanusType @redA @e $
              withJanusType @redAcc @e $
                withJanusType @Int64 @e $
                  withStackTiles env tileSources $ \tilePairs envTiled ->
                    withPanelBuffer @redAcc stripSz $ \(accStrip :: e (Ptr redAcc)) -> do
                      let stripSzE = fromIntegral stripSz :: e Int64
                          nStrips = (rHi - rLo + stripSzE - 1) `quotient` stripSzE
                      rangeM 0 nStrips $ \stIdx -> do
                        let iBase = rLo + stIdx * stripSzE
                            remI = rHi - iBase
                            stripLen = ifThenElse (remI `lt` stripSzE) remI stripSzE
                        rangeM 0 stripLen $ \r -> do
                          e0 <- emptyM dEnv
                          pokeElemOff accStrip e0 r
                        rangeM 0 (fromIntegral nTilesJ) $ \tIdx -> do
                          let jBase = tIdx * tileJE
                              remJ = nJE - jBase
                              tileLen = ifThenElse (remJ `lt` tileJE) remJ tileJE
                          packStackTiles tilePairs jBase tileLen
                          rangeM 0 stripLen $ \r -> do
                            let rowI = iBase + r
                            wEnvRow <- evalPreLetsAt envTiled rowI
                            accRef <- peekElemOff accStrip r >>= newRef
                            rangeM 0 tileLen $ \jj -> do
                              let envStep =
                                    wEnvRow
                                      { leIxVars =
                                          IM.insert localJVar jj
                                            (IM.insert redVar (jBase + jj) (leIxVars wEnvRow))
                                      }
                              val <- evalExprE envStep tiledBody
                              cur <- readRef accRef
                              inj <- injectM dEnv val
                              nxt <- combineM dEnv cur inj
                              writeRef accRef nxt
                            readRef accRef >>= \finA -> pokeElemOff accStrip finA r
                        rangeM 0 stripLen $ \r -> do
                          let rowI = iBase + r
                          wEnvRow <- evalPreLetsAt env rowI
                          fin <- peekElemOff accStrip r >>= finalizeM dEnv
                          when isMan $ writeDigestElemE @redA wEnvRow dig fin rowI
                          let envPost = wEnvRow {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvRow)}
                          _ <- evalClusterBindings envPost rowI postBs
                          pure ()
      dispatchRange rLo rHi =
        case mMulti of
          Just (SKMultiRHS _ tiledK rawK mKSimd vNode vBaseOff vTabId) ->
            let simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
                trySimd = case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, mKSimd) of
                  (HasCPUSIMD _, True, Just kRvp) | rvpFlat kRvp ->
                    case (eqT @redA @Double, eqT @redA @Float) of
                      (Just Refl, _) ->
                        let vw = max 1 (simdBytes `div` 8)
                         in if vw >= 8 && tileJ >= 8
                              then Just (runSimdMulti (Proxy @8) rawK vNode vBaseOff rLo rHi)
                              else
                                if vw >= 4 && tileJ >= 4
                                  then Just (runSimdMulti (Proxy @4) rawK vNode vBaseOff rLo rHi)
                                  else
                                    if vw >= 2 && tileJ >= 2
                                      then Just (runSimdMulti (Proxy @2) rawK vNode vBaseOff rLo rHi)
                                      else Nothing
                      (_, Just Refl) ->
                        let vw = max 1 (simdBytes `div` 4)
                         in if vw >= 16 && tileJ >= 16
                              then Just (runSimdMulti (Proxy @16) rawK vNode vBaseOff rLo rHi)
                              else
                                if vw >= 8 && tileJ >= 8
                                  then Just (runSimdMulti (Proxy @8) rawK vNode vBaseOff rLo rHi)
                                  else
                                    if vw >= 4 && tileJ >= 4
                                      then Just (runSimdMulti (Proxy @4) rawK vNode vBaseOff rLo rHi)
                                      else Nothing
                      _ -> Nothing
                  _ -> Nothing
             in case trySimd of
                  Just act -> act
                  Nothing -> runGeneralMulti tiledK vTabId rLo rHi
          Nothing -> runGeneralSingle rLo rHi
   in if shouldPar
        then gridRangeNoSync gctx 0 (fromIntegral nI) dispatchRange
        else gridLeadOnlyNoSync gctx (dispatchRange 0 (fromIntegral nI))

-- | Execute lower-dimensional, provably injective 'SomeSparsePatch' updates
-- immediately after the dense loop of a 'ClusterFor' or 'ClusterContract'.
--
-- Inserts a 'gridSyncIfMulti' barrier before the first patch (so all threads
-- finish writing the dense buffer first) and between patches targeting the
-- same digest if either runs in parallel. Individual patches are provably
-- injective over @[0, spParamElems)@, so ZERO atomics are needed.
{-# INLINABLE lowerSparsePatchesGridCPU #-}
lowerSparsePatchesGridCPU ::
  forall m e.
  ( CmdJanus m e,
    CmdStackArray m e,
    ExpPair e,
    ExpSpecialMath e Float,
    ExpSpecialMath e Double
  ) =>
  CPUGridCtx m e ->
  CompileConfig ->
  LowerEnv m e ->
  [SomeSparsePatch] ->
  m ()
lowerSparsePatchesGridCPU _ _ _ [] = pure ()
lowerSparsePatchesGridCPU gctx cfg env patches = do
  gridSyncIfMulti gctx
  go Nothing patches
  where
    parThresh = ccParallelThreshold cfg
    go _ [] = pure ()
    go mPrev (SomeSparsePatch {spTargetDigest = dig, spParamElems = pElems, spParamVar = pVar, spTargetIx = tIx, spGuard = mGuard, spMode = mode, spValExpr = (valE :: RawExpr lP a)} : rest)
      | pElems <= 0 = go mPrev rest
      | otherwise = do
          let dCanon = resolveEnvAlias (leAliases env) dig
              shouldPar = ccUseParallel cfg && pElems >= parThresh
          case mPrev of
            Just (prevD, prevPar) | prevD == dCanon && (prevPar || shouldPar) -> gridSyncIfMulti gctx
            _ -> pure ()
          let pVarId = nameId pVar
              (hScs, valE') = hoistExprInvariantScalars (Set.singleton dig) pVarId pElems valE
              runRange lo hi = withJanusType @a @e $ do
                envHoist <- evalHoistedLetsCPU hScs env
                let !fIx = compileIx1 envHoist pVarId tIx
                    !fVal = compileExpr1 envHoist pVarId valE'
                    applyOne pOrd = do
                      dstOrd <- fIx pOrd
                      v <- fVal pOrd
                      case mode of
                        PatchAssign -> writeDigestElemE @a envHoist dig v dstOrd
                        PatchAddAssign -> do
                          old <- readDigestElemE @a envHoist dig dstOrd
                          writeDigestElemE @a envHoist dig (scalarAddE old v) dstOrd
                case mGuard of
                  Nothing ->
                    rangeHintM (LoopHint Nothing True 1) lo hi applyOne
                  Just gE -> do
                    let !fGuard = compileExpr1 envHoist pVarId gE
                    rangeHintM (LoopHint Nothing True 1) lo hi $ \pOrd -> do
                      ok <- fGuard pOrd
                      whenM_ ok (applyOne pOrd)
          if shouldPar
            then gridRangeNoSync gctx 0 (fromIntegral pElems) runRange
            else gridLeadOnlyNoSync gctx (runRange 0 (fromIntegral pElems))
          go (Just (dCanon, shouldPar)) rest

execClusterGridCPU simdDict gctx cfg mClSched mTreeOverride extraBaseOff env = \case
  ClusterFor cid cfSh nElems (ixVar :: Name IxR l) bindings cfPatches cfCse ->
    let dEnv = leDimEnv env
        ixVarId = nameId ixVar
        mCpuSched = case mClSched of
          Just (ClusterScheduleCPU cs) -> Just cs
          _ -> Nothing
        hasCustomLay dig = isJust (digestLayoutInfo env dig)
        layoutCap dig = layoutVecCapOf (digestLayoutInfo env dig)
        writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
        sNodes = collectBindingsScalarNodes writtenDigs bindings
        (hRedsAll, bindings1All) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVarId) nElems bindings
        hasCoopHoistAll = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 1024) hRedsAll
        shouldParFor = cpuShouldParFor cfg nElems (estClusterBindingsWork dEnv bindings1All)
        lowerScalarFor =
          let unrollF = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just u; [] -> Nothing of
                Just u | u > 1 -> Just (min 4 u)
                _ -> Nothing
              hint = LoopHint {lhUnroll = unrollF, lhIvdep = True, lhStep = 1}
              evalRangeScalar envBase bs lo hi =
                case simdDict of
                  HasCPUSIMD CPUFastIO
                    | Just act <- tryRunFastClusterBindingsRangeIO envBase ixVarId bs (runIdentity lo) (runIdentity hi) 1 -> act
                  _ ->
                    let !fBs = compileClusterBindings envBase (IM.singleton ixVarId id) IM.empty id bs
                     in rangeHintM hint lo hi fBs
              envIx0 = if nElems == 1 then env {leIxVars = IM.insert ixVarId 0 (leIxVars env)} else env
           in if not hasCoopHoistAll && not shouldParFor
                then gridLeadOnlyNoSync gctx $ do
                  envPre <- preloadScalarNodes sNodes envIx0
                  envHoist0 <- evalHoistedReducesGridCPU simdDict gctx cfg mCpuSched hRedsAll envPre
                  let shouldPeel0 = nElems >= 2 && bindingsTestIxZero ixVarId bindings1All
                  if shouldPeel0
                    then do
                      let bs0 = peelIxZeroBindings ixVarId True bindings1All
                          bs1Raw = peelIxZeroBindings ixVarId False bindings1All
                          (hSc1, bs1) = hoistBindingsInvariantScalars writtenDigs ixVarId (nElems - 1) bs1Raw
                      _ <- evalClusterBindings (envHoist0 {leIxVars = IM.insert ixVarId 0 (leIxVars envHoist0)}) 0 bs0
                      envHoist1 <- evalHoistedLetsCPU hSc1 envHoist0
                      evalRangeScalar envHoist1 bs1 1 (fromIntegral nElems)
                    else do
                      let (hScs, bindings') = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVarId) nElems bindings1All
                      envHoist <- evalHoistedLetsCPU hScs envHoist0
                      evalRangeScalar envHoist bindings' 0 (fromIntegral nElems)
                else do
                  envPre <- preloadScalarNodes sNodes envIx0
                  envHoist0 <- evalHoistedReducesGridCPU simdDict gctx cfg mCpuSched hRedsAll envPre
                  let shouldPeel0 = nElems >= 2 && bindingsTestIxZero ixVarId bindings1All && cgcMaxThreads gctx <= 1
                  if shouldPeel0
                    then do
                      let bs0 = peelIxZeroBindings ixVarId True bindings1All
                          bs1Raw = peelIxZeroBindings ixVarId False bindings1All
                          (hSc1, bs1) = hoistBindingsInvariantScalars writtenDigs ixVarId (nElems - 1) bs1Raw
                      _ <- evalClusterBindings (envHoist0 {leIxVars = IM.insert ixVarId 0 (leIxVars envHoist0)}) 0 bs0
                      envHoist1 <- evalHoistedLetsCPU hSc1 envHoist0
                      evalRangeScalar envHoist1 bs1 1 (fromIntegral nElems)
                    else do
                      let (hScs, bindings') = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVarId) nElems bindings1All
                      envHoist <- evalHoistedLetsCPU hScs envHoist0
                      if not shouldParFor
                        then gridLeadOnlyNoSync gctx (evalRangeScalar envHoist bindings' 0 (fromIntegral nElems))
                        else gridRangeNoSync gctx 0 (fromIntegral nElems) $ \lo hi ->
                          evalRangeScalar envHoist bindings' lo hi
        lowerVecFor ::
          forall v a.
          ( CmdParSIMDWorker m e,
            SIMDShape v a,
            KnownNat v,
            TensorScalar a,
            Floating (e (SIMDVector e v a)),
            JanusTyped e (SIMDVector e v a),
            ExpSIMDVec e v a,
            ExpSIMDMask e v a,
            ExpSIMDCmp e v a,
            ExpSIMDArith e v a,
            ExpSIMDFloat e v a,
            CmdSIMDMem m e v a
          ) =>
          Proxy v ->
          Proxy a ->
          VecPlan ->
          LowerEnv m e ->
          [SomeClusterBinding l] ->
          (LowerEnv m e -> e Int64 -> m ()) ->
          m ()
        lowerVecFor pV _ vp vecEnv vecBs emitStep =
          let vInt = fromIntegral (natVal pV) :: Int
              vE = fromIntegral vInt :: e Int64
              allowUnroll = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just (min 4 u); [] -> Nothing of
                Just u | u > 1 -> Just u
                _ -> Just 2
              vHint = LoopHint {lhUnroll = allowUnroll, lhIvdep = True, lhStep = 1}
              runFlatSlice vecEnvPre lo hi = do
                let len = hi - lo
                    nVec = len `quotient` vE
                    vecEnd = lo + nVec * vE
                rangeHintM vHint 0 nVec $ \q ->
                  emitStep vecEnvPre (lo + q * vE)
                rangeM vecEnd hi $ \i -> do
                  let env' = vecEnvPre {leIxVars = IM.insert ixVarId i (leIxVars vecEnvPre)}
                  _ <- evalClusterBindings env' i vecBs
                  pure ()
              runRowSlice vecEnvPre nInner nVecRow vecEndRow rLo rHi =
                rangeM rLo rHi $ \row -> do
                  let rowBase = row * fromIntegral nInner
                  rangeHintM vHint 0 (fromIntegral nVecRow) $ \q ->
                    emitStep vecEnvPre (rowBase + q * vE)
                  when (vecEndRow < nInner) $
                    rangeM (fromIntegral vecEndRow) (fromIntegral nInner) $ \c -> do
                      let idx = rowBase + c
                          wEnv' = vecEnvPre {leIxVars = IM.insert ixVarId idx (leIxVars vecEnvPre)}
                      _ <- evalClusterBindings wEnv' idx vecBs
                      pure ()
           in if vpFlat vp
                then
                  if not shouldParFor
                    then gridLeadOnlyNoSync gctx $ do
                      vecEnvPre <- preloadScalarNodes sNodes vecEnv
                      runFlatSlice vecEnvPre 0 (fromIntegral nElems)
                    else do
                      -- Canonical flat [lo, hi) partition matches scalar ClusterFor so
                      -- same-N producer -> consumer chains stay zero-barrier!
                      vecEnvPre <- preloadScalarNodes sNodes vecEnv
                      gridRangeNoSync gctx 0 (fromIntegral nElems) (runFlatSlice vecEnvPre)
                else
                  let nOuter = vpOuterDim vp
                      nInner = vpInnerDim vp
                      nVecRow = nInner `div` vInt
                      vecEndRow = nVecRow * vInt
                   in if not shouldParFor
                        then gridLeadOnlyNoSync gctx $ do
                          vecEnvPre <- preloadScalarNodes sNodes vecEnv
                          runRowSlice vecEnvPre nInner nVecRow vecEndRow 0 (fromIntegral nOuter)
                        else do
                          vecEnvPre <- preloadScalarNodes sNodes vecEnv
                          gridRangeNoSync gctx 0 (fromIntegral nOuter) (runRowSlice vecEnvPre nInner nVecRow vecEndRow)
        mkVecCB :: LowerEnv m e -> VecCallbacks m e
        mkVecCB wEnv =
          VecCallbacks
            { vcEvalScalar = \baseOrd ex -> evalExprE (wEnv {leIxVars = IM.insert ixVarId baseOrd (leIxVars wEnv)}) ex,
              vcEvalIx = \baseOrd ix -> evalIxE (wEnv {leIxVars = IM.insert ixVarId baseOrd (leIxVars wEnv)}) ix,
              vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
              vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
              vcLookupOutPtr = \d -> lookupDigestPtr d wEnv,
              vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnv d) ord,
              vcAligned16 = const False
            }
        tryConstLUTCluster :: Maybe (m ())
        tryConstLUTCluster
          | nElems >= 1,
            nElems <= 64,
            not (null bindings),
            all (\(SomeClusterBinding _ _ isM _ _ _) -> isM) bindings,
            nElems <= 16 || any (\(SomeClusterBinding _ _ _ _ _ ex) -> exprHasBranch ex) bindings =
              fmap (gridLeadOnlyNoSync gctx . sequence_) $
                mapM
                  ( \(SomeClusterBinding dig _ _ _ _ (ex :: RawExpr l cA)) ->
                      case tryEvalConstSmallTable dEnv ixVarId nElems ex of
                        Nothing -> Nothing
                        Just vals ->
                          Just $
                            forM_ (zip [0 :: Int ..] vals) $ \(k, val) ->
                              writeDigestElemE @cA env dig (evalLitE @e val) (fromIntegral k)
                  )
                  bindings
          | otherwise = Nothing
     in (\def -> maybe def id tryConstLUTCluster >> unless (null cfPatches) (lowerSparsePatchesGridCPU gctx cfg env cfPatches)) $
          case (ccEnableTiling cfg, matchTiledPermuteND dEnv hasCustomLay cfSh ixVarId bindings) of
            (True, Just (TiledPermuteNDMatch bDim rows cols srcVar (srcExpr :: RawExpr tpL elemA) dig0 sVar0 man0 postBs)) ->
              withEnvLocalArgs env $ \envArgs rebuildEnv ->
                withJanusType @Word8 @e $
                  let dummyPtr :: e (Ptr elemA)
                      dummyPtr = withJanusType @elemA @e (fromVoidPtr (toVoidPtr (leScratch env)))
                      inSrc =
                        BLISInputVirtual $ \wEnvArgs srcIdx ->
                          let wEnv = rebuildEnv wEnvArgs
                           in evalExprE (wEnv {leIxVars = IM.insert srcVar srcIdx (leIxVars wEnv)}) srcExpr
                      outDst =
                        BLISOutputEpilogue $ \wEnvArgs dstIdx val -> do
                          let wEnv = rebuildEnv wEnvArgs
                          when man0 $ writeDigestElemE @elemA wEnv dig0 val dstIdx
                          let wEnv1 =
                                wEnv
                                  { leIxVars = IM.insert ixVarId dstIdx (leIxVars wEnv),
                                    leScalarVars = IM.insert sVar0 (SomeExp val) (leScalarVars wEnv)
                                  }
                          _ <- evalClusterBindings wEnv1 dstIdx postBs
                          pure ()
                      tileSz = case mCpuSched >>= \cs -> case cmsTileL1 cs of (t : _) | t >= 4 -> Just (min 64 t); _ -> Nothing of
                        Just t -> t
                        Nothing -> 16
                      trav = maybe TravRowMajor cmsTileTraversal mCpuSched
                      shouldParPerm = ccUseParallel cfg && nElems >= ccParallelThreshold cfg
                   in if shouldParPerm
                        then
                          lowerTiledTransposeBatchedCPUWithIODispatch @elemA
                            (cgcBLIS gctx)
                            (cgcMaxThreads gctx > 1 || bdMaxWorkers (cgcBLIS gctx) > 1)
                            (ccParallelThreshold cfg)
                            (cpuNumCores (ccHardwareProfile cfg))
                            trav
                            mCpuSched
                            tileSz
                            bDim
                            rows
                            cols
                            envArgs
                            inSrc
                            outDst
                            dummyPtr
                            dummyPtr
                        else
                          gridLeadOnlyNoSync gctx $
                            lowerTiledTransposeBatchedCPUWithIODispatch @elemA
                              (forkJoinBLISDispatch 1)
                              False
                              (ccParallelThreshold cfg)
                              1
                              trav
                              mCpuSched
                              tileSz
                              bDim
                              rows
                              cols
                              envArgs
                              inSrc
                              outDst
                              dummyPtr
                              dummyPtr
            _ ->
              case analyzeOuterUnswitch dEnv hasCustomLay cfSh ixVarId bindings of
                Just (OuterUnswitchPlan _ innerSh innerN (chanList :: [[SomeClusterBinding lChan]])) ->
                  case dExtFromVoid @lChan of
                    Ext ->
                      let chanIxVar :: Name IxR lChan
                          chanIxVar = unsafeNameInScope ixVarId
                       in withJanusType @Word8 @e $
                            forM_ (zip [0 :: Int ..] chanList) $ \(cIdx, chanBs) ->
                              let shiftBind (seen, eAcc) (SomeClusterBinding dig _ True _ _ (_ :: RawExpr l bA)) =
                                    let dCanon = resolveEnvAlias (leAliases eAcc) dig
                                     in if Set.member dCanon seen
                                          then (seen, eAcc)
                                          else
                                            let byteOff = fromIntegral (cIdx * innerN * sizeOf (undefined :: bA))
                                                baseByteP :: e (Ptr Word8)
                                                baseByteP = fromVoidPtr (toVoidPtr (lookupDigestPtr @bA dig eAcc))
                                                shiftedP = ptrAdd baseByteP byteOff
                                                eNext =
                                                  if dCanon == leRootDigest eAcc
                                                    then eAcc {leRootOut = shiftedP}
                                                    else eAcc {leExtraOuts = Map.insert dCanon shiftedP (leExtraOuts eAcc)}
                                             in (Set.insert dCanon seen, eNext)
                                  shiftBind st _ = st
                                  (_, envChan) = foldl' shiftBind (Set.empty, env) bindings
                               in execClusterGridCPU simdDict gctx cfg Nothing mTreeOverride extraBaseOff envChan (ClusterFor cid innerSh innerN chanIxVar chanBs [] cfCse)
                Nothing ->
                  case (ccEnableTiling cfg, matchStencil1D dEnv hasCustomLay cfSh nElems ixVarId bindings) of
                    (True, Just (Stencil1DMatch outN inN _ pad haloSpan (srcNode :: RawNode stN sIx stA) localVar haloTabId haloBs)) ->
                      let tileSz0 = case mCpuSched >>= \cs -> case cmsTileL1 cs of (t : _) | t >= 16 -> Just (min 256 t); _ -> Nothing of
                            Just t -> t
                            Nothing -> 128
                          tileSz = min outN tileSz0
                          nTiles = (outN + tileSz - 1) `div` tileSz
                          runStencilRange tLo tHi =
                            withJanusType @stA @e $
                              withJanusType @Int64 @e $
                                withPanelBuffer @stA (tileSz + haloSpan) $ \haloBuf -> do
                                  let srcPtr = lookupNodePtr srcNode env
                                      tE = fromIntegral tileSz :: e Int64
                                      outNE = fromIntegral outN :: e Int64
                                      inNE = fromIntegral inN :: e Int64
                                      padE = fromIntegral pad :: e Int64
                                      haloE = fromIntegral haloSpan :: e Int64
                                      zeroA = scalarZeroE (Proxy @stA)
                                      envHalo = env {leSTMTabs = IM.insert haloTabId (SomeMTabPtr (rawNodeShape srcNode) haloBuf) (leSTMTabs env)}
                                  rangeM tLo tHi $ \tIdx -> do
                                    let tileStart = tIdx * tE
                                        remOut = outNE - tileStart
                                        curT = ifThenElse (tE `lt` remOut) tE remOut
                                        haloLen = curT + haloE
                                    rangeHintM (LoopHint (Just 4) True 1) 0 haloLen $ \h -> do
                                      let srcPos = tileStart - padE + h
                                      ifThenElseM_
                                        ((srcPos `ge` 0) `land` (srcPos `lt` inNE))
                                        (peekElemOff srcPtr srcPos >>= \v -> pokeElemOff haloBuf v h)
                                        (pokeElemOff haloBuf zeroA h)
                                    rangeHintM (LoopHint (Just 2) True 1) 0 curT $ \loc -> do
                                      let gIdx = tileStart + loc
                                          env' = envHalo {leIxVars = IM.insert ixVarId gIdx (IM.insert localVar loc (leIxVars envHalo))}
                                      _ <- evalClusterBindings env' gIdx haloBs
                                      pure ()
                       in if shouldParFor
                            then gridRangeNoSync gctx 0 (fromIntegral nTiles) runStencilRange
                            else gridLeadOnlyNoSync gctx (runStencilRange 0 (fromIntegral nTiles))
                    _ ->
                      (\defTop ->
                        case matchSymbolicKernel2D dEnv layoutCap cfSh nElems ixVarId bindings of
                          Just sk@(SymbolicKernel2DMatch {skMultiRHS = mMR, skSimdVecPlan = mVP, skSimdOp = mOp})
                            | isJust mMR
                                || isNothing mVP
                                || isNothing mOp
                                || not (ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE) ->
                                lowerSymbolicKernel2DGridCPU simdDict gctx cfg env ixVarId sk
                          _ -> defTop
                      ) $
                      case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, matchTopReduce dEnv layoutCap bindings) of
                        (HasCPUSIMD _, True, Just (TopReduceMatch preLets redMon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs (Just opTag) (Just rvp)))
                          | not (nElems == 1 && bindingsHaveBigReduce dEnv 16 postBs) ->
                              let evalPreLets :: LowerEnv m e -> m (LowerEnv m e)
                                  evalPreLets =
                                    foldM
                                      ( \acc (TopReduceLet vid (rhs :: RawExpr lbN lb)) ->
                                          withJanusType @lb @e $ do
                                            v <- evalExprE acc rhs
                                            pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
                                      )
                                      `flip` preLets
                                  simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
                                  vwFor elemB =
                                    let hwDef = max 1 (simdBytes `div` elemB)
                                     in case mCpuSched of
                                          Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
                                          _ -> hwDef
                                  vSimdEmpty :: forall e0 v. (ExpSIMDArith e0 v redA, Fractional (e0 redA)) => e0 (SIMDVector e0 v redA)
                                  vSimdEmpty = case opTag of
                                    SimdRedAdd -> vzero
                                    SimdRedMax -> vsplat (negate (1 / 0))
                                    SimdRedMin -> vsplat (1 / 0)
                                  vSimdCombine :: forall e0 v. (ExpSIMDArith e0 v redA) => e0 (SIMDVector e0 v redA) -> e0 (SIMDVector e0 v redA) -> e0 (SIMDVector e0 v redA)
                                  vSimdCombine = case opTag of
                                    SimdRedAdd -> vadd
                                    SimdRedMax -> vmax
                                    SimdRedMin -> vmin
                                  vSimdReduce :: forall e0 v. (ExpSIMDReduce e0 v redA) => e0 (SIMDVector e0 v redA) -> e0 redA
                                  vSimdReduce = case opTag of
                                    SimdRedAdd -> vreduceAdd
                                    SimdRedMax -> vreduceMax
                                    SimdRedMin -> vreduceMin
                                  runSimdReduce ::
                                    forall v.
                                    ( CmdParSIMDWorker m e,
                                      SIMDShape v redA,
                                      KnownNat v,
                                      Fractional (e redA),
                                      Floating (e (SIMDVector e v redA)),
                                      JanusTyped e (SIMDVector e v redA),
                                      ExpSIMDVec e v redA,
                                      ExpSIMDMask e v redA,
                                      ExpSIMDCmp e v redA,
                                      ExpSIMDArith e v redA,
                                      ExpSIMDFloat e v redA,
                                      ExpSIMDReduce e v redA,
                                      CmdSIMDMem m e v redA
                                    ) =>
                                    Proxy v ->
                                    m ()
                                  runSimdReduce pV =
                                    case lowerMonoidSpec redMon of
                                      LoweredMonoid (_ :: Proxy redAcc) emptyM injectM combineM finalizeM ->
                                        let vInt = fromIntegral (natVal pV) :: Int
                                            vE0 = fromIntegral vInt :: e Int64
                                            reduceSlice :: LowerEnv m e -> e Int64 -> e Int64 -> m (e redAcc)
                                            reduceSlice wEnv lo hi =
                                              withJanusType @redA @e $
                                                withJanusType @redAcc @e $
                                                  withJanusType @Int64 @e $ do
                                                    let redCB =
                                                          VecCallbacks
                                                            { vcEvalScalar = \bOrd ex -> evalExprE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ex,
                                                              vcEvalIx = \bOrd ix -> evalIxE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ix,
                                                              vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
                                                              vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
                                                              vcLookupOutPtr = \d -> lookupDigestPtr d wEnv,
                                                              vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnv d) ord,
                                                              vcAligned16 = const False
                                                            }
                                                        emptyV = vSimdEmpty @e @v
                                                    if rvpFlat rvp
                                                      then do
                                                        let len = hi - lo
                                                            nVec = len `quotient` vE0
                                                            nVec4 = nVec `quotient` 4
                                                            v4End = nVec4 * 4
                                                            vecEnd = lo + nVec * vE0
                                                        a0 <- newRef emptyV
                                                        a1 <- newRef emptyV
                                                        a2 <- newRef emptyV
                                                        a3 <- newRef emptyV
                                                        rangeHintM (LoopHint (Just 2) True 1) 0 nVec4 $ \q -> do
                                                          let base = lo + q * 4 * vE0
                                                          v0 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB base body
                                                          v1 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB (base + vE0) body
                                                          v2 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB (base + 2 * vE0) body
                                                          v3 <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB (base + 3 * vE0) body
                                                          readRef a0 >>= \c -> writeRef a0 (vSimdCombine c v0)
                                                          readRef a1 >>= \c -> writeRef a1 (vSimdCombine c v1)
                                                          readRef a2 >>= \c -> writeRef a2 (vSimdCombine c v2)
                                                          readRef a3 >>= \c -> writeRef a3 (vSimdCombine c v3)
                                                        c0 <- readRef a0
                                                        c1 <- readRef a1
                                                        c2 <- readRef a2
                                                        c3 <- readRef a3
                                                        combRef <- newRef (vSimdCombine (vSimdCombine c0 c1) (vSimdCombine c2 c3))
                                                        rangeM v4End nVec $ \q -> do
                                                          vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True redVar redCB (lo + q * vE0) body
                                                          readRef combRef >>= \c -> writeRef combRef (vSimdCombine c vq)
                                                        vFin <- readRef combRef
                                                        sAccRef <- injectM dEnv (vSimdReduce vFin) >>= newRef
                                                        rangeM vecEnd hi $ \k -> do
                                                          val <- evalExprE (wEnv {leIxVars = IM.insert redVar k (leIxVars wEnv)}) body
                                                          cur <- readRef sAccRef
                                                          inj <- injectM dEnv val
                                                          nxt <- combineM dEnv cur inj
                                                          writeRef sAccRef nxt
                                                        readRef sAccRef
                                                      else do
                                                        let innerN = rvpInnerDim rvp
                                                            nVecRow = innerN `div` vInt
                                                            vecEndRow = nVecRow * vInt
                                                            innerNE = fromIntegral innerN :: e Int64
                                                        vRef <- newRef emptyV
                                                        sAccRef <- emptyM dEnv >>= newRef
                                                        rangeM lo hi $ \row -> do
                                                          let rowBase = row * innerNE
                                                          rangeHintM (LoopHint (Just 2) True 1) 0 (fromIntegral nVecRow) $ \q -> do
                                                            vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True False redVar redCB (rowBase + q * vE0) body
                                                            readRef vRef >>= \c -> writeRef vRef (vSimdCombine c vq)
                                                          when (vecEndRow < innerN) $
                                                            rangeM (fromIntegral vecEndRow) innerNE $ \c -> do
                                                              val <- evalExprE (wEnv {leIxVars = IM.insert redVar (rowBase + c) (leIxVars wEnv)}) body
                                                              cur <- readRef sAccRef
                                                              inj <- injectM dEnv val
                                                              nxt <- combineM dEnv cur inj
                                                              writeRef sAccRef nxt
                                                        vFin <- readRef vRef
                                                        vInj <- injectM dEnv (vSimdReduce vFin)
                                                        sCur <- readRef sAccRef
                                                        combineM dEnv vInj sCur
                                            parDim = if rvpFlat rvp then redDim else rvpOuterDim rvp
                                         in if nElems == 1 && redDim >= 1024 && parDim >= 2 && ccUseParallel cfg && cgcMaxThreads gctx > 1 && fmap cmsParallelAxes mCpuSched /= Just []
                                              then withJanusType @redA @e $
                                                withJanusType @redAcc @e $ do
                                                  envPreL <- evalPreLets (env {leIxVars = IM.insert ixVarId 0 (leIxVars env)})
                                                  fin <- coopGridReduceMonoid gctx dEnv redMon (emptyM dEnv) (combineM dEnv) (finalizeM dEnv) parDim (reduceSlice envPreL)
                                                  gridLeadOnlyNoSync gctx $ do
                                                    when isMan $ writeDigestElemE @redA envPreL dig fin 0
                                                    let envPost = envPreL {leIxVars = IM.insert ixVarId 0 (leIxVars envPreL), leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envPreL)}
                                                    _ <- evalClusterBindings envPost 0 postBs
                                                    pure ()
                                              else
                                                if nElems == 1
                                                  then gridLeadOnlyNoSync gctx $ do
                                                    envOut <- evalPreLets (env {leIxVars = IM.insert ixVarId 0 (leIxVars env)})
                                                    fin <- reduceSlice envOut 0 (fromIntegral parDim) >>= finalizeM dEnv
                                                    when isMan $ writeDigestElemE @redA envOut dig fin 0
                                                    let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                                                    _ <- evalClusterBindings envPost 0 postBs
                                                    pure ()
                                                  else
                                                    let runOutRange lo hi =
                                                          rangeM lo hi $ \outI -> do
                                                            wEnvOut <- evalPreLets (env {leIxVars = IM.insert ixVarId outI (leIxVars env)})
                                                            fin <- reduceSlice wEnvOut 0 (fromIntegral parDim) >>= finalizeM dEnv
                                                            when isMan $ writeDigestElemE @redA wEnvOut dig fin outI
                                                            let wEnvPost = wEnvOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvOut)}
                                                            _ <- evalClusterBindings wEnvPost outI postBs
                                                            pure ()
                                                     in if cpuShouldParFor cfg nElems (redDim * 2)
                                                          then gridRangeNoSync gctx 0 (fromIntegral nElems) runOutRange
                                                          else gridLeadOnlyNoSync gctx (runOutRange 0 (fromIntegral nElems))
                               in case (opTag, eqT @redA @Float, eqT @redA @Double) of
                                    (_, Just Refl, _) ->
                                      let vw = vwFor 4
                                          lim = rvpInnerDim rvp
                                       in if vw >= 16 && lim >= 16 then runSimdReduce (Proxy @16) else if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) else runSimdReduce (Proxy @4)
                                    (_, _, Just Refl) ->
                                      let vw = vwFor 8
                                          lim = rvpInnerDim rvp
                                       in if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) else if vw >= 4 && lim >= 4 then runSimdReduce (Proxy @4) else runSimdReduce (Proxy @2)
                                    _ -> lowerScalarFor
                        _ ->
                          let (hScVec, bindingsVec) = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVarId) nElems bindings
                           in case (simdDict, ccEnableSIMD cfg, analyzeClusterForVec dEnv layoutCap cfSh nElems ixVarId bindingsVec) of
                                (HasCPUSIMD _, True, Just vp) ->
                                  let allowFMA = ccPrecisionPolicy cfg /= PrecisionIEEE
                                      simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
                                      vwFor elemB =
                                        let hwDef = max 1 (simdBytes `div` elemB)
                                         in case mCpuSched of
                                              Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
                                              _ -> hwDef
                                   in do
                                        envVec <- evalHoistedLetsCPU hScVec env
                                        case vpKind vp of
                                          VecFloat ->
                                            let vw = vwFor 4
                                             in if vw <= 1
                                                  then lowerScalarFor
                                                  else
                                                    if vw >= 16 && vpInnerDim vp >= 16
                                                      then lowerVecFor (Proxy @16) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @16) (Proxy @Float) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                                      else
                                                        if vw >= 8 && vpInnerDim vp >= 8
                                                          then lowerVecFor (Proxy @8) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @8) (Proxy @Float) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                                          else lowerVecFor (Proxy @4) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                          VecDouble ->
                                            let vw = vwFor 8
                                             in if vw <= 1
                                                  then lowerScalarFor
                                                  else
                                                    if vw >= 8 && vpInnerDim vp >= 8
                                                      then lowerVecFor (Proxy @8) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @8) (Proxy @Double) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                                      else
                                                        if vw >= 4 && vpInnerDim vp >= 4
                                                          then lowerVecFor (Proxy @4) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Double) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                                          else lowerVecFor (Proxy @2) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixVarId (mkVecCB wEnv) bOrd bindingsVec)
                                _ -> lowerScalarFor
  ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps _ ->
    let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
        !sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
        innerDimE = fromIntegral innerDim :: e Int64
        colVarId = nameId colVar
        shouldParRL =
          ccUseParallel cfg
            && ((outerDim == 1 && innerDim >= ccParallelThreshold cfg) || (outerDim >= 2 && outerDim * innerDim >= ccParallelThreshold cfg))
        runRowLocalSlice rLo rHi =
          withStackBytes (max 8 peakRowBytes) $ \rowScratch -> do
            envPre <- preloadScalarNodes sNodes env
            let envLocal = bindRowLocalMTabs innerSh rowScratch localBufs envPre
                compiledSteps =
                  [ compileRowLocalBindings
                      envLocal
                      (IM.fromList [(nameId sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colVarId, sfSnd)])
                      IM.empty
                      (\fr -> sfFst fr * innerDimE + sfSnd fr)
                      sfSnd
                      localBufs
                      globalOuts
                      bs
                    | RowLocalStep sIxV bs _ <- rlSteps
                  ]
            rangeM rLo rHi $ \row ->
              forM_ compiledSteps $ \fStep ->
                rangeHintM (LoopHint Nothing True 1) 0 innerDimE $ \col ->
                  fStep (StrictFrame row col)
     in if not shouldParRL
          then gridLeadOnlyNoSync gctx (runRowLocalSlice 0 (fromIntegral outerDim))
          else case cgcCoop gctx of
            Just CPUGridCoopDict | cgcBlockDim gctx > 1 ->
              let blkSz = cgcBlockDim gctx
                  nDoubles = max 1 ((peakRowBytes + 7) `div` 8)
                  iters = (innerDim + blkSz - 1) `div` blkSz
                  exactFit = blkSz == innerDim
               in case someNatVal (fromIntegral nDoubles) of
                    SomeNat pSmem ->
                      withJanusType @Double @e $
                        withJanusType @Word8 @e $
                          withJanusType @Int64 @e $
                            withSharedArray pSmem $ \(sRaw :: e (Ptr Double)) -> do
                              envPre <- preloadScalarNodes sNodes env
                              let rowBytesPtr = fromVoidPtr (toVoidPtr sRaw) :: e (Ptr Word8)
                                  envLocal = bindRowLocalMTabs innerSh rowBytesPtr localBufs envPre
                                  blkSzE = fromIntegral blkSz :: e Int64
                                  outerDimE = fromIntegral outerDim :: e Int64
                              ti <- ask
                              let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                  gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
                                  tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                  rowIters = (outerDimE + gDimE - 1) `quotient` gDimE
                                  execStep r (RowLocalStep sIxV bs needSync) = do
                                    when needSync syncBlock
                                    let !fStep =
                                          compileRowLocalBindings
                                            envLocal
                                            (IM.fromList [(nameId sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colVarId, sfSnd)])
                                            IM.empty
                                            (\fr -> sfFst fr * innerDimE + sfSnd fr)
                                            sfSnd
                                            localBufs
                                            globalOuts
                                            bs
                                    if exactFit
                                      then fStep (StrictFrame r tx)
                                      else
                                        if iters == 1
                                          then whenM_ (tx `lt` innerDimE) (fStep (StrictFrame r tx))
                                          else rangeM 0 (fromIntegral iters) $ \step -> do
                                            let c = tx + step * blkSzE
                                            whenM_ (c `lt` innerDimE) (fStep (StrictFrame r c))
                              rangeM 0 rowIters $ \rStep -> do
                                let r = bid + rStep * gDimE
                                whenM_ (r `lt` outerDimE) $ do
                                  mapM_ (execStep r) rlSteps
                                  whenM_ ((rStep + 1) `lt` rowIters) syncBlock
            _ -> gridRangeNoSync gctx 0 (fromIntegral outerDim) runRowLocalSlice
  ClusterScanSeq _ _ nElems (ixVar :: Name IxR l) steps _ ->
    gridLeadOnlyNoSync gctx $ do
      let dEnv = leDimEnv env
          indexedSteps = zip [0 :: Int ..] steps
          initScanRef = \case
            SomeSeqScan _ _ _ _ _ (initE :: RawExpr l scA) _ _ _ _ ->
              withJanusType @scA @e (evalExprE env initE >>= fmap SomeGridScanRef . newRef)
            SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr l scA) ->
              case lowerMonoidSpec mon of
                LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
                  withJanusType @scanAcc @e $ do
                    r <- emptyM dEnv >>= newRef
                    pure (SomeGridAssocRef (msDigest mon) (Proxy @scA) r (injectM dEnv) (combineM dEnv) (finalizeM dEnv))
          execSeqSteps _ curEnv _ [] = pure curEnv
          execSeqSteps i curEnv refMap ((idx, st) : rest) = case st of
            SeqStepBind b -> evalClusterBindings curEnv i [b] >>= \e' -> execSeqSteps i e' refMap rest
            SeqStepScan op -> case (op, refMap IM.! idx) of
              (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr l scA) cVar xVar stepE, SomeGridScanRef (r :: Ref m e b))
                | Just Refl <- eqT @scA @b ->
                    withJanusType @b @e $ do
                      c <- readRef r
                      x <- evalExprE curEnv inE
                      nxt <- evalExprE (curEnv {leScalarVars = IM.insert (nameId cVar) (SomeExp c) (IM.insert (nameId xVar) (SomeExp x) (leScalarVars curEnv))}) stepE
                      writeRef r nxt
                      when isMan $ writeDigestElemE @b curEnv dig nxt i
                      execSeqSteps i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp nxt) (leScalarVars curEnv)}) refMap rest
              (SomeSeqAssocScan dig sVar isMan _ _ mon1 (inE :: RawExpr l scA), SomeGridAssocRef dig2 (_ :: Proxy scB) (r :: Ref m e scanAcc) injectM combineM finalizeM)
                | msDigest mon1 == dig2,
                  Just Refl <- eqT @scA @scB ->
                    withJanusType @scanAcc @e $
                      withJanusType @scA @e $ do
                        x <- evalExprE curEnv inE
                        cur <- readRef r
                        inj <- injectM x
                        nxt <- combineM cur inj
                        writeRef r nxt
                        nxtBound <- readRef r
                        fin <- finalizeM nxtBound
                        when isMan $ writeDigestElemE @scA curEnv dig fin i
                        execSeqSteps i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp fin) (leScalarVars curEnv)}) refMap rest
              _ -> error "execClusterGridCPU: scan ref type mismatch"
      refMap <-
        fmap (IM.fromList . concat) $
          mapM
            ( \(idx, st) -> case st of
                SeqStepScan op -> (\r -> [(idx, r)]) <$> initScanRef op
                SeqStepBind _ -> pure []
            )
            indexedSteps
      rangeM 0 (fromIntegral nElems) $ \i -> do
        let env0 = env {leIxVars = IM.insert (nameId ixVar) i (leIxVars env)}
        _ <- execSeqSteps i env0 refMap indexedSteps
        pure ()
  ClusterAssocScan _ mon _ nElems (ixVar :: Name IxR l) preBs (inE :: RawExpr l elemA) dig sVar isMan _ postBs mPostUnpack _ _ ->
    case lowerMonoidSpec mon of
      LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
        let dEnv = leDimEnv env
            ixVarId = nameId ixVar
            sVarId = nameId sVar
            runPostUnpack :: LowerEnv m e -> e Int64 -> m ()
            runPostUnpack envPost i =
              case mPostUnpack of
                Nothing -> pure ()
                Just (innerK, uIxVar, uBs) ->
                  let kE = fromIntegral innerK
                      baseU = i * kE
                      uIxVarId = nameId uIxVar
                   in if innerK <= 8
                        then forM_ [0 .. innerK - 1] $ \uInt -> do
                          let idxU = baseU + fromIntegral uInt
                              envU = envPost {leIxVars = IM.insert uIxVarId idxU (leIxVars envPost)}
                          _ <- evalClusterBindings envU idxU uBs
                          pure ()
                        else rangeM 0 kE $ \u -> do
                          let idxU = baseU + u
                              envU = envPost {leIxVars = IM.insert uIxVarId idxU (leIxVars envPost)}
                          _ <- evalClusterBindings envU idxU uBs
                          pure ()
            preHasManifest = any (\(SomeClusterBinding _ _ isM _ _ _) -> isM) preBs
            nCores = max 2 (cpuNumCores (ccHardwareProfile cfg))
            nChunks =
              if not preHasManifest
                then max 2 (min 32 (min nCores (nElems `div` 256)))
                else max 2 (min 64 (nElems `div` 256))
            chunkSz = (nElems + nChunks - 1) `div` nChunks
            actualChunks = (nElems + chunkSz - 1) `div` chunkSz
            useTwoPass =
              shouldUseKoggeStoneCPU cfg nElems
                && ccUseParallel cfg
                && cgcMaxThreads gctx > 1
                && nElems >= 2
                && (ccAssocScanMode cfg == AssocScanKoggeStone || preHasManifest || actualChunks > 2)
         in if useTwoPass
              then withJanusType @scanAcc @e $
                withJanusType @elemA @e $
                  withJanusType @Int64 @e $ do
                    let accBytes = align64 (nElems * monoidSpecAccBytes mon)
                        accOff = extraBaseOff
                        totOff = if not preHasManifest then extraBaseOff else extraBaseOff + accBytes
                        accPtr = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral accOff))) :: e (Ptr scanAcc)
                        blkTotPtr = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff))) :: e (Ptr scanAcc)
                        nE0 = fromIntegral nElems :: e Int64
                        cSz0 = fromIntegral chunkSz :: e Int64
                        hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                    if not preHasManifest
                      then do
                        gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral (actualChunks - 1)) 1 $ \_ cLo cHi ->
                          rangeM cLo cHi $ \c -> do
                            let iLo = c * cSz0
                                iHiRaw = iLo + cSz0
                                iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                            accRef <- emptyM dEnv >>= newRef
                            ifThenElseM_
                              (c `eq` 0)
                              ( rangeHintM hint iLo iHi $ \i -> do
                                  let env0 = env {leIxVars = IM.insert ixVarId i (leIxVars env)}
                                  env1 <- evalClusterBindings env0 i preBs
                                  x <- evalExprE env1 inE
                                  cur <- readRef accRef
                                  inj <- injectM dEnv x
                                  nxt <- combineM dEnv cur inj
                                  writeRef accRef nxt
                                  nxtBound <- readRef accRef
                                  fin <- finalizeM dEnv nxtBound
                                  when isMan $ writeDigestElemE @elemA env1 dig fin i
                                  let env2 = env1 {leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env1)}
                                  env3 <- evalClusterBindings env2 i postBs
                                  runPostUnpack env3 i
                              )
                              ( rangeHintM hint iLo iHi $ \i -> do
                                  let env0 = env {leIxVars = IM.insert ixVarId i (leIxVars env)}
                                  env1 <- evalClusterBindings env0 i preBs
                                  x <- evalExprE env1 inE
                                  cur <- readRef accRef
                                  inj <- injectM dEnv x
                                  nxt <- combineM dEnv cur inj
                                  writeRef accRef nxt
                              )
                            fin <- readRef accRef
                            pokeElemOff blkTotPtr fin c
                        gridSyncIfMulti gctx
                        gridLeadOnlySync gctx $ do
                          runRef <- emptyM dEnv >>= newRef
                          rangeM 0 (fromIntegral (actualChunks - 1)) $ \c -> do
                            tot <- peekElemOff blkTotPtr c
                            prev <- readRef runRef
                            nxt <- combineM dEnv prev tot
                            pokeElemOff blkTotPtr nxt c
                            writeRef runRef nxt
                        gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 1 (fromIntegral actualChunks) 1 $ \_ cLo cHi ->
                          rangeM cLo cHi $ \c -> do
                            let iLo = c * cSz0
                                iHiRaw = iLo + cSz0
                                iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                            prefix <- peekElemOff blkTotPtr (c - 1)
                            accRef <- newRef prefix
                            rangeHintM hint iLo iHi $ \i -> do
                              let env0 = env {leIxVars = IM.insert ixVarId i (leIxVars env)}
                              env1 <- evalClusterBindings env0 i preBs
                              x <- evalExprE env1 inE
                              cur <- readRef accRef
                              inj <- injectM dEnv x
                              nxt <- combineM dEnv cur inj
                              writeRef accRef nxt
                              nxtBound <- readRef accRef
                              fin <- finalizeM dEnv nxtBound
                              when isMan $ writeDigestElemE @elemA env1 dig fin i
                              let env2 = env1 {leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env1)}
                              env3 <- evalClusterBindings env2 i postBs
                              runPostUnpack env3 i
                      else do
                        gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral actualChunks) 1 $ \_ cLo cHi ->
                          rangeM cLo cHi $ \c -> do
                            let iLo = c * cSz0
                                iHiRaw = iLo + cSz0
                                iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                            accRef <- emptyM dEnv >>= newRef
                            rangeM iLo iHi $ \i -> do
                              let env0 = env {leIxVars = IM.insert ixVarId i (leIxVars env)}
                              env1 <- evalClusterBindings env0 i preBs
                              x <- evalExprE env1 inE
                              cur <- readRef accRef
                              inj <- injectM dEnv x
                              nxt <- combineM dEnv cur inj
                              writeRef accRef nxt
                              pokeElemOff accPtr nxt i
                            fin <- readRef accRef
                            pokeElemOff blkTotPtr fin c
                        gridSyncIfMulti gctx
                        gridLeadOnlySync gctx $ do
                          runRef <- emptyM dEnv >>= newRef
                          rangeM 0 (fromIntegral actualChunks) $ \c -> do
                            tot <- peekElemOff blkTotPtr c
                            prev <- readRef runRef
                            pokeElemOff blkTotPtr prev c
                            nxt <- combineM dEnv prev tot
                            writeRef runRef nxt
                        gridDispatchRangeNoSync (cgcGlobalTid gctx) (cgcNumThreads gctx) 0 (fromIntegral actualChunks) 1 $ \_ cLo cHi ->
                          rangeM cLo cHi $ \c -> do
                            let iLo = c * cSz0
                                iHiRaw = iLo + cSz0
                                iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                            prefix <- peekElemOff blkTotPtr c
                            rangeM iLo iHi $ \i -> do
                              loc <- peekElemOff accPtr i
                              combRef <- newRef loc
                              whenM_ (c `gt` 0) $ do
                                combVal <- combineM dEnv prefix loc
                                writeRef combRef combVal
                              comb <- readRef combRef
                              fin <- finalizeM dEnv comb
                              when isMan $ writeDigestElemE @elemA env dig fin i
                              let env1 =
                                    env
                                      { leIxVars = IM.insert ixVarId i (leIxVars env),
                                        leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env)
                                      }
                              env2 <- evalClusterBindings env1 i postBs
                              runPostUnpack env2 i
              else
                gridLeadOnlyNoSync gctx $
                  withJanusType @scanAcc @e $
                    withJanusType @elemA @e $ do
                      let unpackDigs = case mPostUnpack of
                            Nothing -> []
                            Just (_, _, uBs) -> [d | SomeClusterBinding d _ True _ _ _ <- uBs]
                          writtenDigs =
                            Set.fromList $
                              [dig | isMan]
                                <> [d | SomeClusterBinding d _ True _ _ _ <- preBs <> postBs]
                                <> unpackDigs
                          stepScanAt :: LowerEnv m e -> Ref m e scanAcc -> [SomeClusterBinding l] -> RawExpr l elemA -> [SomeClusterBinding l] -> e Int64 -> m ()
                          stepScanAt envBase accRef pBs inpE poBs i = do
                            let env0 = envBase {leIxVars = IM.insert ixVarId i (leIxVars envBase)}
                            env1 <- evalClusterBindings env0 i pBs
                            x <- evalExprE env1 inpE
                            cur <- readRef accRef
                            inj <- injectM dEnv x
                            nxt <- combineM dEnv cur inj
                            writeRef accRef nxt
                            nxtBound <- readRef accRef
                            fin <- finalizeM dEnv nxtBound
                            when isMan $ writeDigestElemE @elemA env1 dig fin i
                            let env2 = env1 {leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env1)}
                            env3 <- evalClusterBindings env2 i poBs
                            runPostUnpack env3 i
                          testsZero =
                            nElems >= 2
                              && (bindingsTestIxZero ixVarId preBs || exprTestsIxZero ixVarId inE || bindingsTestIxZero ixVarId postBs)
                      accRef <- emptyM dEnv >>= newRef
                      if testsZero
                        then do
                          let preBs0 = peelIxZeroBindings ixVarId True preBs
                              inE0 = peelIxZeroExpr ixVarId True inE
                              postBs0 = peelIxZeroBindings ixVarId True postBs
                              preBs1Raw = peelIxZeroBindings ixVarId False preBs
                              inE1Raw = peelIxZeroExpr ixVarId False inE
                              postBs1 = peelIxZeroBindings ixVarId False postBs
                              (hPre, preBs1) = hoistBindingsInvariantScalars writtenDigs ixVarId (nElems - 1) preBs1Raw
                              (hIn, inE1) =
                                if null preBs1
                                  then hoistExprInvariantScalars writtenDigs ixVarId (nElems - 1) inE1Raw
                                  else ([], inE1Raw)
                          stepScanAt env accRef preBs0 inE0 postBs0 0
                          envLoop0 <- evalHoistedLetsCPU hPre env
                          envLoop <- evalHoistedLetsCPU hIn envLoop0
                          rangeM 1 (fromIntegral nElems) $ \i ->
                            stepScanAt envLoop accRef preBs1 inE1 postBs1 i
                        else do
                          let (hPre, preBs') = hoistBindingsInvariantScalars writtenDigs ixVarId nElems preBs
                              (hIn, inE') =
                                if null preBs'
                                  then hoistExprInvariantScalars writtenDigs ixVarId nElems inE
                                  else ([], inE)
                          envLoop0 <- evalHoistedLetsCPU hPre env
                          envLoop <- evalHoistedLetsCPU hIn envLoop0
                          rangeM 0 (fromIntegral nElems) $ \i ->
                            stepScanAt envLoop accRef preBs' inE' postBs i
  ClusterScatter _ _ nSrc (srcVar :: Name IxR l) preBs scats _ -> do
    let parThresh = ccParallelThreshold cfg
        srcVarId = nameId srcVar
        dstMax = foldl' max 0 [nDst | SomeScatterOp _ _ _ nDst _ _ _ <- scats]
        shouldParScat = ccUseParallel cfg && (nSrc >= parThresh || dstMax >= parThresh)
    if not shouldParScat
      then
        gridLeadOnlyNoSync gctx $ do
          forM_ scats $ \(SomeScatterOp sDig cm _ nDst _ _ (_ :: RawExpr l scA)) ->
            let physDst = digestPhysicalSize env sDig nDst
             in lowerFillZero @scA (leDimEnv env) cm (lookupDigestPtr @scA sDig env) 0 (fromIntegral physDst)
          rangeM 0 (fromIntegral nSrc) $ \j -> do
            let env0 = env {leIxVars = IM.insert srcVarId j (leIxVars env)}
            env1 <- evalClusterBindings env0 j preBs
            forM_
              scats
              ( ( \(SomeScatterOp sDig cm _ _ _ dstIx (valE :: RawExpr l scA)) ->
                    withJanusType @scA @e $ do
                      dstOrd <- evalIxE env1 dstIx
                      val <- evalExprE env1 valE
                      serialUpdateDigestElemE @scA cm env1 sDig dstOrd val
                ) ::
                  SomeScatterOp l -> m ()
              )
      else do
        forM_ scats $ \(SomeScatterOp sDig cm _ nDst _ _ (_ :: RawExpr l scA)) ->
          let physDst = digestPhysicalSize env sDig nDst
           in gridRangeNoSync gctx 0 (fromIntegral physDst) $ \lo hi ->
                lowerFillZero @scA (leDimEnv env) cm (lookupDigestPtr @scA sDig env) lo hi
        gridSyncIfMulti gctx
        if nSrc <= 1 || cgcMaxThreads gctx <= 1
          then
            gridLeadOnlyNoSync gctx $
              rangeM 0 (fromIntegral nSrc) $ \j -> do
                let env0 = env {leIxVars = IM.insert srcVarId j (leIxVars env)}
                env1 <- evalClusterBindings env0 j preBs
                forM_
                  scats
                  ( ( \(SomeScatterOp sDig cm _ _ _ dstIx (valE :: RawExpr l scA)) ->
                        withJanusType @scA @e $ do
                          dstOrd <- evalIxE env1 dstIx
                          val <- evalExprE env1 valE
                          serialUpdateDigestElemE @scA cm env1 sDig dstOrd val
                    ) ::
                      SomeScatterOp l -> m ()
                  )
          else
            gridRangeNoSync gctx 0 (fromIntegral nSrc) $ \lo hi ->
              rangeM lo hi $ \j -> do
                let env0 = env {leIxVars = IM.insert srcVarId j (leIxVars env)}
                env1 <- evalClusterBindings env0 j preBs
                forM_
                  scats
                  ( ( \(SomeScatterOp sDig cm _ _ _ dstIx (valE :: RawExpr l scA)) ->
                        withJanusType @scA @e $ do
                          dstOrd <- evalIxE env1 dstIx
                          val <- evalExprE env1 valE
                          atomicUpdateDigestElemE @scA cm env1 sDig dstOrd val
                    ) ::
                      SomeScatterOp l -> m ()
                  )
  ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec plannedTree _ _ ixVar prols postBs _ ccPatches _ -> do
    let hg = fromContractSpec (leDimEnv env) spec
        tree = case mTreeOverride of
          Just t | dig == leRootDigest env -> t
          _ -> plannedTree
        extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
    if IM.null prols && null postBs
      then lowerContractTreeGridCPU simdDict gctx cfg mClSched pSR hg spec tree extraBuf (Just dig) (lookupDigestPtr dig env) env
      else lowerContractClusterGridCPU simdDict gctx cfg mClSched pSR hg spec tree prols dig (nameId sVar) isMan (nameId ixVar) postBs extraBuf env
    unless (null ccPatches) $
      lowerSparsePatchesGridCPU gctx cfg env ccPatches
  ClusterRunAccum _ dig cm _ nElems _ (AccumProgram (stms :: [AccumStmt VoidS accI accA])) -> do
    let dEnv = leDimEnv env
        physElems = digestPhysicalSize env dig nElems
        parThresh = ccParallelThreshold cfg
        shouldParAcc = ccUseParallel cfg && (nElems >= parThresh || accumStmtsParUnits cfg dEnv stms >= 2)
    if not shouldParAcc
      then
        gridLeadOnlyNoSync gctx $ do
          lowerFillZero @accA dEnv cm (lookupDigestPtr @accA dig env) 0 (fromIntegral physElems)
          lowerAccumSerialDigest False cm dig env stms
      else do
        gridRangeNoSync gctx 0 (fromIntegral physElems) $ \lo hi ->
          lowerFillZero @accA dEnv cm (lookupDigestPtr @accA dig env) lo hi
        gridSyncIfMulti gctx
        lowerAccumStmtsGridCPU @VoidS @accI @accA gctx cm (Right dig) nElems env stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        resIdInt = nameId resId
        directCand = if isMan && isNothing (digestLayoutInfo env dig) then IM.singleton resIdInt dig else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
    if stStmtsHasCoopWork cfg (leDimEnv env) stms && cgcMaxThreads gctx > 1
      then do
        (env', _, endSt, aliasedOuts) <- evalSTStmtsGridCPUWithPlan stPlan simdDict gctx cfg stSyncEmpty extraBuf 0 env inits IS.empty stms
        let needMan = isMan && not (IS.member resIdInt aliasedOuts)
        when (needMan || not (null postBs)) $ do
          when (stHasDirtyW resIdInt endSt || (not (null postBs) && not (IM.null (stDirtyW endSt)))) (gridSyncIfMulti gctx)
          copyFrozenMTabWithPostGrid @stA gctx cfg resIdInt dig (nameId sVar) needMan (nameId ixVar) postBs env' nElems
      else
        gridLeadOnlyNoSync gctx $ do
          (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
          let needMan = isMan && not (IS.member resIdInt aliasedOuts)
          when (needMan || not (null postBs)) $
            copyFrozenMTabWithPost @stA resIdInt dig (nameId sVar) needMan (nameId ixVar) postBs env' nElems
  ClusterRunSTMulti _ callD (STMultiCall _ stms outs) _ inits _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        directCand = IM.filter (isNothing . digestLayoutInfo env) (stMultiDirectOutMap callD outs)
        stPlan = analyzeSTMTabPlan stms directCand
    if stStmtsHasCoopWork cfg (leDimEnv env) stms && cgcMaxThreads gctx > 1
      then do
        (env', _, endSt, aliasedOuts) <- evalSTStmtsGridCPUWithPlan stPlan simdDict gctx cfg stSyncEmpty extraBuf 0 env inits IS.empty stms
        when (stMultiOutsNeedCopy aliasedOuts outs) $ do
          when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) outs) (gridSyncIfMulti gctx)
          copySTMultiOutsGrid gctx cfg aliasedOuts callD outs env'
      else
        gridLeadOnlyNoSync gctx $ do
          (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
          copySTMultiOutsCPU aliasedOuts callD outs env'
  ClusterKernelPrim _ callD call _ argProls _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        stageOuts ::
          forall os.
          Int ->
          Int ->
          HShapes os ->
          m (HViews e os, Int, m (), IM.IntMap (e (Ptr Word8)), Bool)
        stageOuts _ off HSNil = pure (HVNil, off, pure (), IM.empty, False)
        stageOuts !k off h@(HSCons {}) = stageOutsCons k off h
        stageOutsCons ::
          forall sh b rs.
          (TensorScalar b) =>
          Int ->
          Int ->
          HShapes ('(sh, b) ': rs) ->
          m (HViews e ('(sh, b) ': rs), Int, m (), IM.IntMap (e (Ptr Word8)), Bool)
        stageOutsCons !k off (HSCons sh rest) = do
          let d = kernelOutDigest callD k
          case digestLayoutInfo env d of
            Nothing -> do
              let outP = lookupDigestPtr @b d env
                  tv = mkTensorViewWithDims sh (leDimEnv env) outP
                  outRaw = withJanusType @b @e (fromVoidPtr (toVoidPtr outP) :: e (Ptr Word8))
              (vs, off', wbRest, outMap, needWB) <- stageOuts (k + 1) off rest
              pure (HVCons tv vs, off', wbRest, IM.insert k outRaw outMap, needWB)
            Just _ -> do
              let nEl = sixEvalSize (leDimEnv env) sh
                  elemBytes = sizeOf (undefined :: b)
                  tmpOut = withJanusType @b @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off))) :: e (Ptr b))
                  tv = mkTensorViewWithDims sh (leDimEnv env) tmpOut
                  outRaw = ptrAdd extraBuf (fromIntegral off)
                  wbThis :: m ()
                  wbThis =
                    withJanusType @b @e $
                      gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                        rangeM lo hi $ \i -> do
                          val <- peekElemOff tmpOut i
                          writeDigestElemE @b env d val i
              (vs, off', wbRest, outMap, _) <- stageOuts (k + 1) (off + align64 (nEl * elemBytes)) rest
              pure (HVCons tv vs, off', wbThis >> wbRest, IM.insert k outRaw outMap, True)
        stageArgs ::
          forall specs.
          Int ->
          Int ->
          IM.IntMap (e (Ptr Word8)) ->
          HNodeArgs VoidS specs ->
          m (HViews e specs, Int, Bool)
        stageArgs _ off _ HNNil = pure (HVNil, off, False)
        stageArgs !idx off outPtrMap (HNCons (argN :: RawNode VoidS sh b) rest) =
          case IM.lookup idx argProls of
            Just (SomeKernelArgPrologue pSh lv (pExpr :: RawExpr kpL pA) targetOutIdx _) ->
              case eqT @pA @b of
                Just Refl -> do
                  let nEl = sixEvalSize (leDimEnv env) pSh
                      targetRaw =
                        IM.findWithDefault
                          (error ("ClusterKernelPrim(CPUGrid): missing target output " <> show targetOutIdx))
                          targetOutIdx
                          outPtrMap
                      targetPtr = withJanusType @b @e (fromVoidPtr (toVoidPtr targetRaw) :: e (Ptr b))
                  () <- withJanusType @b @e $
                    gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                      rangeHintM (LoopHint Nothing True 1) lo hi $ \i -> do
                        v <- evalExprE (env {leIxVars = IM.insert (nameId lv) i (leIxVars env)}) pExpr
                        pokeElemOff targetPtr v i
                  (vs, off', _) <- stageArgs (idx + 1) off outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) targetPtr) vs, off', True)
                Nothing -> error "ClusterKernelPrim(CPUGrid): arg prologue scalar type mismatch"
            Nothing ->
              case nodeLayoutInfo env argN of
                Nothing -> do
                  (vs, off', didS) <- stageArgs (idx + 1) off outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) (lookupNodePtr argN env)) vs, off', didS)
                Just _ -> do
                  let nEl = sixEvalSize (leDimEnv env) (rawNodeShape argN)
                      elemBytes = sizeOf (undefined :: b)
                      tmpPtr = withJanusType @b @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off))) :: e (Ptr b))
                  () <- withJanusType @b @e $
                    gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                      rangeM lo hi $ \i -> do
                        val <- readNodeElemE env argN i
                        pokeElemOff tmpPtr val i
                  (vs, off', _) <- stageArgs (idx + 1) (off + align64 (nEl * elemBytes)) outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) tmpPtr) vs, off', True)
    (hOutViews, offAfterOuts, writeBackOuts, outPtrMap, needWB) <- stageOuts 0 0 (kpOutShapes (kcSpec call))
    (hInViews, offAfterArgs, didStage) <- stageArgs 0 offAfterOuts outPtrMap (kcArgs call)
    when didStage (gridSyncIfMulti gctx)
    let kernelScratch = ptrAdd extraBuf (fromIntegral offAfterArgs)
    gridLeadOnlyNoSync gctx (invokeKernelCPU simdDict cfg kernelScratch call hInViews hOutViews)
    when needWB $ do
      gridSyncIfMulti gctx
      writeBackOuts
  ClusterIterate _ dig steps ctxs st diag initN stepBody _ _ mPreCP mLoopCP _ ->
    let dEnv = leDimEnv env
        stSize = sixEvalSize dEnv st
        diagSize = sixEvalSize dEnv diag
        parThresh = ccParallelThreshold cfg
        (mPrePlan, loopPlan) = case mLoopCP of
          Just lp -> (mPreCP, lp)
          Nothing -> error "execClusterGridCPU: ClusterIterate missing pre-planned citStepLoopPlan"
        cfgNoOv = cfg {ccCPUGridOverride = Nothing}
        isT0Only =
          stSize < parThresh
            && diagSize < parThresh
            && planCPUGridModeCluster cfgNoOv dEnv loopPlan == CPUGridSerial
            && maybe True (\pp -> planCPUGridModeCluster cfgNoOv dEnv pp == CPUGridSerial) mPrePlan
        runCPlan gEff cp subScratch inMap scNodes rootOut =
          let sliceOuts =
                Map.fromList
                  [ (d, if bOff == 0 then rootOut else ptrAdd rootOut (fromIntegral bOff))
                    | (d, (outIdx, bOff)) <- Map.toList (cpOutputSlices cp),
                      outIdx == 0
                  ]
              subEnv =
                LowerEnv
                  { leDimEnv = dEnv,
                    leInputs = inMap,
                    leScratch = subScratch,
                    leSlots = cpSlots cp,
                    leAliases = cpAliases cp,
                    leRootDigest = cpRootDigest cp,
                    leRootOut = rootOut,
                    leExtraOuts = sliceOuts,
                    leLayouts = cpLayouts cp,
                    leLayoutDims = cpLayoutDims cp,
                    leIxVars = IM.empty,
                    leScalarVars = IM.empty,
                    leScalarNodes = scNodes,
                    leSTRefs = IM.empty,
                    leSTMTabs = IM.empty
                  }
           in execClusterPlanGridCPU simdDict gEff cfg Nothing cp subEnv
        extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        runIter gEff =
          execIterateGridCPU
            gEff
            cfg
            steps
            ctxs
            st
            diag
            initN
            stepBody
            (lookupDigestPtr dig env)
            extraBuf
            env
            (fmap (runCPlan gEff) mPrePlan)
            (runCPlan gEff loopPlan)
     in if isT0Only
          then gridLeadOnlyNoSync gctx (runIter (serialCPUGridCtx simdDict gctx))
          else runIter gctx

-- | Assign rotating disjoint 4-slot (8-bank ping-pong) cooperative reduction
-- banks to pure single-bank 'ClusterFor' reduction steps in a 'ClusterPlan' so
-- independent reduction clusters share a wavefront and coalesce @sync_grid@s.
assignCoopReduceSlotsCPU ::
  DimEnv ->
  CompileConfig ->
  CPUSIMDDict m e ->
  LowerEnv m e ->
  ClusterPlan ->
  IM.IntMap Int
assignCoopReduceSlotsCPU dEnv cfg simdDict envBase plan =
  snd $ foldl' step (0 :: Int, IM.empty) (zip [0 :: Int ..] (cpClusters plan))
  where
    layoutCap dig = layoutVecCapOf (digestLayoutInfo envBase dig)
    step (cur, mp) (stepIdx, cl) = case cl of
      ClusterFor _ _ nElems ixVar bindings _ _ ->
        let mTopRed = case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE) of
              (HasCPUSIMD _, True) -> matchTopReduce dEnv layoutCap bindings
              _ -> Nothing
            isTopRed = case mTopRed of
              Just (TopReduceMatch _ _ _ _ _ _ _ _ _ postBs (Just _) (Just _)) ->
                not (nElems == 1 && bindingsHaveBigReduce dEnv 16 postBs)
              _ -> False
            topRedDim = case mTopRed of
              Just (TopReduceMatch _ _ _ redDim _ _ _ _ _ _ (Just _) (Just _)) -> redDim
              _ -> 0
            topRedCoop = isTopRed && nElems == 1 && topRedDim >= 1024
            (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
            coopReds = [hr | hr@(HoistedReduce _ _ rSh _ _ _ _) <- hReds, sixEvalSize dEnv rSh >= 1024]
            singleBank =
              (topRedCoop && null coopReds)
                || (not topRedCoop && length coopReds == 1)
         in if singleBank
              then ((cur + 1) `mod` 4, IM.insert stepIdx cur mp)
              else (cur, mp)
      _ -> (cur, mp)

clusterGridAccessCPU ::
  forall m e.
  DimEnv ->
  CompileConfig ->
  CPUSIMDDict m e ->
  Int ->
  Map.Map Digest (Int, Int) ->
  IM.IntMap Int ->
  ClusterPlan ->
  LowerEnv m e ->
  Int ->
  FusedCluster ->
  GridStageAccess
clusterGridAccessCPU dEnv cfg simdDict extraBaseOff digMeta slotMap plan envBase stepIdx cl =
  let aliases = cpAliases plan
      resolveA = resolveDigestAlias aliases
      stepSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan)
      stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
      outIdxMap =
        foldl
          (\m (d, idx) -> Map.insertWith (\_ old -> old) (resolveA d) idx m)
          Map.empty
          (zip (cpOutputList plan) [0 :: Int ..])
      lookupSlice d d' =
        case Map.lookup d' (cpOutputSlices plan) of
          Just s -> Just s
          Nothing -> Map.lookup d (cpOutputSlices plan)
      resolveReadReg d =
        let d' = resolveA d
            mMeta = Map.lookup d' digMeta
            eb = maybe 0 snd mMeta
         in case Map.lookup d' stepSlots of
              Just sl
                | bsSizeBytes sl > 0 -> Just (GMRScratch (bsOffsetBytes sl) (bsOffsetBytes sl + bsSizeBytes sl) eb)
              _ ->
                case lookupSlice d d' of
                  Just (outIdx, byteOff) ->
                    case mMeta of
                      Just (nEl, eB) | eB > 0 -> Just (GMROutSlice outIdx byteOff (byteOff + max 1 (nEl * eB)) eB)
                      _ -> Just (GMROutAll outIdx eb)
                  Nothing ->
                    case Map.lookup d' outIdxMap of
                      Just outIdx -> Just (GMROutAll outIdx eb)
                      Nothing
                        | d' == leRootDigest envBase || Map.member d' (leExtraOuts envBase) -> Just (GMROutWhole d' eb)
                        | otherwise -> Nothing
      resolveWriteReg (d, nEl, eB) =
        let d' = resolveA d
         in case Map.lookup d' stepSlots of
              Just sl
                | bsSizeBytes sl > 0 -> (d', GMRScratch (bsOffsetBytes sl) (bsOffsetBytes sl + bsSizeBytes sl) eB)
              _ ->
                case lookupSlice d d' of
                  Just (outIdx, byteOff) ->
                    let byteLen = max 1 (nEl * max 1 eB)
                     in (d', GMROutSlice outIdx byteOff (byteOff + byteLen) eB)
                  Nothing ->
                    case Map.lookup d' outIdxMap of
                      Just outIdx -> (d', GMROutAll outIdx eB)
                      Nothing -> (d', GMROutWhole d' eB)
      readDigSet = clusterRawDeps aliases cl
      writeEntries = clusterManifestOutputs cl
      readMap = Map.fromList [(resolveA d, r) | d <- Set.toList readDigSet, Just r <- [resolveReadReg d]]
      writeMap = Map.fromList (map resolveWriteReg writeEntries)
      exB = clusterExtraScratchBytes cl
      extraRegion = if exB > 0 then [GMRScratch stepExtraOff (stepExtraOff + exB) 0] else []
      extraUnbounded = [GMRScratch stepExtraOff (maxBound `div` 2) 0]
      allRowMajor =
        all (\(d, _, _) -> isNothing (digestLayoutInfo envBase (resolveA d))) writeEntries
          && all (\d -> isNothing (digestLayoutInfo envBase d)) (Map.keys readMap)
      hasCustomLay dig = isJust (digestLayoutInfo envBase dig)
      layoutCap dig = layoutVecCapOf (digestLayoutInfo envBase dig)
      (exR, exW, mPtN, locReads, t0Only) = case cl of
        ClusterFor _ cfSh nElems ixVar bindings cfPatches _ ->
          let ixVarId = nameId ixVar
              hasPatches = not (null cfPatches)
              anyPatchPar = ccUseParallel cfg && any (\p -> spParamElems p >= ccParallelThreshold cfg) cfPatches
              writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
              sNodes = collectBindingsScalarNodes writtenDigs bindings
              isConstLut =
                nElems >= 1
                  && nElems <= 64
                  && not (null bindings)
                  && all (\(SomeClusterBinding _ _ isM _ _ _) -> isM) bindings
                  && (nElems <= 16 || any (\(SomeClusterBinding _ _ _ _ _ ex) -> exprHasBranch ex) bindings)
                  && all (\(SomeClusterBinding _ _ _ _ _ ex) -> isJust (tryEvalConstSmallTable dEnv ixVarId nElems ex)) bindings
              isTiledPerm = ccEnableTiling cfg && isJust (matchTiledPermuteND dEnv hasCustomLay cfSh ixVarId bindings)
              isUnswitched = isJust (analyzeOuterUnswitch dEnv hasCustomLay cfSh ixVarId bindings)
              isStencil = ccEnableTiling cfg && isJust (matchStencil1D dEnv hasCustomLay cfSh nElems ixVarId bindings)
              mSymKern = matchSymbolicKernel2D dEnv layoutCap cfSh nElems ixVarId bindings
              isSymKern = case mSymKern of
                Just (SymbolicKernel2DMatch {skMultiRHS = mMR, skSimdVecPlan = mVP, skSimdOp = mOp}) ->
                  isJust mMR
                    || isNothing mVP
                    || isNothing mOp
                    || not (ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE)
                Nothing -> False
              symKernPar = case mSymKern of
                Just sk -> ccUseParallel cfg && skNumI sk >= 2 && (skNumI sk * skNumJ sk * skNumRHS sk >= 2048 || skNumI sk >= ccParallelThreshold cfg)
                Nothing -> False
              mTopRed = case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE) of
                (HasCPUSIMD _, True) -> matchTopReduce dEnv layoutCap bindings
                _ -> Nothing
              isTopRed = case mTopRed of
                Just (TopReduceMatch _ _ _ _ _ _ _ _ _ postBs (Just _) (Just _)) ->
                  not (nElems == 1 && bindingsHaveBigReduce dEnv 16 postBs)
                _ -> False
              topRedDim = case mTopRed of
                Just (TopReduceMatch _ _ _ redDim _ _ _ _ _ _ (Just _) (Just _)) -> redDim
                _ -> 0
              topRedCoop = isTopRed && nElems == 1 && topRedDim >= 1024
              (_, bindingsVec) = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVarId) nElems bindings
              isNonFlatVec = case (simdDict, ccEnableSIMD cfg, analyzeClusterForVec dEnv layoutCap cfSh nElems ixVarId bindingsVec) of
                (HasCPUSIMD _, True, Just vp) -> not (vpFlat vp)
                _ -> False
              (hReds, bs1) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVarId) nElems bindings
              hasCoopHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 1024) hReds
              shouldParFor = cpuShouldParFor cfg nElems (estClusterBindingsWork dEnv bs1)
              (exR0, exW0, mPtN0, locReads0, t0Only0) =
                if isConstLut
                  then ([], [], Nothing, Set.empty, True)
                  else
                    if topRedCoop || hasCoopHoist
                      then case IM.lookup stepIdx slotMap of
                        Just s -> ([GMRCoopSlot s], [GMRCoopSlot s], Nothing, Set.empty, False)
                        Nothing -> ([GMRCoopRed], [GMRCoopRed], Nothing, Set.empty, False)
                      else
                        if isTiledPerm
                          then ([], [], Nothing, Set.empty, not (ccUseParallel cfg && nElems >= ccParallelThreshold cfg))
                          else
                            if isUnswitched
                              then ([], [], Nothing, Set.empty, not shouldParFor && not (bindingsHaveBigReduce dEnv 1024 bindings))
                              else
                                if isStencil
                                  then ([], [], Nothing, Set.empty, not shouldParFor)
                                  else
                                    if isSymKern
                                      then ([], [], Nothing, Set.empty, not symKernPar)
                                      else
                                        if isTopRed
                                      then ([], [], Nothing, Set.empty, nElems == 1 || not (cpuShouldParFor cfg nElems (topRedDim * 2)))
                                      else
                                        if isNonFlatVec
                                          then ([], [], Nothing, Set.empty, not shouldParFor)
                                          else
                                            if not shouldParFor
                                              then ([], [], Nothing, Set.empty, True)
                                              else
                                                let locSet =
                                                      if allRowMajor
                                                        then
                                                          Set.filter
                                                            ( \d ->
                                                                Map.notMember d sNodes
                                                                  && all (\(SomeClusterBinding _ _ _ _ _ bExpr) -> exprReadsDigestOnlyAtVar aliases d ixVar bExpr) bindings
                                                            )
                                                            (Map.keysSet readMap)
                                                        else Set.empty
                                                 in ([], [], if allRowMajor then Just nElems else Nothing, locSet, False)
           in if hasPatches
                then (exR0, exW0, Nothing, Set.empty, t0Only0 && not anyPatchPar)
                else (exR0, exW0, mPtN0, locReads0, t0Only0)
        ClusterRowLocal _ _ _ outerDim innerDim _ _ _ _ _ _ ->
          let shouldParRL =
                ccUseParallel cfg
                  && ((outerDim == 1 && innerDim >= ccParallelThreshold cfg) || (outerDim >= 2 && outerDim * innerDim >= ccParallelThreshold cfg))
           in ([], [], Nothing, Set.empty, not shouldParRL)
        ClusterScanSeq {} -> ([], [], Nothing, Set.empty, True)
        ClusterAssocScan _ _ _ nElems _ preBs _ _ _ _ _ _ _ _ _ ->
          let preHasManifest = any (\(SomeClusterBinding _ _ isM _ _ _) -> isM) preBs
              nCores = max 2 (cpuNumCores (ccHardwareProfile cfg))
              nChunks =
                if not preHasManifest
                  then max 2 (min 32 (min nCores (nElems `div` 256)))
                  else max 2 (min 64 (nElems `div` 256))
              chunkSz = (nElems + nChunks - 1) `div` nChunks
              actualChunks = (nElems + chunkSz - 1) `div` chunkSz
              useTwoPass =
                shouldUseKoggeStoneCPU cfg nElems
                  && ccUseParallel cfg
                  && nElems >= 2
                  && (ccAssocScanMode cfg == AssocScanKoggeStone || preHasManifest || actualChunks > 2)
           in (extraRegion, extraRegion, Nothing, Set.empty, not useTwoPass)
        ClusterScatter _ _ nSrc _ _ scats _ ->
          let parThresh = ccParallelThreshold cfg
              dstMax = foldl' max 0 [nDst | SomeScatterOp _ _ _ nDst _ _ _ <- scats]
              shouldParScat = ccUseParallel cfg && (nSrc >= parThresh || dstMax >= parThresh)
           in ([], [], Nothing, Set.empty, not shouldParScat)
        ClusterRunAccum _ _ _ _ nElems _ (AccumProgram stms) ->
          let parThresh = ccParallelThreshold cfg
              shouldParAcc = ccUseParallel cfg && (nElems >= parThresh || accumStmtsParUnits cfg dEnv stms >= 2)
           in ([], [], Nothing, Set.empty, not shouldParAcc)
        ClusterContract _ _ _ _ _ spec tree nOut _ _ _ _ _ ccPatches _ ->
          let hg = fromContractSpec dEnv spec
              verts = hgVerts hg
              shouldPar = contractTreeShouldParCPU cfg hg spec (Just tree) nOut
              anyPatchPar = ccUseParallel cfg && any (\p -> spParamElems p >= ccParallelThreshold cfg) ccPatches
              rootIsFlat1D = case tree of
                CLeaf _ survLs -> not (null survLs)
                CBinary meta _ _ ->
                  let hasK = not (null (bsK meta))
                      mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
                      nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
                      kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
                      mayUseBlis = ccEnableTiling cfg && hasK && (kDim >= 4 || (mDim >= 2 && nDim >= 2 && kDim >= 2))
                   in not mayUseBlis
              outRowMajor = all (\(d, _, _) -> isNothing (digestLayoutInfo envBase (resolveA d))) writeEntries
              ptN = if null ccPatches && shouldPar && nOut > 1 && outRowMajor && rootIsFlat1D then Just nOut else Nothing
           in (extraRegion, extraRegion, ptN, Set.empty, not shouldPar && not anyPatchPar)
        ClusterRunST _ _ _ _ _ _ _ _ (STProgram stms _) _ _ _ _ _ ->
          let coop = stStmtsHasCoopWork cfg dEnv stms
           in (extraRegion <> [GMRCoopRed | coop], extraRegion <> [GMRCoopRed | coop], Nothing, Set.empty, not coop)
        ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ ->
          let coop = stStmtsHasCoopWork cfg dEnv stms
           in (extraRegion <> [GMRCoopRed | coop], extraRegion <> [GMRCoopRed | coop], Nothing, Set.empty, not coop)
        ClusterKernelPrim _ callD call _ argProls _ ->
          let noArgLay :: HNodeArgs VoidS specs -> Bool
              noArgLay HNNil = True
              noArgLay (HNCons argN rest) = isNothing (nodeLayoutInfo envBase argN) && noArgLay rest
              noOutLay :: Int -> HShapes os -> Bool
              noOutLay _ HSNil = True
              noOutLay k (HSCons _ rest) = isNothing (digestLayoutInfo envBase (kernelOutDigest callD k)) && noOutLay (k + 1) rest
              pureLead = IM.null argProls && noArgLay (kcArgs call) && noOutLay 0 (kpOutShapes (kcSpec call))
           in (extraUnbounded, extraUnbounded, Nothing, Set.empty, pureLead)
        ClusterIterate _ _ _ _ st diag _ _ _ _ mPreCP mLoopCP _ ->
          let stSize = sixEvalSize dEnv st
              diagSize = sixEvalSize dEnv diag
              parThresh = ccParallelThreshold cfg
              lp = case mLoopCP of
                Just p -> p
                Nothing -> error "clusterGridAccessCPU: ClusterIterate missing pre-planned citStepLoopPlan"
              cfgNoOv = cfg {ccCPUGridOverride = Nothing}
              isT0Only =
                stSize < parThresh
                  && diagSize < parThresh
                  && planCPUGridModeCluster cfgNoOv dEnv lp == CPUGridSerial
                  && maybe True (\pp -> planCPUGridModeCluster cfgNoOv dEnv pp == CPUGridSerial) mPreCP
           in if isT0Only
                then (extraUnbounded, extraUnbounded, Nothing, Set.empty, True)
                else (extraUnbounded <> [GMRCoopRed], extraUnbounded <> [GMRCoopRed], Nothing, Set.empty, False)
   in GridStageAccess
        { gsaReadDigs = readMap,
          gsaWriteDigs = writeMap,
          gsaExtraReads = exR,
          gsaExtraWrites = exW,
          gsaPointwiseN = mPtN,
          gsaLocalReadDigs = locReads,
          gsaThread0Only = t0Only,
          gsaBlock0Only = False
        }

execClusterPlanGridCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  ClusterPlan ->
  LowerEnv m e ->
  m ()
execClusterPlanGridCPU simdDict gctx cfg mTreeOverride plan envBase =
  let dEnv = leDimEnv envBase
      indexedClusters = zip [0 :: Int ..] (cpClusters plan)
      slotMap =
        if cgcMaxThreads gctx > 1 && length (cgcCoopSlotPhases gctx) == 4
          then assignCoopReduceSlotsCPU dEnv cfg simdDict envBase plan
          else IM.empty
      (extraBaseOff, waves) =
        planClusterWaves plan $ \exBase digMeta stepIdx cl ->
          clusterGridAccessCPU dEnv cfg simdDict exBase digMeta slotMap plan envBase stepIdx cl
      gridTag isCoop =
        "G:" <> show (cgcMaxThreads gctx, cgcBlockDim gctx, cgcCoopSlotStride gctx, isCoop)
      clusterOutlineKey (stepIdx, cl) =
        let sEnv = envBase {leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan)}
         in case cl of
              ClusterRunST _ (_ :: Proxy stA) dig _ True sh nElems _ (STProgram stms resId) inits _ [] _ _
                | IM.null inits ->
                    let resIdInt = nameId resId
                        isCoop = stStmtsHasCoopWork cfg dEnv stms && cgcMaxThreads gctx > 1
                        stPlan = analyzeSTMTabPlan stms (IM.singleton resIdInt dig)
                        hdr = gridTag isCoop <> "|ST1|" <> show (typeRep (Proxy @stA)) <> "|" <> show sh <> "|" <> show nElems
                     in fmap (\(h, _, _, _, _) -> h) (analyzeSTOutline cfg sEnv [dig] [resIdInt] stPlan stms hdr)
              ClusterRunSTMulti _ callD (STMultiCall _ stms outs) _ inits _
                | IM.null inits ->
                    let isCoop = stStmtsHasCoopWork cfg dEnv stms && cgcMaxThreads gctx > 1
                        outDs = stMultiOutDigestsList callD outs
                        outTids = stMultiOutTidsList outs
                        stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD outs)
                        hdr = gridTag isCoop <> "|STM|" <> show (length outDs) <> "|" <> stMultiOutSpecsTag dEnv outs
                     in fmap (\(h, _, _, _, _) -> h) (analyzeSTOutline cfg sEnv outDs outTids stPlan stms hdr)
              _ -> Nothing
      stMultiOutTidsList :: forall l os. STOutSpecs l os -> [Int]
      stMultiOutTidsList STONil = []
      stMultiOutTidsList (STOCons _ tid rest) = nameId tid : stMultiOutTidsList rest
      keyCounts :: Map.Map String Int
      keyCounts =
        foldl'
          (\m item -> case clusterOutlineKey item of Just k -> Map.insertWith (+) k 1 m; Nothing -> m)
          Map.empty
          indexedClusters
      shouldOutline :: forall l. String -> [STStmt l] -> Bool
      shouldOutline h stms =
        Map.findWithDefault 0 h keyCounts >= 2 || estSTStmtsWork dEnv stms >= 400
      runOne (stepIdx, cl) =
        let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
            stepEnv = envBase {leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan)}
            clSched = case ccScheduleOverride cfg of
              Just ov -> Just ov
              Nothing ->
                case Map.lookup (StepIdx stepIdx) (cpStepSchedules plan) of
                  Just s -> Just s
                  Nothing -> IM.lookup (clusterId cl) (cpSchedules plan)
            stepGctx = case IM.lookup stepIdx slotMap of
              Just s
                | cgcMaxThreads gctx > 1,
                  length (cgcCoopSlotPhases gctx) == 4 ->
                    let bankBytes = max 1 (cgcMaxThreads gctx) * cgcCoopSlotStride gctx
                     in gctx
                          { cgcCoopBuf =
                              if s == 0
                                then cgcCoopBuf gctx
                                else withJanusType @Word8 @e (ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * s * bankBytes))),
                            cgcCoopHalfBytes = bankBytes,
                            cgcCoopPhase = Just (cgcCoopSlotPhases gctx !! s)
                          }
              _ -> gctx
            runDefault = execClusterGridCPU simdDict stepGctx cfg clSched mTreeOverride stepExtraOff stepEnv cl
         in case cl of
              ClusterRunST _ (_ :: Proxy stA) dig _ True sh nElems _ (STProgram stms resId) inits _ [] _ _
                | IM.null inits,
                  let resIdInt = nameId resId
                      isCoop = stStmtsHasCoopWork cfg dEnv stms && cgcMaxThreads gctx > 1
                      stPlan = analyzeSTMTabPlan stms (IM.singleton resIdInt dig)
                      hdr = gridTag isCoop <> "|ST1|" <> show (typeRep (Proxy @stA)) <> "|" <> show sh <> "|" <> show nElems,
                  Just (h, extPs, digBinds, inpBinds, sameAl) <- analyzeSTOutline cfg stepEnv [dig] [resIdInt] stPlan stms hdr,
                  shouldOutline h stms -> do
                    let outPtrByte = withJanusType @stA @e (fromVoidPtr (toVoidPtr (lookupDigestPtr @stA dig stepEnv)) :: e (Ptr Word8))
                        extraBuf = ptrAdd (leScratch stepEnv) (fromIntegral stepExtraOff)
                        mkHEnv wOut wExtra wExts =
                          let pickW (Left _) = wOut
                              pickW (Right i) = wExts !! i
                           in LowerEnv
                                { leDimEnv = dEnv,
                                  leInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds],
                                  leScratch = wExtra,
                                  leSlots = Map.empty,
                                  leAliases = either (const emptyDigestAliases) id (digestAliasesFromMap (Map.fromList sameAl)),
                                  leRootDigest = dig,
                                  leRootOut = wOut,
                                  leExtraOuts = Map.fromList ((dig, wOut) : [(origD, pickW tgt) | (origD, tgt) <- digBinds]),
                                  leLayouts = Map.empty,
                                  leLayoutDims = Map.empty,
                                  leIxVars = IM.empty,
                                  leScalarVars = IM.empty,
                                  leScalarNodes = Map.empty,
                                  leSTRefs = IM.empty,
                                  leSTMTabs = IM.empty
                                }
                    case cgcCoop gctx of
                      Just CPUGridCoopDict | isCoop -> do
                        let ptrSlotRaw = withJanusType @(Ptr Word8) @e (fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8))
                            helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                            allPtrs = outPtrByte : extraBuf : helperCoopBuf : ptrSlotRaw : cgcBLISBuf gctx : extPs
                        withOutlinePtrs allPtrs $ \pArgs unpackPtrs ->
                          emitLocalFunArgsM_ ("tensor_grid_coop_st_" <> h)
                            ( \_ fArgs ->
                                case unpackPtrs fArgs of
                                  (wOut : wExtra : wCoop : wPtrSlot : wBLIS : wExts) -> do
                                    gctx' <- rebuildCPUGridCtx simdDict gctx wCoop wPtrSlot wBLIS
                                    let hEnv = mkHEnv wOut wExtra wExts
                                    (env', _, endSt, aliasedOuts) <- evalSTStmtsGridCPUWithPlan stPlan simdDict gctx' cfg stSyncEmpty wExtra 0 hEnv IM.empty IS.empty stms
                                    unless (IS.member resIdInt aliasedOuts) $ do
                                      when (stHasDirtyW resIdInt endSt) (gridSyncIfMulti gctx')
                                      copyFrozenMTabWithPostGrid @stA gctx' cfg resIdInt dig 0 True 0 ([] :: [SomeClusterBinding VoidS]) env' nElems
                                  _ -> error "execClusterPlanGridCPU: coop ClusterRunST outline arg mismatch"
                            )
                            pArgs
                        when (stStmtsHasReduce stms) (gridSyncIfMulti gctx)
                      _ ->
                        gridLeadOnlyNoSync gctx $
                          withOutlinePtrs (outPtrByte : extraBuf : extPs) $ \pArgs unpackPtrs ->
                            emitLocalFunArgsM_ ("tensor_grid_st_" <> h)
                              ( \_ fArgs ->
                                  case unpackPtrs fArgs of
                                    (wOut : wExtra : wExts) -> do
                                      let hEnv = mkHEnv wOut wExtra wExts
                                      (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks wExtra 0 hEnv IM.empty stms
                                      unless (IS.member resIdInt aliasedOuts) $
                                        copyFrozenMTabWithPost @stA resIdInt dig 0 True 0 ([] :: [SomeClusterBinding VoidS]) env' nElems
                                    _ -> error "execClusterPlanGridCPU: serial ClusterRunST outline arg mismatch"
                              )
                              pArgs
              ClusterRunSTMulti _ callD (STMultiCall _ stms outs) _ inits _
                | IM.null inits,
                  let isCoop = stStmtsHasCoopWork cfg dEnv stms && cgcMaxThreads gctx > 1
                      outDs = stMultiOutDigestsList callD outs
                      outTids = stMultiOutTidsList outs
                      stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD outs)
                      hdr = gridTag isCoop <> "|STM|" <> show (length outDs) <> "|" <> stMultiOutSpecsTag dEnv outs,
                  Just (h, extPs, digBinds, inpBinds, sameAl) <- analyzeSTOutline cfg stepEnv outDs outTids stPlan stms hdr,
                  shouldOutline h stms -> do
                    let lookupOutBytes :: forall l os. Int -> STOutSpecs l os -> [e (Ptr Word8)]
                        lookupOutBytes _ STONil = []
                        lookupOutBytes !k (STOCons (_ :: SIx j) _ rest) =
                          let d = stMultiOutDigest callD k
                              r = resolveEnvAlias (leAliases stepEnv) d
                              p =
                                if r == resolveEnvAlias (leAliases stepEnv) (leRootDigest stepEnv)
                                  then leRootOut stepEnv
                                  else case Map.lookup r (leExtraOuts stepEnv) of
                                    Just ep -> ep
                                    Nothing -> case Map.lookup r (leSlots stepEnv) of
                                      Just slot -> ptrAdd (leScratch stepEnv) (fromIntegral (bsOffsetBytes slot))
                                      Nothing -> error "execClusterPlanGridCPU: missing ClusterRunSTMulti output buffer"
                           in p : lookupOutBytes (k + 1) rest
                        outPtrs = lookupOutBytes 0 outs
                        extraBuf = ptrAdd (leScratch stepEnv) (fromIntegral stepExtraOff)
                        nOuts = length outDs
                        mkHEnv wOuts wExtra wExts =
                          let pickW (Left i) = wOuts !! i
                              pickW (Right i) = wExts !! i
                              (rDig, rOut) = case zip outDs wOuts of
                                (p : _) -> p
                                [] -> (callD, wExtra)
                           in LowerEnv
                                { leDimEnv = dEnv,
                                  leInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds],
                                  leScratch = wExtra,
                                  leSlots = Map.empty,
                                  leAliases = either (const emptyDigestAliases) id (digestAliasesFromMap (Map.fromList sameAl)),
                                  leRootDigest = rDig,
                                  leRootOut = rOut,
                                  leExtraOuts = Map.fromList (zip outDs wOuts <> [(origD, pickW tgt) | (origD, tgt) <- digBinds]),
                                  leLayouts = Map.empty,
                                  leLayoutDims = Map.empty,
                                  leIxVars = IM.empty,
                                  leScalarVars = IM.empty,
                                  leScalarNodes = Map.empty,
                                  leSTRefs = IM.empty,
                                  leSTMTabs = IM.empty
                                }
                    case cgcCoop gctx of
                      Just CPUGridCoopDict | isCoop -> do
                        let ptrSlotRaw = withJanusType @(Ptr Word8) @e (fromVoidPtr (toVoidPtr (cgcPtrSlot gctx)) :: e (Ptr Word8))
                            helperCoopBuf = ptrAdd (cgcCoopBuf gctx) (fromIntegral (2 * cgcCoopHalfBytes gctx))
                            allPtrs = outPtrs <> (extraBuf : helperCoopBuf : ptrSlotRaw : cgcBLISBuf gctx : extPs)
                        withOutlinePtrs allPtrs $ \pArgs unpackPtrs ->
                          emitLocalFunArgsM_ ("tensor_grid_coop_stm_" <> h)
                            ( \_ fArgs ->
                                let ws = unpackPtrs fArgs
                                    (wOuts, restW) = splitAt nOuts ws
                                 in case restW of
                                      (wExtra : wCoop : wPtrSlot : wBLIS : wExts) -> do
                                        gctx' <- rebuildCPUGridCtx simdDict gctx wCoop wPtrSlot wBLIS
                                        let hEnv = mkHEnv wOuts wExtra wExts
                                        (env', _, endSt, aliasedOuts) <- evalSTStmtsGridCPUWithPlan stPlan simdDict gctx' cfg stSyncEmpty wExtra 0 hEnv IM.empty IS.empty stms
                                        when (stMultiOutsNeedCopy aliasedOuts outs) $ do
                                          when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) outs) (gridSyncIfMulti gctx')
                                          copySTMultiOutsGrid gctx' cfg aliasedOuts callD outs env'
                                      _ -> error "execClusterPlanGridCPU: coop ClusterRunSTMulti outline arg mismatch"
                            )
                            pArgs
                        when (stStmtsHasReduce stms) (gridSyncIfMulti gctx)
                      _ ->
                        gridLeadOnlyNoSync gctx $
                          withOutlinePtrs (outPtrs <> (extraBuf : extPs)) $ \pArgs unpackPtrs ->
                            emitLocalFunArgsM_ ("tensor_grid_stm_" <> h)
                              ( \_ fArgs ->
                                  let ws = unpackPtrs fArgs
                                      (wOuts, restW) = splitAt nOuts ws
                                   in case restW of
                                        (wExtra : wExts) -> do
                                          let hEnv = mkHEnv wOuts wExtra wExts
                                          (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks wExtra 0 hEnv IM.empty stms
                                          copySTMultiOutsCPU aliasedOuts callD outs env'
                                        _ -> error "execClusterPlanGridCPU: serial ClusterRunSTMulti outline arg mismatch"
                              )
                              pArgs
              _ -> runDefault
   in execGridWaves (gridSyncIfMulti gctx) runOne waves

--------------------------------------------------------------------------------
-- 8. Single-Launch C Runners & Source Inspection (1 .c, 1 .so, 1 Launch!)
--------------------------------------------------------------------------------

repackPreparedGrid :: CompileConfig -> DimEnv -> PreparedNode i a -> (PreparedNode i a, CPUGridMode, Int, Int, Bool)
repackPreparedGrid cfg dEnv (PreparedNode cplan0 extraBase0 mRaw) =
  let mode = planCPUGridModeCluster cfg dEnv cplan0
      (cplan, extraBaseOff) =
        if mode /= CPUGridSerial && not (cpIsWavePacked cplan0)
          then
            let cp' = repackClusterPlanWavefront dEnv cplan0
                allSlots = Map.elems (cpSlots cp') <> concatMap Map.elems (IM.elems (cpStepSlots cp'))
                interPeak = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
             in (cp', align64 interPeak)
          else (cplan0, extraBase0)
      maxMon = clusterPlanMaxMonoidBytes cfg dEnv cplan
   in (PreparedNode cplan extraBaseOff mRaw, mode, cpScratchBytes cplan, maxMon, cpIsStatic cplan)

peelPassthroughInput :: RawNode n j b -> Maybe Text.Text
peelPassthroughInput = \case
  NInput _ nm _ -> Just nm
  NAnnotate _ _ inner -> peelPassthroughInput inner
  NReindex _ (MorphIso iso) inner | isOrdinalIdentityIso iso -> peelPassthroughInput inner
  _ -> Nothing

runPreparedInsideGrid ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  Maybe (RawNode VoidS i a) ->
  PreparedNode i a ->
  InputMap e ->
  e (Ptr Word8) -> -- scratchPtr
  e (Ptr Word8) -> -- rootOutPtr
  m ()
runPreparedInsideGrid simdDict gctx cfg mTreeOverride dEnv mRawRoot prep inputs scratchPtr rootOutPtr =
  runPreparedInsideGridWithScalars simdDict gctx cfg mTreeOverride dEnv mRawRoot prep inputs Map.empty scratchPtr rootOutPtr

runPreparedInsideGridWithScalars ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUSIMDDict m e ->
  CPUGridCtx m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  Maybe (RawNode VoidS i a) ->
  PreparedNode i a ->
  InputMap e ->
  Map.Map Digest (SomeExp e) -> -- scalar node overrides (e.g. iterate step t)
  e (Ptr Word8) -> -- scratchPtr
  e (Ptr Word8) -> -- rootOutPtr
  m ()
runPreparedInsideGridWithScalars simdDict gctx cfg mTreeOverride dEnv mRawRoot (PreparedNode cplan _ mPrepRaw) inputs scNodes scratchPtr rootOutPtr =
  let rawInputs =
        Map.map
          (\(SomeTensorView (tv :: TensorView e s b)) -> withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv))))
          inputs
      sliceOutMap =
        Map.fromList
          [ (dig, if byteOff == 0 then rootOutPtr else ptrAdd rootOutPtr (fromIntegral byteOff))
            | (dig, (outIdx, byteOff)) <- Map.toList (cpOutputSlices cplan),
              outIdx == 0
          ]
      env =
        LowerEnv
          { leDimEnv = dEnv,
            leInputs = rawInputs,
            leScratch = scratchPtr,
            leSlots = cpSlots cplan,
            leAliases = cpAliases cplan,
            leRootDigest = cpRootDigest cplan,
            leRootOut = rootOutPtr,
            leExtraOuts = sliceOutMap,
            leLayouts = cpLayouts cplan,
            leLayoutDims = cpLayoutDims cplan,
            leIxVars = IM.empty,
            leScalarVars = IM.empty,
            leScalarNodes = scNodes,
            leSTRefs = IM.empty,
            leSTMTabs = IM.empty
          }
      mEffRoot = case mRawRoot of Just r -> Just r; Nothing -> mPrepRaw
   in if null (cpClusters cplan)
        then case mEffRoot >>= \rr -> (,) rr <$> peelPassthroughInput rr of
          Just (rr, nm) ->
            let nEl = sixEvalSize dEnv (rawNodeShape rr)
                srcRaw = Map.findWithDefault (error ("runPreparedInsideGrid: missing passthrough input " <> Text.unpack nm)) nm rawInputs
             in withJanusType @a @e $
                  gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                    copySlice (fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr a)) (fromVoidPtr (toVoidPtr rootOutPtr) :: e (Ptr a)) lo hi
          Nothing -> pure ()
        else execClusterPlanGridCPU simdDict gctx cfg mTreeOverride cplan env

-- | Host wrapper for a single-output tensor graph emitting strictly ONE
-- 'emitAbtGridLaunchCSE' call.
buildSingleGridHost ::
  forall t i a.
  ( t ~ LinuxX86_64
  , IxSet i
  , TensorScalar a
  ) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  RawNode VoidS i a ->
  JanusCT t (Ptr (Ptr Word8)) ->
  JanusCT t (Ptr Word8) ->
  JanusCMT t ()
buildSingleGridHost cfg mTreeOverride dEnv inputSpecs rawNode inPtrArr outRaw = do
  let prep0 = prepareNodeCPUWithTree cfg mTreeOverride dEnv rawNode
      (prep@(PreparedNode cplan _ _), mode, baseSc, maxMon, isStatic) = repackPreparedGrid cfg dEnv prep0
      maxT = modeMaxThreads mode
      blisSlotB = clusterPlanBLISSlotBytes cfg dEnv mode cplan
      (coopOff, slotStride, ptrSlotOff, blisOff, blisSlot, totalSc) = computeGridScratchLayout baseSc maxT maxMon blisSlotB
  dims <- resolveLaunchDimsC mode
  withScratchBytes (hostScratchPolicy (ccScratchPolicy cfg)) isStatic totalSc Nothing $ \scratchPtr ->
    emitAbtGridLaunchCSEWithHints
      "tensor"
      dims
      (cpuGridSyncHints mode)
      (LACons inPtrArr (LACons outRaw (LACons scratchPtr LANil)))
      $ \(LACons gInArr (LACons gOutRaw (LACons gScratch LANil))) -> do
        gctx <- mkCPUGridCtx (HasCPUSIMD CPUFastGeneric) mode gScratch coopOff slotStride ptrSlotOff blisOff blisSlot
        inMap <- buildCInputMap inputSpecs gInArr
        runPreparedInsideGrid (HasCPUSIMD CPUFastGeneric) gctx cfg mTreeOverride dEnv (Just rawNode) prep inMap gScratch gOutRaw

buildSingleGridHostPortable ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  RawNode VoidS i a ->
  JanusCT PortableC (Ptr (Ptr Word8)) ->
  JanusCT PortableC (Ptr Word8) ->
  JanusCMT PortableC ()
buildSingleGridHostPortable cfg mTreeOverride dEnv inputSpecs rawNode inPtrArr outRaw = do
  let prep0 = prepareNodeCPUWithTree cfg mTreeOverride dEnv rawNode
      (prep@(PreparedNode cplan _ _), mode, baseSc, maxMon, isStatic) = repackPreparedGrid cfg dEnv prep0
      maxT = modeMaxThreads mode
      blisSlotB = clusterPlanBLISSlotBytes cfg dEnv mode cplan
      (coopOff, slotStride, ptrSlotOff, blisOff, blisSlot, totalSc) = computeGridScratchLayout baseSc maxT maxMon blisSlotB
  dims <- resolveLaunchDimsC mode
  withScratchBytes (hostScratchPolicy (ccScratchPolicy cfg)) isStatic totalSc Nothing $ \scratchPtr ->
    emitAbtGridLaunchCSEWithHints
      "tensor_portable"
      dims
      (cpuGridSyncHints mode)
      (LACons inPtrArr (LACons outRaw (LACons scratchPtr LANil)))
      $ \(LACons gInArr (LACons gOutRaw (LACons gScratch LANil))) -> do
        gctx <- mkCPUGridCtx NoCPUSIMD mode gScratch coopOff slotStride ptrSlotOff blisOff blisSlot
        inMap <- buildCInputMap inputSpecs gInArr
        runPreparedInsideGrid NoCPUSIMD gctx cfg mTreeOverride dEnv (Just rawNode) prep inMap gScratch gOutRaw

-- | Compile and execute a @Janus.Tensor@ program via single-launch Argobots
-- CUDA-emulating x86-64 C (1 @.c@ file, 1 @.so@ file, 1 @janus_abt_launch_grid@).
-- | Auto-probe live host 'CPUProfile' (or load from @JANUS_HW_PROFILE@ when
-- set) whenever the caller left 'ccHardwareProfile' at static 'defaultCPUProfile'.
resolveHostCompileConfig :: CompileConfig -> IO CompileConfig
resolveHostCompileConfig cfg
  | ccHardwareProfile cfg == defaultCPUProfile = do
      mEnv <- resolveEnvMachineProfile
      hp <- case mEnv of
        Just mp | mpCPU mp /= defaultCPUProfile -> pure (mpCPU mp)
        _ -> observeDefaultCPUProfile
      let ilp0 = ccILPConfig cfg
          ilp1 =
            if ilpHardwareProfile ilp0 == HWProfileCPU defaultCPUProfile
              then ilp0 {ilpHardwareProfile = HWProfileCPU hp}
              else ilp0
      pure cfg {ccHardwareProfile = hp, ccILPConfig = ilp1}
  | otherwise = pure cfg

evalTensorCWithTreeGrid ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCWithTreeGrid buildCfg cfg0 mTreeOverride dEnv hostInputs tab = do
  cfg <- resolveHostCompileConfig cfg0
  let nOut = sixEvalSize dEnv (six @i)
      inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      rawNode = buildNode (materialize tab)
      semKey =
        intercalate
          "|"
          [ "evalTensorCWithTree-v3-abtgrid",
            BS8.unpack (B16.encode (getDigest (rawNodeDigest rawNode))),
            show (six @i),
            show (typeRep (Proxy @a)),
            show [(nm, show sh, show (typeRep pb)) | (nm, SomeSIxSpec sh pb) <- inputSpecs],
            show (Map.toAscList dEnv),
            show mTreeOverride,
            compileConfigCacheKey cfg
          ]
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @(Ptr Word8) (max 1 (length inPtrs)) $ \ptrArr -> do
      forM_ (zip [0 :: Int ..] (map snd inPtrs)) $ \(k, p) ->
        pokeElemOff @IO @Identity (Identity ptrArr) (Identity (castPtr p)) (Identity (fromIntegral k))
      allocaAligned @a (max 1 nOut) $ \outP -> do
        let hostProg = buildSingleGridHost @LinuxX86_64 cfg mTreeOverride dEnv inputSpecs rawNode
        withJanusAbtGridCachedByKey @LinuxX86_64 semKey buildCfg hostProg (\fn -> fn ptrArr (castPtr outP))
        VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Compile and execute a @Janus.Tensor@ program via portable C99 single-launch
-- Argobots grid.
evalTensorCPortableGrid ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCPortableGrid buildCfg cfg dEnv hostInputs tab = do
  let nOut = sixEvalSize dEnv (six @i)
      inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      rawNode = buildNode (materialize tab)
      semKey =
        intercalate
          "|"
          [ "evalTensorCPortable-v3-abtgrid",
            BS8.unpack (B16.encode (getDigest (rawNodeDigest rawNode))),
            show (six @i),
            show (typeRep (Proxy @a)),
            show [(nm, show sh, show (typeRep pb)) | (nm, SomeSIxSpec sh pb) <- inputSpecs],
            show (Map.toAscList dEnv),
            compileConfigCacheKey cfg
          ]
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @(Ptr Word8) (max 1 (length inPtrs)) $ \ptrArr -> do
      forM_ (zip [0 :: Int ..] (map snd inPtrs)) $ \(k, p) ->
        pokeElemOff @IO @Identity (Identity ptrArr) (Identity (castPtr p)) (Identity (fromIntegral k))
      allocaAligned @a (max 1 nOut) $ \outP -> do
        let hostProg = buildSingleGridHostPortable cfg Nothing dEnv inputSpecs rawNode
        withJanusAbtGridCachedByKey @PortableC semKey buildCfg hostProg (\fn -> fn ptrArr (castPtr outP))
        VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Render the single-launch x86-64 Argobots grid C source code for a tensor program.
showTensorCGrid ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorCGrid cfg dEnv inputSpecs fnName tab =
  let rawNode = buildNode (materialize tab)
   in showJanusAbtGrid @LinuxX86_64 fnName (buildSingleGridHost @LinuxX86_64 cfg Nothing dEnv inputSpecs rawNode)

-- | Render the single-launch portable C99 Argobots grid source code for a tensor program.
showTensorCPortableGrid ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorCPortableGrid cfg dEnv inputSpecs fnName tab =
  let rawNode = buildNode (materialize tab)
   in showJanusAbtGrid @PortableC fnName (buildSingleGridHostPortable cfg Nothing dEnv inputSpecs rawNode)

-- | Compiled native x86-64 single-launch Argobots grid multi-output evaluator.
evalMultiTensorCGrid ::
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorCGrid _ _ _ _ [] = pure []
evalMultiTensorCGrid buildCfg cfg0 dEnv hostInputs nodes = do
  cfg <- resolveHostCompileConfig cfg0
  let inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      semKey =
        intercalate
          "|"
          [ "evalMultiTensorC-v3-abtgrid",
            show
              [ (BS8.unpack (B16.encode (getDigest (rawNodeDigest n))), show (rawNodeShape n), show (typeRep (Proxy @b)))
                | SomeRawNode (n :: RawNode VoidS sh b) <- nodes
              ],
            show [(nm, show sh, show (typeRep pb)) | (nm, SomeSIxSpec sh pb) <- inputSpecs],
            show (Map.toAscList dEnv),
            compileConfigCacheKey cfg
          ]
      hostProg ::
        JanusCT LinuxX86_64 (Ptr (Ptr Word8)) ->
        JanusCT LinuxX86_64 (Ptr (Ptr Word8)) ->
        JanusCMT LinuxX86_64 ()
      hostProg pInArr pOutArr = do
            let ilpCfg =
                  (ccILPConfig cfg)
                    { ilpExecMode = ExecGrid,
                      ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
                      ilpPrecisionPolicy = ccPrecisionPolicy cfg,
                      ilpUseParallel = ccUseParallel cfg
                    }
                cplan0 = optimizeMultiToClusterPlan ilpCfg (ccPlanConfig cfg) dEnv nodes
                mode = planCPUGridModeCluster cfg dEnv cplan0
                cplan =
                  if mode /= CPUGridSerial && not (cpIsWavePacked cplan0)
                    then repackClusterPlanWavefront dEnv cplan0
                    else cplan0
                maxT = modeMaxThreads mode
                maxMon = clusterPlanMaxMonoidBytes cfg dEnv cplan
                blisSlotB = clusterPlanBLISSlotBytes cfg dEnv mode cplan
                (coopOff, slotStride, ptrSlotOff, blisOff, blisSlot, totalSc) = computeGridScratchLayout (cpScratchBytes cplan) maxT maxMon blisSlotB
                resolveA = resolveDigestAlias (cpAliases cplan)
                producedSet = Set.fromList [resolveA d | cl <- cpClusters cplan, (d, _, _) <- clusterManifestOutputs cl]
                sliceIdxSet = IS.fromList [oi | (_, (oi, _)) <- Map.toList (cpOutputSlices cplan)]
            dims <- resolveLaunchDimsC mode
            withScratchBytes (hostScratchPolicy (ccScratchPolicy cfg)) (cpIsStatic cplan) totalSc Nothing $ \scratchPtr ->
              emitAbtGridLaunchCSEWithHints
                "tensor_multi_ilp"
                dims
                (cpuGridSyncHints mode)
                (LACons pInArr (LACons pOutArr (LACons scratchPtr LANil)))
                $ \(LACons gInArr (LACons gOutArr (LACons gScratch LANil))) -> do
                  gctx <- mkCPUGridCtx (HasCPUSIMD CPUFastGeneric) mode gScratch coopOff slotStride ptrSlotOff blisOff blisSlot
                  inMap <- buildCInputMap inputSpecs gInArr
                  let rawInputs =
                        Map.map
                          (\(SomeTensorView (tv :: TensorView (JanusAbtGridCCSE LinuxX86_64) s b)) -> withJanusType @b @(JanusAbtGridCCSE LinuxX86_64) (fromVoidPtr (toVoidPtr (tvPtr tv))))
                          inMap
                  outViews <-
                    mapM
                      ( \(idx, sn@(SomeRawNode (n :: RawNode VoidS sh b))) ->
                          withJanusType @b @(JanusAbtGridCCSE LinuxX86_64) $ do
                            rawP <- peekElemOff gOutArr (fromIntegral idx)
                            pure (sn, SomeTensorView (mkTensorView (rawNodeShape n) (fromVoidPtr (toVoidPtr rawP) :: JanusAbtGridCCSE LinuxX86_64 (Ptr b))))
                      )
                      (zip [0 :: Int ..] nodes)
                  let outPairs =
                        [ ( outDig,
                            withJanusType @b @(JanusAbtGridCCSE LinuxX86_64) (fromVoidPtr (toVoidPtr (tvPtr tv)))
                          )
                          | (outDig, (_, SomeTensorView (tv :: TensorView (JanusAbtGridCCSE LinuxX86_64) s b))) <- zip (cpOutputList cplan) outViews
                        ]
                      (primaryDig, primaryPtr) = case outPairs of
                        (p : _) -> p
                        [] -> error "evalMultiTensorCGrid: impossible"
                      outPtrVec = IM.fromList (zip [0 :: Int ..] (map snd outPairs))
                      sliceOutPairs =
                        [ (dig, if byteOff == 0 then baseP else ptrAdd baseP (fromIntegral byteOff))
                          | (dig, (outIdx, byteOff)) <- Map.toList (cpOutputSlices cplan),
                            Just baseP <- [IM.lookup outIdx outPtrVec]
                        ]
                      firstOutPairs =
                        Map.toList $
                          foldl (\m (d, p) -> Map.insertWith (\_ old -> old) (resolveA d) p m) Map.empty outPairs
                      extraOutMap =
                        Map.union
                          (foldl (\m (d, p) -> Map.insertWith (\_ old -> old) d p m) Map.empty outPairs)
                          (Map.fromList (firstOutPairs <> sliceOutPairs))
                      env =
                        LowerEnv
                          { leDimEnv = dEnv,
                            leInputs = rawInputs,
                            leScratch = gScratch,
                            leSlots = cpSlots cplan,
                            leAliases = cpAliases cplan,
                            leRootDigest = primaryDig,
                            leRootOut = primaryPtr,
                            leExtraOuts = extraOutMap,
                            leLayouts = cpLayouts cplan,
                            leLayoutDims = cpLayoutDims cplan,
                            leIxVars = IM.empty,
                            leScalarVars = IM.empty,
                            leScalarNodes = Map.empty,
                            leSTRefs = IM.empty,
                            leSTMTabs = IM.empty
                          }
                  execClusterPlanGridCPU (HasCPUSIMD CPUFastGeneric) gctx cfg Nothing cplan env
                  copyDupOrInputGrid dEnv gctx rawInputs resolveA producedSet sliceIdxSet [(rn, sv, d) | ((rn, sv), d) <- zip outViews (cpOutputList cplan)]
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @(Ptr Word8) (max 1 (length inPtrs)) $ \inPtrArr -> do
      forM_ (zip [0 :: Int ..] (map snd inPtrs)) $ \(k, p) ->
        pokeElemOff @IO @Identity (Identity inPtrArr) (Identity (castPtr p)) (Identity (fromIntegral k))
      withMultiOutBuffers dEnv nodes $ \outBufs ->
        allocaAligned @(Ptr Word8) (max 1 (length outBufs)) $ \outPtrArr -> do
          forM_ (zip [0 :: Int ..] (map snd outBufs)) $ \(k, p) ->
            pokeElemOff @IO @Identity (Identity outPtrArr) (Identity p) (Identity (fromIntegral k))
          withJanusAbtGridCachedByKey @LinuxX86_64 semKey buildCfg hostProg (\fn -> fn inPtrArr outPtrArr)
          readMultiOutBuffers dEnv outBufs

-- | Single-launch Argobots grid iterative step driver (1 @.c@, 1 @.so@, 1
-- @janus_abt_launch_grid@ covering ALL @nSteps@ iterations!).
evalIterateCGrid ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  Set.Set Text.Text ->
  (Text.Text, Text.Text, Text.Text) -> -- (tName, ctxName, stateName)
  Int -> -- stSize
  Int -> -- diagSize
  Int64 -> -- nSteps
  RawNode VoidS (IxSum st diag) a ->
  Ptr a -> -- ctxPtr
  Ptr a -> -- initPtr
  Ptr a -> -- finalPtr
  Ptr a -> -- diagsPtr
  IO ()
evalIterateCGrid buildCfg cfg0 dEnv varIns (tName, ctxName, stName) stSize diagSize nSteps rawNode ctxPtr initPtr finalPtr diagsPtr = do
  cfg <- resolveHostCompileConfig cfg0
  let semKey =
        intercalate
          "|"
          [ "evalIterateCGrid-v3-abtgrid",
            BS8.unpack (B16.encode (getDigest (rawNodeDigest rawNode))),
            show (six @ctx),
            show (six @st),
            show (six @diag),
            show (typeRep (Proxy @a)),
            show (Map.toAscList dEnv),
            compileConfigCacheKey cfg
          ]
      prep0 = prepareNodeCPU cfg dEnv rawNode
      (prep@(PreparedNode cplanIter _ _), mode, baseSubSc0, maxMon, isStatic) = repackPreparedGrid cfg dEnv prep0
      (mPrePrep, loopPrep) = case splitPreparedNodeInvariant varIns prep of
        Just (preP, lpP) -> (Just preP, lpP)
        Nothing -> (Nothing, prep)
      maxT = modeMaxThreads mode
      blisSlotB = clusterPlanBLISSlotBytes cfg dEnv mode cplanIter
      baseSubSc = max baseSubSc0 (max (maybe 0 preparedScratchBytes mPrePrep) (preparedScratchBytes loopPrep))
      bufBytes = align64 (max 1 (stSize + diagSize) * sizeOf (undefined :: a))
      bufAOff = align64 baseSubSc
      bufBOff = bufAOff + bufBytes
      tBoxOff = bufBOff + bufBytes
      afterIterOff = tBoxOff + 64
      (coopOff, slotStride, ptrSlotOff, blisOff, blisSlot, totalSc) = computeGridScratchLayout afterIterOff maxT maxMon blisSlotB
      hostProg ::
        JanusCT LinuxX86_64 Int64 ->
        JanusCT LinuxX86_64 (Ptr a) ->
        JanusCT LinuxX86_64 (Ptr a) ->
        JanusCT LinuxX86_64 (Ptr a) ->
        JanusCT LinuxX86_64 (Ptr a) ->
        JanusCMT LinuxX86_64 ()
      hostProg nStepsE ctxP initP finalP diagsP =
        withJanusType @a @(JanusCT LinuxX86_64) $ do
          dims <- resolveLaunchDimsC mode
          withScratchBytes (hostScratchPolicy (ccScratchPolicy cfg)) isStatic totalSc Nothing $ \scratchPtr ->
            emitAbtGridLaunchCSEWithHints
              "tensor_iterate"
              dims
              (cpuGridSyncHints mode)
              (LACons nStepsE (LACons ctxP (LACons initP (LACons finalP (LACons diagsP (LACons scratchPtr LANil))))))
              $ \(LACons gNSteps (LACons gCtxP (LACons gInitP (LACons gFinalP (LACons gDiagsP (LACons gScratch LANil)))))) ->
                withJanusType @a @(JanusAbtGridCCSE LinuxX86_64) $
                  withJanusType @Int64 @(JanusAbtGridCCSE LinuxX86_64) $
                    withJanusType @(Ptr Word8) @(JanusAbtGridCCSE LinuxX86_64) $ do
                      gctx <- mkCPUGridCtx (HasCPUSIMD CPUFastGeneric) mode gScratch coopOff slotStride ptrSlotOff blisOff blisSlot
                      let bufARaw = ptrAdd gScratch (fromIntegral bufAOff)
                          bufBRaw = ptrAdd gScratch (fromIntegral bufBOff)
                          tBoxRaw = ptrAdd gScratch (fromIntegral tBoxOff)
                          bufA = fromVoidPtr (toVoidPtr bufARaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr a)
                          tBox = fromVoidPtr (toVoidPtr tBoxRaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr Int64)
                          stE = fromIntegral stSize :: JanusAbtGridCCSE LinuxX86_64 Int64
                          diagE = fromIntegral diagSize :: JanusAbtGridCCSE LinuxX86_64 Int64
                          mStepScalarDigs = iterStepScalarDigestsByName tName rawNode
                          mkStepInputs curRaw =
                            let curP = fromVoidPtr (toVoidPtr curRaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr a)
                             in Map.fromList
                                  [ (tName, SomeTensorView (mkTensorView SIxUnit tBox)),
                                    (ctxName, SomeTensorView (mkTensorView (six @ctx) gCtxP)),
                                    (stName, SomeTensorView (mkTensorView (six @st) curP))
                                  ]
                          parRange nInt body =
                            let nE = fromIntegral nInt :: JanusAbtGridCCSE LinuxX86_64 Int64
                             in if cpuShouldParFor cfg nInt 2
                                  then gridRangeNoSync gctx 0 nE body
                                  else gridLeadOnlyNoSync gctx (body 0 nE)
                      when (stSize > 0) $
                        parRange stSize $ \lo hi -> copySlice gInitP bufA lo hi
                      case mPrePrep of
                        Just prePrep ->
                          whenM_ (gNSteps `gt` 0) $
                            runPreparedInsideGridWithScalars (HasCPUSIMD CPUFastGeneric) gctx cfg Nothing dEnv Nothing prePrep (mkStepInputs bufARaw) Map.empty gScratch bufBRaw
                        Nothing -> pure ()
                      gridSyncIfMulti gctx
                      curRef <- newRef bufARaw
                      nxtRef <- newRef bufBRaw
                      rangeM 0 gNSteps $ \t -> do
                        stepScalars <- case mStepScalarDigs of
                          Just digs ->
                            pure (Map.fromSet (\_ -> SomeExp t) digs)
                          Nothing -> do
                            gridLeadOnlySync gctx (pokeElemOff tBox t (0 :: JanusAbtGridCCSE LinuxX86_64 Int64))
                            pure Map.empty
                        curRaw <- readRef curRef
                        nxtRaw <- readRef nxtRef
                        runPreparedInsideGridWithScalars (HasCPUSIMD CPUFastGeneric) gctx cfg Nothing dEnv (Just rawNode) loopPrep (mkStepInputs curRaw) stepScalars gScratch nxtRaw
                        gridSyncIfMulti gctx
                        when (diagSize > 0) $ do
                          let nxtP = fromVoidPtr (toVoidPtr nxtRaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr a)
                              rowBase = t * diagE
                          parRange diagSize $ \kLo kHi ->
                            rangeM kLo kHi $ \k -> do
                              v <- peekElemOff nxtP (stE + k)
                              pokeElemOff gDiagsP v (rowBase + k)
                        writeRef curRef nxtRaw
                        writeRef nxtRef curRaw
                      finRaw <- readRef curRef
                      let finP = fromVoidPtr (toVoidPtr finRaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr a)
                      when (stSize > 0) $
                        parRange stSize $ \lo hi -> copySlice finP gFinalP lo hi
  withJanusAbtGridCachedByKey @LinuxX86_64 semKey buildCfg hostProg (\fn -> fn nSteps ctxPtr initPtr finalPtr diagsPtr)

--------------------------------------------------------------------------------
-- 9. Direct In-Janus Lowering & Host Evaluators (Unified Grid Engine)
--------------------------------------------------------------------------------

copyDupOrInputGrid ::
  forall m e.
  (CmdParWorker m e) =>
  DimEnv ->
  CPUGridCtx m e ->
  Map.Map Text.Text (e (Ptr Word8)) ->
  (Digest -> Digest) ->
  Set.Set Digest ->
  IS.IntSet ->
  [(SomeRawNode, SomeTensorView e, Digest)] ->
  m ()
copyDupOrInputGrid dEnv gctx rawInputs resolveD producedSet sliceIdxSet items =
  withJanusType @Word8 @e (go False Map.empty (zip [0 :: Int ..] items))
  where
    go :: (JanusTyped e Word8) => Bool -> Map.Map Digest (e (Ptr Word8)) -> [(Int, (SomeRawNode, SomeTensorView e, Digest))] -> m ()
    go _ _ [] = pure ()
    go didSync seen ((idx, (SomeRawNode (n :: RawNode VoidS nSh nA), SomeTensorView (tv :: TensorView e vSh vA), dig)) : rest) = do
      let canonD = resolveD dig
          nEl = sixEvalSize dEnv (rawNodeShape n)
          dstRaw :: e (Ptr Word8)
          dstRaw = withJanusType @vA @e (fromVoidPtr (toVoidPtr (tvPtr tv)))
      didSync' <- case Map.lookup canonD seen of
        Just firstRaw -> do
          when (nEl > 0 && not didSync) (gridSyncIfMulti gctx)
          when (nEl > 0) $
            withJanusType @vA @e $
              let srcP = fromVoidPtr (toVoidPtr firstRaw) :: e (Ptr vA)
               in gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                    copySlice srcP (tvPtr tv) lo hi
          pure (didSync || nEl > 0)
        Nothing -> do
          when (nEl > 0 && not (Set.member canonD producedSet) && not (IS.member idx sliceIdxSet)) $
            case peelPassthroughInput n of
              Just nm ->
                let srcRaw =
                      Map.findWithDefault
                        (error ("copyDupOrInputGrid: missing passthrough input " <> Text.unpack nm))
                        nm
                        rawInputs
                 in withJanusType @vA @e $
                      let srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr vA)
                       in gridRangeNoSync gctx 0 (fromIntegral nEl) $ \lo hi ->
                            copySlice srcP (tvPtr tv) lo hi
              Nothing -> pure ()
          pure didSync
      let seen' = Map.insertWith (\_ old -> old) canonD dstRaw seen
      go didSync' seen' rest

lowerPreparedNodeCPUWithSIMD ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  InputMap e ->
  Maybe (e (Ptr Word8)) ->
  PreparedNode i a ->
  TensorView e i a ->
  m ()
lowerPreparedNodeCPUWithSIMD simdDict cfg mTreeOverride dEnv inputs mCallerScratch prep@(PreparedNode cplan _ mRaw) outView =
  withJanusType @a @e $
    withJanusType @Word8 @e $
      withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) mCallerScratch $ \scratchPtr -> do
        let fjWorkers = case simdDict of
              HasCPUSIMD CPUFastGeneric | ccUseParallel cfg -> max 1 (cpuNumCores (ccHardwareProfile cfg))
              _ -> 1
            gctx = mkForkJoinCPUGridCtx fjWorkers simdDict scratchPtr
            rootOutPtr = fromVoidPtr (toVoidPtr (tvPtr outView)) :: e (Ptr Word8)
        runPreparedInsideGrid simdDict gctx cfg mTreeOverride dEnv mRaw prep inputs scratchPtr rootOutPtr

-- | Lower a pre-built 'PreparedNode' into caller-supplied input\/output views
-- (polymorphic over any 'CmdParWorker', including 'PortableC').
lowerPreparedNodeCPU ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  InputMap e ->
  Maybe (e (Ptr Word8)) ->
  PreparedNode i a ->
  TensorView e i a ->
  m ()
lowerPreparedNodeCPU = lowerPreparedNodeCPUWithSIMD NoCPUSIMD

-- | Lower a pre-built 'PreparedNode' with explicit AVX2\/SSE2 BLIS SIMD
-- microkernels ('CmdParSIMDWorker': 'IO', 'LinuxX86_64CMCSE', 'CUDADejaFuM').
lowerPreparedNodeCPUSIMD ::
  forall i a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  InputMap e ->
  Maybe (e (Ptr Word8)) ->
  PreparedNode i a ->
  TensorView e i a ->
  m ()
lowerPreparedNodeCPUSIMD = lowerPreparedNodeCPUWithSIMD (HasCPUSIMD CPUFastGeneric)

-- | Lower a pre-built 'PreparedNode' on concrete 'IO' \/ 'Identity' using the
-- zero-allocation unboxed fast-path evaluator when applicable.
lowerPreparedNodeCPUIO ::
  forall i a.
  (TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  InputMap Identity ->
  Maybe (Identity (Ptr Word8)) ->
  PreparedNode i a ->
  TensorView Identity i a ->
  IO ()
lowerPreparedNodeCPUIO = lowerPreparedNodeCPUWithSIMD (HasCPUSIMD CPUFastIO)

lowerNodeCPUWithOverride ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  InputMap e ->
  Maybe (e (Ptr Word8)) ->
  RawNode VoidS i a ->
  TensorView e i a ->
  m ()
lowerNodeCPUWithOverride cfg mTreeOverride dEnv inputs mCallerScratch rawRoot outView =
  let prep@(PreparedNode cplan _ _) = prepareNodeCPUWithTree cfg mTreeOverride dEnv rawRoot
   in withJanusType @a @e $
        withJanusType @Word8 @e $
          withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) mCallerScratch $ \scratchPtr -> do
            let gctx = mkSerialCPUGridCtx NoCPUSIMD scratchPtr
                rootOutPtr = fromVoidPtr (toVoidPtr (tvPtr outView)) :: e (Ptr Word8)
            runPreparedInsideGrid NoCPUSIMD gctx cfg mTreeOverride dEnv (Just rawRoot) prep inputs scratchPtr rootOutPtr

lowerMultiNodesCPUWithSIMD ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  [(SomeRawNode, SomeTensorView e)] ->
  m ()
lowerMultiNodesCPUWithSIMD _ _ _ _ [] = pure ()
lowerMultiNodesCPUWithSIMD simdDict cfg dEnv inputs outs =
  let rawInputs =
        Map.map
          (\(SomeTensorView (tv :: TensorView e s b)) -> withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv))))
          inputs
      rawRoots = map fst outs
      ilpCfg =
        (ccILPConfig cfg)
          { ilpExecMode = ExecGrid,
            ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
            ilpPrecisionPolicy = ccPrecisionPolicy cfg,
            ilpUseParallel = ccUseParallel cfg
          }
      cplan = optimizeMultiToClusterPlan ilpCfg (ccPlanConfig cfg) dEnv rawRoots
      resolveA = resolveDigestAlias (cpAliases cplan)
      outPairs =
        [ ( outDig,
            withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv)))
          )
          | (outDig, (_, SomeTensorView (tv :: TensorView e s b))) <- zip (cpOutputList cplan) outs
        ]
      (primaryDig, primaryPtr) = case outPairs of
        (p : _) -> p
        [] -> error "lowerMultiNodesCPU: impossible"
      outPtrVec = IM.fromList (zip [0 :: Int ..] (map snd outPairs))
      sliceOutPairs =
        [ (dig, if byteOff == 0 then baseP else ptrAdd baseP (fromIntegral byteOff))
          | (dig, (outIdx, byteOff)) <- Map.toList (cpOutputSlices cplan),
            Just baseP <- [IM.lookup outIdx outPtrVec]
        ]
      firstOutPairs =
        Map.toList $
          foldl (\m (d, p) -> Map.insertWith (\_ old -> old) (resolveA d) p m) Map.empty outPairs
      extraOutMap =
        Map.union
          (foldl (\m (d, p) -> Map.insertWith (\_ old -> old) d p m) Map.empty outPairs)
          (Map.fromList (firstOutPairs <> sliceOutPairs))
      producedSet =
        Set.fromList
          [ resolveA d
            | cl <- cpClusters cplan,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      sliceIdxSet = IS.fromList [oi | (_, (oi, _)) <- Map.toList (cpOutputSlices cplan)]
   in withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) Nothing $ \scratchPtr -> do
        let gctx = mkSerialCPUGridCtx simdDict scratchPtr
            env =
              LowerEnv
                { leDimEnv = dEnv,
                  leInputs = rawInputs,
                  leScratch = scratchPtr,
                  leSlots = cpSlots cplan,
                  leAliases = cpAliases cplan,
                  leRootDigest = primaryDig,
                  leRootOut = primaryPtr,
                  leExtraOuts = extraOutMap,
                  leLayouts = cpLayouts cplan,
                  leLayoutDims = cpLayoutDims cplan,
                  leIxVars = IM.empty,
                  leScalarVars = IM.empty,
                  leScalarNodes = Map.empty,
                  leSTRefs = IM.empty,
                  leSTMTabs = IM.empty
                }
        execClusterPlanGridCPU simdDict gctx cfg Nothing cplan env
        copyDupOrInputGrid dEnv gctx rawInputs resolveA producedSet sliceIdxSet [(rn, sv, d) | ((rn, sv), d) <- zip outs (cpOutputList cplan)]

-- | Lower a multi-output 'RawNode' DAG (e.g., reverse-mode AD @(loss, dW_1, ..., dW_L)@)
-- jointly via the unified cluster planner, writing every requested output
-- directly into its caller-provided 'TensorView'.
lowerMultiNodesCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  [(SomeRawNode, SomeTensorView e)] ->
  m ()
lowerMultiNodesCPU = lowerMultiNodesCPUWithSIMD NoCPUSIMD

-- | SIMD-accelerated multi-output DAG lowering ('CmdParSIMDWorker').
lowerMultiNodesCPUSIMD ::
  forall m e.
  (CmdParSIMDWorker m e) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  [(SomeRawNode, SomeTensorView e)] ->
  m ()
lowerMultiNodesCPUSIMD = lowerMultiNodesCPUWithSIMD (HasCPUSIMD CPUFastGeneric)

lowerNodeCPU ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  RawNode VoidS i a ->
  TensorView e i a ->
  m ()
lowerNodeCPU cfg dEnv inputs = lowerNodeCPUWithOverride cfg Nothing dEnv inputs Nothing

-- | Embed and execute any @Tab i (Expr a)@ directly inside a larger Janus
-- program ('IO', 'JanusCMCSE', 'LinuxX86_64CMCSE').
lowerTensorCPU ::
  forall i a m e.
  (CmdParWorker m e, IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  Tab i (Expr a) ->
  TensorView e i a ->
  m ()
lowerTensorCPU cfg dEnv inputs tab =
  lowerNodeCPU cfg dEnv inputs (buildNode (materialize tab))

-- | SIMD-accelerated in-Janus lowering unlocking explicit AVX2\/SSE2 BLIS
-- register microkernels ('IO', 'LinuxX86_64CMCSE').
lowerTensorCPUSIMD ::
  forall i a m e.
  (CmdParSIMDWorker m e, IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  Tab i (Expr a) ->
  TensorView e i a ->
  m ()
lowerTensorCPUSIMD cfg dEnv inputs tab outView =
  lowerPreparedNodeCPUSIMD cfg Nothing dEnv inputs Nothing (prepareNodeCPU cfg dEnv (buildNode (materialize tab))) outView

-- | Zero-heap-allocation lowering using a caller-provided scratch buffer of
-- size @preparedScratchBytes@.
lowerTensorCPUWithScratch ::
  forall i a m e.
  (CmdParWorker m e, IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  InputMap e ->
  e (Ptr Word8) ->
  Tab i (Expr a) ->
  TensorView e i a ->
  m ()
lowerTensorCPUWithScratch cfg dEnv inputs scratchBuf tab =
  lowerNodeCPUWithOverride
    (cfg {ccScratchPolicy = ScratchCallerBuf})
    Nothing
    dEnv
    inputs
    (Just scratchBuf)
    (buildNode (materialize tab))

-- | Direct Haskell 'IO' \/ 'Identity' oracle evaluation returning a 'VS.Vector a'.
evalTensorIO ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorIO cfg dEnv hostInputs tab = do
  let nOut = sixEvalSize dEnv (six @i)
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @a (max 1 nOut) $ \outP -> do
      let inMap =
            Map.fromList
              [ ( nm,
                  case Map.lookup nm hostInputs of
                    Just (HostInput sh (_ :: VS.Vector b)) ->
                      SomeTensorView (mkTensorView sh (Identity (castPtr p :: Ptr b)))
                    Nothing -> error "evalTensorIO: impossible"
                )
                | (nm, p) <- inPtrs
              ]
          outView = mkTensorView (six @i) (Identity outP)
      let cfgHost = cfg {ccScratchPolicy = hostScratchPolicy (ccScratchPolicy cfg)}
      lowerPreparedNodeCPUIO cfgHost Nothing dEnv inMap Nothing (prepareNodeCPU cfgHost dEnv (buildNode (materialize tab))) outView
      VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Execute a @Janus.Tensor@ program cooperatively across @nWorkers@ concurrent
-- threads under DejaFu ('CUDADejaFuM') using the exact unified CPU grid engine
-- (barriers, cooperative reductions, 'STSyncState', and cooperative BLIS).
evalTensorDejaFu ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  Int ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (Either Condition (VS.Vector a), Trace)
evalTensorDejaFu cfg nWorkers dEnv hostInputs tab = do
  let nOut = sixEvalSize dEnv (six @i)
      nW = max 1 nWorkers
      rawNode = buildNode (materialize tab)
      prep0 = prepareNodeCPU cfg dEnv rawNode
      (PreparedNode cplan1 exOff1 mRaw1, mode0, _, maxMon, _) = repackPreparedGrid cfg dEnv prep0
      (prep, baseSc) =
        if nW > 1 && not (cpIsWavePacked cplan1)
          then
            let cpW = repackClusterPlanWavefront dEnv cplan1
                allSlots = Map.elems (cpSlots cpW) <> concatMap Map.elems (IM.elems (cpStepSlots cpW))
                interPeak = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
             in (PreparedNode cpW (align64 interPeak) mRaw1, cpScratchBytes cpW)
          else (PreparedNode cplan1 exOff1 mRaw1, cpScratchBytes cplan1)
      mode = case mode0 of
        CPUGridBlocked _ blkD0 | nW >= blkD0 -> CPUGridExplicit (max 1 (nW `div` blkD0)) blkD0
        _ -> CPUGridExplicit nW 1
      maxT = modeMaxThreads mode
      blkD = modeBlockDim mode
      gridX = max 1 (maxT `div` max 1 blkD)
      blisSlotB = case prep of PreparedNode cpDF _ _ -> clusterPlanBLISSlotBytes cfg dEnv mode cpDF
      (coopOff, slotStride, ptrSlotOff, blisOff, blisSlot, totalSc) = computeGridScratchLayout baseSc maxT maxMon blisSlotB
      launchCfg =
        CUlaunchConfig
          { _cuLaunchConfigGridDimX = fromIntegral gridX,
            _cuLaunchConfigGridDimY = 1,
            _cuLaunchConfigGridDimZ = 1,
            _cuLaunchConfigBlockDimX = fromIntegral blkD,
            _cuLaunchConfigBlockDimY = 1,
            _cuLaunchConfigBlockDimZ = 1,
            _cuLaunchConfigSharedMemBytes = 0,
            _cuLaunchConfigStream = CUstream FPtr.nullPtr
          }
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @a (max 1 nOut) $ \outP ->
      allocaAligned @Word8 (max 64 totalSc) $ \scP -> do
        let inMap =
              Map.fromList
                [ ( nm,
                    case Map.lookup nm hostInputs of
                      Just (HostInput sh (_ :: VS.Vector b)) ->
                        SomeTensorView (mkTensorView sh (CUDADejaFu (castPtr p :: Ptr b)))
                      Nothing -> error "evalTensorDejaFu: impossible"
                  )
                  | (nm, p) <- inPtrs
                ]
            scPtr = CUDADejaFu scP
            outRaw = CUDADejaFu (castPtr outP :: Ptr Word8)
        (res, tr) <- launchCUDADejaFuM launchCfg $ do
          gctx <- mkCPUGridCtx (HasCPUSIMD CPUFastGeneric) mode scPtr coopOff slotStride ptrSlotOff blisOff blisSlot
          runPreparedInsideGrid (HasCPUSIMD CPUFastGeneric) gctx cfg Nothing dEnv (Just rawNode) prep inMap scPtr outRaw
        case res of
          Left cond -> pure (Left cond, tr)
          Right () -> do
            vec <- VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
            pure (Right vec, tr)

-- | Direct Haskell 'IO' multi-output evaluator (e.g., reverse-mode AD returning
-- @[loss, dW_1, ..., dW_L]@ directly into separate caller buffers).
evalMultiTensorIO ::
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorIO cfg dEnv hostInputs nodes =
  withHostInputPtrs hostInputs $ \inPtrs ->
    withMultiOutBuffers dEnv nodes $ \outBufs -> do
      let inMap =
            Map.fromList
              [ ( nm,
                  case Map.lookup nm hostInputs of
                    Just (HostInput sh (_ :: VS.Vector b)) ->
                      SomeTensorView (mkTensorView sh (Identity (castPtr p :: Ptr b)))
                    Nothing -> error "evalMultiTensorIO: impossible"
                )
                | (nm, p) <- inPtrs
              ]
          outViews =
            [ (sn, SomeTensorView (mkTensorView (rawNodeShape n) (Identity (castPtr rawP :: Ptr b))))
              | (sn@(SomeRawNode (n :: RawNode VoidS sh b)), rawP) <- outBufs
            ]
      let cfgHost = cfg {ccScratchPolicy = hostScratchPolicy (ccScratchPolicy cfg)}
      lowerMultiNodesCPUWithSIMD (HasCPUSIMD CPUFastIO) cfgHost dEnv inMap outViews
      readMultiOutBuffers dEnv outBufs
