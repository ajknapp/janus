{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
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
    withCompiledPreparedCUDA,
    evalIterateCUDA,
    showTensorCUDA,
    showTensorCUDAWithLaunch,
    showMultiTensorCUDAWithLaunch,
    showStageCUDA,

    -- * Multi-Stage CPU CUDA Simulator & DejaFu Executors
    PreparedCUDA,
    prepareNodeCUDA,
    splitPreparedCUDAInvariant,
    preparedCUDAScratchBytes,
    evalPreparedCUDAIO,
    evalTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDADejaFuWith,
    evalMultiTensorCUDAIO,
    evalMultiTensorCUDADejaFu,
  )
where

import Control.Concurrent (rtsSupportsBoundThreads, runInBoundThread)
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Control.Monad.State.Strict (State, execState, gets, modify')
import Control.Monad.Writer.Strict (Writer, execWriter, tell)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, ptrToWordPtr)
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable (sizeOf), pokeElemOff)
import qualified Foreign.Storable as FS
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDADejaFu (..),
    CUDADejaFuM (..),
    CUDAIO (..),
    CUDAIOM,
    CUDAIORef (..),
    CUDAThreadInfo (..),
    CmdCUDA,
    CmdSharedMem (..),
    CmdSync (..),
    JanusCUDACSE,
    JanusCUDAMCSE,
    launchCUDAMWithFeatures,
    launchCUDAIOM,
    launchCUDAIOMCooperative,
    launchCUDAIOMSyncFreeSetup,
    showJanusCUDA,
    showJanusCUDAWithBounds,
    withCuDeviceArray,
    withJanusCUDACooperativeWithBounds,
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
    cuMemcpyDtoD,
    cuMemcpyDtoH,
    cuMemcpyHtoD,
    plusCUdeviceptr,
    withCuCtx,
    withCuDevice,
  )
import Janus.Backend.C.CUDA.Warp (CmdWarpShuffle (shflSync))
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
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (KnownJanusType, withJanusType)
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
    RowLocalStep (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterInputNames,
    clusterManifestOutputs,
    clusterRawDeps,
    repackClusterPlanWavefront,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.Fuse (FuseConfig, defaultFuseConfig, fuseMultiNodes, fuseNode)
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
    STMTabPlan (..),
    ScheduledPlan (..),
    SomeStage (..),
    analyzeSTMTabPlan,
    emptySTMTabPlan,
    planContractScratch,
    repackPlanWavefront,
    scheduleMultiNodes,
    scheduleNode,
    splitScheduledPlanInvariant,
    stMultiDirectOutMap,
    stageExtraScratch,
    stageOutputs,
    stageReadDigests,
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
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    MonoidSpec (..),
    RawExpr (..),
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
    buildNode,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    ixExprShape,
    kernelOutDigest,
    materialize,
    monoidSpecAccBytes,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    stMultiOutDigest,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxIso (..),
    IxKind (..),
    IxMorph (..),
    IxSet (..),
    SIx (..),
    evalAffineForwardOrdE,
    evalIsoOrdE,
    evalPrismForwardOrdE,
    isOrdinalIdentityIso,
    sixEvalSize,
  )
import Janus.Tensor.Lower.CPU
  ( HoistedReduce (..),
    HostInput (..),
    HostInputMap,
    LowerEnv (..),
    LoweredMonoid (..),
    SomeDynVal (..),
    SomeExp (..),
    SomeHostOutput (..),
    SomeMTabPtr (..),
    SomeRef (..),
    SomeScalarNode (..),
    STLowerHooks (..),
    StrictFrame (..),
    atomicUpdateDigestElemE,
    axisStrides,
    bindRowLocalMTabs,
    bindingsHaveBigReduce,
    collectBindingsScalarNodes,
    collectExprScalarNodes,
    compileClusterBindings,
    compileExpr1,
    compileExprGo,
    compileIx1,
    compileLoweredCombine,
    compileRowLocalBindings,
    compileSimpleSTStmts,
    constFillOfNode,
    defaultSerialSTHooks,
    digestLayoutInfo,
    digestPhysicalSize,
    evalClusterBindings,
    evalExprE,
    evalHoistedGuardsCPU,
    evalHoistedLetsCPU,
    evalIxE,
    evalLitE,
    evalMonoidCombineValE,
    evalMonoidEmptyValE,
    evalSTContractUpdateGeneric,
    evalSTReduceSerial,
    evalSTStmtsWithHooks,
    evalSTStmtsWithPlan,
    exprHasBranch,
    hoistBindingsInvariantReduces,
    hoistExprInvariantReduces,
    hoistExprInvariantScalars,
    hoistedReduceMentionsAnyVar,
    lookupDigestPtr,
    lookupMTabPtr,
    lookupNodePtr,
    lowerBinaryContractLoops,
    lowerBinaryContractWithFns,
    lowerMonoidSpec,
    monoidSpecAtomicUpdate,
    nodeLayoutInfo,
    preloadScalarNodes,
    readNodeElemE,
    runCE,
    runFastStridedLoop,
    scalarSubE,
    serialUpdateDigestElemE,
    sfFst,
    sfSnd,
    stStmtsHasParallel,
    tryCompileFastBoolIO,
    tryCompileFastForStridedIO,
    tryCompileFastSimpleSTStmtsIO,
    tryEvalConstSmallTable,
    tryRunFastClusterBindingsRangeIO,
    tryRunFastForRangeIO,
    tryRunFastSimpleSTParForIO,
    withFastSlotBuf,
    writeDigestElemE,
    writeFastSlotI,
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
  ( OuterUnswitchPlan (..),
    Stencil1DMatch (..),
    Stencil2DMatch (..),
    Stencil2DPlane (..),
    TiledPermuteNDMatch (..),
    TopReduceLet (..),
    TopReduceMatch (..),
    VecCallbacks (..),
    VecPlan (..),
    VecScalarKind (..),
    analyzeClusterForVec,
    analyzeOuterUnswitch,
    emitClusterForVecStep,
    layoutVecCapOf,
    matchStencil1D,
    matchStencil2D,
    matchTiledPermuteND,
    matchTopReduce,
    stridedPhysOrdE,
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
    cudaScheduleOverride :: !(Maybe ClusterSchedule),
    -- | When 'True', fuse multi-stage plans (and 'NIterate' loops) into ONE
    -- cooperative grid CUDA kernel launched once from the CPU across all SMs
    -- via @cuLaunchCooperativeKernel@ + @cooperative_groups::this_grid().sync()@.
    cudaSingleKernel :: !Bool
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
      cudaScheduleOverride = Nothing,
      cudaSingleKernel = False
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
      cudaScheduleOverride = Nothing,
      cudaSingleKernel = False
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
data CUDARunner baseM = CUDARunner
  { crLaunch ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      (forall cudaM e. (CmdCUDA cudaM e) => TensorCUDAKernel cudaM e) ->
      baseM (),
    crLaunchSyncFree ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      (forall cudaM e. (CmdCUDA cudaM e) => TensorCUDAKernel cudaM e) ->
      baseM ()
  }

-- | Witness identifying concrete 'CUDAIOM'\/'CUDAIO' simulation so kernels can
-- execute through the zero-allocation unboxed 'IO' fast path while leaving
-- native GPU ('JanusCUDAMCSE') and 'CUDADejaFuM' 100% unchanged.
data CUDARunnerKind kM kE where
  CUDARunnerGeneric :: CUDARunnerKind kM kE
  CUDARunnerCUDAIO :: CUDARunnerKind CUDAIOM CUDAIO

-- | Type-safe O(numBuffers) conversion from a 'CUDAIOM'\/'CUDAIO' lowering
-- environment to an 'IO'\/'Identity' environment (both use 'IORef' and
-- unboxed host pointers).
lowerEnvCUDAIOToIO :: LowerEnv CUDAIOM CUDAIO -> LowerEnv IO Identity
lowerEnvCUDAIOToIO env =
  LowerEnv
    { leDimEnv = leDimEnv env,
      leInputs = Map.map (\(CUDAIO p) -> Identity p) (leInputs env),
      leScratch = let CUDAIO p = leScratch env in Identity p,
      leSlots = leSlots env,
      leAliases = leAliases env,
      leRootDigest = leRootDigest env,
      leRootOut = let CUDAIO p = leRootOut env in Identity p,
      leExtraOuts = Map.map (\(CUDAIO p) -> Identity p) (leExtraOuts env),
      leLayouts = leLayouts env,
      leLayoutDims = leLayoutDims env,
      leIxVars = IM.map (\(CUDAIO x) -> Identity x) (leIxVars env),
      leScalarVars = IM.map (\(SomeExp (CUDAIO x)) -> SomeExp (Identity x)) (leScalarVars env),
      leScalarNodes = Map.map (\(SomeExp (CUDAIO x)) -> SomeExp (Identity x)) (leScalarNodes env),
      leSTRefs = IM.map (\(SomeRef (CUDAIORef r)) -> SomeRef r) (leSTRefs env),
      leSTMTabs = IM.map (\(SomeMTabPtr sh (CUDAIO p)) -> SomeMTabPtr sh (Identity p)) (leSTMTabs env)
    }

-- | Internal monomorphizable CUDA launch driver indexed by the concrete kernel
-- monad @(cudaM, e)@, enabling GHC to specialize the entire 'CUDAIOM'\/'CUDAIO'
-- execution pipeline without rank-2 'CmdCUDA' dictionary overhead while
-- keeping native GPU ('JanusCUDAMCSE') and 'CUDADejaFuM' 100% unchanged.
data CUDARunnerM baseM cudaM e = CUDARunnerM
  { crmKind :: !(CUDARunnerKind cudaM e),
    crmLaunch ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      TensorCUDAKernel cudaM e ->
      baseM (),
    crmLaunchSyncFreeSetup ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      (e (Ptr (Ptr Word8)) -> e (Ptr Word8) -> e (Ptr (Ptr Word8)) -> cudaM (cudaM ())) ->
      baseM (),
    crmLaunchCooperative ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      TensorCUDAKernel cudaM e ->
      baseM (),
    crmCoopGridCap :: !(Maybe Int),
    crmCoopBlockCap :: !(Maybe Int)
  }

mkUniformCUDARunnerM ::
  (Monad cudaM) =>
  ( CUlaunchConfig ->
    Maybe (Int, Int) ->
    TensorCUDAKernel cudaM e ->
    baseM ()
  ) ->
  CUDARunnerM baseM cudaM e
mkUniformCUDARunnerM f =
  CUDARunnerM
    { crmKind = CUDARunnerGeneric,
      crmLaunch = f,
      crmLaunchSyncFreeSetup = \lcfg mBounds mkSetup ->
        f lcfg mBounds (\inArr scratchP outArr -> mkSetup inArr scratchP outArr >>= id),
      crmLaunchCooperative = f,
      crmCoopGridCap = Nothing,
      crmCoopBlockCap = Nothing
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
    -- | Zero-copy DPS output slices: maps producer digest -> (outArrIdx, byteOff).
    cesOutputSlices :: !(Map.Map Digest (Int, Int)),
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
    let activeDirectOuts = [pair | pair@(_, dig) <- zip [0 :: Int ..] (cesOutputDigests spec), keepOut dig]
        activeSlices =
          [ (dig, outIdx, byteOff)
            | (dig, (outIdx, byteOff)) <- Map.toList (cesOutputSlices spec),
              keepOut dig
          ]
        neededOutIdxs =
          IS.toAscList $
            IS.fromList ([idx | (idx, _) <- activeDirectOuts] <> [outIdx | (_, outIdx, _) <- activeSlices])
    loadedOutIdxPairs <-
      mapM
        ( \idx -> do
            p <- JM.peekElemOff outArr (fromIntegral idx)
            pure (idx, p)
        )
        neededOutIdxs
    let outIdxMap = IM.fromList loadedOutIdxPairs
        outPairs = [(dig, outIdxMap IM.! idx) | (idx, dig) <- activeDirectOuts]
        slicePairs =
          [ (dig, if byteOff == 0 then baseP else ptrAdd baseP (fromIntegral byteOff))
            | (dig, outIdx, byteOff) <- activeSlices,
              Just baseP <- [IM.lookup outIdx outIdxMap]
          ]
        outMap = foldl (\m (d, p) -> Map.insertWith (\_ old -> old) d p m) (Map.fromList slicePairs) outPairs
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
          leScalarNodes = Map.empty,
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
  case (Map.lookup dig (cesLayouts spec), Map.lookup dig (cesLayoutDims spec)) of
    (Just lay, Just dims) ->
      if layoutIsRowMajor (length dims) lay then Nothing else Just (lay, dims)
    _ ->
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
{-# INLINABLE launchWithEnvBounds #-}
launchWithEnvBounds ::
  (Monad baseM, CmdCUDA cudaM e) =>
  CUDARunnerM baseM cudaM e ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  Maybe (Int, Int) ->
  (LowerEnv cudaM e -> cudaM ()) ->
  baseM ()
launchWithEnvBounds runner envSpec lcfg mBounds body =
  crmLaunch runner lcfg mBounds $ \inArr scratchP outArr -> do
    env <- buildCUDAEnv envSpec inArr scratchP outArr
    body env

-- | Helper launching a kernel body that receives the reconstructed 'LowerEnv'.
{-# INLINABLE launchWithEnv #-}
launchWithEnv ::
  (Monad baseM, CmdCUDA cudaM e) =>
  CUDARunnerM baseM cudaM e ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  (LowerEnv cudaM e -> cudaM ()) ->
  baseM ()
launchWithEnv runner envSpec lcfg = launchWithEnvBounds runner envSpec lcfg Nothing

-- | Launch a strictly sync-free kernel with a thread-independent @setupBody@
-- that builds 'LowerEnv', preloads scalar nodes, and compiles expressions ONCE
-- per kernel launch on 'CUDAIOM', returning the per-thread body action. On
-- native GPU and 'CUDADejaFuM', @setupBody env >>= id@ runs identically.
{-# INLINABLE launchWithEnvBoundsSyncFreeSetup #-}
launchWithEnvBoundsSyncFreeSetup ::
  (Monad baseM, CmdCUDA cudaM e) =>
  CUDARunnerM baseM cudaM e ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  Maybe (Int, Int) ->
  (LowerEnv cudaM e -> cudaM (cudaM ())) ->
  baseM ()
launchWithEnvBoundsSyncFreeSetup runner envSpec lcfg mBounds setupBody =
  crmLaunchSyncFreeSetup runner lcfg mBounds $ \inArr scratchP outArr -> do
    env <- buildCUDAEnv envSpec inArr scratchP outArr
    setupBody env

{-# INLINABLE launchWithEnvSyncFreeSetup #-}
launchWithEnvSyncFreeSetup ::
  (Monad baseM, CmdCUDA cudaM e) =>
  CUDARunnerM baseM cudaM e ->
  CUDAEnvSpec ->
  CUlaunchConfig ->
  (LowerEnv cudaM e -> cudaM (cudaM ())) ->
  baseM ()
launchWithEnvSyncFreeSetup runner envSpec lcfg = launchWithEnvBoundsSyncFreeSetup runner envSpec lcfg Nothing

-- | Maximum cooperative grid blocks reserved for cross-SM reduction scratch.
coopMaxBlocksFor :: CUDACompileConfig -> Int
coopMaxBlocksFor cfg =
  let smCnt = max 1 (gpuNumSMs (cudaHardwareProfile cfg))
   in min 1024 (max 1 (smCnt * 8))

-- | Size in bytes (64-byte aligned) of ONE partial-block reduction slot inside
-- the cooperative reduction tail (16 bytes per block, up to @coopMaxBlocksFor@).
coopReduceSlotBytes :: CUDACompileConfig -> Int
coopReduceSlotBytes cfg =
  let nBlks = coopMaxBlocksFor cfg
   in ((nBlks * 16 + 63) `div` 64) * 64

-- | Extra 64-byte-aligned scratch tail reserved for 2-phase cooperative grid
-- reductions (4 disjoint slots so batched 4-way hoisted reductions synchronize
-- with only 2 grid barriers total instead of 12).
coopReduceScratchBytes :: CUDACompileConfig -> Int
coopReduceScratchBytes cfg = 4 * coopReduceSlotBytes cfg

-- | Total device/host scratch bytes including the cooperative reduction tail.
planTotalScratchCUDA :: CUDACompileConfig -> Int -> Int
planTotalScratchCUDA cfg baseBytes =
  let baseAligned = ((max 0 baseBytes + 63) `div` 64) * 64
   in max 8 (baseAligned + coopReduceScratchBytes cfg)

-- | Choose cooperative grid launch geometry @(blkDim, launchCfg, launchBounds)@
-- respecting runner caps (compact on CPU simulator / DejaFu; full SM occupancy
-- on native GPU, clamped automatically by @cuOccupancyMaxActiveBlocksPerMultiprocessor@).
coopLaunchConfigFor ::
  CUDARunnerM baseM cudaM e ->
  CUDACompileConfig ->
  (Int, CUlaunchConfig, Maybe (Int, Int))
coopLaunchConfigFor runner cfg =
  let rawBlk = max 1 (min 1024 (nextPow2 (max 1 (cudaBlockSize cfg))))
      blk = maybe rawBlk (\cap -> max 1 (min rawBlk cap)) (crmCoopBlockCap runner)
      rawGrid = coopMaxBlocksFor cfg
      grid = maybe rawGrid (\cap -> max 1 (min rawGrid cap)) (crmCoopGridCap runner)
   in (blk, mkLaunch2D grid 1 blk 1, Just (blk, 1))

-- | Static @O(|DAG|)@ estimate of register-pressure \/ instruction weight of a
-- 'RawExpr' so '__launch_bounds__' never artificially caps heavy kernels at
-- 64 registers and triggers local-memory register spills.
exprBodyWeight :: RawExpr a -> Int
exprBodyWeight root = fst (go Set.empty root)
  where
    goH :: Set.Set Digest -> HExprArgs ts -> (Int, Set.Set Digest)
    goH s HANil = (0, s)
    goH s (HACons e rest) =
      let (w1, s1) = go s e
          (w2, s2) = goH s1 rest
       in (w1 + w2, s2)
    go1 :: forall c. Int -> Set.Set Digest -> RawExpr c -> (Int, Set.Set Digest)
    go1 w s0 x = let (w1, s1) = go s0 x in (w + w1, s1)
    go2 :: forall c d. Int -> Set.Set Digest -> RawExpr c -> RawExpr d -> (Int, Set.Set Digest)
    go2 w s0 x y = let (w1, s1) = go s0 x; (w2, s2) = go s1 y in (w + w1 + w2, s2)
    go3 :: forall c d. Int -> Set.Set Digest -> RawExpr Bool -> RawExpr c -> RawExpr d -> (Int, Set.Set Digest)
    go3 w s0 c t f = let (w1, s1) = go s0 c; (w2, s2) = go s1 t; (w3, s3) = go s2 f in (w + w1 + w2 + w3, s3)
    go :: Set.Set Digest -> RawExpr b -> (Int, Set.Set Digest)
    go s expr
      | Set.member ed s = (0, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                ELit {} -> (0, s0)
                EScalarVar {} -> (0, s0)
                EOrd {} -> (1, s0)
                EShapeSize {} -> (0, s0)
                EUnOp _ _ x -> go1 2 s0 x
                EBinOp _ _ x y -> go2 1 s0 x y
                ECmp _ _ x y -> go2 1 s0 x y
                ESelect _ c t f -> go3 2 s0 c t f
                EIf _ c t f -> go3 4 s0 c t f
                ELet _ _ rhs body -> go2 1 s0 rhs body
                ECast _ x -> go1 1 s0 x
                ERealPart _ x -> go1 1 s0 x
                EImagPart _ x -> go1 1 s0 x
                EMkComplex _ r i -> go2 2 s0 r i
                EIndex {} -> (2, s0)
                EReduce _ _ _ _ body -> go1 16 s0 body
                EScalarPrim _ _ args -> let (wa, s1) = goH s0 args in (12 + wa, s1)
                EAnnotate _ _ x -> go s0 x
                EReadSTRef {} -> (1, s0)
                EReadMTab {} -> (2, s0)
                ERunSTScalar {} -> (48, s0)
                EGuardedAffine _ _ _ _ body -> go1 4 s0 body
      where
        ed = rawExprDigest expr

bindingsBodyWeight :: [SomeClusterBinding] -> Int
bindingsBodyWeight = foldl (\acc (SomeClusterBinding _ _ _ _ _ e) -> acc + exprBodyWeight e) 0

-- | Derive spill-free '__launch_bounds__(actualBlockThreads, minBlocksPerSM)'
-- matching the actual launched CTA thread count and kernel body complexity.
adaptiveLaunchBounds :: CUlaunchConfig -> Int -> Maybe (Int, Int) -> Maybe (Int, Int)
adaptiveLaunchBounds lcfg bodyWeight mSchedBounds =
  let actualBlk =
        max
          1
          ( fromIntegral
              ( _cuLaunchConfigBlockDimX lcfg
                  * _cuLaunchConfigBlockDimY lcfg
                  * _cuLaunchConfigBlockDimZ lcfg
              ) ::
              Int
          )
      totalBlocks =
        max
          1
          ( fromIntegral
              ( _cuLaunchConfigGridDimX lcfg
                  * _cuLaunchConfigGridDimY lcfg
                  * _cuLaunchConfigGridDimZ lcfg
              ) ::
              Int
          )
      schedMinBlks = maybe 2 snd mSchedBounds
      effMinBlks
        | totalBlocks <= 16 = 1
        | bodyWeight >= 40 = 1
        | bodyWeight >= 18 = min 2 schedMinBlks
        | otherwise = min 4 schedMinBlks
   in fmap (const (actualBlk, effMinBlks)) mSchedBounds

-- | Direct 1D thread dispatch: when the launched grid covers all @nElems@
-- threads (@gridDim.x * blockDim.x >= nElems@), emits direct @tid < N@
-- indexing with ZERO grid-stride loop, ZERO 64-bit integer division, and ZERO
-- @#pragma unroll 4@ bloat! Falls back to a grid-stride loop otherwise.
{-# INLINABLE withCUDA1DIndex #-}
withCUDA1DIndex ::
  forall m e.
  (CmdCUDA m e) =>
  CUlaunchConfig ->
  Int ->
  (e Int64 -> m ()) ->
  m ()
withCUDA1DIndex lcfg nElems body = do
  ti <- ask
  let gridX = fromIntegral (_cuLaunchConfigGridDimX lcfg) :: Int
      blkX = fromIntegral (_cuLaunchConfigBlockDimX lcfg) :: Int
      totalThr = gridX * blkX
      tid =
        if gridX <= 1
          then toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          else toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti)
      nE = fromIntegral nElems :: e Int64
  if totalThr >= nElems
    then
      if totalThr == nElems
        then body tid
        else whenM_ (tid `lt` nE) (body tid)
    else do
      let stride = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
          iters = (nE + stride - 1) `quotient` stride
      rangeM 0 iters $ \k -> do
        let i = tid + k * stride
        whenM_ (i `lt` nE) (body i)

-- | One item inside a grouped same-domain CUDA warp-shuffle hoisted reduction
-- batch (allowing heterogeneous monoids/types to share ONE HBM read loop and
-- ONE pair of block barriers!).
data CUDAWarpBatchItem m e = CUDAWarpBatchItem
  { cwbStep :: !(e Int64 -> m ()),
    cwbPhase1 :: !(m ()),
    cwbPhase2 :: !(m ()),
    cwbReadFin :: !(m (Int, SomeExp e))
  }

-- | One item inside a grouped same-domain cooperative grid hoisted reduction
-- batch (allowing up to 4 reductions to share ONE grid-stride loop and only 2
-- 'syncGrid' barriers total!).
data CUDAGridBatchItem m e = CUDAGridBatchItem
  { cgbStep :: !(e Int64 -> m ()),
    cgbPhase1 :: !(m ()),
    cgbPhase2 :: !(m ()),
    cgbReadFin :: !(m (Int, SomeExp e))
  }

-- | Cooperatively evaluate hoisted loop-invariant 'EReduce' expressions across
-- a single @blkSz@-thread CTA using warp-shuffle ('cudaWarpReduceVal') and a
-- 32-element shared-memory cross-warp reduction, grouping up to 4 consecutive
-- independent same-domain reductions into ONE shared HBM read pass and ONE
-- shared set of block barriers!
{-# INLINABLE evalHoistedReducesCUDA #-}
evalHoistedReducesCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesCUDA _ [] env = pure env
evalHoistedReducesCUDA blkSz (hr0@(HoistedReduce vid0 mon0 rSh0 redVar0 (body0 :: RawExpr redA0) preLets0 guards0) : rest0) env =
  let dEnv = leDimEnv env
      redDim = sixEvalSize dEnv rSh0
      canWarpShfl (HoistedReduce _ m sh _ _ _ gs) =
        blkSz >= 32
          && blkSz `mod` 32 == 0
          && sixEvalSize dEnv sh == redDim
          && redDim >= 2
          && null gs
          && case lowerMonoidSpec m of
            LoweredMonoid pAcc _ _ _ _ -> monoidSupportsWarpShfl pAcc
   in if canWarpShfl hr0
        then do
          -- Greedily peel up to 3 additional independent same-domain warp-shuffle
          -- reductions to share ONE single loop and ONE shared set of barriers!
          let peelWarp :: Int -> IS.IntSet -> [HoistedReduce] -> ([HoistedReduce], [HoistedReduce])
              peelWarp 0 _ xs = ([], xs)
              peelWarp _ _ [] = ([], [])
              peelWarp remCap seenVids xs@(hr@(HoistedReduce v1 _ _ _ _ _ _) : more)
                | canWarpShfl hr && not (hoistedReduceMentionsAnyVar seenVids hr) =
                    let (bs, tailRest) = peelWarp (remCap - 1) (IS.insert v1 seenVids) more
                     in (hr : bs, tailRest)
                | otherwise = ([], xs)
              (extraHrs, restAfter) = peelWarp 3 (IS.singleton vid0) rest0
              batchHrs = hr0 : extraHrs
          envBatch <-
            foldM
              (\eAcc (HoistedReduce _ _ _ _ _ pls _) -> evalHoistedLetsCPU pls eAcc)
              env
              batchHrs
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              lane = tx `remainder` 32
              warpId = tx `quotient` 32
              nWarps = blkSz `div` 32
              oneWarp = nWarps == 1 || redDim <= 32
              blkE = fromIntegral blkSz :: e Int64
              redDimE = fromIntegral redDim :: e Int64
              iters = (redDimE + blkE - 1) `quotient` blkE
              buildItems ::
                [HoistedReduce] ->
                [CUDAWarpBatchItem m e] ->
                ([CUDAWarpBatchItem m e] -> m [(Int, SomeExp e)]) ->
                m [(Int, SomeExp e)]
              buildItems [] acc k = k (reverse acc)
              buildItems (HoistedReduce vid mon _ rVar (b :: RawExpr bA) _ _ : more) acc k =
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy bAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @bA @e $
                      withJanusType @bAcc @e $
                        withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr bAcc)) -> do
                          let !fBody = compileExpr1 envBatch rVar b
                              !combFn = compileLoweredCombine dEnv mon combineM
                          accRef <- emptyM dEnv >>= newRef
                          let stepFn idx = do
                                v <- fBody idx
                                cur <- readRef accRef
                                inj <- injectM dEnv v
                                nxt <- combFn cur inj
                                writeRef accRef nxt
                              phase1Fn =
                                if oneWarp
                                  then whenM_ (warpId `eq` 0) $ do
                                    wIn <- readRef accRef
                                    (_, wOut) <- cudaWarpReduceVal @bAcc combFn wIn
                                    whenM_ (tx `eq` 0) $ JM.pokeElemOff sWarps wOut 0
                                  else do
                                    wIn <- readRef accRef
                                    (_, wOut) <- cudaWarpReduceVal @bAcc combFn wIn
                                    whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps wOut warpId
                              phase2Fn = do
                                bRef <- emptyM dEnv >>= newRef
                                whenM_ (lane `lt` fromIntegral nWarps) $
                                  JM.peekElemOff sWarps lane >>= writeRef bRef
                                bIn <- readRef bRef
                                (_, bOut) <- cudaWarpReduceVal @bAcc combFn bIn
                                whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps bOut 0
                              readFinFn = do
                                finAcc <- JM.peekElemOff sWarps 0
                                fin <- finalizeM dEnv finAcc
                                pure (vid, SomeExp fin)
                          buildItems more (CUDAWarpBatchItem stepFn phase1Fn phase2Fn readFinFn : acc) k
          boundPairs <- buildItems batchHrs [] $ \items -> do
            rangeM 0 iters $ \step -> do
              let k = tx + step * blkE
              whenM_ (k `lt` redDimE) $
                mapM_ (\it -> cwbStep it k) items
            mapM_ cwbPhase1 items
            syncBlock
            unless oneWarp $ do
              whenM_ (warpId `eq` 0) $
                mapM_ cwbPhase2 items
              syncBlock
            res <- mapM cwbReadFin items
            syncBlock
            pure res
          let envNext = foldl' (\eAcc (v, se) -> eAcc {leScalarVars = IM.insert v se (leScalarVars eAcc)}) env boundPairs
          evalHoistedReducesCUDA blkSz restAfter envNext
        else
          case lowerMonoidSpec mon0 of
            LoweredMonoid (pAcc :: Proxy redAcc) emptyM injectM combineM finalizeM ->
              withJanusType @redA0 @e $
                withJanusType @redAcc @e $ do
                  envLoc <- evalHoistedLetsCPU preLets0 env
                  let !fBody = compileExpr1 envLoc redVar0 body0
                      !combFn = compileLoweredCombine dEnv mon0 combineM
                      runOneCTA :: m (e redA0)
                      runOneCTA
                        | redDim <= 0 = emptyM dEnv >>= finalizeM dEnv
                        | redDim == 1 = fBody (0 :: e Int64) >>= injectM dEnv >>= finalizeM dEnv
                        | blkSz >= 32 && blkSz `mod` 32 == 0 && monoidSupportsWarpShfl pAcc = do
                            ti <- ask
                            let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                lane = tx `remainder` 32
                                warpId = tx `quotient` 32
                                nWarps = blkSz `div` 32
                                oneWarp = nWarps == 1 || redDim <= 32
                                blkE = fromIntegral blkSz :: e Int64
                                redDimE = fromIntegral redDim :: e Int64
                                iters = (redDimE + blkE - 1) `quotient` blkE
                            accRef <- emptyM dEnv >>= newRef
                            rangeM 0 iters $ \step -> do
                              let k = tx + step * blkE
                              whenM_ (k `lt` redDimE) $ do
                                v <- fBody k
                                cur <- readRef accRef
                                inj <- injectM dEnv v
                                nxt <- combFn cur inj
                                writeRef accRef nxt
                            withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr redAcc)) ->
                              if oneWarp
                                then do
                                  whenM_ (warpId `eq` 0) $ do
                                    wIn <- readRef accRef
                                    (_, wOut) <- cudaWarpReduceVal @redAcc combFn wIn
                                    whenM_ (tx `eq` 0) $ JM.pokeElemOff sWarps wOut 0
                                  syncBlock
                                  finAcc <- JM.peekElemOff sWarps 0
                                  syncBlock
                                  finalizeM dEnv finAcc
                                else do
                                  wIn <- readRef accRef
                                  (_, wOut) <- cudaWarpReduceVal @redAcc combFn wIn
                                  whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps wOut warpId
                                  syncBlock
                                  whenM_ (warpId `eq` 0) $ do
                                    bRef <- emptyM dEnv >>= newRef
                                    whenM_ (lane `lt` fromIntegral nWarps) $
                                      JM.peekElemOff sWarps lane >>= writeRef bRef
                                    bIn <- readRef bRef
                                    (_, bOut) <- cudaWarpReduceVal @redAcc combFn bIn
                                    whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps bOut 0
                                  syncBlock
                                  finAcc <- JM.peekElemOff sWarps 0
                                  syncBlock
                                  finalizeM dEnv finAcc
                        | otherwise =
                            let active = min (max 1 blkSz) (nextPow2 (max 1 redDim))
                             in case someNatVal (fromIntegral active) of
                                  SomeNat pActive -> do
                                    ti <- ask
                                    let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                        blkE = fromIntegral blkSz :: e Int64
                                        redDimE = fromIntegral redDim :: e Int64
                                        iters = (redDimE + blkE - 1) `quotient` blkE
                                    withSharedArray pActive $ \(smem :: e (Ptr redAcc)) -> do
                                      accRef <- emptyM dEnv >>= newRef
                                      rangeM 0 iters $ \step -> do
                                        let k = tx + step * blkE
                                        whenM_ (k `lt` redDimE) $ do
                                          v <- fBody k
                                          cur <- readRef accRef
                                          inj <- injectM dEnv v
                                          nxt <- combFn cur inj
                                          writeRef accRef nxt
                                      localAcc <- readRef accRef
                                      whenM_ (tx `lt` fromIntegral active) $
                                        JM.pokeElemOff smem localAcc tx
                                      syncBlock
                                      if active <= 32
                                        then do
                                          whenM_ (tx `eq` 0) $ do
                                            aRef <- JM.peekElemOff smem 0 >>= newRef
                                            rangeM 1 (fromIntegral active) $ \k -> do
                                              bv <- JM.peekElemOff smem k
                                              cur <- readRef aRef
                                              combFn cur bv >>= writeRef aRef
                                            readRef aRef >>= \finA -> JM.pokeElemOff smem finA 0
                                          syncBlock
                                        else do
                                          let nCols = 16 :: Int
                                              rounds = active `div` nCols
                                              roundsE = fromIntegral rounds :: e Int64
                                          whenM_ (tx `lt` fromIntegral nCols) $ do
                                            let base = tx * roundsE
                                            cRef <- JM.peekElemOff smem base >>= newRef
                                            rangeM 1 roundsE $ \r -> do
                                              bv <- JM.peekElemOff smem (base + r)
                                              cur <- readRef cRef
                                              combFn cur bv >>= writeRef cRef
                                            readRef cRef >>= \cFin -> JM.pokeElemOff smem cFin base
                                          syncBlock
                                          whenM_ (tx `eq` 0) $ do
                                            aRef <- JM.peekElemOff smem 0 >>= newRef
                                            rangeM 1 (fromIntegral nCols) $ \c -> do
                                              bv <- JM.peekElemOff smem (c * roundsE)
                                              cur <- readRef aRef
                                              combFn cur bv >>= writeRef aRef
                                            readRef aRef >>= \finA -> JM.pokeElemOff smem finA 0
                                          syncBlock
                                      finAcc <- JM.peekElemOff smem 0
                                      syncBlock
                                      finalizeM dEnv finAcc
                  fin <-
                    if null guards0
                      then runOneCTA
                      else do
                        cond <- evalHoistedGuardsCPU guards0 envLoc
                        resRef <- evalMonoidEmptyValE dEnv mon0 >>= newRef
                        whenM_ cond (runOneCTA >>= writeRef resRef)
                        readRef resRef
                  evalHoistedReducesCUDA blkSz rest0 (env {leScalarVars = IM.insert vid0 (SomeExp fin) (leScalarVars env)})

-- | Dynamic grid-stride 1D loop over @[0, nElems)@ safe under arbitrary
-- cooperative grid clamping (@gridDim.x >= 1@).
{-# INLINABLE gridStride1D #-}
gridStride1D ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  (e Int64 -> m ()) ->
  m ()
gridStride1D nElems body =
  when (nElems > 0) $ do
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) (body i)

-- | Block-wide parallel reduction over @blkSz@ threads (power of 2 >= 1).
-- Result is valid on @threadIdx.x == 0@; exits with all threads synchronized so
-- the shared-memory arena slot can be immediately reused.
{-# INLINABLE blockReduceValCUDA #-}
blockReduceValCUDA ::
  forall acc m e.
  (CmdCUDA m e, TensorScalar acc) =>
  Int ->
  m (e acc) ->
  (e acc -> e acc -> m (e acc)) ->
  e acc ->
  m (e acc)
blockReduceValCUDA blkSz emptyM combFn valIn
  | blkSz <= 1 = pure valIn
  | blkSz >= 32 && blkSz `mod` 32 == 0 && monoidSupportsWarpShfl (Proxy @acc) =
      withJanusType @acc @e $ do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            lane = tx `remainder` 32
            warpId = tx `quotient` 32
            nWarps = blkSz `div` 32
        (_, wOut) <- cudaWarpReduceVal @acc combFn valIn
        if nWarps == 1
          then pure wOut
          else withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr acc)) -> do
            whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps wOut warpId
            syncBlock
            outRef <- newRef wOut
            whenM_ (warpId `eq` 0) $ do
              bRef <- emptyM >>= newRef
              whenM_ (lane `lt` fromIntegral nWarps) $
                JM.peekElemOff sWarps lane >>= writeRef bRef
              bIn <- readRef bRef
              (_, bOut) <- cudaWarpReduceVal @acc combFn bIn
              whenM_ (lane `eq` 0) $ writeRef outRef bOut
            syncBlock
            readRef outRef
  | otherwise =
      withJanusType @acc @e $
        case someNatVal (fromIntegral (max 1 blkSz)) of
          SomeNat pBlk -> do
            ti <- ask
            let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            withSharedArray pBlk $ \(smem :: e (Ptr acc)) -> do
              JM.pokeElemOff smem valIn tx
              syncBlock
              outRef <- newRef valIn
              if blkSz <= 32
                then
                  whenM_ (tx `eq` 0) $ do
                    aRef <- JM.peekElemOff smem 0 >>= newRef
                    rangeM 1 (fromIntegral blkSz) $ \k -> do
                      bv <- JM.peekElemOff smem k
                      cur <- readRef aRef
                      combFn cur bv >>= writeRef aRef
                    readRef aRef >>= writeRef outRef
                else do
                  let nCols = 16 :: Int
                      rounds = blkSz `div` nCols
                      roundsE = fromIntegral rounds :: e Int64
                  whenM_ (tx `lt` fromIntegral nCols) $ do
                    let base = tx * roundsE
                    cRef <- JM.peekElemOff smem base >>= newRef
                    rangeM 1 roundsE $ \r -> do
                      bv <- JM.peekElemOff smem (base + r)
                      cur <- readRef cRef
                      combFn cur bv >>= writeRef cRef
                    readRef cRef >>= \cFin -> JM.pokeElemOff smem cFin base
                  syncBlock
                  whenM_ (tx `eq` 0) $ do
                    aRef <- JM.peekElemOff smem 0 >>= newRef
                    rangeM 1 (fromIntegral nCols) $ \c -> do
                      bv <- JM.peekElemOff smem (c * roundsE)
                      cur <- readRef aRef
                      combFn cur bv >>= writeRef aRef
                    readRef aRef >>= writeRef outRef
              syncBlock
              readRef outRef

-- | Whether a hoisted reduction is large enough to warrant an all-SM 2-phase
-- cooperative grid reduction (using @coopReduceBuf@ + 'syncGrid') rather than
-- CTA-local warp-shuffle reduction ('evalHoistedReducesCUDA', zero 'syncGrid').
isGridHoistedReduce :: DimEnv -> Int -> HoistedReduce -> Bool
isGridHoistedReduce dEnv blkSz (HoistedReduce _ m sh _ _ _ gs) =
  sixEvalSize dEnv sh > max 32 blkSz
    && null gs
    && case lowerMonoidSpec m of
      LoweredMonoid (_ :: Proxy acc) _ _ _ _ -> sizeOf (undefined :: acc) <= 16

-- | All-SM 2-phase cooperative grid reduction for hoisted loop-invariant
-- 'EReduce' expressions using 4 disjoint slots in @coopReduceBuf@ + @syncGrid@.
-- Groups up to 4 independent same-domain reductions into ONE shared grid-stride
-- loop and only 2 @syncGrid@ barriers total (instead of 12)!
{-# INLINABLE evalHoistedReducesGridCUDA #-}
evalHoistedReducesGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  Int -> -- slotBytes (coopReduceSlotBytes cfg)
  Int -> -- blkSz
  e (Ptr Word8) ->
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesGridCUDA _ _ _ [] env = pure env
evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf (hr0@(HoistedReduce vid0 _ rSh0 _ _ _ _) : rest0) env =
  let dEnv = leDimEnv env
      redDim = sixEvalSize dEnv rSh0
      canGridRed hr@(HoistedReduce _ _ sh _ _ _ _) =
        sixEvalSize dEnv sh == redDim && isGridHoistedReduce dEnv blkSz hr
   in if canGridRed hr0
        then do
          let peel :: Int -> IS.IntSet -> [HoistedReduce] -> ([HoistedReduce], [HoistedReduce])
              peel 0 _ xs = ([], xs)
              peel _ _ [] = ([], [])
              peel remCap seenVids xs@(hr@(HoistedReduce v1 _ _ _ _ _ _) : more)
                | canGridRed hr && not (hoistedReduceMentionsAnyVar seenVids hr) =
                    let (bs, tailRest) = peel (remCap - 1) (IS.insert v1 seenVids) more
                     in (hr : bs, tailRest)
                | otherwise = ([], xs)
              (extraHrs, restAfter) = peel 3 (IS.singleton vid0) rest0
              batchHrs = hr0 : extraHrs
          envBatch <-
            foldM
              (\eAcc (HoistedReduce _ _ _ _ _ pls _) -> evalHoistedLetsCPU pls eAcc)
              env
              batchHrs
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
              blkE = fromIntegral (max 1 blkSz) :: e Int64
              gIters = (gDimE + blkE - 1) `quotient` blkE
          items <-
            mapM
              ( \(slotIdx, HoistedReduce vid mon _ rVar (b :: RawExpr bA) _ _) ->
                  case lowerMonoidSpec mon of
                    LoweredMonoid (_ :: Proxy bAcc) emptyM injectM combineM finalizeM ->
                      withJanusType @bA @e $
                        withJanusType @bAcc @e $ do
                          let !fBody = compileExpr1 envBatch rVar b
                              !combFn = compileLoweredCombine dEnv mon combineM
                              slotPtr =
                                if slotIdx == 0
                                  then coopReduceBuf
                                  else ptrAdd coopReduceBuf (fromIntegral (slotIdx * slotBytes))
                              partBuf = fromVoidPtr (toVoidPtr slotPtr) :: e (Ptr bAcc)
                          accRef <- emptyM dEnv >>= newRef
                          let stepFn k = do
                                v <- fBody k
                                cur <- readRef accRef
                                inj <- injectM dEnv v
                                nxt <- combFn cur inj
                                writeRef accRef nxt
                              phase1Fn = do
                                wIn <- readRef accRef
                                blkOut <- blockReduceValCUDA @bAcc blkSz (emptyM dEnv) combFn wIn
                                whenM_ (tx `eq` 0) $ JM.pokeElemOff partBuf blkOut bid
                              phase2Fn = do
                                gRef <- emptyM dEnv >>= newRef
                                rangeM 0 gIters $ \step -> do
                                  let bIdx = tx + step * blkE
                                  whenM_ (bIdx `lt` gDimE) $ do
                                    pv <- JM.peekElemOff partBuf bIdx
                                    cur <- readRef gRef
                                    nxt <- combFn cur pv
                                    writeRef gRef nxt
                                gIn <- readRef gRef
                                gOut <- blockReduceValCUDA @bAcc blkSz (emptyM dEnv) combFn gIn
                                whenM_ (tx `eq` 0) $ JM.pokeElemOff partBuf gOut 0
                              readFinFn = do
                                finAcc <- JM.peekElemOff partBuf 0
                                fin <- finalizeM dEnv finAcc
                                pure (vid, SomeExp fin)
                          pure (CUDAGridBatchItem stepFn phase1Fn phase2Fn readFinFn)
              )
              (zip [0 :: Int ..] batchHrs)
          gridStride1D redDim $ \k ->
            mapM_ (\it -> cgbStep it k) items
          mapM_ cgbPhase1 items
          syncGrid
          whenM_ (bid `eq` 0) $
            mapM_ cgbPhase2 items
          syncGrid
          boundPairs <- mapM cgbReadFin items
          when (any (isGridHoistedReduce dEnv blkSz) restAfter) syncGrid
          let envNext = foldl' (\eAcc (v, se) -> eAcc {leScalarVars = IM.insert v se (leScalarVars eAcc)}) env boundPairs
          evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf restAfter envNext
        else do
          let (ctaChunk, afterCta) = span (not . isGridHoistedReduce dEnv blkSz) (hr0 : rest0)
          envNext <- evalHoistedReducesCUDA blkSz ctaChunk env
          evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf afterCta envNext

--------------------------------------------------------------------------------
-- 2. Polymorphic `CmdCUDA` Kernel Templates (Native GPU + CUDAIO + CUDADejaFu!)
--------------------------------------------------------------------------------

-- | Staged elementwise kernel setup for 'NFor' using direct @tid < N@ indexing
-- when the launch grid covers @nElems@: preloads scalar nodes and compiles
-- @body@ ONCE per launch before executing across threads.
{-# INLINABLE cudaForKernelDirectSetup #-}
cudaForKernelDirectSetup ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Map.Map Digest SomeScalarNode ->
  CUlaunchConfig ->
  Int ->
  Int ->
  RawExpr a ->
  e (Ptr a) ->
  LowerEnv m e ->
  m (m ())
cudaForKernelDirectSetup sNodes lcfg nElems ixVar body outPtr env =
  withJanusType @a @e $ do
    envPre <- preloadScalarNodes sNodes env
    let !fBody = compileExpr1 envPre ixVar body
    pure $
      withCUDA1DIndex lcfg nElems $ \i -> do
        val <- fBody i
        JM.pokeElemOff outPtr val i

-- | Grid-stride coalesced elementwise kernel for 'NFor'.
{-# INLINABLE cudaForKernel #-}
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
    envPre <- preloadScalarNodes (collectExprScalarNodes Set.empty body) env
    let !fBody = compileExpr1 envPre ixVar body
    (tid0, stride) <- globalThreadId1D
    let nE = fromIntegral nElems :: e Int64
        iters = (nE + stride - 1) `quotient` stride
    rangeM 0 iters $ \k -> do
      let i = tid0 + k * stride
      whenM_ (i `lt` nE) $ do
        val <- fBody i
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
{-# INLINABLE cudaScatterKernel #-}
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
        !fIx = compileIx1 env srcVar dstIx
        !fVal = compileExpr1 env srcVar valE
    rangeM 0 iters $ \k -> do
      let j = tid0 + k * stride
      whenM_ (j `lt` nS) $ do
        dstOrd <- fIx j
        val <- fVal j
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
  forall sr a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorSemiring sr a) =>
  CUDARunnerM baseM kM kE ->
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
          bkCand = max 4 (min (min 32 (max 4 kDim)) (maybe (max 4 (cudaTileDim cfg)) gmsKTile mSched))
          useDb0 = maybe False gmsDoubleBuffer mSched && kDim > 4 * bkCand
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
          useDb = maybe False gmsDoubleBuffer mSched && kDim > 4 * bk && smemBytesFor bk 2 <= gpuSmemPerBlockBytes gpu
          useCpA = maybe False gmsUseCpAsync mSched && useDb && gpuSupportsCpAsync gpu
          unrollK = max 1 (min 8 (maybe (min 8 bk) gmsUnrollK mSched))
          stages = if useDb then 2 else 1
          smemAElems = stages * bm * (bk + pad)
          smemBElems = stages * bk * (bn + pad)
          gX = max 1 ((nDim + bn - 1) `div` bn)
          gY = max 1 ((mDim + bm - 1) `div` bm)
          nKTiles = (kDim + bk - 1) `div` bk
          rawSk = max 1 (min 4 (maybe 1 gmsSplitK mSched))
          mBounds = adaptiveLaunchBounds (mkLaunch3D gX gY (max 1 bDim) bx by 1) 32 (fmap (\gs -> (bx * by, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched)
          isTinyDirectGemm =
            mDim * nDim * kDim < 1024
              && bDim * mDim * nDim <= 64
              && isNothing (cudaScheduleOverride cfg)
              && isNothing mTriOut
              && rawSk <= 1
          runTinyDirectGemm =
            let totalOut = bDim * mDim * nDim
                lcfgTiny = mkLaunch1D (cudaBlockSize cfg) totalOut
                mTinyBounds = adaptiveLaunchBounds lcfgTiny 24 (fmap (\gs -> (bx * by, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched)
             in launchWithEnvBounds runner envSpec lcfgTiny mTinyBounds $ \(env :: LowerEnv cudaM e) ->
                  withJanusType @a @e $
                    withJanusType @Int64 @e $ do
                      let (aMap, bMap) = geometryIndexMaps geom
                          srcA = mkA env
                          srcB = mkB env
                          readSrcA off = case srcA of
                            CUDAPtr p -> JM.peekElemOff p off
                            CUDAVirtual f -> f off
                          readSrcB off = case srcB of
                            CUDAPtr p -> JM.peekElemOff p off
                            CUDAVirtual f -> f off
                          mnE = fromIntegral (mDim * nDim) :: e Int64
                          nE = fromIntegral nDim :: e Int64
                          kE = fromIntegral kDim :: e Int64
                      withCUDA1DIndex lcfgTiny totalOut $ \outIdx -> do
                        let bIdx = if bDim <= 1 then 0 else outIdx `quotient` mnE
                            remMN = if bDim <= 1 then outIdx else outIdx `remainder` mnE
                            mIdx = remMN `quotient` nE
                            nIdx = remMN `remainder` nE
                            aBase = cimBatchOff aMap bIdx + cimRowOff aMap mIdx
                            bBase = cimBatchOff bMap bIdx + cimColOff bMap nIdx
                        accRef <- newRef (semiringZero pSR (Proxy @a))
                        rangeM 0 kE $ \k -> do
                          va <- readSrcA (aBase + cimColOff aMap k)
                          vb <- readSrcB (bBase + cimRowOff bMap k)
                          cur <- readRef accRef
                          writeRef accRef (semiringFMA pSR cur va vb)
                        fin <- readRef accRef
                        writeOut env bIdx mIdx nIdx fin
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
      if isTinyDirectGemm
        then runTinyDirectGemm
        else case splitKTargetEff of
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

{-# INLINABLE launchStage #-}
{-# SPECIALIZE launchStage :: CUDARunnerM IO CUDAIOM CUDAIO -> CUDAEnvSpec -> CUDACompileConfig -> DimEnv -> Int -> Int -> SomeStage -> IO () #-}
launchStage ::
  forall baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  Int ->
  Int ->
  SomeStage ->
  baseM ()
launchStage runner envSpec _ dEnv extraBaseOff _ (SomeKernelStage callD call _ _) =
  let spec = kcSpec call
   in case kpLowerCUDA spec of
        Just (CUDAKernelLowering mkL body) ->
          launchWithEnv runner envSpec (mkL dEnv) $ \env ->
            let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
             in body extraBuf (gatherHViewsCUDA env (kcArgs call)) (gatherOutHViewsCUDA env callD (kpOutShapes spec))
        Nothing ->
          error ("launchStage: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
launchStage runner envSpec cfg _ extraBaseOff _ (SomeSTMultiStage callD call _ _) =
  let stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
   in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff IM.empty (smcStmts call) $ \blkSz aliasedOuts env' ->
        copySTMultiOutsCUDACoop aliasedOuts blkSz callD (smcOuts call) env'
launchStage runner envSpec cfg dEnv extraBaseOff coopReduceOff stg@(SomeStage dig node nElems _ mTree _) =
  case node of
    NInput {} -> pure ()
    NAnnotate _ _ inner ->
      launchWithEnvSyncFreeSetup runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env -> do
        let !srcP = lookupNodePtr inner env
            !dstP = lookupNodePtr node env
        pure $
          if cudaEnableVectorLoads cfg
            then cudaVecCopyKernel nElems srcP dstP
            else cudaCopyKernel nElems srcP dstP
    NFor _ _ v (body :: RawExpr elemA) ->
      let (hReds, body') = hoistExprInvariantReduces dEnv (if nElems == 1 then -1 else v) nElems body
          hasBigHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
          !sNodes = collectExprScalarNodes (Set.singleton dig) body
       in if nElems <= cudaBlockSize cfg && hasBigHoist && cudaBlockSize cfg >= 32
            then
              let redBlk = max 32 (min (cudaBlockSize cfg) (max 128 (nextPow2 (max 1 nElems))))
                  lcfg = mkLaunch2D 1 1 redBlk 1
               in launchWithEnv runner envSpec lcfg $ \env ->
                    withJanusType @elemA @kE $ do
                      envPre <- preloadScalarNodes sNodes env
                      let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert v 0 (leIxVars envPre)} else envPre
                      envHoist <- evalHoistedReducesCUDA redBlk hReds envIx0
                      ti <- ask
                      let tx = toIntegral (_cudaThreadInfoThreadIdxX ti)
                          outPtr = lookupNodePtr node envHoist
                          !fBody = compileExpr1 envHoist v body'
                      whenM_ (tx `lt` fromIntegral nElems) $ do
                        val <- fBody tx
                        JM.pokeElemOff outPtr val tx
            else
              case crmKind runner of
                CUDARunnerCUDAIO ->
                  launchWithEnvSyncFreeSetup runner envSpec (mkLaunch1D 1 1) $ \env ->
                    withJanusType @elemA @CUDAIO $ do
                      envPre <- preloadScalarNodes sNodes env
                      let CUDAIO outPtr = lookupNodePtr node envPre
                          envIO = lowerEnvCUDAIOToIO envPre
                      case tryRunFastForRangeIO envIO v body outPtr 0 (fromIntegral nElems) 1 of
                        Just fastAct -> pure (liftIO fastAct)
                        Nothing ->
                          let !fBody = compileExpr1 envPre v body
                           in pure $
                                rangeM 0 (fromIntegral nElems) $ \i -> do
                                  val <- fBody i
                                  JM.pokeElemOff (CUDAIO outPtr) val i
                CUDARunnerGeneric ->
                  let lcfg = mkLaunch1D (cudaBlockSize cfg) nElems
                   in launchWithEnvSyncFreeSetup runner envSpec lcfg $ \env ->
                        cudaForKernelDirectSetup sNodes lcfg nElems v body (lookupNodePtr node env) env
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
          launchWithEnvSyncFreeSetup runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env -> do
            let !srcP = lookupNodePtr inner env
                !dstP = lookupNodePtr node env
            pure (cudaReindexKernel nElems dEnv morph srcP dstP)
    NScatter _ mon _ sj v dstIx (valE :: RawExpr scA) -> do
      let nSrc = sixEvalSize dEnv sj
      if nSrc <= 1
        then
          launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \(env :: LowerEnv cudaM e) ->
            withJanusType @scA @e $ do
              let outP = lookupNodePtr node env
              z <- evalMonoidEmptyValE dEnv mon
              rangeM 0 (fromIntegral nElems) $ \k -> JM.pokeElemOff outP z k
              when (nSrc == 1) $ do
                let env1 = env {leIxVars = IM.insert v (0 :: e Int64) (leIxVars env)}
                dstOrd <- evalIxE env1 dstIx
                val <- evalExprE env1 valE
                cur <- JM.peekElemOff outP dstOrd
                nxt <- evalMonoidCombineValE dEnv mon cur val
                JM.pokeElemOff outP nxt dstOrd
        else do
          launchWithEnvSyncFreeSetup runner envSpec (mkLaunch1D (cudaBlockSize cfg) nElems) $ \env -> do
            let !outP = lookupNodePtr node env
            z <- evalMonoidEmptyValE dEnv mon
            pure (cudaFillValKernel (pure z) nElems outP)
          launchWithEnvSyncFreeSetup runner envSpec (mkLaunch1D (cudaBlockSize cfg) nSrc) $ \env ->
            withJanusType @scA @kE $ do
              let !outP = lookupNodePtr node env
                  !fIx = compileIx1 env v dstIx
                  !fVal = compileExpr1 env v valE
              pure $ do
                (tid0, stride) <- globalThreadId1D
                let nS = fromIntegral nSrc :: kE Int64
                    iters = (nS + stride - 1) `quotient` stride
                rangeM 0 iters $ \k -> do
                  let j = tid0 + k * stride
                  whenM_ (j `lt` nS) $ do
                    dstOrd <- fIx j
                    val <- fVal j
                    monoidSpecAtomicUpdate dEnv mon (ptrIndex outP dstOrd) val
    NRunAccum _ mon _ (AccumProgram stms) ->
      launchAccumFullCUDA runner envSpec cfg dEnv mon nElems nElems (bufRefOfNode (cesAliases envSpec) node) stms
    NRunST _ _ (STProgram stms resId) ->
      let stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
       in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff IM.empty stms $ \blkSz aliasedOuts env' ->
            unless (IS.member resId aliasedOuts) $
              copyMTabCUDACoop blkSz resId (lookupNodePtr node env') env' nElems
    NRunSTOut _ call _ ->
      let callD = smcDigest call
          stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
       in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff IM.empty (smcStmts call) $ \blkSz aliasedOuts env' ->
            copySTMultiOutsCUDACoop aliasedOuts blkSz callD (smcOuts call) env'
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
    NIterate {} ->
      let (blkSz, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
       in crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
            env <- buildCUDAEnv envSpec inArr scratchP outArr
            let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
            execStageGridCUDA (crmKind runner) cfg dEnv blkSz coopReduceBuf extraBaseOff stg env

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
  forall acc baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar acc) =>
  CUDARunnerM baseM kM kE ->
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
  forall a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar a) =>
  CUDARunnerM baseM kM kE ->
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

isAccumWriteCUDA :: AccumStmt i a -> Bool
isAccumWriteCUDA (AccumWrite {}) = True
isAccumWriteCUDA _ = False

-- | Statically evaluate a constant 'IxExpr' to its flat row-major ordinal.
evalConstIxOrd :: DimEnv -> IxExpr k -> Maybe Int
evalConstIxOrd dEnv = \case
  RIxConst k _ -> Just k
  RIxPair a b -> do
    oa <- evalConstIxOrd dEnv a
    ob <- evalConstIxOrd dEnv b
    let szB = sixEvalSize dEnv (ixExprShape b)
    pure (oa * szB + ob)
  RIxInL _ a -> evalConstIxOrd dEnv a
  RIxInR sa b -> do
    ob <- evalConstIxOrd dEnv b
    pure (sixEvalSize dEnv sa + ob)
  RIxTag _ a -> evalConstIxOrd dEnv a
  RIxUntag a -> evalConstIxOrd dEnv a
  RIxFromOrd _ e -> fromIntegral <$> evalConstInt64 e
  _ -> Nothing
  where
    evalConstInt64 :: RawExpr Int64 -> Maybe Int64
    evalConstInt64 = \case
      ELit _ k -> Just k
      EBinOp _ BAdd x y -> (+) <$> evalConstInt64 x <*> evalConstInt64 y
      EBinOp _ BSub x y -> (-) <$> evalConstInt64 x <*> evalConstInt64 y
      EBinOp _ BMul x y -> (*) <$> evalConstInt64 x <*> evalConstInt64 y
      _ -> Nothing

-- | Collect the sorted unique constant target ordinals of an 'AccumStmt' body
-- iff EVERY 'AccumWrite' inside targets a statically constant in-bounds ordinal.
extractConstAccumTargets :: DimEnv -> Int -> [AccumStmt i a] -> Maybe [Int]
extractConstAccumTargets dEnv nElems stms = IS.toAscList <$> goList IS.empty stms
  where
    goList acc [] = Just acc
    goList acc (s : ss) = case s of
      AccumWrite ix _ -> do
        k <- evalConstIxOrd dEnv ix
        if k >= 0 && k < nElems
          then goList (IS.insert k acc) ss
          else Nothing
      AccumParFor _ _ body -> goList acc body >>= (`goList` ss)
      AccumWhen _ body -> goList acc body >>= (`goList` ss)

-- | Execute 'AccumStmt's serially (ZERO atomics!) into @outRef@ with batched
-- 'AccumWrite' evaluation for full 'Janus.CSE' expression sharing.
execAccumBodySerialCUDA ::
  forall i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumBodySerialCUDA mon outRef env = goList
  where
    dEnv = leDimEnv env
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteCUDA s =
          let (writes, afterW) = span isAccumWriteCUDA stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                pairs <-
                  mapM
                    ( \case
                        AccumWrite ix valE -> (,) <$> evalIxE env ix <*> evalExprE env valE
                        _ -> error "execAccumBodySerialCUDA: expected AccumWrite"
                    )
                    batch
                forM_ pairs $ \(ord, val) ->
                  case outRef of
                    BufDigest dig -> serialUpdateDigestElemE @a mon env dig ord val
                    _ -> do
                      let ptr = resolveBufRef @a env outRef
                      cur <- JM.peekElemOff ptr ord
                      nxt <- evalMonoidCombineValE dEnv mon cur val
                      JM.pokeElemOff ptr nxt ord
                goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
              rangeM 0 n $ \j ->
                execAccumBodySerialCUDA mon outRef (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Execute 'AccumStmt's into a raw pointer @dstPtr@ (e.g., @__shared__@
-- array) via 'monoidSpecAtomicUpdate', batching sibling 'AccumWrite's.
execAccumBodyPtrAtomicCUDA ::
  forall i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumBodyPtrAtomicCUDA mon dstPtr env = goList
  where
    dEnv = leDimEnv env
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteCUDA s =
          let (writes, afterW) = span isAccumWriteCUDA stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                pairs <-
                  mapM
                    ( \case
                        AccumWrite ix valE -> (,) <$> evalIxE env ix <*> evalExprE env valE
                        _ -> error "execAccumBodyPtrAtomicCUDA: expected AccumWrite"
                    )
                    batch
                forM_ pairs $ \(ord, val) ->
                  monoidSpecAtomicUpdate dEnv mon (ptrIndex dstPtr ord) val
                goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
              rangeM 0 n $ \j ->
                execAccumBodyPtrAtomicCUDA mon dstPtr (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Execute constant-target 'AccumStmt's into per-thread private register
-- 'Ref's (zero atomics, zero shared-mem bank conflicts, batched writes!).
execAccumToRefsCUDA ::
  forall i a acc m e.
  (CmdCUDA m e, TensorScalar a, KnownJanusType e acc) =>
  (e a -> m (e acc)) ->
  (e acc -> e acc -> m (e acc)) ->
  IM.IntMap (Ref m e acc) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumToRefsCUDA injectFn combFn refMap env = goList
  where
    dEnv = leDimEnv env
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteCUDA s =
          let (writes, afterW) = span isAccumWriteCUDA stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                  pairs <-
                    mapM
                      ( \case
                          AccumWrite ix valE ->
                            case evalConstIxOrd dEnv ix of
                              Just k -> (\val -> (k, val)) <$> evalExprE env valE
                              Nothing -> error "execAccumToRefsCUDA: non-constant AccumWrite index"
                          _ -> error "execAccumToRefsCUDA: expected AccumWrite"
                      )
                      batch
                  forM_ pairs $ \(k, val) ->
                    case IM.lookup k refMap of
                      Just r -> do
                        cur <- readRef r
                        inj <- injectFn val
                        nxt <- combFn cur inj
                        writeRef r nxt
                      Nothing -> pure ()
                  goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
              rangeM 0 n $ \j ->
                execAccumToRefsCUDA injectFn combFn refMap (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Unified CUDA accumulator launcher replacing separate ZeroFill + atomicAdd
-- kernels with:
--   1. Single-thread fused zero + non-atomic execution when @n <= 1@ or no
--      top-level 'AccumParFor'.
--   2. Constant-target per-thread register accumulation + 1-syncBlock warp
--      shuffle reduction (0 global atomics & fused ZeroFill when single-block!).
--   3. Dynamic-index small-target @__shared__@ block privatization (0 global
--      atomics & fused ZeroFill when single-block!).
--   4. General fallback with batched writes.
launchAccumFullCUDA ::
  forall i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar a) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  MonoidSpec a ->
  Int -> -- logical nElems
  Int -> -- physical physElems
  CUDABufRef ->
  [AccumStmt i a] ->
  baseM ()
launchAccumFullCUDA runner envSpec cfg dEnv mon nElems physElems outRef stms =
  let blkCap = max 1 (cudaBlockSize cfg)
      elemB = sizeOf (undefined :: a)
      targetBytes = nElems * elemB
      isPlainContig = case outRef of
        BufDigest dig -> isNothing (specDigestLayoutInfo envSpec dig)
        _ -> True
      hasTopPar = any (\case AccumParFor {} -> True; _ -> False) stms
      launchFillZero =
        launchWithEnv runner envSpec (mkLaunch1D blkCap physElems) $ \env ->
          cudaFillZeroKernel @a dEnv mon physElems (resolveBufRef @a env outRef)
   in case stms of
        -- Case 1: single-thread / non-parallel -> 1 kernel, fused zero, 0 atomics!
        _ | not hasTopPar ->
          launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \(env :: LowerEnv cudaM e) ->
            withJanusType @a @e $ do
              let outP = resolveBufRef @a env outRef
              z <- evalMonoidEmptyValE dEnv mon
              rangeM 0 (fromIntegral physElems) $ \k -> JM.pokeElemOff outP z k
              execAccumBodySerialCUDA mon outRef env stms
        [AccumParFor sh v body] ->
          let n = sixEvalSize dEnv sh
           in if n <= 1
                then
                  launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \(env :: LowerEnv cudaM e) ->
                    withJanusType @a @e $ do
                      let outP = resolveBufRef @a env outRef
                      z <- evalMonoidEmptyValE dEnv mon
                      rangeM 0 (fromIntegral physElems) $ \k -> JM.pokeElemOff outP z k
                      when (n == 1) $
                        execAccumBodySerialCUDA mon outRef (env {leIxVars = IM.insert v (0 :: e Int64) (leIxVars env)}) body
                else case (isPlainContig && blkCap >= 32, extractConstAccumTargets dEnv nElems body, lowerMonoidSpec mon) of
                  -- Case 2: constant-target register + warp-shuffle reduction!
                  (True, Just constOrds, LoweredMonoid (pAcc :: Proxy acc) emptyM injectM combineM finalizeM)
                    | not (null constOrds),
                      length constOrds <= 48,
                      monoidSupportsWarpShfl pAcc ->
                        let mTargets = length constOrds
                            rawBlk = if n <= 32 then 32 else if n <= 64 then 64 else if n <= 128 then 128 else 256
                            blkSz = max 32 (min ((blkCap `div` 32) * 32) rawBlk)
                            nWarps = blkSz `div` 32
                            singleBlk = n <= max 512 (blkSz * 8)
                            gridDim = if singleBlk then 1 else min 64 ((n + blkSz - 1) `div` blkSz)
                         in do
                              unless singleBlk launchFillZero
                              launchWithEnv runner envSpec (mkLaunch2D gridDim 1 blkSz 1) $ \(env :: LowerEnv cudaM e) ->
                                withJanusType @a @e $
                                  withJanusType @acc @e $ do
                                    let outP = resolveBufRef @a env outRef
                                        !combFn = compileLoweredCombine dEnv mon combineM
                                        !injFn = injectM dEnv
                                    ti <- ask
                                    let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                        lane = tx `remainder` 32
                                        warpId = tx `quotient` 32
                                        blkE = fromIntegral blkSz :: e Int64
                                    (tid0, stride) <- globalThreadId1D
                                    let nE = fromIntegral n :: e Int64
                                        iters = (nE + stride - 1) `quotient` stride
                                    refPairs <- mapM (\k -> (\r -> (k, r)) <$> (emptyM dEnv >>= newRef)) constOrds
                                    let refMap = IM.fromList refPairs
                                    rangeM 0 iters $ \step -> do
                                      let j = tid0 + step * stride
                                      whenM_ (j `lt` nE) $
                                        execAccumToRefsCUDA injFn combFn refMap (env {leIxVars = IM.insert v j (leIxVars env)}) body
                                    when (singleBlk && mTargets < physElems) $ do
                                      z <- evalMonoidEmptyValE dEnv mon
                                      let zIters = (fromIntegral physElems + blkE - 1) `quotient` blkE :: e Int64
                                      rangeM 0 zIters $ \zs -> do
                                        let idx = tx + zs * blkE
                                        whenM_ (idx `lt` fromIntegral physElems) $ JM.pokeElemOff outP z idx
                                      syncBlock
                                    if nWarps == 1
                                      then
                                        forM_ refPairs $ \(k, r) -> do
                                          v0 <- readRef r
                                          (_, wOut) <- cudaWarpReduceVal @acc combFn v0
                                          whenM_ (tx `eq` 0) $ do
                                            fin <- finalizeM dEnv wOut
                                            if singleBlk
                                              then JM.pokeElemOff outP fin (fromIntegral k)
                                              else monoidSpecAtomicUpdate dEnv mon (ptrIndex outP (fromIntegral k)) fin
                                      else case someNatVal (fromIntegral (mTargets * nWarps)) of
                                        SomeNat pSm ->
                                          withSharedArray pSm $ \(sWarps :: e (Ptr acc)) -> do
                                            forM_ (zip [0 :: Int ..] refPairs) $ \(mIdx, (_, r)) -> do
                                              v0 <- readRef r
                                              (_, wOut) <- cudaWarpReduceVal @acc combFn v0
                                              whenM_ (lane `eq` 0) $
                                                JM.pokeElemOff sWarps wOut (fromIntegral (mIdx * nWarps) + warpId)
                                            syncBlock
                                            whenM_ (warpId `eq` 0) $
                                              forM_ (zip [0 :: Int ..] refPairs) $ \(mIdx, (k, _)) -> do
                                                bRef <- emptyM dEnv >>= newRef
                                                whenM_ (lane `lt` fromIntegral nWarps) $
                                                  JM.peekElemOff sWarps (fromIntegral (mIdx * nWarps) + lane) >>= writeRef bRef
                                                bIn <- readRef bRef
                                                (_, bOut) <- cudaWarpReduceVal @acc combFn bIn
                                                whenM_ (lane `eq` 0) $ do
                                                  fin <- finalizeM dEnv bOut
                                                  if singleBlk
                                                    then JM.pokeElemOff outP fin (fromIntegral k)
                                                    else monoidSpecAtomicUpdate dEnv mon (ptrIndex outP (fromIntegral k)) fin
                  -- Case 3: dynamic-index small-target __shared__ privatization!
                  _
                    | isPlainContig && nElems > 0 && nElems <= 1024 && targetBytes <= 8192 ->
                        case someNatVal (fromIntegral nElems) of
                          SomeNat pN ->
                            let blkSz = max 1 (min blkCap n)
                                singleBlk = n <= max 32 (blkSz * 16)
                                gridDim = if singleBlk then 1 else min 64 ((n + blkSz - 1) `div` blkSz)
                             in do
                                  unless singleBlk launchFillZero
                                  launchWithEnv runner envSpec (mkLaunch2D gridDim 1 blkSz 1) $ \(env :: LowerEnv cudaM e) ->
                                    withJanusType @a @e $
                                      withSharedArray pN $ \(sAcc :: e (Ptr a)) -> do
                                        ti <- ask
                                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                            blkE = fromIntegral blkSz :: e Int64
                                            nOutE = fromIntegral nElems :: e Int64
                                            outIters = (nOutE + blkE - 1) `quotient` blkE
                                        z <- evalMonoidEmptyValE dEnv mon
                                        rangeM 0 outIters $ \step -> do
                                          let idx = tx + step * blkE
                                          whenM_ (idx `lt` nOutE) $ JM.pokeElemOff sAcc z idx
                                        syncBlock
                                        (tid0, stride) <- globalThreadId1D
                                        let nE = fromIntegral n :: e Int64
                                            iters = (nE + stride - 1) `quotient` stride
                                        rangeM 0 iters $ \step -> do
                                          let j = tid0 + step * stride
                                          whenM_ (j `lt` nE) $
                                            execAccumBodyPtrAtomicCUDA mon sAcc (env {leIxVars = IM.insert v j (leIxVars env)}) body
                                        syncBlock
                                        let outP = resolveBufRef @a env outRef
                                        rangeM 0 outIters $ \step -> do
                                          let idx = tx + step * blkE
                                          whenM_ (idx `lt` nOutE) $ do
                                            sv <- JM.peekElemOff sAcc idx
                                            if singleBlk
                                              then JM.pokeElemOff outP sv idx
                                              else monoidSpecAtomicUpdate dEnv mon (ptrIndex outP idx) sv
                  -- Case 4: large-target general fallback
                  _ -> do
                    launchFillZero
                    launchAccumCUDA runner envSpec cfg dEnv mon outRef stms
        -- Multi-statement small-target single-CTA __shared__ privatization!
        -- Collapses ZeroFill + all merged AccumParFor/AccumWrite statements
        -- into ONE kernel launch with ZERO global atomics!
        _
          | isPlainContig && nElems > 0 && nElems <= 1024 && targetBytes <= 8192,
            let maxParN = maximum (1 : [sixEvalSize dEnv sh | AccumParFor sh _ _ <- stms])
                blkSz = max 1 (min blkCap maxParN),
            maxParN <= max 32 (blkSz * 16) ->
              case someNatVal (fromIntegral nElems) of
                SomeNat pN ->
                  launchWithEnv runner envSpec (mkLaunch2D 1 1 blkSz 1) $ \(env :: LowerEnv cudaM e) ->
                    withJanusType @a @e $
                      withSharedArray pN $ \(sAcc :: e (Ptr a)) -> do
                        ti <- ask
                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                            blkE = fromIntegral blkSz :: e Int64
                            nOutE = fromIntegral nElems :: e Int64
                            outIters = (nOutE + blkE - 1) `quotient` blkE
                        z <- evalMonoidEmptyValE dEnv mon
                        rangeM 0 outIters $ \step -> do
                          let idx = tx + step * blkE
                          whenM_ (idx `lt` nOutE) $ JM.pokeElemOff sAcc z idx
                        syncBlock
                        forM_ stms $ \case
                          AccumParFor sh v body -> do
                            let n = sixEvalSize dEnv sh
                                nE = fromIntegral n :: e Int64
                                iters = (nE + blkE - 1) `quotient` blkE
                            rangeM 0 iters $ \step -> do
                              let j = tx + step * blkE
                              whenM_ (j `lt` nE) $
                                execAccumBodyPtrAtomicCUDA mon sAcc (env {leIxVars = IM.insert v j (leIxVars env)}) body
                          other ->
                            whenM_ (tx `eq` 0) $
                              execAccumBodyPtrAtomicCUDA mon sAcc env [other]
                        syncBlock
                        let outP = resolveBufRef @a env outRef
                        rangeM 0 outIters $ \step -> do
                          let idx = tx + step * blkE
                          whenM_ (idx `lt` nOutE) $ do
                            sv <- JM.peekElemOff sAcc idx
                            JM.pokeElemOff outP sv idx
        _ -> do
          launchFillZero
          launchAccumCUDA runner envSpec cfg dEnv mon outRef stms

launchAccumCUDA ::
  forall i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar a) =>
  CUDARunnerM baseM kM kE ->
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
execAccumBodyCUDA mon outRef env = goList
  where
    dEnv = leDimEnv env
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteCUDA s =
          let (writes, afterW) = span isAccumWriteCUDA stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                pairs <-
                  mapM
                    ( \case
                        AccumWrite ix valE -> (,) <$> evalIxE env ix <*> evalExprE env valE
                        _ -> error "execAccumBodyCUDA: expected AccumWrite"
                    )
                    batch
                forM_ pairs $ \(ord, val) ->
                  case outRef of
                    BufDigest dig -> atomicUpdateDigestElemE @a mon env dig ord val
                    _ -> monoidSpecAtomicUpdate dEnv mon (ptrIndex (resolveBufRef @a env outRef) ord) val
                goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
              rangeM 0 n $ \j ->
                execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Largest power of 2 <= @min 256 (max 1 (cudaBlockSize cfg))@ for
-- cooperative single-CTA 'TensorST' launches.
coopSTBlockDim :: CUDACompileConfig -> Int
coopSTBlockDim cfg = go 1
  where
    cap = min 256 (max 1 (cudaBlockSize cfg))
    go k = if k * 2 <= cap then go (k * 2) else k

-- | Detect a top-level purely-parallel multi-block 'STParFor' (e.g.,
-- @raytrace@'s 750,000-ray generator: read-only / overwrite-before-read
-- direct-out 'STNewMTab's followed by ONE 'STParFor' with no collective ops
-- and no cross-thread reads of output MTabs).
matchMultiBlockSTParFor ::
  DimEnv ->
  STMTabPlan ->
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  Maybe ([STStmt], Int, Int, [STStmt]) -- (leading STNewMTabs, parN, parVar, parBody)
matchMultiBlockSTParFor dEnv stPlan inits stms =
  let (allocs, rest) = span (\case STNewMTab {} -> True; _ -> False) stms
      directIds = IM.keysSet (stmpDirectOutIds stPlan)
      skipIds = stmpSkipInitIds stPlan
      roIds = stmpReadOnlyIds stPlan
      allocOk = \case
        STNewMTab tid _ _ ->
          (IS.member tid directIds && IS.member tid skipIds)
            || (IS.member tid roIds && IM.notMember tid inits)
        _ -> False
      bodyHasCollective = any $ \case
        STNewMTab {} -> True
        STParFor {} -> True
        STReduce {} -> True
        STContractUpdate {} -> True
        STFor _ _ b -> bodyHasCollective b
        STWhile _ b -> bodyHasCollective b
        STWhen _ b -> bodyHasCollective b
        _ -> False
      exprReadsAnyTab :: forall t. IS.IntSet -> RawExpr t -> Bool
      exprReadsAnyTab tids = goE
        where
          goH :: HExprArgs ts -> Bool
          goH HANil = False
          goH (HACons e r) = goE e || goH r
          goIx :: forall k. IxExpr k -> Bool
          goIx = \case
            RIxPair a b -> goIx a || goIx b
            RIxFst p -> goIx p
            RIxSnd p -> goIx p
            RIxInL _ a -> goIx a
            RIxInR _ b -> goIx b
            RIxTag _ a -> goIx a
            RIxUntag a -> goIx a
            RIxApplyIso _ a -> goIx a
            RIxApplyPrism _ a -> goIx a
            RIxFromOrd _ e -> goE e
            _ -> False
          goE :: forall a. RawExpr a -> Bool
          goE = \case
            EReadMTab _ t _ ix -> IS.member t tids || goIx ix
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> goE x || goE y
            ECmp _ _ x y -> goE x || goE y
            ESelect _ c t f -> goE c || goE t || goE f
            EIf _ c t f -> goE c || goE t || goE f
            ELet _ _ r b -> goE r || goE b
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> goE r || goE i
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ _ b -> goE b
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            ERunSTScalar {} -> True
            EGuardedAffine _ _ ix _ b -> goIx ix || goE b
            _ -> False
      bodyReadsAnyTab tids = any $ \case
        STNewRef _ e -> exprReadsAnyTab tids e
        STWriteRef _ e -> exprReadsAnyTab tids e
        STWriteMTab _ _ _ e -> exprReadsAnyTab tids e
        STFor _ _ b -> bodyReadsAnyTab tids b
        STWhile c b -> exprReadsAnyTab tids c || bodyReadsAnyTab tids b
        STWhen c b -> exprReadsAnyTab tids c || bodyReadsAnyTab tids b
        _ -> False
   in case rest of
        [STParFor parSh pv parBody]
          | not (IS.null directIds),
            all allocOk allocs,
            not (bodyHasCollective parBody),
            not (bodyReadsAnyTab directIds parBody) ->
              Just (allocs, sixEvalSize dEnv parSh, pv, parBody)
        _ -> Nothing

-- | Launch a 'TensorST' block on CUDA with DPS 'STMTabPlan' (direct-output
-- aliasing, zero-copy read-only MTabs, overwrite-before-read init elision,
-- and full multi-block grid dispatch for top-level pure 'STParFor'!).
{-# INLINABLE launchSTBlockCUDAWithPlan #-}
{-# SPECIALIZE launchSTBlockCUDAWithPlan :: STMTabPlan -> CUDARunnerM IO CUDAIOM CUDAIO -> CUDAEnvSpec -> CUDACompileConfig -> Int -> IM.IntMap SomeSTInit -> [STStmt] -> (Int -> IS.IntSet -> LowerEnv CUDAIOM CUDAIO -> CUDAIOM ()) -> IO () #-}
launchSTBlockCUDAWithPlan ::
  (Monad baseM, CmdCUDA kM kE) =>
  STMTabPlan ->
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Int -> -- extraBaseOff
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  (Int -> IS.IntSet -> LowerEnv kM kE -> kM ()) ->
  baseM ()
launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits stms afterRun =
  let bDim = coopSTBlockDim cfg
      kind = crmKind runner
      dEnv = cesDimEnv envSpec
      blk1D = max 1 (cudaBlockSize cfg)
   in case matchMultiBlockSTParFor dEnv stPlan inits stms of
        Just (allocs, parN, pv, parBody)
          | parN >= 2 * blk1D ->
              let lcfgPar = mkLaunch1D blk1D parN
               in launchWithEnv runner envSpec lcfgPar $ \env -> do
                    let bindAlloc eAcc = \case
                          STNewMTab tid sh (initN :: RawNode sIx sA) ->
                            case IM.lookup tid (stmpDirectOutIds stPlan) of
                              Just outDig ->
                                eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                              Nothing ->
                                eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                          _ -> eAcc
                        envBound = foldl' bindAlloc env allocs
                        extraBuf = ptrAdd (leScratch envBound) (fromIntegral extraBaseOff)
                    withCUDA1DIndex lcfgPar parN $ \i -> do
                      let envI = envBound {leIxVars = IM.insert pv i (leIxVars envBound)}
                      _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf 0 envI IM.empty parBody
                      pure ()
                    -- Direct outputs are already written in-place; no post-copy needed.
                    afterRun 1 (IM.keysSet (stmpDirectOutIds stPlan)) envBound
        _ ->
          if stStmtsHasParallel stms && bDim > 1
            then case someNatVal (fromIntegral bDim) of
              SomeNat pBlk ->
                launchWithEnv runner envSpec (mkLaunch2D 1 1 bDim 1) $ \env -> do
                  let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                  unless (IS.null (stDirtyW endSt)) syncBlock
                  afterRun bDim aliasedOuts env'
            else
              launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env -> do
                let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
                afterRun 1 aliasedOuts env'

-- | Per-'MTab' lazy synchronization hazard state inside a cooperative CTA
-- 'TensorST' block: @stDirtyW@ tracks 'MTab' IDs written since the last
-- 'syncBlock' and @stDirtyR@ tracks 'MTab' IDs read since the last 'syncBlock'.
-- A 'syncBlock' is emitted ONLY on demand when a RAW, WAR, or WAW hazard
-- actually occurs on a shared 'MTab' ID.
data STSyncState = STSyncState
  { stDirtyW :: !IS.IntSet,
    stDirtyR :: !IS.IntSet
  }
  deriving (Eq, Show)

stSyncEmpty :: STSyncState
stSyncEmpty = STSyncState IS.empty IS.empty

stSyncJoin :: STSyncState -> STSyncState -> STSyncState
stSyncJoin (STSyncState w1 r1) (STSyncState w2 r2) =
  STSyncState (IS.union w1 w2) (IS.union r1 r2)

stHasHazard :: STSyncState -> IS.IntSet -> IS.IntSet -> Bool
stHasHazard (STSyncState dW dR) rSet wSet =
  not (IS.disjoint dW rSet)
    || not (IS.disjoint dR wSet)
    || not (IS.disjoint dW wSet)

stSyncMark :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncMark (STSyncState dW dR) rSet wSet =
  STSyncState (IS.union dW wSet) (IS.union dR rSet)

stSyncAfter :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncAfter st rSet wSet
  | stHasHazard st rSet wSet = STSyncState wSet rSet
  | otherwise = stSyncMark st rSet wSet

ixReadMTabs :: IxExpr k -> IS.IntSet
ixReadMTabs = \case
  RIxPair a b -> IS.union (ixReadMTabs a) (ixReadMTabs b)
  RIxFst p -> ixReadMTabs p
  RIxSnd p -> ixReadMTabs p
  RIxInL _ a -> ixReadMTabs a
  RIxInR _ b -> ixReadMTabs b
  RIxTag _ a -> ixReadMTabs a
  RIxUntag a -> ixReadMTabs a
  RIxApplyIso _ a -> ixReadMTabs a
  RIxApplyPrism _ a -> ixReadMTabs a
  RIxFromOrd _ e -> exprReadMTabs e
  _ -> IS.empty

exprReadMTabs :: RawExpr a -> IS.IntSet
exprReadMTabs root = fst (go Set.empty root)
  where
    goH :: Set.Set Digest -> HExprArgs ts -> (IS.IntSet, Set.Set Digest)
    goH s HANil = (IS.empty, s)
    goH s (HACons e rest) =
      let (r1, s1) = go s e
          (r2, s2) = goH s1 rest
       in (IS.union r1 r2, s2)
    go2 :: forall c d. Set.Set Digest -> RawExpr c -> RawExpr d -> (IS.IntSet, Set.Set Digest)
    go2 s x y =
      let (r1, s1) = go s x
          (r2, s2) = go s1 y
       in (IS.union r1 r2, s2)
    go3 :: forall c d. Set.Set Digest -> RawExpr Bool -> RawExpr c -> RawExpr d -> (IS.IntSet, Set.Set Digest)
    go3 s c t f =
      let (r1, s1) = go s c
          (r2, s2) = go2 s1 t f
       in (IS.union r1 r2, s2)
    go :: Set.Set Digest -> RawExpr b -> (IS.IntSet, Set.Set Digest)
    go s expr
      | Set.member ed s = (IS.empty, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                EReadMTab _ tid _ ix -> (IS.insert tid (ixReadMTabs ix), s0)
                EOrd _ ix -> (ixReadMTabs ix, s0)
                EIndex _ _ ix -> (ixReadMTabs ix, s0)
                EUnOp _ _ x -> go s0 x
                EBinOp _ _ x y -> go2 s0 x y
                ECmp _ _ x y -> go2 s0 x y
                ESelect _ c t f -> go3 s0 c t f
                EIf _ c t f -> go3 s0 c t f
                ELet _ _ r b -> go2 s0 r b
                ECast _ x -> go s0 x
                ERealPart _ x -> go s0 x
                EImagPart _ x -> go s0 x
                EMkComplex _ r i -> go2 s0 r i
                EReduce _ _ _ _ b -> go s0 b
                EScalarPrim _ _ args -> goH s0 args
                EAnnotate _ _ x -> go s0 x
                ERunSTScalar _ (STProgram stms res) ->
                  let (rS, _) = stmtsReadWriteMTabs IM.empty stms
                      (rE, s1) = go s0 res
                   in (IS.union rS rE, s1)
                EGuardedAffine _ _ ix _ b ->
                  let (rB, s1) = go s0 b
                   in (IS.union (ixReadMTabs ix) rB, s1)
                _ -> (IS.empty, s0)
      where
        ed = rawExprDigest expr

stContractSliceMTabs :: STMTabSlice a -> STMTabSlice a -> STMTabSlice a -> (IS.IntSet, IS.IntSet)
stContractSliceMTabs sA sB sC =
  let sliceExprs s = IS.unions (map exprReadMTabs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
      rSet = IS.unions [IS.fromList [smsTabId sA, smsTabId sB, smsTabId sC], sliceExprs sA, sliceExprs sB, sliceExprs sC]
      wSet = IS.singleton (smsTabId sC)
   in (rSet, wSet)

stmtsReadWriteMTabs :: IM.IntMap SomeSTInit -> [STStmt] -> (IS.IntSet, IS.IntSet)
stmtsReadWriteMTabs inits = foldl' step (IS.empty, IS.empty)
  where
    step (!rAcc, !wAcc) = \case
      STNewRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STWriteRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STNewMTab tid _ _ ->
        let rInit = case IM.lookup tid inits of
              Just (SomeSTInit _ _ e) -> exprReadMTabs e
              Nothing -> IS.empty
         in (IS.union rAcc rInit, IS.insert tid wAcc)
      STWriteMTab tid _ ix e ->
        (IS.union rAcc (IS.union (ixReadMTabs ix) (exprReadMTabs e)), IS.insert tid wAcc)
      STFor _ _ b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc rB, IS.union wAcc wB)
      STWhile c b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc (IS.union (exprReadMTabs c) rB), IS.union wAcc wB)
      STWhen c b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc (IS.union (exprReadMTabs c) rB), IS.union wAcc wB)
      STParFor _ _ b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc rB, IS.union wAcc wB)
      STReduce _ _ _ e _ -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STContractUpdate _ _ sA sB sC _ ->
        let (rC, wC) = stContractSliceMTabs sA sB sC
         in (IS.union rAcc rC, IS.union wAcc wC)

-- | Exact static simulator of 'STSyncState' transitions across 'STStmt' lists,
-- used to compute sound post-fixpoint entry/exit states for 'STFor', 'STWhile',
-- and 'STWhen'.
stStmtsExitState :: DimEnv -> IM.IntMap SomeSTInit -> STSyncState -> [STStmt] -> STSyncState
stStmtsExitState _ _ cur [] = cur
stStmtsExitState dEnv inits cur stms@(s : rest) =
  let (serialRun, restAfterSerial) = span isCoalesceableSerialST stms
   in if not (null serialRun)
        then
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
           in stStmtsExitState dEnv inits (stSyncAfter cur rSet wSet) restAfterSerial
        else
          let nextSt = case s of
                STNewRef _ (EReduce {}) -> stSyncEmpty
                STNewRef _ e -> stSyncAfter cur (exprReadMTabs e) IS.empty
                STWriteRef _ (EReduce {}) -> stSyncEmpty
                STWriteRef _ e -> stSyncAfter cur (exprReadMTabs e) IS.empty
                STNewMTab tid _ _ ->
                  let rInit = case IM.lookup tid inits of
                        Just (SomeSTInit _ _ e) -> exprReadMTabs e
                        Nothing -> IS.empty
                   in stSyncJoin cur (stSyncAfter cur rInit (IS.singleton tid))
                STWriteMTab tid _ ix e ->
                  stSyncAfter cur (IS.union (ixReadMTabs ix) (exprReadMTabs e)) (IS.singleton tid)
                STParFor _ _ b ->
                  let (rSet, wSet) = stmtsReadWriteMTabs inits b
                   in stSyncAfter cur rSet wSet
                STReduce {} -> stSyncEmpty
                STContractUpdate {} -> stSyncEmpty
                STWhen cond body ->
                  let stAfterC = stSyncAfter cur (exprReadMTabs cond) IS.empty
                      stBody = stStmtsExitState dEnv inits stAfterC body
                   in stSyncJoin stAfterC stBody
                STFor sh _ body ->
                  let n = sixEvalSize dEnv sh
                   in if n <= 0
                        then cur
                        else
                          let fixF stIn =
                                let nxt = stSyncJoin stIn (stStmtsExitState dEnv inits stIn body)
                                 in if nxt == stIn then stIn else fixF nxt
                              stLoop = fixF cur
                           in stStmtsExitState dEnv inits stLoop body
                STWhile cond body ->
                  let cR = exprReadMTabs cond
                      st1 = if stHasHazard cur cR IS.empty then stSyncEmpty else cur
                      stepBody stIn =
                        let stBodyIn = stSyncMark stIn cR IS.empty
                            stBodyEnd = stStmtsExitState dEnv inits stBodyIn body
                         in if not (IS.disjoint (stDirtyW stBodyEnd) cR)
                              then stSyncEmpty
                              else stBodyEnd
                      fixW stIn =
                        let nxt = stSyncJoin stIn (stepBody stIn)
                         in if nxt == stIn then stIn else fixW nxt
                      stLoop = fixW st1
                   in stSyncMark stLoop cR IS.empty
           in stStmtsExitState dEnv inits nextSt rest

-- | True when an 'STStmt' contains NO collective ops ('STNewMTab', 'STParFor',
-- 'STReduce', 'STContractUpdate'), does NOT introduce an outer 'STNewRef',
-- mutates ONLY locally-created 'STRef's, and performs at least one 'STWriteMTab'.
-- Contiguous runs of such statements coalesce safely into a single
-- @if (tid == 0) { ... } __syncthreads();@ block!
isCoalesceableSerialST :: STStmt -> Bool
isCoalesceableSerialST stmt =
  case stmt of
    STNewRef {} -> False
    _ ->
      let (ok, hasW) = checkStmt IS.empty stmt
       in ok && hasW
  where
    checkList :: IS.IntSet -> [STStmt] -> (Bool, Bool)
    checkList _ [] = (True, False)
    checkList loc (s : rest) = case s of
      STNewRef rid _ -> checkList (IS.insert rid loc) rest
      _ ->
        let (ok1, w1) = checkStmt loc s
            (ok2, w2) = checkList loc rest
         in (ok1 && ok2, w1 || w2)

    checkStmt :: IS.IntSet -> STStmt -> (Bool, Bool)
    checkStmt loc = \case
      STNewRef {} -> (False, False)
      STWriteRef _ (EReduce {}) -> (False, False)
      STWriteRef rid _ -> (IS.member rid loc, False)
      STNewMTab {} -> (False, False)
      STWriteMTab {} -> (True, True)
      STFor _ _ b -> checkList loc b
      STWhile _ b -> checkList loc b
      STWhen _ b -> checkList loc b
      STParFor {} -> (False, False)
      STReduce {} -> (False, False)
      STContractUpdate {} -> (False, False)

-- | Barrier-minimizing, serial-coalescing cooperative CTA evaluator for
-- 'TensorST' on CUDA. Tracks per-'MTab' lazy dirty read\/write sets
-- ('STSyncState') so 'syncBlock' is emitted ONLY on true RAW\/WAR\/WAW hazards!
{-# INLINABLE evalSTStmtsCUDACoop #-}
{-# SPECIALIZE evalSTStmtsCUDACoop :: (KnownNat blk) => CUDARunnerKind CUDAIOM CUDAIO -> Proxy blk -> STSyncState -> CUDAIO (Ptr Word8) -> Int -> LowerEnv CUDAIOM CUDAIO -> IM.IntMap SomeSTInit -> [STStmt] -> CUDAIOM (LowerEnv CUDAIOM CUDAIO, Int, STSyncState) #-}
evalSTStmtsCUDACoop ::
  forall blk m e.
  (CmdCUDA m e, KnownNat blk) =>
  CUDARunnerKind m e ->
  Proxy blk ->
  STSyncState ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  m (LowerEnv m e, Int, STSyncState)
evalSTStmtsCUDACoop kind pBlk syncSt extraBuf extraOff env inits stms = do
  (env', off', syncSt', _) <- evalSTStmtsCUDACoopWithPlan emptySTMTabPlan kind pBlk syncSt extraBuf extraOff env inits IS.empty stms
  pure (env', off', syncSt')

{-# INLINABLE evalSTStmtsCUDACoopWithPlan #-}
{-# SPECIALIZE evalSTStmtsCUDACoopWithPlan :: (KnownNat blk) => STMTabPlan -> CUDARunnerKind CUDAIOM CUDAIO -> Proxy blk -> STSyncState -> CUDAIO (Ptr Word8) -> Int -> LowerEnv CUDAIOM CUDAIO -> IM.IntMap SomeSTInit -> IS.IntSet -> [STStmt] -> CUDAIOM (LowerEnv CUDAIOM CUDAIO, Int, STSyncState, IS.IntSet) #-}
evalSTStmtsCUDACoopWithPlan ::
  forall blk m e.
  (CmdCUDA m e, KnownNat blk) =>
  STMTabPlan ->
  CUDARunnerKind m e ->
  Proxy blk ->
  STSyncState ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  IS.IntSet ->
  [STStmt] ->
  m (LowerEnv m e, Int, STSyncState, IS.IntSet)
evalSTStmtsCUDACoopWithPlan _ _ _ syncSt _ extraOff env _ aliased [] = pure (env, extraOff, syncSt, aliased)
evalSTStmtsCUDACoopWithPlan stPlan kind pBlk syncSt extraBuf extraOff env inits aliased stms@(s : rest) =
  let (serialRun, restAfterSerial) = span isCoalesceableSerialST stms
   in if not (null serialRun)
        then do
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          when (stHasHazard syncSt rSet wSet) syncBlock
          whenM_ (tid `eq` 0) $ do
            _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf extraOff env inits serialRun
            pure ()
          evalSTStmtsCUDACoopWithPlan stPlan kind pBlk (stSyncAfter syncSt rSet wSet) extraBuf extraOff env inits aliased restAfterSerial
        else do
          (env1, off1, syncSt1, aliased1) <- evalOne s
          evalSTStmtsCUDACoopWithPlan stPlan kind pBlk syncSt1 extraBuf off1 env1 inits aliased1 rest
  where
    blkSz = fromIntegral (natVal pBlk) :: Int
    innerHooks = cudaCoopSTHooks pBlk True

    syncIfHazard :: STSyncState -> IS.IntSet -> IS.IntSet -> m STSyncState
    syncIfHazard st rSet wSet
      | stHasHazard st rSet wSet = syncBlock >> pure stSyncEmpty
      | otherwise = pure st

    runCoopNewMTabInitBody ::
      forall j b.
      (TensorScalar b) =>
      LowerEnv m e ->
      Int ->
      Int ->
      RawNode j b ->
      e (Ptr b) ->
      m ()
    runCoopNewMTabInitBody curEnv tid n initNode dstPtr =
      withJanusType @b @e $ do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            nE = fromIntegral n :: e Int64
        case kind of
          CUDARunnerCUDAIO
            | Just (SomeSTInit _ lv (initExpr :: RawExpr c)) <- IM.lookup tid inits,
              Just Refl <- eqT @b @c,
              let CUDAIO dstP = dstPtr,
              let CUDAIO txI = tx,
              Just runStrided <- tryCompileFastForStridedIO (lowerEnvCUDAIOToIO curEnv) lv initExpr dstP ->
                liftIO (runStrided txI (fromIntegral n) (fromIntegral blkSz))
          _ -> do
            let !initElem = case IM.lookup tid inits of
                  Just (SomeSTInit _ lv (initExpr :: RawExpr c)) ->
                    case eqT @b @c of
                      Just Refl -> compileExpr1 curEnv lv initExpr
                      Nothing ->
                        let !pSrc = lookupNodePtr initNode curEnv
                            !mLay = nodeLayoutInfo curEnv initNode
                         in case mLay of
                              Nothing -> JM.peekElemOff pSrc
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
                              Nothing -> JM.peekElemOff pSrc
                              Just lay -> readPtrWithLayout (Just lay) pSrc
            if n <= blkSz
              then
                whenM_ (tx `lt` nE) $
                  initElem tx >>= \v -> JM.pokeElemOff dstPtr v tx
              else do
                let stride = fromIntegral blkSz :: e Int64
                    iters = (nE + stride - 1) `quotient` stride
                rangeM 0 iters $ \k -> do
                  let i = tx + k * stride
                  whenM_ (i `lt` nE) $
                    initElem i >>= \v -> JM.pokeElemOff dstPtr v i

    -- | Stage a cooperative CTA loop body consisting exclusively of 'STParFor'
    -- (with simple bodies), 'STWriteRef', 'STWhen', and nested 'STFor'
    -- statements ONCE outside the enclosing loop while preserving exact
    -- per-'MTab' lazy barrier semantics.
    compileCoopLoop ::
      forall r.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      [STStmt] ->
      Maybe (r -> m (), STSyncState)
    compileCoopLoop curSt _ [] = Just (\_ -> pure (), curSt)
    compileCoopLoop curSt dynIx (st : more) = do
      (!act1, st1) <- compileCoopOne curSt dynIx st
      (!actRest, stFin) <- compileCoopLoop st1 dynIx more
      Just (\r -> act1 r >> actRest r, stFin)

    compileCoopOne ::
      forall r.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      STStmt ->
      Maybe (r -> m (), STSyncState)
    compileCoopOne curSt dynIx = \case
      STParFor sh pv parBody ->
        let !nInt = sixEvalSize (leDimEnv env) sh
            !nInt64 = fromIntegral nInt :: Int64
            !blkInt64 = fromIntegral blkSz :: Int64
            !(rSet, wSet) = stmtsReadWriteMTabs inits parBody
            !preSync = when (stHasHazard curSt rSet wSet) syncBlock
            !nextSt = stSyncAfter curSt rSet wSet
         in case kind of
              CUDARunnerCUDAIO
                | let envIO = lowerEnvCUDAIOToIO env
                      outerAssocs = zip [1 :: Int ..] (IM.toAscList dynIx)
                      ixSlots = IM.fromList ((pv, 0) : [(vId, sl) | (sl, (vId, _)) <- outerAssocs])
                      nextSlot0 = 1 + length outerAssocs
                      outerGetters = [(sl, getV) | (sl, (_, getV)) <- outerAssocs],
                  Just (nSlots, fastAct) <- tryCompileFastSimpleSTStmtsIO envIO nextSlot0 ixSlots parBody ->
                    Just
                      ( \r -> do
                          preSync
                          ti <- ask
                          let !(CUDAIO tx) = toIntegral (_cudaThreadInfoThreadIdxX ti) :: CUDAIO Int64
                          liftIO $
                            withFastSlotBuf nSlots $ \buf -> do
                              forM_ outerGetters $ \(sl, getV) ->
                                let !(CUDAIO ov) = getV r in writeFastSlotI buf sl ov
                              runFastStridedLoop buf 0 tx nInt64 blkInt64 fastAct,
                        nextSt
                      )
              _ -> do
                let !nE = fromIntegral nInt :: e Int64
                    !dynIx' = IM.insert pv sfSnd (IM.map (. sfFst) dynIx)
                !fPar <- compileSimpleSTStmts (\p ord val -> JM.pokeElemOff p val ord) env dynIx' IM.empty parBody
                if nInt <= blkSz
                  then
                    Just
                      ( \r -> do
                          preSync
                          ti <- ask
                          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                          whenM_ (tx `lt` nE) (fPar (StrictFrame r tx)),
                        nextSt
                      )
                  else
                    let !stride = fromIntegral blkSz :: e Int64
                        !iters = (nE + stride - 1) `quotient` stride
                     in Just
                          ( \r -> do
                              preSync
                              ti <- ask
                              let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                              rangeM 0 iters $ \k -> do
                                let i = tx + k * stride
                                whenM_ (i `lt` nE) (fPar (StrictFrame r i)),
                            nextSt
                          )
      STWriteRef _ (EReduce {}) -> Nothing
      STWriteRef rid (valE :: RawExpr b) ->
        withJanusType @b @e $
          case IM.lookup rid (leSTRefs env) of
            Just (SomeRef (ref :: Ref m e c)) ->
              case eqT @b @c of
                Just Refl ->
                  let !fVal = runCE (compileExprGo env dynIx IM.empty valE)
                      !rSet = exprReadMTabs valE
                      !preSync = when (stHasHazard curSt rSet IS.empty) syncBlock
                      !nextSt = stSyncAfter curSt rSet IS.empty
                   in Just (\r -> preSync >> (fVal r >>= writeRef ref), nextSt)
                Nothing -> error "compileCoopOne: STRef type mismatch"
            Nothing -> error ("compileCoopOne: unbound STRef " <> show rid)
      STFor sh fv fBody -> do
        let !nInt = sixEvalSize (leDimEnv env) sh
            !n = fromIntegral nInt :: e Int64
            !dynIx' = IM.insert fv sfSnd (IM.map (. sfFst) dynIx)
        if nInt <= 0
          then Just (\_ -> pure (), curSt)
          else do
            let fixLoop stIn = do
                  (actB, stOut) <- compileCoopLoop stIn dynIx' fBody
                  let nxt = stSyncJoin stIn stOut
                  if nxt == stIn
                    then Just (actB, stOut)
                    else fixLoop nxt
            (!actBody, exitSt) <- fixLoop curSt
            Just (\r -> rangeM 0 n (\i -> actBody (StrictFrame r i)), exitSt)
      STWhen cond wBody -> do
        let !fCond = runCE (compileExprGo env dynIx IM.empty cond)
            !cR = exprReadMTabs cond
            !preSync = when (stHasHazard curSt cR IS.empty) syncBlock
            !stAfterC = stSyncAfter curSt cR IS.empty
        (!actBody, stBody) <- compileCoopLoop stAfterC dynIx wBody
        Just (\r -> preSync >> (fCond r >>= \c -> whenM_ c (actBody r)), stSyncJoin stAfterC stBody)
      _ -> Nothing

    evalOne :: STStmt -> m (LowerEnv m e, Int, STSyncState, IS.IntSet)
    evalOne = \case
      STNewRef rid (EReduce _ mon sh v bodyE :: RawExpr b) ->
        withJanusType @b @e $ do
          _ <- syncIfHazard syncSt (exprReadMTabs bodyE) IS.empty
          r <- newRef (scalarZeroE (Proxy @b))
          let env' = env {leSTRefs = IM.insert rid (SomeRef r) (leSTRefs env)}
          cudaCoopSTReduce pBlk mon sh v bodyE rid env'
          pure (env', extraOff, stSyncEmpty, aliased)
      STNewRef rid (initE :: RawExpr b) ->
        withJanusType @b @e $ do
          let rSet = exprReadMTabs initE
          st1 <- syncIfHazard syncSt rSet IS.empty
          v <- evalExprE env initE
          r <- newRef v
          pure (env {leSTRefs = IM.insert rid (SomeRef r) (leSTRefs env)}, extraOff, stSyncMark st1 rSet IS.empty, aliased)
      STWriteRef rid (EReduce _ mon sh v bodyE :: RawExpr b) -> do
        _ <- syncIfHazard syncSt (exprReadMTabs bodyE) IS.empty
        cudaCoopSTReduce pBlk mon sh v bodyE rid env
        pure (env, extraOff, stSyncEmpty, aliased)
      STWriteRef rid (valE :: RawExpr b) ->
        withJanusType @b @e $ do
          let rSet = exprReadMTabs valE
          st1 <- syncIfHazard syncSt rSet IS.empty
          v <- evalExprE env valE
          writeSTRefVal env rid v
          pure (env, extraOff, stSyncMark st1 rSet IS.empty, aliased)
      STNewMTab tid sh (initNode :: RawNode j b) ->
        withJanusType @b @e $ do
          let n = sixEvalSize (leDimEnv env) sh
              szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
              rInit = case IM.lookup tid inits of
                Just (SomeSTInit _ _ e) -> exprReadMTabs e
                Nothing -> IS.empty
              wInit = IS.singleton tid
              runCoopInit dstPtr = do
                st1 <- syncIfHazard syncSt rInit wInit
                runCoopNewMTabInitBody env tid n initNode dstPtr
                pure (stSyncMark st1 rInit wInit)
          case IM.lookup tid (stmpDirectOutIds stPlan) of
            Just outDig | isNothing (digestLayoutInfo env outDig) -> do
              let dstPtr = lookupDigestPtr @b outDig env
                  sameAsSrc =
                    IM.notMember tid inits
                      && resolveSpecAlias (leAliases env) (rawNodeDigest initNode) == resolveSpecAlias (leAliases env) outDig
                  skipInit = IS.member tid (stmpSkipInitIds stPlan) || sameAsSrc
              if skipInit
                then pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, IS.insert tid aliased)
                else do
                  st' <- runCoopInit dstPtr
                  pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, st', IS.insert tid aliased)
            _
              | IS.member tid (stmpReadOnlyIds stPlan),
                IM.notMember tid inits,
                isNothing (nodeLayoutInfo env initNode) ->
                  let dstPtr = lookupNodePtr initNode env
                   in pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, aliased)
              | otherwise -> do
                  let dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
                  if IS.member tid (stmpSkipInitIds stPlan)
                    then pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, syncSt, aliased)
                    else do
                      st' <- runCoopInit dstPtr
                      pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, st', aliased)
      STWriteMTab tid _ ix (valE :: RawExpr b) ->
        withJanusType @b @e $ do
          let rSet = IS.union (ixReadMTabs ix) (exprReadMTabs valE)
              wSet = IS.singleton tid
              p = lookupMTabPtr @b env tid
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          st1 <- syncIfHazard syncSt rSet wSet
          whenM_ (tx `eq` 0) $ do
            ord <- evalIxE env ix
            v <- evalExprE env valE
            JM.pokeElemOff p v ord
          pure (env, extraOff, stSyncMark st1 rSet wSet, aliased)
      STFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            n = fromIntegral nInt :: e Int64
        if nInt <= 0
          then pure (env, extraOff, syncSt, aliased)
          else do
            let tryCompileFix stIn = do
                  (fBody, stOut) <- compileCoopLoop stIn (IM.singleton v id) body
                  let nxt = stSyncJoin stIn stOut
                  if nxt == stIn
                    then Just (fBody, stOut)
                    else tryCompileFix nxt
            case tryCompileFix syncSt of
              Just (fBody, exitSt) -> do
                rangeM 0 n fBody
                pure (env, extraOff, exitSt, aliased)
              Nothing -> do
                let fixF stIn =
                      let nxt = stSyncJoin stIn (stStmtsExitState (leDimEnv env) inits stIn body)
                       in if nxt == stIn then stIn else fixF nxt
                    stLoop = fixF syncSt
                    exitSt = stStmtsExitState (leDimEnv env) inits stLoop body
                rangeM 0 n $ \i -> do
                  let env' = env {leIxVars = IM.insert v i (leIxVars env)}
                  _ <- evalSTStmtsCUDACoop kind pBlk stLoop extraBuf extraOff env' inits body
                  pure ()
                pure (env, extraOff, exitSt, aliased)
      STParFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            nE = fromIntegral nInt :: e Int64
            (rSet, wSet) = stmtsReadWriteMTabs inits body
        st1 <- syncIfHazard syncSt rSet wSet
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        case kind of
          CUDARunnerCUDAIO
            | let CUDAIO txI = tx,
              Just runFast <- tryRunFastSimpleSTParForIO (lowerEnvCUDAIOToIO env) v body ->
                liftIO (runFast txI (fromIntegral nInt) (fromIntegral blkSz))
          _ ->
            case compileSimpleSTStmts (\p ord val -> JM.pokeElemOff p val ord) env (IM.singleton v id) IM.empty body of
              Just fBody ->
                if nInt <= blkSz
                  then whenM_ (tx `lt` nE) (fBody tx)
                  else do
                    let stride = fromIntegral blkSz :: e Int64
                        iters = (nE + stride - 1) `quotient` stride
                    rangeM 0 iters $ \k -> do
                      let i = tx + k * stride
                      whenM_ (i `lt` nE) (fBody i)
              Nothing ->
                if nInt <= blkSz
                  then
                    whenM_ (tx `lt` nE) $ do
                      let env1 = env {leIxVars = IM.insert v tx (leIxVars env)}
                      _ <- evalSTStmtsWithHooks innerHooks extraBuf extraOff env1 inits body
                      pure ()
                  else do
                    let stride = fromIntegral blkSz :: e Int64
                        iters = (nE + stride - 1) `quotient` stride
                    rangeM 0 iters $ \k -> do
                      let i = tx + k * stride
                      whenM_ (i `lt` nE) $ do
                        let env1 = env {leIxVars = IM.insert v i (leIxVars env)}
                        _ <- evalSTStmtsWithHooks innerHooks extraBuf extraOff env1 inits body
                        pure ()
        pure (env, extraOff, stSyncMark st1 rSet wSet, aliased)
      STReduce mon sh v bodyE rid -> do
        _ <- syncIfHazard syncSt (exprReadMTabs bodyE) IS.empty
        cudaCoopSTReduce pBlk mon sh v bodyE rid env
        pure (env, extraOff, stSyncEmpty, aliased)
      STContractUpdate (SomeSemiring (pSR :: Proxy sr)) mode sA sB sC tri -> do
        let (rSet, wSet) = stContractSliceMTabs sA sB sC
        _ <- syncIfHazard syncSt rSet wSet
        cudaCoopSTContractUpdateNoPreSync blkSz pSR mode sA sB sC tri env
        pure (env, extraOff, stSyncEmpty, aliased)
      STWhile cond body -> do
        let !fCond = case kind of
              CUDARunnerCUDAIO
                | Just fastC <- tryCompileFastBoolIO (lowerEnvCUDAIOToIO env) cond ->
                    \_ -> CUDAIO <$> liftIO fastC
              _ -> runCE (compileExprGo env IM.empty IM.empty cond)
            cR = exprReadMTabs cond
        st1 <- syncIfHazard syncSt cR IS.empty
        let tryCompileWhile stIn = do
              let stBodyIn = stSyncMark stIn cR IS.empty
              (fBody, stBodyEnd) <- compileCoopLoop stBodyIn IM.empty body
              let needTail = not (IS.disjoint (stDirtyW stBodyEnd) cR)
                  stBack = if needTail then stSyncEmpty else stBodyEnd
                  nxt = stSyncJoin stIn stBack
              if nxt == stIn
                then Just (fBody, needTail, stIn)
                else tryCompileWhile nxt
        case tryCompileWhile st1 of
          Just (fBody, needTail, stLoop) -> do
            whileM true $ \cont -> do
              c <- fCond ()
              ifThenElseM_ c (fBody () >> when needTail syncBlock) (writeRef cont false)
            pure (env, extraOff, stSyncMark stLoop cR IS.empty, aliased)
          Nothing -> do
            let stepBody stIn =
                  let stBIn = stSyncMark stIn cR IS.empty
                      stBEnd = stStmtsExitState (leDimEnv env) inits stBIn body
                   in if not (IS.disjoint (stDirtyW stBEnd) cR)
                        then stSyncEmpty
                        else stBEnd
                fixW stIn =
                  let nxt = stSyncJoin stIn (stepBody stIn)
                   in if nxt == stIn then stIn else fixW nxt
                stLoop = fixW st1
                stBodyIn = stSyncMark stLoop cR IS.empty
                stBodyEnd = stStmtsExitState (leDimEnv env) inits stBodyIn body
                needTail = not (IS.disjoint (stDirtyW stBodyEnd) cR)
            whileM true $ \cont -> do
              c <- fCond ()
              ifThenElseM_
                c
                ( do
                    _ <- evalSTStmtsCUDACoop kind pBlk stBodyIn extraBuf extraOff env inits body
                    when needTail syncBlock
                )
                (writeRef cont false)
            pure (env, extraOff, stSyncMark stLoop cR IS.empty, aliased)
      STWhen cond body -> do
        let cR = exprReadMTabs cond
        st1 <- syncIfHazard syncSt cR IS.empty
        let stAfterC = stSyncMark st1 cR IS.empty
            stBodyEnd = stStmtsExitState (leDimEnv env) inits stAfterC body
        c <- evalExprE env cond
        whenM_ c $ do
          _ <- evalSTStmtsCUDACoop kind pBlk stAfterC extraBuf extraOff env inits body
          pure ()
        pure (env, extraOff, stSyncJoin stAfterC stBodyEnd, aliased)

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

{-# INLINABLE cudaCoopSTReduce #-}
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
    LoweredMonoid (pAcc :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let blkSz = fromIntegral (natVal pBlk) :: Int
              dEnv = leDimEnv curEnv
              nInt = sixEvalSize dEnv sh
              !fBody = compileExpr1 curEnv v bodyE
              !combFn = compileLoweredCombine dEnv mon combineM
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              stride = fromIntegral blkSz :: e Int64
              nE = fromIntegral nInt :: e Int64
          accRef <- emptyM dEnv >>= newRef
          if nInt <= blkSz
            then
              whenM_ (tid `lt` nE) $ do
                val <- fBody tid
                inj <- injectM dEnv val
                writeRef accRef inj
            else do
              let iters = (nE + stride - 1) `quotient` stride
              rangeM 0 iters $ \k -> do
                let idx = tid + k * stride
                whenM_ (idx `lt` nE) $ do
                  val <- fBody idx
                  cur <- readRef accRef
                  inj <- injectM dEnv val
                  nxt <- combFn cur inj
                  writeRef accRef nxt
          localAcc <- readRef accRef
          if blkSz >= 32 && blkSz `mod` 32 == 0 && monoidSupportsWarpShfl pAcc
            then do
              let lane = tid `remainder` 32
                  warpId = tid `quotient` 32
                  nWarps = blkSz `div` 32
                  oneWarp = nWarps == 1 || nInt <= 32
              withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr acc)) -> do
                if oneWarp
                  then do
                    whenM_ (warpId `eq` 0) $ do
                      (_, wOut) <- cudaWarpReduceVal @acc combFn localAcc
                      whenM_ (tid `eq` 0) $ JM.pokeElemOff sWarps wOut 0
                    syncBlock
                    finAcc <- JM.peekElemOff sWarps 0
                    syncBlock
                    finVal <- finalizeM dEnv finAcc
                    writeSTRefVal curEnv rid finVal
                  else do
                    (_, wOut) <- cudaWarpReduceVal @acc combFn localAcc
                    whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps wOut warpId
                    syncBlock
                    whenM_ (warpId `eq` 0) $ do
                      bRef <- emptyM dEnv >>= newRef
                      whenM_ (lane `lt` fromIntegral nWarps) $
                        JM.peekElemOff sWarps lane >>= writeRef bRef
                      bIn <- readRef bRef
                      (_, bOut) <- cudaWarpReduceVal @acc combFn bIn
                      whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps bOut 0
                    syncBlock
                    finAcc <- JM.peekElemOff sWarps 0
                    syncBlock
                    finVal <- finalizeM dEnv finAcc
                    writeSTRefVal curEnv rid finVal
            else
              let active = min (max 1 blkSz) (nextPow2 (max 1 nInt))
               in case someNatVal (fromIntegral active) of
                    SomeNat pActive ->
                      withSharedArray pActive $ \(smem :: e (Ptr acc)) -> do
                        whenM_ (tid `lt` fromIntegral active) $
                          JM.pokeElemOff smem localAcc tid
                        syncBlock
                        if active <= 32
                          then do
                            whenM_ (tid `eq` 0) $ do
                              aRef <- JM.peekElemOff smem 0 >>= newRef
                              rangeM 1 (fromIntegral active) $ \k -> do
                                bv <- JM.peekElemOff smem k
                                cur <- readRef aRef
                                combFn cur bv >>= writeRef aRef
                              readRef aRef >>= \finA -> JM.pokeElemOff smem finA 0
                            syncBlock
                          else do
                            let nCols = 16 :: Int
                                rounds = active `div` nCols
                                roundsE = fromIntegral rounds :: e Int64
                            whenM_ (tid `lt` fromIntegral nCols) $ do
                              let base = tid * roundsE
                              cRef <- JM.peekElemOff smem base >>= newRef
                              rangeM 1 roundsE $ \r -> do
                                bv <- JM.peekElemOff smem (base + r)
                                cur <- readRef cRef
                                combFn cur bv >>= writeRef cRef
                              readRef cRef >>= \cFin -> JM.pokeElemOff smem cFin base
                            syncBlock
                            whenM_ (tid `eq` 0) $ do
                              aRef <- JM.peekElemOff smem 0 >>= newRef
                              rangeM 1 (fromIntegral nCols) $ \c -> do
                                bv <- JM.peekElemOff smem (c * roundsE)
                                cur <- readRef aRef
                                combFn cur bv >>= writeRef aRef
                              readRef aRef >>= \finA -> JM.pokeElemOff smem finA 0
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
cudaCoopSTContractUpdate blkSz pSR mode sA sB sC tri curEnv = do
  syncBlock
  cudaCoopSTContractUpdateNoPreSync blkSz pSR mode sA sB sC tri curEnv

cudaCoopSTContractUpdateNoPreSync ::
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
cudaCoopSTContractUpdateNoPreSync blkSz pSR mode sA sB sC tri curEnv =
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
            nE = fromIntegral nElems :: e Int64
        if nElems <= blkSz
          then
            whenM_ (tid `lt` nE) $
              JM.peekElemOff srcPtr tid >>= \v -> JM.pokeElemOff dstPtr v tid
          else do
            let stride = fromIntegral blkSz :: e Int64
                iters = (nE + stride - 1) `quotient` stride
            rangeM 0 iters $ \k -> do
              let i = tid + k * stride
              whenM_ (i `lt` nE) $
                JM.peekElemOff srcPtr i >>= \v -> JM.pokeElemOff dstPtr v i

stMultiOutsNeedCopy :: IS.IntSet -> STOutSpecs outs -> Bool
stMultiOutsNeedCopy _ STONil = False
stMultiOutsNeedCopy aliasedOuts (STOCons _ resId rest) =
  not (IS.member resId aliasedOuts) || stMultiOutsNeedCopy aliasedOuts rest

stMultiOutsDirty :: IS.IntSet -> IS.IntSet -> STOutSpecs outs -> Bool
stMultiOutsDirty _ _ STONil = False
stMultiOutsDirty aliasedOuts dirtyW (STOCons _ resId rest) =
  (not (IS.member resId aliasedOuts) && IS.member resId dirtyW)
    || stMultiOutsDirty aliasedOuts dirtyW rest

copySTMultiOutsCUDACoop ::
  forall outs m e.
  (CmdCUDA m e) =>
  IS.IntSet ->
  Int ->
  Digest ->
  STOutSpecs outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCUDACoop aliasedOuts blkSz callD = go 0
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
      unless (IS.member resId aliasedOuts) $ do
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
                  nE = fromIntegral nEl :: e Int64
              if nEl <= blkSz
                then
                  whenM_ (tid `lt` nE) $ do
                    v <- JM.peekElemOff srcPtr tid
                    writeDigestElemE @b env d v tid
                else do
                  let stride = fromIntegral blkSz :: e Int64
                      iters = (nE + stride - 1) `quotient` stride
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
  forall sr i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorSemiring sr a) =>
  CUDARunnerM baseM kM kE ->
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

-- | Staged multi-output fused kernel setup for 'ClusterFor' using direct
-- @tid < N@ indexing when covered by the grid: preloads scalar nodes and
-- compiles @bindings@ ONCE per launch.
{-# INLINABLE cudaClusterForKernelDirectSetup #-}
cudaClusterForKernelDirectSetup ::
  forall m e.
  (CmdCUDA m e) =>
  Map.Map Digest SomeScalarNode ->
  CUlaunchConfig ->
  Int ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  m (m ())
cudaClusterForKernelDirectSetup sNodes lcfg nElems ixVar bindings env = do
  envPre <- preloadScalarNodes sNodes env
  let !fBs = compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings
  pure (withCUDA1DIndex lcfg nElems fBs)

-- | Grid-stride multi-output fused kernel for 'ClusterFor'.
{-# INLINABLE cudaClusterForKernel #-}
cudaClusterForKernel ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  m ()
cudaClusterForKernel nElems ixVar bindings env = do
  let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
  envPre <- preloadScalarNodes (collectBindingsScalarNodes writtenDigs bindings) env
  let !fBs = compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings
  (tid0, stride) <- globalThreadId1D
  let nE = fromIntegral nElems :: e Int64
      iters = (nE + stride - 1) `quotient` stride
  rangeM 0 iters $ \k -> do
    let i = tid0 + k * stride
    whenM_ (i `lt` nE) (fBs i)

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
cudaClusterAssocScanBlockKernel mon pCap nElems ixVar preBs inE dig sVar isMan postBs =
  cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixVar preBs inE dig sVar isMan postBs Nothing

-- | Parallel block-level associative scan with fused pre-map, post-map, and
-- optional small inner-unpack epilogue ('casPostUnpack').
cudaClusterAssocScanBlockKernelWithUnpack ::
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
  Maybe (Int, Int, [SomeClusterBinding]) ->
  LowerEnv m e ->
  m ()
cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixVar preBs inE dig sVar isMan postBs mPostUnpack env =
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
            envPost2 <- evalClusterBindings envPost tid postBs
            case mPostUnpack of
              Nothing -> pure ()
              Just (innerK, uIxVar, uBs) ->
                let kE = fromIntegral innerK
                    baseU = tid * kE
                 in if innerK <= 8
                      then forM_ [0 .. innerK - 1] $ \uInt -> do
                        let idxU = baseU + fromIntegral uInt
                            envU = envPost2 {leIxVars = IM.insert uIxVar idxU (leIxVars envPost2)}
                        _ <- evalClusterBindings envU idxU uBs
                        pure ()
                      else rangeM 0 kE $ \u -> do
                        let idxU = baseU + u
                            envU = envPost2 {leIxVars = IM.insert uIxVar idxU (leIxVars envPost2)}
                        _ <- evalClusterBindings envU idxU uBs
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

-- | Check whether an expression contains an 'EReduce' of size >= @thresh@ in @O(|DAG|)@.
exprHasLargeReduce :: DimEnv -> Int -> RawExpr a -> Bool
exprHasLargeReduce dEnv thresh root = fst (go Set.empty root)
  where
    goH :: Set.Set Digest -> HExprArgs ts -> (Bool, Set.Set Digest)
    goH s HANil = (False, s)
    goH s (HACons e rest) = let (b1, s1) = go s e in if b1 then (True, s1) else goH s1 rest
    go2 :: forall c d. Set.Set Digest -> RawExpr c -> RawExpr d -> (Bool, Set.Set Digest)
    go2 s x y = let (b1, s1) = go s x in if b1 then (True, s1) else go s1 y
    go3 :: forall c d. Set.Set Digest -> RawExpr Bool -> RawExpr c -> RawExpr d -> (Bool, Set.Set Digest)
    go3 s c t f = let (b1, s1) = go s c in if b1 then (True, s1) else go2 s1 t f
    go :: Set.Set Digest -> RawExpr b -> (Bool, Set.Set Digest)
    go s expr
      | Set.member ed s = (False, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                EReduce _ _ sh _ body ->
                  if sixEvalSize dEnv sh >= thresh then (True, s0) else go s0 body
                EUnOp _ _ x -> go s0 x
                EBinOp _ _ x y -> go2 s0 x y
                ECmp _ _ x y -> go2 s0 x y
                ESelect _ c t f -> go3 s0 c t f
                EIf _ c t f -> go3 s0 c t f
                ELet _ _ r b -> go2 s0 r b
                ECast _ x -> go s0 x
                ERealPart _ x -> go s0 x
                EImagPart _ x -> go s0 x
                EMkComplex _ r i -> go2 s0 r i
                EScalarPrim _ _ args -> goH s0 args
                EAnnotate _ _ x -> go s0 x
                ERunSTScalar {} -> (True, s0)
                EGuardedAffine _ _ _ _ b -> go s0 b
                _ -> (False, s0)
      where
        ed = rawExprDigest expr

-- | Return @Just (neededThreads, weight, needsPow2)@ if a 'FusedCluster' can
-- safely run inside a single-CTA megakernel alongside adjacent small clusters.
megaClusterMetrics :: CUDACompileConfig -> DimEnv -> CUDAEnvSpec -> FusedCluster -> Maybe (Int, Int, Bool)
megaClusterMetrics cfg dEnv envSpec cl =
  let maxBlk = max 1 (cudaBlockSize cfg)
   in case cl of
        ClusterFor _ _ nElems ixVar bs
          | nElems <= maxBlk ->
              let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bs
                  maxRed = foldl (\a (HoistedReduce _ _ rSh _ _ _ _) -> max a (sixEvalSize dEnv rSh)) 0 hReds
                  hasBigOther = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasLargeReduce dEnv 32 e) bs
                  w = max 4 (bindingsBodyWeight bs + 8 * length hReds)
               in if not (null hReds) && maxRed <= 4096 && w <= 160
                    then
                      let needT = if maxRed >= 32 && maxBlk >= 32 then max 32 (nextPow2 (max 1 nElems)) else nextPow2 (max 1 nElems)
                       in if needT <= maxBlk then Just (needT, w, True) else Nothing
                    else
                      if not hasBigOther && w <= 160
                        then Just (max 1 nElems, w, False)
                        else Nothing
        ClusterContract _ _ _ _ _ spec tree _ _ _ prols postBs _
          | CBinary meta (CLeaf eidL survL) (CLeaf eidR survR) <- tree ->
              let hg = fromContractSpec dEnv spec
                  verts = hgVerts hg
                  opArr = IM.fromList (zip [0 ..] (csOperands spec))
                  leafDirect eid surv = case IM.lookup eid opArr of
                    Just (ContractOperand _ rawLs) -> rawLs == surv
                    Nothing -> False
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
                  kDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
                  prolW = sum [4 | _ <- IM.elems prols]
                  w = 12 + prolW + bindingsBodyWeight postBs
               in if leafDirect eidL survL && leafDirect eidR survR && nOut <= maxBlk && nOut * kDim <= 16384 && w <= 160
                    then Just (max 1 nOut, w, False)
                    else Nothing
        ClusterAssocScan _ _ _ nElems _ preBs _ _ _ _ _ postBs mPostUnpack _
          | nElems >= 1,
            let cap = nextPow2 (max 1 nElems),
            cap <= maxBlk ->
              let unpW = case mPostUnpack of
                    Nothing -> 0
                    Just (k, _, uBs) -> k * bindingsBodyWeight uBs
                  w = 16 + bindingsBodyWeight preBs + bindingsBodyWeight postBs + unpW
               in if w <= 160 then Just (cap, w, True) else Nothing
        ClusterRunST _ _ _ _ _ _ nElems _ (STProgram stms _) _ _ postBs extraB
          | nElems <= maxBlk && extraB <= 8192 ->
              let w = 24 + bindingsBodyWeight postBs
                  isPar = stStmtsHasParallel stms
                  needT = if isPar then min (coopSTBlockDim cfg) (max 1 (nextPow2 (max 1 nElems))) else max 1 nElems
               in if w <= 160 && needT <= maxBlk then Just (needT, w, isPar) else Nothing
        ClusterRunSTMulti _ _ call outs _ extraB
          | extraB <= 8192 && all (\(_, nEl, _) -> nEl <= maxBlk) outs ->
              let maxOut = foldl (\a (_, nEl, _) -> max a nEl) 1 outs
                  isPar = stStmtsHasParallel (smcStmts call)
                  needT = if isPar then min (coopSTBlockDim cfg) (max 1 (nextPow2 (max 1 maxOut))) else maxOut
               in if needT <= maxBlk then Just (needT, 32, isPar) else Nothing
        ClusterRunAccum _ dig _ _ nElems _ (AccumProgram stms)
          | specPhysicalSize envSpec dig nElems <= maxBlk ->
              let physN = specPhysicalSize envSpec dig nElems
                  hasTopPar = any (\case AccumParFor {} -> True; _ -> False) stms
               in case stms of
                    _ | not hasTopPar -> Just (max 1 physN, 12, False)
                    [AccumParFor sh _ _]
                      | sixEvalSize dEnv sh <= max 32 (maxBlk * 4) ->
                          Just (max 1 (min maxBlk (max physN (sixEvalSize dEnv sh))), 20, False)
                    _ -> Nothing
        ClusterScatter _ _ nSrc _ preBs scats
          | nSrc <= maxBlk
              && all (\(SomeScatterOp sDig _ _ nDst _ _ _) -> specPhysicalSize envSpec sDig nDst <= maxBlk) scats ->
              let maxDst = foldl (\acc (SomeScatterOp sDig _ _ nDst _ _ _) -> max acc (specPhysicalSize envSpec sDig nDst)) 1 scats
                  w = 8 + bindingsBodyWeight preBs + 4 * length scats
               in if w <= 160 then Just (max nSrc maxDst, w, False) else Nothing
        ClusterScanSeq _ _ nElems _ steps
          | nElems <= 64 ->
              Just (1, 12 + 4 * length steps, False)
        _ -> Nothing

-- | Partition clusters into maximal contiguous single-CTA megakernel runs
-- (up to 64 steps and weight 1200 per megakernel) vs standalone launches.
groupMegaClusters ::
  CUDACompileConfig ->
  DimEnv ->
  CUDAEnvSpec ->
  [(Int, FusedCluster)] ->
  [Either (Int, FusedCluster) (Int, [(Int, FusedCluster)])]
groupMegaClusters cfg dEnv envSpec
  | isJust (cudaScheduleOverride cfg) = map Left
  | otherwise = go
  where
    maxBlk = max 1 (cudaBlockSize cfg)
    maxSteps = 64 :: Int
    maxWeight = 1200 :: Int
    finalizeBlk tMax needP2 =
      if needP2
        then min maxBlk (nextPow2 (max 1 tMax))
        else min maxBlk (max 1 tMax)
    go [] = []
    go (item@(stepIdx, cl) : rest) =
      case megaClusterMetrics cfg dEnv envSpec cl of
        Nothing -> Left item : go rest
        Just (t0, w0, p20) ->
          let (tMax, needP2, runItems, remItems) = collect 1 w0 t0 p20 [(stepIdx, cl)] rest
           in case runItems of
                [single] -> Left single : go remItems
                many -> Right (finalizeBlk tMax needP2, many) : go remItems
    collect _ _ tAcc p2Acc acc [] = (tAcc, p2Acc, reverse acc, [])
    collect cnt wAcc tAcc p2Acc acc rest@(it@(_, cl) : more)
      | cnt >= maxSteps = (tAcc, p2Acc, reverse acc, rest)
      | otherwise = case megaClusterMetrics cfg dEnv envSpec cl of
          Just (t1, w1, p21)
            | wAcc + w1 <= maxWeight ->
                let tNext = max tAcc t1
                    p2Next = p2Acc || p21
                 in if not p2Next || nextPow2 (max 1 tNext) <= maxBlk
                      then collect (cnt + 1) (wAcc + w1) tNext p2Next (it : acc) more
                      else (tAcc, p2Acc, reverse acc, rest)
          _ -> (tAcc, p2Acc, reverse acc, rest)

-- | Execute one small single-CTA cluster inside a fused megakernel.
execMegaStepCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  CUDARunnerKind m e ->
  DimEnv ->
  Int -> -- megaBlk
  Int -> -- stepExtraOff
  FusedCluster ->
  LowerEnv m e ->
  m ()
execMegaStepCUDA kind dEnv megaBlk stepExtraOff cl env = do
  ti <- ask
  let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
  case cl of
    ClusterFor _ _ nElems ixVar bindings -> do
      let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
          sNodes = collectBindingsScalarNodes writtenDigs bindings
          (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
      envPre <- preloadScalarNodes sNodes env
      envReady <-
        if null hReds
          then pure envPre
          else do
            let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixVar 0 (leIxVars envPre)} else envPre
            evalHoistedReducesCUDA megaBlk hReds envIx0
      let nE = fromIntegral nElems :: e Int64
          !fBs = compileClusterBindings envReady (IM.singleton ixVar id) IM.empty id bindings'
      if megaBlk == nElems
        then fBs tid
        else whenM_ (tid `lt` nE) (fBs tid)
    ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ->
      case tree of
        CBinary meta (CLeaf eidL _) (CLeaf eidR _) ->
          let hg = fromContractSpec dEnv spec
              verts = hgVerts hg
              opArr = IM.fromList (zip [0 ..] (csOperands spec))
              nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
              nE = fromIntegral nOut :: e Int64
              rdOp eid idx = case IM.lookup eid prols of
                Just (SomeLeafPrologue _ pVar pExpr) ->
                  evalExprE (env {leIxVars = IM.insert pVar idx (leIxVars env)}) pExpr
                Nothing -> case IM.lookup eid opArr of
                  Just (ContractOperand opNode _) -> readNodeElemE env opNode idx
                  Nothing -> error "execMegaStepCUDA: missing contraction operand"
              wrRoot outIdx val = do
                when isMan $ writeDigestElemE env dig val outIdx
                let env1 =
                      env
                        { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                          leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                        }
                _ <- evalClusterBindings env1 outIdx postBs
                pure ()
           in whenM_ (tid `lt` nE) $
                lowerBinaryContractWithFns pSR verts meta (rdOp eidL) (rdOp eidR) wrRoot tid (tid + 1)
        _ -> error "execMegaStepCUDA: unexpected contraction tree"
    ClusterAssocScan _ mon _ nElems ixVar preBs inE dig sVar isMan _ postBs mPostUnpack _ ->
      case someNatVal (fromIntegral (max 1 megaBlk)) of
        SomeNat pCap ->
          cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixVar preBs inE dig sVar isMan postBs mPostUnpack env
    ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ -> do
      let directCand =
            if isMan && isNothing (digestLayoutInfo env dig)
              then IM.singleton resId dig
              else IM.empty
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      if stStmtsHasParallel stms && megaBlk > 1
        then case someNatVal (fromIntegral megaBlk) of
          SomeNat pBlk -> do
            (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
            when (IS.member resId (stDirtyW endSt) || (not (null postBs) && not (IS.null (stDirtyW endSt)))) syncBlock
            withJanusType @stA @e $ do
              let srcPtr = lookupMTabPtr @stA env' resId
                  nE = fromIntegral nElems :: e Int64
              whenM_ (tid `lt` nE) $ do
                val <- JM.peekElemOff srcPtr tid
                when (isMan && not (IS.member resId aliasedOuts)) $
                  writeDigestElemE @stA env' dig val tid
                unless (null postBs) $ do
                  let envPost =
                        env'
                          { leIxVars = IM.insert ixVar tid (leIxVars env'),
                            leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env')
                          }
                  _ <- evalClusterBindings envPost tid postBs
                  pure ()
        else
          whenM_ (tid `eq` 0) $ do
            (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
            withJanusType @stA @e $ do
              let srcPtr = lookupMTabPtr @stA env' resId
              when (isMan && not (IS.member resId aliasedOuts) || not (null postBs)) $
                rangeM 0 (fromIntegral nElems) $ \i -> do
                  val <- JM.peekElemOff srcPtr i
                  when (isMan && not (IS.member resId aliasedOuts)) $
                    writeDigestElemE @stA env' dig val i
                  unless (null postBs) $ do
                    let envPost =
                          env'
                            { leIxVars = IM.insert ixVar i (leIxVars env'),
                              leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env')
                            }
                    _ <- evalClusterBindings envPost i postBs
                    pure ()
    ClusterRunSTMulti _ callD call _ inits _ -> do
      let directCand =
            IM.filter (isNothing . digestLayoutInfo env) (stMultiDirectOutMap callD (smcOuts call))
          stms = smcStmts call
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      if stStmtsHasParallel stms && megaBlk > 1
        then case someNatVal (fromIntegral megaBlk) of
          SomeNat pBlk -> do
            (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
            when (stMultiOutsNeedCopy aliasedOuts (smcOuts call)) $ do
              when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) (smcOuts call)) syncBlock
              copySTMultiOutsCUDACoop aliasedOuts megaBlk callD (smcOuts call) env'
        else
          whenM_ (tid `eq` 0) $ do
            (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
            copySTMultiOutsCUDACoop aliasedOuts 1 callD (smcOuts call) env'
    ClusterRunAccum _ dig mon _ nElems _ (AccumProgram stms) -> do
      let physN = digestPhysicalSize env dig nElems
          outP = lookupDigestPtr dig env
          hasTopPar = any (\case AccumParFor {} -> True; _ -> False) stms
      z <- evalMonoidEmptyValE dEnv mon
      whenM_ (tid `lt` fromIntegral physN) $
        JM.pokeElemOff outP z tid
      syncBlock
      case stms of
        _ | not hasTopPar ->
          whenM_ (tid `eq` 0) (execAccumBodySerialCUDA mon (BufDigest dig) env stms)
        [AccumParFor sh v body] -> do
          let nSrc = sixEvalSize dEnv sh
              nSrcE = fromIntegral nSrc :: e Int64
              blkE = fromIntegral megaBlk :: e Int64
              iters = (nSrc + megaBlk - 1) `div` megaBlk
          if nSrc <= 1
            then whenM_ ((tid `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $
              execAccumBodySerialCUDA mon (BufDigest dig) (env {leIxVars = IM.insert v (0 :: e Int64) (leIxVars env)}) body
            else rangeM 0 (fromIntegral iters) $ \step -> do
              let j = tid + step * blkE
              whenM_ (j `lt` nSrcE) $
                execAccumBodyCUDA mon (BufDigest dig) (env {leIxVars = IM.insert v j (leIxVars env)}) body
        _ -> error "execMegaStepCUDA: unsupported ClusterRunAccum"
    ClusterScatter _ _ nSrc srcVar preBs scats -> do
      let initScat :: SomeScatterOp -> m ()
          initScat (SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scA)) =
            withJanusType @scA @e $ do
              let physDst = digestPhysicalSize env sDig nDst
                  outP = lookupDigestPtr @scA sDig env
              z <- evalMonoidEmptyValE dEnv sMon
              whenM_ (tid `lt` fromIntegral physDst) $
                JM.pokeElemOff outP z tid
          applyScat :: LowerEnv m e -> SomeScatterOp -> m ()
          applyScat env1 (SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scA)) =
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              if nSrc <= 1
                then serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                else atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
      mapM_ initScat scats
      syncBlock
      whenM_ (tid `lt` fromIntegral nSrc) $ do
        let env0 = env {leIxVars = IM.insert srcVar tid (leIxVars env)}
        env1 <- evalClusterBindings env0 tid preBs
        mapM_ (applyScat env1) scats
    ClusterScanSeq _ _ nElems ixVar steps ->
      whenM_ (tid `eq` 0) $ do
        let indexedSteps = zip [0 :: Int ..] steps
            initRefOne = \case
              SomeSeqScan _ _ _ _ _ (initE :: RawExpr scA) _ _ _ _ ->
                withJanusType @scA @e (evalExprE env initE >>= fmap SomeCUDAScanRef . newRef)
              SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr scA) ->
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @scAcc @e $ do
                      v0 <- emptyM dEnv
                      SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0
            stepOne _ curEnv _ [] = pure curEnv
            stepOne i curEnv refMap ((idx, st) : rest) = case st of
              SeqStepBind b -> evalClusterBindings curEnv i [b] >>= \e' -> stepOne i e' refMap rest
              SeqStepScan op -> case (op, refMap IM.! idx) of
                (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref m e b))
                  | Just Refl <- eqT @scA @b ->
                      withJanusType @b @e $ do
                        c <- readRef r
                        x <- evalExprE curEnv inE
                        nxt <- evalExprE (curEnv {leScalarVars = IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars curEnv))}) stepE
                        writeRef r nxt
                        when isMan $ writeDigestElemE @b curEnv dig nxt i
                        stepOne i (curEnv {leScalarVars = IM.insert sVar (SomeExp nxt) (leScalarVars curEnv)}) refMap rest
                (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref m e scAcc))
                  | Just Refl <- eqT @scA @scB ->
                      withJanusType @scAcc @e $
                        withJanusType @scA @e $ do
                          x <- evalExprE curEnv inE
                          cur <- readRef r
                          inj <- injectM x
                          nxt <- combineM cur inj
                          writeRef r nxt
                          nxtBound <- readRef r
                          fin <- finalizeM nxtBound
                          when isMan $ writeDigestElemE @scA curEnv dig fin i
                          stepOne i (curEnv {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars curEnv)}) refMap rest
                _ -> error "execMegaStepCUDA: scan ref type mismatch"
        refMap <-
          fmap (IM.fromList . concat) $
            mapM
              ( \(idx, st) -> case st of
                  SeqStepScan op -> (\r -> [(idx, r)]) <$> initRefOne op
                  SeqStepBind _ -> pure []
              )
              indexedSteps
        rangeM 0 (fromIntegral nElems) $ \i -> do
          let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
          _ <- stepOne i env0 refMap indexedSteps
          pure ()
    _ -> error "execMegaStepCUDA: ineligible cluster"

{-# INLINABLE runMultiClusterPlanStandard #-}
{-# SPECIALIZE runMultiClusterPlanStandard :: CUDARunnerM IO CUDAIOM CUDAIO -> CUDACompileConfig -> DimEnv -> [Text.Text] -> [Digest] -> Int -> ClusterPlan -> IO () #-}
runMultiClusterPlanStandard ::
  forall baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  CUDARunnerM baseM kM kE ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  [Digest] ->
  Int ->
  ClusterPlan ->
  baseM ()
runMultiClusterPlanStandard runner cfg dEnv inputNames outDigs coopReduceOff plan = do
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
            cesOutputSlices = cpOutputSlices plan,
            cesLayouts = cpLayouts plan,
            cesLayoutDims = cpLayoutDims plan,
            cesActiveInputs = Nothing,
            cesActiveOutputs = Nothing
          }
      aliases = cpAliases plan
      activeFor cl =
        let ins = clusterInputNames aliases cl
            manDigs = [d | (d, _, _) <- clusterManifestOutputs cl]
            resolvedManDigs = [resolveSpecAlias aliases d | d <- manDigs]
            baseDigs =
              Set.union
                (clusterDeps aliases cl)
                (Set.fromList (manDigs <> resolvedManDigs))
            outs =
              Set.union
                baseDigs
                (Set.fromList [d | (d, d') <- Map.toList aliases, Set.member d' baseDigs || Set.member (resolveSpecAlias aliases d') baseDigs])
         in (ins, outs)
      allIndexed = zip [0 :: Int ..] (cpClusters plan)
      outCanonSet =
        Set.fromList
          ( map (resolveSpecAlias aliases) (outDigs <> Map.keys (cpOutputSlices plan))
              <> [resolveSpecAlias aliases rootD]
          )
      groups = groupMegaClusters cfg dEnv baseEnvSpec allIndexed
  forM_ groups $ \case
    Left (stepIdx, cl) ->
      let (activeIns, activeOuts) = activeFor cl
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
       in launchClusterCUDA runner stepEnvSpec cfg clSched dEnv stepExtraOff coopReduceOff cl
    Right (megaBlk, runItems) ->
      let activeIns = Set.unions [fst (activeFor cl) | (_, cl) <- runItems]
          activeOuts = Set.unions [snd (activeFor cl) | (_, cl) <- runItems]
          megaEnvSpec =
            baseEnvSpec
              { cesActiveInputs = Just activeIns,
                cesActiveOutputs = Just activeOuts
              }
          lcfg = mkLaunch2D 1 1 megaBlk 1
          mMegaBounds = Just (megaBlk, 1)
          -- Promote strictly-internal megakernel intermediate slots (born inside
          -- runItems, never produced or read outside runItems, total <= 32 KB)
          -- into 8-byte-aligned __shared__ memory to eliminate HBM roundtrips!
          runIdxSet = IS.fromList (map fst runItems)
          outsideClusters = [cl | (i, cl) <- allIndexed, not (IS.member i runIdxSet)]
          outsideReads =
            Set.union outCanonSet (Set.unions [clusterRawDeps aliases cl | cl <- outsideClusters])
          outsideProduced =
            Set.fromList
              [ resolveSpecAlias aliases d
                | cl <- outsideClusters,
                  (d, _, _) <- clusterManifestOutputs cl
              ]
          runProduced =
            Set.fromList
              [ resolveSpecAlias aliases d
                | (_, cl) <- runItems,
                  (d, _, _) <- clusterManifestOutputs cl
              ]
          align8 n = ((n + 7) `div` 8) * 8
          candPromo =
            if not (IM.null (cpStepSlots plan))
              then []
              else
                [ (d, align8 (bsSizeBytes slot))
                  | d <- Set.toList runProduced,
                    not (Set.member d outsideReads),
                    not (Set.member d outsideProduced),
                    Just slot <- [Map.lookup d (cpSlots plan)],
                    bsSizeBytes slot > 0
                ]
          (promoOffs, totalPromoBytes) =
            foldl'
              ( \(acc, off) (d, sz) ->
                  if off + sz <= 24576
                    then ((d, off) : acc, off + sz)
                    else (acc, off)
              )
              ([], 0)
              candPromo
          execAllSteps envBase =
            let goSteps [] = pure ()
                goSteps [(stepIdx, cl)] =
                  let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
                      stepEnv =
                        envBase
                          { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                            leScalarNodes = Map.empty
                          }
                   in execMegaStepCUDA (crmKind runner) dEnv megaBlk stepExtraOff cl stepEnv
                goSteps ((stepIdx, cl) : rest) = do
                  let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
                      stepEnv =
                        envBase
                          { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                            leScalarNodes = Map.empty
                          }
                  execMegaStepCUDA (crmKind runner) dEnv megaBlk stepExtraOff cl stepEnv
                  syncBlock
                  goSteps rest
             in goSteps runItems
       in launchWithEnvBounds runner megaEnvSpec lcfg mMegaBounds $ \env ->
            if null promoOffs
              then execAllSteps env
              else
                let nDoubles = max 1 ((totalPromoBytes + 7) `div` 8)
                 in case someNatVal (fromIntegral nDoubles) of
                      SomeNat pMegaSmem ->
                        withJanusType @Double @kE $
                          withJanusType @Word8 @kE $
                            withSharedArray pMegaSmem $ \(sMega :: kE (Ptr Double)) -> do
                              let smemBytes :: kE (Ptr Word8)
                                  smemBytes = fromVoidPtr (toVoidPtr sMega)
                                  extraSmem =
                                    foldl'
                                      (\m (d, off) -> Map.insert d (if off == 0 then smemBytes else ptrAdd smemBytes (fromIntegral off)) m)
                                      (leExtraOuts env)
                                      promoOffs
                              execAllSteps (env {leExtraOuts = extraSmem})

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

{-# INLINABLE launchClusterCUDA #-}
{-# SPECIALIZE launchClusterCUDA :: CUDARunnerM IO CUDAIOM CUDAIO -> CUDAEnvSpec -> CUDACompileConfig -> Maybe ClusterSchedule -> DimEnv -> Int -> Int -> FusedCluster -> IO () #-}
launchClusterCUDA ::
  forall baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe ClusterSchedule ->
  DimEnv ->
  Int ->
  Int ->
  FusedCluster ->
  baseM ()
launchClusterCUDA runner envSpec cfg mClSched dEnv extraBaseOff coopReduceOff cl = case cl of
  ClusterFor _ sh nElems ixVar bindings ->
    let mGpuSched = case mClSched of
          Just (ClusterScheduleGPU gs) -> Just gs
          _ -> Nothing
        specHasCustomLay dig = isJust (specDigestLayoutInfo envSpec dig)
        specLayoutCap dig = layoutVecCapOf (specDigestLayoutInfo envSpec dig)
        blkSz = case mGpuSched of
          Just gs ->
            let (bx, _, _) = gmsBlockDims gs
             in max 1 (min (cudaBlockSize cfg) (max (min 32 (cudaBlockSize cfg)) bx))
          Nothing -> cudaBlockSize cfg
        mBoundsRaw = fmap (\gs -> (blkSz, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched
        bodyW = bindingsBodyWeight bindings
        boundsFor lcfg = adaptiveLaunchBounds lcfg bodyW mBoundsRaw
        writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
        !sNodes = collectBindingsScalarNodes writtenDigs bindings
        mkVecCB ::
          Bool ->
          LowerEnv kM kE ->
          VecCallbacks kM kE
        mkVecCB baseAligned env =
          let resolveA d =
                case Map.lookup d (leAliases env) of
                  Just d' | d' /= d -> resolveA d'
                  _ -> d
              digAligned16 d =
                baseAligned
                  && isNothing (digestLayoutInfo env d)
                  && case Map.lookup (resolveA d) (cesOutputSlices envSpec) of
                    Nothing -> True
                    Just (_, bOff) -> bOff `mod` 16 == 0
           in VecCallbacks
                { vcEvalScalar = \baseOrd ex -> evalExprE (env {leIxVars = IM.insert ixVar baseOrd (leIxVars env)}) ex,
                  vcEvalIx = \baseOrd ix -> evalIxE (env {leIxVars = IM.insert ixVar baseOrd (leIxVars env)}) ix,
                  vcReadNode = \nd ord -> readNodeElemE env nd ord,
                  vcLookupNodePtr = \nd -> lookupNodePtr nd env,
                  vcLookupOutPtr = \d -> lookupDigestPtr d env,
                  vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo env d) ord,
                  vcAligned16 = digAligned16
                }
        launchVecCUDA ::
          Int ->
          VecPlan ->
          (LowerEnv kM kE -> kE Int64 -> kM ()) ->
          baseM ()
        launchVecCUDA vInt vp emitStep =
          if vpFlat vp
            then
              let nVec = nElems `div` vInt
                  tailCnt = nElems - nVec * vInt
                  lcfgV = mkLaunch1D blkSz (max 1 nVec)
               in launchWithEnvBoundsSyncFreeSetup runner envSpec lcfgV (boundsFor lcfgV) $ \env -> do
                    envPre <- preloadScalarNodes sNodes env
                    let !fTail = if tailCnt > 0 then compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings else \_ -> pure ()
                    pure $ do
                      withCUDA1DIndex lcfgV nVec $ \vi ->
                        emitStep envPre (vi * fromIntegral vInt)
                      when (tailCnt > 0) $ do
                        (tid0, _) <- globalThreadId1D
                        whenM_ (tid0 `lt` fromIntegral tailCnt) $
                          fTail (fromIntegral (nVec * vInt) + tid0)
            else
              let nOuter = vpOuterDim vp
                  nInner = vpInnerDim vp
                  nVecRow = nInner `div` vInt
                  totalVec = nOuter * nVecRow
                  tailPerRow = nInner - nVecRow * vInt
                  totalTail = nOuter * tailPerRow
                  lcfgV = mkLaunch1D blkSz (max 1 totalVec)
               in launchWithEnvBoundsSyncFreeSetup runner envSpec lcfgV (boundsFor lcfgV) $ \env -> do
                    envPre <- preloadScalarNodes sNodes env
                    let !nVecRowE = fromIntegral nVecRow
                        !nInnerE = fromIntegral nInner
                        !fTail = if totalTail > 0 then compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings else \_ -> pure ()
                    pure $ do
                      withCUDA1DIndex lcfgV totalVec $ \idx -> do
                        let row = idx `quotient` nVecRowE
                            q = idx `remainder` nVecRowE
                        emitStep envPre (row * nInnerE + q * fromIntegral vInt)
                      when (totalTail > 0) $ do
                        let tRowE = fromIntegral tailPerRow
                        withCUDA1DIndex lcfgV totalTail $ \tIdx -> do
                          let row = tIdx `quotient` tRowE
                              c = fromIntegral (nVecRow * vInt) + (tIdx `remainder` tRowE)
                              gIdx = row * nInnerE + c
                          fTail gIdx
        launchScalarFor =
          let (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
              hasBigHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
           in if nElems <= cudaBlockSize cfg && hasBigHoist && cudaBlockSize cfg >= 32
                then
                  let redBlk = max 32 (min (cudaBlockSize cfg) (max 128 (nextPow2 (max 1 nElems))))
                      lcfgR = mkLaunch2D 1 1 redBlk 1
                   in launchWithEnvBounds runner envSpec lcfgR (boundsFor lcfgR) $ \env -> do
                        envPre <- preloadScalarNodes sNodes env
                        let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixVar 0 (leIxVars envPre)} else envPre
                        envHoist <- evalHoistedReducesCUDA redBlk hReds envIx0
                        let !fBs = compileClusterBindings envHoist (IM.singleton ixVar id) IM.empty id bindings'
                        ti <- ask
                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti)
                        whenM_ (tx `lt` fromIntegral nElems) (fBs tx)
                else
                  case crmKind runner of
                    CUDARunnerCUDAIO ->
                      launchWithEnvBoundsSyncFreeSetup runner envSpec (mkLaunch1D 1 1) Nothing $ \env -> do
                        envPre <- preloadScalarNodes sNodes env
                        let envIO = lowerEnvCUDAIOToIO envPre
                        case tryRunFastClusterBindingsRangeIO envIO ixVar bindings 0 (fromIntegral nElems) 1 of
                          Just fastAct -> pure (liftIO fastAct)
                          Nothing ->
                            let !fBs = compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings
                             in pure (rangeM 0 (fromIntegral nElems) fBs)
                    CUDARunnerGeneric ->
                      let lcfgS = mkLaunch1D blkSz nElems
                       in launchWithEnvBoundsSyncFreeSetup runner envSpec lcfgS (boundsFor lcfgS) $ \env ->
                            cudaClusterForKernelDirectSetup sNodes lcfgS nElems ixVar bindings env
        tryConstLUTCuda =
          if nElems >= 1
            && nElems <= 64
            && not (null bindings)
            && all (\(SomeClusterBinding _ _ isM _ _ _) -> isM) bindings
            && any (\(SomeClusterBinding _ _ _ _ _ ex) -> exprHasBranch ex) bindings
            then
              fmap
                ( \acts ->
                    launchWithEnvBounds runner envSpec (mkLaunch2D 1 1 1 1) (Just (1, 1)) $ \(env :: LowerEnv kM kE) ->
                      forM_ acts (\f -> f env)
                )
                ( mapM
                    ( \(SomeClusterBinding dig _ _ _ _ (ex :: RawExpr cA)) ->
                        case tryEvalConstSmallTable dEnv ixVar nElems ex of
                          Nothing -> Nothing
                          Just vals ->
                            Just $ \env ->
                              forM_ (zip [0 :: Int ..] vals) $ \(k, val) ->
                                writeDigestElemE @cA env dig (evalLitE @kE val) (fromIntegral k)
                    )
                    bindings
                )
            else Nothing
     in (\def -> maybe def id tryConstLUTCuda) $
          case matchTiledPermuteND dEnv specHasCustomLay sh ixVar bindings of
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
            case (crmKind runner, analyzeOuterUnswitch dEnv specHasCustomLay sh ixVar bindings) of
              (CUDARunnerGeneric, Just (OuterUnswitchPlan kOuter _ innerN chanList)) ->
                -- Zero-divergence 2D-grid channel unswitching: blockIdx.y picks the
                -- channel uniformly across every warp, eliminating /innerN, %innerN,
                -- and intra-warp branch divergence in ONE single kernel launch!
                let gridX = max 1 ((innerN + blkSz - 1) `div` blkSz)
                    lcfgU = mkLaunch3D gridX kOuter 1 blkSz 1 1
                    exactGridX = gridX * blkSz == innerN
                 in launchWithEnvBoundsSyncFreeSetup runner envSpec lcfgU (boundsFor lcfgU) $ \env -> do
                      envPre <- preloadScalarNodes sNodes env
                      let !chanFns =
                            [ ( cIdx,
                                compileClusterBindings
                                  envPre
                                  (IM.singleton ixVar id)
                                  IM.empty
                                  (\ix -> fromIntegral (cIdx * innerN) + ix)
                                  chanBs
                              )
                              | (cIdx, chanBs) <- zip [0 :: Int ..] chanList
                            ]
                          dispatchChan _ [] = pure ()
                          dispatchChan ix [(_, fn)] = fn ix
                          dispatchChan ix ((cIdx, fn) : restFns) = do
                            ti <- ask
                            let by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: kE Int64
                            ifThenElseM_ (by `eq` fromIntegral cIdx) (fn ix) (dispatchChan ix restFns)
                      pure $ do
                        ti <- ask
                        let bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: kE Int64
                            tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: kE Int64
                            ix = bx * fromIntegral blkSz + tx
                        if exactGridX
                          then dispatchChan ix chanFns
                          else whenM_ (ix `lt` fromIntegral innerN) (dispatchChan ix chanFns)
              _ ->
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
                  _
                    | cudaBlockSize cfg >= 64 && maybe True gmsUseShared mGpuSched,
                      let st2Tile = if cudaBlockSize cfg >= 256 then 16 else 8,
                      Just (Stencil2DMatch rows cols tDim lyVar lxVar planes haloBs) <-
                        matchStencil2D dEnv specHasCustomLay st2Tile sh ixVar bindings ->
                      let haloW = tDim + 2
                          haloSz = haloW * haloW
                          gX = max 1 ((cols + tDim - 1) `div` tDim)
                          gY = max 1 ((rows + tDim - 1) `div` tDim)
                          lcfg2D = mkLaunch2D gX gY tDim tDim
                          mSt2Bounds = Just (tDim * tDim, 2)
                       in case someNatVal (fromIntegral haloSz) of
                            SomeNat pHalo ->
                              launchWithEnvBounds runner envSpec lcfg2D mSt2Bounds $ \(env0 :: LowerEnv cudaM e) ->
                                withJanusType @Int64 @e $ do
                                  env <- preloadScalarNodes sNodes env0
                                  ti <- ask
                                  let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                      ty = toIntegral (_cudaThreadInfoThreadIdxY ti) :: e Int64
                                      bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                      by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
                                      tDimE = fromIntegral tDim :: e Int64
                                      haloWE = fromIntegral haloW :: e Int64
                                      haloSzE = fromIntegral haloSz :: e Int64
                                      blkElemsE = fromIntegral (tDim * tDim) :: e Int64
                                      rowsE = fromIntegral rows :: e Int64
                                      colsE = fromIntegral cols :: e Int64
                                      tileR = by * tDimE
                                      tileC = bx * tDimE
                                      flatTid = ty * tDimE + tx
                                      stageIters = (haloSz + tDim * tDim - 1) `div` (tDim * tDim)
                                      withStagedPlanes :: [Stencil2DPlane] -> LowerEnv cudaM e -> cudaM ()
                                      withStagedPlanes [] envH = do
                                        syncBlock
                                        let gR = tileR + ty
                                            gC = tileC + tx
                                        whenM_ ((gR `lt` rowsE) `land` (gC `lt` colsE)) $ do
                                          let gIdx = gR * colsE + gC
                                              envRun =
                                                envH
                                                  { leIxVars =
                                                      IM.insert
                                                        ixVar
                                                        gIdx
                                                        (IM.insert lyVar ty (IM.insert lxVar tx (leIxVars envH)))
                                                  }
                                          _ <- evalClusterBindings envRun gIdx haloBs
                                          pure ()
                                      withStagedPlanes (Stencil2DPlane (srcNode :: RawNode pIx pA) pOff tabId : morePs) envH =
                                        withJanusType @pA @e $
                                          withSharedArray pHalo $ \(sHalo :: e (Ptr pA)) -> do
                                            let srcPtr = lookupNodePtr srcNode envH
                                                pOffE = fromIntegral pOff :: e Int64
                                            rangeM 0 (fromIntegral stageIters) $ \iter -> do
                                              let idx = flatTid + iter * blkElemsE
                                              whenM_ (idx `lt` haloSzE) $ do
                                                let hr = idx `quotient` haloWE
                                                    hc = idx `remainder` haloWE
                                                    gr = (tileR + hr + rowsE - 1) `remainder` rowsE
                                                    gc = (tileC + hc + colsE - 1) `remainder` colsE
                                                v <- JM.peekElemOff srcPtr (pOffE + gr * colsE + gc)
                                                JM.pokeElemOff sHalo v idx
                                            let envH' = envH {leSTMTabs = IM.insert tabId (SomeMTabPtr (SIxFin pHalo) sHalo) (leSTMTabs envH)}
                                            withStagedPlanes morePs envH'
                                  withStagedPlanes planes env
                  _ ->
                    case matchTopReduce dEnv specLayoutCap bindings of
                      Just (TopReduceMatch preLets mon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs _ _)
                        | not (nElems == 1 && bindingsHaveBigReduce dEnv 16 postBs),
                          LoweredMonoid (pAcc :: Proxy redAcc) emptyM injectM combineM finalizeM <- lowerMonoidSpec mon,
                          redDim >= 32 && cudaBlockSize cfg >= 32 && monoidSupportsWarpShfl pAcc ->
                            if nElems == 1 && redDim >= 32
                              then
                                -- Block-level warp-shuffle + shared-memory tree reduction for
                                -- 1-output / scalar reductions (dot, sumIx, maxIx, logSumExpIx).
                                let redBlk = max 32 (min 256 ((max 32 blkSz `div` 32) * 32))
                                    nWarps = redBlk `div` 32
                                    lcfgR1 = mkLaunch2D 1 1 redBlk 1
                                 in launchWithEnvBounds runner envSpec lcfgR1 (boundsFor lcfgR1) $ \(env0 :: LowerEnv cudaM e) ->
                                      withJanusType @redA @e $
                                        withJanusType @redAcc @e $ do
                                          env <- preloadScalarNodes sNodes env0
                                          ti <- ask
                                          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                              lane = tx `remainder` 32
                                              warpId = tx `quotient` 32
                                              redBlkE = fromIntegral redBlk :: e Int64
                                              redDimE = fromIntegral redDim :: e Int64
                                              iters = (redDimE + redBlkE - 1) `quotient` redBlkE
                                              (hRedScs, bodyLicm) = hoistExprInvariantScalars Set.empty redVar redDim body
                                              envOut0 = env {leIxVars = IM.insert ixVar 0 (leIxVars env)}
                                          envOut1 <-
                                            foldM
                                              ( \acc (TopReduceLet vid (rhs :: RawExpr lb)) ->
                                                  withJanusType @lb @e $ do
                                                    v <- evalExprE acc rhs
                                                    pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
                                              )
                                              envOut0
                                              preLets
                                          envOut <- evalHoistedLetsCPU hRedScs envOut1
                                          let !fBody = compileExpr1 envOut redVar bodyLicm
                                              !combFn = compileLoweredCombine dEnv mon combineM
                                          accRef <- emptyM dEnv >>= newRef
                                          rangeM 0 iters $ \step -> do
                                            let k = tx + step * redBlkE
                                            whenM_ (k `lt` redDimE) $ do
                                              v <- fBody k
                                              cur <- readRef accRef
                                              inj <- injectM dEnv v
                                              nxt <- combFn cur inj
                                              writeRef accRef nxt
                                          wIn <- readRef accRef
                                          (_, wOut) <- cudaWarpReduceVal @redAcc combFn wIn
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
                                                (_, bOut) <- cudaWarpReduceVal @redAcc combFn bIn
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
                                    lcfgR2 = mkLaunch2D nBlks 1 redBlk 1
                                 in launchWithEnvBounds runner envSpec lcfgR2 (boundsFor lcfgR2) $ \(env0 :: LowerEnv cudaM e) ->
                                      withJanusType @redA @e $
                                        withJanusType @redAcc @e $ do
                                          env <- preloadScalarNodes sNodes env0
                                          ti <- ask
                                          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                              bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                              lane = tx `remainder` 32
                                              warpInBlk = tx `quotient` 32
                                              outI = bx * fromIntegral warpsPerBlk + warpInBlk
                                              redDimE = fromIntegral redDim :: e Int64
                                              iters = (redDimE + 31) `quotient` 32
                                              !combFn = compileLoweredCombine dEnv mon combineM
                                              warpBroadcastScalar :: forall lb. (TensorScalar lb) => e lb -> Maybe (cudaM (e lb))
                                              warpBroadcastScalar v =
                                                let fullMask = fromIntegral (0xffffffff :: Word32) :: e Word32
                                                 in case eqT @lb @Float of
                                                      Just Refl -> Just (shflSync fullMask v 0)
                                                      Nothing -> case eqT @lb @Double of
                                                        Just Refl -> Just (shflSync fullMask v 0)
                                                        Nothing -> case eqT @lb @Int64 of
                                                          Just Refl -> Just (shflSync fullMask v 0)
                                                          Nothing -> case eqT @lb @Int32 of
                                                            Just Refl -> Just (shflSync fullMask v 0)
                                                            Nothing -> case eqT @lb @Word64 of
                                                              Just Refl -> Just (shflSync fullMask v 0)
                                                              Nothing -> case eqT @lb @Word32 of
                                                                Just Refl -> Just (shflSync fullMask v 0)
                                                                Nothing -> Nothing
                                              evalPreLetWarp :: LowerEnv cudaM e -> TopReduceLet -> cudaM (LowerEnv cudaM e)
                                              evalPreLetWarp acc (TopReduceLet vid (rhs :: RawExpr lb)) =
                                                withJanusType @lb @e $
                                                  case rhs of
                                                    EReduce _ monL sRedL rvL bodyL
                                                      | let rDimL = sixEvalSize dEnv sRedL,
                                                        rDimL >= 32,
                                                        LoweredMonoid (pAccL :: Proxy accL) empL injL combL finL <- lowerMonoidSpec monL,
                                                        monoidSupportsWarpShfl pAccL,
                                                        isJust (warpBroadcastScalar @lb undefined) ->
                                                          withJanusType @accL @e $ do
                                                            let rDimLE = fromIntegral rDimL :: e Int64
                                                                itersL = (rDimLE + 31) `quotient` 32
                                                                !fBodyL = compileExpr1 acc rvL bodyL
                                                                !combFnL = compileLoweredCombine dEnv monL combL
                                                            accRefL <- empL dEnv >>= newRef
                                                            rangeM 0 itersL $ \stL -> do
                                                              let kL = lane + stL * 32
                                                              whenM_ (kL `lt` rDimLE) $ do
                                                                vL <- fBodyL kL
                                                                curL <- readRef accRefL
                                                                inL <- injL dEnv vL
                                                                nxtL <- combFnL curL inL
                                                                writeRef accRefL nxtL
                                                            wInL <- readRef accRefL
                                                            (_, wOutL) <- cudaWarpReduceVal @accL combFnL wInL
                                                            fValL <- finL dEnv wOutL
                                                            bcastL <- case warpBroadcastScalar @lb fValL of
                                                              Just act -> act
                                                              Nothing -> pure fValL
                                                            pure (acc {leScalarVars = IM.insert vid (SomeExp bcastL) (leScalarVars acc)})
                                                    _ -> do
                                                      v <- evalExprE acc rhs
                                                      pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
                                          whenM_ (outI `lt` fromIntegral nElems) $ do
                                            let (hRedScs, bodyLicm) = hoistExprInvariantScalars Set.empty redVar redDim body
                                                envOut0 = env {leIxVars = IM.insert ixVar outI (leIxVars env)}
                                            envOut1 <- foldM evalPreLetWarp envOut0 preLets
                                            envOut <- evalHoistedLetsCPU hRedScs envOut1
                                            let !fBody = compileExpr1 envOut redVar bodyLicm
                                            accRef <- emptyM dEnv >>= newRef
                                            rangeM 0 iters $ \step -> do
                                              let k = lane + step * 32
                                              whenM_ (k `lt` redDimE) $ do
                                                v <- fBody k
                                                cur <- readRef accRef
                                                inj <- injectM dEnv v
                                                nxt <- combFn cur inj
                                                writeRef accRef nxt
                                            wIn <- readRef accRef
                                            (_, wOut) <- cudaWarpReduceVal @redAcc combFn wIn
                                            whenM_ (lane `eq` 0) $ do
                                              fin <- finalizeM dEnv wOut
                                              when isMan $ writeDigestElemE @redA envOut dig fin outI
                                              let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                                              _ <- evalClusterBindings envPost outI postBs
                                              pure ()
                      _ ->
                        let allowVec =
                              case crmKind runner of
                                CUDARunnerCUDAIO -> False
                                CUDARunnerGeneric -> cudaEnableVectorLoads cfg && maybe True (\gs -> gmsVecLoadWidth gs >= 2) mGpuSched
                            allowFMA = cudaPrecisionPolicy cfg /= PrecisionIEEE
                         in if allowVec
                              then case analyzeClusterForVec dEnv specLayoutCap sh nElems ixVar bindings of
                                Just vp ->
                                  case vpKind vp of
                                    VecFloat | (vpFlat vp && nElems >= 16) || (not (vpFlat vp) && vpInnerDim vp >= 8) ->
                                      let baseAl = vpFlat vp || (vpInnerDim vp `mod` 4 == 0)
                                       in launchVecCUDA 4 vp (\env bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB baseAl env) bOrd bindings)
                                    VecDouble | (vpFlat vp && nElems >= 8) || (not (vpFlat vp) && vpInnerDim vp >= 4) ->
                                      let baseAl = vpFlat vp || (vpInnerDim vp `mod` 2 == 0)
                                       in launchVecCUDA 2 vp (\env bOrd -> emitClusterForVecStep dEnv (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB baseAl env) bOrd bindings)
                                    _ -> launchScalarFor
                                Nothing -> launchScalarFor
                              else launchScalarFor
  ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps ->
    let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
        !sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
        blkSz = max 1 (min (cudaBlockSize cfg) (min 256 (nextPow2 (max 1 innerDim))))
        lcfgRL = mkLaunch2D outerDim 1 blkSz 1
        nDoubles = max 1 ((peakRowBytes + 7) `div` 8)
        iters = (innerDim + blkSz - 1) `div` blkSz
        exactFit = blkSz == innerDim
     in case someNatVal (fromIntegral nDoubles) of
          SomeNat pSmem ->
            launchWithEnvBounds runner envSpec lcfgRL Nothing $ \(env0 :: LowerEnv cudaM e) ->
              withJanusType @Double @e $
                withJanusType @Word8 @e $
                  withJanusType @Int64 @e $
                    withSharedArray pSmem $ \(sRaw :: e (Ptr Double)) -> do
                      envPre <- preloadScalarNodes sNodes env0
                      let rowBytesPtr :: e (Ptr Word8)
                          rowBytesPtr = fromVoidPtr (toVoidPtr sRaw)
                          envLocal = bindRowLocalMTabs innerSh rowBytesPtr localBufs envPre
                          innerDimE = fromIntegral innerDim :: e Int64
                          blkSzE = fromIntegral blkSz :: e Int64
                      ti <- ask
                      let r = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                          tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                          execStep (RowLocalStep sIxV bs needSync) = do
                            when needSync syncBlock
                            let !fStep =
                                  compileRowLocalBindings
                                    envLocal
                                    (IM.fromList [(sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colVar, sfSnd)])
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
                      mapM_ execStep rlSteps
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
  ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs mPostUnpack _ ->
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
                      cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixVar preBs inE dig sVar isMan postBs mPostUnpack env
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
                            env2 <- evalClusterBindings env1 gIdx postBs
                            case mPostUnpack of
                              Nothing -> pure ()
                              Just (innerK, uIxVar, uBs) ->
                                let kE = fromIntegral innerK
                                    baseU = gIdx * kE
                                 in if innerK <= 8
                                      then forM_ [0 .. innerK - 1] $ \uInt -> do
                                        let idxU = baseU + fromIntegral uInt
                                            envU = env2 {leIxVars = IM.insert uIxVar idxU (leIxVars env2)}
                                        _ <- evalClusterBindings envU idxU uBs
                                        pure ()
                                      else rangeM 0 kE $ \u -> do
                                        let idxU = baseU + u
                                            envU = env2 {leIxVars = IM.insert uIxVar idxU (leIxVars env2)}
                                        _ <- evalClusterBindings envU idxU uBs
                                        pure ()
  ClusterScatter _ _ nSrc srcVar preBs scats -> do
    if nSrc <= 1
      then
        launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \(env :: LowerEnv cudaM e) -> do
          mapM_
            ( \(SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scA)) ->
                ( withJanusType @scA @e $ do
                    let physDst = specPhysicalSize envSpec sDig nDst
                        outP = lookupDigestPtr @scA sDig env
                    z <- evalMonoidEmptyValE dEnv sMon
                    rangeM 0 (fromIntegral physDst) $ \k -> JM.pokeElemOff outP z k
                ) ::
                  cudaM ()
            )
            scats
          when (nSrc == 1) $ do
            let env0 = env {leIxVars = IM.insert srcVar (0 :: e Int64) (leIxVars env)}
            env1 <- evalClusterBindings env0 (0 :: e Int64) preBs
            mapM_
              ( \(SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scA)) ->
                  ( withJanusType @scA @e $ do
                      dstOrd <- evalIxE env1 dstIx
                      val <- evalExprE env1 valE
                      serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                  ) ::
                    cudaM ()
              )
              scats
      else do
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
  ClusterRunAccum _ dig mon _ nElems _ (AccumProgram (stms :: [AccumStmt accI accA])) ->
    let physElems = specPhysicalSize envSpec dig nElems
     in launchAccumFullCUDA @accI @accA runner envSpec cfg dEnv mon nElems physElems (BufDigest dig) stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ ->
    let directCand = if isMan then IM.singleton resId dig else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
     in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits stms $ \blkSz aliasedOuts env' ->
          let needMan = isMan && not (IS.member resId aliasedOuts)
           in when (needMan || not (null postBs)) $
                copyMTabCUDAWithPostCoop @stA blkSz resId dig sVar needMan ixVar postBs env' nElems
  ClusterRunSTMulti _ callD call _ inits _ ->
    let stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
     in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits (smcStmts call) $ \blkSz aliasedOuts env' ->
          copySTMultiOutsCUDACoop aliasedOuts blkSz callD (smcOuts call) env'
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
  ClusterIterate {} ->
    let (blkSz, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
     in crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
          env <- buildCUDAEnv envSpec inArr scratchP outArr
          let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
          execClusterGridCUDA (crmKind runner) cfg dEnv blkSz coopReduceBuf extraBaseOff cl env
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
                nxtBound <- readRef r
                fin <- finalizeM nxtBound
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

{-# INLINABLE copyMTabCUDAWithPostCoop #-}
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
    let !srcPtr = lookupMTabPtr @a env resId
        !writeOut =
          if isMan
            then
              let !dstPtr = lookupDigestPtr @a dig env
                  !mLay = digestLayoutInfo env dig
               in case mLay of
                    Nothing -> \v i -> JM.pokeElemOff dstPtr v i
                    Just lay -> \v i -> writePtrWithLayout (Just lay) dstPtr v i
            else \_ _ -> pure ()
        !fPost =
          if null postBs
            then \_ -> pure ()
            else
              compileClusterBindings
                env
                (IM.singleton ixVar sfFst)
                (IM.singleton sVar (SomeDynVal sfSnd))
                sfFst
                postBs
        copyOne i = do
          v <- JM.peekElemOff srcPtr i
          writeOut v i
          fPost (StrictFrame i v)
    if blkSz <= 1
      then rangeM 0 (fromIntegral nElems) copyOne
      else do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            nE = fromIntegral nElems :: e Int64
        if nElems <= blkSz
          then whenM_ (tid `lt` nE) (copyOne tid)
          else do
            let stride = fromIntegral blkSz :: e Int64
                iters = (nE + stride - 1) `quotient` stride
            rangeM 0 iters $ \step -> do
              let i = tid + step * stride
              whenM_ (i `lt` nE) (copyOne i)

launchContractClusterCUDA ::
  forall sr i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorSemiring sr a) =>
  CUDARunnerM baseM kM kE ->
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
-- 3.5 Cooperative Grid Single-Kernel Lowering & On-GPU `NIterate`
--------------------------------------------------------------------------------

peelInputNameCUDA :: RawNode j b -> Maybe Text.Text
peelInputNameCUDA = \case
  NInput _ nm _ -> Just nm
  NAnnotate _ _ inner -> peelInputNameCUDA inner
  NReindex _ (MorphIso iso) inner | isOrdinalIdentityIso iso -> peelInputNameCUDA inner
  _ -> Nothing

hasPassthroughOrDupCUDA ::
  (Digest -> Digest) ->
  Set.Set Digest ->
  IS.IntSet ->
  [(SomeRawNode, Digest)] ->
  Bool
hasPassthroughOrDupCUDA resolveD producedSet sliceIdxSet items = go Set.empty (zip [0 :: Int ..] items)
  where
    go _ [] = False
    go seen ((idx, (SomeRawNode n, dig)) : rest) =
      let canonD = resolveD dig
          isDup = Set.member canonD seen
          isPass =
            not (Set.member canonD producedSet)
              && not (IS.member idx sliceIdxSet)
              && isJust (peelInputNameCUDA n)
       in isDup || isPass || go (Set.insert canonD seen) rest

hasDupOutputCUDA :: (Digest -> Digest) -> [(SomeRawNode, Digest)] -> Bool
hasDupOutputCUDA resolveD = go Set.empty
  where
    go _ [] = False
    go seen ((_, dig) : rest) =
      let canonD = resolveD dig
       in Set.member canonD seen || go (Set.insert canonD seen) rest

{-# INLINABLE copyPassthroughAndDupGridCUDA #-}
copyPassthroughAndDupGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  DimEnv ->
  (Digest -> Digest) ->
  Set.Set Digest ->
  IS.IntSet ->
  [(SomeRawNode, Digest)] ->
  e (Ptr (Ptr Word8)) ->
  LowerEnv m e ->
  m ()
copyPassthroughAndDupGridCUDA dEnv resolveD producedSet sliceIdxSet items outArr env =
  go Map.empty (zip [0 :: Int ..] items)
  where
    go _ [] = pure ()
    go seen ((idx, (SomeRawNode (n :: RawNode sh b), dig)) : rest) = do
      let canonD = resolveD dig
          nEl = sixEvalSize dEnv (rawNodeShape n)
      case Map.lookup canonD seen of
        Just firstIdx ->
          when (nEl > 0) $
            withJanusType @b @e $
              withJanusType @(Ptr Word8) @e $ do
                srcRaw <- JM.peekElemOff outArr (fromIntegral firstIdx)
                dstRaw <- JM.peekElemOff outArr (fromIntegral idx)
                let srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr b)
                    dstP = fromVoidPtr (toVoidPtr dstRaw) :: e (Ptr b)
                gridStride1D nEl $ \i ->
                  JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i
        Nothing ->
          when (nEl > 0 && not (Set.member canonD producedSet) && not (IS.member idx sliceIdxSet)) $
            case peelInputNameCUDA n of
              Just nm ->
                withJanusType @b @e $
                  withJanusType @(Ptr Word8) @e $ do
                    dstRaw <- JM.peekElemOff outArr (fromIntegral idx)
                    let srcP = resolveBufRef @b env (BufNodeInput nm)
                        dstP = fromVoidPtr (toVoidPtr dstRaw) :: e (Ptr b)
                    gridStride1D nEl $ \i ->
                      JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i
              Nothing -> pure ()
      go (Map.insertWith (\_ old -> old) canonD idx seen) rest

-- | Largest power-of-2 scan chunk width @<= blkSz@ whose ping-pong Kogge-Stone
-- shared-memory buffers (@2 * cap * elemBytes@) fit within a safe 32 KB static
-- shared-memory budget (always well below SM_75's 48 KB hard cap, even for
-- large HKD monoid states such as Kalman / LQR Riccati structs).
assocScanSafeBlockSize :: Int -> Int -> Int
assocScanSafeBlockSize blkSz elemBytes =
  let lim = min blkSz (32768 `div` max 1 (2 * elemBytes))
      go p
        | p * 2 <= lim = go (p * 2)
        | otherwise = p
   in if lim < 1 then 1 else go 1

-- | Persistent-CTA recursive multi-block inclusive associative scan over raw
-- accumulator buffers inside a single cooperative grid kernel (safe under
-- arbitrary runtime @gridDim.x >= 1@).
{-# INLINABLE execAssocScanAccGridCUDA #-}
execAssocScanAccGridCUDA ::
  forall acc m e.
  (CmdCUDA m e, TensorScalar acc) =>
  Int -> -- blkSz (power of 2 >= 4)
  m (e acc) ->
  (e acc -> e acc -> m (e acc)) ->
  Int -> -- nElems
  Int -> -- srcOff (bytes in leScratch)
  Int -> -- dstOff (bytes in leScratch)
  Int -> -- scratchOff (bytes in leScratch)
  LowerEnv m e ->
  m ()
execAssocScanAccGridCUDA blkSz0 emptyM combineM nElems srcOff dstOff scratchOff env =
  let blkSz = assocScanSafeBlockSize blkSz0 (sizeOf (undefined :: acc))
   in if nElems <= 0
        then pure ()
        else
          if blkSz < 4 || nElems <= 1
            then
              withJanusType @acc @e $ do
                (tid0, _) <- globalThreadId1D
                whenM_ (tid0 `eq` 0) $ do
                  let srcP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral srcOff))) :: e (Ptr acc)
                      dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff))) :: e (Ptr acc)
                  accRef <- emptyM >>= newRef
                  rangeM 0 (fromIntegral nElems) $ \i -> do
                    v <- JM.peekElemOff srcP i
                    cur <- readRef accRef
                    nxt <- combineM cur v
                    writeRef accRef nxt
                    JM.pokeElemOff dstP nxt i
            else
              if nElems <= blkSz
                then
                  let cap = min blkSz (nextPow2 (max 1 nElems))
                   in withJanusType @acc @e $
                        case someNatVal (fromIntegral cap) of
                          SomeNat pCap -> do
                            ti <- ask
                            let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                nE = fromIntegral nElems :: e Int64
                                srcP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral srcOff))) :: e (Ptr acc)
                                dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff))) :: e (Ptr acc)
                            whenM_ (bid `eq` 0) $ do
                              inRef <- emptyM >>= newRef
                              whenM_ (tid `lt` nE) $ JM.peekElemOff srcP tid >>= writeRef inRef
                              inVal <- readRef inRef
                              accVal <- cudaWarpBlockScanAcc @acc emptyM combineM pCap tid inVal
                              whenM_ (tid `lt` nE) $ JM.pokeElemOff dstP accVal tid
                else
                  withJanusType @acc @e $
                    case someNatVal (fromIntegral blkSz) of
                      SomeNat pCap -> do
                        let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
                            nChunks = (nElems + blkSz - 1) `div` blkSz
                            blkBytes = align64 (nChunks * sizeOf (undefined :: acc))
                            totOff = scratchOff
                            prefOff = scratchOff + blkBytes
                            subScratchOff = scratchOff + 2 * blkBytes
                            srcP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral srcOff))) :: e (Ptr acc)
                            dstP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral dstOff))) :: e (Ptr acc)
                            totP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff))) :: e (Ptr acc)
                            prefP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral prefOff))) :: e (Ptr acc)
                        ti <- ask
                        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                            bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                            gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
                            blkE = fromIntegral blkSz :: e Int64
                            nE = fromIntegral nElems :: e Int64
                            nChunksE = fromIntegral nChunks :: e Int64
                            chunkIters = (nChunksE + gDimE - 1) `quotient` gDimE
                            lastTid = fromIntegral (blkSz - 1) :: e Int64
                        -- Phase 1: persistent-CTA per-chunk inclusive scan
                        rangeM 0 chunkIters $ \step -> do
                          let chunk = bid + step * gDimE
                          whenM_ (chunk `lt` nChunksE) $ do
                            let gIdx = chunk * blkE + tid
                                active = (tid `lt` blkE) `land` (gIdx `lt` nE)
                            inRef <- emptyM >>= newRef
                            whenM_ active $ JM.peekElemOff srcP gIdx >>= writeRef inRef
                            inVal <- readRef inRef
                            accVal <- cudaWarpBlockScanAcc @acc emptyM combineM pCap tid inVal
                            whenM_ active $ JM.pokeElemOff dstP accVal gIdx
                            whenM_ (tid `eq` lastTid) $ JM.pokeElemOff totP accVal chunk
                        syncGrid
                        -- Phase 2: recursive scan of chunk totals
                        execAssocScanAccGridCUDA @acc blkSz emptyM combineM nChunks totOff prefOff subScratchOff env
                        syncGrid
                        -- Phase 3: grid-stride prefix propagation
                        gridStride1D nElems $ \gIdx -> do
                          let chunk = gIdx `quotient` blkE
                          whenM_ (chunk `gt` 0) $ do
                            pref <- JM.peekElemOff prefP (chunk - 1)
                            cur <- JM.peekElemOff dstP gIdx
                            comb <- combineM pref cur
                            JM.pokeElemOff dstP comb gIdx

-- | Cooperative grid-wide inclusive associative scan over ANY 'MonoidSpec' with
-- virtual source reader and destination writer (unifying 'NAssocScan' and
-- 'ClusterAssocScan' with prologues/epilogues inside one cooperative kernel).
{-# INLINABLE execAssocScanGridCUDA #-}
execAssocScanGridCUDA ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  DimEnv ->
  Int -> -- blkSz (power of 2)
  MonoidSpec a ->
  Int -> -- nElems
  (e Int64 -> m (e a)) ->
  (e Int64 -> e a -> m ()) ->
  Int -> -- extraBaseOff
  LowerEnv m e ->
  m ()
execAssocScanGridCUDA dEnv blkSz0 mon nElems readSrc writeDst extraBaseOff env
  | nElems <= 0 = pure ()
  | otherwise =
      case lowerMonoidSpec mon of
        LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
          withJanusType @a @e $
            withJanusType @scanAcc @e $
              let !combFn = compileLoweredCombine dEnv mon combineM
                  blkSz = assocScanSafeBlockSize blkSz0 (sizeOf (undefined :: scanAcc))
               in if blkSz < 4 || nElems <= 1
                    then do
                      (tid0, _) <- globalThreadId1D
                      whenM_ (tid0 `eq` 0) $ do
                        accRef <- emptyM dEnv >>= newRef
                        rangeM 0 (fromIntegral nElems) $ \i -> do
                          v <- readSrc i
                          inj <- injectM dEnv v
                          cur <- readRef accRef
                          nxt <- combFn cur inj
                          writeRef accRef nxt
                          fin <- finalizeM dEnv nxt
                          writeDst i fin
                    else
                      if nElems <= blkSz
                        then
                          let cap = min blkSz (nextPow2 (max 1 nElems))
                           in case someNatVal (fromIntegral cap) of
                                SomeNat pCap -> do
                                  ti <- ask
                                  let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                      nE = fromIntegral nElems :: e Int64
                                  whenM_ (bid `eq` 0) $ do
                                    inRef <- emptyM dEnv >>= newRef
                                    whenM_ (tid `lt` nE) $
                                      readSrc tid >>= injectM dEnv >>= writeRef inRef
                                    inVal <- readRef inRef
                                    accVal <- cudaWarpBlockScanAcc @scanAcc (emptyM dEnv) combFn pCap tid inVal
                                    whenM_ (tid `lt` nE) $ do
                                      fin <- finalizeM dEnv accVal
                                      writeDst tid fin
                        else case someNatVal (fromIntegral blkSz) of
                          SomeNat pCap -> do
                            let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
                                nChunks = (nElems + blkSz - 1) `div` blkSz
                                accBytes = align64 (nElems * sizeOf (undefined :: scanAcc))
                                blkBytes = align64 (nChunks * sizeOf (undefined :: scanAcc))
                                outOff = extraBaseOff
                                totOff = extraBaseOff + accBytes
                                prefOff = totOff + blkBytes
                                subScratchOff = prefOff + blkBytes
                                bufOut = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral outOff))) :: e (Ptr scanAcc)
                                totP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff))) :: e (Ptr scanAcc)
                                prefP = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral prefOff))) :: e (Ptr scanAcc)
                            ti <- ask
                            let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                                bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                                gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
                                blkE = fromIntegral blkSz :: e Int64
                                nE = fromIntegral nElems :: e Int64
                                nChunksE = fromIntegral nChunks :: e Int64
                                chunkIters = (nChunksE + gDimE - 1) `quotient` gDimE
                                lastTid = fromIntegral (blkSz - 1) :: e Int64
                            -- Phase 1: persistent-CTA per-chunk inclusive scan
                            rangeM 0 chunkIters $ \step -> do
                              let chunk = bid + step * gDimE
                              whenM_ (chunk `lt` nChunksE) $ do
                                let gIdx = chunk * blkE + tid
                                    active = (tid `lt` blkE) `land` (gIdx `lt` nE)
                                inRef <- emptyM dEnv >>= newRef
                                whenM_ active $
                                  readSrc gIdx >>= injectM dEnv >>= writeRef inRef
                                inVal <- readRef inRef
                                accVal <- cudaWarpBlockScanAcc @scanAcc (emptyM dEnv) combFn pCap tid inVal
                                whenM_ active $ JM.pokeElemOff bufOut accVal gIdx
                                whenM_ (tid `eq` lastTid) $ JM.pokeElemOff totP accVal chunk
                            syncGrid
                            -- Phase 2: recursive scan of chunk totals
                            execAssocScanAccGridCUDA @scanAcc blkSz (emptyM dEnv) combFn nChunks totOff prefOff subScratchOff env
                            syncGrid
                            -- Phase 3: grid-stride prefix propagation + finalize + post-epilogue
                            gridStride1D nElems $ \gIdx -> do
                              let chunk = gIdx `quotient` blkE
                              cur <- JM.peekElemOff bufOut gIdx
                              accRef <- newRef cur
                              whenM_ (chunk `gt` 0) $ do
                                pref <- JM.peekElemOff prefP (chunk - 1)
                                comb <- combFn pref cur
                                writeRef accRef comb
                              accV <- readRef accRef
                              fin <- finalizeM dEnv accV
                              writeDst gIdx fin

-- | Cooperative grid-wide execution of an arbitrary 'ContractionTree' (leaf
-- transposes/traces + binary contraction steps separated by 'syncGrid').
{-# INLINABLE execContractTreeGridCUDA #-}
execContractTreeGridCUDA ::
  forall sr i a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Proxy sr ->
  Hypergraph ->
  ContractSpec i a ->
  ContractionTree ->
  IM.IntMap (SomeLeafPrologue a) ->
  (e Int64 -> e a -> m ()) ->
  Int -> -- extraBaseOff
  LowerEnv m e ->
  m ()
execContractTreeGridCUDA pSR hg spec rootTree prols writeRoot extraBaseOff env = do
  _ <- go True False 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    scratchPlan = planContractScratch hg rootTree
    slotRef stId = BufScratchOff (extraBaseOff + IM.findWithDefault 0 stId (cspOffsets scratchPlan))

    readLeaf :: Int -> e Int64 -> m (e a)
    readLeaf eid idx =
      case IM.lookup eid prols of
        Just (SomeLeafPrologue _ lv expr) ->
          evalExprE (env {leIxVars = IM.insert lv idx (leIxVars env)}) expr
        Nothing ->
          case IM.lookup eid opArr of
            Just (ContractOperand opN _) -> readNodeElemE env opN idx
            Nothing -> error ("execContractTreeGridCUDA: missing operand " <> show eid)

    go :: Bool -> Bool -> Int -> ContractionTree -> m (Either Int CUDABufRef, Int, Bool)
    go isRoot deferSync st0 (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("execContractTreeGridCUDA: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          if not isRoot && rawLs == survLs
            then
              if IM.member eid prols
                then pure (Left eid, st0 + 1, False)
                else pure (Right (bufRefOfNode (leAliases env) opNode), st0 + 1, False)
            else withJanusType @a @e $ do
              let dstRef = slotRef st0
                  dstP = resolveBufRef @a env dstRef
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  rawStrides = axisStrides verts rawLs
                  outStrides = axisStrides verts survLs
                  contracted = nub [v | v <- rawLs, v `notElem` survLs]
                  cStrides = axisStrides verts contracted
                  totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
              gridStride1D nOut $ \outIdx -> do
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
                    then readLeaf eid baseSrc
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
                        v <- readLeaf eid (baseSrc + cOff)
                        cur <- readRef accRef
                        writeRef accRef (semiringAdd pSR cur v)
                      readRef accRef
                if isRoot
                  then writeRoot outIdx val
                  else JM.pokeElemOff dstP val outIdx
              unless (isRoot || deferSync) syncGrid
              pure (Right dstRef, st0 + 1, not isRoot && deferSync)
    go isRoot _ st0 (CBinary meta lTree rTree) = do
      let bothLeaves = case (lTree, rTree) of
            (CLeaf {}, CLeaf {}) -> True
            _ -> False
      (lhsSrc, st1, lDirty) <- go False bothLeaves st0 lTree
      (rhsSrc, st2, rDirty) <- go False bothLeaves st1 rTree
      when (bothLeaves && (lDirty || rDirty)) syncGrid
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          dstRef = slotRef st2
          rdL = case lhsSrc of
            Left eid -> readLeaf eid
            Right ref -> readBufRefElemE @a env ref
          rdR = case rhsSrc of
            Left eid -> readLeaf eid
            Right ref -> readBufRefElemE @a env ref
          wrO =
            if isRoot
              then writeRoot
              else \oIdx val -> withJanusType @a @e (JM.pokeElemOff (resolveBufRef @a env dstRef) val oIdx)
      gridStride1D nOut $ \idx ->
        lowerBinaryContractWithFns pSR verts meta rdL rdR wrO idx (idx + 1)
      unless isRoot syncGrid
      pure (Right dstRef, st2 + 1, False)

-- | Cooperative grid-wide execution of 'AccumStmt' list after zero-fill + syncGrid.
{-# INLINABLE execAccumStmtsGridCUDA #-}
execAccumStmtsGridCUDA ::
  forall i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
execAccumStmtsGridCUDA dEnv mon outRef env = go
  where
    go [] = pure ()
    go (s : rest) = do
      case s of
        AccumParFor sh v body -> do
          let nSrc = sixEvalSize dEnv sh
          if nSrc <= 1
            then do
              (tid0, _) <- globalThreadId1D
              whenM_ ((tid0 `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $
                execAccumBodySerialCUDA mon outRef (env {leIxVars = IM.insert v (0 :: e Int64) (leIxVars env)}) body
            else
              gridStride1D nSrc $ \j ->
                execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert v j (leIxVars env)}) body
        other -> do
          (tid0, _) <- globalThreadId1D
          whenM_ (tid0 `eq` 0) $
            execAccumBodySerialCUDA mon outRef env [other]
      unless (null rest) syncGrid
      go rest

-- | Check whether @iterStepInputName@ inside an 'NIterate' @stepBody@ is ONLY
-- ever accessed as a scalar @EIndex _ (NInput d "__iter_step" SIxUnit) _@ of
-- type 'Int64' (or not accessed at all). When @Just digs@ is returned, the
-- iteration index @t@ can be passed directly in registers via 'leScalarNodes'
-- with ZERO global @tBox@ write and ZERO @syncGrid@ per iteration!
iterStepScalarDigests :: RawNode i a -> Maybe (Set.Set Digest)
iterStepScalarDigests root =
  let (_, scDigs, addrTaken) = execState (goNode root) (Set.empty, Set.empty, False)
   in if addrTaken then Nothing else Just scDigs
  where
    markAddrTaken :: State (Set.Set Digest, Set.Set Digest, Bool) ()
    markAddrTaken = modify' (\(v, s, _) -> (v, s, True))

    goNode :: forall j b. RawNode j b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (\(vis, _, _) -> Set.member d vis)
      unless seen $ do
        modify' (\(vis, sc, at) -> (Set.insert d vis, sc, at))
        case n of
          NInput _ nm _ -> when (nm == iterStepInputName) markAddrTaken
          NFor _ _ _ body -> goExpr body
          NReindex _ _ inner -> goNode inner
          NScatter _ _ _ _ _ ix valE -> goIx ix >> goExpr valE
          NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
          NRunST _ _ (STProgram stms _) -> mapM_ goST stms
          NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
          NScan _ _ initE xs _ _ stepE -> goExpr initE >> goNode xs >> goExpr stepE
          NAssocScan _ _ _ xs -> goNode xs
          NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
          NKernelPrim _ call _ -> goHNodes (kcArgs call)
          NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs >> goNode initN
          NAnnotate _ _ inner -> goNode inner

    goHNodes :: HNodeArgs specs -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goIx = \case
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goExpr e
      _ -> pure ()

    goExpr :: forall b. RawExpr b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goExpr = \case
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goExpr x
      EBinOp _ _ x y -> goExpr x >> goExpr y
      ECmp _ _ x y -> goExpr x >> goExpr y
      ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
      EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
      ELet _ _ rhs body -> goExpr rhs >> goExpr body
      ECast _ x -> goExpr x
      ERealPart _ x -> goExpr x
      EImagPart _ x -> goExpr x
      EMkComplex _ r i -> goExpr r >> goExpr i
      EIndex _ n ix ->
        case n of
          NInput d nm SIxUnit
            | nm == iterStepInputName -> do
                case eqT @b @Int64 of
                  Just Refl -> modify' (\(vis, sc, at) -> (vis, Set.insert d sc, at))
                  Nothing -> markAddrTaken
                goIx ix
          _ -> goNode n >> goIx ix
      EReduce _ _ _ _ body -> goExpr body
      EScalarPrim _ _ args -> goHExprs args
      EAnnotate _ _ e -> goExpr e
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms res) -> mapM_ goST stms >> goExpr res
      EGuardedAffine _ _ ix _ body -> goIx ix >> goExpr body
      _ -> pure ()

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ _ body -> mapM_ goAcc body
      AccumWhen c body -> goExpr c >> mapM_ goAcc body

    goSlice :: STMTabSlice b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goSlice s =
      mapM_ goExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    goST :: STStmt -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> goNode n
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ _ body -> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ _ body -> mapM_ goST body
      STReduce _ _ _ body _ -> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

-- | Cooperative grid-wide execution of an 'NIterate' / 'ClusterIterate' loop
-- entirely on the GPU using ping-pong buffers in @extraBuf@ and @syncGrid@.
{-# INLINABLE execIterateGridCUDA #-}
execIterateGridCUDA ::
  forall steps ctxSpecs st diag a m e.
  (CmdCUDA m e, TensorScalar a) =>
  SIx steps ->
  HNodeArgs ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode st a ->
  RawNode (IxSum st diag) a ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  LowerEnv m e ->
  Maybe (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  m ()
execIterateGridCUDA steps ctxs st diag initN stepBody outPtr extraBuf env mRunPre runLoop =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @(Ptr Word8) @e $ do
        let dEnv = leDimEnv env
            nSteps = sixEvalSize dEnv steps
            stSize = sixEvalSize dEnv st
            diagSize = sixEvalSize dEnv diag
            elemB = sizeOf (undefined :: a)
            align64 x = if x <= 0 then 0 else ((x + 63) `div` 64) * 64
            bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
            initPtr = lookupNodePtr initN env
        if nSteps <= 0
          then
            gridStride1D stSize $ \i ->
              JM.peekElemOff initPtr i >>= \v -> JM.pokeElemOff outPtr v i
          else do
            let bufARaw = extraBuf
                bufBRaw = ptrAdd extraBuf (fromIntegral bufBytes)
                tBoxRaw = ptrAdd extraBuf (fromIntegral (2 * bufBytes))
                subScratch = ptrAdd extraBuf (fromIntegral (2 * bufBytes + 64))
                bufA = fromVoidPtr (toVoidPtr bufARaw) :: e (Ptr a)
                tBox = fromVoidPtr (toVoidPtr tBoxRaw) :: e (Ptr Int64)
                mStepScalarDigs = iterStepScalarDigests stepBody
                bindCtxs :: Int -> HNodeArgs cs -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Text.Text (e (Ptr Word8))
                bindCtxs _ HNNil mp = mp
                bindCtxs !k (HNCons (cn :: RawNode csh cb) rest) mp =
                  let p = lookupNodePtr cn env
                      rawP = withJanusType @cb @e (fromVoidPtr (toVoidPtr p) :: e (Ptr Word8))
                   in bindCtxs (k + 1) rest (Map.insert (iterCtxInputName k) rawP mp)
                baseInputs = bindCtxs 0 ctxs (Map.insert iterStepInputName tBoxRaw (leInputs env))
                copyStepBodyIfInput inMap dstRaw =
                  case stepBody of
                    NInput _ nm _ ->
                      let srcRaw =
                            Map.findWithDefault
                              (error ("execIterateGridCUDA: missing input " <> Text.unpack nm))
                              nm
                              inMap
                          srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr a)
                          dstP = fromVoidPtr (toVoidPtr dstRaw) :: e (Ptr a)
                       in gridStride1D (stSize + diagSize) $ \i ->
                            JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i
                    _ -> pure ()
            -- Fuse state copy (initN -> bufA) and state/step-invariant mRunPre
            -- before a SINGLE grid barrier (mRunPre never reads bufA or tBox!).
            gridStride1D stSize $ \i ->
              JM.peekElemOff initPtr i >>= \v -> JM.pokeElemOff bufA v i
            case mRunPre of
              Just runPre ->
                runPre subScratch (Map.insert iterStateInputName bufARaw baseInputs) Map.empty bufBRaw
              Nothing -> pure ()
            syncGrid
            curRef <- newRef bufARaw
            nxtRef <- newRef bufBRaw
            let stE = fromIntegral stSize :: e Int64
                diagE = fromIntegral diagSize :: e Int64
            rangeM 0 (fromIntegral nSteps) $ \t -> do
              stepScalars <- case mStepScalarDigs of
                Just digs ->
                  pure (Map.fromSet (\_ -> SomeExp t) digs)
                Nothing -> do
                  (tid0, _) <- globalThreadId1D
                  whenM_ (tid0 `eq` 0) $ JM.pokeElemOff tBox t (0 :: e Int64)
                  syncGrid
                  pure Map.empty
              curRaw <- readRef curRef
              nxtRaw <- readRef nxtRef
              let stepInputs = Map.insert iterStateInputName curRaw baseInputs
              runLoop subScratch stepInputs stepScalars nxtRaw
              copyStepBodyIfInput stepInputs nxtRaw
              syncGrid
              when (diagSize > 0) $ do
                let nxtPtr = fromVoidPtr (toVoidPtr nxtRaw) :: e (Ptr a)
                    rowOff = stE + t * diagE
                gridStride1D diagSize $ \k -> do
                  v <- JM.peekElemOff nxtPtr (stE + k)
                  JM.pokeElemOff outPtr v (rowOff + k)
              writeRef curRef nxtRaw
              writeRef nxtRef curRaw
            finRaw <- readRef curRef
            let finPtr = fromVoidPtr (toVoidPtr finRaw) :: e (Ptr a)
            gridStride1D stSize $ \i ->
              JM.peekElemOff finPtr i >>= \v -> JM.pokeElemOff outPtr v i

-- | Execute a single Classic 'SomeStage' inline inside a cooperative grid kernel.
{-# INLINABLE execStageGridCUDA #-}
execStageGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  CUDARunnerKind m e ->
  CUDACompileConfig ->
  DimEnv ->
  Int -> -- blkSz
  e (Ptr Word8) -> -- coopReduceBuf
  Int -> -- extraBaseOff
  SomeStage ->
  LowerEnv m e ->
  m ()
execStageGridCUDA _ _ _ _ _ extraBaseOff (SomeKernelStage callD call _ _) env =
  let spec = kcSpec call
   in case kpLowerCUDA spec of
        Just (CUDAKernelLowering _ body) ->
          let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
           in body extraBuf (gatherHViewsCUDA env (kcArgs call)) (gatherOutHViewsCUDA env callD (kpOutShapes spec))
        Nothing ->
          error ("execStageGridCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
execStageGridCUDA kind _ dEnv blkSz _ extraBaseOff (SomeSTMultiStage callD call _ _) env = do
  let stms = smcStmts call
      stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD (smcOuts call))
      extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
  case matchMultiBlockSTParFor dEnv stPlan IM.empty stms of
    Just (allocs, parN, pv, parBody)
      | parN >= blkSz -> do
          let bindAlloc eAcc = \case
                STNewMTab tid sh (initN :: RawNode sIx sA) ->
                  case IM.lookup tid (stmpDirectOutIds stPlan) of
                    Just outDig ->
                      eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                    Nothing ->
                      eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                _ -> eAcc
              envBound = foldl' bindAlloc env allocs
          gridStride1D parN $ \i -> do
            let envI = envBound {leIxVars = IM.insert pv i (leIxVars envBound)}
            _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf 0 envI IM.empty parBody
            pure ()
    _ -> do
      ti <- ask
      let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      whenM_ (bid `eq` 0) $
        if stStmtsHasParallel stms && blkSz > 1
          then case someNatVal (fromIntegral blkSz) of
            SomeNat pBlk -> do
              (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env IM.empty IS.empty stms
              when (stMultiOutsNeedCopy aliasedOuts (smcOuts call)) $ do
                when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) (smcOuts call)) syncBlock
                copySTMultiOutsCUDACoop aliasedOuts blkSz callD (smcOuts call) env'
          else whenM_ (tid `eq` 0) $ do
            (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env IM.empty stms
            copySTMultiOutsCUDACoop aliasedOuts 1 callD (smcOuts call) env'
execStageGridCUDA kind cfg dEnv blkSz coopReduceBuf extraBaseOff (SomeStage dig node nElems _ mTree _) env =
  case node of
    NInput {} -> pure ()
    NAnnotate _ _ inner ->
      let !srcP = lookupNodePtr inner env
          !dstP = lookupNodePtr node env
       in if nElems == 1
            then do
              (tid0, _) <- globalThreadId1D
              whenM_ (tid0 `eq` 0) $ JM.peekElemOff srcP 0 >>= \v -> JM.pokeElemOff dstP v 0
            else gridStride1D nElems $ \i -> JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i
    NFor _ _ v (body :: RawExpr elemA) ->
      withJanusType @elemA @e $ do
        let (hReds, body') = hoistExprInvariantReduces dEnv (if nElems == 1 then -1 else v) nElems body
            hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
            hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
            !sNodes = collectExprScalarNodes (Set.singleton dig) body
            outPtr = lookupNodePtr node env
        if hasGridHoist
          then do
            envPre <- preloadScalarNodes sNodes env
            let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert v 0 (leIxVars envPre)} else envPre
            envHoist <- evalHoistedReducesGridCUDA (coopReduceSlotBytes cfg) blkSz coopReduceBuf hReds envIx0
            let !fBody = compileExpr1 envHoist v body'
            gridStride1D nElems $ \i -> fBody i >>= \val -> JM.pokeElemOff outPtr val i
          else
            if hasBlockHoist
              then
                if nElems == 1
                  then do
                    ti <- ask
                    let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                        tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                    whenM_ (bid `eq` 0) $ do
                      envPre <- preloadScalarNodes sNodes env
                      envHoist <- evalHoistedReducesCUDA blkSz hReds (envPre {leIxVars = IM.insert v 0 (leIxVars envPre)})
                      whenM_ (tx `eq` 0) $ do
                        val <- evalExprE envHoist body'
                        JM.pokeElemOff outPtr val 0
                  else
                    if nElems <= blkSz
                      then do
                        ti <- ask
                        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                        whenM_ (bid `eq` 0) $ do
                          envPre <- preloadScalarNodes sNodes env
                          envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                          let !fBody = compileExpr1 envHoist v body'
                          gridStride1D nElems $ \i -> fBody i >>= \val -> JM.pokeElemOff outPtr val i
                      else do
                        envPre <- preloadScalarNodes sNodes env
                        envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                        let !fBody = compileExpr1 envHoist v body'
                        gridStride1D nElems $ \i -> fBody i >>= \val -> JM.pokeElemOff outPtr val i
              else
                if nElems == 1
                  then do
                    (tid0, _) <- globalThreadId1D
                    whenM_ (tid0 `eq` 0) $ do
                      val <- evalExprE (env {leIxVars = IM.insert v 0 (leIxVars env)}) body
                      JM.pokeElemOff outPtr val 0
                  else do
                    envPre <- preloadScalarNodes sNodes env
                    let !fBody = compileExpr1 envPre v body
                    gridStride1D nElems $ \i -> fBody i >>= \val -> JM.pokeElemOff outPtr val i
    NReindex _ morph inner ->
      cudaReindexKernel nElems dEnv morph (lookupNodePtr inner env) (lookupNodePtr node env)
    NScatter _ mon _ sj v dstIx (valE :: RawExpr scA) ->
      withJanusType @scA @e $ do
        let outP = lookupNodePtr node env
            nSrc = sixEvalSize dEnv sj
        z <- evalMonoidEmptyValE dEnv mon
        gridStride1D nElems $ \k -> JM.pokeElemOff outP z k
        syncGrid
        if nSrc <= 1
          then do
            (tid0, _) <- globalThreadId1D
            whenM_ ((tid0 `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $ do
              let env1 = env {leIxVars = IM.insert v (0 :: e Int64) (leIxVars env)}
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              cur <- JM.peekElemOff outP dstOrd
              nxt <- evalMonoidCombineValE dEnv mon cur val
              JM.pokeElemOff outP nxt dstOrd
          else do
            let !fIx = compileIx1 env v dstIx
                !fVal = compileExpr1 env v valE
            gridStride1D nSrc $ \j -> do
              dstOrd <- fIx j
              val <- fVal j
              monoidSpecAtomicUpdate dEnv mon (ptrIndex outP dstOrd) val
    NRunAccum _ mon _ (AccumProgram (stms :: [AccumStmt accI accA])) ->
      withJanusType @accA @e $ do
        let outRef = bufRefOfNode (leAliases env) node
            outP = resolveBufRef @accA env outRef
        z <- evalMonoidEmptyValE dEnv mon
        gridStride1D nElems $ \k -> JM.pokeElemOff outP z k
        syncGrid
        execAccumStmtsGridCUDA dEnv mon outRef env stms
    NRunST _ _ (STProgram stms resId) -> do
      let stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
          extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      case matchMultiBlockSTParFor dEnv stPlan IM.empty stms of
        Just (allocs, parN, pv, parBody)
          | parN >= blkSz -> do
              let bindAlloc eAcc = \case
                    STNewMTab tid sh (initN :: RawNode sIx sA) ->
                      case IM.lookup tid (stmpDirectOutIds stPlan) of
                        Just outDig ->
                          eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                        Nothing ->
                          eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                    _ -> eAcc
                  envBound = foldl' bindAlloc env allocs
              gridStride1D parN $ \i -> do
                let envI = envBound {leIxVars = IM.insert pv i (leIxVars envBound)}
                _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf 0 envI IM.empty parBody
                pure ()
        _ -> do
          ti <- ask
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          whenM_ (bid `eq` 0) $
            if stStmtsHasParallel stms && blkSz > 1
              then case someNatVal (fromIntegral blkSz) of
                SomeNat pBlk -> do
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env IM.empty IS.empty stms
                  unless (IS.member resId aliasedOuts) $ do
                    when (IS.member resId (stDirtyW endSt)) syncBlock
                    copyMTabCUDACoop blkSz resId (lookupNodePtr node env') env' nElems
              else whenM_ (tid `eq` 0) $ do
                (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env IM.empty stms
                unless (IS.member resId aliasedOuts) $
                  copyMTabCUDACoop 1 resId (lookupNodePtr node env') env' nElems
    NRunSTOut _ call _ ->
      let callD = smcDigest call
       in execStageGridCUDA kind cfg dEnv blkSz coopReduceBuf extraBaseOff (SomeSTMultiStage callD call [] 0) env
    NScan _ _ initE xs cVar xVar stepE -> do
      (tid0, _) <- globalThreadId1D
      whenM_ (tid0 `eq` 0) $
        cudaScanSerialKernel nElems initE (lookupNodePtr xs env) (lookupNodePtr node env) cVar xVar stepE env
    NAssocScan _ mon _ (xs :: RawNode scanI scanA) ->
      let srcP = lookupNodePtr xs env
          dstP = lookupNodePtr node env
       in execAssocScanGridCUDA @scanA
            dEnv
            blkSz
            mon
            nElems
            (JM.peekElemOff srcP)
            (\i v -> JM.pokeElemOff dstP v i)
            extraBaseOff
            env
    NContract _ (SomeSemiring (pSR :: Proxy sr)) spec ->
      let hg = fromContractSpec dEnv spec
          tree = case mTree of
            Just t -> t
            Nothing -> error "execStageGridCUDA: missing ContractionTree"
          outP = lookupNodePtr node env
       in execContractTreeGridCUDA pSR hg spec tree IM.empty (\i v -> JM.pokeElemOff outP v i) extraBaseOff env
    NKernelPrim _ call _ ->
      let spec = kcSpec call
       in case kpLowerCUDA spec of
            Just (CUDAKernelLowering _ body) ->
              let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
               in body extraBuf (gatherHViewsCUDA env (kcArgs call)) (gatherOutHViewsCUDA env (kcDigest call) (kpOutShapes spec))
            Nothing ->
              error ("execStageGridCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
    NIterate _ steps ctxs st diag initN stepBody ->
      let stepPlanRaw = scheduleNode (cudaPlanConfig cfg) dEnv stepBody
          stepPlan0 = prepareScheduledPlanCUDA cfg dEnv stepPlanRaw
          varIns = Set.fromList [iterStepInputName, iterStateInputName]
          isActiveStage (SomeStage _ (NInput {}) _ _ _ _) = False
          isActiveStage _ = True
          (mPrePlan, loopPlan) = case splitScheduledPlanInvariant varIns stepPlan0 of
            Just (preP, lpP, _)
              | any isActiveStage (spStages preP) -> (Just preP, lpP)
              | otherwise -> (Nothing, lpP)
            Nothing -> (Nothing, stepPlan0)
          runSubPlan sp subScratch inMap scNodes rootOut =
            let subEnv =
                  LowerEnv
                    { leDimEnv = dEnv,
                      leInputs = inMap,
                      leScratch = subScratch,
                      leSlots = spSlots sp,
                      leAliases = Map.empty,
                      leRootDigest = spRootDigest sp,
                      leRootOut = rootOut,
                      leExtraOuts = Map.empty,
                      leLayouts = Map.empty,
                      leLayoutDims = Map.empty,
                      leIxVars = IM.empty,
                      leScalarVars = IM.empty,
                      leScalarNodes = scNodes,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
             in execPlanGridCUDA kind cfg dEnv blkSz coopReduceBuf sp subEnv
          extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
       in execIterateGridCUDA
            steps
            ctxs
            st
            diag
            initN
            stepBody
            (lookupNodePtr node env)
            extraBuf
            env
            (fmap runSubPlan mPrePlan)
            (runSubPlan loopPlan)

-- | Whether a 'ContractionTree' lowers via 'execContractTreeGridCUDA' as a
-- single @gridStride1D nOut@ pass with ZERO internal @syncGrid@ and ZERO extra
-- scratch buffer usage.
contractTreeIsSingleGridStep :: ContractSpec i a -> ContractionTree -> Bool
contractTreeIsSingleGridStep spec tree =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      leafRaw (CLeaf eid survLs) =
        case IM.lookup eid opArr of
          Just (ContractOperand _ rawLs) -> rawLs == survLs
          Nothing -> False
      leafRaw _ = False
   in case tree of
        CLeaf {} -> True
        CBinary _ l r -> leafRaw l && leafRaw r

-- | Physical memory region touched by a cooperative grid stage/cluster, used
-- for exact RAW / WAR / WAW hazard detection and minimum-barrier wavefront
-- scheduling. The trailing @Int@ on buffer regions records element byte size
-- (or @0@ when unknown) so same-index pointwise WAR / WAW reuse can be proven
-- thread-local.
data GridMemRegion
  = GMRScratch !Int !Int !Int
  | GMROutWhole !Digest !Int
  | GMROutSlice !Int !Int !Int !Int
  | GMROutAll !Int
  | GMRCoopRed
  deriving (Eq, Ord, Show)

gridRegionsOverlap :: GridMemRegion -> GridMemRegion -> Bool
gridRegionsOverlap (GMRScratch a1 a2 _) (GMRScratch b1 b2 _) = a1 < b2 && b1 < a2
gridRegionsOverlap (GMROutWhole d1 _) (GMROutWhole d2 _) = d1 == d2
gridRegionsOverlap (GMROutAll i1) (GMROutAll i2) = i1 == i2
gridRegionsOverlap (GMROutAll i1) (GMROutSlice i2 _ _ _) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 _ _ _) (GMROutAll i2) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 a1 a2 _) (GMROutSlice i2 b1 b2 _) = i1 == i2 && a1 < b2 && b1 < a2
gridRegionsOverlap GMRCoopRed GMRCoopRed = True
gridRegionsOverlap _ _ = False

gridRegionSameLayout :: GridMemRegion -> GridMemRegion -> Bool
gridRegionSameLayout (GMRScratch a1 a2 eb1) (GMRScratch b1 b2 eb2) =
  a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutWhole d1 eb1) (GMROutWhole d2 eb2) =
  d1 == d2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutSlice i1 a1 a2 eb1) (GMROutSlice i2 b1 b2 eb2) =
  i1 == i2 && a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout _ _ = False

anyRegionOverlap :: [GridMemRegion] -> [GridMemRegion] -> Bool
anyRegionOverlap rs1 rs2 = any (\r1 -> any (gridRegionsOverlap r1) rs2) rs1

data GridStageAccess = GridStageAccess
  { gsaReadDigs :: !(Map.Map Digest GridMemRegion),
    gsaWriteDigs :: !(Map.Map Digest GridMemRegion),
    gsaExtraReads :: ![GridMemRegion],
    gsaExtraWrites :: ![GridMemRegion],
    gsaPointwiseN :: !(Maybe Int),
    gsaLocalReadDigs :: !(Set.Set Digest),
    gsaThread0Only :: !Bool,
    gsaBlock0Only :: !Bool
  }

-- | True iff EVERY reference to canonical digest @targetDig@ inside @expr@ is
-- a direct same-index read @EIndex _ srcNode (RIxVar ixVar _)@ outside any
-- 'EReduce' / 'ERunSTScalar'.
exprReadsDigestOnlyAtVar :: Map.Map Digest Digest -> Digest -> Int -> RawExpr a -> Bool
exprReadsDigestOnlyAtVar aliases targetDig ixVar = goE
  where
    resolveA = resolveSpecAlias aliases
    goH :: HExprArgs ts -> Bool
    goH HANil = True
    goH (HACons e rest) = goE e && goH rest
    ixHasNoTarget :: IxExpr k -> Bool
    ixHasNoTarget = \case
      RIxPair a b -> ixHasNoTarget a && ixHasNoTarget b
      RIxFst p -> ixHasNoTarget p
      RIxSnd p -> ixHasNoTarget p
      RIxInL _ a -> ixHasNoTarget a
      RIxInR _ b -> ixHasNoTarget b
      RIxTag _ a -> ixHasNoTarget a
      RIxUntag a -> ixHasNoTarget a
      RIxApplyIso _ a -> ixHasNoTarget a
      RIxApplyPrism _ a -> ixHasNoTarget a
      RIxFromOrd _ e -> exprHasNoTarget e
      _ -> True
    exprHasNoTarget :: RawExpr b -> Bool
    exprHasNoTarget = \case
      EIndex _ n ix -> resolveA (rawNodeDigest n) /= targetDig && ixHasNoTarget ix
      EOrd _ ix -> ixHasNoTarget ix
      EUnOp _ _ x -> exprHasNoTarget x
      EBinOp _ _ x y -> exprHasNoTarget x && exprHasNoTarget y
      ECmp _ _ x y -> exprHasNoTarget x && exprHasNoTarget y
      ESelect _ c t f -> exprHasNoTarget c && exprHasNoTarget t && exprHasNoTarget f
      EIf _ c t f -> exprHasNoTarget c && exprHasNoTarget t && exprHasNoTarget f
      ELet _ _ r b -> exprHasNoTarget r && exprHasNoTarget b
      ECast _ x -> exprHasNoTarget x
      ERealPart _ x -> exprHasNoTarget x
      EImagPart _ x -> exprHasNoTarget x
      EMkComplex _ r i -> exprHasNoTarget r && exprHasNoTarget i
      EReduce _ _ _ _ b -> exprHasNoTarget b
      EScalarPrim _ _ args -> hNoTarget args
      EAnnotate _ _ x -> exprHasNoTarget x
      EReadMTab _ _ _ ix -> ixHasNoTarget ix
      ERunSTScalar {} -> False
      EGuardedAffine _ _ ix _ b -> ixHasNoTarget ix && exprHasNoTarget b
      _ -> True
    hNoTarget :: HExprArgs ts -> Bool
    hNoTarget HANil = True
    hNoTarget (HACons e rest) = exprHasNoTarget e && hNoTarget rest
    goE :: RawExpr b -> Bool
    goE = \case
      EIndex _ n ix
        | resolveA (rawNodeDigest n) == targetDig ->
            case ix of
              RIxVar v _ -> v == ixVar
              _ -> False
        | otherwise -> ixHasNoTarget ix
      EOrd _ ix -> ixHasNoTarget ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x && goE y
      ECmp _ _ x y -> goE x && goE y
      ESelect _ c t f -> goE c && goE t && goE f
      EIf _ c t f -> goE c && goE t && goE f
      ELet _ _ r b -> goE r && goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r && goE i
      EReduce _ _ _ _ b -> exprHasNoTarget b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> ixHasNoTarget ix
      ERunSTScalar {} -> False
      EGuardedAffine _ _ ix _ b -> ixHasNoTarget ix && goE b
      _ -> True

-- | Classify the hazard edge from earlier item @a@ to later item @b@:
-- @2@ = hard edge (requires 'syncGrid' between @a@ and @b@),
-- @1@ = soft thread-local edge (same wave allowed, must keep @a@ before @b@),
-- @0@ = completely independent.
gridHazardKind :: GridStageAccess -> GridStageAccess -> Int
gridHazardKind a b =
  let allW_a = Map.elems (gsaWriteDigs a) <> gsaExtraWrites a
      allR_a = Map.elems (gsaReadDigs a) <> gsaExtraReads a
      allW_b = Map.elems (gsaWriteDigs b) <> gsaExtraWrites b
      allR_b = Map.elems (gsaReadDigs b) <> gsaExtraReads b
      anyHazard =
        anyRegionOverlap allW_a allR_b
          || anyRegionOverlap allR_a allW_b
          || anyRegionOverlap allW_a allW_b
   in if not anyHazard
        then 0
        else
          if gsaThread0Only a && gsaThread0Only b
            then 1
            else
              let extraHazard =
                    anyRegionOverlap (gsaExtraWrites a) allR_b
                      || anyRegionOverlap allW_a (gsaExtraReads b)
                      || anyRegionOverlap (gsaExtraReads a) allW_b
                      || anyRegionOverlap allR_a (gsaExtraWrites b)
                      || anyRegionOverlap (gsaExtraWrites a) allW_b
                      || anyRegionOverlap allW_a (gsaExtraWrites b)
               in if extraHazard
                    then 2
                    else
                      let samePt = case (gsaPointwiseN a, gsaPointwiseN b) of
                            (Just na, Just nb) -> na == nb && na > 1
                            _ -> False
                          checkPairs f ps1 ps2 =
                            foldl
                              ( \acc p1 ->
                                  if acc == 2
                                    then 2
                                    else foldl (\acc2 p2 -> max acc2 (f p1 p2)) acc ps2
                              )
                              0
                              ps1
                          wA = Map.toList (gsaWriteDigs a)
                          rA = Map.toList (gsaReadDigs a)
                          wB = Map.toList (gsaWriteDigs b)
                          rB = Map.toList (gsaReadDigs b)
                          rawH =
                            checkPairs
                              ( \(dA, r1) (dB, r2) ->
                                  if not (gridRegionsOverlap r1 r2)
                                    then 0
                                    else
                                      if samePt && dA == dB && Set.member dB (gsaLocalReadDigs b) && gridRegionSameLayout r1 r2
                                        then 1
                                        else 2
                              )
                              wA
                              rB
                          warH =
                            if rawH == 2
                              then 2
                              else
                                checkPairs
                                  ( \(dA, r1) (_, r2) ->
                                      if not (gridRegionsOverlap r1 r2)
                                        then 0
                                        else
                                          if samePt && Set.member dA (gsaLocalReadDigs a) && gridRegionSameLayout r1 r2
                                            then 1
                                            else 2
                                  )
                                  rA
                                  wB
                          wawH =
                            if max rawH warH == 2
                              then 2
                              else
                                checkPairs
                                  ( \(_, r1) (_, r2) ->
                                      if not (gridRegionsOverlap r1 r2)
                                        then 0
                                        else
                                          if samePt && gridRegionSameLayout r1 r2
                                            then 1
                                            else 2
                                  )
                                  wA
                                  wB
                       in max rawH (max warH wawH)

-- | Partition an ordered list of @(item, GridStageAccess)@ into minimum-barrier
-- wavefronts preserving every RAW / WAR / WAW dependency and keeping
-- same-index thread-local pointwise and @tid0 == 0@ producer->consumer pairs
-- in the same wave.
scheduleGridWaves :: [(a, GridStageAccess)] -> [[(a, GridStageAccess)]]
scheduleGridWaves [] = []
scheduleGridWaves items =
  let indexed = zip [0 :: Int ..] items
      go [] accWaves = accWaves
      go ((j, (_, accJ)) : rest) accWaves =
        let wj =
              foldl
                ( \best (i, (_, accI)) ->
                    let wi = IM.findWithDefault 0 i accWaves
                     in case gridHazardKind accI accJ of
                          2 -> max best (wi + 1)
                          1 -> max best wi
                          _ -> best
                )
                0
                (take j indexed)
         in go rest (IM.insert j wj accWaves)
      waveMap = go indexed IM.empty
      grouped =
        foldl
          (\mp (idx, pair) -> IM.insertWith (\new old -> old <> new) (IM.findWithDefault 0 idx waveMap) [pair] mp)
          IM.empty
          indexed
   in map snd (IM.toAscList grouped)

isMultiBlockSTPar :: DimEnv -> Int -> STMTabPlan -> IM.IntMap SomeSTInit -> [STStmt] -> Bool
isMultiBlockSTPar dEnv blkSz stPlan inits stms =
  case matchMultiBlockSTParFor dEnv stPlan inits stms of
    Just (_, parN, _, _) -> parN >= blkSz
    Nothing -> False

stageGridAccess ::
  forall m e.
  DimEnv ->
  Int -> -- blkSz
  Int -> -- extraBaseOff
  Map.Map Digest Int -> -- elemBytesMap
  ScheduledPlan ->
  LowerEnv m e ->
  SomeStage ->
  GridStageAccess
stageGridAccess dEnv blkSz extraBaseOff elemBytesMap plan env stg =
  let slots = spSlots plan
      resolveReg isWrite d =
        let eb = Map.findWithDefault 0 d elemBytesMap
         in case Map.lookup d slots of
              Just sl
                | bsSizeBytes sl > 0 -> Just (GMRScratch (bsOffsetBytes sl) (bsOffsetBytes sl + bsSizeBytes sl) eb)
              _
                | d == leRootDigest env || Map.member d (leExtraOuts env) -> Just (GMROutWhole d eb)
                | isWrite -> Just (GMROutWhole d eb)
                | otherwise -> Nothing
      readDigSet = stageReadDigests stg
      writeDigsList = [d | (d, _, _) <- stageOutputs stg]
      readMap = Map.fromList [(d, r) | d <- Set.toList readDigSet, Just r <- [resolveReg False d]]
      writeMap = Map.fromList [(d, r) | d <- writeDigsList, Just r <- [resolveReg True d]]
      exB = stageExtraScratch stg
      extraRegionUnbounded = GMRScratch extraBaseOff (maxBound `div` 2) 0
      extraRegion = if exB > 0 then [GMRScratch extraBaseOff (extraBaseOff + exB) 0] else []
      (exR, exW, mPtN, locReads, t0Only, b0Only) = case stg of
        SomeKernelStage {} -> ([extraRegionUnbounded], [extraRegionUnbounded], Nothing, Set.empty, False, False)
        SomeSTMultiStage callD call _ _ ->
          let stms = smcStmts call
              stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD (smcOuts call))
           in (extraRegion, extraRegion, Nothing, Set.empty, not (stStmtsHasParallel stms), not (isMultiBlockSTPar dEnv blkSz stPlan IM.empty stms))
        SomeStage dig node nElems _ mTree _ -> case node of
          NAnnotate _ _ inner ->
            let rd = rawNodeDigest inner
             in ([], [], if nElems > 1 then Just nElems else Nothing, Set.singleton rd, nElems == 1, nElems <= blkSz)
          NFor _ _ v body ->
            let (hReds, _) = hoistExprInvariantReduces dEnv (if nElems == 1 then -1 else v) nElems body
                hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
                hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
                sNodes = collectExprScalarNodes (Set.singleton dig) body
             in if hasGridHoist
                  then ([GMRCoopRed], [GMRCoopRed], Nothing, Set.empty, False, False)
                  else
                    if hasBlockHoist
                      then ([], [], if nElems > 1 then Just nElems else Nothing, Set.empty, False, nElems <= blkSz)
                      else
                        let locSet =
                              if nElems > 1
                                then
                                  Set.filter
                                    (\d -> Map.notMember d sNodes && exprReadsDigestOnlyAtVar Map.empty d v body)
                                    (Map.keysSet readMap)
                                else Set.empty
                         in ([], [], if nElems > 1 then Just nElems else Nothing, locSet, nElems == 1, nElems <= blkSz)
          NReindex {} -> ([], [], Nothing, Set.empty, nElems == 1, nElems <= blkSz)
          NScan {} -> ([], [], Nothing, Set.empty, True, True)
          NAssocScan _ mon _ _ ->
            let safeBlk = assocScanSafeBlockSize blkSz (monoidSpecAccBytes mon)
             in (extraRegion, extraRegion, Nothing, Set.empty, False, nElems <= safeBlk)
          NRunST _ _ (STProgram stms resId) ->
            let stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
             in (extraRegion, extraRegion, Nothing, Set.empty, not (stStmtsHasParallel stms), not (isMultiBlockSTPar dEnv blkSz stPlan IM.empty stms))
          NRunSTOut _ call _ ->
            let callD = smcDigest call
                stms = smcStmts call
                stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD (smcOuts call))
             in (extraRegion, extraRegion, Nothing, Set.empty, not (stStmtsHasParallel stms), not (isMultiBlockSTPar dEnv blkSz stPlan IM.empty stms))
          NContract _ _ spec ->
            let singleStep = maybe False (contractTreeIsSingleGridStep spec) mTree
                eR = if singleStep then [] else extraRegion
                eW = if singleStep then [] else extraRegion
             in (eR, eW, if nElems > 1 then Just nElems else Nothing, Set.empty, singleStep && nElems == 1, singleStep && nElems <= blkSz)
          NKernelPrim {} -> ([extraRegionUnbounded], [extraRegionUnbounded], Nothing, Set.empty, False, False)
          NIterate {} -> ([extraRegionUnbounded, GMRCoopRed], [extraRegionUnbounded, GMRCoopRed], Nothing, Set.empty, False, False)
          _ -> (extraRegion, extraRegion, Nothing, Set.empty, False, False)
   in GridStageAccess
        { gsaReadDigs = readMap,
          gsaWriteDigs = writeMap,
          gsaExtraReads = exR,
          gsaExtraWrites = exW,
          gsaPointwiseN = mPtN,
          gsaLocalReadDigs = locReads,
          gsaThread0Only = t0Only,
          gsaBlock0Only = b0Only
        }

-- | Execute an entire Classic 'ScheduledPlan' inline inside one cooperative grid
-- kernel using minimum-barrier wavefront scheduling (inserting 'syncGrid' only
-- across true RAW / WAR / WAW memory hazards, and collapsing contiguous
-- block-0-only wavefront runs into a single @blockIdx.x == 0@ section with
-- fast CTA 'syncBlock' barriers).
{-# INLINABLE execPlanGridCUDA #-}
execPlanGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  CUDARunnerKind m e ->
  CUDACompileConfig ->
  DimEnv ->
  Int -> -- blkSz
  e (Ptr Word8) -> -- coopReduceBuf
  ScheduledPlan ->
  LowerEnv m e ->
  m ()
execPlanGridCUDA kind cfg dEnv blkSz coopReduceBuf plan env =
  let interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      isInStg (SomeStage _ (NInput {}) _ _ _ _) = True
      isInStg _ = False
      activeStages = filter (not . isInStg) (spStages plan)
      elemBytesMap =
        Map.fromList [(d, eB) | stg <- spStages plan, (d, _, eB) <- stageOutputs stg]
      waves =
        scheduleGridWaves
          [(stg, stageGridAccess dEnv blkSz extraBaseOff elemBytesMap plan env stg) | stg <- activeStages]
      runOne stg = execStageGridCUDA kind cfg dEnv blkSz coopReduceBuf extraBaseOff stg env
      isB0Wave w = not (null w) && all (gsaBlock0Only . snd) w
      goWaves [] = pure ()
      goWaves ws@(w : rest)
        | isB0Wave w =
            let (b0Runs, afterB0) = span isB0Wave ws
             in if length b0Runs >= 2
                  then do
                    ti <- ask
                    let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                    whenM_ (bid `eq` 0) $
                      let goB [] = pure ()
                          goB [bw] = mapM_ (runOne . fst) bw
                          goB (bw : bRest) = do
                            mapM_ (runOne . fst) bw
                            syncBlock
                            goB bRest
                       in goB b0Runs
                    unless (null afterB0) syncGrid
                    goWaves afterB0
                  else do
                    mapM_ (runOne . fst) w
                    unless (null rest) syncGrid
                    goWaves rest
        | otherwise = do
            mapM_ (runOne . fst) w
            unless (null rest) syncGrid
            goWaves rest
   in goWaves waves

-- | Execute a single ILP 'FusedCluster' inline inside a cooperative grid kernel.
{-# INLINABLE execClusterGridCUDA #-}
execClusterGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  CUDARunnerKind m e ->
  CUDACompileConfig ->
  DimEnv ->
  Int -> -- blkSz
  e (Ptr Word8) -> -- coopReduceBuf
  Int -> -- stepExtraOff
  FusedCluster ->
  LowerEnv m e ->
  m ()
execClusterGridCUDA kind cfg dEnv blkSz coopReduceBuf stepExtraOff cl env =
  case cl of
    ClusterFor _ _ nElems ixVar bindings -> do
      let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
          !sNodes = collectBindingsScalarNodes writtenDigs bindings
          (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
          hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
          hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
      if hasGridHoist
        then do
          envPre <- preloadScalarNodes sNodes env
          let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixVar 0 (leIxVars envPre)} else envPre
          envHoist <- evalHoistedReducesGridCUDA (coopReduceSlotBytes cfg) blkSz coopReduceBuf hReds envIx0
          let !fBs = compileClusterBindings envHoist (IM.singleton ixVar id) IM.empty id bindings'
          gridStride1D nElems fBs
        else
          if hasBlockHoist
            then
              if nElems == 1
                then do
                  ti <- ask
                  let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                  whenM_ (bid `eq` 0) $ do
                    envPre <- preloadScalarNodes sNodes env
                    envHoist <- evalHoistedReducesCUDA blkSz hReds (envPre {leIxVars = IM.insert ixVar 0 (leIxVars envPre)})
                    whenM_ (tx `eq` 0) $ do
                      let !fBs = compileClusterBindings envHoist (IM.singleton ixVar id) IM.empty id bindings'
                      fBs (0 :: e Int64)
                else
                  if nElems <= blkSz
                    then do
                      ti <- ask
                      let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      whenM_ (bid `eq` 0) $ do
                        envPre <- preloadScalarNodes sNodes env
                        envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                        let !fBs = compileClusterBindings envHoist (IM.singleton ixVar id) IM.empty id bindings'
                        gridStride1D nElems fBs
                    else do
                      envPre <- preloadScalarNodes sNodes env
                      envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                      let !fBs = compileClusterBindings envHoist (IM.singleton ixVar id) IM.empty id bindings'
                      gridStride1D nElems fBs
            else
              if nElems == 1
                then do
                  (tid0, _) <- globalThreadId1D
                  whenM_ (tid0 `eq` 0) $ do
                    let !fBs = compileClusterBindings env (IM.singleton ixVar id) IM.empty id bindings
                    fBs (0 :: e Int64)
                else do
                  envPre <- preloadScalarNodes sNodes env
                  let !fBs = compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings
                  gridStride1D nElems fBs
    ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps ->
      let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
          !sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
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
                          innerDimE = fromIntegral innerDim :: e Int64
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
                                    (IM.fromList [(sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colVar, sfSnd)])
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
                          syncBlock
    ClusterScanSeq _ _ nElems ixVar steps -> do
      (tid0, _) <- globalThreadId1D
      whenM_ (tid0 `eq` 0) $ do
        let indexedSteps = zip [0 :: Int ..] steps
            initRefOne = \case
              SomeSeqScan _ _ _ _ _ (initE :: RawExpr scA) _ _ _ _ ->
                withJanusType @scA @e (evalExprE env initE >>= fmap SomeCUDAScanRef . newRef)
              SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr scA) ->
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @scAcc @e $ do
                      v0 <- emptyM dEnv
                      SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0
            stepOne _ curEnv _ [] = pure curEnv
            stepOne i curEnv refMap ((idx, st) : rest) = case st of
              SeqStepBind b -> evalClusterBindings curEnv i [b] >>= \e' -> stepOne i e' refMap rest
              SeqStepScan op -> case (op, refMap IM.! idx) of
                (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref m e b))
                  | Just Refl <- eqT @scA @b ->
                      withJanusType @b @e $ do
                        c <- readRef r
                        x <- evalExprE curEnv inE
                        nxt <- evalExprE (curEnv {leScalarVars = IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars curEnv))}) stepE
                        writeRef r nxt
                        when isMan $ writeDigestElemE @b curEnv dig nxt i
                        stepOne i (curEnv {leScalarVars = IM.insert sVar (SomeExp nxt) (leScalarVars curEnv)}) refMap rest
                (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref m e scAcc))
                  | Just Refl <- eqT @scA @scB ->
                      withJanusType @scAcc @e $
                        withJanusType @scA @e $ do
                          x <- evalExprE curEnv inE
                          cur <- readRef r
                          inj <- injectM x
                          nxt <- combineM cur inj
                          writeRef r nxt
                          nxtBound <- readRef r
                          fin <- finalizeM nxtBound
                          when isMan $ writeDigestElemE @scA curEnv dig fin i
                          stepOne i (curEnv {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars curEnv)}) refMap rest
                _ -> error "execClusterGridCUDA: scan ref type mismatch"
        refMap <-
          fmap (IM.fromList . concat) $
            mapM
              ( \(idx, st) -> case st of
                  SeqStepScan op -> (\r -> [(idx, r)]) <$> initRefOne op
                  SeqStepBind _ -> pure []
              )
              indexedSteps
        rangeM 0 (fromIntegral nElems) $ \i -> do
          let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
          _ <- stepOne i env0 refMap indexedSteps
          pure ()
    ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs mPostUnpack _ ->
      let readSrc gIdx = do
            let env0 = env {leIxVars = IM.insert ixVar gIdx (leIxVars env)}
            env1 <- evalClusterBindings env0 gIdx preBs
            evalExprE env1 inE
          writeDst gIdx fin = do
            when isMan $ writeDigestElemE @elemA env dig fin gIdx
            let env1 =
                  env
                    { leIxVars = IM.insert ixVar gIdx (leIxVars env),
                      leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)
                    }
            env2 <- evalClusterBindings env1 gIdx postBs
            case mPostUnpack of
              Nothing -> pure ()
              Just (innerK, uIxVar, uBs) ->
                let kE = fromIntegral innerK
                    baseU = gIdx * kE
                 in rangeM 0 kE $ \u -> do
                      let idxU = baseU + u
                          envU = env2 {leIxVars = IM.insert uIxVar idxU (leIxVars env2)}
                      _ <- evalClusterBindings envU idxU uBs
                      pure ()
       in execAssocScanGridCUDA @elemA dEnv blkSz mon nElems readSrc writeDst stepExtraOff env
    ClusterScatter _ _ nSrc srcVar preBs scats -> do
      let initScat :: SomeScatterOp -> m ()
          initScat (SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scA)) =
            withJanusType @scA @e $ do
              let physDst = digestPhysicalSize env sDig nDst
                  outP = lookupDigestPtr @scA sDig env
              z <- evalMonoidEmptyValE dEnv sMon
              gridStride1D physDst $ \k -> JM.pokeElemOff outP z k
          applyScat :: LowerEnv m e -> SomeScatterOp -> m ()
          applyScat env1 (SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scA)) =
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              if nSrc <= 1
                then serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                else atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
      mapM_ initScat scats
      syncGrid
      if nSrc <= 1
        then do
          (tid0, _) <- globalThreadId1D
          whenM_ ((tid0 `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $ do
            let env0 = env {leIxVars = IM.insert srcVar (0 :: e Int64) (leIxVars env)}
            env1 <- evalClusterBindings env0 (0 :: e Int64) preBs
            mapM_ (applyScat env1) scats
        else
          gridStride1D nSrc $ \j -> do
            let env0 = env {leIxVars = IM.insert srcVar j (leIxVars env)}
            env1 <- evalClusterBindings env0 j preBs
            mapM_ (applyScat env1) scats
    ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ->
      let hg = fromContractSpec dEnv spec
          writeRoot outIdx val = do
            when isMan $ writeDigestElemE env dig val outIdx
            let env1 =
                  env
                    { leIxVars = IM.insert ixVar outIdx (leIxVars env),
                      leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                    }
            _ <- evalClusterBindings env1 outIdx postBs
            pure ()
       in execContractTreeGridCUDA pSR hg spec tree prols writeRoot stepExtraOff env
    ClusterRunAccum _ dig mon _ nElems _ (AccumProgram (stms :: [AccumStmt accI accA])) ->
      withJanusType @accA @e $ do
        let physN = digestPhysicalSize env dig nElems
            outP = lookupDigestPtr @accA dig env
        z <- evalMonoidEmptyValE dEnv mon
        gridStride1D physN $ \k -> JM.pokeElemOff outP z k
        syncGrid
        execAccumStmtsGridCUDA dEnv mon (BufDigest dig) env stms
    ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ -> do
      let directCand = if isMan && isNothing (digestLayoutInfo env dig) then IM.singleton resId dig else IM.empty
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      case matchMultiBlockSTParFor dEnv stPlan inits stms of
        Just (allocs, parN, pv, parBody)
          | parN >= blkSz && null postBs -> do
              let bindAlloc eAcc = \case
                    STNewMTab tid sh (initN :: RawNode sIx sA) ->
                      case IM.lookup tid (stmpDirectOutIds stPlan) of
                        Just outDig ->
                          eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                        Nothing ->
                          eAcc {leSTMTabs = IM.insert tid (SomeMTabPtr sh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                    _ -> eAcc
                  envBound = foldl' bindAlloc env allocs
              gridStride1D parN $ \i -> do
                let envI = envBound {leIxVars = IM.insert pv i (leIxVars envBound)}
                _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf 0 envI IM.empty parBody
                pure ()
        _ -> do
          ti <- ask
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          whenM_ (bid `eq` 0) $
            if stStmtsHasParallel stms && blkSz > 1
              then case someNatVal (fromIntegral blkSz) of
                SomeNat pBlk -> do
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                  let needMan = isMan && not (IS.member resId aliasedOuts)
                  when (needMan || not (null postBs)) $ do
                    when (IS.member resId (stDirtyW endSt) || (not (null postBs) && not (IS.null (stDirtyW endSt)))) syncBlock
                    copyMTabCUDAWithPostCoop @stA blkSz resId dig sVar needMan ixVar postBs env' nElems
              else whenM_ (tid `eq` 0) $ do
                (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
                let needMan = isMan && not (IS.member resId aliasedOuts)
                when (needMan || not (null postBs)) $
                  copyMTabCUDAWithPostCoop @stA 1 resId dig sVar needMan ixVar postBs env' nElems
    ClusterRunSTMulti _ callD call _ inits _ -> do
      let directCand = IM.filter (isNothing . digestLayoutInfo env) (stMultiDirectOutMap callD (smcOuts call))
          stms = smcStmts call
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      ti <- ask
      let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      whenM_ (bid `eq` 0) $
        if stStmtsHasParallel stms && blkSz > 1
          then case someNatVal (fromIntegral blkSz) of
            SomeNat pBlk -> do
              (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
              when (stMultiOutsNeedCopy aliasedOuts (smcOuts call)) $ do
                when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) (smcOuts call)) syncBlock
                copySTMultiOutsCUDACoop aliasedOuts blkSz callD (smcOuts call) env'
          else whenM_ (tid `eq` 0) $ do
            (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
            copySTMultiOutsCUDACoop aliasedOuts 1 callD (smcOuts call) env'
    ClusterKernelPrim _ callD call _ argProls _ ->
      let spec = kcSpec call
       in case kpLowerCUDA spec of
            Just (CUDAKernelLowering _ body) -> do
              let align64 x = ((x + 63) `div` 64) * 64
                  planOuts ::
                    forall os.
                    Int ->
                    Int ->
                    HShapes os ->
                    (StagedCUDAOuts os, IM.IntMap CUDABufRef, Int, m ())
                  planOuts _ off HSNil = (SONil, IM.empty, off, pure ())
                  planOuts k off h@(HSCons {}) = planOutsCons k off h
                  planOutsCons ::
                    forall sh b rs.
                    (TensorScalar b) =>
                    Int ->
                    Int ->
                    HShapes ('(sh, b) ': rs) ->
                    (StagedCUDAOuts ('(sh, b) ': rs), IM.IntMap CUDABufRef, Int, m ())
                  planOutsCons k off (HSCons sh rest) =
                    let d = kernelOutDigest callD k
                     in case digestLayoutInfo env d of
                          Nothing ->
                            let (rOuts, rMap, off', wbRest) = planOuts (k + 1) off rest
                             in (SOCons sh d Nothing rOuts, IM.insert k (BufDigest d) rMap, off', wbRest)
                          Just _ ->
                            let nEl = sixEvalSize dEnv sh
                                elemBytes = sizeOf (undefined :: b)
                                outOff = stepExtraOff + off
                                (rOuts, rMap, off', wbRest) = planOuts (k + 1) (off + align64 (nEl * elemBytes)) rest
                                wbThis :: m ()
                                wbThis =
                                  withJanusType @b @e $ do
                                    let tmpOut = resolveBufRef @b env (BufScratchOff outOff)
                                    gridStride1D nEl $ \i ->
                                      JM.peekElemOff tmpOut i >>= \val -> writeDigestElemE @b env d val i
                             in (SOCons sh d (Just outOff) rOuts, IM.insert k (BufScratchOff outOff) rMap, off', wbThis >> wbRest)
                  (stagedOuts, outRefMap, offAfterOuts, writeBackOuts) = planOuts 0 0 (kpOutShapes spec)
                  stageArgs ::
                    forall specs.
                    Int ->
                    Int ->
                    HNodeArgs specs ->
                    m (StagedCUDAArgs specs, Int, Bool)
                  stageArgs _ off HNNil = pure (SCNil, off, False)
                  stageArgs argIdx off (HNCons (argN :: RawNode sh b) rest) =
                    case IM.lookup argIdx argProls of
                      Just (SomeKernelArgPrologue pSh pVar (pExpr :: RawExpr pA) targetOutIdx)
                        | Just Refl <- eqT @pA @b,
                          Just targetRef <- IM.lookup targetOutIdx outRefMap -> do
                            let nEl = sixEvalSize dEnv pSh
                            ( withJanusType @b @e $ do
                                let outP = resolveBufRef @b env targetRef
                                gridStride1D nEl $ \i -> do
                                  val <- evalExprE (env {leIxVars = IM.insert pVar i (leIxVars env)}) pExpr
                                  JM.pokeElemOff outP val i
                              ) :: m ()
                            (restStaged, off', _) <- stageArgs (argIdx + 1) off rest
                            pure (SCCons argN (Just targetRef) restStaged, off', True)
                      _ ->
                        case nodeLayoutInfo env argN of
                          Nothing -> do
                            (restStaged, off', didAny) <- stageArgs (argIdx + 1) off rest
                            pure (SCCons argN Nothing restStaged, off', didAny)
                          Just _ -> do
                            let nEl = sixEvalSize dEnv (rawNodeShape argN)
                                elemBytes = sizeOf (undefined :: b)
                                dstOff = stepExtraOff + off
                            ( withJanusType @b @e $ do
                                let tmpPtr = resolveBufRef @b env (BufScratchOff dstOff)
                                gridStride1D nEl $ \i ->
                                  readNodeElemE env argN i >>= \val -> JM.pokeElemOff tmpPtr val i
                              ) :: m ()
                            (restStaged, off', _) <- stageArgs (argIdx + 1) (off + align64 (nEl * elemBytes)) rest
                            pure (SCCons argN (Just (BufScratchOff dstOff)) restStaged, off', True)
              (stagedArgs, offAfterArgs, didStage) <- stageArgs 0 offAfterOuts (kcArgs call)
              when didStage syncGrid
              let kernelScratchOff = stepExtraOff + offAfterArgs
                  extraBuf = ptrAdd (leScratch env) (fromIntegral kernelScratchOff)
              body extraBuf (gatherStagedHViewsCUDA env stagedArgs) (gatherStagedOutHViewsCUDA env stagedOuts)
              syncGrid
              writeBackOuts
            Nothing ->
              error ("execClusterGridCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
    ClusterIterate _ dig steps ctxs st diag initN stepBody _ _ mPreCP mLoopCP _ ->
      let (mPrePlan0, loopPlan) = case mLoopCP of
            Just lp -> (mPreCP, lp)
            Nothing ->
              let ilpCfg = case cudaOptBackend cfg of
                    OptILP ic -> syncCudaILPConfig cfg ic
                    OptClassic -> syncCudaILPConfig cfg defaultGPUILPConfig
                  cp0 = optimizeToClusterPlan ilpCfg (cudaPlanConfig cfg) dEnv stepBody
                  varIns = Set.fromList [iterStepInputName, iterStateInputName]
               in case splitClusterPlanInvariant varIns cp0 of
                    Just (preP, lpP, _) -> (Just preP, lpP)
                    Nothing -> (Nothing, cp0)
          mPrePlan = case mPrePlan0 of
            Just preP | not (null (cpClusters preP)) -> Just preP
            _ -> Nothing
          runSubCPlan cp subScratch inMap scNodes rootOut =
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
             in execClusterPlanGridCUDA kind cfg dEnv blkSz coopReduceBuf cp subEnv
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
       in execIterateGridCUDA
            steps
            ctxs
            st
            diag
            initN
            stepBody
            (lookupDigestPtr dig env)
            extraBuf
            env
            (fmap runSubCPlan mPrePlan)
            (runSubCPlan loopPlan)

clusterGridAccess ::
  forall m e.
  DimEnv ->
  Int -> -- blkSz
  Int -> -- extraBaseOff
  Map.Map Digest (Int, Int) -> -- digMeta: (nElems, elemBytes)
  ClusterPlan ->
  LowerEnv m e ->
  Int -> -- stepIdx
  FusedCluster ->
  GridStageAccess
clusterGridAccess dEnv blkSz extraBaseOff digMeta plan envBase stepIdx cl =
  let aliases = cpAliases plan
      resolveA = resolveSpecAlias aliases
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
                      _ -> Just (GMROutAll outIdx)
                  Nothing ->
                    case Map.lookup d' outIdxMap of
                      Just outIdx -> Just (GMROutAll outIdx)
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
                      Just outIdx -> (d', GMROutAll outIdx)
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
      (exR, exW, mPtN, locReads, t0Only, b0Only) = case cl of
        ClusterFor _ _ nElems ixVar bindings ->
          let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
              sNodes = collectBindingsScalarNodes writtenDigs bindings
              (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
              hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
              hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
           in if hasGridHoist
                then ([GMRCoopRed], [GMRCoopRed], Nothing, Set.empty, False, False)
                else
                  if hasBlockHoist
                    then ([], [], if nElems > 1 && allRowMajor then Just nElems else Nothing, Set.empty, False, nElems <= blkSz)
                    else
                      let locSet =
                            if nElems > 1 && allRowMajor
                              then
                                Set.filter
                                  ( \d ->
                                      Map.notMember d sNodes
                                        && all (\(SomeClusterBinding _ _ _ _ _ bExpr) -> exprReadsDigestOnlyAtVar aliases d ixVar bExpr) bindings
                                  )
                                  (Map.keysSet readMap)
                              else Set.empty
                       in ([], [], if nElems > 1 && allRowMajor then Just nElems else Nothing, locSet, nElems == 1, nElems <= blkSz)
        ClusterScanSeq {} -> ([], [], Nothing, Set.empty, True, True)
        ClusterAssocScan _ mon _ nElems _ _ _ _ _ _ _ _ _ _ ->
          let safeBlk = assocScanSafeBlockSize blkSz (monoidSpecAccBytes mon)
           in (extraRegion, extraRegion, Nothing, Set.empty, False, nElems <= safeBlk)
        ClusterRunST _ _ dig _ isMan _ _ _ (STProgram stms resId) inits _ postBs _ ->
          let directCand = if isMan && isNothing (digestLayoutInfo envBase dig) then IM.singleton resId dig else IM.empty
              stPlan = analyzeSTMTabPlan stms directCand
              isMB = null postBs && isMultiBlockSTPar dEnv blkSz stPlan inits stms
           in (extraRegion, extraRegion, Nothing, Set.empty, not (stStmtsHasParallel stms), not isMB)
        ClusterRunSTMulti _ _ call _ _ _ ->
          (extraRegion, extraRegion, Nothing, Set.empty, not (stStmtsHasParallel (smcStmts call)), True)
        ClusterContract _ _ _ _ _ spec tree nOut _ _ _ _ _ ->
          let singleStep = contractTreeIsSingleGridStep spec tree
              eR = if singleStep then [] else extraRegion
              eW = if singleStep then [] else extraRegion
              outRowMajor = all (\(d, _, _) -> isNothing (digestLayoutInfo envBase (resolveA d))) writeEntries
           in (eR, eW, if nOut > 1 && outRowMajor then Just nOut else Nothing, Set.empty, singleStep && nOut == 1, singleStep && nOut <= blkSz)
        ClusterKernelPrim {} -> (extraUnbounded, extraUnbounded, Nothing, Set.empty, False, False)
        ClusterIterate {} -> (extraUnbounded <> [GMRCoopRed], extraUnbounded <> [GMRCoopRed], Nothing, Set.empty, False, False)
        _ -> (extraRegion, extraRegion, Nothing, Set.empty, False, False)
   in GridStageAccess
        { gsaReadDigs = readMap,
          gsaWriteDigs = writeMap,
          gsaExtraReads = exR,
          gsaExtraWrites = exW,
          gsaPointwiseN = mPtN,
          gsaLocalReadDigs = locReads,
          gsaThread0Only = t0Only,
          gsaBlock0Only = b0Only
        }

-- | Execute an entire ILP 'ClusterPlan' inline inside one cooperative grid
-- kernel using minimum-barrier wavefront scheduling (inserting 'syncGrid' only
-- across true RAW / WAR / WAW memory hazards, and collapsing contiguous
-- block-0-only wavefront runs into a single @blockIdx.x == 0@ section with
-- fast CTA 'syncBlock' barriers).
{-# INLINABLE execClusterPlanGridCUDA #-}
execClusterPlanGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  CUDARunnerKind m e ->
  CUDACompileConfig ->
  DimEnv ->
  Int -> -- blkSz
  e (Ptr Word8) -> -- coopReduceBuf
  ClusterPlan ->
  LowerEnv m e ->
  m ()
execClusterPlanGridCUDA kind cfg dEnv blkSz coopReduceBuf plan envBase =
  let allSlots = Map.elems (cpSlots plan) <> concatMap Map.elems (IM.elems (cpStepSlots plan))
      interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      indexedClusters = zip [0 :: Int ..] (cpClusters plan)
      aliases = cpAliases plan
      resolveA = resolveSpecAlias aliases
      digMeta =
        Map.fromList
          [(resolveA d, (nEl, eB)) | cl <- cpClusters plan, (d, nEl, eB) <- clusterManifestOutputs cl]
      waves =
        scheduleGridWaves
          [ ((stepIdx, cl), clusterGridAccess dEnv blkSz extraBaseOff digMeta plan envBase stepIdx cl)
            | (stepIdx, cl) <- indexedClusters
          ]
      runOne (stepIdx, cl) =
        let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
            stepEnv =
              envBase
                { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                  leScalarNodes = leScalarNodes envBase
                }
         in execClusterGridCUDA kind cfg dEnv blkSz coopReduceBuf stepExtraOff cl stepEnv
      isB0Wave w = not (null w) && all (gsaBlock0Only . snd) w
      goWaves [] = pure ()
      goWaves ws@(w : rest)
        | isB0Wave w =
            let (b0Runs, afterB0) = span isB0Wave ws
             in if length b0Runs >= 2
                  then do
                    ti <- ask
                    let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                    whenM_ (bid `eq` 0) $
                      let goB [] = pure ()
                          goB [bw] = mapM_ (runOne . fst) bw
                          goB (bw : bRest) = do
                            mapM_ (runOne . fst) bw
                            syncBlock
                            goB bRest
                       in goB b0Runs
                    unless (null afterB0) syncGrid
                    goWaves afterB0
                  else do
                    mapM_ (runOne . fst) w
                    unless (null rest) syncGrid
                    goWaves rest
        | otherwise = do
            mapM_ (runOne . fst) w
            unless (null rest) syncGrid
            goWaves rest
   in goWaves waves

prepareScheduledPlanCUDA :: CUDACompileConfig -> DimEnv -> ScheduledPlan -> ScheduledPlan
prepareScheduledPlanCUDA cfg dEnv p =
  if cudaSingleKernel cfg then repackPlanWavefront (cudaPlanConfig cfg) dEnv p else p

prepareClusterPlanCUDA :: CUDACompileConfig -> DimEnv -> ClusterPlan -> ClusterPlan
prepareClusterPlanCUDA cfg dEnv cp =
  if cudaSingleKernel cfg then repackClusterPlanWavefront dEnv cp else cp

-- | True when a 'ContractionTree' lowers via existing standard CUDA path in
-- strictly 1 kernel launch (single binary contraction with no leaf transpose/trace
-- and no Split-K atomic launch).
contractTreeIsSingleLaunchCUDA ::
  (Storable a) =>
  CUDACompileConfig ->
  DimEnv ->
  ContractSpec i a ->
  ContractionTree ->
  Bool
contractTreeIsSingleLaunchCUDA cfg dEnv spec tree =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      leafOk (CLeaf eid survLs) =
        case IM.lookup eid opArr of
          Just (ContractOperand _ rawLs) -> rawLs == survLs
          Nothing -> False
      leafOk _ = False
      hg = fromContractSpec dEnv spec
   in case tree of
        CBinary meta lTree rTree
          | leafOk lTree && leafOk rTree ->
              case (cudaEnableRegisterTiling cfg, extractCUDAContractGeometry (hgVerts hg) meta) of
                (True, Just geom) ->
                  -- Split-K only activates when m*n is small and k is large; guard conservatively
                  let bDim = ccgBatch geom
                      mDim = ccgM geom
                      nDim = ccgN geom
                      kDim = ccgK geom
                      nTiles = bDim * max 1 ((mDim + 31) `div` 32) * max 1 ((nDim + 31) `div` 32)
                   in kDim < 512 || nTiles >= 32
                _ -> True
        _ -> False

hArgsAllRowMajor :: CUDAEnvSpec -> HNodeArgs specs -> Bool
hArgsAllRowMajor _ HNNil = True
hArgsAllRowMajor spec (HNCons argN rest) =
  isNothing (specDigestLayoutInfo spec (rawNodeDigest argN)) && hArgsAllRowMajor spec rest

planIsSingleLaunchCUDA ::
  CUDACompileConfig ->
  DimEnv ->
  ScheduledPlan ->
  [(SomeRawNode, Digest)] ->
  Bool
planIsSingleLaunchCUDA cfg dEnv plan rootPairs =
  let isInStg (SomeStage _ (NInput {}) _ _ _ _) = True
      isInStg _ = False
      activeStages = filter (not . isInStg) (spStages plan)
      producedSet = Set.fromList [d | stg <- activeStages, (d, _, _) <- stageOutputs stg]
   in not (hasPassthroughOrDupCUDA id producedSet IS.empty rootPairs)
        && case activeStages of
          [] -> True
          [stg] -> case stg of
            SomeStage _ node nElems _ mTree _ -> case node of
              NInput {} -> True
              NAnnotate {} -> True
              NFor _ _ v body ->
                let (hReds, _) = hoistExprInvariantReduces dEnv (if nElems == 1 then -1 else v) nElems body
                    hasHugeHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 2048) hReds
                 in not (nElems <= cudaBlockSize cfg && hasHugeHoist && cudaBlockSize cfg >= 32)
              NReindex {} -> True
              NScan {} -> True
              NRunST {} -> True
              NRunSTOut {} -> True
              NScatter _ _ _ sj _ _ _ -> sixEvalSize dEnv sj <= 1
              NRunAccum {} -> False
              NAssocScan {} -> nElems <= max 4 (min 1024 (nextPow2 (max 4 (cudaBlockSize cfg))))
              NContract _ _ spec -> maybe False (contractTreeIsSingleLaunchCUDA cfg dEnv spec) mTree
              NKernelPrim {} -> True
              NIterate {} -> False
            SomeKernelStage {} -> True
            SomeSTMultiStage {} -> True
          _ -> False

clusterIsSingleLaunchCUDA ::
  CUDACompileConfig ->
  DimEnv ->
  CUDAEnvSpec ->
  FusedCluster ->
  Bool
clusterIsSingleLaunchCUDA cfg dEnv envSpec = \case
  ClusterFor _ _ nElems ixVar bindings ->
    let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
        hasHugeHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 2048) hReds
     in not (nElems <= cudaBlockSize cfg && hasHugeHoist && cudaBlockSize cfg >= 32)
  ClusterRowLocal {} -> True
  ClusterScanSeq {} -> True
  ClusterAssocScan _ _ _ nElems _ _ _ _ _ _ _ _ _ _ ->
    nElems <= max 4 (min 1024 (nextPow2 (max 4 (cudaBlockSize cfg))))
  ClusterScatter _ _ nSrc _ _ _ -> nSrc <= 1
  ClusterContract _ _ _ _ _ spec tree _ _ _ prols postBs _ ->
    IM.null prols && null postBs && contractTreeIsSingleLaunchCUDA cfg dEnv spec tree
  ClusterRunAccum {} -> False
  ClusterRunST {} -> True
  ClusterRunSTMulti {} -> True
  ClusterKernelPrim _ _ call outs argProls _ ->
    IM.null argProls
      && all (\(d, _, _) -> isNothing (specDigestLayoutInfo envSpec d)) outs
      && hArgsAllRowMajor envSpec (kcArgs call)
  ClusterIterate {} -> False

-- | Execute a Classic (single- or multi-output) 'ScheduledPlan' with a
-- 'CUDARunnerM', fusing into ONE cooperative grid kernel when
-- @cudaSingleKernel cfg == True@ (or using the fast single-stage path when the
-- plan already emits at most 1 launch).
{-# INLINABLE runMultiPlanWithRunner #-}
runMultiPlanWithRunner ::
  forall baseM cudaM e.
  (Monad baseM, CmdCUDA cudaM e) =>
  CUDARunnerM baseM cudaM e ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  [Digest] ->
  [SomeRawNode] ->
  ScheduledPlan ->
  baseM ()
runMultiPlanWithRunner runner cfg dEnv inputNames outDigs roots plan = do
  let interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      coopReduceOff = ((max 0 (spScratchBytes plan) + 63) `div` 64) * 64
      rootD = case outDigs of
        (d : _) -> d
        [] -> spRootDigest plan
      envSpec =
        CUDAEnvSpec
          { cesDimEnv = dEnv,
            cesInputNames = inputNames,
            cesSlots = spSlots plan,
            cesAliases = Map.empty,
            cesRootDigest = rootD,
            cesOutputDigests = outDigs,
            cesOutputSlices = Map.empty,
            cesLayouts = Map.empty,
            cesLayoutDims = Map.empty,
            cesActiveInputs = Nothing,
            cesActiveOutputs = Nothing
          }
      rootPairs = zip roots outDigs
      isInStg (SomeStage _ (NInput {}) _ _ _ _) = True
      isInStg _ = False
      producedSet =
        Set.fromList
          [ d
            | stg <- spStages plan,
              not (isInStg stg),
              (d, _, _) <- stageOutputs stg
          ]
      needCopy = hasPassthroughOrDupCUDA id producedSet IS.empty rootPairs
      needSyncCopy = hasDupOutputCUDA id rootPairs
  if cudaSingleKernel cfg && not (planIsSingleLaunchCUDA cfg dEnv plan rootPairs)
    then do
      let (blkSz, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
      crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
        env <- buildCUDAEnv envSpec inArr scratchP outArr
        let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
        execPlanGridCUDA (crmKind runner) cfg dEnv blkSz coopReduceBuf plan env
        when needCopy $ do
          when needSyncCopy syncGrid
          copyPassthroughAndDupGridCUDA dEnv id producedSet IS.empty rootPairs outArr env
    else do
      forM_ (spStages plan) $ \stg ->
        launchStage runner envSpec cfg dEnv extraBaseOff coopReduceOff stg
      when needCopy $ do
        let (_, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
        crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
          env <- buildCUDAEnv envSpec inArr scratchP outArr
          copyPassthroughAndDupGridCUDA dEnv id producedSet IS.empty rootPairs outArr env

-- | Execute an ILP 'ClusterPlan' with optional root node metadata (for
-- passthrough 'NInput' and duplicate-digest output copying), fusing into ONE
-- cooperative grid kernel when @cudaSingleKernel cfg == True@.
{-# INLINABLE runMultiClusterPlanWithRunnerWithRoots #-}
runMultiClusterPlanWithRunnerWithRoots ::
  forall baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  CUDARunnerM baseM kM kE ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  [Digest] ->
  [SomeRawNode] ->
  ClusterPlan ->
  baseM ()
runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inputNames outDigs roots plan = do
  let coopReduceOff = ((max 0 (cpScratchBytes plan) + 63) `div` 64) * 64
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
            cesOutputSlices = cpOutputSlices plan,
            cesLayouts = cpLayouts plan,
            cesLayoutDims = cpLayoutDims plan,
            cesActiveInputs = Nothing,
            cesActiveOutputs = Nothing
          }
      aliases = cpAliases plan
      resolveA = resolveSpecAlias aliases
      allIndexed = zip [0 :: Int ..] (cpClusters plan)
      groups = groupMegaClusters cfg dEnv baseEnvSpec allIndexed
      producedSet =
        Set.fromList
          [ resolveA d
            | cl <- cpClusters plan,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      sliceIdxSet = IS.fromList [oi | (_, (oi, _)) <- Map.toList (cpOutputSlices plan)]
      rootPairs = zip roots outDigs
      needCopy = hasPassthroughOrDupCUDA resolveA producedSet sliceIdxSet rootPairs
      needSyncCopy = hasDupOutputCUDA resolveA rootPairs
      isSingleFast =
        not needCopy
          && case groups of
            [] -> True
            [Right _] -> True
            [Left (_, cl)] -> clusterIsSingleLaunchCUDA cfg dEnv baseEnvSpec cl
            _ -> False
  if cudaSingleKernel cfg && not isSingleFast
    then do
      let (blkSz, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
      crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
        env <- buildCUDAEnv baseEnvSpec inArr scratchP outArr
        let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
        execClusterPlanGridCUDA (crmKind runner) cfg dEnv blkSz coopReduceBuf plan env
        when needCopy $ do
          when needSyncCopy syncGrid
          copyPassthroughAndDupGridCUDA dEnv resolveA producedSet sliceIdxSet rootPairs outArr env
    else do
      runMultiClusterPlanStandard runner cfg dEnv inputNames outDigs coopReduceOff plan
      when needCopy $ do
        let (_, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
        crmLaunchCooperative runner lcfgCoop mBoundsCoop $ \inArr scratchP outArr -> do
          env <- buildCUDAEnv baseEnvSpec inArr scratchP outArr
          copyPassthroughAndDupGridCUDA dEnv resolveA producedSet sliceIdxSet rootPairs outArr env

--------------------------------------------------------------------------------
-- 4. Public Native GPU, CUDA C++ Inspection, CUDAIO, & CUDADejaFu Entry Points
--------------------------------------------------------------------------------

withHostPtrs :: HostInputMap -> ([(Text.Text, Ptr Word8)] -> IO r) -> IO r
withHostPtrs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ (vec :: VS.Vector b)) : rest) acc =
      VS.unsafeWith vec $ \p ->
        let addr = fromIntegral (ptrToWordPtr p) :: Int
            nBytes = VS.length vec * sizeOf (undefined :: b)
         in if addr `mod` 16 == 0 || nBytes == 0
              then go rest ((nm, castPtr p) : acc)
              else allocaAligned @Word8 nBytes $ \alignedP -> do
                copyBytes alignedP (castPtr p) nBytes
                go rest ((nm, alignedP) : acc)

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
  CUDARunnerM IO JanusCUDAMCSE JanusCUDACSE
mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr =
  ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
      withJanusCUDAWithBounds feats mBounds True dev ctx buildCfg kernel $ \launchFn -> do
        launchFn lcfg dInArr dScratch dOutArr
        cuCtxSynchronize
  )
    { crmLaunchCooperative = \lcfg mBounds kernel ->
        withJanusCUDACooperativeWithBounds feats mBounds False dev ctx buildCfg kernel $ \launchFn -> do
          launchFn lcfg dInArr dScratch dOutArr
          cuCtxSynchronize
    }

mkCUDAIORunner :: Ptr (Ptr Word8) -> Ptr Word8 -> Ptr (Ptr Word8) -> CUDARunnerM IO CUDAIOM CUDAIO
mkCUDAIORunner inArr scratchP outArr =
  CUDARunnerM
    { crmKind = CUDARunnerCUDAIO,
      crmLaunch = \lcfg _ kernel ->
        launchCUDAIOM lcfg (kernel (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
      crmLaunchSyncFreeSetup = \lcfg _ mkSetup ->
        launchCUDAIOMSyncFreeSetup lcfg (mkSetup (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
      crmLaunchCooperative = \lcfg _ kernel ->
        launchCUDAIOMCooperative lcfg (kernel (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
      crmCoopGridCap = Just 2,
      crmCoopBlockCap = Just 4
    }

mkCUDADejaFuRunner :: CUDAFeatures -> Ptr (Ptr Word8) -> Ptr Word8 -> Ptr (Ptr Word8) -> CUDARunnerM ConcIO CUDADejaFuM CUDADejaFu
mkCUDADejaFuRunner feats inArr scratchP outArr =
  ( mkUniformCUDARunnerM $ \lcfg _ kernel ->
      let CUDADejaFuM act = kernel (CUDADejaFu inArr) (CUDADejaFu scratchP) (CUDADejaFu outArr)
       in launchCUDAMWithFeatures feats lcfg act
  )
    { crmCoopGridCap = Just 2,
      crmCoopBlockCap = Just 4
    }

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
                  plan = prepareScheduledPlanCUDA cfg dEnv (scheduleNode (cudaPlanConfig cfg) dEnv fused)
                  nScratch = planTotalScratchCUDA cfg (spScratchBytes plan)
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiPlanWithRunner runner cfg dEnv inNames [spRootDigest plan] [SomeRawNode fused] plan
            OptILP ilpCfg -> do
              let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode)
                  nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] [SomeRawNode rawNode] cplan
          allocaBytes outBytes $ \hOut -> do
            when (nOut > 0) $
              cuMemcpyDtoH hOut dOut (fromIntegral (nOut * sizeOf (undefined :: a)))
            let typedP :: Ptr a
                typedP = castPtr hOut
            VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity typedP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Run a CUDA driver action on a bound OS thread when GHC's threaded RTS is
-- active; under the single-threaded RTS every Haskell thread already executes
-- on the single OS thread, so thread affinity for the CUDA context holds
-- without 'runInBoundThread' (which throws under non-threaded RTS).
runInBoundThreadIfSupported :: IO a -> IO a
runInBoundThreadIfSupported act
  | rtsSupportsBoundThreads = runInBoundThread act
  | otherwise = act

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
  runInBoundThreadIfSupported $ do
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
  case cudaOptBackend cfg of
    OptClassic -> do
      let fusedNodes = fuseMultiNodes (cudaFuseConfig cfg) nodes
          (plan0, outDigs) = scheduleMultiNodes (cudaPlanConfig cfg) dEnv fusedNodes
          plan = prepareScheduledPlanCUDA cfg dEnv plan0
          nScratch = planTotalScratchCUDA cfg (spScratchBytes plan)
      withDeviceInputs hostInputs $ \inDevPairs ->
        withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
          withCuDeviceArray nScratch $ \dScratch ->
            withDeviceOutBuffers dEnv nodes $ \outDevBufs ->
              withDevicePtrArray [d | (_, _, d) <- outDevBufs] $ \dOutArr -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiPlanWithRunner runner cfg dEnv (map fst inDevPairs) outDigs fusedNodes plan
                readDeviceOutBuffers outDevBufs
    OptILP ilpCfg -> do
      let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv nodes)
          nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
      withDeviceInputs hostInputs $ \inDevPairs ->
        withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
          withCuDeviceArray nScratch $ \dScratch ->
            withDeviceOutBuffers dEnv nodes $ \outDevBufs ->
              withDevicePtrArray [d | (_, _, d) <- outDevBufs] $ \dOutArr -> do
                let runner = mkNativeGPURunner feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv (map fst inDevPairs) (cpOutputList cplan) nodes cplan
                readDeviceOutBuffers outDevBufs

evalMultiTensorCUDA ::
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorCUDA buildCfg cfg dEnv hostInputs nodes =
  runInBoundThreadIfSupported $ do
    cuInit 0
    alloca $ \pctx ->
      withCuDevice 0 $ \dev ->
        withCuCtx pctx 0 dev $ \ctx -> do
          gpu <- observeGPUProfile dev
          let cfg' = cfg {cudaHardwareProfile = gpu}
          evalMultiTensorCUDAOnDevice dev ctx buildCfg cfg' dEnv hostInputs nodes

-- | Render EVERY generated native CUDA C++ (@__global__@ kernel source via
-- 'JanusCUDAMCSE') together with its 'CUlaunchConfig' and optional
-- @__launch_bounds__@ metadata for any full @Janus.Tensor@ program.
showTensorCUDAWithLaunch ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  Tab i (Expr a) ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showTensorCUDAWithLaunch cfg dEnv inputNames tab =
  let feats = gpuCUDAFeatures (cudaHardwareProfile cfg)
      rawNode = buildNode (materialize tab)
      runner :: CUDARunnerM (Writer [(CUlaunchConfig, Maybe (Int, Int), String)]) JanusCUDAMCSE JanusCUDACSE
      runner =
        ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
            let src = showJanusCUDAWithBounds feats mBounds True "janus_tensor_kernel" kernel
             in tell [(lcfg, mBounds, src)]
        )
          { crmLaunchCooperative = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithBounds feats mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)]
          }
   in execWriter $
        case cudaOptBackend cfg of
          OptClassic ->
            let fused = fuseNode (cudaFuseConfig cfg) rawNode
                plan = prepareScheduledPlanCUDA cfg dEnv (scheduleNode (cudaPlanConfig cfg) dEnv fused)
             in runMultiPlanWithRunner runner cfg dEnv inputNames [spRootDigest plan] [SomeRawNode fused] plan
          OptILP ilpCfg ->
            let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode)
             in runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inputNames [cpRootDigest cplan] [SomeRawNode rawNode] cplan

-- | Render EVERY generated native CUDA C++ kernel and launch metadata for a
-- multi-output DAG (e.g., reverse-mode AD 'buildJointValueAndGradNodes').
showMultiTensorCUDAWithLaunch ::
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  [SomeRawNode] ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showMultiTensorCUDAWithLaunch _ _ _ [] = []
showMultiTensorCUDAWithLaunch cfg dEnv inputNames nodes =
  let feats = gpuCUDAFeatures (cudaHardwareProfile cfg)
      runner :: CUDARunnerM (Writer [(CUlaunchConfig, Maybe (Int, Int), String)]) JanusCUDAMCSE JanusCUDACSE
      runner =
        ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
            let src = showJanusCUDAWithBounds feats mBounds True "janus_tensor_kernel" kernel
             in tell [(lcfg, mBounds, src)]
        )
          { crmLaunchCooperative = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithBounds feats mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)]
          }
   in execWriter $
        case cudaOptBackend cfg of
          OptClassic ->
            let fusedNodes = fuseMultiNodes (cudaFuseConfig cfg) nodes
                (plan0, outDigs) = scheduleMultiNodes (cudaPlanConfig cfg) dEnv fusedNodes
                plan = prepareScheduledPlanCUDA cfg dEnv plan0
             in runMultiPlanWithRunner runner cfg dEnv inputNames outDigs fusedNodes plan
          OptILP ilpCfg ->
            let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv nodes)
             in runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inputNames (cpOutputList cplan) nodes cplan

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
  map (\(_, _, s) -> s) (showTensorCUDAWithLaunch cfg dEnv inputNames tab)

-- | Pre-fused, pre-scheduled (or ILP-planned) CUDA execution plan for a
-- 'RawNode', built ONCE outside iterative loops so 'BackendCUDA' avoids
-- rebuilding, re-fusing, re-scheduling (or re-running HiGHS ILP), and
-- reallocating scratchpads on every timestep.
data PreparedCUDA (i :: IxKind) (a :: K.Type)
  = PreparedCUDAClassic !ScheduledPlan !Int !(Maybe SomeRawNode)
  | PreparedCUDAILP !ClusterPlan !Int !(Maybe SomeRawNode)

preparedBaseScratchBytes :: PreparedCUDA i a -> Int
preparedBaseScratchBytes (PreparedCUDAClassic plan _ _) = spScratchBytes plan
preparedBaseScratchBytes (PreparedCUDAILP cplan _ _) = cpScratchBytes cplan

-- | Peak scratchpad size in bytes required by a 'PreparedCUDA' plan (including
-- cooperative grid-reduction scratch tail).
preparedCUDAScratchBytes :: PreparedCUDA i a -> Int
preparedCUDAScratchBytes (PreparedCUDAClassic plan coopTail _) =
  max 8 (((max 0 (spScratchBytes plan) + 63) `div` 64) * 64 + coopTail)
preparedCUDAScratchBytes (PreparedCUDAILP cplan coopTail _) =
  max 8 (((max 0 (cpScratchBytes cplan) + 63) `div` 64) * 64 + coopTail)

-- | Partition a 'PreparedCUDA' plan into @(preLoopPrep, loopBodyPrep)@ for
-- outer loop-invariant code motion across iterative step loops.
splitPreparedCUDAInvariant ::
  Set.Set Text.Text ->
  PreparedCUDA i a ->
  Maybe (PreparedCUDA i a, PreparedCUDA i a)
splitPreparedCUDAInvariant varIns = \case
  PreparedCUDAClassic plan coopTail mRoot ->
    (\(preP, loopP, _) -> (PreparedCUDAClassic preP coopTail Nothing, PreparedCUDAClassic loopP coopTail mRoot))
      <$> splitScheduledPlanInvariant varIns plan
  PreparedCUDAILP cplan coopTail mRoot ->
    (\(preP, loopP, _) -> (PreparedCUDAILP preP coopTail Nothing, PreparedCUDAILP loopP coopTail mRoot))
      <$> splitClusterPlanInvariant varIns cplan

-- | Fuse and schedule (or ILP-plan) a 'RawNode' once for a fixed
-- @(CUDACompileConfig, DimEnv)@.
prepareNodeCUDA ::
  (TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  RawNode i a ->
  PreparedCUDA i a
prepareNodeCUDA cfg dEnv rawNode =
  let coopTail = coopReduceScratchBytes cfg
   in case cudaOptBackend cfg of
        OptClassic ->
          let !fused = fuseNode (cudaFuseConfig cfg) rawNode
              !plan = prepareScheduledPlanCUDA cfg dEnv (scheduleNode (cudaPlanConfig cfg) dEnv fused)
           in PreparedCUDAClassic plan coopTail (Just (SomeRawNode fused))
        OptILP ilpCfg ->
          let !cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode)
           in PreparedCUDAILP cplan coopTail (Just (SomeRawNode rawNode))

-- | Compile and load all GPU kernels for a 'PreparedCUDA' plan ONCE onto
-- @(dev, ctx)@, passing a replay launcher
-- @launch :: CUdeviceptr -> CUdeviceptr -> CUdeviceptr -> IO ()@ (taking
-- @(dInArr, dScratch, dOutArr)@) to the continuation. Every loaded 'CUmodule'
-- is unloaded cleanly via 'bracket' when the continuation returns.
withCompiledPreparedCUDA ::
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  PreparedCUDA i a ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  ((CUdeviceptr -> CUdeviceptr -> CUdeviceptr -> IO ()) -> IO r) ->
  IO r
withCompiledPreparedCUDA feats dev ctx buildCfg prep cfg dEnv inNames k =
  let runner :: CUDARunnerM (Writer [(Bool, CUlaunchConfig, Maybe (Int, Int), TensorCUDAKernel JanusCUDAMCSE JanusCUDACSE)]) JanusCUDAMCSE JanusCUDACSE
      runner =
        ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
            tell [(False, lcfg, mBounds, kernel)]
        )
          { crmLaunchCooperative = \lcfg mBounds kernel ->
              tell [(True, lcfg, mBounds, kernel)]
          }
      stages =
        execWriter $
          case prep of
            PreparedCUDAClassic plan _ mRoot ->
              runMultiPlanWithRunner runner cfg dEnv inNames [spRootDigest plan] (maybe [] (: []) mRoot) plan
            PreparedCUDAILP cplan _ mRoot ->
              runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] (maybe [] (: []) mRoot) cplan
      go [] acc =
        let launchFns = reverse acc
         in k $ \dInArr dScratch dOutArr ->
              forM_ launchFns (\fn -> fn dInArr dScratch dOutArr)
      go ((isCoop, lcfg, mBounds, kernel) : rest) acc =
        let withK = if isCoop then withJanusCUDACooperativeWithBounds else withJanusCUDAWithBounds
            restrict = not isCoop
         in withK feats mBounds restrict dev ctx buildCfg kernel $ \launchFn ->
              go rest ((\dInArr dScratch dOutArr -> launchFn lcfg dInArr dScratch dOutArr) : acc)
   in go stages []

-- | Run a prepared iterative step graph on CUDA device 0 for @nSteps@
-- iterations, creating the CUDA context, probing 'observeGPUProfile',
-- compiling\/loading all GPU kernels, and allocating device buffers ONCE
-- outside the loop (using O(1) GPU ping-pong buffers and device-to-device
-- diagnostic collection). When @cudaSingleKernel cfg == True@, executes the
-- ENTIRE loop (invariant pre-stages + all @nSteps@ iterations + diagnostic
-- capture) inside ONE single persistent cooperative CUDA kernel launch!
evalIterateCUDA ::
  forall i a.
  (TensorScalar a) =>
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  Set.Set Text.Text ->
  [Text.Text] ->
  Int ->
  Int ->
  Int ->
  Int64 ->
  RawNode i a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
evalIterateCUDA buildCfg cfg dEnv variantInputs inNames ctxSize stSize diagSize nSteps rawNode ctxPtr initPtr finalPtr diagsPtr
  | nSteps <= 0 =
      when (stSize > 0) $
        copyBytes finalPtr initPtr (stSize * elemSize)
  | otherwise =
      runInBoundThreadIfSupported $ do
        cuInit 0
        alloca $ \pctx ->
          withCuDevice 0 $ \dev ->
            withCuCtx pctx 0 dev $ \ctx -> do
              gpu <- observeGPUProfile dev
              feats <- observeCUDAFeatures dev
              let cfg' = cfg {cudaHardwareProfile = gpu}
                  !prep0 = prepareNodeCUDA cfg' dEnv rawNode
                  !(mPrePrep, loopPrep) = case splitPreparedCUDAInvariant variantInputs prep0 of
                    Just (preP, lpP) -> (Just preP, lpP)
                    Nothing -> (Nothing, prep0)
                  !baseScratch = max (maybe 0 preparedBaseScratchBytes mPrePrep) (preparedBaseScratchBytes loopPrep)
                  !coopReduceOff = ((max 0 baseScratch + 63) `div` 64) * 64
                  !nScratch = planTotalScratchCUDA cfg' baseScratch
                  !bufElems = max 1 (stSize + diagSize)
                  !ctxBytes = max 8 (ctxSize * elemSize)
                  !bufBytes = max 8 (bufElems * elemSize)
                  !diagRowBytes = diagSize * elemSize
                  !allDiagsBytes = max 8 (fromIntegral nSteps * diagRowBytes)
              if cudaSingleKernel cfg'
                then case inNames of
                  [tNm, ctxNm, stNm] -> do
                    let blkSz = max 1 (min 1024 (nextPow2 (max 1 (cudaBlockSize cfg'))))
                        gridBlks = coopMaxBlocksFor cfg'
                        lcfgCoop = mkLaunch2D gridBlks 1 blkSz 1
                        mBoundsCoop = Just (blkSz, 1)
                        execPrepKernel ::
                          PreparedCUDA i a ->
                          Map.Map Text.Text (JanusCUDACSE (Ptr Word8)) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDAMCSE ()
                        execPrepKernel prep inMap scratchP coopReduceBuf outRaw = case prep of
                          PreparedCUDAClassic plan _ mRoot -> do
                            let rootD = spRootDigest plan
                                env =
                                  LowerEnv
                                    { leDimEnv = dEnv,
                                      leInputs = inMap,
                                      leScratch = scratchP,
                                      leSlots = spSlots plan,
                                      leAliases = Map.empty,
                                      leRootDigest = rootD,
                                      leRootOut = outRaw,
                                      leExtraOuts = Map.singleton rootD outRaw,
                                      leLayouts = Map.empty,
                                      leLayoutDims = Map.empty,
                                      leIxVars = IM.empty,
                                      leScalarVars = IM.empty,
                                      leScalarNodes = Map.empty,
                                      leSTRefs = IM.empty,
                                      leSTMTabs = IM.empty
                                    }
                            execPlanGridCUDA CUDARunnerGeneric cfg' dEnv blkSz coopReduceBuf plan env
                            case mRoot >>= (\(SomeRawNode r) -> peelInputNameCUDA r) of
                              Just nm ->
                                case Map.lookup nm inMap of
                                  Just srcRaw -> do
                                    let nEl = stSize + diagSize
                                        srcT = fromVoidPtr (toVoidPtr srcRaw) :: JanusCUDACSE (Ptr a)
                                        dstT = fromVoidPtr (toVoidPtr outRaw) :: JanusCUDACSE (Ptr a)
                                    withJanusType @a @JanusCUDACSE $
                                      gridStride1D nEl $ \k -> JM.peekElemOff srcT k >>= \v -> JM.pokeElemOff dstT v k
                                  Nothing -> pure ()
                              Nothing -> pure ()
                          PreparedCUDAILP cplan _ mRoot -> do
                            let rootD = cpRootDigest cplan
                                slicePairs =
                                  [ (d, if byteOff == 0 then outRaw else ptrAdd outRaw (fromIntegral byteOff))
                                    | (d, (outIdx, byteOff)) <- Map.toList (cpOutputSlices cplan),
                                      outIdx == 0
                                  ]
                                outMap = Map.insertWith (\_ old -> old) rootD outRaw (Map.fromList slicePairs)
                                env =
                                  LowerEnv
                                    { leDimEnv = dEnv,
                                      leInputs = inMap,
                                      leScratch = scratchP,
                                      leSlots = cpSlots cplan,
                                      leAliases = cpAliases cplan,
                                      leRootDigest = rootD,
                                      leRootOut = outRaw,
                                      leExtraOuts = outMap,
                                      leLayouts = cpLayouts cplan,
                                      leLayoutDims = cpLayoutDims cplan,
                                      leIxVars = IM.empty,
                                      leScalarVars = IM.empty,
                                      leScalarNodes = Map.empty,
                                      leSTRefs = IM.empty,
                                      leSTMTabs = IM.empty
                                    }
                            execClusterPlanGridCUDA CUDARunnerGeneric cfg' dEnv blkSz coopReduceBuf cplan env
                            case mRoot >>= (\(SomeRawNode r) -> peelInputNameCUDA r) of
                              Just nm ->
                                case Map.lookup nm inMap of
                                  Just srcRaw -> do
                                    let nEl = stSize + diagSize
                                        srcT = fromVoidPtr (toVoidPtr srcRaw) :: JanusCUDACSE (Ptr a)
                                        dstT = fromVoidPtr (toVoidPtr outRaw) :: JanusCUDACSE (Ptr a)
                                    withJanusType @a @JanusCUDACSE $
                                      gridStride1D nEl $ \k -> JM.peekElemOff srcT k >>= \v -> JM.pokeElemOff dstT v k
                                  Nothing -> pure ()
                              Nothing -> pure ()
                        coopKernel :: TensorCUDAKernel JanusCUDAMCSE JanusCUDACSE
                        coopKernel inArr scratchP outArr =
                          withJanusType @(Ptr Word8) @JanusCUDACSE $
                            withJanusType @Int64 @JanusCUDACSE $
                              withJanusType @a @JanusCUDACSE $ do
                                tBoxRaw <- JM.peekElemOff inArr 0
                                ctxRaw <- JM.peekElemOff inArr 1
                                bufARaw <- JM.peekElemOff inArr 2
                                bufBRaw <- JM.peekElemOff inArr 3
                                diagsRaw <- JM.peekElemOff outArr 0
                                let tBoxP = fromVoidPtr (toVoidPtr tBoxRaw) :: JanusCUDACSE (Ptr Int64)
                                    diagsP = fromVoidPtr (toVoidPtr diagsRaw) :: JanusCUDACSE (Ptr a)
                                    coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
                                ti <- ask
                                let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: JanusCUDACSE Int64
                                    tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
                                    isLead = (bid `eq` 0) `land` (tid `eq` 0)
                                case mPrePrep of
                                  Just prePrep -> do
                                    let preInMap = Map.fromList [(tNm, tBoxRaw), (ctxNm, ctxRaw), (stNm, bufARaw)]
                                    execPrepKernel prePrep preInMap scratchP coopReduceBuf bufBRaw
                                    syncGrid
                                  Nothing -> pure ()
                                curRef <- newRef bufARaw
                                nxtRef <- newRef bufBRaw
                                rangeM 0 (fromIntegral nSteps :: JanusCUDACSE Int64) $ \t -> do
                                  whenM_ isLead (JM.pokeElemOff tBoxP t 0)
                                  syncGrid
                                  curRaw <- readRef curRef
                                  nxtRaw <- readRef nxtRef
                                  let loopInMap = Map.fromList [(tNm, tBoxRaw), (ctxNm, ctxRaw), (stNm, curRaw)]
                                  execPrepKernel loopPrep loopInMap scratchP coopReduceBuf nxtRaw
                                  syncGrid
                                  when (diagSize > 0) $ do
                                    let nxtTyped = fromVoidPtr (toVoidPtr nxtRaw) :: JanusCUDACSE (Ptr a)
                                        rowOff = t * fromIntegral diagSize
                                    gridStride1D diagSize $ \k -> do
                                      v <- JM.peekElemOff nxtTyped (fromIntegral stSize + k)
                                      JM.pokeElemOff diagsP v (rowOff + k)
                                  writeRef curRef nxtRaw
                                  writeRef nxtRef curRaw
                    withCuDeviceArray nScratch $ \dScratch ->
                      withCuDeviceArray ctxBytes $ \dCtx ->
                        withCuDeviceArray bufBytes $ \dBufA ->
                          withCuDeviceArray bufBytes $ \dBufB ->
                            withCuDeviceArray (sizeOf (0 :: Int64)) $ \dTBox ->
                              withCuDeviceArray allDiagsBytes $ \dDiags ->
                                withDevicePtrArray [dTBox, dCtx, dBufA, dBufB] $ \dInArr ->
                                  withDevicePtrArray [dDiags] $ \dOutArr ->
                                    withJanusCUDACooperativeWithBounds feats mBoundsCoop False dev ctx buildCfg coopKernel $ \launchFn -> do
                                      when (ctxSize > 0) $
                                        cuMemcpyHtoD dCtx (castPtr ctxPtr) (fromIntegral (ctxSize * elemSize))
                                      when (stSize > 0) $
                                        cuMemcpyHtoD dBufA (castPtr initPtr) (fromIntegral (stSize * elemSize))
                                      launchFn lcfgCoop dInArr dScratch dOutArr
                                      cuCtxSynchronize
                                      let !finalDev = if even nSteps then dBufA else dBufB
                                      when (stSize > 0) $
                                        cuMemcpyDtoH (castPtr finalPtr) finalDev (fromIntegral (stSize * elemSize))
                                      when (diagSize > 0) $
                                        cuMemcpyDtoH (castPtr diagsPtr) dDiags (fromIntegral (fromIntegral nSteps * diagRowBytes))
                  _ -> error "evalIterateCUDA: expected 3 input names [t, ctx, state]"
                else do
                  let withMaybePre Nothing k = k Nothing
                      withMaybePre (Just prePrep) k =
                        withCompiledPreparedCUDA feats dev ctx buildCfg prePrep cfg' dEnv inNames (k . Just)
                  withCuDeviceArray nScratch $ \dScratch ->
                    withCuDeviceArray ctxBytes $ \dCtx ->
                      withCuDeviceArray bufBytes $ \dBufA ->
                        withCuDeviceArray bufBytes $ \dBufB ->
                          withCuDeviceArray (sizeOf (0 :: Int64)) $ \dTBox ->
                            withCuDeviceArray allDiagsBytes $ \dDiags ->
                              withDevicePtrArray [dTBox, dCtx, dBufA] $ \dInArrA ->
                                withDevicePtrArray [dTBox, dCtx, dBufB] $ \dInArrB ->
                                  withDevicePtrArray [dBufB] $ \dOutArrB ->
                                    withDevicePtrArray [dBufA] $ \dOutArrA ->
                                      alloca @Int64 $ \hTBox ->
                                        withMaybePre mPrePrep $ \mLaunchPre ->
                                          withCompiledPreparedCUDA feats dev ctx buildCfg loopPrep cfg' dEnv inNames $ \launchLoop -> do
                                            when (ctxSize > 0) $
                                              cuMemcpyHtoD dCtx (castPtr ctxPtr) (fromIntegral (ctxSize * elemSize))
                                            when (stSize > 0) $
                                              cuMemcpyHtoD dBufA (castPtr initPtr) (fromIntegral (stSize * elemSize))
                                            case mLaunchPre of
                                              Just launchPre -> do
                                                FS.poke hTBox (0 :: Int64)
                                                cuMemcpyHtoD dTBox (castPtr hTBox) (fromIntegral (sizeOf (0 :: Int64)))
                                                launchPre dInArrA dScratch dOutArrB
                                              Nothing -> pure ()
                                            let loop !t !useA
                                                  | t >= nSteps = do
                                                      cuCtxSynchronize
                                                      let !finalDev = if useA then dBufA else dBufB
                                                      when (stSize > 0) $
                                                        cuMemcpyDtoH (castPtr finalPtr) finalDev (fromIntegral (stSize * elemSize))
                                                      when (diagSize > 0) $
                                                        cuMemcpyDtoH (castPtr diagsPtr) dDiags (fromIntegral (fromIntegral nSteps * diagRowBytes))
                                                  | otherwise = do
                                                      FS.poke hTBox t
                                                      cuMemcpyHtoD dTBox (castPtr hTBox) (fromIntegral (sizeOf (0 :: Int64)))
                                                      let (!inArr, !outArr, !nxtBuf) =
                                                            if useA
                                                              then (dInArrA, dOutArrB, dBufB)
                                                              else (dInArrB, dOutArrA, dBufA)
                                                      launchLoop inArr dScratch outArr
                                                      when (diagSize > 0) $ do
                                                        let !srcDiag = plusCUdeviceptr nxtBuf (stSize * elemSize)
                                                            !dstDiag = plusCUdeviceptr dDiags (fromIntegral t * diagRowBytes)
                                                        cuMemcpyDtoD dstDiag srcDiag (fromIntegral diagRowBytes)
                                                      loop (t + 1) (not useA)
                                            loop 0 True
  where
    elemSize = sizeOf (undefined :: a)

-- | Execute a pre-planned 'PreparedCUDA' graph on the CPU CUDA simulator
-- ('CUDAIOM') using caller-provided input\/scratch\/output pointer arrays.
evalPreparedCUDAIO ::
  PreparedCUDA i a ->
  CUDACompileConfig ->
  DimEnv ->
  [Text.Text] ->
  Ptr (Ptr Word8) ->
  Ptr Word8 ->
  Ptr (Ptr Word8) ->
  IO ()
evalPreparedCUDAIO prep cfg dEnv inNames inArr scratchP outArr =
  let runner = mkCUDAIORunner inArr scratchP outArr
   in case prep of
        PreparedCUDAClassic plan _ mRoot ->
          runMultiPlanWithRunner runner cfg dEnv inNames [spRootDigest plan] (maybe [] (: []) mRoot) plan
        PreparedCUDAILP cplan _ mRoot ->
          runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] (maybe [] (: []) mRoot) cplan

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
      prep = prepareNodeCUDA cfg dEnv rawNode
      nOut = sixEvalSize dEnv (six @i)
      nScratch = max 8 (preparedCUDAScratchBytes prep)
  withHostPtrs hostInputs $ \inPtrs ->
    withHostPtrArray (map snd inPtrs) $ \inArr ->
      allocaAligned @Word8 nScratch $ \scratchP ->
        allocaAligned @a (max 1 nOut) $ \outP ->
          withHostPtrArray [castPtr outP] $ \outArr -> do
            evalPreparedCUDAIO prep cfg dEnv (map fst inPtrs) inArr scratchP outArr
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
          plan = prepareScheduledPlanCUDA cfg dEnv (scheduleNode (cudaPlanConfig cfg) dEnv fused)
          nScratch = planTotalScratchCUDA cfg (spScratchBytes plan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runMultiPlanWithRunner runner cfg dEnv (map fst inPtrs) [spRootDigest plan] [SomeRawNode fused] plan
                (res, s1, tr) <- runConcurrent sched mem s0 fullAct
                case res of
                  Left cond -> pure (Left cond, s1, tr)
                  Right () -> do
                    vec <- VS.generateM nOut (\k -> JM.peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
                    pure (Right vec, s1, tr)
    OptILP ilpCfg -> do
      let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv rawNode)
          nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            allocaAligned @a (max 1 nOut) $ \outP ->
              withHostPtrArray [castPtr outP] $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv (map fst inPtrs) [cpRootDigest cplan] [SomeRawNode rawNode] cplan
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
evalMultiTensorCUDAIO cfg dEnv hostInputs nodes =
  case cudaOptBackend cfg of
    OptClassic -> do
      let fusedNodes = fuseMultiNodes (cudaFuseConfig cfg) nodes
          (plan0, outDigs) = scheduleMultiNodes (cudaPlanConfig cfg) dEnv fusedNodes
          plan = prepareScheduledPlanCUDA cfg dEnv plan0
          nScratch = planTotalScratchCUDA cfg (spScratchBytes plan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
              withHostPtrArray (map snd outBufs) $ \outArr -> do
                let runner = mkCUDAIORunner inArr scratchP outArr
                runMultiPlanWithRunner runner cfg dEnv (map fst inPtrs) outDigs fusedNodes plan
                readMultiOutBuffersCUDA dEnv outBufs
    OptILP ilpCfg -> do
      let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv nodes)
          nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
              withHostPtrArray (map snd outBufs) $ \outArr -> do
                let runner = mkCUDAIORunner inArr scratchP outArr
                runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv (map fst inPtrs) (cpOutputList cplan) nodes cplan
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
evalMultiTensorCUDADejaFu cfg dEnv hostInputs nodes =
  case cudaOptBackend cfg of
    OptClassic -> do
      let fusedNodes = fuseMultiNodes (cudaFuseConfig cfg) nodes
          (plan0, outDigs) = scheduleMultiNodes (cudaPlanConfig cfg) dEnv fusedNodes
          plan = prepareScheduledPlanCUDA cfg dEnv plan0
          nScratch = planTotalScratchCUDA cfg (spScratchBytes plan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
              withHostPtrArray (map snd outBufs) $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runMultiPlanWithRunner runner cfg dEnv (map fst inPtrs) outDigs fusedNodes plan
                (res, (), tr) <- runConcurrent roundRobinSched defaultMemType () fullAct
                case res of
                  Left cond -> pure (Left cond, tr)
                  Right () -> do
                    vecs <- readMultiOutBuffersCUDA dEnv outBufs
                    pure (Right vecs, tr)
    OptILP ilpCfg -> do
      let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg ilpCfg) (cudaPlanConfig cfg) dEnv nodes)
          nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
      withHostPtrs hostInputs $ \inPtrs ->
        withHostPtrArray (map snd inPtrs) $ \inArr ->
          allocaAligned @Word8 nScratch $ \scratchP ->
            withMultiOutBuffersCUDA dEnv nodes $ \outBufs ->
              withHostPtrArray (map snd outBufs) $ \outArr -> do
                let runner = mkCUDADejaFuRunner cudaSM80 inArr scratchP outArr
                    fullAct = runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv (map fst inPtrs) (cpOutputList cplan) nodes cplan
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
