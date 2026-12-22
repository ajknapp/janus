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
import Control.Exception (bracketOnError)
import Control.Lens ((^.))
import Control.Monad (foldM, forM_, replicateM, unless, when, zipWithM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Control.Monad.Writer.Strict (Writer, execWriter, tell)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS8
import Data.Functor.Identity (Identity (..))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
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
import qualified Data.Text.Encoding as TE
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT, typeRep)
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
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir)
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
    launchCachedJanusCUDA3Ptrs,
    showJanusCUDA,
    showJanusCUDAWithHints,
    withCuDeviceArray,
    withJanusCUDACooperativeWithHints,
    withJanusCUDAWithHints,
    withJanusCUDAWithHintsAndFiles,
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
    MachineProfile (..),
    MathPrecisionPolicy (..),
    WMMAShape (..),
    a100Profile,
    observeGPUProfile,
    resolveEnvMachineProfile,
  )
import Janus.Backend.C.Target (CUDAFeatures (..), SyncOptHints (..), cudaSM80, observeCUDAFeatures)
import Janus.Command.Cond (CmdCond (..), whenM_)
import qualified Janus.Command.Memory as JM
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..), allocaAligned)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdLocalFun (emitLocalFunArgsM_), KnownJanusType, withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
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
    SomeSparsePatch (..),
    SparsePatchMode (..),
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterInputNames,
    clusterManifestOutputs,
    clusterRawDeps,
    repackClusterPlanWavefront,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    SomeRawNode (..),
    defaultGPUILPConfig,
    greedyGPUILPConfig,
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
    ContractStepSrc (..),
    ContractWaveStep (..),
    STMTabPlan (..),
    analyzeSTMTabPlan,
    contractTreeMaxElems,
    emptySTMTabPlan,
    planContractScratch,
    planContractWavefront,
    planContractWavefrontWith,
    stMultiDirectOutMap,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    StepIdx (..),
    digestAliasesFromMap,
    digestAliasesToMap,
    emptyDigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    CostModel (cmMemoryWeight, cmName),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig (..), defaultPlanConfig)
import Janus.Tensor.Custom (CUDAKernelLowering (..), HShapes (..), HViews (..), KernelPrimSpec (..))
import Janus.Tensor.Foil
  ( Name,
    NameBinder,
    S (..),
    VarRole (..),
    binderId,
    nameId,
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
    MonoidSpec (..),
    RawExpr (..),
    RawIx (..),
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
    monoidSpecAccBytes,
    rawExprDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    stMultiOutDigest,
    stOutSpecsIds,
  )
import Janus.Tensor.Index
  ( DimEnv,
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
import System.Directory (doesFileExist, removePathForcibly, renameFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, openTempFile)
import Text.Read (readMaybe)
import Janus.Tensor.Lower.GridProgram
  ( execGridWaves,
    execGridWavesWithBlock0,
    planClusterWaves,
  )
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
    scheduleGridWaves,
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
    atomicAddScalarElemE,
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
    scalarAddE,
    serialUpdateDigestElemE,
    sfFst,
    sfSnd,
    collectSTMTabShapes,
    stContractStaticBounds,
    stStmtsHasParallelSized,
    tryCompileFastBoolIO,
    tryCompileFastForStridedIO,
    tryCompileFastSimpleSTStmtsIO,
    tryEvalConstSmallTable,
    tryRunFastClusterBindingsRangeIO,
    tryRunFastSimpleSTParForIO,
    withFastSlotBuf,
    writeDigestElemE,
    writeFastSlotI,
    writeSTRefVal,
  )
import Janus.Tensor.Lower.CPU.BLIS (readPtrWithLayout, writePtrWithLayout)
import Janus.Tensor.Lower.CPU.Core
  ( analyzeSTOutline,
    copyFrozenMTabWithPost,
    defaultCompileConfig,
    readDigestElemE,
    resolveEnvAlias,
    stMultiOutDigestsList,
    stMultiOutSpecsTag,
    withOutlinePtrs,
  )
import Janus.Tensor.Lower.CUDA.Kernels
  ( CUDAIndexMap (..),
    CUDAInputSource (..),
    GemmStrides (..),
    canUseWarpTiledGemmFP32,
    cudaRegTiledGemmKernelFull,
    cudaTiledTransposeBatchedKernelWithIO,
    cudaWMMAGemmTF32MultiWarpWithIO,
    cudaWarpBlockScanAcc,
    cudaWarpBlockScanAccWithBlk,
    cudaWarpReduceVal,
    cudaWarpTiledGemmFP32KernelWithIO,
    gemmStridesToIndexMaps,
    monoidSupportsWarpShfl,
  )
import Janus.Tensor.Lower.Vectorize
  ( LayoutVecCap (..),
    OuterUnswitchPlan (..),
    SKMultiRHS (..),
    SKTileSource (..),
    Stencil1DMatch (..),
    Stencil2DMatch (..),
    Stencil2DPlane (..),
    SymbolicKernel2DMatch (..),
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
    matchSymbolicKernel2D,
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
    cudaILPConfig :: !ILPConfig,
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
      cudaILPConfig = greedyGPUILPConfig,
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
      cudaILPConfig = defaultGPUILPConfig {ilpHardwareProfile = HWProfileGPU gpu},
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
    crmLaunchSingleBlock ::
      CUlaunchConfig ->
      Maybe (Int, Int) ->
      TensorCUDAKernel cudaM e ->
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
      crmLaunchSingleBlock = f,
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
    cesAliases :: !DigestAliases,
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

bufRefOfNode :: DigestAliases -> RawNode n i a -> CUDABufRef
bufRefOfNode aliases = go
  where
    aliasMem d = resolveDigestKey aliases d /= d
    go :: RawNode m j b -> CUDABufRef
    go (NInput _ nm _) = BufNodeInput nm
    go (NAnnotate d _ inner) | aliasMem d = go inner
    go (NReindex d (MorphIso iso) inner) | isOrdinalIdentityIso iso && aliasMem d = go inner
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

resolveSpecAlias :: DigestAliases -> Digest -> Digest
resolveSpecAlias = resolveDigestKey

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
coopReduceScratchBytes cfg = 8 * coopReduceSlotBytes cfg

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
exprBodyWeight :: RawExpr n a -> Int
exprBodyWeight root = fst (go Set.empty root)
  where
    goH :: forall m ts. Set.Set Digest -> HExprArgs m ts -> (Int, Set.Set Digest)
    goH s HANil = (0, s)
    goH s (HACons e rest) =
      let (w1, s1) = go s e
          (w2, s2) = goH s1 rest
       in (w1 + w2, s2)
    go1 :: forall m c. Int -> Set.Set Digest -> RawExpr m c -> (Int, Set.Set Digest)
    go1 w s0 x = let (w1, s1) = go s0 x in (w + w1, s1)
    go2 :: forall m1 m2 c d. Int -> Set.Set Digest -> RawExpr m1 c -> RawExpr m2 d -> (Int, Set.Set Digest)
    go2 w s0 x y = let (w1, s1) = go s0 x; (w2, s2) = go s1 y in (w + w1 + w2, s2)
    go3 :: forall m c d. Int -> Set.Set Digest -> RawExpr m Bool -> RawExpr m c -> RawExpr m d -> (Int, Set.Set Digest)
    go3 w s0 c t f = let (w1, s1) = go s0 c; (w2, s2) = go s1 t; (w3, s3) = go s2 f in (w + w1 + w2 + w3, s3)
    go :: forall m b. Set.Set Digest -> RawExpr m b -> (Int, Set.Set Digest)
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

bindingsBodyWeight :: [SomeClusterBinding l] -> Int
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
evalHoistedReducesCUDA blkSz (hr0@(HoistedReduce vid0 mon0 rSh0 redVar0 (body0 :: RawExpr redL0 redA0) preLets0 guards0) : rest0) env =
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
              buildItems (HoistedReduce vid mon _ rVar (b :: RawExpr bL bA) pls _ : more) acc k =
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy bAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @bA @e $
                      withJanusType @bAcc @e $
                        withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr bAcc)) -> do
                          envItem <- evalHoistedLetsCPU pls env
                          let !fBody = compileExpr1 envItem rVar b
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
            syncBlockSmem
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
                                  syncBlockSmem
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
                                  syncBlockSmem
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
                                      syncBlockSmem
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
            syncBlockSmem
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
              syncBlockSmem
              readRef outRef

-- | Whether a hoisted reduction is large enough to warrant an all-SM 2-phase
-- cooperative grid reduction (using @coopReduceBuf@ + 'syncGrid') rather than
-- CTA-local warp-shuffle reduction ('evalHoistedReducesCUDA', zero 'syncGrid').
isGridHoistedReduce :: DimEnv -> Int -> HoistedReduce -> Bool
isGridHoistedReduce dEnv blkSz (HoistedReduce _ m sh _ _ _ _) =
  sixEvalSize dEnv sh > max 32 blkSz
    && case lowerMonoidSpec m of
      LoweredMonoid (_ :: Proxy acc) _ _ _ _ -> sizeOf (undefined :: acc) <= 16

-- | Hoist loop-invariant 'EReduce' expressions out of an @nSrc <= 1@
-- 'ClusterScatter' (both @preBs@ and every scatter value expression) by
-- temporarily packing scatter value expressions as synthetic bindings and
-- running 'hoistBindingsInvariantReduces' (giving full CSE across scatters).
hoistScatterInvariantReduces ::
  forall l.
  DimEnv ->
  [SomeClusterBinding l] ->
  [SomeScatterOp l] ->
  ([HoistedReduce], [SomeClusterBinding l], [SomeScatterOp l])
hoistScatterInvariantReduces dEnv preBs scats =
  let nPre = length preBs
      synBs =
        [ SomeClusterBinding sDig (unsafeNameInScope (-200000 - idx)) False nDst elemB valE
        | (idx, SomeScatterOp sDig _ _ nDst elemB _ valE) <- zip [0 :: Int ..] scats
        ]
      (hReds, allBs') = hoistBindingsInvariantReduces dEnv (-1) 1 (preBs ++ synBs)
      (preBs', synBs') = splitAt nPre allBs'
      scats' = zipWith replaceVal scats synBs'
      replaceVal :: SomeScatterOp l -> SomeClusterBinding l -> SomeScatterOp l
      replaceVal (SomeScatterOp sDig sMon sSh nDst elemB dstIx (_ :: RawExpr l a)) (SomeClusterBinding _ _ _ _ _ (valE' :: RawExpr l b)) =
        case eqT @a @b of
          Just Refl -> SomeScatterOp sDig sMon sSh nDst elemB dstIx valE'
          Nothing -> error "hoistScatterInvariantReduces: type mismatch"
   in (hReds, preBs', scats')

-- | All-SM 2-phase cooperative grid reduction for hoisted loop-invariant
-- 'EReduce' expressions using 4 disjoint slots in @coopReduceBuf@ + @syncGrid@.
-- | Cooperative grid-wide batched evaluation of 'HoistedReduce's.
-- Groups up to 8 independent same-domain reductions into ONE shared grid-stride
-- loop and only 2 @syncGrid@ barriers total, rotating across 8 disjoint banks
-- so consecutive batches avoid inter-batch WAR @syncGrid@ barriers until wrap.
{-# INLINABLE evalHoistedReducesGridCUDA #-}
evalHoistedReducesGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  Int -> -- slotBytes (coopReduceSlotBytes cfg)
  Int -> -- blkSz
  e (Ptr Word8) ->
  Int -> -- slotBase in [0..7]
  Int -> -- usedSinceSync (slots written since last WAR syncGrid)
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesGridCUDA _ _ _ _ _ [] env = pure env
evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf slotBase usedSinceSync (hr0@(HoistedReduce vid0 _ rSh0 _ _ _ gs0) : rest0) env =
  let dEnv = leDimEnv env
      redDim = sixEvalSize dEnv rSh0
      guardKey = map rawExprDigest
      gKey0 = guardKey gs0
      canGridRed hr@(HoistedReduce _ _ sh _ _ _ _) =
        sixEvalSize dEnv sh == redDim && isGridHoistedReduce dEnv blkSz hr
      peelFor :: Int -> [Digest] -> Int -> IS.IntSet -> [HoistedReduce] -> ([HoistedReduce], [HoistedReduce])
      peelFor _ _ 0 _ xs = ([], xs)
      peelFor _ _ _ _ [] = ([], [])
      peelFor targetDim targetGKey remCap seenVids xs@(hr@(HoistedReduce v1 _ sh _ _ _ gs1) : more)
        | sixEvalSize dEnv sh == targetDim
            && guardKey gs1 == targetGKey
            && isGridHoistedReduce dEnv blkSz hr
            && not (hoistedReduceMentionsAnyVar seenVids hr) =
            let (bs, tailRest) = peelFor targetDim targetGKey (remCap - 1) (IS.insert v1 seenVids) more
             in (hr : bs, tailRest)
        | otherwise = ([], xs)
      nextGridBatchLen :: [HoistedReduce] -> Int
      nextGridBatchLen [] = 0
      nextGridBatchLen (h@(HoistedReduce v _ sh _ _ _ gs) : more)
        | isGridHoistedReduce dEnv blkSz h =
            1 + length (fst (peelFor (sixEvalSize dEnv sh) (guardKey gs) 7 (IS.singleton v) more))
        | otherwise = nextGridBatchLen more
   in if canGridRed hr0
        then do
          let (extraHrs, restAfter) = peelFor redDim gKey0 7 (IS.singleton vid0) rest0
              batchHrs = hr0 : extraHrs
              batchLen = length batchHrs
          batchWithEnvs <-
            mapM
              (\hr@(HoistedReduce _ _ _ _ _ pls _) -> (\eIt -> (hr, eIt)) <$> evalHoistedLetsCPU pls env)
              batchHrs
          let envHead = case batchWithEnvs of
                ((_, e0) : _) -> e0
                [] -> env
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
              blkE = fromIntegral (max 1 blkSz) :: e Int64
              gIters = (gDimE + blkE - 1) `quotient` blkE
              runBatchCore :: m [(Int, SomeExp e)]
              runBatchCore = do
                items <-
                  mapM
                    ( \(jIdx, (HoistedReduce vid mon _ rVar (b :: RawExpr bL bA) _ _, envItem)) ->
                        case lowerMonoidSpec mon of
                          LoweredMonoid (_ :: Proxy bAcc) emptyM injectM combineM finalizeM ->
                            withJanusType @bA @e $
                              withJanusType @bAcc @e $ do
                                let !fBody = compileExpr1 envItem rVar b
                                    !combFn = compileLoweredCombine dEnv mon combineM
                                    slotIdx = (slotBase + jIdx) `mod` 8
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
                    (zip [0 :: Int ..] batchWithEnvs)
                gridStride1D redDim $ \k ->
                  mapM_ (\it -> cgbStep it k) items
                mapM_ cgbPhase1 items
                syncGrid
                whenM_ (bid `eq` 0) $
                  mapM_ cgbPhase2 items
                syncGrid
                mapM cgbReadFin items
          boundPairs <-
            if null gs0
              then runBatchCore
              else do
                cond <- evalHoistedGuardsCPU gs0 envHead
                let allocGuardRef :: HoistedReduce -> m (Int, SomeRef m e)
                    allocGuardRef (HoistedReduce vid mon _ _ (_ :: RawExpr bL bA) _ _) =
                      withJanusType @bA @e $ do
                        r <- evalMonoidEmptyValE dEnv mon >>= newRef
                        pure (vid, SomeRef r)
                    writeGuardRef :: (Int, SomeRef m e) -> (Int, SomeExp e) -> m ()
                    writeGuardRef (_, SomeRef (r :: Ref m e rA)) (_, SomeExp (v :: e vA)) =
                      case eqT @rA @vA of
                        Just Refl -> writeRef r v
                        Nothing -> error "evalHoistedReducesGridCUDA: guarded ref type mismatch"
                    readGuardRef :: (Int, SomeRef m e) -> m (Int, SomeExp e)
                    readGuardRef (vid, SomeRef (r :: Ref m e rA)) =
                      withJanusType @rA @e $ do
                        v <- readRef r
                        pure (vid, SomeExp v)
                resRefs <- mapM allocGuardRef batchHrs
                whenM_ cond $ do
                  vals <- runBatchCore
                  zipWithM_ writeGuardRef resRefs vals
                mapM readGuardRef resRefs
          let nextSlotBase = (slotBase + batchLen) `mod` 8
              usedAfter = usedSinceSync + batchLen
              nxtLen = nextGridBatchLen restAfter
              needWarSync = nxtLen > 0 && usedAfter + nxtLen > 8
          when needWarSync syncGrid
          let envNext = foldl' (\eAcc (v, se) -> eAcc {leScalarVars = IM.insert v se (leScalarVars eAcc)}) env boundPairs
              usedNext = if needWarSync then 0 else usedAfter
          evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf nextSlotBase usedNext restAfter envNext
        else do
          let (ctaChunk, afterCta) = span (not . isGridHoistedReduce dEnv blkSz) (hr0 : rest0)
          envNext <- evalHoistedReducesCUDA blkSz ctaChunk env
          evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf slotBase usedSinceSync afterCta envNext

-- | Lead-thread-only continuation variant of 'evalHoistedReducesGridCUDA' for
-- scalar (@nElems == 1@) clusters: on the final unguarded batch, executes
-- @cgbReadFin@ and the lead-thread continuation directly inside
-- @blockIdx.x == 0 && threadIdx.x == 0@ after Phase 2, eliminating the
-- broadcast @syncGrid@ (1 @syncGrid@ total for up to 8 batched reductions!).
{-# INLINABLE evalHoistedReducesGridCUDALead0 #-}
evalHoistedReducesGridCUDALead0 ::
  forall m e.
  (CmdCUDA m e) =>
  Int -> -- slotBytes
  Int -> -- blkSz
  e (Ptr Word8) ->
  Int -> -- slotBase in [0..7]
  Int -> -- usedSinceSync
  [HoistedReduce] ->
  LowerEnv m e ->
  (LowerEnv m e -> m ()) ->
  m ()
evalHoistedReducesGridCUDALead0 _ _ _ _ _ [] env runLead0 = do
  ti <- ask
  let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
  whenM_ ((bid `eq` 0) `land` (tx `eq` 0)) (runLead0 env)
evalHoistedReducesGridCUDALead0 slotBytes blkSz coopReduceBuf slotBase usedSinceSync hrs@(hr0@(HoistedReduce vid0 _ rSh0 _ _ _ gs0) : rest0) env runLead0 =
  let dEnv = leDimEnv env
      redDim = sixEvalSize dEnv rSh0
      guardKey = map rawExprDigest
      gKey0 = guardKey gs0
      canGridRed hr@(HoistedReduce _ _ sh _ _ _ _) =
        sixEvalSize dEnv sh == redDim && isGridHoistedReduce dEnv blkSz hr
      peelFor :: Int -> [Digest] -> Int -> IS.IntSet -> [HoistedReduce] -> ([HoistedReduce], [HoistedReduce])
      peelFor _ _ 0 _ xs = ([], xs)
      peelFor _ _ _ _ [] = ([], [])
      peelFor targetDim targetGKey remCap seenVids xs@(hr@(HoistedReduce v1 _ sh _ _ _ gs1) : more)
        | sixEvalSize dEnv sh == targetDim
            && guardKey gs1 == targetGKey
            && isGridHoistedReduce dEnv blkSz hr
            && not (hoistedReduceMentionsAnyVar seenVids hr) =
            let (bs, tailRest) = peelFor targetDim targetGKey (remCap - 1) (IS.insert v1 seenVids) more
             in (hr : bs, tailRest)
        | otherwise = ([], xs)
   in if canGridRed hr0 && null gs0
        then
          let (extraHrs, restAfter) = peelFor redDim gKey0 7 (IS.singleton vid0) rest0
              batchHrs = hr0 : extraHrs
           in if null restAfter
                then do
                  batchWithEnvs <-
                    mapM
                      (\hr@(HoistedReduce _ _ _ _ _ pls _) -> (\eIt -> (hr, eIt)) <$> evalHoistedLetsCPU pls env)
                      batchHrs
                  ti <- ask
                  let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
                      blkE = fromIntegral (max 1 blkSz) :: e Int64
                      gIters = (gDimE + blkE - 1) `quotient` blkE
                  items <-
                    mapM
                      ( \(jIdx, (HoistedReduce vid mon _ rVar (b :: RawExpr bL bA) _ _, envItem)) ->
                          case lowerMonoidSpec mon of
                            LoweredMonoid (_ :: Proxy bAcc) emptyM injectM combineM finalizeM ->
                              withJanusType @bA @e $
                                withJanusType @bAcc @e $ do
                                  let !fBody = compileExpr1 envItem rVar b
                                      !combFn = compileLoweredCombine dEnv mon combineM
                                      slotIdx = (slotBase + jIdx) `mod` 8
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
                      (zip [0 :: Int ..] batchWithEnvs)
                  gridStride1D redDim $ \k ->
                    mapM_ (\it -> cgbStep it k) items
                  mapM_ cgbPhase1 items
                  syncGrid
                  whenM_ (bid `eq` 0) $ do
                    mapM_ cgbPhase2 items
                    whenM_ (tx `eq` 0) $ do
                      boundPairs <- mapM cgbReadFin items
                      let envFin = foldl' (\eAcc (v, se) -> eAcc {leScalarVars = IM.insert v se (leScalarVars eAcc)}) env boundPairs
                      runLead0 envFin
                else do
                  envHoist <- evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf slotBase usedSinceSync hrs env
                  ti <- ask
                  let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                      bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                  whenM_ ((bid `eq` 0) `land` (tx `eq` 0)) (runLead0 envHoist)
        else do
          envHoist <- evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf slotBase usedSinceSync hrs env
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          whenM_ ((bid `eq` 0) `land` (tx `eq` 0)) (runLead0 envHoist)

--------------------------------------------------------------------------------
-- 2. Polymorphic `CmdCUDA` Kernel Templates (Native GPU + CUDAIO + CUDADejaFu!)
--------------------------------------------------------------------------------

-- | Staged elementwise kernel setup for 'NFor' using direct @tid < N@ indexing
-- when the launch grid covers @nElems@: preloads scalar nodes and compiles
-- @body@ ONCE per launch before executing across threads.
cudaForKernel ::
  forall n a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Int ->
  RawExpr n a ->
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
  forall n i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  Int ->
  Int ->
  RawIx n i ->
  RawExpr n a ->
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
          mWmmaBounds = adaptiveLaunchBounds lcfg 32 (fmap (\gs -> (32 * nWarps, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched)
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
                mTinyBounds = adaptiveLaunchBounds lcfgTiny 24 (fmap (\gs -> (cudaBlockSize cfg, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mSched)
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

isAccumWriteCUDA :: AccumStmt n i a -> Bool
isAccumWriteCUDA (AccumWrite {}) = True
isAccumWriteCUDA _ = False

-- | Statically evaluate a constant 'RawIx' to its flat row-major ordinal.
evalConstIxOrd :: DimEnv -> RawIx n k -> Maybe Int
evalConstIxOrd dEnv = \case
  RIxConst k _ -> Just k
  RIxPair a b -> do
    oa <- evalConstIxOrd dEnv a
    ob <- evalConstIxOrd dEnv b
    let szB = sixEvalSize dEnv (rawIxShape b)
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
    evalConstInt64 :: RawExpr n Int64 -> Maybe Int64
    evalConstInt64 = \case
      ELit _ k -> Just k
      EBinOp _ BAdd x y -> (+) <$> evalConstInt64 x <*> evalConstInt64 y
      EBinOp _ BSub x y -> (-) <$> evalConstInt64 x <*> evalConstInt64 y
      EBinOp _ BMul x y -> (*) <$> evalConstInt64 x <*> evalConstInt64 y
      _ -> Nothing

-- | Collect the sorted unique constant target ordinals of an 'AccumStmt' body
-- iff EVERY 'AccumWrite' inside targets a statically constant in-bounds ordinal.
extractConstAccumTargets :: forall n i a. DimEnv -> Int -> [AccumStmt n i a] -> Maybe [Int]
extractConstAccumTargets dEnv nElems stms = IS.toAscList <$> goList IS.empty stms
  where
    goList :: forall m. IS.IntSet -> [AccumStmt m i a] -> Maybe IS.IntSet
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
  forall n i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                execAccumBodySerialCUDA mon outRef (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Execute 'AccumStmt's into a raw pointer @dstPtr@ (e.g., @__shared__@
-- array) via 'monoidSpecAtomicUpdate', batching sibling 'AccumWrite's.
execAccumBodyPtrAtomicCUDA ::
  forall n i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                execAccumBodyPtrAtomicCUDA mon dstPtr (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

-- | Execute constant-target 'AccumStmt's into per-thread private register
-- 'Ref's (zero atomics, zero shared-mem bank conflicts, batched writes!).
execAccumToRefsCUDA ::
  forall n i a acc m e.
  (CmdCUDA m e, TensorScalar a, KnownJanusType e acc) =>
  (e a -> m (e acc)) ->
  (e acc -> e acc -> m (e acc)) ->
  IM.IntMap (Ref m e acc) ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                execAccumToRefsCUDA injectFn combFn refMap (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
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
  forall n i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar a) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  MonoidSpec a ->
  Int -> -- logical nElems
  Int -> -- physical physElems
  CUDABufRef ->
  [AccumStmt n i a] ->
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
                        execAccumBodySerialCUDA mon outRef (env {leIxVars = IM.insert (binderId v) (0 :: e Int64) (leIxVars env)}) body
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
                                        execAccumToRefsCUDA injFn combFn refMap (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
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
                                            execAccumBodyPtrAtomicCUDA mon sAcc (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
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
                                execAccumBodyPtrAtomicCUDA mon sAcc (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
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
  forall n i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorScalar a) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  DimEnv ->
  MonoidSpec a ->
  CUDABufRef ->
  [AccumStmt n i a] ->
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
              execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
      other ->
        launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env ->
          execAccumBodyCUDA mon outRef env [other]

execAccumBodyCUDA ::
  forall n i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                execAccumBodyCUDA mon outRef (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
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

data MultiBlockSTParMatch (n :: S) where
  MultiBlockSTParMatch ::
    ![STStmt n] ->
    !Int ->
    !(NameBinder IxR n l) ->
    ![STStmt l] ->
    MultiBlockSTParMatch n

-- | Detect a top-level purely-parallel multi-block 'STParFor' (e.g.,
-- @raytrace@'s 750,000-ray generator: read-only / overwrite-before-read
-- direct-out 'STNewMTab's followed by ONE 'STParFor' with no collective ops
-- and no cross-thread reads of output MTabs).
matchMultiBlockSTParFor ::
  forall n.
  DimEnv ->
  STMTabPlan ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  Maybe (MultiBlockSTParMatch n)
matchMultiBlockSTParFor dEnv stPlan inits stms =
  let (allocs, rest) = span (\case STNewMTab {} -> True; _ -> False) stms
      directIds = IM.keysSet (stmpDirectOutIds stPlan)
      skipIds = stmpSkipInitIds stPlan
      roIds = stmpReadOnlyIds stPlan
      allocOk :: STStmt n -> Bool
      allocOk = \case
        STNewMTab tid _ _ ->
          let t = nameId tid
           in (IS.member t directIds && IS.member t skipIds)
                || (IS.member t roIds && IM.notMember t inits)
        _ -> False
      bodyHasCollective :: forall m. [STStmt m] -> Bool
      bodyHasCollective = any $ \case
        STNewMTab {} -> True
        STParFor {} -> True
        STReduce {} -> True
        STContractUpdate {} -> True
        STFor _ _ b -> bodyHasCollective b
        STWhile _ b -> bodyHasCollective b
        STWhen _ b -> bodyHasCollective b
        _ -> False
      exprReadsAnyTab :: forall m t. IS.IntSet -> RawExpr m t -> Bool
      exprReadsAnyTab tids = goE
        where
          goH :: forall m1 ts. HExprArgs m1 ts -> Bool
          goH HANil = False
          goH (HACons e r) = goE e || goH r
          goIx :: forall m1 k. RawIx m1 k -> Bool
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
          goE :: forall m1 a. RawExpr m1 a -> Bool
          goE = \case
            EReadMTab _ t _ ix -> IS.member (nameId t) tids || goIx ix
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
      bodyReadsAnyTab :: forall m. IS.IntSet -> [STStmt m] -> Bool
      bodyReadsAnyTab tids = any $ \case
        STNewRef _ e -> exprReadsAnyTab tids e
        STWriteRef _ e -> exprReadsAnyTab tids e
        STWriteMTab _ _ _ e -> exprReadsAnyTab tids e
        STAtomicAddMTab tid _ _ e -> IS.member (nameId tid) tids || exprReadsAnyTab tids e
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
              Just (MultiBlockSTParMatch allocs (sixEvalSize dEnv parSh) pv parBody)
        _ -> Nothing

-- | Block-size-aware parallelism check for CUDA 'TensorST' blocks: keeps tiny
-- linear-algebra blocks (width <= 8, total MTab size <= 64, light bodies — e.g.
-- 6x6 Cholesky/LU/TRSM) serial on thread 0 on full-warp CTAs (@blkSz >= 32@)
-- with ZERO @__syncthreads()@, while keeping DejaFu/small-block tests and heavy
-- or wider loops cooperative.
stStmtsHasParallelForCUDA :: DimEnv -> Int -> [STStmt n] -> Bool
stStmtsHasParallelForCUDA dEnv blkSz stms0
  | blkSz < 32 = stStmtsHasParallelSized dEnv stms0
  | not (stStmtsHasParallelSized dEnv stms0) = False
  | otherwise =
      let tabShapes = collectSTMTabShapes dEnv stms0
          maxTabElems = foldl' max 0 [tot | (tot, _) <- IM.elems tabShapes]
          hasHeavyOrWide = any go stms0
          go :: forall m. STStmt m -> Bool
          go = \case
            STParFor sh _ body ->
              sixEvalSize dEnv sh > 8 || bodyHasHeavyLoop body || any go body
            STReduce _ sh _ _ _ -> sixEvalSize dEnv sh > 8
            STNewRef _ (EReduce _ _ sh _ _) -> sixEvalSize dEnv sh > 8
            STWriteRef _ (EReduce _ _ sh _ _) -> sixEvalSize dEnv sh > 8
            STContractUpdate _ _ sA sB sC _ ->
              case stContractStaticBounds dEnv tabShapes sA sB sC of
                (Just m, Just n, Just k) -> m * n > 64 || m * n * max 1 k > 512
                _ -> True
            STFor sh _ ss -> sixEvalSize dEnv sh > 0 && any go ss
            STWhile _ ss -> any go ss
            STWhen _ ss -> any go ss
            _ -> False
          bodyHasHeavyLoop :: forall m. [STStmt m] -> Bool
          bodyHasHeavyLoop = any $ \case
            STFor sh _ _ -> sixEvalSize dEnv sh > 16
            STParFor sh _ _ -> sixEvalSize dEnv sh > 8
            STReduce _ sh _ _ _ -> sixEvalSize dEnv sh > 16
            STContractUpdate {} -> True
            STNewRef _ e -> exprHeavy e
            STWriteRef _ e -> exprHeavy e
            STWriteMTab _ _ _ e -> exprHeavy e
            STAtomicAddMTab _ _ _ e -> exprHeavy e
            STWhen _ ss -> bodyHasHeavyLoop ss
            STWhile _ ss -> bodyHasHeavyLoop ss
            _ -> False
          exprHeavy :: forall m b. RawExpr m b -> Bool
          exprHeavy = \case
            ERunSTScalar {} -> True
            EReduce _ _ sh _ _ -> sixEvalSize dEnv sh > 16
            EUnOp _ _ x -> exprHeavy x
            EBinOp _ _ x y -> exprHeavy x || exprHeavy y
            ECmp _ _ x y -> exprHeavy x || exprHeavy y
            ESelect _ c t f -> exprHeavy c || exprHeavy t || exprHeavy f
            EIf _ c t f -> exprHeavy c || exprHeavy t || exprHeavy f
            ELet _ _ r b -> exprHeavy r || exprHeavy b
            ECast _ x -> exprHeavy x
            ERealPart _ x -> exprHeavy x
            EImagPart _ x -> exprHeavy x
            EMkComplex _ r i -> exprHeavy r || exprHeavy i
            EAnnotate _ _ x -> exprHeavy x
            EGuardedAffine _ _ _ _ b -> exprHeavy b
            _ -> False
       in maxTabElems > 64 || hasHeavyOrWide

-- | Launch a 'TensorST' block on CUDA with DPS 'STMTabPlan' (direct-output
-- aliasing, zero-copy read-only MTabs, overwrite-before-read init elision,
-- and full multi-block grid dispatch for top-level pure 'STParFor'!).
{-# INLINABLE launchSTBlockCUDAWithPlan #-}
{-# SPECIALIZE launchSTBlockCUDAWithPlan :: STMTabPlan -> CUDARunnerM IO CUDAIOM CUDAIO -> CUDAEnvSpec -> CUDACompileConfig -> Int -> IM.IntMap SomeSTInit -> [STStmt n] -> (Int -> IS.IntSet -> LowerEnv CUDAIOM CUDAIO -> CUDAIOM ()) -> IO () #-}
launchSTBlockCUDAWithPlan ::
  forall n baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  STMTabPlan ->
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Int -> -- extraBaseOff
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  (Int -> IS.IntSet -> LowerEnv kM kE -> kM ()) ->
  baseM ()
launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits stms afterRun =
  let bDim = coopSTBlockDim cfg
      kind = crmKind runner
      dEnv = cesDimEnv envSpec
      blk1D = max 1 (cudaBlockSize cfg)
   in case matchMultiBlockSTParFor dEnv stPlan inits stms of
        Just (MultiBlockSTParMatch allocs parN pv parBody)
          | parN >= 2 * blk1D ->
              let lcfgPar = mkLaunch1D blk1D parN
               in launchWithEnv runner envSpec lcfgPar $ \env -> do
                    let bindAlloc eAcc = \case
                          STNewMTab tid sh (initN :: RawNode n sIx sA) ->
                            let t = nameId tid
                             in case IM.lookup t (stmpDirectOutIds stPlan) of
                                  Just outDig ->
                                    eAcc {leSTMTabs = IM.insert t (SomeMTabPtr sh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                                  Nothing ->
                                    eAcc {leSTMTabs = IM.insert t (SomeMTabPtr sh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                          _ -> eAcc
                        envBound = foldl' bindAlloc env allocs
                        extraBuf = ptrAdd (leScratch envBound) (fromIntegral extraBaseOff)
                    withCUDA1DIndex lcfgPar parN $ \i -> do
                      let envI = envBound {leIxVars = IM.insert (binderId pv) i (leIxVars envBound)}
                          parHooks = defaultSerialSTHooks {sthAtomicAddMTab = atomicAddScalarElemE}
                      _ <- evalSTStmtsWithHooks parHooks extraBuf 0 envI IM.empty parBody
                      pure ()
                    -- Direct outputs are already written in-place; no post-copy needed.
                    afterRun 1 (IM.keysSet (stmpDirectOutIds stPlan)) envBound
        _ ->
          if stStmtsHasParallelForCUDA dEnv bDim stms && bDim > 1
            then case someNatVal (fromIntegral bDim) of
              SomeNat pBlk ->
                launchWithEnv runner envSpec (mkLaunch2D 1 1 bDim 1) $ \env -> do
                  let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                  unless (IM.null (stDirtyW endSt)) syncBlock
                  afterRun bDim aliasedOuts env'
            else
              launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \env -> do
                let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
                (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
                afterRun 1 aliasedOuts env'

-- | Barrier-minimizing, serial-coalescing cooperative CTA evaluator for
-- 'TensorST' on CUDA. Tracks per-'MTab' lazy dirty read\/write sets
-- ('STSyncState') so 'syncBlock' is emitted ONLY on true RAW\/WAR\/WAW hazards!
-- | Cooperative execution scope for CUDA 'TensorST' blocks:
-- * 'STCoopBlock0': single-CTA execution on block 0 using @threadIdx.x@ and @__syncthreads()@.
-- * 'STCoopFullGrid': full cooperative multi-block grid execution across all
--   @gridDim.x * blockDim.x@ threads using @gridStride1D@ and @syncGrid@.
data STCoopScope (e :: K.Type -> K.Type)
  = STCoopBlock0
  | STCoopFullGrid !(e (Ptr Word8))

-- | True when a 'TensorST' statement list uses any cooperative reduction
-- ('STReduce' or top-level 'EReduce') that touches @coopReduceBuf@ in
-- 'STCoopFullGrid' mode.
stStmtsUsesReduceCUDA :: [STStmt n] -> Bool
stStmtsUsesReduceCUDA = any go
  where
    go :: forall m. STStmt m -> Bool
    go = \case
      STNewRef _ (EReduce {}) -> True
      STWriteRef _ (EReduce {}) -> True
      STReduce {} -> True
      STFor _ _ body -> stStmtsUsesReduceCUDA body
      STWhile _ body -> stStmtsUsesReduceCUDA body
      STWhen _ body -> stStmtsUsesReduceCUDA body
      _ -> False

-- | Decide whether a CUDA 'TensorST' program should execute across the full
-- cooperative multi-block grid ('STCoopFullGrid') rather than block 0 only.
-- Supports full-grid 'STParFor', full-grid 'STReduce'/'EReduce' (for monoids
-- with accumulator <= 16 bytes), and full-grid tiled 'STContractUpdate' (for
-- dense linear algebra matrices >= 16384 elements).
stStmtsCanRunFullGridCUDA :: DimEnv -> Int -> [STStmt n] -> Bool
stStmtsCanRunFullGridCUDA dEnv blkSz stms0
  | blkSz <= 1 = False
  | otherwise =
      let (maxPar, maxMTab, hasContract, hasBlockOnly) = goList stms0
       in not hasBlockOnly && (maxPar >= 2 * blkSz || (hasContract && maxMTab >= 16384))
  where
    goList :: forall m. [STStmt m] -> (Int, Int, Bool, Bool)
    goList =
      foldl'
        ( \(mp, mm, hc, hb) s ->
            let (mp1, mm1, hc1, hb1) = go s
             in (max mp mp1, max mm mm1, hc || hc1, hb || hb1)
        )
        (0, 0, False, False)
    monFitsCoop :: (TensorScalar a) => MonoidSpec a -> Bool
    monFitsCoop m = case lowerMonoidSpec m of
      LoweredMonoid (_ :: Proxy acc) _ _ _ _ -> sizeOf (undefined :: acc) <= 16
    go :: forall m. STStmt m -> (Int, Int, Bool, Bool)
    go = \case
      STNewRef _ (EReduce _ mon _ _ _) -> (0, 0, False, not (monFitsCoop mon))
      STWriteRef _ (EReduce _ mon _ _ _) -> (0, 0, False, not (monFitsCoop mon))
      STReduce mon _ _ _ _ -> (0, 0, False, not (monFitsCoop mon))
      STContractUpdate {} -> (0, 0, True, False)
      STNewMTab _ sh _ -> (0, sixEvalSize dEnv sh, False, False)
      STParFor sh _ body ->
        let (mpB, mmB, hcB, hbB) = goList body
         in (max (sixEvalSize dEnv sh) mpB, mmB, hcB, hbB)
      STFor sh _ body ->
        if sixEvalSize dEnv sh <= 0 then (0, 0, False, False) else goList body
      STWhile _ body -> goList body
      STWhen _ body -> goList body
      _ -> (0, 0, False, False)

{-# INLINABLE evalSTStmtsCUDACoopWithPlan #-}
{-# SPECIALIZE evalSTStmtsCUDACoopWithPlan :: (KnownNat blk) => STMTabPlan -> CUDARunnerKind CUDAIOM CUDAIO -> Proxy blk -> STSyncState -> CUDAIO (Ptr Word8) -> Int -> LowerEnv CUDAIOM CUDAIO -> IM.IntMap SomeSTInit -> IS.IntSet -> [STStmt n] -> CUDAIOM (LowerEnv CUDAIOM CUDAIO, Int, STSyncState, IS.IntSet) #-}
evalSTStmtsCUDACoopWithPlan ::
  forall n blk m e.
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
  [STStmt n] ->
  m (LowerEnv m e, Int, STSyncState, IS.IntSet)
evalSTStmtsCUDACoopWithPlan = evalSTStmtsCUDACoopScoped STCoopBlock0

{-# INLINABLE evalSTStmtsCUDACoopScoped #-}
{-# SPECIALIZE evalSTStmtsCUDACoopScoped :: (KnownNat blk) => STCoopScope CUDAIO -> STMTabPlan -> CUDARunnerKind CUDAIOM CUDAIO -> Proxy blk -> STSyncState -> CUDAIO (Ptr Word8) -> Int -> LowerEnv CUDAIOM CUDAIO -> IM.IntMap SomeSTInit -> IS.IntSet -> [STStmt n] -> CUDAIOM (LowerEnv CUDAIOM CUDAIO, Int, STSyncState, IS.IntSet) #-}
evalSTStmtsCUDACoopScoped ::
  forall n blk m e.
  (CmdCUDA m e, KnownNat blk) =>
  STCoopScope e ->
  STMTabPlan ->
  CUDARunnerKind m e ->
  Proxy blk ->
  STSyncState ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  IS.IntSet ->
  [STStmt n] ->
  m (LowerEnv m e, Int, STSyncState, IS.IntSet)
evalSTStmtsCUDACoopScoped _ _ _ _ syncSt _ extraOff env _ aliased [] = pure (env, extraOff, syncSt, aliased)
evalSTStmtsCUDACoopScoped scope stPlan kind pBlk syncSt extraBuf extraOff env inits aliased stms@(s : rest) =
  let !_ = assertValidSTStmts "evalSTStmtsCUDACoopScoped" stms
      (serialRun, restAfterSerial) = spanCoalesceableSerialST stms
   in if not (null serialRun)
        then do
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
              rMap = stLocMapFromSet STLocThread0 rSet
              wMap = stLocMapFromSet STLocThread0 wSet
          isT0 <- isScopeThread0
          when (stHasHazardLoc syncSt rMap wMap) syncScope
          whenM_ isT0 $ do
            _ <- evalSTStmtsWithHooks defaultSerialSTHooks extraBuf extraOff env inits serialRun
            pure ()
          evalSTStmtsCUDACoopScoped scope stPlan kind pBlk (stSyncAfterLoc syncSt rMap wMap) extraBuf extraOff env inits aliased restAfterSerial
        else do
          (env1, off1, syncSt1, aliased1) <- evalOne s
          evalSTStmtsCUDACoopScoped scope stPlan kind pBlk syncSt1 extraBuf off1 env1 inits aliased1 rest
  where
    blkSz = fromIntegral (natVal pBlk) :: Int
    innerHooks = cudaCoopSTHooks pBlk True

    syncScope :: m ()
    syncScope = case scope of
      STCoopBlock0 -> syncBlock
      STCoopFullGrid _ -> syncGrid

    isScopeThread0 :: m (e Bool)
    isScopeThread0 = do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      case scope of
        STCoopBlock0 -> pure (tid `eq` 0)
        STCoopFullGrid _ ->
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
           in pure (land (bid `eq` 0) (tid `eq` 0))

    getScopeLaneAndStride :: m (e Int64, e Int64)
    getScopeLaneAndStride = do
      ti <- ask
      case scope of
        STCoopBlock0 ->
          pure (toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64, fromIntegral blkSz :: e Int64)
        STCoopFullGrid _ ->
          let gx = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
              gs = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
           in pure (gx, gs)

    forScope1D :: Int -> (e Int64 -> m ()) -> m ()
    forScope1D n body = case scope of
      STCoopFullGrid _ -> gridStride1D n body
      STCoopBlock0 -> do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            nE = fromIntegral n :: e Int64
        if n <= blkSz
          then whenM_ (tx `lt` nE) (body tx)
          else do
            let stride = fromIntegral blkSz :: e Int64
                iters = (nE + stride - 1) `quotient` stride
            rangeM 0 iters $ \k -> do
              let i = tx + k * stride
              whenM_ (i `lt` nE) (body i)

    syncIfHazardLoc :: STSyncState -> IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> m STSyncState
    syncIfHazardLoc st rMap wMap
      | stHasHazardLoc st rMap wMap = syncScope >> pure stSyncEmpty
      | otherwise = pure st

    runCoopNewMTabInitBody ::
      forall j b.
      (TensorScalar b) =>
      LowerEnv m e ->
      Int ->
      Int ->
      RawNode n j b ->
      e (Ptr b) ->
      m ()
    runCoopNewMTabInitBody curEnv tid n initNode dstPtr =
      withJanusType @b @e $ do
        (laneE, strideE) <- getScopeLaneAndStride
        case kind of
          CUDARunnerCUDAIO
            | Just (SomeSTInit _ lv (initExpr :: RawExpr initL c) _) <- IM.lookup tid inits,
              Just Refl <- eqT @b @c,
              let CUDAIO dstP = dstPtr,
              let CUDAIO txI = laneE,
              let CUDAIO stI = strideE,
              Just runStrided <- tryCompileFastForStridedIO (lowerEnvCUDAIOToIO curEnv) (nameId lv) initExpr dstP ->
                liftIO (runStrided txI (fromIntegral n) stI)
          _ -> do
            let !initElem = case IM.lookup tid inits of
                  Just (SomeSTInit _ lv (initExpr :: RawExpr initL c) _) ->
                    case eqT @b @c of
                      Just Refl -> compileExpr1 curEnv (nameId lv) initExpr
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
            forScope1D n $ \i -> initElem i >>= \v -> JM.pokeElemOff dstPtr v i

    -- | Stage a cooperative CTA/grid loop body consisting exclusively of 'STParFor'
    -- (with simple bodies), 'STWriteRef', 'STWhen', and nested 'STFor'
    -- statements ONCE outside the enclosing loop while preserving exact
    -- per-'MTab' lazy barrier semantics.
    compileCoopLoop ::
      forall m1 r.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      [STStmt m1] ->
      Maybe (r -> m (), STSyncState)
    compileCoopLoop curSt _ [] = Just (\_ -> pure (), curSt)
    compileCoopLoop curSt dynIx (st : more) = do
      (!act1, st1) <- compileCoopOne curSt dynIx st
      (!actRest, stFin) <- compileCoopLoop st1 dynIx more
      Just (\r -> act1 r >> actRest r, stFin)

    compileCoopOne ::
      forall m1 r.
      STSyncState ->
      IM.IntMap (r -> e Int64) ->
      STStmt m1 ->
      Maybe (r -> m (), STSyncState)
    compileCoopOne curSt dynIx = \case
      STParFor sh pv parBody ->
        let !nInt = sixEvalSize (leDimEnv env) sh
            !nInt64 = fromIntegral nInt :: Int64
            !pvId = binderId pv
            !(rMap, wMap) = stParForAccessLocs inits nInt pvId parBody
            !preSync = when (stHasHazardLoc curSt rMap wMap) syncScope
            !nextSt = stSyncAfterLoc curSt rMap wMap
         in case kind of
              CUDARunnerCUDAIO
                | let envIO = lowerEnvCUDAIOToIO env
                      outerAssocs = zip [1 :: Int ..] (IM.toAscList dynIx)
                      ixSlots = IM.fromList ((pvId, 0) : [(vId, sl) | (sl, (vId, _)) <- outerAssocs])
                      nextSlot0 = 1 + length outerAssocs
                      outerGetters = [(sl, getV) | (sl, (_, getV)) <- outerAssocs],
                  Just (nSlots, fastAct) <- tryCompileFastSimpleSTStmtsIO envIO nextSlot0 ixSlots parBody ->
                    Just
                      ( \r -> do
                          preSync
                          (CUDAIO tx, CUDAIO stI) <- getScopeLaneAndStride
                          liftIO $
                            withFastSlotBuf nSlots $ \buf -> do
                              forM_ outerGetters $ \(sl, getV) ->
                                let !(CUDAIO ov) = getV r in writeFastSlotI buf sl ov
                              runFastStridedLoop buf 0 tx nInt64 stI fastAct,
                        nextSt
                      )
              _ -> do
                let !dynIx' = IM.insert pvId sfSnd (IM.map (. sfFst) dynIx)
                !fPar <- compileSimpleSTStmts (\p ord val -> JM.pokeElemOff p val ord) atomicAddScalarElemE env dynIx' IM.empty parBody
                Just
                  ( \r -> preSync >> forScope1D nInt (\i -> fPar (StrictFrame r i)),
                    nextSt
                  )
      STWriteRef _ (EReduce {}) -> Nothing
      STWriteRef rid (valE :: RawExpr m1 b) ->
        withJanusType @b @e $
          let rId = nameId rid
           in case IM.lookup rId (leSTRefs env) of
                Just (SomeRef (ref :: Ref m e c)) ->
                  case eqT @b @c of
                    Just Refl ->
                      let !fVal = runCE (compileExprGo env dynIx IM.empty valE)
                          !rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs valE)
                          !preSync = when (stHasHazardLoc curSt rMap IM.empty) syncScope
                          !nextSt = stDowngradeSlices (stSyncAfterLoc curSt rMap IM.empty)
                       in Just (\r -> preSync >> (fVal r >>= writeRef ref), nextSt)
                    Nothing -> error "compileCoopOne: STRef type mismatch"
                Nothing -> error ("compileCoopOne: unbound STRef " <> show rId)
      STFor sh fv fBody -> do
        let !nInt = sixEvalSize (leDimEnv env) sh
            !n = fromIntegral nInt :: e Int64
            !dynIx' = IM.insert (binderId fv) sfSnd (IM.map (. sfFst) dynIx)
        if nInt <= 0
          then Just (\_ -> pure (), curSt)
          else do
            let !hoistSync = stForPreSyncNeeded STSyncCUDA (leDimEnv env) inits curSt fBody
                !st0 = if hoistSync then stSyncEmpty else stDowngradeSlices curSt
                fixLoop stIn = do
                  (actB, stOut0) <- compileCoopLoop stIn dynIx' fBody
                  let stOut = stDowngradeSlices stOut0
                      nxt = stSyncJoin stIn stOut
                  if nxt == stIn
                    then Just (actB, stOut)
                    else fixLoop nxt
            (!actBody, exitSt) <- fixLoop st0
            Just (\r -> when hoistSync syncScope >> rangeM 0 n (\i -> actBody (StrictFrame r i)), exitSt)
      STWhen cond wBody -> do
        let !fCond = runCE (compileExprGo env dynIx IM.empty cond)
            !cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
            !preSync = when (stHasHazardLoc curSt cR IM.empty) syncScope
            !stAfterC = stSyncAfterLoc curSt cR IM.empty
        (!actBody, stBody) <- compileCoopLoop stAfterC dynIx wBody
        Just (\r -> preSync >> (fCond r >>= \c -> whenM_ c (actBody r)), stDowngradeSlices (stSyncJoin stAfterC stBody))
      _ -> Nothing

    evalOne :: STStmt n -> m (LowerEnv m e, Int, STSyncState, IS.IntSet)
    evalOne = \case
      STNewRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rId = nameId rid
              vId = binderId v
              rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          r <- newRef (scalarZeroE (Proxy @b))
          let env' = env {leSTRefs = IM.insert rId (SomeRef r) (leSTRefs env)}
              nRed = sixEvalSize (leDimEnv env) sh
          endSt <- case scope of
            STCoopBlock0 -> cudaCoopSTReduce pBlk mon sh vId bodyE rId env' >> pure stSyncEmpty
            STCoopFullGrid coopBuf
              | nRed <= min 512 (2 * blkSz) ->
                  cudaCoopSTReduce pBlk mon sh vId bodyE rId env'
                    >> pure (stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty))
              | otherwise -> cudaCoopSTReduceGrid pBlk coopBuf mon sh vId bodyE rId env' >> pure stSyncEmpty
          pure (env', extraOff, endSt, aliased)
      STNewRef rid (initE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rId = nameId rid
              rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs initE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          v <- evalExprE env initE
          r <- newRef v
          pure (env {leSTRefs = IM.insert rId (SomeRef r) (leSTRefs env)}, extraOff, stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty), aliased)
      STWriteRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) -> do
        let rId = nameId rid
            vId = binderId v
            rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
        st1 <- syncIfHazardLoc syncSt rMap IM.empty
        let nRed = sixEvalSize (leDimEnv env) sh
        endSt <- case scope of
          STCoopBlock0 -> cudaCoopSTReduce pBlk mon sh vId bodyE rId env >> pure stSyncEmpty
          STCoopFullGrid coopBuf
            | nRed <= min 512 (2 * blkSz) ->
                cudaCoopSTReduce pBlk mon sh vId bodyE rId env
                  >> pure (stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty))
            | otherwise -> cudaCoopSTReduceGrid pBlk coopBuf mon sh vId bodyE rId env >> pure stSyncEmpty
        pure (env, extraOff, endSt, aliased)
      STWriteRef rid (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let rId = nameId rid
              rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs valE)
          st1 <- syncIfHazardLoc syncSt rMap IM.empty
          v <- evalExprE env valE
          writeSTRefVal env rId v
          pure (env, extraOff, stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty), aliased)
      STNewMTab tid sh (initNode :: RawNode n j b) ->
        withJanusType @b @e $ do
          let tId = nameId tid
              n = sixEvalSize (leDimEnv env) sh
              szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
              (rInit, wInit) = stNewMTabAccessLocs inits tId n
              runCoopInit dstPtr = do
                st1 <- syncIfHazardLoc syncSt rInit wInit
                runCoopNewMTabInitBody env tId n initNode dstPtr
                pure (stSyncMarkLoc st1 rInit wInit)
          case IM.lookup tId (stmpDirectOutIds stPlan) of
            Just outDig | isNothing (digestLayoutInfo env outDig) -> do
              let dstPtr = lookupDigestPtr @b outDig env
                  sameAsSrc =
                    IM.notMember tId inits
                      && resolveSpecAlias (leAliases env) (rawNodeDigest initNode) == resolveSpecAlias (leAliases env) outDig
                  skipInit = IS.member tId (stmpSkipInitIds stPlan) || sameAsSrc
              if skipInit
                then pure (env {leSTMTabs = IM.insert tId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, IS.insert tId aliased)
                else do
                  st' <- runCoopInit dstPtr
                  pure (env {leSTMTabs = IM.insert tId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, st', IS.insert tId aliased)
            _
              | IS.member tId (stmpReadOnlyIds stPlan),
                IM.notMember tId inits,
                isNothing (nodeLayoutInfo env initNode) ->
                  let dstPtr = lookupNodePtr initNode env
                   in pure (env {leSTMTabs = IM.insert tId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, syncSt, aliased)
              | otherwise -> do
                  let dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
                  if IS.member tId (stmpSkipInitIds stPlan)
                    then pure (env {leSTMTabs = IM.insert tId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, syncSt, aliased)
                    else do
                      st' <- runCoopInit dstPtr
                      pure (env {leSTMTabs = IM.insert tId (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, st', aliased)
      STWriteMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let tId = nameId tid
              rMap = stLocMapFromSet STLocThread0 (IS.union (ixReadMTabs ix) (exprReadMTabs valE))
              wMap = IM.singleton tId STLocThread0
              p = lookupMTabPtr @b env tId
          isT0 <- isScopeThread0
          st1 <- syncIfHazardLoc syncSt rMap wMap
          whenM_ isT0 $ do
            ord <- evalIxE env ix
            v <- evalExprE env valE
            JM.pokeElemOff p v ord
          pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STAtomicAddMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $ do
          let tId = nameId tid
              rMap = stLocMapFromSet STLocThread0 (IS.insert tId (IS.union (ixReadMTabs ix) (exprReadMTabs valE)))
              wMap = IM.singleton tId STLocThread0
              p = lookupMTabPtr @b env tId
          isT0 <- isScopeThread0
          st1 <- syncIfHazardLoc syncSt rMap wMap
          whenM_ isT0 $ do
            ord <- evalIxE env ix
            v <- evalExprE env valE
            old <- JM.peekElemOff p ord
            JM.pokeElemOff p (scalarAddE old v) ord
          pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            n = fromIntegral nInt :: e Int64
            vId = binderId v
        if nInt <= 0
          then pure (env, extraOff, syncSt, aliased)
          else do
            let hoistSync = stForPreSyncNeeded STSyncCUDA (leDimEnv env) inits syncSt body
            when hoistSync syncScope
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
                      let nxt = stSyncJoin stIn (stDowngradeSlices (stStmtsExitState STSyncCUDA (leDimEnv env) inits stIn body))
                       in if nxt == stIn then stIn else fixF nxt
                    stLoop = fixF st0
                    exitSt = stDowngradeSlices (stStmtsExitState STSyncCUDA (leDimEnv env) inits stLoop body)
                rangeM 0 n $ \i -> do
                  let env' = env {leIxVars = IM.insert vId i (leIxVars env)}
                  _ <- evalSTStmtsCUDACoopScoped scope emptySTMTabPlan kind pBlk stLoop extraBuf extraOff env' inits IS.empty body
                  pure ()
                pure (env, extraOff, exitSt, aliased)
      STParFor sh v body -> do
        let nInt = sixEvalSize (leDimEnv env) sh
            vId = binderId v
            (rMap, wMap) = stParForAccessLocs inits nInt vId body
        st1 <- syncIfHazardLoc syncSt rMap wMap
        (laneE, strideE) <- getScopeLaneAndStride
        case kind of
          CUDARunnerCUDAIO
            | let CUDAIO txI = laneE,
              let CUDAIO stI = strideE,
              Just runFast <- tryRunFastSimpleSTParForIO (lowerEnvCUDAIOToIO env) vId body ->
                liftIO (runFast txI (fromIntegral nInt) stI)
          _ ->
            case compileSimpleSTStmts (\p ord val -> JM.pokeElemOff p val ord) atomicAddScalarElemE env (IM.singleton vId id) IM.empty body of
              Just fBody ->
                forScope1D nInt fBody
              Nothing ->
                forScope1D nInt $ \i -> do
                  let env1 = env {leIxVars = IM.insert vId i (leIxVars env)}
                  _ <- evalSTStmtsWithHooks innerHooks extraBuf extraOff env1 inits body
                  pure ()
        pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STReduce mon sh v bodyE rid -> do
        let rId = nameId rid
            vId = binderId v
            rMap = stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)
        st1 <- syncIfHazardLoc syncSt rMap IM.empty
        let nRed = sixEvalSize (leDimEnv env) sh
        endSt <- case scope of
          STCoopBlock0 -> cudaCoopSTReduce pBlk mon sh vId bodyE rId env >> pure stSyncEmpty
          STCoopFullGrid coopBuf
            | nRed <= min 512 (2 * blkSz) ->
                cudaCoopSTReduce pBlk mon sh vId bodyE rId env
                  >> pure (stDowngradeSlices (stSyncMarkLoc st1 rMap IM.empty))
            | otherwise -> cudaCoopSTReduceGrid pBlk coopBuf mon sh vId bodyE rId env >> pure stSyncEmpty
        pure (env, extraOff, endSt, aliased)
      STContractUpdate (SomeSemiring (pSR :: Proxy sr)) mode sA sB sC tri -> do
        let (rMap, wMap) = stContractAccessLocs STSyncCUDA mode sA sB sC
        st1 <- syncIfHazardLoc syncSt rMap wMap
        case scope of
          STCoopBlock0 -> cudaCoopSTContractUpdateNoSync blkSz pSR mode sA sB sC tri env
          STCoopFullGrid _ -> cudaCoopSTContractUpdateGrid blkSz pSR mode sA sB sC tri env
        pure (env, extraOff, stSyncMarkLoc st1 rMap wMap, aliased)
      STWhile cond body -> do
        let !fCond = case kind of
              CUDARunnerCUDAIO
                | Just fastC <- tryCompileFastBoolIO (lowerEnvCUDAIOToIO env) cond ->
                    \_ -> CUDAIO <$> liftIO fastC
              _ -> runCE (compileExprGo env IM.empty IM.empty cond)
            cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
            hoistSync = stWhilePreSyncNeeded STSyncCUDA (leDimEnv env) inits syncSt cond body
        when hoistSync syncScope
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
              ifThenElseM_ c (fBody () >> when needTail syncScope) (writeRef cont false)
            pure (env, extraOff, stSyncMarkLoc stLoop cR IM.empty, aliased)
          Nothing -> do
            let stepBody stIn =
                  let stBIn = stSyncMarkLoc stIn cR IM.empty
                      stBEnd = stDowngradeSlices (stStmtsExitState STSyncCUDA (leDimEnv env) inits stBIn body)
                   in if stHasHazardLoc stBEnd cR IM.empty
                        then stSyncEmpty
                        else stBEnd
                fixW stIn =
                  let nxt = stSyncJoin stIn (stepBody stIn)
                   in if nxt == stIn then stIn else fixW nxt
                stLoop = fixW st1
                stBodyIn = stSyncMarkLoc stLoop cR IM.empty
                stBodyEnd = stDowngradeSlices (stStmtsExitState STSyncCUDA (leDimEnv env) inits stBodyIn body)
                needTail = stHasHazardLoc stBodyEnd cR IM.empty
            whileM true $ \cont -> do
              c <- fCond ()
              ifThenElseM_
                c
                ( do
                    _ <- evalSTStmtsCUDACoopScoped scope emptySTMTabPlan kind pBlk stBodyIn extraBuf extraOff env inits IS.empty body
                    when needTail syncScope
                )
                (writeRef cont false)
            pure (env, extraOff, stSyncMarkLoc stLoop cR IM.empty, aliased)
      STWhen cond body -> do
        let cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
        st1 <- syncIfHazardLoc syncSt cR IM.empty
        let stAfterC = stSyncMarkLoc st1 cR IM.empty
            stBodyEnd = stStmtsExitState STSyncCUDA (leDimEnv env) inits stAfterC body
        c <- evalExprE env cond
        whenM_ c $ do
          _ <- evalSTStmtsCUDACoopScoped scope emptySTMTabPlan kind pBlk stAfterC extraBuf extraOff env inits IS.empty body
          pure ()
        pure (env, extraOff, stDowngradeSlices (stSyncJoin stAfterC stBodyEnd), aliased)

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
          sthAtomicAddMTab = \dstPtr ord v ->
            if inPar
              then atomicAddScalarElemE dstPtr ord v
              else do
                ti <- ask
                let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                syncBlock
                whenM_ (tid `eq` 0) $ do
                  old <- JM.peekElemOff dstPtr ord
                  JM.pokeElemOff dstPtr (scalarAddE old v) ord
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
  forall n blk i a m e.
  (CmdCUDA m e, KnownNat blk, TensorScalar a) =>
  Proxy blk ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr n a ->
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
                    syncBlockSmem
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
                    syncBlockSmem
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
                        syncBlockSmem
                        finVal <- finalizeM dEnv finAcc
                        writeSTRefVal curEnv rid finVal

-- | All-SM cooperative full-grid 'STReduce' using @coopReduceBuf@ + 'syncGrid',
-- broadcasting the finalized scalar to every thread's local 'STRef' @rid@.
{-# INLINABLE cudaCoopSTReduceGrid #-}
cudaCoopSTReduceGrid ::
  forall n blk i a m e.
  (CmdCUDA m e, KnownNat blk, TensorScalar a) =>
  Proxy blk ->
  e (Ptr Word8) ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr n a ->
  Int ->
  LowerEnv m e ->
  m ()
cudaCoopSTReduceGrid pBlk coopReduceBuf mon sh v bodyE rid curEnv =
  case lowerMonoidSpec mon of
    LoweredMonoid (pAcc :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let blkSz = fromIntegral (natVal pBlk) :: Int
              dEnv = leDimEnv curEnv
              nInt = sixEvalSize dEnv sh
              !fBody = compileExpr1 curEnv v bodyE
              !combFn = compileLoweredCombine dEnv mon combineM
              coopPtr = fromVoidPtr (toVoidPtr coopReduceBuf) :: e (Ptr acc)
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              gDim = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
              gIdx0 = bid * fromIntegral blkSz + tid
              gStride = gDim * fromIntegral blkSz
              nE = fromIntegral nInt :: e Int64
          -- Phase 1: grid-stride per-thread accumulation
          accRef <- emptyM dEnv >>= newRef
          let iters = (nE + gStride - 1) `quotient` gStride
          rangeM 0 iters $ \k -> do
            let idx = gIdx0 + k * gStride
            whenM_ (idx `lt` nE) $ do
              val <- fBody idx
              cur <- readRef accRef
              inj <- injectM dEnv val
              nxt <- combFn cur inj
              writeRef accRef nxt
          localAcc <- readRef accRef
          -- Phase 2: per-CTA reduction -> coopPtr[bid]
          if blkSz >= 32 && blkSz `mod` 32 == 0 && monoidSupportsWarpShfl pAcc
            then do
              let lane = tid `remainder` 32
                  warpId = tid `quotient` 32
                  nWarps = blkSz `div` 32
              withSharedArray (Proxy @33) $ \(sWarps :: e (Ptr acc)) -> do
                (_, wOut) <- cudaWarpReduceVal @acc combFn localAcc
                whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps wOut warpId
                syncBlock
                whenM_ (warpId `eq` 0) $ do
                  bRef <- emptyM dEnv >>= newRef
                  whenM_ (lane `lt` fromIntegral nWarps) $
                    JM.peekElemOff sWarps lane >>= writeRef bRef
                  bIn <- readRef bRef
                  (_, bOut) <- cudaWarpReduceVal @acc combFn bIn
                  whenM_ (lane `eq` 0) $ JM.pokeElemOff coopPtr bOut bid
                syncGrid
                -- Phase 3: every CTA reduces coopPtr[0 .. gDim - 1] -> identical finVal in every thread
                gRef <- emptyM dEnv >>= newRef
                let gIters = (gDim + fromIntegral blkSz - 1) `quotient` fromIntegral blkSz
                rangeM 0 gIters $ \gk -> do
                  let gi = tid + gk * fromIntegral blkSz
                  whenM_ (gi `lt` gDim) $ do
                    bv <- JM.peekElemOff coopPtr gi
                    cur <- readRef gRef
                    combFn cur bv >>= writeRef gRef
                gLoc <- readRef gRef
                (_, gwOut) <- cudaWarpReduceVal @acc combFn gLoc
                whenM_ (lane `eq` 0) $ JM.pokeElemOff sWarps gwOut warpId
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
                syncBlockSmem
                syncGrid
                finVal <- finalizeM dEnv finAcc
                writeSTRefVal curEnv rid finVal
            else
              withSharedArray pBlk $ \(smem :: e (Ptr acc)) -> do
                JM.pokeElemOff smem localAcc tid
                syncBlock
                whenM_ (tid `eq` 0) $ do
                  aRef <- JM.peekElemOff smem 0 >>= newRef
                  rangeM 1 (fromIntegral blkSz) $ \k -> do
                    bv <- JM.peekElemOff smem k
                    cur <- readRef aRef
                    combFn cur bv >>= writeRef aRef
                  readRef aRef >>= \bFin -> JM.pokeElemOff coopPtr bFin bid
                syncGrid
                whenM_ (tid `eq` 0) $ do
                  aRef <- JM.peekElemOff coopPtr 0 >>= newRef
                  rangeM 1 gDim $ \k -> do
                    bv <- JM.peekElemOff coopPtr k
                    cur <- readRef aRef
                    combFn cur bv >>= writeRef aRef
                  readRef aRef >>= \finA -> JM.pokeElemOff smem finA 0
                syncBlock
                finAcc <- JM.peekElemOff smem 0
                syncBlockSmem
                syncGrid
                finVal <- finalizeM dEnv finAcc
                writeSTRefVal curEnv rid finVal

-- | All-SM cooperative full-grid 'STContractUpdate' with 2D 32x32x16 SMEM+register
-- tiled GEMM/SYRK for dense trailing updates (and triangular tile skipping for
-- Cholesky/QR/Householder), falling back to grid-stride 1D for small tail panels.
{-# INLINABLE cudaCoopSTContractUpdateGrid #-}
cudaCoopSTContractUpdateGrid ::
  forall n sr a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Int ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
cudaCoopSTContractUpdateGrid blkSz pSR mode sA sB sC tri curEnv =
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
          bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          gDim = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
          aPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sA))) (rOffA * ldA + cOffA)
          bPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sB))) (rOffB * ldB + cOffB)
          cPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sC))) (rOffC * ldC + cOffC)
          readSlice op ptr ld r c = do
            let idx = case op of
                  STOpNoTrans -> r * ld + c
                  STOpTrans -> c * ld + r
                  STOpConjTrans -> c * ld + r
            v <- JM.peekElemOff ptr idx
            pure $ case op of
              STOpConjTrans -> scalarConjE (Proxy @a) v
              _ -> v
          writeCell cIdx res = case mode of
            STAssign -> JM.pokeElemOff cPtr res cIdx
            STAddAssign -> do
              old <- JM.peekElemOff cPtr cIdx
              JM.pokeElemOff cPtr (semiringAdd pSR old res) cIdx
            STSubAssign -> do
              old <- JM.peekElemOff cPtr cIdx
              JM.pokeElemOff cPtr (scalarSubE old res) cIdx
          runFallback1D = do
            let gTid = bid * fromIntegral blkSz + tid
                gStride = gDim * fromIntegral blkSz
                total = mE * nE
                iters = (total + gStride - 1) `quotient` gStride
            rangeM 0 iters $ \step -> do
              let flat = gTid + step * gStride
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
                  writeCell (i * ldC + j) res
          runWarpGemv1D = do
            -- Warp-per-row cooperative GEMV across all SMs (128 warps on 16 SMs):
            -- 32 lanes read A[row, k + lane] with stride-1 coalescing and reduce
            -- via 5-step __shfl_down_sync into lane 0.
            let warpInBlk = tid `quotient` 32
                lane = tid `remainder` 32
                warpsPerBlk = fromIntegral (blkSz `div` 32) :: e Int64
                warpId = bid * warpsPerBlk + warpInBlk
                totalWarps = gDim * warpsPerBlk
                wIters = (mE + totalWarps - 1) `quotient` totalWarps
                kIters = (kE + 31) `quotient` 32
                z0 = semiringZero pSR (Proxy @a)
            rangeM 0 wIters $ \wStep -> do
              let row = warpId + wStep * totalWarps
              whenM_ (row `lt` mE) $ do
                accRef <- newRef z0
                rangeM 0 kIters $ \ks -> do
                  let k = ks * 32 + lane
                  whenM_ (k `lt` kE) $ do
                    va <- readSlice (smsOp sA) aPtr ldA row k
                    vb <- readSlice (smsOp sB) bPtr ldB k 0
                    cur <- readRef accRef
                    writeRef accRef (semiringFMA pSR cur va vb)
                acc <- readRef accRef
                (_, redVal) <- cudaWarpReduceVal @a (\x y -> pure (semiringAdd pSR x y)) acc
                whenM_ (lane `eq` 0) $
                  writeCell (row * ldC) redVal
          runNonTiled =
            if tri == STTriNone && monoidSupportsWarpShfl (Proxy @a) && blkSz >= 32 && blkSz `mod` 32 == 0
              then
                ifThenElseM_
                  ((nE `eq` 1) `land` (kE `ge` 32) `land` (mE `ge` 1))
                  runWarpGemv1D
                  runFallback1D
              else runFallback1D
      if blkSz == 256 && sizeOf (undefined :: a) <= 16
        then
          ifThenElseM_
            ((mE `ge` 32) `land` (nE `ge` 32) `land` (kE `ge` 16))
            ( withSharedArray (Proxy @544) $ \(smemA :: e (Ptr a)) ->
                withSharedArray (Proxy @528) $ \(smemB :: e (Ptr a)) -> do
                  -- 32x32x16 SMEM-tiled GEMM: 16x16 threads, TM=2, TN=2
                  -- smemA[32][17] = 544 elems, smemB[16][33] = 528 elems
                  let tx = tid `remainder` 16
                      ty = tid `quotient` 16
                      nTM = (mE + 31) `quotient` 32
                      nTN = (nE + 31) `quotient` 32
                      totalTiles = nTM * nTN
                      tIters = (totalTiles + gDim - 1) `quotient` gDim
                      nKTiles = (kE + 15) `quotient` 16
                      z0 = semiringZero pSR (Proxy @a)
                  rangeM 0 tIters $ \tStep -> do
                    let tileIdx = bid + tStep * gDim
                    whenM_ (tileIdx `lt` totalTiles) $ do
                      let tileM = tileIdx `quotient` nTN
                          tileN = tileIdx `remainder` nTN
                          mBase = tileM * 32
                          nBase = tileN * 32
                          tileActive = case tri of
                            STTriNone -> true
                            STTriLower -> nBase `le` (mBase + 31)
                            STTriUpper -> mBase `le` (nBase + 31)
                      whenM_ tileActive $ do
                        c00 <- newRef z0
                        c01 <- newRef z0
                        c10 <- newRef z0
                        c11 <- newRef z0
                        rangeM 0 nKTiles $ \kt -> do
                          let k0 = kt * 16
                          forM_ [0 :: Int .. 1] $ \u -> do
                            let lin = tid + fromIntegral (u * 256)
                                aR = lin `quotient` 16
                                aC = lin `remainder` 16
                                gM = mBase + aR
                                gK = k0 + aC
                            vRef <- newRef z0
                            whenM_ ((gM `lt` mE) `land` (gK `lt` kE)) $
                              readSlice (smsOp sA) aPtr ldA gM gK >>= writeRef vRef
                            v <- readRef vRef
                            JM.pokeElemOff smemA v (aR * 17 + aC)
                          forM_ [0 :: Int .. 1] $ \u -> do
                            let lin = tid + fromIntegral (u * 256)
                                bR = lin `quotient` 32
                                bC = lin `remainder` 32
                                gK = k0 + bR
                                gN = nBase + bC
                            vRef <- newRef z0
                            whenM_ ((gK `lt` kE) `land` (gN `lt` nE)) $
                              readSlice (smsOp sB) bPtr ldB gK gN >>= writeRef vRef
                            v <- readRef vRef
                            JM.pokeElemOff smemB v (bR * 33 + bC)
                          syncBlock
                          rangeM 0 16 $ \kk -> do
                            a0 <- JM.peekElemOff smemA ((ty * 2) * 17 + kk)
                            a1 <- JM.peekElemOff smemA ((ty * 2 + 1) * 17 + kk)
                            b0 <- JM.peekElemOff smemB (kk * 33 + (tx * 2))
                            b1 <- JM.peekElemOff smemB (kk * 33 + (tx * 2 + 1))
                            readRef c00 >>= \v -> writeRef c00 (semiringFMA pSR v a0 b0)
                            readRef c01 >>= \v -> writeRef c01 (semiringFMA pSR v a0 b1)
                            readRef c10 >>= \v -> writeRef c10 (semiringFMA pSR v a1 b0)
                            readRef c11 >>= \v -> writeRef c11 (semiringFMA pSR v a1 b1)
                          syncBlock
                        let emitOut dr dc ref = do
                              let gM = mBase + ty * 2 + fromIntegral dr
                                  gN = nBase + tx * 2 + fromIntegral dc
                                  inTri = case tri of
                                    STTriNone -> true
                                    STTriLower -> gN `le` gM
                                    STTriUpper -> gN `ge` gM
                              whenM_ ((gM `lt` mE) `land` (gN `lt` nE) `land` inTri) $
                                readRef ref >>= writeCell (gM * ldC + gN)
                        emitOut (0 :: Int) (0 :: Int) c00
                        emitOut (0 :: Int) (1 :: Int) c01
                        emitOut (1 :: Int) (0 :: Int) c10
                        emitOut (1 :: Int) (1 :: Int) c11
            )
            runNonTiled
        else runNonTiled

cudaCoopSTContractUpdate ::
  forall n sr a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Int ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
cudaCoopSTContractUpdate blkSz pSR mode sA sB sC tri curEnv = do
  syncBlock
  cudaCoopSTContractUpdateNoSync blkSz pSR mode sA sB sC tri curEnv
  syncBlock

cudaCoopSTContractUpdateNoSync ::
  forall n sr a m e.
  (CmdCUDA m e, TensorSemiring sr a) =>
  Int ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
cudaCoopSTContractUpdateNoSync blkSz pSR mode sA sB sC tri curEnv =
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
          aPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sA))) (rOffA * ldA + cOffA)
          bPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sB))) (rOffB * ldB + cOffB)
          cPtr = ptrIndex (lookupMTabPtr @a curEnv (nameId (smsTabId sC))) (rOffC * ldC + cOffC)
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

copySTMultiOutsCUDAGrid ::
  forall n outs m e.
  (CmdCUDA m e) =>
  IS.IntSet ->
  Digest ->
  STOutSpecs n outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCUDAGrid aliasedOuts callD = go 0
  where
    go :: forall os. Int -> STOutSpecs n os -> LowerEnv m e -> m ()
    go _ STONil _ = pure ()
    go k h@(STOCons {}) env = goCons k h env
    goCons ::
      forall j b rs.
      (TensorScalar b) =>
      Int ->
      STOutSpecs n ('(j, b) ': rs) ->
      LowerEnv m e ->
      m ()
    goCons k (STOCons sh resId rest) env = do
      let rId = nameId resId
      unless (IS.member rId aliasedOuts) $ do
        let d = stMultiOutDigest callD k
            nEl = sixEvalSize (leDimEnv env) sh
        withJanusType @b @e $ do
          let srcPtr = lookupMTabPtr @b env rId
          gridStride1D nEl $ \i -> do
            v <- JM.peekElemOff srcPtr i
            writeDigestElemE @b env d v i
      go (k + 1) rest env

copySTMultiOutsCUDACoop ::
  forall n outs m e.
  (CmdCUDA m e) =>
  IS.IntSet ->
  Int ->
  Digest ->
  STOutSpecs n outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCUDACoop aliasedOuts blkSz callD = go 0
  where
    go :: forall os. Int -> STOutSpecs n os -> LowerEnv m e -> m ()
    go _ STONil _ = pure ()
    go k h@(STOCons {}) env = goCons k h env
    goCons ::
      forall j b rs.
      (TensorScalar b) =>
      Int ->
      STOutSpecs n ('(j, b) ': rs) ->
      LowerEnv m e ->
      m ()
    goCons k (STOCons sh resId rest) env = do
      let rId = nameId resId
      unless (IS.member rId aliasedOuts) $ do
        let d = stMultiOutDigest callD k
            nEl = sixEvalSize (leDimEnv env) sh
        withJanusType @b @e $ do
          let srcPtr = lookupMTabPtr @b env rId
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

launchContractTreeCUDA ::
  forall n sr i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorSemiring sr a) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  Maybe ClusterSchedule ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec n i a ->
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
  forall l m e.
  (CmdCUDA m e) =>
  Map.Map Digest SomeScalarNode ->
  CUlaunchConfig ->
  Int ->
  Int ->
  [SomeClusterBinding l] ->
  LowerEnv m e ->
  m (m ())
cudaClusterForKernelDirectSetup sNodes lcfg nElems ixVar bindings env = do
  envPre <- preloadScalarNodes sNodes env
  let !fBs = compileClusterBindings envPre (IM.singleton ixVar id) IM.empty id bindings
  pure (withCUDA1DIndex lcfg nElems fBs)

-- | KeOps-style 2D @__shared__@-memory tiled symbolic kernel reduction kernel
-- body, shared polymorphically by both multi-kernel ('launchClusterCUDA') and
-- cooperative-grid ('execClusterGridCUDA') CUDA modes (plus 'CUDAIO' & 'CUDADejaFu').
{-# INLINABLE execSymbolicKernel2DBlockCUDA #-}
execSymbolicKernel2DBlockCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  DimEnv ->
  Int -> -- tileI (threads per block)
  Int -> -- ixId
  SymbolicKernel2DMatch ->
  LowerEnv m e ->
  m ()
execSymbolicKernel2DBlockCUDA dEnv tileI ixId (SymbolicKernel2DMatch preLets redMon (_ :: Proxy redA) nI nJ nP tileJ redVar localJVar tileSources tiledBody _ mMulti dig sVar isMan postBs _ _) env =
  let nRowBlocks = (nI + tileI - 1) `div` tileI
      nTilesJ = (nJ + tileJ - 1) `div` tileJ
      tileIE = fromIntegral tileI :: e Int64
      tileJE = fromIntegral tileJ :: e Int64
      nIE = fromIntegral nI :: e Int64
      nJE = fromIntegral nJ :: e Int64
      nPE = fromIntegral nP :: e Int64
      mulSc :: forall a. (TensorScalar a) => e a -> e a -> e a
      mulSc x y
        | Just Refl <- eqT @a @Double = x * y
        | Just Refl <- eqT @a @Float = x * y
        | Just Refl <- eqT @a @Int64 = x * y
        | Just Refl <- eqT @a @Int32 = x * y
        | otherwise = error "execSymbolicKernel2DBlockCUDA: non-numeric scalar multiply"
      evalPreLetsAt :: LowerEnv m e -> e Int64 -> m (LowerEnv m e)
      evalPreLetsAt baseEnv outIdx =
        foldM
          ( \acc (TopReduceLet vid (rhs :: RawExpr lbN lb)) ->
              withJanusType @lb @e $ do
                v <- evalExprE acc rhs
                pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
          )
          (baseEnv {leIxVars = IM.insert ixId outIdx (leIxVars baseEnv)})
          preLets
      withTileSmem ::
        LowerEnv m e ->
        [SKTileSource] ->
        ([(SKTileSource, e (Ptr Word8))] -> LowerEnv m e -> m ()) ->
        m ()
      withTileSmem envCur [] k = k [] envCur
      withTileSmem envCur (src@(SKTileSource tid _ (_ :: Proxy elemB) _ _ _ tElems) : rest) k =
        case someNatVal (fromIntegral (max 1 tElems)) of
          SomeNat pTE ->
            withJanusType @elemB @e $
              withSharedArray pTE $ \(smemBuf :: e (Ptr elemB)) ->
                let envNext = envCur {leSTMTabs = IM.insert tid (SomeMTabPtr (SIxFin pTE) smemBuf) (leSTMTabs envCur)}
                    rawBuf = withJanusType @Word8 @e (fromVoidPtr (toVoidPtr smemBuf))
                 in withTileSmem envNext rest (\pairs eFin -> k ((src, rawBuf) : pairs) eFin)
      coopLoadTileOne :: e Int64 -> e Int64 -> e Int64 -> (SKTileSource, e (Ptr Word8)) -> m ()
      coopLoadTileOne tx jBase tileLen (SKTileSource _ srcNode (_ :: Proxy elemB) _ baseOff width tElems, rawBuf) =
        withJanusType @elemB @e $ do
          let smemPtr :: e (Ptr elemB)
              smemPtr = fromVoidPtr (toVoidPtr rawBuf)
              srcPtr :: e (Ptr elemB)
              srcPtr = lookupNodePtr srcNode env
              wE = fromIntegral width :: e Int64
              totalEl = tileLen * wE
              srcBase = fromIntegral baseOff + jBase * wE
              itersLoad = (tElems + tileI - 1) `div` tileI
          rangeM 0 (fromIntegral itersLoad) $ \ldStep -> do
            let k = tx + ldStep * tileIE
            whenM_ (k `lt` totalEl) $ do
              v <- JM.peekElemOff srcPtr (srcBase + k)
              JM.pokeElemOff smemPtr v k
      coopLoadTiles :: [(SKTileSource, e (Ptr Word8))] -> e Int64 -> e Int64 -> e Int64 -> m ()
      coopLoadTiles pairs tx jBase tileLen =
        forM_ pairs (coopLoadTileOne tx jBase tileLen)
   in withTileSmem env tileSources $ \tilePairs envTiled -> do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
            nRBE = fromIntegral nRowBlocks :: e Int64
            rbIters = (nRBE + gDimE - 1) `quotient` gDimE
        rangeM 0 rbIters $ \rbStep -> do
          let rb = bid + rbStep * gDimE
          whenM_ (rb `lt` nRBE) $ do
            let rowI = rb * tileIE + tx
                inBounds = rowI `lt` nIE
            case mMulti of
              Just (SKMultiRHS _ tiledK _ _ _ _ vTabId) ->
                withJanusType @redA @e $ do
                  let smemVPtr :: e (Ptr redA)
                      smemVPtr = case [fromVoidPtr (toVoidPtr rbP) | (SKTileSource tid _ _ _ _ _ _, rbP) <- tilePairs, tid == vTabId] of
                        (p : _) -> p
                        [] -> error "execSymbolicKernel2DBlockCUDA: missing RHS shared buffer"
                      zVal = scalarZeroE (Proxy @redA)
                  accRefs <- replicateM nP (newRef zVal)
                  rangeM 0 (fromIntegral nTilesJ) $ \tIdx -> do
                    let jBase = tIdx * tileJE
                        remJ = nJE - jBase
                        tileLen = ifThenElse (remJ `lt` tileJE) remJ tileJE
                    coopLoadTiles tilePairs tx jBase tileLen
                    syncBlock
                    whenM_ inBounds $ do
                      wEnvRow <- evalPreLetsAt envTiled (rowI * nPE)
                      rangeM 0 tileLen $ \jj -> do
                        let envStep =
                              wEnvRow
                                { leIxVars =
                                    IM.insert localJVar jj
                                      (IM.insert redVar (jBase + jj) (leIxVars wEnvRow))
                                }
                        kVal <- evalExprE envStep tiledK
                        forM_ (zip [0 .. nP - 1] accRefs) $ \(pIdx, accR) -> do
                          vjp <- JM.peekElemOff smemVPtr (jj * nPE + fromIntegral pIdx)
                          cur <- readRef accR
                          writeRef accR (scalarAddE cur (mulSc kVal vjp))
                    syncBlock
                  whenM_ inBounds $ do
                    wEnvOut <- evalPreLetsAt env (rowI * nPE)
                    forM_ (zip [0 .. nP - 1] accRefs) $ \(pIdx, accR) -> do
                      let outOrd = rowI * nPE + fromIntegral pIdx
                      fin <- readRef accR
                      when isMan $ writeDigestElemE @redA wEnvOut dig fin outOrd
                      let envPost =
                            wEnvOut
                              { leIxVars = IM.insert ixId outOrd (leIxVars wEnvOut),
                                leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvOut)
                              }
                      _ <- evalClusterBindings envPost outOrd postBs
                      pure ()
              Nothing ->
                case lowerMonoidSpec redMon of
                  LoweredMonoid (_ :: Proxy redAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @redA @e $
                      withJanusType @redAcc @e $ do
                        let !combFn = compileLoweredCombine dEnv redMon combineM
                        accRef <- emptyM dEnv >>= newRef
                        rangeM 0 (fromIntegral nTilesJ) $ \tIdx -> do
                          let jBase = tIdx * tileJE
                              remJ = nJE - jBase
                              tileLen = ifThenElse (remJ `lt` tileJE) remJ tileJE
                          coopLoadTiles tilePairs tx jBase tileLen
                          syncBlock
                          whenM_ inBounds $ do
                            wEnvRow <- evalPreLetsAt envTiled rowI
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
                              nxt <- combFn cur inj
                              writeRef accRef nxt
                          syncBlock
                        whenM_ inBounds $ do
                          wEnvOut <- evalPreLetsAt env rowI
                          fin <- readRef accRef >>= finalizeM dEnv
                          when isMan $ writeDigestElemE @redA wEnvOut dig fin rowI
                          let envPost = wEnvOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvOut)}
                          _ <- evalClusterBindings envPost rowI postBs
                          pure ()

-- | Compile a single 'SomeSparsePatch' element update at parameter ordinal
-- @pOrd@ inside any 'CmdCUDA' backend (multi-kernel, megakernel, cooperative grid,
-- 'CUDAIO', or 'CUDADejaFu').
{-# INLINABLE compileSparsePatchStepCUDA #-}
compileSparsePatchStepCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  LowerEnv m e ->
  SomeSparsePatch ->
  m (e Int64 -> m ())
compileSparsePatchStepCUDA env (SomeSparsePatch {spTargetDigest = dig, spParamElems = pElems, spParamVar = pVar, spTargetIx = tIx, spGuard = mGuard, spMode = mode, spValExpr = (valE :: RawExpr lP a)}) =
  withJanusType @a @e $ do
    let pVarId = nameId pVar
        (hScs, valE') = hoistExprInvariantScalars (Set.singleton dig) pVarId pElems valE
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
      Nothing -> pure applyOne
      Just gE -> do
        let !fGuard = compileExpr1 envHoist pVarId gE
        pure $ \pOrd -> do
          ok <- fGuard pOrd
          whenM_ ok (applyOne pOrd)

-- | Launch one grid-stride CUDA kernel per 'SomeSparsePatch' (multi-kernel mode).
{-# INLINABLE launchSparsePatchesCUDA #-}
launchSparsePatchesCUDA ::
  forall baseM kM kE.
  (Monad baseM, CmdCUDA kM kE) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
  [SomeSparsePatch] ->
  baseM ()
launchSparsePatchesCUDA runner envSpec cfg patches =
  forM_ patches $ \p ->
    when (spParamElems p > 0) $
      launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) (spParamElems p)) $ \env -> do
        fStep <- compileSparsePatchStepCUDA env p
        gridStride1D (spParamElems p) fStep

-- | Execute 'SomeSparsePatch' updates inside a single-CTA megakernel.
{-# INLINABLE execMegaSparsePatchesCUDA #-}
execMegaSparsePatchesCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  Int ->
  e Int64 ->
  [SomeSparsePatch] ->
  LowerEnv m e ->
  m ()
execMegaSparsePatchesCUDA megaBlk tid patches env =
  unless (null patches) $ do
    syncBlock
    go Nothing patches
  where
    go _ [] = pure ()
    go mPrev (p : rest)
      | spParamElems p <= 0 = go mPrev rest
      | otherwise = do
          let dCanon = resolveEnvAlias (leAliases env) (spTargetDigest p)
          case mPrev of
            Just prevD | prevD == dCanon -> syncBlock
            _ -> pure ()
          fStep <- compileSparsePatchStepCUDA env p
          let pE = fromIntegral (spParamElems p) :: e Int64
          if megaBlk == spParamElems p
            then fStep tid
            else whenM_ (tid `lt` pE) (fStep tid)
          go (Just dCanon) rest

-- | Execute 'SomeSparsePatch' updates inside a cooperative-grid CUDA kernel.
{-# INLINABLE execSparsePatchesGridCUDA #-}
execSparsePatchesGridCUDA ::
  forall m e.
  (CmdCUDA m e) =>
  [SomeSparsePatch] ->
  LowerEnv m e ->
  m ()
execSparsePatchesGridCUDA patches env =
  unless (null patches) $ do
    syncGrid
    go Nothing patches
  where
    go _ [] = pure ()
    go mPrev (p : rest)
      | spParamElems p <= 0 = go mPrev rest
      | otherwise = do
          let dCanon = resolveEnvAlias (leAliases env) (spTargetDigest p)
          case mPrev of
            Just prevD | prevD == dCanon -> syncGrid
            _ -> pure ()
          fStep <- compileSparsePatchStepCUDA env p
          gridStride1D (spParamElems p) fStep
          go (Just dCanon) rest

-- | Grid-stride multi-output fused kernel for 'ClusterFor'.
{-# INLINABLE cudaClusterForKernel #-}
cudaClusterForKernel ::
  forall l m e.
  (CmdCUDA m e) =>
  Int ->
  Int ->
  [SomeClusterBinding l] ->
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
  forall l a n m e.
  (CmdCUDA m e, TensorScalar a, KnownNat n) =>
  MonoidSpec a ->
  Proxy n ->
  Int ->
  Int ->
  [SomeClusterBinding l] ->
  RawExpr l a ->
  Digest ->
  Int ->
  Bool ->
  [SomeClusterBinding l] ->
  LowerEnv m e ->
  m ()
cudaClusterAssocScanBlockKernel mon pCap nElems ixVar preBs inE dig sVar isMan postBs =
  cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixVar preBs inE dig sVar isMan postBs Nothing

-- | Parallel block-level associative scan with fused pre-map, post-map, and
-- optional small inner-unpack epilogue ('casPostUnpack').
cudaClusterAssocScanBlockKernelWithUnpack ::
  forall l a n m e.
  (CmdCUDA m e, TensorScalar a, KnownNat n) =>
  MonoidSpec a ->
  Proxy n ->
  Int ->
  Int ->
  [SomeClusterBinding l] ->
  RawExpr l a ->
  Digest ->
  Int ->
  Bool ->
  [SomeClusterBinding l] ->
  Maybe (Int, Name IxR l, [SomeClusterBinding l]) ->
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
                    uIxId = nameId uIxVar
                 in if innerK <= 8
                      then forM_ [0 .. innerK - 1] $ \uInt -> do
                        let idxU = baseU + fromIntegral uInt
                            envU = envPost2 {leIxVars = IM.insert uIxId idxU (leIxVars envPost2)}
                        _ <- evalClusterBindings envU idxU uBs
                        pure ()
                      else rangeM 0 kE $ \u -> do
                        let idxU = baseU + u
                            envU = envPost2 {leIxVars = IM.insert uIxId idxU (leIxVars envPost2)}
                        _ <- evalClusterBindings envU idxU uBs
                        pure ()

-- | Grid-stride fused source-loop + horizontal atomic scatter kernel.
cudaClusterScatterKernel ::
  forall l m e.
  (CmdCUDA m e) =>
  Int ->
  Int ->
  [SomeClusterBinding l] ->
  [SomeScatterOp l] ->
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
        ( (\(SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr l scA)) ->
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
          ) :: SomeScatterOp l -> m ()
        )
        scats

-- | Shared-memory tiled 2D semiring GEMM kernel with fused output epilogue.
cudaTiledMatmulEpilogueKernel ::
  forall l sr a tileSq m e.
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
  [SomeClusterBinding l] ->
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
exprHasLargeReduce :: DimEnv -> Int -> RawExpr n a -> Bool
exprHasLargeReduce dEnv thresh root = fst (go Set.empty root)
  where
    goH :: forall m ts. Set.Set Digest -> HExprArgs m ts -> (Bool, Set.Set Digest)
    goH s HANil = (False, s)
    goH s (HACons e rest) = let (b1, s1) = go s e in if b1 then (True, s1) else goH s1 rest
    go2 :: forall m1 m2 c d. Set.Set Digest -> RawExpr m1 c -> RawExpr m2 d -> (Bool, Set.Set Digest)
    go2 s x y = let (b1, s1) = go s x in if b1 then (True, s1) else go s1 y
    go3 :: forall m c d. Set.Set Digest -> RawExpr m Bool -> RawExpr m c -> RawExpr m d -> (Bool, Set.Set Digest)
    go3 s c t f = let (b1, s1) = go s c in if b1 then (True, s1) else go2 s1 t f
    go :: forall m b. Set.Set Digest -> RawExpr m b -> (Bool, Set.Set Digest)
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
        ClusterFor _ sh nElems ixVar bs patches _
          | nElems <= maxBlk && all (\p -> spParamElems p <= maxBlk) patches ->
              let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bs
                  maxRed = foldl (\a (HoistedReduce _ _ rSh _ _ _ _) -> max a (sixEvalSize dEnv rSh)) 0 hReds
                  hasBigOther = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasLargeReduce dEnv 32 e) bs
                  isSymKern2D =
                    maxBlk >= 32
                      && isJust (matchSymbolicKernel2D dEnv (const LVCContig) sh nElems (nameId ixVar) bs)
                  w = max 4 (bindingsBodyWeight bs + 8 * length hReds + 8 * length patches)
                  needBase = max (max 1 nElems) (foldl' max 0 (map spParamElems patches))
               in if isSymKern2D
                    then Nothing
                    else if not (null hReds) && maxRed <= 4096 && w <= 160
                    then
                      let needT = if maxRed >= 32 && maxBlk >= 32 then max 32 (nextPow2 needBase) else nextPow2 needBase
                       in if needT <= maxBlk then Just (needT, w, True) else Nothing
                    else
                      if not hasBigOther && w <= 160
                        then Just (needBase, w, False)
                        else Nothing
        ClusterContract _ _ _ _ _ spec tree _ _ _ prols postBs _ patches _
          | CBinary meta (CLeaf eidL survL) (CLeaf eidR survR) <- tree,
            all (\p -> spParamElems p <= maxBlk) patches ->
              let hg = fromContractSpec dEnv spec
                  verts = hgVerts hg
                  opArr = IM.fromList (zip [0 ..] (csOperands spec))
                  leafDirect eid surv = case IM.lookup eid opArr of
                    Just (ContractOperand _ rawLs) -> rawLs == surv
                    Nothing -> False
                  nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
                  kDim = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
                  prolW = sum [4 | _ <- IM.elems prols]
                  w = 12 + prolW + bindingsBodyWeight postBs + 8 * length patches
               in if leafDirect eidL survL && leafDirect eidR survR && nOut <= maxBlk && nOut * kDim <= 16384 && w <= 160
                    then Just (max (max 1 nOut) (foldl' max 0 (map spParamElems patches)), w, False)
                    else Nothing
        ClusterAssocScan _ _ _ nElems _ preBs _ _ _ _ _ postBs mPostUnpack _ _
          | nElems >= 1,
            let cap = nextPow2 (max 1 nElems),
            cap <= maxBlk ->
              let unpW = case mPostUnpack of
                    Nothing -> 0
                    Just (k, _, uBs) -> k * bindingsBodyWeight uBs
                  w = 16 + bindingsBodyWeight preBs + bindingsBodyWeight postBs + unpW
               in if w <= 160 then Just (cap, w, True) else Nothing
        ClusterRunST _ _ _ _ _ _ nElems _ (STProgram stms _) _ _ postBs extraB _
          | nElems <= maxBlk && extraB <= 8192 ->
              let w = 24 + bindingsBodyWeight postBs
                  isPar = stStmtsHasParallelForCUDA dEnv (coopSTBlockDim cfg) stms
                  needT = if isPar then min (coopSTBlockDim cfg) (max 1 (nextPow2 (max 1 nElems))) else max 1 nElems
               in if w <= 160 && needT <= maxBlk then Just (needT, w, isPar) else Nothing
        ClusterRunSTMulti _ _ (STMultiCall _ stms _) outs _ extraB
          | extraB <= 8192 && all (\(_, nEl, _) -> nEl <= maxBlk) outs ->
              let maxOut = foldl (\a (_, nEl, _) -> max a nEl) 1 outs
                  isPar = stStmtsHasParallelForCUDA dEnv (coopSTBlockDim cfg) stms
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
        ClusterScatter _ _ nSrc _ preBs scats _
          | nSrc <= maxBlk
              && all (\(SomeScatterOp sDig _ _ nDst _ _ _) -> specPhysicalSize envSpec sDig nDst <= maxBlk) scats ->
              let maxDst = foldl (\acc (SomeScatterOp sDig _ _ nDst _ _ _) -> max acc (specPhysicalSize envSpec sDig nDst)) 1 scats
                  w = 8 + bindingsBodyWeight preBs + 4 * length scats
               in if w <= 160 then Just (max nSrc maxDst, w, False) else Nothing
        ClusterScanSeq _ _ nElems _ steps _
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

-- | Outline a serial single-output 'ClusterRunST' into a shared @static __device__@
-- helper function (deduplicated by structural SHA-256 fingerprint across the
-- entire CUDA translation unit, including across 'ClusterIterate' boundaries),
-- falling back to inline execution when not outline-eligible.
execSerialSTClusterCUDA ::
  forall n l m e sh stA.
  (CmdCUDA m e, TensorScalar stA) =>
  DimEnv ->
  Int ->
  Proxy stA ->
  Digest ->
  Int ->
  Bool ->
  SIx sh ->
  Int ->
  [STStmt n] ->
  Int ->
  IM.IntMap SomeSTInit ->
  Int ->
  [SomeClusterBinding l] ->
  STMTabPlan ->
  LowerEnv m e ->
  m ()
execSerialSTClusterCUDA dEnv stepExtraOff (_ :: Proxy stA) dig sVar isMan sh nElems stms resId inits ixVar postBs stPlan env =
  let extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      hdr = "CUDA|ST1|" <> show (typeRep (Proxy @stA)) <> "|" <> show sh <> "|" <> show nElems
   in case (IM.null inits && isMan && null postBs) of
        True
          | Just (h, extPs, digBinds, inpBinds, sameAl) <-
              analyzeSTOutline defaultCompileConfig env [dig] [resId] stPlan stms hdr ->
              let outPtrByte = withJanusType @stA @e (fromVoidPtr (toVoidPtr (lookupDigestPtr @stA dig env)) :: e (Ptr Word8))
                  mkHEnv wOut wExtra wExts =
                    let pickW (Left _) = wOut
                        pickW (Right i) = wExts !! i
                        al = either (const emptyDigestAliases) id (digestAliasesFromMap (Map.fromList sameAl))
                     in LowerEnv
                          { leDimEnv = dEnv,
                            leInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds],
                            leScratch = wExtra,
                            leSlots = Map.empty,
                            leAliases = al,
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
               in withOutlinePtrs (outPtrByte : extraBuf : extPs) $ \pArgs unpackPtrs ->
                    emitLocalFunArgsM_
                      ("tensor_cuda_st_" <> h)
                      ( \_ fArgs ->
                          case unpackPtrs fArgs of
                            (wOut : wExtra : wExts) -> do
                              let hEnv = mkHEnv wOut wExtra wExts
                              (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks wExtra 0 hEnv IM.empty stms
                              unless (IS.member resId aliasedOuts) $
                                copyFrozenMTabWithPost @stA @VoidS resId dig 0 True 0 [] env' nElems
                            _ -> error "execSerialSTClusterCUDA: outline arg mismatch"
                      )
                      pArgs
        _ -> do
          (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
          let needMan = isMan && not (IS.member resId aliasedOuts)
          when (needMan || not (null postBs)) $
            copyMTabCUDAWithPostCoop @stA 1 resId dig sVar needMan ixVar postBs env' nElems

-- | Outline a serial multi-output 'ClusterRunSTMulti' into a shared
-- @static __device__@ helper function when outline-eligible.
execSerialSTMultiClusterCUDA ::
  forall n m e outs.
  (CmdCUDA m e) =>
  DimEnv ->
  Int ->
  Digest ->
  STMultiCall n outs ->
  IM.IntMap SomeSTInit ->
  STMTabPlan ->
  LowerEnv m e ->
  m ()
execSerialSTMultiClusterCUDA dEnv stepExtraOff callD (STMultiCall _ stms stOuts) inits stPlan env =
  let extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      outDs = stMultiOutDigestsList callD stOuts
      outTids = stOutSpecsIds stOuts
      hdr = "CUDA|STM|" <> show (length outDs) <> "|" <> stMultiOutSpecsTag dEnv stOuts
   in case IM.null inits of
        True
          | Just (h, extPs, digBinds, inpBinds, sameAl) <-
              analyzeSTOutline defaultCompileConfig env outDs outTids stPlan stms hdr ->
              let lookupOutBytes :: forall m1 os. Int -> STOutSpecs m1 os -> [e (Ptr Word8)]
                  lookupOutBytes _ STONil = []
                  lookupOutBytes !k (STOCons (_ :: SIx j) _ rest) =
                    let d = stMultiOutDigest callD k
                        r = resolveEnvAlias (leAliases env) d
                        p =
                          if r == resolveEnvAlias (leAliases env) (leRootDigest env)
                            then leRootOut env
                            else case Map.lookup r (leExtraOuts env) of
                              Just ep -> ep
                              Nothing -> case Map.lookup r (leSlots env) of
                                Just slot -> ptrAdd (leScratch env) (fromIntegral (bsOffsetBytes slot))
                                Nothing -> error "execSerialSTMultiClusterCUDA: missing output buffer"
                     in p : lookupOutBytes (k + 1) rest
                  outPtrs = lookupOutBytes 0 stOuts
                  nOuts = length outDs
                  mkHEnv wOuts wExtra wExts =
                    let pickW (Left i) = wOuts !! i
                        pickW (Right i) = wExts !! i
                        (rDig, rOut) = case zip outDs wOuts of
                          (p : _) -> p
                          [] -> (callD, wExtra)
                        al = either (const emptyDigestAliases) id (digestAliasesFromMap (Map.fromList sameAl))
                     in LowerEnv
                          { leDimEnv = dEnv,
                            leInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds],
                            leScratch = wExtra,
                            leSlots = Map.empty,
                            leAliases = al,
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
               in withOutlinePtrs (outPtrs <> (extraBuf : extPs)) $ \pArgs unpackPtrs ->
                    emitLocalFunArgsM_
                      ("tensor_cuda_stm_" <> h)
                      ( \_ fArgs ->
                          let ws = unpackPtrs fArgs
                              (wOuts, restW) = splitAt nOuts ws
                           in case restW of
                                (wExtra : wExts) -> do
                                  let hEnv = mkHEnv wOuts wExtra wExts
                                  (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks wExtra 0 hEnv IM.empty stms
                                  copySTMultiOutsCUDACoop aliasedOuts 1 callD stOuts env'
                                _ -> error "execSerialSTMultiClusterCUDA: outline arg mismatch"
                      )
                      pArgs
        _ -> do
          (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan defaultSerialSTHooks extraBuf 0 env inits stms
          copySTMultiOutsCUDACoop aliasedOuts 1 callD stOuts env'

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
    ClusterFor _ _ nElems ixVar bindings cfPatches _ -> do
      let ixId = nameId ixVar
          writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
          sNodes = collectBindingsScalarNodes writtenDigs bindings
          (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixId) nElems bindings
      envPre <- preloadScalarNodes sNodes env
      envReady <-
        if null hReds
          then pure envPre
          else do
            let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixId 0 (leIxVars envPre)} else envPre
            evalHoistedReducesCUDA megaBlk hReds envIx0
      let nE = fromIntegral nElems :: e Int64
          !fBs = compileClusterBindings envReady (IM.singleton ixId id) IM.empty id bindings'
      if megaBlk == nElems
        then fBs tid
        else whenM_ (tid `lt` nE) (fBs tid)
      execMegaSparsePatchesCUDA megaBlk tid cfPatches env
    ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ccPatches _ ->
      case tree of
        CBinary meta (CLeaf eidL _) (CLeaf eidR _) ->
          let hg = fromContractSpec dEnv spec
              verts = hgVerts hg
              opArr = IM.fromList (zip [0 ..] (csOperands spec))
              nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
              nE = fromIntegral nOut :: e Int64
              rdOp eid idx = case IM.lookup eid prols of
                Just (SomeLeafPrologue _ pVar pExpr _) ->
                  evalExprE (env {leIxVars = IM.insert (nameId pVar) idx (leIxVars env)}) pExpr
                Nothing -> case IM.lookup eid opArr of
                  Just (ContractOperand opNode _) -> readNodeElemE env opNode idx
                  Nothing -> error "execMegaStepCUDA: missing contraction operand"
              wrRoot outIdx val = do
                when isMan $ writeDigestElemE env dig val outIdx
                let env1 =
                      env
                        { leIxVars = IM.insert (nameId ixVar) outIdx (leIxVars env),
                          leScalarVars = IM.insert (nameId sVar) (SomeExp val) (leScalarVars env)
                        }
                _ <- evalClusterBindings env1 outIdx postBs
                pure ()
           in do
                whenM_ (tid `lt` nE) $
                  lowerBinaryContractWithFns pSR verts meta (rdOp eidL) (rdOp eidR) wrRoot tid (tid + 1)
                execMegaSparsePatchesCUDA megaBlk tid ccPatches env
        _ -> error "execMegaStepCUDA: unexpected contraction tree"
    ClusterAssocScan _ mon _ nElems ixVar preBs inE dig sVar isMan _ postBs mPostUnpack _ _ ->
      case someNatVal (fromIntegral (max 1 megaBlk)) of
        SomeNat pCap ->
          cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems (nameId ixVar) preBs inE dig (nameId sVar) isMan postBs mPostUnpack env
    ClusterRunST _ (pStA :: Proxy stA) dig sVar isMan sh nElems _ (STProgram stms resIdName) inits ixVar postBs _ _ -> do
      let resId = nameId resIdName
          sVarId = nameId sVar
          ixId = nameId ixVar
          directCand =
            if isMan && isNothing (digestLayoutInfo env dig)
              then IM.singleton resId dig
              else IM.empty
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      if stStmtsHasParallelForCUDA dEnv megaBlk stms && megaBlk > 1
        then case someNatVal (fromIntegral megaBlk) of
          SomeNat pBlk -> do
            (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
            when (stHasDirtyW resId endSt || (not (null postBs) && not (IM.null (stDirtyW endSt)))) syncBlock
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
                          { leIxVars = IM.insert ixId tid (leIxVars env'),
                            leScalarVars = IM.insert sVarId (SomeExp val) (leScalarVars env')
                          }
                  _ <- evalClusterBindings envPost tid postBs
                  pure ()
        else
          whenM_ (tid `eq` 0) $
            execSerialSTClusterCUDA dEnv stepExtraOff pStA dig sVarId isMan sh nElems stms resId inits ixId postBs stPlan env
    ClusterRunSTMulti _ callD call@(STMultiCall _ stms stOuts) _ inits _ -> do
      let directCand =
            IM.filter (isNothing . digestLayoutInfo env) (stMultiDirectOutMap callD stOuts)
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      if stStmtsHasParallelForCUDA dEnv megaBlk stms && megaBlk > 1
        then case someNatVal (fromIntegral megaBlk) of
          SomeNat pBlk -> do
            (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
            when (stMultiOutsNeedCopy aliasedOuts stOuts) $ do
              when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) stOuts) syncBlock
              copySTMultiOutsCUDACoop aliasedOuts megaBlk callD stOuts env'
        else
          whenM_ (tid `eq` 0) $
            execSerialSTMultiClusterCUDA dEnv stepExtraOff callD call inits stPlan env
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
              vId = binderId v
          if nSrc <= 1
            then whenM_ ((tid `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $
              execAccumBodySerialCUDA mon (BufDigest dig) (env {leIxVars = IM.insert vId (0 :: e Int64) (leIxVars env)}) body
            else rangeM 0 (fromIntegral iters) $ \step -> do
              let j = tid + step * blkE
              whenM_ (j `lt` nSrcE) $
                execAccumBodyCUDA mon (BufDigest dig) (env {leIxVars = IM.insert vId j (leIxVars env)}) body
        _ -> error "execMegaStepCUDA: unsupported ClusterRunAccum"
    ClusterScatter _ _ nSrc srcVar preBs (scats :: [SomeScatterOp scL]) _ -> do
      let initScat :: SomeScatterOp scL -> m ()
          initScat (SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scL scA)) =
            withJanusType @scA @e $ do
              let physDst = digestPhysicalSize env sDig nDst
                  outP = lookupDigestPtr @scA sDig env
              z <- evalMonoidEmptyValE dEnv sMon
              whenM_ (tid `lt` fromIntegral physDst) $
                JM.pokeElemOff outP z tid
          applyScat :: LowerEnv m e -> SomeScatterOp scL -> m ()
          applyScat env1 (SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scL scA)) =
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              if nSrc <= 1
                then serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                else atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
      mapM_ initScat scats
      syncBlock
      whenM_ (tid `lt` fromIntegral nSrc) $ do
        let env0 = env {leIxVars = IM.insert (nameId srcVar) tid (leIxVars env)}
        env1 <- evalClusterBindings env0 tid preBs
        mapM_ (applyScat env1) scats
    ClusterScanSeq _ _ nElems ixVar (steps :: [SeqScanStep ssL]) _ ->
      whenM_ (tid `eq` 0) $ do
        let indexedSteps = zip [0 :: Int ..] steps
            initRefOne :: SomeSeqScanOp ssL -> m (SomeCUDAScanRef m e)
            initRefOne = \case
              SomeSeqScan _ _ _ _ _ (initE :: RawExpr ssL scA) _ _ _ _ ->
                withJanusType @scA @e (evalExprE env initE >>= fmap SomeCUDAScanRef . newRef)
              SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr ssL scA) ->
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @scAcc @e $ do
                      v0 <- emptyM dEnv
                      SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0
            stepOne :: e Int64 -> LowerEnv m e -> IM.IntMap (SomeCUDAScanRef m e) -> [(Int, SeqScanStep ssL)] -> m (LowerEnv m e)
            stepOne _ curEnv _ [] = pure curEnv
            stepOne i curEnv refMap ((idx, st) : rest) = case st of
              SeqStepBind b -> evalClusterBindings curEnv i [b] >>= \e' -> stepOne i e' refMap rest
              SeqStepScan op -> case (op, refMap IM.! idx) of
                (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref m e b))
                  | Just Refl <- eqT @scA @b ->
                      withJanusType @b @e $ do
                        c <- readRef r
                        x <- evalExprE curEnv inE
                        nxt <- evalExprE (curEnv {leScalarVars = IM.insert (nameId cVar) (SomeExp c) (IM.insert (nameId xVar) (SomeExp x) (leScalarVars curEnv))}) stepE
                        writeRef r nxt
                        when isMan $ writeDigestElemE @b curEnv dig nxt i
                        stepOne i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp nxt) (leScalarVars curEnv)}) refMap rest
                (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref m e scAcc))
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
                          stepOne i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp fin) (leScalarVars curEnv)}) refMap rest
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
          let env0 = env {leIxVars = IM.insert (nameId ixVar) i (leIxVars env)}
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
                (Set.fromList [d | (d, d') <- Map.toList (digestAliasesToMap aliases), Set.member d' baseDigs || Set.member (resolveSpecAlias aliases d') baseDigs])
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
            Nothing ->
              case Map.lookup (StepIdx stepIdx) (cpStepSchedules plan) of
                Just s -> Just s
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
            let resolveA = resolveSpecAlias aliases
                digMeta =
                  Map.fromList
                    [(resolveA d, (nEl, eB)) | (_, cl) <- runItems, (d, nEl, eB) <- clusterManifestOutputs cl]
                promoSet = Set.fromList (map fst promoOffs)
                planForMega =
                  if Set.null promoSet
                    then plan
                    else plan {cpSlots = Map.withoutKeys (cpSlots plan) promoSet}
                megaWaves =
                  scheduleGridWaves
                    [ ((stepIdx, cl), clusterGridAccess cfg dEnv megaBlk extraBaseOff digMeta IM.empty planForMega envBase stepIdx cl)
                      | (stepIdx, cl) <- runItems
                    ]
                runStep (stepIdx, cl) =
                  let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
                      stepEnv =
                        envBase
                          { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                            leScalarNodes = Map.empty
                          }
                   in execMegaStepCUDA (crmKind runner) dEnv megaBlk stepExtraOff cl stepEnv
             in execGridWaves syncBlock runStep megaWaves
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
  ClusterFor _ sh nElems ixVar bindings cfPatches _ ->
    let ixId = nameId ixVar
        mGpuSched = case mClSched of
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
          let resolveA = resolveDigestKey (leAliases env)
              digAligned16 d =
                baseAligned
                  && isNothing (digestLayoutInfo env d)
                  && case Map.lookup (resolveA d) (cesOutputSlices envSpec) of
                    Nothing -> True
                    Just (_, bOff) -> bOff `mod` 16 == 0
           in VecCallbacks
                { vcEvalScalar = \baseOrd ex -> evalExprE (env {leIxVars = IM.insert ixId baseOrd (leIxVars env)}) ex,
                  vcEvalIx = \baseOrd ix -> evalIxE (env {leIxVars = IM.insert ixId baseOrd (leIxVars env)}) ix,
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
                    let !fTail = if tailCnt > 0 then compileClusterBindings envPre (IM.singleton ixId id) IM.empty id bindings else \_ -> pure ()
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
                        !fTail = if totalTail > 0 then compileClusterBindings envPre (IM.singleton ixId id) IM.empty id bindings else \_ -> pure ()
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
          let (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixId) nElems bindings
              hasBigHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
           in if nElems <= cudaBlockSize cfg && hasBigHoist && cudaBlockSize cfg >= 32
                then
                  let redBlk = max 32 (min (cudaBlockSize cfg) (max 128 (nextPow2 (max 1 nElems))))
                      lcfgR = mkLaunch2D 1 1 redBlk 1
                   in launchWithEnvBounds runner envSpec lcfgR (boundsFor lcfgR) $ \env -> do
                        envPre <- preloadScalarNodes sNodes env
                        let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixId 0 (leIxVars envPre)} else envPre
                        envHoist <- evalHoistedReducesCUDA redBlk hReds envIx0
                        let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
                        ti <- ask
                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti)
                        whenM_ (tx `lt` fromIntegral nElems) (fBs tx)
                else
                  case crmKind runner of
                    CUDARunnerCUDAIO ->
                      launchWithEnvBoundsSyncFreeSetup runner envSpec (mkLaunch1D 1 1) Nothing $ \env -> do
                        envPre <- preloadScalarNodes sNodes env
                        let envIO = lowerEnvCUDAIOToIO envPre
                        case tryRunFastClusterBindingsRangeIO envIO ixId bindings 0 (fromIntegral nElems) 1 of
                          Just fastAct -> pure (liftIO fastAct)
                          Nothing ->
                            let !fBs = compileClusterBindings envPre (IM.singleton ixId id) IM.empty id bindings
                             in pure (rangeM 0 (fromIntegral nElems) fBs)
                    CUDARunnerGeneric ->
                      let lcfgS = mkLaunch1D blkSz nElems
                       in launchWithEnvBoundsSyncFreeSetup runner envSpec lcfgS (boundsFor lcfgS) $ \env ->
                            cudaClusterForKernelDirectSetup sNodes lcfgS nElems ixId bindings env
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
                    ( \(SomeClusterBinding dig _ _ _ _ (ex :: RawExpr cfL cA)) ->
                        case tryEvalConstSmallTable dEnv ixId nElems ex of
                          Nothing -> Nothing
                          Just vals ->
                            Just $ \env ->
                              forM_ (zip [0 :: Int ..] vals) $ \(k, val) ->
                                writeDigestElemE @cA env dig (evalLitE @kE val) (fromIntegral k)
                    )
                    bindings
                )
            else Nothing
     in (\def -> maybe def id tryConstLUTCuda >> unless (null cfPatches) (launchSparsePatchesCUDA runner envSpec cfg cfPatches)) $
          case matchTiledPermuteND dEnv specHasCustomLay sh ixId bindings of
          Just (TiledPermuteNDMatch bDim rows cols srcVar (srcExpr :: RawExpr tpL elemA) dig sVar isMan postBs) ->
            let defaultTDim = if cudaBlockSize cfg >= 128 then 16 else 8
                schedTDim = case mGpuSched >>= \gs -> case gmsGridTile gs of (t : _) | t >= 8 -> Just t; _ -> Nothing of
                  Just t -> min (if cudaBlockSize cfg >= 256 then 32 else 16) t
                  Nothing -> defaultTDim
                tDim = min schedTDim (max 8 (cudaBlockSize cfg))
                maxBlkRows = min tDim (max 1 (cudaBlockSize cfg `div` tDim))
                blkRows = case mGpuSched of
                  Just gs | not (null (gmsGridTile gs)) ->
                    let (_, by, _) = gmsBlockDims gs
                     in max 1 (min maxBlkRows by)
                  _ -> maxBlkRows
                smemPad = max 1 (maybe 1 gmsSmemPad mGpuSched)
                gX = max 1 ((cols + tDim - 1) `div` tDim)
                gY = max 1 ((rows + tDim - 1) `div` tDim)
                smemSz = tDim * (tDim + smemPad)
                trav = case mGpuSched of
                  Just gs -> gmsTileTraversal gs
                  Nothing -> if bDim * rows * cols >= 16384 then TravMortonZ else TravRowMajor
                lcfgTr = mkLaunch3D gX gY bDim tDim blkRows 1
                mTrBounds = adaptiveLaunchBounds lcfgTr 20 (fmap (\gs -> (tDim * blkRows, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched)
             in case someNatVal (fromIntegral smemSz) of
                  SomeNat pSmem ->
                    launchWithEnvBounds runner envSpec lcfgTr mTrBounds $ \(env :: LowerEnv cudaM e) ->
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
                                    { leIxVars = IM.insert ixId dstOff (leIxVars env),
                                      leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)
                                    }
                            _ <- evalClusterBindings envPost dstOff postBs
                            pure ()
                        )
          Nothing ->
            case (crmKind runner, analyzeOuterUnswitch dEnv specHasCustomLay sh ixId bindings) of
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
                                  (IM.singleton ixId id)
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
                let allowSharedStencil = isNothing (cudaScheduleOverride cfg) || maybe True gmsUseShared mGpuSched
                 in case (cudaBlockSize cfg >= 32 && allowSharedStencil, matchStencil1D dEnv specHasCustomLay sh nElems ixId bindings) of
                  (True, Just (Stencil1DMatch outN inN _ pad haloSpan (srcNode :: RawNode st1L sIx stA) localVar haloTabId haloBs)) ->
                    let stBlk = max 32 (min 256 blkSz)
                        nBlks = max 1 ((outN + stBlk - 1) `div` stBlk)
                        sLen = stBlk + haloSpan
                        lcfgSt1 = mkLaunch2D nBlks 1 stBlk 1
                        mStBounds = adaptiveLaunchBounds lcfgSt1 bodyW (fmap (\gs -> (stBlk, max 1 (min 4 (gmsMinBlocksPerSM gs)))) mGpuSched)
                     in case someNatVal (fromIntegral sLen) of
                          SomeNat pHalo ->
                            launchWithEnvBounds runner envSpec lcfgSt1 mStBounds $ \(env :: LowerEnv cudaM e) ->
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
                                              { leIxVars = IM.insert ixId gIdx (IM.insert localVar tx (leIxVars env)),
                                                leSTMTabs = IM.insert haloTabId (SomeMTabPtr (rawNodeShape srcNode) sHalo) (leSTMTabs env)
                                              }
                                      _ <- evalClusterBindings envHalo gIdx haloBs
                                      pure ()
                  _
                    | cudaBlockSize cfg >= 64 && allowSharedStencil,
                      let st2Tile = if cudaBlockSize cfg >= 256 then 16 else 8,
                      Just (Stencil2DMatch rows cols tDim lyVar lxVar planes haloBs) <-
                        matchStencil2D dEnv specHasCustomLay st2Tile sh ixId bindings ->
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
                                                        ixId
                                                        gIdx
                                                        (IM.insert lyVar ty (IM.insert lxVar tx (leIxVars envH)))
                                                  }
                                          _ <- evalClusterBindings envRun gIdx haloBs
                                          pure ()
                                      withStagedPlanes (Stencil2DPlane (srcNode :: RawNode pL pIx pA) pOff tabId : morePs) envH =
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
                    (\defTop ->
                      case matchSymbolicKernel2D dEnv specLayoutCap sh nElems ixId bindings of
                        Just sk
                          | cudaBlockSize cfg >= 32 ->
                              let tileI = max 32 (min 128 (cudaBlockSize cfg))
                                  nRowBlocks = (skNumI sk + tileI - 1) `div` tileI
                                  lcfgSK = mkLaunch2D nRowBlocks 1 tileI 1
                               in launchWithEnvBounds runner envSpec lcfgSK (boundsFor lcfgSK) $ \env0 -> do
                                    envPre <- preloadScalarNodes sNodes env0
                                    execSymbolicKernel2DBlockCUDA dEnv tileI ixId sk envPre
                        _ -> defTop
                    ) $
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
                                              envOut0 = env {leIxVars = IM.insert ixId 0 (leIxVars env)}
                                          envOut1 <-
                                            foldM
                                              ( \acc (TopReduceLet vid (rhs :: RawExpr lL lb)) ->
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
                                              evalPreLetWarp acc (TopReduceLet vid (rhs :: RawExpr lL lb)) =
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
                                                                !fBodyL = compileExpr1 acc (binderId rvL) bodyL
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
                                                envOut0 = env {leIxVars = IM.insert ixId outI (leIxVars env)}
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
                              then case analyzeClusterForVec dEnv specLayoutCap sh nElems ixId bindings of
                                Just vp ->
                                  case vpKind vp of
                                    VecFloat | (vpFlat vp && nElems >= 16) || (not (vpFlat vp) && vpInnerDim vp >= 8) ->
                                      let baseAl = vpFlat vp || (vpInnerDim vp `mod` 4 == 0)
                                       in launchVecCUDA 4 vp (\env bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixId (mkVecCB baseAl env) bOrd bindings)
                                    VecDouble | (vpFlat vp && nElems >= 8) || (not (vpFlat vp) && vpInnerDim vp >= 4) ->
                                      let baseAl = vpFlat vp || (vpInnerDim vp `mod` 2 == 0)
                                       in launchVecCUDA 2 vp (\env bOrd -> emitClusterForVecStep dEnv (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixId (mkVecCB baseAl env) bOrd bindings)
                                    _ -> launchScalarFor
                                Nothing -> launchScalarFor
                              else launchScalarFor
  ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps _ ->
    let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
        !sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
        blkSz = max 1 (min (cudaBlockSize cfg) (min 256 (nextPow2 (max 1 innerDim))))
        lcfgRL = mkLaunch2D outerDim 1 blkSz 1
        nDoubles = max 1 ((peakRowBytes + 7) `div` 8)
        iters = (innerDim + blkSz - 1) `div` blkSz
        exactFit = blkSz == innerDim
        colId = nameId colVar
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
                                    (IM.fromList [(nameId sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colId, sfSnd)])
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
  ClusterScanSeq _ _ nElems ixVar steps _ ->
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
        let env0 = env {leIxVars = IM.insert (nameId ixVar) i (leIxVars env)}
        _ <- execSeqStepsCUDA i env0 refMap indexedSteps
        pure ()
  ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr casL elemA) dig sVar isMan _ postBs mPostUnpack _ _ ->
    let ixId = nameId ixVar
        sVarId = nameId sVar
        mGpuSched = case mClSched of
          Just (ClusterScheduleGPU gs) -> Just gs
          _ -> Nothing
        schedBlk = case mGpuSched of
          Just gs | nElems > cudaBlockSize cfg ->
            let (bx, _, _) = gmsBlockDims gs
             in max 4 (min (cudaBlockSize cfg) (max (min 128 (cudaBlockSize cfg)) bx))
          _ -> cudaBlockSize cfg
        blkCap = max 4 (min 1024 (nextPow2 (max 4 schedBlk)))
        mBounds = fmap (\gs -> (blkCap, max 1 (min 2 (gmsMinBlocksPerSM gs)))) mGpuSched
     in if nElems <= blkCap
          then
            let cap = nextPow2 (max 1 nElems)
             in case someNatVal (fromIntegral cap) of
                  SomeNat pCap ->
                    launchWithEnvBounds runner envSpec (mkLaunch2D 1 1 cap 1) (fmap (\(_, mb) -> (cap, mb)) mBounds) $ \env ->
                      cudaClusterAssocScanBlockKernelWithUnpack mon pCap nElems ixId preBs inE dig sVarId isMan postBs mPostUnpack env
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
                                let env0 = env {leIxVars = IM.insert ixId gIdx (leIxVars env)}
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
                                    { leIxVars = IM.insert ixId gIdx (leIxVars env),
                                      leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env)
                                    }
                            env2 <- evalClusterBindings env1 gIdx postBs
                            case mPostUnpack of
                              Nothing -> pure ()
                              Just (innerK, uIxVar, uBs) ->
                                let kE = fromIntegral innerK
                                    baseU = gIdx * kE
                                    uIxId = nameId uIxVar
                                 in if innerK <= 8
                                      then forM_ [0 .. innerK - 1] $ \uInt -> do
                                        let idxU = baseU + fromIntegral uInt
                                            envU = env2 {leIxVars = IM.insert uIxId idxU (leIxVars env2)}
                                        _ <- evalClusterBindings envU idxU uBs
                                        pure ()
                                      else rangeM 0 kE $ \u -> do
                                        let idxU = baseU + u
                                            envU = env2 {leIxVars = IM.insert uIxId idxU (leIxVars env2)}
                                        _ <- evalClusterBindings envU idxU uBs
                                        pure ()
  ClusterScatter _ _ nSrc srcVar preBs (scats :: [SomeScatterOp scL]) _ -> do
    let srcId = nameId srcVar
    if nSrc <= 1
      then
        launchWithEnv runner envSpec (mkLaunch1D 1 1) $ \(env :: LowerEnv cudaM e) -> do
          mapM_
            ( \(SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scL scA)) ->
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
            let env0 = env {leIxVars = IM.insert srcId (0 :: e Int64) (leIxVars env)}
            env1 <- evalClusterBindings env0 (0 :: e Int64) preBs
            mapM_
              ( \(SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scL scA)) ->
                  ( withJanusType @scA @e $ do
                      dstOrd <- evalIxE env1 dstIx
                      val <- evalExprE env1 valE
                      serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                  ) ::
                    cudaM ()
              )
              scats
      else do
        forM_ scats $ \(SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scL scA)) ->
          let physDst = specPhysicalSize envSpec sDig nDst
           in launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) physDst) $ \env ->
                cudaFillZeroKernel @scA dEnv sMon physDst (lookupDigestPtr @scA sDig env)
        launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nSrc) $ \env ->
          cudaClusterScatterKernel nSrc srcId preBs scats env
  ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ccPatches _ -> do
    let hg = fromContractSpec dEnv spec
    if IM.null prols && null postBs
      then launchContractTreeCUDA runner envSpec cfg mClSched pSR hg spec tree extraBaseOff (BufDigest dig)
      else launchContractClusterCUDA runner envSpec cfg mClSched pSR hg spec tree prols dig (nameId sVar) isMan (nameId ixVar) postBs extraBaseOff
    unless (null ccPatches) $
      launchSparsePatchesCUDA runner envSpec cfg ccPatches
  ClusterRunAccum _ dig mon _ nElems _ (AccumProgram (stms :: [AccumStmt VoidS accI accA])) ->
    let physElems = specPhysicalSize envSpec dig nElems
     in launchAccumFullCUDA @VoidS @accI @accA runner envSpec cfg dEnv mon nElems physElems (BufDigest dig) stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resIdName) inits ixVar postBs _ _ ->
    let resId = nameId resIdName
        directCand = if isMan then IM.singleton resId dig else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
     in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits stms $ \blkSz aliasedOuts env' ->
          let needMan = isMan && not (IS.member resId aliasedOuts)
           in when (needMan || not (null postBs)) $
                copyMTabCUDAWithPostCoop @stA blkSz resId dig (nameId sVar) needMan (nameId ixVar) postBs env' nElems
  ClusterRunSTMulti _ callD (STMultiCall _ stms stOuts) _ inits _ ->
    let stPlan = analyzeSTMTabPlan stms (stMultiDirectOutMap callD stOuts)
     in launchSTBlockCUDAWithPlan stPlan runner envSpec cfg extraBaseOff inits stms $ \blkSz aliasedOuts env' ->
          copySTMultiOutsCUDACoop aliasedOuts blkSz callD stOuts env'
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
                  HNodeArgs VoidS specs ->
                  baseM (StagedCUDAArgs VoidS specs, Int)
                stageArgsCUDA _ off HNNil = pure (SCNil, off)
                stageArgsCUDA argIdx off (HNCons (argN :: RawNode VoidS sh b) rest) =
                  case IM.lookup argIdx argProls of
                    Just (SomeKernelArgPrologue pSh pVar (pExpr :: RawExpr kapL pA) targetOutIdx _)
                      | Just Refl <- eqT @pA @b,
                        Just targetRef <- IM.lookup targetOutIdx outRefMap -> do
                          let nEl = sixEvalSize dEnv pSh
                              pVarId = nameId pVar
                          launchWithEnv runner envSpec (mkLaunch1D (cudaBlockSize cfg) nEl) $ \(env :: LowerEnv cudaM e) ->
                            withJanusType @b @e $ do
                              let outP = resolveBufRef @b env targetRef
                              (tid0, stride) <- globalThreadId1D
                              let nE = fromIntegral nEl :: e Int64
                                  iters = (nE + stride - 1) `quotient` stride
                              rangeM 0 iters $ \k -> do
                                let i = tid0 + k * stride
                                whenM_ (i `lt` nE) $ do
                                  val <- evalExprE (env {leIxVars = IM.insert pVarId i (leIxVars env)}) pExpr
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
  ClusterIterate _ _ _ _ st diag _ stepBody _ _ mPreCP mLoopCP _ ->
    let (blkSz, lcfgCoop, mBoundsCoop) = coopLaunchConfigFor runner cfg
        isB0 = clusterIterateIsBlock0CUDA cfg dEnv blkSz st diag stepBody mPreCP mLoopCP
        launchIter =
          if isB0
            then crmLaunchSingleBlock runner (mkLaunch2D 1 1 blkSz 1) mBoundsCoop
            else crmLaunchCooperative runner lcfgCoop mBoundsCoop
     in launchIter $ \inArr scratchP outArr -> do
          env <- buildCUDAEnv envSpec inArr scratchP outArr
          let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
          execClusterGridCUDA (crmKind runner) cfg dEnv blkSz coopReduceBuf 0 extraBaseOff cl env
  where
    initRef :: forall ssL cudaM e. (CmdCUDA cudaM e) => LowerEnv cudaM e -> SomeSeqScanOp ssL -> cudaM (SomeCUDAScanRef cudaM e)
    initRef env = \case
      SomeSeqScan _ _ _ _ _ (initE :: RawExpr ssL scA) _ _ _ _ ->
        withJanusType @scA @e $ do
          v0 <- evalExprE env initE
          SomeCUDAScanRef <$> newRef v0
      SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr ssL scA) ->
        case lowerMonoidSpec mon of
          LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
            withJanusType @scAcc @e $ do
              v0 <- emptyM dEnv
              SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0

    execSeqStepsCUDA :: forall ssL cudaM e. (CmdCUDA cudaM e) => e Int64 -> LowerEnv cudaM e -> IM.IntMap (SomeCUDAScanRef cudaM e) -> [(Int, SeqScanStep ssL)] -> cudaM (LowerEnv cudaM e)
    execSeqStepsCUDA _ curEnv _ [] = pure curEnv
    execSeqStepsCUDA i curEnv refMap ((idx, st) : rest) = case st of
      SeqStepBind b -> do
        env' <- evalClusterBindings curEnv i [b]
        execSeqStepsCUDA i env' refMap rest
      SeqStepScan op -> do
        env' <- stepScansCUDA i curEnv [(op, refMap IM.! idx)]
        execSeqStepsCUDA i env' refMap rest

    stepScansCUDA :: forall ssL cudaM e. (CmdCUDA cudaM e) => e Int64 -> LowerEnv cudaM e -> [(SomeSeqScanOp ssL, SomeCUDAScanRef cudaM e)] -> cudaM (LowerEnv cudaM e)
    stepScansCUDA _ curEnv [] = pure curEnv
    stepScansCUDA i curEnv ((op, ref) : rest) = case (op, ref) of
      (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref cudaM e b)) ->
        case eqT @scA @b of
          Just Refl ->
            withJanusType @b @e $ do
              c <- readRef r
              x <- evalExprE curEnv inE
              let stepEnv =
                    curEnv
                      { leScalarVars =
                          IM.insert (nameId cVar) (SomeExp c) (IM.insert (nameId xVar) (SomeExp x) (leScalarVars curEnv))
                      }
              nxt <- evalExprE stepEnv stepE
              writeRef r nxt
              when isMan $ writeDigestElemE @b curEnv dig nxt i
              stepScansCUDA i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp nxt) (leScalarVars curEnv)}) rest
          Nothing -> error "launchClusterCUDA: scan ref type mismatch"
      (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref cudaM e scAcc)) ->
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
                stepScansCUDA i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp fin) (leScalarVars curEnv)}) rest
          Nothing -> error "launchClusterCUDA: assoc scan monoid/type mismatch"
      _ -> error "launchClusterCUDA: mismatched scan ref"

data StagedCUDAArgs (n :: S) (specs :: [(IxKind, K.Type)]) where
  SCNil :: StagedCUDAArgs n '[]
  SCCons :: (TensorScalar a) => !(RawNode n sh a) -> !(Maybe CUDABufRef) -> !(StagedCUDAArgs n rest) -> StagedCUDAArgs n ('(sh, a) ': rest)

gatherStagedHViewsCUDA ::
  forall n specs m e.
  (CmdCUDA m e) =>
  LowerEnv m e ->
  StagedCUDAArgs n specs ->
  HViews e specs
gatherStagedHViewsCUDA _ SCNil = HVNil
gatherStagedHViewsCUDA env (SCCons (argN :: RawNode n sh a) mRef rest) =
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
copyMTabCUDAWithPostGrid ::
  forall a l m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
  LowerEnv m e ->
  Int ->
  m ()
copyMTabCUDAWithPostGrid resId dig sVar isMan ixVar postBs env nElems =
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
    gridStride1D nElems $ \i -> do
      v <- JM.peekElemOff srcPtr i
      writeOut v i
      fPost (StrictFrame i v)

copyMTabCUDAWithPostCoop ::
  forall a l m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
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
  forall n l sr i a baseM kM kE.
  (Monad baseM, CmdCUDA kM kE, TensorSemiring sr a) =>
  CUDARunnerM baseM kM kE ->
  CUDAEnvSpec ->
  CUDACompileConfig ->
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
        Just (SomeLeafPrologue _ lv expr _) ->
          evalExprE (env {leIxVars = IM.insert (nameId lv) idx (leIxVars env)}) expr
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
              findInPlacePostBuf :: [SomeClusterBinding l] -> Maybe CUDABufRef
              findInPlacePostBuf [] = Nothing
              findInPlacePostBuf [SomeClusterBinding pDig _ pMan _ _ (_ :: RawExpr l pT)]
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

peelInputNameCUDA :: RawNode n j b -> Maybe Text.Text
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
    go seen ((idx, (SomeRawNode (n :: RawNode VoidS sh b), dig)) : rest) = do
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
          if blkSz < 4 || nElems <= 1 || (nElems <= 8 && not (monoidSupportsWarpShfl (Proxy @acc)))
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
                              accVal <- cudaWarpBlockScanAccWithBlk @acc blkSz0 emptyM combineM pCap tid inVal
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
                            accVal <- cudaWarpBlockScanAccWithBlk @acc blkSz0 emptyM combineM pCap tid inVal
                            whenM_ active $ JM.pokeElemOff dstP accVal gIdx
                            whenM_ (tid `eq` lastTid) $ JM.pokeElemOff totP accVal chunk
                        syncGrid
                        -- Phase 2: recursive scan of chunk totals
                        execAssocScanAccGridCUDA @acc blkSz0 emptyM combineM nChunks totOff prefOff subScratchOff env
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
               in if blkSz < 4 || nElems <= 1 || (nElems <= 8 && not (monoidSupportsWarpShfl (Proxy @scanAcc)))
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
                                    accVal <- cudaWarpBlockScanAccWithBlk @scanAcc blkSz0 (emptyM dEnv) combFn pCap tid inVal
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
                                accVal <- cudaWarpBlockScanAccWithBlk @scanAcc blkSz0 (emptyM dEnv) combFn pCap tid inVal
                                whenM_ active $ JM.pokeElemOff bufOut accVal gIdx
                                whenM_ (tid `eq` lastTid) $ JM.pokeElemOff totP accVal chunk
                            syncGrid
                            -- Phase 2: recursive scan of chunk totals
                            execAssocScanAccGridCUDA @scanAcc blkSz0 (emptyM dEnv) combFn nChunks totOff prefOff subScratchOff env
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

data ContractRedMode
  = CRedSerial
  | CRedBlockPerOut
  | CRedWarpPerOut
  deriving (Eq, Show)

-- | Decide the parallel reduction strategy for a single contraction or
-- per-output reduction step with @nOut@ outputs and @totalK@ reduction steps
-- inside a cooperative CUDA kernel with block size @blkSz@.
contractStepRedModeCUDA ::
  forall a.
  (TensorScalar a) =>
  Int -> -- blkSz
  Bool -> -- isB0
  Proxy a ->
  Int -> -- nOut
  Int -> -- totalK
  ContractRedMode
contractStepRedModeCUDA blkSz isB0 pA nOut totalK
  | blkSz < 32 || blkSz `mod` 32 /= 0 || not (monoidSupportsWarpShfl pA) || totalK < 32 || nOut <= 0 =
      CRedSerial
  | nOut == 1 = CRedBlockPerOut
  | not isB0 && nOut <= 32 && totalK >= 64 = CRedBlockPerOut
  | isB0 && nOut <= 256 = CRedWarpPerOut
  | not isB0 && (nOut <= 256 || (nOut <= 1024 && totalK >= 128)) = CRedWarpPerOut
  | otherwise = CRedSerial

-- | True when a contraction tree has at least one tall-skinny reduction step
-- that benefits from multi-SM CTA-per-output or grid-wide warp-per-output
-- execution (so it should NOT be pinned to Block 0).
contractTreeWantsMultiBlockCUDA ::
  forall n i a.
  (TensorScalar a) =>
  Int -> -- blkSz
  Proxy a ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  Bool
contractTreeWantsMultiBlockCUDA blkSz pA hg spec rootTree
  | blkSz < 32 || blkSz `mod` 32 /= 0 || not (monoidSupportsWarpShfl pA) = False
  | otherwise =
      let opArr = IM.fromList (zip [0 ..] (csOperands spec))
          verts = hgVerts hg
          (_, waves) = planContractWavefront False hg rootTree
          stepWantsMB = \case
            CWaveLeaf _ _ _ eid survLs ->
              case IM.lookup eid opArr of
                Just (ContractOperand _ rawLs) ->
                  let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                      contracted = nub [v | v <- rawLs, v `notElem` survLs]
                      totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                   in nOut >= 2 && totalC >= 64 && nOut * totalC >= 1024
                Nothing -> False
            CWaveBinary _ _ _ meta _ _ ->
              let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
                  totalK = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
               in nOut >= 2 && totalK >= 64 && nOut * totalK >= 1024
       in any (any stepWantsMB) waves

-- | True when a 'ClusterContract' executes strictly within Block 0.
contractTreeIsBlock0CUDA ::
  forall n i a.
  (TensorScalar a) =>
  Int ->
  Proxy a ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  Bool
contractTreeIsBlock0CUDA blkSz pA hg spec rootTree =
  contractTreeMaxElems hg spec rootTree <= blkSz
    && not (contractTreeWantsMultiBlockCUDA blkSz pA hg spec rootTree)

-- | True when a binary contraction step inside a cooperative grid kernel
-- qualifies for 2D SMEM + register-tiled GEMM ('execCoopTiledGemmGridCUDA').
canUseCoopTiledGemmCUDA :: Int -> Bool -> Int -> Hypergraph -> BinaryStepMeta -> Bool
canUseCoopTiledGemmCUDA blkSz isB0 elemBytes hg meta =
  blkSz == 256
    && not isB0
    && elemBytes <= 16
    && length (bsM meta) == 1
    && length (bsN meta) == 1
    && length (bsK meta) == 1
    && length (bsBatch meta) <= 1
    && let verts = hgVerts hg
           szOf vs = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 vs
           bDim = szOf (bsBatch meta)
           mDim = szOf (bsM meta)
           nDim = szOf (bsN meta)
           kDim = szOf (bsK meta)
        in mDim >= 16 && nDim >= 16 && kDim >= 16 && bDim * mDim * nDim * kDim >= 131072

-- | Grid-stride 2D register+SMEM tiled semiring GEMM inside a cooperative
-- mega-kernel ('execContractTreeGridCUDA'). Uses 16x16 threads (blkSz=256):
--   * elemBytes <= 4 (Float/Int32): 64x64x16 CTA tile (4x4 regs, 8.5 KiB SMEM)
--   * elemBytes <= 8 (Double/Int64/Complex Float): 64x64x8 (4x4 regs, 8.8 KiB SMEM)
--   * elemBytes <= 16 (Complex Double): 32x32x8 (2x2 regs, 8.8 KiB SMEM)
{-# INLINABLE execCoopTiledGemmGridCUDA #-}
execCoopTiledGemmGridCUDA ::
  forall sr a m e.
  (CmdCUDA m e, TensorScalar a, TensorSemiring sr a) =>
  Proxy sr ->
  Hypergraph ->
  BinaryStepMeta ->
  (e Int64 -> m (e a)) ->
  (e Int64 -> m (e a)) ->
  (e Int64 -> e a -> m ()) ->
  m ()
execCoopTiledGemmGridCUDA pSR hg meta rdL rdR wrO =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let verts = hgVerts hg
          szOf vs = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 vs
          bDim = szOf (bsBatch meta)
          mDim = szOf (bsM meta)
          nDim = szOf (bsN meta)
          kDim = szOf (bsK meta)
          lhsS = axisStrides verts (bsLhsLabels meta)
          rhsS = axisStrides verts (bsRhsLabels meta)
          outS = axisStrides verts (bsOutLabels meta)
          getS sm = \case
            (v : _) -> fromIntegral (IM.findWithDefault 0 v sm) :: e Int64
            [] -> 0 :: e Int64
          lSB = getS lhsS (bsBatch meta)
          lSM = getS lhsS (bsM meta)
          lSK = getS lhsS (bsK meta)
          rSB = getS rhsS (bsBatch meta)
          rSK = getS rhsS (bsK meta)
          rSN = getS rhsS (bsN meta)
          oSB = getS outS (bsBatch meta)
          oSM = getS outS (bsM meta)
          oSN = getS outS (bsN meta)
          elemB = sizeOf (undefined :: a)
          smallOut = bDim * mDim * nDim <= 65536
          medOut = bDim * mDim * nDim >= 65536 && mDim >= 64
          (tm, tn, bk)
            | smallOut && medOut && elemB <= 4 = (4 :: Int, 2 :: Int, 16 :: Int)
            | smallOut && medOut && elemB <= 8 = (4 :: Int, 2 :: Int, 8 :: Int)
            | smallOut && elemB <= 4 = (2 :: Int, 2 :: Int, 16 :: Int)
            | smallOut = (2 :: Int, 2 :: Int, 8 :: Int)
            | elemB <= 4 = (4 :: Int, 4 :: Int, 16 :: Int)
            | elemB <= 8 = (4 :: Int, 4 :: Int, 8 :: Int)
            | otherwise = (2 :: Int, 2 :: Int, 8 :: Int)
          bm = 16 * tm
          bn = 16 * tn
          sAStride = bk + 1
          sBStride = bn + 1
          sAElems = bm * sAStride
          sBElems = bk * sBStride
          aLoads = (bm * bk) `div` 256
          bLoads = (bk * bn) `div` 256
          nTM = (mDim + bm - 1) `div` bm
          nTN = (nDim + bn - 1) `div` bn
          totalTiles = bDim * nTM * nTN
          nKTiles = (kDim + bk - 1) `div` bk
          z0 = semiringZero pSR (Proxy @a)
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          gDim = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
          tx = tid `remainder` 16
          ty = tid `quotient` 16
          tIters = (fromIntegral totalTiles + gDim - 1) `quotient` gDim
          mE = fromIntegral mDim :: e Int64
          nE = fromIntegral nDim :: e Int64
          kE = fromIntegral kDim :: e Int64
      case (someNatVal (fromIntegral sAElems), someNatVal (fromIntegral sBElems)) of
        (SomeNat pSA, SomeNat pSB) ->
          withSharedArray pSA $ \(sA :: e (Ptr a)) ->
            withSharedArray pSB $ \(sB :: e (Ptr a)) ->
              rangeM 0 tIters $ \tStep -> do
                let tileIdx = bid + tStep * gDim
                whenM_ (tileIdx `lt` fromIntegral totalTiles) $ do
                  let tilesPerB = fromIntegral (nTM * nTN) :: e Int64
                      bIdx = if bDim <= 1 then 0 else tileIdx `quotient` tilesPerB
                      inB = if bDim <= 1 then tileIdx else tileIdx `remainder` tilesPerB
                      tileM = inB `quotient` fromIntegral nTN
                      tileN = inB `remainder` fromIntegral nTN
                      mBase = tileM * fromIntegral bm
                      nBase = tileN * fromIntegral bn
                      lBOff = bIdx * lSB
                      rBOff = bIdx * rSB
                      oBOff = bIdx * oSB
                  accRefs <- sequence [sequence [newRef z0 | _ <- [0 .. tn - 1]] | _ <- [0 .. tm - 1]]
                  rangeM 0 (fromIntegral nKTiles) $ \kt -> do
                    let k0 = kt * fromIntegral bk
                    forM_ [0 .. aLoads - 1] $ \u -> do
                      let lin = tid + fromIntegral (u * 256)
                          aR = lin `quotient` fromIntegral bk
                          aC = lin `remainder` fromIntegral bk
                          gM = mBase + aR
                          gK = k0 + aC
                      vRef <- newRef z0
                      whenM_ ((gM `lt` mE) `land` (gK `lt` kE)) $
                        rdL (lBOff + gM * lSM + gK * lSK) >>= writeRef vRef
                      v <- readRef vRef
                      JM.pokeElemOff sA v (aR * fromIntegral sAStride + aC)
                    forM_ [0 .. bLoads - 1] $ \u -> do
                      let lin = tid + fromIntegral (u * 256)
                          bR = lin `quotient` fromIntegral bn
                          bC = lin `remainder` fromIntegral bn
                          gK = k0 + bR
                          gN = nBase + bC
                      vRef <- newRef z0
                      whenM_ ((gK `lt` kE) `land` (gN `lt` nE)) $
                        rdR (rBOff + gK * rSK + gN * rSN) >>= writeRef vRef
                      v <- readRef vRef
                      JM.pokeElemOff sB v (bR * fromIntegral sBStride + bC)
                    syncBlock
                    rangeM 0 (fromIntegral bk) $ \kk -> do
                      aVals <- mapM (\r -> JM.peekElemOff sA ((ty * fromIntegral tm + fromIntegral r) * fromIntegral sAStride + kk)) [0 .. tm - 1]
                      bVals <- mapM (\c -> JM.peekElemOff sB (kk * fromIntegral sBStride + (tx * fromIntegral tn + fromIntegral c))) [0 .. tn - 1]
                      forM_ (zip aVals accRefs) $ \(aV, rowRefs) ->
                        forM_ (zip bVals rowRefs) $ \(bV, cRef) -> do
                          cur <- readRef cRef
                          writeRef cRef (semiringFMA pSR cur aV bV)
                    syncBlock
                  forM_ (zip [0 .. tm - 1] accRefs) $ \(r, rowRefs) -> do
                    let gM = mBase + ty * fromIntegral tm + fromIntegral r
                    forM_ (zip [0 .. tn - 1] rowRefs) $ \(c, cRef) -> do
                      let gN = nBase + tx * fromIntegral tn + fromIntegral c
                      whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) $
                        readRef cRef >>= wrO (oBOff + gM * oSM + gN * oSN)

-- | True when the root step of a contraction tree uses parallel reduction
-- (CTA-per-output, warp-per-output, or 2D cooperative tiled GEMM), so output
-- element @o@ is NOT mapped 1-to-1 with @tid == o@.
contractTreeRootUsesParRedCUDA ::
  forall n i a.
  (TensorScalar a) =>
  Int ->
  Proxy a ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  Bool
contractTreeRootUsesParRedCUDA blkSz pA hg spec rootTree =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      verts = hgVerts hg
      isB0 = contractTreeIsBlock0CUDA blkSz pA hg spec rootTree
      canChainCUDA nOut totalK =
        contractStepRedModeCUDA blkSz isB0 pA nOut totalK == CRedSerial
          && not (blkSz == 256 && not isB0 && sizeOf (undefined :: a) <= 16 && totalK >= 16 && nOut >= 256 && nOut * totalK >= 131072)
      (_, waves) = planContractWavefrontWith canChainCUDA hg rootTree
      stepUsesPar = \case
        CWaveLeaf _ _ isRoot eid survLs
          | isRoot ->
              case IM.lookup eid opArr of
                Just (ContractOperand _ rawLs) ->
                  let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                      contracted = nub [v | v <- rawLs, v `notElem` survLs]
                      totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                   in contractStepRedModeCUDA blkSz isB0 pA nOut totalC /= CRedSerial
                Nothing -> False
          | otherwise -> False
        CWaveBinary _ _ isRoot meta _ _
          | isRoot ->
              let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
                  totalK = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
               in contractStepRedModeCUDA blkSz isB0 pA nOut totalK /= CRedSerial
                    || canUseCoopTiledGemmCUDA blkSz isB0 (sizeOf (undefined :: a)) hg meta
          | otherwise -> False
   in any (any stepUsesPar) waves

-- | Cooperative grid-wide (or single-CTA @blockIdx.x == 0@ when all
-- intermediates and outputs fit within @blkSz@ and no tall-skinny step wants
-- multi-SM execution) execution of an arbitrary 'ContractionTree' using
-- minimum-barrier bottom-up wavefront scheduling and CTA-per-output /
-- warp-per-output parallel K-reductions for tall-skinny contractions.
{-# INLINABLE execContractTreeGridCUDA #-}
execContractTreeGridCUDA ::
  forall n sr i a m e.
  (CmdCUDA m e, TensorScalar a, TensorSemiring sr a) =>
  Int -> -- blkSz
  Proxy sr ->
  Hypergraph ->
  ContractSpec n i a ->
  ContractionTree ->
  IM.IntMap (SomeLeafPrologue a) ->
  (e Int64 -> e a -> m ()) ->
  Int -> -- extraBaseOff
  LowerEnv m e ->
  m ()
execContractTreeGridCUDA blkSz pSR hg spec rootTree prols writeRoot extraBaseOff env =
  let opArr = IM.fromList (zip [0 ..] (csOperands spec))
      verts = hgVerts hg
      isB0 = contractTreeIsBlock0CUDA blkSz (Proxy @a) hg spec rootTree
      canChainCUDA nOut totalK =
        contractStepRedModeCUDA blkSz isB0 (Proxy @a) nOut totalK == CRedSerial
          && not (blkSz == 256 && not isB0 && sizeOf (undefined :: a) <= 16 && totalK >= 16 && nOut >= 256 && nOut * totalK >= 131072)
      (scratchPlan, waves) = planContractWavefrontWith canChainCUDA hg rootTree
      slotRef stId = BufScratchOff (extraBaseOff + IM.findWithDefault 0 stId (cspOffsets scratchPlan))

      readLeaf :: Int -> e Int64 -> m (e a)
      readLeaf eid idx =
        case IM.lookup eid prols of
          Just (SomeLeafPrologue _ lv expr _) ->
            evalExprE (env {leIxVars = IM.insert (nameId lv) idx (leIxVars env)}) expr
          Nothing ->
            case IM.lookup eid opArr of
              Just (ContractOperand opN _) -> readNodeElemE env opN idx
              Nothing -> error ("execContractTreeGridCUDA: missing operand " <> show eid)

      readSrc :: ContractStepSrc -> e Int64 -> m (e a)
      readSrc = \case
        CStepOperand eid ->
          if IM.member eid prols
            then readLeaf eid
            else case IM.lookup eid opArr of
              Just (ContractOperand opNode _) -> readBufRefElemE @a env (bufRefOfNode (leAliases env) opNode)
              Nothing -> error ("execContractTreeGridCUDA: missing operand " <> show eid)
        CStepBuf stId _ -> readBufRefElemE @a env (slotRef stId)

      run1D :: Int -> (e Int64 -> m ()) -> m ()
      run1D nOut body
        | isB0 = do
            ti <- ask
            let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            if nOut == 1
              then whenM_ (tx `eq` 0) (body (0 :: e Int64))
              else whenM_ (tx `lt` fromIntegral nOut) (body tx)
        | otherwise = gridStride1D nOut body

      -- Execute a parallel K-reduction over @nOut@ outputs and @totalK@
      -- reduction indices using either CTA-per-output ('CRedBlockPerOut') or
      -- warp-per-output ('CRedWarpPerOut').
      runParKReduce ::
        ContractRedMode ->
        Int -> -- nOut
        Int -> -- totalK
        (e Int64 -> e Int64 -> e a -> m (e a)) -> -- stepAcc outIdx kIdx curAcc -> nextAcc
        (e Int64 -> e a -> m ()) -> -- writeOut outIdx finalVal
        m ()
      runParKReduce mode nOut totalK stepAcc wrO =
        withJanusType @a @e $ do
          ti <- ask
          let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
              nOutE = fromIntegral nOut :: e Int64
              totalKE = fromIntegral totalK :: e Int64
              zeroA = semiringZero pSR (Proxy @a)
              combA x y = pure (semiringAdd pSR x y)
          case mode of
            CRedBlockPerOut -> do
              let blkSzE = fromIntegral blkSz :: e Int64
                  kIters = (totalK + blkSz - 1) `div` blkSz
                  exactMult = totalK `mod` blkSz == 0
                  reduceOneOut outIdx = do
                    accRef <- newRef zeroA
                    if kIters == 1
                      then
                        if exactMult
                          then do
                            nxt <- stepAcc outIdx tx zeroA
                            writeRef accRef nxt
                          else whenM_ (tx `lt` totalKE) $ do
                            nxt <- stepAcc outIdx tx zeroA
                            writeRef accRef nxt
                      else rangeM 0 (fromIntegral kIters) $ \kStep -> do
                        let kIdx = tx + kStep * blkSzE
                        if exactMult
                          then do
                            cur <- readRef accRef
                            nxt <- stepAcc outIdx kIdx cur
                            writeRef accRef nxt
                          else whenM_ (kIdx `lt` totalKE) $ do
                            cur <- readRef accRef
                            nxt <- stepAcc outIdx kIdx cur
                            writeRef accRef nxt
                    localAcc <- readRef accRef
                    blkOut <- blockReduceValCUDA @a blkSz (pure zeroA) combA localAcc
                    whenM_ (tx `eq` 0) $ wrO outIdx blkOut
              if nOut == 1
                then
                  if isB0
                    then reduceOneOut (0 :: e Int64)
                    else whenM_ (bid `eq` 0) $ reduceOneOut (0 :: e Int64)
                else do
                  let oIters = (nOutE + gDimE - 1) `quotient` gDimE
                  rangeM 0 oIters $ \oStep -> do
                    let outIdx = bid + oStep * gDimE
                    whenM_ (outIdx `lt` nOutE) $ reduceOneOut outIdx
            CRedWarpPerOut -> do
              let lane = tx `remainder` 32
                  warpId = tx `quotient` 32
                  warpsPerBlk = blkSz `div` 32
                  kIters = (totalK + 31) `div` 32
                  exactMult = totalK `mod` 32 == 0
                  reduceOneOut outIdx = do
                    accRef <- newRef zeroA
                    if kIters == 1
                      then
                        if exactMult
                          then do
                            nxt <- stepAcc outIdx lane zeroA
                            writeRef accRef nxt
                          else whenM_ (lane `lt` totalKE) $ do
                            nxt <- stepAcc outIdx lane zeroA
                            writeRef accRef nxt
                      else rangeM 0 (fromIntegral kIters) $ \kStep -> do
                        let kIdx = lane + kStep * 32
                        if exactMult
                          then do
                            cur <- readRef accRef
                            nxt <- stepAcc outIdx kIdx cur
                            writeRef accRef nxt
                          else whenM_ (kIdx `lt` totalKE) $ do
                            cur <- readRef accRef
                            nxt <- stepAcc outIdx kIdx cur
                            writeRef accRef nxt
                    localAcc <- readRef accRef
                    (_, wOut) <- cudaWarpReduceVal @a combA localAcc
                    whenM_ (lane `eq` 0) $ wrO outIdx wOut
              if isB0
                then do
                  let wIters = (nOut + warpsPerBlk - 1) `div` warpsPerBlk
                  if wIters == 1
                    then whenM_ (warpId `lt` nOutE) $ reduceOneOut warpId
                    else rangeM 0 (fromIntegral wIters) $ \wStep -> do
                      let outIdx = warpId + wStep * fromIntegral warpsPerBlk
                      whenM_ (outIdx `lt` nOutE) $ reduceOneOut outIdx
                else do
                  let totalWarps = gDimE * fromIntegral warpsPerBlk
                      wGlob = bid * fromIntegral warpsPerBlk + warpId
                      wIters = (nOutE + totalWarps - 1) `quotient` totalWarps
                  rangeM 0 wIters $ \wStep -> do
                    let outIdx = wGlob + wStep * totalWarps
                    whenM_ (outIdx `lt` nOutE) $ reduceOneOut outIdx
            CRedSerial -> pure ()

      runStep :: ContractWaveStep -> m ()
      runStep = \case
        CWaveLeaf stId _ isRoot eid survLs ->
          case IM.lookup eid opArr of
            Nothing -> error ("execContractTreeGridCUDA: missing operand " <> show eid)
            Just (ContractOperand _ rawLs) ->
              withJanusType @a @e $ do
                let dstRef = slotRef stId
                    dstP = resolveBufRef @a env dstRef
                    nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                    rawStrides = axisStrides verts rawLs
                    outStrides = axisStrides verts survLs
                    contracted = nub [v | v <- rawLs, v `notElem` survLs]
                    cStrides = axisStrides verts contracted
                    totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                    baseSrcOf outIdx =
                      foldr
                        ( \v acc ->
                            let d = IM.findWithDefault 1 v verts
                                oS = fromIntegral (IM.findWithDefault 1 v outStrides) :: e Int64
                                rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                             in acc + ((outIdx `quotient` oS) `remainder` fromIntegral d) * rS
                        )
                        (0 :: e Int64)
                        survLs
                    cOffOf cIdx =
                      foldr
                        ( \v acc ->
                            let d = IM.findWithDefault 1 v verts
                                cS = fromIntegral (IM.findWithDefault 1 v cStrides) :: e Int64
                                rS = fromIntegral (IM.findWithDefault 0 v rawStrides) :: e Int64
                             in acc + ((cIdx `quotient` cS) `remainder` fromIntegral d) * rS
                        )
                        (0 :: e Int64)
                        contracted
                    wrLeaf outIdx val =
                      if isRoot
                        then writeRoot outIdx val
                        else JM.pokeElemOff dstP val outIdx
                    mode =
                      if null contracted
                        then CRedSerial
                        else contractStepRedModeCUDA blkSz isB0 (Proxy @a) nOut totalC
                case mode of
                  CRedSerial ->
                    run1D nOut $ \outIdx -> do
                      let baseSrc = baseSrcOf outIdx
                      val <-
                        if null contracted
                          then readLeaf eid baseSrc
                          else do
                            accRef <- newRef (semiringZero pSR (Proxy @a))
                            rangeM 0 (fromIntegral totalC) $ \cIdx -> do
                              v <- readLeaf eid (baseSrc + cOffOf cIdx)
                              cur <- readRef accRef
                              writeRef accRef (semiringAdd pSR cur v)
                            readRef accRef
                      wrLeaf outIdx val
                  parMode ->
                    runParKReduce
                      parMode
                      nOut
                      totalC
                      ( \outIdx cIdx cur -> do
                          v <- readLeaf eid (baseSrcOf outIdx + cOffOf cIdx)
                          pure (semiringAdd pSR cur v)
                      )
                      wrLeaf
        CWaveBinary stId _ isRoot meta lSrc rSrc -> do
          let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
              kLabels = bsK meta
              totalK = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 kLabels
              dstRef = slotRef stId
              rdL = readSrc lSrc
              rdR = readSrc rSrc
              wrO =
                if isRoot
                  then writeRoot
                  else \oIdx val -> withJanusType @a @e (JM.pokeElemOff (resolveBufRef @a env dstRef) val oIdx)
              mode =
                if null kLabels
                  then CRedSerial
                  else contractStepRedModeCUDA blkSz isB0 (Proxy @a) nOut totalK
          case mode of
            CRedSerial
              | canUseCoopTiledGemmCUDA blkSz isB0 (sizeOf (undefined :: a)) hg meta ->
                  execCoopTiledGemmGridCUDA pSR hg meta rdL rdR wrO
              | otherwise ->
                  run1D nOut $ \idx ->
                    lowerBinaryContractWithFns pSR verts meta rdL rdR wrO idx (idx + 1)
            parMode ->
              let outLabels = bsOutLabels meta
                  lhsStrideMap = axisStrides verts (bsLhsLabels meta)
                  rhsStrideMap = axisStrides verts (bsRhsLabels meta)
                  outDimList = [(v, IM.findWithDefault 1 v verts) | v <- outLabels]
                  kDimList = [(v, IM.findWithDefault 1 v verts) | v <- kLabels]
                  outStrides = axisStrides verts outLabels
                  kStrides = axisStrides verts kLabels
                  decomposeOut flatIdx =
                    foldr
                      ( \(v, d) (lAcc, rAcc) ->
                          let oS = fromIntegral (IM.findWithDefault 1 v outStrides) :: e Int64
                              coord = (flatIdx `quotient` oS) `remainder` fromIntegral d
                              lS = fromIntegral (IM.findWithDefault 0 v lhsStrideMap) :: e Int64
                              rS = fromIntegral (IM.findWithDefault 0 v rhsStrideMap) :: e Int64
                           in (lAcc + coord * lS, rAcc + coord * rS)
                      )
                      (0 :: e Int64, 0 :: e Int64)
                      outDimList
                  decomposeK flatK =
                    foldr
                      ( \(v, d) (lAcc, rAcc) ->
                          let kS = fromIntegral (IM.findWithDefault 1 v kStrides) :: e Int64
                              coord = (flatK `quotient` kS) `remainder` fromIntegral d
                              lS = fromIntegral (IM.findWithDefault 0 v lhsStrideMap) :: e Int64
                              rS = fromIntegral (IM.findWithDefault 0 v rhsStrideMap) :: e Int64
                           in (lAcc + coord * lS, rAcc + coord * rS)
                      )
                      (0 :: e Int64, 0 :: e Int64)
                      kDimList
               in runParKReduce
                    parMode
                    nOut
                    totalK
                    ( \outIdx kIdx cur -> do
                        let (lBase, rBase) = decomposeOut outIdx
                            (lK, rK) = decomposeK kIdx
                        va <- rdL (lBase + lK)
                        vb <- rdR (rBase + rK)
                        pure (semiringFMA pSR cur va vb)
                    )
                    wrO

      goWaves :: [([ContractWaveStep])] -> m ()
      goWaves [] = pure ()
      goWaves [w] = mapM_ runStep w
      goWaves (w : ws) = do
        mapM_ runStep w
        if isB0 then syncBlock else syncGrid
        goWaves ws
   in if isB0
        then do
          ti <- ask
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          whenM_ (bid `eq` 0) (goWaves waves)
        else goWaves waves

-- | Cooperative grid-wide execution of 'AccumStmt' list after zero-fill + syncGrid.
-- Unwraps unit-sized outer 'AccumParFor' loops (e.g. scalar reverse-AD root
-- pullbacks) and collapses nested 'AccumParFor' loops into a single 1D
-- 'gridStride1D' sweep so 2D/batched scatter-adds saturate the entire GPU.
{-# INLINABLE execAccumStmtsGridCUDA #-}
-- | Hoist loop-invariant 'EReduce' expressions out of consecutive serial
-- 'AccumWrite' statements in 'execAccumStmtsGridCUDA' (so reverse-AD gradients
-- accumulated into small parameter tensors execute all large reductions across
-- the full GPU grid rather than serially on thread 0).
hoistAccumWritesInvariantReduces ::
  forall n i a.
  (TensorScalar a) =>
  DimEnv ->
  [AccumStmt n i a] ->
  ([HoistedReduce], [AccumStmt n i a])
hoistAccumWritesInvariantReduces dEnv writes =
  let elemB = sizeOf (undefined :: a)
      synBs =
        [ SomeClusterBinding (rawExprDigest valE) (unsafeNameInScope (-210000 - idx)) False 1 elemB valE
        | (idx, AccumWrite _ valE) <- zip [0 :: Int ..] writes
        ]
      (hReds, synBs') = hoistBindingsInvariantReduces dEnv (-1) 1 synBs
      replaceWrite :: AccumStmt n i a -> SomeClusterBinding n -> AccumStmt n i a
      replaceWrite (AccumWrite ix _) (SomeClusterBinding _ _ _ _ _ (valE' :: RawExpr n b)) =
        case eqT @a @b of
          Just Refl -> AccumWrite ix valE'
          Nothing -> error "hoistAccumWritesInvariantReduces: type mismatch"
      replaceWrite st _ = st
   in (hReds, zipWith replaceWrite writes synBs')

data PeeledAccumBody i a where
  PeeledAccumBody :: ![(Int, Int)] -> !Int -> ![AccumStmt l i a] -> PeeledAccumBody i a

execAccumStmtsGridCUDA ::
  forall n i a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int -> -- slotBytes (coopReduceSlotBytes cfg)
  Int -> -- blkSz
  e (Ptr Word8) -> -- coopReduceBuf
  DimEnv ->
  MonoidSpec a ->
  CUDABufRef ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
  m ()
execAccumStmtsGridCUDA slotBytes blkSz coopReduceBuf dEnv mon outRef = go
  where
    -- Peel nested single-statement AccumParFor chains into a flat list of
    -- (varId, dimSize) dimensions plus the inner body.
    peelPar :: forall m1. [(Int, Int)] -> Int -> [AccumStmt m1 i a] -> PeeledAccumBody i a
    peelPar acc prod [AccumParFor sh v body] =
      let dimN = sixEvalSize dEnv sh
          vId = binderId v
       in if dimN <= 0
            then PeeledAccumBody acc 0 ([] :: [AccumStmt VoidS i a])
            else
              if dimN == 1
                then peelPar ((vId, 1) : acc) prod body
                else
                  if prod <= (maxBound `div` max 1 dimN)
                    then peelPar ((vId, dimN) : acc) (prod * dimN) body
                    else PeeledAccumBody acc prod [AccumParFor sh v body]
    peelPar acc prod body = PeeledAccumBody acc prod body

    bindFlatDims :: [(Int, Int)] -> e Int64 -> LowerEnv m e -> LowerEnv m e
    bindFlatDims [] _ eAcc = eAcc
    bindFlatDims ((v, dimN) : rest) remIdx eAcc
      | dimN == 1 = bindFlatDims rest remIdx (eAcc {leIxVars = IM.insert v (0 :: e Int64) (leIxVars eAcc)})
      | null rest = eAcc {leIxVars = IM.insert v remIdx (leIxVars eAcc)}
      | otherwise =
          let dn = fromIntegral dimN :: e Int64
              coord = remIdx `remainder` dn
              nextRem = remIdx `quotient` dn
           in bindFlatDims rest nextRem (eAcc {leIxVars = IM.insert v coord (leIxVars eAcc)})

    go :: forall m1. LowerEnv m e -> [AccumStmt m1 i a] -> m ()
    go _ [] = pure ()
    go env stms@(s : rest) = do
      case s of
        AccumParFor sh v body -> do
          let nSrc = sixEvalSize dEnv sh
              vId = binderId v
          if nSrc <= 0
            then pure ()
            else
              if nSrc == 1
                then go (env {leIxVars = IM.insert vId (0 :: e Int64) (leIxVars env)}) body
                else case peelPar [(vId, nSrc)] nSrc body of
                  PeeledAccumBody dimsRev totalN innerBody
                    | totalN <= 0 -> pure ()
                    | otherwise ->
                        gridStride1D totalN $ \flatIdx ->
                          let env' = bindFlatDims dimsRev flatIdx env
                           in execAccumBodyCUDA mon outRef env' innerBody
          unless (null rest) syncGrid
          go env rest
        AccumWhen c body -> do
          cond <- evalExprE env c
          whenM_ cond (go env body)
          unless (null rest) syncGrid
          go env rest
        AccumWrite {} -> do
          let (writes, restAfter) = span (\case AccumWrite {} -> True; _ -> False) stms
              (hReds, writes') = hoistAccumWritesInvariantReduces dEnv writes
              hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
          envH <-
            if null hReds
              then pure env
              else
                if hasGridHoist
                  then evalHoistedReducesGridCUDA slotBytes blkSz coopReduceBuf 0 0 hReds env
                  else evalHoistedReducesCUDA blkSz hReds env
          (tid0, _) <- globalThreadId1D
          whenM_ (tid0 `eq` 0) $
            execAccumBodySerialCUDA mon outRef envH writes'
          unless (null restAfter) syncGrid
          go env restAfter

-- | Cooperative grid-wide (or single-CTA @blockIdx.x == 0@ when @isB0@)
-- execution of an 'NIterate' / 'ClusterIterate' loop entirely on the GPU using
-- ping-pong buffers in @extraBuf@.
{-# INLINABLE execIterateGridCUDA #-}
execIterateGridCUDA ::
  forall steps ctxSpecs st diag a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Bool -> -- isB0 (all pre/loop stages + state/diag fit inside CTA 0 -> syncBlock only!)
  SIx steps ->
  HNodeArgs VoidS ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode VoidS st a ->
  RawNode VoidS (IxSum st diag) a ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  LowerEnv m e ->
  Maybe (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Digest (SomeExp e) -> e (Ptr Word8) -> m ()) ->
  m ()
execIterateGridCUDA isB0 steps ctxs st diag initN stepBody outPtr extraBuf env mRunPre runLoop =
  let runBody =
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
                  syncIter = if isB0 then syncBlock else syncGrid
                  stride1D n body
                    | isB0 = do
                        ti <- ask
                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                        whenM_ (tx `lt` fromIntegral n) (body tx)
                    | otherwise = gridStride1D n body
              if nSteps <= 0
                then
                  stride1D stSize $ \i ->
                    JM.peekElemOff initPtr i >>= \v -> JM.pokeElemOff outPtr v i
                else do
                  let bufARaw = extraBuf
                      bufBRaw = ptrAdd extraBuf (fromIntegral bufBytes)
                      tBoxRaw = ptrAdd extraBuf (fromIntegral (2 * bufBytes))
                      subScratch = ptrAdd extraBuf (fromIntegral (2 * bufBytes + 64))
                      bufA = fromVoidPtr (toVoidPtr bufARaw) :: e (Ptr a)
                      tBox = fromVoidPtr (toVoidPtr tBoxRaw) :: e (Ptr Int64)
                      mStepScalarDigs = iterStepScalarDigestsByName iterStepInputName stepBody
                      bindCtxs :: Int -> HNodeArgs VoidS cs -> Map.Map Text.Text (e (Ptr Word8)) -> Map.Map Text.Text (e (Ptr Word8))
                      bindCtxs _ HNNil mp = mp
                      bindCtxs !k (HNCons (cn :: RawNode VoidS csh cb) rest) mp =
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
                             in stride1D (stSize + diagSize) $ \i ->
                                  JM.peekElemOff srcP i >>= \v -> JM.pokeElemOff dstP v i
                          _ -> pure ()
                  -- Fuse state copy (initN -> bufA) and state/step-invariant mRunPre
                  -- before a SINGLE barrier (mRunPre never reads bufA or tBox!).
                  stride1D stSize $ \i ->
                    JM.peekElemOff initPtr i >>= \v -> JM.pokeElemOff bufA v i
                  case mRunPre of
                    Just runPre ->
                      runPre subScratch (Map.insert iterStateInputName bufARaw baseInputs) Map.empty bufBRaw
                    Nothing -> pure ()
                  syncIter
                  curRef <- newRef bufARaw
                  nxtRef <- newRef bufBRaw
                  let stE = fromIntegral stSize :: e Int64
                      diagE = fromIntegral diagSize :: e Int64
                  rangeM 0 (fromIntegral nSteps) $ \t -> do
                    stepScalars <- case mStepScalarDigs of
                      Just digs ->
                        pure (Map.fromSet (\_ -> SomeExp t) digs)
                      Nothing -> do
                        if isB0
                          then do
                            ti <- ask
                            let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                            whenM_ (tx `eq` 0) $ JM.pokeElemOff tBox t (0 :: e Int64)
                          else do
                            (tid0, _) <- globalThreadId1D
                            whenM_ (tid0 `eq` 0) $ JM.pokeElemOff tBox t (0 :: e Int64)
                        syncIter
                        pure Map.empty
                    curRaw <- readRef curRef
                    nxtRaw <- readRef nxtRef
                    let stepInputs = Map.insert iterStateInputName curRaw baseInputs
                    runLoop subScratch stepInputs stepScalars nxtRaw
                    copyStepBodyIfInput stepInputs nxtRaw
                    syncIter
                    when (diagSize > 0) $ do
                      let nxtPtr = fromVoidPtr (toVoidPtr nxtRaw) :: e (Ptr a)
                          rowOff = stE + t * diagE
                      stride1D diagSize $ \k -> do
                        v <- JM.peekElemOff nxtPtr (stE + k)
                        JM.pokeElemOff outPtr v (rowOff + k)
                    writeRef curRef nxtRaw
                    writeRef nxtRef curRaw
                  finRaw <- readRef curRef
                  let finPtr = fromVoidPtr (toVoidPtr finRaw) :: e (Ptr a)
                  stride1D stSize $ \i ->
                    JM.peekElemOff finPtr i >>= \v -> JM.pokeElemOff outPtr v i
   in if isB0
        then do
          ti <- ask
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
          whenM_ (bid `eq` 0) runBody
        else runBody

contractTreeIsSingleGridStep :: ContractSpec n i a -> ContractionTree -> Bool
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

isMultiBlockSTPar :: DimEnv -> Int -> STMTabPlan -> IM.IntMap SomeSTInit -> [STStmt n] -> Bool
isMultiBlockSTPar dEnv blkSz stPlan inits stms =
  case matchMultiBlockSTParFor dEnv stPlan inits stms of
    Just (MultiBlockSTParMatch _ parN _ _) -> parN >= blkSz
    Nothing -> False

-- | Match a per-output 'EReduce' inside a cooperative-grid 'ClusterFor'
-- (when no loop-invariant reduction was hoisted) eligible for parallel
-- CTA-per-output or warp-per-output reduction lowering.
matchClusterForGridParRed ::
  forall l.
  DimEnv ->
  Int -> -- blkSz
  Int -> -- nElems
  [SomeClusterBinding l] ->
  Maybe (ContractRedMode, Bool, TopReduceMatch)
matchClusterForGridParRed dEnv blkSz nElems bindings
  | nElems < 2 || blkSz < 32 || blkSz `mod` 32 /= 0 = Nothing
  | otherwise =
      case matchTopReduce dEnv (const (layoutVecCapOf Nothing)) bindings of
        Just m@(TopReduceMatch preLets mon _ redDim _ _ _ _ _ _ _ _)
          | redDim >= 32,
            all (\(TopReduceLet _ rhs) -> not (exprHasLargeReduce dEnv 32 rhs)) preLets,
            LoweredMonoid pAcc _ _ _ _ <- lowerMonoidSpec mon,
            monoidSupportsWarpShfl pAcc ->
              let wantsMB = redDim >= 64 && nElems * redDim >= 1024
                  isB0 = nElems <= blkSz && not wantsMB
                  mode = contractStepRedModeCUDA blkSz isB0 pAcc nElems redDim
               in case mode of
                    CRedSerial -> Nothing
                    _ -> Just (mode, isB0, m)
        _ -> Nothing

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
  Int -> -- initSlotBase in [0..7]
  Int -> -- stepExtraOff
  FusedCluster ->
  LowerEnv m e ->
  m ()
execClusterGridCUDA kind cfg dEnv blkSz coopReduceBuf initSlotBase stepExtraOff cl env =
  case cl of
    ClusterFor _ cfSh nElems ixVar bindings cfPatches _ -> do
      let ixId = nameId ixVar
          writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
          !sNodes = collectBindingsScalarNodes writtenDigs bindings
          (hReds, bindings') = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixId) nElems bindings
          hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
          hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
      if hasGridHoist
        then do
          envPre <- preloadScalarNodes sNodes env
          let envIx0 = if nElems == 1 then envPre {leIxVars = IM.insert ixId 0 (leIxVars envPre)} else envPre
          if nElems == 1 && null cfPatches
            then
              evalHoistedReducesGridCUDALead0 (coopReduceSlotBytes cfg) blkSz coopReduceBuf initSlotBase 0 hReds envIx0 $ \envHoist -> do
                let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
                fBs (0 :: e Int64)
            else do
              envHoist <- evalHoistedReducesGridCUDA (coopReduceSlotBytes cfg) blkSz coopReduceBuf initSlotBase 0 hReds envIx0
              let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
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
                    envHoist <- evalHoistedReducesCUDA blkSz hReds (envPre {leIxVars = IM.insert ixId 0 (leIxVars envPre)})
                    whenM_ (tx `eq` 0) $ do
                      let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
                      fBs (0 :: e Int64)
                else
                  if nElems <= blkSz
                    then do
                      ti <- ask
                      let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                      whenM_ (bid `eq` 0) $ do
                        envPre <- preloadScalarNodes sNodes env
                        envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                        let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
                        gridStride1D nElems fBs
                    else do
                      envPre <- preloadScalarNodes sNodes env
                      envHoist <- evalHoistedReducesCUDA blkSz hReds envPre
                      let !fBs = compileClusterBindings envHoist (IM.singleton ixId id) IM.empty id bindings'
                      gridStride1D nElems fBs
            else (\defPar ->
                    case matchSymbolicKernel2D dEnv (\d -> layoutVecCapOf (digestLayoutInfo env d)) cfSh nElems ixId bindings of
                      Just sk | blkSz >= 32 -> do
                        envPre <- preloadScalarNodes sNodes env
                        execSymbolicKernel2DBlockCUDA dEnv blkSz ixId sk envPre
                      _ -> defPar
                 ) $ case matchClusterForGridParRed dEnv blkSz nElems bindings of
              Just (parMode, isB0, TopReduceMatch preLets mon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs _ _)
                | LoweredMonoid (_ :: Proxy redAcc) emptyM injectM combineM finalizeM <- lowerMonoidSpec mon ->
                    withJanusType @redA @e $
                      withJanusType @redAcc @e $ do
                        envPre <- preloadScalarNodes sNodes env
                        ti <- ask
                        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
                            bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                            gDimE = toIntegral (_cudaThreadInfoGridDimX ti) :: e Int64
                            nOutE = fromIntegral nElems :: e Int64
                            redDimE = fromIntegral redDim :: e Int64
                            (hRedScs, bodyLicm) = hoistExprInvariantScalars Set.empty redVar redDim body
                            !combFn = compileLoweredCombine dEnv mon combineM
                            evalOutPre outIdx = do
                              let envOut0 = envPre {leIxVars = IM.insert ixId outIdx (leIxVars envPre)}
                              envOut1 <-
                                foldM
                                  ( \acc (TopReduceLet vid (rhs :: RawExpr lL lb)) ->
                                      withJanusType @lb @e $ do
                                        v <- evalExprE acc rhs
                                        pure (acc {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars acc)})
                                  )
                                  envOut0
                                  preLets
                              evalHoistedLetsCPU hRedScs envOut1
                            finishOut envOut outIdx accVal = do
                              fin <- finalizeM dEnv accVal
                              when isMan $ writeDigestElemE @redA envOut dig fin outIdx
                              let envPost = envOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envOut)}
                              _ <- evalClusterBindings envPost outIdx postBs
                              pure ()
                        case parMode of
                          CRedBlockPerOut -> do
                            let blkSzE = fromIntegral blkSz :: e Int64
                                kIters = (redDim + blkSz - 1) `div` blkSz
                                exactMult = redDim `mod` blkSz == 0
                                oIters = (nOutE + gDimE - 1) `quotient` gDimE
                            rangeM 0 oIters $ \oStep -> do
                              let outIdx = bid + oStep * gDimE
                              whenM_ (outIdx `lt` nOutE) $ do
                                envOut <- evalOutPre outIdx
                                let !fBody = compileExpr1 envOut redVar bodyLicm
                                accRef <- emptyM dEnv >>= newRef
                                rangeM 0 (fromIntegral kIters) $ \kStep -> do
                                  let kIdx = tx + kStep * blkSzE
                                  if exactMult
                                    then do
                                      v <- fBody kIdx
                                      cur <- readRef accRef
                                      inj <- injectM dEnv v
                                      nxt <- combFn cur inj
                                      writeRef accRef nxt
                                    else whenM_ (kIdx `lt` redDimE) $ do
                                      v <- fBody kIdx
                                      cur <- readRef accRef
                                      inj <- injectM dEnv v
                                      nxt <- combFn cur inj
                                      writeRef accRef nxt
                                localAcc <- readRef accRef
                                blkOut <- blockReduceValCUDA @redAcc blkSz (emptyM dEnv) combFn localAcc
                                whenM_ (tx `eq` 0) $ finishOut envOut outIdx blkOut
                          CRedWarpPerOut -> do
                            let lane = tx `remainder` 32
                                warpId = tx `quotient` 32
                                warpsPerBlk = blkSz `div` 32
                                kIters = (redDim + 31) `div` 32
                                exactMult = redDim `mod` 32 == 0
                                reduceWarpOut outIdx = do
                                  envOut <- evalOutPre outIdx
                                  let !fBody = compileExpr1 envOut redVar bodyLicm
                                  accRef <- emptyM dEnv >>= newRef
                                  rangeM 0 (fromIntegral kIters) $ \kStep -> do
                                    let kIdx = lane + kStep * 32
                                    if exactMult
                                      then do
                                        v <- fBody kIdx
                                        cur <- readRef accRef
                                        inj <- injectM dEnv v
                                        nxt <- combFn cur inj
                                        writeRef accRef nxt
                                      else whenM_ (kIdx `lt` redDimE) $ do
                                        v <- fBody kIdx
                                        cur <- readRef accRef
                                        inj <- injectM dEnv v
                                        nxt <- combFn cur inj
                                        writeRef accRef nxt
                                  localAcc <- readRef accRef
                                  (_, wOut) <- cudaWarpReduceVal @redAcc combFn localAcc
                                  whenM_ (lane `eq` 0) $ finishOut envOut outIdx wOut
                            if isB0
                              then whenM_ (bid `eq` 0) $ do
                                let wIters = (nElems + warpsPerBlk - 1) `div` warpsPerBlk
                                if wIters == 1
                                  then whenM_ (warpId `lt` nOutE) $ reduceWarpOut warpId
                                  else rangeM 0 (fromIntegral wIters) $ \wStep -> do
                                    let outIdx = warpId + wStep * fromIntegral warpsPerBlk
                                    whenM_ (outIdx `lt` nOutE) $ reduceWarpOut outIdx
                              else do
                                let totalWarps = gDimE * fromIntegral warpsPerBlk
                                    wGlob = bid * fromIntegral warpsPerBlk + warpId
                                    wIters = (nOutE + totalWarps - 1) `quotient` totalWarps
                                rangeM 0 wIters $ \wStep -> do
                                  let outIdx = wGlob + wStep * totalWarps
                                  whenM_ (outIdx `lt` nOutE) $ reduceWarpOut outIdx
                          CRedSerial -> pure ()
              _ ->
                if nElems == 1
                  then do
                    (tid0, _) <- globalThreadId1D
                    whenM_ (tid0 `eq` 0) $ do
                      let !fBs = compileClusterBindings env (IM.singleton ixId id) IM.empty id bindings
                      fBs (0 :: e Int64)
                  else do
                    envPre <- preloadScalarNodes sNodes env
                    let !fBs = compileClusterBindings envPre (IM.singleton ixId id) IM.empty id bindings
                    gridStride1D nElems fBs
      execSparsePatchesGridCUDA cfPatches env
    ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps _ ->
      let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
          !sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
          nDoubles = max 1 ((peakRowBytes + 7) `div` 8)
          iters = (innerDim + blkSz - 1) `div` blkSz
          exactFit = blkSz == innerDim
          colId = nameId colVar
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
                                    (IM.fromList [(nameId sIxV, \fr -> sfFst fr * innerDimE + sfSnd fr), (colId, sfSnd)])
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
    ClusterScanSeq _ _ nElems ixVar (steps :: [SeqScanStep ssL]) _ -> do
      (tid0, _) <- globalThreadId1D
      whenM_ (tid0 `eq` 0) $ do
        let indexedSteps = zip [0 :: Int ..] steps
            initRefOne :: SomeSeqScanOp ssL -> m (SomeCUDAScanRef m e)
            initRefOne = \case
              SomeSeqScan _ _ _ _ _ (initE :: RawExpr ssL scA) _ _ _ _ ->
                withJanusType @scA @e (evalExprE env initE >>= fmap SomeCUDAScanRef . newRef)
              SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr ssL scA) ->
                case lowerMonoidSpec mon of
                  LoweredMonoid (_ :: Proxy scAcc) emptyM injectM combineM finalizeM ->
                    withJanusType @scAcc @e $ do
                      v0 <- emptyM dEnv
                      SomeCUDAAssocRef (Proxy @scA) (injectM dEnv) (combineM dEnv) (finalizeM dEnv) <$> newRef v0
            stepOne :: e Int64 -> LowerEnv m e -> IM.IntMap (SomeCUDAScanRef m e) -> [(Int, SeqScanStep ssL)] -> m (LowerEnv m e)
            stepOne _ curEnv _ [] = pure curEnv
            stepOne i curEnv refMap ((idx, st) : rest) = case st of
              SeqStepBind b -> evalClusterBindings curEnv i [b] >>= \e' -> stepOne i e' refMap rest
              SeqStepScan op -> case (op, refMap IM.! idx) of
                (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA) cVar xVar stepE, SomeCUDAScanRef (r :: Ref m e b))
                  | Just Refl <- eqT @scA @b ->
                      withJanusType @b @e $ do
                        c <- readRef r
                        x <- evalExprE curEnv inE
                        nxt <- evalExprE (curEnv {leScalarVars = IM.insert (nameId cVar) (SomeExp c) (IM.insert (nameId xVar) (SomeExp x) (leScalarVars curEnv))}) stepE
                        writeRef r nxt
                        when isMan $ writeDigestElemE @b curEnv dig nxt i
                        stepOne i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp nxt) (leScalarVars curEnv)}) refMap rest
                (SomeSeqAssocScan dig sVar isMan _ _ _ (inE :: RawExpr ssL scA), SomeCUDAAssocRef (_ :: Proxy scB) injectM combineM finalizeM (r :: Ref m e scAcc))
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
                          stepOne i (curEnv {leScalarVars = IM.insert (nameId sVar) (SomeExp fin) (leScalarVars curEnv)}) refMap rest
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
          let env0 = env {leIxVars = IM.insert (nameId ixVar) i (leIxVars env)}
          _ <- stepOne i env0 refMap indexedSteps
          pure ()
    ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr casL elemA) dig sVar isMan _ postBs mPostUnpack _ _ ->
      let ixId = nameId ixVar
          sVarId = nameId sVar
          readSrc gIdx = do
            let env0 = env {leIxVars = IM.insert ixId gIdx (leIxVars env)}
            env1 <- evalClusterBindings env0 gIdx preBs
            evalExprE env1 inE
          writeDst gIdx fin = do
            when isMan $ writeDigestElemE @elemA env dig fin gIdx
            let env1 =
                  env
                    { leIxVars = IM.insert ixId gIdx (leIxVars env),
                      leScalarVars = IM.insert sVarId (SomeExp fin) (leScalarVars env)
                    }
            env2 <- evalClusterBindings env1 gIdx postBs
            case mPostUnpack of
              Nothing -> pure ()
              Just (innerK, uIxVar, uBs) ->
                let kE = fromIntegral innerK
                    baseU = gIdx * kE
                    uIxId = nameId uIxVar
                 in rangeM 0 kE $ \u -> do
                      let idxU = baseU + u
                          envU = env2 {leIxVars = IM.insert uIxId idxU (leIxVars env2)}
                      _ <- evalClusterBindings envU idxU uBs
                      pure ()
       in execAssocScanGridCUDA @elemA dEnv blkSz mon nElems readSrc writeDst stepExtraOff env
    ClusterScatter _ _ nSrc srcVar preBs (scats :: [SomeScatterOp scL]) _ -> do
      let srcId = nameId srcVar
          (hReds, preBs', scats') =
            if nSrc <= 1
              then hoistScatterInvariantReduces dEnv preBs scats
              else ([], preBs, scats)
          hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
          initScat :: SomeScatterOp scL -> m ()
          initScat (SomeScatterOp sDig sMon _ nDst _ _ (_ :: RawExpr scL scA)) =
            withJanusType @scA @e $ do
              let physDst = digestPhysicalSize env sDig nDst
                  outP = lookupDigestPtr @scA sDig env
              z <- evalMonoidEmptyValE dEnv sMon
              gridStride1D physDst $ \k -> JM.pokeElemOff outP z k
          applyScat :: LowerEnv m e -> SomeScatterOp scL -> m ()
          applyScat env1 (SomeScatterOp sDig sMon _ _ _ dstIx (valE :: RawExpr scL scA)) =
            withJanusType @scA @e $ do
              dstOrd <- evalIxE env1 dstIx
              val <- evalExprE env1 valE
              if nSrc <= 1
                then serialUpdateDigestElemE @scA sMon env1 sDig dstOrd val
                else atomicUpdateDigestElemE @scA sMon env1 sDig dstOrd val
      mapM_ initScat scats'
      syncGrid
      if nSrc <= 1
        then do
          let envIx0 = env {leIxVars = IM.insert srcId (0 :: e Int64) (leIxVars env)}
          envH <-
            if null hReds
              then pure envIx0
              else
                if hasGridHoist
                  then evalHoistedReducesGridCUDA (coopReduceSlotBytes cfg) blkSz coopReduceBuf initSlotBase 0 hReds envIx0
                  else evalHoistedReducesCUDA blkSz hReds envIx0
          (tid0, _) <- globalThreadId1D
          whenM_ ((tid0 `eq` 0) `land` (fromIntegral nSrc `eq` (1 :: e Int64))) $ do
            env1 <- evalClusterBindings envH (0 :: e Int64) preBs'
            mapM_ (applyScat env1) scats'
        else
          gridStride1D nSrc $ \j -> do
            let env0 = env {leIxVars = IM.insert srcId j (leIxVars env)}
            env1 <- evalClusterBindings env0 j preBs'
            mapM_ (applyScat env1) scats'
    ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec tree _ _ ixVar prols postBs _ ccPatches _ -> do
      let hg = fromContractSpec dEnv spec
          writeRoot outIdx val = do
            when isMan $ writeDigestElemE env dig val outIdx
            let env1 =
                  env
                    { leIxVars = IM.insert (nameId ixVar) outIdx (leIxVars env),
                      leScalarVars = IM.insert (nameId sVar) (SomeExp val) (leScalarVars env)
                    }
            _ <- evalClusterBindings env1 outIdx postBs
            pure ()
      execContractTreeGridCUDA blkSz pSR hg spec tree prols writeRoot stepExtraOff env
      execSparsePatchesGridCUDA ccPatches env
    ClusterRunAccum _ dig mon _ nElems _ (AccumProgram (stms :: [AccumStmt VoidS accI accA])) ->
      withJanusType @accA @e $ do
        let physN = digestPhysicalSize env dig nElems
            outP = lookupDigestPtr @accA dig env
        z <- evalMonoidEmptyValE dEnv mon
        gridStride1D physN $ \k -> JM.pokeElemOff outP z k
        syncGrid
        execAccumStmtsGridCUDA (coopReduceSlotBytes cfg) blkSz coopReduceBuf dEnv mon (BufDigest dig) env stms
    ClusterRunST _ (pStA :: Proxy stA) dig sVar isMan sh nElems _ (STProgram (stms :: [STStmt stL]) resIdName) inits ixVar postBs _ _ -> do
      let resId = nameId resIdName
          sVarId = nameId sVar
          ixId = nameId ixVar
          directCand = if isMan && isNothing (digestLayoutInfo env dig) then IM.singleton resId dig else IM.empty
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      case matchMultiBlockSTParFor dEnv stPlan inits stms of
        Just (MultiBlockSTParMatch allocs parN pv parBody)
          | parN >= blkSz && null postBs -> do
              let bindAlloc eAcc = \case
                    STNewMTab tid msh (initN :: RawNode stL sIx sA) ->
                      let t = nameId tid
                       in case IM.lookup t (stmpDirectOutIds stPlan) of
                            Just outDig ->
                              eAcc {leSTMTabs = IM.insert t (SomeMTabPtr msh (lookupDigestPtr @sA outDig eAcc)) (leSTMTabs eAcc)}
                            Nothing ->
                              eAcc {leSTMTabs = IM.insert t (SomeMTabPtr msh (lookupNodePtr initN eAcc)) (leSTMTabs eAcc)}
                    _ -> eAcc
                  envBound = foldl' bindAlloc env allocs
              gridStride1D parN $ \i -> do
                let envI = envBound {leIxVars = IM.insert (binderId pv) i (leIxVars envBound)}
                    parHooks = defaultSerialSTHooks {sthAtomicAddMTab = atomicAddScalarElemE}
                _ <- evalSTStmtsWithHooks parHooks extraBuf 0 envI IM.empty parBody
                pure ()
        _
          | stStmtsCanRunFullGridCUDA dEnv blkSz stms ->
              case someNatVal (fromIntegral blkSz) of
                SomeNat pBlk -> do
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopScoped (STCoopFullGrid coopReduceBuf) stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                  let needMan = isMan && not (IS.member resId aliasedOuts)
                  when (needMan || not (null postBs)) $ do
                    when (stHasDirtyW resId endSt || (not (null postBs) && not (IM.null (stDirtyW endSt)))) syncGrid
                    copyMTabCUDAWithPostGrid @stA resId dig sVarId needMan ixId postBs env' nElems
          | otherwise -> do
              ti <- ask
              let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
                  tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              whenM_ (bid `eq` 0) $
                if stStmtsHasParallelForCUDA dEnv blkSz stms && blkSz > 1
                  then case someNatVal (fromIntegral blkSz) of
                    SomeNat pBlk -> do
                      (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                      let needMan = isMan && not (IS.member resId aliasedOuts)
                      when (needMan || not (null postBs)) $ do
                        when (stHasDirtyW resId endSt || (not (null postBs) && not (IM.null (stDirtyW endSt)))) syncBlock
                        copyMTabCUDAWithPostCoop @stA blkSz resId dig sVarId needMan ixId postBs env' nElems
                  else
                    whenM_ (tid `eq` 0) $
                      execSerialSTClusterCUDA dEnv stepExtraOff pStA dig sVarId isMan sh nElems stms resId inits ixId postBs stPlan env
    ClusterRunSTMulti _ callD call@(STMultiCall _ stms stOuts) _ inits _ -> do
      let directCand = IM.filter (isNothing . digestLayoutInfo env) (stMultiDirectOutMap callD stOuts)
          stPlan = analyzeSTMTabPlan stms directCand
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
      if stStmtsCanRunFullGridCUDA dEnv blkSz stms
        then case someNatVal (fromIntegral blkSz) of
          SomeNat pBlk -> do
            (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopScoped (STCoopFullGrid coopReduceBuf) stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
            when (stMultiOutsNeedCopy aliasedOuts stOuts) $ do
              when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) stOuts) syncGrid
              copySTMultiOutsCUDAGrid aliasedOuts callD stOuts env'
        else do
          ti <- ask
          let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          whenM_ (bid `eq` 0) $
            if stStmtsHasParallelForCUDA dEnv blkSz stms && blkSz > 1
              then case someNatVal (fromIntegral blkSz) of
                SomeNat pBlk -> do
                  (env', _, endSt, aliasedOuts) <- evalSTStmtsCUDACoopWithPlan stPlan kind pBlk stSyncEmpty extraBuf 0 env inits IS.empty stms
                  when (stMultiOutsNeedCopy aliasedOuts stOuts) $ do
                    when (stMultiOutsDirty aliasedOuts (stDirtyW endSt) stOuts) syncBlock
                    copySTMultiOutsCUDACoop aliasedOuts blkSz callD stOuts env'
              else
                whenM_ (tid `eq` 0) $
                  execSerialSTMultiClusterCUDA dEnv stepExtraOff callD call inits stPlan env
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
                    (StagedCUDAOuts os, IM.IntMap CUDABufRef, Int, m (), Bool)
                  planOuts _ off HSNil = (SONil, IM.empty, off, pure (), False)
                  planOuts k off h@(HSCons {}) = planOutsCons k off h
                  planOutsCons ::
                    forall sh b rs.
                    (TensorScalar b) =>
                    Int ->
                    Int ->
                    HShapes ('(sh, b) ': rs) ->
                    (StagedCUDAOuts ('(sh, b) ': rs), IM.IntMap CUDABufRef, Int, m (), Bool)
                  planOutsCons k off (HSCons sh rest) =
                    let d = kernelOutDigest callD k
                     in case digestLayoutInfo env d of
                          Nothing ->
                            let (rOuts, rMap, off', wbRest, needWBRest) = planOuts (k + 1) off rest
                             in (SOCons sh d Nothing rOuts, IM.insert k (BufDigest d) rMap, off', wbRest, needWBRest)
                          Just _ ->
                            let nEl = sixEvalSize dEnv sh
                                elemBytes = sizeOf (undefined :: b)
                                outOff = stepExtraOff + off
                                (rOuts, rMap, off', wbRest, _) = planOuts (k + 1) (off + align64 (nEl * elemBytes)) rest
                                wbThis :: m ()
                                wbThis =
                                  withJanusType @b @e $ do
                                    let tmpOut = resolveBufRef @b env (BufScratchOff outOff)
                                    gridStride1D nEl $ \i ->
                                      JM.peekElemOff tmpOut i >>= \val -> writeDigestElemE @b env d val i
                             in (SOCons sh d (Just outOff) rOuts, IM.insert k (BufScratchOff outOff) rMap, off', wbThis >> wbRest, True)
                  (stagedOuts, outRefMap, offAfterOuts, writeBackOuts, needWB) = planOuts 0 0 (kpOutShapes spec)
                  stageArgs ::
                    forall specs.
                    Int ->
                    Int ->
                    HNodeArgs VoidS specs ->
                    m (StagedCUDAArgs VoidS specs, Int, Bool)
                  stageArgs _ off HNNil = pure (SCNil, off, False)
                  stageArgs argIdx off (HNCons (argN :: RawNode VoidS sh b) rest) =
                    case IM.lookup argIdx argProls of
                      Just (SomeKernelArgPrologue pSh pVar (pExpr :: RawExpr kapL pA) targetOutIdx _)
                        | Just Refl <- eqT @pA @b,
                          Just targetRef <- IM.lookup targetOutIdx outRefMap -> do
                            let nEl = sixEvalSize dEnv pSh
                                pVarId = nameId pVar
                            ( withJanusType @b @e $ do
                                let outP = resolveBufRef @b env targetRef
                                gridStride1D nEl $ \i -> do
                                  val <- evalExprE (env {leIxVars = IM.insert pVarId i (leIxVars env)}) pExpr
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
              when needWB $ do
                syncGrid
                writeBackOuts
            Nothing ->
              error ("execClusterGridCUDA: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no CUDA lowering")
    ClusterIterate _ dig steps ctxs st diag initN stepBody _ _ mPreCP mLoopCP _ ->
      let (mPrePlan0, loopPlan) = case mLoopCP of
            Just lp -> (mPreCP, lp)
            Nothing -> error "execClusterGridCUDA: ClusterIterate missing pre-planned citStepLoopPlan"
          mPrePlan = case mPrePlan0 of
            Just preP | not (null (cpClusters preP)) -> Just preP
            _ -> Nothing
          isB0 =
            sixEvalSize dEnv st <= blkSz
              && sixEvalSize dEnv diag <= blkSz
              && maybe True (clusterPlanIsAllBlock0CUDA cfg dEnv blkSz) mPrePlan
              && clusterPlanIsAllBlock0CUDA cfg dEnv blkSz loopPlan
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
             in if isB0
                  then execClusterPlanGridCUDAInBlock0 kind cfg dEnv blkSz coopReduceBuf cp subEnv
                  else execClusterPlanGridCUDA kind cfg dEnv blkSz coopReduceBuf cp subEnv
          extraBuf = ptrAdd (leScratch env) (fromIntegral stepExtraOff)
       in execIterateGridCUDA
            isB0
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

clusterIterateIsBlock0CUDA ::
  (TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  Int ->
  SIx st ->
  SIx diag ->
  RawNode VoidS (IxSum st diag) a ->
  Maybe ClusterPlan ->
  Maybe ClusterPlan ->
  Bool
clusterIterateIsBlock0CUDA cfg dEnv blkSz st diag _stepBody mPreCP mLoopCP =
  let (mPrePlan0, loopPlan) = case mLoopCP of
        Just lp -> (mPreCP, lp)
        Nothing -> error "clusterIterateIsBlock0CUDA: ClusterIterate missing pre-planned citStepLoopPlan"
      mPrePlan = case mPrePlan0 of
        Just preP | not (null (cpClusters preP)) -> Just preP
        _ -> Nothing
   in sixEvalSize dEnv st <= blkSz
        && sixEvalSize dEnv diag <= blkSz
        && maybe True (clusterPlanIsAllBlock0CUDA cfg dEnv blkSz) mPrePlan
        && clusterPlanIsAllBlock0CUDA cfg dEnv blkSz loopPlan

clusterIsBlock0CUDA :: CUDACompileConfig -> DimEnv -> Int -> ClusterPlan -> FusedCluster -> Bool
clusterIsBlock0CUDA cfg dEnv blkSz plan = \case
  ClusterFor _ cfSh nElems ixVar bindings cfPatches _ ->
    let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
        hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
        hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
        patchesB0 = all (\p -> spParamElems p <= blkSz) cfPatches
     in patchesB0
          && if hasGridHoist
            then False
            else
              if hasBlockHoist
                then nElems <= blkSz
                else case matchSymbolicKernel2D dEnv (const LVCContig) cfSh nElems (nameId ixVar) bindings of
                  Just sk | blkSz >= 32 -> skNumI sk <= blkSz
                  _ -> case matchClusterForGridParRed dEnv blkSz nElems bindings of
                    Just (_, isB0, _) -> isB0
                    Nothing -> nElems <= blkSz
  ClusterScanSeq {} -> True
  ClusterAssocScan _ mon _ nElems _ _ _ _ _ _ _ _ _ _ _ ->
    nElems <= assocScanSafeBlockSize blkSz (monoidSpecAccBytes mon)
  ClusterRunST _ _ dig _ isMan _ _ _ (STProgram stms resIdName) inits _ postBs _ _ ->
    let directCand =
          if isMan && Map.notMember (resolveSpecAlias (cpAliases plan) dig) (cpLayouts plan)
            then IM.singleton (nameId resIdName) dig
            else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
     in not (null postBs && isMultiBlockSTPar dEnv blkSz stPlan inits stms)
          && not (stStmtsCanRunFullGridCUDA dEnv blkSz stms)
  ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ -> not (stStmtsCanRunFullGridCUDA dEnv blkSz stms)
  ClusterContract _ _ _ _ _ (spec :: ContractSpec VoidS ci ca) tree _ _ _ _ _ _ ccPatches _ ->
    let hg = fromContractSpec dEnv spec
     in all (\p -> spParamElems p <= blkSz) ccPatches
          && contractTreeIsBlock0CUDA blkSz (Proxy @ca) hg spec tree
  ClusterIterate _ _ _ _ st diag _ stepBody _ _ mPreCP mLoopCP _ ->
    clusterIterateIsBlock0CUDA cfg dEnv blkSz st diag stepBody mPreCP mLoopCP
  _ -> False

clusterPlanIsAllBlock0CUDA :: CUDACompileConfig -> DimEnv -> Int -> ClusterPlan -> Bool
clusterPlanIsAllBlock0CUDA cfg dEnv blkSz plan =
  all (clusterIsBlock0CUDA cfg dEnv blkSz plan) (cpClusters plan)

-- | Assign rotating disjoint 8-bank cooperative reduction slots to pure
-- grid-hoisted 'ClusterFor' steps in a 'ClusterPlan' so independent reduction
-- clusters can share a wavefront and coalesce their @syncGrid@ barriers.
assignCoopReduceBanksCUDA :: DimEnv -> Int -> ClusterPlan -> IM.IntMap (Int, Int)
assignCoopReduceBanksCUDA dEnv blkSz plan =
  snd $ foldl' step (0 :: Int, IM.empty) (zip [0 :: Int ..] (cpClusters plan))
  where
    step (cur, mp) (stepIdx, cl) = case cl of
      ClusterFor _ _ nElems ixVar bindings _ _ ->
        let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
            nGrid = length (filter (isGridHoistedReduce dEnv blkSz) hReds)
         in if nGrid >= 1 && nGrid <= 8
              then ((cur + nGrid) `mod` 8, IM.insert stepIdx (cur, nGrid) mp)
              else (cur, mp)
      _ -> (cur, mp)

clusterGridAccess ::
  forall m e.
  CUDACompileConfig ->
  DimEnv ->
  Int -> -- blkSz
  Int -> -- extraBaseOff
  Map.Map Digest (Int, Int) -> -- digMeta: (nElems, elemBytes)
  IM.IntMap (Int, Int) -> -- coopReduce bank map: stepIdx -> (slotBase, nSlots)
  ClusterPlan ->
  LowerEnv m e ->
  Int -> -- stepIdx
  FusedCluster ->
  GridStageAccess
clusterGridAccess cfg dEnv blkSz extraBaseOff digMeta bankMap plan envBase stepIdx cl =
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
      (exR, exW, mPtN, locReads, t0Only, b0Only) = case cl of
        ClusterFor _ cfSh nElems ixVar bindings cfPatches _ ->
          let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
              sNodes = collectBindingsScalarNodes writtenDigs bindings
              (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
              hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
              hasBlockHoist = not hasGridHoist && any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 32) hReds
              hasPatches = not (null cfPatches)
              patchesB0 = all (\p -> spParamElems p <= blkSz) cfPatches
              (exR0, exW0, mPtN0, locReads0, t0Only0, b0Only0) =
                if hasGridHoist
                  then case IM.lookup stepIdx bankMap of
                    Just (slotBase, nSlots) | nSlots >= 1 && nSlots <= 8 ->
                      let regs = [GMRCoopSlot ((slotBase + j) `mod` 8) | j <- [0 .. nSlots - 1]]
                       in (regs, regs, Nothing, Set.empty, False, False)
                    _ -> ([GMRCoopRed], [GMRCoopRed], Nothing, Set.empty, False, False)
                  else
                    if hasBlockHoist
                      then ([], [], if nElems > 1 && allRowMajor then Just nElems else Nothing, Set.empty, False, nElems <= blkSz)
                      else (\defPar ->
                              case matchSymbolicKernel2D dEnv (\d -> layoutVecCapOf (digestLayoutInfo envBase d)) cfSh nElems (nameId ixVar) bindings of
                                Just sk | blkSz >= 32 -> ([], [], Nothing, Set.empty, False, skNumI sk <= blkSz)
                                _ -> defPar
                           ) $ case matchClusterForGridParRed dEnv blkSz nElems bindings of
                        Just (_, isB0, _) -> ([], [], Nothing, Set.empty, False, isB0)
                        Nothing ->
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
           in if hasPatches
                then (exR0, exW0, Nothing, Set.empty, False, b0Only0 && patchesB0)
                else (exR0, exW0, mPtN0, locReads0, t0Only0, b0Only0)
        ClusterRowLocal _ _ _ outerDim _ _ _ _ _ _ _ ->
          ([], [], Nothing, Set.empty, False, outerDim == 1)
        ClusterScanSeq {} -> ([], [], Nothing, Set.empty, True, True)
        ClusterAssocScan _ mon _ nElems _ _ _ _ _ _ _ _ _ _ _ ->
          let safeBlk = assocScanSafeBlockSize blkSz (monoidSpecAccBytes mon)
           in (extraRegion, extraRegion, Nothing, Set.empty, False, nElems <= safeBlk)
        ClusterRunST _ _ dig _ isMan _ _ _ (STProgram stms resIdName) inits _ postBs _ _ ->
          let directCand = if isMan && isNothing (digestLayoutInfo envBase dig) then IM.singleton (nameId resIdName) dig else IM.empty
              stPlan = analyzeSTMTabPlan stms directCand
              isFullGrid = stStmtsCanRunFullGridCUDA dEnv blkSz stms
              isMB = (null postBs && isMultiBlockSTPar dEnv blkSz stPlan inits stms) || isFullGrid
              exReg = if isFullGrid && stStmtsUsesReduceCUDA stms then extraRegion <> [GMRCoopRed] else extraRegion
           in (exReg, exReg, Nothing, Set.empty, not (stStmtsHasParallelForCUDA dEnv blkSz stms), not isMB)
        ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ ->
          let isMB = stStmtsCanRunFullGridCUDA dEnv blkSz stms
              exReg = if isMB && stStmtsUsesReduceCUDA stms then extraRegion <> [GMRCoopRed] else extraRegion
           in (exReg, exReg, Nothing, Set.empty, not (stStmtsHasParallelForCUDA dEnv blkSz stms), not isMB)
        ClusterContract _ _ _ _ _ (spec :: ContractSpec VoidS ci ca) tree nOut _ _ _ _ _ ccPatches _ ->
          let hg = fromContractSpec dEnv spec
              singleStep = contractTreeIsSingleGridStep spec tree
              isB0 = contractTreeIsBlock0CUDA blkSz (Proxy @ca) hg spec tree && all (\p -> spParamElems p <= blkSz) ccPatches
              usesParRed = contractTreeRootUsesParRedCUDA blkSz (Proxy @ca) hg spec tree
              eR = if singleStep then [] else extraRegion
              eW = if singleStep then [] else extraRegion
              outRowMajor = all (\(d, _, _) -> isNothing (digestLayoutInfo envBase (resolveA d))) writeEntries
              hasPatches = not (null ccPatches)
           in ( eR,
                eW,
                if not hasPatches && nOut > 1 && outRowMajor && not usesParRed then Just nOut else Nothing,
                Set.empty,
                not hasPatches && singleStep && nOut == 1 && not usesParRed,
                isB0
              )
        ClusterKernelPrim {} -> (extraUnbounded, extraUnbounded, Nothing, Set.empty, False, False)
        ClusterIterate {} ->
          let isB0 = clusterIsBlock0CUDA cfg dEnv blkSz plan cl
           in if isB0
                then (extraUnbounded, extraUnbounded, Nothing, Set.empty, False, True)
                else (extraUnbounded <> [GMRCoopRed], extraUnbounded <> [GMRCoopRed], Nothing, Set.empty, False, False)
        ClusterRunAccum {} ->
          let exReg = extraRegion <> [GMRCoopRed]
           in (exReg, exReg, Nothing, Set.empty, False, False)
        ClusterScatter _ _ nSrc _ preBs scats _ ->
          let (hReds, _, _) =
                if nSrc <= 1
                  then hoistScatterInvariantReduces dEnv preBs scats
                  else ([], preBs, scats)
              hasGridHoist = any (isGridHoistedReduce dEnv blkSz) hReds
              exReg = if hasGridHoist then extraRegion <> [GMRCoopRed] else extraRegion
           in (exReg, exReg, Nothing, Set.empty, False, False)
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
  let bankMap = assignCoopReduceBanksCUDA dEnv blkSz plan
      (extraBaseOff, waves) =
        planClusterWaves plan $ \exBase digMeta stepIdx cl ->
          clusterGridAccess cfg dEnv blkSz exBase digMeta bankMap plan envBase stepIdx cl
      runOne (stepIdx, cl) =
        let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
            slotBase = maybe 0 fst (IM.lookup stepIdx bankMap)
            stepEnv =
              envBase
                { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                  leScalarNodes = leScalarNodes envBase
                }
         in execClusterGridCUDA kind cfg dEnv blkSz coopReduceBuf slotBase stepExtraOff cl stepEnv
      withBlock0 act = do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
        whenM_ (bid `eq` 0) act
   in execGridWavesWithBlock0 syncGrid syncBlock withBlock0 runOne waves

-- | Execute an all-block-0 ILP 'ClusterPlan' inside an enclosing
-- @blockIdx.x == 0@ (or single-block @gridDim == 1@) section using strictly
-- CTA 'syncBlock' barriers and ZERO 'syncGrid' calls.
{-# INLINABLE execClusterPlanGridCUDAInBlock0 #-}
execClusterPlanGridCUDAInBlock0 ::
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
execClusterPlanGridCUDAInBlock0 kind cfg dEnv blkSz coopReduceBuf plan envBase =
  let bankMap = assignCoopReduceBanksCUDA dEnv blkSz plan
      (extraBaseOff, waves) =
        planClusterWaves plan $ \exBase digMeta stepIdx cl ->
          clusterGridAccess cfg dEnv blkSz exBase digMeta bankMap plan envBase stepIdx cl
      runOne (stepIdx, cl) =
        let stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets plan)
            slotBase = maybe 0 fst (IM.lookup stepIdx bankMap)
            stepEnv =
              envBase
                { leSlots = IM.findWithDefault (cpSlots plan) stepIdx (cpStepSlots plan),
                  leScalarNodes = leScalarNodes envBase
                }
         in execClusterGridCUDA kind cfg dEnv blkSz coopReduceBuf slotBase stepExtraOff cl stepEnv
   in execGridWaves syncBlock runOne waves

prepareClusterPlanCUDA :: CUDACompileConfig -> DimEnv -> ClusterPlan -> ClusterPlan
prepareClusterPlanCUDA cfg dEnv cp
  | cudaSingleKernel cfg && not (cpIsWavePacked cp) = repackClusterPlanWavefront dEnv cp
  | otherwise = cp

-- | True when a 'ContractionTree' lowers via existing standard CUDA path in
-- strictly 1 kernel launch (single binary contraction with no leaf transpose/trace
-- and no Split-K atomic launch).
contractTreeIsSingleLaunchCUDA ::
  (Storable a) =>
  CUDACompileConfig ->
  DimEnv ->
  ContractSpec n i a ->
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

hArgsAllRowMajor :: CUDAEnvSpec -> HNodeArgs n specs -> Bool
hArgsAllRowMajor _ HNNil = True
hArgsAllRowMajor spec (HNCons argN rest) =
  isNothing (specDigestLayoutInfo spec (rawNodeDigest argN)) && hArgsAllRowMajor spec rest

clusterIsSingleLaunchCUDA ::
  CUDACompileConfig ->
  DimEnv ->
  CUDAEnvSpec ->
  FusedCluster ->
  Bool
clusterIsSingleLaunchCUDA cfg dEnv envSpec = \case
  ClusterFor _ _ nElems ixVar bindings cfPatches _ ->
    let (hReds, _) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else nameId ixVar) nElems bindings
        hasHugeHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 2048) hReds
     in null cfPatches && not (nElems <= cudaBlockSize cfg && hasHugeHoist && cudaBlockSize cfg >= 32)
  ClusterRowLocal {} -> True
  ClusterScanSeq {} -> True
  ClusterAssocScan _ _ _ nElems _ _ _ _ _ _ _ _ _ _ _ ->
    nElems <= max 4 (min 1024 (nextPow2 (max 4 (cudaBlockSize cfg))))
  ClusterScatter _ _ nSrc _ preBs scats _ ->
    nSrc <= 1
      && let (hReds, _, _) = hoistScatterInvariantReduces dEnv preBs scats
             hasHugeHoist = any (\(HoistedReduce _ _ rSh _ _ _ _) -> sixEvalSize dEnv rSh >= 2048) hReds
          in not (hasHugeHoist && cudaBlockSize cfg >= 32)
  ClusterContract _ _ _ _ _ spec tree _ _ _ prols postBs _ ccPatches _ ->
    null ccPatches && IM.null prols && null postBs && contractTreeIsSingleLaunchCUDA cfg dEnv spec tree
  ClusterRunAccum {} -> False
  ClusterRunST _ _ _ _ _ _ _ _ (STProgram stms _) _ _ _ _ _ ->
    not (stStmtsCanRunFullGridCUDA dEnv (cudaBlockSize cfg) stms)
  ClusterRunSTMulti _ _ (STMultiCall _ stms _) _ _ _ ->
    not (stStmtsCanRunFullGridCUDA dEnv (cudaBlockSize cfg) stms)
  ClusterKernelPrim _ _ call outs argProls _ ->
    IM.null argProls
      && all (\(d, _, _) -> isNothing (specDigestLayoutInfo envSpec d)) outs
      && hArgsAllRowMajor envSpec (kcArgs call)
  ClusterIterate {} -> False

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
          allCopySmall =
            not needCopy
              || all (\(SomeRawNode r, _) -> sixEvalSize dEnv (rawNodeShape r) <= blkSz) rootPairs
          allB0 = clusterPlanIsAllBlock0CUDA cfg dEnv blkSz plan && allCopySmall
      if allB0
        then
          crmLaunchSingleBlock runner (mkLaunch2D 1 1 blkSz 1) mBoundsCoop $ \inArr scratchP outArr -> do
            env <- buildCUDAEnv baseEnvSpec inArr scratchP outArr
            let coopReduceBuf = ptrAdd scratchP (fromIntegral coopReduceOff)
            execClusterPlanGridCUDAInBlock0 (crmKind runner) cfg dEnv blkSz coopReduceBuf plan env
            when needCopy $ do
              when needSyncCopy syncBlock
              copyPassthroughAndDupGridCUDA dEnv resolveA producedSet sliceIdxSet rootPairs outArr env
        else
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
    go (sn@(SomeRawNode (n :: RawNode VoidS sh b)) : rest) acc =
      let nEl = sixEvalSize dEnv (rawNodeShape n)
          nBytes = max 8 (nEl * sizeOf (undefined :: b))
       in withCuDeviceArray nBytes $ \dOut -> go rest ((sn, nEl, dOut) : acc)

readDeviceOutBuffers :: [(SomeRawNode, Int, CUdeviceptr)] -> IO [SomeHostOutput]
readDeviceOutBuffers =
  mapM $ \(SomeRawNode (n :: RawNode VoidS sh b), nEl, dOut) -> do
    let sh = rawNodeShape n
        nBytes = max 1 (nEl * sizeOf (undefined :: b))
    allocaBytes nBytes $ \hPtr -> do
      when (nEl > 0) $
        cuMemcpyDtoH hPtr dOut (fromIntegral (nEl * sizeOf (undefined :: b)))
      let typedP :: Ptr b
          typedP = castPtr hPtr
      vec <- VS.generateM nEl (\k -> JM.peekElemOff @IO @Identity (Identity typedP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
      pure (SomeHostOutput sh vec)

cudaTensorSyncHints :: CUlaunchConfig -> Maybe (Int, Int) -> SyncOptHints
cudaTensorSyncHints lcfg mBounds =
  let bDim = case mBounds of
        Just (b, _) -> max 1 b
        Nothing -> max 1 (fromIntegral (_cuLaunchConfigBlockDimX lcfg))
      gDim = max 1 (fromIntegral (_cuLaunchConfigGridDimX lcfg))
   in SyncOptHints
        { sohKnownGridDimX = if gDim <= 1 then Just 1 else Nothing,
          sohMaxGridDimX = Just gDim,
          sohKnownBlockDimX = Just bDim,
          sohDisjointParams = True,
          sohSmemBudget = 32768
        }

mkNativeGPURunnerRecord ::
  IORef [(Bool, CUlaunchConfig, [FilePath])] ->
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  CUdeviceptr ->
  CUdeviceptr ->
  CUdeviceptr ->
  CUDARunnerM IO JanusCUDAMCSE JanusCUDACSE
mkNativeGPURunnerRecord logRef feats dev ctx buildCfg dInArr dScratch dOutArr =
  ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
      withJanusCUDAWithHintsAndFiles False feats (cudaTensorSyncHints lcfg mBounds) mBounds True dev ctx buildCfg kernel $ \cufiles launchFn -> do
        modifyIORef' logRef ((False, lcfg, cufiles) :)
        launchFn lcfg dInArr dScratch dOutArr
        cuCtxSynchronize
  )
    { crmLaunchSingleBlock = \lcfg mBounds kernel ->
        withJanusCUDAWithHintsAndFiles False feats (cudaTensorSyncHints lcfg mBounds) mBounds False dev ctx buildCfg kernel $ \cufiles launchFn -> do
          modifyIORef' logRef ((False, lcfg, cufiles) :)
          launchFn lcfg dInArr dScratch dOutArr
          cuCtxSynchronize,
      crmLaunchCooperative = \lcfg mBounds kernel ->
        withJanusCUDAWithHintsAndFiles True feats (cudaTensorSyncHints lcfg mBounds) mBounds False dev ctx buildCfg kernel $ \cufiles launchFn -> do
          modifyIORef' logRef ((True, lcfg, cufiles) :)
          launchFn lcfg dInArr dScratch dOutArr
          cuCtxSynchronize
    }

cudaCompileConfigCacheKey :: CUDAFeatures -> CUDACompileConfig -> String
cudaCompileConfigCacheKey feats cfg =
  let pc = cudaPlanConfig cfg
   in intercalate
        ","
        [ show (_cudaSMMajor feats),
          show (_cudaSMMinor feats),
          show (cudaBlockSize cfg),
          show (cudaTileDim cfg),
          show (cmName (pcCostModel pc)),
          show (cmMemoryWeight (pcCostModel pc)),
          show (pcMaxMemoryBytes pc),
          show (pcExactThreshold pc),
          show (pcTopK pc),
          show (pcNumGreedyRestarts pc),
          show (syncCudaILPConfig cfg (cudaILPConfig cfg)),
          show (cudaHardwareProfile cfg),
          show (cudaPrecisionPolicy cfg),
          show (cudaEnableVectorLoads cfg),
          show (cudaEnableRegisterTiling cfg),
          show (cudaEnableWMMA cfg),
          show (cudaScheduleOverride cfg),
          show (cudaSingleKernel cfg)
        ]

type CUDASemCacheEntry = (Bool, Word32, Word32, Word32, Word32, Word32, Word32, Word32, Int, [FilePath])

cudaSemCachePath :: FilePath -> String -> FilePath
cudaSemCachePath dir semKey =
  let sha = BS8.unpack (B16.encode (SHA256.hash (TE.encodeUtf8 (Text.pack semKey))))
   in dir </> (sha <> ".jcuda")

tryLoadCUDASemCache :: FilePath -> String -> IO (Maybe (Bool, CUlaunchConfig, Int, [FilePath]))
tryLoadCUDASemCache dir semKey = do
  mLog <- lookupEnv "JANUS_EXEC_TIMING_FILE"
  case mLog of
    Just s | not (null s) -> pure Nothing
    _ -> do
      let path = cudaSemCachePath dir semKey
      exists <- doesFileExist path
      if not exists
        then pure Nothing
        else do
          txt <- readFile path
          case readMaybe txt :: Maybe CUDASemCacheEntry of
            Nothing -> pure Nothing
            Just (isCoop, gx, gy, gz, bx, by, bz, smem, nScratch, cufiles)
              | null cufiles -> pure Nothing
              | otherwise -> do
                  okFiles <- and <$> mapM (doesFileExist . (dir </>)) cufiles
                  if not okFiles
                    then pure Nothing
                    else
                      let lcfg =
                            CUlaunchConfig
                              { _cuLaunchConfigGridDimX = fromIntegral gx,
                                _cuLaunchConfigGridDimY = fromIntegral gy,
                                _cuLaunchConfigGridDimZ = fromIntegral gz,
                                _cuLaunchConfigBlockDimX = fromIntegral bx,
                                _cuLaunchConfigBlockDimY = fromIntegral by,
                                _cuLaunchConfigBlockDimZ = fromIntegral bz,
                                _cuLaunchConfigSharedMemBytes = fromIntegral smem,
                                _cuLaunchConfigStream = CUstream FPtr.nullPtr
                              }
                       in pure (Just (isCoop, lcfg, nScratch, cufiles))

writeCUDASemCache :: FilePath -> String -> Bool -> CUlaunchConfig -> Int -> [FilePath] -> IO ()
writeCUDASemCache dir semKey isCoop lcfg nScratch cufiles = do
  let path = cudaSemCachePath dir semKey
      entry :: CUDASemCacheEntry
      entry =
        ( isCoop,
          fromIntegral (_cuLaunchConfigGridDimX lcfg),
          fromIntegral (_cuLaunchConfigGridDimY lcfg),
          fromIntegral (_cuLaunchConfigGridDimZ lcfg),
          fromIntegral (_cuLaunchConfigBlockDimX lcfg),
          fromIntegral (_cuLaunchConfigBlockDimY lcfg),
          fromIntegral (_cuLaunchConfigBlockDimZ lcfg),
          fromIntegral (_cuLaunchConfigSharedMemBytes lcfg),
          nScratch,
          cufiles
        )
  bracketOnError
    (openTempFile dir "janus_cuda_sem.jcuda")
    (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
    $ \(tmpPath, hndl) -> do
      hPutStrLn hndl (show entry)
      hClose hndl
      renameFile tmpPath path

cudaNodesSemKey :: String -> CUDAFeatures -> CUDACompileConfig -> DimEnv -> HostInputMap -> [SomeRawNode] -> String
cudaNodesSemKey tag feats cfg dEnv hostInputs nodes =
  let inSpecs =
        [ (nm, show sh, show (typeRep (Proxy @b)))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- Map.toAscList hostInputs
        ]
      outSpecs =
        [ (BS8.unpack (B16.encode (getDigest (rawNodeDigest n))), show (rawNodeShape n), show (typeRep (Proxy @b)))
          | SomeRawNode (n :: RawNode VoidS sh b) <- nodes
        ]
   in intercalate
        "|"
        [ tag,
          show outSpecs,
          show inSpecs,
          show (Map.toAscList dEnv),
          cudaCompileConfigCacheKey feats cfg
        ]

mkCUDAIORunner :: Ptr (Ptr Word8) -> Ptr Word8 -> Ptr (Ptr Word8) -> CUDARunnerM IO CUDAIOM CUDAIO
mkCUDAIORunner inArr scratchP outArr =
  CUDARunnerM
    { crmKind = CUDARunnerCUDAIO,
      crmLaunch = \lcfg _ kernel ->
        launchCUDAIOM lcfg (kernel (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
      crmLaunchSyncFreeSetup = \lcfg _ mkSetup ->
        launchCUDAIOMSyncFreeSetup lcfg (mkSetup (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
      crmLaunchSingleBlock = \lcfg _ kernel ->
        launchCUDAIOM lcfg (kernel (CUDAIO inArr) (CUDAIO scratchP) (CUDAIO outArr)),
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
    { ilpExecMode = if cudaSingleKernel cfg then ExecGrid else ExecMultiKernel,
      ilpTargetCUDA = True,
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
      cacheDir = buildCfg ^. cBuildConfigCacheDir
      semKey = cudaNodesSemKey "evalTensorCUDA-v1" feats cfg dEnv hostInputs [SomeRawNode rawNode]
  mCached <- if cudaSingleKernel cfg then tryLoadCUDASemCache cacheDir semKey else pure Nothing
  withDeviceInputs hostInputs $ \inDevPairs ->
    withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
      withCuDeviceArray outBytes $ \dOut ->
        withDevicePtrArray [dOut] $ \dOutArr -> do
          case mCached of
            Just (isCoop, lcfg, nScratch, cufiles) ->
              withCuDeviceArray nScratch $ \dScratch ->
                launchCachedJanusCUDA3Ptrs feats isCoop dev ctx cacheDir cufiles lcfg dInArr dScratch dOutArr
            Nothing -> do
              let inNames = map fst inDevPairs
                  cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv rawNode)
                  nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
              logRef <- newIORef []
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunnerRecord logRef feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] [SomeRawNode rawNode] cplan
              when (cudaSingleKernel cfg) $ do
                launches <- readIORef logRef
                case launches of
                  [(isCoop, lcfg, cufiles)] -> writeCUDASemCache cacheDir semKey isCoop lcfg nScratch cufiles
                  _ -> pure ()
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

-- | Resolve the target 'GPUProfile' for native CUDA execution: preserve any
-- caller-supplied or info-file profile, otherwise check @JANUS_HW_PROFILE@,
-- falling back to live 'observeGPUProfile' on @dev@.
resolveHostCUDAConfig :: CUdevice -> CUDACompileConfig -> IO CUDACompileConfig
resolveHostCUDAConfig dev cfg
  | cudaHardwareProfile cfg == a100Profile = do
      mEnv <- resolveEnvMachineProfile
      gpu <- case mEnv >>= mpGPU of
        Just gp -> pure gp
        Nothing -> observeGPUProfile dev
      pure cfg {cudaHardwareProfile = gpu}
  | otherwise = pure cfg

-- | Compile and execute a @Janus.Tensor@ program on CUDA device 0 (creating a
-- bound OS thread and CUDA context automatically, probing 'observeGPUProfile'
-- when 'cudaHardwareProfile' is left at the static default!).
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
          cfg' <- resolveHostCUDAConfig dev cfg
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
  let cacheDir = buildCfg ^. cBuildConfigCacheDir
      semKey = cudaNodesSemKey "evalMultiTensorCUDA-v1" feats cfg dEnv hostInputs nodes
  mCached <- if cudaSingleKernel cfg then tryLoadCUDASemCache cacheDir semKey else pure Nothing
  withDeviceInputs hostInputs $ \inDevPairs ->
    withDevicePtrArray (map snd inDevPairs) $ \dInArr ->
      withDeviceOutBuffers dEnv nodes $ \outDevBufs ->
        withDevicePtrArray [d | (_, _, d) <- outDevBufs] $ \dOutArr -> do
          case mCached of
            Just (isCoop, lcfg, nScratch, cufiles) ->
              withCuDeviceArray nScratch $ \dScratch ->
                launchCachedJanusCUDA3Ptrs feats isCoop dev ctx cacheDir cufiles lcfg dInArr dScratch dOutArr
            Nothing -> do
              let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv nodes)
                  nScratch = planTotalScratchCUDA cfg (cpScratchBytes cplan)
              logRef <- newIORef []
              withCuDeviceArray nScratch $ \dScratch -> do
                let runner = mkNativeGPURunnerRecord logRef feats dev ctx buildCfg dInArr dScratch dOutArr
                runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv (map fst inDevPairs) (cpOutputList cplan) nodes cplan
              when (cudaSingleKernel cfg) $ do
                launches <- readIORef logRef
                case launches of
                  [(isCoop, lcfg, cufiles)] -> writeCUDASemCache cacheDir semKey isCoop lcfg nScratch cufiles
                  _ -> pure ()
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
          cfg' <- resolveHostCUDAConfig dev cfg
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
            let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds True "janus_tensor_kernel" kernel
             in tell [(lcfg, mBounds, src)]
        )
          { crmLaunchSingleBlock = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)],
            crmLaunchCooperative = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)]
          }
   in execWriter $
        let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv rawNode)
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
            let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds True "janus_tensor_kernel" kernel
             in tell [(lcfg, mBounds, src)]
        )
          { crmLaunchSingleBlock = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)],
            crmLaunchCooperative = \lcfg mBounds kernel ->
              let src = showJanusCUDAWithHints feats (cudaTensorSyncHints lcfg mBounds) mBounds False "janus_tensor_kernel" kernel
               in tell [(lcfg, mBounds, src)]
          }
   in execWriter $
        let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv nodes)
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
  = PreparedCUDA !ClusterPlan !Int !(Maybe SomeRawNode)

preparedBaseScratchBytes :: PreparedCUDA i a -> Int
preparedBaseScratchBytes (PreparedCUDA cplan _ _) = cpScratchBytes cplan

-- | Peak scratchpad size in bytes required by a 'PreparedCUDA' plan (including
-- cooperative grid-reduction scratch tail).
preparedCUDAScratchBytes :: PreparedCUDA i a -> Int
preparedCUDAScratchBytes (PreparedCUDA cplan coopTail _) =
  max 8 (((max 0 (cpScratchBytes cplan) + 63) `div` 64) * 64 + coopTail)

-- | Partition a 'PreparedCUDA' plan into @(preLoopPrep, loopBodyPrep)@ for
-- outer loop-invariant code motion across iterative step loops.
splitPreparedCUDAInvariant ::
  Set.Set Text.Text ->
  PreparedCUDA i a ->
  Maybe (PreparedCUDA i a, PreparedCUDA i a)
splitPreparedCUDAInvariant varIns (PreparedCUDA cplan coopTail mRoot) =
  (\(preP, loopP, _) -> (PreparedCUDA preP coopTail Nothing, PreparedCUDA loopP coopTail mRoot))
    <$> splitClusterPlanInvariant varIns cplan

-- | Optimize a 'RawNode' into a 'PreparedCUDA' plan once for a fixed
-- @(CUDACompileConfig, DimEnv)@.
prepareNodeCUDA ::
  (TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  PreparedCUDA i a
prepareNodeCUDA cfg dEnv rawNode =
  let coopTail = coopReduceScratchBytes cfg
      !cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv rawNode)
   in PreparedCUDA cplan coopTail (Just (SomeRawNode rawNode))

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
  let runner :: CUDARunnerM (Writer [(Bool, Bool, CUlaunchConfig, Maybe (Int, Int), TensorCUDAKernel JanusCUDAMCSE JanusCUDACSE)]) JanusCUDAMCSE JanusCUDACSE
      runner =
        ( mkUniformCUDARunnerM $ \lcfg mBounds kernel ->
            tell [(False, True, lcfg, mBounds, kernel)]
        )
          { crmLaunchSingleBlock = \lcfg mBounds kernel ->
              tell [(False, False, lcfg, mBounds, kernel)],
            crmLaunchCooperative = \lcfg mBounds kernel ->
              tell [(True, False, lcfg, mBounds, kernel)]
          }
      stages =
        execWriter $
          case prep of
            PreparedCUDA cplan _ mRoot ->
              runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] (maybe [] (: []) mRoot) cplan
      go [] acc =
        let launchFns = reverse acc
         in k $ \dInArr dScratch dOutArr ->
              forM_ launchFns (\fn -> fn dInArr dScratch dOutArr)
      go ((isCoop, restrict, lcfg, mBounds, kernel) : rest) acc =
        let withK = if isCoop then withJanusCUDACooperativeWithHints else withJanusCUDAWithHints
            hints = cudaTensorSyncHints lcfg mBounds
         in withK feats hints mBounds restrict dev ctx buildCfg kernel $ \launchFn ->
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
  RawNode VoidS i a ->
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
              cfg' <- resolveHostCUDAConfig dev cfg
              feats <- observeCUDAFeatures dev
              let !prep0 = prepareNodeCUDA cfg' dEnv rawNode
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
                        prepAllB0 (PreparedCUDA cplan _ _) = clusterPlanIsAllBlock0CUDA cfg' dEnv blkSz cplan
                        allB0 =
                          stSize <= blkSz
                            && diagSize <= blkSz
                            && maybe True prepAllB0 mPrePrep
                            && prepAllB0 loopPrep
                        gridBlks = if allB0 then 1 else coopMaxBlocksFor cfg'
                        lcfgCoop = mkLaunch2D gridBlks 1 blkSz 1
                        mBoundsCoop = Just (blkSz, 1)
                        mStepScalarDigs = iterStepScalarDigestsByName tNm rawNode
                        syncIter :: JanusCUDAMCSE ()
                        syncIter = if allB0 then syncBlock else syncGrid
                        execPrepKernel ::
                          PreparedCUDA i a ->
                          Map.Map Text.Text (JanusCUDACSE (Ptr Word8)) ->
                          Map.Map Digest (SomeExp JanusCUDACSE) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDACSE (Ptr Word8) ->
                          JanusCUDAMCSE ()
                        execPrepKernel (PreparedCUDA cplan _ mRoot) inMap scNodes scratchP coopReduceBuf outRaw = do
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
                                      leScalarNodes = scNodes,
                                      leSTRefs = IM.empty,
                                      leSTMTabs = IM.empty
                                    }
                            if allB0
                              then execClusterPlanGridCUDAInBlock0 CUDARunnerGeneric cfg' dEnv blkSz coopReduceBuf cplan env
                              else execClusterPlanGridCUDA CUDARunnerGeneric cfg' dEnv blkSz coopReduceBuf cplan env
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
                                    isLead = if allB0 then tid `eq` 0 else (bid `eq` 0) `land` (tid `eq` 0)
                                case mPrePrep of
                                  Just prePrep -> do
                                    let preInMap = Map.fromList [(tNm, tBoxRaw), (ctxNm, ctxRaw), (stNm, bufARaw)]
                                    execPrepKernel prePrep preInMap Map.empty scratchP coopReduceBuf bufBRaw
                                    syncIter
                                  Nothing -> pure ()
                                curRef <- newRef bufARaw
                                nxtRef <- newRef bufBRaw
                                rangeM 0 (fromIntegral nSteps :: JanusCUDACSE Int64) $ \t -> do
                                  stepScalars <- case mStepScalarDigs of
                                    Just digs ->
                                      pure (Map.fromSet (\_ -> SomeExp t) digs)
                                    Nothing -> do
                                      whenM_ isLead (JM.pokeElemOff tBoxP t 0)
                                      syncIter
                                      pure Map.empty
                                  curRaw <- readRef curRef
                                  nxtRaw <- readRef nxtRef
                                  let loopInMap = Map.fromList [(tNm, tBoxRaw), (ctxNm, ctxRaw), (stNm, curRaw)]
                                  execPrepKernel loopPrep loopInMap stepScalars scratchP coopReduceBuf nxtRaw
                                  syncIter
                                  when (diagSize > 0) $ do
                                    let nxtTyped = fromVoidPtr (toVoidPtr nxtRaw) :: JanusCUDACSE (Ptr a)
                                        rowOff = t * fromIntegral diagSize
                                    if allB0
                                      then whenM_ (tid `lt` fromIntegral diagSize) $ do
                                        v <- JM.peekElemOff nxtTyped (fromIntegral stSize + tid)
                                        JM.pokeElemOff diagsP v (rowOff + tid)
                                      else gridStride1D diagSize $ \k -> do
                                        v <- JM.peekElemOff nxtTyped (fromIntegral stSize + k)
                                        JM.pokeElemOff diagsP v (rowOff + k)
                                  writeRef curRef nxtRaw
                                  writeRef nxtRef curRaw
                        withIterKernel =
                          if allB0
                            then withJanusCUDAWithHints
                            else withJanusCUDACooperativeWithHints
                        iterHints = cudaTensorSyncHints lcfgCoop mBoundsCoop
                    withCuDeviceArray nScratch $ \dScratch ->
                      withCuDeviceArray ctxBytes $ \dCtx ->
                        withCuDeviceArray bufBytes $ \dBufA ->
                          withCuDeviceArray bufBytes $ \dBufB ->
                            withCuDeviceArray (sizeOf (0 :: Int64)) $ \dTBox ->
                              withCuDeviceArray allDiagsBytes $ \dDiags ->
                                withDevicePtrArray [dTBox, dCtx, dBufA, dBufB] $ \dInArr ->
                                  withDevicePtrArray [dDiags] $ \dOutArr ->
                                    withIterKernel feats iterHints mBoundsCoop False dev ctx buildCfg coopKernel $ \launchFn -> do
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
evalPreparedCUDAIO (PreparedCUDA cplan _ mRoot) cfg dEnv inNames inArr scratchP outArr =
  let runner = mkCUDAIORunner inArr scratchP outArr
   in runMultiClusterPlanWithRunnerWithRoots runner cfg dEnv inNames [cpRootDigest cplan] (maybe [] (: []) mRoot) cplan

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
      cplan = prepareClusterPlanCUDA cfg dEnv (optimizeToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv rawNode)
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
    go (sn@(SomeRawNode (n :: RawNode VoidS sh b)) : rest) acc =
      let nEl = max 1 (sixEvalSize dEnv (rawNodeShape n))
       in allocaAligned @b nEl $ \p -> go rest ((sn, castPtr p) : acc)

readMultiOutBuffersCUDA :: DimEnv -> [(SomeRawNode, Ptr Word8)] -> IO [SomeHostOutput]
readMultiOutBuffersCUDA dEnv =
  mapM $ \(SomeRawNode (n :: RawNode VoidS sh b), rawP) -> do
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
  let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv nodes)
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
evalMultiTensorCUDADejaFu cfg dEnv hostInputs nodes = do
  let cplan = prepareClusterPlanCUDA cfg dEnv (optimizeMultiToClusterPlan (syncCudaILPConfig cfg (cudaILPConfig cfg)) (cudaPlanConfig cfg) dEnv nodes)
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
