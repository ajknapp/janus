{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Multi-threaded CPU lowering for @Janus.Tensor@ targeting:
--
-- * Native compiled C ('JanusCMCSE' / 'LinuxX86_64CMCSE') with Argobots
--   'parallelForRangeM', thread-safe 'CmdAtomic', 'Janus.CSE', and **zero heap
--   allocation** for statically-sized graphs within budget ('withStackBytes'
--   or caller-provided scratchpad).
-- * Direct Haskell 'IO' / 'Identity' oracle execution.
-- * 'ParallelDejaFuM' concurrency verification via DejaFu!
-- * Seamless embedding inside larger Janus 'CmdJanus' programs operating on
--   'TensorView's (including zero-copy 'Janus.Data.Tensor.Tensor' adapters).
module Janus.Tensor.Lower.CPU
  ( -- * Compilation & Execution Configuration
    AssocScanMode (..),
    CompileConfig (..),
    defaultCompileConfig,
    compileConfigCacheKey,

    -- * Runtime Input Maps
    SomeTensorView (..),
    InputMap,
    emptyInputs,
    bindInput,
    bindInputView,
    HostInput (..),
    HostInputMap,
    emptyHostInputs,
    bindHostInput,

    -- * Reified Monoid Lowering & Hardware Atomics (Reused by CUDA Lowering)
    LoweredMonoid (..),
    lowerMonoidSpec,
    evalMonoidEmptyValE,
    evalMonoidCombineValE,
    monoidSpecAtomicUpdate,

    -- * Shared Expression & Index Evaluators (Reused by CUDA Lowering)
    SomeExp (..),
    SomeRef (..),
    SomeMTabPtr (..),
    SomeScalarNode (..),
    HoistedLet (..),
    HoistedReduce (..),
    LowerEnv (..),
    lookupInputPtr,
    lookupDigestPtr,
    lookupNodePtr,
    digestLayoutInfo,
    nodeLayoutInfo,
    digestPhysicalSize,
    collectExprScalarNodes,
    collectBindingsScalarNodes,
    preloadScalarNodes,
    hoistExprInvariantReduces,
    hoistBindingsInvariantReduces,
    hoistExprInvariantScalars,
    hoistBindingsInvariantScalars,
    tryEvalConstSmallTable,
    exprHasBranch,
    exprTestsIxZero,
    bindingsTestIxZero,
    peelIxZeroExpr,
    peelIxZeroBindings,
    bindingsHaveBigReduce,
    evalHoistedLetsCPU,
    evalHoistedGuardsCPU,
    hoistedReduceMentionsAnyVar,
    readNodeElemE,
    readDigestElemE,
    writeDigestElemE,
    atomicUpdateDigestElemE,
    serialUpdateDigestElemE,
    evalIxE,
    evalExprE,
    evalBinOpE,
    resolveUnOpE,
    resolveBinOpE,
    resolveCmpOpE,
    resolveCastE,
    StrictFrame (..),
    sfFst,
    sfSnd,
    SomeDynVal (..),
    CompiledExpr (..),
    runCE,
    compileIxGo,
    compileExprGo,
    compileIx1,
    compileExpr1,
    compileMonoidCombine,
    compileLoweredCombine,
    compileClusterBindings,
    compileSimpleSTStmts,
    FastSlotBuf,
    FastAct,
    withFastSlotBuf,
    writeFastSlotI,
    runFastStridedLoop,
    tryCompileFastForStridedIO,
    tryRunFastForRangeIO,
    tryRunFastClusterBindingsRangeIO,
    tryCompileFastSimpleSTStmtsIO,
    tryRunFastSimpleSTParForIO,
    tryCompileFastExpr1IO,
    tryCompileFastBoolIO,
    scalarSubE,
    lookupMTabPtr,
    writeSTRefVal,
    evalClusterBindings,
    bindRowLocalMTabs,
    compileRowLocalBindings,
    evalSTStmtE,
    evalSTStmtsWithInits,
    STLowerHooks (..),
    defaultSerialSTHooks,
    evalSTStmtWithHooks,
    evalSTStmtsWithHooks,
    evalSTStmtsWithPlan,
    constFillOfNode,
    evalLitE,
    evalSTContractUpdateGeneric,
    evalSTReduceSerial,
    stStmtsHasParallel,
    evalSTProgScalarE,
    axisStrides,
    lowerBinaryContractLoops,
    lowerBinaryContractWithFns,
    withPackedPtrs,

    -- * Direct In-Janus Lowering (CPU / Argobots / DejaFu / Embedded)
    PreparedNode,
    prepareNodeCPU,
    splitPreparedNodeInvariant,
    preparedScratchBytes,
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

    -- * Convenience Runners & C Code Inspection
    SomeSIxSpec (..),
    SomeHostOutput (..),
    unwrapHostOutput,
    evalTensorIO,
    evalTensorDejaFu,
    evalTensorC,
    evalTensorCWithTree,
    evalTensorCPortable,
    evalMultiTensorIO,
    evalMultiTensorC,
    showTensorC,
    showTensorCPortable,
  )
where

import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Complex (Complex (..))
import Data.Functor.Identity (Identity (..))
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS8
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
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, castPtr)
import qualified Foreign.Storable as FS
import Foreign.Storable (Storable (sizeOf))
import GHC.Exts
  ( Double (..),
    Double#,
    Float (..),
    Float#,
    Int (..),
    Int#,
    Int64#,
    MutableByteArray#,
    RealWorld,
    State#,
    acosDouble#,
    acosFloat#,
    asinDouble#,
    asinFloat#,
    atanDouble#,
    atanFloat#,
    cosDouble#,
    cosFloat#,
    coshDouble#,
    coshFloat#,
    divideFloat#,
    double2Float#,
    eqFloat#,
    eqInt64#,
    expDouble#,
    expFloat#,
    fabsDouble#,
    fabsFloat#,
    float2Double#,
    geFloat#,
    geInt64#,
    gtFloat#,
    gtInt64#,
    int64ToInt#,
    intToInt64#,
    isTrue#,
    leFloat#,
    leInt64#,
    logDouble#,
    logFloat#,
    ltFloat#,
    ltInt64#,
    minusFloat#,
    neFloat#,
    neInt64#,
    negateDouble#,
    negateFloat#,
    negateInt64#,
    newByteArray#,
    plusFloat#,
    plusInt64#,
    powerFloat#,
    quotInt64#,
    readDoubleArray#,
    readDoubleOffAddr#,
    readFloatArray#,
    readFloatOffAddr#,
    readInt64Array#,
    readInt64OffAddr#,
    remInt64#,
    sinDouble#,
    sinFloat#,
    sinhDouble#,
    sinhFloat#,
    sqrtDouble#,
    sqrtFloat#,
    subInt64#,
    tanDouble#,
    tanFloat#,
    tanhDouble#,
    tanhFloat#,
    timesFloat#,
    timesInt64#,
    writeDoubleArray#,
    writeDoubleOffAddr#,
    writeFloatArray#,
    writeFloatOffAddr#,
    writeInt64Array#,
    writeInt64OffAddr#,
    (**##),
    (*#),
    (*##),
    (+##),
    (-##),
    (/=#),
    (/=##),
    (/##),
    (<#),
    (<##),
    (<=#),
    (<=##),
    (==#),
    (==##),
    (>#),
    (>##),
    (>=#),
    (>=##),
  )
import GHC.IO (IO (..))
import GHC.Int (Int64 (..))
import GHC.Ptr (Ptr (..))
import GHC.TypeNats (KnownNat, natVal)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, PortableC, showJanusC, withJanusCCachedByKey)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    HardwareProfile (..),
    MathPrecisionPolicy (..),
    defaultCPUProfile,
  )
import Janus.Backend.C.CUDA.Atomic
  ( CmdAtomicAdd (..),
    CmdAtomicMinMax (..),
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64, LinuxX86_64CCSE, LinuxX86_64CMCSE)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdMem (..),
    CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
    allocaAligned,
  )
import Janus.Command.Parallel
  ( CmdParWorker,
    CmdParallel (..),
    ParallelDejaFu (..),
    runParallelDejaFuM,
  )
import Janus.Command.Parallel.SIMD (CmdParSIMD (..), CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, CmdLocalFun (..), ExpJanus, LocalArgs (..), withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpBoolCast (..), ExpFloatingCast (..), ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Math (ExpComplex (..))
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
import Janus.Expression.SpecialMath (ExpSpecialMath (..))
import Janus.Typed (JanusTyped)
import Janus.SPMD.Types (ExpPair (..), SIMDPair)
import Janus.Tensor.Algebra
  ( CmdAtomicAll,
    SomeSemiring (..),
    StandardSR,
    TensorScalar (..),
    TensorSemiring (..),
    atomicAddComplex,
    genericAtomicCAS32UpdateM,
    genericAtomicCAS64UpdateM,
    onlineLSECombine,
    onlineLSEEmpty,
    onlineLSEFinalize,
    onlineLSEInject,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    RowLocalBufSpec (..),
    RowLocalStep (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterId,
    clusterManifestOutputs,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.Fuse (FuseConfig (..), defaultFuseConfig, fuseMultiNodes, fuseNode)
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    OptBackend (..),
    SomeRawNode (..),
    defaultCPUILPConfig,
    optimizeMultiToClusterPlan,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Compile.ILP.LoopModel (solvePhase3LinalgBlockSize)
import Janus.Tensor.Compile.Layout
  ( LayoutAddrE (..),
    TensorLayout,
    decomposeFlatRowMajorM,
    evalLayoutAddrM,
    layoutIsRowMajor,
    layoutPhysicalSize,
    layoutRequiresMasking,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    TileTraversalOrder (..),
    lookupStepCPUSchedule,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ContractScratchPlan (..),
    STMTabPlan (..),
    ScheduledPlan (..),
    ScratchPolicy (..),
    SomeStage (..),
    adjustPlanForCPUScanScratch,
    analyzeSTMTabPlan,
    defaultScratchPolicy,
    planContractScratch,
    scheduleMultiNodes,
    scheduleNode,
    splitScheduledPlanInvariant,
    stMultiDirectOutMap,
    stStmtsExtraBytes,
    stageOutputs,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    CostModel (..),
    Hypergraph (..),
    IndexId,
    cpuCostModel,
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig (..), defaultPlanConfig)
import Janus.Tensor.Custom
  ( CPUKernelSIMDLowering (..),
    CPULowerCtx (..),
    HExprs (..),
    HShapes (..),
    HViews (..),
    KernelPrimSpec (..),
    ScalarPrimSpec (..),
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
    IxExpr (..),
    KernelCall (..),
    MonoidFastKind (..),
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
    ScalarCmpOp (..),
    ScalarUnOp (..),
    Tab (..),
    buildNode,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    ixExprShape,
    kernelOutDigest,
    materialize,
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkLit,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkRunSTScalar,
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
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
    IxUnit,
    SIx (..),
    evalAffineForwardOrdE,
    evalIsoOrdE,
    evalPrismForwardOrdE,
    isOrdinalIdentityIso,
    sixEvalSize,
  )
import Janus.Tensor.Lower.CPU.BLIS
  ( BLISInput (..),
    BLISOutput (..),
    TriTrans (..),
    TriUplo (..),
    WritebackMode (..),
    blisGemmUpdateGeneric,
    blisGemmUpdateSIMDWithBounds,
    blisSyrkUpdateGeneric,
    blisSyrkUpdateSIMDWithBounds,
    lowerBLISContractGenericWithIO,
    lowerBLISContractGenericWithLayouts,
    lowerBLISContractSIMDWithIO,
    lowerBLISContractSIMDWithLayouts,
    lowerBLISTraceSIMD,
    lowerBLISTraceSIMDWithIO,
    lowerTiledTransposeBatchedCPUWithIO,
    lowerTiledTransposeCPU,
    lowerTwoPassAssocScanCPU,
    readPtrWithLayout,
    withPanelBuffer,
    writePtrWithLayout,
  )
import Janus.Tensor.AD.Forward (substIxVarExpr)
import Janus.Tensor.Lower.Vectorize
  ( OuterUnswitchPlan (..),
    ReduceVecPlan (..),
    SimdReduceOp (..),
    Stencil1DMatch (..),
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
    matchTiledPermuteND,
    matchTopReduce,
    stridedPhysOrdE,
  )
import Janus.Tensor.Types (TensorView (..), mkTensorView, mkTensorViewWithDims)
import Test.DejaFu.Conc (Condition, Trace)

--------------------------------------------------------------------------------
-- 1. Compilation Configuration & Runtime Input Maps
--------------------------------------------------------------------------------

-- | Strategy for lowering 'NAssocScan' / 'ClusterAssocScan' on CPU:
--
-- * 'AssocScanAuto': uses parallel Kogge-Stone when @ccUseParallel@ is True
--   and @nElems >= ccParallelThreshold@, and the zero-scratch serial loop
--   otherwise.
-- * 'AssocScanSerial': always uses the zero-scratch serial loop.
-- * 'AssocScanKoggeStone': always uses the double-buffered Kogge-Stone prefix
--   network (dispatched via Argobots when @ccUseParallel@ is True).
data AssocScanMode
  = AssocScanAuto
  | AssocScanSerial
  | AssocScanKoggeStone
  deriving (Eq, Ord, Show)

data CompileConfig = CompileConfig
  { ccPlanConfig :: !PlanConfig,
    ccScratchPolicy :: !ScratchPolicy,
    ccParallelThreshold :: !Int,
    ccUseParallel :: !Bool,
    ccAssocScanMode :: !AssocScanMode,
    ccFuseConfig :: !FuseConfig,
    ccOptBackend :: !OptBackend,
    ccHardwareProfile :: !CPUProfile,
    ccPrecisionPolicy :: !MathPrecisionPolicy,
    ccEnableSIMD :: !Bool,
    ccEnableTiling :: !Bool,
    ccScheduleOverride :: !(Maybe ClusterSchedule)
  }

compileConfigCacheKey :: CompileConfig -> String
compileConfigCacheKey cfg =
  let pc = ccPlanConfig cfg
   in intercalate
        ","
        [ show (cmName (pcCostModel pc)),
          show (cmMemoryWeight (pcCostModel pc)),
          show (pcMaxMemoryBytes pc),
          show (pcExactThreshold pc),
          show (pcTopK pc),
          show (pcNumGreedyRestarts pc),
          show (ccScratchPolicy cfg),
          show (ccParallelThreshold cfg),
          show (ccUseParallel cfg),
          show (ccAssocScanMode cfg),
          show (ccFuseConfig cfg),
          show (ccOptBackend cfg),
          show (ccHardwareProfile cfg),
          show (ccPrecisionPolicy cfg),
          show (ccEnableSIMD cfg),
          show (ccEnableTiling cfg),
          show (ccScheduleOverride cfg)
        ]

defaultCompileConfig :: CompileConfig
defaultCompileConfig =
  CompileConfig
    { ccPlanConfig = defaultPlanConfig {pcCostModel = cpuCostModel},
      ccScratchPolicy = defaultScratchPolicy,
      ccParallelThreshold = 256,
      ccUseParallel = True,
      ccAssocScanMode = AssocScanAuto,
      ccFuseConfig = defaultFuseConfig,
      ccOptBackend = OptClassic,
      ccHardwareProfile = defaultCPUProfile,
      ccPrecisionPolicy = PrecisionRelaxedAssoc,
      ccEnableSIMD = True,
      ccEnableTiling = True,
      ccScheduleOverride = Nothing
    }

-- | Witness enabling the zero-allocation unboxed 'IO' fast-path evaluator
-- inside 'CPU.hs' without affecting C codegen or DejaFu verification.
data CPUFastIO (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  CPUFastGeneric :: CPUFastIO m e
  CPUFastIO :: CPUFastIO IO Identity

-- | Optional runtime witness of explicit x86-64 AVX2\/SSE2 SIMD capability,
-- allowing 'lowerTensorCPU' to remain polymorphic over 'CmdParWorker'
-- (including 'PortableC') while 'evalTensorC', 'evalTensorIO',
-- 'evalTensorDejaFu', and 'lowerTensorCPUSIMD' unlock BLIS AVX2 microkernels.
data CPUSIMDDict (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  NoCPUSIMD :: CPUSIMDDict m e
  HasCPUSIMD :: (CmdParSIMDWorker m e) => !(CPUFastIO m e) -> CPUSIMDDict m e

data SomeTensorView (e :: K.Type -> K.Type) where
  SomeTensorView :: (TensorScalar a) => !(TensorView e i a) -> SomeTensorView e

type InputMap e = Map.Map Text.Text (SomeTensorView e)

emptyInputs :: InputMap e
emptyInputs = Map.empty

bindInputView :: (TensorScalar a) => Text.Text -> TensorView e i a -> InputMap e -> InputMap e
bindInputView nm tv = Map.insert nm (SomeTensorView tv)

bindInput :: forall i a e. (IxSet i, TensorScalar a) => Text.Text -> e (Ptr a) -> InputMap e -> InputMap e
bindInput nm ptr = bindInputView nm (mkTensorView (six @i) ptr)

-- | Host-side typed vector input for 'evalTensorIO' / 'evalTensorC' / 'evalTensorDejaFu'.
data HostInput where
  HostInput :: (TensorScalar a) => !(SIx i) -> !(VS.Vector a) -> HostInput

type HostInputMap = Map.Map Text.Text HostInput

emptyHostInputs :: HostInputMap
emptyHostInputs = Map.empty

bindHostInput :: forall i a. (IxSet i, TensorScalar a) => Text.Text -> VS.Vector a -> HostInputMap -> HostInputMap
bindHostInput nm vec = Map.insert nm (HostInput (six @i) vec)

--------------------------------------------------------------------------------
-- 2. Runtime Lowering Environment & Packed Pointer Transport for Parallel Workers
--------------------------------------------------------------------------------

data SomeRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  SomeRef :: (TensorScalar a) => !(Ref m e a) -> SomeRef m e

data SomeMTabPtr (e :: K.Type -> K.Type) where
  SomeMTabPtr :: (TensorScalar a) => !(SIx i) -> !(e (Ptr a)) -> SomeMTabPtr e

-- | Read-only environment threaded through expression and command lowering.
data LowerEnv (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) = LowerEnv
  { leDimEnv :: !DimEnv,
    leInputs :: !(Map.Map Text.Text (e (Ptr Word8))),
    leScratch :: e (Ptr Word8),
    leSlots :: !(Map.Map Digest BufferSlot),
    leAliases :: !(Map.Map Digest Digest),
    leRootDigest :: Digest,
    leRootOut :: e (Ptr Word8),
    -- | Direct-write caller-owned output buffers for multi-output AD graphs.
    leExtraOuts :: !(Map.Map Digest (e (Ptr Word8))),
    -- | Physical N-D buffer layouts & concrete axis extents from Phase-1 MILP.
    leLayouts :: !(Map.Map Digest TensorLayout),
    leLayoutDims :: !(Map.Map Digest [Int]),
    leIxVars :: !(IM.IntMap (e Int64)),
    leScalarVars :: !(IM.IntMap (SomeExp e)),
    -- | Preloaded read-only scalar ('SIxUnit') tensor inputs and intermediates
    -- hoisted outside inner loops so 'Janus.CSE' can hoist loop-invariant
    -- expressions (e.g. RNG split keys, Adam bias-correction powers, dimensions).
    leScalarNodes :: !(Map.Map Digest (SomeExp e)),
    leSTRefs :: !(IM.IntMap (SomeRef m e)),
    leSTMTabs :: !(IM.IntMap (SomeMTabPtr e))
  }

data SomeScalarNode where
  SomeScalarNode :: (TensorScalar a) => !(RawNode IxUnit a) -> SomeScalarNode

data HoistedLet where
  HoistedLet :: (TensorScalar a) => !Int -> !(RawExpr a) -> HoistedLet

data HoistedReduce where
  HoistedReduce ::
    (TensorScalar a) =>
    !Int -> -- fresh negative scalar var ID
    !(MonoidSpec a) ->
    !(SIx r) ->
    !Int -> -- reduction index var ID
    !(RawExpr a) -> -- reduction body
    ![HoistedLet] -> -- outer-invariant ELet bindings needed before reduction (topological order)
    ![RawExpr Bool] -> -- outer-invariant guards (empty = unconditional)
    HoistedReduce

data SomeExp (e :: K.Type -> K.Type) where
  SomeExp :: (TensorScalar a) => !(e a) -> SomeExp e

lookupInputPtr ::
  forall a m e.
  (ExpJanus e, TensorScalar a) =>
  Text.Text ->
  LowerEnv m e ->
  e (Ptr a)
lookupInputPtr nm env =
  withJanusType @a @e $
    case Map.lookup nm (leInputs env) of
      Just p -> fromVoidPtr (toVoidPtr p)
      Nothing -> error ("Janus.Tensor.Lower: missing runtime input tensor " <> Text.unpack nm)

resolveEnvAlias :: Map.Map Digest Digest -> Digest -> Digest
resolveEnvAlias aliases d =
  case Map.lookup d aliases of
    Just d' | d' /= d -> resolveEnvAlias aliases d'
    _ -> d

lookupDigestPtr ::
  forall a m e.
  (ExpJanus e, TensorScalar a) =>
  Digest ->
  LowerEnv m e ->
  e (Ptr a)
lookupDigestPtr dig0 env =
  withJanusType @a @e $
    let d = resolveEnvAlias (leAliases env) dig0
     in if d == leRootDigest env
          then fromVoidPtr (toVoidPtr (leRootOut env))
          else case Map.lookup d (leExtraOuts env) of
            Just outP -> fromVoidPtr (toVoidPtr outP)
            Nothing ->
              case Map.lookup d (leSlots env) of
                Just slot ->
                  fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral (bsOffsetBytes slot))))
                Nothing ->
                  error ("Janus.Tensor.Lower: unscheduled node buffer " <> show d)

lookupNodePtr ::
  forall i a m e.
  (ExpJanus e, TensorScalar a) =>
  RawNode i a ->
  LowerEnv m e ->
  e (Ptr a)
lookupNodePtr node env =
  case node of
    NInput _ nm _ -> lookupInputPtr nm env
    NAnnotate d _ inner
      | Map.member d (leAliases env) ->
          lookupNodePtr inner env
    NReindex d (MorphIso iso) inner
      | isOrdinalIdentityIso iso && Map.member d (leAliases env) ->
          lookupNodePtr inner env
    _ -> lookupDigestPtr (rawNodeDigest node) env

-- | Pack a 'LowerEnv' into a strongly-typed 'LocalArgs' tuple for forwarding
-- into parallel BLIS / transpose workers (zero heap overhead in C codegen!).
withEnvLocalArgs ::
  forall m e r.
  (ExpJanus e) =>
  LowerEnv m e ->
  ( forall envTs.
    LocalArgs e envTs ->
    (forall m0 e0. LocalArgs e0 envTs -> LowerEnv m0 e0) ->
    r
  ) ->
  r
withEnvLocalArgs env k =
  let inputPairs = Map.toAscList (leInputs env)
      inputNames = map fst inputPairs
      extraOutPairs = Map.toAscList (leExtraOuts env)
      extraOutDigs = map fst extraOutPairs
      nExtra = length extraOutPairs
      allPtrs = leScratch env : leRootOut env : map snd extraOutPairs <> map snd inputPairs
      scalarPairs = IM.toAscList (leScalarVars env)
   in withPackedPtrsAndScalars allPtrs scalarPairs $ \(packedArgs :: LocalArgs e envTs) unpackArgs ->
        let rebuild :: forall m0 e0. LocalArgs e0 envTs -> LowerEnv m0 e0
            rebuild wArgs =
              let (wPtrs, wScalars) = unpackArgs wArgs
               in case wPtrs of
                    (wScratch : wRootOut : wRest) ->
                      let (wExtraPtrs, wInPtrs) = splitAt nExtra wRest
                       in LowerEnv
                            { leDimEnv = leDimEnv env,
                              leInputs = Map.fromList (zip inputNames wInPtrs),
                              leScratch = wScratch,
                              leSlots = leSlots env,
                              leAliases = leAliases env,
                              leRootDigest = leRootDigest env,
                              leRootOut = wRootOut,
                              leExtraOuts = Map.fromList (zip extraOutDigs wExtraPtrs),
                              leLayouts = leLayouts env,
                              leLayoutDims = leLayoutDims env,
                              leIxVars = IM.empty,
                              leScalarVars = wScalars,
                              leScalarNodes = Map.empty,
                              leSTRefs = IM.empty,
                              leSTMTabs = IM.empty
                            }
                    _ -> error "withEnvLocalArgs: packed pointer unpack mismatch"
         in k packedArgs rebuild

withPackedPtrsAndScalars ::
  forall e r.
  (ExpJanus e) =>
  [e (Ptr Word8)] ->
  [(Int, SomeExp e)] ->
  ( forall ts.
    LocalArgs e ts ->
    (forall e0. LocalArgs e0 ts -> ([e0 (Ptr Word8)], IM.IntMap (SomeExp e0))) ->
    r
  ) ->
  r
withPackedPtrsAndScalars [] [] k = k LANil (const ([], IM.empty))
withPackedPtrsAndScalars (p : ps) ss k =
  withJanusType @(Ptr Word8) @e $
    withPackedPtrsAndScalars ps ss $ \rest unpackRest ->
      k
        (LACons p rest)
        (\(LACons p0 r0) -> let (ps0, ss0) = unpackRest r0 in (p0 : ps0, ss0))
withPackedPtrsAndScalars [] ((vid, SomeExp (sv :: e a)) : ss) k =
  withJanusType @a @e $
    withPackedPtrsAndScalars [] ss $ \rest unpackRest ->
      k
        (LACons sv rest)
        (\(LACons s0 r0) -> let (ps0, ss0) = unpackRest r0 in (ps0, IM.insert vid (SomeExp s0) ss0))

-- | Pack an arbitrary list of @e (Ptr Word8)@ into a strongly-typed 'LocalArgs'
-- tuple for zero-overhead passing into Argobots 'parallelForRangeM' workers!
withPackedPtrs ::
  forall e r.
  (ExpJanus e) =>
  [e (Ptr Word8)] ->
  ( forall ts.
    LocalArgs e ts ->
    (forall e0. LocalArgs e0 ts -> [e0 (Ptr Word8)]) ->
    r
  ) ->
  r
withPackedPtrs [] k = k LANil (const [])
withPackedPtrs (p : ps) k =
  withJanusType @(Ptr Word8) @e $
    withPackedPtrs ps $ \rest unpackRest ->
      k (LACons p rest) (\(LACons p0 r0) -> p0 : unpackRest r0)

--------------------------------------------------------------------------------
-- 3. Shared Polymorphic Expression & Index Evaluators (CPU & CUDA!)
--------------------------------------------------------------------------------

-- | Strict heterogeneous environment frame for staged expression evaluation.
data StrictFrame r a = StrictFrame !r !a

{-# INLINE sfFst #-}
sfFst :: StrictFrame r a -> r
sfFst (StrictFrame r _) = r

{-# INLINE sfSnd #-}
sfSnd :: StrictFrame r a -> a
sfSnd (StrictFrame _ a) = a

-- | Existentially-typed dynamic scalar variable getter over runtime frame @r@.
data SomeDynVal r (e :: K.Type -> K.Type) where
  SomeDynVal :: (TensorScalar b) => !(r -> e b) -> SomeDynVal r e

-- | Staged expression representation distinguishing purely functional arithmetic
-- subtrees ('CEPure', zero monadic binds) from effectful\/memory\/let subtrees
-- ('CEMonadic'). Preserves exact evaluation order and C\/CUDA codegen while
-- eliminating per-cell AST traversal, 'eqT' dispatch, 'Map.lookup', and
-- 'IntMap' churn on 'IO' and 'CUDAIOM'.
data CompiledExpr (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) r a
  = CEPure !(r -> e a)
  | CEMonadic !(r -> m (e a))

{-# INLINE runCE #-}
runCE :: (Applicative m) => CompiledExpr m e r a -> r -> m (e a)
runCE (CEPure f) = \r -> pure (f r)
runCE (CEMonadic m) = m

{-# INLINE mapCE #-}
mapCE :: (Monad m) => (e a -> e b) -> CompiledExpr m e r a -> CompiledExpr m e r b
mapCE f (CEPure gx) = CEPure (\r -> f (gx r))
mapCE f (CEMonadic mx) = CEMonadic (\r -> mx r >>= \vx -> pure (f vx))

{-# INLINE combineCE2 #-}
combineCE2 ::
  (Monad m) =>
  (e a -> e b -> e c) ->
  CompiledExpr m e r a ->
  CompiledExpr m e r b ->
  CompiledExpr m e r c
combineCE2 f (CEPure gx) (CEPure gy) = CEPure (\r -> f (gx r) (gy r))
combineCE2 f (CEPure gx) (CEMonadic my) = CEMonadic (\r -> my r >>= \vy -> pure (f (gx r) vy))
combineCE2 f (CEMonadic mx) (CEPure gy) = CEMonadic (\r -> mx r >>= \vx -> pure (f vx (gy r)))
combineCE2 f (CEMonadic mx) (CEMonadic my) = CEMonadic (\r -> do vx <- mx r; vy <- my r; pure (f vx vy))

{-# INLINE combineCE3 #-}
combineCE3 ::
  (Monad m) =>
  (e a -> e b -> e c -> e d) ->
  CompiledExpr m e r a ->
  CompiledExpr m e r b ->
  CompiledExpr m e r c ->
  CompiledExpr m e r d
combineCE3 f (CEPure ga) (CEPure gb) (CEPure gc) = CEPure (\r -> f (ga r) (gb r) (gc r))
combineCE3 f ca cb cc =
  let !ma = runCE ca
      !mb = runCE cb
      !mc = runCE cc
   in CEMonadic (\r -> do va <- ma r; vb <- mb r; vc <- mc r; pure (f va vb vc))

data CompiledHArgs (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) r (ts :: [K.Type])
  = CHAPure !(r -> HExprs e ts)
  | CHAMonadic !(r -> m (HExprs e ts))

-- | Compile a structured 'IxExpr' into a staged evaluator over runtime frame @r@,
-- resolving all static shapes ('sixEvalSize') and index-variable bindings ONCE.
{-# INLINABLE compileIxGo #-}
{-# SPECIALIZE compileIxGo :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> IxExpr i -> CompiledExpr IO Identity r Int64 #-}
compileIxGo ::
  forall m e r i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  IxExpr i ->
  CompiledExpr m e r Int64
compileIxGo env dynIx dynSc = go
  where
    dEnv = leDimEnv env
    go :: forall k. IxExpr k -> CompiledExpr m e r Int64
    go = \case
      RIxVar v _ ->
        case IM.lookup v dynIx of
          Just getV -> CEPure getV
          Nothing ->
            case IM.lookup v (leIxVars env) of
              Just x -> CEPure (\_ -> x)
              Nothing -> error ("compileIxGo: unbound index variable " <> show v)
      RIxConst c _ ->
        let !vc = fromIntegral c :: e Int64
         in CEPure (\_ -> vc)
      RIxPair a b ->
        let !sb = fromIntegral (sixEvalSize dEnv (ixExprShape b)) :: e Int64
         in combineCE2 (\oa ob -> oa * sb + ob) (go a) (go b)
      RIxFst p ->
        case ixExprShape p of
          SIxProd _ sb ->
            let !nb = fromIntegral (max 1 (sixEvalSize dEnv sb)) :: e Int64
             in mapCE (\op -> op `quotient` nb) (go p)
      RIxSnd p ->
        case ixExprShape p of
          SIxProd _ sb ->
            let !nb = fromIntegral (max 1 (sixEvalSize dEnv sb)) :: e Int64
             in mapCE (\op -> op `remainder` nb) (go p)
      RIxInL _ a -> go a
      RIxInR sa b ->
        let !off = fromIntegral (sixEvalSize dEnv sa) :: e Int64
         in mapCE (\ob -> off + ob) (go b)
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso iso a -> mapCE (evalIsoOrdE dEnv iso) (go a)
      RIxApplyPrism pr a -> mapCE (evalPrismForwardOrdE dEnv pr) (go a)
      RIxFromOrd _ expr -> compileExprGo env dynIx dynSc expr

-- | Return 'True' iff evaluating an expression speculatively inside an
-- 'ESelect' branch could perform an out-of-bounds indexed memory load (via
-- 'RIxFromOrd'), trap on integer division, or launch a nested reduction/loop
-- ('EReduce'/'ERunSTScalar'/'EIf'/'EGuardedAffine'). Memoized in O(|V| + |E|).
exprNeedsShortCircuit :: RawExpr a -> Bool
exprNeedsShortCircuit root = fst (runState (go root) Set.empty)
  where
    go :: RawExpr b -> State (Set.Set Digest) Bool
    go expr = do
      let d = rawExprDigest expr
      seen <- gets (Set.member d)
      if seen
        then pure False
        else do
          modify' (Set.insert d)
          case expr of
            ELit {} -> pure False
            EScalarVar {} -> pure False
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure False
            EUnOp _ _ x -> go x
            EBinOp _ BQuot _ _ -> pure True
            EBinOp _ BRem _ _ -> pure True
            EBinOp _ _ x y -> orM (go x) (go y)
            ECmp _ _ x y -> orM (go x) (go y)
            ESelect _ c t f -> orM (go c) (orM (go t) (go f))
            EIf {} -> pure True
            ELet _ _ rhs body -> orM (go rhs) (go body)
            ECast _ x -> go x
            ERealPart _ x -> go x
            EImagPart _ x -> go x
            EMkComplex _ r i -> orM (go r) (go i)
            EIndex _ _ ix -> if ixHasFromOrd ix then pure True else goIx ix
            EReduce {} -> pure True
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> go x
            EReadSTRef {} -> pure False
            EReadMTab _ _ _ ix -> if ixHasFromOrd ix then pure True else goIx ix
            ERunSTScalar {} -> pure True
            EGuardedAffine {} -> pure True

    orM :: State (Set.Set Digest) Bool -> State (Set.Set Digest) Bool -> State (Set.Set Digest) Bool
    orM ma mb = do
      a <- ma
      if a then pure True else mb

    goIx :: IxExpr k -> State (Set.Set Digest) Bool
    goIx = \case
      RIxPair a b -> orM (goIx a) (goIx b)
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> go e
      _ -> pure False

    ixHasFromOrd :: IxExpr k -> Bool
    ixHasFromOrd = \case
      RIxFromOrd {} -> True
      RIxPair a b -> ixHasFromOrd a || ixHasFromOrd b
      RIxFst p -> ixHasFromOrd p
      RIxSnd p -> ixHasFromOrd p
      RIxInL _ a -> ixHasFromOrd a
      RIxInR _ b -> ixHasFromOrd b
      RIxTag _ a -> ixHasFromOrd a
      RIxUntag a -> ixHasFromOrd a
      RIxApplyIso _ a -> ixHasFromOrd a
      RIxApplyPrism _ a -> ixHasFromOrd a
      _ -> False

    goH :: HExprArgs ts -> State (Set.Set Digest) Bool
    goH HANil = pure False
    goH (HACons e rest) = orM (go e) (goH rest)

-- | Compile a 'RawExpr a' into a staged evaluator over runtime frame @r@,
-- resolving all operator\/cast 'eqT' checks, buffer pointers, layouts, scalar
-- preloads, 'MTab' pointers, 'STRef' handles, and static shapes ONCE.
{-# INLINABLE compileExprGo #-}
{-# SPECIALIZE compileExprGo :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> RawExpr a -> CompiledExpr IO Identity r a #-}
compileExprGo ::
  forall m e r a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  RawExpr a ->
  CompiledExpr m e r a
compileExprGo env dynIx dynSc = \case
  ELit _ v ->
    let !litV = evalLitE @e v
     in CEPure (\_ -> litV)
  EScalarVar _ vid _ ->
    case IM.lookup vid dynSc of
      Just (SomeDynVal (getV :: r -> e b)) ->
        case eqT @a @b of
          Just Refl -> CEPure getV
          Nothing -> error "compileExprGo: scalar variable type mismatch"
      Nothing ->
        case IM.lookup vid (leScalarVars env) of
          Just (SomeExp (v :: e b)) ->
            case eqT @a @b of
              Just Refl -> CEPure (\_ -> v)
              Nothing -> error "compileExprGo: scalar variable type mismatch"
          Nothing -> error ("compileExprGo: unbound scalar variable " <> show vid)
  EOrd _ ix -> compileIxGo env dynIx dynSc ix
  EShapeSize _ sh ->
    let !sz = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
     in CEPure (\_ -> sz)
  EUnOp _ op x ->
    let !fOp = resolveUnOpE @e op
     in mapCE fOp (compileExprGo env dynIx dynSc x)
  EBinOp _ op x y ->
    let !fOp = resolveBinOpE @e op
     in combineCE2 fOp (compileExprGo env dynIx dynSc x) (compileExprGo env dynIx dynSc y)
  ECmp _ op x y ->
    let !fOp = resolveCmpOpE @e op
     in combineCE2 fOp (compileExprGo env dynIx dynSc x) (compileExprGo env dynIx dynSc y)
  ESelect _ c t f ->
    withJanusType @a @e $
      withJanusType @Bool @e $
        let !cc = compileExprGo env dynIx dynSc c
            !ct = compileExprGo env dynIx dynSc t
            !cf = compileExprGo env dynIx dynSc f
         in if exprNeedsShortCircuit t || exprNeedsShortCircuit f
              then
                let !fc = runCE cc
                    !ft = runCE ct
                    !ff = runCE cf
                    !z = scalarZeroE (Proxy @a) :: e a
                 in CEMonadic $ \r -> do
                      vc <- fc r
                      resRef <- newRef z
                      ifThenElseM_
                        vc
                        (ft r >>= writeRef resRef)
                        (ff r >>= writeRef resRef)
                      readRef resRef
              else combineCE3 ifThenElse cc ct cf
  EIf _ c t f ->
    withJanusType @a @e $
      withJanusType @Bool @e $
        let !fc = runCE (compileExprGo env dynIx dynSc c)
            !ft = runCE (compileExprGo env dynIx dynSc t)
            !ff = runCE (compileExprGo env dynIx dynSc f)
            !z = scalarZeroE (Proxy @a) :: e a
         in CEMonadic $ \r -> do
              vc <- fc r
              resRef <- newRef z
              ifThenElseM_
                vc
                (ft r >>= writeRef resRef)
                (ff r >>= writeRef resRef)
              readRef resRef
  ELet _ vid (rhs :: RawExpr b) body ->
    withJanusType @b @e $
      let !cRhs = compileExprGo env dynIx dynSc rhs
          !dynIx' = IM.map (. sfFst) dynIx
          !dynSc' = IM.insert vid (SomeDynVal sfSnd) (IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc)
          !cBody = compileExprGo env dynIx' dynSc' body
       in case (cRhs, cBody) of
            (CEPure fRhs, CEPure fBody) ->
              CEMonadic $ \r -> do
                vBound <- letM (fRhs r)
                pure (fBody (StrictFrame r vBound))
            (CEPure fRhs, CEMonadic mBody) ->
              CEMonadic $ \r -> do
                vBound <- letM (fRhs r)
                mBody (StrictFrame r vBound)
            (CEMonadic mRhs, CEPure fBody) ->
              CEMonadic $ \r -> do
                val <- mRhs r
                vBound <- letM val
                pure (fBody (StrictFrame r vBound))
            (CEMonadic mRhs, CEMonadic mBody) ->
              CEMonadic $ \r -> do
                val <- mRhs r
                vBound <- letM val
                mBody (StrictFrame r vBound)
  ECast _ x ->
    let !fCast = resolveCastE @e
     in mapCE fCast (compileExprGo env dynIx dynSc x)
  ERealPart _ x ->
    let !fRe = resolveRealPartE @e
     in mapCE fRe (compileExprGo env dynIx dynSc x)
  EImagPart _ x ->
    let !fIm = resolveImagPartE @e
     in mapCE fIm (compileExprGo env dynIx dynSc x)
  EMkComplex _ reE imE ->
    let !fMk = resolveMkComplexE @e
     in combineCE2 fMk (compileExprGo env dynIx dynSc reE) (compileExprGo env dynIx dynSc imE)
  EIndex _ node ix ->
    withJanusType @a @e $
      let !cIx = compileIxGo env dynIx dynSc ix
          !cachedScalar =
            case rawNodeShape node of
              SIxUnit ->
                case Map.lookup (rawNodeDigest node) (leScalarNodes env) of
                  Just (SomeExp (v :: e b)) | Just Refl <- eqT @a @b -> Just v
                  _ -> Nothing
              _ -> Nothing
       in case cachedScalar of
            Just v ->
              case cIx of
                CEPure _ -> CEPure (\_ -> v)
                CEMonadic mIx -> CEMonadic (\r -> mIx r >> pure v)
            Nothing ->
              let !ptr = lookupNodePtr node env
                  !mLay = nodeLayoutInfo env node
               in case mLay of
                    Nothing ->
                      case cIx of
                        CEPure fIx -> CEMonadic (\r -> peekElemOff ptr (fIx r))
                        CEMonadic mIx -> CEMonadic (\r -> mIx r >>= peekElemOff ptr)
                    Just layInfo ->
                      let !rd = readPtrWithLayout (Just layInfo) ptr
                       in case cIx of
                            CEPure fIx -> CEMonadic (\r -> rd (fIx r))
                            CEMonadic mIx -> CEMonadic (\r -> mIx r >>= rd)
  EReduce _ mon s v body ->
    let dEnv = leDimEnv env
        !nInt = sixEvalSize dEnv s
        !dynIx' = IM.insert v sfSnd (IM.map (. sfFst) dynIx)
        !dynSc' = IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc
        !fBody = runCE (compileExprGo env dynIx' dynSc' body)
     in case msFastKind mon of
          MonoidFastLogAddExp
            | nInt > 0, Just Refl <- eqT @a @Float ->
                CEMonadic (\r -> evalPeeledLSEWith @Float nInt (\i -> fBody (StrictFrame r i)))
            | nInt > 0, Just Refl <- eqT @a @Double ->
                CEMonadic (\r -> evalPeeledLSEWith @Double nInt (\i -> fBody (StrictFrame r i)))
          _ ->
            case lowerMonoidSpec mon of
              LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
                withJanusType @acc @e $
                  let !n = fromIntegral nInt :: e Int64
                      !combFn = compileLoweredCombine dEnv mon combineM
                   in CEMonadic $ \r -> do
                        accRef <- emptyM dEnv >>= newRef
                        rangeM 0 n $ \i -> do
                          val <- fBody (StrictFrame r i)
                          cur <- readRef accRef
                          inj <- injectM dEnv val
                          nxt <- combFn cur inj
                          writeRef accRef nxt
                        fin <- readRef accRef
                        finalizeM dEnv fin
  EScalarPrim _ spec args ->
    case compileHArgs args of
      CHAPure fArgs -> CEPure (\r -> spLower spec (fArgs r))
      CHAMonadic mArgs -> CEMonadic (\r -> spLower spec <$> mArgs r)
  EAnnotate _ _ x -> compileExprGo env dynIx dynSc x
  EReadSTRef _ rid ->
    withJanusType @a @e $
      case IM.lookup rid (leSTRefs env) of
        Just (SomeRef (ref :: Ref m e b)) ->
          case eqT @a @b of
            Just Refl -> CEMonadic (\_ -> readRef ref)
            Nothing -> error "compileExprGo: STRef type mismatch"
        Nothing -> error ("compileExprGo: unbound STRef " <> show rid)
  EReadMTab _ tid _ ix ->
    withJanusType @a @e $
      case IM.lookup tid (leSTMTabs env) of
        Just (SomeMTabPtr _ (ptr :: e (Ptr b))) ->
          case eqT @a @b of
            Just Refl ->
              case compileIxGo env dynIx dynSc ix of
                CEPure fIx -> CEMonadic (\r -> peekElemOff ptr (fIx r))
                CEMonadic mIx -> CEMonadic (\r -> mIx r >>= peekElemOff ptr)
            Nothing -> error "compileExprGo: MTab type mismatch"
        Nothing -> error ("compileExprGo: unbound MTab " <> show tid)
  ERunSTScalar _ prog ->
    CEMonadic $ \r ->
      let env' =
            env
              { leIxVars = IM.union (IM.map ($ r) dynIx) (leIxVars env),
                leScalarVars = IM.union (IM.map (\(SomeDynVal g) -> SomeExp (g r)) dynSc) (leScalarVars env)
              }
       in evalSTProgScalarE env' prog
  EGuardedAffine _ aff ix dv body ->
    withJanusType @a @e $
      withJanusType @Bool @e $
        let dEnv = leDimEnv env
            !fIx = runCE (compileIxGo env dynIx dynSc ix)
            !dynIx' = IM.insert dv sfSnd (IM.map (. sfFst) dynIx)
            !dynSc' = IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc
            !fBody = runCE (compileExprGo env dynIx' dynSc' body)
            !z = scalarZeroE (Proxy @a) :: e a
         in CEMonadic $ \r -> do
              srcOrd <- fIx r
              let (inB, dstOrd) = evalAffineForwardOrdE dEnv aff srcOrd
              resRef <- newRef z
              whenM_ inB $ do
                v <- fBody (StrictFrame r dstOrd)
                writeRef resRef v
              readRef resRef
  where
    compileHArgs :: HExprArgs ts -> CompiledHArgs m e r ts
    compileHArgs HANil = CHAPure (\_ -> HENil)
    compileHArgs (HACons e rest) =
      case (compileExprGo env dynIx dynSc e, compileHArgs rest) of
        (CEPure fe, CHAPure fr) -> CHAPure (\r -> HECons (fe r) (fr r))
        (ce, cr) ->
          let !me = runCE ce
              !mr = case cr of
                CHAPure fr -> \r -> pure (fr r)
                CHAMonadic m -> m
           in CHAMonadic (\r -> HECons <$> me r <*> mr r)

-- | Convenience wrapper compiling a single-index-variable 'IxExpr' into
-- @e Int64 -> m (e Int64)@.
{-# INLINABLE compileIx1 #-}
compileIx1 ::
  forall m e i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  Int ->
  IxExpr i ->
  (e Int64 -> m (e Int64))
compileIx1 env ixVar ix = runCE (compileIxGo env (IM.singleton ixVar id) IM.empty ix)

-- | Convenience wrapper compiling a single-index-variable 'RawExpr a' into
-- @e Int64 -> m (e a)@.
{-# INLINABLE compileExpr1 #-}
compileExpr1 ::
  forall m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  Int ->
  RawExpr a ->
  (e Int64 -> m (e a))
compileExpr1 env ixVar expr = runCE (compileExprGo env (IM.singleton ixVar id) IM.empty expr)

-- | Evaluate a structured 'IxExpr' into its flat row-major @e Int64@ ordinal.
{-# INLINABLE evalIxE #-}
evalIxE ::
  forall m e i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IxExpr i ->
  m (e Int64)
evalIxE env ix = runCE (compileIxGo env IM.empty IM.empty ix) ()

-- | Evaluate a 'RawExpr a' into a Janus expression @e a@ inside any 'CmdJanus'
-- backend (CPU C, IO, ParallelDejaFu, CUDA C++, CUDAIO, CUDADejaFu!).
{-# INLINABLE evalExprE #-}
evalExprE ::
  forall m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  RawExpr a ->
  m (e a)
evalExprE env expr = runCE (compileExprGo env IM.empty IM.empty expr) ()

-- | Element-0-peeled, branchless, single-@exp@ online LogSumExp reduction
-- taking a pre-compiled element evaluator @evalAt :: e Int64 -> m (e a)@.
{-# INLINABLE evalPeeledLSEWith #-}
evalPeeledLSEWith ::
  forall a m e.
  ( CmdJanus m e,
    TensorScalar a,
    Floating (e a),
    ExpOrd e a,
    ExpEq e a
  ) =>
  Int ->
  (e Int64 -> m (e a)) ->
  m (e a)
evalPeeledLSEWith nInt evalAt =
  withJanusType @a @e $
    withJanusType @Bool @e $ do
      v0 <- evalAt 0
      if nInt <= 1
        then pure v0
        else do
          mRef <- newRef v0
          sRef <- newRef (1 :: e a)
          rangeHintM (LoopHint (Just 4) True 1) 1 (fromIntegral nInt) $ \i -> do
            val <- evalAt i
            m <- readRef mRef
            s <- readRef sRef
            ge1 <- letM (m `ge` val)
            m' <- letM (ifThenElse ge1 m val)
            d <- letM (ifThenElse (m `eq` val) 0 (ifThenElse ge1 (val - m) (m - val)))
            w <- letM (exp d)
            s' <- letM (ifThenElse ge1 (s + w) (s * w + 1))
            writeRef mRef m'
            writeRef sRef s'
          mFin <- readRef mRef
          sFin <- readRef sRef
          pure (mFin + log sFin)

-- | Element-0-peeled, branchless, single-@exp@ online LogSumExp reduction.
-- Eliminates the @SIMDPair@ struct, empty-accumulator branches, and the second
-- @exp()@ call per element while staying warp-convergent on GPU and @-inf@/@NaN@-safe.
{-# INLINABLE evalPeeledLSE #-}
evalPeeledLSE ::
  forall a m e.
  ( CmdJanus m e,
    CmdStackArray m e,
    ExpPair e,
    ExpSpecialMath e Float,
    ExpSpecialMath e Double,
    TensorScalar a,
    Floating (e a),
    ExpOrd e a,
    ExpEq e a
  ) =>
  DimEnv ->
  Int ->
  Int ->
  RawExpr a ->
  LowerEnv m e ->
  m (e a)
evalPeeledLSE _ nInt v body env =
  evalPeeledLSEWith @a nInt (compileExpr1 env v body)

-- | Collect all read-only scalar ('SIxUnit') tensor nodes referenced by a
-- 'RawExpr' in strictly @O(|DAG|)@ time (memoized by 'rawExprDigest').
collectExprScalarNodes :: Set.Set Digest -> RawExpr a -> Map.Map Digest SomeScalarNode
collectExprScalarNodes exclude root = snd (goExpr (Set.empty, Map.empty) root)
  where
    goIx :: (Set.Set Digest, Map.Map Digest SomeScalarNode) -> IxExpr k -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
    goIx acc = \case
      RIxPair a b -> goIx (goIx acc a) b
      RIxFst p -> goIx acc p
      RIxSnd p -> goIx acc p
      RIxInL _ a -> goIx acc a
      RIxInR _ b -> goIx acc b
      RIxTag _ a -> goIx acc a
      RIxUntag a -> goIx acc a
      RIxApplyIso _ a -> goIx acc a
      RIxApplyPrism _ a -> goIx acc a
      RIxFromOrd _ e -> goExpr acc e
      _ -> acc

    goHArgs :: (Set.Set Digest, Map.Map Digest SomeScalarNode) -> HExprArgs ts -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
    goHArgs acc HANil = acc
    goHArgs acc (HACons e rest) = goHArgs (goExpr acc e) rest

    goExpr :: (Set.Set Digest, Map.Map Digest SomeScalarNode) -> RawExpr b -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
    goExpr acc@(seen, out) expr
      | Set.member ed seen = acc
      | otherwise =
          let acc0 = (Set.insert ed seen, out)
           in case expr of
                EOrd _ ix -> goIx acc0 ix
                EUnOp _ _ x -> goExpr acc0 x
                EBinOp _ _ x y -> goExpr (goExpr acc0 x) y
                ECmp _ _ x y -> goExpr (goExpr acc0 x) y
                ESelect _ c t f -> goExpr (goExpr (goExpr acc0 c) t) f
                EIf _ c t f -> goExpr (goExpr (goExpr acc0 c) t) f
                ELet _ _ rhs body -> goExpr (goExpr acc0 rhs) body
                ECast _ x -> goExpr acc0 x
                ERealPart _ x -> goExpr acc0 x
                EImagPart _ x -> goExpr acc0 x
                EMkComplex _ r i -> goExpr (goExpr acc0 r) i
                EIndex _ node ix ->
                  let (seen1, out1) = goIx acc0 ix
                      d = rawNodeDigest node
                   in case rawNodeShape node of
                        SIxUnit | not (Set.member d exclude) -> (seen1, Map.insert d (SomeScalarNode node) out1)
                        _ -> (seen1, out1)
                EReduce _ _ _ _ body -> goExpr acc0 body
                EScalarPrim _ _ args -> goHArgs acc0 args
                EAnnotate _ _ x -> goExpr acc0 x
                EReadMTab _ _ _ ix -> goIx acc0 ix
                EGuardedAffine _ _ ix _ body -> goExpr (goIx acc0 ix) body
                _ -> acc0
      where
        ed = rawExprDigest expr

collectBindingsScalarNodes :: Set.Set Digest -> [SomeClusterBinding] -> Map.Map Digest SomeScalarNode
collectBindingsScalarNodes exclude =
  foldl
    (\acc (SomeClusterBinding _ _ _ _ _ expr) -> Map.union acc (collectExprScalarNodes exclude expr))
    Map.empty

nodeBufferPresentInEnv :: LowerEnv m e -> RawNode i a -> Bool
nodeBufferPresentInEnv env = \case
  NInput _ nm _ -> Map.member nm (leInputs env)
  NAnnotate d _ inner | Map.member d (leAliases env) -> nodeBufferPresentInEnv env inner
  NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && Map.member d (leAliases env) -> nodeBufferPresentInEnv env inner
  node ->
    let d = resolveEnvAlias (leAliases env) (rawNodeDigest node)
     in d == leRootDigest env
          || Map.member d (leExtraOuts env)
          || Map.member d (leSlots env)

-- | Preload read-only 'SIxUnit' scalar tensor elements into 'leScalarNodes'
-- once before entering a hot loop so 'Janus.CSE' can hoist loop-invariant math.
preloadScalarNodes ::
  forall m e.
  (CmdJanus m e, ExpPair e) =>
  Map.Map Digest SomeScalarNode ->
  LowerEnv m e ->
  m (LowerEnv m e)
preloadScalarNodes sNodes env
  | Map.null sNodes = pure env
  | otherwise = go (Map.toAscList sNodes) env
  where
    go [] curEnv = pure curEnv
    go ((dig, SomeScalarNode (nd :: RawNode IxUnit b)) : rest) curEnv
      | Map.member dig (leScalarNodes curEnv) = go rest curEnv
      | not (nodeBufferPresentInEnv curEnv nd) = go rest curEnv
      | otherwise =
          withJanusType @b @e $ do
            v <- readPtrWithLayout (nodeLayoutInfo curEnv nd) (lookupNodePtr nd curEnv) 0
            go rest (curEnv {leScalarNodes = Map.insert dig (SomeExp v) (leScalarNodes curEnv)})

data SomeRawExpr where
  SomeRawExpr :: (TensorScalar a) => !(RawExpr a) -> SomeRawExpr

-- | Whether any expression in @bs@ contains an 'EReduce' of size @>= minSz@
-- anywhere in its DAG (including inside 'EIf' \/ 'ESelect' branches).
bindingsHaveBigReduce :: DimEnv -> Int -> [SomeClusterBinding] -> Bool
bindingsHaveBigReduce dEnv minSz =
  any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasReduceMin dEnv minSz e)

exprHasReduceMin :: DimEnv -> Int -> RawExpr a -> Bool
exprHasReduceMin dEnv minSz r0 = fst (scanExpr Set.empty r0)
  where
    scanH :: Set.Set Digest -> HExprArgs ts -> (Bool, Set.Set Digest)
    scanH s HANil = (False, s)
    scanH s (HACons e rest) =
      let (b1, s1) = scanExpr s e
       in if b1 then (True, s1) else scanH s1 rest
    scanExpr :: Set.Set Digest -> RawExpr b -> (Bool, Set.Set Digest)
    scanExpr s expr
      | Set.member ed s = (False, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                EReduce _ _ rSh _ body
                  | sixEvalSize dEnv rSh >= minSz -> (True, s0)
                  | otherwise -> scanExpr s0 body
                EUnOp _ _ x -> scanExpr s0 x
                EBinOp _ _ x y -> let (b1, s1) = scanExpr s0 x in if b1 then (True, s1) else scanExpr s1 y
                ECmp _ _ x y -> let (b1, s1) = scanExpr s0 x in if b1 then (True, s1) else scanExpr s1 y
                ESelect _ c t f ->
                  let (b1, s1) = scanExpr s0 c
                   in if b1 then (True, s1) else let (b2, s2) = scanExpr s1 t in if b2 then (True, s2) else scanExpr s2 f
                EIf _ c t f ->
                  let (b1, s1) = scanExpr s0 c
                   in if b1 then (True, s1) else let (b2, s2) = scanExpr s1 t in if b2 then (True, s2) else scanExpr s2 f
                ELet _ _ r b -> let (b1, s1) = scanExpr s0 r in if b1 then (True, s1) else scanExpr s1 b
                ECast _ x -> scanExpr s0 x
                ERealPart _ x -> scanExpr s0 x
                EImagPart _ x -> scanExpr s0 x
                EMkComplex _ r i -> let (b1, s1) = scanExpr s0 r in if b1 then (True, s1) else scanExpr s1 i
                EScalarPrim _ _ args -> scanH s0 args
                EAnnotate _ _ x -> scanExpr s0 x
                _ -> (False, s0)
      where
        ed = rawExprDigest expr

-- | Shared state for alpha-canonicalized 'EReduce' hoisting across one or more
-- expressions / cluster bindings.
type HoistState =
  ( Int, -- next fresh negative scalar var ID
    [HoistedReduce], -- accumulated hoisted reduces (reverse order)
    Map.Map (Digest, [Digest]) Int -- (alpha-canon reduce digest, guard digests) -> vid
  )

type HoistMemoMap = Map.Map (Digest, IS.IntSet, [Digest]) SomeRawExpr

hoistExprInState ::
  forall a.
  (TensorScalar a) =>
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  IS.IntSet -> -- currently in-scope outer-invariant scalar vars
  [(Int, HoistedLet)] -> -- currently in-scope outer-invariant ELet bindings (newest first)
  RawExpr a ->
  State HoistState (RawExpr a)
hoistExprInState dEnv outerIxVar outerElems initInvVars initInvLets rootExpr =
  if not (exprHasReduceMin dEnv 16 rootExpr)
    then pure rootExpr
    else evalMemo rootExpr
  where
    evalMemo :: RawExpr a -> State HoistState (RawExpr a)
    evalMemo e0 = do
      st0 <- gets id
      let (res, (st1, _)) = runState (go initInvVars initInvLets [] e0) (st0, Map.empty)
      modify' (const st1)
      pure res

    -- Whether an EIf condition cleanly partitions [0, outerElems) so BOTH
    -- branches are guaranteed to execute for at least one outer iteration.
    isDomainPartitionCond :: RawExpr Bool -> Bool
    isDomainPartitionCond cond
      | outerIxVar == -1 || outerElems < 2 || outerElems > 16 = False
      | otherwise = case cond of
          ECmp _ op (EOrd _ (RIxVar v _)) (ELit _ k)
            | v == outerIxVar -> checkOp op k
          ECmp _ op (ELit _ k) (EOrd _ (RIxVar v _))
            | v == outerIxVar -> checkOp (flipCmp op) k
          _ -> False
      where
        n = fromIntegral outerElems :: Int64
        flipCmp = \case
          CEq -> CEq
          CNe -> CNe
          CLt -> CGt
          CLe -> CGe
          CGt -> CLt
          CGe -> CLe
        checkOp op k = case op of
          CLt -> k > 0 && k < n
          CLe -> k >= 0 && k < n - 1
          CGt -> k >= 0 && k < n - 1
          CGe -> k > 0 && k < n
          CEq -> k >= 0 && k < n
          CNe -> k >= 0 && k < n

    -- Whether an expression is purely arithmetic/type-checked indexing with
    -- zero risk of trap, division-by-zero, domain error, or out-of-bounds read.
    exprIsTrapFree :: forall b. RawExpr b -> Bool
    exprIsTrapFree = goTF
      where
        ixTF :: forall k. IxExpr k -> Bool
        ixTF = \case
          RIxVar {} -> True
          RIxConst {} -> True
          RIxPair x y -> ixTF x && ixTF y
          RIxFst x -> ixTF x
          RIxSnd x -> ixTF x
          RIxInL _ x -> ixTF x
          RIxInR _ x -> ixTF x
          RIxTag _ x -> ixTF x
          RIxUntag x -> ixTF x
          RIxApplyIso _ x -> ixTF x
          RIxApplyPrism _ x -> ixTF x
          RIxFromOrd {} -> False
        goTF :: forall c. RawExpr c -> Bool
        goTF = \case
          ELit {} -> True
          EScalarVar {} -> True
          EOrd _ ix -> ixTF ix
          EShapeSize {} -> True
          EUnOp _ op x ->
            (case op of UNeg -> True; UAbs -> True; UNot -> True; UConj -> True; _ -> False)
              && goTF x
          EBinOp _ op x y ->
            (case op of BAdd -> True; BSub -> True; BMul -> True; BAnd -> True; BOr -> True; _ -> False)
              && goTF x
              && goTF y
          ECmp _ _ x y -> goTF x && goTF y
          ESelect _ c t f -> goTF c && goTF t && goTF f
          ELet _ _ r b -> goTF r && goTF b
          ECast _ x -> goTF x
          ERealPart _ x -> goTF x
          EImagPart _ x -> goTF x
          EMkComplex _ r i -> goTF r && goTF i
          EIndex _ _ ix -> ixTF ix
          EAnnotate _ _ x -> goTF x
          _ -> False

    exprIsInvariant :: IS.IntSet -> RawExpr b -> Bool
    exprIsInvariant invVars e0 = fst (runState (goInv IS.empty e0) Map.empty)
      where
        goIxInv :: IS.IntSet -> IxExpr k -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goIxInv bound = \case
          RIxVar v _ -> pure (v /= outerIxVar || IS.member v bound)
          RIxPair a b -> (&&) <$> goIxInv bound a <*> goIxInv bound b
          RIxFst p -> goIxInv bound p
          RIxSnd p -> goIxInv bound p
          RIxInL _ a -> goIxInv bound a
          RIxInR _ b -> goIxInv bound b
          RIxTag _ a -> goIxInv bound a
          RIxUntag a -> goIxInv bound a
          RIxApplyIso _ a -> goIxInv bound a
          RIxApplyPrism _ a -> goIxInv bound a
          RIxFromOrd _ e -> goInv bound e
          RIxConst {} -> pure True

        goHInv :: IS.IntSet -> HExprArgs ts -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goHInv _ HANil = pure True
        goHInv bound (HACons e rest) = do
          b1 <- goInv bound e
          if b1 then goHInv bound rest else pure False

        goInv :: IS.IntSet -> RawExpr c -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goInv bound expr = do
          let key = (rawExprDigest expr, bound)
          mHit <- gets (Map.lookup key)
          case mHit of
            Just b -> pure b
            Nothing -> do
              res <- case expr of
                ELit {} -> pure True
                EScalarVar _ vid _ -> pure (vid <= -100001 || IS.member vid invVars || IS.member vid bound)
                EOrd _ ix -> goIxInv bound ix
                EShapeSize {} -> pure True
                EUnOp _ _ x -> goInv bound x
                EBinOp _ _ x y -> do b1 <- goInv bound x; if b1 then goInv bound y else pure False
                ECmp _ _ x y -> do b1 <- goInv bound x; if b1 then goInv bound y else pure False
                ESelect _ c t f -> do b1 <- goInv bound c; if b1 then do b2 <- goInv bound t; if b2 then goInv bound f else pure False else pure False
                EIf _ c t f -> do b1 <- goInv bound c; if b1 then do b2 <- goInv bound t; if b2 then goInv bound f else pure False else pure False
                ELet _ vid rhs body -> do b1 <- goInv bound rhs; if b1 then goInv (IS.insert vid bound) body else pure False
                ECast _ x -> goInv bound x
                ERealPart _ x -> goInv bound x
                EImagPart _ x -> goInv bound x
                EMkComplex _ r i -> do b1 <- goInv bound r; if b1 then goInv bound i else pure False
                EIndex _ _ ix -> goIxInv bound ix
                EReduce _ _ _ rv body -> goInv (IS.insert rv bound) body
                EScalarPrim _ _ args -> goHInv bound args
                EAnnotate _ _ x -> goInv bound x
                EReadSTRef {} -> pure False
                EReadMTab {} -> pure False
                ERunSTScalar {} -> pure False
                EGuardedAffine _ _ ix dv body -> do b1 <- goIxInv bound ix; if b1 then goInv (IS.insert dv bound) body else pure False
              modify' (Map.insert key res)
              pure res

    -- Collect all scalar variable IDs referenced in a RawExpr (modulo local ELet shadows).
    freeScalarVarsExpr :: forall c. RawExpr c -> IS.IntSet
    freeScalarVarsExpr = goF IS.empty
      where
        goFIx :: IS.IntSet -> IxExpr k -> IS.IntSet
        goFIx sh = \case
          RIxPair a b -> goFIx sh a <> goFIx sh b
          RIxFst p -> goFIx sh p
          RIxSnd p -> goFIx sh p
          RIxInL _ a -> goFIx sh a
          RIxInR _ b -> goFIx sh b
          RIxTag _ a -> goFIx sh a
          RIxUntag a -> goFIx sh a
          RIxApplyIso _ a -> goFIx sh a
          RIxApplyPrism _ a -> goFIx sh a
          RIxFromOrd _ e -> goF sh e
          _ -> IS.empty
        goFH :: IS.IntSet -> HExprArgs ts -> IS.IntSet
        goFH _ HANil = IS.empty
        goFH sh (HACons e r) = goF sh e <> goFH sh r
        goF :: forall d. IS.IntSet -> RawExpr d -> IS.IntSet
        goF sh = \case
          EScalarVar _ vid _ -> if IS.member vid sh then IS.empty else IS.singleton vid
          EOrd _ ix -> goFIx sh ix
          EUnOp _ _ x -> goF sh x
          EBinOp _ _ x y -> goF sh x <> goF sh y
          ECmp _ _ x y -> goF sh x <> goF sh y
          ESelect _ c t f -> goF sh c <> goF sh t <> goF sh f
          EIf _ c t f -> goF sh c <> goF sh t <> goF sh f
          ELet _ vid r b -> goF sh r <> goF (IS.insert vid sh) b
          ECast _ x -> goF sh x
          ERealPart _ x -> goF sh x
          EImagPart _ x -> goF sh x
          EMkComplex _ r i -> goF sh r <> goF sh i
          EIndex _ _ ix -> goFIx sh ix
          EReduce _ _ _ _ b -> goF sh b
          EScalarPrim _ _ args -> goFH sh args
          EAnnotate _ _ x -> goF sh x
          EGuardedAffine _ _ ix _ b -> goFIx sh ix <> goF sh b
          _ -> IS.empty

    -- Collect transitive closure of needed HoistedLets in chronological (topological) order.
    collectNeededLets :: [(Int, HoistedLet)] -> IS.IntSet -> [HoistedLet]
    collectNeededLets invLets roots =
      let goCollect _ [] acc = acc
          goCollect need ((vid, hl@(HoistedLet _ rhs)) : rest) acc
            | IS.member vid need =
                let need' = IS.delete vid need <> freeScalarVarsExpr rhs
                 in goCollect need' rest (hl : acc)
            | otherwise = goCollect need rest acc
       in goCollect roots invLets []

    -- Substitute HoistedLets into an expression ONLY for computing an
    -- alpha-canonical CSE digest (preserving original ELet sharing at runtime).
    inlineLetsForDigest :: [HoistedLet] -> RawExpr c -> RawExpr c
    inlineLetsForDigest [] e = e
    inlineLetsForDigest lets e =
      let lMap = IM.fromList [(vid, SomeRawExpr rhs) | HoistedLet vid rhs <- lets]
          subIx :: forall k. IxExpr k -> IxExpr k
          subIx = \case
            RIxPair a b -> RIxPair (subIx a) (subIx b)
            RIxFst p -> RIxFst (subIx p)
            RIxSnd p -> RIxSnd (subIx p)
            RIxInL s a -> RIxInL s (subIx a)
            RIxInR s b -> RIxInR s (subIx b)
            RIxTag p a -> RIxTag p (subIx a)
            RIxUntag a -> RIxUntag (subIx a)
            RIxApplyIso iso a -> RIxApplyIso iso (subIx a)
            RIxApplyPrism pr a -> RIxApplyPrism pr (subIx a)
            RIxFromOrd s x -> RIxFromOrd s (subE x)
            other -> other
          subH :: HExprArgs ts -> HExprArgs ts
          subH HANil = HANil
          subH (HACons x r) = HACons (subE x) (subH r)
          subE :: forall d. RawExpr d -> RawExpr d
          subE expr = case expr of
            EScalarVar _ vid _ ->
              case IM.lookup vid lMap of
                Just (SomeRawExpr (rhs :: RawExpr r)) | Just Refl <- eqT @d @r -> subE rhs
                _ -> expr
            EOrd _ ix -> mkOrd (subIx ix)
            EUnOp _ op x -> mkUnOp op (subE x)
            EBinOp _ op x y -> mkBinOp op (subE x) (subE y)
            ECmp _ op x y -> mkCmp op (subE x) (subE y)
            ESelect _ c t f -> mkSelect (subE c) (subE t) (subE f)
            EIf _ c t f -> mkIf (subE c) (subE t) (subE f)
            ELet _ vid r b ->
              if IM.member vid lMap
                then mkLet vid (subE r) b
                else mkLet vid (subE r) (subE b)
            ECast _ x -> mkCast (subE x)
            ERealPart _ x -> mkRealPart (subE x)
            EImagPart _ x -> mkImagPart (subE x)
            EMkComplex _ r i -> mkMkComplex (subE r) (subE i)
            EIndex _ n ix -> mkIndex n (subIx ix)
            EReduce _ m s rv b -> mkReduce m s rv (subE b)
            EScalarPrim _ sp args -> mkScalarPrim sp (subH args)
            EAnnotate _ attrs x -> mkAnnotateExpr attrs (subE x)
            other -> other
       in subE e

    canonReduceKey :: (TensorScalar b) => MonoidSpec b -> SIx r -> Int -> RawExpr b -> [HoistedLet] -> Digest
    canonReduceKey mon rSh rv body preLets =
      let bodyInl = inlineLetsForDigest preLets body
          bodyCanon = substIxVarExpr rv (RIxVar 0 rSh) bodyInl
       in rawExprDigest (mkReduce mon rSh 0 bodyCanon)

    goH ::
      IS.IntSet ->
      [(Int, HoistedLet)] ->
      [RawExpr Bool] ->
      HExprArgs ts ->
      State (HoistState, HoistMemoMap) (HExprArgs ts)
    goH _ _ _ HANil = pure HANil
    goH invVars invLets guards (HACons e rest) =
      HACons <$> go invVars invLets guards e <*> goH invVars invLets guards rest

    go ::
      forall b.
      (TensorScalar b) =>
      IS.IntSet ->
      [(Int, HoistedLet)] ->
      [RawExpr Bool] ->
      RawExpr b ->
      State (HoistState, HoistMemoMap) (RawExpr b)
    go invVars invLets guards expr = do
      let gDigs = map rawExprDigest guards
          mKey = (rawExprDigest expr, invVars, gDigs)
      mMemo <- gets (\(_, mm) -> Map.lookup mKey mm)
      case mMemo of
        Just (SomeRawExpr (cached :: RawExpr c))
          | Just Refl <- eqT @b @c -> pure cached
        _ -> do
          res <- case expr of
            EReduce _ mon rSh rv body
              | sixEvalSize dEnv rSh >= 16 && exprIsInvariant invVars expr -> do
                  let effGuards = if exprIsTrapFree body then [] else guards
                      effGDigs = map rawExprDigest effGuards
                      usedVars = freeScalarVarsExpr body <> foldMap freeScalarVarsExpr effGuards
                      preLets = collectNeededLets invLets usedVars
                      rDig = canonReduceKey mon rSh rv body preLets
                  dm <- gets (\((_, _, d), _) -> d)
                  case Map.lookup (rDig, []) dm of
                    Just vid -> pure (mkScalarVar vid "hoisted_red")
                    Nothing ->
                      case Map.lookup (rDig, effGDigs) dm of
                        Just vid -> pure (mkScalarVar vid "hoisted_red")
                        Nothing -> do
                          vid <- gets (\((nxt, _, _), _) -> nxt)
                          let hr = HoistedReduce vid mon rSh rv body preLets effGuards
                          modify' (\((nxt, rs, d), mm) -> ((nxt - 1, hr : rs, Map.insert (rDig, effGDigs) vid d), mm))
                          pure (mkScalarVar vid "hoisted_red")
            EUnOp _ op x -> mkUnOp op <$> go invVars invLets guards x
            EBinOp _ op x y -> mkBinOp op <$> go invVars invLets guards x <*> go invVars invLets guards y
            ECmp _ op x y -> mkCmp op <$> go invVars invLets guards x <*> go invVars invLets guards y
            ESelect _ c t f ->
              mkSelect
                <$> go invVars invLets guards c
                <*> go invVars invLets guards t
                <*> go invVars invLets guards f
            EIf _ c t f -> do
              c' <- go invVars invLets guards c
              if isDomainPartitionCond c'
                then mkIf c' <$> go invVars invLets guards t <*> go invVars invLets guards f
                else
                  if exprIsInvariant invVars c'
                    then
                      mkIf c'
                        <$> go invVars invLets (c' : guards) t
                        <*> go invVars invLets (mkUnOp UNot c' : guards) f
                    else pure (mkIf c' t f)
            ELet _ vid rhs body -> do
              rhs' <- go invVars invLets guards rhs
              if exprIsInvariant invVars rhs'
                then do
                  let invVars' = IS.insert vid invVars
                      invLets' = (vid, HoistedLet vid rhs') : filter ((/= vid) . fst) invLets
                  mkLet vid rhs' <$> go invVars' invLets' guards body
                else do
                  let invVars' = IS.delete vid invVars
                      invLets' = filter ((/= vid) . fst) invLets
                  mkLet vid rhs' <$> go invVars' invLets' guards body
            ECast _ x -> mkCast <$> go invVars invLets guards x
            ERealPart _ x -> mkRealPart <$> go invVars invLets guards x
            EImagPart _ x -> mkImagPart <$> go invVars invLets guards x
            EMkComplex _ r i -> mkMkComplex <$> go invVars invLets guards r <*> go invVars invLets guards i
            EScalarPrim _ sp args -> mkScalarPrim sp <$> goH invVars invLets guards args
            EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go invVars invLets guards x
            _ -> pure expr
          modify' (\(hs, mm) -> (hs, Map.insert mKey (SomeRawExpr res) mm))
          pure res

-- | Hoist loop-invariant 'EReduce' subexpressions (size >= 16) out of an
-- expression with alpha-canonicalized CSE, invariant 'ELet' tracking,
-- small-domain partition 'EIf' traversal, and guarded invariant 'EIf' hoisting.
hoistExprInvariantReduces ::
  forall a.
  (TensorScalar a) =>
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  RawExpr a ->
  ([HoistedReduce], RawExpr a)
hoistExprInvariantReduces dEnv outerIxVar outerElems rootExpr =
  if not (exprHasReduceMin dEnv 16 rootExpr)
    then ([], rootExpr)
    else
      let (expr', (_, revReds, _)) =
            runState (hoistExprInState dEnv outerIxVar outerElems IS.empty [] rootExpr) (-100001 :: Int, [], Map.empty)
       in (reverse revReds, expr')

-- | Hoist loop-invariant 'EReduce' subexpressions across all fused bindings
-- in a 'ClusterFor', sharing one alpha-canonicalized CSE table and propagating
-- invariant scalar bindings when @outerIxVar == -1@ (scalar domain).
hoistBindingsInvariantReduces ::
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  [SomeClusterBinding] ->
  ([HoistedReduce], [SomeClusterBinding])
hoistBindingsInvariantReduces dEnv outerIxVar outerElems bs =
  if not (bindingsHaveBigReduce dEnv 16 bs)
    then ([], bs)
    else
      let (bs', (_, revReds, _)) = runState (goBs IS.empty [] bs) (-100001 :: Int, [], Map.empty)
       in (reverse revReds, bs')
  where
    goBs _ _ [] = pure []
    goBs invVars invLets (SomeClusterBinding dig sVar isMan sh lay expr : rest) = do
      expr' <- hoistExprInState dEnv outerIxVar outerElems invVars invLets expr
      (_, revReds, _) <- gets id
      let hoistedVids = IS.fromList [vid | HoistedReduce vid _ _ _ _ _ _ <- revReds]
          invVars0 = invVars <> hoistedVids
          (invVarsNext, invLetsNext) =
            if outerIxVar == -1 && exprPureForHoistLet expr'
              then (IS.insert sVar invVars0, (sVar, HoistedLet sVar expr') : filter ((/= sVar) . fst) invLets)
              else (IS.delete sVar invVars0, filter ((/= sVar) . fst) invLets)
      rest' <- goBs invVarsNext invLetsNext rest
      pure (SomeClusterBinding dig sVar isMan sh lay expr' : rest')

    exprPureForHoistLet :: forall t. RawExpr t -> Bool
    exprPureForHoistLet = goP
      where
        goPH :: HExprArgs ts -> Bool
        goPH HANil = True
        goPH (HACons e r) = goP e && goPH r
        goP :: forall c. RawExpr c -> Bool
        goP = \case
          EUnOp _ _ x -> goP x
          EBinOp _ _ x y -> goP x && goP y
          ECmp _ _ x y -> goP x && goP y
          ESelect _ c t f -> goP c && goP t && goP f
          EIf _ c t f -> goP c && goP t && goP f
          ELet _ _ r b -> goP r && goP b
          ECast _ x -> goP x
          ERealPart _ x -> goP x
          EImagPart _ x -> goP x
          EMkComplex _ r i -> goP r && goP i
          EReduce {} -> False
          EScalarPrim _ _ args -> goPH args
          EAnnotate _ _ x -> goP x
          EReadSTRef {} -> False
          EReadMTab {} -> False
          ERunSTScalar {} -> False
          EGuardedAffine {} -> False
          _ -> True

-- | Hoist loop-invariant pure scalar subexpressions (transcendentals, divisions,
-- @pow@, SplitMix64 hashes, PRNG key splits, invariant scalar loads, and
-- invariant @ELet@ chains) out of an @NFor@ loop of @outerElems >= 2@ iterations.
-- Uses fresh negative variable IDs @<= -200001@ disjoint from 'HoistedReduce'.
hoistExprInvariantScalars ::
  forall a.
  (TensorScalar a) =>
  Set.Set Digest ->
  Int ->
  Int ->
  RawExpr a ->
  ([HoistedLet], RawExpr a)
hoistExprInvariantScalars writtenDigs outerIxVar outerElems rootExpr
  | outerIxVar < 0 || outerElems < 2 = ([], rootExpr)
  | otherwise =
      let (expr', (_, revLets, _)) =
            runState (hoistScalarExprInState writtenDigs outerIxVar IM.empty rootExpr) (-200001 :: Int, [], Map.empty)
       in (reverse revLets, expr')

-- | Hoist loop-invariant pure scalar subexpressions across all fused bindings
-- in a 'ClusterFor', deduplicating identical hoisted expressions across siblings.
hoistBindingsInvariantScalars ::
  Set.Set Digest ->
  Int ->
  Int ->
  [SomeClusterBinding] ->
  ([HoistedLet], [SomeClusterBinding])
hoistBindingsInvariantScalars writtenDigs outerIxVar outerElems bs
  | outerIxVar < 0 || outerElems < 2 = ([], bs)
  | otherwise =
      let (bs', (_, revLets, _)) =
            runState
              ( mapM
                  ( \(SomeClusterBinding dig sVar isMan sh lay expr) -> do
                      expr' <- hoistScalarExprInState writtenDigs outerIxVar IM.empty expr
                      pure (SomeClusterBinding dig sVar isMan sh lay expr')
                  )
                  bs
              )
              (-200001 :: Int, [], Map.empty)
       in (reverse revLets, bs')

type ScalarHoistState = (Int, [HoistedLet], Map.Map Digest Int)

hoistScalarExprInState ::
  forall a.
  (TensorScalar a) =>
  Set.Set Digest ->
  Int ->
  IM.IntMap Int ->
  RawExpr a ->
  State ScalarHoistState (RawExpr a)
hoistScalarExprInState writtenDigs outerIxVar = go
  where
    isExpensiveUn :: ScalarUnOp c -> Bool
    isExpensiveUn = \case
      UNeg -> False
      UAbs -> False
      UNot -> False
      UConj -> False
      _ -> True

    isTrivAtom :: RawExpr c -> Bool
    isTrivAtom = \case
      ELit {} -> True
      EScalarVar {} -> True
      EShapeSize {} -> True
      EOrd _ (RIxConst {}) -> True
      _ -> False

    -- Strictly O(1) budget-bounded check for hoist-worthy work.
    worthBudget :: Int -> RawExpr c -> Int
    worthBudget b _ | b <= 0 = 0
    worthBudget b e = case e of
      EScalarPrim {} -> 0
      EIndex {} -> 0
      EIf {} -> 0
      EUnOp _ op x -> if isExpensiveUn op then 0 else worthBudget (b - 1) x
      EBinOp _ op x y -> case op of
        BDiv -> 0
        BPow -> 0
        BFMod -> 0
        BQuot -> 0
        BRem -> 0
        _ ->
          let b1 = worthBudget (b - 1) x
           in if b1 <= 0 then 0 else worthBudget b1 y
      ECmp _ _ x y ->
        let b1 = worthBudget (b - 1) x
         in if b1 <= 0 then 0 else worthBudget b1 y
      ESelect _ c t f ->
        let b1 = worthBudget (b - 1) c
            b2 = if b1 <= 0 then 0 else worthBudget b1 t
         in if b2 <= 0 then 0 else worthBudget b2 f
      ECast _ x -> worthBudget (b - 1) x
      ERealPart _ x -> worthBudget (b - 1) x
      EImagPart _ x -> worthBudget (b - 1) x
      EMkComplex _ r i ->
        let b1 = worthBudget (b - 1) r
         in if b1 <= 0 then 0 else worthBudget b1 i
      EAnnotate _ _ x -> worthBudget b x
      _ -> b

    isWorthHoist :: RawExpr c -> Bool
    isWorthHoist e = not (isTrivAtom e) && worthBudget 3 e <= 0

    ixIsInv :: IS.IntSet -> IM.IntMap Int -> IxExpr k -> Bool
    ixIsInv locSc subMap = \case
      RIxVar v _ -> v /= outerIxVar
      RIxConst {} -> True
      RIxPair a b -> ixIsInv locSc subMap a && ixIsInv locSc subMap b
      RIxFst p -> ixIsInv locSc subMap p
      RIxSnd p -> ixIsInv locSc subMap p
      RIxInL _ x -> ixIsInv locSc subMap x
      RIxInR _ x -> ixIsInv locSc subMap x
      RIxTag _ x -> ixIsInv locSc subMap x
      RIxUntag x -> ixIsInv locSc subMap x
      RIxApplyIso _ x -> ixIsInv locSc subMap x
      RIxApplyPrism _ x -> ixIsInv locSc subMap x
      RIxFromOrd _ e -> exprIsInv locSc subMap e

    hArgsInv :: IS.IntSet -> IM.IntMap Int -> HExprArgs ts -> Bool
    hArgsInv _ _ HANil = True
    hArgsInv locSc subMap (HACons e rest) = exprIsInv locSc subMap e && hArgsInv locSc subMap rest

    exprIsInv :: IS.IntSet -> IM.IntMap Int -> RawExpr c -> Bool
    exprIsInv locSc subMap = \case
      ELit {} -> True
      EScalarVar _ vid _ -> vid <= -100001 || IS.member vid locSc || IM.member vid subMap
      EOrd _ ix -> ixIsInv locSc subMap ix
      EShapeSize {} -> True
      EUnOp _ _ x -> exprIsInv locSc subMap x
      EBinOp _ _ x y -> exprIsInv locSc subMap x && exprIsInv locSc subMap y
      ECmp _ _ x y -> exprIsInv locSc subMap x && exprIsInv locSc subMap y
      ESelect _ c t f -> exprIsInv locSc subMap c && exprIsInv locSc subMap t && exprIsInv locSc subMap f
      EIf _ c t f -> exprIsInv locSc subMap c && exprIsInv locSc subMap t && exprIsInv locSc subMap f
      ELet _ vid rhs body -> exprIsInv locSc subMap rhs && exprIsInv (IS.insert vid locSc) subMap body
      ECast _ x -> exprIsInv locSc subMap x
      ERealPart _ x -> exprIsInv locSc subMap x
      EImagPart _ x -> exprIsInv locSc subMap x
      EMkComplex _ r i -> exprIsInv locSc subMap r && exprIsInv locSc subMap i
      EIndex _ n ix -> not (Set.member (rawNodeDigest n) writtenDigs) && ixIsInv locSc subMap ix
      EReduce {} -> False
      EScalarPrim _ _ args -> hArgsInv locSc subMap args
      EAnnotate _ _ x -> exprIsInv locSc subMap x
      EReadSTRef {} -> False
      EReadMTab {} -> False
      ERunSTScalar {} -> False
      EGuardedAffine {} -> False

    substSubIx :: IM.IntMap Int -> IxExpr k -> IxExpr k
    substSubIx subMap
      | IM.null subMap = id
      | otherwise = goIxS
      where
        goIxS :: IxExpr m -> IxExpr m
        goIxS = \case
          RIxPair a b -> RIxPair (goIxS a) (goIxS b)
          RIxFst p -> RIxFst (goIxS p)
          RIxSnd p -> RIxSnd (goIxS p)
          RIxInL s x -> RIxInL s (goIxS x)
          RIxInR s x -> RIxInR s (goIxS x)
          RIxTag p x -> RIxTag p (goIxS x)
          RIxUntag x -> RIxUntag (goIxS x)
          RIxApplyIso iso x -> RIxApplyIso iso (goIxS x)
          RIxApplyPrism pr x -> RIxApplyPrism pr (goIxS x)
          RIxFromOrd s e -> RIxFromOrd s (substSubExpr subMap e)
          other -> other

    substSubH :: IM.IntMap Int -> HExprArgs ts -> HExprArgs ts
    substSubH _ HANil = HANil
    substSubH subMap (HACons e r) = HACons (substSubExpr subMap e) (substSubH subMap r)

    substSubSlice :: IM.IntMap Int -> STMTabSlice b -> STMTabSlice b
    substSubSlice sm s =
      s
        { smsRowOff = substSubExpr sm (smsRowOff s),
          smsColOff = substSubExpr sm (smsColOff s),
          smsRows = substSubExpr sm (smsRows s),
          smsCols = substSubExpr sm (smsCols s),
          smsRowStride = substSubExpr sm (smsRowStride s)
        }

    substSubST :: IM.IntMap Int -> STStmt -> STStmt
    substSubST sm = \case
      STNewRef rid e -> STNewRef rid (substSubExpr sm e)
      STWriteRef rid e -> STWriteRef rid (substSubExpr sm e)
      s@(STNewMTab {}) -> s
      STWriteMTab tid sh ix e -> STWriteMTab tid sh (substSubIx sm ix) (substSubExpr sm e)
      STFor sh v body -> STFor sh v (map (substSubST sm) body)
      STWhile c body -> STWhile (substSubExpr sm c) (map (substSubST sm) body)
      STWhen c body -> STWhen (substSubExpr sm c) (map (substSubST sm) body)
      STParFor sh v body -> STParFor sh v (map (substSubST sm) body)
      STReduce mon sh v body rid -> STReduce mon sh v (substSubExpr sm body) rid
      STContractUpdate sr op sA sB sC m ->
        STContractUpdate sr op (substSubSlice sm sA) (substSubSlice sm sB) (substSubSlice sm sC) m

    substSubExpr :: forall c. IM.IntMap Int -> RawExpr c -> RawExpr c
    substSubExpr subMap
      | IM.null subMap = id
      | otherwise = goS subMap
      where
        goS :: forall d. IM.IntMap Int -> RawExpr d -> RawExpr d
        goS sm = \case
          e@(ELit {}) -> e
          e@(EScalarVar _ vid nm) ->
            case IM.lookup vid sm of
              Just vid' -> mkScalarVar vid' nm
              Nothing -> e
          EOrd _ ix -> mkOrd (substSubIx sm ix)
          e@(EShapeSize {}) -> e
          EUnOp _ op x -> mkUnOp op (goS sm x)
          EBinOp _ op x y -> mkBinOp op (goS sm x) (goS sm y)
          ECmp _ op x y -> mkCmp op (goS sm x) (goS sm y)
          ESelect _ c t f -> mkSelect (goS sm c) (goS sm t) (goS sm f)
          EIf _ c t f -> mkIf (goS sm c) (goS sm t) (goS sm f)
          ELet _ vid r b -> mkLet vid (goS sm r) (goS (IM.delete vid sm) b)
          ECast _ x -> mkCast (goS sm x)
          ERealPart _ x -> mkRealPart (goS sm x)
          EImagPart _ x -> mkImagPart (goS sm x)
          EMkComplex _ r i -> mkMkComplex (goS sm r) (goS sm i)
          EIndex _ n ix -> mkIndex n (substSubIx sm ix)
          EReduce _ mon sh v b -> mkReduce mon sh v (goS sm b)
          EScalarPrim _ sp args -> mkScalarPrim sp (substSubH sm args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (goS sm x)
          e@(EReadSTRef {}) -> e
          EReadMTab _ tid sh ix -> mkReadMTab tid sh (substSubIx sm ix)
          ERunSTScalar _ (STProgram stms res) ->
            mkRunSTScalar (STProgram (map (substSubST sm) stms) (goS sm res))
          EGuardedAffine _ aff ix dv b ->
            mkGuardedAffine aff (substSubIx sm ix) dv (goS sm b)

    hoistExpr :: forall c. (TensorScalar c) => IM.IntMap Int -> RawExpr c -> State ScalarHoistState Int
    hoistExpr subMap e = do
      let eSub = substSubExpr subMap e
          dig = rawExprDigest eSub
      (_, _, dm) <- gets id
      case Map.lookup dig dm of
        Just vid -> pure vid
        Nothing -> do
          vid <- gets (\(nxt, _, _) -> nxt)
          modify' (\(nxt, ls, m) -> (nxt - 1, HoistedLet vid eSub : ls, Map.insert dig vid m))
          pure vid

    goIx :: IM.IntMap Int -> IxExpr k -> State ScalarHoistState (IxExpr k)
    goIx subMap = \case
      RIxPair a b -> RIxPair <$> goIx subMap a <*> goIx subMap b
      RIxFst p -> RIxFst <$> goIx subMap p
      RIxSnd p -> RIxSnd <$> goIx subMap p
      RIxInL s x -> RIxInL s <$> goIx subMap x
      RIxInR s x -> RIxInR s <$> goIx subMap x
      RIxTag p x -> RIxTag p <$> goIx subMap x
      RIxUntag x -> RIxUntag <$> goIx subMap x
      RIxApplyIso iso x -> RIxApplyIso iso <$> goIx subMap x
      RIxApplyPrism pr x -> RIxApplyPrism pr <$> goIx subMap x
      RIxFromOrd s e -> RIxFromOrd s <$> go subMap e
      other -> pure other

    goH :: IM.IntMap Int -> HExprArgs ts -> State ScalarHoistState (HExprArgs ts)
    goH _ HANil = pure HANil
    goH subMap (HACons e rest) = HACons <$> go subMap e <*> goH subMap rest

    go :: forall c. (TensorScalar c) => IM.IntMap Int -> RawExpr c -> State ScalarHoistState (RawExpr c)
    go subMap expr
      | exprIsInv IS.empty subMap expr && isWorthHoist expr = do
          vid <- hoistExpr subMap expr
          pure (mkScalarVar vid "licm")
      | otherwise = case expr of
          e@(EScalarVar _ vid nm) ->
            case IM.lookup vid subMap of
              Just vid' -> pure (mkScalarVar vid' nm)
              Nothing -> pure e
          ELet _ vid rhs body ->
            if exprIsInv IS.empty subMap rhs
              then
                if isWorthHoist rhs
                  then do
                    hVid <- hoistExpr subMap rhs
                    go (IM.insert vid hVid subMap) body
                  else case rhs of
                    EScalarVar _ oldV _
                      | oldV <= -100001 || IM.member oldV subMap ->
                          let targetV = IM.findWithDefault oldV oldV subMap
                           in go (IM.insert vid targetV subMap) body
                    _ -> do
                      rhs' <- go subMap rhs
                      body' <- go (IM.delete vid subMap) body
                      pure (mkLet vid rhs' body')
              else do
                rhs' <- go subMap rhs
                body' <- go (IM.delete vid subMap) body
                pure (mkLet vid rhs' body')
          -- Never hoist out of variant EIf branches or EGuardedAffine body!
          EIf _ c t f -> do
            c' <- go subMap c
            pure (mkIf c' (substSubExpr subMap t) (substSubExpr subMap f))
          EGuardedAffine _ aff ix dv body -> do
            ix' <- goIx subMap ix
            pure (mkGuardedAffine aff ix' dv (substSubExpr subMap body))
          EReduce {} -> pure (substSubExpr subMap expr)
          EOrd _ ix -> mkOrd <$> goIx subMap ix
          EUnOp _ op x -> mkUnOp op <$> go subMap x
          EBinOp _ op x y -> mkBinOp op <$> go subMap x <*> go subMap y
          ECmp _ op x y -> mkCmp op <$> go subMap x <*> go subMap y
          ESelect _ c t f -> mkSelect <$> go subMap c <*> go subMap t <*> go subMap f
          ECast _ x -> mkCast <$> go subMap x
          ERealPart _ x -> mkRealPart <$> go subMap x
          EImagPart _ x -> mkImagPart <$> go subMap x
          EMkComplex _ r i -> mkMkComplex <$> go subMap r <*> go subMap i
          EIndex _ n ix -> mkIndex n <$> goIx subMap ix
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH subMap args
          EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go subMap x
          _ -> pure expr

-- | Return 'True' if an expression contains a branch ('EIf' or 'ESelect'),
-- e.g. binary-search decision trees emitted by 'tabFromList'.
exprHasBranch :: RawExpr a -> Bool
exprHasBranch = go
  where
    go :: RawExpr b -> Bool
    go = \case
      EIf {} -> True
      ESelect {} -> True
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ECmp _ _ x y -> go x || go y
      ELet _ _ r b -> go r || go b
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EAnnotate _ _ x -> go x
      _ -> False

-- | Staged compile-time evaluator for small closed constant tables (e.g.
-- @tabFromList@ Bayer matrices, @pow4Tab@, @iota@ with @1 <= nElems <= 64@).
-- Returns 'Just' the evaluated element list so CPU/CUDA backends can emit
-- branch-free constant array initialization instead of nested @if@-trees.
tryEvalConstSmallTable ::
  forall a.
  (TensorScalar a) =>
  DimEnv ->
  Int ->
  Int ->
  RawExpr a ->
  Maybe [a]
tryEvalConstSmallTable dEnv ixVar nElems rootExpr
  | nElems < 1 || nElems > 64 = Nothing
  | otherwise = mapM (\k -> evalC IM.empty (fromIntegral k) rootExpr) [0 .. nElems - 1]
  where
    isFiniteVal :: forall b. (TensorScalar b) => b -> Bool
    isFiniteVal v
      | Just Refl <- eqT @b @Double = not (isNaN v || isInfinite v)
      | Just Refl <- eqT @b @Float = not (isNaN v || isInfinite v)
      | otherwise = True

    isZeroVal :: forall b. (TensorScalar b) => b -> Bool
    isZeroVal v
      | Just Refl <- eqT @b @Double = v == 0.0
      | Just Refl <- eqT @b @Float = v == 0.0
      | Just Refl <- eqT @b @Int64 = v == 0
      | Just Refl <- eqT @b @Int32 = v == 0
      | Just Refl <- eqT @b @Word64 = v == 0
      | Just Refl <- eqT @b @Word32 = v == 0
      | otherwise = False

    evalIxC :: IM.IntMap (SomeExp Identity) -> Int64 -> IxExpr k -> Maybe Int64
    evalIxC sc k = \case
      RIxVar v _ -> if v == ixVar then Just k else Nothing
      RIxConst c _ -> Just (fromIntegral c)
      RIxPair a b -> do
        oa <- evalIxC sc k a
        ob <- evalIxC sc k b
        let sb = fromIntegral (sixEvalSize dEnv (ixExprShape b)) :: Int64
        pure (oa * sb + ob)
      RIxFst p -> do
        op <- evalIxC sc k p
        case ixExprShape p of
          SIxProd _ sb ->
            let nB = fromIntegral (sixEvalSize dEnv sb) :: Int64
             in if nB > 0 then Just (op `quot` nB) else Nothing
      RIxSnd p -> do
        op <- evalIxC sc k p
        case ixExprShape p of
          SIxProd _ sb ->
            let nB = fromIntegral (sixEvalSize dEnv sb) :: Int64
             in if nB > 0 then Just (op `rem` nB) else Nothing
      RIxInL _ a -> evalIxC sc k a
      RIxInR sa b -> do
        ob <- evalIxC sc k b
        pure (fromIntegral (sixEvalSize dEnv sa) + ob)
      RIxTag _ a -> evalIxC sc k a
      RIxUntag a -> evalIxC sc k a
      RIxFromOrd _ e -> evalC sc k e
      _ -> Nothing

    evalC :: forall b. (TensorScalar b) => IM.IntMap (SomeExp Identity) -> Int64 -> RawExpr b -> Maybe b
    evalC sc k = \case
      ELit _ v -> Just v
      EScalarVar _ vid _ ->
        case IM.lookup vid sc of
          Just (SomeExp (Identity (v :: c))) | Just Refl <- eqT @b @c -> Just v
          _ -> Nothing
      EOrd _ ix -> evalIxC sc k ix
      EShapeSize _ sh -> Just (fromIntegral (sixEvalSize dEnv sh))
      EUnOp _ op x -> do
        vx <- evalC sc k x
        let v = runIdentity (resolveUnOpE @Identity op (Identity vx))
        if isFiniteVal v then Just v else Nothing
      EBinOp _ op x y -> do
        vx <- evalC sc k x
        vy <- evalC sc k y
        case op of
          BDiv | isZeroVal vy -> Nothing
          BQuot | isZeroVal vy -> Nothing
          BRem | isZeroVal vy -> Nothing
          BFMod | isZeroVal vy -> Nothing
          _ -> do
            let v = runIdentity (resolveBinOpE @Identity op (Identity vx) (Identity vy))
            if isFiniteVal v then Just v else Nothing
      ECmp _ op x y -> do
        vx <- evalC sc k x
        vy <- evalC sc k y
        pure (runIdentity (resolveCmpOpE @Identity op (Identity vx) (Identity vy)))
      ESelect _ c t f -> do
        vc <- evalC sc k c
        vt <- evalC sc k t
        vf <- evalC sc k f
        pure (if vc then vt else vf)
      EIf _ c t f -> do
        vc <- evalC sc k c
        if vc then evalC sc k t else evalC sc k f
      ELet _ vid rhs body -> do
        vr <- evalC sc k rhs
        evalC (IM.insert vid (SomeExp (Identity vr)) sc) k body
      ECast _ (x :: RawExpr src) -> do
        vx <- evalC sc k x
        let v = runIdentity (resolveCastE @Identity @src @b (Identity vx))
        if isFiniteVal v then Just v else Nothing
      ERealPart _ x -> do
        vx <- evalC sc k x
        pure (runIdentity (rePart (Identity vx)))
      EImagPart _ x -> do
        vx <- evalC sc k x
        pure (runIdentity (imPart (Identity vx)))
      EMkComplex _ r i -> do
        vr <- evalC sc k r
        vi <- evalC sc k i
        pure (runIdentity (mkComplex (Identity vr) (Identity vi)))
      EAnnotate _ _ x -> evalC sc k x
      _ -> Nothing

-- | Return 'True' if an expression tests @ixVar == 0@ / @ixVar > 0@ / @ixVar /= 0@
-- inside a branch or select condition (e.g. Kalman/LQR associative scan init).
exprTestsIxZero :: Int -> RawExpr a -> Bool
exprTestsIxZero ixVar = go
  where
    isIxOrd :: RawExpr b -> Bool
    isIxOrd (EOrd _ (RIxVar v _)) = v == ixVar
    isIxOrd (EAnnotate _ _ x) = isIxOrd x
    isIxOrd _ = False

    isZeroInt64 :: RawExpr b -> Bool
    isZeroInt64 (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = v == 0
    isZeroInt64 (EAnnotate _ _ x) = isZeroInt64 x
    isZeroInt64 _ = False

    isOneInt64 :: RawExpr b -> Bool
    isOneInt64 (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = v == 1
    isOneInt64 (EAnnotate _ _ x) = isOneInt64 x
    isOneInt64 _ = False

    goH :: HExprArgs ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

    go :: RawExpr b -> Bool
    go = \case
      ECmp _ op x y ->
        ((isIxOrd x && isZeroInt64 y) || (isZeroInt64 x && isIxOrd y))
          && op `elem` [CEq, CNe, CGt, CLe, CLt, CGe]
          || (isIxOrd x && isOneInt64 y && op `elem` [CLt, CGe])
          || go x
          || go y
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ESelect _ c t f -> go c || go t || go f
      EIf _ c t f -> go c || go t || go f
      ELet _ _ r b -> go r || go b
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      _ -> False

bindingsTestIxZero :: Int -> [SomeClusterBinding] -> Bool
bindingsTestIxZero ixVar = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprTestsIxZero ixVar e)

-- | Specialize an expression for either @ixVar == 0@ (@isZero = True@) or
-- @ixVar >= 1@ (@isZero = False@), folding @i == 0@ / @i > 0@ comparisons,
-- constant 'ELet' booleans, and dead 'EIf'/'ESelect' branches.
peelIxZeroExpr :: forall a. Int -> Bool -> RawExpr a -> RawExpr a
peelIxZeroExpr ixVar isZero = go IM.empty
  where
    isIxOrd :: RawExpr b -> Bool
    isIxOrd (EOrd _ (RIxVar v _)) = v == ixVar
    isIxOrd (EAnnotate _ _ x) = isIxOrd x
    isIxOrd _ = False

    asInt64Lit :: RawExpr b -> Maybe Int64
    asInt64Lit (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = Just v
    asInt64Lit (EAnnotate _ _ x) = asInt64Lit x
    asInt64Lit _ = Nothing

    asBoolLit :: RawExpr Bool -> Maybe Bool
    asBoolLit (ELit _ b) = Just b
    asBoolLit (EAnnotate _ _ x) = asBoolLit x
    asBoolLit _ = Nothing

    goIx :: IM.IntMap Bool -> IxExpr k -> IxExpr k
    goIx bEnv = \case
      RIxVar v sh | isZero && v == ixVar -> RIxConst 0 sh
      RIxPair a b -> RIxPair (goIx bEnv a) (goIx bEnv b)
      RIxFst p -> RIxFst (goIx bEnv p)
      RIxSnd p -> RIxSnd (goIx bEnv p)
      RIxInL s a -> RIxInL s (goIx bEnv a)
      RIxInR s b -> RIxInR s (goIx bEnv b)
      RIxTag p a -> RIxTag p (goIx bEnv a)
      RIxUntag a -> RIxUntag (goIx bEnv a)
      RIxApplyIso iso a -> RIxApplyIso iso (goIx bEnv a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx bEnv a)
      RIxFromOrd s e -> RIxFromOrd s (go bEnv e)
      other -> other

    goH :: IM.IntMap Bool -> HExprArgs ts -> HExprArgs ts
    goH _ HANil = HANil
    goH bEnv (HACons e r) = HACons (go bEnv e) (goH bEnv r)

    evalCmpZero :: ScalarCmpOp -> Int64 -> Maybe Bool
    evalCmpZero op k =
      if isZero
        then Just $ case op of
          CEq -> 0 == k
          CNe -> 0 /= k
          CLt -> 0 < k
          CLe -> 0 <= k
          CGt -> 0 > k
          CGe -> 0 >= k
        else case op of
          CEq | k <= 0 -> Just False
          CNe | k <= 0 -> Just True
          CGt | k <= 0 -> Just True
          CGe | k <= 1 -> Just True
          CLt | k <= 1 -> Just False
          CLe | k <= 0 -> Just False
          _ -> Nothing

    flipCmpOp :: ScalarCmpOp -> ScalarCmpOp
    flipCmpOp = \case
      CEq -> CEq
      CNe -> CNe
      CLt -> CGt
      CLe -> CGe
      CGt -> CLt
      CGe -> CLe

    go :: forall b. IM.IntMap Bool -> RawExpr b -> RawExpr b
    go bEnv expr = case expr of
      EScalarVar _ vid _
        | Just Refl <- eqT @b @Bool,
          Just bVal <- IM.lookup vid bEnv ->
            mkLit bVal
      EOrd _ (RIxVar v _) | isZero && v == ixVar -> mkLit (0 :: Int64)
      EOrd _ ix -> mkOrd (goIx bEnv ix)
      ECmp _ op x y ->
        let x' = go bEnv x
            y' = go bEnv y
         in case (isIxOrd x', asInt64Lit y', asInt64Lit x', isIxOrd y') of
              (True, Just k, _, _) | Just res <- evalCmpZero op k -> mkLit res
              (_, _, Just k, True) | Just res <- evalCmpZero (flipCmpOp op) k -> mkLit res
              (_, Just k1, Just k2, _) ->
                mkLit $ case op of
                  CEq -> k2 == k1
                  CNe -> k2 /= k1
                  CLt -> k2 < k1
                  CLe -> k2 <= k1
                  CGt -> k2 > k1
                  CGe -> k2 >= k1
              _ -> mkCmp op x' y'
      EUnOp _ UNot x ->
        let x' = go bEnv x
         in case asBoolLit x' of
              Just bv -> mkLit (not bv)
              Nothing -> mkUnOp UNot x'
      EUnOp _ op x -> mkUnOp op (go bEnv x)
      EBinOp _ BAnd x y ->
        let x' = go bEnv x
            y' = go bEnv y
         in case (asBoolLit x', asBoolLit y') of
              (Just False, _) -> mkLit False
              (_, Just False) -> mkLit False
              (Just True, _) -> y'
              (_, Just True) -> x'
              _ -> mkBinOp BAnd x' y'
      EBinOp _ BOr x y ->
        let x' = go bEnv x
            y' = go bEnv y
         in case (asBoolLit x', asBoolLit y') of
              (Just True, _) -> mkLit True
              (_, Just True) -> mkLit True
              (Just False, _) -> y'
              (_, Just False) -> x'
              _ -> mkBinOp BOr x' y'
      EBinOp _ op x y -> mkBinOp op (go bEnv x) (go bEnv y)
      ESelect _ c t f ->
        let c' = go bEnv c
         in case asBoolLit c' of
              Just True -> go bEnv t
              Just False -> go bEnv f
              Nothing -> mkSelect c' (go bEnv t) (go bEnv f)
      EIf _ c t f ->
        let c' = go bEnv c
         in case asBoolLit c' of
              Just True -> go bEnv t
              Just False -> go bEnv f
              Nothing -> mkIf c' (go bEnv t) (go bEnv f)
      ELet _ vid (rhs :: RawExpr r) body ->
        let rhs' = go bEnv rhs
         in case (eqT @r @Bool, rhs') of
              (Just Refl, ELit _ bv) -> go (IM.insert vid bv bEnv) body
              _ -> mkLet vid rhs' (go (IM.delete vid bEnv) body)
      ECast _ x -> mkCast (go bEnv x)
      ERealPart _ x -> mkRealPart (go bEnv x)
      EImagPart _ x -> mkImagPart (go bEnv x)
      EMkComplex _ r i -> mkMkComplex (go bEnv r) (go bEnv i)
      EIndex _ n ix -> mkIndex n (goIx bEnv ix)
      EReduce _ mon sh rv body ->
        if rv == ixVar then expr else mkReduce mon sh rv (go bEnv body)
      EScalarPrim _ sp args -> mkScalarPrim sp (goH bEnv args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (go bEnv x)
      EGuardedAffine _ aff ix dv body ->
        mkGuardedAffine aff (goIx bEnv ix) dv (if dv == ixVar then body else go bEnv body)
      _ -> expr

peelIxZeroBindings :: Int -> Bool -> [SomeClusterBinding] -> [SomeClusterBinding]
peelIxZeroBindings ixVar isZero =
  map (\(SomeClusterBinding d sv isM sh lay e) -> SomeClusterBinding d sv isM sh lay (peelIxZeroExpr ixVar isZero e))

-- | Look up any non-row-major physical 'TensorLayout' and canonical dimensions
-- associated with @dig@ in 'LowerEnv'. Returns 'Nothing' when canonical row-major.
digestLayoutInfo :: LowerEnv m e -> Digest -> Maybe (TensorLayout, [Int])
digestLayoutInfo env dig =
  case (Map.lookup dig (leLayouts env), Map.lookup dig (leLayoutDims env)) of
    (Just lay, Just dims) ->
      if layoutIsRowMajor (length dims) lay then Nothing else Just (lay, dims)
    _ ->
      let d = resolveEnvAlias (leAliases env) dig
       in case (Map.lookup d (leLayouts env), Map.lookup d (leLayoutDims env)) of
            (Just lay, Just dims) | not (layoutIsRowMajor (length dims) lay) -> Just (lay, dims)
            _ -> Nothing

-- | Look up any non-row-major physical 'TensorLayout' for a 'RawNode'.
nodeLayoutInfo :: LowerEnv m e -> RawNode i a -> Maybe (TensorLayout, [Int])
nodeLayoutInfo env node = digestLayoutInfo env (rawNodeDigest node)

-- | Physical allocated element count for @dig@ (accounting for layout padding
-- such as power-of-2 Hilbert\/Morton or bank-padded strides).
digestPhysicalSize :: LowerEnv m e -> Digest -> Int -> Int
digestPhysicalSize env dig nLogical =
  case digestLayoutInfo env dig of
    Just (lay, dims) -> layoutPhysicalSize dims lay
    Nothing -> nLogical

-- | Read a scalar element from a 'RawNode' at logical flat row-major ordinal
-- @flatOrd@, transparently applying any non-default physical 'TensorLayout'
-- (Morton, Hilbert, tiled, diagonal/banded, packed triangular/symmetric,
-- interleaved, or hierarchical) recorded in 'leLayouts'.
readNodeElemE ::
  forall i a m e.
  (CmdJanus m e, ExpPair e, TensorScalar a) =>
  LowerEnv m e ->
  RawNode i a ->
  e Int64 ->
  m (e a)
readNodeElemE env node flatOrd =
  case rawNodeShape node of
    SIxUnit ->
      case Map.lookup (rawNodeDigest node) (leScalarNodes env) of
        Just (SomeExp (v :: e b)) | Just Refl <- eqT @a @b -> pure v
        _ -> readPtrWithLayout (nodeLayoutInfo env node) (lookupNodePtr node env) flatOrd
    _ -> readPtrWithLayout (nodeLayoutInfo env node) (lookupNodePtr node env) flatOrd

-- | Read a scalar element from a manifest buffer @dig@ at logical flat row-major
-- ordinal @flatOrd@, honoring any non-default physical 'TensorLayout'.
readDigestElemE ::
  forall a m e.
  (CmdJanus m e, ExpPair e, TensorScalar a) =>
  LowerEnv m e ->
  Digest ->
  e Int64 ->
  m (e a)
readDigestElemE env dig flatOrd =
  readPtrWithLayout (digestLayoutInfo env dig) (lookupDigestPtr @a dig env) flatOrd

-- | Write a scalar element to a manifest buffer @dig@ at logical flat row-major
-- ordinal @flatOrd@, honoring any non-default physical 'TensorLayout'.
writeDigestElemE ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  LowerEnv m e ->
  Digest ->
  e a ->
  e Int64 ->
  m ()
writeDigestElemE env dig val flatOrd =
  writePtrWithLayout (digestLayoutInfo env dig) (lookupDigestPtr @a dig env) val flatOrd

cleanMonoidEnv :: DimEnv -> LowerEnv m e
cleanMonoidEnv dEnv =
  LowerEnv
    { leDimEnv = dEnv,
      leInputs = Map.empty,
      leScratch = error "cleanMonoidEnv: MonoidSpec cannot access scratchpad",
      leSlots = Map.empty,
      leAliases = Map.empty,
      leRootDigest = error "cleanMonoidEnv: MonoidSpec cannot access root digest",
      leRootOut = error "cleanMonoidEnv: MonoidSpec cannot access root output",
      leExtraOuts = Map.empty,
      leLayouts = Map.empty,
      leLayoutDims = Map.empty,
      leIxVars = IM.empty,
      leScalarVars = IM.empty,
      leScalarNodes = Map.empty,
      leSTRefs = IM.empty,
      leSTMTabs = IM.empty
    }

evalMonoidEmptyValE ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  m (e a)
evalMonoidEmptyValE dEnv ms = evalExprE (cleanMonoidEnv dEnv) (msEmpty ms)

{-# INLINABLE compileMonoidCombine #-}
{-# SPECIALIZE compileMonoidCombine :: (TensorScalar a) => DimEnv -> MonoidSpec a -> (Identity a -> Identity a -> IO (Identity a)) #-}
compileMonoidCombine ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  (e a -> e a -> m (e a))
compileMonoidCombine dEnv ms =
  withJanusType @a @e $
    let !cComb =
          compileExprGo
            (cleanMonoidEnv dEnv)
            IM.empty
            ( IM.fromList
                [ (msLhsVar ms, SomeDynVal sfFst),
                  (msRhsVar ms, SomeDynVal sfSnd)
                ]
            )
            (msCombine ms)
        !shareL = msShareLhs ms
        !shareR = msShareRhs ms
     in case cComb of
          CEPure fComb -> \lhs rhs -> do
            lhs' <- if shareL then letM lhs else pure lhs
            rhs' <- if shareR then letM rhs else pure rhs
            pure (fComb (StrictFrame lhs' rhs'))
          CEMonadic mComb -> \lhs rhs -> do
            lhs' <- if shareL then letM lhs else pure lhs
            rhs' <- if shareR then letM rhs else pure rhs
            mComb (StrictFrame lhs' rhs')

{-# INLINABLE compileLoweredCombine #-}
compileLoweredCombine ::
  forall a acc m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a, TensorScalar acc) =>
  DimEnv ->
  MonoidSpec a ->
  (DimEnv -> e acc -> e acc -> m (e acc)) ->
  (e acc -> e acc -> m (e acc))
compileLoweredCombine dEnv ms fallbackComb =
  case msFastKind ms of
    MonoidFastLogAddExp -> fallbackComb dEnv
    _ ->
      case eqT @a @acc of
        Just Refl -> compileMonoidCombine dEnv ms
        Nothing -> fallbackComb dEnv

evalMonoidCombineValE ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  e a ->
  e a ->
  m (e a)
evalMonoidCombineValE dEnv ms lhs rhs = compileMonoidCombine dEnv ms lhs rhs

data LoweredMonoid (a :: K.Type) where
  LoweredMonoid ::
    (TensorScalar a, TensorScalar acc) =>
    { lmAccProxy :: !(Proxy acc),
      lmEmpty ::
        forall m e.
        (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
        DimEnv ->
        m (e acc),
      lmInject ::
        forall m e.
        (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
        DimEnv ->
        e a ->
        m (e acc),
      lmCombine ::
        forall m e.
        (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
        DimEnv ->
        e acc ->
        e acc ->
        m (e acc),
      lmFinalize ::
        forall m e.
        (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
        DimEnv ->
        e acc ->
        m (e a)
    } ->
    LoweredMonoid a

lowerMonoidSpec :: forall a. (TensorScalar a) => MonoidSpec a -> LoweredMonoid a
lowerMonoidSpec ms =
  case msFastKind ms of
    MonoidFastLogAddExp
      | Just Refl <- eqT @a @Float ->
          LoweredMonoid
            { lmAccProxy = Proxy @(SIMDPair Float Float),
              lmEmpty = \_ -> pure onlineLSEEmpty,
              lmInject = \_ x -> pure (onlineLSEInject x),
              lmCombine = \_ p1 p2 -> pure (onlineLSECombine p1 p2),
              lmFinalize = \_ p -> pure (onlineLSEFinalize p)
            }
      | Just Refl <- eqT @a @Double ->
          LoweredMonoid
            { lmAccProxy = Proxy @(SIMDPair Double Double),
              lmEmpty = \_ -> pure onlineLSEEmpty,
              lmInject = \_ x -> pure (onlineLSEInject x),
              lmCombine = \_ p1 p2 -> pure (onlineLSECombine p1 p2),
              lmFinalize = \_ p -> pure (onlineLSEFinalize p)
            }
    _ ->
      LoweredMonoid
        { lmAccProxy = Proxy @a,
          lmEmpty = \dEnv -> evalMonoidEmptyValE dEnv ms,
          lmInject = \_ x -> pure x,
          lmCombine = \dEnv l r -> evalMonoidCombineValE dEnv ms l r,
          lmFinalize = \_ x -> pure x
        }

monoidSpecAtomicUpdate ::
  forall a m e.
  (CmdAtomicAll m e, CmdStackArray m e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  e (Ptr a) ->
  e a ->
  m ()
monoidSpecAtomicUpdate dEnv ms ptr val =
  withJanusType @a @e $
    case msFastKind ms of
      MonoidFastAdd
        | Just Refl <- eqT @a @Float -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Double -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int32 -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int64 -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word32 -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word64 -> atomicAddPtr ptr val >> pure ()
        | Just Refl <- eqT @a @(Complex Float) -> atomicAddComplex @Float ptr val
        | Just Refl <- eqT @a @(Complex Double) -> atomicAddComplex @Double ptr val
      MonoidFastMax
        | Just Refl <- eqT @a @Float -> atomicMaxPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Double -> atomicMaxPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int32 -> atomicMaxPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int64 -> atomicMaxPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word32 -> atomicMaxPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word64 -> atomicMaxPtr ptr val >> pure ()
      MonoidFastMin
        | Just Refl <- eqT @a @Float -> atomicMinPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Double -> atomicMinPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int32 -> atomicMinPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Int64 -> atomicMinPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word32 -> atomicMinPtr ptr val >> pure ()
        | Just Refl <- eqT @a @Word64 -> atomicMinPtr ptr val >> pure ()
      _ ->
        if sizeOf (undefined :: a) == 4
          then genericAtomicCAS32UpdateM (evalMonoidCombineValE dEnv ms) ptr val
          else
            if sizeOf (undefined :: a) == 8
              then genericAtomicCAS64UpdateM (evalMonoidCombineValE dEnv ms) ptr val
              else do
                cur <- peek ptr
                nxt <- evalMonoidCombineValE dEnv ms cur val
                poke ptr nxt

-- | Atomically accumulate @val@ into manifest buffer @dig@ at logical flat
-- row-major ordinal @flatOrd@ using commutative monoid @ms@, honoring any
-- non-default physical 'TensorLayout' (and skipping out-of-memory masked cells).
atomicUpdateDigestElemE ::
  forall a m e.
  (CmdJanus m e, CmdAtomicAll m e, CmdStackArray m e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  MonoidSpec a ->
  LowerEnv m e ->
  Digest ->
  e Int64 ->
  e a ->
  m ()
atomicUpdateDigestElemE ms env dig flatOrd val =
  withJanusType @a @e $
    let dstP = lookupDigestPtr @a dig env
        dEnv = leDimEnv env
     in case digestLayoutInfo env dig of
          Just (lay, dims) -> do
            coords <- decomposeFlatRowMajorM dims flatOrd
            addr <- evalLayoutAddrM dims lay coords
            if not (layoutRequiresMasking lay)
              then monoidSpecAtomicUpdate @a dEnv ms (ptrIndex dstP (laeOffset addr)) val
              else whenM_ (laeInMemory addr) (monoidSpecAtomicUpdate @a dEnv ms (ptrIndex dstP (laeOffset addr)) val)
          Nothing -> monoidSpecAtomicUpdate @a dEnv ms (ptrIndex dstP flatOrd) val

-- | Non-atomic serial accumulation @dst[flatOrd] = dst[flatOrd] <> val@ into
-- manifest buffer @dig@, honoring any non-default physical 'TensorLayout'.
serialUpdateDigestElemE ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  MonoidSpec a ->
  LowerEnv m e ->
  Digest ->
  e Int64 ->
  e a ->
  m ()
serialUpdateDigestElemE ms env dig flatOrd val =
  withJanusType @a @e $
    let dstP = lookupDigestPtr @a dig env
        dEnv = leDimEnv env
        updAt off = do
          cur <- peekElemOff dstP off
          nxt <- evalMonoidCombineValE dEnv ms cur val
          pokeElemOff dstP nxt off
     in case digestLayoutInfo env dig of
          Just (lay, dims) -> do
            coords <- decomposeFlatRowMajorM dims flatOrd
            addr <- evalLayoutAddrM dims lay coords
            if not (layoutRequiresMasking lay)
              then updAt (laeOffset addr)
              else whenM_ (laeInMemory addr) (updAt (laeOffset addr))
          Nothing -> updAt flatOrd

-- | Stage a sequence of fused 'SomeClusterBinding's ONCE outside a loop over
-- runtime frame @r@, pre-resolving all output pointers, layouts, expressions,
-- and inter-binding scalar variables with zero per-iteration 'IntMap'\/'Map'
-- lookups or 'eqT' dispatch.
{-# INLINABLE compileClusterBindings #-}
{-# SPECIALIZE compileClusterBindings :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> (r -> Identity Int64) -> [SomeClusterBinding] -> (r -> IO ()) #-}
compileClusterBindings ::
  forall m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  (r -> e Int64) ->
  [SomeClusterBinding] ->
  (r -> m ())
compileClusterBindings _ _ _ _ [] = \_ -> pure ()
compileClusterBindings env dynIx dynSc getIdx (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr b) : rest) =
  withJanusType @b @e $
    let !cExpr = compileExprGo env dynIx dynSc expr
        !writeStep =
          if isMan
            then
              let !dstPtr = lookupDigestPtr @b dig env
                  !mLay = digestLayoutInfo env dig
               in case mLay of
                    Nothing -> \val idx -> pokeElemOff dstPtr val idx
                    Just lay -> \val idx -> writePtrWithLayout (Just lay) dstPtr val idx
            else \_ _ -> pure ()
     in case rest of
          [] ->
            case cExpr of
              CEPure fVal -> \r -> writeStep (fVal r) (getIdx r)
              CEMonadic mVal -> \r -> do
                val <- mVal r
                writeStep val (getIdx r)
          _ ->
            let !dynIx' = IM.map (. sfFst) dynIx
                !dynSc' = IM.insert sVar (SomeDynVal sfSnd) (IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc)
                !getIdx' = getIdx . sfFst
                !runRest = compileClusterBindings env dynIx' dynSc' getIdx' rest
             in case cExpr of
                  CEPure fVal -> \r -> do
                    let !val = fVal r
                    writeStep val (getIdx r)
                    runRest (StrictFrame r val)
                  CEMonadic mVal -> \r -> do
                    val <- mVal r
                    writeStep val (getIdx r)
                    runRest (StrictFrame r val)

-- | Evaluate a sequence of fused 'SomeClusterBinding's for a single flat
-- iteration index @idx@, writing manifest outputs to memory and binding every
-- computed scalar into @leScalarVars@ for downstream cluster consumers.
{-# INLINABLE evalClusterBindings #-}
evalClusterBindings ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  e Int64 ->
  [SomeClusterBinding] ->
  m (LowerEnv m e)
evalClusterBindings env _ [] = pure env
evalClusterBindings env idx (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr b) : rest) =
  withJanusType @b @e $ do
    val <- evalExprE env expr
    when isMan $
      writeDigestElemE @b env dig val idx
    let env' = env {leScalarVars = IM.insert sVar (SomeExp val) (leScalarVars env)}
    evalClusterBindings env' idx rest

-- | Bind all row-local L1\/@__shared__@ buffers of a 'ClusterRowLocal' into
-- @leSTMTabs@ as typed pointers offset from the base byte buffer @rawBuf@.
bindRowLocalMTabs ::
  forall inner m e.
  (ExpJanus e) =>
  SIx inner ->
  e (Ptr Word8) ->
  Map.Map Digest RowLocalBufSpec ->
  LowerEnv m e ->
  LowerEnv m e
bindRowLocalMTabs innerSh rawBuf localBufs env =
  withJanusType @Word8 @e $
    let addBuf acc (RowLocalBufSpec (_ :: Proxy bA) tabId byteOff) =
          withJanusType @bA @e $
            let pBytes = if byteOff == 0 then rawBuf else ptrAdd rawBuf (fromIntegral byteOff)
                pTyped :: e (Ptr bA)
                pTyped = fromVoidPtr (toVoidPtr pBytes)
             in IM.insert tabId (SomeMTabPtr innerSh pTyped) acc
     in env {leSTMTabs = foldl' addBuf (leSTMTabs env) (Map.elems localBufs)}

-- | Staged multi-binding emitter for one step of a 'ClusterRowLocal': writes
-- internal intermediates to their row-local L1\/@__shared__@ buffer at @getCol@
-- and live global outputs via 'writeDigestElemE' at @getGlobalOrd@.
{-# INLINABLE compileRowLocalBindings #-}
compileRowLocalBindings ::
  forall m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  (r -> e Int64) -> -- global flat ordinal (r * innerDim + c)
  (r -> e Int64) -> -- local column ordinal c in [0, innerDim)
  Map.Map Digest RowLocalBufSpec ->
  Map.Map Digest (Int, Int) ->
  [SomeClusterBinding] ->
  (r -> m ())
compileRowLocalBindings _ _ _ _ _ _ _ [] = \_ -> pure ()
compileRowLocalBindings env dynIx dynSc getGlob getCol localBufs globalOuts (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr b) : rest) =
  withJanusType @b @e $
    let !cExpr = compileExprGo env dynIx dynSc expr
        !writeLocal =
          if isMan
            then case Map.lookup dig localBufs of
              Just (RowLocalBufSpec (_ :: Proxy pA) tabId _)
                | Just Refl <- eqT @b @pA ->
                    let !locPtr = lookupMTabPtr @b env tabId
                     in \val f -> pokeElemOff locPtr val (getCol f)
              _ -> \_ _ -> pure ()
            else \_ _ -> pure ()
        !writeGlobal =
          if isMan && Map.member dig globalOuts
            then
              let !dstPtr = lookupDigestPtr @b dig env
                  !mLay = digestLayoutInfo env dig
               in case mLay of
                    Nothing -> \val f -> pokeElemOff dstPtr val (getGlob f)
                    Just lay -> \val f -> writePtrWithLayout (Just lay) dstPtr val (getGlob f)
            else \_ _ -> pure ()
        !nextRest =
          if null rest
            then \_ -> pure ()
            else
              compileRowLocalBindings
                env
                (IM.map (\fn -> fn . sfFst) dynIx)
                (IM.insert sVar (SomeDynVal sfSnd) (IM.map (\(SomeDynVal fn) -> SomeDynVal (fn . sfFst)) dynSc))
                (getGlob . sfFst)
                (getCol . sfFst)
                localBufs
                globalOuts
                rest
     in case (cExpr, null rest) of
          (CEPure fExpr, True) -> \frame -> do
            let !val = fExpr frame
            writeLocal val frame
            writeGlobal val frame
          (CEMonadic mExpr, True) -> \frame -> do
            val <- mExpr frame
            writeLocal val frame
            writeGlobal val frame
          (CEPure fExpr, False) -> \frame -> do
            val <- letM (fExpr frame)
            writeLocal val frame
            writeGlobal val frame
            nextRest (StrictFrame frame val)
          (CEMonadic mExpr, False) -> \frame -> do
            val <- mExpr frame >>= letM
            writeLocal val frame
            writeGlobal val frame
            nextRest (StrictFrame frame val)

{-# INLINABLE evalLitE #-}
evalLitE :: forall e a. (ExpJanus e, TensorScalar a) => a -> e a
evalLitE v
  | Just Refl <- eqT @a @Float =
      if isInfinite v
        then if v < 0 then negate (1 / 0) else (1 / 0)
        else if isNaN v then (0 / 0) else realToFrac v
  | Just Refl <- eqT @a @Double =
      if isInfinite v
        then if v < 0 then negate (1 / 0) else (1 / 0)
        else if isNaN v then (0 / 0) else realToFrac v
  | Just Refl <- eqT @a @(Complex Float) = let r :+ im = v in mkComplex (evalLitE r) (evalLitE im)
  | Just Refl <- eqT @a @(Complex Double) = let r :+ im = v in mkComplex (evalLitE r) (evalLitE im)
  | Just Refl <- eqT @a @Int32 = fromIntegral v
  | Just Refl <- eqT @a @Int64 = fromIntegral v
  | Just Refl <- eqT @a @Word32 = fromIntegral v
  | Just Refl <- eqT @a @Word64 = fromIntegral v
  | Just Refl <- eqT @a @Bool = if v then true else false
  | otherwise = error "evalLitE: unsupported TensorScalar"

{-# INLINABLE resolveRealPartE #-}
resolveRealPartE :: forall e a. (ExpJanus e, TensorScalar a) => e (Complex a) -> e a
resolveRealPartE
  | Just Refl <- eqT @a @Float = rePart
  | Just Refl <- eqT @a @Double = rePart
  | otherwise = error "evalRealPartE: unsupported complex base scalar"

{-# INLINABLE resolveImagPartE #-}
resolveImagPartE :: forall e a. (ExpJanus e, TensorScalar a) => e (Complex a) -> e a
resolveImagPartE
  | Just Refl <- eqT @a @Float = imPart
  | Just Refl <- eqT @a @Double = imPart
  | otherwise = error "evalImagPartE: unsupported complex base scalar"

{-# INLINABLE resolveMkComplexE #-}
resolveMkComplexE :: forall e a. (ExpJanus e, TensorScalar a) => e a -> e a -> e (Complex a)
resolveMkComplexE
  | Just Refl <- eqT @a @Float = mkComplex
  | Just Refl <- eqT @a @Double = mkComplex
  | otherwise = error "evalMkComplexE: unsupported complex base scalar"

{-# INLINABLE resolveUnOpE #-}
resolveUnOpE ::
  forall e a.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  ScalarUnOp a ->
  (e a -> e a)
resolveUnOpE = \case
  UNeg -> withNum negate
  UAbs -> withNum abs
  USignum -> withNum signum
  URecip -> withFrac recip
  UExp -> withFloat exp
  ULog -> withFloat log
  USqrt -> withFloat sqrt
  USin -> withFloat sin
  UCos -> withFloat cos
  UTan -> withFloat tan
  UAsin -> withFloat asin
  UAcos -> withFloat acos
  UAtan -> withFloat atan
  USinh -> withFloat sinh
  UCosh -> withFloat cosh
  UTanh -> withFloat tanh
  UAsinh -> withFloat asinh
  UAcosh -> withFloat acosh
  UAtanh -> withFloat atanh
  ULGamma -> withSpec lgammaE
  UDigamma -> withSpec digammaE
  UTrigamma -> withSpec trigammaE
  UErf -> withSpec erfE
  UErfc -> withSpec erfcE
  UErfInv -> withSpec erfinvE
  ULog1p -> withSpec log1pE
  UExpm1 -> withSpec expm1E
  URsqrt -> withSpec rsqrtE
  UFloor -> withSpec floorE
  UCeil -> withSpec ceilE
  UTrunc -> withSpec truncE
  URound -> withSpec roundE
  UConj -> scalarConjE (Proxy @a)
  UNot -> lnot
  where
    withNum :: (forall b. (Num (e b)) => e b -> e b) -> (e a -> e a)
    withNum f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | Just Refl <- eqT @a @Int32 = f
      | Just Refl <- eqT @a @Int64 = f
      | Just Refl <- eqT @a @Word32 = f
      | Just Refl <- eqT @a @Word64 = f
      | otherwise = error "evalUnOpE: non-Num scalar"
    withFrac :: (forall b. (Fractional (e b)) => e b -> e b) -> (e a -> e a)
    withFrac f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | otherwise = error "evalUnOpE: non-Fractional scalar"
    withFloat :: (forall b. (Floating (e b)) => e b -> e b) -> (e a -> e a)
    withFloat f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | otherwise = error "evalUnOpE: non-Floating scalar"
    withSpec :: (forall b. (ExpSpecialMath e b) => e b -> e b) -> (e a -> e a)
    withSpec f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | otherwise = error "evalUnOpE: non-SpecialMath scalar"

{-# INLINABLE resolveBinOpE #-}
resolveBinOpE ::
  forall e a.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  ScalarBinOp a ->
  (e a -> e a -> e a)
resolveBinOpE = \case
  BAdd -> withNum (+)
  BSub -> withNum (-)
  BMul -> withNum (*)
  BDiv -> withFrac (/)
  BPow -> withFloat (**)
  BFMod -> withSpec2 fmodE
  BQuot -> withInt quotient
  BRem -> withInt remainder
  BAnd -> land
  BOr -> lor
  where
    withSpec2 :: (forall b. (ExpSpecialMath e b) => e b -> e b -> e b) -> (e a -> e a -> e a)
    withSpec2 f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | otherwise = error "evalBinOpE: non-SpecialMath scalar"
    withNum :: (forall b. (Num (e b)) => e b -> e b -> e b) -> (e a -> e a -> e a)
    withNum f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | Just Refl <- eqT @a @Int32 = f
      | Just Refl <- eqT @a @Int64 = f
      | Just Refl <- eqT @a @Word32 = f
      | Just Refl <- eqT @a @Word64 = f
      | otherwise = error "evalBinOpE: non-Num scalar"
    withFrac :: (forall b. (Fractional (e b)) => e b -> e b -> e b) -> (e a -> e a -> e a)
    withFrac f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | otherwise = error "evalBinOpE: non-Fractional scalar"
    withFloat :: (forall b. (Floating (e b)) => e b -> e b -> e b) -> (e a -> e a -> e a)
    withFloat f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @(Complex Float) = f
      | Just Refl <- eqT @a @(Complex Double) = f
      | otherwise = error "evalBinOpE: non-Floating scalar"
    withInt :: (forall b. (ExpIntegral e b) => e b -> e b -> e b) -> (e a -> e a -> e a)
    withInt f
      | Just Refl <- eqT @a @Int32 = f
      | Just Refl <- eqT @a @Int64 = f
      | Just Refl <- eqT @a @Word32 = f
      | Just Refl <- eqT @a @Word64 = f
      | otherwise = error "evalBinOpE: non-Integral scalar"

{-# INLINABLE evalBinOpE #-}
evalBinOpE ::
  forall e a.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  ScalarBinOp a ->
  e a ->
  e a ->
  e a
evalBinOpE = resolveBinOpE

{-# INLINABLE resolveCmpOpE #-}
resolveCmpOpE :: forall e a. (ExpJanus e, TensorScalar a) => ScalarCmpOp -> (e a -> e a -> e Bool)
resolveCmpOpE op = withCmp go
  where
    go :: forall b. (ExpEq e b, ExpOrd e b) => e b -> e b -> e Bool
    go = case op of
      CEq -> eq
      CNe -> ne
      CLt -> lt
      CLe -> le
      CGt -> gt
      CGe -> ge
    withCmp :: (forall b. (ExpEq e b, ExpOrd e b) => e b -> e b -> e Bool) -> (e a -> e a -> e Bool)
    withCmp f
      | Just Refl <- eqT @a @Float = f
      | Just Refl <- eqT @a @Double = f
      | Just Refl <- eqT @a @Int32 = f
      | Just Refl <- eqT @a @Int64 = f
      | Just Refl <- eqT @a @Word32 = f
      | Just Refl <- eqT @a @Word64 = f
      | Just Refl <- eqT @a @Bool = case op of
          CEq -> eq
          CNe -> ne
          CLt -> \x y -> lnot x `land` y
          CLe -> \x y -> lnot x `lor` y
          CGt -> \x y -> x `land` lnot y
          CGe -> \x y -> x `lor` lnot y
      | otherwise = error "evalCmpOpE: unsupported scalar"

{-# INLINABLE resolveCastE #-}
resolveCastE ::
  forall e a b.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a, TensorScalar b) =>
  e a ->
  e b
resolveCastE
  | Just Refl <- eqT @a @b = id
  -- Bool -> numeric
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Float = fromBool
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Double = fromBool
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Int32 = fromBool
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Int64 = fromBool
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Word32 = fromBool
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Word64 = fromBool
  -- numeric -> Bool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Float = toBool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Double = toBool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Int32 = toBool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Int64 = toBool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Word32 = toBool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Word64 = toBool
  -- Float <-> Double
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Double = toFloating
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Float = toFloating
  -- Real <-> Complex & Complex Float <-> Complex Double
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @(Complex Float) = \x -> mkComplex x 0
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @(Complex Double) = \x -> mkComplex x 0
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @(Complex Double) = \x -> mkComplex (toFloating x) 0
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @(Complex Float) = \x -> mkComplex (toFloating x) 0
  | Just Refl <- eqT @a @(Complex Float), Just Refl <- eqT @b @(Complex Double) = \x -> mkComplex (toFloating (rePart x)) (toFloating (imPart x))
  | Just Refl <- eqT @a @(Complex Double), Just Refl <- eqT @b @(Complex Float) = \x -> mkComplex (toFloating (rePart x)) (toFloating (imPart x))
  | Just Refl <- eqT @a @(Complex Float), Just Refl <- eqT @b @Float = rePart
  | Just Refl <- eqT @a @(Complex Double), Just Refl <- eqT @b @Double = rePart
  -- Float/Double -> Int/Word (C-style truncation toward zero)
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Int64 = truncToInt64E
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Int32 = truncToInt32E
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Word64 = truncToWord64E
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Word32 = truncToWord32E
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Int64 = truncToInt64E
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Int32 = truncToInt32E
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Word64 = truncToWord64E
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Word32 = truncToWord32E
  -- Int/Word -> Float/Double
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Float = toFloating
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Double = toFloating
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Float = toFloating
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Double = toFloating
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Float = toFloating
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Double = toFloating
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Float = toFloating
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Double = toFloating
  -- Int/Word <-> Int/Word
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Int64 = toIntegral
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Int32 = toIntegral
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Word32 = toIntegral
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Int32 = toIntegral
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Word64 = toIntegral
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Int64 = toIntegral
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Word64 = toIntegral
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Word32 = toIntegral
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Word64 = toIntegral
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Int32 = toIntegral
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Word32 = toIntegral
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Int64 = toIntegral
  | otherwise = error "evalCastE: unsupported numeric cast pair"

--------------------------------------------------------------------------------
-- 4. Local-State `TensorST` Lowering (CPU & CUDA)
--------------------------------------------------------------------------------

-- | Backend-customizable lowering hooks for 'TensorST' statements, shared
-- cleanly between serial/portable CPU, SIMD+Argobots CPU, and cooperative CTA
-- CUDA lowering.
data STLowerHooks m e = STLowerHooks
  { sthNewMTabInit ::
      forall b.
      (TensorScalar b) =>
      Int ->
      (e Int64 -> m (e b)) ->
      e (Ptr b) ->
      m (),
    sthWriteMTab ::
      forall b.
      (TensorScalar b) =>
      e (Ptr b) ->
      e Int64 ->
      e b ->
      m (),
    sthParFor ::
      forall i.
      e (Ptr Word8) ->
      Int ->
      LowerEnv m e ->
      IM.IntMap SomeSTInit ->
      SIx i ->
      Int ->
      [STStmt] ->
      m (),
    sthReduce ::
      forall i a.
      (TensorScalar a) =>
      MonoidSpec a ->
      SIx i ->
      Int ->
      RawExpr a ->
      Int ->
      LowerEnv m e ->
      m (),
    sthContractUpdate ::
      forall sr a.
      (TensorSemiring sr a) =>
      Proxy sr ->
      STUpdateMode ->
      STMTabSlice a ->
      STMTabSlice a ->
      STMTabSlice a ->
      STTriMask ->
      LowerEnv m e ->
      m ()
  }

-- | Detect whether a 'TensorST' statement block uses structured parallel
-- constructs ('STParFor', 'STReduce', or 'STContractUpdate').
stStmtsHasParallel :: [STStmt] -> Bool
stStmtsHasParallel = any go
  where
    go = \case
      STParFor {} -> True
      STReduce {} -> True
      STContractUpdate {} -> True
      STNewRef _ (EReduce {}) -> True
      STWriteRef _ (EReduce {}) -> True
      STFor _ _ ss -> stStmtsHasParallel ss
      STWhile _ ss -> stStmtsHasParallel ss
      STWhen _ ss -> stStmtsHasParallel ss
      _ -> False

stStmtsWriteOuterRefs :: IS.IntSet -> [STStmt] -> Bool
stStmtsWriteOuterRefs outerRefs = any go
  where
    go = \case
      STWriteRef rid _ -> IS.member rid outerRefs
      STReduce _ _ _ _ rid -> IS.member rid outerRefs
      STFor _ _ ss -> stStmtsWriteOuterRefs outerRefs ss
      STParFor _ _ ss -> stStmtsWriteOuterRefs outerRefs ss
      STWhile _ ss -> stStmtsWriteOuterRefs outerRefs ss
      STWhen _ ss -> stStmtsWriteOuterRefs outerRefs ss
      _ -> False

stStmtsAllocMTab :: [STStmt] -> Bool
stStmtsAllocMTab = any go
  where
    go = \case
      STNewMTab {} -> True
      STFor _ _ ss -> stStmtsAllocMTab ss
      STParFor _ _ ss -> stStmtsAllocMTab ss
      STWhile _ ss -> stStmtsAllocMTab ss
      STWhen _ ss -> stStmtsAllocMTab ss
      _ -> False

-- | Attempt to stage a sequence of 'STStmt's that do not allocate new 'TRef's
-- or 'MTab's (nor perform nested 'STParFor'/'STReduce'/'STContractUpdate')
-- into a compiled closure @r -> m ()@ with all 'MTab' pointers, 'TRef'
-- handles, indices, and expressions resolved ONCE outside loops!
{-# INLINABLE compileSimpleSTStmts #-}
{-# SPECIALIZE compileSimpleSTStmts :: (forall b. (TensorScalar b) => Identity (Ptr b) -> Identity Int64 -> Identity b -> IO ()) -> LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> [STStmt] -> Maybe (r -> IO ()) #-}
compileSimpleSTStmts ::
  forall m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  (forall b. (TensorScalar b) => e (Ptr b) -> e Int64 -> e b -> m ()) ->
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  [STStmt] ->
  Maybe (r -> m ())
compileSimpleSTStmts writeMTab env dynIx dynSc = goList
  where
    goList :: [STStmt] -> Maybe (r -> m ())
    goList [] = Just (\_ -> pure ())
    goList [s] = goOne s
    goList (s : ss) = do
      !f1 <- goOne s
      !f2 <- goList ss
      Just (\r -> f1 r >> f2 r)

    goOne :: STStmt -> Maybe (r -> m ())
    goOne = \case
      STWriteMTab tid _ ix (valE :: RawExpr b) ->
        withJanusType @b @e $
          let !p = lookupMTabPtr @b env tid
              !cIx = compileIxGo env dynIx dynSc ix
              !cVal = compileExprGo env dynIx dynSc valE
           in Just $ case (cIx, cVal) of
                (CEPure fIx, CEPure fVal) -> \r -> writeMTab p (fIx r) (fVal r)
                (CEPure fIx, CEMonadic mVal) -> \r -> do
                  v <- mVal r
                  writeMTab p (fIx r) v
                (CEMonadic mIx, CEPure fVal) -> \r -> do
                  ord <- mIx r
                  writeMTab p ord (fVal r)
                (CEMonadic mIx, CEMonadic mVal) -> \r -> do
                  ord <- mIx r
                  v <- mVal r
                  writeMTab p ord v
      STWriteRef _ (EReduce {}) -> Nothing
      STWriteRef rid (valE :: RawExpr b) ->
        withJanusType @b @e $
          case IM.lookup rid (leSTRefs env) of
            Just (SomeRef (ref :: Ref m e c)) ->
              case eqT @b @c of
                Just Refl ->
                  let !cVal = compileExprGo env dynIx dynSc valE
                   in Just $ case cVal of
                        CEPure fVal -> \r -> writeRef ref (fVal r)
                        CEMonadic mVal -> \r -> mVal r >>= writeRef ref
                Nothing -> error "compileSimpleSTStmts: STRef type mismatch"
            Nothing -> error ("compileSimpleSTStmts: unbound STRef " <> show rid)
      STWhen cond body -> do
        let !fCond = runCE (compileExprGo env dynIx dynSc cond)
        !fBody <- goList body
        Just (\r -> fCond r >>= \c -> whenM_ c (fBody r))
      STFor sh v body -> do
        let !n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
            !dynIx' = IM.insert v sfSnd (IM.map (. sfFst) dynIx)
            !dynSc' = IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc
        !fBody <- compileSimpleSTStmts writeMTab env dynIx' dynSc' body
        Just (\r -> rangeM 0 n (\i -> fBody (StrictFrame r i)))
      STWhile cond body -> do
        let !fCond = runCE (compileExprGo env dynIx dynSc cond)
        !fBody <- goList body
        Just $ \r ->
          whileM true $ \cont -> do
            c <- fCond r
            ifThenElseM_ c (fBody r) (writeRef cont false)
      _ -> Nothing

--------------------------------------------------------------------------------
-- 4B. Unboxed Zero-Allocation Fast-Path Compiler for `IO` & `CUDAIO`
--------------------------------------------------------------------------------

-- | Unboxed thread-private scratch slot array (8 bytes per variable slot).
type FastSlotBuf = MutableByteArray# RealWorld

type FastD = FastSlotBuf -> State# RealWorld -> (# State# RealWorld, Double# #)
type FastF = FastSlotBuf -> State# RealWorld -> (# State# RealWorld, Float# #)
type FastI = FastSlotBuf -> State# RealWorld -> (# State# RealWorld, Int64# #)
type FastB = FastSlotBuf -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Unboxed zero-allocation statement action over a thread-private 'FastSlotBuf'.
type FastAct = FastSlotBuf -> State# RealWorld -> State# RealWorld

data FastSlotKind = FSKDouble | FSKFloat | FSKInt64 | FSKBool
  deriving (Eq)

data FastVal a where
  FVD :: !FastD -> FastVal Double
  FVF :: !FastF -> FastVal Float
  FVI :: !FastI -> FastVal Int64
  FVB :: !FastB -> FastVal Bool

newtype FastComp a = FastComp {runFastComp :: Int -> Maybe (a, Int)}

instance Functor FastComp where
  fmap f (FastComp g) = FastComp $ \n -> case g n of
    Nothing -> Nothing
    Just (x, n') -> Just (f x, n')

instance Applicative FastComp where
  pure x = FastComp (\n -> Just (x, n))
  FastComp ff <*> FastComp fx = FastComp $ \n -> case ff n of
    Nothing -> Nothing
    Just (f, n1) -> case fx n1 of
      Nothing -> Nothing
      Just (x, n2) -> Just (f x, n2)

instance Monad FastComp where
  FastComp fx >>= k = FastComp $ \n -> case fx n of
    Nothing -> Nothing
    Just (x, n1) -> runFastComp (k x) n1

instance MonadFail FastComp where
  fail _ = fastFail

fastFail :: FastComp a
fastFail = FastComp (const Nothing)

allocFastSlot :: FastComp Int
allocFastSlot = FastComp (\n -> Just (n, n + 1))

{-# INLINE withFastSlotBuf #-}
withFastSlotBuf :: Int -> (FastSlotBuf -> IO a) -> IO a
withFastSlotBuf nSlots k = IO $ \s0 ->
  let !(I# bytes#) = max 1 nSlots * 8
   in case newByteArray# bytes# s0 of
        (# s1, buf# #) -> case k buf# of IO f -> f s1

{-# INLINE writeFastSlotI #-}
writeFastSlotI :: FastSlotBuf -> Int -> Int64 -> IO ()
writeFastSlotI buf# !(I# slot#) !(I64# v#) = IO $ \s ->
  case writeInt64Array# buf# slot# v# s of
    s1 -> (# s1, () #)

{-# INLINE runFastStridedLoop #-}
runFastStridedLoop :: FastSlotBuf -> Int -> Int64 -> Int64 -> Int64 -> FastAct -> IO ()
runFastStridedLoop buf# !(I# ixSlot#) !(I64# start#) !(I64# end#) !(I64# stride#) act = IO (go start#)
  where
    go !i# s
      | isTrue# (ltInt64# i# end#) =
          case writeInt64Array# buf# ixSlot# i# s of
            s1 -> case act buf# s1 of
              s2 -> go (plusInt64# i# stride#) s2
      | otherwise = (# s, () #)

{-# INLINE unIOFast #-}
unIOFast :: IO a -> State# RealWorld -> (# State# RealWorld, a #)
unIOFast (IO f) = f

{-# INLINE boolToIntHash #-}
boolToIntHash :: Bool -> Int#
boolToIntHash True = 1#
boolToIntHash False = 0#

compileFastIx ::
  LowerEnv IO Identity ->
  IM.IntMap Int ->
  IM.IntMap (Int, FastSlotKind) ->
  IxExpr i ->
  FastComp FastI
compileFastIx env ixSlots scSlots = go
  where
    dEnv = leDimEnv env
    go :: IxExpr k -> FastComp FastI
    go = \case
      RIxVar v _ ->
        case IM.lookup v ixSlots of
          Just !(I# slot#) -> pure (\buf# s -> readInt64Array# buf# slot# s)
          Nothing ->
            case IM.lookup v (leIxVars env) of
              Just (Identity !(I64# x#)) -> pure (\_ s -> (# s, x# #))
              Nothing -> fastFail
      RIxConst c _ ->
        let !(I64# vc#) = fromIntegral c
         in pure (\_ s -> (# s, vc# #))
      RIxPair a b -> do
        fa <- go a
        fb <- go b
        let !(I64# sb#) = fromIntegral (sixEvalSize dEnv (ixExprShape b))
        pure $ \buf# s0 ->
          case fa buf# s0 of
            (# s1, oa# #) -> case fb buf# s1 of
              (# s2, ob# #) -> (# s2, plusInt64# (timesInt64# oa# sb#) ob# #)
      RIxFst p ->
        case ixExprShape p of
          SIxProd _ sb -> do
            fp <- go p
            let !(I64# nb#) = fromIntegral (max 1 (sixEvalSize dEnv sb))
            pure $ \buf# s0 ->
              case fp buf# s0 of
                (# s1, op# #) -> (# s1, quotInt64# op# nb# #)
      RIxSnd p ->
        case ixExprShape p of
          SIxProd _ sb -> do
            fp <- go p
            let !(I64# nb#) = fromIntegral (max 1 (sixEvalSize dEnv sb))
            pure $ \buf# s0 ->
              case fp buf# s0 of
                (# s1, op# #) -> (# s1, remInt64# op# nb# #)
      RIxInL _ a -> go a
      RIxInR sa b -> do
        fb <- go b
        let !(I64# off#) = fromIntegral (sixEvalSize dEnv sa)
        pure $ \buf# s0 ->
          case fb buf# s0 of
            (# s1, ob# #) -> (# s1, plusInt64# off# ob# #)
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxFromOrd _ expr -> do
        fv <- compileFastExpr env ixSlots scSlots expr
        case fv of
          FVI fi -> pure fi
      _ -> fastFail

{-# INLINE fastUnD #-}
fastUnD :: (Double# -> Double#) -> FastD -> FastD
fastUnD op !fd = \buf# s0 ->
  case fd buf# s0 of
    (# s1, v# #) -> (# s1, op v# #)

{-# INLINE fastUnDBoxed #-}
fastUnDBoxed :: (Double -> Double) -> FastD -> FastD
fastUnDBoxed f !fd = \buf# s0 ->
  case fd buf# s0 of
    (# s1, v# #) -> case f (D# v#) of D# r# -> (# s1, r# #)

{-# INLINE fastUnF #-}
fastUnF :: (Float# -> Float#) -> FastF -> FastF
fastUnF op !ff = \buf# s0 ->
  case ff buf# s0 of
    (# s1, v# #) -> (# s1, op v# #)

{-# INLINE fastUnFBoxed #-}
fastUnFBoxed :: (Float -> Float) -> FastF -> FastF
fastUnFBoxed f !ff = \buf# s0 ->
  case ff buf# s0 of
    (# s1, v# #) -> case f (F# v#) of F# r# -> (# s1, r# #)

{-# INLINE fastBinD #-}
fastBinD :: (Double# -> Double# -> Double#) -> FastD -> FastD -> FastD
fastBinD op !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, op a# b# #)

{-# INLINE fastBinF #-}
fastBinF :: (Float# -> Float# -> Float#) -> FastF -> FastF -> FastF
fastBinF op !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, op a# b# #)

{-# INLINE fastBinI #-}
fastBinI :: (Int64# -> Int64# -> Int64#) -> FastI -> FastI -> FastI
fastBinI op !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, op a# b# #)

{-# INLINE fastCmpD #-}
fastCmpD :: (Double# -> Double# -> Int#) -> FastD -> FastD -> FastB
fastCmpD cmp !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, cmp a# b# #)

{-# INLINE fastCmpF #-}
fastCmpF :: (Float# -> Float# -> Int#) -> FastF -> FastF -> FastB
fastCmpF cmp !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, cmp a# b# #)

{-# INLINE fastCmpI #-}
fastCmpI :: (Int64# -> Int64# -> Int#) -> FastI -> FastI -> FastB
fastCmpI cmp !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, cmp a# b# #)

{-# INLINE fastCmpB #-}
fastCmpB :: (Int# -> Int# -> Int#) -> FastB -> FastB -> FastB
fastCmpB cmp !f1 !f2 = \buf# s0 ->
  case f1 buf# s0 of
    (# s1, a# #) -> case f2 buf# s1 of
      (# s2, b# #) -> (# s2, cmp (a# /=# 0#) (b# /=# 0#) #)

compileFastUnOpD :: ScalarUnOp Double -> FastD -> FastComp FastD
compileFastUnOpD op fd = case op of
  UNeg -> pure (fastUnD negateDouble# fd)
  UAbs -> pure (fastUnD fabsDouble# fd)
  USignum -> pure (fastUnDBoxed signum fd)
  URecip -> pure (fastUnD (\v# -> 1.0## /## v#) fd)
  UExp -> pure (fastUnD expDouble# fd)
  ULog -> pure (fastUnD logDouble# fd)
  USqrt -> pure (fastUnD sqrtDouble# fd)
  USin -> pure (fastUnD sinDouble# fd)
  UCos -> pure (fastUnD cosDouble# fd)
  UTan -> pure (fastUnD tanDouble# fd)
  UAsin -> pure (fastUnD asinDouble# fd)
  UAcos -> pure (fastUnD acosDouble# fd)
  UAtan -> pure (fastUnD atanDouble# fd)
  USinh -> pure (fastUnD sinhDouble# fd)
  UCosh -> pure (fastUnD coshDouble# fd)
  UTanh -> pure (fastUnD tanhDouble# fd)
  UAsinh -> pure (fastUnDBoxed asinh fd)
  UAcosh -> pure (fastUnDBoxed acosh fd)
  UAtanh -> pure (fastUnDBoxed atanh fd)
  ULGamma -> pure (fastUnDBoxed (runIdentity . lgammaE . Identity) fd)
  UDigamma -> pure (fastUnDBoxed (runIdentity . digammaE . Identity) fd)
  UTrigamma -> pure (fastUnDBoxed (runIdentity . trigammaE . Identity) fd)
  UErf -> pure (fastUnDBoxed (runIdentity . erfE . Identity) fd)
  UErfc -> pure (fastUnDBoxed (runIdentity . erfcE . Identity) fd)
  UErfInv -> pure (fastUnDBoxed (runIdentity . erfinvE . Identity) fd)
  ULog1p -> pure (fastUnDBoxed (runIdentity . log1pE . Identity) fd)
  UExpm1 -> pure (fastUnDBoxed (runIdentity . expm1E . Identity) fd)
  URsqrt -> pure (fastUnDBoxed (runIdentity . rsqrtE . Identity) fd)
  UFloor -> pure (fastUnDBoxed (runIdentity . floorE . Identity) fd)
  UCeil -> pure (fastUnDBoxed (runIdentity . ceilE . Identity) fd)
  UTrunc -> pure (fastUnDBoxed (runIdentity . truncE . Identity) fd)
  URound -> pure (fastUnDBoxed (runIdentity . roundE . Identity) fd)
  UConj -> pure fd

compileFastUnOpF :: ScalarUnOp Float -> FastF -> FastComp FastF
compileFastUnOpF op ff = case op of
  UNeg -> pure (fastUnF negateFloat# ff)
  UAbs -> pure (fastUnF fabsFloat# ff)
  USignum -> pure (fastUnFBoxed signum ff)
  URecip -> pure (fastUnF (\v# -> divideFloat# 1.0# v#) ff)
  UExp -> pure (fastUnF expFloat# ff)
  ULog -> pure (fastUnF logFloat# ff)
  USqrt -> pure (fastUnF sqrtFloat# ff)
  USin -> pure (fastUnF sinFloat# ff)
  UCos -> pure (fastUnF cosFloat# ff)
  UTan -> pure (fastUnF tanFloat# ff)
  UAsin -> pure (fastUnF asinFloat# ff)
  UAcos -> pure (fastUnF acosFloat# ff)
  UAtan -> pure (fastUnF atanFloat# ff)
  USinh -> pure (fastUnF sinhFloat# ff)
  UCosh -> pure (fastUnF coshFloat# ff)
  UTanh -> pure (fastUnF tanhFloat# ff)
  UAsinh -> pure (fastUnFBoxed asinh ff)
  UAcosh -> pure (fastUnFBoxed acosh ff)
  UAtanh -> pure (fastUnFBoxed atanh ff)
  ULGamma -> pure (fastUnFBoxed (runIdentity . lgammaE . Identity) ff)
  UDigamma -> pure (fastUnFBoxed (runIdentity . digammaE . Identity) ff)
  UTrigamma -> pure (fastUnFBoxed (runIdentity . trigammaE . Identity) ff)
  UErf -> pure (fastUnFBoxed (runIdentity . erfE . Identity) ff)
  UErfc -> pure (fastUnFBoxed (runIdentity . erfcE . Identity) ff)
  UErfInv -> pure (fastUnFBoxed (runIdentity . erfinvE . Identity) ff)
  ULog1p -> pure (fastUnFBoxed (runIdentity . log1pE . Identity) ff)
  UExpm1 -> pure (fastUnFBoxed (runIdentity . expm1E . Identity) ff)
  URsqrt -> pure (fastUnFBoxed (runIdentity . rsqrtE . Identity) ff)
  UFloor -> pure (fastUnFBoxed (runIdentity . floorE . Identity) ff)
  UCeil -> pure (fastUnFBoxed (runIdentity . ceilE . Identity) ff)
  UTrunc -> pure (fastUnFBoxed (runIdentity . truncE . Identity) ff)
  URound -> pure (fastUnFBoxed (runIdentity . roundE . Identity) ff)
  UConj -> pure ff

compileFastExpr ::
  forall a.
  LowerEnv IO Identity ->
  IM.IntMap Int ->
  IM.IntMap (Int, FastSlotKind) ->
  RawExpr a ->
  FastComp (FastVal a)
compileFastExpr env ixSlots scSlots = \case
  ELit _ v
    | Just Refl <- eqT @a @Double ->
        let !(Identity (D# d#)) = evalLitE @Identity v
         in pure (FVD (\_ s -> (# s, d# #)))
    | Just Refl <- eqT @a @Float ->
        let !(Identity (F# f#)) = evalLitE @Identity v
         in pure (FVF (\_ s -> (# s, f# #)))
    | Just Refl <- eqT @a @Int64 ->
        let !(Identity (I64# i#)) = evalLitE @Identity v
         in pure (FVI (\_ s -> (# s, i# #)))
    | Just Refl <- eqT @a @Bool ->
        let !(I# b#) = if v then 1 else 0
         in pure (FVB (\_ s -> (# s, b# #)))
    | otherwise -> fastFail
  EScalarVar _ vid _ ->
    case IM.lookup vid scSlots of
      Just (!(I# slot#), kind) ->
        case kind of
          FSKDouble
            | Just Refl <- eqT @a @Double -> pure (FVD (\buf# s -> readDoubleArray# buf# slot# s))
          FSKFloat
            | Just Refl <- eqT @a @Float -> pure (FVF (\buf# s -> readFloatArray# buf# (slot# *# 2#) s))
          FSKInt64
            | Just Refl <- eqT @a @Int64 -> pure (FVI (\buf# s -> readInt64Array# buf# slot# s))
          FSKBool
            | Just Refl <- eqT @a @Bool ->
                pure (FVB (\buf# s -> case readInt64Array# buf# slot# s of (# s1, v# #) -> (# s1, int64ToInt# v# #)))
          _ -> fastFail
      Nothing ->
        case IM.lookup vid (leScalarVars env) of
          Just (SomeExp (Identity (v :: b)))
            | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Double ->
                let !(D# d#) = v in pure (FVD (\_ s -> (# s, d# #)))
            | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Float ->
                let !(F# f#) = v in pure (FVF (\_ s -> (# s, f# #)))
            | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Int64 ->
                let !(I64# i#) = v in pure (FVI (\_ s -> (# s, i# #)))
            | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Bool ->
                let !(I# b#) = if v then 1 else 0 in pure (FVB (\_ s -> (# s, b# #)))
          _ -> fastFail
  EOrd _ ix -> FVI <$> compileFastIx env ixSlots scSlots ix
  EShapeSize _ sh ->
    let !(I64# sz#) = fromIntegral (sixEvalSize (leDimEnv env) sh)
     in pure (FVI (\_ s -> (# s, sz# #)))
  EUnOp _ op x -> do
    fx <- compileFastExpr env ixSlots scSlots x
    case fx of
      FVD fd -> FVD <$> compileFastUnOpD op fd
      FVF ff -> FVF <$> compileFastUnOpF op ff
      FVI fi ->
        case op of
          UNeg -> pure $ FVI $ \buf# s0 -> case fi buf# s0 of (# s1, v# #) -> (# s1, negateInt64# v# #)
          UAbs -> pure $ FVI $ \buf# s0 -> case fi buf# s0 of (# s1, v# #) -> case abs (I64# v#) of I64# r# -> (# s1, r# #)
          USignum -> pure $ FVI $ \buf# s0 -> case fi buf# s0 of (# s1, v# #) -> case signum (I64# v#) of I64# r# -> (# s1, r# #)
          UConj -> pure (FVI fi)
          _ -> fastFail
      FVB fb -> case op of
        UNot -> pure $ FVB $ \buf# s0 ->
          case fb buf# s0 of (# s1, b# #) -> (# s1, b# ==# 0# #)
        UConj -> pure (FVB fb)
        _ -> fastFail
  EBinOp _ op x y -> do
    fx <- compileFastExpr env ixSlots scSlots x
    fy <- compileFastExpr env ixSlots scSlots y
    case (fx, fy) of
      (FVD f1, FVD f2) -> case op of
        BAdd -> pure (FVD (fastBinD (+##) f1 f2))
        BSub -> pure (FVD (fastBinD (-##) f1 f2))
        BMul -> pure (FVD (fastBinD (*##) f1 f2))
        BDiv -> pure (FVD (fastBinD (/##) f1 f2))
        BPow -> pure (FVD (fastBinD (**##) f1 f2))
        BFMod -> pure $ FVD $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, a# #) -> case f2 buf# s1 of
              (# s2, b# #) -> case runIdentity (fmodE (Identity (D# a#)) (Identity (D# b#))) of D# r# -> (# s2, r# #)
        _ -> fastFail
      (FVF f1, FVF f2) -> case op of
        BAdd -> pure (FVF (fastBinF plusFloat# f1 f2))
        BSub -> pure (FVF (fastBinF minusFloat# f1 f2))
        BMul -> pure (FVF (fastBinF timesFloat# f1 f2))
        BDiv -> pure (FVF (fastBinF divideFloat# f1 f2))
        BPow -> pure (FVF (fastBinF powerFloat# f1 f2))
        BFMod -> pure $ FVF $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, a# #) -> case f2 buf# s1 of
              (# s2, b# #) -> case runIdentity (fmodE (Identity (F# a#)) (Identity (F# b#))) of F# r# -> (# s2, r# #)
        _ -> fastFail
      (FVI f1, FVI f2) -> case op of
        BAdd -> pure (FVI (fastBinI plusInt64# f1 f2))
        BSub -> pure (FVI (fastBinI subInt64# f1 f2))
        BMul -> pure (FVI (fastBinI timesInt64# f1 f2))
        BQuot -> pure $ FVI $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, a# #) -> case f2 buf# s1 of
              (# s2, b# #) -> case quot (I64# a#) (I64# b#) of I64# r# -> (# s2, r# #)
        BRem -> pure $ FVI $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, a# #) -> case f2 buf# s1 of
              (# s2, b# #) -> case rem (I64# a#) (I64# b#) of I64# r# -> (# s2, r# #)
        _ -> fastFail
      (FVB f1, FVB f2) -> case op of
        BAnd -> pure $ FVB $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, 0# #) -> (# s1, 0# #)
            (# s1, _ #) -> f2 buf# s1
        BOr -> pure $ FVB $ \buf# s0 ->
          case f1 buf# s0 of
            (# s1, 0# #) -> f2 buf# s1
            (# s1, _ #) -> (# s1, 1# #)
        _ -> fastFail
  ECmp _ op x y -> do
    fx <- compileFastExpr env ixSlots scSlots x
    fy <- compileFastExpr env ixSlots scSlots y
    case (fx, fy) of
      (FVD f1, FVD f2) -> case op of
        CEq -> pure (FVB (fastCmpD (==##) f1 f2))
        CNe -> pure (FVB (fastCmpD (/=##) f1 f2))
        CLt -> pure (FVB (fastCmpD (<##) f1 f2))
        CLe -> pure (FVB (fastCmpD (<=##) f1 f2))
        CGt -> pure (FVB (fastCmpD (>##) f1 f2))
        CGe -> pure (FVB (fastCmpD (>=##) f1 f2))
      (FVF f1, FVF f2) -> case op of
        CEq -> pure (FVB (fastCmpF eqFloat# f1 f2))
        CNe -> pure (FVB (fastCmpF neFloat# f1 f2))
        CLt -> pure (FVB (fastCmpF ltFloat# f1 f2))
        CLe -> pure (FVB (fastCmpF leFloat# f1 f2))
        CGt -> pure (FVB (fastCmpF gtFloat# f1 f2))
        CGe -> pure (FVB (fastCmpF geFloat# f1 f2))
      (FVI f1, FVI f2) -> case op of
        CEq -> pure (FVB (fastCmpI eqInt64# f1 f2))
        CNe -> pure (FVB (fastCmpI neInt64# f1 f2))
        CLt -> pure (FVB (fastCmpI ltInt64# f1 f2))
        CLe -> pure (FVB (fastCmpI leInt64# f1 f2))
        CGt -> pure (FVB (fastCmpI gtInt64# f1 f2))
        CGe -> pure (FVB (fastCmpI geInt64# f1 f2))
      (FVB f1, FVB f2) -> case op of
        CEq -> pure (FVB (fastCmpB (==#) f1 f2))
        CNe -> pure (FVB (fastCmpB (/=#) f1 f2))
        CLt -> pure (FVB (fastCmpB (<#) f1 f2))
        CLe -> pure (FVB (fastCmpB (<=#) f1 f2))
        CGt -> pure (FVB (fastCmpB (>#) f1 f2))
        CGe -> pure (FVB (fastCmpB (>=#) f1 f2))
  ESelect _ c t f -> compileFastCond c t f
  EIf _ c t f -> compileFastCond c t f
  ELet _ vid rhs body -> do
    frhs <- compileFastExpr env ixSlots scSlots rhs
    slot@(I# slot#) <- allocFastSlot
    case frhs of
      FVD fd -> do
        fb <- compileFastExpr env ixSlots (IM.insert vid (slot, FSKDouble) scSlots) body
        pure $ prependFastAct (\buf# s0 -> case fd buf# s0 of (# s1, v# #) -> writeDoubleArray# buf# slot# v# s1) fb
      FVF ff -> do
        fb <- compileFastExpr env ixSlots (IM.insert vid (slot, FSKFloat) scSlots) body
        pure $ prependFastAct (\buf# s0 -> case ff buf# s0 of (# s1, v# #) -> writeFloatArray# buf# (slot# *# 2#) v# s1) fb
      FVI fi -> do
        fb <- compileFastExpr env ixSlots (IM.insert vid (slot, FSKInt64) scSlots) body
        pure $ prependFastAct (\buf# s0 -> case fi buf# s0 of (# s1, v# #) -> writeInt64Array# buf# slot# v# s1) fb
      FVB fbool -> do
        fb <- compileFastExpr env ixSlots (IM.insert vid (slot, FSKBool) scSlots) body
        pure $ prependFastAct (\buf# s0 -> case fbool buf# s0 of (# s1, b# #) -> writeInt64Array# buf# slot# (intToInt64# b#) s1) fb
  ECast _ x -> do
    fx <- compileFastExpr env ixSlots scSlots x
    case fx of
      FVD fd
        | Just Refl <- eqT @a @Double -> pure (FVD fd)
        | Just Refl <- eqT @a @Float ->
            pure $ FVF $ \buf# s0 -> case fd buf# s0 of (# s1, d# #) -> (# s1, double2Float# d# #)
        | Just Refl <- eqT @a @Int64 ->
            pure $ FVI $ \buf# s0 -> case fd buf# s0 of (# s1, d# #) -> case runIdentity (truncToInt64E (Identity (D# d#))) of I64# i# -> (# s1, i# #)
        | Just Refl <- eqT @a @Bool ->
            pure $ FVB $ \buf# s0 -> case fd buf# s0 of (# s1, d# #) -> (# s1, d# /=## 0.0## #)
        | otherwise -> fastFail
      FVF ff
        | Just Refl <- eqT @a @Float -> pure (FVF ff)
        | Just Refl <- eqT @a @Double ->
            pure $ FVD $ \buf# s0 -> case ff buf# s0 of (# s1, f# #) -> (# s1, float2Double# f# #)
        | Just Refl <- eqT @a @Int64 ->
            pure $ FVI $ \buf# s0 -> case ff buf# s0 of (# s1, f# #) -> case runIdentity (truncToInt64E (Identity (F# f#))) of I64# i# -> (# s1, i# #)
        | Just Refl <- eqT @a @Bool ->
            pure $ FVB $ \buf# s0 -> case ff buf# s0 of (# s1, f# #) -> (# s1, neFloat# f# 0.0# #)
        | otherwise -> fastFail
      FVI fi
        | Just Refl <- eqT @a @Int64 -> pure (FVI fi)
        | Just Refl <- eqT @a @Double ->
            pure $ FVD $ \buf# s0 -> case fi buf# s0 of (# s1, i# #) -> case (fromIntegral (I64# i#) :: Double) of D# d# -> (# s1, d# #)
        | Just Refl <- eqT @a @Float ->
            pure $ FVF $ \buf# s0 -> case fi buf# s0 of (# s1, i# #) -> case (fromIntegral (I64# i#) :: Float) of F# f# -> (# s1, f# #)
        | Just Refl <- eqT @a @Bool ->
            pure $ FVB $ \buf# s0 -> case fi buf# s0 of (# s1, i# #) -> (# s1, neInt64# i# (intToInt64# 0#) #)
        | otherwise -> fastFail
      FVB fb
        | Just Refl <- eqT @a @Bool -> pure (FVB fb)
        | Just Refl <- eqT @a @Double ->
            pure $ FVD $ \buf# s0 -> case fb buf# s0 of (# s1, 0# #) -> (# s1, 0.0## #); (# s1, _ #) -> (# s1, 1.0## #)
        | Just Refl <- eqT @a @Float ->
            pure $ FVF $ \buf# s0 -> case fb buf# s0 of (# s1, 0# #) -> (# s1, 0.0# #); (# s1, _ #) -> (# s1, 1.0# #)
        | Just Refl <- eqT @a @Int64 ->
            pure $ FVI $ \buf# s0 -> case fb buf# s0 of (# s1, b# #) -> (# s1, intToInt64# b# #)
        | otherwise -> fastFail
  EIndex _ node ix -> do
    let cachedScalar :: Maybe a
        cachedScalar =
          case rawNodeShape node of
            SIxUnit ->
              case Map.lookup (rawNodeDigest node) (leScalarNodes env) of
                Just (SomeExp (Identity (v :: b))) | Just Refl <- eqT @a @b -> Just v
                _ -> Nothing
            _ -> Nothing
    case cachedScalar of
      Just v
        | Just Refl <- eqT @a @Double -> let !(D# d#) = v in pure (FVD (\_ s -> (# s, d# #)))
        | Just Refl <- eqT @a @Float -> let !(F# f#) = v in pure (FVF (\_ s -> (# s, f# #)))
        | Just Refl <- eqT @a @Int64 -> let !(I64# i#) = v in pure (FVI (\_ s -> (# s, i# #)))
        | Just Refl <- eqT @a @Bool -> let !(I# b#) = if v then 1 else 0 in pure (FVB (\_ s -> (# s, b# #)))
        | otherwise -> fastFail
      Nothing ->
        case nodeLayoutInfo env node of
          Just _ -> fastFail
          Nothing -> do
            fIx <- compileFastIx env ixSlots scSlots ix
            let !(Identity ptr) = lookupNodePtr node env
            compileFastPtrRead ptr fIx
  EReadSTRef _ rid ->
    case IM.lookup rid (leSTRefs env) of
      Just (SomeRef (ref :: IORef b))
        | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Double ->
            pure $ FVD $ \_ s0 -> case unIOFast (readIORef ref) s0 of (# s1, D# d# #) -> (# s1, d# #)
        | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Float ->
            pure $ FVF $ \_ s0 -> case unIOFast (readIORef ref) s0 of (# s1, F# f# #) -> (# s1, f# #)
        | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Int64 ->
            pure $ FVI $ \_ s0 -> case unIOFast (readIORef ref) s0 of (# s1, I64# i# #) -> (# s1, i# #)
        | Just Refl <- eqT @a @b, Just Refl <- eqT @a @Bool ->
            pure $ FVB $ \_ s0 -> case unIOFast (readIORef ref) s0 of (# s1, b #) -> (# s1, boolToIntHash b #)
      _ -> fastFail
  EReadMTab _ tid _ ix ->
    case IM.lookup tid (leSTMTabs env) of
      Just (SomeMTabPtr _ (Identity (ptr :: Ptr b)))
        | Just Refl <- eqT @a @b -> do
            fIx <- compileFastIx env ixSlots scSlots ix
            compileFastPtrRead ptr fIx
      _ -> fastFail
  EReduce _ mon sh rv body
    | msFastKind mon /= MonoidFastLogAddExp -> do
        let dEnv = leDimEnv env
            !(I64# nEnd#) = fromIntegral (sixEvalSize dEnv sh)
            cleanE = cleanMonoidEnv dEnv
        iv@(I# iv#) <- allocFastSlot
        fvBody <- compileFastExpr env (IM.insert rv iv ixSlots) scSlots body
        fvEmpty <- compileFastExpr cleanE IM.empty IM.empty (msEmpty mon)
        lhsS@(I# lhsS#) <- allocFastSlot
        rhsS@(I# rhsS#) <- allocFastSlot
        let combSc :: FastSlotKind -> IM.IntMap (Int, FastSlotKind)
            combSc k = IM.fromList [(msLhsVar mon, (lhsS, k)), (msRhsVar mon, (rhsS, k))]
        case (fvBody, fvEmpty) of
          (FVD fB, FVD fE) -> do
            FVD fC <- compileFastExpr cleanE IM.empty (combSc FSKDouble) (msCombine mon)
            pure $ FVD $ \buf# s0 ->
              case fE buf# s0 of
                (# s1, acc0# #) ->
                  let go !i# !acc# s
                        | isTrue# (ltInt64# i# nEnd#) =
                            case writeInt64Array# buf# iv# i# s of
                              s2 -> case fB buf# s2 of
                                (# s3, v# #) -> case writeDoubleArray# buf# lhsS# acc# s3 of
                                  s4 -> case writeDoubleArray# buf# rhsS# v# s4 of
                                    s5 -> case fC buf# s5 of
                                      (# s6, acc'# #) -> go (plusInt64# i# (intToInt64# 1#)) acc'# s6
                        | otherwise = (# s, acc# #)
                   in go (intToInt64# 0#) acc0# s1
          (FVF fB, FVF fE) -> do
            FVF fC <- compileFastExpr cleanE IM.empty (combSc FSKFloat) (msCombine mon)
            pure $ FVF $ \buf# s0 ->
              case fE buf# s0 of
                (# s1, acc0# #) ->
                  let go !i# !acc# s
                        | isTrue# (ltInt64# i# nEnd#) =
                            case writeInt64Array# buf# iv# i# s of
                              s2 -> case fB buf# s2 of
                                (# s3, v# #) -> case writeFloatArray# buf# (lhsS# *# 2#) acc# s3 of
                                  s4 -> case writeFloatArray# buf# (rhsS# *# 2#) v# s4 of
                                    s5 -> case fC buf# s5 of
                                      (# s6, acc'# #) -> go (plusInt64# i# (intToInt64# 1#)) acc'# s6
                        | otherwise = (# s, acc# #)
                   in go (intToInt64# 0#) acc0# s1
          (FVI fB, FVI fE) -> do
            FVI fC <- compileFastExpr cleanE IM.empty (combSc FSKInt64) (msCombine mon)
            pure $ FVI $ \buf# s0 ->
              case fE buf# s0 of
                (# s1, acc0# #) ->
                  let go !i# !acc# s
                        | isTrue# (ltInt64# i# nEnd#) =
                            case writeInt64Array# buf# iv# i# s of
                              s2 -> case fB buf# s2 of
                                (# s3, v# #) -> case writeInt64Array# buf# lhsS# acc# s3 of
                                  s4 -> case writeInt64Array# buf# rhsS# v# s4 of
                                    s5 -> case fC buf# s5 of
                                      (# s6, acc'# #) -> go (plusInt64# i# (intToInt64# 1#)) acc'# s6
                        | otherwise = (# s, acc# #)
                   in go (intToInt64# 0#) acc0# s1
          (FVB fB, FVB fE) -> do
            FVB fC <- compileFastExpr cleanE IM.empty (combSc FSKBool) (msCombine mon)
            pure $ FVB $ \buf# s0 ->
              case fE buf# s0 of
                (# s1, acc0# #) ->
                  let go !i# !acc# s
                        | isTrue# (ltInt64# i# nEnd#) =
                            case writeInt64Array# buf# iv# i# s of
                              s2 -> case fB buf# s2 of
                                (# s3, v# #) -> case writeInt64Array# buf# lhsS# (intToInt64# acc#) s3 of
                                  s4 -> case writeInt64Array# buf# rhsS# (intToInt64# v#) s4 of
                                    s5 -> case fC buf# s5 of
                                      (# s6, acc'# #) -> go (plusInt64# i# (intToInt64# 1#)) acc'# s6
                        | otherwise = (# s, acc# #)
                   in go (intToInt64# 0#) acc0# s1
  EAnnotate _ _ x -> compileFastExpr env ixSlots scSlots x
  _ -> fastFail
  where
    compileFastCond :: RawExpr Bool -> RawExpr a -> RawExpr a -> FastComp (FastVal a)
    compileFastCond c t f = do
      FVB fc <- compileFastExpr env ixSlots scSlots c
      ft <- compileFastExpr env ixSlots scSlots t
      ff <- compileFastExpr env ixSlots scSlots f
      case (ft, ff) of
        (FVD dt, FVD df) -> pure $ FVD $ \buf# s0 -> case fc buf# s0 of (# s1, 0# #) -> df buf# s1; (# s1, _ #) -> dt buf# s1
        (FVF ft1, FVF ff1) -> pure $ FVF $ \buf# s0 -> case fc buf# s0 of (# s1, 0# #) -> ff1 buf# s1; (# s1, _ #) -> ft1 buf# s1
        (FVI it, FVI if1) -> pure $ FVI $ \buf# s0 -> case fc buf# s0 of (# s1, 0# #) -> if1 buf# s1; (# s1, _ #) -> it buf# s1
        (FVB bt, FVB bf) -> pure $ FVB $ \buf# s0 -> case fc buf# s0 of (# s1, 0# #) -> bf buf# s1; (# s1, _ #) -> bt buf# s1

    prependFastAct :: FastAct -> FastVal a -> FastVal a
    prependFastAct act (FVD f) = FVD (\buf# s -> f buf# (act buf# s))
    prependFastAct act (FVF f) = FVF (\buf# s -> f buf# (act buf# s))
    prependFastAct act (FVI f) = FVI (\buf# s -> f buf# (act buf# s))
    prependFastAct act (FVB f) = FVB (\buf# s -> f buf# (act buf# s))

compileFastPtrRead :: forall a. (TensorScalar a) => Ptr a -> FastI -> FastComp (FastVal a)
compileFastPtrRead ptr fIx
  | Just Refl <- eqT @a @Double =
      let !(Ptr addr#) = ptr
       in pure $ FVD $ \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> readDoubleOffAddr# addr# (int64ToInt# i#) s1
  | Just Refl <- eqT @a @Float =
      let !(Ptr addr#) = ptr
       in pure $ FVF $ \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> readFloatOffAddr# addr# (int64ToInt# i#) s1
  | Just Refl <- eqT @a @Int64 =
      let !(Ptr addr#) = ptr
       in pure $ FVI $ \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> readInt64OffAddr# addr# (int64ToInt# i#) s1
  | Just Refl <- eqT @a @Bool =
      pure $ FVB $ \buf# s0 ->
        case fIx buf# s0 of
          (# s1, i# #) ->
            case unIOFast (FS.peekElemOff ptr (fromIntegral (I64# i#))) s1 of
              (# s2, b #) -> (# s2, boolToIntHash b #)
  | otherwise = fastFail

compileFastPtrWrite :: forall a. (TensorScalar a) => Ptr a -> FastI -> FastVal a -> FastAct
compileFastPtrWrite ptr fIx fVal =
  case fVal of
    FVD fd ->
      let !(Ptr addr#) = ptr
       in \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> case fd buf# s1 of (# s2, v# #) -> writeDoubleOffAddr# addr# (int64ToInt# i#) v# s2
    FVF ff ->
      let !(Ptr addr#) = ptr
       in \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> case ff buf# s1 of (# s2, v# #) -> writeFloatOffAddr# addr# (int64ToInt# i#) v# s2
    FVI fi ->
      let !(Ptr addr#) = ptr
       in \buf# s0 -> case fIx buf# s0 of (# s1, i# #) -> case fi buf# s1 of (# s2, v# #) -> writeInt64OffAddr# addr# (int64ToInt# i#) v# s2
    FVB fb ->
      \buf# s0 -> case fIx buf# s0 of
        (# s1, i# #) -> case fb buf# s1 of
          (# s2, b# #) -> case unIOFast (FS.pokeElemOff ptr (fromIntegral (I64# i#)) (isTrue# b#)) s2 of (# s3, () #) -> s3

tryCompileFastForStridedIO ::
  forall a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr a ->
  Ptr a ->
  Maybe (Int64 -> Int64 -> Int64 -> IO ())
tryCompileFastForStridedIO env ixVar body outPtr =
  case runFastComp comp 1 of
    Nothing -> Nothing
    Just (act, nSlots) ->
      Just $ \start end stride ->
        withFastSlotBuf nSlots $ \buf# ->
          runFastStridedLoop buf# 0 start end stride act
  where
    comp :: FastComp FastAct
    comp = do
      fv <- compileFastExpr env (IM.singleton ixVar 0) IM.empty body
      let fIdx buf# s = readInt64Array# buf# 0# s
      pure (compileFastPtrWrite outPtr fIdx fv)

tryRunFastForRangeIO ::
  forall a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr a ->
  Ptr a ->
  Int64 ->
  Int64 ->
  Int64 ->
  Maybe (IO ())
tryRunFastForRangeIO env ixVar body outPtr start end stride =
  fmap (\f -> f start end stride) (tryCompileFastForStridedIO env ixVar body outPtr)

tryRunFastClusterBindingsRangeIO ::
  LowerEnv IO Identity ->
  Int ->
  [SomeClusterBinding] ->
  Int64 ->
  Int64 ->
  Int64 ->
  Maybe (IO ())
tryRunFastClusterBindingsRangeIO env ixVar bindings start end stride =
  case runFastComp (go IM.empty bindings) 1 of
    Nothing -> Nothing
    Just (act, nSlots) ->
      Just $
        withFastSlotBuf nSlots $ \buf# ->
          runFastStridedLoop buf# 0 start end stride act
  where
    fIdx :: FastI
    fIdx buf# s = readInt64Array# buf# 0# s

    go :: IM.IntMap (Int, FastSlotKind) -> [SomeClusterBinding] -> FastComp FastAct
    go _ [] = pure (\_ s -> s)
    go scSlots (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr b) : rest) = do
      case (isMan, digestLayoutInfo env dig) of
        (True, Just _) -> fastFail
        _ -> pure ()
      fv <- compileFastExpr env (IM.singleton ixVar 0) scSlots expr
      let writeOut :: FastVal b -> FastAct
          writeOut val =
            if isMan
              then let !(Identity dstPtr) = lookupDigestPtr @b dig env in compileFastPtrWrite dstPtr fIdx val
              else \_ s -> s
      case rest of
        [] ->
          if isMan
            then pure (writeOut fv)
            else case fv of
              FVD fd -> pure (\buf# s -> case fd buf# s of (# s1, _ #) -> s1)
              FVF ff -> pure (\buf# s -> case ff buf# s of (# s1, _ #) -> s1)
              FVI fi -> pure (\buf# s -> case fi buf# s of (# s1, _ #) -> s1)
              FVB fb -> pure (\buf# s -> case fb buf# s of (# s1, _ #) -> s1)
        _ -> do
          slot@(I# slot#) <- allocFastSlot
          case fv of
            FVD fd -> do
              restAct <- go (IM.insert sVar (slot, FSKDouble) scSlots) rest
              let !wAct =
                    if isMan
                      then
                        let !(Identity (Ptr addr#)) = lookupDigestPtr @Double dig env
                         in \buf# s0 -> case fd buf# s0 of
                              (# s1, v# #) -> case readInt64Array# buf# 0# s1 of
                                (# s2, i# #) -> case writeDoubleOffAddr# addr# (int64ToInt# i#) v# s2 of
                                  s3 -> restAct buf# (writeDoubleArray# buf# slot# v# s3)
                      else \buf# s0 -> case fd buf# s0 of
                        (# s1, v# #) -> restAct buf# (writeDoubleArray# buf# slot# v# s1)
              pure wAct
            FVF ff -> do
              restAct <- go (IM.insert sVar (slot, FSKFloat) scSlots) rest
              let !wAct =
                    if isMan
                      then
                        let !(Identity (Ptr addr#)) = lookupDigestPtr @Float dig env
                         in \buf# s0 -> case ff buf# s0 of
                              (# s1, v# #) -> case readInt64Array# buf# 0# s1 of
                                (# s2, i# #) -> case writeFloatOffAddr# addr# (int64ToInt# i#) v# s2 of
                                  s3 -> restAct buf# (writeFloatArray# buf# (slot# *# 2#) v# s3)
                      else \buf# s0 -> case ff buf# s0 of
                        (# s1, v# #) -> restAct buf# (writeFloatArray# buf# (slot# *# 2#) v# s1)
              pure wAct
            FVI fi -> do
              restAct <- go (IM.insert sVar (slot, FSKInt64) scSlots) rest
              let !wAct =
                    if isMan
                      then
                        let !(Identity (Ptr addr#)) = lookupDigestPtr @Int64 dig env
                         in \buf# s0 -> case fi buf# s0 of
                              (# s1, v# #) -> case readInt64Array# buf# 0# s1 of
                                (# s2, i# #) -> case writeInt64OffAddr# addr# (int64ToInt# i#) v# s2 of
                                  s3 -> restAct buf# (writeInt64Array# buf# slot# v# s3)
                      else \buf# s0 -> case fi buf# s0 of
                        (# s1, v# #) -> restAct buf# (writeInt64Array# buf# slot# v# s1)
              pure wAct
            FVB fb -> do
              restAct <- go (IM.insert sVar (slot, FSKBool) scSlots) rest
              let !wAct =
                    if isMan
                      then
                        let !(Identity dstPtr) = lookupDigestPtr @Bool dig env
                         in \buf# s0 -> case fb buf# s0 of
                              (# s1, b# #) -> case readInt64Array# buf# 0# s1 of
                                (# s2, i# #) -> case unIOFast (FS.pokeElemOff dstPtr (fromIntegral (I64# i#)) (isTrue# b#)) s2 of
                                  (# s3, () #) -> restAct buf# (writeInt64Array# buf# slot# (intToInt64# b#) s3)
                      else \buf# s0 -> case fb buf# s0 of
                        (# s1, b# #) -> restAct buf# (writeInt64Array# buf# slot# (intToInt64# b#) s1)
              pure wAct

tryCompileFastSimpleSTStmtsIO ::
  LowerEnv IO Identity ->
  Int ->
  IM.IntMap Int ->
  [STStmt] ->
  Maybe (Int, FastAct)
tryCompileFastSimpleSTStmtsIO env nextSlot0 ixSlots0 stms =
  case runFastComp (goList ixSlots0 stms) nextSlot0 of
    Nothing -> Nothing
    Just (act, nSlots) -> Just (nSlots, act)
  where
    goList :: IM.IntMap Int -> [STStmt] -> FastComp FastAct
    goList _ [] = pure (\_ s -> s)
    goList ixS [st] = goOne ixS st
    goList ixS (st : rest) = do
      a1 <- goOne ixS st
      a2 <- goList ixS rest
      pure (\buf# s -> a2 buf# (a1 buf# s))

    goOne :: IM.IntMap Int -> STStmt -> FastComp FastAct
    goOne ixS = \case
      STWriteMTab tid _ ix (valE :: RawExpr b) -> do
        fIx <- compileFastIx env ixS IM.empty ix
        fVal <- compileFastExpr env ixS IM.empty valE
        let !(Identity p) = lookupMTabPtr @b env tid
        pure (compileFastPtrWrite p fIx fVal)
      STWriteRef _ (EReduce {}) -> fastFail
      STWriteRef rid (valE :: RawExpr b) ->
        case IM.lookup rid (leSTRefs env) of
          Just (SomeRef (ref :: IORef c))
            | Just Refl <- eqT @b @c -> do
                fVal <- compileFastExpr env ixS IM.empty valE
                pure $ case fVal of
                  FVD fd -> \buf# s0 -> case fd buf# s0 of (# s1, v# #) -> case unIOFast (writeIORef ref (D# v#)) s1 of (# s2, () #) -> s2
                  FVF ff -> \buf# s0 -> case ff buf# s0 of (# s1, v# #) -> case unIOFast (writeIORef ref (F# v#)) s1 of (# s2, () #) -> s2
                  FVI fi -> \buf# s0 -> case fi buf# s0 of (# s1, v# #) -> case unIOFast (writeIORef ref (I64# v#)) s1 of (# s2, () #) -> s2
                  FVB fb -> \buf# s0 -> case fb buf# s0 of (# s1, b# #) -> case unIOFast (writeIORef ref (isTrue# b#)) s1 of (# s2, () #) -> s2
          _ -> fastFail
      STWhen cond body -> do
        FVB fc <- compileFastExpr env ixS IM.empty cond
        fBody <- goList ixS body
        pure (\buf# s0 -> case fc buf# s0 of (# s1, 0# #) -> s1; (# s1, _ #) -> fBody buf# s1)
      STFor sh v body -> do
        let !(I64# nEnd#) = fromIntegral (sixEvalSize (leDimEnv env) sh)
        slot@(I# slot#) <- allocFastSlot
        fBody <- goList (IM.insert v slot ixS) body
        pure $ \buf# s0 ->
          let go !i# s
                | isTrue# (ltInt64# i# nEnd#) =
                    case writeInt64Array# buf# slot# i# s of
                      s1 -> go (plusInt64# i# (intToInt64# 1#)) (fBody buf# s1)
                | otherwise = s
           in go (intToInt64# 0#) s0
      STWhile cond body -> do
        FVB fc <- compileFastExpr env ixS IM.empty cond
        fBody <- goList ixS body
        pure $ \buf# s0 ->
          let go s = case fc buf# s of
                (# s1, 0# #) -> s1
                (# s1, _ #) -> go (fBody buf# s1)
           in go s0
      _ -> fastFail

tryRunFastSimpleSTParForIO ::
  LowerEnv IO Identity ->
  Int ->
  [STStmt] ->
  Maybe (Int64 -> Int64 -> Int64 -> IO ())
tryRunFastSimpleSTParForIO env ixVar body =
  case tryCompileFastSimpleSTStmtsIO env 1 (IM.singleton ixVar 0) body of
    Nothing -> Nothing
    Just (nSlots, act) ->
      Just $ \start end stride ->
        withFastSlotBuf nSlots $ \buf# ->
          runFastStridedLoop buf# 0 start end stride act

tryCompileFastBoolIO :: LowerEnv IO Identity -> RawExpr Bool -> Maybe (IO Bool)
tryCompileFastBoolIO env cond =
  case runFastComp (compileFastExpr env IM.empty IM.empty cond) 0 of
    Nothing -> Nothing
    Just (FVB fc, nSlots) ->
      Just $
        withFastSlotBuf nSlots $ \buf# ->
          IO (\s -> case fc buf# s of (# s1, b# #) -> (# s1, isTrue# b# #))

tryCompileFastExpr1IO ::
  forall a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr a ->
  Maybe (Int64 -> IO a)
tryCompileFastExpr1IO env ixVar expr =
  case runFastComp (compileFastExpr env (IM.singleton ixVar 0) IM.empty expr) 1 of
    Nothing -> Nothing
    Just (fv, nSlots) ->
      Just $ \(I64# idx#) ->
        withFastSlotBuf nSlots $ \buf# ->
          IO $ \s0 ->
            case writeInt64Array# buf# 0# idx# s0 of
              s1 -> case fv of
                FVD fd -> case fd buf# s1 of (# s2, d# #) -> (# s2, D# d# #)
                FVF ff -> case ff buf# s1 of (# s2, f# #) -> (# s2, F# f# #)
                FVI fi -> case fi buf# s1 of (# s2, i# #) -> (# s2, I64# i# #)
                FVB fb -> case fb buf# s1 of (# s2, b# #) -> (# s2, isTrue# b# #)

-- | Default serial lowering hooks (portable CPU, 'IO', 'ERunSTScalar', and
-- single-thread CUDA).
{-# INLINABLE defaultSerialSTHooks #-}
defaultSerialSTHooks ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STLowerHooks m e
defaultSerialSTHooks = hooks
  where
    hooks =
      STLowerHooks
        { sthNewMTabInit = \n getVal dstPtr ->
            rangeM 0 (fromIntegral n) $ \i ->
              getVal i >>= \v -> pokeElemOff dstPtr v i,
          sthWriteMTab = \dstPtr ord v -> pokeElemOff dstPtr v ord,
          sthParFor = \extraBuf curOff curEnv inits sh v body -> do
            let n = fromIntegral (sixEvalSize (leDimEnv curEnv) sh) :: e Int64
            case compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) curEnv (IM.singleton v id) IM.empty body of
              Just fBody -> rangeM 0 n fBody
              Nothing ->
                rangeM 0 n $ \i -> do
                  let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
                  _ <- evalSTStmtsWithHooks hooks extraBuf curOff env1 inits body
                  pure (),
          sthReduce = evalSTReduceSerial,
          sthContractUpdate = evalSTContractUpdateGeneric
        }

-- | Portable serial monoid reduction for 'STReduce'.
{-# INLINABLE evalSTReduceSerial #-}
evalSTReduceSerial ::
  forall i a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr a ->
  Int ->
  LowerEnv m e ->
  m ()
evalSTReduceSerial mon sh v bodyE rid env =
  let dEnv = leDimEnv env
      nInt = sixEvalSize dEnv sh
   in case msFastKind mon of
        MonoidFastLogAddExp
          | nInt > 0, Just Refl <- eqT @a @Float -> do
              fin <- evalPeeledLSE @Float dEnv nInt v bodyE env
              writeSTRefVal env rid fin
          | nInt > 0, Just Refl <- eqT @a @Double -> do
              fin <- evalPeeledLSE @Double dEnv nInt v bodyE env
              writeSTRefVal env rid fin
        _ ->
          case lowerMonoidSpec mon of
            LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
              withJanusType @a @e $
                withJanusType @acc @e $ do
                  let n = fromIntegral nInt :: e Int64
                      !fBody = compileExpr1 env v bodyE
                      !combFn = compileLoweredCombine dEnv mon combineM
                  accRef <- emptyM dEnv >>= newRef
                  rangeHintM (LoopHint (Just 4) True 1) 0 n $ \i -> do
                    val <- fBody i
                    cur <- readRef accRef
                    inj <- injectM dEnv val
                    nxt <- combFn cur inj
                    writeRef accRef nxt
                  fin <- readRef accRef >>= finalizeM dEnv
                  writeSTRefVal env rid fin

writeSTRefVal ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  LowerEnv m e ->
  Int ->
  e a ->
  m ()
writeSTRefVal env rid val =
  withJanusType @a @e $
    case IM.lookup rid (leSTRefs env) of
      Just (SomeRef (r :: Ref m e c)) ->
        case eqT @a @c of
          Just Refl -> writeRef r val
          Nothing -> error "writeSTRefVal: STRef type mismatch"
      Nothing -> error ("writeSTRefVal: unbound STRef " <> show rid)

lookupMTabPtr ::
  forall a m e.
  (TensorScalar a) =>
  LowerEnv m e ->
  Int ->
  e (Ptr a)
lookupMTabPtr env tid =
  case IM.lookup tid (leSTMTabs env) of
    Just (SomeMTabPtr _ (p :: e (Ptr c))) ->
      case eqT @a @c of
        Just Refl -> p
        Nothing -> error ("lookupMTabPtr: MTab type mismatch for id " <> show tid)
    Nothing -> error ("lookupMTabPtr: unbound MTab " <> show tid)

-- | Polymorphic subtraction over any numeric 'TensorScalar'.
scalarSubE :: forall e a. (ExpJanus e, TensorScalar a) => e a -> e a -> e a
scalarSubE x y
  | Just Refl <- eqT @a @Float = x - y
  | Just Refl <- eqT @a @Double = x - y
  | Just Refl <- eqT @a @(Complex Float) = x - y
  | Just Refl <- eqT @a @(Complex Double) = x - y
  | Just Refl <- eqT @a @Int32 = x - y
  | Just Refl <- eqT @a @Int64 = x - y
  | Just Refl <- eqT @a @Word32 = x - y
  | Just Refl <- eqT @a @Word64 = x - y
  | otherwise = error "scalarSubE: non-numeric TensorScalar"

-- | Portable generic strided 2D contraction update for 'STContractUpdate'
-- over any open-world 'TensorSemiring' and triangular mask.
evalSTContractUpdateGeneric ::
  forall sr a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorSemiring sr a) =>
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice a ->
  STMTabSlice a ->
  STMTabSlice a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
evalSTContractUpdateGeneric pSR mode sA sB sC tri env =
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
      let aPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sA)) (rOffA * ldA + cOffA)
          bPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sB)) (rOffB * ldB + cOffB)
          cPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sC)) (rOffC * ldC + cOffC)
          readSlice op ptr ld r c = do
            let idx = case op of
                  STOpNoTrans -> r * ld + c
                  STOpTrans -> c * ld + r
                  STOpConjTrans -> c * ld + r
            v <- peekElemOff ptr idx
            pure $ case op of
              STOpConjTrans -> scalarConjE (Proxy @a) v
              _ -> v
      rangeM 0 mE $ \i -> do
        let (jLo, jHi) = case tri of
              STTriNone -> (0, nE)
              STTriLower -> (0, ifThenElse ((i + 1) `lt` nE) (i + 1) nE)
              STTriUpper -> (ifThenElse (i `lt` nE) i nE, nE)
        rangeM jLo jHi $ \j -> do
          accRef <- newRef (semiringZero pSR (Proxy @a))
          rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
            va <- readSlice (smsOp sA) aPtr ldA i k
            vb <- readSlice (smsOp sB) bPtr ldB k j
            cur <- readRef accRef
            writeRef accRef (semiringFMA pSR cur va vb)
          res <- readRef accRef
          let cIdx = i * ldC + j
          case mode of
            STAssign -> pokeElemOff cPtr res cIdx
            STAddAssign -> do
              old <- peekElemOff cPtr cIdx
              pokeElemOff cPtr (semiringAdd pSR old res) cIdx
            STSubAssign -> do
              old <- peekElemOff cPtr cIdx
              pokeElemOff cPtr (scalarSubE old res) cIdx

evalSTStmtWithHooks ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  STStmt ->
  m (LowerEnv m e, Int)
evalSTStmtWithHooks hooks extraBuf extraOff env inits = \case
  STNewRef rid (EReduce _ mon sh v bodyE :: RawExpr b) ->
    withJanusType @b @e $ do
      r <- newRef (scalarZeroE (Proxy @b))
      let env' = env {leSTRefs = IM.insert rid (SomeRef r) (leSTRefs env)}
      sthReduce hooks mon sh v bodyE rid env'
      pure (env', extraOff)
  STNewRef rid (initE :: RawExpr b) ->
    withJanusType @b @e $ do
      v <- evalExprE env initE
      r <- newRef v
      pure (env {leSTRefs = IM.insert rid (SomeRef r) (leSTRefs env)}, extraOff)
  STWriteRef rid (EReduce _ mon sh v bodyE :: RawExpr b) -> do
    sthReduce hooks mon sh v bodyE rid env
    pure (env, extraOff)
  STWriteRef rid (valE :: RawExpr b) ->
    withJanusType @b @e $ do
      v <- evalExprE env valE
      writeSTRefVal env rid v
      pure (env, extraOff)
  STNewMTab tid sh (initNode :: RawNode j b) ->
    withJanusType @b @e $ do
      let n = sixEvalSize (leDimEnv env) sh
          szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
          dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
          !initElem = case IM.lookup tid inits of
            Just (SomeSTInit _ lv (initExpr :: RawExpr c)) ->
              case eqT @b @c of
                Just Refl -> compileExpr1 env lv initExpr
                Nothing ->
                  let !pSrc = lookupNodePtr initNode env
                      !mLay = nodeLayoutInfo env initNode
                   in case mLay of
                        Nothing -> peekElemOff pSrc
                        Just lay -> readPtrWithLayout (Just lay) pSrc
            Nothing ->
              let !pSrc = lookupNodePtr initNode env
                  !mLay = nodeLayoutInfo env initNode
               in case mLay of
                    Nothing -> peekElemOff pSrc
                    Just lay -> readPtrWithLayout (Just lay) pSrc
      sthNewMTabInit hooks n initElem dstPtr
      pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned)
  STWriteMTab tid _ ix (valE :: RawExpr b) ->
    withJanusType @b @e $ do
      ord <- evalIxE env ix
      v <- evalExprE env valE
      let p = lookupMTabPtr @b env tid
      sthWriteMTab hooks p ord v
      pure (env, extraOff)
  STFor sh v body -> do
    let nInt = sixEvalSize (leDimEnv env) sh
        n = fromIntegral nInt :: e Int64
    case compileSimpleSTStmts (sthWriteMTab hooks) env (IM.singleton v id) IM.empty body of
      Just fBody
        | nInt <= 4 -> forM_ [0 .. nInt - 1] $ \k -> fBody (fromIntegral k)
        | otherwise -> rangeM 0 n fBody
      Nothing ->
        rangeM 0 n $ \i -> do
          let env' = env {leIxVars = IM.insert v i (leIxVars env)}
          _ <- evalSTStmtsWithHooks hooks extraBuf extraOff env' inits body
          pure ()
    pure (env, extraOff)
  STParFor sh v body -> do
    sthParFor hooks extraBuf extraOff env inits sh v body
    pure (env, extraOff)
  STReduce mon sh v bodyE rid -> do
    sthReduce hooks mon sh v bodyE rid env
    pure (env, extraOff)
  STContractUpdate (SomeSemiring (pSR :: Proxy sr)) mode sA sB sC tri -> do
    sthContractUpdate hooks pSR mode sA sB sC tri env
    pure (env, extraOff)
  STWhile cond body -> do
    let !fCond = runCE (compileExprGo env IM.empty IM.empty cond)
    case compileSimpleSTStmts (sthWriteMTab hooks) env IM.empty IM.empty body of
      Just fBody ->
        whileM true $ \cont -> do
          c <- fCond ()
          ifThenElseM_ c (fBody ()) (writeRef cont false)
      Nothing ->
        whileM true $ \cont -> do
          c <- fCond ()
          ifThenElseM_
            c
            (evalSTStmtsWithHooks hooks extraBuf extraOff env inits body >> pure ())
            (writeRef cont false)
    pure (env, extraOff)
  STWhen cond body -> do
    c <- evalExprE env cond
    whenM_ c (evalSTStmtsWithHooks hooks extraBuf extraOff env inits body >> pure ())
    pure (env, extraOff)

constFillOfNode :: RawNode j b -> Maybe b
constFillOfNode = \case
  NAnnotate _ _ inner -> constFillOfNode inner
  NFor _ _ _ (ELit _ v) -> Just v
  _ -> Nothing

evalSTStmtWithPlan ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STMTabPlan ->
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  IS.IntSet ->
  STStmt ->
  m (LowerEnv m e, Int, IS.IntSet)
evalSTStmtWithPlan stPlan hooks extraBuf extraOff env inits aliasedOuts = \case
  STNewMTab tid sh (initNode :: RawNode j b) ->
    withJanusType @b @e $ do
      let n = sixEvalSize (leDimEnv env) sh
          szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
          !initElem = case IM.lookup tid inits of
            Just (SomeSTInit _ lv (initExpr :: RawExpr c)) ->
              case eqT @b @c of
                Just Refl -> compileExpr1 env lv initExpr
                Nothing ->
                  let !pSrc = lookupNodePtr initNode env
                      !mLay = nodeLayoutInfo env initNode
                   in case mLay of
                        Nothing -> peekElemOff pSrc
                        Just lay -> readPtrWithLayout (Just lay) pSrc
            Nothing ->
              case constFillOfNode initNode of
                Just cVal ->
                  let !litV = evalLitE @e cVal
                   in \_ -> pure litV
                Nothing ->
                  let !pSrc = lookupNodePtr initNode env
                      !mLay = nodeLayoutInfo env initNode
                   in case mLay of
                        Nothing -> peekElemOff pSrc
                        Just lay -> readPtrWithLayout (Just lay) pSrc
      case IM.lookup tid (stmpDirectOutIds stPlan) of
        Just outDig | isNothing (digestLayoutInfo env outDig) -> do
          let dstPtr = lookupDigestPtr @b outDig env
              sameAsSrc =
                IM.notMember tid inits
                  && resolveEnvAlias (leAliases env) (rawNodeDigest initNode) == resolveEnvAlias (leAliases env) outDig
              skipInit = IS.member tid (stmpSkipInitIds stPlan) || sameAsSrc
          unless skipInit $ sthNewMTabInit hooks n initElem dstPtr
          pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, IS.insert tid aliasedOuts)
        _
          | IS.member tid (stmpReadOnlyIds stPlan),
            IM.notMember tid inits,
            isNothing (nodeLayoutInfo env initNode) ->
              let dstPtr = lookupNodePtr initNode env
               in pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, aliasedOuts)
          | otherwise -> do
              let dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
              unless (IS.member tid (stmpSkipInitIds stPlan)) $
                sthNewMTabInit hooks n initElem dstPtr
              pure (env {leSTMTabs = IM.insert tid (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, aliasedOuts)
  other -> do
    (env', off') <- evalSTStmtWithHooks hooks extraBuf extraOff env inits other
    pure (env', off', aliasedOuts)

evalSTStmtsWithPlan ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STMTabPlan ->
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  m (LowerEnv m e, Int, IS.IntSet)
evalSTStmtsWithPlan stPlan hooks extraBuf off0 env0 inits = go off0 env0 IS.empty
  where
    go off env aliased [] = pure (env, off, aliased)
    go off env aliased (s : ss) = do
      (env', off', aliased') <- evalSTStmtWithPlan stPlan hooks extraBuf off env inits aliased s
      go off' env' aliased' ss

evalSTStmtsWithHooks ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  m (LowerEnv m e, Int)
evalSTStmtsWithHooks _ _ off env _ [] = pure (env, off)
evalSTStmtsWithHooks hooks extraBuf off env inits (s : ss) = do
  (env', off') <- evalSTStmtWithHooks hooks extraBuf off env inits s
  evalSTStmtsWithHooks hooks extraBuf off' env' inits ss

evalSTStmtE ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  STStmt ->
  m (LowerEnv m e, Int)
evalSTStmtE extraBuf extraOff env = evalSTStmtWithHooks defaultSerialSTHooks extraBuf extraOff env IM.empty

evalSTStmtsE ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  [STStmt] ->
  m (LowerEnv m e, Int)
evalSTStmtsE extraBuf off env = evalSTStmtsWithInits extraBuf off env IM.empty

-- | Like 'evalSTStmtsE', supporting fused inlined 'STNewMTab' initializers so
-- 'ClusterRunST' initializes mutable tables directly without an intermediate buffer.
evalSTStmtsWithInits ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt] ->
  m (LowerEnv m e, Int)
evalSTStmtsWithInits = evalSTStmtsWithHooks defaultSerialSTHooks

data SomePackedItem e where
  SPIPtr :: !(e (Ptr Word8)) -> SomePackedItem e
  SPIScalar :: (TensorScalar a) => !(e a) -> SomePackedItem e

withPackedItems ::
  forall e r.
  (ExpJanus e) =>
  [SomePackedItem e] ->
  ( forall ts.
    LocalArgs e ts ->
    (forall e0. (ExpJanus e0) => LocalArgs e0 ts -> [SomePackedItem e0]) ->
    r
  ) ->
  r
withPackedItems [] k = k LANil (const [])
withPackedItems (SPIPtr p : rest) k =
  withJanusType @(Ptr Word8) @e $
    withPackedItems rest $ \rArgs unpackRest ->
      k (LACons p rArgs) (\(LACons p0 r0) -> SPIPtr p0 : unpackRest r0)
withPackedItems (SPIScalar (v :: e a) : rest) k =
  withJanusType @a @e $
    withPackedItems rest $ \rArgs unpackRest ->
      k (LACons v rArgs) (\(LACons v0 r0) -> SPIScalar v0 : unpackRest r0)

-- | CPU-accelerated 'TensorST' lowering hooks:
--
-- * 'STParFor': dispatches via Argobots 'parallelForRangeM' when the trip count
--   exceeds 'ccParallelThreshold' and the body has no outer 'STRef' writes or
--   'STNewMTab' allocations.
-- * 'STReduce': unrolled monoid reduction.
-- * 'STContractUpdate': dispatches directly to BLIS-3 SIMD ('blisGemmUpdateSIMD'
--   \/ 'blisSyrkUpdateSIMD') or Phase-3 'solvePhase3LinalgBlockSize'-tiled
--   triangular BLIS updates for 'StandardSR' floating\/complex types.
-- | Estimate per-iteration work of an expression (in approximate scalar ops,
-- capped at 100000) so low-trip heavy loops (e.g. MCTS rollouts @n=3@,
-- PSO particles @n=48@, CTC DP @n=24@, Levenshtein pairs @n=25@) parallelize
-- on Argobots while tiny loops stay serial.
estExprWork :: forall a. DimEnv -> RawExpr a -> Int
estExprWork dEnv = min 100000 . goE 0
  where
    goH :: Int -> HExprArgs ts -> Int
    goH _ HANil = 0
    goH d (HACons e r) = goE d e + goH d r

    goE :: forall b. Int -> RawExpr b -> Int
    goE d e
      | d >= 6 = 8
      | otherwise = case e of
          EReduce _ _ sh _ b -> min 50000 (max 1 (sixEvalSize dEnv sh) * max 3 (goE (d + 1) b))
          ERunSTScalar _ (STProgram ss r) -> min 100000 (estSTStmtsWork dEnv ss + goE (d + 1) r)
          EUnOp _ op x -> (case op of UNeg -> 1; UAbs -> 1; UNot -> 1; UConj -> 1; _ -> 12) + goE (d + 1) x
          EBinOp _ op x y -> (case op of BDiv -> 8; BPow -> 16; _ -> 1) + goE (d + 1) x + goE (d + 1) y
          EIf _ c t f -> 2 + goE (d + 1) c + goE (d + 1) t + goE (d + 1) f
          ESelect _ c t f -> 2 + goE (d + 1) c + goE (d + 1) t + goE (d + 1) f
          ELet _ _ r b -> goE (d + 1) r + goE (d + 1) b
          EScalarPrim _ _ args -> 16 + goH (d + 1) args
          EIndex {} -> 2
          EReadMTab {} -> 2
          _ -> 1

estClusterBindingsWork :: DimEnv -> [SomeClusterBinding] -> Int
estClusterBindingsWork dEnv = min 100000 . sum . map (\(SomeClusterBinding _ _ _ _ _ e) -> estExprWork dEnv e)

-- | Estimate per-iteration work of an 'STParFor' body (in approximate scalar
-- ops, capped at 100000) so low-trip heavy loops (e.g. MCTS rollouts @n=3@,
-- PSO particles @n=48@, CTC DP @n=24@) parallelize on Argobots while tiny
-- loops stay serial.
estSTStmtsWork :: DimEnv -> [STStmt] -> Int
estSTStmtsWork dEnv = min 100000 . sum . map goS
  where
    goS :: STStmt -> Int
    goS = \case
      STNewRef _ e -> 2 + estExprWork dEnv e
      STWriteRef _ e -> 2 + estExprWork dEnv e
      STNewMTab _ sh _ -> min 10000 (sixEvalSize dEnv sh)
      STWriteMTab _ _ _ e -> 4 + estExprWork dEnv e
      STFor sh _ body -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goS body)))
      STParFor sh _ body -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goS body)))
      STWhile _ body -> min 100000 (32 * max 8 (sum (map goS body)))
      STWhen _ body -> max 4 (sum (map goS body))
      STReduce _ sh _ e _ -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (estExprWork dEnv e))
      STContractUpdate {} -> 4096

-- | Collect the set of 'STRef' IDs, 'MTab' IDs, and external 'NInput' names
-- referenced inside an 'STStmt' block so 'STParFor' only packs live pointers
-- and scalars into its @par_ctx@ struct.
collectSTBodyRefs :: [STStmt] -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
collectSTBodyRefs = foldl' goS (IS.empty, IS.empty, Set.empty)
  where
    goS :: (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> STStmt -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goS acc = \case
      STNewRef _ e -> goE acc e
      STWriteRef rid e -> let (rs, ms, ns) = goE acc e in (IS.insert rid rs, ms, ns)
      STNewMTab _ _ nd -> goNode acc nd
      STWriteMTab tid _ ix e -> let (rs, ms, ns) = goE (goIx acc ix) e in (rs, IS.insert tid ms, ns)
      STFor _ _ ss -> foldl' goS acc ss
      STParFor _ _ ss -> foldl' goS acc ss
      STWhile c ss -> foldl' goS (goE acc c) ss
      STWhen c ss -> foldl' goS (goE acc c) ss
      STReduce _ _ _ e rid -> let (rs, ms, ns) = goE acc e in (IS.insert rid rs, ms, ns)
      STContractUpdate _ _ sA sB sC _ -> goSl (goSl (goSl acc sA) sB) sC

    goSl :: forall a. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> STMTabSlice a -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goSl (rs, ms, ns) s =
      let acc0 = (rs, IS.insert (smsTabId s) ms, ns)
       in goE (goE (goE (goE (goE acc0 (smsRowOff s)) (smsColOff s)) (smsRows s)) (smsCols s)) (smsRowStride s)

    goIx :: forall j. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> IxExpr j -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goIx acc = \case
      RIxPair a b -> goIx (goIx acc a) b
      RIxFst p -> goIx acc p
      RIxSnd p -> goIx acc p
      RIxInL _ a -> goIx acc a
      RIxInR _ b -> goIx acc b
      RIxTag _ a -> goIx acc a
      RIxUntag a -> goIx acc a
      RIxApplyIso _ a -> goIx acc a
      RIxApplyPrism _ a -> goIx acc a
      RIxFromOrd _ e -> goE acc e
      _ -> acc

    goH :: forall ts. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> HExprArgs ts -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goH acc HANil = acc
    goH acc (HACons e r) = goH (goE acc e) r

    goHN :: forall specs. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> HNodeArgs specs -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goHN acc HNNil = acc
    goHN acc (HNCons n r) = goHN (goNode acc n) r

    goAcc :: forall i a. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> AccumStmt i a -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goAcc acc = \case
      AccumWrite ix e -> goE (goIx acc ix) e
      AccumParFor _ _ ss -> foldl' goAcc acc ss
      AccumWhen c ss -> foldl' goAcc (goE acc c) ss

    goE :: forall a. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> RawExpr a -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goE acc@(rs, ms, ns) = \case
      EReadSTRef _ rid -> (IS.insert rid rs, ms, ns)
      EReadMTab _ tid _ ix -> let (r1, m1, n1) = goIx acc ix in (r1, IS.insert tid m1, n1)
      EOrd _ ix -> goIx acc ix
      EUnOp _ _ x -> goE acc x
      EBinOp _ _ x y -> goE (goE acc x) y
      ECmp _ _ x y -> goE (goE acc x) y
      ESelect _ c t f -> goE (goE (goE acc c) t) f
      EIf _ c t f -> goE (goE (goE acc c) t) f
      ELet _ _ r b -> goE (goE acc r) b
      ECast _ x -> goE acc x
      ERealPart _ x -> goE acc x
      EImagPart _ x -> goE acc x
      EMkComplex _ r i -> goE (goE acc r) i
      EIndex _ nd ix -> goNode (goIx acc ix) nd
      EReduce _ _ _ _ b -> goE acc b
      EScalarPrim _ _ args -> goH acc args
      EAnnotate _ _ x -> goE acc x
      ERunSTScalar _ (STProgram ss r) -> goE (foldl' goS acc ss) r
      EGuardedAffine _ _ ix _ b -> goE (goIx acc ix) b
      _ -> acc

    goNode :: forall j a. (IS.IntSet, IS.IntSet, Set.Set Text.Text) -> RawNode j a -> (IS.IntSet, IS.IntSet, Set.Set Text.Text)
    goNode acc@(rs, ms, ns) = \case
      NInput _ nm _ -> (rs, ms, Set.insert nm ns)
      NFor _ _ _ b -> goE acc b
      NReindex _ _ inner -> goNode acc inner
      NScatter _ _ _ _ _ ix e -> goE (goIx acc ix) e
      NRunAccum _ _ _ (AccumProgram ss) -> foldl' goAcc acc ss
      NRunST _ _ (STProgram ss _) -> foldl' goS acc ss
      NRunSTOut _ call _ -> foldl' goS acc (smcStmts call)
      NScan _ _ initE xs _ _ stepE -> goE (goNode (goE acc initE) xs) stepE
      NAssocScan _ _ _ xs -> goNode acc xs
      NContract _ _ spec -> foldl' (\a (ContractOperand n _) -> goNode a n) acc (csOperands spec)
      NKernelPrim _ call _ -> goHN acc (kcArgs call)
      NIterate _ _ ctxs _ _ initN _ -> goNode (goHN acc ctxs) initN
      NAnnotate _ _ inner -> goNode acc inner

cpuSTHooks ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  STLowerHooks m e
cpuSTHooks simdDict cfg = hooks
  where
    hooks =
      STLowerHooks
        { sthNewMTabInit = \n getVal dstPtr ->
            if n <= 4
              then forM_ [0 .. n - 1] $ \i -> getVal (fromIntegral i) >>= \v -> pokeElemOff dstPtr v (fromIntegral i)
              else
                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral n) $ \i ->
                  getVal i >>= \v -> pokeElemOff dstPtr v i,
          sthWriteMTab = \dstPtr ord v -> pokeElemOff dstPtr v ord,
          sthParFor = \extraBuf curOff curEnv inits sh v body -> do
            let n = sixEvalSize (leDimEnv curEnv) sh
                outerRefs = IM.keysSet (leSTRefs curEnv)
                bodyWork = estSTStmtsWork (leDimEnv curEnv) body
                workThresh = max 2048 (ccParallelThreshold cfg * 4)
                nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
                canPar =
                  ccUseParallel cfg
                    && nCores >= 2
                    && n >= 2
                    && (n >= ccParallelThreshold cfg || n * bodyWork >= workThresh)
                    && not (stStmtsWriteOuterRefs outerRefs body)
                    && not (stStmtsAllocMTab body)
            case simdDict of
              HasCPUSIMD CPUFastIO
                | Just runFast <- tryRunFastSimpleSTParForIO curEnv v body ->
                    runFast 0 (fromIntegral n) 1
              _
                | canPar -> do
                let (usedRefs, usedMTabs, usedIns) = collectSTBodyRefs body
                    inputPairs = [p | p@(nm, _) <- Map.toAscList (leInputs curEnv), Set.member nm usedIns]
                    inputNames = map fst inputPairs
                    extraOutPairs = Map.toAscList (leExtraOuts curEnv)
                    extraOutDigs = map fst extraOutPairs
                    mtabPairs = [p | p@(tid, _) <- IM.toAscList (leSTMTabs curEnv), IS.member tid usedMTabs]
                    ixPairs = IM.toAscList (leIxVars curEnv)
                    scPairs = IM.toAscList (leScalarVars curEnv)
                    refPairs = [p | p@(rid, _) <- IM.toAscList (leSTRefs curEnv), IS.member rid usedRefs]
                    nExtra = length extraOutPairs
                    nIn = length inputPairs
                    nMTab = length mtabPairs
                    nIx = length ixPairs
                    nSc = length scPairs
                refVals <-
                  mapM
                    ( \(_, SomeRef (r :: Ref m e a)) ->
                        withJanusType @a @e (SPIScalar <$> readRef r)
                    )
                    refPairs
                let sameExtraBuf = curOff == 0
                    basePtrs =
                      if sameExtraBuf
                        then [leScratch curEnv, leRootOut curEnv]
                        else [leScratch curEnv, leRootOut curEnv, extraBuf]
                    ptrItems =
                      map SPIPtr
                        ( basePtrs
                            <> map snd extraOutPairs
                            <> map snd inputPairs
                            <> [ withJanusType @b @e (fromVoidPtr (toVoidPtr p) :: e (Ptr Word8))
                                 | (_, SomeMTabPtr _ (p :: e (Ptr b))) <- mtabPairs
                               ]
                        )
                    ixItems = [SPIScalar iv | (_, iv) <- ixPairs]
                    scItems = [SPIScalar sv | (_, SomeExp sv) <- scPairs]
                    allItems = ptrItems <> ixItems <> scItems <> refVals
                    grain = max 1 (min (max 16 (n `div` (4 * nCores))) (max 1 (n `div` nCores)))
                    workerCfg = cfg {ccUseParallel = False}
                    runUnpacked ::
                      forall m0 e0.
                      (CmdParWorker m0 e0) =>
                      e0 Int64 ->
                      e0 Int64 ->
                      e0 (Ptr Word8) ->
                      e0 (Ptr Word8) ->
                      e0 (Ptr Word8) ->
                      [SomePackedItem e0] ->
                      m0 ()
                    runUnpacked lo hi wScratch wRootOut wExtraBuf rest0 = do
                      let (wExtraItems, rest1) = splitAt nExtra rest0
                          (wInItems, rest2) = splitAt nIn rest1
                          (wMTabItems, rest3) = splitAt nMTab rest2
                          (wIxItems, rest4) = splitAt nIx rest3
                          (wScItems, wRefItems) = splitAt nSc rest4
                          unPtr (SPIPtr p) = p
                          unPtr _ = error "cpuSTHooks: expected SPIPtr"
                          unIx (SPIScalar (x :: e0 ixT)) =
                            case eqT @ixT @Int64 of
                              Just Refl -> x
                              Nothing -> error "cpuSTHooks: expected Int64 ixVar"
                          unIx _ = error "cpuSTHooks: expected SPIScalar ixVar"
                          rebuildMTab :: (Int, SomeMTabPtr e) -> SomePackedItem e0 -> (Int, SomeMTabPtr e0)
                          rebuildMTab (tid, SomeMTabPtr mSh (_ :: e (Ptr b))) (SPIPtr rawP) =
                            withJanusType @b @e0
                              (tid, SomeMTabPtr mSh (fromVoidPtr (toVoidPtr rawP) :: e0 (Ptr b)))
                          rebuildMTab _ _ = error "cpuSTHooks: expected MTab SPIPtr"
                          rebuildSc (sv, _) (SPIScalar x) = (sv, SomeExp x)
                          rebuildSc _ _ = error "cpuSTHooks: expected scalar var"
                      wRefs <-
                        mapM
                          ( \((rid, _), item) -> case item of
                              SPIScalar (val :: e0 b) ->
                                withJanusType @b @e0 $ do
                                  r0 <- newRef val
                                  pure (rid, SomeRef r0)
                              _ -> error "cpuSTHooks: expected STRef scalar"
                          )
                          (zip refPairs wRefItems)
                      let wEnv =
                            LowerEnv
                              { leDimEnv = leDimEnv curEnv,
                                leInputs = Map.fromList (zip inputNames (map unPtr wInItems)),
                                leScratch = wScratch,
                                leSlots = leSlots curEnv,
                                leAliases = leAliases curEnv,
                                leRootDigest = leRootDigest curEnv,
                                leRootOut = wRootOut,
                                leExtraOuts = Map.fromList (zip extraOutDigs (map unPtr wExtraItems)),
                                leLayouts = leLayouts curEnv,
                                leLayoutDims = leLayoutDims curEnv,
                                leIxVars = IM.fromList (zip (map fst ixPairs) (map unIx wIxItems)),
                                leScalarVars = IM.fromList (zipWith rebuildSc scPairs wScItems),
                                leScalarNodes = Map.empty,
                                leSTRefs = IM.fromList wRefs,
                                leSTMTabs = IM.fromList (zipWith rebuildMTab mtabPairs wMTabItems)
                              }
                          workerHooks = cpuSTHooks NoCPUSIMD workerCfg
                      case compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) wEnv (IM.singleton v id) IM.empty body of
                        Just fBody -> rangeM lo hi fBody
                        Nothing ->
                          rangeM lo hi $ \i -> do
                            let env1 = wEnv {leIxVars = IM.insert v i (leIxVars wEnv)}
                            _ <- evalSTStmtsWithHooks workerHooks wExtraBuf curOff env1 inits body
                            pure ()
                withPackedItems allItems $ \packedArgs unpackArgs ->
                  parallelForRangeM "tensor_st_parfor" 0 (fromIntegral n) (fromIntegral grain) packedArgs $
                    \(_ :: e0 Int32) lo hi wArgs ->
                      case (sameExtraBuf, unpackArgs wArgs) of
                        (True, SPIPtr wScratch : SPIPtr wRootOut : rest0) ->
                          runUnpacked lo hi wScratch wRootOut wScratch rest0
                        (False, SPIPtr wScratch : SPIPtr wRootOut : SPIPtr wExtraBuf : rest0) ->
                          runUnpacked lo hi wScratch wRootOut wExtraBuf rest0
                        _ -> error "cpuSTHooks: packed arg unpack mismatch"
                | otherwise ->
                    case compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) curEnv (IM.singleton v id) IM.empty body of
                  Just fBody -> rangeM 0 (fromIntegral n) fBody
                  Nothing ->
                    rangeM 0 (fromIntegral n) $ \i -> do
                      let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
                      _ <- evalSTStmtsWithHooks hooks extraBuf curOff env1 inits body
                      pure (),
          sthReduce = evalSTReduceCPU simdDict cfg,
          sthContractUpdate = evalSTContractUpdateCPU simdDict cfg
        }

-- | Multi-core Argobots parallel monoid reduction for 'STReduce' on CPU
-- (chunk-privatized into a small stack array with zero atomics and
-- deterministic chunk merge order; falls back to 'evalSTReduceSerial' below
-- threshold or under 'CPUFastIO').
evalSTReduceCPU ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr a ->
  Int ->
  LowerEnv m e ->
  m ()
evalSTReduceCPU simdDict cfg mon sh v bodyE rid curEnv =
  let dEnv = leDimEnv curEnv
      nInt = sixEvalSize dEnv sh
      bodyWork = estExprWork dEnv bodyE
      workThresh = max 2048 (ccParallelThreshold cfg * 4)
      nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
      canPar =
        case simdDict of
          HasCPUSIMD CPUFastIO -> False
          _ ->
            ccUseParallel cfg
              && nCores >= 2
              && nInt >= 2
              && (nInt >= ccParallelThreshold cfg || nInt * bodyWork >= workThresh)
      nChunks = min nInt (max 2 (4 * nCores))
      chunkSize = (nInt + nChunks - 1) `div` nChunks
      actualChunks = (nInt + chunkSize - 1) `div` chunkSize
   in if not canPar || actualChunks < 2
        then evalSTReduceSerial mon sh v bodyE rid curEnv
        else case lowerMonoidSpec mon of
          LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
            withJanusType @a @e $
              withJanusType @acc @e $ do
                let partBytes = max 8 (actualChunks * sizeOf (undefined :: acc))
                    (usedRefs, usedMTabs, usedIns) = collectSTBodyRefs [STWriteRef rid bodyE]
                    inputPairs = [p | p@(nm, _) <- Map.toAscList (leInputs curEnv), Set.member nm usedIns]
                    inputNames = map fst inputPairs
                    extraOutPairs = Map.toAscList (leExtraOuts curEnv)
                    extraOutDigs = map fst extraOutPairs
                    mtabPairs = [p | p@(tid, _) <- IM.toAscList (leSTMTabs curEnv), IS.member tid usedMTabs]
                    ixPairs = IM.toAscList (leIxVars curEnv)
                    scPairs = IM.toAscList (leScalarVars curEnv)
                    refPairs = [p | p@(r0, _) <- IM.toAscList (leSTRefs curEnv), IS.member r0 usedRefs]
                    nExtra = length extraOutPairs
                    nIn = length inputPairs
                    nMTab = length mtabPairs
                    nIx = length ixPairs
                    nSc = length scPairs
                refVals <-
                  mapM
                    ( \(_, SomeRef (r :: Ref m e b)) ->
                        withJanusType @b @e (SPIScalar <$> readRef r)
                    )
                    refPairs
                withStackBytes partBytes $ \rawParts -> do
                  let partsPtr = fromVoidPtr (toVoidPtr rawParts) :: e (Ptr acc)
                      ptrItems =
                        map SPIPtr
                          ( [rawParts, leScratch curEnv, leRootOut curEnv]
                              <> map snd extraOutPairs
                              <> map snd inputPairs
                              <> [ withJanusType @b @e (fromVoidPtr (toVoidPtr p) :: e (Ptr Word8))
                                   | (_, SomeMTabPtr _ (p :: e (Ptr b))) <- mtabPairs
                                 ]
                          )
                      ixItems = [SPIScalar iv | (_, iv) <- ixPairs]
                      scItems = [SPIScalar sv | (_, SomeExp sv) <- scPairs]
                      allItems = ptrItems <> ixItems <> scItems <> refVals
                  withPackedItems allItems $ \packedArgs unpackArgs ->
                    parallelForRangeM "tensor_st_reduce" 0 (fromIntegral actualChunks) 1 packedArgs $
                      \(_ :: e0 Int32) cLo cHi wArgs ->
                        withJanusType @a @e0 $
                          withJanusType @acc @e0 $
                            case unpackArgs wArgs of
                              SPIPtr wPartsRaw : SPIPtr wScratch : SPIPtr wRootOut : rest0 -> do
                                let (wExtraItems, rest1) = splitAt nExtra rest0
                                    (wInItems, rest2) = splitAt nIn rest1
                                    (wMTabItems, rest3) = splitAt nMTab rest2
                                    (wIxItems, rest4) = splitAt nIx rest3
                                    (wScItems, wRefItems) = splitAt nSc rest4
                                    unPtr (SPIPtr p) = p
                                    unPtr _ = error "evalSTReduceCPU: expected SPIPtr"
                                    unIx (SPIScalar (x :: e0 ixT)) =
                                      case eqT @ixT @Int64 of
                                        Just Refl -> x
                                        Nothing -> error "evalSTReduceCPU: expected Int64 ixVar"
                                    unIx _ = error "evalSTReduceCPU: expected SPIScalar ixVar"
                                    rebuildMTab :: (Int, SomeMTabPtr e) -> SomePackedItem e0 -> (Int, SomeMTabPtr e0)
                                    rebuildMTab (tid, SomeMTabPtr mSh (_ :: e (Ptr b))) (SPIPtr rawP) =
                                      withJanusType @b @e0
                                        (tid, SomeMTabPtr mSh (fromVoidPtr (toVoidPtr rawP) :: e0 (Ptr b)))
                                    rebuildMTab _ _ = error "evalSTReduceCPU: expected MTab SPIPtr"
                                    rebuildSc (sv, _) (SPIScalar x) = (sv, SomeExp x)
                                    rebuildSc _ _ = error "evalSTReduceCPU: expected scalar var"
                                wRefs <-
                                  mapM
                                    ( \((r0, _), item) -> case item of
                                        SPIScalar (val :: e0 b) ->
                                          withJanusType @b @e0 $ do
                                            ref0 <- newRef val
                                            pure (r0, SomeRef ref0)
                                        _ -> error "evalSTReduceCPU: expected STRef scalar"
                                    )
                                    (zip refPairs wRefItems)
                                let wEnv =
                                      LowerEnv
                                        { leDimEnv = dEnv,
                                          leInputs = Map.fromList (zip inputNames (map unPtr wInItems)),
                                          leScratch = wScratch,
                                          leSlots = leSlots curEnv,
                                          leAliases = leAliases curEnv,
                                          leRootDigest = leRootDigest curEnv,
                                          leRootOut = wRootOut,
                                          leExtraOuts = Map.fromList (zip extraOutDigs (map unPtr wExtraItems)),
                                          leLayouts = leLayouts curEnv,
                                          leLayoutDims = leLayoutDims curEnv,
                                          leIxVars = IM.fromList (zip (map fst ixPairs) (map unIx wIxItems)),
                                          leScalarVars = IM.fromList (zipWith rebuildSc scPairs wScItems),
                                          leScalarNodes = Map.empty,
                                          leSTRefs = IM.fromList wRefs,
                                          leSTMTabs = IM.fromList (zipWith rebuildMTab mtabPairs wMTabItems)
                                        }
                                    wParts = fromVoidPtr (toVoidPtr wPartsRaw) :: e0 (Ptr acc)
                                    !fBody = compileExpr1 wEnv v bodyE
                                    !combFn = compileLoweredCombine dEnv mon combineM
                                    nE = fromIntegral nInt :: e0 Int64
                                    cSzE = fromIntegral chunkSize :: e0 Int64
                                rangeM cLo cHi $ \cIdx -> do
                                  let iLo = cIdx * cSzE
                                      iHiRaw = iLo + cSzE
                                      iHi = ifThenElse (iHiRaw `lt` nE) iHiRaw nE
                                  accRef <- emptyM dEnv >>= newRef
                                  rangeHintM (LoopHint (Just 4) True 1) iLo iHi $ \i -> do
                                    val <- fBody i
                                    cur <- readRef accRef
                                    inj <- injectM dEnv val
                                    nxt <- combFn cur inj
                                    writeRef accRef nxt
                                  partVal <- readRef accRef
                                  pokeElemOff wParts partVal cIdx
                              _ -> error "evalSTReduceCPU: packed arg unpack mismatch"
                  let !combHost = compileLoweredCombine dEnv mon combineM
                  totRef <- emptyM dEnv >>= newRef
                  rangeM 0 (fromIntegral actualChunks) $ \cIdx -> do
                    cur <- readRef totRef
                    pv <- peekElemOff partsPtr cIdx
                    nxt <- combHost cur pv
                    writeRef totRef nxt
                  finAcc <- readRef totRef
                  finVal <- finalizeM dEnv finAcc
                  writeSTRefVal curEnv rid finVal

evalSTContractUpdateCPU ::
  forall sr a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice a ->
  STMTabSlice a ->
  STMTabSlice a ->
  STTriMask ->
  LowerEnv m e ->
  m ()
evalSTContractUpdateCPU simdDict cfg pSR mode sA sB sC tri env =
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
          let aPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sA)) (rOffA * ldA + cOffA)
              bPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sB)) (rOffB * ldB + cOffB)
              cPtr = ptrIndex (lookupMTabPtr @a env (smsTabId sC)) (rOffC * ldC + cOffC)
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
              usePar = ccUseParallel cfg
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
              evalStaticInt :: RawExpr Int64 -> Maybe Int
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
                case IM.lookup tid (leSTMTabs env) of
                  Just (SomeMTabPtr (SIxProd sRow sCol) _) ->
                    let rDim = sixEvalSize (leDimEnv env) sRow
                        cDim = sixEvalSize (leDimEnv env) sCol
                     in if evalStaticInt strideE == Just cDim
                          then Just (rDim, cDim)
                          else Nothing
                  _ -> Nothing
              mCBounds = mtab2DBounds (smsTabId sC) (smsRowStride sC)
              mABounds = mtab2DBounds (smsTabId sA) (smsRowStride sA)
              maxM =
                case evalStaticInt (smsRows sC) of
                  Just v -> Just v
                  Nothing -> fst <$> mCBounds
              maxN =
                case evalStaticInt (smsCols sC) of
                  Just v -> Just v
                  Nothing -> snd <$> mCBounds
              maxK =
                case evalStaticInt (smsCols sA) of
                  Just v -> Just v
                  Nothing ->
                    (\(r, c) -> case smsOp sA of STOpNoTrans -> c; _ -> r) <$> mABounds
              readS op ptr ld r c = do
                let idx = case op of STOpNoTrans -> r * ld + c; _ -> c * ld + r
                v <- peekElemOff ptr idx
                pure $ case op of STOpConjTrans -> scalarConjE (Proxy @a) v; _ -> v
              runGemm bounds mm nn kk pA sldA pB sldB pC sldC =
                case simdDict of
                  HasCPUSIMD _ | allowSimd ->
                    blisGemmUpdateSIMDWithBounds bounds usePar nCores vwHint tA tB wbMode mm nn kk pA sldA pB sldB pC sldC
                  _ ->
                    blisGemmUpdateGeneric tA tB wbMode mm nn kk pA sldA pB sldB pC sldC
          case tri of
            STTriNone
              | maxN == Just 1 ->
                  -- Zero-scratch direct GEMV fast path when N <= 1 (e.g. solveTriangularVec)
                  whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $
                    rangeM 0 mE $ \i -> do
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
              | otherwise ->
                  runGemm (maxM, maxN, maxK) mE nE kE aPtr ldA bPtr ldB cPtr ldC
            _
              | isSelfSyrk ->
                  let uplo = case tri of STTriLower -> LowerTri; _ -> UpperTri
                   in case simdDict of
                        HasCPUSIMD _ | allowSimd ->
                          blisSyrkUpdateSIMDWithBounds (maxM, maxK) usePar nCores vwHint uplo tA wbMode mE kE aPtr ldA cPtr ldC
                        _ ->
                          blisSyrkUpdateGeneric uplo tA wbMode mE kE aPtr ldA cPtr ldC
              | otherwise -> do
                  -- General triangular update (A /= B, e.g. Householder SYR2K/HER2K):
                  -- Phase-3 calibrated block tiles use BLIS SIMD GEMM on off-diagonal
                  -- full rectangles and scalar triangular loop on diagonal tiles!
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
                    -- Diagonal triangle block
                    whenM_ (curJDiag `gt` 0) $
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
                    -- Strictly off-diagonal rectangular panel via BLIS SIMD GEMM!
                    case tri of
                      STTriLower ->
                        whenM_ (i0 `gt` 0) $
                          runGemm subBounds curI (minI i0 nE) kE (aRowPtr i0) ldA bPtr ldB (ptrIndex cPtr (i0 * ldC)) ldC
                      STTriUpper -> do
                        let j0 = i0 + curI
                            remN = nE - j0
                        whenM_ (remN `gt` 0) $
                          runGemm subBounds curI remN kE (aRowPtr i0) ldA (bColPtr j0) ldB (ptrIndex cPtr (i0 * ldC + j0)) ldC
    _ -> evalSTContractUpdateGeneric pSR mode sA sB sC tri env

-- | Copy all output 'MTab's of a multi-output 'STMultiCall' to their target
-- digest buffers (honoring Morton\/Hilbert\/strided layouts via 'writeDigestElemE').
copySTMultiOutsCPU ::
  forall outs m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  IS.IntSet ->
  Digest ->
  STOutSpecs outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCPU aliasedOuts callD = go 0
  where
    go :: forall os. Int -> STOutSpecs os -> LowerEnv m e -> m ()
    go _ STONil _ = pure ()
    go !k h@(STOCons {}) env = goCons k h env
    goCons ::
      forall j b rs.
      (TensorScalar b) =>
      Int ->
      STOutSpecs ('(j, b) ': rs) ->
      LowerEnv m e ->
      m ()
    goCons !k (STOCons sh resId rest) env = do
      unless (IS.member resId aliasedOuts) $ do
        let d = stMultiOutDigest callD k
            nEl = sixEvalSize (leDimEnv env) sh
        withJanusType @b @e $ do
          let srcPtr = lookupMTabPtr @b env resId
          rangeM 0 (fromIntegral nEl) $ \i -> do
            v <- peekElemOff srcPtr i
            writeDigestElemE @b env d v i
      go (k + 1) rest env

evalSTProgScalarE ::
  forall m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  STProgram (RawExpr a) ->
  m (e a)
evalSTProgScalarE env (STProgram stms resE) = do
  let maxKey m = if IM.null m then -1 else fst (IM.findMax m)
      baseOff = 1 + max (maxKey (leSTRefs env)) (maxKey (leSTMTabs env))
      (stms', resE') =
        if baseOff <= 0
          then (stms, resE)
          else scopeLocalSTIds baseOff stms resE
      localBytes = stStmtsExtraBytes (leDimEnv env) stms'
  if localBytes <= 0
    then do
      (env', _) <- evalSTStmtsE nullPtr 0 env stms'
      evalExprE env' resE'
    else
      withStackBytes localBytes $ \localBuf -> do
        (env', _) <- evalSTStmtsE localBuf 0 env stms'
        evalExprE env' resE'

-- | Lexically freshen locally-allocated 'STNewRef' / 'STNewMTab' IDs inside a
-- nested 'ERunSTScalar' block by @+baseOff@ so inner allocations never shadow
-- or collide with enclosing 'TensorST' 'TRef's or 'MTab's.
scopeLocalSTIds :: Int -> [STStmt] -> RawExpr a -> ([STStmt], RawExpr a)
scopeLocalSTIds baseOff stms0 res0 =
  let (stms', (rm, mm)) = goStmts (IM.empty, IM.empty) stms0
   in (stms', goE rm mm res0)
  where
    goStmts maps [] = ([], maps)
    goStmts (rm, mm) (s : ss) =
      let (s', maps') = case s of
            STNewRef rid e ->
              let e' = goE rm mm e
                  rid' = rid + baseOff
               in (STNewRef rid' e', (IM.insert rid rid' rm, mm))
            STWriteRef rid e ->
              (STWriteRef (IM.findWithDefault rid rid rm) (goE rm mm e), (rm, mm))
            STNewMTab tid sh n ->
              let tid' = tid + baseOff
               in (STNewMTab tid' sh n, (rm, IM.insert tid tid' mm))
            STWriteMTab tid sh ix e ->
              (STWriteMTab (IM.findWithDefault tid tid mm) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STFor sh v body ->
              let (body', _) = goStmts (rm, mm) body
               in (STFor sh v body', (rm, mm))
            STParFor sh v body ->
              let (body', _) = goStmts (rm, mm) body
               in (STParFor sh v body', (rm, mm))
            STReduce m sh v bodyE rid ->
              (STReduce m sh v (goE rm mm bodyE) (IM.findWithDefault rid rid rm), (rm, mm))
            STContractUpdate sr mode sA sB sC tri ->
              (STContractUpdate sr mode (goSlice rm mm sA) (goSlice rm mm sB) (goSlice rm mm sC) tri, (rm, mm))
            STWhile c body ->
              let (body', _) = goStmts (rm, mm) body
               in (STWhile (goE rm mm c) body', (rm, mm))
            STWhen c body ->
              let (body', _) = goStmts (rm, mm) body
               in (STWhen (goE rm mm c) body', (rm, mm))
          (ss', mapsFin) = goStmts maps' ss
       in (s' : ss', mapsFin)

    goSlice :: IM.IntMap Int -> IM.IntMap Int -> STMTabSlice b -> STMTabSlice b
    goSlice rm mm sl =
      sl
        { smsTabId = IM.findWithDefault (smsTabId sl) (smsTabId sl) mm,
          smsRowOff = goE rm mm (smsRowOff sl),
          smsColOff = goE rm mm (smsColOff sl),
          smsRows = goE rm mm (smsRows sl),
          smsCols = goE rm mm (smsCols sl),
          smsRowStride = goE rm mm (smsRowStride sl)
        }

    goIx :: IM.IntMap Int -> IM.IntMap Int -> IxExpr k -> IxExpr k
    goIx rm mm = \case
      RIxPair a b -> RIxPair (goIx rm mm a) (goIx rm mm b)
      RIxFst p -> RIxFst (goIx rm mm p)
      RIxSnd p -> RIxSnd (goIx rm mm p)
      RIxInL s a -> RIxInL s (goIx rm mm a)
      RIxInR s b -> RIxInR s (goIx rm mm b)
      RIxTag p a -> RIxTag p (goIx rm mm a)
      RIxUntag a -> RIxUntag (goIx rm mm a)
      RIxApplyIso iso a -> RIxApplyIso iso (goIx rm mm a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx rm mm a)
      RIxFromOrd s e -> RIxFromOrd s (goE rm mm e)
      other -> other

    goH :: IM.IntMap Int -> IM.IntMap Int -> HExprArgs ts -> HExprArgs ts
    goH _ _ HANil = HANil
    goH rm mm (HACons e rest) = HACons (goE rm mm e) (goH rm mm rest)

    goE :: forall b. IM.IntMap Int -> IM.IntMap Int -> RawExpr b -> RawExpr b
    goE rm mm = \case
      EOrd d ix -> EOrd d (goIx rm mm ix)
      EUnOp d op x -> EUnOp d op (goE rm mm x)
      EBinOp d op x y -> EBinOp d op (goE rm mm x) (goE rm mm y)
      ECmp d op x y -> ECmp d op (goE rm mm x) (goE rm mm y)
      ESelect d c t f -> ESelect d (goE rm mm c) (goE rm mm t) (goE rm mm f)
      EIf d c t f -> EIf d (goE rm mm c) (goE rm mm t) (goE rm mm f)
      ELet d v rhs body -> ELet d v (goE rm mm rhs) (goE rm mm body)
      ECast d x -> ECast d (goE rm mm x)
      EIndex d n ix -> EIndex d n (goIx rm mm ix)
      EReduce d m s v body -> EReduce d m s v (goE rm mm body)
      EScalarPrim d sp args -> EScalarPrim d sp (goH rm mm args)
      EAnnotate d a x -> EAnnotate d a (goE rm mm x)
      EReadSTRef d rid -> EReadSTRef d (IM.findWithDefault rid rid rm)
      EReadMTab d tid sh ix -> EReadMTab d (IM.findWithDefault tid tid mm) sh (goIx rm mm ix)
      ERunSTScalar d (STProgram innerStmts innerRes) ->
        let (is', (rm', mm')) = substOuterStmts (rm, mm) innerStmts
         in ERunSTScalar d (STProgram is' (goE rm' mm' innerRes))
      EGuardedAffine d aff ix dv body -> EGuardedAffine d aff (goIx rm mm ix) dv (goE rm mm body)
      other -> other

    substOuterStmts :: (IM.IntMap Int, IM.IntMap Int) -> [STStmt] -> ([STStmt], (IM.IntMap Int, IM.IntMap Int))
    substOuterStmts maps [] = ([], maps)
    substOuterStmts (rm, mm) (s : ss) =
      let (s', maps') = case s of
            STNewRef rid e ->
              (STNewRef rid (goE rm mm e), (IM.delete rid rm, mm))
            STWriteRef rid e ->
              (STWriteRef (IM.findWithDefault rid rid rm) (goE rm mm e), (rm, mm))
            STNewMTab tid sh n ->
              (STNewMTab tid sh n, (rm, IM.delete tid mm))
            STWriteMTab tid sh ix e ->
              (STWriteMTab (IM.findWithDefault tid tid mm) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STFor sh v body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STFor sh v body', (rm, mm))
            STParFor sh v body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STParFor sh v body', (rm, mm))
            STReduce m sh v bodyE rid ->
              (STReduce m sh v (goE rm mm bodyE) (IM.findWithDefault rid rid rm), (rm, mm))
            STContractUpdate sr mode sA sB sC tri ->
              (STContractUpdate sr mode (goSlice rm mm sA) (goSlice rm mm sB) (goSlice rm mm sC) tri, (rm, mm))
            STWhile c body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STWhile (goE rm mm c) body', (rm, mm))
            STWhen c body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STWhen (goE rm mm c) body', (rm, mm))
          (ss', mapsFin) = substOuterStmts maps' ss
       in (s' : ss', mapsFin)

--------------------------------------------------------------------------------
-- 5. General Binary Semiring Contraction Kernel (Arbitrary Rank & Semiring)
--------------------------------------------------------------------------------

-- | Compute row-major strides for an ordered list of axis labels.
axisStrides :: IM.IntMap Int -> [IndexId] -> IM.IntMap Int
axisStrides verts labels =
  let revDims = reverse [(v, IM.findWithDefault 1 v verts) | v <- labels]
      go _ [] = []
      go stride ((v, d) : rest) = (v, stride) : go (stride * d) rest
   in IM.fromListWith (+) (go 1 revDims)

-- | Lower a single binary contraction step @C = A ⋆_sr B@ for an arbitrary
-- range @[loOut, hiOut)@ of flat output elements (used by BOTH serial and
-- Argobots parallel CPU loops AND CUDA grid-stride kernels!).
lowerBinaryContractLoops ::
  forall sr a m e.
  (CmdJanus m e, ExpPair e, TensorSemiring sr a) =>
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e Int64 ->
  e Int64 ->
  m ()
lowerBinaryContractLoops pSR verts meta lhsPtr rhsPtr outPtr loOut hiOut =
  withJanusType @a @e $
    lowerBinaryContractWithFns
      pSR
      verts
      meta
      (peekElemOff lhsPtr)
      (peekElemOff rhsPtr)
      (\outIdx val -> pokeElemOff outPtr val outIdx)
      loOut
      hiOut

-- | Generalized binary semiring contraction step parameterized by element
-- reader/writer callbacks (enabling zero-copy fused leaf prologues and fused
-- output epilogues on both CPU and CUDA!).
lowerBinaryContractWithFns ::
  forall sr a m e.
  (CmdJanus m e, ExpPair e, TensorSemiring sr a) =>
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  (e Int64 -> m (e a)) ->
  (e Int64 -> m (e a)) ->
  (e Int64 -> e a -> m ()) ->
  e Int64 ->
  e Int64 ->
  m ()
lowerBinaryContractWithFns pSR verts meta readLhs readRhs writeOut loOut hiOut =
  withJanusType @a @e $ do
    let outLabels = bsOutLabels meta
        kLabels = bsK meta
        lhsStrideMap = axisStrides verts (bsLhsLabels meta)
        rhsStrideMap = axisStrides verts (bsRhsLabels meta)
        outDimList = [(v, IM.findWithDefault 1 v verts) | v <- outLabels]
        kDimList = [(v, IM.findWithDefault 1 v verts) | v <- kLabels]
        outStrides = axisStrides verts outLabels
        kStrides = axisStrides verts kLabels
        totalK = foldr (\(_, d) acc -> acc * d) 1 kDimList
        decomposeOut :: e Int64 -> (e Int64, e Int64)
        decomposeOut flatIdx =
          foldr
            ( \(v, d) (lAcc, rAcc) ->
                let oS = fromIntegral (IM.findWithDefault 1 v outStrides) :: e Int64
                    coord = (flatIdx `quotient` oS) `remainder` fromIntegral d
                    lS = fromIntegral (IM.findWithDefault 0 v lhsStrideMap) :: e Int64
                    rS = fromIntegral (IM.findWithDefault 0 v rhsStrideMap) :: e Int64
                 in (lAcc + coord * lS, rAcc + coord * rS)
            )
            (0, 0)
            outDimList
        decomposeK :: e Int64 -> (e Int64, e Int64)
        decomposeK flatK =
          foldr
            ( \(v, d) (lAcc, rAcc) ->
                let kS = fromIntegral (IM.findWithDefault 1 v kStrides) :: e Int64
                    coord = (flatK `quotient` kS) `remainder` fromIntegral d
                    lS = fromIntegral (IM.findWithDefault 0 v lhsStrideMap) :: e Int64
                    rS = fromIntegral (IM.findWithDefault 0 v rhsStrideMap) :: e Int64
                 in (lAcc + coord * lS, rAcc + coord * rS)
            )
            (0, 0)
            kDimList
    rangeM loOut hiOut $ \outIdx -> do
      let (lBase, rBase) = decomposeOut outIdx
      if null kLabels
        then do
          va <- readLhs lBase
          vb <- readRhs rBase
          writeOut outIdx (semiringMul pSR va vb)
        else do
          accRef <- newRef (semiringZero pSR (Proxy @a))
          rangeM 0 (fromIntegral totalK) $ \kIdx -> do
            let (lK, rK) = decomposeK kIdx
            va <- readLhs (lBase + lK)
            vb <- readRhs (rBase + rK)
            cur <- readRef accRef
            writeRef accRef (semiringFMA pSR cur va vb)
          res <- readRef accRef
          writeOut outIdx res

--------------------------------------------------------------------------------
-- 6. Stage-by-Stage CPU Lowering (Argobots Parallel + Zero-Alloc Stack Scratch)
--------------------------------------------------------------------------------

-- | Allocate/acquire the scratchpad buffer according to 'ScratchPolicy' and
-- invoke the continuation. Produces ZERO heap allocations when
-- @spScratchBytes == 0@, under 'ScratchCallerBuf', or under 'ScratchAuto' when
-- static scratch fits within budget!
withScratchBytes ::
  (CmdParWorker m e) =>
  ScratchPolicy ->
  Bool ->
  Int ->
  Maybe (e (Ptr Word8)) ->
  (e (Ptr Word8) -> m r) ->
  m r
withScratchBytes policy _isStatic scratchBytes mCallerBuf k
  | scratchBytes <= 0 = k nullPtr
  | otherwise = case policy of
      ScratchCallerBuf ->
        case mCallerBuf of
          Just buf -> k buf
          Nothing -> error "withScratchBytes: ScratchCallerBuf requires caller scratch buffer"
      ScratchAuto budget
        | scratchBytes <= budget ->
            withStackBytes scratchBytes k
        | otherwise -> allocArena
      ScratchAlloc -> allocArena
  where
    allocArena = do
      raw <- alignedMalloc (fromIntegral scratchBytes) 64
      res <- k (fromVoidPtr raw)
      free raw
      pure res

withScratchPlan ::
  (CmdParWorker m e) =>
  ScratchPolicy ->
  ScheduledPlan ->
  Maybe (e (Ptr Word8)) ->
  (e (Ptr Word8) -> m r) ->
  m r
withScratchPlan policy plan =
  withScratchBytes policy (spIsStatic plan) (spScratchBytes plan)

-- | Helper dispatching either Argobots 'parallelForRangeM' or serial 'rangeM'
-- depending on 'CompileConfig' and problem size.
dispatchRangeCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CompileConfig ->
  String ->
  Int ->
  LowerEnv m e ->
  (forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> e0 Int64 -> m0 ()) ->
  m ()
dispatchRangeCPU cfg label totalElems env chunkBody =
  let nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
      grain = max 1 (min (max 64 (totalElems `div` (4 * nCores))) (max 1 (totalElems `div` max 1 nCores)))
   in if ccUseParallel cfg && nCores >= 2 && totalElems >= ccParallelThreshold cfg && totalElems >= 2 && grain < totalElems
        then do
          withEnvLocalArgs env $ \packedArgs rebuildEnv ->
            parallelForRangeM label 0 (fromIntegral totalElems) (fromIntegral grain) packedArgs $
              \_ lo hi wArgs -> chunkBody (rebuildEnv wArgs) lo hi
        else chunkBody env 0 (fromIntegral totalElems)

-- | Work-aware parallel range dispatcher: parallelizes low-trip loops with
-- heavy per-iteration bodies (e.g. 'ERunSTScalar', 'EReduce', PRNG) when
-- @totalElems * bodyWork >= max 2048 (4 * ccParallelThreshold)@.
dispatchRangeCPUWork ::
  forall m e.
  (CmdParWorker m e) =>
  CompileConfig ->
  String ->
  Int ->
  Int ->
  LowerEnv m e ->
  (forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> e0 Int64 -> m0 ()) ->
  m ()
dispatchRangeCPUWork cfg label totalElems bodyWork env chunkBody =
  let nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
      workThresh = max 2048 (ccParallelThreshold cfg * 4)
      meetsThresh = totalElems >= ccParallelThreshold cfg || totalElems * bodyWork >= workThresh
      grain =
        if totalElems >= ccParallelThreshold cfg
          then max 1 (min (max 64 (totalElems `div` (4 * nCores))) (max 1 (totalElems `div` max 1 nCores)))
          else max 1 (min (max 1 (totalElems `div` (4 * nCores))) (max 1 (totalElems `div` max 1 nCores)))
   in if ccUseParallel cfg && nCores >= 2 && meetsThresh && totalElems >= 2 && grain < totalElems
        then do
          withEnvLocalArgs env $ \packedArgs rebuildEnv ->
            parallelForRangeM label 0 (fromIntegral totalElems) (fromIntegral grain) packedArgs $
              \_ lo hi wArgs -> chunkBody (rebuildEnv wArgs) lo hi
        else chunkBody env 0 (fromIntegral totalElems)

-- | SIMD-capable parallel range dispatcher honoring Phase-3 'CPUMicroSchedule'
-- parallelism and grain-size hints (scaling element-unit grains to chunk/row
-- units and requiring @grain < rangeLen@ to prevent 1-chunk parallel barriers).
dispatchRangeCPUSIMD ::
  forall m e.
  (CmdParSIMDWorker m e) =>
  CompileConfig ->
  Maybe CPUMicroSchedule ->
  String ->
  Int -> -- total work items (elements, used for parallel threshold)
  Int -> -- range length (e.g., nVecChunks or nOuterRows)
  LowerEnv m e ->
  (forall m0 e0. (CmdParSIMDWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> e0 Int64 -> m0 ()) ->
  m ()
dispatchRangeCPUSIMD cfg mSched label totalWork rangeLen env chunkBody =
  let schedDisablesPar = fmap cmsParallelAxes mSched == Just []
      schedGrainElems = maybe 0 cmsGrainSize mSched
      nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
      elemsPerItem = max 1 (totalWork `div` max 1 rangeLen)
      grainDef = max 1 ((rangeLen + nCores - 1) `div` nCores)
      scaledSchedGrain = max 1 ((schedGrainElems + elemsPerItem - 1) `div` elemsPerItem)
      grainRaw = if schedGrainElems > 0 then scaledSchedGrain else grainDef
      grain = max 1 (min (max 1 (rangeLen `div` 2)) grainRaw)
   in if not schedDisablesPar
        && ccUseParallel cfg
        && nCores >= 2
        && totalWork >= ccParallelThreshold cfg
        && rangeLen >= 2
        && grain < rangeLen
        then do
          withEnvLocalArgs env $ \packedArgs rebuildEnv ->
            parallelForRangeSIMDM label 0 (fromIntegral rangeLen) (fromIntegral grain) packedArgs $
              \_ lo hi wArgs -> chunkBody (rebuildEnv wArgs) lo hi
        else chunkBody env 0 (fromIntegral rangeLen)

-- | Lower a single scheduled stage onto CPU (serial or Argobots parallel).
lowerStageCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  Int ->
  LowerEnv m e ->
  SomeStage ->
  m ()
lowerStageCPU simdDict cfg _ extraBaseOff env (SomeKernelStage callD call _ _) =
  let hInViews = gatherHViews env (kcArgs call)
      hOutViews = gatherOutHViews env callD (kpOutShapes (kcSpec call))
      extraPtr = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
   in invokeKernelCPU simdDict cfg extraPtr call hInViews hOutViews
lowerStageCPU simdDict cfg _ extraBaseOff env (SomeSTMultiStage callD call _ _) = do
  let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
  (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty (smcStmts call)
  copySTMultiOutsCPU aliasedOuts callD (smcOuts call) env'
lowerStageCPU simdDict cfg mTreeOverride extraBaseOff env (SomeStage dig node nElems _ mPlannedTree _) =
  case node of
    NInput {} -> pure ()
    NAnnotate _ _ inner -> do
      let srcPtr = lookupNodePtr inner env
          dstPtr = lookupNodePtr node env
      dispatchRangeCPU cfg "tensor_annot" nElems env $ \wEnv lo hi ->
        let sP = lookupNodePtr inner wEnv
            dP = lookupNodePtr node wEnv
         in copySlice sP dP lo hi
      let _ = (srcPtr, dstPtr, dig)
      pure ()
    NFor _ _ v body ->
      let sNodes = collectExprScalarNodes (Set.singleton dig) body
       in case ( (nElems <= 16 || exprHasBranch body) && nElems <= 64,
                 tryEvalConstSmallTable (leDimEnv env) v nElems body
               ) of
            (True, Just constVals) ->
              let outPtr = lookupNodePtr node env
               in forM_ (zip [0 :: Int ..] constVals) $ \(k, val) ->
                    pokeElemOff outPtr (evalLitE @e val) (fromIntegral k)
            _ ->
              case simdDict of
                HasCPUSIMD CPUFastIO -> do
                  let (hReds, body1) = hoistExprInvariantReduces (leDimEnv env) (if nElems == 1 then -1 else v) nElems body
                      (hScs, body') = hoistExprInvariantScalars (Set.singleton dig) (if nElems == 1 then -1 else v) nElems body1
                      envIx0 = if nElems == 1 then env {leIxVars = IM.insert v 0 (leIxVars env)} else env
                  envPre <- preloadScalarNodes sNodes envIx0
                  envHoist0 <- evalHoistedReducesCPU simdDict cfg Nothing hReds envPre
                  envHoist <- evalHoistedLetsCPU hScs envHoist0
                  let Identity outPtr = lookupNodePtr node envHoist
                  case tryRunFastForRangeIO envHoist v body' outPtr 0 (fromIntegral nElems) 1 of
                    Just fastAct -> fastAct
                    Nothing -> lowerForSlice (Identity outPtr) v body' envHoist 0 (fromIntegral nElems)
                _ -> do
                  let (hReds, body1) = hoistExprInvariantReduces (leDimEnv env) (if nElems == 1 then -1 else v) nElems body
                      (hScs, body') = hoistExprInvariantScalars (Set.singleton dig) (if nElems == 1 then -1 else v) nElems body1
                      envIx0 = if nElems == 1 then env {leIxVars = IM.insert v 0 (leIxVars env)} else env
                  envPre <- preloadScalarNodes sNodes envIx0
                  envHoist0 <- evalHoistedReducesCPU simdDict cfg Nothing hReds envPre
                  envHoist <- evalHoistedLetsCPU hScs envHoist0
                  let bodyWork = estExprWork (leDimEnv envHoist) body'
                      workThresh = max 2048 (ccParallelThreshold cfg * 4)
                      shouldPar = ccUseParallel cfg && nElems >= 2 && (nElems >= ccParallelThreshold cfg || nElems * bodyWork >= workThresh)
                  if not shouldPar
                    then lowerForSlice (lookupNodePtr node envHoist) v body' envHoist 0 (fromIntegral nElems)
                    else dispatchRangeCPUWork cfg "tensor_for" nElems bodyWork envHoist $ \wEnv lo hi -> do
                      let outPtr = lookupNodePtr node wEnv
                      wEnvPre <- preloadScalarNodes sNodes wEnv
                      lowerForSlice outPtr v body' wEnvPre lo hi
    NReindex _ morph inner ->
      case (ccEnableTiling cfg, morph) of
        (True, MorphIso (IsoSwap sa sb))
          | sixEvalSize (leDimEnv env) sa >= 16 && sixEvalSize (leDimEnv env) sb >= 16 ->
              -- MorphIso (IsoSwap sa sb): dst[i, j] = src[j, i], where dst has shape (sa, sb)
              -- and src has shape (sb, sa) (rows = sb, cols = sa)!
              lowerTiledTransposeCPU
                (ccUseParallel cfg)
                (ccParallelThreshold cfg)
                (cpuNumCores (ccHardwareProfile cfg))
                32
                (sixEvalSize (leDimEnv env) sb)
                (sixEvalSize (leDimEnv env) sa)
                (lookupNodePtr inner env)
                (lookupNodePtr node env)
        _ ->
          dispatchRangeCPU cfg "tensor_reindex" nElems env $ \wEnv lo hi ->
            let srcPtr = lookupNodePtr inner wEnv
                dstPtr = lookupNodePtr node wEnv
             in lowerReindexSlice (leDimEnv wEnv) morph srcPtr dstPtr lo hi
    NScatter _ cm _ sj v dstIx valE -> do
      let initOut :: forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> e0 Int64 -> m0 ()
          initOut wEnv lo hi = lowerFillZero (leDimEnv wEnv) cm (lookupNodePtr node wEnv) lo hi
      dispatchRangeCPU cfg "tensor_scat_init" nElems env initOut
      let nSrc = sixEvalSize (leDimEnv env) sj
          isPar = ccUseParallel cfg && nSrc >= ccParallelThreshold cfg
      if isPar
        then dispatchRangeCPU cfg "tensor_scat" nSrc env $ \wEnv lo hi ->
          let outPtr = lookupNodePtr node wEnv
           in rangeM lo hi $ \j -> do
                let wEnv' = wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}
                dstOrd <- evalIxE wEnv' dstIx
                val <- evalExprE wEnv' valE
                monoidSpecAtomicUpdate (leDimEnv wEnv') cm (ptrIndex outPtr dstOrd) val
        else
          let outPtr = lookupNodePtr node env
           in rangeM 0 (fromIntegral nSrc) $ \j -> do
                let env' = env {leIxVars = IM.insert v j (leIxVars env)}
                dstOrd <- evalIxE env' dstIx
                val <- evalExprE env' valE
                cur <- peekElemOff outPtr dstOrd
                nxt <- evalMonoidCombineValE (leDimEnv env') cm cur val
                pokeElemOff outPtr nxt dstOrd
    NRunAccum _ cm _ (AccumProgram stms) -> do
      dispatchRangeCPU cfg "tensor_acc_init" nElems env $ \wEnv lo hi ->
        lowerFillZero (leDimEnv wEnv) cm (lookupNodePtr node wEnv) lo hi
      lowerAccumStmtsCPU cfg cm node nElems (lookupNodePtr node env) env stms
    NRunST _ _ (STProgram stms resId) -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
          stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
      (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty stms
      unless (IS.member resId aliasedOuts) $
        copyFrozenMTab resId (lookupNodePtr node env) env' nElems
    NRunSTOut _ call _ -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
          callD = smcDigest call
          stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
      (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty (smcStmts call)
      copySTMultiOutsCPU aliasedOuts callD (smcOuts call) env'
    NScan _ _ initE xs cVar xVar stepE -> do
      let srcPtr = lookupNodePtr xs env
          dstPtr = lookupNodePtr node env
      lowerScanSerial initE srcPtr dstPtr cVar xVar stepE env nElems
    NAssocScan _ mon _ xs -> do
      let srcPtr = lookupNodePtr xs env
          dstPtr = lookupNodePtr node env
          extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      if shouldUseKoggeStoneCPU cfg nElems
        then lowerAssocScanCPUKoggeStone cfg (leDimEnv env) mon srcPtr dstPtr extraBuf nElems
        else lowerAssocScanCPUSerial (leDimEnv env) mon srcPtr dstPtr nElems
    NContract _ (SomeSemiring (pSR :: Proxy sr)) spec -> do
      let hg = fromContractSpec (leDimEnv env) spec
          tree = case mTreeOverride of
            Just t -> t
            Nothing -> case mPlannedTree of
              Just t -> t
              Nothing -> error "lowerStageCPU: missing contraction tree"
          extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      lowerContractTreeCPU simdDict cfg (ccScheduleOverride cfg) pSR hg spec tree extraBuf Nothing (lookupNodePtr node env) env
    NKernelPrim _ call _ ->
      let hInViews = gatherHViews env (kcArgs call)
          hOutViews = gatherOutHViews env (kcDigest call) (kpOutShapes (kcSpec call))
          extraPtr = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
       in invokeKernelCPU simdDict cfg extraPtr call hInViews hOutViews
    NIterate _ steps ctxs st diag initN stepBody ->
      let dEnv = leDimEnv env
          stepPlan0 = adjustPlanForCPUScanScratch (scheduleNode (ccPlanConfig cfg) dEnv stepBody)
          varIns = Set.fromList [iterStepInputName, iterStateInputName]
          (mPrePlan, loopPlan) = case splitScheduledPlanInvariant varIns stepPlan0 of
            Just (preP, lpP, _) -> (Just preP, lpP)
            Nothing -> (Nothing, stepPlan0)
          runSchedPlan sp subScratch inMap rootOut =
            let interPk = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots sp))
                subExtraOff = ((interPk + 63) `div` 64) * 64
                subEnv =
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
                      leScalarNodes = Map.empty,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
             in forM_ (spStages sp) (lowerStageCPU simdDict cfg Nothing subExtraOff subEnv)
          extraPtr = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
       in lowerIterateCPU
            steps
            ctxs
            st
            diag
            initN
            stepBody
            (lookupNodePtr node env)
            extraPtr
            env
            (fmap runSchedPlan mPrePlan)
            (runSchedPlan loopPlan)

copySlice :: forall a m e. (CmdJanus m e, TensorScalar a) => e (Ptr a) -> e (Ptr a) -> e Int64 -> e Int64 -> m ()
copySlice src dst lo hi =
  withJanusType @a @e $
    rangeHintM (LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}) lo hi $ \i -> do
      v <- peekElemOff src i
      pokeElemOff dst v i

lowerIterateCPU ::
  forall steps ctxSpecs st diag a m e.
  (CmdParWorker m e, TensorScalar a) =>
  SIx steps ->
  HNodeArgs ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode st a ->
  RawNode (IxSum st diag) a ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  LowerEnv m e ->
  Maybe (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> e (Ptr Word8) -> m ()) ->
  (e (Ptr Word8) -> Map.Map Text.Text (e (Ptr Word8)) -> e (Ptr Word8) -> m ()) ->
  m ()
lowerIterateCPU steps ctxs st diag initN stepBody outPtr extraBuf env mRunPre runLoop =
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
          then when (stSize > 0) $ copySlice initPtr outPtr 0 (fromIntegral stSize)
          else do
            let bufARaw = extraBuf
                bufBRaw = ptrAdd extraBuf (fromIntegral bufBytes)
                tBoxRaw = ptrAdd extraBuf (fromIntegral (2 * bufBytes))
                subScratch = ptrAdd extraBuf (fromIntegral (2 * bufBytes + 64))
                bufA = fromVoidPtr (toVoidPtr bufARaw) :: e (Ptr a)
                tBox = fromVoidPtr (toVoidPtr tBoxRaw) :: e (Ptr Int64)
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
                              (error ("lowerIterateCPU: missing input " <> Text.unpack nm))
                              nm
                              inMap
                          srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr a)
                          dstP = fromVoidPtr (toVoidPtr dstRaw) :: e (Ptr a)
                       in when (stSize + diagSize > 0) $ copySlice srcP dstP 0 (fromIntegral (stSize + diagSize))
                    _ -> pure ()
            when (stSize > 0) $ copySlice initPtr bufA 0 (fromIntegral stSize)
            case mRunPre of
              Just runPre -> do
                pokeElemOff tBox (0 :: e Int64) (0 :: e Int64)
                runPre subScratch (Map.insert iterStateInputName bufARaw baseInputs) bufBRaw
              Nothing -> pure ()
            curRef <- newRef bufARaw
            nxtRef <- newRef bufBRaw
            let stE = fromIntegral stSize :: e Int64
                diagE = fromIntegral diagSize :: e Int64
            rangeM 0 (fromIntegral nSteps) $ \t -> do
              pokeElemOff tBox t (0 :: e Int64)
              curRaw <- readRef curRef
              nxtRaw <- readRef nxtRef
              let stepInputs = Map.insert iterStateInputName curRaw baseInputs
              runLoop subScratch stepInputs nxtRaw
              copyStepBodyIfInput stepInputs nxtRaw
              when (diagSize > 0) $ do
                let nxtPtr = fromVoidPtr (toVoidPtr nxtRaw) :: e (Ptr a)
                    rowOff = stE + t * diagE
                rangeM 0 diagE $ \k -> do
                  v <- peekElemOff nxtPtr (stE + k)
                  pokeElemOff outPtr v (rowOff + k)
              writeRef curRef nxtRaw
              writeRef nxtRef curRaw
            finRaw <- readRef curRef
            let finPtr = fromVoidPtr (toVoidPtr finRaw) :: e (Ptr a)
            when (stSize > 0) $ copySlice finPtr outPtr 0 stE

{-# INLINABLE lowerForSlice #-}
lowerForSlice ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  e (Ptr a) ->
  Int ->
  RawExpr a ->
  LowerEnv m e ->
  e Int64 ->
  e Int64 ->
  m ()
lowerForSlice outPtr v body env lo hi =
  withJanusType @a @e $ do
    envPre <- preloadScalarNodes (collectExprScalarNodes Set.empty body) env
    let !fBody = compileExpr1 envPre v body
    rangeHintM (LoopHint {lhUnroll = Nothing, lhIvdep = True, lhStep = 1}) lo hi $ \i -> do
      val <- fBody i
      pokeElemOff outPtr val i

lowerReindexSlice ::
  forall i j a m e.
  (CmdJanus m e, ExpPair e, TensorScalar a) =>
  DimEnv ->
  IxMorph i j ->
  e (Ptr a) ->
  e (Ptr a) ->
  e Int64 ->
  e Int64 ->
  m ()
lowerReindexSlice dEnv morph srcPtr dstPtr lo hi =
  withJanusType @a @e $
    withJanusType @Bool @e $
      rangeM lo hi $ \i ->
        case morph of
          MorphIso iso -> do
            let j = evalIsoOrdE dEnv iso i
            v <- peekElemOff srcPtr j
            pokeElemOff dstPtr v i
          MorphPrism p -> do
            let j = evalPrismForwardOrdE dEnv p i
            v <- peekElemOff srcPtr j
            pokeElemOff dstPtr v i
          MorphAffine aff -> do
            let (inB, j) = evalAffineForwardOrdE dEnv aff i
            ifThenElseM_
              inB
              (peekElemOff srcPtr j >>= \v -> pokeElemOff dstPtr v i)
              (pokeElemOff dstPtr (scalarZeroE (Proxy @a)) i)

lowerFillZero ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  e (Ptr a) ->
  e Int64 ->
  e Int64 ->
  m ()
lowerFillZero dEnv cm outPtr lo hi =
  withJanusType @a @e $ do
    z <- evalMonoidEmptyValE dEnv cm
    rangeM lo hi $ \i -> pokeElemOff outPtr z i

lowerAccumStmtsCPU ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  MonoidSpec a ->
  RawNode i a ->
  Int ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumStmtsCPU cfg cm node nElems outPtr env = mapM_ go
  where
    targetBytes = nElems * sizeOf (undefined :: a)
    go :: AccumStmt i a -> m ()
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          cur <- peekElemOff outPtr ord
          nxt <- evalMonoidCombineValE (leDimEnv env) cm cur val
          pokeElemOff outPtr nxt ord
      AccumParFor sh v body -> do
        let n = sixEvalSize (leDimEnv env) sh
        if IM.null (leIxVars env) && ccUseParallel cfg && n >= ccParallelThreshold cfg
          then
            if nElems > 0 && nElems <= 2048 && targetBytes <= 16384
              then dispatchRangeCPU cfg "tensor_accum_priv" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
                withJanusType @a @e0 $
                  withStackBytes targetBytes $ \rawPriv -> do
                    let privPtr = fromVoidPtr (toVoidPtr rawPriv) :: e0 (Ptr a)
                        wOut = lookupNodePtr node wEnv
                    lowerFillZero @a (leDimEnv wEnv) cm privPtr 0 (fromIntegral nElems)
                    rangeM lo hi $ \j ->
                      lowerAccumSerial False cm privPtr (wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}) body
                    rangeM 0 (fromIntegral nElems) $ \k -> do
                      pv <- peekElemOff privPtr k
                      monoidSpecAtomicUpdate (leDimEnv wEnv) cm (ptrIndex wOut k) pv
              else dispatchRangeCPU cfg "tensor_accum_par" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
                withJanusType @a @e0 $
                  let wOut = lookupNodePtr node wEnv
                   in rangeM lo hi $ \j ->
                        let wEnv' = wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}
                         in lowerAccumSerial True cm wOut wEnv' body
          else rangeM 0 (fromIntegral n) $ \j ->
            let env' = env {leIxVars = IM.insert v j (leIxVars env)}
             in lowerAccumSerial False cm outPtr env' body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

isAccumWriteStmt :: AccumStmt i a -> Bool
isAccumWriteStmt (AccumWrite {}) = True
isAccumWriteStmt _ = False

lowerAccumSerial ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool -> -- useAtomic (True inside parallel workers; False on serial CPU path)
  MonoidSpec a ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumSerial useAtomic cm outPtr env = goList
  where
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteStmt s =
          -- Evaluate sibling AccumWrites in a straight-line batch (<= 64) before
          -- issuing memory updates so Janus.CSE shares 100% of loads/transcendentals
          -- across all writes targeting the accumulator!
          let (writes, afterW) = span isAccumWriteStmt stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                pairs <-
                  mapM
                    ( \case
                        AccumWrite ix valE -> (,) <$> evalIxE env ix <*> evalExprE env valE
                        _ -> error "lowerAccumSerial: expected AccumWrite"
                    )
                    batch
                forM_ pairs $ \(ord, val) ->
                  if useAtomic
                    then monoidSpecAtomicUpdate (leDimEnv env) cm (ptrIndex outPtr ord) val
                    else do
                      cur <- peekElemOff outPtr ord
                      nxt <- evalMonoidCombineValE (leDimEnv env) cm cur val
                      pokeElemOff outPtr nxt ord
                goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
              rangeM 0 n $ \j ->
                lowerAccumSerial useAtomic cm outPtr (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

lowerAccumSerialDigest ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool -> -- useAtomic (True inside parallel workers; False on serial CPU path)
  MonoidSpec a ->
  Digest ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumSerialDigest useAtomic cm dig env = goList
  where
    goList [] = pure ()
    goList stms@(s : rest)
      | isAccumWriteStmt s =
          let (writes, afterW) = span isAccumWriteStmt stms
              (batch, moreW) = splitAt 64 writes
           in withJanusType @a @e $ do
                pairs <-
                  mapM
                    ( \case
                        AccumWrite ix valE -> (,) <$> evalIxE env ix <*> evalExprE env valE
                        _ -> error "lowerAccumSerialDigest: expected AccumWrite"
                    )
                    batch
                forM_ pairs $ \(ord, val) ->
                  if useAtomic
                    then atomicUpdateDigestElemE @a cm env dig ord val
                    else serialUpdateDigestElemE @a cm env dig ord val
                goList (moreW <> afterW)
      | otherwise = do
          case s of
            AccumParFor sh v body -> do
              let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
              rangeM 0 n $ \j ->
                lowerAccumSerialDigest useAtomic cm dig (env {leIxVars = IM.insert v j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

copyFrozenMTab ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int ->
  e (Ptr a) ->
  LowerEnv m e ->
  Int ->
  m ()
copyFrozenMTab resId dstPtr env nElems =
  withJanusType @a @e $
    case IM.lookup resId (leSTMTabs env) of
      Just (SomeMTabPtr _ (srcPtr :: e (Ptr b))) ->
        case eqT @a @b of
          Just Refl ->
            rangeM 0 (fromIntegral nElems) $ \i -> do
              v <- peekElemOff srcPtr i
              pokeElemOff dstPtr v i
          Nothing -> error "copyFrozenMTab: result MTab element type mismatch"
      Nothing -> error ("copyFrozenMTab: unknown frozen MTab id " <> show resId)

lowerScanSerial ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  RawExpr a ->
  e (Ptr a) ->
  e (Ptr a) ->
  Int ->
  Int ->
  RawExpr a ->
  LowerEnv m e ->
  Int ->
  m ()
lowerScanSerial initE srcPtr dstPtr cVar xVar stepE env nElems =
  withJanusType @a @e $ do
    v0 <- evalExprE env initE
    carryRef <- newRef v0
    let !fStep =
          runCE $
            compileExprGo
              env
              IM.empty
              (IM.fromList [(cVar, SomeDynVal sfFst), (xVar, SomeDynVal sfSnd)])
              stepE
    rangeM 0 (fromIntegral nElems) $ \i -> do
      c <- readRef carryRef
      x <- peekElemOff srcPtr i
      nxt <- fStep (StrictFrame c x)
      writeRef carryRef nxt
      pokeElemOff dstPtr nxt i

shouldUseKoggeStoneCPU :: CompileConfig -> Int -> Bool
shouldUseKoggeStoneCPU cfg nElems =
  nElems > 1
    && case ccAssocScanMode cfg of
      AssocScanSerial -> False
      AssocScanKoggeStone -> True
      AssocScanAuto -> ccUseParallel cfg && nElems >= ccParallelThreshold cfg

-- | Zero-scratch serial inclusive prefix scan over any 'MonoidSpec'.
lowerAssocScanCPUSerial ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  e (Ptr a) ->
  e (Ptr a) ->
  Int ->
  m ()
lowerAssocScanCPUSerial dEnv mon srcPtr dstPtr nElems =
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          accRef <- emptyM dEnv >>= newRef
          rangeM 0 (fromIntegral nElems) $ \i -> do
            x <- peekElemOff srcPtr i
            cur <- readRef accRef
            inj <- injectM dEnv x
            nxt <- combineM dEnv cur inj
            writeRef accRef nxt
            nxtBound <- readRef accRef
            fin <- finalizeM dEnv nxtBound
            pokeElemOff dstPtr fin i

-- | Work-efficient \(O(N)\) 2-pass parallel inclusive prefix scan over ANY
-- reified 'MonoidSpec' (order-preserving for non-commutative monoids, using
-- zero-heap-allocation scratchpad workspace and Argobots parallelism).
lowerAssocScanCPUKoggeStone ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  MonoidSpec a ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  Int ->
  m ()
lowerAssocScanCPUKoggeStone cfg dEnv mon srcPtr dstPtr extraBuf nElems =
  let nCores = max 2 (cpuNumCores (ccHardwareProfile cfg))
      nChunks = max 2 (min 32 (min nCores (nElems `div` 256)))
      chunkSz = (nElems + nChunks - 1) `div` nChunks
      actualChunks = (nElems + chunkSz - 1) `div` chunkSz
      useTwoPass =
        ccUseParallel cfg
          && nElems >= 2
          && (ccAssocScanMode cfg == AssocScanKoggeStone || actualChunks > 2)
   in if useTwoPass
        then case lowerMonoidSpec mon of
          LoweredMonoid pAcc emptyM injectM combineM finalizeM ->
            lowerTwoPassAssocScanCPU
              pAcc
              (emptyM dEnv)
              (injectM dEnv)
              (combineM dEnv)
              (finalizeM dEnv)
              (cpuNumCores (ccHardwareProfile cfg))
              srcPtr
              dstPtr
              extraBuf
              nElems
        else lowerAssocScanCPUSerial dEnv mon srcPtr dstPtr nElems

gatherHViews ::
  forall specs m e.
  (ExpJanus e) =>
  LowerEnv m e ->
  HNodeArgs specs ->
  HViews e specs
gatherHViews _ HNNil = HVNil
gatherHViews env (HNCons n rest) =
  HVCons (mkTensorViewWithDims (rawNodeShape n) (leDimEnv env) (lookupNodePtr n env)) (gatherHViews env rest)

gatherOutHViews ::
  forall outSpecs m e.
  (ExpJanus e) =>
  LowerEnv m e ->
  Digest ->
  HShapes outSpecs ->
  HViews e outSpecs
gatherOutHViews env callD = go 0
  where
    go :: forall os. Int -> HShapes os -> HViews e os
    go _ HSNil = HVNil
    go !k (HSCons sh rest) =
      let d = kernelOutDigest callD k
       in HVCons (mkTensorViewWithDims sh (leDimEnv env) (lookupDigestPtr d env)) (go (k + 1) rest)

invokeKernelCPU ::
  forall inSpecs outSpecs m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  e (Ptr Word8) ->
  KernelCall inSpecs outSpecs ->
  HViews e inSpecs ->
  HViews e outSpecs ->
  m ()
invokeKernelCPU simdDict cfg extraPtr call hInViews hOutViews =
  let spec = kcSpec call
   in case (ccEnableSIMD cfg, simdDict, kpLowerCPUSIMD spec) of
        (True, HasCPUSIMD _, Just (CPUKernelSIMDLowering simdBody)) ->
          let ctx =
                CPULowerCtx
                  { clcUseParallel = ccUseParallel cfg,
                    clcParallelThreshold = ccParallelThreshold cfg,
                    clcNumCores = cpuNumCores (ccHardwareProfile cfg),
                    clcL2Bytes = clSizeBytes (cpuL2 (ccHardwareProfile cfg)),
                    clcHardwareProfile = ccHardwareProfile cfg
                  }
           in simdBody ctx extraPtr hInViews hOutViews
        _ -> kpLowerCPU spec extraPtr hInViews hOutViews

-- | Execute a planned binary 'ContractionTree' using scratchpad buffers for
-- internal nodes and writing the final result directly to @finalOutPtr@.
-- Dispatches eligible steps to the pure-Janus BLIS 5-loop SIMD\/cache-blocked
-- engine ('lowerBLISContractSIMD' \/ 'lowerBLISContractGeneric').
lowerContractTreeCPU ::
  forall sr i a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe ClusterSchedule ->
  Proxy sr ->
  Hypergraph ->
  ContractSpec i a ->
  ContractionTree ->
  e (Ptr Word8) ->
  Maybe Digest ->
  e (Ptr a) ->
  LowerEnv m e ->
  m ()
lowerContractTreeCPU simdDict cfg mClSched pSR hg spec rootTree extraBuf mOutDig finalOutPtr env = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    scratchPlan = planContractScratch hg rootTree
    rootOutLay = mOutDig >>= digestLayoutInfo env
    slotPtr stId =
      let byteOff = IM.findWithDefault 0 stId (cspOffsets scratchPlan)
       in withJanusType @a @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral byteOff))))

    go :: Bool -> Int -> ContractionTree -> m (e (Ptr a), Maybe (TensorLayout, [Int]), Int)
    go isRoot st0 (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("lowerContractTreeCPU: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          let srcPtr = lookupNodePtr opNode env
              srcLay = nodeLayoutInfo env opNode
           in if not isRoot && rawLs == survLs
                then pure (srcPtr, srcLay, st0 + 1)
                else do
                  let dstPtr = if isRoot then finalOutPtr else slotPtr st0
                      dstLay = if isRoot then rootOutLay else Nothing
                      nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  -- Local trace / transpose / copy when single operand
                  let rawStrides = axisStrides verts rawLs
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
                  if isFastTrace
                    then
                      let cAx = case contracted of (v0 : _) -> v0; [] -> 0
                          diagStride = IM.findWithDefault 1 cAx rawStrides
                       in lowerBLISTraceSIMD (ccUseParallel cfg) (ccParallelThreshold cfg) (cpuNumCores (ccHardwareProfile cfg)) totalC diagStride srcPtr dstPtr
                    else withJanusType @a @e $
                      rangeM 0 (fromIntegral nOut) $ \outIdx -> do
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
                  pure (dstPtr, dstLay, st0 + 1)
    go isRoot st0 (CBinary meta lTree rTree) = do
      (lhsPtr, lhsLay, st1) <- go False st0 lTree
      (rhsPtr, rhsLay, st2) <- go False st1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          dstPtr = if isRoot then finalOutPtr else slotPtr st2
          dstLay = if isRoot then rootOutLay else Nothing
          hasK = not (null (bsK meta))
          mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
          nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
          kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
          useBlis = ccEnableTiling cfg && hasK && (kDim >= 4 || (mDim >= 2 && nDim >= 2 && kDim >= 2 && (isJust (eqT @a @(Complex Float)) || isJust (eqT @a @(Complex Double)))))
          stepSched = lookupStepCPUSchedule st2 mClSched
      if useBlis
        then case (ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, simdDict) of
          (True, HasCPUSIMD _) ->
            lowerBLISContractSIMDWithLayouts @sr @a
              (ccUseParallel cfg)
              (ccParallelThreshold cfg)
              (cpuNumCores (ccHardwareProfile cfg))
              (cpuSimdBytes (ccHardwareProfile cfg))
              (clSizeBytes (cpuL2 (ccHardwareProfile cfg)))
              (clSizeBytes (cpuL3 (ccHardwareProfile cfg)))
              stepSched
              pSR
              verts
              meta
              lhsLay
              rhsLay
              dstLay
              lhsPtr
              rhsPtr
              dstPtr
          _ ->
            lowerBLISContractGenericWithLayouts @sr @a
              (ccUseParallel cfg)
              (ccParallelThreshold cfg)
              stepSched
              pSR
              verts
              meta
              lhsLay
              rhsLay
              dstLay
              lhsPtr
              rhsPtr
              dstPtr
        else
          if ccUseParallel cfg && nOut >= ccParallelThreshold cfg
            then do
              let grain = max 1 (nOut `div` 16)
                  ptrs =
                    withJanusType @a @e $
                      [ fromVoidPtr (toVoidPtr lhsPtr),
                        fromVoidPtr (toVoidPtr rhsPtr),
                        fromVoidPtr (toVoidPtr dstPtr)
                      ]
              withPackedPtrs ptrs $ \packed unpack ->
                parallelForRangeM "tensor_contract" 0 (fromIntegral nOut) (fromIntegral grain) packed $
                  \(_ :: e0 Int32) lo hi wArgs ->
                    withJanusType @a @e0 $
                      case unpack wArgs of
                        [wL, wR, wO] ->
                          let lP = fromVoidPtr (toVoidPtr wL)
                              rP = fromVoidPtr (toVoidPtr wR)
                              oP = fromVoidPtr (toVoidPtr wO)
                           in lowerBinaryContractWithFns
                                @sr
                                @a
                                pSR
                                verts
                                meta
                                (readPtrWithLayout lhsLay lP)
                                (readPtrWithLayout rhsLay rP)
                                (\i v -> writePtrWithLayout dstLay oP v i)
                                lo
                                hi
                        _ -> error "lowerContractTreeCPU: unpack mismatch"
            else
              lowerBinaryContractWithFns
                @sr
                @a
                pSR
                verts
                meta
                (readPtrWithLayout lhsLay lhsPtr)
                (readPtrWithLayout rhsLay rhsPtr)
                (\i v -> writePtrWithLayout dstLay dstPtr v i)
                0
                (fromIntegral nOut)
      pure (dstPtr, dstLay, st2 + 1)

--------------------------------------------------------------------------------
-- 6B. Multi-Output ILP Cluster Lowering on CPU (IO / Argobots C / DejaFu!)
--------------------------------------------------------------------------------

data SomeScanRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  SomeScanRef :: (TensorScalar a) => !(Ref m e a) -> SomeScanRef m e
  SomeAssocRef :: (TensorScalar a, TensorScalar acc) => !Digest -> !(Proxy a) -> !(Ref m e acc) -> !(e a -> m (e acc)) -> !(e acc -> e acc -> m (e acc)) -> !(e acc -> m (e a)) -> SomeScanRef m e

data SimdHoistItem a = SimdHoistItem
  { shiVid :: !Int,
    shiMon :: !(MonoidSpec a),
    shiOp :: !SimdReduceOp,
    shiRedVar :: !Int,
    shiBody :: !(RawExpr a),
    shiPreLets :: ![HoistedLet]
  }

evalHoistedLetsCPU ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  [HoistedLet] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedLetsCPU [] env = pure env
evalHoistedLetsCPU (HoistedLet vid (rhs :: RawExpr b) : rest) env =
  withJanusType @b @e $ do
    v <- evalExprE env rhs >>= letM
    evalHoistedLetsCPU rest (env {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars env)})

evalHoistedGuardsCPU ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  [RawExpr Bool] ->
  LowerEnv m e ->
  m (e Bool)
evalHoistedGuardsCPU [] _ = pure true
evalHoistedGuardsCPU (g : gs) env = do
  b0 <- evalExprE env g
  foldM (\acc g1 -> land acc <$> evalExprE env g1) b0 gs

hoistedReduceMentionsAnyVar :: IS.IntSet -> HoistedReduce -> Bool
hoistedReduceMentionsAnyVar vids (HoistedReduce _ _ _ _ body preLets guards) =
  exprMentionsAnyVar body
    || any (\(HoistedLet _ r) -> exprMentionsAnyVar r) preLets
    || any exprMentionsAnyVar guards
  where
    exprMentionsAnyVar :: forall t. RawExpr t -> Bool
    exprMentionsAnyVar = go IS.empty
      where
        goIx :: IS.IntSet -> IxExpr k -> Bool
        goIx sh = \case
          RIxPair a b -> goIx sh a || goIx sh b
          RIxFst p -> goIx sh p
          RIxSnd p -> goIx sh p
          RIxInL _ a -> goIx sh a
          RIxInR _ b -> goIx sh b
          RIxTag _ a -> goIx sh a
          RIxUntag a -> goIx sh a
          RIxApplyIso _ a -> goIx sh a
          RIxApplyPrism _ a -> goIx sh a
          RIxFromOrd _ e -> go sh e
          _ -> False
        goH :: IS.IntSet -> HExprArgs ts -> Bool
        goH _ HANil = False
        goH sh (HACons e r) = go sh e || goH sh r
        go :: forall c. IS.IntSet -> RawExpr c -> Bool
        go sh = \case
          EScalarVar _ v _ -> not (IS.member v sh) && IS.member v vids
          EOrd _ ix -> goIx sh ix
          EUnOp _ _ x -> go sh x
          EBinOp _ _ x y -> go sh x || go sh y
          ECmp _ _ x y -> go sh x || go sh y
          ESelect _ c t f -> go sh c || go sh t || go sh f
          EIf _ c t f -> go sh c || go sh t || go sh f
          ELet _ v r b -> go sh r || go (IS.insert v sh) b
          ECast _ x -> go sh x
          ERealPart _ x -> go sh x
          EImagPart _ x -> go sh x
          EMkComplex _ r i -> go sh r || go sh i
          EIndex _ _ ix -> goIx sh ix
          EReduce _ _ _ _ b -> go sh b
          EScalarPrim _ _ args -> goH sh args
          EAnnotate _ _ x -> go sh x
          EGuardedAffine _ _ ix _ b -> goIx sh ix || go sh b
          _ -> False

-- | Evaluate hoisted loop-invariant 'EReduce' expressions once before an outer
-- loop, grouping consecutive independent same-domain Float\/Double Add\/Max\/Min
-- reductions (>= 32 elements) into ONE shared AVX2\/AVX-512 SIMD + Argobots
-- parallel pass (supporting both canonical row-major and row-padded strided
-- layouts via 'ReduceVecPlan'!).
evalHoistedReducesCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe CPUMicroSchedule ->
  [HoistedReduce] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedReducesCPU _ _ _ [] env = pure env
evalHoistedReducesCPU simdDict cfg mCpuSched (HoistedReduce vid0 redMon0 rSh0 redVar0 (body0 :: RawExpr redA) preLets0 guards0 : rest0) env = do
  let dEnv = leDimEnv env
      redDim = sixEvalSize dEnv rSh0
      layoutCap dig = layoutVecCapOf (digestLayoutInfo env dig)
      simdOpOf :: MonoidSpec t -> Maybe SimdReduceOp
      simdOpOf mon = case msFastKind mon of
        MonoidFastAdd -> Just SimdRedAdd
        MonoidFastMax -> Just SimdRedMax
        MonoidFastMin -> Just SimdRedMin
        _ -> Nothing
      mOp0 = simdOpOf redMon0
      mRvp0 =
        if ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE && redDim >= 32 && isJust mOp0
          then analyzeReduceVec dEnv layoutCap rSh0 redVar0 body0
          else Nothing
  case (simdDict, mOp0, mRvp0) of
    (HasCPUSIMD _, Just op0, Just rvp0) ->
      let item0 = SimdHoistItem vid0 redMon0 op0 redVar0 body0 preLets0
          -- Greedily peel up to 3 additional independent same-domain reductions
          -- when unconditional (guards0 == []) to share ONE SIMD/parallel pass!
          peelBatch ::
            Int ->
            IS.IntSet ->
            [HoistedReduce] ->
            ([SimdHoistItem redA], [HoistedReduce])
          peelBatch 0 _ xs = ([], xs)
          peelBatch _ _ [] = ([], [])
          peelBatch remCap seenVids xs@(hr@(HoistedReduce v1 m1 sh1 rv1 (b1 :: RawExpr bT) pl1 g1) : more)
            | null guards0,
              null g1,
              Just Refl <- eqT @redA @bT,
              sixEvalSize dEnv sh1 == redDim,
              not (hoistedReduceMentionsAnyVar seenVids hr),
              Just op1 <- simdOpOf m1,
              analyzeReduceVec dEnv layoutCap sh1 rv1 b1 == Just rvp0 =
                let (bs, tailRest) = peelBatch (remCap - 1) (IS.insert v1 seenVids) more
                 in (SimdHoistItem v1 m1 op1 rv1 b1 pl1 : bs, tailRest)
            | otherwise = ([], xs)
          (extraItems, restAfter) = peelBatch 3 (IS.singleton vid0) rest0
          batchItems = item0 : extraItems
          kBatch = length batchItems
          simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
          vwFor elemB =
            let hwDef = max 1 (simdBytes `div` elemB)
             in case mCpuSched of
                  Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
                  _ -> hwDef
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
          runSimdBatch ::
            forall v.
            ( CmdParSIMDWorker m e,
              SIMDShape v redA,
              KnownNat v,
              Fractional (e redA),
              ExpOrd e redA,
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
            ( forall m0 e0.
              (CmdParSIMDWorker m0 e0) =>
              ( ( Fractional (e0 redA),
                  ExpOrd e0 redA,
                  Floating (e0 (SIMDVector e0 v redA)),
                  JanusTyped e0 (SIMDVector e0 v redA),
                  ExpSIMDVec e0 v redA,
                  ExpSIMDMask e0 v redA,
                  ExpSIMDCmp e0 v redA,
                  ExpSIMDArith e0 v redA,
                  ExpSIMDFloat e0 v redA,
                  ExpSIMDReduce e0 v redA,
                  CmdSIMDMem m0 e0 v redA
                ) =>
                m0 ()
              ) ->
              m0 ()
            ) ->
            LowerEnv m e ->
            m [e redA]
          runSimdBatch pV withRedCaps envBatch =
            let vInt = fromIntegral (natVal pV) :: Int
                mkRedCB :: forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> Int -> VecCallbacks m0 e0
                mkRedCB wEnv rVar =
                  VecCallbacks
                    { vcEvalScalar = \bOrd ex -> evalExprE (wEnv {leIxVars = IM.insert rVar bOrd (leIxVars wEnv)}) ex,
                      vcEvalIx = \bOrd ix -> evalIxE (wEnv {leIxVars = IM.insert rVar bOrd (leIxVars wEnv)}) ix,
                      vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
                      vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
                      vcLookupOutPtr = \d -> lookupDigestPtr d wEnv,
                      vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnv d) ord,
                      vcAligned16 = const False
                    }
                combineScalarOp :: forall e0. (ExpJanus e0, Fractional (e0 redA), ExpOrd e0 redA) => SimdReduceOp -> e0 redA -> e0 redA -> e0 redA
                combineScalarOp SimdRedAdd a b = a + b
                combineScalarOp SimdRedMax a b = ifThenElse (a `gt` b) a b
                combineScalarOp SimdRedMin a b = ifThenElse (a `lt` b) a b
                emptyScalarOp :: forall e0. (ExpJanus e0, Fractional (e0 redA)) => SimdReduceOp -> e0 redA
                emptyScalarOp SimdRedAdd = 0
                emptyScalarOp SimdRedMax = negate (1 / 0)
                emptyScalarOp SimdRedMin = 1 / 0
                -- Reduce all K items in batchItems over flat slice [kLo, kHi) (rvpFlat == True)
                -- OR row slice [rLo, rHi) of width rvpInnerDim (rvpFlat == False).
                reduceBatchSlice ::
                  forall m0 e0.
                  ( CmdParSIMDWorker m0 e0,
                    Fractional (e0 redA),
                    ExpOrd e0 redA,
                    Floating (e0 (SIMDVector e0 v redA)),
                    JanusTyped e0 (SIMDVector e0 v redA),
                    ExpSIMDVec e0 v redA,
                    ExpSIMDMask e0 v redA,
                    ExpSIMDCmp e0 v redA,
                    ExpSIMDArith e0 v redA,
                    ExpSIMDFloat e0 v redA,
                    ExpSIMDReduce e0 v redA,
                    CmdSIMDMem m0 e0 v redA
                  ) =>
                  LowerEnv m0 e0 ->
                  e0 Int64 ->
                  e0 Int64 ->
                  m0 [e0 redA]
                reduceBatchSlice wEnv lo hi =
                  withJanusType @redA @e0 $
                    withJanusType @Int64 @e0 $ do
                      let vE0 = fromIntegral vInt :: e0 Int64
                      if rvpFlat rvp0
                        then case batchItems of
                          [SimdHoistItem _ _ op rv body _] -> do
                            -- Singleton flat reduction: 4x-unrolled AVX2 accumulator tree
                            let len = hi - lo
                                nVec = len `quotient` vE0
                                nVec4 = nVec `quotient` 4
                                v4End = nVec4 * 4
                                vecEnd = lo + nVec * vE0
                                redCB = mkRedCB wEnv rv
                                emptyV = vSimdEmpty @e0 @v op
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
                              writeRef sAccRef (combineScalarOp op cur val)
                            sFin <- readRef sAccRef
                            pure [sFin]
                          _ -> do
                            -- Grouped K-way flat reduction: ONE shared SIMD loop + shared tail!
                            let len = hi - lo
                                nVec = len `quotient` vE0
                                vecEnd = lo + nVec * vE0
                            vRefs <- mapM (\it -> newRef (vSimdEmpty @e0 @v (shiOp it))) batchItems
                            let itemPairs = zip batchItems vRefs
                            rangeHintM (LoopHint (if kBatch == 2 then Just 2 else Nothing) True 1) 0 nVec $ \q -> do
                              let base = lo + q * vE0
                              forM_ itemPairs $ \(it, ref) -> do
                                vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True True (shiRedVar it) (mkRedCB wEnv (shiRedVar it)) base (shiBody it)
                                cur <- readRef ref
                                writeRef ref (vSimdCombine (shiOp it) cur vq)
                            sRefs <- mapM (\(it, ref) -> readRef ref >>= \vF -> newRef (vSimdReduce (shiOp it) vF)) itemPairs
                            let tailPairs = zip batchItems sRefs
                            rangeM vecEnd hi $ \k ->
                              forM_ tailPairs $ \(it, sRef) -> do
                                val <- evalExprE (wEnv {leIxVars = IM.insert (shiRedVar it) k (leIxVars wEnv)}) (shiBody it)
                                cur <- readRef sRef
                                writeRef sRef (combineScalarOp (shiOp it) cur val)
                            mapM readRef sRefs
                        else do
                          -- Row-by-row SIMD reduction (handles LVCInnerRow padded layouts like raytrace!)
                          let innerN = rvpInnerDim rvp0
                              nVecRow = innerN `div` vInt
                              vecEndRow = nVecRow * vInt
                              innerNE = fromIntegral innerN :: e0 Int64
                          vRefs <- mapM (\it -> newRef (vSimdEmpty @e0 @v (shiOp it))) batchItems
                          sRefs <- mapM (\it -> newRef (emptyScalarOp @e0 (shiOp it))) batchItems
                          let vPairs = zip batchItems vRefs
                              sPairs = zip batchItems sRefs
                          rangeM lo hi $ \row -> do
                            let rowBase = row * innerNE
                            rangeHintM (LoopHint (if kBatch <= 2 then Just 2 else Nothing) True 1) 0 (fromIntegral nVecRow) $ \q -> do
                              let base = rowBase + q * vE0
                              forM_ vPairs $ \(it, ref) -> do
                                vq <- emitReduceBodyVecStep dEnv pV (Proxy @redA) True False (shiRedVar it) (mkRedCB wEnv (shiRedVar it)) base (shiBody it)
                                cur <- readRef ref
                                writeRef ref (vSimdCombine (shiOp it) cur vq)
                            when (vecEndRow < innerN) $
                              rangeM (fromIntegral vecEndRow) innerNE $ \c -> do
                                let k = rowBase + c
                                forM_ sPairs $ \(it, sRef) -> do
                                  val <- evalExprE (wEnv {leIxVars = IM.insert (shiRedVar it) k (leIxVars wEnv)}) (shiBody it)
                                  cur <- readRef sRef
                                  writeRef sRef (combineScalarOp (shiOp it) cur val)
                          mapM
                            ( \(it, (vRef, sRef)) -> do
                                vFin <- readRef vRef
                                sFin <- readRef sRef
                                pure (combineScalarOp (shiOp it) (vSimdReduce (shiOp it) vFin) sFin)
                            )
                            (zip batchItems (zip vRefs sRefs))
                nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
                parDim = if rvpFlat rvp0 then redDim else rvpOuterDim rvp0
                allBodiesSNodes =
                  foldl' (\acc it -> Map.union acc (collectExprScalarNodes Set.empty (shiBody it))) Map.empty batchItems
             in if redDim >= 1024 && parDim >= 2 && ccUseParallel cfg && nCores >= 2 && fmap cmsParallelAxes mCpuSched /= Just []
                  then withJanusType @redA @e $ do
                    let nChunks = min 32 (min nCores parDim)
                        chunkSz = (parDim + nChunks - 1) `div` nChunks
                        actualC = (parDim + chunkSz - 1) `div` chunkSz
                        kE = fromIntegral kBatch
                    withPanelBuffer @redA (actualC * kBatch) $ \partBuf -> do
                      withEnvLocalArgs envBatch $ \envArgs rebuildEnv -> do
                        let pArgs = LACons partBuf envArgs
                        parallelForRangeSIMDM "tensor_hoist_red_par" 0 (fromIntegral actualC) 1 pArgs $
                          \_ cLo cHi (LACons wPart wEnvArgs) ->
                            withRedCaps $ do
                              let wEnv0 = rebuildEnv wEnvArgs
                                  parE0 = fromIntegral parDim
                                  cSz0 = fromIntegral chunkSz
                              wEnv <- preloadScalarNodes allBodiesSNodes wEnv0
                              rangeM cLo cHi $ \c -> do
                                let lo = c * cSz0
                                    hiRaw = lo + cSz0
                                    hi = ifThenElse (hiRaw `lt` parE0) hiRaw parE0
                                vals <- reduceBatchSlice wEnv lo hi
                                forM_ (zip [0 :: Int ..] vals) $ \(bi, s) ->
                                  pokeElemOff wPart s (c * fromIntegral kBatch + fromIntegral bi)
                      forM (zip [0 :: Int ..] batchItems) $ \(bi, it) -> do
                        totRef <- newRef (emptyScalarOp @e (shiOp it))
                        rangeM 0 (fromIntegral actualC) $ \c -> do
                          v <- peekElemOff partBuf (c * kE + fromIntegral bi)
                          cur <- readRef totRef
                          writeRef totRef (combineScalarOp (shiOp it) cur v)
                        readRef totRef
                  else reduceBatchSlice envBatch 0 (fromIntegral parDim)
          dispatchSimd :: LowerEnv m e -> m [e redA]
          dispatchSimd envBatch =
            case (eqT @redA @Float, eqT @redA @Double) of
              (Just Refl, _) ->
                let vw = vwFor 4
                    lim = rvpInnerDim rvp0
                 in if vw >= 16 && lim >= 16 then runSimdBatch (Proxy @16) id envBatch else if vw >= 8 && lim >= 8 then runSimdBatch (Proxy @8) id envBatch else runSimdBatch (Proxy @4) id envBatch
              (_, Just Refl) ->
                let vw = vwFor 8
                    lim = rvpInnerDim rvp0
                 in if vw >= 8 && lim >= 8 then runSimdBatch (Proxy @8) id envBatch else if vw >= 4 && lim >= 4 then runSimdBatch (Proxy @4) id envBatch else runSimdBatch (Proxy @2) id envBatch
              _ ->
                mapM (\it -> evalExprE envBatch (mkReduce (shiMon it) rSh0 (shiRedVar it) (shiBody it))) batchItems
       in withJanusType @redA @e $ do
            envBatch <- foldM (\eAcc it -> evalHoistedLetsCPU (shiPreLets it) eAcc) env batchItems
            finVals <-
              if null guards0
                then dispatchSimd envBatch
                else do
                  -- Guarded singleton SIMD reduction
                  cond <- evalHoistedGuardsCPU guards0 envBatch
                  resRef <- evalMonoidEmptyValE dEnv redMon0 >>= newRef
                  whenM_ cond $ do
                    vs <- dispatchSimd envBatch
                    case vs of
                      (v0 : _) -> writeRef resRef v0
                      [] -> pure ()
                  vOut <- readRef resRef
                  pure [vOut]
            envBound <-
              foldM
                ( \eAcc (it, fv) -> do
                    vBound <- letM fv
                    pure (eAcc {leScalarVars = IM.insert (shiVid it) (SomeExp vBound) (leScalarVars eAcc)})
                )
                env
                (zip batchItems finVals)
            evalHoistedReducesCPU simdDict cfg mCpuSched restAfter envBound
    _ -> withJanusType @redA @e $ do
      envLoc <- evalHoistedLetsCPU preLets0 env
      finVal <-
        if null guards0
          then evalExprE envLoc (mkReduce redMon0 rSh0 redVar0 body0)
          else do
            cond <- evalHoistedGuardsCPU guards0 envLoc
            resRef <- evalMonoidEmptyValE dEnv redMon0 >>= newRef
            whenM_ cond (evalExprE envLoc (mkReduce redMon0 rSh0 redVar0 body0) >>= writeRef resRef)
            readRef resRef
      vBound <- letM finVal
      evalHoistedReducesCPU simdDict cfg mCpuSched rest0 (env {leScalarVars = IM.insert vid0 (SomeExp vBound) (leScalarVars env)})

lowerClusterCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe ClusterSchedule ->
  Maybe ContractionTree ->
  Int ->
  LowerEnv m e ->
  FusedCluster ->
  m ()
lowerClusterCPU simdDict cfg mClSched mTreeOverride extraBaseOff env = \case
  ClusterFor cid cfSh nElems ixVar bindings ->
    let dEnv = leDimEnv env
        mCpuSched = case mClSched of
          Just (ClusterScheduleCPU cs) -> Just cs
          _ -> Nothing
        hasCustomLay dig = isJust (digestLayoutInfo env dig)
        layoutCap dig = layoutVecCapOf (digestLayoutInfo env dig)
        writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
        sNodes = collectBindingsScalarNodes writtenDigs bindings
        lowerScalarFor =
          let unrollF = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just u; [] -> Nothing of
                Just u | u > 1 -> Just (min 4 u)
                _ -> Nothing
              hint = LoopHint {lhUnroll = unrollF, lhIvdep = True, lhStep = 1}
              evalRangeScalar envBase bs lo hi =
                case simdDict of
                  HasCPUSIMD CPUFastIO ->
                    case tryRunFastClusterBindingsRangeIO envBase ixVar bs (runIdentity lo) (runIdentity hi) 1 of
                      Just fastAct -> fastAct
                      Nothing ->
                        let !fBs = compileClusterBindings envBase (IM.singleton ixVar id) IM.empty id bs
                         in rangeHintM hint lo hi fBs
                  _ ->
                    let !fBs = compileClusterBindings envBase (IM.singleton ixVar id) IM.empty id bs
                     in rangeHintM hint lo hi fBs
           in do
                let (hReds, bindings1) = hoistBindingsInvariantReduces dEnv (if nElems == 1 then -1 else ixVar) nElems bindings
                    envIx0 = if nElems == 1 then env {leIxVars = IM.insert ixVar 0 (leIxVars env)} else env
                envPre <- preloadScalarNodes sNodes envIx0
                envHoist0 <- evalHoistedReducesCPU simdDict cfg mCpuSched hReds envPre
                let bodyWork0 = estClusterBindingsWork dEnv bindings1
                    workThresh = max 2048 (ccParallelThreshold cfg * 4)
                    shouldPar0 = ccUseParallel cfg && nElems >= 2 && (nElems >= ccParallelThreshold cfg || nElems * bodyWork0 >= workThresh)
                    shouldPeel0 =
                      nElems >= 2
                        && bindingsTestIxZero ixVar bindings1
                        && not shouldPar0
                if shouldPeel0
                  then do
                    let bs0 = peelIxZeroBindings ixVar True bindings1
                        bs1Raw = peelIxZeroBindings ixVar False bindings1
                        (hSc1, bs1) = hoistBindingsInvariantScalars writtenDigs ixVar (nElems - 1) bs1Raw
                    _ <- evalClusterBindings (envHoist0 {leIxVars = IM.insert ixVar 0 (leIxVars envHoist0)}) 0 bs0
                    envHoist1 <- evalHoistedLetsCPU hSc1 envHoist0
                    evalRangeScalar envHoist1 bs1 1 (fromIntegral nElems)
                  else do
                    let (hScs, bindings') = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVar) nElems bindings1
                        bodyWork' = estClusterBindingsWork dEnv bindings'
                        shouldPar' = ccUseParallel cfg && nElems >= 2 && (nElems >= ccParallelThreshold cfg || nElems * bodyWork' >= workThresh)
                    envHoist <- evalHoistedLetsCPU hScs envHoist0
                    case simdDict of
                      HasCPUSIMD CPUFastIO ->
                        evalRangeScalar envHoist bindings' 0 (fromIntegral nElems)
                      _ ->
                        if not shouldPar'
                          then evalRangeScalar envHoist bindings' 0 (fromIntegral nElems)
                          else dispatchRangeCPUWork cfg "tensor_cfor" nElems bodyWork' envHoist $ \wEnv lo hi -> do
                            wEnvPre <- preloadScalarNodes sNodes wEnv
                            let !fBs = compileClusterBindings wEnvPre (IM.singleton ixVar id) IM.empty id bindings'
                            rangeHintM hint lo hi fBs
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
          [SomeClusterBinding] ->
          (forall m0 e0. (CmdParSIMDWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> m0 ()) ->
          m ()
        lowerVecFor pV _ vp vecEnv vecBs emitStep =
          let vInt = fromIntegral (natVal pV) :: Int
              allowUnroll = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just (min 4 u); [] -> Nothing of
                Just u | u > 1 -> Just u
                _ -> Just 2
              vHint = LoopHint {lhUnroll = allowUnroll, lhIvdep = True, lhStep = 1}
           in if vpFlat vp
                then do
                  let nVecTotal = nElems `div` vInt
                      vecEnd = nVecTotal * vInt
                  dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_vec" nElems nVecTotal vecEnv $ \wEnv lo hi -> do
                    wEnvPre <- preloadScalarNodes sNodes wEnv
                    rangeHintM vHint lo hi $ \q ->
                      emitStep wEnvPre (q * fromIntegral vInt)
                  when (vecEnd < nElems) $ do
                    envPre <- preloadScalarNodes sNodes vecEnv
                    rangeM (fromIntegral vecEnd) (fromIntegral nElems) $ \i -> do
                      let env' = envPre {leIxVars = IM.insert ixVar i (leIxVars envPre)}
                      _ <- evalClusterBindings env' i vecBs
                      pure ()
                else do
                  let nOuter = vpOuterDim vp
                      nInner = vpInnerDim vp
                      nVecRow = nInner `div` vInt
                      vecEndRow = nVecRow * vInt
                  dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_vec_rows" nElems nOuter vecEnv $ \wEnv rLo rHi -> do
                    wEnvPre <- preloadScalarNodes sNodes wEnv
                    rangeM rLo rHi $ \row -> do
                      let rowBase = row * fromIntegral nInner
                      rangeHintM vHint 0 (fromIntegral nVecRow) $ \q ->
                        emitStep wEnvPre (rowBase + q * fromIntegral vInt)
                      when (vecEndRow < nInner) $
                        rangeM (fromIntegral vecEndRow) (fromIntegral nInner) $ \c -> do
                          let idx = rowBase + c
                              wEnv' = wEnvPre {leIxVars = IM.insert ixVar idx (leIxVars wEnvPre)}
                          _ <- evalClusterBindings wEnv' idx vecBs
                          pure ()
        mkVecCB ::
          forall m0 e0.
          (CmdParWorker m0 e0) =>
          LowerEnv m0 e0 ->
          VecCallbacks m0 e0
        mkVecCB wEnv =
          VecCallbacks
            { vcEvalScalar = \baseOrd ex -> evalExprE (wEnv {leIxVars = IM.insert ixVar baseOrd (leIxVars wEnv)}) ex,
              vcEvalIx = \baseOrd ix -> evalIxE (wEnv {leIxVars = IM.insert ixVar baseOrd (leIxVars wEnv)}) ix,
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
              fmap sequence_ $
                mapM
                  ( \(SomeClusterBinding dig _ _ _ _ (ex :: RawExpr cA)) ->
                      case tryEvalConstSmallTable dEnv ixVar nElems ex of
                        Nothing -> Nothing
                        Just vals ->
                          Just $
                            forM_ (zip [0 :: Int ..] vals) $ \(k, val) ->
                              writeDigestElemE @cA env dig (evalLitE @e val) (fromIntegral k)
                  )
                  bindings
          | otherwise = Nothing
     in (\def -> maybe def id tryConstLUTCluster) $
          case (ccEnableTiling cfg, matchTiledPermuteND dEnv hasCustomLay cfSh ixVar bindings) of
          (True, Just (TiledPermuteNDMatch bDim rows cols srcVar (srcExpr :: RawExpr elemA) dig0 sVar0 man0 postBs)) ->
            -- General N-D L1-staged transpose (2D, 3D batched, 4D attention, with
            -- virtual producer prologue and fused output epilogue!).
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
                                { leIxVars = IM.insert ixVar dstIdx (leIxVars wEnv),
                                  leScalarVars = IM.insert sVar0 (SomeExp val) (leScalarVars wEnv)
                                }
                        _ <- evalClusterBindings wEnv1 dstIdx postBs
                        pure ()
                    tileSz = case mCpuSched >>= \cs -> case cmsTileL1 cs of (t : _) | t >= 4 -> Just (min 64 t); _ -> Nothing of
                      Just t -> t
                      Nothing -> 16
                    trav = maybe TravRowMajor cmsTileTraversal mCpuSched
                 in lowerTiledTransposeBatchedCPUWithIO @elemA
                      (ccUseParallel cfg)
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
          _ ->
            case analyzeOuterUnswitch dEnv hasCustomLay cfSh ixVar bindings of
              Just (OuterUnswitchPlan _ innerSh innerN chanList) ->
                withJanusType @Word8 @e $
                  forM_ (zip [0 :: Int ..] chanList) $ \(cIdx, chanBs) ->
                    let shiftBind (seen, eAcc) (SomeClusterBinding dig _ True _ _ (_ :: RawExpr bA)) =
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
                     in lowerClusterCPU simdDict cfg Nothing mTreeOverride extraBaseOff envChan (ClusterFor cid innerSh innerN ixVar chanBs)
              Nothing ->
                case (ccEnableTiling cfg, matchStencil1D dEnv hasCustomLay cfSh nElems ixVar bindings) of
                  (True, Just (Stencil1DMatch outN inN _ pad haloSpan (srcNode :: RawNode sIx stA) localVar haloTabId haloBs)) ->
                    -- L1-stack halo-staged 1D stencil: stages (curT + haloSpan) input
                    -- elements once per tile with boundary zero-padding so the inner
                    -- stencil loop is branch-free and L1-resident!
                    let tileSz0 = case mCpuSched >>= \cs -> case cmsTileL1 cs of (t : _) | t >= 16 -> Just (min 256 t); _ -> Nothing of
                          Just t -> t
                          Nothing -> 128
                        tileSz = min outN tileSz0
                        nTiles = (outN + tileSz - 1) `div` tileSz
                     in dispatchRangeCPU cfg "tensor_cfor_stencil" nTiles env $ \(wEnv :: LowerEnv m0 e0) tLo tHi ->
                          withJanusType @stA @e0 $
                            withJanusType @Int64 @e0 $
                              withPanelBuffer @stA (tileSz + haloSpan) $ \haloBuf -> do
                                let srcPtr = lookupNodePtr srcNode wEnv
                                    tE = fromIntegral tileSz :: e0 Int64
                                    outNE = fromIntegral outN :: e0 Int64
                                    inNE = fromIntegral inN :: e0 Int64
                                    padE = fromIntegral pad :: e0 Int64
                                    haloE = fromIntegral haloSpan :: e0 Int64
                                    zeroA = scalarZeroE (Proxy @stA)
                                    wEnvHalo = wEnv {leSTMTabs = IM.insert haloTabId (SomeMTabPtr (rawNodeShape srcNode) haloBuf) (leSTMTabs wEnv)}
                                rangeM tLo tHi $ \tIdx -> do
                                  let tileStart = tIdx * tE
                                      remOut = outNE - tileStart
                                      curT = ifThenElse (tE `lt` remOut) tE remOut
                                      haloLen = curT + haloE
                                  -- Stage halo tile into L1 buffer with boundary zero-padding
                                  rangeHintM (LoopHint (Just 4) True 1) 0 haloLen $ \h -> do
                                    let srcPos = tileStart - padE + h
                                    ifThenElseM_
                                      ((srcPos `ge` 0) `land` (srcPos `lt` inNE))
                                      (peekElemOff srcPtr srcPos >>= \v -> pokeElemOff haloBuf v h)
                                      (pokeElemOff haloBuf zeroA h)
                                  -- Evaluate stencil bindings reading straight from L1 haloBuf
                                  rangeHintM (LoopHint (Just 2) True 1) 0 curT $ \loc -> do
                                    let gIdx = tileStart + loc
                                        wEnv' =
                                          wEnvHalo
                                            { leIxVars = IM.insert ixVar gIdx (IM.insert localVar loc (leIxVars wEnvHalo))
                                            }
                                    _ <- evalClusterBindings wEnv' gIdx haloBs
                                    pure ()
                  _ ->
                    case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, matchTopReduce dEnv layoutCap bindings) of
                      (HasCPUSIMD _, True, Just (TopReduceMatch preLets redMon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs (Just opTag) (Just rvp)))
                        | not (nElems == 1 && bindingsHaveBigReduce dEnv 16 postBs) ->
                            let evalPreLets :: forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> m0 (LowerEnv m0 e0)
                                evalPreLets =
                                  foldM
                                    ( \acc (TopReduceLet vid (rhs :: RawExpr lb)) ->
                                        withJanusType @lb @e0 $ do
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
                                  ( forall m0 e0.
                                    (CmdParSIMDWorker m0 e0) =>
                                    ( ( Fractional (e0 redA),
                                        Floating (e0 (SIMDVector e0 v redA)),
                                        JanusTyped e0 (SIMDVector e0 v redA),
                                        ExpSIMDVec e0 v redA,
                                        ExpSIMDMask e0 v redA,
                                        ExpSIMDCmp e0 v redA,
                                        ExpSIMDArith e0 v redA,
                                        ExpSIMDFloat e0 v redA,
                                        ExpSIMDReduce e0 v redA,
                                        CmdSIMDMem m0 e0 v redA
                                      ) =>
                                      m0 ()
                                    ) ->
                                    m0 ()
                                  ) ->
                                  m ()
                                runSimdReduce pV withRedCaps =
                                  case lowerMonoidSpec redMon of
                                    LoweredMonoid (_ :: Proxy redAcc) emptyM injectM combineM finalizeM ->
                                      let vInt = fromIntegral (natVal pV) :: Int
                                          reduceSlice ::
                                            forall m0 e0.
                                            ( CmdParSIMDWorker m0 e0,
                                              Fractional (e0 redA),
                                              Floating (e0 (SIMDVector e0 v redA)),
                                              JanusTyped e0 (SIMDVector e0 v redA),
                                              ExpSIMDVec e0 v redA,
                                              ExpSIMDMask e0 v redA,
                                              ExpSIMDCmp e0 v redA,
                                              ExpSIMDArith e0 v redA,
                                              ExpSIMDFloat e0 v redA,
                                              ExpSIMDReduce e0 v redA,
                                              CmdSIMDMem m0 e0 v redA
                                            ) =>
                                            LowerEnv m0 e0 ->
                                            e0 Int64 ->
                                            e0 Int64 ->
                                            m0 (e0 redA)
                                          reduceSlice wEnv lo hi =
                                            withJanusType @redA @e0 $
                                              withJanusType @redAcc @e0 $
                                                withJanusType @Int64 @e0 $ do
                                                  let dEnv0 = leDimEnv wEnv
                                                      vE0 = fromIntegral vInt :: e0 Int64
                                                      redCB =
                                                        VecCallbacks
                                                          { vcEvalScalar = \bOrd ex -> evalExprE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ex,
                                                            vcEvalIx = \bOrd ix -> evalIxE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ix,
                                                            vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
                                                            vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
                                                            vcLookupOutPtr = \d -> lookupDigestPtr d wEnv,
                                                            vcPhysOrd = \d ord -> stridedPhysOrdE (digestLayoutInfo wEnv d) ord,
                                                            vcAligned16 = const False
                                                          }
                                                      emptyV = vSimdEmpty @e0 @v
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
                                                        v0 <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True True redVar redCB base body
                                                        v1 <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True True redVar redCB (base + vE0) body
                                                        v2 <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True True redVar redCB (base + 2 * vE0) body
                                                        v3 <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True True redVar redCB (base + 3 * vE0) body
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
                                                        vq <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True True redVar redCB (lo + q * vE0) body
                                                        readRef combRef >>= \c -> writeRef combRef (vSimdCombine c vq)
                                                      vFin <- readRef combRef
                                                      sAccRef <- injectM dEnv0 (vSimdReduce vFin) >>= newRef
                                                      rangeM vecEnd hi $ \k -> do
                                                        val <- evalExprE (wEnv {leIxVars = IM.insert redVar k (leIxVars wEnv)}) body
                                                        cur <- readRef sAccRef
                                                        inj <- injectM dEnv0 val
                                                        nxt <- combineM dEnv0 cur inj
                                                        writeRef sAccRef nxt
                                                      finAcc <- readRef sAccRef
                                                      finalizeM dEnv0 finAcc
                                                    else do
                                                      let innerN = rvpInnerDim rvp
                                                          nVecRow = innerN `div` vInt
                                                          vecEndRow = nVecRow * vInt
                                                          innerNE = fromIntegral innerN :: e0 Int64
                                                      vRef <- newRef emptyV
                                                      sAccRef <- emptyM dEnv0 >>= newRef
                                                      rangeM lo hi $ \row -> do
                                                        let rowBase = row * innerNE
                                                        rangeHintM (LoopHint (Just 2) True 1) 0 (fromIntegral nVecRow) $ \q -> do
                                                          vq <- emitReduceBodyVecStep dEnv0 pV (Proxy @redA) True False redVar redCB (rowBase + q * vE0) body
                                                          readRef vRef >>= \c -> writeRef vRef (vSimdCombine c vq)
                                                        when (vecEndRow < innerN) $
                                                          rangeM (fromIntegral vecEndRow) innerNE $ \c -> do
                                                            val <- evalExprE (wEnv {leIxVars = IM.insert redVar (rowBase + c) (leIxVars wEnv)}) body
                                                            cur <- readRef sAccRef
                                                            inj <- injectM dEnv0 val
                                                            nxt <- combineM dEnv0 cur inj
                                                            writeRef sAccRef nxt
                                                      vFin <- readRef vRef
                                                      vInj <- injectM dEnv0 (vSimdReduce vFin)
                                                      sCur <- readRef sAccRef
                                                      tot <- combineM dEnv0 vInj sCur
                                                      finalizeM dEnv0 tot
                                          nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
                                          parDim = if rvpFlat rvp then redDim else rvpOuterDim rvp
                                       in if nElems == 1 && redDim >= 1024 && parDim >= 2 && ccUseParallel cfg && nCores >= 2 && fmap cmsParallelAxes mCpuSched /= Just []
                                            then withJanusType @redA @e $
                                              withJanusType @redAcc @e $ do
                                                let nChunks = min 32 (min nCores parDim)
                                                    chunkSz = (parDim + nChunks - 1) `div` nChunks
                                                    actualC = (parDim + chunkSz - 1) `div` chunkSz
                                                envPreL <- evalPreLets (env {leIxVars = IM.insert ixVar 0 (leIxVars env)})
                                                withPanelBuffer @redA actualC $ \partBuf -> do
                                                  withEnvLocalArgs envPreL $ \envArgs rebuildEnv -> do
                                                    let pArgs = LACons partBuf envArgs
                                                    parallelForRangeSIMDM "tensor_cfor_red_par" 0 (fromIntegral actualC) 1 pArgs $
                                                      \_ cLo cHi (LACons wPart wEnvArgs) ->
                                                        withRedCaps $ do
                                                          let wEnv0 = rebuildEnv wEnvArgs
                                                              wEnv = wEnv0 {leIxVars = IM.insert ixVar 0 (leIxVars wEnv0)}
                                                              parE0 = fromIntegral parDim
                                                              cSz0 = fromIntegral chunkSz
                                                          rangeM cLo cHi $ \c -> do
                                                            let lo = c * cSz0
                                                                hiRaw = lo + cSz0
                                                                hi = ifThenElse (hiRaw `lt` parE0) hiRaw parE0
                                                            s <- reduceSlice wEnv lo hi
                                                            pokeElemOff wPart s c
                                                  totRef <- emptyM dEnv >>= newRef
                                                  rangeM 0 (fromIntegral actualC) $ \c -> do
                                                    v <- peekElemOff partBuf c
                                                    cur <- readRef totRef
                                                    inj <- injectM dEnv v
                                                    nxt <- combineM dEnv cur inj
                                                    writeRef totRef nxt
                                                  fin <- readRef totRef >>= finalizeM dEnv
                                                  when isMan $ writeDigestElemE @redA envPreL dig fin 0
                                                  let envPost = envPreL {leIxVars = IM.insert ixVar 0 (leIxVars envPreL), leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars envPreL)}
                                                  _ <- evalClusterBindings envPost 0 postBs
                                                  pure ()
                                            else dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_red" (nElems * redDim) nElems env $ \wEnv lo hi ->
                                              withRedCaps $
                                                rangeM lo hi $ \outI -> do
                                                  wEnvOut <- evalPreLets (wEnv {leIxVars = IM.insert ixVar outI (leIxVars wEnv)})
                                                  fin <- reduceSlice wEnvOut 0 (fromIntegral parDim)
                                                  when isMan $ writeDigestElemE @redA wEnvOut dig fin outI
                                                  let wEnvPost = wEnvOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvOut)}
                                                  _ <- evalClusterBindings wEnvPost outI postBs
                                                  pure ()
                             in case (opTag, eqT @redA @Float, eqT @redA @Double) of
                                  (SimdRedAdd, Just Refl, _) ->
                                    let vw = vwFor 4
                                        lim = rvpInnerDim rvp
                                     in if vw >= 16 && lim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                                  (SimdRedMax, Just Refl, _) ->
                                    let vw = vwFor 4
                                        lim = rvpInnerDim rvp
                                     in if vw >= 16 && lim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                                  (SimdRedMin, Just Refl, _) ->
                                    let vw = vwFor 4
                                        lim = rvpInnerDim rvp
                                     in if vw >= 16 && lim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                                  (SimdRedAdd, _, Just Refl) ->
                                    let vw = vwFor 8
                                        lim = rvpInnerDim rvp
                                     in if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && lim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                                  (SimdRedMax, _, Just Refl) ->
                                    let vw = vwFor 8
                                        lim = rvpInnerDim rvp
                                     in if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && lim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                                  (SimdRedMin, _, Just Refl) ->
                                    let vw = vwFor 8
                                        lim = rvpInnerDim rvp
                                     in if vw >= 8 && lim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && lim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                                  _ -> lowerScalarFor
                      _ ->
                        let (hScVec, bindingsVec) = hoistBindingsInvariantScalars writtenDigs (if nElems == 1 then -1 else ixVar) nElems bindings
                         in case (simdDict, ccEnableSIMD cfg, analyzeClusterForVec dEnv layoutCap cfSh nElems ixVar bindingsVec) of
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
                                                    then lowerVecFor (Proxy @16) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @16) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                                                    else
                                                      if vw >= 8 && vpInnerDim vp >= 8
                                                        then lowerVecFor (Proxy @8) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @8) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                                                        else lowerVecFor (Proxy @4) (Proxy @Float) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                                        VecDouble ->
                                          let vw = vwFor 8
                                           in if vw <= 1
                                                then lowerScalarFor
                                                else
                                                  if vw >= 8 && vpInnerDim vp >= 8
                                                    then lowerVecFor (Proxy @8) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @8) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                                                    else
                                                      if vw >= 4 && vpInnerDim vp >= 4
                                                        then lowerVecFor (Proxy @4) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @4) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                                                        else lowerVecFor (Proxy @2) (Proxy @Double) vp envVec bindingsVec (\wEnv bOrd -> emitClusterForVecStep dEnv (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindingsVec)
                              _ -> lowerScalarFor
  ClusterRowLocal _ _ innerSh outerDim innerDim colVar localBufs peakRowBytes globalOuts rlSteps ->
    let writtenDigs = Set.union (Map.keysSet localBufs) (Map.keysSet globalOuts)
        sNodes = foldl' (\acc (RowLocalStep _ bs _) -> Map.union acc (collectBindingsScalarNodes writtenDigs bs)) Map.empty rlSteps
        innerDimE0 :: forall e0. (ExpJanus e0) => e0 Int64
        innerDimE0 = fromIntegral innerDim
     in dispatchRangeCPU cfg "tensor_row_local" outerDim env $ \wEnv rLo rHi ->
          withStackBytes (max 8 peakRowBytes) $ \rowScratch -> do
            wEnvPre <- preloadScalarNodes sNodes wEnv
            let wEnvLocal = bindRowLocalMTabs innerSh rowScratch localBufs wEnvPre
                compiledSteps =
                  [ compileRowLocalBindings
                      wEnvLocal
                      (IM.fromList [(sIxV, \fr -> sfFst fr * innerDimE0 + sfSnd fr), (colVar, sfSnd)])
                      IM.empty
                      (\fr -> sfFst fr * innerDimE0 + sfSnd fr)
                      sfSnd
                      localBufs
                      globalOuts
                      bs
                    | RowLocalStep sIxV bs _ <- rlSteps
                  ]
            rangeM rLo rHi $ \row ->
              forM_ compiledSteps $ \fStep ->
                rangeHintM (LoopHint Nothing True 1) 0 innerDimE0 $ \col ->
                  fStep (StrictFrame row col)
  ClusterScanSeq _ _ nElems ixVar steps -> do
    -- Allocate carry refs for all scans upfront, then step through topologically interleaved steps
    let indexedSteps = zip [0 :: Int ..] steps
    refMap <-
      fmap IM.fromList $
        fmap concat $
          mapM
            ( \(idx, st) -> case st of
                SeqStepScan op -> (\r -> [(idx, r)]) <$> initScanRef op
                SeqStepBind _ -> pure []
            )
            indexedSteps
    rangeM 0 (fromIntegral nElems) $ \i -> do
      let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
      _ <- execSeqSteps i env0 refMap indexedSteps
      pure ()
  ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs mPostUnpack _ ->
    case lowerMonoidSpec mon of
      LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
        let dEnv = leDimEnv env
            runPostUnpack ::
              forall mU eU.
              (CmdParWorker mU eU) =>
              LowerEnv mU eU ->
              eU Int64 ->
              mU ()
            runPostUnpack envPost i =
              case mPostUnpack of
                Nothing -> pure ()
                Just (innerK, uIxVar, uBs) ->
                  let kE = fromIntegral innerK
                      baseU = i * kE
                   in if innerK <= 8
                        then forM_ [0 .. innerK - 1] $ \uInt -> do
                          let idxU = baseU + fromIntegral uInt
                              envU = envPost {leIxVars = IM.insert uIxVar idxU (leIxVars envPost)}
                          _ <- evalClusterBindings envU idxU uBs
                          pure ()
                        else rangeM 0 kE $ \u -> do
                          let idxU = baseU + u
                              envU = envPost {leIxVars = IM.insert uIxVar idxU (leIxVars envPost)}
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
                && nElems >= 2
                && (ccAssocScanMode cfg == AssocScanKoggeStone || preHasManifest || actualChunks > 2)
         in if useTwoPass
              then withJanusType @scanAcc @e $
                withJanusType @elemA @e $
                  withJanusType @Int64 @e $ do
                    let align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
                        accBytes = align64 (nElems * monoidSpecAccBytes mon)
                        accOff = extraBaseOff
                        totOff = if not preHasManifest then extraBaseOff else extraBaseOff + accBytes
                        blkTotPtr = fromVoidPtr (toVoidPtr (ptrAdd (leScratch env) (fromIntegral totOff))) :: e (Ptr scanAcc)

                        inputPairs = Map.toAscList (leInputs env)
                        inputNames = map fst inputPairs
                        extraOutPairs = Map.toAscList (leExtraOuts env)
                        extraOutDigs = map fst extraOutPairs
                        nExtra = length extraOutPairs
                        allPtrs = leScratch env : leRootOut env : map snd extraOutPairs <> map snd inputPairs
                        withWorkerEnvRange ::
                          String ->
                          Int ->
                          Int ->
                          (forall m0 e0. (CmdParWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> e0 Int64 -> m0 ()) ->
                          m ()
                        withWorkerEnvRange lbl rLo rHi chunkBody =
                          withPackedPtrs allPtrs $ \packedArgs unpackArgs ->
                            parallelForRangeM lbl (fromIntegral rLo) (fromIntegral rHi) 1 packedArgs $
                              \_ cLo cHi wArgs ->
                                case unpackArgs wArgs of
                                  (wScratch : wRootOut : wRest) ->
                                    let (wExtraPtrs, wInPtrs) = splitAt nExtra wRest
                                        wEnv =
                                          LowerEnv
                                            { leDimEnv = leDimEnv env,
                                              leInputs = Map.fromList (zip inputNames wInPtrs),
                                              leScratch = wScratch,
                                              leSlots = leSlots env,
                                              leAliases = leAliases env,
                                              leRootDigest = leRootDigest env,
                                              leRootOut = wRootOut,
                                              leExtraOuts = Map.fromList (zip extraOutDigs wExtraPtrs),
                                              leLayouts = leLayouts env,
                                              leLayoutDims = leLayoutDims env,
                                              leIxVars = IM.empty,
                                              leScalarVars = IM.empty,
                                              leScalarNodes = Map.empty,
                                              leSTRefs = IM.empty,
                                              leSTMTabs = IM.empty
                                            }
                                     in chunkBody wEnv cLo cHi
                                  _ -> error "ClusterAssocScan(2pass): packed pointer unpack mismatch"

                    if not preHasManifest
                      then do
                        withWorkerEnvRange "tensor_cscan_p1" 0 (actualChunks - 1) $ \(wEnv :: LowerEnv m0 e0) cLo cHi ->
                          withJanusType @scanAcc @e0 $
                            withJanusType @elemA @e0 $
                              withJanusType @Int64 @e0 $ do
                                let wTot = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral totOff))) :: e0 (Ptr scanAcc)
                                    nE0 = fromIntegral nElems :: e0 Int64
                                    cSz0 = fromIntegral chunkSz :: e0 Int64
                                    hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                                rangeM cLo cHi $ \c -> do
                                  let iLo = c * cSz0
                                      iHiRaw = iLo + cSz0
                                      iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                                  accRef <- emptyM dEnv >>= newRef
                                  ifThenElseM_
                                    (c `eq` 0)
                                    ( rangeHintM hint iLo iHi $ \i -> do
                                        let wEnv0 = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                                        wEnv1 <- evalClusterBindings wEnv0 i preBs
                                        x <- evalExprE wEnv1 inE
                                        cur <- readRef accRef
                                        inj <- injectM dEnv x
                                        nxt <- combineM dEnv cur inj
                                        writeRef accRef nxt
                                        nxtBound <- readRef accRef
                                        fin <- finalizeM dEnv nxtBound
                                        when isMan $ writeDigestElemE @elemA wEnv1 dig fin i
                                        let wEnv2 = wEnv1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnv1)}
                                        wEnv3 <- evalClusterBindings wEnv2 i postBs
                                        runPostUnpack wEnv3 i
                                    )
                                    ( rangeHintM hint iLo iHi $ \i -> do
                                        let wEnv0 = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                                        wEnv1 <- evalClusterBindings wEnv0 i preBs
                                        x <- evalExprE wEnv1 inE
                                        cur <- readRef accRef
                                        inj <- injectM dEnv x
                                        nxt <- combineM dEnv cur inj
                                        writeRef accRef nxt
                                    )
                                  fin <- readRef accRef
                                  pokeElemOff wTot fin c
                        runRef <- emptyM dEnv >>= newRef
                        rangeM 0 (fromIntegral (actualChunks - 1)) $ \c -> do
                          tot <- peekElemOff blkTotPtr c
                          prev <- readRef runRef
                          nxt <- combineM dEnv prev tot
                          pokeElemOff blkTotPtr nxt c
                          writeRef runRef nxt
                        withWorkerEnvRange "tensor_cscan_p3" 1 actualChunks $ \(wEnv :: LowerEnv m0 e0) cLo cHi ->
                          withJanusType @scanAcc @e0 $
                            withJanusType @elemA @e0 $
                              withJanusType @Int64 @e0 $ do
                                let wOff = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral totOff))) :: e0 (Ptr scanAcc)
                                    nE0 = fromIntegral nElems :: e0 Int64
                                    cSz0 = fromIntegral chunkSz :: e0 Int64
                                    hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                                rangeM cLo cHi $ \c -> do
                                  let iLo = c * cSz0
                                      iHiRaw = iLo + cSz0
                                      iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                                  prefix <- peekElemOff wOff (c - 1)
                                  accRef <- newRef prefix
                                  rangeHintM hint iLo iHi $ \i -> do
                                    let wEnv0 = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                                    wEnv1 <- evalClusterBindings wEnv0 i preBs
                                    x <- evalExprE wEnv1 inE
                                    cur <- readRef accRef
                                    inj <- injectM dEnv x
                                    nxt <- combineM dEnv cur inj
                                    writeRef accRef nxt
                                    nxtBound <- readRef accRef
                                    fin <- finalizeM dEnv nxtBound
                                    when isMan $ writeDigestElemE @elemA wEnv1 dig fin i
                                    let wEnv2 = wEnv1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnv1)}
                                    wEnv3 <- evalClusterBindings wEnv2 i postBs
                                    runPostUnpack wEnv3 i
                      else do
                        withWorkerEnvRange "tensor_cscan_p1" 0 actualChunks $ \(wEnv :: LowerEnv m0 e0) cLo cHi ->
                          withJanusType @scanAcc @e0 $
                            withJanusType @elemA @e0 $
                              withJanusType @Int64 @e0 $ do
                                let wAcc = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral accOff))) :: e0 (Ptr scanAcc)
                                    wTot = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral totOff))) :: e0 (Ptr scanAcc)
                                    nE0 = fromIntegral nElems :: e0 Int64
                                    cSz0 = fromIntegral chunkSz :: e0 Int64
                                rangeM cLo cHi $ \c -> do
                                  let iLo = c * cSz0
                                      iHiRaw = iLo + cSz0
                                      iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                                  accRef <- emptyM dEnv >>= newRef
                                  rangeM iLo iHi $ \i -> do
                                    let wEnv0 = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                                    wEnv1 <- evalClusterBindings wEnv0 i preBs
                                    x <- evalExprE wEnv1 inE
                                    cur <- readRef accRef
                                    inj <- injectM dEnv x
                                    nxt <- combineM dEnv cur inj
                                    writeRef accRef nxt
                                    pokeElemOff wAcc nxt i
                                  fin <- readRef accRef
                                  pokeElemOff wTot fin c
                        runRef <- emptyM dEnv >>= newRef
                        rangeM 0 (fromIntegral actualChunks) $ \c -> do
                          tot <- peekElemOff blkTotPtr c
                          prev <- readRef runRef
                          pokeElemOff blkTotPtr prev c
                          nxt <- combineM dEnv prev tot
                          writeRef runRef nxt
                        withWorkerEnvRange "tensor_cscan_p3" 0 actualChunks $ \(wEnv :: LowerEnv m0 e0) cLo cHi ->
                          withJanusType @scanAcc @e0 $
                            withJanusType @elemA @e0 $
                              withJanusType @Int64 @e0 $ do
                                let wAcc = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral accOff))) :: e0 (Ptr scanAcc)
                                    wOff = fromVoidPtr (toVoidPtr (ptrAdd (leScratch wEnv) (fromIntegral totOff))) :: e0 (Ptr scanAcc)
                                    nE0 = fromIntegral nElems :: e0 Int64
                                    cSz0 = fromIntegral chunkSz :: e0 Int64
                                rangeM cLo cHi $ \c -> do
                                  let iLo = c * cSz0
                                      iHiRaw = iLo + cSz0
                                      iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                                  prefix <- peekElemOff wOff c
                                  rangeM iLo iHi $ \i -> do
                                    loc <- peekElemOff wAcc i
                                    combRef <- newRef loc
                                    whenM_ (c `gt` 0) $ do
                                      combVal <- combineM dEnv prefix loc
                                      writeRef combRef combVal
                                    comb <- readRef combRef
                                    fin <- finalizeM dEnv comb
                                    when isMan $
                                      writeDigestElemE @elemA wEnv dig fin i
                                    let wEnv1 =
                                          wEnv
                                            { leIxVars = IM.insert ixVar i (leIxVars wEnv),
                                              leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnv)
                                            }
                                    wEnv2 <- evalClusterBindings wEnv1 i postBs
                                    runPostUnpack wEnv2 i
              else withJanusType @scanAcc @e $
                withJanusType @elemA @e $ do
                  let unpackDigs = case mPostUnpack of
                        Nothing -> []
                        Just (_, _, uBs) -> [d | SomeClusterBinding d _ True _ _ _ <- uBs]
                      writtenDigs =
                        Set.fromList $
                          [dig | isMan]
                            <> [d | SomeClusterBinding d _ True _ _ _ <- preBs <> postBs]
                            <> unpackDigs
                      stepScanAt :: LowerEnv m e -> Ref m e scanAcc -> [SomeClusterBinding] -> RawExpr elemA -> [SomeClusterBinding] -> e Int64 -> m ()
                      stepScanAt envBase accRef pBs inpE poBs i = do
                        let env0 = envBase {leIxVars = IM.insert ixVar i (leIxVars envBase)}
                        env1 <- evalClusterBindings env0 i pBs
                        x <- evalExprE env1 inpE
                        cur <- readRef accRef
                        inj <- injectM dEnv x
                        nxt <- combineM dEnv cur inj
                        writeRef accRef nxt
                        nxtBound <- readRef accRef
                        fin <- finalizeM dEnv nxtBound
                        when isMan $
                          writeDigestElemE @elemA env1 dig fin i
                        let env2 = env1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env1)}
                        env3 <- evalClusterBindings env2 i poBs
                        runPostUnpack env3 i
                      testsZero =
                        nElems >= 2
                          && (bindingsTestIxZero ixVar preBs || exprTestsIxZero ixVar inE || bindingsTestIxZero ixVar postBs)
                  accRef <- emptyM dEnv >>= newRef
                  if testsZero
                    then do
                      let preBs0 = peelIxZeroBindings ixVar True preBs
                          inE0 = peelIxZeroExpr ixVar True inE
                          postBs0 = peelIxZeroBindings ixVar True postBs
                          preBs1Raw = peelIxZeroBindings ixVar False preBs
                          inE1Raw = peelIxZeroExpr ixVar False inE
                          postBs1 = peelIxZeroBindings ixVar False postBs
                          (hPre, preBs1) = hoistBindingsInvariantScalars writtenDigs ixVar (nElems - 1) preBs1Raw
                          (hIn, inE1) =
                            if null preBs1
                              then hoistExprInvariantScalars writtenDigs ixVar (nElems - 1) inE1Raw
                              else ([], inE1Raw)
                      stepScanAt env accRef preBs0 inE0 postBs0 0
                      envLoop0 <- evalHoistedLetsCPU hPre env
                      envLoop <- evalHoistedLetsCPU hIn envLoop0
                      rangeM 1 (fromIntegral nElems) $ \i ->
                        stepScanAt envLoop accRef preBs1 inE1 postBs1 i
                    else do
                      let (hPre, preBs') = hoistBindingsInvariantScalars writtenDigs ixVar nElems preBs
                          (hIn, inE') =
                            if null preBs'
                              then hoistExprInvariantScalars writtenDigs ixVar nElems inE
                              else ([], inE)
                      envLoop0 <- evalHoistedLetsCPU hPre env
                      envLoop <- evalHoistedLetsCPU hIn envLoop0
                      rangeM 0 (fromIntegral nElems) $ \i ->
                        stepScanAt envLoop accRef preBs' inE' postBs i
  ClusterScatter _ _ nSrc srcVar preBs scats -> do
    forM_ scats $ \(SomeScatterOp sDig cm _ nDst eB _ (_ :: RawExpr scA)) ->
      let physDst = digestPhysicalSize env sDig nDst
       in if physDst * eB >= 16384
            then dispatchRangeCPU cfg "tensor_cscat_init" physDst env $ \wEnv lo hi ->
              lowerFillZero @scA (leDimEnv wEnv) cm (lookupDigestPtr @scA sDig wEnv) lo hi
            else lowerFillZero @scA (leDimEnv env) cm (lookupDigestPtr @scA sDig env) 0 (fromIntegral physDst)
    if ccUseParallel cfg && nSrc >= ccParallelThreshold cfg
      then dispatchRangeCPU cfg "tensor_cscat" nSrc env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
        rangeM lo hi $ \j -> do
          let wEnv0 = wEnv {leIxVars = IM.insert srcVar j (leIxVars wEnv)}
          wEnv1 <- evalClusterBindings wEnv0 j preBs
          mapM_
            ( (\(SomeScatterOp sDig cm _ _ _ dstIx (valE :: RawExpr scA)) ->
                withJanusType @scA @e0 $ do
                  dstOrd <- evalIxE wEnv1 dstIx
                  val <- evalExprE wEnv1 valE
                  atomicUpdateDigestElemE @scA cm wEnv1 sDig dstOrd val
              ) :: SomeScatterOp -> m0 ()
            )
            scats
      else rangeM 0 (fromIntegral nSrc) $ \j -> do
        let env0 = env {leIxVars = IM.insert srcVar j (leIxVars env)}
        env1 <- evalClusterBindings env0 j preBs
        mapM_
          ( (\(SomeScatterOp sDig cm _ _ _ dstIx (valE :: RawExpr scA)) ->
              withJanusType @scA @e $ do
                dstOrd <- evalIxE env1 dstIx
                val <- evalExprE env1 valE
                serialUpdateDigestElemE @scA cm env1 sDig dstOrd val
            ) :: SomeScatterOp -> m ()
          )
          scats
  ClusterContract _ dig sVar isMan (SomeSemiring (pSR :: Proxy sr)) spec plannedTree _ _ ixVar prols postBs _ -> do
    let hg = fromContractSpec (leDimEnv env) spec
        tree = case mTreeOverride of
          Just t | dig == leRootDigest env -> t
          _ -> plannedTree
        extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
    if IM.null prols && null postBs
      then lowerContractTreeCPU simdDict cfg mClSched pSR hg spec tree extraBuf (Just dig) (lookupDigestPtr dig env) env
      else lowerContractClusterCPU simdDict cfg mClSched pSR hg spec tree prols dig sVar isMan ixVar postBs extraBuf env
  ClusterRunAccum _ dig cm _ nElems eB (AccumProgram (stms :: [AccumStmt accI accA])) -> do
    let physElems = digestPhysicalSize env dig nElems
    if physElems * eB >= 16384
      then dispatchRangeCPU cfg "tensor_cacc_init" physElems env $ \wEnv lo hi ->
        lowerFillZero @accA (leDimEnv wEnv) cm (lookupDigestPtr @accA dig wEnv) lo hi
      else lowerFillZero @accA (leDimEnv env) cm (lookupDigestPtr @accA dig env) 0 (fromIntegral physElems)
    lowerAccumStmtsClusterCPU @accI @accA cfg cm dig nElems env stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        directCand = if isMan then IM.singleton resId dig else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
    (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) extraBuf 0 env inits stms
    let needMan = isMan && not (IS.member resId aliasedOuts)
    when (needMan || not (null postBs)) $
      copyFrozenMTabWithPost @stA resId dig sVar needMan ixVar postBs env' nElems
  ClusterRunSTMulti _ callD call _ inits _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
    (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) extraBuf 0 env inits (smcStmts call)
    copySTMultiOutsCPU aliasedOuts callD (smcOuts call) env'
  ClusterKernelPrim _ callD call _ argProls _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
        align64 x = ((x + 63) `div` 64) * 64
        stageOuts ::
          forall os.
          Int ->
          Int ->
          HShapes os ->
          m (HViews e os, Int, m (), IM.IntMap (e (Ptr Word8)))
        stageOuts _ off HSNil = pure (HVNil, off, pure (), IM.empty)
        stageOuts !k off h@(HSCons {}) = stageOutsCons k off h
        stageOutsCons ::
          forall sh b rs.
          (TensorScalar b) =>
          Int ->
          Int ->
          HShapes ('(sh, b) ': rs) ->
          m (HViews e ('(sh, b) ': rs), Int, m (), IM.IntMap (e (Ptr Word8)))
        stageOutsCons !k off (HSCons sh rest) = do
          let d = kernelOutDigest callD k
          case digestLayoutInfo env d of
            Nothing -> do
              let outP = lookupDigestPtr @b d env
                  tv = mkTensorViewWithDims sh (leDimEnv env) outP
                  outRaw = withJanusType @b @e (fromVoidPtr (toVoidPtr outP) :: e (Ptr Word8))
              (vs, off', wbRest, outMap) <- stageOuts (k + 1) off rest
              pure (HVCons tv vs, off', wbRest, IM.insert k outRaw outMap)
            Just _ -> do
              let nEl = sixEvalSize (leDimEnv env) sh
                  elemBytes = sizeOf (undefined :: b)
                  tmpOut = withJanusType @b @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off))) :: e (Ptr b))
                  tv = mkTensorViewWithDims sh (leDimEnv env) tmpOut
                  outRaw = ptrAdd extraBuf (fromIntegral off)
                  wbThis :: m ()
                  wbThis =
                    withJanusType @b @e $
                      rangeM 0 (fromIntegral nEl) $ \i -> do
                        val <- peekElemOff tmpOut i
                        writeDigestElemE @b env d val i
              (vs, off', wbRest, outMap) <- stageOuts (k + 1) (off + align64 (nEl * elemBytes)) rest
              pure (HVCons tv vs, off', wbThis >> wbRest, IM.insert k outRaw outMap)
        stageArgs ::
          forall specs.
          Int ->
          Int ->
          IM.IntMap (e (Ptr Word8)) ->
          HNodeArgs specs ->
          m (HViews e specs, Int)
        stageArgs _ off _ HNNil = pure (HVNil, off)
        stageArgs !idx off outPtrMap (HNCons (argN :: RawNode sh b) rest) =
          case IM.lookup idx argProls of
            Just (SomeKernelArgPrologue pSh lv (pExpr :: RawExpr pA) targetOutIdx) ->
              case eqT @pA @b of
                Just Refl -> do
                  let nEl = sixEvalSize (leDimEnv env) pSh
                      targetRaw =
                        IM.findWithDefault
                          (error ("ClusterKernelPrim(CPU): missing target output " <> show targetOutIdx))
                          targetOutIdx
                          outPtrMap
                      targetPtr = withJanusType @b @e (fromVoidPtr (toVoidPtr targetRaw) :: e (Ptr b))
                  -- Evaluate virtual input prologue directly into target output buffer
                  -- (zero intermediate scratch allocation and zero redundant copy!)
                  () <-
                    case digestLayoutInfo env (kernelOutDigest callD targetOutIdx) of
                      Nothing ->
                        let outD = kernelOutDigest callD targetOutIdx
                         in dispatchRangeCPU cfg "tensor_kprim_init" nEl env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
                              withJanusType @b @e0 $
                                rangeHintM (LoopHint Nothing True 1) lo hi $ \i -> do
                                  v <- evalExprE (wEnv {leIxVars = IM.insert lv i (leIxVars wEnv)}) pExpr
                                  writeDigestElemE @b wEnv outD v i
                      Just _ ->
                        withJanusType @b @e $
                          rangeHintM (LoopHint Nothing True 1) 0 (fromIntegral nEl) $ \i -> do
                            v <- evalExprE (env {leIxVars = IM.insert lv i (leIxVars env)}) pExpr
                            pokeElemOff targetPtr v i
                  (vs, off') <- stageArgs (idx + 1) off outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) targetPtr) vs, off')
                Nothing -> error "ClusterKernelPrim(CPU): arg prologue scalar type mismatch"
            Nothing ->
              case nodeLayoutInfo env argN of
                Nothing -> do
                  (vs, off') <- stageArgs (idx + 1) off outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) (lookupNodePtr argN env)) vs, off')
                Just _ -> do
                  let nEl = sixEvalSize (leDimEnv env) (rawNodeShape argN)
                      elemBytes = sizeOf (undefined :: b)
                      tmpPtr = withJanusType @b @e (fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral off))) :: e (Ptr b))
                  () <- withJanusType @b @e $
                    rangeM 0 (fromIntegral nEl) $ \i -> do
                      val <- readNodeElemE env argN i
                      pokeElemOff tmpPtr val i
                  (vs, off') <- stageArgs (idx + 1) (off + align64 (nEl * elemBytes)) outPtrMap rest
                  pure (HVCons (mkTensorViewWithDims (rawNodeShape argN) (leDimEnv env) tmpPtr) vs, off')
    (hOutViews, offAfterOuts, writeBackOuts, outPtrMap) <- stageOuts 0 0 (kpOutShapes (kcSpec call))
    (hInViews, offAfterArgs) <- stageArgs 0 offAfterOuts outPtrMap (kcArgs call)
    let kernelScratch = ptrAdd extraBuf (fromIntegral offAfterArgs)
    invokeKernelCPU simdDict cfg kernelScratch call hInViews hOutViews
    writeBackOuts
  ClusterIterate _ dig steps ctxs st diag initN stepBody _ _ mPreCP mLoopCP _ ->
    let dEnv = leDimEnv env
        (mPrePlan, loopPlan) = case mLoopCP of
          Just lp -> (mPreCP, lp)
          Nothing ->
            let ilpCfg0 = case ccOptBackend cfg of
                  OptILP ic -> ic
                  OptClassic -> defaultCPUILPConfig
                cp0 = optimizeToClusterPlan ilpCfg0 (ccPlanConfig cfg) dEnv stepBody
                varIns = Set.fromList [iterStepInputName, iterStateInputName]
             in case splitClusterPlanInvariant varIns cp0 of
                  Just (preP, lpP, _) -> (Just preP, lpP)
                  Nothing -> (Nothing, cp0)
        runCPlan cp subScratch inMap rootOut =
          let allSl = Map.elems (cpSlots cp) <> concatMap Map.elems (IM.elems (cpStepSlots cp))
              interPk = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSl
              subExtraOff = ((interPk + 63) `div` 64) * 64
              sliceOuts =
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
                    leScalarNodes = Map.empty,
                    leSTRefs = IM.empty,
                    leSTMTabs = IM.empty
                  }
           in lowerClusterPlanCPU simdDict cfg Nothing subExtraOff cp subEnv
        extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
     in lowerIterateCPU
          steps
          ctxs
          st
          diag
          initN
          stepBody
          (lookupDigestPtr dig env)
          extraBuf
          env
          (fmap runCPlan mPrePlan)
          (runCPlan loopPlan)
  where
    initScanRef :: SomeSeqScanOp -> m (SomeScanRef m e)
    initScanRef = \case
      SomeSeqScan _ _ _ _ _ (initE :: RawExpr scA) _ _ _ _ ->
        withJanusType @scA @e $ do
          v0 <- evalExprE env initE
          SomeScanRef <$> newRef v0
      SomeSeqAssocScan _ _ _ _ _ mon (_ :: RawExpr scA) ->
        case lowerMonoidSpec mon of
          LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
            withJanusType @scanAcc @e $ do
              let dEnv = leDimEnv env
              r <- emptyM dEnv >>= newRef
              pure (SomeAssocRef (msDigest mon) (Proxy @scA) r (injectM dEnv) (combineM dEnv) (finalizeM dEnv))

    execSeqSteps :: e Int64 -> LowerEnv m e -> IM.IntMap (SomeScanRef m e) -> [(Int, SeqScanStep)] -> m (LowerEnv m e)
    execSeqSteps _ curEnv _ [] = pure curEnv
    execSeqSteps i curEnv refMap ((idx, st) : rest) = case st of
      SeqStepBind b -> do
        env' <- evalClusterBindings curEnv i [b]
        execSeqSteps i env' refMap rest
      SeqStepScan op -> do
        env' <- stepScans i curEnv [(op, refMap IM.! idx)]
        execSeqSteps i env' refMap rest

    stepScans :: e Int64 -> LowerEnv m e -> [(SomeSeqScanOp, SomeScanRef m e)] -> m (LowerEnv m e)
    stepScans _ curEnv [] = pure curEnv
    stepScans i curEnv ((op, ref) : rest) = case (op, ref) of
      (SomeSeqScan dig sVar isMan _ _ _ (inE :: RawExpr scA) cVar xVar stepE, SomeScanRef (r :: Ref m e b)) ->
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
              stepScans i (curEnv {leScalarVars = IM.insert sVar (SomeExp nxt) (leScalarVars curEnv)}) rest
          Nothing -> error "lowerClusterCPU: scan ref type mismatch"
      (SomeSeqAssocScan dig sVar isMan _ _ mon1 (inE :: RawExpr scA), SomeAssocRef dig2 (_ :: Proxy scB) (r :: Ref m e scanAcc) injectM combineM finalizeM) ->
        case (msDigest mon1 == dig2, eqT @scA @scB) of
          (True, Just Refl) ->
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
                stepScans i (curEnv {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars curEnv)}) rest
          _ -> error "lowerClusterCPU: assoc scan monoid/type mismatch"
      _ -> error "lowerClusterCPU: mismatched scan ref"

lowerAccumStmtsClusterCPU ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  CompileConfig ->
  MonoidSpec a ->
  Digest ->
  Int ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumStmtsClusterCPU cfg cm dig nElems env = mapM_ go
  where
    targetBytes = nElems * sizeOf (undefined :: a)
    go :: AccumStmt i a -> m ()
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          serialUpdateDigestElemE @a cm env dig ord val
      AccumParFor sh v body -> do
        let n = sixEvalSize (leDimEnv env) sh
        if IM.null (leIxVars env) && ccUseParallel cfg && n >= ccParallelThreshold cfg
          then
            if nElems > 0 && nElems <= 2048 && targetBytes <= 16384
              then dispatchRangeCPU cfg "tensor_cacc_priv" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
                withJanusType @a @e0 $
                  withStackBytes targetBytes $ \rawPriv -> do
                    let privPtr = fromVoidPtr (toVoidPtr rawPriv) :: e0 (Ptr a)
                    lowerFillZero @a (leDimEnv wEnv) cm privPtr 0 (fromIntegral nElems)
                    rangeM lo hi $ \j ->
                      lowerAccumSerial False cm privPtr (wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}) body
                    rangeM 0 (fromIntegral nElems) $ \k -> do
                      pv <- peekElemOff privPtr k
                      atomicUpdateDigestElemE @a cm wEnv dig k pv
              else dispatchRangeCPU cfg "tensor_cacc_par" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
                withJanusType @a @e0 $
                  rangeM lo hi $ \j ->
                    let wEnv' = wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}
                     in lowerAccumSerialDigest True cm dig wEnv' body
          else rangeM 0 (fromIntegral n) $ \j ->
            let env' = env {leIxVars = IM.insert v j (leIxVars env)}
             in lowerAccumSerialDigest False cm dig env' body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

copyFrozenMTabWithPost ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding] ->
  LowerEnv m e ->
  Int ->
  m ()
copyFrozenMTabWithPost resId dig sVar isMan ixVar postBs env nElems =
  withJanusType @a @e $
    case IM.lookup resId (leSTMTabs env) of
      Just (SomeMTabPtr _ (srcPtr :: e (Ptr b))) ->
        case eqT @a @b of
          Just Refl ->
            rangeM 0 (fromIntegral nElems) $ \i -> do
              v <- peekElemOff srcPtr i
              when isMan $ writeDigestElemE @a env dig v i
              let env1 =
                    env
                      { leIxVars = IM.insert ixVar i (leIxVars env),
                        leScalarVars = IM.insert sVar (SomeExp v) (leScalarVars env)
                      }
              _ <- evalClusterBindings env1 i postBs
              pure ()
          Nothing -> error "copyFrozenMTabWithPost: result MTab element type mismatch"
      Nothing -> error ("copyFrozenMTabWithPost: unknown frozen MTab id " <> show resId)

-- | Execute a 'ClusterContract' with optional fused leaf prologues and fused
-- same-shape output epilogue bindings!
lowerContractClusterCPU ::
  forall sr i a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  CPUSIMDDict m e ->
  CompileConfig ->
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
  e (Ptr Word8) ->
  LowerEnv m e ->
  m ()
lowerContractClusterCPU simdDict cfg mClSched pSR hg spec rootTree prols dig sVar isMan ixVar postBs extraBuf env = do
  _ <- go True 0 rootTree
  pure ()
  where
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    verts = hgVerts hg
    scratchPlan = planContractScratch hg rootTree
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
        Just (SomeLeafPrologue _ lv expr) ->
          evalExprE (wEnv {leIxVars = IM.insert lv idx (leIxVars wEnv)}) expr
        Nothing ->
          case IM.lookup eid opArr of
            Just (ContractOperand opN _) ->
              readNodeElemE wEnv opN idx
            Nothing -> error ("lowerContractClusterCPU: missing operand " <> show eid)

    -- Represent a child contraction result as either a materialized pointer
    -- (with optional physical TensorLayout) OR a zero-copy leaf ID!
    go :: Bool -> Int -> ContractionTree -> m (Either Int (e (Ptr a), Maybe (TensorLayout, [Int])), Int)
    go isRoot st0 (CLeaf eid survLs) =
      case IM.lookup eid opArr of
        Nothing -> error ("lowerContractClusterCPU: missing operand " <> show eid)
        Just (ContractOperand opNode rawLs) ->
          if not isRoot && rawLs == survLs
            then
              if IM.member eid prols
                then pure (Left eid, st0 + 1)
                else pure (Right (lookupNodePtr opNode env, nodeLayoutInfo env opNode), st0 + 1)
            else do
              let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                  dstPtr = slotPtr st0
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
              if isFastTrace
                then
                  let cAx = case contracted of (v0 : _) -> v0; [] -> 0
                      diagStride = IM.findWithDefault 1 cAx rawStrides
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
                         in lowerBLISTraceSIMDWithIO (ccUseParallel cfg) (ccParallelThreshold cfg) (cpuNumCores (ccHardwareProfile cfg)) totalC diagStride envArgs inSrc outSink srcP outP
                else withJanusType @a @e
                  ( rangeM 0 (fromIntegral nOut) $ \outIdx -> do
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
                  )
              pure (Right (dstPtr, Nothing), st0 + 1)
    go isRoot st0 (CBinary meta lTree rTree) = do
      (lhsSrc, st1) <- go False st0 lTree
      (rhsSrc, st2) <- go False st1 rTree
      let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
          dstPtr = slotPtr st2
          hasK = not (null (bsK meta))
          mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
          nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
          kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
          canBlis = ccEnableTiling cfg && hasK && (kDim >= 4 || (mDim >= 2 && nDim >= 2 && kDim >= 2 && (isJust (eqT @a @(Complex Float)) || isJust (eqT @a @(Complex Double)))))
          stepSched = lookupStepCPUSchedule st2 mClSched
          dummyPtr = withJanusType @a @e (fromVoidPtr (toVoidPtr (leScratch env)) :: e (Ptr a))
          runBlisIO ::
            forall envTs.
            LocalArgs e envTs ->
            BLISInput envTs a ->
            BLISInput envTs a ->
            BLISOutput envTs a ->
            e (Ptr a) ->
            e (Ptr a) ->
            e (Ptr a) ->
            m ()
          runBlisIO envArgs inA inB outC lP rP oP =
            case (ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, simdDict) of
              (True, HasCPUSIMD _) ->
                lowerBLISContractSIMDWithIO @sr @a
                  (ccUseParallel cfg)
                  (ccParallelThreshold cfg)
                  (cpuNumCores (ccHardwareProfile cfg))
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
              _ ->
                lowerBLISContractGenericWithIO @sr @a (ccUseParallel cfg) (ccParallelThreshold cfg) stepSched pSR verts meta envArgs inA inB outC lP rP oP
          runWithEnv ::
            forall m0 e0.
            (CmdParWorker m0 e0) =>
            LowerEnv m0 e0 ->
            (e0 Int64 -> m0 (e0 a)) ->
            (e0 Int64 -> m0 (e0 a)) ->
            (e0 Int64 -> e0 a -> m0 ()) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runWithEnv _ rdL rdR wrO lo hi =
            lowerBinaryContractWithFns @sr @a pSR verts meta rdL rdR wrO lo hi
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
             in runBlisIO envArgs inA inB outC lP rP oP
        else
          if isRoot
            then
              case (lhsSrc, rhsSrc) of
                (Left lEid, Left rEid)
                  | ccUseParallel cfg && nOut >= ccParallelThreshold cfg ->
                      dispatchRangeCPU cfg "tensor_ccontract" nOut env $ \wEnv lo hi ->
                        runWithEnv wEnv (evalLeafAt wEnv lEid) (evalLeafAt wEnv rEid) (writeRootOut wEnv) lo hi
                _ ->
                  let rdL = case lhsSrc of
                        Left eid -> evalLeafAt env eid
                        Right (p, mLay) -> readPtrWithLayout mLay p
                      rdR = case rhsSrc of
                        Left eid -> evalLeafAt env eid
                        Right (p, mLay) -> readPtrWithLayout mLay p
                   in runWithEnv env rdL rdR (writeRootOut env) 0 (fromIntegral nOut)
            else
              let rdL = case lhsSrc of
                    Left eid -> evalLeafAt env eid
                    Right (p, mLay) -> readPtrWithLayout mLay p
                  rdR = case rhsSrc of
                    Left eid -> evalLeafAt env eid
                    Right (p, mLay) -> readPtrWithLayout mLay p
                  wrO outIdx val = withJanusType @a @e (pokeElemOff dstPtr val outIdx)
               in runWithEnv env rdL rdR wrO 0 (fromIntegral nOut)
      pure (Right (dstPtr, Nothing), st2 + 1)

--------------------------------------------------------------------------------
-- 7. Top-Level Direct In-Janus Lowering & Convenience Runners
--------------------------------------------------------------------------------

-- | Pre-fused, pre-scheduled (or ILP-planned) CPU lowering plan for a
-- 'RawNode'. Built once outside iterative loops ('compileTensor') so repeated
-- invocations on 'BackendIO' or C avoid rebuilding\/re-fusing\/re-planning IR.
data PreparedNode (i :: IxKind) (a :: K.Type)
  = PreparedClassic !ScheduledPlan !Int
  | PreparedILP !ClusterPlan !Int

-- | Peak scratchpad size in bytes required by a 'PreparedNode'.
preparedScratchBytes :: PreparedNode i a -> Int
preparedScratchBytes (PreparedClassic plan _) = spScratchBytes plan
preparedScratchBytes (PreparedILP cplan _) = cpScratchBytes cplan

-- | Partition a 'PreparedNode' into @(preLoopPrep, loopBodyPrep)@ for outer
-- loop-invariant code motion across iterative step loops.
splitPreparedNodeInvariant ::
  Set.Set Text.Text ->
  PreparedNode i a ->
  Maybe (PreparedNode i a, PreparedNode i a)
splitPreparedNodeInvariant varIns = \case
  PreparedClassic plan _ ->
    case splitScheduledPlanInvariant varIns plan of
      Nothing -> Nothing
      Just (preP, loopP, _) ->
        let extraOf p =
              let pk = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots p))
               in ((pk + 63) `div` 64) * 64
         in Just (PreparedClassic preP (extraOf preP), PreparedClassic loopP (extraOf loopP))
  PreparedILP cplan _ ->
    case splitClusterPlanInvariant varIns cplan of
      Nothing -> Nothing
      Just (preP, loopP, _) ->
        let extraOf p =
              let pk = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (cpSlots p))
               in ((pk + 63) `div` 64) * 64
         in Just (PreparedILP preP (extraOf preP), PreparedILP loopP (extraOf loopP))

-- | Fuse and schedule (or ILP-plan) a 'RawNode' once for a fixed
-- @(CompileConfig, DimEnv)@.
prepareNodeCPU ::
  (TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  RawNode i a ->
  PreparedNode i a
prepareNodeCPU cfg dEnv rawRoot =
  case ccOptBackend cfg of
    OptClassic ->
      let !fused = fuseNode (ccFuseConfig cfg) rawRoot
          !plan = adjustPlanForCPUScanScratch (scheduleNode (ccPlanConfig cfg) dEnv fused)
          !interPeak =
            foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
          !extraBaseOff = ((interPeak + 63) `div` 64) * 64
       in PreparedClassic plan extraBaseOff
    OptILP ilpCfg ->
      let ilpCfg' =
            ilpCfg
              { ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
                ilpPrecisionPolicy = ccPrecisionPolicy cfg,
                ilpUseParallel = ccUseParallel cfg
              }
          !cplan = optimizeToClusterPlan ilpCfg' (ccPlanConfig cfg) dEnv rawRoot
          !allSlots = Map.elems (cpSlots cplan) <> concatMap Map.elems (IM.elems (cpStepSlots cplan))
          !interPeak =
            foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
          !extraBaseOff = ((interPeak + 63) `div` 64) * 64
       in PreparedILP cplan extraBaseOff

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
lowerPreparedNodeCPUWithSIMD simdDict cfg mTreeOverride dEnv inputs mCallerScratch prep outView =
  let rawInputs =
        Map.map
          (\(SomeTensorView (tv :: TensorView e s b)) -> withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv))))
          inputs
      rootOutPtr = withJanusType @a @e (fromVoidPtr (toVoidPtr (tvPtr outView)))
   in case prep of
        PreparedClassic plan extraBaseOff ->
          withScratchPlan (ccScratchPolicy cfg) plan mCallerScratch $ \scratchPtr -> do
            let env =
                  LowerEnv
                    { leDimEnv = dEnv,
                      leInputs = rawInputs,
                      leScratch = scratchPtr,
                      leSlots = spSlots plan,
                      leAliases = Map.empty,
                      leRootDigest = spRootDigest plan,
                      leRootOut = rootOutPtr,
                      leExtraOuts = Map.empty,
                      leLayouts = Map.empty,
                      leLayoutDims = Map.empty,
                      leIxVars = IM.empty,
                      leScalarVars = IM.empty,
                      leScalarNodes = Map.empty,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
            forM_ (spStages plan) $ \stg ->
              let ov = if stDigest stg == spRootDigest plan then mTreeOverride else Nothing
               in lowerStageCPU simdDict cfg ov extraBaseOff env stg
        PreparedILP cplan extraBaseOff ->
          withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) mCallerScratch $ \scratchPtr -> do
            let sliceOutMap =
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
                      leScalarNodes = Map.empty,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
            lowerClusterPlanCPU simdDict cfg mTreeOverride extraBaseOff cplan env

-- | Helper packing a list of byte pointers into a 'LocalArgs' tuple for
-- 'emitLocalFunArgsM_' static C helper outlining.
withOutlinePtrs ::
  forall e r.
  (ExpJanus e) =>
  [e (Ptr Word8)] ->
  ( forall ts.
    LocalArgs e ts ->
    (forall e0. LocalArgs e0 ts -> [e0 (Ptr Word8)]) ->
    r
  ) ->
  r
withOutlinePtrs [] k = k LANil (const [])
withOutlinePtrs (p : rest) k =
  withJanusType @(Ptr Word8) @e $
    withOutlinePtrs rest $ \rArgs unpackRest ->
      k (LACons p rArgs) (\(LACons p0 r0) -> p0 : unpackRest r0)

-- | Extract output digests of a multi-output 'STOutSpecs'.
stMultiOutDigestsList :: Digest -> STOutSpecs outs -> [Digest]
stMultiOutDigestsList callD = go 0
  where
    go :: forall os. Int -> STOutSpecs os -> [Digest]
    go _ STONil = []
    go !k (STOCons _ _ rest) = stMultiOutDigest callD k : go (k + 1) rest

-- | Fingerprint tag for 'STOutSpecs' (mtab ID, shape size, and element type per output).
stMultiOutSpecsTag :: DimEnv -> STOutSpecs outs -> String
stMultiOutSpecsTag dEnv = go
  where
    elemProxy :: forall j a r. STOutSpecs ('(j, a) ': r) -> Proxy a
    elemProxy _ = Proxy
    go :: forall os. STOutSpecs os -> String
    go STONil = ""
    go s@(STOCons sh tid rest) =
      show tid <> ":" <> show sh <> ":" <> show (sixEvalSize dEnv sh) <> ":" <> show (typeRep (elemProxy s)) <> "," <> go rest

-- | Structural fingerprint and external buffer capture for outlining repeated
-- monomorphic 'ClusterRunST' \/ 'ClusterRunSTMulti' helpers (e.g. repeated
-- Cholesky\/LU\/TRSM calls across unrolled optimization steps) into a single
-- @static@ C helper function via 'emitLocalFunArgsM_'.
analyzeSTOutline ::
  forall m e.
  (CmdJanus m e) =>
  CompileConfig ->
  LowerEnv m e ->
  [Digest] -> -- output digests
  STMTabPlan ->
  [STStmt] ->
  String -> -- type/header tag
  Maybe (String, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)])
analyzeSTOutline cfg env outDigs stPlan stms hdrTag
  | estSTStmtsWork (leDimEnv env) stms < 48 = Nothing
  | any (isJust . digestLayoutInfo env) outDigs = Nothing
  | not (all canResolveOutDig outDigs) = Nothing
  | otherwise =
      let resolveD d = resolveEnvAlias (leAliases env) d
          outMap = Map.fromList [(resolveD d, idx) | (idx, d) <- zip [0 :: Int ..] outDigs]
          tryResolveNode :: forall j b. (TensorScalar b) => RawNode j b -> Maybe (Digest, e (Ptr Word8))
          tryResolveNode nd
            | isJust (nodeLayoutInfo env nd) = Nothing
            | otherwise = case nd of
                NInput d nm _ ->
                  case Map.lookup nm (leInputs env) of
                    Just p -> Just (d, p)
                    Nothing -> Nothing
                NAnnotate d _ inner
                  | Map.member d (leAliases env) -> tryResolveNode inner
                NReindex d (MorphIso iso) inner
                  | isOrdinalIdentityIso iso && Map.member d (leAliases env) -> tryResolveNode inner
                _ ->
                  let r = resolveD (rawNodeDigest nd)
                   in if r == resolveD (leRootDigest env)
                        then Just (r, leRootOut env)
                        else case Map.lookup r (leExtraOuts env) of
                          Just ep -> Just (r, ep)
                          Nothing -> case Map.lookup r (leSlots env) of
                            Just slot -> Just (r, ptrAdd (leScratch env) (fromIntegral (bsOffsetBytes slot)))
                            Nothing -> Nothing
          isWrapperNode :: forall j b. RawNode j b -> Bool
          isWrapperNode = \case
            NAnnotate {} -> True
            NReindex {} -> True
            _ -> False
          goNode ::
            forall j b.
            (TensorScalar b) =>
            Bool ->
            RawNode j b ->
            State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goNode allowConstFill nd
            | allowConstFill, isJust (constFillOfNode nd) =
                pure ("CF:" <> show (rawNodeDigest nd))
            | otherwise =
                case tryResolveNode nd of
                  Nothing -> do
                    modify' (\(m, ps, db, ib, al, _) -> (m, ps, db, ib, al, False))
                    pure "BAD"
                  Just (canonD, p) -> do
                    let origD = rawNodeDigest nd
                        mNm = case nd of NInput _ nm _ -> Just nm; _ -> Nothing
                    case Map.lookup canonD outMap of
                      Just oIdx -> do
                        let oDig = outDigs !! oIdx
                            addAl al = if not (isWrapperNode nd) && origD /= oDig then (origD, oDig) : al else al
                        modify' $ \(m, ps, db, ib, al, ok) ->
                          let ib' = maybe ib (\nm -> (nm, Left oIdx) : ib) mNm
                           in (m, ps, (origD, Left oIdx) : db, ib', addAl al, ok)
                        pure ("OUT:" <> show oIdx)
                      Nothing -> do
                        (extM, curPs, db, ib, al, ok) <- gets id
                        case Map.lookup canonD extM of
                          Just slot -> do
                            let ib' = maybe ib (\nm -> (nm, Right slot) : ib) mNm
                            modify' (\_ -> (extM, curPs, (origD, Right slot) : db, ib', al, ok))
                            pure ("EXT:" <> show slot)
                          Nothing -> do
                            let slot = Map.size extM
                                ib' = maybe ib (\nm -> (nm, Right slot) : ib) mNm
                            modify' (\_ -> (Map.insert canonD slot extM, curPs <> [p], (origD, Right slot) : db, ib', al, ok))
                            pure ("EXT:" <> show slot)
          exprHasIdx :: forall c. RawExpr c -> Bool
          exprHasIdx = \case
            EIndex {} -> True
            EOrd _ ix -> ixHasIdx ix
            EUnOp _ _ x -> exprHasIdx x
            EBinOp _ _ x y -> exprHasIdx x || exprHasIdx y
            ECmp _ _ x y -> exprHasIdx x || exprHasIdx y
            ESelect _ c t f -> exprHasIdx c || exprHasIdx t || exprHasIdx f
            EIf _ c t f -> exprHasIdx c || exprHasIdx t || exprHasIdx f
            ELet _ _ r b -> exprHasIdx r || exprHasIdx b
            ECast _ x -> exprHasIdx x
            ERealPart _ x -> exprHasIdx x
            EImagPart _ x -> exprHasIdx x
            EMkComplex _ r i -> exprHasIdx r || exprHasIdx i
            EReduce _ _ _ _ b -> exprHasIdx b
            EScalarPrim _ _ args -> hHasIdx args
            EAnnotate _ _ x -> exprHasIdx x
            EReadMTab _ _ _ ix -> ixHasIdx ix
            ERunSTScalar _ (STProgram ss r) -> any stHasIdx ss || exprHasIdx r
            EGuardedAffine _ _ ix _ b -> ixHasIdx ix || exprHasIdx b
            _ -> False
          ixHasIdx :: forall k. IxExpr k -> Bool
          ixHasIdx = \case
            RIxPair a b -> ixHasIdx a || ixHasIdx b
            RIxFst p -> ixHasIdx p
            RIxSnd p -> ixHasIdx p
            RIxInL _ a -> ixHasIdx a
            RIxInR _ b -> ixHasIdx b
            RIxTag _ a -> ixHasIdx a
            RIxUntag a -> ixHasIdx a
            RIxApplyIso _ a -> ixHasIdx a
            RIxApplyPrism _ a -> ixHasIdx a
            RIxFromOrd _ e -> exprHasIdx e
            _ -> False
          hHasIdx :: forall ts. HExprArgs ts -> Bool
          hHasIdx HANil = False
          hHasIdx (HACons e r) = exprHasIdx e || hHasIdx r
          slHasIdx :: forall c. STMTabSlice c -> Bool
          slHasIdx s = any exprHasIdx [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
          stHasIdx = \case
            STNewRef _ e -> exprHasIdx e
            STWriteRef _ e -> exprHasIdx e
            STNewMTab {} -> True
            STWriteMTab _ _ ix e -> ixHasIdx ix || exprHasIdx e
            STFor _ _ ss -> any stHasIdx ss
            STParFor _ _ ss -> any stHasIdx ss
            STWhile c ss -> exprHasIdx c || any stHasIdx ss
            STWhen c ss -> exprHasIdx c || any stHasIdx ss
            STReduce _ _ _ e _ -> exprHasIdx e
            STContractUpdate _ _ a b c _ -> slHasIdx a || slHasIdx b || slHasIdx c
          failOutline :: State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          failOutline = do
            modify' (\(m, ps, db, ib, al, _) -> (m, ps, db, ib, al, False))
            pure "BAD"
          goIx :: forall k. IxExpr k -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goIx ix
            | not (ixHasIdx ix) = pure ("IX:" <> show (rawExprDigest (mkOrd ix)))
            | otherwise = case ix of
                RIxPair a b -> (\x y -> "P(" <> x <> "," <> y <> ")") <$> goIx a <*> goIx b
                RIxFst p -> (\x -> "F(" <> x <> ")") <$> goIx p
                RIxSnd p -> (\x -> "S(" <> x <> ")") <$> goIx p
                RIxInL _ a -> (\x -> "L(" <> x <> ")") <$> goIx a
                RIxInR _ b -> (\x -> "R(" <> x <> ")") <$> goIx b
                RIxTag _ a -> (\x -> "T(" <> x <> ")") <$> goIx a
                RIxUntag a -> (\x -> "U(" <> x <> ")") <$> goIx a
                RIxApplyIso {} -> failOutline
                RIxApplyPrism {} -> failOutline
                RIxFromOrd s e -> (\x -> "O(" <> show (sixEvalSize (leDimEnv env) s) <> "," <> x <> ")") <$> goExpr e
                _ -> pure ("IX:" <> show (rawExprDigest (mkOrd ix)))
          goH :: forall ts. HExprArgs ts -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goH HANil = pure ""
          goH (HACons e r) = (\x y -> x <> ";" <> y) <$> goExpr e <*> goH r
          unOpStr :: forall c. ScalarUnOp c -> String
          unOpStr = \case
            UNeg -> "neg"; UAbs -> "abs"; USignum -> "sgn"; URecip -> "rcp"
            UExp -> "exp"; ULog -> "log"; USqrt -> "sqrt"; USin -> "sin"
            UCos -> "cos"; UTan -> "tan"; UAsin -> "asin"; UAcos -> "acos"
            UAtan -> "atan"; USinh -> "sinh"; UCosh -> "cosh"; UTanh -> "tanh"
            UAsinh -> "asinh"; UAcosh -> "acosh"; UAtanh -> "atanh"
            ULGamma -> "lgam"; UDigamma -> "dgam"; UTrigamma -> "tgam"
            UErf -> "erf"; UErfc -> "erfc"; UErfInv -> "erfi"
            ULog1p -> "l1p"; UExpm1 -> "em1"; URsqrt -> "rsq"
            UFloor -> "flr"; UCeil -> "cl"; UTrunc -> "trn"; URound -> "rnd"
            UConj -> "cnj"; UNot -> "not"
          binOpStr :: forall c. ScalarBinOp c -> String
          binOpStr = \case
            BAdd -> "+"; BSub -> "-"; BMul -> "*"; BDiv -> "/"
            BPow -> "^"; BFMod -> "fm"; BQuot -> "q"; BRem -> "r"
            BAnd -> "&"; BOr -> "|"
          goExpr :: forall c. RawExpr c -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goExpr ex
            | not (exprHasIdx ex) = pure ("E:" <> show (rawExprDigest ex))
            | otherwise = case ex of
                EIndex _ nd ix -> (\n s -> "Idx(" <> n <> "," <> s <> ")") <$> goNode False nd <*> goIx ix
                EOrd _ ix -> (\s -> "Ord(" <> s <> ")") <$> goIx ix
                EUnOp _ op x -> (\s -> "U(" <> unOpStr op <> "," <> s <> ")") <$> goExpr x
                EBinOp _ op x y -> (\a b -> "B(" <> binOpStr op <> "," <> a <> "," <> b <> ")") <$> goExpr x <*> goExpr y
                ECmp _ op x y -> (\a b -> "C(" <> show op <> "," <> a <> "," <> b <> ")") <$> goExpr x <*> goExpr y
                ESelect _ c t f -> (\a b d -> "Sel(" <> a <> "," <> b <> "," <> d <> ")") <$> goExpr c <*> goExpr t <*> goExpr f
                EIf _ c t f -> (\a b d -> "If(" <> a <> "," <> b <> "," <> d <> ")") <$> goExpr c <*> goExpr t <*> goExpr f
                ELet _ v r b -> (\a d -> "Let(" <> show v <> "," <> a <> "," <> d <> ")") <$> goExpr r <*> goExpr b
                ECast _ (x :: RawExpr src) -> (\a -> "Cast(" <> show (typeRep (Proxy @src)) <> "->" <> show (typeRep (Proxy @c)) <> "," <> a <> ")") <$> goExpr x
                ERealPart _ x -> (\a -> "Re(" <> a <> ")") <$> goExpr x
                EImagPart _ x -> (\a -> "Im(" <> a <> ")") <$> goExpr x
                EMkComplex _ r i -> (\a b -> "MkC(" <> a <> "," <> b <> ")") <$> goExpr r <*> goExpr i
                EReduce _ mon sh v b -> (\a -> "Red(" <> show (msFastKind mon, msDigest mon) <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show v <> "," <> a <> ")") <$> goExpr b
                EScalarPrim _ sp args -> (\a -> "SP(" <> show (spName sp) <> "," <> a <> ")") <$> goH args
                EAnnotate _ _ x -> goExpr x
                EReadMTab _ tid sh ix -> (\a -> "RM(" <> show tid <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> a <> ")") <$> goIx ix
                ERunSTScalar _ (STProgram ss r) -> (\a b -> "RST(" <> a <> "," <> b <> ")") <$> (intercalate ";" <$> mapM (goST False) ss) <*> goExpr r
                EGuardedAffine {} -> failOutline
                _ -> pure ("E:" <> show (rawExprDigest ex))
          goSl :: forall c. STMTabSlice c -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goSl s =
            (\r c nr nc ld -> "Sl(" <> show (smsTabId s) <> "," <> show (smsOp s) <> "," <> intercalate "," [r, c, nr, nc, ld] <> ")")
              <$> goExpr (smsRowOff s)
              <*> goExpr (smsColOff s)
              <*> goExpr (smsRows s)
              <*> goExpr (smsCols s)
              <*> goExpr (smsRowStride s)
          goST :: Bool -> STStmt -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool) String
          goST isTop = \case
            STNewRef r e -> (\s -> "NR(" <> show r <> "," <> s <> ")") <$> goExpr e
            STWriteRef r e -> (\s -> "WR(" <> show r <> "," <> s <> ")") <$> goExpr e
            STNewMTab tid sh nd ->
              let isRO = isTop && IS.member tid (stmpReadOnlyIds stPlan)
                  isSkip = isTop && IS.member tid (stmpSkipInitIds stPlan) && not isRO
                  allowCF = isTop && not isRO
                  ndM = if isSkip then pure "SKIP" else goNode allowCF nd
               in (\s -> "NM(" <> show tid <> "," <> show sh <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> s <> ")") <$> ndM
            STWriteMTab tid sh ix e -> (\a b -> "WM(" <> show tid <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> a <> "," <> b <> ")") <$> goIx ix <*> goExpr e
            STFor sh v ss -> (\s -> "F(" <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show v <> "," <> intercalate ";" s <> ")") <$> mapM (goST False) ss
            STParFor sh v ss -> (\s -> "PF(" <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show v <> "," <> intercalate ";" s <> ")") <$> mapM (goST False) ss
            STWhile c ss -> (\a b -> "W(" <> a <> "," <> intercalate ";" b <> ")") <$> goExpr c <*> mapM (goST False) ss
            STWhen c ss -> (\a b -> "Wh(" <> a <> "," <> intercalate ";" b <> ")") <$> goExpr c <*> mapM (goST False) ss
            STReduce mon sh v e r -> (\a -> "SR(" <> show (msFastKind mon, msDigest mon) <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show v <> "," <> show r <> "," <> a <> ")") <$> goExpr e
            STContractUpdate _ mode a b c tri ->
              (\sa sb sc -> "CU(" <> show mode <> "," <> show tri <> "," <> intercalate "," [sa, sb, sc] <> ")")
                <$> goSl a
                <*> goSl b
                <*> goSl c
          (stStrs, (_, extPs, digBinds, inpBinds, sameAl, okAll)) = runState (mapM (goST True) stms) (Map.empty, [], [], [], [], True)
          planTag =
            show (IM.keys (stmpDirectOutIds stPlan))
              <> "|"
              <> show (IS.toAscList (stmpReadOnlyIds stPlan))
              <> "|"
              <> show (IS.toAscList (stmpSkipInitIds stPlan))
              <> "|"
              <> show (ccUseParallel cfg, ccEnableSIMD cfg, ccPrecisionPolicy cfg, cpuNumCores (ccHardwareProfile cfg), cpuSimdBytes (ccHardwareProfile cfg))
          fullPayload = hdrTag <> "|" <> planTag <> "|" <> intercalate ";" stStrs
          hashHex = take 16 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack fullPayload))))
       in if okAll then Just (hashHex, extPs, digBinds, inpBinds, sameAl) else Nothing
  where
    canResolveOutDig d =
      let r = resolveEnvAlias (leAliases env) d
       in r == resolveEnvAlias (leAliases env) (leRootDigest env)
            || Map.member r (leExtraOuts env)
            || Map.member r (leSlots env)

-- | Lower every cluster in a 'ClusterPlan', automatically outlining repeated
-- monomorphic 'ClusterRunST' \/ 'ClusterRunSTMulti' helpers (@count >= 2@)
-- into shared @static@ C helper functions via 'emitLocalFunArgsM_'.
lowerClusterPlanCPU ::
  forall m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  Maybe ContractionTree ->
  Int ->
  ClusterPlan ->
  LowerEnv m e ->
  m ()
lowerClusterPlanCPU simdDict cfg mTreeOverride extraBaseOff cplan env = do
  let cls = zip [0 :: Int ..] (cpClusters cplan)
      stepEnvOf stepIdx = env {leSlots = IM.findWithDefault (cpSlots cplan) stepIdx (cpStepSlots cplan)}
      -- Pre-analyze repeated ClusterRunST / ClusterRunSTMulti fingerprints
      clusterKey (stepIdx, cl) =
        let sEnv = stepEnvOf stepIdx
         in case cl of
              ClusterRunST _ (_ :: Proxy stA) dig _ True sh nElems _ (STProgram stms resId) inits _ [] _
                | IM.null inits ->
                    let stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
                        hdr = "ST1|" <> show (typeRep (Proxy @stA)) <> "|" <> show sh <> "|" <> show nElems <> "|" <> show resId
                     in fmap (\(h, _, _, _, _) -> h) (analyzeSTOutline cfg sEnv [dig] stPlan stms hdr)
              ClusterRunSTMulti _ callD call _ inits _
                | IM.null inits ->
                    let outDs = stMultiOutDigestsList callD (smcOuts call)
                        stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
                        hdr = "STM|" <> show (length outDs) <> "|" <> stMultiOutSpecsTag (leDimEnv sEnv) (smcOuts call)
                     in fmap (\(h, _, _, _, _) -> h) (analyzeSTOutline cfg sEnv outDs stPlan (smcStmts call) hdr)
              _ -> Nothing
      keyCounts :: Map.Map String Int
      keyCounts =
        foldl'
          (\m item -> case clusterKey item of Just k -> Map.insertWith (+) k 1 m; Nothing -> m)
          Map.empty
          cls
  forM_ cls $ \(stepIdx, cl) -> do
    let stepEnv = stepEnvOf stepIdx
        stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets cplan)
        clSched = case ccScheduleOverride cfg of
          Just ov -> Just ov
          Nothing -> IM.lookup (clusterId cl) (cpSchedules cplan)
        runDefault = lowerClusterCPU simdDict cfg clSched mTreeOverride stepExtraOff stepEnv cl
    case cl of
      ClusterRunST _ (_ :: Proxy stA) dig _ True sh nElems _ (STProgram stms resId) inits _ [] _
        | IM.null inits,
          let stPlan = analyzeSTMTabPlan stms (IM.singleton resId dig)
              hdr = "ST1|" <> show (typeRep (Proxy @stA)) <> "|" <> show sh <> "|" <> show nElems <> "|" <> show resId,
          Just (h, extPs, digBinds, inpBinds, sameAl) <- analyzeSTOutline cfg stepEnv [dig] stPlan stms hdr,
          Map.findWithDefault 0 h keyCounts >= 2 -> do
            let outPtrByte = withJanusType @stA @e (fromVoidPtr (toVoidPtr (lookupDigestPtr @stA dig stepEnv)) :: e (Ptr Word8))
                extraBuf = ptrAdd (leScratch stepEnv) (fromIntegral stepExtraOff)
                allPtrs = outPtrByte : extraBuf : extPs
            withOutlinePtrs allPtrs $ \pArgs unpackPtrs ->
              emitLocalFunArgsM_ ("tensor_st_fn_" <> h)
                ( \_ fArgs ->
                    case unpackPtrs fArgs of
                      (wOut : wExtra : wExts) -> do
                        let pickW (Left _) = wOut
                            pickW (Right i) = wExts !! i
                            hInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds]
                            hExtras =
                              Map.fromList
                                ( (dig, wOut)
                                    : [(origD, pickW tgt) | (origD, tgt) <- digBinds]
                                )
                            hEnv =
                              LowerEnv
                                { leDimEnv = leDimEnv stepEnv,
                                  leInputs = hInputs,
                                  leScratch = wExtra,
                                  leSlots = Map.empty,
                                  leAliases = Map.fromList sameAl,
                                  leRootDigest = dig,
                                  leRootOut = wOut,
                                  leExtraOuts = hExtras,
                                  leLayouts = Map.empty,
                                  leLayoutDims = Map.empty,
                                  leIxVars = IM.empty,
                                  leScalarVars = IM.empty,
                                  leScalarNodes = Map.empty,
                                  leSTRefs = IM.empty,
                                  leSTMTabs = IM.empty
                                }
                        (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) wExtra 0 hEnv IM.empty stms
                        unless (IS.member resId aliasedOuts) $
                          copyFrozenMTabWithPost @stA resId dig 0 True 0 [] env' nElems
                      _ -> error "lowerClusterPlanCPU: ClusterRunST outline arg mismatch"
                )
                pArgs
      ClusterRunSTMulti _ callD call _ inits _
        | IM.null inits,
          let outDs = stMultiOutDigestsList callD (smcOuts call)
              stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
              hdr = "STM|" <> show (length outDs) <> "|" <> stMultiOutSpecsTag (leDimEnv stepEnv) (smcOuts call),
          Just (h, extPs, digBinds, inpBinds, sameAl) <- analyzeSTOutline cfg stepEnv outDs stPlan (smcStmts call) hdr,
          Map.findWithDefault 0 h keyCounts >= 2 -> do
            let lookupOutBytes :: forall os. Int -> STOutSpecs os -> [e (Ptr Word8)]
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
                              Nothing -> error "lowerClusterPlanCPU: missing ClusterRunSTMulti output buffer"
                   in p : lookupOutBytes (k + 1) rest
                outPtrs = lookupOutBytes 0 (smcOuts call)
                extraBuf = ptrAdd (leScratch stepEnv) (fromIntegral stepExtraOff)
                nOuts = length outDs
                allPtrs = outPtrs <> (extraBuf : extPs)
            withOutlinePtrs allPtrs $ \pArgs unpackPtrs ->
              emitLocalFunArgsM_ ("tensor_stm_fn_" <> h)
                ( \_ fArgs ->
                    let ws = unpackPtrs fArgs
                        (wOuts, restW) = splitAt nOuts ws
                     in case restW of
                          (wExtra : wExts) -> do
                            let pickW (Left i) = wOuts !! i
                                pickW (Right i) = wExts !! i
                                hInputs = Map.fromList [(nm, pickW tgt) | (nm, tgt) <- inpBinds]
                                hExtras =
                                  Map.fromList
                                    ( zip outDs wOuts
                                        <> [(origD, pickW tgt) | (origD, tgt) <- digBinds]
                                    )
                                (rDig, rOut) = case zip outDs wOuts of
                                  (p : _) -> p
                                  [] -> (callD, wExtra)
                                hEnv =
                                  LowerEnv
                                    { leDimEnv = leDimEnv stepEnv,
                                      leInputs = hInputs,
                                      leScratch = wExtra,
                                      leSlots = Map.empty,
                                      leAliases = Map.fromList sameAl,
                                      leRootDigest = rDig,
                                      leRootOut = rOut,
                                      leExtraOuts = hExtras,
                                      leLayouts = Map.empty,
                                      leLayoutDims = Map.empty,
                                      leIxVars = IM.empty,
                                      leScalarVars = IM.empty,
                                      leScalarNodes = Map.empty,
                                      leSTRefs = IM.empty,
                                      leSTMTabs = IM.empty
                                    }
                            (env', _, aliasedOuts) <- evalSTStmtsWithPlan stPlan (cpuSTHooks simdDict cfg) wExtra 0 hEnv IM.empty (smcStmts call)
                            copySTMultiOutsCPU aliasedOuts callD (smcOuts call) env'
                          _ -> error "lowerClusterPlanCPU: ClusterRunSTMulti outline arg mismatch"
                )
                pArgs
      _ -> runDefault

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
-- microkernels ('CmdParSIMDWorker': 'IO', 'ParallelDejaFuM', 'LinuxX86_64CMCSE').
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
  RawNode i a ->
  TensorView e i a ->
  m ()
lowerNodeCPUWithOverride cfg mTreeOverride dEnv inputs mCallerScratch rawRoot outView =
  lowerPreparedNodeCPU cfg mTreeOverride dEnv inputs mCallerScratch (prepareNodeCPU cfg dEnv rawRoot) outView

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
      peelInputName :: RawNode j b -> Maybe Text.Text
      peelInputName = \case
        NInput _ nm _ -> Just nm
        NAnnotate _ _ inner -> peelInputName inner
        NReindex _ (MorphIso iso) inner | isOrdinalIdentityIso iso -> peelInputName inner
        _ -> Nothing
      copyDupOrInput ::
        (Digest -> Digest) ->
        Set.Set Digest ->
        IS.IntSet ->
        [(SomeRawNode, SomeTensorView e, Digest)] ->
        m ()
      copyDupOrInput resolveD producedSet sliceIdxSet items =
        withJanusType @Word8 @e (go Map.empty (zip [0 :: Int ..] items))
        where
          go :: (JanusTyped e Word8) => Map.Map Digest (e (Ptr Word8)) -> [(Int, (SomeRawNode, SomeTensorView e, Digest))] -> m ()
          go _ [] = pure ()
          go seen ((idx, (SomeRawNode (n :: RawNode nSh nA), SomeTensorView (tv :: TensorView e vSh vA), dig)) : rest) = do
            let canonD = resolveD dig
                nEl = sixEvalSize dEnv (rawNodeShape n)
                dstRaw :: e (Ptr Word8)
                dstRaw = withJanusType @vA @e (fromVoidPtr (toVoidPtr (tvPtr tv)))
            case Map.lookup canonD seen of
              Just firstRaw ->
                when (nEl > 0) $
                  withJanusType @vA @e $
                    let srcP = fromVoidPtr (toVoidPtr firstRaw) :: e (Ptr vA)
                     in copySlice srcP (tvPtr tv) 0 (fromIntegral nEl)
              Nothing ->
                when (nEl > 0 && not (Set.member canonD producedSet) && not (IS.member idx sliceIdxSet)) $
                  case peelInputName n of
                    Just nm ->
                      let srcRaw =
                            Map.findWithDefault
                              (error ("lowerMultiNodesCPU: missing passthrough input " <> Text.unpack nm))
                              nm
                              rawInputs
                       in withJanusType @vA @e $
                            let srcP = fromVoidPtr (toVoidPtr srcRaw) :: e (Ptr vA)
                             in copySlice srcP (tvPtr tv) 0 (fromIntegral nEl)
                    Nothing -> pure ()
            let seen' = Map.insertWith (\_ old -> old) canonD dstRaw seen
            go seen' rest
   in case ccOptBackend cfg of
        OptClassic -> do
          let fusedRoots = fuseMultiNodes (ccFuseConfig cfg) rawRoots
              (plan0, rootDigs) = scheduleMultiNodes (ccPlanConfig cfg) dEnv fusedRoots
              plan = adjustPlanForCPUScanScratch plan0
              interPeak =
                foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots plan))
              extraBaseOff = ((interPeak + 63) `div` 64) * 64
              outPairs =
                [ ( outDig,
                    withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv)))
                  )
                  | (outDig, (_, SomeTensorView (tv :: TensorView e s b))) <- zip rootDigs outs
                ]
              (primaryDig, primaryPtr) = case outPairs of
                (p : _) -> p
                [] -> error "lowerMultiNodesCPU: impossible"
              firstOutMap =
                foldl (\m (d, p) -> Map.insertWith (\_ old -> old) d p m) Map.empty outPairs
              producedSet =
                Set.fromList
                  [ d
                    | stg <- spStages plan,
                      not (case stg of SomeStage _ (NInput {}) _ _ _ _ -> True; _ -> False),
                      (d, _, _) <- stageOutputs stg
                  ]
          withScratchBytes (ccScratchPolicy cfg) (spIsStatic plan) (spScratchBytes plan) Nothing $ \scratchPtr -> do
            let env =
                  LowerEnv
                    { leDimEnv = dEnv,
                      leInputs = rawInputs,
                      leScratch = scratchPtr,
                      leSlots = spSlots plan,
                      leAliases = Map.empty,
                      leRootDigest = primaryDig,
                      leRootOut = primaryPtr,
                      leExtraOuts = firstOutMap,
                      leLayouts = Map.empty,
                      leLayoutDims = Map.empty,
                      leIxVars = IM.empty,
                      leScalarVars = IM.empty,
                      leScalarNodes = Map.empty,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
            forM_ (spStages plan) $ \stg ->
              lowerStageCPU simdDict cfg Nothing extraBaseOff env stg
            copyDupOrInput id producedSet IS.empty [(fn, sv, d) | (fn, (_, sv), d) <- zip3 fusedRoots outs rootDigs]
        OptILP ilpCfg0 -> do
          let ilpCfg =
                ilpCfg0
                  { ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
                    ilpPrecisionPolicy = ccPrecisionPolicy cfg,
                    ilpUseParallel = ccUseParallel cfg
                  }
              cplan = optimizeMultiToClusterPlan ilpCfg (ccPlanConfig cfg) dEnv rawRoots
              allSlots = Map.elems (cpSlots cplan) <> concatMap Map.elems (IM.elems (cpStepSlots cplan))
              interPeak =
                foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
              extraBaseOff = ((interPeak + 63) `div` 64) * 64
              resolveA d = case Map.lookup d (cpAliases cplan) of
                Just d' | d' /= d -> resolveA d'
                _ -> d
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
          withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) Nothing $ \scratchPtr -> do
            let env =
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
            lowerClusterPlanCPU simdDict cfg Nothing extraBaseOff cplan env
            copyDupOrInput resolveA producedSet sliceIdxSet [(rn, sv, d) | ((rn, sv), d) <- zip outs (cpOutputList cplan)]

-- | Lower a multi-output 'RawNode' DAG (e.g., reverse-mode AD @(loss, dW_1, ..., dW_L)@)
-- jointly via HiGHS ILP, writing every requested output directly into its
-- caller-provided 'TensorView' without occupying scratchpad memory.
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
  RawNode i a ->
  TensorView e i a ->
  m ()
lowerNodeCPU cfg dEnv inputs = lowerNodeCPUWithOverride cfg Nothing dEnv inputs Nothing

-- | Embed and execute any @Tab i (Expr a)@ directly inside a larger Janus
-- program ('IO', 'ParallelDejaFuM', 'JanusCMCSE', 'LinuxX86_64CMCSE').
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
-- register microkernels ('IO', 'ParallelDejaFuM', 'LinuxX86_64CMCSE').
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
-- size @planScratchBytes@.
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

-- | Bracket host 'VS.Vector' inputs into pinned C pointers.
withHostInputPtrs :: HostInputMap -> ([(Text.Text, Ptr ())] -> IO r) -> IO r
withHostInputPtrs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ vec) : rest) acc =
      VS.unsafeWith vec $ \p -> go rest ((nm, castPtr p) : acc)

-- | Direct Haskell 'IO' / 'Identity' oracle evaluation returning a 'VS.Vector a'.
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
      lowerPreparedNodeCPUIO cfg Nothing dEnv inMap Nothing (prepareNodeCPU cfg dEnv (buildNode (materialize tab))) outView
      VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Execute a @Janus.Tensor@ program under DejaFu ('ParallelDejaFuM') to
-- systematically verify multi-threaded CPU concurrency safety!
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
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @a (max 1 nOut) $ \outP -> do
      let inMap =
            Map.fromList
              [ ( nm,
                  case Map.lookup nm hostInputs of
                    Just (HostInput sh (_ :: VS.Vector b)) ->
                      SomeTensorView (mkTensorView sh (ParallelDejaFu (castPtr p :: Ptr b)))
                    Nothing -> error "evalTensorDejaFu: impossible"
                )
                | (nm, p) <- inPtrs
              ]
          outView = mkTensorView (six @i) (ParallelDejaFu outP)
      (res, tr) <- runParallelDejaFuM nWorkers (lowerTensorCPUSIMD cfg dEnv inMap tab outView)
      case res of
        Left cond -> pure (Left cond, tr)
        Right () -> do
          vec <- VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
          pure (Right vec, tr)

-- | Render the generated x86-64 C source code (with AVX2\/SSE2 SIMD
-- intrinsics, BLIS microkernels, Argobots, 'Janus.CSE', and zero-alloc stack
-- scratchpad) for a @Janus.Tensor@ program.
showTensorC ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorC cfg dEnv inputSpecs fnName tab =
  showJanusC @LinuxX86_64 fnName $ \(inPtrArr :: LinuxX86_64CCSE (Ptr (Ptr Word8))) (outRaw :: LinuxX86_64CCSE (Ptr Word8)) -> do
    inMap <- buildCInputMap inputSpecs inPtrArr
    let outP = withJanusType @a @LinuxX86_64CCSE (fromVoidPtr (toVoidPtr outRaw))
    lowerTensorCPUSIMD cfg dEnv inMap tab (mkTensorView (six @i) outP)

-- | Render portable C99 source code (no x86 SIMD intrinsics) for a
-- @Janus.Tensor@ program.
showTensorCPortable ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorCPortable cfg dEnv inputSpecs fnName tab =
  showJanusC @PortableC fnName $ \(inPtrArr :: JanusCCSE (Ptr (Ptr Word8))) (outRaw :: JanusCCSE (Ptr Word8)) -> do
    inMap <- buildCInputMap inputSpecs inPtrArr
    let outP = withJanusType @a @JanusCCSE (fromVoidPtr (toVoidPtr outRaw))
    lowerTensorCPU cfg dEnv inMap tab (mkTensorView (six @i) outP)

data SomeSIxSpec where
  SomeSIxSpec :: (TensorScalar a) => !(SIx i) -> Proxy a -> SomeSIxSpec

buildCInputMap ::
  forall m e.
  (CmdJanus m e) =>
  [(Text.Text, SomeSIxSpec)] ->
  e (Ptr (Ptr Word8)) ->
  m (InputMap e)
buildCInputMap specs ptrArr = do
  pairs <-
    mapM
      ( \(idx, (nm, SomeSIxSpec sh (_ :: Proxy b))) ->
          withJanusType @b @e $ do
            rawP <- peekElemOff ptrArr (fromIntegral idx)
            pure (nm, SomeTensorView (mkTensorView sh (fromVoidPtr (toVoidPtr rawP) :: e (Ptr b))))
      )
      (zip [0 :: Int ..] specs)
  pure (Map.fromList pairs)

-- | Compile and execute a @Janus.Tensor@ program via native x86-64 C
-- ('LinuxX86_64CMCSE' + AVX2\/SSE2 BLIS + Argobots + 'Janus.CSE') with an
-- optional explicit 'ContractionTree' override!
evalTensorCWithTree ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCWithTree buildCfg cfg mTreeOverride dEnv hostInputs tab = do
  let nOut = sixEvalSize dEnv (six @i)
      inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      rawNode = buildNode (materialize tab)
      prep = prepareNodeCPU cfg dEnv rawNode
      semKey =
        intercalate
          "|"
          [ "evalTensorCWithTree-v2",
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
        let cKernel :: LinuxX86_64CCSE (Ptr (Ptr Word8)) -> LinuxX86_64CCSE (Ptr Word8) -> LinuxX86_64CMCSE ()
            cKernel pArr oRaw = do
              inMap <- buildCInputMap inputSpecs pArr
              let oP = withJanusType @a @LinuxX86_64CCSE (fromVoidPtr (toVoidPtr oRaw))
              lowerPreparedNodeCPUSIMD cfg mTreeOverride dEnv inMap Nothing prep (mkTensorView (six @i) oP)
        withJanusCCachedByKey @LinuxX86_64 semKey buildCfg cKernel (\fn -> fn ptrArr (castPtr outP))
        VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Compile and execute a @Janus.Tensor@ program via portable C99 ('PortableC').
evalTensorCPortable ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCPortable buildCfg cfg dEnv hostInputs tab = do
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
          [ "evalTensorCPortable-v2",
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
        let cKernel :: JanusCCSE (Ptr (Ptr Word8)) -> JanusCCSE (Ptr Word8) -> JanusCMCSE ()
            cKernel pArr oRaw = do
              inMap <- buildCInputMap inputSpecs pArr
              let oP = withJanusType @a @JanusCCSE (fromVoidPtr (toVoidPtr oRaw))
              lowerNodeCPUWithOverride cfg Nothing dEnv inMap Nothing rawNode (mkTensorView (six @i) oP)
        withJanusCCachedByKey @PortableC semKey buildCfg cKernel (\fn -> fn ptrArr (castPtr outP))
        VS.generateM nOut (\k -> peekElemOff @IO @Identity (Identity outP) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)

-- | Compile and execute a @Janus.Tensor@ program via native x86-64 C
-- ('LinuxX86_64CMCSE' + AVX2\/SSE2 BLIS + Argobots + 'Janus.CSE').
evalTensorC ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorC buildCfg cfg = evalTensorCWithTree buildCfg cfg Nothing

-- | Existentially wrapped host output vector returned by multi-output runners.
data SomeHostOutput where
  SomeHostOutput :: (TensorScalar a) => !(SIx i) -> !(VS.Vector a) -> SomeHostOutput

-- | Extract a typed 'VS.Vector a' from a 'SomeHostOutput'.
unwrapHostOutput :: forall a. (TensorScalar a) => SomeHostOutput -> Maybe (VS.Vector a)
unwrapHostOutput (SomeHostOutput _ (vec :: VS.Vector b)) =
  case eqT @a @b of
    Just Refl -> Just vec
    Nothing -> Nothing

-- | Bracket caller-allocated output buffers for a list of 'SomeRawNode's.
withMultiOutBuffers ::
  DimEnv ->
  [SomeRawNode] ->
  ([(SomeRawNode, Ptr Word8)] -> IO r) ->
  IO r
withMultiOutBuffers dEnv nodes k = go nodes []
  where
    go [] acc = k (reverse acc)
    go (sn@(SomeRawNode (n :: RawNode sh b)) : rest) acc =
      let nEl = max 1 (sixEvalSize dEnv (rawNodeShape n))
       in allocaAligned @b nEl $ \p -> go rest ((sn, castPtr p) : acc)

readMultiOutBuffers :: DimEnv -> [(SomeRawNode, Ptr Word8)] -> IO [SomeHostOutput]
readMultiOutBuffers dEnv =
  mapM $ \(SomeRawNode (n :: RawNode sh b), rawP) -> do
    let sh = rawNodeShape n
        nEl = sixEvalSize dEnv sh
        p :: Ptr b
        p = castPtr rawP
    vec <- VS.generateM nEl (\k -> peekElemOff @IO @Identity (Identity p) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
    pure (SomeHostOutput sh vec)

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
              | (sn@(SomeRawNode (n :: RawNode sh b)), rawP) <- outBufs
            ]
      lowerMultiNodesCPUWithSIMD (HasCPUSIMD CPUFastIO) cfg dEnv inMap outViews
      readMultiOutBuffers dEnv outBufs

-- | Compiled native x86-64 C ('LinuxX86_64CMCSE' + AVX2\/SSE2 BLIS + Argobots)
-- multi-output evaluator writing all outputs directly to caller buffers (zero
-- scratchpad allocation for outputs).
evalMultiTensorC ::
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorC buildCfg cfg dEnv hostInputs nodes = do
  let inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      semKey =
        intercalate
          "|"
          [ "evalMultiTensorC-v2",
            show
              [ (BS8.unpack (B16.encode (getDigest (rawNodeDigest n))), show (rawNodeShape n), show (typeRep (Proxy @b)))
                | SomeRawNode (n :: RawNode sh b) <- nodes
              ],
            show [(nm, show sh, show (typeRep pb)) | (nm, SomeSIxSpec sh pb) <- inputSpecs],
            show (Map.toAscList dEnv),
            compileConfigCacheKey cfg
          ]
  withHostInputPtrs hostInputs $ \inPtrs ->
    allocaAligned @(Ptr Word8) (max 1 (length inPtrs)) $ \inPtrArr -> do
      forM_ (zip [0 :: Int ..] (map snd inPtrs)) $ \(k, p) ->
        pokeElemOff @IO @Identity (Identity inPtrArr) (Identity (castPtr p)) (Identity (fromIntegral k))
      withMultiOutBuffers dEnv nodes $ \outBufs ->
        allocaAligned @(Ptr Word8) (max 1 (length outBufs)) $ \outPtrArr -> do
          forM_ (zip [0 :: Int ..] (map snd outBufs)) $ \(k, p) ->
            pokeElemOff @IO @Identity (Identity outPtrArr) (Identity p) (Identity (fromIntegral k))
          let cKernel :: LinuxX86_64CCSE (Ptr (Ptr Word8)) -> LinuxX86_64CCSE (Ptr (Ptr Word8)) -> LinuxX86_64CMCSE ()
              cKernel pInArr pOutArr = do
                inMap <- buildCInputMap inputSpecs pInArr
                outViews <-
                  mapM
                    ( \(idx, sn@(SomeRawNode (n :: RawNode sh b))) ->
                        withJanusType @b @LinuxX86_64CCSE $ do
                          rawP <- peekElemOff pOutArr (fromIntegral idx)
                          pure (sn, SomeTensorView (mkTensorView (rawNodeShape n) (fromVoidPtr (toVoidPtr rawP) :: LinuxX86_64CCSE (Ptr b))))
                    )
                    (zip [0 :: Int ..] nodes)
                lowerMultiNodesCPUSIMD cfg dEnv inMap outViews
          withJanusCCachedByKey @LinuxX86_64 semKey buildCfg cKernel (\fn -> fn inPtrArr outPtrArr)
          readMultiOutBuffers dEnv outBufs
