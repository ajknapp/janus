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
module Janus.Tensor.Lower.CPU.Core
  ( -- * Compilation & Execution Configuration
    AssocScanMode (..),
    CompileConfig (..),
    defaultCompileConfig,
    compileConfigCacheKey,
    CPUFastIO (..),
    CPUSIMDDict (..),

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

    -- * Shared Expression & Index Evaluators (Reused by CUDA & Grid Lowerings)
    SomeExp (..),
    SomeRef (..),
    SomeMTabPtr (..),
    SomeScalarNode (..),
    HoistedLet (..),
    HoistedReduce (..),
    LowerEnv (..),
    resolveEnvAlias,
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
    atomicAddScalarElemE,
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
    scalarAddE,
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
    stStmtsHasParallelSized,
    collectSTMTabShapes,
    stContractStaticBounds,
    evalSTProgScalarE,
    axisStrides,
    lowerBinaryContractLoops,
    lowerBinaryContractWithFns,
    withPackedPtrs,
    withEnvLocalArgs,
    withScratchBytes,
    hostScratchPolicy,
    copySlice,
    lowerFillZero,
    shouldUseKoggeStoneCPU,
    gatherHViews,
    gatherOutHViews,
    invokeKernelCPU,
    estExprWork,
    estClusterBindingsWork,
    estSTStmtsWork,
    lowerAccumSerial,
    lowerAccumSerialDigest,
    isAccumWriteStmt,
    copyFrozenMTabWithPost,
    copySTMultiOutsCPU,
    stMultiOutDigestsList,
    stMultiOutSpecsTag,
    withOutlinePtrs,
    analyzeSTOutline,
    SimdHoistItem (..),
    -- * Pre-Optimized Plan Handle
    PreparedNode (..),
    prepareNodeCPU,
    prepareNodeCPUWithTree,
    splitPreparedNodeInvariant,
    preparedScratchBytes,

    -- * Shared Host Buffer Helpers
    SomeSIxSpec (..),
    SomeHostOutput (..),
    unwrapHostOutput,
    buildCInputMap,
    withHostInputPtrs,
    withMultiOutBuffers,
    readMultiOutBuffers,
  )
where

import Control.Monad (foldM, forM_, unless, when)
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
import Data.List (intercalate)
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
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
    allocaAligned,
  )
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..), Ref)
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, ExpJanus, LocalArgs (..), withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpBoolCast (..), ExpFloatingCast (..), ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Math (ExpComplex (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SpecialMath (ExpSpecialMath (..))
import Janus.SPMD.Types (ExpPair (..), SIMDPair)
import Janus.Tensor.Algebra
  ( CmdAtomicAll,
    SomeSemiring (..),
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
    RowLocalBufSpec (..),
    SomeClusterBinding (..),
    SomeSTInit (..),
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    SomeRawNode (..),
    greedyCPUILPConfig,
    optimizeToClusterPlanWithTree,
  )
import Janus.Tensor.Compile.Layout
  ( LayoutAddrE (..),
    TensorLayout,
    decomposeFlatRowMajorM,
    evalLayoutAddrM,
    layoutIsRowMajor,
    layoutPhysicalSize,
    layoutRequiresMasking,
  )
import Janus.Tensor.Compile.LoopSchedule (ClusterSchedule (..))
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    STMTabPlan (..),
    ScratchPolicy (..),
    defaultScratchPolicy,
    stStmtsExtraBytes,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    emptyDigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree,
    CostModel (..),
    IndexId,
    cpuCostModel,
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
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    NameBinder,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtFromVoid,
    dExtRefl,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    sinkScope,
    unsafeAdvanceScope,
    unsafeBinderAtId,
    unsafeNameInScope,
    withDistinctExt,
  )
import Janus.Tensor.IR
  ( AccumStmt (..),
    Digest (..),
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STOutSpecs (..),
    STProgram (..),
    STSliceOp (..),
    STStmt (..),
    STTriMask (..),
    STUpdateMode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    assertValidSTScalarProgram,
    assertValidSTStmts,
    kernelOutDigest,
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
    mkRealPart,
    mkReduce,
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
    msLhsVar,
    msRhsVar,
    rawExprDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedExpr,
    sinkExpr,
    stMultiOutDigest,
  )
import Janus.Tensor.Index
  ( DimEnv,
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
  ( readPtrWithLayout,
    writePtrWithLayout,
  )
import Janus.Tensor.Lower.Vectorize (SimdReduceOp (..))
import Janus.Tensor.Subst (extendSubBinderIx, idSub, substExpr, substSingleSc)
import Janus.Tensor.Types (TensorView (..), mkTensorView, mkTensorViewWithDims)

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
    ccILPConfig :: !ILPConfig,
    ccHardwareProfile :: !CPUProfile,
    ccPrecisionPolicy :: !MathPrecisionPolicy,
    ccEnableSIMD :: !Bool,
    ccEnableTiling :: !Bool,
    ccScheduleOverride :: !(Maybe ClusterSchedule),
    ccCPUGridOverride :: !(Maybe (Int, Int))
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
          show (ccILPConfig cfg),
          show (ccHardwareProfile cfg),
          show (ccPrecisionPolicy cfg),
          show (ccEnableSIMD cfg),
          show (ccEnableTiling cfg),
          show (ccScheduleOverride cfg),
          show (ccCPUGridOverride cfg)
        ]

defaultCompileConfig :: CompileConfig
defaultCompileConfig =
  CompileConfig
    { ccPlanConfig = defaultPlanConfig {pcCostModel = cpuCostModel},
      ccScratchPolicy = defaultScratchPolicy,
      ccParallelThreshold = 256,
      ccUseParallel = True,
      ccAssocScanMode = AssocScanAuto,
      ccILPConfig = greedyCPUILPConfig,
      ccHardwareProfile = defaultCPUProfile,
      ccPrecisionPolicy = PrecisionRelaxedAssoc,
      ccEnableSIMD = True,
      ccEnableTiling = True,
      ccScheduleOverride = Nothing,
      ccCPUGridOverride = Nothing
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
    leAliases :: !DigestAliases,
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
  SomeScalarNode :: (TensorScalar a) => !(RawNode n IxUnit a) -> SomeScalarNode

data HoistedLet where
  HoistedLet :: (TensorScalar a) => !Int -> !(RawExpr n a) -> HoistedLet

data HoistedReduce where
  HoistedReduce ::
    (TensorScalar a) =>
    !Int -> -- fresh negative scalar var ID
    !(MonoidSpec a) ->
    !(SIx r) ->
    !Int -> -- reduction index var ID
    !(RawExpr n a) -> -- reduction body
    ![HoistedLet] -> -- outer-invariant ELet bindings needed before reduction (topological order)
    ![RawExpr m Bool] -> -- outer-invariant guards (empty = unconditional)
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

resolveEnvAlias :: DigestAliases -> Digest -> Digest
resolveEnvAlias = resolveDigestKey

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
  forall n i a m e.
  (ExpJanus e, TensorScalar a) =>
  RawNode n i a ->
  LowerEnv m e ->
  e (Ptr a)
lookupNodePtr node env =
  case node of
    NInput _ nm _ -> lookupInputPtr nm env
    NAnnotate d _ inner
      | resolveEnvAlias (leAliases env) d /= d ->
          lookupNodePtr inner env
    NReindex d (MorphIso iso) inner
      | isOrdinalIdentityIso iso && resolveEnvAlias (leAliases env) d /= d ->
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
      scalarNodePairs = Map.toAscList (leScalarNodes env)
      scalarNodeDigs = map fst scalarNodePairs
      nScVars = length scalarPairs
      packedScalars = zip [0 :: Int ..] (map snd scalarPairs <> map snd scalarNodePairs)
   in withPackedPtrsAndScalars allPtrs packedScalars $ \(packedArgs :: LocalArgs e envTs) unpackArgs ->
        let rebuild :: forall m0 e0. LocalArgs e0 envTs -> LowerEnv m0 e0
            rebuild wArgs =
              let (wPtrs, wPackedSc) = unpackArgs wArgs
                  wScList = [wPackedSc IM.! idx | idx <- [0 .. nScVars + length scalarNodeDigs - 1]]
                  (wScVarsList, wScNodesList) = splitAt nScVars wScList
                  wScalars = IM.fromList (zip (map fst scalarPairs) wScVarsList)
                  wScalarNodes = Map.fromList (zip scalarNodeDigs wScNodesList)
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
                              leScalarNodes = wScalarNodes,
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

-- | Compile a structured 'RawIx' into a staged evaluator over runtime frame @r@,
-- resolving all static shapes ('sixEvalSize') and index-variable bindings ONCE.
{-# INLINABLE compileIxGo #-}
{-# SPECIALIZE compileIxGo :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> RawIx n i -> CompiledExpr IO Identity r Int64 #-}
compileIxGo ::
  forall n m e r i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  RawIx n i ->
  CompiledExpr m e r Int64
compileIxGo env dynIx dynSc = go
  where
    dEnv = leDimEnv env
    go :: forall k. RawIx n k -> CompiledExpr m e r Int64
    go = \case
      RIxVar v _ ->
        let vi = nameId v
         in case IM.lookup vi dynIx of
              Just getV -> CEPure getV
              Nothing ->
                case IM.lookup vi (leIxVars env) of
                  Just x -> CEPure (\_ -> x)
                  Nothing -> error ("compileIxGo: unbound index variable " <> show vi)
      RIxConst c _ ->
        let !vc = fromIntegral c :: e Int64
         in CEPure (\_ -> vc)
      RIxPair a b ->
        let !sb = fromIntegral (sixEvalSize dEnv (rawIxShape b)) :: e Int64
         in combineCE2 (\oa ob -> oa * sb + ob) (go a) (go b)
      RIxFst p ->
        case rawIxShape p of
          SIxProd _ sb ->
            let !nb = fromIntegral (max 1 (sixEvalSize dEnv sb)) :: e Int64
             in mapCE (\op -> op `quotient` nb) (go p)
      RIxSnd p ->
        case rawIxShape p of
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
exprNeedsShortCircuit :: forall n a. RawExpr n a -> Bool
exprNeedsShortCircuit root = fst (runState (go root) Set.empty)
  where
    go :: forall m b. RawExpr m b -> State (Set.Set Digest) Bool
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

    goIx :: forall m k. RawIx m k -> State (Set.Set Digest) Bool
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

    ixHasFromOrd :: forall m k. RawIx m k -> Bool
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

    goH :: forall m ts. HExprArgs m ts -> State (Set.Set Digest) Bool
    goH HANil = pure False
    goH (HACons e rest) = orM (go e) (goH rest)

-- | Compile a 'RawExpr n a' into a staged evaluator over runtime frame @r@,
-- resolving all operator\/cast 'eqT' checks, buffer pointers, layouts, scalar
-- preloads, 'MTab' pointers, 'STRef' handles, and static shapes ONCE.
{-# INLINABLE compileExprGo #-}
{-# SPECIALIZE compileExprGo :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> RawExpr n a -> CompiledExpr IO Identity r a #-}
compileExprGo ::
  forall n m e r a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  RawExpr n a ->
  CompiledExpr m e r a
compileExprGo env dynIx dynSc = \case
  ELit _ v ->
    let !litV = evalLitE @e v
     in CEPure (\_ -> litV)
  EScalarVar _ vid _ ->
    let vi = nameId vid
     in case IM.lookup vi dynSc of
          Just (SomeDynVal (getV :: r -> e b)) ->
            case eqT @a @b of
              Just Refl -> CEPure getV
              Nothing -> error "compileExprGo: scalar variable type mismatch"
          Nothing ->
            case IM.lookup vi (leScalarVars env) of
              Just (SomeExp (v :: e b)) ->
                case eqT @a @b of
                  Just Refl -> CEPure (\_ -> v)
                  Nothing -> error "compileExprGo: scalar variable type mismatch"
              Nothing -> error ("compileExprGo: unbound scalar variable " <> show vi)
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
  ELet _ vid (rhs :: RawExpr n b) body ->
    withJanusType @b @e $
      let !cRhs = compileExprGo env dynIx dynSc rhs
          !dynIx' = IM.map (. sfFst) dynIx
          !dynSc' = IM.insert (binderId vid) (SomeDynVal sfSnd) (IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc)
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
        !dynIx' = IM.insert (binderId v) sfSnd (IM.map (. sfFst) dynIx)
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
    let ri = nameId rid
     in withJanusType @a @e $
          case IM.lookup ri (leSTRefs env) of
            Just (SomeRef (ref :: Ref m e b)) ->
              case eqT @a @b of
                Just Refl -> CEMonadic (\_ -> readRef ref)
                Nothing -> error "compileExprGo: STRef type mismatch"
            Nothing -> error ("compileExprGo: unbound STRef " <> show ri)
  EReadMTab _ tid _ ix ->
    let ti = nameId tid
     in withJanusType @a @e $
          case IM.lookup ti (leSTMTabs env) of
            Just (SomeMTabPtr _ (ptr :: e (Ptr b))) ->
              case eqT @a @b of
                Just Refl ->
                  case compileIxGo env dynIx dynSc ix of
                    CEPure fIx -> CEMonadic (\r -> peekElemOff ptr (fIx r))
                    CEMonadic mIx -> CEMonadic (\r -> mIx r >>= peekElemOff ptr)
                Nothing -> error "compileExprGo: MTab type mismatch"
            Nothing -> error ("compileExprGo: unbound MTab " <> show ti)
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
            !dynIx' = IM.insert (binderId dv) sfSnd (IM.map (. sfFst) dynIx)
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
    compileHArgs :: HExprArgs n ts -> CompiledHArgs m e r ts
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

-- | Convenience wrapper compiling a single-index-variable 'RawIx' into
-- @e Int64 -> m (e Int64)@.
{-# INLINABLE compileIx1 #-}
compileIx1 ::
  forall n m e i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  Int ->
  RawIx n i ->
  (e Int64 -> m (e Int64))
compileIx1 env ixVar ix = runCE (compileIxGo env (IM.singleton ixVar id) IM.empty ix)

-- | Convenience wrapper compiling a single-index-variable 'RawExpr n a' into
-- @e Int64 -> m (e a)@.
{-# INLINABLE compileExpr1 #-}
compileExpr1 ::
  forall n m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  Int ->
  RawExpr n a ->
  (e Int64 -> m (e a))
compileExpr1 env ixVar expr = runCE (compileExprGo env (IM.singleton ixVar id) IM.empty expr)

-- | Evaluate a structured 'RawIx' into its flat row-major @e Int64@ ordinal.
{-# INLINABLE evalIxE #-}
evalIxE ::
  forall n m e i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  RawIx n i ->
  m (e Int64)
evalIxE env ix = runCE (compileIxGo env IM.empty IM.empty ix) ()

-- | Evaluate a 'RawExpr n a' into a Janus expression @e a@ inside any 'CmdJanus'
-- backend (CPU C, IO, ParallelDejaFu, CUDA C++, CUDAIO, CUDADejaFu!).
{-# INLINABLE evalExprE #-}
evalExprE ::
  forall n m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  RawExpr n a ->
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
  forall a n m e.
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
  RawExpr n a ->
  LowerEnv m e ->
  m (e a)
evalPeeledLSE _ nInt v body env =
  evalPeeledLSEWith @a nInt (compileExpr1 env v body)

-- | Collect all read-only scalar ('SIxUnit') tensor nodes referenced by a
-- 'RawExpr' in strictly @O(|DAG|)@ time (memoized by 'rawExprDigest').
collectExprScalarNodes :: forall n a. Set.Set Digest -> RawExpr n a -> Map.Map Digest SomeScalarNode
collectExprScalarNodes exclude root = snd (goExpr (Set.empty, Map.empty) root)
  where
    goIx :: forall m k. (Set.Set Digest, Map.Map Digest SomeScalarNode) -> RawIx m k -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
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

    goHArgs :: forall m ts. (Set.Set Digest, Map.Map Digest SomeScalarNode) -> HExprArgs m ts -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
    goHArgs acc HANil = acc
    goHArgs acc (HACons e rest) = goHArgs (goExpr acc e) rest

    goExpr :: forall m b. (Set.Set Digest, Map.Map Digest SomeScalarNode) -> RawExpr m b -> (Set.Set Digest, Map.Map Digest SomeScalarNode)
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

collectBindingsScalarNodes :: Set.Set Digest -> [SomeClusterBinding l] -> Map.Map Digest SomeScalarNode
collectBindingsScalarNodes exclude =
  foldl
    (\acc (SomeClusterBinding _ _ _ _ _ expr) -> Map.union acc (collectExprScalarNodes exclude expr))
    Map.empty

nodeBufferPresentInEnv :: LowerEnv m e -> RawNode n i a -> Bool
nodeBufferPresentInEnv env = \case
  NInput _ nm _ -> Map.member nm (leInputs env)
  NAnnotate d _ inner | resolveEnvAlias (leAliases env) d /= d -> nodeBufferPresentInEnv env inner
  NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && resolveEnvAlias (leAliases env) d /= d -> nodeBufferPresentInEnv env inner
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
    go ((dig, SomeScalarNode (nd :: RawNode n IxUnit b)) : rest) curEnv
      | Map.member dig (leScalarNodes curEnv) = go rest curEnv
      | not (nodeBufferPresentInEnv curEnv nd) = go rest curEnv
      | otherwise =
          withJanusType @b @e $ do
            v <- readPtrWithLayout (nodeLayoutInfo curEnv nd) (lookupNodePtr nd curEnv) 0
            go rest (curEnv {leScalarNodes = Map.insert dig (SomeExp v) (leScalarNodes curEnv)})

data SomeRawExpr (n :: S) where
  SomeRawExpr :: (TensorScalar a) => !(RawExpr n a) -> SomeRawExpr n

data ScopedLet (n :: S) where
  ScopedLet :: (TensorScalar a) => !Int -> !(RawExpr n a) -> ScopedLet n

-- | Whether any expression in @bs@ contains an 'EReduce' of size @>= minSz@
-- anywhere in its DAG (including inside 'EIf' \/ 'ESelect' branches).
bindingsHaveBigReduce :: DimEnv -> Int -> [SomeClusterBinding l] -> Bool
bindingsHaveBigReduce dEnv minSz =
  any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasReduceMin dEnv minSz e)

exprHasReduceMin :: forall n a. DimEnv -> Int -> RawExpr n a -> Bool
exprHasReduceMin dEnv minSz r0 = fst (scanExpr Set.empty r0)
  where
    scanH :: forall m ts. Set.Set Digest -> HExprArgs m ts -> (Bool, Set.Set Digest)
    scanH s HANil = (False, s)
    scanH s (HACons e rest) =
      let (b1, s1) = scanExpr s e
       in if b1 then (True, s1) else scanH s1 rest
    scanExpr :: forall m b. Set.Set Digest -> RawExpr m b -> (Bool, Set.Set Digest)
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

type HoistMemoMap n = Map.Map (Digest, IS.IntSet, [Digest]) (SomeRawExpr n)

maxVarInExprCore :: forall m c. RawExpr m c -> Int
maxVarInExprCore = goM
  where
    goMIx :: forall k0 k. RawIx k0 k -> Int
    goMIx = \case
      RIxVar v _ -> nameId v
      RIxPair a b -> max (goMIx a) (goMIx b)
      RIxFst p -> goMIx p
      RIxSnd p -> goMIx p
      RIxInL _ a -> goMIx a
      RIxInR _ b -> goMIx b
      RIxTag _ a -> goMIx a
      RIxUntag a -> goMIx a
      RIxApplyIso _ a -> goMIx a
      RIxApplyPrism _ a -> goMIx a
      RIxFromOrd _ e -> goM e
      RIxConst {} -> 0
    goMH :: forall k0 ts. HExprArgs k0 ts -> Int
    goMH HANil = 0
    goMH (HACons e r) = max (goM e) (goMH r)
    goM :: forall k0 d. RawExpr k0 d -> Int
    goM = \case
      EScalarVar _ v _ -> max 0 (nameId v)
      EOrd _ ix -> goMIx ix
      EUnOp _ _ x -> goM x
      EBinOp _ _ x y -> max (goM x) (goM y)
      ECmp _ _ x y -> max (goM x) (goM y)
      ESelect _ c t f -> max (goM c) (max (goM t) (goM f))
      EIf _ c t f -> max (goM c) (max (goM t) (goM f))
      ELet _ v r b -> max (binderId v) (max (goM r) (goM b))
      ECast _ x -> goM x
      ERealPart _ x -> goM x
      EImagPart _ x -> goM x
      EMkComplex _ r i -> max (goM r) (goM i)
      EIndex _ _ ix -> goMIx ix
      EReduce _ _ _ v b -> max (binderId v) (goM b)
      EScalarPrim _ _ args -> goMH args
      EAnnotate _ _ x -> goM x
      EGuardedAffine _ _ ix dv b -> max (binderId dv) (max (goMIx ix) (goM b))
      _ -> 0

hoistExprInState ::
  forall n a.
  (TensorScalar a) =>
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  IS.IntSet -> -- currently in-scope outer-invariant scalar vars
  [(Int, ScopedLet n)] -> -- currently in-scope outer-invariant ELet bindings (newest first)
  RawExpr n a ->
  State HoistState (RawExpr n a)
hoistExprInState dEnv outerIxVar outerElems initInvVars initInvLets rootExpr =
  if not (exprHasReduceMin dEnv 16 rootExpr)
    then pure rootExpr
    else evalMemo rootExpr
  where
    evalMemo :: RawExpr n a -> State HoistState (RawExpr n a)
    evalMemo e0 = do
      st0 <- gets id
      let maxV = max (max 0 outerIxVar) (maxVarInExprCore e0)
          sc0 :: Scope n
          sc0 = unsafeAdvanceScope (case dExtFromVoid @n of Ext -> sinkScope emptyScope) (maxV + 1)
          (res, (st1, _)) =
            withDistinctExt (dExtFromVoid @n) $
              runState (goTop sc0 initInvVars initInvLets [] e0) (st0, Map.empty)
      modify' (const st1)
      pure res

    -- Whether an EIf condition cleanly partitions [0, outerElems) so BOTH
    -- branches are guaranteed to execute for at least one outer iteration.
    isDomainPartitionCond :: forall m. RawExpr m Bool -> Bool
    isDomainPartitionCond cond
      | outerIxVar == -1 || outerElems < 2 || outerElems > 16 = False
      | otherwise = case cond of
          ECmp _ op (EOrd _ (RIxVar v _)) (ELit _ k)
            | nameId v == outerIxVar -> checkOp op k
          ECmp _ op (ELit _ k) (EOrd _ (RIxVar v _))
            | nameId v == outerIxVar -> checkOp (flipCmp op) k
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
    exprIsTrapFree :: forall m b. RawExpr m b -> Bool
    exprIsTrapFree = goTF
      where
        ixTF :: forall k0 k. RawIx k0 k -> Bool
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
        goTF :: forall k0 c. RawExpr k0 c -> Bool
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

    exprIsInvariant :: forall m b. IS.IntSet -> IS.IntSet -> RawExpr m b -> Bool
    exprIsInvariant blockedIx invVars e0 = fst (runState (goInv IS.empty e0) Map.empty)
      where
        goIxInv :: forall k0 k. IS.IntSet -> RawIx k0 k -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goIxInv bound = \case
          RIxVar v _ -> pure (not (IS.member (nameId v) blockedIx) || IS.member (nameId v) bound)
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

        goHInv :: forall k0 ts. IS.IntSet -> HExprArgs k0 ts -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goHInv _ HANil = pure True
        goHInv bound (HACons e rest) = do
          b1 <- goInv bound e
          if b1 then goHInv bound rest else pure False

        goInv :: forall k0 c. IS.IntSet -> RawExpr k0 c -> State (Map.Map (Digest, IS.IntSet) Bool) Bool
        goInv bound expr = do
          let key = (rawExprDigest expr, bound)
          mHit <- gets (Map.lookup key)
          case mHit of
            Just b -> pure b
            Nothing -> do
              res <- case expr of
                ELit {} -> pure True
                EScalarVar _ v _ ->
                  let vid = nameId v
                   in pure (vid <= -100001 || IS.member vid invVars || IS.member vid bound)
                EOrd _ ix -> goIxInv bound ix
                EShapeSize {} -> pure True
                EUnOp _ _ x -> goInv bound x
                EBinOp _ _ x y -> do b1 <- goInv bound x; if b1 then goInv bound y else pure False
                ECmp _ _ x y -> do b1 <- goInv bound x; if b1 then goInv bound y else pure False
                ESelect _ c t f -> do b1 <- goInv bound c; if b1 then do b2 <- goInv bound t; if b2 then goInv bound f else pure False else pure False
                EIf _ c t f -> do b1 <- goInv bound c; if b1 then do b2 <- goInv bound t; if b2 then goInv bound f else pure False else pure False
                ELet _ b rhs body -> do b1 <- goInv bound rhs; if b1 then goInv (IS.insert (binderId b) bound) body else pure False
                ECast _ x -> goInv bound x
                ERealPart _ x -> goInv bound x
                EImagPart _ x -> goInv bound x
                EMkComplex _ r i -> do b1 <- goInv bound r; if b1 then goInv bound i else pure False
                EIndex _ _ ix -> goIxInv bound ix
                EReduce _ _ _ rv body -> goInv (IS.insert (binderId rv) bound) body
                EScalarPrim _ _ args -> goHInv bound args
                EAnnotate _ _ x -> goInv bound x
                EReadSTRef {} -> pure False
                EReadMTab {} -> pure False
                ERunSTScalar {} -> pure False
                EGuardedAffine _ _ ix dv body -> do b1 <- goIxInv bound ix; if b1 then goInv (IS.insert (binderId dv) bound) body else pure False
              modify' (Map.insert key res)
              pure res

    -- Collect all scalar variable IDs referenced in a RawExpr (modulo local ELet shadows).
    freeScalarVarsExpr :: forall m c. RawExpr m c -> IS.IntSet
    freeScalarVarsExpr = goF IS.empty
      where
        goFIx :: forall k0 k. IS.IntSet -> RawIx k0 k -> IS.IntSet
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
        goFH :: forall k0 ts. IS.IntSet -> HExprArgs k0 ts -> IS.IntSet
        goFH _ HANil = IS.empty
        goFH sh (HACons e r) = goF sh e <> goFH sh r
        goF :: forall k0 d. IS.IntSet -> RawExpr k0 d -> IS.IntSet
        goF sh = \case
          EScalarVar _ v _ ->
            let vid = nameId v
             in if IS.member vid sh then IS.empty else IS.singleton vid
          EOrd _ ix -> goFIx sh ix
          EUnOp _ _ x -> goF sh x
          EBinOp _ _ x y -> goF sh x <> goF sh y
          ECmp _ _ x y -> goF sh x <> goF sh y
          ESelect _ c t f -> goF sh c <> goF sh t <> goF sh f
          EIf _ c t f -> goF sh c <> goF sh t <> goF sh f
          ELet _ b r body -> goF sh r <> goF (IS.insert (binderId b) sh) body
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

    -- Collect transitive closure of needed ScopedLets in chronological (topological) order.
    collectNeededLets :: forall m. [(Int, ScopedLet m)] -> IS.IntSet -> [ScopedLet m]
    collectNeededLets invLets roots =
      let goCollect _ [] acc = acc
          goCollect need ((vid, hl@(ScopedLet _ rhs)) : rest) acc
            | IS.member vid need =
                let need' = IS.delete vid need <> freeScalarVarsExpr rhs
                 in goCollect need' rest (hl : acc)
            | otherwise = goCollect need rest acc
       in goCollect roots invLets []

    sinkScopedLets :: forall m m'. (DExt m m') => [(Int, ScopedLet m)] -> [(Int, ScopedLet m')]
    sinkScopedLets = map (\(k, ScopedLet v e) -> (k, ScopedLet v (sinkExpr e)))

    -- Substitute ScopedLets into an expression ONLY for computing an
    -- alpha-canonical CSE digest (preserving original ELet sharing at runtime).
    inlineLetsForDigest :: forall m c. [ScopedLet m] -> RawExpr m c -> RawExpr m c
    inlineLetsForDigest [] e = e
    inlineLetsForDigest lets e =
      let lMap = IM.fromList [(vid, SomeRawExpr rhs) | ScopedLet vid rhs <- lets]
          subIx :: forall m0 k. (DExt m m0) => RawIx m0 k -> RawIx m0 k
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
          subH :: forall m0 ts. (DExt m m0) => HExprArgs m0 ts -> HExprArgs m0 ts
          subH HANil = HANil
          subH (HACons x r) = HACons (subE x) (subH r)
          subE :: forall m0 d. (DExt m m0) => RawExpr m0 d -> RawExpr m0 d
          subE expr = case expr of
            EScalarVar _ v _ ->
              case IM.lookup (nameId v) lMap of
                Just (SomeRawExpr (rhs :: RawExpr m r)) | Just Refl <- eqT @d @r -> subE (sinkExpr rhs)
                _ -> expr
            EOrd _ ix -> mkOrd (subIx ix)
            EUnOp _ op x -> mkUnOp op (subE x)
            EBinOp _ op x y -> mkBinOp op (subE x) (subE y)
            ECmp _ op x y -> mkCmp op (subE x) (subE y)
            ESelect _ c t f -> mkSelect (subE c) (subE t) (subE f)
            EIf _ c t f -> mkIf (subE c) (subE t) (subE f)
            ELet _ b r body ->
              if IM.member (binderId b) lMap
                then mkLet b (subE r) body
                else mkLet b (subE r) (case dExtTrans (Ext @m @m0) (binderExt b) of Ext -> subE body)
            ECast _ x -> mkCast (subE x)
            ERealPart _ x -> mkRealPart (subE x)
            EImagPart _ x -> mkImagPart (subE x)
            EMkComplex _ r i -> mkMkComplex (subE r) (subE i)
            EIndex _ nd ix -> mkIndex nd (subIx ix)
            EReduce _ mon s rv b -> mkReduce mon s rv (case dExtTrans (Ext @m @m0) (binderExt rv) of Ext -> subE b)
            EScalarPrim _ sp args -> mkScalarPrim sp (subH args)
            EAnnotate _ attrs x -> mkAnnotateExpr attrs (subE x)
            other -> other
       in case dExtRefl @m of Ext -> subE e

    canonReduceKey ::
      forall m m' b r.
      (Distinct m, DExt m m', TensorScalar b) =>
      Scope m ->
      MonoidSpec b ->
      SIx r ->
      NameBinder IxR m m' ->
      RawExpr m' b ->
      [ScopedLet m] ->
      Digest
    canonReduceKey sc mon rSh rv body preLets =
      let bodyInl = inlineLetsForDigest [ScopedLet v (sinkExpr e) | ScopedLet v e <- preLets] body
       in unsafeBinderAtId @IxR @m 0 $ \b0 ->
            withDistinctExt (binderExt b0) $
              let sc0 = unsafeAdvanceScope (extendScope sc b0) (1 + maxVarInExprCore bodyInl)
                  bodyCanon = substExpr sc0 (extendSubBinderIx rv b0 idSub) bodyInl
               in rawExprDigest (mkReduce mon rSh b0 bodyCanon)

    goTop ::
      forall b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      IS.IntSet ->
      [(Int, ScopedLet n)] ->
      [RawExpr n Bool] ->
      RawExpr n b ->
      State (HoistState, HoistMemoMap n) (RawExpr n b)
    goTop sc invVars invLets guards expr = do
      let gDigs = map rawExprDigest guards
          mKey = (rawExprDigest expr, invVars, gDigs)
      mMemo <- gets (\(_, mm) -> Map.lookup mKey mm)
      case mMemo of
        Just (SomeRawExpr (cached :: RawExpr n c))
          | Just Refl <- eqT @b @c -> pure cached
        _ -> do
          res <- go sc initBlockedIx invVars invLets guards expr
          modify' (\(hs, mm) -> (hs, Map.insert mKey (SomeRawExpr res) mm))
          pure res

    goH ::
      forall m ts.
      (Distinct m) =>
      Scope m ->
      IS.IntSet ->
      IS.IntSet ->
      [(Int, ScopedLet m)] ->
      [RawExpr m Bool] ->
      HExprArgs m ts ->
      State (HoistState, HoistMemoMap n) (HExprArgs m ts)
    goH _ _ _ _ _ HANil = pure HANil
    goH sc blockedIx invVars invLets guards (HACons e rest) =
      HACons <$> go sc blockedIx invVars invLets guards e <*> goH sc blockedIx invVars invLets guards rest

    go ::
      forall m b.
      (Distinct m, TensorScalar b) =>
      Scope m ->
      IS.IntSet ->
      IS.IntSet ->
      [(Int, ScopedLet m)] ->
      [RawExpr m Bool] ->
      RawExpr m b ->
      State (HoistState, HoistMemoMap n) (RawExpr m b)
    go sc blockedIx invVars invLets guards expr = case expr of
      EReduce _ mon rSh rv body
        | sixEvalSize dEnv rSh >= 16 && exprIsInvariant blockedIx invVars expr -> do
            let effGuards = if exprIsTrapFree body then [] else guards
                effGDigs = map rawExprDigest effGuards
                usedVars = freeScalarVarsExpr body <> foldMap freeScalarVarsExpr effGuards
                preLetsScoped = collectNeededLets invLets usedVars
                preLets = [HoistedLet v e | ScopedLet v e <- preLetsScoped]
                rDig = case binderExt rv of Ext -> canonReduceKey sc mon rSh rv body preLetsScoped
            dm <- gets (\((_, _, d), _) -> d)
            case Map.lookup (rDig, []) dm of
              Just vid -> pure (mkScalarVar (unsafeNameInScope vid) "hoisted_red")
              Nothing ->
                case Map.lookup (rDig, effGDigs) dm of
                  Just vid -> pure (mkScalarVar (unsafeNameInScope vid) "hoisted_red")
                  Nothing -> do
                    vid <- gets (\((nxt, _, _), _) -> nxt)
                    let hr = HoistedReduce vid mon rSh (binderId rv) body preLets effGuards
                    modify' (\((nxt, rs, d), mm) -> ((nxt - 1, hr : rs, Map.insert (rDig, effGDigs) vid d), mm))
                    pure (mkScalarVar (unsafeNameInScope vid) "hoisted_red")
        | otherwise -> case binderExt rv of
            Ext -> do
              let rvId = binderId rv
                  sc1 = extendScope sc rv
                  invLets1 = sinkScopedLets invLets
                  guards1 = map sinkExpr guards
              body1 <- withDistinctExt (binderExt rv) (go sc1 (IS.insert rvId blockedIx) invVars invLets1 guards1 body)
              let rSz = sixEvalSize dEnv rSh
              if rSz >= 2 && exprHasReduceMin dEnv 16 body1
                then do
                  let (locReds, body2) = hoistExprInvariantReduces dEnv rvId rSz body1
                  if null locReds
                    then pure (mkReduce mon rSh rv body1)
                    else do
                      let baseVid = 1 + max rvId (maxVarInExprCore body2)
                          vidPairs = zip [vid | HoistedReduce vid _ _ _ _ _ _ <- locReds] [baseVid ..]
                          vidMap = IM.fromList vidPairs
                          wrapLocs :: forall mCur. [HoistedReduce] -> RawExpr mCur b
                          wrapLocs [] =
                            unsafeBinderAtId @IxR @mCur rvId $ \rv' ->
                              mkReduce mon rSh rv' (retypeAndRenameExpr vidMap body2)
                          wrapLocs (HoistedReduce oldV (rMon :: MonoidSpec r0) locSh locV locB locPre locGs : moreReds) =
                            let newV = IM.findWithDefault oldV oldV vidMap
                                withPre :: forall mPre. [HoistedLet] -> RawExpr mPre r0
                                withPre [] =
                                  let redE =
                                        unsafeBinderAtId @IxR @mPre locV $ \bLocV ->
                                          mkReduce rMon locSh bLocV (retypeAndRenameExpr vidMap locB)
                                   in foldr
                                        (\g acc -> mkIf (retypeAndRenameExpr vidMap g) acc (sinkClosedExpr (msEmpty rMon)))
                                        redE
                                        locGs
                                withPre (HoistedLet lv lr : restPre) =
                                  unsafeBinderAtId @ScR @mPre lv $ \bLv ->
                                    mkLet bLv (retypeAndRenameExpr vidMap lr) (withPre restPre)
                             in unsafeBinderAtId @ScR @mCur newV $ \bNew ->
                                  mkLet bNew (withPre locPre) (wrapLocs moreReds)
                      pure (wrapLocs locReds)
                else pure (mkReduce mon rSh rv body1)
      EUnOp _ op x -> mkUnOp op <$> go sc blockedIx invVars invLets guards x
      EBinOp _ op x y -> mkBinOp op <$> go sc blockedIx invVars invLets guards x <*> go sc blockedIx invVars invLets guards y
      ECmp _ op x y -> mkCmp op <$> go sc blockedIx invVars invLets guards x <*> go sc blockedIx invVars invLets guards y
      ESelect _ c t f ->
        mkSelect
          <$> go sc blockedIx invVars invLets guards c
          <*> go sc blockedIx invVars invLets guards t
          <*> go sc blockedIx invVars invLets guards f
      EIf _ c t f -> do
        c' <- go sc blockedIx invVars invLets guards c
        if isDomainPartitionCond c'
          then mkIf c' <$> go sc blockedIx invVars invLets guards t <*> go sc blockedIx invVars invLets guards f
          else
            if exprIsInvariant blockedIx invVars c'
              then
                mkIf c'
                  <$> go sc blockedIx invVars invLets (c' : guards) t
                  <*> go sc blockedIx invVars invLets (mkUnOp UNot c' : guards) f
              else pure (mkIf c' t f)
      ELet _ b rhs body -> case binderExt b of
        Ext -> do
          rhs' <- go sc blockedIx invVars invLets guards rhs
          let vid = binderId b
              sc1 = extendScope sc b
              guards1 = map sinkExpr guards
          if exprIsInvariant blockedIx invVars rhs'
            then do
              let invVars' = IS.insert vid invVars
                  invLets' = (vid, ScopedLet vid (sinkExpr rhs')) : sinkScopedLets (filter ((/= vid) . fst) invLets)
              mkLet b rhs' <$> withDistinctExt (binderExt b) (go sc1 blockedIx invVars' invLets' guards1 body)
            else do
              let invVars' = IS.delete vid invVars
                  invLets' = sinkScopedLets (filter ((/= vid) . fst) invLets)
              mkLet b rhs' <$> withDistinctExt (binderExt b) (go sc1 blockedIx invVars' invLets' guards1 body)
      ECast _ x -> mkCast <$> go sc blockedIx invVars invLets guards x
      ERealPart _ x -> mkRealPart <$> go sc blockedIx invVars invLets guards x
      EImagPart _ x -> mkImagPart <$> go sc blockedIx invVars invLets guards x
      EMkComplex _ r i -> mkMkComplex <$> go sc blockedIx invVars invLets guards r <*> go sc blockedIx invVars invLets guards i
      EScalarPrim _ sp args -> mkScalarPrim sp <$> goH sc blockedIx invVars invLets guards args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go sc blockedIx invVars invLets guards x
      _ -> pure expr

    initBlockedIx = if outerIxVar >= 0 then IS.singleton outerIxVar else IS.empty

    retypeAndRenameExpr :: forall i o c. IM.IntMap Int -> RawExpr i c -> RawExpr o c
    retypeAndRenameExpr mp = goR mp
      where
        goRIx :: forall i0 o0 k. IM.IntMap Int -> RawIx i0 k -> RawIx o0 k
        goRIx m = \case
          RIxVar v s -> RIxVar (unsafeNameInScope (nameId v)) s
          RIxConst c s -> RIxConst c s
          RIxPair a b -> RIxPair (goRIx m a) (goRIx m b)
          RIxFst p -> RIxFst (goRIx m p)
          RIxSnd p -> RIxSnd (goRIx m p)
          RIxInL s a -> RIxInL s (goRIx m a)
          RIxInR s b -> RIxInR s (goRIx m b)
          RIxTag p a -> RIxTag p (goRIx m a)
          RIxUntag a -> RIxUntag (goRIx m a)
          RIxApplyIso iso a -> RIxApplyIso iso (goRIx m a)
          RIxApplyPrism pr a -> RIxApplyPrism pr (goRIx m a)
          RIxFromOrd s e -> RIxFromOrd s (goR m e)
        goRH :: forall i0 o0 ts. IM.IntMap Int -> HExprArgs i0 ts -> HExprArgs o0 ts
        goRH _ HANil = HANil
        goRH m (HACons e r) = HACons (goR m e) (goRH m r)
        goR :: forall i0 o0 d. IM.IntMap Int -> RawExpr i0 d -> RawExpr o0 d
        goR m = \case
          ELit _ v -> mkLit v
          EScalarVar _ v nm ->
            let vid = nameId v
                vid' = IM.findWithDefault vid vid m
             in mkScalarVar (unsafeNameInScope vid') nm
          EOrd _ ix -> mkOrd (goRIx m ix)
          EShapeSize d s -> EShapeSize d s
          EUnOp _ op x -> mkUnOp op (goR m x)
          EBinOp _ op x y -> mkBinOp op (goR m x) (goR m y)
          ECmp _ op x y -> mkCmp op (goR m x) (goR m y)
          ESelect _ c t f -> mkSelect (goR m c) (goR m t) (goR m f)
          EIf _ c t f -> mkIf (goR m c) (goR m t) (goR m f)
          ELet _ b r body ->
            let vid = binderId b
             in unsafeBinderAtId @ScR @o0 vid $ \b' ->
                  mkLet b' (goR m r) (goR (IM.delete vid m) body)
          ECast _ x -> mkCast (goR m x)
          ERealPart _ x -> mkRealPart (goR m x)
          EImagPart _ x -> mkImagPart (goR m x)
          EMkComplex _ r i -> mkMkComplex (goR m r) (goR m i)
          EIndex _ nd ix -> mkIndex (retypeClosedNode nd) (goRIx m ix)
          EReduce _ mon s rv body ->
            unsafeBinderAtId @IxR @o0 (binderId rv) $ \rv' ->
              mkReduce mon s rv' (goR m body)
          EScalarPrim _ sp args -> mkScalarPrim sp (goRH m args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (goR m x)
          EReadSTRef d rid -> EReadSTRef d (unsafeNameInScope (nameId rid))
          EReadMTab d tid sh ix -> EReadMTab d (unsafeNameInScope (nameId tid)) sh (goRIx m ix)
          EGuardedAffine _ aff ix dv body ->
            unsafeBinderAtId @IxR @o0 (binderId dv) $ \dv' ->
              mkGuardedAffine aff (goRIx m ix) dv' (goR m body)
          ERunSTScalar d (STProgram stms (RawExprS r)) ->
            case dExtRefl @o0 of
              Ext -> ERunSTScalar d (STProgram @_ @o0 (map (retypeST m) stms) (RawExprS (goR m r)))

        retypeClosedNode :: forall i0 o0 j d. RawNode i0 j d -> RawNode o0 j d
        retypeClosedNode = \case
          NInput d nm sh -> NInput d nm sh
          NReindex d mo inner -> NReindex d mo (retypeClosedNode inner)
          NAnnotate d at inner -> NAnnotate d at (retypeClosedNode inner)
          nd -> error ("retypeAndRenameExpr: unexpected non-buffer RawNode inside hoisted reduce: " <> show (rawNodeDigest nd))

        retypeSlice :: forall i0 o0 d. IM.IntMap Int -> STMTabSlice i0 d -> STMTabSlice o0 d
        retypeSlice m sl =
          sl
            { smsTabId = unsafeNameInScope (nameId (smsTabId sl)),
              smsRowOff = goR m (smsRowOff sl),
              smsColOff = goR m (smsColOff sl),
              smsRows = goR m (smsRows sl),
              smsCols = goR m (smsCols sl),
              smsRowStride = goR m (smsRowStride sl)
            }

        retypeST :: forall i0 o0. IM.IntMap Int -> STStmt i0 -> STStmt o0
        retypeST m = \case
          STNewRef rid e -> STNewRef (unsafeNameInScope (nameId rid)) (goR m e)
          STWriteRef rid e -> STWriteRef (unsafeNameInScope (nameId rid)) (goR m e)
          STNewMTab tid sh nd -> STNewMTab (unsafeNameInScope (nameId tid)) sh (retypeClosedNode nd)
          STWriteMTab tid sh ix e -> STWriteMTab (unsafeNameInScope (nameId tid)) sh (goRIx m ix) (goR m e)
          STAtomicAddMTab tid sh ix e -> STAtomicAddMTab (unsafeNameInScope (nameId tid)) sh (goRIx m ix) (goR m e)
          STFor sh b body -> unsafeBinderAtId @IxR @o0 (binderId b) $ \b' -> STFor sh b' (map (retypeST m) body)
          STWhile c body -> STWhile (goR m c) (map (retypeST m) body)
          STWhen c body -> STWhen (goR m c) (map (retypeST m) body)
          STParFor sh b body -> unsafeBinderAtId @IxR @o0 (binderId b) $ \b' -> STParFor sh b' (map (retypeST m) body)
          STReduce mon sh b body rid ->
            unsafeBinderAtId @IxR @o0 (binderId b) $ \b' ->
              STReduce mon sh b' (goR m body) (unsafeNameInScope (nameId rid))
          STContractUpdate sr mode sA sB sC tri ->
            STContractUpdate sr mode (retypeSlice m sA) (retypeSlice m sB) (retypeSlice m sC) tri

-- | Hoist loop-invariant 'EReduce' subexpressions (size >= 16) out of an
-- expression with alpha-canonicalized CSE, invariant 'ELet' tracking,
-- small-domain partition 'EIf' traversal, and guarded invariant 'EIf' hoisting.
hoistExprInvariantReduces ::
  forall n a.
  (TensorScalar a) =>
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  RawExpr n a ->
  ([HoistedReduce], RawExpr n a)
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
  forall l.
  DimEnv ->
  Int -> -- outer loop ixVar (-1 if none / scalar domain)
  Int -> -- outer loop element count
  [SomeClusterBinding l] ->
  ([HoistedReduce], [SomeClusterBinding l])
hoistBindingsInvariantReduces dEnv outerIxVar outerElems bs =
  if not (bindingsHaveBigReduce dEnv 16 bs)
    then ([], bs)
    else
      let (bs', (_, revReds, _)) = runState (goBs IS.empty [] bs) (-100001 :: Int, [], Map.empty)
       in (reverse revReds, bs')
  where
    goBs :: IS.IntSet -> [(Int, ScopedLet l)] -> [SomeClusterBinding l] -> State HoistState [SomeClusterBinding l]
    goBs _ _ [] = pure []
    goBs invVars invLets (SomeClusterBinding dig sVar isMan sh lay expr : rest) = do
      expr' <- hoistExprInState dEnv outerIxVar outerElems invVars invLets expr
      (_, revReds, _) <- gets id
      let sv = nameId sVar
          hoistedVids = IS.fromList [vid | HoistedReduce vid _ _ _ _ _ _ <- revReds]
          invVars0 = invVars <> hoistedVids
          (invVarsNext, invLetsNext) =
            if outerIxVar == -1 && exprPureForHoistLet expr'
              then (IS.insert sv invVars0, (sv, ScopedLet sv expr') : filter ((/= sv) . fst) invLets)
              else (IS.delete sv invVars0, filter ((/= sv) . fst) invLets)
      rest' <- goBs invVarsNext invLetsNext rest
      pure (SomeClusterBinding dig sVar isMan sh lay expr' : rest')

    exprPureForHoistLet :: forall m t. RawExpr m t -> Bool
    exprPureForHoistLet = goP
      where
        goPH :: forall k0 ts. HExprArgs k0 ts -> Bool
        goPH HANil = True
        goPH (HACons e r) = goP e && goPH r
        goP :: forall k0 c. RawExpr k0 c -> Bool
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
  forall n a.
  (TensorScalar a) =>
  Set.Set Digest ->
  Int ->
  Int ->
  RawExpr n a ->
  ([HoistedLet], RawExpr n a)
hoistExprInvariantScalars writtenDigs outerIxVar outerElems rootExpr
  | outerIxVar < 0 || outerElems < 2 = ([], rootExpr)
  | otherwise =
      let maxV = max outerIxVar (maxVarInExprCore rootExpr)
          sc0 :: Scope n
          sc0 = unsafeAdvanceScope (case dExtFromVoid @n of Ext -> sinkScope emptyScope) (maxV + 1)
          (expr', (_, revLets, _)) =
            withDistinctExt (dExtFromVoid @n) $
              runState (hoistScalarExprInState writtenDigs outerIxVar sc0 rootExpr) (-200001 :: Int, [], Map.empty)
       in (reverse revLets, expr')

-- | Hoist loop-invariant pure scalar subexpressions across all fused bindings
-- in a 'ClusterFor', deduplicating identical hoisted expressions across siblings.
hoistBindingsInvariantScalars ::
  forall l.
  Set.Set Digest ->
  Int ->
  Int ->
  [SomeClusterBinding l] ->
  ([HoistedLet], [SomeClusterBinding l])
hoistBindingsInvariantScalars writtenDigs outerIxVar outerElems bs
  | outerIxVar < 0 || outerElems < 2 = ([], bs)
  | otherwise =
      let maxV =
            foldl'
              (\acc (SomeClusterBinding _ sv _ _ _ e) -> max acc (max (nameId sv) (maxVarInExprCore e)))
              outerIxVar
              bs
          sc0 :: Scope l
          sc0 = unsafeAdvanceScope (case dExtFromVoid @l of Ext -> sinkScope emptyScope) (maxV + 1)
          (bs', (_, revLets, _)) =
            withDistinctExt (dExtFromVoid @l) $
              runState
                ( mapM
                    ( \(SomeClusterBinding dig sVar isMan sh lay expr) -> do
                        expr' <- hoistScalarExprInState writtenDigs outerIxVar sc0 expr
                        pure (SomeClusterBinding dig sVar isMan sh lay expr')
                    )
                    bs
                )
                (-200001 :: Int, [], Map.empty)
       in (reverse revLets, bs')

type ScalarHoistState = (Int, [HoistedLet], Map.Map Digest Int)

hoistScalarExprInState ::
  forall n a.
  (Distinct n, TensorScalar a) =>
  Set.Set Digest ->
  Int ->
  Scope n ->
  RawExpr n a ->
  State ScalarHoistState (RawExpr n a)
hoistScalarExprInState writtenDigs outerIxVar = go
  where
    isExpensiveUn :: ScalarUnOp c -> Bool
    isExpensiveUn = \case
      UNeg -> False
      UAbs -> False
      UNot -> False
      UConj -> False
      _ -> True

    isTrivAtom :: forall m c. RawExpr m c -> Bool
    isTrivAtom = \case
      ELit {} -> True
      EScalarVar {} -> True
      EShapeSize {} -> True
      EOrd _ (RIxConst {}) -> True
      _ -> False

    -- Strictly O(1) budget-bounded check for hoist-worthy work.
    worthBudget :: forall m c. Int -> RawExpr m c -> Int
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

    isWorthHoist :: forall m c. RawExpr m c -> Bool
    isWorthHoist e = not (isTrivAtom e) && worthBudget 3 e <= 0

    ixIsInv :: forall m k. IS.IntSet -> RawIx m k -> Bool
    ixIsInv locSc = \case
      RIxVar v _ -> nameId v /= outerIxVar
      RIxConst {} -> True
      RIxPair a b -> ixIsInv locSc a && ixIsInv locSc b
      RIxFst p -> ixIsInv locSc p
      RIxSnd p -> ixIsInv locSc p
      RIxInL _ x -> ixIsInv locSc x
      RIxInR _ x -> ixIsInv locSc x
      RIxTag _ x -> ixIsInv locSc x
      RIxUntag x -> ixIsInv locSc x
      RIxApplyIso _ x -> ixIsInv locSc x
      RIxApplyPrism _ x -> ixIsInv locSc x
      RIxFromOrd _ e -> exprIsInv locSc e

    hArgsInv :: forall m ts. IS.IntSet -> HExprArgs m ts -> Bool
    hArgsInv _ HANil = True
    hArgsInv locSc (HACons e rest) = exprIsInv locSc e && hArgsInv locSc rest

    exprIsInv :: forall m c. IS.IntSet -> RawExpr m c -> Bool
    exprIsInv locSc = \case
      ELit {} -> True
      EScalarVar _ v _ ->
        let vid = nameId v
         in vid <= -100001 || IS.member vid locSc
      EOrd _ ix -> ixIsInv locSc ix
      EShapeSize {} -> True
      EUnOp _ _ x -> exprIsInv locSc x
      EBinOp _ _ x y -> exprIsInv locSc x && exprIsInv locSc y
      ECmp _ _ x y -> exprIsInv locSc x && exprIsInv locSc y
      ESelect _ c t f -> exprIsInv locSc c && exprIsInv locSc t && exprIsInv locSc f
      EIf _ c t f -> exprIsInv locSc c && exprIsInv locSc t && exprIsInv locSc f
      ELet _ b rhs body -> exprIsInv locSc rhs && exprIsInv (IS.insert (binderId b) locSc) body
      ECast _ x -> exprIsInv locSc x
      ERealPart _ x -> exprIsInv locSc x
      EImagPart _ x -> exprIsInv locSc x
      EMkComplex _ r i -> exprIsInv locSc r && exprIsInv locSc i
      EIndex _ nd ix -> not (Set.member (rawNodeDigest nd) writtenDigs) && ixIsInv locSc ix
      EReduce {} -> False
      EScalarPrim _ _ args -> hArgsInv locSc args
      EAnnotate _ _ x -> exprIsInv locSc x
      EReadSTRef {} -> False
      EReadMTab {} -> False
      ERunSTScalar {} -> False
      EGuardedAffine {} -> False

    hoistExpr :: forall m c. (TensorScalar c) => RawExpr m c -> State ScalarHoistState Int
    hoistExpr e = do
      let dig = rawExprDigest e
      (_, _, dm) <- gets id
      case Map.lookup dig dm of
        Just vid -> pure vid
        Nothing -> do
          vid <- gets (\(nxt, _, _) -> nxt)
          modify' (\(nxt, ls, m) -> (nxt - 1, HoistedLet vid e : ls, Map.insert dig vid m))
          pure vid

    goIx :: forall m k. (Distinct m) => Scope m -> RawIx m k -> State ScalarHoistState (RawIx m k)
    goIx sc = \case
      RIxPair a b -> RIxPair <$> goIx sc a <*> goIx sc b
      RIxFst p -> RIxFst <$> goIx sc p
      RIxSnd p -> RIxSnd <$> goIx sc p
      RIxInL s x -> RIxInL s <$> goIx sc x
      RIxInR s x -> RIxInR s <$> goIx sc x
      RIxTag p x -> RIxTag p <$> goIx sc x
      RIxUntag x -> RIxUntag <$> goIx sc x
      RIxApplyIso iso x -> RIxApplyIso iso <$> goIx sc x
      RIxApplyPrism pr x -> RIxApplyPrism pr <$> goIx sc x
      RIxFromOrd s e -> RIxFromOrd s <$> go sc e
      other -> pure other

    goH :: forall m ts. (Distinct m) => Scope m -> HExprArgs m ts -> State ScalarHoistState (HExprArgs m ts)
    goH _ HANil = pure HANil
    goH sc (HACons e rest) = HACons <$> go sc e <*> goH sc rest

    go :: forall m c. (Distinct m, TensorScalar c) => Scope m -> RawExpr m c -> State ScalarHoistState (RawExpr m c)
    go sc expr
      | exprIsInv IS.empty expr && isWorthHoist expr = do
          vid <- hoistExpr expr
          pure (mkScalarVar (unsafeNameInScope vid) "licm")
      | otherwise = case expr of
          e@(EScalarVar {}) -> pure e
          ELet _ b (rhs :: RawExpr m r) body ->
            if exprIsInv IS.empty rhs
              then
                if isWorthHoist rhs
                  then do
                    hVid <- hoistExpr rhs
                    go sc (substSingleSc sc b (mkScalarVar @r (unsafeNameInScope hVid) "licm") body)
                  else case rhs of
                    EScalarVar _ oldV nm
                      | nameId oldV <= -100001 ->
                          go sc (substSingleSc sc b (mkScalarVar @r oldV nm) body)
                    _ -> do
                      rhs' <- go sc rhs
                      body' <- withDistinctExt (binderExt b) (go (extendScope sc b) body)
                      pure (mkLet b rhs' body')
              else do
                rhs' <- go sc rhs
                body' <- withDistinctExt (binderExt b) (go (extendScope sc b) body)
                pure (mkLet b rhs' body')
          -- Never hoist out of variant EIf branches or EGuardedAffine body!
          EIf _ c t f -> do
            c' <- go sc c
            pure (mkIf c' t f)
          EGuardedAffine _ aff ix dv body -> do
            ix' <- goIx sc ix
            pure (mkGuardedAffine aff ix' dv body)
          EReduce {} -> pure expr
          EOrd _ ix -> mkOrd <$> goIx sc ix
          EUnOp _ op x -> mkUnOp op <$> go sc x
          EBinOp _ op x y -> mkBinOp op <$> go sc x <*> go sc y
          ECmp _ op x y -> mkCmp op <$> go sc x <*> go sc y
          ESelect _ c t f -> mkSelect <$> go sc c <*> go sc t <*> go sc f
          ECast _ x -> mkCast <$> go sc x
          ERealPart _ x -> mkRealPart <$> go sc x
          EImagPart _ x -> mkImagPart <$> go sc x
          EMkComplex _ r i -> mkMkComplex <$> go sc r <*> go sc i
          EIndex _ nd ix -> mkIndex nd <$> goIx sc ix
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH sc args
          EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go sc x
          _ -> pure expr

-- | Return 'True' if an expression contains a branch ('EIf' or 'ESelect'),
-- e.g. binary-search decision trees emitted by 'tabFromList'.
exprHasBranch :: forall n a. RawExpr n a -> Bool
exprHasBranch = go
  where
    go :: forall m b. RawExpr m b -> Bool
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
  forall n a.
  (TensorScalar a) =>
  DimEnv ->
  Int ->
  Int ->
  RawExpr n a ->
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

    evalIxC :: forall m k. IM.IntMap (SomeExp Identity) -> Int64 -> RawIx m k -> Maybe Int64
    evalIxC sc k = \case
      RIxVar v _ -> if nameId v == ixVar then Just k else Nothing
      RIxConst c _ -> Just (fromIntegral c)
      RIxPair a b -> do
        oa <- evalIxC sc k a
        ob <- evalIxC sc k b
        let sb = fromIntegral (sixEvalSize dEnv (rawIxShape b)) :: Int64
        pure (oa * sb + ob)
      RIxFst p -> do
        op <- evalIxC sc k p
        case rawIxShape p of
          SIxProd _ sb ->
            let nB = fromIntegral (sixEvalSize dEnv sb) :: Int64
             in if nB > 0 then Just (op `quot` nB) else Nothing
      RIxSnd p -> do
        op <- evalIxC sc k p
        case rawIxShape p of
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

    evalC :: forall m b. (TensorScalar b) => IM.IntMap (SomeExp Identity) -> Int64 -> RawExpr m b -> Maybe b
    evalC sc k = \case
      ELit _ v -> Just v
      EScalarVar _ vid _ ->
        case IM.lookup (nameId vid) sc of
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
        evalC (IM.insert (binderId vid) (SomeExp (Identity vr)) sc) k body
      ECast _ (x :: RawExpr m src) -> do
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
exprTestsIxZero :: forall n a. Int -> RawExpr n a -> Bool
exprTestsIxZero ixVar = go
  where
    isIxOrd :: forall m b. RawExpr m b -> Bool
    isIxOrd (EOrd _ (RIxVar v _)) = nameId v == ixVar
    isIxOrd (EAnnotate _ _ x) = isIxOrd x
    isIxOrd _ = False

    isZeroInt64 :: forall m b. RawExpr m b -> Bool
    isZeroInt64 (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = v == 0
    isZeroInt64 (EAnnotate _ _ x) = isZeroInt64 x
    isZeroInt64 _ = False

    isOneInt64 :: forall m b. RawExpr m b -> Bool
    isOneInt64 (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = v == 1
    isOneInt64 (EAnnotate _ _ x) = isOneInt64 x
    isOneInt64 _ = False

    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

    go :: forall m b. RawExpr m b -> Bool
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

bindingsTestIxZero :: Int -> [SomeClusterBinding l] -> Bool
bindingsTestIxZero ixVar = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprTestsIxZero ixVar e)

-- | Specialize an expression for either @ixVar == 0@ (@isZero = True@) or
-- @ixVar >= 1@ (@isZero = False@), folding @i == 0@ / @i > 0@ comparisons,
-- constant 'ELet' booleans, and dead 'EIf'/'ESelect' branches.
peelIxZeroExpr :: forall n a. Int -> Bool -> RawExpr n a -> RawExpr n a
peelIxZeroExpr ixVar isZero rootExpr =
  let maxV = max (max 0 ixVar) (maxVarInExprCore rootExpr)
      sc0 :: Scope n
      sc0 = unsafeAdvanceScope (case dExtFromVoid @n of Ext -> sinkScope emptyScope) (maxV + 1)
   in withDistinctExt (dExtFromVoid @n) (go sc0 rootExpr)
  where
    isIxOrd :: forall m b. RawExpr m b -> Bool
    isIxOrd (EOrd _ (RIxVar v _)) = nameId v == ixVar
    isIxOrd (EAnnotate _ _ x) = isIxOrd x
    isIxOrd _ = False

    asInt64Lit :: forall m b. RawExpr m b -> Maybe Int64
    asInt64Lit (ELit _ (v :: c)) | Just Refl <- eqT @c @Int64 = Just v
    asInt64Lit (EAnnotate _ _ x) = asInt64Lit x
    asInt64Lit _ = Nothing

    asBoolLit :: forall m. RawExpr m Bool -> Maybe Bool
    asBoolLit (ELit _ b) = Just b
    asBoolLit (EAnnotate _ _ x) = asBoolLit x
    asBoolLit _ = Nothing

    goIx :: forall m k. (Distinct m) => Scope m -> RawIx m k -> RawIx m k
    goIx sc = \case
      RIxVar v sh | isZero && nameId v == ixVar -> RIxConst 0 sh
      RIxPair a b -> RIxPair (goIx sc a) (goIx sc b)
      RIxFst p -> RIxFst (goIx sc p)
      RIxSnd p -> RIxSnd (goIx sc p)
      RIxInL s a -> RIxInL s (goIx sc a)
      RIxInR s b -> RIxInR s (goIx sc b)
      RIxTag p a -> RIxTag p (goIx sc a)
      RIxUntag a -> RIxUntag (goIx sc a)
      RIxApplyIso iso a -> RIxApplyIso iso (goIx sc a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx sc a)
      RIxFromOrd s e -> RIxFromOrd s (go sc e)
      other -> other

    goH :: forall m ts. (Distinct m) => Scope m -> HExprArgs m ts -> HExprArgs m ts
    goH _ HANil = HANil
    goH sc (HACons e r) = HACons (go sc e) (goH sc r)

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

    go :: forall m b. (Distinct m) => Scope m -> RawExpr m b -> RawExpr m b
    go sc expr = case expr of
      EOrd _ (RIxVar v _) | isZero && nameId v == ixVar -> mkLit (0 :: Int64)
      EOrd _ ix -> mkOrd (goIx sc ix)
      ECmp _ op x y ->
        let x' = go sc x
            y' = go sc y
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
        let x' = go sc x
         in case asBoolLit x' of
              Just bv -> mkLit (not bv)
              Nothing -> mkUnOp UNot x'
      EUnOp _ op x -> mkUnOp op (go sc x)
      EBinOp _ BAnd x y ->
        let x' = go sc x
            y' = go sc y
         in case (asBoolLit x', asBoolLit y') of
              (Just False, _) -> mkLit False
              (_, Just False) -> mkLit False
              (Just True, _) -> y'
              (_, Just True) -> x'
              _ -> mkBinOp BAnd x' y'
      EBinOp _ BOr x y ->
        let x' = go sc x
            y' = go sc y
         in case (asBoolLit x', asBoolLit y') of
              (Just True, _) -> mkLit True
              (_, Just True) -> mkLit True
              (Just False, _) -> y'
              (_, Just False) -> x'
              _ -> mkBinOp BOr x' y'
      EBinOp _ op x y -> mkBinOp op (go sc x) (go sc y)
      ESelect _ c t f ->
        let c' = go sc c
         in case asBoolLit c' of
              Just True -> go sc t
              Just False -> go sc f
              Nothing -> mkSelect c' (go sc t) (go sc f)
      EIf _ c t f ->
        let c' = go sc c
         in case asBoolLit c' of
              Just True -> go sc t
              Just False -> go sc f
              Nothing -> mkIf c' (go sc t) (go sc f)
      ELet _ b (rhs :: RawExpr m r) body ->
        let rhs' = go sc rhs
         in case (eqT @r @Bool, rhs') of
              (Just Refl, ELit _ bv) -> go sc (substSingleSc sc b (mkLit bv) body)
              _ -> mkLet b rhs' (withDistinctExt (binderExt b) (go (extendScope sc b) body))
      ECast _ x -> mkCast (go sc x)
      ERealPart _ x -> mkRealPart (go sc x)
      EImagPart _ x -> mkImagPart (go sc x)
      EMkComplex _ r i -> mkMkComplex (go sc r) (go sc i)
      EIndex _ nd ix -> mkIndex nd (goIx sc ix)
      EReduce _ mon sh rv body ->
        if binderId rv == ixVar
          then expr
          else mkReduce mon sh rv (withDistinctExt (binderExt rv) (go (extendScope sc rv) body))
      EScalarPrim _ sp args -> mkScalarPrim sp (goH sc args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (go sc x)
      EGuardedAffine _ aff ix dv body ->
        mkGuardedAffine
          aff
          (goIx sc ix)
          dv
          (if binderId dv == ixVar then body else withDistinctExt (binderExt dv) (go (extendScope sc dv) body))
      _ -> expr

peelIxZeroBindings :: Int -> Bool -> [SomeClusterBinding l] -> [SomeClusterBinding l]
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
nodeLayoutInfo :: LowerEnv m e -> RawNode n i a -> Maybe (TensorLayout, [Int])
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
  forall n i a m e.
  (CmdJanus m e, ExpPair e, TensorScalar a) =>
  LowerEnv m e ->
  RawNode n i a ->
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
      leAliases = emptyDigestAliases,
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
compileMonoidCombine dEnv ms@(MonoidSpec {msCombine = combE, msShareLhs = shareL, msShareRhs = shareR}) =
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
            combE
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

-- | Atomically add @val@ to @ptr[ord]@ for any numeric 'TensorScalar' using
-- hardware/portable atomic add ('atomicAddPtr' / 'atomicAddComplex').
atomicAddScalarElemE ::
  forall a m e.
  (CmdJanus m e, CmdAtomicAll m e, TensorScalar a) =>
  e (Ptr a) ->
  e Int64 ->
  e a ->
  m ()
atomicAddScalarElemE basePtr ord val =
  withJanusType @a @e $
    let ptr = ptrIndex basePtr ord
     in case () of
          ()
            | Just Refl <- eqT @a @Float -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @Double -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @Int32 -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @Int64 -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @Word32 -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @Word64 -> atomicAddPtr ptr val >> pure ()
            | Just Refl <- eqT @a @(Complex Float) -> atomicAddComplex @Float ptr val
            | Just Refl <- eqT @a @(Complex Double) -> atomicAddComplex @Double ptr val
            | otherwise -> do
                old <- peekElemOff basePtr ord
                pokeElemOff basePtr (scalarAddE old val) ord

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
{-# SPECIALIZE compileClusterBindings :: LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> (r -> Identity Int64) -> [SomeClusterBinding l] -> (r -> IO ()) #-}
compileClusterBindings ::
  forall l m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  (r -> e Int64) ->
  [SomeClusterBinding l] ->
  (r -> m ())
compileClusterBindings _ _ _ _ [] = \_ -> pure ()
compileClusterBindings env dynIx dynSc getIdx (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l b) : rest) =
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
                !dynSc' = IM.insert (nameId sVar) (SomeDynVal sfSnd) (IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc)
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
  forall l m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  e Int64 ->
  [SomeClusterBinding l] ->
  m (LowerEnv m e)
evalClusterBindings env _ [] = pure env
evalClusterBindings env idx (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l b) : rest) =
  withJanusType @b @e $ do
    val <- evalExprE env expr
    when isMan $
      writeDigestElemE @b env dig val idx
    let env' = env {leScalarVars = IM.insert (nameId sVar) (SomeExp val) (leScalarVars env)}
    evalClusterBindings env' idx rest

-- | Bind all row-local L1\/@__shared__@ buffers of a 'ClusterRowLocal' into
-- @leSTMTabs@ as typed pointers offset from the base byte buffer @rawBuf@.
bindRowLocalMTabs ::
  forall l inner m e.
  (ExpJanus e) =>
  SIx inner ->
  e (Ptr Word8) ->
  Map.Map Digest (RowLocalBufSpec l) ->
  LowerEnv m e ->
  LowerEnv m e
bindRowLocalMTabs innerSh rawBuf localBufs env =
  withJanusType @Word8 @e $
    let addBuf acc (RowLocalBufSpec (_ :: Proxy bA) tabId byteOff) =
          withJanusType @bA @e $
            let pBytes = if byteOff == 0 then rawBuf else ptrAdd rawBuf (fromIntegral byteOff)
                pTyped :: e (Ptr bA)
                pTyped = fromVoidPtr (toVoidPtr pBytes)
             in IM.insert (nameId tabId) (SomeMTabPtr innerSh pTyped) acc
     in env {leSTMTabs = foldl' addBuf (leSTMTabs env) (Map.elems localBufs)}

-- | Staged multi-binding emitter for one step of a 'ClusterRowLocal': writes
-- internal intermediates to their row-local L1\/@__shared__@ buffer at @getCol@
-- and live global outputs via 'writeDigestElemE' at @getGlobalOrd@.
{-# INLINABLE compileRowLocalBindings #-}
compileRowLocalBindings ::
  forall l m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  (r -> e Int64) -> -- global flat ordinal (r * innerDim + c)
  (r -> e Int64) -> -- local column ordinal c in [0, innerDim)
  Map.Map Digest (RowLocalBufSpec l) ->
  Map.Map Digest (Int, Int) ->
  [SomeClusterBinding l] ->
  (r -> m ())
compileRowLocalBindings _ _ _ _ _ _ _ [] = \_ -> pure ()
compileRowLocalBindings env dynIx dynSc getGlob getCol localBufs globalOuts (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l b) : rest) =
  withJanusType @b @e $
    let !cExpr = compileExprGo env dynIx dynSc expr
        !writeLocal =
          if isMan
            then case Map.lookup dig localBufs of
              Just (RowLocalBufSpec (_ :: Proxy pA) tabId _)
                | Just Refl <- eqT @b @pA ->
                    let !locPtr = lookupMTabPtr @b env (nameId tabId)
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
                (IM.insert (nameId sVar) (SomeDynVal sfSnd) (IM.map (\(SomeDynVal fn) -> SomeDynVal (fn . sfFst)) dynSc))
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
    sthAtomicAddMTab ::
      forall b.
      (TensorScalar b) =>
      e (Ptr b) ->
      e Int64 ->
      e b ->
      m (),
    sthParFor ::
      forall n i.
      e (Ptr Word8) ->
      Int ->
      LowerEnv m e ->
      IM.IntMap SomeSTInit ->
      SIx i ->
      Int ->
      [STStmt n] ->
      m (),
    sthReduce ::
      forall n i a.
      (TensorScalar a) =>
      MonoidSpec a ->
      SIx i ->
      Int ->
      RawExpr n a ->
      Int ->
      LowerEnv m e ->
      m (),
    sthContractUpdate ::
      forall n sr a.
      (TensorSemiring sr a) =>
      Proxy sr ->
      STUpdateMode ->
      STMTabSlice n a ->
      STMTabSlice n a ->
      STMTabSlice n a ->
      STTriMask ->
      LowerEnv m e ->
      m ()
  }

-- | Detect whether a 'TensorST' statement block uses structured parallel
-- constructs ('STParFor', 'STReduce', or 'STContractUpdate').
stStmtsHasParallel :: forall n. [STStmt n] -> Bool
stStmtsHasParallel = any go
  where
    go :: forall m. STStmt m -> Bool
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

-- | Evaluate a constant integer 'RawExpr' under a 'DimEnv', if statically known.
evalStaticIntExprST :: DimEnv -> RawExpr n Int64 -> Maybe Int
evalStaticIntExprST dEnv = \case
  ELit _ n -> Just (fromIntegral n)
  EShapeSize _ s -> Just (sixEvalSize dEnv s)
  EAnnotate _ _ inner -> evalStaticIntExprST dEnv inner
  EBinOp _ BAdd x y -> (+) <$> evalStaticIntExprST dEnv x <*> evalStaticIntExprST dEnv y
  EBinOp _ BSub x y -> (-) <$> evalStaticIntExprST dEnv x <*> evalStaticIntExprST dEnv y
  EBinOp _ BMul x y -> (*) <$> evalStaticIntExprST dEnv x <*> evalStaticIntExprST dEnv y
  EBinOp _ BQuot x y -> do
    xv <- evalStaticIntExprST dEnv x
    yv <- evalStaticIntExprST dEnv y
    if yv /= 0 then Just (xv `quot` yv) else Nothing
  _ -> Nothing

-- | Collect static element counts and optional 2D @(rows, cols)@ shapes of all
-- 'MTab' allocations inside a 'TensorST' statement block.
collectSTMTabShapes :: forall n. DimEnv -> [STStmt n] -> IM.IntMap (Int, Maybe (Int, Int))
collectSTMTabShapes dEnv = foldl' go IM.empty
  where
    go :: forall m. IM.IntMap (Int, Maybe (Int, Int)) -> STStmt m -> IM.IntMap (Int, Maybe (Int, Int))
    go acc = \case
      STNewMTab tid sh _ ->
        let tot = sixEvalSize dEnv sh
            sh2d = case sh of
              SIxProd sR sC -> Just (sixEvalSize dEnv sR, sixEvalSize dEnv sC)
              _ -> Nothing
         in IM.insert (nameId tid) (tot, sh2d) acc
      STFor _ _ ss -> foldl' go acc ss
      STWhile _ ss -> foldl' go acc ss
      STWhen _ ss -> foldl' go acc ss
      STParFor _ _ ss -> foldl' go acc ss
      _ -> acc

-- | Conservative static upper bounds @(maxM, maxN, maxK)@ for an
-- 'STContractUpdate' given the enclosing 'MTab' shape table.
stContractStaticBounds ::
  DimEnv ->
  IM.IntMap (Int, Maybe (Int, Int)) ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  (Maybe Int, Maybe Int, Maybe Int)
stContractStaticBounds dEnv tabShapes sA _ sC =
  let cShape = IM.lookup (nameId (smsTabId sC)) tabShapes
      aShape = IM.lookup (nameId (smsTabId sA)) tabShapes
      maxM = case evalStaticIntExprST dEnv (smsRows sC) of
        Just m -> Just m
        Nothing -> case cShape of
          Just (_, Just (r, _)) -> Just r
          Just (tot, Nothing) -> Just tot
          Nothing -> Nothing
      maxN = case evalStaticIntExprST dEnv (smsCols sC) of
        Just n -> Just n
        Nothing -> case cShape of
          Just (_, Just (_, c)) -> Just c
          Just (tot, Nothing) -> Just tot
          Nothing -> Nothing
      maxK = case evalStaticIntExprST dEnv (smsCols sA) of
        Just k -> Just k
        Nothing -> case aShape of
          Just (_, Just (r, c)) -> Just (case smsOp sA of STOpNoTrans -> c; _ -> r)
          Just (tot, Nothing) -> Just tot
          Nothing -> Nothing
   in (maxM, maxN, maxK)

-- | Size-aware variant of 'stStmtsHasParallel': returns 'True' only when at
-- least one parallel construct ('STParFor', 'STReduce', 'EReduce', or
-- 'STContractUpdate') can actually execute >= 2 parallel work items (preventing
-- size-1 loops such as @if (tid < 1)@ from entering cooperative CTA mode).
stStmtsHasParallelSized :: forall n. DimEnv -> [STStmt n] -> Bool
stStmtsHasParallelSized dEnv stms0 = goList stms0
  where
    tabShapes = collectSTMTabShapes dEnv stms0
    goList :: forall m. [STStmt m] -> Bool
    goList = any go
    go :: forall m. STStmt m -> Bool
    go = \case
      STParFor sh _ ss -> sixEvalSize dEnv sh >= 2 || goList ss
      STReduce _ sh _ _ _ -> sixEvalSize dEnv sh >= 2
      STNewRef _ (EReduce _ _ sh _ _) -> sixEvalSize dEnv sh >= 2
      STWriteRef _ (EReduce _ _ sh _ _) -> sixEvalSize dEnv sh >= 2
      STContractUpdate _ _ sA sB sC _ ->
        case stContractStaticBounds dEnv tabShapes sA sB sC of
          (Just m, Just n, Just k) -> m * n >= 2 || k >= 2
          _ -> True
      STFor sh _ ss -> sixEvalSize dEnv sh > 0 && goList ss
      STWhile _ ss -> goList ss
      STWhen _ ss -> goList ss
      _ -> False

-- | Attempt to stage a sequence of 'STStmt's that do not allocate new 'TRef's
-- or 'MTab's (nor perform nested 'STParFor'/'STReduce'/'STContractUpdate')
-- into a compiled closure @r -> m ()@ with all 'MTab' pointers, 'TRef'
-- handles, indices, and expressions resolved ONCE outside loops!
{-# INLINABLE compileSimpleSTStmts #-}
{-# SPECIALIZE compileSimpleSTStmts :: (forall b. (TensorScalar b) => Identity (Ptr b) -> Identity Int64 -> Identity b -> IO ()) -> (forall b. (TensorScalar b) => Identity (Ptr b) -> Identity Int64 -> Identity b -> IO ()) -> LowerEnv IO Identity -> IM.IntMap (r -> Identity Int64) -> IM.IntMap (SomeDynVal r Identity) -> [STStmt n] -> Maybe (r -> IO ()) #-}
compileSimpleSTStmts ::
  forall n m e r.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  (forall b. (TensorScalar b) => e (Ptr b) -> e Int64 -> e b -> m ()) ->
  (forall b. (TensorScalar b) => e (Ptr b) -> e Int64 -> e b -> m ()) ->
  LowerEnv m e ->
  IM.IntMap (r -> e Int64) ->
  IM.IntMap (SomeDynVal r e) ->
  [STStmt n] ->
  Maybe (r -> m ())
compileSimpleSTStmts writeMTab atomicAddMTab env dynIx dynSc = goList
  where
    goList :: [STStmt n] -> Maybe (r -> m ())
    goList [] = Just (\_ -> pure ())
    goList [s] = goOne s
    goList (s : ss) = do
      !f1 <- goOne s
      !f2 <- goList ss
      Just (\r -> f1 r >> f2 r)

    goOne :: STStmt n -> Maybe (r -> m ())
    goOne = \case
      STWriteMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $
          let !p = lookupMTabPtr @b env (nameId tid)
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
      STAtomicAddMTab tid _ ix (valE :: RawExpr n b) ->
        withJanusType @b @e $
          let !p = lookupMTabPtr @b env (nameId tid)
              !cIx = compileIxGo env dynIx dynSc ix
              !cVal = compileExprGo env dynIx dynSc valE
           in Just $ case (cIx, cVal) of
                (CEPure fIx, CEPure fVal) -> \r -> atomicAddMTab p (fIx r) (fVal r)
                (CEPure fIx, CEMonadic mVal) -> \r -> do
                  v <- mVal r
                  atomicAddMTab p (fIx r) v
                (CEMonadic mIx, CEPure fVal) -> \r -> do
                  ord <- mIx r
                  atomicAddMTab p ord (fVal r)
                (CEMonadic mIx, CEMonadic mVal) -> \r -> do
                  ord <- mIx r
                  v <- mVal r
                  atomicAddMTab p ord v
      STWriteRef _ (EReduce {}) -> Nothing
      STWriteRef rid (valE :: RawExpr n b) ->
        let ri = nameId rid
         in withJanusType @b @e $
              case IM.lookup ri (leSTRefs env) of
                Just (SomeRef (ref :: Ref m e c)) ->
                  case eqT @b @c of
                    Just Refl ->
                      let !cVal = compileExprGo env dynIx dynSc valE
                       in Just $ case cVal of
                            CEPure fVal -> \r -> writeRef ref (fVal r)
                            CEMonadic mVal -> \r -> mVal r >>= writeRef ref
                    Nothing -> error "compileSimpleSTStmts: STRef type mismatch"
                Nothing -> error ("compileSimpleSTStmts: unbound STRef " <> show ri)
      STWhen cond body -> do
        let !fCond = runCE (compileExprGo env dynIx dynSc cond)
        !fBody <- goList body
        Just (\r -> fCond r >>= \c -> whenM_ c (fBody r))
      STFor sh v body -> do
        let !n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
            !dynIx' = IM.insert (binderId v) sfSnd (IM.map (. sfFst) dynIx)
            !dynSc' = IM.map (\(SomeDynVal g) -> SomeDynVal (g . sfFst)) dynSc
        !fBody <- compileSimpleSTStmts writeMTab atomicAddMTab env dynIx' dynSc' body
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
  forall n i.
  LowerEnv IO Identity ->
  IM.IntMap Int ->
  IM.IntMap (Int, FastSlotKind) ->
  RawIx n i ->
  FastComp FastI
compileFastIx env ixSlots scSlots = go
  where
    dEnv = leDimEnv env
    go :: forall k. RawIx n k -> FastComp FastI
    go = \case
      RIxVar v _ ->
        let vi = nameId v
         in case IM.lookup vi ixSlots of
              Just !(I# slot#) -> pure (\buf# s -> readInt64Array# buf# slot# s)
              Nothing ->
                case IM.lookup vi (leIxVars env) of
                  Just (Identity !(I64# x#)) -> pure (\_ s -> (# s, x# #))
                  Nothing -> fastFail
      RIxConst c _ ->
        let !(I64# vc#) = fromIntegral c
         in pure (\_ s -> (# s, vc# #))
      RIxPair a b -> do
        fa <- go a
        fb <- go b
        let !(I64# sb#) = fromIntegral (sixEvalSize dEnv (rawIxShape b))
        pure $ \buf# s0 ->
          case fa buf# s0 of
            (# s1, oa# #) -> case fb buf# s1 of
              (# s2, ob# #) -> (# s2, plusInt64# (timesInt64# oa# sb#) ob# #)
      RIxFst p ->
        case rawIxShape p of
          SIxProd _ sb -> do
            fp <- go p
            let !(I64# nb#) = fromIntegral (max 1 (sixEvalSize dEnv sb))
            pure $ \buf# s0 ->
              case fp buf# s0 of
                (# s1, op# #) -> (# s1, quotInt64# op# nb# #)
      RIxSnd p ->
        case rawIxShape p of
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
  forall n a.
  LowerEnv IO Identity ->
  IM.IntMap Int ->
  IM.IntMap (Int, FastSlotKind) ->
  RawExpr n a ->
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
    let vi = nameId vid
     in case IM.lookup vi scSlots of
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
            case IM.lookup vi (leScalarVars env) of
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
  ELet _ b rhs body -> do
    let vid = binderId b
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
    case IM.lookup (nameId rid) (leSTRefs env) of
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
    case IM.lookup (nameId tid) (leSTMTabs env) of
      Just (SomeMTabPtr _ (Identity (ptr :: Ptr b)))
        | Just Refl <- eqT @a @b -> do
            fIx <- compileFastIx env ixSlots scSlots ix
            compileFastPtrRead ptr fIx
      _ -> fastFail
  EReduce _ mon@(MonoidSpec {msCombine = combE}) sh rv body
    | msFastKind mon /= MonoidFastLogAddExp -> do
        let dEnv = leDimEnv env
            !(I64# nEnd#) = fromIntegral (sixEvalSize dEnv sh)
            cleanE = cleanMonoidEnv dEnv
        iv@(I# iv#) <- allocFastSlot
        fvBody <- compileFastExpr env (IM.insert (binderId rv) iv ixSlots) scSlots body
        fvEmpty <- compileFastExpr cleanE IM.empty IM.empty (msEmpty mon)
        lhsS@(I# lhsS#) <- allocFastSlot
        rhsS@(I# rhsS#) <- allocFastSlot
        let combSc :: FastSlotKind -> IM.IntMap (Int, FastSlotKind)
            combSc k = IM.fromList [(msLhsVar mon, (lhsS, k)), (msRhsVar mon, (rhsS, k))]
        case (fvBody, fvEmpty) of
          (FVD fB, FVD fE) -> do
            FVD fC <- compileFastExpr cleanE IM.empty (combSc FSKDouble) combE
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
            FVF fC <- compileFastExpr cleanE IM.empty (combSc FSKFloat) combE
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
            FVI fC <- compileFastExpr cleanE IM.empty (combSc FSKInt64) combE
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
            FVB fC <- compileFastExpr cleanE IM.empty (combSc FSKBool) combE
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
    compileFastCond :: RawExpr n Bool -> RawExpr n a -> RawExpr n a -> FastComp (FastVal a)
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
  forall n a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr n a ->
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
  forall n a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr n a ->
  Ptr a ->
  Int64 ->
  Int64 ->
  Int64 ->
  Maybe (IO ())
tryRunFastForRangeIO env ixVar body outPtr start end stride =
  fmap (\f -> f start end stride) (tryCompileFastForStridedIO env ixVar body outPtr)

tryRunFastClusterBindingsRangeIO ::
  forall l.
  LowerEnv IO Identity ->
  Int ->
  [SomeClusterBinding l] ->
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

    go :: IM.IntMap (Int, FastSlotKind) -> [SomeClusterBinding l] -> FastComp FastAct
    go _ [] = pure (\_ s -> s)
    go scSlots (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l b) : rest) = do
      let sv = nameId sVar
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
              restAct <- go (IM.insert sv (slot, FSKDouble) scSlots) rest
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
              restAct <- go (IM.insert sv (slot, FSKFloat) scSlots) rest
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
              restAct <- go (IM.insert sv (slot, FSKInt64) scSlots) rest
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
              restAct <- go (IM.insert sv (slot, FSKBool) scSlots) rest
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
  forall n.
  LowerEnv IO Identity ->
  Int ->
  IM.IntMap Int ->
  [STStmt n] ->
  Maybe (Int, FastAct)
tryCompileFastSimpleSTStmtsIO env nextSlot0 ixSlots0 stms =
  case runFastComp (goList ixSlots0 stms) nextSlot0 of
    Nothing -> Nothing
    Just (act, nSlots) -> Just (nSlots, act)
  where
    goList :: forall m. IM.IntMap Int -> [STStmt m] -> FastComp FastAct
    goList _ [] = pure (\_ s -> s)
    goList ixS [st] = goOne ixS st
    goList ixS (st : rest) = do
      a1 <- goOne ixS st
      a2 <- goList ixS rest
      pure (\buf# s -> a2 buf# (a1 buf# s))

    goOne :: forall m. IM.IntMap Int -> STStmt m -> FastComp FastAct
    goOne ixS = \case
      STWriteMTab tid _ ix (valE :: RawExpr m b) -> do
        fIx <- compileFastIx env ixS IM.empty ix
        fVal <- compileFastExpr env ixS IM.empty valE
        let !(Identity p) = lookupMTabPtr @b env (nameId tid)
        pure (compileFastPtrWrite p fIx fVal)
      STWriteRef _ (EReduce {}) -> fastFail
      STWriteRef rid (valE :: RawExpr m b) ->
        case IM.lookup (nameId rid) (leSTRefs env) of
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
        fBody <- goList (IM.insert (binderId v) slot ixS) body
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
  [STStmt n] ->
  Maybe (Int64 -> Int64 -> Int64 -> IO ())
tryRunFastSimpleSTParForIO env ixVar body =
  case tryCompileFastSimpleSTStmtsIO env 1 (IM.singleton ixVar 0) body of
    Nothing -> Nothing
    Just (nSlots, act) ->
      Just $ \start end stride ->
        withFastSlotBuf nSlots $ \buf# ->
          runFastStridedLoop buf# 0 start end stride act

tryCompileFastBoolIO :: LowerEnv IO Identity -> RawExpr n Bool -> Maybe (IO Bool)
tryCompileFastBoolIO env cond =
  case runFastComp (compileFastExpr env IM.empty IM.empty cond) 0 of
    Nothing -> Nothing
    Just (FVB fc, nSlots) ->
      Just $
        withFastSlotBuf nSlots $ \buf# ->
          IO (\s -> case fc buf# s of (# s1, b# #) -> (# s1, isTrue# b# #))

tryCompileFastExpr1IO ::
  forall n a.
  (TensorScalar a) =>
  LowerEnv IO Identity ->
  Int ->
  RawExpr n a ->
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
          sthAtomicAddMTab = \dstPtr ord v -> do
            old <- peekElemOff dstPtr ord
            pokeElemOff dstPtr (scalarAddE old v) ord,
          sthParFor = \extraBuf curOff curEnv inits sh v body -> do
            let n = fromIntegral (sixEvalSize (leDimEnv curEnv) sh) :: e Int64
                serialAdd p ord val = do
                  old <- peekElemOff p ord
                  pokeElemOff p (scalarAddE old val) ord
            case compileSimpleSTStmts (\p ord val -> pokeElemOff p val ord) serialAdd curEnv (IM.singleton v id) IM.empty body of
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
  forall n i a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr n a ->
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

-- | Polymorphic addition over any numeric 'TensorScalar'.
scalarAddE :: forall e a. (ExpJanus e, TensorScalar a) => e a -> e a -> e a
scalarAddE x y
  | Just Refl <- eqT @a @Float = x + y
  | Just Refl <- eqT @a @Double = x + y
  | Just Refl <- eqT @a @(Complex Float) = x + y
  | Just Refl <- eqT @a @(Complex Double) = x + y
  | Just Refl <- eqT @a @Int32 = x + y
  | Just Refl <- eqT @a @Int64 = x + y
  | Just Refl <- eqT @a @Word32 = x + y
  | Just Refl <- eqT @a @Word64 = x + y
  | otherwise = error "scalarAddE: non-numeric TensorScalar"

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
  forall n sr a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorSemiring sr a) =>
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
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
      let aPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sA))) (rOffA * ldA + cOffA)
          bPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sB))) (rOffB * ldB + cOffB)
          cPtr = ptrIndex (lookupMTabPtr @a env (nameId (smsTabId sC))) (rOffC * ldC + cOffC)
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
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  STStmt n ->
  m (LowerEnv m e, Int)
evalSTStmtWithHooks hooks extraBuf extraOff env inits = \case
  STNewRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) ->
    let ri = nameId rid
     in withJanusType @b @e $ do
          r <- newRef (scalarZeroE (Proxy @b))
          let env' = env {leSTRefs = IM.insert ri (SomeRef r) (leSTRefs env)}
          sthReduce hooks mon sh (binderId v) bodyE ri env'
          pure (env', extraOff)
  STNewRef rid (initE :: RawExpr n b) ->
    withJanusType @b @e $ do
      v <- evalExprE env initE
      r <- newRef v
      pure (env {leSTRefs = IM.insert (nameId rid) (SomeRef r) (leSTRefs env)}, extraOff)
  STWriteRef rid (EReduce _ mon sh v bodyE :: RawExpr n b) -> do
    sthReduce hooks mon sh (binderId v) bodyE (nameId rid) env
    pure (env, extraOff)
  STWriteRef rid (valE :: RawExpr n b) ->
    withJanusType @b @e $ do
      v <- evalExprE env valE
      writeSTRefVal env (nameId rid) v
      pure (env, extraOff)
  STNewMTab tid sh (initNode :: RawNode n j b) ->
    let ti = nameId tid
     in withJanusType @b @e $ do
          let n = sixEvalSize (leDimEnv env) sh
              szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
              dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
              !initElem = case IM.lookup ti inits of
                Just (SomeSTInit _ lv (initExpr :: RawExpr l0 c) _) ->
                  case eqT @b @c of
                    Just Refl -> compileExpr1 env (nameId lv) initExpr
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
          pure (env {leSTMTabs = IM.insert ti (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned)
  STWriteMTab tid _ ix (valE :: RawExpr n b) ->
    withJanusType @b @e $ do
      ord <- evalIxE env ix
      v <- evalExprE env valE
      let p = lookupMTabPtr @b env (nameId tid)
      sthWriteMTab hooks p ord v
      pure (env, extraOff)
  STAtomicAddMTab tid _ ix (valE :: RawExpr n b) ->
    withJanusType @b @e $ do
      ord <- evalIxE env ix
      v <- evalExprE env valE
      let p = lookupMTabPtr @b env (nameId tid)
      sthAtomicAddMTab hooks p ord v
      pure (env, extraOff)
  STFor sh v body -> do
    let nInt = sixEvalSize (leDimEnv env) sh
        n = fromIntegral nInt :: e Int64
        vi = binderId v
    case compileSimpleSTStmts (sthWriteMTab hooks) (sthAtomicAddMTab hooks) env (IM.singleton vi id) IM.empty body of
      Just fBody
        | nInt <= 4 -> forM_ [0 .. nInt - 1] $ \k -> fBody (fromIntegral k)
        | otherwise -> rangeM 0 n fBody
      Nothing ->
        rangeM 0 n $ \i -> do
          let env' = env {leIxVars = IM.insert vi i (leIxVars env)}
          _ <- evalSTStmtsWithHooks hooks extraBuf extraOff env' inits body
          pure ()
    pure (env, extraOff)
  STParFor sh v body -> do
    sthParFor hooks extraBuf extraOff env inits sh (binderId v) body
    pure (env, extraOff)
  STReduce mon sh v bodyE rid -> do
    sthReduce hooks mon sh (binderId v) bodyE (nameId rid) env
    pure (env, extraOff)
  STContractUpdate (SomeSemiring (pSR :: Proxy sr)) mode sA sB sC tri -> do
    sthContractUpdate hooks pSR mode sA sB sC tri env
    pure (env, extraOff)
  STWhile cond body -> do
    let !fCond = runCE (compileExprGo env IM.empty IM.empty cond)
    case compileSimpleSTStmts (sthWriteMTab hooks) (sthAtomicAddMTab hooks) env IM.empty IM.empty body of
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

constFillOfNode :: RawNode n j b -> Maybe b
constFillOfNode = \case
  NAnnotate _ _ inner -> constFillOfNode inner
  NFor _ _ _ (ELit _ v) -> Just v
  _ -> Nothing

evalSTStmtWithPlan ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STMTabPlan ->
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  IS.IntSet ->
  STStmt n ->
  m (LowerEnv m e, Int, IS.IntSet)
evalSTStmtWithPlan stPlan hooks extraBuf extraOff env inits aliasedOuts = \case
  STNewMTab tid sh (initNode :: RawNode n j b) ->
    let ti = nameId tid
     in withJanusType @b @e $ do
          let n = sixEvalSize (leDimEnv env) sh
              szAligned = ((n * sizeOf (undefined :: b) + 63) `div` 64) * 64
              -- Build the initializer lazily so skipInit / readOnly MTabs never
              -- force lookupNodePtr on an elided input (e.g. inside an outlined ST helper).
              mkInitElem () = case IM.lookup ti inits of
                Just (SomeSTInit _ lv (initExpr :: RawExpr l0 c) _) ->
                  case eqT @b @c of
                    Just Refl -> compileExpr1 env (nameId lv) initExpr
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
          case IM.lookup ti (stmpDirectOutIds stPlan) of
            Just outDig | isNothing (digestLayoutInfo env outDig) -> do
              let dstPtr = lookupDigestPtr @b outDig env
                  sameAsSrc =
                    IM.notMember ti inits
                      && resolveEnvAlias (leAliases env) (rawNodeDigest initNode) == resolveEnvAlias (leAliases env) outDig
                  skipInit = IS.member ti (stmpSkipInitIds stPlan) || sameAsSrc
              unless skipInit $ sthNewMTabInit hooks n (mkInitElem ()) dstPtr
              pure (env {leSTMTabs = IM.insert ti (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, IS.insert ti aliasedOuts)
            _
              | IS.member ti (stmpReadOnlyIds stPlan),
                IM.notMember ti inits,
                isNothing (nodeLayoutInfo env initNode) ->
                  let dstPtr = lookupNodePtr initNode env
                   in pure (env {leSTMTabs = IM.insert ti (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff, aliasedOuts)
              | otherwise -> do
                  let dstPtr = fromVoidPtr (toVoidPtr (ptrAdd extraBuf (fromIntegral extraOff))) :: e (Ptr b)
                  unless (IS.member ti (stmpSkipInitIds stPlan)) $
                    sthNewMTabInit hooks n (mkInitElem ()) dstPtr
                  pure (env {leSTMTabs = IM.insert ti (SomeMTabPtr sh dstPtr) (leSTMTabs env)}, extraOff + szAligned, aliasedOuts)
  other -> do
    (env', off') <- evalSTStmtWithHooks hooks extraBuf extraOff env inits other
    pure (env', off', aliasedOuts)

evalSTStmtsWithPlan ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STMTabPlan ->
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  m (LowerEnv m e, Int, IS.IntSet)
evalSTStmtsWithPlan stPlan hooks extraBuf off0 env0 inits stms =
  let !_ = assertValidSTStmts "evalSTStmtsWithPlan" stms
   in go off0 env0 IS.empty stms
  where
    go off env aliased [] = pure (env, off, aliased)
    go off env aliased (s : ss) = do
      (env', off', aliased') <- evalSTStmtWithPlan stPlan hooks extraBuf off env inits aliased s
      go off' env' aliased' ss

evalSTStmtsWithHooks ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  STLowerHooks m e ->
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  m (LowerEnv m e, Int)
evalSTStmtsWithHooks hooks extraBuf off0 env0 inits stms =
  let !_ = assertValidSTStmts "evalSTStmtsWithHooks" stms
   in go off0 env0 stms
  where
    go off env [] = pure (env, off)
    go off env (s : ss) = do
      (env', off') <- evalSTStmtWithHooks hooks extraBuf off env inits s
      go off' env' ss

evalSTStmtE ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  STStmt n ->
  m (LowerEnv m e, Int)
evalSTStmtE extraBuf extraOff env = evalSTStmtWithHooks defaultSerialSTHooks extraBuf extraOff env IM.empty

evalSTStmtsE ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  [STStmt n] ->
  m (LowerEnv m e, Int)
evalSTStmtsE extraBuf off env = evalSTStmtsWithInits extraBuf off env IM.empty

-- | Like 'evalSTStmtsE', supporting fused inlined 'STNewMTab' initializers so
-- 'ClusterRunST' initializes mutable tables directly without an intermediate buffer.
evalSTStmtsWithInits ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  e (Ptr Word8) ->
  Int ->
  LowerEnv m e ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  m (LowerEnv m e, Int)
evalSTStmtsWithInits = evalSTStmtsWithHooks defaultSerialSTHooks

-- | Estimate per-iteration work of an expression (in approximate scalar ops,
-- capped at 100000) so low-trip heavy loops (e.g. MCTS rollouts @n=3@,
-- PSO particles @n=48@, CTC DP @n=24@, Levenshtein pairs @n=25@) parallelize
-- on Argobots while tiny loops stay serial.
estExprWork :: forall n a. DimEnv -> RawExpr n a -> Int
estExprWork dEnv = min 100000 . goE 0
  where
    goH :: forall m ts. Int -> HExprArgs m ts -> Int
    goH _ HANil = 0
    goH d (HACons e r) = goE d e + goH d r

    goE :: forall m b. Int -> RawExpr m b -> Int
    goE d e
      | d >= 6 = 8
      | otherwise = case e of
          EReduce _ _ sh _ b -> min 50000 (max 1 (sixEvalSize dEnv sh) * max 3 (goE (d + 1) b))
          ERunSTScalar _ (STProgram ss (RawExprS r)) -> min 100000 (estSTStmtsWork dEnv ss + goE (d + 1) r)
          EUnOp _ op x -> (case op of UNeg -> 1; UAbs -> 1; UNot -> 1; UConj -> 1; _ -> 12) + goE (d + 1) x
          EBinOp _ op x y -> (case op of BDiv -> 8; BPow -> 16; _ -> 1) + goE (d + 1) x + goE (d + 1) y
          EIf _ c t f -> 2 + goE (d + 1) c + goE (d + 1) t + goE (d + 1) f
          ESelect _ c t f -> 2 + goE (d + 1) c + goE (d + 1) t + goE (d + 1) f
          ELet _ _ r b -> goE (d + 1) r + goE (d + 1) b
          EScalarPrim _ _ args -> 16 + goH (d + 1) args
          EIndex {} -> 2
          EReadMTab {} -> 2
          _ -> 1

estClusterBindingsWork :: DimEnv -> [SomeClusterBinding l] -> Int
estClusterBindingsWork dEnv = min 100000 . sum . map (\(SomeClusterBinding _ _ _ _ _ e) -> estExprWork dEnv e)

-- | Estimate per-iteration work of an 'STParFor' body (in approximate scalar
-- ops, capped at 100000) so low-trip heavy loops (e.g. MCTS rollouts @n=3@,
-- PSO particles @n=48@, CTC DP @n=24@) parallelize on Argobots while tiny
-- loops stay serial.
estSTStmtsWork :: forall n. DimEnv -> [STStmt n] -> Int
estSTStmtsWork dEnv = min 100000 . sum . map goS
  where
    goS :: forall m. STStmt m -> Int
    goS = \case
      STNewRef _ e -> 2 + estExprWork dEnv e
      STWriteRef _ e -> 2 + estExprWork dEnv e
      STNewMTab _ sh _ -> min 10000 (sixEvalSize dEnv sh)
      STWriteMTab _ _ _ e -> 4 + estExprWork dEnv e
      STAtomicAddMTab _ _ _ e -> 8 + estExprWork dEnv e
      STFor sh _ body -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goS body)))
      STParFor sh _ body -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (sum (map goS body)))
      STWhile _ body -> min 100000 (32 * max 8 (sum (map goS body)))
      STWhen _ body -> max 4 (sum (map goS body))
      STReduce _ sh _ e _ -> min 100000 (max 1 (sixEvalSize dEnv sh) * max 4 (estExprWork dEnv e))
      STContractUpdate {} -> 4096

-- | Copy all output 'MTab's of a multi-output 'STMultiCall' to their target
-- digest buffers (honoring Morton\/Hilbert\/strided layouts via 'writeDigestElemE').
copySTMultiOutsCPU ::
  forall n outs m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  IS.IntSet ->
  Digest ->
  STOutSpecs n outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCPU aliasedOuts callD = go 0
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
      let ri = nameId resId
      unless (IS.member ri aliasedOuts) $ do
        let d = stMultiOutDigest callD k
            nEl = sixEvalSize (leDimEnv env) sh
        withJanusType @b @e $ do
          let srcPtr = lookupMTabPtr @b env ri
          rangeM 0 (fromIntegral nEl) $ \i -> do
            v <- peekElemOff srcPtr i
            writeDigestElemE @b env d v i
      go (k + 1) rest env

evalSTProgScalarE ::
  forall n m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  STProgram n (RawExprS a) ->
  m (e a)
evalSTProgScalarE env prog@(STProgram stms (RawExprS resE)) = do
  let !_ = assertValidSTScalarProgram "evalSTProgScalarE" prog
      maxKey m = if IM.null m then -1 else fst (IM.findMax m)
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
scopeLocalSTIds :: forall n a. Int -> [STStmt n] -> RawExpr n a -> ([STStmt n], RawExpr n a)
scopeLocalSTIds baseOff stms0 res0 =
  let (stms', (rm, mm)) = goStmts (IM.empty, IM.empty) stms0
   in (stms', goE rm mm res0)
  where
    mapRef rm rid = unsafeNameInScope (IM.findWithDefault (nameId rid) (nameId rid) rm)
    mapTab mm tid = unsafeNameInScope (IM.findWithDefault (nameId tid) (nameId tid) mm)

    goStmts :: forall m. (IM.IntMap Int, IM.IntMap Int) -> [STStmt m] -> ([STStmt m], (IM.IntMap Int, IM.IntMap Int))
    goStmts maps [] = ([], maps)
    goStmts (rm, mm) (s : ss) =
      let (s', maps') = case s of
            STNewRef rid e ->
              let e' = goE rm mm e
                  ri = nameId rid
                  rid' = ri + baseOff
               in (STNewRef (unsafeNameInScope rid') e', (IM.insert ri rid' rm, mm))
            STWriteRef rid e ->
              (STWriteRef (mapRef rm rid) (goE rm mm e), (rm, mm))
            STNewMTab tid sh nd ->
              let ti = nameId tid
                  tid' = ti + baseOff
               in (STNewMTab (unsafeNameInScope tid') sh nd, (rm, IM.insert ti tid' mm))
            STWriteMTab tid sh ix e ->
              (STWriteMTab (mapTab mm tid) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STAtomicAddMTab tid sh ix e ->
              (STAtomicAddMTab (mapTab mm tid) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STFor sh v body ->
              let (body', _) = goStmts (rm, mm) body
               in (STFor sh v body', (rm, mm))
            STParFor sh v body ->
              let (body', _) = goStmts (rm, mm) body
               in (STParFor sh v body', (rm, mm))
            STReduce m sh v bodyE rid ->
              (STReduce m sh v (goE rm mm bodyE) (mapRef rm rid), (rm, mm))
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

    goSlice :: forall m b. IM.IntMap Int -> IM.IntMap Int -> STMTabSlice m b -> STMTabSlice m b
    goSlice rm mm sl =
      sl
        { smsTabId = mapTab mm (smsTabId sl),
          smsRowOff = goE rm mm (smsRowOff sl),
          smsColOff = goE rm mm (smsColOff sl),
          smsRows = goE rm mm (smsRows sl),
          smsCols = goE rm mm (smsCols sl),
          smsRowStride = goE rm mm (smsRowStride sl)
        }

    goIx :: forall m k. IM.IntMap Int -> IM.IntMap Int -> RawIx m k -> RawIx m k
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

    goH :: forall m ts. IM.IntMap Int -> IM.IntMap Int -> HExprArgs m ts -> HExprArgs m ts
    goH _ _ HANil = HANil
    goH rm mm (HACons e rest) = HACons (goE rm mm e) (goH rm mm rest)

    goE :: forall m b. IM.IntMap Int -> IM.IntMap Int -> RawExpr m b -> RawExpr m b
    goE rm mm = \case
      EOrd d ix -> EOrd d (goIx rm mm ix)
      EUnOp d op x -> EUnOp d op (goE rm mm x)
      EBinOp d op x y -> EBinOp d op (goE rm mm x) (goE rm mm y)
      ECmp d op x y -> ECmp d op (goE rm mm x) (goE rm mm y)
      ESelect d c t f -> ESelect d (goE rm mm c) (goE rm mm t) (goE rm mm f)
      EIf d c t f -> EIf d (goE rm mm c) (goE rm mm t) (goE rm mm f)
      ELet d v rhs body -> ELet d v (goE rm mm rhs) (goE rm mm body)
      ECast d x -> ECast d (goE rm mm x)
      ERealPart d x -> ERealPart d (goE rm mm x)
      EImagPart d x -> EImagPart d (goE rm mm x)
      EMkComplex d r i -> EMkComplex d (goE rm mm r) (goE rm mm i)
      EIndex d nd ix -> EIndex d nd (goIx rm mm ix)
      EReduce d m s v body -> EReduce d m s v (goE rm mm body)
      EScalarPrim d sp args -> EScalarPrim d sp (goH rm mm args)
      EAnnotate d a x -> EAnnotate d a (goE rm mm x)
      EReadSTRef d rid -> EReadSTRef d (mapRef rm rid)
      EReadMTab d tid sh ix -> EReadMTab d (mapTab mm tid) sh (goIx rm mm ix)
      ERunSTScalar d (STProgram innerStmts (RawExprS innerRes)) ->
        let (is', (rm', mm')) = substOuterStmts (rm, mm) innerStmts
         in ERunSTScalar d (STProgram is' (RawExprS (goE rm' mm' innerRes)))
      EGuardedAffine d aff ix dv body -> EGuardedAffine d aff (goIx rm mm ix) dv (goE rm mm body)
      other -> other

    substOuterStmts :: forall m. (IM.IntMap Int, IM.IntMap Int) -> [STStmt m] -> ([STStmt m], (IM.IntMap Int, IM.IntMap Int))
    substOuterStmts maps [] = ([], maps)
    substOuterStmts (rm, mm) (s : ss) =
      let (s', maps') = case s of
            STNewRef rid e ->
              (STNewRef rid (goE rm mm e), (IM.delete (nameId rid) rm, mm))
            STWriteRef rid e ->
              (STWriteRef (mapRef rm rid) (goE rm mm e), (rm, mm))
            STNewMTab tid sh nd ->
              (STNewMTab tid sh nd, (rm, IM.delete (nameId tid) mm))
            STWriteMTab tid sh ix e ->
              (STWriteMTab (mapTab mm tid) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STAtomicAddMTab tid sh ix e ->
              (STAtomicAddMTab (mapTab mm tid) sh (goIx rm mm ix) (goE rm mm e), (rm, mm))
            STFor sh v body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STFor sh v body', (rm, mm))
            STParFor sh v body ->
              let (body', _) = substOuterStmts (rm, mm) body
               in (STParFor sh v body', (rm, mm))
            STReduce m sh v bodyE rid ->
              (STReduce m sh v (goE rm mm bodyE) (mapRef rm rid), (rm, mm))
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

-- | Coerce 'ScratchCallerBuf' to 'defaultScratchPolicy' on host-allocated
-- entrypoints where no caller scratch pointer is passed.
hostScratchPolicy :: ScratchPolicy -> ScratchPolicy
hostScratchPolicy ScratchCallerBuf = defaultScratchPolicy
hostScratchPolicy p = p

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
      raw <- scratchAcquire (fromIntegral scratchBytes)
      res <- k (fromVoidPtr raw)
      scratchRelease raw
      pure res

copySlice :: forall a m e. (CmdJanus m e, TensorScalar a) => e (Ptr a) -> e (Ptr a) -> e Int64 -> e Int64 -> m ()
copySlice src dst lo hi =
  withJanusType @a @e $
    rangeHintM (LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}) lo hi $ \i -> do
      v <- peekElemOff src i
      pokeElemOff dst v i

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

isAccumWriteStmt :: AccumStmt n i a -> Bool
isAccumWriteStmt (AccumWrite {}) = True
isAccumWriteStmt _ = False

lowerAccumSerial ::
  forall n i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool -> -- useAtomic (True inside parallel workers; False on serial CPU path)
  MonoidSpec a ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                lowerAccumSerial useAtomic cm outPtr (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

lowerAccumSerialDigest ::
  forall n i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool -> -- useAtomic (True inside parallel workers; False on serial CPU path)
  MonoidSpec a ->
  Digest ->
  LowerEnv m e ->
  [AccumStmt n i a] ->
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
                lowerAccumSerialDigest useAtomic cm dig (env {leIxVars = IM.insert (binderId v) j (leIxVars env)}) body
            AccumWhen c body -> do
              cond <- evalExprE env c
              whenM_ cond (goList body)
            AccumWrite {} -> pure ()
          goList rest

shouldUseKoggeStoneCPU :: CompileConfig -> Int -> Bool
shouldUseKoggeStoneCPU cfg nElems =
  nElems > 1
    && case ccAssocScanMode cfg of
      AssocScanSerial -> False
      AssocScanKoggeStone -> True
      AssocScanAuto -> ccUseParallel cfg && nElems >= ccParallelThreshold cfg

-- | Work-efficient \(O(N)\) 2-pass parallel inclusive prefix scan over ANY
-- reified 'MonoidSpec' (order-preserving for non-commutative monoids, using
-- zero-heap-allocation scratchpad workspace and Argobots parallelism).
gatherHViews ::
  forall n specs m e.
  (ExpJanus e) =>
  LowerEnv m e ->
  HNodeArgs n specs ->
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
  forall n inSpecs outSpecs m e.
  (CmdParWorker m e) =>
  CPUSIMDDict m e ->
  CompileConfig ->
  e (Ptr Word8) ->
  KernelCall n inSpecs outSpecs ->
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

data SimdHoistItem a where
  SimdHoistItem ::
    { shiVid :: !Int,
      shiMon :: !(MonoidSpec a),
      shiOp :: !SimdReduceOp,
      shiRedVar :: !Int,
      shiBody :: !(RawExpr n a),
      shiPreLets :: ![HoistedLet]
    } ->
    SimdHoistItem a

evalHoistedLetsCPU ::
  forall m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  [HoistedLet] ->
  LowerEnv m e ->
  m (LowerEnv m e)
evalHoistedLetsCPU [] env = pure env
evalHoistedLetsCPU (HoistedLet vid (rhs :: RawExpr n b) : rest) env =
  withJanusType @b @e $ do
    v <- evalExprE env rhs >>= letM
    evalHoistedLetsCPU rest (env {leScalarVars = IM.insert vid (SomeExp v) (leScalarVars env)})

evalHoistedGuardsCPU ::
  forall n m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  [RawExpr n Bool] ->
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
    exprMentionsAnyVar :: forall n t. RawExpr n t -> Bool
    exprMentionsAnyVar = go IS.empty
      where
        goIx :: forall m k. IS.IntSet -> RawIx m k -> Bool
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
        goH :: forall m ts. IS.IntSet -> HExprArgs m ts -> Bool
        goH _ HANil = False
        goH sh (HACons e r) = go sh e || goH sh r
        go :: forall m c. IS.IntSet -> RawExpr m c -> Bool
        go sh = \case
          EScalarVar _ v _ ->
            let vi = nameId v
             in not (IS.member vi sh) && IS.member vi vids
          EOrd _ ix -> goIx sh ix
          EUnOp _ _ x -> go sh x
          EBinOp _ _ x y -> go sh x || go sh y
          ECmp _ _ x y -> go sh x || go sh y
          ESelect _ c t f -> go sh c || go sh t || go sh f
          EIf _ c t f -> go sh c || go sh t || go sh f
          ELet _ b r body' -> go sh r || go (IS.insert (binderId b) sh) body'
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

copyFrozenMTabWithPost ::
  forall a l m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  Int ->
  Digest ->
  Int ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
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

-- | Pre-optimized 'ClusterPlan' for CPU lowering of a 'RawNode'. Built once
-- outside iterative loops ('compileTensor') so repeated invocations on
-- 'BackendIO' or C avoid rebuilding\/re-optimizing IR.
data PreparedNode (i :: IxKind) (a :: K.Type)
  = PreparedNode !ClusterPlan !Int !(Maybe (RawNode VoidS i a))

-- | Peak scratchpad size in bytes required by a 'PreparedNode'.
preparedScratchBytes :: PreparedNode i a -> Int
preparedScratchBytes (PreparedNode cplan _ _) = cpScratchBytes cplan

-- | Partition a 'PreparedNode' into @(preLoopPrep, loopBodyPrep)@ for outer
-- loop-invariant code motion across iterative step loops.
splitPreparedNodeInvariant ::
  Set.Set Text.Text ->
  PreparedNode i a ->
  Maybe (PreparedNode i a, PreparedNode i a)
splitPreparedNodeInvariant varIns (PreparedNode cplan _ mRaw) =
  case splitClusterPlanInvariant varIns cplan of
    Nothing -> Nothing
    Just (preP, loopP, _) ->
      let extraOf p =
            let pk = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (cpSlots p))
             in ((pk + 63) `div` 64) * 64
       in Just (PreparedNode preP (extraOf preP) Nothing, PreparedNode loopP (extraOf loopP) mRaw)

-- | Optimize a 'RawNode VoidS' into a 'PreparedNode' once for a fixed
-- @(CompileConfig, DimEnv)@.
prepareNodeCPU ::
  (TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  PreparedNode i a
prepareNodeCPU cfg = prepareNodeCPUWithTree cfg Nothing

-- | Variant of 'prepareNodeCPU' that threads an explicit 'ContractionTree'
-- override into the ILP planner so scratchpad sizing, 'cpExtraOffsets', and
-- Phase-3 BLIS schedules all match the overridden contraction tree.
prepareNodeCPUWithTree ::
  (TensorScalar a) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  RawNode VoidS i a ->
  PreparedNode i a
prepareNodeCPUWithTree cfg mTree dEnv rawRoot =
  let ilpCfg' =
        (ccILPConfig cfg)
          { ilpExecMode = ExecGrid,
            ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
            ilpPrecisionPolicy = ccPrecisionPolicy cfg,
            ilpUseParallel = ccUseParallel cfg
          }
      !cplan = optimizeToClusterPlanWithTree mTree ilpCfg' (ccPlanConfig cfg) dEnv rawRoot
      !allSlots = Map.elems (cpSlots cplan) <> concatMap Map.elems (IM.elems (cpStepSlots cplan))
      !interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      !extraBaseOff = ((interPeak + 63) `div` 64) * 64
   in PreparedNode cplan extraBaseOff (Just rawRoot)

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
stMultiOutDigestsList :: forall n outs. Digest -> STOutSpecs n outs -> [Digest]
stMultiOutDigestsList callD = go 0
  where
    go :: forall os. Int -> STOutSpecs n os -> [Digest]
    go _ STONil = []
    go !k (STOCons _ _ rest) = stMultiOutDigest callD k : go (k + 1) rest

-- | Fingerprint tag for 'STOutSpecs' (mtab ID, shape size, and element type per output).
stMultiOutSpecsTag :: forall n outs. DimEnv -> STOutSpecs n outs -> String
stMultiOutSpecsTag dEnv = go
  where
    elemProxy :: forall j a r. STOutSpecs n ('(j, a) ': r) -> Proxy a
    elemProxy _ = Proxy
    go :: forall os. STOutSpecs n os -> String
    go STONil = ""
    go s@(STOCons sh _ rest) =
      show sh <> ":" <> show (sixEvalSize dEnv sh) <> ":" <> show (typeRep (elemProxy s)) <> "," <> go rest

-- | Structural fingerprint and external buffer capture for outlining repeated
-- monomorphic 'ClusterRunST' \/ 'ClusterRunSTMulti' helpers (e.g. repeated
-- Cholesky\/LU\/TRSM calls across unrolled optimization steps) into a single
-- @static@ C helper function via 'emitLocalFunArgsM_'.
analyzeSTOutline ::
  forall n m e.
  (CmdJanus m e) =>
  CompileConfig ->
  LowerEnv m e ->
  [Digest] -> -- output digests
  [Int] -> -- output mtab IDs (canonicalized alongside statement mtab IDs)
  STMTabPlan ->
  [STStmt n] ->
  String -> -- type/header tag
  Maybe (String, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)])
analyzeSTOutline cfg env outDigs outTids stPlan stms hdrTag
  | estSTStmtsWork (leDimEnv env) stms < 48 = Nothing
  | any (isJust . digestLayoutInfo env) outDigs = Nothing
  | not (all canResolveOutDig outDigs) = Nothing
  | otherwise =
      let resolveD d = resolveEnvAlias (leAliases env) d
          outMap = Map.fromList [(resolveD d, idx) | (idx, d) <- zip [0 :: Int ..] outDigs]
          tryResolveNode :: forall m0 j b. (TensorScalar b) => RawNode m0 j b -> Maybe (Digest, e (Ptr Word8))
          tryResolveNode nd
            | isJust (nodeLayoutInfo env nd) = Nothing
            | otherwise = case nd of
                NInput d nm _ ->
                  case Map.lookup nm (leInputs env) of
                    Just p -> Just (d, p)
                    Nothing -> Nothing
                NAnnotate d _ inner
                  | resolveD d /= d -> tryResolveNode inner
                NReindex d (MorphIso iso) inner
                  | isOrdinalIdentityIso iso && resolveD d /= d -> tryResolveNode inner
                _ ->
                  let r = resolveD (rawNodeDigest nd)
                   in if r == resolveD (leRootDigest env)
                        then Just (r, leRootOut env)
                        else case Map.lookup r (leExtraOuts env) of
                          Just ep -> Just (r, ep)
                          Nothing -> case Map.lookup r (leSlots env) of
                            Just slot -> Just (r, ptrAdd (leScratch env) (fromIntegral (bsOffsetBytes slot)))
                            Nothing -> Nothing
          isWrapperNode :: forall m0 j b. RawNode m0 j b -> Bool
          isWrapperNode = \case
            NAnnotate {} -> True
            NReindex {} -> True
            _ -> False
          canonInt ::
            ( (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) ->
              IM.IntMap Int
            ) ->
            ( IM.IntMap Int ->
              (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) ->
              (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int)
            ) ->
            Int ->
            State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) Int
          canonInt getter setter k = do
            st <- gets id
            let m = getter st
            case IM.lookup k m of
              Just c -> pure c
              Nothing -> do
                let c = IM.size m
                modify' (setter (IM.insert k c m))
                pure c
          canonTid =
            canonInt
              (\(_, _, _, _, _, _, tm, _, _, _) -> tm)
              (\tm (a, b, c, d, f, g, _, rm, xm, sm) -> (a, b, c, d, f, g, tm, rm, xm, sm))
          canonRid =
            canonInt
              (\(_, _, _, _, _, _, _, rm, _, _) -> rm)
              (\rm (a, b, c, d, f, g, tm, _, xm, sm) -> (a, b, c, d, f, g, tm, rm, xm, sm))
          canonIx =
            canonInt
              (\(_, _, _, _, _, _, _, _, xm, _) -> xm)
              (\xm (a, b, c, d, f, g, tm, rm, _, sm) -> (a, b, c, d, f, g, tm, rm, xm, sm))
          canonSVar =
            canonInt
              (\(_, _, _, _, _, _, _, _, _, sm) -> sm)
              (\sm (a, b, c, d, f, g, tm, rm, xm, _) -> (a, b, c, d, f, g, tm, rm, xm, sm))
          goNode ::
            forall m0 j b.
            (TensorScalar b) =>
            Bool ->
            RawNode m0 j b ->
            State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          goNode allowConstFill nd
            | allowConstFill, isJust (constFillOfNode nd) =
                pure ("CF:" <> show (rawNodeDigest nd))
            | otherwise =
                case tryResolveNode nd of
                  Nothing -> do
                    modify' (\(m, ps, db, ib, al, _, tm, rm, xm, sm) -> (m, ps, db, ib, al, False, tm, rm, xm, sm))
                    pure "BAD"
                  Just (canonD, p) -> do
                    let origD = rawNodeDigest nd
                        mNm = case nd of NInput _ nm _ -> Just nm; _ -> Nothing
                    case Map.lookup canonD outMap of
                      Just oIdx -> do
                        let oDig = outDigs !! oIdx
                            addAl al = if not (isWrapperNode nd) && origD /= oDig then (origD, oDig) : al else al
                        modify' $ \(m, ps, db, ib, al, ok, tm, rm, xm, sm) ->
                          let ib' = maybe ib (\nm -> (nm, Left oIdx) : ib) mNm
                           in (m, ps, (origD, Left oIdx) : db, ib', addAl al, ok, tm, rm, xm, sm)
                        pure ("OUT:" <> show oIdx)
                      Nothing -> do
                        (extM, curPs, db, ib, al, ok, tm, rm, xm, sm) <- gets id
                        case Map.lookup canonD extM of
                          Just slot -> do
                            let ib' = maybe ib (\nm -> (nm, Right slot) : ib) mNm
                            modify' (\_ -> (extM, curPs, (origD, Right slot) : db, ib', al, ok, tm, rm, xm, sm))
                            pure ("EXT:" <> show slot)
                          Nothing -> do
                            let slot = Map.size extM
                                ib' = maybe ib (\nm -> (nm, Right slot) : ib) mNm
                            modify' (\_ -> (Map.insert canonD slot extM, curPs <> [p], (origD, Right slot) : db, ib', al, ok, tm, rm, xm, sm))
                            pure ("EXT:" <> show slot)
          failOutline :: State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          failOutline = do
            modify' (\(m, ps, db, ib, al, _, tm, rm, xm, sm) -> (m, ps, db, ib, al, False, tm, rm, xm, sm))
            pure "BAD"
          goIx :: forall m0 k. RawIx m0 k -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          goIx = \case
            RIxVar v s -> (\cv -> "V(" <> show cv <> "," <> show (sixEvalSize (leDimEnv env) s) <> ")") <$> canonIx (nameId v)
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
            other -> pure ("IX:" <> show (rawExprDigest (mkOrd other)))
          goH :: forall m0 ts. HExprArgs m0 ts -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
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
          goExpr :: forall m0 c. RawExpr m0 c -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          goExpr = \case
            ELit _ val -> pure ("Lit(" <> show (typeRep (Proxy @c)) <> "," <> show val <> ")")
            EScalarVar _ v _ -> (\cv -> "SV(" <> show cv <> ")") <$> canonSVar (nameId v)
            EShapeSize _ s -> pure ("Sz(" <> show (sixEvalSize (leDimEnv env) s) <> ")")
            EIndex _ nd ix -> (\n0 s -> "Idx(" <> n0 <> "," <> s <> ")") <$> goNode False nd <*> goIx ix
            EOrd _ ix -> (\s -> "Ord(" <> s <> ")") <$> goIx ix
            EUnOp _ op x -> (\s -> "U(" <> unOpStr op <> "," <> s <> ")") <$> goExpr x
            EBinOp _ op x y -> (\a b -> "B(" <> binOpStr op <> "," <> a <> "," <> b <> ")") <$> goExpr x <*> goExpr y
            ECmp _ op x y -> (\a b -> "C(" <> show op <> "," <> a <> "," <> b <> ")") <$> goExpr x <*> goExpr y
            ESelect _ c t f -> (\a b d -> "Sel(" <> a <> "," <> b <> "," <> d <> ")") <$> goExpr c <*> goExpr t <*> goExpr f
            EIf _ c t f -> (\a b d -> "If(" <> a <> "," <> b <> "," <> d <> ")") <$> goExpr c <*> goExpr t <*> goExpr f
            ELet _ v r b -> (\cv a d -> "Let(" <> show cv <> "," <> a <> "," <> d <> ")") <$> canonSVar (binderId v) <*> goExpr r <*> goExpr b
            ECast _ (x :: RawExpr m0 src) -> (\a -> "Cast(" <> show (typeRep (Proxy @src)) <> "->" <> show (typeRep (Proxy @c)) <> "," <> a <> ")") <$> goExpr x
            ERealPart _ x -> (\a -> "Re(" <> a <> ")") <$> goExpr x
            EImagPart _ x -> (\a -> "Im(" <> a <> ")") <$> goExpr x
            EMkComplex _ r i -> (\a b -> "MkC(" <> a <> "," <> b <> ")") <$> goExpr r <*> goExpr i
            EReduce _ mon sh v b -> (\cv a -> "Red(" <> show (msFastKind mon, msDigest mon) <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show cv <> "," <> a <> ")") <$> canonIx (binderId v) <*> goExpr b
            EScalarPrim _ sp args -> (\a -> "SP(" <> show (spName sp) <> "," <> a <> ")") <$> goH args
            EAnnotate _ _ x -> goExpr x
            EReadSTRef _ r -> (\cr -> "RR(" <> show cr <> ")") <$> canonRid (nameId r)
            EReadMTab _ tid sh ix -> (\ct a -> "RM(" <> show ct <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> a <> ")") <$> canonTid (nameId tid) <*> goIx ix
            ERunSTScalar _ (STProgram ss (RawExprS r)) -> (\a b -> "RST(" <> a <> "," <> b <> ")") <$> (intercalate ";" <$> mapM (goST False) ss) <*> goExpr r
            EGuardedAffine {} -> failOutline
          goSl :: forall m0 c. STMTabSlice m0 c -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          goSl s =
            (\ct r c nr nc ld -> "Sl(" <> show ct <> "," <> show (smsOp s) <> "," <> intercalate "," [r, c, nr, nc, ld] <> ")")
              <$> canonTid (nameId (smsTabId s))
              <*> goExpr (smsRowOff s)
              <*> goExpr (smsColOff s)
              <*> goExpr (smsRows s)
              <*> goExpr (smsCols s)
              <*> goExpr (smsRowStride s)
          goST :: forall m0. Bool -> STStmt m0 -> State (Map.Map Digest Int, [e (Ptr Word8)], [(Digest, Either Int Int)], [(Text.Text, Either Int Int)], [(Digest, Digest)], Bool, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int, IM.IntMap Int) String
          goST isTop = \case
            STNewRef r e -> (\cr s -> "NR(" <> show cr <> "," <> s <> ")") <$> canonRid (nameId r) <*> goExpr e
            STWriteRef r e -> (\cr s -> "WR(" <> show cr <> "," <> s <> ")") <$> canonRid (nameId r) <*> goExpr e
            STNewMTab tid sh nd -> do
              let ti = nameId tid
              ct <- canonTid ti
              let isRO = isTop && IS.member ti (stmpReadOnlyIds stPlan)
                  isSkip = isTop && IS.member ti (stmpSkipInitIds stPlan) && not isRO
                  allowCF = isTop && not isRO
                  ndM = if isSkip then pure "SKIP" else goNode allowCF nd
              s <- ndM
              pure ("NM(" <> show ct <> "," <> show sh <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> s <> ")")
            STWriteMTab tid sh ix e -> (\ct a b -> "WM(" <> show ct <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> a <> "," <> b <> ")") <$> canonTid (nameId tid) <*> goIx ix <*> goExpr e
            STAtomicAddMTab tid sh ix e -> (\ct a b -> "AAM(" <> show ct <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> a <> "," <> b <> ")") <$> canonTid (nameId tid) <*> goIx ix <*> goExpr e
            STFor sh v ss -> (\cv s -> "F(" <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show cv <> "," <> intercalate ";" s <> ")") <$> canonIx (binderId v) <*> mapM (goST False) ss
            STParFor sh v ss -> (\cv s -> "PF(" <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show cv <> "," <> intercalate ";" s <> ")") <$> canonIx (binderId v) <*> mapM (goST False) ss
            STWhile c ss -> (\a b -> "W(" <> a <> "," <> intercalate ";" b <> ")") <$> goExpr c <*> mapM (goST False) ss
            STWhen c ss -> (\a b -> "Wh(" <> a <> "," <> intercalate ";" b <> ")") <$> goExpr c <*> mapM (goST False) ss
            STReduce mon sh v e r -> (\cv a cr -> "SR(" <> show (msFastKind mon, msDigest mon) <> "," <> show (sixEvalSize (leDimEnv env) sh) <> "," <> show cv <> "," <> show cr <> "," <> a <> ")") <$> canonIx (binderId v) <*> goExpr e <*> canonRid (nameId r)
            STContractUpdate _ mode a b c tri ->
              (\sa sb sc -> "CU(" <> show mode <> "," <> show tri <> "," <> intercalate "," [sa, sb, sc] <> ")")
                <$> goSl a
                <*> goSl b
                <*> goSl c
          ((stStrs, canonOutTids), (_, extPs, digBinds, inpBinds, sameAl, okAll, tidAlpha, _, _, _)) =
            runState
              ((,) <$> mapM (goST True) stms <*> mapM canonTid outTids)
              (Map.empty, [], [], [], [], True, IM.empty, IM.empty, IM.empty, IM.empty)
          mapTid t = IM.findWithDefault t t tidAlpha
          planTag =
            show canonOutTids
              <> "|"
              <> show (map mapTid (IM.keys (stmpDirectOutIds stPlan)))
              <> "|"
              <> show (map mapTid (IS.toAscList (stmpReadOnlyIds stPlan)))
              <> "|"
              <> show (map mapTid (IS.toAscList (stmpSkipInitIds stPlan)))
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

-- | Bracket host 'VS.Vector' inputs into pinned C pointers.
withHostInputPtrs :: HostInputMap -> ([(Text.Text, Ptr ())] -> IO r) -> IO r
withHostInputPtrs hm k = go (Map.toAscList hm) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ vec) : rest) acc =
      VS.unsafeWith vec $ \p -> go rest ((nm, castPtr p) : acc)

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
    go (sn@(SomeRawNode (n :: RawNode VoidS sh b)) : rest) acc =
      let nEl = max 1 (sixEvalSize dEnv (rawNodeShape n))
       in allocaAligned @b nEl $ \p -> go rest ((sn, castPtr p) : acc)

readMultiOutBuffers :: DimEnv -> [(SomeRawNode, Ptr Word8)] -> IO [SomeHostOutput]
readMultiOutBuffers dEnv =
  mapM $ \(SomeRawNode (n :: RawNode VoidS sh b), rawP) -> do
    let sh = rawNodeShape n
        nEl = sixEvalSize dEnv sh
        p :: Ptr b
        p = castPtr rawP
    vec <- VS.generateM nEl (\k -> peekElemOff @IO @Identity (Identity p) (Identity (fromIntegral k)) >>= \(Identity v) -> pure v)
    pure (SomeHostOutput sh vec)

