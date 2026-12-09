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
    SomeMTabPtr (..),
    LowerEnv (..),
    lookupInputPtr,
    lookupDigestPtr,
    lookupNodePtr,
    digestLayoutInfo,
    nodeLayoutInfo,
    digestPhysicalSize,
    readNodeElemE,
    readDigestElemE,
    writeDigestElemE,
    atomicUpdateDigestElemE,
    serialUpdateDigestElemE,
    evalIxE,
    evalExprE,
    evalBinOpE,
    scalarSubE,
    lookupMTabPtr,
    writeSTRefVal,
    evalClusterBindings,
    evalSTStmtE,
    evalSTStmtsWithInits,
    STLowerHooks (..),
    defaultSerialSTHooks,
    evalSTStmtWithHooks,
    evalSTStmtsWithHooks,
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
    preparedScratchBytes,
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUSIMD,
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

import Control.Monad (forM_, when)
import Data.Complex (Complex (..))
import Data.Functor.Identity (Identity (..))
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
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT, typeRep)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (sizeOf))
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
import Janus.Constraints (CmdJanus, ExpJanus, LocalArgs (..), withJanusType)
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
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterId,
  )
import Janus.Tensor.Compile.Fuse (FuseConfig (..), defaultFuseConfig, fuseNode)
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
    ScheduledPlan (..),
    ScratchPolicy (..),
    SomeStage (..),
    defaultScratchPolicy,
    planContractScratch,
    scheduleNode,
    stStmtsExtraBytes,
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
    IxKind,
    IxMorph (..),
    IxSet (..),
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
    blisGemmUpdateSIMD,
    blisSyrkUpdateGeneric,
    blisSyrkUpdateSIMD,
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
import Janus.Tensor.Lower.Vectorize
  ( SimdReduceOp (..),
    Stencil1DMatch (..),
    TiledPermuteNDMatch (..),
    TopReduceMatch (..),
    VecCallbacks (..),
    VecPlan (..),
    VecScalarKind (..),
    analyzeClusterForVec,
    emitClusterForVecStep,
    emitReduceBodyVecStep,
    matchStencil1D,
    matchTiledPermuteND,
    matchTopReduce,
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

-- | Optional runtime witness of explicit x86-64 AVX2\/SSE2 SIMD capability,
-- allowing 'lowerTensorCPU' to remain polymorphic over 'CmdParWorker'
-- (including 'PortableC') while 'evalTensorC', 'evalTensorIO',
-- 'evalTensorDejaFu', and 'lowerTensorCPUSIMD' unlock BLIS AVX2 microkernels.
data CPUSIMDDict (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) where
  NoCPUSIMD :: CPUSIMDDict m e
  HasCPUSIMD :: (CmdParSIMDWorker m e) => CPUSIMDDict m e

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
    leSTRefs :: !(IM.IntMap (SomeRef m e)),
    leSTMTabs :: !(IM.IntMap (SomeMTabPtr e))
  }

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
   in withPackedPtrs allPtrs $ \(packedArgs :: LocalArgs e envTs) unpackArgs ->
        let rebuild :: forall m0 e0. LocalArgs e0 envTs -> LowerEnv m0 e0
            rebuild wArgs =
              case unpackArgs wArgs of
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
                          leScalarVars = IM.empty,
                          leSTRefs = IM.empty,
                          leSTMTabs = IM.empty
                        }
                _ -> error "withEnvLocalArgs: packed pointer unpack mismatch"
         in k packedArgs rebuild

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

-- | Evaluate a structured 'IxExpr' into its flat row-major @e Int64@ ordinal.
evalIxE ::
  forall m e i.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  IxExpr i ->
  m (e Int64)
evalIxE env = go
  where
    dEnv = leDimEnv env
    go :: forall k. IxExpr k -> m (e Int64)
    go = \case
      RIxVar v _ ->
        case IM.lookup v (leIxVars env) of
          Just x -> pure x
          Nothing -> error ("evalIxE: unbound index variable " <> show v)
      RIxConst c _ -> pure (fromIntegral c)
      RIxPair a b -> do
        oa <- go a
        ob <- go b
        let sb = fromIntegral (sixEvalSize dEnv (ixExprShape b)) :: e Int64
        pure (oa * sb + ob)
      RIxFst p -> do
        op <- go p
        case ixExprShape p of
          SIxProd _ sb ->
            let nb = fromIntegral (max 1 (sixEvalSize dEnv sb)) :: e Int64
             in pure (op `quotient` nb)
      RIxSnd p -> do
        op <- go p
        case ixExprShape p of
          SIxProd _ sb ->
            let nb = fromIntegral (max 1 (sixEvalSize dEnv sb)) :: e Int64
             in pure (op `remainder` nb)
      RIxInL _ a -> go a
      RIxInR sa b -> do
        ob <- go b
        pure (fromIntegral (sixEvalSize dEnv sa) + ob)
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso iso a -> do
        oa <- go a
        pure (evalIsoOrdE dEnv iso oa)
      RIxApplyPrism pr a -> do
        oa <- go a
        pure (evalPrismForwardOrdE dEnv pr oa)
      RIxFromOrd _ expr -> evalExprE env expr

-- | Evaluate a 'RawExpr a' into a Janus expression @e a@ inside any 'CmdJanus'
-- backend (CPU C, IO, ParallelDejaFu, CUDA C++, CUDAIO, CUDADejaFu!).
evalExprE ::
  forall m e a.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  LowerEnv m e ->
  RawExpr a ->
  m (e a)
evalExprE env = \case
  ELit _ v -> pure (evalLitE v)
  EScalarVar _ vid _ ->
    case IM.lookup vid (leScalarVars env) of
      Just (SomeExp (v :: e b)) ->
        case eqT @a @b of
          Just Refl -> pure v
          Nothing -> error "evalExprE: scalar variable type mismatch"
      Nothing -> error ("evalExprE: unbound scalar variable " <> show vid)
  EOrd _ ix -> evalIxE env ix
  EShapeSize _ sh -> pure (fromIntegral (sixEvalSize (leDimEnv env) sh))
  EUnOp _ op x -> do
    vx <- evalExprE env x
    pure (evalUnOpE op vx)
  EBinOp _ op x y -> do
    vx <- evalExprE env x
    vy <- evalExprE env y
    pure (evalBinOpE op vx vy)
  ECmp _ op x y -> do
    vx <- evalExprE env x
    vy <- evalExprE env y
    pure (evalCmpOpE op vx vy)
  ESelect _ c t f ->
    withJanusType @a @e $
      withJanusType @Bool @e $ do
        vc <- evalExprE env c
        vt <- evalExprE env t
        vf <- evalExprE env f
        pure (ifThenElse vc vt vf)
  EIf _ c t f ->
    withJanusType @a @e $
      withJanusType @Bool @e $ do
        vc <- evalExprE env c
        resRef <- newRef (scalarZeroE (Proxy @a))
        ifThenElseM_
          vc
          (evalExprE env t >>= writeRef resRef)
          (evalExprE env f >>= writeRef resRef)
        readRef resRef
  ELet _ vid (rhs :: RawExpr b) body ->
    withJanusType @b @e $ do
      val <- evalExprE env rhs
      ref <- newRef val
      vBound <- readRef ref
      evalExprE (env {leScalarVars = IM.insert vid (SomeExp vBound) (leScalarVars env)}) body
  ECast _ x -> do
    vx <- evalExprE env x
    pure (evalCastE vx)
  ERealPart _ x -> do
    vx <- evalExprE env x
    pure (evalRealPartE vx)
  EImagPart _ x -> do
    vx <- evalExprE env x
    pure (evalImagPartE vx)
  EMkComplex _ r i -> do
    vr <- evalExprE env r
    vi <- evalExprE env i
    pure (evalMkComplexE vr vi)
  EIndex _ node ix ->
    withJanusType @a @e $ do
      ord <- evalIxE env ix
      readNodeElemE env node ord
  EReduce _ mon s v body ->
    case lowerMonoidSpec mon of
      LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
        withJanusType @acc @e $ do
          let dEnv = leDimEnv env
              n = fromIntegral (sixEvalSize dEnv s) :: e Int64
          accRef <- emptyM dEnv >>= newRef
          rangeM 0 n $ \i -> do
            let env' = env {leIxVars = IM.insert v i (leIxVars env)}
            val <- evalExprE env' body
            cur <- readRef accRef
            inj <- injectM dEnv val
            nxt <- combineM dEnv cur inj
            writeRef accRef nxt
          fin <- readRef accRef
          finalizeM dEnv fin
  EScalarPrim _ spec args -> do
    hArgs <- evalHArgs args
    pure (spLower spec hArgs)
  EAnnotate _ _ x -> evalExprE env x
  EReadSTRef _ rid ->
    withJanusType @a @e $
      case IM.lookup rid (leSTRefs env) of
        Just (SomeRef (r :: Ref m e b)) ->
          case eqT @a @b of
            Just Refl -> readRef r
            Nothing -> error "evalExprE: STRef type mismatch"
        Nothing -> error ("evalExprE: unbound STRef " <> show rid)
  EReadMTab _ tid _ ix ->
    withJanusType @a @e $
      case IM.lookup tid (leSTMTabs env) of
        Just (SomeMTabPtr _ (p :: e (Ptr b))) ->
          case eqT @a @b of
            Just Refl -> do
              ord <- evalIxE env ix
              peekElemOff p ord
            Nothing -> error "evalExprE: MTab type mismatch"
        Nothing -> error ("evalExprE: unbound MTab " <> show tid)
  ERunSTScalar _ prog -> evalSTProgScalarE env prog
  EGuardedAffine _ aff ix dv body ->
    withJanusType @a @e $
      withJanusType @Bool @e $ do
        srcOrd <- evalIxE env ix
        let (inB, dstOrd) = evalAffineForwardOrdE (leDimEnv env) aff srcOrd
        resRef <- newRef (scalarZeroE (Proxy @a))
        whenM_ inB $ do
          let env' = env {leIxVars = IM.insert dv dstOrd (leIxVars env)}
          v <- evalExprE env' body
          writeRef resRef v
        readRef resRef
  where
    evalHArgs :: HExprArgs ts -> m (HExprs e ts)
    evalHArgs HANil = pure HENil
    evalHArgs (HACons e rest) = HECons <$> evalExprE env e <*> evalHArgs rest

-- | Look up any non-row-major physical 'TensorLayout' and canonical dimensions
-- associated with @dig@ in 'LowerEnv'. Returns 'Nothing' when canonical row-major.
digestLayoutInfo :: LowerEnv m e -> Digest -> Maybe (TensorLayout, [Int])
digestLayoutInfo env dig =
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
  readPtrWithLayout (nodeLayoutInfo env node) (lookupNodePtr node env) flatOrd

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

evalMonoidCombineValE ::
  forall a m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  DimEnv ->
  MonoidSpec a ->
  e a ->
  e a ->
  m (e a)
evalMonoidCombineValE dEnv ms lhs rhs =
  withJanusType @a @e $ do
    lhs' <- if msShareLhs ms then letM lhs else pure lhs
    rhs' <- if msShareRhs ms then letM rhs else pure rhs
    let mEnv =
          (cleanMonoidEnv dEnv)
            { leScalarVars =
                IM.fromList
                  [ (msLhsVar ms, SomeExp lhs'),
                    (msRhsVar ms, SomeExp rhs')
                  ]
            }
    evalExprE mEnv (msCombine ms)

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

-- | Evaluate a sequence of fused 'SomeClusterBinding's for a single flat
-- iteration index @idx@, writing manifest outputs to memory and binding every
-- computed scalar into @leScalarVars@ for downstream cluster consumers.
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

evalRealPartE :: forall e a. (ExpJanus e, TensorScalar a) => e (Complex a) -> e a
evalRealPartE z
  | Just Refl <- eqT @a @Float = rePart z
  | Just Refl <- eqT @a @Double = rePart z
  | otherwise = error "evalRealPartE: unsupported complex base scalar"

evalImagPartE :: forall e a. (ExpJanus e, TensorScalar a) => e (Complex a) -> e a
evalImagPartE z
  | Just Refl <- eqT @a @Float = imPart z
  | Just Refl <- eqT @a @Double = imPart z
  | otherwise = error "evalImagPartE: unsupported complex base scalar"

evalMkComplexE :: forall e a. (ExpJanus e, TensorScalar a) => e a -> e a -> e (Complex a)
evalMkComplexE r i
  | Just Refl <- eqT @a @Float = mkComplex r i
  | Just Refl <- eqT @a @Double = mkComplex r i
  | otherwise = error "evalMkComplexE: unsupported complex base scalar"

evalUnOpE ::
  forall e a.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  ScalarUnOp a ->
  e a ->
  e a
evalUnOpE op x = case op of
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
  UConj -> scalarConjE (Proxy @a) x
  UNot -> lnot x
  where
    withNum :: (forall b. (Num (e b)) => e b -> e b) -> e a
    withNum f
      | Just Refl <- eqT @a @Float = f x
      | Just Refl <- eqT @a @Double = f x
      | Just Refl <- eqT @a @(Complex Float) = f x
      | Just Refl <- eqT @a @(Complex Double) = f x
      | Just Refl <- eqT @a @Int32 = f x
      | Just Refl <- eqT @a @Int64 = f x
      | Just Refl <- eqT @a @Word32 = f x
      | Just Refl <- eqT @a @Word64 = f x
      | otherwise = error "evalUnOpE: non-Num scalar"
    withFrac :: (forall b. (Fractional (e b)) => e b -> e b) -> e a
    withFrac f
      | Just Refl <- eqT @a @Float = f x
      | Just Refl <- eqT @a @Double = f x
      | Just Refl <- eqT @a @(Complex Float) = f x
      | Just Refl <- eqT @a @(Complex Double) = f x
      | otherwise = error "evalUnOpE: non-Fractional scalar"
    withFloat :: (forall b. (Floating (e b)) => e b -> e b) -> e a
    withFloat f
      | Just Refl <- eqT @a @Float = f x
      | Just Refl <- eqT @a @Double = f x
      | Just Refl <- eqT @a @(Complex Float) = f x
      | Just Refl <- eqT @a @(Complex Double) = f x
      | otherwise = error "evalUnOpE: non-Floating scalar"
    withSpec :: (forall b. (ExpSpecialMath e b) => e b -> e b) -> e a
    withSpec f
      | Just Refl <- eqT @a @Float = f x
      | Just Refl <- eqT @a @Double = f x
      | otherwise = error "evalUnOpE: non-SpecialMath scalar"

evalBinOpE ::
  forall e a.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a) =>
  ScalarBinOp a ->
  e a ->
  e a ->
  e a
evalBinOpE op x y = case op of
  BAdd -> withNum (+)
  BSub -> withNum (-)
  BMul -> withNum (*)
  BDiv -> withFrac (/)
  BPow -> withFloat (**)
  BFMod -> withSpec2 fmodE
  BQuot -> withInt quotient
  BRem -> withInt remainder
  BAnd -> x `land` y
  BOr -> x `lor` y
  where
    withSpec2 :: (forall b. (ExpSpecialMath e b) => e b -> e b -> e b) -> e a
    withSpec2 f
      | Just Refl <- eqT @a @Float = f x y
      | Just Refl <- eqT @a @Double = f x y
      | otherwise = error "evalBinOpE: non-SpecialMath scalar"
    withNum :: (forall b. (Num (e b)) => e b -> e b -> e b) -> e a
    withNum f
      | Just Refl <- eqT @a @Float = f x y
      | Just Refl <- eqT @a @Double = f x y
      | Just Refl <- eqT @a @(Complex Float) = f x y
      | Just Refl <- eqT @a @(Complex Double) = f x y
      | Just Refl <- eqT @a @Int32 = f x y
      | Just Refl <- eqT @a @Int64 = f x y
      | Just Refl <- eqT @a @Word32 = f x y
      | Just Refl <- eqT @a @Word64 = f x y
      | otherwise = error "evalBinOpE: non-Num scalar"
    withFrac :: (forall b. (Fractional (e b)) => e b -> e b -> e b) -> e a
    withFrac f
      | Just Refl <- eqT @a @Float = f x y
      | Just Refl <- eqT @a @Double = f x y
      | Just Refl <- eqT @a @(Complex Float) = f x y
      | Just Refl <- eqT @a @(Complex Double) = f x y
      | otherwise = error "evalBinOpE: non-Fractional scalar"
    withFloat :: (forall b. (Floating (e b)) => e b -> e b -> e b) -> e a
    withFloat f
      | Just Refl <- eqT @a @Float = f x y
      | Just Refl <- eqT @a @Double = f x y
      | Just Refl <- eqT @a @(Complex Float) = f x y
      | Just Refl <- eqT @a @(Complex Double) = f x y
      | otherwise = error "evalBinOpE: non-Floating scalar"
    withInt :: (forall b. (ExpIntegral e b) => e b -> e b -> e b) -> e a
    withInt f
      | Just Refl <- eqT @a @Int32 = f x y
      | Just Refl <- eqT @a @Int64 = f x y
      | Just Refl <- eqT @a @Word32 = f x y
      | Just Refl <- eqT @a @Word64 = f x y
      | otherwise = error "evalBinOpE: non-Integral scalar"

evalCmpOpE :: forall e a. (ExpJanus e, TensorScalar a) => ScalarCmpOp -> e a -> e a -> e Bool
evalCmpOpE op x y = withCmp go
  where
    go :: forall b. (ExpEq e b, ExpOrd e b) => e b -> e b -> e Bool
    go a b = case op of
      CEq -> a `eq` b
      CNe -> a `ne` b
      CLt -> a `lt` b
      CLe -> a `le` b
      CGt -> a `gt` b
      CGe -> a `ge` b
    withCmp :: (forall b. (ExpEq e b, ExpOrd e b) => e b -> e b -> e Bool) -> e Bool
    withCmp f
      | Just Refl <- eqT @a @Float = f x y
      | Just Refl <- eqT @a @Double = f x y
      | Just Refl <- eqT @a @Int32 = f x y
      | Just Refl <- eqT @a @Int64 = f x y
      | Just Refl <- eqT @a @Word32 = f x y
      | Just Refl <- eqT @a @Word64 = f x y
      | Just Refl <- eqT @a @Bool = case op of
          CEq -> x `eq` y
          CNe -> x `ne` y
          CLt -> lnot x `land` y
          CLe -> lnot x `lor` y
          CGt -> x `land` lnot y
          CGe -> x `lor` lnot y
      | otherwise = error "evalCmpOpE: unsupported scalar"

evalCastE ::
  forall e a b.
  (ExpJanus e, ExpSpecialMath e Float, ExpSpecialMath e Double, TensorScalar a, TensorScalar b) =>
  e a ->
  e b
evalCastE x
  | Just Refl <- eqT @a @b = x
  -- Bool -> numeric
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Float = fromBool x
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Double = fromBool x
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Int32 = fromBool x
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Int64 = fromBool x
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Word32 = fromBool x
  | Just Refl <- eqT @a @Bool, Just Refl <- eqT @b @Word64 = fromBool x
  -- numeric -> Bool
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Float = toBool x
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Double = toBool x
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Int32 = toBool x
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Int64 = toBool x
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Word32 = toBool x
  | Just Refl <- eqT @b @Bool, Just Refl <- eqT @a @Word64 = toBool x
  -- Float <-> Double
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Double = toFloating x
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Float = toFloating x
  -- Real <-> Complex & Complex Float <-> Complex Double
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @(Complex Float) = mkComplex x 0
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @(Complex Double) = mkComplex x 0
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @(Complex Double) = mkComplex (toFloating x) 0
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @(Complex Float) = mkComplex (toFloating x) 0
  | Just Refl <- eqT @a @(Complex Float), Just Refl <- eqT @b @(Complex Double) = mkComplex (toFloating (rePart x)) (toFloating (imPart x))
  | Just Refl <- eqT @a @(Complex Double), Just Refl <- eqT @b @(Complex Float) = mkComplex (toFloating (rePart x)) (toFloating (imPart x))
  | Just Refl <- eqT @a @(Complex Float), Just Refl <- eqT @b @Float = rePart x
  | Just Refl <- eqT @a @(Complex Double), Just Refl <- eqT @b @Double = rePart x
  -- Float/Double -> Int/Word (C-style truncation toward zero)
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Int64 = truncToInt64E x
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Int32 = truncToInt32E x
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Word64 = truncToWord64E x
  | Just Refl <- eqT @a @Double, Just Refl <- eqT @b @Word32 = truncToWord32E x
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Int64 = truncToInt64E x
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Int32 = truncToInt32E x
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Word64 = truncToWord64E x
  | Just Refl <- eqT @a @Float, Just Refl <- eqT @b @Word32 = truncToWord32E x
  -- Int/Word -> Float/Double
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Float = toFloating x
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Double = toFloating x
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Float = toFloating x
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Double = toFloating x
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Float = toFloating x
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Double = toFloating x
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Float = toFloating x
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Double = toFloating x
  -- Int/Word <-> Int/Word
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Int64 = toIntegral x
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Int32 = toIntegral x
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Word32 = toIntegral x
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Int32 = toIntegral x
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Word64 = toIntegral x
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Int64 = toIntegral x
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Word64 = toIntegral x
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Word32 = toIntegral x
  | Just Refl <- eqT @a @Int32, Just Refl <- eqT @b @Word64 = toIntegral x
  | Just Refl <- eqT @a @Word64, Just Refl <- eqT @b @Int32 = toIntegral x
  | Just Refl <- eqT @a @Int64, Just Refl <- eqT @b @Word32 = toIntegral x
  | Just Refl <- eqT @a @Word32, Just Refl <- eqT @b @Int64 = toIntegral x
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

-- | Default serial lowering hooks (portable CPU, 'IO', 'ERunSTScalar', and
-- single-thread CUDA).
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
            rangeM 0 n $ \i -> do
              let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
              _ <- evalSTStmtsWithHooks hooks extraBuf curOff env1 inits body
              pure (),
          sthReduce = evalSTReduceSerial,
          sthContractUpdate = evalSTContractUpdateGeneric
        }

-- | Portable serial monoid reduction for 'STReduce'.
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
  case lowerMonoidSpec mon of
    LoweredMonoid (_ :: Proxy acc) emptyM injectM combineM finalizeM ->
      withJanusType @a @e $
        withJanusType @acc @e $ do
          let dEnv = leDimEnv env
              n = fromIntegral (sixEvalSize dEnv sh) :: e Int64
          accRef <- emptyM dEnv >>= newRef
          rangeHintM (LoopHint (Just 4) True 1) 0 n $ \i -> do
            let env' = env {leIxVars = IM.insert v i (leIxVars env)}
            val <- evalExprE env' bodyE
            cur <- readRef accRef
            inj <- injectM dEnv val
            nxt <- combineM dEnv cur inj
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
  STNewRef rid (initE :: RawExpr b) ->
    withJanusType @b @e $ do
      v <- evalExprE env initE
      r <- newRef v
      pure (env {leSTRefs = IM.insert rid (SomeRef r) (leSTRefs env)}, extraOff)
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
          initElem :: e Int64 -> m (e b)
          initElem = case IM.lookup tid inits of
            Just (SomeSTInit _ lv (initExpr :: RawExpr c)) ->
              case eqT @b @c of
                Just Refl -> \i -> evalExprE (env {leIxVars = IM.insert lv i (leIxVars env)}) initExpr
                Nothing -> readNodeElemE env initNode
            Nothing -> readNodeElemE env initNode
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
    let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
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
    whileM true $ \cont -> do
      c <- evalExprE env cond
      ifThenElseM_
        c
        (evalSTStmtsWithHooks hooks extraBuf extraOff env inits body >> pure ())
        (writeRef cont false)
    pure (env, extraOff)
  STWhen cond body -> do
    c <- evalExprE env cond
    whenM_ c (evalSTStmtsWithHooks hooks extraBuf extraOff env inits body >> pure ())
    pure (env, extraOff)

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
            rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral n) $ \i ->
              getVal i >>= \v -> pokeElemOff dstPtr v i,
          sthWriteMTab = \dstPtr ord v -> pokeElemOff dstPtr v ord,
          sthParFor = \extraBuf curOff curEnv inits sh v body -> do
            let n = sixEvalSize (leDimEnv curEnv) sh
                outerRefs = IM.keysSet (leSTRefs curEnv)
                canPar =
                  ccUseParallel cfg
                    && n >= ccParallelThreshold cfg
                    && n >= 2
                    && not (stStmtsWriteOuterRefs outerRefs body)
                    && not (stStmtsAllocMTab body)
            if canPar
              then do
                let inputPairs = Map.toAscList (leInputs curEnv)
                    inputNames = map fst inputPairs
                    extraOutPairs = Map.toAscList (leExtraOuts curEnv)
                    extraOutDigs = map fst extraOutPairs
                    mtabPairs = IM.toAscList (leSTMTabs curEnv)
                    ixPairs = IM.toAscList (leIxVars curEnv)
                    scPairs = IM.toAscList (leScalarVars curEnv)
                    refPairs = IM.toAscList (leSTRefs curEnv)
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
                let ptrItems =
                      map SPIPtr
                        ( leScratch curEnv
                            : leRootOut curEnv
                            : extraBuf
                            : map snd extraOutPairs
                            <> map snd inputPairs
                            <> [ withJanusType @b @e (fromVoidPtr (toVoidPtr p) :: e (Ptr Word8))
                                 | (_, SomeMTabPtr _ (p :: e (Ptr b))) <- mtabPairs
                               ]
                        )
                    ixItems = [SPIScalar iv | (_, iv) <- ixPairs]
                    scItems = [SPIScalar sv | (_, SomeExp sv) <- scPairs]
                    allItems = ptrItems <> ixItems <> scItems <> refVals
                    nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
                    grain = max 1 (min (max 16 (n `div` (4 * nCores))) (max 1 (n `div` nCores)))
                    workerCfg = cfg {ccUseParallel = False}
                withPackedItems allItems $ \packedArgs unpackArgs ->
                  parallelForRangeM "tensor_st_parfor" 0 (fromIntegral n) (fromIntegral grain) packedArgs $
                    \(_ :: e0 Int32) lo hi wArgs ->
                      case unpackArgs wArgs of
                        (SPIPtr wScratch : SPIPtr wRootOut : SPIPtr wExtraBuf : rest0) -> do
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
                                    leSTRefs = IM.fromList wRefs,
                                    leSTMTabs = IM.fromList (zipWith rebuildMTab mtabPairs wMTabItems)
                                  }
                              workerHooks = cpuSTHooks NoCPUSIMD workerCfg
                          rangeM lo hi $ \i -> do
                            let env1 = wEnv {leIxVars = IM.insert v i (leIxVars wEnv)}
                            _ <- evalSTStmtsWithHooks workerHooks wExtraBuf curOff env1 inits body
                            pure ()
                        _ -> error "cpuSTHooks: packed arg unpack mismatch"
              else
                rangeM 0 (fromIntegral n) $ \i -> do
                  let env1 = curEnv {leIxVars = IM.insert v i (leIxVars curEnv)}
                  _ <- evalSTStmtsWithHooks hooks extraBuf curOff env1 inits body
                  pure (),
          sthReduce = evalSTReduceSerial,
          sthContractUpdate = evalSTContractUpdateCPU simdDict cfg
        }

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
              runGemm mm nn kk pA sldA pB sldB pC sldC =
                case simdDict of
                  HasCPUSIMD | allowSimd ->
                    blisGemmUpdateSIMD usePar nCores vwHint tA tB wbMode mm nn kk pA sldA pB sldB pC sldC
                  _ ->
                    blisGemmUpdateGeneric tA tB wbMode mm nn kk pA sldA pB sldB pC sldC
          case tri of
            STTriNone ->
              runGemm mE nE kE aPtr ldA bPtr ldB cPtr ldC
            _
              | isSelfSyrk ->
                  let uplo = case tri of STTriLower -> LowerTri; _ -> UpperTri
                   in case simdDict of
                        HasCPUSIMD | allowSimd ->
                          blisSyrkUpdateSIMD usePar nCores vwHint uplo tA wbMode mE kE aPtr ldA cPtr ldC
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
                      readS op ptr ld r c = do
                        let idx = case op of STOpNoTrans -> r * ld + c; _ -> c * ld + r
                        v <- peekElemOff ptr idx
                        pure $ case op of STOpConjTrans -> scalarConjE (Proxy @a) v; _ -> v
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
                          runGemm curI (minI i0 nE) kE (aRowPtr i0) ldA bPtr ldB (ptrIndex cPtr (i0 * ldC)) ldC
                      STTriUpper -> do
                        let j0 = i0 + curI
                            remN = nE - j0
                        whenM_ (remN `gt` 0) $
                          runGemm curI remN kE (aRowPtr i0) ldA (bColPtr j0) ldB (ptrIndex cPtr (i0 * ldC + j0)) ldC
    _ -> evalSTContractUpdateGeneric pSR mode sA sB sC tri env

-- | Copy all output 'MTab's of a multi-output 'STMultiCall' to their target
-- digest buffers (honoring Morton\/Hilbert\/strided layouts via 'writeDigestElemE').
copySTMultiOutsCPU ::
  forall outs m e.
  (CmdJanus m e, CmdStackArray m e, ExpPair e, ExpSpecialMath e Float, ExpSpecialMath e Double) =>
  Digest ->
  STOutSpecs outs ->
  LowerEnv m e ->
  m ()
copySTMultiOutsCPU callD = go 0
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
      EGuardedAffine d aff ix dv body -> EGuardedAffine d aff (goIx rm mm ix) dv (goE rm mm body)
      other -> other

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
withScratchBytes policy isStatic scratchBytes mCallerBuf k
  | scratchBytes <= 0 = k nullPtr
  | otherwise = case policy of
      ScratchCallerBuf ->
        case mCallerBuf of
          Just buf -> k buf
          Nothing -> error "withScratchBytes: ScratchCallerBuf requires caller scratch buffer"
      ScratchAuto budget
        | isStatic && scratchBytes <= budget ->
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
  if ccUseParallel cfg && totalElems >= ccParallelThreshold cfg
    then do
      let inputPairs = Map.toAscList (leInputs env)
          inputNames = map fst inputPairs
          extraOutPairs = Map.toAscList (leExtraOuts env)
          extraOutDigs = map fst extraOutPairs
          nExtra = length extraOutPairs
          allPtrs = leScratch env : leRootOut env : map snd extraOutPairs <> map snd inputPairs
          nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
          grain = max 1 (min (max 64 (totalElems `div` (4 * nCores))) (max 1 (totalElems `div` max 1 nCores)))
      withPackedPtrs allPtrs $ \packedArgs unpackArgs ->
        parallelForRangeM label 0 (fromIntegral totalElems) (fromIntegral grain) packedArgs $
          \_ lo hi wArgs ->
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
                          leSTRefs = IM.empty,
                          leSTMTabs = IM.empty
                        }
                 in chunkBody wEnv lo hi
              _ -> error "dispatchRangeCPU: packed pointer unpack mismatch"
    else chunkBody env 0 (fromIntegral totalElems)

-- | SIMD-capable parallel range dispatcher honoring Phase-3 'CPUMicroSchedule'
-- parallelism and grain-size hints.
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
      schedGrain = maybe 0 cmsGrainSize mSched
      nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
   in if not schedDisablesPar && ccUseParallel cfg && totalWork >= ccParallelThreshold cfg && rangeLen >= 2 && nCores >= 2
        then do
          let inputPairs = Map.toAscList (leInputs env)
              inputNames = map fst inputPairs
              extraOutPairs = Map.toAscList (leExtraOuts env)
              extraOutDigs = map fst extraOutPairs
              nExtra = length extraOutPairs
              allPtrs = leScratch env : leRootOut env : map snd extraOutPairs <> map snd inputPairs
              grainDef = max 1 ((rangeLen + nCores - 1) `div` nCores)
              grain = if schedGrain > 0 then max 1 (min rangeLen schedGrain) else grainDef
          withPackedPtrs allPtrs $ \packedArgs unpackArgs ->
            parallelForRangeSIMDM label 0 (fromIntegral rangeLen) (fromIntegral grain) packedArgs $
              \_ lo hi wArgs ->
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
                              leSTRefs = IM.empty,
                              leSTMTabs = IM.empty
                            }
                     in chunkBody wEnv lo hi
                  _ -> error "dispatchRangeCPUSIMD: packed pointer unpack mismatch"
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
  (env', _) <- evalSTStmtsWithHooks (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty (smcStmts call)
  copySTMultiOutsCPU callD (smcOuts call) env'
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
      dispatchRangeCPU cfg "tensor_for" nElems env $ \wEnv lo hi ->
        let outPtr = lookupNodePtr node wEnv
         in lowerForSlice outPtr v body wEnv lo hi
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
      lowerAccumStmtsCPU cfg cm node (lookupNodePtr node env) env stms
    NRunST _ _ (STProgram stms resId) -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      (env', _) <- evalSTStmtsWithHooks (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty stms
      copyFrozenMTab resId (lookupNodePtr node env) env' nElems
    NRunSTOut _ call _ -> do
      let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
      (env', _) <- evalSTStmtsWithHooks (cpuSTHooks simdDict cfg) extraBuf 0 env IM.empty (smcStmts call)
      copySTMultiOutsCPU (smcDigest call) (smcOuts call) env'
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

copySlice :: forall a m e. (CmdJanus m e, TensorScalar a) => e (Ptr a) -> e (Ptr a) -> e Int64 -> e Int64 -> m ()
copySlice src dst lo hi =
  withJanusType @a @e $
    rangeHintM (LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}) lo hi $ \i -> do
      v <- peekElemOff src i
      pokeElemOff dst v i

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
  withJanusType @a @e $
    rangeHintM (LoopHint {lhUnroll = Nothing, lhIvdep = True, lhStep = 1}) lo hi $ \i -> do
      let env' = env {leIxVars = IM.insert v i (leIxVars env)}
      val <- evalExprE env' body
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
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumStmtsCPU cfg cm node outPtr env = mapM_ go
  where
    go :: AccumStmt i a -> m ()
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          monoidSpecAtomicUpdate (leDimEnv env) cm (ptrIndex outPtr ord) val
      AccumParFor sh v body -> do
        let n = sixEvalSize (leDimEnv env) sh
        if IM.null (leIxVars env) && ccUseParallel cfg && n >= ccParallelThreshold cfg
          then dispatchRangeCPU cfg "tensor_accum_par" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
            withJanusType @a @e0 $
              let wOut = lookupNodePtr node wEnv
               in rangeM lo hi $ \j ->
                    let wEnv' = wEnv {leIxVars = IM.insert v j (leIxVars wEnv)}
                     in lowerAccumSerial cm wOut wEnv' body
          else rangeM 0 (fromIntegral n) $ \j ->
            let env' = env {leIxVars = IM.insert v j (leIxVars env)}
             in lowerAccumSerial cm outPtr env' body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

lowerAccumSerial ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  MonoidSpec a ->
  e (Ptr a) ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumSerial cm outPtr env = mapM_ go
  where
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          monoidSpecAtomicUpdate (leDimEnv env) cm (ptrIndex outPtr ord) val
      AccumParFor sh v body -> do
        let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
        rangeM 0 n $ \j ->
          lowerAccumSerial cm outPtr (env {leIxVars = IM.insert v j (leIxVars env)}) body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

lowerAccumSerialDigest ::
  forall i a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool -> -- useAtomic (True inside parallel workers; False on serial CPU path)
  MonoidSpec a ->
  Digest ->
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumSerialDigest useAtomic cm dig env = mapM_ go
  where
    go = \case
      AccumWrite ix valE ->
        withJanusType @a @e $ do
          ord <- evalIxE env ix
          val <- evalExprE env valE
          if useAtomic
            then atomicUpdateDigestElemE @a cm env dig ord val
            else serialUpdateDigestElemE @a cm env dig ord val
      AccumParFor sh v body -> do
        let n = fromIntegral (sixEvalSize (leDimEnv env) sh) :: e Int64
        rangeM 0 n $ \j ->
          lowerAccumSerialDigest useAtomic cm dig (env {leIxVars = IM.insert v j (leIxVars env)}) body
      AccumWhen c body -> do
        cond <- evalExprE env c
        whenM_ cond (mapM_ go body)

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
    rangeM 0 (fromIntegral nElems) $ \i -> do
      c <- readRef carryRef
      x <- peekElemOff srcPtr i
      let env' =
            env
              { leScalarVars =
                  IM.insert cVar (SomeExp c) (IM.insert xVar (SomeExp x) (leScalarVars env))
              }
      nxt <- evalExprE env' stepE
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
            fin <- finalizeM dEnv nxt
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
  if ccUseParallel cfg && nElems >= 2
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
        (True, HasCPUSIMD, Just (CPUKernelSIMDLowering simdBody)) ->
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
          (True, HasCPUSIMD) ->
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
  ClusterFor _ cfSh nElems ixVar bindings ->
    let mCpuSched = case mClSched of
          Just (ClusterScheduleCPU cs) -> Just cs
          _ -> Nothing
        hasCustomLay dig = isJust (digestLayoutInfo env dig)
        lowerScalarFor =
          let unrollF = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just u; [] -> Nothing of
                Just u | u > 1 -> Just (min 4 u)
                _ -> Nothing
              hint = LoopHint {lhUnroll = unrollF, lhIvdep = True, lhStep = 1}
           in dispatchRangeCPU cfg "tensor_cfor" nElems env $ \wEnv lo hi ->
                rangeHintM hint lo hi $ \i -> do
                  let wEnv' = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                  _ <- evalClusterBindings wEnv' i bindings
                  pure ()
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
          (forall m0 e0. (CmdParSIMDWorker m0 e0) => LowerEnv m0 e0 -> e0 Int64 -> m0 ()) ->
          m ()
        lowerVecFor pV _ vp emitStep =
          let vInt = fromIntegral (natVal pV) :: Int
              allowUnroll = case mCpuSched >>= \cs -> case cmsUnroll cs of ((_, u) : _) -> Just (min 4 u); [] -> Nothing of
                Just u | u > 1 -> Just u
                _ -> Just 2
              vHint = LoopHint {lhUnroll = allowUnroll, lhIvdep = True, lhStep = 1}
           in if vpFlat vp
                then do
                  let nVecTotal = nElems `div` vInt
                      vecEnd = nVecTotal * vInt
                  dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_vec" nElems nVecTotal env $ \wEnv lo hi ->
                    rangeHintM vHint lo hi $ \q ->
                      emitStep wEnv (q * fromIntegral vInt)
                  when (vecEnd < nElems) $
                    rangeM (fromIntegral vecEnd) (fromIntegral nElems) $ \i -> do
                      let env' = env {leIxVars = IM.insert ixVar i (leIxVars env)}
                      _ <- evalClusterBindings env' i bindings
                      pure ()
                else do
                  let nOuter = vpOuterDim vp
                      nInner = vpInnerDim vp
                      nVecRow = nInner `div` vInt
                      vecEndRow = nVecRow * vInt
                  dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_vec_rows" nElems nOuter env $ \wEnv rLo rHi ->
                    rangeM rLo rHi $ \row -> do
                      let rowBase = row * fromIntegral nInner
                      rangeHintM vHint 0 (fromIntegral nVecRow) $ \q ->
                        emitStep wEnv (rowBase + q * fromIntegral vInt)
                      when (vecEndRow < nInner) $
                        rangeM (fromIntegral vecEndRow) (fromIntegral nInner) $ \c -> do
                          let idx = rowBase + c
                              wEnv' = wEnv {leIxVars = IM.insert ixVar idx (leIxVars wEnv)}
                          _ <- evalClusterBindings wEnv' idx bindings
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
              vcLookupOutPtr = \d -> lookupDigestPtr d wEnv
            }
     in case (ccEnableTiling cfg, matchTiledPermuteND (leDimEnv env) cfSh ixVar bindings) of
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
            case (ccEnableTiling cfg, matchStencil1D (leDimEnv env) hasCustomLay cfSh nElems ixVar bindings) of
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
                case (simdDict, ccEnableSIMD cfg && ccPrecisionPolicy cfg /= PrecisionIEEE, matchTopReduce (leDimEnv env) hasCustomLay bindings) of
                  (HasCPUSIMD, True, Just (TopReduceMatch redMon (_ :: Proxy redA) redDim redVar body dig sVar isMan postBs (Just opTag) True)) ->
                    let simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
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
                                  reduceSlice wEnv kLo kHi =
                                    withJanusType @redA @e0 $
                                      withJanusType @redAcc @e0 $
                                        withJanusType @Int64 @e0 $ do
                                          let dEnv = leDimEnv wEnv
                                              vE0 = fromIntegral vInt :: e0 Int64
                                              len = kHi - kLo
                                              nVec = len `quotient` vE0
                                              nVec4 = nVec `quotient` 4
                                              v4End = nVec4 * 4
                                              vecEnd = kLo + nVec * vE0
                                              redCB =
                                                VecCallbacks
                                                  { vcEvalScalar = \bOrd ex -> evalExprE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ex,
                                                    vcEvalIx = \bOrd ix -> evalIxE (wEnv {leIxVars = IM.insert redVar bOrd (leIxVars wEnv)}) ix,
                                                    vcReadNode = \nd ord -> readNodeElemE wEnv nd ord,
                                                    vcLookupNodePtr = \nd -> lookupNodePtr nd wEnv,
                                                    vcLookupOutPtr = \d -> lookupDigestPtr d wEnv
                                                  }
                                              emptyV = vSimdEmpty @e0 @v
                                          a0 <- newRef emptyV
                                          a1 <- newRef emptyV
                                          a2 <- newRef emptyV
                                          a3 <- newRef emptyV
                                          rangeHintM (LoopHint (Just 2) True 1) 0 nVec4 $ \q -> do
                                            let base = kLo + q * 4 * vE0
                                            v0 <- emitReduceBodyVecStep pV (Proxy @redA) True redVar redCB base body
                                            v1 <- emitReduceBodyVecStep pV (Proxy @redA) True redVar redCB (base + vE0) body
                                            v2 <- emitReduceBodyVecStep pV (Proxy @redA) True redVar redCB (base + 2 * vE0) body
                                            v3 <- emitReduceBodyVecStep pV (Proxy @redA) True redVar redCB (base + 3 * vE0) body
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
                                            vq <- emitReduceBodyVecStep pV (Proxy @redA) True redVar redCB (kLo + q * vE0) body
                                            readRef combRef >>= \c -> writeRef combRef (vSimdCombine c vq)
                                          vFin <- readRef combRef
                                          sAccRef <- injectM dEnv (vSimdReduce vFin) >>= newRef
                                          rangeM vecEnd kHi $ \k -> do
                                            val <- evalExprE (wEnv {leIxVars = IM.insert redVar k (leIxVars wEnv)}) body
                                            cur <- readRef sAccRef
                                            inj <- injectM dEnv val
                                            nxt <- combineM dEnv cur inj
                                            writeRef sAccRef nxt
                                          finAcc <- readRef sAccRef
                                          finalizeM dEnv finAcc
                                  nCores = max 1 (cpuNumCores (ccHardwareProfile cfg))
                               in if nElems == 1 && redDim >= 1024 && ccUseParallel cfg && nCores >= 2 && fmap cmsParallelAxes mCpuSched /= Just []
                                    then withJanusType @redA @e $
                                      withJanusType @redAcc @e $ do
                                        let dEnv = leDimEnv env
                                            nChunks = min 32 nCores
                                            chunkSz = (redDim + nChunks - 1) `div` nChunks
                                            actualC = (redDim + chunkSz - 1) `div` chunkSz
                                        withPanelBuffer @redA actualC $ \partBuf -> do
                                          withEnvLocalArgs env $ \envArgs rebuildEnv -> do
                                            let pArgs = LACons partBuf envArgs
                                            parallelForRangeSIMDM "tensor_cfor_red_par" 0 (fromIntegral actualC) 1 pArgs $
                                              \_ cLo cHi (LACons wPart wEnvArgs) ->
                                                withRedCaps $ do
                                                  let wEnv0 = rebuildEnv wEnvArgs
                                                      wEnv = wEnv0 {leIxVars = IM.insert ixVar 0 (leIxVars wEnv0)}
                                                      redE0 = fromIntegral redDim
                                                      cSz0 = fromIntegral chunkSz
                                                  rangeM cLo cHi $ \c -> do
                                                    let lo = c * cSz0
                                                        hiRaw = lo + cSz0
                                                        hi = ifThenElse (hiRaw `lt` redE0) hiRaw redE0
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
                                          when isMan $ writeDigestElemE @redA env dig fin 0
                                          let envPost = env {leIxVars = IM.insert ixVar 0 (leIxVars env), leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env)}
                                          _ <- evalClusterBindings envPost 0 postBs
                                          pure ()
                                    else dispatchRangeCPUSIMD cfg mCpuSched "tensor_cfor_red" (nElems * redDim) nElems env $ \wEnv lo hi ->
                                      withRedCaps $
                                        rangeM lo hi $ \outI -> do
                                          let wEnvOut = wEnv {leIxVars = IM.insert ixVar outI (leIxVars wEnv)}
                                          fin <- reduceSlice wEnvOut 0 (fromIntegral redDim)
                                          when isMan $ writeDigestElemE @redA wEnvOut dig fin outI
                                          let wEnvPost = wEnvOut {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnvOut)}
                                          _ <- evalClusterBindings wEnvPost outI postBs
                                          pure ()
                     in case (opTag, eqT @redA @Float, eqT @redA @Double) of
                          (SimdRedAdd, Just Refl, _) ->
                            let vw = vwFor 4
                             in if vw >= 16 && redDim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                          (SimdRedMax, Just Refl, _) ->
                            let vw = vwFor 4
                             in if vw >= 16 && redDim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                          (SimdRedMin, Just Refl, _) ->
                            let vw = vwFor 4
                             in if vw >= 16 && redDim >= 16 then runSimdReduce (Proxy @16) id else if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else runSimdReduce (Proxy @4) id
                          (SimdRedAdd, _, Just Refl) ->
                            let vw = vwFor 8
                             in if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && redDim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                          (SimdRedMax, _, Just Refl) ->
                            let vw = vwFor 8
                             in if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && redDim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                          (SimdRedMin, _, Just Refl) ->
                            let vw = vwFor 8
                             in if vw >= 8 && redDim >= 8 then runSimdReduce (Proxy @8) id else if vw >= 4 && redDim >= 4 then runSimdReduce (Proxy @4) id else runSimdReduce (Proxy @2) id
                          _ -> lowerScalarFor
                  _ ->
                    case (simdDict, ccEnableSIMD cfg, analyzeClusterForVec (leDimEnv env) hasCustomLay cfSh nElems ixVar bindings) of
                      (HasCPUSIMD, True, Just vp) ->
                        let allowFMA = ccPrecisionPolicy cfg /= PrecisionIEEE
                            simdBytes = max 16 (cpuSimdBytes (ccHardwareProfile cfg))
                            vwFor elemB =
                              let hwDef = max 1 (simdBytes `div` elemB)
                               in case mCpuSched of
                                    Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
                                    _ -> hwDef
                         in case vpKind vp of
                              VecFloat ->
                                let vw = vwFor 4
                                 in if vw <= 1
                                      then lowerScalarFor
                                      else
                                        if vw >= 16 && vpInnerDim vp >= 16
                                          then lowerVecFor (Proxy @16) (Proxy @Float) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @16) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                                          else
                                            if vw >= 8 && vpInnerDim vp >= 8
                                              then lowerVecFor (Proxy @8) (Proxy @Float) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @8) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                                              else lowerVecFor (Proxy @4) (Proxy @Float) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @4) (Proxy @Float) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                              VecDouble ->
                                let vw = vwFor 8
                                 in if vw <= 1
                                      then lowerScalarFor
                                      else
                                        if vw >= 8 && vpInnerDim vp >= 8
                                          then lowerVecFor (Proxy @8) (Proxy @Double) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @8) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                                          else
                                            if vw >= 4 && vpInnerDim vp >= 4
                                              then lowerVecFor (Proxy @4) (Proxy @Double) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @4) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                                              else lowerVecFor (Proxy @2) (Proxy @Double) vp (\wEnv bOrd -> emitClusterForVecStep (Proxy @2) (Proxy @Double) allowFMA (vpFlat vp) ixVar (mkVecCB wEnv) bOrd bindings)
                      _ -> lowerScalarFor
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
  ClusterAssocScan _ mon _ nElems ixVar preBs (inE :: RawExpr elemA) dig sVar isMan _ postBs _ ->
    case lowerMonoidSpec mon of
      LoweredMonoid (_ :: Proxy scanAcc) emptyM injectM combineM finalizeM ->
        let dEnv = leDimEnv env
         in if shouldUseKoggeStoneCPU cfg nElems && ccUseParallel cfg && nElems >= 2
              then withJanusType @scanAcc @e $
                withJanusType @elemA @e $
                  withJanusType @Int64 @e $ do
                    let preHasManifest = any (\(SomeClusterBinding _ _ isM _ _ _) -> isM) preBs
                        nCores = max 2 (cpuNumCores (ccHardwareProfile cfg))
                        nChunks =
                          if not preHasManifest
                            then max 2 (min 32 (min nCores (nElems `div` 256)))
                            else max 2 (min 64 (nElems `div` 256))
                        chunkSz = (nElems + nChunks - 1) `div` nChunks
                        actualChunks = (nElems + chunkSz - 1) `div` chunkSz
                        align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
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
                                        fin <- finalizeM dEnv nxt
                                        when isMan $ writeDigestElemE @elemA wEnv1 dig fin i
                                        let wEnv2 = wEnv1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnv1)}
                                        _ <- evalClusterBindings wEnv2 i postBs
                                        pure ()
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
                          pokeElemOff blkTotPtr nxt (c + 1)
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
                                  prefix <- peekElemOff wOff c
                                  accRef <- newRef prefix
                                  rangeHintM hint iLo iHi $ \i -> do
                                    let wEnv0 = wEnv {leIxVars = IM.insert ixVar i (leIxVars wEnv)}
                                    wEnv1 <- evalClusterBindings wEnv0 i preBs
                                    x <- evalExprE wEnv1 inE
                                    cur <- readRef accRef
                                    inj <- injectM dEnv x
                                    nxt <- combineM dEnv cur inj
                                    writeRef accRef nxt
                                    fin <- finalizeM dEnv nxt
                                    when isMan $ writeDigestElemE @elemA wEnv1 dig fin i
                                    let wEnv2 = wEnv1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars wEnv1)}
                                    _ <- evalClusterBindings wEnv2 i postBs
                                    pure ()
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
                                    _ <- evalClusterBindings wEnv1 i postBs
                                    pure ()
              else withJanusType @scanAcc @e $
                withJanusType @elemA @e $ do
                  accRef <- emptyM dEnv >>= newRef
                  rangeM 0 (fromIntegral nElems) $ \i -> do
                    let env0 = env {leIxVars = IM.insert ixVar i (leIxVars env)}
                    env1 <- evalClusterBindings env0 i preBs
                    x <- evalExprE env1 inE
                    cur <- readRef accRef
                    inj <- injectM dEnv x
                    nxt <- combineM dEnv cur inj
                    writeRef accRef nxt
                    fin <- finalizeM dEnv nxt
                    when isMan $
                      writeDigestElemE @elemA env1 dig fin i
                    let env2 = env1 {leScalarVars = IM.insert sVar (SomeExp fin) (leScalarVars env1)}
                    _ <- evalClusterBindings env2 i postBs
                    pure ()
  ClusterScatter _ _ nSrc srcVar preBs scats -> do
    forM_ scats $ \(SomeScatterOp sDig cm _ nDst _ _ (_ :: RawExpr scA)) ->
      let physDst = digestPhysicalSize env sDig nDst
       in dispatchRangeCPU cfg "tensor_cscat_init" physDst env $ \wEnv lo hi ->
            lowerFillZero @scA (leDimEnv wEnv) cm (lookupDigestPtr @scA sDig wEnv) lo hi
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
  ClusterRunAccum _ dig cm _ nElems _ (AccumProgram (stms :: [AccumStmt accI accA])) -> do
    let physElems = digestPhysicalSize env dig nElems
    dispatchRangeCPU cfg "tensor_cacc_init" physElems env $ \wEnv lo hi ->
      lowerFillZero @accA (leDimEnv wEnv) cm (lookupDigestPtr @accA dig wEnv) lo hi
    lowerAccumStmtsClusterCPU @accI @accA cfg cm dig env stms
  ClusterRunST _ (_ :: Proxy stA) dig sVar isMan _ nElems _ (STProgram stms resId) inits ixVar postBs _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
    (env', _) <- evalSTStmtsWithHooks (cpuSTHooks simdDict cfg) extraBuf 0 env inits stms
    copyFrozenMTabWithPost @stA resId dig sVar isMan ixVar postBs env' nElems
  ClusterRunSTMulti _ callD call _ inits _ -> do
    let extraBuf = ptrAdd (leScratch env) (fromIntegral extraBaseOff)
    (env', _) <- evalSTStmtsWithHooks (cpuSTHooks simdDict cfg) extraBuf 0 env inits (smcStmts call)
    copySTMultiOutsCPU callD (smcOuts call) env'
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
                fin <- finalizeM nxt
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
  LowerEnv m e ->
  [AccumStmt i a] ->
  m ()
lowerAccumStmtsClusterCPU cfg cm dig env = mapM_ go
  where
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
          then dispatchRangeCPU cfg "tensor_cacc_par" n env $ \(wEnv :: LowerEnv m0 e0) lo hi ->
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
              (True, HasCPUSIMD) ->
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
          !plan = scheduleNode (ccPlanConfig cfg) dEnv fused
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
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
            forM_ (spStages plan) $ \stg ->
              let ov = if stDigest stg == spRootDigest plan then mTreeOverride else Nothing
               in lowerStageCPU simdDict cfg ov extraBaseOff env stg
        PreparedILP cplan extraBaseOff ->
          withScratchBytes (ccScratchPolicy cfg) (cpIsStatic cplan) (cpScratchBytes cplan) mCallerScratch $ \scratchPtr -> do
            let env =
                  LowerEnv
                    { leDimEnv = dEnv,
                      leInputs = rawInputs,
                      leScratch = scratchPtr,
                      leSlots = cpSlots cplan,
                      leAliases = cpAliases cplan,
                      leRootDigest = cpRootDigest cplan,
                      leRootOut = rootOutPtr,
                      leExtraOuts = Map.empty,
                      leLayouts = cpLayouts cplan,
                      leLayoutDims = cpLayoutDims cplan,
                      leIxVars = IM.empty,
                      leScalarVars = IM.empty,
                      leSTRefs = IM.empty,
                      leSTMTabs = IM.empty
                    }
            forM_ (zip [0 :: Int ..] (cpClusters cplan)) $ \(stepIdx, cl) ->
              let stepEnv = env {leSlots = IM.findWithDefault (cpSlots cplan) stepIdx (cpStepSlots cplan)}
                  stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets cplan)
                  clSched = case ccScheduleOverride cfg of
                    Just ov -> Just ov
                    Nothing -> IM.lookup (clusterId cl) (cpSchedules cplan)
               in lowerClusterCPU simdDict cfg clSched mTreeOverride stepExtraOff stepEnv cl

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
lowerPreparedNodeCPUSIMD = lowerPreparedNodeCPUWithSIMD HasCPUSIMD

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
lowerMultiNodesCPUWithSIMD simdDict cfg dEnv inputs outs = do
  let ilpCfg0 = case ccOptBackend cfg of
        OptILP ic -> ic
        OptClassic -> defaultCPUILPConfig
      ilpCfg =
        ilpCfg0
          { ilpHardwareProfile = HWProfileCPU (ccHardwareProfile cfg),
            ilpPrecisionPolicy = ccPrecisionPolicy cfg,
            ilpUseParallel = ccUseParallel cfg
          }
      rawRoots = map fst outs
      cplan = optimizeMultiToClusterPlan ilpCfg (ccPlanConfig cfg) dEnv rawRoots
      allSlots = Map.elems (cpSlots cplan) <> concatMap Map.elems (IM.elems (cpStepSlots cplan))
      interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      extraBaseOff = ((interPeak + 63) `div` 64) * 64
      rawInputs =
        Map.map
          (\(SomeTensorView (tv :: TensorView e s b)) -> withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv))))
          inputs
      outPairs =
        [ ( outDig,
            withJanusType @b @e (fromVoidPtr (toVoidPtr (tvPtr tv)))
          )
          | (outDig, (_, SomeTensorView (tv :: TensorView e s b))) <- zip (cpOutputList cplan) outs
        ]
      (primaryDig, primaryPtr) = case outPairs of
        (p : _) -> p
        [] -> error "lowerMultiNodesCPU: impossible"
      extraOutMap = Map.fromList outPairs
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
              leSTRefs = IM.empty,
              leSTMTabs = IM.empty
            }
    forM_ (zip [0 :: Int ..] (cpClusters cplan)) $ \(stepIdx, cl) ->
      let stepEnv = env {leSlots = IM.findWithDefault (cpSlots cplan) stepIdx (cpStepSlots cplan)}
          stepExtraOff = IM.findWithDefault extraBaseOff stepIdx (cpExtraOffsets cplan)
          clSched = case ccScheduleOverride cfg of
            Just ov -> Just ov
            Nothing -> IM.lookup (clusterId cl) (cpSchedules cplan)
       in lowerClusterCPU simdDict cfg clSched Nothing stepExtraOff stepEnv cl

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
lowerMultiNodesCPUSIMD = lowerMultiNodesCPUWithSIMD HasCPUSIMD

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
      lowerTensorCPUSIMD cfg dEnv inMap tab outView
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
          [ "evalTensorCWithTree-v1",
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
          [ "evalTensorCPortable-v1",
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
      lowerMultiNodesCPUSIMD cfg dEnv inMap outViews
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
          [ "evalMultiTensorC-v1",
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
