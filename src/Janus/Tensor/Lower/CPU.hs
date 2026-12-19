{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Multi-threaded CPU lowering for @Janus.Tensor@ targeting:
--
-- * Single-launch CUDA-emulating Argobots C ('Janus.Backend.C.AbtGrid' on
--   'LinuxX86_64' and 'PortableC'): 1 @.c@ translation unit, 1 @.so@, 1
--   @janus_abt_launch_grid@ call per graph or iterative loop, with full
--   AVX-512 \/ AVX2 \/ SSE2 vectorization and cooperative 5-loop BLIS.
-- * Direct Haskell 'IO' \/ 'Identity' oracle execution.
-- * 'ParallelDejaFuM' concurrency verification via DejaFu.
-- * Seamless embedding inside larger Janus 'CmdJanus' programs operating on
--   'TensorView's.
module Janus.Tensor.Lower.CPU
  ( -- * Compilation & Execution Configuration
    AssocScanMode (..),
    CompileConfig (..),
    defaultCompileConfig,
    compileConfigCacheKey,
    CPUGridMode (..),
    planCPUGridModeCluster,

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

    -- * Direct In-Janus Lowering (CPU / Argobots / DejaFu / Embedded)
    PreparedNode,
    prepareNodeCPU,
    prepareNodeCPUWithTree,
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
    fastCBuildConfig,
    evalMultiTensorIO,
    evalMultiTensorC,
    evalIterateC,
    showTensorC,
    showTensorCPortable,
  )
where

import Data.Int (Int64)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import Foreign.Ptr (Ptr)
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (Expr, RawNode, SomeRawNode, Tab)
import Janus.Tensor.Index (DimEnv, IxKind (IxSum), IxSet)
import Janus.Tensor.Lower.CPU.Core
import Janus.Tensor.Lower.CPU.Grid
  ( CPUGridMode (..),
    evalIterateCGrid,
    evalMultiTensorCGrid,
    evalMultiTensorIO,
    evalTensorCPortableGrid,
    evalTensorCWithTreeGrid,
    evalTensorDejaFu,
    evalTensorIO,
    lowerMultiNodesCPU,
    lowerMultiNodesCPUSIMD,
    lowerNodeCPU,
    lowerNodeCPUWithOverride,
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUIO,
    lowerPreparedNodeCPUSIMD,
    lowerTensorCPU,
    lowerTensorCPUSIMD,
    lowerTensorCPUWithScratch,
    planCPUGridModeCluster,
    showTensorCGrid,
    showTensorCPortableGrid,
  )

-- | 'CBuildConfig' preset enabling hardware FMA contraction (@-ffp-contract=fast@)
-- for 1.1--1.43x faster CPU scalar/vectorized loops when strict IEEE-754 non-FMA
-- bit-identity is not required.
fastCBuildConfig :: CBuildConfig
fastCBuildConfig =
  defaultCBuildConfig
    { _cBuildConfigCFlags = _cBuildConfigCFlags defaultCBuildConfig <> ["-ffp-contract=fast"]
    }

-- | Compile and execute a @Janus.Tensor@ program via single-launch Argobots
-- CUDA-emulating x86-64 C with an optional explicit 'ContractionTree' override.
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
evalTensorCWithTree = evalTensorCWithTreeGrid

-- | Compile and execute a @Janus.Tensor@ program via single-launch Argobots
-- CUDA-emulating x86-64 C.
evalTensorC ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorC buildCfg cfg = evalTensorCWithTreeGrid buildCfg cfg Nothing

-- | Compile and execute a @Janus.Tensor@ program via portable C99 single-launch
-- Argobots grid.
evalTensorCPortable ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO (VS.Vector a)
evalTensorCPortable = evalTensorCPortableGrid

-- | Compiled native x86-64 single-launch Argobots grid multi-output evaluator.
evalMultiTensorC ::
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  IO [SomeHostOutput]
evalMultiTensorC = evalMultiTensorCGrid

-- | Single-launch Argobots grid iterative step driver.
evalIterateC ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  Set.Set Text.Text ->
  (Text.Text, Text.Text, Text.Text) ->
  Int ->
  Int ->
  Int64 ->
  RawNode VoidS (IxSum st diag) a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
evalIterateC = evalIterateCGrid @ctx @st @diag @a

-- | Render the single-launch x86-64 Argobots grid C source code for a tensor program.
showTensorC ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorC = showTensorCGrid

-- | Render portable C99 single-launch Argobots grid source code for a tensor program.
showTensorCPortable ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  [(Text.Text, SomeSIxSpec)] ->
  String ->
  Tab i (Expr a) ->
  IO String
showTensorCPortable = showTensorCPortableGrid
