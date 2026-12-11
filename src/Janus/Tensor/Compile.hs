{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | High-level function-compilation API for @Janus.Tensor@ (modeled after
-- 'Janus.Backend.C.withJanusC'): users write plain, purely functional Haskell
-- functions over 'Tab' and 'Expr' arguments and compile them directly—never
-- needing to touch 'inputTab', 'HostInputMap', or string tensor names.
--
-- * 'compileTensor' / 'compileTensorWithScratch': compiles a Haskell tensor
--   function directly into a curried Janus monadic action taking 'TensorView's
--   (and scalar @e a@ arguments) in ANY 'CmdParWorker' monad ('IO',
--   'ParallelDejaFuM', 'JanusCMCSE', 'LinuxX86_64CMCSE').
-- * 'compileTensorPtrs': same, taking raw @e (Ptr a)@ pointers—plugs directly
--   into 'Janus.Backend.C.withJanusC' and 'Janus.Backend.C.showJanusC'!
-- * 'runTensorIO', 'runTensorC', 'runTensorCUDAIO', 'runTensorCUDADejaFu',
--   'runTensorDejaFu': direct multi-backend host runners taking 'VS.Vector's
--   (and scalar @a@s) as ordinary curried Haskell arguments.
module Janus.Tensor.Compile
  ( -- * Function Compilation Typeclass (`TensorFn`)
    TensorFn (..),

    -- * Direct In-Janus Monadic Compilation (Zero `inputTab` Boilerplate!)
    compileTensor,
    compileTensorSIMD,
    compileTensorWithTree,
    compileTensorWithScratch,
    compileTensorPtrs,
    compileTensorPtrsSIMD,
    compileTensorPtrsWithTree,
    compileTensorPtrsWithScratch,
    prepareTensorPtrsWithScratch,
    prepareTensorPtrsWithScratchSIMD,

    -- * Curried Multi-Backend Runners & Inspection
    runTensorIO,
    runTensorC,
    runTensorCWithTree,
    runTensorDejaFu,
    runTensorCUDA,
    runTensorCUDAIO,
    runTensorCUDADejaFu,
    runTensorCUDADejaFuWith,
    showTensorFnC,
    showTensorFnCUDA,
    showTensorFnCUDAWithLaunch,
    planFnScratchBytes,
    planFnScratchBytesWith,
    buildTensorFn,

    -- * Heterogeneous Multi-Output Compilation (`(:&:)`, `TensorOut`, `TensorMultiFn`)
    (:&:) (..),
    TensorOut (..),
    TensorMultiFn (..),
    runTensorMultiIO,
    runTensorMultiC,
    runTensorMultiCUDA,
    runTensorMultiCUDAIO,
    runTensorMultiCUDADejaFu,
    showTensorMultiFnCUDAWithLaunch,
  )
where

import qualified Data.Kind as K
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig)
import Janus.Command.Memory (CmdRefPtr (..))
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (withJanusType)
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Fuse (defaultFuseConfig, fuseNode)
import Janus.Tensor.Compile.ILP (OptBackend (..), planScratchBytesILP)
import Janus.Tensor.Compile.Schedule (ScratchPolicy (..), planScratchBytes)
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Contract.Plan (PlanConfig)
import Janus.Tensor.DSL (IxExpr (IxUnit), forIx, inputTab, (!))
import Janus.Tensor.IR (Expr, RawNode, SomeRawNode (..), Tab, buildNode, materialize)
import Janus.Tensor.Index (DimEnv, IxKind (..), IxSet (..), SIx (..))
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInputMap,
    InputMap,
    PreparedNode,
    SomeExp (..),
    SomeHostOutput,
    SomeSIxSpec (..),
    bindHostInput,
    bindInputView,
    emptyHostInputs,
    emptyInputs,
    evalMultiTensorC,
    evalMultiTensorIO,
    evalTensorCWithTree,
    evalTensorDejaFu,
    evalTensorIO,
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUSIMD,
    prepareNodeCPU,
    preparedScratchBytes,
    showTensorC,
    unwrapHostOutput,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig,
    evalMultiTensorCUDA,
    evalMultiTensorCUDADejaFu,
    evalMultiTensorCUDAIO,
    evalTensorCUDA,
    evalTensorCUDADejaFu,
    evalTensorCUDADejaFuWith,
    evalTensorCUDAIO,
    showMultiTensorCUDAWithLaunch,
    showTensorCUDA,
    showTensorCUDAWithLaunch,
  )
import Janus.Tensor.Types (TensorView, mkTensorView)
import Test.DejaFu.Conc (Condition, MemType, Trace)
import Test.DejaFu.Schedule (Scheduler)

argName :: Int -> Text.Text
argName k = "__arg_" <> Text.pack (show k)

-- | Bind accumulated scalar arguments as 1-element stack-resident 'TensorView's
-- inside the Janus monad (zero heap allocation via 'newRef' + 'withRefPtr').
withScalarInputs ::
  forall m e r.
  (CmdParWorker m e) =>
  [(Text.Text, SomeExp e)] ->
  InputMap e ->
  (InputMap e -> m r) ->
  m r
withScalarInputs [] inMap k = k inMap
withScalarInputs ((nm, SomeExp (val :: e b)) : rest) inMap k =
  withJanusType @b @e $ do
    r <- newRef val
    withRefPtr r $ \p ->
      withScalarInputs rest (bindInputView nm (mkTensorView SIxUnit p) inMap) k

--------------------------------------------------------------------------------
-- `TensorFn`: Curried Function Compilation Class
--------------------------------------------------------------------------------

-- | Class of purely functional Haskell tensor functions over any number of
-- @Tab i (Expr a)@ and scalar @Expr a@ parameters, returning either a tensor
-- @Tab o (Expr b)@ or a scalar @Expr b@.
class TensorFn (f :: K.Type) where
  -- | Type of the compiled function operating on 'TensorView's inside a Janus monad @(m, e)@.
  type TensorJanusFn (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type

  -- | Type of the compiled function operating on raw @e (Ptr a)@ pointers inside @(m, e)@
  -- (directly compatible with 'Janus.Backend.C.withJanusC' and 'Janus.Backend.C.showJanusC').
  type TensorPtrFn (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type

  -- | Type of host runners ('runTensorIO', 'runTensorC', 'runTensorCUDAIO').
  type TensorHostFn (m :: K.Type -> K.Type) f :: K.Type

  -- | Type of DejaFu runners ('runTensorDejaFu', 'runTensorCUDADejaFu').
  type TensorDejaFuFn f :: K.Type

  -- | Type of parameterized DejaFu runner ('runTensorCUDADejaFuWith').
  type TensorDejaFuWithFn s f :: K.Type

  -- | Output index shape of the tensor function (@'IxUnit@ for scalar-returning functions).
  type TensorOutShape f :: IxKind

  -- | Output scalar element type of the tensor function.
  type TensorOutElem f :: K.Type

  compileTensorGo ::
    (CmdParWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode (TensorOutShape f) (TensorOutElem f) ->
    TensorJanusFn m e f

  compileTensorPtrsGo ::
    (CmdParWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode (TensorOutShape f) (TensorOutElem f) ->
    TensorPtrFn m e f

  compileTensorSIMDGo ::
    (CmdParSIMDWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode (TensorOutShape f) (TensorOutElem f) ->
    TensorJanusFn m e f

  compileTensorPtrsSIMDGo ::
    (CmdParSIMDWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode (TensorOutShape f) (TensorOutElem f) ->
    TensorPtrFn m e f

  prepareTensorFnGo ::
    Int ->
    CompileConfig ->
    DimEnv ->
    f ->
    PreparedNode (TensorOutShape f) (TensorOutElem f)

  runTensorIOGo ::
    Int ->
    CompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorHostFn IO f

  runTensorCGo ::
    Int ->
    CBuildConfig ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorHostFn IO f

  runTensorDejaFuGo ::
    Int ->
    CompileConfig ->
    Int ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorDejaFuFn f

  runTensorCUDAGo ::
    Int ->
    CBuildConfig ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorHostFn IO f

  runTensorCUDAIOGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorHostFn IO f

  runTensorCUDADejaFuGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorDejaFuFn f

  runTensorCUDADejaFuWithGo ::
    Int ->
    Scheduler s ->
    MemType ->
    s ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorDejaFuWithFn s f

  showTensorFnCGo ::
    Int ->
    CompileConfig ->
    DimEnv ->
    [(Text.Text, SomeSIxSpec)] ->
    String ->
    f ->
    IO String

  showTensorFnCUDAGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    [Text.Text] ->
    f ->
    [String]

  showTensorFnCUDAWithLaunchGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    [Text.Text] ->
    f ->
    [(CUlaunchConfig, Maybe (Int, Int), String)]

  planFnScratchBytesGo ::
    Int ->
    PlanConfig ->
    DimEnv ->
    f ->
    Int

  planFnScratchBytesWithGo ::
    Int ->
    CompileConfig ->
    DimEnv ->
    f ->
    Int

  buildTensorFnGo ::
    Int ->
    f ->
    RawNode (TensorOutShape f) (TensorOutElem f)

-- | Base case: tensor output @Tab i (Expr a)@.
instance (IxSet i, TensorScalar a) => TensorFn (Tab i (Expr a)) where
  type TensorJanusFn m e (Tab i (Expr a)) = TensorView e i a -> m ()
  type TensorPtrFn m e (Tab i (Expr a)) = e (Ptr a) -> m ()
  type TensorHostFn m (Tab i (Expr a)) = m (VS.Vector a)
  type TensorDejaFuFn (Tab i (Expr a)) = IO (Either Condition (VS.Vector a), Trace)
  type TensorDejaFuWithFn s (Tab i (Expr a)) = IO (Either Condition (VS.Vector a), s, Trace)
  type TensorOutShape (Tab i (Expr a)) = i
  type TensorOutElem (Tab i (Expr a)) = a

  compileTensorGo _ cfg mTree dEnv inMap scalars mScratch prep outView =
    withScalarInputs scalars inMap $ \fullIn ->
      lowerPreparedNodeCPU cfg mTree dEnv fullIn mScratch prep outView

  compileTensorPtrsGo _ cfg mTree dEnv inMap scalars mScratch prep outPtr =
    withScalarInputs scalars inMap $ \fullIn ->
      lowerPreparedNodeCPU cfg mTree dEnv fullIn mScratch prep (mkTensorView (six @i) outPtr)

  compileTensorSIMDGo _ cfg mTree dEnv inMap scalars mScratch prep outView =
    withScalarInputs scalars inMap $ \fullIn ->
      lowerPreparedNodeCPUSIMD cfg mTree dEnv fullIn mScratch prep outView

  compileTensorPtrsSIMDGo _ cfg mTree dEnv inMap scalars mScratch prep outPtr =
    withScalarInputs scalars inMap $ \fullIn ->
      lowerPreparedNodeCPUSIMD cfg mTree dEnv fullIn mScratch prep (mkTensorView (six @i) outPtr)

  prepareTensorFnGo _ cfg dEnv tab =
    prepareNodeCPU cfg dEnv (buildNode (materialize tab))

  runTensorIOGo _ cfg dEnv hIn tab =
    evalTensorIO cfg dEnv hIn tab

  runTensorCGo _ bCfg cfg mTree dEnv hIn tab =
    evalTensorCWithTree bCfg cfg mTree dEnv hIn tab

  runTensorDejaFuGo _ cfg nWorkers dEnv hIn tab =
    evalTensorDejaFu cfg nWorkers dEnv hIn tab

  runTensorCUDAGo _ bCfg cfg dEnv hIn tab =
    evalTensorCUDA bCfg cfg dEnv hIn tab

  runTensorCUDAIOGo _ cfg dEnv hIn tab =
    evalTensorCUDAIO cfg dEnv hIn tab

  runTensorCUDADejaFuGo _ cfg dEnv hIn tab =
    evalTensorCUDADejaFu cfg dEnv hIn tab

  runTensorCUDADejaFuWithGo _ sched mem s0 cfg dEnv hIn tab =
    evalTensorCUDADejaFuWith sched mem s0 cfg dEnv hIn tab

  showTensorFnCGo _ cfg dEnv revSpecs fnName tab =
    showTensorC cfg dEnv (reverse revSpecs) fnName tab

  showTensorFnCUDAGo _ cfg dEnv revNames tab =
    showTensorCUDA cfg dEnv (reverse revNames) tab

  showTensorFnCUDAWithLaunchGo _ cfg dEnv revNames tab =
    showTensorCUDAWithLaunch cfg dEnv (reverse revNames) tab

  planFnScratchBytesGo _ pCfg dEnv tab =
    planScratchBytes pCfg dEnv (fuseNode defaultFuseConfig (buildNode (materialize tab)))

  planFnScratchBytesWithGo _ cfg dEnv tab =
    let raw = buildNode (materialize tab)
     in case ccOptBackend cfg of
          OptClassic -> planScratchBytes (ccPlanConfig cfg) dEnv (fuseNode (ccFuseConfig cfg) raw)
          OptILP ilpCfg -> planScratchBytesILP ilpCfg (ccPlanConfig cfg) dEnv raw

  buildTensorFnGo _ tab =
    buildNode (materialize tab)

-- | Base case: scalar output @Expr a@ (writes to a stack ref in Janus — zero allocation!).
instance (TensorScalar a) => TensorFn (Expr a) where
  type TensorJanusFn m e (Expr a) = m (e a)
  type TensorPtrFn m e (Expr a) = m (e a)
  type TensorHostFn m (Expr a) = m a
  type TensorDejaFuFn (Expr a) = IO (Either Condition a, Trace)
  type TensorDejaFuWithFn s (Expr a) = IO (Either Condition a, s, Trace)
  type TensorOutShape (Expr a) = IxUnit
  type TensorOutElem (Expr a) = a

  compileTensorGo ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode IxUnit a ->
    m (e a)
  compileTensorGo _ cfg mTree dEnv inMap scalars mScratch prep =
    withJanusType @a @e $
      withScalarInputs scalars inMap $ \fullIn -> do
        outRef <- newRef (scalarZeroE (Proxy @a))
        withRefPtr outRef $ \outP ->
          lowerPreparedNodeCPU cfg mTree dEnv fullIn mScratch prep (mkTensorView SIxUnit outP)
        readRef outRef

  compileTensorPtrsGo = compileTensorGo @(Expr a)

  compileTensorSIMDGo ::
    forall m e.
    (CmdParSIMDWorker m e) =>
    Int ->
    CompileConfig ->
    Maybe ContractionTree ->
    DimEnv ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    Maybe (e (Ptr Word8)) ->
    PreparedNode IxUnit a ->
    m (e a)
  compileTensorSIMDGo _ cfg mTree dEnv inMap scalars mScratch prep =
    withJanusType @a @e $
      withScalarInputs scalars inMap $ \fullIn -> do
        outRef <- newRef (scalarZeroE (Proxy @a))
        withRefPtr outRef $ \outP ->
          lowerPreparedNodeCPUSIMD cfg mTree dEnv fullIn mScratch prep (mkTensorView SIxUnit outP)
        readRef outRef

  compileTensorPtrsSIMDGo = compileTensorSIMDGo @(Expr a)

  prepareTensorFnGo _ cfg dEnv expr =
    prepareNodeCPU cfg dEnv (buildNode (materialize (forIx @IxUnit (\_ -> expr))))

  runTensorIOGo _ cfg dEnv hIn expr = do
    v <- evalTensorIO cfg dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (v VS.! 0)

  runTensorCGo _ bCfg cfg mTree dEnv hIn expr = do
    v <- evalTensorCWithTree bCfg cfg mTree dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (v VS.! 0)

  runTensorDejaFuGo _ cfg nWorkers dEnv hIn expr = do
    (eRes, tr) <- evalTensorDejaFu cfg nWorkers dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (fmap (VS.! 0) eRes, tr)

  runTensorCUDAGo _ bCfg cfg dEnv hIn expr = do
    v <- evalTensorCUDA bCfg cfg dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (v VS.! 0)

  runTensorCUDAIOGo _ cfg dEnv hIn expr = do
    v <- evalTensorCUDAIO cfg dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (v VS.! 0)

  runTensorCUDADejaFuGo _ cfg dEnv hIn expr = do
    (eRes, tr) <- evalTensorCUDADejaFu cfg dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (fmap (VS.! 0) eRes, tr)

  runTensorCUDADejaFuWithGo _ sched mem s0 cfg dEnv hIn expr = do
    (eRes, s1, tr) <- evalTensorCUDADejaFuWith sched mem s0 cfg dEnv hIn (forIx @IxUnit (\_ -> expr))
    pure (fmap (VS.! 0) eRes, s1, tr)

  showTensorFnCGo _ cfg dEnv revSpecs fnName expr =
    showTensorC cfg dEnv (reverse revSpecs) fnName (forIx @IxUnit (\_ -> expr))

  showTensorFnCUDAGo _ cfg dEnv revNames expr =
    showTensorCUDA cfg dEnv (reverse revNames) (forIx @IxUnit (\_ -> expr))

  showTensorFnCUDAWithLaunchGo _ cfg dEnv revNames expr =
    showTensorCUDAWithLaunch cfg dEnv (reverse revNames) (forIx @IxUnit (\_ -> expr))

  planFnScratchBytesGo _ pCfg dEnv expr =
    planScratchBytes pCfg dEnv (buildNode (materialize (forIx @IxUnit (\_ -> expr))))

  planFnScratchBytesWithGo _ cfg dEnv expr =
    let raw = buildNode (materialize (forIx @IxUnit (\_ -> expr)))
     in case ccOptBackend cfg of
          OptClassic -> planScratchBytes (ccPlanConfig cfg) dEnv (fuseNode (ccFuseConfig cfg) raw)
          OptILP ilpCfg -> planScratchBytesILP ilpCfg (ccPlanConfig cfg) dEnv raw

  buildTensorFnGo _ expr =
    buildNode (materialize (forIx @IxUnit (\_ -> expr)))

-- | Recursive case: tensor parameter @Tab i (Expr a) -> r@.
instance (IxSet i, TensorScalar a, TensorFn r) => TensorFn (Tab i (Expr a) -> r) where
  type TensorJanusFn m e (Tab i (Expr a) -> r) = TensorView e i a -> TensorJanusFn m e r
  type TensorPtrFn m e (Tab i (Expr a) -> r) = e (Ptr a) -> TensorPtrFn m e r
  type TensorHostFn m (Tab i (Expr a) -> r) = VS.Vector a -> TensorHostFn m r
  type TensorDejaFuFn (Tab i (Expr a) -> r) = VS.Vector a -> TensorDejaFuFn r
  type TensorDejaFuWithFn s (Tab i (Expr a) -> r) = VS.Vector a -> TensorDejaFuWithFn s r
  type TensorOutShape (Tab i (Expr a) -> r) = TensorOutShape r
  type TensorOutElem (Tab i (Expr a) -> r) = TensorOutElem r

  compileTensorGo idx cfg mTree dEnv inMap scalars mScratch prep inView =
    let nm = argName idx
     in compileTensorGo @r (idx + 1) cfg mTree dEnv (bindInputView nm inView inMap) scalars mScratch prep

  compileTensorPtrsGo idx cfg mTree dEnv inMap scalars mScratch prep inPtr =
    let nm = argName idx
     in compileTensorPtrsGo @r (idx + 1) cfg mTree dEnv (bindInputView nm (mkTensorView (six @i) inPtr) inMap) scalars mScratch prep

  compileTensorSIMDGo idx cfg mTree dEnv inMap scalars mScratch prep inView =
    let nm = argName idx
     in compileTensorSIMDGo @r (idx + 1) cfg mTree dEnv (bindInputView nm inView inMap) scalars mScratch prep

  compileTensorPtrsSIMDGo idx cfg mTree dEnv inMap scalars mScratch prep inPtr =
    let nm = argName idx
     in compileTensorPtrsSIMDGo @r (idx + 1) cfg mTree dEnv (bindInputView nm (mkTensorView (six @i) inPtr) inMap) scalars mScratch prep

  prepareTensorFnGo idx cfg dEnv fn =
    let nm = argName idx
     in prepareTensorFnGo (idx + 1) cfg dEnv (fn (inputTab @i @a nm))

  runTensorIOGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorIOGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorCGo idx bCfg cfg mTree dEnv hIn fn vec =
    let nm = argName idx
     in runTensorCGo (idx + 1) bCfg cfg mTree dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorDejaFuGo idx cfg nWorkers dEnv hIn fn vec =
    let nm = argName idx
     in runTensorDejaFuGo (idx + 1) cfg nWorkers dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorCUDAGo idx bCfg cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorCUDAGo (idx + 1) bCfg cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorCUDAIOGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorCUDAIOGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorCUDADejaFuGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorCUDADejaFuGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  runTensorCUDADejaFuWithGo idx sched mem s0 cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorCUDADejaFuWithGo (idx + 1) sched mem s0 cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))

  showTensorFnCGo idx cfg dEnv revSpecs fnName fn =
    let nm = argName idx
        spec = (nm, SomeSIxSpec (six @i) (Proxy @a))
     in showTensorFnCGo (idx + 1) cfg dEnv (spec : revSpecs) fnName (fn (inputTab @i @a nm))

  showTensorFnCUDAGo idx cfg dEnv revNames fn =
    let nm = argName idx
     in showTensorFnCUDAGo (idx + 1) cfg dEnv (nm : revNames) (fn (inputTab @i @a nm))

  showTensorFnCUDAWithLaunchGo idx cfg dEnv revNames fn =
    let nm = argName idx
     in showTensorFnCUDAWithLaunchGo (idx + 1) cfg dEnv (nm : revNames) (fn (inputTab @i @a nm))

  planFnScratchBytesGo idx pCfg dEnv fn =
    let nm = argName idx
     in planFnScratchBytesGo (idx + 1) pCfg dEnv (fn (inputTab @i @a nm))

  planFnScratchBytesWithGo idx cfg dEnv fn =
    let nm = argName idx
     in planFnScratchBytesWithGo (idx + 1) cfg dEnv (fn (inputTab @i @a nm))

  buildTensorFnGo idx fn =
    let nm = argName idx
     in buildTensorFnGo (idx + 1) (fn (inputTab @i @a nm))

-- | Recursive case: scalar parameter @Expr a -> r@.
instance (TensorScalar a, TensorFn r) => TensorFn (Expr a -> r) where
  type TensorJanusFn m e (Expr a -> r) = e a -> TensorJanusFn m e r
  type TensorPtrFn m e (Expr a -> r) = e a -> TensorPtrFn m e r
  type TensorHostFn m (Expr a -> r) = a -> TensorHostFn m r
  type TensorDejaFuFn (Expr a -> r) = a -> TensorDejaFuFn r
  type TensorDejaFuWithFn s (Expr a -> r) = a -> TensorDejaFuWithFn s r
  type TensorOutShape (Expr a -> r) = TensorOutShape r
  type TensorOutElem (Expr a -> r) = TensorOutElem r

  compileTensorGo idx cfg mTree dEnv inMap scalars mScratch prep scalarVal =
    let nm = argName idx
     in compileTensorGo @r (idx + 1) cfg mTree dEnv inMap ((nm, SomeExp scalarVal) : scalars) mScratch prep

  compileTensorPtrsGo idx cfg mTree dEnv inMap scalars mScratch prep scalarVal =
    let nm = argName idx
     in compileTensorPtrsGo @r (idx + 1) cfg mTree dEnv inMap ((nm, SomeExp scalarVal) : scalars) mScratch prep

  compileTensorSIMDGo idx cfg mTree dEnv inMap scalars mScratch prep scalarVal =
    let nm = argName idx
     in compileTensorSIMDGo @r (idx + 1) cfg mTree dEnv inMap ((nm, SomeExp scalarVal) : scalars) mScratch prep

  compileTensorPtrsSIMDGo idx cfg mTree dEnv inMap scalars mScratch prep scalarVal =
    let nm = argName idx
     in compileTensorPtrsSIMDGo @r (idx + 1) cfg mTree dEnv inMap ((nm, SomeExp scalarVal) : scalars) mScratch prep

  prepareTensorFnGo idx cfg dEnv fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in prepareTensorFnGo (idx + 1) cfg dEnv (fn argExpr)

  runTensorIOGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorIOGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorCGo idx bCfg cfg mTree dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorCGo (idx + 1) bCfg cfg mTree dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorDejaFuGo idx cfg nWorkers dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorDejaFuGo (idx + 1) cfg nWorkers dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorCUDAGo idx bCfg cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorCUDAGo (idx + 1) bCfg cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorCUDAIOGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorCUDAIOGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorCUDADejaFuGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorCUDADejaFuGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  runTensorCUDADejaFuWithGo idx sched mem s0 cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorCUDADejaFuWithGo (idx + 1) sched mem s0 cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)

  showTensorFnCGo idx cfg dEnv revSpecs fnName fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
        spec = (nm, SomeSIxSpec SIxUnit (Proxy @a))
     in showTensorFnCGo (idx + 1) cfg dEnv (spec : revSpecs) fnName (fn argExpr)

  showTensorFnCUDAGo idx cfg dEnv revNames fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in showTensorFnCUDAGo (idx + 1) cfg dEnv (nm : revNames) (fn argExpr)

  showTensorFnCUDAWithLaunchGo idx cfg dEnv revNames fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in showTensorFnCUDAWithLaunchGo (idx + 1) cfg dEnv (nm : revNames) (fn argExpr)

  planFnScratchBytesGo idx pCfg dEnv fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in planFnScratchBytesGo (idx + 1) pCfg dEnv (fn argExpr)

  planFnScratchBytesWithGo idx cfg dEnv fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in planFnScratchBytesWithGo (idx + 1) cfg dEnv (fn argExpr)

  buildTensorFnGo idx fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in buildTensorFnGo (idx + 1) (fn argExpr)

--------------------------------------------------------------------------------
-- Public Top-Level Entry Points
--------------------------------------------------------------------------------

-- | Compile a purely functional Haskell tensor function directly into a curried
-- Janus monadic command accepting 'TensorView' (and scalar @e a@) arguments!
compileTensor ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  TensorJanusFn m e f
compileTensor cfg dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorGo @f @m @e 0 cfg Nothing dEnv emptyInputs [] Nothing prep

-- | SIMD-accelerated variant of 'compileTensor' unlocking explicit AVX2\/AVX-512
-- SIMD vectorization and BLIS register microkernels ('IO', 'ParallelDejaFuM',
-- 'LinuxX86_64CMCSE').
compileTensorSIMD ::
  forall f m e.
  (TensorFn f, CmdParSIMDWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  TensorJanusFn m e f
compileTensorSIMD cfg dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorSIMDGo @f @m @e 0 cfg Nothing dEnv emptyInputs [] Nothing prep

-- | Like 'compileTensor', with an explicit 'ContractionTree' override (e.g.,
-- chosen empirically via 'Janus.Tensor.Bench').
compileTensorWithTree ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorJanusFn m e f
compileTensorWithTree cfg mTree dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorGo @f @m @e 0 cfg mTree dEnv emptyInputs [] Nothing prep

-- | Zero-heap-allocation variant of 'compileTensor' using a caller-supplied
-- scratchpad buffer of size @planFnScratchBytes@.
compileTensorWithScratch ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  e (Ptr Word8) ->
  f ->
  TensorJanusFn m e f
compileTensorWithScratch cfg dEnv scratchBuf fn =
  let cfg' = cfg {ccScratchPolicy = ScratchCallerBuf}
      !prep = prepareTensorFnGo 0 cfg' dEnv fn
   in compileTensorGo @f @m @e 0 cfg' Nothing dEnv emptyInputs [] (Just scratchBuf) prep

-- | Compile a purely functional Haskell tensor function into a curried Janus
-- command taking raw @e (Ptr a)@ pointers—plugs directly into
-- 'Janus.Backend.C.withJanusC' and 'Janus.Backend.C.showJanusC'!
compileTensorPtrs ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  TensorPtrFn m e f
compileTensorPtrs cfg dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorPtrsGo @f @m @e 0 cfg Nothing dEnv emptyInputs [] Nothing prep

-- | SIMD-accelerated variant of 'compileTensorPtrs' targeting
-- 'CmdParSIMDWorker' backends (e.g., 'LinuxX86_64CMCSE' and 'IO').
compileTensorPtrsSIMD ::
  forall f m e.
  (TensorFn f, CmdParSIMDWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  TensorPtrFn m e f
compileTensorPtrsSIMD cfg dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorPtrsSIMDGo @f @m @e 0 cfg Nothing dEnv emptyInputs [] Nothing prep

compileTensorPtrsWithTree ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorPtrFn m e f
compileTensorPtrsWithTree cfg mTree dEnv fn =
  let !prep = prepareTensorFnGo 0 cfg dEnv fn
   in compileTensorPtrsGo @f @m @e 0 cfg mTree dEnv emptyInputs [] Nothing prep

-- | Zero-heap-allocation variant of 'compileTensorPtrs' using a caller-supplied
-- scratchpad buffer of size @planFnScratchBytesWith cfg dEnv fn@.
compileTensorPtrsWithScratch ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  e (Ptr Word8) ->
  f ->
  TensorPtrFn m e f
compileTensorPtrsWithScratch cfg dEnv scratchBuf fn =
  let cfg' = cfg {ccScratchPolicy = ScratchCallerBuf}
      !prep = prepareTensorFnGo 0 cfg' dEnv fn
   in compileTensorPtrsGo @f @m @e 0 cfg' Nothing dEnv emptyInputs [] (Just scratchBuf) prep

-- | Prepare a tensor function ONCE and return @(scratchBytes, \\scratchBuf -> compiledPtrFn)@
-- so iterative drivers (such as 'Janus.Tensor.Pack.iterateStepPtrs') allocate a
-- single scratchpad buffer outside the loop with zero duplicate ILP planning.
prepareTensorPtrsWithScratch ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  (Int, e (Ptr Word8) -> TensorPtrFn m e f)
prepareTensorPtrsWithScratch cfg dEnv fn =
  let cfg' = cfg {ccScratchPolicy = ScratchCallerBuf}
      !prep = prepareTensorFnGo 0 cfg' dEnv fn
      !scratchBytes = preparedScratchBytes prep
   in (scratchBytes, \scratchBuf -> compileTensorPtrsGo @f @m @e 0 cfg' Nothing dEnv emptyInputs [] (Just scratchBuf) prep)

-- | SIMD-accelerated variant of 'prepareTensorPtrsWithScratch' for iterative
-- drivers such as 'Janus.Tensor.Pack.iterateStepPtrsSIMD'.
prepareTensorPtrsWithScratchSIMD ::
  forall f m e.
  (TensorFn f, CmdParSIMDWorker m e) =>
  CompileConfig ->
  DimEnv ->
  f ->
  (Int, e (Ptr Word8) -> TensorPtrFn m e f)
prepareTensorPtrsWithScratchSIMD cfg dEnv fn =
  let cfg' = cfg {ccScratchPolicy = ScratchCallerBuf}
      !prep = prepareTensorFnGo 0 cfg' dEnv fn
      !scratchBytes = preparedScratchBytes prep
   in (scratchBytes, \scratchBuf -> compileTensorPtrsSIMDGo @f @m @e 0 cfg' Nothing dEnv emptyInputs [] (Just scratchBuf) prep)

runTensorIO :: (TensorFn f) => CompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorIO cfg dEnv = runTensorIOGo 0 cfg dEnv emptyHostInputs

runTensorC :: (TensorFn f) => CBuildConfig -> CompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorC bCfg cfg dEnv = runTensorCGo 0 bCfg cfg Nothing dEnv emptyHostInputs

runTensorCWithTree ::
  (TensorFn f) =>
  CBuildConfig ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorHostFn IO f
runTensorCWithTree bCfg cfg mTree dEnv = runTensorCGo 0 bCfg cfg mTree dEnv emptyHostInputs

runTensorDejaFu :: (TensorFn f) => CompileConfig -> Int -> DimEnv -> f -> TensorDejaFuFn f
runTensorDejaFu cfg nWorkers dEnv = runTensorDejaFuGo 0 cfg nWorkers dEnv emptyHostInputs

runTensorCUDA :: (TensorFn f) => CBuildConfig -> CUDACompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorCUDA bCfg cfg dEnv = runTensorCUDAGo 0 bCfg cfg dEnv emptyHostInputs

runTensorCUDAIO :: (TensorFn f) => CUDACompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorCUDAIO cfg dEnv = runTensorCUDAIOGo 0 cfg dEnv emptyHostInputs

runTensorCUDADejaFuWith ::
  (TensorFn f) =>
  Scheduler s ->
  MemType ->
  s ->
  CUDACompileConfig ->
  DimEnv ->
  f ->
  TensorDejaFuWithFn s f
runTensorCUDADejaFuWith sched mem s0 cfg dEnv =
  runTensorCUDADejaFuWithGo 0 sched mem s0 cfg dEnv emptyHostInputs

-- | Convenience 'runTensorCUDADejaFu' using 'roundRobinSched' and 'defaultMemType'.
runTensorCUDADejaFu ::
  (TensorFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  TensorDejaFuFn f
runTensorCUDADejaFu cfg dEnv = runTensorCUDADejaFuGo 0 cfg dEnv emptyHostInputs

showTensorFnC :: (TensorFn f) => CompileConfig -> DimEnv -> String -> f -> IO String
showTensorFnC cfg dEnv = showTensorFnCGo 0 cfg dEnv []

showTensorFnCUDA :: (TensorFn f) => CUDACompileConfig -> DimEnv -> f -> [String]
showTensorFnCUDA cfg dEnv = showTensorFnCUDAGo 0 cfg dEnv []

showTensorFnCUDAWithLaunch ::
  (TensorFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showTensorFnCUDAWithLaunch cfg dEnv = showTensorFnCUDAWithLaunchGo 0 cfg dEnv []

planFnScratchBytes :: (TensorFn f) => PlanConfig -> DimEnv -> f -> Int
planFnScratchBytes pCfg dEnv = planFnScratchBytesGo 0 pCfg dEnv

-- | Like 'planFnScratchBytes', respecting the chosen 'CompileConfig'
-- (including 'OptILP' cluster fusion and Phase-2 peak-memory scheduling).
planFnScratchBytesWith :: (TensorFn f) => CompileConfig -> DimEnv -> f -> Int
planFnScratchBytesWith cfg dEnv = planFnScratchBytesWithGo 0 cfg dEnv

-- | Reify a purely functional Haskell tensor function into its Merkle-hashed
-- 'RawNode' IR graph without needing manual 'inputTab' calls.
buildTensorFn :: (TensorFn f) => f -> RawNode (TensorOutShape f) (TensorOutElem f)
buildTensorFn = buildTensorFnGo 0

--------------------------------------------------------------------------------
-- Heterogeneous Multi-Output Compilation (`(:&:)`, `TensorOut`, `TensorMultiFn`)
--------------------------------------------------------------------------------

infixr 4 :&:

-- | Heterogeneous right-associative product for multi-output tensor functions
-- compiled and executed in a single fused kernel across all backends.
data a :&: b = !a :&: !b
  deriving (Eq, Ord, Show)

-- | Class of tensor outputs (single 'Tab', scalar 'Expr', or arbitrary
-- heterogeneous @o1 :&: o2@ products) convertible to '[SomeRawNode]' and
-- unpacked back into strongly typed Haskell results.
class TensorOut (o :: K.Type) where
  type TensorOutHost o :: K.Type
  collectTensorOutNodes :: o -> [SomeRawNode]
  unpackTensorOutHost :: [SomeHostOutput] -> (TensorOutHost o, [SomeHostOutput])

instance (IxSet i, TensorScalar a) => TensorOut (Tab i (Expr a)) where
  type TensorOutHost (Tab i (Expr a)) = VS.Vector a
  collectTensorOutNodes tab = [SomeRawNode (buildNode (materialize tab))]
  unpackTensorOutHost (ho : rest) =
    case unwrapHostOutput @a ho of
      Just vec -> (vec, rest)
      Nothing -> error "unpackTensorOutHost: Tab output scalar type mismatch"
  unpackTensorOutHost [] = error "unpackTensorOutHost: missing Tab output"

instance (TensorScalar a) => TensorOut (Expr a) where
  type TensorOutHost (Expr a) = a
  collectTensorOutNodes expr = [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> expr))))]
  unpackTensorOutHost (ho : rest) =
    case unwrapHostOutput @a ho of
      Just vec -> (vec VS.! 0, rest)
      Nothing -> error "unpackTensorOutHost: Expr output scalar type mismatch"
  unpackTensorOutHost [] = error "unpackTensorOutHost: missing Expr output"

instance (TensorOut o1, TensorOut o2) => TensorOut (o1 :&: o2) where
  type TensorOutHost (o1 :&: o2) = TensorOutHost o1 :&: TensorOutHost o2
  collectTensorOutNodes (a :&: b) = collectTensorOutNodes a <> collectTensorOutNodes b
  unpackTensorOutHost outs0 =
    let (r1, outs1) = unpackTensorOutHost @o1 outs0
        (r2, outs2) = unpackTensorOutHost @o2 outs1
     in (r1 :&: r2, outs2)

unpackTensorOutExact :: forall o. (TensorOut o) => [SomeHostOutput] -> TensorOutHost o
unpackTensorOutExact outs =
  case unpackTensorOutHost @o outs of
    (res, []) -> res
    (_, _ : _) -> error "unpackTensorOutExact: unexpected trailing host outputs"

-- | Class of curried tensor functions over arbitrary @Tab i (Expr a)@ and
-- @Expr a@ parameters returning any 'TensorOut' product (@Tab@, @Expr@, or
-- heterogeneous @o1 :&: o2@).
class TensorMultiFn (f :: K.Type) where
  type TensorMultiHostFn (m :: K.Type -> K.Type) f :: K.Type
  type TensorMultiDejaFuFn f :: K.Type

  runTensorMultiIOGo ::
    Int ->
    CompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorMultiHostFn IO f

  runTensorMultiCGo ::
    Int ->
    CBuildConfig ->
    CompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorMultiHostFn IO f

  runTensorMultiCUDAGo ::
    Int ->
    CBuildConfig ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorMultiHostFn IO f

  runTensorMultiCUDAIOGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorMultiHostFn IO f

  runTensorMultiCUDADejaFuGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    HostInputMap ->
    f ->
    TensorMultiDejaFuFn f

  showTensorMultiFnCUDAWithLaunchGo ::
    Int ->
    CUDACompileConfig ->
    DimEnv ->
    [Text.Text] ->
    f ->
    [(CUlaunchConfig, Maybe (Int, Int), String)]

runOutIO :: forall o. (TensorOut o) => CompileConfig -> DimEnv -> HostInputMap -> o -> IO (TensorOutHost o)
runOutIO cfg dEnv hIn out =
  unpackTensorOutExact @o <$> evalMultiTensorIO cfg dEnv hIn (collectTensorOutNodes out)

runOutC :: forall o. (TensorOut o) => CBuildConfig -> CompileConfig -> DimEnv -> HostInputMap -> o -> IO (TensorOutHost o)
runOutC bCfg cfg dEnv hIn out =
  unpackTensorOutExact @o <$> evalMultiTensorC bCfg cfg dEnv hIn (collectTensorOutNodes out)

runOutCUDA :: forall o. (TensorOut o) => CBuildConfig -> CUDACompileConfig -> DimEnv -> HostInputMap -> o -> IO (TensorOutHost o)
runOutCUDA bCfg cfg dEnv hIn out =
  unpackTensorOutExact @o <$> evalMultiTensorCUDA bCfg cfg dEnv hIn (collectTensorOutNodes out)

runOutCUDAIO :: forall o. (TensorOut o) => CUDACompileConfig -> DimEnv -> HostInputMap -> o -> IO (TensorOutHost o)
runOutCUDAIO cfg dEnv hIn out =
  unpackTensorOutExact @o <$> evalMultiTensorCUDAIO cfg dEnv hIn (collectTensorOutNodes out)

runOutCUDADejaFu :: forall o. (TensorOut o) => CUDACompileConfig -> DimEnv -> HostInputMap -> o -> IO (Either Condition (TensorOutHost o), Trace)
runOutCUDADejaFu cfg dEnv hIn out = do
  (eRes, tr) <- evalMultiTensorCUDADejaFu cfg dEnv hIn (collectTensorOutNodes out)
  pure (fmap (unpackTensorOutExact @o) eRes, tr)

instance (IxSet i, TensorScalar a) => TensorMultiFn (Tab i (Expr a)) where
  type TensorMultiHostFn m (Tab i (Expr a)) = m (VS.Vector a)
  type TensorMultiDejaFuFn (Tab i (Expr a)) = IO (Either Condition (VS.Vector a), Trace)
  runTensorMultiIOGo _ = runOutIO
  runTensorMultiCGo _ = runOutC
  runTensorMultiCUDAGo _ = runOutCUDA
  runTensorMultiCUDAIOGo _ = runOutCUDAIO
  runTensorMultiCUDADejaFuGo _ = runOutCUDADejaFu
  showTensorMultiFnCUDAWithLaunchGo _ cfg dEnv revNames out =
    showMultiTensorCUDAWithLaunch cfg dEnv (reverse revNames) (collectTensorOutNodes out)

instance (TensorScalar a) => TensorMultiFn (Expr a) where
  type TensorMultiHostFn m (Expr a) = m a
  type TensorMultiDejaFuFn (Expr a) = IO (Either Condition a, Trace)
  runTensorMultiIOGo _ = runOutIO
  runTensorMultiCGo _ = runOutC
  runTensorMultiCUDAGo _ = runOutCUDA
  runTensorMultiCUDAIOGo _ = runOutCUDAIO
  runTensorMultiCUDADejaFuGo _ = runOutCUDADejaFu
  showTensorMultiFnCUDAWithLaunchGo _ cfg dEnv revNames out =
    showMultiTensorCUDAWithLaunch cfg dEnv (reverse revNames) (collectTensorOutNodes out)

instance (TensorOut o1, TensorOut o2) => TensorMultiFn (o1 :&: o2) where
  type TensorMultiHostFn m (o1 :&: o2) = m (TensorOutHost o1 :&: TensorOutHost o2)
  type TensorMultiDejaFuFn (o1 :&: o2) = IO (Either Condition (TensorOutHost o1 :&: TensorOutHost o2), Trace)
  runTensorMultiIOGo _ = runOutIO
  runTensorMultiCGo _ = runOutC
  runTensorMultiCUDAGo _ = runOutCUDA
  runTensorMultiCUDAIOGo _ = runOutCUDAIO
  runTensorMultiCUDADejaFuGo _ = runOutCUDADejaFu
  showTensorMultiFnCUDAWithLaunchGo _ cfg dEnv revNames out =
    showMultiTensorCUDAWithLaunch cfg dEnv (reverse revNames) (collectTensorOutNodes out)

instance (IxSet i, TensorScalar a, TensorMultiFn r) => TensorMultiFn (Tab i (Expr a) -> r) where
  type TensorMultiHostFn m (Tab i (Expr a) -> r) = VS.Vector a -> TensorMultiHostFn m r
  type TensorMultiDejaFuFn (Tab i (Expr a) -> r) = VS.Vector a -> TensorMultiDejaFuFn r
  runTensorMultiIOGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorMultiIOGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))
  runTensorMultiCGo idx bCfg cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorMultiCGo (idx + 1) bCfg cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))
  runTensorMultiCUDAGo idx bCfg cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorMultiCUDAGo (idx + 1) bCfg cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))
  runTensorMultiCUDAIOGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorMultiCUDAIOGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))
  runTensorMultiCUDADejaFuGo idx cfg dEnv hIn fn vec =
    let nm = argName idx
     in runTensorMultiCUDADejaFuGo (idx + 1) cfg dEnv (bindHostInput @i nm vec hIn) (fn (inputTab @i @a nm))
  showTensorMultiFnCUDAWithLaunchGo idx cfg dEnv revNames fn =
    let nm = argName idx
     in showTensorMultiFnCUDAWithLaunchGo (idx + 1) cfg dEnv (nm : revNames) (fn (inputTab @i @a nm))

instance (TensorScalar a, TensorMultiFn r) => TensorMultiFn (Expr a -> r) where
  type TensorMultiHostFn m (Expr a -> r) = a -> TensorMultiHostFn m r
  type TensorMultiDejaFuFn (Expr a -> r) = a -> TensorMultiDejaFuFn r
  runTensorMultiIOGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorMultiIOGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)
  runTensorMultiCGo idx bCfg cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorMultiCGo (idx + 1) bCfg cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)
  runTensorMultiCUDAGo idx bCfg cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorMultiCUDAGo (idx + 1) bCfg cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)
  runTensorMultiCUDAIOGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorMultiCUDAIOGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)
  runTensorMultiCUDADejaFuGo idx cfg dEnv hIn fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in runTensorMultiCUDADejaFuGo (idx + 1) cfg dEnv (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) (fn argExpr)
  showTensorMultiFnCUDAWithLaunchGo idx cfg dEnv revNames fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in showTensorMultiFnCUDAWithLaunchGo (idx + 1) cfg dEnv (nm : revNames) (fn argExpr)

runTensorMultiIO :: (TensorMultiFn f) => CompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiIO cfg dEnv = runTensorMultiIOGo 0 cfg dEnv emptyHostInputs

runTensorMultiC :: (TensorMultiFn f) => CBuildConfig -> CompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiC bCfg cfg dEnv = runTensorMultiCGo 0 bCfg cfg dEnv emptyHostInputs

runTensorMultiCUDA :: (TensorMultiFn f) => CBuildConfig -> CUDACompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiCUDA bCfg cfg dEnv = runTensorMultiCUDAGo 0 bCfg cfg dEnv emptyHostInputs

runTensorMultiCUDAIO :: (TensorMultiFn f) => CUDACompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiCUDAIO cfg dEnv = runTensorMultiCUDAIOGo 0 cfg dEnv emptyHostInputs

runTensorMultiCUDADejaFu :: (TensorMultiFn f) => CUDACompileConfig -> DimEnv -> f -> TensorMultiDejaFuFn f
runTensorMultiCUDADejaFu cfg dEnv = runTensorMultiCUDADejaFuGo 0 cfg dEnv emptyHostInputs

showTensorMultiFnCUDAWithLaunch ::
  (TensorMultiFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showTensorMultiFnCUDAWithLaunch cfg dEnv = showTensorMultiFnCUDAWithLaunchGo 0 cfg dEnv []
