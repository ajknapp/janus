{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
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
{-# LANGUAGE UndecidableInstances #-}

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
import Data.Type.Equality ((:~:) (..))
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
import Janus.Tensor.Compile.Schedule (ScratchPolicy (..))
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Contract.Plan (PlanConfig)
import Janus.Tensor.DSL (IxExpr (IxUnit), forIx, inputTab, (!))
import Janus.Tensor.Foil (S (VoidS))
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
    defaultCompileConfig,
    emptyHostInputs,
    emptyInputs,
    evalMultiTensorC,
    evalMultiTensorIO,
    evalTensorCWithTree,
    evalTensorDejaFu,
    evalTensorIO,
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUSIMD,
    prepareNodeCPUWithTree,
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
-- Callers pass the reversed accumulator so C stack variables appear in source
-- argument order.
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
class
  ( TensorHostFn IO f ~ TensorHostCont (IO (TensorOutResult f)) f,
    TensorDejaFuFn f ~ TensorHostCont (IO (Either Condition (TensorOutResult f), Trace)) f
  ) =>
  TensorFn (f :: K.Type) where
  -- | Type of the compiled function operating on 'TensorView's inside a Janus monad @(m, e)@.
  type TensorJanusFn (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type

  -- | Type of the compiled function operating on raw @e (Ptr a)@ pointers inside @(m, e)@
  -- (directly compatible with 'Janus.Backend.C.withJanusC' and 'Janus.Backend.C.showJanusC').
  type TensorPtrFn (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type

  -- | Continuation-passing host function type taking curried 'VS.Vector' and
  -- scalar arguments and returning @r@.
  type TensorHostCont (r :: K.Type) f :: K.Type

  -- | Output index shape of the tensor function (@'IxUnit@ for scalar-returning functions).
  type TensorOutShape f :: IxKind

  -- | Output scalar element type of the tensor function.
  type TensorOutElem f :: K.Type

  -- | Host-side result type (@VS.Vector b@ for tensor outputs, @b@ for scalar outputs).
  type TensorOutResult f :: K.Type

  -- | Type of host runners ('runTensorIO', 'runTensorC', 'runTensorCUDA', 'runTensorCUDAIO').
  type TensorHostFn (m :: K.Type -> K.Type) f :: K.Type
  type TensorHostFn m f = TensorHostCont (m (TensorOutResult f)) f

  -- | Type of DejaFu runners ('runTensorDejaFu', 'runTensorCUDADejaFu').
  type TensorDejaFuFn f :: K.Type
  type TensorDejaFuFn f = TensorHostCont (IO (Either Condition (TensorOutResult f), Trace)) f

  -- | Type of parameterized DejaFu runner ('runTensorCUDADejaFuWith').
  type TensorDejaFuWithFn s f :: K.Type
  type TensorDejaFuWithFn s f = TensorHostCont (IO (Either Condition (TensorOutResult f), s, Trace)) f

  dejaFuWithEq ::
    Proxy s ->
    TensorHostCont (IO (Either Condition (TensorOutResult f), s, Trace)) f :~: TensorDejaFuWithFn s f
  default dejaFuWithEq ::
    (TensorDejaFuWithFn s f ~ TensorHostCont (IO (Either Condition (TensorOutResult f), s, Trace)) f) =>
    Proxy s ->
    TensorHostCont (IO (Either Condition (TensorOutResult f), s, Trace)) f :~: TensorDejaFuWithFn s f
  dejaFuWithEq _ = Refl

  -- | Reify a curried tensor function into its input specs and output 'Tab'.
  reifyTensorFn ::
    forall r.
    Int ->
    [(Text.Text, SomeSIxSpec)] ->
    ( forall i a.
      (IxSet i, TensorScalar a, i ~ TensorOutShape f, a ~ TensorOutElem f) =>
      [(Text.Text, SomeSIxSpec)] ->
      Tab i (Expr a) ->
      r
    ) ->
    f ->
    r

  -- | Curried host-argument collector driving all @runTensor*@ runners.
  withTensorHostArgs ::
    forall r.
    Int ->
    HostInputMap ->
    ( forall i a.
      (IxSet i, TensorScalar a) =>
      HostInputMap ->
      Tab i (Expr a) ->
      (VS.Vector a -> TensorOutResult f) ->
      r
    ) ->
    f ->
    TensorHostCont r f

  -- | Curried in-Janus 'TensorView' argument collector driving @compileTensor*@.
  withTensorJanusArgs ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    ( (IxSet (TensorOutShape f), TensorScalar (TensorOutElem f)) =>
      InputMap e ->
      TensorView e (TensorOutShape f) (TensorOutElem f) ->
      m ()
    ) ->
    TensorJanusFn m e f

  -- | Curried in-Janus raw @e (Ptr a)@ argument collector driving @compileTensorPtrs*@.
  withTensorPtrArgs ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    ( (IxSet (TensorOutShape f), TensorScalar (TensorOutElem f)) =>
      InputMap e ->
      TensorView e (TensorOutShape f) (TensorOutElem f) ->
      m ()
    ) ->
    TensorPtrFn m e f

-- | Base case: tensor output @Tab i (Expr a)@.
instance (IxSet i, TensorScalar a) => TensorFn (Tab i (Expr a)) where
  type TensorJanusFn m e (Tab i (Expr a)) = TensorView e i a -> m ()
  type TensorPtrFn m e (Tab i (Expr a)) = e (Ptr a) -> m ()
  type TensorHostCont r (Tab i (Expr a)) = r
  type TensorOutShape (Tab i (Expr a)) = i
  type TensorOutElem (Tab i (Expr a)) = a
  type TensorOutResult (Tab i (Expr a)) = VS.Vector a

  reifyTensorFn _ revSpecs k tab = k (reverse revSpecs) tab

  withTensorHostArgs _ hIn k tab = k hIn tab id

  withTensorJanusArgs _ inMap revScalars lowerFn outView =
    withScalarInputs (reverse revScalars) inMap (`lowerFn` outView)

  withTensorPtrArgs _ inMap revScalars lowerFn outPtr =
    withScalarInputs (reverse revScalars) inMap (\fullIn -> lowerFn fullIn (mkTensorView (six @i) outPtr))

-- | Base case: scalar output @Expr a@ (writes to a stack ref in Janus — zero allocation!).
instance (TensorScalar a) => TensorFn (Expr a) where
  type TensorJanusFn m e (Expr a) = m (e a)
  type TensorPtrFn m e (Expr a) = m (e a)
  type TensorHostCont r (Expr a) = r
  type TensorOutShape (Expr a) = IxUnit
  type TensorOutElem (Expr a) = a
  type TensorOutResult (Expr a) = a

  reifyTensorFn _ revSpecs k expr = k (reverse revSpecs) (forIx @IxUnit (\_ -> expr))

  withTensorHostArgs _ hIn k expr = k hIn (forIx @IxUnit (\_ -> expr)) (VS.! 0)

  withTensorJanusArgs ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    ( (IxSet IxUnit, TensorScalar a) =>
      InputMap e ->
      TensorView e IxUnit a ->
      m ()
    ) ->
    m (e a)
  withTensorJanusArgs _ inMap revScalars lowerFn =
    withJanusType @a @e $
      withScalarInputs (reverse revScalars) inMap $ \fullIn -> do
        outRef <- newRef (scalarZeroE (Proxy @a))
        withRefPtr outRef $ \outP ->
          lowerFn fullIn (mkTensorView SIxUnit outP)
        readRef outRef

  withTensorPtrArgs = withTensorJanusArgs @(Expr a)

-- | Recursive case: tensor parameter @Tab i (Expr a) -> r@.
instance (IxSet i, TensorScalar a, TensorFn r) => TensorFn (Tab i (Expr a) -> r) where
  type TensorJanusFn m e (Tab i (Expr a) -> r) = TensorView e i a -> TensorJanusFn m e r
  type TensorPtrFn m e (Tab i (Expr a) -> r) = e (Ptr a) -> TensorPtrFn m e r
  type TensorHostCont res (Tab i (Expr a) -> r) = VS.Vector a -> TensorHostCont res r
  type TensorOutShape (Tab i (Expr a) -> r) = TensorOutShape r
  type TensorOutElem (Tab i (Expr a) -> r) = TensorOutElem r
  type TensorOutResult (Tab i (Expr a) -> r) = TensorOutResult r

  reifyTensorFn idx revSpecs k fn =
    let nm = argName idx
        spec = (nm, SomeSIxSpec (six @i) (Proxy @a))
     in reifyTensorFn (idx + 1) (spec : revSpecs) k (fn (inputTab @i @a nm))

  withTensorHostArgs idx hIn k fn vec =
    let nm = argName idx
     in withTensorHostArgs (idx + 1) (bindHostInput @i nm vec hIn) k (fn (inputTab @i @a nm))

  withTensorJanusArgs idx inMap revScalars lowerFn inView =
    let nm = argName idx
     in withTensorJanusArgs @r (idx + 1) (bindInputView nm inView inMap) revScalars lowerFn

  withTensorPtrArgs idx inMap revScalars lowerFn inPtr =
    let nm = argName idx
     in withTensorPtrArgs @r (idx + 1) (bindInputView nm (mkTensorView (six @i) inPtr) inMap) revScalars lowerFn

-- | Recursive case: scalar parameter @Expr a -> r@.
instance (TensorScalar a, TensorFn r) => TensorFn (Expr a -> r) where
  type TensorJanusFn m e (Expr a -> r) = e a -> TensorJanusFn m e r
  type TensorPtrFn m e (Expr a -> r) = e a -> TensorPtrFn m e r
  type TensorHostCont res (Expr a -> r) = a -> TensorHostCont res r
  type TensorOutShape (Expr a -> r) = TensorOutShape r
  type TensorOutElem (Expr a -> r) = TensorOutElem r
  type TensorOutResult (Expr a -> r) = TensorOutResult r

  reifyTensorFn idx revSpecs k fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
        spec = (nm, SomeSIxSpec SIxUnit (Proxy @a))
     in reifyTensorFn (idx + 1) (spec : revSpecs) k (fn argExpr)

  withTensorHostArgs idx hIn k fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in withTensorHostArgs (idx + 1) (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) k (fn argExpr)

  withTensorJanusArgs idx inMap revScalars lowerFn scalarVal =
    let nm = argName idx
     in withTensorJanusArgs @r (idx + 1) inMap ((nm, SomeExp scalarVal) : revScalars) lowerFn

  withTensorPtrArgs idx inMap revScalars lowerFn scalarVal =
    let nm = argName idx
     in withTensorPtrArgs @r (idx + 1) inMap ((nm, SomeExp scalarVal) : revScalars) lowerFn

--------------------------------------------------------------------------------
-- Public Top-Level Entry Points
--------------------------------------------------------------------------------

prepareTensorFnWithTree ::
  forall f.
  (TensorFn f) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  PreparedNode (TensorOutShape f) (TensorOutElem f)
prepareTensorFnWithTree cfg mTree dEnv =
  reifyTensorFn 0 [] (\_ tab -> prepareNodeCPUWithTree cfg mTree dEnv (buildNode (materialize tab)))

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
  let !prep = prepareTensorFnWithTree cfg Nothing dEnv fn
   in withTensorJanusArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg Nothing dEnv fullIn Nothing prep outView)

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
  let !prep = prepareTensorFnWithTree cfg Nothing dEnv fn
   in withTensorJanusArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPUSIMD cfg Nothing dEnv fullIn Nothing prep outView)

-- | Like 'compileTensor', with an explicit 'ContractionTree' override (e.g.,
-- chosen empirically via 'Janus.Tensor.Bench'). Threads the overridden tree
-- directly into 'prepareNodeCPUWithTree' so scratchpad sizing,
-- 'cpExtraOffsets', and Phase-3 schedules all match the chosen tree.
compileTensorWithTree ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorJanusFn m e f
compileTensorWithTree cfg mTree dEnv fn =
  let !prep = prepareTensorFnWithTree cfg mTree dEnv fn
   in withTensorJanusArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg mTree dEnv fullIn Nothing prep outView)

-- | Zero-heap-allocation variant of 'compileTensor' using a caller-supplied
-- scratchpad buffer of size @planFnScratchBytesWith cfg dEnv fn@.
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
      !prep = prepareTensorFnWithTree cfg' Nothing dEnv fn
   in withTensorJanusArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg' Nothing dEnv fullIn (Just scratchBuf) prep outView)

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
  let !prep = prepareTensorFnWithTree cfg Nothing dEnv fn
   in withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg Nothing dEnv fullIn Nothing prep outView)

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
  let !prep = prepareTensorFnWithTree cfg Nothing dEnv fn
   in withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPUSIMD cfg Nothing dEnv fullIn Nothing prep outView)

-- | Like 'compileTensorPtrs', with an explicit 'ContractionTree' override
-- threaded through 'prepareNodeCPUWithTree'.
compileTensorPtrsWithTree ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorPtrFn m e f
compileTensorPtrsWithTree cfg mTree dEnv fn =
  let !prep = prepareTensorFnWithTree cfg mTree dEnv fn
   in withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg mTree dEnv fullIn Nothing prep outView)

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
      !prep = prepareTensorFnWithTree cfg' Nothing dEnv fn
   in withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg' Nothing dEnv fullIn (Just scratchBuf) prep outView)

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
      !prep = prepareTensorFnWithTree cfg' Nothing dEnv fn
      !scratchBytes = preparedScratchBytes prep
   in (scratchBytes, \scratchBuf -> withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPU cfg' Nothing dEnv fullIn (Just scratchBuf) prep outView))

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
      !prep = prepareTensorFnWithTree cfg' Nothing dEnv fn
      !scratchBytes = preparedScratchBytes prep
   in (scratchBytes, \scratchBuf -> withTensorPtrArgs @f @m @e 0 emptyInputs [] (\fullIn outView -> lowerPreparedNodeCPUSIMD cfg' Nothing dEnv fullIn (Just scratchBuf) prep outView))

runTensorIO :: forall f. (TensorFn f) => CompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorIO cfg dEnv =
  withTensorHostArgs @f @(IO (TensorOutResult f)) 0 emptyHostInputs (\hIn tab extract -> extract <$> evalTensorIO cfg dEnv hIn tab)

runTensorC :: (TensorFn f) => CBuildConfig -> CompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorC bCfg cfg dEnv = runTensorCWithTree bCfg cfg Nothing dEnv

runTensorCWithTree ::
  forall f.
  (TensorFn f) =>
  CBuildConfig ->
  CompileConfig ->
  Maybe ContractionTree ->
  DimEnv ->
  f ->
  TensorHostFn IO f
runTensorCWithTree bCfg cfg mTree dEnv =
  withTensorHostArgs @f @(IO (TensorOutResult f)) 0 emptyHostInputs (\hIn tab extract -> extract <$> evalTensorCWithTree bCfg cfg mTree dEnv hIn tab)

runTensorDejaFu :: forall f. (TensorFn f) => CompileConfig -> Int -> DimEnv -> f -> TensorDejaFuFn f
runTensorDejaFu cfg nWorkers dEnv =
  withTensorHostArgs @f @(IO (Either Condition (TensorOutResult f), Trace)) 0 emptyHostInputs $ \hIn tab extract -> do
    (eRes, tr) <- evalTensorDejaFu cfg nWorkers dEnv hIn tab
    pure (fmap extract eRes, tr)

runTensorCUDA :: forall f. (TensorFn f) => CBuildConfig -> CUDACompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorCUDA bCfg cfg dEnv =
  withTensorHostArgs @f @(IO (TensorOutResult f)) 0 emptyHostInputs (\hIn tab extract -> extract <$> evalTensorCUDA bCfg cfg dEnv hIn tab)

runTensorCUDAIO :: forall f. (TensorFn f) => CUDACompileConfig -> DimEnv -> f -> TensorHostFn IO f
runTensorCUDAIO cfg dEnv =
  withTensorHostArgs @f @(IO (TensorOutResult f)) 0 emptyHostInputs (\hIn tab extract -> extract <$> evalTensorCUDAIO cfg dEnv hIn tab)

runTensorCUDADejaFuWith ::
  forall s f.
  (TensorFn f) =>
  Scheduler s ->
  MemType ->
  s ->
  CUDACompileConfig ->
  DimEnv ->
  f ->
  TensorDejaFuWithFn s f
runTensorCUDADejaFuWith sched mem s0 cfg dEnv =
  case dejaFuWithEq @f (Proxy @s) of
    Refl ->
      withTensorHostArgs @f @(IO (Either Condition (TensorOutResult f), s, Trace)) 0 emptyHostInputs $ \hIn tab extract -> do
        (eRes, s1, tr) <- evalTensorCUDADejaFuWith sched mem s0 cfg dEnv hIn tab
        pure (fmap extract eRes, s1, tr)

-- | Convenience 'runTensorCUDADejaFu' using 'roundRobinSched' and 'defaultMemType'.
runTensorCUDADejaFu ::
  forall f.
  (TensorFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  TensorDejaFuFn f
runTensorCUDADejaFu cfg dEnv =
  withTensorHostArgs @f @(IO (Either Condition (TensorOutResult f), Trace)) 0 emptyHostInputs $ \hIn tab extract -> do
    (eRes, tr) <- evalTensorCUDADejaFu cfg dEnv hIn tab
    pure (fmap extract eRes, tr)

showTensorFnC :: (TensorFn f) => CompileConfig -> DimEnv -> String -> f -> IO String
showTensorFnC cfg dEnv fnName =
  reifyTensorFn 0 [] (\specs tab -> showTensorC cfg dEnv specs fnName tab)

showTensorFnCUDA :: (TensorFn f) => CUDACompileConfig -> DimEnv -> f -> [String]
showTensorFnCUDA cfg dEnv =
  reifyTensorFn 0 [] (\specs tab -> showTensorCUDA cfg dEnv (map fst specs) tab)

showTensorFnCUDAWithLaunch ::
  (TensorFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showTensorFnCUDAWithLaunch cfg dEnv =
  reifyTensorFn 0 [] (\specs tab -> showTensorCUDAWithLaunch cfg dEnv (map fst specs) tab)

-- | Compute the scratchpad size in bytes for a tensor function under
-- 'defaultCompileConfig' (which uses 'greedyCPUILPConfig') with the supplied
-- 'PlanConfig'. When using a customized 'CompileConfig', prefer
-- 'planFnScratchBytesWith'.
planFnScratchBytes :: (TensorFn f) => PlanConfig -> DimEnv -> f -> Int
planFnScratchBytes pCfg = planFnScratchBytesWith (defaultCompileConfig {ccPlanConfig = pCfg})

-- | Compute the exact scratchpad size in bytes required by
-- 'compileTensorWithScratch' \/ 'compileTensorPtrsWithScratch' under the
-- supplied 'CompileConfig', using the exact synced 'ILPConfig' as
-- 'prepareNodeCPUWithTree'.
planFnScratchBytesWith :: (TensorFn f) => CompileConfig -> DimEnv -> f -> Int
planFnScratchBytesWith cfg dEnv fn = preparedScratchBytes (prepareTensorFnWithTree cfg Nothing dEnv fn)

-- | Reify a purely functional Haskell tensor function into its Merkle-hashed
-- 'RawNode' IR graph without needing manual 'inputTab' calls.
buildTensorFn :: (TensorFn f) => f -> RawNode VoidS (TensorOutShape f) (TensorOutElem f)
buildTensorFn = reifyTensorFn 0 [] (\_ tab -> buildNode (materialize tab))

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
class
  ( TensorMultiHostFn IO f ~ TensorMultiHostCont (IO (TensorMultiOut f)) f,
    TensorMultiDejaFuFn f ~ TensorMultiHostCont (IO (Either Condition (TensorMultiOut f), Trace)) f
  ) =>
  TensorMultiFn (f :: K.Type) where
  type TensorMultiOut f :: K.Type
  type TensorMultiHostCont (r :: K.Type) f :: K.Type

  type TensorMultiHostFn (m :: K.Type -> K.Type) f :: K.Type
  type TensorMultiHostFn m f = TensorMultiHostCont (m (TensorMultiOut f)) f

  type TensorMultiDejaFuFn f :: K.Type
  type TensorMultiDejaFuFn f = TensorMultiHostCont (IO (Either Condition (TensorMultiOut f), Trace)) f

  reifyTensorMultiFn ::
    Int ->
    [Text.Text] ->
    f ->
    ([Text.Text], [SomeRawNode])

  withTensorMultiHostArgs ::
    forall res.
    Int ->
    HostInputMap ->
    (HostInputMap -> [SomeRawNode] -> ([SomeHostOutput] -> TensorMultiOut f) -> res) ->
    f ->
    TensorMultiHostCont res f

reifyMultiOut :: (TensorOut o) => [Text.Text] -> o -> ([Text.Text], [SomeRawNode])
reifyMultiOut revNames out = (reverse revNames, collectTensorOutNodes out)

multiHostBase ::
  forall o res.
  (TensorOut o) =>
  HostInputMap ->
  (HostInputMap -> [SomeRawNode] -> ([SomeHostOutput] -> TensorOutHost o) -> res) ->
  o ->
  res
multiHostBase hIn k out = k hIn (collectTensorOutNodes out) (unpackTensorOutExact @o)

instance (IxSet i, TensorScalar a) => TensorMultiFn (Tab i (Expr a)) where
  type TensorMultiOut (Tab i (Expr a)) = VS.Vector a
  type TensorMultiHostCont r (Tab i (Expr a)) = r
  reifyTensorMultiFn _ = reifyMultiOut
  withTensorMultiHostArgs _ = multiHostBase

instance (TensorScalar a) => TensorMultiFn (Expr a) where
  type TensorMultiOut (Expr a) = a
  type TensorMultiHostCont r (Expr a) = r
  reifyTensorMultiFn _ = reifyMultiOut
  withTensorMultiHostArgs _ = multiHostBase

instance (TensorOut o1, TensorOut o2) => TensorMultiFn (o1 :&: o2) where
  type TensorMultiOut (o1 :&: o2) = TensorOutHost o1 :&: TensorOutHost o2
  type TensorMultiHostCont r (o1 :&: o2) = r
  reifyTensorMultiFn _ = reifyMultiOut
  withTensorMultiHostArgs _ = multiHostBase

instance (IxSet i, TensorScalar a, TensorMultiFn r) => TensorMultiFn (Tab i (Expr a) -> r) where
  type TensorMultiOut (Tab i (Expr a) -> r) = TensorMultiOut r
  type TensorMultiHostCont res (Tab i (Expr a) -> r) = VS.Vector a -> TensorMultiHostCont res r
  reifyTensorMultiFn idx revNames fn =
    let nm = argName idx
     in reifyTensorMultiFn (idx + 1) (nm : revNames) (fn (inputTab @i @a nm))
  withTensorMultiHostArgs idx hIn k fn vec =
    let nm = argName idx
     in withTensorMultiHostArgs @r (idx + 1) (bindHostInput @i nm vec hIn) k (fn (inputTab @i @a nm))

instance (TensorScalar a, TensorMultiFn r) => TensorMultiFn (Expr a -> r) where
  type TensorMultiOut (Expr a -> r) = TensorMultiOut r
  type TensorMultiHostCont res (Expr a -> r) = a -> TensorMultiHostCont res r
  reifyTensorMultiFn idx revNames fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in reifyTensorMultiFn (idx + 1) (nm : revNames) (fn argExpr)
  withTensorMultiHostArgs idx hIn k fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in withTensorMultiHostArgs @r (idx + 1) (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) k (fn argExpr)

runTensorMultiIO :: forall f. (TensorMultiFn f) => CompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiIO cfg dEnv =
  withTensorMultiHostArgs @f @(IO (TensorMultiOut f)) 0 emptyHostInputs (\hIn nodes unpack -> unpack <$> evalMultiTensorIO cfg dEnv hIn nodes)

runTensorMultiC :: forall f. (TensorMultiFn f) => CBuildConfig -> CompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiC bCfg cfg dEnv =
  withTensorMultiHostArgs @f @(IO (TensorMultiOut f)) 0 emptyHostInputs (\hIn nodes unpack -> unpack <$> evalMultiTensorC bCfg cfg dEnv hIn nodes)

runTensorMultiCUDA :: forall f. (TensorMultiFn f) => CBuildConfig -> CUDACompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiCUDA bCfg cfg dEnv =
  withTensorMultiHostArgs @f @(IO (TensorMultiOut f)) 0 emptyHostInputs (\hIn nodes unpack -> unpack <$> evalMultiTensorCUDA bCfg cfg dEnv hIn nodes)

runTensorMultiCUDAIO :: forall f. (TensorMultiFn f) => CUDACompileConfig -> DimEnv -> f -> TensorMultiHostFn IO f
runTensorMultiCUDAIO cfg dEnv =
  withTensorMultiHostArgs @f @(IO (TensorMultiOut f)) 0 emptyHostInputs (\hIn nodes unpack -> unpack <$> evalMultiTensorCUDAIO cfg dEnv hIn nodes)

runTensorMultiCUDADejaFu :: forall f. (TensorMultiFn f) => CUDACompileConfig -> DimEnv -> f -> TensorMultiDejaFuFn f
runTensorMultiCUDADejaFu cfg dEnv =
  withTensorMultiHostArgs @f @(IO (Either Condition (TensorMultiOut f), Trace)) 0 emptyHostInputs $ \hIn nodes unpack -> do
    (eRes, tr) <- evalMultiTensorCUDADejaFu cfg dEnv hIn nodes
    pure (fmap unpack eRes, tr)

showTensorMultiFnCUDAWithLaunch ::
  (TensorMultiFn f) =>
  CUDACompileConfig ->
  DimEnv ->
  f ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showTensorMultiFnCUDAWithLaunch cfg dEnv fn =
  let (inNames, nodes) = reifyTensorMultiFn 0 [] fn
   in showMultiTensorCUDAWithLaunch cfg dEnv inNames nodes
