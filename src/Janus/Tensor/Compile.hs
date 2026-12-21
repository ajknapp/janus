{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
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
    TensorFn,
    TensorFnImpl (..),
    ClassifyTensorFn,
    TensorJanusFn,
    TensorPtrFn,
    TensorHostCont,
    TensorOutShape,
    TensorOutElem,
    TensorOutResult,
    TensorHostFn,
    TensorDejaFuFn,
    TensorDejaFuWithFn,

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
    TensorOut,
    TensorOutImpl (..),
    ClassifyTensorOut,
    TensorOutHost,
    TensorMultiFn,
    TensorMultiFnImpl (..),
    ClassifyTensorMultiFn,
    TensorMultiOut,
    TensorMultiHostCont,
    TensorMultiHostFn,
    TensorMultiDejaFuFn,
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
import Janus.Tensor.IR ((:&:) (..), Expr, RawNode, SomeRawNode (..), Tab, buildNode, materialize)
import Janus.Tensor.Index (DimEnv, IxKind (..), IxSet (..), SIx (..))
import Janus.Tensor.Pack (PackElem, PackIx, TensorHomPack (..))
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

data KTab

data KExpr

data KPack

data KArrowTab

data KArrowExpr

data KArrowPack

type family ClassifyTensorFn (f :: K.Type) :: K.Type where
  ClassifyTensorFn (Tab _ (Expr _) -> _) = KArrowTab
  ClassifyTensorFn (Expr _ -> _) = KArrowExpr
  ClassifyTensorFn (_ -> _) = KArrowPack
  ClassifyTensorFn (Tab _ (Expr _)) = KTab
  ClassifyTensorFn (Expr _) = KExpr
  ClassifyTensorFn _ = KPack

-- | Tag-dispatched implementation class backing 'TensorFn'. Supports
-- @Tab i (Expr a)@, scalar @Expr a@, and any homogeneous structured record
-- ('TensorHomPack') as both inputs and outputs.
class
  ( TensorHostFnImpl tag IO f ~ TensorHostContImpl tag (IO (TensorOutResultImpl tag f)) f,
    TensorDejaFuFnImpl tag f ~ TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), Trace)) f
  ) =>
  TensorFnImpl (tag :: K.Type) (f :: K.Type) where
  type TensorJanusFnImpl tag (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type
  type TensorPtrFnImpl tag (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) f :: K.Type
  type TensorHostContImpl tag (r :: K.Type) f :: K.Type
  type TensorOutShapeImpl tag f :: IxKind
  type TensorOutElemImpl tag f :: K.Type
  type TensorOutResultImpl tag f :: K.Type

  type TensorHostFnImpl tag (m :: K.Type -> K.Type) f :: K.Type
  type TensorHostFnImpl tag m f = TensorHostContImpl tag (m (TensorOutResultImpl tag f)) f

  type TensorDejaFuFnImpl tag f :: K.Type
  type TensorDejaFuFnImpl tag f = TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), Trace)) f

  type TensorDejaFuWithFnImpl tag s f :: K.Type
  type TensorDejaFuWithFnImpl tag s f = TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), s, Trace)) f

  dejaFuWithEqImpl ::
    Proxy s ->
    TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), s, Trace)) f :~: TensorDejaFuWithFnImpl tag s f
  default dejaFuWithEqImpl ::
    (TensorDejaFuWithFnImpl tag s f ~ TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), s, Trace)) f) =>
    Proxy s ->
    TensorHostContImpl tag (IO (Either Condition (TensorOutResultImpl tag f), s, Trace)) f :~: TensorDejaFuWithFnImpl tag s f
  dejaFuWithEqImpl _ = Refl

  reifyTensorFnImpl ::
    forall r.
    Int ->
    [(Text.Text, SomeSIxSpec)] ->
    ( forall i a.
      (IxSet i, TensorScalar a, i ~ TensorOutShapeImpl tag f, a ~ TensorOutElemImpl tag f) =>
      [(Text.Text, SomeSIxSpec)] ->
      Tab i (Expr a) ->
      r
    ) ->
    f ->
    r

  withTensorHostArgsImpl ::
    forall r.
    Int ->
    HostInputMap ->
    ( forall i a.
      (IxSet i, TensorScalar a) =>
      HostInputMap ->
      Tab i (Expr a) ->
      (VS.Vector a -> TensorOutResultImpl tag f) ->
      r
    ) ->
    f ->
    TensorHostContImpl tag r f

  withTensorJanusArgsImpl ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    ( (IxSet (TensorOutShapeImpl tag f), TensorScalar (TensorOutElemImpl tag f)) =>
      InputMap e ->
      TensorView e (TensorOutShapeImpl tag f) (TensorOutElemImpl tag f) ->
      m ()
    ) ->
    TensorJanusFnImpl tag m e f

  withTensorPtrArgsImpl ::
    forall m e.
    (CmdParWorker m e) =>
    Int ->
    InputMap e ->
    [(Text.Text, SomeExp e)] ->
    ( (IxSet (TensorOutShapeImpl tag f), TensorScalar (TensorOutElemImpl tag f)) =>
      InputMap e ->
      TensorView e (TensorOutShapeImpl tag f) (TensorOutElemImpl tag f) ->
      m ()
    ) ->
    TensorPtrFnImpl tag m e f

type TensorFn f = TensorFnImpl (ClassifyTensorFn f) f
type TensorJanusFn m e f = TensorJanusFnImpl (ClassifyTensorFn f) m e f
type TensorPtrFn m e f = TensorPtrFnImpl (ClassifyTensorFn f) m e f
type TensorHostCont r f = TensorHostContImpl (ClassifyTensorFn f) r f
type TensorOutShape f = TensorOutShapeImpl (ClassifyTensorFn f) f
type TensorOutElem f = TensorOutElemImpl (ClassifyTensorFn f) f
type TensorOutResult f = TensorOutResultImpl (ClassifyTensorFn f) f
type TensorHostFn m f = TensorHostFnImpl (ClassifyTensorFn f) m f
type TensorDejaFuFn f = TensorDejaFuFnImpl (ClassifyTensorFn f) f
type TensorDejaFuWithFn s f = TensorDejaFuWithFnImpl (ClassifyTensorFn f) s f

reifyTensorFn ::
  forall f r.
  (TensorFn f) =>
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
reifyTensorFn = reifyTensorFnImpl @(ClassifyTensorFn f) @f

withTensorHostArgs ::
  forall f r.
  (TensorFn f) =>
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
withTensorHostArgs = withTensorHostArgsImpl @(ClassifyTensorFn f) @f

withTensorJanusArgs ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  Int ->
  InputMap e ->
  [(Text.Text, SomeExp e)] ->
  ( (IxSet (TensorOutShape f), TensorScalar (TensorOutElem f)) =>
    InputMap e ->
    TensorView e (TensorOutShape f) (TensorOutElem f) ->
    m ()
  ) ->
  TensorJanusFn m e f
withTensorJanusArgs = withTensorJanusArgsImpl @(ClassifyTensorFn f) @f

withTensorPtrArgs ::
  forall f m e.
  (TensorFn f, CmdParWorker m e) =>
  Int ->
  InputMap e ->
  [(Text.Text, SomeExp e)] ->
  ( (IxSet (TensorOutShape f), TensorScalar (TensorOutElem f)) =>
    InputMap e ->
    TensorView e (TensorOutShape f) (TensorOutElem f) ->
    m ()
  ) ->
  TensorPtrFn m e f
withTensorPtrArgs = withTensorPtrArgsImpl @(ClassifyTensorFn f) @f

dejaFuWithEq ::
  forall f s.
  (TensorFn f) =>
  Proxy s ->
  TensorHostCont (IO (Either Condition (TensorOutResult f), s, Trace)) f :~: TensorDejaFuWithFn s f
dejaFuWithEq = dejaFuWithEqImpl @(ClassifyTensorFn f) @f

-- | Base case: tensor output @Tab i (Expr a)@.
instance (IxSet i, TensorScalar a) => TensorFnImpl KTab (Tab i (Expr a)) where
  type TensorJanusFnImpl KTab m e (Tab i (Expr a)) = TensorView e i a -> m ()
  type TensorPtrFnImpl KTab m e (Tab i (Expr a)) = e (Ptr a) -> m ()
  type TensorHostContImpl KTab r (Tab i (Expr a)) = r
  type TensorOutShapeImpl KTab (Tab i (Expr a)) = i
  type TensorOutElemImpl KTab (Tab i (Expr a)) = a
  type TensorOutResultImpl KTab (Tab i (Expr a)) = VS.Vector a

  reifyTensorFnImpl _ revSpecs k tab = k (reverse revSpecs) tab

  withTensorHostArgsImpl _ hIn k tab = k hIn tab id

  withTensorJanusArgsImpl _ inMap revScalars lowerFn outView =
    withScalarInputs (reverse revScalars) inMap (`lowerFn` outView)

  withTensorPtrArgsImpl _ inMap revScalars lowerFn outPtr =
    withScalarInputs (reverse revScalars) inMap (\fullIn -> lowerFn fullIn (mkTensorView (six @i) outPtr))

-- | Base case: scalar output @Expr a@ (writes to a stack ref in Janus — zero allocation!).
instance (TensorScalar a) => TensorFnImpl KExpr (Expr a) where
  type TensorJanusFnImpl KExpr m e (Expr a) = m (e a)
  type TensorPtrFnImpl KExpr m e (Expr a) = m (e a)
  type TensorHostContImpl KExpr r (Expr a) = r
  type TensorOutShapeImpl KExpr (Expr a) = IxUnit
  type TensorOutElemImpl KExpr (Expr a) = a
  type TensorOutResultImpl KExpr (Expr a) = a

  reifyTensorFnImpl _ revSpecs k expr = k (reverse revSpecs) (forIx @IxUnit (\_ -> expr))

  withTensorHostArgsImpl _ hIn k expr = k hIn (forIx @IxUnit (\_ -> expr)) (VS.! 0)

  withTensorJanusArgsImpl ::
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
  withTensorJanusArgsImpl _ inMap revScalars lowerFn =
    withJanusType @a @e $
      withScalarInputs (reverse revScalars) inMap $ \fullIn -> do
        outRef <- newRef (scalarZeroE (Proxy @a))
        withRefPtr outRef $ \outP ->
          lowerFn fullIn (mkTensorView SIxUnit outP)
        readRef outRef

  withTensorPtrArgsImpl = withTensorJanusArgsImpl @KExpr @(Expr a)

-- | Base case: homogeneous structured record output ('TensorHomPack').
instance (a ~ PackElem p, TensorHomPack a p) => TensorFnImpl KPack p where
  type TensorJanusFnImpl KPack m e p = TensorView e (PackIx (PackElem p) p) (PackElem p) -> m ()
  type TensorPtrFnImpl KPack m e p = e (Ptr (PackElem p)) -> m ()
  type TensorHostContImpl KPack r p = r
  type TensorOutShapeImpl KPack p = PackIx (PackElem p) p
  type TensorOutElemImpl KPack p = PackElem p
  type TensorOutResultImpl KPack p = VS.Vector (PackElem p)

  reifyTensorFnImpl _ revSpecs k val = k (reverse revSpecs) (packTab @a val)

  withTensorHostArgsImpl _ hIn k val = k hIn (packTab @a val) id

  withTensorJanusArgsImpl _ inMap revScalars lowerFn outView =
    withScalarInputs (reverse revScalars) inMap (`lowerFn` outView)

  withTensorPtrArgsImpl _ inMap revScalars lowerFn outPtr =
    withScalarInputs (reverse revScalars) inMap (\fullIn -> lowerFn fullIn (mkTensorView (six @(PackIx a p)) outPtr))

-- | Recursive case: tensor parameter @Tab i (Expr a) -> r@.
instance (IxSet i, TensorScalar a, TensorFn r) => TensorFnImpl KArrowTab (Tab i (Expr a) -> r) where
  type TensorJanusFnImpl KArrowTab m e (Tab i (Expr a) -> r) = TensorView e i a -> TensorJanusFn m e r
  type TensorPtrFnImpl KArrowTab m e (Tab i (Expr a) -> r) = e (Ptr a) -> TensorPtrFn m e r
  type TensorHostContImpl KArrowTab res (Tab i (Expr a) -> r) = VS.Vector a -> TensorHostCont res r
  type TensorOutShapeImpl KArrowTab (Tab i (Expr a) -> r) = TensorOutShape r
  type TensorOutElemImpl KArrowTab (Tab i (Expr a) -> r) = TensorOutElem r
  type TensorOutResultImpl KArrowTab (Tab i (Expr a) -> r) = TensorOutResult r

  reifyTensorFnImpl idx revSpecs k fn =
    let nm = argName idx
        spec = (nm, SomeSIxSpec (six @i) (Proxy @a))
     in reifyTensorFn (idx + 1) (spec : revSpecs) k (fn (inputTab @i @a nm))

  withTensorHostArgsImpl idx hIn k fn vec =
    let nm = argName idx
     in withTensorHostArgs (idx + 1) (bindHostInput @i nm vec hIn) k (fn (inputTab @i @a nm))

  withTensorJanusArgsImpl idx inMap revScalars lowerFn inView =
    let nm = argName idx
     in withTensorJanusArgs @r (idx + 1) (bindInputView nm inView inMap) revScalars lowerFn

  withTensorPtrArgsImpl idx inMap revScalars lowerFn inPtr =
    let nm = argName idx
     in withTensorPtrArgs @r (idx + 1) (bindInputView nm (mkTensorView (six @i) inPtr) inMap) revScalars lowerFn

-- | Recursive case: scalar parameter @Expr a -> r@.
instance (TensorScalar a, TensorFn r) => TensorFnImpl KArrowExpr (Expr a -> r) where
  type TensorJanusFnImpl KArrowExpr m e (Expr a -> r) = e a -> TensorJanusFn m e r
  type TensorPtrFnImpl KArrowExpr m e (Expr a -> r) = e a -> TensorPtrFn m e r
  type TensorHostContImpl KArrowExpr res (Expr a -> r) = a -> TensorHostCont res r
  type TensorOutShapeImpl KArrowExpr (Expr a -> r) = TensorOutShape r
  type TensorOutElemImpl KArrowExpr (Expr a -> r) = TensorOutElem r
  type TensorOutResultImpl KArrowExpr (Expr a -> r) = TensorOutResult r

  reifyTensorFnImpl idx revSpecs k fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
        spec = (nm, SomeSIxSpec SIxUnit (Proxy @a))
     in reifyTensorFn (idx + 1) (spec : revSpecs) k (fn argExpr)

  withTensorHostArgsImpl idx hIn k fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in withTensorHostArgs (idx + 1) (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) k (fn argExpr)

  withTensorJanusArgsImpl idx inMap revScalars lowerFn scalarVal =
    let nm = argName idx
     in withTensorJanusArgs @r (idx + 1) inMap ((nm, SomeExp scalarVal) : revScalars) lowerFn

  withTensorPtrArgsImpl idx inMap revScalars lowerFn scalarVal =
    let nm = argName idx
     in withTensorPtrArgs @r (idx + 1) inMap ((nm, SomeExp scalarVal) : revScalars) lowerFn

-- | Recursive case: homogeneous structured record parameter @p -> r@ ('TensorHomPack').
instance (a ~ PackElem p, TensorHomPack a p, TensorFn r) => TensorFnImpl KArrowPack (p -> r) where
  type TensorJanusFnImpl KArrowPack m e (p -> r) = TensorView e (PackIx (PackElem p) p) (PackElem p) -> TensorJanusFn m e r
  type TensorPtrFnImpl KArrowPack m e (p -> r) = e (Ptr (PackElem p)) -> TensorPtrFn m e r
  type TensorHostContImpl KArrowPack res (p -> r) = VS.Vector (PackElem p) -> TensorHostCont res r
  type TensorOutShapeImpl KArrowPack (p -> r) = TensorOutShape r
  type TensorOutElemImpl KArrowPack (p -> r) = TensorOutElem r
  type TensorOutResultImpl KArrowPack (p -> r) = TensorOutResult r

  reifyTensorFnImpl idx revSpecs k fn =
    let nm = argName idx
        spec = (nm, SomeSIxSpec (six @(PackIx a p)) (Proxy @a))
     in reifyTensorFn (idx + 1) (spec : revSpecs) k (fn (unpackTab @a (inputTab @(PackIx a p) @a nm)))

  withTensorHostArgsImpl idx hIn k fn vec =
    let nm = argName idx
     in withTensorHostArgs (idx + 1) (bindHostInput @(PackIx a p) nm vec hIn) k (fn (unpackTab @a (inputTab @(PackIx a p) @a nm)))

  withTensorJanusArgsImpl idx inMap revScalars lowerFn inView =
    let nm = argName idx
     in withTensorJanusArgs @r (idx + 1) (bindInputView nm inView inMap) revScalars lowerFn

  withTensorPtrArgsImpl idx inMap revScalars lowerFn inPtr =
    let nm = argName idx
     in withTensorPtrArgs @r (idx + 1) (bindInputView nm (mkTensorView (six @(PackIx a p)) inPtr) inMap) revScalars lowerFn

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

data KOutTab

data KOutExpr

data KOutPair

data KOutPack

type family ClassifyTensorOut (o :: K.Type) :: K.Type where
  ClassifyTensorOut (Tab _ (Expr _)) = KOutTab
  ClassifyTensorOut (Expr _) = KOutExpr
  ClassifyTensorOut (_ :&: _) = KOutPair
  ClassifyTensorOut _ = KOutPack

-- | Tag-dispatched implementation class backing 'TensorOut': supports 'Tab',
-- 'Expr', heterogeneous @o1 :&: o2@ products, and any homogeneous structured
-- record ('TensorHomPack').
class TensorOutImpl (tag :: K.Type) (o :: K.Type) where
  type TensorOutHostImpl tag o :: K.Type
  collectTensorOutNodesImpl :: o -> [SomeRawNode]
  unpackTensorOutHostImpl :: [SomeHostOutput] -> (TensorOutHostImpl tag o, [SomeHostOutput])

type TensorOut o = TensorOutImpl (ClassifyTensorOut o) o
type TensorOutHost o = TensorOutHostImpl (ClassifyTensorOut o) o

collectTensorOutNodes :: forall o. (TensorOut o) => o -> [SomeRawNode]
collectTensorOutNodes = collectTensorOutNodesImpl @(ClassifyTensorOut o) @o

unpackTensorOutHost :: forall o. (TensorOut o) => [SomeHostOutput] -> (TensorOutHost o, [SomeHostOutput])
unpackTensorOutHost = unpackTensorOutHostImpl @(ClassifyTensorOut o) @o

instance (IxSet i, TensorScalar a) => TensorOutImpl KOutTab (Tab i (Expr a)) where
  type TensorOutHostImpl KOutTab (Tab i (Expr a)) = VS.Vector a
  collectTensorOutNodesImpl tab = [SomeRawNode (buildNode (materialize tab))]
  unpackTensorOutHostImpl (ho : rest) =
    case unwrapHostOutput @a ho of
      Just vec -> (vec, rest)
      Nothing -> error "unpackTensorOutHost: Tab output scalar type mismatch"
  unpackTensorOutHostImpl [] = error "unpackTensorOutHost: missing Tab output"

instance (TensorScalar a) => TensorOutImpl KOutExpr (Expr a) where
  type TensorOutHostImpl KOutExpr (Expr a) = a
  collectTensorOutNodesImpl expr = [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> expr))))]
  unpackTensorOutHostImpl (ho : rest) =
    case unwrapHostOutput @a ho of
      Just vec -> (vec VS.! 0, rest)
      Nothing -> error "unpackTensorOutHost: Expr output scalar type mismatch"
  unpackTensorOutHostImpl [] = error "unpackTensorOutHost: missing Expr output"

instance (TensorOut o1, TensorOut o2) => TensorOutImpl KOutPair (o1 :&: o2) where
  type TensorOutHostImpl KOutPair (o1 :&: o2) = TensorOutHost o1 :&: TensorOutHost o2
  collectTensorOutNodesImpl (a :&: b) = collectTensorOutNodes a <> collectTensorOutNodes b
  unpackTensorOutHostImpl outs0 =
    let (r1, outs1) = unpackTensorOutHost @o1 outs0
        (r2, outs2) = unpackTensorOutHost @o2 outs1
     in (r1 :&: r2, outs2)

instance (a ~ PackElem p, TensorHomPack a p) => TensorOutImpl KOutPack p where
  type TensorOutHostImpl KOutPack p = VS.Vector (PackElem p)
  collectTensorOutNodesImpl val = [SomeRawNode (buildNode (materialize (packTab @a val)))]
  unpackTensorOutHostImpl (ho : rest) =
    case unwrapHostOutput @a ho of
      Just vec -> (vec, rest)
      Nothing -> error "unpackTensorOutHost: structured output scalar type mismatch"
  unpackTensorOutHostImpl [] = error "unpackTensorOutHost: missing structured output"

unpackTensorOutExact :: forall o. (TensorOut o) => [SomeHostOutput] -> TensorOutHost o
unpackTensorOutExact outs =
  case unpackTensorOutHost @o outs of
    (res, []) -> res
    (_, _ : _) -> error "unpackTensorOutExact: unexpected trailing host outputs"

data KMultiBase

type family ClassifyTensorMultiFn (f :: K.Type) :: K.Type where
  ClassifyTensorMultiFn (Tab _ (Expr _) -> _) = KArrowTab
  ClassifyTensorMultiFn (Expr _ -> _) = KArrowExpr
  ClassifyTensorMultiFn (_ -> _) = KArrowPack
  ClassifyTensorMultiFn _ = KMultiBase

-- | Tag-dispatched implementation class backing 'TensorMultiFn'.
class
  ( TensorMultiHostFnImpl tag IO f ~ TensorMultiHostContImpl tag (IO (TensorMultiOutImpl tag f)) f,
    TensorMultiDejaFuFnImpl tag f ~ TensorMultiHostContImpl tag (IO (Either Condition (TensorMultiOutImpl tag f), Trace)) f
  ) =>
  TensorMultiFnImpl (tag :: K.Type) (f :: K.Type) where
  type TensorMultiOutImpl tag f :: K.Type
  type TensorMultiHostContImpl tag (r :: K.Type) f :: K.Type

  type TensorMultiHostFnImpl tag (m :: K.Type -> K.Type) f :: K.Type
  type TensorMultiHostFnImpl tag m f = TensorMultiHostContImpl tag (m (TensorMultiOutImpl tag f)) f

  type TensorMultiDejaFuFnImpl tag f :: K.Type
  type TensorMultiDejaFuFnImpl tag f = TensorMultiHostContImpl tag (IO (Either Condition (TensorMultiOutImpl tag f), Trace)) f

  reifyTensorMultiFnImpl ::
    Int ->
    [Text.Text] ->
    f ->
    ([Text.Text], [SomeRawNode])

  withTensorMultiHostArgsImpl ::
    forall res.
    Int ->
    HostInputMap ->
    (HostInputMap -> [SomeRawNode] -> ([SomeHostOutput] -> TensorMultiOutImpl tag f) -> res) ->
    f ->
    TensorMultiHostContImpl tag res f

type TensorMultiFn f = TensorMultiFnImpl (ClassifyTensorMultiFn f) f
type TensorMultiOut f = TensorMultiOutImpl (ClassifyTensorMultiFn f) f
type TensorMultiHostCont r f = TensorMultiHostContImpl (ClassifyTensorMultiFn f) r f
type TensorMultiHostFn m f = TensorMultiHostFnImpl (ClassifyTensorMultiFn f) m f
type TensorMultiDejaFuFn f = TensorMultiDejaFuFnImpl (ClassifyTensorMultiFn f) f

reifyTensorMultiFn :: forall f. (TensorMultiFn f) => Int -> [Text.Text] -> f -> ([Text.Text], [SomeRawNode])
reifyTensorMultiFn = reifyTensorMultiFnImpl @(ClassifyTensorMultiFn f) @f

withTensorMultiHostArgs ::
  forall f res.
  (TensorMultiFn f) =>
  Int ->
  HostInputMap ->
  (HostInputMap -> [SomeRawNode] -> ([SomeHostOutput] -> TensorMultiOut f) -> res) ->
  f ->
  TensorMultiHostCont res f
withTensorMultiHostArgs = withTensorMultiHostArgsImpl @(ClassifyTensorMultiFn f) @f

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

instance (TensorOut o) => TensorMultiFnImpl KMultiBase o where
  type TensorMultiOutImpl KMultiBase o = TensorOutHost o
  type TensorMultiHostContImpl KMultiBase r o = r
  reifyTensorMultiFnImpl _ = reifyMultiOut
  withTensorMultiHostArgsImpl _ = multiHostBase

instance (IxSet i, TensorScalar a, TensorMultiFn r) => TensorMultiFnImpl KArrowTab (Tab i (Expr a) -> r) where
  type TensorMultiOutImpl KArrowTab (Tab i (Expr a) -> r) = TensorMultiOut r
  type TensorMultiHostContImpl KArrowTab res (Tab i (Expr a) -> r) = VS.Vector a -> TensorMultiHostCont res r
  reifyTensorMultiFnImpl idx revNames fn =
    let nm = argName idx
     in reifyTensorMultiFn (idx + 1) (nm : revNames) (fn (inputTab @i @a nm))
  withTensorMultiHostArgsImpl idx hIn k fn vec =
    let nm = argName idx
     in withTensorMultiHostArgs @r (idx + 1) (bindHostInput @i nm vec hIn) k (fn (inputTab @i @a nm))

instance (TensorScalar a, TensorMultiFn r) => TensorMultiFnImpl KArrowExpr (Expr a -> r) where
  type TensorMultiOutImpl KArrowExpr (Expr a -> r) = TensorMultiOut r
  type TensorMultiHostContImpl KArrowExpr res (Expr a -> r) = a -> TensorMultiHostCont res r
  reifyTensorMultiFnImpl idx revNames fn =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in reifyTensorMultiFn (idx + 1) (nm : revNames) (fn argExpr)
  withTensorMultiHostArgsImpl idx hIn k fn scalarVal =
    let nm = argName idx
        argExpr = inputTab @IxUnit @a nm ! IxUnit
     in withTensorMultiHostArgs @r (idx + 1) (bindHostInput @IxUnit nm (VS.singleton scalarVal) hIn) k (fn argExpr)

instance (a ~ PackElem p, TensorHomPack a p, TensorMultiFn r) => TensorMultiFnImpl KArrowPack (p -> r) where
  type TensorMultiOutImpl KArrowPack (p -> r) = TensorMultiOut r
  type TensorMultiHostContImpl KArrowPack res (p -> r) = VS.Vector (PackElem p) -> TensorMultiHostCont res r
  reifyTensorMultiFnImpl idx revNames fn =
    let nm = argName idx
     in reifyTensorMultiFn (idx + 1) (nm : revNames) (fn (unpackTab @a (inputTab @(PackIx a p) @a nm)))
  withTensorMultiHostArgsImpl idx hIn k fn vec =
    let nm = argName idx
     in withTensorMultiHostArgs @r (idx + 1) (bindHostInput @(PackIx a p) nm vec hIn) k (fn (unpackTab @a (inputTab @(PackIx a p) @a nm)))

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
