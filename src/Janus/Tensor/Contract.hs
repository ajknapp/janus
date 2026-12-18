{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Indicial Einstein tensor contraction DSL for @Janus.Tensor@, inspired by
-- Bernardy & Jansson's /Albert/ (<https://arxiv.org/abs/2312.02664>):
--
-- * **Curried indicial indexing ('ind')**: lift any 'Tab' into a curried
--   function of its axes (@ind core i j k@, @ind psi01 x0 x1@, @ind s@).
-- * **Free (output) indices = outer lambdas ('contract' \/ 'contractWith')**:
--   @contract $ \\a b c -> ...@ builds a 3D 'Tab' directly.
-- * **Contracted (dummy) indices = local summation binders ('sumOver')**:
--   @sumOver $ \\i j k -> ...@ binds contracted axes locally and flattens
--   nested sums into a single optimal 'NContract' hypergraph.
-- * **Algebraic factor product ('(.*)')**: combines indexed 'IxTerm's across
--   any open-world 'TensorSemiring' ('StandardSR', 'LogSR', 'TropicalMaxSR',
--   'TropicalMinSR', 'BooleanSR', and custom semirings).
--
-- @
-- -- 3D Tucker reconstruction (StandardSR default):
-- tucker core u v w =
--   contract $ \\a b c ->
--     sumOver $ \\i j k ->
--       ind core i j k .* ind u a i .* ind v b j .* ind w c k
--
-- -- Polymorphic semiring factor-graph scalar contraction:
-- factorGraphZ \@sr u0 u1 psi01 =
--   contractScalarWith \@sr $
--     sumOver $ \\x0 x1 ->
--       ind u0 x0 .* ind u1 x1 .* ind psi01 x0 x1
-- @
--
-- Also re-exports the contraction hypergraph model, exact DP \/ heuristic
-- planners, and automatic IR contraction recognition pass.
module Janus.Tensor.Contract
  ( -- * Re-exported Submodules
    module Janus.Tensor.Contract.Hypergraph,
    module Janus.Tensor.Contract.Plan,
    module Janus.Tensor.Contract.Recognize,

    -- * Typed Contraction Axes
    Axis (..),
    tagAxis,
    untagAxis,
    pairAxis,
    splitAxis,

    -- * Indicial Scalar Terms & Curried Indexing
    IxTerm (..),
    (.*),
    Indicial,
    IndicialTab (..),
    ind,
    ind1,
    ind2,

    -- * Local Dummy-Index Summation Binder
    SumFn (..),
    sumOver,

    -- * Free Output-Index Contraction Entry Points
    OutFn (..),
    contract,
    contractWith,
    contractScalar,
    contractScalarWith,
    contractNodeWith,

    -- * Matrix-Chain Convenience Combinators
    contract2,
    contract3,
    contract4,
  )
where

import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Janus.Tensor.Algebra
  ( StandardSR,
    TensorScalar,
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.Contract.Hypergraph
import Janus.Tensor.Contract.Plan
import Janus.Tensor.Contract.Recognize
import Janus.Tensor.Foil (Distinct, S, Scope)
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr,
    IxExpr (IxExprConst),
    RawIx (RIxConst),
    TNode (..),
    Tab (..),
    fromNode,
    materialize,
    mkContract,
    nodeIsClosed,
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxKind (..),
    IxSet (..),
    SIx (SIxUnit),
    sixFlatDims,
  )

--------------------------------------------------------------------------------
-- 1. Typed Contraction Axes & Internal Hypergraph Builder State
--------------------------------------------------------------------------------

-- | Typed handle to a contraction axis (or composite axis) of shape @i@.
newtype Axis (i :: IxKind) = Axis
  { axisLabels :: [Int]
  }
  deriving stock (Eq, Ord, Show)

-- | Tag an axis with a phantom 'IxTagged' symbol @s@.
tagAxis :: forall s i. Axis i -> Axis (IxTagged s i)
tagAxis (Axis ls) = Axis ls

-- | Strip a phantom 'IxTagged' symbol from an axis.
untagAxis :: Axis (IxTagged s i) -> Axis i
untagAxis (Axis ls) = Axis ls

-- | Combine two axes into a composite 'IxProd' axis.
pairAxis :: Axis i -> Axis j -> Axis (IxProd i j)
pairAxis (Axis a) (Axis b) = Axis (a <> b)

-- | Split a composite 'IxProd' axis into its left and right components.
splitAxis :: forall i j. (IxSet i) => Axis (IxProd i j) -> (Axis i, Axis j)
splitAxis (Axis ls) =
  let n = length (sixFlatDims (six @i))
   in (Axis (take n ls), Axis (drop n ls))

data CBState (n :: S) a = CBState
  { cbNextId :: !Int,
    cbVerts :: !(Map.Map Int DimSpec),
    cbRevOperands :: ![ContractOperand n a],
    cbScope :: !(Scope n)
  }

allocAxis :: forall i n a. (IxSet i) => State (CBState n a) (Axis i)
allocAxis = do
  let dims = sixFlatDims (six @i)
  start <- gets cbNextId
  let ids = [start .. start + length dims - 1]
      newVerts = Map.fromList (zip ids dims)
  modify' (\st -> st {cbNextId = start + length dims, cbVerts = Map.union newVerts (cbVerts st)})
  pure (Axis ids)

emitOperand :: (TensorScalar a) => Tab i (Expr a) -> [Int] -> IxTerm a
emitOperand tab ls = IxTerm $ do
  sc <- gets cbScope
  let op = ContractOperand (unTNode (materialize tab) sc) ls
  modify' (\st -> st {cbRevOperands = op : cbRevOperands st})

--------------------------------------------------------------------------------
-- 2. Indicial Scalar Terms & Curried Indexing
--------------------------------------------------------------------------------

-- | An indexed scalar term inside an Einstein contraction hypergraph.
-- Combines via semiring tensor multiplication '(.*)' (or 'Semigroup' '<>')
-- and supports nested 'sumOver' contractions that flatten automatically into
-- a single optimal 'NContract' hypergraph.
newtype IxTerm (a :: K.Type) = IxTerm
  { evalIxTerm :: forall n. (Distinct n) => State (CBState n a) ()
  }

instance Semigroup (IxTerm a) where
  IxTerm m1 <> IxTerm m2 = IxTerm (m1 >> m2)

instance Monoid (IxTerm a) where
  mempty = IxTerm (pure ())

infixl 7 .*

-- | Semiring tensor product of two indexed terms (works across all
-- 'TensorSemiring' instances including 'StandardSR', 'LogSR',
-- 'TropicalMaxSR', 'TropicalMinSR', 'BooleanSR', and custom semirings).
(.*) :: IxTerm a -> IxTerm a -> IxTerm a
(.*) = (<>)

-- | Curried indicial function type corresponding to an index shape @i@:
-- flattens both right- and left-nested 'IxProd' trees into curried 'Axis'
-- arguments of arbitrary rank.
type family Indicial (i :: IxKind) (r :: K.Type) :: K.Type where
  Indicial IxUnit r = r
  Indicial (IxDim d) r = Axis (IxDim d) -> r
  Indicial (IxSum i j) r = Axis (IxSum i j) -> r
  Indicial (IxTagged s i) r = Axis (IxTagged s i) -> r
  Indicial (IxProd i j) r = Indicial i (Indicial j r)

-- | Reifies curried indicial application for any concrete 'IxKind' shape @i@.
class IndicialTab (i :: IxKind) where
  indicialApply :: ([Int] -> r) -> Indicial i r

instance IndicialTab IxUnit where
  indicialApply k = k []

instance IndicialTab (IxDim d) where
  indicialApply k ax = k (axisLabels ax)

instance IndicialTab (IxSum i j) where
  indicialApply k ax = k (axisLabels ax)

instance IndicialTab (IxTagged s i) where
  indicialApply k ax = k (axisLabels ax)

instance (IndicialTab i, IndicialTab j) => IndicialTab (IxProd i j) where
  indicialApply k = indicialApply @i (\ls1 -> indicialApply @j (\ls2 -> k (ls1 <> ls2)))

-- | Lift a 'Tab' into curried indicial form:
--
-- * @ScalarTab@ -> @IxTerm a@ (0 args: @ind s@)
-- * @VectorTab@ -> @Axis i -> IxTerm a@ (1 arg: @ind v i@)
-- * @MatrixTab@ -> @Axis i -> Axis j -> IxTerm a@ (2 args: @ind m i j@)
-- * @Tensor3Tab@ -> @Axis i -> Axis j -> Axis k -> IxTerm a@ (3 args: @ind t i j k@)
-- * Works for arbitrary rank and both right- and left-nested 'IxProd' shapes.
ind :: forall i a. (TensorScalar a, IndicialTab i) => Tab i (Expr a) -> Indicial i (IxTerm a)
ind tab = indicialApply @i (emitOperand tab)

-- | Index a 'Tab' with a single (possibly polymorphic or composite 'IxProd') 'Axis'.
ind1 :: (TensorScalar a) => Tab i (Expr a) -> Axis i -> IxTerm a
ind1 tab ax = emitOperand tab (axisLabels ax)

-- | Index a 2-factor product @Tab (IxProd i j)@ with two polymorphic 'Axis' arguments.
ind2 :: (TensorScalar a) => Tab (IxProd i j) (Expr a) -> Axis i -> Axis j -> IxTerm a
ind2 tab ax1 ax2 = emitOperand tab (axisLabels ax1 <> axisLabels ax2)

--------------------------------------------------------------------------------
-- 3. Local Dummy-Index Summation Binder (`SumFn`, `sumOver`)
--------------------------------------------------------------------------------

-- | Curried functions binding any number of contracted (dummy) 'Axis'
-- variables over an 'IxTerm'.
class SumFn (f :: K.Type) where
  type SumElem f :: K.Type
  evalSumFn :: (Distinct n) => f -> State (CBState n (SumElem f)) ()

instance SumFn (IxTerm a) where
  type SumElem (IxTerm a) = a
  evalSumFn = evalIxTerm

instance (arg ~ Axis j, IxSet j, SumFn r) => SumFn (arg -> r) where
  type SumElem (arg -> r) = SumElem r
  evalSumFn f = allocAxis @j >>= evalSumFn . f

-- | Bind one or more dummy (contracted) indices over a semiring product of
-- indexed tensors, e.g. @sumOver $ \\i j k -> ind g i j k .* ind u a i ...@.
-- May be nested arbitrarily (e.g. for recursive runtime-length chains);
-- all nested sums flatten into a single optimal 'NContract' hypergraph.
sumOver :: (SumFn f) => f -> IxTerm (SumElem f)
sumOver f = IxTerm (evalSumFn f)

--------------------------------------------------------------------------------
-- 4. Free Output-Index Contraction Entry Points (`OutFn`)
--------------------------------------------------------------------------------

-- | Extract the 'IxKind' carried by an 'Axis' argument type.
type family AxisOf (arg :: K.Type) :: IxKind where
  AxisOf (Axis i) = i

-- | Curried functions binding 0 or more free (output) 'Axis' variables and
-- returning an 'IxTerm'. Multi-argument lambdas build right-nested 'IxProd'
-- shapes matching 'ScalarTab', 'VectorTab', 'MatrixTab', 'Tensor3Tab'..
-- 'Tensor9Tab', and 'DimsToIx'.
class OutFn (f :: K.Type) where
  type OutIx f :: IxKind
  type OutElem f :: K.Type
  evalOutFn :: (Distinct n) => f -> State (CBState n (OutElem f)) [Int]

instance OutFn (IxTerm a) where
  type OutIx (IxTerm a) = IxUnit
  type OutElem (IxTerm a) = a
  evalOutFn t = evalIxTerm t >> pure []

instance (arg ~ Axis j, IxSet j) => OutFn (arg -> IxTerm a) where
  type OutIx (arg -> IxTerm a) = AxisOf arg
  type OutElem (arg -> IxTerm a) = a
  evalOutFn f = do
    ax <- allocAxis @j
    evalIxTerm (f ax)
    pure (axisLabels ax)

instance (arg ~ Axis j, IxSet j, OutFn (arg2 -> rest)) => OutFn (arg -> arg2 -> rest) where
  type OutIx (arg -> arg2 -> rest) = IxProd (AxisOf arg) (OutIx (arg2 -> rest))
  type OutElem (arg -> arg2 -> rest) = OutElem (arg2 -> rest)
  evalOutFn f = do
    ax <- allocAxis @j
    restLs <- evalOutFn (f ax)
    pure (axisLabels ax <> restLs)

-- | Build an unplanned N-ary 'NContract' IR node over any open-world
-- 'TensorSemiring' @sr@.
contractNodeWith ::
  forall sr f.
  (OutFn f, IxSet (OutIx f), TensorSemiring sr (OutElem f)) =>
  f ->
  TNode (OutIx f) (OutElem f)
contractNodeWith fn = TNode $ \sc ->
  let initSt = CBState {cbNextId = 0, cbVerts = Map.empty, cbRevOperands = [], cbScope = sc}
      (outLabels, finalSt) = runState (evalOutFn fn) initSt
      ops = reverse (cbRevOperands finalSt)
      spec =
        ContractSpec
          { csOutShape = six @(OutIx f),
            csOutLabels = outLabels,
            csVertices = cbVerts finalSt,
            csOperands = ops
          }
      sr = someSemiring @sr @(OutElem f)
   in if all (\(ContractOperand opN _) -> nodeIsClosed opN) ops
        then mkContract sr spec
        else case tryLowerContractToFor sc sr spec of
          Just lowered -> lowered
          Nothing -> mkContract sr spec

-- | Build an N-ary Einstein tensor contraction over any open-world
-- 'TensorSemiring' @sr@ via visible type application (e.g. @contractWith \@LogSR@).
contractWith ::
  forall sr f.
  (OutFn f, IxSet (OutIx f), TensorSemiring sr (OutElem f)) =>
  f ->
  Tab (OutIx f) (Expr (OutElem f))
contractWith = fromNode . contractNodeWith @sr

-- | Build an N-ary Einstein tensor contraction over 'StandardSR' @(+, *)@.
contract ::
  forall f.
  (OutFn f, IxSet (OutIx f), TensorSemiring StandardSR (OutElem f)) =>
  f ->
  Tab (OutIx f) (Expr (OutElem f))
contract = contractWith @StandardSR

-- | Build a scalar-valued N-ary Einstein contraction returning @Expr a@
-- directly over any open-world 'TensorSemiring' @sr@.
contractScalarWith ::
  forall sr a.
  (TensorSemiring sr a) =>
  IxTerm a ->
  Expr a
contractScalarWith term = tabIndex (contractWith @sr term) (IxExprConst (RIxConst 0 SIxUnit))

-- | Build a scalar-valued N-ary Einstein contraction returning @Expr a@
-- directly over 'StandardSR' @(+, *)@.
contractScalar ::
  forall a.
  (TensorSemiring StandardSR a) =>
  IxTerm a ->
  Expr a
contractScalar = contractScalarWith @StandardSR

--------------------------------------------------------------------------------
-- 5. Matrix-Chain Convenience Combinators
--------------------------------------------------------------------------------

-- | 2-way semiring matrix contraction @(i, j) × (j, k) -> (i, k)@.
contract2 ::
  forall sr i j k a.
  (IxSet i, IxSet j, IxSet k, TensorSemiring sr a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd i k) (Expr a)
contract2 a b = contractWith @sr $ \i k -> sumOver $ \j -> ind2 a i j .* ind2 b j k

-- | 3-way semiring matrix-chain contraction @(i, j) × (j, k) × (k, l) -> (i, l)@.
contract3 ::
  forall sr i j k l a.
  (IxSet i, IxSet j, IxSet k, IxSet l, TensorSemiring sr a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd k l) (Expr a) ->
  Tab (IxProd i l) (Expr a)
contract3 a b c =
  contractWith @sr $ \i l ->
    sumOver $ \j k ->
      ind2 a i j .* ind2 b j k .* ind2 c k l

-- | 4-way semiring matrix-chain contraction @(i, j) × (j, k) × (k, l) × (l, m) -> (i, m)@.
contract4 ::
  forall sr i j k l m a.
  (IxSet i, IxSet j, IxSet k, IxSet l, IxSet m, TensorSemiring sr a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd k l) (Expr a) ->
  Tab (IxProd l m) (Expr a) ->
  Tab (IxProd i m) (Expr a)
contract4 a b c d =
  contractWith @sr $ \i m ->
    sumOver $ \j k l ->
      ind2 a i j .* ind2 b j k .* ind2 c k l .* ind2 d l m
