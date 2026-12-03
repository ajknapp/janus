{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Ergonomic, strictly typed Einstein tensor contraction DSL for
-- @Janus.Tensor@ (zero string sugar, full bidirectional type inference).
--
-- Contraction axes are bound via ordinary Haskell lambdas and indexed with
-- tuples matching 'ScalarTab', 'VectorTab', 'MatrixTab', and
-- 'Tensor3Tab'..'Tensor9Tab':
--
-- @
-- -- 3D Tucker reconstruction (StandardSR default):
-- tucker core u v w =
--   contract $ \\i j k a b c ->
--     [core \@: (i, j, k), u \@: (a, i), v \@: (b, j), w \@: (c, k)] ==> (a, b, c)
--
-- -- Polymorphic semiring scalar contraction (omitting ==> defaults to IxUnit):
-- factorGraphZ \@sr u0 u1 psi01 =
--   contractScalarWith \@sr $ \\x0 x1 ->
--     [u0 \@: x0, u1 \@: x1, psi01 \@: (x0, x1)]
-- @
--
-- Also re-exports the contraction hypergraph model, exact DP \/ heuristic
-- planners, and automatic IR contraction recognition pass.
module Janus.Tensor.Contract
  ( -- * Re-exported Submodules
    module Janus.Tensor.Contract.Hypergraph,
    module Janus.Tensor.Contract.Plan,
    module Janus.Tensor.Contract.Recognize,

    -- * Typed Contraction Axes & Tuple Indexing
    Axis (..),
    TaggedAxis (..),
    tagAxis,
    ToAxis (..),

    -- * Operand Factors & Output Specification
    Factors (..),
    ToFactors (..),
    (@:),
    ContractBody (..),
    (==>),

    -- * Lambda-Bound Einstein Contractions
    ContractFn (..),
    contract,
    contractWith,
    contractScalar,
    contractScalarWith,
    contractNodeWith,

    -- * Matrix-Chain Convenience Combinators
    contract2,
    contract3,
    contract4,

    -- * Dynamic-Arity Monadic Escape Hatch
    ContractBuilder,
    freshAxis,
    addFactors,
    buildContract,
    buildContractWith,
    buildContractNodeWith,
  )
where

import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import GHC.TypeLits (KnownSymbol, Symbol)
import Janus.Tensor.Algebra
  ( StandardSR,
    TensorScalar,
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.Contract.Hypergraph
import Janus.Tensor.Contract.Plan
import Janus.Tensor.Contract.Recognize
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr,
    IxExpr (RIxConst),
    TNode (..),
    Tab (..),
    fromNode,
    materialize,
    mkContract,
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxKind (..),
    IxSet (..),
    SIx (SIxUnit),
    sixFlatDims,
  )

--------------------------------------------------------------------------------
-- 1. Typed Contraction Axes & Tuple Indexing
--------------------------------------------------------------------------------

-- | Typed handle to a contraction axis (or composite axis) of shape @i@.
newtype Axis (i :: IxKind) = Axis
  { axisLabels :: [Int]
  }
  deriving stock (Eq, Ord, Show)

-- | Wrap an axis expression with a phantom 'IxTagged' label @s@.
newtype TaggedAxis (s :: Symbol) ax = TaggedAxis ax

-- | Tag a contraction axis expression with a type-level symbol @s@ so it can
-- match an 'IxTagged' tensor dimension.
tagAxis :: forall s ax. ax -> TaggedAxis s ax
tagAxis = TaggedAxis

-- | Class of axis expressions convertible to a flat list of hypergraph vertex
-- labels matching a tensor's 'IxKind'.
--
-- Supports @()@ ('IxUnit'), single 'Axis', 'TaggedAxis', and right-nested
-- tuples up to 9 elements (matching 'MatrixTab' through 'Tensor9Tab' and
-- 'DimsToIx'); 2-tuples are recursive so arbitrary nesting and rank > 9 work
-- out of the box.
class ToAxis ax where
  type AxisIx ax :: IxKind
  toAxisLabels :: ax -> [Int]

instance ToAxis () where
  type AxisIx () = IxUnit
  toAxisLabels () = []

instance ToAxis (Axis i) where
  type AxisIx (Axis i) = i
  toAxisLabels = axisLabels

instance (KnownSymbol s, ToAxis ax) => ToAxis (TaggedAxis s ax) where
  type AxisIx (TaggedAxis s ax) = IxTagged s (AxisIx ax)
  toAxisLabels (TaggedAxis ax) = toAxisLabels ax

instance (ToAxis a, ToAxis b) => ToAxis (a, b) where
  type AxisIx (a, b) = IxProd (AxisIx a) (AxisIx b)
  toAxisLabels (a, b) = toAxisLabels a <> toAxisLabels b

instance (ToAxis a, ToAxis b, ToAxis c) => ToAxis (a, b, c) where
  type AxisIx (a, b, c) = IxProd (AxisIx a) (IxProd (AxisIx b) (AxisIx c))
  toAxisLabels (a, b, c) = toAxisLabels a <> toAxisLabels b <> toAxisLabels c

instance (ToAxis a, ToAxis b, ToAxis c, ToAxis d) => ToAxis (a, b, c, d) where
  type
    AxisIx (a, b, c, d) =
      IxProd (AxisIx a) (IxProd (AxisIx b) (IxProd (AxisIx c) (AxisIx d)))
  toAxisLabels (a, b, c, d) =
    toAxisLabels a <> toAxisLabels b <> toAxisLabels c <> toAxisLabels d

instance (ToAxis a, ToAxis b, ToAxis c, ToAxis d, ToAxis e) => ToAxis (a, b, c, d, e) where
  type
    AxisIx (a, b, c, d, e) =
      IxProd (AxisIx a) (IxProd (AxisIx b) (IxProd (AxisIx c) (IxProd (AxisIx d) (AxisIx e))))
  toAxisLabels (a, b, c, d, e) =
    toAxisLabels a
      <> toAxisLabels b
      <> toAxisLabels c
      <> toAxisLabels d
      <> toAxisLabels e

instance (ToAxis a, ToAxis b, ToAxis c, ToAxis d, ToAxis e, ToAxis f) => ToAxis (a, b, c, d, e, f) where
  type
    AxisIx (a, b, c, d, e, f) =
      IxProd (AxisIx a) (IxProd (AxisIx b) (IxProd (AxisIx c) (IxProd (AxisIx d) (IxProd (AxisIx e) (AxisIx f)))))
  toAxisLabels (a, b, c, d, e, f) =
    toAxisLabels a
      <> toAxisLabels b
      <> toAxisLabels c
      <> toAxisLabels d
      <> toAxisLabels e
      <> toAxisLabels f

instance (ToAxis a, ToAxis b, ToAxis c, ToAxis d, ToAxis e, ToAxis f, ToAxis g) => ToAxis (a, b, c, d, e, f, g) where
  type
    AxisIx (a, b, c, d, e, f, g) =
      IxProd
        (AxisIx a)
        (IxProd (AxisIx b) (IxProd (AxisIx c) (IxProd (AxisIx d) (IxProd (AxisIx e) (IxProd (AxisIx f) (AxisIx g))))))
  toAxisLabels (a, b, c, d, e, f, g) =
    toAxisLabels a
      <> toAxisLabels b
      <> toAxisLabels c
      <> toAxisLabels d
      <> toAxisLabels e
      <> toAxisLabels f
      <> toAxisLabels g

instance
  (ToAxis a, ToAxis b, ToAxis c, ToAxis d, ToAxis e, ToAxis f, ToAxis g, ToAxis h) =>
  ToAxis (a, b, c, d, e, f, g, h)
  where
  type
    AxisIx (a, b, c, d, e, f, g, h) =
      IxProd
        (AxisIx a)
        ( IxProd
            (AxisIx b)
            (IxProd (AxisIx c) (IxProd (AxisIx d) (IxProd (AxisIx e) (IxProd (AxisIx f) (IxProd (AxisIx g) (AxisIx h))))))
        )
  toAxisLabels (a, b, c, d, e, f, g, h) =
    toAxisLabels a
      <> toAxisLabels b
      <> toAxisLabels c
      <> toAxisLabels d
      <> toAxisLabels e
      <> toAxisLabels f
      <> toAxisLabels g
      <> toAxisLabels h

instance
  (ToAxis a, ToAxis b, ToAxis c, ToAxis d, ToAxis e, ToAxis f, ToAxis g, ToAxis h, ToAxis k) =>
  ToAxis (a, b, c, d, e, f, g, h, k)
  where
  type
    AxisIx (a, b, c, d, e, f, g, h, k) =
      IxProd
        (AxisIx a)
        ( IxProd
            (AxisIx b)
            ( IxProd
                (AxisIx c)
                (IxProd (AxisIx d) (IxProd (AxisIx e) (IxProd (AxisIx f) (IxProd (AxisIx g) (IxProd (AxisIx h) (AxisIx k))))))
            )
        )
  toAxisLabels (a, b, c, d, e, f, g, h, k) =
    toAxisLabels a
      <> toAxisLabels b
      <> toAxisLabels c
      <> toAxisLabels d
      <> toAxisLabels e
      <> toAxisLabels f
      <> toAxisLabels g
      <> toAxisLabels h
      <> toAxisLabels k

--------------------------------------------------------------------------------
-- 2. Operand Factors & Output Specification
--------------------------------------------------------------------------------

-- | One or more indexed tensor operands in an Einstein contraction hypergraph.
-- Composes via 'Semigroup' ('<>') or plain Haskell lists via 'ToFactors'.
newtype Factors (a :: K.Type) = Factors
  { unFactors :: Int -> [ContractOperand a]
  }

instance Semigroup (Factors a) where
  Factors f <> Factors g = Factors (\lvl -> f lvl <> g lvl)

instance Monoid (Factors a) where
  mempty = Factors (const [])

-- | Class allowing both @Factors a@ (including single operands and @<>@
-- products) and @[Factors a]@ lists to be passed directly to '(==>)',
-- 'contract', 'contractWith', and 'addFactors'.
class ToFactors fs where
  type FactorsElem fs :: K.Type
  toFactors :: fs -> Factors (FactorsElem fs)

instance ToFactors (Factors a) where
  type FactorsElem (Factors a) = a
  toFactors = id

instance ToFactors [Factors a] where
  type FactorsElem [Factors a] = a
  toFactors = mconcat

infixl 9 @:

-- | Index a tensor operand with typed contraction axes, e.g. @a \@: (i, k)@.
(@:) ::
  (TensorScalar a, ToAxis ax, AxisIx ax ~ i) =>
  Tab i (Expr a) ->
  ax ->
  Factors a
tab @: ax =
  let ls = toAxisLabels ax
   in Factors $ \lvl -> [ContractOperand (unTNode (materialize tab) lvl) ls]

-- | Completed contraction body pairing operand factors with output axis labels.
data ContractBody (i :: IxKind) (a :: K.Type) = ContractBody
  { cbOutLabels :: ![Int],
    cbFactors :: !(Factors a)
  }

infix 1 ==>

-- | Specify the output axes of a contraction in Einstein left-to-right order,
-- e.g. @[a \@: (i, k), b \@: (k, j)] ==> (i, j)@.
(==>) ::
  (ToFactors fs, ToAxis out) =>
  fs ->
  out ->
  ContractBody (AxisIx out) (FactorsElem fs)
fs ==> out = ContractBody (toAxisLabels out) (toFactors fs)

--------------------------------------------------------------------------------
-- 3. Lambda-Bound Einstein Contractions (`ContractFn`)
--------------------------------------------------------------------------------

data CBState a = CBState
  { cbNextId :: !Int,
    cbVerts :: !(Map.Map Int DimSpec),
    cbRevOperands :: ![ContractOperand a],
    cbLevel :: !Int
  }

allocAxis :: forall i a. (IxSet i) => State (CBState a) (Axis i)
allocAxis = do
  let dims = sixFlatDims (six @i)
  start <- gets cbNextId
  let ids = [start .. start + length dims - 1]
      newVerts = Map.fromList (zip ids dims)
  modify' (\st -> st {cbNextId = start + length dims, cbVerts = Map.union newVerts (cbVerts st)})
  pure (Axis ids)

appendFactors :: Factors a -> State (CBState a) ()
appendFactors (Factors mkOps) = do
  lvl <- gets cbLevel
  let ops = mkOps lvl
  modify' (\st -> st {cbRevOperands = reverse ops <> cbRevOperands st})

-- | Curried contraction-specification functions taking any number of
-- lambda-bound 'Axis' arguments and returning either a 'ContractBody'
-- (via '(==>)') or scalar 'Factors' \/ @['Factors' a]@ (defaulting output
-- shape to 'IxUnit').
class ContractFn (f :: K.Type) where
  type ContractOut f :: IxKind
  type ContractElem f :: K.Type
  evalContractFn :: f -> State (CBState (ContractElem f)) [Int]

instance (arg ~ Axis j, IxSet j, ContractFn r) => ContractFn (arg -> r) where
  type ContractOut (arg -> r) = ContractOut r
  type ContractElem (arg -> r) = ContractElem r
  evalContractFn f = allocAxis @j >>= evalContractFn . f

instance ContractFn (ContractBody i a) where
  type ContractOut (ContractBody i a) = i
  type ContractElem (ContractBody i a) = a
  evalContractFn (ContractBody outLs fs) = appendFactors fs >> pure outLs

instance ContractFn (Factors a) where
  type ContractOut (Factors a) = IxUnit
  type ContractElem (Factors a) = a
  evalContractFn fs = appendFactors fs >> pure []

instance ContractFn [Factors a] where
  type ContractOut [Factors a] = IxUnit
  type ContractElem [Factors a] = a
  evalContractFn fs = evalContractFn (mconcat fs)

-- | Build an unplanned N-ary 'NContract' IR node over any open-world
-- 'TensorSemiring' @sr@.
contractNodeWith ::
  forall sr f.
  (ContractFn f, IxSet (ContractOut f), TensorSemiring sr (ContractElem f)) =>
  f ->
  TNode (ContractOut f) (ContractElem f)
contractNodeWith fn = TNode $ \lvl ->
  let initSt = CBState {cbNextId = 0, cbVerts = Map.empty, cbRevOperands = [], cbLevel = lvl}
      (outLabels, finalSt) = runState (evalContractFn fn) initSt
      spec =
        ContractSpec
          { csOutShape = six @(ContractOut f),
            csOutLabels = outLabels,
            csVertices = cbVerts finalSt,
            csOperands = reverse (cbRevOperands finalSt)
          }
   in mkContract (someSemiring @sr @(ContractElem f)) spec

-- | Build an N-ary Einstein tensor contraction over any open-world
-- 'TensorSemiring' @sr@ via visible type application (e.g. @contractWith \@LogSR@).
contractWith ::
  forall sr f.
  (ContractFn f, IxSet (ContractOut f), TensorSemiring sr (ContractElem f)) =>
  f ->
  Tab (ContractOut f) (Expr (ContractElem f))
contractWith = fromNode . contractNodeWith @sr

-- | Build an N-ary Einstein tensor contraction over 'StandardSR' @(+, *)@.
contract ::
  forall f.
  (ContractFn f, IxSet (ContractOut f), TensorSemiring StandardSR (ContractElem f)) =>
  f ->
  Tab (ContractOut f) (Expr (ContractElem f))
contract = contractWith @StandardSR

-- | Build a scalar-valued N-ary Einstein contraction returning @Expr a@
-- directly over any open-world 'TensorSemiring' @sr@.
contractScalarWith ::
  forall sr f.
  (ContractFn f, ContractOut f ~ IxUnit, TensorSemiring sr (ContractElem f)) =>
  f ->
  Expr (ContractElem f)
contractScalarWith fn = tabIndex (contractWith @sr fn) (RIxConst 0 SIxUnit)

-- | Build a scalar-valued N-ary Einstein contraction returning @Expr a@
-- directly over 'StandardSR' @(+, *)@.
contractScalar ::
  forall f.
  (ContractFn f, ContractOut f ~ IxUnit, TensorSemiring StandardSR (ContractElem f)) =>
  f ->
  Expr (ContractElem f)
contractScalar = contractScalarWith @StandardSR

--------------------------------------------------------------------------------
-- 4. Matrix-Chain Convenience Combinators
--------------------------------------------------------------------------------

-- | 2-way semiring matrix contraction @(i, j) × (j, k) -> (i, k)@.
contract2 ::
  forall sr i j k a.
  (IxSet i, IxSet j, IxSet k, TensorSemiring sr a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd i k) (Expr a)
contract2 a b = contractWith @sr $ \i j k -> [a @: (i, j), b @: (j, k)] ==> (i, k)

-- | 3-way semiring matrix-chain contraction @(i, j) × (j, k) × (k, l) -> (i, l)@.
contract3 ::
  forall sr i j k l a.
  (IxSet i, IxSet j, IxSet k, IxSet l, TensorSemiring sr a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd k l) (Expr a) ->
  Tab (IxProd i l) (Expr a)
contract3 a b c =
  contractWith @sr $ \i j k l ->
    [a @: (i, j), b @: (j, k), c @: (k, l)] ==> (i, l)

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
  contractWith @sr $ \i j k l m ->
    [a @: (i, j), b @: (j, k), c @: (k, l), d @: (l, m)] ==> (i, m)

--------------------------------------------------------------------------------
-- 5. Dynamic-Arity Monadic Escape Hatch (`ContractBuilder`)
--------------------------------------------------------------------------------

-- | Monadic contraction builder for hypergraphs whose number of axes is only
-- known at runtime (e.g. contracting an arbitrary-length list of tensors via
-- 'Control.Monad.replicateM' and 'freshAxis').
newtype ContractBuilder (a :: K.Type) r = ContractBuilder {unCB :: State (CBState a) r}
  deriving newtype (Functor, Applicative, Monad)

-- | Allocate a fresh typed contraction axis inside 'ContractBuilder'.
freshAxis :: forall i a. (IxSet i) => ContractBuilder a (Axis i)
freshAxis = ContractBuilder (allocAxis @i)

-- | Add one or more indexed tensor factors inside 'ContractBuilder'.
addFactors :: (ToFactors fs) => fs -> ContractBuilder (FactorsElem fs) ()
addFactors = ContractBuilder . appendFactors . toFactors

-- | Lower a 'ContractBuilder' action returning any 'ToAxis' output into a
-- 'TNode' over any open-world 'TensorSemiring' @sr@.
buildContractNodeWith ::
  forall sr out a.
  (ToAxis out, IxSet (AxisIx out), TensorSemiring sr a) =>
  ContractBuilder a out ->
  TNode (AxisIx out) a
buildContractNodeWith builder = TNode $ \lvl ->
  let initSt = CBState {cbNextId = 0, cbVerts = Map.empty, cbRevOperands = [], cbLevel = lvl}
      (outAxes, finalSt) = runState (unCB builder) initSt
      spec =
        ContractSpec
          { csOutShape = six @(AxisIx out),
            csOutLabels = toAxisLabels outAxes,
            csVertices = cbVerts finalSt,
            csOperands = reverse (cbRevOperands finalSt)
          }
   in mkContract (someSemiring @sr @a) spec

-- | Build an N-ary contraction from a 'ContractBuilder' over any open-world
-- 'TensorSemiring' @sr@.
buildContractWith ::
  forall sr out a.
  (ToAxis out, IxSet (AxisIx out), TensorSemiring sr a) =>
  ContractBuilder a out ->
  Tab (AxisIx out) (Expr a)
buildContractWith = fromNode . buildContractNodeWith @sr

-- | Build an N-ary contraction from a 'ContractBuilder' over 'StandardSR'.
buildContract ::
  forall out a.
  (ToAxis out, IxSet (AxisIx out), TensorSemiring StandardSR a) =>
  ContractBuilder a out ->
  Tab (AxisIx out) (Expr a)
buildContract = buildContractWith @StandardSR
