{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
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

    -- * Symbolic Kronecker Deltas & Levi-Civita Symbols in Contractions
    delta,
    genDelta,
    eps,
    eps2,
    eps3,
    eps4,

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
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Tensor.Algebra
  ( SomeSemiring,
    StandardSR,
    TensorScalar,
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.Compile.SparseIndex
  ( SomeRawIx (..),
    SymContractTerm (..),
    flattenSIx,
    mkIntScaleExpr,
    mkZeroExpr,
    rebuildProdSIx,
    rebuildShapeIx,
    simplifyReduceSparse,
    simplifySymbolicContractTerms,
    splitFlatIx,
  )
import Janus.Tensor.Contract.Hypergraph
import Janus.Tensor.Contract.Plan
import Janus.Tensor.Contract.Recognize
import Janus.Tensor.Foil (DExt, Distinct, ExtEvidence (..), S, Scope, binderExt, dExtTrans, nameOf, withFresh)
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr,
    IxExpr (IxExprConst),
    RawExpr,
    RawIx (..),
    RawNode,
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    TNode (..),
    Tab (..),
    fromNode,
    materialize,
    mkBinOp,
    mkCmp,
    mkContract,
    mkFor,
    mkIf,
    mkIndex,
    mkLeviCivitaPrim,
    mkLit,
    mkOrd,
    mkReduce,
    mkUnOp,
    nodeIsClosed,
    rawNodeShape,
    reifyMonoid,
    sinkExpr,
    sinkIx,
    sinkNode,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxFin,
    IxKind (..),
    IxSet (..),
    SIx (..),
    SomeSIx (..),
    sixFlatDims,
  )
import GHC.TypeLits (SomeSymbol (..), someSymbolVal)
import qualified Data.Text as Text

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
    cbRevDeltas :: ![(Int, Int)],
    cbRevGenDeltas :: ![([Int], [Int])],
    cbRevEpsilons :: ![(Int, [Int])],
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

-- | Symbolic Kronecker delta @delta_{i, j}@ inside an Einstein contraction.
-- Unifies axes @i@ and @j@ algebraically before contraction planning (zero
-- materialization, eliminating contracted dummy indices; works over any
-- 'TensorSemiring'!).
delta :: Axis i -> Axis i -> IxTerm a
delta (Axis ls1) (Axis ls2) = IxTerm $ do
  let pairs = zip ls1 ls2
  modify' (\st -> st {cbRevDeltas = reverse pairs <> cbRevDeltas st})

-- | Generalized antisymmetric Kronecker delta @delta^{a_1 .. a_k}_{b_1 .. b_k}@
-- inside an Einstein contraction (requires a signed ring scalar such as
-- 'Double', 'Float', 'Int64', or 'Int32').
genDelta :: [Axis i] -> [Axis i] -> IxTerm a
genDelta as bs
  | length as /= length bs =
      error ("Janus.Tensor.Contract.genDelta: mismatched axis counts (" <> show (length as) <> " vs " <> show (length bs) <> ")")
  | any (\a -> length (axisLabels a) /= 1) as || any (\b -> length (axisLabels b) /= 1) bs =
      error "Janus.Tensor.Contract.genDelta: expected 1D axes"
  | otherwise = IxTerm $ do
      let lsA = concatMap axisLabels as
          lsB = concatMap axisLabels bs
      modify' (\st -> st {cbRevGenDeltas = (lsA, lsB) : cbRevGenDeltas st})

-- | Arbitrary $d$-dimensional symbolic Levi-Civita symbol @eps_{i_1 .. i_d}@
-- inside an Einstein contraction. Automatically triggers duplicate-index
-- annihilation, the generalized epsilon-delta contraction identity, and exact
-- $d!$ / $q!$ permutation lowering.
eps :: forall d a. (KnownNat d) => [Axis (IxFin d)] -> IxTerm a
eps axs =
  let d = fromIntegral (natVal (Proxy @d)) :: Int
   in if length axs /= d
        then error ("Janus.Tensor.Contract.eps: expected " <> show d <> " axes, got " <> show (length axs))
        else IxTerm $ do
          let ls = concatMap axisLabels axs
          modify' (\st -> st {cbRevEpsilons = (d, ls) : cbRevEpsilons st})

-- | 2D Levi-Civita symbol @eps_{i j}@ inside an Einstein contraction.
eps2 :: Axis (IxFin 2) -> Axis (IxFin 2) -> IxTerm a
eps2 i j = eps @2 [i, j]

-- | 3D Levi-Civita symbol @eps_{i j k}@ inside an Einstein contraction.
eps3 :: Axis (IxFin 3) -> Axis (IxFin 3) -> Axis (IxFin 3) -> IxTerm a
eps3 i j k = eps @3 [i, j, k]

-- | 4D Levi-Civita symbol @eps_{i j k l}@ inside an Einstein contraction.
eps4 :: Axis (IxFin 4) -> Axis (IxFin 4) -> Axis (IxFin 4) -> Axis (IxFin 4) -> IxTerm a
eps4 i j k l = eps @4 [i, j, k, l]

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
  let initSt =
        CBState
          { cbNextId = 0,
            cbVerts = Map.empty,
            cbRevOperands = [],
            cbRevDeltas = [],
            cbRevGenDeltas = [],
            cbRevEpsilons = [],
            cbScope = sc
          }
      (outLabels, finalSt) = runState (evalOutFn fn) initSt
      ops = reverse (cbRevOperands finalSt)
      deltas = reverse (cbRevDeltas finalSt)
      genDeltas = reverse (cbRevGenDeltas finalSt)
      epsilons = reverse (cbRevEpsilons finalSt)
      outSh = six @(OutIx f)
      sr = someSemiring @sr @(OutElem f)
   in if null deltas && null genDeltas && null epsilons
        then emitPlainContract sc sr outSh outLabels (cbVerts finalSt) ops
        else
          let terms = simplifySymbolicContractTerms outLabels (cbVerts finalSt) ops deltas genDeltas epsilons
           in lowerSymbolicContractTerms sc sr outSh terms
  where
    emitPlainContract ::
      forall n i a.
      (Distinct n, TensorScalar a) =>
      Scope n ->
      SomeSemiring a ->
      SIx i ->
      [Int] ->
      Map.Map Int DimSpec ->
      [ContractOperand n a] ->
      RawNode n i a
    emitPlainContract sc sr outSh outLs verts ops =
      let spec =
            ContractSpec
              { csOutShape = outSh,
                csOutLabels = outLs,
                csVertices = verts,
                csOperands = ops
              }
       in if all (\(ContractOperand opN _) -> nodeIsClosed opN) ops
            then mkContract sr spec
            else case tryLowerContractToFor sc sr spec of
              Just lowered -> lowered
              Nothing -> mkContract sr spec

    lowerSymbolicContractTerms ::
      forall n i a.
      (Distinct n, TensorScalar a) =>
      Scope n ->
      SomeSemiring a ->
      SIx i ->
      [SymContractTerm n a] ->
      RawNode n i a
    lowerSymbolicContractTerms sc sr outSh terms =
      case terms of
        [] ->
          case mkZeroExpr @n @a of
            Just z -> withFresh sc $ \b _ -> mkFor outSh b (sinkExpr z)
            Nothing -> error "Janus.Tensor.Contract: annihilated symbolic contraction requires numeric scalar"
        [t] -> lowerOneSymTerm sc sr outSh t
        ts ->
          case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
            (Just Refl, _, _) -> sumSymTerms sc sr outSh ts
            (_, Just Refl, _) -> sumSymTerms sc sr outSh ts
            (_, _, Just Refl) -> sumSymTerms sc sr outSh ts
            _ -> error "Janus.Tensor.Contract: multi-term symbolic contraction requires Float, Double, or Int64"

    sumSymTerms ::
      forall n i a.
      (Distinct n, TensorScalar a, Num a, Show a) =>
      Scope n ->
      SomeSemiring a ->
      SIx i ->
      [SymContractTerm n a] ->
      RawNode n i a
    sumSymTerms sc sr outSh ts =
      let nodes = map (lowerOneSymTerm sc sr outSh) ts
       in withFresh sc $ \b _ ->
            let ix = RIxVar (nameOf b) outSh
                vals = [mkIndex (sinkNode nd) ix | nd <- nodes]
             in mkFor outSh b (foldl1 (mkBinOp BAdd) vals)

    dimSpecToSIx :: DimSpec -> SomeSIx
    dimSpecToSIx (DimStatic k) =
      case someNatVal (fromIntegral (max 0 k)) of
        SomeNat p -> SomeSIx (SIxFin p)
    dimSpecToSIx (DimDyn nm) =
      case someSymbolVal (Text.unpack nm) of
        SomeSymbol p -> SomeSIx (SIxDyn p)

    lowerOneSymTerm ::
      forall n i a.
      (Distinct n, TensorScalar a) =>
      Scope n ->
      SomeSemiring a ->
      SIx i ->
      SymContractTerm n a ->
      RawNode n i a
    lowerOneSymTerm sc sr outSh (SymContractTerm scale outLs verts ops epsList) =
      let hasDupOut = length (nub outLs) /= length outLs
          outSet = IS.fromList outLs
          opVerts = IS.unions [IS.fromList ls | ContractOperand _ ls <- ops]
          epsVerts = IS.unions [IS.fromList ls | (_, ls) <- epsList]
          -- Disconnected contracted vertices (not appearing in ops, eps, or outLs)
          disconnected = [ds | (v, ds) <- Map.toList verts, not (IS.member v outSet), not (IS.member v opVerts), not (IS.member v epsVerts)]
          discFactor =
            foldl'
              ( \acc ds -> case ds of
                  DimStatic k -> acc * k
                  DimDyn _ -> acc
              )
              1
              disconnected
          hasDynDisc = any (\case DimDyn _ -> True; _ -> False) disconnected
          totalScale = scale * discFactor
       in if null epsList && not hasDupOut && not (null ops) && not hasDynDisc
            then
              let activeVerts = Map.filterWithKey (\k _ -> IS.member k outSet || IS.member k opVerts) verts
                  baseNode = emitPlainContract sc sr outSh outLs activeVerts ops
               in if totalScale == 1
                    then baseNode
                    else scaleNode sc outSh totalScale baseNode
            else
              -- General symbolic term (Levi-Civita, output-diagonal, or 0-operand constant):
              -- Build NFor outSh with optional inner EReduce (+) over dummy vertices,
              -- then immediately simplify the EReduce via SparseIndex!
              case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
                (Just Refl, _, _) -> lowerSymTermViaFor sc outSh scale outLs verts ops epsList
                (_, Just Refl, _) -> lowerSymTermViaFor sc outSh scale outLs verts ops epsList
                (_, _, Just Refl) -> lowerSymTermViaFor sc outSh scale outLs verts ops epsList
                _ ->
                  if null epsList && not hasDupOut && null ops && not hasDynDisc
                    then
                      case mkIntScaleExpr @n @a totalScale of
                        Just _ ->
                          withFresh sc $ \b _ ->
                            case mkIntScaleExpr @_ @a totalScale of
                              Just cE -> mkFor outSh b cE
                              Nothing -> error "Janus.Tensor.Contract: unreachable"
                        Nothing -> error "Janus.Tensor.Contract: unsupported scalar for empty symbolic contraction"
                    else error "Janus.Tensor.Contract: Levi-Civita / diagonal-output contraction requires Float, Double, or Int64"

    scaleNode ::
      forall n i a.
      (Distinct n, TensorScalar a) =>
      Scope n ->
      SIx i ->
      Int ->
      RawNode n i a ->
      RawNode n i a
    scaleNode sc outSh s nd =
      case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
        (Just Refl, _, _) -> scaleNum sc outSh s nd
        (_, Just Refl, _) -> scaleNum sc outSh s nd
        (_, _, Just Refl) -> scaleNum sc outSh s nd
        _ -> nd
      where
        scaleNum :: forall a0. (TensorScalar a0, Num a0, Show a0) => Scope n -> SIx i -> Int -> RawNode n i a0 -> RawNode n i a0
        scaleNum sc0 sh0 scInt n0 =
          withFresh sc0 $ \b _ ->
            let v = mkIndex (sinkNode n0) (RIxVar (nameOf b) sh0)
             in mkFor sh0 b $
                  if scInt == -1
                    then mkUnOp UNeg v
                    else mkBinOp BMul (mkLit (fromIntegral scInt)) v

    lowerSymTermViaFor ::
      forall n i a.
      (Distinct n, TensorScalar a, Num a, Show a) =>
      Scope n ->
      SIx i ->
      Int ->
      [Int] ->
      Map.Map Int DimSpec ->
      [ContractOperand n a] ->
      [(Int, [Int])] ->
      RawNode n i a
    lowerSymTermViaFor sc outSh scale outLs verts ops epsList =
      let outSet = IS.fromList outLs
          dummyIds = [v | (v, _) <- Map.toAscList verts, not (IS.member v outSet)]
          dummyShapes = [dimSpecToSIx (verts Map.! v) | v <- dummyIds]
       in withFresh sc $ \bOut scOut ->
            let outLeaves = splitFlatIx outSh (RIxVar (nameOf bOut) outSh)
                -- Pair each unique out label with its first leaf position, and record
                -- equality constraints for any repeated output label positions.
                (outMap, dupEqs) =
                  foldl'
                    ( \(mp, eqs) (lbl, leaf) ->
                        case IM.lookup lbl mp of
                          Nothing -> (IM.insert lbl leaf mp, eqs)
                          Just prevLeaf ->
                            let c = case (prevLeaf, leaf) of
                                  (SomeRawIx p1, SomeRawIx p2) -> mkCmp CEq (mkOrd p1) (mkOrd p2)
                             in (mp, c : eqs)
                    )
                    (IM.empty, [])
                    (zip outLs outLeaves)
                buildBody ::
                  forall m.
                  (Distinct m, DExt n m) =>
                  IM.IntMap (SomeRawIx m) ->
                  RawExpr m a
                buildBody lblMap =
                  let opExprs =
                        [ let opSh = rawNodeShape opN
                              opLeaves = [lblMap IM.! l | l <- ls]
                              opIx = case rebuildShapeIx opSh opLeaves of
                                Just r -> r
                                Nothing ->
                                  -- Fallback via ord conversion if static/tagged leaf shapes differ
                                  case rebuildShapeIx opSh (zipWith coerceLeaf (flattenSIx opSh) opLeaves) of
                                    Just r -> r
                                    Nothing -> error "Janus.Tensor.Contract.lowerSymTermViaFor: operand shape mismatch"
                           in mkIndex (sinkNode opN) opIx
                          | ContractOperand opN ls <- ops
                        ]
                      epsExprs =
                        [ let argOrds = [case lblMap IM.! l of SomeRawIx r -> mkOrd r | l <- ls]
                           in mkLeviCivitaPrim d argOrds
                          | (d, ls) <- epsList
                        ]
                      scaleExpr =
                        if scale == 1
                          then []
                          else [mkLit (fromIntegral scale)]
                      allFactors = scaleExpr <> epsExprs <> opExprs
                   in case allFactors of
                        [] -> mkLit 1
                        [x] -> x
                        (x : xs) -> foldl' (mkBinOp BMul) x xs

                coerceLeaf :: forall m. SomeSIx -> SomeRawIx m -> SomeRawIx m
                coerceLeaf (SomeSIx targetS) (SomeRawIx r) = SomeRawIx (RIxFromOrd targetS (mkOrd r))

                rawVal =
                  case dummyIds of
                    [] -> buildBody outMap
                    _ ->
                      case rebuildProdSIx dummyShapes of
                        SomeSIx dSh ->
                          let redExpr =
                                withFresh scOut $ \bD _ ->
                                  let dLeaves = splitFlatIx dSh (RIxVar (nameOf bD) dSh)
                                      dMap = IM.fromList (zip dummyIds dLeaves)
                                      outMapSunk = IM.map (\(SomeRawIx r) -> SomeRawIx (sinkIx r)) outMap
                                      fullMap = IM.union outMapSunk dMap
                                      mon = reifyMonoid @(Sum (Expr a))
                                      bodyD = case dExtTrans (binderExt bOut) (binderExt bD) of Ext -> buildBody fullMap
                                   in case simplifyReduceSparse scOut mon dSh bD bodyD of
                                        Just simp -> simp
                                        Nothing -> mkReduce mon dSh bD bodyD
                           in redExpr
                finalBody =
                  if null dupEqs
                    then rawVal
                    else mkIf (foldr1 (mkBinOp BAnd) (reverse dupEqs)) rawVal (mkLit 0)
             in mkFor outSh bOut finalBody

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
