{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Higher-Kinded Data (HKD) and structured compound-argument support for
-- @Janus.Tensor.AD@, inspired by Edward Kmett's @ad@ library but built on
-- poly-kinded 'Data.HKD.FTraversable' from the @hkd@ package so records can
-- combine arbitrarily shaped tensors ('MatrixTab', 'VectorTab', 'Tensor3Tab',
-- dynamic 'Tab's), scalars ('Expr'), and mixed real\/complex scalar types.
--
-- * 'ADVal' wraps differentiable Tensor DSL leaves ('ADTab' for @Tab i (Expr s)@
--   and 'ADExpr' for scalar @Expr s@) inside standard @(Type -> Type) -> Type@
--   HKD parameter\/output records.
-- * 'ADArg' generalizes staged AD combinators ('grad', 'valueAndGrad', 'jvp',
--   'vjp', 'hvp', 'vhp', 'hvpRevOverRev', 'hessianDiag', 'forwardLaplacian',
--   'laplacian', 'inverseJVP', 'inverseVJP', 'ihvp', 'newtonStep', 'ihvpCG')
--   across @Tab i (Expr a)@, @Expr a@, @FTraversable t => t ADVal@, tuples,
--   'V2'\/'V3'\/'V4', lists, and 'Maybe' with zero overlap and 100% backward
--   compatibility.
-- * 'JacBlock'\/'JacRow', 'DOFGrad', and 'HostVal' provide strongly-typed
--   higher-kinded containers for structured block Jacobians\/Hessians,
--   Forward-Laplacian\/DOF directional gradients, and multi-output host runners.
module Janus.Tensor.AD.HKD
  ( -- * Differentiable HKD Leaf Wrapper (`ADVal`)
    ADVal (..),
    unAD,
    ADLeaf (..),
    toIdentity,

    -- * Structured AD Argument / Output Class (`ADArg`)
    SomeTNodeAny (..),
    ADArg (..),
    adMapTabs,
    adLeafCount,
    adToNodes,
    adToTNodes,
    adToSomeRawNodes,
    adMkSymbolic,
    adMkSymbolicT,
    adExtractGrads,
    adRebuildFromNodes,
    adRebuildFromTNodes,
    adZipNodesChecked,
    zipWithChecked,
    freshADName,

    -- * Structured Derivative, DOF, and Host Containers
    JacBlock (..),
    JacRow (..),
    DOFGrad (..),
    HostVal (..),
    hostVal,

    -- * Polymorphic Algebraic, Optimizer & Flat-Packing Helpers
    adZeroLike,
    adOnesLike,
    adNegate,
    adAdd,
    adSub,
    adMul,
    adScaleDouble,
    adScaleScalar,
    adQuadrance,
    adNorm,
    adDotDouble,
    adDotScalar,
    adAdamUpdate,
    adFlatSize,
    adPackTab,
    adUnpackTab,
    adPackVec,
    adUnpackVec,

    -- * Re-exported `Data.HKD` Combinators for Defining Parameter Records
    FFunctor (..),
    FFoldable (..),
    FTraversable (..),
    FZip (..),
    FRepeat (..),
    Element (..),
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    gfrepeat,
  )
where

import Control.Monad.State.Strict (State, evalState, get, put, runState)
import Data.Complex (Complex)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.HKD
  ( Element (..),
    FFoldable (..),
    FFunctor (..),
    FRepeat (..),
    FTraversable (..),
    FZip (..),
    ffmapDefault,
    ffoldMapDefault,
    gfrepeat,
    gftraverse,
    gfzipWith,
  )
import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import GHC.TypeNats (KnownNat)
import Janus.Tensor.AD.Types
  ( SomeRawNodeAny (..),
    rawNodeToTab,
    zeroRawNode,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( IxExpr (IxOrd, IxUnit),
    castT,
    conjT,
    forIx,
    inputTab,
    ixOrd,
    lit,
    magSqT,
    mkComplexT,
    realPartT,
    select,
    sumIx,
    (!),
    (.&&),
    (.<),
    (.>=),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (Expr, RawNode, SomeRawNode (..), TNode, Tab, VectorTab, buildNode, fromNode, materialize)
import Janus.Tensor.Index (IxFin, IxKind (..), IxSet (..), SIx, eqSIx, sixStaticSize)
import Linear.V2 (V2)
import Linear.V3 (V3)
import Linear.V4 (V4)

--------------------------------------------------------------------------------
-- 1. Differentiable HKD Leaf Wrapper (`ADVal`)
--------------------------------------------------------------------------------

-- | Differentiable Tensor DSL leaf wrapper for standard @(Type -> Type) -> Type@
-- HKD records. Carries full 'IxSet' and differentiable scalar witnesses so
-- 'FTraversable' traversals handle arbitrarily heterogeneous shapes and
-- real\/complex scalar types in a single parameter record.
data ADVal (a :: K.Type) where
  ADTab ::
    (IxSet i, TensorScalar s, Floating s, Show s) =>
    !(Tab i (Expr s)) ->
    ADVal (Tab i (Expr s))
  ADExpr ::
    (TensorScalar s, Floating s, Show s) =>
    !(Expr s) ->
    ADVal (Expr s)

-- | Extract the underlying 'Tab' or 'Expr' from an 'ADVal' leaf.
unAD :: ADVal a -> a
unAD (ADTab t) = t
unAD (ADExpr e) = e

-- | Convenience class for constructing 'ADVal' leaves uniformly via 'adVal'.
class ADLeaf (a :: K.Type) where
  adVal :: a -> ADVal a

instance (IxSet i, TensorScalar s, Floating s, Show s) => ADLeaf (Tab i (Expr s)) where
  adVal = ADTab

instance (TensorScalar s, Floating s, Show s) => ADLeaf (Expr s) where
  adVal = ADExpr

-- | Strip 'ADVal' wrappers from an HKD record into plain 'Identity' fields.
toIdentity :: (FFunctor t) => t ADVal -> t Identity
toIdentity = ffmap (Identity . unAD)

--------------------------------------------------------------------------------
-- 2. Structured AD Argument / Output Class (`ADArg`)
--------------------------------------------------------------------------------

-- | Class of structured Tensor DSL values (tensors, scalars, 'FTraversable'
-- HKD records over 'ADVal', tuples, 'V2'\/'V3'\/'V4', lists, 'Maybe') that can
-- serve as inputs or outputs of staged automatic differentiation.
--
-- Notice that the @FTraversable t => ADArg (t ADVal)@ instance has disjoint
-- kind structure from @Tab i (Expr a)@, @Expr a@, tuples, and vectors, so GHC
-- resolves all instances without overlap.
class ADArg (x :: K.Type) where
  -- | Structure-preserving applicative traversal over every differentiable
  -- tensor leaf in @x@ (scalar 'Expr' leaves are viewed canonically as 0-D
  -- 'IxUnit' tables).
  adTraverseTabs ::
    forall m.
    (Applicative m) =>
    (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> m (Tab i (Expr s))) ->
    x ->
    m x

instance (IxSet i, TensorScalar a, Floating a, Show a) => ADArg (Tab i (Expr a)) where
  adTraverseTabs f = f

instance (TensorScalar a, Floating a, Show a) => ADArg (Expr a) where
  adTraverseTabs f e = (! IxUnit) <$> f (forIx @IxUnit (const e))

instance (FTraversable t) => ADArg (t ADVal) where
  adTraverseTabs ::
    forall m.
    (Applicative m) =>
    (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> m (Tab i (Expr s))) ->
    t ADVal ->
    m (t ADVal)
  adTraverseTabs f = ftraverse go
    where
      go :: ADVal a -> m (ADVal a)
      go (ADTab t) = ADTab <$> f t
      go (ADExpr e) = ADExpr . (! IxUnit) <$> f (forIx @IxUnit (const e))

instance ADArg () where
  adTraverseTabs _ () = pure ()

instance (ADArg a, ADArg b) => ADArg (a, b) where
  adTraverseTabs f (a, b) = (,) <$> adTraverseTabs f a <*> adTraverseTabs f b

instance (ADArg a, ADArg b, ADArg c) => ADArg (a, b, c) where
  adTraverseTabs f (a, b, c) =
    (,,) <$> adTraverseTabs f a <*> adTraverseTabs f b <*> adTraverseTabs f c

instance (ADArg a, ADArg b, ADArg c, ADArg d) => ADArg (a, b, c, d) where
  adTraverseTabs f (a, b, c, d) =
    (,,,)
      <$> adTraverseTabs f a
      <*> adTraverseTabs f b
      <*> adTraverseTabs f c
      <*> adTraverseTabs f d

instance (ADArg a, ADArg b, ADArg c, ADArg d, ADArg e) => ADArg (a, b, c, d, e) where
  adTraverseTabs f (a, b, c, d, e) =
    (,,,,)
      <$> adTraverseTabs f a
      <*> adTraverseTabs f b
      <*> adTraverseTabs f c
      <*> adTraverseTabs f d
      <*> adTraverseTabs f e

instance (ADArg a) => ADArg (V2 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (V3 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (V4 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg [a] where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (Maybe a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

--------------------------------------------------------------------------------
-- 3. IR Traversal & Reconstruction Primitives
--------------------------------------------------------------------------------

-- | Pure structure-preserving map over every tensor leaf in an 'ADArg'.
adMapTabs ::
  (ADArg x) =>
  (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> Tab i (Expr s)) ->
  x ->
  x
adMapTabs f = runIdentity . adTraverseTabs (Identity . f)

-- | Count the number of tensor\/scalar leaves in an 'ADArg'.
adLeafCount :: (ADArg x) => x -> Int
adLeafCount = length . adToNodes

-- | Existential wrapper around a scope-polymorphic 'TNode' (preserving
-- enclosing Foil scopes such as 'TensorST' 'TRef's or outer 'forIx' indices
-- when 'grad'\/'vjp'\/'jvp' is invoked on open expressions).
data SomeTNodeAny where
  SomeTNodeAny :: (TensorScalar b) => !(SIx i) -> !(TNode i b) -> SomeTNodeAny

-- | Collect every leaf in an 'ADArg' as an existential 'SomeRawNodeAny' in
-- canonical traversal order.
adToNodes :: (ADArg x) => x -> [SomeRawNodeAny]
adToNodes x =
  appEndo
    ( getConst $
        adTraverseTabs
          ( \t ->
              let n = buildNode (materialize t)
               in Const (Endo (SomeRawNodeAny (six) n :))
          )
          x
    )
    []

-- | Scope-polymorphic counterpart of 'adToNodes' that preserves enclosing
-- binders (e.g. 'TensorST' 'TRef's) without prematurely evaluating at 'emptyScope'.
adToTNodes :: (ADArg x) => x -> [SomeTNodeAny]
adToTNodes x =
  appEndo
    ( getConst $
        adTraverseTabs
          (\t -> Const (Endo (SomeTNodeAny six (materialize t) :)))
          x
    )
    []

-- | Collect every leaf in an 'ADArg' as a 'SomeRawNode' list (for multi-output
-- compilation runners like 'evalMultiTensorC' \/ 'evalMultiTensorCUDA').
adToSomeRawNodes :: (ADArg x) => x -> [SomeRawNode]
adToSomeRawNodes = map (\(SomeRawNodeAny _ n) -> SomeRawNode n) . adToNodes

-- | Generate a fresh symbolic input name not present in @used@.
freshADName :: Text.Text -> [Text.Text] -> Text.Text
freshADName prefix used = go (0 :: Int)
  where
    go k =
      let cand = prefix <> "_" <> Text.pack (show k)
       in if cand `elem` used then go (k + 1) else cand

-- | Replace every leaf in @x@ with a fresh symbolic 'inputTab', returning the
-- symbolic structure alongside the @(name, primalNode)@ association list in
-- canonical traversal order.
adMkSymbolic ::
  (ADArg x) =>
  Text.Text ->
  [Text.Text] ->
  x ->
  (x, [(Text.Text, SomeRawNodeAny)])
adMkSymbolic prefix used0 x =
  let (symX, (_, revPairs)) = runState (adTraverseTabs step x) (used0, [])
   in (symX, reverse revPairs)
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State ([Text.Text], [(Text.Text, SomeRawNodeAny)]) (Tab i (Expr s))
    step tab = do
      (used, acc) <- get
      let nm = freshADName prefix used
          n = buildNode (materialize tab)
      put (nm : used, (nm, SomeRawNodeAny (six @i) n) : acc)
      pure (inputTab @i @s nm)

-- | Scope-polymorphic counterpart of 'adMkSymbolic' that keeps each primal
-- leaf as a 'TNode' so 'grad'\/'vjp'\/'jvp' can differentiate open expressions
-- referencing enclosing 'TensorST' 'TRef's or outer loop indices.
adMkSymbolicT ::
  (ADArg x) =>
  Text.Text ->
  [Text.Text] ->
  x ->
  (x, [(Text.Text, SomeTNodeAny)])
adMkSymbolicT prefix used0 x =
  let (symX, (_, revPairs)) = runState (adTraverseTabs step x) (used0, [])
   in (symX, reverse revPairs)
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State ([Text.Text], [(Text.Text, SomeTNodeAny)]) (Tab i (Expr s))
    step tab = do
      (used, acc) <- get
      let nm = freshADName prefix used
          tn = materialize tab
      put (nm : used, (nm, SomeTNodeAny (six @i) tn) : acc)
      pure (inputTab @i @s nm)

-- | Extract accumulated gradients for every leaf in @template@ from a gradient
-- map using the ordered symbolic input names @inNms@ (filling missing entries
-- with zeros of matching shape and scalar type).
adExtractGrads ::
  (ADArg x) =>
  Map.Map Text.Text SomeRawNodeAny ->
  [Text.Text] ->
  x ->
  x
adExtractGrads gMap inNms template = evalState (adTraverseTabs step template) inNms
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State [Text.Text] (Tab i (Expr s))
    step _ = do
      nms <- get
      case nms of
        (nm : rest) -> do
          put rest
          pure $ case Map.lookup nm gMap of
            Just (SomeRawNodeAny sh' (gN :: RawNode VoidS i' b))
              | Just Refl <- eqT @s @b,
                Just Refl <- eqSIx (six @i) sh' ->
                  rawNodeToTab gN
            _ -> rawNodeToTab (zeroRawNode (six @i))
        [] -> pure (rawNodeToTab (zeroRawNode (six @i)))

-- | Rebuild an 'ADArg' matching @template@ from a flat list of 'SomeRawNodeAny'
-- values in canonical traversal order, verifying shape and scalar compatibility.
adRebuildFromNodes ::
  (ADArg x) =>
  String ->
  [SomeRawNodeAny] ->
  x ->
  x
adRebuildFromNodes lbl nodes template =
  let (res, leftover) = runState (adTraverseTabs step template) nodes
   in case leftover of
        [] -> res
        _ -> error (lbl <> ": extra tensor nodes remaining after reconstruction")
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State [SomeRawNodeAny] (Tab i (Expr s))
    step _ = do
      remNodes <- get
      case remNodes of
        (SomeRawNodeAny sh' (n :: RawNode VoidS i' b) : rest)
          | Just Refl <- eqT @s @b,
            Just Refl <- eqSIx (six @i) sh' -> do
              put rest
              pure (rawNodeToTab n)
          | otherwise ->
              error (lbl <> ": tensor shape or scalar type mismatch during reconstruction")
        [] ->
          error (lbl <> ": too few tensor nodes during reconstruction")

-- | Scope-polymorphic counterpart of 'adRebuildFromNodes'.
adRebuildFromTNodes ::
  (ADArg x) =>
  String ->
  [SomeTNodeAny] ->
  x ->
  x
adRebuildFromTNodes lbl nodes template =
  let (res, leftover) = runState (adTraverseTabs step template) nodes
   in case leftover of
        [] -> res
        _ -> error (lbl <> ": extra tensor nodes remaining after reconstruction")
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State [SomeTNodeAny] (Tab i (Expr s))
    step _ = do
      remNodes <- get
      case remNodes of
        (SomeTNodeAny sh' (tn :: TNode i' b) : rest)
          | Just Refl <- eqT @s @b,
            Just Refl <- eqSIx (six @i) sh' -> do
              put rest
              pure (fromNode tn)
          | otherwise ->
              error (lbl <> ": tensor shape or scalar type mismatch during reconstruction")
        [] ->
          error (lbl <> ": too few tensor nodes during reconstruction")

-- | Zip two lists asserting equal length.
zipWithChecked :: String -> [a] -> [b] -> [(a, b)]
zipWithChecked _ [] [] = []
zipWithChecked lbl (a : as) (b : bs) = (a, b) : zipWithChecked lbl as bs
zipWithChecked lbl _ _ = error (lbl <> ": container structure length mismatch")

-- | Zip two lists of 'SomeRawNodeAny', verifying identical length, shape, and
-- scalar types at every position.
adZipNodesChecked :: String -> [SomeRawNodeAny] -> [SomeRawNodeAny] -> [(SomeRawNodeAny, SomeRawNodeAny)]
adZipNodesChecked lbl xs ys = map checkPair (zipWithChecked lbl xs ys)
  where
    checkPair p@(SomeRawNodeAny sh1 (_ :: RawNode VoidS i1 a1), SomeRawNodeAny sh2 (_ :: RawNode VoidS i2 a2)) =
      case (eqT @a1 @a2, eqSIx sh1 sh2) of
        (Just Refl, Just Refl) -> p
        _ -> error (lbl <> ": tensor shape or scalar type mismatch between paired containers")

--------------------------------------------------------------------------------
-- 4. Structured Derivative, DOF, and Host Containers
--------------------------------------------------------------------------------

-- | Single block @d(out :: Tab j (Expr b)) / d(in :: a)@ of a structured
-- Jacobian or Hessian.
data JacBlock (j :: IxKind) (b :: K.Type) (a :: K.Type) where
  JacBlockTab ::
    (IxSet i, TensorScalar s, Floating s, Show s) =>
    !(Tab (IxProd j i) (Expr b)) ->
    JacBlock j b (Tab i (Expr s))
  JacBlockExpr ::
    (TensorScalar s, Floating s, Show s) =>
    !(Tab j (Expr b)) ->
    JacBlock j b (Expr s)

-- | One output row of a structured Jacobian @u (JacRow t)@ (or structured
-- Hessian @t (JacRow t)@) over all input fields of @t@.
data JacRow (t :: (K.Type -> K.Type) -> K.Type) (a :: K.Type) where
  JacRowTab ::
    (IxSet j, TensorScalar b, Floating b, Show b) =>
    !(t (JacBlock j b)) ->
    JacRow t (Tab j (Expr b))
  JacRowExpr ::
    (TensorScalar b, Floating b, Show b) =>
    !(t ADVal) ->
    JacRow t (Expr b)

-- | Directional first-order gradient leaf for Forward-Laplacian \/ DOF over
-- direction index set @r@: maps @Tab i (Expr s)@ to @Tab (IxProd r i) (Expr s)@
-- and scalar @Expr s@ to @Tab r (Expr s)@.
data DOFGrad (r :: IxKind) (a :: K.Type) where
  DOFGradTab ::
    (IxSet i, TensorScalar s, Floating s, Show s) =>
    !(Tab (IxProd r i) (Expr s)) ->
    DOFGrad r (Tab i (Expr s))
  DOFGradExpr ::
    (TensorScalar s, Floating s, Show s) =>
    !(Tab r (Expr s)) ->
    DOFGrad r (Expr s)

-- | Host-side value container corresponding to 'ADVal' for joint multi-output
-- primal + structured-gradient runners ('runValueAndGradFIO',
-- 'runValueAndGradFC', 'runValueAndGradFCUDA', etc.).
data HostVal (a :: K.Type) where
  HostTab ::
    (IxSet i, TensorScalar s, Floating s, Show s) =>
    !(VS.Vector s) ->
    HostVal (Tab i (Expr s))
  HostExpr ::
    (TensorScalar s, Floating s, Show s) =>
    !s ->
    HostVal (Expr s)

-- | Extract a host scalar or vector from 'HostVal' (matching the underlying
-- Haskell type via explicit pattern match or helper).
hostVal :: (IxSet i, TensorScalar s, Floating s, Show s) => VS.Vector s -> HostVal (Tab i (Expr s))
hostVal = HostTab

--------------------------------------------------------------------------------
-- 5. Polymorphic Algebraic, Optimizer & Flat-Packing Helpers
--------------------------------------------------------------------------------

-- | Produce an all-zero 'ADArg' with the exact same structure and shapes as @x@.
adZeroLike :: (ADArg x) => x -> x
adZeroLike = adMapTabs (\_ -> forIx (const 0))

-- | Produce an all-one 'ADArg' with the exact same structure and shapes as @x@.
adOnesLike :: (ADArg x) => x -> x
adOnesLike = adMapTabs (\_ -> forIx (const 1))

-- | Elementwise negation across every leaf of an 'ADArg'.
adNegate :: (ADArg x) => x -> x
adNegate = adMapTabs (fmap negate)

-- | Elementwise binary combination over two identically structured 'ADArg's.
adZipTabsWith ::
  (ADArg x) =>
  String ->
  (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> Tab i (Expr s) -> Tab i (Expr s)) ->
  x ->
  x ->
  x
adZipTabsWith lbl f lhs rhs =
  let rhsNodes = adToNodes rhs
      (out, remNodes) = runState (adTraverseTabs step lhs) rhsNodes
   in case remNodes of
        [] -> out
        _ -> error (lbl <> ": extra tensor leaves in right-hand argument")
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State [SomeRawNodeAny] (Tab i (Expr s))
    step aTab = do
      remNodes <- get
      case remNodes of
        (SomeRawNodeAny sh' (bN :: RawNode VoidS i' b) : rest)
          | Just Refl <- eqT @s @b,
            Just Refl <- eqSIx (six @i) sh' -> do
              put rest
              pure (f aTab (rawNodeToTab bN))
          | otherwise ->
              error (lbl <> ": shape or scalar type mismatch between arguments")
        [] ->
          error (lbl <> ": too few tensor leaves in right-hand argument")

-- | Elementwise addition of two identically structured 'ADArg's.
adAdd :: (ADArg x) => x -> x -> x
adAdd = adZipTabsWith "adAdd" (\a b -> forIx (\ix -> (a ! ix) + (b ! ix)))

-- | Elementwise subtraction of two identically structured 'ADArg's.
adSub :: (ADArg x) => x -> x -> x
adSub = adZipTabsWith "adSub" (\a b -> forIx (\ix -> (a ! ix) - (b ! ix)))

-- | Elementwise Hadamard multiplication of two identically structured 'ADArg's.
adMul :: (ADArg x) => x -> x -> x
adMul = adZipTabsWith "adMul" (\a b -> forIx (\ix -> (a ! ix) * (b ! ix)))

-- | Scale every leaf of an 'ADArg' by a real 'Double' scalar expression
-- (automatically casting to 'Float' or embedding into 'Complex' leaves).
adScaleDouble :: (ADArg x) => Expr Double -> x -> x
adScaleDouble c = adMapTabs scaleLeaf
  where
    scaleLeaf ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      Tab i (Expr s)
    scaleLeaf tab =
      case (eqT @s @Double, eqT @s @Float, eqT @s @(Complex Double), eqT @s @(Complex Float)) of
        (Just Refl, _, _, _) -> fmap (c *) tab
        (_, Just Refl, _, _) -> let cf = castT c in fmap (cf *) tab
        (_, _, Just Refl, _) -> let cc = mkComplexT c 0 in fmap (cc *) tab
        (_, _, _, Just Refl) -> let cc = mkComplexT (castT c) 0 in fmap (cc *) tab
        _ -> error "adScaleDouble: unsupported differentiable scalar type"

-- | Scale every leaf of a homogeneous-scalar 'ADArg' by @Expr a@.
adScaleScalar ::
  forall a x.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  Expr a ->
  x ->
  x
adScaleScalar c = adMapTabs scaleLeaf
  where
    scaleLeaf ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      Tab i (Expr s)
    scaleLeaf tab =
      case eqT @s @a of
        Just Refl -> fmap (c *) tab
        Nothing ->
          case eqT @a @Double of
            Just Refl -> adScaleDouble c tab
            Nothing ->
              case eqT @a @Float of
                Just Refl -> adScaleDouble (castT c) tab
                Nothing -> error "adScaleScalar: scalar type mismatch across heterogeneous leaves"

-- | Squared Euclidean (Frobenius \/ Hermitian) norm @sum |x_k|^2@ across every
-- leaf in an 'ADArg', returned as @Expr Double@.
adQuadrance :: (ADArg x) => x -> Expr Double
adQuadrance x =
  let terms =
        appEndo
          ( getConst $
              adTraverseTabs
                (\t -> Const (Endo (leafQuad t :)))
                x
          )
          []
   in foldl (+) 0 terms
  where
    leafQuad ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      Expr Double
    leafQuad tab =
      case (eqT @s @Double, eqT @s @Float, eqT @s @(Complex Double), eqT @s @(Complex Float)) of
        (Just Refl, _, _, _) -> sumIx @i (\ix -> let v = tab ! ix in v * v)
        (_, Just Refl, _, _) -> castT (sumIx @i (\ix -> let v = tab ! ix in v * v))
        (_, _, Just Refl, _) -> sumIx @i (\ix -> magSqT (tab ! ix))
        (_, _, _, Just Refl) -> castT (sumIx @i (\ix -> magSqT (tab ! ix)))
        _ -> error "adQuadrance: unsupported differentiable scalar type"

-- | Euclidean L2 norm @sqrt (adQuadrance x)@ across every leaf in an 'ADArg'.
adNorm :: (ADArg x) => x -> Expr Double
adNorm = sqrt . adQuadrance

-- | Real Euclidean inner product @<a, b>@ across every leaf of two identically
-- structured 'ADArg's, returned as @Expr Double@.
adDotDouble :: (ADArg x) => x -> x -> Expr Double
adDotDouble lhs rhs =
  let rhsNodes = adToNodes rhs
      (_, (remNodes, revDs)) = runState (adTraverseTabs step lhs) (rhsNodes, [])
   in case remNodes of
        [] -> foldl (+) 0 (reverse revDs)
        _ -> error "adDotDouble: extra tensor leaves in right-hand argument"
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State ([SomeRawNodeAny], [Expr Double]) (Tab i (Expr s))
    step aTab = do
      (remNs, acc) <- get
      case remNs of
        (SomeRawNodeAny sh' (bN :: RawNode VoidS i' b) : rest)
          | Just Refl <- eqT @s @b,
            Just Refl <- eqSIx (six @i) sh' -> do
              let bTab = rawNodeToTab bN
                  dTerm = case (eqT @s @Double, eqT @s @Float, eqT @s @(Complex Double), eqT @s @(Complex Float)) of
                    (Just Refl, _, _, _) -> sumIx @i (\ix -> (aTab ! ix) * (bTab ! ix))
                    (_, Just Refl, _, _) -> castT (sumIx @i (\ix -> (aTab ! ix) * (bTab ! ix)))
                    (_, _, Just Refl, _) -> sumIx @i (\ix -> realPartT (conjT (aTab ! ix) * (bTab ! ix)))
                    (_, _, _, Just Refl) -> castT (sumIx @i (\ix -> realPartT (conjT (aTab ! ix) * (bTab ! ix))))
                    _ -> error "adDotDouble: unsupported differentiable scalar type"
              put (rest, dTerm : acc)
              pure aTab
          | otherwise ->
              error "adDotDouble: shape or scalar type mismatch between arguments"
        [] ->
          error "adDotDouble: too few tensor leaves in right-hand argument"

-- | Homogeneous real-scalar inner product @<a, b>@ returning @Expr a@.
adDotScalar ::
  forall a x.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  x ->
  x ->
  Expr a
adDotScalar a b =
  case (eqT @a @Double, eqT @a @Float) of
    (Just Refl, _) -> adDotDouble a b
    (_, Just Refl) -> castT (adDotDouble a b)
    _ -> error "adDotScalar: requires real Float or Double scalar"

-- | Generic bias-corrected Adam optimizer update over ANY structured 'ADArg':
-- given @(lr, beta1, beta2, eps, stepIdx, params, m, v, grad)@, returns
-- @(newParams, newM, newV)@.
adAdamUpdate ::
  (ADArg x) =>
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  x ->
  x ->
  x ->
  x ->
  (x, x, x)
adAdamUpdate lr b1 b2 eps t params m v g =
  let tF = castT (t + 1) :: Expr Double
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = adZipTabsWith "adAdamUpdate(m)" (updM b1) m g
      newV = adZipTabsWith "adAdamUpdate(v)" (updV b2) v g
      stepDelta = adZipTabsWith "adAdamUpdate(step)" (mkDelta lr invBc1 invBc2 eps) newM newV
      newParams = adSub params stepDelta
   in (newParams, newM, newV)
  where
    updM ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Expr Double ->
      Tab i (Expr s) ->
      Tab i (Expr s) ->
      Tab i (Expr s)
    updM beta mTab gTab =
      case (eqT @s @Double, eqT @s @Float) of
        (Just Refl, _) -> forIx (\ix -> beta * (mTab ! ix) + (1.0 - beta) * (gTab ! ix))
        (_, Just Refl) -> let bf = castT beta in forIx (\ix -> bf * (mTab ! ix) + (1.0 - bf) * (gTab ! ix))
        _ -> error "adAdamUpdate: requires real Float or Double leaves"

    updV ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Expr Double ->
      Tab i (Expr s) ->
      Tab i (Expr s) ->
      Tab i (Expr s)
    updV beta vTab gTab =
      case (eqT @s @Double, eqT @s @Float) of
        (Just Refl, _) -> forIx (\ix -> beta * (vTab ! ix) + (1.0 - beta) * (gTab ! ix) * (gTab ! ix))
        (_, Just Refl) -> let bf = castT beta in forIx (\ix -> bf * (vTab ! ix) + (1.0 - bf) * (gTab ! ix) * (gTab ! ix))
        _ -> error "adAdamUpdate: requires real Float or Double leaves"

    mkDelta ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Expr Double ->
      Expr Double ->
      Expr Double ->
      Expr Double ->
      Tab i (Expr s) ->
      Tab i (Expr s) ->
      Tab i (Expr s)
    mkDelta lrE bc1 bc2 epsE mTab vTab =
      case (eqT @s @Double, eqT @s @Float) of
        (Just Refl, _) ->
          forIx (\ix -> lrE * ((mTab ! ix) * bc1) / (sqrt ((vTab ! ix) * bc2) + epsE))
        (_, Just Refl) ->
          let lrF = castT lrE
              bc1F = castT bc1
              bc2F = castT bc2
              epsF = castT epsE
           in forIx (\ix -> lrF * ((mTab ! ix) * bc1F) / (sqrt ((vTab ! ix) * bc2F) + epsF))
        _ -> error "adAdamUpdate: requires real Float or Double leaves"

--------------------------------------------------------------------------------
-- 6. Zero-Offset Static Flat Packing / Unpacking (`adPackTab` / `adUnpackTab`)
--------------------------------------------------------------------------------

-- | Total compile-time scalar element count across all leaves of an 'ADArg'
-- ('Nothing' if any leaf has a dynamic 'IxDyn' axis).
adFlatSize :: (ADArg x) => x -> Maybe Int
adFlatSize x =
  sum <$> mapM (\(SomeRawNodeAny sh _) -> sixStaticSize sh) (adToNodes x)

data FlatLeaf a where
  FlatLeaf :: (IxSet i) => !Int -> !Int -> !(Tab i (Expr a)) -> FlatLeaf a

collectFlatLeaves ::
  forall a x.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  String ->
  x ->
  ([FlatLeaf a], Int)
collectFlatLeaves lbl x =
  let (revLeaves, tot) =
        evalState
          ( do
              _ <- adTraverseTabs step x
              get
          )
          ([], 0)
   in (reverse revLeaves, tot)
  where
    step ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      Tab i (Expr s) ->
      State ([FlatLeaf a], Int) (Tab i (Expr s))
    step tab = do
      (acc, off) <- get
      case eqT @s @a of
        Just Refl ->
          case sixStaticSize (six @i) of
            Just sz -> do
              put (FlatLeaf off sz tab : acc, off + sz)
              pure tab
            Nothing ->
              error (lbl <> ": dynamic IxDyn leaf cannot be statically flat-packed")
        Nothing ->
          error (lbl <> ": scalar type mismatch while flat-packing ADArg")

-- | Pack all statically-sized leaves of a homogeneous-scalar 'ADArg' into a
-- single flat @Tab i (Expr a)@ using a balanced binary 'select' tree (zero
-- manual slice offsets!).
adPackTab ::
  forall i a x.
  (IxSet i, TensorScalar a, Floating a, Show a, ADArg x) =>
  x ->
  Tab i (Expr a)
adPackTab x =
  let (leaves, tot) = collectFlatLeaves @a "adPackTab" x
   in case sixStaticSize (six @i) of
        Just targetSz
          | targetSz /= tot ->
              error ("adPackTab: expected total size " <> show targetSz <> ", got " <> show tot)
        _ -> case leaves of
          [] -> forIx @i (const 0)
          [FlatLeaf 0 _ (t :: Tab sh (Expr a))]
            | Just Refl <- eqSIx (six @sh) (six @i) -> t
          _ ->
            forIx @i $ \ix ->
              pickBalanced (ixOrd ix) leaves
  where
    pickBalanced :: Expr Int64 -> [FlatLeaf a] -> Expr a
    pickBalanced _ [] = 0
    pickBalanced o [FlatLeaf off sz tab] =
      let offE = lit (fromIntegral off)
          endE = lit (fromIntegral (off + sz))
          inRange = (o .>= offE) .&& (o .< endE)
          localO = select inRange (o - offE) 0
       in tab ! IxOrd localO
    pickBalanced o xs =
      let mid = length xs `div` 2
          (ls, rs) = splitAt mid xs
          splitOff = case rs of
            (FlatLeaf off _ _ : _) -> off
            [] -> 0
       in select (o .< lit (fromIntegral splitOff)) (pickBalanced o ls) (pickBalanced o rs)

-- | Unpack a flat @Tab i (Expr a)@ back into a structured 'ADArg' whose layout
-- and shapes match @template@ (zero manual slice offsets!).
adUnpackTab ::
  forall i a x.
  (IxSet i, TensorScalar a, Floating a, Show a, ADArg x) =>
  x ->
  Tab i (Expr a) ->
  x
adUnpackTab template flatTab =
  let (res, finalOff) = runState (adTraverseTabs step template) (0 :: Int)
   in case expectedSz of
        Just targetSz
          | targetSz /= finalOff ->
              error ("adUnpackTab: expected total size " <> show targetSz <> ", got " <> show finalOff)
        _ -> res
  where
    expectedSz = sixStaticSize (six @i)
    step ::
      forall j s.
      (IxSet j, TensorScalar s, Floating s, Show s) =>
      Tab j (Expr s) ->
      State Int (Tab j (Expr s))
    step _ = do
      off <- get
      case eqT @s @a of
        Just Refl ->
          case sixStaticSize (six @j) of
            Just sz -> do
              put (off + sz)
              case (off == 0, expectedSz, eqSIx (six @j) (six @i)) of
                (True, Just targetSz, Just Refl) | targetSz == sz -> pure flatTab
                _ ->
                  let offE = lit (fromIntegral off)
                   in pure (forIx @j (\ix -> flatTab ! IxOrd (offE + ixOrd ix)))
            Nothing ->
              error "adUnpackTab: dynamic IxDyn leaf cannot be statically unpacked"
        Nothing ->
          error "adUnpackTab: scalar type mismatch while unpacking ADArg"

-- | Convenience specialization of 'adPackTab' to @VectorTab n (Expr Double)@.
adPackVec ::
  forall n x.
  (KnownNat n, ADArg x) =>
  x ->
  VectorTab n (Expr Double)
adPackVec = adPackTab @(IxFin n) @Double

-- | Convenience specialization of 'adUnpackTab' from @VectorTab n (Expr Double)@.
adUnpackVec ::
  forall n x.
  (KnownNat n, ADArg x) =>
  x ->
  VectorTab n (Expr Double) ->
  x
adUnpackVec = adUnpackTab @(IxFin n) @Double
