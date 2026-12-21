{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE EmptyCase #-}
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
{-# LANGUAGE UndecidableInstances #-}

-- | Structured argument\/output support ('ADArg'), parameter-tree algebra, and
-- optimizer helpers ('AdamState', 'initAdam', 'adamStep') for @Janus.Tensor.AD@.
--
-- Users never wrap tensors or scalars in AD-specific wrapper types: any plain
-- Haskell record deriving 'Generic', tuple, '(:&:)', 'Tab', 'Expr', 'V2'\/'V3'\/
-- 'V4', 'Linear.V.V', 'Quaternion', list, 'NonEmpty', 'Maybe', 'Either',
-- 'Seq', 'V.Vector', 'Map', or 'IntMap' is automatically differentiable by
-- 'grad', 'valueAndGrad', 'vjp', 'jvp', 'hvp', 'laplacian', 'remat',
-- 'customAD', 'customVJP', 'implicitDiff', and 'stationaryValue'.
module Janus.Tensor.AD.HKD
  ( -- * Structured Differentiable Argument / Output Class (`ADArg`)
    SomeTNodeAny (..),
    GADArg (..),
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

    -- * Polymorphic Parameter-Tree Algebra & Adam Optimizer
    zeroLike,
    onesLike,
    paramNegate,
    paramAdd,
    paramSub,
    paramMul,
    paramScaleDouble,
    paramScale,
    sumSquares,
    l2Norm,
    paramDotDouble,
    paramDot,
    AdamState (..),
    initAdam,
    adamStep,
    adamStepDefault,
  )
where

import Control.Monad.State.Strict (State, evalState, get, put, runState)
import Data.Complex (Complex)
import Data.Functor.Compose (Compose (..))
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Product (Product (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Kind as K
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo (..))
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector as V
import qualified GHC.Generics as G
import Janus.Tensor.AD.Types
  ( SomeRawNodeAny (..),
    rawNodeToTab,
    zeroRawNode,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( (:&:) (..),
    IxExpr (IxUnit),
    castT,
    conjT,
    forIx,
    inputTab,
    magSqT,
    mkComplexT,
    realPartT,
    sumIx,
    (!),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (Expr, RawNode, SomeRawNode (..), TNode, Tab, buildNode, fromNode, materialize)
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx, eqSIx)
import Linear.Quaternion (Quaternion)
import qualified Linear.V as LV
import Linear.V2 (V2)
import Linear.V3 (V3)
import Linear.V4 (V4)

--------------------------------------------------------------------------------
-- 1. Structured Differentiable Argument / Output Class (`ADArg`)
--------------------------------------------------------------------------------

-- | Generic representation traversal powering automatic 'ADArg' derivation for
-- any plain Haskell algebraic data type deriving 'G.Generic'.
class GADArg (f :: K.Type -> K.Type) where
  gadTraverseTabs ::
    forall m p.
    (Applicative m) =>
    (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> m (Tab i (Expr s))) ->
    f p ->
    m (f p)

instance GADArg G.V1 where
  gadTraverseTabs _ = \case {}

instance GADArg G.U1 where
  gadTraverseTabs _ G.U1 = pure G.U1

instance (ADArg c) => GADArg (G.K1 i c) where
  gadTraverseTabs f (G.K1 c) = G.K1 <$> adTraverseTabs f c

instance (GADArg f) => GADArg (G.M1 i t f) where
  gadTraverseTabs f (G.M1 x) = G.M1 <$> gadTraverseTabs f x

instance (GADArg f, GADArg g) => GADArg (f G.:*: g) where
  gadTraverseTabs f (a G.:*: b) = (G.:*:) <$> gadTraverseTabs f a <*> gadTraverseTabs f b

instance (GADArg f, GADArg g) => GADArg (f G.:+: g) where
  gadTraverseTabs f (G.L1 a) = G.L1 <$> gadTraverseTabs f a
  gadTraverseTabs f (G.R1 b) = G.R1 <$> gadTraverseTabs f b

-- | Class of structured Tensor DSL values that can serve directly as inputs or
-- outputs of staged automatic differentiation without any AD wrapper types:
--
-- * 'Tab' tensors (@VectorTab@, @MatrixTab@, @Tensor3Tab@, dynamic @Tab@)
-- * Scalar 'Expr' values (@Double@, @Float@, @Complex Double@, @Complex Float@)
-- * Plain Haskell records\/ADTs deriving 'G.Generic' (mixing arbitrary shapes
--   and real\/complex scalar types)
-- * Tuples, '(:&:)', 'V2'\/'V3'\/'V4', 'LV.V', 'Quaternion', lists, 'NonEmpty',
--   'Maybe', 'Either', 'Identity', 'Seq', 'V.Vector', 'Map', 'IntMap',
--   'Compose', and 'Product'.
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

instance ADArg () where
  adTraverseTabs _ () = pure ()

instance (ADArg a, ADArg b) => ADArg (a :&: b) where
  adTraverseTabs f (a :&: b) = (:&:) <$> adTraverseTabs f a <*> adTraverseTabs f b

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

instance (ADArg a, ADArg b, ADArg c, ADArg d, ADArg e, ADArg g) => ADArg (a, b, c, d, e, g) where
  adTraverseTabs f (a, b, c, d, e, g) =
    (,,,,,)
      <$> adTraverseTabs f a
      <*> adTraverseTabs f b
      <*> adTraverseTabs f c
      <*> adTraverseTabs f d
      <*> adTraverseTabs f e
      <*> adTraverseTabs f g

instance (ADArg a, ADArg b, ADArg c, ADArg d, ADArg e, ADArg g, ADArg h) => ADArg (a, b, c, d, e, g, h) where
  adTraverseTabs f (a, b, c, d, e, g, h) =
    (,,,,,,)
      <$> adTraverseTabs f a
      <*> adTraverseTabs f b
      <*> adTraverseTabs f c
      <*> adTraverseTabs f d
      <*> adTraverseTabs f e
      <*> adTraverseTabs f g
      <*> adTraverseTabs f h

instance (ADArg a) => ADArg (V2 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (V3 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (V4 a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (LV.V n a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (Quaternion a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg [a] where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (NonEmpty a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (Maybe a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a, ADArg b) => ADArg (Either a b) where
  adTraverseTabs f (Left a) = Left <$> adTraverseTabs f a
  adTraverseTabs f (Right b) = Right <$> adTraverseTabs f b

instance (ADArg a) => ADArg (Identity a) where
  adTraverseTabs f (Identity a) = Identity <$> adTraverseTabs f a

instance (ADArg a) => ADArg (Seq.Seq a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (V.Vector a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (Map.Map k a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (ADArg a) => ADArg (IntMap.IntMap a) where
  adTraverseTabs f = traverse (adTraverseTabs f)

instance (Traversable f, Traversable g, ADArg a) => ADArg (Compose f g a) where
  adTraverseTabs f (Compose x) = Compose <$> traverse (traverse (adTraverseTabs f)) x

instance (Traversable f, Traversable g, ADArg a) => ADArg (Product f g a) where
  adTraverseTabs f (Pair x y) = Pair <$> traverse (adTraverseTabs f) x <*> traverse (adTraverseTabs f) y

instance {-# OVERLAPPABLE #-} (G.Generic x, GADArg (G.Rep x)) => ADArg x where
  adTraverseTabs f = fmap G.to . gadTraverseTabs f . G.from

--------------------------------------------------------------------------------
-- 2. IR Traversal & Reconstruction Primitives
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
-- 3. Polymorphic Parameter-Tree Algebra & Adam Optimizer
--------------------------------------------------------------------------------

-- | Produce an all-zero value with the exact same structure and shapes as @x@.
zeroLike :: (ADArg x) => x -> x
zeroLike = adMapTabs (\_ -> forIx (const 0))

-- | Produce an all-one value with the exact same structure and shapes as @x@.
onesLike :: (ADArg x) => x -> x
onesLike = adMapTabs (\_ -> forIx (const 1))

-- | Elementwise negation across every differentiable leaf of @x@.
paramNegate :: (ADArg x) => x -> x
paramNegate = adMapTabs (fmap negate)

-- | Elementwise binary combination over two identically structured 'ADArg's.
zipTabsWith ::
  (ADArg x) =>
  String ->
  (forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => Tab i (Expr s) -> Tab i (Expr s) -> Tab i (Expr s)) ->
  x ->
  x ->
  x
zipTabsWith lbl f lhs rhs =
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

-- | Elementwise addition of two identically structured parameter trees.
paramAdd :: (ADArg x) => x -> x -> x
paramAdd = zipTabsWith "paramAdd" (\a b -> forIx (\ix -> (a ! ix) + (b ! ix)))

-- | Elementwise subtraction of two identically structured parameter trees.
paramSub :: (ADArg x) => x -> x -> x
paramSub = zipTabsWith "paramSub" (\a b -> forIx (\ix -> (a ! ix) - (b ! ix)))

-- | Elementwise Hadamard multiplication of two identically structured parameter trees.
paramMul :: (ADArg x) => x -> x -> x
paramMul = zipTabsWith "paramMul" (\a b -> forIx (\ix -> (a ! ix) * (b ! ix)))

-- | Scale every leaf of a parameter tree by a real 'Double' scalar expression
-- (automatically casting to 'Float' or embedding into 'Complex' leaves).
paramScaleDouble :: (ADArg x) => Expr Double -> x -> x
paramScaleDouble c = adMapTabs scaleLeaf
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
        _ -> error "paramScaleDouble: unsupported differentiable scalar type"

-- | Scale every leaf of a homogeneous-scalar parameter tree by @Expr a@.
paramScale ::
  forall a x.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  Expr a ->
  x ->
  x
paramScale c = adMapTabs scaleLeaf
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
            Just Refl -> paramScaleDouble c tab
            Nothing ->
              case eqT @a @Float of
                Just Refl -> paramScaleDouble (castT c) tab
                Nothing -> error "paramScale: scalar type mismatch across heterogeneous leaves"

-- | Squared Euclidean (Frobenius \/ Hermitian) norm @sum |x_k|^2@ across every
-- leaf in a parameter tree, returned as @Expr Double@.
sumSquares :: (ADArg x) => x -> Expr Double
sumSquares x =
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
        _ -> error "sumSquares: unsupported differentiable scalar type"

-- | Euclidean L2 norm @sqrt (sumSquares x)@ across every leaf in a parameter tree.
l2Norm :: (ADArg x) => x -> Expr Double
l2Norm = sqrt . sumSquares

-- | Real Euclidean inner product @<a, b>@ across every leaf of two identically
-- structured parameter trees, returned as @Expr Double@.
paramDotDouble :: (ADArg x) => x -> x -> Expr Double
paramDotDouble lhs rhs =
  let rhsNodes = adToNodes rhs
      (_, (remNodes, revDs)) = runState (adTraverseTabs step lhs) (rhsNodes, [])
   in case remNodes of
        [] -> foldl (+) 0 (reverse revDs)
        _ -> error "paramDotDouble: extra tensor leaves in right-hand argument"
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
                    _ -> error "paramDotDouble: unsupported differentiable scalar type"
              put (rest, dTerm : acc)
              pure aTab
          | otherwise ->
              error "paramDotDouble: shape or scalar type mismatch between arguments"
        [] ->
          error "paramDotDouble: too few tensor leaves in right-hand argument"

-- | Homogeneous real-scalar inner product @<a, b>@ returning @Expr a@.
paramDot ::
  forall a x.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  x ->
  x ->
  Expr a
paramDot a b =
  case (eqT @a @Double, eqT @a @Float) of
    (Just Refl, _) -> paramDotDouble a b
    (_, Just Refl) -> castT (paramDotDouble a b)
    _ -> error "paramDot: requires real Float or Double scalar"

-- | Structured bias-corrected Adam optimizer state holding parameters together
-- with their first- and second-moment accumulators. Deriving 'G.Generic' means
-- @AdamState p@ works automatically with 'Janus.Tensor.Pack.iterateWith' and
-- 'Janus.Tensor.Pack.iterateWithCtx'.
data AdamState p = AdamState
  { adamParams :: !p,
    adamM :: !p,
    adamV :: !p
  }
  deriving stock (G.Generic)

-- | Initialize an 'AdamState' from initial parameters @p0@ with zero moments.
initAdam :: (ADArg p) => p -> AdamState p
initAdam p0 = AdamState p0 (zeroLike p0) (zeroLike p0)

-- | Single bias-corrected Adam update step over any structured parameter tree:
-- given @(lr, beta1, beta2, eps, stepIdx, state, grad)@, returns the updated
-- 'AdamState'.
adamStep ::
  (ADArg p) =>
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  AdamState p ->
  p ->
  AdamState p
adamStep lr b1 b2 eps t (AdamState params m v) g =
  let tF = castT (t + 1) :: Expr Double
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = zipTabsWith "adamStep(m)" (updM b1) m g
      newV = zipTabsWith "adamStep(v)" (updV b2) v g
      stepDelta = zipTabsWith "adamStep(step)" (mkDelta lr invBc1 invBc2 eps) newM newV
      newParams = paramSub params stepDelta
   in AdamState newParams newM newV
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
        _ -> error "adamStep: requires real Float or Double leaves"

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
        _ -> error "adamStep: requires real Float or Double leaves"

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
        _ -> error "adamStep: requires real Float or Double leaves"

-- | Convenience 'adamStep' using standard hyperparameters
-- @(beta1 = 0.9, beta2 = 0.999, eps = 1.0e-8)@.
adamStepDefault ::
  (ADArg p) =>
  Expr Double ->
  Expr Int64 ->
  AdamState p ->
  p ->
  AdamState p
adamStepDefault lr = adamStep lr 0.9 0.999 1.0e-8
