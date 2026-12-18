{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | General algebraic & sparse-support engine for Kronecker deltas
-- (@delta_{i,j}@, multi-way @delta_{i_1..i_r}@, affine/shifted
-- @delta_{i, j+c}@, generalized @delta^{i_1..i_k}_{j_1..j_k}@) and
-- $d$-dimensional Levi-Civita symbols (@eps_{i_1..i_d}@).
--
-- Shared by:
--
-- * "Janus.Tensor.Contract" (exact union-find delta elimination, generalized
--   epsilon-delta contraction identity, and exact $d!$ / $q!$ permutation
--   lowering inside Einstein contractions),
-- * "Janus.Tensor.Compile.Fuse" (general 'EReduce' index-unification &
--   Levi-Civita elimination, collapsing e.g. @O(N^2)@ diagonal AD reductions
--   to @O(N)@ and @O(d^d)@ Levi-Civita sums to @O(d!)@ / @O(q!)@), and
-- * "Janus.Tensor.Compile.Cluster" (dense-plus-sparse splitting of 'ClusterFor'
--   and 'ClusterContract' post-bindings into branch-free SIMD dense loops +
--   zero-atomic lower-dimensional injective sparse patches).
module Janus.Tensor.Compile.SparseIndex
  ( -- * Permutation & Generalized Epsilon-Delta Combinatorics
    allPermsWithSign,
    complementPermsWithSign,
    moveToFrontSign,
    epsilonDeltaExpand,
    factorialInt,

    -- * Symbolic Einstein Contraction Algebra
    SymContractTerm (..),
    simplifySymbolicContractTerms,

    -- * Flattened Product Axis Helpers
    SomeRawIx (..),
    flattenSIx,
    splitFlatIx,
    rebuildShapeIx,
    rebuildProdSIx,

    -- * General `EReduce` Kronecker & Levi-Civita Elimination
    simplifyReduceSparse,
    distributeSparseAddInReduce,
    exprHasDimReducingConstraint,
    exprIsSpecSafe,
    exprMentionsIx,
    mkZeroExpr,
    mkIntScaleExpr,
    isPureSparseForNode,
    PureSparseKind (..),
    classifyPureSparseFor,
    splitDensePlusDiagFor,
    isSymbolicKernelFor,

    -- * Dense-Plus-Sparse Patch Extraction for `ClusterFor` / `ClusterContract`
    SomeInvScalar (..),
    SparsePatchSpec (..),
    extractSparseTerms,
  )
where

import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (elemIndex, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word32, Word64)
import GHC.TypeNats (SomeNat (..), someNatVal)
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.DagWalk (binOpSpecSafe, unOpSpecSafe)
import Janus.Tensor.Custom (ScalarPrimSpec (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtFromVoid,
    dExtRefl,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    nameOf,
    withDistinctExt,
    withFresh,
    pattern Binder,
  )
import Janus.Tensor.IR
  ( ContractOperand (..),
    HExprArgs (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    leviCivitaDimAttrKey,
    matchLeviCivitaPrim,
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkFor,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkLeviCivitaPrim,
    mkLit,
    mkMkComplex,
    mkOrd,
    mkRawIxPair,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkScalarPrim,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    rawExprDigest,
    rawIxShape,
    rawNodeShape,
    sinkExpr,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxKind (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    sixEvalSize,
    sixStaticSize,
  )
import Janus.Tensor.Subst
  ( Sub,
    addSubstIx,
    emptyVoidSub,
    extendSubSubstIx,
    idSub,
    sinkSub,
    substExpr,
    substSingleIx,
  )
import Janus.Tensor.Types (lookupPrimAttr)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Permutation & Generalized Epsilon-Delta Combinatorics
--------------------------------------------------------------------------------

factorialInt :: Int -> Int
factorialInt n
  | n <= 1 = 1
  | otherwise = product [2 .. n]

-- | All @d!@ permutations of @[0 .. d - 1]@ paired with their parity sign @+1@ / @-1@.
allPermsWithSign :: Int -> [(Int, [Int])]
allPermsWithSign d
  | d <= 0 = [(1, [])]
  | otherwise = go [0 .. d - 1]
  where
    go [] = [(1, [])]
    go xs =
      [ (if even pos then s else negate s, x : rest)
        | (pos, x) <- zip [0 :: Int ..] xs,
          let remXs = take pos xs <> drop (pos + 1) xs,
          (s, rest) <- go remXs
      ]

-- | All @(d - p)!@ complement permutations completing a distinct prefix
-- @fixed@ of length @p@ to a full permutation of @[0 .. d - 1]@, paired with
-- the full Levi-Civita sign @permSignInt (fixed ++ ks)@.
complementPermsWithSign :: Int -> [Int] -> [(Int, [Int])]
complementPermsWithSign d fixed
  | length (nub fixed) /= length fixed = []
  | any (\x -> x < 0 || x >= d) fixed = []
  | otherwise =
      let fixedSet = IS.fromList fixed
          comp = [x | x <- [0 .. d - 1], not (IS.member x fixedSet)]
          p = length fixed
          -- Sign of (fixed ++ comp) where comp is strictly ascending:
          invFixed = length [(i, j) | (i, x) <- zip [0 :: Int ..] fixed, (j, y) <- zip [0 :: Int ..] fixed, i < j, x > y]
          crossInv = sum fixed - (p * (p - 1)) `div` 2
          baseSign = if even (invFixed + crossInv) then 1 else -1
       in [ (baseSign * s, map (comp !!) perm)
            | (s, perm) <- allPermsWithSign (length comp)
          ]

-- | Permute @xs@ so that @targets@ appear first in exact order, returning
-- @(paritySign, remainingElements)@, or 'Nothing' if any target is missing.
moveToFrontSign :: (Eq a) => [a] -> [a] -> Maybe (Int, [a])
moveToFrontSign [] xs = Just (1, xs)
moveToFrontSign (t : ts) xs = do
  pos <- elemIndex t xs
  let xs' = take pos xs <> drop (pos + 1) xs
      sgn = if even pos then 1 else -1
  (sRest, remXs) <- moveToFrontSign ts xs'
  Just (sgn * sRest, remXs)

-- | Generalized epsilon-delta contraction identity:
--
-- @
-- sum_{k_1..k_m} eps(labelsA) * eps(labelsB)
--   = (sA * sB * m!) * sum_{sigma in S_p} sgn(sigma) * prod_{r=1}^p delta(a'_r, b'_{sigma(r)})
-- @
--
-- where @sharedContracted@ lists the @m >= 1@ labels summed exclusively over
-- these two rank-@d@ Levi-Civita symbols, and @p = d - m@.
epsilonDeltaExpand ::
  Int ->
  [Int] ->
  [Int] ->
  [Int] ->
  Maybe (Int, [(Int, [(Int, Int)])])
epsilonDeltaExpand d labelsA labelsB sharedContracted
  | length labelsA /= d || length labelsB /= d || null sharedContracted = Nothing
  | otherwise = do
      (sA, restA) <- moveToFrontSign sharedContracted labelsA
      (sB, restB) <- moveToFrontSign sharedContracted labelsB
      let m = length sharedContracted
          p = length restA
      if p /= length restB
        then Nothing
        else
          let coeff = sA * sB * factorialInt m
              terms =
                [ (s, zip restA (map (restB !!) perm))
                  | (s, perm) <- allPermsWithSign p
                ]
           in Just (coeff, terms)

--------------------------------------------------------------------------------
-- 2. Symbolic Einstein Contraction Algebra (for `Janus.Tensor.Contract`)
--------------------------------------------------------------------------------

-- | One simplified signed term produced by symbolic Kronecker-delta unification
-- and generalized epsilon-delta contraction.
data SymContractTerm (n :: S) (a :: K.Type) = SymContractTerm
  { sctScale :: !Int,
    sctOutLabels :: ![Int],
    sctVerts :: !(Map.Map Int DimSpec),
    sctOperands :: ![ContractOperand n a],
    sctEpsilons :: ![(Int, [Int])]
  }

ufFind :: IM.IntMap Int -> Int -> Int
ufFind m x =
  case IM.lookup x m of
    Nothing -> x
    Just p
      | p == x -> x
      | otherwise -> ufFind m p

ufUnion :: IS.IntSet -> IM.IntMap Int -> Int -> Int -> IM.IntMap Int
ufUnion preferSet m a b =
  let ra = ufFind m a
      rb = ufFind m b
   in if ra == rb
        then m
        else case (IS.member ra preferSet, IS.member rb preferSet) of
          (True, False) -> IM.insert rb ra m
          (False, True) -> IM.insert ra rb m
          _ -> if ra <= rb then IM.insert rb ra m else IM.insert ra rb m

-- | Algebraically simplify an Einstein contraction containing Kronecker deltas,
-- generalized Kronecker deltas, and Levi-Civita symbols:
--
-- 1. Expands generalized Kronecker deltas into signed sums of delta products.
-- 2. Applies union-find unification for all Kronecker deltas (eliminating
--    contracted vertices; preserving repeated output labels for diagonal writes).
-- 3. Annihilates any term containing a Levi-Civita symbol with repeated labels.
-- 4. Applies the generalized epsilon-delta contraction identity to any pair of
--    Levi-Civita symbols sharing @m >= 1@ exclusively contracted labels, then
--    recursively unifies the resulting Kronecker deltas.
simplifySymbolicContractTerms ::
  [Int] ->
  Map.Map Int DimSpec ->
  [ContractOperand n a] ->
  [(Int, Int)] ->
  [([Int], [Int])] ->
  [(Int, [Int])] ->
  [SymContractTerm n a]
simplifySymbolicContractTerms outLs verts ops deltas0 genDeltas0 eps0 =
  go 1 outLs verts ops deltas0 genDeltas0 eps0
  where
    go ::
      Int ->
      [Int] ->
      Map.Map Int DimSpec ->
      [ContractOperand n a] ->
      [(Int, Int)] ->
      [([Int], [Int])] ->
      [(Int, [Int])] ->
      [SymContractTerm n a]
    go 0 _ _ _ _ _ _ = []
    go !sc outL vs opL ds ((gAs, gBs) : gRest) es
      | length gAs /= length gBs = []
      | otherwise =
          let k = length gAs
           in concatMap
                ( \(sgn, perm) ->
                    let newDs = zip gAs (map (gBs !!) perm)
                     in go (sc * sgn) outL vs opL (newDs <> ds) gRest es
                )
                (allPermsWithSign k)
    go !sc outL vs opL ds [] es =
      let outSet = IS.fromList outL
          uf = foldl' (\m (u, v) -> ufUnion outSet m u v) IM.empty ds
          rep = ufFind uf
          outL' = map rep outL
          opL' = [ContractOperand n (map rep ls) | ContractOperand n ls <- opL]
          es' = [(d, map rep ls) | (d, ls) <- es]
          -- Keep surviving vertex map entries
          usedVerts =
            IS.unions
              ( IS.fromList outL'
                  : [IS.fromList ls | ContractOperand _ ls <- opL']
                  <> [IS.fromList ls | (_, ls) <- es']
              )
          vs' = Map.filterWithKey (\k _ -> IS.member k usedVerts) vs
       in if any (\(_, ls) -> length (nub ls) /= length ls) es'
            then []
            else case findEpsPair outL' opL' es' of
              Just (i, j, d, lsA, lsB, sharedK) ->
                case epsilonDeltaExpand d lsA lsB sharedK of
                  Just (coeff, subTerms) ->
                    let remEs = [e | (idx, e) <- zip [0 :: Int ..] es', idx /= i && idx /= j]
                     in concatMap
                          (\(s, newDs) -> go (sc * coeff * s) outL' vs' opL' newDs [] remEs)
                          subTerms
                  Nothing -> [SymContractTerm sc outL' vs' opL' es']
              Nothing -> [SymContractTerm sc outL' vs' opL' es']

    -- Find a pair of same-dim Levi-Civita symbols sharing >= 1 exclusively contracted label.
    findEpsPair ::
      [Int] ->
      [ContractOperand n a] ->
      [(Int, [Int])] ->
      Maybe (Int, Int, Int, [Int], [Int], [Int])
    findEpsPair outL opL es =
      let nonEpsLabels = IS.unions (IS.fromList outL : [IS.fromList ls | ContractOperand _ ls <- opL])
          indexed = zip [0 :: Int ..] es
          cands =
            [ (i, j, d1, ls1, ls2, shared)
              | (i, (d1, ls1)) <- indexed,
                (j, (d2, ls2)) <- indexed,
                i < j,
                d1 == d2,
                let otherEps =
                      IS.unions
                        [ IS.fromList lsK
                          | (k, (_, lsK)) <- indexed,
                            k /= i && k /= j
                        ]
                    forbid = IS.union nonEpsLabels otherEps
                    shared = [v | v <- ls1, v `elem` ls2, not (IS.member v forbid)],
                not (null shared)
            ]
       in case sortOn (\(_, _, _, _, _, sh) -> negate (length sh)) cands of
            (best : _) -> Just best
            [] -> Nothing

--------------------------------------------------------------------------------
-- 3. Flattened Product Axis Helpers
--------------------------------------------------------------------------------

data SomeRawIx (n :: S) where
  SomeRawIx :: !(RawIx n k) -> SomeRawIx n

-- | Flatten an arbitrary nested 'SIxProd' tree into leaf 'SomeSIx' axes.
flattenSIx :: SIx i -> [SomeSIx]
flattenSIx (SIxProd a b) = flattenSIx a <> flattenSIx b
flattenSIx s = [SomeSIx s]

-- | Split a 'RawIx' along the leaf structure of its 'SIxProd' tree.
splitFlatIx :: SIx i -> RawIx n i -> [SomeRawIx n]
splitFlatIx (SIxProd sa sb) ix =
  case ix of
    RIxPair a b -> splitFlatIx sa a <> splitFlatIx sb b
    _ -> splitFlatIx sa (RIxFst ix) <> splitFlatIx sb (RIxSnd ix)
splitFlatIx _ ix = [SomeRawIx ix]

-- | Reconstruct a 'RawIx' matching shape @sh@ from a list of leaf 'SomeRawIx's.
rebuildShapeIx :: SIx i -> [SomeRawIx n] -> Maybe (RawIx n i)
rebuildShapeIx sh leaves = do
  (r, rest) <- go sh leaves
  if null rest then Just r else Nothing
  where
    go :: SIx k -> [SomeRawIx n] -> Maybe (RawIx n k, [SomeRawIx n])
    go (SIxProd sa sb) xs = do
      (a, xs1) <- go sa xs
      (b, xs2) <- go sb xs1
      Just (mkRawIxPair a b, xs2)
    go s (SomeRawIx r : xs) = do
      Refl <- eqSIx (rawIxShape r) s
      Just (r, xs)
    go _ [] = Nothing

-- | Build a canonical right-nested 'SIxProd' from a list of leaf shapes
-- (or 'SIxUnit' when empty).
rebuildProdSIx :: [SomeSIx] -> SomeSIx
rebuildProdSIx [] = SomeSIx SIxUnit
rebuildProdSIx [s] = s
rebuildProdSIx (SomeSIx s : rest) =
  case rebuildProdSIx rest of
    SomeSIx sR -> SomeSIx (SIxProd s sR)

--------------------------------------------------------------------------------
-- 4. Numeric & Spec-Safety Helpers
--------------------------------------------------------------------------------

isZeroLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isZeroLit (ELit _ v) = v == runIdentity (scalarZeroE (Proxy @a))
isZeroLit _ = False

isOneLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isOneLit (ELit _ v) = v == runIdentity (scalarOneE (Proxy @a))
isOneLit _ = False

mkZeroExpr :: forall n a. (TensorScalar a) => Maybe (RawExpr n a)
mkZeroExpr =
  case ( eqT @a @Double,
         eqT @a @Float,
         eqT @a @Int64,
         eqT @a @Int32,
         eqT @a @Word64,
         eqT @a @Word32
       ) of
    (Just Refl, _, _, _, _, _) -> Just (mkLit (0.0 :: Double))
    (_, Just Refl, _, _, _, _) -> Just (mkLit (0.0 :: Float))
    (_, _, Just Refl, _, _, _) -> Just (mkLit (0 :: Int64))
    (_, _, _, Just Refl, _, _) -> Just (mkLit (0 :: Int32))
    (_, _, _, _, Just Refl, _) -> Just (mkLit (0 :: Word64))
    (_, _, _, _, _, Just Refl) -> Just (mkLit (0 :: Word32))
    _ -> Nothing

mkIntScaleExpr :: forall n a. (TensorScalar a) => Int -> Maybe (RawExpr n a)
mkIntScaleExpr k =
  case ( eqT @a @Double,
         eqT @a @Float,
         eqT @a @Int64,
         eqT @a @Int32,
         eqT @a @Word64,
         eqT @a @Word32
       ) of
    (Just Refl, _, _, _, _, _) -> Just (mkLit (fromIntegral k :: Double))
    (_, Just Refl, _, _, _, _) -> Just (mkLit (fromIntegral k :: Float))
    (_, _, Just Refl, _, _, _) -> Just (mkLit (fromIntegral k :: Int64))
    (_, _, _, Just Refl, _, _) -> Just (mkLit (fromIntegral k :: Int32))
    (_, _, _, _, Just Refl, _) -> Just (mkLit (fromIntegral k :: Word64))
    (_, _, _, _, _, Just Refl) -> Just (mkLit (fromIntegral k :: Word32))
    _ -> Nothing

withNumScalar ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Num a, Show a) => r) ->
  r
withNumScalar fb k =
  case ( eqT @a @Double,
         eqT @a @Float,
         eqT @a @Int64,
         eqT @a @Int32,
         eqT @a @Word64,
         eqT @a @Word32
       ) of
    (Just Refl, _, _, _, _, _) -> k
    (_, Just Refl, _, _, _, _) -> k
    (_, _, Just Refl, _, _, _) -> k
    (_, _, _, Just Refl, _, _) -> k
    (_, _, _, _, Just Refl, _) -> k
    (_, _, _, _, _, Just Refl) -> k
    _ -> fb

-- | Check whether an expression is trap-free / speculation-safe (matching
-- 'DagWalk.unOpSpecSafe' / 'binOpSpecSafe' and 'RefEval' trap semantics:
-- allows literals, vars, ordinals, closed table loads, Levi-Civita prims,
-- and safe arithmetic/transcendentals; rejects div, log, sqrt, ST ops).
exprIsSpecSafe :: forall n a. RawExpr n a -> Bool
exprIsSpecSafe = go (24 :: Int)
  where
    go :: forall m b. Int -> RawExpr m b -> Bool
    go !d _ | d <= 0 = False
    go !d e = case e of
      ELit {} -> True
      EScalarVar {} -> True
      EOrd _ ix -> goIx (d - 1) ix
      EShapeSize {} -> True
      EUnOp _ op x -> unOpSpecSafe op && go (d - 1) x
      EBinOp _ op x y -> binOpSpecSafe op && go (d - 1) x && go (d - 1) y
      ECmp _ _ x y -> go (d - 1) x && go (d - 1) y
      ESelect _ c t f -> go (d - 1) c && go (d - 1) t && go (d - 1) f
      EIf _ c t f -> go (d - 1) c && go (d - 1) t && go (d - 1) f
      ELet _ _ r b -> go (d - 1) r && go (d - 1) b
      ECast _ x -> go (d - 1) x
      ERealPart _ x -> go (d - 1) x
      EImagPart _ x -> go (d - 1) x
      EMkComplex _ r i -> go (d - 1) r && go (d - 1) i
      EIndex _ _ ix -> goIx (d - 1) ix
      EScalarPrim _ spec args ->
        isJust (lookupPrimAttr leviCivitaDimAttrKey (spAttrs spec)) && goH (d - 1) args
      EAnnotate _ _ x -> go (d - 1) x
      _ -> False

    goH :: forall m ts. Int -> HExprArgs m ts -> Bool
    goH _ HANil = True
    goH !d (HACons e rest) = go d e && goH d rest

    goIx :: forall m k. Int -> RawIx m k -> Bool
    goIx !d _ | d <= 0 = False
    goIx !d ix = case ix of
      RIxVar {} -> True
      RIxConst {} -> True
      RIxPair a b -> goIx (d - 1) a && goIx (d - 1) b
      RIxFst p -> goIx (d - 1) p
      RIxSnd p -> goIx (d - 1) p
      RIxInL _ a -> goIx (d - 1) a
      RIxInR _ b -> goIx (d - 1) b
      RIxTag _ a -> goIx (d - 1) a
      RIxUntag a -> goIx (d - 1) a
      RIxApplyIso _ a -> goIx (d - 1) a
      RIxApplyPrism _ a -> goIx (d - 1) a
      RIxFromOrd _ e -> go (d - 1) e

exprMentionsIx :: Int -> RawExpr n a -> Bool
exprMentionsIx ixId = goE
  where
    goE :: forall m b. RawExpr m b -> Bool
    goE = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> goIx ix
      EShapeSize {} -> False
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ _ r b -> goE r || goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r || goE i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ b body -> binderId b /= ixId && goE body
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix b body -> goIx ix || (binderId b /= ixId && goE body)

    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e rest) = goE e || goH rest

    goIx :: forall m k. RawIx m k -> Bool
    goIx = \case
      RIxVar v _ -> nameId v == ixId
      RIxConst {} -> False
      RIxPair a b -> goIx a || goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e

--------------------------------------------------------------------------------
-- 5. Flattened Axis Ordinal Matching & Constraint Extraction
--------------------------------------------------------------------------------

-- | Compute the flat leaf axis index of @ix@ inside binder @targetVar@ of
-- shape @rootSh@ (returning @Just axIdx@ when @ix@ projects exactly leaf
-- @axIdx@ of @targetVar@).
matchLeafAxis :: Int -> SIx root -> RawIx n k -> Maybe Int
matchLeafAxis targetVar rootSh = goIx
  where
    -- Walk a chain of RIxFst / RIxSnd down to RIxVar targetVar, collecting
    -- the path from root to leaf.
    extractPath :: RawIx n m -> Maybe [Bool]
    extractPath = \case
      RIxVar v _ | nameId v == targetVar -> Just []
      RIxFst p -> (<> [False]) <$> extractPath p
      RIxSnd p -> (<> [True]) <$> extractPath p
      RIxTag _ a -> extractPath a
      RIxUntag a -> extractPath a
      _ -> Nothing

    pathOffset :: Int -> SIx m -> [Bool] -> Maybe Int
    pathOffset !off s [] =
      case s of
        SIxProd {} -> Nothing
        _ -> Just off
    pathOffset !off (SIxProd sa sb) (isR : rest)
      | not isR = pathOffset off sa rest
      | otherwise = pathOffset (off + length (flattenSIx sa)) sb rest
    pathOffset _ _ _ = Nothing

    goIx ix = do
      path <- extractPath ix
      pathOffset 0 rootSh path

-- | Match an 'Int64' expression as @ord(leafAxis) + constShift@, chasing
-- peeled 'ELet' scalar bindings when present.
matchAxisOrdShift ::
  Int ->
  SIx root ->
  IM.IntMap (RawExpr n Int64) ->
  RawExpr n Int64 ->
  Maybe (Int, Int64)
matchAxisOrdShift targetVar rootSh letEnv = go (8 :: Int)
  where
    go !d _ | d <= 0 = Nothing
    go !d e = case e of
      EOrd _ ix -> (\a -> (a, 0)) <$> matchLeafAxis targetVar rootSh ix
      EScalarVar _ v _ ->
        case IM.lookup (nameId v) letEnv of
          Just rhs -> go (d - 1) rhs
          Nothing -> Nothing
      EAnnotate _ _ x -> go (d - 1) x
      EBinOp _ BAdd x (ELit _ c) -> (\(ax, sh) -> (ax, sh + c)) <$> go (d - 1) x
      EBinOp _ BAdd (ELit _ c) y -> (\(ax, sh) -> (ax, sh + c)) <$> go (d - 1) y
      EBinOp _ BSub x (ELit _ c) -> (\(ax, sh) -> (ax, sh - c)) <$> go (d - 1) x
      _ -> Nothing

-- | Also match @ord(v) `quot` stride@ / @ord(v) `rem` stride@ when a 2D
-- product index was flattened to an ordinal. (Currently handled by matching
-- 'RIxFst'/'RIxSnd'; 'EOrd' on 'RIxFromOrd' unwraps automatically.)
matchInt64Const :: IM.IntMap (RawExpr n Int64) -> RawExpr n Int64 -> Maybe Int64
matchInt64Const letEnv = go (8 :: Int)
  where
    go !d _ | d <= 0 = Nothing
    go !d e = case e of
      ELit _ k -> Just k
      EOrd _ (RIxConst k _) -> Just (fromIntegral k)
      EScalarVar _ v _ -> IM.lookup (nameId v) letEnv >>= go (d - 1)
      EAnnotate _ _ x -> go (d - 1) x
      _ -> Nothing

-- | Atomic equality constraint over the flattened leaf axes of a target binder.
data AxisConstraint (n :: S)
  = -- | @ord(axA) == ord(axB) + shift@ (with @axA /= axB@).
    CAxisEq !Int !Int !Int64
  | -- | @ord(axA) == rhsExpr@ (where @rhsExpr@ does NOT mention @targetVar@).
    CExprEq !Int !(RawExpr n Int64)
  | -- | Unsatisfiable equality (e.g. @0 == 1@ or @ord(ax) == ord(ax) + 1@).
    CImpossible

-- | Split a boolean conjunction into atomic conditions.
splitAndConds :: IM.IntMap (RawExpr n Bool) -> RawExpr n Bool -> [RawExpr n Bool]
splitAndConds bEnv = go (12 :: Int)
  where
    go !d e | d <= 0 = [e]
    go !d e = case e of
      ELit _ True -> []
      EBinOp _ BAnd a b -> go (d - 1) a <> go (d - 1) b
      EScalarVar _ v _
        | Just rhs <- IM.lookup (nameId v) bEnv -> go (d - 1) rhs
      EAnnotate _ _ x -> go (d - 1) x
      other -> [other]

-- | Classify a single boolean condition into an 'AxisConstraint' (when it is
-- an equality constraining a leaf axis of @targetVar@), or @Left cond@ for a
-- residual guard.
classifyBoolCond ::
  Int ->
  SIx root ->
  IM.IntMap (RawExpr n Int64) ->
  RawExpr n Bool ->
  Either (RawExpr n Bool) (AxisConstraint n)
classifyBoolCond targetVar rootSh intEnv cond = case cond of
  ELit _ False -> Right CImpossible
  ECmp _ CEq (lhs :: RawExpr n c) rhs
    | Just Refl <- eqT @c @Int64 ->
        case (matchAxisOrdShift targetVar rootSh intEnv lhs, matchAxisOrdShift targetVar rootSh intEnv rhs) of
          (Just (a, sa), Just (b, sb))
            | a == b ->
                if sa == sb then Left (mkLit True) else Right CImpossible
            | otherwise ->
                -- ord(a) + sa == ord(b) + sb  <=>  ord(a) == ord(b) + (sb - sa)
                Right (CAxisEq a b (sb - sa))
          (Just (a, sa), Nothing)
            | not (exprMentionsIx targetVar rhs) ->
                let rhsAdj = if sa == 0 then rhs else mkBinOp BSub rhs (mkLit sa)
                 in Right (CExprEq a rhsAdj)
          (Nothing, Just (b, sb))
            | not (exprMentionsIx targetVar lhs) ->
                let lhsAdj = if sb == 0 then lhs else mkBinOp BSub lhs (mkLit sb)
                 in Right (CExprEq b lhsAdj)
          (Nothing, Nothing)
            | Just k1 <- matchInt64Const intEnv lhs,
              Just k2 <- matchInt64Const intEnv rhs ->
                if k1 == k2 then Left (mkLit True) else Right CImpossible
          _ -> Left cond
  _ -> Left cond

-- | Peel top-level zero-guarded 'ESelect' / 'EIf' and spec-safe Kronecker
-- products from an expression, returning:
-- @(equalityConstraints, residualGuards, unguardedBody)@.
-- Also tracks scalar 'ELet' bindings for 'Int64' / 'Bool' so CSE'd index
-- ordinals and conditions are recognized seamlessly.
peelZeroGuarded ::
  forall n root a.
  (TensorScalar a) =>
  Int ->
  SIx root ->
  RawExpr n a ->
  ([AxisConstraint n], [RawExpr n Bool], RawExpr n a)
peelZeroGuarded targetVar rootSh = go IM.empty IM.empty
  where
    -- Only peel ELets when the peeled let is NOT needed by the body (i.e. we
    -- stop peeling ELets as soon as we hit a non-Int64/Bool let, or keep
    -- Int64/Bool lets in scope ONLY for matching while reconstructing if needed).
    go ::
      IM.IntMap (RawExpr n Int64) ->
      IM.IntMap (RawExpr n Bool) ->
      RawExpr n a ->
      ([AxisConstraint n], [RawExpr n Bool], RawExpr n a)
    go intEnv bEnv expr = case expr of
      EAnnotate _ _ x -> go intEnv bEnv x
      ESelect _ c t f
        | isZeroLit f -> peelCond intEnv bEnv c t
        | isZeroLit t -> peelCond intEnv bEnv (negCond c) f
      EIf _ c t f
        | isZeroLit f -> peelCond intEnv bEnv c t
        | isZeroLit t -> peelCond intEnv bEnv (negCond c) f
      EBinOp _ BMul x y
        | Just (c, t) <- matchZeroGuardFactor x,
          exprIsSpecSafe y ->
            let (cs1, rs1, b1) = peelCond intEnv bEnv c (if isOneLit t then y else mkBinOp BMul t y)
             in (cs1, rs1, b1)
        | Just (c, t) <- matchZeroGuardFactor y,
          exprIsSpecSafe x ->
            let (cs1, rs1, b1) = peelCond intEnv bEnv c (if isOneLit t then x else mkBinOp BMul x t)
             in (cs1, rs1, b1)
      EUnOp _ UNeg inner ->
        let (cs, rs, b) = go intEnv bEnv inner
         in if null cs then ([], [], expr) else (cs, rs, mkUnOp UNeg b)
      _ -> ([], [], expr)

    peelCond ::
      IM.IntMap (RawExpr n Int64) ->
      IM.IntMap (RawExpr n Bool) ->
      RawExpr n Bool ->
      RawExpr n a ->
      ([AxisConstraint n], [RawExpr n Bool], RawExpr n a)
    peelCond intEnv bEnv c body =
      let atoms = splitAndConds bEnv c
          classified = map (classifyBoolCond targetVar rootSh intEnv) atoms
          eqsHere = [eqC | Right eqC <- classified]
          resHere = [r | Left r <- classified, not (isTrueLit r)]
          (eqsMore, resMore, bodyFinal) = go intEnv bEnv body
       in (eqsHere <> eqsMore, resHere <> resMore, bodyFinal)

    matchZeroGuardFactor :: RawExpr n a -> Maybe (RawExpr n Bool, RawExpr n a)
    matchZeroGuardFactor = \case
      ESelect _ c t f
        | isZeroLit f -> Just (c, t)
        | isZeroLit t -> Just (negCond c, f)
      EIf _ c t f
        | isZeroLit f -> Just (c, t)
        | isZeroLit t -> Just (negCond c, f)
      EAnnotate _ _ x -> matchZeroGuardFactor x
      _ -> Nothing

    negCond :: RawExpr n Bool -> RawExpr n Bool
    negCond = \case
      EUnOp _ UNot x -> x
      ECmp _ CNe a b -> mkCmp CEq a b
      ECmp _ CEq a b -> mkCmp CNe a b
      x -> mkUnOp UNot x

    isTrueLit :: RawExpr n Bool -> Bool
    isTrueLit (ELit _ True) = True
    isTrueLit _ = False

-- | Result of solving 'AxisConstraint's over a flattened @k@-axis domain @rootSh@.
data SolvedAxes (n :: S) (root :: IxKind) where
  SolvedImpossible :: SolvedAxes n root
  SolvedReduced ::
    { saParamShape :: !(SIx p),
      saBuildFullIx :: !(forall l. (DExt n l) => RawIx l p -> RawIx l root),
      saGuards :: !(forall l. (DExt n l) => RawIx l p -> [RawExpr l Bool])
    } ->
    SolvedAxes n root

-- | Solve a list of 'AxisConstraint's on the flattened axes of @rootSh@,
-- returning 'Just (SolvedReduced ...)' if at least one axis is eliminated (or
-- 'Just SolvedImpossible' if constraints are contradictory).
solveAxisConstraints ::
  forall n root.
  SIx root ->
  [AxisConstraint n] ->
  Maybe (SolvedAxes n root)
solveAxisConstraints rootSh constrs
  | any isImpossible constrs = Just SolvedImpossible
  | null constrs = Nothing
  | otherwise =
      let leaves = flattenSIx rootSh
          nAx = length leaves
          -- Union-find with affine offsets:
          -- parent[a] = (p, off) means ord(a) == ord(p) + off.
          -- pinned[root] = rhsExpr means ord(root) == rhsExpr.
          findRoot :: IM.IntMap (Int, Int64) -> Int -> (Int, Int64)
          findRoot par a =
            case IM.lookup a par of
              Nothing -> (a, 0)
              Just (p, off) ->
                let (r, offR) = findRoot par p
                 in (r, off + offR)

          step ::
            (IM.IntMap (Int, Int64), IM.IntMap (RawExpr n Int64), Bool) ->
            AxisConstraint n ->
            (IM.IntMap (Int, Int64), IM.IntMap (RawExpr n Int64), Bool)
          step st@(_, _, True) _ = st
          step (par, pin, False) CImpossible = (par, pin, True)
          step (par, pin, False) (CExprEq a rhs) =
            let (ra, offA) = findRoot par a
                -- ord(a) = ord(ra) + offA = rhs  =>  ord(ra) = rhs - offA
                rhsR = if offA == 0 then rhs else mkBinOp BSub rhs (mkLit offA)
             in case IM.lookup ra pin of
                  Nothing -> (par, IM.insert ra rhsR pin, False)
                  Just prevR
                    | rawExprDigest prevR == rawExprDigest rhsR -> (par, pin, False)
                    | Just k1 <- matchInt64Const IM.empty prevR,
                      Just k2 <- matchInt64Const IM.empty rhsR ->
                        if k1 == k2 then (par, pin, False) else (par, pin, True)
                    | otherwise -> (par, pin, False)
          step (par, pin, False) (CAxisEq a b sh) =
            -- ord(a) == ord(b) + sh
            let (ra, offA) = findRoot par a
                (rb, offB) = findRoot par b
                -- ord(ra) + offA == ord(rb) + offB + sh  =>  ord(ra) == ord(rb) + (offB + sh - offA)
                rel = offB + sh - offA
             in if ra == rb
                  then (par, pin, rel /= 0)
                  else
                    -- Pick preferred representative: prefer smaller static size (for rectangular diagonals), else smaller axis index.
                    let prefA = preferRep leaves ra rb
                        (keep, elim, elimOff) =
                          if prefA
                            then (ra, rb, negate rel) -- ord(rb) = ord(ra) - rel
                            else (rb, ra, rel) -- ord(ra) = ord(rb) + rel
                        par' = IM.insert elim (keep, elimOff) par
                     in case (IM.lookup keep pin, IM.lookup elim pin) of
                          (Just _, Just _) -> (par', pin, False)
                          (Nothing, Just rhsE) ->
                            -- ord(elim) = ord(keep) + elimOff = rhsE => ord(keep) = rhsE - elimOff
                            let rhsK = if elimOff == 0 then rhsE else mkBinOp BSub rhsE (mkLit elimOff)
                             in (par', IM.insert keep rhsK (IM.delete elim pin), False)
                          _ -> (par', pin, False)

          (parFin, pinFin, impossible) = foldl' step (IM.empty, IM.empty, False) constrs
       in if impossible
            then Just SolvedImpossible
            else
              let -- Surviving free parameter axes: roots that are NOT pinned
                  freeRoots =
                    [ ax
                      | ax <- [0 .. nAx - 1],
                        IM.notMember ax parFin,
                        IM.notMember ax pinFin
                    ]
               in if length freeRoots == nAx
                    then Nothing
                    else
                      let freeShapes = [leaves !! ax | ax <- freeRoots]
                          rootToParamPos = IM.fromList (zip freeRoots [0 :: Int ..])
                          -- Check static out-of-bounds for any pinned constant!
                          staticOOB =
                            any
                              ( \ax ->
                                  let (r, off) = findRoot parFin ax
                                   in case (leaves !! ax, IM.lookup r pinFin) of
                                        (SomeSIx shAx, Just rhsR)
                                          | Just nS <- sixStaticSize shAx,
                                            Just k <- matchInt64Const IM.empty rhsR ->
                                              let v = k + off
                                               in v < 0 || v >= fromIntegral nS
                                        _ -> False
                              )
                              [0 .. nAx - 1]
                       in if staticOOB
                            then Just SolvedImpossible
                            else case rebuildProdSIx freeShapes of
                              SomeSIx pSh ->
                                Just $
                                  SolvedReduced
                                    { saParamShape = pSh,
                                      saBuildFullIx = \pIx ->
                                        let pLeaves = if null freeRoots then [] else splitFlatIx pSh pIx
                                            mkLeaf ax =
                                              case leaves !! ax of
                                                SomeSIx shAx ->
                                                  let (r, off) = findRoot parFin ax
                                                   in case IM.lookup r pinFin of
                                                        Just rhsR ->
                                                          let rhsS = sinkExpr rhsR
                                                              ordE = addOff rhsS off
                                                           in SomeRawIx (ordToIx shAx ordE)
                                                        Nothing ->
                                                          let pos = rootToParamPos IM.! r
                                                           in case pLeaves !! pos of
                                                                SomeRawIx pLeaf ->
                                                                  case (off == 0, eqSIx (rawIxShape pLeaf) shAx) of
                                                                    (True, Just Refl) -> SomeRawIx pLeaf
                                                                    _ -> SomeRawIx (ordToIx shAx (addOff (mkOrd pLeaf) off))
                                            allLeaves = map mkLeaf [0 .. nAx - 1]
                                         in case rebuildShapeIx rootSh allLeaves of
                                              Just fullIx -> fullIx
                                              Nothing -> error "SparseIndex.solveAxisConstraints: shape mismatch rebuilding full RawIx",
                                      saGuards = \pIx ->
                                        let pLeaves = if null freeRoots then [] else splitFlatIx pSh pIx
                                            guardFor ax =
                                              case leaves !! ax of
                                                SomeSIx shAx ->
                                                  let (r, off) = findRoot parFin ax
                                                   in case IM.lookup r pinFin of
                                                        Just rhsR ->
                                                          let rhsS = sinkExpr rhsR
                                                              ordE = addOff rhsS off
                                                           in boundsGuardsFor shAx ordE
                                                        Nothing ->
                                                          let pos = rootToParamPos IM.! r
                                                           in case pLeaves !! pos of
                                                                SomeRawIx pLeaf ->
                                                                  let shSrc = rawIxShape pLeaf
                                                                   in if off == 0 && isJust (eqSIx shSrc shAx)
                                                                        then []
                                                                        else
                                                                          let pOrd = mkOrd pLeaf
                                                                              ordE = addOff pOrd off
                                                                              needLo = off < 0
                                                                              needHi =
                                                                                case (sixStaticSize shSrc, sixStaticSize shAx) of
                                                                                  (Just nS, Just nD) -> fromIntegral nS - 1 + off >= fromIntegral nD
                                                                                  _ -> True
                                                                           in [mkCmp CGe ordE (mkLit 0) | needLo]
                                                                                <> [mkCmp CLt ordE (mkShapeSize shAx) | needHi]
                                         in concatMap guardFor [0 .. nAx - 1]
                                    }
  where
    isImpossible CImpossible = True
    isImpossible _ = False

    preferRep :: [SomeSIx] -> Int -> Int -> Bool
    preferRep ls a b =
      case (ls !! a, ls !! b) of
        (SomeSIx sa, SomeSIx sb) ->
          case (sixStaticSize sa, sixStaticSize sb) of
            (Just na, Just nb) | na /= nb -> na < nb
            _ -> a < b

    addOff :: RawExpr m Int64 -> Int64 -> RawExpr m Int64
    addOff e 0 = e
    addOff e k
      | k > 0 = mkBinOp BAdd e (mkLit k)
      | otherwise = mkBinOp BSub e (mkLit (negate k))

    ordToIx :: SIx k -> RawExpr m Int64 -> RawIx m k
    ordToIx sh = \case
      EOrd _ inner | Just Refl <- eqSIx (rawIxShape inner) sh -> inner
      ELit _ k -> RIxConst (fromIntegral k) sh
      e -> RIxFromOrd sh e

    boundsGuardsFor :: SIx k -> RawExpr m Int64 -> [RawExpr m Bool]
    boundsGuardsFor sh ordE = case ordE of
      EOrd _ inner | Just Refl <- eqSIx (rawIxShape inner) sh -> []
      EOrd _ inner
        | Just nIn <- sixStaticSize (rawIxShape inner),
          Just nDst <- sixStaticSize sh,
          nIn <= nDst ->
            []
      ELit _ k
        | Just nDst <- sixStaticSize sh,
          k >= 0 && k < fromIntegral nDst ->
            []
      _ -> [mkCmp CGe ordE (mkLit 0), mkCmp CLt ordE (mkShapeSize sh)]

--------------------------------------------------------------------------------
-- 6. Levi-Civita Extraction & Closed-Form `EReduce` Expansion
--------------------------------------------------------------------------------

-- | Extract all multiplicative 'matchLeviCivitaPrim' factors from a product tree,
-- returning @(leviCivitas, remainingFactors)@.
extractProductFactors ::
  forall n a.
  (TensorScalar a) =>
  RawExpr n a ->
  ([(Int, [RawExpr n Int64])], [RawExpr n a])
extractProductFactors = go
  where
    go :: RawExpr n a -> ([(Int, [RawExpr n Int64])], [RawExpr n a])
    go expr = case expr of
      EAnnotate _ _ x -> go x
      EBinOp _ BMul x y ->
        let (l1, r1) = go x
            (l2, r2) = go y
         in (l1 <> l2, r1 <> r2)
      _ | Just lc <- matchLeviCivitaPrim expr -> ([lc], [])
      _ -> ([], [expr])

rebuildProduct ::
  forall n a.
  (TensorScalar a, Num a, Show a) =>
  [RawExpr n a] ->
  RawExpr n a
rebuildProduct [] = mkLit 1
rebuildProduct [x] = x
rebuildProduct (x : xs) = foldl' (mkBinOp BMul) x xs

-- | Check whether a 'RawExpr' inside an 'EReduce' over @b@ of shape @sh@
-- contains a dimension-reducing Kronecker or Levi-Civita constraint.
exprHasDimReducingConstraint ::
  forall n a sh.
  (TensorScalar a) =>
  Int ->
  SIx sh ->
  RawExpr n a ->
  Bool
exprHasDimReducingConstraint bId sh expr =
  let (cs, _, _) = peelZeroGuarded bId sh expr
      (lcs, _) = extractProductFactors expr
      hasLCOnRed =
        any
          (\(_, args) -> any (exprMentionsIx bId) args)
          lcs
   in not (null cs) || hasLCOnRed

-- | Check whether an expression references a specific scalar variable ID.
exprMentionsScId :: forall m b. Int -> RawExpr m b -> Bool
exprMentionsScId scId = goE
  where
    goE :: forall s c. RawExpr s c -> Bool
    goE = \case
      EScalarVar _ v _ -> nameId v == scId
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ b r bd -> goE r || (binderId b /= scId && goE bd)
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r || goE i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ bd -> goE bd
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix _ bd -> goIx ix || goE bd
      _ -> False
    goH :: forall s ts. HExprArgs s ts -> Bool
    goH HANil = False
    goH (HACons e r) = goE e || goH r
    goIx :: forall s k. RawIx s k -> Bool
    goIx = \case
      RIxPair a b -> goIx a || goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> False

-- | Distribute products over additive Kronecker/Levi-Civita summands (and push
-- outer CSE 'ELet's into only the summands that reference them) inside an
-- additive 'EReduce' over @(bId, sh)@.
--
-- For example:
-- @sum_j (let d = x!i - x!j in (exp(-0.5*d*d) + sn2 * delta_{i,j}) * v!j)@
-- rewrites to:
-- @(let d = x!i - x!j in exp(-0.5*d*d) * v!j) + (sn2 * delta_{i,j} * v!j)@
-- so 'EReduce' distributes over '+' and collapses the diagonal term to @sn2 * v!i@!
distributeSparseAddInReduce ::
  forall n sh a.
  (TensorScalar a) =>
  Int ->
  SIx sh ->
  RawExpr n a ->
  Maybe (RawExpr n a)
distributeSparseAddInReduce bId sh = go
  where
    wrapIfUsed ::
      forall m m1 c.
      (TensorScalar c) =>
      NameBinder ScR m m1 ->
      RawExpr m c ->
      RawExpr m1 a ->
      RawExpr m a
    wrapIfUsed lb rhs z =
      if exprMentionsScId (binderId lb) z
        then mkLet lb rhs z
        else unsafeCoerce z

    splitAdd :: forall m. RawExpr m a -> Maybe (ScalarBinOp a, RawExpr m a, RawExpr m a)
    splitAdd = \case
      EBinOp _ BAdd x y -> Just (BAdd, x, y)
      EBinOp _ BSub x y -> Just (BSub, x, y)
      EAnnotate _ _ e -> splitAdd e
      ELet _ lb rhs inner ->
        case splitAdd inner of
          Just (op, x, y) ->
            Just (op, wrapIfUsed lb rhs x, wrapIfUsed lb rhs y)
          Nothing -> Nothing
      _ -> Nothing

    hasSparseSplit :: forall m. RawExpr m a -> RawExpr m a -> Bool
    hasSparseSplit x y =
      exprHasDimReducingConstraint bId sh x || exprHasDimReducingConstraint bId sh y

    go :: forall m. RawExpr m a -> Maybe (RawExpr m a)
    go expr = case expr of
      EAnnotate _ _ x -> go x
      ELet _ lb rhs inner ->
        case splitAdd inner of
          Just (op, x, y) | hasSparseSplit x y ->
            Just (mkBinOp op (wrapIfUsed lb rhs x) (wrapIfUsed lb rhs y))
          _ ->
            case go inner of
              Just inner' ->
                case splitAdd inner' of
                  Just (op, x, y) -> Just (mkBinOp op (wrapIfUsed lb rhs x) (wrapIfUsed lb rhs y))
                  Nothing -> Just (mkLet lb rhs inner')
              Nothing -> Nothing
      EBinOp _ BMul lhs rhs ->
        case splitAdd lhs of
          Just (op, a1, a2)
            | exprIsSpecSafe rhs,
              hasSparseSplit a1 a2 ->
                Just (mkBinOp op (mkBinOp BMul a1 rhs) (mkBinOp BMul a2 rhs))
          _ ->
            case splitAdd rhs of
              Just (op, b1, b2)
                | exprIsSpecSafe lhs,
                  hasSparseSplit b1 b2 ->
                    Just (mkBinOp op (mkBinOp BMul lhs b1) (mkBinOp BMul lhs b2))
              _ ->
                case go lhs of
                  Just lhs' | exprIsSpecSafe rhs ->
                    case splitAdd lhs' of
                      Just (op, a1, a2) -> Just (mkBinOp op (mkBinOp BMul a1 rhs) (mkBinOp BMul a2 rhs))
                      Nothing -> Just (mkBinOp BMul lhs' rhs)
                  _ ->
                    case go rhs of
                      Just rhs' | exprIsSpecSafe lhs ->
                        case splitAdd rhs' of
                          Just (op, b1, b2) -> Just (mkBinOp op (mkBinOp BMul lhs b1) (mkBinOp BMul lhs b2))
                          Nothing -> Just (mkBinOp BMul lhs rhs')
                      _ -> Nothing
      EUnOp _ UNeg inner ->
        case splitAdd inner of
          Just (op, x, y) | hasSparseSplit x y ->
            Just (mkBinOp op (mkUnOp UNeg x) (mkUnOp UNeg y))
          _ ->
            case go inner of
              Just inner' ->
                case splitAdd inner' of
                  Just (op, x, y) -> Just (mkBinOp op (mkUnOp UNeg x) (mkUnOp UNeg y))
                  Nothing -> Just (mkUnOp UNeg inner')
              Nothing -> Nothing
      _ -> Nothing

-- | Try to algebraically simplify an 'EReduce' using Kronecker-delta
-- unification and $d$-dimensional Levi-Civita elimination.
--
-- Handles:
-- * Kronecker equality unification (@sum_{i,j} delta_{i,j} f(i,j) -> sum_i f(i,i)@),
-- * Free/outer index elimination (@sum_j delta_{i,j} f(i,j) -> f(i,i)@),
-- * Shifted/affine equalities (@sum_{i,j} delta_{i, j+c} f(i,j)@),
-- * Generalized epsilon-delta contraction (@sum_k eps_{ijk} eps_{lmk} -> delta_{il} delta_{jm} - delta_{im} delta_{jl}@),
-- * Exact $d!$ permutation expansion when all $d$ Levi-Civita indices are summed,
-- * Zero-loop closed-form 2D (@1@ term) & 3D (@2@ cyclic terms) Levi-Civita contractions,
-- * Exact $q!$ complement-permutation expansion for general $d \le 5$ (e.g. 4D Hodge dual!).
simplifyReduceSparse ::
  forall n l sh a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  MonoidSpec a ->
  SIx sh ->
  NameBinder IxR n l ->
  RawExpr l a ->
  Maybe (RawExpr n a)
simplifyReduceSparse sc mon sh b@(Binder bVar) body
  | msFastKind mon /= MonoidFastAdd = Nothing
  | otherwise =
      withDistinctExt (binderExt b) $
        let scL = extendScope sc b
            bId = nameId bVar
         in case tryKroneckerReduce sc scL mon sh b bId body of
              Just res -> Just res
              Nothing -> tryLeviCivitaReduce sc scL mon sh b bId body

tryKroneckerReduce ::
  forall n l sh a.
  (Distinct n, Distinct l, DExt n l, TensorScalar a) =>
  Scope n ->
  Scope l ->
  MonoidSpec a ->
  SIx sh ->
  NameBinder IxR n l ->
  Int ->
  RawExpr l a ->
  Maybe (RawExpr n a)
tryKroneckerReduce sc _scL mon sh b bId body =
  let (cs, resConds, bodyCore) = peelZeroGuarded bId sh body
   in case solveAxisConstraints sh cs of
        Nothing -> Nothing
        Just SolvedImpossible -> mkZeroExpr @n @a
        Just (SolvedReduced pSh buildFull guardsFn) ->
          case pSh of
            -- All reduction axes eliminated! (O(N) -> O(1)!)
            SIxUnit ->
              let unitIx :: RawIx l IxUnit
                  unitIx = RIxConst 0 SIxUnit
                  -- buildFull & guardsFn only mention expressions closed w.r.t. bVar,
                  -- so strengthening from scope l to scope n is safe!
                  (fullIxN, guardsN) =
                    case dExtRefl @l of
                      Ext -> (unsafeCoerce (buildFull unitIx) :: RawIx n sh, unsafeCoerce (guardsFn unitIx) :: [RawExpr n Bool])
                  subBodyN = substSingleIx sc b fullIxN bodyCore
                  subResN = map (substSingleIx sc b fullIxN) resConds
                  guarded = wrapIfZero (guardsN <> subResN) subBodyN
               in Just guarded
            -- Reduced to strictly smaller parameter shape pSh!
            _ ->
              Just $
                withFresh sc $ \bP scP ->
                  let pIx = RIxVar (nameOf bP) pSh
                      fullIxP = buildFullInP pIx
                      guardsP = guardsInP pIx
                      sub = extendSubSubstIx b fullIxP (sinkSub (idSub @n))
                      bodyP = substExpr scP sub bodyCore
                      resP = map (substExpr scP sub) resConds
                      guardedP = wrapIfZero (guardsP <> resP) bodyP
                   in mkReduce mon pSh bP guardedP
  where
    buildFullInP :: forall lP p0. (DExt n lP) => RawIx lP p0 -> RawIx lP sh
    buildFullInP pIx =
      case (unsafeCoerce (Ext @VoidS @VoidS) :: ExtEvidence l lP) of
        Ext ->
          case solveAxisConstraints sh (fst3 (peelZeroGuarded bId sh body)) of
            Just (SolvedReduced pSh' bf _) ->
              case eqSIx (rawIxShape pIx) pSh' of
                Just Refl -> bf pIx
                Nothing -> error "SparseIndex.tryKroneckerReduce: shape mismatch"
            _ -> error "SparseIndex.tryKroneckerReduce: unreachable"

    guardsInP :: forall lP p0. (DExt n lP) => RawIx lP p0 -> [RawExpr lP Bool]
    guardsInP pIx =
      case (unsafeCoerce (Ext @VoidS @VoidS) :: ExtEvidence l lP) of
        Ext ->
          case solveAxisConstraints sh (fst3 (peelZeroGuarded bId sh body)) of
            Just (SolvedReduced pSh' _ gf) ->
              case eqSIx (rawIxShape pIx) pSh' of
                Just Refl -> gf pIx
                Nothing -> []
            _ -> []

    fst3 (x, _, _) = x

    wrapIfZero :: forall m. [RawExpr m Bool] -> RawExpr m a -> RawExpr m a
    wrapIfZero [] e = e
    wrapIfZero gs e =
      case mkZeroExpr @m @a of
        Just z ->
          let cond = foldr1 (mkBinOp BAnd) gs
           in mkIf cond e z
        Nothing -> e

-- | Simplify Levi-Civita symbols inside an additive 'EReduce'.
tryLeviCivitaReduce ::
  forall n l sh a.
  (Distinct n, Distinct l, DExt n l, TensorScalar a) =>
  Scope n ->
  Scope l ->
  MonoidSpec a ->
  SIx sh ->
  NameBinder IxR n l ->
  Int ->
  RawExpr l a ->
  Maybe (RawExpr n a)
tryLeviCivitaReduce sc _scL mon sh b bId body =
  withNumScalar @a Nothing $
    let (lcs, remFactors) = extractProductFactors body
     in if null lcs
          then Nothing
          else
            let leaves = flattenSIx sh
                -- 1. Check duplicate-argument annihilation
                hasDup = any (\(_, args) -> length (nub (map rawExprDigest args)) /= length args) lcs
             in if hasDup
                  then Just (mkLit 0)
                  else
                    -- 2. Try Epsilon-Delta identity on any pair of Levi-Civitas sharing exclusively-contracted axes
                    case tryEpsDeltaInReduce sc mon sh b bId leaves lcs remFactors of
                      Just res -> Just res
                      Nothing ->
                        -- 3. Try single Levi-Civita exact permutation / closed-form elimination
                        trySingleLCInReduce sc mon sh b bId leaves lcs remFactors

tryEpsDeltaInReduce ::
  forall n l sh a.
  (Distinct n, Distinct l, DExt n l, TensorScalar a, Num a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx sh ->
  NameBinder IxR n l ->
  Int ->
  [SomeSIx] ->
  [(Int, [RawExpr l Int64])] ->
  [RawExpr l a] ->
  Maybe (RawExpr n a)
tryEpsDeltaInReduce _sc mon sh b bId leaves lcs remFactors =
  let -- Assign each argument of every Levi-Civita a synthetic label:
      -- Reduction leaf axis ax (with shift 0) -> Left ax
      -- Any other expression -> Right exprDigest
      argToAxis :: RawExpr l Int64 -> Maybe Int
      argToAxis e =
        case matchAxisOrdShift bId sh IM.empty e of
          Just (ax, 0) -> Just ax
          _ -> Nothing

      -- Reduction axes mentioned in remFactors cannot be exclusively contracted!
      remAxes :: IS.IntSet
      remAxes = IS.fromList [ax | ax <- [0 .. length leaves - 1], any (exprMentionsLeafAxis bId sh ax) remFactors]

      indexed = zip [0 :: Int ..] lcs
      cands =
        [ (i, j, d1, args1, args2, sharedAxes)
          | (i, (d1, args1)) <- indexed,
            (j, (d2, args2)) <- indexed,
            i < j,
            d1 == d2,
            d1 >= 2 && d1 <= 5,
            let ax1 = [ax | Just ax <- map argToAxis args1]
                ax2 = [ax | Just ax <- map argToAxis args2]
                otherLcAxes =
                  IS.fromList
                    [ ax
                      | (k, (_, argsK)) <- indexed,
                        k /= i && k /= j,
                        Just ax <- map argToAxis argsK
                    ]
                forbid = IS.union remAxes otherLcAxes
                sharedAxes =
                  nub
                    [ ax
                      | ax <- ax1,
                        ax `elem` ax2,
                        not (IS.member ax forbid),
                        case leaves !! ax of
                          SomeSIx s -> sixStaticSize s == Just d1
                    ],
            not (null sharedAxes)
        ]
   in case sortOn (\(_, _, _, _, _, s) -> negate (length s)) cands of
        [] -> Nothing
        ((i, j, d, args1, args2, sharedAxes) : _) ->
          -- Map each unique argument expression in args1 ++ args2 to an Int tag
          let allArgs = args1 <> args2
              tagTable = Map.toList (Map.fromList [(rawExprDigest e, e) | e <- allArgs])
              digToTag = Map.fromList (zip (map fst tagTable) [0 :: Int ..])
              tagToExpr = IM.fromList (zip [0 :: Int ..] (map snd tagTable))
              ls1 = map (\e -> digToTag Map.! rawExprDigest e) args1
              ls2 = map (\e -> digToTag Map.! rawExprDigest e) args2
              sharedTags =
                [ digToTag Map.! rawExprDigest e
                  | ax <- sharedAxes,
                    e <- args1,
                    argToAxis e == Just ax
                ]
           in case epsilonDeltaExpand d ls1 ls2 (nub sharedTags) of
                Nothing -> Nothing
                Just (coeff, subTerms) ->
                  let otherLCs = [mkLeviCivitaPrim dK argsK | (k, (dK, argsK)) <- indexed, k /= i && k /= j]
                      remBody = rebuildProduct (otherLCs <> remFactors)
                      -- Note: the sharedAxes are summed out by epsilonDeltaExpand, so divide
                      -- out their redundant reduction factor by pinning them to 0!
                      pinShared =
                        [ case splitFlatIx sh (RIxVar (nameOf b) sh) !! ax of
                            SomeRawIx leafIx -> mkCmp CEq (mkOrd leafIx) (mkLit 0)
                          | ax <- sharedAxes
                        ]
                      mkSubTerm (sgn, eqPairs) =
                        let eqConds = [mkCmp CEq (tagToExpr IM.! tA) (tagToExpr IM.! tB) | (tA, tB) <- eqPairs]
                            allConds = pinShared <> eqConds
                            scale = coeff * sgn
                            scaledBody =
                              if scale == 1
                                then remBody
                                else
                                  if scale == -1
                                    then mkUnOp UNeg remBody
                                    else mkBinOp BMul (mkLit (fromIntegral scale)) remBody
                            guarded =
                              if null allConds
                                then scaledBody
                                else mkIf (foldr1 (mkBinOp BAnd) allConds) scaledBody (mkLit 0)
                         in mkReduce mon sh b guarded
                   in Just (foldl1 (mkBinOp BAdd) (map mkSubTerm subTerms))

-- | Check whether a leaf axis @ax@ of binder @bId@ is referenced by @expr@.
-- Conservative: returns True if @bId@ is referenced in a way that isn't
-- exclusively other leaf axes.
exprMentionsLeafAxis :: Int -> SIx sh -> Int -> RawExpr n a -> Bool
exprMentionsLeafAxis bId sh targetAx = goE
  where
    goE :: forall m b. RawExpr m b -> Bool
    goE = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> goIx ix
      EShapeSize {} -> False
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ _ r b -> goE r || goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r || goE i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ b body -> binderId b /= bId && goE body
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix b body -> goIx ix || (binderId b /= bId && goE body)

    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e rest) = goE e || goH rest

    goIx :: forall m k. RawIx m k -> Bool
    goIx ix =
      case matchLeafAxis bId sh ix of
        Just ax -> ax == targetAx
        Nothing -> case ix of
          RIxVar v _ -> nameId v == bId
          RIxConst {} -> False
          RIxPair a b -> goIx a || goIx b
          RIxFst p -> goIx p
          RIxSnd p -> goIx p
          RIxInL _ a -> goIx a
          RIxInR _ b -> goIx b
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso _ a -> goIx a
          RIxApplyPrism _ a -> goIx a
          RIxFromOrd _ e -> goE e

trySingleLCInReduce ::
  forall n l sh a.
  (Distinct n, Distinct l, DExt n l, TensorScalar a, Num a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx sh ->
  NameBinder IxR n l ->
  Int ->
  [SomeSIx] ->
  [(Int, [RawExpr l Int64])] ->
  [RawExpr l a] ->
  Maybe (RawExpr n a)
trySingleLCInReduce sc mon sh b bId leaves lcs remFactors =
  -- Pick the first Levi-Civita of dim 2 <= d <= 5 that consumes >= 1 distinct
  -- leaf reduction axes of static size d, while its remaining p = d - q args
  -- do NOT depend on those q axes.
  let indexed = zip [0 :: Int ..] lcs
      findCand [] = Nothing
      findCand ((lcIdx, (d, args)) : rest)
        | d < 2 || d > 5 = findCand rest
        | otherwise =
            let classified =
                  [ (pos, arg, matchRedAx arg)
                    | (pos, arg) <- zip [0 :: Int ..] args
                  ]
                matchRedAx e =
                  case matchAxisOrdShift bId sh IM.empty e of
                    Just (ax, 0)
                      | SomeSIx sAx <- leaves !! ax,
                        sixStaticSize sAx == Just d ->
                          Just ax
                    _ -> Nothing
                redSlots = [(pos, ax) | (pos, _, Just ax) <- classified]
                freeSlots = [(pos, arg) | (pos, arg, Nothing) <- classified]
                redAxIds = map snd redSlots
                redAxSet = IS.fromList redAxIds
                freeOk = all (\(_, arg) -> all (\ax -> not (exprMentionsLeafAxis bId sh ax arg)) redAxIds) freeSlots
             in if not (null redSlots) && length (nub redAxIds) == length redAxIds && freeOk
                  then Just (lcIdx, d, redSlots, freeSlots, redAxSet)
                  else findCand rest
   in case findCand indexed of
        Nothing -> Nothing
        Just (lcIdx, d, redSlots, freeSlots, redAxSet) ->
          let otherLCs = [mkLeviCivitaPrim dK argsK | (k, (dK, argsK)) <- indexed, k /= lcIdx]
              remBody = rebuildProduct (otherLCs <> remFactors)
              p = length freeSlots
              q = length redSlots
              nAx = length leaves
              keptAxes = [ax | ax <- [0 .. nAx - 1], not (IS.member ax redAxSet)]
              keptShapes = [leaves !! ax | ax <- keptAxes]
              keptPosMap = IM.fromList (zip keptAxes [0 :: Int ..])
              -- Parity of moving freeSlots followed by redSlots into original positions [0..d-1]
              slotOrder = map fst freeSlots <> map fst redSlots
              orderSign =
                let invs = length [(x, y) | (i, x) <- zip [0 :: Int ..] slotOrder, (j, y) <- zip [0 :: Int ..] slotOrder, i < j, x > y]
                 in if even invs then 1 else -1

              -- Build full RawIx for scope m given kept-axis leaves and a map from redAxis -> RawExpr m Int64
              buildFullWith ::
                forall m.
                [SomeRawIx m] ->
                IM.IntMap (RawExpr m Int64) ->
                RawIx m sh
              buildFullWith kLeaves redMap =
                let mkL ax =
                      case leaves !! ax of
                        SomeSIx sAx ->
                          case IM.lookup ax redMap of
                            Just ordE -> SomeRawIx (ordToIxM sAx ordE)
                            Nothing -> kLeaves !! (keptPosMap IM.! ax)
                 in case rebuildShapeIx sh (map mkL [0 .. nAx - 1]) of
                      Just fullIx -> fullIx
                      Nothing -> error "SparseIndex.trySingleLCInReduce: shape mismatch"

              ordToIxM :: SIx k -> RawExpr m Int64 -> RawIx m k
              ordToIxM sAx (ELit _ k) = RIxConst (fromIntegral k) sAx
              ordToIxM sAx e = RIxFromOrd sAx e

              applySign :: Int -> RawExpr m a -> RawExpr m a
              applySign s e
                | s == 1 = e
                | s == -1 = mkUnOp UNeg e
                | otherwise = mkBinOp BMul (mkLit (fromIntegral s)) e

              -- Given a scope scM and kept-axis leaves kLeaves (and a substitution for
              -- freeSlots into scope m), expand the q summed axes into an exact sum!
              expandInScope ::
                forall m.
                (Distinct m, DExt n m) =>
                Scope m ->
                [SomeRawIx m] ->
                RawExpr m a
              expandInScope scM kLeaves =
                let -- Evaluate a body with redSlots bound to the given Int64 expressions
                    evalAt redExprs =
                      let redMap = IM.fromList (zip (map snd redSlots) redExprs)
                          fullIxM = buildFullWith kLeaves redMap
                          sub = extendSubSubstIx b fullIxM (sinkSub (idSub @n))
                       in substExpr scM sub remBody

                    -- Substitute freeSlot expressions into scope m (they don't depend on redSlots,
                    -- so substituting a dummy 0 for redSlots is exact!)
                    freeExprsM :: [RawExpr m Int64]
                    freeExprsM =
                      let dummyRed = IM.fromList [(ax, mkLit 0) | (_, ax) <- redSlots]
                          fullIxDummy = buildFullWith kLeaves dummyRed
                          sub = extendSubSubstIx b fullIxDummy (sinkSub (idSub @n))
                       in map (\(_, fArg) -> substExpr scM sub fArg) freeSlots
                 in case (d, p, q) of
                      -- Case 1: All d indices summed (p == 0, q == d): exact d! constant permutations!
                      (_, 0, _) ->
                        let terms =
                              [ applySign (orderSign * s) (evalAt (map (mkLit . fromIntegral) perm))
                                | (s, perm) <- allPermsWithSign d
                              ]
                         in foldl1 (mkBinOp BAdd) terms

                      -- Case 2: 2D (d == 2, p == 1, q == 1): 1 evaluation, zero loop!
                      (2, 1, 1) ->
                        let f0 = freeExprsM !! 0
                            c0 = mkBinOp BSub (mkLit 1) f0
                            val = evalAt [c0]
                            posV = applySign orderSign val
                            negV = applySign (negate orderSign) val
                         in mkSelect (mkCmp CEq f0 (mkLit 0)) posV negV

                      -- Case 3: 3D (d == 3, p == 1, q == 2): 2 cyclic evaluations, zero loop, zero division!
                      (3, 1, 2) ->
                        let f0 = freeExprsM !! 0
                            j1 = mkSelect (mkCmp CEq f0 (mkLit 2)) (mkLit 0) (mkBinOp BAdd f0 (mkLit 1))
                            j2 = mkSelect (mkCmp CEq f0 (mkLit 0)) (mkLit 2) (mkBinOp BSub f0 (mkLit 1))
                            t1 = evalAt [j1, j2]
                            t2 = evalAt [j2, j1]
                         in if orderSign == 1
                              then mkBinOp BSub t1 t2
                              else mkBinOp BSub t2 t1

                      -- Case 4: 4D Hodge dual (d == 4, p == 2, q == 2): 2 evaluations, zero loop!
                      (4, 2, 2) ->
                        let a0 = freeExprsM !! 0
                            a1 = freeExprsM !! 1
                            isLt = mkCmp CLt a0 a1
                            mn = mkSelect isLt a0 a1
                            mx = mkSelect isLt a1 a0
                            c0 = mkSelect (mkCmp CEq mn (mkLit 0)) (mkSelect (mkCmp CEq mx (mkLit 1)) (mkLit 2) (mkLit 1)) (mkLit 0)
                            c1 = mkSelect (mkCmp CEq mx (mkLit 3)) (mkSelect (mkCmp CEq mn (mkLit 2)) (mkLit 1) (mkLit 2)) (mkLit 3)
                            -- Parity of (a0, a1, c0, c1): even iff ((a0 > a1) + mn + mx - 1) is even
                            swapBit = mkSelect isLt (mkLit 0) (mkLit 1)
                            parSum = mkBinOp BAdd swapBit (mkBinOp BSub (mkBinOp BAdd mn mx) (mkLit 1))
                            isEvenPar = mkCmp CEq (mkBinOp BRem parSum (mkLit 2)) (mkLit 0)
                            t1 = evalAt [c0, c1]
                            t2 = evalAt [c1, c0]
                            diffPos = if orderSign == 1 then mkBinOp BSub t1 t2 else mkBinOp BSub t2 t1
                            diffNeg = mkUnOp UNeg diffPos
                            distinctCond = mkCmp CNe a0 a1
                         in mkIf distinctCond (mkSelect isEvenPar diffPos diffNeg) (mkLit 0)

                      -- Case 5: General 1 <= p < d <= 5: exact q! complement permutations!
                      _ ->
                        let -- Compute the q ascending complement indices c_0 < ... < c_{q-1}
                            -- in O(d * q) pure selects (no loop!).
                            compOrds = buildComplementOrds d freeExprsM
                            -- Pairwise distinctness guard for the p free indices
                            distConds =
                              [ mkCmp CNe (freeExprsM !! i) (freeExprsM !! j)
                                | i <- [0 .. p - 1],
                                  j <- [i + 1 .. p - 1]
                              ]
                            -- Exact sign of (freeExprsM ++ compOrds):
                            -- inv(freeExprsM) + sum(freeExprsM) - p*(p-1)/2 (mod 2)
                            invBits =
                              [ mkSelect (mkCmp CGt (freeExprsM !! i) (freeExprsM !! j)) (mkLit 1) (mkLit 0)
                                | i <- [0 .. p - 1],
                                  j <- [i + 1 .. p - 1]
                              ]
                            sumFree = foldl1 (mkBinOp BAdd) freeExprsM
                            invTotal = foldl' (mkBinOp BAdd) sumFree invBits
                            triOff = fromIntegral ((p * (p - 1)) `div` 2) :: Int64
                            parVal = mkBinOp BRem (mkBinOp BAdd (mkBinOp BSub invTotal (mkLit triOff)) (mkLit (fromIntegral (2 * d * d)))) (mkLit 2)
                            isEvenPar = mkCmp CEq parVal (mkLit 0)
                            qPerms = allPermsWithSign q
                            permTerms =
                              [ applySign (orderSign * s) (evalAt (map (compOrds !!) perm))
                                | (s, perm) <- qPerms
                              ]
                            posSum = foldl1 (mkBinOp BAdd) permTerms
                            signedSum = mkSelect isEvenPar posSum (mkUnOp UNeg posSum)
                         in if null distConds
                              then signedSum
                              else mkIf (foldr1 (mkBinOp BAnd) distConds) signedSum (mkLit 0)
           in case keptAxes of
                [] ->
                  case dExtRefl @n of
                    Ext -> Just (expandInScope sc [])
                _ ->
                  case rebuildProdSIx keptShapes of
                    SomeSIx keptSh ->
                      Just $
                        withFresh sc $ \bK scK ->
                          let kLeaves = splitFlatIx keptSh (RIxVar (nameOf bK) keptSh)
                           in mkReduce mon keptSh bK (expandInScope scK kLeaves)

-- | Compute the @q = d - length freeEs@ ascending complement values in @[0..d-1]@
-- using pure branch-free 'ESelect's (valid whenever @freeEs@ are pairwise distinct
-- in @[0..d-1]@).
buildComplementOrds :: Int -> [RawExpr m Int64] -> [RawExpr m Int64]
buildComplementOrds d freeEs =
  let q = d - length freeEs
      -- For each candidate v in 0..d-1, absent(v) = and_{f in freeEs} (f /= v).
      -- Rank of v among absent elements is r(v) = sum_{u < v} (if absent(u) then 1 else 0).
      -- Then comp[slot] = value v where absent(v) && r(v) == slot.
      absent v =
        let vE = mkLit (fromIntegral v :: Int64)
         in foldr1 (mkBinOp BAnd) [mkCmp CNe f vE | f <- freeEs]
      absFlags = [absent v | v <- [0 .. d - 1]]
      prefixRanks =
        scanl
          (\acc flag -> mkBinOp BAdd acc (mkSelect flag (mkLit 1) (mkLit 0)))
          (mkLit 0)
          absFlags
      mkSlot slot =
        let slotE = mkLit (fromIntegral slot :: Int64)
            step v fallback =
              let hit = mkBinOp BAnd (absFlags !! v) (mkCmp CEq (prefixRanks !! v) slotE)
               in mkSelect hit (mkLit (fromIntegral v :: Int64)) fallback
         in foldr step (mkLit 0) [0 .. d - 1]
   in [mkSlot s | s <- [0 .. q - 1]]

--------------------------------------------------------------------------------
-- 7. Pure-Sparse `NFor` Classification (for `NContract` & Consumer Inlining)
--------------------------------------------------------------------------------

-- | Recognized pure-sparse 'NFor' table (base is identically zero).
data PureSparseKind (a :: K.Type) where
  -- | Identity matrix @eyeTab@: @NFor (I x I) (i, j) (select (i == j) 1 0)@.
  PSKroneckerId :: PureSparseKind a
  -- | Scaled diagonal matrix @diagMatTab v@: @NFor (I x I) (i, j) (select (i == j) (v ! i) 0)@.
  PSKroneckerDiag :: !(RawNode VoidS i a) -> PureSparseKind a
  -- | Rank-@d@ Levi-Civita tensor @leviCivitaTab@: @NFor (Fin d)^d ix (eps ix)@.
  PSLeviCivita :: !Int -> PureSparseKind a

-- | Classify whether a closed 'NFor' node is a pure Kronecker identity,
-- diagonal matrix of a 1D tensor, or Levi-Civita tensor.
classifyPureSparseFor ::
  forall i a.
  (TensorScalar a) =>
  RawNode VoidS i a ->
  Maybe (PureSparseKind a)
classifyPureSparseFor = \case
  NFor _ sh@(SIxProd s1 s2) b@(Binder v) body
    | Just Refl <- eqSIx s1 s2 ->
        let bId = nameId v
            (cs, resConds, core) = peelZeroGuarded bId sh body
         in case (cs, resConds) of
              ([CAxisEq 0 1 0], []) -> matchDiagCore b sh s1 core
              ([CAxisEq 1 0 0], []) -> matchDiagCore b sh s1 core
              _ -> checkLC bId sh body
  NFor _ sh (Binder v) body -> checkLC (nameId v) sh body
  _ -> Nothing
  where
    matchDiagCore ::
      forall l i1.
      NameBinder IxR VoidS l ->
      SIx (IxProd i1 i1) ->
      SIx i1 ->
      RawExpr l a ->
      Maybe (PureSparseKind a)
    matchDiagCore b@(Binder v) sh s1 core
      | isOneLit core = Just PSKroneckerId
      | EIndex _ vecNode ix <- core,
        Just ax <- matchLeafAxis (nameId v) sh ix,
        ax == 0 || ax == 1,
        Just closedVec <- tryCloseNode vecNode,
        Just Refl <- eqSIx (rawNodeShape closedVec) s1 =
          Just (PSKroneckerDiag closedVec)
      | otherwise =
          -- General 1D diagonal expression (e.g. loop-invariant scalar @sn2@ or @f(i)@):
          -- substitute @(i, j) -> (i1, i1)@ into a closed 1D 'NFor s1' node!
          let diagNode :: RawNode VoidS i1 a
              diagNode =
                withFresh emptyScope $ \b1 sc1 ->
                  let ix1 = RIxVar (nameOf b1) s1
                      sub = extendSubSubstIx b (RIxPair ix1 ix1) (emptyVoidSub)
                   in mkFor s1 b1 (substExpr sc1 sub core)
           in Just (PSKroneckerDiag diagNode)

    checkLC :: Int -> SIx i -> RawExpr l a -> Maybe (PureSparseKind a)
    checkLC bId sh body =
      case matchLeviCivitaPrim body of
        Just (d, args)
          | length (flattenSIx sh) == d,
            all (\case SomeSIx s -> sixStaticSize s == Just d) (flattenSIx sh),
            Just axs <- traverse (\e -> case matchAxisOrdShift bId sh IM.empty e of Just (ax, 0) -> Just ax; _ -> Nothing) args,
            axs == [0 .. d - 1] ->
              Just (PSLeviCivita d)
        _ -> Nothing

-- | True when a closed 'RawNode' is a pure-sparse Kronecker or Levi-Civita table
-- that should be inlined into 'EReduce' or elementwise 'NFor' consumers.
isPureSparseForNode :: (TensorScalar a) => RawNode VoidS i a -> Bool
isPureSparseForNode = isJust . classifyPureSparseFor

-- | Split a closed 2D square 'NFor' of the form @dense(i, j) + diag(i) * delta_{i,j}@
-- (such as 'rbfKernelMatrix') into @(denseNode, diagNode)@ where @diagNode@ is a
-- pure-sparse diagonal 'NFor' recognized by 'classifyPureSparseFor'.
-- Used by 'NContract' to turn @matvec (K + sn2*I) v@ / @matmul (K + sn2*I) V@
-- into branch-free @matvec K v + sn2 * v@!
splitDensePlusDiagFor ::
  forall i a.
  (TensorScalar a) =>
  RawNode VoidS i a ->
  Maybe (RawNode VoidS i a, RawNode VoidS i a)
splitDensePlusDiagFor = \case
  NFor _ sh@(SIxProd s1 s2) b@(Binder v) body
    | Just Refl <- eqSIx s1 s2 ->
        withNumScalar @a Nothing $
          let bId = nameId v
              (denseBody, diagCores) = splitLets bId sh body
           in case diagCores of
                [] -> Nothing
                _ ->
                  let diagSum = foldl1 (mkBinOp BAdd) diagCores
                      iIx = RIxFst (RIxVar v sh)
                      jIx = RIxSnd (RIxVar v sh)
                      diagBody = mkSelect (mkCmp CEq (mkOrd iIx) (mkOrd jIx)) diagSum (mkLit 0)
                      denseIsZero = case mkZeroExpr @VoidS @a of
                        Just z -> rawExprDigest denseBody == rawExprDigest z
                        Nothing -> False
                   in if denseIsZero
                        then Nothing
                        else Just (mkFor sh b denseBody, mkFor sh b diagBody)
  _ -> Nothing
  where
    peelAdd :: forall m. (Num a) => RawExpr m a -> [RawExpr m a]
    peelAdd = \case
      EBinOp _ BAdd x y -> peelAdd x <> peelAdd y
      EBinOp _ BSub x y -> peelAdd x <> map (mkUnOp UNeg) (peelAdd y)
      EAnnotate _ _ x -> peelAdd x
      e -> [e]

    splitLets ::
      forall m i1.
      (Num a, Show a) =>
      Int ->
      SIx (IxProd i1 i1) ->
      RawExpr m a ->
      (RawExpr m a, [RawExpr m a])
    splitLets bId sh = \case
      ELet _ lb rhs inner ->
        let (dInner, diagInner) = splitLets bId sh inner
            -- Only keep diag terms that do NOT depend on the outer let binder lb
            -- (e.g. @d = x!i - x!j@ is only used by dense kVal, NOT by sn2*delta!)
            (diagIndep, diagDep) = partition (not . exprMentionsScId (binderId lb)) diagInner
         in if null diagIndep || not (null diagDep)
              then (mkLet lb rhs inner, [])
              else
                let denseOut =
                      if exprMentionsScId (binderId lb) dInner
                        then mkLet lb rhs dInner
                        else unsafeCoerce dInner
                 in (denseOut, map unsafeCoerce diagIndep)
      EAnnotate _ at inner ->
        let (dIn, diags) = splitLets bId sh inner
         in (mkAnnotateExpr at dIn, diags)
      expr ->
        let terms = peelAdd expr
            classifyT (ds, dcs) t =
              case peelZeroGuarded bId sh t of
                ([CAxisEq 0 1 0], [], core) -> (ds, core : dcs)
                ([CAxisEq 1 0 0], [], core) -> (ds, core : dcs)
                _ -> (t : ds, dcs)
            (denseRev, diagRev) = foldl' classifyT ([], []) terms
            denseExpr = case reverse denseRev of
              [] -> mkLit 0
              [d0] -> d0
              ds -> foldl1 (mkBinOp BAdd) ds
         in (denseExpr, reverse diagRev)

    partition :: (x -> Bool) -> [x] -> ([x], [x])
    partition p = foldr (\x (ts, fs) -> if p x then (x : ts, fs) else (ts, x : fs)) ([], [])

-- | True when a closed 2D 'NFor' over @(I x J)@ is a KeOps-style symbolic
-- kernel: every 'EIndex' inside its body reads at most the @I@ axis OR at most
-- the @J@ axis (NEVER both jointly — i.e., no materialized @I x J@ matrix read),
-- with at least one @I@-dependent read and at least one @J@-dependent read,
-- and no 'ERunSTScalar'/'EGuardedAffine'.
isSymbolicKernelFor ::
  forall i a.
  RawNode VoidS i a ->
  Bool
isSymbolicKernelFor = \case
  NFor _ (SIxProd _ _) (Binder v) body
    | not (isTopReduce body) ->
        let vId = nameId v
            (ok, hasI, hasJ) = scanExpr vId body
         in ok && hasI && hasJ
  _ -> False
  where
    isTopReduce :: forall m b. RawExpr m b -> Bool
    isTopReduce = \case
      EReduce {} -> True
      ELet _ _ _ bd -> isTopReduce bd
      EAnnotate _ _ x -> isTopReduce x
      _ -> False
    -- Classify how an index expression uses vId (root pair (i, j)):
    -- returns (ok, usesI, usesJ). Bare RIxVar vId outside Fst/Snd sets ok = False.
    scanIx :: forall m k. Int -> RawIx m k -> (Bool, Bool, Bool)
    scanIx vId = \case
      RIxVar v _ | nameId v == vId -> (False, False, False)
      RIxVar {} -> (True, False, False)
      RIxConst {} -> (True, False, False)
      RIxFst (RIxVar v _) | nameId v == vId -> (True, True, False)
      RIxSnd (RIxVar v _) | nameId v == vId -> (True, False, True)
      RIxFst p -> scanIx vId p
      RIxSnd p -> scanIx vId p
      RIxPair a b -> comb (scanIx vId a) (scanIx vId b)
      RIxInL _ a -> scanIx vId a
      RIxInR _ b -> scanIx vId b
      RIxTag _ a -> scanIx vId a
      RIxUntag a -> scanIx vId a
      RIxApplyIso _ a -> scanIx vId a
      RIxApplyPrism _ a -> scanIx vId a
      RIxFromOrd _ e -> scanExpr vId e

    comb :: (Bool, Bool, Bool) -> (Bool, Bool, Bool) -> (Bool, Bool, Bool)
    comb (ok1, i1, j1) (ok2, i2, j2) = (ok1 && ok2, i1 || i2, j1 || j2)

    scanH :: forall m ts. Int -> HExprArgs m ts -> (Bool, Bool, Bool)
    scanH _ HANil = (True, False, False)
    scanH vId (HACons e rest) = comb (scanExpr vId e) (scanH vId rest)

    scanExpr :: forall m b. Int -> RawExpr m b -> (Bool, Bool, Bool)
    scanExpr vId = \case
      ELit {} -> (True, False, False)
      EScalarVar {} -> (True, False, False)
      EShapeSize {} -> (True, False, False)
      EOrd _ ix -> scanIx vId ix
      EUnOp _ _ x -> scanExpr vId x
      EBinOp _ _ x y -> comb (scanExpr vId x) (scanExpr vId y)
      ECmp _ _ x y -> comb (scanExpr vId x) (scanExpr vId y)
      ESelect _ c t f -> comb (scanExpr vId c) (comb (scanExpr vId t) (scanExpr vId f))
      EIf _ c t f -> comb (scanExpr vId c) (comb (scanExpr vId t) (scanExpr vId f))
      ELet _ _ r b -> comb (scanExpr vId r) (scanExpr vId b)
      ECast _ x -> scanExpr vId x
      ERealPart _ x -> scanExpr vId x
      EImagPart _ x -> scanExpr vId x
      EMkComplex _ r i -> comb (scanExpr vId r) (scanExpr vId i)
      EIndex _ _ ix ->
        let (ok, uI, uJ) = scanIx vId ix
         in (ok && not (uI && uJ), uI, uJ)
      EReduce _ _ redSh b body ->
        case sixStaticSize redSh of
          Just dSz | dSz <= 32 ->
            if binderId b == vId
              then (True, False, False)
              else scanExpr vId body
          _ -> (False, False, False)
      EScalarPrim _ _ args -> scanH vId args
      EAnnotate _ _ x -> scanExpr vId x
      EReadSTRef {} -> (False, False, False)
      EReadMTab {} -> (False, False, False)
      ERunSTScalar {} -> (False, False, False)
      EGuardedAffine {} -> (False, False, False)

--------------------------------------------------------------------------------
-- 8. Dense-Plus-Sparse Patch Extraction (for `ClusterFor` & `ClusterContract`)
--------------------------------------------------------------------------------

-- | One provably injective, lower-dimensional sparse additive update extracted
-- from a 'ClusterFor' binding or 'ClusterContract' post-binding.
--
-- The Foil scope @lP@ extends 'VoidS' with ONLY 'spsParamVar' (zero dangling
-- references to the dense loop variable or dense-loop local scalar vars!).
data SparsePatchSpec (dst :: IxKind) (a :: K.Type) where
  SparsePatchSpec ::
    (DExt VoidS lP) =>
    { spsParamShape :: !(SIx p),
      spsParamElems :: !Int,
      spsParamVar :: !(Name IxR lP),
      spsTargetIx :: !(RawIx lP dst),
      spsGuard :: !(Maybe (RawExpr lP Bool)),
      spsValExpr :: !(RawExpr lP a)
    } ->
    SparsePatchSpec dst a

-- | Split an expression @expr@ over domain @sh@ (with loop variable @ixVar@)
-- into @(denseBaseExpr, sparsePatches)@ where:
--
-- @
-- expr(ix) === denseBaseExpr(ix) + sum_{patch} (patch contribution at ix)
-- @
--
-- Each extracted patch is provably injective over a strictly smaller parameter
-- shape @P@ (with @sum |P| < |sh|@), and all references to dense-loop
-- invariant scalar bindings in @invScalarMap@ are resolved cleanly so every
-- patch lives in its own closed Foil scope @(DExt VoidS lP)@.
extractSparseTerms ::
  forall l dst a.
  (Distinct l, DExt VoidS l, TensorScalar a) =>
  DimEnv ->
  SIx dst ->
  Name IxR l ->
  IM.IntMap (SomeInvScalar l) ->
  RawExpr l a ->
  (RawExpr l a, [SparsePatchSpec dst a])
extractSparseTerms dEnv sh ixVar invScMap rootExpr =
  if totalElems <= 1
    then (rootExpr, [])
    else goUnwrapLets invScMap rootExpr
  where
    totalElems = sixEvalSize dEnv sh
    ixId = nameId ixVar

    exprMentionsSc :: forall m b. Int -> RawExpr m b -> Bool
    exprMentionsSc scId = goE
      where
        goE :: forall s c. RawExpr s c -> Bool
        goE = \case
          EScalarVar _ v _ -> nameId v == scId
          EOrd _ ix -> goIx ix
          EUnOp _ _ x -> goE x
          EBinOp _ _ x y -> goE x || goE y
          ECmp _ _ x y -> goE x || goE y
          ESelect _ c t f -> goE c || goE t || goE f
          EIf _ c t f -> goE c || goE t || goE f
          ELet _ b r bd -> goE r || (binderId b /= scId && goE bd)
          ECast _ x -> goE x
          ERealPart _ x -> goE x
          EImagPart _ x -> goE x
          EMkComplex _ r i -> goE r || goE i
          EIndex _ _ ix -> goIx ix
          EReduce _ _ _ _ bd -> goE bd
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> goE x
          EReadMTab _ _ _ ix -> goIx ix
          ERunSTScalar {} -> True
          EGuardedAffine _ _ ix _ bd -> goIx ix || goE bd
          _ -> False
        goH :: forall s ts. HExprArgs s ts -> Bool
        goH HANil = False
        goH (HACons e r) = goE e || goH r
        goIx :: forall s k. RawIx s k -> Bool
        goIx = \case
          RIxPair a b -> goIx a || goIx b
          RIxFst p -> goIx p
          RIxSnd p -> goIx p
          RIxInL _ a -> goIx a
          RIxInR _ b -> goIx b
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso _ a -> goIx a
          RIxApplyPrism _ a -> goIx a
          RIxFromOrd _ e -> goE e
          _ -> False

    -- Unwrap outer ELet bindings (such as CSE'd @d = x!i - x!j@ or @xOrd = ord i@)
    -- while keeping them in the substitution environment for sparse summands,
    -- then re-wrap only the ELets still needed by the dense base expression!
    goUnwrapLets ::
      forall m.
      (Distinct m, DExt VoidS m) =>
      IM.IntMap (SomeInvScalar m) ->
      RawExpr m a ->
      (RawExpr m a, [SparsePatchSpec dst a])
    goUnwrapLets env expr = case expr of
      ELet _ (b :: NameBinder ScR m m1) (rhs :: RawExpr m c) body ->
        case binderExt b of
          Ext ->
            case dExtTrans (dExtFromVoid @m) (binderExt b) of
              Ext ->
                withDistinctExt (dExtFromVoid @m1) $
                  let envSunk = IM.map (\(SomeInvScalar e) -> SomeInvScalar (sinkExpr e)) env
                      env1 =
                        case resolveInvScWith env IS.empty rhs of
                          Just rhsRes -> IM.insert (binderId b) (SomeInvScalar (sinkExpr rhsRes)) envSunk
                          Nothing -> envSunk
                      (baseBody, patches) = goUnwrapLets env1 body
                   in if null patches
                        then (expr, [])
                        else
                          if exprMentionsSc (binderId b) baseBody
                            then (mkLet b rhs baseBody, patches)
                            else (unsafeCoerce baseBody, patches)
      EAnnotate _ at x ->
        let (baseX, ps) = goUnwrapLets env x
         in if null ps then (expr, []) else (mkAnnotateExpr at baseX, ps)
      _ -> extractAdditive env expr

    extractAdditive ::
      forall m.
      (Distinct m, DExt VoidS m) =>
      IM.IntMap (SomeInvScalar m) ->
      RawExpr m a ->
      (RawExpr m a, [SparsePatchSpec dst a])
    extractAdditive env expr =
      let summands = peelAdditive expr
          (denseRev, patchesRev) = foldl' (classifySummand env) ([], []) summands
          patches = reverse patchesRev
          patchWork = sum (map spsParamElems patches)
       in if null patches || patchWork >= totalElems
            then (expr, [])
            else
              let baseExpr = case reverse denseRev of
                    [] -> fromMaybe expr (mkZeroExpr @m @a)
                    [d0] -> d0
                    ds -> withNumScalar @a expr (foldl1 (mkBinOp BAdd) ds)
               in (baseExpr, patches)

    -- Peel top-level BAdd / BSub into additive summands
    peelAdditive :: forall m. RawExpr m a -> [RawExpr m a]
    peelAdditive = \case
      EBinOp _ BAdd x y -> peelAdditive x <> peelAdditive y
      EBinOp _ BSub x y -> peelAdditive x <> map (mkUnOp UNeg) (peelAdditive y)
      EAnnotate _ _ x -> peelAdditive x
      e -> [e]

    classifySummand ::
      forall m.
      (Distinct m, DExt VoidS m) =>
      IM.IntMap (SomeInvScalar m) ->
      ([RawExpr m a], [SparsePatchSpec dst a]) ->
      RawExpr m a ->
      ([RawExpr m a], [SparsePatchSpec dst a])
    classifySummand env (ds, ps) term =
      case tryExtractKroneckerPatch env term of
        Just sp -> (ds, sp : ps)
        Nothing ->
          case tryExtractLeviCivitaPatch env term of
            Just sp -> (ds, sp : ps)
            Nothing -> (term : ds, ps)

    -- Resolve any loop-invariant scalar vars & outer ELet bindings into a
    -- closed-w.r.t.-ScR expression, and inline cheap Int64/Bool inner ELets
    -- (like CSE'd @xOrd = ord i@ inside @kroneckerAll@) so constraint extraction
    -- sees raw index ordinals cleanly!
    resolveInvScWith ::
      forall m s b.
      (TensorScalar b) =>
      IM.IntMap (SomeInvScalar m) ->
      IS.IntSet ->
      RawExpr s b ->
      Maybe (RawExpr s b)
    resolveInvScWith env boundSc = goE
      where
        goE :: forall t c. (TensorScalar c) => RawExpr t c -> Maybe (RawExpr t c)
        goE = \case
          e@(ELit {}) -> Just e
          e@(EShapeSize {}) -> Just e
          e@(EScalarVar _ v _)
            | IS.member (nameId v) boundSc -> Just e
            | otherwise ->
                case IM.lookup (nameId v) env of
                  Just (SomeInvScalar (rhs :: RawExpr m r))
                    | Just Refl <- eqT @c @r -> Just (unsafeCoerce rhs)
                  _ -> Nothing
          EOrd _ ix -> mkOrd <$> goIx ix
          EUnOp _ op x -> mkUnOp op <$> goE x
          EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
          ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
          ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
          EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
          ELet _ b (rhs :: RawExpr t r) body -> do
            rhs' <- goE rhs
            if isJust (eqT @r @Int64) || isJust (eqT @r @Bool)
              then
                let env' = IM.insert (binderId b) (SomeInvScalar (unsafeCoerce rhs' :: RawExpr m r)) env
                 in unsafeCoerce <$> resolveInvScWith env' boundSc body
              else
                mkLet b rhs' <$> resolveInvScWith env (IS.insert (binderId b) boundSc) body
          ECast _ x -> mkCast <$> goE x
          ERealPart _ x -> mkRealPart <$> goE x
          EImagPart _ x -> mkImagPart <$> goE x
          EMkComplex _ r i -> mkMkComplex <$> goE r <*> goE i
          EIndex _ n ix -> mkIndex n <$> goIx ix
          EReduce _ m s b body -> mkReduce m s b <$> goE body
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH args
          EAnnotate _ at x -> mkAnnotateExpr at <$> goE x
          EReadSTRef {} -> Nothing
          EReadMTab _ t s ix -> mkReadMTab t s <$> goIx ix
          ERunSTScalar {} -> Nothing
          EGuardedAffine {} -> Nothing

        goH :: forall t ts. HExprArgs t ts -> Maybe (HExprArgs t ts)
        goH HANil = Just HANil
        goH (HACons e rest) = HACons <$> goE e <*> goH rest

        goIx :: forall t k. RawIx t k -> Maybe (RawIx t k)
        goIx = \case
          RIxPair a b -> RIxPair <$> goIx a <*> goIx b
          RIxFst p -> RIxFst <$> goIx p
          RIxSnd p -> RIxSnd <$> goIx p
          RIxInL s a -> RIxInL s <$> goIx a
          RIxInR s b -> RIxInR s <$> goIx b
          RIxTag p a -> RIxTag p <$> goIx a
          RIxUntag a -> RIxUntag <$> goIx a
          RIxApplyIso iso a -> RIxApplyIso iso <$> goIx a
          RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
          RIxFromOrd s e -> RIxFromOrd s <$> goE e
          other -> Just other

    tryExtractKroneckerPatch ::
      forall m.
      (Distinct m, DExt VoidS m) =>
      IM.IntMap (SomeInvScalar m) ->
      RawExpr m a ->
      Maybe (SparsePatchSpec dst a)
    tryExtractKroneckerPatch env term = do
      termResolved <- resolveInvScWith env IS.empty term
      let (cs, resConds, bodyCore) = peelZeroGuarded ixId sh termResolved
      SolvedReduced pSh buildFull guardsFn <- solveAxisConstraints sh cs
      let pElems = sixEvalSize dEnv pSh
      if pElems >= sixEvalSize dEnv sh
        then Nothing
        else
          Just $
            withFresh emptyScope $ \(bP :: NameBinder IxR VoidS lP) scP ->
              let pVar = nameOf bP
                  pIx = RIxVar pVar pSh
                  targetIxP =
                    case (unsafeCoerce (Ext @VoidS @VoidS) :: ExtEvidence m lP) of
                      Ext -> buildFull pIx
                  boundsGsP =
                    case (unsafeCoerce (Ext @VoidS @VoidS) :: ExtEvidence m lP) of
                      Ext -> guardsFn pIx
                  sub = addSubstIx (unsafeCoerce ixVar :: Name IxR m) targetIxP (unsafeCoerce (emptyVoidSub @lP) :: Sub m lP)
                  valP = substExpr scP sub bodyCore
                  resGsP = map (substExpr scP sub) resConds
                  allGs = boundsGsP <> resGsP
                  mGuard = if null allGs then Nothing else Just (foldr1 (mkBinOp BAnd) allGs)
               in SparsePatchSpec
                    { spsParamShape = pSh,
                      spsParamElems = pElems,
                      spsParamVar = pVar,
                      spsTargetIx = targetIxP,
                      spsGuard = mGuard,
                      spsValExpr = valP
                    }

    tryExtractLeviCivitaPatch ::
      forall m.
      (Distinct m, DExt VoidS m) =>
      IM.IntMap (SomeInvScalar m) ->
      RawExpr m a ->
      Maybe (SparsePatchSpec dst a)
    tryExtractLeviCivitaPatch env term =
      withNumScalar @a Nothing $ do
        termResolved <- resolveInvScWith env IS.empty term
        let (lcs, remFactors) = extractProductFactors termResolved
        case lcs of
          [(d, args)]
            | d >= 2 && d <= 5 ->
                let leaves = flattenSIx sh
                    matchAx e =
                      case matchAxisOrdShift ixId sh IM.empty e of
                        Just (ax, 0)
                          | SomeSIx sAx <- leaves !! ax,
                            sixStaticSize sAx == Just d ->
                              Just ax
                        _ -> Nothing
                 in case traverse matchAx args of
                      Just lcAxes
                        | length (nub lcAxes) == d ->
                            let lcSet = IS.fromList lcAxes
                                lcPosMap = IM.fromList (zip lcAxes [0 :: Int ..])
                                batchAxes = [ax | ax <- [0 .. length leaves - 1], not (IS.member ax lcSet)]
                                batchShapes = [leaves !! ax | ax <- batchAxes]
                                batchPosMap = IM.fromList (zip batchAxes [0 :: Int ..])
                                nPerms = factorialInt d
                                perms = allPermsWithSign d
                             in case someNatVal (fromIntegral nPerms) of
                                  SomeNat pNat ->
                                    let permSh = SIxFin pNat
                                        paramShapes = batchShapes <> [SomeSIx permSh]
                                     in case rebuildProdSIx paramShapes of
                                          SomeSIx pSh ->
                                            let pElems = sixEvalSize dEnv pSh
                                             in if pElems >= sixEvalSize dEnv sh
                                                  then Nothing
                                                  else
                                                    Just $
                                                      withFresh emptyScope $ \(bP :: NameBinder IxR VoidS lP) scP ->
                                                        let pVar = nameOf bP
                                                            pIx = RIxVar pVar pSh
                                                            pLeaves = splitFlatIx pSh pIx
                                                            nBatch = length batchAxes
                                                            permOrd = case pLeaves !! nBatch of SomeRawIx permIx -> mkOrd permIx
                                                            coordExpr r =
                                                              let goP [] = mkLit (0 :: Int64)
                                                                  goP [(_, prm)] = mkLit (fromIntegral (prm !! r))
                                                                  goP ((idx, prm) : rest) =
                                                                    mkSelect
                                                                      (mkCmp CEq permOrd (mkLit (fromIntegral idx)))
                                                                      (mkLit (fromIntegral (prm !! r)))
                                                                      (goP rest)
                                                               in goP (zip [0 :: Int ..] (map snd perms))
                                                            signExpr =
                                                              let goS [] = mkLit 1
                                                                  goS [(_, s)] = mkLit (fromIntegral s)
                                                                  goS ((idx, s) : rest) =
                                                                    mkSelect
                                                                      (mkCmp CEq permOrd (mkLit (fromIntegral idx)))
                                                                      (mkLit (fromIntegral s))
                                                                      (goS rest)
                                                               in goS (zip [0 :: Int ..] (map fst perms))
                                                            mkFullLeaf ax =
                                                              case leaves !! ax of
                                                                SomeSIx sAx ->
                                                                  case IM.lookup ax lcPosMap of
                                                                    Just r -> SomeRawIx (RIxFromOrd sAx (coordExpr r))
                                                                    Nothing -> pLeaves !! (batchPosMap IM.! ax)
                                                            targetIxP =
                                                              case rebuildShapeIx sh (map mkFullLeaf [0 .. length leaves - 1]) of
                                                                Just fullIx -> fullIx
                                                                Nothing -> error "SparseIndex.tryExtractLeviCivitaPatch: shape mismatch"
                                                            sub = addSubstIx (unsafeCoerce ixVar :: Name IxR m) targetIxP (unsafeCoerce (emptyVoidSub @lP) :: Sub m lP)
                                                            remValP = substExpr scP sub (rebuildProduct remFactors)
                                                            valP =
                                                              if null remFactors
                                                                then signExpr
                                                                else mkBinOp BMul signExpr remValP
                                                         in SparsePatchSpec
                                                              { spsParamShape = pSh,
                                                                spsParamElems = pElems,
                                                                spsParamVar = pVar,
                                                                spsTargetIx = targetIxP,
                                                                spsGuard = Nothing,
                                                                spsValExpr = valP
                                                              }
                      _ -> Nothing
          _ -> Nothing

-- | Existential loop-invariant scalar binding RHS (used when resolving
-- dense-loop 'cbScalarVar's into a sparse patch's standalone scope).
data SomeInvScalar (l :: S) where
  SomeInvScalar :: (TensorScalar c) => !(RawExpr l c) -> SomeInvScalar l
