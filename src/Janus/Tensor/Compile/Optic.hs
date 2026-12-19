{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Optic and index algebraic simplification for @Janus.Tensor@:
-- 'NReindex' fusion, 'IxIso' normalization, open-node β-inlining, and
-- contraction operand isomorphism absorption.
module Janus.Tensor.Compile.Optic
  ( simplifyReindex,
    simplifyApplyIso,
    inlineOpenIndex,
    absorbIsoOperand,
    preserveSemanticNodeAttrs,
    preserveRematAttr,
  )
where

import qualified Data.IntSet as IS
import Data.List (isPrefixOf)
import qualified Data.Text as Text
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Layout (layoutHintAttrKey)
import Janus.Tensor.Foil (Distinct, Scope, binderId, nameId)
import Janus.Tensor.IR
  ( ContractOperand (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    mkIndex,
    mkReindex,
    rawIxShape,
    sinkClosedNode,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxIso (..),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    isoSrc,
    ixCompIso,
    ixCompPrism,
    sixFlatDims,
  )
import Janus.Tensor.Subst (substSingleIx)
import Janus.Tensor.Types
  ( PrimAttrMap,
    emptyPrimAttrs,
    insertPrimAttr,
    lookupPrimAttr,
    primTagAttrKey,
  )

-- | Extract the subset of node annotation attributes that carry compiler
-- semantics (@layoutHintAttrKey@ and @remat_bwd:@ tags). Returns 'Nothing'
-- when an annotation is purely decorative (debug tags, labels, etc.).
preserveSemanticNodeAttrs :: PrimAttrMap -> Maybe PrimAttrMap
preserveSemanticNodeAttrs attrs =
  let mLay = lookupPrimAttr layoutHintAttrKey attrs
      mRemat = lookupRematTag attrs
      attrs1 = maybe emptyPrimAttrs (\lay -> insertPrimAttr layoutHintAttrKey lay emptyPrimAttrs) mLay
      attrs2 = maybe attrs1 (\tag -> insertPrimAttr primTagAttrKey tag attrs1) mRemat
   in case (mLay, mRemat) of
        (Nothing, Nothing) -> Nothing
        _ -> Just attrs2

-- | Extract only the shape-agnostic @remat_bwd:@ tag from node annotations
-- (safe to re-attach when a node's rank changes during scoped-node lifting).
preserveRematAttr :: PrimAttrMap -> Maybe PrimAttrMap
preserveRematAttr attrs =
  (\tag -> insertPrimAttr primTagAttrKey tag emptyPrimAttrs) <$> lookupRematTag attrs

lookupRematTag :: PrimAttrMap -> Maybe Text.Text
lookupRematTag attrs = case lookupPrimAttr primTagAttrKey attrs of
  Just tag | Text.isPrefixOf (Text.pack "remat_bwd:") tag -> Just tag
  _ -> Nothing

-- | Fuse adjacent 'NReindex' nodes and eliminate identity morphisms.
simplifyReindex :: (TensorScalar a) => IxMorph i j -> RawNode n j a -> RawNode n i a
simplifyReindex (MorphIso (IsoRefl _)) inner = inner
simplifyReindex (MorphPrism (PrismIso (IsoRefl _))) inner = inner
simplifyReindex (MorphIso iso1) (NReindex _ (MorphIso iso2) inner) =
  case ixCompIso iso2 iso1 of
    IsoRefl _ -> inner
    comp -> mkReindex (MorphIso comp) inner
simplifyReindex (MorphPrism p1) (NReindex _ (MorphPrism p2) inner) =
  mkReindex (MorphPrism (ixCompPrism p2 p1)) inner
simplifyReindex m inner = mkReindex m inner

-- | Push 'IxIso' applications through structural index constructors.
simplifyApplyIso :: IxIso p q -> RawIx n p -> RawIx n q
simplifyApplyIso iso arg = case (iso, arg) of
  (IsoRefl _, _) -> arg
  (IsoSwap _ _, RIxPair x y) -> RIxPair y x
  (IsoAssocL _ _ _, RIxPair x (RIxPair y z)) -> RIxPair (RIxPair x y) z
  (IsoAssocR _ _ _, RIxPair (RIxPair x y) z) -> RIxPair x (RIxPair y z)
  (IsoUnitL _, RIxPair _ x) -> x
  (IsoUnitLInv _, x) -> RIxPair (RIxConst 0 SIxUnit) x
  (IsoUnitR _, RIxPair x _) -> x
  (IsoUnitRInv _, x) -> RIxPair x (RIxConst 0 SIxUnit)
  (IsoTag p _, x) -> RIxTag p x
  (IsoUntag _ _, RIxTag _ x) -> x
  (IsoUntag _ _, x) -> RIxUntag x
  (IsoProd f g, RIxPair x y) -> RIxPair (simplifyApplyIso f x) (simplifyApplyIso g y)
  (IsoComp g f, x) -> simplifyApplyIso g (simplifyApplyIso f x)
  _ -> RIxApplyIso iso arg

-- | β-inline an index application into an open 'NFor' / 'NReindex' / 'NAnnotate'.
inlineOpenIndex ::
  (Distinct n, TensorScalar b) =>
  Scope n ->
  RawNode n j b ->
  RawIx n j ->
  RawExpr n b
inlineOpenIndex sc node ix = case node of
  NFor _ _ b body -> substSingleIx sc b ix body
  NReindex _ (MorphIso iso) inner -> inlineOpenIndex sc inner (simplifyApplyIso iso ix)
  NReindex _ (MorphPrism pr) inner -> inlineOpenIndex sc inner (RIxApplyPrism pr ix)
  NAnnotate _ _ inner -> inlineOpenIndex sc inner ix
  _ -> mkIndex node ix

-- | Absorb axis-permuting 'NReindex' and simple permutation 'NFor' wrappers
-- around a contraction operand directly into its Einstein label list.
-- Semantic 'NAnnotate' wrappers (@layoutHintAttrKey@, @remat_bwd:@) are never
-- stripped so layout pins and rematerialization boundaries remain intact.
absorbIsoOperand ::
  forall n a.
  (TensorScalar a) =>
  ContractOperand n a ->
  ContractOperand n a
absorbIsoOperand op@(ContractOperand rawN labels) =
  case stripNonSemanticAnn rawN of
    NReindex _ (MorphIso iso) inner ->
      case transformLabels iso labels of
        Just labels' -> absorbIsoOperand (ContractOperand inner labels')
        Nothing -> op
    NFor _ sh b body ->
      case stripAnnE body of
        EIndex _ inner ix ->
          case transformForPerm sh (binderId b) labels ix of
            Just labels' ->
              case tryCloseNode inner of
                Just closedInner -> absorbIsoOperand (ContractOperand (sinkClosedNode closedInner) labels')
                Nothing -> op
            Nothing -> op
        _ -> op
    _ -> op
  where
    stripNonSemanticAnn :: RawNode m j b -> RawNode m j b
    stripNonSemanticAnn nd@(NAnnotate _ attrs inner) =
      case preserveSemanticNodeAttrs attrs of
        Nothing -> stripNonSemanticAnn inner
        Just _ -> nd
    stripNonSemanticAnn nd = nd

    stripAnnE :: RawExpr m b -> RawExpr m b
    stripAnnE (EAnnotate _ _ inner) = stripAnnE inner
    stripAnnE e = e

    leafPaths :: SIx p -> [([Bool], DimSpec)]
    leafPaths = go []
      where
        go :: [Bool] -> SIx p -> [([Bool], DimSpec)]
        go _ SIxUnit = []
        go p (SIxTagged _ a) = go p a
        go p (SIxProd a b) = go (p <> [False]) a <> go (p <> [True]) b
        go p s = case sixFlatDims s of
          [d] -> [(p, d)]
          _ -> []

    extractVarProj :: forall m q. Int -> RawIx m q -> Maybe [Bool]
    extractVarProj v0 = go []
      where
        go :: forall r. [Bool] -> RawIx m r -> Maybe [Bool]
        go acc (RIxVar v' _) = if nameId v' == v0 then Just acc else Nothing
        go acc (RIxFst e) = go (False : acc) e
        go acc (RIxSnd e) = go (True : acc) e
        go acc (RIxTag _ e) = go acc e
        go acc (RIxUntag e) = go acc e
        go _ _ = Nothing

    transformForPerm :: forall m p q. SIx p -> Int -> [Int] -> RawIx m q -> Maybe [Int]
    transformForPerm sh v ls ix =
      let srcLeaves = leafPaths sh
       in if length srcLeaves /= length ls
            then Nothing
            else
              let indexedSrc = zip3 [0 :: Int ..] srcLeaves ls
                  matchIx :: forall r. RawIx m r -> Maybe [(Int, Int)]
                  matchIx e = case e of
                    RIxPair a b -> (<>) <$> matchIx a <*> matchIx b
                    RIxTag _ a -> matchIx a
                    RIxUntag a -> matchIx a
                    _
                      | null (sixFlatDims (rawIxShape e)) -> Just []
                      | otherwise -> do
                          path <- extractVarProj v e
                          let subDims = sixFlatDims (rawIxShape e)
                              matched =
                                [ (pos, lbl, d)
                                | (pos, (p, d), lbl) <- indexedSrc,
                                  path `isPrefixOf` p
                                ]
                          if map (\(_, _, d) -> d) matched == subDims
                            then Just [(pos, lbl) | (pos, lbl, _) <- matched]
                            else Nothing
               in do
                    pairs <- matchIx ix
                    let posSet = IS.fromList (map fst pairs)
                    if length pairs == length ls && IS.size posSet == length ls
                      then Just (map snd pairs)
                      else Nothing

    transformLabels :: IxIso p q -> [Int] -> Maybe [Int]
    transformLabels iso ls = case iso of
      IsoRefl _ -> Just ls
      IsoAssocL {} -> Just ls
      IsoAssocR {} -> Just ls
      IsoUnitL {} -> Just ls
      IsoUnitLInv {} -> Just ls
      IsoUnitR {} -> Just ls
      IsoUnitRInv {} -> Just ls
      IsoTag {} -> Just ls
      IsoUntag {} -> Just ls
      IsoReshape sSrc sDst ->
        if sixFlatDims sSrc == sixFlatDims sDst then Just ls else Nothing
      IsoSwap sA _ ->
        let k = length (sixFlatDims sA)
         in if k <= length ls
              then let (aLs, bLs) = splitAt k ls in Just (bLs <> aLs)
              else Nothing
      IsoProd f g ->
        let k = length (sixFlatDims (isoSrc f))
         in if k <= length ls
              then do
                let (ls1, ls2) = splitAt k ls
                ls1' <- transformLabels f ls1
                ls2' <- transformLabels g ls2
                Just (ls1' <> ls2')
              else Nothing
      IsoComp g f -> do
        ls1 <- transformLabels f ls
        transformLabels g ls1
      _ -> Nothing
