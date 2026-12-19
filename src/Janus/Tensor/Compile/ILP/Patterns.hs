{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Structural layout, N-D axis permutation, and row-local access pattern
-- recognizers for the Phase-1 Fusion Graph.
module Janus.Tensor.Compile.ILP.Patterns
  ( extractAxisSpan,
    detectStructuralLayouts,
    matchPurePermNDNode,
    isRowLocalEdge,
  )
where

import Control.Applicative ((<|>))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import Data.List (sort)
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Backend.C.Hardware (CPUProfile (..), GPUProfile (..), HardwareProfile (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.FusionAlgebra (defaultRowLocalBudget)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    evalSIxSafe,
    exprContainsReduce,
    exprContainsST,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    SomeRawNode (..),
  )
import Janus.Tensor.Compile.Layout
  ( DiagMode (..),
    TensorLayout,
    bandedDiagonalLayout,
    packedLowerTriLayout,
    packedUpperTriLayout,
  )
import Janus.Tensor.Compile.Verified (resolveDigestKey)
import Janus.Tensor.Foil (binderId, nameId)
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    rawIxShape,
    rawNodeDigest,
  )
import Janus.Tensor.Index (IxIso (..), IxKind (IxProd), IxMorph (..), SIx (..), eqSIx, sixFlatDims)

-- | Unified flat axis-span extractor supporting 'RIxVar', 'RIxFst', 'RIxSnd',
-- 'RIxPair', 'RIxTag', 'RIxUntag', 'IsoRefl', and 'IsoSwap'.
extractAxisSpan :: forall m sh. Int -> RawIx m sh -> Maybe [Int]
extractAxisSpan lv = \case
  RIxVar v s | nameId v == lv -> Just [0 .. length (sixFlatDims s) - 1]
  RIxFst p -> do
    sp <- extractAxisSpan lv p
    case rawIxShape p of
      SIxProd sa _ -> Just (take (length (sixFlatDims sa)) sp)
  RIxSnd p -> do
    sp <- extractAxisSpan lv p
    case rawIxShape p of
      SIxProd sa _ -> Just (drop (length (sixFlatDims sa)) sp)
  RIxPair a b -> (<>) <$> extractAxisSpan lv a <*> extractAxisSpan lv b
  RIxTag _ p -> extractAxisSpan lv p
  RIxUntag p -> extractAxisSpan lv p
  RIxApplyIso (IsoRefl _) p -> extractAxisSpan lv p
  RIxApplyIso (IsoSwap sa _) p -> do
    sp <- extractAxisSpan lv p
    let k = length (sixFlatDims sa)
        (aSp, bSp) = splitAt k sp
    Just (bSp <> aSp)
  _ -> Nothing

extractAxisCoord :: forall m sh. Int -> RawIx m sh -> Maybe Int
extractAxisCoord lv ix = case extractAxisSpan lv ix of
  Just [ax] -> Just ax
  _ -> Nothing

-- | Detect 2D or 3D batched square triangular, unit-diagonal triangular,
-- diagonal, and banded @NFor@ producers to propose compressed
-- 'LayoutPackedTriangular' \/ 'LayoutDiagonal' candidates to Phase-1 MILP.
detectStructuralLayouts :: FGNode -> [TensorLayout]
detectStructuralLayouts n =
  case (fgnDims n, fgnRaw n) of
    ([r, c], SomeRawNode (NFor _ _ b body))
      | r == c && r >= 8 -> detectForAxes (binderId b) r 0 1 [] body
    ([_b, r, c], SomeRawNode (NFor _ _ b body))
      | r == c && r >= 8 -> detectForAxes (binderId b) r 1 2 [0] body
    _ -> []
  where
    detectForAxes ::
      forall m a.
      (TensorScalar a) =>
      Int ->
      Int ->
      Int ->
      Int ->
      [Int] ->
      RawExpr m a ->
      [TensorLayout]
    detectForAxes lv matN axI axJ batchAxes body =
      let triCands = case matchTriMask IM.empty lv axI axJ body of
            Just (True, dm) -> [packedUpperTriLayout [axI, axJ] batchAxes dm]
            Just (False, dm) -> [packedLowerTriLayout [axI, axJ] batchAxes dm]
            Nothing -> []
          bandCands = case matchBandMask IM.empty lv matN axI axJ body of
            Just (lo, hi) -> [bandedDiagonalLayout [axI, axJ] batchAxes lo hi]
            Nothing -> []
       in triCands <> bandCands

    extendAxEnv :: forall m c. IM.IntMap Int -> Int -> Int -> RawExpr m c -> IM.IntMap Int
    extendAxEnv axEnv lv v rhs =
      case matchAxisExpr axEnv lv rhs of
        Just ax -> IM.insert v ax axEnv
        Nothing -> IM.delete v axEnv

    matchAxisExpr :: forall m c. IM.IntMap Int -> Int -> RawExpr m c -> Maybe Int
    matchAxisExpr axEnv lv = \case
      EOrd _ ix -> extractAxisCoord lv ix
      EScalarVar _ v _ -> IM.lookup (nameId v) axEnv
      EAnnotate _ _ x -> matchAxisExpr axEnv lv x
      _ -> Nothing

    matchInt64Lit :: forall m c. (TensorScalar c) => RawExpr m c -> Maybe Int
    matchInt64Lit (ELit _ v) =
      case eqT @c @Int64 of
        Just Refl -> Just (fromIntegral v)
        Nothing -> Nothing
    matchInt64Lit _ = Nothing

    isZeroLit :: forall m a. (TensorScalar a) => RawExpr m a -> Bool
    isZeroLit (ELit _ z) = z == runIdentity (scalarZeroE (Proxy @a))
    isZeroLit _ = False

    isOneLit :: forall m a. (TensorScalar a) => RawExpr m a -> Bool
    isOneLit (ELit _ o) = o == runIdentity (scalarOneE (Proxy @a))
    isOneLit _ = False

    matchTriMask :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Maybe (Bool, DiagMode)
    matchTriMask axEnv lv axI axJ = \case
      ELet _ b rhs x -> matchTriMask (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> matchTriMask axEnv lv axI axJ x
      ESelect _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond tBr fBr
        | isEqCond axEnv lv axI axJ False cond,
          isOneLit tBr,
          Just (isUpper, DiagImplicitZero) <- matchTriMask axEnv lv axI axJ fBr ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond tBr fBr
        | isEqCond axEnv lv axI axJ False cond,
          isOneLit tBr,
          Just (isUpper, DiagImplicitZero) <- matchTriMask axEnv lv axI axJ fBr ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond tBr fBr
        | isZeroLit fBr,
          Just (isUpper, DiagStored) <- matchTriCond axEnv lv axI axJ False cond,
          hasUnitDiagOnEq axEnv lv axI axJ tBr ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond tBr fBr
        | isZeroLit fBr,
          Just (isUpper, DiagStored) <- matchTriCond axEnv lv axI axJ False cond,
          hasUnitDiagOnEq axEnv lv axI axJ tBr ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      ESelect _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      EIf _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      EIf _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      _ -> Nothing

    isUnitDiagFallback :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Bool
    isUnitDiagFallback axEnv lv axI axJ = \case
      ELet _ b rhs x -> isUnitDiagFallback (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> isUnitDiagFallback axEnv lv axI axJ x
      ESelect _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      EIf _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      _ -> False

    hasUnitDiagOnEq :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Bool
    hasUnitDiagOnEq axEnv lv axI axJ = \case
      ELet _ b rhs x -> hasUnitDiagOnEq (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> hasUnitDiagOnEq axEnv lv axI axJ x
      ESelect _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      EIf _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      _ -> False

    isEqCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Bool
    isEqCond axEnv lv axI axJ invert = \case
      ECmp _ op0 lhs rhs
        | (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
            || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
            case (if invert then invertOp op0 else op0) of
              CEq -> True
              _ -> False
      _ -> False

    matchTriCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Maybe (Bool, DiagMode)
    matchTriCond axEnv lv axI axJ invert = \case
      ECmp _ op0 lhs rhs
        | matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ ->
            case (if invert then invertOp op0 else op0) of
              CLe -> Just (True, DiagStored)
              CLt -> Just (True, DiagImplicitZero)
              CGe -> Just (False, DiagStored)
              CGt -> Just (False, DiagImplicitZero)
              _ -> Nothing
        | matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI ->
            case (if invert then invertOp op0 else op0) of
              CLe -> Just (False, DiagStored)
              CLt -> Just (False, DiagImplicitZero)
              CGe -> Just (True, DiagStored)
              CGt -> Just (True, DiagImplicitZero)
              _ -> Nothing
      _ -> Nothing

    matchBandMask :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> Int -> RawExpr m a -> Maybe (Int, Int)
    matchBandMask axEnv lv matN axI axJ = \case
      ELet _ b rhs x -> matchBandMask (extendAxEnv axEnv lv (binderId b) rhs) lv matN axI axJ x
      EAnnotate _ _ x -> matchBandMask axEnv lv matN axI axJ x
      ESelect _ cond _ fBr
        | isZeroLit fBr -> matchBandCond axEnv lv matN axI axJ False cond
      ESelect _ cond tBr _
        | isZeroLit tBr -> matchBandCond axEnv lv matN axI axJ True cond
      EIf _ cond _ fBr
        | isZeroLit fBr -> matchBandCond axEnv lv matN axI axJ False cond
      EIf _ cond tBr _
        | isZeroLit tBr -> matchBandCond axEnv lv matN axI axJ True cond
      _ -> Nothing

    matchBandCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Maybe (Int, Int)
    matchBandCond axEnv lv matN axI axJ invert cond
      | isEqCond axEnv lv axI axJ invert cond = Just (0, 0)
      | not invert = case cond of
          ECmp _ op0 (EUnOp _ UAbs (EBinOp _ BSub lhs rhs)) bwExpr
            | Just bw <- matchInt64Lit bwExpr,
              (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
                || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
                case op0 of
                  CLe | bw >= 0 && (2 * bw + 1) < matN -> Just (-bw, bw)
                  CLt | bw >= 1 && (2 * (bw - 1) + 1) < matN -> Just (-(bw - 1), bw - 1)
                  _ -> Nothing
          EBinOp _ BAnd c1 c2 -> do
            (lo1, hi1) <- matchHalfBand axEnv lv axI axJ c1
            (lo2, hi2) <- matchHalfBand axEnv lv axI axJ c2
            lo <- lo1 <|> lo2
            hi <- hi1 <|> hi2
            if hi >= lo && (hi - lo + 1) < matN
              then Just (lo, hi)
              else Nothing
          _ -> Nothing
      | otherwise = Nothing

    matchHalfBand :: forall m. IM.IntMap Int -> Int -> Int -> Int -> RawExpr m Bool -> Maybe (Maybe Int, Maybe Int)
    matchHalfBand axEnv lv axI axJ = \case
      ECmp _ op0 (EBinOp _ BSub lhs rhs) kExpr
        | Just k <- matchInt64Lit kExpr ->
            if matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI
              then case op0 of
                CGe -> Just (Just k, Nothing)
                CGt -> Just (Just (k + 1), Nothing)
                CLe -> Just (Nothing, Just k)
                CLt -> Just (Nothing, Just (k - 1))
                _ -> Nothing
              else
                if matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ
                  then case op0 of
                    CLe -> Just (Just (-k), Nothing)
                    CLt -> Just (Just (-(k - 1)), Nothing)
                    CGe -> Just (Nothing, Just (-k))
                    CGt -> Just (Nothing, Just (-(k + 1)))
                    _ -> Nothing
                  else Nothing
      _ -> Nothing

    invertOp CLe = CGt
    invertOp CLt = CGe
    invertOp CGe = CLt
    invertOp CGt = CLe
    invertOp CEq = CNe
    invertOp CNe = CEq

-- | Recognize a pure N-D axis-permutation node ('NFor' indexing with an exact
-- axis permutation, or 'NReindex' 'IsoSwap').
-- Returns @perm@ such that @dst[c_0, ..., c_{d-1}] = src[c_{perm!!0}, ..., c_{perm!!(d-1)}]@.
matchPurePermNDNode :: FGNode -> Maybe [Int]
matchPurePermNDNode nd = case fgnRaw nd of
  SomeRawNode (NFor _ _ b (EIndex _ _ ix)) ->
    let d = length (fgnDims nd)
     in case extractAxisSpan (binderId b) ix of
          Just p | length p == d && sort p == [0 .. d - 1] && p /= [0 .. d - 1] -> Just p
          _ -> Nothing
  SomeRawNode (NReindex _ (MorphIso (IsoSwap sa _)) _) ->
    let d = length (fgnDims nd)
        k = length (sixFlatDims sa)
     in if d >= 2 && k > 0 && k < d
          then Just ([k .. d - 1] <> [0 .. k - 1])
          else Nothing
  _ -> Nothing

-- | Predicate testing whether a non-pointwise same-domain @NKFor -> NKFor@
-- edge over @SIxProd outer inner@ is strictly row-local within the 32 KiB
-- L1\/@__shared__@ row budget (e.g., 1D radix-2 row FFT butterfly chains).
isRowLocalEdge :: ILPPhase1Config -> FusionGraph -> FGEdge -> Bool
isRowLocalEdge cfg fg e =
  case (IM.lookup (fgeSrc e) (fgNodes fg), IM.lookup (fgeDst e) (fgNodes fg)) of
    (Just srcN, Just dstN) ->
      let cm = p1CostModel cfg
          minOuterPar = case p1HardwareProfile cfg of
            HWProfileGPU gp -> max 4 (gpuNumSMs gp `div` 2)
            HWProfileCPU cp -> max 2 (cpuNumCores cp)
          minInnerDim :: Int
          minInnerDim = if p1TargetCUDA cfg then 64 else 2
          nodeRowLocalOk nd = case fgnRaw nd of
            SomeRawNode (NFor _ (SIxProd oSh iSh) _ body) ->
              let oDim = evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) oSh
                  iDim = evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) iSh
                  rowB = iDim * fgnElemBytes nd
               in oDim >= minOuterPar
                    && iDim >= minInnerDim
                    && rowB > 0
                    && rowB <= defaultRowLocalBudget
                    && not (exprContainsST body)
                    && not (exprContainsReduce body)
            _ -> False
          allReadsRowLocal :: forall m outer inner t. (Digest -> Digest) -> Digest -> Int -> SIx (IxProd outer inner) -> SIx inner -> RawExpr m t -> Bool
          allReadsRowLocal resA targetD ixV prodSh iSh = goE
            where
              targetC = resA targetD
              isOuterFst :: forall m2 k2. RawIx m2 k2 -> Bool
              isOuterFst = \case
                RIxFst (RIxVar v s) -> nameId v == ixV && isJust (eqSIx s prodSh)
                RIxTag _ a -> isOuterFst a
                RIxUntag a -> isOuterFst a
                RIxApplyIso (IsoRefl _) a -> isOuterFst a
                _ -> False
              isRowIx :: forall m2 k2. RawIx m2 k2 -> Bool
              isRowIx = \case
                RIxVar v s -> nameId v == ixV && isJust (eqSIx s prodSh)
                RIxPair a b -> isOuterFst a && isJust (eqSIx (rawIxShape b) iSh)
                RIxTag _ a -> isRowIx a
                RIxUntag a -> isRowIx a
                RIxApplyIso (IsoRefl _) a -> isRowIx a
                _ -> False
              goIx :: forall m2 k2. RawIx m2 k2 -> Bool
              goIx = \case
                RIxPair a b -> goIx a && goIx b
                RIxFst a -> goIx a
                RIxSnd a -> goIx a
                RIxInL _ a -> goIx a
                RIxInR _ b -> goIx b
                RIxTag _ a -> goIx a
                RIxUntag a -> goIx a
                RIxApplyIso _ a -> goIx a
                RIxApplyPrism _ a -> goIx a
                RIxFromOrd _ e' -> goE e'
                _ -> True
              goH :: forall m2 ts. HExprArgs m2 ts -> Bool
              goH HANil = True
              goH (HACons e' r) = goE e' && goH r
              goE :: forall m2 c. RawExpr m2 c -> Bool
              goE = \case
                EOrd _ ix -> goIx ix
                EUnOp _ _ x -> goE x
                EBinOp _ _ x y -> goE x && goE y
                ECmp _ _ x y -> goE x && goE y
                ESelect _ c t f -> goE c && goE t && goE f
                EIf _ c t f -> goE c && goE t && goE f
                ELet _ _ r bd -> goE r && goE bd
                ECast _ x -> goE x
                ERealPart _ x -> goE x
                EImagPart _ x -> goE x
                EMkComplex _ r im -> goE r && goE im
                EIndex _ sNode ix ->
                  goIx ix && (resA (rawNodeDigest sNode) /= targetC || isRowIx ix)
                EReduce _ _ _ b bd -> binderId b == ixV || goE bd
                EScalarPrim _ _ args -> goH args
                EAnnotate _ _ x -> goE x
                EGuardedAffine {} -> False
                ERunSTScalar {} -> False
                _ -> True
       in fgnKind srcN == NKFor
            && fgnKind dstN == NKFor
            && fgnDomain srcN == fgnDomain dstN
            && not (fgeCanCluster e)
            && nodeRowLocalOk srcN
            && nodeRowLocalOk dstN
            && case fgnRaw dstN of
              SomeRawNode (NFor _ prodSh@(SIxProd _ iSh) b body) ->
                allReadsRowLocal (resolveDigestKey (fgAliases fg)) (fgnDigest srcN) (binderId b) prodSh iSh body
              _ -> False
    _ -> False
