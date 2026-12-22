{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Shared Phase-1 structural pattern recognizers (triangular\/banded layouts,
-- N-D axis permutations, row-local access patterns), Roofline cost environment,
-- edge-eligibility guardrails, and separator layout selection.
--
-- Consumed identically by "Janus.Tensor.Compile.ILP.Phase1MILP",
-- "Janus.Tensor.Compile.ILP.Greedy", and "Janus.Tensor.Compile.ILP.Phase1".
module Janus.Tensor.Compile.ILP.EdgePrune
  ( -- * Structural Patterns, Permutations & Row-Local Access
    extractAxisSpan,
    detectStructuralLayouts,
    detectStructuralLayoutsIn,
    matchPurePermNDNode,
    isRowLocalEdge,
    isBatchableScalarRedNode,
    canBatchScalarRedPair,

    -- * Unified Phase-1 Roofline Cost Environment
    Phase1CostEnv (..),
    buildPhase1CostEnv,
    layoutWriteDeltaCost,

    -- * Edge-Eligibility & Guardrail Analysis
    EdgePruneResult (..),
    analyzeEdgePrune,
    computeMaxMuls,
    edgeAssocUnpackOk,

    -- * Shared Layout Preference & Separator Candidate Selection
    edgePrefAxis,
    edgeAllPrefAxes,
    separatorLayoutsFor,
  )
where

import Control.Applicative ((<|>))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    PerfCalibrationSource (..),
    cpuEffectiveBandwidth,
    gpuEffectiveBandwidth,
    hardwareMemBandwidth,
    hardwarePeakFlopsFor,
    hardwareTranscFlopsFor,
  )
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.DagWalk (STCostSummary (..))
import Janus.Tensor.Compile.FusionAlgebra (defaultRowLocalBudget)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    IndexWalkPolicy (..),
    LayoutFlags (..),
    allExprIndices,
    classifyLayout,
    effComputePeaks,
    evalSIxSafe,
    icPeakFlopsFor,
    icTranscFlopsFor,
    layoutIndexAluFlops,
    scalarKindBytes,
    scalarKindTag,
    sixIsKnown,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( ContractTreeCandidate (..),
    EdgeRole (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    SomeRawNode (..),
    fgInEdges,
    fgOutEdges,
    fgnWorkElems,
  )
import Janus.Tensor.Compile.Layout
  ( DiagMode (..),
    TensorLayout (..),
    bandedDiagonalLayout,
    candidateLayoutsForShapeWithPrefs,
    layoutPhysicalSize,
    packedLowerTriLayout,
    packedUpperTriLayout,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Verified (resolveDigestKey)
import Janus.Tensor.Foil (S (VoidS), binderId, nameId)
import Janus.Tensor.IR
  ( Digest,
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    rawIxShape,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), IxMorph (..), SIx (..), SomeSIx (..), eqSIx, isOrdinalIdentityIso, sixFlatDims, sixStaticSize)

--------------------------------------------------------------------------------
-- 1. Structural Layouts, N-D Axis Permutations & Row-Local Access
--------------------------------------------------------------------------------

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
    let (aSp, bSp) = splitAt (length (sixFlatDims sa)) sp
    Just (bSp <> aSp)
  _ -> Nothing

extractAxisCoord :: forall m sh. Int -> RawIx m sh -> Maybe Int
extractAxisCoord lv ix = case extractAxisSpan lv ix of
  Just [ax] -> Just ax
  _ -> Nothing

matchCondBranch :: RawExpr m a -> Maybe (RawExpr m Bool, RawExpr m a, RawExpr m a)
matchCondBranch (ESelect _ c t f) = Just (c, t, f)
matchCondBranch (EIf _ c t f) = Just (c, t, f)
matchCondBranch _ = Nothing

-- | Detect 2D or 3D batched square triangular, unit-diagonal triangular,
-- diagonal, and banded @NFor@ producers to propose compressed layouts.
-- Only fires when all shape dimensions are statically known (or explicitly
-- bound in @dEnv@ via 'detectStructuralLayoutsIn').
detectStructuralLayouts :: FGNode -> [TensorLayout]
detectStructuralLayouts = detectStructuralLayoutsIn Map.empty

-- | Environment-aware variant of 'detectStructuralLayouts'.
detectStructuralLayoutsIn :: DimEnv -> FGNode -> [TensorLayout]
detectStructuralLayoutsIn dEnv n =
  let shapeKnown = case fgnShape n of SomeSIx sh -> sixIsKnown dEnv sh
   in if not shapeKnown
        then []
        else case (fgnDims n, fgnRaw n) of
          ([r, c], SomeRawNode (NFor _ _ b body))
            | r == c && r >= 8 -> detectForAxes (binderId b) r 0 1 [] body
          ([_b, r, c], SomeRawNode (NFor _ _ b body))
            | r == c && r >= 8 -> detectForAxes (binderId b) r 1 2 [0] body
          _ -> []
  where
    detectForAxes ::
      forall m a.
      (TensorScalar a) =>
      Int -> Int -> Int -> Int -> [Int] -> RawExpr m a -> [TensorLayout]
    detectForAxes lv matN axI axJ batchAxes body =
      let triCands = case matchTriMask IM.empty body of
            Just (True, dm) -> [packedUpperTriLayout [axI, axJ] batchAxes dm]
            Just (False, dm) -> [packedLowerTriLayout [axI, axJ] batchAxes dm]
            Nothing -> []
          bandCands = case matchBandMask IM.empty body of
            Just (lo, hi) -> [bandedDiagonalLayout [axI, axJ] batchAxes lo hi]
            Nothing -> []
       in triCands <> bandCands
      where
        extendAxEnv :: forall m2 c. IM.IntMap Int -> Int -> RawExpr m2 c -> IM.IntMap Int
        extendAxEnv axEnv v rhs =
          maybe (IM.delete v axEnv) (\ax -> IM.insert v ax axEnv) (matchAxisExpr axEnv rhs)

        matchAxisExpr :: forall m2 c. IM.IntMap Int -> RawExpr m2 c -> Maybe Int
        matchAxisExpr axEnv = \case
          EOrd _ ix -> extractAxisCoord lv ix
          EScalarVar _ v _ -> IM.lookup (nameId v) axEnv
          EAnnotate _ _ x -> matchAxisExpr axEnv x
          _ -> Nothing

        matchInt64Lit :: forall m2 c. (TensorScalar c) => RawExpr m2 c -> Maybe Int
        matchInt64Lit (ELit _ v) = case eqT @c @Int64 of
          Just Refl -> Just (fromIntegral v)
          Nothing -> Nothing
        matchInt64Lit _ = Nothing

        isZeroLit :: forall m2 t. (TensorScalar t) => RawExpr m2 t -> Bool
        isZeroLit (ELit _ z) = z == runIdentity (scalarZeroE (Proxy @t))
        isZeroLit _ = False

        isOneLit :: forall m2 t. (TensorScalar t) => RawExpr m2 t -> Bool
        isOneLit (ELit _ o) = o == runIdentity (scalarOneE (Proxy @t))
        isOneLit _ = False

        peel :: forall m2 t r. (forall m3. IM.IntMap Int -> RawExpr m3 t -> r) -> IM.IntMap Int -> RawExpr m2 t -> r
        peel k axEnv = \case
          ELet _ b rhs x -> peel k (extendAxEnv axEnv (binderId b) rhs) x
          EAnnotate _ _ x -> peel k axEnv x
          e -> k axEnv e

        matchTriMask :: forall m2 t. (TensorScalar t) => IM.IntMap Int -> RawExpr m2 t -> Maybe (Bool, DiagMode)
        matchTriMask = peel $ \axEnv e -> case matchCondBranch e of
          Nothing -> Nothing
          Just (cond, tBr, fBr)
            | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv False cond,
              isUnitDiagFallback axEnv fBr ->
                Just (isUpper, DiagImplicitUnit)
            | isEqCond axEnv False cond,
              isOneLit tBr,
              Just (isUpper, DiagImplicitZero) <- matchTriMask axEnv fBr ->
                Just (isUpper, DiagImplicitUnit)
            | isZeroLit fBr,
              Just (isUpper, DiagStored) <- matchTriCond axEnv False cond,
              hasUnitDiagOnEq axEnv tBr ->
                Just (isUpper, DiagImplicitUnit)
            | isZeroLit fBr -> matchTriCond axEnv False cond
            | isZeroLit tBr -> matchTriCond axEnv True cond
            | otherwise -> Nothing

        isUnitDiagFallback :: forall m2 t. (TensorScalar t) => IM.IntMap Int -> RawExpr m2 t -> Bool
        isUnitDiagFallback = peel $ \axEnv e -> case matchCondBranch e of
          Just (c, t, f) ->
            (isEqCond axEnv False c && isOneLit t && isZeroLit f)
              || (isEqCond axEnv True c && isZeroLit t && isOneLit f)
          Nothing -> False

        hasUnitDiagOnEq :: forall m2 t. (TensorScalar t) => IM.IntMap Int -> RawExpr m2 t -> Bool
        hasUnitDiagOnEq = peel $ \axEnv e -> case matchCondBranch e of
          Just (c, t, _) -> isEqCond axEnv False c && isOneLit t
          Nothing -> False

        isEqCond :: forall m2. IM.IntMap Int -> Bool -> RawExpr m2 Bool -> Bool
        isEqCond axEnv invert = \case
          ECmp _ op0 lhs rhs
            | (matchAxisExpr axEnv lhs == Just axI && matchAxisExpr axEnv rhs == Just axJ)
                || (matchAxisExpr axEnv lhs == Just axJ && matchAxisExpr axEnv rhs == Just axI) ->
                (if invert then invertOp op0 else op0) == CEq
          _ -> False

        matchTriCond :: forall m2. IM.IntMap Int -> Bool -> RawExpr m2 Bool -> Maybe (Bool, DiagMode)
        matchTriCond axEnv invert = \case
          ECmp _ op0 lhs rhs
            | matchAxisExpr axEnv lhs == Just axI && matchAxisExpr axEnv rhs == Just axJ ->
                case if invert then invertOp op0 else op0 of
                  CLe -> Just (True, DiagStored)
                  CLt -> Just (True, DiagImplicitZero)
                  CGe -> Just (False, DiagStored)
                  CGt -> Just (False, DiagImplicitZero)
                  _ -> Nothing
            | matchAxisExpr axEnv lhs == Just axJ && matchAxisExpr axEnv rhs == Just axI ->
                case if invert then invertOp op0 else op0 of
                  CLe -> Just (False, DiagStored)
                  CLt -> Just (False, DiagImplicitZero)
                  CGe -> Just (True, DiagStored)
                  CGt -> Just (True, DiagImplicitZero)
                  _ -> Nothing
          _ -> Nothing

        matchBandMask :: forall m2 t. (TensorScalar t) => IM.IntMap Int -> RawExpr m2 t -> Maybe (Int, Int)
        matchBandMask = peel $ \axEnv e -> case matchCondBranch e of
          Just (cond, _, fBr) | isZeroLit fBr -> matchBandCond axEnv False cond
          Just (cond, tBr, _) | isZeroLit tBr -> matchBandCond axEnv True cond
          _ -> Nothing

        matchBandCond :: forall m2. IM.IntMap Int -> Bool -> RawExpr m2 Bool -> Maybe (Int, Int)
        matchBandCond axEnv invert cond
          | isEqCond axEnv invert cond = Just (0, 0)
          | not invert = case cond of
              ECmp _ op0 (EUnOp _ UAbs (EBinOp _ BSub lhs rhs)) bwExpr
                | Just bw <- matchInt64Lit bwExpr,
                  (matchAxisExpr axEnv lhs == Just axI && matchAxisExpr axEnv rhs == Just axJ)
                    || (matchAxisExpr axEnv lhs == Just axJ && matchAxisExpr axEnv rhs == Just axI) ->
                    case op0 of
                      CLe | bw >= 0 && (2 * bw + 1) < matN -> Just (-bw, bw)
                      CLt | bw >= 1 && (2 * (bw - 1) + 1) < matN -> Just (-(bw - 1), bw - 1)
                      _ -> Nothing
              EBinOp _ BAnd c1 c2 -> do
                (lo1, hi1) <- matchHalfBand axEnv c1
                (lo2, hi2) <- matchHalfBand axEnv c2
                lo <- lo1 <|> lo2
                hi <- hi1 <|> hi2
                if hi >= lo && (hi - lo + 1) < matN then Just (lo, hi) else Nothing
              _ -> Nothing
          | otherwise = Nothing

        matchHalfBand :: forall m2. IM.IntMap Int -> RawExpr m2 Bool -> Maybe (Maybe Int, Maybe Int)
        matchHalfBand axEnv = \case
          ECmp _ op0 (EBinOp _ BSub lhs rhs) kExpr
            | Just k <- matchInt64Lit kExpr ->
                if matchAxisExpr axEnv lhs == Just axJ && matchAxisExpr axEnv rhs == Just axI
                  then case op0 of
                    CGe -> Just (Just k, Nothing)
                    CGt -> Just (Just (k + 1), Nothing)
                    CLe -> Just (Nothing, Just k)
                    CLt -> Just (Nothing, Just (k - 1))
                    _ -> Nothing
                  else
                    if matchAxisExpr axEnv lhs == Just axI && matchAxisExpr axEnv rhs == Just axJ
                      then case op0 of
                        CLe -> Just (Just (-k), Nothing)
                        CLt -> Just (Just (-(k - 1)), Nothing)
                        CGe -> Just (Nothing, Just (-k))
                        CGt -> Just (Nothing, Just (-(k + 1)))
                        _ -> Nothing
                      else Nothing
          _ -> Nothing

        invertOp = \case
          CLe -> CGt; CLt -> CGe; CGe -> CLt; CGt -> CLe; CEq -> CNe; CNe -> CEq

-- | Recognize a pure N-D axis-permutation node ('NFor' indexing with an exact
-- axis permutation, or 'NReindex' 'IsoSwap').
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

-- | True iff @n@ is a single-element ('SIxUnit') reduction 'NFor' eligible for
-- horizontal scalar-reduction batching with uniform reduction extent @>= minDim@.
isBatchableScalarRedNode :: Int -> FGNode -> Bool
isBatchableScalarRedNode minDim n =
  fgnKind n == NKFor
    && fgnNumElems n == 1
    && fgnHasReduce n
    && not (fgnHasST n)
    && not (fgnHasWhile n)
    && maybe False (>= minDim) (fgnReduceDim n)
    && isNothing (matchPurePermNDNode n)

-- | True iff two nodes form a matching pair of horizontally batchable scalar
-- reductions sharing the same uniform reduction extent @>= minDim@.
canBatchScalarRedPair :: Int -> FGNode -> FGNode -> Bool
canBatchScalarRedPair minDim na nb =
  isBatchableScalarRedNode minDim na
    && isBatchableScalarRedNode minDim nb
    && fgnReduceDim na == fgnReduceDim nb

-- | Predicate testing whether a non-pointwise same-domain @NKFor -> NKFor@
-- edge over @SIxProd outer inner@ is strictly row-local within the 32 KiB
-- L1\/@__shared__@ row budget (requiring both @outer@ and @inner@ dimensions
-- to be statically known or bound in @fgDimEnv@).
isRowLocalEdge :: ILPPhase1Config -> FusionGraph -> FGEdge -> Bool
isRowLocalEdge cfg fg e =
  case (IM.lookup (fgeSrc e) (fgNodes fg), IM.lookup (fgeDst e) (fgNodes fg)) of
    (Just srcN, Just dstN) ->
      let cm = p1CostModel cfg
          dEnv = fgDimEnv fg
          minOuterPar = case p1HardwareProfile cfg of
            HWProfileGPU gp -> max 4 (gpuNumSMs gp `div` 2)
            HWProfileCPU cp -> max 2 (cpuNumCores cp)
          minInnerDim = if p1TargetCUDA cfg then 64 else 2
          nodeRowLocalOk nd = case fgnRaw nd of
            SomeRawNode (NFor _ (SIxProd oSh iSh) _ _)
              | sixIsKnown dEnv oSh && sixIsKnown dEnv iSh ->
                  let oDim = evalSIxSafe (icDefaultDynExtent cm) dEnv oSh
                      iDim = evalSIxSafe (icDefaultDynExtent cm) dEnv iSh
                      rowB = iDim * fgnElemBytes nd
                   in oDim >= minOuterPar
                        && iDim >= minInnerDim
                        && rowB > 0
                        && rowB <= defaultRowLocalBudget
                        && not (fgnHasST nd)
                        && not (fgnHasReduce nd)
            _ -> False
          resA = resolveDigestKey (fgAliases fg)
          targetC = resA (fgnDigest srcN)
       in fgnKind srcN == NKFor
            && fgnKind dstN == NKFor
            && fgnDomain srcN == fgnDomain dstN
            && not (fgeCanCluster e)
            && nodeRowLocalOk srcN
            && nodeRowLocalOk dstN
            && case fgnRaw dstN of
              SomeRawNode (NFor _ prodSh@(SIxProd _ iSh) b body) ->
                let ixV = binderId b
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
                      RIxPair a b' -> isOuterFst a && isJust (eqSIx (rawIxShape b') iSh)
                      RIxTag _ a -> isRowIx a
                      RIxUntag a -> isRowIx a
                      RIxApplyIso (IsoRefl _) a -> isRowIx a
                      _ -> False
                 in allExprIndices
                      (IndexWalkPolicy {iwpAllowReduce = const True, iwpAllowSTReads = True})
                      (\sNode ix -> resA (rawNodeDigest sNode) /= targetC || isRowIx ix)
                      body
              _ -> False
    _ -> False

--------------------------------------------------------------------------------
-- 2. Unified Phase-1 Roofline Cost Environment (Backed by `ILP.Cost`)
--------------------------------------------------------------------------------

data Phase1CostEnv = Phase1CostEnv
  { pceTimeScale :: !Double,
    pceTierBwFor :: !(Int -> Double),
    pceEffStdPeak :: !(FGNode -> Double),
    pceEffTranscPeak :: !(FGNode -> Double),
    pceCompCostTotal :: !(FGNode -> Double),
    pceRootWriteCostOf :: !(FGNode -> Double),
    pceWriteCostOf :: !(FGNode -> Double),
    pceReadCostOf :: !(FGNode -> FGNode -> Double -> Double),
    pceLaunchCostOf :: !(FGNode -> Double),
    pceInlineEdgeUnitCost :: !(FGNode -> FGNode -> FGEdge -> Double),
    pceRelEdgeMult :: !(FGEdge -> Double),
    pceMatBoundOf :: !(FGNode -> Double)
  }

buildPhase1CostEnv :: ILPPhase1Config -> FusionGraph -> Phase1CostEnv
buildPhase1CostEnv cfg fg =
  Phase1CostEnv
    { pceTimeScale = timeScale,
      pceTierBwFor = tierBwFor,
      pceEffStdPeak = effStdPeak,
      pceEffTranscPeak = effTranscPeak,
      pceCompCostTotal = compCostTotal,
      pceRootWriteCostOf = rootWriteCostOf,
      pceWriteCostOf = writeCostOf,
      pceReadCostOf = readCostOf,
      pceLaunchCostOf = launchCostOf,
      pceInlineEdgeUnitCost = inlineEdgeUnitCost,
      pceRelEdgeMult = relEdgeMult,
      pceMatBoundOf = matBoundOf
    }
  where
    cm = p1CostModel cfg
    hw0 = p1HardwareProfile cfg
    rootIds = fgRootIds fg
    timeScale = 1.0e8 :: Double

    workSzOf :: FGNode -> Double
    workSzOf = fromIntegral . fgnWorkElems

    tierBwFor :: Int -> Double
    tierBwFor bytes =
      let baseBw = max 1.0 (hardwareMemBandwidth hw0)
          workBytes = max 64 (2 * bytes)
          effHwBw = case hw0 of
            HWProfileCPU cp -> cpuEffectiveBandwidth cp workBytes
            HWProfileGPU gp -> gpuEffectiveBandwidth gp workBytes
          isMeasured = case hw0 of
            HWProfileCPU cp -> cpuPerfSource cp == PerfMeasured
            HWProfileGPU gp -> gpuPerfSource gp == PerfMeasured
          capRatio = if isMeasured then 16.0 else 3.5
          ratio = min capRatio (max 1.0 (effHwBw / baseBw))
       in max 1.0 (icMemBandwidth cm) * ratio

    gpuSMCount :: Int
    gpuSMCount = case hw0 of
      HWProfileGPU gp -> max 1 (gpuNumSMs gp)
      HWProfileCPU _ -> 64

    nodeIsPar :: FGNode -> Bool
    nodeIsPar n =
      p1TargetCUDA cfg
        || ( p1UseParallel cfg
               && ( fgnKind n == NKContract
                      || fgnWorkElems n >= 1024
                      || maybe False (>= 1024) (fgnReduceDim n)
                      || (fgnWorkElems n >= 64 && (fgnHasExpensiveOp n || fgnHasWhile n))
                  )
           )

    peaksOf :: FGNode -> (Double, Double)
    peaksOf n =
      let sk = fgnScalarKind n
          (hwStd, hwTr) =
            effComputePeaks hw0 (nodeIsPar n) (fgnWorkElems n) sk (fgnKind n == NKContract) (fgnHasWhile n)
          cmStdScale = icPeakFlopsFor cm sk / max 1.0 (hardwarePeakFlopsFor hw0 (scalarKindTag sk) (scalarKindBytes sk))
          cmTrScale = icTranscFlopsFor cm sk / max 1.0 (hardwareTranscFlopsFor hw0 (scalarKindTag sk) (scalarKindBytes sk))
       in (max 1.0e6 (hwStd * cmStdScale), max 1.0e6 (hwTr * cmTrScale))

    effStdPeak = fst . peaksOf
    effTranscPeak = snd . peaksOf

    compCostTotal :: FGNode -> Double
    compCostTotal n =
      let barLat = icBarrierLatency cm
          serStep = icSerialStepSec cm
          sk = fgnScalarKind n
       in case fgnKind n of
            NKInput -> 0.0
            NKScanSeq ->
              let stepDepth = max 1.0 (min 4.0 (fgnComputeCost n / 2.0))
                  serFlopRate =
                    if p1TargetCUDA cfg
                      then max 1.0e7 (icPeakFlopsFor cm sk / fromIntegral (max 1 (gpuSMCount * 64)))
                      else max 1.0e8 (icSingleCoreFlopsF64 cm)
                  perElemT = max (serStep * stepDepth) (fgnComputeCost n / serFlopRate)
               in timeScale * workSzOf n * perElemT
            NKAssocScan ->
              let accB = max (fgnElemBytes n) (fgnMonoidAccBytes n)
                  scanBytes = 3.0 * workSzOf n * fromIntegral accB
                  memT = scanBytes / tierBwFor (max 64 (round (min 1.0e9 scanBytes)))
                  compT = workSzOf n * (fgnComputeCost n / effStdPeak n)
               in timeScale * (max compT memT + 2.0 * barLat)
            k
              | k `elem` [NKRunST, NKRunSTMulti],
                Just stc <- fgnSTCost n ->
                  let parStdFl = stBlisFlops stc + max 0.0 (stParFlops stc - stParTranscFlops stc)
                      parPeak = max 1.0e7 (icPeakFlopsFor cm sk)
                      parTrPeak = max 1.0e6 (icTranscFlopsFor cm sk)
                      serPeak =
                        if p1TargetCUDA cfg
                          then max 1.0e7 (parPeak / fromIntegral (max 1 (gpuSMCount * 32)))
                          else max 1.0e8 (icSingleCoreFlopsF64 cm)
                      parT = parStdFl / parPeak + stParTranscFlops stc / parTrPeak
                      serT = max (stSerialSteps stc * serStep) (stSerialFlops stc / serPeak)
                      wsBytes = max 64 (round (min 1.0e9 (stMemBytes stc / max 1.0 (1.0 + stNumBarriers stc))))
                      memT = stMemBytes stc / tierBwFor wsBytes
                      barT = stNumBarriers stc * barLat
                   in timeScale * (max (parT + serT) memT + barT)
            _ ->
              let stdFl = max 0.0 (fgnComputeCost n - fgnTranscCost n)
                  trFl = max 0.0 (fgnTranscCost n)
                  stdT = workSzOf n * (stdFl / effStdPeak n)
                  trT = workSzOf n * (trFl / effTranscPeak n)
                  trPenalty =
                    if fgnKind n == NKReindex && isJust (matchPurePermNDNode n)
                      then
                        let nBytes = fromIntegral (fgnNumElems n * fgnElemBytes n) :: Double
                            baseBw = tierBwFor (fgnNumElems n * fgnElemBytes n)
                            trRatio = max 0.15 (min 1.0 (icTransposeBwRatio cm))
                         in (1.0 / trRatio - 1.0) * (nBytes / baseBw)
                      else 0.0
               in timeScale * (stdT + trT + trPenalty)

    rootWriteCostOf n
      | fgnKind n == NKInput = 0.0
      | otherwise =
          let nBytes = fgnNumElems n * fgnElemBytes n
           in timeScale * icWriteWeight cm * (fromIntegral nBytes / tierBwFor nBytes)

    writeCostOf n
      | fgnKind n == NKInput || IS.member (fgnId n) rootIds = 0.0
      | otherwise = rootWriteCostOf n

    readCostOf srcN dstN mult =
      let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
          effBytes =
            fromIntegral (fgnElemBytes srcN)
              * min (fromIntegral (fgnNumElems srcN) * 4.0) (workSzOf dstN * mult)
       in timeScale * icReadWeight cm * (effBytes / tierBwFor srcBytes)

    launchCost = timeScale * icLaunchLatency cm

    launchCostOf n
      | p1TargetCUDA cfg =
          if fgnKind n == NKFor && fgnWorkElems n <= 256 && maybe True (< 256) (fgnReduceDim n)
            then 0.2 * launchCost
            else launchCost
      | p1UseParallel cfg
          && ( fgnWorkElems n >= 1024
                 || fgnKind n == NKContract
                 || maybe False (>= 1024) (fgnReduceDim n)
             ) =
          launchCost
      | otherwise = min launchCost (timeScale * 3.0e-9)

    matBoundOf n =
      writeCostOf n
        + 2.0 * launchCostOf n
        + sum
          [ maybe 0.0 (\dstN -> readCostOf n dstN (fgeMult e)) (IM.lookup (fgeDst e) (fgNodes fg))
            | e <- fgOutEdges fg (fgnId n)
          ]

    inlineEdgeUnitCost srcN dstN e
      | fgnIsContigView srcN = 0.0
      | otherwise =
          let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
              bwRatio = max 1.0 (tierBwFor srcBytes / max 1.0 (icMemBandwidth cm))
              strideC = timeScale * workSzOf srcN * (icStridedGatherPenalty cm / bwRatio) * fgeStridePenalty e
              parLossC =
                if not (p1TargetCUDA cfg) && p1UseParallel cfg && fgnWorkElems srcN >= 256 && fgnWorkElems dstN < 256
                  then 3.0 * compCostTotal srcN
                  else 0.0
           in strideC + parLossC

    relEdgeMult e =
      let srcSz = maybe 1.0 (fromIntegral . max 1 . fgnNumElems) (IM.lookup (fgeSrc e) (fgNodes fg))
          dstSz = maybe 1.0 workSzOf (IM.lookup (fgeDst e) (fgNodes fg))
       in fgeMult e * (dstSz / srcSz)

layoutWriteDeltaCost ::
  ILPPhase1Config ->
  Phase1CostEnv ->
  FGNode ->
  [Int] ->
  TensorLayout ->
  Double
layoutWriteDeltaCost cfg pce n allPrefAxes lay =
  let cm = p1CostModel cfg
      dims = fgnDims n
      lf = classifyLayout (length dims) lay
      physElems = layoutPhysicalSize dims lay
      hasOrthogonalReads = Set.size (Set.fromList allPrefAxes) >= 2
      stagingExtraElems =
        if lfIsNonRow lf && not (lfIsCompactStruct lf) && fgnKind n `elem` [NKKernelPrim, NKRunST, NKRunSTMulti]
          then fgnNumElems n
          else 0
      nonRowWriteExtraElems
        | not (lfIsNonRow lf) || lfIsCompactStruct lf = 0
        | lfIsTiled lf && hasOrthogonalReads && not (p1TargetCUDA cfg) = 0
        | fgnKind n == NKContract = fgnNumElems n
        | p1TargetCUDA cfg = (fgnNumElems n * 3) `div` 4
        | not (lfIsStrided lf) = fgnNumElems n `div` 2
        | otherwise = 0
      deltaElems = fromIntegral (physElems - fgnNumElems n + stagingExtraElems + nonRowWriteExtraElems) :: Double
      aluWriteC =
        pceTimeScale pce
          * fromIntegral (fgnNumElems n)
          * (layoutIndexAluFlops lay / max 1.0 (pceEffStdPeak pce n))
   in pceTimeScale pce
        * icWriteWeight cm
        * (deltaElems * fromIntegral (fgnElemBytes n) / pceTierBwFor pce (max 64 (physElems * fgnElemBytes n)))
        + aluWriteC

--------------------------------------------------------------------------------
-- 3. Shared Edge-Eligibility & Guardrail Analysis
--------------------------------------------------------------------------------

edgeAssocUnpackOk :: FusionGraph -> FGEdge -> Bool
edgeAssocUnpackOk fg e =
  case (IM.lookup (fgeSrc e) (fgNodes fg), IM.lookup (fgeDst e) (fgNodes fg)) of
    (Just srcN, Just dstN) ->
      let resolveA = resolveDigestKey (fgAliases fg)
          scanCanon = resolveA (fgnDigest srcN)
       in fgnKind srcN == NKAssocScan
            && fgnKind dstN == NKFor
            && not (IS.member (fgeSrc e) (fgRootIds fg))
            && length (fgOutEdges fg (fgeSrc e)) == 1
            && case (fgnRaw srcN, fgnRaw dstN) of
              (SomeRawNode (NAssocScan _ _ scanSh _ :: RawNode VoidS sIx scanA), SomeRawNode (NFor _ (SIxProd oSh iSh) b body))
                | Just Refl <- eqSIx oSh scanSh,
                  Just innerK <- sixStaticSize iSh,
                  innerK >= 2 && innerK <= 8 ->
                    unpackExprOk resolveA scanCanon (binderId b) innerK (Proxy @scanA) body
              _ -> False
    _ -> False
  where
    unpackExprOk ::
      forall m scanA t.
      (Typeable scanA) =>
      (Digest -> Digest) -> Digest -> Int -> Int -> Proxy scanA -> RawExpr m t -> Bool
    unpackExprOk resolveA scanCanon ixV2 innerK _ =
      allExprIndices
        (IndexWalkPolicy {iwpAllowReduce = const False, iwpAllowSTReads = False})
        ( \(n :: RawNode m2 j c) ix ->
            resolveA (rawNodeDigest n) /= scanCanon
              || (isJust (eqT @c @scanA) && isRowIdx ix)
        )
      where
        isRowIdx :: forall m2 k. RawIx m2 k -> Bool
        isRowIdx = \case
          RIxFst (RIxVar v _) -> nameId v == ixV2
          RIxFromOrd _ (EBinOp _ BQuot (EOrd _ (RIxVar v _)) (ELit _ (k :: c)))
            | Just Refl <- eqT @c @Int64 -> nameId v == ixV2 && k == fromIntegral innerK
          RIxApplyIso iso a -> isOrdinalIdentityIso iso && isRowIdx a
          _ -> False

computeMaxMuls ::
  (FGEdge -> Bool) ->
  (FGNode -> Double) ->
  (FGNode -> Double) ->
  FusionGraph ->
  IM.IntMap Double
computeMaxMuls canInlEdge compCostOf matBoundOf fg =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      srcSzOf nid = maybe 1.0 (fromIntegral . max 1 . fgnNumElems) (IM.lookup nid nodeMap)
      dstSzOf nid = maybe 1.0 (fromIntegral . fgnWorkElems) (IM.lookup nid nodeMap)
      step acc nid =
        case IM.lookup nid nodeMap of
          Nothing -> acc
          Just n ->
            let srcSz = srcSzOf nid
                fromConsumers =
                  sum
                    [ fgeMult e * (dstSzOf (fgeDst e) / srcSz) * IM.findWithDefault 1.0 (fgeDst e) acc
                      | e <- fgOutEdges fg nid,
                        canInlEdge e
                    ]
                cc = compCostOf n
                econCap = if cc > 0.0 then max 16.0 (1.0 + 4.0 * (matBoundOf n / cc)) else 1.0e4
             in IM.insert nid (min econCap (min 1.0e4 (1.0 + fromConsumers))) acc
   in foldl' step IM.empty (reverse (map fgnId nodes))

data EdgePruneResult = EdgePruneResult
  { epCrossesLicm :: !(Int -> Int -> Bool),
    epScanSeqBlocksFusion :: !(Int -> Int -> Bool),
    epDeferBreakEdges :: !(Set.Set (Int, Int)),
    epEffCanCluster :: !(FGEdge -> Bool),
    epEffCanInline :: !(FGEdge -> Bool),
    epIsRowLocalCand :: !(FGEdge -> Bool),
    epEdgeAssocUnpackOk :: !(FGEdge -> Bool),
    epMinMuls :: !(IM.IntMap Double),
    epMaxMuls :: !(IM.IntMap Double)
  }

analyzeEdgePrune :: ILPPhase1Config -> FusionGraph -> Phase1CostEnv -> Int -> EdgePruneResult
analyzeEdgePrune cfg fg pce maxRank =
  EdgePruneResult
    { epCrossesLicm = crossesLicm,
      epScanSeqBlocksFusion = scanSeqBlocksFusion,
      epDeferBreakEdges = deferBreakEdges,
      epEffCanCluster = effCanCluster,
      epEffCanInline = effCanInline,
      epIsRowLocalCand = isRowLocalCandEdge,
      epEdgeAssocUnpackOk = edgeAssocUnpackOk fg,
      epMinMuls = minMuls,
      epMaxMuls = maxMuls
    }
  where
    nodeMap = fgNodes fg
    nodes = IM.elems nodeMap
    edges = fgEdges fg
    rootIds = fgRootIds fg
    relEdgeMult = pceRelEdgeMult pce
    compCostTotal = pceCompCostTotal pce
    writeCostOf = pceWriteCostOf pce
    readCostOf = pceReadCostOf pce
    launchCostOf = pceLaunchCostOf pce
    inlineEdgeUnitCost = pceInlineEdgeUnitCost pce
    matBoundOf = pceMatBoundOf pce

    minMuls =
      let step acc nid =
            case IM.lookup nid nodeMap of
              Nothing -> acc
              Just n ->
                let val =
                      if IS.member nid rootIds || not (fgnInlinable n)
                        then 1.0
                        else
                          let outs = [relEdgeMult e * IM.findWithDefault 1.0 (fgeDst e) acc | e <- fgOutEdges fg nid, fgeCanInline e]
                           in if null outs then 1.0 else min 1.0 (minimum outs)
                 in IM.insert nid val acc
       in foldl' step IM.empty (reverse (map fgnId nodes))

    minInlineEdgeCost e =
      case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
        (Just srcN, Just dstN) ->
          relEdgeMult e * IM.findWithDefault 1.0 (fgeDst e) minMuls * (compCostTotal srcN + inlineEdgeUnitCost srcN dstN e)
        _ -> 0.0

    isContractOpRole (RoleContractOp _) = True
    isContractOpRole _ = False

    hasIterMix =
      any fgnIsLoopVariant nodes
        && any (\n -> not (fgnIsLoopVariant n) && fgnKind n /= NKInput) nodes

    crossesLicm u v =
      hasIterMix
        && case (IM.lookup u nodeMap, IM.lookup v nodeMap) of
          (Just nu, Just nv) -> fgnIsLoopVariant nu /= fgnIsLoopVariant nv
          _ -> False

    scanSeqBlocksFusion u v =
      case (IM.lookup u nodeMap, IM.lookup v nodeMap) of
        (Just nu, Just nv) ->
          let isScanPair =
                (fgnKind nu == NKScanSeq && fgnKind nv == NKFor)
                  || (fgnKind nv == NKScanSeq && fgnKind nu == NKFor)
              forNode = if fgnKind nu == NKFor then nu else nv
           in isScanPair
                && ( (p1TargetCUDA cfg && fgnNumElems forNode >= 2048)
                       || ( not (p1TargetCUDA cfg)
                              && p1UseParallel cfg
                              && fgnNumElems forNode >= 4096
                              && (fgnHasExpensiveOp forNode || fgnComputeCost forNode >= 8.0)
                          )
                   )
        _ -> False

    baseEdgeCanInline e
      | not (fgeCanInline e) = False
      | otherwise =
          case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
            (Just srcN, Just dstN)
              | fgnIsContigView srcN -> True
              | crossesLicm (fgeSrc e) (fgeDst e) && fgnNumElems srcN > 1 -> False
              | scanSeqBlocksFusion (fgeSrc e) (fgeDst e) -> False
              | otherwise ->
                  let rm = relEdgeMult e
                      isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
                      astMult = if isContractOp then 1 else max 1 (min 32 (round rm :: Int))
                      cc = compCostTotal srcN
                      minInlCost = minInlineEdgeCost e
                      maxMatCost = cc + writeCostOf srcN + launchCostOf srcN + readCostOf srcN dstN (fgeMult e)
                      srcOuts = fgOutEdges fg (fgeSrc e)
                      expensiveMultiRef = fgnComputeCost srcN >= 20.0 && rm >= 1.8
                      largeAstMultiRef = not isContractOp && fgnAstSize srcN >= 24 && rm >= 1.9
                      singleEdgeAstBlowup = not isContractOp && fgnAstSize srcN * astMult > 160
                      expensiveContractProl =
                        isContractOp
                          && fgnKind srcN == NKFor
                          && ( (fgnHasExpensiveOp srcN && (rm > 1.05 || length srcOuts >= 2))
                                 || ( let dstWork = fgnComputeCost dstN * fromIntegral (fgnWorkElems dstN)
                                          srcInNonScalar =
                                            length
                                              [ ()
                                                | ie <- fgInEdges fg (fgeSrc e),
                                                  maybe False (\p -> fgnNumElems p > 1) (IM.lookup (fgeSrc ie) nodeMap)
                                              ]
                                       in dstWork >= 65536.0
                                            && fgnNumElems srcN >= 4096
                                            && ( (srcInNonScalar >= 2 && (rm > 1.05 || length srcOuts >= 2 || fgnNumElems srcN >= 16384))
                                                   || (rm >= 2.0 && fgnAstSize srcN >= 8)
                                                   || length srcOuts >= 2
                                               )
                                    )
                             )
                   in not
                        ( (rm > 1.5 && cc > 0.0 && minInlCost > 2.5 * maxMatCost)
                            || expensiveMultiRef
                            || largeAstMultiRef
                            || singleEdgeAstBlowup
                            || expensiveContractProl
                        )
            _ -> False

    transAstMap =
      let step acc nid =
            case IM.lookup nid nodeMap of
              Nothing -> acc
              Just n ->
                let inAst =
                      sum
                        [ case IM.lookup (fgeSrc e) nodeMap of
                            Just srcN
                              | baseEdgeCanInline e && not (fgnIsContigView srcN) ->
                                  let isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
                                      astMult = if isContractOp then 1 else max 1 (min 32 (round (relEdgeMult e) :: Int))
                                   in min 240 (astMult * IM.findWithDefault (fgnAstSize srcN) (fgeSrc e) acc)
                            _ -> 0
                          | e <- fgInEdges fg nid
                        ]
                 in IM.insert nid (min 400 (fgnAstSize n + inAst)) acc
       in foldl' step IM.empty (map fgnId nodes)

    transHasExpMap =
      let step acc nid =
            case IM.lookup nid nodeMap of
              Nothing -> acc
              Just n ->
                let inExp =
                      any
                        ( \e ->
                            case IM.lookup (fgeSrc e) nodeMap of
                              Just srcN ->
                                baseEdgeCanInline e
                                  && not (fgnIsContigView srcN)
                                  && IM.findWithDefault (fgnHasExpensiveOp srcN) (fgeSrc e) acc
                              Nothing -> False
                        )
                        (fgInEdges fg nid)
                 in IM.insert nid (fgnHasExpensiveOp n || inExp) acc
       in foldl' step IM.empty (map fgnId nodes)

    baseEstPiMap =
      let step acc nid =
            let lo =
                  foldl'
                    ( \best e ->
                        let p = fgeSrc e
                         in if maybe True (\pn -> fgnKind pn == NKInput) (IM.lookup p nodeMap)
                              then best
                              else
                                let pLo = IM.findWithDefault 0 p acc
                                    inc = if not (fgeCanCluster e) && not (baseEdgeCanInline e) then 1 else 0
                                 in min maxRank (max best (pLo + inc))
                    )
                    (0 :: Int)
                    (fgInEdges fg nid)
             in IM.insert nid lo acc
       in foldl' step IM.empty (map fgnId nodes)

    (_, deferBreakEdges) =
      let maxDeferSpan = 4 :: Int
          maxNonInputPredBytes nid =
            foldl'
              ( \acc ie ->
                  case IM.lookup (fgeSrc ie) nodeMap of
                    Just pN | fgnKind pN /= NKInput -> max acc (fgnNumElems pN * fgnElemBytes pN)
                    _ -> acc
              )
              (0 :: Int)
              (fgInEdges fg nid)
          step (spanMap, breaks) nid =
            case IM.lookup nid nodeMap of
              Nothing -> (spanMap, breaks)
              Just dstN ->
                let dstPi = IM.findWithDefault 0 nid baseEstPiMap
                    goEdge (bestSpan, brk) e =
                      let srcId = fgeSrc e
                       in case IM.lookup srcId nodeMap of
                            Nothing -> (bestSpan, brk)
                            Just srcN ->
                              let srcPi = IM.findWithDefault 0 srcId baseEstPiMap
                                  srcSpan = IM.findWithDefault 0 srcId spanMap
                                  srcBytes = fgnNumElems srcN * fgnElemBytes srcN
                                  shrinksLargeInput = dstPi > srcPi && srcBytes > 0 && maxNonInputPredBytes srcId >= 2 * srcBytes
                               in if fgeCanCluster e && not (fgnIsContigView srcN) && fgnKind srcN /= NKInput
                                    then
                                      if dstPi - srcPi >= maxDeferSpan || shrinksLargeInput
                                        then (bestSpan, Set.insert (srcId, nid) brk)
                                        else
                                          if fgnKind srcN == NKFor && fgnKind dstN == NKFor
                                            then
                                              if dstPi > srcPi
                                                then
                                                  let cand = srcSpan + 1
                                                   in if cand >= maxDeferSpan
                                                        then (bestSpan, Set.insert (srcId, nid) brk)
                                                        else (max bestSpan cand, brk)
                                                else (max bestSpan srcSpan, brk)
                                            else (bestSpan, brk)
                                    else (bestSpan, brk)
                    (mySpan, breaks') = foldl' goEdge (0, breaks) (fgInEdges fg nid)
                 in (IM.insert nid mySpan spanMap, breaks')
       in foldl' step (IM.empty, Set.empty) (map fgnId nodes)

    effCanCluster e =
      fgeCanCluster e
        && not (Set.member (fgeSrc e, fgeDst e) deferBreakEdges)
        && not (crossesLicm (fgeSrc e) (fgeDst e))
        && not (scanSeqBlocksFusion (fgeSrc e) (fgeDst e))

    inClusDeg =
      foldl'
        (\m e -> if effCanCluster e then IM.insertWith (+) (fgeDst e) (1 :: Int) m else m)
        IM.empty
        edges

    canRelayMap =
      let step acc vid =
            case IM.lookup vid nodeMap of
              Nothing -> acc
              Just vNode ->
                let vOuts = fgOutEdges fg vid
                    edgeOk oe =
                      baseEdgeCanInline oe
                        && not (Set.member (fgeSrc oe, fgeDst oe) deferBreakEdges)
                        && ( not (effCanCluster oe && length vOuts == 1)
                               || fgnIsContigView vNode
                               || IM.findWithDefault False (fgeDst oe) acc
                           )
                    allOutInl =
                      not (IS.member vid rootIds)
                        && fgnInlinable vNode
                        && not (null vOuts)
                        && all edgeOk vOuts
                    sumOutMult = sum [relEdgeMult oe * IM.findWithDefault 1.0 (fgeDst oe) minMuls | oe <- vOuts]
                    vMatSave =
                      writeCostOf vNode
                        + launchCostOf vNode
                        + sum [maybe 0.0 (\dn -> readCostOf vNode dn (fgeMult oe)) (IM.lookup (fgeDst oe) nodeMap) | oe <- vOuts]
                    relayOk =
                      allOutInl
                        && ( sumOutMult <= 1.05
                               || ( IM.findWithDefault 0 vid inClusDeg <= 1
                                      && compCostTotal vNode * (sumOutMult - 1.0) <= 1.5 * vMatSave
                                  )
                           )
                 in IM.insert vid relayOk acc
       in foldl' step IM.empty (reverse (map fgnId nodes))

    effCanInline e
      | not (baseEdgeCanInline e) = False
      | Set.member (fgeSrc e, fgeDst e) deferBreakEdges = False
      | otherwise =
          case IM.lookup (fgeSrc e) nodeMap of
            Nothing -> False
            Just srcN
              | fgnIsContigView srcN -> True
              | otherwise ->
                  let srcOuts = fgOutEdges fg (fgeSrc e)
                      estSrcAst = IM.findWithDefault (fgnAstSize srcN) (fgeSrc e) transAstMap
                      isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
                      rm = relEdgeMult e
                      astMult = if isContractOp then 1 else max 1 (min 32 (round rm :: Int))
                      expanded = estSrcAst * astMult
                      totOutRel = sum [relEdgeMult oe | oe <- srcOuts]
                      hasTransExp = IM.findWithDefault (fgnHasExpensiveOp srcN) (fgeSrc e) transHasExpMap
                      astTooBig =
                        not isContractOp
                          && ( (expanded > 200 && (rm > 1.05 || length srcOuts >= 2))
                                 || (not (p1TargetCUDA cfg) && fgeMult e < 0.95 && fgnNumElems srcN >= 1024 && estSrcAst >= 36)
                             )
                      expTooBig =
                        (fgnHasExpensiveOp srcN && length srcOuts >= 2 && totOutRel > 2.2)
                          || (not isContractOp && hasTransExp && fgnNumElems srcN >= 256 && (rm >= 1.5 || (length srcOuts >= 2 && totOutRel > 1.8)))
                      dominatedByCluster =
                        effCanCluster e
                          && length srcOuts == 1
                          && not (IM.findWithDefault False (fgeDst e) canRelayMap)
                   in not (astTooBig || expTooBig || dominatedByCluster)

    isRowLocalCandEdge e =
      not (crossesLicm (fgeSrc e) (fgeDst e))
        && isRowLocalEdge cfg fg e

    maxMuls = computeMaxMuls effCanInline compCostTotal matBoundOf fg

--------------------------------------------------------------------------------
-- 4. Shared Layout Preference & Separator Candidate Selection
--------------------------------------------------------------------------------

edgePrefAxis :: FusionGraph -> FGNode -> FGEdge -> Maybe Int
edgePrefAxis fg srcN e =
  case fgePrefAxis e of
    Just ax -> Just ax
    Nothing ->
      let d = length (fgnDims srcN)
       in case IM.lookup (fgeDst e) (fgNodes fg) of
            Just dstN -> case fgnKind dstN of
              NKReindex
                | fgeStridePenalty e >= 0.8 && d >= 2 -> Just (d - 2)
                | otherwise -> Just (max 0 (d - 1))
              NKContract ->
                if fgeStridePenalty e >= 0.5 && d >= 2 then Just (d - 2) else Just (max 0 (d - 1))
              _ ->
                if fgeStridePenalty e >= 0.35 then Nothing else Just (max 0 (d - 1))
            Nothing -> Just (max 0 (d - 1))

edgeAllPrefAxes :: FusionGraph -> FGNode -> FGEdge -> [Int]
edgeAllPrefAxes fg srcN e =
  let roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
      treePrefs =
        case IM.lookup (fgeDst e) (fgNodes fg) of
          Just dstN | not (null roleEids) ->
            catMaybes
              [ IM.findWithDefault Nothing eid (ctcLeafPrefs ctc)
                | ctc <- fgnContractTreeCands dstN,
                  eid <- roleEids
              ]
          _ -> []
   in catMaybes [edgePrefAxis fg srcN e] <> treePrefs

separatorLayoutsFor :: ILPPhase1Config -> FusionGraph -> Bool -> Int -> [TensorLayout]
separatorLayoutsFor cfg fg isBoundaryCheck nid =
  case IM.lookup nid (fgNodes fg) of
    Nothing -> []
    Just n ->
      let dims = fgnDims n
          d = length dims
          outEs = fgOutEdges fg nid
          isTrueRoot = nid `elem` fgRootList fg
          isExtBoundary =
            fgnKind n == NKInput
              || (if isBoundaryCheck then isTrueRoot else IS.member nid (fgRootIds fg))
          isRowMajLocked = Set.member (fgnDigest n) (fgRowMajorLocked fg)
          shapeKnown = case fgnShape n of SomeSIx sh -> sixIsKnown (fgDimEnv fg) sh
          totalBytes = fgnNumElems n * fgnElemBytes n
          allPrefAxes = concatMap (edgeAllPrefAxes fg n) outEs
       in case fgnLayoutHint n of
            Just pinned | not isTrueRoot && not isRowMajLocked && shapeKnown -> [pinned]
            _ ->
              if isExtBoundary || isRowMajLocked || not shapeKnown || not (p1EnableLayoutOpt cfg) || d <= 1
                then [rowMajorLayout d]
                else
                  let hasMulti =
                        any (\e -> fgeStridePenalty e >= 0.35 || edgePrefAxis fg n e /= Just (d - 1)) outEs
                          || any (/= d - 1) allPrefAxes
                      feedsContract =
                        any (\e -> maybe False (\dn -> fgnKind dn == NKContract) (IM.lookup (fgeDst e) (fgNodes fg))) outEs
                      structCands =
                        if (d /= 2 && d /= 3) || totalBytes < 512
                          then []
                          else detectStructuralLayoutsIn (fgDimEnv fg) n
                      worthLayoutOpt =
                        totalBytes >= 4096
                          || ((feedsContract || hasMulti) && totalBytes >= 1024)
                          || not (null structCands)
                   in if not worthLayoutOpt
                        then [rowMajorLayout d]
                        else
                          let baseCands =
                                candidateLayoutsForShapeWithPrefs
                                  (p1HardwareProfile cfg)
                                  dims
                                  (fgnElemBytes n)
                                  hasMulti
                                  feedsContract
                                  allPrefAxes
                                  Nothing
                           in baseCands <> filter (`notElem` baseCands) structCands
