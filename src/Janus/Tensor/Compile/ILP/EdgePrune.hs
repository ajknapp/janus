{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Shared Phase-1 Roofline cost evaluation, edge-eligibility pruning,
-- guardrail analysis, and separator layout selection consumed identically by
-- "Janus.Tensor.Compile.ILP.Phase1MILP", "Janus.Tensor.Compile.ILP.Greedy",
-- and "Janus.Tensor.Compile.ILP.CospanSolve".
module Janus.Tensor.Compile.ILP.EdgePrune
  ( -- * Unified Phase-1 Roofline Cost Environment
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

import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (catMaybes, isJust)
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
import Janus.Tensor.Compile.DagWalk (STCostSummary (..))
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    effComputePeaks,
    icPeakFlopsFor,
    icTranscFlopsFor,
    layoutIndexAluFlops,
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
import Janus.Tensor.Compile.ILP.Patterns
  ( detectStructuralLayouts,
    isRowLocalEdge,
    matchPurePermNDNode,
  )
import Janus.Tensor.Compile.Layout
  ( TensorLayout (..),
    candidateLayoutsForShapeWithPrefs,
    layoutIsRowMajor,
    layoutPhysicalSize,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Verified (resolveDigestKey)
import Janus.Tensor.Foil (S (VoidS), binderId, nameId)
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    rawNodeDigest,
  )
import Janus.Tensor.Index (SIx (..), eqSIx, isOrdinalIdentityIso, sixStaticSize)

--------------------------------------------------------------------------------
-- 1. Unified Phase-1 Roofline Cost Environment (Backed by `ILP.Cost`)
--------------------------------------------------------------------------------

data Phase1CostEnv = Phase1CostEnv
  { pceTimeScale :: !Double,
    pceTierBwFor :: !(Int -> Double),
    pceEffStdPeak :: !(FGNode -> Double),
    pceEffTranscPeak :: !(FGNode -> Double),
    pceEffAluFlopsOf :: !(FGNode -> Double),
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
      pceEffAluFlopsOf = effStdPeak,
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
                      || (fgnWorkElems n >= 64 && (fgnHasExpensiveOp n || fgnHasWhile n))
                  )
           )

    peaksOf :: FGNode -> (Double, Double)
    peaksOf n =
      let (hwStd, hwTr) =
            effComputePeaks
              hw0
              (nodeIsPar n)
              (fgnWorkElems n)
              (fgnElemTag n)
              (fgnElemBytes n)
              (fgnKind n == NKContract)
              (fgnHasWhile n)
          cmStdScale = icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n) / max 1.0 (hardwarePeakFlopsFor hw0 (fgnElemTag n) (fgnElemBytes n))
          cmTrScale = icTranscFlopsFor cm (fgnElemTag n) (fgnElemBytes n) / max 1.0 (hardwareTranscFlopsFor hw0 (fgnElemTag n) (fgnElemBytes n))
       in (max 1.0e6 (hwStd * cmStdScale), max 1.0e6 (hwTr * cmTrScale))

    effStdPeak :: FGNode -> Double
    effStdPeak = fst . peaksOf

    effTranscPeak :: FGNode -> Double
    effTranscPeak = snd . peaksOf

    compCostTotal :: FGNode -> Double
    compCostTotal n =
      let barLat = icBarrierLatency cm
          serStep = icSerialStepSec cm
       in case fgnKind n of
            NKInput -> 0.0
            NKScanSeq ->
              let stepDepth = max 1.0 (min 4.0 (fgnComputeCost n / 2.0))
                  serFlopRate =
                    if p1TargetCUDA cfg
                      then max 1.0e7 (icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n) / fromIntegral (max 1 (gpuSMCount * 64)))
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
                      parPeak = max 1.0e7 (icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
                      parTrPeak = max 1.0e6 (icTranscFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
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

    rootWriteCostOf :: FGNode -> Double
    rootWriteCostOf n =
      if fgnKind n == NKInput
        then 0.0
        else
          let nBytes = fgnNumElems n * fgnElemBytes n
           in timeScale * icWriteWeight cm * (fromIntegral nBytes / tierBwFor nBytes)

    writeCostOf :: FGNode -> Double
    writeCostOf n =
      if fgnKind n == NKInput || IS.member (fgnId n) rootIds
        then 0.0
        else rootWriteCostOf n

    readCostOf :: FGNode -> FGNode -> Double -> Double
    readCostOf srcN dstN mult =
      let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
          effBytes =
            fromIntegral (fgnElemBytes srcN)
              * min
                (fromIntegral (fgnNumElems srcN) * 4.0)
                (workSzOf dstN * mult)
       in timeScale * icReadWeight cm * (effBytes / tierBwFor srcBytes)

    launchCost :: Double
    launchCost = timeScale * icLaunchLatency cm

    launchCostOf :: FGNode -> Double
    launchCostOf n =
      if p1TargetCUDA cfg
        then
          if fgnKind n == NKFor && fgnWorkElems n <= 256
            then 0.2 * launchCost
            else launchCost
        else
          if p1UseParallel cfg && (fgnWorkElems n >= 1024 || fgnKind n == NKContract)
            then launchCost
            else min launchCost (timeScale * 3.0e-9)

    matBoundOf :: FGNode -> Double
    matBoundOf n =
      writeCostOf n
        + 2.0 * launchCostOf n
        + sum
          [ maybe 0.0 (\dstN -> readCostOf n dstN (fgeMult e)) (IM.lookup (fgeDst e) (fgNodes fg))
            | e <- fgOutEdges fg (fgnId n)
          ]

    inlineEdgeUnitCost :: FGNode -> FGNode -> FGEdge -> Double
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

    relEdgeMult :: FGEdge -> Double
    relEdgeMult e =
      let srcSz = maybe 1.0 (fromIntegral . max 1 . fgnNumElems) (IM.lookup (fgeSrc e) (fgNodes fg))
          dstSz = maybe 1.0 workSzOf (IM.lookup (fgeDst e) (fgNodes fg))
       in fgeMult e * (dstSz / srcSz)

-- | Unified incremental write-traffic + index-ALU cost delta relative to
-- canonical row-major layout (shared between singleton separator ports and
-- multi-layout choice variables in Phase-1 MILP).
layoutWriteDeltaCost ::
  ILPPhase1Config ->
  Phase1CostEnv ->
  FGNode ->
  [Int] -> -- ^ All preferred consumer axes
  TensorLayout ->
  Double
layoutWriteDeltaCost cfg pce n allPrefAxes lay =
  let cm = p1CostModel cfg
      dims = fgnDims n
      d = length dims
      physElems = layoutPhysicalSize dims lay
      isNonRow = not (layoutIsRowMajor d lay)
      isCompactStruct = case lay of
        LayoutPackedTriangular {} -> True
        LayoutDiagonal {ldBand = Just _} -> True
        _ -> False
      isTiled = case lay of LayoutTiled {} -> True; LayoutHierarchical {} -> True; _ -> False
      isStrided = case lay of LayoutStrided {} -> True; _ -> False
      hasOrthogonalReads = Set.size (Set.fromList allPrefAxes) >= 2
      stagingExtraElems =
        if isNonRow && not isCompactStruct && fgnKind n `elem` [NKKernelPrim, NKRunST, NKRunSTMulti]
          then fgnNumElems n
          else 0
      nonRowWriteExtraElems
        | not isNonRow || isCompactStruct = 0
        | isTiled && hasOrthogonalReads && not (p1TargetCUDA cfg) = 0
        | fgnKind n == NKContract = fgnNumElems n
        | p1TargetCUDA cfg = (fgnNumElems n * 3) `div` 4
        | not isStrided = fgnNumElems n `div` 2
        | otherwise = 0
      deltaElems = fromIntegral (physElems - fgnNumElems n + stagingExtraElems + nonRowWriteExtraElems) :: Double
      aluWriteC =
        pceTimeScale pce
          * fromIntegral (fgnNumElems n)
          * (layoutIndexAluFlops lay / max 1.0 (pceEffAluFlopsOf pce n))
   in pceTimeScale pce
        * icWriteWeight cm
        * (deltaElems * fromIntegral (fgnElemBytes n) / pceTierBwFor pce (max 64 (physElems * fgnElemBytes n)))
        + aluWriteC

--------------------------------------------------------------------------------
-- 2. Shared Edge-Eligibility & Guardrail Analysis
--------------------------------------------------------------------------------

-- | Full check of ALL 'FusionAlgebra.materializeAssocScanUnpack' preconditions
-- so Phase-1 MILP never awards an 'EMAssocUnpack' credit for an edge whose
-- materialization would fail!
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
                    unpackExprOk resolveA scanCanon (binderId b) innerK (undefined :: scanA) body
              _ -> False
    _ -> False
  where
    unpackExprOk ::
      forall m scanA t.
      (Typeable scanA) =>
      (Digest -> Digest) ->
      Digest ->
      Int ->
      Int ->
      scanA ->
      RawExpr m t ->
      Bool
    unpackExprOk resolveA scanCanon ixV2 innerK _ = goE
      where
        isRowIdx :: forall m2 k. RawIx m2 k -> Bool
        isRowIdx = \case
          RIxFst (RIxVar v _) -> nameId v == ixV2
          RIxFromOrd _ (EBinOp _ BQuot (EOrd _ (RIxVar v _)) (ELit _ (k :: c)))
            | Just Refl <- eqT @c @Int64 -> nameId v == ixV2 && k == fromIntegral innerK
          RIxApplyIso iso a -> isOrdinalIdentityIso iso && isRowIdx a
          _ -> False
        goIx :: forall m2 k. RawIx m2 k -> Bool
        goIx = \case
          RIxPair a b -> goIx a && goIx b
          RIxFst p -> goIx p
          RIxSnd p -> goIx p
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
          ELit {} -> True
          EScalarVar {} -> True
          EOrd _ ix -> goIx ix
          EShapeSize {} -> True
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
          EIndex _ (n :: RawNode m2 j c) ix ->
            if resolveA (rawNodeDigest n) == scanCanon
              then isJust (eqT @c @scanA) && isRowIdx ix
              else goIx ix
          EReduce {} -> False
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> goE x
          EReadSTRef {} -> False
          EReadMTab {} -> False
          ERunSTScalar {} -> False
          EGuardedAffine {} -> False

-- | Compute tight upper bounds on relative element evaluation multiplicity
-- @mul_u^max@ via reverse topological pass, combining graph fanout with the
-- economic break-even cap.
computeMaxMuls ::
  (FGEdge -> Bool) ->
  (FGNode -> Double) ->
  (FGNode -> Double) ->
  FusionGraph ->
  IM.IntMap Double
computeMaxMuls canInlEdge compCostOf matBoundOf fg =
  let nodes = IM.elems (fgNodes fg)
      nodeMap = fgNodes fg
      srcSzOf nid = maybe 1.0 (fromIntegral . max 1 . fgnNumElems) (IM.lookup nid nodeMap)
      dstSzOf nid = maybe 1.0 (fromIntegral . fgnWorkElems) (IM.lookup nid nodeMap)
      revIds = reverse (map fgnId nodes)
      step acc nid =
        case IM.lookup nid nodeMap of
          Nothing -> acc
          Just n ->
            let srcSz = srcSzOf nid
                fromConsumers =
                  sum
                    [ let dstSz = dstSzOf (fgeDst e)
                          relMult = fgeMult e * (dstSz / srcSz)
                       in relMult * IM.findWithDefault 1.0 (fgeDst e) acc
                      | e <- fgOutEdges fg nid,
                        canInlEdge e
                    ]
                cc = compCostOf n
                econCap =
                  if cc > 0.0
                    then max 16.0 (1.0 + 4.0 * (matBoundOf n / cc))
                    else 1.0e4
                bound = min econCap (min 1.0e4 (1.0 + fromConsumers))
             in IM.insert nid bound acc
   in foldl' step IM.empty revIds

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

-- | Run the complete Phase-1 edge eligibility & guardrail analysis ONCE,
-- returning predicates shared identically by 'Phase1MILP' and 'Greedy'.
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
      let revIds = reverse (map fgnId nodes)
          step acc nid =
            case IM.lookup nid nodeMap of
              Nothing -> acc
              Just n ->
                let val =
                      if IS.member nid rootIds || not (fgnInlinable n)
                        then 1.0
                        else
                          let outs =
                                [ relEdgeMult e * IM.findWithDefault 1.0 (fgeDst e) acc
                                  | e <- fgOutEdges fg nid,
                                    fgeCanInline e
                                ]
                           in if null outs then 1.0 else min 1.0 (minimum outs)
                 in IM.insert nid val acc
       in foldl' step IM.empty revIds

    minInlineEdgeCost e =
      case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
        (Just srcN, Just dstN) ->
          let rm = relEdgeMult e
              cc = compCostTotal srcN
              unitInl = cc + inlineEdgeUnitCost srcN dstN e
           in rm * IM.findWithDefault 1.0 (fgeDst e) minMuls * unitInl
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
                                  shrinksLargeInput =
                                    dstPi > srcPi
                                      && srcBytes > 0
                                      && maxNonInputPredBytes srcId >= 2 * srcBytes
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
      let revIds = reverse (map fgnId nodes)
          step acc vid =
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
                    sumOutMult =
                      sum
                        [ relEdgeMult oe * IM.findWithDefault 1.0 (fgeDst oe) minMuls
                          | oe <- vOuts
                        ]
                    vMatSave =
                      writeCostOf vNode
                        + launchCostOf vNode
                        + sum
                          [ maybe 0.0 (\dn -> readCostOf vNode dn (fgeMult oe)) (IM.lookup (fgeDst oe) nodeMap)
                            | oe <- vOuts
                          ]
                    relayOk =
                      allOutInl
                        && ( sumOutMult <= 1.05
                               || ( IM.findWithDefault 0 vid inClusDeg <= 1
                                      && compCostTotal vNode * (sumOutMult - 1.0) <= 1.5 * vMatSave
                                  )
                           )
                 in IM.insert vid relayOk acc
       in foldl' step IM.empty revIds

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
-- 3. Shared Layout Preference & Separator Candidate Selection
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

-- | Candidate physical layouts for a node (used identically by 'Phase1MILP'
-- and 'CospanSolve', ensuring zero drift on @allPrefAxes@ and structural
-- candidates!).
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
          totalBytes = fgnNumElems n * fgnElemBytes n
          allPrefAxes = concatMap (edgeAllPrefAxes fg n) outEs
       in case fgnLayoutHint n of
            Just pinned | not isTrueRoot && not isRowMajLocked -> [pinned]
            _ ->
              if isExtBoundary || isRowMajLocked || not (p1EnableLayoutOpt cfg) || d <= 1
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
                          else detectStructuralLayouts n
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
