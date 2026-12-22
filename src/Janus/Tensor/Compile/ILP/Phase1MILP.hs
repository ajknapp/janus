{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Kind-typed Phase-1 HiGHS MILP formulation (inspired by van Balen et al.,
-- arXiv:2407.13585, extended to the full @Janus.Tensor@ DSL) with exact lazy
-- multicut & triangle-transitivity separation.
--
-- Uses 'BinChoice' and 'OneHot' from "Janus.Tensor.Compile.ILP.Solver" to
-- eliminate dummy fixed HiGHS columns for forced-manifest nodes, singleton
-- layouts, and fixed execution states.
module Janus.Tensor.Compile.ILP.Phase1MILP
  ( solvePhase1Single,
    solvePhase1SingleDecoded,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, when)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, maybeToList)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Janus.CBits.HiGHS (HighsSense (..), HighsSolveStatus (..))
import Janus.Tensor.Compile.Algebra.GraphUtil (undirectedWCCs)
import Janus.Tensor.Compile.Algebra.Lattice (Interval (IntClosed), intClosed)
import Janus.Tensor.Compile.Cluster (matchRootDisjointSlices)
import Janus.Tensor.Compile.DagWalk (STCostSummary (..))
import Janus.Tensor.Compile.FusionAlgebra (AnchorCap (..), defaultRowLocalBudget)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    LayoutFlags (..),
    classifyLayout,
    evalSIxSafe,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
  )
import Janus.Tensor.Compile.ILP.EdgePrune
  ( EdgePruneResult (..),
    Phase1CostEnv (..),
    analyzeEdgePrune,
    buildPhase1CostEnv,
    canBatchScalarRedPair,
    edgeAllPrefAxes,
    edgePrefAxis,
    layoutWriteDeltaCost,
    matchPurePermNDNode,
    separatorLayoutsFor,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( ContractTreeCandidate (..),
    DomainKey,
    EdgeRole (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    RootDPSSpec (..),
    SomeRawNode (..),
    ZeroCopyTranspose (..),
    anchorsCanCoexist,
    fgComputeReachability,
    fgInEdges,
    fgOutEdges,
    fgnWorkElems,
    isForcedManifestNode,
    nodeAnchorCap,
  )
import Janus.Tensor.Compile.ILP.Greedy (GreedyDecisions (..), computeGreedyDecisions)
import Janus.Tensor.Compile.ILP.Reconstruct (countDigestRefsInSTStmts, decodePhase1Solution)
import Janus.Tensor.Compile.ILP.Solver
  ( BinChoice (..),
    BinVar,
    ContVar,
    Cut,
    LinExpr,
    MILPBuilder,
    MILPSolution (..),
    OneHot (..),
    SolverConfig (..),
    addBinChoiceCost,
    addBinVar,
    addContVar,
    addImplies,
    addLinGe,
    addLinLe,
    addMutex,
    addObjCoeff,
    addObjOffset,
    addOneHotConstr,
    addRankEqWhen,
    binChoiceExpr,
    binChoiceVal,
    cutGe,
    cutLe,
    linConst,
    linSum,
    linTerm,
    linVar,
    linZero,
    oneHotPairs,
    pickOneHot,
    setBinChoiceHint,
    setBinHint,
    setHint,
    solveMILPWithLazyCuts,
    varBool,
    varVal,
    (*.),
    (.+.),
    (.-.),
    (.<=.),
    (.>=.),
  )
import Janus.Tensor.Compile.Layout
  ( PadSpec (..),
    TensorLayout (..),
    layoutIsRowMajor,
    layoutPhysicalSize,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Schedule (STMTabPlan (..), analyzeSTMTabPlan)
import Janus.Tensor.Compile.Verified (resolveDigestKey)
import Janus.Tensor.Foil (nameId, nameOf)
import Janus.Tensor.IR
  ( Digest,
    RawNode (..),
    STProgram (..),
    STStmt (..),
    rawNodeDigest,
  )
import Janus.Tensor.Index (SIx (..), SomeSIx (..))

--------------------------------------------------------------------------------
-- 1. Branded, Kind-Typed Variable Container & Rank Bounds
--------------------------------------------------------------------------------

data ExecChoice s
  = ExecFixed !Bool
  | ExecFree !(ContVar s)

execExpr :: ExecChoice s -> LinExpr s
execExpr (ExecFixed False) = linConst 0.0
execExpr (ExecFixed True) = linConst 1.0
execExpr (ExecFree v) = linVar v

execVal :: MILPSolution s -> ExecChoice s -> Bool
execVal _ (ExecFixed b) = b
execVal sol (ExecFree v) = varVal sol v >= 0.5

addExecCost :: ExecChoice s -> Double -> MILPBuilder s ()
addExecCost (ExecFixed False) _ = pure ()
addExecCost (ExecFixed True) c = addObjOffset c
addExecCost (ExecFree v) c = addObjCoeff v c

setExecHint :: ExecChoice s -> Bool -> MILPBuilder s ()
setExecHint (ExecFixed _) _ = pure ()
setExecHint (ExecFree v) b = setHint v (if b then 1.0 else 0.0)

data Phase1Vars s = Phase1Vars
  { pvX :: !(Map.Map (Int, Int) (BinVar s)),
    pvH :: !(Map.Map (Int, Int) (BinVar s)),
    pvR :: !(Map.Map (Int, Int) (BinVar s)),
    pvM :: !(IM.IntMap (BinChoice s)),
    pvExec :: !(IM.IntMap (ExecChoice s)),
    pvPi :: !(IM.IntMap (ContVar s)),
    pvEval :: !(IM.IntMap (ContVar s)),
    pvTree :: !(IM.IntMap (OneHot s ContractTreeCandidate)),
    pvLayout :: !(IM.IntMap (OneHot s TensorLayout)),
    pvRL :: !(Map.Map (Int, Int) (BinVar s)),
    pvAU :: !(Map.Map (Int, Int) (BinVar s)),
    pvZeroCopyTr :: !(IM.IntMap [(Int, [Int], ContVar s)]),
    pvRootDPS :: !(IM.IntMap (Int, [(Digest, Int, Int)], BinVar s)),
    pvSTHandoff :: !(Map.Map (Int, Int) (ContVar s)),
    pvLargeDomGroups :: ![[Int]],
    pvConflictAnchors :: ![(Int, Int)],
    pvRLAnchorConflicts :: ![(Int, Int, Int, BinVar s)]
  }

data RankBounds = RankBounds
  { rbMaxRank :: !Int,
    rbBigM :: !Double,
    rbEstPi :: !(Int -> Int),
    rbLstPi :: !(Int -> Int)
  }

mSepOf :: RankBounds -> Int -> Int -> Double
mSepOf rb u v = fromIntegral (max 1 (rbLstPi rb u - rbEstPi rb v + 1))

mFuseOf :: RankBounds -> Int -> Int -> Double
mFuseOf rb u v = fromIntegral (max 1 (rbLstPi rb v - rbEstPi rb u))

mHorizOf :: RankBounds -> Int -> Int -> Double
mHorizOf rb u v = fromIntegral (max 1 (rbLstPi rb u - rbEstPi rb v))

mTauOf :: RankBounds -> Int -> Double
mTauOf rb v = fromIntegral (max 1 (rbMaxRank rb + 1 - rbEstPi rb v))

-- | Look up an undirected separation variable @(x_uv or h_uv)@ between nodes
-- @a@ and @b@ (canonicalizing the ordered pair).
lookupUndir :: Map.Map (Int, Int) v -> Map.Map (Int, Int) v -> Int -> Int -> Maybe v
lookupUndir m1 m2 a b =
  let p = if a < b then (a, b) else (b, a)
   in Map.lookup p m1 <|> Map.lookup p m2
{-# INLINE lookupUndir #-}

--------------------------------------------------------------------------------
-- 2. Modular Phase-1 MILP Construction Helpers
--------------------------------------------------------------------------------

computeRankBounds :: ILPPhase1Config -> FusionGraph -> EdgePruneResult -> Int -> RankBounds
computeRankBounds _ fg epr maxRank =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      isStrictMandatory e =
        not (epEffCanCluster epr e)
          && not (epEffCanInline epr e)
          && not (epIsRowLocalCand epr e)
          && not (epEdgeAssocUnpackOk epr e)
          && maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup (fgeSrc e) nodeMap)
      estPiMap =
        let step acc nid =
              let lo =
                    foldl'
                      ( \best e ->
                          let p = fgeSrc e
                           in if maybe True (\sn -> fgnKind sn == NKInput) (IM.lookup p nodeMap)
                                then best
                                else min maxRank (max best (IM.findWithDefault 0 p acc + if isStrictMandatory e then 1 else 0))
                      )
                      (0 :: Int)
                      (fgInEdges fg nid)
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      lstPiMap =
        let step acc nid =
              let hi0 =
                    foldl'
                      ( \best e ->
                          if epEffCanInline epr e
                            then best
                            else min best (IM.findWithDefault maxRank (fgeDst e) acc - if isStrictMandatory e then 1 else 0)
                      )
                      maxRank
                      (fgOutEdges fg nid)
               in IM.insert nid (max (IM.findWithDefault 0 nid estPiMap) hi0) acc
         in foldl' step IM.empty (reverse (map fgnId nodes))
      rankIntervals =
        IM.fromList
          [(fgnId n, intClosed (IM.findWithDefault 0 (fgnId n) estPiMap) (IM.findWithDefault maxRank (fgnId n) lstPiMap)) | n <- nodes]
      estOf u = case IM.lookup u rankIntervals of Just (IntClosed lo _) -> lo; _ -> 0
      lstOf u = case IM.lookup u rankIntervals of Just (IntClosed _ hi) -> hi; _ -> maxRank
   in RankBounds maxRank (fromIntegral (max 2 (maxRank + 1))) estOf lstOf

-- | Register-pressure spill penalty (deduplicated between vertical & horizontal pairs).
regSpillBonus :: Phase1CostEnv -> Int -> Double -> FGNode -> FGNode -> Double
regSpillBonus pce knee capScale nu nv =
  let combReg = fgnRegPressure nu + fgnRegPressure nv
   in if combReg > knee
        then
          let excess = fromIntegral (combReg - knee) / fromIntegral knee
              domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
              spillCost = pceTimeScale pce * excess * 0.15 * (domElems * 8.0 / pceTierBwFor pce (fgnNumElems nu * 8))
           in negate (min capScale spillCost)
        else 0.0

selectHorizPairs ::
  ILPPhase1Config ->
  FusionGraph ->
  EdgePruneResult ->
  Map.Map DomainKey [Int] ->
  IM.IntMap IS.IntSet ->
  [(Int, Int)]
selectHorizPairs cfg fg epr domGroups reachMap
  | not (p1EnableHorizontal cfg) = []
  | otherwise =
      let nodeMap = fgNodes fg
          nNodes = IM.size nodeMap
          edges = fgEdges fg
          edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
          inProdsMap = foldl' (\mp e -> IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) mp) IM.empty edges
          outClusConsMap =
            foldl' (\mp e -> if epEffCanCluster epr e then IM.insertWith IS.union (fgeSrc e) (IS.singleton (fgeDst e)) mp else mp) IM.empty edges
          nodeBytesOf nid = maybe 0 (\nd -> fgnNumElems nd * fgnElemBytes nd) (IM.lookup nid nodeMap)
          sharedIOBytes u v =
            let shProds = IS.intersection (IM.findWithDefault IS.empty u inProdsMap) (IM.findWithDefault IS.empty v inProdsMap)
                shCons = IS.intersection (IM.findWithDefault IS.empty u outClusConsMap) (IM.findWithDefault IS.empty v outClusConsMap)
             in sum (map nodeBytesOf (IS.toList shProds)) + sum (map nodeBytesOf (IS.toList shCons))
          largeMemThreshold = 524288 :: Int
          largeScratchProds nid =
            IS.filter
              (\p -> nodeBytesOf p >= largeMemThreshold && maybe False (\nd -> fgnKind nd /= NKInput) (IM.lookup p nodeMap))
              (IM.findWithDefault IS.empty nid inProdsMap)
          isSmallIndexOnly nid =
            IS.null (IM.findWithDefault IS.empty nid inProdsMap)
              && maybe False (\nd -> fgnNumElems nd <= 1024) (IM.lookup nid nodeMap)
          peakMemBlocksHoriz u v shB =
            let bu = nodeBytesOf u
                bv = nodeBytesOf v
                lu = largeScratchProds u
                lv = largeScratchProds v
             in (bu >= largeMemThreshold && bv >= largeMemThreshold && shB < min bu bv `div` 4)
                  || (not (IS.null lu) && not (IS.null lv) && IS.null (IS.intersection lu lv) && shB < largeMemThreshold)
       in concat
            [ let sortedGrp = sort grp
                  largeGrp = length sortedGrp > 8
                  maxPerNode
                    | nNodes > 150 = min 2 (p1MaxHorizDegree cfg)
                    | largeGrp = min 6 (p1MaxHorizDegree cfg)
                    | otherwise = p1MaxHorizDegree cfg
               in concat
                    [ map snd $
                        take maxPerNode $
                          sortOn (\(shB, (_, v)) -> (Down shB, v))
                            [ (shB, (u, v))
                              | v <- sortedGrp,
                                u < v,
                                not (Map.member (u, v) edgeMap),
                                not (IS.member v (IM.findWithDefault IS.empty u reachMap)),
                                let shB = sharedIOBytes u v,
                                Just nu <- [IM.lookup u nodeMap],
                                Just nv <- [IM.lookup v nodeMap],
                                let bothBatchableScalarRed = canBatchScalarRedPair 32 nu nv,
                                not largeGrp || shB > 0 || (isSmallIndexOnly u && isSmallIndexOnly v) || (bothBatchableScalarRed && maybe False (>= 1024) (fgnReduceDim nu)),
                                not (peakMemBlocksHoriz u v shB),
                                anchorsCanCoexist (nodeAnchorCap (p1TargetCUDA cfg) nu) (nodeAnchorCap (p1TargetCUDA cfg) nv),
                                fgnKind nu `notElem` [NKContract, NKRunST, NKAssocScan],
                                fgnKind nv `notElem` [NKContract, NKRunST, NKAssocScan],
                                not (fgnHasReduce nu && fgnHasReduce nv) || bothBatchableScalarRed,
                                not (fgnNumElems nu == 1 && (fgnHasReduce nu || fgnHasReduce nv)) || bothBatchableScalarRed,
                                not (epCrossesLicm epr u v),
                                not (epScanSeqBlocksFusion epr u v),
                                fgnScalarKind nu == fgnScalarKind nv,
                                fgnHasST nu == fgnHasST nv,
                                isNothing (matchPurePermNDNode nu),
                                isNothing (matchPurePermNDNode nv),
                                not (p1TargetCUDA cfg && fgnNumElems nu <= 256 && not bothBatchableScalarRed && fgnAstSize nu + fgnAstSize nv > 80)
                            ]
                      | u <- sortedGrp
                    ]
              | grp <- Map.elems domGroups
            ]

-- | Emit exact barrier-level critical path objective for ExecGrid.
-- Uses two-variable inline-chain tracking (@ltAny@ in @[-1, maxRank]@ and
-- @ltHard@ in @[0, maxRank + 1]@) so pointwise -> non-pointwise inline chains
-- never lose mandatory barriers, gates @maxLamVar@ by actual execution
-- (excluding inlined, zero-copy-transposed, and root-DPS-eliminated nodes),
-- and aligns @stepInc@ with actual C/CUDA cooperative grid execution.
addBarrierCriticalPath ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  RankBounds ->
  IM.IntMap (ExecChoice s) ->
  IM.IntMap [(Int, [Int], ContVar s)] ->
  IM.IntMap (Int, [(Digest, Int, Int)], BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  MILPBuilder s ()
addBarrierCriticalPath cfg fg pce rb execMap zcTrMap rootDPSMap xMap hMap rMap rlMap auMap =
  when (p1SyncPenalty cfg > 0.0) $ do
    let nodeMap = fgNodes fg
        nodes = IM.elems nodeMap
        maxRankD = fromIntegral (rbMaxRank rb) :: Double
        bigM1 = rbBigM rb + 1.0
        isLead0Node n =
          fgnKind n == NKScanSeq
            || (fgnKind n == NKFor && fgnNumElems n == 1 && not (fgnHasReduce n) && not (fgnHasST n))
        isCpuSerialNode n = case fgnKind n of
          NKInput -> True
          NKScanSeq -> True
          NKIterate -> False
          NKContract -> False
          NKRunST -> maybe False (\s -> stNumBarriers s <= 0.0 && stParFlops s <= 0.0) (fgnSTCost n) && fgnNumElems n < 1024
          NKRunSTMulti -> maybe False (\s -> stNumBarriers s <= 0.0 && stParFlops s <= 0.0) (fgnSTCost n) && fgnNumElems n < 1024
          NKScatter -> fgnWorkElems n < 1024 && fgnNumElems n < 1024
          NKFor -> fgnNumElems n < 1024 && not (fgnHasST n) && maybe True (< 1024) (fgnReduceDim n) && not (fgnHasReduce n && isNothing (fgnReduceDim n))
          _ -> fgnWorkElems n < 1024 && fgnNumElems n < 1024
    maxLamVar <- addContVar 0.0 maxRankD (pceTimeScale pce * p1SyncPenalty cfg)
    lamMap <- fmap IM.fromList $ mapM (\n -> do
      let nid = fgnId n
      v <- addContVar 0.0 (if fgnKind n == NKInput then 0.0 else maxRankD) 0.0
      when (fgnKind n /= NKInput) $ do
        let zcVars = [linVar z | (_, _, z) <- IM.findWithDefault [] nid zcTrMap]
            dpsVars = [linVar dpsV | (_, _, dpsV) <- maybeToList (IM.lookup nid rootDPSMap)]
            activeExpr = execExpr (execMap IM.! nid) .-. linSum (zcVars <> dpsVars)
        addLinGe (linVar maxLamVar .-. linVar v .-. (maxRankD *. activeExpr)) (negate maxRankD)
      pure (nid, v)) nodes
    ltAnyMap <- fmap IM.fromList $ mapM (\n -> do
      v <- addContVar (-1.0) maxRankD 0.0
      pure (fgnId n, v)) nodes
    ltHardMap <- fmap IM.fromList $ mapM (\n -> do
      v <- addContVar 0.0 (maxRankD + 1.0) 0.0
      pure (fgnId n, v)) nodes
    forM_ (fgEdges fg) $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
          key = (u, v)
          srcN = nodeMap IM.! u
          dstN = nodeMap IM.! v
          lamU = lamMap IM.! u
          lamV = lamMap IM.! v
          laU = ltAnyMap IM.! u
          laV = ltAnyMap IM.! v
          lhU = ltHardMap IM.! u
          lhV = ltHardMap IM.! v
          mX = Map.lookup key xMap
          mR = Map.lookup key rMap
          samePt =
            fgeCanCluster e
              && fgnKind srcN == NKFor
              && fgnKind dstN == NKFor
              && fgnNumElems srcN == fgnNumElems dstN
              && fgnNumElems srcN > 1
              && not (fgnHasReduce srcN)
              && not (fgnHasST srcN)
              && not (fgnHasReduce dstN)
              && not (fgnHasST dstN)
          bothLead0 = isLead0Node srcN && isLead0Node dstN
          bothTinySerial = not (p1TargetCUDA cfg) && isCpuSerialNode srcN && isCpuSerialNode dstN
          stepInc = if samePt || bothLead0 || bothTinySerial then 0.0 else 1.0
          mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
          extraLam = maybe linZero (linTerm stepInc) mExtraF
          zcRelaxV = linSum [linVar z | (_, _, z) <- IM.findWithDefault [] v zcTrMap]
          elimStepRelax = extraLam .+. (stepInc *. zcRelaxV)
      when (fgnKind srcN /= NKInput) $ do
        case mR of
          Just rV -> do
            -- rV = 0: u is materialized (not inlined into v)
            addLinGe (linVar laV .-. linVar lamU .+. linTerm bigM1 rV) 0.0
            when (stepInc > 0.0) $
              addLinGe (linVar lhV .-. linVar lamU .+. linTerm bigM1 rV .+. elimStepRelax) stepInc
            -- rV = 1: u IS inlined into v (propagate exact ancestor depths)
            addLinGe (linVar laV .-. linVar laU .-. linTerm bigM1 rV) (negate bigM1)
            addLinGe (linVar lhV .-. linVar lhU .-. linTerm bigM1 rV) (negate bigM1)
            when (stepInc > 0.0) $
              addLinGe (linVar lhV .-. linVar laU .-. linTerm bigM1 rV) (stepInc - bigM1)
          Nothing -> do
            addLinGe (linVar laV .-. linVar lamU) 0.0
            when (stepInc > 0.0) $
              addLinGe (linVar lhV .-. linVar lamU .+. elimStepRelax) stepInc
        case (mX, mR) of
          (Just xV, Just rV) -> do
            addLinGe (linVar lamV .-. linVar lamU .-. linTerm stepInc xV .+. linTerm bigM1 rV .+. (stepInc *. zcRelaxV)) 0.0
            addLinLe (linVar lamV .-. linVar lamU .-. linTerm bigM1 xV .-. linTerm bigM1 rV) 0.0
            addLinGe (linVar lamV .-. linVar lhU .-. linTerm bigM1 rV) (negate bigM1)
            addLinGe (linVar lamV .-. linVar laU .-. linTerm bigM1 rV) (stepInc - bigM1)
          (Just xV, Nothing) -> do
            addLinGe (linVar lamV .-. linVar lamU .-. linTerm stepInc xV .+. (stepInc *. zcRelaxV)) 0.0
            addLinLe (linVar lamV .-. linVar lamU .-. linTerm bigM1 xV) 0.0
          (Nothing, Just rV) -> do
            addLinGe (linVar lamV .-. linVar lamU .+. linTerm bigM1 rV .+. elimStepRelax) stepInc
            addLinGe (linVar lamV .-. linVar lhU .-. linTerm bigM1 rV) (negate bigM1)
            addLinGe (linVar lamV .-. linVar laU .-. linTerm bigM1 rV) (stepInc - bigM1)
          (Nothing, Nothing) ->
            addLinGe (linVar lamV .-. linVar lamU .+. elimStepRelax) stepInc
        forM_ mExtraF $ \fV ->
          addRankEqWhen lamU lamV (linVar fV) bigM1 bigM1
    forM_ (Map.toList hMap) $ \((u, v), hV) ->
      addRankEqWhen (lamMap IM.! u) (lamMap IM.! v) (linConst 1.0 .-. linVar hV) bigM1 bigM1

-- | Anchor exclusions, Anchor <-> EMRowLocal mutexes, cross-AssocScan barrier
-- manifestness, and effectful precedence ordering.
addAnchorAndEffectConstraints ::
  ILPPhase1Config ->
  FusionGraph ->
  Map.Map DomainKey [Int] ->
  IM.IntMap IS.IntSet ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  IM.IntMap (BinChoice s) ->
  IM.IntMap (ContVar s) ->
  [((Int, Int), BinVar s)] ->
  MILPBuilder s ([(Int, Int)], [(Int, Int, Int, BinVar s)])
addAnchorAndEffectConstraints cfg fg domGroups reachMap xMap hMap rMap mMap piMap rlPairs = do
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      lookupSepXH = lookupUndir xMap hMap
      xhAdj =
        foldl'
          (\m ((a, b), _) -> IM.insertWith (++) a [b] (IM.insertWith (++) b [a] m))
          IM.empty
          (Map.toList xMap <> Map.toList hMap)
      xhComps = undirectedWCCs (map fgnId nodes) xhAdj
      xhCompOf = IM.fromList [(u, cid) | (cid, comp) <- zip [0 :: Int ..] xhComps, u <- comp]
      sameCompConflictAnchors =
        [ (u1, u2)
          | grp <- Map.elems domGroups,
            let anchors = [(nid, ac) | nid <- sort grp, let ac = nodeAnchorCap (p1TargetCUDA cfg) (nodeMap IM.! nid), ac /= AncNone],
            (u1, ac1) <- anchors,
            (u2, ac2) <- anchors,
            u1 < u2,
            not (anchorsCanCoexist ac1 ac2),
            IM.lookup u1 xhCompOf == IM.lookup u2 xhCompOf
        ]
      orderedConflictEdges =
        [ if IS.member u2 (IM.findWithDefault IS.empty u1 reachMap) then (u1, u2) else (u2, u1)
          | (u1, u2) <- sameCompConflictAnchors,
            IS.member u2 (IM.findWithDefault IS.empty u1 reachMap) || IS.member u1 (IM.findWithDefault IS.empty u2 reachMap)
        ]
      orderedConflictAdj = foldl' (\m (a, b) -> IM.insertWith IS.union a (IS.singleton b) m) IM.empty orderedConflictEdges
      reducedOrderedConflicts =
        [ (a, b)
          | (a, b) <- orderedConflictEdges,
            not $ any (\w -> IS.member b (IM.findWithDefault IS.empty w reachMap)) (IS.toList (IS.delete b (IM.findWithDefault IS.empty a orderedConflictAdj)))
        ]
      incompConflictAnchors =
        [ (u1, u2)
          | (u1, u2) <- sameCompConflictAnchors,
            not (IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)),
            not (IS.member u1 (IM.findWithDefault IS.empty u2 reachMap))
        ]
  forM_ reducedOrderedConflicts $ \(loA, hiA) ->
    addLinGe (linVar (piMap IM.! hiA) .-. linVar (piMap IM.! loA)) 1.0
  forM_ incompConflictAnchors $ \(u1, u2) -> do
    forM_ (lookupSepXH u1 u2) $ \s12 -> addLinGe (linVar s12) 1.0
    let n1 = IS.fromList (IM.findWithDefault [] u1 xhAdj)
        n2 = IS.fromList (IM.findWithDefault [] u2 xhAdj)
    forM_ (IS.toAscList (IS.intersection n1 n2)) $ \w ->
      case (lookupSepXH u1 w, lookupSepXH w u2) of
        (Just s1w, Just sw2) -> addLinGe (linVar s1w .+. linVar sw2) 1.0
        _ -> pure ()
    when (IS.size n1 <= 4 && IS.size n2 <= 4) $
      forM_ (IS.toAscList n1) $ \w1 ->
        when (w1 /= u2) $
          forM_ (IS.toAscList n2) $ \w2 ->
            when (w2 /= u1 && w2 /= w1) $
              case (lookupSepXH u1 w1, lookupSepXH w1 w2, lookupSepXH w2 u2) of
                (Just s1, Just s2, Just s3) -> addLinGe (linVar s1 .+. linVar s2 .+. linVar s3) 1.0
                _ -> pure ()

  let rlAnchorConflicts =
        [ (u, v, ancId, rlV)
          | ((u, v), rlV) <- rlPairs,
            ancId <- Map.findWithDefault [] (fgnDomain (nodeMap IM.! u)) domGroups,
            nodeAnchorCap (p1TargetCUDA cfg) (nodeMap IM.! ancId) /= AncNone,
            IM.lookup ancId xhCompOf == IM.lookup u xhCompOf || IM.lookup ancId xhCompOf == IM.lookup v xhCompOf
        ]
  forM_ rlAnchorConflicts $ \(u, v, ancId, rlV) ->
    forM_ [u, v] $ \ep -> do
      forM_ (lookupSepXH ep ancId) $ \s1 -> addImplies rlV s1
      let nEp = IS.fromList (IM.findWithDefault [] ep xhAdj)
          nAnc = IS.fromList (IM.findWithDefault [] ancId xhAdj)
      forM_ (IS.toAscList (IS.intersection nEp nAnc)) $ \w ->
        case (lookupSepXH ep w, lookupSepXH w ancId) of
          (Just sA, Just sB) -> linVar rlV .<=. (linVar sA .+. linVar sB)
          _ -> pure ()

  -- Cross-AssocScan barrier manifestness
  forM_ [fgnId n | n <- nodes, fgnKind n == NKAssocScan] $ \aid -> do
    let aDom = fgnDomain (nodeMap IM.! aid)
        aDesc = IM.findWithDefault IS.empty aid reachMap
    forM_ (fgEdges fg) $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
      when (u /= aid && fgnDomain (nodeMap IM.! u) == aDom && fgnDomain (nodeMap IM.! v) == aDom && not (IS.member u aDesc) && IS.member v aDesc) $
        let mU = binChoiceExpr (mMap IM.! u)
         in case Map.lookup (u, v) rMap of
              Just rV -> addLinGe (mU .+. linVar rV) 1.0
              Nothing -> addLinGe mU 1.0

  -- Effectful NKernelPrim precedence ordering
  let effectfulIds = sort [fgnId n | n <- nodes, fgnIsEffectful n]
  forM_ (zip effectfulIds (drop 1 effectfulIds)) $ \(e1, e2) ->
    addLinGe (linVar (piMap IM.! e2) .-. linVar (piMap IM.! e1)) 1.0

  pure (incompConflictAnchors, rlAnchorConflicts)

-- | Unified layout & planTopK contraction-tree co-optimization (merges the
-- previously duplicated singleton and multi-layout outgoing edge loops).
addLayoutAndTreeOpt ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  IM.IntMap (BinChoice s) ->
  MILPBuilder s (IM.IntMap (OneHot s ContractTreeCandidate), IM.IntMap (OneHot s TensorLayout))
addLayoutAndTreeOpt cfg fg pce xMap rMap mMap = do
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      hw = p1HardwareProfile cfg
      timeScale = pceTimeScale pce

  treeVarsMap <- fmap IM.fromList $ fmap concat $ mapM (\n ->
    case fgnContractTreeCands n of
      cands@(ctc0 : _ : _) -> do
        let baseScore = ctcScore ctc0
            baseScratch = ctcExtraScratch ctc0
        tVars <- sequence
          [ do
              let deltaTime = timeScale * (ctcScore ctc - baseScore)
                  deltaScratch = timeScale * 1.0e-12 * fromIntegral (ctcExtraScratch ctc - baseScratch)
              v <- addBinVar (deltaTime + deltaScratch)
              setBinHint v (idx == (0 :: Int))
              pure (ctc, v)
            | (idx, ctc) <- zip [0 ..] cands
          ]
        addOneHotConstr (map snd tVars)
        pure [(fgnId n, OneHotVars tVars)]
      _ -> pure []) nodes

  let addEdgeReadPen ::
        FGNode -> FGNode -> Int -> [Int] -> Double -> Double ->
        Maybe (BinVar s) -> Maybe (BinVar s) -> TensorLayout ->
        Maybe (BinVar s) -> Maybe (BinVar s) -> Maybe Int -> MILPBuilder s ()
      addEdgeReadPen srcN dstN d dims baseReadC effReads mX mR lay mLVar mTVar prefAx = do
        let lf = classifyLayout d lay
            isPureTranspDst = isJust (matchPurePermNDNode dstN)
            srcOrthogonal =
              Set.size (Set.fromList (concatMap (edgeAllPrefAxes fg srcN) (fgOutEdges fg (fgnId srcN)))) >= 2
            physElems = layoutPhysicalSize dims lay
            sizeRatio = fromIntegral physElems / fromIntegral (max 1 (fgnNumElems srcN))
            opExtraPen
              | not (lfIsNonRow lf) || lfIsCompactStruct lf = 0.0
              | fgnKind dstN `elem` [NKKernelPrim, NKRunST, NKRunSTMulti] = 1.5
              | fgnKind dstN == NKContract && p1TargetCUDA cfg = 4.0
              | fgnKind dstN == NKContract && (not (lfIsStrided lf) || fgnNumElems dstN <= 64) = 1.5
              | fgnKind dstN == NKFor && not isPureTranspDst && p1TargetCUDA cfg = 0.85
              | fgnKind dstN == NKFor && not isPureTranspDst && not (lfIsStrided lf) && not (lfIsTiled lf && srcOrthogonal) = 0.65
              | otherwise = 0.0
            baseAccess = layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx
            effReadRatio = if physElems < fgnNumElems srcN then baseAccess * sizeRatio else baseAccess
            penCost = ((effReadRatio - 1.0) + opExtraPen) * baseReadC + timeScale * effReads * (layoutIndexAluFlops lay / max 1.0 (pceEffStdPeak pce srcN))
            posVars = catMaybes [mLVar, mTVar, mX]
            nPos = length posVars
        if penCost > 1.0e-9
          then case (posVars, mR) of
            ([], Nothing) -> addObjOffset penCost
            ([singleV], Nothing) -> addObjCoeff singleV penCost
            _ -> do
              qVar <- addContVar 0.0 1.0 penCost
              addLinGe
                (linVar qVar .-. linSum (map linVar posVars) .+. maybe linZero linVar mR)
                (fromIntegral (1 - nPos))
          else when (penCost < -1.0e-9) $
            case (posVars, mR) of
              ([], Nothing) -> addObjOffset penCost
              ([singleV], Nothing) -> addObjCoeff singleV penCost
              _ -> do
                qVar <- addContVar 0.0 1.0 penCost
                forM_ posVars $ \v -> linVar qVar .<=. linVar v
                forM_ mR $ \rV -> addLinLe (linVar qVar .+. linVar rV) 1.0

  layoutMap <- fmap IM.fromList $ fmap catMaybes $ mapM (\n -> do
    let nid = fgnId n
        dims = fgnDims n
        d = length dims
        outEs = fgOutEdges fg nid
        allPrefAxes = concatMap (edgeAllPrefAxes fg n) outEs
        cands = separatorLayoutsFor cfg fg False nid
        emitOutPens layOpts emitIfFixed =
          forM_ outEs $ \e -> do
            let dstId = fgeDst e
                dstN = nodeMap IM.! dstId
                prefAx = edgePrefAxis fg n e
                baseReadC = pceReadCostOf pce n dstN (fgeMult e)
                effReads = min (fromIntegral (fgnNumElems n) * 4.0) (fromIntegral (fgnWorkElems dstN) * fgeMult e)
                mX = Map.lookup (nid, dstId) xMap
                mR = Map.lookup (nid, dstId) rMap
                roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
            case IM.lookup dstId treeVarsMap of
              Just (OneHotVars tVars) | not (null roleEids) -> do
                let perOpReadC = baseReadC / fromIntegral (length roleEids)
                    perOpEffReads = effReads / fromIntegral (length roleEids)
                forM_ roleEids $ \eid ->
                  forM_ tVars $ \(ctc, tVar) ->
                    let prefAxK = IM.findWithDefault prefAx eid (ctcLeafPrefs ctc)
                     in forM_ layOpts $ \(lay, mLVar) ->
                          addEdgeReadPen n dstN d dims perOpReadC perOpEffReads mX mR lay mLVar (Just tVar) prefAxK
              _ ->
                forM_ layOpts $ \(lay, mLVar) ->
                  when (isJust mLVar || emitIfFixed) $
                    addEdgeReadPen n dstN d dims baseReadC effReads mX mR lay mLVar Nothing prefAx
    case cands of
      [] -> pure Nothing
      [onlyLay] -> do
        let isPinnedNonRow = not (layoutIsRowMajor d onlyLay)
            isPinnedSep = isJust (fgnLayoutHint n)
        when (isPinnedNonRow && fgnKind n /= NKInput) $ do
          let deltaWriteC = layoutWriteDeltaCost cfg pce n allPrefAxes onlyLay
          when (abs deltaWriteC > 1.0e-9) $
            addBinChoiceCost (mMap IM.! nid) deltaWriteC
        emitOutPens [(onlyLay, Nothing)] (isPinnedNonRow || isPinnedSep)
        pure (Just (nid, OneHotFixed onlyLay))
      _ -> do
        layVars <- sequence
          [ do
              v <- addBinVar 0.0
              setBinHint v (idx == (0 :: Int))
              let deltaWriteC = layoutWriteDeltaCost cfg pce n allPrefAxes lay
              when (abs deltaWriteC > 1.0e-9) $
                case mMap IM.! nid of
                  BinFixed True -> addObjCoeff v deltaWriteC
                  BinFixed False -> pure ()
                  BinFree mV -> do
                    mLay <- addContVar 0.0 1.0 deltaWriteC
                    if deltaWriteC > 0.0
                      then addLinGe (linVar mLay .-. linVar v .-. linVar mV) (-1.0)
                      else do
                        linVar mLay .<=. linVar v
                        linVar mLay .<=. linVar mV
              pure (lay, v)
            | (idx, lay) <- zip [0 ..] cands
          ]
        addOneHotConstr (map snd layVars)
        emitOutPens [(lay, Just v) | (lay, v) <- layVars] False
        pure (Just (nid, OneHotVars layVars))) nodes

  pure (treeVarsMap, layoutMap)

--------------------------------------------------------------------------------
-- 3. Complete Phase-1 MILP Builder
--------------------------------------------------------------------------------

buildPhase1MILP ::
  forall s.
  ILPPhase1Config ->
  FusionGraph ->
  MILPBuilder s (Phase1Vars s)
buildPhase1MILP cfg fg = do
  let cm = p1CostModel cfg
      nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      nNodes = length nodes
      edges = fgEdges fg
      rootIds = fgRootIds fg
      pce = buildPhase1CostEnv cfg fg
      isForced = isForcedManifestNode rootIds

      dagDepth =
        let step acc nid =
              let d = case fgInEdges fg nid of
                    [] -> 0 :: Int
                    ps -> 1 + maximum [IM.findWithDefault 0 (fgeSrc e) acc | e <- ps]
               in IM.insert nid d acc
            depths = foldl' step IM.empty (map fgnId nodes)
         in if IM.null depths then 1 else maximum (IM.elems depths)
      nExtraOrder = length [() | n <- nodes, nodeAnchorCap (p1TargetCUDA cfg) n /= AncNone || fgnIsEffectful n]
      nHorizSlack = if p1EnableHorizontal cfg then min nNodes (nNodes `div` 4 + 2) else 0
      maxRank = max 1 (min nNodes (dagDepth + nExtraOrder + nHorizSlack))

      epr = analyzeEdgePrune cfg fg pce maxRank
      rb = computeRankBounds cfg fg epr maxRank
      bigM = rbBigM rb

  -- 1. Allocate per-node variables (BinChoice for m_u, ExecChoice for exec_u,
  --    ContVar for pi_u, tau_u, eval_u — ZERO dummy fixed columns!).
  mMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        wc = pceWriteCostOf pce n
    mc <-
      if isForced n
        then addObjOffset wc >> pure (BinFixed True)
        else BinFree <$> addBinVar wc
    pure (nid, mc)) nodes

  execMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
    ec <-
      if fgnKind n == NKInput
        then pure (ExecFixed False)
        else
          if not (fgnInlinable n) || IS.member nid rootIds
            then pure (ExecFixed True)
            else ExecFree <$> addContVar 0.0 1.0 0.0
    pure (nid, ec)) nodes

  piMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        loR = fromIntegral (rbEstPi rb nid) :: Double
        hiR = fromIntegral (rbLstPi rb nid) :: Double
    v <- addContVar (if fgnKind n == NKInput then 0.0 else loR) (if fgnKind n == NKInput then 0.0 else max loR hiR) 0.0
    pure (nid, v)) nodes

  tauMap <- fmap IM.fromList $ mapM (\n -> do
    v <- addContVar 0.0 (fromIntegral (maxRank + 1)) 0.0
    pure (fgnId n, v)) nodes

  evalMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        hiM = IM.findWithDefault 1.0e4 nid (epMaxMuls epr)
        loM = if fgnKind n == NKInput then 0.0 else min hiM (IM.findWithDefault 0.0 nid (epMinMuls epr))
    v <- addContVar loM hiM (pceCompCostTotal pce n)
    pure (nid, v)) nodes

  -- 2. Per-edge vertical cluster (x_uv), inline (r_uv), and inline-eval variables.
  let vertRegKnee = if p1TargetCUDA cfg then 40 else 32
  xPairs <-
    sequence
      [ do
          let nu = nodeMap IM.! fgeSrc e
              nv = nodeMap IM.! fgeDst e
              bonus =
                if fgnKind nu == NKFor && fgnKind nv == NKFor
                  then regSpillBonus pce vertRegKnee (0.5 * (pceLaunchCostOf pce nu + pceWriteCostOf pce nu)) nu nv
                  else 0.0
          v <- addBinVar bonus
          addObjOffset (negate bonus)
          pure ((fgeSrc e, fgeDst e), v)
        | e <- edges,
          epEffCanCluster epr e
      ]
  let xMap = Map.fromList xPairs

  rPairs <- sequence [do v <- addBinVar 0.0; pure ((fgeSrc e, fgeDst e), v) | e <- edges, epEffCanInline epr e]
  let rMap = Map.fromList rPairs

  edgeEvalMap <- fmap Map.fromList $
    sequence
      [ do
          let key = (fgeSrc e, fgeDst e)
              srcN = nodeMap IM.! fgeSrc e
              dstN = nodeMap IM.! fgeDst e
              hiEv = pceRelEdgeMult pce e * IM.findWithDefault 1.0e4 (fgeDst e) (epMaxMuls epr)
          v <- addContVar 0.0 hiEv (pceInlineEdgeUnitCost pce srcN dstN e)
          pure (key, v)
        | e <- edges,
          epEffCanInline epr e
      ]

  -- 3. Horizontal fusion pairs (h_uv)
  let domGroups =
        Map.fromListWith
          (++)
          [(fgnDomain n, [fgnId n]) | n <- nodes, fgnKind n `elem` [NKFor, NKReindex, NKScanSeq, NKAssocScan, NKScatter, NKContract, NKRunST]]
      reachMap = fgComputeReachability fg
      horizPairs = selectHorizPairs cfg fg epr domGroups reachMap
      horizRegKnee = if p1TargetCUDA cfg then 32 else 24
  hPairs <-
    sequence
      [ do
          let nu = nodeMap IM.! u
              nv = nodeMap IM.! v
              bonus = regSpillBonus pce horizRegKnee (0.5 * pceLaunchCostOf pce nu) nu nv
          hv <- addBinVar bonus
          addObjOffset (negate bonus)
          pure (p, hv)
        | p@(u, v) <- horizPairs
      ]
  let hMap = Map.fromList hPairs

  -- 3b. Row-Local (rl_uv) & AssocScan-Unpack (au_uv)
  rlPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
              srcN = nodeMap IM.! u
              saveWrite = if not (IS.member u rootIds) && length (fgOutEdges fg u) == 1 then pceWriteCostOf pce srcN else 0.0
          rlV <- addBinVar (negate saveWrite)
          linVar rlV .<=. execExpr (execMap IM.! u)
          linVar rlV .<=. execExpr (execMap IM.! v)
          forM_ (Map.lookup (u, v) rMap) (addMutex rlV)
          forM_ (fgOutEdges fg v) $ \oe ->
            forM_ (Map.lookup (v, fgeDst oe) rMap) (addMutex rlV)
          addRankEqWhen (piMap IM.! u) (piMap IM.! v) (linVar rlV) (mFuseOf rb u v) (mHorizOf rb u v)
          pure ((u, v), rlV)
        | e <- edges,
          epIsRowLocalCand epr e
      ]
  let rlMap = Map.fromList rlPairs
      align8 x = ((x + 7) `div` 8) * 8
      rowBytesOf nid = case IM.lookup nid nodeMap of
        Just nd -> case fgnShape nd of
          SomeSIx (SIxProd _ iSh) -> align8 (evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) iSh * fgnElemBytes nd)
          _ -> 0
        Nothing -> 0
  forM_ rlPairs $ \((u, v), rlUV) ->
    forM_ rlPairs $ \((v', w), rlVW) ->
      when (v == v' && u /= w && rowBytesOf u + rowBytesOf v > defaultRowLocalBudget) $
        addMutex rlUV rlVW

  auPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
          auV <- addBinVar (negate (pceWriteCostOf pce (nodeMap IM.! u)))
          linVar auV .<=. execExpr (execMap IM.! u)
          linVar auV .<=. execExpr (execMap IM.! v)
          -- Soundness: materializeAssocScanUnpack requires u not to leak to
          -- external readers via inlined v, nor v to merge into a RowLocal or
          -- non-pure-NFor cluster.
          forM_ (fgOutEdges fg v) $ \oe ->
            forM_ (Map.lookup (v, fgeDst oe) rMap) (addMutex auV)
          forM_ rlPairs $ \((ra, rb'), rlV) ->
            when (ra == v || rb' == v) $ addMutex auV rlV
          forM_ (xPairs <> hPairs) $ \((sa, sb), sV) ->
            when (sa == v || sb == v) $ do
              let otherId = if sa == v then sb else sa
                  otherN = nodeMap IM.! otherId
              when (fgnKind otherN /= NKFor || fgnHasReduce otherN || fgnHasST otherN) $
                addImplies auV sV
          addRankEqWhen (piMap IM.! u) (piMap IM.! v) (linVar auV) (mFuseOf rb u v) (mHorizOf rb u v)
          pure ((u, v), auV)
        | e <- edges,
          epEdgeAssocUnpackOk epr e
      ]
  let auMap = Map.fromList auPairs

  -- 3c. Cluster size caps & eager triangle transitivity cuts (|grp| <= 10)
  let maxClSz = max 2 (p1MaxClusterSize cfg)
      maxRedBatch = if p1TargetCUDA cfg then 8 else 4
      lookupSepXH = lookupUndir xMap hMap
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
        capFor u =
          case IM.lookup u nodeMap of
            Just nd | fgnKind nd == NKFor && fgnNumElems nd == 1 && fgnHasReduce nd -> min maxClSz maxRedBatch
            _ -> maxClSz
    forM_ sortedGrp $ \u -> do
      let effCap = capFor u
          linked = [sv | v <- sortedGrp, v /= u, Just sv <- [lookupSepXH u v]]
          deg = length linked
      when (deg > effCap - 1) $
        addLinGe (linSum (map linVar linked)) (fromIntegral (deg - (effCap - 1)))
    when (p1EnableTriangleCuts cfg && length sortedGrp >= 3 && length sortedGrp <= 10) $
      forM_
        [ (sUV, sVW, sUW)
          | u <- sortedGrp, v <- sortedGrp, u < v, w <- sortedGrp, v < w,
            Just sUV <- [lookupSepXH u v], Just sVW <- [lookupSepXH v w], Just sUW <- [lookupSepXH u w]
        ]
        $ \(sUV, sVW, sUW) -> do
          linVar sUW .<=. (linVar sUV .+. linVar sVW)
          linVar sUV .<=. (linVar sUW .+. linVar sVW)
          linVar sVW .<=. (linVar sUV .+. linVar sUW)

  -- 4. Core constraints: Manifestness, Execution, Inlining, Diagonal Fusion, Ranks, Multiplicity
  forM_ nodes $ \n -> do
    let nid = fgnId n
        mU = binChoiceExpr (mMap IM.! nid)
        exU = execExpr (execMap IM.! nid)
    when (fgnKind n /= NKInput) $ exU .>=. mU
    when (fgnKind n /= NKInput && fgnInlinable n && not (IS.member nid rootIds)) $ do
      let incSep = [v | ((a, b), v) <- xPairs <> hPairs, a == nid || b == nid]
      addLinLe (exU .-. mU .+. linSum (map linVar incSep)) (fromIntegral (length incSep))

  let outInlEdgesMap = foldl' (\mp e -> if epEffCanInline epr e then IM.insertWith (++) (fgeSrc e) [e] mp else mp) IM.empty edges
  anyInlOutMap <- fmap IM.fromList $
    sequence
      [ do
          vVar <- addContVar 0.0 1.0 0.0
          forM_ outEs $ \oe -> linVar vVar .>=. linVar (rMap Map.! (fgeSrc oe, fgeDst oe))
          pure (nid, vVar)
        | (nid, outEs) <- IM.toList outInlEdgesMap
      ]

  forM_ edges $ \e -> do
    let u = fgeSrc e
        v = fgeDst e
        key = (u, v)
        mU = binChoiceExpr (mMap IM.! u)
        exU = execExpr (execMap IM.! u)
        exV = execExpr (execMap IM.! v)
        piU = piMap IM.! u
        piV = piMap IM.! v
        tauU = tauMap IM.! u
        tauV = tauMap IM.! v
        mX = Map.lookup key xMap
        mR = Map.lookup key rMap
        srcN = nodeMap IM.! u

    case (mX, mR) of
      (Just xV, Just rV) -> addImplies rV xV
      _ -> pure ()
    forM_ (IM.lookup v anyInlOutMap) $ \inlOutV ->
      mU .+. maybe linZero linVar mR .>=. linVar inlOutV
    when (not (p1EnableDiagonal cfg)) $
      forM_ mX $ \xV -> mU .<=. linVar xV

    case (mX, mR) of
      (Just xV, Just rV) -> do
        mU .+. linVar rV .>=. linVar xV
        addLinGe (exU .+. linVar xV) 1.0
        addLinGe (exV .+. linVar xV) 1.0
      (Just xV, Nothing) -> do
        mU .>=. linVar xV
        addLinGe (exU .+. linVar xV) 1.0
        addLinGe (exV .+. linVar xV) 1.0
      (Nothing, Just rV) -> addLinGe (mU .+. linVar rV) 1.0
      (Nothing, Nothing) -> addLinGe mU 1.0

    let mTauInl = fromIntegral (max 1 (rbLstPi rb u + 1)) :: Double
        mSep = mSepOf rb u v
        mFuse = mFuseOf rb u v
        mTauV = mTauOf rb v
    case mR of
      Just rV -> do
        addLinGe (linVar tauV .-. linVar piU .+. linTerm mTauInl rV) 1.0
        addLinGe (linVar tauV .-. linVar tauU .-. linTerm bigM rV) (negate bigM)
      Nothing -> addLinGe (linVar tauV .-. linVar piU) 1.0

    let mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
        extraFT = maybe linZero linVar mExtraF
    case (mX, mR) of
      (Just xV, Just rV) -> do
        addLinGe (linVar piV .-. linVar piU .-. linVar xV .+. linTerm mSep rV) 0.0
        addLinLe (linVar piV .-. linVar piU .-. linTerm mFuse xV .-. linTerm mFuse rV) 0.0
        addLinGe (linVar piV .-. linVar tauU .-. linTerm mTauV rV) (negate mTauV)
      (Just xV, Nothing) -> do
        addLinGe (linVar piV .-. linVar piU .-. linVar xV) 0.0
        addLinLe (linVar piV .-. linVar piU .-. linTerm mFuse xV) 0.0
      (Nothing, Just rV) -> do
        addLinGe (linVar piV .-. linVar piU .+. linTerm mSep rV .+. extraFT) 1.0
        addLinGe (linVar piV .-. linVar tauU .-. linTerm mTauV rV) (negate mTauV)
      (Nothing, Nothing) ->
        when (fgnKind srcN /= NKInput) $
          addLinGe (linVar piV .-. linVar piU .+. extraFT) 1.0

    forM_ mR $ \rV -> do
      let evUV = edgeEvalMap Map.! key
          eV = evalMap IM.! v
          rm = pceRelEdgeMult pce e
          minMulV = IM.findWithDefault 1.0 v (epMinMuls epr)
          mUV = rm * IM.findWithDefault 1.0e4 v (epMaxMuls epr)
      addLinGe (linVar evUV .-. linTerm rm eV .-. linTerm mUV rV) (negate mUV)
      when (minMulV > 0.0) $ addLinGe (linVar evUV .-. linTerm (rm * minMulV) rV) 0.0
      addLinGe (linVar evUV .-. linTerm rm rV .-. (rm *. exV)) (negate rm)

  forM_ nodes $ \n -> do
    let nid = fgnId n
        inlVars = [linVar (edgeEvalMap Map.! (nid, fgeDst e)) | e <- IM.findWithDefault [] nid outInlEdgesMap]
    linVar (evalMap IM.! nid) .>=. (execExpr (execMap IM.! nid) .+. linSum inlVars)

  -- 5. Horizontal fusion constraints
  forM_ (Map.toList hMap) $ \((u, v), hV) -> do
    addRankEqWhen (piMap IM.! u) (piMap IM.! v) (linConst 1.0 .-. linVar hV) (mHorizOf rb v u) (mHorizOf rb u v)
    addLinGe (execExpr (execMap IM.! u) .+. linVar hV) 1.0
    addLinGe (execExpr (execMap IM.! v) .+. linVar hV) 1.0

  -- 6. Anchors & effectful order (barrier critical path emitted after zcTrMap & rootDPSMap)
  (incompConflictAnchors, rlAnchorConflicts) <-
    addAnchorAndEffectConstraints cfg fg domGroups reachMap xMap hMap rMap mMap piMap rlPairs

  -- 7. Launch, cooperative-reduction barrier & shared-read accounting
  addLaunchAndReadAccounting cfg fg pce domGroups execMap xMap hMap rMap rlMap auMap rlPairs auPairs

  -- 8. Unified guaranteed-feasible greedy primal warm-start
  let gd =
        computeGreedyDecisions
          cfg fg pce epr
          (`Map.member` xMap) (`Map.member` rMap) (`Map.member` hMap)
          (rbEstPi rb) (rbLstPi rb)
  forM_ nodes $ \n -> do
    let nid = fgnId n
    setBinChoiceHint (mMap IM.! nid) (gdIsManifest gd nid)
    setExecHint (execMap IM.! nid) (gdIsExec gd nid)
    when (fgnKind n /= NKInput) $
      setHint (piMap IM.! nid) (IM.findWithDefault (fromIntegral (rbEstPi rb nid)) nid (gdPiMap gd))
  forM_ (Map.toList xMap) $ \(key, xV) -> setBinHint xV (not (Set.member key (gdFusedEdges gd)))
  forM_ (Map.toList rMap) $ \((u, _), rV) -> setBinHint rV (IS.member u (gdInlinedNodes gd))
  forM_ (Map.toList hMap) $ \(key, hV) -> setBinHint hV (not (Set.member key (gdHorizEdges gd)))
  forM_ (Map.toList rlMap) $ \(key, rlV) -> setBinHint rlV (Set.member key (gdRowLocalEdges gd))
  forM_ (Map.toList auMap) $ \(_, auV) -> setBinHint auV False

  -- 9. Contraction tree & N-D layout co-optimization
  (treeVarsMap, layoutMap) <- addLayoutAndTreeOpt cfg fg pce xMap rMap mMap

  -- 10. Zero-copy N-D transpose credit
  zcTrMap <- addZeroCopyTransposeOpt cfg fg pce mMap execMap xMap hMap rMap rlMap layoutMap

  forM_ (Map.toList rlMap) $ \((u, v), rlV) -> do
    requireRowMajorLayout nodeMap layoutMap (linVar rlV) u
    requireRowMajorLayout nodeMap layoutMap (linVar rlV) v

  -- 11. Global In-Place ST Handoff
  stHandoffMap <- addSTHandoffOpt cfg fg pce mMap xMap rMap layoutMap zcTrMap

  -- 12. Global Root-Slice Zero-Copy DPS
  rootDPSMap <- addRootDPSOpt fg pce mMap xMap hMap rMap rlMap auMap layoutMap zcTrMap stHandoffMap

  -- 13. Barrier critical path (after zcTrMap and rootDPSMap so eliminated
  --     clusters do not add phantom barriers to maxLamVar)
  addBarrierCriticalPath cfg fg pce rb execMap zcTrMap rootDPSMap xMap hMap rMap rlMap auMap

  -- Add constant root-write offset directly to the HiGHS objective offset!
  addObjOffset $
    sum [pceRootWriteCostOf pce n | n <- nodes, IS.member (fgnId n) rootIds, fgnKind n /= NKInput]

  pure
    Phase1Vars
      { pvX = xMap,
        pvH = hMap,
        pvR = rMap,
        pvM = mMap,
        pvExec = execMap,
        pvPi = piMap,
        pvEval = evalMap,
        pvTree = treeVarsMap,
        pvLayout = layoutMap,
        pvRL = rlMap,
        pvAU = auMap,
        pvZeroCopyTr = zcTrMap,
        pvRootDPS = rootDPSMap,
        pvSTHandoff = stHandoffMap,
        pvLargeDomGroups = [sort grp | grp <- Map.elems domGroups, p1EnableTriangleCuts cfg && length grp > 10],
        pvConflictAnchors = incompConflictAnchors,
        pvRLAnchorConflicts = rlAnchorConflicts
      }

-- | Require node @nid@ to take a row-major layout whenever @gateE == 1@.
requireRowMajorLayout ::
  IM.IntMap FGNode ->
  IM.IntMap (OneHot s TensorLayout) ->
  LinExpr s ->
  Int ->
  MILPBuilder s ()
requireRowMajorLayout nodeMap layoutMap gateE nid =
  let nRank = maybe 1 (length . fgnDims) (IM.lookup nid nodeMap)
      opts = maybe [] oneHotPairs (IM.lookup nid layoutMap)
   in case [le | (lay, le) <- opts, layoutIsRowMajor nRank lay] of
        (rmE : _) -> gateE .<=. rmE
        [] -> addLinLe gateE 0.0

-- | Per-cluster launch, cooperative-reduction barrier, and shared-read cost
-- accounting.
addLaunchAndReadAccounting ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  Map.Map DomainKey [Int] ->
  IM.IntMap (ExecChoice s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  [((Int, Int), BinVar s)] ->
  [((Int, Int), BinVar s)] ->
  MILPBuilder s ()
addLaunchAndReadAccounting cfg fg pce domGroups execMap xMap hMap rMap rlMap auMap rlPairs auPairs = do
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      lookupSepXH = lookupUndir xMap hMap
      rlInByDst = foldl' (\m ((_, v), rlV) -> IM.insertWith (++) v [rlV] m) IM.empty rlPairs
      auInByDst = foldl' (\m ((_, v), auV) -> IM.insertWith (++) v [auV] m) IM.empty auPairs
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
    forM_ sortedGrp $ \u -> do
      let nu = nodeMap IM.! u
          earlierLinked = [sv | prev <- sortedGrp, prev < u, Just sv <- [lookupSepXH prev u]]
          inExtraF = IM.findWithDefault [] u rlInByDst <> IM.findWithDefault [] u auInByDst
          coopRedBarCost =
            if p1SyncPenalty cfg > 0.0
              && fgnKind nu == NKFor
              && fgnNumElems nu == 1
              && maybe False (>= 1024) (fgnReduceDim nu)
              then pceTimeScale pce * p1SyncPenalty cfg
              else 0.0
      repU <- addContVar 0.0 1.0 (pceLaunchCostOf pce nu + coopRedBarCost)
      addLinGe
        (linVar repU .-. execExpr (execMap IM.! u) .-. linSum (map linVar earlierLinked) .+. linSum (map linVar inExtraF))
        (negate (fromIntegral (length earlierLinked)))

  forM_ nodes $ \n ->
    when (fgnKind n `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]) $
      addExecCost (execMap IM.! fgnId n) (pceLaunchCostOf pce n)

  let consumersByProdDom = Map.fromListWith (++) [((fgeSrc e, fgnDomain (nodeMap IM.! fgeDst e)), [e]) | e <- edges]
  forM_ (Map.elems consumersByProdDom) $ \cEdges -> do
    let sortedCons = sortOn fgeDst cEdges
    forM_ sortedCons $ \e -> do
      let p = fgeSrc e
          u = fgeDst e
          rCost = pceReadCostOf pce (nodeMap IM.! p) (nodeMap IM.! u) (fgeMult e)
      loadPU <- addContVar 0.0 1.0 rCost
      let mX = Map.lookup (p, u) xMap
          mR = Map.lookup (p, u) rMap
          mRL = Map.lookup (p, u) rlMap
          mAU = Map.lookup (p, u) auMap
          earlierSameProd = [sv | ePrev <- sortedCons, fgeDst ePrev < u, Just sv <- [lookupSepXH (fgeDst ePrev) u]]
          hasX = maybe 0.0 (const 1.0) mX
      addLinGe
        ( linVar loadPU
            .-. execExpr (execMap IM.! u)
            .+. maybe linZero linVar mR
            .-. maybe linZero linVar mX
            .+. maybe linZero linVar mRL
            .+. maybe linZero linVar mAU
            .-. linSum (map linVar earlierSameProd)
        )
        (negate (hasX + fromIntegral (length earlierSameProd)))

-- | Zero-copy N-D layout-matching transpose elimination variables and credits.
addZeroCopyTransposeOpt ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  IM.IntMap (BinChoice s) ->
  IM.IntMap (ExecChoice s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  IM.IntMap (OneHot s TensorLayout) ->
  MILPBuilder s (IM.IntMap [(Int, [Int], ContVar s)])
addZeroCopyTransposeOpt cfg fg pce mMap execMap xMap hMap rMap rlMap layoutMap
  | not (p1EnableLayoutOpt cfg) = pure IM.empty
  | otherwise =
      let nodeMap = fgNodes fg
          nodes = IM.elems nodeMap
          rootIds = fgRootIds fg
       in fmap (IM.fromList . catMaybes) $
            mapM
              ( \n -> do
                  let nid = fgnId n
                      d = length (fgnDims n)
                  if fgnKind n `elem` [NKFor, NKReindex] && not (IS.member nid rootIds) && d >= 2
                    then case matchPurePermNDNode n of
                      Just perm -> case [fgeSrc e | e <- fgInEdges fg nid] of
                        [srcId]
                          | Just srcNd <- IM.lookup srcId nodeMap,
                            fgnKind srcNd /= NKInput,
                            length (fgnDims srcNd) == d,
                            [fgnDims n !! a | a <- perm] == fgnDims srcNd -> do
                              let srcLVs = maybe [] oneHotPairs (IM.lookup srcId layoutMap)
                                  dstLVs = maybe [] oneHotPairs (IM.lookup nid layoutMap)
                                  credit = pceWriteCostOf pce n + pceLaunchCostOf pce n + pceReadCostOf pce srcNd n 1.0
                              if credit <= 1.0e-9
                                then pure Nothing
                                else do
                                  zVars <-
                                    sequence
                                      [ do
                                          z <- addContVar 0.0 1.0 (negate credit)
                                          let zE = linVar z
                                          zE .<=. sE
                                          zE .<=. dE
                                          zE .<=. binChoiceExpr (mMap IM.! nid)
                                          zE .<=. execExpr (execMap IM.! nid)
                                          zE .<=. binChoiceExpr (mMap IM.! srcId)
                                          zE .<=. execExpr (execMap IM.! srcId)
                                          forM_ (Map.lookup (srcId, nid) xMap) (\v -> zE .<=. linVar v)
                                          forM_ (Map.lookup (srcId, nid) rMap) (\v -> addLinLe (zE .+. linVar v) 1.0)
                                          forM_ (Map.lookup (srcId, nid) rlMap) (\v -> addLinLe (zE .+. linVar v) 1.0)
                                          forM_ (Map.toList hMap) $ \((ha, hb), hV) ->
                                            when (ha == nid || hb == nid) $ zE .<=. linVar hV
                                          forM_ (fgOutEdges fg nid) $ \oe -> do
                                            let oKey = (nid, fgeDst oe)
                                            forM_ (Map.lookup oKey xMap) (\v -> zE .<=. linVar v)
                                            forM_ (Map.lookup oKey rMap) (\v -> addLinLe (zE .+. linVar v) 1.0)
                                            forM_ (Map.lookup oKey rlMap) (\v -> addLinLe (zE .+. linVar v) 1.0)
                                          pure (srcId, perm, z)
                                        | (LayoutStrided sPerm sPads, sE) <- srcLVs,
                                          all (== PadNone) (take d sPads),
                                          (LayoutStrided dPerm dPads, dE) <- dstLVs,
                                          all (== PadNone) (take d dPads),
                                          length sPerm == d && length dPerm == d,
                                          dPerm == [perm !! a | a <- sPerm]
                                      ]
                                  when (length zVars >= 2) $
                                    addLinLe (linSum [linVar z | (_, _, z) <- zVars]) 1.0
                                  pure (if null zVars then Nothing else Just (nid, zVars))
                        _ -> pure Nothing
                      Nothing -> pure Nothing
                    else pure Nothing
              )
              nodes

-- | Global in-place ST handoff variables verifying exact single syntactic
-- reference to @srcN@ inside @stms@ and @RoleSTInit@-only edge.
addSTHandoffOpt ::
  forall s.
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  IM.IntMap (BinChoice s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  IM.IntMap (OneHot s TensorLayout) ->
  IM.IntMap [(Int, [Int], ContVar s)] ->
  MILPBuilder s (Map.Map (Int, Int) (ContVar s))
addSTHandoffOpt cfg fg pce mMap xMap rMap layoutMap zcTrMap = do
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      rootIds = fgRootIds fg
      digestToNodeId = Map.fromList [(fgnDigest nd, fgnId nd) | nd <- nodes]
      resA = resolveDigestKey (fgAliases fg)
      collectSTHandoffs :: forall m. Int -> [STStmt m] -> STMTabPlan -> MILPBuilder s [((Int, Int), ContVar s)]
      collectSTHandoffs dstId stms stPlan
        | IS.member dstId rootIds = pure []
        | otherwise =
            let dstNd = nodeMap IM.! dstId
                cands =
                  [ (srcId, srcNd)
                    | STNewMTab tid _ initN <- stms,
                      let tidInt = nameId tid,
                      IM.member tidInt (stmpDirectOutIds stPlan),
                      not (IS.member tidInt (stmpSkipInitIds stPlan)),
                      let srcCanon = resA (rawNodeDigest initN),
                      Just srcId <- [Map.lookup srcCanon digestToNodeId],
                      let srcNd = nodeMap IM.! srcId,
                      fgnKind srcNd /= NKInput,
                      not (IS.member srcId rootIds),
                      fgnNumElems srcNd == fgnNumElems dstNd,
                      fgnElemBytes srcNd == fgnElemBytes dstNd,
                      [outE] <- [fgOutEdges fg srcId],
                      fgeRoles outE == Set.singleton (RoleSTInit tidInt),
                      countDigestRefsInSTStmts (fgAliases fg) srcCanon stms == 1
                  ]
             in sequence
                  [ do
                      let isNonFusableSrc = not (Map.member (srcId, dstId) xMap) && not (Map.member (srcId, dstId) rMap)
                          credit =
                            pceWriteCostOf pce srcNd
                              + pceReadCostOf pce srcNd dstNd 1.0
                              + if isNonFusableSrc then pceLaunchCostOf pce dstNd + pceTimeScale pce * p1SyncPenalty cfg else 0.0
                      v <- addContVar 0.0 1.0 (negate credit)
                      let vE = linVar v
                      forM_ (Map.lookup (srcId, dstId) xMap) (\xIn -> vE .<=. linVar xIn)
                      vE .<=. binChoiceExpr (mMap IM.! srcId)
                      vE .<=. binChoiceExpr (mMap IM.! dstId)
                      forM_ (IM.findWithDefault [] srcId zcTrMap) $ \(_, _, zV) -> addLinLe (vE .+. linVar zV) 1.0
                      forM_ (IM.elems zcTrMap) $ \zs ->
                        forM_ zs $ \(zSrc, _, zV) -> when (zSrc == srcId) $ addLinLe (vE .+. linVar zV) 1.0
                      forM_ (fgOutEdges fg dstId) $ \oe ->
                        forM_ (Map.lookup (dstId, fgeDst oe) xMap) (\xOut -> vE .<=. linVar xOut)
                      requireRowMajorLayout nodeMap layoutMap vE srcId
                      requireRowMajorLayout nodeMap layoutMap vE dstId
                      forM_ (Map.lookup (srcId, dstId) rMap) (\rV -> addLinLe (vE .+. linVar rV) 1.0)
                      pure ((srcId, dstId), v)
                    | (srcId, srcNd) <- cands
                  ]
  fmap (Map.fromList . concat) $
    mapM
      ( \n -> case fgnRaw n of
          SomeRawNode (NRunST _ _ (STProgram stms resNm)) ->
            collectSTHandoffs (fgnId n) stms (analyzeSTMTabPlan stms (IM.singleton (nameId resNm) (fgnDigest n)))
          _ -> pure []
      )
      nodes

-- | Global root-slice zero-copy DPS elimination variables, mutually exclusive
-- with cluster fusion, inlining, row-local, assoc-unpack, zcTr, and ST handoff.
addRootDPSOpt ::
  FusionGraph ->
  Phase1CostEnv ->
  IM.IntMap (BinChoice s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  Map.Map (Int, Int) (BinVar s) ->
  IM.IntMap (OneHot s TensorLayout) ->
  IM.IntMap [(Int, [Int], ContVar s)] ->
  Map.Map (Int, Int) (ContVar s) ->
  MILPBuilder s (IM.IntMap (Int, [(Digest, Int, Int)], BinVar s))
addRootDPSOpt fg pce mMap xMap hMap rMap rlMap auMap layoutMap zcTrMap stHandoffMap = do
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      rootIds = fgRootIds fg
      digestToNodeId = Map.fromList [(fgnDigest nd, fgnId nd) | nd <- nodes]
      resA = resolveDigestKey (fgAliases fg)
      rootCountsMap = foldl' (\m r -> IM.insertWith (+) r (1 :: Int) m) IM.empty (fgRootList fg)
  fmap (IM.fromList . catMaybes) $
    mapM
      ( \(outIdx, rId) ->
          case IM.lookup rId nodeMap of
            Just rN
              | IM.lookup rId rootCountsMap == Just 1,
                null (fgOutEdges fg rId),
                fgnKind rN == NKFor,
                isNothing (fgnLayoutHint rN),
                SomeRawNode (NFor _ _ b body) <- fgnRaw rN,
                Just rawSlices <- matchRootDisjointSlices (fgDimEnv fg) (fgnNumElems rN) (nameOf b) body ->
                  let resolved = [(resA d, off, cnt) | (d, off, cnt) <- rawSlices]
                      sliceDigs = [d | (d, _, _) <- resolved]
                      eB = fgnElemBytes rN
                      sliceSrcIds =
                        [ (sid, off, cnt)
                          | (d, off, cnt) <- resolved,
                            Just sid <- [Map.lookup d digestToNodeId],
                            let sN = nodeMap IM.! sid,
                            fgnKind sN /= NKInput,
                            not (IS.member sid rootIds),
                            fgnNumElems sN == cnt,
                            fgnElemBytes sN == eB,
                            ((off * eB) `mod` 16 == 0 || cnt == 1)
                        ]
                   in if length sliceSrcIds == length resolved && length sliceDigs == Set.size (Set.fromList sliceDigs)
                        then do
                          let credit =
                                pceRootWriteCostOf pce rN
                                  + pceLaunchCostOf pce rN
                                  + sum [pceReadCostOf pce (nodeMap IM.! sid) rN 1.0 | (sid, _, _) <- sliceSrcIds]
                          dpsV <- addBinVar (negate credit)
                          setBinHint dpsV False
                          forM_ (Map.toList hMap) $ \((ha, hb), hV) ->
                            when (ha == rId || hb == rId) $ addImplies dpsV hV
                          forM_ (fgInEdges fg rId) $ \ie ->
                            forM_ (Map.lookup (fgeSrc ie, rId) xMap) (addImplies dpsV)
                          forM_ (Map.toList rlMap) $ \((ra, rb'), rlV) ->
                            when (ra == rId || rb' == rId) $ addMutex dpsV rlV
                          forM_ (Map.toList auMap) $ \((aa, ab), auV) ->
                            when (aa == rId || ab == rId) $ addMutex dpsV auV
                          forM_ sliceSrcIds $ \(sid, _, _) -> do
                            linVar dpsV .<=. binChoiceExpr (mMap IM.! sid)
                            requireRowMajorLayout nodeMap layoutMap (linVar dpsV) sid
                            forM_ (Map.lookup (sid, rId) rMap) (addMutex dpsV)
                            forM_ (Map.toList auMap) $ \((aa, _), auV) ->
                              when (aa == sid) $ addMutex dpsV auV
                            forM_ (IM.findWithDefault [] sid zcTrMap) $ \(_, _, zV) -> addLinLe (linVar dpsV .+. linVar zV) 1.0
                            forM_ (Map.toList stHandoffMap) $ \((hs, hd), hV) ->
                              when (hs == sid || hd == sid) $ addLinLe (linVar dpsV .+. linVar hV) 1.0
                          pure (Just (rId, (outIdx, resolved, dpsV)))
                        else pure Nothing
            _ -> pure Nothing
      )
      (zip [0 :: Int ..] (fgRootList fg))

--------------------------------------------------------------------------------
-- 4. Solver Entrypoints & Lazy Multicut / Triangle Separation
--------------------------------------------------------------------------------

solvePhase1Single :: ILPPhase1Config -> Int -> FusionGraph -> Either String Phase1Solution
solvePhase1Single cfg cidBase fg = fst <$> solvePhase1SingleDecoded cfg cidBase fg

solvePhase1SingleDecoded :: ILPPhase1Config -> Int -> FusionGraph -> Either String (Phase1Solution, Phase1Decoded)
solvePhase1SingleDecoded cfg cidBase fg = do
  let nodeMap = fgNodes fg
      sepPhase1Cuts :: forall s. Phase1Vars s -> MILPSolution s -> [Cut s]
      sepPhase1Cuts vars sol =
        let lookupSep = lookupUndir (pvX vars) (pvH vars)
            fusedAdjGlobal =
              foldl'
                ( \m ((a, b), sv) ->
                    if not (varBool sol sv)
                      then IM.insertWith (++) a [(b, sv)] (IM.insertWith (++) b [(a, sv)] m)
                      else m
                )
                IM.empty
                (Map.toList (pvX vars) <> Map.toList (pvH vars))
            bfsDisjointPaths src dst = goDisjoint Set.empty
              where
                bfsOne usedEdges = go IS.empty [(src, [])]
                  where
                    go _ [] = Nothing
                    go vis ((q, path) : qs)
                      | q == dst = Just path
                      | IS.member q vis = go vis qs
                      | otherwise =
                          let vis' = IS.insert q vis
                              nbrs =
                                [ (nxt, ((min q nxt, max q nxt), sv) : path)
                                  | (nxt, sv) <- IM.findWithDefault [] q fusedAdjGlobal,
                                    not (IS.member nxt vis'),
                                    not (Set.member (min q nxt, max q nxt) usedEdges)
                                ]
                           in go vis' (qs <> nbrs)
                goDisjoint usedEdges = case bfsOne usedEdges of
                  Nothing -> []
                  Just edgePath ->
                    map snd edgePath : goDisjoint (foldl' (\s (ek, _) -> Set.insert ek s) usedEdges edgePath)
            anchorCuts =
              take 64
                [ cutGe (linSum (map linVar pathVars)) 1.0
                  | (u1, u2) <- pvConflictAnchors vars,
                    pathVars <- bfsDisjointPaths u1 u2,
                    not (null pathVars)
                ]
            rlAnchorCuts =
              take 64
                [ cutLe (linVar rlV .-. linSum (map linVar pathVars)) 0.0
                  | (u, v, ancId, rlV) <- pvRLAnchorConflicts vars,
                    varBool sol rlV,
                    ep <- [u, v],
                    pathVars <- bfsDisjointPaths ep ancId,
                    not (null pathVars)
                ]
            triCuts =
              if p1EnableTriangleCuts cfg && IM.size nodeMap <= 80
                then concatMap (sepGroup lookupSep sol) (pvLargeDomGroups vars)
                else []
         in anchorCuts <> rlAnchorCuts <> triCuts

      sepGroup :: forall s. (Int -> Int -> Maybe (BinVar s)) -> MILPSolution s -> [Int] -> [Cut s]
      sepGroup lookupSep sol grp =
        let fusedAdj =
              foldl'
                ( \m (u, v) -> case lookupSep u v of
                    Just sv | not (varBool sol sv) -> IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                    _ -> m
                )
                IM.empty
                [(u, v) | u <- grp, v <- grp, u < v]
         in take 192 $
              concat
                [ [ cutLe (linVar sUW .-. linVar sUV .-. linVar sVW) 0.0,
                    cutLe (linVar sUV .-. linVar sUW .-. linVar sVW) 0.0,
                    cutLe (linVar sVW .-. linVar sUV .-. linVar sUW) 0.0
                  ]
                  | u <- grp,
                    v <- IM.findWithDefault [] u fusedAdj,
                    Just sUV <- [lookupSep u v],
                    w <- IM.findWithDefault [] v fusedAdj,
                    w > u,
                    w /= v,
                    Just sVW <- [lookupSep v w],
                    Just sUW <- [lookupSep u w],
                    varBool sol sUW
                ]

      nFgNodes = IM.size nodeMap
      lazyRounds = if nFgNodes > 60 then 4 :: Int else 12 :: Int
      baseSc = p1SolverConfig cfg
      isAggressive = maybe False (>= 500) (scMaxMipNodes baseSc)
      effSc
        | nFgNodes > 150 && isAggressive = baseSc {scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc), scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)}
        | nFgNodes > 150 = baseSc {scMaxMipNodes = fmap (min 64) (scMaxMipNodes baseSc), scMipRelGap = max 1.0e-2 (scMipRelGap baseSc)}
        | nFgNodes > 80 && isAggressive = baseSc {scMaxMipNodes = fmap (min 256) (scMaxMipNodes baseSc), scMipRelGap = max 1.0e-3 (scMipRelGap baseSc)}
        | nFgNodes > 80 = baseSc {scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc), scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)}
        | otherwise = baseSc

  decoded <-
    solveMILPWithLazyCuts
      HighsMinimize
      effSc
      lazyRounds
      (buildPhase1MILP cfg fg)
      sepPhase1Cuts
      ( \vars sol ->
          let chosenContractCtc n =
                case IM.lookup (fgnId n) (pvTree vars) of
                  Just oh -> Just (pickOneHot sol oh)
                  Nothing -> case fgnContractTreeCands n of (c0 : _) -> Just c0; [] -> Nothing
              zcTransposes =
                [ ZeroCopyTranspose nid srcId perm dstLay
                  | (nid, entries) <- IM.toList (pvZeroCopyTr vars),
                    (srcId, perm, zV) <- entries,
                    varVal sol zV > 0.5,
                    Just n <- [IM.lookup nid nodeMap],
                    let dstLay = maybe (rowMajorLayout (length (fgnDims n))) (pickOneHot sol) (IM.lookup nid (pvLayout vars))
                ]
              zcTrNodeIds = IS.fromList (map zctDstId zcTransposes)
              chosenLayoutsList =
                [ (fgnDigest n, fgnDims n, lay)
                  | n <- IM.elems nodeMap,
                    let nid = fgnId n,
                    not (IS.member nid zcTrNodeIds),
                    Just oh <- [IM.lookup nid (pvLayout vars)],
                    let lay = pickOneHot sol oh,
                    not (layoutIsRowMajor (length (fgnDims n)) lay) || isJust (fgnLayoutHint n)
                ]
              rootDPSList =
                [ RootDPSSpec rId outIdx slices
                  | (rId, (outIdx, slices, dpsV)) <- IM.toList (pvRootDPS vars),
                    varBool sol dpsV
                ]
              stHandoffsList =
                [(srcId, dstId) | ((srcId, dstId), hV) <- Map.toList (pvSTHandoff vars), varVal sol hV > 0.5]
              auEdges = [(u, v) | ((u, v), auV) <- Map.toList (pvAU vars), varBool sol auV]
           in Phase1Decoded
                { pdExec = \nid -> maybe False (execVal sol) (IM.lookup nid (pvExec vars)),
                  pdManifest = \nid -> maybe False (binChoiceVal sol) (IM.lookup nid (pvM vars)),
                  pdInlined = \u v -> maybe False (varBool sol) (Map.lookup (u, v) (pvR vars)),
                  pdClusterFused = \u v ->
                    maybe False (not . varBool sol) (Map.lookup (u, v) (pvX vars))
                      || maybe False (not . varBool sol) (Map.lookup (v, u) (pvX vars))
                      || maybe False (not . varBool sol) (Map.lookup (u, v) (pvH vars))
                      || maybe False (not . varBool sol) (Map.lookup (v, u) (pvH vars)),
                  pdRowLocalFused = \u v ->
                    maybe False (varBool sol) (Map.lookup (u, v) (pvRL vars))
                      || maybe False (varBool sol) (Map.lookup (v, u) (pvRL vars)),
                  pdAssocUnpackEdges = auEdges,
                  pdZeroCopyTransposes = zcTransposes,
                  pdRootDPS = rootDPSList,
                  pdSTHandoffs = stHandoffsList,
                  pdPi = \nid -> maybe 0.0 (varVal sol) (IM.lookup nid (pvPi vars)),
                  pdEvalMult = \nid -> maybe 0.0 (varVal sol) (IM.lookup nid (pvEval vars)),
                  pdChosenTree = chosenContractCtc,
                  pdChosenLayoutsList = chosenLayoutsList,
                  pdNumInlined = length [() | v <- Map.elems (pvR vars), varBool sol v],
                  pdNumFused =
                    length [() | v <- Map.elems (pvX vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvH vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvRL vars), varBool sol v]
                      + length auEdges,
                  pdObjective = max 0.0 (msObjective sol),
                  pdSolveTimeMs = msSolveTimeMs sol,
                  pdMipGap = msMipGap sol,
                  pdNumCols = msNumCols sol,
                  pdNumRows = msNumRows sol,
                  pdIsOptimal = msStatus sol == HighsOptimal
                }
      )
  sol <- decodePhase1Solution cfg cidBase fg decoded
  pure (sol, decoded)
