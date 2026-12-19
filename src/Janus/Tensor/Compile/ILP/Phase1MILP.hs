{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Branded Phase-1 HiGHS MILP formulation (inspired by van Balen et al.,
-- arXiv:2407.13585, extended to the full @Janus.Tensor@ DSL) with exact lazy
-- multicut & triangle-transitivity separation.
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
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Janus.CBits.HiGHS (HighsSense (..), HighsSolveStatus (..))
import Janus.Tensor.Compile.Algebra.GraphUtil (undirectedWCCs)
import Janus.Tensor.Compile.Algebra.Lattice (Interval (IntClosed), intClosed)
import Janus.Tensor.Compile.Cluster (matchRootDisjointSlices)
import Janus.Tensor.Compile.FusionAlgebra (AnchorCap (..), defaultRowLocalBudget)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    evalSIxSafe,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
  )
import Janus.Tensor.Compile.ILP.EdgePrune
  ( EdgePruneResult (..),
    Phase1CostEnv (..),
    analyzeEdgePrune,
    buildPhase1CostEnv,
    edgeAllPrefAxes,
    edgePrefAxis,
    layoutWriteDeltaCost,
    separatorLayoutsFor,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( ContractTreeCandidate (..),
    EdgeRole (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    SomeRawNode (..),
    anchorsCanCoexist,
    fgComputeReachability,
    fgInEdges,
    fgOutEdges,
    fgnWorkElems,
    isForcedManifestNode,
    nodeAnchorCap,
  )
import Janus.Tensor.Compile.ILP.Greedy (GreedyDecisions (..), computeGreedyDecisions)
import Janus.Tensor.Compile.ILP.Patterns (matchPurePermNDNode)
import Janus.Tensor.Compile.ILP.Reconstruct (decodePhase1Solution)
import Janus.Tensor.Compile.ILP.Solver
  ( Cut (..),
    MILPBuilder,
    MILPSolution (..),
    SolverConfig (..),
    VarId,
    addBinaryVar,
    addContVar,
    addObjCoeff,
    addRowEq,
    addRowGe,
    addRowLe,
    cutGe,
    cutLe,
    setVarHint,
    solveMILPWithLazyCuts,
    varBool,
    varValue,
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
-- 1. Branded Variable Container
--------------------------------------------------------------------------------

data Phase1Vars s = Phase1Vars
  { pvX :: !(Map.Map (Int, Int) (VarId s)),
    pvH :: !(Map.Map (Int, Int) (VarId s)),
    pvR :: !(Map.Map (Int, Int) (VarId s)),
    pvM :: !(IM.IntMap (VarId s)),
    pvExec :: !(IM.IntMap (VarId s)),
    pvPi :: !(IM.IntMap (VarId s)),
    pvEval :: !(IM.IntMap (VarId s)),
    pvTree :: !(IM.IntMap [(ContractTreeCandidate, VarId s)]),
    pvLayout :: !(IM.IntMap [(TensorLayout, VarId s)]),
    pvRL :: !(Map.Map (Int, Int) (VarId s)),
    pvAU :: !(Map.Map (Int, Int) (VarId s)),
    pvZeroCopyTr :: !(IM.IntMap [(Int, [Int], VarId s)]),
    pvRootDPS :: !(IM.IntMap (Int, [(Digest, Int, Int)], VarId s)),
    pvSTHandoff :: !(Map.Map (Int, Int) (VarId s)),
    pvLargeDomGroups :: ![[Int]],
    pvConflictAnchors :: ![(Int, Int)],
    pvRLAnchorConflicts :: ![(Int, Int, Int, VarId s)], -- (u, v, anchorId, rlV)
    pvObjOffset :: !Double
  }

--------------------------------------------------------------------------------
-- 2. Phase-1 MILP Construction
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
      edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
      rootIds = fgRootIds fg
      pce = buildPhase1CostEnv cfg fg
      timeScale = pceTimeScale pce
      tierBwFor = pceTierBwFor pce
      effAluFlopsOf = pceEffAluFlopsOf pce
      compCostTotal = pceCompCostTotal pce
      rootWriteCostOf = pceRootWriteCostOf pce
      writeCostOf = pceWriteCostOf pce
      readCostOf = pceReadCostOf pce
      launchCostOf = pceLaunchCostOf pce
      inlineEdgeUnitCost = pceInlineEdgeUnitCost pce
      relEdgeMult = pceRelEdgeMult pce

      -- Tight upper bound on cluster rank pi_u with horizontal-fusion slack.
      dagDepth =
        let step acc nid =
              let d =
                    case fgInEdges fg nid of
                      [] -> 0 :: Int
                      ps -> 1 + maximum [IM.findWithDefault 0 (fgeSrc e) acc | e <- ps]
               in IM.insert nid d acc
            depths = foldl' step IM.empty (map fgnId nodes)
         in if IM.null depths then 1 else maximum (IM.elems depths)
      nExtraOrder =
        length
          [ ()
            | n <- nodes,
              nodeAnchorCap (p1TargetCUDA cfg) n /= AncNone || fgnIsEffectful n
          ]
      nHorizSlack = if p1EnableHorizontal cfg then min nNodes (nNodes `div` 4 + 2) else 0
      maxRank = max 1 (min nNodes (dagDepth + nExtraOrder + nHorizSlack))
      bigM = fromIntegral (max 2 (maxRank + 1)) :: Double

      epr = analyzeEdgePrune cfg fg pce maxRank
      crossesLicm = epCrossesLicm epr
      scanSeqBlocksFusion = epScanSeqBlocksFusion epr
      effCanCluster = epEffCanCluster epr
      effCanInline = epEffCanInline epr
      isRowLocalCandEdge = epIsRowLocalCand epr
      edgeAssocUnpackOk' = epEdgeAssocUnpackOk epr
      minMuls = epMinMuls epr
      maxMuls = epMaxMuls epr
      isForced = isForcedManifestNode rootIds

  -- 1. Allocate per-node variables (m_u, exec_u, pi_u, tau_u, eval_u).
  mMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
    v <-
      if isForced n
        then addContVar 1.0 1.0 (writeCostOf n)
        else addBinaryVar (writeCostOf n)
    pure (nid, v)) nodes

  execMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
    v <-
      if fgnKind n == NKInput
        then addContVar 0.0 0.0 0.0
        else
          if not (fgnInlinable n) || IS.member nid rootIds
            then addContVar 1.0 1.0 0.0
            else addContVar 0.0 1.0 0.0
    pure (nid, v)) nodes

  -- Forward/backward Galois Interval rank bounds [estPi(u), lstPi(u)] along
  -- strictly mandatory edges.
  let isStrictMandatoryEdge e =
        not (effCanCluster e)
          && not (effCanInline e)
          && not (isRowLocalCandEdge e)
          && not (edgeAssocUnpackOk' e)
          && maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup (fgeSrc e) nodeMap)
      estPiMap =
        let step acc nid =
              let lo =
                    foldl'
                      ( \best e ->
                          let p = fgeSrc e
                           in if maybe True (\sn -> fgnKind sn == NKInput) (IM.lookup p nodeMap)
                                then best
                                else
                                  let pLo = IM.findWithDefault 0 p acc
                                      inc = if isStrictMandatoryEdge e then 1 else 0
                                   in min maxRank (max best (pLo + inc))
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
                          if effCanInline e
                            then best
                            else
                              let s = fgeDst e
                                  sHi = IM.findWithDefault maxRank s acc
                                  dec = if isStrictMandatoryEdge e then 1 else 0
                               in min best (sHi - dec)
                      )
                      maxRank
                      (fgOutEdges fg nid)
                  hi = max (IM.findWithDefault 0 nid estPiMap) hi0
               in IM.insert nid hi acc
         in foldl' step IM.empty (reverse (map fgnId nodes))
      rankIntervals :: IM.IntMap Interval
      rankIntervals =
        IM.fromList
          [ ( nid,
              intClosed
                (IM.findWithDefault 0 nid estPiMap)
                (IM.findWithDefault maxRank nid lstPiMap)
            )
            | n <- nodes,
              let nid = fgnId n
          ]
      estPiOf u = case IM.lookup u rankIntervals of
        Just (IntClosed lo _) -> lo
        _ -> 0
      lstPiOf u = case IM.lookup u rankIntervals of
        Just (IntClosed _ hi) -> hi
        _ -> maxRank
      mSepOf u v = fromIntegral (max 1 (lstPiOf u - estPiOf v + 1)) :: Double
      mFuseOf u v = fromIntegral (max 1 (lstPiOf v - estPiOf u)) :: Double
      mHorizOf u v = fromIntegral (max 1 (lstPiOf u - estPiOf v)) :: Double
      mTauOf v = fromIntegral (max 1 (maxRank + 1 - estPiOf v)) :: Double

  piMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        loRank = fromIntegral (estPiOf nid) :: Double
        hiRank = fromIntegral (lstPiOf nid) :: Double
    v <-
      if fgnKind n == NKInput
        then addContVar 0.0 0.0 0.0
        else addContVar loRank (max loRank hiRank) 0.0
    pure (nid, v)) nodes

  tauMap <- fmap IM.fromList $ mapM (\n -> do
    v <- addContVar 0.0 (fromIntegral (maxRank + 1)) 0.0
    pure (fgnId n, v)) nodes

  evalMap <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        hiM = IM.findWithDefault 1.0e4 nid maxMuls
        loM =
          if fgnKind n == NKInput
            then 0.0
            else min hiM (IM.findWithDefault 0.0 nid minMuls)
    v <- addContVar loM hiM (compCostTotal n)
    pure (nid, v)) nodes

  -- 2. Allocate per-edge variables (x_uv, r_uv, mulEdge_uv)
  let vertRegKnee = if p1TargetCUDA cfg then 40 else 32
  xEntries <-
    sequence
      [ do
          let nu = nodeMap IM.! fgeSrc e
              nv = nodeMap IM.! fgeDst e
              combReg = fgnRegPressure nu + fgnRegPressure nv
              spillBonus =
                if combReg > vertRegKnee && fgnKind nu == NKFor && fgnKind nv == NKFor
                  then
                    let excess = fromIntegral (combReg - vertRegKnee) / fromIntegral vertRegKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * (launchCostOf nu + writeCostOf nu)) spillCost)
                  else 0.0
          v <- addBinaryVar spillBonus
          pure (((fgeSrc e, fgeDst e), v), negate spillBonus)
        | e <- edges,
          effCanCluster e
      ]
  let xPairs = map fst xEntries
      xSpillOffset = sum (map snd xEntries)
      xMap = Map.fromList xPairs

  rPairs <-
    sequence
      [ do
          v <- addBinaryVar 0.0
          pure ((fgeSrc e, fgeDst e), v)
        | e <- edges,
          effCanInline e
      ]
  let rMap = Map.fromList rPairs

  edgeEvalPairs <-
    sequence
      [ do
          let key = (fgeSrc e, fgeDst e)
              srcN = nodeMap IM.! fgeSrc e
              dstN = nodeMap IM.! fgeDst e
              hiEv = relEdgeMult e * IM.findWithDefault 1.0e4 (fgeDst e) maxMuls
              unitCost = inlineEdgeUnitCost srcN dstN e
          v <- addContVar 0.0 hiEv unitCost
          pure (key, v)
        | e <- edges,
          effCanInline e
      ]
  let edgeEvalMap = Map.fromList edgeEvalPairs

  -- 3. Compatible horizontal fusion pairs H (same domain, incomparable, compatible anchors)
  let domGroups =
        Map.fromListWith
          (++)
          [ (fgnDomain n, [fgnId n])
            | n <- nodes,
              fgnKind n `elem` [NKFor, NKReindex, NKScanSeq, NKAssocScan, NKScatter, NKContract, NKRunST]
          ]
      inProdsMap =
        foldl'
          (\mp e -> IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) mp)
          IM.empty
          edges
      outClusConsMap =
        foldl'
          (\mp e -> if effCanCluster e then IM.insertWith IS.union (fgeSrc e) (IS.singleton (fgeDst e)) mp else mp)
          IM.empty
          edges
      nodeBytesOf nid =
        case IM.lookup nid nodeMap of
          Just nd -> fgnNumElems nd * fgnElemBytes nd
          Nothing -> 0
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
            bothLargeUnrelated =
              bu >= largeMemThreshold
                && bv >= largeMemThreshold
                && shB < min bu bv `div` 4
            lu = largeScratchProds u
            lv = largeScratchProds v
            disjointLargeInputs =
              not (IS.null lu)
                && not (IS.null lv)
                && IS.null (IS.intersection lu lv)
                && shB < largeMemThreshold
         in bothLargeUnrelated || disjointLargeInputs
      reachMap = fgComputeReachability fg
      horizPairs =
        if not (p1EnableHorizontal cfg)
          then []
          else
            concat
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
                                  not largeGrp || shB > 0 || (isSmallIndexOnly u && isSmallIndexOnly v),
                                  not (peakMemBlocksHoriz u v shB),
                                  Just nu <- [IM.lookup u nodeMap],
                                  Just nv <- [IM.lookup v nodeMap],
                                  anchorsCanCoexist (nodeAnchorCap (p1TargetCUDA cfg) nu) (nodeAnchorCap (p1TargetCUDA cfg) nv),
                                  fgnKind nu `notElem` [NKContract, NKRunST, NKAssocScan],
                                  fgnKind nv `notElem` [NKContract, NKRunST, NKAssocScan],
                                  not (fgnHasReduce nu && fgnHasReduce nv),
                                  not (fgnNumElems nu == 1 && (fgnHasReduce nu || fgnHasReduce nv)),
                                  not (crossesLicm u v),
                                  not (scanSeqBlocksFusion u v),
                                  fgnElemTag nu == fgnElemTag nv,
                                  fgnHasST nu == fgnHasST nv,
                                  isNothing (matchPurePermNDNode nu),
                                  isNothing (matchPurePermNDNode nv),
                                  not (p1TargetCUDA cfg && fgnNumElems nu <= 256 && fgnAstSize nu + fgnAstSize nv > 80)
                              ]
                        | u <- sortedGrp
                      ]
                | grp <- Map.elems domGroups
              ]

  let regKnee = if p1TargetCUDA cfg then 32 else 24
  hEntries <-
    sequence
      [ do
          let nu = nodeMap IM.! u
              nv = nodeMap IM.! v
              combReg = fgnRegPressure nu + fgnRegPressure nv
              spillBonus =
                if combReg > regKnee
                  then
                    let excess = fromIntegral (combReg - regKnee) / fromIntegral regKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * launchCostOf nu) spillCost)
                  else 0.0
          vVar <- addBinaryVar spillBonus
          pure ((p, vVar), negate spillBonus)
        | p@(u, v) <- horizPairs
      ]
  let hPairs = map fst hEntries
      hSpillOffset = sum (map snd hEntries)
      hMap = Map.fromList hPairs

  -- 3c. Global Row-Local Vertical Fusion (EMRowLocal) & AssocScan-Unpack (EMAssocUnpack).
  --     Launch & read savings are accounted via rep_v and load_{u,v} coupling
  --     (eliminating double-counting!); rlV/auV only carry the eliminated
  --     global buffer write savings when u has a single non-root consumer.
  rlPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
              srcN = nodeMap IM.! u
              outCnt = length (fgOutEdges fg u)
              saveWrite = if not (IS.member u rootIds) && outCnt == 1 then writeCostOf srcN else 0.0
          rlV <- addBinaryVar (negate saveWrite)
          addRowLe [(rlV, 1.0), (execMap IM.! u, -1.0)] 0.0
          addRowLe [(rlV, 1.0), (execMap IM.! v, -1.0)] 0.0
          case Map.lookup (u, v) rMap of
            Just rV -> addRowLe [(rlV, 1.0), (rV, 1.0)] 1.0
            Nothing -> pure ()
          -- If v consumes a private row-local buffer, v cannot be pull-inlined.
          forM_ (fgOutEdges fg v) $ \oe ->
            case Map.lookup (v, fgeDst oe) rMap of
              Just rOut -> addRowLe [(rlV, 1.0), (rOut, 1.0)] 1.0
              Nothing -> pure ()
          -- Convexity: if rl_uv == 1, u and v share the same rank pi!
          let piU = piMap IM.! u
              piV = piMap IM.! v
              mVU = mFuseOf u v
              mUV = mHorizOf u v
          addRowLe [(piV, 1.0), (piU, -1.0), (rlV, mVU)] mVU
          addRowLe [(piU, 1.0), (piV, -1.0), (rlV, mUV)] mUV
          pure ((u, v), rlV)
        | e <- edges,
          isRowLocalCandEdge e
      ]
  let rlMap = Map.fromList rlPairs
      align8 x = ((x + 7) `div` 8) * 8
      rowBytesOf nid =
        case IM.lookup nid nodeMap of
          Just nd -> case fgnShape nd of
            SomeSIx (SIxProd _ iSh) ->
              align8 (evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) iSh * fgnElemBytes nd)
            _ -> 0
          Nothing -> 0
  forM_ rlPairs $ \((u, v), rlUV) ->
    forM_ rlPairs $ \((v', w), rlVW) ->
      when (v == v' && u /= w && rowBytesOf u + rowBytesOf v > defaultRowLocalBudget) $
        addRowLe [(rlUV, 1.0), (rlVW, 1.0)] 1.0

  auPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
              srcN = nodeMap IM.! u
              saveWrite = writeCostOf srcN
          auV <- addBinaryVar (negate saveWrite)
          addRowLe [(auV, 1.0), (execMap IM.! u, -1.0)] 0.0
          addRowLe [(auV, 1.0), (execMap IM.! v, -1.0)] 0.0
          let piU = piMap IM.! u
              piV = piMap IM.! v
              mVU = mFuseOf u v
              mUV = mHorizOf u v
          addRowLe [(piV, 1.0), (piU, -1.0), (auV, mVU)] mVU
          addRowLe [(piU, 1.0), (piV, -1.0), (auV, mUV)] mUV
          pure ((u, v), auV)
        | e <- edges,
          edgeAssocUnpackOk' e
      ]
  let auMap = Map.fromList auPairs

  -- 3b. Enforce p1MaxClusterSize and eager triangle transitivity cuts (|grp| <= 10).
  let maxClSz = max 2 (p1MaxClusterSize cfg)
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
    when (length sortedGrp > maxClSz) $
      forM_ sortedGrp $ \u -> do
        let linked =
              [ sepVar
                | v <- sortedGrp,
                  v /= u,
                  let (a, b) = if u < v then (u, v) else (v, u),
                  Just sepVar <- [Map.lookup (a, b) xMap <|> Map.lookup (a, b) hMap]
              ]
            deg = length linked
        when (deg > maxClSz - 1) $
          addRowGe [(sv, 1.0) | sv <- linked] (fromIntegral (deg - (maxClSz - 1)))
    when (p1EnableTriangleCuts cfg && length sortedGrp >= 3 && length sortedGrp <= 10) $
      forM_
        [ (sUV, sVW, sUW)
          | u <- sortedGrp,
            v <- sortedGrp,
            u < v,
            w <- sortedGrp,
            v < w,
            Just sUV <- [Map.lookup (u, v) xMap <|> Map.lookup (u, v) hMap],
            Just sVW <- [Map.lookup (v, w) xMap <|> Map.lookup (v, w) hMap],
            Just sUW <- [Map.lookup (u, w) xMap <|> Map.lookup (u, w) hMap]
        ]
        $ \(sUV, sVW, sUW) -> do
          addRowLe [(sUW, 1.0), (sUV, -1.0), (sVW, -1.0)] 0.0
          addRowLe [(sUV, 1.0), (sUW, -1.0), (sVW, -1.0)] 0.0
          addRowLe [(sVW, 1.0), (sUV, -1.0), (sUW, -1.0)] 0.0

  -- 4. Core constraints: Manifestness, Execution, Inlining, Diagonal Fusion
  forM_ nodes $ \n -> do
    let nid = fgnId n
        mU = mMap IM.! nid
        exU = execMap IM.! nid
    when (fgnKind n /= NKInput) $
      addRowGe [(exU, 1.0), (mU, -1.0)] 0.0
    when (fgnKind n /= NKInput && fgnInlinable n && not (IS.member nid rootIds)) $ do
      let incX = [xV | ((a, b), xV) <- xPairs, a == nid || b == nid]
          incH = [hV | ((a, b), hV) <- hPairs, a == nid || b == nid]
          degAll = length incX + length incH
      addRowLe
        ((exU, 1.0) : (mU, -1.0) : [(v, 1.0) | v <- incX <> incH])
        (fromIntegral degAll)

  let outInlEdgesMap =
        foldl'
          (\mp e -> if effCanInline e then IM.insertWith (++) (fgeSrc e) [e] mp else mp)
          IM.empty
          edges
  anyInlOutMap <-
    fmap IM.fromList $
      sequence
        [ do
            vVar <- addContVar 0.0 1.0 0.0
            forM_ outEs $ \oe ->
              addRowGe [(vVar, 1.0), (rMap Map.! (fgeSrc oe, fgeDst oe), -1.0)] 0.0
            pure (nid, vVar)
          | (nid, outEs) <- IM.toList outInlEdgesMap
        ]

  forM_ edges $ \e -> do
    let u = fgeSrc e
        v = fgeDst e
        key = (u, v)
        mU = mMap IM.! u
        exU = execMap IM.! u
        exV = execMap IM.! v
        piU = piMap IM.! u
        piV = piMap IM.! v
        tauU = tauMap IM.! u
        tauV = tauMap IM.! v
        mX = Map.lookup key xMap
        mR = Map.lookup key rMap
        srcN = nodeMap IM.! u

    case (mX, mR) of
      (Just xV, Just rV) -> addRowLe [(rV, 1.0), (xV, -1.0)] 0.0
      _ -> pure ()

    case IM.lookup v anyInlOutMap of
      Just inlOutV ->
        case mR of
          Just rV -> addRowGe [(mU, 1.0), (rV, 1.0), (inlOutV, -1.0)] 0.0
          Nothing -> addRowGe [(mU, 1.0), (inlOutV, -1.0)] 0.0
      Nothing -> pure ()

    when (not (p1EnableDiagonal cfg)) $
      case mX of
        Just xV -> addRowLe [(mU, 1.0), (xV, -1.0)] 0.0
        Nothing -> pure ()

    case (mX, mR) of
      (Just xV, Just rV) -> do
        addRowGe [(mU, 1.0), (xV, -1.0), (rV, 1.0)] 0.0
        addRowGe [(exU, 1.0), (xV, 1.0)] 1.0
        addRowGe [(exV, 1.0), (xV, 1.0)] 1.0
      (Just xV, Nothing) -> do
        addRowGe [(mU, 1.0), (xV, -1.0)] 0.0
        addRowGe [(exU, 1.0), (xV, 1.0)] 1.0
        addRowGe [(exV, 1.0), (xV, 1.0)] 1.0
      (Nothing, Just rV) ->
        addRowGe [(mU, 1.0), (rV, 1.0)] 1.0
      (Nothing, Nothing) ->
        addRowGe [(mU, 1.0)] 1.0

    let mTauInl = fromIntegral (max 1 (lstPiOf u + 1)) :: Double
        mSep = mSepOf u v
        mFuse = mFuseOf u v
        mTauV = mTauOf v
    case mR of
      Just rV -> do
        addRowGe [(tauV, 1.0), (piU, -1.0), (rV, mTauInl)] 1.0
        addRowGe [(tauV, 1.0), (tauU, -1.0), (rV, -bigM)] (negate bigM)
      Nothing ->
        addRowGe [(tauV, 1.0), (piU, -1.0)] 1.0

    let mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
        extraFTerm = maybe [] (\fv -> [(fv, 1.0)]) mExtraF
    case (mX, mR) of
      (Just xV, Just rV) -> do
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0), (rV, mSep)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, negate mFuse), (rV, negate mFuse)] 0.0
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, negate mTauV)] (negate mTauV)
      (Just xV, Nothing) -> do
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, negate mFuse)] 0.0
      (Nothing, Just rV) -> do
        addRowGe ([(piV, 1.0), (piU, -1.0), (rV, mSep)] <> extraFTerm) 1.0
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, negate mTauV)] (negate mTauV)
      (Nothing, Nothing) ->
        when (fgnKind srcN /= NKInput) $
          addRowGe ([(piV, 1.0), (piU, -1.0)] <> extraFTerm) 1.0

    case mR of
      Just rV -> do
        let evUV = edgeEvalMap Map.! key
            eV = evalMap IM.! v
            rm = relEdgeMult e
            minMulV = IM.findWithDefault 1.0 v minMuls
            mUV = rm * IM.findWithDefault 1.0e4 v maxMuls
        addRowGe [(evUV, 1.0), (eV, negate rm), (rV, negate mUV)] (negate mUV)
        when (minMulV > 0.0) $
          addRowGe [(evUV, 1.0), (rV, negate (rm * minMulV))] 0.0
        addRowGe [(evUV, 1.0), (rV, negate rm), (exV, negate rm)] (negate rm)
      Nothing -> pure ()

  -- 5. Total relative evaluation multiplicity per node
  forM_ nodes $ \n -> do
    let nid = fgnId n
        eU = evalMap IM.! nid
        exU = execMap IM.! nid
        inlVars = [(edgeEvalMap Map.! (nid, fgeDst e), -1.0) | e <- IM.findWithDefault [] nid outInlEdgesMap]
    addRowGe ((eU, 1.0) : (exU, -1.0) : inlVars) 0.0

  -- 6. Horizontal fusion constraints
  forM_ (Map.toList hMap) $ \((u, v), hV) -> do
    let piU = piMap IM.! u
        piV = piMap IM.! v
        exU = execMap IM.! u
        exV = execMap IM.! v
        mUV = mHorizOf u v
        mVU = mHorizOf v u
    addRowLe [(piU, 1.0), (piV, -1.0), (hV, negate mUV)] 0.0
    addRowLe [(piV, 1.0), (piU, -1.0), (hV, negate mVU)] 0.0
    addRowGe [(exU, 1.0), (hV, 1.0)] 1.0
    addRowGe [(exV, 1.0), (hV, 1.0)] 1.0

  -- 6b. Barrier-level critical path objective for ExecGrid (including exact
  --     lamU == lamV coupling when rlV == 1 or auV == 1!).
  when (p1SyncPenalty cfg > 0.0) $ do
    let syncCost = timeScale * p1SyncPenalty cfg
    maxLamVar <- addContVar 0.0 (fromIntegral maxRank) syncCost
    lamMap <- fmap IM.fromList $ mapM (\n -> do
      let nid = fgnId n
      v <-
        if fgnKind n == NKInput
          then addContVar 0.0 0.0 0.0
          else addContVar 0.0 (fromIntegral maxRank) 0.0
      when (fgnKind n /= NKInput) $
        addRowGe [(maxLamVar, 1.0), (v, -1.0)] 0.0
      pure (nid, v)) nodes
    lamTauMap <- fmap IM.fromList $ mapM (\n -> do
      v <- addContVar 0.0 (fromIntegral (maxRank + 1)) 0.0
      pure (fgnId n, v)) nodes
    forM_ edges $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
          key = (u, v)
          srcN = nodeMap IM.! u
          dstN = nodeMap IM.! v
          lamU = lamMap IM.! u
          lamV = lamMap IM.! v
          ltU = lamTauMap IM.! u
          ltV = lamTauMap IM.! v
          mX = Map.lookup key xMap
          mR = Map.lookup key rMap
          samePt =
            fgeCanCluster e
              && fgnKind srcN == NKFor
              && fgnKind dstN == NKFor
              && fgnNumElems srcN == fgnNumElems dstN
          bothTinySerial =
            not (p1TargetCUDA cfg)
              && fgnNumElems srcN < 1024
              && fgnNumElems dstN < 1024
              && fgnKind srcN /= NKIterate
              && fgnKind dstN /= NKIterate
          stepInc = if samePt || bothTinySerial then 0.0 else 1.0
          mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
          extraLamTerm = maybe [] (\fv -> [(fv, stepInc)]) mExtraF
      when (fgnKind srcN /= NKInput) $ do
        case mR of
          Just rV -> do
            addRowGe ([(ltV, 1.0), (lamU, -1.0), (rV, bigM)] <> extraLamTerm) stepInc
            addRowGe [(ltV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          Nothing ->
            addRowGe ([(ltV, 1.0), (lamU, -1.0)] <> extraLamTerm) stepInc
        case (mX, mR) of
          (Just xV, Just rV) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc), (rV, bigM)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM), (rV, -bigM)] 0.0
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Just xV, Nothing) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM)] 0.0
          (Nothing, Just rV) -> do
            addRowGe ([(lamV, 1.0), (lamU, -1.0), (rV, bigM)] <> extraLamTerm) stepInc
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Nothing, Nothing) ->
            addRowGe ([(lamV, 1.0), (lamU, -1.0)] <> extraLamTerm) stepInc
        -- Enforce lamV == lamU when rlV == 1 or auV == 1!
        case mExtraF of
          Just fV -> do
            addRowLe [(lamV, 1.0), (lamU, -1.0), (fV, bigM)] bigM
            addRowLe [(lamU, 1.0), (lamV, -1.0), (fV, bigM)] bigM
          Nothing -> pure ()
    forM_ (Map.toList hMap) $ \((u, v), hV) -> do
      let lamU = lamMap IM.! u
          lamV = lamMap IM.! v
      addRowLe [(lamU, 1.0), (lamV, -1.0), (hV, -bigM)] 0.0
      addRowLe [(lamV, 1.0), (lamU, -1.0), (hV, -bigM)] 0.0

  -- 7. Big-M-free Anchor Mutual Exclusion + Anchor <-> EMRowLocal Mutex
  let lookupSepXH a b =
        let p = if a < b then (a, b) else (b, a)
         in Map.lookup p xMap <|> Map.lookup p hMap
      xhAdj =
        foldl'
          (\m ((a, b), _) -> IM.insertWith (++) a [b] (IM.insertWith (++) b [a] m))
          IM.empty
          (Map.toList xMap <> Map.toList hMap)
      xhComps = undirectedWCCs (map fgnId nodes) xhAdj
      xhCompOf :: IM.IntMap Int
      xhCompOf =
        IM.fromList [(u, cid) | (cid, comp) <- zip [0 :: Int ..] xhComps, u <- comp]
      sameCompConflictAnchors =
        [ (u1, u2)
          | grp <- Map.elems domGroups,
            let anchors =
                  [ (nid, ac)
                    | nid <- sort grp,
                      let ac = nodeAnchorCap (p1TargetCUDA cfg) (nodeMap IM.! nid),
                      ac /= AncNone
                  ],
            (u1, ac1) <- anchors,
            (u2, ac2) <- anchors,
            u1 < u2,
            not (anchorsCanCoexist ac1 ac2),
            IM.lookup u1 xhCompOf == IM.lookup u2 xhCompOf
        ]
      orderedConflictEdges =
        [ if IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)
            then (u1, u2)
            else (u2, u1)
          | (u1, u2) <- sameCompConflictAnchors,
            IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)
              || IS.member u1 (IM.findWithDefault IS.empty u2 reachMap)
        ]
      orderedConflictAdj =
        foldl' (\m (a, b) -> IM.insertWith IS.union a (IS.singleton b) m) IM.empty orderedConflictEdges
      reducedOrderedConflicts =
        [ (a, b)
          | (a, b) <- orderedConflictEdges,
            not $
              any
                (\w -> IS.member b (IM.findWithDefault IS.empty w reachMap))
                (IS.toList (IS.delete b (IM.findWithDefault IS.empty a orderedConflictAdj)))
        ]
      incompConflictAnchors =
        [ (u1, u2)
          | (u1, u2) <- sameCompConflictAnchors,
            not (IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)),
            not (IS.member u1 (IM.findWithDefault IS.empty u2 reachMap))
        ]
  forM_ reducedOrderedConflicts $ \(loA, hiA) ->
    addRowGe [(piMap IM.! hiA, 1.0), (piMap IM.! loA, -1.0)] 1.0
  forM_ incompConflictAnchors $ \(u1, u2) -> do
    case lookupSepXH u1 u2 of
      Just s12 -> addRowGe [(s12, 1.0)] 1.0
      Nothing -> pure ()
    let n1 = IS.fromList (IM.findWithDefault [] u1 xhAdj)
        n2 = IS.fromList (IM.findWithDefault [] u2 xhAdj)
        common2 = IS.toAscList (IS.intersection n1 n2)
    forM_ common2 $ \w ->
      case (lookupSepXH u1 w, lookupSepXH w u2) of
        (Just s1w, Just sw2) -> addRowGe [(s1w, 1.0), (sw2, 1.0)] 1.0
        _ -> pure ()
    when (IS.size n1 <= 4 && IS.size n2 <= 4) $
      forM_ (IS.toAscList n1) $ \w1 ->
        when (w1 /= u2) $
          forM_ (IS.toAscList n2) $ \w2 ->
            when (w2 /= u1 && w2 /= w1) $
              case (lookupSepXH u1 w1, lookupSepXH w1 w2, lookupSepXH w2 u2) of
                (Just s1, Just s2, Just s3) -> addRowGe [(s1, 1.0), (s2, 1.0), (s3, 1.0)] 1.0
                _ -> pure ()

  -- Anchor <-> EMRowLocal Mutex: ClusterRowLocal cannot contain anchors.
  -- Add direct 1-hop & 2-hop cuts forbidding rl_{u,v} = 1 if u or v merges
  -- with any same-domain anchor, plus lazy multicut entries for longer paths!
  let rlAnchorConflicts =
        [ (u, v, ancId, rlV)
          | ((u, v), rlV) <- rlPairs,
            let domU = fgnDomain (nodeMap IM.! u),
            ancId <- Map.findWithDefault [] domU domGroups,
            nodeAnchorCap (p1TargetCUDA cfg) (nodeMap IM.! ancId) /= AncNone,
            IM.lookup ancId xhCompOf == IM.lookup u xhCompOf
              || IM.lookup ancId xhCompOf == IM.lookup v xhCompOf
        ]
  forM_ rlAnchorConflicts $ \(u, v, ancId, rlV) -> do
    -- 1-hop: if (u, ancId) or (v, ancId) has sep variable s, then rlV <= s
    forM_ [u, v] $ \ep -> do
      case lookupSepXH ep ancId of
        Just s1 -> addRowLe [(rlV, 1.0), (s1, -1.0)] 0.0
        Nothing -> pure ()
      -- 2-hop: rlV <= s_{ep, w} + s_{w, ancId}
      let nEp = IS.fromList (IM.findWithDefault [] ep xhAdj)
          nAnc = IS.fromList (IM.findWithDefault [] ancId xhAdj)
      forM_ (IS.toAscList (IS.intersection nEp nAnc)) $ \w ->
        case (lookupSepXH ep w, lookupSepXH w ancId) of
          (Just sA, Just sB) -> addRowLe [(rlV, 1.0), (sA, -1.0), (sB, -1.0)] 0.0
          _ -> pure ()

  -- 7b. Cross-AssocScan barrier manifestness
  let assocScanIds = [fgnId n | n <- nodes, fgnKind n == NKAssocScan]
  forM_ assocScanIds $ \aid -> do
    let aDom = fgnDomain (nodeMap IM.! aid)
        aDesc = IM.findWithDefault IS.empty aid reachMap
    forM_ edges $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
          nu = nodeMap IM.! u
          nv = nodeMap IM.! v
      when (u /= aid && fgnDomain nu == aDom && fgnDomain nv == aDom && not (IS.member u aDesc) && IS.member v aDesc) $ do
        let mU = mMap IM.! u
        case Map.lookup (u, v) rMap of
          Just rV -> addRowGe [(mU, 1.0), (rV, 1.0)] 1.0
          Nothing -> addRowGe [(mU, 1.0)] 1.0

  -- 8. Effectful NKernelPrim precedence ordering
  let effectfulIds = sort [fgnId n | n <- nodes, fgnIsEffectful n]
  forM_ (zip effectfulIds (drop 1 effectfulIds)) $ \(e1, e2) ->
    addRowGe [(piMap IM.! e2, 1.0), (piMap IM.! e1, -1.0)] 1.0

  -- 9. Exact cluster-launch counting (rep_u) & shared-input read accounting (load_{p,u}),
  --    cleanly coupled with rl_uv and au_uv (ZERO double-counting!).
  let rlInByDst = foldl' (\m ((_, v), rlV) -> IM.insertWith (++) v [rlV] m) IM.empty rlPairs
      auInByDst = foldl' (\m ((_, v), auV) -> IM.insertWith (++) v [auV] m) IM.empty auPairs
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
    forM_ sortedGrp $ \u -> do
      let exU = execMap IM.! u
          earlierLinked =
            [ sepVar
              | prev <- sortedGrp,
                prev < u,
                Just sepVar <- [Map.lookup (prev, u) xMap <|> Map.lookup (prev, u) hMap]
            ]
          inExtraF = IM.findWithDefault [] u rlInByDst <> IM.findWithDefault [] u auInByDst
      repU <- addContVar 0.0 1.0 (launchCostOf (nodeMap IM.! u))
      let k = fromIntegral (length earlierLinked) :: Double
      -- rep_u >= exec_u - sum (1 - sep) - sum rl_in - sum au_in
      -- <=> rep_u - exec_u - sum sep + sum rl_in + sum au_in >= -k
      addRowGe
        ( (repU, 1.0)
            : (exU, -1.0)
            : [(sv, -1.0) | sv <- earlierLinked]
            <> [(fv, 1.0) | fv <- inExtraF]
        )
        (negate k)

  forM_ nodes $ \n ->
    when (fgnKind n `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]) $
      addObjCoeff (execMap IM.! fgnId n) (launchCostOf n)

  let consumersByProdDom =
        Map.fromListWith
          (++)
          [ ((fgeSrc e, fgnDomain (nodeMap IM.! fgeDst e)), [e])
            | e <- edges
          ]
  forM_ (Map.elems consumersByProdDom) $ \cEdges -> do
    let sortedCons = sortOn fgeDst cEdges
    forM_ sortedCons $ \e -> do
      let p = fgeSrc e
          u = fgeDst e
          srcN = nodeMap IM.! p
          dstN = nodeMap IM.! u
          exU = execMap IM.! u
          rCost = readCostOf srcN dstN (fgeMult e)
      loadPU <- addContVar 0.0 1.0 rCost
      let mX = Map.lookup (p, u) xMap
          mR = Map.lookup (p, u) rMap
          mRL = Map.lookup (p, u) rlMap
          mAU = Map.lookup (p, u) auMap
          earlierSameProd =
            [ sepVar
              | ePrev <- sortedCons,
                fgeDst ePrev < u,
                let prev = fgeDst ePrev,
                Just sepVar <- [Map.lookup (prev, u) xMap <|> Map.lookup (prev, u) hMap]
            ]
          hasX = maybe 0.0 (const 1.0) mX
          k = fromIntegral (length earlierSameProd) :: Double
          terms =
            [(loadPU, 1.0), (exU, -1.0)]
              <> maybe [] (\rv -> [(rv, 1.0)]) mR
              <> maybe [] (\xv -> [(xv, -1.0)]) mX
              <> maybe [] (\rlv -> [(rlv, 1.0)]) mRL
              <> maybe [] (\auv -> [(auv, 1.0)]) mAU
              <> [(sv, -1.0) | sv <- earlierSameProd]
      addRowGe terms (negate (hasX + k))

  -- 10. Unified guaranteed-feasible greedy primal warm-start via ILP.Greedy!
  let gd =
        computeGreedyDecisions
          cfg
          fg
          pce
          epr
          (`Map.member` xMap)
          (`Map.member` rMap)
          (`Map.member` hMap)
          estPiOf
          lstPiOf
      greedyInlinedViews = gdInlinedNodes gd
      greedyFusedEdges = gdFusedEdges gd
      greedyFusedSrcs = gdFusedSrcs gd
      greedyRowLocalEdges = gdRowLocalEdges gd
      greedyHorizEdges = gdHorizEdges gd
      warmPiMap = gdPiMap gd
  forM_ nodes $ \n -> do
    let nid = fgnId n
        isInl = IS.member nid greedyInlinedViews
    when (not (isForced n)) $
      setVarHint (mMap IM.! nid) (if IS.member nid greedyFusedSrcs || isInl then 0.0 else 1.0)
    when (fgnKind n /= NKInput && fgnInlinable n && not (IS.member nid rootIds)) $
      setVarHint (execMap IM.! nid) (if isInl then 0.0 else 1.0)
    when (fgnKind n /= NKInput) $
      setVarHint (piMap IM.! nid) (IM.findWithDefault (fromIntegral (estPiOf nid)) nid warmPiMap)
  forM_ (Map.toList xMap) $ \(key, xV) ->
    setVarHint xV (if Set.member key greedyFusedEdges then 0.0 else 1.0)
  forM_ (Map.toList rMap) $ \((u, _), rV) ->
    setVarHint rV (if IS.member u greedyInlinedViews then 1.0 else 0.0)
  forM_ (Map.toList hMap) $ \(key, hV) ->
    setVarHint hV (if Set.member key greedyHorizEdges then 0.0 else 1.0)
  forM_ (Map.toList rlMap) $ \(key, rlV) ->
    setVarHint rlV (if Set.member key greedyRowLocalEdges then 1.0 else 0.0)
  forM_ (Map.toList auMap) $ \(_, auV) ->
    setVarHint auV 0.0

  -- 10b. Phase-1 <-> planTopK Contraction-Tree Co-Optimization
  treeVarsMap <- fmap IM.fromList $ do
    pairs <- mapM (\n ->
      case fgnContractTreeCands n of
        cands@(ctc0 : _ : _) -> do
          let baseScore = ctcScore ctc0
              baseScratch = ctcExtraScratch ctc0
          tVars <- sequence
            [ do
                let deltaTime = timeScale * (ctcScore ctc - baseScore)
                    deltaScratch = timeScale * 1.0e-12 * fromIntegral (ctcExtraScratch ctc - baseScratch)
                v <- addBinaryVar (deltaTime + deltaScratch)
                setVarHint v (if idx == (0 :: Int) then 1.0 else 0.0)
                pure (ctc, v)
              | (idx, ctc) <- zip [0 ..] cands
            ]
          addRowEq [(v, 1.0) | (_, v) <- tVars] 1.0
          pure [(fgnId n, tVars)]
        _ -> pure []) nodes
    pure (concat pairs)

  -- 11. Joint N-D Physical Data Layout Selection (using shared EdgePrune helpers!)
  let hw = p1HardwareProfile cfg
      addEdgeReadPen ::
        FGNode ->
        FGNode ->
        Int ->
        [Int] ->
        Double ->
        Double ->
        Maybe (VarId s) ->
        Maybe (VarId s) ->
        TensorLayout ->
        Maybe (VarId s) ->
        Maybe (VarId s) ->
        Maybe Int ->
        MILPBuilder s ()
      addEdgeReadPen srcN dstN d dims baseReadC effReads mX mR lay mLVar mTVar prefAx = do
        let isNonRow = not (layoutIsRowMajor d lay)
            isCompactStruct = case lay of
              LayoutPackedTriangular {} -> True
              LayoutDiagonal {ldBand = Just _} -> True
              _ -> False
            isTiled = case lay of LayoutTiled {} -> True; LayoutHierarchical {} -> True; _ -> False
            isStrided = case lay of LayoutStrided {} -> True; _ -> False
            isPureTranspDst = isJust (matchPurePermNDNode dstN)
            srcOrthogonal =
              let prefs = concatMap (edgeAllPrefAxes fg srcN) (fgOutEdges fg (fgnId srcN))
               in Set.size (Set.fromList prefs) >= 2
            physElems = layoutPhysicalSize dims lay
            sizeRatio = fromIntegral physElems / fromIntegral (max 1 (fgnNumElems srcN))
            opExtraPen
              | not isNonRow || isCompactStruct = 0.0
              | fgnKind dstN == NKKernelPrim = 1.5
              | fgnKind dstN `elem` [NKRunST, NKRunSTMulti] = 1.5
              | fgnKind dstN == NKContract && p1TargetCUDA cfg = 4.0
              | fgnKind dstN == NKContract && (not isStrided || fgnNumElems dstN <= 64) = 1.5
              | fgnKind dstN == NKFor && not isPureTranspDst && p1TargetCUDA cfg = 0.85
              | fgnKind dstN == NKFor && not isPureTranspDst && not isStrided && not (isTiled && srcOrthogonal) = 0.65
              | otherwise = 0.0
            effReadRatio =
              if physElems < fgnNumElems srcN
                then layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx * sizeRatio
                else layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx
            penFactor = (effReadRatio - 1.0) + opExtraPen
            aluReadC =
              timeScale
                * effReads
                * (layoutIndexAluFlops lay / max 1.0 (effAluFlopsOf srcN))
            penCost = penFactor * baseReadC + aluReadC
            posVars = catMaybes [mLVar, mTVar, mX]
            nPos = length posVars
        if penCost > 1.0e-9
          then
            case (posVars, mR) of
              ([], Nothing) -> pure ()
              ([singleV], Nothing) -> addObjCoeff singleV penCost
              _ -> do
                qVar <- addContVar 0.0 1.0 penCost
                let terms =
                      (qVar, 1.0)
                        : [(v, -1.0) | v <- posVars]
                        <> maybe [] (\rV -> [(rV, 1.0)]) mR
                addRowGe terms (negate (fromIntegral (max 0 (nPos - 1))))
          else
            when (penCost < -1.0e-9) $
              case (posVars, mR) of
                ([], Nothing) -> pure ()
                ([singleV], Nothing) -> addObjCoeff singleV penCost
                _ -> do
                  qVar <- addContVar 0.0 1.0 penCost
                  forM_ posVars $ \v ->
                    addRowLe [(qVar, 1.0), (v, -1.0)] 0.0
                  case mR of
                    Just rV -> addRowLe [(qVar, 1.0), (rV, 1.0)] 1.0
                    Nothing -> pure ()

  layoutPairs <- fmap IM.fromList $ mapM (\n -> do
    let nid = fgnId n
        dims = fgnDims n
        d = length dims
        outEs = fgOutEdges fg nid
        allPrefAxes = concatMap (edgeAllPrefAxes fg n) outEs
        cands = separatorLayoutsFor cfg fg False nid
    case cands of
      [] -> pure (nid, [])
      [onlyLay] -> do
        v <- addContVar 1.0 1.0 0.0
        let isPinnedNonRow = not (layoutIsRowMajor d onlyLay)
            isPinnedSep = isJust (fgnLayoutHint n)
        when (isPinnedNonRow && fgnKind n /= NKInput) $ do
          let deltaWriteC = layoutWriteDeltaCost cfg pce n allPrefAxes onlyLay
          when (abs deltaWriteC > 1.0e-9) $
            addObjCoeff (mMap IM.! nid) deltaWriteC
        -- Always emit read-locality penalty for pinned separator ports
        -- (whether row-major or non-row-major!) so CSSeries/CSRepeat comparisons
        -- across candidate boundary layouts are exact!
        forM_ outEs $ \e -> do
          let dstId = fgeDst e
              dstN = nodeMap IM.! dstId
              roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
              baseReadC = readCostOf n dstN (fgeMult e)
              effReads =
                min
                  (fromIntegral (fgnNumElems n) * 4.0)
                  (fromIntegral (fgnWorkElems dstN) * fgeMult e)
              mX = Map.lookup (nid, dstId) xMap
              mR = Map.lookup (nid, dstId) rMap
          case IM.lookup dstId treeVarsMap of
            Just tVars | not (null roleEids) -> do
              let perOpReadC = baseReadC / fromIntegral (length roleEids)
                  perOpEffReads = effReads / fromIntegral (length roleEids)
              forM_ roleEids $ \eid ->
                forM_ tVars $ \(ctc, tVar) ->
                  let prefAxK = IM.findWithDefault (edgePrefAxis fg n e) eid (ctcLeafPrefs ctc)
                   in addEdgeReadPen n dstN d dims perOpReadC perOpEffReads mX mR onlyLay Nothing (Just tVar) prefAxK
            _ ->
              when (isPinnedNonRow || isPinnedSep) $
                addEdgeReadPen n dstN d dims baseReadC effReads mX mR onlyLay (Just v) Nothing (edgePrefAxis fg n e)
        pure (nid, [(onlyLay, v)])
      _ -> do
        layVars <- sequence
          [ do
              v <- addBinaryVar 0.0
              setVarHint v (if idx == (0 :: Int) then 1.0 else 0.0)
              let deltaWriteC = layoutWriteDeltaCost cfg pce n allPrefAxes lay
              when (abs deltaWriteC > 1.0e-9) $ do
                if deltaWriteC > 0.0
                  then do
                    mLay <- addContVar 0.0 1.0 deltaWriteC
                    addRowGe [(mLay, 1.0), (v, -1.0), (mMap IM.! nid, -1.0)] (-1.0)
                  else do
                    mLay <- addContVar 0.0 1.0 deltaWriteC
                    addRowLe [(mLay, 1.0), (v, -1.0)] 0.0
                    addRowLe [(mLay, 1.0), (mMap IM.! nid, -1.0)] 0.0
              pure (lay, v)
            | (idx, lay) <- zip [0 ..] cands
          ]
        addRowEq [(v, 1.0) | (_, v) <- layVars] 1.0
        forM_ outEs $ \e -> do
          let dstId = fgeDst e
              dstN = nodeMap IM.! dstId
              prefAx = edgePrefAxis fg n e
              baseReadC = readCostOf n dstN (fgeMult e)
              effReads =
                min
                  (fromIntegral (fgnNumElems n) * 4.0)
                  (fromIntegral (fgnWorkElems dstN) * fgeMult e)
              mX = Map.lookup (nid, dstId) xMap
              mR = Map.lookup (nid, dstId) rMap
              roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
          case IM.lookup dstId treeVarsMap of
            Just tVars | not (null roleEids) -> do
              let perOpReadC = baseReadC / fromIntegral (length roleEids)
                  perOpEffReads = effReads / fromIntegral (length roleEids)
              forM_ roleEids $ \eid ->
                forM_ tVars $ \(ctc, tVar) ->
                  let prefAxK = IM.findWithDefault prefAx eid (ctcLeafPrefs ctc)
                   in forM_ layVars $ \(lay, lVar) ->
                        addEdgeReadPen n dstN d dims perOpReadC perOpEffReads mX mR lay (Just lVar) (Just tVar) prefAxK
            _ ->
              forM_ layVars $ \(lay, lVar) ->
                addEdgeReadPen n dstN d dims baseReadC effReads mX mR lay (Just lVar) Nothing prefAx
        pure (nid, layVars)) nodes

  let requireRowMajor :: VarId s -> Int -> MILPBuilder s ()
      requireRowMajor gateV nid =
        let nLays = IM.findWithDefault [] nid layoutPairs
            nRank = maybe 1 (length . fgnDims) (IM.lookup nid nodeMap)
         in case [lv | (lay, lv) <- nLays, layoutIsRowMajor nRank lay] of
              (rmV : _) -> addRowLe [(gateV, 1.0), (rmV, -1.0)] 0.0
              [] -> addRowLe [(gateV, 1.0)] 0.0

  -- 9b. Zero-copy layout-matching N-D transpose credit & decision.
  --     FIX (3D+ non-involutions): dst[c] = src[c_{perm!!0}, ...] means src's
  --     axis k is dst's axis (perm !! k), so src's physical axis order sPerm
  --     matches dst's physical axis order dPerm iff dPerm == [perm !! a | a <- sPerm]!
  zcTrEntries <-
    if not (p1EnableLayoutOpt cfg)
      then pure []
      else fmap catMaybes $
        mapM (\n -> do
          let nid = fgnId n
              d = length (fgnDims n)
          if fgnKind n `elem` [NKFor, NKReindex] && not (IS.member nid rootIds) && d >= 2
            then case matchPurePermNDNode n of
              Just perm ->
                case [fgeSrc e | e <- fgInEdges fg nid] of
                  [srcId]
                    | Just srcNd <- IM.lookup srcId nodeMap,
                      fgnKind srcNd /= NKInput,
                      length (fgnDims srcNd) == d,
                      [fgnDims n !! a | a <- perm] == fgnDims srcNd -> do
                        let srcLVs = IM.findWithDefault [] srcId layoutPairs
                            dstLVs = IM.findWithDefault [] nid layoutPairs
                            credit = writeCostOf n + launchCostOf n + readCostOf srcNd n 1.0
                            mT = mMap IM.! nid
                        if credit <= 1.0e-9
                          then pure Nothing
                          else do
                            zVars <- fmap catMaybes $
                              sequence
                                [ do
                                    z <- addContVar 0.0 1.0 (negate credit)
                                    addRowLe [(z, 1.0), (sv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (dv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (mT, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (execMap IM.! nid, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (mMap IM.! srcId, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (execMap IM.! srcId, -1.0)] 0.0
                                    case Map.lookup (srcId, nid) xMap of
                                      Just xIn -> addRowLe [(z, 1.0), (xIn, -1.0)] 0.0
                                      Nothing -> pure ()
                                    case Map.lookup (srcId, nid) rMap of
                                      Just rIn -> addRowLe [(z, 1.0), (rIn, 1.0)] 1.0
                                      Nothing -> pure ()
                                    case Map.lookup (srcId, nid) rlMap of
                                      Just rlIn -> addRowLe [(z, 1.0), (rlIn, 1.0)] 1.0
                                      Nothing -> pure ()
                                    forM_ (Map.toList hMap) $ \((ha, hb), hV) ->
                                      when (ha == nid || hb == nid) $
                                        addRowLe [(z, 1.0), (hV, -1.0)] 0.0
                                    forM_ (fgOutEdges fg nid) $ \oe -> do
                                      let oKey = (nid, fgeDst oe)
                                      case Map.lookup oKey xMap of
                                        Just xOut -> addRowLe [(z, 1.0), (xOut, -1.0)] 0.0
                                        Nothing -> pure ()
                                      case Map.lookup oKey rMap of
                                        Just rOut -> addRowLe [(z, 1.0), (rOut, 1.0)] 1.0
                                        Nothing -> pure ()
                                      case Map.lookup oKey rlMap of
                                        Just rlOut -> addRowLe [(z, 1.0), (rlOut, 1.0)] 1.0
                                        Nothing -> pure ()
                                    pure (Just (srcId, perm, z))
                                  | (LayoutStrided sPerm sPads, sv) <- srcLVs,
                                    all (== PadNone) (take d sPads),
                                    (LayoutStrided dPerm dPads, dv) <- dstLVs,
                                    all (== PadNone) (take d dPads),
                                    length sPerm == d && length dPerm == d,
                                    dPerm == [perm !! a | a <- sPerm]
                                ]
                            when (length zVars >= 2) $
                              addRowLe [(z, 1.0) | (_, _, z) <- zVars] 1.0
                            pure (if null zVars then Nothing else Just (nid, zVars))
                  _ -> pure Nothing
              Nothing -> pure Nothing
            else pure Nothing) nodes
  let zcTrMap = IM.fromList zcTrEntries

  -- 9c. Row-Local physical layout constraints
  forM_ (Map.toList rlMap) $ \((u, v), rlV) -> do
    requireRowMajor rlV u
    requireRowMajor rlV v

  -- 9f. Global In-Place ST Handoff (allocated before Root-Slice DPS so DPS can
  --     enforce mutual exclusion against ST handoff on slice producers!).
  --     FIX: Exclude root dstId (IS.member dstId rootIds) so init-inlining isn't
  --     blocked by a phantom handoff credit that decodePhase1Solution rejects!
  let digestToNodeId = Map.fromList [(fgnDigest nd, fgnId nd) | nd <- nodes]
      collectSTHandoffs :: forall m. Int -> [STStmt m] -> STMTabPlan -> MILPBuilder s [((Int, Int), VarId s)]
      collectSTHandoffs dstId stms stPlan
        | IS.member dstId rootIds = pure []
        | otherwise =
            let resA = resolveDigestKey (fgAliases fg)
                dstNd = nodeMap IM.! dstId
                cands =
                  [ (srcId, srcNd)
                    | STNewMTab tid _ initN <- stms,
                      let tidInt = nameId tid,
                      IM.member tidInt (stmpDirectOutIds stPlan),
                      not (IS.member tidInt (stmpSkipInitIds stPlan)),
                      Just srcId <- [Map.lookup (resA (rawNodeDigest initN)) digestToNodeId],
                      let srcNd = nodeMap IM.! srcId,
                      fgnKind srcNd /= NKInput,
                      not (IS.member srcId rootIds),
                      fgnNumElems srcNd == fgnNumElems dstNd,
                      fgnElemBytes srcNd == fgnElemBytes dstNd,
                      length (fgOutEdges fg srcId) == 1
                  ]
             in sequence
                  [ do
                      let isNonFusableSrc =
                            not (Map.member (srcId, dstId) xMap)
                              && not (Map.member (srcId, dstId) rMap)
                          credit =
                            writeCostOf srcNd
                              + readCostOf srcNd dstNd 1.0
                              + if isNonFusableSrc
                                then launchCostOf dstNd + timeScale * p1SyncPenalty cfg
                                else 0.0
                      v <- addContVar 0.0 1.0 (negate credit)
                      case Map.lookup (srcId, dstId) xMap of
                        Just xIn -> addRowLe [(v, 1.0), (xIn, -1.0)] 0.0
                        Nothing -> pure ()
                      addRowLe [(v, 1.0), (mMap IM.! srcId, -1.0)] 0.0
                      addRowLe [(v, 1.0), (mMap IM.! dstId, -1.0)] 0.0
                      forM_ (IM.findWithDefault [] srcId zcTrMap) $ \(_, _, zV) ->
                        addRowLe [(v, 1.0), (zV, 1.0)] 1.0
                      forM_ (IM.elems zcTrMap) $ \zs ->
                        forM_ zs $ \(zSrc, _, zV) ->
                          when (zSrc == srcId) $
                            addRowLe [(v, 1.0), (zV, 1.0)] 1.0
                      forM_ (fgOutEdges fg dstId) $ \oe ->
                        case Map.lookup (dstId, fgeDst oe) xMap of
                          Just xOut -> addRowLe [(v, 1.0), (xOut, -1.0)] 0.0
                          Nothing -> pure ()
                      requireRowMajor v srcId
                      requireRowMajor v dstId
                      case Map.lookup (srcId, dstId) rMap of
                        Just rV -> addRowLe [(v, 1.0), (rV, 1.0)] 1.0
                        Nothing -> pure ()
                      pure ((srcId, dstId), v)
                    | (srcId, srcNd) <- cands
                  ]
  stHandoffPairs <- fmap concat $
    mapM (\n ->
      case fgnRaw n of
        SomeRawNode (NRunST _ _ (STProgram stms resNm)) ->
          let stPlan = analyzeSTMTabPlan stms (IM.singleton (nameId resNm) (fgnDigest n))
           in collectSTHandoffs (fgnId n) stms stPlan
        _ -> pure []) nodes
  let stHandoffMap = Map.fromList stHandoffPairs

  -- 9e. Global Root-Slice Zero-Copy DPS (EMZeroCopyAlias)
  --     FIX: Use rootWriteCostOf rN (not always-zero writeCostOf rN!), forbid
  --     multi-consumer roots (null (fgOutEdges fg rId)), and add explicit mutexes
  --     against xMap/hMap on rId, rMap on (sid, rId), zcTrMap, and stHandoffMap!
  let rootCountsMap = foldl' (\m r -> IM.insertWith (+) r (1 :: Int) m) IM.empty (fgRootList fg)
  rootDPSEntries <- fmap catMaybes $
    mapM (\(outIdx, rId) ->
      case IM.lookup rId nodeMap of
        Just rN
          | IM.lookup rId rootCountsMap == Just 1,
            null (fgOutEdges fg rId),
            fgnKind rN == NKFor,
            isNothing (fgnLayoutHint rN),
            SomeRawNode (NFor _ _ b body) <- fgnRaw rN,
            Just rawSlices <- matchRootDisjointSlices (fgDimEnv fg) (fgnNumElems rN) (nameOf b) body ->
              let resA = resolveDigestKey (fgAliases fg)
                  resolved = [(resA d, off, cnt) | (d, off, cnt) <- rawSlices]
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
                            rootWriteCostOf rN
                              + launchCostOf rN
                              + sum [readCostOf (nodeMap IM.! sid) rN 1.0 | (sid, _, _) <- sliceSrcIds]
                      dpsV <- addBinaryVar (negate credit)
                      setVarHint dpsV 0.0
                      -- rId must remain a standalone root cluster (not fused with x/h)
                      forM_ (Map.toList hMap) $ \((ha, hb), hV) ->
                        when (ha == rId || hb == rId) $
                          addRowLe [(dpsV, 1.0), (hV, -1.0)] 0.0
                      forM_ (fgInEdges fg rId) $ \ie ->
                        case Map.lookup (fgeSrc ie, rId) xMap of
                          Just xV -> addRowLe [(dpsV, 1.0), (xV, -1.0)] 0.0
                          Nothing -> pure ()
                      forM_ sliceSrcIds $ \(sid, _, _) -> do
                        addRowLe [(dpsV, 1.0), (mMap IM.! sid, -1.0)] 0.0
                        requireRowMajor dpsV sid
                        case Map.lookup (sid, rId) rMap of
                          Just rV -> addRowLe [(dpsV, 1.0), (rV, 1.0)] 1.0
                          Nothing -> pure ()
                        forM_ (IM.findWithDefault [] sid zcTrMap) $ \(_, _, zV) ->
                          addRowLe [(dpsV, 1.0), (zV, 1.0)] 1.0
                        forM_ (Map.toList stHandoffMap) $ \((hs, hd), hV) ->
                          when (hs == sid || hd == sid) $
                            addRowLe [(dpsV, 1.0), (hV, 1.0)] 1.0
                      pure (Just (rId, (outIdx, resolved, dpsV)))
                    else pure Nothing
        _ -> pure Nothing) (zip [0 :: Int ..] (fgRootList fg))
  let rootDPSMap = IM.fromList rootDPSEntries

  let largeDomGroups =
        [ sort grp
          | grp <- Map.elems domGroups,
            p1EnableTriangleCuts cfg && length grp > 10
        ]
      rootWriteOffset =
        sum
          [ rootWriteCostOf n
            | n <- nodes,
              IS.member (fgnId n) rootIds,
              fgnKind n /= NKInput
          ]
      totalObjOffset = xSpillOffset + hSpillOffset + rootWriteOffset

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
        pvLayout = layoutPairs,
        pvRL = rlMap,
        pvAU = auMap,
        pvZeroCopyTr = zcTrMap,
        pvRootDPS = rootDPSMap,
        pvSTHandoff = stHandoffMap,
        pvLargeDomGroups = largeDomGroups,
        pvConflictAnchors = incompConflictAnchors,
        pvRLAnchorConflicts = rlAnchorConflicts,
        pvObjOffset = totalObjOffset
      }

--------------------------------------------------------------------------------
-- 3. Solver Entrypoints & Lazy Multicut / Triangle Separation
--------------------------------------------------------------------------------

solvePhase1Single ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Single cfg cidBase fg = fst <$> solvePhase1SingleDecoded cfg cidBase fg

solvePhase1SingleDecoded ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Either String (Phase1Solution, Phase1Decoded)
solvePhase1SingleDecoded cfg cidBase fg = do
  let nodeMap = fgNodes fg
      sepPhase1Cuts :: forall s. Phase1Vars s -> MILPSolution s -> [Cut s]
      sepPhase1Cuts vars sol =
        let lookupSep a b =
              let p = if a < b then (a, b) else (b, a)
               in Map.lookup p (pvX vars) <|> Map.lookup p (pvH vars)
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
                goDisjoint usedEdges =
                  case bfsOne usedEdges of
                    Nothing -> []
                    Just edgePath ->
                      let used' = foldl' (\s (ek, _) -> Set.insert ek s) usedEdges edgePath
                       in map snd edgePath : goDisjoint used'
            anchorCuts =
              take 64
                [ cutGe [(sv, 1.0) | sv <- pathVars] 1.0
                  | (u1, u2) <- pvConflictAnchors vars,
                    pathVars <- bfsDisjointPaths u1 u2,
                    not (null pathVars)
                ]
            rlAnchorCuts =
              take 64
                [ cutLe ((rlV, 1.0) : [(sv, -1.0) | sv <- pathVars]) 0.0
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

      sepGroup :: forall s. (Int -> Int -> Maybe (VarId s)) -> MILPSolution s -> [Int] -> [Cut s]
      sepGroup lookupSep sol grp =
        let fusedAdj =
              foldl'
                ( \m (u, v) ->
                    case lookupSep u v of
                      Just sv | not (varBool sol sv) -> IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                      _ -> m
                )
                IM.empty
                [(u, v) | u <- grp, v <- grp, u < v]
            cuts =
              [ cutLe [(sUW, 1.0), (sUV, -1.0), (sVW, -1.0)] 0.0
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
         in take 64 cuts

      nFgNodes = IM.size nodeMap
      lazyRounds = if nFgNodes > 60 then 2 :: Int else 4 :: Int
      baseSc = p1SolverConfig cfg
      isAggressive = maybe False (>= 500) (scMaxMipNodes baseSc)
      effSc
        | nFgNodes > 150 && isAggressive =
            baseSc
              { scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc),
                scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)
              }
        | nFgNodes > 150 =
            baseSc
              { scMaxMipNodes = fmap (min 64) (scMaxMipNodes baseSc),
                scMipRelGap = max 1.0e-2 (scMipRelGap baseSc)
              }
        | nFgNodes > 80 && isAggressive =
            baseSc
              { scMaxMipNodes = fmap (min 256) (scMaxMipNodes baseSc),
                scMipRelGap = max 1.0e-3 (scMipRelGap baseSc)
              }
        | nFgNodes > 80 =
            baseSc
              { scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc),
                scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)
              }
        | otherwise = baseSc

  decoded <-
    solveMILPWithLazyCuts
      HighsMinimize
      effSc
      lazyRounds
      (buildPhase1MILP cfg fg)
      sepPhase1Cuts
      ( \vars sol ->
          let chosenContractCtc :: FGNode -> Maybe ContractTreeCandidate
              chosenContractCtc n =
                case IM.lookup (fgnId n) (pvTree vars) of
                  Just opts@((c0, _) : _) ->
                    case [ctc | (ctc, v) <- opts, varBool sol v] of
                      (c : _) -> Just c
                      [] -> Just c0
                  _ -> case fgnContractTreeCands n of
                    (c0 : _) -> Just c0
                    [] -> Nothing
              pickChosen [] = Nothing
              pickChosen [(l, _)] = Just l
              pickChosen opts@((l0, _) : _) =
                case [l | (l, v) <- opts, varBool sol v] of
                  (l : _) -> Just l
                  [] -> Just l0
              zcTransposes =
                [ (nid, srcId, perm, dstLay)
                  | (nid, entries) <- IM.toList (pvZeroCopyTr vars),
                    (srcId, perm, zV) <- entries,
                    varValue sol zV > 0.5,
                    Just n <- [IM.lookup nid nodeMap],
                    let layOpts = IM.findWithDefault [] nid (pvLayout vars)
                        dstLay = maybe (rowMajorLayout (length (fgnDims n))) id (pickChosen layOpts)
                ]
              zcTrNodeIds = IS.fromList [nid | (nid, _, _, _) <- zcTransposes]
              chosenLayoutsList =
                [ (fgnDigest n, fgnDims n, lay)
                  | n <- IM.elems nodeMap,
                    let nid = fgnId n,
                    not (IS.member nid zcTrNodeIds),
                    let layOpts = IM.findWithDefault [] nid (pvLayout vars),
                    Just lay <- [pickChosen layOpts],
                    not (layoutIsRowMajor (length (fgnDims n)) lay) || isJust (fgnLayoutHint n)
                ]
              rootDPSList =
                [ (rId, outIdx, slices)
                  | (rId, (outIdx, slices, dpsV)) <- IM.toList (pvRootDPS vars),
                    varBool sol dpsV
                ]
              stHandoffsList =
                [ (srcId, dstId)
                  | ((srcId, dstId), hV) <- Map.toList (pvSTHandoff vars),
                    varValue sol hV > 0.5
                ]
              auEdges =
                [ (u, v)
                  | ((u, v), auV) <- Map.toList (pvAU vars),
                    varBool sol auV
                ]
           in Phase1Decoded
                { pdExec = \nid -> maybe False (varBool sol) (IM.lookup nid (pvExec vars)),
                  pdManifest = \nid -> maybe False (varBool sol) (IM.lookup nid (pvM vars)),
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
                  pdPi = \nid -> maybe 0.0 (varValue sol) (IM.lookup nid (pvPi vars)),
                  pdEvalMult = \nid -> maybe 0.0 (varValue sol) (IM.lookup nid (pvEval vars)),
                  pdChosenTree = chosenContractCtc,
                  pdChosenLayoutsList = chosenLayoutsList,
                  pdNumInlined = length [() | v <- Map.elems (pvR vars), varBool sol v],
                  pdNumFused =
                    length [() | v <- Map.elems (pvX vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvH vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvRL vars), varBool sol v]
                      + length auEdges,
                  pdObjective = max 0.0 (msObjective sol + pvObjOffset vars),
                  pdSolveTimeMs = msSolveTimeMs sol,
                  pdMipGap = msMipGap sol,
                  pdNumCols = msNumCols sol,
                  pdNumRows = msNumRows sol,
                  pdIsOptimal = msStatus sol == HighsOptimal
                }
      )
  sol <- decodePhase1Solution cfg cidBase fg decoded
  pure (sol, decoded)
