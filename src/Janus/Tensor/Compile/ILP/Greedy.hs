{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}

-- | Unified deterministic zero-solver greedy Phase-1 fusion planner driving
-- BOTH 'ILPTierGreedy' ('solvePhase1Greedy') and the guaranteed-feasible primal
-- warm-start hints inside "Janus.Tensor.Compile.ILP.Phase1MILP".
--
-- Maintains component-level @[compLo, compHi]@ rank intervals so every fused
-- pair (vertical, row-local, or horizontal) receives an identical rank
-- @pi_u == pi_v@ within every member's @[estPiOf, lstPiOf]@ bounds.
module Janus.Tensor.Compile.ILP.Greedy
  ( GreedyDecisions (..),
    computeGreedyDecisions,
    solvePhase1Greedy,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import Janus.Tensor.Compile.Algebra.GraphUtil (kahnTopoSort)
import Janus.Tensor.Compile.FusionAlgebra (AnchorCap (..), defaultRowLocalBudget)
import Janus.Tensor.Compile.ILP.Cost (ILPCostModel (..), evalSIxSafe)
import Janus.Tensor.Compile.ILP.EdgePrune
  ( EdgePruneResult (..),
    Phase1CostEnv (..),
    analyzeEdgePrune,
    buildPhase1CostEnv,
    isBatchableScalarRedNode,
    matchPurePermNDNode,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    fgExecPreds,
    fgOutEdges,
    isForcedManifestNode,
    isSingletonNodeKind,
    nodeAnchorCap,
  )
import Janus.Tensor.Compile.ILP.Reconstruct (decodePhase1Solution)
import Janus.Tensor.Compile.Layout (layoutIsRowMajor)
import Janus.Tensor.Index (SIx (..), SomeSIx (..))

data GreedyDecisions = GreedyDecisions
  { gdInlinedNodes :: !IS.IntSet,
    gdFusedEdges :: !(Set.Set (Int, Int)),
    gdFusedSrcs :: !IS.IntSet,
    gdRowLocalEdges :: !(Set.Set (Int, Int)),
    gdHorizEdges :: !(Set.Set (Int, Int)),
    gdPiMap :: !(IM.IntMap Double),
    gdEvalMultMap :: !(IM.IntMap Double),
    gdIsExec :: !(Int -> Bool),
    gdIsManifest :: !(Int -> Bool),
    gdObjective :: !Double
  }

-- | Build quotient component representative map from a set of merged pairs.
buildRepMap :: [FGNode] -> [(Int, Int)] -> (Int -> Int)
buildRepMap nodes pairs =
  let findR pm x = case IM.lookup x pm of
        Just px | px /= x -> findR pm px
        _ -> x
      unionN pm x y =
        let rx = findR pm x
            ry = findR pm y
         in if rx == ry
              then pm
              else if rx < ry then IM.insert ry rx pm else IM.insert rx ry pm
      pm0 = IM.fromList [(fgnId n, fgnId n) | n <- nodes]
      pmFin = foldl' (\m (u, v) -> unionN m u v) pm0 pairs
   in findR pmFin

-- | Compute exact quotient topological ranks for merged components, returning
-- @Nothing@ if any component's required rank exceeds its tightest member upper
-- bound @min_{n in comp} lstPiOf n@ or if a cycle exists.
computeQuotientRanks ::
  FusionGraph ->
  IS.IntSet ->
  (Int -> Int) ->
  (Int -> Int) ->
  (Int -> Int) ->
  Maybe (IM.IntMap Int)
computeQuotientRanks fg inlinedViews repOf estPiOf lstPiOf =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      effectfulIds = sort [fgnId n | n <- nodes, fgnIsEffectful n]
      effPrev = IM.fromList (zip (drop 1 effectfulIds) effectfulIds)
      compMembers =
        foldl'
          (\m n -> IM.insertWith (++) (repOf (fgnId n)) [fgnId n] m)
          IM.empty
          nodes
      qReps = IM.keys compMembers
      directExecPredReps r startNid =
        IS.map repOf $
          fgExecPreds
            fg
            (\u _ -> IS.member u inlinedViews)
            (\u -> repOf u /= r && maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup u nodeMap))
            startNid
      qPredsMap =
        IM.fromList
          [ ( r,
              IS.toList $
                IS.unions
                  ( [directExecPredReps r nid | nid <- mems]
                      <> [ IS.singleton (repOf p)
                           | nid <- mems,
                             Just p <- [IM.lookup nid effPrev],
                             repOf p /= r
                         ]
                  )
            )
            | (r, mems) <- IM.toList compMembers
          ]
      qOutAdj =
        foldl'
          (\m (r, ps) -> foldl' (\m1 p -> IM.insertWith (++) p [r] m1) m ps)
          (IM.fromList [(r, []) | r <- qReps])
          (IM.toList qPredsMap)
   in case kahnTopoSort id qReps qOutAdj of
        Left _ -> Nothing
        Right repOrder ->
          let step (Just acc) r =
                let mems = filter (\nid -> maybe False (\nd -> fgnKind nd /= NKInput) (IM.lookup nid nodeMap)) (IM.findWithDefault [] r compMembers)
                    preds = IM.findWithDefault [] r qPredsMap
                    compLo = foldl' (\accL nid -> max accL (estPiOf nid)) 0 mems
                    compHi = foldl' (\accH nid -> min accH (lstPiOf nid)) maxBound mems
                    rk = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) compLo preds
                 in if null mems || rk <= compHi
                      then Just (IM.insert r rk acc)
                      else Nothing
              step Nothing _ = Nothing
           in foldl' step (Just IM.empty) repOrder

-- | Compute guaranteed-feasible greedy vertical, row-local, inlining, and
-- optional horizontal fusion decisions, with uniform component ranks respecting
-- @[estPiOf, lstPiOf]@ on every fused member.
computeGreedyDecisions ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  EdgePruneResult ->
  ((Int, Int) -> Bool) ->
  ((Int, Int) -> Bool) ->
  ((Int, Int) -> Bool) ->
  (Int -> Int) ->
  (Int -> Int) ->
  GreedyDecisions
computeGreedyDecisions cfg fg pce epr allowedX allowedR allowedH estPiOf lstPiOf =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      rootIds = fgRootIds fg
      isForced = isForcedManifestNode rootIds

      -- 1. Pull-inline contiguous views and cheap single-consumer non-clusterable
      --    expressions honoring EdgePrune's epEffCanInline & allowedR.
      inlinedViews =
        IS.fromList
          [ fgnId n
            | n <- nodes,
              not (isForced n),
              fgnInlinable n,
              let outs = fgOutEdges fg (fgnId n),
              not (null outs),
              all (\e -> epEffCanInline epr e && allowedR (fgeSrc e, fgeDst e)) outs,
              fgnIsContigView n
                || ( case outs of
                       [e] ->
                         not (epEffCanCluster epr e)
                           && fgeMult e <= 1.05
                           && fgnAstSize n <= 48
                           && not (fgnHasExpensiveOp n)
                       _ -> False
                   )
          ]

      -- 2. Single-consumer vertical fusion bounded by p1MaxClusterSize AND
      --    overlapping [estPi, lstPi] intervals (Bug 4 fix!).
      maxSz = max 1 (p1MaxClusterSize cfg)
      initBounds = IM.fromList [(fgnId n, (estPiOf (fgnId n), lstPiOf (fgnId n))) | n <- nodes]
      (fusedEdges, _, _) =
        foldl'
          ( \(fSet, szMap, bndMap) n ->
              let u = fgnId n
               in if isForced n
                    || IS.member u inlinedViews
                    || nodeAnchorCap (p1TargetCUDA cfg) n /= AncNone
                    then (fSet, szMap, bndMap)
                    else case fgOutEdges fg u of
                      [e]
                        | epEffCanCluster epr e ->
                            let v = fgeDst e
                                dstOk = maybe False (not . isSingletonNodeKind . fgnKind) (IM.lookup v nodeMap)
                                szU = IM.findWithDefault 1 u szMap
                                szV = IM.findWithDefault 1 v szMap
                                (loU, hiU) = IM.findWithDefault (estPiOf u, lstPiOf u) u bndMap
                                (loV, hiV) = IM.findWithDefault (estPiOf v, lstPiOf v) v bndMap
                                mergedLo = max loU loV
                                mergedHi = min hiU hiV
                             in if dstOk
                                  && not (IS.member v inlinedViews)
                                  && allowedX (u, v)
                                  && szU + szV <= maxSz
                                  && mergedLo <= mergedHi
                                  then
                                    let fSet' = Set.insert (u, v) fSet
                                        repTmp = buildRepMap nodes (Set.toList fSet')
                                     in case computeQuotientRanks fg inlinedViews repTmp estPiOf lstPiOf of
                                          Just _ ->
                                            ( fSet',
                                              IM.insert v (szU + szV) szMap,
                                              IM.insert v (mergedLo, mergedHi) bndMap
                                            )
                                          Nothing -> (fSet, szMap, bndMap)
                                  else (fSet, szMap, bndMap)
                      _ -> (fSet, szMap, bndMap)
          )
          (Set.empty, IM.empty, initBounds)
          nodes
      fusedSrcs = IS.fromList [u | (u, _) <- Set.toList fusedEdges]

      -- 3. Linear single-consumer row-local chains gated on rank feasibility,
      --    row-local layout compatibility, cluster size, and the 32 KiB L1/smem budget.
      vertNodes = IS.fromList (concat [[u, v] | (u, v) <- Set.toList fusedEdges])
      align8 x = ((x + 7) `div` 8) * 8
      rowBytesOf :: Int -> Int
      rowBytesOf nid = case IM.lookup nid nodeMap of
        Just nd -> case fgnShape nd of
          SomeSIx (SIxProd _ iSh) -> align8 (evalSIxSafe (icDefaultDynExtent (p1CostModel cfg)) (fgDimEnv fg) iSh * fgnElemBytes nd)
          _ -> 0
        Nothing -> 0
      rowMajorHintOk nid = case IM.lookup nid nodeMap of
        Just nd -> maybe True (layoutIsRowMajor (length (fgnDims nd))) (fgnLayoutHint nd)
        Nothing -> False
      rowLocalEdges =
        let step (acc, usedDst, rlBytesMap, rlSzMap) e =
              let u = fgeSrc e
                  v = fgeDst e
                  rbU = rowBytesOf u
                  chainBytes = IM.findWithDefault 0 u rlBytesMap + rbU
                  chainSz = IM.findWithDefault 1 u rlSzMap + 1
               in if epIsRowLocalCand epr e
                    && not (IS.member u rootIds)
                    && not (IS.member u inlinedViews)
                    && not (IS.member v inlinedViews)
                    && not (IS.member u vertNodes)
                    && not (IS.member v vertNodes)
                    && not (IS.member v usedDst)
                    && rowMajorHintOk u
                    && rowMajorHintOk v
                    && chainBytes <= defaultRowLocalBudget
                    && chainSz <= maxSz
                    && length (fgOutEdges fg u) == 1
                    && max (estPiOf u) (estPiOf v) <= min (lstPiOf u) (lstPiOf v)
                    then
                      let acc' = Set.insert (u, v) acc
                          repTmp = buildRepMap nodes (Set.toList fusedEdges <> Set.toList acc')
                       in case computeQuotientRanks fg inlinedViews repTmp estPiOf lstPiOf of
                            Just _ ->
                              ( acc',
                                IS.insert v usedDst,
                                IM.insert v chainBytes rlBytesMap,
                                IM.insert v chainSz rlSzMap
                              )
                            Nothing -> (acc, usedDst, rlBytesMap, rlSzMap)
                    else (acc, usedDst, rlBytesMap, rlSzMap)
            (rlRes, _, _, _) = foldl' step (Set.empty, IS.empty, IM.empty, IM.empty) edges
         in rlRes
      rlBlockedNodes = IS.fromList (concat [[u, v] | (u, v) <- Set.toList rowLocalEdges])

      -- 4. Optional equal-rank shared-input horizontal fusion honoring
      --    overlapping [compLo, compHi] intervals.
      baseMerged = Set.toList fusedEdges <> Set.toList rowLocalEdges
      baseRepOf = buildRepMap nodes baseMerged
      baseRanks = maybe IM.empty id (computeQuotientRanks fg inlinedViews baseRepOf estPiOf lstPiOf)
      horizEdges =
        if not (p1EnableHorizontal cfg)
          then Set.empty
          else
            computeGreedyHorizPairs
              cfg
              fg
              inlinedViews
              baseRepOf
              baseRanks
              estPiOf
              lstPiOf
              (\k@(u, v) -> allowedH k && not (IS.member u rlBlockedNodes) && not (IS.member v rlBlockedNodes))

      -- 5. Final verified quotient ranks: EVERY member of a fused component
      --    gets the EXACT same component rank within [estPiOf, lstPiOf]!
      allMergedPairs = baseMerged <> Set.toList horizEdges
      (finalHoriz, repOf, repRanks) =
        let rep1 = buildRepMap nodes allMergedPairs
         in case computeQuotientRanks fg inlinedViews rep1 estPiOf lstPiOf of
              Just rks -> (horizEdges, rep1, rks)
              Nothing -> (Set.empty, baseRepOf, baseRanks)

      piMap =
        IM.fromList
          [ ( fgnId n,
              fromIntegral (IM.findWithDefault (estPiOf (fgnId n)) (repOf (fgnId n)) repRanks) :: Double
            )
            | n <- nodes,
              fgnKind n /= NKInput
          ]

      -- 6. Real reverse-topological evaluation multiplicities
      isExec nid =
        case IM.lookup nid nodeMap of
          Just n -> fgnKind n /= NKInput && not (IS.member nid inlinedViews)
          Nothing -> False
      isMan nid =
        case IM.lookup nid nodeMap of
          Just n -> isForced n || (not (IS.member nid fusedSrcs) && not (IS.member nid inlinedViews))
          Nothing -> False
      evalMultMap =
        let step acc nid =
              case IM.lookup nid nodeMap of
                Nothing -> acc
                Just n
                  | fgnKind n == NKInput -> IM.insert nid 0.0 acc
                  | otherwise ->
                      let baseE = if isExec nid then 1.0 else 0.0
                          inlE =
                            sum
                              [ pceRelEdgeMult pce e * IM.findWithDefault 1.0 (fgeDst e) acc
                                | e <- fgOutEdges fg nid,
                                  IS.member nid inlinedViews
                              ]
                       in IM.insert nid (baseE + inlE) acc
         in foldl' step IM.empty (reverse (map fgnId nodes))

      -- 7. Exact Phase-1 Roofline objective evaluation for greedy decisions
      compObj =
        sum
          [ IM.findWithDefault 0.0 (fgnId n) evalMultMap * pceCompCostTotal pce n
            | n <- nodes,
              fgnKind n /= NKInput
          ]
      inlineUnitObj =
        sum
          [ case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
              (Just srcN, Just dstN)
                | IS.member (fgeSrc e) inlinedViews ->
                    pceRelEdgeMult pce e
                      * IM.findWithDefault 1.0 (fgeDst e) evalMultMap
                      * pceInlineEdgeUnitCost pce srcN dstN e
              _ -> 0.0
            | e <- edges
          ]
      writeObj =
        sum
          [ if IS.member (fgnId n) rootIds
              then pceRootWriteCostOf pce n
              else if isMan (fgnId n) then pceWriteCostOf pce n else 0.0
            | n <- nodes,
              fgnKind n /= NKInput
          ]
      execReps =
        IM.fromListWith
          (\a b -> if fgnId a < fgnId b then a else b)
          [(repOf (fgnId n), n) | n <- nodes, isExec (fgnId n)]
      launchObj = sum [pceLaunchCostOf pce n | n <- IM.elems execReps]
      readPairs =
        Map.fromListWith
          max
          [ ((fgeSrc e, repOf (fgeDst e)), pceReadCostOf pce srcN dstN (fgeMult e))
            | e <- edges,
              let u = fgeSrc e
                  v = fgeDst e,
              isExec v,
              not (IS.member u inlinedViews),
              repOf u /= repOf v,
              Just srcN <- [IM.lookup u nodeMap],
              Just dstN <- [IM.lookup v nodeMap]
          ]
      totalObj = max 0.0 (compObj + inlineUnitObj + writeObj + launchObj + sum (Map.elems readPairs))
   in GreedyDecisions
        { gdInlinedNodes = inlinedViews,
          gdFusedEdges = fusedEdges,
          gdFusedSrcs = fusedSrcs,
          gdRowLocalEdges = rowLocalEdges,
          gdHorizEdges = finalHoriz,
          gdPiMap = piMap,
          gdEvalMultMap = evalMultMap,
          gdIsExec = isExec,
          gdIsManifest = isMan,
          gdObjective = totalObj
        }

-- | Equal-rank shared-input horizontal fusion reusing precomputed component
-- representatives and quotient ranks.
computeGreedyHorizPairs ::
  ILPPhase1Config ->
  FusionGraph ->
  IS.IntSet ->
  (Int -> Int) ->
  IM.IntMap Int ->
  (Int -> Int) ->
  (Int -> Int) ->
  ((Int, Int) -> Bool) ->
  Set.Set (Int, Int)
computeGreedyHorizPairs cfg fg inlinedSet repOf repRanks estPiOf lstPiOf allowedPair =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      maxSz = max 1 (p1MaxClusterSize cfg)
      maxHorizOuts = 4 :: Int
      maxRedBatch = min maxSz (if p1TargetCUDA cfg then 8 else 4)
      compMembers =
        foldl'
          ( \m n ->
              let nid = fgnId n
               in if fgnKind n == NKInput || IS.member nid inlinedSet
                    then m
                    else IM.insertWith (++) (repOf nid) [nid] m
          )
          IM.empty
          nodes
      compInputs =
        foldl'
          ( \m e ->
              let u = fgeSrc e
                  v = fgeDst e
                  ru = repOf u
                  rv = repOf v
               in case IM.lookup u nodeMap of
                    Just nu
                      | ru /= rv && fgnNumElems nu >= 2 && not (IS.member v inlinedSet) ->
                          IM.insertWith IS.union rv (IS.singleton u) m
                    _ -> m
          )
          IM.empty
          edges
      isHorizEligible r mems =
        not (null mems)
          && IM.member r repRanks
          && ( all
                 ( \nid ->
                     case IM.lookup nid nodeMap of
                       Just n ->
                         fgnKind n == NKFor
                           && nodeAnchorCap (p1TargetCUDA cfg) n == AncNone
                           && not (fgnHasReduce n)
                           && not (fgnHasST n)
                           && isNothing (matchPurePermNDNode n)
                       Nothing -> False
                 )
                 mems
                 || (length mems == 1 && all (\nid -> maybe False (isBatchableScalarRedNode 32) (IM.lookup nid nodeMap)) mems)
             )
      buckets =
        foldl'
          ( \m (r, mems) ->
              if isHorizEligible r mems
                then case IM.lookup r nodeMap of
                  Just rn ->
                    let dom = fgnDomain rn
                        sk = fgnScalarKind rn
                        rk = IM.findWithDefault 0 r repRanks
                        isVar = any (\nid -> maybe False fgnIsLoopVariant (IM.lookup nid nodeMap)) mems
                        mRedDim = if fgnHasReduce rn then fgnReduceDim rn else Nothing
                        lo = foldl' (\acc nid -> max acc (estPiOf nid)) 0 mems
                        hi = foldl' (\acc nid -> min acc (lstPiOf nid)) maxBound mems
                     in Map.insertWith (++) (dom, sk, rk, isVar, mRedDim) [(r, sort mems, IM.findWithDefault IS.empty r compInputs, lo, hi)] m
                  Nothing -> m
                else m
          )
          Map.empty
          (IM.toList compMembers)
      mergeBucket ((_, _, _, _, mRedDim), comps) =
        let sorted = sortOn (\(r, _, _, _, _) -> r) comps
            isRedBucket = case mRedDim of Just _ -> True; Nothing -> False
            effMaxSz = if isRedBucket then maxRedBatch else maxSz
            effMaxOuts = if isRedBucket then maxRedBatch else maxHorizOuts
            addComp groups (_, mems, ins, loM, hiM) =
              let szM = length mems
                  fits (gMems, gIns, gOuts, gLo, gHi) =
                    length gMems + szM <= effMaxSz
                      && gOuts + 1 <= effMaxOuts
                      && max gLo loM <= min gHi hiM
                      && (isRedBucket || not (IS.null (IS.intersection gIns ins)))
                      && all (\a -> all (\b -> allowedPair (if a < b then (a, b) else (b, a))) mems) gMems
                  go [] = ([(mems, ins, 1, loM, hiM)], False)
                  go (g@(gMems, gIns, gOuts, gLo, gHi) : rest)
                    | fits g = ((sort (gMems <> mems), IS.union gIns ins, gOuts + 1, max gLo loM, min gHi hiM) : rest, True)
                    | otherwise =
                        let (rest', placed) = go rest
                         in (g : rest', placed)
               in fst (go groups)
            finalGroups = foldl' addComp [] sorted
         in Set.fromList
              [ (a, b)
                | (gMems, _, _, _, _) <- finalGroups,
                  a <- gMems,
                  b <- gMems,
                  a < b,
                  repOf a /= repOf b
              ]
   in Set.unions (map mergeBucket (Map.toList buckets))

solvePhase1Greedy ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Greedy cfg fg =
  let nNodes = IM.size (fgNodes fg)
      edges = fgEdges fg
      pce = buildPhase1CostEnv cfg fg
      epr = analyzeEdgePrune cfg fg pce (max 1 nNodes)
      gd =
        computeGreedyDecisions
          cfg
          fg
          pce
          epr
          (const True)
          (const True)
          (const True)
          (const 0)
          (const (max 1 nNodes))
      inlinedViews = gdInlinedNodes gd
      fusedEdges = gdFusedEdges gd
      rowLocalEdges = gdRowLocalEdges gd
      horizEdges = gdHorizEdges gd
      isExec = gdIsExec gd
      decoded =
        Phase1Decoded
          { pdExec = isExec,
            pdManifest = gdIsManifest gd,
            pdInlined = \u _ -> IS.member u inlinedViews,
            pdClusterFused = \u v ->
              Set.member (u, v) fusedEdges
                || Set.member (v, u) fusedEdges
                || Set.member (u, v) horizEdges
                || Set.member (v, u) horizEdges,
            pdRowLocalFused = \u v ->
              Set.member (u, v) rowLocalEdges
                || Set.member (v, u) rowLocalEdges,
            pdAssocUnpackEdges = [],
            pdZeroCopyTransposes = [],
            pdRootDPS = [],
            pdSTHandoffs = [],
            pdPi = \nid -> IM.findWithDefault 0.0 nid (gdPiMap gd),
            pdEvalMult = \nid -> IM.findWithDefault (if isExec nid then 1.0 else 0.0) nid (gdEvalMultMap gd),
            pdChosenTree = \n -> case fgnContractTreeCands n of (c0 : _) -> Just c0; [] -> Nothing,
            pdChosenLayoutsList = [],
            pdNumInlined = length [() | e <- edges, IS.member (fgeSrc e) inlinedViews],
            pdNumFused = Set.size fusedEdges + Set.size horizEdges + Set.size rowLocalEdges,
            pdObjective = gdObjective gd,
            pdSolveTimeMs = 0.0,
            pdMipGap = 0.0,
            pdNumCols = 0,
            pdNumRows = 0,
            pdIsOptimal = False
          }
   in decodePhase1Solution cfg 0 fg decoded
