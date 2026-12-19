{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Unified deterministic zero-solver greedy Phase-1 fusion planner driving
-- BOTH 'ILPTierGreedy' ('solvePhase1Greedy') and the guaranteed-feasible primal
-- warm-start hints inside "Janus.Tensor.Compile.ILP.Phase1MILP".
--
-- Consumes the exact same 'EdgePruneResult' guardrails and 'Phase1CostEnv'
-- Roofline cost model as Phase-1 MILP, honors 'p1EnableHorizontal', computes
-- exact inlined evaluation multiplicities and objective values (enabling
-- @obj(ILP) <= obj(Greedy)@ verification), and computes horizontal-fusion-safe
-- quotient ranks for HiGHS warm-starting.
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
import Janus.Tensor.Compile.FusionAlgebra (AnchorCap (..))
import Janus.Tensor.Compile.ILP.EdgePrune
  ( EdgePruneResult (..),
    Phase1CostEnv (..),
    analyzeEdgePrune,
    buildPhase1CostEnv,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    fgInEdges,
    fgOutEdges,
    isForcedManifestNode,
    isSingletonNodeKind,
    nodeAnchorCap,
  )
import Janus.Tensor.Compile.ILP.Patterns (matchPurePermNDNode)
import Janus.Tensor.Compile.ILP.Reconstruct (decodePhase1Solution)

data GreedyDecisions = GreedyDecisions
  { gdInlinedNodes :: !IS.IntSet,
    gdFusedEdges :: !(Set.Set (Int, Int)),
    gdFusedSrcs :: !IS.IntSet,
    gdRowLocalEdges :: !(Set.Set (Int, Int)),
    gdHorizEdges :: !(Set.Set (Int, Int)),
    gdPiMap :: !(IM.IntMap Double),
    gdEvalMultMap :: !(IM.IntMap Double),
    gdObjective :: !Double
  }
  deriving stock (Eq, Show)

-- | Compute guaranteed-feasible greedy vertical, row-local, inlining, and
-- optional horizontal fusion decisions, along with consistent quotient
-- topological ranks (respecting vertical, row-local, horizontal, and effectful
-- edges) and exact Roofline objective evaluation.
computeGreedyDecisions ::
  ILPPhase1Config ->
  FusionGraph ->
  Phase1CostEnv ->
  EdgePruneResult ->
  ((Int, Int) -> Bool) -> -- ^ Allowed cluster edge filter (e.g. @(`Map.member` xMap)@)
  ((Int, Int) -> Bool) -> -- ^ Allowed inline edge filter (e.g. @(`Map.member` rMap)@)
  ((Int, Int) -> Bool) -> -- ^ Allowed horizontal pair filter (e.g. @(`Map.member` hMap)@)
  (Int -> Int) -> -- ^ Lower rank bound @estPiOf@
  (Int -> Int) -> -- ^ Upper rank bound @lstPiOf@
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

      -- 2. Single-consumer vertical fusion bounded by p1MaxClusterSize.
      maxSz = max 1 (p1MaxClusterSize cfg)
      (fusedEdges, _) =
        foldl'
          ( \(fSet, szMap) n ->
              let u = fgnId n
               in if isForced n
                    || IS.member u inlinedViews
                    || nodeAnchorCap (p1TargetCUDA cfg) n /= AncNone
                    then (fSet, szMap)
                    else case fgOutEdges fg u of
                      [e]
                        | epEffCanCluster epr e ->
                            let v = fgeDst e
                                dstOk = maybe False (not . isSingletonNodeKind . fgnKind) (IM.lookup v nodeMap)
                                szU = IM.findWithDefault 1 u szMap
                                szV = IM.findWithDefault 1 v szMap
                             in if dstOk
                                  && not (IS.member v inlinedViews)
                                  && allowedX (u, v)
                                  && szU + szV <= maxSz
                                  then (Set.insert (u, v) fSet, IM.insert v (szU + szV) szMap)
                                  else (fSet, szMap)
                      _ -> (fSet, szMap)
          )
          (Set.empty, IM.empty)
          nodes
      fusedSrcs = IS.fromList [u | (u, _) <- Set.toList fusedEdges]

      -- 3. Linear single-consumer row-local chains (honoring EdgePrune's epIsRowLocalCand).
      vertNodes = IS.fromList (concat [[u, v] | (u, v) <- Set.toList fusedEdges])
      rowLocalEdges =
        let step (acc, usedDst) e =
              let u = fgeSrc e
                  v = fgeDst e
               in if epIsRowLocalCand epr e
                    && not (IS.member u rootIds)
                    && not (IS.member u inlinedViews)
                    && not (IS.member v inlinedViews)
                    && not (IS.member u vertNodes)
                    && not (IS.member v vertNodes)
                    && not (IS.member v usedDst)
                    && length (fgOutEdges fg u) == 1
                    then (Set.insert (u, v) acc, IS.insert v usedDst)
                    else (acc, usedDst)
         in fst (foldl' step (Set.empty, IS.empty) edges)
      rlBlockedNodes = IS.fromList (concat [[u, v] | (u, v) <- Set.toList rowLocalEdges])

      -- 4. Optional equal-rank shared-input horizontal fusion (strictly honoring p1EnableHorizontal!).
      horizEdges =
        if not (p1EnableHorizontal cfg)
          then Set.empty
          else
            computeGreedyHorizPairs
              cfg
              fg
              inlinedViews
              fusedEdges
              (\k@(u, v) -> allowedH k && not (IS.member u rlBlockedNodes) && not (IS.member v rlBlockedNodes))

      -- 5. Consistent quotient topological ranks via union-find across vertical,
      --    row-local, AND horizontal fusions so HiGHS always accepts the warm-start!
      findRoot pm x =
        case IM.lookup x pm of
          Just px | px /= x -> findRoot pm px
          _ -> x
      unionNodes pm x y =
        let rx = findRoot pm x
            ry = findRoot pm y
         in if rx == ry
              then pm
              else if rx < ry then IM.insert ry rx pm else IM.insert rx ry pm
      pm0 = IM.fromList [(fgnId n, fgnId n) | n <- nodes]
      allMergedPairs = Set.toList fusedEdges <> Set.toList rowLocalEdges <> Set.toList horizEdges
      pmFinal = foldl' (\m (u, v) -> unionNodes m u v) pm0 allMergedPairs
      repOf = findRoot pmFinal

      effectfulIds = sort [fgnId n | n <- nodes, fgnIsEffectful n]
      effPrev = IM.fromList (zip (drop 1 effectfulIds) effectfulIds)

      -- Group nodes by merged component representative and compute exact
      -- quotient DAG ranks in Kahn topological order (handling arbitrary
      -- vertical + row-local + horizontal merges AND transitive inlined deps!).
      compMembers =
        foldl'
          (\m n -> IM.insertWith (++) (repOf (fgnId n)) [fgnId n] m)
          IM.empty
          nodes
      qReps = IM.keys compMembers
      directExecPredReps r startNid = go IS.empty [startNid]
        where
          go !acc [] = acc
          go !acc (cur : qs) =
            let (acc', more) =
                  foldl'
                    ( \(s, m) e ->
                        let u = fgeSrc e
                         in if IS.member u inlinedViews
                              then (s, u : m)
                              else
                                let sr = repOf u
                                 in if sr /= r && maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup u nodeMap)
                                      then (IS.insert sr s, m)
                                      else (s, m)
                    )
                    (acc, [])
                    (fgInEdges fg cur)
             in go acc' (more <> qs)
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
      repOrder =
        case kahnTopoSort id qReps qOutAdj of
          Right topo -> topo
          Left partial -> partial <> filter (`notElem` partial) (sort qReps)
      repRanks =
        let step acc r =
              let mems = IM.findWithDefault [] r compMembers
                  preds = IM.findWithDefault [] r qPredsMap
                  loMin = foldl' (\accL nid -> max accL (estPiOf nid)) 0 mems
                  rank1 = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) loMin preds
               in IM.insert r rank1 acc
         in foldl' step IM.empty repOrder
      piMap =
        IM.fromList
          [ ( fgnId n,
              let r = repOf (fgnId n)
                  rk = IM.findWithDefault 0 r repRanks
                  clamped = max (estPiOf (fgnId n)) (min (lstPiOf (fgnId n)) rk)
               in fromIntegral clamped :: Double
            )
            | n <- nodes,
              fgnKind n /= NKInput
          ]

      -- 6. Real reverse-topological evaluation multiplicities (including inlined nodes!)
      isExec nid =
        case IM.lookup nid nodeMap of
          Just n -> fgnKind n /= NKInput && not (IS.member nid inlinedViews)
          Nothing -> False
      isMan nid =
        case IM.lookup nid nodeMap of
          Just n -> isForced n || (not (IS.member nid fusedSrcs) && not (IS.member nid inlinedViews))
          Nothing -> False
      evalMultMap =
        let revIds = reverse (map fgnId nodes)
            step acc nid =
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
         in foldl' step IM.empty revIds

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
      -- One launch per distinct executed merged component
      execReps =
        IM.fromListWith
          (\a b -> if fgnId a < fgnId b then a else b)
          [ (repOf (fgnId n), n)
            | n <- nodes,
              isExec (fgnId n)
          ]
      launchObj = sum [pceLaunchCostOf pce n | n <- IM.elems execReps]
      -- Deduplicated manifest reads per (producer, consumer-component)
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
      readObj = sum (Map.elems readPairs)
      totalObj = max 0.0 (compObj + inlineUnitObj + writeObj + launchObj + readObj)
   in GreedyDecisions
        { gdInlinedNodes = inlinedViews,
          gdFusedEdges = fusedEdges,
          gdFusedSrcs = fusedSrcs,
          gdRowLocalEdges = rowLocalEdges,
          gdHorizEdges = horizEdges,
          gdPiMap = piMap,
          gdEvalMultMap = evalMultMap,
          gdObjective = totalObj
        }

-- | Equal-rank shared-input horizontal fusion for same-domain non-anchor
-- @NKFor@ components.
computeGreedyHorizPairs ::
  ILPPhase1Config ->
  FusionGraph ->
  IS.IntSet ->
  Set.Set (Int, Int) ->
  ((Int, Int) -> Bool) ->
  Set.Set (Int, Int)
computeGreedyHorizPairs cfg fg inlinedSet vertFusedEdges allowedPair =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      maxSz = max 1 (p1MaxClusterSize cfg)
      maxHorizOuts = 4 :: Int
      repOf u =
        case [v | e <- fgOutEdges fg u, let v = fgeDst e, Set.member (u, v) vertFusedEdges] of
          (v : _) -> repOf v
          [] -> u
      repRanks =
        let step acc n =
              let nid = fgnId n
                  r = repOf nid
                  preds =
                    [ repOf (fgeSrc e)
                      | e <- fgInEdges fg nid,
                        let sr = repOf (fgeSrc e),
                        sr /= r,
                        maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup (fgeSrc e) nodeMap)
                    ]
                  rank0 = IM.findWithDefault (0 :: Int) r acc
                  rank1 = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) rank0 preds
               in IM.insert r rank1 acc
         in foldl' step IM.empty nodes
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
          && all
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
          && IM.member r repRanks
      buckets =
        foldl'
          ( \m (r, mems) ->
              if isHorizEligible r mems
                then case IM.lookup r nodeMap of
                  Just rn ->
                    let dom = fgnDomain rn
                        eTag = fgnElemTag rn
                        rk = IM.findWithDefault 0 r repRanks
                        isVar = any (\nid -> maybe False fgnIsLoopVariant (IM.lookup nid nodeMap)) mems
                     in Map.insertWith (++) (dom, eTag, rk, isVar) [(r, sort mems, IM.findWithDefault IS.empty r compInputs)] m
                  Nothing -> m
                else m
          )
          Map.empty
          (IM.toList compMembers)
      mergeBucket comps =
        let sorted = sortOn (\(r, _, _) -> r) comps
            addComp groups (_, mems, ins) =
              let szM = length mems
                  fits (gMems, gIns, gOuts) =
                    length gMems + szM <= maxSz
                      && gOuts + 1 <= maxHorizOuts
                      && not (IS.null (IS.intersection gIns ins))
                      && all (\a -> all (\b -> allowedPair (if a < b then (a, b) else (b, a))) mems) gMems
                  go [] = ([(mems, ins, 1)], False)
                  go (g@(gMems, gIns, gOuts) : rest)
                    | fits g = ((sort (gMems <> mems), IS.union gIns ins, gOuts + 1) : rest, True)
                    | otherwise =
                        let (rest', placed) = go rest
                         in (g : rest', placed)
               in fst (go groups)
            finalGroups = foldl' addComp [] sorted
         in Set.fromList
              [ (a, b)
                | (gMems, _, _) <- finalGroups,
                  a <- gMems,
                  b <- gMems,
                  a < b
              ]
   in Set.unions (map mergeBucket (Map.elems buckets))

-- | Fast, deterministic, zero-solver greedy Phase-1 fusion decoder
-- ('ILPTierGreedy' & guaranteed-feasible fallback).
solvePhase1Greedy ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Greedy cfg fg =
  let nodeMap = fgNodes fg
      nNodes = IM.size nodeMap
      edges = fgEdges fg
      rootIds = fgRootIds fg
      isForced = isForcedManifestNode rootIds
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
      fusedSrcs = gdFusedSrcs gd
      rowLocalEdges = gdRowLocalEdges gd
      horizEdges = gdHorizEdges gd
      isExec nid =
        case IM.lookup nid nodeMap of
          Just n -> fgnKind n /= NKInput && not (IS.member nid inlinedViews)
          Nothing -> False
      isMan nid =
        case IM.lookup nid nodeMap of
          Just n ->
            isForced n
              || (not (IS.member nid fusedSrcs) && not (IS.member nid inlinedViews))
          Nothing -> False
      numInl = length [() | e <- edges, IS.member (fgeSrc e) inlinedViews]
      numFused = Set.size fusedEdges + Set.size horizEdges + Set.size rowLocalEdges
      decoded =
        Phase1Decoded
          { pdExec = isExec,
            pdManifest = isMan,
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
            pdNumInlined = numInl,
            pdNumFused = numFused,
            pdObjective = gdObjective gd,
            pdSolveTimeMs = 0.0,
            pdMipGap = 0.0,
            pdNumCols = 0,
            pdNumRows = 0,
            pdIsOptimal = False
          }
   in decodePhase1Solution cfg 0 fg decoded
