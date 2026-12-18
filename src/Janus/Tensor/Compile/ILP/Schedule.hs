{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Phase-2 Minimum-Peak-Memory Cluster Scheduling and 64-byte-aligned
-- linear-scan scratchpad packing.
--
-- Combines a 2-stage structural decomposition pre-pass with a cumulative
-- time-indexed HiGHS MILP (rank-2 phantom-branded via 'withSolvedMILP'):
--
-- 1. **Exact decomposition** (zero optimality loss, arbitrary @K@):
--      * Weakly connected components (including root-removed and
--        shared-source-removed independent branches), solved independently and
--        ordered by decreasing @(peak - outputBytes)@ (Sethi–Ullman / Liu 1987).
--      * Uncrossed sequential cut-vertex (checkpoint/layer) splitting so deep
--        multi-layer DAGs decompose into small independent per-layer MILPs.
-- 2. **Macro-node quotient contraction** (for irreducible components):
--      * Valley-preserving maximal chain contraction (splitting at strict
--        local-minimum bottlenecks; relaxed only above @p2ExactThreshold@).
--      * Identical-predecessor sibling fan-in contraction, collapsing nested
--        wide trees in @O(K log K)@.
-- 3. **Cumulative time-indexed HiGHS MILP** on the compact macro-node DAG
--    (@M <= 40@; alternating sliding-window MILP for @M > 40@), guarded by
--    @min(milp, greedy, topo)@ so a work-cap cutoff can never regress below
--    the deterministic greedy/topological baseline.
module Janus.Tensor.Compile.ILP.Schedule
  ( Phase2Config (..),
    defaultPhase2Config,
    fastPhase2Config,
    aggressivePhase2Config,
    scheduleClustersAndPack,
    scheduleClustersAndPackWithConfig,
    scheduleClustersWavefrontAndPackWithConfig,
    packClusterOrderFullWithConfig,
    packClusterOrderWavefrontWithConfig,
    packIntervalsWith,
    evalTheoreticalLivePeakBytes,
    evalByteReuseDistance,
  )
where

import Control.Monad (forM_, when)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (minimumBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU
import Janus.CBits.HiGHS (HighsSense (..))
import Janus.Tensor.Compile.Algebra.OrderIdeal
  ( NodePeakBounds (..),
    OIBuf (..),
    OrderIdealResult (..),
    computeNodePeakBounds,
    solveOrderIdealMinPeak,
  )
import Janus.Tensor.Compile.Cluster
  ( FusedCluster,
    assignClusterWaves,
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterManifestOutputs,
    clusterRawDeps,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( MILPBuilder,
    MILPSolution,
    SolverConfig (..),
    VarId,
    addBinaryVar,
    addContVar,
    addRowEq,
    addRowGe,
    addRowLe,
    setVarHint,
    varBool,
    varValue,
    withSolvedMILP,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    SchedGraph (..),
    align64,
    buildSchedGraph,
    greedyMinPeakOrder,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    emptyDigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.IR (Digest)

-- | Tuning knobs for Phase-2 peak-memory scheduling and 2D strip packing.
data Phase2Config = Phase2Config
  { -- | Maximum irreducible macro-node count solved exactly without lossy contraction.
    p2ExactThreshold :: !Int,
    -- | Number of alternating forward/backward sweeps for Pass D sliding-window MILP.
    p2WindowSweeps :: !Int,
    -- | Add tiny byte-weighted L2/L3 reuse-distance tie-breaker preserving exact min peak.
    p2EnableReuseTieBreak :: !Bool,
    -- | Enable exact 2D offset strip-packing MILP when heuristic fragmentation exceeds ratio.
    p2EnableStripPackMilp :: !Bool,
    -- | Trigger 2D strip-packing MILP when @heuristicPeak > ratio * theoreticalLivePeak@.
    p2StripPackFragRatio :: !Double,
    -- | Maximum number of intervals for 2D strip-packing MILP.
    p2StripPackMaxIntervals :: !Int,
    -- | Deterministic maximum number of Birkhoff order-ideal states explored by
    -- exact bottleneck A* search before falling back to the lifted MILP.
    p2OrderIdealMaxStates :: !Int
  }
  deriving stock (Eq, Ord, Show)

defaultPhase2Config :: Phase2Config
defaultPhase2Config =
  Phase2Config
    { p2ExactThreshold = 24,
      p2WindowSweeps = 2,
      p2EnableReuseTieBreak = True,
      p2EnableStripPackMilp = True,
      p2StripPackFragRatio = 1.05,
      p2StripPackMaxIntervals = 24,
      p2OrderIdealMaxStates = 32768
    }

fastPhase2Config :: Phase2Config
fastPhase2Config =
  Phase2Config
    { p2ExactThreshold = 14,
      p2WindowSweeps = 1,
      p2EnableReuseTieBreak = True,
      p2EnableStripPackMilp = False,
      p2StripPackFragRatio = 1.10,
      p2StripPackMaxIntervals = 16,
      p2OrderIdealMaxStates = 4096
    }

aggressivePhase2Config :: Phase2Config
aggressivePhase2Config =
  Phase2Config
    { p2ExactThreshold = 32,
      p2WindowSweeps = 3,
      p2EnableReuseTieBreak = True,
      p2EnableStripPackMilp = True,
      p2StripPackFragRatio = 1.02,
      p2StripPackMaxIntervals = 32,
      p2OrderIdealMaxStates = 65536
    }

-- | Branded variable-handle container for the 2D strip-packing MILP.
newtype StripPackHandles s = StripPackHandles (IM.IntMap (VarId s))

-- | Branded variable-handle container for the cumulative time-indexed
-- macro-node ordering MILP.
newtype MacroOrderHandles s = MacroOrderHandles (Map.Map (Int, Int) (VarId s))

-- | Compute physical element count of a manifest buffer, canonicalizing the
-- digest through 'DigestAliases' before indexing @layouts@/@layoutDims@ (with
-- fallback to the raw digest if uncanonicalized).
physElemsOf ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int
physElemsOf aliases layouts layoutDims rawDig nEl =
  let cd = resolveDigestKey aliases rawDig
   in case (Map.lookup cd layouts, Map.lookup cd layoutDims) of
        (Just lay, Just ds) -> layoutPhysicalSize ds lay
        _ -> case (Map.lookup rawDig layouts, Map.lookup rawDig layoutDims) of
          (Just lay, Just ds) -> layoutPhysicalSize ds lay
          _ -> nEl

-- | Compute physical byte size (64-byte aligned) of a manifest buffer,
-- respecting 'DigestAliases' and any chosen non-default 'TensorLayout'.
physBufBytes ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int ->
  Int
physBufBytes aliases layouts layoutDims rawDig nEl eB =
  align64 (physElemsOf aliases layouts layoutDims rawDig nEl * eB)

packClusterOrderMultiWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (Map.Map Digest BufferSlot, Int)
packClusterOrderMultiWithLayouts layouts layoutDims outputDigs aliases ordered =
  let (slotMap, _, totalScratch) =
        packClusterOrderFullWithConfig
          (defaultPhase2Config {p2EnableStripPackMilp = False})
          Nothing
          layouts
          layoutDims
          outputDigs
          aliases
          ordered
   in (slotMap, totalScratch)

-- | Configurable unified layout-aware interval packer combining a 4-heuristic
-- portfolio (first-fit, best-fit, largest-size-first, largest-area-first) with
-- an optional exact 2D offset strip-packing HiGHS MILP when fragmentation
-- exceeds @p2StripPackFragRatio@.
packClusterOrderFullWithConfig ::
  Phase2Config ->
  Maybe SolverConfig ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packClusterOrderFullWithConfig p2Cfg mSolverCfg layouts layoutDims outputDigs aliases ordered =
  packClusterOrderWithStepTime id p2Cfg mSolverCfg layouts layoutDims outputDigs aliases ordered

-- | Wavefront-indexed variant of 'packClusterOrderFullWithConfig' for
-- cooperative grid targets ('ExecGrid'). Assigns ASAP waves (minimum barrier
-- depth @L*@), refines slack-bearing clusters within @[asap_i, alap_i]@ to
-- minimize peak concurrent wave memory + extra-scratch without adding any
-- barrier, and packs wave-indexed buffer lifetimes plus **disjoint per-wave**
-- 'cpExtraOffsets' via the 4-heuristic + exact 2D strip-packing MILP portfolio.
packClusterOrderWavefrontWithConfig ::
  Phase2Config ->
  Maybe SolverConfig ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  ([FusedCluster], Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packClusterOrderWavefrontWithConfig p2Cfg mSolverCfg layouts layoutDims outputDigs aliases ordered0 =
  let waved0 = assignClusterWaves aliases ordered0
      n = length ordered0
      maxW = foldl' (\acc (w, _) -> max acc w) 0 waved0
      waveInit = IM.fromList (zip [0 :: Int ..] (map fst waved0))
      -- Refine slack-bearing waves inside [0 .. maxW] to minimize peak wave
      -- live memory + concurrent extraScratch while keeping barrier depth <= maxW.
      waveRefined =
        if n <= 2 || maxW == 0
          then waveInit
          else refineWavesMinPeak layouts layoutDims outputDigs aliases ordered0 maxW waveInit
      wavedFinal = [(IM.findWithDefault 0 i waveRefined, cl) | (i, cl) <- zip [0 :: Int ..] ordered0]
      -- Stable sort by wave index, preserving relative order within each wave
      wavedSorted = sortOn (\(idx, (w, _)) -> (w, idx)) (zip [0 :: Int ..] wavedFinal)
      orderedW = [cl | (_, (_, cl)) <- wavedSorted]
      waveArr = IM.fromList [(stepIdx, w) | (stepIdx, (_, (w, _))) <- zip [0 :: Int ..] wavedSorted]
      stepWave stepIdx = IM.findWithDefault stepIdx stepIdx waveArr
      (slotMap, extraMap, totalScratch) =
        packClusterOrderWithStepTime stepWave p2Cfg mSolverCfg layouts layoutDims outputDigs aliases orderedW
   in (orderedW, slotMap, extraMap, totalScratch)

-- | Coordinate-descent wave refinement within fixed makespan @[0 .. maxW]@
-- minimizing @(peakWaveBytes, totalWaveBytes)@ without ever increasing the
-- number of wavefront barriers.
refineWavesMinPeak ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  IM.IntMap Int ->
  IM.IntMap Int
refineWavesMinPeak layouts layoutDims outputDigs aliases ordered maxW wave0 =
  let n = length ordered
      indexed = zip [0 :: Int ..] ordered
      resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      dagEdges = buildClusterGroupEdges aliases (: []) ordered
      -- Include WAR edges so a reader is never moved past a subsequent writer of the same digest
      readsByIdx = IM.fromList [(i, Set.map resolveA (clusterRawDeps aliases cl)) | (i, cl) <- indexed]
      writesByIdx = IM.fromList [(i, Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]) | (i, cl) <- indexed]
      writersByDig =
        Map.fromListWith
          (<>)
          [ (d, [j])
            | (j, wSet) <- IM.toList writesByIdx,
              d <- Set.toList wSet
          ]
      warEdges =
        [ (i, j)
          | (i, rSet) <- IM.toList readsByIdx,
            d <- Set.toList rSet,
            j <- Map.findWithDefault [] d writersByDig,
            i < j
        ]
      allPairs = Set.toList (Set.fromList [(u, v) | (u, v) <- dagEdges <> warEdges, u /= v])
      -- Preserve exact pointwise-same-wave edges (inc = 0) vs hard edges (inc = 1)
      precEdges =
        [ (u, v, if (wave0 IM.! v) == (wave0 IM.! u) then 0 else 1)
          | (u, v) <- allPairs
        ]
      outPrec = foldl' (\m (u, v, inc) -> IM.insertWith (++) u [(v, inc)] m) IM.empty precEdges
      inPrec = foldl' (\m (u, v, inc) -> IM.insertWith (++) v [(u, inc)] m) IM.empty precEdges
      -- Per-cluster metadata for fast incremental wave memory evaluation
      exBytesArr = VU.fromList [align64 (clusterExtraScratchBytes cl) | (_, cl) <- indexed]
      bufMeta =
        Map.fromListWith
          (\(s1, ws1, rs1) (s2, ws2, rs2) -> (max s1 s2, ws1 <> ws2, rs1 <> rs2))
          ( [ (cd, (physBufBytes aliases layouts layoutDims d nEl eB, [i], []))
              | (i, cl) <- indexed,
                (d, nEl, eB) <- clusterManifestOutputs cl,
                let cd = resolveA d,
                not (Set.member cd outCanon)
            ]
              <> [ (cd, (0, [], [i]))
                   | (i, rSet) <- IM.toList readsByIdx,
                     cd <- Set.toList rSet,
                     not (Set.member cd outCanon)
                 ]
          )
      liveBufs = [(sz, ws, rs) | (sz, ws, rs) <- Map.elems bufMeta, sz > 0 && not (null ws)]
      -- Index only incident buffers per cluster (typically 2-4 instead of all liveBufs)
      clusterBufs :: IM.IntMap [(Int, [Int], [Int])]
      clusterBufs =
        foldl'
          ( \acc b@(_, ws, rs) ->
              let touched = IS.toList (IS.fromList (ws <> rs))
               in foldl' (\m k -> IM.insertWith (++) k [b] m) acc touched
          )
          IM.empty
          liveBufs
      nWaves = maxW + 1
      -- Initial per-wave load vector computed once in O(N + B + W) via difference array
      initLoads :: VU.Vector Int
      initLoads =
        let bufDiffs =
              concat
                [ let dW = minimum [wave0 IM.! k | k <- ws]
                      eW = maximum (dW : [wave0 IM.! k | k <- ws <> rs])
                   in (dW, sz) : [(eW + 1, negate sz) | eW + 1 < nWaves]
                  | (sz, ws, rs) <- liveBufs
                ]
            diffVec = VU.accum (+) (VU.replicate nWaves 0) bufDiffs
            bufLoads = VU.scanl1' (+) diffVec
            exUpdates = [(wave0 IM.! i, exBytesArr VU.! i) | i <- [0 .. n - 1], exBytesArr VU.! i /= 0]
         in VU.accum (+) bufLoads exUpdates

      -- Move cluster i to its optimal wave in [lo..hi], updating loads incrementally.
      -- Exact same (peakWaveBytes, totalWaveBytes) objective and tie-breaking as full recomputation!
      moveCluster :: (IM.IntMap Int, VU.Vector Int, Int) -> Int -> (IM.IntMap Int, VU.Vector Int, Int)
      moveCluster st@(wm, loads, !totLoad) i =
        let lo = foldl' (\acc (u, inc) -> max acc ((wm IM.! u) + inc)) 0 (IM.findWithDefault [] i inPrec)
            hi = foldl' (\acc (v, inc) -> min acc ((wm IM.! v) - inc)) maxW (IM.findWithDefault [] i outPrec)
         in if lo >= hi
              then st
              else
                let oldW = wm IM.! i
                    exI = exBytesArr VU.! i
                    incBufs = IM.findWithDefault [] i clusterBufs
                    -- Precompute old intervals and other-node bounds once for cluster i
                    bufInfos =
                      [ let dOld = minimum [wm IM.! k | k <- ws]
                            eOld = maximum (dOld : [wm IM.! k | k <- ws <> rs])
                            wsOther = [wm IM.! k | k <- ws, k /= i]
                            allOther = [wm IM.! k | k <- ws <> rs, k /= i]
                            inWs = i `elem` ws
                            mMinWs = case wsOther of [] -> Nothing; xs -> Just (minimum xs)
                            mMaxAll = case allOther of [] -> Nothing; xs -> Just (maximum xs)
                         in (sz, dOld, eOld, inWs, mMinWs, mMaxAll)
                        | (sz, ws, rs) <- incBufs
                      ]
                    -- Subtract cluster i's current contribution from loads & totLoad
                    subDiffs =
                      concat
                        [ (dOld, negate sz) : [(eOld + 1, sz) | eOld + 1 < nWaves]
                          | (sz, dOld, eOld, _, _, _) <- bufInfos
                        ]
                    subPrefix = VU.scanl1' (+) (VU.accum (+) (VU.replicate nWaves 0) subDiffs)
                    loadsWithout =
                      let l1 = VU.zipWith (+) loads subPrefix
                       in if exI == 0 then l1 else VU.accum (+) l1 [(oldW, negate exI)]
                    totWithout =
                      totLoad
                        - exI
                        - sum [sz * (eOld - dOld + 1) | (sz, dOld, eOld, _, _, _) <- bufInfos]
                    -- Evaluate candidate wave w in O(W * deg_i) with zero allocation
                    evalCand !w =
                      let newSpans =
                            [ let dNew = if inWs then maybe w (min w) mMinWs else maybe w id mMinWs
                                  eNew = max dNew (maybe w (max w) mMaxAll)
                               in (sz, dNew, eNew)
                              | (sz, _, _, inWs, mMinWs, mMaxAll) <- bufInfos
                            ]
                          !totW = totWithout + exI + sum [sz * (eN - dN + 1) | (sz, dN, eN) <- newSpans]
                          -- Compute peak across u = 0 .. maxW
                          goPeak !u !bestP
                            | u > maxW = bestP
                            | otherwise =
                                let !baseU = loadsWithout VU.! u
                                    !exU = if u == w then exI else 0
                                    !bU = addSpans u 0 newSpans
                                    !vU = baseU + exU + bU
                                 in goPeak (u + 1) (max bestP vU)
                          addSpans _ !acc [] = acc
                          addSpans !u !acc ((sz, dN, eN) : rest)
                            | u >= dN && u <= eN = addSpans u (acc + sz) rest
                            | otherwise = addSpans u acc rest
                          !peakW = goPeak 0 0
                       in ((peakW, totW), w, newSpans)
                    -- Find minimum by (peakW, totW) preserving leftmost tie-break
                    pickBest !w !best@(bestSc, _, _)
                      | w > hi = best
                      | otherwise =
                          let cur@(curSc, _, _) = evalCand w
                           in if curSc < bestSc
                                then pickBest (w + 1) cur
                                else pickBest (w + 1) best
                    ((_, bestTot), bestW, bestSpans) = pickBest (lo + 1) (evalCand lo)
                 in if bestW == oldW
                      then st
                      else
                        let addDiffs =
                              concat
                                [ (dN, sz) : [(eN + 1, negate sz) | eN + 1 < nWaves]
                                  | (sz, dN, eN) <- bestSpans
                                ]
                            addPrefix = VU.scanl1' (+) (VU.accum (+) (VU.replicate nWaves 0) addDiffs)
                            loadsNew =
                              let l1 = VU.zipWith (+) loadsWithout addPrefix
                               in if exI == 0 then l1 else VU.accum (+) l1 [(bestW, exI)]
                         in (IM.insert i bestW wm, loadsNew, bestTot)

      st0 = (wave0, initLoads, VU.sum initLoads)
      stRev = foldl' moveCluster st0 (reverse [0 .. n - 1])
      (wmFinal, _, _) = foldl' moveCluster stRev [0 .. n - 1]
   in wmFinal

packClusterOrderWithStepTime ::
  (Int -> Int) ->
  Phase2Config ->
  Maybe SolverConfig ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packClusterOrderWithStepTime stepTime p2Cfg mSolverCfg layouts layoutDims outputDigs aliases ordered =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      stepDeps =
        [ (idx, clusterDeps aliases cl)
          | (idx, cl) <- zip [0 :: Int ..] ordered
        ]
      lastUseMap =
        foldl'
          ( \acc (idx, deps) ->
              let t = stepTime idx
               in foldl' (\m dep -> Map.insertWith max dep t m) acc (Set.toList deps)
          )
          Map.empty
          stepDeps
      -- Group manifest outputs by canonical alias digest so in-place aliased
      -- buffers (e.g. NRunST -> NRunST handoff) share ONE merged liveness
      -- interval [minDef, maxLastUse] or 0 scratch when targeting direct outputs!
      canonBufMap =
        foldl'
          ( \acc (idx, cl) ->
              let t = stepTime idx
               in foldl'
                    ( \m (dig, nEl, eB) ->
                        let cd = resolveA dig
                            endT = max t (Map.findWithDefault t cd lastUseMap)
                            pEl = physElemsOf aliases layouts layoutDims dig nEl
                            sz = align64 (pEl * eB)
                         in if Set.member cd outCanon
                              then m
                              else
                                Map.insertWith
                                  (\(d1, e1, p1, eb1, s1) (d2, e2, p2, eb2, s2) -> (min d1 d2, max e1 e2, max p1 p2, max eb1 eb2, max s1 s2))
                                  cd
                                  (t, endT, pEl, eB, sz)
                                  m
                    )
                    acc
                    (clusterManifestOutputs cl)
          )
          Map.empty
          (zip [0 :: Int ..] ordered)
      bufIntervals =
        [ (dI, eI, Left (cd, pEl, eB), sz)
          | (cd, (dI, eI, pEl, eB, sz)) <- Map.toList canonBufMap
        ]
      extraIntervals =
        [ ( stepTime idx,
            stepTime idx,
            Right idx,
            align64 exB
          )
          | (idx, cl) <- zip [0 :: Int ..] ordered,
            let exB = clusterExtraScratchBytes cl,
            exB > 0
        ]
      rawIntervals = zip [0 :: Int ..] (bufIntervals <> extraIntervals)
      -- Theoretical zero-fragmentation lower bound over all intervals
      maxStep = foldl' (\acc (_, (_, e, _, _)) -> max acc e) (-1) rawIntervals
      theoPeak =
        if maxStep < 0
          then 0
          else
            foldl'
              max
              0
              [ sum [sz | (_, (d, e, _, sz)) <- rawIntervals, t >= d && t <= e]
                | t <- [0 .. maxStep]
              ]
      -- 4-heuristic offline/online 2D strip-packing portfolio
      ordDef = sortOn (\(_, (d, _, _, sz)) -> (d, Down sz)) rawIntervals
      ordSize = sortOn (\(_, (d, _, _, sz)) -> (Down sz, d)) rawIntervals
      ordArea = sortOn (\(_, (d, e, _, sz)) -> (Down (sz * (e - d + 1)), Down sz, d)) rawIntervals
      hCands =
        [ packIntervalsWith False ordDef,
          packIntervalsWith True ordDef,
          packIntervalsWith False ordSize,
          packIntervalsWith False ordArea
        ]
      (bestOffMap, bestPeak0) = minimumBy (comparing snd) hCands
      -- Optional exact 2D offset strip-packing MILP when heuristic fragmentation > threshold
      (finalOffMap, finalPeak) =
        case mSolverCfg of
          Just sCfg
            | p2EnableStripPackMilp p2Cfg,
              theoPeak > 0,
              length rawIntervals >= 3,
              length rawIntervals <= p2StripPackMaxIntervals p2Cfg,
              fromIntegral bestPeak0 > p2StripPackFragRatio p2Cfg * fromIntegral theoPeak ->
                case pack2DStripMilp sCfg theoPeak bestPeak0 bestOffMap rawIntervals of
                  Just (milpOffs, milpPeak) | milpPeak < bestPeak0 -> (milpOffs, milpPeak)
                  _ -> (bestOffMap, bestPeak0)
          _ -> (bestOffMap, bestPeak0)
      (slotMap, extraMap) =
        foldl'
          ( \(sl, ex) (iid, (_, _, tag, sz)) ->
              let off = IM.findWithDefault 0 iid finalOffMap
               in case tag of
                    Left (cd, nEl, eB) ->
                      (Map.insert cd (BufferSlot cd off sz nEl eB) sl, ex)
                    Right stepIdx ->
                      (sl, IM.insert stepIdx off ex)
          )
          (Map.empty, IM.empty)
          rawIntervals
   in (slotMap, extraMap, align64 finalPeak)

-- | General interval packer supporting arbitrary placement orderings (online or
-- offline) with either first-fit (@useBestFit = False@) or tightest-gap
-- best-fit (@useBestFit = True@). Checks overlap against ALL already-placed
-- intervals whose lifetime intersects @[defI, endI]@.
packIntervalsWith ::
  Bool ->
  [(Int, (Int, Int, tag, Int))] ->
  (IM.IntMap Int, Int)
packIntervalsWith useBestFit = go [] IM.empty 0
  where
    go _ offs peak [] = (offs, peak)
    go placed offs peak ((iid, (defI, endI, _, sz)) : rest) =
      let overlapping =
            sortOn
              (\(o, _, _, _) -> o)
              [ p
                | p@(_, _, d, e) <- placed,
                  d <= endI && defI <= e
              ]
          off =
            if useBestFit
              then bestFit overlapping sz
              else firstFit 0 overlapping sz
          peak' = max peak (off + sz)
       in go ((off, off + sz, defI, endI) : placed) (IM.insert iid off offs) peak' rest

    firstFit cand [] _ = align64 cand
    firstFit cand ((o, oEnd, _, _) : xs) need
      | align64 cand + need <= o = align64 cand
      | otherwise = firstFit (max cand oEnd) xs need

    bestFit ovs need =
      let scan cand [] mBest =
            case mBest of
              Just (_, bOff) -> bOff
              Nothing -> align64 cand
          scan cand ((o, oEnd, _, _) : xs) mBest =
            let c = align64 cand
                mBest' =
                  if c + need <= o
                    then
                      let gap = o - (c + need)
                       in case mBest of
                            Nothing -> Just (gap, c)
                            Just (bg, _) | gap < bg -> Just (gap, c)
                            _ -> mBest
                    else mBest
             in scan (max cand oEnd) xs mBest'
       in scan 0 ovs Nothing

-- | Exact 2D offset strip-packing HiGHS MILP in 64-byte cache-line units,
-- scoped via rank-2 phantom-branded 'withSolvedMILP'. Eliminates memory
-- fragmentation on lifetime-overlapping buffers, warm-started from the best
-- heuristic placement and verified for zero pairwise overlap.
pack2DStripMilp ::
  SolverConfig ->
  Int ->
  Int ->
  IM.IntMap Int ->
  [(Int, (Int, Int, Either (Digest, Int, Int) Int, Int))] ->
  Maybe (IM.IntMap Int, Int)
pack2DStripMilp solverCfg theoPeak bestPeak hintOffs rawIntervals =
  let n = length rawIntervals
      arr = IM.fromList rawIntervals
      unit = 64 :: Int
      bigM = fromIntegral (bestPeak `div` unit) :: Double
      loPeak = fromIntegral (theoPeak `div` unit) :: Double
      hiPeak = bigM
      sizeU i =
        let (_, _, _, sz) = arr IM.! i
         in fromIntegral (sz `div` unit) :: Double
      overlaps i j =
        let (di, ei, _, _) = arr IM.! i
            (dj, ej, _, _) = arr IM.! j
         in di <= ej && dj <= ei
      sameSpec i j =
        let (di, ei, _, szi) = arr IM.! i
            (dj, ej, _, szj) = arr IM.! j
         in di == dj && ei == ej && szi == szj
      ovPairs = [(i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], overlaps i j]
      -- Respect caller's scTimeLimitMs (0 = strictly deterministic) and bound
      -- work deterministically via node/iteration caps rather than wall-clock cutoffs.
      stripCfg =
        solverCfg
          { scTimeLimitMs = max 0 (scTimeLimitMs solverCfg),
            scMipRelGap = max (scMipRelGap solverCfg) 1.0e-3,
            scMaxMipNodes = Just (maybe 128 (min 128) (scMaxMipNodes solverCfg)),
            scMaxSimplexIters = Just (maybe 50000 (min 50000) (scMaxSimplexIters solverCfg))
          }
      buildStrip :: forall s. MILPBuilder s (StripPackHandles s)
      buildStrip = do
        pVar <- addContVar loPeak hiPeak 1.0
        offVars <- fmap IM.fromList $
          sequence
            [ do
                let s = sizeU i
                v <- addContVar 0.0 (max 0.0 (hiPeak - s)) 0.0
                let hOff = fromIntegral (IM.findWithDefault 0 i hintOffs `div` unit) :: Double
                setVarHint v hOff
                addRowGe [(pVar, 1.0), (v, -1.0)] s
                pure (i, v)
              | i <- [0 .. n - 1]
            ]
        forM_ ovPairs $ \(i, j) -> do
          let oi = offVars IM.! i
              oj = offVars IM.! j
              si = sizeU i
              sj = sizeU j
          if sameSpec i j
            then -- Symmetry break: i strictly below j
              addRowGe [(oj, 1.0), (oi, -1.0)] si
            else do
              y <- addBinaryVar 0.0
              let hi = IM.findWithDefault 0 i hintOffs
                  hj = IM.findWithDefault 0 j hintOffs
              setVarHint y (if hi < hj then 1.0 else 0.0)
              -- y = 1 => oj >= oi + si  <=>  oj - oi - M*y >= si - M
              addRowGe [(oj, 1.0), (oi, -1.0), (y, negate bigM)] (si - bigM)
              -- y = 0 => oi >= oj + sj  <=>  oi - oj + M*y >= sj
              addRowGe [(oi, 1.0), (oj, -1.0), (y, bigM)] sj
        pure (StripPackHandles offVars)
      decodeStrip :: forall s. StripPackHandles s -> MILPSolution s -> Maybe (IM.IntMap Int, Int)
      decodeStrip (StripPackHandles offVarsMap) sol =
        let offMap =
              IM.fromList
                [ (i, max 0 (round (varValue sol (offVarsMap IM.! i)) * unit))
                  | i <- [0 .. n - 1]
                ]
            noOverlapOk =
              all
                ( \(i, j) ->
                    let (_, _, _, szi) = arr IM.! i
                        (_, _, _, szj) = arr IM.! j
                        oi = offMap IM.! i
                        oj = offMap IM.! j
                     in oi + szi <= oj || oj + szj <= oi
                )
                ovPairs
            pk =
              foldl'
                max
                0
                [ let (_, _, _, sz) = arr IM.! i
                   in (offMap IM.! i) + sz
                  | i <- [0 .. n - 1]
                ]
         in if noOverlapOk && pk < bestPeak
              then Just (offMap, align64 pk)
              else Nothing
   in case withSolvedMILP HighsMinimize stripCfg buildStrip decodeStrip of
        Left _ -> Nothing
        Right mRes -> mRes

-- | Evaluate total byte-weighted buffer reuse distance
-- @sum_b size_b * (lastUse_b - def_b + 1)@ for a scheduled cluster order.
-- Smaller values keep produced buffers hotter in L1/L2/L3 cache.
evalByteReuseDistance ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int
evalByteReuseDistance layouts layoutDims outputDigs aliases ordered =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      stepDeps = [(idx, clusterDeps aliases cl) | (idx, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (idx, deps) -> foldl' (\m dep -> Map.insertWith max dep idx m) acc (Set.toList deps))
          Map.empty
          stepDeps
      canonBufMap =
        foldl'
          ( \acc (idx, cl) ->
              foldl'
                ( \m (dig, nEl, eB) ->
                    let cd = resolveA dig
                        endI = max idx (Map.findWithDefault idx cd lastUseMap)
                        sz = physBufBytes aliases layouts layoutDims dig nEl eB
                     in if Set.member cd outCanon
                          then m
                          else
                            Map.insertWith
                              (\(d1, e1, s1) (d2, e2, s2) -> (min d1 d2, max e1 e2, max s1 s2))
                              cd
                              (idx, endI, sz)
                              m
                )
                acc
                (clusterManifestOutputs cl)
          )
          Map.empty
          (zip [0 :: Int ..] ordered)
   in sum [sz * (endI - defI + 1) | (defI, endI, sz) <- Map.elems canonBufMap]

-- | Compute the theoretical lower-bound peak live scratchpad bytes across all
-- execution steps (zero fragmentation) for a scheduled cluster order.
evalTheoreticalLivePeakBytes ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int
evalTheoreticalLivePeakBytes layouts layoutDims outputDigs aliases ordered =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      stepDeps = [(idx, clusterDeps aliases cl) | (idx, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (idx, deps) -> foldl' (\m dep -> Map.insertWith max dep idx m) acc (Set.toList deps))
          Map.empty
          stepDeps
      canonMap =
        foldl'
          ( \acc (idx, cl) ->
              foldl'
                ( \m (dig, nEl, eB) ->
                    let cd = resolveA dig
                        endI = max idx (Map.findWithDefault idx cd lastUseMap)
                        sz = physBufBytes aliases layouts layoutDims dig nEl eB
                     in if Set.member cd outCanon
                          then m
                          else
                            Map.insertWith
                              (\(d1, e1, s1) (d2, e2, s2) -> (min d1 d2, max e1 e2, max s1 s2))
                              cd
                              (idx, endI, sz)
                              m
                )
                acc
                (clusterManifestOutputs cl)
          )
          Map.empty
          (zip [0 :: Int ..] ordered)
      intervals = Map.elems canonMap
   in foldl'
        max
        0
        [ sum [sz | (dI, lI, sz) <- intervals, t >= dI && t <= lI] + clusterExtraScratchBytes cl
          | (t, cl) <- zip [0 :: Int ..] ordered
        ]

-- | Single-root convenience wrapper around 'scheduleClustersAndPackWithConfig'.
scheduleClustersAndPack ::
  Bool -> -- ^ Enable Phase-2 peak-memory MILP scheduling?
  SolverConfig ->
  Digest -> -- ^ Root output digest (written directly to caller buffer)
  DigestAliases -> -- ^ Zero-copy alias table
  [FusedCluster] ->
  ([FusedCluster], Map.Map Digest BufferSlot, Int)
scheduleClustersAndPack enableMilp solverCfg rootDig aliases clusters0 =
  let (ordered, slotMap, _, totalScratch) =
        scheduleClustersAndPackWithConfig
          defaultPhase2Config
          Map.empty
          Map.empty
          enableMilp
          solverCfg
          (Set.singleton (resolveDigestKey aliases rootDig))
          aliases
          clusters0
   in (ordered, slotMap, totalScratch)

-- | Full Phase-2 scheduler and 2D strip packer parameterized by 'Phase2Config'.
scheduleClustersAndPackWithConfig ::
  Phase2Config ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Bool ->
  SolverConfig ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  ([FusedCluster], Map.Map Digest BufferSlot, IM.IntMap Int, Int)
scheduleClustersAndPackWithConfig p2Cfg layouts layoutDims enableMilp solverCfg outputDigs aliases clusters0 =
  let ordered =
        if enableMilp && length clusters0 > 2
          then orderClustersMinPeakWithConfig p2Cfg layouts layoutDims solverCfg outputDigs aliases clusters0
          else topoSortDeterministic aliases clusters0
      (slotMap, extraMap, totalScratch) =
        packClusterOrderFullWithConfig
          p2Cfg
          (if enableMilp then Just solverCfg else Nothing)
          layouts
          layoutDims
          outputDigs
          aliases
          ordered
   in (ordered, slotMap, extraMap, totalScratch)

-- | Wavefront-aware Phase-2 scheduler and 2D strip packer for cooperative grid
-- targets ('ExecGrid'). Assigns ASAP waves, packs wave-indexed buffer lifetimes
-- and **disjoint per-wave** 'cpExtraOffsets' via the 4-heuristic + exact 2D
-- strip-packing MILP portfolio.
scheduleClustersWavefrontAndPackWithConfig ::
  Phase2Config ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Bool ->
  SolverConfig ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  ([FusedCluster], Map.Map Digest BufferSlot, IM.IntMap Int, Int)
scheduleClustersWavefrontAndPackWithConfig p2Cfg layouts layoutDims enableMilp solverCfg outputDigs aliases clusters0 =
  let ordered =
        if enableMilp && length clusters0 > 2
          then orderClustersMinPeakWithConfig p2Cfg layouts layoutDims solverCfg outputDigs aliases clusters0
          else topoSortDeterministic aliases clusters0
   in packClusterOrderWavefrontWithConfig
        p2Cfg
        (if enableMilp then Just solverCfg else Nothing)
        layouts
        layoutDims
        outputDigs
        aliases
        ordered

--------------------------------------------------------------------------------
-- Shared Cluster / Macro Dependency Graph Construction (via SchedGraph)
--------------------------------------------------------------------------------

-- | Build directed dependency edges @(srcIdx, dstIdx)@ over any sequence of
-- cluster groups (singletons for 'FusedCluster', lists for 'SchedNode'),
-- preserving raw dependencies, canonical dependencies, and WAW ordering along
-- in-place aliased chains (e.g. @solveLower -> solveUpper@).
buildClusterGroupEdges ::
  DigestAliases ->
  (a -> [FusedCluster]) ->
  [a] ->
  [(Int, Int)]
buildClusterGroupEdges aliases getClusters items =
  let indexed = zip [0 :: Int ..] items
      resolveA = resolveDigestKey aliases
      rawProdMap =
        Map.fromList
          [ (d, idx)
            | (idx, item) <- indexed,
              cl <- getClusters item,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      canonProdMap =
        Map.fromList
          [ (resolveA d, idx)
            | (idx, item) <- indexed,
              cl <- getClusters item,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      depsOf item = Set.unions (map (clusterDeps aliases) (getClusters item))
      rawDepsOf item = Set.unions (map (clusterRawDeps emptyDigestAliases) (getClusters item))
      rawDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, item) <- indexed,
            rawDep <- Set.toList (rawDepsOf item),
            Just srcIdx <- [Map.lookup rawDep rawProdMap],
            srcIdx < dstIdx
        ]
      canonDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, item) <- indexed,
            depDig <- Set.toList (depsOf item),
            Just srcIdx <- [Map.lookup depDig canonProdMap],
            srcIdx /= dstIdx
        ]
      wawEdges =
        concat
          [ zip idxs (drop 1 idxs)
            | idxs <-
                Map.elems $
                  Map.fromListWith
                    (\new old -> old <> new)
                    [ (resolveA d, [idx])
                      | (idx, item) <- indexed,
                        cl <- getClusters item,
                        (d, _, _) <- clusterManifestOutputs cl
                    ],
              length idxs >= 2
          ]
   in Set.toList (Set.fromList [(u, v) | (u, v) <- rawDepEdges <> canonDepEdges <> wawEdges, u /= v])

-- | Build a polymorphic 'SchedGraph' over individual 'FusedCluster's with
-- canonicalized output-buffer byte weights and per-cluster extra scratch.
buildClusterSchedGraph ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  SchedGraph FusedCluster
buildClusterSchedGraph bufSz outputDigs aliases clusters =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      outBytesOfCl cl =
        sum $
          Map.elems $
            Map.fromListWith
              max
              [ (cd, bufSz d nEl eB)
                | (d, nEl, eB) <- clusterManifestOutputs cl,
                  let cd = resolveA d,
                  not (Set.member cd outCanon)
              ]
      items =
        [ (i, cl, outBytesOfCl cl, clusterExtraScratchBytes cl)
          | (i, cl) <- zip [0 :: Int ..] clusters
        ]
      edges = buildClusterGroupEdges aliases (: []) clusters
   in buildSchedGraph items edges

-- | Deterministic topological sort (preserving Phase-1 order on ties).
topoSortDeterministic :: DigestAliases -> [FusedCluster] -> [FusedCluster]
topoSortDeterministic aliases clusters =
  let k = length clusters
      edges = buildClusterGroupEdges aliases (: []) clusters
      g = buildSchedGraph [(i, cl, 0, 0) | (i, cl) <- zip [0 :: Int ..] clusters] edges
      clArr = sgNodes g
      inDeg0 = IM.map IS.size (sgPreds g)
      ready0 = [i | i <- [0 .. k - 1], IM.findWithDefault 0 i inDeg0 == 0]
      go [] _ acc = reverse acc
      go (u : rest) inDeg acc =
        let kids = IS.toList (IM.findWithDefault IS.empty u (sgSuccs g))
            (inDeg', newlyReady) =
              foldl'
                ( \(m, r) v ->
                    let d = IM.findWithDefault 0 v m - 1
                     in (IM.insert v d m, if d == 0 then v : r else r)
                )
                (inDeg, [])
                kids
         in go (sortOn id (rest <> newlyReady)) inDeg' ((clArr IM.! u) : acc)
   in go ready0 inDeg0 []

-- | Phase-2 minimum-peak-memory cluster ordering with:
--
-- * Pass A1/A2/A3: exact disconnected WCCs, root-removed WCCs, and
--   shared-source-removed WCCs (hierarchical Bayesian models).
-- * Pass B: exact uncrossed sequential cut-vertex (layer) splitting.
-- * Pass C: valley-preserving chain & sibling fan-in macro-node contraction +
--   cumulative HiGHS MILP (@M <= 40@).
-- * Pass D: overlapping sliding-window cumulative MILP (@W = 24@, stride @12@)
--   for irreducible deep DAGs with @M > 40@ (e.g., deep reverse-mode AD ladders
--   with nested primal->adjoint skip edges).
orderClustersMinPeakWithConfig ::
  Phase2Config ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  [FusedCluster]
orderClustersMinPeakWithConfig p2Cfg layouts layoutDims solverCfg outputDigs aliases clusters
  | length clusters <= 2 = topoSortDeterministic aliases clusters
  | otherwise =
      let candidate = orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases Set.empty clusters
       in if isValidTopoOrder aliases clusters candidate
            then
              let (_, candPacked) = packClusterOrderMultiWithLayouts layouts layoutDims outputDigs aliases candidate
                  candReuse = evalByteReuseDistance layouts layoutDims outputDigs aliases candidate
               in if (candPacked, candReuse) <= (bestBaselinePacked, bestBaselineReuse)
                    then candidate
                    else bestBaseline
            else bestBaseline
  where
    bufSz = physBufBytes aliases layouts layoutDims
    greedyOrder = greedyMinPeakOrderMulti bufSz outputDigs aliases clusters
    topoOrder = topoSortDeterministic aliases clusters
    (_, greedyPacked) = packClusterOrderMultiWithLayouts layouts layoutDims outputDigs aliases greedyOrder
    (_, topoPacked) = packClusterOrderMultiWithLayouts layouts layoutDims outputDigs aliases topoOrder
    greedyReuse = evalByteReuseDistance layouts layoutDims outputDigs aliases greedyOrder
    topoReuse = evalByteReuseDistance layouts layoutDims outputDigs aliases topoOrder
    (bestBaseline, bestBaselinePacked, bestBaselineReuse) =
      if (greedyPacked, greedyReuse) <= (topoPacked, topoReuse)
        then (greedyOrder, greedyPacked, greedyReuse)
        else (topoOrder, topoPacked, topoReuse)

-- | Verify that @candidate@ is a permutation of @clusters@ respecting all DAG
-- dependency edges.
isValidTopoOrder ::
  DigestAliases ->
  [FusedCluster] ->
  [FusedCluster] ->
  Bool
isValidTopoOrder aliases clusters candidate
  | length candidate /= length clusters = False
  | otherwise =
      let edges = buildClusterGroupEdges aliases (: []) clusters
          origIds = IS.fromList (map clusterId clusters)
          posMap = IM.fromList [(clusterId cl, i) | (i, cl) <- zip [0 :: Int ..] candidate]
          clArr = IM.fromList (zip [0 :: Int ..] clusters)
          allPresent = IM.size posMap == length clusters && IS.size origIds == length clusters
          edgesOk =
            all
              ( \(u, v) ->
                  let pu = IM.findWithDefault (-1) (clusterId (clArr IM.! u)) posMap
                      pv = IM.findWithDefault (-1) (clusterId (clArr IM.! v)) posMap
                   in pu >= 0 && pv >= 0 && pu < pv
              )
              edges
       in allPresent && edgesOk

-- | Evaluate exact @(internalPeakBytes, exitLiveBytes)@ for an ordered sequence
-- of clusters, where buffers in @extConsumed@ remain live until the sequence
-- completes and caller-owned outputs in @outputDigs@ take zero scratchpad.
evalStepPeakBytes ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  (Int, Int)
evalStepPeakBytes bufSz outputDigs aliases extConsumed ordered =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      extCanon = Set.map resolveA extConsumed
      k = length ordered
      stepDeps = [(i, clusterDeps aliases cl) | (i, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (i, deps) -> foldl' (\m dep -> Map.insertWith max dep i m) acc (Set.toList deps))
          Map.empty
          stepDeps
      canonOuts =
        foldl'
          ( \acc (i, cl) ->
              foldl'
                ( \m (rawD, nEl, eB) ->
                    let cd = resolveA rawD
                        isExt = Set.member cd extCanon
                        endI =
                          if isExt
                            then k - 1
                            else max i (Map.findWithDefault i cd lastUseMap)
                        sz = bufSz rawD nEl eB
                     in if Set.member cd outCanon
                          then m
                          else
                            Map.insertWith
                              (\(d1, e1, s1, x1) (d2, e2, s2, x2) -> (min d1 d2, max e1 e2, max s1 s2, x1 || x2))
                              cd
                              (i, endI, sz, isExt)
                              m
                )
                acc
                (clusterManifestOutputs cl)
          )
          Map.empty
          (zip [0 :: Int ..] ordered)
      outsWithLifetime = Map.elems canonOuts
      exitBytes = sum [sz | (_, _, sz, isExt) <- outsWithLifetime, isExt]
      peakBytes =
        foldl'
          max
          0
          [ let liveAt = sum [sz | (defI, lastI, sz, _) <- outsWithLifetime, t >= defI && t <= lastI]
             in liveAt + clusterExtraScratchBytes cl
            | (t, cl) <- zip [0 :: Int ..] ordered
          ]
   in (peakBytes, exitBytes)

-- | Undirected weakly connected components of vertices @verts@ under @edges@.
weaklyConnectedComponents :: [Int] -> [(Int, Int)] -> [[Int]]
weaklyConnectedComponents verts edges =
  let vertSet = IS.fromList verts
      undirAdj =
        foldl'
          ( \m (u, v) ->
              if IS.member u vertSet && IS.member v vertSet
                then IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                else m
          )
          IM.empty
          edges
      bfs [] vis acc = (vis, acc)
      bfs (x : xs) vis acc =
        let nxt = [y | y <- IM.findWithDefault [] x undirAdj, not (IS.member y vis)]
            vis' = foldl' (flip IS.insert) vis nxt
         in bfs (nxt <> xs) vis' (x : acc)
      go [] _ acc = reverse acc
      go (v : vs) vis acc
        | IS.member v vis = go vs vis acc
        | otherwise =
            let (vis', comp) = bfs [v] (IS.insert v vis) []
             in go vs vis' (sortOn id comp : acc)
   in go (sortOn id verts) IS.empty []

-- | Strict transitive reachability from each node in @0 .. k - 1@.
computeReachability :: Int -> IM.IntMap IS.IntSet -> IM.IntMap IS.IntSet
computeReachability k adj =
  IM.fromList [(c, reachFrom c) | c <- [0 .. k - 1]]
  where
    reachFrom start =
      let initSet = IM.findWithDefault IS.empty start adj
          go [] visited = visited
          go (x : xs) visited =
            let nxt = [y | y <- IS.toList (IM.findWithDefault IS.empty x adj), not (IS.member y visited)]
             in go (nxt <> xs) (foldl' (flip IS.insert) visited nxt)
       in go (IS.toList initSet) initSet

-- | Recursive exact decomposition (Pass A1/A2/A3: WCCs, root-removed WCCs,
-- shared-source-removed WCCs; Pass B: uncrossed sequential cut-vertex
-- splitting) followed by Pass C/D (macro-node contraction + cumulative or
-- sliding-window HiGHS MILP).
orderSubgraph ::
  Phase2Config ->
  (Digest -> Int -> Int -> Int) ->
  SolverConfig ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases extConsumed clusters
  | k <= 2 = topoSortDeterministic aliases clusters
  -- Pass A1: Disconnected weakly connected components (exact Sethi-Ullman order)
  | length wccs >= 2 =
      let solved =
            [ let subCls = map (clArr IM.!) comp
                  ordSub = orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases extConsumed subCls
                  (pk, outB) = evalStepPeakBytes bufSz outputDigs aliases extConsumed ordSub
               in (Down (pk - outB), minimum (map clusterId subCls), ordSub)
              | comp <- wccs
            ]
       in concatMap (\(_, _, o) -> o) (sortOn (\(k1, k2, _) -> (k1, k2)) solved)
  -- Pass A2: Root/sink-removed independent components (exact Sethi-Ullman order)
  | [r] <- sinks,
    length rootRemovedWccs >= 2 =
      let rCl = clArr IM.! r
          ext' = Set.union extConsumed (clusterDeps aliases rCl)
          solved =
            [ let subCls = map (clArr IM.!) comp
                  ordSub = orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases ext' subCls
                  (pk, outB) = evalStepPeakBytes bufSz outputDigs aliases ext' ordSub
               in (Down (pk - outB), minimum (map clusterId subCls), ordSub)
              | comp <- rootRemovedWccs
            ]
       in concatMap (\(_, _, o) -> o) (sortOn (\(k1, k2, _) -> (k1, k2)) solved) <> [rCl]
  -- Pass A3: Shared-source-removed independent components (hierarchical Bayesian
  -- models where a shared hyperparameter/prior feeds P multi-node plates).
  | [s] <- sources,
    length srcRemovedWccs >= 2,
    k > 16 || srcOutBytes <= maxCompEstBytes =
      let sCl = clArr IM.! s
          mSink = case sinks of
            [r] | r /= s -> Just r
            _ -> Nothing
          ext' = maybe extConsumed (\r -> Set.union extConsumed (clusterDeps aliases (clArr IM.! r))) mSink
          solved =
            [ let subCls = map (clArr IM.!) comp
                  ordSub = orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases ext' subCls
                  (pk, outB) = evalStepPeakBytes bufSz outputDigs aliases ext' ordSub
               in (Down (pk - outB), minimum (map clusterId subCls), ordSub)
              | comp <- srcRemovedWccs
            ]
          tailCls = maybe [] (\r -> [clArr IM.! r]) mSink
       in sCl : concatMap (\(_, _, o) -> o) (sortOn (\(k1, k2, _) -> (k1, k2)) solved) <> tailCls
  -- Pass B: Uncrossed sequential cut-vertex (checkpoint/layer) splitting (exact)
  | not (null uncrossedCuts) =
      let cutV =
            minimumBy
              (comparing (\v -> (abs (IS.size (ancMap IM.! v) - IS.size (descMap IM.! v)), v)))
              uncrossedCuts
          cutCl = clArr IM.! cutV
          cutCid = clusterId cutCl
          cutOutDigs = Set.fromList [resolveDigestKey aliases d | (d, _, _) <- clusterManifestOutputs cutCl]
          leftCls = map (clArr IM.!) (IS.toList (ancMap IM.! cutV) <> [cutV])
          rightCls = map (clArr IM.!) (cutV : IS.toList (descMap IM.! cutV))
          leftOrd =
            orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases (Set.union extConsumed cutOutDigs) leftCls
          rightOrd =
            orderSubgraph p2Cfg bufSz solverCfg outputDigs aliases extConsumed rightCls
       in filter (\c -> clusterId c /= cutCid) leftOrd <> rightOrd
  -- Pass C/D: Irreducible component -> exact valley-preserving contraction,
  -- optional lossy contraction only above p2ExactThreshold, then cumulative/windowed MILP
  | otherwise =
      let initMacros = buildInitialMacroNodes bufSz outputDigs aliases extConsumed clusters
          macros = contractMacroGraph (p2ExactThreshold p2Cfg) bufSz outputDigs aliases extConsumed initMacros
       in solveMacroSchedule p2Cfg bufSz solverCfg outputDigs aliases extConsumed macros
  where
    k = length clusters
    clGraph = buildClusterSchedGraph bufSz outputDigs aliases clusters
    clArr = sgNodes clGraph
    edges = sgEdges clGraph
    outAdj = sgSuccs clGraph
    inAdj = sgPreds clGraph
    wccs = weaklyConnectedComponents [0 .. k - 1] edges
    sinks = [i | i <- [0 .. k - 1], IS.null (IM.findWithDefault IS.empty i outAdj)]
    sources = [i | i <- [0 .. k - 1], IS.null (IM.findWithDefault IS.empty i inAdj)]
    rootRemovedWccs =
      case sinks of
        [r] | k >= 4 ->
          weaklyConnectedComponents [i | i <- [0 .. k - 1], i /= r] edges
        _ -> []
    srcRemovedWccs =
      case sources of
        [s] | k >= 5 ->
          let mSink = case sinks of
                [r] | r /= s -> Just r
                _ -> Nothing
              remVerts = [i | i <- [0 .. k - 1], i /= s, Just i /= mSink]
           in weaklyConnectedComponents remVerts edges
        _ -> []
    outBytesOf i = IM.findWithDefault 0 i (sgOutBytes clGraph)
    srcOutBytes = case sources of
      [s] -> outBytesOf s
      _ -> 0
    maxCompEstBytes =
      foldl'
        max
        0
        [ foldl' max 0 [outBytesOf i | i <- comp]
          | comp <- srcRemovedWccs
        ]
    descMap = computeReachability k outAdj
    ancMap = computeReachability k inAdj
    uncrossedCuts =
      [ v
        | v <- [0 .. k - 1],
          let anc = ancMap IM.! v,
          let desc = descMap IM.! v,
          IS.size anc >= 1,
          IS.size desc >= 1,
          IS.size anc + IS.size desc == k - 1,
          not (any (\(a, d) -> IS.member a anc && IS.member d desc) edges)
      ]

--------------------------------------------------------------------------------
-- Macro-Node Representation & Contraction (Pass C)
--------------------------------------------------------------------------------

-- | A contracted macro-node consisting of an internally ordered contiguous
-- sequence of 'FusedCluster's.
data SchedNode = SchedNode
  { snClusters :: ![FusedCluster],
    snOutBytes :: !Int,
    snInternalPeak :: !Int,
    snExtraAtExec :: !Int
  }

mkSchedNode ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  SchedNode
mkSchedNode bufSz outputDigs aliases extDigs cls =
  let (pk, outB) = evalStepPeakBytes bufSz outputDigs aliases extDigs cls
   in SchedNode
        { snClusters = cls,
          snOutBytes = outB,
          snInternalPeak = pk,
          snExtraAtExec = max 0 (pk - outB)
        }

buildInitialMacroNodes ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  [SchedNode]
buildInitialMacroNodes bufSz outputDigs aliases extConsumed clusters =
  let extCanon = Set.map (resolveDigestKey aliases) extConsumed
      allDeps = Set.unions (extCanon : map (clusterDeps aliases) clusters)
   in [mkSchedNode bufSz outputDigs aliases allDeps [cl] | cl <- clusters]

-- | Build polymorphic 'SchedGraph' and external-consumer digest map over macro-nodes.
buildMacroGraph ::
  DigestAliases ->
  Set.Set Digest ->
  [SchedNode] ->
  (SchedGraph SchedNode, IM.IntMap (Set.Set Digest))
buildMacroGraph aliases extConsumed nodes =
  let items =
        [ (i, nd, snOutBytes nd, snExtraAtExec nd)
          | (i, nd) <- zip [0 :: Int ..] nodes
        ]
      edges = buildClusterGroupEdges aliases snClusters nodes
      g = buildSchedGraph items edges
      extCanon = Set.map (resolveDigestKey aliases) extConsumed
      depsArr =
        IM.fromList
          [ (i, Set.unions (map (clusterDeps aliases) (snClusters nd)))
            | (i, nd) <- IM.toList (sgNodes g)
          ]
      extFor i =
        Set.unions $
          extCanon
            : [ IM.findWithDefault Set.empty j depsArr
                | j <- IS.toList (IM.findWithDefault IS.empty i (sgSuccs g))
              ]
      extMap = IM.fromList [(i, extFor i) | i <- IM.keys (sgNodes g)]
   in (g, extMap)

-- | Recompute accurate 'snOutBytes' / 'snInternalPeak' / 'snExtraAtExec' for
-- every macro-node given its current external consumers.
refreshMacroNodes ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [SchedNode] ->
  [SchedNode]
refreshMacroNodes bufSz outputDigs aliases extConsumed nodes =
  let (_, extMap) = buildMacroGraph aliases extConsumed nodes
   in [ mkSchedNode bufSz outputDigs aliases (IM.findWithDefault extConsumed i extMap) (snClusters nd)
        | (i, nd) <- zip [0 :: Int ..] nodes
      ]

-- | Iteratively apply:
-- 1. Exact valley-preserving 1-out/1-in chain contraction (zero optimality loss).
-- 2. Shallowest-valley relaxation only if macro count still exceeds @exactThresh@.
-- 3. Identical-predecessor sibling fan-in contraction (ordered by decreasing
--    @peak - out@) only if macro count still exceeds @max 12 (exactThresh - 4)@.
contractMacroGraph ::
  Int ->
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [SchedNode] ->
  [SchedNode]
contractMacroGraph exactThresh bufSz outputDigs aliases extConsumed =
  refreshMacroNodes bufSz outputDigs aliases extConsumed
    . loopSibling
    . loopRelaxedChains
    . loopValleyChains
  where
    resolveA = resolveDigestKey aliases
    outCanon = Set.map resolveA outputDigs
    extCanon = Set.map resolveA extConsumed
    sibThresh = max 12 (exactThresh - 4)

    loopValleyChains nodes =
      case findChainMerge True nodes of
        Nothing -> nodes
        Just nodes' -> loopValleyChains nodes'

    loopRelaxedChains nodes
      | length nodes <= exactThresh = nodes
      | otherwise =
          case findChainMerge False nodes of
            Nothing -> nodes
            Just nodes' -> loopRelaxedChains nodes'

    loopSibling nodes
      | length nodes <= sibThresh = nodes
      | otherwise =
          case findSiblingMerge nodes of
            Nothing -> nodes
            Just nodes' -> loopSibling (loopRelaxedChains (loopValleyChains nodes'))

    findChainMerge :: Bool -> [SchedNode] -> Maybe [SchedNode]
    findChainMerge respectValleys nodes =
      let refreshed = refreshMacroNodes bufSz outputDigs aliases extConsumed nodes
          (g, extMap) = buildMacroGraph aliases extConsumed refreshed
          nArr = sgNodes g
          outAdj = sgSuccs g
          inAdj = sgPreds g
          edges = sgEdges g
          candidates =
            [ (valleyDepth, u, v)
              | (u, v) <- edges,
                IS.toList (IM.findWithDefault IS.empty u outAdj) == [v],
                IS.toList (IM.findWithDefault IS.empty v inAdj) == [u],
                let uOuts =
                      Set.fromList
                        [ cd
                          | cl <- snClusters (nArr IM.! u),
                            (d, _, _) <- clusterManifestOutputs cl,
                            let cd = resolveA d,
                            not (Set.member cd outCanon)
                        ],
                Set.null (Set.intersection uOuts extCanon),
                let predsU = IS.toList (IM.findWithDefault IS.empty u inAdj),
                let inBytesU = sum [snOutBytes (nArr IM.! p) | p <- predsU],
                let outU = snOutBytes (nArr IM.! u),
                let outV = snOutBytes (nArr IM.! v),
                let isStrictValley = not (null predsU) && outU < min inBytesU outV,
                not (respectValleys && isStrictValley),
                let valleyDepth = if isStrictValley then min inBytesU outV - outU else 0
            ]
       in case sortOn (\(d, u, v) -> (d, u, v)) candidates of
            [] -> Nothing
            ((_, u, v) : _) ->
              let extUV = Set.union (IM.findWithDefault extCanon v extMap) extCanon
                  merged = mkSchedNode bufSz outputDigs aliases extUV (snClusters (nArr IM.! u) <> snClusters (nArr IM.! v))
                  kept =
                    [ if i == u then merged else nd
                      | (i, nd) <- zip [0 :: Int ..] refreshed,
                        i /= v
                    ]
               in Just kept

    findSiblingMerge :: [SchedNode] -> Maybe [SchedNode]
    findSiblingMerge nodes =
      let refreshed = refreshMacroNodes bufSz outputDigs aliases extConsumed nodes
          (g, extMap) = buildMacroGraph aliases extConsumed refreshed
          nArr = sgNodes g
          outAdj = sgSuccs g
          inAdj = sgPreds g
          groups =
            Map.fromListWith
              (<>)
              [ ((j, IS.toList (IM.findWithDefault IS.empty p inAdj)), [p])
                | p <- [0 .. length refreshed - 1],
                  [j] <- [IS.toList (IM.findWithDefault IS.empty p outAdj)]
              ]
          validGroups =
            [ (if null preds then (0 :: Int) else 1, Down (length sibs), j, sortOn id sibs)
              | ((j, preds), sibs) <- Map.toList groups,
                length sibs >= 2
            ]
       in case sortOn (\(prio, sz, j, _) -> (prio, sz, j)) validGroups of
            [] -> Nothing
            ((_, _, _, sibs) : _) ->
              let orderedSibs =
                    sortOn
                      (\p -> let nd = nArr IM.! p in (Down (snInternalPeak nd - snOutBytes nd), p))
                      sibs
                  sibSet = IS.fromList sibs
                  keepIdx = minimum sibs
                  extMerged =
                    Set.unions
                      (extCanon : [IM.findWithDefault extCanon p extMap | p <- sibs])
                  mergedCls = concatMap (\p -> snClusters (nArr IM.! p)) orderedSibs
                  merged = mkSchedNode bufSz outputDigs aliases extMerged mergedCls
                  kept =
                    [ if i == keepIdx then merged else nd
                      | (i, nd) <- zip [0 :: Int ..] refreshed,
                        i == keepIdx || not (IS.member i sibSet)
                    ]
               in Just kept

--------------------------------------------------------------------------------
-- Cumulative Time-Indexed Macro-Node MILP (Pass C) & Sliding-Window MILP (Pass D)
--------------------------------------------------------------------------------

-- | Unified buffer descriptor for both full-DAG and sliding-window MILPs.
-- @mbProd = Nothing@ represents a buffer already live before step 0 (e.g., a
-- saved primal activation produced before the current AD window and freed
-- inside it).
data MacroBuf = MacroBuf
  { mbId :: !Int,
    mbProd :: !(Maybe Int),
    mbCons :: ![Int],
    mbPinned :: !Bool,
    mbSizeBytes :: !Int
  }

-- | Core cumulative time-indexed MILP over @n@ local macro-nodes (@0 .. n - 1@),
-- scoped via rank-2 phantom-branded 'withSolvedMILP' so 'VarId s' never escapes.
-- Returns @Just orderedLocalIdxs@ if HiGHS finds a valid permutation with peak
-- @<= upperBoundKiB@.
--
-- Supports primal warm-start hints (@mHintOrder@) and an optional strictly
-- subordinate L2/L3 cache-reuse tie-breaker (@enableReuse@) whose total weight
-- across all buffers and steps is bounded below @0.01 KiB < 64 B@, guaranteeing
-- zero peak-memory regression.
solveMacroMilpCore ::
  Bool ->
  Maybe [Int] ->
  SolverConfig ->
  Int ->
  [(Int, Int)] ->
  [MacroBuf] ->
  IM.IntMap Double ->
  Double ->
  Maybe [Int]
solveMacroMilpCore enableReuse mHintOrder solverCfg n edges buffers extraArr upperBoundKiB
  | n <= 1 = Just [0 .. n - 1]
  | otherwise =
      let emptyAdj = IM.fromList [(i, IS.empty) | i <- [0 .. n - 1]]
          outAdj = foldl' (\mp (u, v) -> IM.insertWith IS.union u (IS.singleton v) mp) emptyAdj edges
          inAdj = foldl' (\mp (u, v) -> IM.insertWith IS.union v (IS.singleton u) mp) emptyAdj edges
          descMap = computeReachability n outAdj
          ancMap = computeReachability n inAdj
          estOf c = IS.size (ancMap IM.! c)
          lstOf c = n - 1 - IS.size (descMap IM.! c)
          reducedEdges =
            [ (u, v)
              | (u, v) <- edges,
                not (any (\w -> IS.member v (descMap IM.! w)) (IS.toList (IM.findWithDefault IS.empty u outAdj)))
            ]
          numFreeVars = sum [lstOf c - estOf c | c <- [0 .. n - 1]]
          hintStepMap =
            case mHintOrder of
              Just ord | length ord == n ->
                Just (IM.fromList [(c, s) | (s, c) <- zip [0 :: Int ..] ord])
              _ -> Nothing
       in if numFreeVars == 0
            then Just (sortOn estOf [0 .. n - 1])
            else
              let activeBufs =
                    [ b
                      | b <- buffers,
                        case mbProd b of
                          Nothing -> not (mbPinned b) && not (null (mbCons b))
                          Just _ -> mbPinned b || not (null (mbCons b))
                    ]
                  -- Strictly subordinate byte-weighted cache-reuse objective scale:
                  -- total secondary contribution across all buffers & steps <= 0.01 KiB (< 64 B).
                  totalReuseUpperKiB =
                    fromIntegral n
                      * sum [fromIntegral (mbSizeBytes b) / 1024.0 | b <- activeBufs]
                  reuseEps =
                    if enableReuse && totalReuseUpperKiB > 0.0
                      then 0.01 / totalReuseUpperKiB
                      else 0.0
                  -- Per-node p_{c,t} reuse-distance linear weights:
                  -- step_c = n - sum_t p_{c,t}, so minimizing (step_v - step_u) adds
                  -- +w on p_{u,t} (delay producer) and -w on p_{v,t} (pull consumer earlier).
                  pReuseWeight =
                    if reuseEps <= 0.0
                      then IM.empty
                      else
                        foldl'
                          ( \acc b ->
                              let w = reuseEps * (fromIntegral (mbSizeBytes b) / 1024.0)
                               in if mbPinned b
                                    then case mbProd b of
                                      Just u -> IM.insertWith (+) u w acc
                                      Nothing -> acc
                                    else case mbCons b of
                                      [v] ->
                                        let acc1 = IM.insertWith (+) v (negate w) acc
                                         in case mbProd b of
                                              Just u -> IM.insertWith (+) u w acc1
                                              Nothing -> acc1
                                      _ -> acc
                          )
                          IM.empty
                          activeBufs
                  -- Exact per-node betweenness lower bounds to eliminate LP time-smearing
                  oiBufsForBounds =
                    [ OIBuf
                        { oibId = mbId b,
                          oibProd = mbProd b,
                          oibCons = mbCons b,
                          oibPinned = mbPinned b,
                          oibSizeBytes = mbSizeBytes b
                        }
                      | b <- activeBufs
                    ]
                  extraIntVec = VU.generate n (\c -> round (IM.findWithDefault 0.0 c extraArr))
                  peakBounds = computeNodePeakBounds n edges oiBufsForBounds extraIntVec
                  lowerBoundKiB = min upperBoundKiB (fromIntegral (npbGlobalLower peakBounds) / 1024.0)
                  buildSchedule :: forall s. MILPBuilder s (MacroOrderHandles s)
                  buildSchedule = do
                    pVars <-
                      fmap Map.fromList $
                        sequence
                          [ do
                              let objCoeff = IM.findWithDefault 0.0 c pReuseWeight
                              v <- addBinaryVar objCoeff
                              case hintStepMap of
                                Just hs ->
                                  let sc = IM.findWithDefault (lstOf c) c hs
                                   in setVarHint v (if sc <= t then 1.0 else 0.0)
                                Nothing -> pure ()
                              pure ((c, t), v)
                            | c <- [0 .. n - 1],
                              t <- [estOf c .. lstOf c - 1]
                          ]
                    let pTerm :: Int -> Int -> ([(VarId s, Double)], Double)
                        pTerm c t
                          | t < estOf c = ([], 0.0)
                          | t >= lstOf c = ([], 1.0)
                          | otherwise = ([(pVars Map.! (c, t), 1.0)], 0.0)
                        prodTerm :: Maybe Int -> Int -> ([(VarId s, Double)], Double)
                        prodTerm Nothing _ = ([], 1.0)
                        prodTerm (Just u) t = pTerm u t
                        prodEst :: Maybe Int -> Int
                        prodEst Nothing = 0
                        prodEst (Just u) = estOf u
                        prodLst :: Maybe Int -> Int
                        prodLst Nothing = -1
                        prodLst (Just u) = lstOf u
                        scaleTerms s (ts, cst) = ([(v, s * a) | (v, a) <- ts], s * cst)
                        addExpr (ts1, c1) (ts2, c2) = (ts1 <> ts2, c1 + c2)
                        subExpr e1 e2 = addExpr e1 (scaleTerms (-1.0) e2)
                    -- Monotonicity: p_{c, t-1} <= p_{c, t}
                    forM_ [0 .. n - 1] $ \c ->
                      forM_ [estOf c + 1 .. lstOf c - 1] $ \t ->
                        addRowLe [(pVars Map.! (c, t - 1), 1.0), (pVars Map.! (c, t), -1.0)] 0.0
                    -- Cardinality / bijection: sum_c p_{c, t} == t + 1
                    forM_ [0 .. n - 2] $ \t -> do
                      let (ts, cst) =
                            foldl' (\acc c -> addExpr acc (pTerm c t)) ([], 0.0) [0 .. n - 1]
                      when (not (null ts)) $
                        addRowEq ts (fromIntegral (t + 1) - cst)
                    -- Disaggregated precedence: p_{v, t} <= p_{u, t - 1}
                    forM_ reducedEdges $ \(u, v) ->
                      forM_ [estOf v .. lstOf u] $ \t -> do
                        let (ts, cst) = subExpr (pTerm v t) (pTerm u (t - 1))
                        when (not (null ts)) $
                          addRowLe ts (negate cst)
                    -- Lifted Peak variable P (KiB) bounded below by exact betweenness lower bound
                    peakVar <- addContVar lowerBoundKiB (upperBoundKiB + 1.0e-3) 1.0
                    -- Exact Step-Simultaneity + Betweenness Lifting Cut at every step t:
                    -- P >= sum_{est_c <= t <= lst_c} (nodePeak(c) / 1024) * (p_{c,t} - p_{c,t-1})
                    forM_ [0 .. n - 1] $ \t -> do
                      let (liftTs, liftCst) =
                            foldl'
                              ( \acc c ->
                                  let npKiB = fromIntegral (npbNodePeak peakBounds VU.! c) / 1024.0
                                   in if npKiB <= 0.0 || t < estOf c || t > lstOf c
                                        then acc
                                        else addExpr acc (scaleTerms (negate npKiB) (subExpr (pTerm c t) (pTerm c (t - 1))))
                              )
                              ([], 0.0)
                              [0 .. n - 1]
                      when (not (null liftTs)) $
                        addRowGe ((peakVar, 1.0) : liftTs) (negate liftCst)
                    -- Multi-consumer non-pinned buffer liveness variables (with reuse tie-breaker weight)
                    let multiBufs =
                          [ b
                            | b <- activeBufs,
                              not (mbPinned b),
                              length (mbCons b) >= 2
                          ]
                    liveMap <-
                      fmap Map.fromList $
                        sequence
                          [ do
                              let lObj = reuseEps * (fromIntegral (mbSizeBytes b) / 1024.0)
                              v <- addContVar 0.0 1.0 lObj
                              pure ((mbId b, t), v)
                            | b <- multiBufs,
                              let maxLst = maximum (map lstOf (mbCons b)),
                              t <- [prodEst (mbProd b) .. maxLst],
                              not (t >= prodLst (mbProd b) && any (\c -> t - 1 < estOf c) (mbCons b))
                          ]
                    forM_ multiBufs $ \b -> do
                      let maxLst = maximum (map lstOf (mbCons b))
                          forcedCs =
                            IS.toAscList $
                              IS.unions
                                [ maybe IS.empty IS.singleton (mbProd b),
                                  IS.fromList (mbCons b),
                                  IS.fromList (IM.findWithDefault [] (mbId b) (npbBetweenNodes peakBounds))
                                ]
                      forM_ [prodEst (mbProd b) .. maxLst] $ \t ->
                        case Map.lookup (mbId b, t) liveMap of
                          Nothing -> pure ()
                          Just lVar -> do
                            forM_ (mbCons b) $ \v ->
                              when (t <= lstOf v) $ do
                                let (diffTs, diffCst) = subExpr (prodTerm (mbProd b) t) (pTerm v (t - 1))
                                    (negTs, _) = scaleTerms (-1.0) (diffTs, diffCst)
                                addRowGe ((lVar, 1.0) : negTs) diffCst
                            -- Aggregated facet-defining betweenness liveness cut:
                            -- L_{b,t} >= sum_{c in forced(b), est_c <= t <= lst_c} (p_{c,t} - p_{c,t-1})
                            let (betTs, betCst) =
                                  foldl'
                                    ( \acc c ->
                                        if t < estOf c || t > lstOf c
                                          then acc
                                          else addExpr acc (scaleTerms (-1.0) (subExpr (pTerm c t) (pTerm c (t - 1))))
                                    )
                                    ([], 0.0)
                                    forcedCs
                            when (not (null betTs)) $
                              addRowGe ((lVar, 1.0) : betTs) (negate betCst)
                    -- Peak constraint at each step t
                    forM_ [0 .. n - 1] $ \t -> do
                      let bufContrib =
                            foldl'
                              ( \acc b ->
                                  let w = negate (fromIntegral (mbSizeBytes b) / 1024.0)
                                   in if mbPinned b
                                        then
                                          if t < prodEst (mbProd b)
                                            then acc
                                            else addExpr acc (scaleTerms w (prodTerm (mbProd b) t))
                                        else
                                          let maxLst = maximum (map lstOf (mbCons b))
                                           in if t < prodEst (mbProd b) || t > maxLst
                                                then acc
                                                else case mbCons b of
                                                  [v] ->
                                                    addExpr acc (scaleTerms w (subExpr (prodTerm (mbProd b) t) (pTerm v (t - 1))))
                                                  _ ->
                                                    case Map.lookup (mbId b, t) liveMap of
                                                      Just lVar -> addExpr acc ([(lVar, w)], 0.0)
                                                      Nothing -> addExpr acc ([], w)
                              )
                              ([], 0.0)
                              activeBufs
                          extraContrib =
                            foldl'
                              ( \acc c ->
                                  let ex = IM.findWithDefault 0.0 c extraArr
                                   in if ex <= 0.0 || t < estOf c || t > lstOf c
                                        then acc
                                        else
                                          let w = negate (ex / 1024.0)
                                           in addExpr acc (scaleTerms w (subExpr (pTerm c t) (pTerm c (t - 1))))
                              )
                              bufContrib
                              [0 .. n - 1]
                          (rhsTerms, rhsCst) = extraContrib
                      addRowGe ((peakVar, 1.0) : rhsTerms) (negate rhsCst)
                    pure (MacroOrderHandles pVars)
                  decodeSchedule :: forall s. MacroOrderHandles s -> MILPSolution s -> Maybe [Int]
                  decodeSchedule (MacroOrderHandles pMap) sol =
                    let pVal c t
                          | t < estOf c = False
                          | t >= lstOf c = True
                          | otherwise = varBool sol (pMap Map.! (c, t))
                        stepOf c =
                          case [t | t <- [estOf c .. lstOf c], pVal c t] of
                            (t : _) -> t
                            [] -> lstOf c
                        stepPairs = [(stepOf c, c) | c <- [0 .. n - 1]]
                        distinctSteps = IS.size (IS.fromList (map fst stepPairs))
                     in if distinctSteps == n
                          then Just (map snd (sortOn fst stepPairs))
                          else Nothing
               in case withSolvedMILP HighsMinimize solverCfg buildSchedule decodeSchedule of
                    Left _ -> Nothing
                    Right mOrd -> mOrd

-- | Solve the cumulative time-indexed minimum-peak-memory MILP over macro-nodes
-- (for @M <= 40@; Pass D sliding-window exact MILP for @M > 40@) and flatten
-- to '[FusedCluster]'.
solveMacroSchedule ::
  Phase2Config ->
  (Digest -> Int -> Int -> Int) ->
  SolverConfig ->
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  [SchedNode] ->
  [FusedCluster]
solveMacroSchedule p2Cfg bufSz solverCfg outputDigs aliases extConsumed macros
  | m <= 1 = concatMap snClusters macros
  | otherwise =
      let resolveA = resolveDigestKey aliases
          outCanon = Set.map resolveA outputDigs
          extCanon = Set.map resolveA extConsumed
          (macroGraph, _) = buildMacroGraph aliases extConsumed macros
          mArr = sgNodes macroGraph
          edges = sgEdges macroGraph
          consumersByDig =
            foldl'
              ( \acc (idx, nd) ->
                  let deps = Set.unions (map (clusterDeps aliases) (snClusters nd))
                   in foldl' (\mp d -> Map.insertWith (++) d [idx] mp) acc (Set.toList deps)
              )
              Map.empty
              (zip [0 :: Int ..] macros)
          -- Canonicalize every manifest output digest through aliases and merge
          -- in-place aliased writers before matching against outCanon, extCanon,
          -- consumersByDig, and layouts/layoutDims.
          canonOutMeta =
            foldl'
              ( \acc (pIdx, nd) ->
                  foldl'
                    ( \acc2 cl ->
                        foldl'
                          ( \mp (rawD, nEl, eB) ->
                              let cd = resolveA rawD
                                  sz = bufSz rawD nEl eB
                               in if Set.member cd outCanon
                                    then mp
                                    else
                                      Map.insertWith
                                        (\(w1, s1) (w2, s2) -> (IS.union w1 w2, max s1 s2))
                                        cd
                                        (IS.singleton pIdx, sz)
                                        mp
                          )
                          acc2
                          (clusterManifestOutputs cl)
                    )
                    acc
                    (snClusters nd)
              )
              Map.empty
              (zip [0 :: Int ..] macros)
          globalBufs =
            [ MacroBuf
                { mbId = bid,
                  mbProd = Just prodIdx,
                  mbCons = consIdxs,
                  mbPinned = isPinned,
                  mbSizeBytes = sz
                }
              | (bid, (cd, (writerSet, sz))) <- zip [0 :: Int ..] (Map.toList canonOutMeta),
                let prodIdx = IS.findMin writerSet,
                let consIdxs =
                      IS.toList $
                        IS.delete prodIdx $
                          IS.union writerSet (IS.fromList (Map.findWithDefault [] cd consumersByDig)),
                let isPinned = Set.member cd extCanon,
                isPinned || not (null consIdxs)
            ]
          extraArr =
            IM.fromList
              [(i, fromIntegral (snExtraAtExec (mArr IM.! i)) :: Double) | i <- [0 .. m - 1]]
          baseGreedy = greedyMinPeakOrder macroGraph
          -- Just-In-Time (ALAP-slack) greedy order: when choosing among ready
          -- macro-nodes, prefer nodes that free memory (lowest net delta) and
          -- break ties by SMALLEST latest-start-time lst(c) so rematerialized
          -- backward activations with large slack stay deferred until needed!
          jitOrder =
            let emptyAdj = IM.fromList [(i, IS.empty) | i <- [0 .. m - 1]]
                outAdj = foldl' (\mp (u, v) -> IM.insertWith IS.union u (IS.singleton v) mp) emptyAdj edges
                inDeg0 =
                  foldl'
                    (\mp (_, v) -> IM.insertWith (+) v (1 :: Int) mp)
                    (IM.fromList [(i, 0 :: Int) | i <- [0 .. m - 1]])
                    edges
                descMap = computeReachability m outAdj
                lstOf c = m - 1 - IS.size (descMap IM.! c)
                outBytesOf =
                  foldl'
                    (\acc b -> case mbProd b of Just u -> IM.insertWith (+) u (mbSizeBytes b) acc; Nothing -> acc)
                    IM.empty
                    globalBufs
                consOf =
                  foldl'
                    ( \acc b ->
                        if mbPinned b || null (mbCons b)
                          then acc
                          else foldl' (\a v -> IM.insertWith (++) v [(IS.fromList (mbCons b), mbSizeBytes b)] a) acc (mbCons b)
                    )
                    IM.empty
                    globalBufs
                ready0 = IS.fromList [i | i <- [0 .. m - 1], IM.findWithDefault 0 i inDeg0 == 0]
                go !done !inDeg !ready
                  | IS.null ready = []
                  | otherwise =
                      let score c =
                            let doneC = IS.insert c done
                                freed =
                                  sum
                                    [ sz
                                      | (cSet, sz) <- IM.findWithDefault [] c consOf,
                                        IS.null (IS.difference cSet doneC)
                                    ]
                                outB = IM.findWithDefault 0 c outBytesOf
                                exB = round (IM.findWithDefault 0.0 c extraArr) :: Int
                             in (outB - freed, lstOf c, exB, c)
                          bestC = minimumBy (comparing score) (IS.toList ready)
                          done' = IS.insert bestC done
                          ready1 = IS.delete bestC ready
                          (inDeg', ready2) =
                            IS.foldl'
                              ( \(idM, rS) w ->
                                  let d' = IM.findWithDefault 1 w idM - 1
                                      idM' = IM.insert w d' idM
                                      rS' = if d' == 0 then IS.insert w rS else rS
                                   in (idM', rS')
                              )
                              (inDeg, ready1)
                              (IM.findWithDefault IS.empty bestC outAdj)
                       in bestC : go done' inDeg' ready2
             in go IS.empty inDeg0 ready0
          (pkG, ruG) = evalOrderMetrics baseGreedy globalBufs extraArr
          (pkJ, ruJ) = evalOrderMetrics jitOrder globalBufs extraArr
          baseMacroIdxs =
            if pkJ < pkG - 1.0e-6 || (abs (pkJ - pkG) <= 1.0e-6 && ruJ < ruG)
              then jitOrder
              else baseGreedy
          evalOrderMetrics ordIdxs bufs exMap =
            let n = length ordIdxs
                stepOf = IM.fromList [(mi, s) | (s, mi) <- zip [0 :: Int ..] ordIdxs]
                pk =
                  maximum $
                    0.0
                      : [ let liveKiB =
                                sum
                                  [ fromIntegral (mbSizeBytes b) / 1024.0
                                    | b <- bufs,
                                      let tu = maybe 0 (stepOf IM.!) (mbProd b),
                                      let lastC =
                                            if mbPinned b
                                              then n - 1
                                              else case mbCons b of
                                                [] -> tu
                                                cs -> maximum (map (stepOf IM.!) cs),
                                      t >= tu && t <= lastC
                                  ]
                              exKiB =
                                sum
                                  [ IM.findWithDefault 0.0 c exMap / 1024.0
                                    | c <- ordIdxs,
                                      stepOf IM.! c == t
                                  ]
                           in liveKiB + exKiB
                          | t <- [0 .. n - 1]
                        ]
                reuse =
                  sum
                    [ mbSizeBytes b * max 1 (lastC - tu + 1)
                      | b <- bufs,
                        let tu = maybe 0 (stepOf IM.!) (mbProd b),
                        let lastC =
                              if mbPinned b
                                then n - 1
                                else case mbCons b of
                                  [] -> tu
                                  cs -> maximum (map (stepOf IM.!) cs)
                    ]
             in (pk, reuse)
          enableReuse = p2EnableReuseTieBreak p2Cfg
          oiMaxStates = p2OrderIdealMaxStates p2Cfg
          solveMacroOI nLoc esLoc bufsLoc exLoc ubKiB =
            let oiBufs =
                  [ OIBuf
                      { oibId = mbId b,
                        oibProd = mbProd b,
                        oibCons = mbCons b,
                        oibPinned = mbPinned b,
                        oibSizeBytes = mbSizeBytes b
                      }
                    | b <- bufsLoc
                  ]
                exVec = VU.generate nLoc (\c -> round (IM.findWithDefault 0.0 c exLoc))
                ubBytes = ceiling (ubKiB * 1024.0 + 0.5) :: Int
             in oirOrder <$> solveOrderIdealMinPeak oiMaxStates enableReuse nLoc esLoc oiBufs exVec (Just ubBytes)
          solveMacroExactOrMilp mHint sc nLoc esLoc bufsLoc exLoc ubKiB =
            case solveMacroOI nLoc esLoc bufsLoc exLoc ubKiB of
              Just ord -> Just ord
              Nothing -> solveMacroMilpCore enableReuse mHint sc nLoc esLoc bufsLoc exLoc ubKiB
          (basePeak, _) = evalOrderMetrics baseMacroIdxs globalBufs extraArr
       in case if m <= 64 then solveMacroOI m edges globalBufs extraArr basePeak else Nothing of
            Just optOrd -> concatMap (\i -> snClusters (mArr IM.! i)) optOrd
            Nothing ->
              if m <= 40
                then
                  let chosen =
                        case solveMacroMilpCore enableReuse (Just baseMacroIdxs) solverCfg m edges globalBufs extraArr basePeak of
                          Just ord -> ord
                          Nothing -> baseMacroIdxs
                   in concatMap (\i -> snClusters (mArr IM.! i)) chosen
                else
              -- Pass D: Multi-pass alternating forward/backward sliding-window exact
              -- cumulative MILP (warm-started from current window order, early-stopping
              -- at a fixed point) for irreducible deep DAGs with M > 40.
              let winSize = 24
                  winStride = 12
                  -- Deterministic per-window work caps; never inject wall-clock non-determinism
                  winCfg =
                    solverCfg
                      { scTimeLimitMs = max 0 (scTimeLimitMs solverCfg),
                        scMaxMipNodes = Just (maybe 128 (\nCap -> max 32 (nCap `div` 2)) (scMaxMipNodes solverCfg)),
                        scMaxSimplexIters = Just (maybe 50000 (\iCap -> max 20000 (iCap `div` 4)) (scMaxSimplexIters solverCfg))
                      }
                  maxSweeps = max 1 (p2WindowSweeps p2Cfg)
                  fwdStarts = [0, winStride .. max 0 (m - 3)]
                  bwdStarts =
                    let topStart = max 0 (m - winSize)
                     in if topStart == 0
                          then [0]
                          else [topStart, topStart - winStride .. 0]
                  optWindow ordCur wStart =
                    let wEnd = min m (wStart + winSize)
                        prefix = take wStart ordCur
                        winIdxs = take (wEnd - wStart) (drop wStart ordCur)
                        suffix = drop wEnd ordCur
                        wLen = length winIdxs
                     in if wLen <= 2
                          then ordCur
                          else
                            let (globalPeak, _) = evalOrderMetrics ordCur globalBufs extraArr
                                preSet = IS.fromList prefix
                                postSet = IS.fromList suffix
                                g2l = IM.fromList (zip winIdxs [0 :: Int ..])
                                l2g = IM.fromList (zip [0 :: Int ..] winIdxs)
                                passThroughKiB =
                                  sum
                                    [ fromIntegral (mbSizeBytes b) / 1024.0
                                      | b <- globalBufs,
                                        Just prodG <- [mbProd b],
                                        IS.member prodG preSet,
                                        mbPinned b || any (`IS.member` postSet) (mbCons b)
                                    ]
                                localEdges =
                                  [ (lu, lv)
                                    | (u, v) <- edges,
                                      Just lu <- [IM.lookup u g2l],
                                      Just lv <- [IM.lookup v g2l]
                                  ]
                                localBufs =
                                  [ b'
                                    | b <- globalBufs,
                                      Just prodG <- [mbProd b],
                                      let consInWin = [lv | v <- mbCons b, Just lv <- [IM.lookup v g2l]],
                                      let consAfter = mbPinned b || any (`IS.member` postSet) (mbCons b),
                                      Just b' <-
                                        [ if IS.member prodG preSet
                                            then
                                              if not consAfter && not (null consInWin)
                                                then Just b {mbProd = Nothing, mbCons = consInWin, mbPinned = False}
                                                else Nothing
                                            else case IM.lookup prodG g2l of
                                              Just lu ->
                                                if consAfter || not (null consInWin)
                                                  then Just b {mbProd = Just lu, mbCons = consInWin, mbPinned = consAfter}
                                                  else Nothing
                                              Nothing -> Nothing
                                        ]
                                  ]
                                localExtra =
                                  IM.fromList
                                    [(li, IM.findWithDefault 0.0 (l2g IM.! li) extraArr) | li <- [0 .. wLen - 1]]
                                (curWinPeak, curWinReuse) = evalOrderMetrics [0 .. wLen - 1] localBufs localExtra
                             in -- Only invoke MILP on windows at or near the global peak-memory bottleneck;
                                -- optimizing windows strictly below globalPeak cannot reduce peak scratch!
                                if passThroughKiB + curWinPeak < globalPeak - 1.0e-6
                                  then ordCur
                                  else case solveMacroExactOrMilp (Just [0 .. wLen - 1]) winCfg wLen localEdges localBufs localExtra curWinPeak of
                                    Just newLocal ->
                                      let (newWinPeak, newWinReuse) = evalOrderMetrics newLocal localBufs localExtra
                                          better =
                                            newWinPeak < curWinPeak - 1.0e-6
                                              || (abs (newWinPeak - curWinPeak) <= 1.0e-6 && newWinReuse < curWinReuse)
                                       in if better
                                            then prefix <> map (l2g IM.!) newLocal <> suffix
                                            else ordCur
                                    Nothing -> ordCur
                  runSweeps sIdx ordCur
                    | sIdx >= maxSweeps = ordCur
                    | otherwise =
                        let starts = if even sIdx then fwdStarts else bwdStarts
                            ordNext = foldl' optWindow ordCur starts
                         in if ordNext == ordCur
                              then ordNext
                              else runSweeps (sIdx + 1) ordNext
                  finalOrd = runSweeps (0 :: Int) baseMacroIdxs
               in concatMap (\i -> snClusters (mArr IM.! i)) finalOrd
  where
    m = length macros

-- | Greedy minimum-peak-memory topological scheduler delegating directly to
-- 'buildClusterSchedGraph' and 'greedyMinPeakOrder' from
-- "Janus.Tensor.Compile.Schedule".
greedyMinPeakOrderMulti ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  [FusedCluster]
greedyMinPeakOrderMulti bufSz outputDigs aliases clusters =
  let g = buildClusterSchedGraph bufSz outputDigs aliases clusters
      order = greedyMinPeakOrder g
   in map (sgNodes g IM.!) order
