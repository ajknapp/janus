{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}

-- | Phase-2 Minimum-Peak-Memory Cluster Scheduling and 64-byte-aligned
-- linear-scan scratchpad packing.
--
-- Combines a 2-stage structural decomposition pre-pass with a cumulative
-- time-indexed HiGHS MILP:
--
-- 1. **Exact decomposition** (zero optimality loss, arbitrary @K@):
--      * Weakly connected components (including root-removed independent
--        branches), solved independently and ordered by decreasing
--        @(peak - outputBytes)@ (Sethi–Ullman / Liu 1987).
--      * Uncrossed sequential cut-vertex (checkpoint/layer) splitting so deep
--        multi-layer DAGs decompose into small independent per-layer MILPs.
-- 2. **Macro-node quotient contraction** (for irreducible components with
--    @K > 12@):
--      * Valley-preserving maximal chain contraction (splitting at strict
--        local-minimum bottlenecks; relaxed only if @K' > 20@).
--      * Identical-predecessor sibling fan-in contraction (only if @K' > 16@),
--        collapsing nested wide trees in @O(K log K)@.
-- 3. **Cumulative time-indexed HiGHS MILP** on the compact macro-node DAG
--    (@K' <= 40@), guarded by @min(milp, greedy, topo)@ so a timeout can never
--    regress below the greedy/topological baseline.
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
  ( SolverConfig (..),
    VarId,
    addBinaryVar,
    addContVar,
    addRowEq,
    addRowGe,
    addRowLe,
    runMILPBuilderWith,
    setVarHint,
    solveMILP,
    varBool,
    varValue,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Schedule (BufferSlot (..), align64)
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
    p2StripPackMaxIntervals :: !Int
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
      p2StripPackMaxIntervals = 24
    }

fastPhase2Config :: Phase2Config
fastPhase2Config =
  Phase2Config
    { p2ExactThreshold = 14,
      p2WindowSweeps = 1,
      p2EnableReuseTieBreak = True,
      p2EnableStripPackMilp = False,
      p2StripPackFragRatio = 1.10,
      p2StripPackMaxIntervals = 16
    }

aggressivePhase2Config :: Phase2Config
aggressivePhase2Config =
  Phase2Config
    { p2ExactThreshold = 32,
      p2WindowSweeps = 3,
      p2EnableReuseTieBreak = True,
      p2EnableStripPackMilp = True,
      p2StripPackFragRatio = 1.02,
      p2StripPackMaxIntervals = 32
    }

-- | Compute physical byte size (64-byte aligned) of a manifest buffer,
-- respecting any chosen non-default 'TensorLayout'.
physBufBytes ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int ->
  Int
physBufBytes layouts layoutDims dig nEl eB =
  let physEl = case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
        (Just lay, Just ds) -> layoutPhysicalSize ds lay
        _ -> nEl
   in align64 (physEl * eB)

packClusterOrderMultiWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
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
  Map.Map Digest Digest ->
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
  Map.Map Digest Digest ->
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
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Int ->
  IM.IntMap Int ->
  IM.IntMap Int
refineWavesMinPeak layouts layoutDims outputDigs aliases ordered maxW wave0 =
  let n = length ordered
      indexed = zip [0 :: Int ..] ordered
      resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      (_, dagEdges, _) = buildClusterGraph aliases ordered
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
          ( [ (cd, (physBufBytes layouts layoutDims cd nEl eB, [i], []))
              | (i, cl) <- indexed,
                (d, nEl, eB) <- clusterManifestOutputs cl,
                let cd = resolveA d,
                not (Set.member cd outputDigs)
            ]
              <> [ (cd, (0, [], [i]))
                   | (i, rSet) <- IM.toList readsByIdx,
                     cd <- Set.toList rSet,
                     not (Set.member cd outputDigs)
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
                    -- Find minimum by (peakW, totW) preserving leftmost tie-break (same as minimumBy on [lo..hi])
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
  Map.Map Digest Digest ->
  [FusedCluster] ->
  (Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packClusterOrderWithStepTime stepTime p2Cfg mSolverCfg layouts layoutDims outputDigs aliases ordered =
  let stepDeps =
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
      resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      physElems dig nEl =
        case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
          (Just lay, Just ds) -> layoutPhysicalSize ds lay
          _ -> nEl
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
                            pEl = physElems cd nEl
                            sz = align64 (pEl * eB)
                         in if Set.member cd outputDigs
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
                    Left (dig, nEl, eB) ->
                      (Map.insert dig (BufferSlot dig off sz nEl eB) sl, ex)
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

-- | Exact 2D offset strip-packing HiGHS MILP in 64-byte cache-line units.
-- Eliminates memory fragmentation on lifetime-overlapping buffers, warm-started
-- from the best heuristic placement and verified for zero pairwise overlap.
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
      stripCfg =
        solverCfg
          { scTimeLimitMs = min 100 (scTimeLimitMs solverCfg),
            scMipRelGap = 1.0e-3
          }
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
        pure offVars
      (offVarsMap, prob) = runMILPBuilderWith HighsMinimize buildStrip
   in case solveMILP stripCfg prob of
        Left _ -> Nothing
        Right sol ->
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

-- | Evaluate total byte-weighted buffer reuse distance
-- @sum_b size_b * (lastUse_b - def_b + 1)@ for a scheduled cluster order.
-- Smaller values keep produced buffers hotter in L1/L2/L3 cache.
evalByteReuseDistance ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Int
evalByteReuseDistance layouts layoutDims outputDigs aliases ordered =
  let stepDeps = [(idx, clusterDeps aliases cl) | (idx, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (idx, deps) -> foldl' (\m dep -> Map.insertWith max dep idx m) acc (Set.toList deps))
          Map.empty
          stepDeps
   in sum
        [ physBufBytes layouts layoutDims dig nEl eB * (Map.findWithDefault idx dig lastUseMap - idx + 1)
          | (idx, cl) <- zip [0 :: Int ..] ordered,
            (dig, nEl, eB) <- clusterManifestOutputs cl,
            not (Set.member dig outputDigs)
        ]

-- | Compute the theoretical lower-bound peak live scratchpad bytes across all
-- execution steps (zero fragmentation) for a scheduled cluster order.
evalTheoreticalLivePeakBytes ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Int
evalTheoreticalLivePeakBytes layouts layoutDims outputDigs aliases ordered =
  let stepDeps = [(idx, clusterDeps aliases cl) | (idx, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (idx, deps) -> foldl' (\m dep -> Map.insertWith max dep idx m) acc (Set.toList deps))
          Map.empty
          stepDeps
      resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      physElems dig nEl =
        case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
          (Just lay, Just ds) -> layoutPhysicalSize ds lay
          _ -> nEl
      canonMap =
        foldl'
          ( \acc (idx, cl) ->
              foldl'
                ( \m (dig, nEl, eB) ->
                    let cd = resolveA dig
                        endI = max idx (Map.findWithDefault idx cd lastUseMap)
                        sz = align64 (physElems cd nEl * eB)
                     in if Set.member cd outputDigs
                          then m
                          else Map.insertWith (\(d1, e1, s1) (d2, e2, s2) -> (min d1 d2, max e1 e2, max s1 s2)) cd (idx, endI, sz) m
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
  Map.Map Digest Digest -> -- ^ Zero-copy alias map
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
          (Set.singleton rootDig)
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
  Map.Map Digest Digest ->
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
  Map.Map Digest Digest ->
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

-- | Build producer map and directed cluster dependency edges @(srcIdx, dstIdx)@,
-- preserving both raw dependencies and WAW ordering along in-place aliased
-- chains (e.g. 'findInPlaceSTHandoffs' chaining @solveLower -> solveUpper@).
buildClusterGraph ::
  Map.Map Digest Digest ->
  [FusedCluster] ->
  (IM.IntMap [Int], [(Int, Int)], Map.Map Digest Int)
buildClusterGraph aliases clusters =
  let indexed = zip [0 :: Int ..] clusters
      resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      rawProdMap =
        Map.fromList
          [ (d, idx)
            | (idx, cl) <- indexed,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      canonProdMap =
        Map.fromList
          [ (resolveA d, idx)
            | (idx, cl) <- indexed,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      rawDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, cl) <- indexed,
            rawDep <- Set.toList (clusterRawDeps Map.empty cl),
            Just srcIdx <- [Map.lookup rawDep rawProdMap],
            srcIdx < dstIdx
        ]
      canonDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, cl) <- indexed,
            depDig <- Set.toList (clusterDeps aliases cl),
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
                      | (idx, cl) <- indexed,
                        (d, _, _) <- clusterManifestOutputs cl
                    ],
              length idxs >= 2
          ]
      uniqEdges = Set.toList (Set.fromList (rawDepEdges <> canonDepEdges <> wawEdges))
      outAdj =
        foldl' (\m (u, v) -> IM.insertWith (++) u [v] m) IM.empty uniqEdges
   in (outAdj, uniqEdges, rawProdMap)

-- | Deterministic topological sort (preserving Phase-1 order on ties).
topoSortDeterministic :: Map.Map Digest Digest -> [FusedCluster] -> [FusedCluster]
topoSortDeterministic aliases clusters =
  let k = length clusters
      clArr = IM.fromList (zip [0 ..] clusters)
      (outAdj, edges, _) = buildClusterGraph aliases clusters
      inDeg0 =
        foldl'
          (\m (_, v) -> IM.insertWith (+) v (1 :: Int) m)
          (IM.fromList [(i, 0) | i <- [0 .. k - 1]])
          edges
      ready0 = [i | i <- [0 .. k - 1], IM.findWithDefault 0 i inDeg0 == 0]
      go [] _ acc = reverse acc
      go (u : rest) inDeg acc =
        let kids = IM.findWithDefault [] u outAdj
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
  Map.Map Digest Digest ->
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
    bufSz = physBufBytes layouts layoutDims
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
  Map.Map Digest Digest ->
  [FusedCluster] ->
  [FusedCluster] ->
  Bool
isValidTopoOrder aliases clusters candidate
  | length candidate /= length clusters = False
  | otherwise =
      let (_, edges, _) = buildClusterGraph aliases clusters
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
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [FusedCluster] ->
  (Int, Int)
evalStepPeakBytes bufSz outputDigs aliases extConsumed ordered =
  let k = length ordered
      stepDeps = [(i, clusterDeps aliases cl) | (i, cl) <- zip [0 :: Int ..] ordered]
      lastUseMap =
        foldl'
          (\acc (i, deps) -> foldl' (\m dep -> Map.insertWith max dep i m) acc (Set.toList deps))
          Map.empty
          stepDeps
      outsWithLifetime =
        [ ( i,
            if Set.member d extConsumed
              then k - 1
              else Map.findWithDefault i d lastUseMap,
            bufSz d nEl eB,
            Set.member d extConsumed
          )
          | (i, cl) <- zip [0 :: Int ..] ordered,
            (d, nEl, eB) <- clusterManifestOutputs cl,
            not (Set.member d outputDigs)
        ]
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
computeReachability :: Int -> IM.IntMap [Int] -> IM.IntMap IS.IntSet
computeReachability k adj =
  IM.fromList [(c, reachFrom c) | c <- [0 .. k - 1]]
  where
    reachFrom start =
      let go [] visited = visited
          go (x : xs) visited =
            let nxt = [y | y <- IM.findWithDefault [] x adj, not (IS.member y visited)]
             in go (nxt <> xs) (foldl' (flip IS.insert) visited nxt)
       in go (IM.findWithDefault [] start adj) IS.empty

-- | Recursive exact decomposition (Pass A1/A2/A3: WCCs, root-removed WCCs,
-- shared-source-removed WCCs; Pass B: uncrossed sequential cut-vertex
-- splitting) followed by Pass C/D (macro-node contraction + cumulative or
-- sliding-window HiGHS MILP).
orderSubgraph ::
  Phase2Config ->
  (Digest -> Int -> Int -> Int) ->
  SolverConfig ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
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
          cutOutDigs = Set.fromList [d | (d, _, _) <- clusterManifestOutputs cutCl]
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
    clArr = IM.fromList (zip [0 :: Int ..] clusters)
    (outAdj, edges, _) = buildClusterGraph aliases clusters
    inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty edges
    wccs = weaklyConnectedComponents [0 .. k - 1] edges
    sinks = [i | i <- [0 .. k - 1], null (IM.findWithDefault [] i outAdj)]
    sources = [i | i <- [0 .. k - 1], null (IM.findWithDefault [] i inAdj)]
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
    outBytesOfCl cl =
      sum
        [ bufSz d nEl eB
          | (d, nEl, eB) <- clusterManifestOutputs cl,
            not (Set.member d outputDigs)
        ]
    srcOutBytes = case sources of
      [s] -> outBytesOfCl (clArr IM.! s)
      _ -> 0
    maxCompEstBytes =
      foldl'
        max
        0
        [ foldl' max 0 [outBytesOfCl (clArr IM.! i) | i <- comp]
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
  Map.Map Digest Digest ->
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
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [FusedCluster] ->
  [SchedNode]
buildInitialMacroNodes bufSz outputDigs aliases extConsumed clusters =
  let allDeps = Set.unions (extConsumed : map (clusterDeps aliases) clusters)
   in [mkSchedNode bufSz outputDigs aliases allDeps [cl] | cl <- clusters]

-- | Build dependency graph over macro-nodes: @(outAdj, inAdj, uniqEdges, extDigsOfNode)@.
buildMacroGraph ::
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [SchedNode] ->
  (IM.IntMap [Int], IM.IntMap [Int], [(Int, Int)], IM.IntMap (Set.Set Digest))
buildMacroGraph aliases extConsumed nodes =
  let indexed = zip [0 :: Int ..] nodes
      resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      rawProdMap =
        Map.fromList
          [ (d, idx)
            | (idx, nd) <- indexed,
              cl <- snClusters nd,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      canonProdMap =
        Map.fromList
          [ (resolveA d, idx)
            | (idx, nd) <- indexed,
              cl <- snClusters nd,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      depsOf nd = Set.unions (map (clusterDeps aliases) (snClusters nd))
      rawDepsOf nd = Set.unions (map (clusterRawDeps Map.empty) (snClusters nd))
      rawDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, nd) <- indexed,
            rawDep <- Set.toList (rawDepsOf nd),
            Just srcIdx <- [Map.lookup rawDep rawProdMap],
            srcIdx < dstIdx
        ]
      canonDepEdges =
        [ (srcIdx, dstIdx)
          | (dstIdx, nd) <- indexed,
            depDig <- Set.toList (depsOf nd),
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
                      | (idx, nd) <- indexed,
                        cl <- snClusters nd,
                        (d, _, _) <- clusterManifestOutputs cl
                    ],
              length idxs >= 2
          ]
      uniqEdges = Set.toList (Set.fromList [(u, v) | (u, v) <- rawDepEdges <> canonDepEdges <> wawEdges, u /= v])
      outAdj = foldl' (\m (u, v) -> IM.insertWith (++) u [v] m) IM.empty uniqEdges
      inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty uniqEdges
      -- External digests consumed outside each macro-node i
      extFor i =
        Set.unions $
          extConsumed
            : [ depsOf (nodes !! j)
                | j <- IM.findWithDefault [] i outAdj
              ]
      extMap = IM.fromList [(i, extFor i) | (i, _) <- indexed]
   in (outAdj, inAdj, uniqEdges, extMap)

-- | Recompute accurate 'snOutBytes' / 'snInternalPeak' / 'snExtraAtExec' for
-- every macro-node given its current external consumers.
refreshMacroNodes ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [SchedNode] ->
  [SchedNode]
refreshMacroNodes bufSz outputDigs aliases extConsumed nodes =
  let (_, _, _, extMap) = buildMacroGraph aliases extConsumed nodes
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
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [SchedNode] ->
  [SchedNode]
contractMacroGraph exactThresh bufSz outputDigs aliases extConsumed =
  refreshMacroNodes bufSz outputDigs aliases extConsumed
    . loopSibling
    . loopRelaxedChains
    . loopValleyChains
  where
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
          nArr = IM.fromList (zip [0 :: Int ..] refreshed)
          (outAdj, inAdj, edges, extMap) = buildMacroGraph aliases extConsumed refreshed
          candidates =
            [ (valleyDepth, u, v)
              | (u, v) <- edges,
                IM.findWithDefault [] u outAdj == [v],
                IM.findWithDefault [] v inAdj == [u],
                let uOuts =
                      Set.fromList
                        [ d
                          | cl <- snClusters (nArr IM.! u),
                            (d, _, _) <- clusterManifestOutputs cl,
                            not (Set.member d outputDigs)
                        ],
                Set.null (Set.intersection uOuts extConsumed),
                let inBytesU = sum [snOutBytes (nArr IM.! p) | p <- IM.findWithDefault [] u inAdj],
                let outU = snOutBytes (nArr IM.! u),
                let outV = snOutBytes (nArr IM.! v),
                let isStrictValley = not (null (IM.findWithDefault [] u inAdj)) && outU < min inBytesU outV,
                not (respectValleys && isStrictValley),
                let valleyDepth = if isStrictValley then min inBytesU outV - outU else 0
            ]
       in case sortOn (\(d, u, v) -> (d, u, v)) candidates of
            [] -> Nothing
            ((_, u, v) : _) ->
              let extUV = Set.union (IM.findWithDefault extConsumed v extMap) extConsumed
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
          nArr = IM.fromList (zip [0 :: Int ..] refreshed)
          (outAdj, inAdj, _, extMap) = buildMacroGraph aliases extConsumed refreshed
          groups =
            Map.fromListWith
              (<>)
              [ ((j, sortOn id (IM.findWithDefault [] p inAdj)), [p])
                | p <- [0 .. length refreshed - 1],
                  [j] <- [IM.findWithDefault [] p outAdj]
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
                      (extConsumed : [IM.findWithDefault extConsumed p extMap | p <- sibs])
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
-- returning @Just orderedLocalIdxs@ if HiGHS finds a valid permutation with
-- peak @<= upperBoundKiB@.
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
      let outAdj = foldl' (\mp (u, v) -> IM.insertWith (++) u [v] mp) IM.empty edges
          inAdj = foldl' (\mp (u, v) -> IM.insertWith (++) v [u] mp) IM.empty edges
          descMap = computeReachability n outAdj
          ancMap = computeReachability n inAdj
          estOf c = IS.size (ancMap IM.! c)
          lstOf c = n - 1 - IS.size (descMap IM.! c)
          reducedEdges =
            [ (u, v)
              | (u, v) <- edges,
                not (any (\w -> IS.member v (descMap IM.! w)) (IM.findWithDefault [] u outAdj))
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
                    let pTerm :: Int -> Int -> ([(VarId, Double)], Double)
                        pTerm c t
                          | t < estOf c = ([], 0.0)
                          | t >= lstOf c = ([], 1.0)
                          | otherwise = ([(pVars Map.! (c, t), 1.0)], 0.0)
                        prodTerm :: Maybe Int -> Int -> ([(VarId, Double)], Double)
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
                    -- Peak variable P (KiB)
                    peakVar <- addContVar 0.0 (upperBoundKiB + 1.0e-3) 1.0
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
                      forM_ [prodEst (mbProd b) .. maxLst] $ \t ->
                        case Map.lookup (mbId b, t) liveMap of
                          Nothing -> pure ()
                          Just lVar ->
                            forM_ (mbCons b) $ \v ->
                              when (t <= lstOf v) $ do
                                let (diffTs, diffCst) = subExpr (prodTerm (mbProd b) t) (pTerm v (t - 1))
                                    (negTs, _) = scaleTerms (-1.0) (diffTs, diffCst)
                                addRowGe ((lVar, 1.0) : negTs) diffCst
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
                    pure (pVars, estOf, lstOf)
                  ((pMap, estFn, lstFn), prob) = runMILPBuilderWith HighsMinimize buildSchedule
               in case solveMILP solverCfg prob of
                    Left _ -> Nothing
                    Right sol ->
                      let pVal c t
                            | t < estFn c = False
                            | t >= lstFn c = True
                            | otherwise = varBool sol (pMap Map.! (c, t))
                          stepOf c =
                            case [t | t <- [estFn c .. lstFn c], pVal c t] of
                              (t : _) -> t
                              [] -> lstFn c
                          stepPairs = [(stepOf c, c) | c <- [0 .. n - 1]]
                          distinctSteps = IS.size (IS.fromList (map fst stepPairs))
                       in if distinctSteps == n
                            then Just (map snd (sortOn fst stepPairs))
                            else Nothing

-- | Solve the cumulative time-indexed minimum-peak-memory MILP over macro-nodes
-- (for @M <= 40@; Pass D sliding-window exact MILP for @M > 40@) and flatten
-- to '[FusedCluster]'.
solveMacroSchedule ::
  Phase2Config ->
  (Digest -> Int -> Int -> Int) ->
  SolverConfig ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [SchedNode] ->
  [FusedCluster]
solveMacroSchedule p2Cfg bufSz solverCfg outputDigs aliases extConsumed macros
  | m <= 1 = concatMap snClusters macros
  | otherwise =
      let mArr = IM.fromList (zip [0 :: Int ..] macros)
          (_, _, edges, _) = buildMacroGraph aliases extConsumed macros
          consumersByDig =
            foldl'
              ( \acc (idx, nd) ->
                  let deps = Set.unions (map (clusterDeps aliases) (snClusters nd))
                   in foldl' (\mp d -> Map.insertWith (++) d [idx] mp) acc (Set.toList deps)
              )
              Map.empty
              (zip [0 :: Int ..] macros)
          globalBufs =
            [ MacroBuf
                { mbId = bid,
                  mbProd = Just prodIdx,
                  mbCons = consIdxs,
                  mbPinned = isPinned,
                  mbSizeBytes = bufSz dig nEl eB
                }
              | (bid, (dig, prodIdx, nEl, eB)) <-
                  zip
                    [0 :: Int ..]
                    [ (d, pIdx, nEl, eB)
                      | (pIdx, nd) <- zip [0 :: Int ..] macros,
                        cl <- snClusters nd,
                        (d, nEl, eB) <- clusterManifestOutputs cl,
                        not (Set.member d outputDigs)
                    ],
                let consIdxs =
                      IS.toList $
                        IS.delete prodIdx $
                          IS.fromList (Map.findWithDefault [] dig consumersByDig),
                let isPinned = Set.member dig extConsumed,
                isPinned || not (null consIdxs)
            ]
          extraArr =
            IM.fromList
              [(i, fromIntegral (snExtraAtExec (mArr IM.! i)) :: Double) | i <- [0 .. m - 1]]
          baseMacroIdxs = greedyMacroOrderIdxs macros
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
       in if m <= 40
            then
              let (basePeak, _) = evalOrderMetrics baseMacroIdxs globalBufs extraArr
                  chosen =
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
                  winCfg = solverCfg {scTimeLimitMs = min (scTimeLimitMs solverCfg) (min 80 (max 25 (scTimeLimitMs solverCfg `div` 4)))}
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
                                  else case solveMacroMilpCore enableReuse (Just [0 .. wLen - 1]) winCfg wLen localEdges localBufs localExtra curWinPeak of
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
    greedyMacroOrderIdxs ns =
      let n = length ns
          nArr = IM.fromList (zip [0 :: Int ..] ns)
          (outAdj, inAdj, edges, _) = buildMacroGraph aliases extConsumed ns
          inDeg0 =
            foldl'
              (\mp (_, v) -> IM.insertWith (+) v (1 :: Int) mp)
              (IM.fromList [(i, 0) | i <- [0 .. n - 1]])
              edges
          remUse0 = foldl' (\mp (u, _) -> IM.insertWith (+) u (1 :: Int) mp) IM.empty edges
          ready0 = [i | i <- [0 .. n - 1], IM.findWithDefault 0 i inDeg0 == 0]
          go [] _ _ acc = reverse acc
          go ready inDeg remUse acc =
            let scoreOf c =
                  let nd = nArr IM.! c
                      freed =
                        sum
                          [ snOutBytes (nArr IM.! p)
                            | p <- IM.findWithDefault [] c inAdj,
                              IM.findWithDefault 0 p remUse == 1
                          ]
                   in (snOutBytes nd - freed, snExtraAtExec nd, c)
                best = minimumBy (comparing scoreOf) ready
                remReady = filter (/= best) ready
                remUse' =
                  foldl' (\mp p -> IM.adjust (\x -> x - 1) p mp) remUse (IM.findWithDefault [] best inAdj)
                (inDeg', newly) =
                  foldl'
                    ( \(mp, r) v ->
                        let d = IM.findWithDefault 0 v mp - 1
                         in (IM.insert v d mp, if d == 0 then v : r else r)
                    )
                    (inDeg, [])
                    (IM.findWithDefault [] best outAdj)
             in go (remReady <> newly) inDeg' remUse' (best : acc)
       in go ready0 inDeg0 remUse0 []

-- | Greedy minimum-peak-memory topological scheduler (O(K^2), used as baseline
-- guard and initial order for Pass D sliding-window MILP).
greedyMinPeakOrderMulti ::
  (Digest -> Int -> Int -> Int) ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  [FusedCluster]
greedyMinPeakOrderMulti bufSz outputDigs aliases clusters =
  let k = length clusters
      clArr = IM.fromList (zip [0 ..] clusters)
      (outAdj, edges, _) = buildClusterGraph aliases clusters
      inDeg0 =
        foldl'
          (\m (_, v) -> IM.insertWith (+) v (1 :: Int) m)
          (IM.fromList [(i, 0) | i <- [0 .. k - 1]])
          edges
      outBytesOf i =
        sum
          [ bufSz d nEl eB
            | (d, nEl, eB) <- clusterManifestOutputs (clArr IM.! i),
              not (Set.member d outputDigs)
          ]
      -- Remaining consumer count per cluster output
      remUse0 =
        foldl'
          (\m (u, _) -> IM.insertWith (+) u (1 :: Int) m)
          IM.empty
          edges
      inAdj =
        foldl'
          (\m (u, v) -> IM.insertWith (++) v [u] m)
          IM.empty
          edges
      ready0 = [i | i <- [0 .. k - 1], IM.findWithDefault 0 i inDeg0 == 0]
      go [] _ _ acc = reverse acc
      go ready inDeg remUse acc =
        -- Score each ready cluster by net delta in live memory (preferring ones that free large inputs!)
        let deltaOf c =
              let freed =
                    sum
                      [ outBytesOf p
                        | p <- IM.findWithDefault [] c inAdj,
                          IM.findWithDefault 0 p remUse == 1
                      ]
               in (outBytesOf c - freed, clusterExtraScratchBytes (clArr IM.! c), clusterId (clArr IM.! c))
            best = minimumBy (comparing deltaOf) ready
            remReady = filter (/= best) ready
            remUse' =
              foldl'
                (\m p -> IM.adjust (\x -> x - 1) p m)
                remUse
                (IM.findWithDefault [] best inAdj)
            (inDeg', newly) =
              foldl'
                ( \(m, r) v ->
                    let d = IM.findWithDefault 0 v m - 1
                     in (IM.insert v d m, if d == 0 then v : r else r)
                )
                (inDeg, [])
                (IM.findWithDefault [] best outAdj)
         in go (remReady <> newly) inDeg' remUse' ((clArr IM.! best) : acc)
   in go ready0 inDeg0 remUse0 []
