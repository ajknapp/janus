{-# LANGUAGE DerivingStrategies #-}

-- | Checkmate-style macro-block activation checkpointing and rematerialization
-- (inspired by Jain et al., MLSys 2020) via HiGHS MILP.
--
-- When 'ilpMemoryBudgetBytes' is set in 'ILPConfig' and the Phase-2 scheduled
-- scratchpad size exceeds the budget, this pass chooses an optimal subset of
-- pure clusters to discard and rematerialize later (e.g., recomputing forward
-- activations during a reverse-mode AD backward pass) while minimizing total
-- recomputation work.
--
-- Because rematerialized clusters may execute more than once with disjoint
-- scratchpad lifetimes, this module emits per-step active slot tables
-- ('cpStepSlots') requiring zero AST rewriting of 'FusedCluster's.
module Janus.Tensor.Compile.ILP.Remat
  ( RematResult (..),
    packStepSlots,
    packStepSlotsWithLayouts,
    rematerializeForBudget,
    rematerializeForBudgetWithLayouts,
    rematerializeForBudgetWithWork,
  )
where

import Control.Monad (forM_, when)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (minimumBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import Janus.CBits.HiGHS (HighsSense (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster,
    clusterApproxWork,
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterIsPureForRemat,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.ILP.Schedule (packIntervalsWith)
import Janus.Tensor.Compile.ILP.Solver
  ( SolverConfig,
    addBinaryVar,
    addContVar,
    addRowLe,
    runMILPBuilderWith,
    solveMILP,
    varBool,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Schedule (BufferSlot (..), align64)
import Janus.Tensor.IR (Digest)

-- | Result of Checkmate-style rematerialization and per-step interval packing.
data RematResult = RematResult
  { rrClusters :: ![FusedCluster],
    rrStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    rrFallbackSlots :: !(Map.Map Digest BufferSlot),
    rrExtraOffsets :: !(IM.IntMap Int),
    rrScratchBytes :: !Int,
    rrNumRemats :: !Int
  }

physElemsOf ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int
physElemsOf layouts layoutDims dig nEl =
  case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
    (Just lay, Just ds) -> layoutPhysicalSize ds lay
    _ -> nEl

-- | Pack a multi-occurrence execution trace of clusters into 64-byte-aligned
-- scratchpad slots, returning @(stepSlots, fallbackSlots, totalScratchBytes)@.
packStepSlots ::
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, Int)
packStepSlots outputDigs aliases trace =
  let (ss, fb, _, total) = packStepSlotsWithLayouts Map.empty Map.empty outputDigs aliases trace
   in (ss, fb, total)

-- | Layout-aware variant of 'packStepSlots' that sizes every manifest buffer
-- using 'layoutPhysicalSize' AND packs transient per-step workspaces
-- ('clusterExtraScratchBytes') alongside intermediate slots.
packStepSlotsWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace =
  let stepWalk (nextOcc, activeDig, occMeta, readMap, writeMap, lastUse) (t, cl) =
        let deps = Set.toList (clusterDeps aliases cl)
            readsHere =
              [ (d, oid)
                | d <- deps,
                  not (Set.member d outputDigs),
                  Just oid <- [Map.lookup d activeDig]
              ]
            lastUse' =
              foldl' (\m (_, oid) -> IM.insertWith max oid t m) lastUse readsHere
            outs =
              [ (d, physElemsOf layouts layoutDims d nEl, eB)
                | (d, nEl, eB) <- clusterManifestOutputs cl,
                  not (Set.member d outputDigs)
              ]
            (nextOcc', activeDig', occMeta', writesHere, lastUse'') =
              foldl'
                ( \(oid, act, meta, ws, lu) (d, nEl, eB) ->
                    let sz = align64 (nEl * eB)
                     in ( oid + 1,
                          Map.insert d oid act,
                          IM.insert oid (t, d, sz, nEl, eB) meta,
                          (d, oid) : ws,
                          IM.insert oid t lu
                        )
                )
                (nextOcc, activeDig, occMeta, [], lastUse')
                outs
         in ( nextOcc',
              activeDig',
              occMeta',
              IM.insert t readsHere readMap,
              IM.insert t writesHere writeMap,
              lastUse''
            )
      (_, _, occMetaFinal, readMapFinal, writeMapFinal, lastUseFinal) =
        foldl'
          stepWalk
          (0 :: Int, Map.empty, IM.empty, IM.empty, IM.empty, IM.empty)
          (zip [0 :: Int ..] trace)

      -- Pass 2: Unified 64-byte-aligned 4-heuristic interval packing portfolio
      -- over occurrences + per-step extra workspaces (matching Phase-2 Schedule.hs)
      occIntervals =
        [ (defS, IM.findWithDefault defS oid lastUseFinal, Left (oid, dig, nEl, eB), sz)
          | (oid, (defS, dig, sz, nEl, eB)) <- IM.toList occMetaFinal
        ]
      extraIntervals =
        [ (t, t, Right t, align64 exB)
          | (t, cl) <- zip [0 :: Int ..] trace,
            let exB = clusterExtraScratchBytes cl,
            exB > 0
        ]
      rawIntervals = zip [0 :: Int ..] (occIntervals <> extraIntervals)
      ordDef = sortOn (\(_, (d, _, _, sz)) -> (d, Down sz)) rawIntervals
      ordSize = sortOn (\(_, (d, _, _, sz)) -> (Down sz, d)) rawIntervals
      ordArea = sortOn (\(_, (d, e, _, sz)) -> (Down (sz * (e - d + 1)), Down sz, d)) rawIntervals
      hCands =
        [ packIntervalsWith False ordDef,
          packIntervalsWith True ordDef,
          packIntervalsWith False ordSize,
          packIntervalsWith False ordArea
        ]
      (bestOffMap, totalPeak) = minimumBy (comparing snd) hCands
      (occSlotMap, extraMap) =
        foldl'
          ( \(acc, ex) (iid, (_, _, tag, sz)) ->
              let off = IM.findWithDefault 0 iid bestOffMap
               in case tag of
                    Left (oid, dig, nEl, eB) ->
                      let slot =
                            BufferSlot
                              { bsDigest = dig,
                                bsOffsetBytes = off,
                                bsSizeBytes = sz,
                                bsNumElems = nEl,
                                bsElemBytes = eB
                              }
                       in (IM.insert oid slot acc, ex)
                    Right stepIdx ->
                      (acc, IM.insert stepIdx off ex)
          )
          (IM.empty, IM.empty)
          rawIntervals
      totalScratch = align64 totalPeak

      -- Pass 3: Build per-step active slot map (reads + writes for step t)
      stepSlots =
        IM.fromList
          [ ( t,
              Map.fromList
                ( [ (d, occSlotMap IM.! oid)
                    | (d, oid) <- IM.findWithDefault [] t readMapFinal
                  ]
                    <> [ (d, occSlotMap IM.! oid)
                         | (d, oid) <- IM.findWithDefault [] t writeMapFinal
                       ]
                )
            )
            | t <- [0 .. length trace - 1]
          ]
      fallbackSlots =
        Map.fromList
          [ (d, occSlotMap IM.! oid)
            | (oid, (_, d, _, _, _)) <- IM.toList occMetaFinal
          ]
   in (stepSlots, fallbackSlots, extraMap, totalScratch)

-- | Apply Checkmate-style activation checkpointing / rematerialization when
-- @curScratchBytes > budgetBytes@.
rematerializeForBudget ::
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeForBudget = rematerializeForBudgetWithLayouts Map.empty Map.empty

-- | Layout-aware variant of 'rematerializeForBudget'.
rematerializeForBudgetWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int -> -- ^ Target scratchpad memory budget in bytes
  Set.Set Digest -> -- ^ Caller-owned direct-write output digests
  Map.Map Digest Digest -> -- ^ Zero-copy alias map
  [FusedCluster] -> -- ^ Phase-2 topologically ordered clusters
  Int -> -- ^ Current scratchpad bytes without rematerialization
  Maybe RematResult
rematerializeForBudgetWithLayouts = rematerializeForBudgetWithWork IM.empty

-- | Layout- and Phase-1-work-aware Checkmate rematerialization. Uses exact
-- Phase-1 FLOP/work estimates (keyed by 'clusterId') when available and models
-- per-stage transient workspaces @extraKiB(t)@ instead of subtracting a global
-- worst-case workspace from every stage.
rematerializeForBudgetWithWork ::
  IM.IntMap Double -> -- ^ Phase-1 per-cluster work estimates (keyed by clusterId)
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int -> -- ^ Target scratchpad memory budget in bytes
  Set.Set Digest -> -- ^ Caller-owned direct-write output digests
  Map.Map Digest Digest -> -- ^ Zero-copy alias map
  [FusedCluster] -> -- ^ Phase-2 topologically ordered clusters
  Int -> -- ^ Current scratchpad bytes without rematerialization
  Maybe RematResult
rematerializeForBudgetWithWork workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters curScratchBytes
  | curScratchBytes <= budgetBytes = Nothing
  | k <= 3 = Nothing
  | otherwise =
      let mTrace =
            if k <= 32
              then solveCheckmateMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters
              else Just (greedyRematTrace layouts layoutDims budgetBytes outputDigs aliases clusters)
       in case mTrace of
            Nothing -> Nothing
            Just trace
              | length trace <= k -> Nothing
              | otherwise ->
                  let (stepSlots, fallbackSlots, extraOffs, newScratch) =
                        packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace
                   in if newScratch < curScratchBytes
                        then
                          Just
                            RematResult
                              { rrClusters = trace,
                                rrStepSlots = stepSlots,
                                rrFallbackSlots = fallbackSlots,
                                rrExtraOffsets = extraOffs,
                                rrScratchBytes = newScratch,
                                rrNumRemats = length trace - k
                              }
                        else Nothing
  where
    k = length clusters

-- | Exact Checkmate MILP (for @K <= 32@) deciding which pure clusters to
-- checkpoint (@S_{t,i}@) vs. rematerialize (@R_{t,i}@) at each stage @t@ to
-- satisfy @budgetBytes@ while minimizing total recomputation work.
solveCheckmateMilp ::
  IM.IntMap Double ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Maybe [FusedCluster]
solveCheckmateMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters =
  let k = length clusters
      clArr = IM.fromList (zip [0 :: Int ..] clusters)
      prodMap =
        Map.fromList
          [ (d, i)
            | (i, cl) <- zip [0 :: Int ..] clusters,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      -- Predecessor cluster indices whose scratchpad buffers are read by j
      predsOf j =
        IS.toList $
          IS.fromList
            [ p
              | depDig <- Set.toList (clusterDeps aliases (clArr IM.! j)),
                not (Set.member depDig outputDigs),
                Just p <- [Map.lookup depDig prodMap],
                p < j
            ]
      edges = [(p, j) | j <- [0 .. k - 1], p <- predsOf j]
      outBytesOf i =
        sum
          [ align64 (physElemsOf layouts layoutDims d nEl * eB)
            | (d, nEl, eB) <- clusterManifestOutputs (clArr IM.! i),
              not (Set.member d outputDigs)
          ]
      writesCallerOut i =
        any (\(d, _, _) -> Set.member d outputDigs) (clusterManifestOutputs (clArr IM.! i))
      canRemat i =
        clusterIsPureForRemat (clArr IM.! i) && not (writesCallerOut i) && outBytesOf i > 0
      workOf i =
        let cl = clArr IM.! i
            fallbackW = clusterApproxWork cl
         in max 1.0 (IM.findWithDefault fallbackW (clusterId cl) workMap)
      budgetKiB = fromIntegral budgetBytes / 1024.0
      stageExtraKiB i = fromIntegral (clusterExtraScratchBytes (clArr IM.! i)) / 1024.0
      -- Slack penalty exceeds total recomputation work so HiGHS strictly
      -- prioritizes meeting the memory budget while staying well-conditioned.
      slackPenalty = 100.0 * max 1.0 (sum [workOf i | i <- [0 .. k - 1]])

      buildCheckmate = do
        -- R_{t, i} in {0, 1} for i < t (cluster i rematerialized during stage t);
        -- R_{t, t} == 1 is implicit constant.
        rVars <-
          fmap Map.fromList $
            sequence
              [ do
                  v <- addBinaryVar (workOf i)
                  pure ((t, i), v)
                | t <- [1 .. k - 1],
                  i <- [0 .. t - 1],
                  canRemat i
              ]
        -- S_{t, i} in {0, 1} for i < t (cluster i checkpointed entering stage t)
        sVars <-
          fmap Map.fromList $
            sequence
              [ do
                  v <- addBinaryVar 0.0
                  pure ((t, i), v)
                | t <- [1 .. k - 1],
                  i <- [0 .. t - 1]
              ]
        -- Soft budget-violation slack (KiB) guarantees feasibility even if
        -- budgetBytes is below the physical minimum peak of the graph.
        slackVar <- addContVar 0.0 1.0e15 slackPenalty

        let rTerms t i
              | i == t = ([], 1.0 :: Double)
              | otherwise = case Map.lookup (t, i) rVars of
                  Just v -> ([(v, 1.0)], 0.0)
                  Nothing -> ([], 0.0)
            sTerms t i
              | i >= t || t <= 0 = ([], 0.0 :: Double)
              | otherwise = case Map.lookup (t, i) sVars of
                  Just v -> ([(v, 1.0)], 0.0)
                  Nothing -> ([], 0.0)

        -- 1. Never both store and rematerialize the same cluster at stage t:
        --    S_{t, i} + R_{t, i} <= 1
        forM_ [1 .. k - 1] $ \t ->
          forM_ [0 .. t - 1] $ \i ->
            case (Map.lookup (t, i) sVars, Map.lookup (t, i) rVars) of
              (Just sv, Just rv) -> addRowLe [(sv, 1.0), (rv, 1.0)] 1.0
              _ -> pure ()

        -- 2. Checkpoint persistence: S_{t+1, i} <= S_{t, i} + R_{t, i}
        forM_ [0 .. k - 2] $ \t ->
          forM_ [0 .. t] $ \i ->
            case Map.lookup (t + 1, i) sVars of
              Nothing -> pure ()
              Just sNext ->
                let (stTs, stC) = sTerms t i
                    (rtTs, rtC) = rTerms t i
                    rhs = stC + rtC
                    negTs = [(v, -c) | (v, c) <- stTs <> rtTs]
                 in addRowLe ((sNext, 1.0) : negTs) rhs

        -- 3. Dependency availability: for every edge (i, j) and stage t >= j,
        --    R_{t, j} <= S_{t, i} + R_{t, i}
        forM_ edges $ \(i, j) ->
          forM_ [j .. k - 1] $ \t ->
            let (rjTs, rjC) = rTerms t j
                (siTs, siC) = sTerms t i
                (riTs, riC) = rTerms t i
             in when (not (null rjTs) || rjC > 0.0) $
                  let lhs = rjTs <> [(v, -c) | (v, c) <- siTs <> riTs]
                      rhs = siC + riC - rjC
                   in when (not (null lhs)) $
                        addRowLe lhs rhs

        -- 4. Stage memory budget constraint (per-stage transient workspace extraKiB(t)):
        --    sum_{i < t} sz_i * S_{t, i} + sum_{i < t} (sz_i + max(0, extra_i - extra_t)) * R_{t, i}
        --    - slack <= budgetKiB - selfKiB(t) - extraKiB(t)
        forM_ [0 .. k - 1] $ \t -> do
          let exT = stageExtraKiB t
              sContribs =
                [ (sv, fromIntegral (outBytesOf i) / 1024.0)
                  | i <- [0 .. t - 1],
                    outBytesOf i > 0,
                    Just sv <- [Map.lookup (t, i) sVars]
                ]
              rContribs =
                [ (rv, fromIntegral (outBytesOf i) / 1024.0 + max 0.0 (stageExtraKiB i - exT))
                  | i <- [0 .. t - 1],
                    outBytesOf i > 0,
                    Just rv <- [Map.lookup (t, i) rVars]
                ]
              selfKiB = fromIntegral (outBytesOf t) / 1024.0
          addRowLe ((slackVar, -1.0) : sContribs <> rContribs) (budgetKiB - selfKiB - exT)

        pure rVars

      (rMap, prob) = runMILPBuilderWith HighsMinimize buildCheckmate
   in case solveMILP solverCfg prob of
        Left _ -> Nothing
        Right sol ->
          let stageExecs t =
                [ clArr IM.! i
                  | i <- [0 .. t - 1],
                    Just rv <- [Map.lookup (t, i) rMap],
                    varBool sol rv
                ]
                  <> [clArr IM.! t]
           in Just (concatMap stageExecs [0 .. k - 1])

-- | Greedy checkpoint-dropping rematerialization fallback for large graphs
-- (@K > 32@): repeatedly picks the largest pure activation live across the peak
-- step whose next consumer is far ahead and whose minimal recomputation cone
-- fits, inserting its recomputation immediately before that consumer.
greedyRematTrace ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Int ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  [FusedCluster]
greedyRematTrace layouts layoutDims budgetBytes outputDigs aliases clusters0 =
  go (0 :: Int) clusters0
  where
    maxIters = 16
    go iter trace
      | iter >= maxIters = trace
      | otherwise =
          let (_, _, _, curScratch) = packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace
           in if curScratch <= budgetBytes
                then trace
                else case tryDropOne trace curScratch of
                  Nothing -> trace
                  Just trace' -> go (iter + 1) trace'

    tryDropOne trace curScratch =
      let n = length trace
          clArr = IM.fromList (zip [0 :: Int ..] trace)
          readsAt t = Set.difference (clusterDeps aliases (clArr IM.! t)) outputDigs
          writesAt t =
            [ (d, align64 (physElemsOf layouts layoutDims d nEl * eB))
              | (d, nEl, eB) <- clusterManifestOutputs (clArr IM.! t),
                not (Set.member d outputDigs)
            ]
          -- Find pure single-input-or-NInput clusters whose output stays live
          -- across a gap >= 2 steps before a later consumer!
          -- Specifically, if step u produces d, is used at u1 <= u+1, and then
          -- used again at u2 >= u1 + 2, AND u only depends on NInputs (or
          -- digests already live at u2 - 1), inserting a copy of u right before
          -- u2 breaks the long interval [u, u2] into [u, u1] and [u2, u2+1]!
          candidates =
            [ (sz, u, nextUse)
              | u <- [0 .. n - 3],
                clusterIsPureForRemat (clArr IM.! u),
                let wOuts = writesAt u,
                not (null wOuts),
                let sz = sum (map snd wOuts),
                let outDigSet = Set.fromList (map fst wOuts),
                -- Check that u's own dependencies are NInputs (empty clusterDeps in trace)
                let uDeps = readsAt u,
                let laterDefs = [t | t <- [u + 1 .. n - 1], any (`Set.member` outDigSet) (map fst (writesAt t))],
                let endBound = case laterDefs of (d : _) -> d - 1; [] -> n - 1,
                let uses = [t | t <- [u + 1 .. endBound], not (Set.null (Set.intersection outDigSet (readsAt t)))],
                length uses >= 2,
                let lastU = last uses,
                -- Only split if u's own dependencies are still available at lastU
                -- (either NInputs or produced and still live at lastU)
                Set.null uDeps || all (\dep -> any (\t -> t < lastU && elem dep (map fst (writesAt t))) [0 .. lastU - 1]) (Set.toList uDeps),
                let nextUse = lastU
            ]
       in case sortOn (\(sz, u, _) -> (negate sz, u)) candidates of
            [] -> Nothing
            ((_, u, insertBefore) : _) ->
              let (pre, post) = splitAt insertBefore trace
                  trace' = pre <> [clArr IM.! u] <> post
                  (_, _, _, newScratch) = packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace'
               in if newScratch < curScratch then Just trace' else Nothing
