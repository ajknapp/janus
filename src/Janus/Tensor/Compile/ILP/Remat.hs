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
    rematerializeForBudget,
  )
where

import Control.Monad (forM_, when)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Janus.CBits.HiGHS (HighsSense (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster,
    clusterApproxWork,
    clusterDeps,
    clusterExtraScratchBytes,
    clusterIsPureForRemat,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( SolverConfig,
    addBinaryVar,
    addContVar,
    addRowLe,
    runMILPBuilderWith,
    solveMILP,
    varBool,
  )
import Janus.Tensor.Compile.Schedule (BufferSlot (..), align64)
import Janus.Tensor.IR (Digest)

-- | Result of Checkmate-style rematerialization and per-step interval packing.
data RematResult = RematResult
  { rrClusters :: ![FusedCluster],
    rrStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    rrFallbackSlots :: !(Map.Map Digest BufferSlot),
    rrScratchBytes :: !Int,
    rrNumRemats :: !Int
  }

-- | Pack a multi-occurrence execution trace of clusters into 64-byte-aligned
-- scratchpad slots, returning @(stepSlots, fallbackSlots, totalScratchBytes)@.
--
-- Each execution step @t@ that writes a manifest intermediate digest @d@ starts
-- a fresh live interval @[t, lastUse]@ covering all downstream reads of @d@ up
-- to (and excluding) any later step @t' > t@ that rematerializes @d@.
packStepSlots ::
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, Int)
packStepSlots outputDigs aliases trace =
  let -- Pass 1: Walk trace in order to assign each written intermediate a unique
      -- occurrence ID and track the latest active occurrence ID per digest.
      -- Record:
      --   * occMeta: occId -> (defStep, digest, sizeBytes, numElems, elemBytes)
      --   * readOccs: step -> [(digest, occId)]
      --   * writeOccs: step -> [(digest, occId)]
      --   * lastUse: occId -> lastStep
      stepWalk (nextOcc, activeDig, occMeta, readMap, writeMap, lastUse) (t, cl) =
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
              [ (d, nEl, eB)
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

      -- Pass 2: Linear-scan 64-byte-aligned interval packing over occurrences
      intervals =
        sortOn
          (\(defS, lastS, oid, _, _, _, _) -> (defS, lastS, oid))
          [ (defS, IM.findWithDefault defS oid lastUseFinal, oid, dig, sz, nEl, eB)
            | (oid, (defS, dig, sz, nEl, eB)) <- IM.toList occMetaFinal
          ]
      (occSlotMap, interPeak) = packOccIntervals intervals
      maxExtra = foldl' max 0 (map clusterExtraScratchBytes trace)
      totalScratch = align64 (interPeak + maxExtra)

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
   in (stepSlots, fallbackSlots, totalScratch)

-- | 64-byte-aligned linear-scan interval packer keyed by unique occurrence ID.
packOccIntervals ::
  [(Int, Int, Int, Digest, Int, Int, Int)] ->
  (IM.IntMap BufferSlot, Int)
packOccIntervals = go [] IM.empty 0
  where
    go _ acc peak [] = (acc, peak)
    go active acc peak ((defS, lastS, oid, dig, sz, nEl, eB) : rest) =
      let live = filter (\(_, endS, _, _) -> endS >= defS) active
          off = firstFit 0 (sortOn (\(o, _, _, _) -> o) live) sz
          slot =
            BufferSlot
              { bsDigest = dig,
                bsOffsetBytes = off,
                bsSizeBytes = sz,
                bsNumElems = nEl,
                bsElemBytes = eB
              }
          peak' = max peak (off + sz)
          live' = (off, lastS, sz, oid) : live
       in go live' (IM.insert oid slot acc) peak' rest

    firstFit cand [] _ = align64 cand
    firstFit cand ((o, _, s, _) : xs) need
      | align64 cand + need <= o = align64 cand
      | otherwise = firstFit (max cand (o + s)) xs need

-- | Apply Checkmate-style activation checkpointing / rematerialization when
-- @curScratchBytes > budgetBytes@. Returns @Nothing@ if already within budget
-- or if rematerialization cannot strictly reduce scratchpad bytes.
rematerializeForBudget ::
  SolverConfig ->
  Int -> -- ^ Target scratchpad memory budget in bytes
  Set.Set Digest -> -- ^ Caller-owned direct-write output digests
  Map.Map Digest Digest -> -- ^ Zero-copy alias map
  [FusedCluster] -> -- ^ Phase-2 topologically ordered clusters
  Int -> -- ^ Current scratchpad bytes without rematerialization
  Maybe RematResult
rematerializeForBudget solverCfg budgetBytes outputDigs aliases clusters curScratchBytes
  | curScratchBytes <= budgetBytes = Nothing
  | k <= 3 = Nothing
  | otherwise =
      let mTrace =
            if k <= 32
              then solveCheckmateMilp solverCfg budgetBytes outputDigs aliases clusters
              else Just (greedyRematTrace budgetBytes outputDigs aliases clusters)
       in case mTrace of
            Nothing -> Nothing
            Just trace
              | length trace <= k -> Nothing
              | otherwise ->
                  let (stepSlots, fallbackSlots, newScratch) = packStepSlots outputDigs aliases trace
                   in if newScratch < curScratchBytes
                        then
                          Just
                            RematResult
                              { rrClusters = trace,
                                rrStepSlots = stepSlots,
                                rrFallbackSlots = fallbackSlots,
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
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  Maybe [FusedCluster]
solveCheckmateMilp solverCfg budgetBytes outputDigs aliases clusters =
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
          [ align64 (nEl * eB)
            | (d, nEl, eB) <- clusterManifestOutputs (clArr IM.! i),
              not (Set.member d outputDigs)
          ]
      writesCallerOut i =
        any (\(d, _, _) -> Set.member d outputDigs) (clusterManifestOutputs (clArr IM.! i))
      canRemat i =
        clusterIsPureForRemat (clArr IM.! i) && not (writesCallerOut i) && outBytesOf i > 0
      workOf i = max 1.0 (clusterApproxWork (clArr IM.! i))
      maxExtraKiB = fromIntegral (foldl' max 0 (map clusterExtraScratchBytes clusters)) / 1024.0
      budgetKiB = max 0.0 (fromIntegral budgetBytes / 1024.0 - maxExtraKiB)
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

        -- 4. Stage memory budget constraint:
        --    sum_{i < t} sz_i * S_{t, i} + sum_{i <= t} sz_i * R_{t, i} - slack <= budgetKiB
        forM_ [0 .. k - 1] $ \t -> do
          let sContribs =
                [ (sv, fromIntegral (outBytesOf i) / 1024.0)
                  | i <- [0 .. t - 1],
                    outBytesOf i > 0,
                    Just sv <- [Map.lookup (t, i) sVars]
                ]
              rContribs =
                [ (rv, fromIntegral (outBytesOf i) / 1024.0)
                  | i <- [0 .. t - 1],
                    outBytesOf i > 0,
                    Just rv <- [Map.lookup (t, i) rVars]
                ]
              selfKiB = fromIntegral (outBytesOf t) / 1024.0
          addRowLe ((slackVar, -1.0) : sContribs <> rContribs) (budgetKiB - selfKiB)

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
  Int ->
  Set.Set Digest ->
  Map.Map Digest Digest ->
  [FusedCluster] ->
  [FusedCluster]
greedyRematTrace budgetBytes outputDigs aliases clusters0 =
  go (0 :: Int) clusters0
  where
    maxIters = 16
    go iter trace
      | iter >= maxIters = trace
      | otherwise =
          let (_, _, curScratch) = packStepSlots outputDigs aliases trace
           in if curScratch <= budgetBytes
                then trace
                else case tryDropOne trace curScratch of
                  Nothing -> trace
                  Just trace' -> go (iter + 1) trace'

    tryDropOne trace curScratch =
      let n = length trace
          clArr = IM.fromList (zip [0 :: Int ..] trace)
          -- Find each step's manifest outputs and all downstream uses up to any re-def
          readsAt t = Set.difference (clusterDeps aliases (clArr IM.! t)) outputDigs
          writesAt t =
            [ (d, align64 (nEl * eB))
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
                  (_, _, newScratch) = packStepSlots outputDigs aliases trace'
               in if newScratch < curScratch then Just trace' else Nothing
