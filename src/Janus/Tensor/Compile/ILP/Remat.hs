{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Checkmate-style activation checkpointing and rematerialization (HiGHS MILP
-- for @K <= 32@ + greedy fallback for @K > 32@) when a program's peak
-- scratchpad exceeds a user-specified 'ilpMemoryBudgetBytes' limit.
--
-- Soundness invariants:
--
-- * Impure clusters, caller-output clusters, and clusters participating in an
--   in-place alias chain ('clusterHasAliasedIO') are never rematerialized.
-- * Dependency graphs use version-aware RAW/WAR/WAW edges from
--   "Janus.Tensor.Compile.ILP.Schedule.buildClusterGroupEdges".
-- * Per-occurrence slot packing delegates to "Janus.Tensor.Compile.Liveness",
--   preserving in-place read-modify-write slot identity.
module Janus.Tensor.Compile.ILP.Remat
  ( RematResult (..),
    assignUniqueStepClusterIds,
    packStepSlotsWithLayouts,
    rematerializeForBudgetWithWork,
    rematerializeForBudgetGreedy,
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
    clusterId,
    clusterIsPureForRemat,
    clusterManifestOutputs,
    clusterRawDeps,
    setClusterId,
  )
import Janus.Tensor.Compile.ILP.Schedule (buildClusterGroupEdges)
import Janus.Tensor.Compile.ILP.Solver
  ( BinVar,
    addBinVar,
    addContVar,
    addLinLe,
    addMutex,
    linConst,
    linSum,
    linTerm,
    linVar,
    varBoolT,
    withSolvedMILP,
    (.+.),
    (.-.),
  )
import Janus.Tensor.Compile.Layout (TensorLayout)
import Janus.Tensor.Compile.Liveness
  ( BufferIntervalTag (..),
    BufferSlot (..),
    ExtractedLiveness (..),
    OccurrenceMode (..),
    StepLivenessDesc (..),
    TimeMap (..),
    align64,
    extractBufferIntervals,
    packIntervalsPortfolio,
    physBufBytes,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig)
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.IR (Digest)

-- | Branded variable-handle container for the Checkmate rematerialization MILP.
newtype RematHandles s = RematHandles (Map.Map (Int, Int) (BinVar s))

-- | Result of Checkmate-style rematerialization when peak scratchpad exceeds
-- 'ilpMemoryBudgetBytes'.
data RematResult = RematResult
  { rrClusters :: ![FusedCluster],
    rrStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    rrFallbackSlots :: !(Map.Map Digest BufferSlot),
    rrExtraOffsets :: !(IM.IntMap Int),
    rrScratchBytes :: !Int,
    rrNumRemats :: !Int
  }

-- | Identify clusters that participate in an in-place alias chain (either
-- reading and writing the same canonical digest, or writing a canonical digest
-- also written by another cluster). Such clusters must NEVER be rematerialized.
aliasedClusterIndices :: DigestAliases -> [FusedCluster] -> IS.IntSet
aliasedClusterIndices aliases clusters =
  let resolveA = resolveDigestKey aliases
      writersByCanon =
        Map.fromListWith
          (<>)
          [ (resolveA rawD, [i])
            | (i, cl) <- zip [0 :: Int ..] clusters,
              (rawD, _, _) <- clusterManifestOutputs cl
          ]
      multiWriterIdxs =
        IS.fromList
          [ i
            | idxs <- Map.elems writersByCanon,
              let uniq = IS.toList (IS.fromList idxs),
              length uniq >= 2,
              i <- uniq
          ]
      selfRWIdxs =
        IS.fromList
          [ i
            | (i, cl) <- zip [0 :: Int ..] clusters,
              let rSet = Set.map resolveA (clusterRawDeps aliases cl),
              let wSet = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl],
              not (Set.null (Set.intersection rSet wSet))
          ]
   in IS.union multiWriterIdxs selfRWIdxs

-- | Ensure every execution step in a rematerialized cluster trace carries a
-- unique 'clusterId' (preserving original IDs on first occurrence and
-- allocating fresh IDs above @maxOriginalId@ for rematerialized copies).
assignUniqueStepClusterIds :: [FusedCluster] -> [FusedCluster]
assignUniqueStepClusterIds cls =
  let maxOrig = foldl' (\acc cl -> max acc (clusterId cl)) (-1) cls
      go _ _ [] = []
      go seen nextFresh (cl : rest) =
        let cid = clusterId cl
         in if IS.member cid seen
              then setClusterId nextFresh cl : go (IS.insert nextFresh seen) (nextFresh + 1) rest
              else cl : go (IS.insert cid seen) nextFresh rest
   in go IS.empty (maxOrig + 1) cls

-- | Layout-aware per-occurrence scratchpad slot packer backed by
-- "Janus.Tensor.Compile.Liveness". Preserves in-place read-modify-write slot
-- identity and packs transient per-step workspaces alongside intermediate slots.
packStepSlotsWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace =
  let descs =
        [ StepLivenessDesc
            { sldDeps = clusterDeps aliases cl,
              sldOutputs = clusterManifestOutputs cl,
              sldExtraBytes = clusterExtraScratchBytes cl
            }
          | cl <- trace
        ]
      ext = extractBufferIntervals StepTime PerOccurrence aliases layouts layoutDims outputDigs descs
      rawIntervals = elIntervals ext
      (bestOffMap, totalPeak) = packIntervalsPortfolio rawIntervals
      (occSlotMap, extraMap) =
        foldl'
          ( \(acc, ex) (iid, (_, _, tag, sz)) ->
              let off = IM.findWithDefault 0 iid bestOffMap
               in case tag of
                    BufTagOcc oid dig nEl eB ->
                      let slot = BufferSlot dig off sz nEl eB
                       in (IM.insert oid slot acc, ex)
                    BufTagMerged dig nEl eB ->
                      let slot = BufferSlot dig off sz nEl eB
                       in (IM.insert iid slot acc, ex)
                    BufTagExtra stepIdx ->
                      (acc, IM.insert stepIdx off ex)
          )
          (IM.empty, IM.empty)
          rawIntervals
      totalScratch = align64 totalPeak
      stepSlots =
        IM.fromList
          [ ( t,
              Map.fromList
                ( [ (d, sl)
                    | (d, oid) <- IM.findWithDefault [] t (elReadMap ext),
                      Just sl <- [IM.lookup oid occSlotMap]
                  ]
                    <> [ (d, sl)
                         | (d, oid) <- IM.findWithDefault [] t (elWriteMap ext),
                           Just sl <- [IM.lookup oid occSlotMap]
                       ]
                )
            )
            | t <- [0 .. length trace - 1]
          ]
      fallbackSlots =
        Map.fromList
          [ (d, sl)
            | (oid, (_, d, _, _, _)) <- IM.toList (elOccMeta ext),
              Just sl <- [IM.lookup oid occSlotMap]
          ]
   in (stepSlots, fallbackSlots, extraMap, totalScratch)

rematerializeForBudgetWithWork ::
  IM.IntMap Double ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeForBudgetWithWork workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters curScratchBytes =
  rematerializeWithMode True workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters curScratchBytes

-- | Zero-solver greedy rematerialization for 'ILPTierGreedy' (never invokes
-- HiGHS even when @K <= 32@).
rematerializeForBudgetGreedy ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeForBudgetGreedy layouts layoutDims budgetBytes outputDigs aliases clusters curScratchBytes =
  rematerializeWithMode False IM.empty layouts layoutDims (error "rematerializeForBudgetGreedy: unreachable solverCfg") budgetBytes outputDigs aliases clusters curScratchBytes

rematerializeWithMode ::
  Bool ->
  IM.IntMap Double ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeWithMode allowMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters curScratchBytes
  | curScratchBytes <= budgetBytes = Nothing
  | k <= 3 = Nothing
  | otherwise =
      let mTrace =
            if allowMilp && k <= 32
              then solveCheckmateMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters
              else Just (greedyRematTrace layouts layoutDims budgetBytes outputDigs aliases clusters)
       in case mTrace of
            Nothing -> Nothing
            Just trace0
              | length trace0 <= k -> Nothing
              | otherwise ->
                  let trace = assignUniqueStepClusterIds trace0
                      (stepSlots, fallbackSlots, extraOffs, newScratch) =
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

-- | Exact Checkmate MILP (for @K <= 32@) using rank-2 branded 'withSolvedMILP',
-- version-aware RAW/WAR/WAW edges, in-place alias protection, and exact
-- sequential per-substep stage memory constraints.
solveCheckmateMilp ::
  IM.IntMap Double ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Maybe [FusedCluster]
solveCheckmateMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      k = length clusters
      clArr = IM.fromList (zip [0 :: Int ..] clusters)
      aliasedIdxs = aliasedClusterIndices aliases clusters
      edges = buildClusterGroupEdges aliases (: []) clusters
      outBytesOf i =
        case IM.lookup i clArr of
          Nothing -> 0
          Just cl ->
            sum
              [ physBufBytes aliases layouts layoutDims rawD nEl eB
                | (rawD, nEl, eB) <- clusterManifestOutputs cl,
                  not (Set.member (resolveA rawD) outCanon)
              ]
      writesCallerOut i =
        case IM.lookup i clArr of
          Nothing -> True
          Just cl ->
            any (\(rawD, _, _) -> Set.member (resolveA rawD) outCanon) (clusterManifestOutputs cl)
      canRemat i =
        case IM.lookup i clArr of
          Nothing -> False
          Just cl ->
            clusterIsPureForRemat cl
              && not (writesCallerOut i)
              && not (IS.member i aliasedIdxs)
              && outBytesOf i > 0
      workOf i =
        case IM.lookup i clArr of
          Nothing -> 1.0
          Just cl -> max 1.0 (IM.findWithDefault (clusterApproxWork cl) (clusterId cl) workMap)
      budgetKiB = fromIntegral budgetBytes / 1024.0
      outKiB i = fromIntegral (outBytesOf i) / 1024.0
      stageExtraKiB :: Int -> Double
      stageExtraKiB i = maybe 0.0 (\cl -> fromIntegral (clusterExtraScratchBytes cl) / 1024.0) (IM.lookup i clArr)
      slackPenalty = 100.0 * max 1.0 (sum [workOf i | i <- [0 .. k - 1]])
   in case withSolvedMILP HighsMinimize solverCfg
        ( do
            rVars <-
              fmap Map.fromList $
                sequence
                  [ do
                      v <- addBinVar (workOf i)
                      pure ((t, i), v)
                    | t <- [1 .. k - 1],
                      i <- [0 .. t - 1],
                      canRemat i
                  ]
            sVars <-
              fmap Map.fromList $
                sequence
                  [ do
                      v <- addBinVar 0.0
                      pure ((t, i), v)
                    | t <- [1 .. k - 1],
                      i <- [0 .. t - 1]
                  ]
            slackVar <- addContVar 0.0 1.0e15 slackPenalty

            let rExpr t i
                  | i == t = linConst 1.0
                  | otherwise = maybe (linConst 0.0) linVar (Map.lookup (t, i) rVars)
                sExpr t i
                  | i >= t || t <= 0 = linConst 0.0
                  | otherwise = maybe (linConst 0.0) linVar (Map.lookup (t, i) sVars)

            -- 1. Never both store and rematerialize the same cluster at stage t
            forM_ [1 .. k - 1] $ \t ->
              forM_ [0 .. t - 1] $ \i ->
                case (Map.lookup (t, i) sVars, Map.lookup (t, i) rVars) of
                  (Just sv, Just rv) -> addMutex sv rv
                  _ -> pure ()

            -- 2. Checkpoint persistence: S_{t+1, i} <= S_{t, i} + R_{t, i}
            forM_ [0 .. k - 2] $ \t ->
              forM_ [0 .. t] $ \i ->
                case Map.lookup (t + 1, i) sVars of
                  Nothing -> pure ()
                  Just sNext ->
                    addLinLe (linVar sNext .-. sExpr t i .-. rExpr t i) 0.0

            -- 3. Dependency availability: R_{t, j} <= S_{t, i} + R_{t, i}
            forM_ edges $ \(i, j) ->
              when (i < j) $
                forM_ [j .. k - 1] $ \t ->
                  when (j == t || Map.member (t, j) rVars) $
                    addLinLe (rExpr t j .-. sExpr t i .-. rExpr t i) 0.0

            -- 4. Exact sequential stage memory budget constraints:
            --    (a) While rematerializing sub-step r < t: live checkpoints +
            --        rematerialized intermediates j <= r + extra_r * R_{t,r} <= budget + slack.
            --    (b) While executing stage t itself: live checkpoints +
            --        all rematerialized j < t + out_t + extra_t <= budget + slack.
            forM_ [0 .. k - 1] $ \t -> do
              let sLiveExpr =
                    linSum
                      [ linTerm (outKiB i) sv
                        | i <- [0 .. t - 1],
                          outBytesOf i > 0,
                          Just sv <- [Map.lookup (t, i) sVars]
                      ]
              forM_ [0 .. t - 1] $ \r ->
                case Map.lookup (t, r) rVars of
                  Nothing -> pure ()
                  Just rvR ->
                    when (stageExtraKiB r > 0.0) $ do
                      let rLiveUpToR =
                            linSum
                              [ linTerm (outKiB j) rv
                                | j <- [0 .. r],
                                  outBytesOf j > 0,
                                  Just rv <- [Map.lookup (t, j) rVars]
                              ]
                          subStepMem = sLiveExpr .+. rLiveUpToR .+. linTerm (stageExtraKiB r) rvR .-. linVar slackVar
                      addLinLe subStepMem budgetKiB
              let rLiveAll =
                    linSum
                      [ linTerm (outKiB i) rv
                        | i <- [0 .. t - 1],
                          outBytesOf i > 0,
                          Just rv <- [Map.lookup (t, i) rVars]
                      ]
                  stageMem = sLiveExpr .+. rLiveAll .-. linVar slackVar
              addLinLe stageMem (budgetKiB - outKiB t - stageExtraKiB t)

            pure (RematHandles rVars)
        )
        ( \(RematHandles rMap) sol ->
            let stageExecs t =
                  [ cl
                    | i <- [0 .. t - 1],
                      Just rv <- [Map.lookup (t, i) rMap],
                      varBoolT sol rv,
                      Just cl <- [IM.lookup i clArr]
                  ]
                    <> [cl | Just cl <- [IM.lookup t clArr]]
             in concatMap stageExecs [0 .. k - 1]
        ) of
        Left _ -> Nothing
        Right trace -> Just trace

-- | Sound greedy rematerialization fallback for large graphs (@K > 32@).
-- Protects caller outputs and in-place aliased clusters, allows external graph
-- inputs, forbids rematerializing across intervening in-place mutations of a
-- dependency, and tries all ranked candidates until one reduces peak scratch.
greedyRematTrace ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  [FusedCluster]
greedyRematTrace layouts layoutDims budgetBytes outputDigs aliases clusters0 =
  go (0 :: Int) clusters0
  where
    resolveA = resolveDigestKey aliases
    outCanon = Set.map resolveA outputDigs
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
          aliasedIdxs = aliasedClusterIndices aliases trace
          readsAt t = maybe Set.empty (\cl -> Set.difference (clusterDeps aliases cl) outCanon) (IM.lookup t clArr)
          writesAt t =
            case IM.lookup t clArr of
              Nothing -> []
              Just cl ->
                [ (resolveA rawD, physBufBytes aliases layouts layoutDims rawD nEl eB)
                  | (rawD, nEl, eB) <- clusterManifestOutputs cl,
                    not (Set.member (resolveA rawD) outCanon)
                ]
          writesCallerOut t =
            case IM.lookup t clArr of
              Nothing -> True
              Just cl ->
                any (\(rawD, _, _) -> Set.member (resolveA rawD) outCanon) (clusterManifestOutputs cl)
          allProduced = Set.fromList [d | t <- [0 .. n - 1], (d, _) <- writesAt t]
          writesSetAt = IM.fromList [(t, Set.fromList (map fst (writesAt t))) | t <- [0 .. n - 1]]
          depStillValidAt u lastU dep
            | not (Set.member dep allProduced) = True
            | otherwise =
                let prodBefore = any (\t -> Set.member dep (IM.findWithDefault Set.empty t writesSetAt)) [0 .. u - 1]
                    mutatedBetween = any (\t -> Set.member dep (IM.findWithDefault Set.empty t writesSetAt)) [u + 1 .. lastU - 1]
                 in prodBefore && not mutatedBetween
          candidates =
            [ (sz, u, lastU)
              | u <- [0 .. n - 3],
                Just clU <- [IM.lookup u clArr],
                clusterIsPureForRemat clU,
                not (writesCallerOut u),
                not (IS.member u aliasedIdxs),
                let wOuts = writesAt u,
                not (null wOuts),
                let sz = sum (map snd wOuts),
                let outDigSet = Set.fromList (map fst wOuts),
                let uDeps = readsAt u,
                let laterDefs = [t | t <- [u + 1 .. n - 1], not (Set.null (Set.intersection outDigSet (IM.findWithDefault Set.empty t writesSetAt)))],
                let endBound = case laterDefs of (d : _) -> d - 1; [] -> n - 1,
                let uses = [t | t <- [u + 1 .. endBound], not (Set.null (Set.intersection outDigSet (readsAt t)))],
                length uses >= 2,
                let lastU = last uses,
                all (depStillValidAt u lastU) (Set.toList uDeps)
            ]
          tryCands [] = Nothing
          tryCands ((_, u, insertBefore) : rest) =
            case IM.lookup u clArr of
              Nothing -> tryCands rest
              Just clU ->
                let (pre, post) = splitAt insertBefore trace
                    trace' = pre <> [clU] <> post
                    (_, _, _, newScratch) = packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace'
                 in if newScratch < curScratch then Just trace' else tryCands rest
       in tryCands (sortOn (\(sz, u, _) -> (negate sz, u)) candidates)
