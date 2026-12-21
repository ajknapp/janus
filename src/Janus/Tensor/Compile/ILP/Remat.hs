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
--   in-place alias chain ('aliasedClusterIndices') are never rematerialized.
-- * Availability constraints use true RAW edges ('cdeRaw') ONLY; WAR edges
--   ('cdeWar') bound each cluster's rematerialization horizon so a pure cluster
--   is never rematerialized after an intervening in-place writer overwrote one
--   of its inputs; WAW edges ('cdeWaw') bound checkpoint survival across
--   in-place overwrites.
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
import Janus.Tensor.Compile.ILP.Schedule
  ( ClusterDepEdges (..),
    buildClusterHazardEdges,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( BinVar,
    SolverConfig,
    addBinVar,
    addContVar,
    addLinLe,
    addMutex,
    linConst,
    linSum,
    linTerm,
    linVar,
    varBool,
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
import Janus.Tensor.Compile.Verified
  ( CanonDigest,
    DigestAliases,
    resolveCanonDigest,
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
  let resolveC = resolveCanonDigest aliases
      writersByCanon :: Map.Map CanonDigest IS.IntSet
      writersByCanon =
        Map.fromListWith
          IS.union
          [ (resolveC rawD, IS.singleton i)
            | (i, cl) <- zip [0 :: Int ..] clusters,
              (rawD, _, _) <- clusterManifestOutputs cl
          ]
      multiWriterIdxs =
        IS.unions [ws | ws <- Map.elems writersByCanon, IS.size ws >= 2]
      selfRWIdxs =
        IS.fromList
          [ i
            | (i, cl) <- zip [0 :: Int ..] clusters,
              let rSet = Set.map resolveC (clusterRawDeps aliases cl),
              let wSet = Set.fromList [resolveC d | (d, _, _) <- clusterManifestOutputs cl],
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
              else cl : go (IS.insert cid seen) (nextFresh + 1) rest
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
  rematerializeWithMode (Just solverCfg) workMap layouts layoutDims budgetBytes outputDigs aliases clusters curScratchBytes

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
  rematerializeWithMode Nothing IM.empty layouts layoutDims budgetBytes outputDigs aliases clusters curScratchBytes

rematerializeWithMode ::
  Maybe SolverConfig ->
  IM.IntMap Double ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeWithMode mSolverCfg workMap layouts layoutDims budgetBytes outputDigs aliases clusters curScratchBytes
  | curScratchBytes <= budgetBytes = Nothing
  | k <= 3 = Nothing
  | otherwise =
      let mTrace =
            case mSolverCfg of
              Just solverCfg | k <= 32 ->
                solveCheckmateMilp workMap layouts layoutDims solverCfg budgetBytes outputDigs aliases clusters
              _ ->
                Just (greedyRematTrace layouts layoutDims budgetBytes outputDigs aliases clusters)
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
-- hazard-separated RAW/WAR/WAW edges, in-place alias protection, and exact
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
  let resolveC = resolveCanonDigest aliases
      outCanon = Set.map resolveC outputDigs
      k = length clusters
      clArr = IM.fromList (zip [0 :: Int ..] clusters)
      aliasedIdxs = aliasedClusterIndices aliases clusters
      hazards = buildClusterHazardEdges aliases (: []) clusters
      rawEdges = cdeRaw hazards
      -- WAR horizon: if (i, m) is a WAR edge with i < m, stage m overwrites
      -- one of i's inputs in place. Rematerializing i BEFORE m executes at
      -- stage t == m is safe, but rematerializing i at any t > m would read
      -- the clobbered value.
      warHorizonOf i =
        foldl' min k [m | (i', m) <- cdeWar hazards, i' == i && i < m]
      -- WAW horizon: if (w, m) is a WAW edge with w < m, stage m overwrites
      -- w's canonical output buffer in place, so w's original value cannot
      -- remain checkpointed past stage m (S_{t, w} forbidden for t > m).
      wawHorizonOf w =
        foldl' min k [m | (w', m) <- cdeWaw hazards, w' == w && w < m]
      outBytesOf i =
        case IM.lookup i clArr of
          Nothing -> 0
          Just cl ->
            sum
              [ physBufBytes aliases layouts layoutDims rawD nEl eB
                | (rawD, nEl, eB) <- clusterManifestOutputs cl,
                  not (Set.member (resolveC rawD) outCanon)
              ]
      writesCallerOut i =
        case IM.lookup i clArr of
          Nothing -> True
          Just cl ->
            any (\(rawD, _, _) -> Set.member (resolveC rawD) outCanon) (clusterManifestOutputs cl)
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
                      canRemat i,
                      t <= warHorizonOf i
                  ]
            sVars <-
              fmap Map.fromList $
                sequence
                  [ do
                      v <- addBinVar 0.0
                      pure ((t, i), v)
                    | t <- [1 .. k - 1],
                      i <- [0 .. t - 1],
                      t <= wawHorizonOf i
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

            -- 3. True RAW data-dependency availability ONLY: R_{t, j} <= S_{t, i} + R_{t, i}
            forM_ rawEdges $ \(i, j) ->
              when (i < j) $
                forM_ [j .. k - 1] $ \t ->
                  when (j == t || Map.member (t, j) rVars) $
                    addLinLe (rExpr t j .-. sExpr t i .-. rExpr t i) 0.0

            -- 4. Exact sequential stage memory budget constraints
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
                      varBool sol rv,
                      Just cl <- [IM.lookup i clArr]
                  ]
                    <> [cl | Just cl <- [IM.lookup t clArr]]
             in concatMap stageExecs [0 .. k - 1]
        ) of
        Left _ -> Nothing
        Right trace -> Just trace

-- | Sound greedy rematerialization fallback for large graphs (@K > 32@).
-- Protects caller outputs and in-place aliased clusters, tracks ALL canonical
-- reads and writes (including caller outputs) for mutation detection, and
-- forbids rematerializing across intervening in-place mutations of any input.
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
    resolveC = resolveCanonDigest aliases
    outCanon = Set.map resolveC outputDigs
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
          allReadsAt :: Int -> Set.Set CanonDigest
          allReadsAt t =
            maybe Set.empty (Set.map resolveC . clusterDeps aliases) (IM.lookup t clArr)
          allWritesSetAt :: IM.IntMap (Set.Set CanonDigest)
          allWritesSetAt =
            IM.fromList
              [ ( t,
                  maybe
                    Set.empty
                    (\cl -> Set.fromList [resolveC rawD | (rawD, _, _) <- clusterManifestOutputs cl])
                    (IM.lookup t clArr)
                )
                | t <- [0 .. n - 1]
              ]
          rematWritesAt :: Int -> [(CanonDigest, Int)]
          rematWritesAt t =
            case IM.lookup t clArr of
              Nothing -> []
              Just cl ->
                [ (cd, physBufBytes aliases layouts layoutDims rawD nEl eB)
                  | (rawD, nEl, eB) <- clusterManifestOutputs cl,
                    let cd = resolveC rawD,
                    not (Set.member cd outCanon)
                ]
          writesCallerOut t =
            case IM.lookup t clArr of
              Nothing -> True
              Just cl ->
                any (\(rawD, _, _) -> Set.member (resolveC rawD) outCanon) (clusterManifestOutputs cl)
          allProduced = Set.unions (IM.elems allWritesSetAt)
          depStillValidAt u lastU dep
            | not (Set.member dep allProduced) = True
            | otherwise =
                let prodBefore = any (\t -> Set.member dep (IM.findWithDefault Set.empty t allWritesSetAt)) [0 .. u - 1]
                    mutatedBetween = any (\t -> Set.member dep (IM.findWithDefault Set.empty t allWritesSetAt)) [u + 1 .. lastU - 1]
                 in prodBefore && not mutatedBetween
          candidates =
            [ (sz, u, lastU)
              | u <- [0 .. n - 3],
                Just clU <- [IM.lookup u clArr],
                clusterIsPureForRemat clU,
                not (writesCallerOut u),
                not (IS.member u aliasedIdxs),
                let wOuts = rematWritesAt u,
                not (null wOuts),
                let sz = sum (map snd wOuts),
                let outDigSet = Set.fromList (map fst wOuts),
                let uDeps = allReadsAt u,
                let laterDefs = [t | t <- [u + 1 .. n - 1], not (Set.null (Set.intersection outDigSet (IM.findWithDefault Set.empty t allWritesSetAt)))],
                let endBound = case laterDefs of (d : _) -> d - 1; [] -> n - 1,
                let uses = [t | t <- [u + 1 .. endBound], not (Set.null (Set.intersection outDigSet (allReadsAt t)))],
                length uses >= 2,
                let lastU = foldl' max u uses,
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
