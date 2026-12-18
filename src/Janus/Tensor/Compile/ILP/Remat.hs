{-# LANGUAGE DerivingStrategies #-}

-- | Checkmate-style macro-block activation checkpointing and rematerialization
-- (inspired by Jain et al., MLSys 2020) via HiGHS MILP.
--
-- Static guarantees & bug fixes:
--
-- 1. All manifest output digests and dependencies are uniformly canonicalized
--    through provably acyclic 'DigestAliases' ('resolveDigestKey').
-- 2. Every rematerialized cluster occurrence receives a unique 'clusterId'
--    (matching its unique execution 'StepIdx'), preventing duplicate-key
--    overwrites in @cpSchedules@.
-- 3. Uses rank-2 phantom-branded 'withSolvedMILP' so solver variables cannot
--    escape or cross-contaminate MILP problems.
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
    setClusterId,
  )
import Janus.Tensor.Compile.ILP.Schedule (packIntervalsWith)
import Janus.Tensor.Compile.ILP.Solver
  ( SolverConfig,
    VarId,
    addBinaryVar,
    addContVar,
    addRowLe,
    varBool,
    withSolvedMILP,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Schedule (BufferSlot (..), align64)
import Janus.Tensor.Compile.Verified (DigestAliases, resolveDigestKey)
import Janus.Tensor.IR (Digest)

newtype RematHandles s = RematHandles (Map.Map (Int, Int) (VarId s))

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
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int
physElemsOf aliases layouts layoutDims rawDig nEl =
  let d = resolveDigestKey aliases rawDig
   in case (Map.lookup d layouts, Map.lookup d layoutDims) of
        (Just lay, Just ds) -> layoutPhysicalSize ds lay
        _ -> case (Map.lookup rawDig layouts, Map.lookup rawDig layoutDims) of
          (Just lay, Just ds) -> layoutPhysicalSize ds lay
          _ -> nEl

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

-- | Pack a multi-occurrence execution trace of clusters into 64-byte-aligned
-- scratchpad slots, returning @(stepSlots, fallbackSlots, totalScratchBytes)@.
packStepSlots ::
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, Int)
packStepSlots outputDigs aliases trace =
  let (ss, fb, _, total) = packStepSlotsWithLayouts Map.empty Map.empty outputDigs aliases trace
   in (ss, fb, total)

-- | Layout-aware variant of 'packStepSlots' that sizes every manifest buffer
-- using 'layoutPhysicalSize', canonicalizes all output/dependency digests
-- through 'DigestAliases', and packs transient per-step workspaces alongside
-- intermediate slots.
packStepSlotsWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  (IM.IntMap (Map.Map Digest BufferSlot), Map.Map Digest BufferSlot, IM.IntMap Int, Int)
packStepSlotsWithLayouts layouts layoutDims outputDigs aliases trace =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      stepWalk (nextOcc, activeDig, occMeta, readMap, writeMap, lastUse) (t, cl) =
        let deps = Set.toList (clusterDeps aliases cl)
            readsHere =
              [ (d, oid)
                | d <- deps,
                  not (Set.member d outCanon),
                  Just oid <- [Map.lookup d activeDig]
              ]
            lastUse' =
              foldl' (\m (_, oid) -> IM.insertWith max oid t m) lastUse readsHere
            -- Canonicalize every manifest output digest through aliases!
            outs =
              [ (cDig, physElemsOf aliases layouts layoutDims rawD nEl, eB)
                | (rawD, nEl, eB) <- clusterManifestOutputs cl,
                  let cDig = resolveA rawD,
                  not (Set.member cDig outCanon)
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

rematerializeForBudget ::
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeForBudget = rematerializeForBudgetWithLayouts Map.empty Map.empty

rematerializeForBudgetWithLayouts ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  SolverConfig ->
  Int ->
  Set.Set Digest ->
  DigestAliases ->
  [FusedCluster] ->
  Int ->
  Maybe RematResult
rematerializeForBudgetWithLayouts = rematerializeForBudgetWithWork IM.empty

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

-- | Exact Checkmate MILP (for @K <= 32@) using rank-2 branded 'withSolvedMILP'.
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
      prodMap =
        Map.fromList
          [ (resolveA rawD, i)
            | (i, cl) <- zip [0 :: Int ..] clusters,
              (rawD, _, _) <- clusterManifestOutputs cl
          ]
      predsOf j =
        IS.toList $
          IS.fromList
            [ p
              | depDig <- Set.toList (clusterDeps aliases (clArr IM.! j)),
                not (Set.member depDig outCanon),
                Just p <- [Map.lookup depDig prodMap],
                p < j
            ]
      edges = [(p, j) | j <- [0 .. k - 1], p <- predsOf j]
      outBytesOf i =
        sum
          [ align64 (physElemsOf aliases layouts layoutDims rawD nEl * eB)
            | (rawD, nEl, eB) <- clusterManifestOutputs (clArr IM.! i),
              not (Set.member (resolveA rawD) outCanon)
          ]
      writesCallerOut i =
        any (\(rawD, _, _) -> Set.member (resolveA rawD) outCanon) (clusterManifestOutputs (clArr IM.! i))
      canRemat i =
        clusterIsPureForRemat (clArr IM.! i) && not (writesCallerOut i) && outBytesOf i > 0
      workOf i =
        let cl = clArr IM.! i
            fallbackW = clusterApproxWork cl
         in max 1.0 (IM.findWithDefault fallbackW (clusterId cl) workMap)
      budgetKiB = fromIntegral budgetBytes / 1024.0
      stageExtraKiB i = fromIntegral (clusterExtraScratchBytes (clArr IM.! i)) / 1024.0
      slackPenalty = 100.0 * max 1.0 (sum [workOf i | i <- [0 .. k - 1]])
   in case withSolvedMILP HighsMinimize solverCfg
        ( do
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
            sVars <-
              fmap Map.fromList $
                sequence
                  [ do
                      v <- addBinaryVar 0.0
                      pure ((t, i), v)
                    | t <- [1 .. k - 1],
                      i <- [0 .. t - 1]
                  ]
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

            -- 1. Never both store and rematerialize the same cluster at stage t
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

            -- 3. Dependency availability: R_{t, j} <= S_{t, i} + R_{t, i}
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

            -- 4. Stage memory budget constraint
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

            pure (RematHandles rVars)
        )
        ( \(RematHandles rMap) sol ->
            let stageExecs t =
                  [ clArr IM.! i
                    | i <- [0 .. t - 1],
                      Just rv <- [Map.lookup (t, i) rMap],
                      varBool sol rv
                  ]
                    <> [clArr IM.! t]
             in concatMap stageExecs [0 .. k - 1]
        ) of
        Left _ -> Nothing
        Right trace -> Just trace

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
          readsAt t = Set.difference (clusterDeps aliases (clArr IM.! t)) outCanon
          writesAt t =
            [ (resolveA rawD, align64 (physElemsOf aliases layouts layoutDims rawD nEl * eB))
              | (rawD, nEl, eB) <- clusterManifestOutputs (clArr IM.! t),
                not (Set.member (resolveA rawD) outCanon)
            ]
          candidates =
            [ (sz, u, nextUse)
              | u <- [0 .. n - 3],
                clusterIsPureForRemat (clArr IM.! u),
                let wOuts = writesAt u,
                not (null wOuts),
                let sz = sum (map snd wOuts),
                let outDigSet = Set.fromList (map fst wOuts),
                let uDeps = readsAt u,
                let laterDefs = [t | t <- [u + 1 .. n - 1], any (`Set.member` outDigSet) (map fst (writesAt t))],
                let endBound = case laterDefs of (d : _) -> d - 1; [] -> n - 1,
                let uses = [t | t <- [u + 1 .. endBound], not (Set.null (Set.intersection outDigSet (readsAt t)))],
                length uses >= 2,
                let lastU = last uses,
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
