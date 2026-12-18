{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Structured Cospan & Coalgebraic Graph Decomposition for Open Tensor DAGs.
--
-- Treats a tensor computation graph as a morphism in the symmetric monoidal
-- category of open DAGs @Cospan(DAG)@ with three algebraic combinators:
--
-- 1. **Parallel Tensor Product ('CSParallel')**: Strips read-only boundary
--    input ports before computing weakly connected components, recoupling
--    branches only when a coupling predicate holds (effectful ordering or
--    high-bandwidth shared-input horizontal fusion).
-- 2. **Sequential Pushout Composition ('CSSeries')**: Splits large low-width
--    DAGs along directed mandatory-barrier frontier separators @S@
--    (@1 <= |S| <= maxSepWidth@) whose boundary layout product is bounded,
--    enabling exact tropical @(min, +)@ pushout composition over boundary
--    layouts.
-- 3. **Coalgebraic Periodic Chain Quotient ('CSRepeat')**: Uses local
--    Weisfeiler–Lehman structural coloring + epoch partitioning + verified
--    graph isomorphism bijections to factor @m >= 4@ consecutive isomorphic
--    loop iterations (e.g., unrolled CG / scan / RNN steps) into
--    @Prefix ∘ B_mid^(m-2) ∘ Suffix@ with functorial decision transport.
module Janus.Tensor.Compile.Algebra.GraphDecomp
  ( -- * Structured Cospan Functor & Recursion Schemes
    CospanF (..),
    CospanTree (..),
    cataCospan,
    paraCospan,
    cospanLeafCount,
    cospanMaxLeafSize,

    -- * Boundary Metadata & Abstract DAG View
    RepeatSpec (..),
    DecompConfig (..),
    defaultDecompConfig,
    DagView (..),

    -- * Decomposition Entry Points
    decomposeDag,
    decomposeParallel,
    decomposeSeries,
    detectPeriodicChain,

    -- * Weisfeiler–Lehman Partition Refinement (LFP in Partition Lattice)
    wlColorRefine,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (maximumBy, minimumBy, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set

--------------------------------------------------------------------------------
-- 1. Structured Cospan Functor & Recursion Schemes
--------------------------------------------------------------------------------

-- | Specification of a verified coalgebraic periodic chain
-- @Prefix ∘ (B_0 ∘ B_1 ∘ ... ∘ B_{k-1}) ∘ Suffix@ where @k = rsCount >= 4@.
--
-- Every interior block @B_j@ (@0 <= j < k@) is strictly isomorphic to the
-- canonical block @B_0@ via the verified bijection @rsBlockMaps !! j@
-- (with @rsBlockMaps !! 0 == id@ on @rsCanonNodes@).
data RepeatSpec = RepeatSpec
  { -- | Number of strictly isomorphic interior blocks (@>= 4@).
    rsCount :: !Int,
    -- | Nodes of the canonical first periodic block @B_0@.
    rsCanonNodes :: ![Int],
    -- | Ordered boundary nodes leaving @Prefix@ into @B_0@.
    rsEntryBoundary :: ![Int],
    -- | Ordered boundary nodes leaving @B_0@ into @B_1@ (aligned 1-to-1 with @rsEntryBoundary@).
    rsExitBoundary :: ![Int],
    -- | Ordered boundary nodes leaving the last periodic block @B_{k-1}@ into @Suffix@.
    rsLastBoundary :: ![Int],
    -- | Computed loop-invariant nodes from @Prefix@ read by periodic blocks / @Suffix@.
    rsInvariantPorts :: ![Int],
    -- | All nodes belonging to @Prefix@ (including @rsEntryBoundary@ and @rsInvariantPorts@).
    rsPrefixNodes :: ![Int],
    -- | All nodes belonging to @Suffix@ (interior nodes strictly after @B_{k-1}@).
    rsSuffixNodes :: ![Int],
    -- | For each block @j in [0 .. rsCount - 1]@, exact bijection
    -- @(rsEntryBoundary ++ rsCanonNodes) -> (prevBoundary_j ++ B_j)@.
    rsBlockMaps :: ![IM.IntMap Int],
    -- | For each block @j in [0 .. rsCount - 1]@, the sorted list of interior nodes @B_j@.
    rsBlockNodes :: ![[Int]]
  }
  deriving stock (Eq, Show)

-- | Base functor of an open-DAG cospan decomposition.
data CospanF v b r
  = -- | Irreducible leaf bag (interior nodes + read-only ports).
    CSLeaf ![v]
  | -- | Parallel tensor product @G_1 ⊗_I ... ⊗_I G_k@ sharing boundary ports @b@.
    CSParallel !b ![r]
  | -- | Sequential composition @G_L ∘_S G_R@ glued along separator @b@.
    CSSeries !b !r !r
  | -- | Periodic chain @Prefix ∘ B_mid^m ∘ Suffix@ with verified isomorphism spec.
    CSRepeat !RepeatSpec !r !r !r
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

-- | Fixed point of 'CospanF'.
newtype CospanTree v b = FixCospan {unFixCospan :: CospanF v b (CospanTree v b)}
  deriving stock (Eq, Show)

-- | Catamorphism (structured cospan fold) over a decomposed DAG.
cataCospan :: (CospanF v b a -> a) -> CospanTree v b -> a
cataCospan alg = go
  where
    go (FixCospan f) = alg (fmap go f)

-- | Paramorphism over a decomposed DAG.
paraCospan :: (CospanF v b (CospanTree v b, a) -> a) -> CospanTree v b -> a
paraCospan alg = go
  where
    go (FixCospan f) = alg (fmap (\t -> (t, go t)) f)

-- | Total number of leaf bags in a 'CospanTree'.
cospanLeafCount :: CospanTree v b -> Int
cospanLeafCount = cataCospan $ \case
  CSLeaf _ -> 1
  CSParallel _ rs -> sum rs
  CSSeries _ l r -> l + r
  CSRepeat _ p m s -> p + m + s

-- | Largest leaf bag size in a 'CospanTree'.
cospanMaxLeafSize :: CospanTree v b -> Int
cospanMaxLeafSize = cataCospan $ \case
  CSLeaf vs -> length vs
  CSParallel _ rs -> foldl' max 0 rs
  CSSeries _ l r -> max l r
  CSRepeat _ p m s -> max p (max m s)

--------------------------------------------------------------------------------
-- 2. Abstract DAG View & Decomposition Configuration
--------------------------------------------------------------------------------

data DecompConfig = DecompConfig
  { -- | Minimum interior nodes before attempting series or periodic decomposition.
    dcMinSplitNodes :: !Int,
    -- | Minimum interior nodes on each side of a 'CSSeries' split.
    dcMinBagSize :: !Int,
    -- | Maximum separator width @|S|@ for 'CSSeries'.
    dcMaxSepWidth :: !Int,
    -- | Maximum boundary layout Cartesian product @∏ |L_s|@ for 'CSSeries' / 'CSRepeat'.
    dcMaxBoundaryStates :: !Int,
    -- | Minimum number of strictly isomorphic blocks for 'CSRepeat'.
    dcMinRepeatCount :: !Int,
    -- | Enable 'CSRepeat' coalgebraic periodic-chain quotienting.
    dcEnableRepeat :: !Bool,
    -- | Enable 'CSSeries' frontier-separator splitting.
    dcEnableSeries :: !Bool
  }
  deriving stock (Eq, Ord, Show)

defaultDecompConfig :: DecompConfig
defaultDecompConfig =
  DecompConfig
    { dcMinSplitNodes = 48,
      dcMinBagSize = 12,
      dcMaxSepWidth = 4,
      dcMaxBoundaryStates = 4,
      dcMinRepeatCount = 4,
      dcEnableRepeat = True,
      dcEnableSeries = True
    }

-- | Backend-independent structural view of an open DAG.
data DagView = DagView
  { -- | All node IDs (ports + interior) in topological order.
    dvNodes :: ![Int],
    -- | Directed edges @(src, dst)@.
    dvEdges :: ![(Int, Int)],
    -- | True for external read-only boundary ports (e.g., 'NKInput').
    dvIsPort :: !(Int -> Bool),
    -- | True for program output root nodes.
    dvIsRoot :: !(Int -> Bool),
    -- | True for effectful nodes requiring global sequential ordering.
    dvIsEffectful :: !(Int -> Bool),
    -- | Predicate returning True if two interior nodes in different port-removed
    -- components must be recoupled (e.g. high-BW shared-input horizontal fusion).
    dvCoupleNodes :: !(Int -> Int -> Bool),
    -- | Predicate returning True if an edge @(u, v)@ is safe to cut in 'CSSeries'
    -- (cannot vertically/row-locally/assoc-unpack fuse, inline, zcTr, or ST-handoff).
    dvEdgeCutSafe :: !(Int -> Int -> Bool),
    -- | Predicate returning True if an edge @(u, v)@ is safe to cut at a periodic
    -- iteration boundary in 'CSRepeat' (may relax deferred cross-barrier vertical edges).
    dvEdgeRepeatCutSafe :: !(Int -> Int -> Bool),
    -- | True if node @u@ is itself safe to serve as a separator boundary node
    -- (e.g., not an ineligible pseudo-node).
    dvNodeSepSafe :: !(Int -> Bool),
    -- | Number of candidate physical layouts @|L_u|@ if @u@ is chosen as a separator.
    dvLayoutCard :: !(Int -> Int),
    -- | Earliest mandatory-barrier wave rank @estPi(u)@ for topological frontier ordering.
    dvEstRank :: !(Int -> Int),
    -- | Exact structural node signature for Weisfeiler–Lehman coloring & isomorphism checks.
    dvNodeSig :: !(Int -> Int),
    -- | Exact structural edge signature @(u, v) -> sig@ for isomorphism checks.
    dvEdgeSig :: !(Int -> Int -> Int)
  }

--------------------------------------------------------------------------------
-- 3. Weisfeiler–Lehman Partition Refinement (LFP in Partition Lattice)
--------------------------------------------------------------------------------

-- | Bounded Weisfeiler–Lehman 1-WL color refinement in the finite partition
-- lattice. Runs up to @maxRounds@ refinement steps and stops immediately at
-- the exact fixed point when the number of color classes stabilizes.
wlColorRefine ::
  Int ->
  [Int] ->
  [(Int, Int)] ->
  (Int -> Int) ->
  (Int -> Int -> Int) ->
  IM.IntMap Int
wlColorRefine maxRounds nodeIds edges nodeSig edgeSig =
  let inAdj =
        foldl'
          (\m (u, v) -> IM.insertWith (++) v [(u, edgeSig u v)] m)
          IM.empty
          edges
      outAdj =
        foldl'
          (\m (u, v) -> IM.insertWith (++) u [(v, edgeSig u v)] m)
          IM.empty
          edges
      initKeys = [(nid, nodeSig nid) | nid <- nodeIds]
      (initCols, initClasses) = compressKeys initKeys
      go !roundIdx !cols !nClasses
        | roundIdx >= maxRounds = cols
        | otherwise =
            let stepKey nid =
                  let c0 = IM.findWithDefault 0 nid cols
                      inMs = sort [(IM.findWithDefault 0 u cols, es) | (u, es) <- IM.findWithDefault [] nid inAdj]
                      outMs = sort [(IM.findWithDefault 0 w cols, es) | (w, es) <- IM.findWithDefault [] nid outAdj]
                   in (c0, inMs, outMs)
                nextKeys = [(nid, stepKey nid) | nid <- nodeIds]
                (cols', nClasses') = compressKeys nextKeys
             in if nClasses' <= nClasses
                  then cols
                  else go (roundIdx + 1) cols' nClasses'
   in go 0 initCols initClasses
  where
    compressKeys :: (Ord k) => [(Int, k)] -> (IM.IntMap Int, Int)
    compressKeys pairs =
      let uniq = Set.toAscList (Set.fromList (map snd pairs))
          keyToId = Map.fromList (zip uniq [0 :: Int ..])
          colMap = IM.fromList [(nid, keyToId Map.! k) | (nid, k) <- pairs]
       in (colMap, Map.size keyToId)

--------------------------------------------------------------------------------
-- 4. Parallel Decomposition (Input-Port-Removed WCC Tensor Product)
--------------------------------------------------------------------------------

-- | Split an open DAG into parallel branches @G_1 ⊗_I ... ⊗_I G_k@ by
-- removing read-only boundary ports ('dvIsPort'), computing weakly connected
-- components on interior vertices, and recoupling components whenever they
-- share effectful nodes or a 'dvCoupleNodes' edge.
--
-- Returns @(sharedPorts, branchNodeLists)@ where each branch node list
-- contains its disjoint interior nodes plus all boundary ports read by its
-- interior nodes.
decomposeParallel :: DagView -> ([Int], [[Int]])
decomposeParallel dv =
  let allNodes = dvNodes dv
      interior = [v | v <- allNodes, not (dvIsPort dv v)]
      intSet = IS.fromList interior
      portSet = IS.fromList [v | v <- allNodes, dvIsPort dv v]
   in if length interior <= 4
        then ([], [allNodes])
        else
          let -- Undirected adjacency strictly among interior vertices
              baseAdj =
                foldl'
                  ( \m (u, v) ->
                      if IS.member u intSet && IS.member v intSet
                        then IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                        else m
                  )
                  IM.empty
                  (dvEdges dv)
              -- Link effectful interior nodes so global effect order stays in one branch
              effIds = sort [v | v <- interior, dvIsEffectful dv v]
              linkChain adj xs =
                foldl'
                  (\m (a, b) -> IM.insertWith (++) a [b] (IM.insertWith (++) b [a] m))
                  adj
                  (zip xs (drop 1 xs))
              adj1 = linkChain baseAdj effIds
              -- Step 1: initial WCCs on interior nodes
              rawComps = undirectedWCCs interior adj1
           in if length rawComps <= 1
                then ([], [allNodes])
                else
                  -- Step 2: recouple components sharing a high-BW coupled port consumer
                  let compOf =
                        IM.fromList
                          [(v, cid) | (cid, comp) <- zip [0 :: Int ..] rawComps, v <- comp]
                      -- Collect consumers of each port, grouped by port
                      portConsumers =
                        foldl'
                          ( \m (u, v) ->
                              if IS.member u portSet && IS.member v intSet
                                then IM.insertWith (++) u [v] m
                                else m
                          )
                          IM.empty
                          (dvEdges dv)
                      -- Union-find over component IDs [0 .. numComps - 1]
                      nComps = length rawComps
                      ufPairs =
                        [ (cu, cv)
                          | cons <- IM.elems portConsumers,
                            let uCons = IS.toList (IS.fromList cons),
                            length uCons >= 2,
                            (a, b) <- orderedPairs uCons,
                            let cu = IM.findWithDefault 0 a compOf,
                            let cv = IM.findWithDefault 0 b compOf,
                            cu /= cv,
                            dvCoupleNodes dv a b
                        ]
                      compAdj =
                        foldl'
                          (\m (c1, c2) -> IM.insertWith (++) c1 [c2] (IM.insertWith (++) c2 [c1] m))
                          IM.empty
                          ufPairs
                      mergedCompGroups = undirectedWCCs [0 .. nComps - 1] compAdj
                      compArr = IM.fromList (zip [0 :: Int ..] rawComps)
                      mergedInteriors =
                        [ sort (concatMap (compArr IM.!) grp)
                          | grp <- mergedCompGroups
                        ]
                   in if length mergedInteriors <= 1
                        then ([], [allNodes])
                        else
                          let -- Attach needed boundary ports to each branch
                              inPortsOf =
                                foldl'
                                  ( \m (u, v) ->
                                      if IS.member u portSet && IS.member v intSet
                                        then IM.insertWith IS.union v (IS.singleton u) m
                                        else m
                                  )
                                  IM.empty
                                  (dvEdges dv)
                              branchWithPorts intNodes =
                                let pSet =
                                      foldl'
                                        (\acc v -> IS.union acc (IM.findWithDefault IS.empty v inPortsOf))
                                        IS.empty
                                        intNodes
                                    keepSet = IS.union pSet (IS.fromList intNodes)
                                 in ([v | v <- allNodes, IS.member v keepSet], pSet)
                              branchesAndPorts = map branchWithPorts mergedInteriors
                              -- Ports referenced by >= 2 branches
                              portUseCounts =
                                foldl'
                                  (\m (_, ps) -> IS.foldl' (\acc p -> IM.insertWith (+) p (1 :: Int) acc) m ps)
                                  IM.empty
                                  branchesAndPorts
                              sharedPorts = sort [p | (p, cnt) <- IM.toList portUseCounts, cnt >= 2]
                           in (sharedPorts, map fst branchesAndPorts)
  where
    orderedPairs [] = []
    orderedPairs (x : xs) = [(x, y) | y <- xs] <> orderedPairs xs

--------------------------------------------------------------------------------
-- 5. Coalgebraic Periodic Chain Detection (CSRepeat)
--------------------------------------------------------------------------------

-- | Detect a maximal coalgebraic periodic chain @Prefix ∘ B_0^m ∘ Suffix@
-- (@m >= dcMinRepeatCount@) using local 1-WL coloring, monotone pivot-epoch
-- partitioning, and verified exact graph isomorphism bijections.
detectPeriodicChain :: DecompConfig -> DagView -> Maybe RepeatSpec
detectPeriodicChain cfg dv
  | not (dcEnableRepeat cfg) = Nothing
  | length interior < max (dcMinSplitNodes cfg) (dcMinRepeatCount cfg * 3) = Nothing
  | otherwise =
      let -- Build interior adjacency & reachability
          intOutAdj =
            foldl'
              ( \m (u, v) ->
                  if IS.member u intSet && IS.member v intSet
                    then IM.insertWith IS.union u (IS.singleton v) m
                    else m
              )
              (IM.fromList [(v, IS.empty) | v <- interior])
              (dvEdges dv)
          descMap = computeReach interior intOutAdj
          -- Local depth-1 WL colors (ignores distance-to-boundary so all interior
          -- loop steps get identical colors!)
          localCols = wlColorRefine 1 interior intEdges (dvNodeSig dv) (dvEdgeSig dv)
          -- Group interior nodes by local color
          byCol =
            foldl'
              (\m v -> IM.insertWith (++) (IM.findWithDefault 0 v localCols) [v] m)
              IM.empty
              interior
          -- Find candidate pivot chains: color classes of size >= minRep that form
          -- a strict total order p_1 ->+ p_2 ->+ ... ->+ p_L in the DAG!
          minRep = max 4 (dcMinRepeatCount cfg)
          pivotChains =
            [ (Down (length chain), chain)
              | vs <- IM.elems byCol,
                length vs >= minRep,
                Just chain <- [extractTotalChain descMap vs]
            ]
          candidates =
            [ spec
              | (_, chain) <- take 8 (sortOn fst pivotChains),
                Just spec <- [tryPivotChain cfg dv interior intSet portSet descMap chain]
            ]
       in case candidates of
            [] -> Nothing
            cs -> Just (maximumBy (comparing (\s -> rsCount s * length (rsCanonNodes s))) cs)
  where
    allNodes = dvNodes dv
    interior = [v | v <- allNodes, not (dvIsPort dv v)]
    intSet = IS.fromList interior
    portSet = IS.fromList [v | v <- allNodes, dvIsPort dv v]
    intEdges = [(u, v) | (u, v) <- dvEdges dv, IS.member u intSet && IS.member v intSet]

-- | Check whether a set of vertices @vs@ forms a strict total order under
-- reachability @descMap@; if so, return it in topological chain order.
extractTotalChain :: IM.IntMap IS.IntSet -> [Int] -> Maybe [Int]
extractTotalChain descMap vs =
  let vSet = IS.fromList vs
      n = length vs
      -- In a strict total order of size n, the number of descendants within vs
      -- takes every value n-1, n-2, ..., 0 uniquely.
      scored =
        [ (IS.size (IS.intersection vSet (IM.findWithDefault IS.empty v descMap)), v)
          | v <- vs
        ]
      sorted = sortOn (Down . fst) scored
   in if map fst sorted == [n - 1, n - 2 .. 0]
        then Just (map snd sorted)
        else Nothing

-- | Given a strictly ordered pivot chain @p_1 ->+ ... ->+ p_L@, partition the
-- interior DAG by monotone epoch @epoch(v) = max {k | p_k ->* v}@, locate the
-- longest contiguous run of strictly isomorphic blocks, and verify exact
-- boundary soundness and bijection isomorphisms.
tryPivotChain ::
  DecompConfig ->
  DagView ->
  [Int] ->
  IS.IntSet ->
  IS.IntSet ->
  IM.IntMap IS.IntSet ->
  [Int] ->
  Maybe RepeatSpec
tryPivotChain cfg dv interior intSet portSet descMap pivots =
  let numPiv = length pivots
      minRep = max 4 (dcMinRepeatCount cfg)
      -- epoch(v) = max { k in 1..numPiv | p_k ->* v }, or 0 if none.
      epochMap =
        foldl'
          ( \acc (k, pk) ->
              let acc1 = IM.insert pk k acc
                  ds = IM.findWithDefault IS.empty pk descMap
               in IS.foldl' (\m v -> IM.insert v k m) acc1 ds
          )
          (IM.fromList [(v, 0 :: Int) | v <- interior])
          (zip [1 .. numPiv] pivots)
      blocksByEpoch =
        foldl'
          (\m v -> IM.insertWith (++) (IM.findWithDefault 0 v epochMap) [v] m)
          IM.empty
          interior
      blockOf k = sort (IM.findWithDefault [] k blocksByEpoch)
      -- Quick structural fingerprint for each epoch block k in [1 .. numPiv - 1]
      blockFp k =
        let bs = blockOf k
         in (length bs, sort (map (dvNodeSig dv) bs))
      -- Find longest contiguous run [kLo .. kHi] inside [1 .. numPiv - 1] with
      -- identical fingerprint, non-root, non-effectful, size >= 2.
      validEpoch k =
        let bs = blockOf k
         in length bs >= 2
              && not (any (dvIsRoot dv) bs)
              && not (any (dvIsEffectful dv) bs)
      runs = findContiguousRuns validEpoch blockFp [1 .. numPiv - 1]
      bestRuns =
        sortOn (\(lo, hi) -> Down (hi - lo + 1)) $
          filter (\(lo, hi) -> hi - lo + 1 >= minRep) runs
      tryRun (kLo, kHi) =
        let candidates =
              [(kLo, kHi)]
                <> [(kLo + 1, kHi) | kHi - kLo >= minRep]
                <> [(kLo, kHi - 1) | kHi - kLo >= minRep]
                <> [(kLo + 1, kHi - 1) | kHi - kLo - 1 >= minRep]
            go [] = Nothing
            go ((lo, hi) : rs) =
              case buildVerifiedRepeat cfg dv interior intSet portSet epochMap blockOf pivots lo hi of
                Just spec -> Just spec
                Nothing -> go rs
         in go candidates
   in case bestRuns of
        [] -> Nothing
        (r : _) -> tryRun r

findContiguousRuns :: (Eq fp) => (Int -> Bool) -> (Int -> fp) -> [Int] -> [(Int, Int)]
findContiguousRuns isOk fpOf = go Nothing
  where
    go cur [] = case cur of
      Just (lo, hi, _) -> [(lo, hi)]
      Nothing -> []
    go cur (k : ks)
      | not (isOk k) =
          case cur of
            Just (lo, hi, _) -> (lo, hi) : go Nothing ks
            Nothing -> go Nothing ks
      | otherwise =
          let fp = fpOf k
           in case cur of
                Just (lo, hi, fpPrev)
                  | fp == fpPrev && k == hi + 1 -> go (Just (lo, k, fpPrev)) ks
                  | otherwise -> (lo, hi) : go (Just (k, k, fp)) ks
                Nothing -> go (Just (k, k, fp)) ks

-- | Verify full graph isomorphism, boundary soundness, invariant port
-- consistency, and layout product bound for the epoch run @[kLo .. kHi]@.
buildVerifiedRepeat ::
  DecompConfig ->
  DagView ->
  [Int] ->
  IS.IntSet ->
  IS.IntSet ->
  IM.IntMap Int ->
  (Int -> [Int]) ->
  [Int] ->
  Int ->
  Int ->
  Maybe RepeatSpec
buildVerifiedRepeat cfg dv interior intSet portSet epochMap blockOf pivots kLo kHi =
  let edges = dvEdges dv
      kCount = kHi - kLo + 1
      prefixNodes = sort [v | v <- interior, IM.findWithDefault 0 v epochMap < kLo]
      suffixNodes = sort [v | v <- interior, IM.findWithDefault 0 v epochMap > kHi]
      prefixSet = IS.fromList prefixNodes
      suffixSet = IS.fromList suffixNodes
      blockSets = IM.fromList [(k, IS.fromList (blockOf k)) | k <- [kLo .. kHi]]
      -- Classify edges entering each block B_k (k in [kLo .. kHi]):
      -- Must come ONLY from:
      --   (a) global read-only ports (portSet),
      --   (b) loop-invariant prefix nodes (prefixSet with epoch < kLo - 1, OR
      --       if epoch == kLo - 1 and read by >= 2 blocks in [kLo..kHi]),
      --   (c) immediate predecessor block B_{k-1} (or prefixSet for k == kLo),
      --   (d) internal edges inside B_k.
      -- And edges leaving B_k must go ONLY to B_k or B_{k+1} (or suffixSet for k == kHi).
      -- First check: no edges from B_k (k < kHi) to B_{k'} with k' > k + 1 or to suffixSet!
      noSkipOut =
        all
          ( \(u, v) ->
              let eu = IM.findWithDefault (-1) u epochMap
                  ev = IM.findWithDefault (-1) v epochMap
               in not (eu >= kLo && eu <= kHi && IS.member u intSet && IS.member v intSet)
                    || ( if eu < kHi
                           then ev == eu || ev == eu + 1
                           else ev == eu || IS.member v suffixSet
                       )
          )
          edges
      -- Determine invariant prefix nodes: nodes in prefixSet read by any B_k with k > kLo,
      -- OR read by both B_{kLo} and suffixSet.
      invPortsSet =
        IS.fromList
          [ u
            | (u, v) <- edges,
              IS.member u prefixSet,
              let ev = IM.findWithDefault (-1) v epochMap,
              (ev > kLo && ev <= kHi) || IS.member v suffixSet
          ]
      -- Ensure every node in prefixSet read by B_k for k > kLo is treated as invariant
      -- (and thus fixed identically across all blocks), NOT part of the rolling state S_{k-1}.
      fixedSet = IS.union portSet invPortsSet
      -- Rolling state boundary entering B_k (for k = kLo .. kHi) and leaving B_k:
      -- S_{k-1} = { u not in fixedSet, u not in B_k | exists v in B_k with (u, v) in E }
      inBoundaryOf k =
        let bk = blockSets IM.! k
         in IS.toAscList $
              IS.fromList
                [ u
                  | (u, v) <- edges,
                    IS.member v bk,
                    not (IS.member u bk),
                    not (IS.member u fixedSet)
                ]
      outBoundaryOf k =
        let bk = blockSets IM.! k
            nextSet = if k < kHi then blockSets IM.! (k + 1) else suffixSet
         in IS.toAscList $
              IS.fromList
                [ u
                  | (u, v) <- edges,
                    IS.member u bk,
                    IS.member v nextSet
                ]
      -- Check: for every k in [kLo + 1 .. kHi], every u in inBoundaryOf k MUST live in B_{k-1}!
      strictPrevOnly =
        all
          ( \k ->
              let prevSet = blockSets IM.! (k - 1)
               in all (`IS.member` prevSet) (inBoundaryOf k)
          )
          [kLo + 1 .. kHi]
      -- Check: for k == kLo, every u in inBoundaryOf kLo must live in prefixSet
      entryInPrefix = all (`IS.member` prefixSet) (inBoundaryOf kLo)
      -- Check boundary widths and soundness
      sEntry = inBoundaryOf kLo
      sExit0 = outBoundaryOf kLo
      allBoundariesOk =
        not (null sEntry)
          && length sEntry <= dcMaxSepWidth cfg + 2
          && length sEntry == length sExit0
          && all (\k -> length (inBoundaryOf k) == length sEntry) [kLo .. kHi]
          && all (\k -> length (outBoundaryOf k) == length sEntry) [kLo .. kHi - 1]
          && all (\s -> dvNodeSepSafe dv s) (sEntry <> concatMap outBoundaryOf [kLo .. kHi] <> IS.toList invPortsSet)
          && product (map (dvLayoutCard dv) sEntry) <= dcMaxBoundaryStates cfg
          && all (\s -> dvLayoutCard dv s == 1) (IS.toList invPortsSet)
      -- Check all cross-boundary edges satisfy dvEdgeRepeatCutSafe
      crossEdgesOk =
        all
          ( \(u, v) ->
              let eu = IM.findWithDefault (-1) u epochMap
                  ev = IM.findWithDefault (-1) v epochMap
               in if IS.member u intSet && IS.member v intSet && eu /= ev
                    then
                      if (eu < kLo && ev >= kLo) || (eu >= kLo && eu <= kHi && ev > eu)
                        then dvEdgeRepeatCutSafe dv u v
                        else True
                    else True
          )
          edges
      -- Effectful ordering check: no effectful nodes inside periodic blocks (already ensured),
      -- and if both prefix and suffix have effectful nodes, maxEff(prefix) < minEff(suffix).
      effPref = [v | v <- prefixNodes, dvIsEffectful dv v]
      effSuff = [v | v <- suffixNodes, dvIsEffectful dv v]
      effOk = null effPref || null effSuff || maximum effPref < minimum effSuff
   in if not (noSkipOut && strictPrevOnly && entryInPrefix && allBoundariesOk && crossEdgesOk && effOk)
        then Nothing
        else
          -- Compute and verify exact graph isomorphisms phi_j : (sEntry ++ B_{kLo}) -> (s_{j-1} ++ B_{kLo + j})
          let canonNodes = blockOf kLo
              canonPivot = pivots !! (kLo - 1)
              -- Build local edge maps for each block k (internal + from inBoundary + from fixedSet)
              blockEdgesOf k =
                let bk = blockSets IM.! k
                    inB = IS.fromList (inBoundaryOf k)
                 in [ (u, v, dvEdgeSig dv u v)
                      | (u, v) <- edges,
                        IS.member v bk,
                        IS.member u bk || IS.member u inB || IS.member u fixedSet
                    ]
              canonEdges = blockEdgesOf kLo
              canonInB = IS.fromList sEntry
              -- Match B_{kLo} -> B_k for each k in [kLo + 1 .. kHi]
              matchStep k =
                let targetNodes = blockOf k
                    targetPivot = pivots !! (k - 1)
                    targetInB = IS.fromList (inBoundaryOf k)
                    targetEdges = blockEdgesOf k
                 in findBlockIso
                      dv
                      fixedSet
                      canonInB
                      canonNodes
                      canonPivot
                      canonEdges
                      targetInB
                      targetNodes
                      targetPivot
                      targetEdges
              mMaps = traverse matchStep [kLo + 1 .. kHi]
           in case mMaps of
                Just tailMaps@(phi1 : _) ->
                  let idMap = IM.fromList [(v, v) | v <- sEntry <> canonNodes]
                      allMaps = idMap : tailMaps
                      -- Verify rolling boundary alignment:
                      -- phi_1 maps every s_in in sEntry to a node in inBoundaryOf (kLo + 1) == sExit0,
                      -- uniquely determining align(s_in) = phi_1(s_in).
                      alignedExit0 = [phi1 IM.! s | s <- sEntry]
                      exit0Set = IS.fromList sExit0
                      alignmentConsistent =
                        IS.fromList alignedExit0 == exit0Set
                          && all
                            ( \(phiPrev, phiCur) ->
                                all
                                  (\(sIn, sOut0) -> IM.lookup sIn phiCur == IM.lookup sOut0 phiPrev)
                                  (zip sEntry alignedExit0)
                            )
                            (zip allMaps tailMaps)
                      -- Also check sEntry and alignedExit0 have identical node signatures and layout cards
                      sigLayoutOk =
                        all
                          (\(sIn, sOut0) -> dvNodeSig dv sIn == dvNodeSig dv sOut0 && dvLayoutCard dv sIn == dvLayoutCard dv sOut0)
                          (zip sEntry alignedExit0)
                      lastMap = foldl' (\_ x -> x) idMap tailMaps
                      alignedLast = [lastMap IM.! sOut0 | sOut0 <- alignedExit0]
                   in if not (alignmentConsistent && sigLayoutOk)
                        then Nothing
                        else
                          Just
                            RepeatSpec
                              { rsCount = kCount,
                                rsCanonNodes = canonNodes,
                                rsEntryBoundary = sEntry,
                                rsExitBoundary = alignedExit0,
                                rsLastBoundary = alignedLast,
                                rsInvariantPorts = IS.toAscList invPortsSet,
                                rsPrefixNodes = prefixNodes,
                                rsSuffixNodes = suffixNodes,
                                rsBlockMaps = allMaps,
                                rsBlockNodes = [blockOf k | k <- [kLo .. kHi]]
                              }
                _ -> Nothing

-- | Exact backtracking isomorphism solver between canonical block @(B_0, inB_0)@
-- and target block @(B_k, inB_k)@, seeded by the unique pivot pair @(piv0 -> pivK)@.
-- All fixed ports (global 'NKInput's + invariant prefix nodes) map to themselves.
findBlockIso ::
  DagView ->
  IS.IntSet -> -- fixedSet
  IS.IntSet -> -- canonInB
  [Int] -> -- canonNodes
  Int -> -- canonPivot
  [(Int, Int, Int)] -> -- canonEdges (u, v, sig)
  IS.IntSet -> -- targetInB
  [Int] -> -- targetNodes
  Int -> -- targetPivot
  [(Int, Int, Int)] -> -- targetEdges (u, v, sig)
  Maybe (IM.IntMap Int)
findBlockIso dv fixedSet canonInB canonNodes canonPivot canonEdges targetInB targetNodes targetPivot targetEdges
  | length canonNodes /= length targetNodes = Nothing
  | IS.size canonInB /= IS.size targetInB = Nothing
  | length canonEdges /= length targetEdges = Nothing
  | dvNodeSig dv canonPivot /= dvNodeSig dv targetPivot = Nothing
  | otherwise =
      let canonAll = IS.toAscList canonInB <> canonNodes
          targetAll = IS.toAscList targetInB <> targetNodes
          canonAllSet = IS.fromList canonAll
          targetEdgeSet = Set.fromList targetEdges
          -- Precompute per-node in/out edge profiles for fast pruning
          mkAdj es =
            let inM = foldl' (\m (u, v, s) -> IM.insertWith (++) v [(u, s)] m) IM.empty es
                outM = foldl' (\m (u, v, s) -> IM.insertWith (++) u [(v, s)] m) IM.empty es
             in (inM, outM)
          (cIn, cOut) = mkAdj canonEdges
          (tIn, tOut) = mkAdj targetEdges
          nodeProf inM outM inBSet v =
            ( IS.member v inBSet,
              dvNodeSig dv v,
              sort [if IS.member u fixedSet then (0 :: Int, u, s) else (1, dvNodeSig dv u, s) | (u, s) <- IM.findWithDefault [] v inM],
              sort [(dvNodeSig dv w, s) | (w, s) <- IM.findWithDefault [] v outM]
            )
          tByProf =
            foldl'
              (\m v -> Map.insertWith (++) (nodeProf tIn tOut targetInB v) [v] m)
              Map.empty
              targetAll
          candsFor u =
            if u == canonPivot
              then [targetPivot]
              else Map.findWithDefault [] (nodeProf cIn cOut canonInB u) tByProf
          -- Check that every node has at least one candidate
          candList = [(u, candsFor u) | u <- canonAll]
          -- Order search: pivot first, then most constrained (fewest candidates)
          ordered = sortOn (\(u, cs) -> (if u == canonPivot then (0 :: Int) else 1, length cs, u)) candList
          -- Check consistency of assigning u -> tv against already-assigned neighbors
          consistent mp u tv =
            let inOk =
                  all
                    ( \(p, s) ->
                        if IS.member p fixedSet
                          then Set.member (p, tv, s) targetEdgeSet
                          else case IM.lookup p mp of
                            Just tp -> Set.member (tp, tv, s) targetEdgeSet
                            Nothing -> True
                    )
                    (IM.findWithDefault [] u cIn)
                outOk =
                  all
                    ( \(w, s) ->
                        case IM.lookup w mp of
                          Just tw -> Set.member (tv, tw, s) targetEdgeSet
                          Nothing -> True
                    )
                    (IM.findWithDefault [] u cOut)
             in inOk && outOk
          -- Deterministic bounded backtracking (cap 512 steps to stay O(1) ms)
          go :: Int -> IM.IntMap Int -> IS.IntSet -> [(Int, [Int])] -> (Int, Maybe (IM.IntMap Int))
          go !budget mp _ [] =
            -- Final full edge-set verification
            let mappedEdges =
                  Set.fromList
                    [ (if IS.member u fixedSet then u else mp IM.! u, mp IM.! v, s)
                      | (u, v, s) <- canonEdges,
                        IS.member u fixedSet || IS.member u canonAllSet
                    ]
             in if mappedEdges == targetEdgeSet
                  then (budget, Just mp)
                  else (budget, Nothing)
          go !budget _ _ _ | budget <= 0 = (0, Nothing)
          go !budget mp used ((u, cs) : rest) = tryCands budget cs
            where
              tryCands !b [] = (b, Nothing)
              tryCands !b (tv : more)
                | b <= 0 = (0, Nothing)
                | IS.member tv used = tryCands b more
                | not (consistent mp u tv) = tryCands b more
                | otherwise =
                    let (b', res) = go (b - 1) (IM.insert u tv mp) (IS.insert tv used) rest
                     in case res of
                          Just ans -> (b', Just ans)
                          Nothing -> tryCands b' more
       in if any (null . snd) candList
            then Nothing
            else snd (go 512 IM.empty IS.empty ordered)

--------------------------------------------------------------------------------
-- 6. Sequential Frontier-Separator Decomposition (CSSeries)
--------------------------------------------------------------------------------

-- | Find a balanced directed barrier separator @S@ (@1 <= |S| <= dcMaxSepWidth@)
-- partitioning an open DAG into @G_L ∘_S G_R@ with zero backward edges, zero
-- bypass edges, bounded boundary layout product, and zero cross-cut fusion loss.
--
-- Returns @Just (sepNodes, leftAllNodes, rightAllNodes)@ where @leftAllNodes@
-- contains @L@ (including @S@ as outputs) + ports read by @L@, and
-- @rightAllNodes@ contains @R@ + @S@ (as boundary ports) + ports read by @R@.
decomposeSeries :: DecompConfig -> DagView -> Maybe ([Int], [Int], [Int])
decomposeSeries cfg dv
  | not (dcEnableSeries cfg) = Nothing
  | length interior < dcMinSplitNodes cfg = Nothing
  | otherwise =
      let nInt = length interior
          minBag = dcMinBagSize cfg
          maxW = dcMaxSepWidth cfg
          maxStates = dcMaxBoundaryStates cfg
          -- Wave-ordered topological sort of interior nodes (Kahn's algorithm with
          -- priority key (estRank v, v) so parallel same-wave ops stay contiguous).
          intOut =
            foldl'
              ( \m (u, v) ->
                  if IS.member u intSet && IS.member v intSet
                    then IM.insertWith (++) u [v] m
                    else m
              )
              IM.empty
              (dvEdges dv)
          inDeg0 =
            foldl'
              ( \m (u, v) ->
                  if IS.member u intSet && IS.member v intSet
                    then IM.insertWith (+) v (1 :: Int) m
                    else m
              )
              (IM.fromList [(v, 0 :: Int) | v <- interior])
              (dvEdges dv)
          topo = kahnWaveOrder dv interior intOut inDeg0
          -- Precompute for each interior node v: the max topological position among
          -- its interior consumers (so v enters the frontier S when placed in L
          -- and leaves S once pos >= maxConsPos v!).
          posOf = IM.fromList (zip topo [0 :: Int ..])
          maxConsPos =
            IM.fromList
              [ ( u,
                  case IM.findWithDefault [] u intOut of
                    [] -> -1 :: Int
                    ws -> maximum [posOf IM.! w | w <- ws]
                )
                | u <- topo
              ]
          intOutSet =
            foldl'
              ( \m (u, v) ->
                  if IS.member u intSet && IS.member v intSet
                    then IM.insertWith IS.union u (IS.singleton v) m
                    else m
              )
              (IM.fromList [(v, IS.empty) | v <- interior])
              (dvEdges dv)
          descMap = computeReach topo intOutSet
          -- Sweep split index i in [1 .. nInt - 1] maintaining active frontier S_i:
          --   L_i = topo[0 .. i-1], R_i = topo[i .. nInt-1]
          --   S_i = { u in L_i | maxConsPos u >= i }
          sweep _ _ [] = []
          sweep !i !front (u : rest) =
            let -- Remove nodes whose last consumer is now in L (at pos i)
                front1 = IS.filter (\s -> (maxConsPos IM.! s) > i) front
                -- Add u if it has any consumer at pos > i
                front2 = if (maxConsPos IM.! u) > i then IS.insert u front1 else front1
                leftSz = i + 1
                rightSz = nInt - leftSz
                cand =
                  if leftSz >= minBag && rightSz >= minBag
                    then
                      let sList = IS.toAscList front2
                          sWidth = length sList
                       in if sWidth >= 1 && sWidth <= maxW
                            && all (dvNodeSepSafe dv) sList
                            then
                              let layProd = product (map (dvLayoutCard dv) sList)
                               in if layProd <= maxStates
                                    then [(layProd, sWidth, max leftSz rightSz, leftSz, sList)]
                                    else []
                            else []
                    else []
             in cand <> sweep (i + 1) front2 rest
          rawCands = sweep 0 IS.empty topo
          -- Filter candidates for exact cross-cut edge safety & effectful monotonicity
          isValidCand (_, _, _, leftSz, sList) =
            let leftSet = IS.fromList (take leftSz topo)
                rightSet = IS.fromList (drop leftSz topo)
                sSet = IS.fromList sList
                -- Every edge (u, v) from leftSet to rightSet must start in sSet and be cut-safe
                edgesOk =
                  all
                    ( \(u, v) ->
                        not (IS.member u leftSet && IS.member v rightSet)
                          || (IS.member u sSet && dvEdgeCutSafe dv u v)
                    )
                    (dvEdges dv)
                -- Effectful nodes: all effectful in left must have smaller ID than all effectful in right
                effL = [v | v <- IS.toList leftSet, dvIsEffectful dv v]
                effR = [v | v <- IS.toList rightSet, dvIsEffectful dv v]
                effOrderOk = null effL || null effR || maximum effL < minimum effR
                -- Avoid splitting two incomparable nodes that would horizontally fuse across a shared high-BW port
                noBrokenHoriz =
                  let portCons =
                        foldl'
                          ( \m (u, v) ->
                              if IS.member u portSet && IS.member v intSet
                                then IM.insertWith (++) u [v] m
                                else m
                          )
                          IM.empty
                          (dvEdges dv)
                   in all
                        ( \cons ->
                            let lCs = filter (`IS.member` leftSet) cons
                                rCs = filter (`IS.member` rightSet) cons
                             in null lCs
                                  || null rCs
                                  || not
                                    ( any
                                        ( \a ->
                                            let aDesc = IM.findWithDefault IS.empty a descMap
                                             in any (\b -> not (IS.member b aDesc) && dvCoupleNodes dv a b) rCs
                                        )
                                        lCs
                                    )
                        )
                        (IM.elems portCons)
             in edgesOk && effOrderOk && noBrokenHoriz
          validCands = filter isValidCand rawCands
       in case validCands of
            [] -> Nothing
            cs ->
              let (_, _, _, bestLeftSz, bestSep) =
                    minimumBy (comparing (\(lp, sw, bal, _, _) -> (lp, sw, bal))) cs
                  leftInt = IS.fromList (take bestLeftSz topo)
                  rightInt = IS.fromList (drop bestLeftSz topo)
                  sepSet = IS.fromList bestSep
                  inPortsOf targetSet =
                    IS.fromList
                      [ u
                        | (u, v) <- dvEdges dv,
                          IS.member u portSet,
                          IS.member v targetSet
                      ]
                  leftKeep = IS.union leftInt (inPortsOf leftInt)
                  rightKeep = IS.union (IS.union rightInt sepSet) (inPortsOf rightInt)
                  leftAll = [v | v <- allNodes, IS.member v leftKeep]
                  rightAll = [v | v <- allNodes, IS.member v rightKeep]
               in Just (bestSep, leftAll, rightAll)
  where
    allNodes = dvNodes dv
    interior = [v | v <- allNodes, not (dvIsPort dv v)]
    intSet = IS.fromList interior
    portSet = IS.fromList [v | v <- allNodes, dvIsPort dv v]

--------------------------------------------------------------------------------
-- 7. Full Recursive Cospan Tree Builder
--------------------------------------------------------------------------------

-- | Recursively decompose an open DAG into a 'CospanTree':
--
-- 1. First attempt 'CSParallel' (input-port-removed WCCs).
-- 2. If single component and large enough, attempt 'CSRepeat' (coalgebraic
--    periodic-chain quotienting).
-- 3. Otherwise attempt 'CSSeries' (balanced directed frontier separator).
-- 4. Otherwise emit 'CSLeaf'.
decomposeDag :: DecompConfig -> DagView -> CospanTree Int [Int]
decomposeDag cfg dv = go (0 :: Int) dv
  where
    go !depth curDv
      | depth >= 16 = FixCospan (CSLeaf (dvNodes curDv))
      | otherwise =
          -- 1. Parallel tensor product
          case decomposeParallel curDv of
            (sharedPorts, branches@(_ : _ : _)) ->
              let subTrees = map (\ns -> go (depth + 1) (restrictDag curDv ns IS.empty)) branches
               in FixCospan (CSParallel sharedPorts subTrees)
            _ ->
              -- 2. Coalgebraic periodic chain quotient
              case detectPeriodicChain cfg curDv of
                Just rSpec ->
                  let portSet = IS.fromList [v | v <- dvNodes curDv, dvIsPort curDv v]
                      prefInt = IS.fromList (rsPrefixNodes rSpec)
                      midInt = IS.fromList (rsCanonNodes rSpec)
                      suffInt = IS.fromList (rsSuffixNodes rSpec)
                      entryB = IS.fromList (rsEntryBoundary rSpec)
                      lastB = IS.fromList (rsLastBoundary rSpec)
                      invSet = IS.fromList (rsInvariantPorts rSpec)
                      portsFor s =
                        IS.fromList
                          [ u
                            | (u, v) <- dvEdges curDv,
                              IS.member u portSet,
                              IS.member v s
                          ]
                      prefNodes =
                        let keep = IS.union prefInt (portsFor prefInt)
                         in [v | v <- dvNodes curDv, IS.member v keep]
                      midNodes =
                        let keep = IS.unions [midInt, entryB, invSet, portsFor midInt]
                         in [v | v <- dvNodes curDv, IS.member v keep]
                      suffNodes =
                        let keep = IS.unions [suffInt, lastB, invSet, portsFor suffInt]
                         in [v | v <- dvNodes curDv, IS.member v keep]
                      prefTree = go (depth + 1) (restrictDag curDv prefNodes IS.empty)
                      midTree = FixCospan (CSLeaf midNodes)
                      suffTree = go (depth + 1) (restrictDag curDv suffNodes (IS.union lastB invSet))
                   in FixCospan (CSRepeat rSpec prefTree midTree suffTree)
                Nothing ->
                  -- 3. Directed frontier separator series composition
                  case decomposeSeries cfg curDv of
                    Just (sepNodes, leftNodes, rightNodes) ->
                      let sepSet = IS.fromList sepNodes
                          leftTree = go (depth + 1) (restrictDag curDv leftNodes IS.empty)
                          rightTree = go (depth + 1) (restrictDag curDv rightNodes sepSet)
                       in FixCospan (CSSeries sepNodes leftTree rightTree)
                    Nothing ->
                      FixCospan (CSLeaf (dvNodes curDv))

-- | Restrict a 'DagView' to a subset of nodes, turning any nodes in
-- @promotedPorts@ (e.g. a 'CSSeries' separator @S@ on the right-hand side)
-- into read-only boundary ports with incoming edges dropped.
restrictDag :: DagView -> [Int] -> IS.IntSet -> DagView
restrictDag dv keepNodes promotedPorts =
  let keepSet = IS.fromList keepNodes
      subEdges =
        [ (u, v)
          | (u, v) <- dvEdges dv,
            IS.member u keepSet,
            IS.member v keepSet,
            not (IS.member v promotedPorts)
        ]
   in dv
        { dvNodes = keepNodes,
          dvEdges = subEdges,
          dvIsPort = \v -> IS.member v promotedPorts || dvIsPort dv v,
          dvIsRoot = \v -> not (IS.member v promotedPorts) && dvIsRoot dv v,
          dvIsEffectful = \v -> not (IS.member v promotedPorts) && dvIsEffectful dv v
        }

--------------------------------------------------------------------------------
-- 8. Internal Graph Helpers
--------------------------------------------------------------------------------

undirectedWCCs :: [Int] -> IM.IntMap [Int] -> [[Int]]
undirectedWCCs nodeIds adj = go IS.empty nodeIds
  where
    bfs vis [] = ([], vis)
    bfs vis (q : qs)
      | IS.member q vis = bfs vis qs
      | otherwise =
          let vis' = IS.insert q vis
              nbrs = filter (`IS.notMember` vis') (IM.findWithDefault [] q adj)
              (rest, vis'') = bfs vis' (qs <> nbrs)
           in (q : rest, vis'')
    go _ [] = []
    go vis (u : us)
      | IS.member u vis = go vis us
      | otherwise =
          let (comp, vis') = bfs vis [u]
           in sort comp : go vis' us

computeReach :: [Int] -> IM.IntMap IS.IntSet -> IM.IntMap IS.IntSet
computeReach topoNodes outAdj =
  foldl' step IM.empty (reverse topoNodes)
  where
    step acc u =
      let nbrs = IM.findWithDefault IS.empty u outAdj
          r = IS.foldl' (\s w -> IS.union s (IM.findWithDefault IS.empty w acc)) nbrs nbrs
       in IM.insert u r acc

kahnWaveOrder :: DagView -> [Int] -> IM.IntMap [Int] -> IM.IntMap Int -> [Int]
kahnWaveOrder dv nodes outAdj inDeg0 =
  let ready0 = Set.fromList [(dvEstRank dv v, v) | v <- nodes, IM.findWithDefault 0 v inDeg0 == 0]
   in go inDeg0 ready0
  where
    go inDeg ready =
      case Set.minView ready of
        Nothing -> []
        Just ((_, u), readyRest) ->
          let (inDeg', ready') =
                foldl'
                  ( \(idM, rSet) w ->
                      let d' = IM.findWithDefault 1 w idM - 1
                          idM' = IM.insert w d' idM
                          rSet' = if d' == 0 then Set.insert (dvEstRank dv w, w) rSet else rSet
                       in (idM', rSet')
                  )
                  (inDeg, readyRest)
                  (IM.findWithDefault [] u outAdj)
           in u : go inDeg' ready'
