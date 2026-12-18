{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Exact Minimum-Peak-Memory DAG Scheduling via Birkhoff's Representation
-- Theorem over the Finite Distributive Lattice of Order Ideals @O(P)@.
--
-- By Birkhoff's theorem, every linear extension of a finite poset @P@
-- (@|P| <= 64@) is a maximal chain @∅ = I_0 ⊂ I_1 ⊂ ... ⊂ I_n = P@ in the
-- distributive lattice of downsets (order ideals) @O(P)@. Because live
-- scratchpad memory after executing ideal @I@ depends *only* on the set @I@
-- (represented in a single 'Word64' bitmask) and NOT on the permutation by
-- which @I@ was reached, minimum-peak-memory scheduling (Weighted Vertex
-- Separation) is an exact shortest-path problem in the @(min, max)@
-- bottleneck semiring over @O(P)@:
--
-- * @O(1)@ transition cost via the exact identity
--   @stepPeak(I, c) = liveAfter(I) + outBytes(c) + extraBytes(c)@.
-- * Exact, provably consistent (monotone) admissible heuristic
--   @h(I) = max(liveAfter(I), max_{c ∉ I} nodePeakWithBetween(c))@ where
--   @nodePeakWithBetween(c)@ sums @extra(c)@ plus every buffer in
--   @in(c) ∪ out(c) ∪ between(c)@.
-- * Exact lexicographic tie-breaking on byte-weighted cache reuse distance
--   @∑_t (liveAfter(I_t) + outBytes(c_t))@.
-- * Deterministic state cap (@oiMaxStates@) guaranteeing bounded compile time
--   and bit-identical determinism across runs.
module Janus.Tensor.Compile.Algebra.OrderIdeal
  ( -- * Input Buffer Descriptor & Peak Bounds
    OIBuf (..),
    NodePeakBounds (..),
    computeNodePeakBounds,

    -- * Birkhoff Distributive Lattice A* Bottleneck Scheduler
    OrderIdealResult (..),
    solveOrderIdealMinPeak,
  )
where

import Data.Bits (bit, complement, popCount, testBit, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)

--------------------------------------------------------------------------------
-- 1. Buffer Descriptor & Exact Betweenness Lower Bounds
--------------------------------------------------------------------------------

-- | Backend-independent buffer lifetime descriptor on local nodes @[0 .. n-1]@.
-- @oibProd = Nothing@ represents a buffer already live before step 0.
data OIBuf = OIBuf
  { oibId :: !Int,
    oibProd :: !(Maybe Int),
    oibCons :: ![Int],
    oibPinned :: !Bool,
    oibSizeBytes :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | Exact per-node lower bounds and transitive betweenness sets computed from
-- the DAG partial order alone (sound for ANY valid topological order).
data NodePeakBounds = NodePeakBounds
  { -- | @npbNodePeak ! c@: exact lower bound (bytes) on live + extra memory at
    -- the step where node @c@ executes: @extra(c) + sum(in(c) ∪ out(c) ∪ between(c))@.
    npbNodePeak :: !(VU.Vector Int),
    -- | Global exact lower bound (bytes): @max_c npbNodePeak(c)@.
    npbGlobalLower :: !Int,
    -- | For each buffer ID @oibId@, the list of intermediate nodes @c@ strictly
    -- between @prod(b)@ and at least one consumer of @b@ (or any descendant of
    -- @prod(b)@ when @oibPinned b@). Buffer @b@ is provably live at @step(c)@.
    npbBetweenNodes :: !(IM.IntMap [Int])
  }
  deriving stock (Eq, Show)

-- | Compute exact transitive-betweenness lower bounds for every node @c@ in
-- @[0 .. n-1]@:
--
-- For any buffer @b@ with producer @u@ (or pre-existing @Nothing@):
--   * @b@ is in @in(c)@ iff @c ∈ oibCons b@
--   * @b@ is in @out(c)@ iff @oibProd b == Just c@
--   * @b@ is in @between(c)@ iff (@oibProd b == Nothing@ or @u ∈ anc(c)@) AND
--     (@oibPinned b@ or @∃v ∈ oibCons b. v ∈ desc(c)@).
--
-- In EVERY valid linear extension, every buffer in @in(c) ∪ out(c) ∪ between(c)@
-- is guaranteed live at the step where @c@ executes.
computeNodePeakBounds ::
  Int ->
  [(Int, Int)] ->
  [OIBuf] ->
  VU.Vector Int -> -- ^ Per-node extra scratch bytes
  NodePeakBounds
computeNodePeakBounds n edges bufs extraVec =
  let activeBufs =
        [ b
          | b <- bufs,
            case oibProd b of
              Nothing -> not (oibPinned b) && not (null (oibCons b))
              Just _ -> oibPinned b || not (null (oibCons b))
        ]
      emptyAdj = IM.fromList [(i, IS.empty) | i <- [0 .. n - 1]]
      outAdj = foldl' (\mp (u, v) -> IM.insertWith IS.union u (IS.singleton v) mp) emptyAdj edges
      inAdj = foldl' (\mp (u, v) -> IM.insertWith IS.union v (IS.singleton u) mp) emptyAdj edges
      descMap = reachAll n outAdj
      ancMap = reachAll n inAdj
      -- For each node c, accumulate sum of buffer bytes in in(c) ∪ out(c) ∪ between(c)
      bufContrib :: [(Int, ([Int], [Int], Int))]
      bufContrib =
        [ let prodAncOk c = case oibProd b of
                Nothing -> True
                Just u -> IS.member u (ancMap IM.! c)
              consSet = IS.fromList (oibCons b)
              consDescOk c =
                oibPinned b
                  || not (IS.null (IS.intersection consSet (descMap IM.! c)))
              betweenCs =
                [ c
                  | c <- [0 .. n - 1],
                    oibProd b /= Just c,
                    not (IS.member c consSet),
                    prodAncOk c,
                    consDescOk c
                ]
              allForcedCs =
                IS.toList $
                  IS.unions
                    [ maybe IS.empty IS.singleton (oibProd b),
                      consSet,
                      IS.fromList betweenCs
                    ]
           in (oibId b, (betweenCs, allForcedCs, oibSizeBytes b))
          | b <- activeBufs
        ]
      -- Flatten into nodePeak vector and betweenMap
      betweenMap = IM.fromList [(bid, betCs) | (bid, (betCs, _, _)) <- bufContrib]
      nodeBufSum =
        foldl'
          ( \acc (_, (_, forcedCs, sz)) ->
              foldl' (\m c -> IM.insertWith (+) c sz m) acc forcedCs
          )
          IM.empty
          bufContrib
      peakVec =
        VU.generate n $ \c ->
          (if c < VU.length extraVec then extraVec VU.! c else 0)
            + IM.findWithDefault 0 c nodeBufSum
      globLo = if n == 0 then 0 else VU.maximum peakVec
   in NodePeakBounds
        { npbNodePeak = peakVec,
          npbGlobalLower = globLo,
          npbBetweenNodes = betweenMap
        }

--------------------------------------------------------------------------------
-- 2. Birkhoff Distributive Lattice A* Bottleneck Search
--------------------------------------------------------------------------------

-- | Result of exact order-ideal bottleneck A* scheduling.
data OrderIdealResult = OrderIdealResult
  { -- | Proven globally optimal linear extension of @[0 .. n - 1]@.
    oirOrder :: ![Int],
    -- | Proven globally optimal peak memory (bytes).
    oirPeakBytes :: !Int,
    -- | Byte-weighted cache reuse distance of 'oirOrder'.
    oirReuseBytes :: !Int,
    -- | Number of distinct order ideals expanded before proving optimality.
    oirStatesExpanded :: !Int
  }
  deriving stock (Eq, Show)

-- | Exact minimum-peak-memory DAG scheduler over Birkhoff's distributive
-- lattice @O(P)@ of bitmask order ideals for @n <= 64@.
--
-- Returns @Just result@ with a **proven 0.00% optimal** schedule whenever the
-- search completes within @maxStates@ expanded order ideals, or @Nothing@ if
-- @n > 64@ or @maxStates@ is exceeded (allowing clean fallback to lifted MILP).
solveOrderIdealMinPeak ::
  -- | Deterministic maximum number of order ideals to expand.
  Int ->
  -- | Enable lexicographic byte-weighted cache-reuse tie-breaking.
  Bool ->
  -- | Number of local macro-nodes (@0 <= n <= 64@).
  Int ->
  -- | Precedence edges @(u, v)@.
  [(Int, Int)] ->
  -- | Active buffers.
  [OIBuf] ->
  -- | Per-node extra scratch bytes.
  VU.Vector Int ->
  -- | Optional known feasible upper bound on peak bytes (e.g., from greedy).
  Maybe Int ->
  Maybe OrderIdealResult
solveOrderIdealMinPeak maxStates enableReuse n edges bufs extraVec mUpperBound
  | n <= 0 = Just (OrderIdealResult [] 0 0 0)
  | n == 1 =
      let active1 =
            [ b
              | b <- bufs,
                case oibProd b of
                  Nothing -> not (oibPinned b) && not (null (oibCons b))
                  Just _ -> oibPinned b || not (null (oibCons b))
            ]
          pk = (if VU.length extraVec > 0 then extraVec VU.! 0 else 0) + sum (map oibSizeBytes active1)
          ru = sum (map oibSizeBytes active1)
       in Just (OrderIdealResult [0] pk ru 1)
  | n > 64 || maxStates <= 0 = Nothing
  | otherwise =
      let -- Active buffers only
          activeBufs =
            [ b
              | b <- bufs,
                case oibProd b of
                  Nothing -> not (oibPinned b) && not (null (oibCons b))
                  Just _ -> oibPinned b || not (null (oibCons b))
            ]

          -- Combine explicit precedence edges with implicit producer->consumer buffer edges
          allEdges =
            edges
              <> [ (u, v)
                   | b <- activeBufs,
                     Just u <- [oibProd b],
                     v <- oibCons b,
                     u /= v
                 ]

          -- Predecessor bitmasks: node c is ready in ideal I iff (predMask ! c .&. complement I) == 0
          predMask :: VU.Vector Word64
          predMask =
            let m0 = IM.fromList [(i, 0 :: Word64) | i <- [0 .. n - 1]]
                m1 = foldl' (\mp (u, v) -> IM.insertWith (.|.) v (bit u) mp) m0 allEdges
             in VU.generate n (\i -> IM.findWithDefault 0 i m1)

          -- Pre-existing live bytes at empty ideal I = 0
          initLiveBytes :: Int
          initLiveBytes =
            sum [oibSizeBytes b | b <- activeBufs, oibProd b == Nothing]

          -- Total bytes born when node c executes: sum_{prod(b) == Just c} size(b)
          outBytes :: VU.Vector Int
          outBytes =
            let m =
                  foldl'
                    ( \acc b -> case oibProd b of
                        Just u -> IM.insertWith (+) u (oibSizeBytes b) acc
                        Nothing -> acc
                    )
                    IM.empty
                    activeBufs
             in VU.generate n (\c -> IM.findWithDefault 0 c m)

          -- For each node c, the list of non-pinned buffers consumed by c, paired
          -- with (consMask, sizeBytes) so we compute freed bytes in O(deg_in(c)).
          consBufsOf :: V.Vector [(Word64, Int)]
          consBufsOf =
            let m =
                  foldl'
                    ( \acc b ->
                        if oibPinned b || null (oibCons b)
                          then acc
                          else
                            let cm = foldl' (\mk v -> mk .|. bit v) (0 :: Word64) (oibCons b)
                                entry = (cm, oibSizeBytes b)
                             in foldl' (\a v -> IM.insertWith (++) v [entry] a) acc (oibCons b)
                    )
                    IM.empty
                    activeBufs
             in V.generate n (\c -> IM.findWithDefault [] c m)

          extraAt :: Int -> Int
          extraAt c = if c < VU.length extraVec then extraVec VU.! c else 0

          -- Exact consistent admissible per-node lower bounds h_node(c)
          bounds = computeNodePeakBounds n allEdges activeBufs extraVec
          nodeLo :: VU.Vector Int
          nodeLo = npbNodePeak bounds

          -- Full bitmask representing the top element P of O(P)
          allMask :: Word64
          allMask = if n == 64 then complement 0 else bit n - 1

          -- Consistent heuristic h(I, liveI) = max(liveI, max_{c not in I} nodeLo(c))
          heurOf :: Word64 -> Int -> Int
          heurOf !ideal !liveI = go 0 liveI
            where
              go !c !best
                | c >= n = best
                | testBit ideal c = go (c + 1) best
                | otherwise = go (c + 1) (max best (nodeLo VU.! c))

          -- Strict upper bound for pruning (if greedy gave U, any state with f > U
          -- can never beat or tie greedy's peak!).
          upperCap :: Int
          upperCap = maybe maxBound id mUpperBound

          -- Initial state: I = 0
          h0 = heurOf 0 initLiveBytes
          f0 = max initLiveBytes h0
          -- Heap key: (f, reuse, Down (popCount ideal), ideal)
          -- Value in bestMap: (g, reuse, liveAfter, parentIdeal, lastNode)
          initHeap = Set.singleton (f0, 0 :: Int, Down (0 :: Int), 0 :: Word64)
          initBest = Map.singleton (0 :: Word64) (initLiveBytes, 0 :: Int, initLiveBytes, 0 :: Word64, -1 :: Int)

          -- Reconstruct linear extension from parent pointers
          reconstruct :: Map.Map Word64 (Int, Int, Int, Word64, Int) -> Word64 -> [Int] -> [Int]
          reconstruct bestM !cur acc
            | cur == 0 = acc
            | otherwise =
                case Map.lookup cur bestM of
                  Just (_, _, _, par, lastC) -> reconstruct bestM par (lastC : acc)
                  Nothing -> acc

          -- Main A* loop
          astar ::
            Int ->
            Set.Set (Int, Int, Down Int, Word64) ->
            Map.Map Word64 (Int, Int, Int, Word64, Int) ->
            Set.Set Word64 ->
            Maybe OrderIdealResult
          astar !expanded !heap !bestM !closed
            | expanded >= maxStates = Nothing
            | otherwise =
                case Set.minView heap of
                  Nothing -> Nothing
                  Just ((_, _, _, ideal), heapRest)
                    | Set.member ideal closed -> astar expanded heapRest bestM closed
                    | ideal == allMask ->
                        case Map.lookup allMask bestM of
                          Just (pk, ru, _, _, _) ->
                            Just
                              OrderIdealResult
                                { oirOrder = reconstruct bestM allMask [],
                                  oirPeakBytes = pk,
                                  oirReuseBytes = ru,
                                  oirStatesExpanded = expanded + 1
                                }
                          Nothing -> Nothing
                    | otherwise ->
                        case Map.lookup ideal bestM of
                          Nothing -> astar expanded heapRest bestM closed
                          Just (gI, rI, liveI, _, _) ->
                            let closed' = Set.insert ideal closed
                                -- Expand all ready transitions c not in ideal with predMask(c) subset ideal
                                (heapNext, bestNext) = expandReady 0 ideal gI rI liveI heapRest bestM closed'
                             in astar (expanded + 1) heapNext bestNext closed'

          expandReady ::
            Int ->
            Word64 ->
            Int ->
            Int ->
            Int ->
            Set.Set (Int, Int, Down Int, Word64) ->
            Map.Map Word64 (Int, Int, Int, Word64, Int) ->
            Set.Set Word64 ->
            (Set.Set (Int, Int, Down Int, Word64), Map.Map Word64 (Int, Int, Int, Word64, Int))
          expandReady !c !ideal !gI !rI !liveI !hAcc !bAcc !closed
            | c >= n = (hAcc, bAcc)
            | testBit ideal c = expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
            | (predMask VU.! c .&. complement ideal) /= 0 =
                expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
            | otherwise =
                let !ideal' = ideal .|. bit c
                 in if Set.member ideal' closed
                      then expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
                      else
                        let !outC = outBytes VU.! c
                            !liveStep = liveI + outC
                            !stepPeak = liveStep + extraAt c
                            !g' = max gI stepPeak
                            !freed =
                              foldl'
                                ( \acc (cm, sz) ->
                                    if (cm .&. complement ideal') == 0 then acc + sz else acc
                                )
                                (0 :: Int)
                                (consBufsOf V.! c)
                            !live' = liveStep - freed
                            !h' = heurOf ideal' live'
                            !f' = max g' h'
                            !r' = if enableReuse then rI + liveStep else 0
                         in if f' > upperCap
                              then expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
                              else
                                let better = case Map.lookup ideal' bAcc of
                                      Nothing -> True
                                      Just (oldG, oldR, _, _, _) ->
                                        let oldF = max oldG h'
                                         in f' < oldF || (f' == oldF && (g' < oldG || (g' == oldG && r' < oldR)))
                                 in if better
                                      then
                                        let bAcc' = Map.insert ideal' (g', r', live', ideal, c) bAcc
                                            hAcc' = Set.insert (f', r', Down (popCount ideal'), ideal') hAcc
                                         in expandReady (c + 1) ideal gI rI liveI hAcc' bAcc' closed
                                      else expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
       in astar 0 initHeap initBest Set.empty

--------------------------------------------------------------------------------
-- 3. Internal Reachability Helper
--------------------------------------------------------------------------------

reachAll :: Int -> IM.IntMap IS.IntSet -> IM.IntMap IS.IntSet
reachAll n adj =
  let step acc =
        IM.mapWithKey
          ( \_ s ->
              IS.foldl' (\a w -> IS.union a (IM.findWithDefault IS.empty w acc)) s s
          )
          acc
      go !cur =
        let nxt = step cur
         in if nxt == cur then cur else go nxt
   in go (IM.fromList [(i, IM.findWithDefault IS.empty i adj) | i <- [0 .. n - 1]])
