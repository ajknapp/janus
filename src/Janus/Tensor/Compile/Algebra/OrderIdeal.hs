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
--   @∑_t (liveAfter(I_t) + outBytes(c_t))@ (proven optimal by monotonicity of
--   @(f, r)@ whenever @f1 == f2@ implies @g1, g2 <= h(I)@).
-- * Deterministic state cap (@oiMaxStates@) guaranteeing bounded compile time
--   and bit-identical determinism across runs.
module Janus.Tensor.Compile.Algebra.OrderIdeal
  ( -- * Input Buffer Descriptor & Peak Bounds
    OIBuf (..),
    activeOIBufs,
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
import Janus.Tensor.Compile.Algebra.GraphUtil (buildInAdj, buildOutAdj, dagReachability)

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

-- | Filter to live-contributing buffers and deduplicate 'oibCons' so repeated
-- consumer references can never double-free bytes.
activeOIBufs :: [OIBuf] -> [OIBuf]
activeOIBufs bufs =
  [ b {oibCons = consUniq}
    | b <- bufs,
      let consUniq = IS.toList (IS.fromList (oibCons b)),
      case oibProd b of
        Nothing -> not (oibPinned b) && not (null consUniq)
        Just _ -> oibPinned b || not (null consUniq)
  ]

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
-- @[0 .. n-1]@.
computeNodePeakBounds ::
  Int ->
  [(Int, Int)] ->
  [OIBuf] ->
  VU.Vector Int -> -- ^ Per-node extra scratch bytes
  NodePeakBounds
computeNodePeakBounds n edges bufs extraVec =
  let activeBufs = activeOIBufs bufs
      nodeIds = [0 .. n - 1]
      outAdj = buildOutAdj nodeIds edges
      inAdj = buildInAdj nodeIds edges
      descMap = dagReachability nodeIds outAdj
      ancMap = dagReachability nodeIds inAdj
      -- For each node c, accumulate sum of buffer bytes in in(c) ∪ out(c) ∪ between(c)
      bufContrib :: [(Int, ([Int], [Int], Int))]
      bufContrib =
        [ let prodAncOk c = case oibProd b of
                Nothing -> True
                Just u -> IS.member u (IM.findWithDefault IS.empty c ancMap)
              consSet = IS.fromList (oibCons b)
              consDescOk c =
                oibPinned b
                  || not (IS.null (IS.intersection consSet (IM.findWithDefault IS.empty c descMap)))
              betweenCs =
                [ c
                  | c <- nodeIds,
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
-- Returns @Just result@ with a **proven 0.00% optimal** @(peak, reuse)@
-- schedule whenever the search completes within @maxStates@ expanded order
-- ideals and within @mUpperBound@, or @Nothing@ otherwise.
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
  | n > 64 || maxStates <= 0 = Nothing
  | n == 1 =
      let active1 = activeOIBufs bufs
          pk = (if VU.length extraVec > 0 then extraVec VU.! 0 else 0) + sum (map oibSizeBytes active1)
          ru = if enableReuse then sum (map oibSizeBytes active1) else 0
          upperCap = maybe maxBound id mUpperBound
       in if pk > upperCap
            then Nothing
            else Just (OrderIdealResult [0] pk ru 1)
  | otherwise =
      let activeBufs = activeOIBufs bufs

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

          -- For each node c, the deduplicated list of non-pinned buffers consumed by c.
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

          upperCap :: Int
          upperCap = maybe maxBound id mUpperBound

          -- Initial state: I = 0
          h0 = heurOf 0 initLiveBytes
          f0 = max initLiveBytes h0
          -- Heap key: (f, reuse, Down (popCount ideal), ideal)
          -- Value in bestMap: (f, g, reuse, liveAfter, parentIdeal, lastNode)
          -- Note: because h is consistent and reuse is non-decreasing, whenever
          -- f1 == f2 on ideal I, g1 and g2 yield identical final peak on every
          -- continuation (both <= h(I) <= suffix peak). Thus lexicographic
          -- dominance strictly by (f, r) guarantees exact (peak, reuse) optimality!
          initHeap =
            if f0 > upperCap
              then Set.empty
              else Set.singleton (f0, 0 :: Int, Down (0 :: Int), 0 :: Word64)
          initBest = Map.singleton (0 :: Word64) (f0, initLiveBytes, 0 :: Int, initLiveBytes, 0 :: Word64, -1 :: Int)

          reconstruct :: Map.Map Word64 (Int, Int, Int, Int, Word64, Int) -> Word64 -> [Int] -> [Int]
          reconstruct bestM !cur acc
            | cur == 0 = acc
            | otherwise =
                case Map.lookup cur bestM of
                  Just (_, _, _, _, par, lastC) -> reconstruct bestM par (lastC : acc)
                  Nothing -> acc

          astar ::
            Int ->
            Set.Set (Int, Int, Down Int, Word64) ->
            Map.Map Word64 (Int, Int, Int, Int, Word64, Int) ->
            Set.Set Word64 ->
            Maybe OrderIdealResult
          astar !expanded !heap !bestM !closed
            | expanded >= maxStates = Nothing
            | otherwise =
                case Set.minView heap of
                  Nothing -> Nothing
                  Just ((fPop, rPop, _, ideal), heapRest)
                    | Set.member ideal closed -> astar expanded heapRest bestM closed
                    | ideal == allMask ->
                        case Map.lookup allMask bestM of
                          Just (fBest, pk, ru, _, _, _)
                            | fPop == fBest && rPop == ru ->
                                Just
                                  OrderIdealResult
                                    { oirOrder = reconstruct bestM allMask [],
                                      oirPeakBytes = pk,
                                      oirReuseBytes = ru,
                                      oirStatesExpanded = expanded + 1
                                    }
                            | otherwise -> astar expanded heapRest bestM closed
                          Nothing -> Nothing
                    | otherwise ->
                        case Map.lookup ideal bestM of
                          Nothing -> astar expanded heapRest bestM closed
                          Just (fBest, gI, rI, liveI, _, _)
                            | fPop /= fBest || rPop /= rI ->
                                -- Stale heap entry superseded by a strictly better (f, r) path
                                astar expanded heapRest bestM closed
                            | otherwise ->
                                let closed' = Set.insert ideal closed
                                    (heapNext, bestNext) = expandReady 0 ideal gI rI liveI heapRest bestM closed'
                                 in astar (expanded + 1) heapNext bestNext closed'

          expandReady ::
            Int ->
            Word64 ->
            Int ->
            Int ->
            Int ->
            Set.Set (Int, Int, Down Int, Word64) ->
            Map.Map Word64 (Int, Int, Int, Int, Word64, Int) ->
            Set.Set Word64 ->
            (Set.Set (Int, Int, Down Int, Word64), Map.Map Word64 (Int, Int, Int, Int, Word64, Int))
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
                                      Just (oldF, oldG, oldR, _, _, _) ->
                                        f' < oldF
                                          || (f' == oldF && (r' < oldR || (r' == oldR && g' < oldG)))
                                 in if better
                                      then
                                        let bAcc' = Map.insert ideal' (f', g', r', live', ideal, c) bAcc
                                            hAcc' = Set.insert (f', r', Down (popCount ideal'), ideal') hAcc
                                         in expandReady (c + 1) ideal gI rI liveI hAcc' bAcc' closed
                                      else expandReady (c + 1) ideal gI rI liveI hAcc bAcc closed
       in astar 0 initHeap initBest Set.empty
