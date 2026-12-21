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
--   @∑_t (liveAfter(I_t) + outBytes(c_t))@ via Pareto-dominance pruning
--   (@closedMinR@): once an ideal @I@ is expanded with @(f1, r1)@, any later
--   pop at @I@ has @f2 >= f1@ and can only beat @(f1, r1)@ on a suffix with
--   peak @>= f2@ if @r2 < r1@.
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

-- | Compact state descriptor stored per Pareto-queued order-ideal node for
-- exact path reconstruction without overwriting distinct Pareto points at the
-- same bitmask @ideal@.
data OIState = OIState !Word64 !Int !Int !Int !Int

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

          -- Initial state: I = 0 (stateId = 0)
          h0 = heurOf 0 initLiveBytes
          f0 = max initLiveBytes h0
          -- Heap key: (f, reuse, Down (popCount ideal), stateId)
          -- Because h is consistent and reuse is non-decreasing, pops occur in
          -- non-decreasing lexicographic (f, r) order. Tracking @closedMinR@
          -- (minimum reuse already expanded at each ideal bitmask) prunes every
          -- dominated state (f2 >= f1 && r2 >= r1) while preserving Pareto-
          -- undominated paths (f2 > f1 && r2 < r1) that tie on final peak when
          -- the optimal suffix peak exceeds f1.
          initHeap =
            if f0 > upperCap
              then Set.empty
              else Set.singleton (f0, 0 :: Int, Down (0 :: Int), 0 :: Int)
          initStates = IM.singleton 0 (OIState 0 initLiveBytes initLiveBytes (-1) (-1))
          initOpenMinR = Map.singleton (0 :: Word64, f0) (0 :: Int)

          reconstruct :: IM.IntMap OIState -> Int -> [Int] -> [Int]
          reconstruct stMap !sid acc
            | sid <= 0 = acc
            | otherwise =
                case IM.lookup sid stMap of
                  Just (OIState _ _ _ par lastC) -> reconstruct stMap par (lastC : acc)
                  Nothing -> acc

          astar ::
            Int ->
            Int ->
            Set.Set (Int, Int, Down Int, Int) ->
            IM.IntMap OIState ->
            Map.Map (Word64, Int) Int ->
            Map.Map Word64 Int ->
            Maybe OrderIdealResult
          astar !expanded !nextSid !heap !stMap !openMinR !closedMinR
            | expanded >= maxStates = Nothing
            | otherwise =
                case Set.minView heap of
                  Nothing -> Nothing
                  Just ((_, rPop, _, sid), heapRest) ->
                    case IM.lookup sid stMap of
                      Nothing -> astar expanded nextSid heapRest stMap openMinR closedMinR
                      Just (OIState ideal gI liveI _ _)
                        | maybe False (rPop >=) (Map.lookup ideal closedMinR) ->
                            astar expanded nextSid heapRest stMap openMinR closedMinR
                        | ideal == allMask ->
                            Just
                              OrderIdealResult
                                { oirOrder = reconstruct stMap sid [],
                                  oirPeakBytes = gI,
                                  oirReuseBytes = rPop,
                                  oirStatesExpanded = expanded + 1
                                }
                        | otherwise ->
                            let closed' = Map.insert ideal rPop closedMinR
                                (nextSid', heapNext, stNext, openNext) =
                                  expandReady 0 sid ideal gI rPop liveI nextSid heapRest stMap openMinR closed'
                             in astar (expanded + 1) nextSid' heapNext stNext openNext closed'

          expandReady ::
            Int ->
            Int ->
            Word64 ->
            Int ->
            Int ->
            Int ->
            Int ->
            Set.Set (Int, Int, Down Int, Int) ->
            IM.IntMap OIState ->
            Map.Map (Word64, Int) Int ->
            Map.Map Word64 Int ->
            (Int, Set.Set (Int, Int, Down Int, Int), IM.IntMap OIState, Map.Map (Word64, Int) Int)
          expandReady !c !parSid !ideal !gI !rI !liveI !nextSid !hAcc !stAcc !openAcc !closedMinR
            | c >= n = (nextSid, hAcc, stAcc, openAcc)
            | testBit ideal c = expandReady (c + 1) parSid ideal gI rI liveI nextSid hAcc stAcc openAcc closedMinR
            | (predMask VU.! c .&. complement ideal) /= 0 =
                expandReady (c + 1) parSid ideal gI rI liveI nextSid hAcc stAcc openAcc closedMinR
            | otherwise =
                let !ideal' = ideal .|. bit c
                    !outC = outBytes VU.! c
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
                    dominated =
                      f' > upperCap
                        || maybe False (r' >=) (Map.lookup ideal' closedMinR)
                        || maybe False (r' >=) (Map.lookup (ideal', f') openAcc)
                 in if dominated
                      then expandReady (c + 1) parSid ideal gI rI liveI nextSid hAcc stAcc openAcc closedMinR
                      else
                        let !sid' = nextSid
                            stAcc' = IM.insert sid' (OIState ideal' g' live' parSid c) stAcc
                            openAcc' = Map.insert (ideal', f') r' openAcc
                            hAcc' = Set.insert (f', r', Down (popCount ideal'), sid') hAcc
                         in expandReady (c + 1) parSid ideal gI rI liveI (sid' + 1) hAcc' stAcc' openAcc' closedMinR
       in astar 0 1 initHeap initStates initOpenMinR Map.empty
