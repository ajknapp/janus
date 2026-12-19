{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Shared pure graph algorithms for @Janus.Tensor.Compile@:
--
-- * Priority-ordered Kahn topological sort ('kahnTopoSort') with explicit
--   cycle reporting (@Left partialOrder@).
-- * Topological-order-safe transitive reachability ('dagReachability').
-- * Linear-time @O(V + E)@ undirected weakly connected components
--   ('undirectedWCCs') backed by "Data.Sequence".
-- * Linear-time @O(V + E)@ Tarjan strongly connected components
--   ('stronglyConnectedComponents').
-- * Strict adjacency-map builders ('buildOutAdj', 'buildInAdj').
module Janus.Tensor.Compile.Algebra.GraphUtil
  ( kahnTopoSort,
    dagReachability,
    undirectedWCCs,
    stronglyConnectedComponents,
    buildOutAdj,
    buildInAdj,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

-- | Build an outgoing adjacency map initialized for every node in @nodeIds@.
buildOutAdj :: [Int] -> [(Int, Int)] -> IM.IntMap IS.IntSet
buildOutAdj nodeIds edges =
  let base = IM.fromList [(v, IS.empty) | v <- nodeIds]
      nodeSet = IS.fromList nodeIds
   in foldl'
        ( \m (u, v) ->
            if IS.member u nodeSet && IS.member v nodeSet
              then IM.insertWith IS.union u (IS.singleton v) m
              else m
        )
        base
        edges

-- | Build an incoming adjacency map initialized for every node in @nodeIds@.
buildInAdj :: [Int] -> [(Int, Int)] -> IM.IntMap IS.IntSet
buildInAdj nodeIds edges =
  let base = IM.fromList [(v, IS.empty) | v <- nodeIds]
      nodeSet = IS.fromList nodeIds
   in foldl'
        ( \m (u, v) ->
            if IS.member u nodeSet && IS.member v nodeSet
              then IM.insertWith IS.union v (IS.singleton u) m
              else m
        )
        base
        edges

-- | Deterministic priority-ordered Kahn topological sort over @nodes@ with
-- outgoing adjacency @outAdj@. Returns @Right topo@ when all nodes are
-- ordered (acyclic), or @Left partial@ when a cycle prevents ordering all
-- nodes.
kahnTopoSort ::
  (Ord prio) =>
  (Int -> prio) ->
  [Int] ->
  IM.IntMap [Int] ->
  Either [Int] [Int]
kahnTopoSort prioOf nodes outAdj =
  let nodeSet = IS.fromList nodes
      inDeg0 =
        foldl'
          ( \acc u ->
              foldl'
                (\m w -> if IS.member w nodeSet then IM.insertWith (+) w (1 :: Int) m else m)
                acc
                (IM.findWithDefault [] u outAdj)
          )
          (IM.fromList [(v, 0 :: Int) | v <- nodes])
          nodes
      ready0 = Set.fromList [(prioOf v, v) | v <- nodes, IM.findWithDefault 0 v inDeg0 == 0]
      go !inDeg !ready !acc =
        case Set.minView ready of
          Nothing -> reverse acc
          Just ((_, u), readyRest) ->
            let (inDeg', ready') =
                  foldl'
                    ( \(idM, rSet) w ->
                        if not (IS.member w nodeSet)
                          then (idM, rSet)
                          else
                            let d' = IM.findWithDefault 1 w idM - 1
                                idM' = IM.insert w d' idM
                                rSet' = if d' == 0 then Set.insert (prioOf w, w) rSet else rSet
                             in (idM', rSet')
                    )
                    (inDeg, readyRest)
                    (IM.findWithDefault [] u outAdj)
             in go inDeg' ready' (u : acc)
      ordered = go inDeg0 ready0 []
   in if length ordered == IS.size nodeSet
        then Right ordered
        else Left ordered

-- | Compute transitive reachability @u -> {w | u ->+ w}@ for @nodes@ and
-- outgoing adjacency @outAdj@. Uses a single reverse-topological pass when
-- acyclic (independent of the input list order of @nodes@), falling back to
-- least-fixed-point iteration if the subgraph contains a cycle.
dagReachability :: [Int] -> IM.IntMap IS.IntSet -> IM.IntMap IS.IntSet
dagReachability nodes outAdj =
  case kahnTopoSort id nodes (IM.map IS.toList outAdj) of
    Right topo ->
      foldl' stepTopo IM.empty (reverse topo)
    Left _ ->
      goFix (IM.fromList [(v, IM.findWithDefault IS.empty v outAdj) | v <- nodes])
  where
    stepTopo acc u =
      let nbrs = IM.findWithDefault IS.empty u outAdj
          r = IS.foldl' (\s w -> IS.union s (IM.findWithDefault IS.empty w acc)) nbrs nbrs
       in IM.insert u r acc
    stepFix acc =
      IM.map
        (\s -> IS.foldl' (\a w -> IS.union a (IM.findWithDefault IS.empty w acc)) s s)
        acc
    goFix !cur =
      let nxt = stepFix cur
       in if nxt == cur then cur else goFix nxt

-- | Linear-time @O(V + E)@ undirected weakly connected components using a
-- "Data.Sequence" BFS queue. Symmetrizes @adj@ automatically so callers may
-- pass either directed or undirected adjacency maps. Each component is
-- returned sorted ascending.
undirectedWCCs :: [Int] -> IM.IntMap [Int] -> [[Int]]
undirectedWCCs nodeIds adj = go IS.empty (sort nodeIds)
  where
    nodeSet = IS.fromList nodeIds
    undirAdj =
      foldl'
        ( \acc u ->
            foldl'
              ( \m v ->
                  if IS.member v nodeSet
                    then IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                    else m
              )
              acc
              (IM.findWithDefault [] u adj)
        )
        IM.empty
        nodeIds
    bfs !vis Seq.Empty !acc = (sort acc, vis)
    bfs !vis (q Seq.:<| qs) !acc
      | IS.member q vis = bfs vis qs acc
      | otherwise =
          let !vis' = IS.insert q vis
              nbrs = filter (`IS.notMember` vis') (IM.findWithDefault [] q undirAdj)
              qs' = foldl' (Seq.|>) qs nbrs
           in bfs vis' qs' (q : acc)
    go _ [] = []
    go !vis (u : us)
      | IS.member u vis = go vis us
      | otherwise =
          let (comp, !vis') = bfs vis (Seq.singleton u) []
           in comp : go vis' us

data TarjanState = TarjanState
  { tsNextIdx :: !Int,
    tsIndex :: !(IM.IntMap Int),
    tsLow :: !(IM.IntMap Int),
    tsStack :: ![Int],
    tsOnStack :: !IS.IntSet,
    tsSccs :: ![[Int]]
  }

-- | Linear-time @O(V + E)@ Tarjan strongly connected components over @nodeIds@
-- with directed outgoing adjacency @outAdj@. Each SCC is returned sorted
-- ascending; the list of SCCs is deterministic.
stronglyConnectedComponents :: [Int] -> IM.IntMap [Int] -> [[Int]]
stronglyConnectedComponents nodeIds outAdj =
  let nodeSet = IS.fromList nodeIds
      sortedNodes = IS.toAscList nodeSet
      initSt = TarjanState 0 IM.empty IM.empty [] IS.empty []
      popUntil v !st0 =
        case tsStack st0 of
          [] -> ([], st0)
          (w : ws) ->
            let st1 = st0 {tsStack = ws, tsOnStack = IS.delete w (tsOnStack st0)}
             in if w == v
                  then ([w], st1)
                  else
                    let (rest, st2) = popUntil v st1
                     in (w : rest, st2)
      strongConnect !v !st0 =
        let idx = tsNextIdx st0
            st1 =
              st0
                { tsNextIdx = idx + 1,
                  tsIndex = IM.insert v idx (tsIndex st0),
                  tsLow = IM.insert v idx (tsLow st0),
                  tsStack = v : tsStack st0,
                  tsOnStack = IS.insert v (tsOnStack st0)
                }
            nbrs = filter (`IS.member` nodeSet) (IM.findWithDefault [] v outAdj)
            st2 =
              foldl'
                ( \st w ->
                    case IM.lookup w (tsIndex st) of
                      Nothing ->
                        let st' = strongConnect w st
                            lowV = IM.findWithDefault idx v (tsLow st')
                            lowW = IM.findWithDefault idx w (tsLow st')
                         in st' {tsLow = IM.insert v (min lowV lowW) (tsLow st')}
                      Just idxW
                        | IS.member w (tsOnStack st) ->
                            let lowV = IM.findWithDefault idx v (tsLow st)
                             in st {tsLow = IM.insert v (min lowV idxW) (tsLow st)}
                        | otherwise -> st
                )
                st1
                nbrs
            lowVFinal = IM.findWithDefault idx v (tsLow st2)
         in if lowVFinal == idx
              then
                let (comp, st3) = popUntil v st2
                 in st3 {tsSccs = sort comp : tsSccs st3}
              else st2
      finalSt =
        foldl'
          ( \st v ->
              if IM.member v (tsIndex st) then st else strongConnect v st
          )
          initSt
          sortedNodes
   in tsSccs finalSt
