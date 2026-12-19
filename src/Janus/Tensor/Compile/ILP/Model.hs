-- | Public Phase-1 ILP Fusion Graph & Solver facade.
--
-- The Phase-1 implementation is decomposed into seven cohesive submodules:
--
-- * "Janus.Tensor.Compile.ILP.FusionGraph": IR graph types, cached adjacency,
--   and single-pass DAG extraction.
-- * "Janus.Tensor.Compile.ILP.Patterns": structural layouts, N-D axis
--   permutations, and row-local access patterns.
-- * "Janus.Tensor.Compile.ILP.EdgePrune": shared Roofline costing, edge
--   guardrails, and separator layout selection.
-- * "Janus.Tensor.Compile.ILP.Reconstruct": 'FusionAlgebra.validatePartition'
--   verification and Foil-scoped cluster reconstruction.
-- * "Janus.Tensor.Compile.ILP.Greedy": unified deterministic greedy decoder &
--   MILP primal warm-start generator.
-- * "Janus.Tensor.Compile.ILP.Phase1MILP": branded HiGHS MILP formulation and
--   lazy multicut\/triangle separation.
-- * "Janus.Tensor.Compile.ILP.CospanSolve": tropical @(min, +)@ cospan
--   catamorphism solver.
module Janus.Tensor.Compile.ILP.Model
  ( ILPPhase1Config (..),
    SomeRawNode (..),
    DomainKey (..),
    NodeKind (..),
    EdgeRole (..),
    FGNode (..),
    FGEdge (..),
    FusionGraph (..),
    extractFusionGraphMulti,
    extractFusionGraphMultiWithTree,
    Phase1Solution (..),
    solvePhase1Fusion,
    solvePhase1Greedy,
  )
where

import Janus.Tensor.Compile.ILP.CospanSolve (solvePhase1Fusion)
import Janus.Tensor.Compile.ILP.FusionGraph
  ( DomainKey (..),
    EdgeRole (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Solution (..),
    SomeRawNode (..),
    extractFusionGraphMulti,
    extractFusionGraphMultiWithTree,
  )
import Janus.Tensor.Compile.ILP.Greedy (solvePhase1Greedy)
