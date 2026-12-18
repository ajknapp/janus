-- | @Janus.Tensor@: a purely functional, index-first, differentially closed
-- tensor algebra EDSL embedded in Haskell and compiled to Janus (Argobots
-- multi-threaded CPU with zero-allocation static scratchpads, direct 'IO'
-- oracle, CPU CUDA simulators 'CUDAIOM'/'CUDADejaFuM', and native 'JanusCUDA'
-- GPU kernels via 'Janus.CSE').
--
-- Inspired by Google Dex's algebraic finite index sets and Edward Kmett's
-- representable functors, optics, and @linear@ library:
--
-- * **Index-first tables (`Tab i a`)**: 'Functor', 'Applicative',
--   'Distributive', and 'Representable' over
--   both static ('IxFin') and dynamic branded ('IxDyn') index sets.
-- * **Standard Haskell algebraic hierarchy**: standard 'Semigroup' \/ 'Monoid'
--   (reductions 'foldMapIx' & associative scans 'assocScan' \/ 'koggeStoneScan'),
--   'CommutativeMonoid' (Dex 'AccumM' & generalized 'scatter' with generic
--   lock-free @atomicCAS@ fallback), and 'TensorSemiring' (optimal N-ary
--   Einstein contractions).
-- * **Rank-2 local state (`TensorST`)**: Haskell @ST@-style mutable 'TRef' /
--   'MTab' / 'forST_' / 'whileST' pure from the outside.
-- * **Optimal contraction planning & empirical selection**: exact connected-
--   subset DP, large-hypergraph heuristic + 2-opt, top-@K@ candidate
--   generation, automatic recognition, and "Janus.Bench" integration.
-- * **Open-world Janus backdoor**: 'ScalarPrimSpec' (fuses inside loops) and
--   'KernelPrimSpec' (whole-tensor CPU + CUDA kernels) with extensible
--   'PrimAttrMap' metadata hooks for downstream AD libraries.
module Janus.Tensor
  ( module Janus.Tensor.Index,
    module Janus.Tensor.Types,
    module Janus.Tensor.Algebra,
    module Janus.Tensor.Custom,
    module Janus.Tensor.IR,
    module Janus.Tensor.ST,
    module Janus.Tensor.DSL,
    module Janus.Tensor.Linear,
    module Janus.Tensor.Linalg,
    module Janus.Tensor.Pack,
    module Janus.Tensor.PRNG,
    module Janus.Tensor.Contract,
    module Janus.Tensor.Bench,
    module Janus.Tensor.Bench.Calibrate,
    module Janus.Backend.C.Hardware,
    module Janus.Tensor.Compile,
    module Janus.Tensor.Compile.CSE,
    module Janus.Tensor.Compile.Cluster,
    module Janus.Tensor.Compile.Fuse,
    module Janus.Tensor.Compile.ILP,
    module Janus.Tensor.Compile.Layout,
    module Janus.Tensor.Compile.LoopSchedule,
    module Janus.Tensor.Compile.Schedule,
    module Janus.Tensor.Lower.CPU,
    module Janus.Tensor.Lower.CUDA,
  )
where

import Janus.Backend.C.Hardware
import Janus.Tensor.Algebra
import Janus.Tensor.Bench
import Janus.Tensor.Bench.Calibrate
import Janus.Tensor.Compile
import Janus.Tensor.Compile.CSE
import Janus.Tensor.Compile.Cluster
import Janus.Tensor.Compile.Fuse
import Janus.Tensor.Compile.ILP
import Janus.Tensor.Compile.Layout
import Janus.Tensor.Compile.LoopSchedule
import Janus.Tensor.Compile.Schedule
import Janus.Tensor.Contract hiding (delta, eps, eps2, eps3, eps4, genDelta)
import Janus.Tensor.Custom
import Janus.Tensor.DSL hiding (inputNode, inputTab)
import Janus.Tensor.IR hiding (IxExpr (..), mkScalarPrim)
import Janus.Tensor.Index
import Janus.Tensor.Linalg
import Janus.Tensor.Linear
import Janus.Tensor.Lower.CPU
import Janus.Tensor.Lower.CUDA
import Janus.Tensor.PRNG
import Janus.Tensor.Pack
import Janus.Tensor.ST
import Janus.Tensor.Types
