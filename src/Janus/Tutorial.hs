{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial
-- Description : Comprehensive user guide to the Janus staged EDSL
--
-- Welcome to __Janus__, an extensible finally-tagless embedded domain-specific
-- language (EDSL) for high-performance numerical and systems programming in
-- Haskell.
--
-- == Core Idea: Abstraction Without Regret
--
-- Janus is named after the two-faced Roman god because every Janus typeclass
-- has multiple interpretations:
--
-- 1. __Direct Haskell evaluation__ (@'Data.Functor.Identity.Identity'@ / @'IO'@):
--    your Janus program runs immediately as ordinary Haskell code in GHCi or
--    unit tests—no C compiler invocation, full access to Haskell debugging and
--    property testing.
-- 2. __Staged code generation & verification__ (@'Janus.Backend.C.JanusCCSE'@,
--    @'Janus.Backend.C.LinuxX86_64.LinuxX86_64CCSE'@,
--    @'Janus.Backend.C.AbtGrid.JanusAbtGridCCSE'@,
--    @'Janus.Backend.C.CUDA.JanusCUDACSE'@,
--    @'Janus.Backend.C.CUDA.CUDAIOM'@,
--    @'Janus.Backend.C.CUDA.CUDADejaFuM'@,
--    @'Janus.Command.Parallel.ParallelDejaFuM'@):
--    changing only the type signature compiles the /exact same/ program to
--    fused, allocation-free C99, x86-64 AVX2\/AVX-512 SIMD + SLEEF,
--    Argobots multi-threaded grids, or NVIDIA CUDA—or checks it for races and
--    deadlocks under DejaFu.
--
-- All higher-level Janus abstractions—control-flow fusion
-- ('Janus.Control.Stream.Stream', 'Janus.Control.Pipe.Pipe',
-- 'Janus.Control.Mealy.MealyC', 'Janus.Control.Fold.Fold',
-- 'Janus.Control.Unfold.Unfold'), ISPC-style SPMD-on-SIMD
-- ('Janus.SPMD.SPMD'), 35 mechanically sympathetic data structures
-- ('Janus.Data'), and the optimizing, differentiating Tensor DSL
-- ('Janus.Tensor')—stage away completely at Haskell evaluation time.
--
-- == Reading Guide
--
-- Read the chapters in order:
--
-- 1. "Janus.Tutorial.Core" — Low-level expression and command typeclasses
--    assembled into 'Janus.Constraints.ExpJanus', 'Janus.Constraints.CmdJanus',
--    and 'Janus.Constraints.CmdJanusIO'.
-- 2. "Janus.Tutorial.Backends" — Every backend, interpreter, and transformer
--    for the Janus typeclasses, plus a practical debugging playbook.
-- 3. "Janus.Tutorial.Control" — Zero-overhead control-flow fusion operators:
--    'Janus.Control.Unfold.Unfold', 'Janus.Control.Fold.Fold',
--    'Janus.Control.Stream.Stream', 'Janus.Control.Drain.Drain',
--    'Janus.Control.Pipe.Pipe', and computed-goto 'Janus.Control.Mealy.MealyC'.
-- 4. "Janus.Tutorial.SIMD" — Portable explicit SIMD
--    ("Janus.Expression.SIMD"), SLEEF transcendentals, parallel SIMD loops,
--    and ISPC-style SPMD-on-SIMD ("Janus.SPMD").
-- 5. "Janus.Tutorial.Data" — Higher-Kinded Data C-ABI structs, five storage
--    layouts (@Scalar@, @AoS@, @SoA@, @AoSoA@, @SOAOA@), composable allocators
--    ("Janus.Alloc"), and all 35 data structures ("Janus.Data").
-- 6. "Janus.Tutorial.Tensor" — The Tensor DSL ("Janus.Tensor",
--    "Janus.Tensor.AD") as a full example of /compilers as interpreters/.
module Janus.Tutorial
  ( -- * Sixty-Second Quickstart
    -- $quickstart
  )
where

import Data.Functor.Identity (Identity)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, withJanusC)
import Janus.Backend.C.AbtGrid (JanusAbtGridCCSE)
import Janus.Backend.C.CUDA (CUDADejaFuM, CUDAIOM, JanusCUDACSE)
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64CCSE)
import Janus.Command.Parallel (ParallelDejaFuM)
import Janus.Constraints (CmdJanus, CmdJanusIO, ExpJanus)
import Janus.Control.Drain (Drain)
import Janus.Control.Fold (Fold)
import Janus.Control.Mealy (MealyC)
import Janus.Control.Pipe (Pipe)
import Janus.Control.Stream (Stream)
import Janus.Control.Unfold (Unfold)
import Janus.SPMD (SPMD)

-- $setup
-- >>> :set -XFlexibleContexts -XTypeApplications
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int64)
-- >>> import Data.List (isInfixOf)
-- >>> import Janus (CmdJanus)
-- >>> import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, withJanusC)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Command.Range (rangeM)
-- >>> import Janus.Command.Ref (modifyRef, newRef, readRef)

-- $quickstart
-- Here is a complete polymorphic Janus program that computes
-- \(\sum_{i=0}^{n-1} i^2\). Because its signature is polymorphic over any
-- @'CmdJanus' m e@, we can run it directly in Haskell, inspect its generated
-- C source, and compile-and-execute it as native machine code without changing
-- a single line of the algorithm:
--
-- >>> :{
-- let sumSquares :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     sumSquares n = do
--       acc <- newRef 0
--       rangeM 0 n $ \i -> modifyRef acc (+ i * i)
--       readRef acc
-- :}
--
-- Run directly via the Haskell @(IO, Identity)@ interpreter:
--
-- >>> runIdentity <$> sumSquares @IO @Identity (Identity 10)
-- 285
--
-- Inspect the C99 code generated for the exact same function:
--
-- >>> cSrc <- showJanusC "sum_squares" (sumSquares @JanusCMCSE @JanusCCSE)
-- >>> "for (" `isInfixOf` cSrc
-- True
--
-- Compile to a cached shared library and call it through FFI:
--
-- >>> withJanusC defaultCBuildConfig (sumSquares @JanusCMCSE @JanusCCSE) (\f -> f 10)
-- 285
