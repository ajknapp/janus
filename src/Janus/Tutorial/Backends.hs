{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial.Backends
-- Description : All Janus backends, interpreters, transformers, and debugging workflows
--
-- Previous: "Janus.Tutorial.Core" | Next: "Janus.Tutorial.Control"
--
-- The defining strength of Janus's finally-tagless design is that the /same/
-- polymorphic program runs on many backends without code duplication. Some
-- backends maximize raw hardware throughput (GCC\/Clang C99, x86-64 AVX-512,
-- Argobots grids, NVIDIA CUDA); others exist specifically to make debugging,
-- concurrency verification, CSE inspection, and autotuning effortless.
module Janus.Tutorial.Backends
  ( -- * 1. Backend & Transformer Matrix
    -- $matrix

    -- * 2. Direct Haskell Oracle: (IO, Identity)
    -- $oracle

    -- * 3. Native C Targets & Feature Lattices (PortableC, LinuxX86_64)
    -- $native_c

    -- * 4. Algorithmic CSE & Sync Optimization Transformer (Janus.CSE)
    -- $cse

    -- * 5. Inline C Quasiquotes & AOT Template Haskell (Quote & TH)
    -- $quote_th

    -- * 6. Deterministic Parallel CPU Verification (ParallelDejaFuM)
    -- $parallel_dejafu

    -- * 7. CUDA & Argobots Grid Backends (CUDAIO, CUDADejaFu, AbtGrid, NVCC)
    -- $cuda_abt

    -- * 8. Monad-Transformer Backends (Reader & Bench)
    -- $transformers

    -- * 9. Debugging Playbook
    -- $playbook
  )
where

import Control.Monad.Reader (ReaderT)
import Data.Functor.Identity (Identity)
import Janus.Backend.C
  ( JanusC,
    JanusCCSE,
    JanusCM,
    JanusCMCSE,
    PortableC,
    acquireJanusC,
    releaseJanusC,
    showJanusC,
    showJanusCWith,
    showRawJanusC,
    withJanusC,
  )
import Janus.Backend.C.AbtGrid
  ( AbtGridDims (..),
    JanusAbtGrid,
    JanusAbtGridCCSE,
    JanusAbtGridM,
    JanusAbtGridMCSE,
    emitAbtGridLaunchCSE,
    mkAbtGridDims1D,
    showJanusAbtGrid,
    withAbtGridLaunchCount,
    withJanusAbtGrid,
  )
import Janus.Backend.C.Build (CBuildConfig, defaultCBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDADejaFu,
    CUDADejaFuM,
    CUDAIO,
    CUDAIOM,
    CUDAThreadInfo (..),
    CmdAtomicAdd (..),
    CmdCUDA,
    CmdSharedMem (..),
    CmdSync (..),
    CmdWarpShuffle (..),
    JanusCUDA,
    JanusCUDACSE,
    JanusCUDAM,
    JanusCUDAMCSE,
    hasCUDADevice,
    launchCUDADejaFuM,
    launchCUDAIOM,
    launchCUDAIOMCooperative,
    launchCUDAIOMSyncFree,
    runIfCUDADevice,
    showJanusCUDA,
    showRawJanusCUDA,
    withCUDADeviceIfAvailable,
    withJanusCUDA,
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64, LinuxX86_64C, LinuxX86_64CCSE, LinuxX86_64CM, LinuxX86_64CMCSE)
import Janus.Backend.C.Quote (jcFuncs, jcStms)
import Janus.Backend.C.TH (Safety (..), declareJanusC, spliceJanusC)
import Janus.Backend.C.Target (X86Features, withHostX86Features, x86AVX2, x86Baseline)
import Janus.Bench (Bench, BenchT, SimpleChoice (..), choose, impl, runProduction, runWithChoices, withNamedTimer)
import Janus.CSE (CSEExp, CSEM, cse, withCSE)
import Janus.Command.Parallel (ParallelDejaFu, ParallelDejaFuM, runParallelDejaFuM)
import Janus.Control.Reader (ReaderExp, deriveJanusReader)
import Janus.SPMD (SPMD, SPMDM)

-- $setup
-- >>> :set -XDataKinds -XFlexibleContexts -XGADTs -XQuasiQuotes -XRankNTypes -XScopedTypeVariables -XTypeApplications
-- >>> import Control.Lens ((&), (.~))
-- >>> import Control.Monad (void)
-- >>> import Control.Monad.Reader (MonadReader, ReaderT (..), ask, asks)
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int32, Int64)
-- >>> import Data.List (isInfixOf)
-- >>> import Data.Proxy (Proxy (..))
-- >>> import Foreign.Marshal.Alloc (alloca, allocaBytes)
-- >>> import Foreign.Marshal.Array (peekArray, withArray)
-- >>> import Foreign.Ptr (Ptr, castPtr, nullPtr)
-- >>> import Foreign.Storable (peek, peekElemOff, poke, pokeElemOff, sizeOf)
-- >>> import Janus
-- >>> import Janus.Backend.C (JanusC, JanusCCSE, JanusCM, JanusCMCSE, JanusCT (..), PortableC, RVal (..), liftJanusCM, showJanusC, showJanusCWith, showRawJanusC, withJanusC, withRawJanusC)
-- >>> import Janus.Backend.C.AbtGrid (JanusAbtGridCCSE, emitAbtGridLaunchCSE, mkAbtGridDims1D, showJanusAbtGrid, withAbtGridLaunchCount, withJanusAbtGrid)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Backend.C.CUDA (CUDADejaFu (..), CUDADejaFuM, CUDAIO (..), CUDAIOM, CUDAThreadInfo (..), CUlaunchConfig (..), CUstream (..), CmdAtomicAdd (..), CmdSharedMem (..), CmdSync (..), JanusCUDACSE, JanusCUDAMCSE, cuMemcpyDtoH, cuMemcpyHtoD, launchCUDADejaFuM, launchCUDAIOM, showJanusCUDA, withCUDADeviceIfAvailable, withCuDeviceArray, withJanusCUDA)
-- >>> import Janus.Backend.C.LinuxX86_64 (LinuxX86_64, LinuxX86_64C, LinuxX86_64CCSE, LinuxX86_64CMCSE)
-- >>> import Janus.Backend.C.Quote (freshCVar, jcStms)
-- >>> import Janus.Backend.C.Target (withHostX86Features, x86AVX2, x86Baseline)
-- >>> import Janus.Bench (Bench, BenchT, CmdNamedTimer, SimpleChoice (..), choose, impl, liftBench, runProduction, simpleImpl, withNamedTimer)
-- >>> import Janus.CSE (CSEExp, CSEM, cse, withCSE)
-- >>> import Janus.Command.Cond (whenM_)
-- >>> import qualified Janus.Command.Memory as M
-- >>> import Janus.Command.Parallel (CmdParallel (..), ParallelDejaFu (..), ParallelDejaFuM, runParallelDejaFuM)
-- >>> import Janus.Command.Range (rangeM)
-- >>> import Janus.Command.Ref (letM, modifyRef, newRef, readRef)
-- >>> import Janus.Command.TicToc (CmdTicToc)
-- >>> import Janus.Control.Reader (ReaderExp (..), liftReaderExp)
-- >>> import Janus.Expression.Cast (fromVoidPtr, toIntegral)
-- >>> import Janus.Expression.Eq (eq)
-- >>> import Janus.Expression.Integral (quotient)
-- >>> import Janus.Expression.Ord (lt)

-- $matrix
-- Every Janus backend provides an expression constructor @e@ and a paired
-- command monad @m@:
--
-- @
-- Backend / Transformer            | (m, e)                                    | Primary Use & Debugging Value
-- ---------------------------------+-------------------------------------------+----------------------------------------------------
-- Direct Haskell Oracle            | (IO, Identity)                            | Instant GHCi execution, Hedgehog reference oracle
-- Portable C99 (raw / CSE)         | (JanusCM, JanusC) / (JanusCMCSE, JanusCCSE)| Standard C99 .so codegen, showRawJanusC vs showJanusC
-- Linux x86-64 C (raw / CSE)       | (LinuxX86_64CM[CSE], LinuxX86_64C[CSE])   | SSE2/AVX2/AVX-512 SIMD, SLEEF, rdtsc, Argobots
-- Algorithmic CSE + SyncOpt        | (CSEM m e, CSEExp e)                      | Merkle-DAG LCA let-binding & barrier minimization
-- Parallel CPU DejaFu              | (ParallelDejaFuM, ParallelDejaFu)         | Deterministic concurrency testing of CmdParallel
-- CUDA CPU Emulator                | (CUDAIOM, CUDAIO)                         | Multi-threaded CPU execution of CmdCUDA (no GPU!)
-- CUDA DejaFu Verifier             | (CUDADejaFuM, CUDADejaFu)                 | Race & barrier-deadlock testing of CmdCUDA kernels
-- Argobots Single-Launch Grid      | (JanusAbtGridM[CSE] t, JanusAbtGrid[CCSE])| Runs CmdCUDA kernels as 1 Argobots CPU grid launch
-- Native NVIDIA CUDA               | (JanusCUDAM[CSE], JanusCUDA[CSE])         | NVCC/PTX/nvJitLink GPU kernels + showJanusCUDA
-- Reader Transformer               | (ReaderT r m, ReaderExp r e)              | Plumb compile-time config; TH deriveJanusReader
-- Benchmarking & Autotuning        | (BenchT c m e, Bench c e)                 | HKD ChoiceSpace, zero-overhead timers, Bayesian stats
-- SPMD-on-SIMD Transformer         | (SPMDM n m e, SPMD n e)                   | Run scalar CmdJanus lock-step across n SIMD lanes
-- @

-- $oracle
-- The simplest backend is @(IO, Identity)@: expressions evaluate immediately
-- using standard Haskell operations and mutable references use 'Data.IORef.IORef'.
-- Whenever you write a new algorithm, run it on @(IO, Identity)@ first—any bug
-- produces a normal Haskell exception or trace, and you have an exact oracle
-- for differential property testing against compiled C and CUDA.
--
-- >>> :{
-- let weightedSum :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     weightedSum n = do
--       acc <- newRef 0
--       rangeM 0 n $ \i -> modifyRef acc (+ (i + 1) * (i + 1))
--       readRef acc
-- :}
--
-- >>> oracle <- runIdentity <$> weightedSum @IO @Identity (Identity 6)
-- >>> compiled <- withJanusC defaultCBuildConfig (weightedSum @JanusCMCSE @JanusCCSE) (\f -> f 6)
-- >>> (oracle, oracle == compiled)
-- (91,True)

-- $native_c
-- "Janus.Backend.C" compiles staged Janus functions to C, invokes GCC\/Clang
-- through a SHA-256 content-addressed @Rock@ build cache ('CBuildConfig'),
-- loads the resulting @.so@ via @dlopen@, and marshals arguments through
-- @libffi@.
--
-- Two CPU targets are provided out of the box:
--
-- * 'PortableC' ('JanusC', 'JanusCM', 'JanusCCSE', 'JanusCMCSE'): portable C99.
-- * 'LinuxX86_64' ('LinuxX86_64C', 'LinuxX86_64CM', 'LinuxX86_64CCSE',
--   'LinuxX86_64CMCSE'): parameterized by an 'X86Features' ISA lattice
--   ('x86Baseline' \/ SSE2 up to 'x86AVX2' and AVX-512), enabling x86 SIMD,
--   SLEEF vector math, and @rdtsc@\/@rdtscp@.
--
-- Use 'showJanusC' \/ 'showJanusCWith' to inspect the generated C source
-- without compiling, and 'withHostX86Features' to test baseline ISA fallbacks
-- even on an AVX2\/AVX-512 machine:
--
-- >>> :{
-- let tri :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     tri n = pure ((n * (n + 1)) `quotient` 2)
-- :}
--
-- >>> cSrc <- showJanusC "tri" (tri @JanusCMCSE @JanusCCSE)
-- >>> "tri" `isInfixOf` cSrc && "int64_t" `isInfixOf` cSrc
-- True
-- >>> withHostX86Features x86Baseline $ withJanusC defaultCBuildConfig (tri @LinuxX86_64CMCSE @LinuxX86_64CCSE) (\f -> f 10)
-- 55

-- $cse
-- "Janus.CSE" provides a pure, Merkle-DAG common-subexpression elimination
-- transformer @('CSEM' m e, 'CSEExp' e)@. It normalizes user @let_@ bindings,
-- deduplicates structurally identical pure subexpressions, and places shared
-- @let_@ bindings at the lowest common ancestor (LCA) in the lexical scope
-- tree. On CUDA and Argobots Grid targets, it also runs
-- @Janus.CSE.SyncOpt@ to coalesce redundant barriers and color shared-memory
-- arenas.
--
-- Every public entrypoint in "Janus.Backend.C" ('showJanusC', 'withJanusC',
-- 'acquireJanusC') applies CSE automatically; "Janus.Backend.C.Raw" exposes
-- the un-CSE'd counterparts ('showRawJanusC', 'withRawJanusC'). Comparing the
-- two is an immediate diagnostic for spotting redundant computation:
--
-- >>> :{
-- let repeatedSin :: (ExpJanus e) => e Double -> e Double
--     repeatedSin x = sin (x * x + 1) + sin (x * x + 1) * sin (x * x + 1)
-- :}
--
-- >>> rawSrc <- showRawJanusC "rep" (repeatedSin @JanusC)
-- >>> cseSrc <- showJanusC "rep" (repeatedSin @JanusCCSE)
-- >>> let countSub sub s = length [() | i <- [0 .. length s - length sub], take (length sub) (drop i s) == sub]
-- >>> (countSub "sin(" rawSrc, countSub "sin(" cseSrc)
-- (3,1)
--
-- Because 'CSEExp' is a backend-agnostic transformer, you can also run 'withCSE'
-- directly over 'Identity' or 'IO':
--
-- >>> runIdentity (withCSE (repeatedSin @(CSEExp Identity)) (Identity 0.5)) == runIdentity (repeatedSin @Identity 0.5)
-- True

-- $quote_th
-- === Monadic C Quasiquotes ("Janus.Backend.C.Quote")
--
-- When you need to drop into raw C99\/C11\/GCC\/CUDA—for example to bind an
-- exotic intrinsic or write a low-level backend instance—'jcStms' emits C
-- statements directly into the current 'JanusCM' block with hygienic
-- antiquotations (@$id:@, @$exp:@) and automatic @#include@ lifting:
--
-- >>> :{
-- let addOneQuote :: JanusC Int64 -> JanusCM (JanusC Int64)
--     addOneQuote (JanusCT mx) = do
--       RVal xExp <- liftJanusCM mx
--       (outId, outExp) <- freshCVar "q"
--       [jcStms| int64_t $id:outId = ($exp:xExp) + 1; |]
--       pure (JanusCT (pure (RVal outExp)))
-- :}
--
-- >>> withRawJanusC defaultCBuildConfig addOneQuote (\f -> f 41)
-- 42
--
-- === Ahead-of-Time Template Haskell Compilation ("Janus.Backend.C.TH")
--
-- For production binaries that want zero runtime @gcc@\/@dlopen@ startup
-- overhead, 'declareJanusC' compiles a Janus function at GHC compile time into
-- a cached @.o@ file linked directly via @addForeignFilePath@ and generates a
-- zero-overhead @foreign import ccall@ binding:
--
-- @
-- -- At top level in a module with {-# LANGUAGE TemplateHaskell #-}:
-- $(declareJanusC Unsafe "fast_fib" (fib \@JanusCMCSE \@JanusCCSE))
-- -- Generates: fast_fib :: Int64 -> IO Int64
-- @

-- $parallel_dejafu
-- Multi-threaded loops written with 'CmdParallel' ("Janus.Command.Parallel")
-- can be checked deterministically for data races and deadlocks using
-- 'ParallelDejaFuM' (backed by @Test.DejaFu.Conc.ConcIO@) without compiling
-- C code:
--
-- >>> :{
-- let parAtomicSum ::
--       (CmdJanus m e, CmdParallel m e, CmdAtomicAdd m e Int64) =>
--       e Int64 -> m (e Int64)
--     parAtomicSum n = do
--       raw <- M.calloc 1 (M.sizeOf (Proxy @Int64))
--       let accPtr = fromVoidPtr @_ @Int64 raw
--       parallelForRangeM "par_atomic" 0 n 4 (LACons accPtr LANil) $ \_tid lo hi (LACons p LANil) ->
--         rangeM lo hi $ \i -> void (atomicAddPtr p i)
--       res <- M.peek accPtr
--       M.free raw
--       pure res
-- :}
--
-- >>> (res, _trace) <- runParallelDejaFuM 4 (parAtomicSum @ParallelDejaFuM @ParallelDejaFu (ParallelDejaFu 16))
-- >>> fmap getParallelDejaFu res
-- Right 120
-- >>> withJanusC defaultCBuildConfig (parAtomicSum @JanusCMCSE @JanusCCSE) (\f -> f 16)
-- 120

-- $cuda_abt
-- Kernels written against 'CmdCUDA' (or its component classes:
-- @MonadReader ('CUDAThreadInfo' e)@, 'CmdSharedMem', 'CmdSync',
-- 'CmdWarpShuffle', 'CmdAtomicAdd', 'Janus.Backend.C.CUDA.CmdAsyncCopy',
-- 'Janus.Backend.C.CUDA.CmdWMMA') are portable across __four__ execution
-- backends:
--
-- 1. __'CUDAIOM'__: multi-threaded CPU CUDA emulator (faithful per-block
--    shared memory, 'syncWarp', 'syncBlock', 'syncGrid', warp shuffles,
--    atomics, and software WMMA—no GPU required).
-- 2. __'CUDADejaFuM'__: runs the exact same CUDA runtime under DejaFu to catch
--    missing @syncBlock@ barriers, shared-memory races, and deadlocks.
-- 3. __'JanusAbtGrid'__: compiles the kernel into a single-launch Argobots
--    C grid (@janus_abt_launch_grid@) on CPU.
-- 4. __'JanusCUDAMCSE'__: compiles via @nvcc@\/@nvJitLink@ to native NVIDIA
--    GPU machine code.
--
-- Let's write one shared-memory block-reduction kernel and run it on all four:
--
-- >>> :{
-- let blockSumKernel ::
--       forall m e.
--       ( CmdJanus m e,
--         CmdSharedMem m e,
--         CmdSync m,
--         CmdAtomicAdd m e Int32,
--         MonadReader (CUDAThreadInfo e) m
--       ) =>
--       e (Ptr Int32) -> e (Ptr Int32) -> m ()
--     blockSumKernel inp out =
--       withSharedArray (Proxy @4) $ \(smem :: e (Ptr Int32)) -> do
--         tid <- asks _cudaThreadInfoThreadIdxX
--         bid <- asks _cudaThreadInfoBlockIdxX
--         bdim <- asks _cudaThreadInfoBlockDimX
--         gid <- letM (bid * bdim + tid)
--         v <- M.peekElemOff inp (toIntegral gid)
--         M.pokeElemOff smem v (toIntegral tid)
--         syncBlock
--         whenM_ (tid `eq` 0) $ do
--           acc <- newRef (0 :: e Int32)
--           rangeM 0 4 $ \k -> M.peekElemOff smem k >>= \x -> modifyRef acc (+ x)
--           s <- readRef acc
--           _ <- atomicAddPtr out s
--           pure ()
-- :}
--
-- >>> let cfg2x4 = CUlaunchConfig 2 1 1 4 1 1 0 (CUstream nullPtr)
--
-- 1. Run on the CPU CUDA emulator ('CUDAIOM'):
--
-- >>> :{
-- withArray ([1..8] :: [Int32]) $ \pIn ->
--   alloca $ \pOut -> do
--     poke pOut (0 :: Int32)
--     launchCUDAIOM cfg2x4 (blockSumKernel @CUDAIOM @CUDAIO (CUDAIO pIn) (CUDAIO pOut))
--     peek pOut
-- :}
-- 36
--
-- 2. Verify barrier safety and race-freedom under 'CUDADejaFuM':
--
-- >>> :{
-- withArray ([1..8] :: [Int32]) $ \pIn ->
--   alloca $ \pOut -> do
--     poke pOut (0 :: Int32)
--     (res, _tr) <- launchCUDADejaFuM cfg2x4 (blockSumKernel @CUDADejaFuM @CUDADejaFu (CUDADejaFu pIn) (CUDADejaFu pOut))
--     val <- peek pOut
--     pure (res, val)
-- :}
-- (Right (),36)
--
-- 3. Compile and run as a single-launch Argobots CPU grid ('JanusAbtGrid'):
--
-- >>> :{
-- let abtHost :: JanusC (Ptr Int32) -> JanusC (Ptr Int32) -> JanusCM ()
--     abtHost pIn pOut =
--       emitAbtGridLaunchCSE "block_sum" (mkAbtGridDims1D 2 4) (LACons pIn (LACons pOut LANil)) $
--         \(LACons gi (LACons go LANil)) -> blockSumKernel gi go
-- :}
--
-- >>> abtSrc <- showJanusAbtGrid @PortableC "abt_entry" abtHost
-- >>> "janus_abt_launch_grid" `isInfixOf` abtSrc
-- True
-- >>> :{
-- (outVal, nLaunches) <- withAbtGridLaunchCount $
--   withArray ([1..8] :: [Int32]) $ \pIn ->
--     alloca $ \pOut -> do
--       poke pOut (0 :: Int32)
--       withJanusAbtGrid defaultCBuildConfig
--         (\(pi' :: LinuxX86_64C (Ptr Int32)) (po' :: LinuxX86_64C (Ptr Int32)) ->
--            emitAbtGridLaunchCSE "block_sum" (mkAbtGridDims1D 2 4) (LACons pi' (LACons po' LANil)) $
--              \(LACons gi (LACons go LANil)) -> blockSumKernel gi go)
--         (\f -> f pIn pOut)
--       peek pOut
-- :}
--
-- >>> (outVal, nLaunches)
-- (36,1)
--
-- 4. Inspect generated CUDA C++ ('showJanusCUDA') and execute on a native
-- NVIDIA GPU when one is available ('withCUDADeviceIfAvailable'):
--
-- >>> let cuSrc = showJanusCUDA "block_sum_gpu" (blockSumKernel @JanusCUDAMCSE @JanusCUDACSE)
-- >>> "__syncthreads()" `isInfixOf` cuSrc && "atomicAdd(" `isInfixOf` cuSrc
-- True
-- >>> :{
-- withCUDADeviceIfAvailable $ \dev ctx -> do
--   let nBytesIn = 8 * sizeOf (undefined :: Int32)
--       nBytesOut = sizeOf (undefined :: Int32)
--   withArray ([1..8] :: [Int32]) $ \pIn ->
--     alloca $ \pOut -> do
--       poke pOut (0 :: Int32)
--       withCuDeviceArray nBytesIn $ \dIn ->
--         withCuDeviceArray nBytesOut $ \dOut -> do
--           cuMemcpyHtoD dIn (castPtr pIn) (fromIntegral nBytesIn)
--           cuMemcpyHtoD dOut (castPtr pOut) (fromIntegral nBytesOut)
--           withJanusCUDA dev ctx defaultCBuildConfig
--             (blockSumKernel @JanusCUDAMCSE @JanusCUDACSE)
--             (\launch -> launch cfg2x4 dIn dOut)
--           cuMemcpyDtoH (castPtr pOut) dOut (fromIntegral nBytesOut)
--           res <- peek pOut
--           if res == 36 then pure () else fail ("unexpected GPU sum: " <> show res)
-- :}
-- ...

-- $transformers
-- === Reader Transformer ("Janus.Control.Reader")
--
-- @('ReaderT' r m, 'ReaderExp' r e)@ lifts /every/ Janus expression, command,
-- SIMD, gang, and fixpoint class through a compile-time environment @r@ with
-- zero runtime cost. Custom @Reader@-backed monads can derive all Janus
-- instances in a single Template Haskell splice via 'deriveJanusReader':
--
-- >>> :{
-- let scaledAdd :: (CmdJanus (ReaderT Int64 m) (ReaderExp Int64 e), CmdJanus m e) => ReaderExp Int64 e Int64 -> ReaderT Int64 m (ReaderExp Int64 e Int64)
--     scaledAdd x = do
--       k <- ask
--       pure (x * fromIntegral k + 1)
-- :}
--
-- >>> runIdentity . getReaderExp <$> runReaderT (scaledAdd @IO @Identity (ReaderExp 5)) 3
-- 16
-- >>> withJanusC defaultCBuildConfig (\x -> getReaderExp <$> runReaderT (scaledAdd @JanusCMCSE @JanusCCSE (ReaderExp x)) 3) (\f -> f 5)
-- 16
--
-- === Benchmarking & Autotuning Transformer ("Janus.Bench")
--
-- @('BenchT' c m e, 'Bench' c e)@ wraps 'ReaderT' over a Higher-Kinded
-- @ChoiceSpace c@ so you can parameterize an algorithm over competing
-- implementations ('choose'), instrument phases with 'withNamedTimer',
-- benchmark all configurations via a pure-Janus Bayesian bootstrap runner
-- ('Janus.Bench.benchmarkAndSelectC' \/ 'Janus.Bench.benchmarkSimpleIO'), and
-- deploy the winning choice in production with 'runProduction' \/
-- 'Janus.Bench.loadSelectionTH' (where timers compile away to @pure ()@ with
-- zero overhead):
--
-- >>> :{
-- let benchBody ::
--       (CmdJanus (BenchT (SimpleChoice String) m e) (Bench (SimpleChoice String) e), CmdNamedTimer m e) =>
--       Bench (SimpleChoice String) e Int64 -> BenchT (SimpleChoice String) m e (Bench (SimpleChoice String) e Int64)
--     benchBody x = do
--       mode <- choose simpleImpl
--       withNamedTimer "compute" $
--         pure (if mode == "square" then x * x else x * 2)
-- :}
--
-- >>> runIdentity <$> runProduction (SimpleChoice (Identity "square")) (benchBody @IO @Identity (liftBench 7))
-- 49
-- >>> withJanusC defaultCBuildConfig (\x -> runProduction (SimpleChoice (Identity "double")) (benchBody @LinuxX86_64CMCSE @LinuxX86_64CCSE (liftBench x))) (\f -> f 7)
-- 14
--
-- (For the vectorizing 'SPMDM' \/ 'SPMD' transformer, see
-- "Janus.Tutorial.SIMD".)

-- $playbook
-- A practical debugging workflow when developing a new Janus kernel:
--
-- 1. __Start on @(IO, Identity)@__: verify algorithmic correctness in GHCi
--    and write Hedgehog properties against a pure Haskell reference.
-- 2. __Inspect generated code__: call 'showRawJanusC' vs 'showJanusC',
--    'showJanusCWith' (e.g., 'x86Baseline' vs 'x86AVX2'), 'showJanusAbtGrid',
--    or 'showJanusCUDA' to verify fusion, CSE, vectorization, and barrier
--    placement before running anything.
-- 3. __Emulate GPU kernels on CPU__: run 'launchCUDAIOM' (or
--    'launchCUDAIOMCooperative' for 'syncGrid') to debug shared-memory indexing
--    and warp shuffles with normal CPU tooling.
-- 4. __Verify concurrency schedules__: run 'runParallelDejaFuM' or
--    'launchCUDADejaFuM' to expose races and missing barriers deterministically.
-- 5. __Gate host ISA & check leaks__: use 'withHostX86Features' to test
--    lower SIMD tiers locally, and 'Janus.Alloc.Stats.withAllocTracker'
--    (covered in "Janus.Tutorial.Data") to assert zero live blocks/bytes.
-- 6. __Profile & autotune__: set @JANUS_EXEC_TIMING_FILE=timings.csv@ to log
--    compile\/execute latency on 'withJanusC', check single-launch counts via
--    'withAbtGridLaunchCount' \/ 'Janus.Backend.C.CUDA.withCUDALaunchCount',
--    and tune variants with "Janus.Bench".
--
-- Next: "Janus.Tutorial.Control" shows how high-level streaming and
-- state-machine combinators fuse down to single loops and computed-goto tables.
