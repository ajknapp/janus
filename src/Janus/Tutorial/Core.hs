{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial.Core
-- Description : Low-level expression and command typeclasses assembled into ExpJanus and CmdJanus
--
-- Previous: "Janus.Tutorial" | Next: "Janus.Tutorial.Backends"
--
-- Janus is built as a fine-grained hierarchy of finally-tagless typeclasses:
--
-- * __Pure expressions__ live in @e a@ (parameterized by an expression
--   constructor @e :: Type -> Type@) and are bundled into 'ExpJanus'.
-- * __Imperative commands__ live in @m a@ (paired with @e@ via functional
--   dependencies @m -> e, e -> m@) and are bundled into 'CmdJanus' (pure
--   compute + memory) and 'CmdJanusIO' (+ @FILE*@ I\/O and formatting).
--
-- You can always constrain functions with individual classes (e.g.,
-- @'ExpOrd' e 'Int64'@, @'CmdRef' m e@), or simply use 'ExpJanus' \/ 'CmdJanus'
-- for concise, backend-polymorphic signatures.
module Janus.Tutorial.Core
  ( -- * 1. Typing Witnesses & Element Capability Bundles
    -- $typing

    -- * 2. Pure Expressions: Logic, Arithmetic, Casts, Let & Special Math
    -- $expressions

    -- * 3. Mutable State & Structured Control Flow
    -- $control

    -- * 4. Memory, Pointers & Local Outlined Functions
    -- $memory

    -- * 5. Formatted I/O, Timers & Parallel Loops
    -- $io_parallel

    -- * 6. How Everything Assembles into ExpJanus, CmdJanus & CmdJanusIO
    -- $assembly
  )
where

import Data.Complex (Complex)
import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.Word (Word64)
import Foreign.Ptr (Ptr)
import Janus
  ( CmdElem,
    CmdJanus,
    CmdJanusIO,
    CmdLocalFun,
    ExpComplexElem,
    ExpFloat,
    ExpInt,
    ExpJanus,
    ExpNum,
    ExpPrimitives,
    ExpScalar,
    JanusTyped,
    KnownJanusType,
    LocalArgs (..),
    TypeableTyped,
    localFunArgsM,
    localFunArgsM_,
    withJanusType,
  )
import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, showRawJanusC, withJanusC)
import Janus.Command.Case (CmdCase (..))
import Janus.Command.Cond (CmdCond (..), ifThenElseM, unlessM_, whenM_)
import Janus.Command.Format (CmdFormat (..), CmdPutString (..), CmdString (..))
import Janus.Command.Goto (CmdComputedGoto (..), GotoResult (..), Tag (..), computedGotoHalt)
import Janus.Command.IO (CmdIO (..))
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdMem (..),
    CmdMemCopy (..),
    CmdPrefetch (..),
    CmdRefPtr (..),
    CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
    ExpSized (..),
  )
import Janus.Command.Parallel (CmdParWorker, CmdParallel (..))
import Janus.Command.Range (CmdRange (..), LoopHint (..), defaultLoopHint, ivdepHint, stepHint, unrollHint)
import Janus.Command.Ref (Cell (..), CmdRef (..), RefCell (..), modifyCell, modifyRef)
import Janus.Command.TicToc (CmdTicToc (..), ticTocDelta)
import Janus.Command.While (CmdWhile (..))
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpBoolCast (..), ExpFloatingCast (..), ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..), branchFreeCond)
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Extract (ExpExtract (..))
import Janus.Expression.Inject (ExpInject (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Let (ExpLet (..))
import qualified Janus.Expression.Let.Do as LetDo
import Janus.Expression.Math (ExpComplex (..), FMA (..), Hypot (..))
import Janus.Expression.MurmurHash (ExpMurmurHash (..), hash64, murmurHash)
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SpecialMath (ExpSpecialMath (..))
import Janus.Fix (ExpFix (..))

-- $setup
-- >>> :set -XDataKinds -XFlexibleContexts -XGADTs -XQualifiedDo -XRankNTypes -XScopedTypeVariables -XTypeApplications
-- >>> import Data.Complex (Complex (..))
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int32, Int64)
-- >>> import Data.List (isInfixOf)
-- >>> import Data.Proxy (Proxy (..))
-- >>> import Data.Word (Word32, Word64, Word8)
-- >>> import Foreign.Ptr (Ptr)
-- >>> import Janus
-- >>> import Janus.Backend.C (JanusC, JanusCCSE, JanusCMCSE, showJanusC, showRawJanusC, withJanusC)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Command.Case (switchCase_)
-- >>> import Janus.Command.Cond (ifThenElseM, ifThenElseM_, whenM_)
-- >>> import Janus.Command.Format (hformat, hputString, withString)
-- >>> import Janus.Command.Goto (computedGoto, computedGotoHalt)
-- >>> import Janus.Command.IO (fclose, fopen)
-- >>> import qualified Janus.Command.Memory as M
-- >>> import Janus.Command.Parallel (CmdParallel (..))
-- >>> import Janus.Command.Range (ivdepHint, rangeHintM, rangeM, unrollHint)
-- >>> import Janus.Command.Ref (Cell (..), letM, modifyCell, modifyRef, newCell, newRef, readRef, writeRef)
-- >>> import Janus.Command.TicToc (tic, ticTocDelta, toc)
-- >>> import Janus.Command.While (whileM)
-- >>> import Janus.Expression.Bits (ExpBits (..))
-- >>> import Janus.Expression.Bool (ExpBool (..))
-- >>> import Janus.Expression.Cast (ExpBoolCast (..), ExpFloatingCast (..), ExpIntegralCast (..), ExpPtrCast (..))
-- >>> import Janus.Expression.Cond (ifThenElse)
-- >>> import Janus.Expression.Eq (eq, ne)
-- >>> import Janus.Expression.Inject (inject)
-- >>> import Janus.Expression.Integral (quotient, remainder)
-- >>> import Janus.Expression.Let (let_)
-- >>> import qualified Janus.Expression.Let.Do as LetDo
-- >>> import Janus.Expression.Math (ExpComplex (..), fma, hypot)
-- >>> import Janus.Expression.MurmurHash (murmurHash)
-- >>> import Janus.Expression.Ord (ge, gt, le, lt, max', min')
-- >>> import Janus.Expression.SpecialMath (ExpSpecialMath (..))
-- >>> import Janus.Fix (ExpFix (fun))

-- $typing
-- Every Janus expression backend @e@ declares which Haskell types it can
-- represent via the open type family @'JanusTyped' e :: Type -> Constraint@:
--
-- * For 'Identity', @'JanusTyped' Identity@ is a blanket constraint satisfied
--   by every type.
-- * For C backends (@JanusCT t@), @'JanusTyped' (JanusCT t)@ is @JanusCTyped@,
--   covering booleans, fixed-width integers (@Int8..Int64@, @Word8..Word64@,
--   @Foreign.C@ integers), floats (@Float@, @Double@, @CFloat@, @CDouble@),
--   @Complex Float@\/@Complex Double@, pointers, and C-ABI structs
--   ('Janus.Data.HKD.CStruct').
--
-- 'KnownJanusType' wraps 'JanusTyped' as a class so GHC's
-- @QuantifiedConstraints@ compose cleanly across backends and transformers;
-- 'withJanusType' brings @'JanusTyped' e a@ into scope whenever a low-level
-- primitive asks for it directly.
--
-- When writing functions polymorphic in /both/ backend @e@ and scalar element
-- type @a@, use the capability synonyms in "Janus.Constraints":
-- 'ExpScalar', 'ExpNum', 'ExpInt', 'ExpFloat', 'ExpComplexElem', and 'CmdElem'.
--
-- >>> :{
-- let clampAndSquare :: forall e a. (ExpJanus e, ExpFloat e a) => e a -> e a -> e a -> e a
--     clampAndSquare lo hi x =
--       withJanusType @a @e $
--         let_ (min' hi (max' lo x)) (\c -> fma c c 1)
-- :}
--
-- Note that compiling a /pure/ @'JanusCCSE'@ function with 'withJanusC' yields
-- a pure Haskell function (so wrap the call in @pure@), whereas compiling a
-- /monadic/ @'JanusCMCSE'@ function yields an @IO@ action directly.
--
-- >>> runIdentity (clampAndSquare @Identity @Double 0 5 7)
-- 26.0
-- >>> withJanusC defaultCBuildConfig (clampAndSquare @JanusCCSE @Double) (\f -> pure (f 0 5 7))
-- 26.0

-- $expressions
-- === Booleans, Comparisons, Bitwise & Integer Division
--
-- Standard Haskell 'Num', 'Fractional', and 'Floating' work directly on @e a@
-- because Janus lifts them for every backend. Operations whose return type is
-- @e Bool@ or that clash with Prelude live in dedicated classes:
--
-- * 'ExpBool' ("Janus.Expression.Bool"): 'true', 'false', 'land', 'lor', 'lnot'.
-- * 'ExpEq' \/ 'ExpOrd' ("Janus.Expression.Eq", "Janus.Expression.Ord"):
--   'eq', 'ne', 'lt', 'le', 'gt', 'ge', @min'@, @max'@.
-- * 'ExpIntegral' ("Janus.Expression.Integral"): 'quotient', 'remainder'
--   (C @/@ and @%@; Haskell 'quot' and 'rem').
-- * 'ExpBits' ("Janus.Expression.Bits"): 'iand', 'ior', 'ieor', 'inot',
--   'lshift', 'rshift'.
-- * Cast classes ("Janus.Expression.Cast"): 'ExpBoolCast', 'ExpIntegralCast',
--   'ExpFloatingCast', 'ExpPtrCast' ('toIntegral', 'toFloating', 'fromBool',
--   'toBool', 'ptrCast', 'toVoidPtr', 'fromVoidPtr').
-- * 'ExpCond' ("Janus.Expression.Cond"): 'ifThenElse', 'branchFreeCond'.
--
-- >>> :{
-- let isEvenAndMasked :: (ExpJanus e) => e Word32 -> e Word32
--     isEvenAndMasked x =
--       ifThenElse ((x `iand` 1) `eq` 0) (x `rshift` 1) ((x `lshift` 1) `ior` 1)
-- :}
--
-- >>> runIdentity (isEvenAndMasked @Identity 10)
-- 5
-- >>> withJanusC defaultCBuildConfig (isEvenAndMasked @JanusCCSE) (\f -> pure (f 7))
-- 15
--
-- === Explicit Sharing with @let_@ and @QualifiedDo@
--
-- In a finally-tagless EDSL, a Haskell @let@ duplicates code if used twice
-- (unless CSE later merges it). 'ExpLet' ('let_') binds a C local variable
-- immediately; "Janus.Expression.Let.Do" rebinds @(>>=) = let_@ so you can
-- write pure expression pipelines with @QualifiedDo@:
--
-- >>> :{
-- let polyWithLet :: (ExpJanus e) => e Double -> e Double
--     polyWithLet x = LetDo.do
--       y <- x * x + 1
--       z <- y * y
--       z + y
-- :}
--
-- >>> runIdentity (polyWithLet @Identity 3)
-- 110.0
-- >>> rawSrc <- showRawJanusC "poly_let" (polyWithLet @JanusC)
-- >>> "double " `isInfixOf` rawSrc
-- True
--
-- === Math, Complex Numbers, Special Math & Hashing
--
-- * 'FMA' ('fma'), 'Hypot' ('hypot'), and 'ExpComplex' ('mkComplex',
--   'rePart', 'imPart', 'conjE') are included in 'ExpJanus'.
-- * 'ExpSpecialMath' ("Janus.Expression.SpecialMath") adds 'lgammaE',
--   'digammaE', 'trigammaE', 'erfE', 'erfcE', 'erfinvE', 'log1pE', 'expm1E',
--   'rsqrtE', and IEEE rounding ops across 'Identity', C, CUDA, and Argobots.
-- * 'ExpMurmurHash' ("Janus.Expression.MurmurHash") provides deterministic
--   64-bit hashing ('murmurHash') across scalars, pointers, and byte spans.
--
-- >>> :{
-- let complexNormSq :: (ExpJanus e) => e Double -> e Double -> e Double
--     complexNormSq re im =
--       let z = mkComplex re im
--        in rePart (z * conjE z)
-- :}
--
-- >>> runIdentity (complexNormSq @Identity 3 4)
-- 25.0
-- >>> withJanusC defaultCBuildConfig (complexNormSq @JanusCCSE) (\f -> pure (f 3 4))
-- 25.0
--
-- >>> :{
-- let specialCheck :: (ExpSpecialMath e Double) => e Double -> e Double
--     specialCheck x = lgammaE x + log1pE x + erfE 0
-- :}
--
-- >>> abs (runIdentity (specialCheck @Identity 4.0) - (log 6.0 + log 5.0)) < 1e-12
-- True
-- >>> runIdentity (murmurHash @Identity (42 :: Identity Int64)) == runIdentity (murmurHash @Identity (42 :: Identity Int64))
-- True

-- $control
-- Imperative Janus programs run in a monad @m@ paired with expression type @e@.
--
-- === Mutable References & Composite @RefCell@
--
-- * 'CmdRef' ("Janus.Command.Ref"): 'newRef', 'readRef', 'writeRef',
--   'modifyRef', and 'letM' (evaluate an expression once into an immutable C
--   local).
-- * 'RefCell' generalizes mutable state to composite values—scalars, @()@,
--   tuples, and HKD records—via 'newCell', 'readCell', 'writeCell', and
--   'modifyCell', without allocating heap structs.
--
-- >>> :{
-- let fib :: forall m e. (CmdJanus m e) => e Int64 -> m (e Int64)
--     fib n = do
--       st <- newCell (0 :: e Int64, 1 :: e Int64)
--       rangeM 0 n $ \_ ->
--         modifyCell st (\(a, b) -> (b, a + b))
--       fst <$> readCell st
-- :}
--
-- >>> runIdentity <$> fib @IO @Identity (Identity 10)
-- 55
-- >>> withJanusC defaultCBuildConfig (fib @JanusCMCSE @JanusCCSE) (\f -> f 10)
-- 55
--
-- === Conditionals, Loops, Switch & Computed Goto
--
-- * 'CmdCond': 'ifThenElseM_', 'ifThenElseM', 'whenM_', 'unlessM_'.
-- * 'CmdWhile': @'whileM' initCond (\condRef -> ...)@ allocates the loop
--   continuation flag explicitly so the body can break early via
--   @writeRef condRef false@.
-- * 'CmdRange': @'rangeM' lo hi body@ and @'rangeHintM' hint lo hi body@
--   (emitting @#pragma GCC unroll@ \/ @#pragma GCC ivdep@ via 'unrollHint' \/
--   'ivdepHint').
-- * 'CmdCase': @'switchCase_' tag [(0, ...), (1, ...)] defaultArm@.
-- * 'CmdComputedGoto' ("Janus.Command.Goto"): @'computedGoto' initLabel blocks@
--   emits a GNU computed-goto jump table (@&&L_0@, @goto *jt[next]@) on CPU C
--   and automatically lowers to a @while/switch@ state loop on CUDA. Returning
--   'computedGotoHalt' (@-1@) exits the dispatch region.
--
-- >>> :{
-- let collatzSteps :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     collatzSteps n0 = do
--       x <- newRef n0
--       steps <- newRef 0
--       whileM (n0 `gt` 1) $ \go -> do
--         v <- readRef x
--         ifThenElseM_ ((v `remainder` 2) `eq` 0)
--           (writeRef x (v `quotient` 2))
--           (writeRef x (3 * v + 1))
--         modifyRef steps (+ 1)
--         v' <- readRef x
--         whenM_ (v' `le` 1) (writeRef go false)
--       readRef steps
-- :}
--
-- >>> runIdentity <$> collatzSteps @IO @Identity (Identity 6)
-- 8
-- >>> withJanusC defaultCBuildConfig (collatzSteps @JanusCMCSE @JanusCCSE) (\f -> f 6)
-- 8
--
-- >>> :{
-- let gotoDemo :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     gotoDemo n = do
--       acc <- newRef 0
--       i <- newRef 0
--       computedGoto 0
--         [ do -- Block 0: add i and jump to Block 1 (or halt)
--              cur <- readRef i
--              ifThenElseM (cur `lt` n)
--                (modifyRef acc (+ cur) >> pure 1)
--                (pure computedGotoHalt),
--           do -- Block 1: increment i and jump back to Block 0
--              modifyRef i (+ 1)
--              pure 0
--         ]
--       readRef acc
-- :}
--
-- >>> runIdentity <$> gotoDemo @IO @Identity (Identity 5)
-- 10
-- >>> withJanusC defaultCBuildConfig (gotoDemo @JanusCMCSE @JanusCCSE) (\f -> f 5)
-- 10

-- $memory
-- === Aligned Heap Memory, Pointer Arithmetic & Stack Buffers
--
-- "Janus.Command.Memory" provides typed, SIMD-aligned memory primitives:
--
-- * 'ExpSized' ('sizeOf', 'alignOf') and 'ExpPtr' ('nullPtr', 'ptrAdd' for
--   byte offsets, 'ptrIndex' for typed element offsets).
-- * 'CmdMem' ('malloc', 'calloc', 'realloc', 'free' — 64-byte SIMD-aligned on
--   CPU), 'CmdDynamicAligned' ('alignedMalloc', persistent 'scratchAcquire' \/
--   'scratchRelease'), and 'CmdMemCopy' ('cmdMemcpy', 'cmdMemmove', 'cmdMemset').
-- * 'CmdStorable' ('peek', 'poke', 'peekElemOff', 'pokeElemOff' — note
--   argument order @pokeElemOff ptr val idx@!), 'CmdRefPtr' ('withRefPtr').
-- * Optional capabilities outside 'CmdJanus': 'CmdStackArray' ('withStackBytes'
--   for zero-malloc 64-byte-aligned C stack buffers) and 'CmdPrefetch'.
--
-- >>> :{
-- let allocAndSum :: forall m e. (CmdJanus m e) => e Int64 -> m (e Int64)
--     allocAndSum n = do
--       let bytes = n * M.sizeOf (Proxy @Int64)
--       raw <- M.malloc bytes
--       let ptr = fromVoidPtr @_ @Int64 raw
--       rangeM 0 n $ \i -> M.pokeElemOff ptr (i * 2) i
--       acc <- newRef 0
--       rangeM 0 n $ \i -> do
--         v <- M.peekElemOff ptr i
--         modifyRef acc (+ v)
--       M.free raw
--       readRef acc
-- :}
--
-- >>> runIdentity <$> allocAndSum @IO @Identity (Identity 5)
-- 20
-- >>> withJanusC defaultCBuildConfig (allocAndSum @JanusCMCSE @JanusCCSE) (\f -> f 5)
-- 20
--
-- === Recursion & Outlined Local C Functions (@ExpFix@ and @CmdLocalFun@)
--
-- Haskell recursion normally unrolls infinitely during staging. To emit a real
-- recursive or shared @static@ C helper function, use:
--
-- * 'CmdLocalFun' ('localFunArgsM' \/ 'localFunArgsM_') over heterogeneous
--   'LocalArgs' — included in 'CmdJanus' and scope-safe via its rank-2 body.
-- * 'ExpFix' ('fun') in "Janus.Fix" for curried pure or monadic recursion.
--
-- >>> :{
-- let factLocal :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     factLocal n =
--       localFunArgsM "fact_rec"
--         (\self (LACons k LANil) ->
--            ifThenElseM (k `le` 1)
--              (pure 1)
--              (do sub <- self (LACons (k - 1) LANil)
--                  pure (k * sub)))
--         (LACons n LANil)
-- :}
--
-- >>> runIdentity <$> factLocal @IO @Identity (Identity 6)
-- 720
-- >>> withJanusC defaultCBuildConfig (factLocal @JanusCMCSE @JanusCCSE) (\f -> f 6)
-- 720
-- >>> src <- showJanusC "fact_entry" (factLocal @JanusCMCSE @JanusCCSE)
-- >>> "fact_rec" `isInfixOf` src
-- True

-- $io_parallel
-- === Formatted I\/O & Cycle Timers
--
-- 'CmdJanusIO' extends 'CmdJanus' with 'CmdIO' ('stdout', 'stderr', 'fopen',
-- 'fclose'), 'CmdString' ('withString'), 'CmdPutString' ('hputString'), and
-- 'CmdFormat' ('hformat'). "Janus.Command.TicToc" adds high-resolution cycle
-- counters ('tic', 'toc', 'ticTocDelta', lowering to @rdtsc@\/@rdtscp@ on
-- @LinuxX86_64@).
--
-- >>> :{
-- let writeGreeting :: (CmdJanusIO m e) => e Int64 -> m (e Int64)
--     writeGreeting n = do
--       withString "/dev/null" $ \path ->
--         withString "w" $ \mode -> do
--           fh <- fopen path mode
--           withString "n=" (hputString fh)
--           hformat fh n "\n"
--           _ <- fclose fh
--           pure n
-- :}
--
-- >>> withJanusC defaultCBuildConfig (writeGreeting @JanusCMCSE @JanusCCSE) (\f -> f 42)
-- 42
--
-- === Parallel Loops (@CmdParallel@)
--
-- 'CmdParallel' ("Janus.Command.Parallel") runs a rank-2 'CmdParWorker' body
-- across chunks of @[lo, hi)@. On 'IO' it uses @Control.Concurrent.Async@; on
-- C backends it outlines the worker and calls Argobots work-stealing
-- @janus_abt_parallel_for@; on 'Janus.Command.Parallel.ParallelDejaFuM' it
-- runs under DejaFu's deterministic concurrency verifier!
--
-- >>> :{
-- let parallelFill :: (CmdJanus m e, CmdParallel m e) => e Int64 -> m (e Int64)
--     parallelFill n = do
--       raw <- M.calloc n (M.sizeOf (Proxy @Int64))
--       let ptr = fromVoidPtr @_ @Int64 raw
--       parallelForRangeM "fill_sq" 0 n 16 (LACons ptr LANil) $ \_tid lo hi (LACons p LANil) ->
--         rangeM lo hi $ \i -> M.pokeElemOff p (i * i) i
--       acc <- newRef 0
--       rangeM 0 n $ \i -> M.peekElemOff ptr i >>= \v -> modifyRef acc (+ v)
--       M.free raw
--       readRef acc
-- :}
--
-- >>> runIdentity <$> parallelFill @IO @Identity (Identity 10)
-- 285
-- >>> withJanusC defaultCBuildConfig (parallelFill @JanusCMCSE @JanusCCSE) (\f -> f 10)
-- 285

-- $assembly
-- The table below summarizes how the fine-grained typeclasses assemble into
-- the three primary consumer bundles in "Janus.Constraints":
--
-- @
-- ExpJanus e
--  ├── ExpBool, ExpCond, ExpLet
--  ├── ExpPtrCast, ExpPtrWord, ExpStructPtr, ExpStructVal
--  ├── ExpPrimitives (Bool, CBool, Int8..64, Word8..64, CInts, Float, Double, Complex, Ptrs)
--  │     └─ each scalar carries ExpEq, ExpOrd, Num, ExpIntegral/ExpBits or Floating/FMA/Hypot,
--  │        casts, and ExpMurmurHash
--  └── forall x. (Storable x, JanusCTyped x) => KnownJanusType e x, ExpSized e x, ExpPtr e x
--
-- CmdJanus m e   (m -> e, e -> m)
--  ├── Monad m, ExpJanus e
--  ├── CmdLocalFun, CmdRef
--  ├── CmdCond, CmdWhile, CmdRange, CmdCase, CmdComputedGoto
--  ├── CmdMem, CmdMemCopy, CmdDynamicAligned
--  └── forall x. (Storable x, JanusCTyped x) => CmdStorable m e x, CmdRefPtr m e x, RefCell m e (e x)
--
-- CmdJanusIO m e
--  ├── CmdJanus m e
--  └── CmdIO, CmdString, CmdPutString, CmdFormat (Int8..64, Word8..64, Float, Double)
-- @
--
-- Capabilities that depend on target architecture or execution model remain
-- opt-in alongside 'CmdJanus': 'ExpSpecialMath', 'CmdStackArray',
-- 'CmdPrefetch', 'CmdTicToc', 'CmdParallel', 'Janus.Command.Parallel.SIMD.CmdParSIMD',
-- 'Janus.Expression.SIMD.ExpSIMD', 'Janus.SPMD.CmdOptimalGang', and
-- 'Janus.Backend.C.CUDA.CmdCUDA'.
--
-- Continue to "Janus.Tutorial.Backends" to explore every backend and
-- transformer implementing these typeclasses and how to use them for debugging.
