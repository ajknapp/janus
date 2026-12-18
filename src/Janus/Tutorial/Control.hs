{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial.Control
-- Description : Zero-overhead control flow fusion: Unfold, Fold, Stream, Drain, Pipe, and Mealy
--
-- Previous: "Janus.Tutorial.Backends" | Next: "Janus.Tutorial.SIMD"
--
-- Traditional functional streaming libraries rely on GHC's optimizer to fuse
-- intermediate allocations away. Janus takes a stronger, one-pass staging
-- approach: its control-flow combinators are structured so that /every/
-- pipeline fuses by construction into a single loop or flat jump table in C,
-- with zero intermediate structs or heap allocations.
module Janus.Tutorial.Control
  ( -- * 1. How Fusion Works (Step, Codensity, & Existential Refs)
    -- $fusion

    -- * 2. Unfold & Fold: Existential Single-Pass Hylomorphisms
    -- $unfold_fold

    -- * 3. Stream & Drain: Two-Layer CPS Streams with Bracketed Teardown
    -- $stream_drain

    -- * 4. Pipe: Arrow & Categorical Stream Transducers
    -- $pipe

    -- * 5. Mealy: Finite-State Machines & Computed-Goto Jump Tables
    -- $mealy

    -- * 6. Conversion Cheat-Sheet
    -- $conversions
  )
where

import Control.Arrow (Arrow, ArrowPlus)
import Data.Profunctor (Choice)
import Janus.Control.CSV (CSVRow, ToCSVField, ToCSVRow, drainCSVHandle)
import Janus.Control.Drain (Drain (..), drainFind, drainFold, drainMeanVariance, drainSum, runDrain)
import Janus.Control.Fold (Fold (..), foldF, hyloUnfoldFold, lengthF, meanF, sumF)
import Janus.Control.Mealy
  ( CompileConfig (..),
    DispatchStrategy (..),
    Fin (..),
    Finite (..),
    FiniteEnum (..),
    Mealy,
    MealyC (..),
    MealyM (..),
    StepF (..),
    evalMealyPure,
    hyloMealy,
    hyloMealyBuffer,
    liftMealyC,
    mealyStateCount,
    minimizeMealy,
    productMealy,
    runMachineBuffer,
    runMealyStreamWith,
    (~>),
  )
import Janus.Control.Pipe
  ( Pipe (..),
    Sink,
    branchPipe,
    decodePipe,
    delayP,
    dropP,
    filterP,
    foldToDrain,
    hyloPipe,
    mealyToPipe,
    mealyToPipeRef,
    pipeM,
    premapPipeD,
    productPipe,
    runPipe,
    switchPipe,
    takeP,
  )
import Janus.Control.Step (Step (..))
import Janus.Control.Stream
  ( Stream (..),
    alignWithS,
    bracketS,
    filterS,
    rangeS,
    runStream,
    theseS,
    unionSortedByS,
  )
import Janus.Control.Unfold (Unfold (..), range, weldU)

-- $setup
-- >>> :set -XDataKinds -XDeriveGeneric -XDerivingStrategies -XDerivingVia -XFlexibleContexts -XLambdaCase -XRankNTypes -XScopedTypeVariables -XTypeApplications
-- >>> import Control.Applicative (Alternative (..), liftA2)
-- >>> import Control.Arrow (Arrow (..), ArrowPlus (..), ArrowZero (..))
-- >>> import Control.Category ((>>>))
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int64)
-- >>> import Data.List (isInfixOf)
-- >>> import qualified Data.Semialign as SA
-- >>> import Data.These (These (..))
-- >>> import GHC.Generics (Generic)
-- >>> import Janus
-- >>> import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, withJanusC)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Command.Goto (Tag, unsafeTag)
-- >>> import Janus.Command.Ref (modifyRef, newRef, readRef)
-- >>> import Janus.Control.Drain (drainFind, drainFold, drainMeanVariance, drainSum, runDrain)
-- >>> import Janus.Control.Fold (Fold, foldF, hyloUnfoldFold, lengthF, meanF, sumF)
-- >>> import Janus.Control.Mealy (CompileConfig (..), DispatchStrategy (..), Finite (..), FiniteEnum (..), Mealy, MealyC, StepF (..), evalMealyPure, hyloMealy, liftMealyC, mealy, mealyStateCount, minimizeMealy, (~>))
-- >>> import Janus.Control.Pipe (branchPipe, decodePipe, delayP, dropP, filterP, hyloPipe, mealyToPipe, mealyToPipeRef, pipeM, productPipe, runPipe, takeP)
-- >>> import Janus.Control.Stream (alignWithS, bracketS, filterS, rangeS, theseS)
-- >>> import Janus.Control.Unfold (range)
-- >>> import Janus.Expression.Cast (toFloating)
-- >>> import Janus.Expression.Cond (ifThenElse)
-- >>> import Janus.Expression.Eq (eq)
-- >>> import Janus.Expression.Integral (remainder)
-- >>> import Janus.Expression.Ord (ge, gt, lt)

-- $fusion
-- Janus provides five complementary fusion abstractions:
--
-- * 'Unfold' & 'Fold': existential mutable-ref producers and Moore-style left
--   folds that pair state references under 'Applicative' so multiple statistics
--   compute in a single @whileM@ loop ('hyloUnfoldFold').
-- * 'Stream', 'Pipe', & 'Drain': two-layer continuation-passing (CPS)
--   abstractions built over @'Control.Monad.Codensity.Codensity' m ('Control.Monad.Cont.ContT' () m ('Step' a))@.
--   The outer @Codensity@ allocates mutable loop references once and runs
--   guaranteed 'bracketS' cleanup on exit; the inner @ContT@ inlines
--   downstream consumers directly into every 'Yield' \/ 'Skip' \/ 'Stop' arm
--   so @Step@ tags never exist at runtime in C.
-- * 'Mealy' \/ 'MealyC': finite-state transducers whose static 'Finite' state
--   spaces compose multiplicatively at Haskell staging time and compile into
--   flat GNU computed-goto jump tables (@&&L_goto_...@, @goto *jt_[idx]@).

-- $unfold_fold
-- An @'Unfold' m e a@ pairs an existential mutable reference with a Janus
-- continuation predicate; a @'Fold' m a b@ pairs an existential accumulator
-- with step and extraction actions.
--
-- Because 'Fold' is an 'Applicative' (and 'Profunctor', 'Num', 'Fractional',
-- 'Floating'), combining @'sumF'@ and @'lengthF'@ pairs their references and
-- computes both in __one__ @whileM@ pass via 'hyloUnfoldFold':
--
-- >>> :{
-- let sumAndCount :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     sumAndCount n = do
--       let stats = liftA2 (\s c -> s * 100 + c) sumF lengthF
--       hyloUnfoldFold (range 1 (n + 1)) stats
-- :}
--
-- >>> runIdentity <$> sumAndCount @IO @Identity (Identity 5)
-- 1505
-- >>> withJanusC defaultCBuildConfig (sumAndCount @JanusCMCSE @JanusCCSE) (\f -> f 5)
-- 1505
-- >>> src <- showJanusC "sum_count" (sumAndCount @JanusCMCSE @JanusCCSE)
-- >>> "while (" `isInfixOf` src
-- True

-- $stream_drain
-- 'Stream' supports rich composition while compiling down to flat C loops:
--
-- * 'Monad': nested loops (Cartesian products \/ @concatMap@).
-- * 'Alternative' (@\<|\>@): sequential concatenation with zero extra @Skip@s.
-- * 'Data.Semialign.Semialign' \/ 'Zip': lockstep 'zipWith' (Skip-invariant)
--   and 'alignWithS' \/ 'theseS' without needing @RefCell@ on @These@.
-- * 'bracketS': guarantees release actions run even when a short-circuiting
--   'Drain' ('drainFind', 'Janus.Control.Drain.drainAny',
--   'Janus.Control.Drain.drainFirst') breaks out early.
--
-- === Monadic Nested Loops & Concatenation
--
-- >>> :{
-- let triPairs :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     triPairs n = runDrain drainSum $ do
--       i <- rangeS 0 n
--       j <- rangeS 0 i
--       pure (10 * i + j)
-- :}
--
-- >>> runIdentity <$> triPairs @IO @Identity (Identity 4)
-- 144
-- >>> withJanusC defaultCBuildConfig (triPairs @JanusCMCSE @JanusCCSE) (\f -> f 4)
-- 144
--
-- >>> :{
-- let concatDemo :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     concatDemo n =
--       runDrain (drainFold 0 (\acc x -> acc * 10 + x))
--         (filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS 1 n) <|> pure 9)
-- :}
--
-- >>> withJanusC defaultCBuildConfig (concatDemo @JanusCMCSE @JanusCCSE) (\f -> f 6)
-- 249
--
-- === Lockstep Zip, Welford Variance, & Bracketed Early Short-Circuit
--
-- >>> :{
-- let zipDot :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     zipDot n =
--       let s1 = filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS 0 (2 * n))
--           s2 = rangeS 1 (n + 1)
--        in runDrain drainSum (SA.zipWith (*) s1 s2)
-- :}
--
-- >>> withJanusC defaultCBuildConfig (zipDot @JanusCMCSE @JanusCCSE) (\f -> f 4)
-- 40
--
-- >>> :{
-- let bracketEarlyStop :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     bracketEarlyStop n = do
--       closed <- newRef 0
--       let s = bracketS (pure ()) (\() -> modifyRef closed (+ 100)) (\() -> rangeS 0 n)
--       (found, val) <- runDrain (drainFind 0 (`ge` 3)) s
--       c <- readRef closed
--       pure (c + val + ifThenElse found 1 0)
-- :}
--
-- >>> withJanusC defaultCBuildConfig (bracketEarlyStop @JanusCMCSE @JanusCCSE) (\f -> f 10)
-- 104
--
-- For streaming RFC 4180 CSV output directly to a @FILE*@ handle without
-- intermediate Haskell strings, see "Janus.Control.CSV" ('drainCSVHandle').

-- $pipe
-- @'Pipe' m a b@ is a composable stream transducer with 'Category' (@>>>@),
-- 'Arrow', 'ArrowPlus' (@\<+\>@ fallback on 'Skip'), 'Profunctor', 'Choice',
-- and lifted 'Num' instances.
--
-- Key distinctions:
--
-- * 'branchPipe' dispatches on a runtime @e Bool@ /without/ advancing the
--   unselected branch's internal state (e.g., 'delayP').
-- * 'productPipe' runs two pipes in lockstep on the same input (via @Step@'s
--   'Applicative'), whereas 'Control.Arrow.&&&' short-circuits the second
--   branch on 'Skip'.
-- * 'hyloPipe' fuses a 'Stream', a 'Pipe' chain, and a 'Fold' into a single
--   @whileM@ loop.
--
-- >>> :{
-- let pipeDemo :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     pipeDemo n =
--       let evens   = filterP (\x -> (x `remainder` 2) `eq` 0)
--           window  = dropP 1 >>> takeP 3
--           doubled = pipeM (\x -> pure (x * 2))
--        in hyloPipe (evens >>> window >>> doubled) sumF (rangeS 0 n)
-- :}
--
-- >>> runIdentity <$> pipeDemo @IO @Identity (Identity 20)
-- 24
-- >>> withJanusC defaultCBuildConfig (pipeDemo @JanusCMCSE @JanusCCSE) (\f -> f 20)
-- 24
-- >>> src <- showJanusC "pipe_demo" (pipeDemo @JanusCMCSE @JanusCCSE)
-- >>> "while (" `isInfixOf` src
-- True
--
-- Stateful branching with 'branchPipe' (each arm keeps its own 'delayP' state
-- and only advances when selected):
--
-- >>> :{
-- let branchDemo :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     branchDemo n =
--       let p = branchPipe (\x -> (x `remainder` 2) `eq` 0) (delayP 10) (delayP 100)
--        in hyloPipe p sumF (rangeS 1 (n + 1))
-- :}
--
-- >>> runIdentity <$> branchDemo @IO @Identity (Identity 4)
-- 113
-- >>> withJanusC defaultCBuildConfig (branchDemo @JanusCMCSE @JanusCCSE) (\f -> f 4)
-- 113

-- $mealy
-- "Janus.Control.Mealy" compiles finite-state machines into flat GNU
-- computed-goto jump tables (@&&L_goto_...@, @goto *jt_[idx]@).
--
-- * Define finite state and input alphabets with @deriving Generic@ +
--   'Finite' (or @deriving Finite via FiniteEnum ...@ for 'Bounded' 'Enum').
-- * Build pure coalgebras ('Mealy', using @out '~>' nextState@), test them
--   purely with 'evalMealyPure', minimize them with 'minimizeMealy', and lift
--   them into existential CPS arrows ('MealyC') via 'liftMealyC'.
-- * Composing 'MealyC' arrows (@>>>@, @&&&@, @+++@) multiplies their finite
--   state spaces statically at staging time ('mealyStateCount') and flattens
--   the whole pipeline into one jump table!
-- * Choose 'TransitionThreaded' (2D direct-threaded dispatch with __zero__
--   @switch@ statements) or 'StateThreaded' (1D state labels + @switch@), or
--   let 'AutoStrategy' pick automatically.
--
-- >>> :{
-- data Bit = B0 | B1
--   deriving stock (Eq, Ord, Show, Enum, Bounded)
--   deriving (Finite) via FiniteEnum Bit
-- :}
--
-- >>> :{
-- data Parity = Even | Odd
--   deriving stock (Eq, Ord, Show, Enum, Bounded)
--   deriving (Finite) via FiniteEnum Parity
-- :}
--
-- >>> :{
-- let parityMealy :: Mealy Bit Int64 Parity
--     parityMealy = mealy $ \case
--       Even -> \case { B0 -> 0 ~> Even; B1 -> 1 ~> Odd }
--       Odd  -> \case { B0 -> 1 ~> Odd;  B1 -> 0 ~> Even }
-- :}
--
-- Test purely in Haskell with 'evalMealyPure':
--
-- >>> evalMealyPure parityMealy Even [B1, B0, B1, B1]
-- (Odd,[1,1,0,1])
--
-- Fuse with a 'Stream' and 'Fold' via 'hyloMealy' and inspect the generated C
-- computed-goto jump table (zero @switch@ statements under
-- 'TransitionThreaded'):
--
-- >>> :{
-- let runParity :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     runParity n = do
--       let inpStream = fmap (\i -> unsafeTag (i `remainder` 2)) (rangeS 0 n)
--           machine   = fmap fromIntegral (liftMealyC parityMealy)
--       (_finalSt, total) <- hyloMealy machine 0 inpStream sumF
--       pure total
-- :}
--
-- >>> runIdentity <$> runParity @IO @Identity (Identity 6)
-- 3
-- >>> withJanusC defaultCBuildConfig (runParity @JanusCMCSE @JanusCCSE) (\f -> f 6)
-- 3
-- >>> cSrc <- showJanusC "parity_fsm" (runParity @JanusCMCSE @JanusCCSE)
-- >>> ("&&L_goto_" `isInfixOf` cSrc, "goto *" `isInfixOf` cSrc, "switch" `isInfixOf` cSrc)
-- (True,True,False)
--
-- === State Composition, Minimization, & Embedding in @Pipe@
--
-- >>> let mC = liftMealyC parityMealy :: MealyC IO Identity Bit Int64
-- >>> mealyStateCount (mC &&& mC)
-- 4
--
-- Any 'MealyC' can also be embedded directly inside a 'Pipe' chain via
-- 'decodePipe' and 'mealyToPipe' (or 'mealyToPipeRef' to inspect the final
-- state):
--
-- >>> :{
-- let pipeWithMealy :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     pipeWithMealy n =
--       let p = takeP 6 >>> decodePipe (\x -> unsafeTag (x `remainder` 2)) >>> mealyToPipe 0 (fmap fromIntegral (liftMealyC parityMealy))
--        in hyloPipe p sumF (rangeS 0 n)
-- :}
--
-- >>> withJanusC defaultCBuildConfig (pipeWithMealy @JanusCMCSE @JanusCCSE) (\f -> f 10)
-- 3
--
-- For zero-overhead lexers or protocol parsers whose states carry payload
-- fields, define a single HKD datatype @data S f = ... deriving Generic@ (so
-- @S Proxy@ is 'Finite' and @S e@ has 'Janus.Command.Goto.HasTag') and drive
-- it over a raw pointer with 'runMachineBuffer'.

-- $conversions
-- Quick reference for connecting the five control-flow abstractions:
--
-- @
-- Bridge                                       | Function
-- ---------------------------------------------+-----------------------------------
-- Unfold + Fold           -> m b               | hyloUnfoldFold
-- Pipe + Stream           -> Stream            | runPipe
-- Drain + Stream          -> m r               | runDrain / getDrain
-- Pipe + Drain            -> Drain             | premapPipeD
-- Fold                    -> Drain             | foldToDrain
-- Pipe + Fold + Stream    -> m c               | hyloPipe
-- Mealy (pure/monadic)    -> MealyC            | liftMealyC / liftMealyMC
-- MealyC                  -> Pipe              | mealyToPipe / mealyToPipeRef
-- Stream + MealyC + Fold  -> m (e Int64, r)    | hyloMealy
-- Ptr buf + MealyC + Fold -> m (e Int64, r)    | hyloMealyBuffer
-- @
--
-- Next: "Janus.Tutorial.SIMD" covers explicit portable SIMD, SLEEF vector
-- math, and ISPC-style SPMD-on-SIMD.
