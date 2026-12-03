{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Janus.Control.Pipe where

import Control.Applicative
import Control.Arrow
import Control.Category
import Control.Monad
import Control.Monad.Codensity
import Control.Monad.Cont
import Control.Monad.Reader
import Data.Functor.Alt (Alt (..))
import Data.Functor.Apply (Apply (..))
import Data.Functor.Compose (Compose (..))
import Data.Int
import Data.Profunctor
import Data.Profunctor.Traversing (Traversing (..))
import qualified Data.Semigroupoid as SG
import Data.Semilattice.Join (Join (..))
import Data.Semilattice.Lower (Lower (..))
import Data.Semilattice.Meet (Meet (..))
import Data.Semilattice.Upper (Upper (..))
import GHC.Float
import Janus.Command.Case (CmdCase (..))
import Janus.Command.Cond
import Janus.Command.Format
import Janus.Command.Ref
import Janus.Command.While (CmdWhile, whileM)
import Janus.Control.Drain (Drain (..))
import Janus.Control.Fold (Fold (..))
import Janus.Control.Mealy
  ( Finite (..),
    MealyC (..),
    StepF (..),
    Tag (..),
    finiteValues,
    tagLit,
  )
import Janus.Control.Step
import Janus.Control.Stream
import Janus.Expression.Bool
import Janus.Expression.Math (FMA (..), Hypot (..))
import Janus.Expression.Ord
import Janus.Typed
import Prelude hiding (id, (.))

newtype Pipe m a b = Pipe {getPipe :: Codensity m (Kleisli (ContT () m) (Step a) (Step b))}
  deriving (Functor)

type Sink m a = Pipe m a ()

instance Apply (Pipe m a) where
  (<.>) = (<*>)
  {-# INLINE (<.>) #-}

instance Applicative (Pipe m a) where
  pure a = Pipe $ pure $ Kleisli $ \case
    Yield _ -> pure (Yield a)
    Skip -> pure Skip
    Stop -> pure Stop
  Pipe f <*> Pipe x = Pipe $ do
    f' <- f
    x' <- x
    pure $ Kleisli $ \case
      Yield a -> (<*>) <$> runKleisli f' (Yield a) <*> runKleisli x' (Yield a)
      Skip -> pure Skip
      Stop -> pure Stop

-- | Left-biased fallback on 'Skip': runs the left pipe on @Yield a@, falling
-- back to the right pipe only if the left pipe emits 'Skip'.  'Stop' propagates
-- immediately.  Compiles directly to an @if / else if / else@ chain in C with
-- zero extra temporary variables.
instance Alt (Pipe m a) where
  Pipe f <!> Pipe g = Pipe $ do
    Kleisli kf <- f
    Kleisli kg <- g
    pure $ Kleisli $ \case
      Yield a -> do
        sb <- kf (Yield a)
        case sb of
          Yield b -> pure (Yield b)
          Skip -> kg (Yield a)
          Stop -> pure Stop
      Skip -> pure Skip
      Stop -> pure Stop
  {-# INLINE (<!>) #-}

instance Alternative (Pipe m a) where
  empty = zeroArrow
  {-# INLINE empty #-}
  (<|>) = (<!>)
  {-# INLINE (<|>) #-}

instance SG.Semigroupoid (Pipe m) where
  o = (.)
  {-# INLINE o #-}

instance Category (Pipe m) where
  id = Pipe $ pure id
  Pipe f . Pipe g = Pipe $ (.) <$> f <*> g

instance Profunctor (Pipe m) where
  dimap f g (Pipe p) = Pipe $ fmap (dimap (fmap f) (fmap g)) p

instance Strong (Pipe m) where
  first' (Pipe f) = Pipe $ do
    f' <- f
    pure $ Kleisli $ \case
      Yield (b, d) -> fmap (,d) <$> runKleisli f' (Yield b)
      Skip -> pure Skip
      Stop -> pure Stop
  second' (Pipe f) = Pipe $ do
    f' <- f
    pure $ Kleisli $ \case
      Yield (d, b) -> fmap (d,) <$> runKleisli f' (Yield b)
      Skip -> pure Skip
      Stop -> pure Stop

instance Arrow (Pipe m) where
  arr f = Pipe $ pure (arr (fmap f))
  first = first'
  second = second'

instance ArrowZero (Pipe m) where
  zeroArrow = Pipe $ pure $ Kleisli $ \case
    Yield _ -> pure Skip
    Skip -> pure Skip
    Stop -> pure Stop
  {-# INLINE zeroArrow #-}

instance ArrowPlus (Pipe m) where
  (<+>) = (<!>)
  {-# INLINE (<+>) #-}

instance Choice (Pipe m) where
  left' = left
  right' = right

instance ArrowChoice (Pipe m) where
  Pipe f +++ Pipe g = Pipe $ do
    f' <- f
    g' <- g
    pure $ Kleisli $ \case
      Yield ebb' -> case ebb' of
        Left b -> fmap Left <$> runKleisli f' (Yield b)
        Right b' -> fmap Right <$> runKleisli g' (Yield b')
      Skip -> pure Skip
      Stop -> pure Stop

instance Traversing (Pipe m) where
  wander f (Pipe p) = Pipe $ do
    Kleisli k <- p
    pure $ Kleisli $ \case
      Yield s -> getCompose $ f (Compose . k . Yield) s
      Skip -> pure Skip
      Stop -> pure Stop
  {-# INLINE wander #-}

instance (Semigroup b) => Semigroup (Pipe m a b) where
  (<>) = liftA2 (<>)

instance (Monoid b) => Monoid (Pipe m a b) where
  mempty = pure mempty

instance (Bounded b) => Bounded (Pipe m a b) where
  minBound = pure minBound
  maxBound = pure maxBound

instance (Join b) => Join (Pipe m a b) where
  (\/) = liftA2 (\/)
  {-# INLINE (\/) #-}

instance (Meet b) => Meet (Pipe m a b) where
  (/\) = liftA2 (/\)
  {-# INLINE (/\) #-}

instance (Lower b) => Lower (Pipe m a b) where
  lowerBound = pure lowerBound

instance (Upper b) => Upper (Pipe m a b) where
  upperBound = pure upperBound

instance (Num b) => Num (Pipe m a b) where
  fromInteger = pure . fromInteger
  (+) = liftA2 (+)
  (-) = liftA2 (-)
  (*) = liftA2 (*)
  negate = fmap negate
  abs = fmap abs
  signum = fmap signum

instance (Fractional b) => Fractional (Pipe m a b) where
  fromRational = pure . fromRational
  (/) = liftA2 (/)
  recip = fmap recip

instance (Floating b) => Floating (Pipe m a b) where
  pi = pure pi
  exp = fmap exp
  log = fmap log
  sqrt = fmap sqrt
  (**) = liftA2 (**)
  logBase = liftA2 logBase
  sin = fmap sin
  cos = fmap cos
  tan = fmap tan
  asin = fmap asin
  acos = fmap acos
  atan = fmap atan
  sinh = fmap sinh
  cosh = fmap cosh
  tanh = fmap tanh
  asinh = fmap asinh
  acosh = fmap acosh
  atanh = fmap atanh
  log1p = fmap log1p
  expm1 = fmap expm1
  log1pexp = fmap log1pexp
  log1mexp = fmap log1mexp

instance (FMA b) => FMA (Pipe m a b) where
  fma = liftA3 fma
  {-# INLINE fma #-}

instance (Hypot b) => Hypot (Pipe m a b) where
  hypot = liftA2 hypot
  {-# INLINE hypot #-}

filterP :: (CmdCond m e) => (a -> e Bool) -> Pipe m a a
filterP f = Pipe $ pure $ Kleisli $ \case
  Yield a -> ContT $ \k -> ifThenElseM_ (f a) (k (Yield a)) (k Skip)
  Skip -> pure Skip
  Stop -> pure Stop

takeP :: (CmdCond m e, CmdRef m e, ExpOrd e Int64, Num (e Int64), JanusTyped e Int64) => e Int64 -> Pipe m a a
takeP n = Pipe $ do
  r <- lift $ newRef 0
  pure $ Kleisli $ \case
    Yield a -> ContT $ \k -> do
      r' <- readRef r
      ifThenElseM_ (r' `lt` n) (writeRef r (r' + 1) >> k (Yield a)) (k Stop)
    Skip -> pure Skip
    Stop -> pure Stop

dropP :: (CmdCond m e, CmdRef m e, ExpOrd e Int64, Num (e Int64), JanusTyped e Int64) => e Int64 -> Pipe m a a
dropP n = Pipe $ do
  r <- lift (newRef 0)
  pure $ Kleisli $ \case
    Yield a -> ContT $ \k -> do
      r' <- readRef r
      ifThenElseM_ (r' `lt` n) (writeRef r (r'+1) >> k Skip) (k (Yield a))
    Skip -> pure Skip
    Stop -> pure Stop

delayP :: (CmdRef m e, JanusTyped e a) => e a -> Pipe m (e a) (e a)
delayP x0 = Pipe $ do
  r <- lift $ newRef x0
  pure $ Kleisli $ \case
    Yield a -> ContT $ \k -> do
      a' <- readRef r
      writeRef r a
      k (Yield a')
    x -> pure x

delayP' :: (CmdCond m e, CmdRef m e, JanusTyped e a, JanusTyped e Bool) => Pipe m (e a) (e a)
delayP' = Pipe $ do
  r <- lift newRef'
  firstIter <- lift (newRef true)
  pure $ Kleisli $ \case
    Yield a -> ContT $ \k -> do
      fi <- readRef firstIter
      ifThenElseM_ fi (writeRef firstIter false >> writeRef r a >> k Skip) $ do
        a' <- readRef r
        writeRef r a
        k (Yield a')
    x -> pure x

-- for debugging purposes only
traceShowP :: (CmdPutString m e, Monad m, Show a) => Pipe m a a
traceShowP = Pipe $ pure $ Kleisli $ \case
  Yield a -> ContT $ \k -> withString (show a <> "\n") putString >> k (Yield a)
  Skip -> pure Skip
  Stop -> pure Stop

traceFormatP :: (Monad m, CmdFormat m e a) => Pipe m (e a) (e a)
traceFormatP = Pipe $ pure $ Kleisli $ \case
  Yield a -> ContT $ \k -> format a >> k (Yield a)
  Skip -> pure Skip
  Stop -> pure Stop

formatP :: (Monad m, CmdFormat m e a) => Sink m (e a)
formatP = Pipe $ pure $ Kleisli $ \case
  Yield a -> ContT $ \k -> format a >> k (Yield ())
  Skip -> pure Skip
  Stop -> pure Stop

pipe' :: (Monad m) => m c -> (c -> m d) -> (Step a -> c -> m (Step b)) -> Pipe m a b
pipe' acq rel step = Pipe $ do
  c <- lift acq
  r <- shift $ \iter -> do
    lift $ iter $ Kleisli $ lift . flip step c
  _ <- lift (rel c)
  pure r

pipe :: (Monad m) => (Step a -> m (Step b)) -> Pipe m a b
pipe step = pipe' (pure ()) (const (pure ())) (const . step)

pipeM :: (Monad m) => (a -> m b) -> Pipe m a b
pipeM k = Pipe $ pure $ Kleisli $ \case
  Yield a -> lift $ Yield <$> k a
  Skip -> pure Skip
  Stop -> pure Stop

joinP :: Monad m => Pipe m (m a) a
joinP = Pipe $ pure $ Kleisli $ \case
  Yield ma -> ContT $ \k -> ma >>= k . Yield
  Skip -> pure Skip
  Stop -> pure Stop

runPipe :: (Monad m) => Pipe m a b -> Stream m a -> Stream m b
runPipe (Pipe p) (Stream s) = Stream $ do
  s' <- s
  p' <- p
  pure $ s' >>= runKleisli p'

--------------------------------------------------------------------------------
-- CPS Branching & Decoding
--------------------------------------------------------------------------------

-- | CPS conditional branching inside @'ContT' () m@ (pipe counterpart of
-- 'Janus.Command.Goto.ifThenElseC').
ifThenElseP :: (CmdCond m e) => e Bool -> ContT () m b -> ContT () m b -> ContT () m b
ifThenElseP cond t f = ContT $ \k ->
  ifThenElseM_ cond (runContT t k) (runContT f k)
{-# INLINE ifThenElseP #-}

-- | CPS multi-way integer switch inside @'ContT' () m@ (pipe counterpart of
-- 'Janus.Command.Goto.switchCaseC').
switchCaseP ::
  (CmdCase m e) =>
  e Int64 ->
  [(Int, ContT () m b)] ->
  ContT () m b ->
  ContT () m b
switchCaseP tag cases def = ContT $ \k ->
  switchCase_ tag (fmap (\(i, c) -> (i, runContT c k)) cases) (runContT def k)
{-# INLINE switchCaseP #-}

-- | Stateless CPS-branching pipe over yielded elements (parallel to
-- 'Janus.Control.Mealy.arrC').
pipeC :: (a -> ContT () m (Step b)) -> Pipe m a b
pipeC f = Pipe $ pure $ Kleisli $ \case
  Yield a -> f a
  Skip -> pure Skip
  Stop -> pure Stop
{-# INLINE pipeC #-}

-- | Decode a runtime value into a static 'Finite' alphabet via 'switchCaseP',
-- emitting 'Stop' if the tag is out of range.  Composes directly with
-- 'mealyToPipe' (e.g. @decodePipe toSym >>> mealyToPipe initSt fsm@).
decodePipe ::
  forall m e raw i.
  (CmdCase m e, Finite i) =>
  (raw -> Tag e i) ->
  Pipe m raw i
decodePipe toSym = pipeC $ \raw ->
  switchCaseP
    (getTag (toSym raw))
    [(toFinite sym, pure (Yield sym)) | sym <- finiteValues @i]
    (pure Stop)
{-# INLINE decodePipe #-}

--------------------------------------------------------------------------------
-- Observation & Transition-Style Effect Hooks
--------------------------------------------------------------------------------

-- | Attach a monadic side effect observing each @(input, output)@ pair
-- yielded by a pipe without altering its outputs (parallel to
-- 'Janus.Control.Mealy.tapMealyC').
tapPipe :: (Monad m) => (a -> b -> m ()) -> Pipe m a b -> Pipe m a b
tapPipe eff (Pipe p) = Pipe $ do
  Kleisli k <- p
  pure $ Kleisli $ \case
    Yield a -> do
      sb <- k (Yield a)
      case sb of
        Yield b -> lift (eff a b) >> pure (Yield b)
        Skip -> pure Skip
        Stop -> pure Stop
    Skip -> pure Skip
    Stop -> pure Stop
{-# INLINE tapPipe #-}

-- | Observe every yielded output with a monadic side effect.
onYieldP :: (Monad m) => (b -> m ()) -> Pipe m a b -> Pipe m a b
onYieldP eff = tapPipe (\_ b -> eff b)
{-# INLINE onYieldP #-}

-- | Observe every produced 'Step' (@Yield@, @Skip@, or @Stop@).
onStepP :: (Monad m) => (Step b -> m ()) -> Pipe m a b -> Pipe m a b
onStepP eff (Pipe p) = Pipe $ do
  Kleisli k <- p
  pure $ Kleisli $ \sa -> do
    sb <- k sa
    lift (eff sb)
    pure sb
{-# INLINE onStepP #-}

-- | Execute a monadic side effect when the pipe emits 'Stop'.
onStopP :: (Monad m) => m () -> Pipe m a b -> Pipe m a b
onStopP eff = onStepP $ \case
  Stop -> eff
  _ -> pure ()
{-# INLINE onStopP #-}

--------------------------------------------------------------------------------
-- Categorical Products, Coproducts, Pullbacks, & Equalizers
--------------------------------------------------------------------------------

-- | Lockstep synchronization product on a shared input: steps both pipes on
-- every 'Yield' and combines their 'Step's via 'Step'\'s 'Applicative'
-- (unlike 'Control.Arrow.&&&', which short-circuits the right pipe if the left
-- pipe emits 'Skip').
productPipe :: Pipe m a b -> Pipe m a c -> Pipe m a (b, c)
productPipe = liftA2 (,)
{-# INLINE productPipe #-}

-- | Alias for 'productPipe' (parallel to 'Janus.Control.Mealy.fanoutMealy').
fanoutPipe :: Pipe m a b -> Pipe m a c -> Pipe m a (b, c)
fanoutPipe = productPipe
{-# INLINE fanoutPipe #-}

-- | Lockstep parallel product on paired inputs: steps both pipes on every
-- @Yield (a, c)@ and combines via 'Step'\'s 'Applicative' (unlike
-- 'Control.Arrow.***', which follows @first f >>> second g@ and short-circuits
-- @g@ when @f@ emits 'Skip').
parallelPipe :: Pipe m a b -> Pipe m c d -> Pipe m (a, c) (b, d)
parallelPipe (Pipe p1) (Pipe p2) = Pipe $ do
  Kleisli k1 <- p1
  Kleisli k2 <- p2
  pure $ Kleisli $ \case
    Yield (a, c) -> liftA2 (,) <$> k1 (Yield a) <*> k2 (Yield c)
    Skip -> pure Skip
    Stop -> pure Stop
{-# INLINE parallelPipe #-}

-- | Static coproduct eliminator on @Either a b@ (alias for 'Control.Arrow.|||').
coproductPipe :: Pipe m a c -> Pipe m b c -> Pipe m (Either a b) c
coproductPipe = (|||)
{-# INLINE coproductPipe #-}

-- | Runtime-predicated coproduct: routes each @Yield a@ to @pTrue@ or @pFalse@
-- via 'ifThenElseM_', stepping only the selected branch.
branchPipe ::
  (CmdCond m e) =>
  (a -> e Bool) ->
  Pipe m a b ->
  Pipe m a b ->
  Pipe m a b
branchPipe predA (Pipe pt) (Pipe pf) = Pipe $ do
  Kleisli kt <- pt
  Kleisli kf <- pf
  pure $ Kleisli $ \case
    Yield a ->
      ifThenElseP (predA a) (kt (Yield a)) (kf (Yield a))
    Skip -> pure Skip
    Stop -> pure Stop
{-# INLINE branchPipe #-}

-- | N-way runtime coproduct indexed by a 'Finite' tag: initializes every arm
-- once in 'Codensity' and dispatches each @Yield a@ via 'switchCaseP',
-- stepping only the selected arm (out-of-range tags emit 'Skip').
switchPipe ::
  forall m e s a b.
  (CmdCase m e, Finite s) =>
  (a -> Tag e s) ->
  (s -> Pipe m a b) ->
  Pipe m a b
switchPipe classify branch = Pipe $ do
  arms <- traverse (\s -> (toFinite s,) <$> getPipe (branch s)) (finiteValues @s)
  pure $ Kleisli $ \case
    Yield a ->
      switchCaseP
        (getTag (classify a))
        [(idx, runKleisli arm (Yield a)) | (idx, arm) <- arms]
        (pure Skip)
    Skip -> pure Skip
    Stop -> pure Stop
{-# INLINE switchPipe #-}

-- | Dynamic categorical equalizer: steps both pipes on each @Yield a@ and
-- yields @b1@ only when @eqB b1 b2@ holds, emitting 'Skip' otherwise.
equalizerPipe ::
  (CmdCond m e) =>
  (b -> b -> e Bool) ->
  Pipe m a b ->
  Pipe m a b ->
  Pipe m a b
equalizerPipe eqB p1 p2 =
  productPipe p1 p2
    >>> pipeC (\(b1, b2) -> ifThenElseP (eqB b1 b2) (pure (Yield b1)) (pure Skip))
{-# INLINE equalizerPipe #-}

-- | Dynamic categorical pullback (agreed output): steps @p1@ on @a@ and @p2@
-- on @b@, yielding the synchronized output @c@ only when @eqC c1 c2@ holds,
-- emitting 'Skip' otherwise.
pullbackPipe ::
  (CmdCond m e) =>
  (c -> c -> e Bool) ->
  Pipe m a c ->
  Pipe m b c ->
  Pipe m (a, b) c
pullbackPipe eqC p1 p2 =
  parallelPipe p1 p2
    >>> pipeC (\(c1, c2) -> ifThenElseP (eqC c1 c2) (pure (Yield c1)) (pure Skip))
{-# INLINE pullbackPipe #-}

-- | Dynamic categorical fiber product @A ×_C B@: steps @p1@ on @a@ and @p2@ on
-- @b@, yielding the input pair @(a, b)@ only when their outputs agree under
-- @eqC@, emitting 'Skip' otherwise.
fiberProductPipe ::
  (CmdCond m e) =>
  (c -> c -> e Bool) ->
  Pipe m a c ->
  Pipe m b c ->
  Pipe m (a, b) (a, b)
fiberProductPipe eqC (Pipe p1) (Pipe p2) = Pipe $ do
  Kleisli k1 <- p1
  Kleisli k2 <- p2
  pure $ Kleisli $ \case
    Yield pair@(a, b) -> do
      sc <- liftA2 (,) <$> k1 (Yield a) <*> k2 (Yield b)
      case sc of
        Yield (c1, c2) -> ifThenElseP (eqC c1 c2) (pure (Yield pair)) (pure Skip)
        Skip -> pure Skip
        Stop -> pure Stop
    Skip -> pure Skip
    Stop -> pure Stop
{-# INLINE fiberProductPipe #-}

--------------------------------------------------------------------------------
-- `Drain`, `Fold`, & `MealyC` Bridges
--------------------------------------------------------------------------------

-- | Contravariant action of 'Pipe' on 'Drain': fuses a pipe directly onto the
-- front of a drain.
premapPipeD :: (Monad m) => Pipe m a b -> Drain m b r -> Drain m a r
premapPipeD p (Drain d) = Drain (d . runPipe p)
{-# INLINE premapPipeD #-}

-- | Convert a Janus 'Fold' into a 'Stream'-consuming 'Drain' (preserving
-- 'Codensity' setup\/teardown brackets on the stream).
foldToDrain ::
  (Monad m, CmdRef m e, CmdWhile m e, ExpBool e, JanusTyped e Bool) =>
  Fold m a b ->
  Drain m a b
foldToDrain (Fold finit fread fstep fwrite fextract) = Drain $ \(Stream s) -> do
  r <- finit
  runCodensity s $ \body ->
    whileM true $ \c ->
      runContT body $ \case
        Yield a -> do
          st <- fread r
          st' <- fstep st a
          fwrite r st'
        Skip -> pure ()
        Stop -> writeRef c false
  fextract r
{-# INLINE foldToDrain #-}

-- | Fuse a 'Stream', a 'Pipe', and a 'Fold' in a single pass (parallel to
-- 'Janus.Control.Mealy.hyloMealy').
hyloPipe ::
  (Monad m, CmdRef m e, CmdWhile m e, ExpBool e, JanusTyped e Bool) =>
  Pipe m a b ->
  Fold m b c ->
  Stream m a ->
  m c
hyloPipe p fld = getDrain (premapPipeD p (foldToDrain fld))
{-# INLINE hyloPipe #-}

-- | Embed a finite-state 'MealyC' automaton inside a 'Pipe' using a
-- caller-supplied state 'Ref' (allowing the caller to inspect the final state
-- tag after the stream finishes).  Transitions dispatch via 'switchCase_'.
mealyToPipeRef ::
  forall m e i o.
  (Monad m, CmdRef m e, CmdCase m e, JanusTyped e Int64, Num (e Int64)) =>
  Ref m e Int64 ->
  MealyC m e i o ->
  Pipe m i o
mealyToPipeRef stRef (MealyC (step :: forall a. s -> i -> ContT (Tag e a) m (StepF o s))) =
  Pipe $
    pure $
      Kleisli $ \case
        Yield inp -> ContT $ \k -> do
          cur <- readRef stRef
          switchCase_
            cur
            [ ( toFinite s,
                do
                  nextTag <- runContT (step @s s inp) $ \(StepF out s') -> do
                    k (Yield out)
                    pure (tagLit s')
                  writeRef stRef (getTag nextTag)
              )
            | s <- finiteValues @s
            ]
            (k Stop)
        Skip -> pure Skip
        Stop -> pure Stop
{-# INLINE mealyToPipeRef #-}

-- | Embed a finite-state 'MealyC' automaton inside a 'Pipe', allocating its
-- state 'Ref' automatically inside 'Codensity' with initial state tag
-- @initState@.
mealyToPipe ::
  forall m e i o.
  (Monad m, CmdRef m e, CmdCase m e, JanusTyped e Int64, Num (e Int64)) =>
  e Int64 ->
  MealyC m e i o ->
  Pipe m i o
mealyToPipe initState machine = Pipe $ do
  stRef <- lift (newRef initState)
  getPipe (mealyToPipeRef stRef machine)
{-# INLINE mealyToPipe #-}
