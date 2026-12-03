{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Recursion-schemes-inspired specification and computed-goto compiler for
-- fixed-alphabet, unpointed Mealy machines with Janus transition effects,
-- built on @'ContT' ('Tag' e a) m b@ and generic 'HasTag' extraction.
--
-- = Design
--
-- * __Concrete coalgebras ('MealyM' / 'Mealy')__: A fixed-alphabet, unpointed
--   Mealy machine with explicit state space @s@ is a coalgebra
--   @s -> 'MealyF' f i o s@ (i.e. @s -> i -> f ('StepF' o s)@), supporting
--   exact Moore minimization ('minimizeMealy'), behavioral synchronization
--   products ('productMealy'), and state-aware transition hooks
--   ('onTransition', 'onEnter', 'onLeave').
-- * __Existential Arrow ('MealyC')__: @'MealyC' m e i o@ packs a 'Finite'
--   state space existentially with a rank-2 polymorphic transition function
--   @forall a. s -> i -> 'ContT' ('Tag' e a) m ('StepF' o s)@, making
--   @'MealyC' m e@ an 'Arrow', 'ArrowChoice', 'Category', 'Semigroupoid',
--   'Profunctor', 'Strong', 'Choice', 'Traversing', 'Functor', 'Apply',
--   'Applicative', 'Semigroup', 'Monoid', 'Bounded', 'Num', 'Fractional',
--   'Floating', 'FMA', 'Hypot', and bounded semilattice ('Join', 'Meet',
--   'Lower', 'Upper').
-- * __Single-datatype HKD state machines__: With 'GFinite' + @'Finite' ('Proxy' a)@
--   and 'HasTag', one HKD datatype @data S f = ... deriving Generic@ serves
--   both as the finite state skeleton (@S Proxy@) and as the payload-carrying
--   transition result (@S e@, @Maybe (S e)@, or @'GotoResult' h (S e)@).
module Janus.Control.Mealy
  ( -- * Finite Discrete Sets, Runtime Tags, & Generic Tag Extraction
    Finite (..),
    GFinite (..),
    finiteValues,
    Fin (..),
    FiniteEnum (..),
    Tag (..),
    tagLit,
    unsafeTag,
    haltTag,
    GotoResult (..),
    HasTag (..),
    GHasTag (..),
    toTag,
    toTagAs,

    -- * CPS Dispatch & Branching (@ContT (Tag e a) m b@)
    computedGotoCont,
    computedGotoAuto,
    computedGotoTag,
    ifThenElseC,
    switchCaseC,
    retagCont,
    gotoNow,
    pullStreamC,

    -- * Base Functors, Concrete Coalgebras, & Existential Arrow
    StepF (..),
    (~>),
    MealyF (..),
    MealyM (..),
    Mealy,
    MealyC (..),

    -- * Coalgebra & Arrow Construction
    mealy,
    mealyM,
    mealyC,
    liftMealy,
    liftMealyC,
    liftMealyMC,
    hoistMealy,
    stateless,
    statelessM,
    arrM,
    arrC,
    tapMealyC,
    coproductMealyC,
    mealyStateCount,
    stageMealy,

    -- * Concrete-State Transition Effects & Functorial Mapping
    onTransition,
    onEnter,
    onLeave,
    dimapMealy,
    lmapMealy,
    rmapMealy,
    mapOutputM,

    -- * Concrete-State Categorical & Bicategorical Combinators
    composeMealy,
    parallelMealy,
    fanoutMealy,
    coproductMealy,
    isoState,
    minimizeMealy,
    productMealy,

    -- * Compilation Configuration
    DispatchStrategy (..),
    CompileConfig (..),
    defaultCompileConfig,

    -- * Unified Auto-Tagged Machine Runners (@ContT (Tag e s) m b@)
    runMachineStream,
    runMachineBuffer,

    -- * Existential 'MealyC' Arrow Runners & Fold Hylomorphisms
    runMealyStream,
    runMealyStreamWith,
    runMealyBuffer,
    runMealyBufferWith,
    runMealyStreamCont,
    runMealyBufferCont,
    withFold,
    hyloMealy,
    hyloMealyBuffer,

    -- * Pure Reference Evaluator
    evalMealyPure,
  )
where

import Control.Applicative (liftA3)
import Control.Arrow (Arrow (..), ArrowChoice (..))
import Control.Category (Category (..))
import Control.Monad.Codensity (runCodensity)
import Control.Monad.Cont (ContT (..))
import Control.Monad.State.Strict (StateT (..))
import Control.Monad.Trans.Class (lift)
import Data.Bifunctor (Bifunctor (bimap))
import qualified Data.Bifunctor as Bi
import Data.Functor.Apply (Apply (..))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64, Int8)
import qualified Data.Kind as K
import Data.List (elemIndex)
import Data.Profunctor (Choice (..), Profunctor (..), Strong (..))
import Data.Profunctor.Traversing (Traversing (..))
import Data.Proxy (Proxy (..))
import qualified Data.Semigroupoid as SG
import Data.Semilattice.Join (Join (..))
import Data.Semilattice.Lower (Lower (..))
import Data.Semilattice.Meet (Meet (..))
import Data.Semilattice.Upper (Upper (..))
import qualified Data.Vector as V
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable)
import GHC.Float (expm1, log1mexp, log1p, log1pexp)
import GHC.Generics (Generic (..), K1 (..), M1 (..), U1 (..), V1, (:*:) (..), (:+:) (..))
import GHC.TypeNats (KnownNat, Nat, SomeNat (..), natVal, someNatVal)
import Janus.Backend.C.Raw (JanusCTyped)
import Janus.Command.Case (CmdCase)
import Janus.Command.Cond (CmdCond (..), ifThenElseM)
import Janus.Command.Goto
  ( CmdComputedGoto (..),
    GHasTag (..),
    GotoResult (..),
    HasTag (..),
    Tag (..),
    computedGotoAuto,
    computedGotoCont,
    computedGotoHalt,
    gotoNow,
    haltTag,
    ifThenElseC,
    retagCont,
    switchCaseC,
    toTag,
    toTagAs,
    unsafeTag,
  )
import qualified Janus.Command.Memory as M
import Janus.Command.Ref (CmdRef (..))
import Janus.Control.Fold (Fold (..))
import qualified Janus.Control.Step as S
import Janus.Control.Stream (Stream (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Math (FMA (..), Hypot (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Typed (JanusTyped)
import Prelude hiding (id, (.))

--------------------------------------------------------------------------------
-- Finite Discrete Sets & Generic Enumeration (`Finite` / `GFinite`)
--------------------------------------------------------------------------------

-- | Generic representation class deriving 'Finite' for any finite sum/product
-- ADT — including HKD state datatypes instantiated at 'Proxy' (e.g.
-- @LexState Proxy@), whose indices match 'HasTag' 1-to-1 by construction.
class GFinite (f :: K.Type -> K.Type) where
  gFiniteCard :: Proxy f -> Int
  gToFinite :: f p -> Int
  gFromFinite :: Int -> f p

instance (GFinite f) => GFinite (M1 i c f) where
  gFiniteCard _ = gFiniteCard (Proxy @f)
  gToFinite (M1 x) = gToFinite x
  gFromFinite k = M1 (gFromFinite k)

instance GFinite V1 where
  gFiniteCard _ = 0
  gToFinite = \case {}
  gFromFinite _ = error "Janus.Control.Mealy.gFromFinite: empty type V1"

instance GFinite U1 where
  gFiniteCard _ = 1
  gToFinite U1 = 0
  gFromFinite _ = U1

instance (Finite c) => GFinite (K1 i c) where
  gFiniteCard _ = finiteCard (Proxy @c)
  gToFinite (K1 x) = toFinite x
  gFromFinite k = K1 (fromFinite k)

instance (GFinite f, GFinite g) => GFinite (f :+: g) where
  gFiniteCard _ = gFiniteCard (Proxy @f) + gFiniteCard (Proxy @g)
  gToFinite (L1 x) = gToFinite x
  gToFinite (R1 y) = gFiniteCard (Proxy @f) + gToFinite y
  gFromFinite k
    | k < cardF = L1 (gFromFinite k)
    | otherwise = R1 (gFromFinite (k - cardF))
    where
      cardF = gFiniteCard (Proxy @f)

instance (GFinite f, GFinite g) => GFinite (f :*: g) where
  gFiniteCard _ = gFiniteCard (Proxy @f) * gFiniteCard (Proxy @g)
  gToFinite (x :*: y) = gToFinite x * gFiniteCard (Proxy @g) + gToFinite y
  gFromFinite k
    | cardG == 0 = error "Janus.Control.Mealy.gFromFinite: empty product component"
    | otherwise =
        let (qf, rg) = k `quotRem` cardG
         in gFromFinite qf :*: gFromFinite rg
    where
      cardG = gFiniteCard (Proxy @g)

-- | A finite, statically enumerable discrete type with a canonical dense
-- bijection to @[0 .. 'finiteCard' (Proxy @a) - 1]@.
class Finite a where
  finiteCard :: Proxy a -> Int
  toFinite :: a -> Int
  fromFinite :: Int -> a

  default finiteCard :: (Generic a, GFinite (Rep a)) => Proxy a -> Int
  finiteCard _ = gFiniteCard (Proxy @(Rep a))

  default toFinite :: (Generic a, GFinite (Rep a)) => a -> Int
  toFinite = gToFinite . from

  default fromFinite :: (Generic a, GFinite (Rep a)) => Int -> a
  fromFinite = to . gFromFinite

-- | Enumerate all elements of a 'Finite' type in canonical index order.
finiteValues :: forall a. (Finite a) => [a]
finiteValues = [fromFinite k | k <- [0 .. finiteCard (Proxy @a) - 1]]

-- | Type-level bounded index @[0 .. n - 1]@.
newtype Fin (n :: Nat) = Fin {getFin :: Int}
  deriving stock (Eq, Ord, Show, Generic)

instance (KnownNat n) => Finite (Fin n) where
  finiteCard _ = fromIntegral (natVal (Proxy @n))
  toFinite = getFin
  fromFinite = Fin

instance (KnownNat n) => HasTag (Fin n) where
  tagCount _ = fromIntegral (natVal (Proxy @n))
  tagIndex = getFin

-- | @DerivingVia@ wrapper for @(Bounded, Enum)@ finite ADTs.
newtype FiniteEnum a = FiniteEnum {unFiniteEnum :: a}
  deriving stock (Eq, Ord, Show)
  deriving newtype (Bounded, Enum)

instance (Bounded a, Enum a) => Finite (FiniteEnum a) where
  finiteCard _ = fromEnum (maxBound :: a) - fromEnum (minBound :: a) + 1
  toFinite (FiniteEnum x) = fromEnum x - fromEnum (minBound :: a)
  fromFinite k = FiniteEnum (toEnum (fromEnum (minBound :: a) + k))

instance (Bounded a, Enum a) => HasTag (FiniteEnum a) where
  tagCount _ = fromEnum (maxBound :: a) - fromEnum (minBound :: a) + 1
  tagIndex (FiniteEnum x) = fromEnum x - fromEnum (minBound :: a)

instance Finite (Proxy a) where
  finiteCard _ = 1
  toFinite Proxy = 0
  fromFinite _ = Proxy

instance Finite () where
  finiteCard _ = 1
  toFinite () = 0
  fromFinite _ = ()

instance Finite Bool

instance Finite Word8 where
  finiteCard _ = 256
  toFinite = fromIntegral
  fromFinite = fromIntegral

instance Finite Int8 where
  finiteCard _ = 256
  toFinite x = fromIntegral x - fromIntegral (minBound :: Int8)
  fromFinite k = toEnum (fromEnum (minBound :: Int8) + k)

instance (Finite a) => Finite (Maybe a) where
  finiteCard _ = 1 + finiteCard (Proxy @a)
  toFinite Nothing = 0
  toFinite (Just a) = 1 + toFinite a
  fromFinite 0 = Nothing
  fromFinite k = Just (fromFinite (k - 1))

instance (Finite a, Finite b) => Finite (Either a b) where
  finiteCard _ = finiteCard (Proxy @a) + finiteCard (Proxy @b)
  toFinite (Left a) = toFinite a
  toFinite (Right b) = finiteCard (Proxy @a) + toFinite b
  fromFinite k
    | k < cardA = Left (fromFinite k)
    | otherwise = Right (fromFinite (k - cardA))
    where
      cardA = finiteCard (Proxy @a)

instance (Finite a, Finite b) => Finite (a, b) where
  finiteCard _ = finiteCard (Proxy @a) * finiteCard (Proxy @b)
  toFinite (a, b) = toFinite a * finiteCard (Proxy @b) + toFinite b
  fromFinite k
    | cardB == 0 = error "Janus.Control.Mealy.fromFinite: empty product component"
    | otherwise =
        let (qa, rb) = k `quotRem` cardB
         in (fromFinite qa, fromFinite rb)
    where
      cardB = finiteCard (Proxy @b)

-- | Lift a compile-time element of a 'Finite' type into a runtime Janus 'Tag'.
tagLit :: (Finite a, Num (e Int64)) => a -> Tag e a
tagLit = Tag . fromIntegral . toFinite
{-# INLINE tagLit #-}

--------------------------------------------------------------------------------
-- State-Indexed Computed Goto & Stream Bridge over `ContT (Tag e s) m`
--------------------------------------------------------------------------------

-- | Dispatch over all states of a 'Finite' state space @s@, starting at
-- runtime state @initState@, automatically extracting the next state tag from
-- any 'HasTag' result @b@ via 'toTagAs'.
computedGotoTag ::
  forall m e s b.
  (Finite s, HasTag b, CmdComputedGoto m e, Num (e Int64)) =>
  Tag e s ->
  (b -> m ()) ->
  (s -> ContT (Tag e s) m b) ->
  m ()
computedGotoTag initState onStep stateBody =
  computedGotoAuto
    initState
    onStep
    [stateBody (fromFinite k) | k <- [0 .. finiteCard (Proxy @s) - 1]]
{-# INLINE computedGotoTag #-}

-- | Bridge a Janus 'Stream' step (@ContT () m (S.Step inp)@) into
-- @'ContT' ('Tag' e a) m (S.Step inp)@.
pullStreamC ::
  (Monad m, CmdRef m e, JanusTyped e Int64, Num (e Int64)) =>
  ContT () m (S.Step inp) ->
  ContT (Tag e a) m (S.Step inp)
pullStreamC stepBody = ContT $ \k -> do
  r <- newRef computedGotoHalt
  runContT stepBody (\step -> k step >>= writeRef r . getTag)
  Tag <$> readRef r
{-# INLINE pullStreamC #-}

--------------------------------------------------------------------------------
-- Base Functors, Concrete Coalgebras, & Existential Arrow `MealyC`
--------------------------------------------------------------------------------

-- | Single-step transition functor: an output paired with a next state.
data StepF o s = StepF
  { stepOut :: !o,
    stepNext :: !s
  }
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic)

instance Bifunctor StepF where
  bimap f g (StepF o s) = StepF (f o) (g s)

instance (HasTag s) => HasTag (StepF o s) where
  tagCount _ = tagCount (Proxy @s)
  tagIndex (StepF _ s) = tagIndex s

-- | Ergonomic infix transition constructor: @output ~> nextState@.
(~>) :: o -> s -> StepF o s
(~>) = StepF
{-# INLINE (~>) #-}

infixr 5 ~>

-- | The Mealy base functor with effects in @f@: @F(s) = i -> f (StepF o s)@.
newtype MealyF f i o s = MealyF {runMealyF :: i -> f (StepF o s)}

instance (Functor f) => Functor (MealyF f i o) where
  fmap g (MealyF h) = MealyF (fmap (fmap g) . h)

-- | Fixed-alphabet, unpointed Mealy machine with explicit state space @s@:
-- a coalgebra @s -> 'MealyF' f i o s@.
newtype MealyM f i o s = MealyM {unMealyM :: s -> MealyF f i o s}

-- | Pure (effect-free) fixed-alphabet, unpointed Mealy machine.
type Mealy i o s = MealyM Identity i o s

-- | Existential, unpointed, finite-state CPS-staged Mealy machine.
--
-- Hiding the 'Finite' state space @s@ existentially and quantifying the
-- continuation answer tag @a@ polymorphically allows @'MealyC' m e@ to be a
-- full 'Arrow' and 'ArrowChoice' (with GHC @proc@ notation), 'Category',
-- 'Profunctor', 'Strong', 'Choice', 'Traversing', 'Applicative', numeric,
-- and semilattice abstraction — matching the ergonomics of
-- "Janus.Control.Pipe" while compiling to flat computed-goto jump tables.
data MealyC (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) (i :: K.Type) (o :: K.Type) where
  MealyC ::
    (Finite s) =>
    (forall a. s -> i -> ContT (Tag e a) m (StepF o s)) ->
    MealyC m e i o

instance Functor (MealyC m e i) where
  fmap f (MealyC step) = MealyC (\s i -> Bi.first f <$> step s i)
  {-# INLINE fmap #-}

instance Apply (MealyC m e i) where
  (<.>) = (<*>)
  {-# INLINE (<.>) #-}

instance Applicative (MealyC m e i) where
  pure o = MealyC (\() _ -> pure (StepF o ()))
  {-# INLINE pure #-}
  MealyC f <*> MealyC x = MealyC $ \(s1, s2) i -> do
    StepF g s1' <- f s1 i
    StepF a s2' <- x s2 i
    pure (StepF (g a) (s1', s2'))
  {-# INLINE (<*>) #-}

instance SG.Semigroupoid (MealyC m e) where
  o = (.)
  {-# INLINE o #-}

instance Category (MealyC m e) where
  id = MealyC (\() a -> pure (StepF a ()))
  {-# INLINE id #-}
  MealyC g . MealyC f = MealyC $ \(s1, s2) a -> do
    StepF b s1' <- f s1 a
    StepF c s2' <- g s2 b
    pure (StepF c (s1', s2'))
  {-# INLINE (.) #-}

instance Profunctor (MealyC m e) where
  dimap fi fo (MealyC step) = MealyC (\s i -> Bi.first fo <$> step s (fi i))
  {-# INLINE dimap #-}
  lmap fi (MealyC step) = MealyC (\s i -> step s (fi i))
  {-# INLINE lmap #-}
  rmap = fmap
  {-# INLINE rmap #-}

instance Strong (MealyC m e) where
  first' (MealyC step) = MealyC (\s (b, d) -> Bi.first (,d) <$> step s b)
  {-# INLINE first' #-}
  second' (MealyC step) = MealyC (\s (d, b) -> Bi.first (d,) <$> step s b)
  {-# INLINE second' #-}

instance Arrow (MealyC m e) where
  arr f = MealyC (\() a -> pure (StepF (f a) ()))
  {-# INLINE arr #-}
  first = first'
  {-# INLINE first #-}
  second = second'
  {-# INLINE second #-}
  MealyC f *** MealyC g = MealyC $ \(s1, s2) (a, c) -> do
    StepF b s1' <- f s1 a
    StepF d s2' <- g s2 c
    pure (StepF (b, d) (s1', s2'))
  {-# INLINE (***) #-}
  MealyC f &&& MealyC g = MealyC $ \(s1, s2) a -> do
    StepF b s1' <- f s1 a
    StepF c s2' <- g s2 a
    pure (StepF (b, c) (s1', s2'))
  {-# INLINE (&&&) #-}

instance Choice (MealyC m e) where
  left' (MealyC step) = MealyC $ \s -> \case
    Left a -> Bi.first Left <$> step s a
    Right c -> pure (StepF (Right c) s)
  {-# INLINE left' #-}
  right' (MealyC step) = MealyC $ \s -> \case
    Left c -> pure (StepF (Left c) s)
    Right a -> Bi.first Right <$> step s a
  {-# INLINE right' #-}

instance ArrowChoice (MealyC m e) where
  left = left'
  {-# INLINE left #-}
  right = right'
  {-# INLINE right #-}
  MealyC f +++ MealyC g = MealyC $ \(s1, s2) -> \case
    Left a -> do
      StepF b s1' <- f s1 a
      pure (StepF (Left b) (s1', s2))
    Right c -> do
      StepF d s2' <- g s2 c
      pure (StepF (Right d) (s1, s2'))
  {-# INLINE (+++) #-}

instance Traversing (MealyC m e) where
  wander f (MealyC step) = MealyC $ \s0 x ->
    (\(y, s') -> StepF y s')
      <$> runStateT
        (f (\a -> StateT (\s -> (\(StepF b s') -> (b, s')) <$> step s a)) x)
        s0
  {-# INLINE wander #-}

instance (Semigroup o) => Semigroup (MealyC m e i o) where
  (<>) = liftA2 (<>)
  {-# INLINE (<>) #-}

instance (Monoid o) => Monoid (MealyC m e i o) where
  mempty = pure mempty
  {-# INLINE mempty #-}

instance (Bounded o) => Bounded (MealyC m e i o) where
  minBound = pure minBound
  maxBound = pure maxBound

instance (Join o) => Join (MealyC m e i o) where
  (\/) = liftA2 (\/)
  {-# INLINE (\/) #-}

instance (Meet o) => Meet (MealyC m e i o) where
  (/\) = liftA2 (/\)
  {-# INLINE (/\) #-}

instance (Lower o) => Lower (MealyC m e i o) where
  lowerBound = pure lowerBound

instance (Upper o) => Upper (MealyC m e i o) where
  upperBound = pure upperBound

instance (Num o) => Num (MealyC m e i o) where
  fromInteger = pure . fromInteger
  (+) = liftA2 (+)
  (-) = liftA2 (-)
  (*) = liftA2 (*)
  negate = fmap negate
  abs = fmap abs
  signum = fmap signum

instance (Fractional o) => Fractional (MealyC m e i o) where
  fromRational = pure . fromRational
  (/) = liftA2 (/)
  recip = fmap recip

instance (Floating o) => Floating (MealyC m e i o) where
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

instance (FMA o) => FMA (MealyC m e i o) where
  fma = liftA3 fma
  {-# INLINE fma #-}

instance (Hypot o) => Hypot (MealyC m e i o) where
  hypot = liftA2 hypot
  {-# INLINE hypot #-}

--------------------------------------------------------------------------------
-- Coalgebra & Arrow Construction
--------------------------------------------------------------------------------

mealy :: (s -> i -> StepF o s) -> Mealy i o s
mealy f = MealyM (\s -> MealyF (Identity . f s))
{-# INLINE mealy #-}

mealyM :: (s -> i -> f (StepF o s)) -> MealyM f i o s
mealyM f = MealyM (MealyF . f)
{-# INLINE mealyM #-}

-- | Pack a finite-state CPS coalgebra into an existential 'MealyC' 'Arrow'.
mealyC :: (Finite s) => (forall a. s -> i -> ContT (Tag e a) m (StepF o s)) -> MealyC m e i o
mealyC = MealyC
{-# INLINE mealyC #-}

liftMealy :: (Applicative f) => Mealy i o s -> MealyM f i o s
liftMealy (MealyM f) = MealyM (\s -> MealyF (pure . runIdentity . runMealyF (f s)))
{-# INLINE liftMealy #-}

-- | Lift a pure finite-state 'Mealy' machine directly into a 'MealyC' 'Arrow'.
liftMealyC :: (Finite s) => Mealy i o s -> MealyC m e i o
liftMealyC (MealyM f) = MealyC (\s i -> pure (runIdentity (runMealyF (f s) i)))
{-# INLINE liftMealyC #-}

-- | Lift a monadic finite-state @'MealyM' m i o s@ into a 'MealyC' 'Arrow'.
liftMealyMC :: (Finite s, Monad m) => MealyM m i o s -> MealyC m e i o
liftMealyMC (MealyM f) = MealyC (\s i -> lift (runMealyF (f s) i))
{-# INLINE liftMealyMC #-}

hoistMealy :: (forall x. f x -> g x) -> MealyM f i o s -> MealyM g i o s
hoistMealy nat (MealyM f) = MealyM (\s -> MealyF (nat . runMealyF (f s)))
{-# INLINE hoistMealy #-}

stateless :: (i -> o) -> Mealy i o ()
stateless f = mealy (\() i -> f i ~> ())
{-# INLINE stateless #-}

statelessM :: (Functor f) => (i -> f o) -> MealyM f i o ()
statelessM f = mealyM (\() i -> (~> ()) <$> f i)
{-# INLINE statelessM #-}

-- | Stateless effectful 'MealyC' 'Arrow' (analogous to 'Janus.Control.Pipe.pipeM').
arrM :: (Monad m) => (i -> m o) -> MealyC m e i o
arrM f = MealyC (\() i -> (~> ()) <$> lift (f i))
{-# INLINE arrM #-}

-- | Stateless CPS-branching 'MealyC' 'Arrow'.
arrC :: (forall a. i -> ContT (Tag e a) m o) -> MealyC m e i o
arrC f = MealyC (\() i -> (~> ()) <$> f i)
{-# INLINE arrC #-}

-- | Attach an effect observing every @(input, output)@ transition of a 'MealyC'.
tapMealyC :: (Monad m) => (i -> o -> m ()) -> MealyC m e i o -> MealyC m e i o
tapMealyC eff (MealyC step) = MealyC $ \s i -> do
  st@(StepF o _) <- step s i
  lift (eff i o)
  pure st
{-# INLINE tapMealyC #-}

-- | Disjoint union of state spaces (@Either s1 s2@) for two 'MealyC' arrows
-- sharing the same input and output alphabets (categorical coproduct in
-- @Mealy(I, O)@).
coproductMealyC :: MealyC m e i o -> MealyC m e i o -> MealyC m e i o
coproductMealyC (MealyC f) (MealyC g) = MealyC $ \case
  Left s1 -> fmap (fmap Left) . f s1
  Right s2 -> fmap (fmap Right) . g s2
{-# INLINE coproductMealyC #-}

-- | Number of states (labels) in a 'MealyC' arrow.
mealyStateCount :: MealyC m e i o -> Int
mealyStateCount (MealyC (_ :: forall a. s -> i -> ContT (Tag e a) m (StepF o s))) =
  finiteCard (Proxy @s)
{-# INLINE mealyStateCount #-}

-- | Stage a compile-time finite-alphabet 'MealyC' into a runtime @'Tag' e i@
-- 'MealyC' via 'switchCaseC' (works for any Haskell output type @o@).
stageMealy ::
  forall m e i o.
  (Finite i, Monad m, CmdCase m e, CmdRef m e, JanusTyped e Int64, Num (e Int64)) =>
  MealyC m e i o ->
  MealyC m e (Tag e i) o
stageMealy (MealyC step) = MealyC $ \s (Tag inpTag) ->
  switchCaseC
    inpTag
    [(j, step s (fromFinite j)) | j <- [0 .. finiteCard (Proxy @i) - 1]]
    (gotoNow haltTag)
{-# INLINE stageMealy #-}

--------------------------------------------------------------------------------
-- Concrete-State Transition Effects & Functorial Mapping (`MealyM`)
--------------------------------------------------------------------------------

onTransition :: (Monad f) => (s -> i -> StepF o s -> f ()) -> MealyM f i o s -> MealyM f i o s
onTransition eff (MealyM f) = MealyM $ \s -> MealyF $ \i -> do
  st <- runMealyF (f s) i
  eff s i st
  pure st
{-# INLINE onTransition #-}

onEnter :: (Monad f) => (s -> f ()) -> MealyM f i o s -> MealyM f i o s
onEnter eff = onTransition (\_ _ st -> eff (stepNext st))
{-# INLINE onEnter #-}

onLeave :: (Monad f) => (s -> f ()) -> MealyM f i o s -> MealyM f i o s
onLeave eff = onTransition (\s _ _ -> eff s)
{-# INLINE onLeave #-}

dimapMealy :: (Functor f) => (i' -> i) -> (o -> o') -> MealyM f i o s -> MealyM f i' o' s
dimapMealy fi fo (MealyM f) =
  MealyM (\s -> MealyF (\i' -> Bi.first fo <$> runMealyF (f s) (fi i')))
{-# INLINE dimapMealy #-}

lmapMealy :: (Functor f) => (i' -> i) -> MealyM f i o s -> MealyM f i' o s
lmapMealy fi = dimapMealy fi id
{-# INLINE lmapMealy #-}

rmapMealy :: (Functor f) => (o -> o') -> MealyM f i o s -> MealyM f i o' s
rmapMealy = dimapMealy id
{-# INLINE rmapMealy #-}

mapOutputM :: (Monad f) => (o -> f o') -> MealyM f i o s -> MealyM f i o' s
mapOutputM g (MealyM f) = MealyM $ \s -> MealyF $ \i -> do
  StepF o s' <- runMealyF (f s) i
  o' <- g o
  pure (StepF o' s')
{-# INLINE mapOutputM #-}

--------------------------------------------------------------------------------
-- Concrete-State Categorical & Bicategorical Combinators (`MealyM`)
--------------------------------------------------------------------------------

composeMealy :: (Monad f) => MealyM f a b s1 -> MealyM f b c s2 -> MealyM f a c (s1, s2)
composeMealy (MealyM f) (MealyM g) = MealyM $ \(s1, s2) -> MealyF $ \a -> do
  StepF b s1' <- runMealyF (f s1) a
  StepF c s2' <- runMealyF (g s2) b
  pure (StepF c (s1', s2'))
{-# INLINE composeMealy #-}

parallelMealy :: (Monad f) => MealyM f a b s1 -> MealyM f c d s2 -> MealyM f (a, c) (b, d) (s1, s2)
parallelMealy (MealyM f) (MealyM g) = MealyM $ \(s1, s2) -> MealyF $ \(a, c) -> do
  StepF b s1' <- runMealyF (f s1) a
  StepF d s2' <- runMealyF (g s2) c
  pure (StepF (b, d) (s1', s2'))
{-# INLINE parallelMealy #-}

fanoutMealy :: (Monad f) => MealyM f a b s1 -> MealyM f a c s2 -> MealyM f a (b, c) (s1, s2)
fanoutMealy m1 m2 = lmapMealy (\a -> (a, a)) (parallelMealy m1 m2)
{-# INLINE fanoutMealy #-}

coproductMealy :: (Functor f) => MealyM f i o s1 -> MealyM f i o s2 -> MealyM f i o (Either s1 s2)
coproductMealy (MealyM f) (MealyM g) = MealyM $ \case
  Left s1 -> MealyF (fmap (fmap Left) . runMealyF (f s1))
  Right s2 -> MealyF (fmap (fmap Right) . runMealyF (g s2))
{-# INLINE coproductMealy #-}

isoState :: (Functor f) => (s' -> s) -> (s -> s') -> MealyM f i o s -> MealyM f i o s'
isoState toS fromS (MealyM f) = MealyM (\s' -> fmap fromS (f (toS s')))
{-# INLINE isoState #-}

-- | Exact behavioral minimization via Moore partition refinement
-- (@(Epi, Mono)@ factorization @S ->> S/~ >-> O^(I+)@).
minimizeMealy ::
  forall i o s r.
  (Finite s, Finite i, Eq o) =>
  Mealy i o s ->
  (forall n. (KnownNat n) => (s -> Fin n) -> Mealy i o (Fin n) -> r) ->
  r
minimizeMealy machine k =
  let nS = finiteCard (Proxy @s)
      inputs = finiteValues @i
      stepPure s i = runIdentity (runMealyF (unMealyM machine s) i)
      outSigs = V.generate nS (\q -> [stepOut (stepPure (fromFinite q) i) | i <- inputs])
      nxtTbl = V.generate nS (\q -> [toFinite (stepNext (stepPure (fromFinite q) i)) | i <- inputs])
      (numCls0, cls0) = assignClasses outSigs
      (numCls, finalCls) = refine numCls0 cls0
      refine !curNum !cls =
        let sigs = V.generate nS (\q -> (cls V.! q, [cls V.! q' | q' <- nxtTbl V.! q]))
            (nextNum, nextCls) = assignClasses sigs
         in if nextNum == curNum then (curNum, cls) else refine nextNum nextCls
      reps =
        V.generate
          numCls
          ( \c ->
              case V.findIndex (== c) finalCls of
                Just q -> q
                Nothing -> error "Janus.Control.Mealy.minimizeMealy: empty equivalence class"
          )
   in case someNatVal (fromIntegral numCls) of
        SomeNat (_ :: Proxy n) ->
          let quotMap :: s -> Fin n
              quotMap s = Fin (finalCls V.! toFinite s)
              minM :: Mealy i o (Fin n)
              minM = mealy $ \(Fin c) i ->
                let StepF o s' = stepPure (fromFinite (reps V.! c)) i
                 in StepF o (Fin (finalCls V.! toFinite s'))
           in k quotMap minM

-- | Categorical product in @Mealy(I, O)@: largest bisimulation
-- @{(s1, s2) | [[s1]] = [[s2]]}@.
productMealy ::
  forall i o s1 s2 r.
  (Finite s1, Finite s2, Finite i, Eq o) =>
  Mealy i o s1 ->
  Mealy i o s2 ->
  (forall n. (KnownNat n) => (Fin n -> s1) -> (Fin n -> s2) -> Mealy i o (Fin n) -> r) ->
  r
productMealy m1 m2 k =
  let n1 = finiteCard (Proxy @s1)
      n2 = finiteCard (Proxy @s2)
      inputs = finiteValues @i
      step1 q1 i = runIdentity (runMealyF (unMealyM m1 (fromFinite q1)) i)
      step2 q2 i = runIdentity (runMealyF (unMealyM m2 (fromFinite q2)) i)
      idx q1 q2 = q1 * n2 + q2
      sameOut q1 q2 = all (\i -> stepOut (step1 q1 i) == stepOut (step2 q2 i)) inputs
      initAlive = V.generate (n1 * n2) (\p -> let (q1, q2) = p `quotRem` n2 in sameOut q1 q2)
      fixAlive alive =
        let alive' =
              V.generate
                (n1 * n2)
                ( \p ->
                    alive V.! p
                      && let (q1, q2) = p `quotRem` n2
                          in all
                               ( \i ->
                                   let q1' = toFinite (stepNext (step1 q1 i))
                                       q2' = toFinite (stepNext (step2 q2 i))
                                    in alive V.! idx q1' q2'
                               )
                               inputs
                )
         in if alive' == alive then alive else fixAlive alive'
      finalAlive = fixAlive initAlive
      pairs = V.fromList [p `quotRem` n2 | p <- [0 .. n1 * n2 - 1], finalAlive V.! p]
      pairToFin =
        V.generate
          (n1 * n2)
          (\p -> maybe (-1) id (V.findIndex (\(a, b) -> idx a b == p) pairs))
   in case someNatVal (fromIntegral (V.length pairs)) of
        SomeNat (_ :: Proxy n) ->
          let proj1 (Fin c) = fromFinite (fst (pairs V.! c))
              proj2 (Fin c) = fromFinite (snd (pairs V.! c))
              prodM :: Mealy i o (Fin n)
              prodM = mealy $ \(Fin c) i ->
                let (q1, q2) = pairs V.! c
                    StepF o s1' = step1 q1 i
                    s2' = stepNext (step2 q2 i)
                 in StepF o (Fin (pairToFin V.! idx (toFinite s1') (toFinite s2')))
           in k proj1 proj2 prodM

assignClasses :: (Eq k) => V.Vector k -> (Int, V.Vector Int)
assignClasses keys =
  let (revReps, clsList) =
        V.foldl'
          ( \(reps, acc) key ->
              case elemIndex key reps of
                Just idxFromEnd -> (reps, (length reps - 1 - idxFromEnd) : acc)
                Nothing -> (key : reps, length reps : acc)
          )
          ([], [])
          keys
   in (length revReps, V.fromList (reverse clsList))

--------------------------------------------------------------------------------
-- Compilation Configuration
--------------------------------------------------------------------------------

data DispatchStrategy
  = -- | 2D direct-threaded computed goto (@|S| + |S|*|I|@ labels; zero @switch@).
    TransitionThreaded
  | -- | 1D state-threaded computed goto (@|S|@ labels + 'switchCaseC').
    StateThreaded
  | -- | 'TransitionThreaded' when @|S| * |I| <= 256@, else 'StateThreaded'.
    AutoStrategy
  deriving stock (Eq, Ord, Show)

newtype CompileConfig = CompileConfig
  { ccDispatchStrategy :: DispatchStrategy
  }
  deriving stock (Eq, Ord, Show)

defaultCompileConfig :: CompileConfig
defaultCompileConfig = CompileConfig {ccDispatchStrategy = AutoStrategy}

data ResolvedStrategy
  = ResolvedTransitionThreaded
  | ResolvedStateThreaded

resolveStrategy :: CompileConfig -> Int -> Int -> ResolvedStrategy
resolveStrategy cfg nS nI =
  case ccDispatchStrategy cfg of
    TransitionThreaded -> ResolvedTransitionThreaded
    StateThreaded -> ResolvedStateThreaded
    AutoStrategy
      | nS * nI <= 256 -> ResolvedTransitionThreaded
      | otherwise -> ResolvedStateThreaded

--------------------------------------------------------------------------------
-- Unified Auto-Tagged Machine Runners (`ContT (Tag e s) m b`)
--------------------------------------------------------------------------------

extractAutoAt ::
  forall m e s b.
  (Finite s, HasTag b, Monad m, CmdRef m e, Num (e Int64), JanusTyped e Int64) =>
  Ref m e Int64 ->
  (b -> m ()) ->
  s ->
  b ->
  m (Tag e s)
extractAutoAt finalStateRef onStep s b = do
  onStep b
  let !idx = tagIndex b
      !nS = finiteCard (Proxy @s)
  if idx < 0 || idx >= nS
    then writeRef finalStateRef (fromIntegral (toFinite s)) >> pure haltTag
    else pure (unsafeTag (fromIntegral idx))
{-# INLINE extractAutoAt #-}

-- | Run any @'ContT' ('Tag' e s) m b@ state machine over a Janus 'Stream',
-- automatically extracting the next state tag via 'HasTag'.
runMachineStream ::
  forall m e inp b s.
  ( Finite s,
    HasTag b,
    Monad m,
    CmdComputedGoto m e,
    CmdRef m e,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  (s -> inp -> ContT (Tag e s) m b) ->
  (b -> m ()) ->
  Tag e s ->
  Stream m inp ->
  m (Tag e s)
runMachineStream step onStep (Tag initState) (Stream streamSetup) = do
  let nS = finiteCard (Proxy @s)
  finalStateRef <- newRef initState
  runCodensity streamSetup $ \stepBody ->
    computedGoto
      initState
      [ getTag
          <$> runContT
            ( pullStreamC stepBody >>= \case
                S.Yield inp -> step s inp
                S.Skip -> gotoNow (tagLit s)
                S.Stop -> lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag
            )
            (extractAutoAt finalStateRef onStep s)
        | k <- [0 .. nS - 1],
          let s = fromFinite k
      ]
  Tag <$> readRef finalStateRef

-- | Run any @'ContT' ('Tag' e s) m b@ state machine directly over a contiguous
-- buffer @ptr[0 .. len - 1]@, automatically extracting the next state tag via
-- 'HasTag'.
runMachineBuffer ::
  forall m e a inp b s.
  ( Finite s,
    HasTag b,
    Monad m,
    CmdComputedGoto m e,
    CmdCond m e,
    CmdRef m e,
    M.CmdStorable m e a,
    Storable a,
    JanusCTyped a,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  (s -> inp -> ContT (Tag e s) m b) ->
  (e a -> inp) ->
  (b -> m ()) ->
  Tag e s ->
  e (Ptr a) ->
  e Int64 ->
  m (Tag e s)
runMachineBuffer step decodeElem onStep (Tag initState) ptr len = do
  let nS = finiteCard (Proxy @s)
  idxRef <- newRef (0 :: e Int64)
  finalStateRef <- newRef initState
  computedGoto
    initState
    [ getTag
        <$> runContT
          ( do
              idx <- lift (readRef idxRef)
              ifThenElseC
                (idx `lt` len)
                ( do
                    elemVal <- lift (M.peekElemOff ptr idx)
                    lift (writeRef idxRef (idx + 1))
                    step s (decodeElem elemVal)
                )
                (lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag)
          )
          (extractAutoAt finalStateRef onStep s)
      | k <- [0 .. nS - 1],
        let s = fromFinite k
    ]
  Tag <$> readRef finalStateRef

--------------------------------------------------------------------------------
-- Existential `MealyC` Arrow Runners & Fold Hylomorphisms
--------------------------------------------------------------------------------

extractStep :: (Finite s, Monad m, Num (e Int64)) => (o -> m ()) -> StepF o s -> m (Tag e s)
extractStep sink (StepF out s') = sink out >> pure (tagLit s')
{-# INLINE extractStep #-}

-- | Compile and run an unpointed 'MealyC' arrow over a finite-alphabet 'Stream',
-- entering at runtime state index @initState@ and returning the final state index.
runMealyStream ::
  forall m e i o.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e i o ->
  e Int64 ->
  Stream m (Tag e i) ->
  (o -> m ()) ->
  m (e Int64)
runMealyStream = runMealyStreamWith defaultCompileConfig

-- | Like 'runMealyStream', with explicit 'CompileConfig'.
runMealyStreamWith ::
  forall m e i o.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  CompileConfig ->
  MealyC m e i o ->
  e Int64 ->
  Stream m (Tag e i) ->
  (o -> m ()) ->
  m (e Int64)
runMealyStreamWith cfg (MealyC (step :: forall a. s -> i -> ContT (Tag e a) m (StepF o s))) initRaw (Stream streamSetup) sink = do
  let nS = finiteCard (Proxy @s)
      nI = finiteCard (Proxy @i)
  finalStateRef <- newRef initRaw
  runCodensity streamSetup $ \stepBody ->
    case resolveStrategy cfg nS nI of
      ResolvedTransitionThreaded -> do
        nextLblRef <- newRef computedGotoHalt
        let stateBlocks =
              [ do
                  runContT stepBody $ \case
                    S.Yield (Tag inpTag) ->
                      ifThenElseM_
                        ((inpTag `ge` 0) `land` (inpTag `lt` fromIntegral nI))
                        (writeRef nextLblRef (fromIntegral (nS + k * nI) + inpTag))
                        (writeRef finalStateRef (fromIntegral k) >> writeRef nextLblRef computedGotoHalt)
                    S.Skip ->
                      writeRef nextLblRef (fromIntegral k)
                    S.Stop -> do
                      writeRef finalStateRef (fromIntegral k)
                      writeRef nextLblRef computedGotoHalt
                  readRef nextLblRef
                | k <- [0 .. nS - 1]
              ]
            transBlocks =
              [ getTag <$> runContT (step (fromFinite k) (fromFinite j)) (extractStep sink)
                | k <- [0 .. nS - 1],
                  j <- [0 .. nI - 1]
              ]
        computedGoto initRaw (stateBlocks <> transBlocks)
      ResolvedStateThreaded ->
        computedGotoCont (Tag initRaw :: Tag e s) (extractStep sink)
          [ pullStreamC stepBody >>= \case
              S.Yield (Tag inpTag) ->
                switchCaseC
                  inpTag
                  [(j, step s (fromFinite j)) | j <- [0 .. nI - 1]]
                  (lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag)
              S.Skip ->
                gotoNow (tagLit s)
              S.Stop ->
                lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag
            | k <- [0 .. nS - 1],
              let s = fromFinite k
          ]
  readRef finalStateRef

-- | Compile and run an unpointed 'MealyC' arrow directly over a contiguous buffer.
runMealyBuffer ::
  forall m e a i o.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    M.CmdStorable m e a,
    Storable a,
    JanusCTyped a,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e i o ->
  (e a -> Tag e i) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  (o -> m ()) ->
  m (e Int64)
runMealyBuffer = runMealyBufferWith defaultCompileConfig

-- | Like 'runMealyBuffer', with explicit 'CompileConfig'.
runMealyBufferWith ::
  forall m e a i o.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    M.CmdStorable m e a,
    Storable a,
    JanusCTyped a,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  CompileConfig ->
  MealyC m e i o ->
  (e a -> Tag e i) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  (o -> m ()) ->
  m (e Int64)
runMealyBufferWith cfg (MealyC (step :: forall r. s -> i -> ContT (Tag e r) m (StepF o s))) decodeElem initRaw ptr len sink = do
  let nS = finiteCard (Proxy @s)
      nI = finiteCard (Proxy @i)
  idxRef <- newRef (0 :: e Int64)
  finalStateRef <- newRef initRaw
  case resolveStrategy cfg nS nI of
    ResolvedTransitionThreaded -> do
      let stateBlocks =
            [ do
                idx <- readRef idxRef
                ifThenElseM
                  (idx `lt` len)
                  ( do
                      elemVal <- M.peekElemOff ptr idx
                      writeRef idxRef (idx + 1)
                      let Tag inpTag = decodeElem elemVal
                      ifThenElseM
                        ((inpTag `ge` 0) `land` (inpTag `lt` fromIntegral nI))
                        (pure (fromIntegral (nS + k * nI) + inpTag))
                        (writeRef finalStateRef (fromIntegral k) >> pure computedGotoHalt)
                  )
                  (writeRef finalStateRef (fromIntegral k) >> pure computedGotoHalt)
              | k <- [0 .. nS - 1]
            ]
          transBlocks =
            [ getTag <$> runContT (step (fromFinite k) (fromFinite j)) (extractStep sink)
              | k <- [0 .. nS - 1],
                j <- [0 .. nI - 1]
            ]
      computedGoto initRaw (stateBlocks <> transBlocks)
    ResolvedStateThreaded ->
      computedGotoCont (Tag initRaw :: Tag e s) (extractStep sink)
        [ do
            idx <- lift (readRef idxRef)
            ifThenElseC
              (idx `lt` len)
              ( do
                  elemVal <- lift (M.peekElemOff ptr idx)
                  lift (writeRef idxRef (idx + 1))
                  let Tag inpTag = decodeElem elemVal
                  switchCaseC
                    inpTag
                    [(j, step s (fromFinite j)) | j <- [0 .. nI - 1]]
                    (lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag)
              )
              (lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag)
          | k <- [0 .. nS - 1],
            let s = fromFinite k
        ]
  readRef finalStateRef

-- | Compile and run a runtime-input 'MealyC' arrow (arbitrary @inp@) over a 'Stream'.
runMealyStreamCont ::
  forall m e inp o.
  ( Monad m,
    CmdComputedGoto m e,
    CmdRef m e,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e inp o ->
  e Int64 ->
  Stream m inp ->
  (o -> m ()) ->
  m (e Int64)
runMealyStreamCont (MealyC (step :: forall r. s -> inp -> ContT (Tag e r) m (StepF o s))) initRaw (Stream streamSetup) sink = do
  let nS = finiteCard (Proxy @s)
  finalStateRef <- newRef initRaw
  runCodensity streamSetup $ \stepBody ->
    computedGotoCont (Tag initRaw :: Tag e s) (extractStep sink)
      [ pullStreamC stepBody >>= \case
          S.Yield inp -> step s inp
          S.Skip -> gotoNow (tagLit s)
          S.Stop -> lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag
        | k <- [0 .. nS - 1],
          let s = fromFinite k
      ]
  readRef finalStateRef

-- | Compile and run a runtime-input 'MealyC' arrow (arbitrary @inp@) over a buffer.
runMealyBufferCont ::
  forall m e a inp o.
  ( Monad m,
    CmdComputedGoto m e,
    CmdCond m e,
    CmdRef m e,
    M.CmdStorable m e a,
    Storable a,
    JanusCTyped a,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e inp o ->
  (e a -> inp) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  (o -> m ()) ->
  m (e Int64)
runMealyBufferCont (MealyC (step :: forall r. s -> inp -> ContT (Tag e r) m (StepF o s))) decodeElem initRaw ptr len sink = do
  let nS = finiteCard (Proxy @s)
  idxRef <- newRef (0 :: e Int64)
  finalStateRef <- newRef initRaw
  computedGotoCont (Tag initRaw :: Tag e s) (extractStep sink)
    [ do
        idx <- lift (readRef idxRef)
        ifThenElseC
          (idx `lt` len)
          ( do
              elemVal <- lift (M.peekElemOff ptr idx)
              lift (writeRef idxRef (idx + 1))
              step s (decodeElem elemVal)
          )
          (lift (writeRef finalStateRef (fromIntegral k)) >> gotoNow haltTag)
      | k <- [0 .. nS - 1],
        let s = fromFinite k
    ]
  readRef finalStateRef

-- | Fuse any output-consuming runner @(o -> m ()) -> m a@ with a 'Fold' in a
-- single pass, returning @(a, foldResult)@.
withFold :: (Monad m) => Fold m o r -> ((o -> m ()) -> m a) -> m (a, r)
withFold (Fold flInit' flRead' flStep' flWrite' flExtract') runWithSink = do
  accRef <- flInit'
  a <- runWithSink $ \out -> do
    cur <- flRead' accRef
    nxt <- flStep' cur out
    flWrite' accRef nxt
  res <- flExtract' accRef
  pure (a, res)
{-# INLINE withFold #-}

-- | Fused single-pass hylomorphism: 'Stream' → 'MealyC' → 'Fold'.
hyloMealy ::
  forall m e i o r.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e i o ->
  e Int64 ->
  Stream m (Tag e i) ->
  Fold m o r ->
  m (e Int64, r)
hyloMealy machine initSt stream fl = withFold fl (runMealyStream machine initSt stream)
{-# INLINE hyloMealy #-}

-- | Fused single-pass buffer hylomorphism: buffer → 'MealyC' → 'Fold'.
hyloMealyBuffer ::
  forall m e a i o r.
  ( Finite i,
    Monad m,
    CmdComputedGoto m e,
    CmdCase m e,
    CmdCond m e,
    CmdRef m e,
    M.CmdStorable m e a,
    Storable a,
    JanusCTyped a,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64
  ) =>
  MealyC m e i o ->
  (e a -> Tag e i) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  Fold m o r ->
  m (e Int64, r)
hyloMealyBuffer machine decodeElem initSt ptr len fl =
  withFold fl (runMealyBuffer machine decodeElem initSt ptr len)
{-# INLINE hyloMealyBuffer #-}

--------------------------------------------------------------------------------
-- Pure Reference Evaluator
--------------------------------------------------------------------------------

evalMealyPure :: Mealy i o s -> s -> [i] -> (s, [o])
evalMealyPure machine = go []
  where
    go acc !s [] = (s, reverse acc)
    go acc !s (i : is) =
      let StepF o s' = runIdentity (runMealyF (unMealyM machine s) i)
       in go (o : acc) s' is
