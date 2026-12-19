{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Core algebraic lattice, tropical semiring, Galois connection, and
-- canonical equivalence structures for @Janus.Tensor.Compile@.
--
-- Builds directly on "Data.Semilattice.Join", "Data.Semilattice.Lower",
-- "Data.Semilattice.Meet", and "Data.Semilattice.Upper" from @semilattices@
-- with minimal constraints and zero duplicate lattice classes.
module Janus.Tensor.Compile.Algebra.Lattice
  ( -- * Re-exports from @semilattices@
    Join (..),
    Joining (..),
    Lower (..),
    Meet (..),
    Meeting (..),
    Upper (..),
    Order (..),
    Bound (..),

    -- * Product & Map Lattice Combinators
    LatPair (..),
    MapJoin (..),

    -- * Induced Partial Orders, Widening, Fixed Points & Galois Connections
    leqJoin,
    leqMeet,
    Widening (..),
    GaloisConnection (..),
    ConcInts (..),
    concMember,
    concLeq,
    lfp,
    gfp,
    lfpWiden,

    -- * Kleene Three-Valued Logic & Sound Topped Values
    ThreeVal (..),
    threeNot,
    threeAnd,
    threeOr,
    Topped (..),
    exactEq,
    mayEq,
    compareTopped,
    fromExact,

    -- * Flat & Bounded Powerset Lattices
    Flat (..),
    BoundedSet (BSetTop),
    bsetEmpty,
    bsetSingleton,
    bsetFromList,
    bsetFromSet,
    bsetMember,
    bsetToMaybeSet,

    -- * Interval & Affine Abstract Domains (Reduced Product)
    Interval (IntEmpty, IntClosed, IntTop),
    intEmpty,
    intTop,
    intClosed,
    intSingleton,
    intRange,
    intBounds,
    intMember,
    intDisjoint,
    intWidth,
    intAdd,
    intSub,
    intMulConst,
    abstractSet,
    concretizeInterval,
    AffineForm (..),
    affineConst,
    affineVar,
    affineAdd,
    affineSub,
    affineScale,
    affineEval,
    AffineInterval (AffineInterval),
    mkAffineInterval,
    aiInterval,
    aiAffine,
    aiConst,
    aiVar,
    aiReduce,
    aiAdd,
    aiSub,
    aiScale,
    aiRefineLe,
    aiRefineLt,
    aiRefineGe,
    aiRefineGt,
    aiRefineEq,

    -- * Tropical Semirings (Critical Path, Peak Memory, Roofline)
    TropicalSemiring (..),
    MaxPlus (..),
    maxPlusAdd,
    maxPlusZero,
    maxPlusOne,
    MinPlus (..),
    minPlusAdd,
    minPlusZero,
    minPlusOne,

    -- * Compiler Domain Lattices (Sync Hazard & Buffer Residency)
    SyncHazard (..),
    syncHazardRank,
    Residency (..),

    -- * Canonical Keys & Provably Acyclic Alias Table (Union-Find)
    CanonKey,
    unCanonKey,
    AliasError (..),
    AliasCycleError,
    AliasTable,
    emptyAliases,
    resolveCanon,
    resolveKey,
    insertAlias,
    insertAliasOrKeep,
    unionAliases,
    aliasFromMapChecked,
    aliasToMap,
    aliasMember,
    aliasSize,
    aliasKeys,
  )
where

import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Semilattice.Bound (Bound (..))
import Data.Semilattice.Join (Join (..), Joining (..))
import Data.Semilattice.Lower (Lower (..))
import Data.Semilattice.Meet (Meet (..), Meeting (..))
import Data.Semilattice.Order (Order (..))
import Data.Semilattice.Upper (Upper (..))
import qualified Data.Set as Set
import GHC.TypeLits (KnownNat, Nat, natVal)

--------------------------------------------------------------------------------
-- 0. Product & Map Lattice Combinators
--------------------------------------------------------------------------------

-- | Strict product pairing two lattice values (avoids orphan instances on @(,)@).
data LatPair a b = LatPair !a !b
  deriving stock (Eq, Ord, Show)

instance (Join a, Join b) => Join (LatPair a b) where
  LatPair a1 b1 \/ LatPair a2 b2 = LatPair (a1 \/ a2) (b1 \/ b2)

instance (Lower a, Lower b) => Lower (LatPair a b) where
  lowerBound = LatPair lowerBound lowerBound

instance (Meet a, Meet b) => Meet (LatPair a b) where
  LatPair a1 b1 /\ LatPair a2 b2 = LatPair (a1 /\ a2) (b1 /\ b2)

instance (Upper a, Upper b) => Upper (LatPair a b) where
  upperBound = LatPair upperBound upperBound

instance (Widening a, Widening b) => Widening (LatPair a b) where
  widen (LatPair a1 b1) (LatPair a2 b2) = LatPair (widen a1 a2) (widen b1 b2)

-- | Pointwise join-semilattice over a strict 'Map.Map' (avoids orphan instances).
newtype MapJoin k v = MapJoin {unMapJoin :: Map.Map k v}
  deriving stock (Eq, Ord, Show)

instance (Ord k, Join v) => Join (MapJoin k v) where
  MapJoin m1 \/ MapJoin m2 = MapJoin (Map.unionWith (\/) m1 m2)

instance Lower (MapJoin k v) where
  lowerBound = MapJoin Map.empty

instance (Ord k, Widening v) => Widening (MapJoin k v) where
  widen (MapJoin m1) (MapJoin m2) = MapJoin (Map.unionWith widen m1 m2)

--------------------------------------------------------------------------------
-- 1. Induced Partial Orders, Widening, Fixed Points & Galois Connections
--------------------------------------------------------------------------------

-- | Partial order induced by a join-semilattice: @x ⊑ y  <=>  x \/ y == y@.
leqJoin :: (Eq a, Join a) => a -> a -> Bool
leqJoin x y = (x \/ y) == y
{-# INLINE leqJoin #-}

-- | Partial order induced by a meet-semilattice: @x ⊑ y  <=>  x /\ y == x@.
leqMeet :: (Eq a, Meet a) => a -> a -> Bool
leqMeet x y = (x /\ y) == x
{-# INLINE leqMeet #-}

-- | Widening operator guaranteeing finite ascending chains in abstract
-- interpretation (defaulting to '(\/)' for finite-height lattices).
class (Join a) => Widening a where
  widen :: a -> a -> a
  widen = (\/)

-- | Galois connection @(abstract ⊣ concretize)@ relating a concrete domain @c@
-- and an abstract domain @a@.
class GaloisConnection c a where
  abstract :: c -> a
  concretize :: a -> c

-- | Concrete domain of integer subsets supporting both finite sets and exact
-- predicate-represented (possibly full-width / infinite) sets so the Galois
-- connection with 'Interval' satisfies every adjunction, monotonicity, and
-- extensiveness law—including on 'IntTop' and @maxBound@.
data ConcInts
  = ConcFin !(Set.Set Int)
  | ConcPred !(Int -> Bool)

concMember :: Int -> ConcInts -> Bool
concMember x (ConcFin s) = Set.member x s
concMember x (ConcPred p) = p x
{-# INLINE concMember #-}

-- | Exact subset check @ConcFin s ⊆ c@.
concLeq :: Set.Set Int -> ConcInts -> Bool
concLeq s c = all (`concMember` c) (Set.toList s)
{-# INLINE concLeq #-}

-- | Kleene least fixed point starting from 'lowerBound'.
lfp :: (Eq a, Join a, Lower a) => (a -> a) -> a
lfp f = go lowerBound
  where
    go !x =
      let !x' = x \/ f x
       in if x' == x then x else go x'

-- | Kleene greatest fixed point starting from 'upperBound'.
gfp :: (Eq a, Meet a, Upper a) => (a -> a) -> a
gfp f = go upperBound
  where
    go !x =
      let !x' = x /\ f x
       in if x' == x then x else go x'

-- | Widened Kleene least fixed point with a bounded number of exact join
-- iterations before switching to 'widen'. Stops immediately upon reaching a
-- post-fixed point (@fx ⊑ x@) without unnecessarily widening.
lfpWiden :: (Eq a, Widening a, Lower a) => Int -> (a -> a) -> a
lfpWiden maxExact f = go 0 lowerBound
  where
    go !step !x =
      let !fx = f x
       in if leqJoin fx x
            then x
            else
              let !x' = if step < maxExact then x \/ fx else widen x fx
               in if x' == x then x else go (step + 1) x'

--------------------------------------------------------------------------------
-- 2. Kleene Three-Valued Logic & Sound Topped Values
--------------------------------------------------------------------------------

-- | Sound three-valued truth lattice for abstract predicates:
-- @DefinitelyFalse ⊑ Unknown ⊑ DefinitelyTrue@.
data ThreeVal
  = DefinitelyFalse
  | Unknown
  | DefinitelyTrue
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

instance Join ThreeVal where
  (\/) = threeOr

instance Lower ThreeVal where
  lowerBound = DefinitelyFalse

instance Meet ThreeVal where
  (/\) = threeAnd

instance Upper ThreeVal where
  upperBound = DefinitelyTrue

instance Widening ThreeVal

threeNot :: ThreeVal -> ThreeVal
threeNot DefinitelyFalse = DefinitelyTrue
threeNot Unknown = Unknown
threeNot DefinitelyTrue = DefinitelyFalse

threeAnd :: ThreeVal -> ThreeVal -> ThreeVal
threeAnd DefinitelyFalse _ = DefinitelyFalse
threeAnd _ DefinitelyFalse = DefinitelyFalse
threeAnd DefinitelyTrue x = x
threeAnd x DefinitelyTrue = x
threeAnd Unknown Unknown = Unknown

threeOr :: ThreeVal -> ThreeVal -> ThreeVal
threeOr DefinitelyTrue _ = DefinitelyTrue
threeOr _ DefinitelyTrue = DefinitelyTrue
threeOr DefinitelyFalse x = x
threeOr x DefinitelyFalse = x
threeOr Unknown Unknown = Unknown

-- | Sound topped abstraction: @Exact a@ denotes a known concrete value;
-- @Top@ denotes an unknown concrete value.
--
-- Crucially, 'exactEq' returns 'False' whenever either operand is 'Top',
-- statically preventing @Top == Top@ aliasing bugs.
data Topped a
  = Exact !a
  | Top
  deriving stock (Show, Functor)

-- | Structural representation equality (for fixed-point convergence checks and
-- lattice law verification ONLY — NEVER use for concrete semantic equality;
-- use 'exactEq' / 'mayEq' / 'compareTopped' instead!).
instance (Eq a) => Eq (Topped a) where
  Exact x == Exact y = x == y
  Top == Top = True
  _ == _ = False

instance (Eq a) => Join (Topped a) where
  Exact x \/ Exact y | x == y = Exact x
  _ \/ _ = Top

instance Upper (Topped a) where
  upperBound = Top

instance (Eq a) => Widening (Topped a)

-- | Sound definite equality: 'True' ONLY when both values are 'Exact' and equal.
-- Always 'False' if either side is 'Top'.
exactEq :: (Eq a) => Topped a -> Topped a -> Bool
exactEq (Exact x) (Exact y) = x == y
exactEq _ _ = False
{-# INLINE exactEq #-}

-- | Sound possible equality: 'True' if either side is 'Top' or both are equal.
mayEq :: (Eq a) => Topped a -> Topped a -> Bool
mayEq (Exact x) (Exact y) = x == y
mayEq _ _ = True
{-# INLINE mayEq #-}

-- | Sound three-valued equality on 'Topped' values.
compareTopped :: (Eq a) => Topped a -> Topped a -> ThreeVal
compareTopped (Exact x) (Exact y)
  | x == y = DefinitelyTrue
  | otherwise = DefinitelyFalse
compareTopped _ _ = Unknown
{-# INLINE compareTopped #-}

fromExact :: Topped a -> Maybe a
fromExact (Exact x) = Just x
fromExact Top = Nothing
{-# INLINE fromExact #-}

--------------------------------------------------------------------------------
-- 3. Flat & Bounded Powerset Lattices
--------------------------------------------------------------------------------

-- | Bounded flat lattice @⊥ < FlatVal a < ⊤@ (used for preferred memory axes,
-- constant propagation, and layout-preference reconciliation).
data Flat a
  = FlatBot
  | FlatVal !a
  | FlatTop
  deriving stock (Eq, Ord, Show, Functor)

instance (Eq a) => Join (Flat a) where
  FlatBot \/ y = y
  x \/ FlatBot = x
  FlatVal x \/ FlatVal y | x == y = FlatVal x
  _ \/ _ = FlatTop

instance Lower (Flat a) where
  lowerBound = FlatBot

instance (Eq a) => Meet (Flat a) where
  FlatTop /\ y = y
  x /\ FlatTop = x
  FlatVal x /\ FlatVal y | x == y = FlatVal x
  _ /\ _ = FlatBot

instance Upper (Flat a) where
  upperBound = FlatTop

instance (Eq a) => Widening (Flat a)

-- | Cardinality-bounded powerset lattice: widens to 'BSetTop' once set size
-- exceeds the type-level bound @k@. Raw constructor is hidden so the
-- invariant @Set.size s <= k@ holds unconditionally for all values.
data BoundedSet (k :: Nat) a
  = UnsafeBSet !(Set.Set a)
  | UnsafeBSetTop
  deriving stock (Eq, Ord, Show)

pattern BSetTop :: BoundedSet k a
pattern BSetTop = UnsafeBSetTop

bsetEmpty :: BoundedSet k a
bsetEmpty = UnsafeBSet Set.empty
{-# INLINE bsetEmpty #-}

instance (KnownNat k, Ord a) => Join (BoundedSet k a) where
  UnsafeBSetTop \/ _ = UnsafeBSetTop
  _ \/ UnsafeBSetTop = UnsafeBSetTop
  UnsafeBSet a \/ UnsafeBSet b =
    let u = Set.union a b
        cap = fromIntegral (natVal (Proxy @k))
     in if Set.size u > cap then UnsafeBSetTop else UnsafeBSet u

instance Lower (BoundedSet k a) where
  lowerBound = UnsafeBSet Set.empty

instance (Ord a) => Meet (BoundedSet k a) where
  UnsafeBSetTop /\ y = y
  x /\ UnsafeBSetTop = x
  UnsafeBSet a /\ UnsafeBSet b = UnsafeBSet (Set.intersection a b)

instance Upper (BoundedSet k a) where
  upperBound = UnsafeBSetTop

instance (KnownNat k, Ord a) => Widening (BoundedSet k a)

bsetSingleton :: forall k a. (KnownNat k) => a -> BoundedSet k a
bsetSingleton x =
  if natVal (Proxy @k) <= 0
    then UnsafeBSetTop
    else UnsafeBSet (Set.singleton x)

bsetFromSet :: forall k a. (KnownNat k) => Set.Set a -> BoundedSet k a
bsetFromSet s =
  let cap = fromIntegral (natVal (Proxy @k))
   in if Set.size s > cap then UnsafeBSetTop else UnsafeBSet s

bsetFromList :: forall k a. (KnownNat k, Ord a) => [a] -> BoundedSet k a
bsetFromList = bsetFromSet . Set.fromList

bsetMember :: (Ord a) => a -> BoundedSet k a -> ThreeVal
bsetMember _ UnsafeBSetTop = Unknown
bsetMember x (UnsafeBSet s) = if Set.member x s then DefinitelyTrue else DefinitelyFalse

bsetToMaybeSet :: BoundedSet k a -> Maybe (Set.Set a)
bsetToMaybeSet UnsafeBSetTop = Nothing
bsetToMaybeSet (UnsafeBSet s) = Just s

--------------------------------------------------------------------------------
-- 4. Interval & Affine Abstract Domains (Reduced Product)
--------------------------------------------------------------------------------

-- | Closed integer interval @[lo, hi]@ with static invariant @lo <= hi@ for
-- 'IntClosed', empty set 'IntEmpty', and unbounded 'IntTop'.
--
-- Using closed bounds @[lo, hi]@ makes 'intSingleton' and all five @aiRefine*@
-- operators exact across the entire @Int@ range including 'minBound' and
-- 'maxBound' with zero wraparound.
data Interval
  = UnsafeIntEmpty
  | UnsafeIntClosed !Int !Int
  | UnsafeIntTop
  deriving stock (Eq, Ord, Show)

pattern IntEmpty :: Interval
pattern IntEmpty = UnsafeIntEmpty

pattern IntTop :: Interval
pattern IntTop = UnsafeIntTop

-- | Read-only pattern exposing verified closed bounds @(lo, hi)@ with @lo <= hi@.
pattern IntClosed :: Int -> Int -> Interval
pattern IntClosed lo hi <- UnsafeIntClosed lo hi

{-# COMPLETE IntEmpty, IntClosed, IntTop #-}

intEmpty :: Interval
intEmpty = UnsafeIntEmpty
{-# INLINE intEmpty #-}

intTop :: Interval
intTop = UnsafeIntTop
{-# INLINE intTop #-}

-- | Smart constructor for closed interval @[lo, hi]@.
intClosed :: Int -> Int -> Interval
intClosed lo hi
  | lo <= hi = UnsafeIntClosed lo hi
  | otherwise = UnsafeIntEmpty
{-# INLINE intClosed #-}

-- | Exact singleton interval @[x, x]@ (safe for all @Int@, including 'maxBound').
intSingleton :: Int -> Interval
intSingleton x = UnsafeIntClosed x x
{-# INLINE intSingleton #-}

-- | Smart constructor for half-open interval @[lo, hi)@. Safe for all @Int@
-- since @lo < hi@ implies @hi > minBound@ so @hi - 1@ cannot underflow.
intRange :: Int -> Int -> Interval
intRange lo hi
  | lo < hi = UnsafeIntClosed lo (hi - 1)
  | otherwise = UnsafeIntEmpty
{-# INLINE intRange #-}

-- | Closed inclusive bounds @(lo, hi)@ for a finite non-empty interval.
intBounds :: Interval -> Maybe (Int, Int)
intBounds (UnsafeIntClosed lo hi) = Just (lo, hi)
intBounds _ = Nothing
{-# INLINE intBounds #-}

intMember :: Int -> Interval -> Bool
intMember _ UnsafeIntEmpty = False
intMember _ UnsafeIntTop = True
intMember x (UnsafeIntClosed lo hi) = x >= lo && x <= hi
{-# INLINE intMember #-}

intDisjoint :: Interval -> Interval -> Bool
intDisjoint UnsafeIntEmpty _ = True
intDisjoint _ UnsafeIntEmpty = True
intDisjoint (UnsafeIntClosed lo1 hi1) (UnsafeIntClosed lo2 hi2) = hi1 < lo2 || hi2 < lo1
intDisjoint _ _ = False
{-# INLINE intDisjoint #-}

-- | Exact cardinality of a finite interval in 'Integer' (never overflows).
intWidth :: Interval -> Maybe Integer
intWidth UnsafeIntEmpty = Just 0
intWidth (UnsafeIntClosed lo hi) = Just (toInteger hi - toInteger lo + 1)
intWidth UnsafeIntTop = Nothing
{-# INLINE intWidth #-}

instance Join Interval where
  UnsafeIntEmpty \/ y = y
  x \/ UnsafeIntEmpty = x
  UnsafeIntTop \/ _ = UnsafeIntTop
  _ \/ UnsafeIntTop = UnsafeIntTop
  UnsafeIntClosed lo1 hi1 \/ UnsafeIntClosed lo2 hi2 = UnsafeIntClosed (min lo1 lo2) (max hi1 hi2)

instance Lower Interval where
  lowerBound = UnsafeIntEmpty

instance Meet Interval where
  UnsafeIntTop /\ y = y
  x /\ UnsafeIntTop = x
  UnsafeIntEmpty /\ _ = UnsafeIntEmpty
  _ /\ UnsafeIntEmpty = UnsafeIntEmpty
  UnsafeIntClosed lo1 hi1 /\ UnsafeIntClosed lo2 hi2 = intClosed (max lo1 lo2) (min hi1 hi2)

instance Upper Interval where
  upperBound = UnsafeIntTop

instance Widening Interval where
  widen UnsafeIntEmpty y = y
  widen x UnsafeIntEmpty = x
  widen (UnsafeIntClosed lo1 hi1) (UnsafeIntClosed lo2 hi2)
    | lo2 >= lo1 && hi2 <= hi1 = UnsafeIntClosed lo1 hi1
    | otherwise = UnsafeIntTop
  widen _ _ = UnsafeIntTop

minIntI, maxIntI :: Integer
minIntI = toInteger (minBound :: Int)
maxIntI = toInteger (maxBound :: Int)

inIntBounds :: Integer -> Bool
inIntBounds n = n >= minIntI && n <= maxIntI
{-# INLINE inIntBounds #-}

-- | Safe interval addition (checks overflow into 'IntTop').
intAdd :: Interval -> Interval -> Interval
intAdd UnsafeIntEmpty _ = UnsafeIntEmpty
intAdd _ UnsafeIntEmpty = UnsafeIntEmpty
intAdd (UnsafeIntClosed lo1 hi1) (UnsafeIntClosed lo2 hi2) =
  let lo' = toInteger lo1 + toInteger lo2
      hi' = toInteger hi1 + toInteger hi2
   in if inIntBounds lo' && inIntBounds hi'
        then UnsafeIntClosed (fromInteger lo') (fromInteger hi')
        else UnsafeIntTop
intAdd _ _ = UnsafeIntTop

intSub :: Interval -> Interval -> Interval
intSub UnsafeIntEmpty _ = UnsafeIntEmpty
intSub _ UnsafeIntEmpty = UnsafeIntEmpty
intSub (UnsafeIntClosed lo1 hi1) (UnsafeIntClosed lo2 hi2) =
  let lo' = toInteger lo1 - toInteger hi2
      hi' = toInteger hi1 - toInteger lo2
   in if inIntBounds lo' && inIntBounds hi'
        then UnsafeIntClosed (fromInteger lo') (fromInteger hi')
        else UnsafeIntTop
intSub _ _ = UnsafeIntTop

intMulConst :: Int -> Interval -> Interval
intMulConst _ UnsafeIntEmpty = UnsafeIntEmpty
intMulConst 0 _ = intSingleton 0
intMulConst _ UnsafeIntTop = UnsafeIntTop
intMulConst c (UnsafeIntClosed lo hi) =
  let a = toInteger c * toInteger lo
      b = toInteger c * toInteger hi
      lo' = min a b
      hi' = max a b
   in if inIntBounds lo' && inIntBounds hi'
        then UnsafeIntClosed (fromInteger lo') (fromInteger hi')
        else UnsafeIntTop

-- | Exact abstraction of a finite @Set.Set Int@ into 'Interval' (exact even
-- when 'maxBound' or 'minBound' is present).
abstractSet :: Set.Set Int -> Interval
abstractSet s =
  case (Set.lookupMin s, Set.lookupMax s) of
    (Just lo, Just hi) -> UnsafeIntClosed lo hi
    _ -> UnsafeIntEmpty

-- | Materialize a finite 'Interval' as a 'Set.Set Int' when bounded.
-- Returns 'Nothing' for 'IntTop' (or very large intervals exceeding @maxCard@
-- if you want bounded enumeration; here returns 'Just' for bounded ranges).
concretizeInterval :: Interval -> Maybe (Set.Set Int)
concretizeInterval UnsafeIntEmpty = Just Set.empty
concretizeInterval (UnsafeIntClosed lo hi) = Just (Set.fromDistinctAscList [lo .. hi])
concretizeInterval UnsafeIntTop = Nothing

-- | Exact Galois connection between 'ConcInts' and 'Interval' satisfying
-- adjunction, monotonicity, and extensiveness across all inputs including
-- 'IntTop', 'minBound', and 'maxBound'.
instance GaloisConnection ConcInts Interval where
  abstract (ConcFin s) = abstractSet s
  abstract (ConcPred _) = UnsafeIntTop
  concretize iv = ConcPred (`intMember` iv)

-- | Flat lattice of univariate affine expressions @a * x + b@.
data AffineForm
  = AffineBot
  | Affine !Int !Int
  | AffineTop
  deriving stock (Eq, Ord, Show)

affineConst :: Int -> AffineForm
affineConst b = Affine 0 b

affineVar :: AffineForm
affineVar = Affine 1 0

affineAdd :: AffineForm -> AffineForm -> AffineForm
affineAdd AffineBot _ = AffineBot
affineAdd _ AffineBot = AffineBot
affineAdd (Affine a1 b1) (Affine a2 b2) =
  let a' = toInteger a1 + toInteger a2
      b' = toInteger b1 + toInteger b2
   in if inIntBounds a' && inIntBounds b'
        then Affine (fromInteger a') (fromInteger b')
        else AffineTop
affineAdd _ _ = AffineTop

affineSub :: AffineForm -> AffineForm -> AffineForm
affineSub AffineBot _ = AffineBot
affineSub _ AffineBot = AffineBot
affineSub (Affine a1 b1) (Affine a2 b2) =
  let a' = toInteger a1 - toInteger a2
      b' = toInteger b1 - toInteger b2
   in if inIntBounds a' && inIntBounds b'
        then Affine (fromInteger a') (fromInteger b')
        else AffineTop
affineSub _ _ = AffineTop

affineScale :: Int -> AffineForm -> AffineForm
affineScale _ AffineBot = AffineBot
affineScale 0 _ = Affine 0 0
affineScale k (Affine a b) =
  let a' = toInteger k * toInteger a
      b' = toInteger k * toInteger b
   in if inIntBounds a' && inIntBounds b'
        then Affine (fromInteger a') (fromInteger b')
        else AffineTop
affineScale _ AffineTop = AffineTop

affineEval :: AffineForm -> Int -> Topped Int
affineEval (Affine a b) x =
  let v = toInteger a * toInteger x + toInteger b
   in if inIntBounds v then Exact (fromInteger v) else Top
affineEval _ _ = Top

instance Join AffineForm where
  AffineBot \/ y = y
  x \/ AffineBot = x
  Affine a1 b1 \/ Affine a2 b2 | a1 == a2 && b1 == b2 = Affine a1 b1
  _ \/ _ = AffineTop

instance Lower AffineForm where
  lowerBound = AffineBot

instance Meet AffineForm where
  AffineTop /\ y = y
  x /\ AffineTop = x
  Affine a1 b1 /\ Affine a2 b2 | a1 == a2 && b1 == b2 = Affine a1 b1
  _ /\ _ = AffineBot

instance Upper AffineForm where
  upperBound = AffineTop

instance Widening AffineForm

-- | Reduced product of 'Interval' and 'AffineForm' for index-range and
-- disjoint-slice abstract interpretation. Raw constructor is hidden behind
-- 'mkAffineInterval' (which applies 'aiReduce') so every value is reduced and
-- satisfies all lattice laws unconditionally.
data AffineInterval = UnsafeAffineInterval
  { aiInterval :: !Interval,
    aiAffine :: !AffineForm
  }
  deriving stock (Eq, Ord, Show)

pattern AffineInterval :: Interval -> AffineForm -> AffineInterval
pattern AffineInterval iv af <- UnsafeAffineInterval iv af

{-# COMPLETE AffineInterval #-}

-- | Smart constructor enforcing the reduced-product invariant.
mkAffineInterval :: Interval -> AffineForm -> AffineInterval
mkAffineInterval iv af = aiReduce (UnsafeAffineInterval iv af)
{-# INLINE mkAffineInterval #-}

-- | Reduction operator (monotone, reductive, idempotent interior operator)
-- propagating emptiness and constant-affine consistency between 'Interval'
-- and 'AffineForm'.
aiReduce :: AffineInterval -> AffineInterval
aiReduce (UnsafeAffineInterval UnsafeIntEmpty _) = UnsafeAffineInterval UnsafeIntEmpty AffineBot
aiReduce (UnsafeAffineInterval _ AffineBot) = UnsafeAffineInterval UnsafeIntEmpty AffineBot
aiReduce (UnsafeAffineInterval iv (Affine 0 c)) =
  let iv' = iv /\ intSingleton c
   in if iv' == UnsafeIntEmpty
        then UnsafeAffineInterval UnsafeIntEmpty AffineBot
        else UnsafeAffineInterval iv' (Affine 0 c)
aiReduce ai = ai

aiConst :: Int -> AffineInterval
aiConst c = UnsafeAffineInterval (intSingleton c) (affineConst c)

aiVar :: Interval -> AffineInterval
aiVar iv = mkAffineInterval iv affineVar

aiAdd :: AffineInterval -> AffineInterval -> AffineInterval
aiAdd a b = mkAffineInterval (intAdd (aiInterval a) (aiInterval b)) (affineAdd (aiAffine a) (aiAffine b))

aiSub :: AffineInterval -> AffineInterval -> AffineInterval
aiSub a b = mkAffineInterval (intSub (aiInterval a) (aiInterval b)) (affineSub (aiAffine a) (aiAffine b))

aiScale :: Int -> AffineInterval -> AffineInterval
aiScale k a = mkAffineInterval (intMulConst k (aiInterval a)) (affineScale k (aiAffine a))

-- | Exact branch refinement of an index domain under @x <= c@, @x < c@, etc.,
-- sound across the entire @Int@ range including 'minBound' and 'maxBound'.
aiRefineLe :: Int -> Interval -> Interval
aiRefineLe c iv = iv /\ UnsafeIntClosed minBound c
{-# INLINE aiRefineLe #-}

aiRefineLt :: Int -> Interval -> Interval
aiRefineLt c iv
  | c == minBound = UnsafeIntEmpty
  | otherwise = iv /\ UnsafeIntClosed minBound (c - 1)
{-# INLINE aiRefineLt #-}

aiRefineGe :: Int -> Interval -> Interval
aiRefineGe c iv = iv /\ UnsafeIntClosed c maxBound
{-# INLINE aiRefineGe #-}

aiRefineGt :: Int -> Interval -> Interval
aiRefineGt c iv
  | c == maxBound = UnsafeIntEmpty
  | otherwise = iv /\ UnsafeIntClosed (c + 1) maxBound
{-# INLINE aiRefineGt #-}

aiRefineEq :: Int -> Interval -> Interval
aiRefineEq c iv = iv /\ intSingleton c
{-# INLINE aiRefineEq #-}

instance Join AffineInterval where
  a \/ b = mkAffineInterval (aiInterval a \/ aiInterval b) (aiAffine a \/ aiAffine b)

instance Lower AffineInterval where
  lowerBound = UnsafeAffineInterval UnsafeIntEmpty AffineBot

instance Meet AffineInterval where
  a /\ b = mkAffineInterval (aiInterval a /\ aiInterval b) (aiAffine a /\ aiAffine b)

instance Upper AffineInterval where
  upperBound = UnsafeAffineInterval UnsafeIntTop AffineTop

instance Widening AffineInterval where
  widen a b = mkAffineInterval (widen (aiInterval a) (aiInterval b)) (widen (aiAffine a) (aiAffine b))

--------------------------------------------------------------------------------
-- 5. Tropical Semirings (Critical Path, Peak Memory, Roofline)
--------------------------------------------------------------------------------

-- | Idempotent semiring @(S, ⊕, ⊗, 0, 1)@ unifying tropical @(max, +)@ and
-- @(min, +)@ algebras.
class TropicalSemiring s where
  tsZero :: s
  tsOne :: s
  tsPlus :: s -> s -> s
  tsMul :: s -> s -> s

-- | Max-plus tropical semiring @(ℝ ∪ {-∞}, max, +)@.
data MaxPlus a
  = NegInf
  | MaxPlus !a
  deriving stock (Eq, Ord, Show, Functor)

instance (Ord a) => Join (MaxPlus a) where
  NegInf \/ y = y
  x \/ NegInf = x
  MaxPlus x \/ MaxPlus y = MaxPlus (max x y)

instance Lower (MaxPlus a) where
  lowerBound = NegInf

instance (Ord a, Num a) => TropicalSemiring (MaxPlus a) where
  tsZero = NegInf
  tsOne = MaxPlus 0
  tsPlus = (\/)
  tsMul = maxPlusAdd

maxPlusZero :: MaxPlus a
maxPlusZero = NegInf

maxPlusOne :: (Num a) => MaxPlus a
maxPlusOne = MaxPlus 0

maxPlusAdd :: (Num a) => MaxPlus a -> MaxPlus a -> MaxPlus a
maxPlusAdd NegInf _ = NegInf
maxPlusAdd _ NegInf = NegInf
maxPlusAdd (MaxPlus x) (MaxPlus y) = MaxPlus (x + y)

-- | Min-plus tropical semiring @(ℝ ∪ {+∞}, min, +)@.
data MinPlus a
  = PosInf
  | MinPlus !a
  deriving stock (Eq, Ord, Show, Functor)

instance (Ord a) => Meet (MinPlus a) where
  PosInf /\ y = y
  x /\ PosInf = x
  MinPlus x /\ MinPlus y = MinPlus (min x y)

instance Upper (MinPlus a) where
  upperBound = PosInf

instance (Ord a, Num a) => TropicalSemiring (MinPlus a) where
  tsZero = PosInf
  tsOne = MinPlus 0
  tsPlus = (/\)
  tsMul = minPlusAdd

minPlusZero :: MinPlus a
minPlusZero = PosInf

minPlusOne :: (Num a) => MinPlus a
minPlusOne = MinPlus 0

minPlusAdd :: (Num a) => MinPlus a -> MinPlus a -> MinPlus a
minPlusAdd PosInf _ = PosInf
minPlusAdd _ PosInf = PosInf
minPlusAdd (MinPlus x) (MinPlus y) = MinPlus (x + y)

--------------------------------------------------------------------------------
-- 6. Compiler Domain Lattices (Sync Hazard & Buffer Residency)
--------------------------------------------------------------------------------

-- | Unified synchronization hazard chain lattice shared across Phase 1 ILP,
-- Phase 2 wavefront packing, and CPU\/CUDA grid sync lowering:
--
-- @SyncIndependent (0) ⊑ SyncThreadLocal (1) ⊑ SyncBarrier (2)@.
data SyncHazard
  = SyncIndependent
  | SyncThreadLocal
  | SyncBarrier
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

instance Join SyncHazard where
  (\/) = max

instance Lower SyncHazard where
  lowerBound = SyncIndependent

instance Meet SyncHazard where
  (/\) = min

instance Upper SyncHazard where
  upperBound = SyncBarrier

instance Widening SyncHazard

syncHazardRank :: SyncHazard -> Int
syncHazardRank SyncIndependent = 0
syncHazardRank SyncThreadLocal = 1
syncHazardRank SyncBarrier = 2
{-# INLINE syncHazardRank #-}

-- | Buffer residency chain lattice for tensor intermediates:
--
-- @ResEliminated ⊑ ResRegFused ⊑ ResDiagonal ⊑ ResScratch ⊑ ResDirectOut@.
data Residency
  = ResEliminated
  | ResRegFused
  | ResDiagonal
  | ResScratch
  | ResDirectOut
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

instance Join Residency where
  (\/) = max

instance Lower Residency where
  lowerBound = ResEliminated

instance Meet Residency where
  (/\) = min

instance Upper Residency where
  upperBound = ResDirectOut

instance Widening Residency

--------------------------------------------------------------------------------
-- 7. Canonical Keys & Provably Acyclic Alias Table (Union-Find)
--------------------------------------------------------------------------------

-- | Lightweight static witness that a key @k@ (such as a Merkle 'Digest') has
-- been canonicalized through an 'AliasTable'.
newtype CanonKey k = CanonKey {unCanonKey :: k}
  deriving stock (Eq, Ord, Show)

-- | Error returned when inserting an alias into an 'AliasTable':
--
-- * 'AliasCycleError': inserting @src -> dst@ would create a cycle (@dst@
--   already resolves to @src@).
-- * 'AliasConflictError': @src@ is already aliased to a different canonical
--   representative @oldDst /= dstC@.
data AliasError k
  = AliasCycleError !k !k
  | AliasConflictError !k !k !k
  deriving stock (Eq, Ord, Show)

-- | Backwards-compatible type synonym for 'AliasError'.
type AliasCycleError = AliasError

-- | Provably acyclic, path-compressed equivalence map from alias keys to
-- canonical representative keys, backed by a reverse-edge index so each
-- 'insertAlias' runs in amortized @O(deg(src) log n)@ instead of @O(n)@ while
-- keeping 'resolveKey' @O(log n)@ single-hop.
data AliasTable k = UnsafeAliasTable
  { atForward :: !(Map.Map k k),
    atReverse :: !(Map.Map k (Set.Set k))
  }
  deriving stock (Show)

instance (Eq k) => Eq (AliasTable k) where
  a == b = atForward a == atForward b

instance (Ord k) => Ord (AliasTable k) where
  compare a b = compare (atForward a) (atForward b)

emptyAliases :: AliasTable k
emptyAliases = UnsafeAliasTable Map.empty Map.empty

resolveKey :: (Ord k) => AliasTable k -> k -> k
resolveKey (UnsafeAliasTable m _) d = Map.findWithDefault d d m
{-# INLINE resolveKey #-}

resolveCanon :: (Ord k) => AliasTable k -> k -> CanonKey k
resolveCanon tbl d = CanonKey (resolveKey tbl d)
{-# INLINE resolveCanon #-}

-- | Insert @src -> dst@ into the 'AliasTable', maintaining full single-hop
-- path compression while distinguishing true cycles ('AliasCycleError') from
-- conflicting re-aliasing ('AliasConflictError'). Self-alias @d -> d@ is a no-op.
insertAlias :: (Ord k) => k -> k -> AliasTable k -> Either (AliasError k) (AliasTable k)
insertAlias src dst tbl@(UnsafeAliasTable fwd rev)
  | src == dst = Right tbl
  | otherwise =
      let dstC = resolveKey tbl dst
       in if src == dstC
            then Left (AliasCycleError src dst)
            else
              let srcC = resolveKey tbl src
               in if srcC == dstC
                    then Right tbl
                    else
                      if srcC /= src
                        then Left (AliasConflictError src srcC dstC)
                        else
                          let pointingToSrc = Map.findWithDefault Set.empty src rev
                              fwd1 =
                                Set.foldl'
                                  (\m k -> Map.insert k dstC m)
                                  (Map.insert src dstC fwd)
                                  pointingToSrc
                              rev1 =
                                Map.insertWith
                                  Set.union
                                  dstC
                                  (Set.insert src pointingToSrc)
                                  (Map.delete src rev)
                           in Right (UnsafeAliasTable fwd1 rev1)

-- | Insert @src -> dst@, silently ignoring cycles/conflicts.
insertAliasOrKeep :: (Ord k) => k -> k -> AliasTable k -> AliasTable k
insertAliasOrKeep src dst tbl =
  case insertAlias src dst tbl of
    Right tbl' -> tbl'
    Left _ -> tbl

-- | Merge two 'AliasTable's, rejecting any cycle or conflicting target.
unionAliases :: (Ord k) => AliasTable k -> AliasTable k -> Either (AliasError k) (AliasTable k)
unionAliases (UnsafeAliasTable m1 _) tbl2 =
  foldl'
    (\acc (k, v) -> acc >>= insertAlias k v)
    (Right tbl2)
    (Map.toList m1)

-- | Validate and path-compress a legacy @Map k k@ into an 'AliasTable'.
aliasFromMapChecked :: (Ord k) => Map.Map k k -> Either (AliasError k) (AliasTable k)
aliasFromMapChecked raw =
  foldl'
    (\acc (k, v) -> acc >>= insertAlias k v)
    (Right emptyAliases)
    (Map.toList raw)

aliasToMap :: AliasTable k -> Map.Map k k
aliasToMap (UnsafeAliasTable m _) = m

aliasMember :: (Ord k) => k -> AliasTable k -> Bool
aliasMember d (UnsafeAliasTable m _) = Map.member d m

aliasSize :: AliasTable k -> Int
aliasSize (UnsafeAliasTable m _) = Map.size m

aliasKeys :: AliasTable k -> [k]
aliasKeys (UnsafeAliasTable m _) = Map.keys m
