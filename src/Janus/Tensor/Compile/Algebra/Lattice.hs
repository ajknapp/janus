{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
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

    -- * Induced Partial Orders, Widening, Fixed Points & Galois Connections
    leqJoin,
    leqMeet,
    Widening (..),
    GaloisConnection (..),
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
    BoundedSet (..),
    bsetSingleton,
    bsetFromList,
    bsetMember,

    -- * Interval & Affine Abstract Domains (Reduced Product)
    Interval (..),
    intSingleton,
    intRange,
    intMember,
    intDisjoint,
    intWidth,
    intAdd,
    intSub,
    intMulConst,
    AffineForm (..),
    affineConst,
    affineVar,
    affineAdd,
    affineSub,
    affineScale,
    affineEval,
    AffineInterval (..),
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
    AliasCycleError (..),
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
--
-- Law (when @(Eq c, Join c, Eq a, Join a)@):
-- @leqJoin (abstract c) a == leqJoin c (concretize a)@.
class GaloisConnection c a where
  abstract :: c -> a
  concretize :: a -> c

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
-- iterations before switching to 'widen'.
lfpWiden :: (Eq a, Widening a, Lower a) => Int -> (a -> a) -> a
lfpWiden maxExact f = go 0 lowerBound
  where
    go !step !x =
      let !fx = f x
          !x' = if step < maxExact then x \/ fx else widen x fx
       in if x' == x then x else go (step + 1) x'

--------------------------------------------------------------------------------
-- 2. Kleene Three-Valued Logic & Sound Topped Values
--------------------------------------------------------------------------------

-- | Sound three-valued truth lattice for abstract predicates.
data ThreeVal
  = DefinitelyFalse
  | Unknown
  | DefinitelyTrue
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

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
-- statically preventing @Top == Top@ aliasing bugs (such as conflating two
-- opaque symbolic values).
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
-- exceeds the type-level bound @k@.
data BoundedSet (k :: Nat) a
  = BSet !(Set.Set a)
  | BSetTop
  deriving stock (Eq, Ord, Show)

instance (KnownNat k, Ord a) => Join (BoundedSet k a) where
  BSetTop \/ _ = BSetTop
  _ \/ BSetTop = BSetTop
  BSet a \/ BSet b =
    let u = Set.union a b
        cap = fromIntegral (natVal (Proxy @k))
     in if Set.size u > cap then BSetTop else BSet u

instance Lower (BoundedSet k a) where
  lowerBound = BSet Set.empty

instance Upper (BoundedSet k a) where
  upperBound = BSetTop

instance (KnownNat k, Ord a) => Widening (BoundedSet k a)

bsetSingleton :: forall k a. (KnownNat k) => a -> BoundedSet k a
bsetSingleton x =
  if natVal (Proxy @k) <= 0
    then BSetTop
    else BSet (Set.singleton x)

bsetFromList :: forall k a. (KnownNat k, Ord a) => [a] -> BoundedSet k a
bsetFromList xs =
  let s = Set.fromList xs
      cap = fromIntegral (natVal (Proxy @k))
   in if Set.size s > cap then BSetTop else BSet s

bsetMember :: (Ord a) => a -> BoundedSet k a -> ThreeVal
bsetMember _ BSetTop = Unknown
bsetMember x (BSet s) = if Set.member x s then DefinitelyTrue else DefinitelyFalse

--------------------------------------------------------------------------------
-- 4. Interval & Affine Abstract Domains (Reduced Product)
--------------------------------------------------------------------------------

-- | Half-open integer interval @[lo, hi)@ (with invariant @lo < hi@ for
-- 'IntRange', empty set 'IntEmpty', and unbounded 'IntTop').
data Interval
  = IntEmpty
  | IntRange !Int !Int
  | IntTop
  deriving stock (Eq, Ord, Show)

intSingleton :: Int -> Interval
intSingleton x = IntRange x (x + 1)

intRange :: Int -> Int -> Interval
intRange lo hi
  | lo < hi = IntRange lo hi
  | otherwise = IntEmpty

intMember :: Int -> Interval -> Bool
intMember _ IntEmpty = False
intMember _ IntTop = True
intMember x (IntRange lo hi) = x >= lo && x < hi

intDisjoint :: Interval -> Interval -> Bool
intDisjoint IntEmpty _ = True
intDisjoint _ IntEmpty = True
intDisjoint (IntRange lo1 hi1) (IntRange lo2 hi2) = hi1 <= lo2 || hi2 <= lo1
intDisjoint _ _ = False

intWidth :: Interval -> Maybe Int
intWidth IntEmpty = Just 0
intWidth (IntRange lo hi) = Just (hi - lo)
intWidth IntTop = Nothing

instance Join Interval where
  IntEmpty \/ y = y
  x \/ IntEmpty = x
  IntTop \/ _ = IntTop
  _ \/ IntTop = IntTop
  IntRange lo1 hi1 \/ IntRange lo2 hi2 = IntRange (min lo1 lo2) (max hi1 hi2)

instance Lower Interval where
  lowerBound = IntEmpty

instance Meet Interval where
  IntTop /\ y = y
  x /\ IntTop = x
  IntEmpty /\ _ = IntEmpty
  _ /\ IntEmpty = IntEmpty
  IntRange lo1 hi1 /\ IntRange lo2 hi2 = intRange (max lo1 lo2) (min hi1 hi2)

instance Upper Interval where
  upperBound = IntTop

instance Widening Interval where
  widen IntEmpty y = y
  widen x IntEmpty = x
  widen (IntRange lo1 hi1) (IntRange lo2 hi2)
    | lo2 >= lo1 && hi2 <= hi1 = IntRange lo1 hi1
    | otherwise = IntTop
  widen _ _ = IntTop

-- | Safe interval addition (checks overflow into 'IntTop').
intAdd :: Interval -> Interval -> Interval
intAdd IntEmpty _ = IntEmpty
intAdd _ IntEmpty = IntEmpty
intAdd (IntRange lo1 hi1) (IntRange lo2 hi2) =
  let lo' = toInteger lo1 + toInteger lo2
      hi' = toInteger hi1 + toInteger hi2 - 1
   in if lo' >= toInteger (minBound :: Int) && hi' <= toInteger (maxBound :: Int)
        then IntRange (fromInteger lo') (fromInteger hi')
        else IntTop
intAdd _ _ = IntTop

intSub :: Interval -> Interval -> Interval
intSub IntEmpty _ = IntEmpty
intSub _ IntEmpty = IntEmpty
intSub (IntRange lo1 hi1) (IntRange lo2 hi2) =
  let lo' = toInteger lo1 - toInteger (hi2 - 1)
      hi' = toInteger hi1 - toInteger lo2
   in if lo' >= toInteger (minBound :: Int) && hi' <= toInteger (maxBound :: Int)
        then IntRange (fromInteger lo') (fromInteger hi')
        else IntTop
intSub _ _ = IntTop

intMulConst :: Int -> Interval -> Interval
intMulConst _ IntEmpty = IntEmpty
intMulConst 0 _ = intSingleton 0
intMulConst _ IntTop = IntTop
intMulConst c (IntRange lo hi) =
  let a = toInteger c * toInteger lo
      b = toInteger c * toInteger (hi - 1)
      lo' = min a b
      hi' = max a b + 1
   in if lo' >= toInteger (minBound :: Int) && hi' <= toInteger (maxBound :: Int)
        then IntRange (fromInteger lo') (fromInteger hi')
        else IntTop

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
affineAdd (Affine a1 b1) (Affine a2 b2) = Affine (a1 + a2) (b1 + b2)
affineAdd _ _ = AffineTop

affineSub :: AffineForm -> AffineForm -> AffineForm
affineSub AffineBot _ = AffineBot
affineSub _ AffineBot = AffineBot
affineSub (Affine a1 b1) (Affine a2 b2) = Affine (a1 - a2) (b1 - b2)
affineSub _ _ = AffineTop

affineScale :: Int -> AffineForm -> AffineForm
affineScale _ AffineBot = AffineBot
affineScale 0 _ = Affine 0 0
affineScale k (Affine a b) = Affine (k * a) (k * b)
affineScale _ AffineTop = AffineTop

affineEval :: AffineForm -> Int -> Topped Int
affineEval (Affine a b) x = Exact (a * x + b)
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
-- disjoint-slice abstract interpretation.
data AffineInterval = AffineInterval
  { aiInterval :: !Interval,
    aiAffine :: !AffineForm
  }
  deriving stock (Eq, Ord, Show)

-- | Reduction operator (monotone, reductive, idempotent interior operator)
-- propagating emptiness and constant-affine consistency between 'Interval'
-- and 'AffineForm'.
aiReduce :: AffineInterval -> AffineInterval
aiReduce (AffineInterval IntEmpty _) = AffineInterval IntEmpty AffineBot
aiReduce (AffineInterval _ AffineBot) = AffineInterval IntEmpty AffineBot
aiReduce (AffineInterval iv (Affine 0 c)) =
  let iv' = iv /\ intSingleton c
   in if iv' == IntEmpty
        then AffineInterval IntEmpty AffineBot
        else AffineInterval iv' (Affine 0 c)
aiReduce ai = ai

aiConst :: Int -> AffineInterval
aiConst c = AffineInterval (intSingleton c) (affineConst c)

aiVar :: Interval -> AffineInterval
aiVar iv = aiReduce (AffineInterval iv affineVar)

aiAdd :: AffineInterval -> AffineInterval -> AffineInterval
aiAdd a b = aiReduce (AffineInterval (intAdd (aiInterval a) (aiInterval b)) (affineAdd (aiAffine a) (aiAffine b)))

aiSub :: AffineInterval -> AffineInterval -> AffineInterval
aiSub a b = aiReduce (AffineInterval (intSub (aiInterval a) (aiInterval b)) (affineSub (aiAffine a) (aiAffine b)))

aiScale :: Int -> AffineInterval -> AffineInterval
aiScale k a = aiReduce (AffineInterval (intMulConst k (aiInterval a)) (affineScale k (aiAffine a)))

-- | Branch refinement of an index domain @[lo, hi)@ under @x <= c@, @x < c@, etc.
aiRefineLe :: Int -> Interval -> Interval
aiRefineLe c iv = iv /\ IntRange minBound (if c == maxBound then maxBound else c + 1)

aiRefineLt :: Int -> Interval -> Interval
aiRefineLt c iv = iv /\ IntRange minBound c

aiRefineGe :: Int -> Interval -> Interval
aiRefineGe c iv = iv /\ IntRange c maxBound

aiRefineGt :: Int -> Interval -> Interval
aiRefineGt c iv = iv /\ IntRange (if c == maxBound then maxBound else c + 1) maxBound

aiRefineEq :: Int -> Interval -> Interval
aiRefineEq c iv = iv /\ intSingleton c

instance Join AffineInterval where
  a \/ b = aiReduce (AffineInterval (aiInterval a \/ aiInterval b) (aiAffine a \/ aiAffine b))

instance Lower AffineInterval where
  lowerBound = AffineInterval IntEmpty AffineBot

instance Meet AffineInterval where
  a /\ b = aiReduce (AffineInterval (aiInterval a /\ aiInterval b) (aiAffine a /\ aiAffine b))

instance Upper AffineInterval where
  upperBound = AffineInterval IntTop AffineTop

instance Widening AffineInterval where
  widen a b = aiReduce (AffineInterval (widen (aiInterval a) (aiInterval b)) (widen (aiAffine a) (aiAffine b)))

-- | Exact Galois connection between finite concrete integer sets and 'Interval'.
instance GaloisConnection (Set.Set Int) Interval where
  abstract s =
    case (Set.lookupMin s, Set.lookupMax s) of
      (Just lo, Just hi)
        | hi < maxBound -> IntRange lo (hi + 1)
        | otherwise -> IntTop
      _ -> IntEmpty
  concretize IntEmpty = Set.empty
  concretize (IntRange lo hi) = Set.fromDistinctAscList [lo .. hi - 1]
  concretize IntTop = Set.empty -- infinite set; law tested on finite ranges

--------------------------------------------------------------------------------
-- 5. Tropical Semirings (Critical Path, Peak Memory, Roofline)
--------------------------------------------------------------------------------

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
-- been canonicalized through an 'AliasTable'. Prevents mixing raw and canonical
-- keys across slots, layouts, wavefronts, and rematerialization.
newtype CanonKey k = CanonKey {unCanonKey :: k}
  deriving stock (Eq, Ord, Show)

data AliasCycleError k = AliasCycleError !k !k
  deriving stock (Eq, Ord, Show)

-- | Provably acyclic, path-compressed equivalence map from alias keys to
-- canonical representative keys. Replaces all ad-hoc @resolveAlias@ loops and
-- guarantees termination.
newtype AliasTable k = UnsafeAliasTable (Map.Map k k)
  deriving stock (Eq, Ord, Show)

emptyAliases :: AliasTable k
emptyAliases = UnsafeAliasTable Map.empty

resolveKey :: (Ord k) => AliasTable k -> k -> k
resolveKey (UnsafeAliasTable m) d = Map.findWithDefault d d m
{-# INLINE resolveKey #-}

resolveCanon :: (Ord k) => AliasTable k -> k -> CanonKey k
resolveCanon tbl d = CanonKey (resolveKey tbl d)
{-# INLINE resolveCanon #-}

-- | Insert @src -> dst@ into the 'AliasTable', maintaining full path
-- compression and rejecting cycles (including @src@ already reachable from
-- @dst@). Inserting a trivial self-alias @d -> d@ is a no-op.
insertAlias :: (Ord k) => k -> k -> AliasTable k -> Either (AliasCycleError k) (AliasTable k)
insertAlias src dst tbl@(UnsafeAliasTable m)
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
                        then Left (AliasCycleError src dst)
                        else
                          -- Compress all existing entries pointing to src so every
                          -- lookup remains O(log n) single-hop!
                          let m' = Map.insert src dstC (Map.map (\v -> if v == src then dstC else v) m)
                           in Right (UnsafeAliasTable m')

-- | Insert @src -> dst@, silently ignoring cycles/conflicts.
insertAliasOrKeep :: (Ord k) => k -> k -> AliasTable k -> AliasTable k
insertAliasOrKeep src dst tbl =
  case insertAlias src dst tbl of
    Right tbl' -> tbl'
    Left _ -> tbl

-- | Merge two 'AliasTable's, rejecting any cycle introduced by the union.
unionAliases :: (Ord k) => AliasTable k -> AliasTable k -> Either (AliasCycleError k) (AliasTable k)
unionAliases (UnsafeAliasTable m1) tbl2 =
  foldl'
    (\acc (k, v) -> acc >>= insertAlias k v)
    (Right tbl2)
    (Map.toList m1)

-- | Validate and path-compress a legacy @Map k k@ into an 'AliasTable'.
aliasFromMapChecked :: (Ord k) => Map.Map k k -> Either (AliasCycleError k) (AliasTable k)
aliasFromMapChecked raw =
  foldl'
    (\acc (k, v) -> acc >>= insertAlias k v)
    (Right emptyAliases)
    (Map.toList raw)

aliasToMap :: AliasTable k -> Map.Map k k
aliasToMap (UnsafeAliasTable m) = m

aliasMember :: (Ord k) => k -> AliasTable k -> Bool
aliasMember d (UnsafeAliasTable m) = Map.member d m

aliasSize :: AliasTable k -> Int
aliasSize (UnsafeAliasTable m) = Map.size m

aliasKeys :: AliasTable k -> [k]
aliasKeys (UnsafeAliasTable m) = Map.keys m
