{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

-- | Statically typed capture-avoiding variable binding & scoping kernel for
-- @Janus.Tensor@, modeled after Maclaurin, Radul, & Paszke,
-- /The Foil: Capture-Avoiding Substitution With No Sharp Edges/
-- (arXiv:2210.04729) and Oleg Kiselyov's /Lightweight Static Guarantees/.
--
-- All variable namespaces ('IxR', 'ScR', 'RefR', 'MTabR') are statically
-- distinguished by role and indexed by a phantom scope @n :: S@. Unexported
-- constructors ensure that:
--
-- 1. Every 'Name r n' is guaranteed to be in scope @n@.
-- 2. Closed IR terms have static type @f VoidS@ (zero free variables).
-- 3. 'sink' is O(1) ('unsafeCoerce') and statically sound via 'DExt'.
-- 4. Fresh binders can only be created via 'withFresh' / 'withRefreshed',
--    statically preventing variable capture and namespace collisions.
module Janus.Tensor.Foil
  ( -- * Scope Kind & Variable Roles
    S (..),
    VarRole (..),

    -- * Scoped Names & Binders (Opaque Trusted Kernel)
    Name,
    nameId,
    eqName,
    NameBinder (Binder),
    nameOf,
    binderId,
    binderExt,
    withBinder,

    -- * Scopes & Distinctness / Extension Witnesses
    Scope,
    scopeNext,
    emptyScope,
    extendScope,
    extendScopeTo,
    advanceScopeCounter,
    Distinct,
    DistinctEvidence (..),
    DExt,
    ExtEvidence (..),
    dExtRefl,
    dExtTrans,
    dExtFromVoid,
    withDistinctExt,

    -- * Safe Fresh Binder Allocation
    withFresh,
    withFresh2,
    withRefreshed,
    withRefreshedList,
    withOpenedScope,
    unsafeFreshBinderIn,
    unsafeAdvanceScope,

    -- * Zero-Cost Scope Sinking (`Sinkable`)
    Sinkable (..),
    sink,
    sinkClosed,
    sinkName,
    sinkNameClosed,
    sinkScope,

    -- * Role- and Scope-Indexed Maps & Sets
    NameMap,
    nmEmpty,
    nmSingleton,
    nmInsert,
    nmInsertWith,
    nmDelete,
    nmLookup,
    nmMember,
    nmNotMember,
    nmUnion,
    nmNull,
    nmSize,
    nmMap,
    nmKeys,
    nmElems,
    nmToList,
    nmFromList,
    nmSink,
    nmRestrictToScope,
    NameSet,
    nsEmpty,
    nsSingleton,
    nsInsert,
    nsDelete,
    nsUnbind,
    nsMember,
    nsUnion,
    nsIntersection,
    nsDisjoint,
    nsNull,
    nsSize,
    nsToList,
    nsFromList,
    nsSink,

    -- * HOAS Scope Memoization & Trusted Closure Boundary
    memoScope,
    mkHOASName,
    unsafeCloseIfEmpty,
    unsafeCoerceBinderScope,
    unsafeNameInScope,
    unsafeBinderAtId,
  )
where

import Data.Bits (shiftL, shiftR, testBit, (.|.))
import Data.Constraint (Dict (..))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.Semilattice.Join (Join (..))
import Data.Semilattice.Lower (Lower (..))
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Scope Kind, Variable Roles, Names & Binders
--------------------------------------------------------------------------------

-- | Promoted scope kind. 'VoidS' denotes the empty (closed) scope.
data S = VoidS

-- | Statically separated variable namespaces across @Janus.Tensor@ IR.
data VarRole
  = -- | Loop / table index variables ('RIxVar').
    IxR
  | -- | Scalar let / scan / monoid variables ('EScalarVar').
    ScR
  | -- | Locally mutable 'TensorST' scalar references ('EReadSTRef', 'STNewRef').
    RefR
  | -- | Locally mutable 'TensorST' tables ('EReadMTab', 'STNewMTab').
    MTabR

-- | A variable of role @r@ guaranteed to be in scope @n@.
newtype Name (r :: VarRole) (n :: S) = UnsafeName {nameId :: Int}
  deriving stock (Eq, Ord, Show)

type role Name nominal nominal

eqName :: Name r n -> Name r n -> Bool
eqName (UnsafeName a) (UnsafeName b) = a == b
{-# INLINE eqName #-}

-- | Witness that scope @n@ has distinct fresh names (every name in @n@ has
-- @nameId < scopeNext@).
class Distinct (n :: S)

instance Distinct VoidS

data DistinctEvidence (n :: S) where
  Distinct :: (Distinct n) => DistinctEvidence n

-- | Witness that scope @l@ extends scope @n@ (every name valid in @n@ is valid
-- in @l@ with the same 'nameId').
class DExt (n :: S) (l :: S)

instance DExt VoidS VoidS

data ExtEvidence (n :: S) (l :: S) where
  Ext :: (DExt n l) => ExtEvidence n l

-- Internal dictionary-transport helpers using real 'Data.Constraint.Dict'
-- values (100% GHC-core-safe across optimization levels, never exported).
withForgedDistinct :: forall (n :: S) r. ((Distinct n) => r) -> r
withForgedDistinct f =
  case unsafeCoerce (Dict @(Distinct VoidS)) :: Dict (Distinct n) of
    Dict -> f
{-# INLINE withForgedDistinct #-}

withForgedDExt :: forall (n :: S) (l :: S) r. ((DExt n l) => r) -> r
withForgedDExt f =
  case unsafeCoerce (Dict @(DExt VoidS VoidS)) :: Dict (DExt n l) of
    Dict -> f
{-# INLINE withForgedDExt #-}

dExtRefl :: forall n. ExtEvidence n n
dExtRefl = withForgedDExt @n @n Ext
{-# INLINE dExtRefl #-}

dExtTrans :: forall n m l. ExtEvidence n m -> ExtEvidence m l -> ExtEvidence n l
dExtTrans Ext Ext = withForgedDExt @n @l Ext
{-# INLINE dExtTrans #-}

dExtFromVoid :: forall n. ExtEvidence VoidS n
dExtFromVoid = withForgedDExt @VoidS @n Ext
{-# INLINE dExtFromVoid #-}

withDistinctExt :: forall n l r. (Distinct n) => ExtEvidence n l -> ((Distinct l) => r) -> r
withDistinctExt Ext = withForgedDistinct @l
{-# INLINE withDistinctExt #-}

-- | Binder introducing a fresh name of role @r@ transitioning from scope @n@
-- to extended scope @l@. Carries @DExt n l@ evidence so pattern matching
-- brings sinking into scope automatically.
data NameBinder (r :: VarRole) (n :: S) (l :: S) where
  UnsafeNameBinder :: (DExt n l) => !(Name r l) -> NameBinder r n l

type role NameBinder nominal nominal nominal

-- | Read-only pattern synonym exposing the bound 'Name' and bringing 'DExt'
-- into scope without allowing callers to forge arbitrary binders.
pattern Binder :: () => (DExt n l) => Name r l -> NameBinder r n l
pattern Binder v <- UnsafeNameBinder v

{-# COMPLETE Binder #-}

nameOf :: NameBinder r n l -> Name r l
nameOf (UnsafeNameBinder v) = v
{-# INLINE nameOf #-}

binderId :: NameBinder r n l -> Int
binderId (UnsafeNameBinder (UnsafeName i)) = i
{-# INLINE binderId #-}

binderExt :: NameBinder r n l -> ExtEvidence n l
binderExt (UnsafeNameBinder _) = Ext
{-# INLINE binderExt #-}

withBinder :: NameBinder r n l -> ((DExt n l) => Name r l -> a) -> a
withBinder (UnsafeNameBinder v) k = k v
{-# INLINE withBinder #-}

--------------------------------------------------------------------------------
-- 2. Scopes & Fresh Allocation
--------------------------------------------------------------------------------

-- | Runtime scope counter for scope @n@. Because every name allocated from a
-- 'Scope' gets a strictly increasing integer ID, 'Scope' is a single strict
-- 'Int' — O(1) allocation, zero set scanning, and directly memoizable by
-- 'memoScope'.
newtype Scope (n :: S) = UnsafeScope {scopeNext :: Int}
  deriving stock (Eq, Ord, Show)

type role Scope nominal

emptyScope :: Scope VoidS
emptyScope = UnsafeScope 0
{-# INLINE emptyScope #-}

extendScope :: Scope n -> NameBinder r n l -> Scope l
extendScope (UnsafeScope s) (UnsafeNameBinder (UnsafeName v)) = UnsafeScope (max s (v + 1))
{-# INLINE extendScope #-}

-- | Advance a scope past a known maximum ID (e.g., when entering an existing
-- AST whose binders were allocated from another scope).
extendScopeTo :: forall n a. Scope n -> Int -> (forall l. (Distinct l, DExt n l) => Scope l -> a) -> a
extendScopeTo (UnsafeScope s) hi k =
  withForgedDistinct @VoidS $
    withForgedDExt @n @VoidS $
      k @VoidS (UnsafeScope (max s hi))
{-# INLINE extendScopeTo #-}

-- | Advance the fresh-name counter of a 'Scope' to at least @hi@ without
-- changing the type-level scope @n@ (reserving IDs allocated in sibling
-- sub-scopes so subsequent 'withFresh' calls stay strictly disjoint).
advanceScopeCounter :: Scope n -> Int -> Scope n
advanceScopeCounter (UnsafeScope s) hi = UnsafeScope (max s hi)
{-# INLINE advanceScopeCounter #-}

-- | Allocate a single fresh binder in scope @n@, yielding extended distinct
-- scope @l@.
withFresh ::
  forall r n a.
  (Distinct n) =>
  Scope n ->
  (forall l. (Distinct l, DExt n l) => NameBinder r n l -> Scope l -> a) ->
  a
withFresh (UnsafeScope s) k =
  withForgedDistinct @VoidS $
    withForgedDExt @n @VoidS $
      k @VoidS (UnsafeNameBinder (UnsafeName s)) (UnsafeScope (s + 1))
{-# INLINE withFresh #-}

-- | Allocate two fresh binders sequentially.
withFresh2 ::
  forall r1 r2 n a.
  (Distinct n) =>
  Scope n ->
  (forall l1 l2. (Distinct l1, Distinct l2, DExt n l1, DExt l1 l2) => NameBinder r1 n l1 -> NameBinder r2 l1 l2 -> Scope l2 -> a) ->
  a
withFresh2 sc k =
  withFresh sc $ \b1 sc1 ->
    withFresh sc1 $ \b2 sc2 ->
      k b1 b2 sc2
{-# INLINE withFresh2 #-}

-- | Refresh a binder (from any source scope @i@) into a fresh binder in target
-- scope @o@ (capture-avoiding by construction).
withRefreshed ::
  forall r i o a.
  (Distinct o) =>
  Scope o ->
  Name r i ->
  (forall l. (Distinct l, DExt o l) => NameBinder r o l -> Scope l -> a) ->
  a
withRefreshed sc _ k = withFresh sc k
{-# INLINE withRefreshed #-}

-- | Refresh a list of names from scope @i@ into a single extended scope @l@,
-- returning the pairing @(oldName, newName)@ alongside the extended scope.
withRefreshedList ::
  forall r i o a.
  (Distinct o) =>
  Scope o ->
  [Name r i] ->
  (forall l. (Distinct l, DExt o l) => [(Name r i, Name r l)] -> Scope l -> a) ->
  a
withRefreshedList (UnsafeScope s0) names k =
  let go !s [] = (s, [])
      go !s (nm : rest) =
        let (s', ps) = go (s + 1) rest
         in (s', (nm, UnsafeName s) : ps)
      (sEnd, pairs) = go s0 names
   in withForgedDistinct @VoidS $
        withForgedDExt @o @VoidS $
          k @VoidS pairs (UnsafeScope sEnd)

-- | Open a fresh block scope @l@ extending @n@ (used by 'STProgram' to scope
-- local 'RefR'/'MTabR' declarations).
withOpenedScope ::
  forall n a.
  (Distinct n) =>
  Scope n ->
  (forall l. (Distinct l, DExt n l) => Scope l -> a) ->
  a
withOpenedScope (UnsafeScope s) k =
  withForgedDistinct @VoidS $
    withForgedDExt @n @VoidS $
      k @VoidS (UnsafeScope s)
{-# INLINE withOpenedScope #-}

-- | Allocate a fresh name of role @r@ inside an already-opened mutable block
-- scope (e.g., when lowering 'TensorST' statements into an 'STProgram' scope).
unsafeFreshBinderIn :: Scope l -> (Name r l, Scope l)
unsafeFreshBinderIn (UnsafeScope s) = (UnsafeName s, UnsafeScope (s + 1))
{-# INLINE unsafeFreshBinderIn #-}

-- | Advance the monotonic counter of @Scope l@ past a child block's final
-- counter so nested ST ref\/var allocations never reuse IDs.
unsafeAdvanceScope :: Scope l -> Int -> Scope l
unsafeAdvanceScope (UnsafeScope s) hi = UnsafeScope (max s hi)
{-# INLINE unsafeAdvanceScope #-}

-- | Weaken a 'Scope' into an extending scope @l@.
sinkScope :: (DExt n l) => Scope n -> Scope l
sinkScope (UnsafeScope s) = UnsafeScope s
{-# INLINE sinkScope #-}

--------------------------------------------------------------------------------
-- 3. Zero-Cost Scope Sinking (`Sinkable`)
--------------------------------------------------------------------------------

-- | Scope-indexed terms that can be weakened into any extended scope in O(1).
class Sinkable (f :: S -> K.Type) where
  sinkabilityProof :: (forall r. Name r n -> Name r l) -> f n -> f l

instance Sinkable (Name r) where
  sinkabilityProof f = f

sink :: forall f n l. (Sinkable f, DExt n l) => f n -> f l
sink = unsafeCoerce
{-# INLINE sink #-}

sinkClosed :: forall f n. (Sinkable f) => f VoidS -> f n
sinkClosed = unsafeCoerce
{-# INLINE sinkClosed #-}

sinkName :: forall r n l. (DExt n l) => Name r n -> Name r l
sinkName = unsafeCoerce
{-# INLINE sinkName #-}

sinkNameClosed :: forall r n. Name r VoidS -> Name r n
sinkNameClosed = unsafeCoerce
{-# INLINE sinkNameClosed #-}

--------------------------------------------------------------------------------
-- 4. Role- & Scope-Indexed Maps and Sets
--------------------------------------------------------------------------------

newtype NameMap (r :: VarRole) (n :: S) v = UnsafeNameMap (IM.IntMap v)
  deriving stock (Eq, Ord, Show, Functor)

type role NameMap nominal nominal representational

nmEmpty :: NameMap r n v
nmEmpty = UnsafeNameMap IM.empty
{-# INLINE nmEmpty #-}

nmSingleton :: Name r n -> v -> NameMap r n v
nmSingleton (UnsafeName k) v = UnsafeNameMap (IM.singleton k v)
{-# INLINE nmSingleton #-}

nmInsert :: Name r n -> v -> NameMap r n v -> NameMap r n v
nmInsert (UnsafeName k) v (UnsafeNameMap m) = UnsafeNameMap (IM.insert k v m)
{-# INLINE nmInsert #-}

nmInsertWith :: (v -> v -> v) -> Name r n -> v -> NameMap r n v -> NameMap r n v
nmInsertWith f (UnsafeName k) v (UnsafeNameMap m) = UnsafeNameMap (IM.insertWith f k v m)
{-# INLINE nmInsertWith #-}

nmDelete :: Name r n -> NameMap r n v -> NameMap r n v
nmDelete (UnsafeName k) (UnsafeNameMap m) = UnsafeNameMap (IM.delete k m)
{-# INLINE nmDelete #-}

nmLookup :: Name r n -> NameMap r n v -> Maybe v
nmLookup (UnsafeName k) (UnsafeNameMap m) = IM.lookup k m
{-# INLINE nmLookup #-}

nmMember :: Name r n -> NameMap r n v -> Bool
nmMember (UnsafeName k) (UnsafeNameMap m) = IM.member k m
{-# INLINE nmMember #-}

nmNotMember :: Name r n -> NameMap r n v -> Bool
nmNotMember (UnsafeName k) (UnsafeNameMap m) = IM.notMember k m
{-# INLINE nmNotMember #-}

nmUnion :: NameMap r n v -> NameMap r n v -> NameMap r n v
nmUnion (UnsafeNameMap a) (UnsafeNameMap b) = UnsafeNameMap (IM.union a b)
{-# INLINE nmUnion #-}

nmNull :: NameMap r n v -> Bool
nmNull (UnsafeNameMap m) = IM.null m
{-# INLINE nmNull #-}

nmSize :: NameMap r n v -> Int
nmSize (UnsafeNameMap m) = IM.size m
{-# INLINE nmSize #-}

nmMap :: (a -> b) -> NameMap r n a -> NameMap r n b
nmMap f (UnsafeNameMap m) = UnsafeNameMap (IM.map f m)
{-# INLINE nmMap #-}

nmKeys :: NameMap r n v -> [Name r n]
nmKeys (UnsafeNameMap m) = map UnsafeName (IM.keys m)
{-# INLINE nmKeys #-}

nmElems :: NameMap r n v -> [v]
nmElems (UnsafeNameMap m) = IM.elems m
{-# INLINE nmElems #-}

nmToList :: NameMap r n v -> [(Name r n, v)]
nmToList (UnsafeNameMap m) = [(UnsafeName k, v) | (k, v) <- IM.toList m]
{-# INLINE nmToList #-}

nmFromList :: [(Name r n, v)] -> NameMap r n v
nmFromList kvs = UnsafeNameMap (IM.fromList [(k, v) | (UnsafeName k, v) <- kvs])
{-# INLINE nmFromList #-}

nmSink :: (DExt n l) => NameMap r n v -> NameMap r l v
nmSink = unsafeCoerce
{-# INLINE nmSink #-}

nmRestrictToScope :: NameBinder r n l -> NameMap r l v -> NameMap r n v
nmRestrictToScope (UnsafeNameBinder (UnsafeName k)) (UnsafeNameMap m) =
  UnsafeNameMap (IM.delete k m)
{-# INLINE nmRestrictToScope #-}

newtype NameSet (r :: VarRole) (n :: S) = UnsafeNameSet IS.IntSet
  deriving stock (Eq, Ord, Show)

type role NameSet nominal nominal

instance Join (NameSet r n) where
  UnsafeNameSet a \/ UnsafeNameSet b = UnsafeNameSet (IS.union a b)

instance Lower (NameSet r n) where
  lowerBound = UnsafeNameSet IS.empty

nsEmpty :: NameSet r n
nsEmpty = UnsafeNameSet IS.empty
{-# INLINE nsEmpty #-}

nsSingleton :: Name r n -> NameSet r n
nsSingleton (UnsafeName k) = UnsafeNameSet (IS.singleton k)
{-# INLINE nsSingleton #-}

nsInsert :: Name r n -> NameSet r n -> NameSet r n
nsInsert (UnsafeName k) (UnsafeNameSet s) = UnsafeNameSet (IS.insert k s)
{-# INLINE nsInsert #-}

nsDelete :: Name r n -> NameSet r n -> NameSet r n
nsDelete (UnsafeName k) (UnsafeNameSet s) = UnsafeNameSet (IS.delete k s)
{-# INLINE nsDelete #-}

-- | Remove a bound variable @NameBinder r n l@ from a free-variable set in
-- scope @l@, safely narrowing the set back to outer scope @n@.
nsUnbind :: NameBinder r n l -> NameSet r l -> NameSet r n
nsUnbind (UnsafeNameBinder (UnsafeName k)) (UnsafeNameSet s) =
  UnsafeNameSet (IS.delete k s)
{-# INLINE nsUnbind #-}

nsMember :: Name r n -> NameSet r n -> Bool
nsMember (UnsafeName k) (UnsafeNameSet s) = IS.member k s
{-# INLINE nsMember #-}

nsUnion :: NameSet r n -> NameSet r n -> NameSet r n
nsUnion (UnsafeNameSet a) (UnsafeNameSet b) = UnsafeNameSet (IS.union a b)
{-# INLINE nsUnion #-}

nsIntersection :: NameSet r n -> NameSet r n -> NameSet r n
nsIntersection (UnsafeNameSet a) (UnsafeNameSet b) = UnsafeNameSet (IS.intersection a b)
{-# INLINE nsIntersection #-}

nsDisjoint :: NameSet r n -> NameSet r n -> Bool
nsDisjoint (UnsafeNameSet a) (UnsafeNameSet b) = IS.disjoint a b
{-# INLINE nsDisjoint #-}

nsNull :: NameSet r n -> Bool
nsNull (UnsafeNameSet s) = IS.null s
{-# INLINE nsNull #-}

nsSize :: NameSet r n -> Int
nsSize (UnsafeNameSet s) = IS.size s
{-# INLINE nsSize #-}

nsToList :: NameSet r n -> [Name r n]
nsToList (UnsafeNameSet s) = map UnsafeName (IS.toList s)
{-# INLINE nsToList #-}

nsFromList :: [Name r n] -> NameSet r n
nsFromList vs = UnsafeNameSet (IS.fromList [k | UnsafeName k <- vs])
{-# INLINE nsFromList #-}

nsSink :: (DExt n l) => NameSet r n -> NameSet r l
nsSink = unsafeCoerce
{-# INLINE nsSink #-}

--------------------------------------------------------------------------------
-- 5. HOAS Scope Memoization & Trusted Closure Boundaries
--------------------------------------------------------------------------------

data WordTrie a = WordTrie a (WordTrie a) (WordTrie a)

buildWordTrie :: (Word -> a) -> Word -> Word -> WordTrie a
buildWordTrie f !acc !bit =
  WordTrie
    (f acc)
    (buildWordTrie f acc (bit `shiftL` 1))
    (buildWordTrie f (acc .|. bit) (bit `shiftL` 1))

lookupWordTrie :: WordTrie a -> Word -> a
lookupWordTrie (WordTrie z ev od) w
  | w == 0 = z
  | testBit w 0 = lookupWordTrie od (w `shiftR` 1)
  | otherwise = lookupWordTrie ev (w `shiftR` 1)

-- | Pure lazy bitwise trie memoizing a scope-polymorphic HOAS closure by
-- 'scopeNext', preserving O(|DAG|) Haskell sharing across plain @let@-bindings.
memoScope ::
  forall (f :: S -> K.Type).
  (forall n. (Distinct n) => Scope n -> f n) ->
  (forall n. (Distinct n) => Scope n -> f n)
memoScope f =
  let !trie =
        buildWordTrie
          (\w -> f @VoidS (UnsafeScope (fromIntegral w)))
          0
          1
   in \(UnsafeScope s) -> unsafeCoerce (lookupWordTrie trie (fromIntegral s))

-- | Lift a freshly bound HOAS name from scope @l@ into a scope-polymorphic
-- variable handle for any inner scope @m@ with @scopeNext m > nameId v@.
-- Traps immediately if an index/scalar variable ever escapes its HOAS binder!
mkHOASName :: Name r l -> (forall m. (Distinct m) => Scope m -> Name r m)
mkHOASName (UnsafeName vid) (UnsafeScope s)
  | vid < s = UnsafeName vid
  | otherwise =
      error $
        "Janus.Tensor.Foil.mkHOASName: variable #"
          <> show vid
          <> " escaped its enclosing binder (current scopeNext="
          <> show s
          <> ")"
{-# INLINE mkHOASName #-}

-- | Trusted-kernel closure witness: converts @f n@ to closed @f VoidS@ ONLY
-- after the caller has verified that all free-variable sets are empty.
unsafeCloseIfEmpty :: Bool -> f n -> Maybe (f VoidS)
unsafeCloseIfEmpty True x = Just (unsafeCoerce x)
unsafeCloseIfEmpty False _ = Nothing
{-# INLINE unsafeCloseIfEmpty #-}

-- | Trusted-kernel binder-scope coercion (used when closing a verified-closed
-- term into @VoidS@ or re-typing a known-valid binder inside the kernel).
unsafeCoerceBinderScope :: forall r n l n' l'. NameBinder r n l -> NameBinder r n' l'
unsafeCoerceBinderScope (UnsafeNameBinder (UnsafeName i)) =
  withForgedDExt @n' @l' (UnsafeNameBinder (UnsafeName i))
{-# INLINE unsafeCoerceBinderScope #-}

-- | Trusted-kernel constructor for lowering/FFI boundaries that already hold a
-- validated variable ID within scope @n@.
unsafeNameInScope :: Int -> Name r n
unsafeNameInScope = UnsafeName
{-# INLINE unsafeNameInScope #-}

-- | Trusted-kernel binder constructor at an explicit ID (for tests / lowering
-- adapters migrating existing IR fragments).
unsafeBinderAtId :: forall r n a. Int -> (forall l. (DExt n l) => NameBinder r n l -> a) -> a
unsafeBinderAtId i k =
  withForgedDExt @n @VoidS (k @VoidS (UnsafeNameBinder (UnsafeName i)))
{-# INLINE unsafeBinderAtId #-}
