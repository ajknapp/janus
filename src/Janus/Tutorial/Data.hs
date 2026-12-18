{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial.Data
-- Description : HKD C-ABI storage layouts, composable allocators, and all 35 Janus data structures
--
-- Previous: "Janus.Tutorial.SIMD" | Next: "Janus.Tutorial.Tensor"
--
-- Janus ships a cohesive library of __35 mutable, single-threaded, mechanically
-- sympathetic data structures__ ("Janus.Data") built on three unifying design
-- principles:
--
-- 1. __Storage-Layout Polymorphism__ ("Janus.Data.HKD", "Janus.Data.Layout"):
--    define a Higher-Kinded Data (HKD) record once and instantiate containers
--    over @Scalar@, @'AoS' s@, @'SoA' s@, @'AoSoA' w s@, or @'SOAOA' w outer@.
-- 2. __Zig-Style Explicit Allocators & Single-Pointer C-ABI Handles__
--    ("Janus.Alloc"): containers do not store an allocator or carry one in
--    their type; every allocating call takes a composable @'Alloc' e@ policy
--    value, and every handle is a single @Ptr (CStruct *Spine)@ marshallable
--    directly across the Haskell ↔ Compiled C FFI boundary!
-- 3. __First-Class Stream Fusion & SPMD\/SIMD__: every container integrates
--    with "Janus.Control.Stream" \/ "Janus.Control.Drain", and 32 of the 35
--    containers (all non-intrusive ones) expose SPMD\/SIMD gang operations.
module Janus.Tutorial.Data
  ( -- * 1. HKD C-ABI Structs, Five Storage Layouts, Half, Tensor & Sort
    -- $layouts

    -- * 2. Composable Allocators & Zero-Leak Verification
    -- $allocators

    -- * 3. Complete Catalog of All 35 Data Structures
    -- $catalog

    -- * 4. Guided Examples Across All Eight Container Families
    -- $families

    -- * 5. Host ↔ Compiled C FFI Handles & SPMD Batch Operations
    -- $ffi_spmd
  )
where

import Janus.Alloc
  ( Alloc (..),
    AllocSnapshot (..),
    AllocTracker,
    Arena,
    FixedBuf,
    MemPool,
    Monotonic,
    Recycler,
    arenaAlloc,
    dynamicAlloc,
    fallbackAlloc,
    fixedAlloc,
    localAlloc,
    monotonicAlloc,
    poolAlloc,
    recyclingAlloc,
    segregateAlloc,
    statsAlloc,
    withAllocTracker,
    withArenaScope,
  )
import Janus.Data
import qualified Janus.Data.BTreeMap as BTM
import qualified Janus.Data.BTreeSet as BTS
import qualified Janus.Data.BitSet as BS
import qualified Janus.Data.BitTree as BT
import qualified Janus.Data.BloomFilter as BF
import qualified Janus.Data.ClockCache as CC
import qualified Janus.Data.CsrGraph as CSR
import qualified Janus.Data.Deque as DQ
import qualified Janus.Data.DisjointSet as DS
import qualified Janus.Data.DynVec as DV
import qualified Janus.Data.EytzingerVec as EV
import qualified Janus.Data.FlatIntervalMap as FIM
import qualified Janus.Data.FlatMap as FM
import qualified Janus.Data.FlatSet as FS
import Janus.Data.Half (BFloat16, Half, fromBFloat16, roundToTF32, toBFloat16)
import qualified Janus.Data.HashMap as HM
import qualified Janus.Data.HashSet as HS
import qualified Janus.Data.IndexMap as IM
import qualified Janus.Data.IndexSet as IS
import qualified Janus.Data.IndexedPQ as IPQ
import qualified Janus.Data.Interner as IN
import qualified Janus.Data.IntrusiveHeap as IH
import qualified Janus.Data.IntrusiveList as IL
import qualified Janus.Data.LruCache as LRU
import qualified Janus.Data.Pool as POOL
import qualified Janus.Data.PriorityQueue as PQ
import qualified Janus.Data.RingBuffer as RB
import qualified Janus.Data.SlotMap as SM
import qualified Janus.Data.SmallStack as SS
import qualified Janus.Data.SmallVec as SV
import Janus.Data.Sort (binarySearchBuf, lowerBoundBuf, sortBuf)
import qualified Janus.Data.SparseSet as SSET
import qualified Janus.Data.SparseVec as SVEC
import qualified Janus.Data.StableVec as STV
import qualified Janus.Data.Stack as STK
import Janus.Data.Tensor (Matrix, Tensor (..), TensorIndex (..), Vector, readTensor, reifyTensorBounds, writeTensor)
import qualified Janus.Data.TimerWheel as TW
import qualified Janus.Data.XorFilter as XF

-- $setup
-- >>> :set -XDataKinds -XDeriveGeneric -XDerivingStrategies -XFlexibleContexts -XRankNTypes -XScopedTypeVariables -XTypeApplications
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int64)
-- >>> import Data.Proxy (Proxy (..))
-- >>> import Data.Word (Word64)
-- >>> import GHC.Generics (Generic)
-- >>> import Janus
-- >>> import Janus.Alloc (Alloc, AllocSnapshot (..), allocBytes, arenaAlloc, destroyArena, destroyFixedBuf, destroyPool, dynamicAlloc, fallbackAlloc, fixedAlloc, freeAllocTracker, localAlloc, newAllocTracker, newArenaAligned, newFixedBufAligned, newPoolAligned, poolAlloc, readAllocSnapshot, segregateAlloc, statsAlloc, withAllocTracker, withArenaScope)
-- >>> import Janus.Backend.C (JanusCCSE, JanusCMCSE, withJanusC)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Backend.C.LinuxX86_64 (LinuxX86_64CCSE, LinuxX86_64CMCSE)
-- >>> import Janus.Control.Drain (drainSum, runDrain)
-- >>> import Janus.Control.Stream (rangeS)
-- >>> import Janus.Data (AoS, AoSoA, CStruct, JanusHKD, JanusStruct, RawHeapHook, RawListHook, SOAOA, SoA, TileStruct (..), mkHeapSpec, mkHookSpec, mkTimerSpec)
-- >>> import qualified Janus.Data.BTreeMap as BTM
-- >>> import qualified Janus.Data.BitSet as BS
-- >>> import qualified Janus.Data.BitTree as BT
-- >>> import qualified Janus.Data.BloomFilter as BF
-- >>> import qualified Janus.Data.CsrGraph as CSR
-- >>> import qualified Janus.Data.Deque as DQ
-- >>> import qualified Janus.Data.DisjointSet as DS
-- >>> import qualified Janus.Data.DynVec as DV
-- >>> import qualified Janus.Data.EytzingerVec as EV
-- >>> import qualified Janus.Data.FlatIntervalMap as FIM
-- >>> import qualified Janus.Data.FlatMap as FM
-- >>> import qualified Janus.Data.HashMap as HM
-- >>> import qualified Janus.Data.IndexMap as IM
-- >>> import qualified Janus.Data.IndexedPQ as IPQ
-- >>> import qualified Janus.Data.Interner as IN
-- >>> import qualified Janus.Data.IntrusiveHeap as IH
-- >>> import qualified Janus.Data.IntrusiveList as IL
-- >>> import qualified Janus.Data.LruCache as LRU
-- >>> import qualified Janus.Data.Pool as POOL
-- >>> import qualified Janus.Data.PriorityQueue as PQ
-- >>> import qualified Janus.Data.RingBuffer as RB
-- >>> import qualified Janus.Data.SlotMap as SM
-- >>> import qualified Janus.Data.SmallVec as SV
-- >>> import qualified Janus.Data.SparseSet as SSET
-- >>> import qualified Janus.Data.SparseVec as SVEC
-- >>> import qualified Janus.Data.Stack as STK
-- >>> import qualified Janus.Data.TimerWheel as TW
-- >>> import qualified Janus.Data.XorFilter as XF
-- >>> import Janus.Expression.Cond (ifThenElse)
-- >>> import Janus.SPMD (gangReduceAdd)

-- $layouts
-- === Higher-Kinded Data (HKD) & Five Storage Layouts
--
-- Define a domain record parameterized by a field functor @f :: Type -> Type@
-- and derive 'Generic' + 'JanusStruct' ("Janus.Data.HKD"). That single record
-- works across all five 'StorageLayout' representations in "Janus.Data.Layout":
--
-- * @Scalar@: primitive scalars, pointers, or @CStruct s@.
-- * @'AoS' s@: contiguous Array of Structs (@CStruct s@ matching System V C-ABI).
-- * @'SoA' s@: Struct of 64-byte-aligned Arrays carved out of a /single/ slab.
-- * @'AoSoA' w s@: Array of Struct of @w@-lane SIMD tiles (ideal for streaming
--   SIMD updates without strided gathers).
-- * @'SOAOA' w outer@: two-level HKD where each outer group becomes its own
--   64-byte-aligned @AoSoA w@ stream.
--
-- Also in the foundational layer: "Janus.Data.Half" ('Half', 'BFloat16',
-- 'roundToTF32'), "Janus.Data.Tensor" (statically-shaped raw multidimensional
-- arrays), and "Janus.Data.Sort" (branchless 'lowerBoundBuf', zero-allocation
-- hybrid insertion\/heapsort 'sortBuf').
--
-- >>> :{
-- data Vec2 f = Vec2 { v2X :: !(f Float), v2Y :: !(f Float) }
--   deriving stock (Generic)
-- :}
--
-- >>> instance JanusStruct Vec2
-- >>> instance JanusHKD Vec2
--
-- Instantiate 'DynVec' over @AoS Vec2@, @SoA Vec2@, and @AoSoA 4 Vec2@, and
-- run the /exact same/ polymorphic update across @SoA@ and @AoSoA 4@ via SPMD:
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   vSoA   <- DV.new @(SoA Vec2) a
--   vAoSoA <- DV.new @(AoSoA 4 Vec2) a
--   mapM_ (\i -> do
--     let pt = Vec2 (Identity (fromIntegral i)) (Identity 1.0)
--     DV.push a vSoA pt
--     DV.push a vAoSoA pt) [1..6 :: Int]
--   let step _ (Vec2 x y) = pure (Vec2 (x * 2 + y) (y + 1))
--   DV.foreachSPMD (Proxy @4) vSoA step
--   DV.foreachSPMD (Proxy @4) vAoSoA step
--   s1 <- runIdentity . gangReduceAdd <$> DV.foldSPMD (Proxy @4) vSoA 0 (\acc _ (Vec2 x _) -> pure (acc + x))
--   s2 <- runIdentity . gangReduceAdd <$> DV.foldSPMD (Proxy @4) vAoSoA 0 (\acc _ (Vec2 x _) -> pure (acc + x))
--   DV.free a vSoA
--   DV.free a vAoSoA
--   snap <- readAllocSnapshot tr
--   pure (s1, s1 == s2, runIdentity (snapLiveBlocks snap))
-- :}
-- (48.0,True,0)

-- $allocators
-- "Janus.Alloc" represents memory policies as a first-class algebraic datatype
-- @'Alloc' e@ (not a typeclass), so allocators compose freely without changing
-- container types:
--
-- * Concrete allocators: 'dynamicAlloc' (64B-aligned heap), 'fixedAlloc'
--   (bounded bump buffer), 'monotonicAlloc' (growable slab chain),
--   'arenaAlloc' (slabs + large-block bypass + 'withArenaScope' savepoints),
--   'poolAlloc' (fixed-slot intrusive free-list), 'recyclingAlloc' (22
--   power-of-2 size-class free-lists).
-- * Combinators: 'fallbackAlloc', 'segregateAlloc' (route by byte threshold),
--   'statsAlloc' (live\/peak tracking via 'withAllocTracker' for zero-leak
--   testing), and 'localAlloc' (outlines a policy tree into @static@ C helpers
--   to prevent code-size blowup).
--
-- Here is a composite hierarchy—@Fixed(256B) -> Fallback -> Segregate(<=64B -> Pool, >64B -> Arena)@
-- wrapped in 'statsAlloc' and 'localAlloc'—verified leak-free on both 'IO' and
-- compiled C:
--
-- >>> :{
-- let compositeAllocDemo :: (CmdJanus m e) => e Int64 -> m (e Int64)
--     compositeAllocDemo n = do
--       tr <- newAllocTracker
--       let root = localAlloc "root_alloc" (statsAlloc tr dynamicAlloc)
--       fb <- newFixedBufAligned root 256 16
--       ar <- newArenaAligned root 1024 16
--       mp <- newPoolAligned root 64 32 16
--       let policy =
--             localAlloc "comp_alloc" $
--               fallbackAlloc (fixedAlloc fb)
--                 (segregateAlloc 64 (poolAlloc mp root) (arenaAlloc ar root))
--       withArenaScope root ar $ \scoped -> do
--         dv <- DV.new @Int64 scoped
--         DV.push scoped dv n
--         DV.push scoped dv (n * 2)
--         DV.free scoped dv
--       _ <- allocBytes policy 32
--       _ <- allocBytes policy 128
--       destroyFixedBuf root fb
--       destroyPool root mp
--       destroyArena root ar
--       snap <- readAllocSnapshot tr
--       freeAllocTracker tr
--       pure (snapLiveBlocks snap)
-- :}
--
-- >>> runIdentity <$> compositeAllocDemo @IO @Identity (Identity 7)
-- 0
-- >>> withJanusC defaultCBuildConfig (compositeAllocDemo @JanusCMCSE @JanusCCSE) (\f -> f 7)
-- 0

-- $catalog
-- All 35 containers in "Janus.Data" share explicit @Alloc e@ passing,
-- single-pointer @ViaPtrHandle@ C-ABI handles, and fused @Stream@\/@Drain@
-- APIs. Value-storing containers support all 5 @StorageLayout@s; 32 of the 35
-- (every non-intrusive container) expose first-class SPMD\/SIMD operations:
--
-- @
-- Family                | Modules (35 total)
-- ----------------------+-------------------------------------------------------------------------
-- Sequential arrays (3) | DynVec, SmallVec (SBO inline), StableVec (pointer-stable chunks)
-- Rings & stacks (4)    | RingBuffer (bounded pow2), Deque (growable pow2), Stack, SmallStack (SBO)
-- Priority queues (2)   | PriorityQueue & MinHeap (4-ary cache-line heap), IndexedPQ (decreaseKey)
-- Bitsets & filters (4) | BitSet (SWAR), BitTree (O(1) 3-level), BloomFilter (512b split-block), XorFilter
-- Hash & caches (6)     | HashMap & HashSet (SWAR SwissTable), IndexMap & IndexSet, ClockCache, LruCache
-- Ordered maps/sets (4) | FlatMap & FlatSet (branchless binsearch), BTreeMap & BTreeSet (B=8 B+Tree)
-- Graph & spatial (4)   | DisjointSet (Union-Find), CsrGraph (BFS/SpMV), EytzingerVec, FlatIntervalMap
-- Handles/Intrusive (8) | SlotMap (generational), SparseSet & SparseVec (O(1) clear), Pool (64-slot segs),
--                       | Interner (32-bit Symbol), IntrusiveList, IntrusiveHeap, TimerWheel
-- @

-- $families
-- === 1. Sequential, Rings, Deques, & Stacks (@SmallVec@, @RingBuffer@, @Stack@)
--
-- 'SmallVec' stores up to @n@ elements inline with zero heap buffer allocation
-- until it spills; 'Stack' supports O(1) frame 'STK.markDepth'\/'STK.rewindToDepth':
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   sv <- SV.new @4 @Int64 a
--   mapM_ (SV.push a sv . Identity) [10, 20, 30, 40]
--   spilled4 <- runIdentity <$> SV.isSpilled sv
--   SV.push a sv (Identity 50)
--   spilled5 <- runIdentity <$> SV.isSpilled sv
--   total <- runIdentity <$> runDrain drainSum (SV.stream sv)
--   SV.free a sv
--   pure (spilled4, spilled5, total)
-- :}
-- (False,True,150)
--
-- === 2. Priority Queues & Indexed Decrease-Key (@IndexedPQ@)
--
-- 'IndexedPQ' pairs a 4-ary cache-line min-heap with a Briggs-Torczon sparse
-- handle map for O(log_4 N) 'IPQ.decreasePriority' (ideal for Dijkstra\/A*):
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   pq <- IPQ.withUniverse @Int64 @Int64 a 10
--   IPQ.insertOrUpdate a pq 1 50 100
--   IPQ.insertOrUpdate a pq 2 30 200
--   _ <- IPQ.decreasePriority a pq 1 10 100
--   (ok, uid, prio, val) <- IPQ.popMin 0 0 pq
--   IPQ.free a pq
--   pure (runIdentity ok, runIdentity uid, runIdentity prio, runIdentity val)
-- :}
-- (True,1,10,100)
--
-- === 3. Bitsets & Probabilistic Filters (@BitSet@, @BitTree@, @XorFilter@)
--
-- 'XorFilter' builds a static ~9.84 bits\/key 3-partite filter from any
-- 'Janus.Control.Stream.Stream' with zero false negatives:
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   xf <- XF.fromStream @Int64 a (rangeS 100 150)
--   hits <- mapM (\k -> runIdentity <$> XF.mightContain xf (Identity k)) [100, 125, 149]
--   XF.free a xf
--   pure (and hits)
-- :}
-- True
--
-- === 4. SwissTable Hash Maps, Insertion-Ordered Maps, & Caches (@HashMap@, @LruCache@)
--
-- 'HashMap' supports arbitrary HKD 'SoA' keys via generic MurmurHash;
-- 'LruCache' maintains an O(1) index-based doubly-linked recency list:
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   lru <- LRU.new @Int64 @Int64 a 2
--   LRU.insert lru 1 10
--   LRU.insert lru 2 20
--   _ <- LRU.lookup 0 lru 1        -- promote key 1 to MRU
--   LRU.insert lru 3 30            -- evicts LRU key 2
--   (h1, _) <- LRU.lookup 0 lru 1
--   (h2, _) <- LRU.lookup 0 lru 2
--   (h3, v3) <- LRU.lookup 0 lru 3
--   LRU.free a lru
--   pure (runIdentity h1, runIdentity h2, runIdentity h3, runIdentity v3)
-- :}
-- (True,False,True,30)
--
-- === 5. Ordered Maps & B+Trees (@FlatMap@, @BTreeMap@)
--
-- 'BTreeMap' stores 7–15 keys per node with doubly-linked leaves for stackless
-- 'BTM.rangeStream' scans and built-in 'BTM.checkInvariants':
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   m <- BTM.new @Int64 @Int64 a
--   mapM_ (\k -> BTM.insert a m (Identity k) (Identity (k * 10))) [5, 1, 4, 2, 3]
--   okInv <- BTM.checkInvariants m
--   rangeSum <- runIdentity <$> runDrain drainSum (fmap snd (BTM.rangeStream m 2 4))
--   BTM.free a m
--   pure (okInv, rangeSum)
-- :}
-- (True,90)
--
-- === 6. Graphs, Union-Find, & Spatial Search (@DisjointSet@, @CsrGraph@, @EytzingerVec@, @FlatIntervalMap@)
--
-- 'CsrGraph' builds a pointer-free Compressed Sparse Row graph from an edge
-- stream and provides built-in 'CSR.bfsDistances' and 'CSR.csrSpMV':
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   ds <- DS.new a 5
--   _ <- DS.union ds 0 1
--   _ <- DS.union ds 1 2
--   same02 <- runIdentity <$> DS.sameSet ds 0 2
--   same03 <- runIdentity <$> DS.sameSet ds 0 3
--   nSets  <- runIdentity <$> DS.numSets ds
--   DS.free a ds
--   pure (same02, same03, nSets)
-- :}
-- (True,False,3)
--
-- === 7. Generational Handles, Sparse Sets, Interner, & Multi-Hook Intrusive (@SlotMap@, @Interner@, @IntrusiveList@)
--
-- 'SlotMap' rejects ABA stale keys via odd 32-bit generation counters;
-- 'Interner' maps strings\/byte-spans to compact 32-bit 'Symbol' IDs;
-- 'IntrusiveList' \/ 'IntrusiveHeap' \/ 'TimerWheel' link embedded hooks via
-- @container_of@ with __zero allocations__ during mutation:
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   sm <- SM.new @Int64 a
--   k1 <- SM.insert a sm 42
--   _  <- SM.delete sm k1
--   k2 <- SM.insert a sm 99        -- reuses slot 0 with bumped generation
--   staleHit <- runIdentity <$> SM.containsKey sm k1
--   (liveHit, v2) <- SM.lookup 0 sm k2
--   SM.free a sm
--   pure (staleHit, runIdentity liveHit, runIdentity v2)
-- :}
-- (False,True,99)
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   intern <- IN.new a
--   s1 <- IN.internString a intern "janus"
--   s2 <- IN.internString a intern "janus"
--   txt <- IN.resolveString intern s1
--   IN.free a intern
--   pure (s1 == s2, txt)
-- :}
-- (True,Just "janus")

-- $ffi_spmd
-- Because every container handle derives @JanusCArg@\/@JanusCValRet@ via
-- 'ViaPtrHandle', you can build containers on the Haskell host, pass their
-- handles /directly/ into a compiled @LinuxX86_64@ C SPMD kernel with zero
-- serialization, mutate them in SIMD lanes, and inspect the result back on
-- the host:
--
-- >>> :{
-- let cMaskedBump ::
--       BS.BitSet LinuxX86_64CCSE ->
--       DV.DynVec LinuxX86_64CCSE Int64 ->
--       LinuxX86_64CMCSE (LinuxX86_64CCSE Int64)
--     cMaskedBump bs dv = do
--       DV.foreachSPMD (Proxy @4) dv $ \idx x -> do
--         active <- BS.testBitsSPMD bs idx
--         pure (ifThenElse active (x + 100) x)
--       gangReduceAdd <$> DV.foldSPMD (Proxy @4) dv 0 (\acc _ x -> pure (acc + x))
-- :}
--
-- >>> :{
-- withAllocTracker $ \tr -> do
--   let a = statsAlloc tr dynamicAlloc
--   bs <- BS.withBitCapacity a 16
--   BS.setBit a bs 1
--   BS.setBit a bs 3
--   dv <- DV.new @Int64 a
--   mapM_ (DV.push a dv . Identity) [1..6]
--   total <- withJanusC defaultCBuildConfig cMaskedBump (\f -> f bs dv)
--   BS.free a bs
--   DV.free a dv
--   snap <- readAllocSnapshot tr
--   pure (total, runIdentity (snapLiveBlocks snap))
-- :}
-- (221,0)
--
-- Next: "Janus.Tutorial.Tensor" brings all of these pieces together in the
-- Tensor DSL—a full optimizing, differentiating, multi-backend compiler built
-- as composable interpreters over Janus.
