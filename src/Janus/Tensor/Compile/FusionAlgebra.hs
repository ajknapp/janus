{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Algebraically well-behaved Global Fusion Algebra solving Lippmeier &
-- Robinson's non-associativity of pairwise machine fusion.
--
-- Rather than composing pairwise imperative fusion operators (which fail
-- associativity when combining vertical, horizontal, diagonal, row-local, and
-- anchor fusions), we separate fusion into two orthogonal algebraic layers:
--
-- 1. **Cluster Capability Join-Semilattice ('ClusterCap') & Convex Acyclic
--    Partition Lattice ('ValidPartition')**:
--    * Every cluster carries a 'ClusterCap' formed by joining ('\/') the
--      capabilities of its member IR nodes.
--    * Cluster merging ('mergeClusters' / '⊕') is **associative**,
--      **commutative**, **idempotent**, and has an **identity**
--      ('emptyClusterSet').
--    * Merging two partitions ('joinPartitions' / '⊔') computes the least upper
--      bound in the partition lattice subject to 'ClusterCap' feasibility and
--      convex acyclicity of the quotient DAG.
-- 2. **Canonical Multi-Way Cluster Materialization**:
--    * Given a 'ValidPartition', each 'ClusterSet' is materialized in ONE
--      canonical pass (independent of the order in which pairwise merges were
--      applied), routing every cluster through the CSE-enforcing smart
--      constructors in "Janus.Tensor.Compile.Cluster".
module Janus.Tensor.Compile.FusionAlgebra
  ( -- * Cluster Capability Join-Semilattice
    DomainMode (..),
    AnchorCap (..),
    ClusterCap (..),
    defaultRowLocalBudget,
    capFeasible,
    capSingletonFor,
    capSingletonRowLocal,
    capSingletonAnchor,

    -- * Mutually Exclusive Phase-1 Edge Fusion Modes
    EdgeFusionMode (..),

    -- * Associative / Commutative / Idempotent Cluster Merging (`⊕`)
    ClusterSet (..),
    emptyClusterSet,
    singletonClusterSet,
    mergeClusters,
    (⊕),

    -- * Convex Acyclic Partition Lattice & Static Witness (`ValidPartition`)
    DAGAdj (..),
    PartitionError (..),
    FusionPartition (..),
    ValidPartition,
    unValidPartition,
    discretePartition,
    validatePartition,
    isConvexAcyclic,
    joinPartitions,
    topologicalClusterOrder,

    -- * Canonical Row-Local & AssocScan-Unpack Materialization Helpers
    RowLocalCandidate (..),
    RowLocalEdgeOk,
    materializeRowLocalCluster,
    materializeAssocScanUnpack,
  )
where

import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Algebra.Lattice (Join (..), Lower (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster (..),
    RowLocalBufSpec (..),
    RowLocalStep (..),
    SomeClusterBinding (..),
    clusterRawDeps,
    mkClusterAssocScan,
    mkClusterRowLocal,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    Name,
    S (..),
    ExtEvidence (..),
    Scope,
    VarRole (..),
    binderId,
    dExtFromVoid,
    dExtRefl,
    dExtTrans,
    emptyScope,
    nameId,
    sinkName,
    sinkScope,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withBinder,
    withDistinctExt,
  )
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
    rawIxShape,
    rawNodeDigest,
  )
import Janus.Tensor.Index (IxIso (..), SIx (..), eqSIx, isOrdinalIdentityIso, sixStaticSize)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Cluster Capability Join-Semilattice (`DomainMode`, `AnchorCap`, `ClusterCap`)
--------------------------------------------------------------------------------

-- | Default 32 KiB L1 \/ @__shared__@ row-local scratch budget per outer row.
defaultRowLocalBudget :: Int
defaultRowLocalBudget = 32768

-- | Iteration-domain semilattice of a fused cluster:
--
-- @DomFree ⊑ DomShape d ⊑ DomRowLocal d o i ⊑ DomConflict@
data DomainMode
  = DomFree
  | DomShape !Digest
  | DomRowLocal !Digest !Int !Int
  | DomConflict
  deriving stock (Eq, Ord, Show)

instance Join DomainMode where
  DomFree \/ x = x
  x \/ DomFree = x
  DomConflict \/ _ = DomConflict
  _ \/ DomConflict = DomConflict
  DomShape d1 \/ DomShape d2
    | d1 == d2 = DomShape d1
    | otherwise = DomConflict
  DomShape d1 \/ DomRowLocal d2 o i
    | d1 == d2 = DomRowLocal d2 o i
    | otherwise = DomConflict
  DomRowLocal d1 o i \/ DomShape d2
    | d1 == d2 = DomRowLocal d1 o i
    | otherwise = DomConflict
  DomRowLocal d1 o1 i1 \/ DomRowLocal d2 o2 i2
    | d1 == d2 && o1 == o2 && i1 == i2 = DomRowLocal d1 o1 i1
    | otherwise = DomConflict

instance Lower DomainMode where
  lowerBound = DomFree

-- | Anchor capability join-semilattice governing which anchor operations can
-- coexist in a single fused cluster:
--
-- * 'AncNone' is bottom; 'AncFor' merges freely into any pointwise-compatible
--   anchor; two distinct non-mergeable anchors join to 'AncConflict' (top).
data AnchorCap
  = AncNone
  | AncFor
  | AncRowLocal
  | AncScanSeq
  | AncAssocScan !Int
  | AncAssocUnpack !Int !Int
  | AncScatter !Int
  | AncContract !Int
  | AncRunST !Int
  | AncRunAccum !Int
  | AncKernelPrim !Int
  | AncIterate !Int
  | AncConflict
  deriving stock (Eq, Ord, Show)

instance Join AnchorCap where
  AncNone \/ x = x
  x \/ AncNone = x
  AncConflict \/ _ = AncConflict
  _ \/ AncConflict = AncConflict
  AncFor \/ x = case x of
    AncRunAccum _ -> AncConflict
    AncIterate _ -> AncConflict
    _ -> x
  x \/ AncFor = case x of
    AncRunAccum _ -> AncConflict
    AncIterate _ -> AncConflict
    _ -> x
  AncRowLocal \/ AncRowLocal = AncRowLocal
  AncScanSeq \/ AncScanSeq = AncScanSeq
  AncAssocScan k1 \/ AncAssocScan k2
    | k1 == k2 = AncAssocScan k1
    | otherwise = AncConflict
  AncAssocScan k1 \/ AncAssocUnpack k2 u
    | k1 == k2 = AncAssocUnpack k2 u
    | otherwise = AncConflict
  AncAssocUnpack k1 u \/ AncAssocScan k2
    | k1 == k2 = AncAssocUnpack k1 u
    | otherwise = AncConflict
  AncAssocUnpack k1 u1 \/ AncAssocUnpack k2 u2
    | k1 == k2 && u1 == u2 = AncAssocUnpack k1 u1
    | otherwise = AncConflict
  AncScatter k1 \/ AncScatter k2 = AncScatter (min k1 k2)
  AncContract k1 \/ AncContract k2
    | k1 == k2 = AncContract k1
    | otherwise = AncConflict
  AncRunST k1 \/ AncRunST k2
    | k1 == k2 = AncRunST k1
    | otherwise = AncConflict
  AncRunAccum k1 \/ AncRunAccum k2
    | k1 == k2 = AncRunAccum k1
    | otherwise = AncConflict
  AncKernelPrim k1 \/ AncKernelPrim k2
    | k1 == k2 = AncKernelPrim k1
    | otherwise = AncConflict
  AncIterate k1 \/ AncIterate k2
    | k1 == k2 = AncIterate k1
    | otherwise = AncConflict
  _ \/ _ = AncConflict

instance Lower AnchorCap where
  lowerBound = AncNone

-- | Full cluster capability join-semilattice. Tracking per-node row-local
-- buffer footprints in an 'IM.IntMap Int' (combined by 'IM.union') ensures
-- exact **associativity**, **commutativity**, and **idempotence** of ('\/').
data ClusterCap = ClusterCap
  { ccDomain :: !DomainMode,
    ccAnchor :: !AnchorCap,
    ccRowLocalNodes :: !(IM.IntMap Int),
    ccRowLocalBudget :: !Int
  }
  deriving stock (Eq, Ord, Show)

instance Join ClusterCap where
  a \/ b =
    ClusterCap
      { ccDomain = ccDomain a \/ ccDomain b,
        ccAnchor = ccAnchor a \/ ccAnchor b,
        ccRowLocalNodes = IM.unionWith max (ccRowLocalNodes a) (ccRowLocalNodes b),
        ccRowLocalBudget = min (ccRowLocalBudget a) (ccRowLocalBudget b)
      }

instance Lower ClusterCap where
  lowerBound =
    ClusterCap
      { ccDomain = lowerBound,
        ccAnchor = lowerBound,
        ccRowLocalNodes = IM.empty,
        ccRowLocalBudget = maxBound
      }

-- | Monotone feasibility predicate on 'ClusterCap': if @capFeasible (a \/ b)@
-- holds, then both @capFeasible a@ and @capFeasible b@ hold.
capFeasible :: ClusterCap -> Bool
capFeasible c =
  ccDomain c /= DomConflict
    && ccAnchor c /= AncConflict
    && sum (IM.elems (ccRowLocalNodes c)) <= ccRowLocalBudget c

capSingletonFor :: Digest -> ClusterCap
capSingletonFor domDig =
  lowerBound {ccDomain = DomShape domDig, ccAnchor = AncFor, ccRowLocalBudget = defaultRowLocalBudget}

capSingletonRowLocal :: Digest -> Int -> Int -> Int -> Int -> ClusterCap
capSingletonRowLocal domDig outerDim innerDim nodeId rowBytes =
  lowerBound
    { ccDomain = DomRowLocal domDig outerDim innerDim,
      ccAnchor = AncRowLocal,
      ccRowLocalNodes = if rowBytes > 0 then IM.singleton nodeId rowBytes else IM.empty,
      ccRowLocalBudget = defaultRowLocalBudget
    }

capSingletonAnchor :: DomainMode -> AnchorCap -> ClusterCap
capSingletonAnchor dom anc =
  lowerBound {ccDomain = dom, ccAnchor = anc, ccRowLocalBudget = defaultRowLocalBudget}

--------------------------------------------------------------------------------
-- 2. Mutually Exclusive Phase-1 Edge Fusion Modes
--------------------------------------------------------------------------------

-- | Mutually exclusive fusion mode chosen per DAG edge @(u, v)@ in the unified
-- Phase-1 global MILP (subsuming all 5 legacy post-Phase-1 greedy passes!).
data EdgeFusionMode
  = -- | Materialize @u@ in global memory; @u@ and @v@ live in separate clusters.
    EMMaterialize
  | -- | Co-locate @u@ and @v@ in the same cluster (register / diagonal fusion).
    EMRegFuse
  | -- | Pull-inline pure pointwise @u@ into @v@.
    EMPullInline
  | -- | Co-locate @u@ and @v@ in a shared 'ClusterRowLocal' (L1 / @__shared__@).
    EMRowLocal
  | -- | Fuse inner-unpack @v@ directly into 'ClusterAssocScan' @u@ (@casPostUnpack@).
    EMAssocUnpack
  | -- | Zero-copy alias (layout-matching N-D transpose, identity iso, root-slice DPS, or in-place ST handoff).
    EMZeroCopyAlias
  deriving stock (Eq, Ord, Enum, Bounded, Show, Read)

--------------------------------------------------------------------------------
-- 3. Associative, Commutative, Idempotent Cluster Set (`⊕`)
--------------------------------------------------------------------------------

-- | A fused cluster represented algebraically as its member node set and
-- joined 'ClusterCap'.
data ClusterSet = ClusterSet
  { csMembers :: !IS.IntSet,
    csCap :: !ClusterCap
  }
  deriving stock (Eq, Ord, Show)

emptyClusterSet :: ClusterSet
emptyClusterSet = ClusterSet IS.empty lowerBound

singletonClusterSet :: Int -> ClusterCap -> ClusterSet
singletonClusterSet nid cap = ClusterSet (IS.singleton nid) cap

-- | Partial commutative monoid / join-semilattice cluster merge operator ('⊕').
-- Satisfies:
--
-- * Associativity: @(a ⊕ b) >>= (⊕ c)  ==  a ⊕= (b ⊕ c)@
-- * Commutativity: @a ⊕ b  ==  b ⊕ a@
-- * Idempotence:   @capFeasible (csCap a) ==> a ⊕ a == Just a@
-- * Identity:      @capFeasible (csCap a) ==> emptyClusterSet ⊕ a == Just a@
mergeClusters :: ClusterSet -> ClusterSet -> Maybe ClusterSet
mergeClusters a b =
  let cap' = csCap a \/ csCap b
   in if capFeasible cap'
        then Just (ClusterSet (IS.union (csMembers a) (csMembers b)) cap')
        else Nothing

infixl 6 ⊕

(⊕) :: ClusterSet -> ClusterSet -> Maybe ClusterSet
(⊕) = mergeClusters
{-# INLINE (⊕) #-}

--------------------------------------------------------------------------------
-- 4. Convex Acyclic Partition Lattice & Static Witness (`ValidPartition`)
--------------------------------------------------------------------------------

-- | Lightweight adjacency representation of the fusion DAG for convexity and
-- canonical topological-order verification.
data DAGAdj = DAGAdj
  { daNodes :: !IS.IntSet,
    daEdges :: ![(Int, Int)] -- ^ Directed dataflow edges @(producer, consumer)@
  }
  deriving stock (Eq, Show)

data PartitionError
  = PartNodeMismatch !IS.IntSet !IS.IntSet
  | PartOverlappingClusters !Int
  | PartInfeasibleCluster !IS.IntSet !ClusterCap
  | PartNotConvexAcyclic
  deriving stock (Eq, Show)

-- | A partition of DAG nodes into 'ClusterSet's keyed canonically by the
-- minimum member node ID of each cluster, plus chosen per-edge fusion modes.
data FusionPartition = FusionPartition
  { fpClusters :: !(IM.IntMap ClusterSet),
    fpEdgeModes :: !(Map.Map (Int, Int) EdgeFusionMode)
  }
  deriving stock (Eq, Show)

-- | Kiselyov static witness that a 'FusionPartition' covers 'daNodes' with
-- pairwise disjoint, capability-feasible clusters forming an acyclic quotient
-- DAG (convex partition). Constructible ONLY via 'validatePartition' or
-- 'joinPartitions'.
newtype ValidPartition = UnsafeValidPartition {unValidPartition :: FusionPartition}
  deriving stock (Eq, Show)

-- | Discrete (bottom) partition placing every node in its own singleton cluster.
discretePartition :: IM.IntMap ClusterCap -> FusionPartition
discretePartition caps =
  FusionPartition
    { fpClusters = IM.mapWithKey singletonClusterSet caps,
      fpEdgeModes = Map.empty
    }

-- | Canonicalize a list of disjoint 'ClusterSet's into a 'FusionPartition'
-- keyed by minimum member ID.
canonicalizeClusters :: [ClusterSet] -> Map.Map (Int, Int) EdgeFusionMode -> FusionPartition
canonicalizeClusters cs eModes =
  FusionPartition
    { fpClusters =
        IM.fromList
          [ (IS.findMin (csMembers c), c)
            | c <- cs,
              not (IS.null (csMembers c))
          ],
      fpEdgeModes = eModes
    }

-- | Test whether contracting every cluster in @part@ yields an acyclic quotient
-- DAG (i.e. every cluster is convex in the DAG).
isConvexAcyclic :: DAGAdj -> FusionPartition -> Bool
isConvexAcyclic dag part =
  let owner =
        foldl'
          (\m (cid, cs) -> IS.foldl' (\m1 v -> IM.insert v cid m1) m (csMembers cs))
          IM.empty
          (IM.toList (fpClusters part))
      cids = IM.keys (fpClusters part)
      qEdges =
        Set.toList $
          Set.fromList
            [ (cu, cv)
              | (u, v) <- daEdges dag,
                Just cu <- [IM.lookup u owner],
                Just cv <- [IM.lookup v owner],
                cu /= cv
            ]
      inDeg0 =
        foldl'
          (\m (_, cv) -> IM.insertWith (+) cv (1 :: Int) m)
          (IM.fromList [(c, 0 :: Int) | c <- cids])
          qEdges
      succs =
        foldl'
          (\m (cu, cv) -> IM.insertWith (flip (<>)) cu [cv] m)
          IM.empty
          qEdges
      ready0 = IS.fromList [c | (c, d) <- IM.toList inDeg0, d == 0]
      kahn ready inDeg !visited
        | IS.null ready = visited == length cids
        | otherwise =
            let (c, ready1) = IS.deleteFindMin ready
                (ready2, inDeg') =
                  foldl'
                    ( \(r, deg) nxt ->
                        let d' = IM.findWithDefault 1 nxt deg - 1
                            deg' = IM.insert nxt d' deg
                            r' = if d' == 0 then IS.insert nxt r else r
                         in (r', deg')
                    )
                    (ready1, inDeg)
                    (IM.findWithDefault [] c succs)
             in kahn ready2 inDeg' (visited + 1)
   in kahn ready0 inDeg0 0

-- | Validate disjointness, full node coverage, 'ClusterCap' feasibility, and
-- convex acyclicity to construct a 'ValidPartition' witness.
validatePartition :: DAGAdj -> FusionPartition -> Either PartitionError ValidPartition
validatePartition dag part = do
  let clList = IM.elems (fpClusters part)
  -- 1. Check feasibility of every cluster
  mapM_
    ( \c ->
        if capFeasible (csCap c)
          then Right ()
          else Left (PartInfeasibleCluster (csMembers c) (csCap c))
    )
    clList
  -- 2. Check pairwise disjointness and exact coverage of daNodes
  covered <-
    foldl'
      ( \accE c -> do
          acc <- accE
          let inter = IS.intersection acc (csMembers c)
          if IS.null inter
            then Right (IS.union acc (csMembers c))
            else Left (PartOverlappingClusters (IS.findMin inter))
      )
      (Right IS.empty)
      clList
  if covered /= daNodes dag
    then Left (PartNodeMismatch (daNodes dag) covered)
    else
      if not (isConvexAcyclic dag part)
        then Left PartNotConvexAcyclic
        else Right (UnsafeValidPartition (canonicalizeClusters clList (fpEdgeModes part)))

-- | Compute the least upper bound @p1 ⊔ p2@ of two 'ValidPartition's in the
-- Convex Acyclic Partition Lattice by union-find merging all clusters sharing
-- any node, joining their 'ClusterCap's, and verifying feasibility + convexity.
joinPartitions :: DAGAdj -> ValidPartition -> ValidPartition -> Either PartitionError ValidPartition
joinPartitions dag (UnsafeValidPartition p1) (UnsafeValidPartition p2) =
  let nodes = IS.toList (daNodes dag)
      -- Union-find parent map initialized to identity
      findRoot pm x =
        case IM.lookup x pm of
          Just px | px /= x -> findRoot pm px
          _ -> x
      unionNodes pm x y =
        let rx = findRoot pm x
            ry = findRoot pm y
         in if rx == ry
              then pm
              else if rx < ry then IM.insert ry rx pm else IM.insert rx ry pm
      mergeSet pm cs =
        case IS.toList (csMembers cs) of
          (x0 : rest) -> foldl' (\m y -> unionNodes m x0 y) pm rest
          [] -> pm
      pm0 = IM.fromList [(u, u) | u <- nodes]
      pm1 = foldl' mergeSet pm0 (IM.elems (fpClusters p1))
      pm2 = foldl' mergeSet pm1 (IM.elems (fpClusters p2))
      -- Collect per-node caps from both partitions
      nodeCapMap =
        foldl'
          (\m cs -> IS.foldl' (\m1 u -> IM.insertWith (\/) u (csCap cs) m1) m (csMembers cs))
          IM.empty
          (IM.elems (fpClusters p1) <> IM.elems (fpClusters p2))
      grouped =
        foldl'
          ( \m u ->
              let r = findRoot pm2 u
                  c = singletonClusterSet u (IM.findWithDefault lowerBound u nodeCapMap)
               in IM.insertWith
                    (\a b -> ClusterSet (IS.union (csMembers a) (csMembers b)) (csCap a \/ csCap b))
                    r
                    c
                    m
          )
          IM.empty
          nodes
      -- Combine edge modes (prefer non-EMMaterialize when either fused)
      combMode a b = if a == EMMaterialize then b else a
      eModes = Map.unionWith combMode (fpEdgeModes p1) (fpEdgeModes p2)
      joined = canonicalizeClusters (IM.elems grouped) eModes
   in validatePartition dag joined

-- | Deterministic canonical topological order of clusters in a 'ValidPartition'
-- (Kahn's algorithm breaking ties by minimum member node ID, completely
-- independent of the order in which pairwise cluster merges were performed).
topologicalClusterOrder :: DAGAdj -> ValidPartition -> [ClusterSet]
topologicalClusterOrder dag (UnsafeValidPartition part) =
  let cMap = fpClusters part
      owner =
        foldl'
          (\m (cid, cs) -> IS.foldl' (\m1 v -> IM.insert v cid m1) m (csMembers cs))
          IM.empty
          (IM.toList cMap)
      cids = IM.keys cMap
      qEdges =
        Set.toList $
          Set.fromList
            [ (cu, cv)
              | (u, v) <- daEdges dag,
                Just cu <- [IM.lookup u owner],
                Just cv <- [IM.lookup v owner],
                cu /= cv
            ]
      inDeg0 =
        foldl'
          (\m (_, cv) -> IM.insertWith (+) cv (1 :: Int) m)
          (IM.fromList [(c, 0 :: Int) | c <- cids])
          qEdges
      succs =
        foldl'
          (\m (cu, cv) -> IM.insertWith (flip (<>)) cu [cv] m)
          IM.empty
          qEdges
      ready0 = IS.fromList [c | (c, d) <- IM.toList inDeg0, d == 0]
      kahn ready inDeg acc
        | IS.null ready = reverse acc
        | otherwise =
            let (c, ready1) = IS.deleteFindMin ready
                (ready2, inDeg') =
                  foldl'
                    ( \(r, deg) nxt ->
                        let d' = IM.findWithDefault 1 nxt deg - 1
                            deg' = IM.insert nxt d' deg
                            r' = if d' == 0 then IS.insert nxt r else r
                         in (r', deg')
                    )
                    (ready1, inDeg)
                    (IM.findWithDefault [] c succs)
                cs = IM.findWithDefault emptyClusterSet c cMap
             in kahn ready2 inDeg' (cs : acc)
   in kahn ready0 inDeg0 []

--------------------------------------------------------------------------------
-- 5. Canonical Multi-Way Materialization Helpers (Row-Local & AssocScan-Unpack)
--------------------------------------------------------------------------------

-- | Single stage of a row-local group ready for canonical 'ClusterRowLocal'
-- materialization directly from the Phase-1 global MILP solution.
data RowLocalCandidate (l :: S) = RowLocalCandidate
  { rlcIxVar :: !(Name IxR l),
    rlcBindings :: ![SomeClusterBinding l]
  }

type RowLocalEdgeOk = Bool

data SomeRowProdSpec where
  SomeRowProdSpec ::
    (TensorScalar a) =>
    !(Proxy a) ->
    !Digest ->
    !Int ->
    !Int ->
    SomeRowProdSpec

-- | Canonical multi-way materializer for a 'ClusterRowLocal' group chosen by
-- the Phase-1 global MILP via 'EMRowLocal' edges. Allocates Foil-scoped
-- row-local MTab IDs from @Scope l@ (zero negative magic constants!), colors
-- row-local buffers by exact step lifetimes within the 32 KiB budget, inserts
-- exact RAW\/WAR\/WAW @syncBlock@ flags, and routes the result through
-- 'mkClusterRowLocal' so CSE is statically guaranteed.
materializeRowLocalCluster ::
  forall l outer inner.
  (Distinct l, DExt VoidS l) =>
  Scope l ->
  DigestAliases ->
  Int -> -- ^ Cluster ID
  SIx outer ->
  SIx inner ->
  Int -> -- ^ Outer dim
  Int -> -- ^ Inner dim
  Set.Set Digest -> -- ^ Canonical digests read by downstream clusters or caller outputs
  [RowLocalCandidate l] ->
  Maybe FusedCluster
materializeRowLocalCluster sc0 aliases cid outerSh innerSh outerDim innerDim externalReads steps
  | length steps < 2 = Nothing
  | otherwise =
      let resolveA = resolveDigestKey aliases
          prodSh = SIxProd outerSh innerSh
          align8 n = ((n + 7) `div` 8) * 8
          (colVar, sc1) = unsafeFreshBinderIn sc0
          -- Collect all manifest producers per step
          prodMap =
            foldl'
              ( \m (stepIdx, RowLocalCandidate _ bs) ->
                  foldl'
                    ( \acc (SomeClusterBinding d _ isMan _ eB (_ :: RawExpr l bA)) ->
                        if isMan then Map.insert (resolveA d) (SomeRowProdSpec (Proxy @bA) d stepIdx eB) acc else acc
                    )
                    m
                    bs
              )
              Map.empty
              (zip [0 :: Int ..] steps)
          -- Collect per-step reads targeting prodMap
          stepReadSets =
            [ (stepIdx, foldMap (\(SomeClusterBinding _ _ _ _ _ e) -> collectReads e) bs)
              | (stepIdx, RowLocalCandidate _ bs) <- zip [0 :: Int ..] steps
            ]
            where
              collectReads :: forall m t. RawExpr m t -> Set.Set Digest
              collectReads = \case
                EOrd _ ix -> collectIx ix
                EUnOp _ _ x -> collectReads x
                EBinOp _ _ x y -> collectReads x <> collectReads y
                ECmp _ _ x y -> collectReads x <> collectReads y
                ESelect _ c t f -> collectReads c <> collectReads t <> collectReads f
                EIf _ c t f -> collectReads c <> collectReads t <> collectReads f
                ELet _ _ r b -> collectReads r <> collectReads b
                ECast _ x -> collectReads x
                ERealPart _ x -> collectReads x
                EImagPart _ x -> collectReads x
                EMkComplex _ r im -> collectReads r <> collectReads im
                EIndex _ srcN ix ->
                  let cRead = resolveA (rawNodeDigest srcN)
                   in collectIx ix <> if Map.member cRead prodMap then Set.singleton cRead else Set.empty
                EReduce _ _ _ _ b -> collectReads b
                EScalarPrim _ _ args -> collectH args
                EAnnotate _ _ x -> collectReads x
                _ -> Set.empty
              collectH :: forall m ts. HExprArgs m ts -> Set.Set Digest
              collectH HANil = Set.empty
              collectH (HACons e r) = collectReads e <> collectH r
              collectIx :: forall m k. RawIx m k -> Set.Set Digest
              collectIx = \case
                RIxPair a b -> collectIx a <> collectIx b
                RIxFst a -> collectIx a
                RIxSnd a -> collectIx a
                RIxInL _ a -> collectIx a
                RIxInR _ b -> collectIx b
                RIxTag _ a -> collectIx a
                RIxUntag a -> collectIx a
                RIxApplyIso _ a -> collectIx a
                RIxApplyPrism _ a -> collectIx a
                RIxFromOrd _ e -> collectReads e
                _ -> Set.empty
          lastIntraUse =
            foldl'
              (\m (sIdx, rSet) -> Set.foldl' (\m1 d -> Map.insertWith max d sIdx m1) m rSet)
              Map.empty
              stepReadSets
          -- Only allocate row-local buffers for intermediates read intra-chain
          neededBufs =
            [ (birthStep, lastR, cDig, sp)
              | (cDig, sp@(SomeRowProdSpec _ _ birthStep _)) <- Map.toList prodMap,
                Just lastR <- [Map.lookup cDig lastIntraUse]
            ]
          sortedBufs = sortOn (\(b, _, d, _) -> (b, d)) neededBufs
          colorStep (slots, peakB, scCur, canonMap, rawMap) (birth, lastR, cDig, SomeRowProdSpec pA rawD _ eB) =
            let needB = align8 (innerDim * eB)
                findFree [] = Nothing
                findFree ((sOff, sSize, sFreeAfter) : rs)
                  | sFreeAfter < birth && sSize >= needB = Just (sOff, sSize, rs)
                  | otherwise = case findFree rs of
                      Nothing -> Nothing
                      Just (fOff, fSz, rs') -> Just (fOff, fSz, (sOff, sSize, sFreeAfter) : rs')
                (chosenOff, slots', peakB') =
                  case findFree slots of
                    Just (fOff, fSz, remSlots) -> (fOff, (fOff, fSz, lastR) : remSlots, peakB)
                    Nothing -> (peakB, (peakB, needB, lastR) : slots, peakB + needB)
                (tabNm, scNext) = unsafeFreshBinderIn scCur
                spec = RowLocalBufSpec pA tabNm chosenOff
             in (slots', peakB', scNext, Map.insert cDig spec canonMap, Map.insert rawD spec rawMap)
          (_, peakRowBytes, scFinal, canonBufMap, rawBufMap) =
            foldl' colorStep ([], 0, sc1, Map.empty, Map.empty) sortedBufs
       in if peakRowBytes <= 0 || peakRowBytes > defaultRowLocalBudget
            then Nothing
            else
              let globalOuts =
                    Map.fromList
                      [ (rawD, (outerDim * innerDim, eB))
                        | (cDig, SomeRowProdSpec _ rawD _ eB) <- Map.toList prodMap,
                          Set.member cDig externalReads
                      ]
                  extractColIx :: forall m k. (DExt l m) => Int -> RawIx m k -> Maybe (RawIx m inner)
                  extractColIx ixV = goIx
                    where
                      isOuterFst :: forall k2. RawIx m k2 -> Bool
                      isOuterFst = \case
                        RIxFst (RIxVar v s) -> nameId v == ixV && isJust (eqSIx s prodSh)
                        RIxTag _ a -> isOuterFst a
                        RIxUntag a -> isOuterFst a
                        RIxApplyIso (IsoRefl _) a -> isOuterFst a
                        _ -> False
                      goIx :: forall k2. RawIx m k2 -> Maybe (RawIx m inner)
                      goIx = \case
                        RIxVar v s
                          | nameId v == ixV ->
                              case eqSIx s prodSh of
                                Just Refl -> Just (RIxVar (sinkName colVar) innerSh)
                                Nothing -> Nothing
                        RIxPair a b
                          | isOuterFst a ->
                              case eqSIx (rawIxShape b) innerSh of
                                Just Refl -> Just b
                                Nothing -> Nothing
                        RIxTag _ a -> goIx a
                        RIxUntag a -> goIx a
                        RIxApplyIso (IsoRefl _) a -> goIx a
                        _ -> Nothing
                  rwBindings :: Int -> [SomeClusterBinding l] -> [SomeClusterBinding l]
                  rwBindings ixV =
                    map (\(SomeClusterBinding d sv isM nEl eB expr) -> SomeClusterBinding d sv isM nEl eB (rwE (dExtRefl @l) expr))
                    where
                      rwH :: forall m ts. ExtEvidence l m -> HExprArgs m ts -> HExprArgs m ts
                      rwH _ HANil = HANil
                      rwH ev (HACons e r) = HACons (rwE ev e) (rwH ev r)
                      rwIx :: forall m k. ExtEvidence l m -> RawIx m k -> RawIx m k
                      rwIx ev = \case
                        RIxPair a b -> RIxPair (rwIx ev a) (rwIx ev b)
                        RIxFst a -> RIxFst (rwIx ev a)
                        RIxSnd a -> RIxSnd (rwIx ev a)
                        RIxInL s a -> RIxInL s (rwIx ev a)
                        RIxInR s b -> RIxInR s (rwIx ev b)
                        RIxTag p a -> RIxTag p (rwIx ev a)
                        RIxUntag a -> RIxUntag (rwIx ev a)
                        RIxApplyIso iso a -> RIxApplyIso iso (rwIx ev a)
                        RIxApplyPrism pr a -> RIxApplyPrism pr (rwIx ev a)
                        RIxFromOrd s e -> RIxFromOrd s (rwE ev e)
                        other -> other
                      rwE :: forall m t. ExtEvidence l m -> RawExpr m t -> RawExpr m t
                      rwE ev@Ext = \case
                        EOrd _ ix -> mkOrd (rwIx ev ix)
                        EUnOp _ op x -> mkUnOp op (rwE ev x)
                        EBinOp _ op x y -> mkBinOp op (rwE ev x) (rwE ev y)
                        ECmp _ op x y -> mkCmp op (rwE ev x) (rwE ev y)
                        ESelect _ c t f -> mkSelect (rwE ev c) (rwE ev t) (rwE ev f)
                        EIf _ c t f -> mkIf (rwE ev c) (rwE ev t) (rwE ev f)
                        ELet _ b r bd ->
                          withBinder b $ \_ ->
                            let ev' = dExtTrans ev Ext
                             in mkLet b (rwE ev r) (rwE ev' bd)
                        ECast _ x -> mkCast (rwE ev x)
                        ERealPart _ x -> mkRealPart (rwE ev x)
                        EImagPart _ x -> mkImagPart (rwE ev x)
                        EMkComplex _ r im -> mkMkComplex (rwE ev r) (rwE ev im)
                        EIndex _ (srcN :: RawNode m sIx eA) ix ->
                          let ix' = rwIx ev ix
                              cRead = resolveA (rawNodeDigest srcN)
                           in case Map.lookup cRead canonBufMap of
                                Just (RowLocalBufSpec (_ :: Proxy pA) tabNm _)
                                  | Just Refl <- eqT @eA @pA,
                                    Just colIx <- extractColIx ixV ix' ->
                                      mkReadMTab (sinkName tabNm) innerSh colIx
                                _ -> mkIndex srcN ix'
                        EReduce _ mon sh b bd ->
                          if binderId b == ixV
                            then mkReduce mon sh b bd
                            else withBinder b $ \_ ->
                              let ev' = dExtTrans ev Ext
                               in mkReduce mon sh b (rwE ev' bd)
                        EScalarPrim _ sp args -> mkScalarPrim sp (rwH ev args)
                        EAnnotate _ attrs x -> mkAnnotateExpr attrs (rwE ev x)
                        other -> other
                  buildSteps _ _ [] = []
                  buildSteps dirtyOffs readOffs ((stepIdx, RowLocalCandidate ixV bs) : more) =
                    let rDigs = snd (stepReadSets !! stepIdx)
                        rOffs = IS.fromList [rlbByteOff sp | d <- Set.toList rDigs, Just sp <- [Map.lookup d canonBufMap]]
                        wOffs =
                          IS.fromList
                            [ rlbByteOff sp
                              | SomeClusterBinding d _ True _ _ _ <- bs,
                                Just sp <- [Map.lookup (resolveA d) canonBufMap]
                            ]
                        needSync =
                          not (IS.null (IS.intersection rOffs dirtyOffs))
                            || not (IS.null (IS.intersection wOffs readOffs))
                            || not (IS.null (IS.intersection wOffs dirtyOffs))
                        dirtyNext = if needSync then wOffs else IS.union dirtyOffs wOffs
                        readNext = if needSync then rOffs else IS.union readOffs rOffs
                        bs' = rwBindings (nameId ixV) bs
                     in RowLocalStep ixV bs' needSync : buildSteps dirtyNext readNext more
                  rlSteps = buildSteps IS.empty IS.empty (zip [0 :: Int ..] steps)
               in Just
                    ( mkClusterRowLocal
                        scFinal
                        cid
                        outerSh
                        innerSh
                        outerDim
                        innerDim
                        colVar
                        rawBufMap
                        peakRowBytes
                        globalOuts
                        rlSteps
                    )

-- | Canonical materializer attaching an inner-unpack 'ClusterFor' directly onto
-- a 'ClusterAssocScan' when the Phase-1 global MILP selects an 'EMAssocUnpack'
-- edge. Routes through 'mkClusterAssocScan' so CSE is statically guaranteed.
materializeAssocScanUnpack ::
  DigestAliases ->
  Set.Set Digest -> -- ^ External reads (caller outputs + later clusters)
  FusedCluster -> -- ^ Producer 'ClusterAssocScan'
  FusedCluster -> -- ^ Consumer unpack 'ClusterFor'
  Maybe FusedCluster
materializeAssocScanUnpack
  aliases
  externalReads
  ( ClusterAssocScan
      { casId = cid,
        casMonoid = mon,
        casShape = scanSh,
        casNumElems = nEl,
        casIxVar = (ixV1 :: Name IxR l1),
        casPreBindings = preBs,
        casInputExpr = (inpE :: RawExpr l1 scanA),
        casDigest = scanDig,
        casScalarVar = sVar,
        casElemBytes = eB,
        casPostBindings = [],
        casPostUnpack = Nothing,
        casExtraScratchBytes = exB
      }
    )
  cl2@(ClusterFor {cfShape = cfSh2, cfIxVar = (ixVar2 :: Name IxR l2), cfBindings = bs2, cfSparsePatches = []}) =
    let resolveA = resolveDigestKey aliases
        scanCanon = resolveA scanDig
        sVarClashes = any (\(SomeClusterBinding _ sv _ _ _ _) -> nameId sv == nameId sVar) bs2
     in case cfSh2 of
          SIxProd outerSh innerSh
            | Just Refl <- eqSIx outerSh scanSh,
              Just innerK <- sixStaticSize innerSh,
              innerK >= 2 && innerK <= 8,
              Set.member scanCanon (clusterRawDeps aliases cl2),
              not (Set.member scanCanon externalReads),
              not sVarClashes ->
                -- Unify scopes cleanly: lift both into a joint scope above max ID
                let maxId =
                      maximum
                        ( [nameId ixV1, nameId sVar, nameId ixVar2]
                            <> [nameId sv | SomeClusterBinding _ sv _ _ _ _ <- preBs]
                            <> [nameId sv | SomeClusterBinding _ sv _ _ _ _ <- bs2]
                        )
                    sc1 = unsafeAdvanceScope (sinkScope emptyScope :: Scope l1) (maxId + 1)
                    -- Rewrite bs2 in l2, then transport into l1 via safe name-preserving coercion
                    -- (sVar has distinct ID from all bs2 scalar vars and ixVar2!)
                    rwBinding (SomeClusterBinding d sv isM nE eb expr) =
                      SomeClusterBinding d sv isM nE eb <$> rwExpr expr
                    isRowIdx :: forall m k. RawIx m k -> Bool
                    isRowIdx = \case
                      RIxFst (RIxVar v _) -> nameId v == nameId ixVar2
                      RIxFromOrd _ (EBinOp _ BQuot (EOrd _ (RIxVar v _)) (ELit _ (k :: c)))
                        | Just Refl <- eqT @c @Int64 -> nameId v == nameId ixVar2 && k == fromIntegral innerK
                      RIxApplyIso iso a -> isOrdinalIdentityIso iso && isRowIdx a
                      _ -> False
                    rwIx :: forall m k. RawIx m k -> Maybe (RawIx m k)
                    rwIx = \case
                      RIxPair a b -> RIxPair <$> rwIx a <*> rwIx b
                      RIxFst p -> RIxFst <$> rwIx p
                      RIxSnd p -> RIxSnd <$> rwIx p
                      RIxInL s a -> RIxInL s <$> rwIx a
                      RIxInR s b -> RIxInR s <$> rwIx b
                      RIxTag p a -> RIxTag p <$> rwIx a
                      RIxUntag a -> RIxUntag <$> rwIx a
                      RIxApplyIso iso a -> RIxApplyIso iso <$> rwIx a
                      RIxApplyPrism pr a -> RIxApplyPrism pr <$> rwIx a
                      RIxFromOrd s e -> RIxFromOrd s <$> rwExpr e
                      other -> Just other
                    rwH :: forall m ts. HExprArgs m ts -> Maybe (HExprArgs m ts)
                    rwH HANil = Just HANil
                    rwH (HACons e r) = HACons <$> rwExpr e <*> rwH r
                    rwExpr :: forall m c. RawExpr m c -> Maybe (RawExpr m c)
                    rwExpr = \case
                      e@(ELit {}) -> Just e
                      e@(EScalarVar {}) -> Just e
                      EOrd _ ix -> mkOrd <$> rwIx ix
                      e@(EShapeSize {}) -> Just e
                      EUnOp _ op x -> mkUnOp op <$> rwExpr x
                      EBinOp _ op x y -> mkBinOp op <$> rwExpr x <*> rwExpr y
                      ECmp _ op x y -> mkCmp op <$> rwExpr x <*> rwExpr y
                      ESelect _ c t f -> mkSelect <$> rwExpr c <*> rwExpr t <*> rwExpr f
                      EIf _ c t f -> mkIf <$> rwExpr c <*> rwExpr t <*> rwExpr f
                      ELet _ b rhs body -> mkLet b <$> rwExpr rhs <*> rwExpr body
                      ECast _ x -> mkCast <$> rwExpr x
                      ERealPart _ x -> mkRealPart <$> rwExpr x
                      EImagPart _ x -> mkImagPart <$> rwExpr x
                      EMkComplex _ r im -> mkMkComplex <$> rwExpr r <*> rwExpr im
                      EIndex _ (n :: RawNode m j c) ix ->
                        if resolveA (rawNodeDigest n) == scanCanon
                          then case eqT @c @scanA of
                            Just Refl | isRowIdx ix ->
                              Just (mkScalarVar @scanA (unsafeNameInScope (nameId sVar)) (Text.pack "scan_val"))
                            _ -> Nothing
                          else mkIndex n <$> rwIx ix
                      EReduce {} -> Nothing
                      EScalarPrim _ sp args -> mkScalarPrim sp <$> rwH args
                      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> rwExpr x
                      EReadSTRef {} -> Nothing
                      EReadMTab {} -> Nothing
                      ERunSTScalar {} -> Nothing
                      EGuardedAffine {} -> Nothing
                 in case mapM rwBinding bs2 of
                      Nothing -> Nothing
                      Just bs2' ->
                        withDistinctExt (dExtFromVoid @l1) $
                          let ix2' = unsafeNameInScope (nameId ixVar2) :: Name IxR l1
                              bs2L1 = map coerceBindingScope bs2'
                           in Just
                                ( mkClusterAssocScan
                                    sc1
                                    cid
                                    mon
                                    scanSh
                                    nEl
                                    ixV1
                                    preBs
                                    inpE
                                    scanDig
                                    sVar
                                    False
                                    eB
                                    []
                                    (Just (innerK, ix2', bs2L1))
                                    exB
                                )
          _ -> Nothing
  where
    coerceBindingScope :: forall s1 s2. SomeClusterBinding s2 -> SomeClusterBinding s1
    coerceBindingScope = unsafeCoerce
materializeAssocScanUnpack _ _ _ _ = Nothing
