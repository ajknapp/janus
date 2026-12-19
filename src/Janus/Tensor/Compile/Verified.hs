{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Kiselyov-style lightweight static guarantees (trusted kernel) for the
-- @Janus.Tensor.Compile@ optimization pipeline:
--
-- * Distinct typed IDs ('FGNodeId', 'ClusterId', 'StepIdx', 'ContractStepId')
--   so fusion-graph nodes, fused clusters, rematerialized execution steps, and
--   contraction steps can never be silently confused.
-- * Canonicalized Merkle digests ('CanonDigest') backed by provably acyclic,
--   path-compressed 'DigestAliases' ('AliasTable').
-- * 'TopoClusters': static witness that a sequence of clusters is topologically
--   ordered with respect to canonicalized dependencies and has unique 'StepIdx'
--   keys (preventing the rematerialization duplicate-@clusterId@ overwrite bug).
module Janus.Tensor.Compile.Verified
  ( -- * Typed Compiler Identifiers
    FGNodeId (..),
    ClusterId (..),
    StepIdx (..),
    ContractStepId (..),

    -- * Canonical Digests & Acyclic Alias Tables
    AliasError (..),
    CanonDigest,
    DigestAliases,
    emptyDigestAliases,
    resolveCanonDigest,
    resolveDigestKey,
    unCanonDigest,
    insertDigestAlias,
    insertDigestAliasOrKeep,
    unionDigestAliases,
    digestAliasesFromMap,
    digestAliasesToMap,

    -- * Topological Cluster Order & Unique Step Witness
    TopoError (..),
    TopoClusters,
    emptyTopoClusters,
    unTopoClusters,
    topoClusterStepIndices,
    verifyTopoClusters,
    remapStepIdx,
  )
where

import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Janus.Tensor.Compile.Algebra.Lattice
  ( AliasError (..),
    AliasTable,
    CanonKey,
    aliasFromMapChecked,
    aliasToMap,
    emptyAliases,
    insertAlias,
    insertAliasOrKeep,
    resolveCanon,
    resolveKey,
    unCanonKey,
    unionAliases,
  )
import Janus.Tensor.IR (Digest)

--------------------------------------------------------------------------------
-- 1. Typed Compiler Identifiers
--------------------------------------------------------------------------------

-- | Identifier of a node in the Phase-1 'FusionGraph'.
newtype FGNodeId = FGNodeId {unFGNodeId :: Int}
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving newtype (Enum, Hashable)

-- | Identifier of a unique fused cluster definition.
newtype ClusterId = ClusterId {unClusterId :: Int}
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving newtype (Enum, Hashable)

-- | Unique execution-step index in a scheduled (and possibly rematerialized)
-- 'ClusterPlan'. Distinct from 'ClusterId' so rematerializing a cluster twice
-- produces two distinct 'StepIdx' keys in @cpSchedules@ rather than overwriting
-- the first schedule entry.
newtype StepIdx = StepIdx {unStepIdx :: Int}
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving newtype (Enum, Hashable)

-- | Identifier of a contraction step inside a 'ContractionTree'.
newtype ContractStepId = ContractStepId {unContractStepId :: Int}
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving newtype (Enum, Hashable)

--------------------------------------------------------------------------------
-- 2. Canonical Digests & Provably Acyclic Alias Table
--------------------------------------------------------------------------------

-- | A Merkle 'Digest' statically known to have been canonicalized through a
-- 'DigestAliases' table.
type CanonDigest = CanonKey Digest

-- | Provably acyclic, path-compressed digest alias table.
type DigestAliases = AliasTable Digest

emptyDigestAliases :: DigestAliases
emptyDigestAliases = emptyAliases
{-# INLINE emptyDigestAliases #-}

resolveCanonDigest :: DigestAliases -> Digest -> CanonDigest
resolveCanonDigest = resolveCanon
{-# INLINE resolveCanonDigest #-}

resolveDigestKey :: DigestAliases -> Digest -> Digest
resolveDigestKey = resolveKey
{-# INLINE resolveDigestKey #-}

unCanonDigest :: CanonDigest -> Digest
unCanonDigest = unCanonKey
{-# INLINE unCanonDigest #-}

insertDigestAlias :: Digest -> Digest -> DigestAliases -> Either (AliasError Digest) DigestAliases
insertDigestAlias = insertAlias
{-# INLINE insertDigestAlias #-}

insertDigestAliasOrKeep :: Digest -> Digest -> DigestAliases -> DigestAliases
insertDigestAliasOrKeep = insertAliasOrKeep
{-# INLINE insertDigestAliasOrKeep #-}

unionDigestAliases :: DigestAliases -> DigestAliases -> Either (AliasError Digest) DigestAliases
unionDigestAliases = unionAliases
{-# INLINE unionDigestAliases #-}

digestAliasesFromMap :: Map.Map Digest Digest -> Either (AliasError Digest) DigestAliases
digestAliasesFromMap = aliasFromMapChecked
{-# INLINE digestAliasesFromMap #-}

digestAliasesToMap :: DigestAliases -> Map.Map Digest Digest
digestAliasesToMap = aliasToMap
{-# INLINE digestAliasesToMap #-}

--------------------------------------------------------------------------------
-- 3. Topological Order & Unique Execution-Step Witness
--------------------------------------------------------------------------------

-- | Failure mode detected while verifying topological cluster order.
data TopoError
  = TopoDuplicateStepIdx !StepIdx
  | TopoMissingDep !StepIdx !CanonDigest
  deriving stock (Eq, Ord, Show)

-- | Abstract witness that @clusters@ are topologically ordered: every internal
-- dependency produced by some cluster in the plan appears strictly before every
-- consumer, and all 'StepIdx' values are pairwise distinct.
data TopoClusters c = UnsafeTopoClusters
  { tcClusters :: ![c],
    tcStepIndices :: ![StepIdx]
  }
  deriving stock (Eq, Show)

emptyTopoClusters :: TopoClusters c
emptyTopoClusters = UnsafeTopoClusters [] []
{-# INLINE emptyTopoClusters #-}

unTopoClusters :: TopoClusters c -> [c]
unTopoClusters = tcClusters
{-# INLINE unTopoClusters #-}

topoClusterStepIndices :: TopoClusters c -> [StepIdx]
topoClusterStepIndices = tcStepIndices
{-# INLINE topoClusterStepIndices #-}

-- | Safely remap a 'StepIdx'-keyed map (such as @cpStepSchedules@) when
-- filtering or reordering clusters, dropping keys not mapped into the new plan.
remapStepIdx :: (StepIdx -> Maybe StepIdx) -> Map.Map StepIdx v -> Map.Map StepIdx v
remapStepIdx f =
  Map.foldlWithKey'
    ( \acc k v -> case f k of
        Just k' -> Map.insert k' v acc
        Nothing -> acc
    )
    Map.empty

-- | Verify unique 'StepIdx's and topological order with respect to
-- canonicalized outputs and dependencies. Dependencies not produced by any
-- cluster in @cs@ are treated as external inputs (e.g. 'NInput' leaves).
verifyTopoClusters ::
  (c -> StepIdx) ->
  (c -> Set.Set CanonDigest) ->
  (c -> Set.Set CanonDigest) ->
  [c] ->
  Either TopoError (TopoClusters c)
verifyTopoClusters getStep getOuts getDeps cs =
  let allProduced = Set.unions (map getOuts cs)
   in go Set.empty Set.empty [] cs allProduced
  where
    go _ _ accSteps [] _ = Right (UnsafeTopoClusters cs (reverse accSteps))
    go seenSteps availOuts accSteps (c : rest) allProduced =
      let st = getStep c
          deps = getDeps c
          outs = getOuts c
          missing = Set.difference (Set.intersection deps allProduced) availOuts
       in if Set.member st seenSteps
            then Left (TopoDuplicateStepIdx st)
            else case Set.lookupMin missing of
              Just d -> Left (TopoMissingDep st d)
              Nothing ->
                go
                  (Set.insert st seenSteps)
                  (Set.union availOuts outs)
                  (st : accSteps)
                  rest
                  allProduced
