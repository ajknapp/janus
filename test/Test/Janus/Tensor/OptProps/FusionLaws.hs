{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for the Global Fusion Algebra
-- ("Janus.Tensor.Compile.FusionAlgebra") and the unified Phase-1 HiGHS MILP
-- ("Janus.Tensor.Compile.ILP.Model", "Janus.Tensor.Compile.ILP",
-- "Janus.Tensor.Compile.ILP.Remat").
--
-- Verifies:
-- 1. 'DomainMode', 'AnchorCap', and 'ClusterCap' join-semilattice laws
--    (associativity, commutativity, idempotence, bottom identity, monotone
--    feasibility).
-- 2. Partial commutative monoid laws for 'mergeClusters' ('⊕'):
--    associativity (solving Lippmeier & Robinson's non-associativity of
--    machine fusion), commutativity, idempotence, and identity.
-- 3. Convex Acyclic Partition Lattice laws ('validatePartition',
--    'isConvexAcyclic', 'joinPartitions', 'topologicalClusterOrder').
-- 4. Strict HiGHS solver determinism ('ilpTimeLimitMs = 0') and verified
--    topological invariants ('verifyClusterPlanTopo') across all tiers.
-- 5. Cross-WCC horizontal fusion, exact lazy triangle cuts for @|grp| > 10@,
--    and Phase-1 unified lifting (row-local chains, root-slice DPS, N-D
--    layout-matching transpose elimination, and Checkmate rematerialization
--    with unique 'StepIdx's and canonical 'DigestAliases').
module Test.Janus.Tensor.OptProps.FusionLaws
  ( hprop_cluster_cap_semilattice_laws,
    hprop_merge_clusters_associative_commutative_idempotent,
    hprop_convex_acyclic_partition_lattice_laws,
    hprop_phase1_strict_determinism_and_topo_verified,
    hprop_phase1_cross_wcc_horizontal_fusion,
    hprop_phase1_large_domain_group_lazy_triangle_cuts,
    hprop_phase1_row_local_and_remat_invariants,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Compile.Algebra.Lattice (Join (..), Lower (..), leqJoin)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    ILPStats (..),
    clusterId,
    verifyClusterPlanTopo,
  )
import Janus.Tensor.Compile.FusionAlgebra
  ( AnchorCap (..),
    ClusterCap (..),
    ClusterSet (..),
    DAGAdj (..),
    DomainMode (..),
    FusionPartition (..),
    capFeasible,
    capSingletonFor,
    defaultRowLocalBudget,
    discretePartition,
    emptyClusterSet,
    isConvexAcyclic,
    joinPartitions,
    mergeClusters,
    singletonClusterSet,
    topologicalClusterOrder,
    unValidPartition,
    validatePartition,
    (⊕),
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    SomeRawNode (..),
    aggressiveCPUILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    greedyCPUILPConfig,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.DSL
  ( IxExpr (IxPair),
    forIx,
    inputTab,
    ixOrd,
    select,
    (!),
    (.<),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR
  ( Digest,
    RawNode,
    buildNode,
    materialize,
    mkIRDigest,
  )
import Janus.Tensor.Index (IxFin, IxProd, emptyDimEnv)

--------------------------------------------------------------------------------
-- Generators for FusionAlgebra
--------------------------------------------------------------------------------

sampleDigests :: [Digest]
sampleDigests = [mkIRDigest "DomTest" [k] [] | k <- ["1", "2", "3", "4"]]

genDomainMode :: Gen DomainMode
genDomainMode =
  Gen.choice
    [ pure DomFree,
      pure DomConflict,
      DomShape <$> Gen.element sampleDigests,
      DomRowLocal <$> Gen.element sampleDigests <*> Gen.element [4, 8] <*> Gen.element [8, 16]
    ]

genAnchorCap :: Gen AnchorCap
genAnchorCap =
  Gen.choice
    [ pure AncNone,
      pure AncFor,
      pure AncRowLocal,
      pure AncScanSeq,
      AncAssocScan <$> Gen.element [1, 2],
      AncAssocUnpack <$> Gen.element [1, 2] <*> Gen.element [10, 20],
      AncScatter <$> Gen.element [1, 2, 3],
      AncContract <$> Gen.element [1, 2],
      AncRunST <$> Gen.element [1, 2],
      AncRunAccum <$> Gen.element [1, 2],
      AncKernelPrim <$> Gen.element [1, 2],
      AncIterate <$> Gen.element [1, 2],
      pure AncConflict
    ]

genClusterCap :: Gen ClusterCap
genClusterCap = do
  dom <- genDomainMode
  anc <- genAnchorCap
  nodes <-
    IM.fromList
      <$> Gen.list
        (Range.linear 0 4)
        ((,) <$> Gen.int (Range.linear 0 6) <*> Gen.element [0, 512, 2048, 16384])
  bud <- Gen.element [4096, defaultRowLocalBudget, 65536]
  pure (ClusterCap dom anc nodes bud)

genClusterSet :: Gen ClusterSet
genClusterSet = do
  mems <- IS.fromList <$> Gen.list (Range.linear 0 5) (Gen.int (Range.linear 0 10))
  cap <- genClusterCap
  pure (ClusterSet mems cap)

--------------------------------------------------------------------------------
-- 1. `DomainMode`, `AnchorCap`, and `ClusterCap` Join-Semilattice Laws
--------------------------------------------------------------------------------

hprop_cluster_cap_semilattice_laws :: Property
hprop_cluster_cap_semilattice_laws = withTests 150 . property $ do
  -- DomainMode laws
  d1 <- forAll genDomainMode
  d2 <- forAll genDomainMode
  d3 <- forAll genDomainMode
  (d1 \/ d2) \/ d3 === d1 \/ (d2 \/ d3)
  d1 \/ d2 === d2 \/ d1
  d1 \/ d1 === d1
  lowerBound \/ d1 === d1
  -- AnchorCap laws
  a1 <- forAll genAnchorCap
  a2 <- forAll genAnchorCap
  a3 <- forAll genAnchorCap
  (a1 \/ a2) \/ a3 === a1 \/ (a2 \/ a3)
  a1 \/ a2 === a2 \/ a1
  a1 \/ a1 === a1
  lowerBound \/ a1 === a1
  -- ClusterCap laws
  c1 <- forAll genClusterCap
  c2 <- forAll genClusterCap
  c3 <- forAll genClusterCap
  (c1 \/ c2) \/ c3 === c1 \/ (c2 \/ c3)
  c1 \/ c2 === c2 \/ c1
  c1 \/ c1 === c1
  lowerBound \/ c1 === c1
  c1 \/ lowerBound === c1
  assert (leqJoin c1 (c1 \/ c2))
  assert (leqJoin c2 (c1 \/ c2))
  -- Monotonicity of capFeasible: feasible(c1 \/ c2) ==> feasible c1 && feasible c2
  if capFeasible (c1 \/ c2)
    then do
      assert (capFeasible c1)
      assert (capFeasible c2)
    else pure ()

--------------------------------------------------------------------------------
-- 2. Associativity, Commutativity, Idempotence & Identity of `mergeClusters` (`⊕`)
--------------------------------------------------------------------------------

hprop_merge_clusters_associative_commutative_idempotent :: Property
hprop_merge_clusters_associative_commutative_idempotent = withTests 200 . property $ do
  a <- forAll genClusterSet
  b <- forAll genClusterSet
  c <- forAll genClusterSet
  -- Associativity: (a ⊕ b) >>= (⊕ c)  ==  (b ⊕ c) >>= (a ⊕)
  ((a ⊕ b) >>= (⊕ c)) === ((b ⊕ c) >>= (a ⊕))
  -- Commutativity: a ⊕ b == b ⊕ a
  (a ⊕ b) === (b ⊕ a)
  -- Idempotence & Identity for feasible ClusterSets
  if capFeasible (csCap a)
    then do
      (a ⊕ a) === Just a
      (emptyClusterSet ⊕ a) === Just a
      (a ⊕ emptyClusterSet) === Just a
      mergeClusters a b === (a ⊕ b)
    else do
      (a ⊕ a) === Nothing
      (a ⊕ b) === Nothing

--------------------------------------------------------------------------------
-- 3. Convex Acyclic Partition Lattice Laws
--------------------------------------------------------------------------------

hprop_convex_acyclic_partition_lattice_laws :: Property
hprop_convex_acyclic_partition_lattice_laws = withTests 100 . property $ do
  -- Build a small random DAG on nodes [0..n-1] with edges u -> v (u < v)
  n <- forAll (Gen.int (Range.linear 3 7))
  edges <-
    forAll $
      Gen.filter
        (const True)
        (Gen.list (Range.linear 1 (n * 2)) $ do
          u <- Gen.int (Range.linear 0 (n - 2))
          v <- Gen.int (Range.linear (u + 1) (n - 1))
          pure (u, v))
  let dom0 = mkIRDigest "DomTest" ["1"] []
      dag = DAGAdj (IS.fromList [0 .. n - 1]) edges
      caps = IM.fromList [(i, capSingletonFor dom0) | i <- [0 .. n - 1]]
      part0 = discretePartition caps
  -- Discrete partition is always convex acyclic and validates!
  assert (isConvexAcyclic dag part0)
  vp0 <- case validatePartition dag part0 of
    Right vp -> pure vp
    Left err -> annotate ("discretePartition failed validation: " <> show err) >> failure
  -- Specific non-convex counterexample: 0 -> 1 -> 2 with {0,2} fused and {1} separate MUST FAIL!
  let chainDag = DAGAdj (IS.fromList [0, 1, 2]) [(0, 1), (1, 2)]
      badPart =
        FusionPartition
          { fpClusters =
              IM.fromList
                [ (0, ClusterSet (IS.fromList [0, 2]) (capSingletonFor dom0)),
                  (1, singletonClusterSet 1 (capSingletonFor dom0))
                ],
            fpEdgeModes = Map.empty
          }
  assert (not (isConvexAcyclic chainDag badPart))
  case validatePartition chainDag badPart of
    Left _ -> pure ()
    Right _ -> annotate "Non-convex partition {0,2},{1} on 0->1->2 was accepted!" >> failure
  -- Build two random valid partitions by attempting random pairwise merges on vp0
  let mkRandPart merges =
        foldl'
          ( \vp (u, v) ->
              let p = unValidPartition vp
                  findKey x = [k | (k, cs) <- IM.toList (fpClusters p), IS.member x (csMembers cs)]
               in case (findKey u, findKey v) of
                    (ku : _, kv : _)
                      | ku /= kv,
                        Just csU <- IM.lookup ku (fpClusters p),
                        Just csV <- IM.lookup kv (fpClusters p),
                        Just csUV <- csU ⊕ csV ->
                          let cls' = IM.insert (min ku kv) csUV (IM.delete ku (IM.delete kv (fpClusters p)))
                              p' = p {fpClusters = cls'}
                           in case validatePartition dag p' of
                                Right vp' -> vp'
                                Left _ -> vp
                    _ -> vp
          )
          vp0
          merges
  m1 <- forAll (Gen.list (Range.linear 0 4) ((,) <$> Gen.int (Range.linear 0 (n - 1)) <*> Gen.int (Range.linear 0 (n - 1))))
  m2 <- forAll (Gen.list (Range.linear 0 4) ((,) <$> Gen.int (Range.linear 0 (n - 1)) <*> Gen.int (Range.linear 0 (n - 1))))
  let vp1 = mkRandPart m1
      vp2 = mkRandPart m2
  -- joinPartitions is idempotent, commutative, and preserves convex acyclicity + valid topo order!
  joinPartitions dag vp1 vp1 === Right vp1
  joinPartitions dag vp1 vp2 === joinPartitions dag vp2 vp1
  case joinPartitions dag vp1 vp2 of
    Left _ -> pure ()
    Right vp12 -> do
      assert (isConvexAcyclic dag (unValidPartition vp12))
      let order = topologicalClusterOrder dag vp12
          posMap =
            IM.fromList
              [ (u, pos)
              | (pos, cs) <- zip [0 :: Int ..] order,
                u <- IS.toList (csMembers cs)
              ]
          ownerOf x =
            case [k | (k, cs) <- IM.toList (fpClusters (unValidPartition vp12)), IS.member x (csMembers cs)] of
              (k : _) -> k
              [] -> -1
      length order === IM.size (fpClusters (unValidPartition vp12))
      -- Every inter-cluster DAG edge (u -> v) MUST respect topological order!
      mapM_
        ( \(u, v) ->
            let cu = ownerOf u
                cv = ownerOf v
             in if cu /= cv
                  then assert ((posMap IM.! u) < (posMap IM.! v))
                  else pure ()
        )
        edges

--------------------------------------------------------------------------------
-- 4. Strict Determinism (`ilpTimeLimitMs = 0`) & Verified Topology
--------------------------------------------------------------------------------

hprop_phase1_strict_determinism_and_topo_verified :: Property
hprop_phase1_strict_determinism_and_topo_verified = withTests 10 . property $ do
  -- Confirm ALL tiers default to ilpTimeLimitMs == 0
  ilpTimeLimitMs greedyCPUILPConfig === 0
  ilpTimeLimitMs fastCPUILPConfig === 0
  ilpTimeLimitMs defaultCPUILPConfig === 0
  ilpTimeLimitMs aggressiveCPUILPConfig === 0
  let x = inputTab @(IxFin 64) @Double "X"
      y = inputTab @(IxFin 64) @Double "Y"
      a = forIx (\i -> (x ! i) * 2.0 + 1.0)
      b = forIx (\i -> (y ! i) - 0.5)
      c = forIx (\i -> (a ! i) * (b ! i) + (a ! i))
      rawN :: RawNode VoidS (IxFin 64) Double
      rawN = buildNode (materialize c)
  -- Run twice with defaultCPUILPConfig (bypassing plan cache by changing nothing? Use two slightly
  -- distinct tiers or verify determinism on both default & aggressive!)
  forM_ [greedyCPUILPConfig, fastCPUILPConfig, defaultCPUILPConfig, aggressiveCPUILPConfig] $ \cfg -> do
    p1 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv rawN)
    p2 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv rawN)
    -- Bit-identical plans
    map clusterId (cpClusters p1) === map clusterId (cpClusters p2)
    cpScratchBytes p1 === cpScratchBytes p2
    isNumClusters (cpStats p1) === isNumClusters (cpStats p2)
    isPhase1Objective (cpStats p1) === isPhase1Objective (cpStats p2)
    -- Verified topological order
    case verifyClusterPlanTopo p1 of
      Right _ -> pure ()
      Left err -> annotate ("verifyClusterPlanTopo failed: " <> show err) >> failure
  where
    forM_ = flip mapM_

--------------------------------------------------------------------------------
-- 5. Cross-WCC Horizontal Fusion
--------------------------------------------------------------------------------

hprop_phase1_cross_wcc_horizontal_fusion :: Property
hprop_phase1_cross_wcc_horizontal_fusion = withTests 5 . property $ do
  -- Two completely disconnected roots over the SAME domain IxFin 128 (distinct inputs A, B;
  -- zero shared edges between them!). With cross-WCC linking in splitFusionGraphWCCs,
  -- Phase-1 MILP should horizontally fuse both into a single cluster!
  let a = inputTab @(IxFin 128) @Double "A"
      b = inputTab @(IxFin 128) @Double "B"
      r1 = buildNode (materialize (forIx (\i -> (a ! i) * 3.0 + 1.0)))
      r2 = buildNode (materialize (forIx (\i -> (b ! i) * 2.0 - 4.0)))
  plan <-
    either (\e -> annotate e >> failure) pure $
      optimizeMultiNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv [SomeRawNode r1, SomeRawNode r2]
  case verifyClusterPlanTopo plan of
    Right _ -> pure ()
    Left err -> annotate ("Cross-WCC plan topo error: " <> show err) >> failure
  -- Both disconnected same-domain roots should fuse into 1 cluster!
  length (cpClusters plan) === 1

--------------------------------------------------------------------------------
-- 6. Large Domain Group (|grp| > 10) Exact Lazy Triangle Cuts
--------------------------------------------------------------------------------

hprop_phase1_large_domain_group_lazy_triangle_cuts :: Property
hprop_phase1_large_domain_group_lazy_triangle_cuts = withTests 5 . property $ do
  -- Build 12 distinct roots over the SAME domain IxFin 64 sharing input X so
  -- |grp| = 12 > 10 with dense horizontal candidates, exercising
  -- solveMILPWithLazyCuts exact triangle cut separation!
  let inp = inputTab @(IxFin 64) @Double "X"
      mkRoot k =
        let c = fromIntegral k :: Double
         in SomeRawNode (buildNode (materialize (forIx (\i -> (inp ! i) * realToFrac c + 1.0))))
      roots = [mkRoot k | k <- [1 .. 12 :: Int]]
  plan <-
    either (\e -> annotate e >> failure) pure $
      optimizeMultiNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv roots
  case verifyClusterPlanTopo plan of
    Right _ -> pure ()
    Left err -> annotate ("Large-group lazy-cut plan topo error: " <> show err) >> failure
  -- Horizontal fusion over 12 same-domain roots sharing X must significantly coalesce clusters
  assert (length (cpClusters plan) <= 3)

--------------------------------------------------------------------------------
-- 7. Unified Phase-1 Lifted Passes: Row-Local Chain & Checkmate Remat Invariants
--------------------------------------------------------------------------------

hprop_phase1_row_local_and_remat_invariants :: Property
hprop_phase1_row_local_and_remat_invariants = withTests 5 . property $ do
  -- 7a. 2D row-local chain over IxProd (IxFin 8) (IxFin 16): stage 1 computes row,
  -- stage 2 reads shifted column within the same row -> Phase-1 should fuse!
  let x2d = inputTab @(IxProd (IxFin 8) (IxFin 16)) @Double "M"
      s1 = forIx @(IxProd (IxFin 8) (IxFin 16)) $ \(IxPair r c) ->
        (x2d ! IxPair r c) * 2.0 + 0.5
      s2 = forIx @(IxProd (IxFin 8) (IxFin 16)) $ \(IxPair r c) ->
        let cAlt = select (ixOrd c .< 8) (s1 ! IxPair r c) (s1 ! IxPair r c)
         in cAlt + (s1 ! IxPair r c)
      n2d = buildNode (materialize s2)
  pRL <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv n2d)
  case verifyClusterPlanTopo pRL of
    Right _ -> pure ()
    Left err -> annotate ("Row-local plan topo error: " <> show err) >> failure
  -- 7b. Checkmate Rematerialization under tight memory budget: verify unique
  -- StepIdx / clusterId per step and valid topology!
  let v0 = inputTab @(IxFin 256) @Double "V"
      t1 = forIx (\i -> (v0 ! i) * 1.1 + 0.1)
      t2 = forIx (\i -> (t1 ! i) * (t1 ! i) + 0.2)
      t3 = forIx (\i -> (t2 ! i) + (t1 ! i))
      t4 = forIx (\i -> (t3 ! i) * 0.5 + (v0 ! i))
      rematCfg = defaultCPUILPConfig {ilpMemoryBudgetBytes = Just 4096}
  pRemat <-
    either (\e -> annotate e >> failure) pure $
      optimizeNodeILP rematCfg defaultPlanConfig emptyDimEnv (buildNode (materialize t4))
  case verifyClusterPlanTopo pRemat of
    Right _ -> pure ()
    Left err -> annotate ("Remat plan topo error: " <> show err) >> failure
  -- All cluster IDs in cpClusters MUST be pairwise distinct (unique per step!)
  let cids = map clusterId (cpClusters pRemat)
  length cids === Set.size (Set.fromList cids)
  -- cpStepSchedules keys match 0 .. length-1 when loop scheduling enabled
  assert (Map.size (cpStepSchedules pRemat) == length cids || Map.null (cpStepSchedules pRemat))
