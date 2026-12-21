{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Targeted Hedgehog property tests reproducing each of the 10 correctness
-- bugs identified in the Tensor DSL ILP optimization pipeline.
module Test.Janus.Tensor.OptProps.ILPBugs
  ( hprop_bug1_remat_war_hazard,
    hprop_bug2_scatter_fused_index_reg,
    hprop_bug3_st_handoff_multi_read,
    hprop_bug4_greedy_rank_consistency,
    hprop_bug5_phase3_bool_binding_vectorization,
    hprop_bug6_cospan_pinned_layout_preserved,
    hprop_bug7_strip_pack_unaligned_and_sparse_ids,
    hprop_bug8_phase3_fallback_hardware_limits,
    hprop_bug9_greedy_fallback_preserves_config,
    hprop_bug10_sparse_wave_count_exact,
  )
where

import Control.Monad (forM_)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    a100Profile,
    defaultCPUProfile,
  )
import Test.Janus.Tensor.OptProps.Gen (MonoidChoice (..), rawNodeToTab, reifyMonoidChoice)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SomeClusterBinding (..),
    clusterDeps,
    clusterManifestOutputs,
    emptyILPStats,
    mkClusterFor,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPOptTier (..),
    ILPStats (..),
    PlanRuntimeEstimate (..),
    cpuILPCostModel,
    defaultCPUILPConfig,
    estimateClusterPlanRuntime,
    mkGreedyFallbackConfig,
    optimizeNodeILP,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Compile.ILP.Cost (ScalarKind (..))
import Janus.Tensor.Compile.ILP.EdgePrune (analyzeEdgePrune, buildPhase1CostEnv)
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    SomeRawNode (..),
    extractFusionGraphMulti,
  )
import Janus.Tensor.Compile.ILP.Greedy (GreedyDecisions (..), computeGreedyDecisions)
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    ElementwiseProfile (..),
    defaultPhase3Config,
    extractElementwiseProfile,
    fallbackCPUContractionSchedule,
    solvePhase3ForCluster,
    solvePhase3GPUElementwiseTopK,
  )
import Janus.Tensor.Compile.ILP.Phase1 (enumerateBoundaryLayouts)
import Janus.Tensor.Compile.ILP.Remat
  ( RematResult (..),
    rematerializeForBudgetWithWork,
  )
import Janus.Tensor.Compile.ILP.Schedule (pack2DStripMilp)
import Janus.Tensor.Compile.ILP.Solver (defaultSolverConfig)
import Janus.Tensor.Compile.Layout (TensorLayout, colMajorLayout)
import Janus.Tensor.Compile.Liveness (BufferIntervalTag (..))
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    scheduleIsVectorized,
    validateClusterSchedule,
  )
import Janus.Tensor.Compile.Verified
  ( emptyDigestAliases,
    insertDigestAlias,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.Foil
  ( DExt,
    ExtEvidence (..),
    Name,
    S (VoidS),
    Scope,
    VarRole (..),
    dExtFromVoid,
    emptyScope,
    nameOf,
    sinkName,
    withFresh,
  )
import Janus.Tensor.IR
  ( Digest,
    RawExpr,
    RawIx (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    mkBinOp,
    mkCmp,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReduce,
    mkRunST,
    mkScatter,
    mkSelect,
    rawNodeDigest,
    sinkClosedNode,
    sinkIx,
  )
import Janus.Tensor.Index (IxFin, SIx (..), emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    defaultCompileConfig,
    evalTensorIO,
  )
import Test.Janus.Tensor.OptProps.RefEval (evalRefNode)
import Test.Janus.Tensor.OptProps.Verify (verifyClusterPlan)

withExtVoid :: forall l r. Scope l -> ((DExt VoidS l) => r) -> r
withExtVoid _ k = case dExtFromVoid @l of
  Ext -> k

--------------------------------------------------------------------------------
-- Bug 1: Checkmate MILP Rematerialization WAR-Hazard Data Corruption
--------------------------------------------------------------------------------

-- | Verify that rematerialization NEVER re-executes a cluster after an
-- intervening in-place writer has overwritten one of its read dependencies.
--
-- Trace:
--   c0: writes X (size 128 B, aliased in-place with c2)
--   c1: pure, reads X, writes Y (size 1024 B)
--   c2: overwrites X in-place (reads X, writes d2 aliased to X, 128 B)
--   c3: reads X (mutated), writes huge Z (size 2048 B)
--   c4: reads Z (frees Z!), writes small W (size 128 B)
--   c5: reads Y (1024 B), W (128 B), and X (128 B), writes caller output Out
--
-- Peak without remat is X(128) + Y(1024) + Z(2048) + W(128) = 3328 B.
-- Under budget = 2560 B, buggy Checkmate MILP drops Y during c3/c4 and
-- rematerializes c1 at stage 5 (AFTER c2 already overwrote X!).
hprop_bug1_remat_war_hazard :: Property
hprop_bug1_remat_war_hazard = withTests 20 . property $ do
  budget <- forAll (Gen.element [2432, 2560, 2688 :: Int])
  let sh16 = six @(IxFin 16)
      sh128 = six @(IxFin 128)
      sh256 = six @(IxFin 256)
      inX = mkInput @_ @Double "x_war" sh16
      n0 = withFresh emptyScope $ \b _ ->
        mkFor sh16 b (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh16))
      n1 = withFresh emptyScope $ \b _ ->
        mkFor sh128 b $
          let iMod = mkBinOp BRem (mkOrd (RIxVar (nameOf b) sh128)) (mkLit (16 :: Int64))
           in mkBinOp BAdd (mkIndex (sinkClosedNode n0) (RIxFromOrd sh16 iMod)) (mkLit (1.0 :: Double))
      n2 = withFresh emptyScope $ \b _ ->
        mkFor sh16 b (mkBinOp BMul (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh16)) (mkLit (3.0 :: Double)))
      n3 = withFresh emptyScope $ \b _ ->
        mkFor sh256 b $
          let iMod = mkBinOp BRem (mkOrd (RIxVar (nameOf b) sh256)) (mkLit (16 :: Int64))
           in mkBinOp BAdd (mkIndex (sinkClosedNode n2) (RIxFromOrd sh16 iMod)) (mkLit (5.0 :: Double))
      n4 = withFresh emptyScope $ \b _ ->
        mkFor sh16 b $
          mkBinOp BAdd (mkIndex (sinkClosedNode n3) (RIxFromOrd sh256 (mkOrd (RIxVar (nameOf b) sh16)))) (mkLit (7.0 :: Double))
      n5 = withFresh emptyScope $ \b _ ->
        mkFor sh128 b $
          let ix128 = RIxVar (nameOf b) sh128
              iMod = mkBinOp BRem (mkOrd ix128) (mkLit (16 :: Int64))
           in mkBinOp BAdd
                (mkBinOp BAdd (mkIndex (sinkClosedNode n1) ix128) (mkIndex (sinkClosedNode n4) (RIxFromOrd sh16 iMod)))
                (mkIndex (sinkClosedNode n2) (RIxFromOrd sh16 iMod))
      mkCl :: forall sh. Int -> SIx sh -> Int -> Digest -> (forall l. (DExt VoidS l) => Scope l -> RawIx l sh -> RawExpr l Double) -> FusedCluster
      mkCl cid sh nEl d mkE =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
               in mkClusterFor sc2 cid sh nEl ixV [SomeClusterBinding d (nameOf bSc) True nEl 8 (mkE sc2 (RIxVar ixV sh))]
      d0 = rawNodeDigest n0
      d1 = rawNodeDigest n1
      d2 = rawNodeDigest n2
      d3 = rawNodeDigest n3
      d4 = rawNodeDigest n4
      d5 = rawNodeDigest n5
      c0 = mkCl 0 sh16 16 d0 (\_ ix -> mkIndex (sinkClosedNode inX) ix)
      c1 = mkCl 1 sh128 128 d1 (\_ ix -> mkBinOp BAdd (mkIndex (sinkClosedNode n0) (RIxFromOrd sh16 (mkBinOp BRem (mkOrd ix) (mkLit (16 :: Int64))))) (mkLit (1.0 :: Double)))
      c2 = mkCl 2 sh16 16 d2 (\_ ix -> mkBinOp BMul (mkIndex (sinkClosedNode n0) ix) (mkLit (3.0 :: Double)))
      c3 = mkCl 3 sh256 256 d3 (\_ ix -> mkBinOp BAdd (mkIndex (sinkClosedNode n2) (RIxFromOrd sh16 (mkBinOp BRem (mkOrd ix) (mkLit (16 :: Int64))))) (mkLit (5.0 :: Double)))
      c4 = mkCl 4 sh16 16 d4 (\_ ix -> mkBinOp BAdd (mkIndex (sinkClosedNode n3) (RIxFromOrd sh256 (mkOrd ix))) (mkLit (7.0 :: Double)))
      c5 = mkCl 5 sh128 128 d5 (\_ ix ->
        mkBinOp BAdd
          (mkBinOp BAdd (mkIndex (sinkClosedNode n1) ix) (mkIndex (sinkClosedNode n4) (RIxFromOrd sh16 (mkBinOp BRem (mkOrd ix) (mkLit (16 :: Int64))))))
          (mkIndex (sinkClosedNode n2) (RIxFromOrd sh16 (mkBinOp BRem (mkOrd ix) (mkLit (16 :: Int64))))))
      aliases = either (error "alias failed") id (insertDigestAlias d2 d0 emptyDigestAliases)
      origTrace = [c0, c1, c2, c3, c4, c5]
      origOut = Set.singleton d5
      mRes =
        rematerializeForBudgetWithWork
          IM.empty
          Map.empty
          Map.empty
          defaultSolverConfig
          budget
          origOut
          aliases
          origTrace
          3584
  -- Check WAR soundness: track the latest writer digest (raw) of each canonical
  -- digest along the trace. In the original trace, c1 reads canonical X while
  -- its active raw writer is d0 (BEFORE d2 overwrites X!).
  case mRes of
    Nothing -> pure ()
    Just rr -> do
      let resolveA = resolveDigestKey aliases
          checkTrace :: Map.Map Digest Digest -> [FusedCluster] -> PropertyT IO ()
          checkTrace _ [] = pure ()
          checkTrace activeWriter (cl : rest) = do
            let outs = [d | (d, _, _) <- clusterManifestOutputs cl]
                deps = clusterDeps aliases cl
            -- Whenever c1 (writing d1) executes, canonical X (= d0) MUST still hold d0, NOT d2!
            if d1 `elem` outs
              then do
                assert (Set.member (resolveA d0) deps)
                Map.lookup (resolveA d0) activeWriter === Just d0
              else pure ()
            let active' = foldl' (\m rawD -> Map.insert (resolveA rawD) rawD m) activeWriter outs
            checkTrace active' rest
      checkTrace Map.empty (rrClusters rr)

--------------------------------------------------------------------------------
-- Bug 2: Scatter Destination-Index Fused-Register Drop
--------------------------------------------------------------------------------

-- | An NScatter whose destination index reads a vertically-fused NFor
-- predecessor must rewrite EIndex inside dstIx using the fused register map
-- rather than leaving a dangling unmaterialized digest reference.
hprop_bug2_scatter_fused_index_reg :: Property
hprop_bug2_scatter_fused_index_reg = withTests 20 . property $ do
  shift <- forAll (Gen.integral (Range.linear 1 5 :: Range Int64))
  tier <- forAll (Gen.element [ILPTierGreedy, ILPTierFast, ILPTierBalanced])
  let sh8 = six @(IxFin 8)
      inX = mkInput @_ @Double "x_sc" sh8
      -- Build a non-inlinable-under-greedy (large AST, >48 nodes) index producer
      -- so Phase-1/Greedy vertically fuses idxProd into NScatter instead of inlining it!
      bigIdxExpr :: forall l. (DExt VoidS l) => RawIx l (IxFin 8) -> RawExpr l Int64
      bigIdxExpr ix =
        let base = mkBinOp BAdd (mkOrd ix) (mkLit shift)
            -- Chain 25 benign adds/subs so astSize > 50 (blocks greedy inlining, allows vertical fusion!)
            bump k e = mkBinOp BSub (mkBinOp BAdd e (mkLit k)) (mkLit k)
            padded = foldl' (\e k -> bump k e) base [1 .. 25 :: Int64]
         in mkBinOp BRem padded (mkLit (8 :: Int64))
      idxProd = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh8 b (bigIdxExpr (RIxVar (nameOf b) sh8))
      scat = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8
              dstIx = RIxFromOrd sh8 (mkIndex (sinkClosedNode idxProd) ix)
              valE = mkBinOp BAdd (mkIndex (sinkClosedNode inX) ix) (mkLit (1.0 :: Double))
           in mkScatter (reifyMonoidChoice MonSum) sh8 sh8 b dstIx valE
      cfg =
        (defaultCPUILPConfig {ilpOptTier = tier})
          { ilpEnableHorizontalFusion = tier /= ILPTierGreedy,
            ilpEnableDiagonalFusion = tier /= ILPTierGreedy,
            ilpEnableLayoutOpt = tier /= ILPTierGreedy,
            ilpEnableLoopSchedule = tier /= ILPTierGreedy,
            ilpEnablePeakMemSchedule = tier /= ILPTierGreedy
          }
  plan <- case optimizeNodeILP cfg defaultPlanConfig emptyDimEnv scat of
    Left err -> do
      annotate ("optimizeNodeILP failed: " <> err)
      failure
    Right p -> pure p
  either (\e -> annotate ("verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan plan)
  let vals = VS.generate 8 (\i -> fromIntegral (i + 1) :: Double)
      hIn = Map.singleton "x_sc" (HostInput sh8 vals)
  expected <- either (\t -> annotate (show t) >> failure) pure (evalRefNode emptyDimEnv hIn scat)
  actual <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = cfg}) emptyDimEnv hIn (rawNodeToTab scat)
  assert (VS.length actual == VS.length expected)
  assert (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-9) actual expected))

--------------------------------------------------------------------------------
-- Bug 3: In-Place ST Handoff Clobbers Multi-Read Source Buffer
--------------------------------------------------------------------------------

-- | When an NRunST initializes its direct-output MTab from srcN AND also reads
-- srcN again (after mutating that MTab in-place), Phase-1 must NOT alias
-- srcN -> NRunST in-place!
hprop_bug3_st_handoff_multi_read :: Property
hprop_bug3_st_handoff_multi_read = withTests 15 . property $ do
  scale <- forAll (Gen.double (Range.linearFrac 2.0 5.0))
  let sh8 = six @(IxFin 8)
      inX = mkInput @_ @Double "x_st" sh8
      -- Non-inlinable producer (contains EReduce) so it must materialize as its own cluster!
      srcN = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8
              red = withFresh sc $ \bR scR ->
                withExtVoid scR $
                  mkReduce (reifyMonoidChoice MonSum) (six @(IxFin 2)) bR
                    (mkIndex (sinkClosedNode inX) (sinkIx (RIxVar (nameOf b) sh8)))
           in mkFor sh8 b (mkBinOp BAdd (mkIndex (sinkClosedNode inX) ix) (mkBinOp BMul (mkLit (0.1 :: Double)) red))
      -- Non-root NRunST: allocates tid1 from srcN (direct output), mutates tid1
      -- in-place, then adds ORIGINAL srcN[i] back into tid1[i]!
      stNode = withFresh emptyScope $ \bTab sc1 ->
        withExtVoid sc1 $
          let tid = nameOf bTab
              s1 = STNewMTab tid sh8 (sinkClosedNode srcN)
              s2 = withFresh sc1 $ \bI sc2 ->
                withExtVoid sc2 $
                  let ix = RIxVar (nameOf bI) sh8
                      cur = mkReadMTab (sinkName tid) sh8 ix
                   in STFor sh8 bI [STWriteMTab (sinkName tid) sh8 ix (mkBinOp BMul cur (mkLit scale))]
              s3 = withFresh sc1 $ \bI sc2 ->
                withExtVoid sc2 $
                  let ix = RIxVar (nameOf bI) sh8
                      cur = mkReadMTab (sinkName tid) sh8 ix
                      orig = mkIndex (sinkClosedNode srcN) ix
                   in STFor sh8 bI [STWriteMTab (sinkName tid) sh8 ix (mkBinOp BAdd cur orig)]
           in mkRunST sh8 (STProgram [s1, s2, s3] tid)
      -- Wrap stNode in a non-fusable downstream consumer (with EReduce) so stNode is NOT a root
      -- (collectSTHandoffs skips root dstId) and stNode stays manifest!
      rootN = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8
              red = withFresh sc $ \bR scR ->
                withExtVoid scR $
                  mkReduce (reifyMonoidChoice MonSum) (six @(IxFin 2)) bR
                    (mkIndex (sinkClosedNode stNode) (RIxVar (nameOf bR) (six @(IxFin 2)) `seq` RIxFromOrd sh8 (mkOrd (RIxVar (nameOf bR) (six @(IxFin 2))))))
           in mkFor sh8 b (mkBinOp BAdd (mkIndex (sinkClosedNode stNode) ix) (mkBinOp BMul (mkLit (0.01 :: Double)) red))
  plan <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv rootN)
  -- srcN and stNode MUST NOT be aliased together!
  let srcCanon = resolveDigestKey (cpAliases plan) (rawNodeDigest srcN)
      stCanon = resolveDigestKey (cpAliases plan) (rawNodeDigest stNode)
  assert (srcCanon /= stCanon)
  -- Verify numerical parity against RefEval!
  let vals = VS.generate 8 (\i -> fromIntegral (i + 1) :: Double)
      hIn = Map.singleton "x_st" (HostInput sh8 vals)
  expected <- either (\t -> annotate (show t) >> failure) pure (evalRefNode emptyDimEnv hIn rootN)
  actual <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}) emptyDimEnv hIn (rawNodeToTab rootN)
  assert (VS.length actual == VS.length expected)
  assert (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-9) actual expected))

--------------------------------------------------------------------------------
-- Bug 4: Greedy Per-Node Rank Clamping Breaks pi_u == pi_v
--------------------------------------------------------------------------------

-- | computeGreedyDecisions must assign identical ranks pi_u == pi_v to every
-- fused pair (vertical, row-local, or horizontal) AND stay within [estPi, lstPi].
hprop_bug4_greedy_rank_consistency :: Property
hprop_bug4_greedy_rank_consistency = withTests 25 . property $ do
  extraHi <- forAll (Gen.int (Range.linear 0 2))
  let sh8 = six @(IxFin 8)
      inX = mkInput @_ @Double "x_gr" sh8
      -- Two vertically-fusable NFor nodes: u -> v
      bigExpr :: forall l. (DExt VoidS l) => RawNode VoidS (IxFin 8) Double -> RawIx l (IxFin 8) -> RawExpr l Double
      bigExpr src ix =
        let base = mkIndex (sinkClosedNode src) ix
            bump k e = mkBinOp BSub (mkBinOp BAdd e (mkLit k)) (mkLit k)
         in foldl' (\e k -> bump k e) base [1.0 .. 26.0 :: Double]
      nU = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh8 b (bigExpr inX (RIxVar (nameOf b) sh8))
      nV = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh8 b (bigExpr nU (RIxVar (nameOf b) sh8))
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = cpuILPCostModel,
            p1HardwareProfile = HWProfileCPU defaultCPUProfile,
            p1SolverConfig = defaultSolverConfig,
            p1EnableHorizontal = True,
            p1EnableDiagonal = True,
            p1EnableLayoutOpt = False,
            p1EnableTriangleCuts = False,
            p1ContractTopK = 1,
            p1MaxClusterSize = 8,
            p1MaxHorizDegree = 8,
            p1TargetCUDA = False,
            p1UseParallel = True,
            p1SyncPenalty = 0.0
          }
      fg = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv [SomeRawNode nV]
      pce = buildPhase1CostEnv p1Cfg fg
      epr = analyzeEdgePrune p1Cfg fg pce 8
      -- Give u and v asymmetric [estPi, lstPi] windows where estPi(v) > lstPi(u)
      -- OR estPi(v) == 2 while estPi(u) == 0, lstPi(u) == 1 (tight upper bound on u, higher lower bound on v)!
      nodeIds = [fgnId n | n <- IM.elems (fgNodes fg), fgnKind n /= NKInput]
      (uId, vId) = case nodeIds of
        (a : b : _) -> (a, b)
        _ -> (0, 0)
      estPi :: Int -> Int
      estPi nid = if nid == vId then 2 else 0
      lstPi :: Int -> Int
      lstPi nid = if nid == uId then 1 else 2 + extraHi
      gd = computeGreedyDecisions p1Cfg fg pce epr (const True) (const True) (const True) estPi lstPi
      piMap = gdPiMap gd
      allFused = Set.toList (gdFusedEdges gd) <> Set.toList (gdRowLocalEdges gd) <> Set.toList (gdHorizEdges gd)
  -- For EVERY fused pair (a, b), pi(a) MUST equal pi(b)!
  forM_ allFused $ \(a, b) ->
    IM.lookup a piMap === IM.lookup b piMap
  -- Every executed node must stay within [estPi, lstPi]
  forM_ nodeIds $ \nid ->
    case IM.lookup nid piMap of
      Nothing -> pure ()
      Just p -> do
        assert (p >= fromIntegral (estPi nid))
        assert (p <= fromIntegral (lstPi nid))

--------------------------------------------------------------------------------
-- Bug 5: Bool-Binding Element Type Misdetection in Phase-3 LoopModel
--------------------------------------------------------------------------------

-- | A ClusterFor whose first binding is a Bool predicate followed by a Double
-- or Float compute binding must NOT be profiled as 1-byte "bool" (which
-- disables SIMD vectorization).
hprop_bug5_phase3_bool_binding_vectorization :: Property
hprop_bug5_phase3_bool_binding_vectorization = withTests 20 . property $ do
  thresh <- forAll (Gen.double (Range.linearFrac (-5.0) 5.0))
  let sh64 = six @(IxFin 64)
      inX = mkInput @_ @Double "x_bool" sh64
      dBool = rawNodeDigest (withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh64 b (mkCmp CGt (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh64)) (mkLit thresh)))
      dVal = rawNodeDigest (withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh64 b (mkBinOp BMul (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh64)) (mkLit (2.0 :: Double))))
      cl =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bB (sc2 :: Scope l1) ->
            let ixV1 = sinkName (nameOf bIx) :: Name IxR l1
             in withFresh sc2 $ \bV sc3 ->
                  withExtVoid sc3 $
                    let ixV = sinkName ixV1
                        b1 =
                          SomeClusterBinding
                            dBool
                            (sinkName (nameOf bB))
                            False
                            64
                            1
                            (mkCmp CGt (mkIndex (sinkClosedNode inX) (RIxVar ixV sh64)) (mkLit thresh))
                        b2 =
                          SomeClusterBinding
                            dVal
                            (nameOf bV)
                            True
                            64
                            8
                            (mkSelect
                              (mkCmp CGt (mkIndex (sinkClosedNode inX) (RIxVar ixV sh64)) (mkLit thresh))
                              (mkBinOp BMul (mkIndex (sinkClosedNode inX) (RIxVar ixV sh64)) (mkLit (2.0 :: Double)))
                              (mkLit (0.0 :: Double)))
                     in mkClusterFor sc3 0 sh64 64 ixV [b1, b2]
  case extractElementwiseProfile emptyDimEnv cl of
    Nothing -> failure
    Just ep -> do
      epScalarKind ep === SKFloat64
  let p3Cfg = defaultPhase3Config (HWProfileCPU defaultCPUProfile)
      sched = solvePhase3ForCluster p3Cfg emptyDimEnv cl
  assert (scheduleIsVectorized sched)

--------------------------------------------------------------------------------
-- Bug 6: Left-Biased Layout Pinning Overwrite in Nested CospanSolve
--------------------------------------------------------------------------------

-- | Nested CSSeries/CSRepeat boundary enumeration must never overwrite a
-- layout already pinned by an enclosing scope (pinnedL).
hprop_bug6_cospan_pinned_layout_preserved :: Property
hprop_bug6_cospan_pinned_layout_preserved = withTests 20 . property $ do
  let sh = SIxProd (six @(IxFin 32)) (six @(IxFin 32))
      inA = mkInput @_ @Double "a_pin" sh
      n1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh b (mkBinOp BAdd (mkIndex (sinkClosedNode inA) (RIxVar (nameOf b) sh)) (mkLit (1.0 :: Double)))
      -- Transpose read so n1 has multiple candidate layouts (row-major & col-major)!
      n2 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh
           in mkFor sh b (mkIndex (sinkClosedNode n1) (RIxPair (RIxSnd ix) (RIxFst ix)))
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = cpuILPCostModel,
            p1HardwareProfile = HWProfileCPU defaultCPUProfile,
            p1SolverConfig = defaultSolverConfig,
            p1EnableHorizontal = False,
            p1EnableDiagonal = False,
            p1EnableLayoutOpt = True,
            p1EnableTriangleCuts = False,
            p1ContractTopK = 1,
            p1MaxClusterSize = 8,
            p1MaxHorizDegree = 8,
            p1TargetCUDA = False,
            p1UseParallel = True,
            p1SyncPenalty = 0.0
          }
      fg = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv [SomeRawNode n2]
      n1Id = case [fgnId n | n <- IM.elems (fgNodes fg), fgnDigest n == rawNodeDigest n1] of
        (i : _) -> i
        [] -> -1
      outerPin :: IM.IntMap TensorLayout
      outerPin = IM.singleton n1Id (colMajorLayout 2)
      assignments = enumerateBoundaryLayouts p1Cfg fg outerPin [n1Id]
      merged = map (IM.union outerPin) assignments
  assert (not (null merged))
  -- Every resulting pin map MUST preserve outerPin!
  forM_ merged $ \mp ->
    IM.lookup n1Id mp === Just (colMajorLayout 2)

--------------------------------------------------------------------------------
-- Bug 7: pack2DStripMilp Unaligned Truncation & Sparse Interval IDs
--------------------------------------------------------------------------------

-- | pack2DStripMilp must handle non-contiguous interval IDs (not just [0..n-1])
-- and unaligned theoPeak/bestPeak without silently dropping intervals or
-- truncating hiPeak below a buffer's aligned size.
hprop_bug7_strip_pack_unaligned_and_sparse_ids :: Property
hprop_bug7_strip_pack_unaligned_and_sparse_ids = withTests 20 . property $ do
  idBase <- forAll (Gen.int (Range.linear 10 50))
  -- Classic 3-interval fragmentation instance:
  --   A: [0, 1] size 128
  --   B: [1, 2] size 64
  --   C: [2, 3] size 128
  --   D: [0, 3] size 64
  -- Theoretical peak = 256 (at t=1: A+B+D=256, at t=2: B+C+D=256).
  -- Bad heuristic hint places A@0, B@128, D@192, C@256 -> peak = 384!
  -- Optimal 2D packing places D@0, A@64, B@192, C@64 -> peak = 256 < 384!
  let iA = idBase
      iB = idBase + 3
      iC = idBase + 7
      iD = idBase + 11
      rawIntervals =
        [ (iA, (0, 1, BufTagExtra 0, 128)),
          (iB, (1, 2, BufTagExtra 1, 64)),
          (iC, (2, 3, BufTagExtra 2, 128)),
          (iD, (0, 3, BufTagExtra 3, 64))
        ]
      hintOffs = IM.fromList [(iA, 0), (iB, 128), (iD, 192), (iC, 256)]
      -- Pass unaligned theoPeak = 250, bestPeak = 380 -> should still find optimal 256 covering ALL 4 sparse IDs!
      mRes = pack2DStripMilp defaultSolverConfig 250 380 hintOffs rawIntervals
  case mRes of
    Nothing -> do
      annotate "pack2DStripMilp returned Nothing on an improvable sparse-ID / unaligned instance"
      failure
    Just (offs, pk) -> do
      -- Must contain ALL 4 sparse IDs, NOT [0..3]!
      forM_ [iA, iB, iC, iD] $ \iid ->
        assert (IM.member iid offs)
      assert (pk <= 256)
      assert (pk `mod` 64 == 0)

--------------------------------------------------------------------------------
-- Bug 8: Phase-3 Complex CPU Fallback Register Overflow & GPU Empty blkCands
--------------------------------------------------------------------------------

-- | (a) fallbackCPUContractionSchedule must respect cpuNumVecRegs for complex
--       types on 16-register AVX2 CPUs.
--   (b) solvePhase3GPUElementwiseTopK must produce a validateClusterSchedule-
--       passing schedule even when gpuMaxThreadsPerBlock == 64.
hprop_bug8_phase3_fallback_hardware_limits :: Property
hprop_bug8_phase3_fallback_hardware_limits = withTests 20 . property $ do
  nElems <- forAll (Gen.int (Range.linear 256 4096))
  -- (a) Complex Double fallback on AVX2 (16 vector regs, 32-byte SIMD -> vecW = 4)
  let avx2Cpu = defaultCPUProfile {cpuNumVecRegs = 16, cpuSimdBytes = 32}
      cdComplex =
        ContractionDims
          { cdBatch = 1,
            cdM = 64,
            cdN = 64,
            cdK = 64,
            cdScalarKind = SKComplex64,
            cdIsStandardSR = True,
            cdHasPrologue = False,
            cdHasEpilogue = False
          }
      fbSched = fallbackCPUContractionSchedule avx2Cpu cdComplex
  case cmsRegTile fbSched of
    [mr, nr] -> do
      let vecW = max 1 (cmsVecWidth fbSched)
          nVecs = (nr + vecW - 1) `div` vecW
          regsUsed = 2 * mr * nVecs + nVecs + 2
      assert (regsUsed <= cpuNumVecRegs avx2Cpu)
    other -> do
      annotate ("unexpected cmsRegTile: " <> show other)
      failure
  -- (b) GPU elementwise with gpuMaxThreadsPerBlock = 64 and totalElems >= 256
  let smallGpu = a100Profile {gpuMaxThreadsPerBlock = 64}
      p3GpuCfg = defaultPhase3Config (HWProfileGPU smallGpu)
      ep =
        ElementwiseProfile
          { epDims = [nElems],
            epScalarKind = SKFloat64,
            epFlopsPerElem = 4.0,
            epNumLoads = 2,
            epNumStores = 1,
            epHasTranspose = False,
            epHasInnerReduce = False,
            epHasStencil = False
          }
      gpuTopK = solvePhase3GPUElementwiseTopK p3GpuCfg smallGpu 2 ep
  assert (not (null gpuTopK))
  forM_ gpuTopK $ \(_, gms) ->
    either (\e -> annotate e >> failure) pure (validateClusterSchedule (HWProfileGPU smallGpu) (ClusterScheduleGPU gms))

--------------------------------------------------------------------------------
-- Bug 9: Greedy Fallback Drops Custom ilpMaxClusterSize & Cost Model
--------------------------------------------------------------------------------

-- | When optimizeToClusterPlan falls back to ILPTierGreedy on solver error,
-- it must preserve caller-configured ilpMaxClusterSize (not widen it to 16).
hprop_bug9_greedy_fallback_preserves_config :: Property
hprop_bug9_greedy_fallback_preserves_config = withTests 10 . property $ do
  maxSz <- forAll (Gen.int (Range.linear 2 3))
  let sh8 = six @(IxFin 8)
      inX = mkInput @_ @Double "x_fb" sh8
      mkStep :: RawNode VoidS (IxFin 8) Double -> Int -> RawNode VoidS (IxFin 8) Double
      mkStep prev k = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let base = mkIndex (sinkClosedNode prev) (RIxVar (nameOf b) sh8)
              bump j e = mkBinOp BSub (mkBinOp BAdd e (mkLit j)) (mkLit j)
              padded = foldl' (\e j -> bump j e) base [1.0 .. 26.0 :: Double]
           in mkFor sh8 b (mkBinOp BAdd padded (mkLit (fromIntegral k :: Double)))
      n1 = mkStep inX (1 :: Int)
      n2 = mkStep n1 2
      n3 = mkStep n2 3
      n4 = mkStep n3 4
      n5 = mkStep n4 5
      -- Inject +Infinity into cpuSyncBarrierNs so p1SyncPenalty = +Infinity
      -- trips HiGHS validateFiniteProblem in Phase1MILP while Greedy (which
      -- ignores p1SyncPenalty) runs with a 100% finite cost model and actively
      -- fuses n1..n5 up to ilpMaxClusterSize (would collapse all 5 into 1
      -- cluster if mkGreedyFallbackConfig dropped ilpMaxClusterSize to 16).
      infBarrierHw = HWProfileCPU (defaultCPUProfile {cpuSyncBarrierNs = 1.0 / 0.0})
      badCfg =
        defaultCPUILPConfig
          { ilpHardwareProfile = infBarrierHw,
            ilpAutoCalibrateCostModel = False,
            ilpCostModel = cpuILPCostModel,
            ilpMaxClusterSize = maxSz,
            ilpFallbackOnTimeout = True
          }
      fbCfg = mkGreedyFallbackConfig badCfg
      plan = optimizeToClusterPlan badCfg defaultPlanConfig emptyDimEnv n5
  -- Direct check: mkGreedyFallbackConfig preserves caller-configured fields
  ilpMaxClusterSize fbCfg === maxSz
  ilpAutoCalibrateCostModel fbCfg === False
  ilpOptTier fbCfg === ILPTierGreedy
  -- End-to-end check: fallback ran, actively fused, AND respected maxSz
  assert (isUsedFallback (cpStats plan))
  assert (any (\case ClusterFor {cfBindings = bs} -> length bs == maxSz; _ -> False) (cpClusters plan))
  forM_ (cpClusters plan) $ \case
    ClusterFor {cfBindings = bs} -> assert (length bs <= maxSz)
    _ -> pure ()

--------------------------------------------------------------------------------
-- Bug 10: Sparse Wave IDs Over-Count Barriers in Estimate.planWaveCount
--------------------------------------------------------------------------------

-- | estimateClusterPlanRuntime must count distinct populated waves (IS.size),
-- not (maximum - minimum + 1), when cpClusterWaves has sparse wave indices.
hprop_bug10_sparse_wave_count_exact :: Property
hprop_bug10_sparse_wave_count_exact = withTests 25 . property $ do
  gap <- forAll (Gen.int (Range.linear 2 10))
  let sh2048 = six @(IxFin 2048)
      inX = mkInput @_ @Double "x_wv" sh2048
      n0 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh2048 b (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh2048)) (mkLit (1.0 :: Double)))
      n1 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh2048 b (mkBinOp BMul (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh2048)) (mkLit (2.0 :: Double)))
      mkCl cid node =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
               in mkClusterFor sc2 cid sh2048 2048 ixV [SomeClusterBinding (rawNodeDigest node) (nameOf bSc) True 2048 8 (mkIndex (sinkClosedNode inX) (RIxVar ixV sh2048))]
      c0 = mkCl 0 n0
      c1 = mkCl 1 n1
      -- Sparse wave IDs: wave 0 and wave (1 + gap) -> only 2 distinct waves -> 1 barrier!
      plan =
        ClusterPlan
          { cpRootDigest = rawNodeDigest n1,
            cpOutputList = [rawNodeDigest n1],
            cpOutputDigests = Set.singleton (rawNodeDigest n1),
            cpOutputSlices = Map.empty,
            cpAliases = emptyDigestAliases,
            cpClusters = [c0, c1],
            cpSlots = Map.empty,
            cpStepSlots = IM.empty,
            cpExtraOffsets = IM.empty,
            cpLayouts = Map.empty,
            cpLayoutDims = Map.empty,
            cpSchedules = IM.empty,
            cpStepSchedules = Map.empty,
            cpHardware = Just (HWProfileCPU defaultCPUProfile),
            cpScratchBytes = 0,
            cpIsStatic = True,
            cpIsWavePacked = True,
            cpClusterWaves = IM.fromList [(0, 0), (1, 1 + gap)],
            cpTopoWitness = Nothing,
            cpStats = emptyILPStats
          }
      est = estimateClusterPlanRuntime (HWProfileCPU defaultCPUProfile) True True emptyDimEnv plan
  -- Exactly 2 distinct waves => 1 barrier (NOT 1 + gap barriers!)
  preNumBarriers est === 1
