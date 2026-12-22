{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Targeted Hedgehog property tests covering the 8 correctness issues
-- identified during the ILP optimization pipeline audit.
module Test.Janus.Tensor.OptProps.ILPAudit
  ( hprop_audit1_phase2_effectful_kernel_order_and_waves,
    hprop_audit2_kernel_prim_scratch_zero_copy_transpose_layout,
    hprop_audit3_cospan_repeat_extra_roots_and_pinned_layout,
    hprop_audit4_assoc_unpack_and_root_dps_mutex_soundness,
    hprop_audit5_all_expr_indices_read_mtab_index,
    hprop_audit6_dynamic_shape_unbound_dim_safety,
    hprop_audit7_inlined_diamond_linear_and_greedy_rowlocal_budget,
    hprop_audit8_gpu_contraction_fallback_hardware_limits,
  )
where

import Control.Monad (forM_)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (elemIndex)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Hardware
  ( GPUProfile (..),
    HardwareProfile (..),
    MathPrecisionPolicy (..),
    WMMAShape (..),
    a100Profile,
    defaultCPUProfile,
  )
import Janus.Tensor.Compile.Algebra.GraphDecomp
  ( CospanF (..),
    CospanTree (..),
    RepeatSpec (..),
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SomeClusterBinding (..),
    assignClusterWavesWith,
    clusterExtraScratchBytes,
    clusterId,
    clusterManifestOutputs,
    mkClusterFor,
    mkClusterKernelPrim,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPOptTier (..),
    cpuILPCostModel,
    defaultCPUILPConfig,
    greedyCPUILPConfig,
    optimizeNodeILP,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( IndexWalkPolicy (..),
    ScalarKind (..),
    allExprIndices,
  )
import Janus.Tensor.Compile.ILP.EdgePrune (analyzeEdgePrune, buildPhase1CostEnv)
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    Phase1Solution (..),
    SomeRawNode (..),
    extractFusionGraphMulti,
  )
import Janus.Tensor.Compile.ILP.Greedy (GreedyDecisions (..), computeGreedyDecisions)
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    fallbackGPUContractionSchedule,
  )
import Janus.Tensor.Compile.ILP.Phase1
  ( CospanCtx (..),
    solveCospanTreeWithCtx,
  )
import Janus.Tensor.Compile.ILP.Reconstruct (patchKernelPrimScratch)
import Janus.Tensor.Compile.ILP.Schedule
  ( Phase2Result (..),
    defaultPhase2Config,
    scheduleClustersSerial,
    scheduleClustersWavefront,
  )
import Janus.Tensor.Compile.ILP.Solver (defaultSolverConfig)
import Janus.Tensor.Compile.Layout
  ( TensorLayout (..),
    colMajorLayout,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Liveness (align64)
import Janus.Tensor.Compile.LoopSchedule
  ( ClusterSchedule (..),
    GPUMicroSchedule (..),
    validateClusterSchedule,
  )
import Janus.Tensor.Compile.Verified
  ( emptyDigestAliases,
    insertDigestAlias,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.Custom
  ( KernelPrimSpec (..),
    OutIdx (..),
    PrimPurity (..),
    mkKernelPrimCPU,
  )
import Janus.Tensor.Foil
  ( DExt,
    ExtEvidence (..),
    S (VoidS),
    Scope,
    dExtFromVoid,
    emptyScope,
    nameOf,
    sinkName,
    withFresh,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    HNodeArgs (..),
    KernelCall (..),
    RawExpr,
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkFor,
    mkIndex,
    mkInput,
    mkKernelCall,
    mkKernelPrimOut,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReduce,
    mkRunAccum,
    mkSelect,
    rawNodeDigest,
    sinkClosedNode,
  )
import Janus.Tensor.Index (IxDyn, IxFin, IxProd, SIx (..), emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    defaultCompileConfig,
    evalTensorIO,
  )
import Test.Janus.Tensor.OptProps.Gen (MonoidChoice (..), rawNodeToTab, reifyMonoidChoice)
import Test.Janus.Tensor.OptProps.RefEval (evalRefNode)
import Test.Janus.Tensor.OptProps.Verify (verifyClusterPlan)

withExtVoid :: forall l r. Scope l -> ((DExt VoidS l) => r) -> r
withExtVoid _ k = case dExtFromVoid @l of
  Ext -> k

--------------------------------------------------------------------------------
-- Audit 1: Phase-2 & Wavefront Preserve PrimEffectful Kernel Ordering
--------------------------------------------------------------------------------

-- | Two independent PrimEffectful ClusterKernelPrim clusters (where reversing
-- them reduces peak scratchpad memory!) must keep strict e1 < e2 order under
-- both scheduleClustersSerial and scheduleClustersWavefront, and strict
-- wave(e1) < wave(e2) under assignClusterWavesWith and wavefront scheduling.
hprop_audit1_phase2_effectful_kernel_order_and_waves :: Property
hprop_audit1_phase2_effectful_kernel_order_and_waves = withTests 20 . property $ do
  extra2 <- forAll (Gen.element [4096, 8192, 16384 :: Int])
  let sh16 = six @(IxFin 16)
      sh256 = six @(IxFin 256)
      inX = mkInput @_ @Double "x_eff" sh16
      effSpec1 :: KernelPrimSpec '[ '(IxFin 16, Double)] '[ '(IxFin 256, Double)]
      effSpec1 = (mkKernelPrimCPU "eff_k1" sh256 (\_ _ -> pure ())) {kpPurity = PrimEffectful}
      effSpec2 :: KernelPrimSpec '[ '(IxFin 16, Double)] '[ '(IxFin 16, Double)]
      effSpec2 = (mkKernelPrimCPU "eff_k2" sh16 (\_ _ -> pure ())) {kpPurity = PrimEffectful}
      call1 = mkKernelCall effSpec1 (HNCons inX HNNil)
      call2 = mkKernelCall effSpec2 (HNCons inX HNNil)
      n1 = mkKernelPrimOut call1 OZ
      n2 = mkKernelPrimOut call2 OZ
      d1 = rawNodeDigest n1
      d2 = rawNodeDigest n2
      -- Executing e1 (writes 2048 B) before e2 (needs extra2 transient scratch)
      -- peaks at 2048 + 128 + extra2, whereas reversing to e2 -> e1 peaks at
      -- 128 + extra2. Phase-2 MUST NOT reorder e2 before e1!
      cl1 = mkClusterKernelPrim 0 (kcDigest call1) call1 [(d1, 256, 8)] IM.empty 0
      cl2 = mkClusterKernelPrim 1 (kcDigest call2) call2 [(d2, 16, 8)] IM.empty extra2
      nSink = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16
           in mkFor sh16 b $
                mkBinOp BAdd
                  (mkIndex (sinkClosedNode n1) (RIxFromOrd sh256 (mkOrd ix)))
                  (mkIndex (sinkClosedNode n2) ix)
      dSink = rawNodeDigest nSink
      clSink =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
                  ix = RIxVar ixV sh16
                  eSink =
                    mkBinOp BAdd
                      (mkIndex (sinkClosedNode n1) (RIxFromOrd sh256 (mkOrd ix)))
                      (mkIndex (sinkClosedNode n2) ix)
               in mkClusterFor sc2 2 sh16 16 ixV [SomeClusterBinding dSink (nameOf bSc) True 16 8 eSink]
      clusters0 = [cl1, cl2, clSink]
      outDigs = Set.singleton dSink

  -- 1. Serial Phase-2 MILP/OrderIdeal must preserve cl1 before cl2
  let serRes =
        scheduleClustersSerial
          defaultPhase2Config
          Map.empty
          Map.empty
          True
          defaultSolverConfig
          outDigs
          emptyDigestAliases
          clusters0
      serIds = map clusterId (p2Clusters serRes)
  assert (elemIndex 0 serIds < elemIndex 1 serIds)

  -- 2. assignClusterWavesWith must put cl1 in an earlier wave than cl2
  let waved = assignClusterWavesWith emptyDigestAliases Map.empty Map.empty clusters0
      waveMapDirect = IM.fromList [(clusterId cl, w) | (w, cl) <- waved]
  assert (IM.lookup 0 waveMapDirect < IM.lookup 1 waveMapDirect)

  -- 3. Wavefront Phase-2 must preserve cl1 before cl2 AND wave(cl1) < wave(cl2)
  let wfRes =
        scheduleClustersWavefront
          defaultPhase2Config
          Map.empty
          Map.empty
          True
          defaultSolverConfig
          outDigs
          emptyDigestAliases
          clusters0
      wfIds = map clusterId (p2Clusters wfRes)
  assert (elemIndex 0 wfIds < elemIndex 1 wfIds)
  case (elemIndex 0 wfIds, elemIndex 1 wfIds, p2Waves wfRes) of
    (Just idx0, Just idx1, Just wMap) ->
      assert (IM.lookup idx0 wMap < IM.lookup idx1 wMap)
    _ -> failure

--------------------------------------------------------------------------------
-- Audit 2: patchKernelPrimScratch Raw-First Zero-Copy Transpose Layout Lookup
--------------------------------------------------------------------------------

-- | When a ClusterKernelPrim consumes a zero-copy-transposed buffer B -> A
-- (B aliased to A), patchKernelPrimScratch must look up raw B's layout first
-- (matching digestLayoutInfo) rather than canonical A's layout.
hprop_audit2_kernel_prim_scratch_zero_copy_transpose_layout :: Property
hprop_audit2_kernel_prim_scratch_zero_copy_transpose_layout = withTests 20 . property $ do
  baseExtra <- forAll (Gen.element [0, 64, 128 :: Int])
  let sh8 = six @(IxFin 8)
      sh88 = SIxProd sh8 sh8
      inX = mkInput @_ @Double "x_kp" sh88
      nA = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh88 b (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh88)) (mkLit (1.0 :: Double)))
      nB = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh88
           in mkFor sh88 b (mkIndex (sinkClosedNode nA) (RIxPair (RIxSnd ix) (RIxFst ix)))
      dA = rawNodeDigest nA
      dB = rawNodeDigest nB
      kpSpec :: KernelPrimSpec '[ '(IxProd (IxFin 8) (IxFin 8), Double)] '[ '(IxProd (IxFin 8) (IxFin 8), Double)]
      kpSpec = mkKernelPrimCPU "kp_zctr" sh88 (\_ _ -> pure ())
      call = mkKernelCall kpSpec (HNCons nB HNNil)
      nKP = mkKernelPrimOut call OZ
      clKP = mkClusterKernelPrim 0 (kcDigest call) call [(rawNodeDigest nKP, 64, 8)] IM.empty baseExtra
      aliases = either (error "alias failed") id (insertDigestAlias dB dA emptyDigestAliases)

  -- Case 1: A is row-major (absent from layouts), B is col-major zero-copy view of A!
  -- Must allocate staging scratch = align64 (64 * 8) = 512 bytes for argument B!
  let lays1 = Map.singleton dB (colMajorLayout 2)
      dims1 = Map.singleton dB [8, 8]
      patched1 = patchKernelPrimScratch aliases lays1 dims1 clKP
  clusterExtraScratchBytes patched1 === baseExtra + align64 (64 * 8)

  -- Case 2: A is col-major, B is row-major zero-copy view of A!
  -- Raw B is row-major so NO staging scratch should be added!
  let lays2 = Map.fromList [(dA, colMajorLayout 2), (dB, rowMajorLayout 2)]
      dims2 = Map.fromList [(dA, [8, 8]), (dB, [8, 8])]
      patched2 = patchKernelPrimScratch aliases lays2 dims2 clKP
  clusterExtraScratchBytes patched2 === baseExtra

--------------------------------------------------------------------------------
-- Audit 3: CSRepeat Preserves Enclosing ccExtraRoots & Outer Pinned Layouts
--------------------------------------------------------------------------------

-- | solveCospanTreeWithCtx on CSRepeat must:
--   (1) materialize any node in enclosing ccExtraRoots even if inside a middle block;
--   (2) honor outerPin on lastB even when it differs from entryB's layout (no
--       unsound layout transport!).
hprop_audit3_cospan_repeat_extra_roots_and_pinned_layout :: Property
hprop_audit3_cospan_repeat_extra_roots_and_pinned_layout = withTests 10 . property $ do
  let sh16 = six @(IxFin 16)
      sh16x16 = SIxProd sh16 sh16
      inA = mkInput @_ @Double "a_rep" sh16x16
      -- Prefix p0 (boundary into block 0)
      mkStep :: RawNode VoidS (IxProd (IxFin 16) (IxFin 16)) Double -> RawNode VoidS (IxProd (IxFin 16) (IxFin 16)) Double
      mkStep prev = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16x16
           in mkFor sh16x16 b (mkBinOp BAdd (mkIndex (sinkClosedNode prev) (RIxPair (RIxSnd ix) (RIxFst ix))) (mkLit (1.0 :: Double)))
      -- Build 2-node block (mid_k -> exit_k) repeated 4 times
      mkBlock prev =
        let midN = withFresh emptyScope $ \b sc ->
              withExtVoid sc $
                let ix = RIxVar (nameOf b) sh16x16
                 in mkFor sh16x16 b (mkBinOp BMul (mkIndex (sinkClosedNode prev) ix) (mkLit (2.0 :: Double)))
            exitN = mkStep midN
         in (midN, exitN)
      p0 = mkStep inA
      (m0, e0) = mkBlock p0
      (m1, e1) = mkBlock e0
      (m2, e2) = mkBlock e1
      (m3, e3) = mkBlock e2
      suff = mkStep e3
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
      fg = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv [SomeRawNode suff]
      idOf nd = case [fgnId n | n <- IM.elems (fgNodes fg), fgnDigest n == rawNodeDigest nd] of
        (i : _) -> i
        [] -> error "missing node in fg"
      inId = idOf inA
      p0Id = idOf p0
      (m0Id, e0Id) = (idOf m0, idOf e0)
      (m1Id, e1Id) = (idOf m1, idOf e1)
      (m2Id, e2Id) = (idOf m2, idOf e2)
      (m3Id, e3Id) = (idOf m3, idOf e3)
      suffId = idOf suff
      rSpec =
        RepeatSpec
          { rsCount = 4,
            rsCanonNodes = [m0Id, e0Id],
            rsEntryBoundary = [p0Id],
            rsExitBoundary = [e0Id],
            rsLastBoundary = [e3Id],
            rsInvariantPorts = [],
            rsPrefixNodes = [p0Id],
            rsSuffixNodes = [suffId],
            rsBlockMaps =
              [ IM.fromList [(p0Id, p0Id), (m0Id, m0Id), (e0Id, e0Id)],
                IM.fromList [(p0Id, e0Id), (m0Id, m1Id), (e0Id, e1Id)],
                IM.fromList [(p0Id, e1Id), (m0Id, m2Id), (e0Id, e2Id)],
                IM.fromList [(p0Id, e2Id), (m0Id, m3Id), (e0Id, e3Id)]
              ],
            rsBlockNodes = [[m0Id, e0Id], [m1Id, e1Id], [m2Id, e2Id], [m3Id, e3Id]]
          }
      tree =
        FixCospan
          ( CSRepeat
              rSpec
              (FixCospan (CSLeaf [inId, p0Id]))
              (FixCospan (CSLeaf [p0Id, m0Id, e0Id]))
              (FixCospan (CSLeaf [e3Id, suffId]))
          )
      -- Pin entryB = row-major AND lastB = col-major, AND mark m1Id as an
      -- enclosing ccExtraRoots node (would be fused/inlined if dropped!).
      ctx =
        CospanCtx
          { ccCidBase = 0,
            ccPromotedInputs = IS.empty,
            ccExtraRoots = IS.singleton m1Id,
            ccPinnedLayouts = IM.fromList [(p0Id, rowMajorLayout 2), (e3Id, colMajorLayout 2)]
          }
  sol <- either (\e -> annotate e >> failure) pure (solveCospanTreeWithCtx p1Cfg fg tree ctx)
  let aliases = p1Aliases sol
      manifestDigs = Set.fromList [resolveDigestKey aliases d | cl <- p1Clusters sol, (d, _, _) <- clusterManifestOutputs cl]
  -- (1) Enclosing ccExtraRoots node m1 MUST be materialized!
  assert (Set.member (resolveDigestKey aliases (rawNodeDigest m1)) manifestDigs)
  -- (2) Outer pinned colMajorLayout on lastB (e3) MUST be honored!
  Map.lookup (resolveDigestKey aliases (rawNodeDigest e3)) (p1Layouts sol) === Just (colMajorLayout 2)

--------------------------------------------------------------------------------
-- Audit 4: AssocScan-Unpack & Root-DPS Mutual Exclusion Soundness
--------------------------------------------------------------------------------

-- | (a) NAssocScan -> unpack NFor -> consumer that also reads/reduces unpack
--       must verify cleanly and match evalRefNode across ILP tiers.
--   (b) Root disjoint-slice NFor over row-local-eligible producers must never
--       delete a fused ClusterRowLocal and must match evalRefNode.
hprop_audit4_assoc_unpack_and_root_dps_mutex_soundness :: Property
hprop_audit4_assoc_unpack_and_root_dps_mutex_soundness = withTests 15 . property $ do
  tier <- forAll (Gen.element [ILPTierGreedy, ILPTierFast, ILPTierBalanced])
  shift <- forAll (Gen.double (Range.linearFrac 0.25 2.0))
  let cfg =
        (defaultCPUILPConfig {ilpOptTier = tier})
          { ilpEnableHorizontalFusion = tier /= ILPTierGreedy,
            ilpEnableDiagonalFusion = tier /= ILPTierGreedy,
            ilpEnableLayoutOpt = tier /= ILPTierGreedy,
            ilpEnableLoopSchedule = tier /= ILPTierGreedy,
            ilpEnablePeakMemSchedule = tier /= ILPTierGreedy
          }
      -- Part (a): NAssocScan -> unpack NFor -> multi-tap consumer + reduction
      sh16 = six @(IxFin 16)
      sh4 = six @(IxFin 4)
      sh16x4 = SIxProd sh16 sh4
      inX = mkInput @_ @Double "x_au" sh16
      scanN = mkAssocScan (reifyMonoidChoice MonSum) sh16 inX
      unpackN = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16x4
              sVal = mkIndex (sinkClosedNode scanN) (RIxFst ix)
              cOrd = mkCast @Int64 @Double (mkOrd (RIxSnd ix))
           in mkFor sh16x4 b (mkBinOp BAdd sVal (mkBinOp BMul cOrd (mkLit shift)))
      consN = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16x4
              a1 = mkIndex (sinkClosedNode unpackN) ix
              revCol = RIxFromOrd sh4 (mkBinOp BSub (mkLit (3 :: Int64)) (mkOrd (RIxSnd ix)))
              a2 = mkIndex (sinkClosedNode unpackN) (RIxPair (RIxFst ix) revCol)
              red = withFresh sc $ \bR scR ->
                withExtVoid scR $
                  mkReduce (reifyMonoidChoice MonSum) sh4 bR
                    (mkIndex (sinkClosedNode unpackN) (RIxPair (RIxFst (RIxVar (sinkName (nameOf b)) sh16x4)) (RIxVar (nameOf bR) sh4)))
           in mkFor sh16x4 b (mkBinOp BAdd (mkBinOp BAdd a1 a2) (mkBinOp BMul (mkLit (0.1 :: Double)) red))
  planA <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv consN)
  either (\e -> annotate ("verifyClusterPlan (a): " <> e) >> failure) pure (verifyClusterPlan planA)
  let valsA = VS.generate 16 (\i -> fromIntegral (i + 1) * 0.5 :: Double)
      hInA = Map.singleton "x_au" (HostInput sh16 valsA)
  refA <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInA consN)
  gotA <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = cfg}) emptyDimEnv hInA (rawNodeToTab consN)
  assert (VS.length gotA == VS.length refA)
  assert (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-9) gotA refA))

  -- Part (b): Row-local-eligible 2D producers concatenated by root disjoint-slice NFor
  let sh8 = six @(IxFin 8)
      sh8x16 = SIxProd sh8 sh16
      sh16x16 = SIxProd sh16 sh16
      inM = mkInput @_ @Double "m_dps" sh8x16
      p1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8x16
           in mkFor sh8x16 b (mkBinOp BAdd (mkIndex (sinkClosedNode inM) ix) (mkLit shift))
      -- Row-local reversed read of p1 -> row-local eligible!
      p2 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8x16
              revC = RIxFromOrd sh16 (mkBinOp BSub (mkLit (15 :: Int64)) (mkOrd (RIxSnd ix)))
           in mkFor sh8x16 b (mkBinOp BMul (mkIndex (sinkClosedNode p1) (RIxPair (RIxFst ix) revC)) (mkLit (2.0 :: Double)))
      -- Root disjoint-slice concat of p1 (first 128 elems) and p2 (next 128 elems)
      rootCat = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16x16
              o = mkOrd ix
              isFirst = mkCmp CLt o (mkLit (128 :: Int64))
              e1 = mkIndex (sinkClosedNode p1) (RIxFromOrd sh8x16 o)
              e2 = mkIndex (sinkClosedNode p2) (RIxFromOrd sh8x16 (mkBinOp BSub o (mkLit (128 :: Int64))))
           in mkFor sh16x16 b (mkSelect isFirst e1 e2)
  planB <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv rootCat)
  either (\e -> annotate ("verifyClusterPlan (b): " <> e) >> failure) pure (verifyClusterPlan planB)
  let valsB = VS.generate 128 (\i -> fromIntegral (i + 1) * 0.25 :: Double)
      hInB = Map.singleton "m_dps" (HostInput sh8x16 valsB)
  refB <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInB rootCat)
  gotB <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = cfg}) emptyDimEnv hInB (rawNodeToTab rootCat)
  assert (VS.length gotB == VS.length refB)
  assert (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-9) gotB refB))

--------------------------------------------------------------------------------
-- Audit 5: Cost.allExprIndices Must Traverse EReadMTab Index Expressions
--------------------------------------------------------------------------------

-- | allExprIndices with iwpAllowSTReads = True must inspect RawIx inside
-- EReadMTab (so an out-of-row EIndex nested inside RIxFromOrd cannot bypass
-- isRowLocalEdge!).
hprop_audit5_all_expr_indices_read_mtab_index :: Property
hprop_audit5_all_expr_indices_read_mtab_index = withTests 20 . property $ do
  c <- forAll (Gen.int (Range.linear 0 7))
  let sh8 = six @(IxFin 8)
      inIdx = mkInput @_ @Int64 "idx_mtab" sh8
      targetDig = rawNodeDigest inIdx
      pol = IndexWalkPolicy {iwpAllowReduce = const True, iwpAllowSTReads = True}
      ok =
        withFresh emptyScope $ \bTab (sc1 :: Scope l) ->
          withExtVoid sc1 $
            let badIx = RIxFromOrd sh8 (mkIndex (sinkClosedNode inIdx) (RIxConst c sh8))
                expr :: RawExpr l Double
                expr = mkReadMTab (nameOf bTab) sh8 badIx
             in allExprIndices pol (\srcN _ -> rawNodeDigest srcN /= targetDig) expr
  ok === False

--------------------------------------------------------------------------------
-- Audit 6: Dynamic-Shape Unbound Dimension Safety Across ILP Pipeline
--------------------------------------------------------------------------------

-- | Optimizing dynamic-shape SIxProd (SIxDyn "M") (SIxDyn "N") graphs with
-- emptyDimEnv must succeed cleanly without throwing lookupDim errors, must
-- never propose LayoutPackedTriangular / LayoutDiagonal (M may != N!), and
-- must never emit a statically-sized ClusterRowLocal.
hprop_audit6_dynamic_shape_unbound_dim_safety :: Property
hprop_audit6_dynamic_shape_unbound_dim_safety = withTests 15 . property $ do
  tier <- forAll (Gen.element [ILPTierGreedy, ILPTierFast, ILPTierBalanced])
  let cfg = defaultCPUILPConfig {ilpOptTier = tier}
      shM = six @(IxDyn "M")
      shN = six @(IxDyn "N")
      shMN = SIxProd shM shN
      inX = mkInput @_ @Double "x_dyn" shMN
      -- 1. Upper-triangular masked NFor over M x N (not statically square!)
      triNode = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shMN
              cond = mkCmp CLe (mkOrd (RIxFst ix)) (mkOrd (RIxSnd ix))
           in mkFor shMN b (mkSelect cond (mkBinOp BAdd (mkIndex (sinkClosedNode inX) ix) (mkLit (1.0 :: Double))) (mkLit (0.0 :: Double)))
      -- Consumer reading triNode transposed so layout optimization is triggered
      triUse = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shMN
           in mkFor shMN b (mkBinOp BMul (mkIndex (sinkClosedNode triNode) ix) (mkLit (2.0 :: Double)))
      -- 2. Two-stage row-local-shaped NFor over M x N
      rl1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shMN
           in mkFor shMN b (mkBinOp BAdd (mkIndex (sinkClosedNode inX) ix) (mkLit (3.0 :: Double)))
      rl2 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shMN
              colIx = RIxFromOrd shN (mkOrd (RIxSnd ix))
           in mkFor shMN b (mkBinOp BMul (mkIndex (sinkClosedNode rl1) (RIxPair (RIxFst ix) colIx)) (mkLit (4.0 :: Double)))
      -- 3. NRunAccum over M x N (exercises Estimate.estAccStmt on unbound dyn shape)
      accNode = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shMN
           in mkRunAccum (reifyMonoidChoice MonSum) shMN (AccumProgram [AccumParFor shMN b [AccumWrite ix (mkIndex (sinkClosedNode inX) ix)]])
      isUnsafeStructLayout = \case
        LayoutPackedTriangular {} -> True
        LayoutDiagonal {} -> True
        _ -> False
      isRowLocalCl = \case
        ClusterRowLocal {} -> True
        _ -> False

  forM_ [SomeRawNode triUse, SomeRawNode rl2, SomeRawNode accNode] $ \(SomeRawNode nd) -> do
    plan <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv nd)
    assert (not (any isUnsafeStructLayout (Map.elems (cpLayouts plan))))
    assert (not (any isRowLocalCl (cpClusters plan)))

--------------------------------------------------------------------------------
-- Audit 7: O(V+E) Inlined Diamonds, Greedy Row-Local Budget & Disjoint Horiz
--------------------------------------------------------------------------------

-- | (a) A 24-deep diamond of pure inlined views must optimize in linear time
--       (would hang with 2^24 iterations without a visited set in fgExecPreds).
--   (b) A 2-stage row-local chain exceeding 32 KiB must not have both edges
--       selected simultaneously by Greedy.computeGreedyDecisions.
--   (c) Vertically+horizontally fused chains must have disjoint gdFusedEdges
--       and gdHorizEdges (no intra-component double-counting).
hprop_audit7_inlined_diamond_linear_and_greedy_rowlocal_budget :: Property
hprop_audit7_inlined_diamond_linear_and_greedy_rowlocal_budget = withTests 10 . property $ do
  depth <- forAll (Gen.element [20, 22, 24 :: Int])
  -- (a) Deep diamond of cheap inlinable NFor nodes
  let sh8 = six @(IxFin 8)
      inD = mkInput @_ @Double "x_dia" sh8
      mkLayer prev = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh8
              v = mkIndex (sinkClosedNode prev) ix
           in mkFor sh8 b (mkBinOp BAdd v v)
      diamondRoot = iterate mkLayer inD !! depth
  planD <- either (\e -> annotate e >> failure) pure (optimizeNodeILP greedyCPUILPConfig defaultPlanConfig emptyDimEnv diamondRoot)
  either (\e -> annotate ("verifyClusterPlan diamond: " <> e) >> failure) pure (verifyClusterPlan planD)

  -- (b) 2-stage row-local chain where each row is 2560 * 8 = 20480 B (1 stage
  --     fits 32 KiB, 2 stages = 40960 B > 32 KiB!)
  let sh8' = six @(IxFin 8)
      sh2560 = six @(IxFin 2560)
      shRL = SIxProd sh8' sh2560
      inRL = mkInput @_ @Double "x_rlb" shRL
      revCol ix = RIxFromOrd sh2560 (mkBinOp BSub (mkLit (2559 :: Int64)) (mkOrd (RIxSnd ix)))
      rlStep prev k = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shRL
              base = mkIndex (sinkClosedNode prev) (RIxPair (RIxFst ix) (revCol ix))
              -- Pad AST > 48 nodes so Greedy does not inline it, letting row-local trigger
              bump j e = mkBinOp BSub (mkBinOp BAdd e (mkLit j)) (mkLit j)
              padded = foldl' (\e j -> bump j e) base [1.0 .. 26.0 :: Double]
           in mkFor shRL b (mkBinOp BAdd padded (mkLit k))
      r0 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) shRL
              base = mkIndex (sinkClosedNode inRL) ix
              bump j e = mkBinOp BSub (mkBinOp BAdd e (mkLit j)) (mkLit j)
              padded = foldl' (\e j -> bump j e) base [1.0 .. 26.0 :: Double]
           in mkFor shRL b padded
      r1 = rlStep r0 (1.0 :: Double)
      r2 = rlStep r1 (2.0 :: Double)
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
      fgRL = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv [SomeRawNode r2]
      pceRL = buildPhase1CostEnv p1Cfg fgRL
      eprRL = analyzeEdgePrune p1Cfg fgRL pceRL (IM.size (fgNodes fgRL))
      gdRL = computeGreedyDecisions p1Cfg fgRL pceRL eprRL (const True) (const True) (const True) (const 0) (const 8)
  -- At most 1 row-local edge may be selected (2 edges = 40960 B > 32768 B!)
  assert (Set.size (gdRowLocalEdges gdRL) <= 1)

  -- (c) Two vertically-fused 2-node chains sharing an input -> horizontally fused
  let sh1024 = six @(IxFin 1024)
      inH = mkInput @_ @Double "x_hz" sh1024
      mkBig prev k = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh1024
              base = mkIndex (sinkClosedNode prev) ix
              bump j e = mkBinOp BSub (mkBinOp BAdd e (mkLit j)) (mkLit j)
              padded = foldl' (\e j -> bump j e) base [1.0 .. 26.0 :: Double]
           in mkFor sh1024 b (mkBinOp BAdd padded (mkLit k))
      a1 = mkBig inH 1.0
      a2 = mkBig a1 2.0
      b1 = mkBig inH 3.0
      b2 = mkBig b1 4.0
      fgH = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv [SomeRawNode a2, SomeRawNode b2]
      pceH = buildPhase1CostEnv p1Cfg fgH
      eprH = analyzeEdgePrune p1Cfg fgH pceH (IM.size (fgNodes fgH))
      gdH = computeGreedyDecisions p1Cfg fgH pceH eprH (const True) (const True) (const True) (const 0) (const 8)
  assert (not (Set.null (gdFusedEdges gdH)))
  assert (not (Set.null (gdHorizEdges gdH)))
  assert (Set.disjoint (gdFusedEdges gdH) (gdHorizEdges gdH))

--------------------------------------------------------------------------------
-- Audit 8: GPU Contraction Fallback Hardware Limits & WMMA Tile Divisibility
--------------------------------------------------------------------------------

-- | fallbackGPUContractionSchedule must respect gpuMaxThreadsPerBlock,
-- gpuSmemPerBlockBytes, and exact WMMA divisibility (BM % wmmaM == 0,
-- BN % wmmaN == 0, BK % wmmaK == 0) across all hardware profiles.
hprop_audit8_gpu_contraction_fallback_hardware_limits :: Property
hprop_audit8_gpu_contraction_fallback_hardware_limits = withTests 40 . property $ do
  maxThr <- forAll (Gen.element [64, 128, 256, 512 :: Int])
  wmmaKVal <- forAll (Gen.element [8, 16, 32 :: Int])
  smemB <- forAll (Gen.element [16384, 32768, 49152 :: Int])
  mDim <- forAll (Gen.element [8, 12, 16, 32, 64, 128 :: Int])
  nDim <- forAll (Gen.element [8, 12, 16, 32, 64, 128 :: Int])
  kDim <- forAll (Gen.element [8, 16, 32, 64 :: Int])
  sk <- forAll (Gen.element [SKFloat16, SKFloat32, SKFloat64, SKComplex64])
  let customGpu =
        a100Profile
          { gpuMaxThreadsPerBlock = maxThr,
            gpuSmemPerBlockBytes = smemB,
            gpuSmemPerSMBytes = max smemB (gpuSmemPerSMBytes a100Profile),
            gpuWMMAShapes =
              [ WMMAShape 16 16 wmmaKVal (Text.pack "f16"),
                WMMAShape 16 16 wmmaKVal (Text.pack "tf32")
              ]
          }
      cd =
        ContractionDims
          { cdBatch = 1,
            cdM = mDim,
            cdN = nDim,
            cdK = kDim,
            cdScalarKind = sk,
            cdIsStandardSR = True,
            cdHasPrologue = False,
            cdHasEpilogue = False
          }
      gms = fallbackGPUContractionSchedule customGpu PrecisionAllowTF32 cd
      (bx, by, bz) = gmsBlockDims gms
  either (\e -> annotate e >> failure) pure (validateClusterSchedule (HWProfileGPU customGpu) (ClusterScheduleGPU gms))
  assert (bx * by * bz <= maxThr)
  case (gmsUseWMMA gms, gmsGridTile gms) of
    (Just ws, bm : bn : _) -> do
      assert (bm >= wmmaM ws && bm `mod` wmmaM ws == 0)
      assert (bn >= wmmaN ws && bn `mod` wmmaN ws == 0)
      assert (gmsKTile gms >= wmmaK ws && gmsKTile gms `mod` wmmaK ws == 0)
    (Just _, _) -> failure
    (Nothing, _) -> pure ()
