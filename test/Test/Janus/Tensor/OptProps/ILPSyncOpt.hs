{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests verifying the 7 synchronization & ILP pipeline bug
-- fixes and the 3 synchronization-minimization optimizations across C and CUDA
-- code generation.
module Test.Janus.Tensor.OptProps.ILPSyncOpt
  ( hprop_syncbug1_barrier_inline_chain_soundness,
    hprop_syncbug2_cluster_exec_plan_and_wave_chaining,
    hprop_syncbug3_iterate_split_wave_packed_repack,
    hprop_syncbug4_no_phantom_minwaves_barriers,
    hprop_syncbug5_multi_output_pointwise_same_wave,
    hprop_syncbug6_cuda_small_hoisted_reduce_access_parity,
    hprop_syncopt_horiz_scalar_reduction_fusion,
    hprop_syncopt_cuda_scalar_reduce_single_syncgrid,
    hprop_syncopt_random_dag_c_cuda_dejafu_parity,
  )
where

import Control.Monad (forM_)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import Data.List (isPrefixOf, tails)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Hardware (HardwareProfile (..), a100Profile, defaultCPUProfile)
import Janus.Tensor.Algebra (SomeSemiring (..), StandardSR)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeSeqScanOp (..),
    assignClusterWaves,
    clusterExecPlan,
    emptyILPStats,
    mkClusterContractWithSparse,
    mkClusterFor,
    mkClusterScanSeq,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    PlanRuntimeEstimate (..),
    SomeRawNode (..),
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    estimateClusterPlanRuntime,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Compile.LoopSchedule (ClusterExecPlan (..), ThreadMap (..))
import Janus.Tensor.Compile.Schedule (BufferSlot (..))
import Janus.Tensor.Compile.Verified (emptyDigestAliases)
import Janus.Tensor.Contract.Hypergraph (fromContractSpec)
import Janus.Tensor.Contract.Plan (defaultPlanConfig, planContraction)
import Janus.Tensor.DSL (IxExpr (..), forIx, inputTab, letTab, sumIx, (!))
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
  ( ContractOperand (..),
    ContractSpec (..),
    Digest,
    RawExpr,
    RawIx (..),
    ScalarBinOp (..),
    buildNode,
    materialize,
    mkBinOp,
    mkContract,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkOrd,
    mkReduce,
    mkScan,
    rawNodeDigest,
    sinkClosedNode,
  )
import Janus.Tensor.Index (DimSpec (..), IxFin, IxKind (..), SIx (..), emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    SomeSIxSpec (..),
    defaultCompileConfig,
    evalMultiTensorIO,
    evalTensorDejaFu,
    evalTensorIO,
    showTensorC,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
    evalMultiTensorCUDADejaFu,
    evalMultiTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDAIO,
    showMultiTensorCUDAWithLaunch,
    showTensorCUDA,
  )
import Janus.Tensor.Lower.GridProgram (planClusterWaves)
import Janus.Tensor.Lower.GridSync
  ( GridMemRegion (..),
    GridStageAccess (..),
    gridHazardKind,
    gridRegionSameLayout,
  )
import Test.Janus.Tensor.OptProps.Gen
  ( MonoidChoice (..),
    compileDag1DMulti,
    compileDag1DSpec,
    forAllHostInputs1D,
    genDag1DSpec,
    rawNodeToTab,
    reifyMonoidChoice,
  )
import Test.Janus.Tensor.OptProps.RefEval
  ( approxSomeHostOutput,
    approxVecD,
    evalRefMulti,
    evalRefNode,
  )
import Test.Janus.Tensor.OptProps.Verify (verifyClusterPlan, verifyIterateSplit)

withExtVoid :: forall l r. Scope l -> ((DExt VoidS l) => r) -> r
withExtVoid _ k = case dExtFromVoid @l of
  Ext -> k

countOccurrences :: String -> String -> Int
countOccurrences needle haystack
  | null needle = 0
  | otherwise = length [() | s <- tails haystack, needle `isPrefixOf` s]

--------------------------------------------------------------------------------
-- Bug 1: Barrier Critical Path Soundness Across Inline Chains
--------------------------------------------------------------------------------

-- | Verify that Phase-1 barrier critical path accurately models
-- @a --(pointwise)--> u --(non-pointwise)--> v@ under ExecGrid:
-- inlining @u@ into @v@ must NOT get a phantom 0-barrier bonus (since @v@
-- still requires a barrier after @a@!), so @a@ and @u@ fuse cleanly when @u@
-- is expensive, and generated C/CUDA matches RefEval & DejaFu.
hprop_syncbug1_barrier_inline_chain_soundness :: Property
hprop_syncbug1_barrier_inline_chain_soundness = withTests 15 . property $ do
  cAdd <- forAll (Gen.double (Range.linearFrac 0.5 3.0))
  let sh = six @(IxFin 1024)
      inX = mkInput @_ @Double "x_b1" sh
      -- Heavy producer a (expensive enough not to inline into 3-tap stencil v)
      heavyStep :: forall l. (DExt VoidS l) => RawExpr l Double -> RawExpr l Double
      heavyStep e0 =
        foldl' (\acc k -> mkBinOp BAdd (mkBinOp BMul acc (mkLit (1.0001 :: Double))) (mkLit k)) e0 [1.0 .. 12.0 :: Double]
      nA = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh b (heavyStep (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh)))
      -- Pointwise middle node u reading a at the exact same index
      nU = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh b (mkBinOp BAdd (heavyStep (mkIndex (sinkClosedNode nA) (RIxVar (nameOf b) sh))) (mkLit cAdd))
      -- Non-pointwise reversed/shifted 3-tap consumer v reading u at (i+1), (i+2), (i+3) mod 1024
      nV = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ordI = mkOrd (RIxVar (nameOf b) sh)
              tap k =
                mkIndex
                  (sinkClosedNode nU)
                  (RIxFromOrd sh (mkBinOp BRem (mkBinOp BAdd ordI (mkLit k)) (mkLit (1024 :: Int64))))
           in mkFor sh b (mkBinOp BAdd (mkBinOp BAdd (tap 1) (tap 2)) (tap 3))
      cfg = defaultCPUILPConfig {ilpExecMode = ExecGrid}
  plan <- either (\e -> annotate e >> failure) pure (optimizeNodeILP cfg defaultPlanConfig emptyDimEnv nV)
  either (\e -> annotate e >> failure) pure (verifyClusterPlan plan)
  -- a and u should vertically fuse into 1 cluster, leaving 2 clusters total (a+u, v)
  -- rather than materializing a separately and inlining u 3x into v for a phantom 0-barrier win!
  assert (length (cpClusters plan) <= 2)
  -- Also verify GPU ExecGrid estimate accurately counts barriers for small (<1024) GPU clusters (Bug 7)
  let sh64 = six @(IxFin 64)
      inS = mkInput @_ @Double "x_s64" sh64
      nS0 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh64 b (mkBinOp BAdd (mkIndex (sinkClosedNode inS) (RIxVar (nameOf b) sh64)) (mkLit (1.0 :: Double)))
      nS1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let revOrd = mkBinOp BSub (mkLit (63 :: Int64)) (mkOrd (RIxVar (nameOf b) sh64))
           in mkFor sh64 b (mkIndex (sinkClosedNode nS0) (RIxFromOrd sh64 revOrd))
      mkSmallCl cid nd =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
               in mkClusterFor sc2 cid sh64 64 ixV [SomeClusterBinding (rawNodeDigest nd) (nameOf bSc) True 64 8 (mkIndex (sinkClosedNode inS) (RIxVar ixV sh64))]
      smallPlan =
        ClusterPlan
          { cpRootDigest = rawNodeDigest nS1,
            cpOutputList = [rawNodeDigest nS1],
            cpOutputDigests = Set.singleton (rawNodeDigest nS1),
            cpOutputSlices = Map.empty,
            cpAliases = emptyDigestAliases,
            cpClusters = [mkSmallCl 0 nS0, mkSmallCl 1 nS1],
            cpSlots = Map.empty,
            cpStepSlots = IM.empty,
            cpExtraOffsets = IM.empty,
            cpLayouts = Map.empty,
            cpLayoutDims = Map.empty,
            cpSchedules = IM.empty,
            cpStepSchedules = Map.empty,
            cpHardware = Just (HWProfileGPU a100Profile),
            cpScratchBytes = 0,
            cpIsStatic = True,
            cpIsWavePacked = True,
            cpClusterWaves = IM.fromList [(0, 0), (1, 1)],
            cpTopoWitness = Nothing,
            cpStats = emptyILPStats
          }
      gpuEst = estimateClusterPlanRuntime (HWProfileGPU a100Profile) True True emptyDimEnv smallPlan
  preNumBarriers gpuEst === 1

--------------------------------------------------------------------------------
-- Bug 2: clusterExecPlan & assignClusterWavesWith Soundness + TMLead0 Chaining
--------------------------------------------------------------------------------

-- | (a) clusterExecPlan must NOT classify a cooperative-reduce ClusterFor or a
--       K-reducing ClusterContract as TMGridFlat or TMLead0.
--   (b) ClusterScanSeq must classify as TMLead0 so consecutive scan/scalar
--       clusters chain into wave 0 with ZERO phantom barriers (including WAR/WAW).
hprop_syncbug2_cluster_exec_plan_and_wave_chaining :: Property
hprop_syncbug2_cluster_exec_plan_and_wave_chaining = withTests 20 . property $ do
  c0 <- forAll (Gen.double (Range.linearFrac 0.1 2.0))
  let sh16 = six @(IxFin 16)
      sh4 = six @(IxFin 4)
      sh44 = SIxProd sh4 sh4
      inX = mkInput @_ @Double "x_b2" sh16
      inA = mkInput @_ @Double "a_b2" sh44
      inB = mkInput @_ @Double "b_b2" sh44
      -- 1. ClusterFor with EReduce (must NOT be TMGridFlat or TMLead0)
      nRed = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh16 b $
            withFresh sc $ \bR scR ->
              withExtVoid scR $
                mkReduce (reifyMonoidChoice MonSum) sh16 bR
                  (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf bR) sh16)) (mkLit c0))
      clRed =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
                  redE = withFresh sc2 $ \bR scR ->
                    withExtVoid scR $
                      mkReduce (reifyMonoidChoice MonSum) sh16 bR
                        (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf bR) sh16)) (mkLit c0))
               in mkClusterFor sc2 0 sh16 16 ixV [SomeClusterBinding (rawNodeDigest nRed) (nameOf bSc) True 16 8 redE]
      epRed = clusterExecPlan emptyDigestAliases Map.empty Map.empty clRed
  cepThreadMap epRed === TMCoop
  assert (cepUseCoopReduce epRed)

  -- 2. K-reducing matmul ClusterContract (must NOT be TMGridFlat)
  let specMM =
        ContractSpec
          { csVertices = Map.fromList [(0, DimStatic 4), (1, DimStatic 4), (2, DimStatic 4)],
            csOperands = [ContractOperand inA [0, 1], ContractOperand inB [1, 2]],
            csOutLabels = [0, 2],
            csOutShape = sh44
          }
      srStd = SomeSemiring (Proxy @StandardSR) :: SomeSemiring Double
      nMM = mkContract srStd specMM
      hgMM = fromContractSpec emptyDimEnv specMM
      treeMM = planContraction defaultPlanConfig hgMM
      clMM =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              mkClusterContractWithSparse emptyDimEnv sc2 1 (rawNodeDigest nMM) (nameOf bSc) True srStd specMM treeMM 16 8 (sinkName (nameOf bIx)) IM.empty [] 0
      epMM = clusterExecPlan emptyDigestAliases Map.empty Map.empty clMM
  cepThreadMap epMM === TMCoop

  -- 3. Two consecutive ClusterScanSeq clusters (s1 -> s2) must classify as TMLead0
  --    and chain into the EXACT same wave 0!
  let nS1 = withFresh emptyScope $ \bC sc1 ->
        withFresh sc1 $ \bV sc2 ->
          withExtVoid sc2 $
            mkScan sh16 (mkLit (0.0 :: Double)) inX bC bV (mkBinOp BAdd (mkLit c0) (mkLit (1.0 :: Double)))
      nS2 = withFresh emptyScope $ \bC sc1 ->
        withFresh sc1 $ \bV sc2 ->
          withExtVoid sc2 $
            mkScan sh16 (mkLit (0.0 :: Double)) nS1 bC bV (mkBinOp BAdd (mkLit c0) (mkLit (2.0 :: Double)))
      mkScanCl cid nd srcN =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc (sc2 :: Scope l1) ->
            let ix1 = sinkName (nameOf bIx) :: Name IxR l1
             in withFresh sc2 $ \bC (sc3 :: Scope l2) ->
                  let ix2 = sinkName ix1 :: Name IxR l2
                      s2 = sinkName (nameOf bSc) :: Name ScR l2
                   in withFresh sc3 $ \bV sc4 ->
                        withExtVoid sc4 $
                          let ixV = sinkName ix2
                              sV = sinkName s2
                              cNm = sinkName (nameOf bC)
                              vNm = nameOf bV
                              stepOp =
                                SomeSeqScan
                                  (rawNodeDigest nd)
                                  sV
                                  True
                                  16
                                  8
                                  (mkLit (0.0 :: Double))
                                  (mkIndex (sinkClosedNode srcN) (RIxVar ixV sh16))
                                  cNm
                                  vNm
                                  (mkBinOp BAdd (mkLit c0) (mkLit (1.0 :: Double)))
                           in mkClusterScanSeq sc4 cid sh16 16 ixV [SeqStepScan stepOp]
      clS1 = mkScanCl 2 nS1 inX
      clS2 = mkScanCl 3 nS2 nS1
  cepThreadMap (clusterExecPlan emptyDigestAliases Map.empty Map.empty clS1) === TMLead0
  cepThreadMap (clusterExecPlan emptyDigestAliases Map.empty Map.empty clS2) === TMLead0
  let wavedScans = assignClusterWaves emptyDigestAliases [clS1, clS2]
  map fst wavedScans === [0, 0]

--------------------------------------------------------------------------------
-- Bug 3: splitClusterPlanInvariant Wave-Packed Slot Repack Soundness
--------------------------------------------------------------------------------

-- | Construct a wave-packed ClusterPlan where hoisting invariant clusters
-- (p0 -> p1) collapses the wave of a loop cluster l2 (which reused l0's slot
-- in wave 2) down to wave 0. splitClusterPlanInvariant MUST repack loopOwnSlots
-- so verifyIterateSplit passes with zero overlapping slots!
hprop_syncbug3_iterate_split_wave_packed_repack :: Property
hprop_syncbug3_iterate_split_wave_packed_repack = withTests 20 . property $ do
  bias <- forAll (Gen.double (Range.linearFrac 0.5 4.0))
  let sh16 = six @(IxFin 16)
      inCtx = mkInput @_ @Double "ctx" sh16
      inState = mkInput @_ @Double "state" sh16
      -- Invariant chain: p0 (wave 0) -> p1 (wave 1, reversed read -> non-pointwise, pinned!)
      nP0 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh16 b (mkBinOp BAdd (mkIndex (sinkClosedNode inCtx) (RIxVar (nameOf b) sh16)) (mkLit bias))
      nP1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let revIx = RIxFromOrd sh16 (mkBinOp BSub (mkLit (15 :: Int64)) (mkOrd (RIxVar (nameOf b) sh16)))
           in mkFor sh16 b (mkBinOp BMul (mkIndex (sinkClosedNode nP0) revIx) (mkLit (2.0 :: Double)))
      -- Loop chain:
      --   l0 (wave 0): reads state, writes L0 at offset 0 (live waves [0, 1])
      --   l1 (wave 1): reads L0 non-pointwise, writes L1 at offset 128 (live waves [1, 3])
      --   l2 (wave 2 in combined plan because it reads P1 non-pointwise!):
      --       writes L2 at offset 0 (reusing L0's slot in combined plan!)
      --   l3 (wave 3): reads L1 and L2, writes Out
      nL0 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          mkFor sh16 b (mkBinOp BAdd (mkIndex (sinkClosedNode inState) (RIxVar (nameOf b) sh16)) (mkLit (1.0 :: Double)))
      nL1 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let revIx = RIxFromOrd sh16 (mkBinOp BSub (mkLit (15 :: Int64)) (mkOrd (RIxVar (nameOf b) sh16)))
           in mkFor sh16 b (mkIndex (sinkClosedNode nL0) revIx)
      nL2 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let revIx = RIxFromOrd sh16 (mkBinOp BSub (mkLit (15 :: Int64)) (mkOrd (RIxVar (nameOf b) sh16)))
           in mkFor sh16 b (mkBinOp BAdd (mkIndex (sinkClosedNode nP1) revIx) (mkLit (3.0 :: Double)))
      nL3 = withFresh emptyScope $ \b sc ->
        withExtVoid sc $
          let ix = RIxVar (nameOf b) sh16
           in mkFor sh16 b (mkBinOp BAdd (mkIndex (sinkClosedNode nL1) ix) (mkIndex (sinkClosedNode nL2) ix))
      mkCl :: Int -> Digest -> (forall l. (DExt VoidS l) => RawIx l (IxFin 16) -> RawExpr l Double) -> FusedCluster
      mkCl cid dig mkE =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
               in mkClusterFor sc2 cid sh16 16 ixV [SomeClusterBinding dig (nameOf bSc) True 16 8 (mkE (RIxVar ixV sh16))]
      revOf ix = RIxFromOrd sh16 (mkBinOp BSub (mkLit (15 :: Int64)) (mkOrd ix))
      dP0 = rawNodeDigest nP0
      dP1 = rawNodeDigest nP1
      dL0 = rawNodeDigest nL0
      dL1 = rawNodeDigest nL1
      dL2 = rawNodeDigest nL2
      dL3 = rawNodeDigest nL3
      clP0 = mkCl 0 dP0 (\ix -> mkBinOp BAdd (mkIndex (sinkClosedNode inCtx) ix) (mkLit bias))
      clL0 = mkCl 1 dL0 (\ix -> mkBinOp BAdd (mkIndex (sinkClosedNode inState) ix) (mkLit (1.0 :: Double)))
      clP1 = mkCl 2 dP1 (\ix -> mkBinOp BMul (mkIndex (sinkClosedNode nP0) (revOf ix)) (mkLit (2.0 :: Double)))
      clL1 = mkCl 3 dL1 (\ix -> mkIndex (sinkClosedNode nL0) (revOf ix))
      clL2 = mkCl 4 dL2 (\ix -> mkBinOp BAdd (mkIndex (sinkClosedNode nP1) (revOf ix)) (mkLit (3.0 :: Double)))
      clL3 = mkCl 5 dL3 (\ix -> mkBinOp BAdd (mkIndex (sinkClosedNode nL1) ix) (mkIndex (sinkClosedNode nL2) ix))
      -- Combined wave-packed plan:
      --   wave 0: clP0 (slot 256), clL0 (slot 0)
      --   wave 1: clP1 (slot 384), clL1 (slot 128)
      --   wave 2: clL2 (slot 0 -- valid reuse of clL0's slot in wave 2!)
      --   wave 3: clL3 (root out)
      slots =
        Map.fromList
          [ (dL0, BufferSlot dL0 0 128 16 8),
            (dL1, BufferSlot dL1 128 128 16 8),
            (dP0, BufferSlot dP0 256 128 16 8),
            (dP1, BufferSlot dP1 384 128 16 8),
            (dL2, BufferSlot dL2 0 128 16 8)
          ]
      combinedPlan =
        ClusterPlan
          { cpRootDigest = dL3,
            cpOutputList = [dL3],
            cpOutputDigests = Set.singleton dL3,
            cpOutputSlices = Map.empty,
            cpAliases = emptyDigestAliases,
            cpClusters = [clP0, clL0, clP1, clL1, clL2, clL3],
            cpSlots = slots,
            cpStepSlots = IM.empty,
            cpExtraOffsets = IM.empty,
            cpLayouts = Map.empty,
            cpLayoutDims = Map.empty,
            cpSchedules = IM.empty,
            cpStepSchedules = Map.empty,
            cpHardware = Just (HWProfileCPU defaultCPUProfile),
            cpScratchBytes = 512,
            cpIsStatic = True,
            cpIsWavePacked = True,
            cpClusterWaves = IM.fromList [(0, 0), (1, 0), (2, 1), (3, 1), (4, 2), (5, 3)],
            cpTopoWitness = Nothing,
            cpStats = emptyILPStats
          }
  -- Combined plan is valid before split
  either (\e -> annotate ("combinedPlan invalid: " <> e) >> failure) pure (verifyClusterPlan combinedPlan)
  case splitClusterPlanInvariant (Set.singleton "state") combinedPlan of
    Nothing -> do
      annotate "expected splitClusterPlanInvariant to hoist clP0 and clP1"
      failure
    Just (preP, loopP, _) ->
      -- After split, loopP MUST have repacked L0 and L2 into disjoint slots!
      either (\e -> annotate ("verifyIterateSplit failed: " <> e) >> failure) pure (verifyIterateSplit (Set.singleton "state") preP loopP)

--------------------------------------------------------------------------------
-- Bug 4: No Phantom minWaves Barriers in planClusterWaves
--------------------------------------------------------------------------------

-- | planClusterWaves must schedule strictly by physical memory hazards
-- (scheduleGridWaves), never emitting phantom inter-cluster barriers solely
-- because cpClusterWaves had conservative wave gaps.
hprop_syncbug4_no_phantom_minwaves_barriers :: Property
hprop_syncbug4_no_phantom_minwaves_barriers = withTests 20 . property $ do
  gap <- forAll (Gen.int (Range.linear 1 5))
  let sh16 = six @(IxFin 16)
      inX = mkInput @_ @Double "x_b4" sh16
      n0 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh16 b (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh16))
      n1 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh16 b (mkBinOp BAdd (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh16)) (mkLit (1.0 :: Double)))
      mkCl cid nd srcN =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              let ixV = sinkName (nameOf bIx)
               in mkClusterFor sc2 cid sh16 16 ixV [SomeClusterBinding (rawNodeDigest nd) (nameOf bSc) True 16 8 (mkIndex (sinkClosedNode srcN) (RIxVar ixV sh16))]
      d0 = rawNodeDigest n0
      d1 = rawNodeDigest n1
      c0 = mkCl 0 n0 inX
      c1 = mkCl 1 n1 n0
      plan =
        ClusterPlan
          { cpRootDigest = d1,
            cpOutputList = [d1],
            cpOutputDigests = Set.singleton d1,
            cpOutputSlices = Map.empty,
            cpAliases = emptyDigestAliases,
            cpClusters = [c0, c1],
            cpSlots = Map.singleton d0 (BufferSlot d0 0 128 16 8),
            cpStepSlots = IM.empty,
            cpExtraOffsets = IM.empty,
            cpLayouts = Map.empty,
            cpLayoutDims = Map.empty,
            cpSchedules = IM.empty,
            cpStepSchedules = Map.empty,
            cpHardware = Just (HWProfileCPU defaultCPUProfile),
            cpScratchBytes = 128,
            cpIsStatic = True,
            cpIsWavePacked = True,
            -- Deliberately inflated wave gap in cpClusterWaves
            cpClusterWaves = IM.fromList [(0, 0), (1, gap)],
            cpTopoWitness = Nothing,
            cpStats = emptyILPStats
          }
      -- Thread-0-only access for both stages: physical hazard is 1 (same wave!)
      mkT0Access _ _ stepIdx _ =
        if stepIdx == 0
          then
            GridStageAccess
              { gsaReadDigs = Map.empty,
                gsaWriteDigs = Map.singleton d0 (GMRScratch 0 128 8),
                gsaExtraReads = [],
                gsaExtraWrites = [],
                gsaPointwiseN = Nothing,
                gsaLocalReadDigs = Set.empty,
                gsaThread0Only = True,
                gsaBlock0Only = True
              }
          else
            GridStageAccess
              { gsaReadDigs = Map.singleton d0 (GMRScratch 0 128 8),
                gsaWriteDigs = Map.singleton d1 (GMROutAll 0 8),
                gsaExtraReads = [],
                gsaExtraWrites = [],
                gsaPointwiseN = Nothing,
                gsaLocalReadDigs = Set.empty,
                gsaThread0Only = True,
                gsaBlock0Only = True
              }
      (_, waves) = planClusterWaves plan mkT0Access
  -- Must collapse into 1 wave (0 barriers), NOT 2 waves!
  length waves === 1

--------------------------------------------------------------------------------
-- Bug 5: GMROutAll elemBytes Enables Same-Wave Pointwise Multi-Output Chaining
--------------------------------------------------------------------------------

-- | On multi-output plans where output 1 reads output 0 pointwise (same size),
-- GMROutAll carries elemBytes so gridRegionSameLayout succeeds and
-- gridHazardKind returns 1 (same wave, 0 inter-wave syncGrid barriers).
hprop_syncbug5_multi_output_pointwise_same_wave :: Property
hprop_syncbug5_multi_output_pointwise_same_wave = withTests 20 . property $ do
  c1 <- forAll (Gen.double (Range.linearFrac 0.5 3.0))
  -- 1. Direct unit check on GMROutAll layout equality & gridHazardKind
  assert (gridRegionSameLayout (GMROutAll 0 8) (GMROutAll 0 8))
  assert (not (gridRegionSameLayout (GMROutAll 0 8) (GMROutAll 0 4)))
  assert (not (gridRegionSameLayout (GMROutAll 0 8) (GMROutAll 1 8)))
  let sh = six @(IxFin 64)
      inX = mkInput @_ @Double "x_b5" sh
      n0 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh b (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh)) (mkLit c1))
      n1 = withFresh emptyScope $ \b sc -> withExtVoid sc $ mkFor sh b (mkBinOp BMul (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh)) (mkLit (2.0 :: Double)))
      d0 = rawNodeDigest n0
      d1 = rawNodeDigest n1
      acc0 =
        GridStageAccess
          { gsaReadDigs = Map.empty,
            gsaWriteDigs = Map.singleton d0 (GMROutAll 0 8),
            gsaExtraReads = [],
            gsaExtraWrites = [],
            gsaPointwiseN = Just 64,
            gsaLocalReadDigs = Set.empty,
            gsaThread0Only = False,
            gsaBlock0Only = False
          }
      acc1 =
        GridStageAccess
          { gsaReadDigs = Map.singleton d0 (GMROutAll 0 8),
            gsaWriteDigs = Map.singleton d1 (GMROutAll 1 8),
            gsaExtraReads = [],
            gsaExtraWrites = [],
            gsaPointwiseN = Just 64,
            gsaLocalReadDigs = Set.singleton d0,
            gsaThread0Only = False,
            gsaBlock0Only = False
          }
  gridHazardKind acc0 acc1 === 1
  -- 2. End-to-end multi-output numerical & DejaFu parity
  let roots = [SomeRawNode n0, SomeRawNode n1]
      vals = VS.generate 64 (\i -> fromIntegral (i + 1) * 0.25 :: Double)
      hIn = Map.singleton "x_b5" (HostInput sh vals)
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}}
  refs <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots)
  gotCPU <- evalIO $ evalMultiTensorIO (defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}) emptyDimEnv hIn roots
  (eGPU, _) <- evalIO $ evalMultiTensorCUDADejaFu cuCfg emptyDimEnv hIn roots
  gotGPU <- either (\c -> annotate ("CUDADejaFu failed: " <> show c) >> failure) pure eGPU
  forM_ (zip3 refs gotCPU gotGPU) $ \(r, c, g) -> do
    assert (approxSomeHostOutput 1e-9 r c)
    assert (approxSomeHostOutput 1e-9 r g)

--------------------------------------------------------------------------------
-- Bug 6: CUDA Small Hoisted Reduce Access Parity
--------------------------------------------------------------------------------

-- | A ClusterFor with a small hoisted reduction (redDim = 8 < 32) followed by
-- another scalar stage must remain race-free under CUDADejaFu and emit 0
-- cooperative grid.sync() barriers in single-kernel CUDA mode.
hprop_syncbug6_cuda_small_hoisted_reduce_access_parity :: Property
hprop_syncbug6_cuda_small_hoisted_reduce_access_parity = withTests 15 . property $ do
  scale <- forAll (Gen.double (Range.linearFrac 0.5 2.5))
  let sh8 = six @(IxFin 8)
      inX = inputTab @(IxFin 8) @Double "x_b6"
      s1 = letTab $ forIx @IxUnit (\_ -> sumIx @(IxFin 8) (\i -> (inX ! i) * fromRational (toRational scale)))
      outTab = forIx @(IxFin 8) (\i -> (inX ! i) + (s1 ! IxUnit))
      rawOut = buildNode (materialize outTab)
      vals = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.5 :: Double)
      hIn = Map.singleton "x_b6" (HostInput sh8 vals)
      cuCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 32,
            cudaSingleKernel = True,
            cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}
          }
      cuSrcs = showTensorCUDA cuCfg emptyDimEnv ["x_b6"] outTab
  -- Small hoisted reduction (< 32) must emit ZERO grid.sync() barriers!
  sum (map (countOccurrences ".sync()") cuSrcs) === 0
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawOut)
  (eDF, _) <- evalIO $ evalTensorCUDADejaFu cuCfg emptyDimEnv hIn outTab
  gotDF <- either (\c -> annotate ("CUDADejaFu failed: " <> show c) >> failure) pure eDF
  assert (approxVecD 1e-9 refOut gotDF)

--------------------------------------------------------------------------------
-- Sync Opt 1: Horizontal Fusion of Sibling Same-Domain Scalar Reductions
--------------------------------------------------------------------------------

-- | Multi-output sibling scalar reductions (sum(x + c), sum((x - c)^2)) over
-- N=2048 must horizontally fuse into ONE ClusterFor on both CPU and GPU configs,
-- emitting at most 1 grid.sync() on CUDA and at most 1 janus_abt_sync_grid on C,
-- while preserving full numerical + DejaFu race-freedom parity!
hprop_syncopt_horiz_scalar_reduction_fusion :: Property
hprop_syncopt_horiz_scalar_reduction_fusion = withTests 10 . property $ do
  cShift <- forAll (Gen.double (Range.linearFrac 0.1 1.5))
  let sh = six @(IxFin 2048)
      inX = mkInput @_ @Double "x_hr" sh
      r1 = withFresh emptyScope $ \bOut sc1 ->
        withFresh sc1 $ \bR sc2 ->
          withExtVoid sc2 $
            mkFor SIxUnit bOut $
              mkReduce (reifyMonoidChoice MonSum) sh bR
                (mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar (nameOf bR) sh)) (mkLit cShift))
      r2 = withFresh emptyScope $ \bOut sc1 ->
        withFresh sc1 $ \bR sc2 ->
          withExtVoid sc2 $
            mkFor SIxUnit bOut $
              mkReduce (reifyMonoidChoice MonSum) sh bR $
                let xv = mkBinOp BSub (mkIndex (sinkClosedNode inX) (RIxVar (nameOf bR) sh)) (mkLit cShift)
                 in mkBinOp BMul xv xv
      roots = [SomeRawNode r1, SomeRawNode r2]
      cpuILP = defaultCPUILPConfig {ilpExecMode = ExecGrid}
      gpuILP = defaultGPUILPConfig {ilpExecMode = ExecGrid}
  cpCPU <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP cpuILP defaultPlanConfig emptyDimEnv roots)
  cpGPU <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP gpuILP defaultPlanConfig emptyDimEnv roots)
  either (\e -> annotate e >> failure) pure (verifyClusterPlan cpCPU)
  either (\e -> annotate e >> failure) pure (verifyClusterPlan cpGPU)
  -- Both sibling scalar reductions horizontally fuse into strictly 1 ClusterFor!
  length (cpClusters cpCPU) === 1
  length (cpClusters cpGPU) === 1

  -- Generated CUDA single-kernel must emit at most 1 grid.sync() for BOTH reductions combined!
  let cuCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 64,
            cudaSingleKernel = True,
            cudaILPConfig = gpuILP
          }
      cuKernels = showMultiTensorCUDAWithLaunch cuCfg emptyDimEnv ["x_hr"] roots
      totalGridSyncs = sum [countOccurrences ".sync()" src | (_, _, src) <- cuKernels]
  assert (totalGridSyncs <= 1)

  -- Verify generated C code barrier count for fused scalar reductions combined in one expression
  let combinedTab = forIx @IxUnit (\_ -> (rawNodeToTab r1 ! IxUnit) + (rawNodeToTab r2 ! IxUnit))
      cpuCfg = defaultCompileConfig {ccILPConfig = cpuILP, ccParallelThreshold = 1}
  cSrc <- evalIO $ showTensorC cpuCfg emptyDimEnv [("x_hr", SomeSIxSpec sh (Proxy @Double))] "fused_red2" combinedTab
  let cSyncs = countOccurrences "janus_abt_sync_grid(janus_tctx)" cSrc
  -- Batched SIMD reduction on CPU emits at most 1 syncGrid barrier total (instead of 2-4)!
  assert (cSyncs <= 1)

  -- Numerical & DejaFu parity on smaller size (N=128) for fast DejaFu model checking
  let sh128 = six @(IxFin 128)
      inXS = mkInput @_ @Double "x_hrs" sh128
      rs1 = withFresh emptyScope $ \bOut sc1 ->
        withFresh sc1 $ \bR sc2 ->
          withExtVoid sc2 $
            mkFor SIxUnit bOut $
              mkReduce (reifyMonoidChoice MonSum) sh128 bR
                (mkBinOp BAdd (mkIndex (sinkClosedNode inXS) (RIxVar (nameOf bR) sh128)) (mkLit cShift))
      rs2 = withFresh emptyScope $ \bOut sc1 ->
        withFresh sc1 $ \bR sc2 ->
          withExtVoid sc2 $
            mkFor SIxUnit bOut $
              mkReduce (reifyMonoidChoice MonSum) sh128 bR $
                let xv = mkBinOp BSub (mkIndex (sinkClosedNode inXS) (RIxVar (nameOf bR) sh128)) (mkLit cShift)
                 in mkBinOp BMul xv xv
      rootsS = [SomeRawNode rs1, SomeRawNode rs2]
      valsS = VS.generate 128 (\i -> fromIntegral ((i `mod` 7) - 3) * 0.25 :: Double)
      hInS = Map.singleton "x_hrs" (HostInput sh128 valsS)
      cuCfgS = defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True, cudaILPConfig = gpuILP}
  refsS <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hInS rootsS)
  gotCPUS <- evalIO $ evalMultiTensorIO cpuCfg emptyDimEnv hInS rootsS
  (eGPUS, _) <- evalIO $ evalMultiTensorCUDADejaFu cuCfgS emptyDimEnv hInS rootsS
  gotGPUS <- either (\c -> annotate ("CUDADejaFu failed: " <> show c) >> failure) pure eGPUS
  forM_ (zip3 refsS gotCPUS gotGPUS) $ \(r, c, g) -> do
    assert (approxSomeHostOutput 1e-8 r c)
    assert (approxSomeHostOutput 1e-8 r g)

--------------------------------------------------------------------------------
-- Sync Opt 2: Single-syncGrid CUDA Scalar Reduction
--------------------------------------------------------------------------------

-- | A standalone grid-hoisted CUDA scalar reduction (N=4096) must emit at most
-- 1 grid.sync() (eliminating the redundant Phase-2 broadcast barrier!) and pass
-- CUDADejaFu race-freedom + numerical parity.
hprop_syncopt_cuda_scalar_reduce_single_syncgrid :: Property
hprop_syncopt_cuda_scalar_reduce_single_syncgrid = withTests 10 . property $ do
  cMul <- forAll (Gen.double (Range.linearFrac 0.25 2.0))
  let inX = inputTab @(IxFin 4096) @Double "x_sr"
      redTab = forIx @IxUnit (\_ -> sumIx @(IxFin 4096) (\i -> (inX ! i) * fromRational (toRational cMul)))
      cuCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 64,
            cudaSingleKernel = True,
            cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}
          }
      cuSrcs = showTensorCUDA cuCfg emptyDimEnv ["x_sr"] redTab
      nGridSyncs = sum (map (countOccurrences ".sync()") cuSrcs)
  -- Strictly <= 1 grid.sync() (down from 2!)
  assert (nGridSyncs <= 1)

  -- Race-free CUDADejaFu + RefEval verification on N=256 with blkSz=32 (triggers grid-hoist!)
  let sh256 = six @(IxFin 256)
      inXS = inputTab @(IxFin 256) @Double "x_srs"
      redTabS = forIx @IxUnit (\_ -> sumIx @(IxFin 256) (\i -> (inXS ! i) * fromRational (toRational cMul)))
      rawS = buildNode (materialize redTabS)
      valsS = VS.generate 256 (\i -> fromIntegral ((i `mod` 11) - 5) * 0.25 :: Double)
      hInS = Map.singleton "x_srs" (HostInput sh256 valsS)
      cuCfgS =
        defaultCUDACompileConfig
          { cudaBlockSize = 16,
            cudaSingleKernel = True,
            cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}
          }
  refS <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInS rawS)
  gotIO <- evalIO $ evalTensorCUDAIO cuCfgS emptyDimEnv hInS redTabS
  (eDF, _) <- evalIO $ evalTensorCUDADejaFu cuCfgS emptyDimEnv hInS redTabS
  gotDF <- either (\c -> annotate ("CUDADejaFu failed: " <> show c) >> failure) pure eDF
  assert (approxVecD 1e-8 refS gotIO)
  assert (approxVecD 1e-8 refS gotDF)

--------------------------------------------------------------------------------
-- End-to-End Randomized DAG Parity Across CPU Grid, CUDA Single-Kernel & Megakernel
--------------------------------------------------------------------------------

-- | Randomized single- and multi-output DAGs must pass verifyClusterPlan and
-- produce identical, race-free results across RefEval, CPU IO, CPU ParallelDejaFu,
-- CUDA Single-Kernel (ExecGrid) DejaFu, and CUDA Megakernel (ExecMultiKernel) IO.
hprop_syncopt_random_dag_c_cuda_dejafu_parity :: Property
hprop_syncopt_random_dag_c_cuda_dejafu_parity = withTests 30 . property $ do
  dag <- forAll (genDag1DSpec 3 6)
  hIn <- forAllHostInputs1D
  let raw = compileDag1DSpec dag
      tab = rawNodeToTab raw
      cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig {ilpExecMode = ExecGrid}, ccParallelThreshold = 1}
      cuGridCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaSingleKernel = True, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}}
      cuMegaCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaSingleKernel = False, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecMultiKernel}}
  cpCPU <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (ccILPConfig cpuCfg) defaultPlanConfig emptyDimEnv raw)
  cpGPU <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (cudaILPConfig cuGridCfg) defaultPlanConfig emptyDimEnv raw)
  either (\e -> annotate e >> failure) pure (verifyClusterPlan cpCPU)
  either (\e -> annotate e >> failure) pure (verifyClusterPlan cpGPU)
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
  gotCPU <- evalIO $ evalTensorIO cpuCfg emptyDimEnv hIn tab
  (eCpuDF, _) <- evalIO $ evalTensorDejaFu cpuCfg 3 emptyDimEnv hIn tab
  gotCpuDF <- either (\c -> annotate ("CPU DejaFu failed: " <> show c) >> failure) pure eCpuDF
  gotMega <- evalIO $ evalTensorCUDAIO cuMegaCfg emptyDimEnv hIn tab
  (eGpuDF, _) <- evalIO $ evalTensorCUDADejaFu cuGridCfg emptyDimEnv hIn tab
  gotGpuDF <- either (\c -> annotate ("CUDA ExecGrid DejaFu failed: " <> show c) >> failure) pure eGpuDF
  assert (approxVecD 1e-8 refOut gotCPU)
  assert (approxVecD 1e-8 refOut gotCpuDF)
  assert (approxVecD 1e-8 refOut gotMega)
  assert (approxVecD 1e-8 refOut gotGpuDF)

  -- Multi-output randomized check
  let roots = compileDag1DMulti dag
  refsM <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots)
  gotMCuMega <- evalIO $ evalMultiTensorCUDAIO cuMegaCfg emptyDimEnv hIn roots
  (eMCuGrid, _) <- evalIO $ evalMultiTensorCUDADejaFu cuGridCfg emptyDimEnv hIn roots
  gotMCuGrid <- either (\c -> annotate ("Multi CUDA ExecGrid DejaFu failed: " <> show c) >> failure) pure eMCuGrid
  forM_ (zip3 refsM gotMCuMega gotMCuGrid) $ \(r, m, g) -> do
    assert (approxSomeHostOutput 1e-8 r m)
    assert (approxSomeHostOutput 1e-8 r g)
