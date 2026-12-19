{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | High-level HiGHS Integer Linear Programming (ILP) graph optimization
-- backend for @Janus.Tensor@.
--
-- Inspired by van Balen, Keller, de Wolff, & McDonell, /Fusing Gathers with
-- Integer Linear Programming/ (arXiv:2407.13585), extended to optimize every
-- construct in @Janus.Tensor@ ('NFor', 'NReindex' Iso/Prism/Affine, 'NScan',
-- 'NAssocScan', 'NScatter', 'NRunAccum', 'NRunST', 'NContract' transpose
-- absorption & prologue/epilogue fusion, 'NKernelPrim', and zero-copy
-- 'NAnnotate'), with global Phase-1 fusion, Phase-2 exact minimum-peak-memory
-- cluster scheduling, optional Checkmate\/greedy rematerialization, and
-- Phase-3 roofline loop micro-scheduling.
module Janus.Tensor.Compile.ILP
  ( -- * Optimizer Tiers & Configuration
    ILPOptTier (..),
    ILPExecMode (..),
    ILPConfig (..),
    ilpConfigForTier,
    defaultILPConfig,
    greedyCPUILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    aggressiveCPUILPConfig,
    greedyGPUILPConfig,
    defaultGPUILPConfig,
    fastGPUILPConfig,
    aggressiveGPUILPConfig,
    defaultMemoryFirstILPConfig,

    -- * Re-exported Cost Models & Diagnostics
    ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    memoryFirstILPCostModel,
    ILPStats (..),
    PlanRuntimeEstimate (..),
    estimateClusterPlanRuntime,
    SomeRawNode (..),

    -- * Graph Optimization Entry Points
    optimizeNodeILP,
    optimizeNodeILPWithTree,
    optimizeToClusterPlan,
    optimizeToClusterPlanWithTree,
    planScratchBytesILP,

    -- * Multi-Output Direct-Write Entry Points (Reverse-Mode AD Sinks)
    optimizeMultiNodeILP,
    optimizeMultiNodeILPWithTree,
    optimizeMultiToClusterPlan,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    MathPrecisionPolicy (..),
    a100Profile,
    defaultCPUProfile,
    hardwareBarrierLatencySec,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.CSE (CSEAnyNode (..), cseMultiRawNodes)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    ILPStats (..),
    adjustClusterSTExtraScratch,
    assignClusterWavesWith,
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterManifestOutputs,
    cseClusterForBindings,
    emptyILPStats,
    planNeedsParallelGrid,
    pruneDeadClusterManifests,
    splitClusterPlanInvariant,
    verifyClusterPlanTopo,
  )
import Janus.Tensor.Compile.Fuse
  ( alphaCanonicalizeMulti,
    canonicalizeMultiForILP,
    lowerSymbolicKernelContracts,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    ilpCostModelFromHardware,
    memoryFirstILPCostModel,
  )
import Janus.Tensor.Compile.ILP.Estimate
  ( PlanRuntimeEstimate (..),
    estimateClusterPlanRuntime,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( Phase3Config (..),
    solvePhase3ForCluster,
  )
import Janus.Tensor.Compile.ILP.Model
  ( FusionGraph (..),
    ILPPhase1Config (..),
    Phase1Solution (..),
    SomeRawNode (..),
    extractFusionGraphMultiWithTree,
    solvePhase1Fusion,
    solvePhase1Greedy,
  )
import Janus.Tensor.Compile.ILP.Remat
  ( RematResult (..),
    rematerializeForBudgetGreedy,
    rematerializeForBudgetWithWork,
  )
import Janus.Tensor.Compile.ILP.Schedule
  ( aggressivePhase2Config,
    defaultPhase2Config,
    evalTheoreticalLivePeakBytes,
    fastPhase2Config,
    scheduleClustersAndPackWithConfig,
    scheduleClustersWavefrontAndPackWithWaves,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig (..), defaultSolverConfig)
import Janus.Tensor.Compile.Layout (layoutIsRowMajor)
import Janus.Tensor.Compile.Liveness
  ( ExtractedLiveness (..),
    OccurrenceMode (..),
    StepLivenessDesc (..),
    TimeMap (..),
    extractBufferIntervals,
    theoreticalPeakBytes,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
import Janus.Tensor.Compile.Schedule (align64)
import Janus.Tensor.Compile.Verified
  ( StepIdx (..),
    insertDigestAliasOrKeep,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Hypergraph
  ( ContractionTree,
    CostModel (..),
    treeSignature,
  )
import Janus.Tensor.Contract.Plan (PlanConfig (..))
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR
  ( Digest,
    RawNode,
    iterStateInputName,
    iterStepInputName,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, sixEvalSize)
import System.IO.Unsafe (unsafePerformIO)

-- | Optimization tier governing solver budgets, optimality gaps, and
-- search depth. 'ILPTierGreedy' skips HiGHS completely (including
-- rematerialization) and decodes the deterministic greedy fusion + packing
-- plan directly into 'ClusterPlan'.
data ILPOptTier
  = -- | Zero-solver deterministic greedy fusion + topo-order packing (zero HiGHS calls).
    ILPTierGreedy
  | -- | Interactive \/ JIT tier (deterministic 32-node cap, 2% MIP gap, top-1 contraction).
    ILPTierFast
  | -- | Default balanced tier (deterministic 128-node cap, 1% MIP gap, top-3 contractions).
    ILPTierBalanced
  | -- | AOT \/ peak-performance tier (1000-node cap, 0.1% MIP gap, 2D
    -- strip-packing, wider horizontal fusion, top-6 contraction co-scoring).
    ILPTierAggressive
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | Target execution model informing Phase-1 barrier cost and Phase-2
-- wavefront vs. serial packing.
data ILPExecMode
  = -- | Single cooperative grid kernel with explicit barriers (CPU Argobots grid
    -- and CUDA single-kernel cooperative mode).
    ExecGrid
  | -- | Separate per-cluster kernel launches (standard CUDA multi-kernel mode).
    ExecMultiKernel
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

data ILPConfig = ILPConfig
  { ilpOptTier :: !ILPOptTier,
    ilpExecMode :: !ILPExecMode,
    ilpCostModel :: !ILPCostModel,
    -- | When 'True', automatically calibrate the Phase-1 cost model from
    -- 'ilpHardwareProfile' via 'ilpCostModelFromHardware' (set to 'False' for
    -- custom models like 'memoryFirstILPCostModel').
    ilpAutoCalibrateCostModel :: !Bool,
    ilpHardwareProfile :: !HardwareProfile,
    ilpPrecisionPolicy :: !MathPrecisionPolicy,
    -- | Wall-clock safety ceiling (ms); @<= 0@ disables wall-clock cutoff so
    -- termination depends strictly on deterministic node\/iteration limits.
    ilpTimeLimitMs :: !Int,
    -- | Deterministic HiGHS branch-and-bound node cap (@mip_max_nodes@).
    ilpMaxMipNodes :: !(Maybe Int),
    -- | Deterministic HiGHS simplex iteration cap (@simplex_iteration_limit@).
    ilpMaxSimplexIters :: !(Maybe Int),
    ilpMipRelGap :: !Double,
    ilpThreads :: !Int,
    ilpRecognizeContractions :: !Bool,
    ilpEnableHorizontalFusion :: !Bool,
    ilpEnableDiagonalFusion :: !Bool,
    ilpEnableLayoutOpt :: !Bool,
    ilpEnableLoopSchedule :: !Bool,
    ilpEnablePeakMemSchedule :: !Bool,
    ilpMaxClusterSize :: !Int,
    ilpMaxHorizDegree :: !Int,
    ilpTargetCUDA :: !Bool,
    ilpUseParallel :: !Bool,
    -- | Optional scratchpad memory budget (bytes). When @Just budget@ and the
    -- Phase-2 schedule exceeds @budget@, runs Checkmate MILP (or greedy
    -- rematerialization under 'ILPTierGreedy') to trade recomputation for
    -- strictly lower peak scratchpad memory.
    ilpMemoryBudgetBytes :: !(Maybe Int),
    ilpFallbackOnTimeout :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Build an 'ILPConfig' calibrated for a target 'HardwareProfile' and
-- 'ILPOptTier'. All tiers default to @ilpTimeLimitMs = 0@ (strictly
-- deterministic node and iteration limits, single-threaded, seed 0).
ilpConfigForTier :: HardwareProfile -> ILPOptTier -> ILPConfig
ilpConfigForTier hw tier =
  let isGpu = case hw of
        HWProfileGPU _ -> True
        HWProfileCPU _ -> False
      base =
        ILPConfig
          { ilpOptTier = tier,
            ilpExecMode = if isGpu then ExecMultiKernel else ExecGrid,
            ilpCostModel = if isGpu then gpuILPCostModel else cpuILPCostModel,
            ilpAutoCalibrateCostModel = True,
            ilpHardwareProfile = hw,
            ilpPrecisionPolicy = PrecisionRelaxedAssoc,
            ilpTimeLimitMs = 0,
            ilpMaxMipNodes = Just 128,
            ilpMaxSimplexIters = Just 100000,
            ilpMipRelGap = 1.0e-2,
            ilpThreads = 1,
            ilpRecognizeContractions = True,
            ilpEnableHorizontalFusion = True,
            ilpEnableDiagonalFusion = True,
            ilpEnableLayoutOpt = True,
            ilpEnableLoopSchedule = True,
            ilpEnablePeakMemSchedule = True,
            ilpMaxClusterSize = 16,
            ilpMaxHorizDegree = 16,
            ilpTargetCUDA = isGpu,
            ilpUseParallel = True,
            ilpMemoryBudgetBytes = Nothing,
            ilpFallbackOnTimeout = True
          }
   in case tier of
        ILPTierGreedy ->
          base
            { ilpTimeLimitMs = 0,
              ilpMaxMipNodes = Nothing,
              ilpMaxSimplexIters = Nothing,
              ilpEnableHorizontalFusion = False,
              ilpEnableDiagonalFusion = False,
              ilpEnableLayoutOpt = False,
              ilpEnableLoopSchedule = False,
              ilpEnablePeakMemSchedule = False
            }
        ILPTierFast ->
          base
            { ilpTimeLimitMs = 0,
              ilpMaxMipNodes = Just 32,
              ilpMaxSimplexIters = Just 30000,
              ilpMipRelGap = 2.0e-2,
              ilpMaxHorizDegree = 8
            }
        ILPTierBalanced ->
          base
            { ilpTimeLimitMs = 0,
              ilpMaxMipNodes = Just 128,
              ilpMaxSimplexIters = Just 100000,
              ilpMipRelGap = 1.0e-2,
              ilpMaxHorizDegree = 16
            }
        ILPTierAggressive ->
          base
            { ilpTimeLimitMs = 0,
              ilpMaxMipNodes = Just 1000,
              ilpMaxSimplexIters = Just 500000,
              ilpMipRelGap = 1.0e-3,
              ilpMaxClusterSize = 24,
              ilpMaxHorizDegree = 24
            }

greedyCPUILPConfig :: ILPConfig
greedyCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierGreedy

defaultCPUILPConfig :: ILPConfig
defaultCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierBalanced

fastCPUILPConfig :: ILPConfig
fastCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierFast

aggressiveCPUILPConfig :: ILPConfig
aggressiveCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierAggressive

greedyGPUILPConfig :: ILPConfig
greedyGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierGreedy

defaultGPUILPConfig :: ILPConfig
defaultGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierBalanced

fastGPUILPConfig :: ILPConfig
fastGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierFast

aggressiveGPUILPConfig :: ILPConfig
aggressiveGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierAggressive

defaultMemoryFirstILPConfig :: ILPConfig
defaultMemoryFirstILPConfig =
  defaultCPUILPConfig
    { ilpCostModel = memoryFirstILPCostModel,
      ilpAutoCalibrateCostModel = False
    }

defaultILPConfig :: ILPConfig
defaultILPConfig = defaultCPUILPConfig

-- | Optimize a closed 'RawNode VoidS' DAG using HiGHS ILP.
optimizeNodeILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  Either String ClusterPlan
optimizeNodeILP = optimizeNodeILPWithTree Nothing

-- | Optimize a closed 'RawNode VoidS' DAG with an optional explicit root
-- 'ContractionTree' override (matching @WithTree@ execution APIs).
optimizeNodeILPWithTree ::
  forall i a.
  (TensorScalar a) =>
  Maybe ContractionTree ->
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  Either String ClusterPlan
optimizeNodeILPWithTree mTree cfg planCfg dEnv raw0 =
  optimizeMultiNodeILPWithTree mTree cfg planCfg dEnv [SomeRawNode raw0]

-- | Total projection cache key over roots, 'DimEnv', 'ILPConfig', optional
-- 'ContractionTree' override signature, and every field of 'PlanConfig'.
data PlanCacheKey = PlanCacheKey
  { pckRoots :: ![Digest],
    pckDimEnv :: !DimEnv,
    pckILPConfig :: !ILPConfig,
    pckTreeOverride :: !(Maybe String),
    pckCostModelName :: !Text.Text,
    pckCostMemWeight :: !Double,
    pckMaxMemBytes :: !(Maybe Double),
    pckExactThresh :: !Int,
    pckTopK :: !Int,
    pckRestarts :: !Int
  }
  deriving stock (Eq, Ord)

mkPlanCacheKey :: Maybe ContractionTree -> [SomeRawNode] -> DimEnv -> ILPConfig -> PlanConfig -> PlanCacheKey
mkPlanCacheKey mTree roots0 dEnv cfg (PlanConfig (CostModel cmNm _ cmMemW) maxMem exactT topK restarts) =
  PlanCacheKey
    { pckRoots = [rawNodeDigest n | SomeRawNode n <- roots0],
      pckDimEnv = dEnv,
      pckILPConfig = cfg,
      pckTreeOverride = fmap treeSignature mTree,
      pckCostModelName = cmNm,
      pckCostMemWeight = cmMemW,
      pckMaxMemBytes = maxMem,
      pckExactThresh = exactT,
      pckTopK = topK,
      pckRestarts = restarts
    }

clusterPlanCacheRef :: IORef (Map.Map PlanCacheKey ClusterPlan, Map.Map PlanCacheKey ClusterPlan)
clusterPlanCacheRef = unsafePerformIO (newIORef (Map.empty, Map.empty))
{-# NOINLINE clusterPlanCacheRef #-}

lookupOrComputePlan ::
  PlanCacheKey ->
  Either String ClusterPlan ->
  Either String ClusterPlan
lookupOrComputePlan key compute = unsafePerformIO $ do
  (cur, prev) <- readIORef clusterPlanCacheRef
  case Map.lookup key cur of
    Just hit -> pure (Right hit)
    Nothing ->
      case Map.lookup key prev of
        Just hit -> do
          atomicModifyIORef' clusterPlanCacheRef $ \(c, p) ->
            let c' = Map.insert key hit c
             in c' `seq` ((c', p), ())
          pure (Right hit)
        Nothing ->
          case compute of
            Left err -> pure (Left err)
            Right plan -> plan `seq` do
              atomicModifyIORef' clusterPlanCacheRef $ \(c, p) ->
                let nextPair =
                      if Map.size c >= 256
                        then (Map.singleton key plan, c)
                        else (Map.insert key plan c, p)
                 in nextPair `seq` (nextPair, ())
              pure (Right plan)
{-# NOINLINE lookupOrComputePlan #-}

-- | Optimize a multi-output 'RawNode VoidS' DAG jointly using HiGHS ILP.
optimizeMultiNodeILP ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILP = optimizeMultiNodeILPWithTree Nothing

-- | Optimize a multi-output 'RawNode VoidS' DAG with an optional root
-- 'ContractionTree' override.
optimizeMultiNodeILPWithTree ::
  Maybe ContractionTree ->
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILPWithTree _ _ _ _ [] = Left "optimizeMultiNodeILP: empty output root list"
optimizeMultiNodeILPWithTree mTree cfg planCfg0 dEnv roots0 =
  let planCfg =
        case (ilpMemoryBudgetBytes cfg, pcMaxMemoryBytes planCfg0) of
          (Just b, Nothing) -> planCfg0 {pcMaxMemoryBytes = Just (fromIntegral b)}
          _ -> planCfg0
      cacheKey = mkPlanCacheKey mTree roots0 dEnv cfg planCfg
   in lookupOrComputePlan cacheKey (optimizeMultiNodeILPUncached mTree cfg planCfg dEnv roots0)

optimizeMultiNodeILPUncached ::
  Maybe ContractionTree ->
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILPUncached mTree cfg planCfg dEnv roots0 = do
  let rootsCan = canonicalizeMultiForILP roots0
      rootsRec =
        [ let nRec0 =
                lowerUnaryContracts $
                  if ilpRecognizeContractions cfg
                    then recognizeContractions nCan
                    else nCan
              -- Simplify newly-recognized sparse/symbolic contractions too!
              nRec =
                if rawNodeDigest nRec0 /= rawNodeDigest nCan
                  then lowerSymbolicKernelContracts nRec0
                  else nRec0
           in CSEAnyNode nRec
          | SomeRawNode nCan <- rootsCan
        ]
      rootsCSE = [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes rootsRec]
      -- Avoid running alphaCanonicalizeMulti twice when contraction recognition
      -- did not introduce fresh nodes.
      recChanged =
        any
          (\(SomeRawNode a, SomeRawNode b) -> rawNodeDigest a /= rawNodeDigest b)
          (zip rootsCan rootsCSE)
      roots1 = if recChanged then alphaCanonicalizeMulti rootsCSE else rootsCSE
      isGreedy = ilpOptTier cfg == ILPTierGreedy
      solverCfg =
        defaultSolverConfig
          { scTimeLimitMs = ilpTimeLimitMs cfg,
            scMaxMipNodes = ilpMaxMipNodes cfg,
            scMaxSimplexIters = ilpMaxSimplexIters cfg,
            scMipRelGap = ilpMipRelGap cfg,
            scThreads = ilpThreads cfg,
            scQuiet = True
          }
      effHw = case (ilpTargetCUDA cfg, ilpHardwareProfile cfg) of
        (True, HWProfileCPU _) -> HWProfileGPU a100Profile
        (False, HWProfileGPU _) -> HWProfileCPU defaultCPUProfile
        (_, hw) -> hw
      effCostModel =
        if ilpAutoCalibrateCostModel cfg
          then ilpCostModelFromHardware effHw
          else ilpCostModel cfg
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = effCostModel,
            p1HardwareProfile = effHw,
            p1SolverConfig = solverCfg,
            p1EnableHorizontal = not isGreedy && ilpEnableHorizontalFusion cfg,
            p1EnableDiagonal = not isGreedy && ilpEnableDiagonalFusion cfg,
            p1EnableLayoutOpt = not isGreedy && ilpEnableLayoutOpt cfg,
            p1EnableTriangleCuts = not isGreedy && ilpOptTier cfg /= ILPTierFast,
            p1ContractTopK = case ilpOptTier cfg of
              ILPTierGreedy -> 1
              ILPTierFast -> 1
              ILPTierBalanced -> 3
              ILPTierAggressive -> 6,
            p1MaxClusterSize = ilpMaxClusterSize cfg,
            p1MaxHorizDegree = ilpMaxHorizDegree cfg,
            p1TargetCUDA = ilpTargetCUDA cfg,
            p1UseParallel = ilpUseParallel cfg,
            p1SyncPenalty =
              if ilpExecMode cfg == ExecGrid && ilpUseParallel cfg
                then hardwareBarrierLatencySec effHw
                else 0.0
          }
      fg = extractFusionGraphMultiWithTree mTree p1Cfg planCfg dEnv roots1
      rawDigs = [resolveDigestKey (fgAliases fg) (rawNodeDigest n) | SomeRawNode n <- roots1]
      recRootPairs =
        [ (rawNodeDigest n0, d1)
          | (SomeRawNode n0, d1) <- zip roots0 rawDigs,
            rawNodeDigest n0 /= d1
        ]
  p1Sol <-
    if isGreedy
      then solvePhase1Greedy p1Cfg fg
      else solvePhase1Fusion p1Cfg fg
  let allAliasesFinal =
        foldl'
          (\acc (srcD, dstD) -> insertDigestAliasOrKeep srcD dstD acc)
          (p1Aliases p1Sol)
          recRootPairs
      rawDigsFinal = [resolveDigestKey allAliasesFinal d | d <- rawDigs]
  rootDig <- case rawDigsFinal of
    (d : _) -> Right d
    [] -> Left "optimizeMultiNodeILP: empty resolved root digest list"
  let outDigSet = Set.fromList rawDigsFinal
      outputSlices = p1OutputSlices p1Sol
      directOutDigSet =
        Set.union
          outDigSet
          (Set.map (resolveDigestKey allAliasesFinal) (Map.keysSet outputSlices))
      layouts = p1Layouts p1Sol
      layoutDims = p1LayoutDims p1Sol
      clustersPruned =
        map
          cseClusterForBindings
          (pruneDeadClusterManifests allAliasesFinal directOutDigSet (p1Clusters p1Sol))
  clustersIterPlanned <- traverse (planClusterIterateE cfg planCfg dEnv) clustersPruned
  let clustersPreP2 =
        map
          (adjustClusterSTExtraScratch dEnv allAliasesFinal layouts layoutDims)
          clustersIterPlanned
      p2Cfg = case ilpOptTier cfg of
        ILPTierGreedy -> fastPhase2Config
        ILPTierFast -> fastPhase2Config
        ILPTierBalanced -> defaultPhase2Config
        ILPTierAggressive -> aggressivePhase2Config
      useWavePack =
        ilpExecMode cfg == ExecGrid
          && isNothing (ilpMemoryBudgetBytes cfg)
          && (ilpTargetCUDA cfg || planNeedsParallelGrid clustersPreP2)
      -- Reconcile Phase-2 solver caps cleanly with ILPOptTier (never clamp
      -- ILPTierAggressive down to 32 nodes / 2% gap!).
      p2SolverCfg = case ilpOptTier cfg of
        ILPTierGreedy -> solverCfg
        ILPTierFast ->
          solverCfg
            { scMaxMipNodes = fmap (min 32) (scMaxMipNodes solverCfg),
              scMipRelGap = max 2.0e-2 (scMipRelGap solverCfg)
            }
        ILPTierBalanced ->
          solverCfg
            { scMaxMipNodes = fmap (min 64) (scMaxMipNodes solverCfg),
              scMipRelGap = max 1.0e-2 (scMipRelGap solverCfg)
            }
        ILPTierAggressive -> solverCfg
      (orderedHandoff, slotMapH, extraOffsH, totalScratchH, mRefinedWaves) =
        if useWavePack
          then
            let (ordW, sW, eW, scW, wMap) =
                  scheduleClustersWavefrontAndPackWithWaves
                    p2Cfg
                    layouts
                    layoutDims
                    (not isGreedy && ilpEnablePeakMemSchedule cfg)
                    p2SolverCfg
                    directOutDigSet
                    allAliasesFinal
                    clustersPreP2
             in (ordW, sW, eW, scW, Just wMap)
          else
            let (ordS, sS, eS, scS) =
                  scheduleClustersAndPackWithConfig
                    p2Cfg
                    layouts
                    layoutDims
                    (not isGreedy && ilpEnablePeakMemSchedule cfg)
                    p2SolverCfg
                    directOutDigSet
                    allAliasesFinal
                    clustersPreP2
             in (ordS, sS, eS, scS, Nothing)
      -- Optional activation checkpointing / rematerialization:
      -- NEVER invoke HiGHS MILP under ILPTierGreedy!
      (finalClusters, finalSlotMap, finalStepSlots, finalExtraOffs, finalScratch, nRemats) =
        case ilpMemoryBudgetBytes cfg of
          Just budget ->
            let mRR =
                  if isGreedy
                    then rematerializeForBudgetGreedy layouts layoutDims budget directOutDigSet allAliasesFinal orderedHandoff totalScratchH
                    else rematerializeForBudgetWithWork (p1ClusterWork p1Sol) layouts layoutDims solverCfg budget directOutDigSet allAliasesFinal orderedHandoff totalScratchH
             in case mRR of
                  Just rr ->
                    (rrClusters rr, rrFallbackSlots rr, rrStepSlots rr, rrExtraOffsets rr, rrScratchBytes rr, rrNumRemats rr)
                  Nothing ->
                    (orderedHandoff, slotMapH, IM.empty, extraOffsH, totalScratchH, 0)
          Nothing ->
            (orderedHandoff, slotMapH, IM.empty, extraOffsH, totalScratchH, 0)
      -- Compute manifest count and theoretical live peak over finalClusters
      -- (occurrence-aware when rematerialization duplicated steps!).
      numManifest =
        length
          [ ()
            | cl <- finalClusters,
              (d, _, _) <- clusterManifestOutputs cl,
              not (Set.member (resolveDigestKey allAliasesFinal d) directOutDigSet)
          ]
      theoLivePeak =
        if nRemats > 0
          then
            let stepDescs =
                  [ StepLivenessDesc
                      { sldDeps = clusterDeps allAliasesFinal cl,
                        sldOutputs = clusterManifestOutputs cl,
                        sldExtraBytes = clusterExtraScratchBytes cl
                      }
                    | cl <- finalClusters
                  ]
                ext =
                  extractBufferIntervals
                    StepTime
                    PerOccurrence
                    allAliasesFinal
                    layouts
                    layoutDims
                    directOutDigSet
                    stepDescs
             in theoreticalPeakBytes (elIntervals ext)
          else evalTheoreticalLivePeakBytes layouts layoutDims directOutDigSet allAliasesFinal finalClusters
      p3Cfg =
        Phase3Config
          { p3Hardware = effHw,
            p3Precision = ilpPrecisionPolicy cfg,
            p3SolverConfig =
              solverCfg
                { scTimeLimitMs = if ilpTimeLimitMs cfg <= 0 then 0 else min 1000 (max 20 (ilpTimeLimitMs cfg `div` 4)),
                  scMaxMipNodes = fmap (max 100 . (`div` 4)) (ilpMaxMipNodes cfg),
                  scMaxSimplexIters = fmap (max 5000 . (`div` 4)) (ilpMaxSimplexIters cfg),
                  scMipRelGap = 1.0e-3
                }
          }
      solvedScheds =
        if isGreedy || not (ilpEnableLoopSchedule cfg)
          then []
          else
            [ (StepIdx idx, clusterId cl, solvePhase3ForCluster p3Cfg dEnv cl)
              | (idx, cl) <- zip [0 :: Int ..] finalClusters
            ]
      schedules = IM.fromList [(cid, s) | (_, cid, s) <- solvedScheds]
      stepSchedules = Map.fromList [(stIdx, s) | (stIdx, _, s) <- solvedScheds]
      nTiled = length [() | (_, _, s) <- solvedScheds, scheduleIsTiled s]
      nVec = length [() | (_, _, s) <- solvedScheds, scheduleIsVectorized s]
      nWmma = length [() | (_, _, s) <- solvedScheds, scheduleUsesWMMA s]
      draftWaves =
        case mRefinedWaves of
          Just wMap | nRemats == 0 -> wMap
          _ ->
            IM.fromList
              [ (idx, w)
                | (idx, (w, _)) <-
                    zip [0 :: Int ..] (assignClusterWavesWith allAliasesFinal layouts layoutDims finalClusters)
              ]
      draftPlan0 =
        ClusterPlan
          { cpRootDigest = rootDig,
            cpOutputList = rawDigsFinal,
            cpOutputDigests = outDigSet,
            cpOutputSlices = outputSlices,
            cpAliases = allAliasesFinal,
            cpClusters = finalClusters,
            cpSlots = finalSlotMap,
            cpStepSlots = finalStepSlots,
            cpExtraOffsets = finalExtraOffs,
            cpLayouts = layouts,
            cpLayoutDims = layoutDims,
            cpSchedules = schedules,
            cpStepSchedules = stepSchedules,
            cpHardware = Just effHw,
            cpScratchBytes = finalScratch,
            cpIsStatic = fgAllStatic fg,
            cpIsWavePacked = useWavePack && nRemats == 0,
            cpClusterWaves = draftWaves,
            cpTopoWitness = Nothing,
            cpStats = emptyILPStats
          }
      topoCheck = verifyClusterPlanTopo draftPlan0
  topoWit <- case topoCheck of
    Left topoErr -> Left ("optimizeMultiNodeILP: invalid cluster topology: " <> show topoErr)
    Right tw -> Right tw
  let draftPlan = draftPlan0 {cpTopoWitness = Just topoWit}
      rtEst = estimateClusterPlanRuntime effHw (ilpExecMode cfg == ExecGrid) (ilpUseParallel cfg) dEnv draftPlan
      estFlops = max (p1EstTotalFlops p1Sol) (preTotalFlops rtEst)
      estBytes = max (p1EstMemoryBytes p1Sol) (preTotalMemBytes rtEst)
      estAI = if estBytes > 0.0 then estFlops / estBytes else 0.0
      stats =
        ILPStats
          { isNumIRNodes = IM.size (fgNodes fg),
            isNumClusters = length finalClusters,
            isNumManifestBuffers = numManifest,
            isNumInlinedEdges = p1NumInlined p1Sol,
            isNumFusedEdges = p1NumFused p1Sol,
            isPhase1Objective = p1Objective p1Sol,
            isPhase1SolveTimeMs = p1SolveTimeMs p1Sol,
            isPhase1MipGap = p1MipGap p1Sol,
            isPhase1Cols = p1NumCols p1Sol,
            isPhase1Rows = p1NumRows p1Sol,
            isPhase1Optimal = p1IsOptimal p1Sol,
            isPhase2PeakBytes = finalScratch,
            isTheoreticalLivePeakBytes = theoLivePeak,
            isEstTotalFlops = estFlops,
            isEstMemoryBytes = estBytes,
            isEstFlopsPerByte = estAI,
            isEstRuntimeSec = preTotalSec rtEst,
            isEstComputeSec = preComputeSec rtEst,
            isEstMemorySec = preMemorySec rtEst,
            isEstOverheadSec = preOverheadSec rtEst,
            isNumRematClusters = nRemats,
            isNumNonDefaultLayouts =
              length
                [ ()
                  | (d, lay) <- Map.toList layouts,
                    let dims = Map.findWithDefault [] d layoutDims,
                    not (layoutIsRowMajor (length dims) lay)
                ],
            isNumTiledClusters = nTiled,
            isNumVectorizedClusters = nVec,
            isNumWMMAClusters = nWmma,
            isUsedFallback = False
          }
  Right (draftPlan {cpStats = stats})

-- | Optimize a multi-output 'RawNode VoidS' DAG into a 'ClusterPlan',
-- automatically falling back to 'ILPTierGreedy' if @ilpFallbackOnTimeout@ is
-- enabled and HiGHS cannot produce a feasible solution within budget.
optimizeMultiToClusterPlan ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  ClusterPlan
optimizeMultiToClusterPlan = optimizeMultiToClusterPlanWithTree Nothing

optimizeMultiToClusterPlanWithTree ::
  Maybe ContractionTree ->
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  ClusterPlan
optimizeMultiToClusterPlanWithTree mTree cfg planCfg dEnv roots0 =
  case optimizeMultiNodeILPWithTree mTree cfg planCfg dEnv roots0 of
    Right plan -> plan
    Left err ->
      if ilpFallbackOnTimeout cfg && ilpOptTier cfg /= ILPTierGreedy
        then
          let greedyCfg =
                (ilpConfigForTier (ilpHardwareProfile cfg) ILPTierGreedy)
                  { ilpExecMode = ilpExecMode cfg,
                    ilpRecognizeContractions = ilpRecognizeContractions cfg,
                    ilpTargetCUDA = ilpTargetCUDA cfg,
                    ilpUseParallel = ilpUseParallel cfg,
                    ilpPrecisionPolicy = ilpPrecisionPolicy cfg,
                    ilpMemoryBudgetBytes = ilpMemoryBudgetBytes cfg,
                    ilpFallbackOnTimeout = False
                  }
           in case optimizeMultiNodeILPWithTree mTree greedyCfg planCfg dEnv roots0 of
                Right fb -> fb {cpStats = (cpStats fb) {isUsedFallback = True}}
                Left err2 -> error ("Janus.Tensor.Compile.ILP.optimizeMultiToClusterPlan (greedy fallback failed): " <> err <> " / " <> err2)
        else error ("Janus.Tensor.Compile.ILP.optimizeMultiToClusterPlan: " <> err)

-- | Optimize a closed 'RawNode VoidS' DAG into a 'ClusterPlan', automatically
-- falling back to 'ILPTierGreedy' if @ilpFallbackOnTimeout@ is enabled.
optimizeToClusterPlan ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  ClusterPlan
optimizeToClusterPlan = optimizeToClusterPlanWithTree Nothing

-- | Optimize a closed 'RawNode VoidS' DAG with an optional root
-- 'ContractionTree' override.
optimizeToClusterPlanWithTree ::
  forall i a.
  (TensorScalar a) =>
  Maybe ContractionTree ->
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  ClusterPlan
optimizeToClusterPlanWithTree mTree cfg planCfg dEnv raw0 =
  optimizeMultiToClusterPlanWithTree mTree cfg planCfg dEnv [SomeRawNode raw0]

-- | Plan nested 'ClusterIterate' step bodies via 'Either String' (never calling
-- partial 'optimizeToClusterPlan' inside 'optimizeMultiNodeILP').
planClusterIterateE ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  FusedCluster ->
  Either String FusedCluster
planClusterIterateE cfg planCfg dEnv = \case
  cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citStepBody = stepBody, citElemBytes = elemB}) -> do
    cplan0 <- case optimizeNodeILP cfg planCfg dEnv stepBody of
      Right p -> Right p
      Left err
        | ilpFallbackOnTimeout cfg && ilpOptTier cfg /= ILPTierGreedy ->
            let greedyCfg =
                  (ilpConfigForTier (ilpHardwareProfile cfg) ILPTierGreedy)
                    { ilpExecMode = ilpExecMode cfg,
                      ilpRecognizeContractions = ilpRecognizeContractions cfg,
                      ilpTargetCUDA = ilpTargetCUDA cfg,
                      ilpUseParallel = ilpUseParallel cfg,
                      ilpPrecisionPolicy = ilpPrecisionPolicy cfg,
                      ilpMemoryBudgetBytes = ilpMemoryBudgetBytes cfg,
                      ilpFallbackOnTimeout = False
                    }
             in optimizeNodeILP greedyCfg planCfg dEnv stepBody
        | otherwise -> Left ("planClusterIterate: " <> err)
    let varIns = Set.fromList [iterStepInputName, iterStateInputName]
        (mPreP, loopP, stepScratch) = case splitClusterPlanInvariant varIns cplan0 of
          Just (preP, lpP, totSc) -> (Just preP, lpP, totSc)
          Nothing -> (Nothing, cplan0, cpScratchBytes cplan0)
        stSize = sixEvalSize dEnv st
        diagSize = sixEvalSize dEnv diag
        bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
        exB = 2 * bufBytes + 64 + stepScratch
    Right (cl {citStepPrePlan = mPreP, citStepLoopPlan = Just loopP, citExtraScratchBytes = exB})
  other -> Right other

-- | Compute the exact peak scratchpad size in bytes required under the unified
-- 'ClusterPlan' optimizer.
planScratchBytesILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  Int
planScratchBytesILP cfg planCfg dEnv =
  cpScratchBytes . optimizeToClusterPlan cfg planCfg dEnv
