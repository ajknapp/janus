{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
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
-- 'NAnnotate'), plus Phase-2 exact minimum-peak-memory cluster scheduling.
module Janus.Tensor.Compile.ILP
  ( -- * Optimizer Backend Selection & Tiers
    OptBackend (..),
    ILPOptTier (..),
    ILPConfig (..),
    ilpConfigForTier,
    defaultILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    aggressiveCPUILPConfig,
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
    SomeRawNode (..),

    -- * Graph Optimization Entry Points
    optimizeNodeILP,
    optimizeToClusterPlan,
    planScratchBytesILP,

    -- * Multi-Output Direct-Write Entry Points (Reverse-Mode AD Sinks)
    optimizeMultiNodeILP,
    optimizeMultiToClusterPlan,
    planMultiScratchBytesILP,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    MathPrecisionPolicy (..),
    a100Profile,
    defaultCPUProfile,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    ILPStats (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterId,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.Fuse (canonicalizeForILP, defaultFuseConfig, fuseNode)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    ilpCostModelFromHardware,
    memoryFirstILPCostModel,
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
    extractFusionGraphMulti,
    solvePhase1Fusion,
  )
import Janus.Tensor.Compile.ILP.Remat (RematResult (..), rematerializeForBudgetWithWork)
import Janus.Tensor.Compile.ILP.Schedule
  ( aggressivePhase2Config,
    defaultPhase2Config,
    evalTheoreticalLivePeakBytes,
    fastPhase2Config,
    scheduleClustersAndPackWithConfig,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig (..), defaultSolverConfig)
import Janus.Tensor.Compile.LoopSchedule
  ( scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
import Janus.Tensor.Compile.Schedule
  ( ScheduledPlan (..),
    SomeStage (..),
    kernelOutEntries,
    scheduleNode,
    stMultiOutEntries,
  )
import Janus.Tensor.Compile.CSE (cseRawNode)
import Janus.Tensor.Contract.Hypergraph (CostModel (..))
import Janus.Tensor.Contract.Plan (PlanConfig (..))
import Janus.Tensor.Contract.Recognize (recognizeContractions)
import Janus.Tensor.IR
  ( Digest,
    IxExpr (..),
    KernelCall (..),
    RawNode (..),
    STMultiCall (..),
    mkGuardedAffine,
    mkIndex,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxMorph (..), morphSrc, sixEvalSize)
import System.IO.Unsafe (unsafePerformIO)

-- | Selectable graph optimization backend for @Janus.Tensor@.
data OptBackend
  = -- | Existing local β-fusion + optic simplification + DFS interval coloring.
    OptClassic
  | -- | Global HiGHS MILP cluster fusion + gather/reindex inlining +
    -- Phase-2 minimum-peak-memory scheduling.
    OptILP !ILPConfig
  deriving stock (Eq, Ord, Show)

-- | Optimization tier governing HiGHS solver budgets, optimality gaps, and
-- search depth while keeping bounded compile-time timeouts.
data ILPOptTier
  = -- | Interactive / JIT tier (~150 ms budget, 1% MIP gap, fast heuristics).
    ILPTierFast
  | -- | Default balanced tier (~500 ms budget, 0.01% MIP gap, exact Phase 1/2/3).
    ILPTierBalanced
  | -- | AOT / peak-performance tier (~2000 ms budget, 0.001% MIP gap, exact 2D
    -- offset strip-packing, wider horizontal fusion, multi-pass windowing, and
    -- top-K contraction-tree co-scoring).
    ILPTierAggressive
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

data ILPConfig = ILPConfig
  { ilpOptTier :: !ILPOptTier,
    ilpCostModel :: !ILPCostModel,
    -- | When 'True', automatically calibrate the Phase-1 cost model from
    -- 'ilpHardwareProfile' via 'ilpCostModelFromHardware' (set to 'False' for
    -- custom models like 'memoryFirstILPCostModel').
    ilpAutoCalibrateCostModel :: !Bool,
    ilpHardwareProfile :: !HardwareProfile,
    ilpPrecisionPolicy :: !MathPrecisionPolicy,
    ilpTimeLimitMs :: !Int,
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
    -- Phase-2 schedule exceeds @budget@, runs Checkmate-style HiGHS MILP
    -- activation checkpointing/rematerialization to trade recomputation for
    -- strictly lower peak scratchpad memory.
    ilpMemoryBudgetBytes :: !(Maybe Int),
    ilpFallbackOnTimeout :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Build an 'ILPConfig' calibrated for a target 'HardwareProfile' and
-- 'ILPOptTier'.
ilpConfigForTier :: HardwareProfile -> ILPOptTier -> ILPConfig
ilpConfigForTier hw tier =
  let isGpu = case hw of
        HWProfileGPU _ -> True
        HWProfileCPU _ -> False
      base =
        ILPConfig
          { ilpOptTier = tier,
            ilpCostModel = if isGpu then gpuILPCostModel else cpuILPCostModel,
            ilpAutoCalibrateCostModel = True,
            ilpHardwareProfile = hw,
            ilpPrecisionPolicy = PrecisionRelaxedAssoc,
            ilpTimeLimitMs = 500,
            ilpMipRelGap = 1.0e-4,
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
        ILPTierFast ->
          base
            { ilpTimeLimitMs = 150,
              ilpMipRelGap = 1.0e-2,
              ilpMaxHorizDegree = 8
            }
        ILPTierBalanced ->
          base
            { ilpTimeLimitMs = 500,
              ilpMipRelGap = 1.0e-4,
              ilpMaxHorizDegree = 16
            }
        ILPTierAggressive ->
          base
            { ilpTimeLimitMs = 2000,
              ilpMipRelGap = 1.0e-5,
              ilpMaxClusterSize = 24,
              ilpMaxHorizDegree = 24
            }

defaultCPUILPConfig :: ILPConfig
defaultCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierBalanced

fastCPUILPConfig :: ILPConfig
fastCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierFast

aggressiveCPUILPConfig :: ILPConfig
aggressiveCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierAggressive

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

-- | Optimize a 'RawNode' DAG using HiGHS ILP, returning @Left err@ if the
-- solver fails or times out without a feasible solution.
optimizeNodeILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  Either String ClusterPlan
optimizeNodeILP cfg planCfg dEnv raw0 =
  optimizeMultiNodeILP cfg planCfg dEnv [SomeRawNode raw0]

data PlanCacheKey = PlanCacheKey
  { pckRoots :: ![Digest],
    pckDimEnv :: !DimEnv,
    pckILPConfig :: !ILPConfig,
    pckCostModelName :: !Text.Text,
    pckCostMemWeight :: !Double,
    pckMaxMemBytes :: !(Maybe Double),
    pckExactThresh :: !Int,
    pckTopK :: !Int,
    pckRestarts :: !Int
  }
  deriving stock (Eq, Ord)

-- | Thread-safe bounded deterministic cache of solved 'ClusterPlan's so
-- repeated compilations of identical graphs avoid redundant HiGHS solves.
clusterPlanCacheRef :: IORef (Map.Map PlanCacheKey ClusterPlan)
clusterPlanCacheRef = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE clusterPlanCacheRef #-}

lookupOrComputePlan ::
  PlanCacheKey ->
  Either String ClusterPlan ->
  Either String ClusterPlan
lookupOrComputePlan key compute = unsafePerformIO $ do
  m <- readIORef clusterPlanCacheRef
  case Map.lookup key m of
    Just hit -> pure (Right hit)
    Nothing ->
      case compute of
        Left err -> pure (Left err)
        Right plan -> do
          atomicModifyIORef' clusterPlanCacheRef $ \mp ->
            let mp' = if Map.size mp >= 256 then Map.singleton key plan else Map.insert key plan mp
             in (mp', ())
          pure (Right plan)
{-# NOINLINE lookupOrComputePlan #-}

-- | Optimize a multi-output 'RawNode' DAG (e.g., reverse-mode AD
-- @[loss, dW_1, ..., dW_L]@) jointly using HiGHS ILP. All requested outputs are
-- kept manifest and written directly to caller-owned output buffers (occupying
-- zero scratchpad bytes).
optimizeMultiNodeILP ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILP _ _ _ [] = Left "optimizeMultiNodeILP: empty output root list"
optimizeMultiNodeILP cfg planCfg0 dEnv roots0 =
  let planCfg =
        case (ilpMemoryBudgetBytes cfg, pcMaxMemoryBytes planCfg0) of
          (Just b, Nothing) -> planCfg0 {pcMaxMemoryBytes = Just (fromIntegral b)}
          _ -> planCfg0
      cacheKey =
        PlanCacheKey
          { pckRoots = [rawNodeDigest n | SomeRawNode n <- roots0],
            pckDimEnv = dEnv,
            pckILPConfig = cfg,
            pckCostModelName = cmName (pcCostModel planCfg),
            pckCostMemWeight = cmMemoryWeight (pcCostModel planCfg),
            pckMaxMemBytes = pcMaxMemoryBytes planCfg,
            pckExactThresh = pcExactThreshold planCfg,
            pckTopK = pcTopK planCfg,
            pckRestarts = pcNumGreedyRestarts planCfg
          }
   in lookupOrComputePlan cacheKey (optimizeMultiNodeILPUncached cfg planCfg dEnv roots0)

optimizeMultiNodeILPUncached ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILPUncached cfg planCfg dEnv roots0 = do
  let roots1 =
        [ let nCan = canonicalizeForILP n
              nRec =
                if ilpRecognizeContractions cfg
                  then recognizeContractions nCan
                  else nCan
           in SomeRawNode (cseRawNode nRec)
          | SomeRawNode n <- roots0
        ]
      solverCfg =
        defaultSolverConfig
          { scTimeLimitMs = ilpTimeLimitMs cfg,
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
            p1EnableHorizontal = ilpEnableHorizontalFusion cfg,
            p1EnableDiagonal = ilpEnableDiagonalFusion cfg,
            p1EnableLayoutOpt = ilpEnableLayoutOpt cfg,
            p1EnableTriangleCuts = ilpOptTier cfg /= ILPTierFast,
            p1ContractTopK = case ilpOptTier cfg of
              ILPTierFast -> 1
              ILPTierBalanced -> 3
              ILPTierAggressive -> 6,
            p1MaxClusterSize = ilpMaxClusterSize cfg,
            p1MaxHorizDegree = ilpMaxHorizDegree cfg,
            p1TargetCUDA = ilpTargetCUDA cfg,
            p1UseParallel = ilpUseParallel cfg
          }
      fg = extractFusionGraphMulti p1Cfg planCfg dEnv roots1
      rawDigs = [resolveAlias (fgAliases fg) (rawNodeDigest n) | SomeRawNode n <- roots1]
      -- Also alias pre-contraction-recognition root digests to their resolved digests
      recRootAliases =
        Map.fromList
          [ (rawNodeDigest n0, d1)
            | (SomeRawNode n0, d1) <- zip roots0 rawDigs,
              rawNodeDigest n0 /= d1
          ]
      allAliases = Map.union recRootAliases (fgAliases fg)
      rootDig = case rawDigs of (d : _) -> d; [] -> error "optimizeMultiNodeILP: impossible"
      outDigSet = Set.fromList rawDigs
  p1Sol <- solvePhase1Fusion p1Cfg fg
  let layouts = p1Layouts p1Sol
      layoutDims = p1LayoutDims p1Sol
      p2Cfg = case ilpOptTier cfg of
        ILPTierFast -> fastPhase2Config
        ILPTierBalanced -> defaultPhase2Config
        ILPTierAggressive -> aggressivePhase2Config
      (ordered0, slotMap0, extraOffs0, totalScratch0) =
        scheduleClustersAndPackWithConfig
          p2Cfg
          layouts
          layoutDims
          (ilpEnablePeakMemSchedule cfg)
          solverCfg
          outDigSet
          allAliases
          (p1Clusters p1Sol)
      -- Optional Checkmate-style activation checkpointing / rematerialization
      (finalClusters, finalSlotMap, finalStepSlots, finalExtraOffs, finalScratch, nRemats) =
        case ilpMemoryBudgetBytes cfg of
          Just budget ->
            case rematerializeForBudgetWithWork (p1ClusterWork p1Sol) layouts layoutDims solverCfg budget outDigSet allAliases ordered0 totalScratch0 of
              Just rr ->
                (rrClusters rr, rrFallbackSlots rr, rrStepSlots rr, rrExtraOffsets rr, rrScratchBytes rr, rrNumRemats rr)
              Nothing ->
                (ordered0, slotMap0, IM.empty, extraOffs0, totalScratch0, 0)
          Nothing ->
            (ordered0, slotMap0, IM.empty, extraOffs0, totalScratch0, 0)
      numManifest =
        length
          [ ()
            | cl <- ordered0,
              (d, _, _) <- clusterManifestOutputs cl,
              not (Set.member d outDigSet)
          ]
      p3Cfg =
        Phase3Config
          { p3Hardware = effHw,
            p3Precision = ilpPrecisionPolicy cfg,
            p3SolverConfig =
              solverCfg
                { scTimeLimitMs = min 100 (max 20 (ilpTimeLimitMs cfg `div` 4)),
                  scMipRelGap = 1.0e-3
                }
          }
      schedules =
        if not (ilpEnableLoopSchedule cfg)
          then IM.empty
          else
            IM.fromList
              [ (clusterId cl, solvePhase3ForCluster p3Cfg dEnv cl)
                | cl <- finalClusters
              ]
      nTiled = length [() | s <- IM.elems schedules, scheduleIsTiled s]
      nVec = length [() | s <- IM.elems schedules, scheduleIsVectorized s]
      nWmma = length [() | s <- IM.elems schedules, scheduleUsesWMMA s]
      theoLivePeak = evalTheoreticalLivePeakBytes layouts layoutDims outDigSet allAliases finalClusters
      estFlops = p1EstTotalFlops p1Sol
      estBytes = p1EstMemoryBytes p1Sol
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
            isNumRematClusters = nRemats,
            isNumNonDefaultLayouts = Map.size layouts,
            isNumTiledClusters = nTiled,
            isNumVectorizedClusters = nVec,
            isNumWMMAClusters = nWmma,
            isUsedFallback = False
          }
  pure
    ClusterPlan
      { cpRootDigest = rootDig,
        cpOutputList = rawDigs,
        cpOutputDigests = outDigSet,
        cpAliases = allAliases,
        cpClusters = finalClusters,
        cpSlots = finalSlotMap,
        cpStepSlots = finalStepSlots,
        cpExtraOffsets = finalExtraOffs,
        cpLayouts = layouts,
        cpLayoutDims = layoutDims,
        cpSchedules = schedules,
        cpHardware = Just effHw,
        cpScratchBytes = finalScratch,
        cpIsStatic = fgAllStatic fg,
        cpStats = stats
      }
  where
    resolveAlias aliases d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveAlias aliases d'
        _ -> d

-- | Optimize a multi-output 'RawNode' DAG into a 'ClusterPlan', failing fast if
-- HiGHS cannot produce a solution.
optimizeMultiToClusterPlan ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  ClusterPlan
optimizeMultiToClusterPlan cfg planCfg dEnv roots0 =
  case optimizeMultiNodeILP cfg planCfg dEnv roots0 of
    Right plan -> plan
    Left err -> error ("Janus.Tensor.Compile.ILP.optimizeMultiToClusterPlan: " <> err)

-- | Compute the exact peak scratchpad size in bytes for a multi-output DAG
-- (excluding caller-owned direct-write outputs).
planMultiScratchBytesILP ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Int
planMultiScratchBytesILP cfg planCfg dEnv =
  cpScratchBytes . optimizeMultiToClusterPlan cfg planCfg dEnv

-- | Optimize a 'RawNode' DAG into a 'ClusterPlan', automatically falling back
-- to a classic single-node 'ClusterPlan' if @ilpFallbackOnTimeout@ is enabled
-- and HiGHS cannot produce a feasible solution within budget.
optimizeToClusterPlan ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  ClusterPlan
optimizeToClusterPlan cfg planCfg dEnv raw0 =
  case optimizeNodeILP cfg planCfg dEnv raw0 of
    Right plan -> plan
    Left err ->
      if ilpFallbackOnTimeout cfg
        then classicPlanToClusterPlan dEnv (scheduleNode planCfg dEnv (fuseNode defaultFuseConfig raw0))
        else error ("Janus.Tensor.Compile.ILP: " <> err)

-- | Convert a classic 'ScheduledPlan' into an equivalent 'ClusterPlan' (used
-- for guaranteed non-regression fallback).
classicPlanToClusterPlan :: DimEnv -> ScheduledPlan -> ClusterPlan
classicPlanToClusterPlan dEnv sp =
  let clusters = concatMap stageToCluster (zip [0 ..] (spStages sp))
      stats =
        ILPStats
          { isNumIRNodes = length (spStages sp),
            isNumClusters = length clusters,
            isNumManifestBuffers = Map.size (spSlots sp),
            isNumInlinedEdges = 0,
            isNumFusedEdges = 0,
            isPhase1Objective = 0.0,
            isPhase1SolveTimeMs = 0.0,
            isPhase1MipGap = 0.0,
            isPhase1Cols = 0,
            isPhase1Rows = 0,
            isPhase1Optimal = False,
            isPhase2PeakBytes = spScratchBytes sp,
            isTheoreticalLivePeakBytes = spScratchBytes sp,
            isEstTotalFlops = 0.0,
            isEstMemoryBytes = 0.0,
            isEstFlopsPerByte = 0.0,
            isNumRematClusters = 0,
            isNumNonDefaultLayouts = 0,
            isNumTiledClusters = 0,
            isNumVectorizedClusters = 0,
            isNumWMMAClusters = 0,
            isUsedFallback = True
          }
   in ClusterPlan
        { cpRootDigest = spRootDigest sp,
          cpOutputList = [spRootDigest sp],
          cpOutputDigests = Set.singleton (spRootDigest sp),
          cpAliases = Map.empty,
          cpClusters = clusters,
          cpSlots = spSlots sp,
          cpStepSlots = IM.empty,
          cpExtraOffsets = IM.empty,
          cpLayouts = Map.empty,
          cpLayoutDims = Map.empty,
          cpSchedules = IM.empty,
          cpHardware = Nothing,
          cpScratchBytes = spScratchBytes sp,
          cpIsStatic = spIsStatic sp,
          cpStats = stats
        }
  where
    stageToCluster :: (Int, SomeStage) -> [FusedCluster]
    stageToCluster (cid, SomeKernelStage callD call outs exB) =
      [ClusterKernelPrim cid callD call outs IM.empty exB]
    stageToCluster (cid, SomeSTMultiStage callD call outs exB) =
      [ClusterRunSTMulti cid callD call outs IM.empty exB]
    stageToCluster (cid, SomeStage dig (node :: RawNode sh b) nEl eB mTree exB) =
      case node of
        NInput {} -> []
        NAnnotate _ _ inner ->
          let sh = rawNodeShape inner
              lv = 100000
           in [ClusterFor cid sh nEl lv [SomeClusterBinding dig (lv + 1) True nEl eB (mkIndex inner (RIxVar lv sh))]]
        NFor _ sh v body ->
          [ClusterFor cid sh nEl v [SomeClusterBinding dig (v + 100000) True nEl eB body]]
        NReindex _ morph inner ->
          let sh = morphSrc morph
              lv = 100000
              expr = case morph of
                MorphIso iso -> mkIndex inner (RIxApplyIso iso (RIxVar lv sh))
                MorphPrism pr -> mkIndex inner (RIxApplyPrism pr (RIxVar lv sh))
                MorphAffine aff -> mkGuardedAffine aff (RIxVar lv sh) (lv + 2) (mkIndex inner (RIxVar (lv + 2) (rawNodeShape inner)))
           in [ClusterFor cid sh nEl lv [SomeClusterBinding dig (lv + 1) True nEl eB expr]]
        NScatter _ cm si sj v dstIx valE ->
          [ClusterScatter cid sj (sixEvalSize dEnv sj) v [] [SomeScatterOp dig cm si nEl eB dstIx valE]]
        NRunAccum _ cm sh prog ->
          [ClusterRunAccum cid dig cm sh nEl eB prog]
        NRunST _ sh prog ->
          [ClusterRunST cid (Proxy @b) dig 100000 True sh nEl eB prog IM.empty 100001 [] exB]
        NRunSTOut _ call _ ->
          [ClusterRunSTMulti cid (smcDigest call) call (stMultiOutEntries dEnv call) IM.empty exB]
        NScan _ sh initE xs cv xv stepE ->
          let lv = max cv xv + 100000
           in [ClusterScanSeq cid sh nEl lv [SeqStepScan (SomeSeqScan dig (lv + 1) True nEl eB initE (mkIndex xs (RIxVar lv sh)) cv xv stepE)]]
        NAssocScan _ mon sh xs ->
          [ClusterAssocScan cid mon sh nEl 100000 [] (mkIndex xs (RIxVar 100000 sh)) dig 100001 True eB [] exB]
        NContract _ sr spec ->
          case mTree of
            Just tr -> [ClusterContract cid dig 100000 True sr spec tr nEl eB 100001 IM.empty [] exB]
            Nothing -> error "classicPlanToClusterPlan: missing ContractionTree"
        NKernelPrim _ call _ ->
          [ClusterKernelPrim cid (kcDigest call) call (kernelOutEntries dEnv call) IM.empty exB]

-- | Compute the exact peak scratchpad size in bytes required under HiGHS ILP
-- optimization (matching 'planScratchBytes' for 'OptClassic').
planScratchBytesILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  Int
planScratchBytesILP cfg planCfg dEnv =
  cpScratchBytes . optimizeToClusterPlan cfg planCfg dEnv
