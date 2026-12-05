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
  ( -- * Optimizer Backend Selection
    OptBackend (..),
    ILPConfig (..),
    defaultILPConfig,
    defaultCPUILPConfig,
    defaultGPUILPConfig,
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
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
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
import Janus.Tensor.Compile.Fuse (defaultFuseConfig, fuseNode)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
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
import Janus.Tensor.Compile.ILP.Remat (RematResult (..), rematerializeForBudget)
import Janus.Tensor.Compile.ILP.Schedule (scheduleClustersAndPackMultiWithLayouts)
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
  )
import Janus.Tensor.Compile.CSE (cseRawNode)
import Janus.Tensor.Contract.Plan (PlanConfig)
import Janus.Tensor.Contract.Recognize (recognizeContractions)
import Janus.Tensor.IR
  ( IxExpr (..),
    KernelCall (..),
    RawNode (..),
    mkGuardedAffine,
    mkIndex,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxMorph (..), morphSrc, sixEvalSize)

-- | Selectable graph optimization backend for @Janus.Tensor@.
data OptBackend
  = -- | Existing local β-fusion + optic simplification + DFS interval coloring.
    OptClassic
  | -- | Global HiGHS MILP cluster fusion + gather/reindex inlining +
    -- Phase-2 minimum-peak-memory scheduling.
    OptILP !ILPConfig
  deriving stock (Eq, Ord, Show)

data ILPConfig = ILPConfig
  { ilpCostModel :: !ILPCostModel,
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
    -- | Optional scratchpad memory budget (bytes). When @Just budget@ and the
    -- Phase-2 schedule exceeds @budget@, runs Checkmate-style HiGHS MILP
    -- activation checkpointing/rematerialization to trade recomputation for
    -- strictly lower peak scratchpad memory.
    ilpMemoryBudgetBytes :: !(Maybe Int),
    ilpFallbackOnTimeout :: !Bool
  }
  deriving stock (Eq, Ord, Show)

defaultCPUILPConfig :: ILPConfig
defaultCPUILPConfig =
  ILPConfig
    { ilpCostModel = cpuILPCostModel,
      ilpHardwareProfile = HWProfileCPU defaultCPUProfile,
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
      ilpTargetCUDA = False,
      ilpMemoryBudgetBytes = Nothing,
      ilpFallbackOnTimeout = True
    }

defaultGPUILPConfig :: ILPConfig
defaultGPUILPConfig =
  defaultCPUILPConfig
    { ilpCostModel = gpuILPCostModel,
      ilpHardwareProfile = HWProfileGPU a100Profile,
      ilpTargetCUDA = True
    }

defaultMemoryFirstILPConfig :: ILPConfig
defaultMemoryFirstILPConfig =
  defaultCPUILPConfig
    { ilpCostModel = memoryFirstILPCostModel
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
optimizeMultiNodeILP cfg planCfg dEnv roots0 = do
  let roots1 =
        [ let nCSE = cseRawNode n
           in if ilpRecognizeContractions cfg
                then SomeRawNode (recognizeContractions nCSE)
                else SomeRawNode nCSE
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
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = ilpCostModel cfg,
            p1HardwareProfile = effHw,
            p1SolverConfig = solverCfg,
            p1EnableHorizontal = ilpEnableHorizontalFusion cfg,
            p1EnableDiagonal = ilpEnableDiagonalFusion cfg,
            p1EnableLayoutOpt = ilpEnableLayoutOpt cfg,
            p1MaxClusterSize = ilpMaxClusterSize cfg,
            p1MaxHorizDegree = ilpMaxHorizDegree cfg,
            p1TargetCUDA = ilpTargetCUDA cfg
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
      (ordered0, slotMap0, totalScratch0) =
        scheduleClustersAndPackMultiWithLayouts
          layouts
          layoutDims
          (ilpEnablePeakMemSchedule cfg)
          solverCfg
          outDigSet
          allAliases
          (p1Clusters p1Sol)
      -- Optional Checkmate-style activation checkpointing / rematerialization
      (finalClusters, finalSlotMap, finalStepSlots, finalScratch, nRemats) =
        case ilpMemoryBudgetBytes cfg of
          Just budget ->
            case rematerializeForBudget solverCfg budget outDigSet allAliases ordered0 totalScratch0 of
              Just rr ->
                (rrClusters rr, rrFallbackSlots rr, rrStepSlots rr, rrScratchBytes rr, rrNumRemats rr)
              Nothing ->
                (ordered0, slotMap0, IM.empty, totalScratch0, 0)
          Nothing ->
            (ordered0, slotMap0, IM.empty, totalScratch0, 0)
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
      stats =
        ILPStats
          { isNumIRNodes = IM.size (fgNodes fg),
            isNumClusters = length finalClusters,
            isNumManifestBuffers = numManifest,
            isNumInlinedEdges = p1NumInlined p1Sol,
            isNumFusedEdges = p1NumFused p1Sol,
            isPhase1Objective = p1Objective p1Sol,
            isPhase2PeakBytes = finalScratch,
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
            isPhase2PeakBytes = spScratchBytes sp,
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
