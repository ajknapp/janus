{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Integration of @Janus.Tensor@ top-@K@ contraction planning with
-- "Janus.Bench" for empirical benchmarking, CSV reporting, selection
-- persistence ('saveSelection', 'loadSelection', 'loadSelectionTH'), and
-- zero-overhead production deployment ('runProduction').
module Janus.Tensor.Bench
  ( -- * Kernel Tile & Execution Tuning Configuration
    TileConfig (..),
    defaultTileConfigs,

    -- * Higher-Kinded Choice Record (`TensorTuneChoices`)
    TensorTuneChoices (..),
    tcContractionPlan,
    tcTileConfig,
    tcCpuParallel,
    tcVectorize,

    -- * Top-K Contraction, Phase-3 Loop-Schedule, & Optimizer Backend Candidate Generators for `Janus.Bench`
    topKContractionChoices,
    topKSimpleChoiceSpace,
    topKScheduleChoices,
    topKScheduleChoiceSpace,
    topKCPUContractionChoices,
    topKGPUContractionChoices,
    describeClusterSchedule,
    optBackendChoices,
    optBackendChoiceSpace,
    optTierChoices,
    optTierChoiceSpace,
    tensorChoiceSpace,
    defaultTensorChoiceSpace,

    -- * Re-exported `Janus.Bench` Persistence & Production API
    ChoiceSpace,
    ChoiceSelection (..),
    SelectionSpec,
    BenchConfig (..),
    defaultBenchConfig,
    saveSelection,
    loadSelection,
    loadSelectionSpec,
    loadSelectionTH,
    resolveSelection,
    resolveSelectionOrFail,
    extractSelectionSpec,
    runProduction,
    choose,
    chooseDescription,
    simpleImpl,
  )
where

import Control.Lens (Lens')
import Data.Functor.Const (Const (..))
import Data.HKD
  ( FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
  )
import qualified Data.Kind as K
import Data.List (intercalate)
import GHC.Generics (Generic)
import Janus.Bench
  ( BenchConfig (..),
    Candidates (..),
    ChoiceColumns (..),
    ChoiceSelection (..),
    ChoiceSpace,
    SelectionSpec,
    SimpleChoice (..),
    candidates,
    choose,
    chooseDescription,
    defaultBenchConfig,
    extractSelectionSpec,
    implWithId,
    loadSelection,
    loadSelectionSpec,
    loadSelectionTH,
    resolveSelection,
    resolveSelectionOrFail,
    runProduction,
    saveSelection,
    simpleImpl,
  )
import Janus.Backend.C.Hardware (CPUProfile, GPUProfile, HardwareProfile)
import Janus.Tensor.Compile.Cluster (FusedCluster)
import Janus.Tensor.Compile.ILP
  ( ILPOptTier (..),
    OptBackend (..),
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    defaultMemoryFirstILPConfig,
    ilpConfigForTier,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims,
    Phase3Config,
    solvePhase3CPUContractionTopK,
    solvePhase3GPUContractionTopK,
    solvePhase3TopK,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    GPUMicroSchedule (..),
  )
import Janus.Tensor.Contract.Hypergraph (ContractionTree, Hypergraph)
import Janus.Tensor.Contract.Plan (PlanCandidate (..), PlanConfig (..), planTopK)
import Janus.Tensor.Index (DimEnv)

--------------------------------------------------------------------------------
-- 1. Tile Configuration & HKD Choice Record (`TensorTuneChoices`)
--------------------------------------------------------------------------------

data TileConfig = TileConfig
  { tileM :: !Int,
    tileN :: !Int,
    tileK :: !Int
  }
  deriving stock (Eq, Ord, Show, Generic)

defaultTileConfigs :: [TileConfig]
defaultTileConfigs =
  [ TileConfig 16 16 16,
    TileConfig 32 32 16,
    TileConfig 64 64 16
  ]

-- | Higher-kinded choice record plugging directly into "Janus.Bench"
-- ('benchmarkAndSelectCWithSetup', 'benchmarkAndSelectIOWithSetup',
-- 'saveSelection', 'loadSelectionTH', 'runProduction').
data TensorTuneChoices (f :: K.Type -> K.Type) = TensorTuneChoices
  { _tcContractionPlan :: !(f ContractionTree),
    _tcTileConfig :: !(f TileConfig),
    _tcCpuParallel :: !(f Bool),
    _tcVectorize :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance
  (Eq (f ContractionTree), Eq (f TileConfig), Eq (f Bool)) =>
  Eq (TensorTuneChoices f)

deriving stock instance
  (Ord (f ContractionTree), Ord (f TileConfig), Ord (f Bool)) =>
  Ord (TensorTuneChoices f)

deriving stock instance
  (Show (f ContractionTree), Show (f TileConfig), Show (f Bool)) =>
  Show (TensorTuneChoices f)

tcContractionPlan :: Lens' (TensorTuneChoices f) (f ContractionTree)
tcContractionPlan k s = (\x -> s {_tcContractionPlan = x}) <$> k (_tcContractionPlan s)

tcTileConfig :: Lens' (TensorTuneChoices f) (f TileConfig)
tcTileConfig k s = (\x -> s {_tcTileConfig = x}) <$> k (_tcTileConfig s)

tcCpuParallel :: Lens' (TensorTuneChoices f) (f Bool)
tcCpuParallel k s = (\x -> s {_tcCpuParallel = x}) <$> k (_tcCpuParallel s)

tcVectorize :: Lens' (TensorTuneChoices f) (f Bool)
tcVectorize k s = (\x -> s {_tcVectorize = x}) <$> k (_tcVectorize s)

instance FFunctor TensorTuneChoices where
  ffmap f (TensorTuneChoices p t par vec) =
    TensorTuneChoices (f p) (f t) (f par) (f vec)

instance FFoldable TensorTuneChoices where
  ffoldMap f (TensorTuneChoices p t par vec) =
    f p <> f t <> f par <> f vec

instance FTraversable TensorTuneChoices where
  ftraverse f (TensorTuneChoices p t par vec) =
    TensorTuneChoices <$> f p <*> f t <*> f par <*> f vec

instance FZip TensorTuneChoices where
  fzipWith f (TensorTuneChoices p1 t1 par1 vec1) (TensorTuneChoices p2 t2 par2 vec2) =
    TensorTuneChoices (f p1 p2) (f t1 t2) (f par1 par2) (f vec1 vec2)

instance ChoiceColumns TensorTuneChoices where
  choiceColumns =
    TensorTuneChoices
      { _tcContractionPlan = Const "contraction_plan",
        _tcTileConfig = Const "tile_config",
        _tcCpuParallel = Const "cpu_parallel",
        _tcVectorize = Const "vectorize"
      }

--------------------------------------------------------------------------------
-- 2. Top-K Contraction Candidate Generators for `Janus.Bench`
--------------------------------------------------------------------------------

-- | Convert the top-@K@ contraction trees produced by 'planTopK' into a
-- "Janus.Bench" 'Candidates' list with stable programmatic IDs and readable
-- parenthesization/FLOP descriptions.
topKContractionChoices :: PlanConfig -> Hypergraph -> Candidates ContractionTree
topKContractionChoices cfg hg =
  candidates
    [ implWithId (pcId c) (pcDescription c) (pcTree c)
      | c <- planTopK cfg hg
    ]

-- | Single-dimension 'ChoiceSpace' containing just the top-@K@ contraction
-- trees (for fast contraction-order-only empirical selection).
topKSimpleChoiceSpace :: PlanConfig -> Hypergraph -> ChoiceSpace (SimpleChoice ContractionTree)
topKSimpleChoiceSpace cfg hg =
  SimpleChoice (topKContractionChoices cfg hg)

-- | Empirical benchmark candidates comparing 'OptClassic' against the HiGHS
-- ILP optimizer presets (CPU Roofline, GPU Roofline, and Memory-First).
optBackendChoices :: Candidates OptBackend
optBackendChoices =
  candidates
    [ implWithId "opt_classic" "Classic local beta-fusion + DFS schedule" OptClassic,
      implWithId "opt_ilp_cpu" "HiGHS ILP (CPU Roofline)" (OptILP defaultCPUILPConfig),
      implWithId "opt_ilp_gpu" "HiGHS ILP (GPU Roofline)" (OptILP defaultGPUILPConfig),
      implWithId "opt_ilp_mem" "HiGHS ILP (Memory-First)" (OptILP defaultMemoryFirstILPConfig)
    ]

-- | Single-dimension 'ChoiceSpace' for empirically benchmarking graph
-- optimization backends ('OptClassic' vs 'OptILP' presets).
optBackendChoiceSpace :: ChoiceSpace (SimpleChoice OptBackend)
optBackendChoiceSpace = SimpleChoice optBackendChoices

-- | Empirical benchmark candidates comparing 'OptClassic' against all three
-- explicit 'ILPOptTier' optimization tiers for a target 'HardwareProfile'.
optTierChoices :: HardwareProfile -> Candidates OptBackend
optTierChoices hw =
  candidates
    [ implWithId "opt_classic" "Classic local beta-fusion + DFS schedule" OptClassic,
      implWithId "opt_ilp_fast" "HiGHS ILP (Fast tier, 150ms)" (OptILP (ilpConfigForTier hw ILPTierFast)),
      implWithId "opt_ilp_balanced" "HiGHS ILP (Balanced tier, 500ms)" (OptILP (ilpConfigForTier hw ILPTierBalanced)),
      implWithId "opt_ilp_aggressive" "HiGHS ILP (Aggressive tier, 2000ms)" (OptILP (ilpConfigForTier hw ILPTierAggressive))
    ]

optTierChoiceSpace :: HardwareProfile -> ChoiceSpace (SimpleChoice OptBackend)
optTierChoiceSpace = SimpleChoice . optTierChoices

-- | Full multi-dimensional tensor tuning 'ChoiceSpace' combining the top-@K@
-- contraction trees with tile sizes, Argobots CPU parallelism, and SIMD
-- vectorization flags.
tensorChoiceSpace ::
  PlanConfig ->
  Hypergraph ->
  [TileConfig] ->
  [Bool] ->
  [Bool] ->
  ChoiceSpace TensorTuneChoices
tensorChoiceSpace cfg hg tiles parFlags vecFlags =
  TensorTuneChoices
    { _tcContractionPlan = topKContractionChoices cfg hg,
      _tcTileConfig =
        candidates
          [ implWithId
              ("tile_" <> show (tileM t) <> "x" <> show (tileN t) <> "x" <> show (tileK t))
              ("tile(" <> show (tileM t) <> "," <> show (tileN t) <> "," <> show (tileK t) <> ")")
              t
            | t <- tiles
          ],
      _tcCpuParallel =
        candidates
          [ implWithId (if b then "par_argobots" else "serial") (if b then "Argobots parallel" else "Serial") b
            | b <- parFlags
          ],
      _tcVectorize =
        candidates
          [ implWithId (if b then "simd_on" else "simd_off") (if b then "SIMD enabled" else "Scalar") b
            | b <- vecFlags
          ]
    }

defaultTensorChoiceSpace :: PlanConfig -> Hypergraph -> ChoiceSpace TensorTuneChoices
defaultTensorChoiceSpace cfg hg =
  tensorChoiceSpace cfg hg defaultTileConfigs [True, False] [True, False]

--------------------------------------------------------------------------------
-- 3. Phase-3 Top-K MILP Schedule Candidate Generators (No-Good Cuts)
--------------------------------------------------------------------------------

-- | Concise human-readable description of a Phase-3 'ClusterSchedule'.
describeClusterSchedule :: ClusterSchedule -> String
describeClusterSchedule = \case
  ClusterScheduleDefault -> "default"
  ClusterScheduleCPU c ->
    "cpu_reg"
      <> show (cmsRegTile c)
      <> "_L1"
      <> show (cmsTileL1 c)
      <> "_L2"
      <> show (cmsTileL2 c)
      <> "_L3"
      <> show (cmsTileL3 c)
      <> "_vec"
      <> show (cmsVecWidth c)
      <> "_trav"
      <> show (cmsTileTraversal c)
  ClusterScheduleGPU g ->
    "gpu_cta"
      <> show (gmsGridTile g)
      <> "_blk"
      <> show (gmsBlockDims g)
      <> "_thr"
      <> show (gmsThreadTile g)
      <> "_bk"
      <> show (gmsKTile g)
      <> (if gmsDoubleBuffer g then "_db" else "")
      <> (if gmsUseCpAsync g then "_cpasync" else "")
      <> (maybe "" (const "_wmma") (gmsUseWMMA g))
  ClusterScheduleContract steps ->
    "contract["
      <> intercalate "," [show sid <> ":" <> describeClusterSchedule sc | (sid, sc) <- steps]
      <> "]"

-- | Generate top-@K@ distinct Phase-3 schedules for any 'FusedCluster' via
-- HiGHS binary no-good cuts and wrap them as 'Candidates' for "Janus.Bench".
topKScheduleChoices ::
  Phase3Config ->
  DimEnv ->
  Int ->
  FusedCluster ->
  Candidates ClusterSchedule
topKScheduleChoices cfg dEnv k cl =
  candidates
    [ implWithId
        ("sched_rank_" <> show rank)
        ("rank " <> show rank <> " (est=" <> show (round obj :: Int) <> "ns): " <> describeClusterSchedule sched)
        sched
      | (rank, (obj, sched)) <- zip [0 :: Int ..] (solvePhase3TopK cfg dEnv k cl)
    ]

-- | Single-dimension 'ChoiceSpace' over the top-@K@ Phase-3 schedules for a cluster.
topKScheduleChoiceSpace ::
  Phase3Config ->
  DimEnv ->
  Int ->
  FusedCluster ->
  ChoiceSpace (SimpleChoice ClusterSchedule)
topKScheduleChoiceSpace cfg dEnv k cl =
  SimpleChoice (topKScheduleChoices cfg dEnv k cl)

-- | Direct top-@K@ CPU contraction (BLIS) schedule candidates for empirical tuning.
topKCPUContractionChoices ::
  Phase3Config ->
  CPUProfile ->
  Int ->
  ContractionDims ->
  Candidates ClusterSchedule
topKCPUContractionChoices cfg cpu k cd =
  candidates
    [ let sched = ClusterScheduleCPU s
       in implWithId
            ("cpu_blis_rank_" <> show rank)
            ("rank " <> show rank <> " (est=" <> show (round obj :: Int) <> "ns): " <> describeClusterSchedule sched)
            sched
      | (rank, (obj, s)) <- zip [0 :: Int ..] (solvePhase3CPUContractionTopK cfg cpu k cd)
    ]

-- | Direct top-@K@ GPU contraction schedule candidates for empirical tuning.
topKGPUContractionChoices ::
  Phase3Config ->
  GPUProfile ->
  Int ->
  ContractionDims ->
  Candidates ClusterSchedule
topKGPUContractionChoices cfg gpu k cd =
  candidates
    [ let sched = ClusterScheduleGPU s
       in implWithId
            ("gpu_gemm_rank_" <> show rank)
            ("rank " <> show rank <> " (est=" <> show (round obj :: Int) <> "ns): " <> describeClusterSchedule sched)
            sched
      | (rank, (obj, s)) <- zip [0 :: Int ..] (solvePhase3GPUContractionTopK cfg gpu k cd)
    ]
