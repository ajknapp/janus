{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Comprehensive "Janus.Bench" tuning suite for all CPU BLIS kernel families
-- in "Janus.Tensor.Lower.CPU.BLIS" plus empirical host 'ILPCostModel'
-- calibration.
--
-- Tunes all 6 BLIS kernel families end-to-end inside compiled native C via
-- 'benchmarkAndSelectCWithSetup' (@LinuxX86_64@, AVX-512/AVX2 SIMD via
-- 'lowerTensorCPUSIMD'), persists every winning 'ChoiceSelection' to disk via
-- 'saveSelection', and reports wall-clock ms, GFLOP/s, GB/s, arithmetic
-- intensity (FLOP/byte), and % host Roofline peak:
--
-- 1. Real SIMD GEMM & Batched GEMM ('runBLISSIMD': Float, Double, Batched Float)
-- 2. Real Level-1 / Level-2 BLIS ('runBLISDotReal', 'runBLISGemvReal', 'runBLISGevmReal')
-- 3. Complex BLIS ('runBLISComplexContract', 'runBLISDotComplex', 'runBLISGemvComplex')
-- 4. BLIS SIMD Matrix Trace ('lowerBLISTraceSIMD')
-- 5. Generic Semiring BLIS ('lowerBLISContractGenericWithIO': TropicalMaxSR)
-- 6. Tiled L1 2D Transpose ('lowerTiledTransposeCPUWithIO')
module Janus.Tensor.Bench.BLIS
  ( -- * Choice & Result Types
    BLISTuneChoice (..),
    BLISKernelResult (..),
    BLISBenchSuite (..),
    blisContractionChoiceSpace,
    blisLargeContractionChoiceSpace,
    blisElementwiseChoiceSpace,
    blisParallelChoiceSpace,
    describeBLISChoice,

    -- * Full Suite & Single-Kernel Runners (Saves Selections via `saveSelection`)
    defaultBLISBenchConfig,
    tuneAllBLISKernels,
    tuneBLISKernelsForSuite,
    tuneBLISGemmFloatQuick,
    loadBLISSelection,
    formatBLISSummaryCSV,

    -- * Empirical ILP Cost Model Calibration
    calibrateILPCostModel,
  )
where

import Data.Complex (Complex (..))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.List (intercalate, nubBy)
import Foreign.Ptr (Ptr)
import Foreign.Storable (sizeOf)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Janus.Backend.C (JanusCMTCSE, JanusCTCSE, withJanusC)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    HardwareProfile (..),
    cpuPeakFlopsDouble,
    cpuPeakFlopsFloat,
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Bench
  ( BenchConfig (..),
    BenchT,
    ChoiceSelection (..),
    ChoiceSpace,
    SelectionSpec,
    SimpleChoice (..),
    benchmarkAndSelectCWithSetup,
    choose,
    defaultBenchConfig,
    implWithId,
    liftBenchM,
    loadSelection,
    saveSelection,
    simpleChoiceSpace,
    simpleImpl,
  )
import Janus.Command.Memory (CmdMem (..), CmdStorable (..))
import Janus.Command.Range (rangeM)
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (withJanusType)
import Janus.Expression.Cast (ExpFloatingCast (..), ExpPtrCast (..))
import Janus.Expression.Inject (ExpInject (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Tensor.Algebra (TensorScalar, TropicalMaxSR)
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    defaultCPUILPConfig,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    ilpCostModelFromHardware,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    ElementwiseProfile (..),
    defaultPhase3Config,
    solvePhase3CPUContractionTopK,
    solvePhase3CPUElementwiseTopK,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    TileTraversalOrder (..),
    defaultCPUMicroSchedule,
  )
import Janus.Tensor.Contract (contractWith, ind, sumOver, (.*))
import Janus.Tensor.DSL
  ( IxExpr (..),
    forIx,
    inputTab,
    sumIx,
    transposeTab,
    (!),
  )
import Janus.Tensor.IR (Expr, Tab)
import Janus.Tensor.Index (IxFin, IxProd, IxSet, emptyDimEnv, six)
import Janus.Tensor.Linalg (dot, matmul, matvec, trace, vecmat)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    bindInputView,
    defaultCompileConfig,
    emptyInputs,
    lowerTensorCPUSIMD,
  )
import Janus.Tensor.Types (mkTensorView)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((<.>), (</>))
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- 1. Choice & Result Representations
--------------------------------------------------------------------------------

-- | A concrete BLIS kernel tuning candidate: Phase-3 'CPUMicroSchedule' paired
-- with an explicit serial/parallel dispatch flag.
data BLISTuneChoice = BLISTuneChoice
  { btcId :: !String,
    btcSchedule :: !CPUMicroSchedule,
    btcUseParallel :: !Bool
  }
  deriving stock (Eq, Ord, Show, Generic)

-- | Selector for which subset of the BLIS kernel benchmark suite to run.
data BLISBenchSuite
  = -- | Original 12 small/medium baseline kernels.
    BLISSuiteSmall
  | -- | Large & XLarge kernels up through 2048x2048 and 4096x4096 square matrices.
    BLISSuiteLarge
  | -- | Both small baseline and large/xlarge suites.
    BLISSuiteAll
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)

-- | Summary report for a tuned BLIS kernel benchmark.
data BLISKernelResult = BLISKernelResult
  { bkrName :: !String,
    bkrFamily :: !String,
    bkrWinnerId :: !String,
    bkrSelectionPath :: !FilePath,
    bkrMedianMs :: !Double,
    bkrGFlops :: !Double,
    bkrGBs :: !Double,
    bkrFlopsPerByte :: !Double,
    bkrRooflinePct :: !Double
  }
  deriving stock (Eq, Ord, Show, Generic)

describeBLISChoice :: BLISTuneChoice -> String
describeBLISChoice c =
  let s = btcSchedule c
      parTag = if btcUseParallel c then "par" else "ser"
   in btcId c
        <> " ["
        <> parTag
        <> ",reg="
        <> show (cmsRegTile s)
        <> ",L1="
        <> show (cmsTileL1 s)
        <> ",L2="
        <> show (cmsTileL2 s)
        <> ",L3="
        <> show (cmsTileL3 s)
        <> ",uk="
        <> show (cmsUnroll s)
        <> "]"

-- | Fast, accurate default 'BenchConfig' for BLIS micro-kernel tuning.
defaultBLISBenchConfig :: BenchConfig
defaultBLISBenchConfig =
  defaultBenchConfig
    { benchWarmupIters = 2,
      benchSamples = 12,
      benchBootstrapDraws = 100,
      benchMinBatchTicks = 200000
    }

--------------------------------------------------------------------------------
-- 2. Candidate Generators (Phase-3 Top-K + Parallel/Serial Variants)
--------------------------------------------------------------------------------

-- | Build a 'ChoiceSpace' of top-@K@ Phase-3 BLIS contraction schedules
-- (plus serial/parallel comparison for the rank-1 schedule).
blisContractionChoiceSpace ::
  CPUProfile ->
  Int ->
  ContractionDims ->
  ChoiceSpace (SimpleChoice BLISTuneChoice)
blisContractionChoiceSpace cpu topK cd =
  let p3Cfg = defaultPhase3Config (HWProfileCPU cpu)
      rawTop = map snd (solvePhase3CPUContractionTopK p3Cfg cpu (max 1 topK) cd)
      dedup = nubBy (\a b -> cmsRegTile a == cmsRegTile b && cmsTileL1 a == cmsTileL1 b && cmsTileL2 a == cmsTileL2 b && cmsTileL3 a == cmsTileL3 b && cmsUnroll a == cmsUnroll b) rawTop
      parChoices =
        [ BLISTuneChoice ("p3_k" <> show idx <> "_par") s True
          | (idx, s) <- zip [1 :: Int ..] dedup
        ]
      serChoice =
        case dedup of
          (s0 : _) -> [BLISTuneChoice "p3_k1_ser" s0 False]
          [] -> []
      allC = parChoices <> serChoice
   in simpleChoiceSpace [implWithId (btcId c) (describeBLISChoice c) c | c <- allC]

-- | Build a parallel-only 'ChoiceSpace' of top-@K@ Phase-3 BLIS contraction
-- schedules for large matrices (@N >= 2048@) where serial execution is
-- non-competitive.
blisLargeContractionChoiceSpace ::
  CPUProfile ->
  Int ->
  ContractionDims ->
  ChoiceSpace (SimpleChoice BLISTuneChoice)
blisLargeContractionChoiceSpace cpu topK cd =
  let p3Cfg = defaultPhase3Config (HWProfileCPU cpu)
      rawTop = map snd (solvePhase3CPUContractionTopK p3Cfg cpu (max 1 topK) cd)
      dedup = nubBy (\a b -> cmsRegTile a == cmsRegTile b && cmsTileL1 a == cmsTileL1 b && cmsTileL2 a == cmsTileL2 b && cmsTileL3 a == cmsTileL3 b && cmsUnroll a == cmsUnroll b) rawTop
      parChoices =
        [ BLISTuneChoice ("p3_k" <> show idx <> "_par") s True
          | (idx, s) <- zip [1 :: Int ..] dedup
        ]
   in simpleChoiceSpace [implWithId (btcId c) (describeBLISChoice c) c | c <- parChoices]

-- | Build a 'ChoiceSpace' of Phase-3 L1-tile / traversal / parallel candidates
-- for tiled 2D transpose ('lowerTiledTransposeCPUWithIO').
blisElementwiseChoiceSpace ::
  CPUProfile ->
  Int ->
  ElementwiseProfile ->
  ChoiceSpace (SimpleChoice BLISTuneChoice)
blisElementwiseChoiceSpace cpu topK ep =
  let p3Cfg = defaultPhase3Config (HWProfileCPU cpu)
      rawTop = map snd (solvePhase3CPUElementwiseTopK p3Cfg cpu (max 1 topK) ep)
      explicitTiles =
        [ (defaultCPUMicroSchedule 2) {cmsTileL1 = [t, t], cmsTileTraversal = TravRowMajor}
          | t <- [8, 16, 32]
        ]
      merged = nubBy (\a b -> cmsTileL1 a == cmsTileL1 b && cmsTileTraversal a == cmsTileTraversal b) (rawTop <> explicitTiles)
      cands =
        [ BLISTuneChoice ("tile_" <> show (cmsTileL1 s) <> "_par") s True
          | s <- take (max 3 topK) merged
        ]
          <> case merged of
            (s0 : _) -> [BLISTuneChoice ("tile_" <> show (cmsTileL1 s0) <> "_ser") s0 False]
            [] -> []
   in simpleChoiceSpace [implWithId (btcId c) (describeBLISChoice c) c | c <- cands]

-- | Build a compact 'ChoiceSpace' comparing serial vs parallel execution and
-- unroll factors for Level-1/2 BLIS kernels (Dot, GEMV, GEVM, Trace).
blisParallelChoiceSpace :: ChoiceSpace (SimpleChoice BLISTuneChoice)
blisParallelChoiceSpace =
  let s1 = (defaultCPUMicroSchedule 1) {cmsUnroll = [(0, 1)]}
      s4 = (defaultCPUMicroSchedule 1) {cmsUnroll = [(0, 4)]}
      cands =
        [ BLISTuneChoice "ser_u1" s1 False,
          BLISTuneChoice "ser_u4" s4 False,
          BLISTuneChoice "par_u4" s4 True
        ]
   in simpleChoiceSpace [implWithId (btcId c) (describeBLISChoice c) c | c <- cands]

-- | Reload a saved BLIS 'ChoiceSelection' from disk against its 'ChoiceSpace'.
loadBLISSelection ::
  ChoiceSpace (SimpleChoice BLISTuneChoice) ->
  FilePath ->
  IO (ChoiceSelection (SimpleChoice BLISTuneChoice))
loadBLISSelection = loadSelection

--------------------------------------------------------------------------------
-- 3. Native C BLIS Kernel Bench Harness
--------------------------------------------------------------------------------

mkBLISCompileConfig :: CPUProfile -> BLISTuneChoice -> CompileConfig
mkBLISCompileConfig cpu choice =
  defaultCompileConfig
    { ccUseParallel = btcUseParallel choice,
      ccParallelThreshold = 1,
      ccHardwareProfile = cpu,
      ccEnableSIMD = True,
      ccEnableTiling = True,
      ccILPConfig = defaultCPUILPConfig {ilpHardwareProfile = HWProfileCPU cpu},
      ccScheduleOverride = Just (ClusterScheduleCPU (btcSchedule choice))
    }

type BLISHostM = JanusCMTCSE LinuxX86_64
type BLISHostE = JanusCTCSE LinuxX86_64

-- | Measure exact monotonic wall-clock time (in ms) of the winning compiled C
-- BLIS kernel over a runtime @nIters@ loop. Allocations happen once outside
-- the timed loop, and a live output checksum is returned to Haskell to prevent
-- GCC @-O3 -flto@ dead-code elimination.
measureWinnerWallMs ::
  CBuildConfig ->
  Int ->
  (BLISHostE Int64 -> BLISHostM (BLISHostE Double)) ->
  IO Double
measureWinnerWallMs buildCfg nIters runLoop = do
  let nRuns = max 1 (fromIntegral nIters :: Int64)
  withJanusC @LinuxX86_64
    buildCfg
    runLoop
    ( \runFn -> do
        -- Warmup
        !_ <- runFn 1
        t0 <- getMonotonicTimeNSec
        !chk <- runFn nRuns
        t1 <- getMonotonicTimeNSec
        let !_ = chk
            elapsedNs = fromIntegral (max 1 (t1 - t0)) :: Double
        pure (elapsedNs / (1.0e6 * fromIntegral nRuns))
    )

-- | Extract a live Double scalar sink from any 'TensorScalar' output element
-- so GCC cannot dead-code-eliminate serial BLIS kernels.
peekSinkDouble :: forall a. (TensorScalar a) => BLISHostE (Ptr a) -> BLISHostM (BLISHostE Double)
peekSinkDouble ptr =
  withJanusType @a @BLISHostE $
    withJanusType @Double @BLISHostE $ do
      let rawD = fromVoidPtr (toVoidPtr ptr) :: BLISHostE (Ptr Double)
          rawF = fromVoidPtr (toVoidPtr ptr) :: BLISHostE (Ptr Float)
      if sizeOf (undefined :: a) >= 8
        then peekElemOff rawD 0
        else do
          v <- peekElemOff rawF 0
          pure (toFloating v)

allocAlignedArray :: forall a. (TensorScalar a) => Int -> BLISHostM (BLISHostE (Ptr a))
allocAlignedArray n =
  withJanusType @a @BLISHostE $ do
    let nBytes = fromIntegral (max 1 n * sizeOf (undefined :: a)) :: BLISHostE Int64
    raw <- malloc nBytes
    pure (fromVoidPtr raw)

freeAlignedArray :: forall a. (TensorScalar a) => BLISHostE (Ptr a) -> BLISHostM ()
freeAlignedArray p =
  withJanusType @a @BLISHostE $ free (toVoidPtr p)

-- | Generic 2-input native-C BLIS kernel tuner + selection saver + Roofline scorer.
tuneBinaryBLISKernel ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a) =>
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  String ->
  String ->
  Double -> -- Logical FLOPs per call
  Double -> -- Minimum DRAM bytes (reads + writes) per call
  Int -> -- Input A element count
  Int -> -- Input B element count
  Int -> -- Output C element count
  (Int64 -> BLISHostE a) -> -- Deterministic initializer
  (Tab i (Expr a) -> Tab j (Expr a) -> Tab k (Expr a)) ->
  ChoiceSpace (SimpleChoice BLISTuneChoice) ->
  IO (BLISKernelResult, ChoiceSelection (SimpleChoice BLISTuneChoice), SelectionSpec)
tuneBinaryBLISKernel buildCfg benchCfg cpu outDir kName kFamily flops bytes nA nB nC initFn tensorFn space = do
  let kDir = outDir </> kName
      selPath = outDir </> (kName <.> "sel")
  createDirectoryIfMissing True kDir
  let aTab = inputTab @i @a "A"
      bTab = inputTab @j @a "B"
      outTab = tensorFn aTab bTab
      setup :: BenchT (SimpleChoice BLISTuneChoice) BLISHostM BLISHostE (BLISHostE (Ptr a), BLISHostE (Ptr a), BLISHostE (Ptr a))
      setup = liftBenchM $ withJanusType @a @BLISHostE $ do
        bufA <- allocAlignedArray @a nA
        bufB <- allocAlignedArray @a nB
        bufC <- allocAlignedArray @a nC
        rangeM 0 (fromIntegral nA) $ \idx -> pokeElemOff bufA (initFn 1) idx
        rangeM 0 (fromIntegral nB) $ \idx -> pokeElemOff bufB (initFn 2) idx
        pure (bufA, bufB, bufC)
      teardown (bufA, bufB, bufC) = liftBenchM $ do
        freeAlignedArray bufA
        freeAlignedArray bufB
        freeAlignedArray bufC
      body (bufA, bufB, bufC) = do
        chosen <- choose simpleImpl
        let cfg = mkBLISCompileConfig cpu chosen
            inMap =
              bindInputView "A" (mkTensorView (six @i) bufA)
                . bindInputView "B" (mkTensorView (six @j) bufB)
                $ emptyInputs
            outV = mkTensorView (six @k) bufC
        liftBenchM $ do
          lowerTensorCPUSIMD cfg emptyDimEnv inMap outTab outV
          peekSinkDouble bufC
  (winner, spec) <- benchmarkAndSelectCWithSetup @LinuxX86_64 buildCfg benchCfg kDir space setup teardown body
  saveSelection selPath winner
  let SimpleChoice (Identity winChoice) = selChoices winner
      winCfg = mkBLISCompileConfig cpu winChoice
      wallIters
        | flops >= 5.0e10 = 1
        | flops >= 5.0e9 = 3
        | flops >= 5.0e8 = 6
        | flops >= 1.0e7 = 20
        | flops >= 1.0e6 = 100
        | otherwise = 500
  medMs <- measureWinnerWallMs buildCfg wallIters $ \nRunsE -> withJanusType @a @BLISHostE $ do
    bufA <- allocAlignedArray @a nA
    bufB <- allocAlignedArray @a nB
    bufC <- allocAlignedArray @a nC
    rangeM 0 (fromIntegral nA) $ \idx -> pokeElemOff bufA (initFn 1) idx
    rangeM 0 (fromIntegral nB) $ \idx -> pokeElemOff bufB (initFn 2) idx
    let inMap =
          bindInputView "A" (mkTensorView (six @i) bufA)
            . bindInputView "B" (mkTensorView (six @j) bufB)
            $ emptyInputs
        outV = mkTensorView (six @k) bufC
    accRef <- newRef (0.0 :: BLISHostE Double)
    rangeM 0 nRunsE $ \iter -> do
      -- Touch bufA[iter % min(4, nA)] per iteration so GCC cannot hoist the loop-invariant kernel
      v0 <- peekElemOff bufA 0
      pokeElemOff bufA v0 (iter `remainder` fromIntegral (min 4 nA))
      lowerTensorCPUSIMD winCfg emptyDimEnv inMap outTab outV
      s <- peekSinkDouble bufC
      cur <- readRef accRef
      writeRef accRef (cur + s)
    chk <- readRef accRef
    freeAlignedArray bufA
    freeAlignedArray bufB
    freeAlignedArray bufC
    pure chk
  let sec = max 1.0e-9 (medMs / 1.0e3)
      gflops = (flops / sec) / 1.0e9
      gbs = (bytes / sec) / 1.0e9
      ai = if bytes > 0 then flops / bytes else 0.0
      peakF = if sizeOf (undefined :: a) <= 4 then cpuPeakFlopsFloat cpu else cpuPeakFlopsDouble cpu
      roofPeakGFlops = min (peakF / 1.0e9) ((cpuDramBandwidth cpu / 1.0e9) * max 0.01 ai)
      roofPct = if roofPeakGFlops > 0 then min 100.0 (100.0 * gflops / roofPeakGFlops) else 0.0
      res =
        BLISKernelResult
          { bkrName = kName,
            bkrFamily = kFamily,
            bkrWinnerId = btcId winChoice,
            bkrSelectionPath = selPath,
            bkrMedianMs = medMs,
            bkrGFlops = gflops,
            bkrGBs = gbs,
            bkrFlopsPerByte = ai,
            bkrRooflinePct = roofPct
          }
  pure (res, winner, spec)

-- | Generic 1-input native-C BLIS kernel tuner (Trace, Tiled Transpose).
tuneUnaryBLISKernel ::
  forall i k a.
  (IxSet i, IxSet k, TensorScalar a) =>
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  String ->
  String ->
  Double ->
  Double ->
  Int ->
  Int ->
  (Int64 -> BLISHostE a) ->
  (Tab i (Expr a) -> Tab k (Expr a)) ->
  ChoiceSpace (SimpleChoice BLISTuneChoice) ->
  IO (BLISKernelResult, ChoiceSelection (SimpleChoice BLISTuneChoice), SelectionSpec)
tuneUnaryBLISKernel buildCfg benchCfg cpu outDir kName kFamily flops bytes nA nC initFn tensorFn space = do
  let kDir = outDir </> kName
      selPath = outDir </> (kName <.> "sel")
  createDirectoryIfMissing True kDir
  let aTab = inputTab @i @a "A"
      outTab = tensorFn aTab
      setup = liftBenchM $ withJanusType @a @BLISHostE $ do
        bufA <- allocAlignedArray @a nA
        bufC <- allocAlignedArray @a nC
        rangeM 0 (fromIntegral nA) $ \idx -> pokeElemOff bufA (initFn 1) idx
        pure (bufA, bufC)
      teardown (bufA, bufC) = liftBenchM $ do
        freeAlignedArray bufA
        freeAlignedArray bufC
      body (bufA, bufC) = do
        chosen <- choose simpleImpl
        let cfg = mkBLISCompileConfig cpu chosen
            inMap = bindInputView "A" (mkTensorView (six @i) bufA) emptyInputs
            outV = mkTensorView (six @k) bufC
        liftBenchM $ do
          lowerTensorCPUSIMD cfg emptyDimEnv inMap outTab outV
          peekSinkDouble bufC
  (winner, spec) <- benchmarkAndSelectCWithSetup @LinuxX86_64 buildCfg benchCfg kDir space setup teardown body
  saveSelection selPath winner
  let SimpleChoice (Identity winChoice) = selChoices winner
      winCfg = mkBLISCompileConfig cpu winChoice
      wallIters
        | bytes >= 1.0e8 = 5
        | bytes >= 1.0e7 = 15
        | bytes >= 2.0e6 = 50
        | otherwise = 300
  medMs <- measureWinnerWallMs buildCfg wallIters $ \nRunsE -> withJanusType @a @BLISHostE $ do
    bufA <- allocAlignedArray @a nA
    bufC <- allocAlignedArray @a nC
    rangeM 0 (fromIntegral nA) $ \idx -> pokeElemOff bufA (initFn 1) idx
    let inMap = bindInputView "A" (mkTensorView (six @i) bufA) emptyInputs
        outV = mkTensorView (six @k) bufC
    accRef <- newRef (0.0 :: BLISHostE Double)
    rangeM 0 nRunsE $ \iter -> do
      v0 <- peekElemOff bufA 0
      pokeElemOff bufA v0 (iter `remainder` fromIntegral (min 4 nA))
      lowerTensorCPUSIMD winCfg emptyDimEnv inMap outTab outV
      s <- peekSinkDouble bufC
      cur <- readRef accRef
      writeRef accRef (cur + s)
    chk <- readRef accRef
    freeAlignedArray bufA
    freeAlignedArray bufC
    pure chk
  let sec = max 1.0e-9 (medMs / 1.0e3)
      gflops = (flops / sec) / 1.0e9
      gbs = (bytes / sec) / 1.0e9
      ai = if bytes > 0 then flops / bytes else 0.0
      roofPct = min 100.0 (100.0 * gbs / max 1.0 (cpuDramBandwidth cpu / 1.0e9))
      res =
        BLISKernelResult
          { bkrName = kName,
            bkrFamily = kFamily,
            bkrWinnerId = btcId winChoice,
            bkrSelectionPath = selPath,
            bkrMedianMs = medMs,
            bkrGFlops = gflops,
            bkrGBs = gbs,
            bkrFlopsPerByte = ai,
            bkrRooflinePct = roofPct
          }
  pure (res, winner, spec)

--------------------------------------------------------------------------------
-- 4. All-6-Families BLIS Tuning Suite & Quick Test Entry Point
--------------------------------------------------------------------------------

-- | Fast single-kernel BLIS Float GEMM (64x64) tune + save entry point
-- suitable for automated round-trip tests in @janus-test@.
tuneBLISGemmFloatQuick ::
  CBuildConfig ->
  CPUProfile ->
  FilePath ->
  IO (BLISKernelResult, ChoiceSpace (SimpleChoice BLISTuneChoice))
tuneBLISGemmFloatQuick buildCfg cpu outDir = do
  let cd = ContractionDims 1 64 64 64 4 "f32" True False False
      space = blisContractionChoiceSpace cpu 3 cd
      quickBench =
        defaultBLISBenchConfig
          { benchWarmupIters = 1,
            benchSamples = 5,
            benchBootstrapDraws = 50,
            benchMinBatchTicks = 50000
          }
  (res, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 64) (IxFin 64))
      @(IxProd (IxFin 64) (IxFin 64))
      @(IxProd (IxFin 64) (IxFin 64))
      @Float
      buildCfg
      quickBench
      cpu
      outDir
      "blis_gemm_f32_64"
      "runBLISSIMD"
      (2.0 * 64 * 64 * 64)
      (3.0 * 64 * 64 * 4)
      (64 * 64)
      (64 * 64)
      (64 * 64)
      (\k -> fromIntegral k * 0.25)
      matmul
      space
  pure (res, space)

-- | Tune ALL CPU BLIS kernel families (both small baseline and large/xlarge
-- suites up through 2048x2048 and 4096x4096) via "Janus.Bench", save every
-- winning 'ChoiceSelection' to @<outDir>/<kernel>.sel@, and write
-- @<outDir>/blis_summary.csv@.
tuneAllBLISKernels ::
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  IO [BLISKernelResult]
tuneAllBLISKernels buildCfg benchCfg cpu outDir =
  tuneBLISKernelsForSuite BLISSuiteAll buildCfg benchCfg cpu outDir

-- | Tune the requested 'BLISBenchSuite' (@small@, @large@, or @all@).
tuneBLISKernelsForSuite ::
  BLISBenchSuite ->
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  IO [BLISKernelResult]
tuneBLISKernelsForSuite suite buildCfg benchCfg cpu outDir = do
  createDirectoryIfMissing True outDir
  smallResults <-
    if suite == BLISSuiteSmall || suite == BLISSuiteAll
      then tuneSmallBLISKernels buildCfg benchCfg cpu outDir
      else pure []
  largeResults <-
    if suite == BLISSuiteLarge || suite == BLISSuiteAll
      then tuneLargeBLISKernels buildCfg benchCfg cpu outDir
      else pure []
  let results = smallResults <> largeResults
  writeFile (outDir </> "blis_summary.csv") (formatBLISSummaryCSV results)
  pure results

tuneSmallBLISKernels ::
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  IO [BLISKernelResult]
tuneSmallBLISKernels buildCfg benchCfg cpu outDir = do

  -- Family 1a: runBLISSIMD Float GEMM (256x256x256)
  (rGemmF32, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 256) (IxFin 256))
      @(IxProd (IxFin 256) (IxFin 256))
      @(IxProd (IxFin 256) (IxFin 256))
      @Float
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_gemm_f32_256"
      "runBLISSIMD"
      (2.0 * 256 * 256 * 256)
      (3.0 * 256 * 256 * 4)
      (256 * 256)
      (256 * 256)
      (256 * 256)
      (\k -> fromIntegral k * 0.125)
      matmul
      (blisContractionChoiceSpace cpu 4 (ContractionDims 1 256 256 256 4 "f32" True False False))

  -- Family 1b: runBLISSIMD Double GEMM (192x192x192)
  (rGemmF64, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 192) (IxFin 192))
      @(IxProd (IxFin 192) (IxFin 192))
      @(IxProd (IxFin 192) (IxFin 192))
      @Double
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_gemm_f64_192"
      "runBLISSIMD"
      (2.0 * 192 * 192 * 192)
      (3.0 * 192 * 192 * 8)
      (192 * 192)
      (192 * 192)
      (192 * 192)
      (\k -> fromIntegral k * 0.125)
      matmul
      (blisContractionChoiceSpace cpu 4 (ContractionDims 1 192 192 192 8 "f64" True False False))

  -- Family 1c: runBLISSIMD Batched Float GEMM (4 x 64x64x64)
  let batchedGemm ::
        Tab (IxProd (IxFin 4) (IxProd (IxFin 64) (IxFin 64))) (Expr Float) ->
        Tab (IxProd (IxFin 4) (IxProd (IxFin 64) (IxFin 64))) (Expr Float) ->
        Tab (IxProd (IxFin 4) (IxProd (IxFin 64) (IxFin 64))) (Expr Float)
      batchedGemm a b =
        forIx $ \(IxPair batch (IxPair i j)) ->
          sumIx @(IxFin 64) (\k -> (a ! IxPair batch (IxPair i k)) * (b ! IxPair batch (IxPair k j)))
  (rBatchF32, _, _) <-
    tuneBinaryBLISKernel
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_batched_gemm_f32_4x64"
      "runBLISSIMD"
      (4.0 * 2.0 * 64 * 64 * 64)
      (4.0 * 3.0 * 64 * 64 * 4)
      (4 * 64 * 64)
      (4 * 64 * 64)
      (4 * 64 * 64)
      (\k -> fromIntegral k * 0.25)
      batchedGemm
      (blisContractionChoiceSpace cpu 4 (ContractionDims 4 64 64 64 4 "f32" True False False))

  -- Family 2a: runBLISDotReal (Float, N = 16384)
  let dotTab :: Tab (IxFin 16384) (Expr Float) -> Tab (IxFin 16384) (Expr Float) -> Tab (IxFin 1) (Expr Float)
      dotTab x y = forIx (\_ -> dot x y)
  (rDotF32, _, _) <-
    tuneBinaryBLISKernel
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_dot_f32_16k"
      "runBLISDotReal"
      (2.0 * 16384)
      (2.0 * 16384 * 4)
      16384
      16384
      1
      (\k -> fromIntegral k * 0.01)
      dotTab
      blisParallelChoiceSpace

  -- Family 2b: runBLISGemvReal (Double, 256x256)
  (rGemvF64, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 256) (IxFin 256))
      @(IxFin 256)
      @(IxFin 256)
      @Double
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_gemv_f64_256"
      "runBLISGemvReal"
      (2.0 * 256 * 256)
      ((256 * 256 + 2 * 256) * 8)
      (256 * 256)
      256
      256
      (\k -> fromIntegral k * 0.1)
      matvec
      blisParallelChoiceSpace

  -- Family 2c: runBLISGevmReal (Double, 256x256)
  (rGevmF64, _, _) <-
    tuneBinaryBLISKernel
      @(IxFin 256)
      @(IxProd (IxFin 256) (IxFin 256))
      @(IxFin 256)
      @Double
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_gevm_f64_256"
      "runBLISGevmReal"
      (2.0 * 256 * 256)
      ((256 * 256 + 2 * 256) * 8)
      256
      (256 * 256)
      256
      (\k -> fromIntegral k * 0.1)
      vecmat
      blisParallelChoiceSpace

  -- Family 3a: runBLISComplexContract (Complex Double, 64x64x64)
  (rCpxGemm, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 64) (IxFin 64))
      @(IxProd (IxFin 64) (IxFin 64))
      @(IxProd (IxFin 64) (IxFin 64))
      @(Complex Double)
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_complex_gemm_c64_64"
      "runBLISComplexContract"
      (8.0 * 64 * 64 * 64)
      (3.0 * 64 * 64 * 16)
      (64 * 64)
      (64 * 64)
      (64 * 64)
      (\k -> fromIntegral k * inject (0.1 :+ 0.05))
      matmul
      (blisContractionChoiceSpace cpu 3 (ContractionDims 1 64 64 64 16 "cf64" True False False))

  -- Family 3b: runBLISDotComplex (Complex Double, 4096)
  let cDotTab :: Tab (IxFin 4096) (Expr (Complex Double)) -> Tab (IxFin 4096) (Expr (Complex Double)) -> Tab (IxFin 1) (Expr (Complex Double))
      cDotTab x y = forIx (\_ -> dot x y)
  (rCpxDot, _, _) <-
    tuneBinaryBLISKernel
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_complex_dot_c64_4k"
      "runBLISDotComplex"
      (8.0 * 4096)
      (2.0 * 4096 * 16)
      4096
      4096
      1
      (\k -> fromIntegral k * inject (0.05 :+ 0.02))
      cDotTab
      blisParallelChoiceSpace

  -- Family 3c: runBLISGemvComplex (Complex Double, 128x128)
  (rCpxGemv, _, _) <-
    tuneBinaryBLISKernel
      @(IxProd (IxFin 128) (IxFin 128))
      @(IxFin 128)
      @(IxFin 128)
      @(Complex Double)
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_complex_gemv_c64_128"
      "runBLISGemvComplex"
      (8.0 * 128 * 128)
      ((128 * 128 + 2 * 128) * 16)
      (128 * 128)
      128
      128
      (\k -> fromIntegral k * inject (0.05 :+ 0.02))
      matvec
      blisParallelChoiceSpace

  -- Family 4: lowerBLISTraceSIMD (Double, 256x256)
  let trTab :: Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Double) -> Tab (IxFin 1) (Expr Double)
      trTab a = forIx (\_ -> trace a)
  (rTrace, _, _) <-
    tuneUnaryBLISKernel
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_trace_f64_256"
      "lowerBLISTraceSIMD"
      256.0
      (256.0 * 8.0)
      (256 * 256)
      1
      (\k -> fromIntegral k * 0.25)
      trTab
      blisParallelChoiceSpace

  -- Family 5: lowerBLISContractGenericWithIO (TropicalMaxSR Double, 64x64x64)
  let tropGemm ::
        Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Double) ->
        Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Double) ->
        Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Double)
      tropGemm a b =
        contractWith @TropicalMaxSR $ \i j ->
          sumOver $ \k -> ind a i k .* ind b k j
  (rTrop, _, _) <-
    tuneBinaryBLISKernel
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_semiring_tropical_64"
      "lowerBLISContractGenericWithIO"
      (2.0 * 64 * 64 * 64)
      (3.0 * 64 * 64 * 8)
      (64 * 64)
      (64 * 64)
      (64 * 64)
      (\k -> fromIntegral k * 0.25)
      tropGemm
      (blisContractionChoiceSpace cpu 3 (ContractionDims 1 64 64 64 8 "f64" False False False))

  -- Family 6: lowerTiledTransposeCPUWithIO (Double, 256x256)
  let transpEp = ElementwiseProfile [256, 256] 8 "f64" 1.0 1 1 True False False
  (rTransp, _, _) <-
    tuneUnaryBLISKernel
      @(IxProd (IxFin 256) (IxFin 256))
      @(IxProd (IxFin 256) (IxFin 256))
      @Double
      buildCfg
      benchCfg
      cpu
      outDir
      "blis_transpose_f64_256"
      "lowerTiledTransposeCPUWithIO"
      0.0
      (2.0 * 256 * 256 * 8)
      (256 * 256)
      (256 * 256)
      (\k -> fromIntegral k * 0.25)
      transposeTab
      (blisElementwiseChoiceSpace cpu 4 transpEp)

  pure
    [ rGemmF32,
      rGemmF64,
      rBatchF32,
      rDotF32,
      rGemvF64,
      rGevmF64,
      rCpxGemm,
      rCpxDot,
      rCpxGemv,
      rTrace,
      rTrop,
      rTransp
    ]

-- | Large and XLarge BLIS kernel suite up through 2048x2048 and 4096x4096
-- square matrices (GEMM f32/f64, rectangular GEMM, batched GEMM, Dot 1M,
-- GEMV/GEVM 1024..4096, Complex GEMM 256/512, Tropical 256, Transpose 1024..4096).
tuneLargeBLISKernels ::
  CBuildConfig ->
  BenchConfig ->
  CPUProfile ->
  FilePath ->
  IO [BLISKernelResult]
tuneLargeBLISKernels buildCfg benchCfg cpu outDir = do
  let largeCfg =
        benchCfg
          { benchWarmupIters = 1,
            benchSamples = 5,
            benchBootstrapDraws = 50,
            benchMinBatchTicks = 100000
          }
      xlargeCfg =
        benchCfg
          { benchWarmupIters = 1,
            benchSamples = 3,
            benchBootstrapDraws = 40,
            benchMinBatchTicks = 100000
          }
      parOnlyChoiceSpace =
        let s4 = (defaultCPUMicroSchedule 1) {cmsUnroll = [(0, 4)]}
            cands =
              [ BLISTuneChoice "par_u4" s4 True,
                BLISTuneChoice "par_u1" ((defaultCPUMicroSchedule 1) {cmsUnroll = [(0, 1)]}) True
              ]
         in simpleChoiceSpace [implWithId (btcId c) (describeBLISChoice c) c | c <- cands]

  -- Large Square Float GEMMs: 512, 1024, 2048, 4096
  (rGemmF32_512, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @Float
      buildCfg largeCfg cpu outDir "blis_gemm_f32_512" "runBLISSIMD"
      (2.0 * 512 * 512 * 512) (3.0 * 512 * 512 * 4) (512 * 512) (512 * 512) (512 * 512)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 1 512 512 512 4 "f32" True False False))

  (rGemmF32_1024, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 1024) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @Float
      buildCfg largeCfg cpu outDir "blis_gemm_f32_1024" "runBLISSIMD"
      (2.0 * 1024 * 1024 * 1024) (3.0 * 1024 * 1024 * 4) (1024 * 1024) (1024 * 1024) (1024 * 1024)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 1 1024 1024 1024 4 "f32" True False False))

  (rGemmF32_2048, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 2048) (IxFin 2048)) @(IxProd (IxFin 2048) (IxFin 2048)) @(IxProd (IxFin 2048) (IxFin 2048)) @Float
      buildCfg xlargeCfg cpu outDir "blis_gemm_f32_2048" "runBLISSIMD"
      (2.0 * 2048 * 2048 * 2048) (3.0 * 2048 * 2048 * 4) (2048 * 2048) (2048 * 2048) (2048 * 2048)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 2048 2048 2048 4 "f32" True False False))

  (rGemmF32_4096, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 4096) (IxFin 4096)) @(IxProd (IxFin 4096) (IxFin 4096)) @(IxProd (IxFin 4096) (IxFin 4096)) @Float
      buildCfg xlargeCfg cpu outDir "blis_gemm_f32_4096" "runBLISSIMD"
      (2.0 * 4096 * 4096 * 4096) (3.0 * 4096 * 4096 * 4) (4096 * 4096) (4096 * 4096) (4096 * 4096)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 4096 4096 4096 4 "f32" True False False))

  -- Large Square Double GEMMs: 512, 1024, 2048, 4096
  (rGemmF64_512, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @Double
      buildCfg largeCfg cpu outDir "blis_gemm_f64_512" "runBLISSIMD"
      (2.0 * 512 * 512 * 512) (3.0 * 512 * 512 * 8) (512 * 512) (512 * 512) (512 * 512)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 1 512 512 512 8 "f64" True False False))

  (rGemmF64_1024, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 1024) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @Double
      buildCfg largeCfg cpu outDir "blis_gemm_f64_1024" "runBLISSIMD"
      (2.0 * 1024 * 1024 * 1024) (3.0 * 1024 * 1024 * 8) (1024 * 1024) (1024 * 1024) (1024 * 1024)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 1 1024 1024 1024 8 "f64" True False False))

  (rGemmF64_2048, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 2048) (IxFin 2048)) @(IxProd (IxFin 2048) (IxFin 2048)) @(IxProd (IxFin 2048) (IxFin 2048)) @Double
      buildCfg xlargeCfg cpu outDir "blis_gemm_f64_2048" "runBLISSIMD"
      (2.0 * 2048 * 2048 * 2048) (3.0 * 2048 * 2048 * 8) (2048 * 2048) (2048 * 2048) (2048 * 2048)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 2048 2048 2048 8 "f64" True False False))

  (rGemmF64_4096, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 4096) (IxFin 4096)) @(IxProd (IxFin 4096) (IxFin 4096)) @(IxProd (IxFin 4096) (IxFin 4096)) @Double
      buildCfg xlargeCfg cpu outDir "blis_gemm_f64_4096" "runBLISSIMD"
      (2.0 * 4096 * 4096 * 4096) (3.0 * 4096 * 4096 * 8) (4096 * 4096) (4096 * 4096) (4096 * 4096)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 4096 4096 4096 8 "f64" True False False))

  -- Rectangular GEMM (1024x256 * 256x1024 Float)
  (rGemmRectF32, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 1024) (IxFin 256)) @(IxProd (IxFin 256) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @Float
      buildCfg largeCfg cpu outDir "blis_gemm_f32_1024x256x1024" "runBLISSIMD"
      (2.0 * 1024 * 1024 * 256) ((1024 * 256 + 256 * 1024 + 1024 * 1024) * 4) (1024 * 256) (256 * 1024) (1024 * 1024)
      (\k -> fromIntegral k * 0.125) matmul
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 1 1024 1024 256 4 "f32" True False False))

  -- Large Batched GEMM (16 x 128x128x128 Float)
  let batched16x128 ::
        Tab (IxProd (IxFin 16) (IxProd (IxFin 128) (IxFin 128))) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxProd (IxFin 128) (IxFin 128))) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxProd (IxFin 128) (IxFin 128))) (Expr Float)
      batched16x128 a b =
        forIx $ \(IxPair batch (IxPair i j)) ->
          sumIx @(IxFin 128) (\k -> (a ! IxPair batch (IxPair i k)) * (b ! IxPair batch (IxPair k j)))
  (rBatch16x128, _, _) <-
    tuneBinaryBLISKernel buildCfg largeCfg cpu outDir "blis_batched_gemm_f32_16x128" "runBLISSIMD"
      (16.0 * 2.0 * 128 * 128 * 128) (16.0 * 3.0 * 128 * 128 * 4)
      (16 * 128 * 128) (16 * 128 * 128) (16 * 128 * 128)
      (\k -> fromIntegral k * 0.25) batched16x128
      (blisLargeContractionChoiceSpace cpu 3 (ContractionDims 16 128 128 128 4 "f32" True False False))

  -- Large Dot (1M Float), GEMV/GEVM (1024, 2048, 4096 Double)
  let dot1M :: Tab (IxFin 1048576) (Expr Float) -> Tab (IxFin 1048576) (Expr Float) -> Tab (IxFin 1) (Expr Float)
      dot1M x y = forIx (\_ -> dot x y)
  (rDot1M, _, _) <-
    tuneBinaryBLISKernel buildCfg largeCfg cpu outDir "blis_dot_f32_1m" "runBLISDotReal"
      (2.0 * 1048576) (2.0 * 1048576 * 4) 1048576 1048576 1
      (\k -> fromIntegral k * 0.01) dot1M parOnlyChoiceSpace

  (rGemv1024, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 1024) (IxFin 1024)) @(IxFin 1024) @(IxFin 1024) @Double
      buildCfg largeCfg cpu outDir "blis_gemv_f64_1024" "runBLISGemvReal"
      (2.0 * 1024 * 1024) ((1024 * 1024 + 2 * 1024) * 8) (1024 * 1024) 1024 1024
      (\k -> fromIntegral k * 0.1) matvec parOnlyChoiceSpace

  (rGemv2048, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 2048) (IxFin 2048)) @(IxFin 2048) @(IxFin 2048) @Double
      buildCfg largeCfg cpu outDir "blis_gemv_f64_2048" "runBLISGemvReal"
      (2.0 * 2048 * 2048) ((2048 * 2048 + 2 * 2048) * 8) (2048 * 2048) 2048 2048
      (\k -> fromIntegral k * 0.1) matvec parOnlyChoiceSpace

  (rGemv4096, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 4096) (IxFin 4096)) @(IxFin 4096) @(IxFin 4096) @Double
      buildCfg xlargeCfg cpu outDir "blis_gemv_f64_4096" "runBLISGemvReal"
      (2.0 * 4096 * 4096) ((4096 * 4096 + 2 * 4096) * 8) (4096 * 4096) 4096 4096
      (\k -> fromIntegral k * 0.1) matvec parOnlyChoiceSpace

  (rGevm1024, _, _) <-
    tuneBinaryBLISKernel @(IxFin 1024) @(IxProd (IxFin 1024) (IxFin 1024)) @(IxFin 1024) @Double
      buildCfg largeCfg cpu outDir "blis_gevm_f64_1024" "runBLISGevmReal"
      (2.0 * 1024 * 1024) ((1024 * 1024 + 2 * 1024) * 8) 1024 (1024 * 1024) 1024
      (\k -> fromIntegral k * 0.1) vecmat parOnlyChoiceSpace

  -- Complex GEMM 256, 512 (Complex Double)
  (rCpxGemm256, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 256) (IxFin 256)) @(IxProd (IxFin 256) (IxFin 256)) @(IxProd (IxFin 256) (IxFin 256)) @(Complex Double)
      buildCfg largeCfg cpu outDir "blis_complex_gemm_c64_256" "runBLISComplexContract"
      (8.0 * 256 * 256 * 256) (3.0 * 256 * 256 * 16) (256 * 256) (256 * 256) (256 * 256)
      (\k -> fromIntegral k * inject (0.1 :+ 0.05)) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 256 256 256 16 "cf64" True False False))

  (rCpxGemm512, _, _) <-
    tuneBinaryBLISKernel @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @(IxProd (IxFin 512) (IxFin 512)) @(Complex Double)
      buildCfg xlargeCfg cpu outDir "blis_complex_gemm_c64_512" "runBLISComplexContract"
      (8.0 * 512 * 512 * 512) (3.0 * 512 * 512 * 16) (512 * 512) (512 * 512) (512 * 512)
      (\k -> fromIntegral k * inject (0.1 :+ 0.05)) matmul
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 512 512 512 16 "cf64" True False False))

  -- Tropical GEMM 256 (TropicalMaxSR Double)
  let tropGemm256 ::
        Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Double) ->
        Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Double) ->
        Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Double)
      tropGemm256 a b =
        contractWith @TropicalMaxSR $ \i j ->
          sumOver $ \k -> ind a i k .* ind b k j
  (rTrop256, _, _) <-
    tuneBinaryBLISKernel buildCfg largeCfg cpu outDir "blis_semiring_tropical_256" "lowerBLISContractGenericWithIO"
      (2.0 * 256 * 256 * 256) (3.0 * 256 * 256 * 8) (256 * 256) (256 * 256) (256 * 256)
      (\k -> fromIntegral k * 0.25) tropGemm256
      (blisLargeContractionChoiceSpace cpu 2 (ContractionDims 1 256 256 256 8 "f64" False False False))

  -- Large Tiled Transposes: 1024, 2048, 4096 (Double)
  let transpSpace d = blisElementwiseChoiceSpace cpu 3 (ElementwiseProfile [d, d] 8 "f64" 1.0 1 1 True False False)
  (rTransp1024, _, _) <-
    tuneUnaryBLISKernel @(IxProd (IxFin 1024) (IxFin 1024)) @(IxProd (IxFin 1024) (IxFin 1024)) @Double
      buildCfg largeCfg cpu outDir "blis_transpose_f64_1024" "lowerTiledTransposeCPUWithIO"
      0.0 (2.0 * 1024 * 1024 * 8) (1024 * 1024) (1024 * 1024)
      (\k -> fromIntegral k * 0.25) transposeTab (transpSpace 1024)

  (rTransp2048, _, _) <-
    tuneUnaryBLISKernel @(IxProd (IxFin 2048) (IxFin 2048)) @(IxProd (IxFin 2048) (IxFin 2048)) @Double
      buildCfg largeCfg cpu outDir "blis_transpose_f64_2048" "lowerTiledTransposeCPUWithIO"
      0.0 (2.0 * 2048 * 2048 * 8) (2048 * 2048) (2048 * 2048)
      (\k -> fromIntegral k * 0.25) transposeTab (transpSpace 2048)

  (rTransp4096, _, _) <-
    tuneUnaryBLISKernel @(IxProd (IxFin 4096) (IxFin 4096)) @(IxProd (IxFin 4096) (IxFin 4096)) @Double
      buildCfg xlargeCfg cpu outDir "blis_transpose_f64_4096" "lowerTiledTransposeCPUWithIO"
      0.0 (2.0 * 4096 * 4096 * 8) (4096 * 4096) (4096 * 4096)
      (\k -> fromIntegral k * 0.25) transposeTab (transpSpace 4096)

  pure
    [ rGemmF32_512,
      rGemmF32_1024,
      rGemmF32_2048,
      rGemmF32_4096,
      rGemmF64_512,
      rGemmF64_1024,
      rGemmF64_2048,
      rGemmF64_4096,
      rGemmRectF32,
      rBatch16x128,
      rDot1M,
      rGemv1024,
      rGemv2048,
      rGemv4096,
      rGevm1024,
      rCpxGemm256,
      rCpxGemm512,
      rTrop256,
      rTransp1024,
      rTransp2048,
      rTransp4096
    ]

formatBLISSummaryCSV :: [BLISKernelResult] -> String
formatBLISSummaryCSV rs =
  unlines $
    "kernel,family,winner_id,median_ms,gflops,gb_s,flops_per_byte,roofline_pct,selection_file"
      : [ intercalate
            ","
            [ bkrName r,
              bkrFamily r,
              bkrWinnerId r,
              printf "%.4f" (bkrMedianMs r),
              printf "%.2f" (bkrGFlops r),
              printf "%.2f" (bkrGBs r),
              printf "%.2f" (bkrFlopsPerByte r),
              printf "%.1f" (bkrRooflinePct r),
              bkrSelectionPath r
            ]
          | r <- rs
        ]

--------------------------------------------------------------------------------
-- 5. Empirical Host ILP Cost Model Calibration
--------------------------------------------------------------------------------

-- | Empirically calibrate an 'ILPCostModel' on the host CPU by measuring a
-- native C AVX-512/AVX2 BLIS Float GEMM (peak FLOP/s) and a streaming copy
-- (effective bandwidth), seeded from 'ilpCostModelFromHardware'.
-- For GPU profiles, returns the hardware-derived 'ilpCostModelFromHardware'.
calibrateILPCostModel :: CBuildConfig -> HardwareProfile -> IO ILPCostModel
calibrateILPCostModel buildCfg hw =
  case hw of
    HWProfileGPU _ -> pure (ilpCostModelFromHardware hw)
    HWProfileCPU cpu -> do
      let base = ilpCostModelFromHardware (HWProfileCPU cpu)
          cfg =
            defaultCompileConfig
              { ccUseParallel = True,
                ccParallelThreshold = 1,
                ccHardwareProfile = cpu,
                ccEnableSIMD = True,
                ccEnableTiling = True,
                ccILPConfig = defaultCPUILPConfig {ilpHardwareProfile = HWProfileCPU cpu}
              }
      -- Measure 192x192 Float GEMM for empirical peak FLOP/s
      gemmMs <- measureWinnerWallMs buildCfg 12 $ \nRunsE -> withJanusType @Float @BLISHostE $ do
        bufA <- allocAlignedArray @Float (192 * 192)
        bufB <- allocAlignedArray @Float (192 * 192)
        bufC <- allocAlignedArray @Float (192 * 192)
        rangeM 0 (192 * 192) $ \idx -> do
          pokeElemOff bufA 0.25 idx
          pokeElemOff bufB 0.5 idx
        let aT = inputTab @(IxProd (IxFin 192) (IxFin 192)) @Float "A"
            bT = inputTab @(IxProd (IxFin 192) (IxFin 192)) @Float "B"
            inMap =
              bindInputView "A" (mkTensorView (six @(IxProd (IxFin 192) (IxFin 192))) bufA)
                . bindInputView "B" (mkTensorView (six @(IxProd (IxFin 192) (IxFin 192))) bufB)
                $ emptyInputs
            outV = mkTensorView (six @(IxProd (IxFin 192) (IxFin 192))) bufC
        accRef <- newRef (0.0 :: BLISHostE Double)
        rangeM 0 nRunsE $ \_ -> do
          lowerTensorCPUSIMD cfg emptyDimEnv inMap (matmul aT bT) outV
          s <- peekSinkDouble bufC
          cur <- readRef accRef
          writeRef accRef (cur + s)
        chk <- readRef accRef
        freeAlignedArray bufA
        freeAlignedArray bufB
        freeAlignedArray bufC
        pure chk
      -- Measure 262144-element Double copy (4 MiB read+write) for empirical bandwidth
      copyMs <- measureWinnerWallMs buildCfg 25 $ \nRunsE -> withJanusType @Double @BLISHostE $ do
        bufA <- allocAlignedArray @Double 262144
        bufC <- allocAlignedArray @Double 262144
        rangeM 0 262144 $ \idx -> pokeElemOff bufA 1.25 idx
        let aT = inputTab @(IxFin 262144) @Double "A"
            inMap = bindInputView "A" (mkTensorView (six @(IxFin 262144)) bufA) emptyInputs
            outV = mkTensorView (six @(IxFin 262144)) bufC
        accRef <- newRef (0.0 :: BLISHostE Double)
        rangeM 0 nRunsE $ \_ -> do
          lowerTensorCPUSIMD cfg emptyDimEnv inMap (forIx (\i -> (aT ! i) * 1.001 + 0.5)) outV
          s <- peekSinkDouble bufC
          cur <- readRef accRef
          writeRef accRef (cur + s)
        chk <- readRef accRef
        freeAlignedArray bufA
        freeAlignedArray bufC
        pure chk
      let measFlops = (2.0 * 192 * 192 * 192) / max 1.0e-6 (gemmMs / 1.0e3)
          measBw = (2.0 * 262144 * 8.0) / max 1.0e-6 (copyMs / 1.0e3)
          -- Clamp within [0.2x, 2.0x] of analytical profile so transient noise never skews ILP
          clampedFlops = max (0.2 * icPeakFlops base) (min (2.0 * icPeakFlops base) measFlops)
          clampedBw = max (0.2 * icMemBandwidth base) (min (2.0 * icMemBandwidth base) measBw)
      pure
        base
          { icName = "Calibrated-" <> cpuName cpu,
            icPeakFlops = clampedFlops,
            icMemBandwidth = clampedBw
          }
