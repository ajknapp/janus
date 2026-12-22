{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Phase-3 Per-Cluster Loop-Nest, Multi-Level Cache\/Shared-Memory Tiling,
-- Axis Reordering, Vectorization, Unrolling, BLIS Packing, and CUDA Tensor Core
-- WMMA HiGHS MILP Optimizer.
--
-- Formulates compact Mixed-Integer Linear Programs over kind-typed 'OneHot',
-- 'BinChoice', and 'BinVar' handles with exact continuous bilinear pairings
-- ('Solver.addSOS1Bilinear' / 'Solver.addPartitionBilinear') under a shared
-- Roofline epigraph objective ('addRooflineEpigraphObjective').
module Janus.Tensor.Compile.ILP.LoopModel
  ( -- * Configuration & Problem Descriptors
    Phase3Config (..),
    defaultPhase3Config,
    ContractionDims (..),
    ElementwiseProfile (..),

    -- * Direct Solvers (Single Best & Top-K via No-Good Cuts)
    solvePhase3CPUContraction,
    solvePhase3CPUContractionTopK,
    fallbackCPUContractionSchedule,
    solvePhase3GPUContraction,
    solvePhase3GPUContractionTopK,
    fallbackGPUContractionSchedule,
    solvePhase3CPUElementwiseTopK,
    solvePhase3GPUElementwiseTopK,

    -- * Cluster-Level Entry Points
    extractAllContractionDims,
    extractElementwiseProfile,
    solvePhase3ForCluster,
    solvePhase3TopK,
    solvePhase3LinalgBlockSize,
  )
where

import Control.Monad (when)
import qualified Data.IntMap.Strict as IM
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Typeable (eqT)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    MathPrecisionPolicy (..),
    WMMAShape (..),
    cpuEffectiveBandwidth,
    cpuPeakFlopsDouble,
    cpuPeakFlopsFloat,
    gpuEffectiveBandwidth,
    gpuPeakFlopsDouble,
    hardwareTransposeBwRatio,
  )
import Janus.CBits.HiGHS (HighsSense (..))
import Janus.Tensor.Algebra (SomeSemiring (..), StandardSR)
import Janus.Tensor.Compile.Cluster
  ( FusedCluster (..),
    SomeClusterBinding (..),
  )
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    analyzeExprSummary,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( RooflineExpr (..),
    ScalarKind (..),
    dominantBindingScalarKind,
    emitRooflineMILP,
    evalSIxSafe,
    scalarKindBytes,
    scalarKindIsBool,
    scalarKindIsComplex,
    scalarKindIsFP32Class,
    scalarKindOf,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( BinChoice (..),
    BinVar,
    ContVar,
    MILPBuilder,
    MILPSolution,
    OneHot,
    SolverConfig (..),
    addBinVar,
    addContVar,
    addLinEq,
    addLinGe,
    addLinLe,
    addOneHotHinted,
    addPartitionBilinear,
    addSOS1Bilinear,
    binChoiceExpr,
    binChoiceVal,
    binChoiceVar,
    defaultSolverConfig,
    linConst,
    linSum,
    linTerm,
    linVar,
    msObjective,
    oneHotBinVars,
    oneHotExpr,
    oneHotPairs,
    pickOneHot,
    setBinHint,
    varBool,
    withSolvedMILPTopK,
    (*.),
    (.+.),
    (.-.),
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUContractionSched (..),
    CPUElementwiseSched (..),
    CPUMicroSchedule (..),
    ClusterSchedule (..),
    GPUContractionSched (..),
    GPUElementwiseSched (..),
    GPUMicroSchedule (..),
    TileTraversalOrder (..),
    cpuContractionToMicro,
    cpuElementwiseToMicro,
    defaultCPUMicroSchedule,
    defaultGPUMicroSchedule,
    gpuContractionToMicro,
    gpuElementwiseToMicro,
    validateClusterSchedule,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (ContractSpec)
import Janus.Tensor.Index (DimEnv, SIx (..))

--------------------------------------------------------------------------------
-- 1. Configuration, Typed Descriptors & Internal Choice ADTs
--------------------------------------------------------------------------------

data Phase3Config = Phase3Config
  { p3Hardware :: !HardwareProfile,
    p3Precision :: !MathPrecisionPolicy,
    p3SolverConfig :: !SolverConfig
  }
  deriving stock (Eq, Ord, Show)

defaultPhase3Config :: HardwareProfile -> Phase3Config
defaultPhase3Config hw =
  Phase3Config
    { p3Hardware = hw,
      p3Precision = PrecisionRelaxedAssoc,
      p3SolverConfig =
        defaultSolverConfig
          { scTimeLimitMs = 0,
            scMipRelGap = 1.0e-3,
            scMaxMipNodes = Just 2000,
            scMaxSimplexIters = Just 100000,
            scThreads = 1,
            scQuiet = True
          }
    }

-- | Extracted problem dimensions for a binary contraction \/ GEMM step.
data ContractionDims = ContractionDims
  { cdBatch :: !Int,
    cdM :: !Int,
    cdN :: !Int,
    cdK :: !Int,
    cdScalarKind :: !ScalarKind,
    cdIsStandardSR :: !Bool,
    cdHasPrologue :: !Bool,
    cdHasEpilogue :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Extracted access & compute profile for an elementwise \/ transpose \/
-- reduction \/ stencil cluster.
data ElementwiseProfile = ElementwiseProfile
  { epDims :: ![Int],
    epScalarKind :: !ScalarKind,
    epFlopsPerElem :: !Double,
    epNumLoads :: !Int,
    epNumStores :: !Int,
    epHasTranspose :: !Bool,
    epHasInnerReduce :: !Bool,
    epHasStencil :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | BLIS macro-tile loop ordering (replaces untyped 0/1 integer sentinel).
data BLISLoopOrder = BLISOrderJC | BLISOrderIC
  deriving stock (Eq, Ord, Show)

-- | GPU elementwise CTA geometry (replaces overloaded sentinel @[0]@ arrays).
data GPUElemGeom
  = GPUElemFlat !Int
  | GPUElemTransp !Int
  deriving stock (Eq, Ord, Show)

--------------------------------------------------------------------------------
-- 2. Shared MILP & Hardware Helpers
--------------------------------------------------------------------------------

-- | Solve a parameterized rank-2 phantom-branded MILP up to @k@ times
-- incrementally on a single HiGHS model instance using exact binary no-good
-- cuts via @Highs_addRow@.
solveTopKLoop ::
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [BinVar s])) ->
  (forall s. h s -> MILPSolution s -> b) ->
  [(Double, b)]
solveTopKLoop solverCfg maxK buildProb decode =
  let effCfg = if maxK > 1 then solverCfg {scMipRelGap = 0.0} else solverCfg
   in withSolvedMILPTopK
        HighsMinimize
        effCfg
        (max 1 maxK)
        buildProb
        (\handle sol -> (msObjective sol, decode handle sol))

-- | Emit the shared Roofline epigraph objective:
-- @min max(components) + 0.05 * sum(components)@.
addRooflineEpigraphObjective :: [ContVar s] -> MILPBuilder s ()
addRooflineEpigraphObjective comps = do
  _ <- emitRooflineMILP 1.0 (RoofMax [RoofLinear (linVar v) | v <- comps])
  _ <- emitRooflineMILP 0.05 (RoofLinear (linSum [linVar v | v <- comps]))
  pure ()

ceilDiv :: Int -> Int -> Int
ceilDiv a b = (max 1 a + max 1 b - 1) `div` max 1 b

pruneTileCands :: Int -> [Int] -> [Int]
pruneTileCands dim base =
  let d = max 1 dim
      small = filter (<= d) base
      capped = nub (small <> [d | d `notElem` small && (null small || d <= 2 * lastSafe small)])
   in if null capped then [d] else capped
  where
    lastSafe [] = 1
    lastSafe [x] = x
    lastSafe (_ : xs) = lastSafe xs

-- | Native SIMD vector lanes for a 'ScalarKind' on a CPU profile.
-- Complex types use 4M SoA microkernels over real-component SIMD vectors.
simdLanesCPU :: CPUProfile -> ScalarKind -> Int
simdLanesCPU cpu = \case
  SKFloat32 -> lanes 4
  SKFloat64 -> lanes 8
  SKInt32 -> lanes 4
  SKInt64 -> lanes 8
  SKUInt32 -> lanes 4
  SKUInt64 -> lanes 8
  SKComplex32 -> lanes 4
  SKComplex64 -> lanes 8
  _ -> 1
  where
    lanes realBytes = max 1 (cpuSimdBytes cpu `div` max 1 realBytes)

-- | Eligible WMMA tile shape for a contraction given GPU profile & precision policy.
-- Strictly disabled under 'PrecisionIEEE'.
eligibleWMMAShape :: GPUProfile -> MathPrecisionPolicy -> ContractionDims -> Maybe WMMAShape
eligibleWMMAShape gpu prec cd
  | prec == PrecisionIEEE = Nothing
  | not (cdIsStandardSR cd) = Nothing
  | cdM cd < 8 || cdN cd < 8 || cdK cd < 8 = Nothing
  | otherwise =
      let wantTag = case cdScalarKind cd of
            SKFloat16 -> Just "f16"
            SKBFloat16 -> Just "bf16"
            SKFloat32 -> if prec == PrecisionAllowTF32 then Just "tf32" else Nothing
            _ -> Nothing
       in case wantTag of
            Nothing -> Nothing
            Just tg ->
              case [s | s <- gpuWMMAShapes gpu, wmmaElemTag s == tg] of
                (s : _) -> Just s
                [] -> Nothing

--------------------------------------------------------------------------------
-- 3. Phase-3 CPU Contraction (BLIS 5-Loop) HiGHS MILP
--------------------------------------------------------------------------------

data CPUContractHandles s = CPUContractHandles
  { cchMR :: !(OneHot s Int),
    cchNR :: !(OneHot s Int),
    cchMC :: !(OneHot s Int),
    cchKC :: !(OneHot s Int),
    cchNC :: !(OneHot s Int),
    cchUnrollK :: !(OneHot s Int),
    cchPackA :: !(BinVar s),
    cchPackB :: !(BinVar s),
    cchTrav :: !(OneHot s TileTraversalOrder),
    cchLoopOrd :: !(OneHot s BLISLoopOrder),
    cchVecW :: !Int
  }

solvePhase3CPUContraction ::
  Phase3Config ->
  CPUProfile ->
  ContractionDims ->
  CPUMicroSchedule
solvePhase3CPUContraction cfg cpu cd =
  case solvePhase3CPUContractionTopK cfg cpu 1 cd of
    ((_, s) : _) -> s
    [] -> fallbackCPUContractionSchedule cpu cd

solvePhase3CPUContractionTopK ::
  Phase3Config ->
  CPUProfile ->
  Int ->
  ContractionDims ->
  [(Double, CPUMicroSchedule)]
solvePhase3CPUContractionTopK cfg cpu maxK cd =
  let exactCfg = (p3SolverConfig cfg) {scMipRelGap = 0.0}
      res = solveTopKLoop exactCfg maxK build decode
   in if null res then [(0.0, fallbackCPUContractionSchedule cpu cd)] else res
  where
    bDim = max 1 (cdBatch cd)
    mDim = max 1 (cdM cd)
    nDim = max 1 (cdN cd)
    kDim = max 1 (cdK cd)
    sk = cdScalarKind cd
    eb = scalarKindBytes sk
    isComplex = scalarKindIsComplex sk
    canSimd = (cdIsStandardSR cd || sk == SKFloat32 || sk == SKFloat64) && p3Precision cfg /= PrecisionIEEE
    vecW = if canSimd then simdLanesCPU cpu sk else 1
    nVecRegs = max 8 (cpuNumVecRegs cpu)
    fmaPipes = max 1 (cpuFmaUnitsPerCore cpu * cpuFmaLatency cpu)
    l1Cap = max 4096 (clSizeBytes (cpuL1d cpu))
    l2Cap = max 32768 (clSizeBytes (cpuL2 cpu))
    l3Cap = max 262144 (clSizeBytes (cpuL3 cpu))
    bwL1 = max 1.0e9 (clBandwidth (cpuL1d cpu) * fromIntegral (max 1 (cpuNumCores cpu)))
    bwL2 = max 1.0e9 (clBandwidth (cpuL2 cpu) * fromIntegral (max 1 (cpuNumCores cpu)))
    bwL3 = max 1.0e9 (clBandwidth (cpuL3 cpu))
    bwDram = max 1.0e9 (cpuDramBandwidth cpu)
    peakFlops =
      max 1.0e9 $
        if scalarKindIsFP32Class sk then cpuPeakFlopsFloat cpu else cpuPeakFlopsDouble cpu

    mrCands =
      let base = if isComplex then [1, 2, 3, 4, 6] else [1, 2, 4, 6, 8, 12]
          divs =
            if isComplex
              then [d | d <- [1 .. 6], mDim `mod` d == 0]
              else [d | d <- [1 .. 12], mDim `mod` d == 0]
       in pruneTileCands mDim (nub (base <> divs))
    nrCands =
      let raw =
            if isComplex
              then if vecW > 1 then [2 * vecW] else [1, 2, 4]
              else if vecW > 1 then [vecW, 2 * vecW, 3 * vecW, 4 * vecW] else [1, 2, 4, 8]
          pruned = filter (\nr -> nr <= max (if isComplex then 2 * vecW else vecW) nDim && ceilDiv nr vecW <= max 1 (nVecRegs - 3)) raw
       in if null pruned then [min nDim (max 1 (if isComplex then 2 * vecW else vecW))] else nub pruned
    mcCands = pruneTileCands mDim [8, 16, 32, 48, 64, 96, 128, 192, 256, 384]
    kcCap = if cpuSimdBytes cpu >= 64 && eb >= 8 then 192 else 256
    kcCands = pruneTileCands (min kDim kcCap) (filter (<= kcCap) [8, 16, 32, 64, 128, 192, 256])
    ncCands = pruneTileCands nDim [16, 32, 64, 128, 256, 512, 1024, 2048]
    ukCands = filter (<= max 1 kDim) [1, 2, 4]
    travCands = [TravRowMajor, TravMortonZ, TravHilbert]
    ordCands = [BLISOrderJC, BLISOrderIC]

    timeScale = 1.0e9 :: Double
    totalFlops = 2.0 * fromIntegral bDim * fromIntegral mDim * fromIntegral nDim * fromIntegral kDim
    baseCompTime = timeScale * (totalFlops / peakFlops)

    build :: MILPBuilder s (CPUContractHandles s, [BinVar s])
    build = do
      mrOH <- addOneHotHinted (max 0 (length mrCands - 2)) mrCands
      nrOH <- addOneHotHinted (min 1 (max 0 (length nrCands - 1))) nrCands
      mcOH <- addOneHotHinted (length mcCands `div` 2) mcCands
      kcOH <- addOneHotHinted (length kcCands `div` 2) kcCands
      ncOH <- addOneHotHinted (length ncCands `div` 2) ncCands
      ukOH <- addOneHotHinted (max 0 (length ukCands - 1)) ukCands
      pA <- addBinVar 0.0
      pB <- addBinVar 0.0
      setBinHint pA (mDim * kDim >= 4096)
      setBinHint pB (kDim * nDim >= 4096)
      travOH <- addOneHotHinted 0 travCands
      ordOH <- addOneHotHinted 0 ordCands

      -- Exact bilinear pairings (zero extra binaries!)
      wReg <- addSOS1Bilinear mrOH nrOH
      wMK <- addSOS1Bilinear mcOH kcOH
      wKN <- addSOS1Bilinear kcOH ncOH
      wKMR <- addSOS1Bilinear kcOH mrOH
      wKNR <- addSOS1Bilinear kcOH nrOH
      wNNc <- addSOS1Bilinear nrOH ncOH
      wMcNc <- addSOS1Bilinear mcOH ncOH

      -- Constraint 1: Exact SIMD vector register file capacity
      let regUsage (mr, nr) =
            let nVecs = ceilDiv nr vecW
                accMult = if isComplex then 2 else 1
             in fromIntegral (accMult * mr * nVecs + nVecs + 2) :: Double
      addLinLe (linSum [regUsage pair *. e | (pair, e) <- wReg]) (fromIntegral nVecRegs)

      -- Constraint 2: Exact L1d working set
      let minL1Need = fromIntegral (minimum kcCands * minimum nrCands * eb) + 0.25 * fromIntegral (minimum kcCands * minimum mrCands * eb) :: Double
          l1Budget = max minL1Need (0.85 * fromIntegral l1Cap)
      addLinLe
        ( linSum [fromIntegral (kc * nr * eb) *. e | ((kc, nr), e) <- wKNR]
            .+. linSum [(0.25 * fromIntegral (kc * mr * eb)) *. e | ((kc, mr), e) <- wKMR]
        )
        l1Budget

      -- Constraint 3: Exact L2 working set (packed A macro-panel MC * KC)
      let minL2Need = fromIntegral (minimum mcCands * minimum kcCands * eb) :: Double
          l2Budget = max minL2Need (0.75 * fromIntegral l2Cap)
      addLinLe (linSum [fromIntegral (mc * kc * eb) *. e | ((mc, kc), e) <- wMK]) l2Budget

      -- Constraint 4: Exact L3 working set (packed B macro-panel KC * NC)
      let minL3Need = fromIntegral (minimum kcCands * minimum ncCands * eb) :: Double
          l3Budget = max minL3Need (0.75 * fromIntegral l3Cap)
      addLinLe (linSum [fromIntegral (kc * nc * eb) *. e | ((kc, nc), e) <- wKN]) l3Budget

      -- Constraint 5: Nesting monotonicity MC >= MR and NC >= NR
      when (maximum mcCands >= minimum mrCands) $
        addLinGe (oneHotExpr fromIntegral mcOH .-. oneHotExpr fromIntegral mrOH) 0.0
      when (maximum ncCands >= minimum nrCands) $
        addLinGe (oneHotExpr fromIntegral ncOH .-. oneHotExpr fromIntegral nrOH) 0.0

      -- Linearized Roofline Component Times
      tComp <- addContVar 0.0 1.0e18 0.0
      let nCores = max 1 (cpuNumCores cpu)
          regEff (mr, nr) =
            let nVecs = ceilDiv nr vecW
                accRegs = fromIntegral (mr * nVecs) :: Double
                pipeEff = min 1.0 (accRegs / fromIntegral fmaPipes)
                loadRatio = accRegs / fromIntegral (mr + nVecs)
                loadPortTarget = if nVecRegs >= 32 then 1.65 else 1.45
                loadPortEff = min 1.0 (loadRatio / loadPortTarget)
                simdEff = fromIntegral (min nr vecW) / fromIntegral vecW
                edgeM = fromIntegral (ceilDiv mDim mr * mr) / fromIntegral mDim
                edgeN = fromIntegral (ceilDiv nDim nr * nr) / fromIntegral nDim
                tailTie =
                  1.0
                    + (if mDim `mod` mr /= 0 then 0.002 else 0.0)
                    + (if nDim `mod` nr /= 0 then 0.002 else 0.0)
                eff = max 0.05 (pipeEff * loadPortEff * simdEff / (edgeM * edgeN * tailTie))
             in baseCompTime / eff
          parBalancePen (mc, nc) =
            let activeTiles = bDim * ceilDiv mDim mc * ceilDiv nDim nc
                parEff = min 1.0 (fromIntegral activeTiles / fromIntegral nCores)
             in if nCores > 1 && mDim * nDim >= 64 * 64 && parEff < 1.0
                  then baseCompTime * (1.0 / max 0.25 parEff - 1.0) * 0.35
                  else 0.0
          unrollPen uk =
            baseCompTime * (if uk == 1 then 0.08 else if uk == 2 then 0.02 else 0.0)
      addLinEq
        ( linSum [regEff pair *. e | (pair, e) <- wReg]
            .+. linSum [parBalancePen pair *. e | (pair, e) <- wMcNc]
            .+. oneHotExpr unrollPen ukOH
            .-. linVar tComp
        )
        0.0

      tL1 <- addContVar 0.0 1.0e18 0.0
      let bD = fromIntegral bDim :: Double
          mD = fromIntegral mDim :: Double
          nD = fromIntegral nDim :: Double
          kD = fromIntegral kDim :: Double
          ebD = fromIntegral eb :: Double
          l1Scale = timeScale * ((bD * mD * nD * kD * ebD) / bwL1)
      addLinEq
        ( oneHotExpr (\mr -> l1Scale / fromIntegral mr) mrOH
            .+. oneHotExpr (\nr -> l1Scale / fromIntegral nr) nrOH
            .-. linVar tL1
        )
        0.0

      tL2 <- addContVar 0.0 1.0e18 0.0
      let aBytes = bD * mD * kD * ebD
          bBytes = bD * kD * nD * ebD
          cBytes = bD * mD * nD * ebD
          l2Scale = timeScale / bwL2
      addLinEq
        ( linSum [(l2Scale * aBytes * fromIntegral (ceilDiv nDim nc) * fromIntegral (ceilDiv nc nr)) *. e | ((nr, nc), e) <- wNNc]
            .+. oneHotExpr (\mc -> l2Scale * bBytes * fromIntegral (ceilDiv mDim mc)) mcOH
            .+. oneHotExpr (\kc -> l2Scale * 2.0 * cBytes * fromIntegral (ceilDiv kDim kc)) kcOH
            .-. linVar tL2
        )
        0.0

      tL3 <- addContVar 0.0 1.0e18 0.0
      let l3Scale = timeScale / bwL3
      addLinEq
        ( oneHotExpr (\nc -> l3Scale * aBytes * fromIntegral (ceilDiv nDim nc)) ncOH
            .+. oneHotExpr (\mc -> l3Scale * bBytes * fromIntegral (ceilDiv mDim mc)) mcOH
            .+. oneHotExpr (\kc -> l3Scale * 2.0 * cBytes * fromIntegral (ceilDiv kDim kc)) kcOH
            .-. linVar tL3
        )
        0.0

      tDram <- addContVar 0.0 1.0e18 0.0
      let dramScale = timeScale / bwDram
          packBenefitA =
            if cdHasPrologue cd
              then 4.0 * dramScale * aBytes
              else if nDim >= 64 && mDim * kDim * eb > l1Cap `div` 4 then 0.35 * dramScale * aBytes else 0.0
          packCostA = dramScale * 0.25 * aBytes
          packBenefitB =
            if cdHasPrologue cd
              then 4.0 * dramScale * bBytes
              else if mDim >= 64 && kDim * nDim * eb > l1Cap `div` 4 then 0.35 * dramScale * bBytes else 0.0
          packCostB = dramScale * 0.25 * bBytes
          kcSplitCost kc =
            let nK = ceilDiv kDim kc
                epiStage = if cdHasEpilogue cd && nK > 1 then 2.5 * dramScale * cBytes else 0.0
                kLoopOh = if nK > 1 then 0.06 * dramScale * (aBytes + bBytes) * fromIntegral (nK - 1) else 0.0
             in epiStage + kLoopOh
          travDelta tr =
            let large2D = mDim >= 128 && nDim >= 128
             in case tr of
                  TravRowMajor -> if large2D then 0.03 * dramScale * (aBytes + bBytes) else 0.0
                  TravMortonZ -> if large2D then 0.0 else 0.01 * dramScale * (aBytes + bBytes)
                  TravHilbert -> if large2D then 0.005 * dramScale * (aBytes + bBytes) else 0.02 * dramScale * (aBytes + bBytes)
                  TravWavefront -> 0.04 * dramScale * (aBytes + bBytes)
          ordCost o =
            if aBytes > bBytes
              then case o of BLISOrderIC -> 0.0; BLISOrderJC -> 0.03 * dramScale * aBytes
              else case o of BLISOrderJC -> 0.0; BLISOrderIC -> 0.03 * dramScale * bBytes
      addLinEq
        ( oneHotExpr (\nc -> dramScale * aBytes * fromIntegral (ceilDiv nDim nc)) ncOH
            .+. oneHotExpr (\mc -> dramScale * bBytes * fromIntegral (ceilDiv mDim mc) * 0.5) mcOH
            .+. oneHotExpr (\kc -> dramScale * (if cBytes > fromIntegral l3Cap then 2.0 * cBytes * fromIntegral (ceilDiv kDim kc) else 2.0 * cBytes) + kcSplitCost kc) kcOH
            .+. linTerm (packCostA - packBenefitA) pA
            .+. linTerm (packCostB - packBenefitB) pB
            .+. oneHotExpr travDelta travOH
            .+. oneHotExpr ordCost ordOH
            .-. linVar tDram
        )
        (negate (packBenefitA + packBenefitB))

      addRooflineEpigraphObjective [tComp, tL1, tL2, tL3, tDram]

      let binVars =
            concat
              [ oneHotBinVars mrOH,
                oneHotBinVars nrOH,
                oneHotBinVars mcOH,
                oneHotBinVars kcOH,
                oneHotBinVars ncOH,
                oneHotBinVars ukOH,
                [pA, pB],
                oneHotBinVars travOH,
                oneHotBinVars ordOH
              ]
          handles =
            CPUContractHandles
              { cchMR = mrOH,
                cchNR = nrOH,
                cchMC = mcOH,
                cchKC = kcOH,
                cchNC = ncOH,
                cchUnrollK = ukOH,
                cchPackA = pA,
                cchPackB = pB,
                cchTrav = travOH,
                cchLoopOrd = ordOH,
                cchVecW = vecW
              }
      pure (handles, binVars)

    decode :: CPUContractHandles s -> MILPSolution s -> CPUMicroSchedule
    decode h sol =
      let mr = pickOneHot sol (cchMR h)
          nr = pickOneHot sol (cchNR h)
          mc = max mr (pickOneHot sol (cchMC h))
          kc = pickOneHot sol (cchKC h)
          nc = max nr (pickOneHot sol (cchNC h))
          uk = pickOneHot sol (cchUnrollK h)
          pkA = varBool sol (cchPackA h)
          pkB = varBool sol (cchPackB h)
          trav = pickOneHot sol (cchTrav h)
          loopOrd = case pickOneHot sol (cchLoopOrd h) of
            BLISOrderJC -> [0, 2, 3, 1]
            BLISOrderIC -> [0, 1, 3, 2]
          nCores = max 1 (cpuNumCores cpu)
          parAxes = if bDim >= nCores then [0] else [0, 1]
          grain = max 1 (ceilDiv (bDim * ceilDiv mDim mc) (max 1 (2 * nCores)))
       in cpuContractionToMicro
            CPUContractionSched
              { ccsMR = mr,
                ccsNR = nr,
                ccsMC = mc,
                ccsKC = kc,
                ccsNC = nc,
                ccsVecWidth = cchVecW h,
                ccsPackA = pkA,
                ccsPackB = pkB,
                ccsUnrollK = uk,
                ccsTraversal = trav,
                ccsPrefetchDist = if kDim >= 64 then 4 else 0,
                ccsGrainSize = grain,
                ccsLoopOrder = loopOrd,
                ccsParallelAxes = parAxes
              }

-- | Hardware-safe fallback BLIS micro-schedule that respects the CPU SIMD
-- vector register file for both real and complex (4M SoA) scalar types.
fallbackCPUContractionSchedule :: CPUProfile -> ContractionDims -> CPUMicroSchedule
fallbackCPUContractionSchedule cpu cd =
  let sk = cdScalarKind cd
      vecW = simdLanesCPU cpu sk
      isComplex = scalarKindIsComplex sk
      accMult = if isComplex then 2 else 1
      nVecRegs = max 8 (cpuNumVecRegs cpu)
      maxNVecs = max 1 ((nVecRegs - 2) `div` (accMult + 1))
      nr = min (max 1 (cdN cd)) (max 1 (min 2 maxNVecs * vecW))
      nVecs = ceilDiv nr vecW
      maxMr = max 1 ((nVecRegs - nVecs - 2) `div` max 1 (accMult * nVecs))
      mr = min (max 1 (cdM cd)) (min maxMr (if nVecRegs >= 32 then 12 else 6))
      kc = min (max 1 (cdK cd)) 128
      mc = max mr (min (max 1 (cdM cd)) 96)
      nc = max nr (min (max 1 (cdN cd)) 256)
   in cpuContractionToMicro
        CPUContractionSched
          { ccsMR = mr,
            ccsNR = nr,
            ccsMC = mc,
            ccsKC = kc,
            ccsNC = nc,
            ccsVecWidth = vecW,
            ccsPackA = True,
            ccsPackB = True,
            ccsUnrollK = 4,
            ccsTraversal = TravRowMajor,
            ccsPrefetchDist = 4,
            ccsGrainSize = 1,
            ccsLoopOrder = [0, 2, 3, 1],
            ccsParallelAxes = [0, 1]
          }

--------------------------------------------------------------------------------
-- 4. Phase-3 GPU Contraction (Register-Tiled / Double-Buf / WMMA) HiGHS MILP
--------------------------------------------------------------------------------

data GPUContractHandles s = GPUContractHandles
  { gchBX :: !(OneHot s Int),
    gchBY :: !(OneHot s Int),
    gchTM :: !(OneHot s Int),
    gchTN :: !(OneHot s Int),
    gchBKDB :: !(OneHot s (Int, Bool)),
    gchSplitK :: !(OneHot s Int),
    gchUseCpAsync :: !(BinChoice s),
    gchUseWMMA :: !(BinChoice s),
    gchWMMAShape :: !(Maybe WMMAShape),
    gchTrav :: !(OneHot s TileTraversalOrder)
  }

solvePhase3GPUContraction ::
  Phase3Config ->
  GPUProfile ->
  ContractionDims ->
  GPUMicroSchedule
solvePhase3GPUContraction cfg gpu cd =
  case solvePhase3GPUContractionTopK cfg gpu 1 cd of
    ((_, s) : _) -> s
    [] -> fallbackGPUContractionSchedule gpu (p3Precision cfg) cd

solvePhase3GPUContractionTopK ::
  Phase3Config ->
  GPUProfile ->
  Int ->
  ContractionDims ->
  [(Double, GPUMicroSchedule)]
solvePhase3GPUContractionTopK cfg gpu maxK cd =
  let res = solveTopKLoop (p3SolverConfig cfg) maxK build decode
   in if null res then [(0.0, fallbackGPUContractionSchedule gpu (p3Precision cfg) cd)] else res
  where
    bDim = max 1 (cdBatch cd)
    mDim = max 1 (cdM cd)
    nDim = max 1 (cdN cd)
    kDim = max 1 (cdK cd)
    sk = cdScalarKind cd
    eb = scalarKindBytes sk
    mWmma = eligibleWMMAShape gpu (p3Precision cfg) cd
    smemLimit = max 16384 (gpuSmemPerBlockBytes gpu)
    smemPerSM = max smemLimit (gpuSmemPerSMBytes gpu)
    maxThrBlk = min 1024 (max 64 (gpuMaxThreadsPerBlock gpu))
    maxRegsThr = max 32 (gpuMaxRegsPerThread gpu)
    regsPerSM = max 32768 (gpuRegsPerSM gpu)
    numSMs = max 1 (gpuNumSMs gpu)
    bwHbm = max 1.0e9 (gpuHbmBandwidth gpu)
    bwSmem = max (4.0 * bwHbm) (fromIntegral numSMs * 128.0 * 1.5e9)
    peakFp =
      case sk of
        SKFloat64 -> max 1.0e8 (gpuPeakFlopsDouble gpu)
        SKComplex64 -> max 1.0e8 (gpuPeakFlopsDouble gpu)
        _ -> max 1.0e9 (gpuPeakFP32Flops gpu)
    peakTensor = max peakFp (gpuPeakTensorFlops gpu)

    bxCands = [8, 16, 32]
    byCands = [4, 8, 16, 32]
    tmCands = pruneTileCands mDim [1, 2, 4, 8]
    tnCands = pruneTileCands nDim [1, 2, 4, 8]
    bkRaw =
      if kDim < 8
        then [max 4 kDim]
        else pruneTileCands kDim (filter (<= kDim) [8, 16, 32])
    bkdbCands =
      [ (bk, db)
        | bk <- bkRaw,
          db <- if gpuSupportsCpAsync gpu && ceilDiv kDim bk > 4 then [False, True] else [False]
      ]
    estCtaTile = if sk == SKFloat32 && mDim >= 64 && nDim >= 64 then 128 else 64
    estGridCtas = bDim * ceilDiv mDim estCtaTile * ceilDiv nDim estCtaTile
    splitKCands =
      if cdIsStandardSR cd
        && (sk == SKFloat32 || sk == SKFloat64)
        && kDim >= 512
        && estGridCtas < max 2 (numSMs `div` 2)
        then [1, 2, 4]
        else [1]
    travCands = [TravRowMajor, TravMortonZ, TravHilbert]

    smemPad = if eb <= 2 then 8 else 1
    timeScale = 1.0e9 :: Double
    totalFlops = 2.0 * fromIntegral bDim * fromIntegral mDim * fromIntegral nDim * fromIntegral kDim

    build :: MILPBuilder s (GPUContractHandles s, [BinVar s])
    build = do
      bxOH <- addOneHotHinted 1 bxCands
      byOH <- addOneHotHinted 2 byCands
      tmOH <- addOneHotHinted (min 1 (length tmCands - 1)) tmCands
      tnOH <- addOneHotHinted (min 1 (length tnCands - 1)) tnCands
      bkdbOH <- addOneHotHinted 0 bkdbCands
      skOH <- addOneHotHinted 0 splitKCands
      travOH <- addOneHotHinted 0 travCands

      useCpAsync <-
        if gpuSupportsCpAsync gpu
          then BinFree <$> addBinVar 0.0
          else pure (BinFixed False)
      useWMMA <-
        case mWmma of
          Just _ -> do
            v <- addBinVar 0.0
            setBinHint v True
            pure (BinFree v)
          Nothing -> pure (BinFixed False)

      wThr <- addSOS1Bilinear bxOH byOH
      wM <- addSOS1Bilinear byOH tmOH
      wN <- addSOS1Bilinear bxOH tnOH
      wReg <- addSOS1Bilinear tmOH tnOH
      wMBK <- addPartitionBilinear wM (oneHotPairs bkdbOH)
      wNBK <- addPartitionBilinear wN (oneHotPairs bkdbOH)
      wMsk <- addPartitionBilinear wM (oneHotPairs skOH)
      wNsk <- addPartitionBilinear wN (oneHotPairs skOH)

      -- Constraint 1: Threads per CTA in [32, maxThrBlk]
      let thrExpr = linSum [fromIntegral (bx * by) *. e | ((bx, by), e) <- wThr]
      addLinGe thrExpr 32.0
      addLinLe thrExpr (fromIntegral maxThrBlk)

      -- Constraint 2: Exact 32-bit GPU registers per thread <= maxRegsThr
      let regsPerElem = max 1 (eb `div` 4)
          regsPerThr (tm, tn) = fromIntegral (regsPerElem * (tm * tn + tm + tn) + 16) :: Double
      addLinLe (linSum [regsPerThr pair *. e | (pair, e) <- wReg]) (fromIntegral maxRegsThr)

      -- Constraint 3: Exact total shared memory per CTA (smemA + smemB) <= smemLimit
      let smemA ((by, tm), (bk, db)) =
            let bm = by * tm
                stages = if db then 2 else 1
             in fromIntegral (stages * bm * (bk + smemPad) * eb) :: Double
          smemB ((bx, tn), (bk, db)) =
            let bn = bx * tn
                stages = if db then 2 else 1
             in fromIntegral (stages * bk * (bn + smemPad) * eb) :: Double
      smemTotal <- addContVar 0.0 (fromIntegral smemLimit) 0.0
      addLinEq
        ( linSum [smemA p *. e | (p, e) <- wMBK]
            .+. linSum [smemB p *. e | (p, e) <- wNBK]
            .-. linVar smemTotal
        )
        0.0
      smemOverHalf <- addContVar 0.0 (fromIntegral (2 * smemLimit)) 0.0
      addLinGe (linVar smemOverHalf .-. (2.0 *. linVar smemTotal)) (negate (fromIntegral smemPerSM))

      -- Constraint 4: cp.async requires double buffering
      let dbExpr = linSum [e | ((_, True), e) <- oneHotPairs bkdbOH]
      when (gpuSupportsCpAsync gpu) $
        addLinLe (binChoiceExpr useCpAsync .-. dbExpr) 0.0

      -- Constraint 5: WMMA tile minimum size AND exact warp-tile divisibility
      case mWmma of
        Nothing -> pure ()
        Just ws -> do
          let wm = max 1 (wmmaM ws)
              wn = max 1 (wmmaN ws)
              wk = max 1 (wmmaK ws)
              wmmaE = binChoiceExpr useWMMA
          addLinGe (linSum [fromIntegral (by * tm) *. e | ((by, tm), e) <- wM] .-. (fromIntegral wm *. wmmaE)) 0.0
          addLinGe (linSum [fromIntegral (bx * tn) *. e | ((bx, tn), e) <- wN] .-. (fromIntegral wn *. wmmaE)) 0.0
          addLinGe (oneHotExpr (\(bk, _) -> fromIntegral bk) bkdbOH .-. (fromIntegral wk *. wmmaE)) 0.0
          let badM = [e | ((by, tm), e) <- wM, (by * tm) `mod` wm /= 0]
              badN = [e | ((bx, tn), e) <- wN, (bx * tn) `mod` wn /= 0]
              badK = [e | ((bk, _), e) <- oneHotPairs bkdbOH, bk `mod` wk /= 0]
          when (not (null badM)) $ addLinLe (wmmaE .+. linSum badM) 1.0
          when (not (null badN)) $ addLinLe (wmmaE .+. linSum badN) 1.0
          when (not (null badK)) $ addLinLe (wmmaE .+. linSum badK) 1.0

      -- Roofline Component 1: Compute time
      let baseStdComp = timeScale * (totalFlops / peakFp)
          wmmaSaving =
            case mWmma of
              Nothing -> 0.0
              Just _ -> timeScale * (totalFlops / peakFp - totalFlops / peakTensor)
          regOccPen (tm, tn) =
            let r = regsPerElem * (tm * tn + tm + tn) + 16
                occFactor = min 1.0 (fromIntegral regsPerSM / fromIntegral (max 1 (r * 256 * 2)))
             in baseStdComp * (1.0 / max 0.25 occFactor - 1.0) * 0.25
          thrPen (bx, by) =
            let t = bx * by
             in if t < 64
                  then baseStdComp * 0.6
                  else if t < 128 then baseStdComp * 0.15 else 0.0
          estNTiles = max 1 (ceilDiv nDim 32)
          estMTiles = max 1 (ceilDiv mDim 32)
          minSmFill = 1.0 / fromIntegral (max 1 numSMs)
          hasSplitK = length splitKCands > 1
          wavePenM ((by, tm), skVal) =
            if not hasSplitK
              then 0.0
              else
                let ctas = bDim * ceilDiv mDim (by * tm) * estNTiles * skVal
                    smFill = min 1.0 (fromIntegral ctas / fromIntegral numSMs)
                 in baseStdComp * (1.0 / max minSmFill smFill - 1.0) * 0.5
          wavePenN ((bx, tn), skVal) =
            if not hasSplitK
              then 0.0
              else
                let ctas = bDim * estMTiles * ceilDiv nDim (bx * tn) * skVal
                    smFill = min 1.0 (fromIntegral ctas / fromIntegral numSMs)
                 in baseStdComp * (1.0 / max minSmFill smFill - 1.0) * 0.5
      tComp <-
        emitRooflineMILP
          0.0
          ( RoofLinear
              ( linConst baseStdComp
                  .+. (negate wmmaSaving *. binChoiceExpr useWMMA)
                  .+. linSum [regOccPen p *. e | (p, e) <- wReg]
                  .+. linSum [thrPen p *. e | (p, e) <- wThr]
                  .+. linSum [wavePenM p *. e | (p, e) <- wMsk]
                  .+. linSum [wavePenN p *. e | (p, e) <- wNsk]
              )
          )

      -- Roofline Component 2: Shared-memory read traffic
      tSmem <- addContVar 0.0 1.0e18 0.0
      let bD = fromIntegral bDim :: Double
          mD = fromIntegral mDim :: Double
          nD = fromIntegral nDim :: Double
          kD = fromIntegral kDim :: Double
          ebD = fromIntegral eb :: Double
          smemScale = timeScale * ((bD * mD * nD * kD * ebD) / bwSmem)
      addLinEq
        ( oneHotExpr (\tm -> smemScale / fromIntegral tm) tmOH
            .+. oneHotExpr (\tn -> smemScale / fromIntegral tn) tnOH
            .-. linVar tSmem
        )
        0.0

      -- Roofline Component 3: HBM traffic
      let aBytes = bD * mD * kD * ebD
          bBytes = bD * kD * nD * ebD
          cBytes = bD * mD * nD * ebD
          hbmScale = timeScale / bwHbm
          baseHbmIo = hbmScale * (aBytes + bBytes)
          l2Big = aBytes + bBytes > fromIntegral (gpuL2Bytes gpu)
          travPen tr = case tr of
            TravRowMajor -> if l2Big then 0.05 * baseHbmIo else 0.0
            TravMortonZ -> if l2Big then 0.0 else 0.01 * baseHbmIo
            TravHilbert -> if l2Big then 0.005 * baseHbmIo else 0.02 * baseHbmIo
            TravWavefront -> 0.06 * baseHbmIo
          pipeHbmBonus (_, db) = if db then negate (0.08 * baseHbmIo) else 0.0
          cpAsyncHbmBonus = if gpuSupportsCpAsync gpu then negate (0.06 * baseHbmIo) else 0.0
          smemOccSlope = 0.08 * baseHbmIo / fromIntegral (max 1 smemPerSM)
      tHbm <-
        emitRooflineMILP
          0.0
          ( RoofLinear
              ( (cpAsyncHbmBonus *. binChoiceExpr useCpAsync)
                  .+. linTerm smemOccSlope smemOverHalf
                  .+. linSum [(hbmScale * aBytes * fromIntegral (ceilDiv nDim (bx * tn))) *. e | ((bx, tn), e) <- wN]
                  .+. linSum [(hbmScale * bBytes * fromIntegral (ceilDiv mDim (by * tm))) *. e | ((by, tm), e) <- wM]
                  .+. oneHotExpr (\skVal -> hbmScale * 2.0 * cBytes * fromIntegral skVal) skOH
                  .+. oneHotExpr travPen travOH
                  .+. oneHotExpr pipeHbmBonus bkdbOH
              )
          )

      addRooflineEpigraphObjective [tComp, tSmem, tHbm]

      let binVars =
            concat
              [ oneHotBinVars bxOH,
                oneHotBinVars byOH,
                oneHotBinVars tmOH,
                oneHotBinVars tnOH,
                oneHotBinVars bkdbOH,
                oneHotBinVars skOH,
                mapMaybe binChoiceVar [useCpAsync, useWMMA],
                oneHotBinVars travOH
              ]
          handles =
            GPUContractHandles
              { gchBX = bxOH,
                gchBY = byOH,
                gchTM = tmOH,
                gchTN = tnOH,
                gchBKDB = bkdbOH,
                gchSplitK = skOH,
                gchUseCpAsync = useCpAsync,
                gchUseWMMA = useWMMA,
                gchWMMAShape = mWmma,
                gchTrav = travOH
              }
      pure (handles, binVars)

    decode :: GPUContractHandles s -> MILPSolution s -> GPUMicroSchedule
    decode h sol =
      let bx = pickOneHot sol (gchBX h)
          by = pickOneHot sol (gchBY h)
          tm = pickOneHot sol (gchTM h)
          tn = pickOneHot sol (gchTN h)
          (bk, db) = pickOneHot sol (gchBKDB h)
          skVal = pickOneHot sol (gchSplitK h)
          cpA = gpuSupportsCpAsync gpu && binChoiceVal sol (gchUseCpAsync h)
          wmmaUsed = if binChoiceVal sol (gchUseWMMA h) then gchWMMAShape h else Nothing
          trav = pickOneHot sol (gchTrav h)
          bm = by * tm
          bn = bx * tn
          vecW = if eb == 4 && nDim `mod` 4 == 0 then 4 else if eb == 8 && nDim `mod` 2 == 0 then 2 else 1
          threads = bx * by
          regsPerElemD = max 1 (eb `div` 4)
          estRegs = max 24 (regsPerElemD * (tm * tn + tm + tn) + 20)
          maxBlksReg = max 1 (regsPerSM `div` max 1 (threads * estRegs))
          stagesD = if db then 2 else 1
          estSmem = max 1 (stagesD * (bm * (bk + smemPad) + bk * (bn + smemPad)) * eb)
          maxBlksSmem = max 1 (smemPerSM `div` estSmem)
          maxBlksThr = max 1 (gpuMaxThreadsPerSM gpu `div` max 1 threads)
          minBlks = max 1 (min (gpuMaxBlocksPerSM gpu) (min maxBlksThr (min maxBlksReg maxBlksSmem)))
       in gpuContractionToMicro
            GPUContractionSched
              { gcsBM = bm,
                gcsBN = bn,
                gcsBK = bk,
                gcsTM = tm,
                gcsTN = tn,
                gcsBlockDims = (bx, by, 1),
                gcsSplitK = skVal,
                gcsUseShared = True,
                gcsSmemPad = smemPad,
                gcsDoubleBuffer = db,
                gcsUseCpAsync = cpA,
                gcsUseWMMA = wmmaUsed,
                gcsVecLoadWidth = vecW,
                gcsUnrollK = min 8 bk,
                gcsMinBlocksPerSM = minBlks,
                gcsTraversal = trav
              }

-- | Hardware-safe fallback GPU contraction micro-schedule respecting
-- 'gpuMaxThreadsPerBlock', 'gpuSmemPerBlockBytes', and exact WMMA tile
-- divisibility whenever Tensor Core WMMA is enabled.
fallbackGPUContractionSchedule :: GPUProfile -> MathPrecisionPolicy -> ContractionDims -> GPUMicroSchedule
fallbackGPUContractionSchedule gpu prec cd =
  let maxThr = min 1024 (max 32 (gpuMaxThreadsPerBlock gpu))
      (bx, by) =
        case [(x, y) | (x, y) <- [(16, 16), (16, 8), (8, 8), (8, 4)], x * y <= maxThr] of
          (p : _) -> p
          [] -> (min 32 maxThr, 1)
      tm = min 4 (max 1 (cdM cd))
      tn = min 4 (max 1 (cdN cd))
      eb = scalarKindBytes (cdScalarKind cd)
      smemLimit = max 16384 (gpuSmemPerBlockBytes gpu)
      smemPad = if eb <= 2 then 8 else 1
      bm0 = by * tm
      bn0 = bx * tn
      fitsSmem kVal = (bm0 * (kVal + smemPad) + kVal * (bn0 + smemPad)) * eb <= smemLimit
      bkBase = case [k | k <- [16, 8, 4], fitsSmem k] of (k : _) -> k; [] -> 4
      (bk, wmmaUsed) = case eligibleWMMAShape gpu prec cd of
        Just ws
          | bm0 >= wmmaM ws,
            bn0 >= wmmaN ws,
            bm0 `mod` wmmaM ws == 0,
            bn0 `mod` wmmaN ws == 0,
            let wk = max 1 (wmmaK ws),
            fitsSmem wk ->
              (wk, Just ws)
        _ -> (bkBase, Nothing)
      threads = max 1 (bx * by)
      minBlks = max 1 (min (gpuMaxBlocksPerSM gpu) (gpuMaxThreadsPerSM gpu `div` threads))
      vecW = if eb == 4 && cdN cd `mod` 4 == 0 then 4 else if eb == 8 && cdN cd `mod` 2 == 0 then 2 else 1
   in gpuContractionToMicro
        GPUContractionSched
          { gcsBM = bm0,
            gcsBN = bn0,
            gcsBK = bk,
            gcsTM = tm,
            gcsTN = tn,
            gcsBlockDims = (bx, by, 1),
            gcsSplitK = 1,
            gcsUseShared = True,
            gcsSmemPad = smemPad,
            gcsDoubleBuffer = False,
            gcsUseCpAsync = False,
            gcsUseWMMA = wmmaUsed,
            gcsVecLoadWidth = vecW,
            gcsUnrollK = min 8 bk,
            gcsMinBlocksPerSM = minBlks,
            gcsTraversal = TravRowMajor
          }

--------------------------------------------------------------------------------
-- 5. Phase-3 CPU & GPU Elementwise / Transpose / Stencil / Reduction Evaluators
--------------------------------------------------------------------------------

solvePhase3CPUElementwiseTopK ::
  Phase3Config ->
  CPUProfile ->
  Int ->
  ElementwiseProfile ->
  [(Double, CPUMicroSchedule)]
solvePhase3CPUElementwiseTopK cfg cpu maxK ep =
  let res = take (max 1 maxK) (sortOn fst feasibleCands)
   in if null res then [(0.0, defaultCPUMicroSchedule rank)] else res
  where
    dims = if null (epDims ep) then [1] else epDims ep
    rank = length dims
    totalElems = max 1 (product dims)
    innerDim = lastDim dims
    sk = epScalarKind ep
    eb = scalarKindBytes sk
    maxSimd = simdLanesCPU cpu sk
    canSimd =
      maxSimd > 1
        && p3Precision cfg /= PrecisionIEEE
        && innerDim >= maxSimd
        && not (epHasTranspose ep && rank < 2)
    vecCands = if canSimd then nub [1, maxSimd] else [1]
    l1Cap = max 4096 (clSizeBytes (cpuL1d cpu))
    tileCands :: [Maybe Int]
    tileCands =
      if epHasTranspose ep && rank >= 2
        then map Just (pruneTileCands (min (dims !! (rank - 2)) innerDim) [8, 16, 32, 64])
        else
          if epHasStencil ep && rank >= 1
            then map Just (pruneTileCands innerDim [64, 128, 256, 512])
            else [Nothing]
    heavyBody = epFlopsPerElem ep >= 64.0
    medBody = epFlopsPerElem ep >= 24.0
    unrollCands
      | epHasInnerReduce ep || heavyBody || totalElems < 16 = [1]
      | medBody = [1, 2]
      | otherwise = [1, 2, 4]
    travCands =
      if epHasTranspose ep && rank >= 2 && totalElems >= 4096
        then [TravRowMajor, TravMortonZ]
        else [TravRowMajor]

    lastDim [] = 1
    lastDim [x] = max 1 x
    lastDim (_ : xs) = lastDim xs

    posTiles = [t | Just t <- tileCands]
    l1TileBudget =
      if epHasTranspose ep && rank >= 2 && not (null posTiles)
        then
          let minNeed = fromIntegral (2 * minimum posTiles ^ (2 :: Int) * eb) :: Double
           in max minNeed (0.75 * fromIntegral l1Cap)
        else 1.0e18
    tileFeasible Nothing = True
    tileFeasible (Just t) =
      not (epHasTranspose ep && rank >= 2)
        || fromIntegral (2 * t * t * eb) <= l1TileBudget + 1.0e-6

    workBytes = totalElems * eb * max 1 (epNumLoads ep + epNumStores ep)
    effBw =
      let baseBw = max 1.0e9 (cpuEffectiveBandwidth cpu workBytes)
       in if epHasTranspose ep
            then baseBw * hardwareTransposeBwRatio (HWProfileCPU cpu)
            else baseBw
    peakFlops = max 1.0e9 (if scalarKindIsFP32Class sk then cpuPeakFlopsFloat cpu else cpuPeakFlopsDouble cpu)
    baseMemNs = 1.0e9 * fromIntegral workBytes / effBw
    baseCompNs = 1.0e9 * (fromIntegral totalElems * max 1.0 (epFlopsPerElem ep)) / peakFlops
    tileCost Nothing = 0.0
    tileCost (Just t)
      | epHasTranspose ep =
          let lineElems = max 1 (clLineBytes (cpuL1d cpu) `div` eb)
              lineEff = min 1.0 (fromIntegral t / fromIntegral lineElems)
           in baseMemNs * (1.0 / max 0.1 lineEff - 1.0)
      | otherwise =
          baseMemNs * (2.0 / fromIntegral (max 1 t))
    vecCost vw =
      baseCompNs * (fromIntegral maxSimd / fromIntegral (max 1 vw))
    unrollCost u =
      (baseCompNs + 0.1 * baseMemNs) * (if u == 1 then 0.08 else if u == 2 then 0.03 else 0.0)
    travCost tr = case tr of
      TravMortonZ -> 0.0
      _ -> 0.02 * baseMemNs

    nCores = max 1 (cpuNumCores cpu)
    minChunkElems =
      if epHasInnerReduce ep || epFlopsPerElem ep >= 100.0
        then 32
        else max 1 (4096 `div` eb)
    grain =
      if epHasInnerReduce ep || epFlopsPerElem ep >= 100.0
        then max minChunkElems (ceilDiv totalElems (max 1 (16 * nCores)))
        else max minChunkElems (ceilDiv totalElems (max 1 (4 * nCores)))

    mkSched mT u vw tr =
      ( cpuElementwiseToMicro
          CPUElementwiseSched
            { cesLoopOrder = [0 .. rank - 1],
              cesTileL2 = [],
              cesTileL1 = case mT of Just t -> if rank <= 1 then [t] else [t, t]; Nothing -> [],
              cesVecAxis = if vw > 1 then Just (rank - 1) else Nothing,
              cesVecWidth = vw,
              cesUnroll = [(rank - 1, u) | u > 1],
              cesTraversal = tr,
              cesParallelAxes = [0],
              cesGrainSize = grain
            }
      )
        { cmsPrefetchDist = if totalElems * eb > clSizeBytes (cpuL2 cpu) then 4 else 0
        }

    feasibleCands =
      [ (baseMemNs + tileCost mT + vecCost vw + unrollCost u + travCost tr, mkSched mT u vw tr)
        | mT <- tileCands,
          tileFeasible mT,
          u <- unrollCands,
          vw <- vecCands,
          tr <- travCands
      ]

solvePhase3GPUElementwiseTopK ::
  Phase3Config ->
  GPUProfile ->
  Int ->
  ElementwiseProfile ->
  [(Double, GPUMicroSchedule)]
solvePhase3GPUElementwiseTopK cfg gpu maxK ep =
  let res = take (max 1 maxK) (dedupBySnd (sortOn fst feasibleCands))
   in if null res
        then [(0.0, defaultGPUMicroSchedule {gmsBlockDims = (min 256 maxBlk, 1, 1)})]
        else res
  where
    dims = if null (epDims ep) then [1] else epDims ep
    rank = length dims
    totalElems = max 1 (product dims)
    eb = scalarKindBytes (epScalarKind ep)
    isTransp = epHasTranspose ep && rank >= 2
    maxBlk = min 1024 (max 64 (gpuMaxThreadsPerBlock gpu))
    transpBy t = max 1 (min 8 (min t (maxBlk `div` max 1 t)))
    geomCands :: [GPUElemGeom]
    geomCands =
      if isTransp
        then
          let validT = [t | t <- [16, 32], t * (t + 1) * eb <= gpuSmemPerBlockBytes gpu, t <= maxBlk]
           in if null validT then [GPUElemFlat maxBlk] else map GPUElemTransp validT
        else
          let rawBlks = filter (<= maxBlk) (if totalElems >= 256 then [128, 256, 512] else [64, 128, 256])
              flatBlks = if null rawBlks then [maxBlk] else rawBlks
           in map GPUElemFlat flatBlks
    maxVec =
      if isTransp || epHasInnerReduce ep || p3Precision cfg == PrecisionIEEE
        then 1
        else
          if eb == 4 && totalElems >= 4
            then 4
            else if eb == 8 && totalElems >= 2 then 2 else 1
    vecCands = nub [1, maxVec]
    travCands = if isTransp && totalElems >= 16384 then [TravRowMajor, TravMortonZ] else [TravRowMajor]

    workBytes = totalElems * eb * max 1 (epNumLoads ep + epNumStores ep)
    effBw = max 1.0e9 (gpuEffectiveBandwidth gpu workBytes)
    baseNs = 1.0e9 * fromIntegral workBytes / effBw
    geomCost = \case
      GPUElemFlat b ->
        let nBlks = ceilDiv totalElems (max 1 b)
            smFill = min 1.0 (fromIntegral nBlks / fromIntegral (max 1 (gpuNumSMs gpu)))
            occPen = if b == 256 then 0.0 else 0.05
         in baseNs * (1.0 / max 0.25 smFill - 1.0 + occPen)
      GPUElemTransp t ->
        let nBlks = ceilDiv totalElems (max 1 (t * t))
            smFill = min 1.0 (fromIntegral nBlks / fromIntegral (max 1 (gpuNumSMs gpu)))
            occPen = if t == 32 then 0.0 else 0.05
            tilePen = if t >= 32 then 0.0 else 0.15
         in baseNs * (1.0 / max 0.25 smFill - 1.0 + occPen + tilePen)
    vecCost vw = baseNs * (0.12 / fromIntegral (max 1 vw))
    travCost tr = case tr of
      TravMortonZ -> 0.0
      _ -> 0.02 * baseNs

    mkSched geom vw tr =
      let (gridTile, blkDims, thrTile, useSh, pad) = case geom of
            GPUElemFlat b -> ([], (b, 1, 1), [vw], epHasStencil ep, 0)
            GPUElemTransp t ->
              let by = transpBy t
               in ([t, t], (t, by, 1), [max 1 (t `div` by), 1], True, 1)
          threads = let (x, y, z) = blkDims in max 1 (x * y * z)
          minBlks = max 1 (min (gpuMaxBlocksPerSM gpu) (gpuMaxThreadsPerSM gpu `div` threads))
       in ( gpuElementwiseToMicro
              GPUElementwiseSched
                { gesGridTile = gridTile,
                  gesBlockDims = blkDims,
                  gesThreadTile = thrTile,
                  gesUseShared = useSh,
                  gesSmemPad = pad,
                  gesVecLoadWidth = vw,
                  gesMinBlocksPerSM = minBlks,
                  gesTraversal = tr
                }
          )
            { gmsUnrollK = if not (epHasInnerReduce ep) && totalElems >= 64 then 4 else 1
            }

    feasibleCands =
      [ (baseNs + geomCost geom + vecCost vw + travCost tr, mkSched geom vw tr)
        | geom <- geomCands,
          vw <- vecCands,
          tr <- travCands
      ]

    dedupBySnd = go []
      where
        go _ [] = []
        go seen (p@(_, s) : rest)
          | s `elem` seen = go seen rest
          | otherwise = p : go (s : seen) rest

--------------------------------------------------------------------------------
-- 6. Cluster Feature Extraction & Top-Level Phase-3 Entry Points
--------------------------------------------------------------------------------

evalSIxDims :: DimEnv -> SIx i -> [Int]
evalSIxDims dEnv = \case
  SIxUnit -> []
  SIxFin p -> [evalSIxSafe 64 dEnv (SIxFin p)]
  SIxDyn p -> [evalSIxSafe 64 dEnv (SIxDyn p)]
  SIxProd a b -> evalSIxDims dEnv a <> evalSIxDims dEnv b
  SIxSum a b -> [evalSIxSafe 64 dEnv a + evalSIxSafe 64 dEnv b]
  SIxTagged _ s -> evalSIxDims dEnv s

-- | Extract per-step contraction dimensions @(stepId, ContractionDims)@ for
-- every 'CBinary' node in a 'ClusterContract''s 'ContractionTree'.
extractAllContractionDims :: DimEnv -> FusedCluster -> [(Int, ContractionDims)]
extractAllContractionDims dEnv = \case
  ClusterContract
    { ccSemiring = SomeSemiring (_ :: Proxy sr),
      ccSpec = (spec :: ContractSpec VoidS i a),
      ccTree = tree,
      ccLeafPrologues = prols,
      ccPostBindings = postBs
    } ->
      let hg = fromContractSpec dEnv spec
          verts = hgVerts hg
          dimOf ls = product [max 1 (IM.findWithDefault 1 v verts) | v <- ls]
          isStd = isJust (eqT @sr @StandardSR)
          sk = scalarKindOf (Proxy @a)
          hasProl (CLeaf eid _) = IM.member eid prols
          hasProl (CBinary {}) = False
          collect :: Bool -> Int -> ContractionTree -> ([(Int, ContractionDims)], Int)
          collect _ st0 (CLeaf _ _) = ([], st0 + 1)
          collect isRoot st0 (CBinary meta l r) =
            let (ls, st1) = collect False st0 l
                (rs, st2) = collect False st1 r
                cd =
                  ContractionDims
                    { cdBatch = dimOf (bsBatch meta),
                      cdM = dimOf (bsM meta),
                      cdN = dimOf (bsN meta),
                      cdK = dimOf (bsK meta),
                      cdScalarKind = sk,
                      cdIsStandardSR = isStd,
                      cdHasPrologue = hasProl l || hasProl r,
                      cdHasEpilogue = isRoot && not (null postBs)
                    }
             in (ls <> rs <> [(st2, cd)], st2 + 1)
       in fst (collect True 0 tree)
  _ -> []

-- | Inspect a 'ClusterFor' or 'ClusterAssocScan' via single-pass
-- 'DagWalk.analyzeExprSummary' and 'Cost.dominantBindingScalarKind' to
-- characterize its scalar type and access pattern.
extractElementwiseProfile :: DimEnv -> FusedCluster -> Maybe ElementwiseProfile
extractElementwiseProfile dEnv = \case
  ClusterFor {cfShape = sh, cfBindings = bs} ->
    let dims = evalSIxDims dEnv sh
        sk = dominantBindingScalarKind bs
        summaries = [analyzeExprSummary dEnv ex | SomeClusterBinding {cbExpr = ex} <- bs]
        trueFlops = sum [esFlops sm | sm <- summaries]
        nLoads = sum [sum (Map.elems (esExtReads sm)) | sm <- summaries]
        hasTransp = any esHasSwap summaries
        hasRed = any (\sm -> esHasReduce sm || esHasWhile sm) summaries
        hasSten = any esHasStencil summaries
        nStores = length [() | b <- bs, cbManifest b]
     in Just
          ElementwiseProfile
            { epDims = if null dims then [1] else dims,
              epScalarKind = sk,
              epFlopsPerElem = max 1.0 trueFlops,
              epNumLoads = max 1 nLoads,
              epNumStores = max 1 nStores,
              epHasTranspose = hasTransp,
              epHasInnerReduce = hasRed,
              epHasStencil = hasSten
            }
  ClusterAssocScan {casShape = sh, casElemBytes = eb, casPreBindings = preBs, casPostBindings = postBs} ->
    let dims = evalSIxDims dEnv sh
        preFlops = sum [esFlops (analyzeExprSummary dEnv ex) | SomeClusterBinding {cbExpr = ex} <- preBs]
        postFlops = sum [esFlops (analyzeExprSummary dEnv ex) | SomeClusterBinding {cbExpr = ex} <- postBs]
        domSk = dominantBindingScalarKind (preBs <> postBs)
        sk = if null preBs && null postBs || scalarKindIsBool domSk then (if eb <= 4 then SKFloat32 else SKFloat64) else domSk
     in Just
          ElementwiseProfile
            { epDims = if null dims then [1] else dims,
              epScalarKind = sk,
              epFlopsPerElem = max 2.0 (2.0 + preFlops + postFlops),
              epNumLoads = 2,
              epNumStores = 2,
              epHasTranspose = False,
              epHasInnerReduce = True,
              epHasStencil = False
            }
  _ -> Nothing

-- | Solve the Phase-3 hardware-aware loop\/tiling\/vectorization\/WMMA MILP for
-- a single fused cluster, returning the optimal 'ClusterSchedule'.
solvePhase3ForCluster ::
  Phase3Config ->
  DimEnv ->
  FusedCluster ->
  ClusterSchedule
solvePhase3ForCluster cfg dEnv cl =
  case solvePhase3TopK cfg dEnv 1 cl of
    ((_, s) : _) -> s
    [] -> ClusterScheduleDefault

-- | Generate up to @k@ distinct, validated, top-ranked Phase-3 schedules for a
-- fused cluster using exact HiGHS binary no-good cuts (consumed by "Janus.Tensor.Bench").
solvePhase3TopK ::
  Phase3Config ->
  DimEnv ->
  Int ->
  FusedCluster ->
  [(Double, ClusterSchedule)]
solvePhase3TopK cfg dEnv maxK cl =
  let raw =
        case cl of
          ClusterContract {} ->
            case extractAllContractionDims dEnv cl of
              [] -> [(0.0, ClusterScheduleDefault)]
              [(_, cd)] -> solveSingleContract maxK cd
              steps ->
                let stepFlops (_, cd) =
                      fromIntegral (cdBatch cd)
                        * fromIntegral (cdM cd)
                        * fromIntegral (cdN cd)
                        * fromIntegral (max 1 (cdK cd)) :: Double
                    domSid = case sortOn (negate . stepFlops) steps of
                      ((sid, _) : _) -> sid
                      [] -> 0
                    solvedSteps =
                      [ (sid, solveSingleContract (if sid == domSid then maxK else 1) cd)
                        | (sid, cd) <- steps
                      ]
                    domCands = case lookup domSid solvedSteps of
                      Just cs@(_ : _) -> cs
                      _ -> [(0.0, ClusterScheduleDefault)]
                    otherBest =
                      [ (sid, case cs of ((o, s) : _) -> (o, s); [] -> (0.0, ClusterScheduleDefault))
                        | (sid, cs) <- solvedSteps,
                          sid /= domSid
                      ]
                    otherObjSum = sum [o | (_, (o, _)) <- otherBest]
                 in [ ( otherObjSum + domObj,
                        ClusterScheduleContract
                          (sortOn fst ((domSid, domSched) : [(sid, sc) | (sid, (_, sc)) <- otherBest]))
                      )
                      | (domObj, domSched) <- domCands
                    ]
          ClusterFor {} -> solveElemCluster
          ClusterAssocScan {} -> solveElemCluster
          _ -> [(0.0, ClusterScheduleDefault)]
      valid = [p | p@(_, sc) <- raw, either (const False) (const True) (validateClusterSchedule (p3Hardware cfg) sc)]
   in if null valid then [(0.0, ClusterScheduleDefault)] else valid
  where
    solveSingleContract k cd =
      case p3Hardware cfg of
        HWProfileCPU cpu ->
          [(o, ClusterScheduleCPU s) | (o, s) <- solvePhase3CPUContractionTopK cfg cpu k cd]
        HWProfileGPU gpu ->
          [(o, ClusterScheduleGPU s) | (o, s) <- solvePhase3GPUContractionTopK cfg gpu k cd]
    solveElemCluster =
      case extractElementwiseProfile dEnv cl of
        Nothing -> [(0.0, ClusterScheduleDefault)]
        Just ep ->
          case p3Hardware cfg of
            HWProfileCPU cpu ->
              [(o, ClusterScheduleCPU s) | (o, s) <- solvePhase3CPUElementwiseTopK cfg cpu maxK ep]
            HWProfileGPU gpu ->
              [(o, ClusterScheduleGPU s) | (o, s) <- solvePhase3GPUElementwiseTopK cfg gpu maxK ep]

-- | Compute a hardware-calibrated blocked linear-algebra panel size @nb@ from
-- the target 'HardwareProfile', clamped cleanly to @[16, 64]@ (and @<= n@ when
-- @n > 0@).
solvePhase3LinalgBlockSize ::
  HardwareProfile ->
  Int ->
  Int ->
  Int
solvePhase3LinalgBlockSize hw n elemBytes =
  let eb = max 4 elemBytes
      rawNb = case hw of
        HWProfileCPU cpu ->
          let l1Bytes = max 16384 (clSizeBytes (cpuL1d cpu))
              budgetElems = max 256 ((l1Bytes * 3) `div` (5 * 3 * eb))
              nbCache = floor (sqrt (fromIntegral budgetElems :: Double))
              alignW = max 8 (cpuSimdBytes cpu `div` min 8 eb)
           in (nbCache `div` alignW) * alignW
        HWProfileGPU gpu ->
          let smemBytes = max 16384 (gpuSmemPerBlockBytes gpu)
              budgetElems = max 256 (smemBytes `div` (4 * eb))
              nbSmem = floor (sqrt (fromIntegral budgetElems :: Double))
           in (nbSmem `div` 16) * 16
      clamped = max 16 (min 64 rawNb)
   in if n <= 0 then clamped else max 1 (min n clamped)
