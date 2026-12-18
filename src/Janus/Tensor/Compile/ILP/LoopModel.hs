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
-- For every fused cluster produced by Phase-1\/Phase-2, this module formulates
-- a compact, exact Mixed-Integer Linear Program over one-hot discrete schedule
-- choices and continuous bilinear pairing variables \(w_{i,j} = z_i \cdot z_j\)
-- (exact with zero extra binary variables when \(z_i, z_j\) are SOS1 binaries):
--
-- * **CPU Contraction (BLIS 5-loop)**: jointly optimizes \((MR, NR)\) register
--   microkernel tile, \((MC, KC, NC)\) L2\/L1\/L3 blocking tiles, SIMD width,
--   operand packing \((p_A, p_B)\), K-unrolling, macro-tile traversal order,
--   and Argobots grain size subject to exact SIMD register-file and L1d\/L2\/L3
--   capacity constraints under a linear Roofline epigraph objective.
-- * **GPU Contraction**: jointly optimizes CTA block dimensions \((BX, BY)\),
--   thread register tiles \((TM, TN)\) (yielding \(BM = BY \cdot TM\),
--   \(BN = BX \cdot TN\)), K-strip \(BK\), 2-stage double buffering,
--   @cp.async@, Split-K, bank-conflict padding, CTA swizzling, and CUDA Tensor
--   Core WMMA subject to exact thread-count, shared-memory, register-file, and
--   occupancy constraints under a linear Roofline epigraph objective.
-- * **CPU\/GPU Elementwise, Transpose, Stencil, & Reduction Clusters**:
--   optimizes loop order, L1\/L2 or shared-memory tiling, SIMD \/ @float4@
--   vectorization, unrolling, traversal order, and parallelism grain size.
-- * **Top-\(K\) Diverse Schedule Generation** ('solvePhase3TopK'): adds exact
--   binary no-good cuts to generate the \(K\) highest-ranked distinct schedules
--   for empirical autotuning via "Janus.Tensor.Bench".
module Janus.Tensor.Compile.ILP.LoopModel
  ( -- * Configuration & Problem Descriptors
    Phase3Config (..),
    defaultPhase3Config,
    ContractionDims (..),
    ElementwiseProfile (..),

    -- * Direct Solvers (Single Best & Top-K via No-Good Cuts)
    solvePhase3CPUContraction,
    solvePhase3CPUContractionTopK,
    solvePhase3GPUContraction,
    solvePhase3GPUContractionTopK,
    solvePhase3CPUElementwise,
    solvePhase3CPUElementwiseTopK,
    solvePhase3GPUElementwise,
    solvePhase3GPUElementwiseTopK,

    -- * Cluster-Level Entry Points
    extractRootContractionDims,
    extractAllContractionDims,
    extractElementwiseProfile,
    solvePhase3ForCluster,
    solvePhase3TopK,
    solvePhase3LinalgBlockSize,
  )
where

import Control.Monad (forM_, when)
import Data.List (nub, sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Typeable (eqT)
import qualified Data.IntMap.Strict as IM
import qualified Data.Text as Text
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
import Janus.Tensor.Algebra
  ( SomeSemiring (..),
    StandardSR,
    TensorScalar (..),
  )
import Janus.Tensor.Compile.Algebra.GaloisT (GaloisId (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster (..),
    SomeClusterBinding (..),
  )
import Janus.Tensor.Compile.DagWalk
  ( DagFoldAlg (..),
    DagRec,
    recExpr,
    recIx,
    runMemoDagExpr,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( RooflineExpr (..),
    emitRooflineMILP,
    exprComputeCost,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( MILPBuilder,
    MILPSolution,
    SolverConfig (..),
    VarId,
    addBinaryVar,
    addContVar,
    addRowEq,
    addRowGe,
    addRowLe,
    defaultSolverConfig,
    msObjective,
    setVarHint,
    varBool,
    withSolvedMILPTopK,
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
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR
  ( ContractSpec,
    HExprArgs (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    STProgram (..),
    STStmt (..),
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), SIx (..), sixEvalSize)

--------------------------------------------------------------------------------
-- 1. Configuration & Descriptors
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
    cdElemBytes :: !Int,
    cdElemTag :: !Text.Text,
    cdIsStandardSR :: !Bool,
    cdHasPrologue :: !Bool,
    cdHasEpilogue :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Extracted access & compute profile for an elementwise \/ transpose \/
-- reduction \/ stencil cluster.
data ElementwiseProfile = ElementwiseProfile
  { epDims :: ![Int],
    epElemBytes :: !Int,
    epElemTag :: !Text.Text,
    epFlopsPerElem :: !Double,
    epNumLoads :: !Int,
    epNumStores :: !Int,
    epHasTranspose :: !Bool,
    epHasInnerReduce :: !Bool,
    epHasStencil :: !Bool
  }
  deriving stock (Eq, Ord, Show)

--------------------------------------------------------------------------------
-- 2. MILP Utilities (SOS1, Exact Bilinear Pairing, No-Good Cuts)
--------------------------------------------------------------------------------

-- | Create a one-hot SOS1 family of binary variables over @cands@, hinting the
-- index @hintIdx@ to 1.0.
addOneHot :: Int -> [a] -> MILPBuilder s [(a, VarId s)]
addOneHot _ [] = error "LoopModel.addOneHot: empty candidate list"
addOneHot _ [single] = do
  v <- addContVar 1.0 1.0 0.0
  pure [(single, v)]
addOneHot hintIdx cands = do
  pairs <-
    sequence
      [ do
          v <- addBinaryVar 0.0
          setVarHint v (if idx == hintIdx then 1.0 else 0.0)
          pure (c, v)
        | (idx, c) <- zip [0 ..] cands
      ]
  addRowEq [(v, 1.0) | (_, v) <- pairs] 1.0
  pure pairs

-- | Exact continuous linearization of the product \(w_{i,j} = x_i \cdot y_j\)
-- between two SOS1 binary families \(\sum_i x_i = 1\) and \(\sum_j y_j = 1\):
-- \(\sum_j w_{i,j} = x_i\) and \(\sum_i w_{i,j} = y_j\) with \(w_{i,j} \in [0, 1]\).
-- Introduces **zero** additional binary variables!
addBilinearPairing ::
  [(a, VarId s)] ->
  [(b, VarId s)] ->
  MILPBuilder s [((a, b), VarId s)]
addBilinearPairing xs ys = do
  rows <-
    sequence
      [ sequence
          [ do
              w <- addContVar 0.0 1.0 0.0
              pure ((a, b), w)
            | (b, _) <- ys
          ]
        | (a, _) <- xs
      ]
  -- Row sums: sum_j w_{i,j} == x_i
  forM_ (zip xs rows) $ \((_, xv), row) ->
    addRowEq ((xv, -1.0) : [(w, 1.0) | (_, w) <- row]) 0.0
  -- Col sums: sum_i w_{i,j} == y_j
  let cols = transposeList rows
  forM_ (zip ys cols) $ \((_, yv), col) ->
    addRowEq ((yv, -1.0) : [(w, 1.0) | (_, w) <- col]) 0.0
  pure (concat rows)
  where
    transposeList [] = []
    transposeList ([] : _) = []
    transposeList mat = mapMaybe safeHead mat : transposeList (map (drop 1) mat)
    safeHead [] = Nothing
    safeHead (h : _) = Just h

-- | Solve a parameterized rank-2 phantom-branded MILP up to @k@ times
-- incrementally on a single HiGHS model instance using exact binary no-good
-- cuts via @Highs_addRow@.
solveTopKLoop ::
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [VarId s])) ->
  (forall s. h s -> MILPSolution s -> b) ->
  [(Double, b)]
solveTopKLoop solverCfg maxK buildProb decode =
  let -- When enumerating top-K distinct schedules, require exact optimality
      -- (0 gap) so returned objectives are strictly monotonically non-decreasing.
      effCfg = if maxK > 1 then solverCfg {scMipRelGap = 0.0} else solverCfg
   in withSolvedMILPTopK
        HighsMinimize
        effCfg
        (max 1 maxK)
        buildProb
        (\handle sol -> (msObjective sol, decode handle sol))

-- | Extract the unique chosen element from a one-hot family.
pickOneHot :: MILPSolution s -> [(a, VarId s)] -> a
pickOneHot _ [] = error "LoopModel.pickOneHot: empty family"
pickOneHot sol pairs =
  case [a | (a, v) <- pairs, varBool sol v] of
    (a : _) -> a
    [] -> fst (headSafe pairs)
  where
    headSafe (x : _) = x
    headSafe [] = error "LoopModel.pickOneHot: impossible"

-- | Ceil division for positive integers.
ceilDiv :: Int -> Int -> Int
ceilDiv a b = (max 1 a + max 1 b - 1) `div` max 1 b

-- | Prune candidate tile sizes relative to dimension @dim@, always keeping at
-- least one valid candidate <= @max 1 dim@.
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

-- | Native SIMD vector lanes for a scalar byte width on a CPU profile.
-- Complex types (@cf32@, @cf64@) use 4M SoA microkernels over real-component
-- SIMD vectors of width @elemBytes / 2@.
simdLanesCPU :: CPUProfile -> Text.Text -> Int -> Int
simdLanesCPU cpu elemTag elemBytes
  | elemTag `elem` ["f32", "f64", "i32", "i64", "u32", "u64"] =
      max 1 (cpuSimdBytes cpu `div` max 1 elemBytes)
  | elemTag `elem` ["cf32", "cf64", "c32", "c64"] =
      max 1 (cpuSimdBytes cpu `div` max 1 (elemBytes `div` 2))
  | otherwise = 1

-- | Eligible WMMA tile shape for a contraction given GPU profile & precision policy.
eligibleWMMAShape :: GPUProfile -> MathPrecisionPolicy -> ContractionDims -> Maybe WMMAShape
eligibleWMMAShape gpu prec cd
  | not (cdIsStandardSR cd) = Nothing
  | cdM cd < 8 || cdN cd < 8 || cdK cd < 8 = Nothing
  | otherwise =
      let wantTag = case cdElemTag cd of
            "f16" -> Just "f16"
            "bf16" -> Just "bf16"
            "f32" -> if prec == PrecisionAllowTF32 then Just "tf32" else Nothing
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
  { cchMR :: ![(Int, VarId s)],
    cchNR :: ![(Int, VarId s)],
    cchMC :: ![(Int, VarId s)],
    cchKC :: ![(Int, VarId s)],
    cchNC :: ![(Int, VarId s)],
    cchUnrollK :: ![(Int, VarId s)],
    cchPackA :: !(VarId s),
    cchPackB :: !(VarId s),
    cchTrav :: ![(TileTraversalOrder, VarId s)],
    cchLoopOrd :: ![(Int, VarId s)],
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
  let -- Contraction MILPs have ~25 binaries and solve in ~1 ms; solve with exact
      -- 0% MIP gap so tie-breaker terms (e.g. choosing KC = K for single-pass
      -- epilogue GEMMs instead of splitting K=12 into 8+4) are never lost to gap slack.
      exactCfg = (p3SolverConfig cfg) {scMipRelGap = 0.0}
      res = solveTopKLoop exactCfg maxK build decode
   in if null res then [(0.0, fallbackCPUContractionSchedule cpu cd)] else res
  where
    bDim = max 1 (cdBatch cd)
    mDim = max 1 (cdM cd)
    nDim = max 1 (cdN cd)
    kDim = max 1 (cdK cd)
    eb = max 1 (cdElemBytes cd)
    isComplex = cdElemTag cd `elem` ["cf32", "cf64", "c32", "c64"]
    canSimd = (cdIsStandardSR cd || cdElemTag cd == "f32" || cdElemTag cd == "f64") && p3Precision cfg /= PrecisionIEEE
    vecW = if canSimd then simdLanesCPU cpu (cdElemTag cd) eb else 1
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
        if eb <= 4 || cdElemTag cd == "cf32" then cpuPeakFlopsFloat cpu else cpuPeakFlopsDouble cpu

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
    -- Match BLIS.hs kcCap (192 for AVX-512 f64, 256 otherwise) so Phase-3 never
    -- sacrifices (MR, NR) register blocking for an unreachable KC that BLIS clamps.
    kcCap = if cpuSimdBytes cpu >= 64 && eb >= 8 then 192 else 256
    kcCands = pruneTileCands (min kDim kcCap) (filter (<= kcCap) [8, 16, 32, 64, 128, 192, 256])
    ncCands = pruneTileCands nDim [16, 32, 64, 128, 256, 512, 1024, 2048]
    ukCands = filter (<= max 1 kDim) [1, 2, 4]
    travCands = [TravRowMajor, TravMortonZ, TravHilbert]
    -- 0 = BLIS JC-PC-IC-JR-IR, 1 = IC-PC-JC-IR-JR
    ordCands = [0, 1]

    -- Scale nanoseconds into well-conditioned HiGHS magnitudes (~1e-2 .. 1e5).
    timeScale = 1.0e9 :: Double
    totalFlops = 2.0 * fromIntegral bDim * fromIntegral mDim * fromIntegral nDim * fromIntegral kDim
    baseCompTime = timeScale * (totalFlops / peakFlops)

    build :: MILPBuilder s (CPUContractHandles s, [VarId s])
    build = do
      mrVars <- addOneHot (max 0 (length mrCands - 2)) mrCands
      nrVars <- addOneHot (min 1 (max 0 (length nrCands - 1))) nrCands
      mcVars <- addOneHot (length mcCands `div` 2) mcCands
      kcVars <- addOneHot (length kcCands `div` 2) kcCands
      ncVars <- addOneHot (length ncCands `div` 2) ncCands
      ukVars <- addOneHot (max 0 (length ukCands - 1)) ukCands
      pA <- addBinaryVar 0.0
      pB <- addBinaryVar 0.0
      setVarHint pA (if mDim * kDim >= 4096 then 1.0 else 0.0)
      setVarHint pB (if kDim * nDim >= 4096 then 1.0 else 0.0)
      travVars <- addOneHot 0 travCands
      ordVars <- addOneHot 0 ordCands

      -- Exact bilinear pairings (zero extra binaries!)
      wReg <- addBilinearPairing mrVars nrVars
      wMK <- addBilinearPairing mcVars kcVars
      wKN <- addBilinearPairing kcVars ncVars
      wKMR <- addBilinearPairing kcVars mrVars
      wKNR <- addBilinearPairing kcVars nrVars
      wNNc <- addBilinearPairing nrVars ncVars
      wMcNc <- addBilinearPairing mcVars ncVars

      -- Constraint 1: Exact SIMD vector register file capacity
      -- Real: MR * ceil(NR/V) accumulators + ceil(NR/V) B-vectors + 2 A-broadcast/tmp regs <= R_simd
      -- Complex 4M SoA: 2 * MR * ceil(NR/V) (re+im) accumulators + ceil(NR/V) B-vectors + 2 A-broadcast/tmp regs <= R_simd
      let regUsage (mr, nr) =
            let nVecs = ceilDiv nr vecW
                accMult = if isComplex then 2 else 1
             in fromIntegral (accMult * mr * nVecs + nVecs + 2) :: Double
      addRowLe [(w, regUsage pair) | (pair, w) <- wReg] (fromIntegral nVecRegs)

      -- Constraint 2: Exact L1d working set (resident packed B micro-panel KC*NR
      -- + streaming A micro-panel lines 0.25*MR*KC per BLIS analytical model).
      -- Allow soft slack when even minimum tiles exceed L1d (never infeasible).
      let minL1Need = fromIntegral (minimum kcCands * minimum nrCands * eb) + 0.25 * fromIntegral (minimum kcCands * minimum mrCands * eb) :: Double
          l1Budget = max minL1Need (0.85 * fromIntegral l1Cap)
      addRowLe
        ( [(w, fromIntegral (kc * nr * eb)) | ((kc, nr), w) <- wKNR]
            <> [(w, 0.25 * fromIntegral (kc * mr * eb)) | ((kc, mr), w) <- wKMR]
        )
        l1Budget

      -- Constraint 3: Exact L2 working set (packed A macro-panel MC * KC)
      let minL2Need = fromIntegral (minimum mcCands * minimum kcCands * eb) :: Double
          l2Budget = max minL2Need (0.75 * fromIntegral l2Cap)
      addRowLe
        [(w, fromIntegral (mc * kc * eb)) | ((mc, kc), w) <- wMK]
        l2Budget

      -- Constraint 4: Exact L3 working set (packed B macro-panel KC * NC)
      let minL3Need = fromIntegral (minimum kcCands * minimum ncCands * eb) :: Double
          l3Budget = max minL3Need (0.75 * fromIntegral l3Cap)
      addRowLe
        [(w, fromIntegral (kc * nc * eb)) | ((kc, nc), w) <- wKN]
        l3Budget

      -- Constraint 5: Nesting monotonicity MC >= MR and NC >= NR
      when (maximum mcCands >= minimum mrCands) $
        addRowGe
          ([(v, fromIntegral mc) | (mc, v) <- mcVars] <> [(v, negate (fromIntegral mr)) | (mr, v) <- mrVars])
          0.0
      when (maximum ncCands >= minimum nrCands) $
        addRowGe
          ([(v, fromIntegral nc) | (nc, v) <- ncVars] <> [(v, negate (fromIntegral nr)) | (nr, v) <- nrVars])
          0.0

      -- Linearized Roofline Component Times
      -- T_compute: accounts for FMA latency hiding (MR * ceil(NR/V) >= fmaPipes),
      -- edge waste, multi-core tile parallelism balance, and K-unroll overhead.
      tComp <- addContVar 0.0 1.0e18 0.0
      let nCores = max 1 (cpuNumCores cpu)
          regEff (mr, nr) =
            let nVecs = ceilDiv nr vecW
                accRegs = fromIntegral (mr * nVecs) :: Double
                pipeEff = min 1.0 (accRegs / fromIntegral fmaPipes)
                -- Model L1 load-port saturation (2 loads/cycle vs 2 FMAs/cycle):
                -- higher arithmetic intensity mr*nVecs / (mr + nVecs) hides load ports
                -- and keeps full 6x16 (AVX2) / 12x32 (AVX-512) register blocking.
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
          -- Penalize coarse (MC, NC) tiles that under-populate available CPU cores
          parBalancePen (mc, nc) =
            let activeTiles = bDim * ceilDiv mDim mc * ceilDiv nDim nc
                parEff = min 1.0 (fromIntegral activeTiles / fromIntegral nCores)
             in if nCores > 1 && mDim * nDim >= 64 * 64 && parEff < 1.0
                  then baseCompTime * (1.0 / max 0.25 parEff - 1.0) * 0.35
                  else 0.0
          unrollPen uk =
            baseCompTime * (if uk == 1 then 0.08 else if uk == 2 then 0.02 else 0.0)
      addRowEq
        ( (tComp, -1.0)
            : [(w, regEff pair) | (pair, w) <- wReg]
            <> [(w, parBalancePen pair) | (pair, w) <- wMcNc]
            <> [(v, unrollPen uk) | (uk, v) <- ukVars]
        )
        0.0

      -- T_L1: Register-fill traffic from L1d = B*M*N*K*eb * (1/NR + 1/MR)
      tL1 <- addContVar 0.0 1.0e18 0.0
      let l1Scale = timeScale * (fromIntegral (bDim * mDim * nDim * kDim * eb) / bwL1)
      addRowEq
        ( (tL1, -1.0)
            : [(v, l1Scale / fromIntegral mr) | (mr, v) <- mrVars]
            <> [(v, l1Scale / fromIntegral nr) | (nr, v) <- nrVars]
        )
        0.0

      -- T_L2: Exact (NR, NC) A-panel reuse across JR + B-panel reads + C updates per KC strip
      tL2 <- addContVar 0.0 1.0e18 0.0
      let aBytes = fromIntegral (bDim * mDim * kDim * eb) :: Double
          bBytes = fromIntegral (bDim * kDim * nDim * eb) :: Double
          cBytes = fromIntegral (bDim * mDim * nDim * eb) :: Double
          l2Scale = timeScale / bwL2
      addRowEq
        ( (tL2, -1.0)
            : [(w, l2Scale * aBytes * fromIntegral (ceilDiv nc nr)) | ((nr, nc), w) <- wNNc]
            <> [(v, l2Scale * bBytes * fromIntegral (ceilDiv mDim mc)) | (mc, v) <- mcVars]
            <> [(v, l2Scale * 2.0 * cBytes * fromIntegral (ceilDiv kDim kc)) | (kc, v) <- kcVars]
        )
        0.0

      -- T_L3: B-panel reuse across IC + A-panel streaming + C updates
      tL3 <- addContVar 0.0 1.0e18 0.0
      let l3Scale = timeScale / bwL3
      addRowEq
        ( (tL3, -1.0)
            : [(v, l3Scale * aBytes * fromIntegral (ceilDiv nDim nc)) | (nc, v) <- ncVars]
            <> [(v, l3Scale * bBytes * fromIntegral (ceilDiv mDim mc)) | (mc, v) <- mcVars]
            <> [(v, l3Scale * 2.0 * cBytes * fromIntegral (ceilDiv kDim kc)) | (kc, v) <- kcVars]
        )
        0.0

      -- T_DRAM + Packing + Traversal Locality + Epilogue K-Split Staging
      tDram <- addContVar 0.0 1.0e18 0.0
      let dramScale = timeScale / bwDram
          -- Packing saves TLB/conflict misses when operand exceeds L1/4 and
          -- reuse (N/NR or M/MR) is high, or eliminates O(MNK) prologue re-evals.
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
          -- When a contraction has a fused epilogue and KC < K (nKcTiles > 1),
          -- BLIS must stage partial sums into a temporary cStage buffer (2x C
          -- traffic + extra panel allocation) and emit dual beta=0/beta=1 paths.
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
      addRowEq
        ( (tDram, -1.0)
            : [(v, dramScale * aBytes * fromIntegral (ceilDiv nDim nc)) | (nc, v) <- ncVars]
            <> [(v, dramScale * bBytes * fromIntegral (ceilDiv mDim mc) * 0.5) | (mc, v) <- mcVars]
            <> [(v, dramScale * (if bDim * mDim * nDim * eb > l3Cap then 2.0 * cBytes * fromIntegral (ceilDiv kDim kc) else 2.0 * cBytes) + kcSplitCost kc) | (kc, v) <- kcVars]
            <> [ (pA, packCostA - packBenefitA),
                 (pB, packCostB - packBenefitB)
               ]
            <> [(v, travDelta tr) | (tr, v) <- travVars]
            <> [ ( v,
                   if aBytes > bBytes
                     then if o == 1 then 0.0 else 0.03 * dramScale * aBytes
                     else if o == 0 then 0.0 else 0.03 * dramScale * bBytes
                 )
                 | (o, v) <- ordVars
               ]
        )
        (negate (packBenefitA + packBenefitB))

      -- Roofline Epigraph Objective: T_roof >= max(T_comp, T_L1, T_L2, T_L3, T_DRAM)
      -- plus small weighted sum tie-breaker (0.05) to prefer cleaner schedules.
      _tRoof <-
        emitRooflineMILP
          1.0
          ( RoofMax
              [ RoofLinear [(tComp, 1.0)] 0.0,
                RoofLinear [(tL1, 1.0)] 0.0,
                RoofLinear [(tL2, 1.0)] 0.0,
                RoofLinear [(tL3, 1.0)] 0.0,
                RoofLinear [(tDram, 1.0)] 0.0
              ]
          )
      _tMemTie <-
        emitRooflineMILP
          0.05
          (RoofLinear [(tComp, 1.0), (tL1, 1.0), (tL2, 1.0), (tL3, 1.0), (tDram, 1.0)] 0.0)

      -- Collect true binary decision variables for no-good cuts
      let binVars =
            concat
              [ [v | length mrVars > 1, (_, v) <- mrVars],
                [v | length nrVars > 1, (_, v) <- nrVars],
                [v | length mcVars > 1, (_, v) <- mcVars],
                [v | length kcVars > 1, (_, v) <- kcVars],
                [v | length ncVars > 1, (_, v) <- ncVars],
                [v | length ukVars > 1, (_, v) <- ukVars],
                [pA, pB],
                [v | length travVars > 1, (_, v) <- travVars],
                [v | length ordVars > 1, (_, v) <- ordVars]
              ]

      let handles =
            CPUContractHandles
              { cchMR = mrVars,
                cchNR = nrVars,
                cchMC = mcVars,
                cchKC = kcVars,
                cchNC = ncVars,
                cchUnrollK = ukVars,
                cchPackA = pA,
                cchPackB = pB,
                cchTrav = travVars,
                cchLoopOrd = ordVars,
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
          ordCode = pickOneHot sol (cchLoopOrd h)
          nCores = max 1 (cpuNumCores cpu)
          parAxes = if bDim >= nCores then [0] else [0, 1]
          grain = max 1 (ceilDiv (bDim * ceilDiv mDim mc) (max 1 (2 * nCores)))
          sched =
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
                ccsGrainSize = grain
              }
       in (cpuContractionToMicro sched)
            { cmsLoopOrder = if ordCode == 0 then [0, 2, 3, 1] else [0, 1, 3, 2],
              cmsVecAxis = if cchVecW h > 1 then Just 2 else Nothing,
              cmsUnroll = [(3, uk) | uk > 1],
              cmsParallelAxes = parAxes
            }

fallbackCPUContractionSchedule :: CPUProfile -> ContractionDims -> CPUMicroSchedule
fallbackCPUContractionSchedule cpu cd =
  let vecW = simdLanesCPU cpu (cdElemTag cd) (cdElemBytes cd)
      mr = min (max 1 (cdM cd)) (if cpuNumVecRegs cpu >= 32 then 12 else 6)
      nr = min (max 1 (cdN cd)) (max 1 (2 * vecW))
      kc = min (max 1 (cdK cd)) 128
      mc = min (max 1 (cdM cd)) 96
      nc = min (max 1 (cdN cd)) 256
      sched =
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
            ccsGrainSize = 1
          }
   in (cpuContractionToMicro sched)
        { cmsLoopOrder = [0, 2, 3, 1],
          cmsVecAxis = if vecW > 1 then Just 2 else Nothing,
          cmsUnroll = [(3, 4)],
          cmsParallelAxes = [0, 1]
        }

--------------------------------------------------------------------------------
-- 4. Phase-3 GPU Contraction (Register-Tiled / Double-Buf / WMMA) HiGHS MILP
--------------------------------------------------------------------------------

data GPUContractHandles s = GPUContractHandles
  { gchBX :: ![(Int, VarId s)],
    gchBY :: ![(Int, VarId s)],
    gchTM :: ![(Int, VarId s)],
    gchTN :: ![(Int, VarId s)],
    gchBKDB :: ![((Int, Bool), VarId s)],
    gchSplitK :: ![(Int, VarId s)],
    gchUseCpAsync :: !(VarId s),
    gchUseWMMA :: !(VarId s),
    gchWMMAShape :: !(Maybe WMMAShape),
    gchTrav :: ![(TileTraversalOrder, VarId s)]
  }

solvePhase3GPUContraction ::
  Phase3Config ->
  GPUProfile ->
  ContractionDims ->
  GPUMicroSchedule
solvePhase3GPUContraction cfg gpu cd =
  case solvePhase3GPUContractionTopK cfg gpu 1 cd of
    ((_, s) : _) -> s
    [] -> fallbackGPUContractionSchedule gpu cd

solvePhase3GPUContractionTopK ::
  Phase3Config ->
  GPUProfile ->
  Int ->
  ContractionDims ->
  [(Double, GPUMicroSchedule)]
solvePhase3GPUContractionTopK cfg gpu maxK cd =
  let res = solveTopKLoop (p3SolverConfig cfg) maxK build decode
   in if null res then [(0.0, fallbackGPUContractionSchedule gpu cd)] else res
  where
    bDim = max 1 (cdBatch cd)
    mDim = max 1 (cdM cd)
    nDim = max 1 (cdN cd)
    kDim = max 1 (cdK cd)
    eb = max 1 (cdElemBytes cd)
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
      if cdElemTag cd `elem` ["f64", "cf64", "c64"]
        then max 1.0e8 (gpuPeakFlopsDouble gpu)
        else max 1.0e9 (gpuPeakFP32Flops gpu)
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
    -- Only enable Split-K when M*N truly starves SMs (< numSMs/2 CTAs) and K is
    -- large enough to amortize atomic reduction + 2nd launch, without displacing
    -- warp-tiled 128x128 FP32 GEMM on well-populated matrices.
    estCtaTile = if cdElemTag cd == "f32" && mDim >= 64 && nDim >= 64 then 128 else 64
    estGridCtas = bDim * ceilDiv mDim estCtaTile * ceilDiv nDim estCtaTile
    splitKCands =
      if cdIsStandardSR cd
        && (cdElemTag cd == "f32" || cdElemTag cd == "f64")
        && kDim >= 512
        && estGridCtas < max 2 (numSMs `div` 2)
        then [1, 2, 4]
        else [1]
    travCands = [TravRowMajor, TravMortonZ, TravHilbert]

    -- Bank-conflict padding in elements (e.g. 4 bytes / eb or 1..4 elems)
    smemPad = if eb <= 2 then 8 else if eb == 4 then 1 else 1
    timeScale = 1.0e9 :: Double
    totalFlops = 2.0 * fromIntegral bDim * fromIntegral mDim * fromIntegral nDim * fromIntegral kDim

    build :: MILPBuilder s (GPUContractHandles s, [VarId s])
    build = do
      bxVars <- addOneHot 1 bxCands
      byVars <- addOneHot 2 byCands
      tmVars <- addOneHot (min 1 (length tmCands - 1)) tmCands
      tnVars <- addOneHot (min 1 (length tnCands - 1)) tnCands
      bkdbVars <- addOneHot 0 bkdbCands
      skVars <- addOneHot 0 splitKCands
      travVars <- addOneHot 0 travCands

      useCpAsync <-
        if gpuSupportsCpAsync gpu
          then addBinaryVar 0.0
          else addContVar 0.0 0.0 0.0
      useWMMA <-
        case mWmma of
          Just _ -> do
            v <- addBinaryVar 0.0
            setVarHint v 1.0
            pure v
          Nothing -> addContVar 0.0 0.0 0.0

      -- Exact bilinear pairings (zero extra binaries!)
      wThr <- addBilinearPairing bxVars byVars
      wM <- addBilinearPairing byVars tmVars -- BM = BY * TM
      wN <- addBilinearPairing bxVars tnVars -- BN = BX * TN
      wReg <- addBilinearPairing tmVars tnVars -- regs/thread = TM*TN + TM + TN + 16
      -- Pair (BM_pair, BK_db), (BN_pair, BK_db), and (BM/BN, SplitK) for exact smem & SM wave fill
      wMBK <- addBilinearPairing wM bkdbVars
      wNBK <- addBilinearPairing wN bkdbVars
      wMsk <- addBilinearPairing wM skVars
      wNsk <- addBilinearPairing wN skVars

      -- Constraint 1: Threads per CTA in [32, maxThrBlk]
      addRowGe [(w, fromIntegral (bx * by)) | ((bx, by), w) <- wThr] 32.0
      addRowLe [(w, fromIntegral (bx * by)) | ((bx, by), w) <- wThr] (fromIntegral maxThrBlk)

      -- Constraint 2: Exact 32-bit GPU registers per thread <= maxRegsThr
      -- (Double uses 2 32-bit regs/elem, Complex Double uses 4).
      let regsPerElem = max 1 (eb `div` 4)
          regsPerThr (tm, tn) = fromIntegral (regsPerElem * (tm * tn + tm + tn) + 16) :: Double
      addRowLe [(w, regsPerThr pair) | (pair, w) <- wReg] (fromIntegral maxRegsThr)

      -- Constraint 3: Exact total shared memory per CTA (smemA + smemB) <= gpuSmemPerBlockBytes
      let smemA ((by, tm), (bk, db)) =
            let bm = by * tm
                stages = if db then 2 else 1
             in fromIntegral (stages * bm * (bk + smemPad) * eb) :: Double
          smemB ((bx, tn), (bk, db)) =
            let bn = bx * tn
                stages = if db then 2 else 1
             in fromIntegral (stages * bk * (bn + smemPad) * eb) :: Double
      smemTotal <- addContVar 0.0 (fromIntegral smemLimit) 0.0
      addRowEq
        ((smemTotal, -1.0) : [(w, smemA p) | (p, w) <- wMBK] <> [(w, smemB p) | (p, w) <- wNBK])
        0.0
      -- Exact occupancy slack over total (smemA + smemB) exceeding smemPerSM / 2
      smemOverHalf <- addContVar 0.0 (fromIntegral (2 * smemLimit)) 0.0
      addRowGe [(smemOverHalf, 1.0), (smemTotal, -2.0)] (negate (fromIntegral smemPerSM))

      -- Constraint 4: cp.async requires double buffering
      let dbVars = [v | ((_, True), v) <- bkdbVars]
      addRowLe ((useCpAsync, 1.0) : [(v, -1.0) | v <- dbVars]) 0.0

      -- Constraint 5: WMMA tile minimum size AND exact warp-tile divisibility
      case mWmma of
        Nothing -> pure ()
        Just ws -> do
          let wm = max 1 (wmmaM ws)
              wn = max 1 (wmmaN ws)
              wk = max 1 (wmmaK ws)
          addRowGe
            ([(w, fromIntegral (by * tm)) | ((by, tm), w) <- wM] <> [(useWMMA, negate (fromIntegral wm))])
            0.0
          addRowGe
            ([(w, fromIntegral (bx * tn)) | ((bx, tn), w) <- wN] <> [(useWMMA, negate (fromIntegral wn))])
            0.0
          addRowGe
            ([(v, fromIntegral bk) | ((bk, _), v) <- bkdbVars] <> [(useWMMA, negate (fromIntegral wk))])
            0.0
          -- Divisibility cuts: forbid non-divisible (BM, BN, BK) when useWMMA == 1
          let badM = [(w, 1.0) | ((by, tm), w) <- wM, (by * tm) `mod` wm /= 0]
              badN = [(w, 1.0) | ((bx, tn), w) <- wN, (bx * tn) `mod` wn /= 0]
              badK = [(v, 1.0) | ((bk, _), v) <- bkdbVars, bk `mod` wk /= 0]
          when (not (null badM)) $ addRowLe ((useWMMA, 1.0) : badM) 1.0
          when (not (null badN)) $ addRowLe ((useWMMA, 1.0) : badN) 1.0
          when (not (null badK)) $ addRowLe ((useWMMA, 1.0) : badK) 1.0

      -- Roofline Component 1: Compute time (standard vs Tensor Core + SM wave quantization!)
      let baseStdComp = timeScale * (totalFlops / peakFp)
          wmmaSaving =
            case mWmma of
              Nothing -> 0.0
              Just _ -> timeScale * (totalFlops / peakFp - totalFlops / peakTensor)
          -- Penalize excessive register pressure per thread (lowers occupancy)
          regOccPen (tm, tn) =
            let r = regsPerElem * (tm * tn + tm + tn) + 16
                occFactor = min 1.0 (fromIntegral regsPerSM / fromIntegral (max 1 (r * 256 * 2)))
             in baseStdComp * (1.0 / max 0.25 occFactor - 1.0) * 0.25
          -- Penalize small thread counts (< 128 threads/CTA) that starve warp schedulers
          thrPen (bx, by) =
            let t = bx * by
             in if t < 64
                  then baseStdComp * 0.6
                  else if t < 128 then baseStdComp * 0.15 else 0.0
          -- SM wave-quantization & under-population penalty coupled to (BM, BN, SplitK):
          -- when Split-K is active (large K, small M*N), strongly reward filling idle SMs
          -- without overriding Tensor Core WMMA selection on tiny K < 256 matmuls.
          estNTiles = max 1 (ceilDiv nDim 32)
          estMTiles = max 1 (ceilDiv mDim 32)
          minSmFill = 1.0 / fromIntegral (max 1 numSMs)
          hasSplitK = length splitKCands > 1
          wavePenM ((by, tm), sk) =
            if not hasSplitK
              then 0.0
              else
                let ctas = bDim * ceilDiv mDim (by * tm) * estNTiles * sk
                    smFill = min 1.0 (fromIntegral ctas / fromIntegral numSMs)
                 in baseStdComp * (1.0 / max minSmFill smFill - 1.0) * 0.5
          wavePenN ((bx, tn), sk) =
            if not hasSplitK
              then 0.0
              else
                let ctas = bDim * estMTiles * ceilDiv nDim (bx * tn) * sk
                    smFill = min 1.0 (fromIntegral ctas / fromIntegral numSMs)
                 in baseStdComp * (1.0 / max minSmFill smFill - 1.0) * 0.5
      tComp <-
        emitRooflineMILP
          0.0
          ( RoofLinear
              ( (useWMMA, negate wmmaSaving)
                  : [(w, regOccPen p) | (p, w) <- wReg]
                  <> [(w, thrPen p) | (p, w) <- wThr]
                  <> [(w, wavePenM p) | (p, w) <- wMsk]
                  <> [(w, wavePenN p) | (p, w) <- wNsk]
              )
              baseStdComp
          )

      -- Roofline Component 2: Shared-memory read traffic = B*M*N*K*eb * (1/TM + 1/TN)
      tSmem <- addContVar 0.0 1.0e18 0.0
      let smemScale = timeScale * (fromIntegral (bDim * mDim * nDim * kDim * eb) / bwSmem)
      addRowEq
        ( (tSmem, -1.0)
            : [(v, smemScale / fromIntegral tm) | (tm, v) <- tmVars]
            <> [(v, smemScale / fromIntegral tn) | (tn, v) <- tnVars]
        )
        0.0

      -- Roofline Component 3: HBM traffic + double-buffer/cp.async latency hiding + total-smem occupancy
      let aBytes = fromIntegral (bDim * mDim * kDim * eb) :: Double
          bBytes = fromIntegral (bDim * kDim * nDim * eb) :: Double
          cBytes = fromIntegral (bDim * mDim * nDim * eb) :: Double
          hbmScale = timeScale / bwHbm
          baseHbmIo = hbmScale * (aBytes + bBytes)
          l2Big = aBytes + bBytes > fromIntegral (gpuL2Bytes gpu)
          travPen tr = case tr of
            TravRowMajor -> if l2Big then 0.05 * baseHbmIo else 0.0
            TravMortonZ -> if l2Big then 0.0 else 0.01 * baseHbmIo
            TravHilbert -> if l2Big then 0.005 * baseHbmIo else 0.02 * baseHbmIo
            TravWavefront -> 0.06 * baseHbmIo
          -- Double buffering & cp.async hide HBM memory latency directly on tHbm
          pipeHbmBonus (_, db) = if db then negate (0.08 * baseHbmIo) else 0.0
          cpAsyncHbmBonus = if gpuSupportsCpAsync gpu then negate (0.06 * baseHbmIo) else 0.0
          smemOccSlope = 0.08 * baseHbmIo / fromIntegral (max 1 smemPerSM)
      tHbm <-
        emitRooflineMILP
          0.0
          ( RoofLinear
              ( (useCpAsync, cpAsyncHbmBonus)
                  : (smemOverHalf, smemOccSlope)
                  : [(w, hbmScale * aBytes * fromIntegral (ceilDiv nDim (bx * tn))) | ((bx, tn), w) <- wN]
                  <> [(w, hbmScale * bBytes * fromIntegral (ceilDiv mDim (by * tm))) | ((by, tm), w) <- wM]
                  <> [(v, hbmScale * 2.0 * cBytes * fromIntegral sk) | (sk, v) <- skVars]
                  <> [(v, travPen tr) | (tr, v) <- travVars]
                  <> [(v, pipeHbmBonus p) | (p, v) <- bkdbVars]
              )
              0.0
          )

      -- Roofline Epigraph Objective
      _tRoof <-
        emitRooflineMILP
          1.0
          ( RoofMax
              [ RoofLinear [(tComp, 1.0)] 0.0,
                RoofLinear [(tSmem, 1.0)] 0.0,
                RoofLinear [(tHbm, 1.0)] 0.0
              ]
          )
      _tTie <-
        emitRooflineMILP
          0.05
          (RoofLinear [(tComp, 1.0), (tSmem, 1.0), (tHbm, 1.0)] 0.0)

      let binVars =
            concat
              [ [v | length bxVars > 1, (_, v) <- bxVars],
                [v | length byVars > 1, (_, v) <- byVars],
                [v | length tmVars > 1, (_, v) <- tmVars],
                [v | length tnVars > 1, (_, v) <- tnVars],
                [v | length bkdbVars > 1, (_, v) <- bkdbVars],
                [v | length skVars > 1, (_, v) <- skVars],
                [useCpAsync | gpuSupportsCpAsync gpu],
                [useWMMA | Just _ <- [mWmma]],
                [v | length travVars > 1, (_, v) <- travVars]
              ]

      let handles =
            GPUContractHandles
              { gchBX = bxVars,
                gchBY = byVars,
                gchTM = tmVars,
                gchTN = tnVars,
                gchBKDB = bkdbVars,
                gchSplitK = skVars,
                gchUseCpAsync = useCpAsync,
                gchUseWMMA = useWMMA,
                gchWMMAShape = mWmma,
                gchTrav = travVars
              }
      pure (handles, binVars)

    decode :: GPUContractHandles s -> MILPSolution s -> GPUMicroSchedule
    decode h sol =
      let bx = pickOneHot sol (gchBX h)
          by = pickOneHot sol (gchBY h)
          tm = pickOneHot sol (gchTM h)
          tn = pickOneHot sol (gchTN h)
          (bk, db) = pickOneHot sol (gchBKDB h)
          sk = pickOneHot sol (gchSplitK h)
          cpA = gpuSupportsCpAsync gpu && varBool sol (gchUseCpAsync h)
          wmmaUsed = if varBool sol (gchUseWMMA h) then gchWMMAShape h else Nothing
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
                gcsSplitK = sk,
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

fallbackGPUContractionSchedule :: GPUProfile -> ContractionDims -> GPUMicroSchedule
fallbackGPUContractionSchedule gpu cd =
  gpuContractionToMicro
    GPUContractionSched
      { gcsBM = 64,
        gcsBN = 64,
        gcsBK = 16,
        gcsTM = 4,
        gcsTN = 4,
        gcsBlockDims = (16, 16, 1),
        gcsSplitK = 1,
        gcsUseShared = True,
        gcsSmemPad = 1,
        gcsDoubleBuffer = False,
        gcsUseCpAsync = False,
        gcsUseWMMA = eligibleWMMAShape gpu PrecisionRelaxedAssoc cd,
        gcsVecLoadWidth = if cdElemBytes cd == 4 then 4 else 1,
        gcsUnrollK = 8,
        gcsMinBlocksPerSM = 2,
        gcsTraversal = TravRowMajor
      }

--------------------------------------------------------------------------------
-- 5. Phase-3 CPU & GPU Elementwise / Transpose / Stencil / Reduction Evaluators
--------------------------------------------------------------------------------

solvePhase3CPUElementwise ::
  Phase3Config ->
  CPUProfile ->
  ElementwiseProfile ->
  CPUMicroSchedule
solvePhase3CPUElementwise cfg cpu ep =
  case solvePhase3CPUElementwiseTopK cfg cpu 1 ep of
    ((_, s) : _) -> s
    [] -> defaultCPUMicroSchedule (max 1 (length (epDims ep)))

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
    eb = max 1 (epElemBytes ep)
    maxSimd = simdLanesCPU cpu (epElemTag ep) eb
    canSimd =
      maxSimd > 1
        && p3Precision cfg /= PrecisionIEEE
        && innerDim >= maxSimd
        && not (epHasTranspose ep && rank < 2)
    vecCands = if canSimd then nub [1, maxSimd] else [1]
    l1Cap = max 4096 (clSizeBytes (cpuL1d cpu))
    tileCands =
      if epHasTranspose ep && rank >= 2
        then pruneTileCands (min (dims !! (rank - 2)) innerDim) [8, 16, 32, 64]
        else
          if epHasStencil ep && rank >= 1
            then pruneTileCands innerDim [64, 128, 256, 512]
            else [0]
    -- Never unroll loops containing inner loops (EReduce / STWhile / STFor) or
    -- heavy high-FLOP bodies, as outer unrolling bloats icache & register spills.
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

    -- L1d capacity constraint for 2D transpose tiles: 2 * T * T * eb <= 0.75 * L1
    l1TileBudget =
      if epHasTranspose ep && rank >= 2 && any (> 0) tileCands
        then
          let minNeed = fromIntegral (2 * minimum (filter (> 0) tileCands) ^ (2 :: Int) * eb) :: Double
           in max minNeed (0.75 * fromIntegral l1Cap)
        else 1.0e18
    tileFeasible t =
      not (epHasTranspose ep && rank >= 2 && any (> 0) tileCands)
        || fromIntegral (2 * t * t * eb) <= l1TileBudget + 1.0e-6

    workBytes = totalElems * eb * max 1 (epNumLoads ep + epNumStores ep)
    effBw =
      let baseBw = max 1.0e9 (cpuEffectiveBandwidth cpu workBytes)
       in if epHasTranspose ep
            then baseBw * hardwareTransposeBwRatio (HWProfileCPU cpu)
            else baseBw
    peakFlops = max 1.0e9 (if eb <= 4 then cpuPeakFlopsFloat cpu else cpuPeakFlopsDouble cpu)
    baseMemNs = 1.0e9 * fromIntegral workBytes / effBw
    baseCompNs = 1.0e9 * (fromIntegral totalElems * max 1.0 (epFlopsPerElem ep)) / peakFlops
    tileCost t
      | t <= 0 = 0.0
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

    mkSched t u vw tr =
      ( cpuElementwiseToMicro
          CPUElementwiseSched
            { cesLoopOrder = [0 .. rank - 1],
              cesTileL2 = [],
              cesTileL1 = if t > 0 then [t, t] else [],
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

    -- Exact enumeration over the tiny (<= 48-element) discrete elementwise
    -- schedule space: mathematically identical global optimum to the MILP with
    -- zero C++ HiGHS solver setup overhead across large multi-cluster DAGs.
    feasibleCands =
      [ (baseMemNs + tileCost t + vecCost vw + unrollCost u + travCost tr, mkSched t u vw tr)
        | t <- tileCands,
          tileFeasible t,
          u <- unrollCands,
          vw <- vecCands,
          tr <- travCands
      ]

solvePhase3GPUElementwise ::
  Phase3Config ->
  GPUProfile ->
  ElementwiseProfile ->
  GPUMicroSchedule
solvePhase3GPUElementwise cfg gpu ep =
  case solvePhase3GPUElementwiseTopK cfg gpu 1 ep of
    ((_, s) : _) -> s
    [] -> defaultGPUMicroSchedule

solvePhase3GPUElementwiseTopK ::
  Phase3Config ->
  GPUProfile ->
  Int ->
  ElementwiseProfile ->
  [(Double, GPUMicroSchedule)]
solvePhase3GPUElementwiseTopK _cfg gpu maxK ep =
  let res = take (max 1 maxK) (sortOn fst feasibleCands)
   in if null res then [(0.0, defaultGPUMicroSchedule)] else res
  where
    dims = if null (epDims ep) then [1] else epDims ep
    rank = length dims
    totalElems = max 1 (product dims)
    eb = max 1 (epElemBytes ep)
    isTransp = epHasTranspose ep && rank >= 2
    maxBlk = min 1024 (max 64 (gpuMaxThreadsPerBlock gpu))
    blkCands =
      if isTransp
        then [16, 32]
        else filter (<= maxBlk) (if totalElems >= 256 then [128, 256, 512] else [64, 128, 256])
    maxVec =
      if isTransp || epHasInnerReduce ep
        then 1
        else
          if eb == 4 && totalElems >= 4
            then 4
            else if eb == 8 && totalElems >= 2 then 2 else 1
    vecCands = nub [1, maxVec]
    tileCands = if isTransp then [16, 32] else [0]
    travCands = if isTransp && totalElems >= 16384 then [TravRowMajor, TravMortonZ] else [TravRowMajor]

    tileFeasible t =
      not isTransp || t * (t + 1) * eb <= gpuSmemPerBlockBytes gpu

    workBytes = totalElems * eb * max 1 (epNumLoads ep + epNumStores ep)
    effBw = max 1.0e9 (gpuEffectiveBandwidth gpu workBytes)
    baseNs = 1.0e9 * fromIntegral workBytes / effBw
    blkCost b =
      let nBlks = ceilDiv totalElems (if isTransp then b * b else b)
          smFill = min 1.0 (fromIntegral nBlks / fromIntegral (max 1 (gpuNumSMs gpu)))
          occPen = if b == 256 || b == 32 then 0.0 else 0.05
       in baseNs * (1.0 / max 0.25 smFill - 1.0 + occPen)
    vecCost vw = baseNs * (0.12 / fromIntegral (max 1 vw))
    tileCost t =
      if isTransp
        then baseNs * (if t >= 32 then 0.0 else 0.15)
        else 0.0
    travCost tr = case tr of
      TravMortonZ -> 0.0
      _ -> 0.02 * baseNs

    mkSched b vw t tr =
      let blkDims = if isTransp then (t, min 8 t, 1) else (b, 1, 1)
          threads = let (x, y, z) = blkDims in max 1 (x * y * z)
          minBlks = max 1 (min (gpuMaxBlocksPerSM gpu) (gpuMaxThreadsPerSM gpu `div` threads))
       in ( gpuElementwiseToMicro
              GPUElementwiseSched
                { gesGridTile = if isTransp then [t, t] else [],
                  gesBlockDims = blkDims,
                  gesThreadTile = if isTransp then [max 1 (t `div` min 8 t), 1] else [vw],
                  gesUseShared = isTransp || epHasStencil ep,
                  gesSmemPad = if isTransp then 1 else 0,
                  gesVecLoadWidth = vw,
                  gesMinBlocksPerSM = minBlks,
                  gesTraversal = tr
                }
          )
            { gmsUnrollK = if not (epHasInnerReduce ep) && totalElems >= 64 then 4 else 1
            }

    feasibleCands =
      [ (baseNs + blkCost b + vecCost vw + tileCost t + travCost tr, mkSched b vw t tr)
        | b <- blkCands,
          vw <- vecCands,
          t <- tileCands,
          tileFeasible t,
          tr <- travCands
      ]

--------------------------------------------------------------------------------
-- 6. Cluster Feature Extraction & Top-Level Phase-3 Entry Points
--------------------------------------------------------------------------------

-- | Extract the flat logical dimensions of a shape descriptor.
sixDimsLocal :: DimEnv -> SIx i -> [Int]
sixDimsLocal dEnv = \case
  SIxUnit -> []
  SIxFin p -> [sixEvalSize dEnv (SIxFin p)]
  SIxDyn p -> [sixEvalSize dEnv (SIxDyn p)]
  SIxProd a b -> sixDimsLocal dEnv a <> sixDimsLocal dEnv b
  SIxSum a b -> [sixEvalSize dEnv a + sixEvalSize dEnv b]
  SIxTagged _ s -> sixDimsLocal dEnv s

-- | Extract root contraction dimensions @(B, M, N, K)@ from a 'ClusterContract'.
extractRootContractionDims :: DimEnv -> FusedCluster -> Maybe ContractionDims
extractRootContractionDims dEnv = \case
  ClusterContract
    { ccSemiring = SomeSemiring (_ :: Proxy sr),
      ccSpec = (spec :: ContractSpec VoidS i a),
      ccTree = tree,
      ccElemBytes = eb,
      ccLeafPrologues = prols,
      ccPostBindings = postBs
    } ->
      let hg = fromContractSpec dEnv spec
          verts = hgVerts hg
          dimOf ls = product [max 1 (IM.findWithDefault 1 v verts) | v <- ls]
          isStd = isJust (eqT @sr @StandardSR)
          eTag = scalarName (Proxy @a)
       in case findLargestBinary tree of
            Nothing -> Nothing
            Just meta ->
              Just
                ContractionDims
                  { cdBatch = dimOf (bsBatch meta),
                    cdM = dimOf (bsM meta),
                    cdN = dimOf (bsN meta),
                    cdK = dimOf (bsK meta),
                    cdElemBytes = eb,
                    cdElemTag = eTag,
                    cdIsStandardSR = isStd,
                    cdHasPrologue = not (IM.null prols),
                    cdHasEpilogue = not (null postBs)
                  }
  _ -> Nothing
  where
    findLargestBinary :: ContractionTree -> Maybe BinaryStepMeta
    findLargestBinary (CLeaf _ _) = Nothing
    findLargestBinary (CBinary meta l r) =
      let cands = meta : mapMaybe findLargestBinary [l, r]
       in case sortOn (negate . length . bsK) cands of
            (best : _) -> Just best
            [] -> Nothing

-- | Extract per-step contraction dimensions @(stepId, ContractionDims)@ for
-- every 'CBinary' node in a 'ClusterContract''s 'ContractionTree', using the
-- exact post-order step numbering shared by 'planContractScratch',
-- 'lowerContractTreeCPU', 'lowerContractClusterCPU', 'launchContractTreeCUDA',
-- and 'launchContractClusterCUDA'.
extractAllContractionDims :: DimEnv -> FusedCluster -> [(Int, ContractionDims)]
extractAllContractionDims dEnv = \case
  ClusterContract
    { ccSemiring = SomeSemiring (_ :: Proxy sr),
      ccSpec = (spec :: ContractSpec VoidS i a),
      ccTree = tree,
      ccElemBytes = eb,
      ccLeafPrologues = prols,
      ccPostBindings = postBs
    } ->
      let hg = fromContractSpec dEnv spec
          verts = hgVerts hg
          dimOf ls = product [max 1 (IM.findWithDefault 1 v verts) | v <- ls]
          isStd = isJust (eqT @sr @StandardSR)
          eTag = scalarName (Proxy @a)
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
                      cdElemBytes = eb,
                      cdElemTag = eTag,
                      cdIsStandardSR = isStd,
                      cdHasPrologue = hasProl l || hasProl r,
                      cdHasEpilogue = isRoot && not (null postBs)
                    }
             in (ls <> rs <> [(st2, cd)], st2 + 1)
       in fst (collect True 0 tree)
  _ -> []

-- | Inspect a 'ClusterFor' to characterize its access pattern (transpose,
-- inner reduction, stencil, flops\/elem, load\/store counts).
extractElementwiseProfile :: DimEnv -> FusedCluster -> Maybe ElementwiseProfile
extractElementwiseProfile dEnv = \case
  ClusterFor {cfShape = sh, cfBindings = bs} ->
    let dims = sixDimsLocal dEnv sh
        (eb, eTag) = case bs of
          (SomeClusterBinding {cbElemBytes = b, cbExpr = (_ :: RawExpr l a)} : _) ->
            (b, scalarName (Proxy @a))
          [] -> (8, "f64")
        stats = mconcat [scanExpr ex | SomeClusterBinding {cbExpr = ex} <- bs]
        trueFlops = sum [exprComputeCost dEnv ex | SomeClusterBinding {cbExpr = ex} <- bs]
        nStores = length [() | b <- bs, cbManifest b]
     in Just
          ElementwiseProfile
            { epDims = if null dims then [1] else dims,
              epElemBytes = eb,
              epElemTag = eTag,
              epFlopsPerElem = max 1.0 trueFlops,
              epNumLoads = max 1 (esLoads stats),
              epNumStores = max 1 nStores,
              epHasTranspose = esTranspose stats,
              epHasInnerReduce = esReduce stats,
              epHasStencil = esStencil stats
            }
  ClusterAssocScan {casShape = sh, casElemBytes = eb, casPreBindings = preBs, casPostBindings = postBs} ->
    let dims = sixDimsLocal dEnv sh
        preFlops = sum [exprComputeCost dEnv ex | SomeClusterBinding {cbExpr = ex} <- preBs]
        postFlops = sum [exprComputeCost dEnv ex | SomeClusterBinding {cbExpr = ex} <- postBs]
     in Just
          ElementwiseProfile
            { epDims = if null dims then [1] else dims,
              epElemBytes = eb,
              epElemTag = if eb == 4 then "f32" else "f64",
              epFlopsPerElem = max 2.0 (2.0 + preFlops + postFlops),
              epNumLoads = 2,
              epNumStores = 2,
              epHasTranspose = False,
              epHasInnerReduce = True,
              epHasStencil = False
            }
  _ -> Nothing

data ExprStats = ExprStats
  { esLoads :: !Int,
    esTranspose :: !Bool,
    esReduce :: !Bool,
    esStencil :: !Bool
  }

instance Semigroup ExprStats where
  ExprStats l1 t1 r1 s1 <> ExprStats l2 t2 r2 s2 =
    ExprStats (l1 + l2) (t1 || t2) (r1 || r2) (s1 || s2)

instance Monoid ExprStats where
  mempty = ExprStats 0 False False False

scanExpr :: RawExpr n a -> ExprStats
scanExpr = runGaloisId . runMemoDagExpr id scanStatsAlg ()
  where
    scanStatsAlg =
      DagFoldAlg
        { dfNode = \_ () _ -> pure mempty,
          dfExpr = \rec () -> \case
            EUnOp _ _ x -> recExpr rec () x
            EBinOp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ECmp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ESelect _ c t f -> (\a b d -> a <> b <> d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
            EIf _ c t f -> (\a b d -> a <> b <> d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
            ELet _ _ r b -> (<>) <$> recExpr rec () r <*> recExpr rec () b
            ECast _ x -> recExpr rec () x
            ERealPart _ x -> recExpr rec () x
            EImagPart _ x -> recExpr rec () x
            EMkComplex _ r i -> (<>) <$> recExpr rec () r <*> recExpr rec () i
            EIndex _ _ ix -> (ExprStats 1 (ixHasSwap ix) False (ixHasStencilOffset ix) <>) <$> recIx rec () ix
            EReduce _ _ _ _ b -> (ExprStats 0 False True False <>) <$> recExpr rec () b
            ERunSTScalar _ (STProgram stms (RawExprS res)) ->
              (ExprStats 0 False (any stHasLoop stms) False <>) <$> recExpr rec () res
            EScalarPrim _ _ args -> goHArgs rec args
            EAnnotate _ _ x -> recExpr rec () x
            EGuardedAffine _ _ ix _ b ->
              (\a d -> ExprStats 0 False False True <> a <> d) <$> recIx rec () ix <*> recExpr rec () b
            _ -> pure mempty,
          dfIx = \rec () -> \case
            RIxPair a b -> (<>) <$> recIx rec () a <*> recIx rec () b
            RIxFst p -> recIx rec () p
            RIxSnd p -> recIx rec () p
            RIxInL _ a -> recIx rec () a
            RIxInR _ b -> recIx rec () b
            RIxTag _ a -> recIx rec () a
            RIxUntag a -> recIx rec () a
            RIxApplyIso _ a -> recIx rec () a
            RIxApplyPrism _ a -> recIx rec () a
            RIxFromOrd _ e -> recExpr rec () e
            _ -> pure mempty
        }
    goHArgs :: forall s m n0 ts. (Applicative m) => DagRec s () ExprStats m -> HExprArgs n0 ts -> m ExprStats
    goHArgs _ HANil = pure mempty
    goHArgs rec (HACons e rest) = (<>) <$> recExpr rec () e <*> goHArgs rec rest
    stHasLoop :: STStmt m -> Bool
    stHasLoop = \case
      STFor {} -> True
      STWhile {} -> True
      STParFor {} -> True
      STReduce {} -> True
      STWhen _ b -> any stHasLoop b
      _ -> False

ixHasSwap :: RawIx n k -> Bool
ixHasSwap = \case
  RIxApplyIso iso inner -> isoHasSwap iso || ixHasSwap inner
  RIxPair a b -> (ixMentionsSnd a && ixMentionsFst b) || ixHasSwap a || ixHasSwap b
  RIxFst p -> ixHasSwap p
  RIxSnd p -> ixHasSwap p
  RIxApplyPrism _ a -> ixHasSwap a
  _ -> False
  where
    ixMentionsFst :: RawIx m k' -> Bool
    ixMentionsFst = \case
      RIxFst _ -> True
      RIxPair a b -> ixMentionsFst a || ixMentionsFst b
      RIxTag _ a -> ixMentionsFst a
      RIxUntag a -> ixMentionsFst a
      RIxApplyIso _ a -> ixMentionsFst a
      RIxApplyPrism _ a -> ixMentionsFst a
      _ -> False
    ixMentionsSnd :: RawIx m k' -> Bool
    ixMentionsSnd = \case
      RIxSnd _ -> True
      RIxPair a b -> ixMentionsSnd a || ixMentionsSnd b
      RIxTag _ a -> ixMentionsSnd a
      RIxUntag a -> ixMentionsSnd a
      RIxApplyIso _ a -> ixMentionsSnd a
      RIxApplyPrism _ a -> ixMentionsSnd a
      _ -> False

ixHasStencilOffset :: RawIx n k -> Bool
ixHasStencilOffset = \case
  RIxApplyIso (IsoShift {}) _ -> True
  RIxFromOrd _ _ -> True
  RIxPair a b -> ixHasStencilOffset a || ixHasStencilOffset b
  RIxFst p -> ixHasStencilOffset p
  RIxSnd p -> ixHasStencilOffset p
  RIxTag _ a -> ixHasStencilOffset a
  RIxUntag a -> ixHasStencilOffset a
  RIxApplyIso _ a -> ixHasStencilOffset a
  RIxApplyPrism _ a -> ixHasStencilOffset a
  _ -> False

isoHasSwap :: IxIso i j -> Bool
isoHasSwap = \case
  IsoSwap _ _ -> True
  IsoComp a b -> isoHasSwap a || isoHasSwap b
  IsoProd a b -> isoHasSwap a || isoHasSwap b
  IsoSum a b -> isoHasSwap a || isoHasSwap b
  _ -> False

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

-- | Generate up to @k@ distinct, top-ranked Phase-3 schedules for a fused
-- cluster using exact HiGHS binary no-good cuts (consumed by "Janus.Tensor.Bench").
solvePhase3TopK ::
  Phase3Config ->
  DimEnv ->
  Int ->
  FusedCluster ->
  [(Double, ClusterSchedule)]
solvePhase3TopK cfg dEnv maxK cl =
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
    ClusterFor {} ->
      solveElemCluster
    ClusterAssocScan {} ->
      solveElemCluster
    _ -> [(0.0, ClusterScheduleDefault)]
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
-- the target 'HardwareProfile' (L1d cache capacity and SIMD width on CPU;
-- per-block shared-memory capacity and warp width on GPU), clamped cleanly to
-- @[16, 64]@ (and @<= n@ when @n > 0@).
solvePhase3LinalgBlockSize ::
  HardwareProfile ->
  Int -> -- ^ Matrix dimension @n@ (0 if dynamic\/unconstrained)
  Int -> -- ^ Element size in bytes (e.g., 4 for Float, 8 for Double, 16 for Complex Double)
  Int
solvePhase3LinalgBlockSize hw n elemBytes =
  let eb = max 4 elemBytes
      rawNb = case hw of
        HWProfileCPU cpu ->
          let l1Bytes = max 16384 (clSizeBytes (cpuL1d cpu))
              -- Target 3 panel tiles fitting in ~60% of L1d: 3 * nb^2 * eb <= 0.6 * l1Bytes
              budgetElems = max 256 ((l1Bytes * 3) `div` (5 * 3 * eb))
              nbCache = floor (sqrt (fromIntegral budgetElems :: Double))
              alignW = max 8 (cpuSimdBytes cpu `div` min 8 eb)
           in (nbCache `div` alignW) * alignW
        HWProfileGPU gpu ->
          let smemBytes = max 16384 (gpuSmemPerBlockBytes gpu)
              -- Target 2 panel tiles fitting in 50% of block shared memory, aligned to half-warp (16)
              budgetElems = max 256 (smemBytes `div` (4 * eb))
              nbSmem = floor (sqrt (fromIntegral budgetElems :: Double))
           in (nbSmem `div` 16) * 16
      clamped = max 16 (min 64 rawNb)
   in if n <= 0 then clamped else max 1 (min n clamped)
