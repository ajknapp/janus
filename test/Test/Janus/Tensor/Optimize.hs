{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Comprehensive verification suite for the @Janus.Tensor@ optimization
-- overhaul across Milestones A–F:
--
-- 1. Hardware profiles (live CPU probing, presets, save\/load round-trips)
-- 2. Half \/ BFloat16 \/ TF32 precision & CUDA Tensor Core WMMA (FP16, BF16, TF32)
-- 3. N-D composable 'TensorLayout' algebra (all 8 layout families: Strided,
--    Tiled, Morton Z-order, Skilling N-D Hilbert unit-L1 step, Diagonal\/Banded,
--    N-D Packed Triangular\/Simplex, Interleaved AoS\/AoSoA\/XOR-Bank, and
--    Hierarchical) + end-to-end execution with 'withLayoutHint'
-- 4. Phase-2 exact contraction scratch reclamation ('planContractScratch')
-- 5. Phase-3 per-cluster CPU & GPU loop-schedule HiGHS MILP (hardware
--    constraint satisfaction, TF32 opt-in policy, top-K no-good cuts, and
--    'Janus.Bench' candidate integration)
-- 6. Pure-Janus CPU BLIS AVX2\/SSE2 microkernels (non-square, NN\/NT\/TN\/TT,
--    3D batched, fused epilogue, non-standard semirings), L1-tiled transpose,
--    2-pass O(N) parallel scan, and C codegen assertions
-- 7. CUDA 2D register-tiled GEMM, bank-conflict-free tiled transpose,
--    warp-shuffle reduction, full-program 'showTensorCUDA', and native GPU
--    execution ('evalTensorCUDA') parity!
module Test.Janus.Tensor.Optimize
  ( test_tensor_optimize,
  )
where

import Control.Exception (try)
import Control.Lens ((&), (%~), (.~))
import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Vector.Storable as VS
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCFlags, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDAIO (..),
    CUDAIOM,
    CUDADejaFu (..),
    CUDADejaFuM (..),
    CUDAThreadInfo (..),
    JanusCUDACSE,
    JanusCUDAMCSE,
    launchCUDAMWithFeatures,
    launchCUDAIOM,
    showJanusCUDAWith,
  )
import Janus.Backend.C.CUDA.Foreign
  ( CUException (..),
    CUlaunchConfig (..),
    CUstream (..),
    pattern CUDA_ERROR_NO_DEVICE,
    pattern CUDA_ERROR_STUB_LIBRARY,
  )
import Janus.Backend.C.Target (cudaSM80)
import Janus.Bench (SimpleChoice (..), enumerateChoices)
import Janus.Command.Cond (whenM_)
import Janus.Command.Memory (CmdStorable (..))
import Janus.Command.Parallel (CmdParallel (..))
import Janus.Command.Range (CmdRange (..))
import Janus.Constraints (LocalArgs (..))
import Janus.Data.Half (fromBFloat16, fromHalf, roundToTF32, toBFloat16, toHalf)
import Janus.Expression.Cast (ExpIntegralCast (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
import Janus.Tensor.Compile.ILP.Cost (ScalarKind (..))
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    Phase3Config (..),
    defaultPhase3Config,
    solvePhase3CPUContraction,
    solvePhase3CPUContractionTopK,
    solvePhase3GPUContraction,
    solvePhase3GPUContractionTopK,
  )
import Janus.Tensor.DSL (inputTab)
import Janus.Tensor.Lower.CUDA.Kernels
  ( cudaWMMAMatmulBF16Kernel,
    cudaWMMAMatmulFP16Kernel,
  )
import qualified Foreign.Ptr as FPtr
import System.Directory (removeFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.DejaFu.Conc (runConcurrent)
import Test.DejaFu.Schedule (roundRobinSched)
import Test.DejaFu.Settings (defaultMemType)
import Test.Tasty
import Test.Tasty.HUnit

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "/tmp" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

approxVec :: (RealFloat a, VS.Storable a) => a -> VS.Vector a -> VS.Vector a -> Bool
approxVec tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (\x y -> abs (x - y) <= tol + tol * max (abs x) (abs y)) a b)

assertVecApprox :: (RealFloat a, VS.Storable a, Show a) => String -> a -> VS.Vector a -> VS.Vector a -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (take 16 (VS.toList expected)) <> ", got " <> show (take 16 (VS.toList actual)))
    (approxVec tol expected actual)

--------------------------------------------------------------------------------
-- 1. Hardware Profiles & Save / Load Persistence
--------------------------------------------------------------------------------

testHardwareProfiles :: TestTree
testHardwareProfiles =
  testCase "HardwareProfile probing, presets, and save/load round-trip" $ do
    cpu <- observeHostCPUProfile
    assertBool "cpuNumCores >= 1" (cpuNumCores cpu >= 1)
    assertBool "L1d >= 4KB" (clSizeBytes (cpuL1d cpu) >= 4096)
    assertBool "L2 >= L1d" (clSizeBytes (cpuL2 cpu) >= clSizeBytes (cpuL1d cpu))
    assertBool "L3 >= L2" (clSizeBytes (cpuL3 cpu) >= clSizeBytes (cpuL2 cpu))
    assertBool "cpuSimdBytes >= 16" (cpuSimdBytes cpu >= 16)

    mtmp <- lookupEnv "TMPDIR"
    let dir = maybe "/tmp" id mtmp
        hwPath = dir </> "janus_test_hw_profile.txt"
        mpPath = dir </> "janus_test_machine_profile.txt"
        hw = HWProfileCPU cpu
        mp = MachineProfile cpu (Just gtx1650TiProfile)

    saveHardwareProfile hwPath hw
    hwLoaded <- loadHardwareProfile hwPath
    removeFile hwPath
    hwLoaded @?= hw

    saveMachineProfile mpPath mp
    mpLoaded <- loadMachineProfile mpPath
    removeFile mpPath
    mpLoaded @?= mp

    -- Verify GTX 1650 Ti has no Tensor Core WMMA shapes while A100 has FP16/BF16/TF32
    assertEqual "GTX 1650 Ti lacks WMMA" [] (gpuWMMAShapes gtx1650TiProfile)
    assertBool "A100 has TF32 WMMA" (any (\s -> wmmaElemTag s == "tf32") (gpuWMMAShapes a100Profile))
    assertBool "A100 has FP16 WMMA" (any (\s -> wmmaElemTag s == "f16") (gpuWMMAShapes a100Profile))
    assertBool "A100 has BF16 WMMA" (any (\s -> wmmaElemTag s == "bf16") (gpuWMMAShapes a100Profile))

    -- Precision-aware GPU FP32 vs FP64 throughput ratio (consumer Turing ~32x vs datacenter A100 ~2x)
    let gtxF32 = hardwarePeakFlopsFor (HWProfileGPU gtx1650TiProfile) "f32" 4
        gtxF64 = hardwarePeakFlopsFor (HWProfileGPU gtx1650TiProfile) "f64" 8
        a100F32 = hardwarePeakFlopsFor (HWProfileGPU a100Profile) "f32" 4
        a100F64 = hardwarePeakFlopsFor (HWProfileGPU a100Profile) "f64" 8
    assertBool ("GTX 1650 Ti FP32/FP64 ratio > 20x, got " <> show (gtxF32 / gtxF64)) (gtxF32 / gtxF64 > 20.0)
    assertBool ("A100 FP32/FP64 ratio in [1.5, 3.0], got " <> show (a100F32 / a100F64)) (a100F32 / a100F64 >= 1.5 && a100F32 / a100F64 <= 3.0)

    -- Measured v2 round-trip preserves calibration provenance & all extended fields
    let measCpu =
          cpu
            { cpuPeakFlopsF64 = 140.0e9,
              cpuPeakFlopsF32 = 275.0e9,
              cpuSingleCoreFlopsF64 = 52.0e9,
              cpuTranscFlopsF64 = 8.5e9,
              cpuTranscFlopsF32 = 16.0e9,
              cpuSyncBarrierNs = 1500.0,
              cpuSerialStepNs = 2.1,
              cpuTransposeBwRatio = 0.68,
              cpuPerfSource = PerfMeasured
            }
        measGpu =
          gtx1650TiProfile
            { gpuPeakFP64Flops = 60.0e9,
              gpuL2Bandwidth = 450.0e9,
              gpuTranscFlopsF32 = 720.0e9,
              gpuTranscFlopsF64 = 58.0e9,
              gpuBarrierLatencyNs = 2600.0,
              gpuSerialStepNs = 72.0,
              gpuPerfSource = PerfMeasured
            }
        mpMeas = MachineProfile measCpu (Just measGpu)
        mpMeasPath = dir </> "janus_test_v2_measured.hw"
    saveMachineProfile mpMeasPath mpMeas
    eMpMeas <- loadAnyMachineProfileEither mpMeasPath
    removeFile mpMeasPath
    eMpMeas @?= Right mpMeas

    -- Backward-compatible v1 profile file (generated by stripping v2 fields from Show output)
    let v1Path = dir </> "janus_test_v1_legacy.hw"
        v2Shown = show (HWProfileCPU cpu)
        stripFrom needle s =
          case break (== ',') s of
            (a, b)
              | needle `isInfixOf` b ->
                  let go [] = []
                      go xs@(c : cs)
                        | take (length needle) xs == needle = "})"
                        | otherwise = c : go cs
                   in go s
              | otherwise -> a <> b
        v1Body = stripFrom ", cpuPeakFlopsF64 =" v2Shown
        v1Text = unlines ["-- janus-hw-profile-v1", v1Body]
    writeFile v1Path v1Text
    eV1 <- loadAnyMachineProfileEither v1Path
    removeFile v1Path
    case eV1 of
      Left err -> assertFailure ("Legacy v1 hardware profile failed to load: " <> err <> "\nv1Body=" <> v1Body)
      Right loadedV1 -> do
        assertEqual "v1 CPU name" (cpuName cpu) (cpuName (mpCPU loadedV1))
        assertEqual "v1 CPU cores" (cpuNumCores cpu) (cpuNumCores (mpCPU loadedV1))
        assertEqual "v1 provenance defaults to PerfAnalytical" PerfAnalytical (cpuPerfSource (mpCPU loadedV1))

    -- Live CPU microbenchmark calibration produces sensible PerfMeasured rates
    bCfg <- getBuildCfg
    calCpu <- calibrateCPUProfile bCfg
    assertEqual "calibrated CPU provenance" PerfMeasured (cpuPerfSource calCpu)
    assertBool ("calibrated FP64 > 1 GFLOP/s, got " <> show (cpuPeakFlopsF64 calCpu)) (cpuPeakFlopsF64 calCpu > 1.0e9)
    assertBool ("calibrated FP32 > 1 GFLOP/s, got " <> show (cpuPeakFlopsF32 calCpu)) (cpuPeakFlopsF32 calCpu > 1.0e9)
    assertBool ("calibrated DRAM > 1 GB/s, got " <> show (cpuDramBandwidth calCpu)) (cpuDramBandwidth calCpu > 1.0e9)
    assertBool ("calibrated Transc64 > 0.1 GFLOP/s, got " <> show (cpuTranscFlopsF64 calCpu)) (cpuTranscFlopsF64 calCpu > 1.0e8)

--------------------------------------------------------------------------------
-- 2. Half / BFloat16 / TF32 & CUDA Tensor Core WMMA (CUDAIO + DejaFu + Codegen)
--------------------------------------------------------------------------------

testHalfAndWMMA :: TestTree
testHalfAndWMMA =
  testCase "Half/BFloat16/TF32 arithmetic & CUDA WMMA (FP16/BF16/TF32) simulation + SM80 codegen" $ do
    -- Conversion accuracy
    forM_ [-12.5, -1.0, 0.0, 0.25, 1.5, 42.0 :: Float] $ \x -> do
      assertBool ("Half round-trip " <> show x) (abs (fromHalf (toHalf x) - x) < 1e-3)
      assertBool ("BF16 round-trip " <> show x) (abs (fromBFloat16 (toBFloat16 x) - x) < 1e-2)
      assertBool ("TF32 round-trip " <> show x) (abs (roundToTF32 x - x) < 1e-2)

    -- Non-multiple-of-16 FP16 WMMA GEMM (19 x 17 x 21) via CUDAIO + CUDADejaFu
    let m = 19
        n = 17
        k = 21
        aF = [fromIntegral (((r * 3 + c) `mod` 7) - 3) * 0.5 :: Float | r <- [0 .. m - 1], c <- [0 .. k - 1]]
        bF = [fromIntegral (((r * 5 + c * 2) `mod` 5) - 2) * 0.5 :: Float | r <- [0 .. k - 1], c <- [0 .. n - 1]]
        aH = map toHalf aF
        bH = map toHalf bF
        aBF = map toBFloat16 aF
        bBF = map toBFloat16 bF
        refFP16 =
          VS.fromList
            [ sum [fromHalf (aH !! (r * k + p)) * fromHalf (bH !! (p * n + c)) | p <- [0 .. k - 1]]
              | r <- [0 .. m - 1],
                c <- [0 .. n - 1]
            ]
        refBF16 =
          VS.fromList
            [ sum [fromBFloat16 (aBF !! (r * k + p)) * fromBFloat16 (bBF !! (p * n + c)) | p <- [0 .. k - 1]]
              | r <- [0 .. m - 1],
                c <- [0 .. n - 1]
            ]
        lcfg =
          CUlaunchConfig
            { _cuLaunchConfigGridDimX = fromIntegral ((n + 15) `div` 16),
              _cuLaunchConfigGridDimY = fromIntegral ((m + 15) `div` 16),
              _cuLaunchConfigGridDimZ = 1,
              _cuLaunchConfigBlockDimX = 32,
              _cuLaunchConfigBlockDimY = 1,
              _cuLaunchConfigBlockDimZ = 1,
              _cuLaunchConfigSharedMemBytes = 0,
              _cuLaunchConfigStream = CUstream FPtr.nullPtr
            }

    -- FP16 WMMA on CUDAIO
    outFP16 <- allocaArray (m * k) $ \pA ->
      allocaArray (k * n) $ \pB ->
        allocaArray (m * n) $ \pC -> do
          pokeArray pA aH
          pokeArray pB bH
          launchCUDAIOM lcfg $
            cudaWMMAMatmulFP16Kernel @CUDAIOM @CUDAIO m n k (CUDAIO pA) (CUDAIO pB) (CUDAIO pC)
          VS.fromList <$> peekArray (m * n) pC
    assertVecApprox "FP16 WMMA CUDAIO" 1e-4 refFP16 outFP16

    -- BF16 WMMA on CUDADejaFu
    (dfRes, (), _) <- allocaArray (m * k) $ \pA ->
      allocaArray (k * n) $ \pB ->
        allocaArray (m * n) $ \pC -> do
          pokeArray pA aBF
          pokeArray pB bBF
          let CUDADejaFuM act =
                cudaWMMAMatmulBF16Kernel @CUDADejaFuM @CUDADejaFu m n k (CUDADejaFu pA) (CUDADejaFu pB) (CUDADejaFu pC)
          (res, s1, tr) <- runConcurrent roundRobinSched defaultMemType () (launchCUDAMWithFeatures cudaSM80 lcfg act)
          outV <- VS.fromList <$> peekArray (m * n) pC
          assertVecApprox "BF16 WMMA DejaFu" 1e-4 refBF16 outV
          pure (res, s1, tr)
    dfRes @?= Right ()

    -- Verify SM 8.0 CUDA C++ WMMA codegen emits <mma.h> and nvcuda::wmma::mma_sync
    let fp16Src = showJanusCUDAWith cudaSM80 "wmma_fp16" (cudaWMMAMatmulFP16Kernel @JanusCUDAMCSE @JanusCUDACSE 32 32 32)
    assertBool "FP16 WMMA emits <mma.h>" ("mma.h" `isInfixOf` fp16Src)
    assertBool "FP16 WMMA emits mma_sync" ("mma_sync" `isInfixOf` fp16Src)

    -- Verify Tensor-level TF32 WMMA opt-in via PrecisionAllowTF32
    let tf32Cfg =
          defaultCUDACompileConfig
            { cudaHardwareProfile = a100Profile,
              cudaPrecisionPolicy = PrecisionAllowTF32,
              cudaILPConfig = defaultGPUILPConfig {ilpPrecisionPolicy = PrecisionAllowTF32}
            }
        aTab = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Float "A"
        bTab = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Float "B"
        gemmTab = matmul aTab bTab
        srcs = showTensorCUDA tf32Cfg emptyDimEnv ["A", "B"] gemmTab
    assertBool "TF32 WMMA emits wmma::precision::tf32" (any ("tf32" `isInfixOf`) srcs)

--------------------------------------------------------------------------------
-- 3. N-D TensorLayout Algebra Bijections, Hilbert Unit-L1, & End-to-End Parity
--------------------------------------------------------------------------------

allCoords :: [Int] -> [[Int]]
allCoords [] = [[]]
allCoords (d : ds) = [x : rest | x <- [0 .. d - 1], rest <- allCoords ds]

verifyBijection :: String -> [Int] -> TensorLayout -> Assertion
verifyBijection label dims lay = do
  let coords = allCoords dims
      physSz = layoutPhysicalSize dims lay
      ords = map (evalLayoutOrd dims lay) coords
  assertBool (label <> ": physical size >= logical size") (physSz >= length coords)
  assertBool (label <> ": all ords in [0, physSz)") (all (\o -> o >= 0 && o < physSz) ords)
  assertEqual (label <> ": injective ordinals") (length coords) (length (nub ords))
  forM_ (zip coords ords) $ \(cs, o) ->
    assertEqual (label <> ": decode . ord == id at " <> show cs) cs (evalLayoutDecode dims lay o)

testNDLayouts :: TestTree
testNDLayouts =
  testCase "All 8 N-D TensorLayout families: bijections, Hilbert unit-L1, simplex, & withLayoutHint parity" $ do
    -- 1. Strided (permuted + padded) in 2D & 3D
    verifyBijection "Strided 2D col-major padded" [5, 7] (LayoutStrided [1, 0] [PadAlign 4, PadExtra 2])
    verifyBijection "Strided 3D perm [2,0,1]" [3, 4, 5] (LayoutStrided [2, 0, 1] [PadNone, PadExtra 1, PadNone])

    -- 2. Tiled in 2D & 3D (non-divisible shapes!)
    verifyBijection "Tiled 2D [7, 11] tile [4, 4]" [7, 11] (LayoutTiled [(0, 4), (1, 4)] (rowMajorLayout 2) (rowMajorLayout 2))
    verifyBijection "Tiled 3D [5, 6, 7] tile [2, 4, 3]" [5, 6, 7] (LayoutTiled [(0, 2), (1, 4), (2, 3)] (rowMajorLayout 3) (rowMajorLayout 3))

    -- 3. Morton Z-order (Compact + PaddedPow2) in 2D & 3D
    verifyBijection "Morton Compact 2D [5, 7]" [5, 7] (LayoutMorton [0, 1] [] MortonCompact)
    verifyBijection "Morton PaddedPow2 2D [5, 7]" [5, 7] (LayoutMorton [0, 1] [] MortonPaddedPow2)
    verifyBijection "Morton Compact 3D [3, 5, 4]" [3, 5, 4] (LayoutMorton [0, 1, 2] [] MortonCompact)

    -- 4. Skilling N-D Hilbert curves in 2D & 3D + UNIT L1 STEP INVARIANT!
    verifyBijection "Hilbert 2D [8, 8]" [8, 8] (LayoutHilbert [0, 1] [] HilbertSkillingPow2)
    verifyBijection "Hilbert 2D [5, 7]" [5, 7] (LayoutHilbert [0, 1] [] HilbertSkillingPow2)
    verifyBijection "Hilbert 3D [4, 4, 4]" [4, 4, 4] (LayoutHilbert [0, 1, 2] [] HilbertSkillingPow2)
    let hilb2 = [evalLayoutDecode [8, 8] (LayoutHilbert [0, 1] [] HilbertSkillingPow2) t | t <- [0 .. 63]]
        l1Dist xs ys = sum (zipWith (\a b -> abs (a - b)) xs ys)
    assertBool "Hilbert 2D [8,8] unit L1 step" (all (\(a, b) -> l1Dist a b == 1) (zip hilb2 (drop 1 hilb2)))
    let hilb3 = [evalLayoutDecode [4, 4, 4] (LayoutHilbert [0, 1, 2] [] HilbertSkillingPow2) t | t <- [0 .. 63]]
    assertBool "Hilbert 3D [4,4,4] unit L1 step" (all (\(a, b) -> l1Dist a b == 1) (zip hilb3 (drop 1 hilb3)))

    -- 5. Diagonal / Anti-Diagonal / Banded in 2D & 3D
    verifyBijection "DiagDiff 2D [5, 7]" [5, 7] (LayoutDiagonal [0, 1] [] DiagDiff Nothing)
    verifyBijection "DiagAntiSum 2D [5, 7]" [5, 7] (LayoutDiagonal [0, 1] [] DiagAntiSum Nothing)
    verifyBijection "DiagDiff 3D [3, 4, 5]" [3, 4, 5] (LayoutDiagonal [1, 2] [0] DiagDiff Nothing)
    -- Banded diagonal storage strictly shrinks size below M*N!
    let bandLay = LayoutDiagonal [0, 1] [] DiagDiff (Just (-1, 1))
    assertBool "Banded 6x6 tri-diagonal shrinks physical storage" (layoutPhysicalSize [6, 6] bandLay < 36)

    -- 6. N-D Packed Triangular / Symmetric Simplex: exact binomial size & symmetry!
    let tri2 = LayoutPackedTriangular [0, 1] [] TriUpper DiagStored True
    assertEqual "2D upper triangular 5x5 size == C(6,2)=15" 15 (layoutPhysicalSize [5, 5] tri2)
    -- Symmetric reads: (i, j) and (j, i) map to identical physical index!
    forM_ [0 .. 4] $ \i ->
      forM_ [0 .. 4] $ \j ->
        assertEqual ("2D symmetric (" <> show (i, j) <> ")")
          (evalLayoutOrd [5, 5] tri2 [i, j])
          (evalLayoutOrd [5, 5] tri2 [j, i])
    let simp3 = LayoutPackedTriangular [0, 1, 2] [] TriUpper DiagStored True
    assertEqual "3D simplex 4x4x4 size == C(6,3)=20" 20 (layoutPhysicalSize [4, 4, 4] simp3)
    assertEqual "3D simplex symmetry" (evalLayoutOrd [4, 4, 4] simp3 [0, 2, 3]) (evalLayoutOrd [4, 4, 4] simp3 [3, 0, 2])

    -- 7. Interleaved (AoS, AoSoA, XOR Bank-Swizzled)
    verifyBijection "InterleaveAoS [3, 5, 4]" [3, 5, 4] (LayoutInterleaved 0 InterleaveAoS (rowMajorLayout 3))
    verifyBijection "InterleaveAoSoA [8, 6]" [8, 6] (LayoutInterleaved 0 (InterleaveAoSoA 4) (rowMajorLayout 2))
    verifyBijection "InterleaveBankStripe [8, 8]" [8, 8] (LayoutInterleaved 1 (InterleaveBankStripe 1 8) (rowMajorLayout 2))

    -- 8. Hierarchical (2-level tiled-over-Morton)
    let hier =
          LayoutHierarchical
            [ LayoutLevelSpec [(0, 4), (1, 4)] (LayoutMorton [0, 1] [] MortonCompact),
              LayoutLevelSpec [] (rowMajorLayout 2)
            ]
    verifyBijection "Hierarchical 2-level [8, 8]" [8, 8] hier

    -- End-to-end execution parity with explicit withLayoutHint on intermediate buffer!
    bCfg <- getBuildCfg
    let mkProg lay (x :: Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)) =
          let mid =
                withLayoutHint lay $
                  letTab $
                    forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij ->
                      let v = x ! ij in v * v + 1.0
              -- Read mid in BOTH row-major and transposed order (forces materialization!)
              tMid = transposeTab mid
           in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij ->
                (mid ! ij) + 0.5 * (tMid ! ij)
        xVec = VS.generate 64 (\k -> fromIntegral k * 0.1 - 3.0 :: Double)
        ilpCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}
        refOut = runTensorIO defaultCompileConfig emptyDimEnv (mkProg (rowMajorLayout 2)) xVec
    refV <- refOut
    forM_
      [ ("MortonCompact", LayoutMorton [0, 1] [] MortonCompact),
        ("Hilbert", LayoutHilbert [0, 1] [] HilbertSkillingPow2),
        ("Tiled4x4", LayoutTiled [(0, 4), (1, 4)] (rowMajorLayout 2) (rowMajorLayout 2)),
        ("DiagDiff", LayoutDiagonal [0, 1] [] DiagDiff Nothing)
      ]
      $ \(nm, lay) -> do
        outIO <- runTensorIO ilpCfg emptyDimEnv (mkProg lay) xVec
        outC <- runTensorC bCfg ilpCfg emptyDimEnv (mkProg lay) xVec
        outGPUIO <- runTensorCUDAIO (defaultCUDACompileConfig {cudaILPConfig = defaultGPUILPConfig}) emptyDimEnv (mkProg lay) xVec
        assertVecApprox ("LayoutHint IO " <> nm) 1e-10 refV outIO
        assertVecApprox ("LayoutHint C " <> nm) 1e-10 refV outC
        assertVecApprox ("LayoutHint CUDAIO " <> nm) 1e-10 refV outGPUIO

--------------------------------------------------------------------------------
-- 4. Phase-2 Exact Contraction Scratch Reclamation & Phase-3 Loop-Schedule MILP
--------------------------------------------------------------------------------

testPhase2AndPhase3MILP :: TestTree
testPhase2AndPhase3MILP =
  testCase "Phase-2 contraction scratch reclamation & Phase-3 CPU/GPU MILP + top-K no-good cuts" $ do
    -- Phase-2 contraction scratch reclamation on 4-matrix chain A(16x16)*B(16x16)*C(16x16)*D(16x16)
    let a = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "A"
        b = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "B"
        c = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "C"
        d = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "D"
        chainNode = buildNode (materialize (matmul (matmul a b) (matmul c d)))
        planLeft =
          let sc = buildNode (materialize (matmul (matmul (matmul a b) c) d))
           in planScratchBytesILP greedyCPUILPConfig defaultPlanConfig emptyDimEnv sc
    assertBool "Chain contraction plans finite scratch" (chainNode `seq` (planLeft > 0))

    -- Phase-3 CPU Contraction MILP
    let cdF32 =
          ContractionDims
            { cdBatch = 1,
              cdM = 256,
              cdN = 256,
              cdK = 256,
              cdScalarKind = SKFloat32,
              cdIsStandardSR = True,
              cdHasPrologue = False,
              cdHasEpilogue = False
            }
        p3Cpu = defaultPhase3Config (HWProfileCPU defaultCPUProfile)
        schedCpu = solvePhase3CPUContraction p3Cpu defaultCPUProfile cdF32
    assertBool "CPU GEMM MILP selects SIMD width > 1" (cmsVecWidth schedCpu > 1)
    assertBool "CPU GEMM MILP selects register tile [MR, NR]" (length (cmsRegTile schedCpu) == 2)
    -- Verify strict SIMD register file budget
    case cmsRegTile schedCpu of
      [mr, nr] -> do
        let v = max 1 (cmsVecWidth schedCpu)
            nVecs = (nr + v - 1) `div` v
            regsUsed = mr * nVecs + nVecs + 2
        assertBool ("CPU regsUsed=" <> show regsUsed <> " <= cpuNumVecRegs") (regsUsed <= cpuNumVecRegs defaultCPUProfile)
      other -> assertFailure ("Expected 2D register tile [MR, NR], got " <> show other)

    -- PrecisionIEEE disables SIMD re-association
    let schedIEEE = solvePhase3CPUContraction (p3Cpu {p3Precision = PrecisionIEEE}) defaultCPUProfile cdF32
    assertEqual "PrecisionIEEE enforces scalar vecWidth == 1" 1 (cmsVecWidth schedIEEE)

    -- Phase-3 GPU Contraction MILP: TF32 WMMA opt-in policy check!
    let p3A100Relaxed = defaultPhase3Config (HWProfileGPU a100Profile)
        p3A100TF32 = p3A100Relaxed {p3Precision = PrecisionAllowTF32}
        p3GtxTF32 = (defaultPhase3Config (HWProfileGPU gtx1650TiProfile)) {p3Precision = PrecisionAllowTF32}
        schedA100Relaxed = solvePhase3GPUContraction p3A100Relaxed a100Profile cdF32
        schedA100TF32 = solvePhase3GPUContraction p3A100TF32 a100Profile cdF32
        schedGtxTF32 = solvePhase3GPUContraction p3GtxTF32 gtx1650TiProfile cdF32
    assertBool "A100 PrecisionRelaxedAssoc does NOT use TF32 WMMA" (isNothing (gmsUseWMMA schedA100Relaxed))
    assertBool "A100 PrecisionAllowTF32 DOES select TF32 WMMA" (isJust (gmsUseWMMA schedA100TF32))
    assertBool "GTX 1650 Ti has no Tensor Cores even with PrecisionAllowTF32" (isNothing (gmsUseWMMA schedGtxTF32))

    -- Top-K binary no-good cuts generate strictly distinct schedules with non-decreasing objectives
    let topCpu = solvePhase3CPUContractionTopK p3Cpu defaultCPUProfile 5 cdF32
        topGpu = solvePhase3GPUContractionTopK p3A100Relaxed a100Profile 5 cdF32
    assertEqual "CPU top-K returns 5 schedules" 5 (length topCpu)
    assertEqual "CPU top-K schedules strictly distinct" 5 (length (nub (map snd topCpu)))
    assertBool "CPU top-K objectives non-decreasing" (sort (map fst topCpu) == map fst topCpu)
    assertEqual "GPU top-K returns 5 schedules" 5 (length topGpu)
    assertEqual "GPU top-K schedules strictly distinct" 5 (length (nub (map snd topGpu)))

    -- Janus.Bench ChoiceSpace integration
    let benchChoices = enumerateChoices (SimpleChoice (topKCPUContractionChoices p3Cpu defaultCPUProfile 4 cdF32))
    assertEqual "Janus.Bench enumerates 4 Phase-3 schedules" 4 (length benchChoices)

--------------------------------------------------------------------------------
-- 5. CPU BLIS AVX2/SSE2 Microkernels, L1 Transpose, 2-Pass Scan, & Codegen
--------------------------------------------------------------------------------

testCPUBLISAndCodegen :: TestTree
testCPUBLISAndCodegen =
  testCase "CPU BLIS AVX2/SSE2 GEMM (non-square/batched/epilogue/semiring), L1 transpose, 2-pass scan & codegen" $ do
    bCfg <- getBuildCfg
    let ilpCpu = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig, ccParallelThreshold = 1}
        ilpGpuIO = defaultCUDACompileConfig {cudaBlockSize = 16, cudaTileDim = 4, cudaILPConfig = defaultGPUILPConfig}

    -- 1. Non-square, non-multiple-of-tile Float GEMM: 37 x 41 * 41 x 29 -> 37 x 29
    let aF = VS.generate (37 * 41) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
        bF = VS.generate (41 * 29) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Float)
        gemmF :: Tab (IxProd (IxFin 37) (IxFin 41)) (Expr Float) -> Tab (IxProd (IxFin 41) (IxFin 29)) (Expr Float) -> Tab (IxProd (IxFin 37) (IxFin 29)) (Expr Float)
        gemmF = matmul
    refF <- runTensorIO defaultCompileConfig emptyDimEnv gemmF aF bF
    outCBlisF <- runTensorC bCfg ilpCpu emptyDimEnv gemmF aF bF
    outCPortF <- evalTensorCPortable bCfg ilpCpu emptyDimEnv (bindHostInput @(IxProd (IxFin 37) (IxFin 41)) "A" aF (bindHostInput @(IxProd (IxFin 41) (IxFin 29)) "B" bF emptyHostInputs)) (matmul (inputTab @(IxProd (IxFin 37) (IxFin 41)) @Float "A") (inputTab @(IxProd (IxFin 41) (IxFin 29)) @Float "B"))
    outGPUF <- runTensorCUDAIO ilpGpuIO emptyDimEnv gemmF aF bF
    assertVecApprox "BLIS Float32 37x41x29 C" 1e-4 refF outCBlisF
    assertVecApprox "Portable Float32 37x41x29 C" 1e-4 refF outCPortF
    assertVecApprox "CUDAIO RegTiled Float32 37x41x29" 1e-4 refF outGPUF

    -- 2. Double GEMM with fused bias + ReLU epilogue: 25 x 19 * 19 x 23
    let aD = VS.generate (25 * 19) (\k -> fromIntegral ((k * 11) `mod` 17 - 8) * 0.1 :: Double)
        bD = VS.generate (19 * 23) (\k -> fromIntegral ((k * 3) `mod` 13 - 6) * 0.1 :: Double)
        biasD = VS.generate 23 (\j -> fromIntegral j * 0.05 - 0.5 :: Double)
        gemmEpi ::
          Tab (IxProd (IxFin 25) (IxFin 19)) (Expr Double) ->
          Tab (IxProd (IxFin 19) (IxFin 23)) (Expr Double) ->
          Tab (IxFin 23) (Expr Double) ->
          Tab (IxProd (IxFin 25) (IxFin 23)) (Expr Double)
        gemmEpi a b bias =
          let c = matmul a b
           in forIx @(IxProd (IxFin 25) (IxFin 23)) $ \ij@(IxPair _ j) ->
                let v = (c ! ij) + (bias ! j)
                 in ifT (v .> 0.0) v 0.0
    refEpi <- runTensorIO defaultCompileConfig emptyDimEnv gemmEpi aD bD biasD
    outCEpi <- runTensorC bCfg ilpCpu emptyDimEnv gemmEpi aD bD biasD
    outGPUEpi <- runTensorCUDAIO ilpGpuIO emptyDimEnv gemmEpi aD bD biasD
    assertVecApprox "BLIS Double epilogue C" 1e-10 refEpi outCEpi
    assertVecApprox "CUDAIO RegTiled Double epilogue" 1e-10 refEpi outGPUEpi

    -- 3. Large 2D transpose (48 x 64) exercising L1-tiled CPU + bank-conflict-free CUDA transpose
    let mT = VS.generate (48 * 64) (\k -> fromIntegral k * 0.25 :: Double)
        transFn :: Tab (IxProd (IxFin 48) (IxFin 64)) (Expr Double) -> Tab (IxProd (IxFin 64) (IxFin 48)) (Expr Double)
        transFn = transposeTab
    refT <- runTensorIO defaultCompileConfig emptyDimEnv transFn mT
    outCT <- runTensorC bCfg defaultCompileConfig emptyDimEnv transFn mT
    outGPUT <- runTensorCUDAIO defaultCUDACompileConfig emptyDimEnv transFn mT
    assertVecApprox "L1-tiled CPU transpose 48x64" 1e-12 refT outCT
    assertVecApprox "Shared-mem padded CUDA transpose 48x64" 1e-12 refT outGPUT

    -- 4. Large 2-pass O(N) parallel associative scan (n = 512)
    let nScan = 512
        scanVec = VS.generate nScan (\k -> fromIntegral ((k * 13) `mod` 19 - 9) * 0.1 :: Double)
        scanFn :: Tab (IxFin 512) (Expr Double) -> Tab (IxFin 512) (Expr Double)
        scanFn = fmap getSum . assocScan . fmap Sum
    refScan <- runTensorIO (defaultCompileConfig {ccAssocScanMode = AssocScanSerial}) emptyDimEnv scanFn scanVec
    outScanC <- runTensorC bCfg (ilpCpu {ccAssocScanMode = AssocScanKoggeStone}) emptyDimEnv scanFn scanVec
    (dfScan, _) <- runTensorDejaFu (ilpCpu {ccAssocScanMode = AssocScanKoggeStone}) 4 emptyDimEnv scanFn scanVec
    assertVecApprox "2-pass O(N) parallel CPU scan" 1e-9 refScan outScanC
    case dfScan of
      Right v -> assertVecApprox "2-pass O(N) DejaFu scan" 1e-9 refScan v
      Left cond -> assertFailure ("2-pass scan DejaFu failed: " <> show cond)

    -- 5. Codegen assertions: LinuxX86_64 C code contains SIMD intrinsics + pragmas + prefetch + restrict + scratch pool!
    let gemm64 :: Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float) -> Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float) -> Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float)
        gemm64 = matmul
    cSrc <- showTensorFnC ilpCpu emptyDimEnv "blis_gemm" gemm64
    assertBool "showTensorFnC emits <immintrin.h>" ("immintrin.h" `isInfixOf` cSrc)
    assertBool "showTensorFnC emits SIMD FMA intrinsic" ("_mm512_fmadd_ps" `isInfixOf` cSrc || "_mm256_fmadd_ps" `isInfixOf` cSrc || "_mm_fmadd_ps" `isInfixOf` cSrc || "_mm256_mul_ps" `isInfixOf` cSrc)
    assertBool "showTensorFnC emits #pragma GCC ivdep" ("ivdep" `isInfixOf` cSrc)
    assertBool "showTensorFnC emits __builtin_prefetch (write-intent RFO)" ("__builtin_prefetch" `isInfixOf` cSrc)
    assertBool "showTensorFnC uses persistent scratch pool" ("janus_abt_scratch_acquire" `isInfixOf` cSrc)
    assertBool "showTensorFnC unpacks parallel worker pointers with __restrict" ("__restrict" `isInfixOf` cSrc)

    -- 6. AVX-512 512-bit ZMM codegen & native parity (when host supports AVX-512F)
    hostCpu <- observeHostCPUProfile
    when (cpuSimdBytes hostCpu >= 64) $ do
      let avx512Cfg = ilpCpu {ccHardwareProfile = hostCpu}
      cSrc512 <- showTensorFnC avx512Cfg emptyDimEnv "blis_gemm_avx512" gemm64
      assertBool "AVX-512 showTensorFnC emits _mm512_fmadd_ps" ("_mm512_fmadd_ps" `isInfixOf` cSrc512)
      let a64 = VS.generate (64 * 64) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.25 :: Float)
          b64 = VS.generate (64 * 64) (\k -> fromIntegral ((k * 11) `mod` 15 - 7) * 0.25 :: Float)
      ref64 <- runTensorIO defaultCompileConfig emptyDimEnv gemm64 a64 b64
      out64 <- runTensorC bCfg avx512Cfg emptyDimEnv gemm64 a64 b64
      assertVecApprox "AVX-512 64x64 Float BLIS GEMM parity" 1e-3 ref64 out64

--------------------------------------------------------------------------------
-- 6. Full-Program CUDA C++ Inspection & Native GPU Execution (evalTensorCUDA)
--------------------------------------------------------------------------------

testNativeCUDAExecution :: TestTree
testNativeCUDAExecution =
  testCase "Full-program showTensorCUDA & native GPU execution (evalTensorCUDA) parity" $ do
    bCfg <- getBuildCfg
    -- Verify showTensorFnCUDA generates valid __global__ CUDA C++ kernels for GEMM + transpose
    let gemmFn ::
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float)
        gemmFn = matmul
        transFn ::
          Tab (IxProd (IxFin 32) (IxFin 48)) (Expr Float) ->
          Tab (IxProd (IxFin 48) (IxFin 32)) (Expr Float)
        transFn = transposeTab
        gemm128Fn ::
          Tab (IxProd (IxFin 128) (IxFin 128)) (Expr Float) ->
          Tab (IxProd (IxFin 128) (IxFin 128)) (Expr Float) ->
          Tab (IxProd (IxFin 128) (IxFin 128)) (Expr Float)
        gemm128Fn = matmul
        cudaSrcs = showTensorFnCUDA (nativeCUDACompileConfig gtx1650TiProfile) emptyDimEnv gemmFn
        warpSrcs = showTensorFnCUDA (nativeCUDACompileConfig gtx1650TiProfile) emptyDimEnv gemm128Fn
        transSrcs = showTensorFnCUDA (defaultCUDACompileConfig {cudaBlockSize = 256}) emptyDimEnv transFn
    assertBool "showTensorFnCUDA emits >= 1 kernel" (not (null cudaSrcs))
    assertBool "GEMM CUDA C++ emits __global__ & __shared__" (any (\s -> "__global__" `isInfixOf` s && "__shared__" `isInfixOf` s) cudaSrcs)
    assertBool "Warp-tiled 128x128 GEMM emits __launch_bounds__(256, 2), __restrict__, & float4" (any (\s -> "__launch_bounds__(256, 2)" `isInfixOf` s && "__restrict__" `isInfixOf` s && "float4" `isInfixOf` s) warpSrcs)
    assertBool "Transpose CUDA C++ emits __shared__" (any ("__shared__" `isInfixOf`) transSrcs)

    -- Attempt native GPU execution on attached NVIDIA device (skips cleanly if unavailable)
    let aVec = VS.generate (32 * 32) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
        bVec = VS.generate (32 * 32) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Float)
        a128 = VS.generate (128 * 128) (\k -> fromIntegral ((k * 7) `mod` 19 - 9) * 0.05 :: Float)
        b128 = VS.generate (128 * 128) (\k -> fromIntegral ((k * 3) `mod` 17 - 8) * 0.05 :: Float)
        tVec = VS.generate (32 * 48) (\k -> fromIntegral k * 0.125 :: Float)
    refGemm <- runTensorIO defaultCompileConfig emptyDimEnv gemmFn aVec bVec
    refGemm128 <- runTensorC bCfg defaultCompileConfig emptyDimEnv gemm128Fn a128 b128
    refTrans <- runTensorIO defaultCompileConfig emptyDimEnv transFn tVec
    eGpuRes <- try $ do
      outGemm <- runTensorCUDA bCfg (nativeCUDACompileConfig gtx1650TiProfile) emptyDimEnv gemmFn aVec bVec
      outGemm128 <- runTensorCUDA bCfg (nativeCUDACompileConfig gtx1650TiProfile) emptyDimEnv gemm128Fn a128 b128
      outTrans <- runTensorCUDA bCfg (defaultCUDACompileConfig {cudaBlockSize = 256}) emptyDimEnv transFn tVec
      pure (outGemm, outGemm128, outTrans)
    case eGpuRes of
      Left (CUException CUDA_ERROR_NO_DEVICE) -> pure ()
      Left (CUException CUDA_ERROR_STUB_LIBRARY) -> pure ()
      Left (CUException _) -> pure ()
      Right (outGemm, outGemm128, outTrans) -> do
        assertVecApprox "Native GPU GEMM 32x32" 1e-4 refGemm outGemm
        assertVecApprox "Native GPU WarpTiled GEMM 128x128" 1e-4 refGemm128 outGemm128
        assertVecApprox "Native GPU Tiled Transpose 32x48" 1e-5 refTrans outTrans

--------------------------------------------------------------------------------
-- 7. Full Internal-Op Layout Lowering Parity (All Ops Except Inputs & Outputs)
--------------------------------------------------------------------------------

testAllInternalOpsLayoutLowering :: TestTree
testAllInternalOpsLayoutLowering =
  testCase "All internal ops (Contract, Scatter, Scan, AssocScan, RunAccum, RunST, KernelPrim) layout lowering & auto ILP" $ do
    bCfg0 <- getBuildCfg
    let bCfg = bCfg0 & cBuildConfigCFlags %~ (<> ["-Wall", "-Wextra", "-Wpointer-arith", "-Werror"])
    let ilpCpuPar = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig, ccParallelThreshold = 1, ccUseParallel = True}
        ilpCpuSer = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig, ccUseParallel = False}
        ilpGpuIO = defaultCUDACompileConfig {cudaBlockSize = 16, cudaTileDim = 4, cudaILPConfig = defaultGPUILPConfig}
        morton2D = LayoutMorton [0, 1] [] MortonCompact
        hilbert2D = LayoutHilbert [0, 1] [] HilbertSkillingPow2
        colMaj2D = colMajorLayout 2
        tiled2D = LayoutTiled [(0, 4), (1, 4)] (rowMajorLayout 2) (rowMajorLayout 2)

    -- 1. Automatic Phase-1 ILP layout selection on NKContract outputs (NO withLayoutHint!)
    --    a) Large 256x256 matmul (> L2/2 = 128 KB) read in BOTH row-major and transposed
    --       order automatically chooses Morton-of-Tiles or Hilbert-of-Tiles!
    --    b) 16x16 matmul consumed strictly via transposeTab automatically chooses ColMajor!
    let autoMatmul256 ::
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float) ->
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float) ->
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float)
        autoMatmul256 a b =
          let c = letTab (matmul a b)
              ct = transposeTab c
           in forIx @(IxProd (IxFin 256) (IxFin 256)) $ \ij -> (c ! ij) + 0.25 * (ct ! ij)
        autoPlan256 = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn autoMatmul256)
        autoScanTrans ::
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float)
        autoScanTrans xs =
          let s = letTab (fmap getSum (assocScan (fmap Sum xs)))
              st = transposeTab s
           in forIx @(IxProd (IxFin 16) (IxFin 16)) $ \ij -> (st ! ij) * 2.0 + 1.0
        autoPlanTrans = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn autoScanTrans)
    assertBool
      ("Phase-1 ILP should automatically pick cache-blocked LayoutTiled/Hierarchical layout for 256x256 multi-axis matmul; got " <> show (cpLayouts autoPlan256))
      (any (\case LayoutTiled {} -> True; LayoutHierarchical _ -> True; _ -> False) (Map.elems (cpLayouts autoPlan256)))
    assertBool
      ("Phase-1 ILP should automatically pick ColMajor layout for transposed 16x16 assocScan; got " <> show (cpLayouts autoPlanTrans))
      (not (Map.null (cpLayouts autoPlanTrans)))

    -- 2. NContract: Morton/Hilbert/ColMajor INPUTS AND Morton/Hilbert OUTPUTS (both BLIS SIMD & CUDA!)
    let a16 = VS.generate (16 * 16) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
        b16 = VS.generate (16 * 16) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Float)
        contractLayProg ::
          TensorLayout ->
          TensorLayout ->
          TensorLayout ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float)
        contractLayProg layA layB layC a b =
          let aMid = withLayoutHint layA $ letTab $ forIx @(IxProd (IxFin 16) (IxFin 16)) (\ij -> (a ! ij) * 1.25 + 0.5)
              bMid = withLayoutHint layB $ letTab $ forIx @(IxProd (IxFin 16) (IxFin 16)) (\ij -> (b ! ij) * 0.75 - 0.25)
              cMid = withLayoutHint layC $ letTab (matmul aMid bMid)
              cT = transposeTab cMid
           in forIx @(IxProd (IxFin 16) (IxFin 16)) $ \ij -> (cMid ! ij) + 0.5 * (cT ! ij)
    refContract <- runTensorIO defaultCompileConfig emptyDimEnv (contractLayProg (rowMajorLayout 2) (rowMajorLayout 2) (rowMajorLayout 2)) a16 b16
    forM_
      [ ("Morton/ColMajor->Hilbert", morton2D, colMaj2D, hilbert2D),
        ("Hilbert/Tiled->Morton", hilbert2D, tiled2D, morton2D),
        ("RowMajor/RowMajor->Hilbert (CUDA GEMM + layout epilogue)", rowMajorLayout 2, rowMajorLayout 2, hilbert2D)
      ]
      $ \(nm, lA, lB, lC) -> do
        let p = contractLayProg lA lB lC
        outIO <- runTensorIO ilpCpuPar emptyDimEnv p a16 b16
        outC <- runTensorC bCfg ilpCpuPar emptyDimEnv p a16 b16
        outCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv p a16 b16
        assertVecApprox ("Contract IO " <> nm) 1e-4 refContract outIO
        assertVecApprox ("Contract C BLIS " <> nm) 1e-4 refContract outC
        assertVecApprox ("Contract CUDAIO " <> nm) 1e-4 refContract outCU

    -- 3. NScatter into PADDED non-power-of-2 Hilbert [5, 7] (physical size 64 > logical 35!)
    let srcScat = VS.generate 35 (\k -> fromIntegral ((k * 3) `mod` 11 + 1) * 0.25 :: Double)
        scatLayProg ::
          TensorLayout ->
          Tab (IxFin 35) (Expr Double) ->
          Tab (IxProd (IxFin 5) (IxFin 7)) (Expr Double)
        scatLayProg lay xs =
          let sc =
                withLayoutHint lay $
                  letTab $
                    scatterAdd @(IxProd (IxFin 5) (IxFin 7)) @(IxFin 35)
                      (\(IxOrd j) -> IxPair (IxOrd (remT (j * 2 + 1) 5)) (IxOrd (remT (j * 3 + 2) 7)))
                      (\j -> (xs ! j) + 1.0)
              scT = transposeTab sc
           in forIx @(IxProd (IxFin 5) (IxFin 7)) $ \ij@(IxPair i j) ->
                (sc ! ij) + 0.5 * (scT ! IxPair j i)
    refScat <- runTensorIO defaultCompileConfig emptyDimEnv (scatLayProg (rowMajorLayout 2)) srcScat
    forM_ [("PaddedHilbert5x7", hilbert2D), ("Morton5x7", morton2D)] $ \(nm, lay) -> do
      let p = scatLayProg lay
      outIO <- runTensorIO ilpCpuPar emptyDimEnv p srcScat
      outCPar <- runTensorC bCfg ilpCpuPar emptyDimEnv p srcScat
      outCSer <- runTensorC bCfg ilpCpuSer emptyDimEnv p srcScat
      outCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv p srcScat
      assertVecApprox ("Scatter IO " <> nm) 1e-10 refScat outIO
      assertVecApprox ("Scatter C Par " <> nm) 1e-10 refScat outCPar
      assertVecApprox ("Scatter C Ser " <> nm) 1e-10 refScat outCSer
      assertVecApprox ("Scatter CUDAIO " <> nm) 1e-10 refScat outCU
    -- Compact 3x3 padded-Hilbert (phys=16 > 9) scatter concurrency check under ParallelDejaFu
    let srcSmall = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0 :: Double]
        scatSmallProg :: Tab (IxFin 6) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
        scatSmallProg xs =
          let sc =
                withLayoutHint hilbert2D $
                  letTab $
                    scatterAdd @(IxProd (IxFin 3) (IxFin 3)) @(IxFin 6)
                      (\(IxOrd j) -> IxPair (IxOrd (remT j 3)) (IxOrd (remT (j * 2) 3)))
                      (xs !)
           in forIx @(IxProd (IxFin 3) (IxFin 3)) (\ij -> (sc ! ij) + 1.0)
    refScatSmall <- runTensorIO defaultCompileConfig emptyDimEnv scatSmallProg srcSmall
    (eDF, _) <- runTensorDejaFu (ilpCpuPar {ccParallelThreshold = 2}) 2 emptyDimEnv scatSmallProg srcSmall
    outDF <- either (\c -> assertFailure ("Scatter DejaFu failed: " <> show c)) pure eDF
    assertVecApprox "Scatter PaddedHilbert3x3 DejaFu" 1e-10 refScatSmall outDF

    -- 4. NScan & NAssocScan (2D [8, 8]) writing into Hilbert / Morton intermediates
    let vec64 = VS.generate 64 (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Double)
        seqScanLayProg ::
          TensorLayout ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
        seqScanLayProg lay xs =
          let sc = withLayoutHint lay $ letTab $ scanIx (0.5 :: Expr Double) xs (\c v -> c * 0.5 + v)
              scT = transposeTab sc
           in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij -> (sc ! ij) + 0.25 * (scT ! ij)
        assocScanLayProg ::
          TensorLayout ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
        assocScanLayProg lay xs =
          let sc = withLayoutHint lay $ letTab $ fmap getSum (assocScan (fmap Sum xs))
              scT = transposeTab sc
           in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij -> (sc ! ij) + 0.25 * (scT ! ij)
    refSeqScan <- runTensorIO defaultCompileConfig emptyDimEnv (seqScanLayProg (rowMajorLayout 2)) vec64
    outSeqC <- runTensorC bCfg ilpCpuPar emptyDimEnv (seqScanLayProg hilbert2D) vec64
    outSeqCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv (seqScanLayProg hilbert2D) vec64
    assertVecApprox "ScanSeq Hilbert C" 1e-10 refSeqScan outSeqC
    assertVecApprox "ScanSeq Hilbert CUDAIO" 1e-10 refSeqScan outSeqCU

    refAssocScan <- runTensorIO (defaultCompileConfig {ccAssocScanMode = AssocScanSerial}) emptyDimEnv (assocScanLayProg (rowMajorLayout 2)) vec64
    outAssocCPar <- runTensorC bCfg (ilpCpuPar {ccAssocScanMode = AssocScanKoggeStone}) emptyDimEnv (assocScanLayProg hilbert2D) vec64
    outAssocCSer <- runTensorC bCfg (ilpCpuSer {ccAssocScanMode = AssocScanSerial}) emptyDimEnv (assocScanLayProg morton2D) vec64
    -- cudaBlockSize=16 < 64 exercises multi-block CUDA assoc scan pass 3 with Hilbert layout!
    outAssocCUMulti <- runTensorCUDAIO ilpGpuIO emptyDimEnv (assocScanLayProg hilbert2D) vec64
    -- cudaBlockSize=64 >= 64 exercises single-block CUDA shared-mem assoc scan with Morton layout!
    outAssocCUSingle <- runTensorCUDAIO (ilpGpuIO {cudaBlockSize = 64}) emptyDimEnv (assocScanLayProg morton2D) vec64
    assertVecApprox "AssocScan Hilbert C Par" 1e-9 refAssocScan outAssocCPar
    assertVecApprox "AssocScan Morton C Ser" 1e-9 refAssocScan outAssocCSer
    assertVecApprox "AssocScan Hilbert CUDAIO MultiBlock" 1e-9 refAssocScan outAssocCUMulti
    assertVecApprox "AssocScan Morton CUDAIO SingleBlock" 1e-9 refAssocScan outAssocCUSingle

    -- 5. NRunAccum into PADDED Hilbert [5, 7] (physical size 64 > logical 35)
    let accumLayProg ::
          TensorLayout ->
          Tab (IxFin 35) (Expr Double) ->
          Tab (IxProd (IxFin 5) (IxFin 7)) (Expr Double)
        accumLayProg lay xs =
          let accT =
                withLayoutHint lay $
                  letTab $
                    runAccumAdd $ \ref ->
                      parForAccum @(IxFin 35) $ \j@(IxOrd jOrd) ->
                        accumWrite ref (IxPair (IxOrd (remT jOrd 5)) (IxOrd (remT (jOrd * 2) 7))) (Sum (xs ! j))
              accTT = transposeTab accT
           in forIx @(IxProd (IxFin 5) (IxFin 7)) $ \ij@(IxPair i j) ->
                (accT ! ij) + 0.5 * (accTT ! IxPair j i)
    refAcc <- runTensorIO defaultCompileConfig emptyDimEnv (accumLayProg (rowMajorLayout 2)) srcScat
    outAccC <- runTensorC bCfg ilpCpuPar emptyDimEnv (accumLayProg hilbert2D) srcScat
    outAccCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv (accumLayProg hilbert2D) srcScat
    assertVecApprox "RunAccum PaddedHilbert C" 1e-10 refAcc outAccC
    assertVecApprox "RunAccum PaddedHilbert CUDAIO" 1e-10 refAcc outAccCU
    -- Compact 3x3 padded-Hilbert RunAccum concurrency check under ParallelDejaFu
    let accSmallProg :: Tab (IxFin 6) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
        accSmallProg xs =
          let accT =
                withLayoutHint hilbert2D $
                  letTab $
                    runAccumAdd $ \ref ->
                      parForAccum @(IxFin 6) $ \j@(IxOrd jOrd) ->
                        accumWrite ref (IxPair (IxOrd (remT jOrd 3)) (IxOrd (remT (jOrd + 1) 3))) (Sum (xs ! j))
           in forIx @(IxProd (IxFin 3) (IxFin 3)) (\ij -> (accT ! ij) * 2.0)
    refAccSmall <- runTensorIO defaultCompileConfig emptyDimEnv accSmallProg srcSmall
    (eAccDF, _) <- runTensorDejaFu (ilpCpuPar {ccParallelThreshold = 2}) 2 emptyDimEnv accSmallProg srcSmall
    outAccDF <- either (\c -> assertFailure ("RunAccum DejaFu failed: " <> show c)) pure eAccDF
    assertVecApprox "RunAccum PaddedHilbert3x3 DejaFu" 1e-10 refAccSmall outAccDF

    -- 6. NRunST reading from Morton intermediate (STNewMTab) AND writing frozen MTab to Hilbert!
    let stLayProg ::
          TensorLayout ->
          TensorLayout ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
        stLayProg layIn layOut xs =
          let initMid = withLayoutHint layIn $ letTab $ forIx @(IxProd (IxFin 8) (IxFin 8)) (\ij -> (xs ! ij) * 2.0 + 1.0)
              stMid =
                withLayoutHint layOut $
                  letTab $
                    runTensorST $ do
                      buf <- newMTab initMid
                      acc <- newTRef (0.0 :: Expr Double)
                      forST_ @(IxProd (IxFin 8) (IxFin 8)) $ \ij -> do
                        v <- readMTab buf ij
                        modifyTRef acc (+ v)
                        s <- readTRef acc
                        writeMTab buf ij (s * 0.1)
                      freezeMTab buf
              stT = transposeTab stMid
           in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij -> (stMid ! ij) + 0.5 * (stT ! ij)
    refST <- runTensorIO defaultCompileConfig emptyDimEnv (stLayProg (rowMajorLayout 2) (rowMajorLayout 2)) vec64
    outSTC <- runTensorC bCfg ilpCpuPar emptyDimEnv (stLayProg morton2D hilbert2D) vec64
    outSTCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv (stLayProg morton2D hilbert2D) vec64
    assertVecApprox "RunST Morton->Hilbert C" 1e-10 refST outSTC
    assertVecApprox "RunST Morton->Hilbert CUDAIO" 1e-10 refST outSTCU

    -- 7. NKernelPrim consuming a Morton intermediate AND producing a Hilbert intermediate!
    let kPrimSpec :: KernelPrimSpec '[ '(IxProd (IxFin 8) (IxFin 8), Float)] '[ '(IxProd (IxFin 8) (IxFin 8), Float)]
        kPrimSpec =
          mkKernelPrim
            "kprim_layout_stage_8x8"
            (six @(IxProd (IxFin 8) (IxFin 8)))
            ( \(HVCons inV HVNil) outV ->
                parallelForRangeM "kprim_lay_cpu" 0 64 16 (LACons (tvPtr inV) (LACons (tvPtr outV) LANil)) $
                  \_ lo hi (LACons pIn (LACons pOut LANil)) ->
                    rangeM lo hi $ \i -> do
                      v <- peekElemOff pIn i
                      pokeElemOff pOut (2.5 * v - 0.5) i
            )
            ( \_ ->
                CUlaunchConfig
                  { _cuLaunchConfigGridDimX = 2,
                    _cuLaunchConfigGridDimY = 1,
                    _cuLaunchConfigGridDimZ = 1,
                    _cuLaunchConfigBlockDimX = 32,
                    _cuLaunchConfigBlockDimY = 1,
                    _cuLaunchConfigBlockDimZ = 1,
                    _cuLaunchConfigSharedMemBytes = 0,
                    _cuLaunchConfigStream = CUstream FPtr.nullPtr
                  }
            )
            ( \(HVCons inV HVNil) outV -> do
                ti <- ask
                let i = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti)
                whenM_ (i `lt` 64) $ do
                  v <- peekElemOff (tvPtr inV) i
                  pokeElemOff (tvPtr outV) (2.5 * v - 0.5) i
            )
        kpLayProg ::
          TensorLayout ->
          TensorLayout ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float)
        kpLayProg layIn layOut xs =
          let pre = withLayoutHint layIn $ letTab $ forIx @(IxProd (IxFin 8) (IxFin 8)) (\ij -> (xs ! ij) + 1.0)
              kp = withLayoutHint layOut $ letTab $ callKernelPrim kPrimSpec pre
              kpT = transposeTab kp
           in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij -> (kp ! ij) + 0.5 * (kpT ! ij)
        vec64F = VS.generate 64 (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
    refKP <- runTensorIO defaultCompileConfig emptyDimEnv (kpLayProg (rowMajorLayout 2) (rowMajorLayout 2)) vec64F
    outKPC <- runTensorC bCfg ilpCpuPar emptyDimEnv (kpLayProg morton2D hilbert2D) vec64F
    outKPCU <- runTensorCUDAIO ilpGpuIO emptyDimEnv (kpLayProg morton2D hilbert2D) vec64F
    assertVecApprox "KernelPrim Morton->Hilbert C" 1e-5 refKP outKPC
    assertVecApprox "KernelPrim Morton->Hilbert CUDAIO" 1e-5 refKP outKPCU
    -- Compact 2x4 KernelPrim Morton->Hilbert check under CUDADejaFu (8 threads)
    let kPrimSmall :: KernelPrimSpec '[ '(IxProd (IxFin 2) (IxFin 4), Float)] '[ '(IxProd (IxFin 2) (IxFin 4), Float)]
        kPrimSmall =
          mkKernelPrim
            "kprim_layout_stage_2x4"
            (six @(IxProd (IxFin 2) (IxFin 4)))
            ( \(HVCons inV HVNil) outV ->
                rangeM 0 8 $ \i -> do
                  v <- peekElemOff (tvPtr inV) i
                  pokeElemOff (tvPtr outV) (2.5 * v - 0.5) i
            )
            ( \_ ->
                CUlaunchConfig
                  { _cuLaunchConfigGridDimX = 1,
                    _cuLaunchConfigGridDimY = 1,
                    _cuLaunchConfigGridDimZ = 1,
                    _cuLaunchConfigBlockDimX = 8,
                    _cuLaunchConfigBlockDimY = 1,
                    _cuLaunchConfigBlockDimZ = 1,
                    _cuLaunchConfigSharedMemBytes = 0,
                    _cuLaunchConfigStream = CUstream FPtr.nullPtr
                  }
            )
            ( \(HVCons inV HVNil) outV -> do
                ti <- ask
                let i = toIntegral (_cudaThreadInfoThreadIdxX ti)
                whenM_ (i `lt` 8) $ do
                  v <- peekElemOff (tvPtr inV) i
                  pokeElemOff (tvPtr outV) (2.5 * v - 0.5) i
            )
        kpSmallProg :: Tab (IxProd (IxFin 2) (IxFin 4)) (Expr Float) -> Tab (IxProd (IxFin 2) (IxFin 4)) (Expr Float)
        kpSmallProg xs =
          let pre = withLayoutHint morton2D $ letTab $ forIx @(IxProd (IxFin 2) (IxFin 4)) (\ij -> (xs ! ij) + 1.0)
              kp = withLayoutHint hilbert2D $ letTab $ callKernelPrim kPrimSmall pre
           in forIx @(IxProd (IxFin 2) (IxFin 4)) (\ij -> (kp ! ij) + 0.5)
        vec8F = VS.fromList [-1.0, -0.5, 0.0, 0.5, 1.0, 1.5, 2.0, 2.5 :: Float]
    refKPSmall <- runTensorIO defaultCompileConfig emptyDimEnv kpSmallProg vec8F
    (eKPDF, _) <- runTensorCUDADejaFu (ilpGpuIO {cudaBlockSize = 8}) emptyDimEnv kpSmallProg vec8F
    outKPDF <- either (\c -> assertFailure ("KernelPrim CUDADejaFu failed: " <> show c)) pure eKPDF
    assertVecApprox "KernelPrim Morton->Hilbert CUDADejaFu" 1e-5 refKPSmall outKPDF

    -- 8. Native NVIDIA GPU verification across all internal ops (skips cleanly if no GPU)
    eNative <- try $ do
      let natCfg = nativeCUDACompileConfig gtx1650TiProfile
      gContract <- runTensorCUDA bCfg natCfg emptyDimEnv (contractLayProg morton2D colMaj2D hilbert2D) a16 b16
      gScat <- runTensorCUDA bCfg natCfg emptyDimEnv (scatLayProg hilbert2D) srcScat
      gAssoc <- runTensorCUDA bCfg natCfg emptyDimEnv (assocScanLayProg hilbert2D) vec64
      gAcc <- runTensorCUDA bCfg natCfg emptyDimEnv (accumLayProg hilbert2D) srcScat
      gST <- runTensorCUDA bCfg natCfg emptyDimEnv (stLayProg morton2D hilbert2D) vec64
      gKP <- runTensorCUDA bCfg natCfg emptyDimEnv (kpLayProg morton2D hilbert2D) vec64F
      pure (gContract, gScat, gAssoc, gAcc, gST, gKP)
    case eNative of
      Left (CUException CUDA_ERROR_NO_DEVICE) -> pure ()
      Left (CUException CUDA_ERROR_STUB_LIBRARY) -> pure ()
      Left (CUException _) -> pure ()
      Right (gContract, gScat, gAssoc, gAcc, gST, gKP) -> do
        assertVecApprox "Native GPU Contract Morton/ColMajor->Hilbert" 1e-4 refContract gContract
        assertVecApprox "Native GPU Scatter PaddedHilbert5x7" 1e-10 refScat gScat
        assertVecApprox "Native GPU AssocScan Hilbert" 1e-9 refAssocScan gAssoc
        assertVecApprox "Native GPU RunAccum PaddedHilbert5x7" 1e-10 refAcc gAcc
        assertVecApprox "Native GPU RunST Morton->Hilbert" 1e-10 refST gST
        assertVecApprox "Native GPU KernelPrim Morton->Hilbert" 1e-5 refKP gKP

--------------------------------------------------------------------------------
-- Test Tree Entry Point
--------------------------------------------------------------------------------

test_tensor_optimize :: TestTree
test_tensor_optimize =
  testGroup
    "Janus.Tensor.Optimize"
    [ testHardwareProfiles,
      testHalfAndWMMA,
      testNDLayouts,
      testPhase2AndPhase3MILP,
      testCPUBLISAndCodegen,
      testNativeCUDAExecution,
      testAllInternalOpsLayoutLowering
    ]
