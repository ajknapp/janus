{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Tensor.VirtualFusion
  ( test_tensor_virtual_fusion,
  )
where

import Control.Lens ((&), (.~))
import Data.Complex (Complex (..), magnitude)
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Foreign.Storable (Storable)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

--------------------------------------------------------------------------------
-- Helpers & Configs
--------------------------------------------------------------------------------

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

classicCfg :: CompileConfig
classicCfg = defaultCompileConfig {ccOptBackend = OptClassic, ccUseParallel = True}

ilpCpuCfg :: CompileConfig
ilpCpuCfg = defaultCompileConfig {ccOptBackend = OptILP defaultCPUILPConfig, ccUseParallel = True}

ilpGpuCfg :: CUDACompileConfig
ilpGpuCfg =
  defaultCUDACompileConfig
    { cudaBlockSize = 32,
      cudaTileDim = 4,
      cudaOptBackend = OptILP defaultGPUILPConfig
    }

ilpGpuNativeCfg :: CUDACompileConfig
ilpGpuNativeCfg = nativeCUDACompileConfig a100Profile

assertVecCloseD :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecCloseD lbl tol expected actual = do
  assertEqual (lbl <> " length") (VS.length expected) (VS.length actual)
  let maxErr = VS.maximum (VS.zipWith (\x y -> abs (x - y)) expected actual)
      scale = max 1.0 (VS.maximum (VS.map abs expected))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

assertVecCloseF :: String -> Float -> VS.Vector Float -> VS.Vector Float -> Assertion
assertVecCloseF lbl tol expected actual = do
  assertEqual (lbl <> " length") (VS.length expected) (VS.length actual)
  let maxErr = VS.maximum (VS.zipWith (\x y -> abs (x - y)) expected actual)
      scale = max 1.0 (VS.maximum (VS.map abs expected))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

assertVecCloseCD :: String -> Double -> VS.Vector (Complex Double) -> VS.Vector (Complex Double) -> Assertion
assertVecCloseCD lbl tol expected actual = do
  assertEqual (lbl <> " length") (VS.length expected) (VS.length actual)
  let maxErr = VS.maximum (VS.zipWith (\x y -> magnitude (x - y)) expected actual)
      scale = max 1.0 (VS.maximum (VS.map magnitude expected))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

mkRealSPD :: (Floating a, Storable a) => Int -> VS.Vector a
mkRealSPD n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        val =
          sum
            [ let fi = fromIntegral (((i + 1) * (k + 3)) `mod` 11 - 5) * 0.17
                  fj = fromIntegral (((j + 1) * (k + 3)) `mod` 11 - 5) * 0.17
               in fi * fj
              | k <- [0 .. min (n - 1) 7]
            ]
     in if i == j then val + fromIntegral n * 0.4 + 2.5 else val

--------------------------------------------------------------------------------
-- Test Suite
--------------------------------------------------------------------------------

test_tensor_virtual_fusion :: TestTree
test_tensor_virtual_fusion =
  testGroup
    "Janus.Tensor.VirtualFusion"
    [ testBLISVirtualRealAndComplex,
      testBLISVirtualLevel12AndSemiring,
      testCUDAVirtualWMMAMultiAxis,
      testZeroCopyReindexAndIsoProd,
      testFusedTiledTranspose,
      testMultiBlockAssocScanCUDA,
      testKernelPrimInPlaceVirtualInit,
      testPhase1CostModelCalibration
    ]

--------------------------------------------------------------------------------
-- 1. CPU BLIS Virtual Prologue + Direct L2-Tile Epilogue (Real, Complex, IxDyn)
--------------------------------------------------------------------------------

testBLISVirtualRealAndComplex :: TestTree
testBLISVirtualRealAndComplex =
  testCase "CPU BLIS virtual prologue & L2-tile epilogue (Real 32/65, Complex, IxDyn, SIMD)" $ do
    bCfg <- getBuildCfg

    -- (a) Real Double 32x32 with virtual prologues on BOTH A & B + virtual output epilogue
    let prog32 ::
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double)
        prog32 a b =
          let aVirt = forIx @(IxProd (IxFin 32) (IxFin 32)) $ \ij -> (a ! ij) * 1.75 + 0.25
              bVirt = forIx @(IxProd (IxFin 32) (IxFin 32)) $ \ij -> (b ! ij) * 0.5 - 0.125
              c = matmul aVirt bVirt
           in forIx @(IxProd (IxFin 32) (IxFin 32)) $ \ij -> (c ! ij) * 0.25 + 1.0
        plan32 = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn prog32)
    assertEqual "Real 32x32 virtual BLIS cpScratchBytes == 0" 0 (cpScratchBytes plan32)
    assertEqual "Real 32x32 virtual BLIS collapses to 1 cluster" 1 (length (cpClusters plan32))
    cSrc32 <- showTensorFnC ilpCpuCfg emptyDimEnv "virtual_blis_32" prog32
    assertBool "Real 32x32 virtual BLIS emits SIMD intrinsics" ("_mm" `isInfixOf` cSrc32)

    let a32 = VS.generate (32 * 32) (\k -> fromIntegral ((k * 7) `mod` 19 - 9) * 0.11 :: Double)
        b32 = VS.generate (32 * 32) (\k -> fromIntegral ((k * 5) `mod` 17 - 8) * 0.13 :: Double)
    ref32 <- runTensorIO classicCfg emptyDimEnv prog32 a32 b32
    cOut32 <- runTensorC bCfg ilpCpuCfg emptyDimEnv prog32 a32 b32
    portOut32 <- runTensorC bCfg (ilpCpuCfg {ccEnableSIMD = False}) emptyDimEnv prog32 a32 b32
    cuOut32 <- runTensorCUDAIO ilpGpuCfg emptyDimEnv prog32 a32 b32
    assertVecCloseD "Real 32x32 C OptILP" 1e-11 ref32 cOut32
    assertVecCloseD "Real 32x32 PortableC OptILP" 1e-11 ref32 portOut32
    assertVecCloseD "Real 32x32 CUDAIO OptILP" 1e-11 ref32 cuOut32

    -- (b) Non-multiple 65x65 Real Double (exercises edge tiles & parallel BLIS virtual packing)
    let prog65 ::
          Tab (IxProd (IxFin 65) (IxFin 65)) (Expr Double) ->
          Tab (IxProd (IxFin 65) (IxFin 65)) (Expr Double) ->
          Tab (IxProd (IxFin 65) (IxFin 65)) (Expr Double)
        prog65 a b =
          let aVirt = forIx @(IxProd (IxFin 65) (IxFin 65)) $ \ij -> (a ! ij) * 1.2 - 0.3
              bVirt = forIx @(IxProd (IxFin 65) (IxFin 65)) $ \ij -> (b ! ij) * 0.8 + 0.1
              c = matmul aVirt bVirt
           in forIx @(IxProd (IxFin 65) (IxFin 65)) $ \ij -> (c ! ij) + 0.5
        plan65 = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn prog65)
        a65 = VS.generate (65 * 65) (\k -> fromIntegral ((k * 11) `mod` 23 - 11) * 0.07 :: Double)
        b65 = VS.generate (65 * 65) (\k -> fromIntegral ((k * 13) `mod` 29 - 14) * 0.06 :: Double)
    assertEqual "Real 65x65 virtual BLIS cpScratchBytes == 0" 0 (cpScratchBytes plan65)
    ref65 <- runTensorIO classicCfg emptyDimEnv prog65 a65 b65
    cOut65 <- runTensorC bCfg ilpCpuCfg emptyDimEnv prog65 a65 b65
    assertVecCloseD "Real 65x65 C OptILP" 1e-10 ref65 cOut65

    -- (c) Complex Double 24x24: matmul (conjT a) (scale b) + epilogue
    let progC ::
          Tab (IxProd (IxFin 24) (IxFin 24)) (Expr (Complex Double)) ->
          Tab (IxProd (IxFin 24) (IxFin 24)) (Expr (Complex Double)) ->
          Tab (IxProd (IxFin 24) (IxFin 24)) (Expr (Complex Double))
        progC a b =
          let aVirt = forIx @(IxProd (IxFin 24) (IxFin 24)) $ \ij -> conjT (a ! ij)
              bVirt = forIx @(IxProd (IxFin 24) (IxFin 24)) $ \ij -> (b ! ij) * lit (1.5 :+ (-0.5))
              c = matmul aVirt bVirt
           in forIx @(IxProd (IxFin 24) (IxFin 24)) $ \ij -> (c ! ij) + lit (0.25 :+ 0.75)
        planC = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn progC)
        ca24 = VS.generate (24 * 24) (\k -> (fromIntegral ((k * 3) `mod` 11 - 5) * 0.1) :+ (fromIntegral ((k * 7) `mod` 9 - 4) * 0.1))
        cb24 = VS.generate (24 * 24) (\k -> (fromIntegral ((k * 5) `mod` 13 - 6) * 0.1) :+ (fromIntegral ((k * 2) `mod` 7 - 3) * 0.1))
    assertEqual "Complex 24x24 virtual BLIS cpScratchBytes == 0" 0 (cpScratchBytes planC)
    refC <- runTensorIO classicCfg emptyDimEnv progC ca24 cb24
    cOutC <- runTensorC bCfg ilpCpuCfg emptyDimEnv progC ca24 cb24
    cuOutC <- runTensorCUDAIO ilpGpuCfg emptyDimEnv progC ca24 cb24
    assertVecCloseCD "Complex 24x24 C OptILP" 1e-11 refC cOutC
    assertVecCloseCD "Complex 24x24 CUDAIO OptILP" 1e-11 refC cuOutC

    -- (d) Dynamic IxDyn (M=18, K=14, N=12) virtual prologue + epilogue
    let progDyn ::
          Tab (IxProd (IxDyn "M") (IxDyn "K")) (Expr Double) ->
          Tab (IxProd (IxDyn "K") (IxDyn "N")) (Expr Double) ->
          Tab (IxProd (IxDyn "M") (IxDyn "N")) (Expr Double)
        progDyn a b =
          let aV = forIx @(IxProd (IxDyn "M") (IxDyn "K")) $ \ik -> (a ! ik) * 2.0 - 0.5
              bV = forIx @(IxProd (IxDyn "K") (IxDyn "N")) $ \kn -> (b ! kn) + 0.25
              c = matmul aV bV
           in forIx @(IxProd (IxDyn "M") (IxDyn "N")) $ \mn -> (c ! mn) * 0.5
        dEnv = bindDim "M" 18 (bindDim "K" 14 (bindDim "N" 12 emptyDimEnv))
        aDyn = VS.generate (18 * 14) (\k -> fromIntegral ((k * 5) `mod` 13 - 6) * 0.1 :: Double)
        bDyn = VS.generate (14 * 12) (\k -> fromIntegral ((k * 7) `mod` 11 - 5) * 0.1 :: Double)
    refDyn <- runTensorIO classicCfg dEnv progDyn aDyn bDyn
    cOutDyn <- runTensorC bCfg ilpCpuCfg dEnv progDyn aDyn bDyn
    cuOutDyn <- runTensorCUDAIO ilpGpuCfg dEnv progDyn aDyn bDyn
    assertVecCloseD "IxDyn virtual BLIS C OptILP" 1e-11 refDyn cOutDyn
    assertVecCloseD "IxDyn virtual BLIS CUDAIO OptILP" 1e-11 refDyn cuOutDyn

--------------------------------------------------------------------------------
-- 2. Level-1/2 BLIS (dot, vdot, matvec, vecmat, trace) & Semiring Tiled Virtual
--------------------------------------------------------------------------------

testBLISVirtualLevel12AndSemiring :: TestTree
testBLISVirtualLevel12AndSemiring =
  testCase "Virtual Level-1/2 BLIS (dot, vdot, matvec, vecmat, trace) & LogSR/TropicalMinSR" $ do
    bCfg <- getBuildCfg
    let x32 = VS.generate 32 (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.2 :: Double)
        y32 = VS.generate 32 (\k -> fromIntegral ((k * 5) `mod` 13 - 6) * 0.15 :: Double)
        m32 = VS.generate (32 * 32) (\k -> fromIntegral ((k * 7) `mod` 17 - 8) * 0.1 :: Double)

    -- dot on virtual operands
    let dotProg :: Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double) -> Expr Double
        dotProg x y = dot (forIx (\i -> (x ! i) * 2.0 + 1.0)) (forIx (\i -> (y ! i) * 0.5))
        planDot = optimizeToClusterPlan (defaultCPUILPConfig {ilpFallbackOnTimeout = False}) defaultPlanConfig emptyDimEnv (buildTensorFn dotProg)
    assertEqual "virtual dot cpScratchBytes == 0" 0 (cpScratchBytes planDot)
    refDot <- runTensorIO classicCfg emptyDimEnv dotProg x32 y32
    cDot <- runTensorC bCfg ilpCpuCfg emptyDimEnv dotProg x32 y32
    cuDot <- runTensorCUDAIO ilpGpuCfg emptyDimEnv dotProg x32 y32
    assertVecCloseD "virtual dot C" 1e-12 (VS.singleton refDot) (VS.singleton cDot)
    assertVecCloseD "virtual dot CUDAIO" 1e-12 (VS.singleton refDot) (VS.singleton cuDot)

    -- vdot (Complex) on virtual operands
    let zx16 = VS.generate 16 (\k -> (fromIntegral (k - 7) * 0.15) :+ (fromIntegral ((k * 3) `mod` 9 - 4) * 0.2))
        zy16 = VS.generate 16 (\k -> (fromIntegral ((k * 5) `mod` 11 - 5) * 0.1) :+ (fromIntegral (k - 8) * 0.12))
        vdotProg :: Tab (IxFin 16) (Expr (Complex Double)) -> Tab (IxFin 16) (Expr (Complex Double)) -> Expr (Complex Double)
        vdotProg x y =
          vdot
            (forIx (\i -> (x ! i) * lit (1.0 :+ 0.5)))
            (forIx (\i -> (y ! i) + lit (0.2 :+ (-0.3))))
        planVdot = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn vdotProg)
    assertEqual "virtual vdot cpScratchBytes == 0" 0 (cpScratchBytes planVdot)
    refVdot <- runTensorIO classicCfg emptyDimEnv vdotProg zx16 zy16
    cVdot <- runTensorC bCfg ilpCpuCfg emptyDimEnv vdotProg zx16 zy16
    assertVecCloseCD "virtual vdot C" 1e-12 (VS.singleton refVdot) (VS.singleton cVdot)

    -- matvec & vecmat on virtual operands (packs virtual vector x once!)
    let mvProg :: Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) -> Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double)
        mvProg a x = matvec (forIx (\ij -> (a ! ij) * 1.5)) (forIx (\i -> (x ! i) + 0.5))
        vmProg :: Tab (IxFin 32) (Expr Double) -> Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) -> Tab (IxFin 32) (Expr Double)
        vmProg x a = vecmat (forIx (\i -> (x ! i) + 0.25)) (forIx (\ij -> (a ! ij) * 0.75))
        planMv = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn mvProg)
        planVm = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn vmProg)
    assertEqual "virtual matvec cpScratchBytes == 0" 0 (cpScratchBytes planMv)
    assertEqual "virtual vecmat cpScratchBytes == 0" 0 (cpScratchBytes planVm)
    refMv <- runTensorIO classicCfg emptyDimEnv mvProg m32 x32
    cMv <- runTensorC bCfg ilpCpuCfg emptyDimEnv mvProg m32 x32
    cuMv <- runTensorCUDAIO ilpGpuCfg emptyDimEnv mvProg m32 x32
    assertVecCloseD "virtual matvec C" 1e-11 refMv cMv
    assertVecCloseD "virtual matvec CUDAIO" 1e-11 refMv cuMv
    refVm <- runTensorIO classicCfg emptyDimEnv vmProg x32 m32
    cVm <- runTensorC bCfg ilpCpuCfg emptyDimEnv vmProg x32 m32
    cuVm <- runTensorCUDAIO ilpGpuCfg emptyDimEnv vmProg x32 m32
    assertVecCloseD "virtual vecmat C" 1e-11 refVm cVm
    assertVecCloseD "virtual vecmat CUDAIO" 1e-11 refVm cuVm

    -- trace on virtual NFor matrix
    let trProg :: Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) -> Expr Double
        trProg a = trace (forIx (\ij -> (a ! ij) * 2.0 + 1.0))
        planTr = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn trProg)
    assertEqual "virtual trace cpScratchBytes == 0" 0 (cpScratchBytes planTr)
    refTr <- runTensorIO classicCfg emptyDimEnv trProg m32
    cTr <- runTensorC bCfg ilpCpuCfg emptyDimEnv trProg m32
    cuTr <- runTensorCUDAIO ilpGpuCfg emptyDimEnv trProg m32
    assertVecCloseD "virtual trace C" 1e-12 (VS.singleton refTr) (VS.singleton cTr)
    assertVecCloseD "virtual trace CUDAIO" 1e-12 (VS.singleton refTr) (VS.singleton cuTr)

    -- Generic semirings (LogSR & TropicalMinSR) tiled virtual contraction
    let a16 = VS.generate (16 * 16) (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.2 :: Double)
        b16 = VS.generate (16 * 16) (\k -> fromIntegral ((k * 5) `mod` 9 - 4) * 0.2 :: Double)
        logProg ::
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
        logProg a b =
          let aV = forIx (\ij -> (a ! ij) * 0.5 + 0.1)
              bV = forIx (\ij -> (b ! ij) * 0.5 - 0.1)
              c = contractWith @LogSR $ \(i :: Axis (IxFin 16)) (j :: Axis (IxFin 16)) ->
                sumOver $ \(k :: Axis (IxFin 16)) -> ind aV i k .* ind bV k j
           in forIx (\ij -> (c ! ij) + 0.25)
        tropProg ::
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
        tropProg a b =
          let aV = forIx (\ij -> (a ! ij) + 1.0)
              bV = forIx (\ij -> (b ! ij) + 2.0)
              c = contractWith @TropicalMinSR $ \(i :: Axis (IxFin 16)) (j :: Axis (IxFin 16)) ->
                sumOver $ \(k :: Axis (IxFin 16)) -> ind aV i k .* ind bV k j
           in forIx (\ij -> (c ! ij) * 0.5)
        planLog = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn logProg)
        planTrop = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn tropProg)
    assertEqual "LogSR virtual cpScratchBytes == 0" 0 (cpScratchBytes planLog)
    assertEqual "TropicalMinSR virtual cpScratchBytes == 0" 0 (cpScratchBytes planTrop)
    refLog <- runTensorIO classicCfg emptyDimEnv logProg a16 b16
    cLog <- runTensorC bCfg ilpCpuCfg emptyDimEnv logProg a16 b16
    cuLog <- runTensorCUDAIO ilpGpuCfg emptyDimEnv logProg a16 b16
    assertVecCloseD "LogSR virtual C" 1e-11 refLog cLog
    assertVecCloseD "LogSR virtual CUDAIO" 1e-11 refLog cuLog
    refTrop <- runTensorIO classicCfg emptyDimEnv tropProg a16 b16
    cTrop <- runTensorC bCfg ilpCpuCfg emptyDimEnv tropProg a16 b16
    cuTrop <- runTensorCUDAIO ilpGpuCfg emptyDimEnv tropProg a16 b16
    assertVecCloseD "TropicalMinSR virtual C" 1e-12 refTrop cTrop
    assertVecCloseD "TropicalMinSR virtual CUDAIO" 1e-12 refTrop cuTrop

--------------------------------------------------------------------------------
-- 3. CUDA Virtual Prologue, WMMA TF32, & Multi-Axis 4D Tiled GEMM
--------------------------------------------------------------------------------

testCUDAVirtualWMMAMultiAxis :: TestTree
testCUDAVirtualWMMAMultiAxis =
  testCase "CUDA virtual prologue (__shared__ + WMMA TF32) & 4D multi-axis tiled GEMM" $ do
    bCfg <- getBuildCfg

    -- (a) 2D Float 32x32 matmul with virtual NFor prologue on GPU OptILP
    let mmF32 ::
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float) ->
          Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float)
        mmF32 a b =
          let aV = forIx @(IxProd (IxFin 32) (IxFin 32)) $ \ij -> (a ! ij) * 1.5 + 0.25
              bV = forIx @(IxProd (IxFin 32) (IxFin 32)) $ \ij -> (b ! ij) - 0.125
           in matmul aV bV
        gpuPlan32 = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn mmF32)
    assertEqual "CUDA 2D virtual GEMM cpScratchBytes == 0" 0 (cpScratchBytes gpuPlan32)
    assertEqual "CUDA 2D virtual GEMM collapses to 1 cluster" 1 (length (cpClusters gpuPlan32))

    let cuSrcReg = showTensorFnCUDA ilpGpuNativeCfg emptyDimEnv mmF32
        wmmaCfg = ilpGpuNativeCfg {cudaPrecisionPolicy = PrecisionAllowTF32}
        cuSrcWmma = showTensorFnCUDA wmmaCfg emptyDimEnv mmF32
    assertBool "CUDA virtual GEMM emits __shared__" (any ("__shared__" `isInfixOf`) cuSrcReg)
    assertBool "CUDA virtual WMMA TF32 emits wmma::mma_sync" (any ("wmma::mma_sync" `isInfixOf`) cuSrcWmma)
    assertBool "CUDA virtual WMMA TF32 emits __shared__" (any ("__shared__" `isInfixOf`) cuSrcWmma)

    let aF32 = VS.generate (32 * 32) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
        bF32 = VS.generate (32 * 32) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Float)
    refF32 <- runTensorIO classicCfg emptyDimEnv mmF32 aF32 bF32
    cuRegF32 <- runTensorCUDAIO ilpGpuCfg emptyDimEnv mmF32 aF32 bF32
    cuWmmaF32 <- runTensorCUDAIO (ilpGpuCfg {cudaPrecisionPolicy = PrecisionAllowTF32}) emptyDimEnv mmF32 aF32 bF32
    assertVecCloseF "CUDA virtual RegTiled GEMM" 1e-4 refF32 cuRegF32
    assertVecCloseF "CUDA virtual WMMA TF32 GEMM" 5e-3 refF32 cuWmmaF32

    -- Small 8x8 virtual GEMM under CUDADejaFu for race-freedom verification
    let mmSmall ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float)
        mmSmall a b =
          let aV = forIx (\ij -> (a ! ij) * 2.0 + 0.5)
              bV = forIx (\ij -> (b ! ij) - 0.25)
           in forIx (\ij -> (matmul aV bV ! ij) + 1.0)
        a8 = VS.generate 64 (\k -> fromIntegral ((k * 3) `mod` 7 - 3) * 0.2 :: Float)
        b8 = VS.generate 64 (\k -> fromIntegral ((k * 5) `mod` 7 - 3) * 0.2 :: Float)
    ref8 <- runTensorIO classicCfg emptyDimEnv mmSmall a8 b8
    (eDF8, _) <- runTensorCUDADejaFu (ilpGpuCfg {cudaBlockSize = 4, cudaTileDim = 2}) emptyDimEnv mmSmall a8 b8
    df8 <- either (\c -> assertFailure ("CUDA virtual GEMM DejaFu failed: " <> show c)) pure eDF8
    assertVecCloseF "CUDA virtual GEMM DejaFu" 1e-4 ref8 df8

    -- (b) 4D Multi-axis batched contraction [B=2, H=3, M=8, K=8] x [B=2, H=3, K=8, N=8]
    --     with virtual NFor prologue (verifies multi-axis CUDAIndexMap + __shared__!)
    let attn4D ::
          Tab (IxProd (IxFin 2) (IxProd (IxFin 3) (IxProd (IxFin 8) (IxFin 8)))) (Expr Float) ->
          Tab (IxProd (IxFin 2) (IxProd (IxFin 3) (IxProd (IxFin 8) (IxFin 8)))) (Expr Float) ->
          Tab (IxProd (IxFin 2) (IxProd (IxFin 3) (IxProd (IxFin 8) (IxFin 8)))) (Expr Float)
        attn4D q k =
          let qV = forIx (\ix -> (q ! ix) * 0.35 + 0.1)
              kV = forIx (\ix -> (k ! ix) * 0.5 - 0.1)
           in contract $ \(b :: Axis (IxFin 2)) (h :: Axis (IxFin 3)) (m :: Axis (IxFin 8)) (n :: Axis (IxFin 8)) ->
                sumOver $ \(d :: Axis (IxFin 8)) -> ind qV b h m d .* ind kV b h d n
        plan4D = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn attn4D)
        cuSrc4D = showTensorFnCUDA ilpGpuNativeCfg emptyDimEnv attn4D
        n4D = 2 * 3 * 8 * 8
        qVec = VS.generate n4D (\i -> fromIntegral ((i * 7) `mod` 13 - 6) * 0.1 :: Float)
        kVec = VS.generate n4D (\i -> fromIntegral ((i * 5) `mod` 11 - 5) * 0.1 :: Float)
    assertEqual "4D multi-axis CUDA virtual GEMM cpScratchBytes == 0" 0 (cpScratchBytes plan4D)
    assertBool "4D multi-axis CUDA GEMM uses __shared__ tiled path" (any ("__shared__" `isInfixOf`) cuSrc4D)
    ref4D <- runTensorIO classicCfg emptyDimEnv attn4D qVec kVec
    c4D <- runTensorC bCfg ilpCpuCfg emptyDimEnv attn4D qVec kVec
    cu4D <- runTensorCUDAIO ilpGpuCfg emptyDimEnv attn4D qVec kVec
    assertVecCloseF "4D multi-axis C OptILP" 1e-4 ref4D c4D
    assertVecCloseF "4D multi-axis CUDAIO OptILP" 1e-4 ref4D cu4D

--------------------------------------------------------------------------------
-- 4. Zero-Copy Ordinal-Identity NReindex & IsoProd Batched Transpose Absorption
--------------------------------------------------------------------------------

testZeroCopyReindexAndIsoProd :: TestTree
testZeroCopyReindexAndIsoProd =
  testCase "Zero-copy ordinal-identity NReindex (solveLinear/choleskySolve) & IsoProd absorption" $ do
    bCfg <- getBuildCfg

    -- (a) choleskySolve & luSolve wrap vectors with IsoUnitRInv / IsoUnitR;
    --     verify zero extra NReindex manifest buffers under OptILP!
    let cholSolveProg ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxFin 8) (Expr Double) ->
          Tab (IxFin 8) (Expr Double)
        cholSolveProg a b = choleskySolve a b
        planCholSolve = optimizeToClusterPlan (defaultCPUILPConfig {ilpFallbackOnTimeout = False}) defaultPlanConfig emptyDimEnv (buildTensorFn cholSolveProg)
        nForClusters = length [() | ClusterFor {} <- cpClusters planCholSolve]
    assertEqual "choleskySolve has 0 NReindex ClusterFor copy clusters" 0 nForClusters
    let spd8 = mkRealSPD @Double 8
        rhs8 = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.5 :: Double)
    refCS <- runTensorIO classicCfg emptyDimEnv cholSolveProg spd8 rhs8
    cCS <- runTensorC bCfg ilpCpuCfg emptyDimEnv cholSolveProg spd8 rhs8
    cuCS <- runTensorCUDAIO ilpGpuCfg emptyDimEnv cholSolveProg spd8 rhs8
    assertVecCloseD "choleskySolve OptILP C" 1e-10 refCS cCS
    assertVecCloseD "choleskySolve OptILP CUDAIO" 1e-10 refCS cuCS

    -- (b) IsoProd batched transpose absorbed directly into NContract (zero copy!)
    let batchTransMatmul ::
          Tab (IxProd (IxFin 2) (IxProd (IxFin 8) (IxFin 8))) (Expr Double) ->
          Tab (IxProd (IxFin 2) (IxProd (IxFin 8) (IxFin 8))) (Expr Double) ->
          Tab (IxProd (IxFin 2) (IxProd (IxFin 8) (IxFin 8))) (Expr Double)
        batchTransMatmul a b =
          let bT = reindex (MorphIso (IsoProd (IsoRefl (six @(IxFin 2))) (IsoSwap (six @(IxFin 8)) (six @(IxFin 8))))) b
           in contract $ \(bi :: Axis (IxFin 2)) (i :: Axis (IxFin 8)) (j :: Axis (IxFin 8)) ->
                sumOver $ \(k :: Axis (IxFin 8)) -> ind a bi i k .* ind bT bi k j
        planBT = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn batchTransMatmul)
        planBTGpu = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn batchTransMatmul)
    assertEqual "IsoProd batched transpose absorbed on CPU (0 scratch)" 0 (cpScratchBytes planBT)
    assertEqual "IsoProd batched transpose absorbed on CPU (1 cluster)" 1 (length (cpClusters planBT))
    assertEqual "IsoProd batched transpose absorbed on GPU (0 scratch)" 0 (cpScratchBytes planBTGpu)
    let ba = VS.generate (2 * 8 * 8) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Double)
        bb = VS.generate (2 * 8 * 8) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Double)
    refBT <- runTensorIO classicCfg emptyDimEnv batchTransMatmul ba bb
    cBT <- runTensorC bCfg ilpCpuCfg emptyDimEnv batchTransMatmul ba bb
    cuBT <- runTensorCUDAIO ilpGpuCfg emptyDimEnv batchTransMatmul ba bb
    assertVecCloseD "IsoProd batched transpose C" 1e-11 refBT cBT
    assertVecCloseD "IsoProd batched transpose CUDAIO" 1e-11 refBT cuBT

--------------------------------------------------------------------------------
-- 5. Fused Small-Tile 2D Transpose (CPU L1 & CUDA __shared__)
--------------------------------------------------------------------------------

testFusedTiledTranspose :: TestTree
testFusedTiledTranspose =
  testCase "Fused L1/__shared__ 2D transpose with virtual producer & consumer (32x48)" $ do
    bCfg <- getBuildCfg
    let fTrans ::
          Tab (IxProd (IxFin 32) (IxFin 48)) (Expr Double) ->
          Tab (IxProd (IxFin 48) (IxFin 32)) (Expr Double)
        fTrans a =
          let aV = forIx @(IxProd (IxFin 32) (IxFin 48)) $ \ij -> (a ! ij) * 2.0 + 0.5
              t = transposeTab aV
           in forIx @(IxProd (IxFin 48) (IxFin 32)) $ \ji -> (t ! ji) * 0.25 - 1.0
        planCpu = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn fTrans)
        planGpu = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn fTrans)
        cuSrcT = showTensorFnCUDA ilpGpuNativeCfg emptyDimEnv fTrans
    assertEqual "Fused transpose CPU cpScratchBytes == 0" 0 (cpScratchBytes planCpu)
    assertEqual "Fused transpose CPU 1 cluster" 1 (length (cpClusters planCpu))
    assertEqual "Fused transpose GPU cpScratchBytes == 0" 0 (cpScratchBytes planGpu)
    assertBool "Fused transpose CUDA emits __shared__ tile" (any ("__shared__" `isInfixOf`) cuSrcT)

    let aMat = VS.generate (32 * 48) (\k -> fromIntegral ((k * 11) `mod` 29 - 14) * 0.1 :: Double)
    refT <- runTensorIO classicCfg emptyDimEnv fTrans aMat
    cT <- runTensorC bCfg ilpCpuCfg emptyDimEnv fTrans aMat
    cuT <- runTensorCUDAIO ilpGpuCfg emptyDimEnv fTrans aMat
    assertVecCloseD "Fused transpose 32x48 C OptILP" 1e-12 refT cT
    assertVecCloseD "Fused transpose 32x48 CUDAIO OptILP" 1e-12 refT cuT

    -- 16x16 fused transpose under CUDADejaFu (race-freedom check!)
    let fTrans16 ::
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
          Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float)
        fTrans16 a =
          let t = transposeTab (forIx (\ij -> (a ! ij) + 1.0))
           in forIx (\ji -> (t ! ji) * 0.5)
        a16 = VS.generate 256 (\k -> fromIntegral k * 0.1 :: Float)
    refT16 <- runTensorIO classicCfg emptyDimEnv fTrans16 a16
    (eDFT, _) <- runTensorCUDADejaFu (ilpGpuCfg {cudaBlockSize = 16}) emptyDimEnv fTrans16 a16
    dfT16 <- either (\c -> assertFailure ("Fused transpose DejaFu failed: " <> show c)) pure eDFT
    assertVecCloseF "Fused transpose 16x16 CUDADejaFu" 1e-5 refT16 dfT16

--------------------------------------------------------------------------------
-- 6. Multi-Block CUDA ClusterAssocScan with Fused preBs & postBs
--------------------------------------------------------------------------------

testMultiBlockAssocScanCUDA :: TestTree
testMultiBlockAssocScanCUDA =
  testCase "Multi-block CUDA ClusterAssocScan with fused pre/post epilogues" $ do
    bCfg <- getBuildCfg
    let scanProg :: Tab (IxFin 128) (Expr Double) -> Tab (IxFin 128) (Expr Double)
        scanProg x =
          let pre = forIx @(IxFin 128) $ \i -> (x ! i) * 2.0 - 0.5
              sc = assocScanIx (Proxy @AddOp) pre
           in forIx @(IxFin 128) $ \i -> (sc ! i) * 0.25 + 1.0
        planScan = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn scanProg)
        xs128 = VS.generate 128 (\i -> fromIntegral ((i * 7) `mod` 13 - 6) * 0.1 :: Double)
    assertEqual "Multi-block AssocScan collapses to 1 cluster" 1 (length (cpClusters planScan))
    refSc <- runTensorIO classicCfg emptyDimEnv scanProg xs128
    cSc <- runTensorC bCfg ilpCpuCfg emptyDimEnv scanProg xs128
    -- cudaBlockSize = 16 -> 8 blocks, exercising fused 3-pass multi-block Kogge-Stone!
    cuSc <- runTensorCUDAIO (ilpGpuCfg {cudaBlockSize = 16}) emptyDimEnv scanProg xs128
    assertVecCloseD "Multi-block AssocScan C OptILP" 1e-11 refSc cSc
    assertVecCloseD "Multi-block AssocScan CUDAIO (8 blocks)" 1e-11 refSc cuSc

    -- Small 24-element 3-block scan under CUDADejaFu
    let scan24 :: Tab (IxFin 24) (Expr Double) -> Tab (IxFin 24) (Expr Double)
        scan24 x =
          let sc = assocScanIx (Proxy @AddOp) (forIx (\i -> (x ! i) + 0.5))
           in forIx (\i -> (sc ! i) * 2.0)
        xs24 = VS.generate 24 (\i -> fromIntegral (i - 12) * 0.25 :: Double)
    ref24 <- runTensorIO classicCfg emptyDimEnv scan24 xs24
    (eDF24, _) <- runTensorCUDADejaFu (ilpGpuCfg {cudaBlockSize = 8}) emptyDimEnv scan24 xs24
    df24 <- either (\c -> assertFailure ("Multi-block AssocScan DejaFu failed: " <> show c)) pure eDF24
    assertVecCloseD "Multi-block AssocScan CUDADejaFu (3 blocks)" 1e-11 ref24 df24

--------------------------------------------------------------------------------
-- 7. NKernelPrim In-Place Virtual Input Init (cholesky, luFactor, eigh, trsm)
--------------------------------------------------------------------------------

testKernelPrimInPlaceVirtualInit :: TestTree
testKernelPrimInPlaceVirtualInit =
  testCase "NKernelPrim in-place virtual input init (cholesky, luFactor, eigh, trsm)" $ do
    bCfg <- getBuildCfg
    let a8 = mkRealSPD @Double 8
        b8 = VS.generate (8 * 4) (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.25 :: Double)

    -- (a) cholesky on virtual symmetrized SPD matrix
    let cholVirt ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
        cholVirt a =
          let sym = forIx @(IxProd (IxFin 8) (IxFin 8)) $ \(IxPair i j) ->
                0.5 * ((a ! IxPair i j) + (a ! IxPair j i))
           in cholesky sym
        planChol = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn cholVirt)
        planCholGpu = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn cholVirt)
    assertEqual "cholesky virtual input fuses into 1 cluster (CPU)" 1 (length (cpClusters planChol))
    assertEqual "cholesky virtual input fuses into 1 cluster (GPU)" 1 (length (cpClusters planCholGpu))
    assertBool "cholesky virtual input has non-empty fused in-place init" $
      any
        ( \case
            ClusterKernelPrim {ckpArgPrologues = ps} -> not (IM.null ps)
            ClusterRunST {crstInlinedInits = ps} -> not (IM.null ps)
            ClusterRunSTMulti {crsmInlinedInits = ps} -> not (IM.null ps)
            _ -> False
        )
        (cpClusters planChol)
    assertBool "cholesky virtual input allocates 0 intermediate slots" (Map.null (cpSlots planChol))
    refChol <- runTensorIO classicCfg emptyDimEnv cholVirt a8
    cChol <- runTensorC bCfg ilpCpuCfg emptyDimEnv cholVirt a8
    cuChol <- runTensorCUDAIO ilpGpuCfg emptyDimEnv cholVirt a8
    assertVecCloseD "cholesky virtual init C" 1e-11 refChol cChol
    assertVecCloseD "cholesky virtual init CUDAIO" 1e-11 refChol cuChol
    (eDFChol, _) <- runTensorCUDADejaFu (ilpGpuCfg {cudaBlockSize = 8}) emptyDimEnv cholVirt a8
    dfChol <- either (\c -> assertFailure ("cholesky virtual init DejaFu failed: " <> show c)) pure eDFChol
    assertVecCloseD "cholesky virtual init CUDADejaFu" 1e-11 refChol dfChol

    -- (b) luFactor on virtual scaled matrix
    let luVirt ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
        luVirt a = fst (luFactor (forIx (\ij -> (a ! ij) * 2.0)))
        planLu = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn luVirt)
    assertEqual "luFactor virtual input fuses into 1 cluster" 1 (length (cpClusters planLu))
    refLu <- runTensorIO classicCfg emptyDimEnv luVirt a8
    cLu <- runTensorC bCfg ilpCpuCfg emptyDimEnv luVirt a8
    cuLu <- runTensorCUDAIO ilpGpuCfg emptyDimEnv luVirt a8
    assertVecCloseD "luFactor virtual init C" 1e-10 refLu cLu
    assertVecCloseD "luFactor virtual init CUDAIO" 1e-10 refLu cuLu

    -- (c) eigh on virtual symmetrized matrix (in-place init into Q output buffer)
    let eighVirt ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxFin 8) (Expr Double)
        eighVirt a =
          let sym = forIx @(IxProd (IxFin 8) (IxFin 8)) $ \(IxPair i j) ->
                0.5 * ((a ! IxPair i j) + (a ! IxPair j i))
           in fst (eigh sym)
        planEigh = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn eighVirt)
    assertEqual "eigh virtual input fuses into 1 cluster" 1 (length (cpClusters planEigh))
    refEigh <- runTensorIO classicCfg emptyDimEnv eighVirt a8
    cEigh <- runTensorC bCfg ilpCpuCfg emptyDimEnv eighVirt a8
    cuEigh <- runTensorCUDAIO ilpGpuCfg emptyDimEnv eighVirt a8
    assertVecCloseD "eigh virtual init C" 1e-10 refEigh cEigh
    assertVecCloseD "eigh virtual init CUDAIO" 1e-10 refEigh cuEigh

    -- (d) solveTriangular (trsm) on virtual RHS matrix
    let trsmVirt ::
          Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 4)) (Expr Double) ->
          Tab (IxProd (IxFin 8) (IxFin 4)) (Expr Double)
        trsmVirt l b =
          trsm SideLeft LowerTri NoTrans NonUnitDiag l (forIx (\ij -> (b ! ij) * 3.0 + 0.5))
        planTrsm = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn trsmVirt)
        lMat = VS.generate 64 (\k -> let i = k `div` 8; j = k `mod` 8 in if i == j then 2.5 else if i > j then fromIntegral (i - j) * 0.1 else 0.0)
    assertEqual "trsm virtual RHS fuses into 1 cluster" 1 (length (cpClusters planTrsm))
    assertBool "trsm virtual RHS allocates 0 intermediate slots" (Map.null (cpSlots planTrsm))
    refTrsm <- runTensorIO classicCfg emptyDimEnv trsmVirt lMat b8
    cTrsm <- runTensorC bCfg ilpCpuCfg emptyDimEnv trsmVirt lMat b8
    cuTrsm <- runTensorCUDAIO ilpGpuCfg emptyDimEnv trsmVirt lMat b8
    assertVecCloseD "trsm virtual init C" 1e-11 refTrsm cTrsm
    assertVecCloseD "trsm virtual init CUDAIO" 1e-11 refTrsm cuTrsm

--------------------------------------------------------------------------------
-- 8. Phase-1 ILP Cost Model Calibration (Cheap Fuses vs Expensive Materializes)
--------------------------------------------------------------------------------

testPhase1CostModelCalibration :: TestTree
testPhase1CostModelCalibration =
  testCase "Phase-1 ILP cost model: cheap CUDA prologue fuses, expensive high-reuse prologue materializes" $ do
    -- Cheap prologue on 256x256 CUDA matmul: fuses (0 scratch)
    let cheapMM ::
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float) ->
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float) ->
          Tab (IxProd (IxFin 256) (IxFin 256)) (Expr Float)
        cheapMM a b = matmul (forIx (\ij -> (a ! ij) * 2.0 + 1.0)) b
        planCheap = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn cheapMM)
    assertEqual "Cheap 256x256 CUDA prologue fuses (0 scratch)" 0 (cpScratchBytes planCheap)

    -- Very expensive prologue (inner 32-step transcendental reduction per element)
    -- on 512x512 CUDA matmul (reuse = 512/128 = 4 tiles): cost model should
    -- materialize rather than recompute 4x across CTAs!
    let heavyExpr :: Expr Float -> Expr Float
        heavyExpr x =
          sumIx @(IxFin 32) $ \r ->
            let t = x + castT (ixOrd r) * 0.05
             in sin t + cos t + exp (t * 0.02)
        heavyMM ::
          Tab (IxProd (IxFin 512) (IxFin 512)) (Expr Float) ->
          Tab (IxProd (IxFin 512) (IxFin 512)) (Expr Float) ->
          Tab (IxProd (IxFin 512) (IxFin 512)) (Expr Float)
        heavyMM a b = matmul (forIx (\ij -> heavyExpr (a ! ij))) b
        planHeavy = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn heavyMM)
    assertBool
      ("Expensive high-reuse 512x512 CUDA prologue should materialize (> 0 scratch); got " <> show (cpScratchBytes planHeavy))
      (cpScratchBytes planHeavy > 0)
