{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Tensor.KeOps
  ( test_tensor_keops,
  )
where

import Control.Monad (forM_, when)
import Data.Int (Int64)
import Data.List (isInfixOf)
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import qualified Foreign.Marshal.Array as FMAr
import Foreign.Storable (peekElemOff)
import Janus.Backend.C.Build (defaultCBuildConfig)
import Janus.Tensor.AD (valueAndGrad)
import Janus.Tensor.Compile
  ( buildTensorFn,
    runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorDejaFu,
    runTensorIO,
    showTensorFnC,
    showTensorFnCUDA,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SomeClusterBinding (..),
  )
import Janus.Tensor.Compile.ILP
  ( defaultCPUILPConfig,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.DSL
import Janus.Tensor.IR
  ( Expr,
    MatrixTab,
    RawExpr (..),
    Tab,
    VectorTab,
  )
import Janus.Tensor.Index (IxFin, IxKind (..), IxProd, IxSet, IxSum, IxUnit, emptyDimEnv)
import Janus.Tensor.Linalg
  ( BlockCGStateIx,
    CGStateIx,
    blockCGExtractSolution,
    blockCGInitState,
    blockCGSolveMatrixFree,
    blockCGStepMatrixFree,
    cgExtractSolution,
    cgInitState,
    cgSolveMatrixFree,
    cgStepMatrixFree,
    choleskySolve,
    choleskySolveMat,
    gpHutchinsonSurrogateNLL,
    matmul,
    matvec,
  )
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    defaultCompileConfig,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import Janus.Tensor.Pack
  ( iterateStepC,
    iterateStepCUDAIO,
    iterateStepIO,
  )
import Test.Tasty
import Test.Tasty.HUnit

test_tensor_keops :: TestTree
test_tensor_keops =
  testGroup
    "Janus.Tensor.KeOps"
    [ testCase "Gap 1 & 2: matvec, Kronecker-inside-reduce, and wrapped-reduce converge to zero-scratch SIMD + CUDA shared" checkThreeWaysConvergence,
      testCase "Gap 3: KeOps 2D tiling on 4D-feature RBF, Sinkhorn LogSumExp, and non-multiple N=53 across all backends" checkKeOpsGeneralKernelsAndTails,
      testCase "Gap 4: Multi-RHS matmul K*V amortizes exp once across P=8/P=5 RHS on CPU SIMD and CUDA shared" checkMultiRHSBlockCGAmortization,
      testCase "Matrix-free CG and Block-CG (in-graph TensorST + compiled-step iterateStep) match Cholesky" checkMatrixFreeCGAndBlockCG,
      testCase "Matrix-free GP Hutchinson surrogate NLL AD uses O(NP) memory and matches finite differences" checkGPHutchinsonSurrogateAD
    ]

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

assertVecClose :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecClose label tol actual expected = do
  assertEqual (label <> " length") (VS.length expected) (VS.length actual)
  let diffs =
        [ (k, a, b, abs (a - b))
          | k <- [0 .. VS.length expected - 1],
            let a = actual VS.! k,
            let b = expected VS.! k,
            abs (a - b) > tol || isNaN a
        ]
  case diffs of
    [] -> pure ()
    ((k, a, b, d) : _) ->
      assertFailure $
        label
          <> " mismatch at index "
          <> show k
          <> ": actual="
          <> show a
          <> ", expected="
          <> show b
          <> ", diff="
          <> show d
          <> " > tol="
          <> show tol

countSubstr :: String -> String -> Int
countSubstr needle hay =
  length (Text.splitOn (Text.pack needle) (Text.pack hay)) - 1

exprHasSelectInReduce :: RawExpr n a -> Bool
exprHasSelectInReduce = go False
  where
    go :: Bool -> RawExpr m b -> Bool
    go inRed = \case
      EReduce _ _ _ _ b -> go True b
      ESelect _ c t f -> inRed || go inRed c || go inRed t || go inRed f
      ELet _ _ rhs body -> go inRed rhs || go inRed body
      EBinOp _ _ a b -> go inRed a || go inRed b
      EUnOp _ _ a -> go inRed a
      ECast _ a -> go inRed a
      EAnnotate _ _ a -> go inRed a
      _ -> False

rbfMat1D ::
  (IxSet i) =>
  Tab i (Expr Double) ->
  Expr Double ->
  Tab (IxProd i i) (Expr Double)
rbfMat1D x logSn =
  let sn2 = exp (lit 2 * logSn)
   in forIx $ \(IxPair i j) ->
        let d = (x ! i) - (x ! j)
         in exp (lit (-0.5) * d * d) + sn2 * kronecker i j

rbfMatParams ::
  (IxSet i) =>
  Tab i (Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab (IxProd i i) (Expr Double)
rbfMatParams x logEll logSf logSn =
  let invEll2 = exp (lit (-2) * logEll)
      sf2 = exp (lit 2 * logSf)
      sn2 = exp (lit 2 * logSn)
   in forIx $ \(IxPair i j) ->
        let d = (x ! i) - (x ! j)
         in sf2 * exp (lit (-0.5) * d * d * invEll2) + sn2 * kronecker i j

parCfg :: CompileConfig
parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 8, ccEnableSIMD = True}

cudaMultiCfg :: CUDACompileConfig
cudaMultiCfg = defaultCUDACompileConfig {cudaSingleKernel = False, cudaBlockSize = 32}

cudaSingleCfg :: CUDACompileConfig
cudaSingleCfg = defaultCUDACompileConfig {cudaSingleKernel = True, cudaBlockSize = 32}

--------------------------------------------------------------------------------
-- 1. Gap 1 & Gap 2: All 3 Ways Converge to Zero-Scratch SIMD + CUDA __shared__
--------------------------------------------------------------------------------

checkThreeWaysConvergence :: Assertion
checkThreeWaysConvergence = do
  let wayA :: VectorTab 64 (Expr Double) -> Expr Double -> VectorTab 64 (Expr Double) -> VectorTab 64 (Expr Double)
      wayA x logSn v = matvec (rbfMat1D x logSn) v

      wayB :: VectorTab 64 (Expr Double) -> Expr Double -> VectorTab 64 (Expr Double) -> VectorTab 64 (Expr Double)
      wayB x logSn v =
        let sn2 = exp (lit 2 * logSn)
         in forIx $ \i -> sumIx @(IxFin 64) $ \j ->
              let d = (x ! i) - (x ! j)
               in (exp (lit (-0.5) * d * d) + sn2 * kronecker i j) * (v ! j)

      wayC :: VectorTab 64 (Expr Double) -> Expr Double -> VectorTab 64 (Expr Double) -> VectorTab 64 (Expr Double)
      wayC x logSn v =
        let sn2 = exp (lit 2 * logSn)
         in forIx $ \i ->
              sumIx @(IxFin 64) (\j -> let d = (x ! i) - (x ! j) in exp (lit (-0.5) * d * d) * (v ! j))
                + sn2 * (v ! i)

  forM_ [("WayA", wayA), ("WayB", wayB), ("WayC", wayC)] $ \(lbl, fn) -> do
    let plan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn fn)
    assertEqual (lbl <> " zero O(N^2) scratch") 0 (cpScratchBytes plan)
    assertEqual (lbl <> " single fused cluster") 1 (length (cpClusters plan))
    case cpClusters plan of
      [ClusterFor _ _ _ _ bs _ _] ->
        assertBool
          (lbl <> " must have zero ESelect inside EReduce")
          (not (any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasSelectInReduce e) bs))
      _ -> assertFailure (lbl <> " expected single ClusterFor")
    cSrc <- showTensorFnC parCfg emptyDimEnv lbl fn
    assertBool (lbl <> " CPU C must emit AVX2/SLEEF SIMD") ("_mm256" `isInfixOf` cSrc || "Sleef_expd" `isInfixOf` cSrc)
    let cuSrc = unlines (showTensorFnCUDA cudaMultiCfg emptyDimEnv fn)
    assertBool (lbl <> " CUDA must emit __shared__ KeOps tiling") ("__shared__" `isInfixOf` cuSrc)

  -- Numerical parity across all 3 ways and all backends
  let xVec = VS.generate 64 (\k -> fromIntegral k * 0.13 - 4.0)
      vVec = VS.generate 64 (\k -> sin (fromIntegral k * 0.37) + 0.25)
      logSn0 = -1.2 :: Double
      sn2 = exp (2 * logSn0)
      oracle =
        VS.generate 64 $ \i ->
          let xi = xVec VS.! i
              s = sum [exp (-0.5 * (xi - xVec VS.! j) ^ (2 :: Int)) * (vVec VS.! j) | j <- [0 .. 63]]
           in s + sn2 * (vVec VS.! i)

  forM_ [("WayA", wayA), ("WayB", wayB), ("WayC", wayC)] $ \(lbl, fn) -> do
    ioRes <- runTensorIO defaultCompileConfig emptyDimEnv fn xVec logSn0 vVec
    cRes <- runTensorC defaultCBuildConfig parCfg emptyDimEnv fn xVec logSn0 vVec
    dfRes <- fst <$> runTensorDejaFu parCfg 4 emptyDimEnv fn xVec logSn0 vVec >>= \case
      Left err -> assertFailure (lbl <> " ParallelDejaFu failed: " <> show err)
      Right r -> pure r
    cuMRes <- runTensorCUDAIO cudaMultiCfg emptyDimEnv fn xVec logSn0 vVec
    cuSRes <- runTensorCUDAIO cudaSingleCfg emptyDimEnv fn xVec logSn0 vVec
    cuDFRes <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv fn xVec logSn0 vVec >>= \case
      Left err -> assertFailure (lbl <> " CUDADejaFu failed: " <> show err)
      Right r -> pure r
    assertVecClose (lbl <> " IO") 1e-11 ioRes oracle
    assertVecClose (lbl <> " C SIMD") 1e-11 cRes oracle
    assertVecClose (lbl <> " ParallelDejaFu") 1e-11 dfRes oracle
    assertVecClose (lbl <> " CUDAIO multi") 1e-11 cuMRes oracle
    assertVecClose (lbl <> " CUDAIO single") 1e-11 cuSRes oracle
    assertVecClose (lbl <> " CUDADejaFu") 1e-11 cuDFRes oracle

--------------------------------------------------------------------------------
-- 2. Gap 3: 4D-Feature RBF, Sinkhorn LogSumExp, and Non-Multiple N=53 Tails
--------------------------------------------------------------------------------

checkKeOpsGeneralKernelsAndTails :: Assertion
checkKeOpsGeneralKernelsAndTails = do
  -- 2a. 4D-feature RBF matvec with non-multiple N = 53
  let rbf4D :: MatrixTab 53 4 (Expr Double) -> Expr Double -> VectorTab 53 (Expr Double) -> VectorTab 53 (Expr Double)
      rbf4D x logSn v =
        let sn2 = exp (lit 2 * logSn)
         in forIx $ \i ->
              sumIx @(IxFin 53) (\j ->
                let d2 = sumIx @(IxFin 4) (\d -> let diff = (x ! IxPair i d) - (x ! IxPair j d) in diff * diff)
                 in exp (lit (-0.5) * d2) * (v ! j))
                + sn2 * (v ! i)
      plan4D = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn rbf4D)
  assertEqual "4D RBF zero scratch" 0 (cpScratchBytes plan4D)
  let cu4D = unlines (showTensorFnCUDA cudaMultiCfg emptyDimEnv rbf4D)
  assertBool "4D RBF CUDA uses __shared__" ("__shared__" `isInfixOf` cu4D)

  let x53x4 = VS.generate (53 * 4) (\k -> sin (fromIntegral k * 0.21) * 1.3)
      v53 = VS.generate 53 (\k -> cos (fromIntegral k * 0.31))
      logSn = -0.7 :: Double
      sn2 = exp (2 * logSn)
      oracle4D =
        VS.generate 53 $ \i ->
          let s =
                sum
                  [ let d2 = sum [(x53x4 VS.! (i * 4 + d) - x53x4 VS.! (j * 4 + d)) ^ (2 :: Int) | d <- [0 .. 3]]
                     in exp (-0.5 * d2) * (v53 VS.! j)
                    | j <- [0 .. 52]
                  ]
           in s + sn2 * (v53 VS.! i)
  r4IO <- runTensorIO defaultCompileConfig emptyDimEnv rbf4D x53x4 logSn v53
  r4C <- runTensorC defaultCBuildConfig parCfg emptyDimEnv rbf4D x53x4 logSn v53
  r4DF <- fst <$> runTensorDejaFu parCfg 4 emptyDimEnv rbf4D x53x4 logSn v53 >>= \case
    Left err -> assertFailure ("4D RBF ParallelDejaFu failed: " <> show err)
    Right r -> pure r
  r4CuM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv rbf4D x53x4 logSn v53
  r4CuDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv rbf4D x53x4 logSn v53 >>= \case
    Left err -> assertFailure ("4D RBF CUDADejaFu failed: " <> show err)
    Right r -> pure r
  assertVecClose "4D RBF IO" 1e-11 r4IO oracle4D
  assertVecClose "4D RBF C" 1e-11 r4C oracle4D
  assertVecClose "4D RBF ParallelDejaFu" 1e-11 r4DF oracle4D
  assertVecClose "4D RBF CUDAIO" 1e-11 r4CuM oracle4D
  assertVecClose "4D RBF CUDADejaFu" 1e-11 r4CuDF oracle4D

  -- 2b. Sinkhorn LogSumExp step with non-multiple N = 53
  let sinkhorn :: VectorTab 53 (Expr Double) -> VectorTab 53 (Expr Double) -> VectorTab 53 (Expr Double) -> VectorTab 53 (Expr Double)
      sinkhorn x logA g =
        let eps = lit (0.25 :: Double)
         in forIx $ \i ->
              eps * ((logA ! i) - logSumExpIx @(IxFin 53) (\j ->
                let d = (x ! i) - (x ! j)
                 in lit (-1.0) * d * d / eps + (g ! j)))
      planSink = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn sinkhorn)
  assertEqual "Sinkhorn zero scratch" 0 (cpScratchBytes planSink)
  let cuSink = unlines (showTensorFnCUDA cudaMultiCfg emptyDimEnv sinkhorn)
  assertBool "Sinkhorn CUDA uses __shared__" ("__shared__" `isInfixOf` cuSink)

  let x53 = VS.generate 53 (\k -> fromIntegral k * 0.08 - 2.0)
      logA53 = VS.generate 53 (\k -> -log 53 + 0.05 * sin (fromIntegral k))
      g53 = VS.generate 53 (\k -> 0.3 * cos (fromIntegral k * 0.4))
      eps0 = 0.25 :: Double
      oracleSink =
        VS.generate 53 $ \i ->
          let xs = [-(x53 VS.! i - x53 VS.! j) ^ (2 :: Int) / eps0 + (g53 VS.! j) | j <- [0 .. 52]]
              mx = maximum xs
              lse = mx + log (sum [exp (z - mx) | z <- xs])
           in eps0 * ((logA53 VS.! i) - lse)
  sIO <- runTensorIO defaultCompileConfig emptyDimEnv sinkhorn x53 logA53 g53
  sC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv sinkhorn x53 logA53 g53
  sCuM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv sinkhorn x53 logA53 g53
  sCuDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv sinkhorn x53 logA53 g53 >>= \case
    Left err -> assertFailure ("Sinkhorn CUDADejaFu failed: " <> show err)
    Right r -> pure r
  assertVecClose "Sinkhorn IO" 1e-11 sIO oracleSink
  assertVecClose "Sinkhorn C" 1e-11 sC oracleSink
  assertVecClose "Sinkhorn CUDAIO" 1e-11 sCuM oracleSink
  assertVecClose "Sinkhorn CUDADejaFu" 1e-11 sCuDF oracleSink

--------------------------------------------------------------------------------
-- 3. Gap 4: Multi-RHS Block-CG Kernel Amortization (P=8 and non-multiple N=53, P=5)
--------------------------------------------------------------------------------

checkMultiRHSBlockCGAmortization :: Assertion
checkMultiRHSBlockCGAmortization = do
  -- 3a. 64 x 8 exact tile & SIMD multiple
  let multi64x8 :: VectorTab 64 (Expr Double) -> Expr Double -> MatrixTab 64 8 (Expr Double) -> MatrixTab 64 8 (Expr Double)
      multi64x8 x logSn vMat = matmul (rbfMat1D x logSn) vMat
      plan64 = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn multi64x8)
  -- Must be strictly O(N) scratch (<= 64 * 8 bytes), never O(N^2) (32768 bytes)!
  assertBool ("Multi-RHS 64x8 scratch must be O(N), got " <> show (cpScratchBytes plan64)) (cpScratchBytes plan64 <= 64 * 8)

  cSrc64 <- showTensorFnC parCfg emptyDimEnv "multi64x8" multi64x8
  assertEqual "Multi-RHS 64x8 CPU C computes Sleef_expd ONCE per 8 RHS columns" 1 (countSubstr "Sleef_expd" cSrc64)
  let cuSrcs64 = showTensorFnCUDA cudaMultiCfg emptyDimEnv multi64x8
      cuSrc64 = unlines cuSrcs64
  assertBool "Multi-RHS 64x8 CUDA uses __shared__" ("__shared__" `isInfixOf` cuSrc64)
  -- At most 2 exp() calls total (1 for sn2 = exp(2*logSn), 1 inside the tiled loop shared by all 8 RHS!)
  assertBool ("Multi-RHS 64x8 CUDA should have <= 2 exp() calls, got " <> show (countSubstr "exp(" cuSrc64)) (countSubstr "exp(" cuSrc64 <= 2)

  let x64 = VS.generate 64 (\k -> fromIntegral k * 0.11 - 3.5)
      v64x8 = VS.generate (64 * 8) (\k -> sin (fromIntegral k * 0.17) + 0.1 * fromIntegral (k `mod` 8))
      logSn = -1.0 :: Double
      sn2 = exp (2 * logSn)
      oracle64x8 =
        VS.generate (64 * 8) $ \idx ->
          let (i, p) = idx `divMod` 8
              xi = x64 VS.! i
              s = sum [exp (-0.5 * (xi - x64 VS.! j) ^ (2 :: Int)) * (v64x8 VS.! (j * 8 + p)) | j <- [0 .. 63]]
           in s + sn2 * (v64x8 VS.! idx)

  m64IO <- runTensorIO defaultCompileConfig emptyDimEnv multi64x8 x64 logSn v64x8
  m64C <- runTensorC defaultCBuildConfig parCfg emptyDimEnv multi64x8 x64 logSn v64x8
  m64DF <- fst <$> runTensorDejaFu parCfg 4 emptyDimEnv multi64x8 x64 logSn v64x8 >>= \case
    Left err -> assertFailure ("Multi-RHS 64x8 ParallelDejaFu failed: " <> show err)
    Right r -> pure r
  m64CuM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv multi64x8 x64 logSn v64x8
  m64CuS <- runTensorCUDAIO cudaSingleCfg emptyDimEnv multi64x8 x64 logSn v64x8
  m64CuDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv multi64x8 x64 logSn v64x8 >>= \case
    Left err -> assertFailure ("Multi-RHS 64x8 CUDADejaFu failed: " <> show err)
    Right r -> pure r
  assertVecClose "Multi-RHS 64x8 IO" 1e-11 m64IO oracle64x8
  assertVecClose "Multi-RHS 64x8 C SIMD" 1e-11 m64C oracle64x8
  assertVecClose "Multi-RHS 64x8 ParallelDejaFu" 1e-11 m64DF oracle64x8
  assertVecClose "Multi-RHS 64x8 CUDAIO multi" 1e-11 m64CuM oracle64x8
  assertVecClose "Multi-RHS 64x8 CUDAIO single" 1e-11 m64CuS oracle64x8
  assertVecClose "Multi-RHS 64x8 CUDADejaFu" 1e-11 m64CuDF oracle64x8

  -- 3b. Non-multiple N = 53, P = 5 (tests partial tile + SIMD scalar tail on CPU and bounds on CUDA!)
  let multi53x5 :: VectorTab 53 (Expr Double) -> Expr Double -> MatrixTab 53 5 (Expr Double) -> MatrixTab 53 5 (Expr Double)
      multi53x5 x lsn vMat = matmul (rbfMat1D x lsn) vMat
      x53 = VS.generate 53 (\k -> fromIntegral k * 0.14 - 3.0)
      v53x5 = VS.generate (53 * 5) (\k -> cos (fromIntegral k * 0.23))
      oracle53x5 =
        VS.generate (53 * 5) $ \idx ->
          let (i, p) = idx `divMod` 5
              xi = x53 VS.! i
              s = sum [exp (-0.5 * (xi - x53 VS.! j) ^ (2 :: Int)) * (v53x5 VS.! (j * 5 + p)) | j <- [0 .. 52]]
           in s + sn2 * (v53x5 VS.! idx)
  m53IO <- runTensorIO defaultCompileConfig emptyDimEnv multi53x5 x53 logSn v53x5
  m53C <- runTensorC defaultCBuildConfig parCfg emptyDimEnv multi53x5 x53 logSn v53x5
  m53CuM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv multi53x5 x53 logSn v53x5
  m53CuDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv multi53x5 x53 logSn v53x5 >>= \case
    Left err -> assertFailure ("Multi-RHS 53x5 CUDADejaFu failed: " <> show err)
    Right r -> pure r
  assertVecClose "Multi-RHS 53x5 IO" 1e-11 m53IO oracle53x5
  assertVecClose "Multi-RHS 53x5 C SIMD tail" 1e-11 m53C oracle53x5
  assertVecClose "Multi-RHS 53x5 CUDAIO" 1e-11 m53CuM oracle53x5
  assertVecClose "Multi-RHS 53x5 CUDADejaFu" 1e-11 m53CuDF oracle53x5

  -- 3c. 4D-feature Multi-RHS (tests runGeneralMulti on CPU + __shared__ multi-RHS on CUDA!)
  let multi4D :: MatrixTab 36 4 (Expr Double) -> Expr Double -> MatrixTab 36 6 (Expr Double) -> MatrixTab 36 6 (Expr Double)
      multi4D x lsn vMat =
        let sn2E = exp (lit 2 * lsn)
         in forIx $ \(IxPair i p) ->
              sumIx @(IxFin 36) (\j ->
                let d2 = sumIx @(IxFin 4) (\d -> let diff = (x ! IxPair i d) - (x ! IxPair j d) in diff * diff)
                 in exp (lit (-0.5) * d2) * (vMat ! IxPair j p))
                + sn2E * (vMat ! IxPair i p)
      x36x4 = VS.generate (36 * 4) (\k -> sin (fromIntegral k * 0.19))
      v36x6 = VS.generate (36 * 6) (\k -> cos (fromIntegral k * 0.27))
      oracle4DM =
        VS.generate (36 * 6) $ \idx ->
          let (i, p) = idx `divMod` 6
              s =
                sum
                  [ let d2 = sum [(x36x4 VS.! (i * 4 + d) - x36x4 VS.! (j * 4 + d)) ^ (2 :: Int) | d <- [0 .. 3]]
                     in exp (-0.5 * d2) * (v36x6 VS.! (j * 6 + p))
                    | j <- [0 .. 35]
                  ]
           in s + sn2 * (v36x6 VS.! idx)
  m4IO <- runTensorIO defaultCompileConfig emptyDimEnv multi4D x36x4 logSn v36x6
  m4C <- runTensorC defaultCBuildConfig parCfg emptyDimEnv multi4D x36x4 logSn v36x6
  m4CuM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv multi4D x36x4 logSn v36x6
  m4CuDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv multi4D x36x4 logSn v36x6 >>= \case
    Left err -> assertFailure ("Multi-RHS 4D CUDADejaFu failed: " <> show err)
    Right r -> pure r
  assertVecClose "Multi-RHS 4D IO" 1e-11 m4IO oracle4DM
  assertVecClose "Multi-RHS 4D C" 1e-11 m4C oracle4DM
  assertVecClose "Multi-RHS 4D CUDAIO" 1e-11 m4CuM oracle4DM
  assertVecClose "Multi-RHS 4D CUDADejaFu" 1e-11 m4CuDF oracle4DM

--------------------------------------------------------------------------------
-- 4. Matrix-Free CG & Block-CG (In-Graph TensorST + Compiled-Step iterateStep)
--------------------------------------------------------------------------------

checkMatrixFreeCGAndBlockCG :: Assertion
checkMatrixFreeCGAndBlockCG = do
  let x32 = VS.generate 32 (\k -> fromIntegral k * 0.25 - 4.0)
      y32 = VS.generate 32 (\k -> sin (fromIntegral k * 0.3) + 0.2 * cos (fromIntegral k * 0.7))
      b32x5 = VS.generate (32 * 5) (\k -> sin (fromIntegral k * 0.41) + 0.1 * fromIntegral (k `mod` 5))
      logSn = -0.6 :: Double

      -- Reference Cholesky solves
      cholRef :: VectorTab 32 (Expr Double) -> Expr Double -> VectorTab 32 (Expr Double) -> VectorTab 32 (Expr Double)
      cholRef x lsn y = choleskySolve (rbfMat1D x lsn) y

      cholMatRef :: VectorTab 32 (Expr Double) -> Expr Double -> MatrixTab 32 5 (Expr Double) -> MatrixTab 32 5 (Expr Double)
      cholMatRef x lsn b = choleskySolveMat (rbfMat1D x lsn) b

      -- 4a. Pure in-graph TensorST CG & Block-CG
      mfCG :: VectorTab 32 (Expr Double) -> Expr Double -> VectorTab 32 (Expr Double) -> VectorTab 32 (Expr Double)
      mfCG x lsn y = cgSolveMatrixFree 64 (lit 1e-12) (matvec (rbfMat1D x lsn)) y

      mfBlockCG :: VectorTab 32 (Expr Double) -> Expr Double -> MatrixTab 32 5 (Expr Double) -> MatrixTab 32 5 (Expr Double)
      mfBlockCG x lsn b = blockCGSolveMatrixFree 64 (lit 1e-12) (matmul (rbfMat1D x lsn)) b

  -- Verify strictly O(N) / O(NP) scratch (no 32x32 = 8192-byte matrix!)
  let planCG = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn mfCG)
  assertBool ("cgSolveMatrixFree scratch should be << N^2, got " <> show (cpScratchBytes planCG)) (cpScratchBytes planCG < 32 * 32 * 8)

  refAlpha <- runTensorIO defaultCompileConfig emptyDimEnv cholRef x32 logSn y32
  cgIO <- runTensorIO defaultCompileConfig emptyDimEnv mfCG x32 logSn y32
  cgC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv mfCG x32 logSn y32
  cgCu <- runTensorCUDAIO cudaMultiCfg emptyDimEnv mfCG x32 logSn y32
  assertVecClose "cgSolveMatrixFree IO vs Cholesky" 1e-8 cgIO refAlpha
  assertVecClose "cgSolveMatrixFree C vs Cholesky" 1e-8 cgC refAlpha
  assertVecClose "cgSolveMatrixFree CUDAIO vs Cholesky" 1e-8 cgCu refAlpha

  refX <- runTensorIO defaultCompileConfig emptyDimEnv cholMatRef x32 logSn b32x5
  bcgIO <- runTensorIO defaultCompileConfig emptyDimEnv mfBlockCG x32 logSn b32x5
  bcgC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv mfBlockCG x32 logSn b32x5
  bcgCu <- runTensorCUDAIO cudaMultiCfg emptyDimEnv mfBlockCG x32 logSn b32x5
  assertVecClose "blockCGSolveMatrixFree IO vs Cholesky" 1e-8 bcgIO refX
  assertVecClose "blockCGSolveMatrixFree C vs Cholesky" 1e-8 bcgC refX
  assertVecClose "blockCGSolveMatrixFree CUDAIO vs Cholesky" 1e-8 bcgCu refX

  -- 4b. Compiled-step iterateStepC / iterateStepIO / iterateStepCUDAIO with full KeOps 2D tiling!
  let stepCG ::
        Expr Int64 ->
        Tab (IxSum (IxFin 32) IxUnit) (Expr Double) ->
        Tab (CGStateIx (IxFin 32)) (Expr Double) ->
        Tab (IxSum (CGStateIx (IxFin 32)) IxUnit) (Expr Double)
      stepCG _ ctx st =
        let x = forIx @(IxFin 32) (\i -> ctx ! IxInL i)
            lsn = ctx ! IxInR IxUnit
         in cgStepMatrixFree (matvec (rbfMat1D x lsn)) st

      stepBCG ::
        Expr Int64 ->
        Tab (IxSum (IxFin 32) IxUnit) (Expr Double) ->
        Tab (BlockCGStateIx (IxFin 32) (IxFin 5)) (Expr Double) ->
        Tab (IxSum (BlockCGStateIx (IxFin 32) (IxFin 5)) IxUnit) (Expr Double)
      stepBCG _ ctx st =
        let x = forIx @(IxFin 32) (\i -> ctx ! IxInL i)
            lsn = ctx ! IxInR IxUnit
         in blockCGStepMatrixFree (matmul (rbfMat1D x lsn)) st

  -- Verify compiled-step Block-CG hits Multi-RHS KeOps 2D tiling on CPU and CUDA!
  cStepBCG <- showTensorFnC parCfg emptyDimEnv "stepBCG" stepBCG
  assertBool "blockCGStepMatrixFree CPU C emits Sleef_expd SIMD" ("Sleef_expd" `isInfixOf` cStepBCG)
  let cuStepBCG = unlines (showTensorFnCUDA cudaMultiCfg emptyDimEnv stepBCG)
  assertBool "blockCGStepMatrixFree CUDA emits __shared__ KeOps tiling" ("__shared__" `isInfixOf` cuStepBCG)

  let ctxVec = VS.snoc x32 logSn
      nSteps = 40 :: Int64
  initCG <- runTensorIO defaultCompileConfig emptyDimEnv (cgInitState @(IxFin 32) @Double) y32
  let runStepCG runner =
        VS.unsafeWith ctxVec $ \ctxP ->
          VS.unsafeWith initCG $ \initP ->
            FMAr.allocaArray (VS.length initCG) $ \finP ->
              FMAr.allocaArray (fromIntegral nSteps) $ \diagP -> do
                runner ctxP initP finP diagP
                finSt <- VS.generateM (VS.length initCG) (peekElemOff finP)
                runTensorIO defaultCompileConfig emptyDimEnv (cgExtractSolution @(IxFin 32) @Double) finSt
  stCGIO <- runStepCG (\c i f d -> iterateStepIO defaultCompileConfig emptyDimEnv stepCG nSteps c i f d)
  stCGC <- runStepCG (\c i f d -> iterateStepC defaultCBuildConfig parCfg emptyDimEnv stepCG nSteps c i f d)
  stCGCu <- runStepCG (\c i f d -> iterateStepCUDAIO cudaMultiCfg emptyDimEnv stepCG nSteps c i f d)
  assertVecClose "iterateStepIO cgStepMatrixFree" 1e-8 stCGIO refAlpha
  assertVecClose "iterateStepC cgStepMatrixFree" 1e-8 stCGC refAlpha
  assertVecClose "iterateStepCUDAIO cgStepMatrixFree" 1e-8 stCGCu refAlpha

  initBCG <- runTensorIO defaultCompileConfig emptyDimEnv (blockCGInitState @(IxFin 32) @(IxFin 5) @Double) b32x5
  let runStepBCG runner =
        VS.unsafeWith ctxVec $ \ctxP ->
          VS.unsafeWith initBCG $ \initP ->
            FMAr.allocaArray (VS.length initBCG) $ \finP ->
              FMAr.allocaArray (fromIntegral nSteps) $ \diagP -> do
                runner ctxP initP finP diagP
                finSt <- VS.generateM (VS.length initBCG) (peekElemOff finP)
                runTensorIO defaultCompileConfig emptyDimEnv (blockCGExtractSolution @(IxFin 32) @(IxFin 5) @Double) finSt
  stBCGIO <- runStepBCG (\c i f d -> iterateStepIO defaultCompileConfig emptyDimEnv stepBCG nSteps c i f d)
  stBCGC <- runStepBCG (\c i f d -> iterateStepC defaultCBuildConfig parCfg emptyDimEnv stepBCG nSteps c i f d)
  stBCGCu <- runStepBCG (\c i f d -> iterateStepCUDAIO cudaMultiCfg emptyDimEnv stepBCG nSteps c i f d)
  assertVecClose "iterateStepIO blockCGStepMatrixFree" 1e-8 stBCGIO refX
  assertVecClose "iterateStepC blockCGStepMatrixFree" 1e-8 stBCGC refX
  assertVecClose "iterateStepCUDAIO blockCGStepMatrixFree" 1e-8 stBCGCu refX

--------------------------------------------------------------------------------
-- 5. Matrix-Free GP Hutchinson Surrogate NLL AD (O(NP) Memory + Exact Gradients)
--------------------------------------------------------------------------------

checkGPHutchinsonSurrogateAD :: Assertion
checkGPHutchinsonSurrogateAD = do
  let surrVal ::
        VectorTab 32 (Expr Double) ->
        VectorTab 32 (Expr Double) ->
        MatrixTab 32 4 (Expr Double) ->
        MatrixTab 32 4 (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        Expr Double
      surrVal x alpha z w theta =
        let kMat = rbfMatParams x (theta ! IxConst 0) (theta ! IxConst 1) (theta ! IxConst 2)
         in gpHutchinsonSurrogateNLL (matvec kMat) (matmul kMat) alpha z w

      surrValAndGrad ::
        VectorTab 32 (Expr Double) ->
        VectorTab 32 (Expr Double) ->
        MatrixTab 32 4 (Expr Double) ->
        MatrixTab 32 4 (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        VectorTab 4 (Expr Double)
      surrValAndGrad x alpha z w theta =
        let (val, g) = valueAndGrad (surrVal x alpha z w) theta
         in forIx @(IxFin 4) $ \ix ->
              select (ixOrd ix .== lit 0) val (g ! IxOrd (ixOrd ix - lit 1))

  -- Verify the reverse-mode AD gradient graph uses strictly < N^2 scratch (zero O(N^2) matrix!)
  let planAD = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn surrValAndGrad)
  assertBool
    ("gpHutchinsonSurrogateNLL AD must not materialize N x N matrix, scratch=" <> show (cpScratchBytes planAD))
    (cpScratchBytes planAD < 32 * 32 * 8)

  let x32 = VS.generate 32 (\k -> fromIntegral k * 0.2 - 3.2)
      y32 = VS.generate 32 (\k -> sin (fromIntegral k * 0.35))
      z32x4 = VS.generate (32 * 4) (\k -> if ((k * 7 + 3) `mod` 2) == 0 then 1.0 else -1.0)
      theta0 = VS.fromList [0.2, -0.1, -0.8]
      logEll0 = theta0 VS.! 0
      logSf0 = theta0 VS.! 1
      logSn0 = theta0 VS.! 2

  -- Solve alpha and W via matrix-free CG / Block-CG
  let solveAlpha :: VectorTab 32 (Expr Double) -> Expr Double -> Expr Double -> Expr Double -> VectorTab 32 (Expr Double) -> VectorTab 32 (Expr Double)
      solveAlpha x lE lSf lSn y = cgSolveMatrixFree 64 (lit 1e-12) (matvec (rbfMatParams x lE lSf lSn)) y
      solveW :: VectorTab 32 (Expr Double) -> Expr Double -> Expr Double -> Expr Double -> MatrixTab 32 4 (Expr Double) -> MatrixTab 32 4 (Expr Double)
      solveW x lE lSf lSn z = blockCGSolveMatrixFree 64 (lit 1e-12) (matmul (rbfMatParams x lE lSf lSn)) z
  alpha <- runTensorIO defaultCompileConfig emptyDimEnv solveAlpha x32 logEll0 logSf0 logSn0 y32
  wMat <- runTensorIO defaultCompileConfig emptyDimEnv solveW x32 logEll0 logSf0 logSn0 z32x4

  vgIO <- runTensorIO defaultCompileConfig emptyDimEnv surrValAndGrad x32 alpha z32x4 wMat theta0
  vgC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv surrValAndGrad x32 alpha z32x4 wMat theta0
  assertVecClose "Hutchinson AD C vs IO" 1e-10 vgC vgIO

  -- Compare AD gradient against central finite differences
  let eps = 1e-6 :: Double
      evalScalar th = do
        v <- runTensorIO defaultCompileConfig emptyDimEnv (\x a z w t -> forIx @IxUnit (const (surrVal x a z w t))) x32 alpha z32x4 wMat th
        pure (v VS.! 0)
  forM_ [0 .. 2] $ \idx -> do
    let bump s = VS.imap (\k v -> if k == idx then v + s else v) theta0
    fp <- evalScalar (bump eps)
    fm <- evalScalar (bump (-eps))
    let fd = (fp - fm) / (2 * eps)
        ad = vgIO VS.! (idx + 1)
    when (abs (ad - fd) > 1e-6) $
      assertFailure $
        "Hutchinson AD grad[" <> show idx <> "] mismatch: AD=" <> show ad <> ", FD=" <> show fd
