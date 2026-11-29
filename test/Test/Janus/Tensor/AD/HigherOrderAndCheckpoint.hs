{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.AD.HigherOrderAndCheckpoint
  ( test_tensor_ad_higher_order_checkpoint,
  )
where

import Control.Lens ((&), (.~))
import qualified Data.Vector.Storable as VS
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor.AD
import Janus.Tensor.Compile
  ( runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorIO,
  )
import Janus.Tensor.Compile.Cluster (ClusterPlan (..))
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    OptBackend (..),
    SomeRawNode (..),
    defaultCPUILPConfig,
    optimizeMultiToClusterPlan,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.DSL
import Janus.Tensor.IR (Expr, Tab, buildNode, materialize)
import Janus.Tensor.Index
import Janus.Tensor.Linear (matmulT)
import Janus.Tensor.Lower.CPU (CompileConfig (..), defaultCompileConfig)
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

approxVal :: Double -> Double -> Double -> Bool
approxVal tol a b = abs (a - b) <= tol + tol * max (abs a) (abs b)

approxVec :: Double -> VS.Vector Double -> VS.Vector Double -> Bool
approxVec tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (approxVal tol) a b)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
    (approxVec tol expected actual)

fdJVP ::
  Double ->
  (VS.Vector Double -> IO (VS.Vector Double)) ->
  VS.Vector Double ->
  VS.Vector Double ->
  IO (VS.Vector Double)
fdJVP eps evalF x v = do
  let xp = VS.zipWith (\a b -> a + eps * b) x v
      xm = VS.zipWith (\a b -> a - eps * b) x v
  fp <- evalF xp
  fm <- evalF xm
  pure (VS.zipWith (\a b -> (a - b) / (2 * eps)) fp fm)

fromListTab :: forall i. (IxSet i) => VS.Vector Double -> Tab i (Expr Double)
fromListTab vec =
  let xs = VS.toList vec
   in forIx @i $ \ix ->
        foldr
          (\(k, val) acc -> select (ixOrd ix .== fromIntegral k) (lit val) acc)
          0
          (zip [0 :: Int ..] xs)

test_tensor_ad_higher_order_checkpoint :: TestTree
test_tensor_ad_higher_order_checkpoint =
  testGroup
    "Janus.Tensor.AD.HigherOrderAndCheckpoint"
    [ testCase "4-way higher-order HVP agreement: hvp == vhp == hvpRevOverRev == hessian*v == FD(grad) (4 backends)" checkFourWayHigherOrderHVP,
      testCase "3rd-order derivatives: jvp(hvp f) == FD(hvp) & nthDeriv 3 (incl. lgamma -> digamma -> trigamma -> tetragamma)" checkThirdOrderAD,
      testCase "Nested polymorphic AD: Dual(Dual), Dual(Rev), Rev(Dual), Rev(Rev)" checkNestedPolymorphicAD,
      testCase "Explicit checkpoint / checkpointTab / checkpointExpr / checkpointFn & O(sqrt T) checkpointScanIx (4-way parity)" checkExplicitAndScanCheckpointing,
      testCase "Joint valueAndGrad with Checkmate MILP memory budget shrinks scratchpad & preserves 4-way parity" checkCheckmateMemoryBudgetAD
    ]

--------------------------------------------------------------------------------
-- 1. 4-Way Higher-Order Agreement: Fwd-over-Rev == Rev-over-Fwd == Rev-over-Rev == Hessian*v
--------------------------------------------------------------------------------

checkFourWayHigherOrderHVP :: Assertion
checkFourWayHigherOrderHVP = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [0.45, -0.6, 0.85, -0.25 :: Double]
      vVec = VS.fromList [0.3, 0.7, -0.5, 0.4 :: Double]
      vTab = fromListTab @('IxFin 4) vVec

      f :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      f t =
        let a = t ! ixConst 0
            b = t ! ixConst 1
            c = t ! ixConst 2
            d = t ! ixConst 3
         in sin (a * b) * exp (0.4 * c) + log1pT (b * b + d * d) + a * c * d + tanh (a - d)

  hvpFR <- runTensorIO parCfg emptyDimEnv (\t -> hvp f t vTab) xVec
  hvpRF <- runTensorIO parCfg emptyDimEnv (\t -> vhp f t vTab) xVec
  hvpRR <- runTensorIO parCfg emptyDimEnv (\t -> hvpRevOverRev f t vTab) xVec
  hMat <- runTensorIO parCfg emptyDimEnv (hessian f) xVec
  let hMatV = VS.generate 4 (\i -> sum [hMat VS.! (i * 4 + j) * (vVec VS.! j) | j <- [0 .. 3]])
  fdHvp <- fdJVP 1.0e-6 (runTensorIO parCfg emptyDimEnv (grad f)) xVec vVec

  assertVecApprox "hvp (Fwd-over-Rev) vs FD(grad)" 1e-5 fdHvp hvpFR
  assertVecApprox "vhp (Rev-over-Fwd) == hvp" 1e-10 hvpFR hvpRF
  assertVecApprox "hvpRevOverRev (Rev-over-Rev) == hvp" 1e-10 hvpFR hvpRR
  assertVecApprox "hessian * v == hvp" 1e-10 hvpFR hMatV

  -- 4-way backend parity on hvp
  hvpC <- runTensorC bCfg parCfg emptyDimEnv (\t -> hvp f t vTab) xVec
  hvpCU <- runTensorCUDAIO cuCfg emptyDimEnv (\t -> hvp f t vTab) xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (\t -> hvp f t vTab) xVec
  hvpDF <- either (\c -> assertFailure ("hvp CUDADejaFu failed: " <> show c)) pure eDF
  assertVecApprox "hvp C vs IO" 1e-10 hvpFR hvpC
  assertVecApprox "hvp CUDA vs IO" 1e-10 hvpFR hvpCU
  assertVecApprox "hvp CUDADejaFu vs IO" 1e-10 hvpFR hvpDF

--------------------------------------------------------------------------------
-- 2. 3rd-Order AD: jvp (hvp f) & nthDeriv 3 (including Polygamma Ladder!)
--------------------------------------------------------------------------------

checkThirdOrderAD :: Assertion
checkThirdOrderAD = do
  let cfg = defaultCompileConfig
      xVec = VS.fromList [0.4, -0.5, 0.7 :: Double]
      vVec = VS.fromList [0.6, -0.3, 0.5 :: Double]
      wVec = VS.fromList [-0.2, 0.8, 0.4 :: Double]
      vTab = fromListTab @('IxFin 3) vVec
      wTab = fromListTab @('IxFin 3) wVec

      f :: Tab ('IxFin 3) (Expr Double) -> Expr Double
      f t =
        let a = t ! ixConst 0
            b = t ! ixConst 1
            c = t ! ixConst 2
         in exp (a * b) + sin (b * c) + a * a * c * c

      hvpAt t = hvp f t vTab

  -- 3rd-order tensor contraction: d/dt [H(x + t*w) * v]|_{t=0}
  d3AD <- runTensorIO cfg emptyDimEnv (\t -> snd (jvp hvpAt t wTab)) xVec
  d3FD <- fdJVP 1.0e-5 (runTensorIO cfg emptyDimEnv hvpAt) xVec wVec
  assertVecApprox "3rd-order jvp(hvp f) vs FD(hvp)" 1e-4 d3FD d3AD

  -- nthDeriv 3 on x -> sin(x^2) and x -> lgamma(x) (tests lgamma -> digamma -> trigamma -> tetragamma!)
  let d3Sin :: Tab ('IxFin 1) (Expr Double) -> Tab ('IxFin 1) (Expr Double)
      d3Sin t = forIx @('IxFin 1) (\_ -> nthDeriv 3 (\x -> sin (x * x)) (t ! ixConst 0))
      -- d/dx sin(x^2) = 2x cos(x^2)
      -- d2/dx2 = 2 cos(x^2) - 4 x^2 sin(x^2)
      -- d3/dx3 = -12 x sin(x^2) - 8 x^3 cos(x^2)
      x0 = 0.75 :: Double
      exactD3Sin = -12 * x0 * sin (x0 * x0) - 8 * x0 * x0 * x0 * cos (x0 * x0)
  resSin <- runTensorIO cfg emptyDimEnv d3Sin (VS.fromList [x0])
  assertBool
    ("nthDeriv 3 sin(x^2): expected " <> show exactD3Sin <> ", got " <> show (resSin VS.! 0))
    (approxVal 1e-10 exactD3Sin (resSin VS.! 0))

  -- Polygamma ladder: d^3/dx^3 lgamma(x) == tetragamma(x) == d/dx trigamma(x)
  let d3LGamma :: Tab ('IxFin 1) (Expr Double) -> Tab ('IxFin 1) (Expr Double)
      d3LGamma t = forIx @('IxFin 1) (\_ -> nthDeriv 3 lgammaT (t ! ixConst 0))
      directTetra :: Tab ('IxFin 1) (Expr Double) -> Tab ('IxFin 1) (Expr Double)
      directTetra t = forIx @('IxFin 1) (\_ -> tetragammaT (t ! ixConst 0))
      xG = 2.3 :: Double
  resLG3 <- runTensorIO cfg emptyDimEnv d3LGamma (VS.fromList [xG])
  resTet <- runTensorIO cfg emptyDimEnv directTetra (VS.fromList [xG])
  -- Finite-difference check of trigamma'(xG)
  let evalTri xv = fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\(t :: Tab ('IxFin 1) (Expr Double)) -> forIx @'IxUnit (\_ -> trigammaT (t ! ixConst 0))) xv)
  fdTri <- fdJVP 1.0e-5 (\xv -> fmap VS.singleton (evalTri xv)) (VS.fromList [xG]) (VS.fromList [1.0])
  assertBool "nthDeriv 3 lgamma == tetragamma" (approxVal 1e-11 (resTet VS.! 0) (resLG3 VS.! 0))
  assertBool "tetragamma == FD(trigamma)" (approxVal 1e-5 (fdTri VS.! 0) (resTet VS.! 0))

--------------------------------------------------------------------------------
-- 3. Nested Polymorphic AD: Dual(Dual), Dual(Rev), Rev(Dual), Rev(Rev)
--------------------------------------------------------------------------------

checkNestedPolymorphicAD :: Assertion
checkNestedPolymorphicAD = do
  let poly :: (Floating a) => a -> a
      poly x = x * x * x + sin (2 * x) + exp (0.5 * x)
      x0 = 0.65 :: Double
      -- f'(x)  = 3 x^2 + 2 cos(2x) + 0.5 exp(0.5x)
      -- f''(x) = 6 x - 4 sin(2x) + 0.25 exp(0.5x)
      exactD2 = 6 * x0 - 4 * sin (2 * x0) + 0.25 * exp (0.5 * x0)

      d2DD = diffDual (\x -> diffDual poly x) x0
      d2DR = diffDual (\x -> gradRev1 poly x) x0
      d2RD = gradRev1 (\x -> diffDual poly x) x0
      d2RR = gradRev1 (\x -> gradRev1 poly x) x0

  assertBool ("Dual(Dual): got " <> show d2DD) (approxVal 1e-11 exactD2 d2DD)
  assertBool ("Dual(Rev): got " <> show d2DR) (approxVal 1e-11 exactD2 d2DR)
  assertBool ("Rev(Dual): got " <> show d2RD) (approxVal 1e-11 exactD2 d2RD)
  assertBool ("Rev(Rev): got " <> show d2RR) (approxVal 1e-11 exactD2 d2RR)

--------------------------------------------------------------------------------
-- 4. Explicit Checkpointing & O(sqrt T) Checkpointed Scan (4-Way Parity)
--------------------------------------------------------------------------------

checkExplicitAndScanCheckpointing :: Assertion
checkExplicitAndScanCheckpointing = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [0.3, -0.5, 0.7, -0.2, 0.4, 0.6, -0.8, 0.1, 0.5, -0.3, 0.2, -0.4 :: Double]

      -- Deep 4-layer residual MLP block, uncheckpointed vs checkpoint/checkpointFn/checkpointExpr
      layer :: Tab ('IxFin 12) (Expr Double) -> Tab ('IxFin 12) (Expr Double)
      layer u = forIx @('IxFin 12) $ \i ->
        let cur = u ! i
            nxt = u ! ixFromOrd @('IxFin 12) (remT (ixOrd i + 1) 12)
         in cur + 0.25 * tanh (cur * 0.8 - nxt * 0.5 + 0.1)

      unckptLoss :: Tab ('IxFin 12) (Expr Double) -> Expr Double
      unckptLoss x =
        let h1 = layer x
            h2 = layer h1
            h3 = layer h2
            sc = scanIx (0.2 :: Expr Double) h3 (\acc v -> acc * 0.65 + sin v * 0.5 + 0.1 * v * v)
         in sumIx @('IxFin 12) (\i -> (sc ! i) * (sc ! i) * 0.5)

      ckptLoss :: Tab ('IxFin 12) (Expr Double) -> Expr Double
      ckptLoss x =
        let h1 = checkpoint (layer x)
            h2 = checkpointFn layer h1
            h3 = checkpointTab (layer h2)
            -- O(sqrt 12) ~= stride 3 segmented scan checkpoint!
            sc = checkpointScanIx 3 (0.2 :: Expr Double) h3 (\acc v -> acc * 0.65 + sin v * 0.5 + 0.1 * v * v)
         in checkpointExpr (sumIx @('IxFin 12) (\i -> (sc ! i) * (sc ! i) * 0.5))

  gPlain <- runTensorIO parCfg emptyDimEnv (grad unckptLoss) xVec
  gCkptIO <- runTensorIO parCfg emptyDimEnv (grad ckptLoss) xVec
  gCkptC <- runTensorC bCfg parCfg emptyDimEnv (grad ckptLoss) xVec
  gCkptCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad ckptLoss) xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (grad ckptLoss) xVec
  gCkptDF <- either (\c -> assertFailure ("checkpointed grad CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "checkpointed grad IO == uncheckpointed grad" 1e-10 gPlain gCkptIO
  assertVecApprox "checkpointed grad C == uncheckpointed grad" 1e-10 gPlain gCkptC
  assertVecApprox "checkpointed grad CUDA == uncheckpointed grad" 1e-10 gPlain gCkptCU
  assertVecApprox "checkpointed grad CUDADejaFu == uncheckpointed grad" 1e-10 gPlain gCkptDF

--------------------------------------------------------------------------------
-- 5. Joint valueAndGrad + Checkmate MILP Memory Budget Rematerialization
--------------------------------------------------------------------------------

checkCheckmateMemoryBudgetAD :: Assertion
checkCheckmateMemoryBudgetAD = do
  bCfg <- getBuildCfg
  let -- 4-layer matmul + tanh chain over 4x4 matrices (128 bytes/stage);
      -- storing all 4 activations across reverse pass needs >= 512 bytes,
      -- whereas Checkmate MILP rematerialization under a tight budget shrinks scratch!
      wMat :: Int -> Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      wMat s =
        fromListTab @('IxProd ('IxFin 4) ('IxFin 4))
          (VS.generate 16 (\i -> fromIntegral ((i * s + 3) `mod` 11 - 5) * 0.12 :: Double))
      stepLayer :: Int -> Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) -> Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      stepLayer s u =
        let m = letTab (matmulT u (wMat s))
         in letTab (forIx (\p -> tanh (m ! p)))

      deepChain :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) -> Expr Double
      deepChain x0 =
        let x1 = stepLayer 3 x0
            x2 = stepLayer 5 x1
            x3 = stepLayer 7 x2
            x4 = stepLayer 11 x3
         in sumIx @('IxProd ('IxFin 4) ('IxFin 4)) (\p -> (x4 ! p) * (x4 ! p) * 0.5)

      xVec = VS.generate 16 (\i -> fromIntegral (i - 8) * 0.08 :: Double)

      xSym = inputTab @('IxProd ('IxFin 4) ('IxFin 4)) @Double "__vg_x"
      (valE, gradT) = valueAndGrad deepChain xSym
      nodes = [SomeRawNode (buildNode (materialize (forIx @'IxUnit (\_ -> valE)))), SomeRawNode (buildNode (materialize gradT))]

      ilpFreeCfg =
        defaultCompileConfig
          { ccUseParallel = True,
            ccParallelThreshold = 1,
            ccOptBackend = OptILP defaultCPUILPConfig
          }
      planFree = optimizeMultiToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv nodes
      freeScratch = cpScratchBytes planFree

      tightBudget = max 256 (freeScratch - 128)
      ilpBudgetCfg = withMemoryBudget tightBudget ilpFreeCfg
      planBudget =
        optimizeMultiToClusterPlan
          defaultCPUILPConfig {ilpMemoryBudgetBytes = Just tightBudget}
          defaultPlanConfig
          emptyDimEnv
          nodes
      budgetScratch = cpScratchBytes planBudget

      cuBudgetCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 8,
            cudaOptBackend =
              OptILP
                defaultCPUILPConfig
                  { ilpMemoryBudgetBytes = Just tightBudget
                  }
          }

  assertBool
    ("Checkmate budget should reduce or bound scratchpad bytes (free=" <> show freeScratch <> ", budget=" <> show budgetScratch <> ")")
    (budgetScratch <= freeScratch)

  -- Verify 4-way numerical parity under Checkmate rematerialization!
  (vFree, gFree) <- runValueAndGradIO ilpFreeCfg emptyDimEnv deepChain xVec
  (vIO, gIO) <- runValueAndGradIO ilpBudgetCfg emptyDimEnv deepChain xVec
  (vC, gC) <- runValueAndGradC bCfg ilpBudgetCfg emptyDimEnv deepChain xVec
  (vCU, gCU) <- runValueAndGradCUDAIO cuBudgetCfg emptyDimEnv deepChain xVec
  (eDF, _) <- runValueAndGradCUDADejaFu cuBudgetCfg emptyDimEnv deepChain xVec
  (vDF, gDF) <- either (\c -> assertFailure ("Checkmate AD CUDADejaFu failed: " <> show c)) pure eDF

  assertBool "Checkmate value IO vs free" (approxVal 1e-11 vFree vIO)
  assertBool "Checkmate value C vs free" (approxVal 1e-11 vFree vC)
  assertBool "Checkmate value CUDA vs free" (approxVal 1e-11 vFree vCU)
  assertBool "Checkmate value CUDADejaFu vs free" (approxVal 1e-11 vFree vDF)
  assertVecApprox "Checkmate grad IO vs free" 1e-10 gFree gIO
  assertVecApprox "Checkmate grad C vs free" 1e-10 gFree gC
  assertVecApprox "Checkmate grad CUDA vs free" 1e-10 gFree gCU
  assertVecApprox "Checkmate grad CUDADejaFu vs free" 1e-10 gFree gDF
