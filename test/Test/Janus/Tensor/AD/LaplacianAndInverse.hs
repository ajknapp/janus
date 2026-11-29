{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.AD.LaplacianAndInverse
  ( test_tensor_ad_laplacian_inverse,
  )
where

import Control.Lens ((&), (.~))
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor.AD
import Janus.Tensor.Algebra (AddOp)
import Janus.Tensor.Compile
  ( runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorIO,
  )
import Janus.Tensor.DSL
import Janus.Tensor.IR (Expr, IxExpr (..), Tab)
import Janus.Tensor.Index
import Janus.Tensor.Linear (matmulT)
import Janus.Tensor.Lower.CPU (CompileConfig (..), defaultCompileConfig)
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import Janus.Tensor.ST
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

fdGrad ::
  Double ->
  (VS.Vector Double -> IO Double) ->
  VS.Vector Double ->
  IO (VS.Vector Double)
fdGrad eps evalF x = do
  let n = VS.length x
  vals <- mapM (\k -> do
    let xp = x VS.// [(k, x VS.! k + eps)]
        xm = x VS.// [(k, x VS.! k - eps)]
    fp <- evalF xp
    fm <- evalF xm
    pure ((fp - fm) / (2 * eps))) [0 .. n - 1]
  pure (VS.fromList vals)

fromListTab :: forall i. (IxSet i) => VS.Vector Double -> Tab i (Expr Double)
fromListTab vec =
  let xs = VS.toList vec
   in forIx @i $ \ix ->
        foldr
          (\(k, val) acc -> select (ixOrd ix .== fromIntegral k) (lit val) acc)
          0
          (zip [0 :: Int ..] xs)

test_tensor_ad_laplacian_inverse :: TestTree
test_tensor_ad_laplacian_inverse =
  testGroup
    "Janus.Tensor.AD.LaplacianAndInverse"
    [ testCase "Forward Laplacian (arXiv:2402.09730): forwardLaplacian, forwardLaplacianTab & polymorphic DOFJet vs tr(hessian)" checkForwardLaplacian,
      testCase "General symmetric 2nd-order DOF: decomposeSymOperator (A = L^T D L) for indefinite wave & low-rank operators" checkGeneralDOF,
      testCase "PINN composition: grad w.r.t. theta of ||Delta_x u_theta(x) - g(x)||^2 across 4 backends + FD" checkPINNComposition,
      testCase "Inverse Accumulation (arXiv:2411.18786): inverseJVP & inverseVJP on zero-swell blocks and general swell graphs" checkInverseJVPAndVJP,
      testCase "Exact IHVP (H^{-1} v via inverse accumulation of grad) on quadratics, Rosenbrock, coupled nonlinear & TensorST energies (4-way)" checkIHVP,
      testCase "Direct Newton step quadratic convergence & matrix-free ihvpCG agreement with exact ihvp" checkNewtonAndCG
    ]

--------------------------------------------------------------------------------
-- 1. Forward Laplacian & Polymorphic DOFJet vs tr(hessian)
--------------------------------------------------------------------------------

checkForwardLaplacian :: Assertion
checkForwardLaplacian = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [0.4, -0.7, 1.1, -0.3 :: Double]
      w1Tab = fromListTab @('IxProd ('IxFin 4) ('IxFin 4)) (VS.fromList [0.5, -0.3, 0.8, 0.2, -0.4, 0.7, 0.1, -0.6, 0.3, 0.5, -0.2, 0.9, -0.1, 0.4, 0.6, -0.5])
      w2Tab = fromListTab @('IxFin 4) (VS.fromList [0.8, -0.5, 1.2, -0.7])

      -- 2-layer tanh MLP + logSumExp + Kogge-Stone scan + AccumM
      mlpAndOps :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      mlpAndOps x =
        let h1 = forIx @('IxFin 4) (\i -> tanh (sumIx @('IxFin 4) (\j -> (w1Tab ! ixPair i j) * (x ! j))))
            ks = koggeStoneScan (Proxy @AddOp) h1
            h2 = forIx @('IxFin 4) (\i -> sin (ks ! i) + 0.3 * (h1 ! i) * (h1 ! i))
         in sumIx @('IxFin 4) (\i -> (w2Tab ! i) * (h2 ! i)) + logSumExpIx @('IxFin 4) (\i -> h1 ! i)

  -- Check forwardLaplacian triple (val, grad, lap) vs primal, grad, tr(hessian) across 4 backends
  let lapTriple t =
        let (v, g, s) = forwardLaplacian mlpAndOps t
         in forIx @('IxFin 6) $ \k ->
              select
                (ixOrd k .== 0)
                v
                (select (ixOrd k .== 5) s (g ! ixFromOrd @('IxFin 4) (ixOrd k - 1)))

  tIO <- runTensorIO parCfg emptyDimEnv lapTriple xVec
  tC <- runTensorC bCfg parCfg emptyDimEnv lapTriple xVec
  tCU <- runTensorCUDAIO cuCfg emptyDimEnv lapTriple xVec
  (eTDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv lapTriple xVec
  tDF <- either (\c -> assertFailure ("forwardLaplacian CUDADejaFu failed: " <> show c)) pure eTDF

  primal <- runTensorIO parCfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> mlpAndOps t)) xVec
  gRef <- runTensorIO parCfg emptyDimEnv (grad mlpAndOps) xVec
  hRef <- runTensorIO parCfg emptyDimEnv (hessian mlpAndOps) xVec
  let trH = sum [hRef VS.! (k * 4 + k) | k <- [0 .. 3]]
      expectedTriple = VS.fromList ([primal VS.! 0] <> VS.toList gRef <> [trH])

  assertVecApprox "forwardLaplacian vs (f, grad f, tr(H))" 1e-8 expectedTriple tIO
  assertVecApprox "forwardLaplacian C vs IO" 1e-10 tIO tC
  assertVecApprox "forwardLaplacian CUDAIO vs IO" 1e-10 tIO tCU
  assertVecApprox "forwardLaplacian CUDADejaFu vs IO" 1e-10 tIO tDF

  -- Also check forwardLaplacianTab on a vector output using matmulT!
  let vecModel :: Tab ('IxFin 4) (Expr Double) -> Tab ('IxFin 2) (Expr Double)
      vecModel x =
        let xCol = reshapeTab @('IxProd ('IxFin 4) ('IxFin 1)) @('IxFin 4) x
            w2x4 = fromListTab @('IxProd ('IxFin 2) ('IxFin 4)) (VS.fromList [0.7, -0.4, 0.5, 0.2, -0.3, 0.8, -0.6, 0.9])
            lin = matmulT w2x4 xCol
         in forIx @('IxFin 2) (\r -> tanh (lin ! ixPair r (ixConst 0)) + 0.5 * (x ! ixFromOrd @('IxFin 4) (ixOrd r)) * (x ! ixFromOrd @('IxFin 4) (ixOrd r)))
  lapVec <- runTensorIO parCfg emptyDimEnv (\t -> let (_, _, l) = forwardLaplacianTab vecModel t in l) xVec
  lap0 <- runTensorIO parCfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> laplacian (\u -> vecModel u ! ixConst 0) t)) xVec
  lap1 <- runTensorIO parCfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> laplacian (\u -> vecModel u ! ixConst 1) t)) xVec
  assertVecApprox "forwardLaplacianTab matches componentwise forwardLaplacian" 1e-10 (VS.fromList [lap0 VS.! 0, lap1 VS.! 0]) lapVec

  -- Polymorphic host-level DOFJet (`laplacianDOFPoly`)
  let polyU :: forall s. Tab ('IxFin 3) (DOFJet s ('IxFin 3) Double) -> DOFJet s ('IxFin 3) Double
      polyU t =
        let x = t ! ixConst 0
            y = t ! ixConst 1
            z = t ! ixConst 2
         in sin (x * y) + exp (y * 0.5) * cos z + x * x * x
      pt = forIx @('IxFin 3) (\k -> case k of IxConst 0 _ -> 0.5; IxConst 1 _ -> -0.3; _ -> 0.8 :: Double)
      (pv, _, ps) = laplacianDOFPoly polyU pt
      -- Analytic Laplacian of sin(x*y) + exp(0.5*y)*cos(z) + x^3:
      -- d2/dx2 = -y^2*sin(x*y) + 6*x
      -- d2/dy2 = -x^2*sin(x*y) + 0.25*exp(0.5*y)*cos(z)
      -- d2/dz2 = -exp(0.5*y)*cos(z)
      (ax, ay, az) = (0.5 :: Double, -0.3 :: Double, 0.8 :: Double)
      exactVal = sin (ax * ay) + exp (0.5 * ay) * cos az + ax * ax * ax
      exactLap = -(ay * ay + ax * ax) * sin (ax * ay) + 6 * ax - 0.75 * exp (0.5 * ay) * cos az
  assertBool "DOFJet primal" (approxVal 1e-12 exactVal pv)
  assertBool ("DOFJet laplacian: expected " <> show exactLap <> ", got " <> show ps) (approxVal 1e-12 exactLap ps)

--------------------------------------------------------------------------------
-- 2. General Symmetric Second-Order DOF (Indefinite Wave & Low-Rank Operators)
--------------------------------------------------------------------------------

checkGeneralDOF :: Assertion
checkGeneralDOF = do
  let cfg = defaultCompileConfig
      xVec = VS.fromList [0.6, -0.4, 0.9 :: Double]
      uFn :: Tab ('IxFin 3) (Expr Double) -> Expr Double
      uFn t =
        let x = t ! ixConst 0
            y = t ! ixConst 1
            z = t ! ixConst 2
         in sin (x * y + z) + exp (0.3 * x - 0.5 * y) + x * y * z + 0.4 * z * z

  hRef <- runTensorIO cfg emptyDimEnv (hessian uFn) xVec

  -- Case A: Indefinite wave + cross-term operator A (full rank 3, signature (+, -, +)):
  -- A = [[ 1.0,  0.5, 0.0],
  --      [ 0.5, -1.5, 0.3],
  --      [ 0.0,  0.3, 0.8]]
  let aWave = [1.0, 0.5, 0.0, 0.5, -1.5, 0.3, 0.0, 0.3, 0.8 :: Double]
      (rW, lW, dW) = decomposeSymOperator 3 1.0e-12 aWave
  assertEqual "indefinite wave operator rank == 3" 3 rW
  let lWTab = fromListTab @('IxProd ('IxFin 3) ('IxFin 3)) (VS.fromList lW)
      dWTab = fromListTab @('IxFin 3) (VS.fromList dW)
      expectedWave = sum [aWave !! (i * 3 + j) * (hRef VS.! (i * 3 + j)) | i <- [0 .. 2], j <- [0 .. 2]]
  waveDOF <- runTensorIO cfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> let (_, _, s) = forwardDOF lWTab dWTab uFn t in s)) xVec
  assertBool
    ("indefinite wave DOF: expected " <> show expectedWave <> ", got " <> show (waveDOF VS.! 0))
    (approxVal 1e-9 expectedWave (waveDOF VS.! 0))

  -- Case B: Low-rank r=1 degenerate operator A = v v^T with v = [1, -2, 0.5]
  let v = [1.0, -2.0, 0.5 :: Double]
      aRank1 = [vi * vj | vi <- v, vj <- v]
      (r1, l1, d1) = decomposeSymOperator 3 1.0e-10 aRank1
  assertEqual "rank-1 operator pruned to r == 1" 1 r1
  let l1Tab = fromListTab @('IxProd ('IxFin 1) ('IxFin 3)) (VS.fromList l1)
      d1Tab = fromListTab @('IxFin 1) (VS.fromList d1)
      expectedR1 = sum [aRank1 !! (i * 3 + j) * (hRef VS.! (i * 3 + j)) | i <- [0 .. 2], j <- [0 .. 2]]
  r1DOF <- runTensorIO cfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> let (_, _, s) = forwardDOF l1Tab d1Tab uFn t in s)) xVec
  assertBool
    ("rank-1 DOF: expected " <> show expectedR1 <> ", got " <> show (r1DOF VS.! 0))
    (approxVal 1e-9 expectedR1 (r1DOF VS.! 0))

--------------------------------------------------------------------------------
-- 3. PINN Composition: grad w.r.t. theta of ||Delta_x u_theta(x) - g(x)||^2
--------------------------------------------------------------------------------

checkPINNComposition :: Assertion
checkPINNComposition = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      -- Tiny 2D PINN u_theta(x) = sum_{h=0..2} w_out[h] * tanh(W_in[h,0]*x0 + W_in[h,1]*x1 + b[h])
      -- theta has 3*(2+1+1) = 12 parameters:
      --   W_in: 0..5, b: 6..8, w_out: 9..11
      uTheta :: Tab ('IxFin 12) (Expr Double) -> Tab ('IxFin 2) (Expr Double) -> Expr Double
      uTheta theta x =
        let x0 = x ! ixConst 0
            x1 = x ! ixConst 1
         in sumIx @('IxFin 3) $ \h ->
              let hi = ixOrd h
                  w0 = theta ! ixFromOrd @('IxFin 12) (hi * 2)
                  w1 = theta ! ixFromOrd @('IxFin 12) (hi * 2 + 1)
                  bh = theta ! ixFromOrd @('IxFin 12) (6 + hi)
                  wo = theta ! ixFromOrd @('IxFin 12) (9 + hi)
               in wo * tanh (w0 * x0 + w1 * x1 + bh)

      collocPt = fromListTab @('IxFin 2) (VS.fromList [0.35, -0.6])
      rhsVal = -0.85 :: Expr Double
      pinnLoss :: Tab ('IxFin 12) (Expr Double) -> Expr Double
      pinnLoss theta =
        let lapU = laplacian (uTheta theta) collocPt
            res = lapU - rhsVal
         in 0.5 * res * res

      thetaVec = VS.fromList [0.7, -0.4, 0.5, 0.9, -0.6, 0.3, 0.1, -0.2, 0.4, 0.8, -0.5, 0.6 :: Double]
      evalLoss th = fmap (VS.! 0) (runTensorIO parCfg emptyDimEnv (\t -> forIx @'IxUnit (\_ -> pinnLoss t)) th)

  gFD <- fdGrad 1.0e-6 evalLoss thetaVec
  gIO <- runTensorIO parCfg emptyDimEnv (grad pinnLoss) thetaVec
  gC <- runTensorC bCfg parCfg emptyDimEnv (grad pinnLoss) thetaVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad pinnLoss) thetaVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (grad pinnLoss) thetaVec
  gDF <- either (\c -> assertFailure ("PINN grad CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "PINN grad(laplacian) vs FD" 1e-5 gFD gIO
  assertVecApprox "PINN grad(laplacian) C vs IO" 1e-10 gIO gC
  assertVecApprox "PINN grad(laplacian) CUDA vs IO" 1e-10 gIO gCU
  assertVecApprox "PINN grad(laplacian) CUDADejaFu vs IO" 1e-10 gIO gDF

--------------------------------------------------------------------------------
-- 4. Inverse Accumulation (arXiv:2411.18786): inverseJVP & inverseVJP
--------------------------------------------------------------------------------

checkInverseJVPAndVJP :: Assertion
checkInverseJVPAndVJP = do
  let cfg = defaultCompileConfig
      xVec = VS.fromList [0.5, -0.3, 0.8, 0.4 :: Double]
      vVec = VS.fromList [1.2, -0.7, 0.4, 0.9 :: Double]
      vTab = fromListTab @('IxFin 4) vVec

      -- Case 1: Zero-swell block-invertible map: pointwise + koggeStoneScan AddOp
      blockMap :: Tab ('IxFin 4) (Expr Double) -> Tab ('IxFin 4) (Expr Double)
      blockMap x =
        let shifted = forIx @('IxFin 4) (\i -> exp ((x ! i) * 0.5) + 2.0 * (x ! i))
         in koggeStoneScan (Proxy @AddOp) shifted

  invV <- runTensorIO cfg emptyDimEnv (\t -> inverseJVP blockMap t vTab) xVec
  jOfInvV <- runTensorIO cfg emptyDimEnv (\t -> snd (jvp blockMap t (fromListTab invV))) xVec
  assertVecApprox "zero-swell block: J * (J^{-1} v) == v" 1e-10 vVec jOfInvV

  invTV <- runTensorIO cfg emptyDimEnv (\t -> inverseVJP blockMap t vTab) xVec
  jtOfInvTV <- runTensorIO cfg emptyDimEnv (\t -> snd (vjp blockMap t (fromListTab invTV))) xVec
  assertVecApprox "zero-swell block: J^T * (J^{-T} v) == v" 1e-10 vVec jtOfInvTV

  -- Case 2: Coupled nonlinear map with swell (forces Pearlmutter & Siskind elemental inverse / preimage Schur elimination)
  let coupledMap :: Tab ('IxFin 4) (Expr Double) -> Tab ('IxFin 4) (Expr Double)
      coupledMap x =
        let a = x ! ixConst 0
            b = x ! ixConst 1
            c = x ! ixConst 2
            d = x ! ixConst 3
            s = sin (a + b) + 0.5 * c * d
         in forIx @('IxFin 4) $ \k ->
              select
                (ixOrd k .== 0)
                (2.5 * a + 0.4 * b + 0.3 * s)
                ( select
                    (ixOrd k .== 1)
                    (0.3 * a + 2.0 * b - 0.5 * c + 0.2 * s)
                    ( select
                        (ixOrd k .== 2)
                        (-0.2 * b + 3.0 * c + 0.4 * d + 0.1 * a * a)
                        (0.25 * a + 0.3 * c + 2.2 * d + 0.2 * exp (0.3 * b))
                    )
                )

  invC <- runTensorIO cfg emptyDimEnv (\t -> inverseJVP coupledMap t vTab) xVec
  jOfInvC <- runTensorIO cfg emptyDimEnv (\t -> snd (jvp coupledMap t (fromListTab invC))) xVec
  assertVecApprox "coupled swell map: J * (J^{-1} v) == v" 1e-9 vVec jOfInvC

  invTC <- runTensorIO cfg emptyDimEnv (\t -> inverseVJP coupledMap t vTab) xVec
  jtOfInvTC <- runTensorIO cfg emptyDimEnv (\t -> snd (vjp coupledMap t (fromListTab invTC))) xVec
  assertVecApprox "coupled swell map: J^T * (J^{-T} v) == v" 1e-9 vVec jtOfInvTC

--------------------------------------------------------------------------------
-- 5. Exact IHVP (H^{-1} v via Inverse Accumulation of grad f) across 4 Backends
--------------------------------------------------------------------------------

checkIHVP :: Assertion
checkIHVP = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      vVec = VS.fromList [0.7, -0.4, 1.1, -0.3 :: Double]
      vTab = fromListTab @('IxFin 4) vVec

      checkEnergy :: String -> (Tab ('IxFin 4) (Expr Double) -> Expr Double) -> VS.Vector Double -> Assertion
      checkEnergy label f pt = do
        uIO <- runTensorIO parCfg emptyDimEnv (\t -> ihvp f t vTab) pt
        uC <- runTensorC bCfg parCfg emptyDimEnv (\t -> ihvp f t vTab) pt
        uCU <- runTensorCUDAIO cuCfg emptyDimEnv (\t -> ihvp f t vTab) pt
        (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (\t -> ihvp f t vTab) pt
        uDF <- either (\c -> assertFailure (label <> " ihvp CUDADejaFu failed: " <> show c)) pure eDF
        -- Verify H * u == v via exact HVP!
        hu <- runTensorIO parCfg emptyDimEnv (\t -> hvp f t (fromListTab uIO)) pt
        assertVecApprox (label <> ": H * ihvp(f, x, v) == v") 1e-8 vVec hu
        assertVecApprox (label <> ": ihvp C vs IO") 1e-9 uIO uC
        assertVecApprox (label <> ": ihvp CUDA vs IO") 1e-9 uIO uCU
        assertVecApprox (label <> ": ihvp CUDADejaFu vs IO") 1e-9 uIO uDF

      -- 1) Strongly convex coupled quadratic 0.5 x^T A x - b^T x
      quadEnergy :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      quadEnergy x =
        let aMat = fromListTab @('IxProd ('IxFin 4) ('IxFin 4)) (VS.fromList [4.0, 0.5, 0.2, 0.1, 0.5, 3.5, -0.3, 0.2, 0.2, -0.3, 5.0, 0.4, 0.1, 0.2, 0.4, 3.0])
            bLin = fromListTab @('IxFin 4) (VS.fromList [1.0, -2.0, 0.5, 1.5])
         in 0.5 * sumIx @('IxFin 4) (\i -> (x ! i) * sumIx @('IxFin 4) (\j -> (aMat ! ixPair i j) * (x ! j)))
              - sumIx @('IxFin 4) (\i -> (bLin ! i) * (x ! i))

      -- 2) 4D chained Rosenbrock energy (non-quadratic curved Hessian!)
      rosenbrock4 :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      rosenbrock4 x =
        sumIx @('IxFin 3) $ \i ->
          let xi = x ! ixFromOrd @('IxFin 4) (ixOrd i)
              xNext = x ! ixFromOrd @('IxFin 4) (ixOrd i + 1)
              d1 = xNext - xi * xi
              d2 = 1.0 - xi
           in 10.0 * d1 * d1 + d2 * d2

      -- 3) Coupled nonlinear energy using TensorST!
      stEnergy :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      stEnergy x =
        let y = runTensorST $ do
              buf <- newMTab x
              forST_ @('IxFin 4) $ \i -> do
                v <- readMTab buf i
                whenST (ixOrd i .> 0) $ do
                  prev <- readMTab buf (ixFromOrd @('IxFin 4) (ixOrd i - 1))
                  writeMTab buf i (v + 0.25 * prev)
              freezeMTab buf
         in sumIx @('IxFin 4) (\i -> 0.5 * (y ! i) * (y ! i) + 0.1 * exp (0.3 * (x ! i)))

  checkEnergy "Quadratic" quadEnergy (VS.fromList [0.3, -0.5, 0.8, 0.2])
  checkEnergy "Rosenbrock-4D" rosenbrock4 (VS.fromList [0.8, 0.7, 0.6, 0.5])
  checkEnergy "TensorST energy" stEnergy (VS.fromList [0.4, -0.2, 0.6, -0.3])

--------------------------------------------------------------------------------
-- 6. Newton Step Quadratic Convergence & Matrix-Free ihvpCG Agreement
--------------------------------------------------------------------------------

checkNewtonAndCG :: Assertion
checkNewtonAndCG = do
  let cfg = defaultCompileConfig
      -- 2D Rosenbrock: minimum at (1, 1); starting near (0.85, 0.75) Newton converges quadratically!
      rosen2 :: Tab ('IxFin 2) (Expr Double) -> Expr Double
      rosen2 t =
        let x = t ! ixConst 0
            y = t ! ixConst 1
         in 10.0 * (y - x * x) * (y - x * x) + (1.0 - x) * (1.0 - x)

      stepFn pt = do
        delta <- runTensorIO cfg emptyDimEnv (newtonStep rosen2) pt
        pure (VS.zipWith (+) pt delta)

  p0 <- pure (VS.fromList [0.85, 0.75 :: Double])
  p1 <- stepFn p0
  p2 <- stepFn p1
  p3 <- stepFn p2
  p4 <- stepFn p3
  p5 <- stepFn p4
  p6 <- stepFn p5
  p7 <- stepFn p6
  assertVecApprox "Newton step reaches Rosenbrock optimum (1, 1) to machine precision in 7 steps" 1e-12 (VS.fromList [1.0, 1.0]) p7

  -- Verify ihvpCG matches exact ihvp on SPD nonlinear energy!
  let spdEnergy :: Tab ('IxFin 4) (Expr Double) -> Expr Double
      spdEnergy t =
        sumIx @('IxFin 4) (\i -> 1.5 * (t ! i) * (t ! i) + 0.2 * cosh (t ! i))
          + 0.3 * (t ! ixConst 0) * (t ! ixConst 1)
          - 0.25 * (t ! ixConst 1) * (t ! ixConst 2)
          + 0.2 * (t ! ixConst 2) * (t ! ixConst 3)
      pt4 = VS.fromList [0.3, -0.4, 0.5, -0.2 :: Double]
      rhs4 = VS.fromList [1.0, -0.5, 0.8, -0.3 :: Double]
      rhsTab = fromListTab @('IxFin 4) rhs4
  uExact <- runTensorIO cfg emptyDimEnv (\t -> ihvp spdEnergy t rhsTab) pt4
  uCG <- runTensorIO cfg emptyDimEnv (\t -> ihvpCG 10 0.0 spdEnergy t rhsTab) pt4
  assertVecApprox "ihvpCG matches exact ihvp" 1e-8 uExact uCG
