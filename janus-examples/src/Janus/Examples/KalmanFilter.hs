{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Multi-Dimensional Discrete-Time Linear-Gaussian Kalman Filter &
-- Differentiable Innovation Log-Likelihood in @Janus.Tensor@.
--
-- Tracks a 2D maneuvering target with 4D state @[px, py, vx, vy]@ from noisy
-- 2D radar position observations @[px, py]@ over @T = 60@ time steps:
--
-- 1. __Exact Joseph-Form Kalman Filter ('choleskySolveMat', 'matmul',
--    'logdetAndInvQuadForm')__: predicts @(x_{t|t-1}, P_{t|t-1})@, computes
--    innovation covariance @S_t = H P H^T + R@, solves the exact Kalman gain
--    @K_t = P H^T S_t^{-1}@ via 'choleskySolveMat', updates covariance in
--    symmetric positive-definite Joseph form, and accumulates exact marginal
--    innovation log-likelihood via fused 'logdetAndInvQuadForm'.
-- 2. __Compiled Trajectory Rollout ('runIterateWithCtx')__: executes all @T@
--    filter steps inside a single compiled loop across @IO@, @C@ (Classic/ILP),
--    and @CUDA@.
-- 3. __AD Through Kalman Innovation Log-Likelihood__: differentiates the
--    exact multi-step marginal innovation log-likelihood w.r.t.
--    @(log q_process, log r_obs)@ through 'choleskySolveMat' and
--    'logdetAndInvQuadForm', verified against central finite differences.
module Janus.Examples.KalmanFilter
  ( NSteps,
    StateDim,
    ObsDim,
    KalmanConfig (..),
    defaultKalmanConfig,
    KalmanResult (..),
    kalmanStep,
    kalmanNegLogLik4,
    runKalmanFilter,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    VectorTab,
    choleskySolveMat,
    concatTab,
    emptyDimEnv,
    eyeTab,
    forIx,
    ixOrd,
    lit,
    logdetAndInvQuadForm,
    matmul,
    matvec,
    select,
    tabFromList,
    transposeTab,
    (!),
    (.&&),
    (.<),
    (.==),
    (.||),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NSteps = 60

type StateDim = 4

type ObsDim = 2

type StIx = IxFin StateDim

type ObsIx = IxFin ObsDim

-- Packed Kalman state: 4 (mean) + 16 (4x4 covariance) + 1 (cumulative neg log-lik) = 21
type KFState = IxFin 21

-- Context: observations [60, 2] packed as 120 + 3 scalars (dt, q, r) = 123
type KFCtx = IxFin 123

-- Diagnostics per step: [px_hat, py_hat, vx_hat, vy_hat, step_nll]
type KFDiag = IxFin 5

data KalmanConfig = KalmanConfig
  { kfDt :: !Double,
    kfProcessStd :: !Double,
    kfObsStd :: !Double
  }
  deriving (Eq, Show)

defaultKalmanConfig :: KalmanConfig
defaultKalmanConfig =
  KalmanConfig
    { kfDt = 0.25,
      kfProcessStd = 0.12,
      kfObsStd = 0.55
    }

data KalmanResult = KalmanResult
  { krObsRMSE :: !Double,
    krFilteredRMSE :: !Double,
    krTotalNegLogLik :: !Double,
    krAdGrad :: !(VS.Vector Double),
    krAdGradErr :: !Double,
    krTruePos :: ![(Double, Double)],
    krObsPos :: ![(Double, Double)],
    krEstPos :: ![(Double, Double)]
  }
  deriving (Eq, Show)

generateRadarTrack :: Word64 -> KalmanConfig -> ([(Double, Double)], [(Double, Double)], VS.Vector Double)
generateRadarTrack seed cfg =
  let n = 60 :: Int
      dt = kfDt cfg
      q = kfProcessStd cfg
      r = kfObsStd cfg
      g0 = mkSMGen seed
      sampleN 0 g acc = (reverse acc, g)
      sampleN k g acc =
        let (u1Raw, gA) = nextDouble g
            (u2, gB) = nextDouble gA
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) gB (z : acc)
      (procNoise, g1) = sampleN (2 * n) g0 []
      (obsNoise, _) = sampleN (2 * n) g1 []
      stepSim (px, py, vx, vy) k =
        let ax = -0.18 * sin (0.12 * fromIntegral k) + q * (procNoise !! (2 * k))
            ay = 0.16 * cos (0.10 * fromIntegral k) + q * (procNoise !! (2 * k + 1))
            vx' = vx + dt * ax
            vy' = vy + dt * ay
            px' = px + dt * vx + 0.5 * dt * dt * ax
            py' = py + dt * vy + 0.5 * dt * dt * ay
            ox = px' + r * (obsNoise !! (2 * k))
            oy = py' + r * (obsNoise !! (2 * k + 1))
         in ((px', py', vx', vy'), ((px', py'), (ox, oy)))
      runLoop _ k accT accO | k >= n = (reverse accT, reverse accO)
      runLoop curSt k accT accO =
        let (st', (tp, op)) = stepSim curSt k
         in runLoop st' (k + 1) (tp : accT) (op : accO)
      (truePts, obsPts) = runLoop (0.0, 0.0, 1.2, 0.6) 0 [] []
      obsFlat = VS.fromList (concatMap (\(x, y) -> [x, y]) obsPts)
   in (truePts, obsPts, obsFlat)

-- | Constant-velocity transition matrix @F(dt)@ (4x4).
transitionMatrix :: Expr Double -> MatrixTab StateDim StateDim (Expr Double)
transitionMatrix dt =
  forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select
      (r .== c)
      1.0
      (select ((r .== 0) .&& (c .== 2)) dt (select ((r .== 1) .&& (c .== 3)) dt 0.0))

-- | Measurement matrix @H@ extracting @[px, py]@ from @[px, py, vx, vy]@ (2x4).
obsMatrix :: MatrixTab ObsDim StateDim (Expr Double)
obsMatrix =
  forIx @(IxProd ObsIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select (r .== c) 1.0 0.0

-- | Process noise covariance @Q(dt, qVar) = qVar * G G^T@ (4x4) with diagonal jitter.
processCov :: Expr Double -> Expr Double -> MatrixTab StateDim StateDim (Expr Double)
processCov dt qVar =
  let dt2 = dt * dt
      dt3 = 0.5 * dt2 * dt
      dt4 = 0.25 * dt2 * dt2
   in forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
        select
          (r .== c)
          (select (r .< 2) (qVar * dt4 + 1.0e-6) (qVar * dt2 + 1.0e-6))
          ( select
              ( ((r .== 0) .&& (c .== 2))
                  .|| ((r .== 2) .&& (c .== 0))
                  .|| ((r .== 1) .&& (c .== 3))
                  .|| ((r .== 3) .&& (c .== 1))
              )
              (qVar * dt3)
              0.0
          )

-- | Pure single-step Kalman predict + Joseph-form update returning
-- @(xNext, pNext, stepNLL)@.
kalmanStepPure ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  VectorTab StateDim (Expr Double) ->
  MatrixTab StateDim StateDim (Expr Double) ->
  VectorTab ObsDim (Expr Double) ->
  (VectorTab StateDim (Expr Double), MatrixTab StateDim StateDim (Expr Double), Expr Double)
kalmanStepPure dt qVar rVar xPrev pPrev yObs =
  let fMat = transitionMatrix dt
      hMat = obsMatrix
      hT = transposeTab hMat
      qMat = processCov dt qVar
      rMat = forIx @(IxProd ObsIx ObsIx) (\(IxPair (IxOrd r) (IxOrd c)) -> select (r .== c) (rVar + 1.0e-6) 0.0)
      -- Predict
      xPred = matvec fMat xPrev
      pPred =
        let fp = matmul fMat pPrev
            fpft = matmul fp (transposeTab fMat)
         in forIx @(IxProd StIx StIx) (\ij -> (fpft ! ij) + (qMat ! ij))
      -- Innovation
      yPred = matvec hMat xPred
      innov = forIx @ObsIx (\i -> (yObs ! i) - (yPred ! i))
      phT = matmul pPred hT -- [4, 2]
      hpht = matmul hMat phT -- [2, 2]
      sMat = forIx @(IxProd ObsIx ObsIx) (\ij -> (hpht ! ij) + (rMat ! ij))
      -- Exact innovation negative log-likelihood via fused logdetAndInvQuadForm
      (ldS, quadS) = logdetAndInvQuadForm sMat innov
      stepNLL = 0.5 * (quadS + ldS + lit (2.0 * log (2.0 * pi)))
      -- Exact Kalman gain K = P H^T S^{-1} = (S^{-1} (H P))^T via choleskySolveMat
      kT = choleskySolveMat sMat (transposeTab phT) -- [2, 4]
      kMat = transposeTab kT -- [4, 2]
      kx = matvec kMat innov
      xUpd = forIx @StIx (\i -> (xPred ! i) + (kx ! i))
      -- Joseph-form symmetric covariance update: P = (I - KH) P (I - KH)^T + K R K^T
      kh = matmul kMat hMat
      eye4 = eyeTab @StIx @Double
      ikh = forIx @(IxProd StIx StIx) (\ij -> (eye4 ! ij) - (kh ! ij))
      term1 = matmul (matmul ikh pPred) (transposeTab ikh)
      term2 = matmul (matmul kMat rMat) kT
      pUpd = forIx @(IxProd StIx StIx) (\ij -> (term1 ! ij) + (term2 ! ij))
   in (xUpd, pUpd, stepNLL)

-- | Step adapter for 'runIterateWithCtx' over @T = 60@ observations.
kalmanStep ::
  Expr Int64 ->
  Tab KFCtx (Expr Double) ->
  Tab KFState (Expr Double) ->
  Tab (IxSum KFState KFDiag) (Expr Double)
kalmanStep t ctx st =
  let dt = ctx ! IxConst 120
      qVar = ctx ! IxConst 121
      rVar = ctx ! IxConst 122
      yObs =
        forIx @ObsIx $ \(IxOrd c) ->
          ctx ! IxOrd (2 * t + c)
      xPrev = forIx @StIx (\(IxOrd i) -> st ! IxOrd i)
      pPrev = forIx @(IxProd StIx StIx) (\(IxPair (IxOrd r) (IxOrd c)) -> st ! IxOrd (4 + 4 * r + c))
      cumNLL = st ! IxConst 20
      (xUpd, pUpd, stepNLL) = kalmanStepPure dt qVar rVar xPrev pPrev yObs
      nextSt =
        forIx @KFState $ \(IxOrd idx) ->
          select
            (idx .< 4)
            (xUpd ! IxOrd idx)
            ( select
                (idx .< 20)
                ( let pIdx = idx - 4
                      r = pIdx `quotExpr` 4
                      c = pIdx - 4 * r
                   in pUpd ! IxPair (IxOrd r) (IxOrd c)
                )
                (cumNLL + stepNLL)
            )
      diag =
        tabFromList @KFDiag
          [ xUpd ! IxConst 0,
            xUpd ! IxConst 1,
            xUpd ! IxConst 2,
            xUpd ! IxConst 3,
            stepNLL
          ]
   in concatTab nextSt diag
  where
    quotExpr a b = select (a .< b) 0 (select (a .< 2 * b) 1 (select (a .< 3 * b) 2 3))

-- | Differentiable 4-step Kalman innovation negative log-likelihood w.r.t.
-- @[log q_std, log r_std]@ for exact AD verification through 'choleskySolveMat'
-- and 'logdetAndInvQuadForm'.
kalmanNegLogLik4 ::
  Expr Double ->
  MatrixTab 4 ObsDim (Expr Double) ->
  VectorTab 2 (Expr Double) ->
  Expr Double
kalmanNegLogLik4 dt obs4 logParams =
  let qStd = exp (logParams ! IxConst 0)
      rStd = exp (logParams ! IxConst 1)
      qVar = qStd * qStd
      rVar = rStd * rStd
      x0 = forIx @StIx (\_ -> 0.0)
      p0 = forIx @(IxProd StIx StIx) (\(IxPair i j) -> select (ixOrd i .== ixOrd j) 2.0 0.0)
      go 4 _ _ acc = acc
      go k xCur pCur acc =
        let yk = forIx @ObsIx (\c -> obs4 ! IxPair (IxConst k) c)
            (xNext, pNext, nllK) = kalmanStepPure dt qVar rVar xCur pCur yk
         in go (k + 1) xNext pNext (acc + nllK)
   in go 0 x0 p0 0.0

runKalmanFilter :: CommonOpts -> KalmanConfig -> IO KalmanResult
runKalmanFilter opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (truePts, obsPts, obsFlat) = generateRadarTrack seed cfg
      dt = kfDt cfg
      qVar = kfProcessStd cfg * kfProcessStd cfg
      rVar = kfObsStd cfg * kfObsStd cfg
      ctxVec = obsFlat VS.++ VS.fromList [dt, qVar, rVar]
      -- Initial state: x0 = [0, 0, 1, 0.5], P0 = 2 * I_4, cumNLL = 0
      p0List = [if r == c then 2.0 else 0.0 | r <- [0 :: Int .. 3], c <- [0 :: Int .. 3]]
      st0 = VS.fromList ([0.0, 0.0, 1.0, 0.5] ++ p0List ++ [0.0])

  (finalSt, diags) <-
    runIterateWithCtx @KFCtx @KFState @KFDiag
      opts
      bCfg
      emptyDimEnv
      60
      kalmanStep
      ctxVec
      st0

  let estPts = [(diags VS.! (5 * t), diags VS.! (5 * t + 1)) | t <- [0 .. 59]]
      totalNLL = finalSt VS.! 20
      rmseOf ps =
        sqrt $
          sum [(x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int) | ((x1, y1), (x2, y2)) <- zip truePts ps]
            / fromIntegral (length truePts)
      obsRMSE = rmseOf obsPts
      fltRMSE = rmseOf estPts

  -- Verify AD gradient of 4-step Kalman innovation log-likelihood vs independent pure-Haskell FD
  let obs4 = VS.slice 0 8 obsFlat
      theta = VS.fromList [log (kfProcessStd cfg), log (kfObsStd cfg)]
  adGrad <- runTensorWith opts bCfg emptyDimEnv (\o p -> grad (kalmanNegLogLik4 (lit dt) o) p) obs4 theta
  let evalNLL4Pure :: VS.Vector Double -> Double
      evalNLL4Pure th =
        let qStd = exp (th VS.! 0)
            rStd = exp (th VS.! 1)
            qV = qStd * qStd
            rV = rStd * rStd
            dt2 = dt * dt
            dt3 = 0.5 * dt2 * dt
            dt4 = 0.25 * dt2 * dt2
            fM =
              [ [1.0, 0.0, dt, 0.0],
                [0.0, 1.0, 0.0, dt],
                [0.0, 0.0, 1.0, 0.0],
                [0.0, 0.0, 0.0, 1.0]
              ]
            qM =
              [ [qV * dt4 + 1.0e-6, 0.0, qV * dt3, 0.0],
                [0.0, qV * dt4 + 1.0e-6, 0.0, qV * dt3],
                [qV * dt3, 0.0, qV * dt2 + 1.0e-6, 0.0],
                [0.0, qV * dt3, 0.0, qV * dt2 + 1.0e-6]
              ]
            rD = rV + 1.0e-6
            mm a b = [[sum [a !! r !! k * b !! k !! c | k <- [0 :: Int .. 3]] | c <- [0 :: Int .. 3]] | r <- [0 :: Int .. 3]]
            tr a = [[a !! r !! c | r <- [0 :: Int .. 3]] | c <- [0 :: Int .. 3]]
            go (4 :: Int) _ _ acc = acc
            go k xCur pCur acc =
              let xPred = [sum (zipWith (*) row xCur) | row <- fM]
                  fpft = mm (mm fM pCur) (tr fM)
                  pPred = zipWith (zipWith (+)) fpft qM
                  y0 = obs4 VS.! (2 * k)
                  y1 = obs4 VS.! (2 * k + 1)
                  v0 = y0 - (xPred !! 0)
                  v1 = y1 - (xPred !! 1)
                  s00 = (pPred !! 0 !! 0) + rD
                  s01 = pPred !! 0 !! 1
                  s11 = (pPred !! 1 !! 1) + rD
                  detS = s00 * s11 - s01 * s01
                  inv00 = s11 / detS
                  inv01 = negate s01 / detS
                  inv11 = s00 / detS
                  quadS = v0 * (inv00 * v0 + inv01 * v1) + v1 * (inv01 * v0 + inv11 * v1)
                  stepNLL = 0.5 * (quadS + log detS + 2.0 * log (2.0 * pi))
                  -- K = P H^T S^{-1}, where (P H^T)_{r,c} = pPred[r][c] for c in {0,1}
                  kM =
                    [ [ (pPred !! r !! 0) * inv00 + (pPred !! r !! 1) * inv01,
                        (pPred !! r !! 0) * inv01 + (pPred !! r !! 1) * inv11
                      ]
                      | r <- [0 .. 3]
                    ]
                  xNext = [xPred !! r + (kM !! r !! 0) * v0 + (kM !! r !! 1) * v1 | r <- [0 .. 3]]
                  ikh =
                    [ [ (if r == c then 1.0 else 0.0) - (if c < 2 then kM !! r !! c else 0.0)
                        | c <- [0 .. 3]
                      ]
                      | r <- [0 .. 3]
                    ]
                  t1 = mm (mm ikh pPred) (tr ikh)
                  t2 = [[rD * ((kM !! r !! 0) * (kM !! c !! 0) + (kM !! r !! 1) * (kM !! c !! 1)) | c <- [0 .. 3]] | r <- [0 .. 3]]
                  pNext = zipWith (zipWith (+)) t1 t2
               in go (k + 1) xNext pNext (acc + stepNLL)
            pInit = [[if r == c then 2.0 else 0.0 | c <- [0 :: Int .. 3]] | r <- [0 :: Int .. 3]]
         in go 0 [0.0, 0.0, 0.0, 0.0] pInit 0.0
      eps = 1.0e-6
      fdVals =
        [ let tp = theta VS.// [(k, theta VS.! k + eps)]
              tm = theta VS.// [(k, theta VS.! k - eps)]
           in (evalNLL4Pure tp - evalNLL4Pure tm) / (2.0 * eps)
          | k <- [0, 1]
        ]
      fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  pure
    KalmanResult
      { krObsRMSE = obsRMSE,
        krFilteredRMSE = fltRMSE,
        krTotalNegLogLik = totalNLL,
        krAdGrad = adGrad,
        krAdGradErr = adErr,
        krTruePos = truePts,
        krObsPos = obsPts,
        krEstPos = estPts
      }

runWith :: CommonOpts -> KalmanConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runKalmanFilter opts cfg
  writeCSV
    (outDir </> "kalman_trajectory.csv")
    ["step", "true_x", "true_y", "obs_x", "obs_y", "est_x", "est_y"]
    [ [fromIntegral t, tx, ty, ox, oy, ex, ey]
      | (t, ((tx, ty), (ox, oy), (ex, ey))) <- zip [0 :: Int ..] (zip3 (krTruePos res) (krObsPos res) (krEstPos res))
    ]
  writeLineSVGWith
    (outDir </> "kalman_trajectory.svg")
    (defaultPlotConfig {plotTitle = "2D Radar Tracking — 4D Joseph-Form Kalman Filter", plotXLabel = "x", plotYLabel = "y"})
    [ ("True Trajectory", "#2ca02c", krTruePos res),
      ("Filtered Estimate", "#1f77b4", krEstPos res),
      ("Noisy Radar Obs", "#ff7f0e", krObsPos res)
    ]
  putStrLn "=== Janus Example: 4D Linear-Gaussian Kalman Filter (choleskySolveMat + logdetAndInvQuadForm + AD) ==="
  printf "obs_rmse = %.6f\n" (krObsRMSE res)
  printf "filtered_rmse = %.6f\n" (krFilteredRMSE res)
  printf "rmse_ratio = %.4f\n" (krFilteredRMSE res / max 1.0e-12 (krObsRMSE res))
  printf "total_neg_loglik = %.6f\n" (krTotalNegLogLik res)
  printf "ad_grad_rel_err = %.3e\n" (krAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultKalmanConfig
