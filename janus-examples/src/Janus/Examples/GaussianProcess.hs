{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Exact Gaussian Process Regression with Marginal Log-Likelihood (MLL)
-- Hyperparameter Optimization in @Janus.Tensor@.
--
-- Showcases BLIS/LAPACK dense linear algebra and analytic AD:
--
-- 1. __Fused 'logdetAndInvQuadForm'__: computes @log |K(theta)|@ and
--    @y^T K(theta)^{-1} y@ from a single Cholesky factorization, and
--    differentiates directly w.r.t. the plain 'Generic' record
--    'GPParams' @(gpLogLen, gpLogSigF, gpLogSigN)@ via 'valueAndGrad'.
-- 2. __Exact Cholesky posterior ('cholesky', 'solveTriangularLeft',
--    'solveTriangularVec')__: computes posterior predictive mean @mu_*@ and
--    predictive variance @var_*@ across a dense test grid.
-- 3. __Compiled Adam optimization ('iterateWithCtx' + 'adamStepDefault')__:
--    runs all MLL hyperparameter optimization steps inside a single compiled
--    kernel across @IO@, @C@ (Classic/ILP), and @CUDA@.
module Janus.Examples.GaussianProcess
  ( NTrain,
    NTest,
    GPParams (..),
    GPConfig (..),
    defaultGPConfig,
    GPStepRecord (..),
    GPResult (..),
    rbfKernelMatrix,
    gpNegMLL,
    gpPredictKernel,
    runGaussianProcess,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxUnit,
    MatrixTab,
    TriDiag (NonUnitDiag),
    TriTrans (ConjTrans, NoTrans),
    TriUplo (LowerTri),
    VectorTab,
    bindDim,
    cholesky,
    contract,
    emptyDimEnv,
    forIx,
    ind,
    iterateWithCtx,
    kronecker,
    lit,
    logdetAndInvQuadForm,
    quotT,
    remT,
    select,
    solveTriangularLeft,
    solveTriangularVec,
    sumOver,
    tabFromList,
    vecmat,
    (!),
    (.*),
    (.<),
    (.==),
    (.>),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( AdamState (..),
    adamStepDefault,
    initAdam,
    l2Norm,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NTrain = 32

type NTest = 64

type TrainIx = IxFin NTrain

type TestIx = IxFin NTest

type ParamIx = IxFin 3

type GPDiag = IxFin 5

-- | RBF Gaussian Process log-hyperparameters.
data GPParams = GPParams
  { gpLogLen :: !(Expr Double),
    gpLogSigF :: !(Expr Double),
    gpLogSigN :: !(Expr Double)
  }
  deriving stock (Generic)

data GPConfig = GPConfig
  { gpSteps :: !Int,
    gpLearningRate :: !Double,
    gpNoiseStd :: !Double
  }
  deriving (Eq, Show)

defaultGPConfig :: GPConfig
defaultGPConfig =
  GPConfig
    { gpSteps = 35,
      gpLearningRate = 0.08,
      gpNoiseStd = 0.12
    }

data GPStepRecord = GPStepRecord
  { gsrIter :: !Int,
    gsrNegMLL :: !Double,
    gsrGradNorm :: !Double,
    gsrLengthscale :: !Double,
    gsrSignalStd :: !Double,
    gsrNoiseStd :: !Double
  }
  deriving (Eq, Show)

data GPResult = GPResult
  { gprInitialNegMLL :: !Double,
    gprFinalNegMLL :: !Double,
    gprLearnedLengthscale :: !Double,
    gprLearnedSignalStd :: !Double,
    gprLearnedNoiseStd :: !Double,
    gprAdGradErr :: !Double,
    gprPredictiveRMSE :: !Double,
    gprCoverage95 :: !Double,
    gprTrainX :: !(VS.Vector Double),
    gprTrainY :: !(VS.Vector Double),
    gprTestX :: !(VS.Vector Double),
    gprTrueY :: !(VS.Vector Double),
    gprPredMean :: !(VS.Vector Double),
    gprPredStd :: !(VS.Vector Double),
    gprTrace :: ![GPStepRecord]
  }
  deriving (Eq, Show)

trueFn :: Double -> Double
trueFn x = sin (1.4 * x) + 0.35 * cos (2.8 * x)

generateGPData :: Word64 -> Double -> (VS.Vector Double, VS.Vector Double, VS.Vector Double, VS.Vector Double)
generateGPData seed noiseStd =
  let nTr = 32 :: Int
      nTe = 64 :: Int
      xTr = VS.generate nTr (\i -> -3.0 + 6.0 * fromIntegral i / fromIntegral (nTr - 1))
      xTe = VS.generate nTe (\i -> -3.2 + 6.4 * fromIntegral i / fromIntegral (nTe - 1))
      yTrue = VS.map trueFn xTe
      normals = go nTr (mkSMGen seed) []
      go 0 _ acc = reverse acc
      go k g acc =
        let (u1Raw, g1) = nextDouble g
            (u2, g2) = nextDouble g1
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in go (k - 1) g2 (z : acc)
      yTr = VS.zipWith (\x z -> trueFn x + noiseStd * z) xTr (VS.fromList normals)
   in (xTr, yTr, xTe, yTrue)

-- | RBF covariance matrix @K_ij = sigma_f^2 * exp(-0.5 * (x_i - x_j)^2 / ell^2) + (sigma_n^2 + jitter) * delta_ij@.
rbfKernelMatrix ::
  VectorTab NTrain (Expr Double) ->
  GPParams ->
  MatrixTab NTrain NTrain (Expr Double)
rbfKernelMatrix xTrain (GPParams logLen logSigF logSigN) =
  let ell = exp logLen
      sigF = exp logSigF
      sigN = exp logSigN
      invEll2 = 1.0 / (ell * ell)
      sf2 = sigF * sigF
      sn2 = sigN * sigN + 1.0e-5
   in forIx @(IxProd TrainIx TrainIx) $ \(IxPair i j) ->
        let d = (xTrain ! i) - (xTrain ! j)
            kVal = sf2 * exp (-0.5 * d * d * invEll2)
         in kVal + sn2 * kronecker i j

-- | Exact GP negative marginal log-likelihood:
-- @0.5 * (y^T K^{-1} y + log |K| + N log(2*pi))@ via fused 'logdetAndInvQuadForm'.
gpNegMLL ::
  VectorTab NTrain (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  GPParams ->
  Expr Double
gpNegMLL xTrain yTrain theta =
  let kMat = rbfKernelMatrix xTrain theta
      (ld, q) = logdetAndInvQuadForm kMat yTrain
      nConst = lit (32.0 * log (2.0 * pi))
   in 0.5 * (q + ld + nConst)

gpAdamStep ::
  Expr Double ->
  Expr Int64 ->
  (VectorTab NTrain (Expr Double), VectorTab NTrain (Expr Double)) ->
  AdamState GPParams ->
  (AdamState GPParams, VectorTab 5 (Expr Double))
gpAdamStep lr t (xTrain, yTrain) st =
  let theta@(GPParams curLogLen curLogSigF curLogSigN) = adamParams st
      -- Single valueAndGrad per step: log diagnostics for current theta (halves all Cholesky+AD work!)
      (curLoss, g) = valueAndGrad (gpNegMLL xTrain yTrain) theta
      rawSt = adamStepDefault lr t st g
      -- Clamp log-hyperparameters softly to keep optimization numerically clean.
      clampParam raw = select (raw .< -4.0) (-4.0) (select (raw .> 3.0) 3.0 raw)
      GPParams a b c = adamParams rawSt
      nextSt = rawSt {adamParams = GPParams (clampParam a) (clampParam b) (clampParam c)}
      diag =
        tabFromList @GPDiag
          [ curLoss,
            l2Norm g,
            exp curLogLen,
            exp curLogSigF,
            exp curLogSigN
          ]
   in (nextSt, diag)

-- | Exact posterior predictive mean and variance concatenated into @[2, NTest]@.
-- Reuses the single Cholesky factor @L@ for both @alpha = L^{-T} L^{-1} y@ and
-- predictive variance @sf2 - ||L^{-1} K_*||^2@, using 'vecmat' for @K_*^T alpha@.
gpPredictKernel ::
  VectorTab NTrain (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NTest (Expr Double) ->
  GPParams ->
  MatrixTab 2 NTest (Expr Double)
gpPredictKernel xTrain yTrain xTest theta@(GPParams logLen logSigF _) =
  let ell = exp logLen
      sigF = exp logSigF
      invEll2 = 1.0 / (ell * ell)
      sf2 = sigF * sigF
      kMat = rbfKernelMatrix xTrain theta
      lMat = cholesky kMat
      yTri = solveTriangularVec LowerTri NoTrans NonUnitDiag lMat yTrain
      alpha = solveTriangularVec LowerTri ConjTrans NonUnitDiag lMat yTri
      kCross =
        forIx @(IxProd TrainIx TestIx) $ \(IxPair i j) ->
          let d = (xTrain ! i) - (xTest ! j)
           in sf2 * exp (-0.5 * d * d * invEll2)
      -- Predictive mean: alpha^T K_* via BLIS vecmat (no transpose or 1-col reshape!)
      predMean = vecmat alpha kCross
      -- Predictive variance: sf2 - ||L^{-1} K_*||^2
      vMat = solveTriangularLeft LowerTri NoTrans NonUnitDiag lMat kCross
      explained = contract $ \j -> sumOver $ \i -> ind vMat i j .* ind vMat i j
      predVar = forIx @TestIx $ \j -> maxE 1.0e-12 (sf2 - (explained ! j))
   in forIx @(IxProd (IxFin 2) TestIx) $ \(IxPair (IxOrd row) j) ->
        select (row .== 0) (predMean ! j) (predVar ! j)

runGaussianProcess :: CommonOpts -> GPConfig -> IO GPResult
runGaussianProcess opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (xTr, yTr, xTe, yTrue) = generateGPData seed (gpNoiseStd cfg)
      -- Deliberately poor initial log-hyperparameters so optimization does real work
      theta0 = VS.fromList [log 2.5, log 0.4, log 0.5 :: Double]
      eps = 1.0e-6
      dEnv = bindDim "Steps" (gpSteps cfg) emptyDimEnv

  -- Execute initial AD + central FD verification, Adam hyperparameter
  -- optimization, final valueAndGrad, and test-grid posterior prediction in ONE call.
  initLoss :&: adGrad0 :&: fdGrad :&: finalTheta :&: diags :&: finalLoss :&: finalGradVec :&: predFlat <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \x y xTest (th0 :: GPParams) ->
          let (l0, g0) = valueAndGrad (gpNegMLL x y) th0
              fdStep idx (xC, yC, GPParams a0 b0 c0) dummySt =
                let kOrd = quotT idx 2
                    delta = select (remT idx 2 .== 0) (lit eps) (negate (lit eps))
                    thPert =
                      GPParams
                        (a0 + select (kOrd .== 0) delta 0.0)
                        (b0 + select (kOrd .== 1) delta 0.0)
                        (c0 + select (kOrd .== 2) delta 0.0)
                 in (dummySt, forIx @IxUnit (const (gpNegMLL xC yC thPert)))
              (_, fdVals) = iterateWithCtx @(IxFin 6) fdStep (x, y, th0) (0.0 :: Expr Double)
              fdG =
                forIx @ParamIx $ \(IxOrd k) ->
                  ((fdVals ! IxPair (IxOrd (2 * k)) IxUnit) - (fdVals ! IxPair (IxOrd (2 * k + 1)) IxUnit)) / lit (2.0 * eps)
              (finSt, ds) =
                iterateWithCtx @(IxDyn "Steps")
                  (gpAdamStep (lit (gpLearningRate cfg)))
                  (x, y)
                  (initAdam th0)
              finTh = adamParams finSt
              (lFin, gFin) = valueAndGrad (gpNegMLL x y) finTh
              pFlat = gpPredictKernel x y xTest finTh
           in l0 :&: g0 :&: fdG :&: finTh :&: ds :&: lFin :&: gFin :&: pFlat
      )
      xTr
      yTr
      xTe
      theta0

  let adGradErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad0 fdGrad)
      finalGNorm = sqrt (VS.sum (VS.map (\g -> g * g) finalGradVec))
      stepRecs =
        [ let base = s * 5
           in GPStepRecord
                { gsrIter = s,
                  gsrNegMLL = diags VS.! base,
                  gsrGradNorm = diags VS.! (base + 1),
                  gsrLengthscale = diags VS.! (base + 2),
                  gsrSignalStd = diags VS.! (base + 3),
                  gsrNoiseStd = diags VS.! (base + 4)
                }
          | s <- [0 .. gpSteps cfg - 1]
        ]
      finRec =
        GPStepRecord
          { gsrIter = gpSteps cfg,
            gsrNegMLL = finalLoss,
            gsrGradNorm = finalGNorm,
            gsrLengthscale = exp (finalTheta VS.! 0),
            gsrSignalStd = exp (finalTheta VS.! 1),
            gsrNoiseStd = exp (finalTheta VS.! 2)
          }
      trace = stepRecs ++ [finRec]
      lastRec = finRec
      predMean = VS.slice 0 64 predFlat
      predVar = VS.slice 64 64 predFlat
      predStd = VS.map sqrt predVar
      sqErrs = VS.zipWith (\a b -> (a - b) * (a - b)) predMean yTrue
      rmse = sqrt (VS.sum sqErrs / fromIntegral (VS.length sqErrs))
      inBand =
        length
          [ ()
            | i <- [0 .. 63],
              abs (predMean VS.! i - yTrue VS.! i) <= 2.0 * (predStd VS.! i) + 0.05
          ]
      cov95 = fromIntegral inBand / 64.0

  pure
    GPResult
      { gprInitialNegMLL = initLoss,
        gprFinalNegMLL = gsrNegMLL lastRec,
        gprLearnedLengthscale = exp (finalTheta VS.! 0),
        gprLearnedSignalStd = exp (finalTheta VS.! 1),
        gprLearnedNoiseStd = exp (finalTheta VS.! 2),
        gprAdGradErr = adGradErr,
        gprPredictiveRMSE = rmse,
        gprCoverage95 = cov95,
        gprTrainX = xTr,
        gprTrainY = yTr,
        gprTestX = xTe,
        gprTrueY = yTrue,
        gprPredMean = predMean,
        gprPredStd = predStd,
        gprTrace = trace
      }

runWith :: CommonOpts -> GPConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runGaussianProcess opts cfg
  writeCSV
    (outDir </> "gp_predictions.csv")
    ["x", "true_y", "pred_mean", "pred_std", "lower_95", "upper_95"]
    [ let x = gprTestX res VS.! i
          yt = gprTrueY res VS.! i
          mu = gprPredMean res VS.! i
          sd = gprPredStd res VS.! i
       in [x, yt, mu, sd, mu - 1.96 * sd, mu + 1.96 * sd]
      | i <- [0 .. VS.length (gprTestX res) - 1]
    ]
  writeCSV
    (outDir </> "gp_mll_trace.csv")
    ["iter", "neg_mll", "grad_norm", "lengthscale", "signal_std", "noise_std"]
    [ [fromIntegral (gsrIter r), gsrNegMLL r, gsrGradNorm r, gsrLengthscale r, gsrSignalStd r, gsrNoiseStd r]
      | r <- gprTrace res
    ]
  let xs = VS.toList (gprTestX res)
      mu = VS.toList (gprPredMean res)
      sd = VS.toList (gprPredStd res)
      yt = VS.toList (gprTrueY res)
  writeLineSVGWith
    (outDir </> "gp_posterior.svg")
    (defaultPlotConfig {plotTitle = "Gaussian Process Posterior (MLL-Optimized RBF)", plotXLabel = "x", plotYLabel = "y"})
    [ ("True f(x)", "#2ca02c", zip xs yt),
      ("GP Mean", "#1f77b4", zip xs mu),
      ("Mean + 2sigma", "#aec7e8", zip xs (zipWith (\m s -> m + 2.0 * s) mu sd)),
      ("Mean - 2sigma", "#aec7e8", zip xs (zipWith (\m s -> m - 2.0 * s) mu sd))
    ]
  putStrLn "=== Janus Example: Exact Gaussian Process Regression (logdetAndInvQuadForm + AD) ==="
  printf "initial_neg_mll = %.6f\n" (gprInitialNegMLL res)
  printf "final_neg_mll = %.6f\n" (gprFinalNegMLL res)
  printf "learned_lengthscale = %.6f\n" (gprLearnedLengthscale res)
  printf "learned_signal_std = %.6f\n" (gprLearnedSignalStd res)
  printf "learned_noise_std = %.6f\n" (gprLearnedNoiseStd res)
  printf "ad_grad_rel_err = %.3e\n" (gprAdGradErr res)
  printf "predictive_rmse = %.6f\n" (gprPredictiveRMSE res)
  printf "coverage_95 = %.4f\n" (gprCoverage95 res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultGPConfig
