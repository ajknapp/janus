{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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
--    differentiates directly through the fused primitive via 'valueAndGrad'
--    to optimize RBF kernel hyperparameters @(log lengthscale, log signal_std,
--    log noise_std)@.
-- 2. __Exact Cholesky posterior ('cholesky', 'solveLowerTri',
--    'choleskySolve')__: computes posterior predictive mean @mu_*@ and
--    predictive variance @var_*@ across a dense test grid.
-- 3. __Compiled Adam optimization ('runIterateWithCtx')__: runs all MLL
--    hyperparameter optimization steps inside a single compiled kernel across
--    @IO@, @C@ (Classic/ILP), and @CUDA@.
module Janus.Examples.GaussianProcess
  ( NTrain,
    NTest,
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
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    TriDiag (NonUnitDiag),
    TriTrans (ConjTrans, NoTrans),
    TriUplo (LowerTri),
    VectorTab,
    bindDim,
    castT,
    cholesky,
    concatTab,
    contract,
    emptyDimEnv,
    forIx,
    ind,
    iterateStepsWithCtx,
    ixOrd,
    lit,
    logdetAndInvQuadForm,
    norm,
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
import Janus.Tensor.AD (valueAndGrad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NTrain = 32

type NTest = 64

type TrainIx = IxFin NTrain

type TestIx = IxFin NTest

type ParamIx = IxFin 3

type GPCtx = IxProd (IxFin 2) TrainIx

type GPState = IxProd (IxFin 3) ParamIx

type GPDiag = IxFin 5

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
  VectorTab 3 (Expr Double) ->
  MatrixTab NTrain NTrain (Expr Double)
rbfKernelMatrix xTrain theta =
  let ell = exp (theta ! IxConst 0)
      sigF = exp (theta ! IxConst 1)
      sigN = exp (theta ! IxConst 2)
      invEll2 = 1.0 / (ell * ell)
      sf2 = sigF * sigF
      sn2 = sigN * sigN + 1.0e-5
   in forIx @(IxProd TrainIx TrainIx) $ \(IxPair i j) ->
        let d = (xTrain ! i) - (xTrain ! j)
            kVal = sf2 * exp (-0.5 * d * d * invEll2)
         in kVal + select (ixOrd i .== ixOrd j) sn2 0.0

-- | Exact GP negative marginal log-likelihood:
-- @0.5 * (y^T K^{-1} y + log |K| + N log(2*pi))@ via fused 'logdetAndInvQuadForm'.
gpNegMLL ::
  VectorTab NTrain (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab 3 (Expr Double) ->
  Expr Double
gpNegMLL xTrain yTrain theta =
  let kMat = rbfKernelMatrix xTrain theta
      (ld, q) = logdetAndInvQuadForm kMat yTrain
      nConst = lit (32.0 * log (2.0 * pi))
   in 0.5 * (q + ld + nConst)

gpAdamStep ::
  Expr Double ->
  Expr Int64 ->
  Tab GPCtx (Expr Double) ->
  Tab GPState (Expr Double) ->
  Tab (IxSum GPState GPDiag) (Expr Double)
gpAdamStep lr t ctx st =
  let xTrain = forIx @TrainIx (\i -> ctx ! IxPair (IxConst 0) i)
      yTrain = forIx @TrainIx (\i -> ctx ! IxPair (IxConst 1) i)
      theta = forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i)
      -- Single valueAndGrad per step: log diagnostics for current theta (halves all Cholesky+AD work!)
      (curLoss, g) = valueAndGrad (gpNegMLL xTrain yTrain) theta
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = liftA2 (\mi gi -> b1 * mi + (1.0 - b1) * gi) m g
      newV = liftA2 (\vi gi -> b2 * vi + (1.0 - b2) * gi * gi) v g
      -- Clamp log-hyperparameters softly to keep optimization numerically clean.
      newTheta =
        forIx @ParamIx $ \i ->
          let raw = (theta ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
           in select (raw .< -4.0) (-4.0) (select (raw .> 3.0) 3.0 raw)
      nextSt =
        forIx @GPState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newTheta ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag =
        tabFromList @GPDiag
          [ curLoss,
            norm g,
            exp (theta ! IxConst 0),
            exp (theta ! IxConst 1),
            exp (theta ! IxConst 2)
          ]
   in concatTab nextSt diag

-- | Exact posterior predictive mean and variance concatenated into @[2, NTest]@.
-- Reuses the single Cholesky factor @L@ for both @alpha = L^{-T} L^{-1} y@ and
-- predictive variance @sf2 - ||L^{-1} K_*||^2@, using 'vecmat' for @K_*^T alpha@.
gpPredictKernel ::
  VectorTab NTrain (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NTest (Expr Double) ->
  VectorTab 3 (Expr Double) ->
  MatrixTab 2 NTest (Expr Double)
gpPredictKernel xTrain yTrain xTest theta =
  let ell = exp (theta ! IxConst 0)
      sigF = exp (theta ! IxConst 1)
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
      ctxVec = xTr VS.++ yTr
      -- Deliberately poor initial log-hyperparameters so optimization does real work
      theta0 = VS.fromList [log 2.5, log 0.4, log 0.5 :: Double]
      st0 = theta0 VS.++ VS.replicate 6 0.0
      eps = 1.0e-6
      dEnv = bindDim "Steps" (gpSteps cfg) emptyDimEnv

  -- Execute initial AD + central FD verification, Adam hyperparameter
  -- optimization, final valueAndGrad, and test-grid posterior prediction in ONE call.
  initLossVec :&: adGrad0 :&: fdGrad :&: finalTheta :&: diags :&: finalLossVec :&: finalGradVec :&: predFlat <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \x y xTest th0 ctxT stInit ->
          let (l0, g0) = valueAndGrad (gpNegMLL x y) th0
              fdAt k =
                let kE = lit (fromIntegral k :: Int64)
                    tp = forIx @ParamIx (\i -> (th0 ! i) + select (ixOrd i .== kE) (lit eps) 0.0)
                    tm = forIx @ParamIx (\i -> (th0 ! i) - select (ixOrd i .== kE) (lit eps) 0.0)
                 in (gpNegMLL x y tp - gpNegMLL x y tm) / lit (2.0 * eps)
              fdG = tabFromList @ParamIx [fdAt (0 :: Int), fdAt (1 :: Int), fdAt (2 :: Int)]
              (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (gpAdamStep (lit (gpLearningRate cfg))) ctxT stInit
              finTh = forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j)
              (lFin, gFin) = valueAndGrad (gpNegMLL x y) finTh
              pFlat = gpPredictKernel x y xTest finTh
           in forIx @IxUnit (const l0)
                :&: g0
                :&: fdG
                :&: finTh
                :&: ds
                :&: forIx @IxUnit (const lFin)
                :&: gFin
                :&: pFlat
      )
      xTr
      yTr
      xTe
      theta0
      ctxVec
      st0

  let initLoss = initLossVec VS.! 0
      adGradErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad0 fdGrad)
      finalLoss = finalLossVec VS.! 0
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
