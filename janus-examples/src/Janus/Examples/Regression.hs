{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Basis Function & Kernel Ridge Regression in @Janus.Tensor@ (ported from
-- Dex @regression.dx@).
--
-- Fits both RBF Kernel Ridge Regression and explicit Fourier + Linear Basis
-- Ridge Regression to noisy samples of @f(x) = x + sin(20 * x)@ using pure
-- index-first contractions ('matmulT', 'matvecT', 'transposeTab', 'sumIx')
-- and a compact partial-pivoting 'solveLinearST' solver.
module Janus.Examples.Regression
  ( NTrain,
    NEval,
    NBasis,
    RegressionConfig (..),
    defaultRegressionConfig,
    validateRegressionConfig,
    RegressionResult (..),
    trueFunctionExpr,
    rbfKernelExpr,
    solveLinearST,
    generateRegressionData,
    rbfSolveAlpha,
    rbfPredict,
    rbfKernelRidge,
    basisDesignMatrix,
    basisSolveWeights,
    basisPredict,
    basisRidge,
    fitAndEvaluateRegression,
    runRegressionWith,
    runRegression,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.TypeNats (KnownNat, natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (eyeTab, linspace, liveMTab, maxE, tabFromList)
import Janus.Tensor
import Numeric (showFFloat)
import System.FilePath ((</>))

type NTrain = 64
type NEval = 200
type NBasis = 18

data RegressionConfig = RegressionConfig
  { rcNoiseSigma :: !Double,
    rcRbfLengthscale :: !Double,
    rcRbfLambda :: !Double,
    rcBasisLambda :: !Double
  }
  deriving (Eq, Show)

defaultRegressionConfig :: RegressionConfig
defaultRegressionConfig =
  RegressionConfig
    { rcNoiseSigma = 0.1,
      rcRbfLengthscale = 0.05,
      rcRbfLambda = 1.0e-3,
      rcBasisLambda = 1.0e-3
    }

validateRegressionConfig :: RegressionConfig -> Either String RegressionConfig
validateRegressionConfig cfg
  | badNonNeg (rcNoiseSigma cfg) = Left ("Invalid noise sigma " ++ show (rcNoiseSigma cfg) ++ ": expected a finite number >= 0.")
  | not (isFin (rcRbfLengthscale cfg)) || rcRbfLengthscale cfg <= 0.0 =
      Left ("Invalid lengthscale " ++ show (rcRbfLengthscale cfg) ++ ": expected a finite number > 0.")
  | badNonNeg (rcRbfLambda cfg) = Left ("Invalid rbf-lambda " ++ show (rcRbfLambda cfg) ++ ": expected a finite number >= 0.")
  | badNonNeg (rcBasisLambda cfg) = Left ("Invalid basis-lambda " ++ show (rcBasisLambda cfg) ++ ": expected a finite number >= 0.")
  | otherwise = Right cfg
  where
    isFin x = not (isNaN x || isInfinite x)
    badNonNeg x = not (isFin x) || x < 0.0

data RegressionResult = RegressionResult
  { rrSeed :: !Word64,
    rrTrainPoints :: ![(Double, Double, Double)],
    rrEvalCurve :: ![(Double, Double, Double, Double)],
    rrRbfRmse :: !Double,
    rrBasisRmse :: !Double,
    rrRbfTrainMse :: !Double,
    rrBasisTrainMse :: !Double
  }
  deriving (Eq, Show)

-- | Ground-truth target @f(x) = x + sin(20 * x)@.
trueFunctionExpr :: Expr Double -> Expr Double
trueFunctionExpr x = x + sin (20.0 * x)

-- | Gaussian RBF kernel @exp(-(x - y)^2 / (2 * ell^2))@.
rbfKernelExpr :: Expr Double -> Expr Double -> Expr Double -> Expr Double
rbfKernelExpr ell x1 x2 =
  let d = x1 - x2
      denom = 2.0 * ell * ell
      valid = ell .> 0.0 .&& denom .> 0.0
   in select (d .== 0.0) 1.0 (select valid (exp (-(d * d) / select valid denom 1.0)) 0.0)

-- | Solve @A x = b@ via Gaussian elimination with partial pivoting inside
-- 'TensorST' (needed because core @Janus.Tensor@ does not yet provide a
-- built-in linear-solve primitive like Dex's @linalg.solve@).
solveLinearST ::
  forall n.
  (KnownNat n) =>
  Tab ('IxProd ('IxFin n) ('IxFin n)) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double)
solveLinearST aIn bIn =
  let maxA = maxIx @('IxProd ('IxFin n) ('IxFin n)) (\p -> abs (aIn ! p))
      tol = maxE 1.0e-300 (1.0e-15 * maxA)
      nOrd = lit (fromIntegral (natVal (Proxy @n)) :: Int64)
   in runTensorST $ do
        aMat <- newMTab aIn
        bVec <- newMTab bIn
        xVec <- newMTab (forIx @('IxFin n) (const 0.0))
        pivValR <- newTRef (0.0 :: Expr Double)
        pivRowR <- newTRef (0 :: Expr Int64)
        let a = liveMTab aMat
            b = liveMTab bVec
            x = liveMTab xVec
        -- Forward elimination with partial pivoting
        forST_ @('IxFin n) $ \k -> do
          let kOrd = ixOrd k
          writeTRef pivValR (abs (a ! ixPair k k))
          writeTRef pivRowR kOrd
          forST_ @('IxFin n) $ \r ->
            whenST (ixOrd r .> kOrd) $ do
              let cand = abs (a ! ixPair r k)
              curMax <- readTRef pivValR
              whenST (cand .> curMax) $ do
                writeTRef pivValR cand
                writeTRef pivRowR (ixOrd r)
          pOrd <- readTRef pivRowR
          whenST (pOrd ./= kOrd) $ do
            let pIx = ixFromOrd @('IxFin n) pOrd
            forST_ @('IxFin n) $ \j ->
              whenST (ixOrd j .>= kOrd) $ do
                akj <- readMTab aMat (ixPair k j)
                apj <- readMTab aMat (ixPair pIx j)
                writeMTab aMat (ixPair k j) apj
                writeMTab aMat (ixPair pIx j) akj
            bk <- readMTab bVec k
            bp <- readMTab bVec pIx
            writeMTab bVec k bp
            writeMTab bVec pIx bk
          diagVal <- readMTab aMat (ixPair k k)
          whenST (abs diagVal .> tol) $ do
            bk <- readMTab bVec k
            forST_ @('IxFin n) $ \i ->
              whenST (ixOrd i .> kOrd) $ do
                aik <- readMTab aMat (ixPair i k)
                let f = aik / diagVal
                writeMTab aMat (ixPair i k) 0.0
                forST_ @('IxFin n) $ \j ->
                  whenST (ixOrd j .> kOrd) $
                    writeMTab aMat (ixPair i j) ((a ! ixPair i j) - f * (a ! ixPair k j))
                writeMTab bVec i ((b ! i) - f * bk)
        -- Back-substitution using functional sumIx over liveMTab
        forST_ @('IxFin n) $ \t -> do
          let iOrd = nOrd - 1 - ixOrd t
              iIx = ixFromOrd @('IxFin n) iOrd
              s = sumIx @('IxFin n) (\j -> select (ixOrd j .> iOrd) ((a ! ixPair iIx j) * (x ! j)) 0.0)
              aii = a ! ixPair iIx iIx
          whenST (abs aii .> tol) $
            writeMTab xVec iIx (((b ! iIx) - s) / aii)
        freezeMTab xVec

-- | Generate synthetic training samples @(x_i, y_noisy_i, y_true_i)@ in Janus.
generateRegressionData ::
  forall n.
  (KnownNat n) =>
  Expr Word64 ->
  Expr Double ->
  Tab ('IxProd ('IxFin n) ('IxFin 3)) (Expr Double)
generateRegressionData seed sigma =
  let noiseKey = randSplitKey seed (lit 1)
      xs = letTab $ forIx @('IxFin n) (randUniform01 seed . castT . ixOrd)
      ysTrue = letTab $ fmap trueFunctionExpr xs
      ysNoisy = letTab $ forIx @('IxFin n) (\i -> (ysTrue ! i) + sigma * randNormal01 noiseKey (castT (ixOrd i)))
   in forIx $ \p -> tabFromList @('IxFin 3) [xs ! ixFst p, ysNoisy ! ixFst p, ysTrue ! ixFst p] ! ixSnd p

-- | Solve for dual RBF kernel ridge weights @alpha = (K + lambda I)^(-1) y@.
rbfSolveAlpha ::
  forall n.
  (KnownNat n) =>
  Expr Double ->
  Expr Double ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double)
rbfSolveAlpha ell lambdaRbf xsTrain ysTrain =
  let gram =
        letTab $
          forIx @('IxProd ('IxFin n) ('IxFin n)) $ \p ->
            rbfKernelExpr ell (xsTrain ! ixFst p) (xsTrain ! ixSnd p) + lambdaRbf * (eyeTab ! p)
   in solveLinearST gram ysTrain

-- | Evaluate RBF kernel ridge predictions at query points @xQuery@.
rbfPredict ::
  forall n m.
  (KnownNat n, KnownNat m) =>
  Expr Double ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin m) (Expr Double) ->
  Tab ('IxFin m) (Expr Double)
rbfPredict ell xsTrain alpha xQuery =
  matvecT (forIx (\p -> rbfKernelExpr ell (xQuery ! ixFst p) (xsTrain ! ixSnd p))) alpha

-- | End-to-end RBF kernel ridge regression on query grid @xQuery@.
rbfKernelRidge ::
  forall n m.
  (KnownNat n, KnownNat m) =>
  Expr Double ->
  Expr Double ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin m) (Expr Double) ->
  Tab ('IxFin m) (Expr Double)
rbfKernelRidge ell lambdaRbf xsTrain ysTrain =
  rbfPredict ell xsTrain (letTab (rbfSolveAlpha ell lambdaRbf xsTrain ysTrain))

-- | Explicit 18-column Fourier + linear basis feature map:
-- @[1, x, sin(pi*x), cos(pi*x), ..., sin(8*pi*x), cos(8*pi*x)]@.
basisDesignMatrix ::
  forall n.
  (KnownNat n) =>
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxProd ('IxFin n) ('IxFin NBasis)) (Expr Double)
basisDesignMatrix xs =
  forIx $ \p ->
    let x = xs ! ixFst p
        j = ixOrd (ixSnd p)
        angle = pi * castT (quotT j 2) * x
        trigFeat = select (remT j 2 .== 0) (sin angle) (cos angle)
     in select (j .== 0) 1.0 (select (j .== 1) x trigFeat)

-- | Solve regularized normal equations @(Phi^T Phi + lambda I) w = Phi^T y@.
basisSolveWeights ::
  forall n.
  (KnownNat n) =>
  Expr Double ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin NBasis) (Expr Double)
basisSolveWeights lambdaBasis xsTrain ysTrain =
  let phi = letTab (basisDesignMatrix xsTrain)
      phiT = letTab (transposeTab phi)
      xTx = letTab (matmulT phiT phi)
      gram = letTab $ xTx ^+^ lambdaBasis *^ eyeTab
      rhs = letTab (matvecT phiT ysTrain)
   in solveLinearST gram rhs

-- | Predict with explicit Fourier + linear basis weights @w@ on @xQuery@.
basisPredict ::
  forall m.
  (KnownNat m) =>
  Tab ('IxFin NBasis) (Expr Double) ->
  Tab ('IxFin m) (Expr Double) ->
  Tab ('IxFin m) (Expr Double)
basisPredict weights xQuery = matvecT (basisDesignMatrix xQuery) weights

-- | End-to-end explicit Fourier + linear basis ridge regression on @xQuery@.
basisRidge ::
  forall n m.
  (KnownNat n, KnownNat m) =>
  Expr Double ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin n) (Expr Double) ->
  Tab ('IxFin m) (Expr Double) ->
  Tab ('IxFin m) (Expr Double)
basisRidge lambdaBasis xsTrain ysTrain =
  basisPredict (letTab (basisSolveWeights lambdaBasis xsTrain ysTrain))

mseExpr :: forall k. (KnownNat k) => Tab ('IxFin k) (Expr Double) -> Tab ('IxFin k) (Expr Double) -> Expr Double
mseExpr a b = quadranceT (a ^-^ b) / lit (fromIntegral (natVal (Proxy @k)))

-- | Fit both RBF kernel ridge and Fourier+linear basis ridge models and pack
-- the @(NEval + 1) x 4@ evaluation + metrics table.
fitAndEvaluateRegression ::
  Tab ('IxFin NTrain) (Expr Double) ->
  Tab ('IxFin NTrain) (Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxFin 201) ('IxFin 4)) (Expr Double)
fitAndEvaluateRegression xsTrain ysTrain ell lambdaRbf lambdaBasis =
  let xGrid = letTab (linspace @('IxFin NEval) 0.0 1.0)
      yTrueGrid = letTab (fmap trueFunctionExpr xGrid)
      alpha = letTab (rbfSolveAlpha ell lambdaRbf xsTrain ysTrain)
      weights = letTab (basisSolveWeights lambdaBasis xsTrain ysTrain)
      yRbfGrid = letTab (rbfPredict ell xsTrain alpha xGrid)
      yBasisGrid = letTab (basisPredict weights xGrid)
      yRbfTrain = letTab (rbfPredict ell xsTrain alpha xsTrain)
      yBasisTrain = letTab (basisPredict weights xsTrain)
      metrics =
        tabFromList @('IxFin 4)
          [ sqrt (mseExpr yRbfGrid yTrueGrid),
            sqrt (mseExpr yBasisGrid yTrueGrid),
            mseExpr yRbfTrain ysTrain,
            mseExpr yBasisTrain ysTrain
          ]
      nEvalOrd = lit (fromIntegral (natVal (Proxy @NEval)) :: Int64)
   in forIx $ \p ->
        let rOrd = ixOrd (ixFst p)
            cIx = ixSnd p
            mIx = ixFromOrd @('IxFin NEval) (select (rOrd .< nEvalOrd) rOrd 0)
            gridRow = tabFromList @('IxFin 4) [xGrid ! mIx, yRbfGrid ! mIx, yBasisGrid ! mIx, yTrueGrid ! mIx]
         in select (rOrd .< nEvalOrd) (gridRow ! cIx) (metrics ! cIx)

runRegressionWith :: CommonOpts -> RegressionConfig -> IO RegressionResult
runRegressionWith opts cfg = do
  _ <- either (ioError . userError) pure (validateRegressionConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nTrain = fromIntegral (natVal (Proxy @NTrain)) :: Int
      nEval = fromIntegral (natVal (Proxy @NEval)) :: Int
  trainFlat <- runTensorWith opts bCfg emptyDimEnv (generateRegressionData @NTrain) seed (rcNoiseSigma cfg)
  let xsVec = VS.generate nTrain (\i -> trainFlat VS.! (3 * i))
      ysVec = VS.generate nTrain (\i -> trainFlat VS.! (3 * i + 1))
      trainPts = [(trainFlat VS.! (3 * i), trainFlat VS.! (3 * i + 1), trainFlat VS.! (3 * i + 2)) | i <- [0 .. nTrain - 1]]
  evalFlat <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      fitAndEvaluateRegression
      xsVec
      ysVec
      (rcRbfLengthscale cfg)
      (rcRbfLambda cfg)
      (rcBasisLambda cfg)
  let evalCurve =
        [(evalFlat VS.! (4 * m), evalFlat VS.! (4 * m + 1), evalFlat VS.! (4 * m + 2), evalFlat VS.! (4 * m + 3)) | m <- [0 .. nEval - 1]]
      mBase = 4 * nEval
  pure
    RegressionResult
      { rrSeed = seed,
        rrTrainPoints = trainPts,
        rrEvalCurve = evalCurve,
        rrRbfRmse = evalFlat VS.! mBase,
        rrBasisRmse = evalFlat VS.! (mBase + 1),
        rrRbfTrainMse = evalFlat VS.! (mBase + 2),
        rrBasisTrainMse = evalFlat VS.! (mBase + 3)
      }

runRegression :: CommonOpts -> RegressionConfig -> IO RegressionResult
runRegression opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runRegressionWith opts cfg
  let plotCfg =
        defaultPlotConfig
          { plotTitle = "Basis & RBF Kernel Ridge Regression on x + sin(20x)",
            plotXLabel = "x",
            plotYLabel = "y",
            plotWidth = 720,
            plotHeight = 420
          }
      series =
        [ ("True f(x) = x + sin(20x)", "#2ca02c", [(x, yT) | (x, _, _, yT) <- rrEvalCurve res]),
          ("RBF Ridge (ell=" ++ show (rcRbfLengthscale cfg) ++ ")", "#1f77b4", [(x, yR) | (x, yR, _, _) <- rrEvalCurve res]),
          ("Fourier+Linear Basis Ridge", "#ff7f0e", [(x, yB) | (x, _, yB, _) <- rrEvalCurve res])
        ]
  writeCSV (outDir </> "fit_curve.csv") ["x", "y_rbf", "y_basis", "y_true"] [[x, yR, yB, yT] | (x, yR, yB, yT) <- rrEvalCurve res]
  writeCSV (outDir </> "train_data.csv") ["x", "y_noisy", "y_true"] [[x, yN, yT] | (x, yN, yT) <- rrTrainPoints res]
  writeLineSVGWith (outDir </> "regression_fit.svg") plotCfg series
  putStrLn ("seed = " ++ show (rrSeed res))
  putStrLn ("n_train = " ++ show (length (rrTrainPoints res)))
  putStrLn ("n_eval = " ++ show (length (rrEvalCurve res)))
  putStrLn ("noise_sigma = " ++ fmt6 (rcNoiseSigma cfg))
  putStrLn ("rbf_lengthscale = " ++ fmt6 (rcRbfLengthscale cfg))
  putStrLn ("rbf_lambda = " ++ fmt6 (rcRbfLambda cfg))
  putStrLn ("basis_features = " ++ show (natVal (Proxy @NBasis)))
  putStrLn ("basis_lambda = " ++ fmt6 (rcBasisLambda cfg))
  putStrLn ("rbf_rmse = " ++ fmt6 (rrRbfRmse res))
  putStrLn ("basis_rmse = " ++ fmt6 (rrBasisRmse res))
  putStrLn ("rbf_train_mse = " ++ fmt6 (rrRbfTrainMse res))
  putStrLn ("basis_train_mse = " ++ fmt6 (rrBasisTrainMse res))
  pure res
  where
    fmt6 v = showFFloat (Just 6) v ""

run :: CommonOpts -> IO ()
run opts = runRegression opts defaultRegressionConfig >> pure ()
