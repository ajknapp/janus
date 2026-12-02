{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Riemannian Manifold Gradients on the unit sphere \(S^{d-1}\) in purely
-- functional @Janus.Tensor@ (ported from Dex @manifold-gradients.dx@).
--
-- Minimizes \(f(x) = x^T A x\) on \(S^4\) via reverse-mode AD
-- ('valueAndGrad'), tangent-space projection ('riemannianGradSphere'), and
-- spherical retraction ('retractSphere'), iterated with
-- 'Common.Tensor.runIterateWithCtx'.
module Janus.Examples.ManifoldGradients
  ( SphereDim,
    ManifoldConfig (..),
    defaultManifoldConfig,
    validateManifoldConfig,
    ManifoldStepRecord (..),
    ManifoldResult (..),
    targetMatrix,
    initSpherePoint,
    rayleighQuotient,
    riemannianGradSphere,
    retractSphere,
    riemannianStepTensor,
    evalManifoldDiagTensor,
    runManifoldWith,
    runManifoldGradients,
    run,
  )
where

import Data.Int (Int64)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.TypeNats (natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (runIterateWithCtx)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type SphereDim = 5
type SphereMat = IxProd (IxFin SphereDim) (IxFin SphereDim)
type SphereVec = IxFin SphereDim
type ManifoldDiagOut = IxFin 4

data ManifoldConfig = ManifoldConfig
  { mgStepSize :: !Double,
    mgSteps :: !Int
  }
  deriving (Eq, Show)

defaultManifoldConfig :: ManifoldConfig
defaultManifoldConfig = ManifoldConfig {mgStepSize = 0.06, mgSteps = 150}

validateManifoldConfig :: ManifoldConfig -> Either String ManifoldConfig
validateManifoldConfig cfg
  | isNaN (mgStepSize cfg) || isInfinite (mgStepSize cfg) || mgStepSize cfg <= 0.0 =
      Left ("Invalid step-size " ++ show (mgStepSize cfg) ++ ": expected a finite number > 0.")
  | mgSteps cfg < 1 || mgSteps cfg > 100000 =
      Left ("Invalid steps " ++ show (mgSteps cfg) ++ ": expected an integer in [1, 100000].")
  | otherwise = Right cfg

data ManifoldStepRecord = ManifoldStepRecord
  { mrIter :: !Int,
    mrLoss :: !Double,
    mrXNorm :: !Double,
    mrGradNorm :: !Double,
    mrTangentDot :: !Double
  }
  deriving (Eq, Show)

data ManifoldResult = ManifoldResult
  { mrSeed :: !Word64,
    mrConfig :: !ManifoldConfig,
    mrDim :: !Int,
    mrTargetMinEigenvalue :: !Double,
    mrInitialLoss :: !Double,
    mrFinalLoss :: !Double,
    mrFinalXNorm :: !Double,
    mrFinalGradNorm :: !Double,
    mrFinalTangentDot :: !Double,
    mrFinalPoint :: ![Double],
    mrTrace :: ![ManifoldStepRecord]
  }
  deriving (Eq, Show)

-- | Symmetric positive-definite @A = H diag(1, 3, 5, 7, 9) H^T@ with
-- Householder reflector @H = I - 2 u u^T@.
targetMatrix :: MatrixTab SphereDim SphereDim (Expr Double)
targetMatrix =
  let u = fmap ((1.0 / sqrt 8.0) *) (tabFromList @SphereVec [1.0, -1.0, 2.0, -1.0, 1.0])
      hMat = liftA2 (-) eyeTab (fmap (2.0 *) (outerT u u))
      hDiag = forIx @SphereMat (\p@(IxPair _ (IxOrd c)) -> (hMat ! p) * (1.0 + 2.0 * castT c))
   in matmulT hDiag hMat

-- | Sample initial unit vector @x_0 in S^4@.
initSpherePoint :: Expr Word64 -> VectorTab SphereDim (Expr Double)
initSpherePoint seed =
  let z = forIx @SphereVec (randNormal01 seed . castT . ixOrd)
      n2 = quadranceT z
      valid = n2 .> 1.0e-30
      safeNorm = sqrt (select valid n2 1.0)
   in forIx @SphereVec $ \i -> select valid ((z ! i) / safeNorm) (select (ixOrd i .== 0) 1.0 0.0)

-- | Rayleigh quotient @f(x) = x^T A x@.
rayleighQuotient ::
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab (IxProd i i) (Expr a) ->
  Tab i (Expr a) ->
  Expr a
rayleighQuotient aMat x = dotT x (matvecT aMat x)

-- | Tangent-space projection @grad_R f(x) = g - (g . x) x@.
riemannianGradSphere ::
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
riemannianGradSphere x g = liftA2 (-) g (fmap (dotT g x *) x)

-- | Overflow-safe L2 norm @||v||_2@.
safeNormExpr :: VectorTab SphereDim (Expr Double) -> Expr Double
safeNormExpr v =
  let m = maxIx @SphereVec (abs . (v !))
      pos = m .> 0.0
      safeM = select pos m 1.0
      u = fmap (/ safeM) v
   in safeM * sqrt (select pos (quadranceT u) 0.0)

-- | Overflow-safe unit-vector normalization with fallback @fb@.
normalizeSafe :: VectorTab SphereDim (Expr Double) -> VectorTab SphereDim (Expr Double) -> VectorTab SphereDim (Expr Double)
normalizeSafe fb v =
  let m = maxIx @SphereVec (abs . (v !))
      ok = m .> 1.0e-300
      u = forIx @SphereVec (\i -> (v ! i) / select ok m 1.0)
      n = sqrt (select ok (quadranceT u) 1.0)
   in forIx @SphereVec (\i -> select ok ((u ! i) / n) (fb ! i))

-- | Spherical retraction @R_x(v) = (x + v) / ||x + v||_2@, overflow-safe for
-- arbitrarily large finite @v@.
retractSphere :: VectorTab SphereDim (Expr Double) -> VectorTab SphereDim (Expr Double) -> VectorTab SphereDim (Expr Double)
retractSphere x v =
  let isHuge = maxIx @SphereVec (abs . (v !)) .> 1.0e150
      xHuge = normalizeSafe x v
      xNorm = normalizeSafe x (liftA2 (+) x (fmap (select isHuge 0.0) v))
   in forIx @SphereVec (\i -> select isHuge (xHuge ! i) (xNorm ! i))

-- | Single Riemannian gradient descent step returning @concatTab xNext diag@.
riemannianStepTensor ::
  Expr Double ->
  Expr Int64 ->
  MatrixTab SphereDim SphereDim (Expr Double) ->
  VectorTab SphereDim (Expr Double) ->
  Tab (IxSum SphereVec ManifoldDiagOut) (Expr Double)
riemannianStepTensor stepSize _ aMat x =
  let (lossVal, eGrad) = valueAndGrad (rayleighQuotient aMat) x
      rGrad = forIx @SphereVec (riemannianGradSphere x eGrad !)
      maxG = maxIx @SphereVec (abs . (rGrad !))
      bigStep = stepSize .> 1.0e150
      bigGrad = maxG .> 1.0e150
      over150 =
        (bigStep .&& maxG .> 1.0e150 / select bigStep stepSize 1.0)
          .|| (bigGrad .&& stepSize .> 1.0e150 / select bigGrad maxG 1.0)
      scaledStep = select bigStep (stepSize * 1.0e-150) (select bigGrad (stepSize * 1.0e150) stepSize)
      negStep =
        forIx @SphereVec $ \i ->
          let gi = rGrad ! i
           in select over150 0.0 (negate scaledStep * select bigStep (gi * 1.0e150) (select bigGrad (gi * 1.0e-150) gi))
      xRetract = retractSphere x negStep
      xHugeGrad = normalizeSafe x (fmap negate rGrad)
      xNext = forIx @SphereVec (\i -> select over150 (xHugeGrad ! i) (xRetract ! i))
      diag = tabFromList @ManifoldDiagOut [lossVal, safeNormExpr x, safeNormExpr rGrad, dotT rGrad x]
   in concatTab xNext diag

-- | Diagnostics @[loss, x_norm, grad_norm, tangent_dot]@ at @x@.
evalManifoldDiagTensor :: MatrixTab SphereDim SphereDim (Expr Double) -> VectorTab SphereDim (Expr Double) -> VectorTab 4 (Expr Double)
evalManifoldDiagTensor aMat x =
  let (lossVal, eGrad) = valueAndGrad (rayleighQuotient aMat) x
      rGrad = forIx @SphereVec (riemannianGradSphere x eGrad !)
   in tabFromList [lossVal, safeNormExpr x, safeNormExpr rGrad, dotT rGrad x]

runManifoldWith :: CommonOpts -> ManifoldConfig -> IO ManifoldResult
runManifoldWith opts cfg = do
  _ <- either (ioError . userError) pure (validateManifoldConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      dimVal = fromIntegral (natVal (Proxy @SphereDim)) :: Int
      nSteps = mgSteps cfg
  aVec <- runTensorWith opts bCfg emptyDimEnv targetMatrix
  x0 <- runTensorWith opts bCfg emptyDimEnv initSpherePoint seed
  (finalXVec, stepDiags) <-
    runIterateWithCtx @SphereMat @SphereVec @ManifoldDiagOut
      opts
      bCfg
      emptyDimEnv
      nSteps
      (riemannianStepTensor (lit (mgStepSize cfg)))
      aVec
      x0
  dFinal <- runTensorWith opts bCfg emptyDimEnv evalManifoldDiagTensor aVec finalXVec
  let traceVec = stepDiags VS.++ dFinal
      isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin traceVec && VS.all isFin finalXVec)
    then ioError (userError ("Manifold gradient descent produced non-finite values for step-size=" ++ show (mgStepSize cfg)))
    else pure ()
  let mkRecord t =
        ManifoldStepRecord
          { mrIter = t,
            mrLoss = cleanZero (traceVec VS.! (4 * t)),
            mrXNorm = cleanZero (traceVec VS.! (4 * t + 1)),
            mrGradNorm = cleanZero (traceVec VS.! (4 * t + 2)),
            mrTangentDot = cleanZero (traceVec VS.! (4 * t + 3))
          }
      records = [mkRecord t | t <- [0 .. nSteps]]
      firstRec = mkRecord 0
      lastRec = mkRecord nSteps
  pure
    ManifoldResult
      { mrSeed = seed,
        mrConfig = cfg,
        mrDim = dimVal,
        mrTargetMinEigenvalue = 1.0,
        mrInitialLoss = mrLoss firstRec,
        mrFinalLoss = mrLoss lastRec,
        mrFinalXNorm = mrXNorm lastRec,
        mrFinalGradNorm = mrGradNorm lastRec,
        mrFinalTangentDot = mrTangentDot lastRec,
        mrFinalPoint = [cleanZero (finalXVec VS.! k) | k <- [0 .. dimVal - 1]],
        mrTrace = records
      }

runManifoldGradients :: CommonOpts -> ManifoldConfig -> IO ManifoldResult
runManifoldGradients opts cfg = do
  _ <- either (ioError . userError) pure (validateManifoldConfig cfg)
  res <- runManifoldWith opts cfg
  outDir <- ensureOutputDir opts
  let plotCfg =
        defaultPlotConfig
          { plotTitle = "Riemannian Gradient Descent on S^4 (Rayleigh Quotient)",
            plotXLabel = "Iteration",
            plotYLabel = "Objective / Gradient Norm",
            plotWidth = 720,
            plotHeight = 420
          }
  writeCSV
    (outDir </> "manifold_convergence.csv")
    ["iter", "loss", "x_norm", "grad_norm", "tangent_dot"]
    [[fromIntegral (mrIter r), mrLoss r, mrXNorm r, mrGradNorm r, mrTangentDot r] | r <- mrTrace res]
  writeLineSVGWith
    (outDir </> "manifold_convergence.svg")
    plotCfg
    [ ("f(x) = x^T A x", "#1f77b4", [(fromIntegral (mrIter r), mrLoss r) | r <- mrTrace res]),
      ("||grad_R f(x)||", "#ff7f0e", [(fromIntegral (mrIter r), mrGradNorm r) | r <- mrTrace res])
    ]
  putStrLn ("seed = " ++ show (mrSeed res))
  putStrLn ("dim = " ++ show (mrDim res))
  putStrLn ("steps = " ++ show (mgSteps cfg))
  putStrLn ("step_size = " ++ fmtVal (mgStepSize cfg))
  putStrLn ("target_min_eigenvalue = " ++ fmtVal (mrTargetMinEigenvalue res))
  putStrLn ("initial_loss = " ++ fmtVal (mrInitialLoss res))
  putStrLn ("final_loss = " ++ fmtVal (mrFinalLoss res))
  putStrLn ("x_norm = " ++ showFFloat (Just 12) (cleanZero (mrFinalXNorm res)) "")
  putStrLn ("grad_norm = " ++ fmtVal (mrFinalGradNorm res))
  putStrLn ("tangent_dot = " ++ fmtVal (mrFinalTangentDot res))
  putStrLn ("x* = [" ++ intercalate ", " (map (\v -> showFFloat (Just 6) (cleanZero v) "") (mrFinalPoint res)) ++ "]")
  pure res
  where
    fmtVal v
      | cleanZero v == 0.0 = "0.0"
      | abs v < 1.0e-4 || abs v >= 1.0e6 = showEFloat (Just 6) v ""
      | otherwise = showFFloat (Just 6) v ""

cleanZero :: Double -> Double
cleanZero v = if abs v < 1.0e-30 then 0.0 else v

run :: CommonOpts -> IO ()
run opts = runManifoldGradients opts defaultManifoldConfig >> pure ()
