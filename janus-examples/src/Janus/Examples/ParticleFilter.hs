{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Bootstrap Particle Filter (Sequential Monte Carlo) in 100% purely
-- functional @Janus.Tensor@ (ported from Dex @particle-filter.dx@).
--
-- Uses 'scanIx' for state-space trajectory generation, 'logSumExpIx' for
-- weight normalization, 'assocScanIx' + 'sumIx' inverse-CDF lookup for
-- parallel systematic resampling, and 'Common.Tensor.runIterateWithCtx' for
-- the multi-step filter loop (zero 'TensorST', zero raw pointer plumbing).
module Janus.Examples.ParticleFilter
  ( PFOpts (..),
    defaultPFOpts,
    PFResult (..),
    generateTrajectoryTensor,
    pfInitParticlesTensor,
    pfPredictAndLogWeightsTensor,
    pfNormalizeWeightsTensor,
    pfEstimateMeanTensor,
    pfWeightSumTensor,
    pfResampleTensor,
    pfFilterStepTensor,
    rmseTensor,
    runWithOpts,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (minE, runIterateWithCtx, shapeSize, tabFromList)
import Janus.Tensor
import Numeric (showFFloat)
import System.FilePath ((</>))

data PFOpts = PFOpts
  { pfParticles :: !Int,
    pfSteps :: !Int,
    pfProcessNoise :: !Double,
    pfObsNoise :: !Double
  }
  deriving (Eq, Show)

defaultPFOpts :: PFOpts
defaultPFOpts = PFOpts {pfParticles = 256, pfSteps = 60, pfProcessNoise = 0.25, pfObsNoise = 1.0}

data PFResult = PFResult
  { pfrTrue :: !(VS.Vector Double),
    pfrObs :: !(VS.Vector Double),
    pfrFiltered :: !(VS.Vector Double),
    pfrObsRMSE :: !Double,
    pfrFilteredRMSE :: !Double,
    pfrWeightSum :: !Double,
    pfrOpts :: !PFOpts
  }
  deriving (Eq, Show)

-- | Purely functional state-space trajectory @[x_true, y_obs]@ via 'scanIx'.
generateTrajectoryTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxDyn "T") ('IxFin 2)) (Expr Double)
generateTrajectoryTensor seed procNoise obsNoise =
  let innovations = forIx @('IxDyn "T") $ \t ->
        let kStep = randSplitKey seed (castT (ixOrd t))
         in 0.3 * sin (0.2 * castT (ixOrd t)) + procNoise * randNormal01 kStep (lit 0)
      xTrue = letTab $ scanIx 0.0 innovations (\xPrev u -> 0.95 * xPrev + u)
      yObs = forIx @('IxDyn "T") $ \t ->
        let kStep = randSplitKey seed (castT (ixOrd t))
         in (xTrue ! t) + obsNoise * randNormal01 kStep (lit 1)
   in forIx $ \p -> select (ixOrd (ixSnd p) .== 0) (xTrue ! ixFst p) (yObs ! ixFst p)

-- | Sample initial particle ensemble \(x_{-1}^{(i)} \sim \mathcal{N}(0, \sigma_0^2)\).
pfInitParticlesTensor :: Expr Word64 -> Expr Double -> Tab ('IxDyn "Np") (Expr Double)
pfInitParticlesTensor seed priorSigma =
  let kInit = randSplitKey seed (lit 0x10)
   in forIx (\i -> priorSigma * randNormal01 kInit (castT (ixOrd i)))

-- | Propagate particles and score Gaussian observation log-likelihoods.
pfPredictAndLogWeightsTensor ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab ('IxDyn "Np") (Expr Double) ->
  Tab ('IxProd ('IxDyn "Np") ('IxFin 2)) (Expr Double)
pfPredictAndLogWeightsTensor seed stepIdx procNoise obsNoise yObs particles =
  let kStep = randSplitKey (randSplitKey seed (lit 0x20)) (castT stepIdx)
      drift = 0.3 * sin (0.2 * castT stepIdx)
      invObs = 1.0 / obsNoise
   in forIx $ \p ->
        let i = ixFst p
            xPred = 0.95 * (particles ! i) + drift + procNoise * randNormal01 kStep (castT (ixOrd i))
            d = (yObs - xPred) * invObs
         in select (ixOrd (ixSnd p) .== 0) xPred ((-0.5) * d * d)

-- | Numerically stable softmax normalization via 'maxIx' and 'logSumExpIx'.
pfNormalizeWeightsTensor :: Tab ('IxDyn "Np") (Expr Double) -> Tab ('IxDyn "Np") (Expr Double)
pfNormalizeWeightsTensor logW =
  let mx = maxIx @('IxDyn "Np") (logW !)
      shifted = letTab $ fmap (subtract mx) logW
      lse = logSumExpIx @('IxDyn "Np") (shifted !)
   in fmap (\s -> exp (s - lse)) shifted

pfEstimateMeanTensor :: Tab ('IxDyn "Np") (Expr Double) -> Tab ('IxDyn "Np") (Expr Double) -> Expr Double
pfEstimateMeanTensor = dotT

pfWeightSumTensor :: Tab ('IxDyn "Np") (Expr Double) -> Expr Double
pfWeightSumTensor weights = sumIx @('IxDyn "Np") (weights !)

-- | Purely functional parallel systematic resampling via 'assocScanIx' ('AddOp')
-- prefix-sum CDF and 'sumIx' inverse-CDF rank counting.
pfResampleTensor ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Double ->
  Tab ('IxDyn "Np") (Expr Double) ->
  Tab ('IxDyn "Np") (Expr Double) ->
  Tab ('IxDyn "Np") (Expr Double)
pfResampleTensor seed stepIdx nParticlesI invNpD weights xPred =
  let kResamp = randSplitKey (randSplitKey seed (lit 0x30)) (castT stepIdx)
      cdf = letTab (assocScanIx (Proxy @AddOp) weights)
      u0 = randUniform01 kResamp (lit 0) * invNpD
   in forIx @('IxDyn "Np") $ \i ->
        let u = u0 + castT (ixOrd i) * invNpD
            idx = minE (nParticlesI - 1) (sumIx @('IxDyn "Np") (\j -> select ((cdf ! j) .< u) (1 :: Expr Int64) 0))
         in xPred ! ixFromOrd @('IxDyn "Np") idx

-- | Single bootstrap filter step returning @concatTab resampled [est, wSum]@.
pfFilterStepTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab ('IxDyn "T") (Expr Double) ->
  Tab ('IxDyn "Np") (Expr Double) ->
  Tab ('IxSum ('IxDyn "Np") ('IxFin 2)) (Expr Double)
pfFilterStepTensor seed procNoise obsNoise t yObsTab particles =
  let nP = shapeSize @('IxDyn "Np")
      invNp = 1.0 / castT nP
      yObs = yObsTab ! ixFromOrd @('IxDyn "T") t
      kStep = randSplitKey (randSplitKey seed (lit 0x20)) (castT t)
      drift = 0.3 * sin (0.2 * castT t)
      xPred = letTab $ forIx @('IxDyn "Np") (\i -> 0.95 * (particles ! i) + drift + procNoise * randNormal01 kStep (castT (ixOrd i)))
      logW = letTab $ forIx @('IxDyn "Np") (\i -> let d = (yObs - (xPred ! i)) / obsNoise in (-0.5) * d * d)
      wNorm = letTab (pfNormalizeWeightsTensor logW)
      est = pfEstimateMeanTensor wNorm xPred
      wSum = pfWeightSumTensor wNorm
      resampled = pfResampleTensor seed t nP invNp wNorm xPred
   in concatTab resampled (tabFromList [est, wSum])

rmseTensor :: Expr Double -> Tab ('IxDyn "T") (Expr Double) -> Tab ('IxDyn "T") (Expr Double) -> Expr Double
rmseTensor invT a b = sqrt (quadranceT (a ^-^ b) * invT)

validatePFOpts :: PFOpts -> IO ()
validatePFOpts pOpts
  | pfParticles pOpts < 1 = ioError (userError "--particles must be >= 1")
  | pfSteps pOpts < 1 = ioError (userError "--steps must be >= 1")
  | pfProcessNoise pOpts < 0.0 || isNaN (pfProcessNoise pOpts) || isInfinite (pfProcessNoise pOpts) =
      ioError (userError "--process-noise must be finite and >= 0")
  | pfObsNoise pOpts <= 0.0 || isNaN (pfObsNoise pOpts) || isInfinite (pfObsNoise pOpts) =
      ioError (userError "--obs-noise must be finite and > 0")
  | otherwise = pure ()

runWithOpts :: CommonOpts -> PFOpts -> IO PFResult
runWithOpts opts pOpts = do
  validatePFOpts pOpts
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (nParticles, nSteps, procNoise, obsNoise) =
        (pfParticles pOpts, pfSteps pOpts, pfProcessNoise pOpts, pfObsNoise pOpts)
      dEnvT = bindDim "T" nSteps emptyDimEnv
      dEnvBoth = bindDim "Np" nParticles dEnvT
  trajMat <- runTensorWith opts bCfg dEnvT generateTrajectoryTensor seed procNoise obsNoise
  let xTrue = VS.generate nSteps (\t -> trajMat VS.! (2 * t))
      yObs = VS.generate nSteps (\t -> trajMat VS.! (2 * t + 1))
  p0 <- runTensorWith opts bCfg dEnvBoth pfInitParticlesTensor seed 0.5
  (_, diags) <-
    runIterateWithCtx @('IxDyn "T") @('IxDyn "Np") @('IxFin 2)
      opts
      bCfg
      dEnvBoth
      nSteps
      (pfFilterStepTensor (lit seed) (lit procNoise) (lit obsNoise))
      yObs
      p0
  let xFiltered = VS.generate nSteps (\t -> diags VS.! (2 * t))
      wSum = diags VS.! (2 * (nSteps - 1) + 1)
      invT = 1.0 / fromIntegral nSteps
  obsRMSE <- runTensorWith opts bCfg dEnvT rmseTensor invT xTrue yObs
  filteredRMSE <- runTensorWith opts bCfg dEnvT rmseTensor invT xTrue xFiltered
  writeCSV
    (outDir </> "trajectory.csv")
    ["step", "x_true", "y_obs", "x_filtered"]
    [[fromIntegral t, xTrue VS.! t, yObs VS.! t, xFiltered VS.! t] | t <- [0 .. nSteps - 1]]
  let mkPts v = [(fromIntegral t, v VS.! t) | t <- [0 .. nSteps - 1]]
      svgCfg = defaultPlotConfig {plotTitle = "Bootstrap Particle Filter Trajectory", plotXLabel = "step", plotYLabel = "state"}
  writeLineSVGWith (outDir </> "trajectory.svg") svgCfg [("true", "#1f77b4", mkPts xTrue), ("observed", "#ff7f0e", mkPts yObs), ("filtered", "#2ca02c", mkPts xFiltered)]
  let fmtF d x = showFFloat (Just d) x ""
  putStrLn $ "filtered_rmse = " ++ fmtF 6 filteredRMSE
  putStrLn $ "obs_rmse = " ++ fmtF 6 obsRMSE
  putStrLn $ "weight_sum = " ++ fmtF 6 wSum
  putStrLn $ "rmse_ratio = " ++ fmtF 6 (filteredRMSE / max 1.0e-12 obsRMSE)
  putStrLn $ "particles = " ++ show nParticles ++ ", steps = " ++ show nSteps
  putStrLn $ "seed = " ++ show seed
  putStrLn "wrote trajectory.csv"
  putStrLn "wrote trajectory.svg"
  pure (PFResult xTrue yObs xFiltered obsRMSE filteredRMSE wSum pOpts)

run :: CommonOpts -> IO ()
run opts = runWithOpts opts defaultPFOpts >> pure ()
