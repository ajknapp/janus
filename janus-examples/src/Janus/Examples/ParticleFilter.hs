{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Bootstrap Particle Filter (Sequential Monte Carlo) in 100% purely
-- functional @Janus.Tensor@ (ported from Dex @particle-filter.dx@).
--
-- Uses parallel 'assocScan' (over an HKD 'Affine1D' monoid) for AR(1)
-- state-space trajectory generation, 'logSumExpIx' for weight normalization,
-- 'assocScan' ('Sum') + parallel @O(log Np)@ binary-search inverse-CDF lookup
-- for systematic resampling, and 'Common.Tensor.runIterateWithCtx' for the
-- multi-step filter loop.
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

import Data.Functor.Identity (Identity)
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
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Tensor
import Numeric (showFFloat)
import System.FilePath ((</>))

-- | Non-commutative 1D affine monoid @x -> a*x + b@ for parallel AR(1) scan.
data Affine1D f = Affine1D
  { aff1A :: !(f Double),
    aff1B :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Affine1D Identity)

deriving stock instance Show (Affine1D Identity)

instance JanusStruct Affine1D

instance Semigroup (Affine1D Expr) where
  l <> r = Affine1D (aff1A r * aff1A l) (aff1A r * aff1B l + aff1B r)

instance Monoid (Affine1D Expr) where
  mempty = Affine1D 1.0 0.0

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

-- | Purely functional state-space trajectory @[x_true, y_obs]@ via parallel
-- 'assocScan' over the 'Affine1D' AR(1) monoid.
generateTrajectoryTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Tab (IxProd (IxDyn "T") (IxFin 2)) (Expr Double)
generateTrajectoryTensor seed procNoise obsNoise =
  let steps = forIx @(IxDyn "T") $ \t ->
        let kStep = randSplitKey seed (castT (ixOrd t))
            u = 0.3 * sin (0.2 * castT (ixOrd t)) + procNoise * randNormal01 kStep (lit 0)
         in Affine1D 0.95 u
      xTrue = fmap aff1B (assocScan steps)
      yObs = forIx @(IxDyn "T") $ \t ->
        let kStep = randSplitKey seed (castT (ixOrd t))
         in (xTrue ! t) + obsNoise * randNormal01 kStep (lit 1)
   in forIx $ \(IxPair i (IxOrd c)) -> select (c .== 0) (xTrue ! i) (yObs ! i)

-- | Sample initial particle ensemble \(x_{-1}^{(i)} \sim \mathcal{N}(0, \sigma_0^2)\).
pfInitParticlesTensor :: Expr Word64 -> Expr Double -> Tab (IxDyn "Np") (Expr Double)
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
  Tab (IxDyn "Np") (Expr Double) ->
  Tab (IxProd (IxDyn "Np") (IxFin 2)) (Expr Double)
pfPredictAndLogWeightsTensor seed stepIdx procNoise obsNoise yObs particles =
  let kStep = randSplitKey (randSplitKey seed (lit 0x20)) (castT stepIdx)
      drift = 0.3 * sin (0.2 * castT stepIdx)
      invObs = 1.0 / obsNoise
      xPred = forIx @(IxDyn "Np") $ \i@(IxOrd iOrd) ->
        0.95 * (particles ! i) + drift + procNoise * randNormal01 kStep (castT iOrd)
   in forIx $ \(IxPair i (IxOrd c)) ->
        let xp = xPred ! i
            d = (yObs - xp) * invObs
         in select (c .== 0) xp ((-0.5) * d * d)

-- | Numerically stable softmax normalization via single-pass hoisted 'LogSR'
-- reduction (computed once per step instead of per particle).
pfNormalizeWeightsTensor :: Tab (IxDyn "Np") (Expr Double) -> Tab (IxDyn "Np") (Expr Double)
pfNormalizeWeightsTensor logW =
  let lseTab = letTab (contractWith @LogSR $ sumOver $ \i -> ind logW i)
      lse = lseTab ! IxUnit
   in forIx @(IxDyn "Np") (\i -> exp ((logW ! i) - lse))

pfEstimateMeanTensor :: Tab (IxDyn "Np") (Expr Double) -> Tab (IxDyn "Np") (Expr Double) -> Expr Double
pfEstimateMeanTensor = dot

pfWeightSumTensor :: Tab (IxDyn "Np") (Expr Double) -> Expr Double
pfWeightSumTensor weights = sumIx @(IxDyn "Np") (weights !)

-- | Purely functional parallel systematic resampling via 'assocScan' ('Sum')
-- prefix-sum CDF and parallel @O(log Np)@ lower-bound binary search inside
-- 'forIx' (reduces total work from @O(Np^2)@ to @O(Np log Np)@).
pfResampleTensor ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Double ->
  Tab (IxDyn "Np") (Expr Double) ->
  Tab (IxDyn "Np") (Expr Double) ->
  Tab (IxDyn "Np") (Expr Double)
pfResampleTensor seed stepIdx nParticlesI invNpD weights xPred =
  let kResamp = randSplitKey (randSplitKey seed (lit 0x30)) (castT stepIdx)
      cdf = fmap getSum (assocScan (fmap Sum weights))
      u0 = randUniform01 kResamp (lit 0) * invNpD
   in forIx @(IxDyn "Np") $ \i ->
        let u = u0 + castT (ixOrd i) * invNpD
            idx =
              whileScalar @Int64
                (0 :: Expr Int64, select (nParticlesI .> 0) (nParticlesI - 1) 0)
                (\(lo, hi) -> lo .< hi)
                ( \(lo, hi) ->
                    let mid = (lo + hi) `quotT` 2
                        goRight = (cdf ! IxOrd mid) .< u
                     in (select goRight (mid + 1) lo, select goRight hi mid)
                )
                fst
         in xPred ! IxOrd idx

-- | Single bootstrap filter step returning @concatTab resampled [est, wSum]@.
pfFilterStepTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab (IxDyn "T") (Expr Double) ->
  Tab (IxDyn "Np") (Expr Double) ->
  Tab (IxSum (IxDyn "Np") (IxFin 2)) (Expr Double)
pfFilterStepTensor seed procNoise obsNoise t yObsTab particles =
  let nP = shapeSize @(IxDyn "Np")
      invNp = 1.0 / castT nP
      yObs = yObsTab ! IxOrd t
      kStep = randSplitKey (randSplitKey seed (lit 0x20)) (castT t)
      drift = 0.3 * sin (0.2 * castT t)
      xPred = letTab $ forIx @(IxDyn "Np") (\i -> 0.95 * (particles ! i) + drift + procNoise * randNormal01 kStep (castT (ixOrd i)))
      logW = letTab $ forIx @(IxDyn "Np") (\i -> let d = (yObs - (xPred ! i)) / obsNoise in (-0.5) * d * d)
      wNorm = letTab $ pfNormalizeWeightsTensor logW
      est = pfEstimateMeanTensor wNorm xPred
      wSum = pfWeightSumTensor wNorm
      resampled = pfResampleTensor seed t nP invNp wNorm xPred
   in concatTab resampled (tabFromList [est, wSum])

rmseTensor :: Expr Double -> Tab (IxDyn "T") (Expr Double) -> Tab (IxDyn "T") (Expr Double) -> Expr Double
rmseTensor invT a b = sqrt (quadrance (liftA2 (-) a b) * invT)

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
      invT = 1.0 / fromIntegral nSteps
  xTrue :&: yObs :&: diags :&: obsRMSEVec :&: filteredRMSEVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnvBoth
      ( \s pN oN ->
          let trajMat = generateTrajectoryTensor s pN oN
              xt = forIx @(IxDyn "T") (\t -> trajMat ! IxPair t (IxConst 0))
              yo = forIx @(IxDyn "T") (\t -> trajMat ! IxPair t (IxConst 1))
              p0 = pfInitParticlesTensor s 0.5
              (_, ds) =
                iterateStepsWithCtx @(IxDyn "T")
                  (pfFilterStepTensor s pN oN)
                  yo
                  p0
              xf = forIx @(IxDyn "T") (\t -> ds ! IxPair t (IxConst 0))
              oR = forIx @IxUnit (\_ -> rmseTensor (lit invT) xt yo)
              fR = forIx @IxUnit (\_ -> rmseTensor (lit invT) xt xf)
           in xt :&: yo :&: ds :&: oR :&: fR
      )
      seed
      procNoise
      obsNoise
  let xFiltered = VS.generate nSteps (\t -> diags VS.! (2 * t))
      wSum = diags VS.! (2 * (nSteps - 1) + 1)
      obsRMSE = obsRMSEVec VS.! 0
      filteredRMSE = filteredRMSEVec VS.! 0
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
