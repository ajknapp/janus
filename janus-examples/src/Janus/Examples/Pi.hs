{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Monte Carlo estimation of Pi in @Janus.Tensor@ (ported from Dex @pi.dx@).
--
-- Evaluates two independent Monte Carlo estimators over @N@ samples (default
-- @1,000,000@) purely functionally via 'forIx' and 'sumIx':
--
-- 1. __Area (dartboard)__: @4 * [x^2 + y^2 < 1]@ for @x, y ~ Uniform(0, 1)@.
-- 2. __Average value (integration)__: @4 * sqrt(1 - x^2)@ for @x ~ Uniform(0, 1)@.
module Janus.Examples.Pi
  ( PiConfig (..),
    defaultPiConfig,
    PiEstimate (..),
    mcMeanAndStd,
    piAreaStats,
    piAvgValStats,
    estimatePi,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (writeStringCSV)
import Janus.Examples.Common.Tensor (maxE, tabFromList)
import Janus.Tensor
  ( Expr,
    IxExpr,
    IxKind (..),
    IxSet,
    Tab,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixOrd,
    lit,
    select,
    sumIx,
    (!),
    (.<),
    (.>),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

-- | Configuration for the Monte Carlo Pi estimators.
newtype PiConfig = PiConfig
  { pcSamples :: Int
  }
  deriving (Eq, Show)

-- | Default Dex-matching configuration (@1,000,000@ samples).
defaultPiConfig :: PiConfig
defaultPiConfig = PiConfig {pcSamples = 1000000}

-- | Sample mean and sample standard deviation returned by an estimator.
data PiEstimate = PiEstimate
  { peMean :: !Double,
    peStd :: !Double
  }
  deriving (Eq, Show)

validateConfig :: PiConfig -> IO ()
validateConfig cfg =
  when (pcSamples cfg <= 0) $
    ioError (userError ("pi: sample count must be positive, got " ++ show (pcSamples cfg)))

-- | Purely functional sample @(mean, std)@ over an index set @nIx@ via 'sumIx'.
--
-- Because 'forIx' beta-fuses directly into 'sumIx', no intermediate @N@-element
-- buffer is allocated. Guards @n <= 1@ so @std = 0@ when @n == 1@.
mcMeanAndStd ::
  forall nIx.
  (IxSet nIx) =>
  (IxExpr nIx -> Expr Double) ->
  Expr Double ->
  Tab ('IxFin 2) (Expr Double)
mcMeanAndStd sampleAt nF =
  let xs = forIx @nIx sampleAt
      totalSum = sumIx @nIx (xs !)
      totalSqSum = sumIx @nIx (\i -> let x = xs ! i in x * x)
      mean = totalSum / nF
      denom = select (nF .> 1.0) (nF - 1.0) 1.0
      var = maxE 0.0 ((totalSqSum - nF * mean * mean) / denom)
      std = select (nF .> 1.0) (sqrt var) 0.0
   in tabFromList [mean, std]

-- | Monte Carlo dartboard (area) estimator: @4.0 * [x^2 + y^2 < 1.0]@.
piAreaStats :: Expr Word64 -> Expr Double -> Tab ('IxFin 2) (Expr Double)
piAreaStats seed nF =
  let kArea = randSplitKey seed (lit 1)
      kX = randSplitKey kArea (lit 0)
      kY = randSplitKey kArea (lit 1)
   in mcMeanAndStd @('IxDyn "N")
        ( \i ->
            let ctr = castT (ixOrd i) :: Expr Word64
                x = randUniform01 kX ctr
                y = randUniform01 kY ctr
             in select ((x * x + y * y) .< 1.0) 4.0 0.0
        )
        nF

-- | Monte Carlo average-value (integration) estimator: @4.0 * sqrt(1.0 - x^2)@.
piAvgValStats :: Expr Word64 -> Expr Double -> Tab ('IxFin 2) (Expr Double)
piAvgValStats seed nF =
  let kAvg = randSplitKey seed (lit 2)
   in mcMeanAndStd @('IxDyn "N")
        ( \i ->
            let x = randUniform01 kAvg (castT (ixOrd i))
             in 4.0 * sqrt (1.0 - x * x)
        )
        nF

-- | Run both Pi estimators on the backend selected by 'CommonOpts'.
estimatePi :: CommonOpts -> PiConfig -> IO (PiEstimate, PiEstimate)
estimatePi opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 0 (optSeed opts)
      n = pcSamples cfg
      nF = fromIntegral n
      dEnv = bindDim "N" n emptyDimEnv
  areaVec <- runTensorWith opts bCfg dEnv piAreaStats seed nF
  avgVec <- runTensorWith opts bCfg dEnv piAvgValStats seed nF
  let toEstimate v = PiEstimate {peMean = v VS.! 0, peStd = v VS.! 1}
  pure (toEstimate areaVec, toEstimate avgVec)

-- | Run the Pi example and write @pi_estimates.csv@.
runWith :: CommonOpts -> PiConfig -> IO ()
runWith opts cfg = do
  (areaEst, avgEst) <- estimatePi opts cfg
  outDir <- ensureOutputDir opts
  let seed = fromMaybe 0 (optSeed opts)
      fmt = printf "%.8f"
  writeStringCSV
    (outDir </> "pi_estimates.csv")
    ["estimator", "samples", "seed", "mean", "std"]
    [ ["Area", show (pcSamples cfg), show seed, fmt (peMean areaEst), fmt (peStd areaEst)],
      ["AvgVal", show (pcSamples cfg), show seed, fmt (peMean avgEst), fmt (peStd avgEst)]
    ]
  putStrLn $ printf "Area (mean, std): (%.8f, %.8f)" (peMean areaEst) (peStd areaEst)
  putStrLn $ printf "AvgVal (mean, std): (%.8f, %.8f)" (peMean avgEst) (peStd avgEst)
  putStrLn $ "samples: " ++ show (pcSamples cfg) ++ ", seed: " ++ show seed

-- | Entry point for the Pi example using 'defaultPiConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultPiConfig
