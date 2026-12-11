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
    piBothStats,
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
import Janus.Examples.Common.Plot (writeStringCSV)
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxConst),
    IxSet,
    VectorTab,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixOrd,
    lit,
    randSplitKey,
    randUniform01,
    select,
    sumIx,
    tabFromList,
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
  VectorTab 2 (Expr Double)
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
-- Since @x in {0, 4} => x^2 = 4 * x@, skips the redundant second @N@-element
-- squared-sum reduction while staying bit-exact.
piAreaStats :: Expr Word64 -> Expr Double -> VectorTab 2 (Expr Double)
piAreaStats seed nF =
  let kArea = randSplitKey seed (lit 1)
      kX = randSplitKey kArea (lit 0)
      kY = randSplitKey kArea (lit 1)
      xs =
        forIx @(IxDyn "N") $ \i ->
          let ctr = castT (ixOrd i) :: Expr Word64
              x = randUniform01 kX ctr
              y = randUniform01 kY ctr
           in select ((x * x + y * y) .< 1.0) 4.0 0.0
      totalSum = sumIx @(IxDyn "N") (xs !)
      totalSqSum = 4.0 * totalSum
      mean = totalSum / nF
      denom = select (nF .> 1.0) (nF - 1.0) 1.0
      var = maxE 0.0 ((totalSqSum - nF * mean * mean) / denom)
      std = select (nF .> 1.0) (sqrt var) 0.0
   in tabFromList [mean, std]

-- | Monte Carlo average-value (integration) estimator: @4.0 * sqrt(1.0 - x^2)@.
piAvgValStats :: Expr Word64 -> Expr Double -> VectorTab 2 (Expr Double)
piAvgValStats seed nF =
  let kAvg = randSplitKey seed (lit 2)
   in mcMeanAndStd @(IxDyn "N")
        ( \i ->
            let x = randUniform01 kAvg (castT (ixOrd i))
             in 4.0 * sqrt (1.0 - x * x)
        )
        nF

-- | Fused single-launch kernel evaluating both Area and AvgVal Monte Carlo
-- estimators into @[areaMean, areaStd, avgMean, avgStd]@.
piBothStats :: Expr Word64 -> Expr Double -> VectorTab 4 (Expr Double)
piBothStats seed nF =
  let area = piAreaStats seed nF
      avg = piAvgValStats seed nF
   in tabFromList [area ! IxConst 0, area ! IxConst 1, avg ! IxConst 0, avg ! IxConst 1]

-- | Run both Pi estimators in a single kernel launch on the backend selected by 'CommonOpts'.
estimatePi :: CommonOpts -> PiConfig -> IO (PiEstimate, PiEstimate)
estimatePi opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 0 (optSeed opts)
      n = pcSamples cfg
      nF = fromIntegral n
      dEnv = bindDim "N" n emptyDimEnv
  both <- runTensorWith opts bCfg dEnv piBothStats seed nF
  pure
    ( PiEstimate {peMean = both VS.! 0, peStd = both VS.! 1},
      PiEstimate {peMean = both VS.! 2, peStd = both VS.! 3}
    )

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
