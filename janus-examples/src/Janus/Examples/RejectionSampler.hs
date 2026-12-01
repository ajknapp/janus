{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Accept-reject sampling from @Binomial(n, p)@ in @Janus.Tensor@ (ported
-- from Dex @rejection-sampler.dx@).
--
-- Evaluates the exact Binomial PMF in log-space via 'lgammaT', draws @N@
-- independent samples via 'forIx' + bounded accept-reject 'whileST', and
-- tallies histogram counts in parallel using 'runAccum' (@AddOp@).
module Janus.Examples.RejectionSampler
  ( RejectionConfig (..),
    defaultRejectionConfig,
    binomialPMF,
    binomialPMFTab,
    binomialSamples,
    binomialHistogram,
    binomialSampleStats,
    rejectionSamplerHistAndPMF,
    binomialMetrics,
    runRejectionSampler,
    runWith,
    run,
  )
where

import Control.Monad (when)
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
import Janus.Examples.Common.PRNG (randIndex, randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (writeLineSVG, writeStringCSV)
import Janus.Examples.Common.Tensor (maxE, readTRefLive, shapeSize, tabFromList)
import Janus.Tensor
  ( AddOp,
    Expr,
    IxKind (..),
    Tab,
    accumWrite,
    bindDim,
    bnot,
    castT,
    emptyDimEnv,
    falseT,
    forIx,
    ixConst,
    ixFromOrd,
    ixFst,
    ixOrd,
    ixPair,
    ixSnd,
    letTab,
    lgammaT,
    lit,
    maxIx,
    newTRef,
    parForAccum,
    readTRef,
    runAccum,
    runTensorSTScalar,
    select,
    sumIx,
    trueT,
    whenST,
    whileST,
    writeTRef,
    (!),
    (.&&),
    (.<),
    (.<=),
    (.==),
    (.>),
    (.>=),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

-- | Configuration parameters for the Binomial accept-reject sampler.
data RejectionConfig = RejectionConfig
  { rcTrials :: !Int,
    rcProb :: !Double,
    rcSamples :: !Int
  }
  deriving (Eq, Show)

-- | Default configuration (@n = 20@, @p = 0.3@, @samples = 5000@).
defaultRejectionConfig :: RejectionConfig
defaultRejectionConfig = RejectionConfig {rcTrials = 20, rcProb = 0.3, rcSamples = 5000}

validateConfig :: RejectionConfig -> IO ()
validateConfig cfg = do
  when (rcTrials cfg < 0) $ ioError (userError ("rejection-sampler: trials must be non-negative, got " ++ show (rcTrials cfg)))
  when (isNaN (rcProb cfg) || rcProb cfg < 0.0 || rcProb cfg > 1.0) $ ioError (userError ("rejection-sampler: prob must be in [0, 1], got " ++ show (rcProb cfg)))
  when (rcSamples cfg < 1) $ ioError (userError ("rejection-sampler: samples must be >= 1, got " ++ show (rcSamples cfg)))

-- | Exact @Binomial(n, p)@ PMF via 'lgammaT' with eager-select boundary guards.
binomialPMF :: Expr Double -> Expr Double -> Expr Int64 -> Expr Double
binomialPMF nF p k =
  let kF = castT k :: Expr Double
      pSafe = select ((p .> 0.0) .&& (p .< 1.0)) p 0.5
      logChoose = lgammaT (nF + 1.0) - lgammaT (kF + 1.0) - lgammaT (nF - kF + 1.0)
      pmfInterior = exp (logChoose + kF * log pSafe + (nF - kF) * log (1.0 - pSafe))
   in select (p .<= 0.0) (select (k .== 0) 1.0 0.0) (select (p .>= 1.0) (select (kF .== nF) 1.0 0.0) pmfInterior)

-- | Tabulate the exact @Binomial(n, p)@ PMF over @'IxDyn "K"@ (@K = n + 1@).
binomialPMFTab :: Expr Double -> Expr Double -> Tab ('IxDyn "K") (Expr Double)
binomialPMFTab nF p = forIx (binomialPMF nF p . ixOrd)

-- | Draw @N@ independent samples from @Binomial(n, p)@ via parallel 'forIx'
-- and per-sample accept-reject 'whileST'.
binomialSamples :: Expr Word64 -> Expr Double -> Expr Double -> Tab ('IxDyn "N") (Expr Int64)
binomialSamples seed nF p =
  let pmfTab = letTab (binomialPMFTab nF p)
      maxPTab = letTab $ forIx @'IxUnit (\_ -> maxIx @('IxDyn "K") (pmfTab !))
      maxP = maxPTab ! ixConst 0
      nPlus1 = shapeSize @('IxDyn "K")
   in forIx @('IxDyn "N") $ \i ->
        let sampleKey = randSplitKey seed (castT (ixOrd i))
            kPropKey = randSplitKey sampleKey (lit 0)
            uAccKey = randSplitKey sampleKey (lit 1)
         in runTensorSTScalar $ do
              resR <- newTRef (0 :: Expr Int64)
              iterR <- newTRef (0 :: Expr Int64)
              acceptedR <- newTRef falseT
              let iter = readTRefLive iterR
                  accepted = readTRefLive acceptedR
              whileST (bnot accepted .&& (iter .< 10000)) $ do
                let ctr = castT iter :: Expr Word64
                    kCand = randIndex kPropKey ctr nPlus1
                    u = randUniform01 uAccKey ctr
                    pCand = pmfTab ! ixFromOrd @('IxDyn "K") kCand
                whenST ((u * maxP) .< pCand) $ do
                  writeTRef resR kCand
                  writeTRef acceptedR trueT
                writeTRef iterR (iter + 1)
              readTRef resR

-- | Parallel histogram accumulation over bins @0..n@ via 'runAccum' (@AddOp@).
binomialHistogram :: Tab ('IxDyn "N") (Expr Int64) -> Tab ('IxDyn "K") (Expr Double)
binomialHistogram samples =
  runAccum (Proxy @AddOp) $ \acc ->
    parForAccum @('IxDyn "N") $ \i ->
      accumWrite acc (ixFromOrd @('IxDyn "K") (samples ! i)) 1.0

-- | Sample @(mean, variance)@ from drawn integer samples via 'sumIx'.
binomialSampleStats :: Expr Double -> Tab ('IxDyn "N") (Expr Int64) -> Tab ('IxFin 2) (Expr Double)
binomialSampleStats nSamplesF samples =
  let sTab = letTab $ fmap castT samples :: Tab ('IxDyn "N") (Expr Double)
      mean = sumIx @('IxDyn "N") (sTab !) / nSamplesF
      sqSum = sumIx @('IxDyn "N") (\i -> let x = sTab ! i in x * x)
      denom = select (nSamplesF .> 1.0) (nSamplesF - 1.0) 1.0
      empVar = maxE 0.0 ((sqSum - nSamplesF * mean * mean) / denom)
   in tabFromList [mean, empVar]

-- | Combined @[K, 2]@ table of @(histogram_counts, theoretical_pmf)@.
rejectionSamplerHistAndPMF ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxDyn "K") ('IxFin 2)) (Expr Double)
rejectionSamplerHistAndPMF seed nF p =
  let counts = letTab $ binomialHistogram (letTab (binomialSamples seed nF p))
      pmf = letTab (binomialPMFTab nF p)
   in forIx $ \ix ->
        select (ixOrd (ixSnd ix) .== 0) (counts ! ixFst ix) (pmf ! ixFst ix)

-- | Summary metrics @[empMean, empVar, theoMean, theoVar, l1Distance, envelopeM]@.
binomialMetrics ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxDyn "K") ('IxFin 2)) (Expr Double) ->
  Tab ('IxFin 6) (Expr Double)
binomialMetrics nSamplesF nF p histAndPmf =
  let cnt k = histAndPmf ! ixPair k (ixConst 0)
      pmf k = histAndPmf ! ixPair k (ixConst 1)
      empMean = sumIx @('IxDyn "K") (\k -> castT (ixOrd k) * cnt k) / nSamplesF
      sqSum = sumIx @('IxDyn "K") (\k -> let kf = castT (ixOrd k) :: Expr Double in kf * kf * cnt k)
      denom = select (nSamplesF .> 1.0) (nSamplesF - 1.0) 1.0
      empVar = maxE 0.0 ((sqSum - nSamplesF * empMean * empMean) / denom)
      l1Dist = sumIx @('IxDyn "K") (\k -> abs (cnt k / nSamplesF - pmf k))
      envM = castT (shapeSize @('IxDyn "K")) * maxIx @('IxDyn "K") pmf
   in tabFromList [empMean, empVar, nF * p, nF * p * (1.0 - p), l1Dist, envM]

-- | Run the rejection sampler on the selected backend.
runRejectionSampler :: CommonOpts -> RejectionConfig -> IO (VS.Vector Double, VS.Vector Double)
runRejectionSampler opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (n, p, nSamples) = (rcTrials cfg, rcProb cfg, rcSamples cfg)
      dEnv = bindDim "N" nSamples . bindDim "K" (n + 1) $ emptyDimEnv
  histPmfVec <- runTensorWith opts bCfg dEnv rejectionSamplerHistAndPMF seed (fromIntegral n) p
  metricsVec <- runTensorWith opts bCfg dEnv binomialMetrics (fromIntegral nSamples) (fromIntegral n) p histPmfVec
  pure (histPmfVec, metricsVec)

-- | Run the Binomial rejection sampler and write CSV + SVG artifacts.
runWith :: CommonOpts -> RejectionConfig -> IO ()
runWith opts cfg = do
  (histPmfVec, metricsVec) <- runRejectionSampler opts cfg
  outDir <- ensureOutputDir opts
  let seed = fromMaybe 42 (optSeed opts)
      kCount = rcTrials cfg + 1
      nSamplesF = fromIntegral (rcSamples cfg) :: Double
      rows =
        [ (k, histPmfVec VS.! (2 * k), histPmfVec VS.! (2 * k) / nSamplesF, histPmfVec VS.! (2 * k + 1))
          | k <- [0 .. kCount - 1]
        ]
      title = printf "Binomial(n=%d, p=%.2f) Rejection Sampling (N=%d)" (rcTrials cfg) (rcProb cfg) (rcSamples cfg)
  writeStringCSV
    (outDir </> "binomial_histogram.csv")
    ["k", "empirical_pmf", "theoretical_pmf", "count"]
    [[show k, show empPmf, show theoPmf, show (round cnt :: Int)] | (k, cnt, empPmf, theoPmf) <- rows]
  writeLineSVG
    (outDir </> "binomial_pmf.svg")
    title
    [ ("Empirical", [(fromIntegral k, empPmf) | (k, _, empPmf, _) <- rows]),
      ("Theoretical", [(fromIntegral k, theoPmf) | (k, _, _, theoPmf) <- rows])
    ]
  putStrLn $ printf "empirical_mean: %.6f" (metricsVec VS.! 0)
  putStrLn $ printf "theoretical_mean: %.6f" (metricsVec VS.! 2)
  putStrLn $ printf "empirical_variance: %.6f" (metricsVec VS.! 1)
  putStrLn $ printf "theoretical_variance: %.6f" (metricsVec VS.! 3)
  putStrLn $ printf "l1_distance: %.6f" (metricsVec VS.! 4)
  putStrLn $ printf "envelope_m: %.6f" (metricsVec VS.! 5)
  putStrLn $ "trials: " ++ show (rcTrials cfg)
  putStrLn $ printf "prob: %.6f" (rcProb cfg)
  putStrLn $ "samples: " ++ show (rcSamples cfg)
  putStrLn $ "seed: " ++ show seed

-- | Entry point for the Rejection Sampler example using 'defaultRejectionConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultRejectionConfig
