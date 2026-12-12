{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Accept-reject sampling from @Binomial(n, p)@ in purely functional
-- @Janus.Tensor@ (ported from Dex @rejection-sampler.dx@).
--
-- Evaluates the exact Binomial PMF in log-space via 'lgammaT', draws @N@
-- independent samples via 'forIx' + bounded accept-reject 'whileScalar', and
-- tallies histogram counts in parallel using 'scatterAdd'.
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
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (writeLineSVG, writeStringCSV)
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( Dim (..),
    Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    ScalarTab,
    Tab,
    TensorTab,
    TropicalMaxSR,
    VectorTab,
    bindDim,
    bnot,
    castT,
    contractWith,
    emptyDimEnv,
    falseT,
    forIx,
    ifT,
    ind,
    ixOrd,
    lgammaT,
    lit,
    maxIx,
    randIndex,
    randSplitKey,
    randUniform01,
    scatterAdd,
    select,
    shapeSize,
    sumIx,
    sumOver,
    tabFromList,
    trueT,
    whileScalar,
    (!),
    (.&&),
    (.<),
    (.<=),
    (.==),
    (.>),
    (.>=),
    (:&:) (..),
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

-- | Exact @Binomial(n, p)@ PMF via 'lgammaT' and short-circuiting 'ifT'.
binomialPMF :: Expr Double -> Expr Double -> Expr Int64 -> Expr Double
binomialPMF nF p k =
  ifT (p .<= 0.0) (select (k .== 0) 1.0 0.0) $
    ifT (p .>= 1.0) (select (castT k .== nF) 1.0 0.0) $
      let kF = castT k :: Expr Double
          logChoose = lgammaT (nF + 1.0) - lgammaT (kF + 1.0) - lgammaT (nF - kF + 1.0)
       in exp (logChoose + kF * log p + (nF - kF) * log (1.0 - p))

-- | Tabulate the exact @Binomial(n, p)@ PMF over @'IxDyn "K"@ (@K = n + 1@).
binomialPMFTab :: Expr Double -> Expr Double -> Tab (IxDyn "K") (Expr Double)
binomialPMFTab nF p = forIx (binomialPMF nF p . ixOrd)

-- | Draw @N@ independent samples from @Binomial(n, p)@ via parallel 'forIx'
-- and pure functional 'whileScalar'.
binomialSamples :: Expr Word64 -> Expr Double -> Expr Double -> Tab (IxDyn "N") (Expr Int64)
binomialSamples seed nF p =
  let pmfTab = binomialPMFTab nF p
      maxPTab = contractWith @TropicalMaxSR (sumOver $ \k -> ind pmfTab k) :: ScalarTab (Expr Double)
      maxP = maxPTab ! IxUnit
      nPlus1 = shapeSize @(IxDyn "K")
   in forIx @(IxDyn "N") $ \i ->
        let sampleKey = randSplitKey seed (castT (ixOrd i))
            kPropKey = randSplitKey sampleKey (lit 0)
            uAccKey = randSplitKey sampleKey (lit 1)
            step (res, iter, accepted) =
              let ctr = castT iter :: Expr Word64
                  kCand = randIndex kPropKey ctr nPlus1
                  u = randUniform01 uAccKey ctr
                  hit = (u * maxP) .< (pmfTab ! IxOrd kCand)
               in (select hit kCand res, iter + 1, select hit trueT accepted)
         in whileScalar @Int64
              (0 :: Expr Int64, 0 :: Expr Int64, falseT)
              (\(_, iter, accepted) -> bnot accepted .&& iter .< 10000)
              step
              (\(res, _, _) -> res)

-- | Parallel histogram accumulation over bins @0..n@ via 'scatterAdd'.
binomialHistogram :: Tab (IxDyn "N") (Expr Int64) -> Tab (IxDyn "K") (Expr Double)
binomialHistogram samples =
  scatterAdd @(IxDyn "K") @(IxDyn "N") (IxOrd . (samples !)) (const 1.0)

-- | Sample @(mean, variance)@ from drawn integer samples via 'sumIx'.
binomialSampleStats :: Expr Double -> Tab (IxDyn "N") (Expr Int64) -> VectorTab 2 (Expr Double)
binomialSampleStats nSamplesF samples =
  let sTab = forIx @(IxDyn "N") (castT . (samples !)) :: Tab (IxDyn "N") (Expr Double)
      mean = sumIx @(IxDyn "N") (sTab !) / nSamplesF
      sqSum = sumIx @(IxDyn "N") (\i -> let x = sTab ! i in x * x)
      denom = select (nSamplesF .> 1.0) (nSamplesF - 1.0) 1.0
      empVar = maxE 0.0 ((sqSum - nSamplesF * mean * mean) / denom)
   in tabFromList [mean, empVar]

-- | Combined @[K, 2]@ table of @(histogram_counts, theoretical_pmf)@,
-- fusing accept-reject sampling directly into 'scatterAdd' without
-- materializing an intermediate @N@-element sample buffer.
rejectionSamplerHistAndPMF ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  TensorTab '[Dyn "K", Sta 2] (Expr Double)
rejectionSamplerHistAndPMF seed nF p =
  let pmf = binomialPMFTab nF p
      maxPTab = contractWith @TropicalMaxSR (sumOver $ \k -> ind pmf k) :: ScalarTab (Expr Double)
      maxP = maxPTab ! IxUnit
      nPlus1 = shapeSize @(IxDyn "K")
      drawSample i =
        let sampleKey = randSplitKey seed (castT (ixOrd i))
            kPropKey = randSplitKey sampleKey (lit 0)
            uAccKey = randSplitKey sampleKey (lit 1)
            step (res, iter, accepted) =
              let ctr = castT iter :: Expr Word64
                  kCand = randIndex kPropKey ctr nPlus1
                  u = randUniform01 uAccKey ctr
                  hit = (u * maxP) .< (pmf ! IxOrd kCand)
               in (select hit kCand res, iter + 1, select hit trueT accepted)
         in whileScalar @Int64
              (0 :: Expr Int64, 0 :: Expr Int64, falseT)
              (\(_, iter, accepted) -> bnot accepted .&& iter .< 10000)
              step
              (\(res, _, _) -> res)
      counts = scatterAdd @(IxDyn "K") @(IxDyn "N") (IxOrd . drawSample) (const 1.0)
   in forIx $ \(IxPair k (IxOrd c)) ->
        select (c .== 0) (counts ! k) (pmf ! k)

-- | Summary metrics @[empMean, empVar, theoMean, theoVar, l1Distance, envelopeM]@.
binomialMetrics ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  TensorTab '[Dyn "K", Sta 2] (Expr Double) ->
  VectorTab 6 (Expr Double)
binomialMetrics nSamplesF nF p histAndPmf =
  let cnt k = histAndPmf ! IxPair k (IxConst 0)
      pmf k = histAndPmf ! IxPair k (IxConst 1)
      empMean = sumIx @(IxDyn "K") (\k -> castT (ixOrd k) * cnt k) / nSamplesF
      sqSum = sumIx @(IxDyn "K") (\k -> let kf = castT (ixOrd k) :: Expr Double in kf * kf * cnt k)
      denom = select (nSamplesF .> 1.0) (nSamplesF - 1.0) 1.0
      empVar = maxE 0.0 ((sqSum - nSamplesF * empMean * empMean) / denom)
      l1Dist = sumIx @(IxDyn "K") (\k -> abs (cnt k / nSamplesF - pmf k))
      envM = castT (shapeSize @(IxDyn "K")) * maxIx @(IxDyn "K") pmf
   in tabFromList [empMean, empVar, nF * p, nF * p * (1.0 - p), l1Dist, envM]

-- | Run the rejection sampler on the selected backend.
runRejectionSampler :: CommonOpts -> RejectionConfig -> IO (VS.Vector Double, VS.Vector Double)
runRejectionSampler opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (n, p, nSamples) = (rcTrials cfg, rcProb cfg, rcSamples cfg)
      dEnv = bindDim "N" nSamples . bindDim "K" (n + 1) $ emptyDimEnv
  histPmfVec :&: metricsVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s nSamplesF nF pVal ->
          let hp = rejectionSamplerHistAndPMF s nF pVal
           in hp :&: binomialMetrics nSamplesF nF pVal hp
      )
      seed
      (fromIntegral nSamples)
      (fromIntegral n)
      p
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
