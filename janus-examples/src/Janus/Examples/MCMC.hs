{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Markov Chain Monte Carlo (Random-Walk Metropolis-Hastings and Reverse-Mode
-- AD Hamiltonian Monte Carlo) in purely functional @Janus.Tensor@ (ported from
-- Dex @mcmc.dx@).
--
-- Targets \(\mathcal{N}([1.5, 2.5], \mathrm{diag}(1.0, 0.05))\) using pure
-- functional 'mhStepTensor' and 'hmcStepTensor' (with 'Janus.Tensor.AD.grad'
-- and @Linear.Additive@), iterated via 'Common.Tensor.runIterate'.
module Janus.Examples.MCMC
  ( MCMCOpts (..),
    defaultMCMCOpts,
    ChainStats (..),
    MCMCResult (..),
    logProb,
    initStateTensor,
    mhStepTensor,
    hmcStepTensor,
    meanTensor,
    covTensor,
    runChain,
    runWithOpts,
    run,
  )
where

import Control.Monad (forM_)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormalPair01, randSplitKey, randUniform01)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
    writeScatterSVGWith,
    writeStringCSV,
  )
import Janus.Examples.Common.Tensor (maxE, runIterate, tabFromList)
import Janus.Tensor
import Janus.Tensor.AD (grad)
import Numeric (showFFloat)
import System.FilePath ((</>))

data MCMCOpts = MCMCOpts
  { mcmcSamples :: !Int,
    mcmcBurnIn :: !Int,
    mcmcHmcSteps :: !Int,
    mcmcHmcDt :: !Double,
    mcmcMhScale :: !Double
  }
  deriving (Eq, Show)

defaultMCMCOpts :: MCMCOpts
defaultMCMCOpts =
  MCMCOpts {mcmcSamples = 10000, mcmcBurnIn = 1000, mcmcHmcSteps = 10, mcmcHmcDt = 0.1, mcmcMhScale = 0.3}

data ChainStats = ChainStats
  { csMean :: !(Double, Double),
    csCov :: !((Double, Double), (Double, Double)),
    csAcceptRate :: !Double,
    csSamples :: !(VS.Vector Double)
  }
  deriving (Eq, Show)

data MCMCResult = MCMCResult
  { mrHmc :: !ChainStats,
    mrMh :: !ChainStats,
    mrSeed :: !Word64,
    mrOpts :: !MCMCOpts
  }
  deriving (Eq, Show)

-- | Unnormalized log-density of \(\mathcal{N}([1.5, 2.5], \mathrm{diag}(1.0, 0.05))\).
logProb :: Tab ('IxFin 2) (Expr Double) -> Expr Double
logProb x =
  let mu = tabFromList @('IxFin 2) [1.5, 2.5]
      prec = tabFromList @('IxFin 2) [1.0, 20.0]
   in (-0.5) * sumIx @('IxFin 2) (\i -> let d = (x ! i) - (mu ! i) in d * d * (prec ! i))

-- | Draw initial 2D state \(x_0 \sim \mathcal{N}(0, I_2)\).
initStateTensor :: Expr Word64 -> Tab ('IxFin 2) (Expr Double)
initStateTensor seed =
  let (x0, x1) = randNormalPair01 (randSplitKey seed (lit 1)) (lit 0)
   in v2ToTab (V2 x0 x1)

packAccept :: Expr Bool -> Tab ('IxFin 2) (Expr Double) -> Tab ('IxFin 2) (Expr Double) -> Tab ('IxFin 3) (Expr Double)
packAccept acc qProp qCur =
  tabFromList
    [ select acc (qProp ! ixConst 0) (qCur ! ixConst 0),
      select acc (qProp ! ixConst 1) (qCur ! ixConst 1),
      select acc 1.0 0.0
    ]

-- | Single Random-Walk Metropolis-Hastings transition returning @[x0, x1, accept]@.
mhStepTensor ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  Tab ('IxFin 2) (Expr Double) ->
  Tab ('IxFin 3) (Expr Double)
mhStepTensor seed stepIdx scale qCur =
  let k = randSplitKey seed (castT stepIdx)
      (z0, z1) = randNormalPair01 k (lit 0)
      uSafe = maxE 1.0e-300 (randUniform01 k (lit 1))
      qProp = letTab (qCur ^+^ scale *^ v2ToTab (V2 z0 z1))
      acc = log uSafe .<= (logProb qProp - logProb qCur)
   in packAccept acc qProp qCur

-- | Single HMC transition with @nsteps@ symplectic leapfrog steps using
-- reverse-mode AD ('grad' @logProb@), returning @[x0, x1, accept]@.
hmcStepTensor ::
  Int ->
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  Tab ('IxFin 2) (Expr Double) ->
  Tab ('IxFin 3) (Expr Double)
hmcStepTensor nsteps seed stepIdx dt q0 =
  let n = max 1 nsteps
      k = randSplitKey seed (castT stepIdx)
      (p0x, p0y) = randNormalPair01 k (lit 0)
      p0 = letTab (v2ToTab (V2 p0x p0y))
      uSafe = maxE 1.0e-300 (randUniform01 k (lit 1))
      hamiltonian q p = negate (logProb q) + 0.5 * quadranceT p
      pHalf0 = letTab (p0 ^+^ (0.5 * dt) *^ grad logProb q0)
      q1 = letTab (q0 ^+^ dt *^ pHalf0)
      fullStep (q, p) =
        let p' = letTab (p ^+^ dt *^ grad logProb q)
            q' = letTab (q ^+^ dt *^ p')
         in (q', p')
      (qL, pMid) = iterate fullStep (q1, pHalf0) !! (n - 1)
      pL = letTab (pMid ^+^ (0.5 * dt) *^ grad logProb qL)
      acc = log uSafe .<= (hamiltonian q0 p0 - hamiltonian qL pL)
   in packAccept acc qL q0

-- | Empirical mean vector of @N x 2@ chain samples.
meanTensor :: Expr Double -> Tab ('IxProd ('IxDyn "N") ('IxFin 2)) (Expr Double) -> Tab ('IxFin 2) (Expr Double)
meanTensor invN xs = forIx (\d -> sumIx @('IxDyn "N") (\i -> xs ! ixPair i d) * invN)

-- | Empirical sample covariance matrix of @N x 2@ chain samples.
covTensor ::
  Expr Double ->
  Tab ('IxProd ('IxDyn "N") ('IxFin 2)) (Expr Double) ->
  Tab ('IxFin 2) (Expr Double) ->
  Tab ('IxProd ('IxFin 2) ('IxFin 2)) (Expr Double)
covTensor invNm1 xs mu =
  forIx $ \p ->
    let (a, b) = (ixFst p, ixSnd p)
     in sumIx @('IxDyn "N") (\i -> ((xs ! ixPair i a) - (mu ! a)) * ((xs ! ixPair i b) - (mu ! b))) * invNm1

-- | Execute a burn-in + sampling Markov chain via 'runIterate' and compute
-- empirical moments in Janus.
runChain ::
  CommonOpts ->
  CBuildConfig ->
  Word64 ->
  Int ->
  Int ->
  Double ->
  (Expr Word64 -> Expr Int64 -> Expr Double -> Tab ('IxFin 2) (Expr Double) -> Tab ('IxFin 3) (Expr Double)) ->
  IO ChainStats
runChain opts bCfg seed burnIn nSamples param stepFn = do
  q0 <- runTensorWith opts bCfg emptyDimEnv initStateTensor seed
  let iterStep t q =
        let res = letTab (stepFn (lit seed) t (lit param) q)
            qNext = forIx @('IxFin 2) (\d -> res ! ixFromOrd (ixOrd d))
         in concatTab qNext res
  (_, allDiags) <- runIterate @('IxFin 2) @('IxFin 3) opts bCfg emptyDimEnv (burnIn + nSamples) iterStep q0
  let postSlice = VS.drop (3 * burnIn) allDiags
      samplesVec = VS.generate (2 * nSamples) (\k -> postSlice VS.! (3 * (k `quot` 2) + (k `rem` 2)))
      acceptRate =
        sum [postSlice VS.! (3 * i + 2) | i <- [0 .. nSamples - 1]]
          / fromIntegral (max 1 nSamples)
      dEnvN = bindDim "N" nSamples emptyDimEnv
  muVec <- runTensorWith opts bCfg dEnvN meanTensor (1.0 / fromIntegral nSamples) samplesVec
  covVec <- runTensorWith opts bCfg dEnvN covTensor (1.0 / fromIntegral (max 1 (nSamples - 1))) samplesVec muVec
  pure
    ChainStats
      { csMean = (muVec VS.! 0, muVec VS.! 1),
        csCov = ((covVec VS.! 0, covVec VS.! 1), (covVec VS.! 2, covVec VS.! 3)),
        csAcceptRate = acceptRate,
        csSamples = samplesVec
      }

validateMCMCOpts :: MCMCOpts -> IO ()
validateMCMCOpts mOpts
  | mcmcSamples mOpts < 2 = ioError (userError "--samples must be >= 2")
  | mcmcBurnIn mOpts < 0 = ioError (userError "--burn-in must be >= 0")
  | mcmcHmcSteps mOpts < 1 = ioError (userError "--nsteps must be >= 1")
  | mcmcHmcDt mOpts <= 0.0 || isNaN (mcmcHmcDt mOpts) || isInfinite (mcmcHmcDt mOpts) =
      ioError (userError "--dt must be finite and > 0")
  | mcmcMhScale mOpts <= 0.0 || isNaN (mcmcMhScale mOpts) || isInfinite (mcmcMhScale mOpts) =
      ioError (userError "--mh-scale must be finite and > 0")
  | otherwise = pure ()

subsamplePoints :: Int -> VS.Vector Double -> [(Double, Double)]
subsamplePoints maxPts vec =
  let total = VS.length vec `div` 2
      stride = max 1 ((total + maxPts - 1) `div` maxPts)
   in [(vec VS.! (2 * i), vec VS.! (2 * i + 1)) | i <- [0, stride .. total - 1]]

samplesToRows :: VS.Vector Double -> [[Double]]
samplesToRows vec =
  [[fromIntegral i, vec VS.! (2 * i), vec VS.! (2 * i + 1)] | i <- [0 .. VS.length vec `div` 2 - 1]]

fmtF :: Int -> Double -> String
fmtF d x = showFFloat (Just d) x ""

runWithOpts :: CommonOpts -> MCMCOpts -> IO MCMCResult
runWithOpts opts mOpts = do
  validateMCMCOpts mOpts
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 1 (optSeed opts)
      mhSeed = seed + 1000003
      (nSamples, burnIn, nSteps, dt, mhScale) =
        (mcmcSamples mOpts, mcmcBurnIn mOpts, mcmcHmcSteps mOpts, mcmcHmcDt mOpts, mcmcMhScale mOpts)
  hmcStats <- runChain opts bCfg seed burnIn nSamples dt (hmcStepTensor nSteps)
  mhStats <- runChain opts bCfg mhSeed burnIn nSamples mhScale mhStepTensor
  writeCSV (outDir </> "hmc_samples.csv") ["step", "x0", "x1"] (samplesToRows (csSamples hmcStats))
  writeCSV (outDir </> "mh_samples.csv") ["step", "x0", "x1"] (samplesToRows (csSamples mhStats))
  let momentRow label st =
        let (m0, m1) = csMean st
            ((c00, c01), (c10, c11)) = csCov st
         in label : map (fmtF 8) [m0, m1, c00, c01, c10, c11, csAcceptRate st]
  writeStringCSV
    (outDir </> "moments.csv")
    ["method", "mean_x0", "mean_x1", "cov_00", "cov_01", "cov_10", "cov_11", "accept_rate"]
    [momentRow "hmc" hmcStats, momentRow "mh" mhStats]
  let scatterCfg title = defaultPlotConfig {plotTitle = title, plotXLabel = "x0", plotYLabel = "x1", plotPointRadius = 1.8}
  writeScatterSVGWith (outDir </> "hmc_samples.svg") (scatterCfg "HMC Posterior Samples") (subsamplePoints 2000 (csSamples hmcStats))
  writeScatterSVGWith (outDir </> "mh_samples.svg") (scatterCfg "Random-Walk MH Posterior Samples") (subsamplePoints 2000 (csSamples mhStats))
  let nTrace = min 500 nSamples
      tracePts st = [(fromIntegral i, csSamples st VS.! (2 * i)) | i <- [0 .. nTrace - 1]]
      traceCfg = defaultPlotConfig {plotTitle = "MCMC Trace (x0)", plotXLabel = "sample", plotYLabel = "x0"}
  writeLineSVGWith (outDir </> "mcmc_trace.svg") traceCfg [("HMC x0", "#1f77b4", tracePts hmcStats), ("MH x0", "#ff7f0e", tracePts mhStats)]
  let (hm0, hm1) = csMean hmcStats
      ((hc00, hc01), (hc10, hc11)) = csCov hmcStats
      (mm0, mm1) = csMean mhStats
      ((mc00, mc01), (mc10, mc11)) = csCov mhStats
  putStrLn "HMC empirical summary:"
  putStrLn $ "mu = [" ++ fmtF 6 hm0 ++ ", " ++ fmtF 6 hm1 ++ "]"
  putStrLn "Cov = ["
  putStrLn $ "  [" ++ fmtF 6 hc00 ++ ", " ++ fmtF 6 hc01 ++ "],"
  putStrLn $ "  [" ++ fmtF 6 hc10 ++ ", " ++ fmtF 6 hc11 ++ "]"
  putStrLn "]"
  putStrLn $ "accept = " ++ fmtF 6 (csAcceptRate hmcStats)
  putStrLn ""
  putStrLn "Random-Walk MH empirical summary:"
  putStrLn $ "mh_mu = (" ++ fmtF 6 mm0 ++ ", " ++ fmtF 6 mm1 ++ ")"
  putStrLn $ "mh_cov = (" ++ fmtF 6 mc00 ++ ", " ++ fmtF 6 mc01 ++ "; " ++ fmtF 6 mc10 ++ ", " ++ fmtF 6 mc11 ++ ")"
  putStrLn $ "mh_accept = " ++ fmtF 6 (csAcceptRate mhStats)
  putStrLn ""
  putStrLn "target_mean = (1.5, 2.5), target_var = (1.0, 0.05)"
  putStrLn $ "seed = " ++ show seed
  putStrLn $ "samples = " ++ show nSamples ++ ", burn_in = " ++ show burnIn ++ ", nsteps = " ++ show nSteps ++ ", dt = " ++ show dt ++ ", mh_scale = " ++ show mhScale
  forM_ ["hmc_samples.csv", "mh_samples.csv", "moments.csv", "hmc_samples.svg", "mh_samples.svg", "mcmc_trace.svg"] $
    \f -> putStrLn ("wrote " ++ f)
  pure (MCMCResult hmcStats mhStats seed mOpts)

run :: CommonOpts -> IO ()
run opts = runWithOpts opts defaultMCMCOpts >> pure ()
