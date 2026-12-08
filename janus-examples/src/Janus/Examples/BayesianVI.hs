{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Full-Rank Cholesky Automatic Differentiation Variational Inference (ADVI)
-- for a Hierarchical Bayesian Gamma-Poisson Model in @Janus.Tensor@.
--
-- Showcases special mathematical functions ('lgammaT', 'digammaT',
-- 'trigammaT', 'log1pT'), in-kernel stateless PRNG ('randNormal01'),
-- lower-triangular Cholesky covariance parameterization, and reverse-mode
-- 'valueAndGrad' inside compiled 'runIterateWithCtx':
--
-- * Model: 4 independent Poisson rate observations @y_j ~ Poisson(n_j * exp(z_j))@
--   with conjugate Gamma priors @lambda_j = exp(z_j) ~ Gamma(alpha_0, beta_0)@
--   (carrying the change-of-variables Jacobian @+z_j@).
-- * Variational family: full-rank Gaussian @q_phi(z) = N(mu, L L^T)@ where
--   @L@ is parameterized by 4 log-diagonal entries + 6 strictly lower-triangular
--   couplings (14 variational parameters total).
-- * Exact Monte Carlo ELBO with reparameterization trick over @S = 64@
--   antithetic standard-normal draws, maximized via compiled Adam.
-- * Verifies learned variational posterior mean & std against the EXACT
--   analytical conjugate posterior moments @E[log lambda_j] = digamma(alpha_0 + y_j) - log(beta_0 + n_j)@
--   and @Var[log lambda_j] = trigamma(alpha_0 + y_j)@!
module Janus.Examples.BayesianVI
  ( NDim,
    NSamples,
    NPhi,
    VIConfig (..),
    defaultVIConfig,
    VIResult (..),
    negELBO,
    exactPosteriorMoments,
    runBayesianVI,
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
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    VectorTab,
    castT,
    concatTab,
    digammaT,
    emptyDimEnv,
    forIx,
    lgammaT,
    lit,
    norm,
    select,
    sumIx,
    tabFromList,
    trigammaT,
    (!),
    (.<),
    (.==),
    (.>),
  )
import Janus.Tensor.AD (grad, valueAndGrad)
import System.FilePath ((</>))
import Text.Printf (printf)

type NDim = 4

type NSamples = 64

-- 4 means + 4 log-diag(L) + 6 strictly lower-triangular off-diagonals = 14
type NPhi = 14

type DimIx = IxFin NDim

type SampIx = IxFin NSamples

type PhiIx = IxFin NPhi

-- Context: 64x4 standard normal draws (256) + 4 counts y + 4 exposures n + 2 prior (a0, b0) = 266
type VICtx = IxFin 266

type VIState = IxProd (IxFin 3) PhiIx

type VIDiag = IxFin 2 -- [elbo, grad_norm]

data VIConfig = VIConfig
  { viSteps :: !Int,
    viLearningRate :: !Double,
    viPriorAlpha :: !Double,
    viPriorBeta :: !Double
  }
  deriving (Eq, Show)

defaultVIConfig :: VIConfig
defaultVIConfig =
  VIConfig
    { viSteps = 90,
      viLearningRate = 0.06,
      viPriorAlpha = 2.0,
      viPriorBeta = 1.0
    }

data VIResult = VIResult
  { virInitialELBO :: !Double,
    virFinalELBO :: !Double,
    virAdGradErr :: !Double,
    virMeanErr :: !Double,
    virStdErr :: !Double,
    virLearnedMeans :: !(VS.Vector Double),
    virExactMeans :: !(VS.Vector Double),
    virLearnedStds :: !(VS.Vector Double),
    virExactStds :: !(VS.Vector Double),
    virTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Antithetic @64 x 4@ standard normal draws generated inside @Janus.Tensor@
-- (32 draws + their 32 negations for low-variance reparameterized ELBO!).
sampleEpsKernel :: Expr Word64 -> MatrixTab NSamples NDim (Expr Double)
sampleEpsKernel seed =
  let key = randSplitKey seed (lit 91)
   in forIx @(IxProd SampIx DimIx) $ \(IxPair (IxOrd s) (IxOrd j)) ->
        let half = select (s .< 32) s (s - 32)
            z = randNormal01 key (castT (4 * half + j))
         in select (s .< 32) z (negate z)

-- | Unpack lower-triangular Cholesky factor @L@ (4x4) from @phi[4..13]@.
unpackCholL :: VectorTab NPhi (Expr Double) -> MatrixTab NDim NDim (Expr Double)
unpackCholL phi =
  forIx @(IxProd DimIx DimIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select
      (r .== c)
      (exp (phi ! IxOrd (4 + r)))
      ( select
          (r .> c)
          ( let offIdx =
                  select
                    ((r .== 1) .== (c .== 0))
                    (select (r .== 1) 8 (select (r .== 2) (select (c .== 0) 9 10) (select (c .== 0) 11 (select (c .== 1) 12 13))))
                    (select (r .== 2) (select (c .== 0) 9 10) (select (c .== 0) 11 (select (c .== 1) 12 13)))
             in phi ! IxOrd offIdx
          )
          0.0
      )

-- | Negative Evidence Lower Bound @-ELBO(phi) = -E_q[log p(y, z)] - H[q(z)]@.
negELBO :: Tab VICtx (Expr Double) -> VectorTab NPhi (Expr Double) -> Expr Double
negELBO ctx phi =
  let lMat = unpackCholL phi
      a0 = ctx ! IxConst 264
      b0 = ctx ! IxConst 265
      -- Exact entropy of Gaussian N(mu, L L^T): 0.5 * D * (1 + log(2 pi)) + sum_j log L_jj
      entropy =
        lit (0.5 * 4.0 * (1.0 + log (2.0 * pi)))
          + sumIx @DimIx (\(IxOrd jOrd) -> phi ! IxOrd (4 + jOrd))
      -- Expected log joint over S = 64 antithetic reparameterized draws
      avgLogJoint =
        sumIx @SampIx
          ( \(IxOrd sOrd) ->
              let epsS = forIx @DimIx (\(IxOrd j) -> ctx ! IxOrd (4 * sOrd + j))
                  zS =
                    forIx @DimIx $ \j@(IxOrd jOrd) ->
                      (phi ! IxOrd jOrd) + sumIx @DimIx (\k -> (lMat ! IxPair j k) * (epsS ! k))
               in sumIx @DimIx $ \j@(IxOrd jOrd) ->
                    let zj = zS ! j
                        lamJ = exp zj
                        yj = ctx ! IxOrd (256 + jOrd)
                        nj = ctx ! IxOrd (260 + jOrd)
                        -- Gamma(a0, b0) log-prior on lam = exp(z) + Jacobian log|d lam/dz| = z
                        logPrior = a0 * log b0 - lgammaT a0 + a0 * zj - b0 * lamJ
                        -- Poisson(nj * lam) log-likelihood
                        logLik = yj * (log nj + zj) - nj * lamJ - lgammaT (yj + 1.0)
                     in logPrior + logLik
          )
          / 64.0
   in negate (avgLogJoint + entropy)

-- | Exact analytical conjugate posterior moments of @z_j = log lambda_j@
-- via 'digammaT' and 'trigammaT': returns @[2, 4]@ = @[exactMeans, exactStds]@.
exactPosteriorMoments ::
  Expr Double ->
  Expr Double ->
  VectorTab NDim (Expr Double) ->
  VectorTab NDim (Expr Double) ->
  MatrixTab 2 NDim (Expr Double)
exactPosteriorMoments a0 b0 ys ns =
  forIx @(IxProd (IxFin 2) DimIx) $ \(IxPair (IxOrd row) j) ->
    let aPost = a0 + (ys ! j)
        bPost = b0 + (ns ! j)
        exactMean = digammaT aPost - log bPost
        exactStd = sqrt (trigammaT aPost)
     in select (row .== 0) exactMean exactStd

viAdamStep ::
  Expr Double ->
  Expr Int64 ->
  Tab VICtx (Expr Double) ->
  Tab VIState (Expr Double) ->
  Tab (IxSum VIState VIDiag) (Expr Double)
viAdamStep lr t ctx st =
  let phi = forIx @PhiIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @PhiIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @PhiIx (\i -> st ! IxPair (IxConst 2) i)
      (nElbo, g) = valueAndGrad (negELBO ctx) phi
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = forIx @PhiIx (\i -> b1 * (m ! i) + (1.0 - b1) * (g ! i))
      newV = forIx @PhiIx (\i -> b2 * (v ! i) + (1.0 - b2) * (g ! i) * (g ! i))
      newPhi =
        forIx @PhiIx $ \i ->
          (phi ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
      nextSt =
        forIx @VIState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newPhi ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @VIDiag [negate nElbo, norm g]
   in concatTab nextSt diag

runBayesianVI :: CommonOpts -> VIConfig -> IO VIResult
runBayesianVI opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      ys = VS.fromList [14.0, 29.0, 8.0, 42.0 :: Double]
      ns = VS.fromList [5.0, 6.0, 4.0, 8.0 :: Double]
      a0 = viPriorAlpha cfg
      b0 = viPriorBeta cfg

  epsMat <- runTensorWith opts bCfg emptyDimEnv sampleEpsKernel seed
  let ctxVec = epsMat VS.++ ys VS.++ ns VS.++ VS.fromList [a0, b0]
      phi0 = VS.fromList ([0.0, 0.0, 0.0, 0.0, -0.5, -0.5, -0.5, -0.5] ++ replicate 6 0.0)

  -- 1. Verify AD gradient of negELBO (through lgammaT & Cholesky reparam) vs central FD
  adGrad <- runTensorWith opts bCfg emptyDimEnv (\c p -> grad (negELBO c) p) ctxVec phi0
  let evalNegELBO p = fmap (VS.! 0) (runTensorWith opts bCfg emptyDimEnv (\c ph -> forIx @IxUnit (\_ -> negELBO c ph)) ctxVec p)
      eps = 1.0e-6
  fdVals <-
    mapM
      ( \k -> do
          fp <- evalNegELBO (phi0 VS.// [(k, phi0 VS.! k + eps)])
          fm <- evalNegELBO (phi0 VS.// [(k, phi0 VS.! k - eps)])
          pure ((fp - fm) / (2.0 * eps))
      )
      [0 .. 13]
  let fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  -- 2. Run compiled Adam to maximize ELBO
  let st0 = phi0 VS.++ VS.replicate (2 * 14) 0.0
  (finalSt, diags) <-
    runIterateWithCtx @VICtx @VIState @VIDiag
      opts
      bCfg
      emptyDimEnv
      (viSteps cfg)
      (viAdamStep (lit (viLearningRate cfg)))
      ctxVec
      st0

  let finalPhi = VS.slice 0 14 finalSt
  finalNegE <- evalNegELBO finalPhi
  exactMom <- runTensorWith opts bCfg emptyDimEnv (exactPosteriorMoments (lit a0) (lit b0)) ys ns

  let learnedMeans = VS.slice 0 4 finalPhi
      exactMeans = VS.slice 0 4 exactMom
      exactStds = VS.slice 4 4 exactMom
      -- Compute marginal stds from learned full-rank L: sqrt(row_j norm^2)
      lDiag = [exp (finalPhi VS.! (4 + j)) | j <- [0 .. 3]]
      l10 = finalPhi VS.! 8
      l20 = finalPhi VS.! 9
      l21 = finalPhi VS.! 10
      l30 = finalPhi VS.! 11
      l31 = finalPhi VS.! 12
      l32 = finalPhi VS.! 13
      learnedStds =
        VS.fromList
          [ lDiag !! 0,
            sqrt (l10 * l10 + (lDiag !! 1) ^ (2 :: Int)),
            sqrt (l20 * l20 + l21 * l21 + (lDiag !! 2) ^ (2 :: Int)),
            sqrt (l30 * l30 + l31 * l31 + l32 * l32 + (lDiag !! 3) ^ (2 :: Int))
          ]
      meanErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) learnedMeans exactMeans)
      stdErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) learnedStds exactStds)
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. viSteps cfg - 1]]
          ++ [(viSteps cfg, negate finalNegE, 0.0)]
      initELBO = case trace of
        ((_, e0, _) : _) -> e0
        [] -> negate finalNegE

  pure
    VIResult
      { virInitialELBO = initELBO,
        virFinalELBO = negate finalNegE,
        virAdGradErr = adErr,
        virMeanErr = meanErr,
        virStdErr = stdErr,
        virLearnedMeans = learnedMeans,
        virExactMeans = exactMeans,
        virLearnedStds = learnedStds,
        virExactStds = exactStds,
        virTrace = trace
      }

runWith :: CommonOpts -> VIConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runBayesianVI opts cfg
  writeCSV
    (outDir </> "vi_elbo.csv")
    ["iter", "elbo", "grad_norm"]
    [[fromIntegral i, e, g] | (i, e, g) <- virTrace res]
  writeCSV
    (outDir </> "vi_posterior.csv")
    ["group", "vi_mean", "exact_mean", "vi_std", "exact_std"]
    [ [ fromIntegral j,
        virLearnedMeans res VS.! j,
        virExactMeans res VS.! j,
        virLearnedStds res VS.! j,
        virExactStds res VS.! j
      ]
      | j <- [0 .. 3]
    ]
  writeLineSVGWith
    (outDir </> "vi_elbo.svg")
    (defaultPlotConfig {plotTitle = "Full-Rank Cholesky ADVI ELBO Convergence", plotXLabel = "Step", plotYLabel = "ELBO"})
    [("ELBO", "#1f77b4", [(fromIntegral i, e) | (i, e, _) <- virTrace res])]
  putStrLn "=== Janus Example: Full-Rank Cholesky ADVI (lgammaT + digammaT + trigammaT + PRNG + AD) ==="
  printf "initial_elbo = %.6f\n" (virInitialELBO res)
  printf "final_elbo = %.6f\n" (virFinalELBO res)
  printf "ad_grad_rel_err = %.3e\n" (virAdGradErr res)
  printf "posterior_mean_max_err_vs_digamma = %.6f\n" (virMeanErr res)
  printf "posterior_std_max_err_vs_trigamma = %.6f\n" (virStdErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultVIConfig
