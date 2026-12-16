{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Full-Rank Cholesky Automatic Differentiation Variational Inference (ADVI)
-- for a Hierarchical Bayesian Gamma-Poisson Model in @Janus.Tensor@.
--
-- Showcases special mathematical functions ('lgammaT', 'digammaT',
-- 'trigammaT', 'log1pT'), in-kernel stateless PRNG ('randNormal01'),
-- lower-triangular Cholesky covariance parameterization via a structured
-- 'FTraversable' HKD record ('VIParams'), and reverse-mode HKD 'valueAndGrad'
-- + 'adAdamUpdate' inside compiled 'iterateStepsWithCtx':
--
-- * Model: 4 independent Poisson rate observations @y_j ~ Poisson(n_j * exp(z_j))@
--   with conjugate Gamma priors @lambda_j = exp(z_j) ~ Gamma(alpha_0, beta_0)@
--   (carrying the change-of-variables Jacobian @+z_j@).
-- * Variational family: full-rank Gaussian @q_phi(z) = N(mu, L L^T)@ where
--   'VIParams' separates @viMu :: [4]@, @viLogDiag :: [4]@, and
--   @viOffDiag :: [6]@ (14 variational parameters total).
-- * Exact Monte Carlo ELBO with reparameterization trick over @S = 64@
--   antithetic standard-normal draws, maximized via compiled Adam.
-- * Verifies learned variational posterior mean & std against the EXACT
--   analytical conjugate posterior moments @E[log lambda_j] = digamma(alpha_0 + y_j) - log(beta_0 + n_j)@
--   and @Var[log lambda_j] = trigamma(alpha_0 + y_j)@!
module Janus.Examples.BayesianVI
  ( NDim,
    NSamples,
    NPhi,
    VIParams (..),
    viTemplate,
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
import qualified Data.Kind as K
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
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    VectorTab,
    bindDim,
    castT,
    concatTab,
    contract,
    digammaT,
    emptyDimEnv,
    forIx,
    ind,
    iterateStepsWithCtx,
    ixOrd,
    letTab,
    lgammaT,
    lit,
    matmul,
    reshapeTab,
    select,
    sliceTab,
    sumIx,
    sumOver,
    tabFromList,
    transposeTab,
    trigammaT,
    (!),
    (.*),
    (.<),
    (.==),
    (.>),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adAdamUpdate,
    adNorm,
    adPackVec,
    adUnpackVec,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
    valueAndGrad,
  )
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

-- | Structured HKD full-rank Cholesky ADVI variational parameters:
-- mean @viMu :: [4]@, log-diagonal @viLogDiag :: [4]@, and strictly lower
-- off-diagonals @viOffDiag :: [6]@ (14 parameters total).
data VIParams (f :: K.Type -> K.Type) = VIParams
  { viMu :: !(f (VectorTab NDim (Expr Double))),
    viLogDiag :: !(f (VectorTab NDim (Expr Double))),
    viOffDiag :: !(f (VectorTab 6 (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor VIParams where ffmap = ffmapDefault

instance FFoldable VIParams where ffoldMap = ffoldMapDefault

instance FTraversable VIParams where ftraverse = gftraverse

instance FZip VIParams where fzipWith = gfzipWith

viTemplate :: VIParams ADVal
viTemplate =
  VIParams
    { viMu = ADTab (forIx (const 0.0)),
      viLogDiag = ADTab (forIx (const 0.0)),
      viOffDiag = ADTab (forIx (const 0.0))
    }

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
-- (generates 32 draws once and mirrors their 32 negations without duplicate PRNG work).
sampleEpsKernel :: Expr Word64 -> MatrixTab NSamples NDim (Expr Double)
sampleEpsKernel seed =
  let key = randSplitKey seed (lit 91)
      halfEps :: MatrixTab 32 NDim (Expr Double)
      halfEps =
        forIx @(IxProd (IxFin 32) DimIx) $ \(IxPair (IxOrd h) (IxOrd j)) ->
          randNormal01 key (castT (4 * h + j))
   in forIx @(IxProd SampIx DimIx) $ \(IxPair (IxOrd s) j) ->
        let isFirst = s .< 32
            hIx = IxOrd (select isFirst s (s - 32))
            z = halfEps ! IxPair hIx j
         in select isFirst z (negate z)

-- | Unpack lower-triangular Cholesky factor @L@ (4x4) from structured 'VIParams'
-- using constant index lookups so reverse-mode AD avoids indirect-index atomics.
unpackCholL :: VIParams ADVal -> MatrixTab NDim NDim (Expr Double)
unpackCholL (VIParams _ (ADTab logDiag) (ADTab offDiag)) =
  forIx @(IxProd DimIx DimIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select
      (r .== c)
      (exp (logDiag ! IxOrd r))
      ( select
          (r .> c)
          ( select
              (r .== 1)
              (offDiag ! IxConst 0)
              ( select
                  (r .== 2)
                  (select (c .== 0) (offDiag ! IxConst 1) (offDiag ! IxConst 2))
                  (select (c .== 0) (offDiag ! IxConst 3) (select (c .== 1) (offDiag ! IxConst 4) (offDiag ! IxConst 5)))
              )
          )
          0.0
      )

-- | Precomputed per-dimension constant @(a0 * log b0 - lgamma a0 + y_j * log n_j - lgamma(y_j + 1))@
-- hoisted out of sample loops so 'lgammaT' and 'log' run 4x instead of 256x / 7,168x.
poissonConstPerDim :: Tab VICtx (Expr Double) -> VectorTab NDim (Expr Double)
poissonConstPerDim ctx =
  let a0 = ctx ! IxConst 264
      b0 = ctx ! IxConst 265
      priorC = a0 * log b0 - lgammaT a0
   in letTab $
        forIx @DimIx $ \(IxOrd jOrd) ->
          let yj = ctx ! IxOrd (256 + jOrd)
              nj = ctx ! IxOrd (260 + jOrd)
           in priorC + yj * log nj - lgammaT (yj + 1.0)

-- | Negative Evidence Lower Bound @-ELBO(phi) = -E_q[log p(y, z)] - H[q(z)]@,
-- vectorized via BLIS 'matmul' and contract-broadcasted @mu@ (zero AD atomics).
negELBO :: Tab VICtx (Expr Double) -> VIParams ADVal -> Expr Double
negELBO ctx phi@(VIParams (ADTab mu) (ADTab logDiag) _) =
  let lMat = unpackCholL phi
      a0 = ctx ! IxConst 264
      b0 = ctx ! IxConst 265
      epsMat = reshapeTab @(IxProd SampIx DimIx) (sliceTab @(IxFin 256) 0 ctx)
      constDim = poissonConstPerDim ctx
      -- Exact entropy of Gaussian N(mu, L L^T): 0.5 * D * (1 + log(2 pi)) + sum_j log L_jj
      entropy =
        lit (0.5 * 4.0 * (1.0 + log (2.0 * pi)))
          + sumIx @DimIx (logDiag !)
      -- Batched reparameterization Z = 1 * mu^T + eps * L^T via BLIS GEMM / contract
      onesS = forIx @SampIx (\_ -> (1.0 :: Expr Double))
      muMat = contract $ \s j -> ind onesS s .* ind mu j
      lEps = matmul epsMat (transposeTab lMat)
      zMat = letTab $ forIx @(IxProd SampIx DimIx) (\sj -> (muMat ! sj) + (lEps ! sj))
      lamMat = letTab $ forIx @(IxProd SampIx DimIx) (\sj -> exp (zMat ! sj))
      logJointMat =
        forIx @(IxProd SampIx DimIx) $ \sj@(IxPair _ j@(IxOrd jOrd)) ->
          let zj = zMat ! sj
              lamJ = lamMat ! sj
              yj = ctx ! IxOrd (256 + jOrd)
              nj = ctx ! IxOrd (260 + jOrd)
           in (constDim ! j) + (a0 + yj) * zj - (b0 + nj) * lamJ
      avgLogJoint = sumIx @(IxProd SampIx DimIx) (logJointMat !) / 64.0
   in negate (avgLogJoint + entropy)

-- | Batched central finite-difference gradient of 'negELBO' evaluating all
-- @14 x 2 = 28@ perturbations concurrently in ONE parallel kernel
-- (@28 x 64 x 4 = 7,168@ elements, replacing 28 sequential host calls!).
negELBOFDBatch ::
  Expr Double ->
  Tab VICtx (Expr Double) ->
  VectorTab NPhi (Expr Double) ->
  VectorTab NPhi (Expr Double)
negELBOFDBatch eps ctx phi0 =
  let a0 = ctx ! IxConst 264
      b0 = ctx ! IxConst 265
      epsMat = reshapeTab @(IxProd SampIx DimIx) (sliceTab @(IxFin 256) 0 ctx)
      phiBatch :: MatrixTab 28 NPhi (Expr Double)
      phiBatch =
        forIx @(IxProd (IxFin 28) PhiIx) $ \(IxPair (IxOrd p) j) ->
          let k = select (p .< 14) p (p - 14)
              delta = select (p .< 14) eps (negate eps)
           in (phi0 ! j) + select (ixOrd j .== k) delta 0.0
      lBatch :: Tab (IxProd (IxFin 28) (IxProd DimIx DimIx)) (Expr Double)
      lBatch =
        forIx @(IxProd (IxFin 28) (IxProd DimIx DimIx)) $ \(IxPair p (IxPair (IxOrd r) (IxOrd c))) ->
          select
            (r .== c)
            (exp (phiBatch ! IxPair p (IxOrd (4 + r))))
            ( select
                (r .> c)
                ( let offIdx =
                        select
                          (r .== 1)
                          8
                          (select (r .== 2) (select (c .== 0) 9 10) (select (c .== 0) 11 (select (c .== 1) 12 13)))
                   in phiBatch ! IxPair p (IxOrd offIdx)
                )
                0.0
            )
      -- Batched [28, 64, 4] reparameterized shift: lEps[p, s, j] = sum_k epsMat[s, k] * lBatch[p, j, k]
      lEpsBatch :: Tab (IxProd (IxFin 28) (IxProd SampIx DimIx)) (Expr Double)
      lEpsBatch =
        contract $ \p s j ->
          sumOver $ \k -> ind epsMat s k .* ind lBatch p j k
      constDim = poissonConstPerDim ctx
      ljBatch =
        forIx @(IxProd (IxFin 28) (IxProd SampIx DimIx)) $ \(IxPair p sj@(IxPair _ j@(IxOrd jOrd))) ->
          let zj = (phiBatch ! IxPair p (IxOrd jOrd)) + (lEpsBatch ! IxPair p sj)
              lamJ = exp zj
              yj = ctx ! IxOrd (256 + jOrd)
              nj = ctx ! IxOrd (260 + jOrd)
           in (constDim ! j) + (a0 + yj) * zj - (b0 + nj) * lamJ
      logDiagBatch :: Tab (IxProd (IxFin 28) DimIx) (Expr Double)
      logDiagBatch = forIx (\(IxPair p (IxOrd jOrd)) -> phiBatch ! IxPair p (IxOrd (4 + jOrd)))
      entSumBatch = contract $ \p -> sumOver $ \j -> ind logDiagBatch p j
      ljSumBatch = contract $ \p -> sumOver $ \s j -> ind ljBatch p s j
      nElboBatch =
        forIx @(IxFin 28) $ \p ->
          let ent = lit (0.5 * 4.0 * (1.0 + log (2.0 * pi))) + (entSumBatch ! p)
              avgLJ = (ljSumBatch ! p) / 64.0
           in negate (avgLJ + ent)
   in forIx @PhiIx $ \(IxOrd k) ->
        ((nElboBatch ! IxOrd k) - (nElboBatch ! IxOrd (k + 14))) / (2.0 * eps)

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
  let phi = adUnpackVec viTemplate (forIx @PhiIx (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec viTemplate (forIx @PhiIx (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec viTemplate (forIx @PhiIx (\i -> st ! IxPair (IxConst 2) i))
      (nElbo, g) = valueAndGrad (negELBO ctx) phi
      (newPhi, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t phi m v g
      newPhiVec = adPackVec @NPhi newPhi
      newMVec = adPackVec @NPhi newM
      newVVec = adPackVec @NPhi newV
      nextSt =
        forIx @VIState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newPhiVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @VIDiag [negate nElbo, adNorm g]
   in concatTab nextSt diag

runBayesianVI :: CommonOpts -> VIConfig -> IO VIResult
runBayesianVI opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      ys = VS.fromList [14.0, 29.0, 8.0, 42.0 :: Double]
      ns = VS.fromList [5.0, 6.0, 4.0, 8.0 :: Double]
      a0 = viPriorAlpha cfg
      b0 = viPriorBeta cfg
      phi0 = VS.fromList ([0.0, 0.0, 0.0, 0.0, -0.5, -0.5, -0.5, -0.5] ++ replicate 6 0.0)
      eps = 1.0e-6
      dEnv = bindDim "Steps" (viSteps cfg) emptyDimEnv

  -- Execute sampling, AD vs FD check, Adam ELBO optimization, final ELBO,
  -- and exact conjugate posterior moments in ONE fused multi-output call.
  adGrad :&: fdGrad :&: finalSt :&: diags :&: finalNegEVec :&: exactMom <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s ysT nsT p0 ->
          let epsMat = sampleEpsKernel s
              epsFlat = reshapeTab @(IxFin 256) epsMat
              ctxTab :: Tab VICtx (Expr Double)
              ctxTab =
                forIx @VICtx $ \(IxOrd idx) ->
                  select
                    (idx .< 256)
                    (epsFlat ! IxOrd (select (idx .< 256) idx 0))
                    ( select
                        (idx .< 260)
                        (ysT ! IxOrd (select (idx .< 260) (idx - 256) 0))
                        ( select
                            (idx .< 264)
                            (nsT ! IxOrd (select (idx .< 264) (idx - 260) 0))
                            (select (idx .== 264) (lit a0) (lit b0))
                        )
                    )
              adG = adPackVec @NPhi (grad (negELBO ctxTab) (adUnpackVec viTemplate p0))
              fdG = negELBOFDBatch (lit eps) ctxTab p0
              st0 = forIx @VIState (\(IxPair (IxOrd k) j) -> select (k .== 0) (p0 ! j) 0.0)
              (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (viAdamStep (lit (viLearningRate cfg))) ctxTab st0
              finPhi = adUnpackVec viTemplate (forIx @PhiIx (\j -> finSt ! IxPair (IxConst 0) j))
              finNE = forIx @IxUnit (\_ -> negELBO ctxTab finPhi)
              exMom = exactPosteriorMoments (lit a0) (lit b0) ysT nsT
           in adG :&: fdG :&: finSt :&: ds :&: finNE :&: exMom
      )
      seed
      ys
      ns
      phi0

  let adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)
      finalPhi = VS.slice 0 14 finalSt
      finalNegE = finalNegEVec VS.! 0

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
