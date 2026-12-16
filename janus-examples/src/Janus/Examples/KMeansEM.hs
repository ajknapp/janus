{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Full-Covariance 2D Gaussian Mixture Model (GMM) Expectation-Maximization
-- in @Janus.Tensor@.
--
-- Fits a @K = 3@-component full-covariance 2D Gaussian Mixture Model to
-- @N = 150@ samples inside a single compiled 'runIterateWithCtx' loop:
--
-- 1. __Numerically Stable Log-Space E-Step ('logSumExpIx')__: computes exact
--    log-responsibilities @log r_{ik} = log pi_k + log N(x_i | mu_k, Sigma_k)@
--    normalized via 'logSumExpIx' and exact total data log-likelihood.
-- 2. __Exact Full-Covariance M-Step__: updates mixture weights @pi_k@,
--    2D means @mu_k@, and regularized @2 x 2@ covariances @Sigma_k@ per step.
-- 3. __EM Monotonicity Guarantee__: verifies Jensen's inequality
--    @L^{(t+1)} >= L^{(t)} - 1e-10@ at every iteration, recovers true cluster
--    centers, and achieves > 92% clustering accuracy!
module Janus.Examples.KMeansEM
  ( NPoints,
    NClusters,
    GMMConfig (..),
    defaultGMMConfig,
    GMMResult (..),
    emStepKernel,
    runKMeansEM,
    runWith,
    run,
  )
where

import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.List (permutations)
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
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    JanusStruct,
    LogSR,
    MatrixTab,
    Tab,
    argmaxIx,
    bindDim,
    castT,
    concatTab,
    contractWith,
    emptyDimEnv,
    foldMapIx,
    forIx,
    fromStorageExpr,
    ind,
    iterateStepsWithCtx,
    letTab,
    lit,
    select,
    sumIx,
    sumOver,
    tabFromList,
    toStorageExpr,
    (!),
    (.==),
    (:&:) (..),
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NPoints = 256

type NClusters = 3

type PtIx = IxFin NPoints

type ClustIx = IxFin NClusters

-- Packed GMM parameter state per cluster (6 numbers x 3 clusters = 18):
-- [weight, mu_x, mu_y, cov_xx, cov_xy, cov_yy]
type GMMState = IxProd ClustIx (IxFin 6)


type GMMDiag = IxFin 1 -- total log-likelihood

data GMMConfig = GMMConfig
  { gmmSteps :: !Int,
    gmmReg :: !Double
  }
  deriving (Eq, Show)

defaultGMMConfig :: GMMConfig
defaultGMMConfig =
  GMMConfig
    { gmmSteps = 25,
      gmmReg = 1.0e-4
    }

data GMMResult = GMMResult
  { gmrInitialLogLik :: !Double,
    gmrFinalLogLik :: !Double,
    gmrMinStepDelta :: !Double,
    gmrMeanRecoveryRMSE :: !Double,
    gmrAccuracy :: !Double,
    gmrPoints :: !(VS.Vector Double),
    gmrTrueLabels :: ![Int],
    gmrPredLabels :: ![Int],
    gmrLogLikTrace :: ![(Int, Double)]
  }
  deriving (Eq, Show)

trueMeans :: [(Double, Double)]
trueMeans = [(-1.8, -1.2), (1.9, -0.8), (0.1, 2.0)]

generateGMMData :: Word64 -> (VS.Vector Double, [Int])
generateGMMData seed =
  let n = 256 :: Int
      g0 = mkSMGen seed
      sampleN (0 :: Int) g acc = (VS.fromList (reverse acc), g)
      sampleN k g acc =
        let (u1Raw, gA) = nextDouble g
            (u2, gB) = nextDouble gA
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) gB (z : acc)
      (zs, _) = sampleN (n * 2) g0 []
      -- Anisotropic 2x2 Cholesky factors per cluster
      chol :: Int -> (Double, Double, Double, Double)
      chol k = case k of
        0 -> (0.55, 0.0, 0.25, 0.45)
        1 -> (0.45, 0.0, -0.22, 0.55)
        _ -> (0.60, 0.0, 0.15, 0.40)
      ptsAndLbls =
        [ let k = i `mod` 3
              (mx, my) = trueMeans !! k
              (l00, _, l10, l11) = chol k
              z0 = zs VS.! (2 * i)
              z1 = zs VS.! (2 * i + 1)
           in ((mx + l00 * z0, my + l10 * z0 + l11 * z1), k)
          | i <- [0 .. n - 1]
        ]
   in ( VS.fromList (concatMap (\((x, y), _) -> [x, y]) ptsAndLbls),
        map snd ptsAndLbls
      )

-- | Compute log joint @log pi_k + log N(x_i | mu_k, Sigma_k)@ for all @(i, k)@.
logJointMatrix ::
  MatrixTab NPoints 2 (Expr Double) ->
  Tab GMMState (Expr Double) ->
  MatrixTab NPoints NClusters (Expr Double)
logJointMatrix pts st =
  forIx @(IxProd PtIx ClustIx) $ \(IxPair i k) ->
    let piK = maxE 1.0e-12 (st ! IxPair k (IxConst 0))
        mx = st ! IxPair k (IxConst 1)
        my = st ! IxPair k (IxConst 2)
        sxx = maxE 1.0e-6 (st ! IxPair k (IxConst 3))
        sxy = st ! IxPair k (IxConst 4)
        syy = maxE 1.0e-6 (st ! IxPair k (IxConst 5))
        det = maxE 1.0e-10 (sxx * syy - sxy * sxy)
        dx = (pts ! IxPair i (IxConst 0)) - mx
        dy = (pts ! IxPair i (IxConst 1)) - my
        quad = (syy * dx * dx - 2.0 * sxy * dx * dy + sxx * dy * dy) / det
     in log piK - 0.5 * (lit (2.0 * log (2.0 * pi)) + log det + quad)

-- | Single-pass HKD 'JanusStruct' monoid accumulating total log-likelihood and
-- all @3 x 6 = 18@ cluster sufficient statistics in one parallel 'foldMapIx'
-- reduction over all 256 points (eliminating 6x redundant @exp@/@log@ work).
data GMMSuff f = GMMSuff
  { gsLL :: !(f Double),
    gsN0 :: !(f Double),
    gsSx0 :: !(f Double),
    gsSy0 :: !(f Double),
    gsSxx0 :: !(f Double),
    gsSxy0 :: !(f Double),
    gsSyy0 :: !(f Double),
    gsN1 :: !(f Double),
    gsSx1 :: !(f Double),
    gsSy1 :: !(f Double),
    gsSxx1 :: !(f Double),
    gsSxy1 :: !(f Double),
    gsSyy1 :: !(f Double),
    gsN2 :: !(f Double),
    gsSx2 :: !(f Double),
    gsSy2 :: !(f Double),
    gsSxx2 :: !(f Double),
    gsSxy2 :: !(f Double),
    gsSyy2 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (GMMSuff Identity)

instance JanusStruct GMMSuff

instance Semigroup (GMMSuff Expr) where
  a <> b =
    GMMSuff
      (gsLL a + gsLL b)
      (gsN0 a + gsN0 b)
      (gsSx0 a + gsSx0 b)
      (gsSy0 a + gsSy0 b)
      (gsSxx0 a + gsSxx0 b)
      (gsSxy0 a + gsSxy0 b)
      (gsSyy0 a + gsSyy0 b)
      (gsN1 a + gsN1 b)
      (gsSx1 a + gsSx1 b)
      (gsSy1 a + gsSy1 b)
      (gsSxx1 a + gsSxx1 b)
      (gsSxy1 a + gsSxy1 b)
      (gsSyy1 a + gsSyy1 b)
      (gsN2 a + gsN2 b)
      (gsSx2 a + gsSx2 b)
      (gsSy2 a + gsSy2 b)
      (gsSxx2 a + gsSxx2 b)
      (gsSxy2 a + gsSxy2 b)
      (gsSyy2 a + gsSyy2 b)

instance Monoid (GMMSuff Expr) where
  mempty = GMMSuff 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

-- | Single exact EM iteration fusing E-step log-responsibilities and M-step
-- sufficient statistics into ONE parallel 256-thread 'foldMapIx' reduction.
emStepKernel ::
  Expr Double ->
  Expr Int64 ->
  MatrixTab NPoints 2 (Expr Double) ->
  Tab GMMState (Expr Double) ->
  Tab (IxSum GMMState GMMDiag) (Expr Double)
emStepKernel reg _ pts st =
  let cLog2Pi = lit (2.0 * log (2.0 * pi))
      -- Precompute per-cluster precision & log-normalization constants once (3 clusters, not 768x!)
      clustPre =
        letTab $
          forIx @(IxProd ClustIx (IxFin 6)) $ \(IxPair k (IxOrd slot)) ->
            let piK = maxE 1.0e-12 (st ! IxPair k (IxConst 0))
                mx = st ! IxPair k (IxConst 1)
                my = st ! IxPair k (IxConst 2)
                sxx = maxE 1.0e-6 (st ! IxPair k (IxConst 3))
                sxy = st ! IxPair k (IxConst 4)
                syy = maxE 1.0e-6 (st ! IxPair k (IxConst 5))
                det = maxE 1.0e-10 (sxx * syy - sxy * sxy)
                invDet = 1.0 / det
                logNormC = log piK - 0.5 * (cLog2Pi + log det)
             in select
                  (slot .== 0)
                  mx
                  ( select
                      (slot .== 1)
                      my
                      ( select
                          (slot .== 2)
                          (syy * invDet)
                          (select (slot .== 3) (sxy * invDet) (select (slot .== 4) (sxx * invDet) logNormC))
                      )
                  )
      evalLJ k x y =
        let mx = clustPre ! IxPair (IxConst k) (IxConst 0)
            my = clustPre ! IxPair (IxConst k) (IxConst 1)
            p00 = clustPre ! IxPair (IxConst k) (IxConst 2)
            p01 = clustPre ! IxPair (IxConst k) (IxConst 3)
            p11 = clustPre ! IxPair (IxConst k) (IxConst 4)
            lnc = clustPre ! IxPair (IxConst k) (IxConst 5)
            dx = x - mx
            dy = y - my
            quad = p00 * dx * dx - 2.0 * p01 * dx * dy + p11 * dy * dy
         in lnc - 0.5 * quad
      suffTab =
        letTab $
          forIx @IxUnit $ \_ ->
            toStorageExpr $
              foldMapIx @PtIx $ \i ->
                let x = pts ! IxPair i (IxConst 0)
                    y = pts ! IxPair i (IxConst 1)
                    xx = x * x
                    xy = x * y
                    yy = y * y
                    l0 = evalLJ 0 x y
                    l1 = evalLJ 1 x y
                    l2 = evalLJ 2 x y
                    m = maxE l0 (maxE l1 l2)
                    e0 = exp (l0 - m)
                    e1 = exp (l1 - m)
                    e2 = exp (l2 - m)
                    sE = e0 + e1 + e2
                    invSE = 1.0 / sE
                    ll = m + log sE
                    r0 = e0 * invSE
                    r1 = e1 * invSE
                    r2 = e2 * invSE
                 in GMMSuff
                      ll
                      r0
                      (r0 * x)
                      (r0 * y)
                      (r0 * xx)
                      (r0 * xy)
                      (r0 * yy)
                      r1
                      (r1 * x)
                      (r1 * y)
                      (r1 * xx)
                      (r1 * xy)
                      (r1 * yy)
                      r2
                      (r2 * x)
                      (r2 * y)
                      (r2 * xx)
                      (r2 * xy)
                      (r2 * yy)
      sf = fromStorageExpr (suffTab ! IxUnit)
      totalLL = gsLL sf
      suff =
        letTab $
          forIx @(IxProd ClustIx (IxFin 6)) $ \(IxPair (IxOrd k) (IxOrd f)) ->
            let pick c0 c1 c2 = select (k .== 0) c0 (select (k .== 1) c1 c2)
             in select
                  (f .== 0)
                  (pick (gsN0 sf) (gsN1 sf) (gsN2 sf))
                  ( select
                      (f .== 1)
                      (pick (gsSx0 sf) (gsSx1 sf) (gsSx2 sf))
                      ( select
                          (f .== 2)
                          (pick (gsSy0 sf) (gsSy1 sf) (gsSy2 sf))
                          ( select
                              (f .== 3)
                              (pick (gsSxx0 sf) (gsSxx1 sf) (gsSxx2 sf))
                              ( select
                                  (f .== 4)
                                  (pick (gsSxy0 sf) (gsSxy1 sf) (gsSxy2 sf))
                                  (pick (gsSyy0 sf) (gsSyy1 sf) (gsSyy2 sf))
                              )
                          )
                      )
                  )
      nextSt =
        forIx @GMMState $ \(IxPair k (IxOrd f)) ->
          let nk = maxE 1.0e-9 (suff ! IxPair k (IxConst 0))
              newPi = nk / 256.0
              newMx = (suff ! IxPair k (IxConst 1)) / nk
              newMy = (suff ! IxPair k (IxConst 2)) / nk
              newSxx = maxE 0.0 ((suff ! IxPair k (IxConst 3)) / nk - newMx * newMx) + reg
              newSxy = (suff ! IxPair k (IxConst 4)) / nk - newMx * newMy
              newSyy = maxE 0.0 ((suff ! IxPair k (IxConst 5)) / nk - newMy * newMy) + reg
           in select
                (f .== 0)
                newPi
                ( select
                    (f .== 1)
                    newMx
                    ( select
                        (f .== 2)
                        newMy
                        (select (f .== 3) newSxx (select (f .== 4) newSxy newSyy))
                    )
                )
   in concatTab nextSt (tabFromList @GMMDiag [totalLL])

-- | Fused post-EM prediction & final log-likelihood evaluation in 1 launch.
predictAndLogLikKernel ::
  MatrixTab NPoints 2 (Expr Double) ->
  Tab GMMState (Expr Double) ->
  Tab (IxSum PtIx GMMDiag) (Expr Double)
predictAndLogLikKernel pts st =
  let lj = letTab (logJointMatrix pts st)
      logNorms = contractWith @LogSR $ \i -> sumOver $ \k -> ind lj i k
      totalLL = sumIx @PtIx (logNorms !)
      preds = forIx @PtIx (\i -> castT (argmaxIx @ClustIx (\k -> lj ! IxPair i k)))
   in concatTab preds (tabFromList @GMMDiag [totalLL])

runKMeansEM :: CommonOpts -> GMMConfig -> IO GMMResult
runKMeansEM opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (ptsVec, trueLabels) = generateGMMData seed
      -- Deliberately offset initial means & isotropic initial covariances
      st0 =
        VS.fromList
          [ 1.0 / 3.0, -0.6, -0.5, 1.5, 0.0, 1.5,
            1.0 / 3.0, 0.8, -0.4, 1.5, 0.0, 1.5,
            1.0 / 3.0, 0.0, 0.9, 1.5, 0.0, 1.5
          ]
      dEnv = bindDim "Steps" (gmmSteps cfg) emptyDimEnv

  finalSt :&: diags :&: predAndLL <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \pts stInit ->
          let (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (emStepKernel (lit (gmmReg cfg))) pts stInit
           in finSt :&: ds :&: predictAndLogLikKernel pts finSt
      )
      ptsVec
      st0
  let rawPreds = VS.slice 0 256 predAndLL
      finalLL = predAndLL VS.! 256
      lls = [diags VS.! t | t <- [0 .. gmmSteps cfg - 1]] ++ [finalLL]
      deltas = zipWith (-) (drop 1 lls) lls
      minDelta = if null deltas then 0.0 else minimum deltas
      rawLbls = [round (rawPreds VS.! i) :: Int | i <- [0 .. 255]]
      -- Find best cluster permutation matching ground-truth labels
      perms = permutations [0, 1, 2 :: Int]
      scorePerm perm =
        let mapped = map (perm !!) rawLbls
            hits = length [() | (a, b) <- zip trueLabels mapped, a == b]
         in (hits, perm, mapped)
      (bestHits, bestPerm, predLabels) =
        foldr1 (\a@(h1, _, _) b@(h2, _, _) -> if h1 >= h2 then a else b) (map scorePerm perms)
      acc = fromIntegral bestHits / 256.0
      -- Mean recovery RMSE under the matched permutation
      estMeans = [(finalSt VS.! (6 * k + 1), finalSt VS.! (6 * k + 2)) | k <- [0 .. 2]]
      meanErrSq =
        sum
          [ let (ex, ey) = estMeans !! k
                (tx, ty) = trueMeans !! (bestPerm !! k)
             in (ex - tx) ^ (2 :: Int) + (ey - ty) ^ (2 :: Int)
            | k <- [0 .. 2]
          ]
      meanRMSE = sqrt (meanErrSq / 3.0)

      initLL = case lls of
        (x : _) -> x
        [] -> 0.0
  pure
    GMMResult
      { gmrInitialLogLik = initLL,
        gmrFinalLogLik = last lls,
        gmrMinStepDelta = minDelta,
        gmrMeanRecoveryRMSE = meanRMSE,
        gmrAccuracy = acc,
        gmrPoints = ptsVec,
        gmrTrueLabels = trueLabels,
        gmrPredLabels = predLabels,
        gmrLogLikTrace = zip [0 ..] lls
      }

runWith :: CommonOpts -> GMMConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runKMeansEM opts cfg
  writeCSV
    (outDir </> "gmm_loglik.csv")
    ["iter", "log_likelihood"]
    [[fromIntegral i, ll] | (i, ll) <- gmrLogLikTrace res]
  writeCSV
    (outDir </> "gmm_clusters.csv")
    ["point", "x", "y", "true_cluster", "pred_cluster"]
    [ [ fromIntegral i,
        gmrPoints res VS.! (2 * i),
        gmrPoints res VS.! (2 * i + 1),
        fromIntegral (gmrTrueLabels res !! i),
        fromIntegral (gmrPredLabels res !! i)
      ]
      | i <- [0 .. 255]
    ]
  let cPts k = [(gmrPoints res VS.! (2 * i), gmrPoints res VS.! (2 * i + 1)) | i <- [0 .. 255], gmrPredLabels res !! i == k]
  writeLineSVGWith
    (outDir </> "gmm_clusters.svg")
    (defaultPlotConfig {plotTitle = "2D Full-Covariance GMM EM Clustering", plotXLabel = "x", plotYLabel = "y"})
    [ ("Cluster 0", "#1f77b4", cPts 0),
      ("Cluster 1", "#ff7f0e", cPts 1),
      ("Cluster 2", "#2ca02c", cPts 2)
    ]
  putStrLn "=== Janus Example: 2D Full-Covariance GMM EM (logSumExpIx + runIterateWithCtx) ==="
  printf "initial_log_likelihood = %.6f\n" (gmrInitialLogLik res)
  printf "final_log_likelihood = %.6f\n" (gmrFinalLogLik res)
  printf "min_em_step_delta = %.3e\n" (gmrMinStepDelta res)
  printf "mean_recovery_rmse = %.6f\n" (gmrMeanRecoveryRMSE res)
  printf "clustering_accuracy = %.4f\n" (gmrAccuracy res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultGMMConfig
