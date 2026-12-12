{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Dynamic-Dimension PCA, ZCA Whitening & Mahalanobis Anomaly Detection in
-- @Janus.Tensor@.
--
-- Showcases runtime-sized branded index sets ('IxDyn') with BLIS/LAPACK dense
-- linear algebra ('eigh', 'cholesky', 'solveTriangularLeft', 'matmul'):
--
-- 1. Generates @N@ correlated @D@-dimensional multivariate Gaussian samples
--    plus injected structural outliers, parameterized dynamically at runtime
--    via @IxDyn "N"@ and @IxDyn "D"@ (without recompiling for new sizes!).
-- 2. Centers data and computes sample covariance @C = X_c^T X_c / (N - 1)@.
-- 3. Computes full eigendecomposition @C = Q Lambda Q^T@ via 'eigh' on @IxDyn "D"@
--    and forms the symmetric ZCA whitening transform @W_ZCA = Q Lambda^{-1/2} Q^T@.
-- 4. Verifies exact whitening identity @||Cov(X_c W_ZCA) - I_D||_F < 1e-10@.
-- 5. Computes exact Mahalanobis squared distances @d_M^2(x_i) = ||L^{-1}(x_i - mu)||^2@
--    via 'cholesky' + 'solveTriangularLeft' to separate outliers from inliers.
module Janus.Examples.PCAWhitening
  ( PCAConfig (..),
    defaultPCAConfig,
    PCAResult (..),
    pcaWhiteningKernel,
    mahalanobisKernel,
    runPCAWhitening,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.List (sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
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
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxOrd, IxPair),
    IxProd,
    IxSum,
    Tab,
    TriDiag (NonUnitDiag),
    TriTrans (NoTrans),
    TriUplo (LowerTri),
    bindDim,
    castT,
    cholesky,
    concatTab,
    contract,
    eigh,
    emptyDimEnv,
    eyeTab,
    forIx,
    ind,
    ixOrd,
    ixSizeExpr,
    lit,
    matmul,
    remT,
    select,
    six,
    solveTriangularLeft,
    sumOver,
    transposeTab,
    (!),
    (.*),
    (.==),
    (.>=),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type NIx = IxDyn "N"

type DIx = IxDyn "D"

data PCAConfig = PCAConfig
  { pcaSamples :: !Int,
    pcaDim :: !Int,
    pcaOutliers :: !Int
  }
  deriving (Eq, Show)

defaultPCAConfig :: PCAConfig
defaultPCAConfig =
  PCAConfig
    { pcaSamples = 256,
      pcaDim = 8,
      pcaOutliers = 12
    }

data PCAResult = PCAResult
  { prEigenvalues :: !(VS.Vector Double), -- descending
    prExplainedRatio :: !(VS.Vector Double),
    prWhitenCovErr :: !Double,
    prInlierMeanMahal :: !Double,
    prOutlierMeanMahal :: !Double,
    prOutlierSeparation :: !Double,
    prTopKPrecision :: !Double,
    prMahalDistances :: !(VS.Vector Double),
    prPC2D :: ![(Double, Double, Bool)]
  }
  deriving (Eq, Show)

-- | Parallel in-kernel correlated Gaussian + structural-outlier dataset
-- generator on dynamic @[N, D]@ via 'randNormal01' + BLIS 'matmul' (replaces
-- @O(N^2 D)@ host list slicing!).
generateDatasetKernel :: Expr Word64 -> Expr Int64 -> Tab (IxProd NIx DIx) (Expr Double)
generateDatasetKernel seed nInE =
  let dE = ixSizeExpr (six @DIx)
      key = randSplitKey seed (lit 73)
      zMat =
        forIx @(IxProd NIx DIx) $ \(IxPair (IxOrd i) (IxOrd j)) ->
          randNormal01 key (castT (i * dE + j))
      -- Structured anisotropic linear mixing factor A (D x D)
      aMatT =
        forIx @(IxProd DIx DIx) $ \(IxPair (IxOrd c) (IxOrd r)) ->
          let scale = exp (-0.35 * castT r)
              ang = 0.4 * castT (r + 1) * castT (c + 1)
           in select (r .== c) (1.5 * scale) (0.35 * scale * sin ang)
      baseMat = matmul zMat aMatT
   in forIx @(IxProd NIx DIx) $ \(IxPair (IxOrd i) (IxOrd r)) ->
        let isOut = i .>= nInE
            isTrail = r .>= (dE - 2)
            sign = select (remT (i + r) 2 .== 0) 2.8 (-2.8)
            shift = select isOut (select isTrail sign 0.25) 0.0
         in (baseMat ! IxPair (IxOrd i) (IxOrd r)) + shift

-- | Compute eigenvalues, ZCA-whitened covariance error, and principal component
-- scores for runtime-sized @[N, D]@ input (using @O(D^2)@ column scaling).
pcaWhiteningKernel ::
  Tab (IxProd NIx DIx) (Expr Double) ->
  Tab (IxSum (IxSum DIx (IxProd DIx DIx)) (IxProd NIx DIx)) (Expr Double)
pcaWhiteningKernel xMat =
  let nF = castT (ixSizeExpr (six @NIx)) :: Expr Double
      meanVec = fmap (/ nF) (contract $ \j -> sumOver $ \i -> ind xMat i j)
      xCentered = forIx @(IxProd NIx DIx) (\(IxPair i j) -> (xMat ! IxPair i j) - (meanVec ! j))
      covMat =
        let xtx = matmul (transposeTab xCentered) xCentered
            denom = maxE 1.0 (nF - 1.0)
         in forIx @(IxProd DIx DIx) (\(IxPair a b) -> (xtx ! IxPair a b) / denom + select (ixOrd a .== ixOrd b) 1.0e-14 0.0)
      (evals, qMat) = eigh covMat
      invSqrtLam = forIx @DIx (\j -> 1.0 / sqrt (maxE 1.0e-12 (evals ! j)))
      qScaled = forIx @(IxProd DIx DIx) (\(IxPair i j) -> (qMat ! IxPair i j) * (invSqrtLam ! j))
      zcaMat = matmul qScaled (transposeTab qMat)
      xWhite = matmul xCentered zcaMat
      wCov =
        let wtw = matmul (transposeTab xWhite) xWhite
            denom = maxE 1.0 (nF - 1.0)
         in fmap (/ denom) wtw
      eyeD = eyeTab @DIx @Double
      covDiff = forIx @(IxProd DIx DIx) (\ab -> (wCov ! ab) - (eyeD ! ab))
      pcScores = matmul xCentered qMat
   in concatTab (concatTab evals covDiff) pcScores

-- | Exact Mahalanobis distances @d_M(x_i) = ||L^{-1} (x_i - mu)||_2@ computed on
-- dynamic @[N, D]@ via 'cholesky' + 'solveTriangularLeft'.
mahalanobisKernel ::
  Tab (IxProd NIx DIx) (Expr Double) ->
  Tab NIx (Expr Double)
mahalanobisKernel xMat =
  let nF = castT (ixSizeExpr (six @NIx)) :: Expr Double
      meanVec = fmap (/ nF) (contract $ \j -> sumOver $ \i -> ind xMat i j)
      xCentered = forIx @(IxProd NIx DIx) (\(IxPair i j) -> (xMat ! IxPair i j) - (meanVec ! j))
      covMat =
        let xtx = matmul (transposeTab xCentered) xCentered
            denom = maxE 1.0 (nF - 1.0)
         in forIx @(IxProd DIx DIx) (\(IxPair a b) -> (xtx ! IxPair a b) / denom + select (ixOrd a .== ixOrd b) 1.0e-14 0.0)
      lMat = cholesky covMat
      zMat = solveTriangularLeft LowerTri NoTrans NonUnitDiag lMat (transposeTab xCentered)
   in fmap sqrt (contract $ \i -> sumOver $ \j -> ind zMat j i .* ind zMat j i)

-- | Fused single-launch kernel generating @[N, D]@ data, running ZCA whitening
-- ('eigh') AND Mahalanobis anomaly detection ('cholesky' + 'solveTriangularLeft')
-- while sharing @meanVec@, @xCentered@, and @covMat@ with zero host re-upload!
pcaFullFusedKernel ::
  Expr Word64 ->
  Expr Int64 ->
  Tab (IxSum (IxSum (IxSum DIx (IxProd DIx DIx)) (IxProd NIx DIx)) NIx) (Expr Double)
pcaFullFusedKernel seed nInE =
  let xMat = generateDatasetKernel seed nInE
      nF = castT (ixSizeExpr (six @NIx)) :: Expr Double
      meanVec = fmap (/ nF) (contract $ \j -> sumOver $ \i -> ind xMat i j)
      xCentered = forIx @(IxProd NIx DIx) (\(IxPair i j) -> (xMat ! IxPair i j) - (meanVec ! j))
      covMat =
        let xtx = matmul (transposeTab xCentered) xCentered
            denom = maxE 1.0 (nF - 1.0)
         in forIx @(IxProd DIx DIx) (\(IxPair a b) -> (xtx ! IxPair a b) / denom + select (ixOrd a .== ixOrd b) 1.0e-14 0.0)
      (evals, qMat) = eigh covMat
      invSqrtLam = forIx @DIx (\j -> 1.0 / sqrt (maxE 1.0e-12 (evals ! j)))
      qScaled = forIx @(IxProd DIx DIx) (\(IxPair i j) -> (qMat ! IxPair i j) * (invSqrtLam ! j))
      zcaMat = matmul qScaled (transposeTab qMat)
      xWhite = matmul xCentered zcaMat
      wCov =
        let wtw = matmul (transposeTab xWhite) xWhite
            denom = maxE 1.0 (nF - 1.0)
         in fmap (/ denom) wtw
      eyeD = eyeTab @DIx @Double
      covDiff = forIx @(IxProd DIx DIx) (\ab -> (wCov ! ab) - (eyeD ! ab))
      pcScores = matmul xCentered qMat
      lMat = cholesky covMat
      zMat = solveTriangularLeft LowerTri NoTrans NonUnitDiag lMat (transposeTab xCentered)
      mahal = fmap sqrt (contract $ \i -> sumOver $ \j -> ind zMat j i .* ind zMat j i)
   in concatTab (concatTab (concatTab evals covDiff) pcScores) mahal

runPCAWhitening :: CommonOpts -> PCAConfig -> IO PCAResult
runPCAWhitening opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      n = pcaSamples cfg
      d = pcaDim cfg
      nOut = min (n `div` 4) (pcaOutliers cfg)
      nIn = n - nOut
      isOutFlags = [i >= nIn | i <- [0 .. n - 1]]
      dEnv = bindDim "N" n (bindDim "D" d emptyDimEnv)

  fusedOut <- runTensorWith opts bCfg dEnv pcaFullFusedKernel seed (fromIntegral nIn :: Int64)

  let evalsAsc = VS.slice 0 d fusedOut
      covDiff = VS.slice d (d * d) fusedOut
      pcScores = VS.slice (d + d * d) (n * d) fusedOut
      mahalVec = VS.slice (d + d * d + n * d) n fusedOut
      evalsDesc = VS.reverse evalsAsc
      totalVar = max 1.0e-12 (VS.sum evalsDesc)
      explained = VS.map (/ totalVar) evalsDesc
      whitenErr = sqrt (VS.sum (VS.map (\v -> v * v) covDiff))

      inlierDists = [mahalVec VS.! i | (i, flg) <- zip [0 ..] isOutFlags, not flg]
      outlierDists = [mahalVec VS.! i | (i, flg) <- zip [0 ..] isOutFlags, flg]
      meanOf xs = if null xs then 0.0 else sum xs / fromIntegral (length xs)
      inMean = meanOf inlierDists
      outMean = meanOf outlierDists
      sepRatio = outMean / max 1.0e-12 inMean

      ranked = sortBy (comparing (Down . fst)) (zip (VS.toList mahalVec) isOutFlags)
      topKHits = length (filter snd (take nOut ranked))
      topKPrec = if nOut == 0 then 1.0 else fromIntegral topKHits / fromIntegral nOut

      -- Top 2 principal components are columns (d-1) and (d-2) since eigh is ascending
      pc2d =
        [ (pcScores VS.! (i * d + (d - 1)), pcScores VS.! (i * d + max 0 (d - 2)), isOutFlags !! i)
          | i <- [0 .. n - 1]
        ]

  pure
    PCAResult
      { prEigenvalues = evalsDesc,
        prExplainedRatio = explained,
        prWhitenCovErr = whitenErr,
        prInlierMeanMahal = inMean,
        prOutlierMeanMahal = outMean,
        prOutlierSeparation = sepRatio,
        prTopKPrecision = topKPrec,
        prMahalDistances = mahalVec,
        prPC2D = pc2d
      }

runWith :: CommonOpts -> PCAConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runPCAWhitening opts cfg
  writeCSV
    (outDir </> "pca_variance.csv")
    ["component", "eigenvalue", "explained_ratio"]
    [ [fromIntegral (k + 1), prEigenvalues res VS.! k, prExplainedRatio res VS.! k]
      | k <- [0 .. VS.length (prEigenvalues res) - 1]
    ]
  writeCSV
    (outDir </> "pca_scores.csv")
    ["sample", "pc1", "pc2", "mahalanobis", "is_outlier"]
    [ [fromIntegral i, p1, p2, prMahalDistances res VS.! i, if flg then 1.0 else 0.0]
      | (i, (p1, p2, flg)) <- zip [0 :: Int ..] (prPC2D res)
    ]
  let inPts = [(p1, p2) | (p1, p2, flg) <- prPC2D res, not flg]
      outPts = [(p1, p2) | (p1, p2, flg) <- prPC2D res, flg]
  writeLineSVGWith
    (outDir </> "pca_projection.svg")
    (defaultPlotConfig {plotTitle = "Dynamic-Dim PCA Projection (Inliers vs Outliers)", plotXLabel = "PC1", plotYLabel = "PC2"})
    [ ("Inliers", "#1f77b4", inPts),
      ("Outliers", "#d62728", outPts)
    ]
  putStrLn "=== Janus Example: Dynamic-Dim PCA, ZCA Whitening & Mahalanobis Anomalies (IxDyn + eigh + cholesky) ==="
  printf "samples = %d, dim = %d, outliers = %d\n" (pcaSamples cfg) (pcaDim cfg) (pcaOutliers cfg)
  printf "top_pc_explained_ratio = %.4f\n" (prExplainedRatio res VS.! 0)
  printf "zca_whitening_cov_err = %.3e\n" (prWhitenCovErr res)
  printf "inlier_mean_mahalanobis = %.4f\n" (prInlierMeanMahal res)
  printf "outlier_mean_mahalanobis = %.4f\n" (prOutlierMeanMahal res)
  printf "outlier_separation_ratio = %.4f\n" (prOutlierSeparation res)
  printf "top_k_anomaly_precision = %.4f\n" (prTopKPrecision res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultPCAConfig
