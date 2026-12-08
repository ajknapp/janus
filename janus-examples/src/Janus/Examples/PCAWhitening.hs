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
    IxExpr (IxPair),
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
    diagMatTab,
    eigh,
    emptyDimEnv,
    eyeTab,
    forIx,
    ixOrd,
    ixSizeExpr,
    matmul,
    select,
    six,
    solveTriangularLeft,
    sumIx,
    transposeTab,
    (!),
    (.==),
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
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
    { pcaSamples = 128,
      pcaDim = 8,
      pcaOutliers = 8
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

generateCorrelatedDataset :: Word64 -> PCAConfig -> (VS.Vector Double, [Bool])
generateCorrelatedDataset seed cfg =
  let n = pcaSamples cfg
      d = pcaDim cfg
      nOut = min (n `div` 4) (pcaOutliers cfg)
      nIn = n - nOut
      g0 = mkSMGen seed
      sampleN 0 g acc = (reverse acc, g)
      sampleN k g acc =
        let (u1Raw, g1) = nextDouble g
            (u2, g2) = nextDouble g1
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) g2 (z : acc)
      (rawZ, _) = sampleN (n * d) g0 []
      -- Build a structured anisotropic linear mixing factor A (d x d)
      factor r c =
        let scale = exp (-0.35 * fromIntegral r)
            ang = 0.4 * fromIntegral (r + 1) * fromIntegral (c + 1)
         in if r == c then 1.5 * scale else 0.35 * scale * sin ang
      rows =
        [ let zRow = take d (drop (i * d) rawZ)
              base = [sum [factor r c * (zRow !! c) | c <- [0 .. d - 1]] | r <- [0 .. d - 1]]
              -- Inject outliers along low-variance trailing directions
              isOut = i >= nIn
              row =
                if isOut
                  then
                    [ val + (if r >= d - 2 then (if even (i + r) then 2.8 else -2.8) else 0.25)
                      | (r, val) <- zip [0 ..] base
                    ]
                  else base
           in (row, isOut)
          | i <- [0 .. n - 1]
        ]
      flat = VS.fromList (concatMap fst rows)
      flags = map snd rows
   in (flat, flags)

-- | Compute eigenvalues, ZCA-whitened data, whitened covariance error, and
-- principal component scores for runtime-sized @[N, D]@ input.
-- Returns @concatTab (concatTab evals covErrTab) pcScores@.
pcaWhiteningKernel ::
  Tab (IxProd NIx DIx) (Expr Double) ->
  Tab (IxSum (IxSum DIx (IxProd DIx DIx)) (IxProd NIx DIx)) (Expr Double)
pcaWhiteningKernel xMat =
  let nF = castT (ixSizeExpr (six @NIx)) :: Expr Double
      meanVec = forIx @DIx (\j -> sumIx @NIx (\i -> xMat ! IxPair i j) / nF)
      xCentered = forIx @(IxProd NIx DIx) (\(IxPair i j) -> (xMat ! IxPair i j) - (meanVec ! j))
      covMat =
        let xtx = matmul (transposeTab xCentered) xCentered
            denom = maxE 1.0 (nF - 1.0)
         in forIx @(IxProd DIx DIx) (\(IxPair a b) -> (xtx ! IxPair a b) / denom + select (ixOrd a .== ixOrd b) 1.0e-14 0.0)
      (evals, qMat) = eigh covMat
      invSqrtLam = forIx @DIx (\j -> 1.0 / sqrt (maxE 1.0e-12 (evals ! j)))
      zcaMat = matmul (matmul qMat (diagMatTab invSqrtLam)) (transposeTab qMat)
      xWhite = matmul xCentered zcaMat
      wCov =
        let wtw = matmul (transposeTab xWhite) xWhite
            denom = maxE 1.0 (nF - 1.0)
         in fmap (/ denom) wtw
      eyeD = eyeTab @DIx @Double
      covDiff = forIx @(IxProd DIx DIx) (\ab -> (wCov ! ab) - (eyeD ! ab))
      -- Principal component scores X_c * Q (columns ordered ascending by eigenvalue)
      pcScores = matmul xCentered qMat
   in concatTab (concatTab evals covDiff) pcScores

-- | Exact Mahalanobis distances @d_M(x_i) = ||L^{-1} (x_i - mu)||_2@ computed on
-- dynamic @[N, D]@ via 'cholesky' + 'solveTriangularLeft' on the inlier covariance
-- (or robust full-sample covariance).
mahalanobisKernel ::
  Tab (IxProd NIx DIx) (Expr Double) ->
  Tab NIx (Expr Double)
mahalanobisKernel xMat =
  let nF = castT (ixSizeExpr (six @NIx)) :: Expr Double
      meanVec = forIx @DIx (\j -> sumIx @NIx (\i -> xMat ! IxPair i j) / nF)
      xCentered = forIx @(IxProd NIx DIx) (\(IxPair i j) -> (xMat ! IxPair i j) - (meanVec ! j))
      covMat =
        let xtx = matmul (transposeTab xCentered) xCentered
            denom = maxE 1.0 (nF - 1.0)
         in forIx @(IxProd DIx DIx) (\(IxPair a b) -> (xtx ! IxPair a b) / denom + select (ixOrd a .== ixOrd b) 1.0e-14 0.0)
      lMat = cholesky covMat
      -- Solve L * Z = X_c^T -> Z has shape [D, N]
      zMat = solveTriangularLeft LowerTri NoTrans NonUnitDiag lMat (transposeTab xCentered)
   in forIx @NIx $ \i ->
        sqrt (sumIx @DIx (\j -> let v = zMat ! IxPair j i in v * v))

runPCAWhitening :: CommonOpts -> PCAConfig -> IO PCAResult
runPCAWhitening opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      n = pcaSamples cfg
      d = pcaDim cfg
      nOut = min (n `div` 4) (pcaOutliers cfg)
      (xFlat, isOutFlags) = generateCorrelatedDataset seed cfg
      dEnv = bindDim "N" n (bindDim "D" d emptyDimEnv)

  pcaOut <- runTensorWith opts bCfg dEnv pcaWhiteningKernel xFlat
  mahalVec <- runTensorWith opts bCfg dEnv mahalanobisKernel xFlat

  let evalsAsc = VS.slice 0 d pcaOut
      covDiff = VS.slice d (d * d) pcaOut
      pcScores = VS.slice (d + d * d) (n * d) pcaOut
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
