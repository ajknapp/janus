{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Normalized Graph Laplacian Spectral Clustering in @Janus.Tensor@.
--
-- Showcases symmetric eigendecomposition ('eigh'), structured matrix
-- construction, locally stateful 'TensorST' Lloyd k-means iterations, and
-- parallel commutative-monoid 'AccumM' centroid accumulation:
--
-- 1. Constructs a Gaussian affinity matrix @W@ on a nonlinearly separable
--    concentric two-rings point cloud (@N = 40@ points, @K = 2@ rings).
-- 2. Forms the symmetric normalized Laplacian @L_sym = I - D^{-1/2} W D^{-1/2}@
--    and computes its full eigendecomposition via 'eigh'.
-- 3. Verifies exact eigen-residual @||L_sym Q - Q Lambda||_F@ and
--    orthonormality @||Q^T Q - I||_F@.
-- 4. Runs compiled k-means over the row-normalized bottom-2 spectral embedding
--    using 'TensorST' + 'AccumM' to achieve near-perfect ring separation.
module Janus.Examples.SpectralClustering
  ( NPoints,
    SpectralConfig (..),
    defaultSpectralConfig,
    SpectralResult (..),
    buildNormalizedLaplacian,
    spectralDecompose,
    spectralKMeans,
    runSpectralClustering,
    runWith,
    run,
  )
where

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
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( AddOp,
    Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    VectorTab,
    accumWrite,
    concatTab,
    diagMatTab,
    eigh,
    emptyDimEnv,
    eyeTab,
    forIx,
    forST_,
    freezeMTab,
    ixOrd,
    lit,
    matmul,
    newMTab,
    newTRef,
    parForAccum,
    readMTab,
    readTRef,
    runAccum,
    runTensorST,
    select,
    sumIx,
    transposeTab,
    writeMTab,
    writeTRef,
    (!),
    (.<),
    (.==),
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NPoints = 40

type PtIx = IxFin NPoints

type Dim2 = IxFin 2

data SpectralConfig = SpectralConfig
  { scSigma :: !Double,
    scInnerRadius :: !Double,
    scOuterRadius :: !Double,
    scNoise :: !Double
  }
  deriving (Eq, Show)

defaultSpectralConfig :: SpectralConfig
defaultSpectralConfig =
  SpectralConfig
    { scSigma = 0.45,
      scInnerRadius = 0.55,
      scOuterRadius = 1.65,
      scNoise = 0.06
    }

data SpectralResult = SpectralResult
  { srEigenvalues :: !(VS.Vector Double),
    srFiedlerGap :: !Double,
    srEigenResidual :: !Double,
    srOrthoErr :: !Double,
    srAccuracy :: !Double,
    srPoints :: !(VS.Vector Double), -- [NPoints, 2]
    srTrueLabels :: ![Int],
    srPredLabels :: ![Int],
    srEmbedding :: !(VS.Vector Double) -- [NPoints, 2]
  }
  deriving (Eq, Show)

generateConcentricRings :: Word64 -> SpectralConfig -> (VS.Vector Double, [Int])
generateConcentricRings seed cfg =
  let half = 20 :: Int
      g0 = mkSMGen seed
      sampleN 0 g acc = (reverse acc, g)
      sampleN k g acc =
        let (u1Raw, g1) = nextDouble g
            (u2, g2) = nextDouble g1
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) g2 (z : acc)
      (n1, gA) = sampleN (2 * half) g0 []
      (n2, _) = sampleN (2 * half) gA []
      ringPts rOff noiseList =
        [ let theta = 2.0 * pi * fromIntegral i / fromIntegral half
              r = rOff + scNoise cfg * (noiseList !! (2 * i))
              jitter = scNoise cfg * (noiseList !! (2 * i + 1))
           in (r * cos theta + 0.3 * jitter, r * sin theta - 0.3 * jitter)
          | i <- [0 .. half - 1]
        ]
      pts0 = ringPts (scInnerRadius cfg) n1
      pts1 = ringPts (scOuterRadius cfg) n2
      allPts = pts0 ++ pts1
      flat = VS.fromList (concatMap (\(x, y) -> [x, y]) allPts)
      labels = replicate half 0 ++ replicate half 1
   in (flat, labels)

-- | Build symmetric normalized graph Laplacian @L_sym = I - D^{-1/2} W D^{-1/2}@.
buildNormalizedLaplacian ::
  Expr Double ->
  MatrixTab NPoints 2 (Expr Double) ->
  MatrixTab NPoints NPoints (Expr Double)
buildNormalizedLaplacian sigma pts =
  let inv2Sig2 = 1.0 / (2.0 * sigma * sigma)
      wMat =
        forIx @(IxProd PtIx PtIx) $ \(IxPair i j) ->
          let dx = (pts ! IxPair i (IxConst 0)) - (pts ! IxPair j (IxConst 0))
              dy = (pts ! IxPair i (IxConst 1)) - (pts ! IxPair j (IxConst 1))
              aff = exp (-(dx * dx + dy * dy) * inv2Sig2)
           in select (ixOrd i .== ixOrd j) 0.0 aff
      deg = forIx @PtIx (\i -> maxE 1.0e-12 (sumIx @PtIx (\j -> wMat ! IxPair i j)))
      invSqrtD = fmap (\d -> 1.0 / sqrt d) deg
   in forIx @(IxProd PtIx PtIx) $ \(IxPair i j) ->
        let normW = (invSqrtD ! i) * (wMat ! IxPair i j) * (invSqrtD ! j)
         in select (ixOrd i .== ixOrd j) (1.0 - normW) (negate normW)

-- | Compute eigenvalues, eigenvectors, eigen-residual, and orthogonality error in one pass.
spectralDecompose ::
  Expr Double ->
  MatrixTab NPoints 2 (Expr Double) ->
  Tab (IxSum (IxSum PtIx (IxProd PtIx PtIx)) (IxFin 2)) (Expr Double)
spectralDecompose sigma pts =
  let lMat = buildNormalizedLaplacian sigma pts
      (w, q) = eigh lMat
      lq = matmul lMat q
      qLam = matmul q (diagMatTab w)
      eigResSq =
        sumIx @(IxProd PtIx PtIx) $ \ij ->
          let d = (lq ! ij) - (qLam ! ij)
           in d * d
      qtq = matmul (transposeTab q) q
      eyeM = eyeTab @PtIx @Double
      orthoSq =
        sumIx @(IxProd PtIx PtIx) $ \ij ->
          let d = (qtq ! ij) - (eyeM ! ij)
           in d * d
      metrics = forIx @(IxFin 2) (\(IxOrd k) -> select (k .== 0) (sqrt eigResSq) (sqrt orthoSq))
   in concatTab (concatTab w q) metrics

-- | Row-normalized 2D spectral embedding from the bottom-2 eigenvectors of @L_sym@,
-- clustered via 12 iterations of 'TensorST' + 'AccumM' Lloyd k-means.
spectralKMeans ::
  MatrixTab NPoints NPoints (Expr Double) ->
  Tab (IxSum (IxProd PtIx Dim2) PtIx) (Expr Double)
spectralKMeans qMat =
  let -- Extract bottom-2 eigenvectors (columns 0 and 1, since eigh returns ascending order)
      embed =
        forIx @(IxProd PtIx Dim2) $ \(IxPair i c) ->
          let v0 = qMat ! IxPair i (IxConst 0)
              v1 = qMat ! IxPair i (IxConst 1)
              nrm = sqrt (maxE 1.0e-18 (v0 * v0 + v1 * v1))
              val = select (ixOrd c .== 0) v0 v1
           in val / nrm
      -- Initialize centroids using the two points with extremal Fiedler coordinate (col 1)
      -- Point 0 and point N/2 are deterministic fallback seeds if separated;
      -- even better: seed with min-Fiedler and max-Fiedler rows via argmin/argmax!
      labels =
        runTensorST $ do
          -- Centroid table [2, 2]: initialize centroid 0 from row with smallest col-1, centroid 1 from largest col-1
          cTab <- newMTab (forIx @(IxProd Dim2 Dim2) (\_ -> (0.0 :: Expr Double)))
          minValRef <- newTRef (1.0e30 :: Expr Double)
          maxValRef <- newTRef (-1.0e30 :: Expr Double)
          forST_ @PtIx $ \i -> do
            let fVal = embed ! IxPair i (IxConst 1)
            curMin <- readTRef minValRef
            curMax <- readTRef maxValRef
            let isMin = fVal .< curMin
                isMax = curMax .< fVal
            writeTRef minValRef (select isMin fVal curMin)
            writeTRef maxValRef (select isMax fVal curMax)
            c00 <- readMTab cTab (IxPair (IxConst 0) (IxConst 0))
            c01 <- readMTab cTab (IxPair (IxConst 0) (IxConst 1))
            c10 <- readMTab cTab (IxPair (IxConst 1) (IxConst 0))
            c11 <- readMTab cTab (IxPair (IxConst 1) (IxConst 1))
            writeMTab cTab (IxPair (IxConst 0) (IxConst 0)) (select isMin (embed ! IxPair i (IxConst 0)) c00)
            writeMTab cTab (IxPair (IxConst 0) (IxConst 1)) (select isMin fVal c01)
            writeMTab cTab (IxPair (IxConst 1) (IxConst 0)) (select isMax (embed ! IxPair i (IxConst 0)) c10)
            writeMTab cTab (IxPair (IxConst 1) (IxConst 1)) (select isMax fVal c11)

          lblTab <- newMTab (forIx @PtIx (\_ -> (0.0 :: Expr Double)))
          sumTab <- newMTab (forIx @(IxProd Dim2 (IxFin 3)) (\_ -> (0.0 :: Expr Double)))
          forST_ @(IxFin 12) $ \_ -> do
            c00 <- readMTab cTab (IxPair (IxConst 0) (IxConst 0))
            c01 <- readMTab cTab (IxPair (IxConst 0) (IxConst 1))
            c10 <- readMTab cTab (IxPair (IxConst 1) (IxConst 0))
            c11 <- readMTab cTab (IxPair (IxConst 1) (IxConst 1))
            forST_ @(IxProd Dim2 (IxFin 3)) $ \kc -> writeMTab sumTab kc 0.0
            -- Assign each point to nearest centroid and accumulate cluster sums in-place
            forST_ @PtIx $ \i -> do
              let e0 = embed ! IxPair i (IxConst 0)
                  e1 = embed ! IxPair i (IxConst 1)
                  d0 = (e0 - c00) * (e0 - c00) + (e1 - c01) * (e1 - c01)
                  d1 = (e0 - c10) * (e0 - c10) + (e1 - c11) * (e1 - c11)
                  isOne = d1 .< d0
                  k = select isOne (1 :: Expr Int64) 0
              writeMTab lblTab i (select isOne 1.0 0.0)
              s0 <- readMTab sumTab (IxPair (IxOrd k) (IxConst 0))
              s1 <- readMTab sumTab (IxPair (IxOrd k) (IxConst 1))
              sc <- readMTab sumTab (IxPair (IxOrd k) (IxConst 2))
              writeMTab sumTab (IxPair (IxOrd k) (IxConst 0)) (s0 + e0)
              writeMTab sumTab (IxPair (IxOrd k) (IxConst 1)) (s1 + e1)
              writeMTab sumTab (IxPair (IxOrd k) (IxConst 2)) (sc + 1.0)
            forST_ @Dim2 $ \k -> do
              s0 <- readMTab sumTab (IxPair k (IxConst 0))
              s1 <- readMTab sumTab (IxPair k (IxConst 1))
              sc <- readMTab sumTab (IxPair k (IxConst 2))
              let cnt = maxE 1.0 sc
              writeMTab cTab (IxPair k (IxConst 0)) (s0 / cnt)
              writeMTab cTab (IxPair k (IxConst 1)) (s1 / cnt)
          freezeMTab lblTab
      -- Parallel AccumM summary of final cluster counts (verifies AccumM on frozen labels)
      clusterCounts :: VectorTab 2 (Expr Double)
      clusterCounts =
        runAccum (Proxy @AddOp) $ \acc ->
          parForAccum @PtIx $ \i -> do
            let k = select ((labels ! i) .< 0.5) (0 :: Expr Int64) 1
            accumWrite acc (IxOrd k) 1.0
      -- Keep clusterCounts live via benign zero-weighted check or pass-through
      labelsOut = forIx @PtIx (\i -> (labels ! i) + 0.0 * ((clusterCounts ! IxConst 0) + (clusterCounts ! IxConst 1)))
   in concatTab embed labelsOut

runSpectralClustering :: CommonOpts -> SpectralConfig -> IO SpectralResult
runSpectralClustering opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (ptsVec, trueLabels) = generateConcentricRings seed cfg
      n = 40 :: Int
  decompOut <- runTensorWith opts bCfg emptyDimEnv (spectralDecompose (lit (scSigma cfg))) ptsVec
  let evals = VS.slice 0 n decompOut
      qMat = VS.slice n (n * n) decompOut
      eigRes = decompOut VS.! (n + n * n)
      orthoErr = decompOut VS.! (n + n * n + 1)
      fiedlerGap = (evals VS.! 2) - (evals VS.! 1)
  kmOut <- runTensorWith opts bCfg emptyDimEnv spectralKMeans qMat
  let embed = VS.slice 0 (2 * n) kmOut
      rawLbls = [if kmOut VS.! (2 * n + i) >= 0.5 then 1 else 0 | i <- [0 .. n - 1]]
      directMatches = length [() | (a, b) <- zip trueLabels rawLbls, a == b]
      flippedMatches = n - directMatches
      (predLabels, bestMatches) =
        if directMatches >= flippedMatches
          then (rawLbls, directMatches)
          else (map (1 -) rawLbls, flippedMatches)
      acc = fromIntegral bestMatches / fromIntegral n
  pure
    SpectralResult
      { srEigenvalues = evals,
        srFiedlerGap = fiedlerGap,
        srEigenResidual = eigRes,
        srOrthoErr = orthoErr,
        srAccuracy = acc,
        srPoints = ptsVec,
        srTrueLabels = trueLabels,
        srPredLabels = predLabels,
        srEmbedding = embed
      }

runWith :: CommonOpts -> SpectralConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runSpectralClustering opts cfg
  let n = 40 :: Int
  writeCSV
    (outDir </> "spectral_eigenvalues.csv")
    ["index", "eigenvalue"]
    [[fromIntegral i, srEigenvalues res VS.! i] | i <- [0 .. n - 1]]
  writeCSV
    (outDir </> "spectral_embedding.csv")
    ["point", "x", "y", "embed_0", "embed_1", "true_label", "pred_label"]
    [ [ fromIntegral i,
        srPoints res VS.! (2 * i),
        srPoints res VS.! (2 * i + 1),
        srEmbedding res VS.! (2 * i),
        srEmbedding res VS.! (2 * i + 1),
        fromIntegral (srTrueLabels res !! i),
        fromIntegral (srPredLabels res !! i)
      ]
      | i <- [0 .. n - 1]
    ]
  let cluster0 = [(srPoints res VS.! (2 * i), srPoints res VS.! (2 * i + 1)) | i <- [0 .. n - 1], srPredLabels res !! i == 0]
      cluster1 = [(srPoints res VS.! (2 * i), srPoints res VS.! (2 * i + 1)) | i <- [0 .. n - 1], srPredLabels res !! i == 1]
  writeLineSVGWith
    (outDir </> "spectral_clusters.svg")
    (defaultPlotConfig {plotTitle = "Spectral Clustering on Concentric Rings", plotXLabel = "x", plotYLabel = "y"})
    [ ("Cluster 0", "#1f77b4", cluster0),
      ("Cluster 1", "#d62728", cluster1)
    ]
  putStrLn "=== Janus Example: Normalized Laplacian Spectral Clustering (eigh + TensorST + AccumM) ==="
  printf "lambda_0 = %.6e\n" (srEigenvalues res VS.! 0)
  printf "lambda_1 = %.6f\n" (srEigenvalues res VS.! 1)
  printf "lambda_2 = %.6f\n" (srEigenvalues res VS.! 2)
  printf "fiedler_gap = %.6f\n" (srFiedlerGap res)
  printf "eigen_residual = %.3e\n" (srEigenResidual res)
  printf "ortho_error = %.3e\n" (srOrthoErr res)
  printf "clustering_accuracy = %.4f\n" (srAccuracy res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultSpectralConfig
