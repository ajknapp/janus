{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Normalized Graph Laplacian Spectral Clustering in purely functional
-- @Janus.Tensor@.
--
-- Showcases symmetric eigendecomposition ('eigh'), structured matrix
-- construction, and single-pass HKD 'JanusStruct' monoid Lloyd k-means
-- ('foldMapIx'):
--
-- 1. Constructs a Gaussian affinity matrix @W@ on a nonlinearly separable
--    concentric two-rings point cloud (@N = 40@ points, @K = 2@ rings).
-- 2. Forms the symmetric normalized Laplacian @L_sym = I - D^{-1/2} W D^{-1/2}@
--    and computes its full eigendecomposition via 'eigh'.
-- 3. Verifies exact eigen-residual @||L_sym Q - Q Lambda||_F@ and
--    orthonormality @||Q^T Q - I||_F@.
-- 4. Runs compiled purely functional k-means over the row-normalized bottom-2
--    spectral embedding via 'foldMapIx' to achieve near-perfect ring separation.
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

import Data.Functor.Identity (Identity)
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
    IxExpr (IxConst, IxInL, IxInR, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    JanusStruct,
    MatrixTab,
    Tab,
    VectorTab,
    argmaxIx,
    argminIx,
    concatTab,
    contract,
    eigh,
    emptyDimEnv,
    eyeTab,
    foldMapIx,
    forIx,
    fromStorageExpr,
    ind,
    iterateStepsWithCtx,
    ixOrd,
    letTab,
    lit,
    matmul,
    select,
    sumIx,
    sumOver,
    tabFromList,
    toStorageExpr,
    transposeTab,
    (!),
    (.<),
    (.<=),
    (.==),
    (:&:) (..),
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
      deg = fmap (maxE 1.0e-12) (contract $ \i -> sumOver $ \j -> ind wMat i j)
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
      qLam = forIx @(IxProd PtIx PtIx) (\(IxPair i j) -> (q ! IxPair i j) * (w ! j))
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

-- | Single-pass HKD 'JanusStruct' monoid accumulating both 2D cluster sums and
-- counts in one fused parallel 'foldMapIx' reduction per Lloyd iteration.
data KMeansAcc f = KMeansAcc
  { kmaS0x :: !(f Double),
    kmaS0y :: !(f Double),
    kmaC0 :: !(f Double),
    kmaS1x :: !(f Double),
    kmaS1y :: !(f Double),
    kmaC1 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (KMeansAcc Identity)

deriving stock instance Show (KMeansAcc Identity)

instance JanusStruct KMeansAcc

instance Semigroup (KMeansAcc Expr) where
  a <> b =
    KMeansAcc
      { kmaS0x = kmaS0x a + kmaS0x b,
        kmaS0y = kmaS0y a + kmaS0y b,
        kmaC0 = kmaC0 a + kmaC0 b,
        kmaS1x = kmaS1x a + kmaS1x b,
        kmaS1y = kmaS1y a + kmaS1y b,
        kmaC1 = kmaC1 a + kmaC1 b
      }

instance Monoid (KMeansAcc Expr) where
  mempty = KMeansAcc 0.0 0.0 0.0 0.0 0.0 0.0

-- | Row-normalized 2D spectral embedding from the bottom-2 eigenvectors of @L_sym@,
-- clustered via 12 purely functional Lloyd k-means iterations ('foldMapIx').
spectralKMeans ::
  MatrixTab NPoints NPoints (Expr Double) ->
  Tab (IxSum (IxProd PtIx Dim2) PtIx) (Expr Double)
spectralKMeans qMat =
  let -- Extract bottom-2 eigenvectors (columns 0 and 1, since eigh returns ascending order)
      embed =
        letTab $
          forIx @(IxProd PtIx Dim2) $ \(IxPair i c) ->
            let v0 = qMat ! IxPair i (IxConst 0)
                v1 = qMat ! IxPair i (IxConst 1)
                nrm = sqrt (maxE 1.0e-18 (v0 * v0 + v1 * v1))
                val = select (ixOrd c .== 0) v0 v1
             in val / nrm
      -- Initialize centroids using parallel argminIx / argmaxIx on Fiedler coordinate (col 1)
      minFiedlerIx = IxOrd @PtIx (argminIx @PtIx (\i -> embed ! IxPair i (IxConst 1)))
      maxFiedlerIx = IxOrd @PtIx (argmaxIx @PtIx (\i -> embed ! IxPair i (IxConst 1)))
      initCentroids :: VectorTab 4 (Expr Double)
      initCentroids =
        letTab $
          tabFromList @(IxFin 4)
            [ embed ! IxPair minFiedlerIx (IxConst 0),
              embed ! IxPair minFiedlerIx (IxConst 1),
              embed ! IxPair maxFiedlerIx (IxConst 0),
              embed ! IxPair maxFiedlerIx (IxConst 1)
            ]
      lloydStep :: MatrixTab NPoints 2 (Expr Double) -> VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      lloydStep emb cs =
        let c00 = cs ! IxConst 0
            c01 = cs ! IxConst 1
            c10 = cs ! IxConst 2
            c11 = cs ! IxConst 3
            statsTab =
              letTab $
                forIx @IxUnit $ \_ ->
                  toStorageExpr $
                    foldMapIx @PtIx $ \i ->
                      let e0 = emb ! IxPair i (IxConst 0)
                          e1 = emb ! IxPair i (IxConst 1)
                          d0 = (e0 - c00) * (e0 - c00) + (e1 - c01) * (e1 - c01)
                          d1 = (e0 - c10) * (e0 - c10) + (e1 - c11) * (e1 - c11)
                          is0 = d0 .<= d1
                       in KMeansAcc
                            { kmaS0x = select is0 e0 0.0,
                              kmaS0y = select is0 e1 0.0,
                              kmaC0 = select is0 1.0 0.0,
                              kmaS1x = select is0 0.0 e0,
                              kmaS1y = select is0 0.0 e1,
                              kmaC1 = select is0 0.0 1.0
                            }
            stats = fromStorageExpr (statsTab ! IxUnit)
            cnt0 = maxE 1.0 (kmaC0 stats)
            cnt1 = maxE 1.0 (kmaC1 stats)
         in letTab $
              tabFromList @(IxFin 4)
                [ kmaS0x stats / cnt0,
                  kmaS0y stats / cnt0,
                  kmaS1x stats / cnt1,
                  kmaS1y stats / cnt1
                ]
      (finalCs, _) =
        iterateStepsWithCtx @(IxFin 12)
          (\_ emb cs -> concatTab (lloydStep emb cs) (forIx @IxUnit (const 0.0)))
          embed
          initCentroids
      labelsOut =
        forIx @PtIx $ \i ->
          let e0 = embed ! IxPair i (IxConst 0)
              e1 = embed ! IxPair i (IxConst 1)
              d0 = (e0 - (finalCs ! IxConst 0)) * (e0 - (finalCs ! IxConst 0)) + (e1 - (finalCs ! IxConst 1)) * (e1 - (finalCs ! IxConst 1))
              d1 = (e0 - (finalCs ! IxConst 2)) * (e0 - (finalCs ! IxConst 2)) + (e1 - (finalCs ! IxConst 3)) * (e1 - (finalCs ! IxConst 3))
           in select (d1 .< d0) 1.0 0.0
   in concatTab embed labelsOut

runSpectralClustering :: CommonOpts -> SpectralConfig -> IO SpectralResult
runSpectralClustering opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (ptsVec, trueLabels) = generateConcentricRings seed cfg
      n = 40 :: Int
  decompOut :&: kmOut <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \pts ->
          let dec = spectralDecompose (lit (scSigma cfg)) pts
              qTab = forIx @(IxProd PtIx PtIx) (\ij -> dec ! IxInL (IxInR ij))
           in dec :&: spectralKMeans qTab
      )
      ptsVec
  let evals = VS.slice 0 n decompOut
      eigRes = decompOut VS.! (n + n * n)
      orthoErr = decompOut VS.! (n + n * n + 1)
      fiedlerGap = (evals VS.! 2) - (evals VS.! 1)
      embed = VS.slice 0 (2 * n) kmOut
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
