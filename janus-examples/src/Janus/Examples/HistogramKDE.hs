{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Parallel 2D Cloud-in-Cell Particle Deposition, Max-Velocity Scatter &
-- Differentiable Kernel Density Bandwidth Selection in @Janus.Tensor@.
--
-- Showcases order-independent parallel scatter-accumulate primitives
-- ('AccumM', 'parForAccum', 'scatterAdd', 'scatter' with 'MaxT'), in-kernel
-- stateless PRNG ('Janus.Examples.Common.PRNG'), and reverse-mode 'grad':
--
-- 1. __In-Kernel 3-Component Gaussian Mixture Sampling__: draws @N = 2048@
--    2D particle positions and speeds identically on @IO@, @C@, and @CUDA@
--    via 'randNormal01'.
-- 2. __Exact Mass-Conserving Bilinear Cloud-in-Cell (CIC) Deposition__:
--    deposits all 2048 particles onto a @32 x 32@ density grid using BOTH
--    'runAccumAdd' ('parForAccum') AND 'scatterAdd', verifying exact mass
--    conservation @|sum rho_ij - N| < 1e-10@ and exact parity between the two!
-- 3. __Commutative-Monoid Peak Envelope Scatter ('scatter' with 'MaxT')__:
--    tracks per-cell peak particle speed in parallel.
-- 4. __Differentiable Leave-One-Out KDE Bandwidth Optimization__: maximizes
--    exact leave-one-out Gaussian KDE log-likelihood w.r.t. @log h@ via 'grad'.
module Janus.Examples.HistogramKDE
  ( NParticles,
    GridN,
    KDEConfig (..),
    defaultKDEConfig,
    KDEResult (..),
    sampleParticlesKernel,
    cicDepositAccum,
    cicDepositScatter,
    peakSpeedScatter,
    kdeLOONegLogLik,
    runHistogramKDE,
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
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (clampE, runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    MaxT (..),
    Sum (..),
    Tab,
    VectorTab,
    accumWrite,
    castT,
    concatTab,
    emptyDimEnv,
    floorT,
    forIx,
    ixOrd,
    lit,
    logSumExpIx,
    parForAccum,
    remT,
    runAccumAdd,
    scatter,
    scatterAdd,
    select,
    sumIx,
    tabFromList,
    (!),
    (.<),
    (.==),
  )
import Janus.Tensor.AD (valueAndGrad)
import System.FilePath ((</>))
import Text.Printf (printf)

type NParticles = 1024

type GridN = 32

type NKDE = 64

type PartIx = IxFin NParticles

type GridIx = IxProd (IxFin GridN) (IxFin GridN)

type KDEIx = IxFin NKDE

-- Precomputed pairwise squared distance matrix [64, 64] = 4,096 elements
type KDECtx = IxProd KDEIx KDEIx

type KDEState = IxFin 1

type KDEDiag = IxFin 2

data KDEConfig = KDEConfig
  { kdeSteps :: !Int,
    kdeLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultKDEConfig :: KDEConfig
defaultKDEConfig =
  KDEConfig
    { kdeSteps = 25,
      kdeLearningRate = 0.15
    }

data KDEResult = KDEResult
  { kdrTotalMassAccum :: !Double,
    kdrMassConservationErr :: !Double,
    kdrAccumVsScatterErr :: !Double,
    kdrPeakSpeedMax :: !Double,
    kdrInitialBandwidth :: !Double,
    kdrOptimalBandwidth :: !Double,
    kdrInitialLOONLL :: !Double,
    kdrFinalLOONLL :: !Double,
    kdrAdGradErr :: !Double,
    kdrDensityGrid :: !(VS.Vector Double), -- 32x32
    kdrBandwidthTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | In-kernel deterministic 3-mode Gaussian mixture sampler returning @[N, 3]@
-- = @[x in (0,1), y in (0,1), speed > 0]@, drawing each PRNG coordinate once
-- per particle (eliminating 3x redundant Box-Muller draws!).
sampleParticlesKernel :: Expr Word64 -> MatrixTab NParticles 3 (Expr Double)
sampleParticlesKernel seed =
  let kx = randSplitKey seed (lit 11)
      ky = randSplitKey seed (lit 23)
      kv = randSplitKey seed (lit 37)
      xs =
        forIx @PartIx $ \(IxOrd i) ->
          let mode = remT i 3
              cx = select (mode .== 0) 0.28 (select (mode .== 1) 0.72 0.50)
              sig = select (mode .== 0) 0.085 (select (mode .== 1) 0.075 0.090)
           in clampE 0.02 0.98 (cx + sig * randNormal01 kx (castT i))
      ys =
        forIx @PartIx $ \(IxOrd i) ->
          let mode = remT i 3
              cy = select (mode .== 0) 0.34 (select (mode .== 1) 0.38 0.74)
              sig = select (mode .== 0) 0.085 (select (mode .== 1) 0.075 0.090)
           in clampE 0.02 0.98 (cy + sig * randNormal01 ky (castT i))
      spds =
        forIx @PartIx $ \(IxOrd i) ->
          abs (1.0 + 0.4 * randNormal01 kv (castT i))
   in forIx @(IxProd PartIx (IxFin 3)) $ \(IxPair p (IxOrd col)) ->
        select (col .== 0) (xs ! p) (select (col .== 1) (ys ! p) (spds ! p))

-- | 2D bilinear Cloud-in-Cell mass deposition using parallel 'AccumM' ('parForAccum').
cicDepositAccum :: MatrixTab NParticles 3 (Expr Double) -> MatrixTab GridN GridN (Expr Double)
cicDepositAccum parts =
  runAccumAdd $ \acc ->
    parForAccum @PartIx $ \p -> do
      let gx = (parts ! IxPair p (IxConst 0)) * 31.0
          gy = (parts ! IxPair p (IxConst 1)) * 31.0
          fx = floorT gx
          fy = floorT gy
          ix0 = castT (floorT gx) :: Expr Int64
          iy0 = castT (floorT gy) :: Expr Int64
          ix1 = select (ix0 .< 31) (ix0 + 1) 31
          iy1 = select (iy0 .< 31) (iy0 + 1) 31
          wx = gx - fx
          wy = gy - fy
      accumWrite acc (IxPair (IxOrd iy0) (IxOrd ix0)) (Sum ((1.0 - wx) * (1.0 - wy)))
      accumWrite acc (IxPair (IxOrd iy0) (IxOrd ix1)) (Sum (wx * (1.0 - wy)))
      accumWrite acc (IxPair (IxOrd iy1) (IxOrd ix0)) (Sum ((1.0 - wx) * wy))
      accumWrite acc (IxPair (IxOrd iy1) (IxOrd ix1)) (Sum (wx * wy))

-- | Equivalent bilinear CIC deposition via 'scatterAdd' (4 corner contributions
-- packed over @4 * NParticles@), verifying exact parity with 'parForAccum'.
cicDepositScatter :: MatrixTab NParticles 3 (Expr Double) -> MatrixTab GridN GridN (Expr Double)
cicDepositScatter parts =
  let cornerIxs (IxPair p (IxOrd corner)) =
        let gx = (parts ! IxPair p (IxConst 0)) * 31.0
            gy = (parts ! IxPair p (IxConst 1)) * 31.0
            ix0 = castT (floorT gx) :: Expr Int64
            iy0 = castT (floorT gy) :: Expr Int64
            ix1 = select (ix0 .< 31) (ix0 + 1) 31
            iy1 = select (iy0 .< 31) (iy0 + 1) 31
            ixC = select (corner .== 0) ix0 (select (corner .== 1) ix1 (select (corner .== 2) ix0 ix1))
            iyC = select (corner .== 0) iy0 (select (corner .== 1) iy0 (select (corner .== 2) iy1 iy1))
         in IxPair (IxOrd iyC) (IxOrd ixC)
      cornerWeights (IxPair p (IxOrd corner)) =
        let gx = (parts ! IxPair p (IxConst 0)) * 31.0
            gy = (parts ! IxPair p (IxConst 1)) * 31.0
            wx = gx - floorT gx
            wy = gy - floorT gy
         in select
              (corner .== 0)
              ((1.0 - wx) * (1.0 - wy))
              ( select
                  (corner .== 1)
                  (wx * (1.0 - wy))
                  (select (corner .== 2) ((1.0 - wx) * wy) (wx * wy))
              )
   in scatterAdd @GridIx @(IxProd PartIx (IxFin 4)) cornerIxs cornerWeights

-- | Per-cell peak particle speed using commutative-monoid 'scatter' with 'MaxT'.
peakSpeedScatter :: MatrixTab NParticles 3 (Expr Double) -> MatrixTab GridN GridN (Expr Double)
peakSpeedScatter parts =
  let cellIxs :: IxExpr PartIx -> IxExpr GridIx
      cellIxs p =
        let ix = castT (floorT ((parts ! IxPair p (IxConst 0)) * 31.0)) :: Expr Int64
            iy = castT (floorT ((parts ! IxPair p (IxConst 1)) * 31.0)) :: Expr Int64
         in IxPair (IxOrd iy) (IxOrd ix)
      speeds :: IxExpr PartIx -> MaxT (Expr Double)
      speeds p = MaxT (parts ! IxPair p (IxConst 2))
   in fmap getMaxT (scatter cellIxs speeds)

-- | Exact leave-one-out 2D Gaussian KDE negative log-likelihood on @NKDE = 64@
-- points as a differentiable function of @[log h]@.
kdeLOONegLogLik :: MatrixTab NKDE 2 (Expr Double) -> VectorTab 1 (Expr Double) -> Expr Double
kdeLOONegLogLik pts logHVec =
  let logH = logHVec ! IxConst 0
      h = exp logH
      inv2h2 = 1.0 / (2.0 * h * h)
      logNorm = lit (log (63.0 * 2.0 * pi)) + 2.0 * logH
      totalLL =
        sumIx @KDEIx $ \i ->
          let xi = pts ! IxPair i (IxConst 0)
              yi = pts ! IxPair i (IxConst 1)
              lse =
                logSumExpIx @KDEIx $ \j ->
                  let dx = xi - (pts ! IxPair j (IxConst 0))
                      dy = yi - (pts ! IxPair j (IxConst 1))
                   in select (ixOrd i .== ixOrd j) (-1.0e9) (-(dx * dx + dy * dy) * inv2h2)
           in lse - logNorm
   in negate (totalLL / 64.0)

-- | Precompute @64 x 64 = 4,096@ pairwise squared distances once in parallel.
kdeDistSqMatrix :: MatrixTab NKDE 2 (Expr Double) -> MatrixTab NKDE NKDE (Expr Double)
kdeDistSqMatrix pts =
  forIx @KDECtx $ \(IxPair i j) ->
    let dx = (pts ! IxPair i (IxConst 0)) - (pts ! IxPair j (IxConst 0))
        dy = (pts ! IxPair i (IxConst 1)) - (pts ! IxPair j (IxConst 1))
     in dx * dx + dy * dy

-- | Leave-one-out 2D Gaussian KDE negative log-likelihood reusing precomputed
-- @[64, 64]@ squared distances.
kdeLOONegLogLikDist :: MatrixTab NKDE NKDE (Expr Double) -> VectorTab 1 (Expr Double) -> Expr Double
kdeLOONegLogLikDist distSq logHVec =
  let logH = logHVec ! IxConst 0
      h = exp logH
      inv2h2 = 1.0 / (2.0 * h * h)
      logNorm = lit (log (63.0 * 2.0 * pi)) + 2.0 * logH
      totalLL =
        sumIx @KDEIx $ \i ->
          let lse =
                logSumExpIx @KDEIx $ \j ->
                  select (ixOrd i .== ixOrd j) (-1.0e9) (negate (distSq ! IxPair i j) * inv2h2)
           in lse - logNorm
   in negate (totalLL / 64.0)

kdeGDStep ::
  Expr Double ->
  Expr Int64 ->
  Tab KDECtx (Expr Double) ->
  Tab KDEState (Expr Double) ->
  Tab (IxSum KDEState KDEDiag) (Expr Double)
kdeGDStep lr _ distSq st =
  let (nll, gVec) = valueAndGrad (kdeLOONegLogLikDist distSq) st
      lh = st ! IxConst 0
      step = clampE (-0.3) 0.3 (negate (lr * (gVec ! IxConst 0)))
      nextLH = clampE (-4.5) 0.0 (lh + step)
   in concatTab (tabFromList @KDEState [nextLH]) (tabFromList @KDEDiag [exp lh, nll])

runHistogramKDE :: CommonOpts -> KDEConfig -> IO KDEResult
runHistogramKDE opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)

  parts <- runTensorWith opts bCfg emptyDimEnv sampleParticlesKernel seed
  rhoAccum <- runTensorWith opts bCfg emptyDimEnv cicDepositAccum parts
  rhoScatter <- runTensorWith opts bCfg emptyDimEnv cicDepositScatter parts
  peakGrid <- runTensorWith opts bCfg emptyDimEnv peakSpeedScatter parts

  let totalMass = VS.sum rhoAccum
      massErr = abs (totalMass - 1024.0)
      accumVsScatterErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) rhoAccum rhoScatter)
      peakMax = VS.maximum peakGrid

      -- First 64 (x, y) pairs -> precompute 64x64 squared distance matrix once in parallel!
      kdePts =
        VS.generate (64 * 2) $ \idx ->
          let p = idx `div` 2
              c = idx `mod` 2
           in parts VS.! (3 * p + c)
      lh0 = log 0.28 -- intentionally over-smoothed initial bandwidth
      eps = 1.0e-6

  distSq <- runTensorWith opts bCfg emptyDimEnv kdeDistSqMatrix kdePts
  -- Batch initial NLL, AD grad, and central FD probe into ONE launch
  probeOut <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      ( \dM v ->
          let (n0, gV) = valueAndGrad (kdeLOONegLogLikDist dM) v
              lh = v ! IxConst 0
              fp = kdeLOONegLogLikDist dM (tabFromList @(IxFin 1) [lh + lit eps])
              fm = kdeLOONegLogLikDist dM (tabFromList @(IxFin 1) [lh - lit eps])
           in tabFromList @(IxFin 4) [n0, gV ! IxConst 0, fp, fm]
      )
      distSq
      (VS.singleton lh0)
  let nll0 = probeOut VS.! 0
      g0 = probeOut VS.! 1
      fp = probeOut VS.! 2
      fm = probeOut VS.! 3
      fdG = (fp - fm) / (2.0 * eps)
      adErr = abs (g0 - fdG) / max 1.0 (abs fdG)

  -- Compiled gradient descent on 1D log-bandwidth reusing precomputed 64x64 distSq
  (finalSt, diags) <-
    runIterateWithCtx @KDECtx @KDEState @KDEDiag
      opts
      bCfg
      emptyDimEnv
      (kdeSteps cfg)
      (kdeGDStep (lit (kdeLearningRate cfg)))
      distSq
      (VS.singleton lh0)

  let finalLH = finalSt VS.! 0
  finalNLL <- fmap (VS.! 0) (runTensorWith opts bCfg emptyDimEnv (\dM v -> forIx @IxUnit (\_ -> kdeLOONegLogLikDist dM v)) distSq (VS.singleton finalLH))
  let trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. kdeSteps cfg - 1]]
          ++ [(kdeSteps cfg, exp finalLH, finalNLL)]

  pure
    KDEResult
      { kdrTotalMassAccum = totalMass,
        kdrMassConservationErr = massErr,
        kdrAccumVsScatterErr = accumVsScatterErr,
        kdrPeakSpeedMax = peakMax,
        kdrInitialBandwidth = exp lh0,
        kdrOptimalBandwidth = exp finalLH,
        kdrInitialLOONLL = nll0,
        kdrFinalLOONLL = finalNLL,
        kdrAdGradErr = adErr,
        kdrDensityGrid = rhoAccum,
        kdrBandwidthTrace = trace
      }

runWith :: CommonOpts -> KDEConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runHistogramKDE opts cfg
  let maxD = max 1.0e-12 (VS.maximum (kdrDensityGrid res))
  writePNGViridis (outDir </> "kde_density.png") 32 32 (VS.map (/ maxD) (kdrDensityGrid res))
  writeCSV
    (outDir </> "kde_bandwidth.csv")
    ["iter", "bandwidth_h", "loo_nll"]
    [[fromIntegral i, h, l] | (i, h, l) <- kdrBandwidthTrace res]
  writeLineSVGWith
    (outDir </> "kde_bandwidth.svg")
    (defaultPlotConfig {plotTitle = "Differentiable Leave-One-Out KDE Bandwidth Selection", plotXLabel = "Iteration", plotYLabel = "LOO Negative Log-Likelihood"})
    [("LOO NLL", "#1f77b4", [(fromIntegral i, l) | (i, _, l) <- kdrBandwidthTrace res])]
  putStrLn "=== Janus Example: 2D Cloud-in-Cell Scatter & Differentiable KDE (AccumM + scatterAdd + scatter MaxT + AD) ==="
  printf "total_deposited_mass = %.6f (exact = 1024.0)\n" (kdrTotalMassAccum res)
  printf "mass_conservation_err = %.3e\n" (kdrMassConservationErr res)
  printf "accum_vs_scatter_err = %.3e\n" (kdrAccumVsScatterErr res)
  printf "peak_speed_max = %.4f\n" (kdrPeakSpeedMax res)
  printf "initial_bandwidth = %.4f (loo_nll = %.6f)\n" (kdrInitialBandwidth res) (kdrInitialLOONLL res)
  printf "optimal_bandwidth = %.4f (loo_nll = %.6f)\n" (kdrOptimalBandwidth res) (kdrFinalLOONLL res)
  printf "kde_ad_grad_rel_err = %.3e\n" (kdrAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultKDEConfig
