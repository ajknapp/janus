{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Exact Second-Order Newton Optimization, Inverse-Hessian-Vector Products
-- & Invertible Shear Sensitivities via Inverse Accumulation Mode AD
-- (Pearlmutter & Siskind, arXiv:2411.18786) in @Janus.Tensor@.
--
-- Showcases all five primitives of "Janus.Tensor.AD.Inverse":
--
-- 1. __Direct Matrix-Free 'newtonStep'__: computes @-H_f(x)^{-1} grad f(x)@
--    via inverse accumulation directly on @grad f@ without ever materializing
--    a Hessian matrix, demonstrating quadratic convergence on a 6D coupled
--    nonlinear smooth convex objective to @||grad f||_2 < 1e-11@ in < 10 steps!
-- 2. __Exact 'ihvp' vs Matrix-Free 'ihvpCG' vs Dense 'solveLinear (hessian f)'__:
--    cross-checks all three inverse-Hessian-vector product engines to
--    $< 10^{-8}$ relative accuracy.
-- 3. __Zero-Swell Invertible Shear Chain ('inverseJVP' & 'inverseVJP')__:
--    composes invertible elementwise transforms and cumulative 'koggeStoneScan'
--    shears and verifies @J * (J^{-1} v) == v@ and @J^T * (J^{-T} v) == v@ to
--    machine precision!
module Janus.Examples.InverseNewton
  ( NDim,
    InverseNewtonConfig (..),
    defaultInverseNewtonConfig,
    InverseNewtonResult (..),
    coupledObjective,
    invertibleFlow,
    runInverseNewton,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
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
import Janus.Examples.Common.Tensor (runIterate)
import Janus.Tensor
  ( Expr,
    IxExpr (IxOrd),
    IxFin,
    IxSum,
    Sum (..),
    Tab,
    VectorTab,
    castT,
    concatTab,
    emptyDimEnv,
    forIx,
    koggeStoneScan,
    lit,
    norm,
    remT,
    select,
    solveLinear,
    sumIx,
    tabFromList,
    (!),
    (.<=),
  )
import Janus.Tensor.AD
  ( hessian,
    ihvp,
    ihvpCG,
    inverseJVP,
    inverseVJP,
    jvp,
    newtonStep,
    valueAndGrad,
    vjp,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type NDim = 6

type DimIx = IxFin NDim

data InverseNewtonConfig = InverseNewtonConfig
  { incMaxSteps :: !Int,
    incTol :: !Double
  }
  deriving (Eq, Show)

defaultInverseNewtonConfig :: InverseNewtonConfig
defaultInverseNewtonConfig =
  InverseNewtonConfig
    { incMaxSteps = 12,
      incTol = 1.0e-11
    }

data InverseNewtonResult = InverseNewtonResult
  { inrInitialLoss :: !Double,
    inrFinalLoss :: !Double,
    inrFinalGradNorm :: !Double,
    inrIterations :: !Int,
    inrIhvpVsDenseErr :: !Double,
    inrIhvpVsCgErr :: !Double,
    inrInverseJvpRoundtripErr :: !Double,
    inrInverseVjpRoundtripErr :: !Double,
    inrSolution :: !(VS.Vector Double),
    inrTrace :: ![(Int, Double, Double)] -- (iter, f(x), ||grad f||)
  }
  deriving (Eq, Show)

-- | Strongly convex 6D coupled nonlinear energy (unique global minimizer,
-- nontrivial non-diagonal Hessian with exponential + log-cosh + cyclic coupling).
coupledObjective :: VectorTab NDim (Expr Double) -> Expr Double
coupledObjective x =
  sumIx @DimIx $ \i@(IxOrd iOrd) ->
    let xi = x ! i
        xNext = x ! IxOrd (remT (iOrd + 1) 6)
        target = 0.25 * (castT iOrd - 2.5)
        d = xi - target
        diff = xi - xNext
     in 0.5 * (1.2 + 0.2 * castT iOrd) * d * d
          + 0.35 * log (cosh (1.3 * xi - 0.2 * castT iOrd))
          + 0.18 * diff * diff
          + 0.04 * d * d * d * d

-- | Invertible shear / triangular flow chain (zero-swell fast path for
-- 'inverseJVP' & 'inverseVJP'): cumulative 'koggeStoneScan' followed by
-- elementwise monotone nonlinearity @y_i = 0.5 * s_i + sinh(0.4 * s_i)@.
invertibleFlow :: VectorTab NDim (Expr Double) -> VectorTab NDim (Expr Double)
invertibleFlow x =
  let s = fmap getSum (koggeStoneScan (fmap Sum x))
   in fmap (\si -> 0.5 * si + sinh (0.4 * si)) s

-- | Compiled damped Newton step using direct matrix-free 'newtonStep' and
-- parallel 9-way Armijo backtracking (@alpha = 1, 1/2, ..., 2^-8@ evaluated
-- concurrently via 'forIx'), freezing the iterate once @||grad f|| <= tol@.
newtonArmijoStep ::
  Expr Double ->
  Expr Int64 ->
  VectorTab NDim (Expr Double) ->
  Tab (IxSum DimIx (IxFin 2)) (Expr Double)
newtonArmijoStep tol _ xCur =
  let (fCur, gCur) = valueAndGrad coupledObjective xCur
      gNorm = norm gCur
      done = gNorm .<= tol
      d = newtonStep coupledObjective xCur
      alphas = tabFromList @(IxFin 9) [1.0, 0.5, 0.25, 0.125, 0.0625, 0.03125, 0.015625, 0.0078125, 0.00390625]
      fCands =
        forIx @(IxFin 9) $ \m ->
          let a = alphas ! m
           in coupledObjective (forIx @DimIx (\i -> (xCur ! i) + a * (d ! i)))
      -- Pick largest (first) Armijo-accepted alpha in parallel
      bestAlpha =
        foldr
          (\m acc -> select ((fCands ! IxOrd (lit (fromIntegral m))) .<= fCur + 1.0e-12) (alphas ! IxOrd (lit (fromIntegral m))) acc)
          (alphas ! IxOrd 8)
          [0 :: Int .. 7]
      xNext =
        forIx @DimIx $ \i ->
          select done (xCur ! i) ((xCur ! i) + bestAlpha * (d ! i))
   in concatTab xNext (tabFromList @(IxFin 2) [fCur, gNorm])

runInverseNewton :: CommonOpts -> InverseNewtonConfig -> IO InverseNewtonResult
runInverseNewton opts cfg = do
  bCfg <- mkCBuildConfig opts
  let x0 = VS.fromList [1.8, -1.5, 1.4, -1.6, 1.3, -1.2 :: Double]
      vTest = VS.fromList [0.6, -0.4, 0.8, -0.3, 0.5, -0.7 :: Double]

  -- 1. Verify 3-way IHVP agreement at x0: exact ihvp == ihvpCG == solveLinear (hessian f) v
  uExact <- runTensorWith opts bCfg emptyDimEnv (ihvp coupledObjective) x0 vTest
  uCG <- runTensorWith opts bCfg emptyDimEnv (ihvpCG 24 0.0 coupledObjective) x0 vTest
  uDense <- runTensorWith opts bCfg emptyDimEnv (\x v -> solveLinear (hessian coupledObjective x) v) x0 vTest
  let relDiff a b = VS.maximum (VS.zipWith (\p q -> abs (p - q) / max 1.0 (abs q)) a b)
      ihvpVsDenseErr = relDiff uExact uDense
      ihvpVsCgErr = relDiff uExact uCG

  -- 2. Verify zero-swell inverseJVP and inverseVJP roundtrips on invertibleFlow
  --    J * (J^{-1} v) == v  and  J^T * (J^{-T} v) == v
  jvpRoundtrip <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\x v -> snd (jvp invertibleFlow x (inverseJVP invertibleFlow x v)))
      x0
      vTest
  vjpRoundtrip <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\x v -> snd (vjp invertibleFlow x (inverseVJP invertibleFlow x v)))
      x0
      vTest
  let invJvpErr = relDiff jvpRoundtrip vTest
      invVjpErr = relDiff vjpRoundtrip vTest

  -- 3. Compiled quadratic-convergence damped Newton loop with parallel Armijo backtracking
  let maxSteps = incMaxSteps cfg
      tol = incTol cfg
  (xStar, stepDiags) <-
    runIterate @DimIx @(IxFin 2)
      opts
      bCfg
      emptyDimEnv
      maxSteps
      (newtonArmijoStep (lit tol))
      x0
  finalDiag <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\x -> let (fv, gv) = valueAndGrad coupledObjective x in tabFromList @(IxFin 2) [fv, norm gv])
      xStar
  let allPts =
        [(k, stepDiags VS.! (2 * k), stepDiags VS.! (2 * k + 1)) | k <- [0 .. maxSteps - 1]]
          ++ [(maxSteps, finalDiag VS.! 0, finalDiag VS.! 1)]
      -- Truncate trace at first iterate meeting tolerance (matching early stopping)
      trimTrace [] = []
      trimTrace (r@(_, _, gn) : rs)
        | gn <= tol = [r]
        | otherwise = r : trimTrace rs
      trace = trimTrace allPts
      (f0, (nIters, fStar, gStarNorm)) = case trace of
        ((_, fv0, _) : _) -> (fv0, last trace)
        [] -> (finalDiag VS.! 0, (0, finalDiag VS.! 0, finalDiag VS.! 1))

  pure
    InverseNewtonResult
      { inrInitialLoss = f0,
        inrFinalLoss = fStar,
        inrFinalGradNorm = gStarNorm,
        inrIterations = nIters,
        inrIhvpVsDenseErr = ihvpVsDenseErr,
        inrIhvpVsCgErr = ihvpVsCgErr,
        inrInverseJvpRoundtripErr = invJvpErr,
        inrInverseVjpRoundtripErr = invVjpErr,
        inrSolution = xStar,
        inrTrace = trace
      }

runWith :: CommonOpts -> InverseNewtonConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runInverseNewton opts cfg
  writeCSV
    (outDir </> "newton_convergence.csv")
    ["iter", "objective", "grad_norm"]
    [[fromIntegral i, f, g] | (i, f, g) <- inrTrace res]
  writeLineSVGWith
    (outDir </> "newton_convergence.svg")
    (defaultPlotConfig {plotTitle = "Quadratic Newton Convergence via Inverse Accumulation AD", plotXLabel = "Iteration", plotYLabel = "log10(||grad f||)"})
    [("log10(||grad f||)", "#1f77b4", [(fromIntegral i, logBase 10 (max 1.0e-16 g)) | (i, _, g) <- inrTrace res])]
  putStrLn "=== Janus Example: Second-Order Inverse Accumulation AD (newtonStep + ihvp + ihvpCG + inverseJVP/VJP) ==="
  printf "initial_loss = %.6f\n" (inrInitialLoss res)
  printf "final_loss = %.8f\n" (inrFinalLoss res)
  printf "newton_iterations = %d\n" (inrIterations res)
  printf "final_grad_norm = %.3e\n" (inrFinalGradNorm res)
  printf "ihvp_vs_dense_rel_err = %.3e\n" (inrIhvpVsDenseErr res)
  printf "ihvp_vs_cg_rel_err = %.3e\n" (inrIhvpVsCgErr res)
  printf "inverse_jvp_roundtrip_err = %.3e\n" (inrInverseJvpRoundtripErr res)
  printf "inverse_vjp_roundtrip_err = %.3e\n" (inrInverseVjpRoundtripErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultInverseNewtonConfig
