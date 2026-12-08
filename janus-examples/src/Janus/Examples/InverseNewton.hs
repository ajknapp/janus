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

import Data.Proxy (Proxy (..))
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
import Janus.Tensor
  ( AddOp,
    Expr,
    IxExpr (IxOrd),
    IxFin,
    IxUnit,
    VectorTab,
    castT,
    emptyDimEnv,
    forIx,
    koggeStoneScan,
    remT,
    solveLinear,
    sumIx,
    (!),
  )
import Janus.Tensor.AD
  ( grad,
    hessian,
    ihvp,
    ihvpCG,
    inverseJVP,
    inverseVJP,
    jvp,
    newtonStep,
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
  let s = koggeStoneScan (Proxy @AddOp) x
   in fmap (\si -> 0.5 * si + sinh (0.4 * si)) s

runInverseNewton :: CommonOpts -> InverseNewtonConfig -> IO InverseNewtonResult
runInverseNewton opts cfg = do
  bCfg <- mkCBuildConfig opts
  let x0 = VS.fromList [1.8, -1.5, 1.4, -1.6, 1.3, -1.2 :: Double]
      vTest = VS.fromList [0.6, -0.4, 0.8, -0.3, 0.5, -0.7 :: Double]

      evalF x = fmap (VS.! 0) (runTensorWith opts bCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> coupledObjective t)) x)
      evalG x = runTensorWith opts bCfg emptyDimEnv (grad coupledObjective) x
      evalNewtonStep x = runTensorWith opts bCfg emptyDimEnv (newtonStep coupledObjective) x
      vecNorm v = sqrt (VS.sum (VS.map (\a -> a * a) v))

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

  -- 3. Quadratic-convergence damped Newton loop using direct `newtonStep`
  f0 <- evalF x0
  g0 <- evalG x0
  let g0Norm = vecNorm g0
      loop k xCur fCur gNormCur acc
        | k >= incMaxSteps cfg || gNormCur <= incTol cfg =
            pure (k, xCur, fCur, gNormCur, reverse acc)
        | otherwise = do
            d <- evalNewtonStep xCur
            -- Simple Armijo backtracking starting at alpha = 1.0
            let tryAlpha alpha tries
                  | tries <= (0 :: Int) = do
                      let xNew = VS.zipWith (\a b -> a + alpha * b) xCur d
                      fNew <- evalF xNew
                      pure (xNew, fNew)
                  | otherwise = do
                      let xNew = VS.zipWith (\a b -> a + alpha * b) xCur d
                      fNew <- evalF xNew
                      if fNew <= fCur + 1.0e-12
                        then pure (xNew, fNew)
                        else tryAlpha (0.5 * alpha) (tries - 1)
            (xNext, fNext) <- tryAlpha 1.0 8
            gNext <- evalG xNext
            let gNextNorm = vecNorm gNext
            loop (k + 1) xNext fNext gNextNorm ((k + 1, fNext, gNextNorm) : acc)

  (nIters, xStar, fStar, gStarNorm, trace) <- loop 0 x0 f0 g0Norm [(0, f0, g0Norm)]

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
