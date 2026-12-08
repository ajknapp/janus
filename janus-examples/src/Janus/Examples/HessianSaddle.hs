{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hessian Spectral Curvature Analysis & Transition-State Saddle-Point Search
-- on the 2D Müller-Brown Chemical Potential Energy Surface in @Janus.Tensor@.
--
-- Showcases higher-order automatic differentiation ('hessian', 'hessianDiag',
-- 'hvp', 'vhp', 'hvpRevOverRev') combined with symmetric eigendecomposition
-- ('eigh'):
--
-- 1. __4-Way Higher-Order HVP Parity__: verifies that forward-over-reverse
--    'hvp', reverse-over-forward 'vhp', reverse-over-reverse 'hvpRevOverRev',
--    and explicit @hessian * v@ all agree to machine precision ($< 10^{-10}$).
-- 2. __Local Minimum Location (Morse Index 0)__: damped trust-region Newton
--    minimization using exact 'grad' + 'hessian' + 'eigh', converging to the
--    deep global Müller-Brown minimum (@(-0.558, 1.442)@, @lambda_1, lambda_2 > 0@).
-- 3. __First-Order Transition-State Saddle Location (Morse Index 1)__:
--    eigenvector-following (P-RFO) step that ascends along the lowest Hessian
--    eigenmode and descends along the orthogonal mode, converging to the
--    exact chemical reaction barrier (@(-0.822, 0.624)@, @lambda_1 < 0 < lambda_2@).
module Janus.Examples.HessianSaddle
  ( HessianSaddleConfig (..),
    defaultHessianSaddleConfig,
    CriticalPoint (..),
    HessianSaddleResult (..),
    mullerBrownPotential,
    mullerBrownGrid,
    runHessianSaddle,
    runWith,
    run,
  )
where

import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    VectorTab,
    castT,
    concatTab,
    eigh,
    emptyDimEnv,
    forIx,
    lit,
    tabFromList,
    (!),
  )
import Janus.Tensor.AD
  ( grad,
    hessian,
    hessianDiag,
    hvp,
    hvpRevOverRev,
    vhp,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type Ix2 = IxFin 2

data HessianSaddleConfig = HessianSaddleConfig
  { hscMaxIters :: !Int,
    hscStepCap :: !Double
  }
  deriving (Eq, Show)

defaultHessianSaddleConfig :: HessianSaddleConfig
defaultHessianSaddleConfig =
  HessianSaddleConfig
    { hscMaxIters = 30,
      hscStepCap = 0.12
    }

data CriticalPoint = CriticalPoint
  { cpX :: !Double,
    cpY :: !Double,
    cpEnergy :: !Double,
    cpGradNorm :: !Double,
    cpLambda1 :: !Double,
    cpLambda2 :: !Double,
    cpMorseIndex :: !Int
  }
  deriving (Eq, Show)

data HessianSaddleResult = HessianSaddleResult
  { hsrHvpVhpErr :: !Double,
    hsrHvpRevRevErr :: !Double,
    hsrHvpDenseErr :: !Double,
    hsrHessDiagErr :: !Double,
    hsrMinimum :: !CriticalPoint,
    hsrSaddle :: !CriticalPoint,
    hsrMinPath :: ![(Int, Double, Double, Double)],
    hsrSaddlePath :: ![(Int, Double, Double, Double)],
    hsrSurfaceGrid :: !(VS.Vector Double) -- 64x64
  }
  deriving (Eq, Show)

-- | Classic 4-Gaussian 2D Müller-Brown potential energy surface (scaled by 1/100
-- for well-conditioned curvature).
mullerBrownPotential :: VectorTab 2 (Expr Double) -> Expr Double
mullerBrownPotential xy =
  let x = xy ! IxConst 0
      y = xy ! IxConst 1
      term bigA a b c x0 y0 =
        let dx = x - lit x0
            dy = y - lit y0
         in lit (bigA * 0.01) * exp (lit a * dx * dx + lit b * dx * dy + lit c * dy * dy)
   in term (-200.0) (-1.0) 0.0 (-10.0) 1.0 0.0
        + term (-100.0) (-1.0) 0.0 (-10.0) 0.0 0.5
        + term (-170.0) (-6.5) 11.0 (-6.5) (-0.5) 1.5
        + term 15.0 0.7 0.6 0.7 (-1.0) 1.0

-- | Pack value, gradient, Hessian eigenvalues, and eigenvectors into one tensor
-- output @[1 + 2 + 2 + 4 = 9]@ per evaluation.
evalJetAndSpec :: VectorTab 2 (Expr Double) -> Tab (IxSum (IxSum (IxFin 1) Ix2) (IxSum Ix2 (IxProd Ix2 Ix2))) (Expr Double)
evalJetAndSpec xy =
  let val = mullerBrownPotential xy
      g = grad mullerBrownPotential xy
      h = hessian mullerBrownPotential xy
      (w, q) = eigh h
   in concatTab (concatTab (tabFromList @(IxFin 1) [val]) g) (concatTab w q)

mullerBrownGrid :: MatrixTab 64 64 (Expr Double)
mullerBrownGrid =
  forIx @(IxProd (IxFin 64) (IxFin 64)) $ \(IxPair (IxOrd row) (IxOrd col)) ->
    let x = -1.5 + 2.7 * castT col / 63.0
        y = -0.2 + 2.2 * castT row / 63.0
     in mullerBrownPotential (tabFromList @Ix2 [x, y])

runHessianSaddle :: CommonOpts -> HessianSaddleConfig -> IO HessianSaddleResult
runHessianSaddle opts cfg = do
  bCfg <- mkCBuildConfig opts
  let probe = VS.fromList [-0.4, 0.9 :: Double]
      vDir = VS.fromList [0.7, -0.6 :: Double]

  -- 1. Verify 4-way higher-order HVP parity + hessianDiag parity
  hvpFR <- runTensorWith opts bCfg emptyDimEnv (hvp mullerBrownPotential) probe vDir
  hvpRF <- runTensorWith opts bCfg emptyDimEnv (vhp mullerBrownPotential) probe vDir
  hvpRR <- runTensorWith opts bCfg emptyDimEnv (hvpRevOverRev mullerBrownPotential) probe vDir
  hMat <- runTensorWith opts bCfg emptyDimEnv (hessian mullerBrownPotential) probe
  hDiag <- runTensorWith opts bCfg emptyDimEnv (hessianDiag mullerBrownPotential) probe

  let hDenseV =
        VS.fromList
          [ (hMat VS.! 0) * (vDir VS.! 0) + (hMat VS.! 1) * (vDir VS.! 1),
            (hMat VS.! 2) * (vDir VS.! 0) + (hMat VS.! 3) * (vDir VS.! 1)
          ]
      relErr a b = VS.maximum (VS.zipWith (\p q -> abs (p - q) / max 1.0 (abs q)) a b)
      errVhp = relErr hvpFR hvpRF
      errRevRev = relErr hvpFR hvpRR
      errDense = relErr hvpFR hDenseV
      errDiag = max (abs ((hDiag VS.! 0) - (hMat VS.! 0))) (abs ((hDiag VS.! 1) - (hMat VS.! 3)))

  -- Helper evaluating (E, gx, gy, l1, l2, q00, q01, q10, q11)
  let evalSpec pt = do
        out <- runTensorWith opts bCfg emptyDimEnv evalJetAndSpec pt
        pure
          ( out VS.! 0,
            (out VS.! 1, out VS.! 2),
            (out VS.! 3, out VS.! 4),
            ((out VS.! 5, out VS.! 7), (out VS.! 6, out VS.! 8)) -- columns q1, q2
          )
      capStep dx dy =
        let nrm = sqrt (dx * dx + dy * dy)
            cap = hscStepCap cfg
         in if nrm > cap then (dx * cap / nrm, dy * cap / nrm) else (dx, dy)

      -- Mode: isSaddle=False minimizes along both eigenmodes; isSaddle=True ascends mode 1, descends mode 2
      searchCritical isSaddle startPt = go (0 :: Int) startPt []
        where
          go k pt acc = do
            (e, (gx, gy), (l1, l2), ((q1x, q1y), (q2x, q2y))) <- evalSpec pt
            let gNorm = sqrt (gx * gx + gy * gy)
                rec = (k, pt VS.! 0, pt VS.! 1, e)
                morse = (if l1 < -1.0e-9 then 1 else 0) + (if l2 < -1.0e-9 then 1 else 0)
            if k >= hscMaxIters cfg || gNorm < 1.0e-10
              then
                pure
                  ( CriticalPoint (pt VS.! 0) (pt VS.! 1) e gNorm l1 l2 morse,
                    reverse (rec : acc)
                  )
              else do
                let g1 = gx * q1x + gy * q1y
                    g2 = gx * q2x + gy * q2y
                    -- Eigenvalue shift for safe descent / saddle-mode ascent
                    s1 =
                      if isSaddle
                        then negate (g1 / (if l1 < -1.0e-4 then l1 else -max 0.5 (abs l1)))
                        else negate (g1 / max 0.5 (abs l1))
                    s2 = negate (g2 / (if l2 > 1.0e-4 then l2 else max 0.5 (abs l2)))
                    (dx, dy) = capStep (s1 * q1x + s2 * q2x) (s1 * q1y + s2 * q2y)
                    nextPt = VS.fromList [(pt VS.! 0) + dx, (pt VS.! 1) + dy]
                go (k + 1) nextPt (rec : acc)

  -- 2. Locate global minimum near (-0.558, 1.442) and transition-state saddle near (-0.822, 0.624)
  (minCP, minPath) <- searchCritical False (VS.fromList [-0.35, 1.25 :: Double])
  (sadCP, sadPath) <- searchCritical True (VS.fromList [-0.75, 0.72 :: Double])

  -- 3. Evaluate 64x64 surface grid for PNG rendering
  surfGrid <- runTensorWith opts bCfg emptyDimEnv (\(_ :: VectorTab 1 (Expr Double)) -> mullerBrownGrid) (VS.singleton 0.0)

  pure
    HessianSaddleResult
      { hsrHvpVhpErr = errVhp,
        hsrHvpRevRevErr = errRevRev,
        hsrHvpDenseErr = errDense,
        hsrHessDiagErr = errDiag,
        hsrMinimum = minCP,
        hsrSaddle = sadCP,
        hsrMinPath = minPath,
        hsrSaddlePath = sadPath,
        hsrSurfaceGrid = surfGrid
      }

runWith :: CommonOpts -> HessianSaddleConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runHessianSaddle opts cfg
  writeCSV
    (outDir </> "muller_brown_path.csv")
    ["mode", "iter", "x", "y", "energy"]
    ( [[0.0, fromIntegral i, x, y, e] | (i, x, y, e) <- hsrMinPath res]
        ++ [[1.0, fromIntegral i, x, y, e] | (i, x, y, e) <- hsrSaddlePath res]
    )
  -- Clamp high repulsive energy ceiling for crisp Viridis contrast
  let clamped = VS.map (\v -> max (-1.5) (min 1.5 v)) (hsrSurfaceGrid res)
      normed = VS.map (\v -> (v + 1.5) / 3.0) clamped
  writePNGViridis (outDir </> "muller_brown_surface.png") 64 64 normed
  writeLineSVGWith
    (outDir </> "muller_brown_profile.svg")
    (defaultPlotConfig {plotTitle = "Müller-Brown Hessian Critical-Point Trajectories", plotXLabel = "x", plotYLabel = "y"})
    [ ("Minimum Search (Index 0)", "#1f77b4", [(x, y) | (_, x, y, _) <- hsrMinPath res]),
      ("Saddle Search (Index 1)", "#d62728", [(x, y) | (_, x, y, _) <- hsrSaddlePath res])
    ]
  let mn = hsrMinimum res
      sd = hsrSaddle res
  putStrLn "=== Janus Example: Müller-Brown Hessian & Saddle Search (hessian + 4-way HVP + eigh) ==="
  printf "hvp_vs_vhp_rel_err = %.3e\n" (hsrHvpVhpErr res)
  printf "hvp_vs_rev_over_rev_rel_err = %.3e\n" (hsrHvpRevRevErr res)
  printf "hvp_vs_dense_hessian_rel_err = %.3e\n" (hsrHvpDenseErr res)
  printf "hessian_diag_err = %.3e\n" (hsrHessDiagErr res)
  printf "minimum_xy = (%.6f, %.6f), E = %.6f, lambda = (%.4f, %.4f), morse = %d, grad = %.3e\n" (cpX mn) (cpY mn) (cpEnergy mn) (cpLambda1 mn) (cpLambda2 mn) (cpMorseIndex mn) (cpGradNorm mn)
  printf "saddle_xy  = (%.6f, %.6f), E = %.6f, lambda = (%.4f, %.4f), morse = %d, grad = %.3e\n" (cpX sd) (cpY sd) (cpEnergy sd) (cpLambda1 sd) (cpLambda2 sd) (cpMorseIndex sd) (cpGradNorm sd)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultHessianSaddleConfig
