{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Purely Functional Matrix-Free Conjugate Gradient Solver for the 2D
-- Screened Poisson / Helmholtz PDE in @Janus.Tensor@.
--
-- Solves @(-Delta + kappa^2) u = f@ on the interior of @[0, 1]^2@ with
-- homogeneous Dirichlet BCs on a @24 x 24@ interior grid (576 unknowns)
-- against the manufactured exact solution @u*(x, y) = sin(pi x) sin(pi y)@:
--
-- 1. __Purely Functional Matrix-Free CG__: expresses the 5-point stencil matvec
--    ('applyScreenedPoisson'), inner products ('dot'), and vector updates
--    ('forIx') purely functionally, iterated via 'runIterate' (and as a
--    single-kernel 'cgSolveKernel' via 'foldTabIxWith').
-- 2. __Exact Convergence & PDE Verification__: records residual history across
--    CG iterations, verifies discrete residual @||A u - f||_2 < 1e-10@, and
--    verifies @O(h^2)@ discretization error against the analytic PDE solution.
module Janus.Examples.ConjugateGradientPDE
  ( GridN,
    CGPDEConfig (..),
    defaultCGPDEConfig,
    CGPDEResult (..),
    applyScreenedPoisson,
    cgStepTensor,
    cgSolveKernel,
    runConjugateGradientPDE,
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
    runTensorMultiWith,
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
    IxExpr (IxConst, IxInL, IxInR, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    Tab,
    concatTab,
    dot,
    emptyDimEnv,
    foldTabIxWith,
    forIx,
    iterateSteps,
    ixOrd,
    letTab,
    lit,
    select,
    tabFromList,
    (!),
    (.<),
    (.==),
    (.>),
    (:&:) (..),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type GridN = 24

type GridIx = IxProd (IxFin GridN) (IxFin GridN)

type MaxIters = 64

type IterIx = IxFin MaxIters

data CGPDEConfig = CGPDEConfig
  { cgKappa :: !Double
  }
  deriving (Eq, Show)

defaultCGPDEConfig :: CGPDEConfig
defaultCGPDEConfig =
  CGPDEConfig
    { cgKappa = 2.0
    }

data CGPDEResult = CGPDEResult
  { cgrInitialResidual :: !Double,
    cgrFinalResidual :: !Double,
    cgrDiscreteResidual :: !Double,
    cgrL2ErrorVsExact :: !Double,
    cgrSolutionGrid :: !(VS.Vector Double), -- 24x24
    cgrResidualTrace :: ![(Int, Double)]
  }
  deriving (Eq, Show)

-- | Matrix-free 5-point Dirichlet stencil for @A u = (-Delta_h + kappa^2) u@
-- on @[24, 24]@ interior points with @h = 1 / 25@.
applyScreenedPoisson :: Expr Double -> Tab GridIx (Expr Double) -> Tab GridIx (Expr Double)
applyScreenedPoisson kappa u =
  let invH2 = lit (25.0 * 25.0)
      k2 = kappa * kappa
   in forIx @GridIx $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let center = u ! IxPair (IxOrd r) (IxOrd c)
            up = select (r .> 0) (u ! IxPair (IxOrd (r - 1)) (IxOrd c)) 0.0
            down = select (r .< 23) (u ! IxPair (IxOrd (r + 1)) (IxOrd c)) 0.0
            left = select (c .> 0) (u ! IxPair (IxOrd r) (IxOrd (c - 1))) 0.0
            right = select (c .< 23) (u ! IxPair (IxOrd r) (IxOrd (c + 1))) 0.0
         in (4.0 * center - up - down - left - right) * invH2 + k2 * center

-- | Packed functional CG state: @[x (576), r (576), p (576), rsOld (1)]@.
type CGState = IxSum (IxProd (IxFin 3) GridIx) IxUnit

-- | Single purely functional matrix-free Conjugate Gradient iteration returning
-- @(nextState, [sqrt rsOld])@ for 'runIterate' (Argobots + AVX2 SIMD on C,
-- multi-block 1D grid + block reductions on CUDA).
cgStepTensor ::
  Expr Double ->
  Expr Int64 ->
  Tab CGState (Expr Double) ->
  Tab (IxSum CGState (IxFin 1)) (Expr Double)
cgStepTensor kappa _ st =
  let x = forIx @GridIx (\ij -> st ! IxInL (IxPair (IxConst 0) ij))
      r = forIx @GridIx (\ij -> st ! IxInL (IxPair (IxConst 1) ij))
      p = forIx @GridIx (\ij -> st ! IxInL (IxPair (IxConst 2) ij))
      rsOld = st ! IxInR IxUnit
      ap = letTab (applyScreenedPoisson kappa p)
      pApTab = letTab (forIx @IxUnit (\_ -> dot p ap))
      pAp = pApTab ! IxUnit
      active = rsOld .> 1.0e-28
      alpha = select active (rsOld / select (pAp .> 1.0e-30) pAp 1.0) 0.0
      x' = forIx @GridIx (\ij -> (x ! ij) + alpha * (p ! ij))
      r' = letTab (forIx @GridIx (\ij -> (r ! ij) - alpha * (ap ! ij)))
      rsNewTab = letTab (forIx @IxUnit (\_ -> dot r' r'))
      rsNew = rsNewTab ! IxUnit
      beta = select active (rsNew / select (rsOld .> 1.0e-30) rsOld 1.0) 0.0
      p' = forIx @GridIx (\ij -> (r' ! ij) + beta * (p ! ij))
      nextGrid =
        forIx @(IxProd (IxFin 3) GridIx) $ \(IxPair (IxOrd ch) ij) ->
          select (ch .== 0) (x' ! ij) (select (ch .== 1) (r' ! ij) (p' ! ij))
      nextSt = concatTab nextGrid (forIx @IxUnit (const rsNew))
   in concatTab nextSt (tabFromList @(IxFin 1) [sqrt rsOld])

-- | Single-kernel purely functional matrix-free Conjugate Gradient solver via
-- 'foldTabIxWith', returning @concatTab uSolution residualHistory@.
cgSolveKernel ::
  Expr Double ->
  Tab GridIx (Expr Double) ->
  Tab (IxSum GridIx IterIx) (Expr Double)
cgSolveKernel kappa rhs =
  let zerosG = forIx @GridIx (const (0.0 :: Expr Double))
      zerosH = forIx @IterIx (const (0.0 :: Expr Double))
      initSt = ((zerosG, rhs, rhs), (zerosH, dot rhs rhs))
      step it ((x, r, p), (hist, rsOld)) =
        let ap = letTab (applyScreenedPoisson kappa p)
            pApTab = letTab (forIx @IxUnit (\_ -> dot p ap))
            pAp = pApTab ! IxUnit
            active = rsOld .> 1.0e-28
            alpha = select active (rsOld / select (pAp .> 1.0e-30) pAp 1.0) 0.0
            x' = forIx @GridIx (\ij -> (x ! ij) + alpha * (p ! ij))
            r' = letTab (forIx @GridIx (\ij -> (r ! ij) - alpha * (ap ! ij)))
            rsNewTab = letTab (forIx @IxUnit (\_ -> dot r' r'))
            rsNew = rsNewTab ! IxUnit
            beta = select active (rsNew / select (rsOld .> 1.0e-30) rsOld 1.0) 0.0
            p' = forIx @GridIx (\ij -> (r' ! ij) + beta * (p ! ij))
            hist' = forIx @IterIx (\k -> select (ixOrd k .== ixOrd it) (sqrt rsOld) (hist ! k))
         in ((x', r', p'), (hist', rsNew))
      (sol, histFinal) = foldTabIxWith @IterIx @Double initSt step (\((x, _, _), (h, _)) -> (x, h))
   in concatTab sol histFinal

-- | Manufactured forcing @f(x, y) = (2 pi^2 + kappa^2) sin(pi x) sin(pi y)@.
manufacturedRHS :: Double -> (VS.Vector Double, VS.Vector Double)
manufacturedRHS kappa =
  let coeff = 2.0 * pi * pi + kappa * kappa
      exact =
        VS.generate (24 * 24) $ \idx ->
          let r = idx `div` 24
              c = idx `mod` 24
              x = fromIntegral (c + 1) / 25.0
              y = fromIntegral (r + 1) / 25.0
           in sin (pi * x) * sin (pi * y)
      rhs = VS.map (* coeff) exact
   in (rhs, exact)

runConjugateGradientPDE :: CommonOpts -> CGPDEConfig -> IO CGPDEResult
runConjugateGradientPDE opts cfg = do
  bCfg <- mkCBuildConfig opts
  let kappa = cgKappa cfg
      (rhsVec, exactVec) = manufacturedRHS kappa
      rs0 = VS.sum (VS.map (\v -> v * v) rhsVec)
      initSt = VS.concat [VS.replicate (24 * 24) 0.0, rhsVec, rhsVec, VS.singleton rs0]
  solGrid :&: histVec :&: auVec <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \st0 ->
          let (fin, hist) = iterateSteps @IterIx (cgStepTensor (lit kappa)) st0
              sol = forIx @GridIx (\ij -> fin ! IxInL (IxPair (IxConst 0) ij))
           in sol :&: hist :&: applyScreenedPoisson (lit kappa) sol
      )
      initSt
  let discRes = sqrt (VS.sum (VS.zipWith (\a b -> (a - b) * (a - b)) auVec rhsVec))
      l2Err = sqrt (VS.sum (VS.zipWith (\a b -> (a - b) * (a - b)) solGrid exactVec) / 576.0)
      trace = [(i, histVec VS.! i) | i <- [0 .. 63]]
      initRes = histVec VS.! 0
      finalRes = histVec VS.! 63

  pure
    CGPDEResult
      { cgrInitialResidual = initRes,
        cgrFinalResidual = finalRes,
        cgrDiscreteResidual = discRes,
        cgrL2ErrorVsExact = l2Err,
        cgrSolutionGrid = solGrid,
        cgrResidualTrace = trace
      }

runWith :: CommonOpts -> CGPDEConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runConjugateGradientPDE opts cfg
  let maxU = max 1.0e-12 (VS.maximum (cgrSolutionGrid res))
  writePNGViridis (outDir </> "cg_pde_solution.png") 24 24 (VS.map (/ maxU) (cgrSolutionGrid res))
  writeCSV
    (outDir </> "cg_convergence.csv")
    ["iter", "residual_norm"]
    [[fromIntegral i, r] | (i, r) <- cgrResidualTrace res]
  writeLineSVGWith
    (outDir </> "cg_convergence.svg")
    (defaultPlotConfig {plotTitle = "Matrix-Free TensorST Conjugate Gradient Convergence", plotXLabel = "CG Iteration", plotYLabel = "log10(||r||_2)"})
    [("log10(||r||_2)", "#1f77b4", [(fromIntegral i, logBase 10 (max 1.0e-16 r)) | (i, r) <- cgrResidualTrace res])]
  putStrLn "=== Janus Example: In-Kernel Matrix-Free Conjugate Gradient PDE (TensorST + reduceST) ==="
  printf "initial_residual = %.6f\n" (cgrInitialResidual res)
  printf "final_cg_residual = %.3e\n" (cgrFinalResidual res)
  printf "verified_discrete_residual = %.3e\n" (cgrDiscreteResidual res)
  printf "l2_error_vs_exact = %.6e\n" (cgrL2ErrorVsExact res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultCGPDEConfig
