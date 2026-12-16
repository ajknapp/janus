{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Differentiable Nonlinear Equilibrium & Inverse Parameter Identification via
-- the Implicit Function Theorem ('implicitDiff1') in @Janus.Tensor@.
--
-- Models a coupled 6-species nonlinear chemical/market equilibrium:
--
-- @
--   F(p, z)_i = z_i^3 + (1.5 + p_i^2) z_i
--             + 0.25 * (z_{(i+1) mod 6} + z_{(i+5) mod 6})
--             - p_i - 0.35 * p_{(i+1) mod 6} = 0
-- @
--
-- 1. __Opaque Coupled Newton Solver__: solves @F(p, z*) = 0@ via
--    10 coupled Newton iterations using 'solveLinear' on the full @6 x 6@
--    Jacobian @dF/dz@ — completely hidden from the AD tape!
-- 2. __Implicit Function Theorem ('implicitDiff1')__: automatically derives
--    exact JVP, VJP ('grad'), 2nd-order HVP ('hvp'), and single-pass 2nd-order
--    Forward Laplacian ('laplacian') using only ONE linear solve per pass.
-- 3. __Inverse Parameter Identification__: recovers hidden parameters @p_true@
--    from observed equilibrium @z_obs = z*(p_true)@ via gradient descent
--    through 'implicitDiff1'.
module Janus.Examples.ImplicitEquilibrium
  ( NEq,
    ImplicitEqConfig (..),
    defaultImplicitEqConfig,
    ImplicitEqResult (..),
    eqResidual,
    eqJacobianZ,
    eqNewtonSolve,
    eqImplicitSolve,
    runImplicitEquilibrium,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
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
import Janus.Tensor
  ( Expr,
    HNodesDSL (HTCons, HTNil),
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    VectorTab,
    bindDim,
    castT,
    concatTab,
    emptyDimEnv,
    forIx,
    iterateStepsWithCtx,
    ixOrd,
    letTab,
    lit,
    norm,
    remT,
    select,
    solveLinear,
    solveLinearMat,
    sumIx,
    tabFromList,
    transposeTab,
    (!),
    (.==),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( BatchLinSolver (..),
    ImplicitSpec (..),
    grad,
    hessian,
    hvp,
    implicitDiff,
    jvpScalar,
    laplacian,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NEq = 6

type EqIx = IxFin NEq

type InvState = IxProd (IxFin 3) EqIx

type InvDiag = IxFin 2

data ImplicitEqConfig = ImplicitEqConfig
  { iecSteps :: !Int,
    iecLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultImplicitEqConfig :: ImplicitEqConfig
defaultImplicitEqConfig =
  ImplicitEqConfig
    { iecSteps = 80,
      iecLearningRate = 0.15
    }

data ImplicitEqResult = ImplicitEqResult
  { ierEquilibriumResidual :: !Double,
    ierGradErr :: !Double,
    ierJvpErr :: !Double,
    ierHvpErr :: !Double,
    ierLaplacianErr :: !Double,
    ierInitialLoss :: !Double,
    ierFinalLoss :: !Double,
    ierParamRecoveryRMSE :: !Double,
    ierTrueParams :: !(VS.Vector Double),
    ierRecoveredParams :: !(VS.Vector Double),
    ierTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Coupled nonlinear equilibrium residual @F(p, z) = 0@.
eqResidual :: VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double)
eqResidual p z =
  forIx @EqIx $ \i@(IxOrd iOrd) ->
    let zi = z ! i
        zNext = z ! IxOrd (remT (iOrd + 1) 6)
        zPrev = z ! IxOrd (remT (iOrd + 5) 6)
        pi_ = p ! i
        pNext = p ! IxOrd (remT (iOrd + 1) 6)
     in zi * zi * zi + (1.5 + 0.15 * pi_ * pi_) * zi + 0.25 * (zNext + zPrev) - pi_ - 0.35 * pNext

-- | Exact @6 x 6@ Jacobian @dF/dz@ (strictly diagonally dominant cyclic tridiagonal).
eqJacobianZ :: VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double) -> MatrixTab NEq NEq (Expr Double)
eqJacobianZ p z =
  forIx @(IxProd EqIx EqIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    let zr = z ! IxOrd r
        pr = p ! IxOrd r
        diagVal = 3.0 * zr * zr + 1.5 + 0.15 * pr * pr
        isNext = c .== remT (r + 1) 6
        isPrev = c .== remT (r + 5) 6
     in select (r .== c) diagVal (select isNext 0.25 (select isPrev 0.25 0.0))

-- | Opaque coupled Newton solver (5 iterations with 'solveLinear', hidden from
-- the AD tape by 'implicitDiff1').
eqNewtonSolve :: VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double)
eqNewtonSolve p =
  let z0 = forIx @EqIx (\i -> (p ! i) / (1.5 + 0.15 * (p ! i) * (p ! i)))
   in fst $
        iterateStepsWithCtx @(IxFin 5)
          ( \_ pC zCur ->
              let res = eqResidual pC zCur
                  jac = eqJacobianZ pC zCur
                  delta = solveLinear jac res
                  zNext = forIx @EqIx (\i -> (zCur ! i) - (delta ! i))
               in concatTab zNext (forIx @IxUnit (const 0.0))
          )
          p
          z0

-- | Implicitly differentiable equilibrium solver @p -> z*(p)@ via 'implicitDiff'
-- with a vectorized 'BatchLinSolver' ('solveLinearMat') so 2nd-order Forward
-- Laplacian performs a single LU factorization + multi-RHS solve instead of 6
-- separate solves.
eqImplicitSolve :: VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double)
eqImplicitSolve p0 =
  implicitDiff
    (\(HTCons p HTNil) -> eqNewtonSolve p)
    ImplicitSpec
      { impName = "coupled_nonlinear_equilibrium",
        impResidual = \(HTCons p HTNil) z -> eqResidual p z,
        impLinSolve = \(HTCons p HTNil) z rhs -> solveLinear (eqJacobianZ p z) rhs,
        impAdjSolve = \(HTCons p HTNil) z barZ -> solveLinear (transposeTab (eqJacobianZ p z)) barZ,
        impBatchLinSolve =
          Just $
            BatchLinSolver $ \(HTCons p HTNil) z rhsBatch ->
              transposeTab (solveLinearMat (eqJacobianZ p z) (transposeTab rhsBatch))
      }
    (HTCons p0 HTNil)

-- | Inverse problem objective: @0.5 * ||z*(p) - z_obs||^2@.
inverseLoss :: VectorTab NEq (Expr Double) -> VectorTab NEq (Expr Double) -> Expr Double
inverseLoss zObs p =
  let zStar = eqImplicitSolve p
   in 0.5 * sumIx @EqIx (\i -> let d = (zStar ! i) - (zObs ! i) in d * d)

inverseAdamStep ::
  Expr Double ->
  Expr Int64 ->
  VectorTab NEq (Expr Double) ->
  Tab InvState (Expr Double) ->
  Tab (IxSum InvState InvDiag) (Expr Double)
inverseAdamStep lr t zObs st =
  let p = forIx @EqIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @EqIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @EqIx (\i -> st ! IxPair (IxConst 2) i)
      (lossVal, g) = valueAndGrad (inverseLoss zObs) p
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = forIx @EqIx (\i -> b1 * (m ! i) + (1.0 - b1) * (g ! i))
      newV = forIx @EqIx (\i -> b2 * (v ! i) + (1.0 - b2) * (g ! i) * (g ! i))
      newP =
        forIx @EqIx $ \i ->
          (p ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
      nextSt =
        forIx @InvState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newP ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @InvDiag [lossVal, norm g]
   in concatTab nextSt diag

runImplicitEquilibrium :: CommonOpts -> ImplicitEqConfig -> IO ImplicitEqResult
runImplicitEquilibrium opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      sampleN (0 :: Int) _ acc = reverse acc
      sampleN k g acc =
        let (u, g') = nextDouble g
         in sampleN (k - 1) g' ((1.4 * u - 0.7) : acc)
      pTrue = VS.fromList (sampleN 6 (mkSMGen seed) [])
      pInit = VS.fromList [0.25, -0.25, 0.15, -0.15, 0.2, -0.2 :: Double]
      vDir = VS.fromList [0.4, -0.3, 0.5, -0.2, 0.35, -0.45 :: Double]
      epsG = 1.0e-6
      epsH = 1.0e-5
      dEnv = bindDim "Steps" (iecSteps cfg) emptyDimEnv

  -- Execute forward equilibrium, residual, grad/jvp/hvp/laplacian/hessian + FD,
  -- Adam inverse identification, and final loss in ONE fused multi-output call.
  resVec :&: adGrad :&: adJvpVec :&: adHvp :&: adLapVec :&: hessMat :&: fdPairOut :&: pRec :&: diags :&: finalLVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \pT p0 v ->
          let zO = letTab (eqImplicitSolve pT)
              rV = eqResidual pT zO
              aG = grad (inverseLoss zO) p0
              aJ = forIx @IxUnit (\_ -> snd (jvpScalar (inverseLoss zO) p0 v))
              aH = hvp (inverseLoss zO) p0 v
              aL = forIx @IxUnit (\_ -> laplacian (inverseLoss zO) p0)
              hM = hessian (inverseLoss zO) p0
              fdCtx = concatTab zO (concatTab p0 v)
              fdStep t ctx dummySt =
                let zCtx = forIx @EqIx (\i -> ctx ! IxOrd (ixOrd i))
                    pCtx = forIx @EqIx (\i -> ctx ! IxOrd (6 + ixOrd i))
                    vCtx = forIx @EqIx (\i -> ctx ! IxOrd (12 + ixOrd i))
                    sgn = select (t .== 0) (1.0 :: Expr Double) (-1.0)
                    pG = forIx @EqIx (\i -> (pCtx ! i) + sgn * lit epsG * (vCtx ! i))
                    pH = forIx @EqIx (\i -> (pCtx ! i) + sgn * lit epsH * (vCtx ! i))
                    fVal = inverseLoss zCtx pG
                    gVal = grad (inverseLoss zCtx) pH
                 in concatTab dummySt (concatTab (forIx @IxUnit (const fVal)) gVal)
              (_, fdOut) = iterateStepsWithCtx @(IxFin 2) fdStep fdCtx (forIx @IxUnit (const 0.0))
              st0 = forIx @InvState (\(IxPair (IxOrd k) j) -> select (k .== 0) (p0 ! j) 0.0)
              (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (inverseAdamStep (lit (iecLearningRate cfg))) zO st0
              recP = forIx @EqIx (\j -> finSt ! IxPair (IxConst 0) j)
              fL = forIx @IxUnit (\_ -> inverseLoss zO recP)
           in rV :&: aG :&: aJ :&: aH :&: aL :&: hM :&: fdOut :&: recP :&: ds :&: fL
      )
      pTrue
      pInit
      vDir

  let eqResNorm = sqrt (VS.sum (VS.map (\x -> x * x) resVec))
      adJvp = adJvpVec VS.! 0
      adLap = adLapVec VS.! 0
      fpDir = fdPairOut VS.! 0
      gp = VS.slice 1 6 fdPairOut
      fmDir = fdPairOut VS.! 7
      gm = VS.slice 8 6 fdPairOut
      fdDirDeriv = (fpDir - fmDir) / (2.0 * epsG)
      adDirDeriv = VS.sum (VS.zipWith (*) adGrad vDir)
      fdHvp = VS.zipWith (\a b -> (a - b) / (2.0 * epsH)) gp gm
      gradErr = abs (adDirDeriv - fdDirDeriv) / max 1.0 (abs fdDirDeriv)
      jvpErr = abs (adJvp - adDirDeriv)
      hvpErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adHvp fdHvp)
      trHess = sum [hessMat VS.! (i * 6 + i) | i <- [0 .. 5]]
      lapErr = abs (adLap - trHess) / max 1.0 (abs trHess)
      finalL = finalLVec VS.! 0
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. iecSteps cfg - 1]]
          ++ [(iecSteps cfg, finalL, 0.0)]
      initL = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalL
      pRMSE = sqrt (VS.sum (VS.zipWith (\a b -> (a - b) * (a - b)) pRec pTrue) / 6.0)

  pure
    ImplicitEqResult
      { ierEquilibriumResidual = eqResNorm,
        ierGradErr = gradErr,
        ierJvpErr = jvpErr,
        ierHvpErr = hvpErr,
        ierLaplacianErr = lapErr,
        ierInitialLoss = initL,
        ierFinalLoss = finalL,
        ierParamRecoveryRMSE = pRMSE,
        ierTrueParams = pTrue,
        ierRecoveredParams = pRec,
        ierTrace = trace
      }

runWith :: CommonOpts -> ImplicitEqConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runImplicitEquilibrium opts cfg
  writeCSV
    (outDir </> "implicit_inverse_trace.csv")
    ["iter", "loss", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- ierTrace res]
  writeLineSVGWith
    (outDir </> "implicit_equilibrium.svg")
    (defaultPlotConfig {plotTitle = "Implicit Equilibrium Inverse Identification (implicitDiff1)", plotXLabel = "Step", plotYLabel = "Equilibrium Matching Loss"})
    [("Inverse Loss", "#1f77b4", [(fromIntegral i, l) | (i, l, _) <- ierTrace res])]
  putStrLn "=== Janus Example: Differentiable Nonlinear Equilibrium (implicitDiff1 + TensorST Newton) ==="
  printf "equilibrium_residual = %.3e\n" (ierEquilibriumResidual res)
  printf "implicit_grad_rel_err = %.3e\n" (ierGradErr res)
  printf "implicit_jvp_err = %.3e\n" (ierJvpErr res)
  printf "implicit_2nd_order_hvp_rel_err = %.3e\n" (ierHvpErr res)
  printf "implicit_2nd_order_laplacian_rel_err = %.3e\n" (ierLaplacianErr res)
  printf "initial_loss = %.6f\n" (ierInitialLoss res)
  printf "final_loss = %.6e\n" (ierFinalLoss res)
  printf "param_recovery_rmse = %.6e\n" (ierParamRecoveryRMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultImplicitEqConfig
