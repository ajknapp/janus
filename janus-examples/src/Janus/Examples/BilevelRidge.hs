{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Variational Envelope Theorem & Bilevel Hyperparameter Optimization
-- ('stationaryValue1Scalar' & 'implicitDiff1') in @Janus.Tensor@.
--
-- Formulates a smooth, strongly convex inner regularized regression problem
-- (@D = 6@ features, @N_tr = 24@ training samples, @N_val = 24@ validation
-- samples) with log-cosh Huber-like data loss and per-feature L2 penalties
-- @lambda_j = exp(rho_j)@:
--
-- @
--   L(rho, w) = (1/N_tr) sum_i log(cosh(x_i^T w - y_i))
--             + 0.5 * sum_j exp(rho_j) * w_j^2
-- @
--
-- 1. __Opaque Inner Newton Solver (functional 'runIterateWithCtx' + 'choleskySolve')__: solves
--    @w*(rho) = argmin_w L(rho, w)@ to machine precision in 8 damped Newton
--    steps without recording a tape.
-- 2. __Variational / Envelope Theorem ('stationaryValue1Scalar')__: wraps the
--    optimal energy @q(rho) = L(rho, w*(rho))@ with a 'StationaryDOFScalar'
--    Schur-complement spec, deriving exact 1st-order gradients via the
--    Envelope Theorem (zero adjoint solves!) and exact 2nd-order HVP &
--    single-pass Forward Laplacian ('laplacian').
-- 3. __Bilevel Hypergradient Descent ('implicitDiff1')__: minimizes outer
--    validation MSE @0.5/N_val ||X_val w*(rho) - y_val||^2@ w.r.t.
--    per-feature log-regularization @rho@, automatically pruning noisy
--    irrelevant features and shrinking validation error!
module Janus.Examples.BilevelRidge
  ( NTrain,
    NVal,
    NFeat,
    BilevelConfig (..),
    defaultBilevelConfig,
    BilevelResult (..),
    innerObjective,
    innerSolveImplicit,
    stationaryEnergy,
    runBilevelRidge,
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
    IxDyn,
    IxExpr (IxPair),
    IxFin,
    IxProd,
    IxUnit,
    MatrixTab,
    VectorTab,
    bindDim,
    choleskySolve,
    choleskySolveMat,
    concatTab,
    emptyDimEnv,
    forIx,
    iterateWithCtx,
    ixOrd,
    letTab,
    lit,
    matmul,
    matvec,
    norm,
    select,
    sumIx,
    tabFromList,
    transposeTab,
    vecmat,
    (!),
    (.<),
    (.==),
    (.>),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( AdamState (..),
    BatchLinSolver (..),
    ImplicitSpec (..),
    StationaryDOFSpec (..),
    adamStepDefault,
    grad,
    hessian,
    hvp,
    implicitDiff,
    initAdam,
    laplacian,
    stationaryValue1Scalar,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NTrain = 24

type NVal = 24

type NFeat = 6

type TrIx = IxFin NTrain

type ValIx = IxFin NVal

type FeatIx = IxFin NFeat

type BilevelDiag = IxFin 2

data BilevelConfig = BilevelConfig
  { bcSteps :: !Int,
    bcLearningRate :: !Double,
    bcNoiseStd :: !Double
  }
  deriving (Eq, Show)

defaultBilevelConfig :: BilevelConfig
defaultBilevelConfig =
  BilevelConfig
    { bcSteps = 35,
      bcLearningRate = 0.25,
      bcNoiseStd = 0.35
    }

data BilevelResult = BilevelResult
  { brStationarityNorm :: !Double,
    brEnvelopeGradErr :: !Double,
    brEnvelopeHvpErr :: !Double,
    brEnvelopeLaplacianErr :: !Double,
    brInitialValMSE :: !Double,
    brFinalValMSE :: !Double,
    brLearnedLogLambda :: !(VS.Vector Double),
    brFinalWeights :: !(VS.Vector Double),
    brTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Generate sparse-signal regression dataset: features 0..2 are informative
-- (true weights [1.6, -1.2, 0.9]), features 3..5 are pure distractors (0.0).
generateBilevelData :: Word64 -> Double -> (VS.Vector Double, VS.Vector Double, VS.Vector Double, VS.Vector Double)
generateBilevelData seed noiseStd =
  let g0 = mkSMGen seed
      sampleN (0 :: Int) g acc = (VS.fromList (reverse acc), g)
      sampleN k g acc =
        let (u1Raw, g1) = nextDouble g
            (u2, g2) = nextDouble g1
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) g2 (z : acc)
      (xTrV, gA) = sampleN (24 * 6) g0 []
      (eTrV, gB) = sampleN 24 gA []
      (xValV, gC) = sampleN (24 * 6) gB []
      (eValV, _) = sampleN 24 gC []
      wTrue = VS.fromList [1.6, -1.2, 0.9, 0.0, 0.0, 0.0 :: Double]
      mkY xV eV n =
        VS.generate n $ \i ->
          sum [(xV VS.! (i * 6 + j)) * (wTrue VS.! j) | j <- [0 .. 5]] + noiseStd * (eV VS.! i)
   in (xTrV, mkY xTrV eTrV 24, xValV, mkY xValV eValV 24)

-- | Smooth strongly convex inner objective:
-- @L(rho, w) = (1/24) sum_i log(cosh(r_i)) + 0.5 sum_j exp(rho_j) w_j^2@.
innerObjective ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  Expr Double
innerObjective xTr yTr rho w =
  let predTr = matvec xTr w
      dataLoss =
        sumIx @TrIx
          ( \i ->
              let r = (predTr ! i) - (yTr ! i)
               in log (cosh r)
          )
          / 24.0
      regLoss = 0.5 * sumIx @FeatIx (\j -> exp (rho ! j) * (w ! j) * (w ! j))
   in dataLoss + regLoss

innerGradW ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double)
innerGradW xTr yTr rho w =
  let predTr = matvec xTr w
      th = forIx @TrIx (\i -> tanh ((predTr ! i) - (yTr ! i)))
      xtTh = vecmat th xTr
   in forIx @FeatIx $ \j ->
        (xtTh ! j) / 24.0 + exp (rho ! j) * (w ! j)

innerHessW ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  MatrixTab NFeat NFeat (Expr Double)
innerHessW xTr yTr rho w =
  let predTr = matvec xTr w
      sech2 = forIx @TrIx (\i -> let t = tanh ((predTr ! i) - (yTr ! i)) in 1.0 - t * t)
      wxTr = forIx @(IxProd TrIx FeatIx) (\(IxPair i b) -> (sech2 ! i) * (xTr ! IxPair i b))
      xtwx = matmul (transposeTab xTr) wxTr
   in forIx @(IxProd FeatIx FeatIx) $ \ab@(IxPair a b) ->
        (xtwx ! ab) / 24.0 + select (ixOrd a .== ixOrd b) (exp (rho ! a)) 0.0

-- | Opaque Newton solver for @w*(rho) = argmin_w L(rho, w)@ initialized at the
-- exact unweighted quadratic ridge warm-start followed by 5 'choleskySolve'
-- Newton steps (hidden from the AD tape by 'implicitDiff' and 'stationaryValue1Scalar').
innerNewtonSolve ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double)
innerNewtonSolve xTr yTr rho =
  let -- Exact quadratic ridge warm-start via BLIS matmul & vecmat
      xtx = matmul (transposeTab xTr) xTr
      hRidge =
        forIx @(IxProd FeatIx FeatIx) $ \ab@(IxPair a b) ->
          (xtx ! ab) / 24.0 + select (ixOrd a .== ixOrd b) (exp (rho ! a)) 0.0
      rhs0 = fmap (/ 24.0) (vecmat yTr xTr)
      w0 = choleskySolve hRidge rhs0
   in fst $
        iterateWithCtx @(IxFin 5)
          ( \_ (xC, yC, rhoC) wCur ->
              let g = innerGradW xC yC rhoC wCur
                  h = innerHessW xC yC rhoC wCur
                  delta = choleskySolve h g
                  wNext = forIx @FeatIx (\j -> (wCur ! j) - (delta ! j))
               in (wNext, forIx @IxUnit (const (0.0 :: Expr Double)))
          )
          (xTr, yTr, rho)
          w0

-- | Implicitly differentiable inner solution @rho -> w*(rho)@ via 'implicitDiff'
-- with vectorized 'BatchLinSolver' ('choleskySolveMat').
innerSolveImplicit ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  VectorTab NFeat (Expr Double)
innerSolveImplicit xTr yTr =
  implicitDiff
    (innerNewtonSolve xTr yTr)
    ImplicitSpec
      { impName = "bilevel_logcosh_ridge_wstar",
        impResidual = innerGradW xTr yTr,
        impLinSolve = \rho w rhs -> choleskySolve (innerHessW xTr yTr rho w) rhs,
        impAdjSolve = \rho w barW -> choleskySolve (innerHessW xTr yTr rho w) barW,
        impBatchLinSolve =
          Just $
            BatchLinSolver $ \rho w rhsBatch ->
              transposeTab (choleskySolveMat (innerHessW xTr yTr rho w) (transposeTab rhsBatch))
      }

-- | Optimal inner energy @q(rho) = min_w L(rho, w)@ wrapped in
-- 'stationaryValue1Scalar' (Envelope Theorem + Schur-complement DOF!).
stationaryEnergy ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  Expr Double
stationaryEnergy xTr yTr =
  let dofSpec :: StationaryDOFSpec (VectorTab NFeat (Expr Double)) (VectorTab NFeat (Expr Double)) (Expr Double)
      dofSpec =
        StationaryDOFScalar
          { sdofGradZ = Just (innerGradW xTr yTr),
            sdofBatchNegHessSolve = \rho w rhsBatch ->
              let hMat = innerHessW xTr yTr rho w
                  -- rhsBatch has shape [r, FeatIx]; solve H * X = -rhsBatch^T via choleskySolveMat
                  negRhsT = transposeTab (fmap negate rhsBatch)
                  solT = choleskySolveMat hMat negRhsT
               in transposeTab solT
          }
   in stationaryValue1Scalar
        "bilevel_stationary_energy"
        (innerObjective xTr yTr)
        (innerSolveImplicit xTr yTr)
        (Just dofSpec)

validationMSE ::
  MatrixTab NTrain NFeat (Expr Double) ->
  VectorTab NTrain (Expr Double) ->
  MatrixTab NVal NFeat (Expr Double) ->
  VectorTab NVal (Expr Double) ->
  VectorTab NFeat (Expr Double) ->
  Expr Double
validationMSE xTr yTr xVal yVal rho =
  let wStar = innerSolveImplicit xTr yTr rho
      predVal = matvec xVal wStar
   in 0.5 * sumIx @ValIx (\i -> let d = (predVal ! i) - (yVal ! i) in d * d) / 24.0

bilevelAdamStep ::
  Expr Double ->
  Expr Int64 ->
  ( MatrixTab NTrain NFeat (Expr Double),
    VectorTab NTrain (Expr Double),
    MatrixTab NVal NFeat (Expr Double),
    VectorTab NVal (Expr Double)
  ) ->
  AdamState (VectorTab NFeat (Expr Double)) ->
  (AdamState (VectorTab NFeat (Expr Double)), VectorTab 2 (Expr Double))
bilevelAdamStep lr t (xTr, yTr, xVal, yVal) st =
  let (lossVal, g) = valueAndGrad (validationMSE xTr yTr xVal yVal) (adamParams st)
      rawSt = adamStepDefault lr t st g
      clampRho raw = select (raw .< -6.0) (-6.0) (select (raw .> 6.0) 6.0 raw)
      nextSt = rawSt {adamParams = fmap clampRho (adamParams rawSt)}
      diag = tabFromList @BilevelDiag [lossVal, norm g]
   in (nextSt, diag)

runBilevelRidge :: CommonOpts -> BilevelConfig -> IO BilevelResult
runBilevelRidge opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (xTr, yTr, xVal, yVal) = generateBilevelData seed (bcNoiseStd cfg)
      rho0 = VS.replicate 6 (-2.5 :: Double) -- initially under-regularized!
      vDir = VS.fromList [0.3, -0.5, 0.4, -0.2, 0.6, -0.35 :: Double]
      epsG = 1.0e-6
      epsH = 1.0e-5
      dEnv = bindDim "Steps" (bcSteps cfg) emptyDimEnv

  -- Execute stationarity check, Envelope grad/HVP/Laplacian/Hessian + FD,
  -- bilevel Adam optimization, and final evaluation in ONE multi-output call.
  statGrad :&: envGrad :&: envHvp :&: envLap :&: envHess :&: fdBatchOut :&: finalRho :&: diags :&: finalW :&: finalValMSE <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \x y xV yV r0 v ->
          let w0 = letTab (innerSolveImplicit x y r0)
              sGrad = innerGradW x y r0 w0
              eGrad = grad (stationaryEnergy x y) r0
              eHvp = hvp (stationaryEnergy x y) r0 v
              eLap = laplacian (stationaryEnergy x y) r0
              eHess = hessian (stationaryEnergy x y) r0
              fdStep idx (xC, yC, rC, vC) dummySt =
                let sgn = select (idx .== 0) (1.0 :: Expr Double) (-1.0)
                    rG = forIx @FeatIx (\i -> (rC ! i) + sgn * lit epsG * (vC ! i))
                    rH = forIx @FeatIx (\i -> (rC ! i) + sgn * lit epsH * (vC ! i))
                    fdVal = stationaryEnergy xC yC rG
                    gdVal = grad (stationaryEnergy xC yC) rH
                 in (dummySt, concatTab (forIx @IxUnit (const fdVal)) gdVal)
              (_, fdB) = iterateWithCtx @(IxFin 2) fdStep (x, y, r0, v) (0.0 :: Expr Double)
              (finSt, ds) =
                iterateWithCtx @(IxDyn "Steps")
                  (bilevelAdamStep (lit (bcLearningRate cfg)))
                  (x, y, xV, yV)
                  (initAdam r0)
              fRho = adamParams finSt
              fW = innerSolveImplicit x y fRho
              fVal = validationMSE x y xV yV fRho
           in sGrad :&: eGrad :&: eHvp :&: eLap :&: eHess :&: fdB :&: fRho :&: ds :&: fW :&: fVal
      )
      xTr
      yTr
      xVal
      yVal
      rho0
      vDir

  let statNorm = sqrt (VS.sum (VS.map (\x -> x * x) statGrad))
      fpDir = fdBatchOut VS.! 0
      gp = VS.slice 1 6 fdBatchOut
      fmDir = fdBatchOut VS.! 7
      gm = VS.slice 8 6 fdBatchOut
      fdDirDeriv = (fpDir - fmDir) / (2.0 * epsG)
      adDirDeriv = VS.sum (VS.zipWith (*) envGrad vDir)
      fdEnvHvp = VS.zipWith (\a b -> (a - b) / (2.0 * epsH)) gp gm
      envGradErr = abs (adDirDeriv - fdDirDeriv) / max 1.0 (abs fdDirDeriv)
      envHvpErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) envHvp fdEnvHvp)
      trHess = sum [envHess VS.! (i * 6 + i) | i <- [0 .. 5]]
      envLapErr = abs (envLap - trHess) / max 1.0 (abs trHess)
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. bcSteps cfg - 1]]
          ++ [(bcSteps cfg, finalValMSE, 0.0)]
      initValMSE = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalValMSE

  pure
    BilevelResult
      { brStationarityNorm = statNorm,
        brEnvelopeGradErr = envGradErr,
        brEnvelopeHvpErr = envHvpErr,
        brEnvelopeLaplacianErr = envLapErr,
        brInitialValMSE = initValMSE,
        brFinalValMSE = finalValMSE,
        brLearnedLogLambda = finalRho,
        brFinalWeights = finalW,
        brTrace = trace
      }

runWith :: CommonOpts -> BilevelConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runBilevelRidge opts cfg
  writeCSV
    (outDir </> "bilevel_trace.csv")
    ["iter", "val_mse", "hypergrad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- brTrace res]
  writeLineSVGWith
    (outDir </> "bilevel_trace.svg")
    (defaultPlotConfig {plotTitle = "Bilevel Regularization Hypergradient Descent", plotXLabel = "Step", plotYLabel = "Validation MSE"})
    [("Validation MSE", "#1f77b4", [(fromIntegral i, l) | (i, l, _) <- brTrace res])]
  putStrLn "=== Janus Example: Variational Envelope Theorem & Bilevel Ridge (stationaryValue1Scalar + implicitDiff1) ==="
  printf "inner_stationarity_norm = %.3e\n" (brStationarityNorm res)
  printf "envelope_grad_rel_err = %.3e\n" (brEnvelopeGradErr res)
  printf "envelope_2nd_order_hvp_rel_err = %.3e\n" (brEnvelopeHvpErr res)
  printf "envelope_schur_laplacian_rel_err = %.3e\n" (brEnvelopeLaplacianErr res)
  printf "initial_val_mse = %.6f\n" (brInitialValMSE res)
  printf "final_val_mse = %.6f\n" (brFinalValMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultBilevelConfig
