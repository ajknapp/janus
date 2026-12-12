{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | 2D Physics-Informed Neural Network (PINN) for the Poisson PDE via
-- Single-Pass Forward-on-Laplacian ('forwardLaplacian', arXiv:2402.09730)
-- composed with reverse-mode 'grad' in @Janus.Tensor@.
--
-- Solves the 2D Dirichlet boundary-value problem on @[0, 1]^2@:
--
-- @
--   -Delta u(x, y) = 2 * pi^2 * sin(pi * x) * sin(pi * y)   in (0, 1)^2
--          u(x, y) = 0                                      on d([0, 1]^2)
-- @
--
-- with exact analytic solution @u*(x, y) = sin(pi * x) * sin(pi * y)@.
--
-- 1. Enforces Dirichlet BCs identically via the hard boundary ansatz
--    @u_theta(x, y) = 16 * x*(1-x) * y*(1-y) * MLP_theta(x, y)@.
-- 2. Computes @Delta u_theta(x, y)@ at every collocation point in a single
--    forward pass via 'forwardLaplacian' (never materializing a Hessian).
-- 3. Composes 'forwardLaplacian' directly inside reverse-mode 'valueAndGrad'
--    and runs compiled Adam training via 'runIterate'.
-- 4. Cross-checks 'forwardLaplacian' against @tr(hessian)@ to machine
--    precision and renders both the learned field and pointwise error as PNGs.
module Janus.Examples.PINNPoisson
  ( NGrid,
    NParams,
    PINNConfig (..),
    defaultPINNConfig,
    PINNResult (..),
    pinnAnsatz,
    pinnPDELoss,
    runPINNPoisson,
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
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Axis,
    Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSet,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    VectorTab,
    bindDim,
    castT,
    concatTab,
    contract,
    emptyDimEnv,
    forIx,
    ind,
    ind2,
    iterateSteps,
    lit,
    norm,
    select,
    sliceTab,
    sumIx,
    sumOver,
    tabFromList,
    (!),
    (.*),
    (:&:) (..),
    (.==),
  )
import Janus.Tensor.AD (forwardLaplacian, forwardLaplacianTab, hessian, valueAndGrad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NGrid = 16

type NHid = 8

-- 2*8 (W1) + 8 (b1) + 8 (W2) + 1 (b2) = 33 parameters
type NParams = 33

type ParamIx = IxFin NParams

type PINNState = IxProd (IxFin 3) ParamIx

type PINNDiag = IxFin 2

data PINNConfig = PINNConfig
  { pinnSteps :: !Int,
    pinnLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultPINNConfig :: PINNConfig
defaultPINNConfig =
  PINNConfig
    { pinnSteps = 100,
      pinnLearningRate = 0.04
    }

data PINNResult = PINNResult
  { prInitialLoss :: !Double,
    prFinalLoss :: !Double,
    prL2Error :: !Double,
    prLInfError :: !Double,
    prLaplacianParityErr :: !Double,
    prFieldGrid :: !(VS.Vector Double), -- 32x32
    prErrorGrid :: !(VS.Vector Double), -- 32x32
    prTrace :: ![(Int, Double, Double)] -- (iter, loss, gradNorm)
  }
  deriving (Eq, Show)

-- | Hard-Dirichlet neural ansatz @u_theta(x, y) = 16 x(1-x) y(1-y) MLP_theta(x, y)@.
pinnAnsatz ::
  VectorTab NParams (Expr Double) ->
  VectorTab 2 (Expr Double) ->
  Expr Double
pinnAnsatz params xy =
  let x = xy ! IxConst 0
      y = xy ! IxConst 1
      xn = 2.0 * x - 1.0
      yn = 2.0 * y - 1.0
      mlpOut =
        (params ! IxConst 32)
          + sumIx @(IxFin NHid)
            ( \(IxOrd hOrd) ->
                let w1x = params ! IxOrd (2 * hOrd)
                    w1y = params ! IxOrd (2 * hOrd + 1)
                    b1 = params ! IxOrd (16 + hOrd)
                    w2 = params ! IxOrd (24 + hOrd)
                 in w2 * tanh (w1x * xn + w1y * yn + b1)
            )
   in 16.0 * x * (1.0 - x) * y * (1.0 - y) * mlpOut

-- | Batched hard-Dirichlet neural ansatz using an explicit 'contract' readout
-- @mlpProj[p] = sum_h hid[p, h] * w2[h]@ (differentiated through 'dofContractIR').
pinnAnsatzBatch ::
  forall dom.
  (IxSet dom) =>
  VectorTab NParams (Expr Double) ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double)
pinnAnsatzBatch params xs ys =
  let w2 = sliceTab @(IxFin NHid) 24 params
      b2 = params ! IxConst 32
      hid :: Tab (IxProd dom (IxFin NHid)) (Expr Double)
      hid =
        forIx $ \(IxPair p (IxOrd hOrd)) ->
          let xn = 2.0 * (xs ! p) - 1.0
              yn = 2.0 * (ys ! p) - 1.0
              w1x = params ! IxOrd (2 * hOrd)
              w1y = params ! IxOrd (2 * hOrd + 1)
              b1 = params ! IxOrd (16 + hOrd)
           in tanh (w1x * xn + w1y * yn + b1)
      mlpProj :: Tab dom (Expr Double)
      mlpProj =
        contract $ \(p :: Axis dom) ->
          sumOver $ \(h :: Axis (IxFin NHid)) ->
            ind2 hid p h .* ind w2 h
   in forIx @dom $ \p ->
        let x = xs ! p
            y = ys ! p
         in 16.0 * x * (1.0 - x) * y * (1.0 - y) * (b2 + (mlpProj ! p))

-- | Exact Poisson forcing @f(x, y) = 2 pi^2 sin(pi x) sin(pi y)@.
poissonRHS :: Expr Double -> Expr Double -> Expr Double
poissonRHS x y = lit (2.0 * pi * pi) * sin (lit pi * x) * sin (lit pi * y)

-- | Mean squared PDE residual over @16 x 16 = 256@ interior collocation points
-- computed in ONE batched pass via 'forwardLaplacianTab' over a 2D shift
-- @delta = [0, 0]@ (so @Delta_delta u_theta(x_k + dx, y_k + dy) = Delta u_theta(x_k, y_k)@).
pinnPDELoss :: VectorTab NParams (Expr Double) -> Expr Double
pinnPDELoss params =
  let evalBatch :: VectorTab 2 (Expr Double) -> MatrixTab NGrid NGrid (Expr Double)
      evalBatch delta =
        let dx = delta ! IxConst 0
            dy = delta ! IxConst 1
            xs = forIx @(IxProd (IxFin NGrid) (IxFin NGrid)) (\(IxPair (IxOrd i) _) -> (castT i + 1.0) / 17.0 + dx)
            ys = forIx @(IxProd (IxFin NGrid) (IxFin NGrid)) (\(IxPair _ (IxOrd j)) -> (castT j + 1.0) / 17.0 + dy)
         in pinnAnsatzBatch params xs ys
      (_, _, lapGrid) = forwardLaplacianTab evalBatch (tabFromList @(IxFin 2) [0.0, 0.0])
      totalSq =
        sumIx @(IxProd (IxFin NGrid) (IxFin NGrid)) $ \ij@(IxPair (IxOrd i) (IxOrd j)) ->
          let x = (castT i + 1.0) / 17.0
              y = (castT j + 1.0) / 17.0
              res = negate (lapGrid ! ij) - poissonRHS x y
           in res * res
   in totalSq / 256.0

pinnAdamStep ::
  Expr Double ->
  Expr Int64 ->
  Tab PINNState (Expr Double) ->
  Tab (IxSum PINNState PINNDiag) (Expr Double)
pinnAdamStep lr t st =
  let params = forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i)
      (lossVal, g) = valueAndGrad pinnPDELoss params
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = forIx @ParamIx (\i -> b1 * (m ! i) + (1.0 - b1) * (g ! i))
      newV = forIx @ParamIx (\i -> b2 * (v ! i) + (1.0 - b2) * (g ! i) * (g ! i))
      newParams =
        forIx @ParamIx $ \i ->
          (params ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
      nextSt =
        forIx @PINNState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParams ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @PINNDiag [lossVal, norm g]
   in concatTab nextSt diag

evalFinalPINN ::
  VectorTab NParams (Expr Double) ->
  Tab (IxSum IxUnit (IxProd (IxFin 2) (IxProd (IxFin 32) (IxFin 32)))) (Expr Double)
evalFinalPINN params =
  let lossTab = forIx @IxUnit (\_ -> pinnPDELoss params)
      xs32 = forIx @(IxProd (IxFin 32) (IxFin 32)) (\(IxPair _ (IxOrd col)) -> castT col / 31.0)
      ys32 = forIx @(IxProd (IxFin 32) (IxFin 32)) (\(IxPair (IxOrd row) _) -> castT row / 31.0)
      predGrid = pinnAnsatzBatch params xs32 ys32
      grids =
        forIx @(IxProd (IxFin 2) (IxProd (IxFin 32) (IxFin 32))) $
          \(IxPair (IxOrd kind) rc) ->
            let predVal = predGrid ! rc
                exactVal = sin (lit pi * (xs32 ! rc)) * sin (lit pi * (ys32 ! rc))
             in select (kind .== 0) predVal (abs (predVal - exactVal))
   in concatTab lossTab grids

probeLaplacianAndTrace ::
  VectorTab NParams (Expr Double) ->
  VectorTab 2 (Expr Double) ->
  VectorTab 2 (Expr Double)
probeLaplacianAndTrace params xy =
  let (_, _, lap) = forwardLaplacian (pinnAnsatz params) xy
      h = hessian (pinnAnsatz params) xy
      trH = (h ! IxPair (IxConst 0) (IxConst 0)) + (h ! IxPair (IxConst 1) (IxConst 1))
   in tabFromList @(IxFin 2) [lap, trH]

initPINNParams :: Word64 -> VS.Vector Double
initPINNParams seed =
  let go (0 :: Int) _ acc = reverse acc
      go k g acc =
        let (u, g') = nextDouble g
         in go (k - 1) g' ((0.5 * (2.0 * u - 1.0)) : acc)
      raw = go 33 (mkSMGen seed) []
   in VS.fromList (take 32 raw ++ [0.8])

runPINNPoisson :: CommonOpts -> PINNConfig -> IO PINNResult
runPINNPoisson opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      p0 = initPINNParams seed
      probeXY = VS.fromList [0.37, 0.61 :: Double]
      dEnv = bindDim "Steps" (pinnSteps cfg) emptyDimEnv

  -- Probe forwardLaplacian vs tr(hessian) + Adam training + final field evaluation in ONE launch
  probeOut :&: diags :&: finalOut <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \pInit pXY ->
          let pOut = probeLaplacianAndTrace pInit pXY
              st0 =
                forIx @PINNState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (pInit ! j) 0.0
              (finSt, ds) =
                iterateSteps @(IxDyn "Steps")
                  (pinnAdamStep (lit (pinnLearningRate cfg)))
                  st0
              finP = forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j)
              fOut = evalFinalPINN finP
           in pOut :&: ds :&: fOut
      )
      p0
      probeXY
  let lapParityErr = abs ((probeOut VS.! 0) - (probeOut VS.! 1))
      finalLoss = finalOut VS.! 0
      fieldGrid = VS.slice 1 (32 * 32) finalOut
      errGrid = VS.slice (1 + 32 * 32) (32 * 32) finalOut
      l2Err = sqrt (VS.sum (VS.map (\e -> e * e) errGrid) / fromIntegral (VS.length errGrid))
      lInfErr = VS.maximum errGrid
      trace =
        [ (s, diags VS.! (2 * s), diags VS.! (2 * s + 1))
          | s <- [0 .. pinnSteps cfg - 1]
        ]
          ++ [(pinnSteps cfg, finalLoss, 0.0)]
      initLoss = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalLoss

  pure
    PINNResult
      { prInitialLoss = initLoss,
        prFinalLoss = finalLoss,
        prL2Error = l2Err,
        prLInfError = lInfErr,
        prLaplacianParityErr = lapParityErr,
        prFieldGrid = fieldGrid,
        prErrorGrid = errGrid,
        prTrace = trace
      }

runWith :: CommonOpts -> PINNConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runPINNPoisson opts cfg
  writeCSV
    (outDir </> "pinn_loss.csv")
    ["iter", "pde_loss", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- prTrace res]
  let maxF = max 1.0e-12 (VS.maximum (VS.map abs (prFieldGrid res)))
      maxE = max 1.0e-12 (VS.maximum (prErrorGrid res))
  writePNGViridis (outDir </> "pinn_solution.png") 32 32 (VS.map (/ maxF) (prFieldGrid res))
  writePNGViridis (outDir </> "pinn_error.png") 32 32 (VS.map (/ maxE) (prErrorGrid res))
  writeLineSVGWith
    (outDir </> "pinn_loss.svg")
    (defaultPlotConfig {plotTitle = "2D Poisson PINN Training (Forward Laplacian + Reverse AD)", plotXLabel = "Step", plotYLabel = "PDE MSE Loss"})
    [("PDE Loss", "#1f77b4", [(fromIntegral i, l) | (i, l, _) <- prTrace res])]
  putStrLn "=== Janus Example: 2D Poisson PINN (forwardLaplacian + grad) ==="
  printf "initial_pde_loss = %.6f\n" (prInitialLoss res)
  printf "final_pde_loss = %.6e\n" (prFinalLoss res)
  printf "l2_error_vs_exact = %.6e\n" (prL2Error res)
  printf "linf_error_vs_exact = %.6e\n" (prLInfError res)
  printf "forward_laplacian_vs_tr_hessian_err = %.3e\n" (prLaplacianParityErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultPINNConfig
