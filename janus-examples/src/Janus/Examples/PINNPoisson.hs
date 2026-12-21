{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | 2D Physics-Informed Neural Network (PINN) for the Poisson PDE via
-- Single-Pass Forward-on-Laplacian ('forwardLaplacian', arXiv:2402.09730)
-- composed with reverse-mode 'valueAndGrad' in @Janus.Tensor@.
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
--    @u_theta(x, y) = 16 * x*(1-x) * y*(1-y) * MLP_theta(x, y)@ parameterized
--    by a plain 'Generic' record 'PINNParams'.
-- 2. Computes @Delta u_theta(x, y)@ at every collocation point in a single
--    forward pass via 'forwardLaplacian' (directly over @(Expr Double, Expr Double)@)
--    and 'forwardLaplacianTab' (never materializing a Hessian).
-- 3. Composes 'forwardLaplacianTab' directly inside reverse-mode 'valueAndGrad'
--    over 'PINNParams' and runs compiled Adam training via 'adamStepDefault'.
-- 4. Cross-checks 'forwardLaplacian' against @tr(hessian)@ to machine
--    precision and renders both the learned field and pointwise error as PNGs.
module Janus.Examples.PINNPoisson
  ( NGrid,
    NParams,
    PINNParams (..),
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
import GHC.Generics (Generic)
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
    ind1,
    ind2,
    iterateWith,
    letTab,
    lit,
    select,
    sumIx,
    sumOver,
    tabFromList,
    (!),
    (.*),
    (:&:) (..),
    (.==),
  )
import Janus.Tensor.AD
  ( AdamState (..),
    adamStepDefault,
    forwardLaplacian,
    forwardLaplacianTab,
    hessian,
    initAdam,
    l2Norm,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NGrid = 16

type NHid = 8

-- 2*8 (W1) + 8 (b1) + 8 (W2) + 1 (b2) = 33 parameters
type NParams = 33

type PINNDiag = IxFin 2

-- | Parameter record for the 2D Poisson PINN:
-- @W1 :: [8, 2]@, @b1 :: [8]@, @W2 :: [8]@, and scalar @b2 :: Expr Double@ (33 params).
data PINNParams = PINNParams
  { pinnW1 :: !(MatrixTab NHid 2 (Expr Double)),
    pinnB1 :: !(VectorTab NHid (Expr Double)),
    pinnW2 :: !(VectorTab NHid (Expr Double)),
    pinnB2 :: !(Expr Double)
  }
  deriving stock (Generic)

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

-- | Hard-Dirichlet neural ansatz @u_theta(x, y) = 16 x(1-x) y(1-y) MLP_theta(x, y)@
-- parameterized by 'PINNParams' and a coordinate pair @(x, y)@.
pinnAnsatz ::
  PINNParams ->
  (Expr Double, Expr Double) ->
  Expr Double
pinnAnsatz (PINNParams w1 b1 w2 b2) (x, y) =
  let xn = 2.0 * x - 1.0
      yn = 2.0 * y - 1.0
      mlpOut =
        b2
          + sumIx @(IxFin NHid)
            ( \h ->
                let w1x = w1 ! IxPair h (IxConst 0)
                    w1y = w1 ! IxPair h (IxConst 1)
                 in (w2 ! h) * tanh (w1x * xn + w1y * yn + (b1 ! h))
            )
   in 16.0 * x * (1.0 - x) * y * (1.0 - y) * mlpOut

-- | Batched hard-Dirichlet neural ansatz using an explicit 'contract' readout
-- @mlpProj[p] = sum_h hid[p, h] * w2[h]@ (differentiated through 'dofContractIR').
pinnAnsatzBatch ::
  forall dom.
  (IxSet dom) =>
  PINNParams ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double)
pinnAnsatzBatch (PINNParams w1 b1 w2 b2) xs ys =
  let feats :: Tab (IxProd dom (IxFin 2)) (Expr Double)
      feats =
        forIx $ \(IxPair p (IxOrd k)) ->
          select (k .== 0) (2.0 * (xs ! p) - 1.0) (2.0 * (ys ! p) - 1.0)
      onesDom :: Tab dom (Expr Double)
      onesDom = forIx @dom (\_ -> (1.0 :: Expr Double))
      lin1 :: Tab (IxProd dom (IxFin NHid)) (Expr Double)
      lin1 =
        contract $ \(p :: Axis dom) (h :: Axis (IxFin NHid)) ->
          sumOver $ \(k :: Axis (IxFin 2)) ->
            ind2 feats p k .* ind w1 h k
      b1Mat :: Tab (IxProd dom (IxFin NHid)) (Expr Double)
      b1Mat =
        contract $ \(p :: Axis dom) (h :: Axis (IxFin NHid)) ->
          ind1 onesDom p .* ind b1 h
      hid :: Tab (IxProd dom (IxFin NHid)) (Expr Double)
      hid = letTab $ forIx $ \ph -> tanh ((lin1 ! ph) + (b1Mat ! ph))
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
pinnPDELoss :: PINNParams -> Expr Double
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
  AdamState PINNParams ->
  (AdamState PINNParams, VectorTab 2 (Expr Double))
pinnAdamStep lr t st =
  let (lossVal, g) = valueAndGrad pinnPDELoss (adamParams st)
      nextSt = adamStepDefault lr t st g
      diag = tabFromList @PINNDiag [lossVal, l2Norm g]
   in (nextSt, diag)

evalFinalPINN ::
  PINNParams ->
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
  PINNParams ->
  VectorTab 2 (Expr Double) ->
  VectorTab 2 (Expr Double)
probeLaplacianAndTrace params xy =
  let (_, _, lap) = forwardLaplacian (pinnAnsatz params) (xy ! IxConst 0, xy ! IxConst 1)
      h = hessian (\pt -> pinnAnsatz params (pt ! IxConst 0, pt ! IxConst 1)) xy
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
      ( \(pInit :: PINNParams) pXY ->
          let pOut = probeLaplacianAndTrace pInit pXY
              (finSt, ds) =
                iterateWith @(IxDyn "Steps")
                  (pinnAdamStep (lit (pinnLearningRate cfg)))
                  (initAdam pInit)
              fOut = evalFinalPINN (adamParams finSt)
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
