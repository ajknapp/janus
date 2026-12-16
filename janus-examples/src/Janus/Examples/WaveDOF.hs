{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | General Second-Order Differential Operators via Forward DOF Propagation
-- ('forwardDOF', 'decomposeSymOperator', arXiv:2402.09730) in @Janus.Tensor@.
--
-- Demonstrates non-isotropic and indefinite symmetric 2nd-order differential
-- operators @L[u] = sum_{a,b} A_{ab} d^2 u / (dx_a dx_b)@ factored as
-- @A = L^T D L@ and propagated in a single forward pass without materializing
-- a Hessian:
--
-- 1. __Indefinite 1+1D D'Alembert Wave Operator__ (@Box u = u_tt - c^2 u_xx@,
--    Lorentzian metric @D = diag(+1, -1)@): trains a neural standing-wave
--    ansatz parameterized by structured HKD 'WaveParams' via reverse-mode
--    'valueAndGrad' and 'adAdamUpdate', minimizing @||Box u_theta||^2@ against
--    the exact D'Alembert solution @u*(t, x) = cos(pi c t) sin(pi x)@.
-- 2. __Anisotropic Cross-Derivative Operator__ (@A = [[1.4, 0.6], [0.6, 0.9]]@):
--    factors @A = L^T D L@ via 'decomposeSymOperator' and verifies single-pass
--    'forwardDOF' against explicit @tr(A * hessian u)@ to machine precision.
module Janus.Examples.WaveDOF
  ( NParams,
    WaveParams (..),
    waveTemplate,
    WaveDOFConfig (..),
    defaultWaveDOFConfig,
    WaveDOFResult (..),
    waveAnsatz,
    wavePDELoss,
    runWaveDOF,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Kind as K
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
    iterateSteps,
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
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adAdamUpdate,
    adNorm,
    adPackVec,
    adUnpackVec,
    decomposeSymOperator,
    ffmapDefault,
    ffoldMapDefault,
    forwardDOF,
    forwardDOFTab,
    gftraverse,
    gfzipWith,
    hessian,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NGrid = 16

type NHid = 8

type NParams = 33

type ParamIx = IxFin NParams

type WaveState = IxProd (IxFin 3) ParamIx

type WaveDiag = IxFin 2

-- | Structured HKD parameter record for the 1+1D wave PINN
-- (@W1 :: [8, 2]@, @b1 :: [8]@, @W2 :: [8]@, scalar @b2 :: Expr Double@).
data WaveParams (f :: K.Type -> K.Type) = WaveParams
  { wpW1 :: !(f (MatrixTab NHid 2 (Expr Double))),
    wpB1 :: !(f (VectorTab NHid (Expr Double))),
    wpW2 :: !(f (VectorTab NHid (Expr Double))),
    wpB2 :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor WaveParams where ffmap = ffmapDefault

instance FFoldable WaveParams where ffoldMap = ffoldMapDefault

instance FTraversable WaveParams where ftraverse = gftraverse

instance FZip WaveParams where fzipWith = gfzipWith

waveTemplate :: WaveParams ADVal
waveTemplate =
  WaveParams
    { wpW1 = ADTab (forIx (const 0.0)),
      wpB1 = ADTab (forIx (const 0.0)),
      wpW2 = ADTab (forIx (const 0.0)),
      wpB2 = ADExpr 0.0
    }

data WaveDOFConfig = WaveDOFConfig
  { wdWaveSpeed :: !Double,
    wdSteps :: !Int,
    wdLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultWaveDOFConfig :: WaveDOFConfig
defaultWaveDOFConfig =
  WaveDOFConfig
    { wdWaveSpeed = 0.75,
      wdSteps = 140,
      wdLearningRate = 0.04
    }

data WaveDOFResult = WaveDOFResult
  { wdrInitialLoss :: !Double,
    wdrFinalLoss :: !Double,
    wdrL2Error :: !Double,
    wdrWaveOperatorParityErr :: !Double,
    wdrAnisoOperatorParityErr :: !Double,
    wdrFieldGrid :: !(VS.Vector Double), -- 32x32
    wdrTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Hard-IC & Hard-BC standing wave ansatz on @(t, x) in [0, 1]^2@:
-- @u_theta(t, x) = sin(pi x) + t^2 * x * (1 - x) * MLP_theta(t, x)@.
waveAnsatz ::
  WaveParams ADVal ->
  VectorTab 2 (Expr Double) ->
  Expr Double
waveAnsatz (WaveParams (ADTab w1) (ADTab b1) (ADTab w2) (ADExpr b2)) tx =
  let t = tx ! IxConst 0
      x = tx ! IxConst 1
      tn = 2.0 * t - 1.0
      xn = 2.0 * x - 1.0
      mlpOut =
        b2
          + sumIx @(IxFin NHid)
            ( \h ->
                let w1t = w1 ! IxPair h (IxConst 0)
                    w1x = w1 ! IxPair h (IxConst 1)
                 in (w2 ! h) * tanh (w1t * tn + w1x * xn + (b1 ! h))
            )
   in sin (lit pi * x) + t * t * x * (1.0 - x) * mlpOut

-- | Batched standing wave ansatz using an explicit 'contract' readout
-- @mlpProj[p] = sum_h hid[p, h] * w2[h]@ (differentiated through 'dofContractIR').
waveAnsatzBatch ::
  forall dom.
  (IxSet dom) =>
  WaveParams ADVal ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double) ->
  Tab dom (Expr Double)
waveAnsatzBatch (WaveParams (ADTab w1) (ADTab b1) (ADTab w2) (ADExpr b2)) ts xs =
  let feats :: Tab (IxProd dom (IxFin 2)) (Expr Double)
      feats =
        forIx $ \(IxPair p (IxOrd k)) ->
          select (k .== 0) (2.0 * (ts ! p) - 1.0) (2.0 * (xs ! p) - 1.0)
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
        let t = ts ! p
            x = xs ! p
         in sin (lit pi * x) + t * t * x * (1.0 - x) * (b2 + (mlpProj ! p))

-- | Indefinite Lorentzian wave operator @A = diag(1, -c^2) = L^T D L@ with
-- @L = diag(1, c)@, @D = [1, -1]@.
waveFactorL :: Expr Double -> MatrixTab 2 2 (Expr Double)
waveFactorL c =
  forIx @(IxProd (IxFin 2) (IxFin 2)) $ \(IxPair (IxOrd r) (IxOrd k)) ->
    select (r .== 0) (select (k .== 0) 1.0 0.0) (select (k .== 1) c 0.0)

waveMetricD :: VectorTab 2 (Expr Double)
waveMetricD = tabFromList @(IxFin 2) [1.0, -1.0]

-- | Mean-squared D'Alembert PDE residual over @16 x 16 = 256@ space-time points
-- computed in ONE batched pass via 'forwardDOFTab' over a 2D shift @delta = [0, 0]@.
wavePDELoss :: Expr Double -> WaveParams ADVal -> Expr Double
wavePDELoss c params =
  let lWave = waveFactorL c
      dWave = waveMetricD
      evalBatch :: VectorTab 2 (Expr Double) -> MatrixTab NGrid NGrid (Expr Double)
      evalBatch delta =
        let dtShift = delta ! IxConst 0
            dxShift = delta ! IxConst 1
            ts = forIx @(IxProd (IxFin NGrid) (IxFin NGrid)) (\(IxPair (IxOrd it) _) -> (castT it + 0.5) / 16.0 + dtShift)
            xs = forIx @(IxProd (IxFin NGrid) (IxFin NGrid)) (\(IxPair _ (IxOrd ix)) -> (castT ix + 1.0) / 17.0 + dxShift)
         in waveAnsatzBatch params ts xs
      (_, _, boxGrid) = forwardDOFTab lWave dWave evalBatch (tabFromList @(IxFin 2) [0.0, 0.0])
      totalSq = sumIx @(IxProd (IxFin NGrid) (IxFin NGrid)) (\ij -> let b = boxGrid ! ij in b * b)
   in totalSq / 256.0

waveAdamStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab WaveState (Expr Double) ->
  Tab (IxSum WaveState WaveDiag) (Expr Double)
waveAdamStep c lr t st =
  let params = adUnpackVec waveTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec waveTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec waveTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i))
      (lossVal, g) = valueAndGrad (wavePDELoss c) params
      (newParams, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t params m v g
      newParamsVec = adPackVec @NParams newParams
      newMVec = adPackVec @NParams newM
      newVVec = adPackVec @NParams newV
      nextSt =
        forIx @WaveState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParamsVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @WaveDiag [lossVal, adNorm g]
   in concatTab nextSt diag

probeDOFBundle ::
  Tab (IxProd (IxFin 2) (IxProd (IxFin 2) (IxFin 2))) (Expr Double) ->
  MatrixTab 2 2 (Expr Double) ->
  WaveParams ADVal ->
  VectorTab 2 (Expr Double) ->
  VectorTab 6 (Expr Double)
probeDOFBundle lPair dPair params tx =
  let lWave = forIx @(IxProd (IxFin 2) (IxFin 2)) (\rc -> lPair ! IxPair (IxConst 0) rc)
      lAniso = forIx @(IxProd (IxFin 2) (IxFin 2)) (\rc -> lPair ! IxPair (IxConst 1) rc)
      dWave = forIx @(IxFin 2) (\k -> dPair ! IxPair (IxConst 0) k)
      dAniso = forIx @(IxFin 2) (\k -> dPair ! IxPair (IxConst 1) k)
      (_, _, sWave) = forwardDOF @(IxFin 2) lWave dWave (waveAnsatz params) tx
      (_, _, sAniso) = forwardDOF @(IxFin 2) lAniso dAniso (waveAnsatz params) tx
      h = hessian (waveAnsatz params) tx
   in tabFromList @(IxFin 6)
        [ sWave,
          sAniso,
          h ! IxPair (IxConst 0) (IxConst 0),
          h ! IxPair (IxConst 0) (IxConst 1),
          h ! IxPair (IxConst 1) (IxConst 0),
          h ! IxPair (IxConst 1) (IxConst 1)
        ]

evalFinalWave ::
  Expr Double ->
  WaveParams ADVal ->
  Tab (IxSum (IxFin 2) (IxProd (IxFin 32) (IxFin 32))) (Expr Double)
evalFinalWave c params =
  let finLoss = wavePDELoss c params
      ts32 = forIx @(IxProd (IxFin 32) (IxFin 32)) (\(IxPair (IxOrd row) _) -> castT row / 31.0)
      xs32 = forIx @(IxProd (IxFin 32) (IxFin 32)) (\(IxPair _ (IxOrd col)) -> castT col / 31.0)
      fieldGrid = waveAnsatzBatch params ts32 xs32
      l2Err =
        sqrt $
          sumIx @(IxProd (IxFin 32) (IxFin 32))
            ( \ij@(IxPair (IxOrd row) (IxOrd col)) ->
                let t = castT row / 31.0
                    x = castT col / 31.0
                    exactVal = cos (lit pi * c * t) * sin (lit pi * x)
                    d = (fieldGrid ! ij) - exactVal
                 in d * d
            )
            / 1024.0
   in concatTab (tabFromList @(IxFin 2) [finLoss, l2Err]) fieldGrid

initWaveParams :: Word64 -> VS.Vector Double
initWaveParams seed =
  let go (0 :: Int) _ acc = reverse acc
      go k g acc =
        let (u, g') = nextDouble g
         in go (k - 1) g' ((0.4 * (2.0 * u - 1.0)) : acc)
   in VS.fromList (go 33 (mkSMGen seed) [])

runWaveDOF :: CommonOpts -> WaveDOFConfig -> IO WaveDOFResult
runWaveDOF opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      cVal = wdWaveSpeed cfg
      p0 = initWaveParams seed
      probeTX = VS.fromList [0.43, 0.62 :: Double]
      aWaveList = [1.0, 0.0, 0.0, -(cVal * cVal)]
      (_, lWaveList, dWaveList) = decomposeSymOperator 2 1.0e-12 aWaveList
      aAnisoList = [1.4, 0.6, 0.6, 0.9]
      (_, lAnisoList, dAnisoList) = decomposeSymOperator 2 1.0e-12 aAnisoList
      lPairVec = VS.fromList (lWaveList ++ lAnisoList)
      dPairVec = VS.fromList (dWaveList ++ dAnisoList)
      dEnv = bindDim "Steps" (wdSteps cfg) emptyDimEnv

  -- Operator parity probes + Adam training + final wave grid in ONE launch
  probeOut :&: diags :&: finalOut <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \lPair dPair pInit tx ->
          let pInitRec = adUnpackVec waveTemplate pInit
              pOut = probeDOFBundle lPair dPair pInitRec tx
              st0 =
                forIx @WaveState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (pInit ! j) 0.0
              (finSt, ds) =
                iterateSteps @(IxDyn "Steps")
                  (waveAdamStep (lit cVal) (lit (wdLearningRate cfg)))
                  st0
              finP = adUnpackVec waveTemplate (forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j))
              fOut = evalFinalWave (lit cVal) finP
           in pOut :&: ds :&: fOut
      )
      lPairVec
      dPairVec
      p0
      probeTX
  let dofWave = probeOut VS.! 0
      dofAniso = probeOut VS.! 1
      trAH aList = sum [aList !! k * (probeOut VS.! (2 + k)) | k <- [0 .. 3]]
      waveParityErr = abs (dofWave - trAH aWaveList)
      anisoParityErr = abs (dofAniso - trAH aAnisoList)
      finalLoss = finalOut VS.! 0
      l2Err = finalOut VS.! 1
      fieldGrid = VS.slice 2 (32 * 32) finalOut
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. wdSteps cfg - 1]]
          ++ [(wdSteps cfg, finalLoss, 0.0)]
      initLoss = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalLoss

  pure
    WaveDOFResult
      { wdrInitialLoss = initLoss,
        wdrFinalLoss = finalLoss,
        wdrL2Error = l2Err,
        wdrWaveOperatorParityErr = waveParityErr,
        wdrAnisoOperatorParityErr = anisoParityErr,
        wdrFieldGrid = fieldGrid,
        wdrTrace = trace
      }

runWith :: CommonOpts -> WaveDOFConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runWaveDOF opts cfg
  writeCSV
    (outDir </> "wave_dof_training.csv")
    ["iter", "pde_loss", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- wdrTrace res]
  let fMin = VS.minimum (wdrFieldGrid res)
      fMax = VS.maximum (wdrFieldGrid res)
      spanF = max 1.0e-12 (fMax - fMin)
  writePNGViridis (outDir </> "wave_field.png") 32 32 (VS.map (\v -> (v - fMin) / spanF) (wdrFieldGrid res))
  writeLineSVGWith
    (outDir </> "wave_dof_training.svg")
    (defaultPlotConfig {plotTitle = "1+1D Wave Equation PINN via Forward DOF", plotXLabel = "Step", plotYLabel = "D'Alembert PDE Loss"})
    [("Wave PDE Loss", "#1f77b4", [(fromIntegral i, l) | (i, l, _) <- wdrTrace res])]
  putStrLn "=== Janus Example: Indefinite Wave & Anisotropic Operators (forwardDOF + decomposeSymOperator) ==="
  printf "wave_operator_dof_vs_trAH_err = %.3e\n" (wdrWaveOperatorParityErr res)
  printf "aniso_operator_dof_vs_trAH_err = %.3e\n" (wdrAnisoOperatorParityErr res)
  printf "initial_pde_loss = %.6f\n" (wdrInitialLoss res)
  printf "final_pde_loss = %.6e\n" (wdrFinalLoss res)
  printf "l2_error_vs_dalembert_exact = %.6e\n" (wdrL2Error res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultWaveDOFConfig
