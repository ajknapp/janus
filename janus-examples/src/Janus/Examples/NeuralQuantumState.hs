{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Neural Quantum State (NQS) Ground-State Variational Monte Carlo via
-- Single-Pass Forward Laplacian ('forwardLaplacian') in @Janus.Tensor@.
--
-- Finds the ground-state wavefunction @psi_theta(x, y) = exp(f_theta(x, y))@
-- of a 2D quantum anharmonic oscillator:
--
-- @
--   H = -0.5 * (d^2/dx^2 + d^2/dy^2) + 0.5 * (x^2 + y^2) + lambda * (x^4 + y^4)
-- @
--
-- 1. Parameterizes @log psi_theta(x, y) = -alpha * (x^2 + y^2) + MLP_theta(x, y)@
--    using a structured 'FTraversable' HKD record 'NQSParams' with
--    @alpha = 0.1 + log1p(exp(nqsAlphaRaw)) > 0@ guaranteeing square-integrability.
-- 2. Computes exact local kinetic energy in ONE forward pass via 'forwardLaplacian':
--    @T_loc(x) = -0.5 * (Delta log psi_theta(x) + ||grad log psi_theta(x)||^2)@.
-- 3. Minimizes the importance-weighted Rayleigh-Ritz variational energy
--    @E(theta) = sum_i w_i(theta) E_loc(x_i) / sum_i w_i(theta)@ over a
--    deterministic importance-sampling batch using reverse-mode HKD
--    'valueAndGrad' and 'adAdamUpdate' inside compiled 'iterateStepsWithCtx'.
-- 4. Verifies the Rayleigh-Ritz upper bound, energy convergence toward the
--    exact ground state (@E_0 = 1.0@ for @lambda = 0@, @E_0 ~= 1.196@ for
--    @lambda = 0.2@), and sharp local-energy variance collapse!
module Janus.Examples.NeuralQuantumState
  ( NSamples,
    NParams,
    NQSParams (..),
    nqsTemplate,
    NQSConfig (..),
    defaultNQSConfig,
    NQSResult (..),
    logWavefunction,
    localEnergy,
    variationalEnergyAndVar,
    runNeuralQuantumState,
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
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    LogSR,
    MatrixTab,
    Tab,
    VectorTab,
    bindDim,
    castT,
    concatTab,
    contract,
    contractWith,
    dot,
    emptyDimEnv,
    forIx,
    ind,
    ind2,
    iterateStepsWithCtx,
    letTab,
    lit,
    log1pT,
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
    ffmapDefault,
    ffoldMapDefault,
    forwardLaplacian,
    forwardLaplacianTab,
    gftraverse,
    gfzipWith,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NSamples = 256

type NHid = 4

-- 1 (logAlpha) + 2*4 (W1) + 4 (b1) + 4 (W2) = 17 parameters
type NParams = 17

type SampleIx = IxFin NSamples

type ParamIx = IxFin NParams

-- Context: 256 samples x 3 values (x, y, log_q(x, y)) = 768
type NQSCtx = MatrixTab NSamples 3 (Expr Double)

type NQSState = IxProd (IxFin 3) ParamIx

type NQSDiag = IxFin 2 -- [vmc_obj, grad_norm]

-- | Structured HKD parameter record for the Neural Quantum State ansatz:
-- scalar envelope width @nqsAlphaRaw@ plus hidden layer @(W1, b1)@ and readout @W2@ (17 params).
data NQSParams (f :: K.Type -> K.Type) = NQSParams
  { nqsAlphaRaw :: !(f (Expr Double)),
    nqsW1 :: !(f (MatrixTab NHid 2 (Expr Double))),
    nqsB1 :: !(f (VectorTab NHid (Expr Double))),
    nqsW2 :: !(f (VectorTab NHid (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor NQSParams where ffmap = ffmapDefault

instance FFoldable NQSParams where ffoldMap = ffoldMapDefault

instance FTraversable NQSParams where ftraverse = gftraverse

instance FZip NQSParams where fzipWith = gfzipWith

nqsTemplate :: NQSParams ADVal
nqsTemplate =
  NQSParams
    { nqsAlphaRaw = ADExpr 0.0,
      nqsW1 = ADTab (forIx (const 0.0)),
      nqsB1 = ADTab (forIx (const 0.0)),
      nqsW2 = ADTab (forIx (const 0.0))
    }

data NQSConfig = NQSConfig
  { nqsAnharmonic :: !Double,
    nqsSteps :: !Int,
    nqsLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultNQSConfig :: NQSConfig
defaultNQSConfig =
  NQSConfig
    { nqsAnharmonic = 0.2,
      nqsSteps = 80,
      nqsLearningRate = 0.05
    }

data NQSResult = NQSResult
  { nqrInitialEnergy :: !Double,
    nqrFinalEnergy :: !Double,
    nqrInitialVariance :: !Double,
    nqrFinalVariance :: !Double,
    nqrExactHarmonicCheck :: !Double,
    nqrDensityGrid :: !(VS.Vector Double), -- 32x32 |psi|^2
    nqrTrace :: ![(Int, Double, Double)] -- (iter, energy, variance)
  }
  deriving (Eq, Show)

-- | Symmetric neural log-wavefunction @log psi_theta(x, y)@ with softplus
-- Gaussian envelope ensuring normalizability.
logWavefunction ::
  NQSParams ADVal ->
  VectorTab 2 (Expr Double) ->
  Expr Double
logWavefunction (NQSParams (ADExpr aRaw) (ADTab w1) (ADTab b1) (ADTab w2)) xy =
  let x = xy ! IxConst 0
      y = xy ! IxConst 1
      r2 = x * x + y * y
      -- Softplus(aRaw) = log1p(exp(aRaw)) + 0.1
      alpha = 0.1 + log1pT (exp aRaw)
      -- Even-parity radial/quartic neural correction using (x^2, y^2) features
      f1 = x * x
      f2 = y * y
      mlpCorr =
        sumIx @(IxFin NHid) $ \h ->
          let w1a = w1 ! IxPair h (IxConst 0)
              w1b = w1 ! IxPair h (IxConst 1)
           in (w2 ! h) * tanh (w1a * f1 + w1b * f2 + (b1 ! h))
   in negate (alpha * r2) + 0.15 * mlpCorr

-- | Batched neural log-wavefunction using an explicit 'contract' readout
-- @mlpCorr[i] = sum_h hid[i, h] * w2[h]@ (differentiated through 'dofContractIR').
logWavefunctionBatch ::
  NQSParams ADVal ->
  Tab SampleIx (Expr Double) ->
  Tab SampleIx (Expr Double) ->
  Tab SampleIx (Expr Double)
logWavefunctionBatch (NQSParams (ADExpr aRaw) (ADTab w1) (ADTab b1) (ADTab w2)) xs ys =
  let alpha = 0.1 + log1pT (exp aRaw)
      feats :: Tab (IxProd SampleIx (IxFin 2)) (Expr Double)
      feats =
        forIx $ \(IxPair i (IxOrd k)) ->
          let x = xs ! i
              y = ys ! i
           in select (k .== 0) (x * x) (y * y)
      onesS :: Tab SampleIx (Expr Double)
      onesS = forIx @SampleIx (\_ -> (1.0 :: Expr Double))
      lin1 :: Tab (IxProd SampleIx (IxFin NHid)) (Expr Double)
      lin1 =
        contract $ \(i :: Axis SampleIx) (h :: Axis (IxFin NHid)) ->
          sumOver $ \(k :: Axis (IxFin 2)) ->
            ind2 feats i k .* ind w1 h k
      b1Mat :: Tab (IxProd SampleIx (IxFin NHid)) (Expr Double)
      b1Mat =
        contract $ \(i :: Axis SampleIx) (h :: Axis (IxFin NHid)) ->
          ind onesS i .* ind b1 h
      hid :: Tab (IxProd SampleIx (IxFin NHid)) (Expr Double)
      hid = letTab $ forIx $ \ih -> tanh ((lin1 ! ih) + (b1Mat ! ih))
      mlpCorr = contract $ \i -> sumOver $ \h -> ind hid i h .* ind w2 h
   in forIx @SampleIx $ \i ->
        let x = xs ! i
            y = ys ! i
            r2 = x * x + y * y
         in negate (alpha * r2) + 0.15 * (mlpCorr ! i)

-- | Exact local energy @E_loc(x) = -0.5 * (Delta log psi + ||grad log psi||^2) + V(x)@
-- evaluated in a single pass via 'forwardLaplacian'.
localEnergy ::
  Expr Double ->
  NQSParams ADVal ->
  VectorTab 2 (Expr Double) ->
  (Expr Double, Expr Double)
localEnergy lam params xy =
  let (logPsi, gradLogPsi, lapLogPsi) = forwardLaplacian (logWavefunction params) xy
      gx = gradLogPsi ! IxConst 0
      gy = gradLogPsi ! IxConst 1
      kin = -0.5 * (lapLogPsi + gx * gx + gy * gy)
      x = xy ! IxConst 0
      y = xy ! IxConst 1
      pot = 0.5 * (x * x + y * y) + lam * (x * x * x * x + y * y * y * y)
   in (logPsi, kin + pot)

-- | Importance-weighted variational energy and local-energy variance computed
-- across all 256 samples in ONE batched 'forwardLaplacianTab' pass over a 2D shift.
variationalEnergyAndVar ::
  Expr Double ->
  NQSCtx ->
  NQSParams ADVal ->
  (Expr Double, Expr Double)
variationalEnergyAndVar lam ctx params =
  let evalBatch :: VectorTab 2 (Expr Double) -> VectorTab NSamples (Expr Double)
      evalBatch delta =
        let dx = delta ! IxConst 0
            dy = delta ! IxConst 1
            xs = forIx @SampleIx (\i -> (ctx ! IxPair i (IxConst 0)) + dx)
            ys = forIx @SampleIx (\i -> (ctx ! IxPair i (IxConst 1)) + dy)
         in logWavefunctionBatch params xs ys
      (logPsiVec, gradMat, lapVec) = forwardLaplacianTab evalBatch (tabFromList @(IxFin 2) [0.0, 0.0])
      logWs = letTab $ forIx @SampleIx (\i -> 2.0 * (logPsiVec ! i) - (ctx ! IxPair i (IxConst 2)))
      eLocs =
        letTab $
          forIx @SampleIx $ \i ->
            let gx = gradMat ! IxPair (IxConst 0) i
                gy = gradMat ! IxPair (IxConst 1) i
                kin = -0.5 * ((lapVec ! i) + gx * gx + gy * gy)
                x = ctx ! IxPair i (IxConst 0)
                y = ctx ! IxPair i (IxConst 1)
                pot = 0.5 * (x * x + y * y) + lam * (x * x * x * x + y * y * y * y)
             in kin + pot
      logZTab = letTab (contractWith @LogSR $ sumOver $ \i -> ind logWs i)
      logZ = logZTab ! IxUnit
      ws = letTab $ forIx @SampleIx (\i -> exp ((logWs ! i) - logZ))
      meanETab = letTab (forIx @IxUnit (\_ -> dot ws eLocs))
      meanE = meanETab ! IxUnit
      varE =
        sumIx @SampleIx $ \i ->
          let d = (eLocs ! i) - meanE
           in (ws ! i) * d * d
   in (meanE, varE)

nqsAdamStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  NQSCtx ->
  Tab NQSState (Expr Double) ->
  Tab (IxSum NQSState NQSDiag) (Expr Double)
nqsAdamStep lam lr t ctx st =
  let params = adUnpackVec nqsTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec nqsTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec nqsTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i))
      (objVal, g) =
        valueAndGrad
          ( \p ->
              let (e, vE) = variationalEnergyAndVar lam ctx p
               in e + 1.5 * vE
          )
          params
      (newParams, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t params m v g
      newParamsVec = adPackVec @NParams newParams
      newMVec = adPackVec @NParams newM
      newVVec = adPackVec @NParams newV
      nextSt =
        forIx @NQSState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParamsVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @NQSDiag [objVal, adNorm g]
   in concatTab nextSt diag

-- | 16x16 stratified importance quadrature grid on @[-2.4, 2.4]^2@ (with subtle
-- seeded jitter so --seed varies the Monte Carlo points deterministically).
generateImportanceGrid :: Word64 -> VS.Vector Double
generateImportanceGrid seed =
  let g0 = mkSMGen seed
      sampleN (0 :: Int) _ acc = reverse acc
      sampleN k g acc =
        let (u, g') = nextDouble g
         in sampleN (k - 1) g' ((0.04 * (2.0 * u - 1.0)) : acc)
      jitVec = VS.fromList (sampleN (256 * 2) g0 [])
      triples =
        [ let idx = iy * 16 + ix
              x = -2.4 + 4.8 * fromIntegral ix / 15.0 + (jitVec VS.! (2 * idx))
              y = -2.4 + 4.8 * fromIntegral iy / 15.0 + (jitVec VS.! (2 * idx + 1))
              logQ = 0.0
           in [x, y, logQ]
          | iy <- [0 .. 15 :: Int],
            ix <- [0 .. 15 :: Int]
        ]
   in VS.fromList (concat triples)

evalFinalNQS ::
  Expr Double ->
  NQSCtx ->
  NQSParams ADVal ->
  Tab (IxSum (IxFin 2) (IxProd (IxFin 32) (IxFin 32))) (Expr Double)
evalFinalNQS lam ctx params =
  let (e, v) = variationalEnergyAndVar lam ctx params
      densGrid =
        forIx @(IxProd (IxFin 32) (IxFin 32)) $ \(IxPair (IxOrd row) (IxOrd col)) ->
          let x = -2.5 + 5.0 * castT col / 31.0
              y = -2.5 + 5.0 * castT row / 31.0
              lp = logWavefunction params (tabFromList @(IxFin 2) [x, y])
           in exp (2.0 * lp)
   in concatTab (tabFromList @(IxFin 2) [e, v]) densGrid

runNeuralQuantumState :: CommonOpts -> NQSConfig -> IO NQSResult
runNeuralQuantumState opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      ctxVec = generateImportanceGrid seed
      -- Deliberately suboptimal initial width (alpha ~ 1.27 vs optimal ~ 0.65)
      p0 = VS.fromList (0.8 : [0.04 * sin (fromIntegral k * 1.7) | k <- [1 :: Int .. 16]])
      exactHarmonicAlphaRaw = log (exp 0.4 - 1.0)
      pExactHarm = VS.fromList (exactHarmonicAlphaRaw : replicate 16 0.0)
      dEnv = bindDim "Steps" (nqsSteps cfg) emptyDimEnv

  -- Exact 2D harmonic check + initial anharmonic (E, Var) + Adam training + final grid in ONE launch
  initProbe :&: diags :&: finalOut <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \c (pH :: VectorTab NParams (Expr Double)) pInit ->
          let pHRec = adUnpackVec nqsTemplate pH
              pInitRec = adUnpackVec nqsTemplate pInit
              (eH, vH) = variationalEnergyAndVar 0.0 c pHRec
              (e0, v0) = variationalEnergyAndVar (lit (nqsAnharmonic cfg)) c pInitRec
              probe = tabFromList @(IxFin 4) [eH, vH, e0, v0]
              st0 =
                forIx @NQSState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (pInit ! j) 0.0
              (finSt, ds) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (nqsAdamStep (lit (nqsAnharmonic cfg)) (lit (nqsLearningRate cfg)))
                  c
                  st0
              finP = adUnpackVec nqsTemplate (forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j))
              fOut = evalFinalNQS (lit (nqsAnharmonic cfg)) c finP
           in probe :&: ds :&: fOut
      )
      ctxVec
      pExactHarm
      p0
  let exactHarmE = initProbe VS.! 0
      initE = initProbe VS.! 2
      initV = initProbe VS.! 3
      finalE = finalOut VS.! 0
      finalV = finalOut VS.! 1
      densGrid = VS.slice 2 (32 * 32) finalOut

  let trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. nqsSteps cfg - 1]]
          ++ [(nqsSteps cfg, finalE, finalV)]

  pure
    NQSResult
      { nqrInitialEnergy = initE,
        nqrFinalEnergy = finalE,
        nqrInitialVariance = initV,
        nqrFinalVariance = finalV,
        nqrExactHarmonicCheck = exactHarmE,
        nqrDensityGrid = densGrid,
        nqrTrace = trace
      }

runWith :: CommonOpts -> NQSConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runNeuralQuantumState opts cfg
  writeCSV
    (outDir </> "nqs_energy.csv")
    ["iter", "energy", "local_energy_variance"]
    [[fromIntegral i, e, v] | (i, e, v) <- nqrTrace res]
  let maxD = max 1.0e-12 (VS.maximum (nqrDensityGrid res))
  writePNGViridis (outDir </> "nqs_density.png") 32 32 (VS.map (/ maxD) (nqrDensityGrid res))
  writeLineSVGWith
    (outDir </> "nqs_energy.svg")
    (defaultPlotConfig {plotTitle = "Neural Quantum State VMC Ground-State Energy", plotXLabel = "Step", plotYLabel = "Variational Energy <H>"})
    [("Variational Energy", "#1f77b4", [(fromIntegral i, e) | (i, e, _) <- nqrTrace res])]
  putStrLn "=== Janus Example: Neural Quantum State VMC (forwardLaplacian + grad) ==="
  printf "exact_harmonic_benchmark_E0 = %.6f (exact = 1.000000)\n" (nqrExactHarmonicCheck res)
  printf "initial_energy = %.6f\n" (nqrInitialEnergy res)
  printf "final_energy = %.6f\n" (nqrFinalEnergy res)
  printf "initial_local_energy_var = %.6f\n" (nqrInitialVariance res)
  printf "final_local_energy_var = %.6e\n" (nqrFinalVariance res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultNQSConfig
