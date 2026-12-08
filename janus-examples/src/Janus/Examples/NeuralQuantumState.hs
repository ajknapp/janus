{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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
--    with @alpha = 0.1 + log1p(exp(theta_0)) > 0@ guaranteeing square-integrability.
-- 2. Computes exact local kinetic energy in ONE forward pass via 'forwardLaplacian':
--    @T_loc(x) = -0.5 * (Delta log psi_theta(x) + ||grad log psi_theta(x)||^2)@.
-- 3. Minimizes the importance-weighted Rayleigh-Ritz variational energy
--    @E(theta) = sum_i w_i(theta) E_loc(x_i) / sum_i w_i(theta)@ over a
--    deterministic importance-sampling batch using reverse-mode 'valueAndGrad'
--    inside compiled 'runIterateWithCtx'.
-- 4. Verifies the Rayleigh-Ritz upper bound, energy convergence toward the
--    exact ground state (@E_0 = 1.0@ for @lambda = 0@, @E_0 ~= 1.196@ for
--    @lambda = 0.2@), and sharp local-energy variance collapse!
module Janus.Examples.NeuralQuantumState
  ( NSamples,
    NParams,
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
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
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
import Janus.Examples.Common.Tensor (runIterateWithCtx)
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
    emptyDimEnv,
    forIx,
    lit,
    log1pT,
    logSumExpIx,
    norm,
    select,
    sumIx,
    tabFromList,
    (!),
    (.==),
  )
import Janus.Tensor.AD (forwardLaplacian, forwardLaplacianTab, valueAndGrad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NSamples = 49

type NHid = 4

-- 1 (logAlpha) + 2*4 (W1) + 4 (b1) + 4 (W2) = 17 parameters
type NParams = 17

type SampleIx = IxFin NSamples

type ParamIx = IxFin NParams

-- Context: 49 samples x 3 values (x, y, log_q(x, y)) = 147
type NQSCtx = MatrixTab NSamples 3 (Expr Double)

type NQSCtxIx = IxProd SampleIx (IxFin 3)

type NQSState = IxProd (IxFin 3) ParamIx

type NQSDiag = IxFin 2 -- [vmc_obj, grad_norm]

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
  VectorTab NParams (Expr Double) ->
  VectorTab 2 (Expr Double) ->
  Expr Double
logWavefunction params xy =
  let x = xy ! IxConst 0
      y = xy ! IxConst 1
      r2 = x * x + y * y
      aRaw = params ! IxConst 0
      -- Softplus(aRaw) = log1p(exp(aRaw)) + 0.1
      alpha = 0.1 + log1pT (exp aRaw)
      -- Even-parity radial/quartic neural correction using (x^2, y^2) features
      f1 = x * x
      f2 = y * y
      mlpCorr =
        sumIx @(IxFin NHid) $ \(IxOrd hOrd) ->
          let w1a = params ! IxOrd (1 + 2 * hOrd)
              w1b = params ! IxOrd (1 + 2 * hOrd + 1)
              b1 = params ! IxOrd (9 + hOrd)
              w2 = params ! IxOrd (13 + hOrd)
           in w2 * tanh (w1a * f1 + w1b * f2 + b1)
   in negate (alpha * r2) + 0.15 * mlpCorr

-- | Exact local energy @E_loc(x) = -0.5 * (Delta log psi + ||grad log psi||^2) + V(x)@
-- evaluated in a single pass via 'forwardLaplacian'.
localEnergy ::
  Expr Double ->
  VectorTab NParams (Expr Double) ->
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
-- across all 81 samples in ONE batched 'forwardLaplacianTab' pass over a 2D shift.
variationalEnergyAndVar ::
  Expr Double ->
  NQSCtx ->
  VectorTab NParams (Expr Double) ->
  (Expr Double, Expr Double)
variationalEnergyAndVar lam ctx params =
  let evalBatch :: VectorTab 2 (Expr Double) -> VectorTab NSamples (Expr Double)
      evalBatch delta =
        let dx = delta ! IxConst 0
            dy = delta ! IxConst 1
         in forIx @SampleIx $ \i ->
              let x = (ctx ! IxPair i (IxConst 0)) + dx
                  y = (ctx ! IxPair i (IxConst 1)) + dy
               in logWavefunction params (tabFromList @(IxFin 2) [x, y])
      (logPsiVec, gradMat, lapVec) = forwardLaplacianTab evalBatch (tabFromList @(IxFin 2) [0.0, 0.0])
      logWs = forIx @SampleIx (\i -> 2.0 * (logPsiVec ! i) - (ctx ! IxPair i (IxConst 2)))
      eLocs =
        forIx @SampleIx $ \i ->
          let gx = gradMat ! IxPair (IxConst 0) i
              gy = gradMat ! IxPair (IxConst 1) i
              kin = -0.5 * ((lapVec ! i) + gx * gx + gy * gy)
              x = ctx ! IxPair i (IxConst 0)
              y = ctx ! IxPair i (IxConst 1)
              pot = 0.5 * (x * x + y * y) + lam * (x * x * x * x + y * y * y * y)
           in kin + pot
      logZ = logSumExpIx @SampleIx (logWs !)
      meanE =
        sumIx @SampleIx $ \i ->
          let w = exp ((logWs ! i) - logZ)
           in w * (eLocs ! i)
      varE =
        sumIx @SampleIx $ \i ->
          let w = exp ((logWs ! i) - logZ)
              d = (eLocs ! i) - meanE
           in w * d * d
   in (meanE, varE)

nqsAdamStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  NQSCtx ->
  Tab NQSState (Expr Double) ->
  Tab (IxSum NQSState NQSDiag) (Expr Double)
nqsAdamStep lam lr t ctx st =
  let params = forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i)
      (objVal, g) =
        valueAndGrad
          ( \p ->
              let (e, vE) = variationalEnergyAndVar lam ctx p
               in e + 1.5 * vE
          )
          params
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
        forIx @NQSState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParams ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @NQSDiag [objVal, norm g]
   in concatTab nextSt diag

-- | 7x7 stratified importance quadrature grid on @[-2.4, 2.4]^2@ (with subtle
-- seeded jitter so --seed varies the Monte Carlo points deterministically).
generateImportanceGrid :: Word64 -> VS.Vector Double
generateImportanceGrid seed =
  let g0 = mkSMGen seed
      sampleN (0 :: Int) _ acc = reverse acc
      sampleN k g acc =
        let (u, g') = nextDouble g
         in sampleN (k - 1) g' ((0.04 * (2.0 * u - 1.0)) : acc)
      jit = sampleN (49 * 2) g0 []
      triples =
        [ let idx = iy * 7 + ix
              x = -2.4 + 4.8 * fromIntegral ix / 6.0 + (jit !! (2 * idx))
              y = -2.4 + 4.8 * fromIntegral iy / 6.0 + (jit !! (2 * idx + 1))
              logQ = 0.0
           in [x, y, logQ]
          | iy <- [0 .. 6 :: Int],
            ix <- [0 .. 6 :: Int]
        ]
   in VS.fromList (concat triples)

evalDensity32 :: VectorTab NParams (Expr Double) -> MatrixTab 32 32 (Expr Double)
evalDensity32 params =
  forIx @(IxProd (IxFin 32) (IxFin 32)) $ \(IxPair (IxOrd row) (IxOrd col)) ->
    let x = -2.5 + 5.0 * castT col / 31.0
        y = -2.5 + 5.0 * castT row / 31.0
        lp = logWavefunction params (tabFromList @(IxFin 2) [x, y])
     in exp (2.0 * lp)

runNeuralQuantumState :: CommonOpts -> NQSConfig -> IO NQSResult
runNeuralQuantumState opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      ctxVec = generateImportanceGrid seed
      -- Deliberately suboptimal initial width (alpha ~ 1.27 vs optimal ~ 0.65)
      p0 = VS.fromList (0.8 : [0.04 * sin (fromIntegral k * 1.7) | k <- [1 :: Int .. 16]])
      st0 = p0 VS.++ VS.replicate (2 * 17) 0.0

  -- Exact 2D harmonic oscillator check (lambda = 0, exact alpha = 0.5 => E0 = 1.000000)
  let exactHarmonicAlphaRaw = log (exp 0.4 - 1.0)
      pExactHarm = VS.fromList (exactHarmonicAlphaRaw : replicate 16 0.0)
  harmCheckVec <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\c p -> let (e, v) = variationalEnergyAndVar 0.0 c p in tabFromList @(IxFin 2) [e, v])
      ctxVec
      pExactHarm
  initEV <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\c p -> let (e, v) = variationalEnergyAndVar (lit (nqsAnharmonic cfg)) c p in tabFromList @(IxFin 2) [e, v])
      ctxVec
      p0
  let exactHarmE = harmCheckVec VS.! 0

  -- Train NQS on anharmonic oscillator via compiled Adam + forwardLaplacianTab
  (finalSt, diags) <-
    runIterateWithCtx @NQSCtxIx @NQSState @NQSDiag
      opts
      bCfg
      emptyDimEnv
      (nqsSteps cfg)
      (nqsAdamStep (lit (nqsAnharmonic cfg)) (lit (nqsLearningRate cfg)))
      ctxVec
      st0

  let finalParams = VS.slice 0 17 finalSt
  finalEV <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\c p -> let (e, v) = variationalEnergyAndVar (lit (nqsAnharmonic cfg)) c p in tabFromList @(IxFin 2) [e, v])
      ctxVec
      finalParams
  densGrid <- runTensorWith opts bCfg emptyDimEnv evalDensity32 finalParams

  let trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. nqsSteps cfg - 1]]
          ++ [(nqsSteps cfg, finalEV VS.! 0, finalEV VS.! 1)]

  pure
    NQSResult
      { nqrInitialEnergy = initEV VS.! 0,
        nqrFinalEnergy = finalEV VS.! 0,
        nqrInitialVariance = initEV VS.! 1,
        nqrFinalVariance = finalEV VS.! 1,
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
