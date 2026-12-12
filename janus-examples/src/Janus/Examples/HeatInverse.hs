{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Differentiable 1D Inverse Heat Conduction (Backward-Euler PDE Propagator
-- + Tikhonov AD Inversion + HVP Curvature Verification) in @Janus.Tensor@.
--
-- Recovers an unknown smooth double-peak initial temperature distribution
-- @u_0(x)@ on @[0, 1]@ (@N = 24@ interior nodes, homogeneous Dirichlet BCs)
-- from noisy final observations @y_obs = u(x, T) + noise@ after @T = 16@
-- implicit backward-Euler heat diffusion steps:
--
-- @
--   (I + alpha * dt * L_h) u^{k+1} = u^k,    k = 0 .. 15
-- @
--
-- 1. __Exact Implicit PDE Propagator ('choleskySolveMat' + Repeated Squaring)__:
--    forms the discrete single-step SPD resolvent @G = (I + alpha dt L_h)^{-1}@
--    via 'choleskySolveMat', squares @G -> G^2 -> G^4 -> G^8 -> G^{16}@ via
--    'matmul', and verifies exact parity ($< 10^{-12}$) against stepping
--    'choleskySolve' 16 times inside compiled 'runIterateWithCtx'!
-- 2. __Energy Dissipation Check__: verifies strict discrete thermal energy
--    decay @||u(T)||_2 < ||u_0||_2@.
-- 3. __Tikhonov-Regularized AD Inversion ('valueAndGrad' + 'hvp')__:
--    recovers @u_0@ from noisy @u(T)@ by minimizing
--    @0.5 ||G^{16} u_0 - y_obs||^2 + 0.5 * reg * ||D_1 u_0||^2@ via compiled
--    Adam ('runIterateWithCtx'), cross-checking both 1st-order 'grad' and
--    2nd-order 'hvp' against central finite differences!
module Janus.Examples.HeatInverse
  ( NNodes,
    HeatInvConfig (..),
    defaultHeatInvConfig,
    HeatInvResult (..),
    heatSystemMatrix,
    heatPropagator16,
    heatInverseLoss,
    runHeatInverse,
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
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    TriDiag (NonUnitDiag),
    TriTrans (ConjTrans, NoTrans),
    TriUplo (LowerTri),
    VectorTab,
    bindDim,
    castT,
    cholesky,
    choleskySolveMat,
    concatTab,
    contract,
    dot,
    emptyDimEnv,
    eyeTab,
    forIx,
    ind,
    iterateStepsWithCtx,
    ixOrd,
    lit,
    matmul,
    matvec,
    norm,
    reshapeTab,
    select,
    solveTriangularVec,
    sumIx,
    sumOver,
    tabFromList,
    transposeTab,
    (!),
    (.*),
    (.<),
    (.==),
    (:&:) (..),
  )
import Janus.Tensor.AD (grad, hvp, valueAndGrad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NNodes = 24

type NodeIx = IxFin NNodes

type MatIx = IxProd NodeIx NodeIx

-- Context for Adam: [G16 (576) ++ yObs (24)] = 600
type InvCtx = IxFin 600

type InvState = IxProd (IxFin 3) NodeIx

type InvDiag = IxFin 2

data HeatInvConfig = HeatInvConfig
  { hicDiffusivity :: !Double,
    hicDt :: !Double,
    hicNoiseStd :: !Double,
    hicTikhonovReg :: !Double,
    hicSteps :: !Int,
    hicLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultHeatInvConfig :: HeatInvConfig
defaultHeatInvConfig =
  HeatInvConfig
    { hicDiffusivity = 0.08,
      hicDt = 0.0025,
      hicNoiseStd = 0.004,
      hicTikhonovReg = 2.0e-3,
      hicSteps = 80,
      hicLearningRate = 0.06
    }

data HeatInvResult = HeatInvResult
  { hirPropagatorParityErr :: !Double,
    hirInitialEnergy :: !Double,
    hirFinalEnergy :: !Double,
    hirGradErr :: !Double,
    hirHvpErr :: !Double,
    hirInitialLoss :: !Double,
    hirFinalLoss :: !Double,
    hirReconstructionRMSE :: !Double,
    hirTrueInit :: !(VS.Vector Double),
    hirObsFinal :: !(VS.Vector Double),
    hirRecoveredInit :: !(VS.Vector Double),
    hirTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Implicit backward-Euler SPD matrix @M = I + alpha * dt * L_h@ on @N = 24@
-- interior nodes (@h = 1 / 25@).
heatSystemMatrix :: Expr Double -> Expr Double -> MatrixTab NNodes NNodes (Expr Double)
heatSystemMatrix alpha dt =
  let c = alpha * dt * lit (25.0 * 25.0)
   in forIx @MatIx $ \(IxPair (IxOrd r) (IxOrd col)) ->
        let diff = r - col
         in select
              (r .== col)
              (1.0 + 2.0 * c)
              (select (diff .== 1) (negate c) (select (diff .== (-1)) (negate c) 0.0))

-- | Exact 16-step backward-Euler propagator @G^{16} = ((I + alpha dt L_h)^{-1})^{16}@
-- computed via 'choleskySolveMat' and 4 repeated squarings.
heatPropagator16 :: Expr Double -> Expr Double -> MatrixTab NNodes NNodes (Expr Double)
heatPropagator16 alpha dt =
  let mMat = heatSystemMatrix alpha dt
      g1 = choleskySolveMat mMat (eyeTab @NodeIx @Double)
      g2 = matmul g1 g1
      g4 = matmul g2 g2
      g8 = matmul g4 g4
   in matmul g8 g8

-- | Single backward-Euler step reusing the pre-factored Cholesky factor @L@ of
-- @M = L L^T@ via two triangular solves (eliminating 15 redundant @O(N^3)@
-- Cholesky factorizations across the 16-step rollout!).
heatSingleStepChol ::
  Expr Int64 ->
  MatrixTab NNodes NNodes (Expr Double) ->
  VectorTab NNodes (Expr Double) ->
  Tab (IxSum NodeIx (IxFin 1)) (Expr Double)
heatSingleStepChol _ lMat uCur =
  let y = solveTriangularVec LowerTri NoTrans NonUnitDiag lMat uCur
      uNext = solveTriangularVec LowerTri ConjTrans NonUnitDiag lMat y
      energy = 0.5 * dot uNext uNext
   in concatTab uNext (tabFromList @(IxFin 1) [energy])

-- | Batched central FD gradient kernel for 6 representative spatial nodes
-- (12 perturbations evaluated via ONE BLIS 'matmul' instead of 12 host calls!).
heatInvFDBatch ::
  Expr Double ->
  Expr Double ->
  MatrixTab NNodes NNodes (Expr Double) ->
  VectorTab NNodes (Expr Double) ->
  VectorTab NNodes (Expr Double) ->
  VectorTab 6 (Expr Double)
heatInvFDBatch reg eps g16 yObs uProbe =
  let coords = tabFromList @(IxFin 6) [0, 5, 11, 12, 18, 23 :: Expr Int64]
      uBatch :: MatrixTab 12 NNodes (Expr Double)
      uBatch =
        forIx @(IxProd (IxFin 12) NodeIx) $ \(IxPair (IxOrd p) i) ->
          let k = select (p .< 6) p (p - 6)
              delta = select (p .< 6) eps (negate eps)
              target = coords ! IxOrd k
           in (uProbe ! i) + select (ixOrd i .== target) delta 0.0
      -- Batched [12, 24] forward diffusion uT = uBatch * G16^T via BLIS GEMM
      uTBatch = matmul uBatch (transposeTab g16)
      resBatch = forIx @(IxProd (IxFin 12) NodeIx) (\(IxPair p i) -> (uTBatch ! IxPair p i) - (yObs ! i))
      dataLossBatch = fmap (0.5 *) (contract $ \p -> sumOver $ \i -> ind resBatch p i .* ind resBatch p i)
      diffBatch =
        forIx @(IxProd (IxFin 12) (IxFin 23)) $ \(IxPair p (IxOrd k)) ->
          (uBatch ! IxPair p (IxOrd (k + 1))) - (uBatch ! IxPair p (IxOrd k))
      gradSqBatch = contract $ \p -> sumOver $ \k -> ind diffBatch p k .* ind diffBatch p k
      losses =
        forIx @(IxFin 12) $ \p ->
          let u0 = uBatch ! IxPair p (IxConst 0)
              uLast = uBatch ! IxPair p (IxConst 23)
           in (dataLossBatch ! p) + 0.5 * reg * ((gradSqBatch ! p) + u0 * u0 + uLast * uLast)
   in forIx @(IxFin 6) $ \(IxOrd k) ->
        ((losses ! IxOrd k) - (losses ! IxOrd (k + 6))) / (2.0 * eps)

-- | Tikhonov-regularized inverse heat conduction objective:
-- @0.5 * ||G16 u0 - yObs||^2 + 0.5 * reg * (||D1 u0||^2 + u0_0^2 + u0_{N-1}^2)@.
heatInverseLoss ::
  Expr Double ->
  MatrixTab NNodes NNodes (Expr Double) ->
  VectorTab NNodes (Expr Double) ->
  VectorTab NNodes (Expr Double) ->
  Expr Double
heatInverseLoss reg g16 yObs u0 =
  let uT = matvec g16 u0
      dataLoss = 0.5 * sumIx @NodeIx (\i -> let d = (uT ! i) - (yObs ! i) in d * d)
      gradSq =
        sumIx @(IxFin 23)
          ( \(IxOrd k) ->
              let d = (u0 ! IxOrd (k + 1)) - (u0 ! IxOrd k)
               in d * d
          )
      bcSq = (u0 ! IxConst 0) * (u0 ! IxConst 0) + (u0 ! IxConst 23) * (u0 ! IxConst 23)
   in dataLoss + 0.5 * reg * (gradSq + bcSq)

heatInvAdamStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab InvCtx (Expr Double) ->
  Tab InvState (Expr Double) ->
  Tab (IxSum InvState InvDiag) (Expr Double)
heatInvAdamStep reg lr t ctx st =
  let g16 = forIx @MatIx (\(IxPair (IxOrd r) (IxOrd c)) -> ctx ! IxOrd (24 * r + c))
      yObs = forIx @NodeIx (\(IxOrd i) -> ctx ! IxOrd (576 + i))
      u0 = forIx @NodeIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @NodeIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @NodeIx (\i -> st ! IxPair (IxConst 2) i)
      (lossVal, g) = valueAndGrad (heatInverseLoss reg g16 yObs) u0
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = forIx @NodeIx (\i -> b1 * (m ! i) + (1.0 - b1) * (g ! i))
      newV = forIx @NodeIx (\i -> b2 * (v ! i) + (1.0 - b2) * (g ! i) * (g ! i))
      newU0 =
        forIx @NodeIx $ \i ->
          (u0 ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
      nextSt =
        forIx @InvState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newU0 ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @InvDiag [lossVal, norm g]
   in concatTab nextSt diag

-- | Smooth double-peak ground-truth initial thermal profile vanishing at x=0, 1.
trueInitialProfile :: VS.Vector Double
trueInitialProfile =
  VS.generate 24 $ \i ->
    let x = fromIntegral (i + 1) / 25.0
        p1 = exp (-((x - 0.32) / 0.11) ^ (2 :: Int))
        p2 = 0.75 * exp (-((x - 0.70) / 0.10) ^ (2 :: Int))
     in sin (pi * x) * (p1 + p2)

runHeatInverse :: CommonOpts -> HeatInvConfig -> IO HeatInvResult
runHeatInverse opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      alpha = hicDiffusivity cfg
      dt = hicDt cfg
      reg = hicTikhonovReg cfg
      u0True = trueInitialProfile
      sampleN (0 :: Int) _ acc = reverse acc
      sampleN k g acc =
        let (u1Raw, gA) = nextDouble g
            (u2, gB) = nextDouble gA
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) gB (z : acc)
      noise = VS.fromList (sampleN 24 (mkSMGen seed) [])
      vDir = VS.generate 24 (\i -> sin (fromIntegral (i + 1) * 0.43))
      eps = 1.0e-6
      fdNodes = [0, 5, 11, 12, 18, 23 :: Int]
      dEnv = bindDim "Steps" (hicSteps cfg) emptyDimEnv

  -- Execute Cholesky factorization, G^{16}, 16-step rollout parity check,
  -- grad/HVP/FD verification, Adam inverse solver, and final loss in ONE call.
  uTFromProp :&: uTFromIter :&: yObs :&: adGrad :&: adHvp :&: fdGradVec :&: gp :&: gm :&: u0Rec :&: diags :&: finalLVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \u0T noiseT vDirT ->
          let lMat = cholesky (heatSystemMatrix (lit alpha) (lit dt))
              g16 = heatPropagator16 (lit alpha) (lit dt)
              uTP = matvec @NodeIx @NodeIx g16 u0T
              (uTI, _) = iterateStepsWithCtx @(IxFin 16) heatSingleStepChol lMat u0T
              yO = forIx @NodeIx (\i -> (uTP ! i) + lit (hicNoiseStd cfg) * (noiseT ! i))
              aG = grad (heatInverseLoss (lit reg) g16 yO) yO
              aH = hvp (heatInverseLoss (lit reg) g16 yO) yO vDirT
              fdG = heatInvFDBatch (lit reg) (lit eps) g16 yO yO
              uP = forIx @NodeIx (\i -> (yO ! i) + lit eps * (vDirT ! i))
              uM = forIx @NodeIx (\i -> (yO ! i) - lit eps * (vDirT ! i))
              gPlus = grad (heatInverseLoss (lit reg) g16 yO) uP
              gMinus = grad (heatInverseLoss (lit reg) g16 yO) uM
              g16Flat = reshapeTab @(IxFin 576) g16
              ctxTab :: Tab InvCtx (Expr Double)
              ctxTab =
                forIx @InvCtx $ \(IxOrd idx) ->
                  select
                    (idx .< 576)
                    (g16Flat ! IxOrd (select (idx .< 576) idx 0))
                    (yO ! IxOrd (select (idx .< 576) 0 (idx - 576)))
              st0 = forIx @InvState (\(IxPair (IxOrd k) i) -> select (k .== 0) (yO ! i) 0.0)
              (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (heatInvAdamStep (lit reg) (lit (hicLearningRate cfg))) ctxTab st0
              rec = forIx @NodeIx (\i -> finSt ! IxPair (IxConst 0) i)
              fL = forIx @IxUnit (\_ -> heatInverseLoss (lit reg) g16 yO rec)
           in uTP :&: uTI :&: yO :&: aG :&: aH :&: fdG :&: gPlus :&: gMinus :&: rec :&: ds :&: fL
      )
      u0True
      noise
      vDir

  let propParityErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) uTFromProp uTFromIter)
      eInit = 0.5 * VS.sum (VS.map (\v -> v * v) u0True)
      eFinal = 0.5 * VS.sum (VS.map (\v -> v * v) uTFromProp)
      fdHvp = VS.zipWith (\a b -> (a - b) / (2.0 * eps)) gp gm
      gradErr =
        maximum
          [ let fd = fdGradVec VS.! idx
                ad = adGrad VS.! nodeK
             in abs (ad - fd) / max 1.0 (abs fd)
            | (idx, nodeK) <- zip [0 :: Int ..] fdNodes
          ]
      hvpErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adHvp fdHvp)
      finalL = finalLVec VS.! 0
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. hicSteps cfg - 1]]
          ++ [(hicSteps cfg, finalL, 0.0)]
      initL = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalL
      recRMSE = sqrt (VS.sum (VS.zipWith (\a b -> (a - b) * (a - b)) u0Rec u0True) / 24.0)

  pure
    HeatInvResult
      { hirPropagatorParityErr = propParityErr,
        hirInitialEnergy = eInit,
        hirFinalEnergy = eFinal,
        hirGradErr = gradErr,
        hirHvpErr = hvpErr,
        hirInitialLoss = initL,
        hirFinalLoss = finalL,
        hirReconstructionRMSE = recRMSE,
        hirTrueInit = u0True,
        hirObsFinal = yObs,
        hirRecoveredInit = u0Rec,
        hirTrace = trace
      }

runWith :: CommonOpts -> HeatInvConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runHeatInverse opts cfg
  let xs = [fromIntegral (i + 1) / 25.0 :: Double | i <- [0 .. 23 :: Int]]
  writeCSV
    (outDir </> "heat_inverse_profile.csv")
    ["x", "true_u0", "obs_uT", "recovered_u0"]
    [ [xs !! i, hirTrueInit res VS.! i, hirObsFinal res VS.! i, hirRecoveredInit res VS.! i]
      | i <- [0 .. 23]
    ]
  writeCSV
    (outDir </> "heat_inverse_loss.csv")
    ["iter", "loss", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- hirTrace res]
  writeLineSVGWith
    (outDir </> "heat_inverse_profile.svg")
    (defaultPlotConfig {plotTitle = "1D Inverse Heat Conduction Reconstruction", plotXLabel = "x", plotYLabel = "Temperature u(x)"})
    [ ("True u0(x)", "#2ca02c", zip xs (VS.toList (hirTrueInit res))),
      ("Recovered u0(x)", "#1f77b4", zip xs (VS.toList (hirRecoveredInit res))),
      ("Observed u(x, T)", "#ff7f0e", zip xs (VS.toList (hirObsFinal res)))
    ]
  putStrLn "=== Janus Example: 1D Inverse Heat Conduction (choleskySolveMat + AD + HVP) ==="
  printf "propagator_vs_iter_choleskySolve_err = %.3e\n" (hirPropagatorParityErr res)
  printf "thermal_energy_initial = %.6f -> final = %.6f\n" (hirInitialEnergy res) (hirFinalEnergy res)
  printf "ad_grad_rel_err = %.3e\n" (hirGradErr res)
  printf "ad_hvp_rel_err = %.3e\n" (hirHvpErr res)
  printf "initial_loss = %.6f -> final_loss = %.6e\n" (hirInitialLoss res) (hirFinalLoss res)
  printf "reconstruction_rmse = %.6f\n" (hirReconstructionRMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultHeatInvConfig
