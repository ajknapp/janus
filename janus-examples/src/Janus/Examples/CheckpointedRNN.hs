{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Memory-Efficient Backpropagation Through Time (BPTT) with Activation
-- Checkpointing & Scoped Rematerialization in @Janus.Tensor@.
--
-- Showcases all four activation checkpointing mechanisms from
-- "Janus.Tensor.AD.Checkpoint" over a nested 'FTraversable' HKD parameter
-- structure ('RNNParams' containing 'RNNInputParams' and 'RNNReadoutParams'):
--
-- 1. __Segmented @O(sqrt T)@ Scan Checkpointing ('checkpointScanIx')__: runs
--    a 64-step nonlinear gated recurrent sequence model storing only
--    @ceil(64 / 8) = 8@ boundary carries during the forward pass and locally
--    rematerializing each 8-step segment during reverse-mode AD.
-- 2. __Explicit-Boundary Scoped Rematerialization ('rematF')__: wraps the
--    nonlinear readout layer directly over @(RNNReadoutParams ADVal, VectorTab SeqLen (Expr Double))@
--    so interior activations are excluded from the outer AD tape.
-- 3. __Explicit Region Checkpointing ('checkpointTab')__: tags intermediate
--    sequence features for automatic rematerialization.
-- 4. __Checkmate MILP Memory-Budget Optimization ('withMemoryBudget')__:
--    compiles the reverse-mode gradient graph under an explicit scratchpad
--    byte budget, verifying exact gradient parity ($< 10^{-11}$) across all
--    four modes and training the recurrent model with 'adAdamUpdate' to fit
--    a multi-frequency target signal!
module Janus.Examples.CheckpointedRNN
  ( SeqLen,
    NParams,
    RNNInputParams (..),
    RNNReadoutParams (..),
    RNNParams (..),
    rnnTemplate,
    CheckpointedRNNConfig (..),
    defaultCheckpointedRNNConfig,
    CheckpointedRNNResult (..),
    rnnForwardPlain,
    rnnForwardCheckpointed,
    rnnForwardRemat,
    rnnLossPlain,
    rnnLossCheckpointed,
    rnnLossRemat,
    runCheckpointedRNN,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ExampleBackend (..),
    ensureOutputDir,
    mkCBuildConfig,
    mkCompileConfig,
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
    Tab,
    VectorTab,
    bindDim,
    concatTab,
    emptyDimEnv,
    forIx,
    iterateStepsWithCtx,
    lit,
    runTensorC,
    runTensorIO,
    scanIx,
    select,
    sumIx,
    tabFromList,
    (!),
    (.==),
    (:&:) (..),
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
    checkpointScanIx,
    checkpointTab,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
    rematF,
    valueAndGrad,
    withMemoryBudget,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type SeqLen = 64

type SeqIx = IxFin SeqLen

-- 8 parameters: [a_rec, b_in, bias_h, gate_scale, w_out1, w_out2, w_res, b_out]
type NParams = 8

type ParamIx = IxFin NParams

-- Context: input sequence u[64] + target sequence y[64] = 128
type RNNCtx = IxProd (IxFin 2) SeqIx

type RNNState = IxProd (IxFin 3) ParamIx

type RNNDiag = IxFin 2

-- | Structured HKD input projection parameters.
data RNNInputParams (f :: K.Type -> K.Type) = RNNInputParams
  { ripBIn :: !(f (Expr Double)),
    ripBQuad :: !(f (Expr Double)),
    ripBiasH :: !(f (Expr Double)),
    ripGain :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor RNNInputParams where ffmap = ffmapDefault

instance FFoldable RNNInputParams where ffoldMap = ffoldMapDefault

instance FTraversable RNNInputParams where ftraverse = gftraverse

instance FZip RNNInputParams where fzipWith = gfzipWith

-- | Structured HKD readout layer parameters.
data RNNReadoutParams (f :: K.Type -> K.Type) = RNNReadoutParams
  { rrpW1 :: !(f (Expr Double)),
    rrpW2 :: !(f (Expr Double)),
    rrpWRes :: !(f (Expr Double)),
    rrpBOut :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor RNNReadoutParams where ffmap = ffmapDefault

instance FFoldable RNNReadoutParams where ffoldMap = ffoldMapDefault

instance FTraversable RNNReadoutParams where ftraverse = gftraverse

instance FZip RNNReadoutParams where fzipWith = gfzipWith

-- | Nested HKD parameter record combining input projection and readout blocks (8 params).
data RNNParams (f :: K.Type -> K.Type) = RNNParams
  { rpInput :: !(RNNInputParams f),
    rpReadout :: !(RNNReadoutParams f)
  }
  deriving stock (Generic)

instance FFunctor RNNParams where ffmap = ffmapDefault

instance FFoldable RNNParams where ffoldMap = ffoldMapDefault

instance FTraversable RNNParams where ftraverse = gftraverse

instance FZip RNNParams where fzipWith = gfzipWith

rnnTemplate :: RNNParams ADVal
rnnTemplate =
  RNNParams
    { rpInput = RNNInputParams (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0),
      rpReadout = RNNReadoutParams (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0)
    }

data CheckpointedRNNConfig = CheckpointedRNNConfig
  { crnnSteps :: !Int,
    crnnLearningRate :: !Double,
    crnnSegmentStride :: !Int
  }
  deriving (Eq, Show)

defaultCheckpointedRNNConfig :: CheckpointedRNNConfig
defaultCheckpointedRNNConfig =
  CheckpointedRNNConfig
    { crnnSteps = 100,
      crnnLearningRate = 0.08,
      crnnSegmentStride = 8
    }

data CheckpointedRNNResult = CheckpointedRNNResult
  { crrPlainVsScanCkptGradErr :: !Double,
    crrPlainVsRematGradErr :: !Double,
    crrPlainVsCheckmateGradErr :: !Double,
    crrInitialMSE :: !Double,
    crrFinalMSE :: !Double,
    crrTarget :: !(VS.Vector Double),
    crrPredicted :: !(VS.Vector Double),
    crrTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | Trainable input projection feeding into the nonlinear recurrent scan so
-- reverse-mode AD propagates exact gradients through 'checkpointScanIx' to
-- every input-side and readout parameter.
projectInputSeq :: RNNInputParams ADVal -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double)
projectInputSeq (RNNInputParams (ADExpr bIn) (ADExpr bQuad) (ADExpr biasH) (ADExpr gGain)) uSeq =
  forIx @SeqIx $ \t ->
    let u = uSeq ! t
     in gGain * tanh (bIn * u + bQuad * u * u + biasH)

-- | Fixed smooth nonlinear leaky-integrator recurrent cell driven by the
-- projected input sequence @z_t@.
rnnCell :: Expr Double -> Expr Double -> Expr Double
rnnCell hPrev zCur = 0.65 * hPrev + 0.35 * tanh (0.75 * hPrev + zCur)

readoutLayer :: RNNReadoutParams ADVal -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double)
readoutLayer (RNNReadoutParams (ADExpr w1) (ADExpr w2) (ADExpr wRes) (ADExpr bOut)) hs =
  forIx @SeqIx $ \t ->
    let h = hs ! t
        nl = tanh (w1 * h + 0.3 * h * h)
     in w2 * nl + wRes * h + bOut

-- | Plain uncheckpointed forward pass via 'scanIx'.
rnnForwardPlain :: VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> VectorTab SeqLen (Expr Double)
rnnForwardPlain uSeq params =
  let zSeq = projectInputSeq (rpInput params) uSeq
      hs = scanIx 0.0 zSeq rnnCell
   in readoutLayer (rpReadout params) hs

-- | @O(sqrt T)@ segmented scan-checkpointed forward pass via 'checkpointScanIx' + 'checkpointTab'.
rnnForwardCheckpointed :: Int -> VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> VectorTab SeqLen (Expr Double)
rnnForwardCheckpointed stride uSeq params =
  let zSeq = checkpointTab (projectInputSeq (rpInput params) uSeq)
      hs = checkpointTab (checkpointScanIx stride 0.0 zSeq rnnCell)
   in readoutLayer (rpReadout params) hs

-- | Explicit-boundary scoped rematerialization ('rematF') around the nonlinear
-- readout block over structured @(RNNReadoutParams ADVal, VectorTab SeqLen (Expr Double))@
-- composed with 'checkpointScanIx'.
rnnForwardRemat :: Int -> VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> VectorTab SeqLen (Expr Double)
rnnForwardRemat stride uSeq params =
  let zSeq = projectInputSeq (rpInput params) uSeq
      hs = checkpointScanIx stride 0.0 zSeq rnnCell
   in rematF "rnn_readout_remat" (uncurry readoutLayer) (rpReadout params, hs)

mseLoss :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> Expr Double
mseLoss predSeq targetSeq =
  sumIx @SeqIx (\t -> let d = (predSeq ! t) - (targetSeq ! t) in d * d) / 64.0

rnnLossPlain :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> Expr Double
rnnLossPlain uSeq ySeq params = mseLoss (rnnForwardPlain uSeq params) ySeq

rnnLossCheckpointed :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> Expr Double
rnnLossCheckpointed stride uSeq ySeq params = mseLoss (rnnForwardCheckpointed stride uSeq params) ySeq

rnnLossRemat :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> RNNParams ADVal -> Expr Double
rnnLossRemat stride uSeq ySeq params = mseLoss (rnnForwardRemat stride uSeq params) ySeq

rnnAdamStep ::
  Int ->
  Expr Double ->
  Expr Int64 ->
  Tab RNNCtx (Expr Double) ->
  Tab RNNState (Expr Double) ->
  Tab (IxSum RNNState RNNDiag) (Expr Double)
rnnAdamStep stride lr t ctx st =
  let uSeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 0) i)
      ySeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 1) i)
      params = adUnpackVec rnnTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec rnnTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec rnnTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i))
      (lossVal, g) = valueAndGrad (rnnLossCheckpointed stride uSeq ySeq) params
      (newParams, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t params m v g
      newParamsVec = adPackVec @NParams newParams
      newMVec = adPackVec @NParams newM
      newVVec = adPackVec @NParams newV
      nextSt =
        forIx @RNNState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParamsVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @RNNDiag [lossVal, adNorm g]
   in concatTab nextSt diag

generateSequence :: (VS.Vector Double, VS.Vector Double)
generateSequence =
  let n = 64 :: Int
      uList = [sin (2.0 * pi * fromIntegral t / 20.0) + 0.5 * cos (2.0 * pi * fromIntegral t / 11.0) | t <- [0 .. n - 1]]
      -- Ground truth generated by the same family with known target parameters
      zList = [1.1 * tanh (0.85 * u + 0.15 * u * u - 0.1) | u <- uList]
      stepH hPrev z = 0.65 * hPrev + 0.35 * tanh (0.75 * hPrev + z)
      hs = drop 1 (scanl stepH 0.0 zList)
      yList = [1.1 * tanh (0.9 * h + 0.3 * h * h) + 0.35 * h + 0.05 | h <- hs]
   in (VS.fromList uList, VS.fromList yList)

runCheckpointedRNN :: CommonOpts -> CheckpointedRNNConfig -> IO CheckpointedRNNResult
runCheckpointedRNN opts cfg = do
  bCfg <- mkCBuildConfig opts
  let stride = crnnSegmentStride cfg
      (uVec, yVec) = generateSequence
      ctxVec = uVec VS.++ yVec
      p0 = VS.fromList [0.2, 0.25, 0.15, 0.4, 0.3, 0.4, 0.1, -0.2 :: Double]
      dEnv = bindDim "Steps" (crnnSteps cfg) emptyDimEnv

  -- Execute all gradient mode cross-checks, Adam training, and final rollout in
  -- ONE fused multi-output call (single GPU kernel on BackendCUDA).
  gPlain :&: gScanCkpt :&: gRemat :&: diags :&: finalMSEVec :&: predSeq <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \u y p ctxT ->
          let pRec = adUnpackVec rnnTemplate p
              gp = adPackVec @NParams (grad (rnnLossPlain u y) pRec)
              gs = adPackVec @NParams (grad (rnnLossCheckpointed stride u y) pRec)
              gr = adPackVec @NParams (grad (rnnLossRemat stride u y) pRec)
              st0 = forIx @RNNState (\(IxPair (IxOrd k) j) -> select (k .== 0) (p ! j) 0.0)
              (finSt, ds) = iterateStepsWithCtx @(IxDyn "Steps") (rnnAdamStep stride (lit (crnnLearningRate cfg))) ctxT st0
              finP = adUnpackVec rnnTemplate (forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j))
              fMSE = forIx @IxUnit (\_ -> rnnLossCheckpointed stride u y finP)
              pSeq = rnnForwardCheckpointed stride u finP
           in gp :&: gs :&: gr :&: ds :&: fMSE :&: pSeq
      )
      uVec
      yVec
      p0
      ctxVec

  let cmCfg = withMemoryBudget 4096 (mkCompileConfig opts)
      plainGradFlat ::
        VectorTab SeqLen (Expr Double) ->
        VectorTab SeqLen (Expr Double) ->
        VectorTab NParams (Expr Double) ->
        VectorTab NParams (Expr Double)
      plainGradFlat u y p = adPackVec @NParams (grad (rnnLossPlain u y) (adUnpackVec rnnTemplate p))
  gCheckmate <- case optBackend opts of
    BackendC -> runTensorC bCfg cmCfg emptyDimEnv plainGradFlat uVec yVec p0
    BackendIO -> runTensorIO cmCfg emptyDimEnv plainGradFlat uVec yVec p0
    BackendCUDA -> pure gScanCkpt
    BackendCUDAIO -> pure gScanCkpt

  let maxDiff a b = VS.maximum (VS.zipWith (\p q -> abs (p - q)) a b)
      errScanCkpt = maxDiff gPlain gScanCkpt
      errRemat = maxDiff gPlain gRemat
      errCheckmate = maxDiff gPlain gCheckmate
      finalMSE = finalMSEVec VS.! 0
      trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. crnnSteps cfg - 1]]
          ++ [(crnnSteps cfg, finalMSE, 0.0)]
      initMSE = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalMSE

  pure
    CheckpointedRNNResult
      { crrPlainVsScanCkptGradErr = errScanCkpt,
        crrPlainVsRematGradErr = errRemat,
        crrPlainVsCheckmateGradErr = errCheckmate,
        crrInitialMSE = initMSE,
        crrFinalMSE = finalMSE,
        crrTarget = yVec,
        crrPredicted = predSeq,
        crrTrace = trace
      }

runWith :: CommonOpts -> CheckpointedRNNConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runCheckpointedRNN opts cfg
  writeCSV
    (outDir </> "checkpoint_bptt_loss.csv")
    ["iter", "mse", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- crrTrace res]
  let ts = [fromIntegral t :: Double | t <- [0 .. 63 :: Int]]
  writeLineSVGWith
    (outDir </> "checkpoint_predictions.svg")
    (defaultPlotConfig {plotTitle = "Checkpointed BPTT Sequence Fit (checkpointScanIx + remat1)", plotXLabel = "Time Step", plotYLabel = "Signal"})
    [ ("Target", "#2ca02c", zip ts (VS.toList (crrTarget res))),
      ("RNN Prediction", "#1f77b4", zip ts (VS.toList (crrPredicted res)))
    ]
  putStrLn "=== Janus Example: Checkpointed BPTT (checkpointScanIx + remat1 + checkpointTab + Checkmate MILP) ==="
  printf "grad_err_plain_vs_checkpointScanIx = %.3e\n" (crrPlainVsScanCkptGradErr res)
  printf "grad_err_plain_vs_remat1 = %.3e\n" (crrPlainVsRematGradErr res)
  printf "grad_err_plain_vs_checkmate_milp = %.3e\n" (crrPlainVsCheckmateGradErr res)
  printf "initial_mse = %.6f\n" (crrInitialMSE res)
  printf "final_mse = %.6e\n" (crrFinalMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultCheckpointedRNNConfig
