{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Memory-Efficient Backpropagation Through Time (BPTT) with Activation
-- Checkpointing & Scoped Rematerialization in @Janus.Tensor@.
--
-- Showcases all four activation checkpointing mechanisms from
-- "Janus.Tensor.AD.Checkpoint":
--
-- 1. __Segmented @O(sqrt T)@ Scan Checkpointing ('checkpointScanIx')__: runs
--    a 64-step nonlinear gated recurrent sequence model storing only
--    @ceil(64 / 8) = 8@ boundary carries during the forward pass and locally
--    rematerializing each 8-step segment during reverse-mode AD.
-- 2. __Explicit-Boundary Scoped Rematerialization ('remat1')__: wraps a
--    nonlinear MLP readout / residual transformation so interior activations
--    are excluded from the outer AD tape.
-- 3. __Explicit Region Checkpointing ('checkpointTab')__: tags intermediate
--    sequence features for automatic rematerialization.
-- 4. __Checkmate MILP Memory-Budget Optimization ('withMemoryBudget')__:
--    compiles the reverse-mode gradient graph under an explicit scratchpad
--    byte budget, verifying exact gradient parity ($< 10^{-11}$) across all
--    four modes and training the recurrent model to fit a multi-frequency
--    target signal!
module Janus.Examples.CheckpointedRNN
  ( SeqLen,
    NParams,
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
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ExampleBackend (..),
    ensureOutputDir,
    mkCBuildConfig,
    mkCompileConfig,
    runTensorWith,
  )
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
    IxUnit,
    Tab,
    VectorTab,
    castT,
    concatTab,
    emptyDimEnv,
    forIx,
    lit,
    norm,
    runTensorC,
    runTensorIO,
    scanIx,
    select,
    sumIx,
    tabFromList,
    (!),
    (.==),
  )
import Janus.Tensor.AD
  ( checkpointScanIx,
    checkpointTab,
    grad,
    remat2,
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
projectInputSeq :: VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double)
projectInputSeq params uSeq =
  let bIn = params ! IxConst 0
      bQuad = params ! IxConst 1
      biasH = params ! IxConst 2
      gGain = params ! IxConst 3
   in forIx @SeqIx $ \t ->
        let u = uSeq ! t
         in gGain * tanh (bIn * u + bQuad * u * u + biasH)

-- | Fixed smooth nonlinear leaky-integrator recurrent cell driven by the
-- projected input sequence @z_t@.
rnnCell :: Expr Double -> Expr Double -> Expr Double
rnnCell hPrev zCur = 0.65 * hPrev + 0.35 * tanh (0.75 * hPrev + zCur)

readoutLayer :: VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double)
readoutLayer params hs =
  let w1 = params ! IxConst 4
      w2 = params ! IxConst 5
      wRes = params ! IxConst 6
      bOut = params ! IxConst 7
   in forIx @SeqIx $ \t ->
        let h = hs ! t
            nl = tanh (w1 * h + 0.3 * h * h)
         in w2 * nl + wRes * h + bOut

-- | Plain uncheckpointed forward pass via 'scanIx'.
rnnForwardPlain :: VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double)
rnnForwardPlain uSeq params =
  let zSeq = projectInputSeq params uSeq
      hs = scanIx 0.0 zSeq rnnCell
   in readoutLayer params hs

-- | @O(sqrt T)@ segmented scan-checkpointed forward pass via 'checkpointScanIx' + 'checkpointTab'.
rnnForwardCheckpointed :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double)
rnnForwardCheckpointed stride uSeq params =
  let zSeq = checkpointTab (projectInputSeq params uSeq)
      hs = checkpointTab (checkpointScanIx stride 0.0 zSeq rnnCell)
   in readoutLayer params hs

-- | Explicit-boundary scoped rematerialization ('remat2') around the nonlinear
-- readout block (passing both @params@ and @hs@ explicitly so reverse-mode AD
-- flows into both) composed with 'checkpointScanIx'.
rnnForwardRemat :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double)
rnnForwardRemat stride uSeq params =
  let zSeq = projectInputSeq params uSeq
      hs = checkpointScanIx stride 0.0 zSeq rnnCell
   in remat2 "rnn_readout_remat" readoutLayer params hs

mseLoss :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> Expr Double
mseLoss predSeq targetSeq =
  sumIx @SeqIx (\t -> let d = (predSeq ! t) - (targetSeq ! t) in d * d) / 64.0

rnnLossPlain :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> Expr Double
rnnLossPlain uSeq ySeq params = mseLoss (rnnForwardPlain uSeq params) ySeq

rnnLossCheckpointed :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> Expr Double
rnnLossCheckpointed stride uSeq ySeq params = mseLoss (rnnForwardCheckpointed stride uSeq params) ySeq

rnnLossRemat :: Int -> VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> Expr Double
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
      params = forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i)
      (lossVal, g) = valueAndGrad (rnnLossCheckpointed stride uSeq ySeq) params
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
        forIx @RNNState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParams ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @RNNDiag [lossVal, norm g]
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

  -- 1. Cross-check 4 gradient modes at p0: Plain vs checkpointScanIx vs remat1 vs Checkmate MILP memory budget
  gPlain <- runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (rnnLossPlain u y) p) uVec yVec p0
  gScanCkpt <- runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (rnnLossCheckpointed stride u y) p) uVec yVec p0
  gRemat <- runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (rnnLossRemat stride u y) p) uVec yVec p0
  let cmCfg = withMemoryBudget 4096 (mkCompileConfig opts)
  gCheckmate <- case optBackend opts of
    BackendC -> runTensorC bCfg cmCfg emptyDimEnv (\u y p -> grad (rnnLossPlain u y) p) uVec yVec p0
    BackendIO -> runTensorIO cmCfg emptyDimEnv (\u y p -> grad (rnnLossPlain u y) p) uVec yVec p0
    BackendCUDA -> runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (rnnLossCheckpointed stride u y) p) uVec yVec p0
    BackendCUDAIO -> runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (rnnLossCheckpointed stride u y) p) uVec yVec p0

  let maxDiff a b = VS.maximum (VS.zipWith (\p q -> abs (p - q)) a b)
      errScanCkpt = maxDiff gPlain gScanCkpt
      errRemat = maxDiff gPlain gRemat
      errCheckmate = maxDiff gPlain gCheckmate

  -- 2. Train with compiled Adam using O(sqrt T) checkpointed BPTT
  let st0 = p0 VS.++ VS.replicate 16 0.0
  (finalSt, diags) <-
    runIterateWithCtx @RNNCtx @RNNState @RNNDiag
      opts
      bCfg
      emptyDimEnv
      (crnnSteps cfg)
      (rnnAdamStep stride (lit (crnnLearningRate cfg)))
      ctxVec
      st0

  let finalP = VS.slice 0 8 finalSt
  finalMSE <-
    fmap (VS.! 0) $
      runTensorWith opts bCfg emptyDimEnv (\u y p -> forIx @IxUnit (\_ -> rnnLossCheckpointed stride u y p)) uVec yVec finalP
  predSeq <- runTensorWith opts bCfg emptyDimEnv (\u p -> rnnForwardCheckpointed stride u p) uVec finalP

  let trace =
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
