{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Parallel Selective State-Space Model (Diagonal S4 / Mamba-Style Recurrence)
-- via Work-Efficient Parallel Associative Affine Scan ('koggeStoneAffineScan')
-- in @Janus.Tensor@.
--
-- Evaluates and differentiates a 4-channel diagonal selective state-space
-- recurrence of length @T = 128@ in @O(log T)@ parallel depth:
--
-- @
--   h_{c, t} = a_{c, t} * h_{c, t-1} + b_{c, t} * u_t
--   y_t      = sum_{c=0}^3 C_c * h_{c, t} + D * u_t
-- @
--
-- 1. __Parallel Associative Affine Scan ('koggeStoneAffineScan')__: computes
--    all 128 hidden states per channel in @O(log 128) = 7@ parallel stages.
-- 2. __Exact Sequential Parity__: cross-checks 'koggeStoneAffineScan' against
--    sequential host recurrence to machine precision ($< 10^{-11}$).
-- 3. __Reverse-Mode AD Through Parallel Affine Scan__: differentiates MSE
--    loss through 'koggeStoneAffineScan' w.r.t. decay rates, input-selective
--    gating, input projections, and readout weights (verified vs FD), and
--    trains the SSM with compiled Adam ('runIterateWithCtx') to learn a
--    multi-pole damped resonant filter!
module Janus.Examples.SSMParallelScan
  ( SeqLen,
    NChannels,
    NParams,
    SSMConfig (..),
    defaultSSMConfig,
    SSMResult (..),
    ssmForward,
    ssmLoss,
    runSSMParallelScan,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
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
    koggeStoneAffineScan,
    lit,
    norm,
    select,
    sumIx,
    tabFromList,
    (!),
    (.==),
  )
import Janus.Tensor.AD (grad, valueAndGrad)
import System.FilePath ((</>))
import Text.Printf (printf)

type SeqLen = 128

type NChannels = 4

-- Parameters (17):
--   0..3   : log-decay logit a0_c (base decay in (0, 0.98))
--   4..7   : selective input modulation alpha_c
--   8..11  : input projection B_c
--   12..15 : output readout C_c
--   16     : direct skip connection D
type NParams = 17

type SeqIx = IxFin SeqLen

type ParamIx = IxFin NParams

type SSMCtx = IxProd (IxFin 2) SeqIx

type SSMState = IxProd (IxFin 3) ParamIx

type SSMDiag = IxFin 2

data SSMConfig = SSMConfig
  { ssmSteps :: !Int,
    ssmLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultSSMConfig :: SSMConfig
defaultSSMConfig =
  SSMConfig
    { ssmSteps = 70,
      ssmLearningRate = 0.06
    }

data SSMResult = SSMResult
  { ssmParallelVsSeqErr :: !Double,
    ssmAdGradErr :: !Double,
    ssmInitialMSE :: !Double,
    ssmFinalMSE :: !Double,
    ssmTarget :: !(VS.Vector Double),
    ssmPredicted :: !(VS.Vector Double),
    ssmTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

sigmoidE :: Expr Double -> Expr Double
sigmoidE x = 1.0 / (1.0 + exp (negate x))

-- | Single-channel selective affine recurrence via parallel 'koggeStoneAffineScan'.
channelScan ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  VectorTab SeqLen (Expr Double) ->
  VectorTab SeqLen (Expr Double)
channelScan aLogit alphaMod bProj uSeq =
  let aSeq = forIx @SeqIx (\t -> 0.96 * sigmoidE (aLogit + alphaMod * (uSeq ! t)))
      bSeq = forIx @SeqIx (\t -> bProj * (uSeq ! t))
   in koggeStoneAffineScan aSeq bSeq

-- | 4-channel diagonal selective SSM forward pass.
ssmForward :: VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double)
ssmForward uSeq params =
  let h0 = channelScan (params ! IxConst 0) (params ! IxConst 4) (params ! IxConst 8) uSeq
      h1 = channelScan (params ! IxConst 1) (params ! IxConst 5) (params ! IxConst 9) uSeq
      h2 = channelScan (params ! IxConst 2) (params ! IxConst 6) (params ! IxConst 10) uSeq
      h3 = channelScan (params ! IxConst 3) (params ! IxConst 7) (params ! IxConst 11) uSeq
      c0 = params ! IxConst 12
      c1 = params ! IxConst 13
      c2 = params ! IxConst 14
      c3 = params ! IxConst 15
      dSkip = params ! IxConst 16
   in forIx @SeqIx $ \t ->
        c0 * (h0 ! t) + c1 * (h1 ! t) + c2 * (h2 ! t) + c3 * (h3 ! t) + dSkip * (uSeq ! t)

ssmLoss :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> Expr Double
ssmLoss uSeq ySeq params =
  let yHat = ssmForward uSeq params
   in sumIx @SeqIx (\t -> let d = (yHat ! t) - (ySeq ! t) in d * d) / 128.0

ssmAdamStep ::
  Expr Double ->
  Expr Int64 ->
  Tab SSMCtx (Expr Double) ->
  Tab SSMState (Expr Double) ->
  Tab (IxSum SSMState SSMDiag) (Expr Double)
ssmAdamStep lr t ctx st =
  let uSeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 0) i)
      ySeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 1) i)
      params = forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i)
      m = forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i)
      v = forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i)
      (lossVal, g) = valueAndGrad (ssmLoss uSeq ySeq) params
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
        forIx @SSMState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParams ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = tabFromList @SSMDiag [lossVal, norm g]
   in concatTab nextSt diag

-- | Host sequential reference for verifying exact 'koggeStoneAffineScan' parity.
hostSequentialSSM :: VS.Vector Double -> VS.Vector Double -> VS.Vector Double
hostSequentialSSM uVec p =
  let sig x = 1.0 / (1.0 + exp (negate x))
      runCh c =
        let aL = p VS.! c
            alp = p VS.! (4 + c)
            bP = p VS.! (8 + c)
            as = [0.96 * sig (aL + alp * (uVec VS.! t)) | t <- [0 .. 127]]
            bs = [bP * (uVec VS.! t) | t <- [0 .. 127]]
         in drop 1 (scanl (\hPrev (a, b) -> a * hPrev + b) 0.0 (zip as bs))
      hs = [runCh c | c <- [0 .. 3]]
      c0 = p VS.! 12
      c1 = p VS.! 13
      c2 = p VS.! 14
      c3 = p VS.! 15
      dS = p VS.! 16
   in VS.fromList
        [ c0 * ((hs !! 0) !! t)
            + c1 * ((hs !! 1) !! t)
            + c2 * ((hs !! 2) !! t)
            + c3 * ((hs !! 3) !! t)
            + dS * (uVec VS.! t)
          | t <- [0 .. 127]
        ]

generateFilterData :: (VS.Vector Double, VS.Vector Double)
generateFilterData =
  let uVec =
        VS.generate 128 $ \t ->
          let tf = fromIntegral t :: Double
              pulse = if t == 8 || t == 52 || t == 92 then 1.8 else 0.0
           in pulse + 0.6 * sin (0.17 * tf) + 0.35 * cos (0.41 * tf)
      -- Ground-truth 4-pole selective filter parameters
      pTrue =
        VS.fromList
          [ 2.1, 0.8, -0.4, 1.5, -- aLogit
            0.25, -0.20, 0.15, -0.10, -- selective mod
            0.45, -0.35, 0.55, 0.30, -- B
            0.80, 0.70, -0.50, 0.60, -- C
            0.15 -- D
          ]
      yVec = hostSequentialSSM uVec pTrue
   in (uVec, yVec)

runSSMParallelScan :: CommonOpts -> SSMConfig -> IO SSMResult
runSSMParallelScan opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (uVec, yVec) = generateFilterData
      ctxVec = uVec VS.++ yVec
      p0 =
        VS.fromList
          [ 0.5, 0.2, 0.0, 0.4,
            0.05, -0.05, 0.05, -0.05,
            0.25, -0.2, 0.25, 0.2,
            0.3, 0.2, -0.2, 0.25,
            0.0
          ]

  -- 1. Verify exact parity between parallel koggeStoneAffineScan and host sequential recurrence
  yPar0 <- runTensorWith opts bCfg emptyDimEnv ssmForward uVec p0
  let ySeq0 = hostSequentialSSM uVec p0
      parVsSeqErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) yPar0 ySeq0)

  -- 2. Verify reverse-mode AD gradient through koggeStoneAffineScan vs central FD
  adGrad <- runTensorWith opts bCfg emptyDimEnv (\u y p -> grad (ssmLoss u y) p) uVec yVec p0
  let evalL p = fmap (VS.! 0) (runTensorWith opts bCfg emptyDimEnv (\u y th -> forIx @IxUnit (\_ -> ssmLoss u y th)) uVec yVec p)
      eps = 1.0e-6
  fdVals <-
    mapM
      ( \k -> do
          fp <- evalL (p0 VS.// [(k, p0 VS.! k + eps)])
          fm <- evalL (p0 VS.// [(k, p0 VS.! k - eps)])
          pure ((fp - fm) / (2.0 * eps))
      )
      [0 .. 16]
  let fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  -- 3. Compiled Adam training through koggeStoneAffineScan
  let st0 = p0 VS.++ VS.replicate (2 * 17) 0.0
  (finalSt, diags) <-
    runIterateWithCtx @SSMCtx @SSMState @SSMDiag
      opts
      bCfg
      emptyDimEnv
      (ssmSteps cfg)
      (ssmAdamStep (lit (ssmLearningRate cfg)))
      ctxVec
      st0

  let finalP = VS.slice 0 17 finalSt
  finalMSE <- evalL finalP
  predSeq <- runTensorWith opts bCfg emptyDimEnv ssmForward uVec finalP

  let trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. ssmSteps cfg - 1]]
          ++ [(ssmSteps cfg, finalMSE, 0.0)]
      initMSE = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalMSE

  pure
    SSMResult
      { ssmParallelVsSeqErr = parVsSeqErr,
        ssmAdGradErr = adErr,
        ssmInitialMSE = initMSE,
        ssmFinalMSE = finalMSE,
        ssmTarget = yVec,
        ssmPredicted = predSeq,
        ssmTrace = trace
      }

runWith :: CommonOpts -> SSMConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runSSMParallelScan opts cfg
  writeCSV
    (outDir </> "ssm_training.csv")
    ["iter", "mse", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- ssmTrace res]
  let ts = [fromIntegral t :: Double | t <- [0 .. 127 :: Int]]
  writeCSV
    (outDir </> "ssm_response.csv")
    ["t", "target", "predicted"]
    [[fromIntegral t, ssmTarget res VS.! t, ssmPredicted res VS.! t] | t <- [0 .. 127]]
  writeLineSVGWith
    (outDir </> "ssm_response.svg")
    (defaultPlotConfig {plotTitle = "Parallel Selective SSM (koggeStoneAffineScan) Response Fit", plotXLabel = "t", plotYLabel = "Output"})
    [ ("Target Filter", "#2ca02c", zip ts (VS.toList (ssmTarget res))),
      ("Learned SSM", "#1f77b4", zip ts (VS.toList (ssmPredicted res)))
    ]
  putStrLn "=== Janus Example: Parallel Selective State-Space Model (koggeStoneAffineScan + AD) ==="
  printf "parallel_vs_sequential_err = %.3e\n" (ssmParallelVsSeqErr res)
  printf "ad_grad_rel_err = %.3e\n" (ssmAdGradErr res)
  printf "initial_mse = %.6f\n" (ssmInitialMSE res)
  printf "final_mse = %.6e\n" (ssmFinalMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultSSMConfig
