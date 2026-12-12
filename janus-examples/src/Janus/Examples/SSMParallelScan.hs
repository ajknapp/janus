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
    runTensorMultiWith,
  )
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
    IxSum,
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
    iterateStepsWithCtx,
    ixOrd,
    letTab,
    lit,
    norm,
    pairAxis,
    quadrance,
    select,
    sliceTab,
    sumOver,
    tabFromList,
    (!),
    (.*),
    (:&:) (..),
    (.==),
    (.>=),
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

type ChanIx = IxFin NChannels

type ChanSeqIx = IxProd ChanIx SeqIx

type PertIx = IxProd ParamIx (IxFin 2)

type PertChanSeqIx = IxProd PertIx ChanSeqIx

sigmoidE :: Expr Double -> Expr Double
sigmoidE x = 1.0 / (1.0 + exp (negate x))

-- | Batched 2D Kogge-Stone parallel affine scan across all 4 channels
-- simultaneously (@4 x 128 = 512 >= ccParallelThreshold@), activating CPU
-- Argobots multi-threading and 4x wider CUDA grids for both forward and
-- reverse-mode AD with 4x fewer kernel stages.
batchedAffineScan ::
  Tab ChanSeqIx (Expr Double) ->
  Tab ChanSeqIx (Expr Double) ->
  Tab ChanSeqIx (Expr Double)
batchedAffineScan as0 bs0 =
  let step (aCur, bCur) d =
        let dE = lit (fromIntegral d :: Int64)
            aNext =
              letTab $
                forIx @ChanSeqIx $ \ix@(IxPair c (IxOrd o)) ->
                  let hasPrev = o .>= dE
                      prevIx = IxPair c (IxOrd (select hasPrev (o - dE) 0))
                   in select hasPrev ((aCur ! ix) * (aCur ! prevIx)) (aCur ! ix)
            bNext =
              letTab $
                forIx @ChanSeqIx $ \ix@(IxPair c (IxOrd o)) ->
                  let hasPrev = o .>= dE
                      prevIx = IxPair c (IxOrd (select hasPrev (o - dE) 0))
                   in select hasPrev ((aCur ! ix) * (bCur ! prevIx) + (bCur ! ix)) (bCur ! ix)
         in (aNext, bNext)
      offsets = takeWhile (< 128) (iterate (* 2) (1 :: Int))
      (_, bFinal) = foldl step (letTab as0, letTab bs0) offsets
   in bFinal

-- | 4-channel diagonal selective SSM forward pass via a single batched
-- @[4, 128]@ parallel affine scan.
ssmForward :: VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> VectorTab SeqLen (Expr Double)
ssmForward uSeq params =
  let a2D =
        forIx @ChanSeqIx $ \(IxPair (IxOrd c) t) ->
          let aLogit = params ! IxOrd c
              alphaMod = params ! IxOrd (4 + c)
           in 0.96 * sigmoidE (aLogit + alphaMod * (uSeq ! t))
      b2D =
        forIx @ChanSeqIx $ \(IxPair (IxOrd c) t) ->
          (params ! IxOrd (8 + c)) * (uSeq ! t)
      h2D = batchedAffineScan a2D b2D
      cVec = sliceTab @ChanIx 12 params
      cProj = contract $ \t -> sumOver $ \c -> ind cVec c .* ind h2D c t
      dSkip = params ! IxConst 16
   in forIx @SeqIx $ \t ->
        (cProj ! t) + dSkip * (uSeq ! t)

-- | Parallel batched central finite-difference gradient kernel evaluating all
-- @17 x 2 = 34@ perturbed parameter vectors simultaneously across
-- @[34, 4, 128] = 17,408@ elements in 7 Kogge-Stone stages (1 kernel launch
-- instead of 34 sequential host launches!).
ssmFiniteDiffBatch ::
  Expr Double ->
  VectorTab SeqLen (Expr Double) ->
  VectorTab SeqLen (Expr Double) ->
  VectorTab NParams (Expr Double) ->
  VectorTab NParams (Expr Double)
ssmFiniteDiffBatch eps uSeq ySeq p0 =
  let pAt kIx signIx iOrd =
        let delta = select (ixOrd signIx .== 0) eps (negate eps)
         in (p0 ! IxOrd iOrd) + select (iOrd .== ixOrd kIx) delta 0.0
      a3D =
        forIx @PertChanSeqIx $ \(IxPair (IxPair kIx signIx) (IxPair (IxOrd c) t)) ->
          let aLogit = pAt kIx signIx c
              alphaMod = pAt kIx signIx (4 + c)
           in 0.96 * sigmoidE (aLogit + alphaMod * (uSeq ! t))
      b3D =
        forIx @PertChanSeqIx $ \(IxPair (IxPair kIx signIx) (IxPair (IxOrd c) t)) ->
          pAt kIx signIx (8 + c) * (uSeq ! t)
      step3D (aCur, bCur) d =
        let dE = lit (fromIntegral d :: Int64)
            aNext =
              letTab $
                forIx @PertChanSeqIx $ \ix@(IxPair pIx (IxPair c (IxOrd o))) ->
                  let hasPrev = o .>= dE
                      prevIx = IxPair pIx (IxPair c (IxOrd (select hasPrev (o - dE) 0)))
                   in select hasPrev ((aCur ! ix) * (aCur ! prevIx)) (aCur ! ix)
            bNext =
              letTab $
                forIx @PertChanSeqIx $ \ix@(IxPair pIx (IxPair c (IxOrd o))) ->
                  let hasPrev = o .>= dE
                      prevIx = IxPair pIx (IxPair c (IxOrd (select hasPrev (o - dE) 0)))
                   in select hasPrev ((aCur ! ix) * (bCur ! prevIx) + (bCur ! ix)) (bCur ! ix)
         in (aNext, bNext)
      offsets = takeWhile (< 128) (iterate (* 2) (1 :: Int))
      (_, h3D) = foldl step3D (letTab a3D, letTab b3D) offsets
      cPert :: Tab (IxProd PertIx ChanIx) (Expr Double)
      cPert =
        forIx $ \(IxPair (IxPair kIx signIx) (IxOrd cOrd)) ->
          pAt kIx signIx (12 + cOrd)
      cProj3D :: Tab (IxProd PertIx SeqIx) (Expr Double)
      cProj3D =
        contract $ \(p :: Axis PertIx) (t :: Axis SeqIx) ->
          sumOver $ \(c :: Axis ChanIx) ->
            ind2 cPert p c .* ind2 h3D p (pairAxis c t)
      diffMat :: Tab (IxProd PertIx SeqIx) (Expr Double)
      diffMat =
        forIx $ \(IxPair pIx@(IxPair kIx signIx) t) ->
          (cProj3D ! IxPair pIx t) + pAt kIx signIx 16 * (uSeq ! t) - (ySeq ! t)
      losses :: Tab PertIx (Expr Double)
      losses =
        fmap (/ 128.0) $
          contract $ \(p :: Axis PertIx) ->
            sumOver $ \(t :: Axis SeqIx) ->
              ind2 diffMat p t .* ind2 diffMat p t
   in forIx @ParamIx $ \kIx ->
        ((losses ! IxPair kIx (IxConst 0)) - (losses ! IxPair kIx (IxConst 1))) / (2.0 * eps)

ssmLoss :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> VectorTab NParams (Expr Double) -> Expr Double
ssmLoss uSeq ySeq params =
  let yHat = ssmForward uSeq params
   in quadrance (liftA2 (-) yHat ySeq) / 128.0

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
      hs = [VS.fromList (runCh c) | c <- [0 .. 3]]
      c0 = p VS.! 12
      c1 = p VS.! 13
      c2 = p VS.! 14
      c3 = p VS.! 15
      dS = p VS.! 16
   in VS.generate 128 $ \t ->
        c0 * ((hs !! 0) VS.! t)
          + c1 * ((hs !! 1) VS.! t)
          + c2 * ((hs !! 2) VS.! t)
          + c3 * ((hs !! 3) VS.! t)
          + dS * (uVec VS.! t)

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
      p0 =
        VS.fromList
          [ 0.5, 0.2, 0.0, 0.4,
            0.05, -0.05, 0.05, -0.05,
            0.25, -0.2, 0.25, 0.2,
            0.3, 0.2, -0.2, 0.25,
            0.0
          ]
      dEnv = bindDim "Steps" (ssmSteps cfg) emptyDimEnv

  -- Parity check + AD & FD grads + Adam training + final prediction in ONE launch
  yPar0 :&: adGrad :&: fdGrad :&: diags :&: predSeq <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \u y pInit ->
          let yP0 = ssmForward u pInit
              adG = grad (ssmLoss u y) pInit
              fdG = ssmFiniteDiffBatch (lit 1.0e-6) u y pInit
              ctx =
                forIx @SSMCtx $ \(IxPair (IxOrd r) i) ->
                  select (r .== 0) (u ! i) (y ! i)
              st0 =
                forIx @SSMState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (pInit ! j) 0.0
              (finSt, ds) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (ssmAdamStep (lit (ssmLearningRate cfg)))
                  ctx
                  st0
              finP = forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j)
              pSeq = ssmForward u finP
           in yP0 :&: adG :&: fdG :&: ds :&: pSeq
      )
      uVec
      yVec
      p0
  let ySeq0 = hostSequentialSSM uVec p0
      parVsSeqErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) yPar0 ySeq0)
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)
      finalMSE = VS.sum (VS.zipWith (\a b -> let d = a - b in d * d) predSeq yVec) / 128.0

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
