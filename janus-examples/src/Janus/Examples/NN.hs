{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Neural Networks (3-layer ReLU MLP trained with Adam) in purely functional
-- @Janus.Tensor@ (ported from Dex @nn.dx@).
--
-- Composes 'denseLayer', 'relu', 'logSumExpIx' cross-entropy loss, and
-- reverse-mode AD ('valueAndGrad') with 'Common.Tensor.runIterateWithCtx'.
module Janus.Examples.NN
  ( NIn,
    NHidden,
    NOut,
    NData,
    TotalParams,
    NNConfig (..),
    defaultNNConfig,
    validateNNConfig,
    NNStepRecord (..),
    NNResult (..),
    generateSpiralX,
    generateSpiralLabels,
    initMLPParams,
    relu,
    tanhAct,
    denseLayer,
    softmax,
    logSoftmax,
    crossEntropyLoss,
    mlpForward,
    mlpLoss,
    mlpAccuracy,
    adamStepTensor,
    evalNNDiagTensor,
    runNNWith,
    runNN,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.TypeNats (natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (runIterateWithCtx, tabFromList)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NIn = 2
type NHidden = 12
type NOut = 3
type NData = 75
type TotalParams = 231

type ParamVec = 'IxFin TotalParams
type XMat = 'IxProd ('IxFin NData) ('IxFin NIn)
type Labels = 'IxFin NData
type LogitMat = 'IxProd ('IxFin NData) ('IxFin NOut)
type NNState = 'IxProd ('IxFin 3) ParamVec
type NNDiag = 'IxFin 3

data NNConfig = NNConfig
  { nnLearningRate :: !Double,
    nnSteps :: !Int,
    nnWeightDecay :: !Double
  }
  deriving (Eq, Show)

defaultNNConfig :: NNConfig
defaultNNConfig = NNConfig {nnLearningRate = 0.03, nnSteps = 300, nnWeightDecay = 1.0e-4}

validateNNConfig :: NNConfig -> Either String NNConfig
validateNNConfig cfg
  | not (isFin (nnLearningRate cfg)) || nnLearningRate cfg <= 0.0 || nnLearningRate cfg > 10.0 =
      Left ("Invalid lr " ++ show (nnLearningRate cfg) ++ ": expected a finite number in (0, 10].")
  | nnSteps cfg < 1 || nnSteps cfg > 100000 =
      Left ("Invalid steps " ++ show (nnSteps cfg) ++ ": expected an integer in [1, 100000].")
  | not (isFin (nnWeightDecay cfg)) || nnWeightDecay cfg < 0.0 || nnWeightDecay cfg > 10.0 =
      Left ("Invalid weight-decay " ++ show (nnWeightDecay cfg) ++ ": expected a finite number in [0, 10].")
  | otherwise = Right cfg
  where
    isFin x = not (isNaN x || isInfinite x)

data NNStepRecord = NNStepRecord
  { nrIter :: !Int,
    nrLoss :: !Double,
    nrGradNorm :: !Double,
    nrAccuracy :: !Double
  }
  deriving (Eq, Show)

data NNResult = NNResult
  { nnSeed :: !Word64,
    nnConfig :: !NNConfig,
    nnNData :: !Int,
    nnNParams :: !Int,
    nnInitialLoss :: !Double,
    nnFinalLoss :: !Double,
    nnInitialAccuracy :: !Double,
    nnFinalAccuracy :: !Double,
    nnFinalGradNorm :: !Double,
    nnFinalParams :: ![Double],
    nnTrace :: ![NNStepRecord]
  }
  deriving (Eq, Show)

generateSpiralX :: Expr Word64 -> Tab XMat (Expr Double)
generateSpiralX seed =
  let dataKey = randSplitKey seed (lit 1)
   in forIx @XMat $ \p ->
        let iOrd = ixOrd (ixFst p)
            c = remT iOrd 3
            t = (castT (quotT iOrd 3) + 0.5) / 25.0
            r = 0.25 + 0.75 * t
            theta = castT c * lit (2.0 * pi / 3.0) + lit pi * t + 0.05 * randNormal01 dataKey (castT iOrd)
         in select (ixOrd (ixSnd p) .== 0) (r * cos theta) (r * sin theta)

generateSpiralLabels :: Tab Labels (Expr Int64)
generateSpiralLabels = forIx @Labels (\i -> remT (ixOrd i) 3)

initMLPParams :: Expr Word64 -> Tab ParamVec (Expr Double)
initMLPParams seed =
  let initKey = randSplitKey seed (lit 2)
      s1 = lit (sqrt (2.0 / fromIntegral (natVal (Proxy @NIn))))
      s2 = lit (sqrt (2.0 / fromIntegral (natVal (Proxy @NHidden))))
   in forIx @ParamVec $ \ix ->
        let o = ixOrd ix
            z = randNormal01 initKey (castT o)
         in select (o .< 24) (s1 * z) $
              select (o .< 36) 0.1 $
                select (o .< 180) (s2 * z) $
                  select (o .< 192) 0.1 $
                    select (o .< 228) (s2 * z) 0.0

relu :: (TensorScalar a, Num a, Ord a, Show a) => Expr a -> Expr a
relu x = select (x .> 0) x 0

tanhAct :: (TensorScalar a, Floating a, Show a) => Expr a -> Expr a
tanhAct = tanh

denseLayer ::
  (IxSet n, IxSet dIn, IxSet dOut, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab ('IxProd dOut dIn) (Expr a) ->
  Tab dOut (Expr a) ->
  Tab ('IxProd n dIn) (Expr a) ->
  Tab ('IxProd n dOut) (Expr a)
denseLayer w b xBatch =
  let lin = letTab (matmulT xBatch (transposeTab w))
   in forIx (\p -> (lin ! p) + (b ! ixSnd p))

softmax ::
  (IxSet c, TensorScalar a, Floating a, Show a, TensorMonoid MaxOp a, TensorMonoid AddOp a) =>
  Tab c (Expr a) ->
  Tab c (Expr a)
softmax logits =
  let m = maxIx (logits !)
      exps = letTab $ fmap (\x -> exp (x - m)) logits
      z = sumIx (exps !)
   in fmap (/ z) exps

logSoftmax ::
  (IxSet c, TensorScalar a, Floating a, Show a, TensorMonoid LogSumExpOp a) =>
  Tab c (Expr a) ->
  Tab c (Expr a)
logSoftmax logits =
  let lse = logSumExpIx (logits !)
   in fmap (\x -> x - lse) logits

crossEntropyLoss ::
  forall n c.
  (IxSet n, IxSet c) =>
  Tab ('IxProd n c) (Expr Double) ->
  Tab n (Expr Int64) ->
  Expr Double
crossEntropyLoss logits labels =
  let nSamples = lit (fromIntegral (fromMaybe 1 (sixStaticSize (six @n))))
   in sumIx @n
        ( \i ->
            let lse = logSumExpIx @c (\k -> logits ! ixPair i k)
                y = labels ! i
             in lse - sumIx @c (\k -> select (ixOrd k .== y) (logits ! ixPair i k) 0.0)
        )
        / nSamples

mlpForward :: Tab ParamVec (Expr Double) -> Tab XMat (Expr Double) -> Tab LogitMat (Expr Double)
mlpForward params xMat =
  let w1 = reshapeTab @('IxProd ('IxFin NHidden) ('IxFin NIn)) (sliceTab @('IxFin 24) 0 params)
      b1 = sliceTab @('IxFin NHidden) 24 params
      w2 = reshapeTab @('IxProd ('IxFin NHidden) ('IxFin NHidden)) (sliceTab @('IxFin 144) 36 params)
      b2 = sliceTab @('IxFin NHidden) 180 params
      w3 = reshapeTab @('IxProd ('IxFin NOut) ('IxFin NHidden)) (sliceTab @('IxFin 36) 192 params)
      b3 = sliceTab @('IxFin NOut) 228 params
      h1 = letTab $ fmap relu (denseLayer w1 b1 xMat)
      h2 = letTab $ fmap relu (denseLayer w2 b2 h1)
   in denseLayer w3 b3 h2

mlpLoss :: Expr Double -> Tab XMat (Expr Double) -> Tab Labels (Expr Int64) -> Tab ParamVec (Expr Double) -> Expr Double
mlpLoss weightDecay xMat labels params =
  crossEntropyLoss (letTab (mlpForward params xMat)) labels + 0.5 * weightDecay * quadranceT params

mlpAccuracy :: Tab XMat (Expr Double) -> Tab Labels (Expr Int64) -> Tab ParamVec (Expr Double) -> Expr Double
mlpAccuracy xMat labels params =
  let logits = letTab (mlpForward params xMat)
      nSamples = lit (fromIntegral (natVal (Proxy @NData)))
      correct = sumIx @('IxFin NData) $ \i ->
        let z0 = logits ! ixPair i (ixConst 0)
            z1 = logits ! ixPair i (ixConst 1)
            z2 = logits ! ixPair i (ixConst 2)
            predCls = select (z0 .>= z1 .&& z0 .>= z2) (0 :: Expr Int64) (select (z1 .>= z2) 1 2)
         in select (predCls .== (labels ! i)) 1.0 0.0
   in correct / nSamples

evalNNDiagTensor :: Expr Double -> Tab XMat (Expr Double) -> Tab Labels (Expr Int64) -> Tab ParamVec (Expr Double) -> Tab NNDiag (Expr Double)
evalNNDiagTensor weightDecay xMat labels params =
  let (lossVal, g) = valueAndGrad (mlpLoss weightDecay xMat labels) params
   in tabFromList [lossVal, normT g, mlpAccuracy xMat labels params]

-- | Single bias-corrected Adam step returning @concatTab nextState diag@.
adamStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab XMat (Expr Double) ->
  Tab NNState (Expr Double) ->
  Tab ('IxSum NNState NNDiag) (Expr Double)
adamStepTensor lr weightDecay t xMat st =
  let labels = generateSpiralLabels
      params = forIx @ParamVec (\i -> st ! ixPair (ixConst 0) i)
      m = forIx @ParamVec (\i -> st ! ixPair (ixConst 1) i)
      v = forIx @ParamVec (\i -> st ! ixPair (ixConst 2) i)
      (_, gRaw) = valueAndGrad (mlpLoss weightDecay xMat labels) params
      g = letTab gRaw
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = letTab (b1 *^ m ^+^ (1.0 - b1) *^ g)
      newV = letTab (b2 *^ v ^+^ (1.0 - b2) *^ fmap (\x -> x * x) g)
      newParams =
        letTab $
          forIx @ParamVec $ \i ->
            (params ! i) - lr * ((newM ! i) * invBc1) / (sqrt ((newV ! i) * invBc2) + 1.0e-8)
      nextSt =
        forIx @NNState $ \p ->
          let k = ixOrd (ixFst p)
              j = ixSnd p
           in select (k .== 0) (newParams ! j) (select (k .== 1) (newM ! j) (newV ! j))
      diag = evalNNDiagTensor weightDecay xMat labels newParams
   in concatTab nextSt diag

runNNWith :: CommonOpts -> NNConfig -> IO NNResult
runNNWith opts cfg = do
  _ <- either (ioError . userError) pure (validateNNConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nData = fromIntegral (natVal (Proxy @NData)) :: Int
      nParams = fromIntegral (natVal (Proxy @TotalParams)) :: Int
      nSteps = nnSteps cfg
      (lr, wd) = (nnLearningRate cfg, nnWeightDecay cfg)
  xVec <- runTensorWith opts bCfg emptyDimEnv generateSpiralX seed
  p0 <- runTensorWith opts bCfg emptyDimEnv initMLPParams seed
  d0 <- runTensorWith opts bCfg emptyDimEnv (\x p -> evalNNDiagTensor (lit wd) x generateSpiralLabels p) xVec p0
  let st0 = p0 VS.++ VS.replicate (2 * nParams) 0.0
  (finalSt, diags) <-
    runIterateWithCtx @XMat @NNState @NNDiag
      opts
      bCfg
      emptyDimEnv
      nSteps
      (adamStepTensor (lit lr) (lit wd))
      xVec
      st0
  let traceVec = d0 VS.++ diags
      finalParamsVec = VS.slice 0 nParams finalSt
      isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin xVec && VS.all isFin traceVec && VS.all isFin finalParamsVec)
    then ioError (userError ("NN training diverged to non-finite values for lr=" ++ show lr ++ "; reduce --lr."))
    else pure ()
  let mkRecord t =
        NNStepRecord
          { nrIter = t,
            nrLoss = cleanZero (traceVec VS.! (3 * t)),
            nrGradNorm = cleanZero (traceVec VS.! (3 * t + 1)),
            nrAccuracy = cleanZero (traceVec VS.! (3 * t + 2))
          }
      records = [mkRecord t | t <- [0 .. nSteps]]
      firstRec = mkRecord 0
      lastRec = mkRecord nSteps
  pure
    NNResult
      { nnSeed = seed,
        nnConfig = cfg,
        nnNData = nData,
        nnNParams = nParams,
        nnInitialLoss = nrLoss firstRec,
        nnFinalLoss = nrLoss lastRec,
        nnInitialAccuracy = nrAccuracy firstRec,
        nnFinalAccuracy = nrAccuracy lastRec,
        nnFinalGradNorm = nrGradNorm lastRec,
        nnFinalParams = [cleanZero (finalParamsVec VS.! k) | k <- [0 .. nParams - 1]],
        nnTrace = records
      }

runNN :: CommonOpts -> NNConfig -> IO NNResult
runNN opts cfg = do
  _ <- either (ioError . userError) pure (validateNNConfig cfg)
  res <- runNNWith opts cfg
  outDir <- ensureOutputDir opts
  let plotCfg =
        defaultPlotConfig
          { plotTitle = "MLP Training on 3-Class 2D Spiral (Adam + Janus AD)",
            plotXLabel = "Iteration",
            plotYLabel = "Loss / Accuracy",
            plotWidth = 720,
            plotHeight = 420
          }
  writeCSV
    (outDir </> "nn_training.csv")
    ["iter", "loss", "grad_norm", "accuracy"]
    [[fromIntegral (nrIter r), nrLoss r, nrGradNorm r, nrAccuracy r] | r <- nnTrace res]
  writeLineSVGWith
    (outDir </> "nn_training.svg")
    plotCfg
    [ ("Cross-Entropy Loss", "#1f77b4", [(fromIntegral (nrIter r), nrLoss r) | r <- nnTrace res]),
      ("Accuracy", "#2ca02c", [(fromIntegral (nrIter r), nrAccuracy r) | r <- nnTrace res])
    ]
  putStrLn ("seed = " ++ show (nnSeed res))
  putStrLn ("n_data = " ++ show (nnNData res))
  putStrLn ("n_params = " ++ show (nnNParams res))
  putStrLn ("steps = " ++ show (nnSteps cfg))
  putStrLn ("lr = " ++ fmtVal (nnLearningRate cfg))
  putStrLn ("weight_decay = " ++ fmtVal (nnWeightDecay cfg))
  putStrLn ("initial_loss = " ++ fmtVal (nnInitialLoss res))
  putStrLn ("final_loss = " ++ fmtVal (nnFinalLoss res))
  putStrLn ("grad_norm = " ++ fmtVal (nnFinalGradNorm res))
  putStrLn ("accuracy = " ++ fmtVal (nnFinalAccuracy res))
  pure res
  where
    fmtVal v
      | cleanZero v == 0.0 = "0.0"
      | abs v < 1.0e-4 || abs v >= 1.0e6 = showEFloat (Just 6) v ""
      | otherwise = showFFloat (Just 6) v ""

cleanZero :: Double -> Double
cleanZero v = if abs v < 1.0e-30 then 0.0 else v

run :: CommonOpts -> IO ()
run opts = runNN opts defaultNNConfig >> pure ()
