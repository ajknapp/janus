{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Neural Networks (3-layer ReLU MLP trained with Adam) in purely functional
-- @Janus.Tensor@ (ported from Dex @nn.dx@).
--
-- Composes plain 'Generic' parameter records ('DenseLayer', 'MLPParams'),
-- 'denseLayer', 'relu', 'logSumExpIx' cross-entropy loss, and reverse-mode AD
-- ('vjp', 'AdamState', 'adamStepDefault') with 'iterateWithCtx'.
module Janus.Examples.NN
  ( NIn,
    NHidden,
    NOut,
    NData,
    DenseLayer (..),
    MLPParams (..),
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
import GHC.Generics (Generic)
import GHC.TypeNats (natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Tensor
import Janus.Tensor.AD
  ( AdamState (..),
    adamStepDefault,
    initAdam,
    l2Norm,
    sumSquares,
    vjp,
  )
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NIn = 2
type NHidden = 12
type NOut = 3
type NData = 75

type XMat = IxProd (IxFin NData) (IxFin NIn)
type Labels = IxFin NData
type NNDiag = IxFin 3

-- | Dense linear layer @(W :: [dOut, dIn], b :: [dOut])@.
data DenseLayer dIn dOut = DenseLayer
  { dlW :: !(MatrixTab dOut dIn (Expr Double)),
    dlB :: !(VectorTab dOut (Expr Double))
  }
  deriving stock (Generic)

-- | 3-layer MLP parameter record differentiated directly via reverse-mode AD.
data MLPParams = MLPParams
  { mlpL1 :: !(DenseLayer NIn NHidden),
    mlpL2 :: !(DenseLayer NHidden NHidden),
    mlpL3 :: !(DenseLayer NHidden NOut)
  }
  deriving stock (Generic)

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

generateSpiralX :: Expr Word64 -> MatrixTab NData NIn (Expr Double)
generateSpiralX seed =
  let dataKey = randSplitKey seed (lit 1)
   in forIx @XMat $ \(IxPair (IxOrd iOrd) (IxOrd col)) ->
        let c = remT iOrd 3
            t = (castT (quotT iOrd 3) + 0.5) / 25.0
            r = 0.25 + 0.75 * t
            theta = castT c * lit (2.0 * pi / 3.0) + lit pi * t + 0.05 * randNormal01 dataKey (castT iOrd)
         in select (col .== 0) (r * cos theta) (r * sin theta)

generateSpiralLabels :: VectorTab NData (Expr Int64)
generateSpiralLabels = forIx @Labels (\i -> remT (ixOrd i) 3)

initMLPParams :: Expr Word64 -> MLPParams
initMLPParams seed =
  let initKey = randSplitKey seed (lit 2)
      s1 = lit (sqrt (2.0 / fromIntegral (natVal (Proxy @NIn))))
      s2 = lit (sqrt (2.0 / fromIntegral (natVal (Proxy @NHidden))))
      w1 = forIx @(IxProd (IxFin NHidden) (IxFin NIn)) (\ix -> s1 * randNormal01 initKey (castT (ixOrd ix)))
      b1 = forIx @(IxFin NHidden) (const 0.1)
      w2 = forIx @(IxProd (IxFin NHidden) (IxFin NHidden)) (\ix -> s2 * randNormal01 initKey (castT (36 + ixOrd ix)))
      b2 = forIx @(IxFin NHidden) (const 0.1)
      w3 = forIx @(IxProd (IxFin NOut) (IxFin NHidden)) (\ix -> s2 * randNormal01 initKey (castT (192 + ixOrd ix)))
      b3 = forIx @(IxFin NOut) (const 0.0)
   in MLPParams
        { mlpL1 = DenseLayer w1 b1,
          mlpL2 = DenseLayer w2 b2,
          mlpL3 = DenseLayer w3 b3
        }

relu :: (TensorScalar a, Num a, Ord a, Show a) => Expr a -> Expr a
relu x = select (x .> 0) x 0

tanhAct :: (TensorScalar a, Floating a, Show a) => Expr a -> Expr a
tanhAct = tanh

denseLayer ::
  forall n dIn dOut a.
  (IxSet n, IxSet dIn, IxSet dOut, TensorScalar a, Num a, Show a) =>
  Tab (IxProd dOut dIn) (Expr a) ->
  Tab dOut (Expr a) ->
  Tab (IxProd n dIn) (Expr a) ->
  Tab (IxProd n dOut) (Expr a)
denseLayer w b xBatch =
  let lin = matmul xBatch (transposeTab w)
      onesCol = forIx @(IxProd n IxUnit) (\_ -> (1 :: Expr a))
      bRow = forIx @(IxProd IxUnit dOut) (\(IxPair _ j) -> b ! j)
      biasMat = matmul onesCol bRow
   in forIx (\p -> (lin ! p) + (biasMat ! p))

softmax ::
  (IxSet c, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab c (Expr a) ->
  Tab c (Expr a)
softmax logits =
  let m = maxIx (logits !)
      exps = forIx (\i -> exp ((logits ! i) - m))
      z = sumIx (exps !)
   in fmap (/ z) exps

logSoftmax ::
  (IxSet c, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab c (Expr a) ->
  Tab c (Expr a)
logSoftmax logits =
  let lse = logSumExpIx (logits !)
   in fmap (\x -> x - lse) logits

crossEntropyLoss ::
  forall n c.
  (IxSet n, IxSet c) =>
  Tab (IxProd n c) (Expr Double) ->
  Tab n (Expr Int64) ->
  Expr Double
crossEntropyLoss logits labels =
  let nSamples = lit (fromIntegral (fromMaybe 1 (sixStaticSize (six @n))))
      lseVec = contractWith @LogSR $ \i -> sumOver $ \k -> ind2 logits i k
      oneHot = forIx @(IxProd n c) (\(IxPair i k) -> select (ixOrd k .== (labels ! i)) 1.0 0.0)
      sumLse = sumIx @n (lseVec !)
      sumTarget = contractScalar $ sumOver $ \i k -> ind2 oneHot i k .* ind2 logits i k
   in (sumLse - sumTarget) / nSamples

mlpForward :: MLPParams -> MatrixTab NData NIn (Expr Double) -> MatrixTab NData NOut (Expr Double)
mlpForward (MLPParams (DenseLayer w1 b1) (DenseLayer w2 b2) (DenseLayer w3 b3)) xMat =
  let h1 = fmap relu (denseLayer w1 b1 xMat)
      h2 = fmap relu (denseLayer w2 b2 h1)
   in denseLayer w3 b3 h2

mlpLoss :: Expr Double -> MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams -> Expr Double
mlpLoss weightDecay xMat labels params =
  crossEntropyLoss (mlpForward params xMat) labels + 0.5 * weightDecay * sumSquares params

accuracyFromLogits :: MatrixTab NData NOut (Expr Double) -> VectorTab NData (Expr Int64) -> Expr Double
accuracyFromLogits logits labels =
  let nSamples = lit (fromIntegral (natVal (Proxy @NData)))
      correct = sumIx @(IxFin NData) $ \i ->
        select (argmaxIx @(IxFin NOut) (\c -> logits ! IxPair i c) .== (labels ! i)) 1.0 0.0
   in correct / nSamples

mlpAccuracy :: MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams -> Expr Double
mlpAccuracy xMat labels params =
  accuracyFromLogits (mlpForward params xMat) labels

mlpLossLogitsAndGrad ::
  Expr Double ->
  MatrixTab NData NIn (Expr Double) ->
  VectorTab NData (Expr Int64) ->
  MLPParams ->
  (Expr Double, MatrixTab NData NOut (Expr Double), MLPParams)
mlpLossLogitsAndGrad weightDecay xMat labels params =
  let zeroLogits :: MatrixTab NData NOut (Expr Double)
      zeroLogits = forIx (const 0.0)
      ((lossVal, logits), g) =
        vjp
          ( \p ->
              let l = mlpForward p xMat
               in (crossEntropyLoss l labels + 0.5 * weightDecay * sumSquares p, l)
          )
          params
          (1.0 :: Expr Double, zeroLogits)
   in (lossVal, logits, g)

evalNNDiagTensor :: Expr Double -> MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams -> VectorTab 3 (Expr Double)
evalNNDiagTensor weightDecay xMat labels params =
  let (lossVal, logits, g) = mlpLossLogitsAndGrad weightDecay xMat labels params
   in tabFromList [lossVal, l2Norm g, accuracyFromLogits logits labels]

-- | Single bias-corrected Adam step over 'MLPParams', logging
-- @[loss, gradNorm, accuracy]@ for the current parameters by reusing the
-- single forward pass inside 'vjp'.
adamStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  MatrixTab NData NIn (Expr Double) ->
  AdamState MLPParams ->
  (AdamState MLPParams, VectorTab 3 (Expr Double))
adamStepTensor lr weightDecay t xMat st =
  let labels = generateSpiralLabels
      (lossVal, logits, g) = mlpLossLogitsAndGrad weightDecay xMat labels (adamParams st)
      acc = accuracyFromLogits logits labels
      nextSt = adamStepDefault lr t st g
      diag = tabFromList @NNDiag [lossVal, l2Norm g, acc]
   in (nextSt, diag)

runNNWith :: CommonOpts -> NNConfig -> IO NNResult
runNNWith opts cfg = do
  _ <- either (ioError . userError) pure (validateNNConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nData = fromIntegral (natVal (Proxy @NData)) :: Int
      nSteps = nnSteps cfg
      (lr, wd) = (nnLearningRate cfg, nnWeightDecay cfg)
      dEnv = bindDim "Steps" nSteps emptyDimEnv
  xVec :&: finalParamsVec :&: diags :&: dFinal <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s ->
          let xMat = generateSpiralX s
              st0 = initAdam (initMLPParams s)
              (finSt, ds) =
                iterateWithCtx @(IxDyn "Steps")
                  (adamStepTensor (lit lr) (lit wd))
                  xMat
                  st0
              finP = adamParams finSt
              dF = evalNNDiagTensor (lit wd) xMat generateSpiralLabels finP
           in xMat :&: finP :&: ds :&: dF
      )
      seed
  let nParams = VS.length finalParamsVec
      traceVec = diags VS.++ dFinal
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
