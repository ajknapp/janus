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
-- Composes structured HKD parameter records ('DenseLayer', 'MLPParams'),
-- 'denseLayer', 'relu', 'logSumExpIx' cross-entropy loss, and reverse-mode
-- HKD AD ('valueAndGrad', 'adAdamUpdate') with 'iterateStepsWithCtx'.
module Janus.Examples.NN
  ( NIn,
    NHidden,
    NOut,
    NData,
    TotalParams,
    DenseLayer (..),
    MLPParams (..),
    mlpTemplate,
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
import qualified Data.Kind as K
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
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adAdamUpdate,
    adNorm,
    adPackVec,
    adQuadrance,
    adUnpackVec,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    vjp,
  )
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NIn = 2
type NHidden = 12
type NOut = 3
type NData = 75
type TotalParams = 231

type ParamVec = IxFin TotalParams
type XMat = IxProd (IxFin NData) (IxFin NIn)
type Labels = IxFin NData
type NNState = IxProd (IxFin 3) ParamVec
type NNDiag = IxFin 3

-- | HKD dense linear layer @(W :: [dOut, dIn], b :: [dOut])@.
data DenseLayer dIn dOut (f :: K.Type -> K.Type) = DenseLayer
  { dlW :: !(f (MatrixTab dOut dIn (Expr Double))),
    dlB :: !(f (VectorTab dOut (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor (DenseLayer dIn dOut) where ffmap = ffmapDefault

instance FFoldable (DenseLayer dIn dOut) where ffoldMap = ffoldMapDefault

instance FTraversable (DenseLayer dIn dOut) where ftraverse = gftraverse

instance FZip (DenseLayer dIn dOut) where fzipWith = gfzipWith

-- | Nested HKD 3-layer MLP parameter structure differentiated directly via
-- @FTraversable@ reverse-mode AD without manual flat-vector slicing.
data MLPParams (f :: K.Type -> K.Type) = MLPParams
  { mlpL1 :: !(DenseLayer NIn NHidden f),
    mlpL2 :: !(DenseLayer NHidden NHidden f),
    mlpL3 :: !(DenseLayer NHidden NOut f)
  }
  deriving stock (Generic)

instance FFunctor MLPParams where ffmap = ffmapDefault

instance FFoldable MLPParams where ffoldMap = ffoldMapDefault

instance FTraversable MLPParams where ftraverse = gftraverse

instance FZip MLPParams where fzipWith = gfzipWith

mlpTemplate :: MLPParams ADVal
mlpTemplate =
  MLPParams
    { mlpL1 = DenseLayer (ADTab (forIx (const 0.0))) (ADTab (forIx (const 0.0))),
      mlpL2 = DenseLayer (ADTab (forIx (const 0.0))) (ADTab (forIx (const 0.0))),
      mlpL3 = DenseLayer (ADTab (forIx (const 0.0))) (ADTab (forIx (const 0.0)))
    }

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

initMLPParams :: Expr Word64 -> MLPParams ADVal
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
        { mlpL1 = DenseLayer (ADTab w1) (ADTab b1),
          mlpL2 = DenseLayer (ADTab w2) (ADTab b2),
          mlpL3 = DenseLayer (ADTab w3) (ADTab b3)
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

mlpForward :: MLPParams ADVal -> MatrixTab NData NIn (Expr Double) -> MatrixTab NData NOut (Expr Double)
mlpForward (MLPParams (DenseLayer (ADTab w1) (ADTab b1)) (DenseLayer (ADTab w2) (ADTab b2)) (DenseLayer (ADTab w3) (ADTab b3))) xMat =
  let h1 = fmap relu (denseLayer w1 b1 xMat)
      h2 = fmap relu (denseLayer w2 b2 h1)
   in denseLayer w3 b3 h2

mlpLoss :: Expr Double -> MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams ADVal -> Expr Double
mlpLoss weightDecay xMat labels params =
  crossEntropyLoss (mlpForward params xMat) labels + 0.5 * weightDecay * adQuadrance params

accuracyFromLogits :: MatrixTab NData NOut (Expr Double) -> VectorTab NData (Expr Int64) -> Expr Double
accuracyFromLogits logits labels =
  let nSamples = lit (fromIntegral (natVal (Proxy @NData)))
      correct = sumIx @(IxFin NData) $ \i ->
        select (argmaxIx @(IxFin NOut) (\c -> logits ! IxPair i c) .== (labels ! i)) 1.0 0.0
   in correct / nSamples

mlpAccuracy :: MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams ADVal -> Expr Double
mlpAccuracy xMat labels params =
  accuracyFromLogits (mlpForward params xMat) labels

mlpLossLogitsAndGrad ::
  Expr Double ->
  MatrixTab NData NIn (Expr Double) ->
  VectorTab NData (Expr Int64) ->
  MLPParams ADVal ->
  (Expr Double, MatrixTab NData NOut (Expr Double), MLPParams ADVal)
mlpLossLogitsAndGrad weightDecay xMat labels params =
  let zeroLogits :: MatrixTab NData NOut (Expr Double)
      zeroLogits = forIx (const 0.0)
      ((lossVal, logits), g) =
        vjp
          ( \p ->
              let l = mlpForward p xMat
               in (crossEntropyLoss l labels + 0.5 * weightDecay * adQuadrance p, l)
          )
          params
          (1.0 :: Expr Double, zeroLogits)
   in (lossVal, logits, g)

evalNNDiagTensor :: Expr Double -> MatrixTab NData NIn (Expr Double) -> VectorTab NData (Expr Int64) -> MLPParams ADVal -> VectorTab 3 (Expr Double)
evalNNDiagTensor weightDecay xMat labels params =
  let (lossVal, logits, g) = mlpLossLogitsAndGrad weightDecay xMat labels params
   in tabFromList [lossVal, adNorm g, accuracyFromLogits logits labels]

-- | Single bias-corrected Adam step over structured 'MLPParams' returning
-- @concatTab nextState diag@, logging @[loss, gradNorm, accuracy]@ for the
-- current @params@ by reusing the single forward pass inside 'vjp'.
adamStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  MatrixTab NData NIn (Expr Double) ->
  MatrixTab 3 TotalParams (Expr Double) ->
  Tab (IxSum NNState NNDiag) (Expr Double)
adamStepTensor lr weightDecay t xMat st =
  let labels = generateSpiralLabels
      params = adUnpackVec mlpTemplate (forIx @ParamVec (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec mlpTemplate (forIx @ParamVec (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec mlpTemplate (forIx @ParamVec (\i -> st ! IxPair (IxConst 2) i))
      (lossVal, logits, g) = mlpLossLogitsAndGrad weightDecay xMat labels params
      acc = accuracyFromLogits logits labels
      (newParams, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t params m v g
      newParamsVec = adPackVec @TotalParams newParams
      newMVec = adPackVec @TotalParams newM
      newVVec = adPackVec @TotalParams newV
      nextSt =
        forIx @NNState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParamsVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @NNDiag [lossVal, adNorm g, acc]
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
      dEnv = bindDim "Steps" nSteps emptyDimEnv
  xVec :&: finalParamsVec :&: diags :&: dFinal <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s ->
          let xMat = generateSpiralX s
              p0 = adPackVec @TotalParams (initMLPParams s)
              st0 =
                forIx @NNState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (p0 ! j) 0.0
              (finSt, ds) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (adamStepTensor (lit lr) (lit wd))
                  xMat
                  st0
              finPVec = forIx @ParamVec (\j -> finSt ! IxPair (IxConst 0) j)
              finP = adUnpackVec mlpTemplate finPVec
              dF = evalNNDiagTensor (lit wd) xMat generateSpiralLabels finP
           in xMat :&: finPVec :&: ds :&: dF
      )
      seed
  let traceVec = diags VS.++ dFinal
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
