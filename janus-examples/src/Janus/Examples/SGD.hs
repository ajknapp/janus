{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Stochastic Gradient Descent (SGD) with classical momentum in
-- @Janus.Tensor@ (ported from Dex @sgd.dx@).
--
-- Implements the polymorphic update rule via @Linear.Additive@ ('^+^', '^-^',
-- '*^') and reverse-mode AD ('valueAndGrad'), iterated via
-- 'Common.Tensor.runIterateWithCtx'.
module Janus.Examples.SGD
  ( NDim,
    NData,
    NBatch,
    SGDConfig (..),
    defaultSGDConfig,
    validateSGDConfig,
    SGDStepRecord (..),
    SGDResult (..),
    trueParams,
    generateDataset,
    fullBatchLoss,
    minibatchLoss,
    sgdStep,
    sgdStepValueAndGrad,
    sgdStepTensor,
    evalFullDiagTensor,
    runSGDWith,
    runSGD,
    run,
  )
where

import Data.Int (Int64)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.TypeNats (natVal)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randIndex, randNormal01, randSplitKey)
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (runIterateWithCtx, tabFromList)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NDim = 4
type NData = 64
type NBatch = 8

type DatasetMat = 'IxProd ('IxFin NData) ('IxFin 5)
type SGDState = 'IxProd ('IxFin 2) ('IxFin NDim)
type SGDDiag = 'IxFin 7

data SGDConfig = SGDConfig
  { sgdStepSize :: !Double,
    sgdDecay :: !Double,
    sgdSteps :: !Int,
    sgdNoiseSigma :: !Double
  }
  deriving (Eq, Show)

defaultSGDConfig :: SGDConfig
defaultSGDConfig = SGDConfig {sgdStepSize = 0.12, sgdDecay = 0.85, sgdSteps = 200, sgdNoiseSigma = 0.0}

validateSGDConfig :: SGDConfig -> Either String SGDConfig
validateSGDConfig cfg
  | not (isFin (sgdStepSize cfg)) || sgdStepSize cfg <= 0.0 || sgdStepSize cfg > 100.0 =
      Left ("Invalid step-size " ++ show (sgdStepSize cfg) ++ ": expected a finite number in (0, 100].")
  | not (isFin (sgdDecay cfg)) || sgdDecay cfg < 0.0 || sgdDecay cfg >= 1.0 =
      Left ("Invalid decay " ++ show (sgdDecay cfg) ++ ": expected a finite number in [0, 1).")
  | sgdSteps cfg < 1 || sgdSteps cfg > 100000 =
      Left ("Invalid steps " ++ show (sgdSteps cfg) ++ ": expected an integer in [1, 100000].")
  | not (isFin (sgdNoiseSigma cfg)) || sgdNoiseSigma cfg < 0.0 =
      Left ("Invalid noise-sigma " ++ show (sgdNoiseSigma cfg) ++ ": expected a finite number >= 0.")
  | otherwise = Right cfg
  where
    isFin x = not (isNaN x || isInfinite x)

data SGDStepRecord = SGDStepRecord
  { srIter :: !Int,
    srLoss :: !Double,
    srVanillaLoss :: !Double,
    srGradNorm :: !Double,
    srParamError :: !Double,
    srParams :: ![Double]
  }
  deriving (Eq, Show)

data SGDResult = SGDResult
  { sgdSeed :: !Word64,
    sgdConfig :: !SGDConfig,
    sgdDim :: !Int,
    sgdNData :: !Int,
    sgdBatchSize :: !Int,
    sgdInitialLoss :: !Double,
    sgdFinalLoss :: !Double,
    sgdVanillaFinalLoss :: !Double,
    sgdFinalGradNorm :: !Double,
    sgdParamError :: !Double,
    sgdFinalParams :: ![Double],
    sgdTrueParams :: ![Double],
    sgdTrace :: ![SGDStepRecord]
  }
  deriving (Eq, Show)

trueParams :: Tab ('IxFin NDim) (Expr Double)
trueParams = tabFromList [1.5, -2.0, 0.75, 1.25]

-- | Generate well-conditioned synthetic dataset @(A, y)@ packed as @64 x 5@.
generateDataset :: Expr Word64 -> Expr Double -> Tab DatasetMat (Expr Double)
generateDataset seed sigma =
  let aKey = randSplitKey seed (lit 1)
      yKey = randSplitKey seed (lit 2)
      diagScales = tabFromList @('IxFin NDim) [1.0, 1.5, 2.0, 2.5]
      aMat =
        letTab $
          forIx @('IxProd ('IxFin NData) ('IxFin NDim)) $ \p ->
            let r = ixOrd (ixFst p)
                c = ixSnd p
                diagTerm = select (remT r 4 .== ixOrd c) (diagScales ! c) 0.0
             in diagTerm + 0.25 * randNormal01 aKey (castT (r * 4 + ixOrd c))
      yClean = letTab (matvecT aMat trueParams)
      yNoisy = letTab $ forIx @('IxFin NData) (\i -> (yClean ! i) + sigma * randNormal01 yKey (castT (ixOrd i)))
   in forIx $ \p ->
        let (r, c) = (ixFst p, ixOrd (ixSnd p))
            cIx = ixFromOrd @('IxFin NDim) (select (c .== 4) 0 c)
         in select (c .== 4) (yNoisy ! r) (aMat ! ixPair r cIx)

unpackDataset :: Tab DatasetMat (Expr Double) -> (Tab ('IxProd ('IxFin NData) ('IxFin NDim)) (Expr Double), Tab ('IxFin NData) (Expr Double))
unpackDataset ds =
  ( forIx (\p -> ds ! ixPair (ixFst p) (ixFromOrd (ixOrd (ixSnd p)))),
    forIx (\r -> ds ! ixPair r (ixConst 4))
  )

-- | Full-batch MSE objective @0.5 / N * ||A x - y||_2^2@.
fullBatchLoss ::
  Tab ('IxProd ('IxFin NData) ('IxFin NDim)) (Expr Double) ->
  Tab ('IxFin NData) (Expr Double) ->
  Tab ('IxFin NDim) (Expr Double) ->
  Expr Double
fullBatchLoss aMat yVec x =
  0.5 * quadranceT (letTab (matvecT aMat x ^-^ yVec)) / lit (fromIntegral (natVal (Proxy @NData)))

-- | Stochastic minibatch MSE over @NBatch = 8@ random rows.
minibatchLoss ::
  Expr Word64 ->
  Expr Int64 ->
  Tab ('IxProd ('IxFin NData) ('IxFin NDim)) (Expr Double) ->
  Tab ('IxFin NData) (Expr Double) ->
  Tab ('IxFin NDim) (Expr Double) ->
  Expr Double
minibatchLoss seed iter aMat yVec x =
  let batchKey = randSplitKey seed (castT iter + lit 100)
      nDataI = lit (fromIntegral (natVal (Proxy @NData)) :: Int64)
      batchSqErr = sumIx @('IxFin NBatch) $ \b ->
        let rowIdx = ixFromOrd @('IxFin NData) (randIndex batchKey (castT (ixOrd b)) nDataI)
            predB = sumIx @('IxFin NDim) (\k -> (aMat ! ixPair rowIdx k) * (x ! k))
            errB = predB - (yVec ! rowIdx)
         in errB * errB
   in 0.5 * batchSqErr / lit (fromIntegral (natVal (Proxy @NBatch)))

-- | Polymorphic momentum SGD step matching Dex @sgd.dx@.
sgdStep ::
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Expr a ->
  Expr a ->
  (Tab i (Expr a) -> Expr Int64 -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr Int64 ->
  (Tab i (Expr a), Tab i (Expr a))
sgdStep stepSize decay gradFunc x m iter =
  let newM = letTab (decay *^ m ^+^ gradFunc x iter)
      newX = letTab (x ^-^ stepSize *^ newM)
   in (newX, newM)

-- | Joint value-and-gradient momentum SGD step via 'valueAndGrad'.
sgdStepValueAndGrad ::
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a, TensorMonoid AddOp a) =>
  Expr a ->
  Expr a ->
  (Tab i (Expr a) -> Expr Int64 -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr Int64 ->
  (Expr a, Tab i (Expr a), Tab i (Expr a), Expr a)
sgdStepValueAndGrad stepSize decay lossFunc x m iter =
  let (lossVal, g) = valueAndGrad (\p -> lossFunc p iter) x
      gS = letTab g
      newM = letTab (decay *^ m ^+^ gS)
      newX = letTab (x ^-^ stepSize *^ newM)
   in (lossVal, newX, newM, normT gS)

-- | Full-batch diagnostic row @[full_loss, full_grad_norm, param_error, x0..x3]@.
evalFullDiagTensor ::
  Tab ('IxProd ('IxFin NData) ('IxFin NDim)) (Expr Double) ->
  Tab ('IxFin NData) (Expr Double) ->
  Tab ('IxFin NDim) (Expr Double) ->
  Tab SGDDiag (Expr Double)
evalFullDiagTensor aMat yVec x =
  let (fullLoss, fullG) = valueAndGrad (fullBatchLoss aMat yVec) x
      meta = tabFromList @('IxFin 3) [fullLoss, normT fullG, normT (x ^-^ trueParams)]
   in forIx @SGDDiag $ \ix ->
        let o = ixOrd ix
         in select (o .< 3) (meta ! ixFromOrd (select (o .< 3) o 0)) (x ! ixFromOrd (select (o .>= 3) (o - 3) 0))

-- | Single-step packed stochastic momentum SGD kernel for 'runIterateWithCtx'.
sgdStepTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab DatasetMat (Expr Double) ->
  Tab SGDState (Expr Double) ->
  Tab ('IxSum SGDState SGDDiag) (Expr Double)
sgdStepTensor seed stepSize decay t ds st =
  let (aMat, yVec) = unpackDataset ds
      x = forIx @('IxFin NDim) (\k -> st ! ixPair (ixConst 0) k)
      m = forIx @('IxFin NDim) (\k -> st ! ixPair (ixConst 1) k)
      (_, newX, newM, _) = sgdStepValueAndGrad stepSize decay (\p it -> minibatchLoss seed it aMat yVec p) x m t
      nextSt = forIx @SGDState $ \p -> select (ixOrd (ixFst p) .== 0) (newX ! ixSnd p) (newM ! ixSnd p)
      diag = evalFullDiagTensor aMat yVec newX
   in concatTab nextSt diag

runChain :: CommonOpts -> CBuildConfig -> Word64 -> Int -> Double -> Double -> VS.Vector Double -> IO (VS.Vector Double)
runChain opts bCfg seed nSteps stepSize decay dataFlat = do
  let x0 = VS.replicate 4 0.0
      st0 = VS.replicate 8 0.0
  d0 <-
    runTensorWith opts bCfg emptyDimEnv
      (\ds x -> let (a, y) = unpackDataset ds in evalFullDiagTensor a y x)
      dataFlat
      x0
  (_, diags) <-
    runIterateWithCtx @DatasetMat @SGDState @SGDDiag
      opts
      bCfg
      emptyDimEnv
      nSteps
      (sgdStepTensor (lit seed) (lit stepSize) (lit decay))
      dataFlat
      st0
  pure (d0 VS.++ diags)

runSGDWith :: CommonOpts -> SGDConfig -> IO SGDResult
runSGDWith opts cfg = do
  _ <- either (ioError . userError) pure (validateSGDConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nDim = fromIntegral (natVal (Proxy @NDim)) :: Int
      nData = fromIntegral (natVal (Proxy @NData)) :: Int
      nBatch = fromIntegral (natVal (Proxy @NBatch)) :: Int
      nSteps = sgdSteps cfg
  dataFlat <- runTensorWith opts bCfg emptyDimEnv generateDataset seed (sgdNoiseSigma cfg)
  trueVec <- runTensorWith opts bCfg emptyDimEnv trueParams
  momTrace <- runChain opts bCfg seed nSteps (sgdStepSize cfg) (sgdDecay cfg) dataFlat
  vanTrace <- runChain opts bCfg seed nSteps (sgdStepSize cfg) 0.0 dataFlat
  let isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin dataFlat && VS.all isFin trueVec && VS.all isFin momTrace && VS.all isFin vanTrace)
    then ioError (userError ("SGD diverged to non-finite values for step-size=" ++ show (sgdStepSize cfg) ++ "; reduce --step-size."))
    else pure ()
  let mkRecord t =
        let base = 7 * t
         in SGDStepRecord
              { srIter = t,
                srLoss = cleanZero (momTrace VS.! base),
                srVanillaLoss = cleanZero (vanTrace VS.! base),
                srGradNorm = cleanZero (momTrace VS.! (base + 1)),
                srParamError = cleanZero (momTrace VS.! (base + 2)),
                srParams = [cleanZero (momTrace VS.! (base + 3 + k)) | k <- [0 .. nDim - 1]]
              }
      records = [mkRecord t | t <- [0 .. nSteps]]
      firstRec = mkRecord 0
      lastRec = mkRecord nSteps
  pure
    SGDResult
      { sgdSeed = seed,
        sgdConfig = cfg,
        sgdDim = nDim,
        sgdNData = nData,
        sgdBatchSize = nBatch,
        sgdInitialLoss = srLoss firstRec,
        sgdFinalLoss = srLoss lastRec,
        sgdVanillaFinalLoss = srVanillaLoss lastRec,
        sgdFinalGradNorm = srGradNorm lastRec,
        sgdParamError = srParamError lastRec,
        sgdFinalParams = srParams lastRec,
        sgdTrueParams = [cleanZero (trueVec VS.! k) | k <- [0 .. nDim - 1]],
        sgdTrace = records
      }

runSGD :: CommonOpts -> SGDConfig -> IO SGDResult
runSGD opts cfg = do
  _ <- either (ioError . userError) pure (validateSGDConfig cfg)
  res <- runSGDWith opts cfg
  outDir <- ensureOutputDir opts
  let plotCfg =
        defaultPlotConfig
          { plotTitle = "Stochastic Gradient Descent with Momentum",
            plotXLabel = "Iteration",
            plotYLabel = "Full-Batch Loss L(x)",
            plotWidth = 720,
            plotHeight = 420
          }
  writeCSV
    (outDir </> "sgd_convergence.csv")
    ["iter", "loss", "vanilla_loss", "grad_norm", "param_error"]
    [[fromIntegral (srIter r), srLoss r, srVanillaLoss r, srGradNorm r, srParamError r] | r <- sgdTrace res]
  writeLineSVGWith
    (outDir </> "sgd_convergence.svg")
    plotCfg
    [ ("Momentum SGD (decay=" ++ fmtF 2 (sgdDecay cfg) ++ ")", "#1f77b4", [(fromIntegral (srIter r), srLoss r) | r <- sgdTrace res]),
      ("Vanilla SGD (decay=0.0)", "#ff7f0e", [(fromIntegral (srIter r), srVanillaLoss r) | r <- sgdTrace res])
    ]
  putStrLn ("seed = " ++ show (sgdSeed res))
  putStrLn ("steps = " ++ show (sgdSteps cfg))
  putStrLn ("step_size = " ++ fmtVal (sgdStepSize cfg))
  putStrLn ("decay = " ++ fmtVal (sgdDecay cfg))
  putStrLn ("noise_sigma = " ++ fmtVal (sgdNoiseSigma cfg))
  putStrLn ("initial_loss = " ++ fmtVal (sgdInitialLoss res))
  putStrLn ("vanilla_final_loss = " ++ fmtVal (sgdVanillaFinalLoss res))
  putStrLn ("final_loss = " ++ fmtVal (sgdFinalLoss res))
  putStrLn ("grad_norm = " ++ fmtVal (sgdFinalGradNorm res))
  putStrLn ("param_error = " ++ fmtVal (sgdParamError res))
  putStrLn ("x* = [" ++ intercalate ", " (map (fmtF 6) (sgdFinalParams res)) ++ "]")
  putStrLn ("x_true = [" ++ intercalate ", " (map (fmtF 6) (sgdTrueParams res)) ++ "]")
  pure res
  where
    fmtF d v = showFFloat (Just d) (cleanZero v) ""
    fmtVal v
      | cleanZero v == 0.0 = "0.0"
      | abs v < 1.0e-4 || abs v >= 1.0e6 = showEFloat (Just 6) v ""
      | otherwise = showFFloat (Just 6) v ""

cleanZero :: Double -> Double
cleanZero v = if abs v < 1.0e-30 then 0.0 else v

run :: CommonOpts -> IO ()
run opts = runSGD opts defaultSGDConfig >> pure ()
