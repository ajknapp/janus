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
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NDim = 4
type NData = 64
type NBatch = 8

type SGDState = IxProd (IxFin 2) (IxFin NDim)
type SGDDiag = IxFin 7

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

trueParams :: VectorTab NDim (Expr Double)
trueParams = tabFromList [1.5, -2.0, 0.75, 1.25]

-- | Generate well-conditioned synthetic dataset @(A, y)@ packed as @64 x 5@.
generateDataset :: Expr Word64 -> Expr Double -> MatrixTab NData 5 (Expr Double)
generateDataset seed sigma =
  let aKey = randSplitKey seed (lit 1)
      yKey = randSplitKey seed (lit 2)
      diagScales = tabFromList @(IxFin NDim) [1.0, 1.5, 2.0, 2.5]
      aMat =
        forIx @(IxProd (IxFin NData) (IxFin NDim)) $ \(IxPair (IxOrd r) c@(IxOrd cOrd)) ->
          let diagTerm = select (remT r 4 .== cOrd) (diagScales ! c) 0.0
           in diagTerm + 0.25 * randNormal01 aKey (castT (r * 4 + cOrd))
      yClean = matvec aMat trueParams
      yNoisy = forIx @(IxFin NData) (\i -> (yClean ! i) + sigma * randNormal01 yKey (castT (ixOrd i)))
   in forIx $ \(IxPair r (IxOrd c)) ->
        let cIx = IxOrd (select (c .== 4) 0 c)
         in select (c .== 4) (yNoisy ! r) (aMat ! IxPair r cIx)

unpackDataset :: MatrixTab NData 5 (Expr Double) -> (MatrixTab NData NDim (Expr Double), VectorTab NData (Expr Double))
unpackDataset ds =
  ( forIx (\(IxPair r (IxOrd cOrd)) -> ds ! IxPair r (IxOrd cOrd)),
    forIx (\r -> ds ! IxPair r (IxConst 4))
  )

-- | Full-batch MSE objective @0.5 / N * ||A x - y||_2^2@.
fullBatchLoss ::
  MatrixTab NData NDim (Expr Double) ->
  VectorTab NData (Expr Double) ->
  VectorTab NDim (Expr Double) ->
  Expr Double
fullBatchLoss aMat yVec x =
  0.5 * quadrance (liftA2 (-) (matvec aMat x) yVec) / lit (fromIntegral (natVal (Proxy @NData)))

-- | Stochastic minibatch MSE over @NBatch = 8@ random rows.
minibatchLoss ::
  Expr Word64 ->
  Expr Int64 ->
  MatrixTab NData NDim (Expr Double) ->
  VectorTab NData (Expr Double) ->
  VectorTab NDim (Expr Double) ->
  Expr Double
minibatchLoss seed iter aMat yVec x =
  let batchKey = randSplitKey seed (castT iter + lit 100)
      nDataI = lit (fromIntegral (natVal (Proxy @NData)) :: Int64)
      rowIdxs :: Tab (IxFin NBatch) (Expr Int64)
      rowIdxs = forIx @(IxFin NBatch) (\b -> randIndex batchKey (castT (ixOrd b)) nDataI)
      aBatch :: MatrixTab NBatch NDim (Expr Double)
      aBatch = forIx (\(IxPair b k) -> aMat ! IxPair (IxOrd (rowIdxs ! b)) k)
      yBatch :: VectorTab NBatch (Expr Double)
      yBatch = forIx (\b -> yVec ! IxOrd (rowIdxs ! b))
      preds :: VectorTab NBatch (Expr Double)
      preds = contract $ \b -> sumOver $ \k -> ind aBatch b k .* ind x k
      batchSqErr = quadrance (liftA2 (-) preds yBatch)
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
  let newM = liftA2 (\mi gi -> decay * mi + gi) m (gradFunc x iter)
      newX = liftA2 (\xi mi -> xi - stepSize * mi) x newM
   in (newX, newM)

-- | Joint value-and-gradient momentum SGD step via 'valueAndGrad'.
sgdStepValueAndGrad ::
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Expr a ->
  Expr a ->
  (Tab i (Expr a) -> Expr Int64 -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr Int64 ->
  (Expr a, Tab i (Expr a), Tab i (Expr a), Expr a)
sgdStepValueAndGrad stepSize decay lossFunc x m iter =
  let (lossVal, g) = valueAndGrad (\p -> lossFunc p iter) x
      newM = liftA2 (\mi gi -> decay * mi + gi) m g
      newX = liftA2 (\xi mi -> xi - stepSize * mi) x newM
   in (lossVal, newX, newM, norm g)

-- | Full-batch diagnostic row @[full_loss, full_grad_norm, param_error, x0..x3]@.
evalFullDiagTensor ::
  MatrixTab NData NDim (Expr Double) ->
  VectorTab NData (Expr Double) ->
  VectorTab NDim (Expr Double) ->
  VectorTab 7 (Expr Double)
evalFullDiagTensor aMat yVec x =
  let (fullLoss, fullG) = valueAndGrad (fullBatchLoss aMat yVec) x
      meta = tabFromList @(IxFin 3) [fullLoss, norm fullG, norm (liftA2 (-) x trueParams)]
   in forIx @SGDDiag $ \(IxOrd o) ->
        select (o .< 3) (meta ! IxOrd (select (o .< 3) o 0)) (x ! IxOrd (select (o .>= 3) (o - 3) 0))

-- | Single-step packed stochastic momentum SGD kernel for 'runIterateWithCtx'.
sgdStepTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  MatrixTab NData 5 (Expr Double) ->
  MatrixTab 2 NDim (Expr Double) ->
  Tab (IxSum SGDState SGDDiag) (Expr Double)
sgdStepTensor seed stepSize decay t ds st =
  let (aMat, yVec) = unpackDataset ds
      x = forIx @(IxFin NDim) (\k -> st ! IxPair (IxConst 0) k)
      m = forIx @(IxFin NDim) (\k -> st ! IxPair (IxConst 1) k)
      (_, newX, newM, _) = sgdStepValueAndGrad stepSize decay (\p it -> minibatchLoss seed it aMat yVec p) x m t
      nextSt = forIx @SGDState $ \(IxPair (IxOrd r) k) -> select (r .== 0) (newX ! k) (newM ! k)
      diag = evalFullDiagTensor aMat yVec newX
   in concatTab nextSt diag

-- | Batched dual-chain (momentum + vanilla) minibatch SGD step recording only
-- iterates @[xMom, xVan]@ inside the sequential loop, deferring full-batch
-- diagnostics to a single parallel post-hoc BLIS GEMM pass.
type DualSGDState = IxProd (IxFin 2) SGDState

type DualSGDDiag = IxProd (IxFin 2) (IxFin NDim)

dualSgdStepTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  MatrixTab NData 5 (Expr Double) ->
  Tab DualSGDState (Expr Double) ->
  Tab (IxSum DualSGDState DualSGDDiag) (Expr Double)
dualSgdStepTensor seed stepSize decay t ds st =
  let (aMat, yVec) = unpackDataset ds
      stepChain chainIdx dec =
        let x = forIx @(IxFin NDim) (\k -> st ! IxPair chainIdx (IxPair (IxConst 0) k))
            m = forIx @(IxFin NDim) (\k -> st ! IxPair chainIdx (IxPair (IxConst 1) k))
            (_, newX, newM, _) = sgdStepValueAndGrad stepSize dec (\p it -> minibatchLoss seed it aMat yVec p) x m t
         in (newX, newM)
      (momX, momM) = stepChain (IxConst 0) decay
      (vanX, vanM) = stepChain (IxConst 1) 0.0
      nextSt =
        forIx @DualSGDState $ \(IxPair (IxOrd ch) (IxPair (IxOrd r) k)) ->
          select (ch .== 0) (select (r .== 0) (momX ! k) (momM ! k)) (select (r .== 0) (vanX ! k) (vanM ! k))
      diag =
        forIx @DualSGDDiag $ \(IxPair (IxOrd ch) k) ->
          select (ch .== 0) (momX ! k) (vanX ! k)
   in concatTab nextSt diag

-- | Parallel post-hoc full-batch diagnostics across all @T = nSteps + 1@
-- recorded iterates for both chains via BLIS 'matmul' (@[2*T, 64]@ residual
-- matrix and @[2*T, 4]@ exact gradients evaluated in parallel!).
evalAllSGDTracesKernel ::
  MatrixTab NData 5 (Expr Double) ->
  Tab (IxProd (IxDyn "T") DualSGDDiag) (Expr Double) ->
  Tab (IxProd (IxDyn "T") (IxFin 4)) (Expr Double)
evalAllSGDTracesKernel ds xHist =
  let (aMat, yVec) = unpackDataset ds
      nDataF = lit (fromIntegral (natVal (Proxy @NData)))
      -- Flatten [T, 2, 4] -> [(T, 2), 4] for a single BLIS GEMM against A^T [4, 64]
      xFlat :: Tab (IxProd (IxProd (IxDyn "T") (IxFin 2)) (IxFin NDim)) (Expr Double)
      xFlat = forIx (\(IxPair (IxPair t ch) k) -> xHist ! IxPair t (IxPair ch k))
      preds = matmul xFlat (transposeTab aMat) -- [(T, 2), 64]
      errs = forIx (\(IxPair tc i) -> (preds ! IxPair tc i) - (yVec ! i))
      -- Full-batch gradient for momentum chain: (errs * A) / NData
      grads = matmul errs aMat -- [(T, 2), 4]
      errSq :: Tab (IxProd (IxDyn "T") (IxFin 2)) (Expr Double)
      errSq = contract $ \t ch -> sumOver $ \i -> ind errs t ch i .* ind errs t ch i
      momGrads :: Tab (IxProd (IxDyn "T") (IxFin NDim)) (Expr Double)
      momGrads = forIx (\(IxPair t k) -> (grads ! IxPair (IxPair t (IxConst 0)) k) / nDataF)
      momGradSq :: Tab (IxDyn "T") (Expr Double)
      momGradSq = contract $ \t -> sumOver $ \k -> ind momGrads t k .* ind momGrads t k
      momDiff :: Tab (IxProd (IxDyn "T") (IxFin NDim)) (Expr Double)
      momDiff = forIx (\(IxPair t k) -> (xHist ! IxPair t (IxPair (IxConst 0) k)) - (trueParams ! k))
      momPErrSq :: Tab (IxDyn "T") (Expr Double)
      momPErrSq = contract $ \t -> sumOver $ \k -> ind momDiff t k .* ind momDiff t k
   in forIx @(IxProd (IxDyn "T") (IxFin 4)) $ \(IxPair t (IxOrd col)) ->
        let momLoss = 0.5 * (errSq ! IxPair t (IxConst 0)) / nDataF
            vanLoss = 0.5 * (errSq ! IxPair t (IxConst 1)) / nDataF
            momGNorm = sqrt (momGradSq ! t)
            momPErr = sqrt (momPErrSq ! t)
         in select (col .== 0) momLoss (select (col .== 1) vanLoss (select (col .== 2) momGNorm momPErr))

runSGDWith :: CommonOpts -> SGDConfig -> IO SGDResult
runSGDWith opts cfg = do
  _ <- either (ioError . userError) pure (validateSGDConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nDim = fromIntegral (natVal (Proxy @NDim)) :: Int
      nData = fromIntegral (natVal (Proxy @NData)) :: Int
      nBatch = fromIntegral (natVal (Proxy @NBatch)) :: Int
      nSteps = sgdSteps cfg
      trueList = [1.5, -2.0, 0.75, 1.25 :: Double]
      dEnv = bindDim "Steps" nSteps . bindDim "T" (nSteps + 1) $ emptyDimEnv
  dataFlat :&: allXs :&: diagAll <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s sig ->
          let ds = generateDataset s sig
              st0 = forIx @DualSGDState (\_ -> (0.0 :: Expr Double))
              (_, stepXs) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (dualSgdStepTensor s (lit (sgdStepSize cfg)) (lit (sgdDecay cfg)))
                  ds
                  st0
              allX =
                forIx @(IxProd (IxDyn "T") DualSGDDiag) $ \(IxPair (IxOrd t) j) ->
                  let tPrev = select (t .> 0) (t - 1) 0
                   in select (t .== 0) 0.0 (stepXs ! IxPair (IxOrd tPrev) j)
              dAll = evalAllSGDTracesKernel ds allX
           in ds :&: allX :&: dAll
      )
      seed
      (sgdNoiseSigma cfg)
  let isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin dataFlat && VS.all isFin allXs && VS.all isFin diagAll)
    then ioError (userError ("SGD diverged to non-finite values for step-size=" ++ show (sgdStepSize cfg) ++ "; reduce --step-size."))
    else pure ()
  let mkRecord t =
        let dBase = 4 * t
            xBase = 8 * t
         in SGDStepRecord
              { srIter = t,
                srLoss = cleanZero (diagAll VS.! dBase),
                srVanillaLoss = cleanZero (diagAll VS.! (dBase + 1)),
                srGradNorm = cleanZero (diagAll VS.! (dBase + 2)),
                srParamError = cleanZero (diagAll VS.! (dBase + 3)),
                srParams = [cleanZero (allXs VS.! (xBase + k)) | k <- [0 .. nDim - 1]]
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
        sgdTrueParams = trueList,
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
