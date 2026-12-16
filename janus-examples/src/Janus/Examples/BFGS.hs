{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Nocedal & Wright BFGS quasi-Newton optimizer in purely functional
-- @Janus.Tensor@ (ported from Dex @bfgs.dx@).
--
-- Evaluates values and gradients via reverse-mode AD ('valueAndGrad'),
-- searches all Armijo backtracking step sizes concurrently via parallel
-- 'minIx' over @IxDyn "LS"@, updates the inverse Hessian via pure contractions
-- ('matvec', 'dot', 'outer', 'transposeTab'), and iterates uniformly across
-- C, IO, and CUDA backends via 'runIterate' / 'runIterateWithCtx'.
module Janus.Examples.BFGS
  ( RosenDim,
    LogRegN,
    LogRegD,
    LogRegC,
    LogRegDim,
    BFGSState,
    BFGSConfig (..),
    defaultBFGSConfig,
    validateBFGSConfig,
    BFGSStepRecord (..),
    BFGSRunResult (..),
    BFGSResult (..),
    rosenbrock,
    generateLogRegX,
    generateLogRegLabels,
    multiclassLogRegLoss,
    evalLogRegAccuracyTensor,
    evalValueAndGradPacked,
    eyeTensor,
    bfgsSearchDirTensor,
    bfgsUpdateHTensor,
    bfgsStepTensor,
    bfgsMinimize,
    runBFGSWith,
    runBFGS,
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
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type RosenDim = 2

type LogRegN = 64

type LogRegD = 4

type LogRegC = 3

type LogRegDim = 12

type LogRegX = IxProd (IxFin LogRegN) (IxFin LogRegD)

type LogRegW = IxProd (IxFin LogRegD) (IxFin LogRegC)

type LogRegLabels = IxFin LogRegN

type LogRegCtx = IxSum LogRegX LogRegLabels

-- | Packed BFGS iterate state: @[x (d), g (d), H (d*d), fCur, gNorm, active]@.
type BFGSState i = IxSum (IxSum i i) (IxSum (IxProd i i) (IxFin 3))

data BFGSConfig = BFGSConfig
  { bfgsGtol :: !Double,
    bfgsMaxIters :: !Int,
    bfgsMaxLineSearch :: !Int,
    bfgsL2Reg :: !Double
  }
  deriving (Eq, Show)

defaultBFGSConfig :: BFGSConfig
defaultBFGSConfig = BFGSConfig {bfgsGtol = 0.001, bfgsMaxIters = 100, bfgsMaxLineSearch = 15, bfgsL2Reg = 1.0e-2}

validateBFGSConfig :: BFGSConfig -> Either String BFGSConfig
validateBFGSConfig cfg
  | not (isFin (bfgsGtol cfg)) || bfgsGtol cfg <= 0.0 || bfgsGtol cfg > 1.0 =
      Left ("Invalid gtol " ++ show (bfgsGtol cfg) ++ ": expected a finite number in (0.0, 1.0].")
  | bfgsMaxIters cfg < 1 || bfgsMaxIters cfg > 100 =
      Left ("Invalid max-iters " ++ show (bfgsMaxIters cfg) ++ ": expected an integer in [1, 100].")
  | bfgsMaxLineSearch cfg < 1 || bfgsMaxLineSearch cfg > 100 =
      Left ("Invalid max-ls " ++ show (bfgsMaxLineSearch cfg) ++ ": expected an integer in [1, 100].")
  | not (isFin (bfgsL2Reg cfg)) || bfgsL2Reg cfg < 0.0 || bfgsL2Reg cfg > 10.0 =
      Left ("Invalid l2-reg " ++ show (bfgsL2Reg cfg) ++ ": expected a finite number in [0.0, 10.0].")
  | otherwise = Right cfg
  where
    isFin x = not (isNaN x || isInfinite x)

data BFGSStepRecord = BFGSStepRecord
  { brIter :: !Int,
    brLoss :: !Double,
    brGradNorm :: !Double,
    brAlpha :: !Double
  }
  deriving (Eq, Show)

data BFGSRunResult = BFGSRunResult
  { bfrProblem :: !String,
    bfrDim :: !Int,
    bfrIters :: !Int,
    bfrConverged :: !Bool,
    bfrInitialLoss :: !Double,
    bfrFinalLoss :: !Double,
    bfrGradNorm :: !Double,
    bfrFinalPoint :: ![Double],
    bfrTrace :: ![BFGSStepRecord]
  }
  deriving (Eq, Show)

data BFGSResult = BFGSResult
  { bfgsSeed :: !Word64,
    bfgsConfig :: !BFGSConfig,
    bfgsRosenbrock :: !BFGSRunResult,
    bfgsLogReg :: !BFGSRunResult,
    bfgsLogRegAccuracy :: !Double
  }
  deriving (Eq, Show)

-- | 2D Rosenbrock objective @(1 - x0)^2 + 100 * (x1 - x0^2)^2@.
rosenbrock :: VectorTab RosenDim (Expr Double) -> Expr Double
rosenbrock x =
  let (x0, x1) = (x ! IxConst 0, x ! IxConst 1)
      (t1, t2) = (1.0 - x0, x1 - x0 * x0)
   in t1 * t1 + 100.0 * t2 * t2

generateLogRegX :: Expr Word64 -> MatrixTab LogRegN LogRegD (Expr Double)
generateLogRegX seed =
  let xKey = randSplitKey seed (lit 1)
   in forIx @LogRegX (\(IxPair (IxOrd r) (IxOrd c)) -> randNormal01 xKey (castT (r * 4 + c)))

generateLogRegLabels :: Expr Word64 -> MatrixTab LogRegN LogRegD (Expr Double) -> VectorTab LogRegN (Expr Int64)
generateLogRegLabels seed xMat =
  let wKey = randSplitKey seed (lit 2)
      epsKey = randSplitKey seed (lit 3)
      wTrue = forIx @LogRegW (\(IxPair (IxOrd r) (IxOrd c)) -> 1.2 * randNormal01 wKey (castT (r * 3 + c)))
      logits = matmul xMat wTrue
   in forIx @LogRegLabels $ \i@(IxOrd iOrd) ->
        let z c = (logits ! IxPair i (IxConst c)) + 0.15 * randNormal01 epsKey (castT (iOrd * 3 + lit (fromIntegral c)))
            (z0, z1, z2) = (z 0, z 1, z 2)
         in select (z0 .>= z1 .&& z0 .>= z2) (0 :: Expr Int64) (select (z1 .>= z2) 1 2)

multiclassLogRegLoss ::
  Expr Double ->
  MatrixTab LogRegN LogRegD (Expr Double) ->
  VectorTab LogRegN (Expr Int64) ->
  VectorTab LogRegDim (Expr Double) ->
  Expr Double
multiclassLogRegLoss l2Reg xMat labels wVec =
  let logits = matmul xMat (reshapeTab @LogRegW wVec)
      nSamples = lit (fromIntegral (natVal (Proxy @LogRegN)))
      lseVec = contractWith @LogSR $ \i -> sumOver $ \c -> ind logits i c
      oneHot = forIx @(IxProd (IxFin LogRegN) (IxFin LogRegC)) (\(IxPair i c) -> select (ixOrd c .== (labels ! i)) 1.0 0.0)
      sumLse = sumIx @(IxFin LogRegN) (lseVec !)
      sumTarget = contractScalar $ sumOver $ \i c -> ind oneHot i c .* ind logits i c
      ceSum = sumLse - sumTarget
   in ceSum / nSamples + 0.5 * l2Reg * quadrance wVec

evalLogRegAccuracyTensor ::
  MatrixTab LogRegN LogRegD (Expr Double) ->
  VectorTab LogRegN (Expr Int64) ->
  VectorTab LogRegDim (Expr Double) ->
  VectorTab 1 (Expr Double)
evalLogRegAccuracyTensor xMat labels wVec =
  let logits = matmul xMat (reshapeTab @LogRegW wVec)
      nSamples = lit (fromIntegral (natVal (Proxy @LogRegN)))
      correct = sumIx @(IxFin LogRegN) $ \i ->
        let (z0, z1, z2) = (logits ! IxPair i (IxConst 0), logits ! IxPair i (IxConst 1), logits ! IxPair i (IxConst 2))
            predCls = select (z0 .>= z1 .&& z0 .>= z2) (0 :: Expr Int64) (select (z1 .>= z2) 1 2)
         in select (predCls .== (labels ! i)) 1.0 0.0
   in forIx @(IxFin 1) (const (correct / nSamples))

-- | Pack @[f(x), grad f(x)]@ via 'concatTab' and 'valueAndGrad'.
evalValueAndGradPacked ::
  (IxSet i) =>
  (Tab i (Expr Double) -> Expr Double) ->
  Tab i (Expr Double) ->
  Tab (IxSum IxUnit i) (Expr Double)
evalValueAndGradPacked objFn x =
  let (fVal, g) = valueAndGrad objFn x
   in concatTab (forIx @IxUnit (const fVal)) g

eyeTensor :: (IxSet i) => Tab (IxProd i i) (Expr Double)
eyeTensor = eyeTab

-- | Quasi-Newton search direction @p = -H g@.
bfgsSearchDirTensor :: (IxSet i) => Tab (IxProd i i) (Expr Double) -> Tab i (Expr Double) -> Tab i (Expr Double)
bfgsSearchDirTensor hMat g = fmap negate (matvec hMat g)

-- | Symmetrized, curvature-guarded BFGS inverse Hessian update using pure
-- contractions ('dot', 'matvec', 'outer', 'transposeTab').
bfgsUpdateHTensor ::
  forall i.
  (IxSet i) =>
  Tab (IxProd i i) (Expr Double) ->
  Tab i (Expr Double) ->
  Tab i (Expr Double) ->
  Tab (IxProd i i) (Expr Double)
bfgsUpdateHTensor hMat s y =
  let ys = dot y s
      valid = ys .> 1.0e-14 .&& ys .> 1.0e-14 * norm s * norm y
      rho = 1.0 / select valid ys 1.0
      hy = matvec hMat y
      sHy = outer s hy
      ss = outer s s
      sHyT = transposeTab sHy
      cSS = rho * (rho * dot y hy + 1.0)
      hRaw = forIx (\p -> (hMat ! p) + cSS * (ss ! p) - rho * ((sHy ! p) + (sHyT ! p)))
      hRawT = transposeTab hRaw
      hSym = forIx (\p -> 0.5 * ((hRaw ! p) + (hRawT ! p)))
   in forIx (\p -> select valid (hSym ! p) (hMat ! p))

-- | Shared BFGS core parameterized by a line-search evaluator
-- @evalLineSearch x pEff alpha@ so linear models can precompute @X w@ and @X p@
-- once instead of running @maxLS + 1@ matmuls in parallel.
bfgsStepWith ::
  forall i.
  (IxSet i) =>
  (Tab i (Expr Double) -> Expr Double) ->
  (Tab i (Expr Double) -> Tab i (Expr Double) -> Expr Double -> Expr Double) ->
  Expr Double ->
  Expr Int64 ->
  Tab (BFGSState i) (Expr Double) ->
  Tab (IxSum (BFGSState i) (IxFin 4)) (Expr Double)
bfgsStepWith objFn evalCand gtol it st =
  let x = forIx @i (\k -> st ! IxInL (IxInL k))
      g = forIx @i (\k -> st ! IxInL (IxInR k))
      hMat = forIx @(IxProd i i) (\p -> st ! IxInR (IxInL p))
      fCur = st ! IxInR (IxInR (IxConst 0))
      gNorm = st ! IxInR (IxInR (IxConst 1))
      active = st ! IxInR (IxInR (IxConst 2))
      isFinE v = (v - v) .== 0.0
      shouldRun = (active .> 0.5) .&& (gNorm .> gtol)

      pRaw = letTab (bfgsSearchDirTensor hMat g)
      slopeRaw = dot g pRaw
      badDir = bnot (isFinE slopeRaw) .|| (slopeRaw .>= 0.0)
      hEff = forIx @(IxProd i i) (\p -> select badDir (eyeTensor @i ! p) (hMat ! p))
      pEff = letTab (forIx @i (\k -> select badDir (negate (g ! k)) (pRaw ! k)))
      slopeEff = select badDir (negate (gNorm * gNorm)) slopeRaw

      -- Evaluate all maxLS + 1 Armijo candidates in parallel and take smallest accepting k
      lsSize = shapeSize @(IxDyn "LS")
      armijoFlags =
        letTab $
          forIx @(IxDyn "LS") $ \(IxOrd k) ->
            let alpha = 0.5 ** castT k
                fTry = evalCand x pEff alpha
                ok = isFinE fTry .&& (fTry .<= fCur + 1.0e-4 * alpha * slopeEff)
             in select ok k lsSize
      bestK = minIx @(IxDyn "LS") (armijoFlags !)
      accepted = shouldRun .&& (bestK .< lsSize)
      alphaAcc = 0.5 ** castT (select accepted bestK 0)
      xTry = letTab (forIx @i (\j -> (x ! j) + select accepted alphaAcc 0.0 * (pEff ! j)))

      (fTryVal, gTryTab) = valueAndGrad objFn xTry
      gTry = letTab gTryTab
      sVec = forIx @i (\j -> (xTry ! j) - (x ! j))
      yVec = forIx @i (\j -> (gTry ! j) - (g ! j))
      ysVal = dot yVec sVec
      yyVal = dot yVec yVec
      doScale0 = (it .== 0) .&& (ysVal .> 1.0e-14) .&& (yyVal .> 1.0e-14)
      scale0 = ysVal / select doScale0 yyVal 1.0
      hBase = forIx @(IxProd i i) (\p -> select doScale0 ((eyeTensor @i ! p) * scale0) (hEff ! p))
      hUpd = bfgsUpdateHTensor hBase sVec yVec

      xNext = forIx @i (\j -> select accepted (xTry ! j) (x ! j))
      gNext = forIx @i (\j -> select accepted (gTry ! j) (g ! j))
      hNext = forIx @(IxProd i i) (\p -> select accepted (hUpd ! p) (hMat ! p))
      fNext = select accepted fTryVal fCur
      gNormNext = select accepted (norm gTry) gNorm
      activeNext = select accepted 1.0 0.0
      didStep = select accepted 1.0 0.0
      nextSt =
        concatTab
          (concatTab xNext gNext)
          (concatTab hNext (tabFromList @(IxFin 3) [fNext, gNormNext, activeNext]))
      diag = tabFromList @(IxFin 4) [fNext, gNormNext, select accepted alphaAcc 0.0, didStep]
   in concatTab nextSt diag

-- | Purely functional Nocedal & Wright BFGS iteration with parallel Armijo
-- backtracking line search over @IxDyn "LS"@ (@maxLS + 1@ trial steps
-- evaluated concurrently via 'forIx' + 'minIx').
bfgsStepTensor ::
  forall i.
  (IxSet i) =>
  (Tab i (Expr Double) -> Expr Double) ->
  Expr Double ->
  Expr Int64 ->
  Tab (BFGSState i) (Expr Double) ->
  Tab (IxSum (BFGSState i) (IxFin 4)) (Expr Double)
bfgsStepTensor objFn =
  bfgsStepWith objFn (\x pEff alpha -> objFn (forIx @i (\j -> (x ! j) + alpha * (pEff ! j))))

-- | Specialized BFGS step for 'multiclassLogRegLoss' exploiting linearity
-- @X (w + alpha p) = logits0 + alpha * dLogits@ across all @maxLS + 1@
-- parallel Armijo trials (2 matmuls instead of 16 per step, zero serial loop).
bfgsStepLogReg ::
  Expr Double ->
  MatrixTab LogRegN LogRegD (Expr Double) ->
  VectorTab LogRegN (Expr Int64) ->
  Expr Double ->
  Expr Int64 ->
  Tab (BFGSState (IxFin LogRegDim)) (Expr Double) ->
  Tab (IxSum (BFGSState (IxFin LogRegDim)) (IxFin 4)) (Expr Double)
bfgsStepLogReg l2Reg xMat labels gtol it st =
  let x0 = forIx @(IxFin LogRegDim) (\k -> st ! IxInL (IxInL k))
      g0 = forIx @(IxFin LogRegDim) (\k -> st ! IxInL (IxInR k))
      hMat0 = forIx @(IxProd (IxFin LogRegDim) (IxFin LogRegDim)) (\p -> st ! IxInR (IxInL p))
      pRaw = letTab (bfgsSearchDirTensor hMat0 g0)
      slopeRaw = dot g0 pRaw
      badDir = bnot ((slopeRaw - slopeRaw) .== 0.0) .|| (slopeRaw .>= 0.0)
      pEff = letTab (forIx @(IxFin LogRegDim) (\k -> select badDir (negate (g0 ! k)) (pRaw ! k)))
      logits0 = letTab (matmul xMat (reshapeTab @LogRegW x0))
      dLogits = letTab (matmul xMat (reshapeTab @LogRegW pEff))
      nSamples = lit (fromIntegral (natVal (Proxy @LogRegN)))
      evalLinear x _ alpha =
        let ceSum =
              sumIx @(IxFin LogRegN) $ \i ->
                let z0 = (logits0 ! IxPair i (IxConst 0)) + alpha * (dLogits ! IxPair i (IxConst 0))
                    z1 = (logits0 ! IxPair i (IxConst 1)) + alpha * (dLogits ! IxPair i (IxConst 1))
                    z2 = (logits0 ! IxPair i (IxConst 2)) + alpha * (dLogits ! IxPair i (IxConst 2))
                    m = maxT z0 (maxT z1 z2)
                    lse = m + log (exp (z0 - m) + exp (z1 - m) + exp (z2 - m))
                    lbl = labels ! i
                    zTgt = select (lbl .== 0) z0 (select (lbl .== 1) z1 z2)
                 in lse - zTgt
            wSq =
              sumIx @(IxFin LogRegDim) $ \j ->
                let wj = (x ! j) + alpha * (pEff ! j)
                 in wj * wj
         in ceSum / nSamples + 0.5 * l2Reg * wSq
   in bfgsStepWith (multiclassLogRegLoss l2Reg xMat labels) evalLinear gtol it st

buildInitBFGSStateTab ::
  forall i.
  (IxSet i) =>
  (Tab i (Expr Double) -> Expr Double) ->
  Tab i (Expr Double) ->
  (Expr Double, Tab (BFGSState i) (Expr Double))
buildInitBFGSStateTab objFn x0 =
  let (f0, g0) = valueAndGrad objFn x0
      st0 =
        concatTab
          (concatTab x0 g0)
          (concatTab (eyeTensor @i) (tabFromList @(IxFin 3) [f0, norm g0, 1.0]))
   in (f0, st0)

finalizeBFGSResult ::
  String ->
  Int ->
  Int ->
  Double ->
  Double ->
  VS.Vector Double ->
  VS.Vector Double ->
  IO BFGSRunResult
finalizeBFGSResult probName dimVal maxIters gtol initF finalSt diags = do
  let isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin finalSt && VS.all isFin diags)
    then ioError (userError ("BFGS produced non-finite values on " ++ probName))
    else pure ()
  let finalXVec = VS.slice 0 dimVal finalSt
      metaOff = 2 * dimVal + dimVal * dimVal
      finalF = cleanZero (finalSt VS.! metaOff)
      finalGN = cleanZero (finalSt VS.! (metaOff + 1))
      acceptedRows =
        [ BFGSStepRecord
            (k + 1)
            (cleanZero (diags VS.! (4 * k)))
            (cleanZero (diags VS.! (4 * k + 1)))
            (cleanZero (diags VS.! (4 * k + 2)))
          | k <- [0 .. maxIters - 1],
            diags VS.! (4 * k + 3) > 0.5
        ]
      itersDone = length acceptedRows
      traceRows =
        if itersDone <= 0
          then [BFGSStepRecord 0 (cleanZero initF) finalGN 0.0]
          else acceptedRows
  pure
    BFGSRunResult
      { bfrProblem = probName,
        bfrDim = dimVal,
        bfrIters = itersDone,
        bfrConverged = finalGN <= gtol,
        bfrInitialLoss = cleanZero initF,
        bfrFinalLoss = finalF,
        bfrGradNorm = finalGN,
        bfrFinalPoint = [cleanZero (finalXVec VS.! k) | k <- [0 .. dimVal - 1]],
        bfrTrace = traceRows
      }

bfgsMinimize ::
  forall i.
  (IxSet i) =>
  CommonOpts ->
  CBuildConfig ->
  BFGSConfig ->
  (Tab i (Expr Double) -> Expr Double) ->
  VS.Vector Double ->
  String ->
  IO BFGSRunResult
bfgsMinimize opts bCfg cfg objFn x0Vec probName = do
  _ <- either (ioError . userError) pure (validateBFGSConfig cfg)
  let dimVal = fromMaybe 0 (sixStaticSize (six @i))
      maxIters = bfgsMaxIters cfg
      gtol = bfgsGtol cfg
      dEnv = bindDim "Steps" maxIters . bindDim "LS" (bfgsMaxLineSearch cfg + 1) $ emptyDimEnv
  if VS.length x0Vec /= dimVal
    then ioError (userError ("bfgsMinimize: expected initial vector of length " ++ show dimVal))
    else pure ()
  f0Vec :&: finalSt :&: diags <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \x0 ->
          let (f0, st0) = buildInitBFGSStateTab objFn x0
              (finSt, ds) = iterateSteps @(IxDyn "Steps") (bfgsStepTensor objFn (lit gtol)) st0
           in forIx @IxUnit (const f0) :&: finSt :&: ds
      )
      x0Vec
  finalizeBFGSResult probName dimVal maxIters gtol (f0Vec VS.! 0) finalSt diags

runBFGSWith :: CommonOpts -> BFGSConfig -> IO BFGSResult
runBFGSWith opts cfg = do
  _ <- either (ioError . userError) pure (validateBFGSConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      rosenDim = fromIntegral (natVal (Proxy @RosenDim)) :: Int
      logRegDim = fromIntegral (natVal (Proxy @LogRegDim)) :: Int
      maxIters = bfgsMaxIters cfg
      gtol = bfgsGtol cfg
      l2Reg = bfgsL2Reg cfg
      dEnv = bindDim "Steps" maxIters . bindDim "LS" (bfgsMaxLineSearch cfg + 1) $ emptyDimEnv
      stepLogReg it ctx st =
        let xM = forIx @LogRegX (\ix -> ctx ! IxInL ix)
            lbls = forIx @LogRegLabels (\ix -> castT (ctx ! IxInR ix) :: Expr Int64)
         in bfgsStepLogReg (lit l2Reg) xM lbls (lit gtol) it st
  f0RVec :&: finR :&: diagsR :&: f0LVec :&: finL :&: diagsL :&: accVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \x0R x0L s ->
          let (f0R, st0R) = buildInitBFGSStateTab rosenbrock x0R
              (finStR, dsR) = iterateSteps @(IxDyn "Steps") (bfgsStepTensor rosenbrock (lit gtol)) st0R
              xMat = generateLogRegX s
              lbls = generateLogRegLabels s xMat
              ctxLogReg :: Tab LogRegCtx (Expr Double)
              ctxLogReg = concatTab xMat (forIx @LogRegLabels (\i -> castT (lbls ! i) :: Expr Double))
              (f0L, st0L) = buildInitBFGSStateTab (multiclassLogRegLoss (lit l2Reg) xMat lbls) x0L
              (finStL, dsL) = iterateStepsWithCtx @(IxDyn "Steps") stepLogReg ctxLogReg st0L
              wFinal = forIx @(IxFin LogRegDim) (\k -> finStL ! IxInL (IxInL k))
              acc = evalLogRegAccuracyTensor xMat lbls wFinal
           in forIx @IxUnit (const f0R)
                :&: finStR
                :&: dsR
                :&: forIx @IxUnit (const f0L)
                :&: finStL
                :&: dsL
                :&: acc
      )
      (VS.fromList [10.0, 10.0])
      (VS.replicate logRegDim 0.0)
      seed
  rosenRes <- finalizeBFGSResult "rosenbrock" rosenDim maxIters gtol (f0RVec VS.! 0) finR diagsR
  logRegRes <- finalizeBFGSResult "multiclass_logreg" logRegDim maxIters gtol (f0LVec VS.! 0) finL diagsL
  let accVal = cleanZero (accVec VS.! 0)
  if isNaN accVal || isInfinite accVal
    then ioError (userError "BFGS multiclass_logreg accuracy became non-finite.")
    else pure (BFGSResult seed cfg rosenRes logRegRes accVal)

runBFGS :: CommonOpts -> BFGSConfig -> IO BFGSResult
runBFGS opts cfg = do
  _ <- either (ioError . userError) pure (validateBFGSConfig cfg)
  res <- runBFGSWith opts cfg
  outDir <- ensureOutputDir opts
  let (rb, lrRes) = (bfgsRosenbrock res, bfgsLogReg res)
      toRows tr = [[fromIntegral (brIter r), brLoss r, brGradNorm r, brAlpha r] | r <- tr]
      plotCfg =
        defaultPlotConfig
          { plotTitle = "BFGS Quasi-Newton Convergence (Rosenbrock & Multiclass LogReg)",
            plotXLabel = "Iteration",
            plotYLabel = "Objective Value",
            plotWidth = 720,
            plotHeight = 420
          }
  writeCSV (outDir </> "bfgs_convergence.csv") ["iter", "loss", "grad_norm", "step_alpha"] (toRows (bfrTrace rb))
  writeCSV (outDir </> "logreg_convergence.csv") ["iter", "loss", "grad_norm", "step_alpha"] (toRows (bfrTrace lrRes))
  writeLineSVGWith
    (outDir </> "bfgs_convergence.svg")
    plotCfg
    [ ("Rosenbrock f(x)", "#1f77b4", [(fromIntegral (brIter r), brLoss r) | r <- bfrTrace rb]),
      ("Multiclass LogReg L(W)", "#ff7f0e", [(fromIntegral (brIter r), brLoss r) | r <- bfrTrace lrRes])
    ]
  putStrLn ("seed = " ++ show (bfgsSeed res))
  putStrLn ("gtol = " ++ fmtVal (bfgsGtol cfg))
  putStrLn ("max_iters = " ++ show (bfgsMaxIters cfg))
  putStrLn ("max_ls = " ++ show (bfgsMaxLineSearch cfg))
  putStrLn ("l2_reg = " ++ fmtVal (bfgsL2Reg cfg))
  putStrLn ("x* = [" ++ intercalate ", " (map (\v -> showFFloat (Just 6) (cleanZero v) "") (bfrFinalPoint rb)) ++ "]")
  putStrLn ("final_f = " ++ fmtVal (bfrFinalLoss rb))
  putStrLn ("grad_norm = " ++ fmtVal (bfrGradNorm rb))
  putStrLn ("iterations = " ++ show (bfrIters rb))
  putStrLn ("rosenbrock_initial_f = " ++ fmtVal (bfrInitialLoss rb))
  putStrLn ("rosenbrock_converged = " ++ show (bfrConverged rb))
  putStrLn ("logreg_initial_loss = " ++ fmtVal (bfrInitialLoss lrRes))
  putStrLn ("logreg_loss = " ++ fmtVal (bfrFinalLoss lrRes))
  putStrLn ("logreg_grad = " ++ fmtVal (bfrGradNorm lrRes))
  putStrLn ("logreg_accuracy = " ++ fmtVal (bfgsLogRegAccuracy res))
  putStrLn ("logreg_iters = " ++ show (bfrIters lrRes))
  pure res
  where
    fmtVal v
      | cleanZero v == 0.0 = "0.0"
      | abs v < 1.0e-4 || abs v >= 1.0e6 = showEFloat (Just 6) v ""
      | otherwise = showFFloat (Just 6) v ""

cleanZero :: Double -> Double
cleanZero v = if abs v < 1.0e-30 then 0.0 else v

run :: CommonOpts -> IO ()
run opts = runBFGS opts defaultBFGSConfig >> pure ()
