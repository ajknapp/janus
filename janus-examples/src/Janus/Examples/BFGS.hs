{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Nocedal & Wright BFGS quasi-Newton optimizer in @Janus.Tensor@ (ported
-- from Dex @bfgs.dx@).
--
-- Evaluates values and gradients via reverse-mode AD ('valueAndGrad') and
-- updates the inverse Hessian via pure tensor contractions ('matvecT', 'dotT',
-- 'outerT', 'transposeTab'). Uses 'compileTensor' inside 'CmdParWorker' to
-- avoid manual IR building/lowering boilerplate.
module Janus.Examples.BFGS
  ( RosenDim,
    LogRegN,
    LogRegD,
    LogRegC,
    LogRegDim,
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
    bfgsMinimizeJanus,
    bfgsMinimize,
    runBFGSWith,
    runBFGS,
    run,
  )
where

import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word64)
import Foreign.Ptr (Ptr)
import GHC.TypeNats (natVal)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, PortableC, withJanusC)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Command.Cond (ifThenElseM_)
import Janus.Command.Memory (CmdDynamicAligned (..), CmdMem (..), CmdStorable (..), ExpSized (..))
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (whileM)
import Janus.Constraints (withJanusType)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ExampleBackend (..),
    ensureOutputDir,
    mkCBuildConfig,
    mkCUDACompileConfig,
    mkCompileConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpFloatingCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Ord (ExpOrd (..))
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
      logits = matmulT xMat wTrue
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
  let logits = matmulT xMat (reshapeTab @LogRegW wVec)
      nSamples = lit (fromIntegral (natVal (Proxy @LogRegN)))
      ceSum = sumIx @(IxFin LogRegN) $ \i ->
        let lse = logSumExpIx @(IxFin LogRegC) (\c -> logits ! IxPair i c)
            y = labels ! i
         in lse - sumIx @(IxFin LogRegC) (\c -> select (ixOrd c .== y) (logits ! IxPair i c) 0.0)
   in ceSum / nSamples + 0.5 * l2Reg * quadranceT wVec

evalLogRegAccuracyTensor ::
  MatrixTab LogRegN LogRegD (Expr Double) ->
  VectorTab LogRegN (Expr Int64) ->
  VectorTab LogRegDim (Expr Double) ->
  VectorTab 1 (Expr Double)
evalLogRegAccuracyTensor xMat labels wVec =
  let logits = matmulT xMat (reshapeTab @LogRegW wVec)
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
bfgsSearchDirTensor hMat g = fmap negate (matvecT hMat g)

-- | Symmetrized, curvature-guarded BFGS inverse Hessian update using pure
-- contractions ('dotT', 'matvecT', 'outerT', 'transposeTab').
bfgsUpdateHTensor ::
  forall i.
  (IxSet i) =>
  Tab (IxProd i i) (Expr Double) ->
  Tab i (Expr Double) ->
  Tab i (Expr Double) ->
  Tab (IxProd i i) (Expr Double)
bfgsUpdateHTensor hMat s y =
  let ys = dotT y s
      valid = ys .> 1.0e-14 .&& ys .> 1.0e-14 * normT s * normT y
      rho = 1.0 / select valid ys 1.0
      hy = matvecT hMat y
      sHy = outerT s hy
      ss = outerT s s
      sHyT = transposeTab sHy
      cSS = rho * (rho * dotT y hy + 1.0)
      hRaw = forIx (\p -> (hMat ! p) + cSS * (ss ! p) - rho * ((sHy ! p) + (sHyT ! p)))
      hRawT = transposeTab hRaw
      hSym = forIx (\p -> 0.5 * ((hRaw ! p) + (hRawT ! p)))
   in forIx (\p -> select valid (hSym ! p) (hMat ! p))

-- | Nocedal & Wright BFGS with Armijo backtracking line search compiled via
-- 'compileTensor' inside 'CmdParWorker'.
bfgsMinimizeJanus ::
  forall i m e.
  (IxSet i, CmdParWorker m e) =>
  (Tab i (Expr Double) -> Expr Double) ->
  e Int64 ->
  e Int64 ->
  e Double ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  m ()
bfgsMinimizeJanus = bfgsMinimizeJanusWith @i defaultCompileConfig

bfgsMinimizeJanusWith ::
  forall i m e.
  (IxSet i, CmdParWorker m e) =>
  CompileConfig ->
  (Tab i (Expr Double) -> Expr Double) ->
  e Int64 ->
  e Int64 ->
  e Double ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  m ()
bfgsMinimizeJanusWith cCfg objFn nMaxIters nMaxLS gtol x0Ptr outTrace outSummary outFinalX =
  withJanusType @Double @e $
    withJanusType @Int64 @e $ do
      let dimStatic = fromMaybe 0 (sixStaticSize (six @i))
          dimE = fromIntegral (fromIntegral dimStatic :: Int64) :: e Int64
          dBytes = sizeOf (Proxy @Double)
          withBuf nElems k = do
            raw <- alignedMalloc (nElems * dBytes) 64
            res <- k (fromVoidPtr raw :: e (Ptr Double))
            free raw
            pure res
          !evalVG = compileTensor cCfg emptyDimEnv (evalValueAndGradPacked objFn)
          !evalDir = compileTensor cCfg emptyDimEnv (bfgsSearchDirTensor @i)
          !evalUpdH = compileTensor cCfg emptyDimEnv (bfgsUpdateHTensor @i)
          !evalNorm = compileTensor cCfg emptyDimEnv (normT @i @Double)
          !evalDot = compileTensor cCfg emptyDimEnv (dotT @i @Double)
          setEye hP scaleVal =
            rangeM 0 dimE $ \r ->
              rangeM 0 dimE $ \c ->
                pokeElemOff hP (ifThenElse (r `eq` c) scaleVal 0.0) (r * dimE + c)
          copyBuf n src dst = rangeM 0 n $ \k -> peekElemOff src k >>= \v -> pokeElemOff dst v k
      withBuf dimE $ \xPtr ->
        withBuf dimE $ \xTryPtr ->
          withBuf dimE $ \gPtr ->
            withBuf dimE $ \pPtr ->
              withBuf dimE $ \sPtr ->
                withBuf dimE $ \yPtr ->
                  withBuf (dimE * dimE) $ \hPtr ->
                    withBuf (dimE * dimE) $ \hNewPtr ->
                      withBuf (dimE + 1) $ \vgPtr -> do
                        let mkV = mkTensorView (six @i)
                            mkM = mkTensorView (six @(IxProd i i))
                            (xV, xTryV, gV, pV, sV, yV) = (mkV xPtr, mkV xTryPtr, mkV gPtr, mkV pPtr, mkV sPtr, mkV yPtr)
                            (hV, hNewV) = (mkM hPtr, mkM hNewPtr)
                            vgV = mkTensorView (six @(IxSum IxUnit i)) vgPtr
                        copyBuf dimE x0Ptr xPtr
                        setEye hPtr 1.0
                        evalVG xV vgV
                        f0 <- peekElemOff vgPtr 0
                        rangeM 0 dimE $ \k -> peekElemOff vgPtr (1 + k) >>= \gk -> pokeElemOff gPtr gk k
                        gNorm0 <- evalNorm gV
                        fCurRef <- newRef f0
                        gNormRef <- newRef gNorm0
                        iterRef <- newRef (0 :: e Int64)
                        whileM true $ \cont -> do
                          it <- readRef iterRef
                          gn <- readRef gNormRef
                          ifThenElseM_
                            ((it `ge` nMaxIters) `lor` (gn `le` gtol))
                            (writeRef cont false)
                            $ do
                              evalDir hV gV pV
                              slope0 <- evalDot gV pV
                              slopeRef <- newRef slope0
                              let slopeFin = (slope0 - slope0) `eq` (0.0 :: e Double)
                              ifThenElseM_
                                (lnot slopeFin `lor` (slope0 `ge` 0.0))
                                ( do
                                    setEye hPtr 1.0
                                    rangeM 0 dimE $ \k -> peekElemOff gPtr k >>= \gk -> pokeElemOff pPtr (negate gk) k
                                    writeRef slopeRef (negate (gn * gn))
                                )
                                (pure ())
                              alphaRef <- newRef (1.0 :: e Double)
                              lsRef <- newRef (0 :: e Int64)
                              acceptedRef <- newRef false
                              fCurVal <- readRef fCurRef
                              slopeVal <- readRef slopeRef
                              whileM true $ \lsCont -> do
                                ls <- readRef lsRef
                                ifThenElseM_
                                  (ls `gt` nMaxLS)
                                  (writeRef lsCont false)
                                  $ do
                                    alpha <- readRef alphaRef
                                    rangeM 0 dimE $ \k -> do
                                      xk <- peekElemOff xPtr k
                                      pk <- peekElemOff pPtr k
                                      pokeElemOff xTryPtr (xk + alpha * pk) k
                                    evalVG xTryV vgV
                                    fTry <- peekElemOff vgPtr 0
                                    let armijoOk = ((fTry - fTry) `eq` (0.0 :: e Double)) `land` (fTry `le` (fCurVal + 1.0e-4 * alpha * slopeVal))
                                    ifThenElseM_
                                      armijoOk
                                      (writeRef acceptedRef true >> writeRef lsCont false)
                                      (writeRef alphaRef (0.5 * alpha) >> writeRef lsRef (ls + 1))
                              acc <- readRef acceptedRef
                              ifThenElseM_
                                (lnot acc)
                                (writeRef cont false)
                                $ do
                                  alphaAcc <- readRef alphaRef
                                  fNew <- peekElemOff vgPtr 0
                                  rangeM 0 dimE $ \k -> do
                                    xk <- peekElemOff xPtr k
                                    xnk <- peekElemOff xTryPtr k
                                    gk <- peekElemOff gPtr k
                                    gnk <- peekElemOff vgPtr (1 + k)
                                    pokeElemOff sPtr (xnk - xk) k
                                    pokeElemOff yPtr (gnk - gk) k
                                    pokeElemOff xPtr xnk k
                                    pokeElemOff gPtr gnk k
                                  gNormNew <- evalNorm gV
                                  ysVal <- evalDot yV sV
                                  yyVal <- evalDot yV yV
                                  ifThenElseM_
                                    ((it `eq` 0) `land` (ysVal `gt` 1.0e-14) `land` (yyVal `gt` 1.0e-14))
                                    (setEye hPtr (ysVal / yyVal))
                                    (pure ())
                                  evalUpdH hV sV yV hNewV
                                  copyBuf (dimE * dimE) hNewPtr hPtr
                                  writeRef fCurRef fNew
                                  writeRef gNormRef gNormNew
                                  let rowBase = 3 * it
                                  pokeElemOff outTrace fNew rowBase
                                  pokeElemOff outTrace gNormNew (rowBase + 1)
                                  pokeElemOff outTrace alphaAcc (rowBase + 2)
                                  writeRef iterRef (it + 1)
                        readRef fCurRef >>= \v -> pokeElemOff outSummary v 0
                        readRef gNormRef >>= \v -> pokeElemOff outSummary v 1
                        readRef iterRef >>= \v -> pokeElemOff outSummary (toFloating v) 2
                        pokeElemOff outSummary f0 3
                        copyBuf dimE xPtr outFinalX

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
      maxItersI = fromIntegral maxIters :: Int64
      maxLSI = fromIntegral (bfgsMaxLineSearch cfg) :: Int64
      gtol = bfgsGtol cfg
  if VS.length x0Vec /= dimVal
    then ioError (userError ("bfgsMinimize: expected initial vector of length " ++ show dimVal))
    else pure ()
  mTrace <- VSM.replicate (3 * maxIters) 0.0
  mSummary <- VSM.replicate 4 0.0
  mFinalX <- VSM.replicate dimVal 0.0
  VS.unsafeWith x0Vec $ \pX0 ->
    VSM.unsafeWith mTrace $ \pTrace ->
      VSM.unsafeWith mSummary $ \pSummary ->
        VSM.unsafeWith mFinalX $ \pFinalX ->
          case optBackend opts of
            BackendC ->
              let cLoop ::
                    JanusCCSE Int64 ->
                    JanusCCSE Int64 ->
                    JanusCCSE Double ->
                    JanusCCSE (Ptr Double) ->
                    JanusCCSE (Ptr Double) ->
                    JanusCCSE (Ptr Double) ->
                    JanusCCSE (Ptr Double) ->
                    JanusCMCSE ()
                  cLoop = bfgsMinimizeJanusWith @i (mkCompileConfig opts) objFn
               in withJanusC @PortableC bCfg cLoop (\fn -> fn maxItersI maxLSI gtol pX0 pTrace pSummary pFinalX)
            BackendIO ->
              bfgsMinimizeJanusWith @i
                (mkCompileConfig opts)
                objFn
                (Identity maxItersI)
                (Identity maxLSI)
                (Identity gtol)
                (Identity pX0)
                (Identity pTrace)
                (Identity pSummary)
                (Identity pFinalX)
            BackendCUDA -> do
              let cudaCfg = mkCUDACompileConfig opts
                  vgTab = evalValueAndGradPacked objFn
                  l2Norm v = sqrt (VS.sum (VS.map (\z -> z * z) v))
                  isFin z = not (isNaN z || isInfinite z)
                  eyeInit = VS.generate (dimVal * dimVal) (\idx -> if idx `div` dimVal == idx `mod` dimVal then 1.0 else 0.0)
              vg0 <- runTensorCUDAIO cudaCfg emptyDimEnv vgTab x0Vec
              let f0 = vg0 VS.! 0
                  g0 = VS.slice 1 dimVal vg0
                  lineSearch fCur xCur pCur slope ls alpha
                    | ls > bfgsMaxLineSearch cfg = pure Nothing
                    | otherwise = do
                        let xTry = VS.zipWith (\xk pk -> xk + alpha * pk) xCur pCur
                        vgTry <- runTensorCUDAIO cudaCfg emptyDimEnv vgTab xTry
                        let fTry = vgTry VS.! 0
                        if isFin fTry && fTry <= fCur + 1.0e-4 * alpha * slope
                          then pure (Just (alpha, xTry, fTry, VS.slice 1 dimVal vgTry))
                          else lineSearch fCur xCur pCur slope (ls + 1) (0.5 * alpha)
                  finish it xCur fCur gnCur = do
                    mapM_ (uncurry (VSM.write mSummary)) [(0, fCur), (1, gnCur), (2, fromIntegral it), (3, f0)]
                    mapM_ (\k -> VSM.write mFinalX k (xCur VS.! k)) [0 .. dimVal - 1]
                  loop it xCur fCur gCur gnCur hCur
                    | it >= maxIters || gnCur <= gtol = finish it xCur fCur gnCur
                    | otherwise = do
                        pRaw <- runTensorCUDAIO cudaCfg emptyDimEnv (bfgsSearchDirTensor @i) hCur gCur
                        let slopeRaw = VS.sum (VS.zipWith (*) gCur pRaw)
                            (hEff, pEff, slopeEff) =
                              if not (isFin slopeRaw) || slopeRaw >= 0.0
                                then (eyeInit, VS.map negate gCur, negate (gnCur * gnCur))
                                else (hCur, pRaw, slopeRaw)
                        mStep <- lineSearch fCur xCur pEff slopeEff 0 1.0
                        case mStep of
                          Nothing -> finish it xCur fCur gnCur
                          Just (alphaAcc, xNew, fNew, gNew) -> do
                            let sVec = VS.zipWith (-) xNew xCur
                                yVec = VS.zipWith (-) gNew gCur
                                ys = VS.sum (VS.zipWith (*) yVec sVec)
                                yy = VS.sum (VS.zipWith (*) yVec yVec)
                                hScaled = if it == 0 && ys > 1.0e-14 && yy > 1.0e-14 then VS.map (* (ys / yy)) eyeInit else hEff
                            hNext <- runTensorCUDAIO cudaCfg emptyDimEnv (bfgsUpdateHTensor @i) hScaled sVec yVec
                            let gnNew = l2Norm gNew
                            mapM_ (uncurry (VSM.write mTrace)) [(3 * it, fNew), (3 * it + 1, gnNew), (3 * it + 2, alphaAcc)]
                            loop (it + 1) xNew fNew gNew gnNew hNext
              loop 0 x0Vec f0 g0 (l2Norm g0) eyeInit
  traceVec <- VS.unsafeFreeze mTrace
  summaryVec <- VS.unsafeFreeze mSummary
  finalXVec <- VS.unsafeFreeze mFinalX
  let isFin x = not (isNaN x || isInfinite x)
  if not (VS.all isFin traceVec && VS.all isFin summaryVec && VS.all isFin finalXVec)
    then ioError (userError ("BFGS produced non-finite values on " ++ probName))
    else pure ()
  let (finalF, finalGN, itersDone, initF) =
        (cleanZero (summaryVec VS.! 0), cleanZero (summaryVec VS.! 1), round (summaryVec VS.! 2) :: Int, cleanZero (summaryVec VS.! 3))
      traceRows =
        if itersDone <= 0
          then [BFGSStepRecord 0 initF finalGN 0.0]
          else
            [ BFGSStepRecord (k + 1) (cleanZero (traceVec VS.! (3 * k))) (cleanZero (traceVec VS.! (3 * k + 1))) (cleanZero (traceVec VS.! (3 * k + 2)))
              | k <- [0 .. min maxIters itersDone - 1]
            ]
  pure
    BFGSRunResult
      { bfrProblem = probName,
        bfrDim = dimVal,
        bfrIters = itersDone,
        bfrConverged = finalGN <= gtol,
        bfrInitialLoss = initF,
        bfrFinalLoss = finalF,
        bfrGradNorm = finalGN,
        bfrFinalPoint = [cleanZero (finalXVec VS.! k) | k <- [0 .. dimVal - 1]],
        bfrTrace = traceRows
      }

runBFGSWith :: CommonOpts -> BFGSConfig -> IO BFGSResult
runBFGSWith opts cfg = do
  _ <- either (ioError . userError) pure (validateBFGSConfig cfg)
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      logRegDim = fromIntegral (natVal (Proxy @LogRegDim)) :: Int
  rosenRes <- bfgsMinimize opts bCfg cfg rosenbrock (VS.fromList [10.0, 10.0]) "rosenbrock"
  xMatVec <- runTensorWith opts bCfg emptyDimEnv generateLogRegX seed
  labelsVec <- runTensorWith opts bCfg emptyDimEnv generateLogRegLabels seed xMatVec
  let xMatJanus = generateLogRegX (lit seed)
      labelsJanus = generateLogRegLabels (lit seed) xMatJanus
  logRegRes <-
    bfgsMinimize
      opts
      bCfg
      cfg
      (multiclassLogRegLoss (lit (bfgsL2Reg cfg)) xMatJanus labelsJanus)
      (VS.replicate logRegDim 0.0)
      "multiclass_logreg"
  accVec <- runTensorWith opts bCfg emptyDimEnv evalLogRegAccuracyTensor xMatVec labelsVec (VS.fromList (bfrFinalPoint logRegRes))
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
