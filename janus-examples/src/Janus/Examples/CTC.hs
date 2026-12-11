{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Connectionist Temporal Classification (CTC) loss and automatic gradient
-- computation in @Janus.Tensor@ (ported from Dex @ctc.dx@).
--
-- Normalizes logits per frame via 'logSumExpIx', runs the log-space forward
-- dynamic program in 'TensorST' (required because core 'scanIx' supports only
-- scalar carries, not vector-state carries), and differentiates via
-- reverse-mode AD ('runValueAndGradWith').
module Janus.Examples.CTC
  ( blankLabel,
    expandTargets,
    canSkip2Flags,
    ctcDimEnv,
    ctcLoss,
    ctcEval,
    ctcFiniteDiffGrad,
    ctcBruteForceLoss,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
    runValueAndGradWith,
  )
import Janus.Examples.Common.Plot (writeCSV, writeLineSVG)
import Janus.Examples.Common.Tensor (maxE, minE, runIterate)
import Janus.Tensor
import Janus.Tensor.AD (valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))
import qualified System.Random.SplitMix as SM

blankLabel :: Int
blankLabel = 0

expandTargets :: [Int] -> [Int]
expandTargets ys = blankLabel : concatMap (\y -> [y, blankLabel]) ys

canSkip2Flags :: [Int] -> [Bool]
canSkip2Flags yPrime =
  [s >= 2 && ys /= blankLabel && ys /= yPrime !! (s - 2) | (s, ys) <- zip [0 ..] yPrime]

ctcDimEnv :: Int -> Int -> [Int] -> DimEnv
ctcDimEnv nT nV targets =
  bindDim "S" (2 * length targets + 1) . bindDim "V" nV . bindDim "T" nT $ emptyDimEnv

negInfSentinel, deadThreshold :: Double
negInfSentinel = -1.0e30
deadThreshold = -1.0e29

-- | AD-safe numerically stable @log(exp a + exp b)@ with dead-state floor.
ctcLogAddExp :: Expr Double -> Expr Double -> Expr Double
ctcLogAddExp a b =
  let dead = a .<= lit deadThreshold .&& b .<= lit deadThreshold
      hi = maxE a b
      lo = minE a b
   in ifT dead (lit negInfSentinel) (hi + log1pT (exp (lo - hi)))

-- | Scalar CTC negative log-likelihood loss over frame logits @[T, V]@.
--
-- Note: Dex writes the time recurrence as a pure @scan@ over @t@ carrying the
-- @s=>Float@ DP row; because @Janus.Tensor.DSL.scanIx@ only supports scalar
-- carries, the time-stepped DP row uses 'runTensorST'.
ctcLoss ::
  forall t v s.
  (IxSet t, IxSet v, IxSet s) =>
  [Int] ->
  Tab (IxProd t v) (Expr Double) ->
  Expr Double
ctcLoss targets logits =
  let yPrimeList = expandTargets targets
      yPrimeTab = tabFromList @s (map (lit . fromIntegral) yPrimeList :: [Expr Int64])
      canSkip2Tab = tabFromList @s (map (\b -> if b then trueT else falseT) (canSkip2Flags yPrimeList))
      lseRow = forIx @t (\tIx -> logSumExpIx @v (\vIx -> logits ! IxPair tIx vIx))
      logProbs = forIx @(IxProd t v) $ \tv@(IxPair tIx _) ->
        (logits ! tv) - (lseRow ! tIx)
      emit = forIx @(IxProd t s) $ \(IxPair tIx sIx) ->
        logProbs ! IxPair tIx (IxOrd (yPrimeTab ! sIx))
      tSize = shapeSize @t
      sSize = shapeSize @s
      dpTab = runTensorST @(IxProd t s) @Double $ do
        dp <- newMTab (forIx @(IxProd t s) (const (lit negInfSentinel)))
        forST_ @t $ \tIx@(IxOrd tOrd) -> do
          whenST (tOrd .== 0) $ do
            writeMTab dp (IxPair tIx (IxOrd 0)) (emit ! IxPair tIx (IxOrd 0))
            whenST (sSize .> 1) $
              writeMTab dp (IxPair tIx (IxOrd 1)) (emit ! IxPair tIx (IxOrd 1))
          whenST (tOrd .> 0) $ do
            let prevT = IxOrd (tOrd - 1)
            forST_ @s $ \sIx@(IxOrd sOrd) -> do
              p0 <- readMTab dp (IxPair prevT sIx)
              p1 <- readMTab dp (IxPair prevT (IxOrd (select (sOrd .>= 1) (sOrd - 1) 0)))
              p2 <- readMTab dp (IxPair prevT (IxOrd (select (sOrd .>= 2) (sOrd - 2) 0)))
              let s01 = ctcLogAddExp p0 p1
                  prevSum = select (sOrd .== 0) p0 (select (canSkip2Tab ! sIx) (ctcLogAddExp s01 p2) s01)
                  nextVal = select (prevSum .<= lit deadThreshold) (lit negInfSentinel) (prevSum + (emit ! IxPair tIx sIx))
              writeMTab dp (IxPair tIx sIx) nextVal
        freezeMTab dp
      lastT = IxOrd (select (tSize .> 0) (tSize - 1) 0)
      a1 = dpTab ! IxPair lastT (IxOrd (select (sSize .> 0) (sSize - 1) 0))
      a2 = dpTab ! IxPair lastT (IxOrd (select (sSize .>= 2) (sSize - 2) 0))
   in negate (select (sSize .>= 2) (ctcLogAddExp a1 a2) a1)

ctcEval :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> VS.Vector Double -> IO (Double, VS.Vector Double)
ctcEval opts bCfg nT nV targets =
  runValueAndGradWith opts bCfg (ctcDimEnv nT nV targets) (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets)

-- | Batched parallel finite-difference CTC gradient via a single 'runTensorST'
-- launching 'parForST_' across all @(T, V)@ perturbations with disjoint
-- per-worker @[T, S]@ DP slices (zero nested 'forIx' or 'runTensorSTScalar').
ctcFiniteDiffGrad :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> Double -> VS.Vector Double -> IO (VS.Vector Double)
ctcFiniteDiffGrad opts bCfg nT nV targets eps logits = do
  let dEnv = ctcDimEnv nT nV targets
      yPrimeList = expandTargets targets
      fdKernel ::
        Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double) ->
        Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double)
      fdKernel baseLogits =
        let yPrimeTab = tabFromList @(IxDyn "S") (map (lit . fromIntegral) yPrimeList :: [Expr Int64])
            canSkip2Tab = tabFromList @(IxDyn "S") (map (\b -> if b then trueT else falseT) (canSkip2Flags yPrimeList))
            lseBase = forIx @(IxDyn "T") (\tIx -> logSumExpIx @(IxDyn "V") (\vIx -> baseLogits ! IxPair tIx vIx))
            tSize = shapeSize @(IxDyn "T")
            sSize = shapeSize @(IxDyn "S")
         in runTensorST @(IxProd (IxDyn "T") (IxDyn "V")) @Double $ do
              out <- newMTab (forIx @(IxProd (IxDyn "T") (IxDyn "V")) (const (0.0 :: Expr Double)))
              dp <-
                newMTab
                  ( forIx @(IxProd (IxProd (IxDyn "T") (IxDyn "V")) (IxProd (IxDyn "T") (IxDyn "S")))
                      (const (lit negInfSentinel))
                  )
              parForST_ @(IxProd (IxDyn "T") (IxDyn "V")) $ \pIx@(IxPair (IxOrd pT) (IxOrd pV)) -> do
                let evalSide delta = do
                      forST_ @(IxDyn "T") $ \tIx@(IxOrd tOrd) -> do
                        let logitAt vOrd =
                              (baseLogits ! IxPair tIx (IxOrd vOrd))
                                + select (tOrd .== pT .&& vOrd .== pV) delta 0.0
                        maxRef <- newTRef (lit negInfSentinel)
                        forST_ @(IxDyn "V") $ \(IxOrd vOrd) -> do
                          curM <- readTRef maxRef
                          writeTRef maxRef (maxE curM (logitAt vOrd))
                        mVal <- readTRef maxRef
                        sumRef <- newTRef (0.0 :: Expr Double)
                        forST_ @(IxDyn "V") $ \(IxOrd vOrd) -> do
                          curS <- readTRef sumRef
                          writeTRef sumRef (curS + exp (logitAt vOrd - mVal))
                        sVal <- readTRef sumRef
                        let lseT = select (tOrd .== pT) (mVal + log sVal) (lseBase ! tIx)
                            emitAt sIx = logitAt (yPrimeTab ! sIx) - lseT
                        whenST (tOrd .== 0) $
                          forST_ @(IxDyn "S") $ \sIx@(IxOrd sOrd) ->
                            writeMTab
                              dp
                              (IxPair pIx (IxPair tIx sIx))
                              (select (sOrd .== 0 .|| (sOrd .== 1 .&& sSize .> 1)) (emitAt sIx) (lit negInfSentinel))
                        whenST (tOrd .> 0) $ do
                          let prevT = IxOrd (tOrd - 1)
                          forST_ @(IxDyn "S") $ \sIx@(IxOrd sOrd) -> do
                            p0 <- readMTab dp (IxPair pIx (IxPair prevT sIx))
                            p1 <- readMTab dp (IxPair pIx (IxPair prevT (IxOrd (select (sOrd .>= 1) (sOrd - 1) 0))))
                            p2 <- readMTab dp (IxPair pIx (IxPair prevT (IxOrd (select (sOrd .>= 2) (sOrd - 2) 0))))
                            let s01 = ctcLogAddExp p0 p1
                                prevSum = select (sOrd .== 0) p0 (select (canSkip2Tab ! sIx) (ctcLogAddExp s01 p2) s01)
                                nextVal = select (prevSum .<= lit deadThreshold) (lit negInfSentinel) (prevSum + emitAt sIx)
                            writeMTab dp (IxPair pIx (IxPair tIx sIx)) nextVal
                      let lastT = IxOrd (select (tSize .> 0) (tSize - 1) 0)
                      a1 <- readMTab dp (IxPair pIx (IxPair lastT (IxOrd (select (sSize .> 0) (sSize - 1) 0))))
                      a2 <- readMTab dp (IxPair pIx (IxPair lastT (IxOrd (select (sSize .>= 2) (sSize - 2) 0))))
                      pure (negate (select (sSize .>= 2) (ctcLogAddExp a1 a2) a1))
                fPlus <- evalSide (lit eps)
                fMinus <- evalSide (lit (negate eps))
                writeMTab out pIx ((fPlus - fMinus) / lit (2.0 * eps))
              freezeMTab out
  runTensorWith opts bCfg dEnv fdKernel logits

ctcBruteForceLoss :: Int -> Int -> [Int] -> VS.Vector Double -> Double
ctcBruteForceLoss nT nV targets logits =
  let logProbsRow t =
        let row = [logits VS.! (t * nV + v) | v <- [0 .. nV - 1]]
            m = maximum row
            lse = m + log (sum [exp (x - m) | x <- row])
         in map (subtract lse) row
      logP = map logProbsRow [0 .. nT - 1]
      collapse [] = []
      collapse [x] = [x | x /= blankLabel]
      collapse (x : y : zs)
        | x == y || x == blankLabel = collapse (y : zs)
        | otherwise = x : collapse (y : zs)
      allPaths 0 = [[]]
      allPaths k = [v : rest | v <- [0 .. nV - 1], rest <- allPaths (k - 1)]
      validLogPs = [sum (zipWith (!!) logP path) | path <- allPaths nT, collapse path == targets]
   in case validLogPs of
        [] -> negate negInfSentinel
        _ -> let m = maximum validLogPs in negate (m + log (sum [exp (x - m) | x <- validLogPs]))

seededLogits :: Word64 -> Int -> Int -> VS.Vector Double
seededLogits seed nT nV =
  let go 0 _ acc = reverse acc
      go k g acc =
        let (w, g') = SM.nextWord64 g
         in go (k - 1) g' ((fromIntegral (w `div` 2048) / 9007199254740992.0 - 0.5) * 2.0 : acc)
   in VS.fromList (go (nT * nV) (SM.mkSMGen seed) [])

vecNorm2 :: VS.Vector Double -> Double
vecNorm2 = sqrt . VS.sum . VS.map (\x -> x * x)

maxRowSumAbs :: Int -> Int -> VS.Vector Double -> Double
maxRowSumAbs nT nV g = maximum [abs (sum [g VS.! (t * nV + v) | v <- [0 .. nV - 1]]) | t <- [0 .. nT - 1]]

run :: CommonOpts -> IO ()
run opts = do
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (nT, nV, targets) = (6, 4, [1, 1, 2])
      initLogits = seededLogits seed nT nV
  (loss0, grad0) <- ctcEval opts bCfg nT nV targets initLogits
  let bfLoss0 = ctcBruteForceLoss nT nV targets initLogits
  fdGrad <- ctcFiniteDiffGrad opts bCfg nT nV targets 1.0e-6 initLogits
  (shortLoss, shortGrad) <- ctcEval opts bCfg 2 nV targets (seededLogits (seed + 1) 2 nV)
  let steps = 25 :: Int
      lr = 0.4 :: Double
      dEnv = ctcDimEnv nT nV targets
      gdStep ::
        Expr Int64 ->
        Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double) ->
        Tab (IxSum (IxProd (IxDyn "T") (IxDyn "V")) (IxFin 2)) (Expr Double)
      gdStep _ curL =
        let (lVal, gVal) = valueAndGrad (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets) curL
            nextL = forIx @(IxProd (IxDyn "T") (IxDyn "V")) (\ix -> (curL ! ix) - lit lr * (gVal ! ix))
         in concatTab nextL (tabFromList @(IxFin 2) [lVal, norm gVal])
  (finalLogits, diags) <- runIterate @(IxProd (IxDyn "T") (IxDyn "V")) @(IxFin 2) opts bCfg dEnv steps gdStep initLogits
  (finalLoss, finalGrad) <- ctcEval opts bCfg nT nV targets finalLogits
  let lossTrace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. steps - 1]]
          ++ [(steps, finalLoss, vecNorm2 finalGrad)]
  writeCSV (outDir </> "ctc_loss_trace.csv") ["step", "loss", "grad_norm"] [[fromIntegral s, l, gn] | (s, l, gn) <- lossTrace]
  writeLineSVG (outDir </> "ctc_loss.svg") "CTC Negative Log-Likelihood Training Trace" [("CTC Loss", [(fromIntegral s, l) | (s, l, _) <- lossTrace])]
  writeCSV
    (outDir </> "ctc_gradients.csv")
    ["t", "v", "logit", "grad"]
    [[fromIntegral t, fromIntegral v, initLogits VS.! (t * nV + v), grad0 VS.! (t * nV + v)] | t <- [0 .. nT - 1], v <- [0 .. nV - 1]]
  let fmtF d x = showFFloat (Just d) x ""
      fmtE x = showEFloat (Just 3) x ""
  putStrLn "Connectionist Temporal Classification (Janus TensorST + Reverse AD)"
  putStrLn ("frames = " ++ show nT ++ ", vocab = " ++ show nV ++ ", target_len = " ++ show (length targets))
  putStrLn ("loss = " ++ fmtF 8 loss0)
  putStrLn ("brute_force_loss = " ++ fmtF 8 bfLoss0)
  putStrLn ("brute_force_err = " ++ fmtE (abs (loss0 - bfLoss0)))
  putStrLn ("grad_norm = " ++ fmtF 8 (vecNorm2 grad0))
  putStrLn ("fd_err = " ++ fmtE (VS.maximum (VS.zipWith (\a b -> abs (a - b)) grad0 fdGrad)))
  putStrLn ("grad_row_sum_err = " ++ fmtE (maxRowSumAbs nT nV grad0))
  putStrLn ("t_lt_u_feasible = " ++ show (if shortLoss < 1.0e20 then (1 :: Int) else 0))
  putStrLn ("t_lt_u_grad_norm = " ++ fmtF 6 (vecNorm2 shortGrad))
  putStrLn ("final_loss = " ++ fmtF 8 finalLoss)
  putStrLn ("final_grad_norm = " ++ fmtF 8 (vecNorm2 finalGrad))
