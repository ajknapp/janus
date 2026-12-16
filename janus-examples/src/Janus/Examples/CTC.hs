{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Connectionist Temporal Classification (CTC) loss and automatic gradient
-- computation in purely functional @Janus.Tensor@ (ported from Dex @ctc.dx@).
--
-- Normalizes logits per frame via 'logSumExpIx', runs the log-space forward
-- dynamic program functionally via 'foldTabIx' (executing all @S@ states per
-- frame in parallel on C and CUDA), and differentiates via reverse-mode AD
-- ('runValueAndGradWith').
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
    runTensorMultiWith,
    runTensorWith,
    runValueAndGradWith,
  )
import Janus.Examples.Common.Plot (writeCSV, writeLineSVG)
import Janus.Examples.Common.Tensor (maxE, minE)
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

-- | Scalar CTC negative log-likelihood loss over frame logits @[T, V]@,
-- expressed purely functionally as a frame fold ('foldTabIx') carrying the
-- @Tab s (Expr Double)@ DP row (parallel across states @s@ per frame on C and CUDA).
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
      lseRow = letTab (contractWith @LogSR $ \tIx -> sumOver $ \vIx -> ind2 logits tIx vIx)
      logProbs =
        letTab $
          forIx @(IxProd t v) $ \tv@(IxPair tIx _) ->
            (logits ! tv) - (lseRow ! tIx)
      emit = forIx @(IxProd t s) $ \(IxPair tIx sIx) ->
        logProbs ! IxPair tIx (IxOrd (yPrimeTab ! sIx))
      sSize = shapeSize @s
      initRow = forIx @s (const (lit negInfSentinel))
      stepRow tIx@(IxOrd tOrd) prevRow =
        forIx @s $ \sIx@(IxOrd sOrd) ->
          let p0 = prevRow ! sIx
              p1 = prevRow ! IxOrd (select (sOrd .>= 1) (sOrd - 1) 0)
              p2 = prevRow ! IxOrd (select (sOrd .>= 2) (sOrd - 2) 0)
              s01 = ctcLogAddExp p0 p1
              prevSum = select (sOrd .== 0) p0 (select (canSkip2Tab ! sIx) (ctcLogAddExp s01 p2) s01)
              em = emit ! IxPair tIx sIx
              stepVal = select (prevSum .<= lit deadThreshold) (lit negInfSentinel) (prevSum + em)
              initVal = select (sOrd .== 0 .|| (sOrd .== 1 .&& sSize .> 1)) em (lit negInfSentinel)
           in select (tOrd .== 0) initVal stepVal
      finalRow = foldTabIx @t @Double initRow stepRow
      a1 = finalRow ! IxOrd (select (sSize .> 0) (sSize - 1) 0)
      a2 = finalRow ! IxOrd (select (sSize .>= 2) (sSize - 2) 0)
   in negate (select (sSize .>= 2) (ctcLogAddExp a1 a2) a1)

ctcEval :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> VS.Vector Double -> IO (Double, VS.Vector Double)
ctcEval opts bCfg nT nV targets =
  runValueAndGradWith opts bCfg (ctcDimEnv nT nV targets) (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets)

ctcFiniteDiffGradKernel ::
  [Int] ->
  Double ->
  Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double) ->
  Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double)
ctcFiniteDiffGradKernel targets eps baseLogits =
  let yPrimeList = expandTargets targets
      yPrimeTab = tabFromList @(IxDyn "S") (map (lit . fromIntegral) yPrimeList :: [Expr Int64])
      canSkip2Tab = tabFromList @(IxDyn "S") (map (\b -> if b then trueT else falseT) (canSkip2Flags yPrimeList))
      lseBase = letTab (contractWith @LogSR $ \tIx -> sumOver $ \vIx -> ind baseLogits tIx vIx)
      sSize = shapeSize @(IxDyn "S")
      initRow = forIx @(IxDyn "S") (const (lit negInfSentinel))
   in forIx @(IxProd (IxDyn "T") (IxDyn "V")) $ \(IxPair (IxOrd pT) (IxOrd pV)) ->
        let evalSide delta =
              letExpr
                ( logSumExpIx @(IxDyn "V") $ \(IxOrd vOrd) ->
                    (baseLogits ! IxPair (IxOrd pT) (IxOrd vOrd)) + select (vOrd .== pV) delta 0.0
                )
                $ \lsePert ->
                  let stepRow tIx@(IxOrd tOrd) prevRow =
                        forIx @(IxDyn "S") $ \sIx@(IxOrd sOrd) ->
                          let vOrd = yPrimeTab ! sIx
                              logitVal =
                                (baseLogits ! IxPair tIx (IxOrd vOrd))
                                  + select (tOrd .== pT .&& vOrd .== pV) delta 0.0
                              lseT = select (tOrd .== pT) lsePert (lseBase ! tIx)
                              em = logitVal - lseT
                              p0 = prevRow ! sIx
                              p1 = prevRow ! IxOrd (select (sOrd .>= 1) (sOrd - 1) 0)
                              p2 = prevRow ! IxOrd (select (sOrd .>= 2) (sOrd - 2) 0)
                              s01 = ctcLogAddExp p0 p1
                              prevSum = select (sOrd .== 0) p0 (select (canSkip2Tab ! sIx) (ctcLogAddExp s01 p2) s01)
                              stepVal = select (prevSum .<= lit deadThreshold) (lit negInfSentinel) (prevSum + em)
                              initVal = select (sOrd .== 0 .|| (sOrd .== 1 .&& sSize .> 1)) em (lit negInfSentinel)
                           in select (tOrd .== 0) initVal stepVal
                      extract finRow =
                        let a1 = finRow ! IxOrd (select (sSize .> 0) (sSize - 1) 0)
                            a2 = finRow ! IxOrd (select (sSize .>= 2) (sSize - 2) 0)
                         in negate (select (sSize .>= 2) (ctcLogAddExp a1 a2) a1)
                   in foldScalarIx @(IxDyn "T") @Double initRow stepRow extract
         in (evalSide (lit eps) - evalSide (lit (negate eps))) / lit (2.0 * eps)

-- | Purely functional parallel batched finite-difference CTC gradient via
-- 'forIx' across all @(T, V)@ perturbations using 'foldScalarIx' and 'logSumExpIx'.
ctcFiniteDiffGrad :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> Double -> VS.Vector Double -> IO (VS.Vector Double)
ctcFiniteDiffGrad opts bCfg nT nV targets eps logits =
  runTensorWith opts bCfg (ctcDimEnv nT nV targets) (ctcFiniteDiffGradKernel targets eps) logits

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
      shortLogits = seededLogits (seed + 1) 2 nV
      bfLoss0 = ctcBruteForceLoss nT nV targets initLogits
      steps = 25 :: Int
      lr = 0.4 :: Double
      dEnv = bindDim "Steps" steps . bindDim "TShort" 2 $ ctcDimEnv nT nV targets
      gdStep ::
        Expr Int64 ->
        Tab (IxProd (IxDyn "T") (IxDyn "V")) (Expr Double) ->
        Tab (IxSum (IxProd (IxDyn "T") (IxDyn "V")) (IxFin 2)) (Expr Double)
      gdStep _ curL =
        let (lVal, gVal) = valueAndGrad (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets) curL
            nextL = forIx @(IxProd (IxDyn "T") (IxDyn "V")) (\ix -> (curL ! ix) - lit lr * (gVal ! ix))
         in concatTab nextL (tabFromList @(IxFin 2) [lVal, norm gVal])
  loss0Vec :&: grad0 :&: fdGrad :&: shortLossVec :&: shortGrad :&: diags :&: finalLossVec :&: finalGrad <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \l0 lShort ->
          let (lv0, gv0) = valueAndGrad (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets) l0
              fdG = ctcFiniteDiffGradKernel targets 1.0e-6 l0
              (sLv, sGv) = valueAndGrad (ctcLoss @(IxDyn "TShort") @(IxDyn "V") @(IxDyn "S") targets) lShort
              (finL, ds) = iterateSteps @(IxDyn "Steps") gdStep l0
              (fLv, fGv) = valueAndGrad (ctcLoss @(IxDyn "T") @(IxDyn "V") @(IxDyn "S") targets) finL
           in forIx @IxUnit (const lv0)
                :&: gv0
                :&: fdG
                :&: forIx @IxUnit (const sLv)
                :&: sGv
                :&: ds
                :&: forIx @IxUnit (const fLv)
                :&: fGv
      )
      initLogits
      shortLogits
  let loss0 = loss0Vec VS.! 0
      shortLoss = shortLossVec VS.! 0
      finalLoss = finalLossVec VS.! 0
      lossTrace =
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
