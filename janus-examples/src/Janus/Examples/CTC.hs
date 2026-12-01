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

import Control.Monad (foldM)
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
import Janus.Examples.Common.Tensor (maxE, minE, shapeSize, tabFromList)
import Janus.Tensor
import Janus.Tensor.AD.Reverse ()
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
logAddExpT :: Expr Double -> Expr Double -> Expr Double
logAddExpT a b =
  let dead = a .<= lit deadThreshold .&& b .<= lit deadThreshold
      hi = maxE a b
      lo = minE a b
   in select dead (lit negInfSentinel) (hi + log1pT (exp (lo - hi)))

-- | Scalar CTC negative log-likelihood loss over frame logits @[T, V]@.
--
-- Note: Dex writes the time recurrence as a pure @scan@ over @t@ carrying the
-- @s=>Float@ DP row; because @Janus.Tensor.DSL.scanIx@ only supports scalar
-- carries, the time-stepped DP row uses 'runTensorST'.
ctcLoss ::
  forall t v s.
  (IxSet t, IxSet v, IxSet s) =>
  [Int] ->
  Tab ('IxProd t v) (Expr Double) ->
  Expr Double
ctcLoss targets logits =
  let yPrimeList = expandTargets targets
      yPrimeTab = letTab $ tabFromList @s (map (lit . fromIntegral) yPrimeList :: [Expr Int64])
      canSkip2Tab = letTab $ tabFromList @s (map (\b -> if b then trueT else falseT) (canSkip2Flags yPrimeList))
      logProbs = letTab $ forIx @('IxProd t v) $ \tv ->
        (logits ! tv) - logSumExpIx @v (\vIx -> logits ! ixPair (ixFst tv) vIx)
      emit = letTab $ forIx @('IxProd t s) $ \ts ->
        logProbs ! ixPair (ixFst ts) (ixFromOrd @v (yPrimeTab ! ixSnd ts))
      tSize = shapeSize @t
      sSize = shapeSize @s
      dpTab = runTensorST @('IxProd t s) @Double $ do
        dp <- newMTab (forIx @('IxProd t s) (const (lit negInfSentinel)))
        forST_ @t $ \tIx -> do
          let tOrd = ixOrd tIx
          whenST (tOrd .== 0) $ do
            writeMTab dp (ixPair tIx (ixFromOrd @s 0)) (emit ! ixPair tIx (ixFromOrd @s 0))
            whenST (sSize .> 1) $
              writeMTab dp (ixPair tIx (ixFromOrd @s 1)) (emit ! ixPair tIx (ixFromOrd @s 1))
          whenST (tOrd .> 0) $ do
            let prevT = ixFromOrd @t (tOrd - 1)
            forST_ @s $ \sIx -> do
              let sOrd = ixOrd sIx
              p0 <- readMTab dp (ixPair prevT sIx)
              p1 <- readMTab dp (ixPair prevT (ixFromOrd @s (select (sOrd .>= 1) (sOrd - 1) 0)))
              p2 <- readMTab dp (ixPair prevT (ixFromOrd @s (select (sOrd .>= 2) (sOrd - 2) 0)))
              s01Ref <- newTRef (logAddExpT p0 p1)
              s01 <- readTRef s01Ref
              let prevSum = select (sOrd .== 0) p0 (select (canSkip2Tab ! sIx) (logAddExpT s01 p2) s01)
                  nextVal = select (prevSum .<= lit deadThreshold) (lit negInfSentinel) (prevSum + (emit ! ixPair tIx sIx))
              writeMTab dp (ixPair tIx sIx) nextVal
        freezeMTab dp
      lastT = ixFromOrd @t (select (tSize .> 0) (tSize - 1) 0)
      a1 = dpTab ! ixPair lastT (ixFromOrd @s (select (sSize .> 0) (sSize - 1) 0))
      a2 = dpTab ! ixPair lastT (ixFromOrd @s (select (sSize .>= 2) (sSize - 2) 0))
   in negate (select (sSize .>= 2) (logAddExpT a1 a2) a1)

ctcEval :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> VS.Vector Double -> IO (Double, VS.Vector Double)
ctcEval opts bCfg nT nV targets =
  runValueAndGradWith opts bCfg (ctcDimEnv nT nV targets) (ctcLoss @('IxDyn "T") @('IxDyn "V") @('IxDyn "S") targets)

ctcFiniteDiffGrad :: CommonOpts -> CBuildConfig -> Int -> Int -> [Int] -> Double -> VS.Vector Double -> IO (VS.Vector Double)
ctcFiniteDiffGrad opts bCfg nT nV targets eps logits = do
  let dEnv = ctcDimEnv nT nV targets
      evalScalar v =
        (VS.! 0)
          <$> runTensorWith opts bCfg dEnv (\t -> forIx @'IxUnit (\_ -> ctcLoss @('IxDyn "T") @('IxDyn "V") @('IxDyn "S") targets t)) v
  fmap VS.fromList $
    mapM
      ( \idx -> do
          lP <- evalScalar (logits VS.// [(idx, (logits VS.! idx) + eps)])
          lM <- evalScalar (logits VS.// [(idx, (logits VS.! idx) - eps)])
          pure ((lP - lM) / (2.0 * eps))
      )
      [0 .. VS.length logits - 1]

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
  (finalLogits, revTrace) <-
    foldM
      ( \(curL, acc) s -> do
          (lVal, gVal) <- ctcEval opts bCfg nT nV targets curL
          pure (VS.zipWith (\w g -> w - lr * g) curL gVal, (s, lVal, vecNorm2 gVal) : acc)
      )
      (initLogits, [])
      [0 .. steps - 1]
  (finalLoss, finalGrad) <- ctcEval opts bCfg nT nV targets finalLogits
  let lossTrace = reverse revTrace ++ [(steps, finalLoss, vecNorm2 finalGrad)]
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
