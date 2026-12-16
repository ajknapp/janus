{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Parallel Selective State-Space Model (Diagonal S4 / Mamba-Style Recurrence)
-- via Work-Efficient Parallel Associative Affine Scan ('koggeStoneAffineScan')
-- in @Janus.Tensor@.
--
-- Evaluates and differentiates a 4-channel diagonal selective state-space
-- recurrence of length @T = 128@ in @O(log T)@ parallel depth:
--
-- @
--   h_{c, t} = a_{c, t} * h_{c, t-1} + b_{c, t} * u_t
--   y_t      = sum_{c=0}^3 C_c * h_{c, t} + D * u_t
-- @
--
-- 1. __Parallel Associative Affine Scan ('batchedAffineScan')__: computes
--    all 128 hidden states per channel in @O(log 128) = 7@ parallel stages.
-- 2. __Exact Sequential Parity__: cross-checks the parallel affine scan against
--    sequential host recurrence to machine precision ($< 10^{-11}$).
-- 3. __Reverse-Mode HKD AD Through Parallel Affine Scan__: differentiates MSE
--    loss w.r.t. the structured 'FTraversable' parameter record 'SSMParams'
--    (decay logits, selective gating, input projections, readout weights, and
--    skip connection) verified vs FD, and trains with compiled 'adAdamUpdate'!
module Janus.Examples.SSMParallelScan
  ( SeqLen,
    NChannels,
    NParams,
    SSMParams (..),
    ssmTemplate,
    SSMConfig (..),
    defaultSSMConfig,
    SSMResult (..),
    ssmForward,
    ssmLoss,
    runSSMParallelScan,
    runWith,
    run,
  )
where

import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    JanusStruct,
    Tab,
    VectorTab,
    assocScan,
    bindDim,
    concatTab,
    emptyDimEnv,
    forIx,
    iterateStepsWithCtx,
    ixOrd,
    koggeStoneAffineScan,
    lit,
    quadrance,
    quotT,
    remT,
    select,
    tabFromList,
    (!),
    (:&:) (..),
    (.==),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adAdamUpdate,
    adNorm,
    adPackVec,
    adUnpackVec,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
    valueAndGrad,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type SeqLen = 128

type NChannels = 4

-- Parameters (17):
--   0..3   : log-decay logit a0_c (base decay in (0, 0.98))
--   4..7   : selective input modulation alpha_c
--   8..11  : input projection B_c
--   12..15 : output readout C_c
--   16     : direct skip connection D
type NParams = 17

type SeqIx = IxFin SeqLen

type ParamIx = IxFin NParams

type SSMCtx = IxProd (IxFin 2) SeqIx

type SSMState = IxProd (IxFin 3) ParamIx

type SSMDiag = IxFin 2

-- | Structured HKD parameter record for the 4-channel diagonal selective SSM
-- (4 decay logits + 4 selective gates + 4 input projections + 4 readouts + 1 skip = 17 params).
data SSMParams (f :: K.Type -> K.Type) = SSMParams
  { ssmALogit :: !(f (VectorTab NChannels (Expr Double))),
    ssmAlphaMod :: !(f (VectorTab NChannels (Expr Double))),
    ssmBProj :: !(f (VectorTab NChannels (Expr Double))),
    ssmCReadout :: !(f (VectorTab NChannels (Expr Double))),
    ssmDSkip :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor SSMParams where ffmap = ffmapDefault

instance FFoldable SSMParams where ffoldMap = ffoldMapDefault

instance FTraversable SSMParams where ftraverse = gftraverse

instance FZip SSMParams where fzipWith = gfzipWith

ssmTemplate :: SSMParams ADVal
ssmTemplate =
  SSMParams
    { ssmALogit = ADTab (forIx (const 0.0)),
      ssmAlphaMod = ADTab (forIx (const 0.0)),
      ssmBProj = ADTab (forIx (const 0.0)),
      ssmCReadout = ADTab (forIx (const 0.0)),
      ssmDSkip = ADExpr 0.0
    }

data SSMConfig = SSMConfig
  { ssmSteps :: !Int,
    ssmLearningRate :: !Double
  }
  deriving (Eq, Show)

defaultSSMConfig :: SSMConfig
defaultSSMConfig =
  SSMConfig
    { ssmSteps = 70,
      ssmLearningRate = 0.06
    }

data SSMResult = SSMResult
  { ssmParallelVsSeqErr :: !Double,
    ssmAdGradErr :: !Double,
    ssmInitialMSE :: !Double,
    ssmFinalMSE :: !Double,
    ssmTarget :: !(VS.Vector Double),
    ssmPredicted :: !(VS.Vector Double),
    ssmTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | 4-channel parallel associative affine monoid for non-AD batched scan.
data Affine4 f = Affine4
  { a4A0 :: !(f Double),
    a4B0 :: !(f Double),
    a4A1 :: !(f Double),
    a4B1 :: !(f Double),
    a4A2 :: !(f Double),
    a4B2 :: !(f Double),
    a4A3 :: !(f Double),
    a4B3 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Affine4 Identity)

instance JanusStruct Affine4

instance Semigroup (Affine4 Expr) where
  l <> r =
    Affine4
      (a4A0 r * a4A0 l)
      (a4A0 r * a4B0 l + a4B0 r)
      (a4A1 r * a4A1 l)
      (a4A1 r * a4B1 l + a4B1 r)
      (a4A2 r * a4A2 l)
      (a4A2 r * a4B2 l + a4B2 r)
      (a4A3 r * a4A3 l)
      (a4A3 r * a4B3 l + a4B3 r)

instance Monoid (Affine4 Expr) where
  mempty = Affine4 1.0 0.0 1.0 0.0 1.0 0.0 1.0 0.0

sigmoidE :: Expr Double -> Expr Double
sigmoidE x = 1.0 / (1.0 + exp (negate x))

-- | 4-channel diagonal selective SSM forward pass using compiled
-- 'koggeStoneAffineScan' (native @O(log T)@ forward + backward AD scan, zero
-- Haskell-level stage unrolling) parameterized by structured 'SSMParams'.
ssmForward :: VectorTab SeqLen (Expr Double) -> SSMParams ADVal -> VectorTab SeqLen (Expr Double)
ssmForward uSeq (SSMParams (ADTab aLogit) (ADTab alphaMod) (ADTab bProj) (ADTab cVec) (ADExpr dSkip)) =
  let runCh c =
        let aL = aLogit ! IxConst c
            alp = alphaMod ! IxConst c
            bP = bProj ! IxConst c
            aSeq = forIx @SeqIx (\t -> 0.96 * sigmoidE (aL + alp * (uSeq ! t)))
            bSeq = forIx @SeqIx (\t -> bP * (uSeq ! t))
         in koggeStoneAffineScan aSeq bSeq
      h0 = runCh 0
      h1 = runCh 1
      h2 = runCh 2
      h3 = runCh 3
      c0 = cVec ! IxConst 0
      c1 = cVec ! IxConst 1
      c2 = cVec ! IxConst 2
      c3 = cVec ! IxConst 3
   in forIx @SeqIx $ \t ->
        c0 * (h0 ! t)
          + c1 * (h1 ! t)
          + c2 * (h2 ! t)
          + c3 * (h3 ! t)
          + dSkip * (uSeq ! t)

-- | Single-loop compiled central finite-difference gradient kernel evaluating
-- all @17 x 2 = 34@ perturbed parameter vectors via 'iterateStepsWithCtx' and a
-- fused 4-channel 'Affine4' 'assocScan' (zero unrolled Kogge-Stone stages).
ssmFiniteDiffBatch ::
  Expr Double ->
  VectorTab SeqLen (Expr Double) ->
  VectorTab SeqLen (Expr Double) ->
  VectorTab NParams (Expr Double) ->
  VectorTab NParams (Expr Double)
ssmFiniteDiffBatch eps uSeq ySeq p0 =
  let ctx = concatTab (concatTab uSeq ySeq) p0
      fdStep idx cTab dummySt =
        let kOrd = quotT idx 2
            isPlus = remT idx 2 .== 0
            delta = select isPlus eps (negate eps)
            pAt iOrd = (cTab ! IxOrd (256 + iOrd)) + select (iOrd .== kOrd) delta 0.0
            aL0 = pAt 0
            aL1 = pAt 1
            aL2 = pAt 2
            aL3 = pAt 3
            al0 = pAt 4
            al1 = pAt 5
            al2 = pAt 6
            al3 = pAt 7
            b0 = pAt 8
            b1 = pAt 9
            b2 = pAt 10
            b3 = pAt 11
            c0 = pAt 12
            c1 = pAt 13
            c2 = pAt 14
            c3 = pAt 15
            dS = pAt 16
            scanned =
              assocScan @SeqIx $
                forIx @SeqIx $ \t ->
                  let u = cTab ! IxOrd (ixOrd t)
                   in Affine4
                        (0.96 * sigmoidE (aL0 + al0 * u))
                        (b0 * u)
                        (0.96 * sigmoidE (aL1 + al1 * u))
                        (b1 * u)
                        (0.96 * sigmoidE (aL2 + al2 * u))
                        (b2 * u)
                        (0.96 * sigmoidE (aL3 + al3 * u))
                        (b3 * u)
            yHat =
              forIx @SeqIx $ \t ->
                let st = scanned ! t
                    u = cTab ! IxOrd (ixOrd t)
                 in c0 * a4B0 st + c1 * a4B1 st + c2 * a4B2 st + c3 * a4B3 st + dS * u
            yRef = forIx @SeqIx (\t -> cTab ! IxOrd (128 + ixOrd t))
            lossVal = quadrance (liftA2 (-) yHat yRef) / 128.0
         in concatTab dummySt (forIx @IxUnit (const lossVal))
      (_, losses) = iterateStepsWithCtx @(IxFin 34) fdStep ctx (forIx @IxUnit (const 0.0))
   in forIx @ParamIx $ \(IxOrd k) ->
        ((losses ! IxPair (IxOrd (2 * k)) IxUnit) - (losses ! IxPair (IxOrd (2 * k + 1)) IxUnit)) / (2.0 * eps)

ssmLoss :: VectorTab SeqLen (Expr Double) -> VectorTab SeqLen (Expr Double) -> SSMParams ADVal -> Expr Double
ssmLoss uSeq ySeq params =
  let yHat = ssmForward uSeq params
   in quadrance (liftA2 (-) yHat ySeq) / 128.0

ssmAdamStep ::
  Expr Double ->
  Expr Int64 ->
  Tab SSMCtx (Expr Double) ->
  Tab SSMState (Expr Double) ->
  Tab (IxSum SSMState SSMDiag) (Expr Double)
ssmAdamStep lr t ctx st =
  let uSeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 0) i)
      ySeq = forIx @SeqIx (\i -> ctx ! IxPair (IxConst 1) i)
      params = adUnpackVec ssmTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 0) i))
      m = adUnpackVec ssmTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 1) i))
      v = adUnpackVec ssmTemplate (forIx @ParamIx (\i -> st ! IxPair (IxConst 2) i))
      (lossVal, g) = valueAndGrad (ssmLoss uSeq ySeq) params
      (newParams, newM, newV) = adAdamUpdate lr 0.9 0.999 1.0e-8 t params m v g
      newParamsVec = adPackVec @NParams newParams
      newMVec = adPackVec @NParams newM
      newVVec = adPackVec @NParams newV
      nextSt =
        forIx @SSMState $ \(IxPair (IxOrd k) j) ->
          select (k .== 0) (newParamsVec ! j) (select (k .== 1) (newMVec ! j) (newVVec ! j))
      diag = tabFromList @SSMDiag [lossVal, adNorm g]
   in concatTab nextSt diag

-- | Host sequential reference for verifying exact 'koggeStoneAffineScan' parity.
hostSequentialSSM :: VS.Vector Double -> VS.Vector Double -> VS.Vector Double
hostSequentialSSM uVec p =
  let sig x = 1.0 / (1.0 + exp (negate x))
      runCh c =
        let aL = p VS.! c
            alp = p VS.! (4 + c)
            bP = p VS.! (8 + c)
            as = [0.96 * sig (aL + alp * (uVec VS.! t)) | t <- [0 .. 127]]
            bs = [bP * (uVec VS.! t) | t <- [0 .. 127]]
         in drop 1 (scanl (\hPrev (a, b) -> a * hPrev + b) 0.0 (zip as bs))
      hs = [VS.fromList (runCh c) | c <- [0 .. 3]]
      c0 = p VS.! 12
      c1 = p VS.! 13
      c2 = p VS.! 14
      c3 = p VS.! 15
      dS = p VS.! 16
   in VS.generate 128 $ \t ->
        c0 * ((hs !! 0) VS.! t)
          + c1 * ((hs !! 1) VS.! t)
          + c2 * ((hs !! 2) VS.! t)
          + c3 * ((hs !! 3) VS.! t)
          + dS * (uVec VS.! t)

generateFilterData :: (VS.Vector Double, VS.Vector Double)
generateFilterData =
  let uVec =
        VS.generate 128 $ \t ->
          let tf = fromIntegral t :: Double
              pulse = if t == 8 || t == 52 || t == 92 then 1.8 else 0.0
           in pulse + 0.6 * sin (0.17 * tf) + 0.35 * cos (0.41 * tf)
      -- Ground-truth 4-pole selective filter parameters
      pTrue =
        VS.fromList
          [ 2.1, 0.8, -0.4, 1.5, -- aLogit
            0.25, -0.20, 0.15, -0.10, -- selective mod
            0.45, -0.35, 0.55, 0.30, -- B
            0.80, 0.70, -0.50, 0.60, -- C
            0.15 -- D
          ]
      yVec = hostSequentialSSM uVec pTrue
   in (uVec, yVec)

runSSMParallelScan :: CommonOpts -> SSMConfig -> IO SSMResult
runSSMParallelScan opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (uVec, yVec) = generateFilterData
      p0 =
        VS.fromList
          [ 0.5, 0.2, 0.0, 0.4,
            0.05, -0.05, 0.05, -0.05,
            0.25, -0.2, 0.25, 0.2,
            0.3, 0.2, -0.2, 0.25,
            0.0
          ]
      dEnv = bindDim "Steps" (ssmSteps cfg) emptyDimEnv

  -- Parity check + AD & FD grads + Adam training + final prediction in ONE launch
  yPar0 :&: adGrad :&: fdGrad :&: diags :&: predSeq <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \u y pInit ->
          let pInitRec = adUnpackVec ssmTemplate pInit
              yP0 = ssmForward u pInitRec
              adG = adPackVec @NParams (grad (ssmLoss u y) pInitRec)
              fdG = ssmFiniteDiffBatch (lit 1.0e-6) u y pInit
              ctx =
                forIx @SSMCtx $ \(IxPair (IxOrd r) i) ->
                  select (r .== 0) (u ! i) (y ! i)
              st0 =
                forIx @SSMState $ \(IxPair (IxOrd k) j) ->
                  select (k .== 0) (pInit ! j) 0.0
              (finSt, ds) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (ssmAdamStep (lit (ssmLearningRate cfg)))
                  ctx
                  st0
              finP = adUnpackVec ssmTemplate (forIx @ParamIx (\j -> finSt ! IxPair (IxConst 0) j))
              pSeq = ssmForward u finP
           in yP0 :&: adG :&: fdG :&: ds :&: pSeq
      )
      uVec
      yVec
      p0
  let ySeq0 = hostSequentialSSM uVec p0
      parVsSeqErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) yPar0 ySeq0)
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)
      finalMSE = VS.sum (VS.zipWith (\a b -> let d = a - b in d * d) predSeq yVec) / 128.0

  let trace =
        [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. ssmSteps cfg - 1]]
          ++ [(ssmSteps cfg, finalMSE, 0.0)]
      initMSE = case trace of
        ((_, l0, _) : _) -> l0
        [] -> finalMSE

  pure
    SSMResult
      { ssmParallelVsSeqErr = parVsSeqErr,
        ssmAdGradErr = adErr,
        ssmInitialMSE = initMSE,
        ssmFinalMSE = finalMSE,
        ssmTarget = yVec,
        ssmPredicted = predSeq,
        ssmTrace = trace
      }

runWith :: CommonOpts -> SSMConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runSSMParallelScan opts cfg
  writeCSV
    (outDir </> "ssm_training.csv")
    ["iter", "mse", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- ssmTrace res]
  let ts = [fromIntegral t :: Double | t <- [0 .. 127 :: Int]]
  writeCSV
    (outDir </> "ssm_response.csv")
    ["t", "target", "predicted"]
    [[fromIntegral t, ssmTarget res VS.! t, ssmPredicted res VS.! t] | t <- [0 .. 127]]
  writeLineSVGWith
    (outDir </> "ssm_response.svg")
    (defaultPlotConfig {plotTitle = "Parallel Selective SSM (koggeStoneAffineScan) Response Fit", plotXLabel = "t", plotYLabel = "Output"})
    [ ("Target Filter", "#2ca02c", zip ts (VS.toList (ssmTarget res))),
      ("Learned SSM", "#1f77b4", zip ts (VS.toList (ssmPredicted res)))
    ]
  putStrLn "=== Janus Example: Parallel Selective State-Space Model (koggeStoneAffineScan + AD) ==="
  printf "parallel_vs_sequential_err = %.3e\n" (ssmParallelVsSeqErr res)
  printf "ad_grad_rel_err = %.3e\n" (ssmAdGradErr res)
  printf "initial_mse = %.6f\n" (ssmInitialMSE res)
  printf "final_mse = %.6e\n" (ssmFinalMSE res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultSSMConfig
