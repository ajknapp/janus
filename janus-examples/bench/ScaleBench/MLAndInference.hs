{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ScaleBench.MLAndInference
  ( mlAndInferenceBenches,
  )
where

import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import GHC.TypeNats (KnownNat)
import Janus.Tensor
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adPackTab,
    adUnpackTab,
    checkpointScanIx,
    checkpointTab,
    ffmapDefault,
    ffoldMapDefault,
    forwardLaplacianTab,
    gftraverse,
    gfzipWith,
    grad,
    rematF,
    valueAndGrad,
  )
import ScaleBench.Common
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- 15. NN (3-Layer ReLU MLP + Softmax Cross-Entropy + HKD Reverse AD + Adam)
--------------------------------------------------------------------------------

type NNIn = 128

type NNHid = 512

type NNOut = 16

-- Total params = 512*128 + 512 + 512*512 + 512 + 16*512 + 16 = 336,912
type NNParamsN = 336912

type NNDataIx = IxDyn "NData"

type NNParamIx = IxFin NNParamsN

type NNState = IxProd (IxFin 3) NNParamIx

data DenseLayer a dIn dOut (f :: K.Type -> K.Type) = DenseLayer
  { dlW :: !(f (MatrixTab dOut dIn (Expr a))),
    dlB :: !(f (VectorTab dOut (Expr a)))
  }
  deriving stock (Generic)

instance FFunctor (DenseLayer a dIn dOut) where ffmap = ffmapDefault

instance FFoldable (DenseLayer a dIn dOut) where ffoldMap = ffoldMapDefault

instance FTraversable (DenseLayer a dIn dOut) where ftraverse = gftraverse

instance FZip (DenseLayer a dIn dOut) where fzipWith = gfzipWith

data MLPParams a (f :: K.Type -> K.Type) = MLPParams
  { mlpL1 :: !(DenseLayer a NNIn NNHid f),
    mlpL2 :: !(DenseLayer a NNHid NNHid f),
    mlpL3 :: !(DenseLayer a NNHid NNOut f)
  }
  deriving stock (Generic)

instance FFunctor (MLPParams a) where ffmap = ffmapDefault

instance FFoldable (MLPParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (MLPParams a) where ftraverse = gftraverse

instance FZip (MLPParams a) where fzipWith = gfzipWith

mlpTemplate :: (BenchFloat a) => MLPParams a ADVal
mlpTemplate =
  MLPParams
    { mlpL1 = DenseLayer (ADTab (forIx (const 0))) (ADTab (forIx (const 0))),
      mlpL2 = DenseLayer (ADTab (forIx (const 0))) (ADTab (forIx (const 0))),
      mlpL3 = DenseLayer (ADTab (forIx (const 0))) (ADTab (forIx (const 0)))
    }

nnKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
nnKernel nData _nSteps lrD =
  let invN = litF @a (1.0 / fromIntegral nData)
      -- Synthetic high-dim classification batch generated in-kernel
      xMat = letTab $ forIx @(IxProd NNDataIx (IxFin NNIn)) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        litF 0.5 * randNormal01T (lit 1501) (castT (i * lit 128 + j))
      yCls = letTab $ forIx @NNDataIx $ \(IxOrd i) ->
        let score = (xMat ! IxPair (IxOrd i) (IxConst 0)) + (xMat ! IxPair (IxOrd i) (IxConst 1))
            cls = remT (abs (i + fToI64 (floorT (litF 4.0 * score)))) (lit 16)
         in cls
      denseFwd ::
        forall dIn dOut.
        (KnownNat dIn, KnownNat dOut) =>
        DenseLayer a dIn dOut ADVal ->
        Tab (IxProd NNDataIx (IxFin dIn)) (Expr a) ->
        Tab (IxProd NNDataIx (IxFin dOut)) (Expr a)
      denseFwd (DenseLayer (ADTab w) (ADTab b)) h =
        let lin = matmul h (transposeTab w)
         in forIx (\(IxPair i j) -> (lin ! IxPair i j) + (b ! j))
      reluTab = fmap (maxE 0)
      mlpLoss params =
        let h1 = reluTab (denseFwd (mlpL1 params) xMat)
            h2 = reluTab (denseFwd (mlpL2 params) h1)
            logits = denseFwd (mlpL3 params) h2
            ceSum = sumIx @NNDataIx $ \i ->
              let lse = logSumExpIx @(IxFin NNOut) (\c -> logits ! IxPair i c)
                  tgt = yCls ! i
                  tgtLogit = logits ! IxPair i (IxOrd tgt)
               in lse - tgtLogit
         in ceSum * invN
      initP = forIx @NNParamIx $ \(IxOrd k) ->
        litF 0.04 * randNormal01T (lit 1502) (castT k)
      initSt = forIx @NNState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (initP ! j) 0
      stepFn t st =
        let p = adUnpackTab @NNParamIx @a mlpTemplate (forIx @NNParamIx (\j -> st ! IxPair (IxConst 0) j))
            m = adUnpackTab @NNParamIx @a mlpTemplate (forIx @NNParamIx (\j -> st ! IxPair (IxConst 1) j))
            v = adUnpackTab @NNParamIx @a mlpTemplate (forIx @NNParamIx (\j -> st ! IxPair (IxConst 2) j))
            (lv, g) = valueAndGrad mlpLoss p
            (p1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t p m v g
            pV = adPackTab @NNParamIx @a p1
            mV = adPackTab @NNParamIx @a m1
            vV = adPackTab @NNParamIx @a v1
            nextSt = forIx @NNState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (pV ! j) (select (ch .== 1) (mV ! j) (vV ! j))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @NNState @IxUnit stepFn initSt
      p0 = adUnpackTab @NNParamIx @a mlpTemplate initP
      pEnd = adUnpackTab @NNParamIx @a mlpTemplate (forIx @NNParamIx (\j -> finalSt ! IxPair (IxConst 0) j))
      loss0 = mlpLoss p0
      lossEnd = mlpLoss pEnd
      wNorm = adNormT @a pEnd
   in tabFromList @(IxFin 4) [loss0, lossEnd, wNorm, litF (fromIntegral nData)]

nnBench :: BenchSpec
nnBench =
  let nData = 4096
      steps = 80
      -- Forward GEMMs per step: 2 * NData * (128*512 + 512*512 + 512*16) = 2 * 4096 * 335,872 = 2.75e9 FLOPs
      -- Fwd + Bwd (dW + dX) = 3x forward GEMMs = 8.25e9 FLOPs/step
      fwdFlops = 2.0 * fromIntegral nData * (128.0 * 512.0 + 512.0 * 512.0 + 512.0 * 16.0)
      estFlops = fromIntegral steps * 3.0 * fwdFlops
      memElems = fromIntegral steps * (fromIntegral nData * 3000.0 + 336912.0 * 12.0)
      dEnv = bindDim "NData" nData (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "loss=%.4f->%.4f |W|=%.2f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "nn",
          bsGroup = "ml-inference",
          bsDomain = "Deep Learning (3-Layer ReLU MLP + Adam)",
          bsFeatures = "BLIS/CUDA GEMM, HKD FTraversable reverse AD, logSumExpIx, adAdamUpdate, iterateSteps",
          bsScaleDesc = printf "N=%d, 128->512->512->16 MLP, %d Adam steps" nData steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "nn" env dEnv emptyHostInputs (nnKernel @Double nData steps 1.0e-3) chk,
          bsRunF32 = \env -> runTabBench "nn" env dEnv emptyHostInputs (nnKernel @Float nData steps 1.0e-3) chk
        }

--------------------------------------------------------------------------------
-- 16. NeuralQuantumState (2D Anharmonic VMC via Single-Pass Forward Laplacian)
--------------------------------------------------------------------------------

type NQSHid = 32

-- 1 (alphaRaw) + 32*2 (W1) + 32 (b1) + 32 (W2) = 129 params
type NQSParamsN = 129

type NQSSampIx = IxDyn "NSamp"

type NQSParamIx = IxFin NQSParamsN

type NQSState = IxProd (IxFin 3) NQSParamIx

data NQSParams a (f :: K.Type -> K.Type) = NQSParams
  { nqsAlphaRaw :: !(f (Expr a)),
    nqsW1 :: !(f (MatrixTab NQSHid 2 (Expr a))),
    nqsB1 :: !(f (VectorTab NQSHid (Expr a))),
    nqsW2 :: !(f (VectorTab NQSHid (Expr a)))
  }
  deriving stock (Generic)

instance FFunctor (NQSParams a) where ffmap = ffmapDefault

instance FFoldable (NQSParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (NQSParams a) where ftraverse = gftraverse

instance FZip (NQSParams a) where fzipWith = gfzipWith

nqsTemplate :: (BenchFloat a) => NQSParams a ADVal
nqsTemplate =
  NQSParams
    { nqsAlphaRaw = ADExpr 0,
      nqsW1 = ADTab (forIx (const 0)),
      nqsB1 = ADTab (forIx (const 0)),
      nqsW2 = ADTab (forIx (const 0))
    }

nqsKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
nqsKernel nSamp _nSteps lamD lrD =
  let lam = litF @a lamD
      propSig = litF @a 0.9
      inv2Sig2 = litF @a (1.0 / (2.0 * 0.9 * 0.9))
      pts = letTab $ forIx @(IxProd NQSSampIx (IxFin 2)) $ \(IxPair (IxOrd i) (IxOrd d)) ->
        propSig * randNormal01T (lit 1601) (castT (2 * i + d))
      logQ = letTab $ forIx @NQSSampIx $ \i ->
        let x = pts ! IxPair i (IxConst 0)
            y = pts ! IxPair i (IxConst 1)
         in negate ((x * x + y * y) * inv2Sig2)
      logPsiBatch (NQSParams (ADExpr alphaRaw) (ADTab w1) (ADTab b1) (ADTab w2)) delta =
        let dx = delta ! IxConst 0
            dy = delta ! IxConst 1
            alpha = litF 0.1 + log1pT (exp (clampE (litF (-10.0)) (litF 10.0) alphaRaw))
            feats :: Tab (IxProd NQSSampIx (IxFin 2)) (Expr a)
            feats = forIx $ \(IxPair i (IxOrd k)) ->
              let x = (pts ! IxPair i (IxConst 0)) + dx
                  y = (pts ! IxPair i (IxConst 1)) + dy
               in select (k .== 0) x y
            onesS :: Tab NQSSampIx (Expr a)
            onesS = forIx @NQSSampIx (const 1)
            lin1 :: Tab (IxProd NQSSampIx (IxFin NQSHid)) (Expr a)
            lin1 = contract $ \(i :: Axis NQSSampIx) (h :: Axis (IxFin NQSHid)) ->
              sumOver $ \(k :: Axis (IxFin 2)) -> ind2 feats i k .* ind w1 h k
            b1Mat :: Tab (IxProd NQSSampIx (IxFin NQSHid)) (Expr a)
            b1Mat = contract $ \(i :: Axis NQSSampIx) (h :: Axis (IxFin NQSHid)) ->
              ind onesS i .* ind b1 h
            hid :: Tab (IxProd NQSSampIx (IxFin NQSHid)) (Expr a)
            hid = letTab $ forIx $ \ih -> tanh ((lin1 ! ih) + (b1Mat ! ih))
            mlpCorr = contract $ \i -> sumOver $ \h -> ind hid i h .* ind w2 h
         in forIx @NQSSampIx $ \i ->
              let x = (pts ! IxPair i (IxConst 0)) + dx
                  y = (pts ! IxPair i (IxConst 1)) + dy
               in negate (alpha * (x * x + y * y)) + litF 0.15 * (mlpCorr ! i)
      vmcEnergy params =
        let (logPsiV, gradMat, lapV) = forwardLaplacianTab (logPsiBatch params) (tabFromList @(IxFin 2) [0, 0])
            logW = letTab $ forIx @NQSSampIx (\i -> litF 2.0 * (logPsiV ! i) - (logQ ! i))
            logZTab = letTab (contractWith @LogSR $ sumOver $ \i -> ind logW i)
            lseW = logZTab ! IxUnit
            ws = letTab $ forIx @NQSSampIx (\i -> exp ((logW ! i) - lseW))
            eLoc = letTab $ forIx @NQSSampIx $ \i ->
              let x = pts ! IxPair i (IxConst 0)
                  y = pts ! IxPair i (IxConst 1)
                  gx = gradMat ! IxPair (IxConst 0) i
                  gy = gradMat ! IxPair (IxConst 1) i
                  tLoc = litF (-0.5) * ((lapV ! i) + gx * gx + gy * gy)
                  vLoc = litF 0.5 * (x * x + y * y) + lam * (x * x * x * x + y * y * y * y)
               in tLoc + vLoc
         in dot ws eLoc
      initP = forIx @NQSParamIx $ \(IxOrd k) ->
        select (k .== 0) (litF (-0.5)) (litF 0.08 * randNormal01T (lit 1602) (castT k))
      initSt = forIx @NQSState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (initP ! j) 0
      stepFn t st =
        let p = adUnpackTab @NQSParamIx @a nqsTemplate (forIx @NQSParamIx (\j -> st ! IxPair (IxConst 0) j))
            m = adUnpackTab @NQSParamIx @a nqsTemplate (forIx @NQSParamIx (\j -> st ! IxPair (IxConst 1) j))
            v = adUnpackTab @NQSParamIx @a nqsTemplate (forIx @NQSParamIx (\j -> st ! IxPair (IxConst 2) j))
            (ev, g) = valueAndGrad vmcEnergy p
            (p1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t p m v g
            pV = adPackTab @NQSParamIx @a p1
            mV = adPackTab @NQSParamIx @a m1
            vV = adPackTab @NQSParamIx @a v1
            nextSt = forIx @NQSState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (pV ! j) (select (ch .== 1) (mV ! j) (vV ! j))
         in concatTab nextSt (forIx @IxUnit (const ev))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @NQSState @IxUnit stepFn initSt
      e0 = vmcEnergy (adUnpackTab @NQSParamIx @a nqsTemplate initP)
      pEnd = adUnpackTab @NQSParamIx @a nqsTemplate (forIx @NQSParamIx (\j -> finalSt ! IxPair (IxConst 0) j))
      eEnd = vmcEnergy pEnd
   in tabFromList @(IxFin 4) [e0, eEnd, adNormT @a pEnd, litF (fromIntegral nSamp)]

nqsBench :: BenchSpec
nqsBench =
  let nSamp = 65536
      steps = 60
      -- Forward Laplacian over 32-hidden-unit tanh MLP: ~32 * 25 FLOPs fwd + 3x rev AD = ~2400 FLOPs/sample
      estFlops = fromIntegral steps * fromIntegral nSamp * 2400.0
      memElems = fromIntegral steps * fromIntegral nSamp * 64.0
      dEnv = bindDim "NSamp" nSamp (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "E_VMC=%.4f->%.4f |theta|=%.3f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "neural-quantum-state",
          bsGroup = "ml-inference",
          bsDomain = "Quantum Chemistry VMC (Forward Laplacian)",
          bsFeatures = "forwardLaplacianTab, reverse-over-Laplacian AD, logSumExpIx, log1pT, HKD AD",
          bsScaleDesc = printf "NSamp=%d, NHid=32 MLP, %d Adam VMC steps" nSamp steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "neural-quantum-state" env dEnv emptyHostInputs (nqsKernel @Double nSamp steps 0.2 0.03) chk,
          bsRunF32 = \env -> runTabBench "neural-quantum-state" env dEnv emptyHostInputs (nqsKernel @Float nSamp steps 0.2 0.03) chk
        }

--------------------------------------------------------------------------------
-- 17. CheckpointedRNN (Batched O(sqrt T) Scan Checkpointing + rematF + Checkmate)
--------------------------------------------------------------------------------

type RNNSeqIx = IxDyn "Seq"

type RNNParamIx = IxFin 8

type RNNState = IxProd (IxFin 3) RNNParamIx

data RNNInputParams a (f :: K.Type -> K.Type) = RNNInputParams
  { ripBIn :: !(f (Expr a)),
    ripBQuad :: !(f (Expr a)),
    ripBiasH :: !(f (Expr a)),
    ripGain :: !(f (Expr a))
  }
  deriving stock (Generic)

instance FFunctor (RNNInputParams a) where ffmap = ffmapDefault

instance FFoldable (RNNInputParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (RNNInputParams a) where ftraverse = gftraverse

instance FZip (RNNInputParams a) where fzipWith = gfzipWith

data RNNReadoutParams a (f :: K.Type -> K.Type) = RNNReadoutParams
  { rrpW1 :: !(f (Expr a)),
    rrpW2 :: !(f (Expr a)),
    rrpWRes :: !(f (Expr a)),
    rrpBOut :: !(f (Expr a))
  }
  deriving stock (Generic)

instance FFunctor (RNNReadoutParams a) where ffmap = ffmapDefault

instance FFoldable (RNNReadoutParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (RNNReadoutParams a) where ftraverse = gftraverse

instance FZip (RNNReadoutParams a) where fzipWith = gfzipWith

data RNNParams a (f :: K.Type -> K.Type) = RNNParams
  { rpInput :: !(RNNInputParams a f),
    rpReadout :: !(RNNReadoutParams a f)
  }
  deriving stock (Generic)

instance FFunctor (RNNParams a) where ffmap = ffmapDefault

instance FFoldable (RNNParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (RNNParams a) where ftraverse = gftraverse

instance FZip (RNNParams a) where fzipWith = gfzipWith

rnnTemplate :: (BenchFloat a) => RNNParams a ADVal
rnnTemplate =
  RNNParams
    (RNNInputParams (ADExpr 0) (ADExpr 0) (ADExpr 0) (ADExpr 0))
    (RNNReadoutParams (ADExpr 0) (ADExpr 0) (ADExpr 0) (ADExpr 0))

checkpointedRNNKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
checkpointedRNNKernel seqLen stride _nSteps lrD =
  let invT = litF @a (1.0 / fromIntegral seqLen)
      uSeq = letTab $ forIx @RNNSeqIx $ \(IxOrd t) ->
        let ph = litF 0.04 * i64ToF t
         in sin ph + litF 0.4 * cos (litF 1.7 * ph)
      ySeq = letTab $ forIx @RNNSeqIx $ \t ->
        let u = uSeq ! t
         in litF 0.8 * tanh (litF 0.9 * u) + litF 0.2 * u
      rnnCell hPrev zCur = litF 0.65 * hPrev + litF 0.35 * tanh (litF 0.75 * hPrev + zCur)
      readoutLayer (RNNReadoutParams (ADExpr w1) (ADExpr w2) (ADExpr wRes) (ADExpr bOut)) hs =
        forIx @RNNSeqIx $ \t ->
          let h = hs ! t
              nl = tanh (w1 * h + litF 0.3 * h * h)
           in w2 * nl + wRes * h + bOut
      rnnLossCkpt params =
        let RNNInputParams (ADExpr bIn) (ADExpr bQuad) (ADExpr biasH) (ADExpr gGain) = rpInput params
            zSeq = checkpointTab $ forIx @RNNSeqIx $ \t ->
              let u = uSeq ! t
               in gGain * tanh (bIn * u + bQuad * u * u + biasH)
            hs = checkpointTab (checkpointScanIx stride 0 zSeq rnnCell)
            preds = rematF "bench_rnn_readout" (uncurry readoutLayer) (rpReadout params, hs)
         in sumIx @RNNSeqIx (\t -> let d = (preds ! t) - (ySeq ! t) in d * d) * invT
      initP = tabFromList @RNNParamIx (map litF [0.5, 0.1, 0.0, 0.9, 0.6, 0.8, 0.2, 0.0])
      initSt = forIx @RNNState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (initP ! j) 0
      stepFn t st =
        let p = adUnpackTab @RNNParamIx @a rnnTemplate (forIx @RNNParamIx (\j -> st ! IxPair (IxConst 0) j))
            m = adUnpackTab @RNNParamIx @a rnnTemplate (forIx @RNNParamIx (\j -> st ! IxPair (IxConst 1) j))
            v = adUnpackTab @RNNParamIx @a rnnTemplate (forIx @RNNParamIx (\j -> st ! IxPair (IxConst 2) j))
            (lv, g) = valueAndGrad rnnLossCkpt p
            (p1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t p m v g
            pV = adPackTab @RNNParamIx @a p1
            mV = adPackTab @RNNParamIx @a m1
            vV = adPackTab @RNNParamIx @a v1
            nextSt = forIx @RNNState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (pV ! j) (select (ch .== 1) (mV ! j) (vV ! j))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @RNNState @IxUnit stepFn initSt
      loss0 = rnnLossCkpt (adUnpackTab @RNNParamIx @a rnnTemplate initP)
      pEnd = adUnpackTab @RNNParamIx @a rnnTemplate (forIx @RNNParamIx (\j -> finalSt ! IxPair (IxConst 0) j))
      lossEnd = rnnLossCkpt pEnd
   in tabFromList @(IxFin 4) [loss0, lossEnd, adNormT @a pEnd, litF (fromIntegral seqLen)]

checkpointedRNNBench :: BenchSpec
checkpointedRNNBench =
  let seqLen = 262144
      stride = 512
      steps = 250
      estFlops = fromIntegral steps * fromIntegral seqLen * 120.0
      memElems = fromIntegral steps * fromIntegral seqLen * 10.0
      dEnv = bindDim "Seq" seqLen (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "MSE=%.4f->%.4f |theta|=%.3f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "checkpointed-rnn",
          bsGroup = "ml-inference",
          bsDomain = "Sequence AD (Checkpointed BPTT)",
          bsFeatures = "checkpointScanIx (O(sqrt T)), rematF, checkpointTab, HKD AD, iterateSteps",
          bsScaleDesc = printf "Seq=%d (stride=%d), %d Adam steps" seqLen stride steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "checkpointed-rnn" env dEnv emptyHostInputs (checkpointedRNNKernel @Double seqLen stride steps 0.05) chk,
          bsRunF32 = \env -> runTabBench "checkpointed-rnn" env dEnv emptyHostInputs (checkpointedRNNKernel @Float seqLen stride steps 0.05) chk
        }

--------------------------------------------------------------------------------
-- 18. BayesianVI (Full-Rank Cholesky ADVI on Gamma-Poisson with Special Math)
--------------------------------------------------------------------------------

type VIDim = 64

-- 64 (mu) + 64 (logDiag) + 64*64 (lower-tri L raw) = 4,224 params
type VIPhiN = 4224

type VIDimIx = IxFin VIDim

type VISampIx = IxDyn "NSamp"

type VIPhiIx = IxFin VIPhiN

type VIState = IxProd (IxFin 3) VIPhiIx

data VIParams a (f :: K.Type -> K.Type) = VIParams
  { viMu :: !(f (VectorTab VIDim (Expr a))),
    viLogDiag :: !(f (VectorTab VIDim (Expr a))),
    viOffMat :: !(f (MatrixTab VIDim VIDim (Expr a)))
  }
  deriving stock (Generic)

instance FFunctor (VIParams a) where ffmap = ffmapDefault

instance FFoldable (VIParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (VIParams a) where ftraverse = gftraverse

instance FZip (VIParams a) where fzipWith = gfzipWith

viTemplate :: (BenchFloat a) => VIParams a ADVal
viTemplate =
  VIParams
    (ADTab (forIx (const 0)))
    (ADTab (forIx (const 0)))
    (ADTab (forIx (const 0)))

bayesianVIKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
bayesianVIKernel nSamp _nSteps lrD =
  let invS = litF @a (1.0 / fromIntegral nSamp)
      priorA = litF @a 2.0
      priorB = litF @a 1.0
      yObs = letTab $ forIx @VIDimIx (\(IxOrd j) -> litF 3.0 + litF 0.5 * i64ToF (remT j 16))
      nExp = letTab $ forIx @VIDimIx (\(IxOrd j) -> litF 1.5 + litF 0.25 * i64ToF (remT j 8))
      epsMat = letTab $ forIx @(IxProd VISampIx VIDimIx) $ \(IxPair (IxOrd s) (IxOrd j)) ->
        randNormal01T (lit 1801) (castT (s * lit 64 + j))
      negELBO (VIParams (ADTab mu) (ADTab logD) (ADTab offRaw)) =
        let lMat = forIx @(IxProd VIDimIx VIDimIx) $ \(IxPair r c) ->
              select (ixOrd r .== ixOrd c) (exp (clampE (litF (-4.0)) (litF 2.0) (logD ! r))) (select (ixOrd r .> ixOrd c) (offRaw ! IxPair r c) 0)
            -- Z = mu + eps * L^T via BLIS/CUDA GEMM!
            epsLT = matmul epsMat (transposeTab lMat)
            zMat = forIx @(IxProd VISampIx VIDimIx) (\(IxPair s j) -> (mu ! j) + (epsLT ! IxPair s j))
            logJointSum = sumIx @(IxProd VISampIx VIDimIx) $ \(IxPair s j) ->
              let z = clampE (litF (-8.0)) (litF 8.0) (zMat ! IxPair s j)
                  y = yObs ! j
                  n = nExp ! j
                  lam = exp z
               in (priorA + y) * z - (priorB + n) * lam - lgammaT (y + 1) + priorA * log priorB - lgammaT priorA
            entropy = sumIx @VIDimIx (\j -> clampE (litF (-4.0)) (litF 2.0) (logD ! j)) + litF (0.5 * 64.0 * (1.0 + log (2.0 * pi)))
         in negate (logJointSum * invS + entropy)
      initP = forIx @VIPhiIx $ \(IxOrd k) ->
        select (k .< 64) (litF 0.5) (select (k .< 128) (litF (-1.0)) 0)
      initSt = forIx @VIState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (initP ! j) 0
      stepFn t st =
        let p = adUnpackTab @VIPhiIx @a viTemplate (forIx @VIPhiIx (\j -> st ! IxPair (IxConst 0) j))
            m = adUnpackTab @VIPhiIx @a viTemplate (forIx @VIPhiIx (\j -> st ! IxPair (IxConst 1) j))
            v = adUnpackTab @VIPhiIx @a viTemplate (forIx @VIPhiIx (\j -> st ! IxPair (IxConst 2) j))
            (lv, g) = valueAndGrad negELBO p
            (p1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t p m v g
            pV = adPackTab @VIPhiIx @a p1
            mV = adPackTab @VIPhiIx @a m1
            vV = adPackTab @VIPhiIx @a v1
            nextSt = forIx @VIState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (pV ! j) (select (ch .== 1) (mV ! j) (vV ! j))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @VIState @IxUnit stepFn initSt
      elbo0 = negate (negELBO (adUnpackTab @VIPhiIx @a viTemplate initP))
      pEnd = adUnpackTab @VIPhiIx @a viTemplate (forIx @VIPhiIx (\j -> finalSt ! IxPair (IxConst 0) j))
      elboEnd = negate (negELBO pEnd)
      -- Exact conjugate posterior mean check using digammaT / trigammaT
      VIParams (ADTab muEnd) (ADTab logDEnd) _ = pEnd
      meanErr = sqrt (sumIx @VIDimIx (\j -> let exact = digammaT (priorA + (yObs ! j)) - log (priorB + (nExp ! j)); d = (muEnd ! j) - exact in d * d) / litF 64.0)
      varErr = sqrt (sumIx @VIDimIx (\j -> let exactV = trigammaT (priorA + (yObs ! j)); d = exp (litF 2.0 * (logDEnd ! j)) - exactV in d * d) / litF 64.0)
   in tabFromList @(IxFin 4) [elbo0, elboEnd, meanErr, varErr]

bayesianVIBench :: BenchSpec
bayesianVIBench =
  let nSamp = 32768
      steps = 160
      dD = 64.0 :: Double
      sD = fromIntegral nSamp :: Double
      -- Per step: matmul [S, D] x [D, D] (2*S*D^2) + lgamma/exp (30*S*D), x3 for fwd+bwd AD
      estFlops = fromIntegral steps * 3.0 * (2.0 * sD * dD * dD + 30.0 * sD * dD)
      memElems = fromIntegral steps * 12.0 * (sD * dD + dD * dD)
      dEnv = bindDim "NSamp" nSamp (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "ELBO=%.1f->%.1f meanErr=%.4f varErr=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "bayesian-vi",
          bsGroup = "ml-inference",
          bsDomain = "Variational Inference (Full-Rank Cholesky ADVI)",
          bsFeatures = "lgammaT, digammaT, trigammaT, PRNG, matmul, HKD valueAndGrad, iterateSteps",
          bsScaleDesc = printf "D=64 full-rank Cholesky, S=%d MC draws, %d Adam steps" nSamp steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "bayesian-vi" env dEnv emptyHostInputs (bayesianVIKernel @Double nSamp steps 0.05) chk,
          bsRunF32 = \env -> runTabBench "bayesian-vi" env dEnv emptyHostInputs (bayesianVIKernel @Float nSamp steps 0.05) chk
        }

--------------------------------------------------------------------------------
-- 19. MCMC (Batched Parallel HMC Chains with Reverse-Mode AD Leapfrog)
--------------------------------------------------------------------------------

type MCMCChainIx = IxDyn "Chains"

type MCMCDim = 16

type MCMCDimIx = IxFin MCMCDim

type MCMCState = IxProd MCMCChainIx (IxFin 19) -- 16 coords + sumQ0 + sumQ0Sq + accCnt

type MCMCLeapState = IxProd (IxFin 2) (IxProd MCMCChainIx MCMCDimIx) -- (qProp, pProp)

mcmcKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
mcmcKernel nChains nSamples _nLeapfrog dtD =
  let dt = litF @a dtD
      halfDt = litF @a (0.5 * dtD)
      chainU qMat c =
        sumIx @MCMCDimIx $ \(IxOrd i) ->
          let mu = litF 1.5 + litF 0.1 * i64ToF i
              prec = litF 1.0 + litF 0.5 * i64ToF i
              d = (qMat ! IxPair c (IxOrd i)) - mu
              nextI = select (i .< 15) (i + 1) 0
              dNext = (qMat ! IxPair c (IxOrd nextI)) - (litF 1.5 + litF 0.1 * i64ToF nextI)
           in litF 0.5 * prec * d * d + litF 0.15 * d * dNext + litF 0.02 * d * d * d * d
      totalU qMat = sumIx @MCMCChainIx (chainU qMat)
      gradTotalU = grad totalU
      initSt = forIx @MCMCState $ \(IxPair (IxOrd c) (IxOrd slot)) ->
        select (slot .< 16) (litF 1.5 + litF 0.3 * randNormal01T (lit 1901) (castT (c * lit 16 + slot))) 0
      packQP qM pM = forIx @MCMCLeapState $ \(IxPair (IxOrd ch) cd) ->
        select (ch .== 0) (qM ! cd) (pM ! cd)
      sampleStep sIdx st =
        let q0 = letTab $ forIx @(IxProd MCMCChainIx MCMCDimIx) (\(IxPair c (IxOrd d)) -> st ! IxPair c (IxOrd d))
            p0 = letTab $ forIx @(IxProd MCMCChainIx MCMCDimIx) $ \(IxPair c (IxOrd d)) ->
              let kS = randSplitKey (lit 1902) (castT (ixOrd c * lit (fromIntegral nSamples) + sIdx))
               in randNormal01T kS (castT d)
            h0 = letTab $ forIx @MCMCChainIx $ \c ->
              chainU q0 c + litF 0.5 * sumIx @MCMCDimIx (\d -> let pv = p0 ! IxPair c d in pv * pv)
            g0 = letTab (gradTotalU q0)
            pHalf0 = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> (p0 ! cd) - halfDt * (g0 ! cd))
            leapStep _ lpSt =
              let qC = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> lpSt ! IxPair (IxConst 0) cd)
                  pC = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> lpSt ! IxPair (IxConst 1) cd)
                  qN = letTab (forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> (qC ! cd) + dt * (pC ! cd)))
                  gN = letTab (gradTotalU qN)
                  pN = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> (pC ! cd) - dt * (gN ! cd))
               in concatTab (packQP qN pN) (forIx @IxUnit (const 0))
            (lpEnd, _) = iterateSteps @(IxDyn "Leap") @MCMCLeapState @IxUnit leapStep (packQP q0 pHalf0)
            qPre = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> lpEnd ! IxPair (IxConst 0) cd)
            pPre = forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> lpEnd ! IxPair (IxConst 1) cd)
            qProp = letTab (forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> (qPre ! cd) + dt * (pPre ! cd)))
            gEnd = letTab (gradTotalU qProp)
            pProp = letTab (forIx @(IxProd MCMCChainIx MCMCDimIx) (\cd -> (pPre ! cd) - halfDt * (gEnd ! cd)))
            accTab = letTab $ forIx @MCMCChainIx $ \c ->
              let u1 = chainU qProp c
                  k1 = litF 0.5 * sumIx @MCMCDimIx (\d -> let pv = pProp ! IxPair c d in pv * pv)
                  kS = randSplitKey (lit 1902) (castT (ixOrd c * lit (fromIntegral nSamples) + sIdx))
                  uRand = maxE epsClamp (randUniform01T kS (lit 99))
               in log uRand .< ((h0 ! c) - (u1 + k1))
            qNext = letTab $ forIx @(IxProd MCMCChainIx MCMCDimIx) $ \cd@(IxPair c _) ->
              select (accTab ! c) (qProp ! cd) (q0 ! cd)
            nextSt = forIx @MCMCState $ \(IxPair c (IxOrd slot)) ->
              let x0 = qNext ! IxPair c (IxConst 0)
                  accV = select (accTab ! c) (1 :: Expr a) 0
               in select
                    (slot .< 16)
                    (qNext ! IxPair c (IxOrd (select (slot .< 16) slot 0)))
                    ( select
                        (slot .== 16)
                        ((st ! IxPair c (IxConst 16)) + x0)
                        ( select
                            (slot .== 17)
                            ((st ! IxPair c (IxConst 17)) + x0 * x0)
                            ((st ! IxPair c (IxConst 18)) + accV)
                        )
                    )
         in concatTab nextSt (forIx @IxUnit (const 0))
      (endSt, _) = iterateSteps @(IxDyn "Samples") @MCMCState @IxUnit sampleStep initSt
      invCN = litF @a (1.0 / fromIntegral (nChains * nSamples))
      meanX0 = sumIx @MCMCChainIx (\c -> endSt ! IxPair c (IxConst 16)) * invCN
      meanX0Sq = sumIx @MCMCChainIx (\c -> endSt ! IxPair c (IxConst 17)) * invCN
      accRate = sumIx @MCMCChainIx (\c -> endSt ! IxPair c (IxConst 18)) * invCN
      varX0 = meanX0Sq - meanX0 * meanX0
   in tabFromList @(IxFin 4) [meanX0, varX0, accRate, litF (fromIntegral (nChains * nSamples))]

mcmcBench :: BenchSpec
mcmcBench =
  let nChains = 4096
      nSamples = 2500
      nLeap = 8
      estFlops = fromIntegral (nChains * nSamples) * (fromIntegral nLeap * 16.0 * 25.0 + 300.0)
      memElems = fromIntegral (nChains * nSamples) * (fromIntegral nLeap * 64.0 + 40.0)
      dEnv = bindDim "Chains" nChains (bindDim "Samples" nSamples (bindDim "Leap" (nLeap - 1) emptyDimEnv))
      chk v =
        printf "mean0=%.4f var0=%.4f accept=%.3f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "mcmc",
          bsGroup = "ml-inference",
          bsDomain = "Bayesian Sampling (Batched HMC + AD)",
          bsFeatures = "Nested iterateSteps, batched reverse-mode AD leapfrog grad, PRNG",
          bsScaleDesc = printf "%d parallel HMC chains x %d samples, D=16, %d leapfrog steps" nChains nSamples nLeap,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "mcmc" env dEnv emptyHostInputs (mcmcKernel @Double nChains nSamples nLeap 0.08) chk,
          bsRunF32 = \env -> runTabBench "mcmc" env dEnv emptyHostInputs (mcmcKernel @Float nChains nSamples nLeap 0.08) chk
        }

--------------------------------------------------------------------------------
-- 20. Pi (Large-Scale Monte Carlo Integration & Hierarchical 2D Reduction)
--------------------------------------------------------------------------------

type PiBlkIx = IxDyn "Blocks"

type PiChkIx = IxDyn "Chunk"

piKernel :: forall a. (BenchFloat a) => Int -> Int -> Tab (IxFin 4) (Expr a)
piKernel nBlocks chunkSz =
  let kX = randSplitKey (lit 2026) (lit 1)
      kY = randSplitKey (lit 2026) (lit 2)
      kI = randSplitKey (lit 2026) (lit 3)
      chunkE = lit (fromIntegral chunkSz :: Int64)
      invChunk = litF @a (4.0 / fromIntegral chunkSz)
      invBlocks = litF @a (1.0 / fromIntegral nBlocks)
      -- Two-level hierarchical reduction prevents Float32 mantissa saturation (>2^24) on 4-core CPU!
      blkDart = forIx @PiBlkIx $ \(IxOrd b) ->
        sumIx @PiChkIx
          ( \(IxOrd c) ->
              let idx = castT (b * chunkE + c)
                  x = randUniform01T @a kX idx
                  y = randUniform01T @a kY idx
               in select (x * x + y * y .< 1) 1 0
          )
          * invChunk
      blkInt = forIx @PiBlkIx $ \(IxOrd b) ->
        sumIx @PiChkIx
          ( \(IxOrd c) ->
              let idx = castT (b * chunkE + c)
                  x = randUniform01T @a kI idx
               in sqrt (maxE 0 (1 - x * x))
          )
          * invChunk
      piDart = sumIx @PiBlkIx (\b -> blkDart ! b) * invBlocks
      piInt = sumIx @PiBlkIx (\b -> blkInt ! b) * invBlocks
   in tabFromList @(IxFin 4) [piDart, piInt, abs (piDart - litF pi), abs (piInt - litF pi)]

piBench :: BenchSpec
piBench =
  let nBlocks = 49152
      chunkSz = 65536 -- 49152 * 65536 = 3,221,225,472 (~3.22B samples)
      nSamp = fromIntegral nBlocks * fromIntegral chunkSz :: Double
      estFlops = nSamp * 50.0
      memElems = fromIntegral nBlocks * 4.0
      dEnv = bindDim "Blocks" nBlocks (bindDim "Chunk" chunkSz emptyDimEnv)
      chk v =
        printf "piDart=%.6f piInt=%.6f err=%.2e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "pi",
          bsGroup = "ml-inference",
          bsDomain = "Monte Carlo Integration (PRNG + Reduction)",
          bsFeatures = "Native F32/F64 counter-based PRNG, hierarchical 2D sumIx reduction, sqrt",
          bsScaleDesc = printf "N=%.2fB samples (%dx%d hierarchical)" (nSamp * 1.0e-9) nBlocks chunkSz,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "pi" env dEnv emptyHostInputs (piKernel @Double nBlocks chunkSz) chk,
          bsRunF32 = \env -> runTabBench "pi" env dEnv emptyHostInputs (piKernel @Float nBlocks chunkSz) chk
        }

--------------------------------------------------------------------------------
-- 21. HistogramKDE (Parallel AccumM, scatterAdd, scatter MaxT & LogSR KDE AD)
--------------------------------------------------------------------------------

type HKPartIx = IxDyn "NPart"

type HKGridIx = IxProd (IxDyn "G") (IxDyn "G")

type HKKDEIx = IxDyn "NKDE"

histogramKDEKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
histogramKDEKernel nPart gridN nKDE _kdeSteps lrD =
  let gMax = litF @a (fromIntegral (gridN - 1))
      gMaxI = lit (fromIntegral (gridN - 1) :: Int64)
      kx = randSplitKey (lit 2101) (lit 11)
      ky = randSplitKey (lit 2101) (lit 23)
      kv = randSplitKey (lit 2101) (lit 37)
      xs = letTab $ forIx @HKPartIx $ \(IxOrd i) ->
        let mode = remT i 3
            cx = select (mode .== 0) (litF 0.28) (select (mode .== 1) (litF 0.72) (litF 0.50))
            sig = select (mode .== 0) (litF 0.085) (select (mode .== 1) (litF 0.075) (litF 0.090))
         in clampE (litF 0.02) (litF 0.98) (cx + sig * randNormal01T kx (castT i))
      ys = letTab $ forIx @HKPartIx $ \(IxOrd i) ->
        let mode = remT i 3
            cy = select (mode .== 0) (litF 0.34) (select (mode .== 1) (litF 0.38) (litF 0.74))
            sig = select (mode .== 0) (litF 0.085) (select (mode .== 1) (litF 0.075) (litF 0.090))
         in clampE (litF 0.02) (litF 0.98) (cy + sig * randNormal01T ky (castT i))
      spds = letTab $ forIx @HKPartIx $ \(IxOrd i) ->
        abs (1 + litF 0.4 * randNormal01T kv (castT i))
      -- 1. Bilinear CIC via parForAccum (AccumM)
      rhoAccum = runAccumAdd @HKGridIx @a $ \acc ->
        parForAccum @HKPartIx $ \p -> do
          let gx = (xs ! p) * gMax
              gy = (ys ! p) * gMax
              fx = floorT gx
              fy = floorT gy
              ix0 = fToI64 fx
              iy0 = fToI64 fy
              ix1 = select (ix0 .< gMaxI) (ix0 + 1) gMaxI
              iy1 = select (iy0 .< gMaxI) (iy0 + 1) gMaxI
              wx = gx - fx
              wy = gy - fy
          accumWrite acc (IxPair (IxOrd iy0) (IxOrd ix0)) (Sum ((1 - wx) * (1 - wy)))
          accumWrite acc (IxPair (IxOrd iy0) (IxOrd ix1)) (Sum (wx * (1 - wy)))
          accumWrite acc (IxPair (IxOrd iy1) (IxOrd ix0)) (Sum ((1 - wx) * wy))
          accumWrite acc (IxPair (IxOrd iy1) (IxOrd ix1)) (Sum (wx * wy))
      -- 2. Bilinear CIC via scatterAdd
      cornerIxs (IxPair p (IxOrd corner)) =
        let gx = (xs ! p) * gMax
            gy = (ys ! p) * gMax
            ix0 = fToI64 (floorT gx)
            iy0 = fToI64 (floorT gy)
            ix1 = select (ix0 .< gMaxI) (ix0 + 1) gMaxI
            iy1 = select (iy0 .< gMaxI) (iy0 + 1) gMaxI
            ixC = select (corner .== 0) ix0 (select (corner .== 1) ix1 (select (corner .== 2) ix0 ix1))
            iyC = select (corner .== 0) iy0 (select (corner .== 1) iy0 (select (corner .== 2) iy1 iy1))
         in IxPair (IxOrd iyC) (IxOrd ixC)
      cornerW (IxPair p (IxOrd corner)) =
        let gx = (xs ! p) * gMax
            gy = (ys ! p) * gMax
            wx = gx - floorT gx
            wy = gy - floorT gy
         in select (corner .== 0) ((1 - wx) * (1 - wy)) (select (corner .== 1) (wx * (1 - wy)) (select (corner .== 2) ((1 - wx) * wy) (wx * wy)))
      rhoScatter = scatterAdd @HKGridIx @(IxProd HKPartIx (IxFin 4)) cornerIxs cornerW
      -- 3. Commutative-monoid scatter with MaxT
      peakGrid = fmap getMaxT $ scatter @HKGridIx @HKPartIx (\p -> IxPair (IxOrd (fToI64 (floorT ((ys ! p) * gMax)))) (IxOrd (fToI64 (floorT ((xs ! p) * gMax))))) (\p -> MaxT (spds ! p))
      -- 4. Differentiable LOO KDE via LogSR contraction + GD
      distSq = letTab $ forIx @(IxProd HKKDEIx HKKDEIx) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        let dx = (xs ! IxOrd i) - (xs ! IxOrd j)
            dy = (ys ! IxOrd i) - (ys ! IxOrd j)
         in dx * dx + dy * dy
      kdeNLL logH =
        let h = exp logH
            inv2h2 = litF 0.5 / (h * h)
            logNorm = litF (log (fromIntegral (nKDE - 1) * 2.0 * pi)) + litF 2.0 * logH
            logK = forIx @(IxProd HKKDEIx HKKDEIx) $ \(IxPair i j) ->
              select (ixOrd i .== ixOrd j) logMinVal (negate (distSq ! IxPair i j) * inv2h2)
            lseV = contractWith @LogSR $ \i -> sumOver $ \j -> ind logK i j
            totalLL = sumIx @HKKDEIx (\i -> (lseV ! i) - logNorm)
         in negate (totalLL / litF (fromIntegral nKDE))
      gdStep _ st =
        let lh = st ! IxConst 0
            (nll, gLH) = valueAndGrad kdeNLL lh
            step = clampE (litF (-0.3)) (litF 0.3) (negate (litF lrD * gLH))
            lhNext = clampE (litF (-4.5)) 0 (lh + step)
         in concatTab (tabFromList @(IxFin 1) [lhNext]) (forIx @IxUnit (const nll))
      (stEnd, _) = iterateSteps @(IxDyn "Steps") @(IxFin 1) @IxUnit gdStep (tabFromList @(IxFin 1) [litF (log 0.28)])
      massErr = abs (sumIx @HKGridIx (\ij -> rhoAccum ! ij) - litF (fromIntegral nPart)) / litF (fromIntegral nPart)
      parErr = sqrt (sumIx @HKGridIx (\ij -> let d = (rhoAccum ! ij) - (rhoScatter ! ij) in d * d)) / litF (fromIntegral nPart)
      maxSpd = getMaxT (foldMapIx @HKGridIx (\ij -> MaxT (peakGrid ! ij)))
      optH = exp (stEnd ! IxConst 0)
   in tabFromList @(IxFin 4) [massErr, parErr, maxSpd, optH]

histogramKDEBench :: BenchSpec
histogramKDEBench =
  let nPart = 16000000
      gridN = 256
      nKDE = 6144
      steps = 25
      pD = fromIntegral nPart :: Double
      kD = fromIntegral nKDE :: Double
      -- PRNG sampling (3*30*NPart) + 2x CIC scatter (40*NPart) + MaxT scatter + 20x LogSR KDE fwd+bwd (3*12*NKDE^2)
      estFlops = pD * 140.0 + fromIntegral steps * 36.0 * kD * kD
      memElems = pD * 18.0 + fromIntegral steps * 6.0 * kD * kD
      dEnv = bindDim "NPart" nPart (bindDim "G" gridN (bindDim "NKDE" nKDE (bindDim "Steps" steps emptyDimEnv)))
      chk v =
        printf "massErr=%.2e accVsScat=%.2e maxSpd=%.3f optH=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "histogram-kde",
          bsGroup = "ml-inference",
          bsDomain = "Particle Physics & KDE (Scatters + AccumM)",
          bsFeatures = "AccumM parForAccum, scatterAdd, scatter MaxT, PRNG, LogSR KDE + AD",
          bsScaleDesc = printf "NPart=%dM, Grid=%dx%d, NKDE=%d (%d GD steps)" (nPart `div` 1000000) gridN gridN nKDE steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Atomic/Scatter",
          bsRunF64 = \env -> runTabBench "histogram-kde" env dEnv emptyHostInputs (histogramKDEKernel @Double nPart gridN nKDE steps 0.15) chk,
          bsRunF32 = \env -> runTabBench "histogram-kde" env dEnv emptyHostInputs (histogramKDEKernel @Float nPart gridN nKDE steps 0.15) chk
        }

--------------------------------------------------------------------------------
-- Exported Group 3 List
--------------------------------------------------------------------------------

mlAndInferenceBenches :: [BenchSpec]
mlAndInferenceBenches =
  [ nnBench,
    nqsBench,
    checkpointedRNNBench,
    bayesianVIBench,
    mcmcBench,
    piBench,
    histogramKDEBench
  ]
