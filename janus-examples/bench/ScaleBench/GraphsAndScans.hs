{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module ScaleBench.GraphsAndScans
  ( graphsAndScansBenches,
  )
where

import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Tensor
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    valueAndGrad,
  )
import ScaleBench.Common
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- 22. GraphPaths (4 Semiring Contractions: TropicalMin, MaxMin, Boolean, Standard Int64)
--------------------------------------------------------------------------------

type VMat a = Tab (IxProd (IxDyn "V") (IxDyn "V")) (Expr a)

graphPathsKernel ::
  forall a.
  (BenchFloat a, TensorSemiring MaxMinSR a) =>
  Int ->
  Int ->
  Tab (IxFin 4) (Expr a)
graphPathsKernel nV nSquareSteps =
  let -- In-kernel sparse directed weighted graph generation
      posInf = litF @a (1.0e30)
      negInf = litF @a (-1.0e30)
      pEdge = litF @a 0.16
      uMat = letTab $ forIx @(IxProd (IxDyn "V") (IxDyn "V")) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        randUniform01T @a (lit 2201) (castT (i * lit (fromIntegral nV) + j))
      wRaw = letTab $ forIx @(IxProd (IxDyn "V") (IxDyn "V")) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        litF 1.0 + litF 9.0 * randUniform01T @a (lit 2202) (castT (i * lit (fromIntegral nV) + j))
      hasEdge i j = (i ./= j) .&& ((uMat ! IxPair (IxOrd i) (IxOrd j)) .< pEdge)
      weights :: VMat a
      weights = letTab $ forIx $ \(IxPair (IxOrd i) (IxOrd j)) ->
        select (i .== j) 0 (select (hasEdge i j) (wRaw ! IxPair (IxOrd i) (IxOrd j)) posInf)
      caps :: VMat a
      caps = letTab $ forIx $ \(IxPair (IxOrd i) (IxOrd j)) ->
        select (i .== j) posInf (select (hasEdge i j) (wRaw ! IxPair (IxOrd i) (IxOrd j)) negInf)
      adjBool :: VMat Bool
      adjBool = letTab $ forIx $ \(IxPair (IxOrd i) (IxOrd j)) ->
        (i .== j) .|| hasEdge i j
      adjI64 :: VMat Int64
      adjI64 = letTab $ forIx $ \(IxPair (IxOrd i) (IxOrd j)) ->
        select (hasEdge i j) 1 0
      srSquare ::
        forall sr s.
        (TensorSemiring sr s) =>
        Int ->
        VMat s ->
        VMat s
      srSquare 0 m = m
      srSquare k m =
        let m2 = letTab (contract2 @sr m m)
         in srSquare @sr (k - 1) m2
      -- 1. TropicalMinSR (min, +) APSP via repeated squaring
      apsp = srSquare @TropicalMinSR nSquareSteps weights
      -- 2. Built-in SIMD-accelerated MaxMinSR (max, min) max-capacity paths
      widest = srSquare @MaxMinSR nSquareSteps caps
      -- 3. BooleanSR (||, &&) transitive closure
      reach = srSquare @BooleanSR nSquareSteps adjBool
      -- 4. StandardSR @Int64 exact 3-hop walk counting via contract3
      walks3 = contract3 @StandardSR adjI64 adjI64 adjI64
      -- Summaries
      meanDist = sumIx @(IxProd (IxDyn "V") (IxDyn "V")) (\ij -> let d = apsp ! ij in select (d .< litF 1.0e20) d 0) / litF (fromIntegral (nV * nV))
      meanWidest = sumIx @(IxProd (IxDyn "V") (IxDyn "V")) (\ij -> let c = widest ! ij in select (c .> litF (-1.0e20) .&& c .< litF 1.0e20) c 0) / litF (fromIntegral (nV * nV))
      reachFrac = sumIx @(IxProd (IxDyn "V") (IxDyn "V")) (\ij -> select (reach ! ij) (1 :: Expr a) 0) / litF (fromIntegral (nV * nV))
      totalWalks = i64ToF (sumIx @(IxProd (IxDyn "V") (IxDyn "V")) (\ij -> walks3 ! ij))
   in tabFromList @(IxFin 4) [meanDist, meanWidest, reachFrac, totalWalks]

graphPathsBench :: BenchSpec
graphPathsBench =
  let nV = 1024
      sqSteps = 10 -- 2^10 = 1024 >= nV
      vD = fromIntegral nV :: Double
      -- 9 TropicalMin + 9 WidestPath + 9 Boolean + 2 Standard Int64 (contract3) = 29 matrix multiplications of size V^3
      estFlops = 29.0 * 2.0 * vD * vD * vD
      memElems = 29.0 * 3.0 * vD * vD
      dEnv = bindDim "V" nV emptyDimEnv
      chk v =
        printf "meanDist=%.3f meanWidest=%.3f reach=%.3f walks3=%.3e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "graph-paths",
          bsGroup = "graphs-scans",
          bsDomain = "Algebraic Graph Algorithms (4 Semirings)",
          bsFeatures = "TropicalMinSR, BooleanSR, StandardSR @Int64, custom WidestPathSR, contract2/contract3",
          bsScaleDesc = printf "V=%d vertices, %d squarings x 3 semirings + Int64 contract3" nV sqSteps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "graph-paths" env dEnv emptyHostInputs (graphPathsKernel @Double nV sqSteps) chk,
          bsRunF32 = \env -> runTabBench "graph-paths" env dEnv emptyHostInputs (graphPathsKernel @Float nV sqSteps) chk
        }

--------------------------------------------------------------------------------
-- 23. FactorGraph (N-ary Semiring Hypergraph Contraction + LogSR HKD AD)
--------------------------------------------------------------------------------

type FGStateIx = IxDyn "S"

data FactorPotentials a (f :: K.Type -> K.Type) = FactorPotentials
  { fpU0 :: !(f (Tab FGStateIx (Expr a))),
    fpU1 :: !(f (Tab FGStateIx (Expr a))),
    fpU2 :: !(f (Tab FGStateIx (Expr a))),
    fpU3 :: !(f (Tab FGStateIx (Expr a))),
    fpP01 :: !(f (Tab (IxProd FGStateIx FGStateIx) (Expr a))),
    fpP12 :: !(f (Tab (IxProd FGStateIx FGStateIx) (Expr a))),
    fpP23 :: !(f (Tab (IxProd FGStateIx FGStateIx) (Expr a))),
    fpTh012 :: !(f (Tab (IxProd FGStateIx (IxProd FGStateIx FGStateIx)) (Expr a)))
  }
  deriving stock (Generic)

instance FFunctor (FactorPotentials a) where ffmap = ffmapDefault

instance FFoldable (FactorPotentials a) where ffoldMap = ffoldMapDefault

instance FTraversable (FactorPotentials a) where ftraverse = gftraverse

instance FZip (FactorPotentials a) where fzipWith = gfzipWith

factorGraphKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Tab (IxFin 4) (Expr a)
factorGraphKernel nStates _nBatch =
  let sE = lit (fromIntegral nStates :: Int64)
      mkU salt = letTab $ forIx @FGStateIx (\(IxOrd i) -> litF 1.2 * (litF 2.0 * randUniform01T (lit salt) (castT i) - 1))
      mkP salt = letTab $ forIx @(IxProd FGStateIx FGStateIx) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        let raw = litF 2.0 * randUniform01T (lit salt) (castT (i * sE + j)) - 1
            diagBonus = select (i .== j) (litF 0.4) (litF (-0.01) * i64ToF (abs (i - j)))
         in litF 0.85 * raw + diagBonus
      th012 = letTab $ forIx @(IxProd FGStateIx (IxProd FGStateIx FGStateIx)) $ \(IxPair (IxOrd i) (IxPair (IxOrd j) (IxOrd k))) ->
        litF 0.6 * (litF 2.0 * randUniform01T (lit 2309) (castT ((i * sE + j) * sE + k)) - 1)
      pots0 =
        FactorPotentials
          (ADTab (mkU 2301))
          (ADTab (mkU 2302))
          (ADTab (mkU 2303))
          (ADTab (mkU 2304))
          (ADTab (mkP 2305))
          (ADTab (mkP 2306))
          (ADTab (mkP 2307))
          (ADTab th012)
      fgTerm (FactorPotentials (ADTab u0) (ADTab u1) (ADTab u2) (ADTab u3) (ADTab p01) (ADTab p12) (ADTab p23) (ADTab th)) x0 x1 x2 x3 =
        ind u0 x0
          .* ind u1 x1
          .* ind u2 x2
          .* ind u3 x3
          .* ind p01 x0 x1
          .* ind p12 x1 x2
          .* ind p23 x2 x3
          .* ind th x0 x1 x2
      -- 1. LogSR exact log Z + joint reverse-mode HKD AD marginals over all 8 factors!
      logZFn pots =
        contractScalarWith @LogSR $
          sumOver $ \x0 -> sumOver $ \x1 -> sumOver $ \x2 -> sumOver $ \x3 ->
            fgTerm pots x0 x1 x2 x3
      -- 2. TropicalMaxSR exact Viterbi MAP score
      mapScore pots =
        contractScalarWith @TropicalMaxSR $
          sumOver $ \x0 -> sumOver $ \x1 -> sumOver $ \x2 -> sumOver $ \x3 ->
            fgTerm pots x0 x1 x2 x3
      -- 3. Open-axis LogSR single-variable log-marginal for x0 (and repeat across B trials via iterateSteps)
      marg0 pots =
        contractWith @LogSR $ \x0 ->
          sumOver $ \x1 -> sumOver $ \x2 -> sumOver $ \x3 ->
            fgTerm pots x0 x1 x2 x3
      -- Run B sweeps of (valueAndGrad logZ + MAP + open-axis marginal) to scale cleanly to ~10s
      stepFn t st =
        let shift = litF 0.01 * i64ToF t
            u0' = forIx @FGStateIx (\i -> (let ADTab t0 = fpU0 pots0 in t0 ! i) + shift)
            potsT = pots0 {fpU0 = ADTab u0'}
            (lz, gPots) = valueAndGrad logZFn potsT
            ms = mapScore potsT
            m0 = marg0 potsT
            ADTab gU0 = fpU0 gPots
            adErr = sqrt (sumIx @FGStateIx (\i -> let d = (gU0 ! i) - exp ((m0 ! i) - lz) in d * d))
            nextAcc = tabFromList @(IxFin 4) [lz, ms, adErr, (st ! IxConst 3) + adNormT @a gPots]
         in concatTab nextAcc (forIx @IxUnit (const lz))
      (endSt, _) = iterateSteps @(IxDyn "B") @(IxFin 4) @IxUnit stepFn (tabFromList @(IxFin 4) [0, 0, 0, 0])
   in endSt

factorGraphBench :: BenchSpec
factorGraphBench =
  let nStates = 128
      nSweeps = 50
      sD = fromIntegral nStates :: Double
      -- Ternary clique contraction over [S, S, S] (S^3 = 884,736):
      -- LogSR fwd+bwd (valueAndGrad) + TropicalMaxSR + open-axis LogSR ~ 6 * S^3 logaddexp/max ops (~10 FLOPs each)
      estFlops = fromIntegral nSweeps * 6.0 * sD * sD * sD * 10.0
      memElems = fromIntegral nSweeps * 8.0 * sD * sD * sD
      dEnv = bindDim "S" nStates (bindDim "B" nSweeps emptyDimEnv)
      chk v =
        printf "logZ=%.3f MAP=%.3f adMargErr=%.2e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "factor-graph",
          bsGroup = "graphs-scans",
          bsDomain = "Probabilistic Graphical Models (Factor Graph)",
          bsFeatures = "N-ary hypergraph LogSR & TropicalMaxSR, reverse-mode HKD AD through NContract @LogSR",
          bsScaleDesc = printf "S=%d states (ternary clique S^3=%dk), %d inference+AD sweeps" nStates ((nStates * nStates * nStates) `div` 1000) nSweeps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "factor-graph" env dEnv emptyHostInputs (factorGraphKernel @Double nStates nSweeps) chk,
          bsRunF32 = \env -> runTabBench "factor-graph" env dEnv emptyHostInputs (factorGraphKernel @Float nStates nSweeps) chk
        }

--------------------------------------------------------------------------------
-- 24. PrefixScanFinance (10-Field HKD JanusStruct Monoid + koggeStoneScan + window1DTab + AD)
--------------------------------------------------------------------------------

data FinanceState a f = FinanceState
  { fsWealth :: !(f a),
    fsPeak :: !(f a),
    fsMinPrefix :: !(f a),
    fsMaxDD :: !(f a),
    fsCumLogRet :: !(f a),
    fsMinRet :: !(f a),
    fsEwmaA :: !(f a),
    fsEwmaB :: !(f a),
    fsLseMax :: !(f a),
    fsLseSum :: !(f a)
  }
  deriving stock (Generic)

deriving stock instance (Eq a) => Eq (FinanceState a Identity)

instance (TensorScalar a) => JanusStruct (FinanceState a)

instance (BenchFloat a) => Semigroup (FinanceState a Expr) where
  s1 <> s2 =
    let w = fsWealth s1 * fsWealth s2
        p = maxE (fsPeak s1) (fsWealth s1 * fsPeak s2)
        q = minE (fsMinPrefix s1) (fsWealth s1 * fsMinPrefix s2)
        crossDD = 1 - (fsWealth s1 * fsMinPrefix s2) / maxE epsClamp (fsPeak s1)
        dd = maxE (maxE (fsMaxDD s1) (fsMaxDD s2)) crossDD
        clr = fsCumLogRet s1 + fsCumLogRet s2
        mr = minE (fsMinRet s1) (fsMinRet s2)
        ea = fsEwmaA s2 * fsEwmaA s1
        eb = fsEwmaA s2 * fsEwmaB s1 + fsEwmaB s2
        m = maxE (fsLseMax s1) (fsLseMax s2)
        sm = fsLseSum s1 * exp (fsLseMax s1 - m) + fsLseSum s2 * exp (fsLseMax s2 - m)
     in FinanceState w p q dd clr mr ea eb m sm

instance (BenchFloat a) => Monoid (FinanceState a Expr) where
  mempty = FinanceState 1 1 1 0 0 (litF 1.0e9) 1 0 (litF (-1.0e9)) 0

type FinDayIx = IxFin 524288

type FinAssetIx = IxFin 16

type FinWinIx = IxFin 524257 -- 524288 - 32 + 1

prefixScanFinanceKernel ::
  forall a.
  (BenchFloat a) =>
  Tab (IxFin 4) (Expr a)
prefixScanFinanceKernel =
  let decay = litF @a 0.94
      riskAv = litF @a 2.5
      -- Top-level 1D asset returns [524288, 16] generated in-kernel
      retMat = letTab $ forIx @(IxProd FinDayIx FinAssetIx) $ \(IxPair (IxOrd d) (IxOrd k)) ->
        litF 0.0004 + litF 0.012 * randNormal01T (lit 2401) (castT (d * lit 16 + k))
      w0 = forIx @FinAssetIx (const (litF @a (1.0 / 16.0)))
      -- Differentiable portfolio utility via top-level koggeStoneAffineScan + reverse-mode AD
      diffUtility wVec =
        let portRets = letTab (matvec retMat wVec)
            termLR = sumIx @FinDayIx (\d -> log1pT (clampE (litF (-0.4)) (litF 0.4) (portRets ! d)))
            aSeq = forIx @FinDayIx (const decay)
            bSeq = forIx @FinDayIx (\d -> let r = portRets ! d in (1 - decay) * r * r)
            ewmaV = koggeStoneAffineScan aSeq bSeq
            sumVar = sumIx @FinDayIx (\d -> ewmaV ! d)
         in (termLR - litF 0.5 * riskAv * sumVar) / litF 524288.0
      -- Repeat across nSweeps weight perturbations via iterateSteps so CPU F64 hits ~10s within 4 GiB GPU VRAM
      sweepStep sIdx st =
        let sh = litF 0.001 * i64ToF sIdx
            wS = forIx @FinAssetIx (\(IxOrd k) -> (w0 ! IxOrd k) + select (k .== 0) sh (negate sh / litF 15.0))
            portRetsS = letTab (matvec retMat wS)
            scannedS =
              koggeStoneScan $ forIx @FinDayIx $ \d ->
                let r = clampE (litF (-0.4)) (litF 0.4) (portRetsS ! d)
                    g = 1 + r
                    dd0 = maxE 0 (negate r)
                    lossScaled = litF 10.0 * negate r
                 in FinanceState g (maxE 1 g) (minE 1 g) dd0 (log1pT r) r decay ((1 - decay) * r * r) lossScaled 1
            winsS = window1DTab @FinWinIx @(IxFin 32) 1 1 0 portRetsS
            winSharpeS =
              sumIx @FinWinIx
                ( \wIx ->
                    let meanR = sumIx @(IxFin 32) (\k -> winsS ! IxPair wIx k) / litF 32.0
                        varR = sumIx @(IxFin 32) (\k -> let dv = (winsS ! IxPair wIx k) - meanR in dv * dv) / litF 32.0
                     in meanR / sqrt (varR + litF 1.0e-6)
                )
                / litF 524257.0
            stEndS = scannedS ! IxConst 524287
            lseTailS = (fsLseMax stEndS + log (maxE epsClamp (fsLseSum stEndS))) / litF 10.0
            termS = fsCumLogRet stEndS - riskAv * (fsMaxDD stEndS + sqrt (maxE epsClamp (fsEwmaB stEndS))) - litF 0.1 * lseTailS
            (_, gW) = valueAndGrad diffUtility wS
            nextAcc = tabFromList @(IxFin 4) [termS + litF 0.05 * winSharpeS, sqrt (dot gW gW), gW ! IxConst 0, (st ! IxConst 3) + (gW ! IxConst 15)]
         in concatTab nextAcc (forIx @IxUnit (const termS))
      (endSt, _) = iterateSteps @(IxDyn "Sweeps") @(IxFin 4) @IxUnit sweepStep (tabFromList @(IxFin 4) [0, 0, 0, 0])
   in endSt

prefixScanFinanceBench :: BenchSpec
prefixScanFinanceBench =
  let nDays = 524288 :: Int
      nAssets = 16 :: Int
      nSweeps = 60 :: Int
      totalD = fromIntegral nDays * fromIntegral nSweeps :: Double
      -- 19 stages (log2 524288) * 10-field combine + 19 stages affine scan AD + 32-day rolling window
      estFlops = totalD * (19.0 * 35.0 + 19.0 * 10.0 * 3.0 + 32.0 * 6.0 + fromIntegral nAssets * 8.0)
      memElems = totalD * (10.0 * 19.0 * 2.0 + 2.0 * 19.0 * 6.0 + fromIntegral nAssets * 2.0)
      dEnv = bindDim "Sweeps" nSweeps emptyDimEnv
      chk v =
        printf "util=%.4f |gradW|=%.4f g0=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "prefix-scan-finance",
          bsGroup = "graphs-scans",
          bsDomain = "Quantitative Finance (HKD Monoid Scan + AD)",
          bsFeatures = "10-field HKD JanusStruct Monoid koggeStoneScan, window1DTab, koggeStoneAffineScan AD",
          bsScaleDesc = printf "%d days x %d assets x %d portfolios + 32d window + AD" nDays nAssets nSweeps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "prefix-scan-finance" env dEnv emptyHostInputs (prefixScanFinanceKernel @Double) chk,
          bsRunF32 = \env -> runTabBench "prefix-scan-finance" env dEnv emptyHostInputs (prefixScanFinanceKernel @Float) chk
        }

--------------------------------------------------------------------------------
-- Exported Group 4 List
--------------------------------------------------------------------------------

graphsAndScansBenches :: [BenchSpec]
graphsAndScansBenches =
  [ graphPathsBench,
    factorGraphBench,
    prefixScanFinanceBench
  ]
