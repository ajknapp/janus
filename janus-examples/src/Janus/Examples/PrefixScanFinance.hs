{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Parallel Financial Time-Series Risk Analytics & Portfolio Backtesting via
-- a Higher-Kinded Record ('FinanceState' 'Expr') Standard Haskell 'Monoid'
-- Kogge-Stone Prefix Scan & Sliding Windows in @Janus.Tensor@.
--
-- Defines a custom 10-'Double' higher-kinded record ('FinanceState' @f@) with
-- standard Haskell 'Semigroup' and 'Monoid' instances on @'FinanceState' 'Expr'@
-- that fuse all six associative monoids into __one single @O(log T)@-depth
-- 'koggeStoneScan' pass__ over @T = 128@ trading days and @K = 4@ correlated
-- assets — looping over the return series only once:
--
-- 1. __Compounding wealth ('Product') & running peak / exact max drawdown__:
--    non-commutative semi-direct product @(W, P, Q, D)@ combining segment
--    gross return @W@, max prefix wealth @P = max(P_1, W_1 P_2)@, min prefix
--    wealth @Q = min(Q_1, W_1 Q_2)@, and exact peak-to-trough max drawdown
--    @D = max(D_1, D_2, 1 - W_1 Q_2 / P_1)@.
-- 2. __Cumulative log-return ('Sum')__: @c_1 + c_2@.
-- 3. __Running worst daily return ('MinT')__: @min(r_1, r_2)@.
-- 4. __EWMA / RiskMetrics variance__: non-commutative affine
--    composition @(a_2 a_1, a_2 b_1 + b_2)@.
-- 5. __Smooth running soft-maximum tail loss ('LogSumExp')__: single-pass
--    numerically stable online @(runningMax, sumExp)@.
-- 6. __'window1DTab'__: 16-day rolling window realized mean & Sharpe ratio.
-- 7. __Reverse-Mode AD ('grad')__: exact sensitivity of risk-adjusted terminal
--    utility w.r.t. portfolio allocation weights, verified against central FD.
module Janus.Examples.PrefixScanFinance
  ( NDays,
    NAssets,
    FinanceState (..),
    FinanceConfig (..),
    defaultFinanceConfig,
    FinanceResult (..),
    portfolioAnalyticsKernel,
    portfolioUtility,
    runPrefixScanFinance,
    runWith,
    run,
  )
where

import Data.Functor.Identity (Identity)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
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
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    JanusStruct,
    MatrixTab,
    Tab,
    VectorTab,
    assocScan,
    concatTab,
    contract,
    emptyDimEnv,
    forIx,
    ind,
    ixOrd,
    koggeStoneAffineScan,
    koggeStoneScan,
    lit,
    log1pT,
    matmul,
    matvec,
    maxT,
    minT,
    select,
    sumIx,
    sumOver,
    window1DTab,
    (!),
    (.*),
    (.&&),
    (.==),
    (.>),
    (:&:) (..),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NDays = 256

type NAssets = 4

type WinLen = 16

type NWin = 241 -- 256 - 16 + 1

type DayIx = IxFin NDays

type WinIx = IxFin NWin

nDaysInt, nWinInt :: Int
nDaysInt = 256
nWinInt = 241

--------------------------------------------------------------------------------
-- Higher-Kinded Record & Standard Haskell `Monoid` (`FinanceState Expr`)
--------------------------------------------------------------------------------

-- | Higher-kinded 10-'Double' C-ABI struct fusing all risk-analytics monoids
-- into a single flat struct element scanned in one pass.
data FinanceState f = FinanceState
  { fsWealth :: !(f Double),
    fsPeak :: !(f Double),
    fsMinPrefix :: !(f Double),
    fsMaxDD :: !(f Double),
    fsCumLogRet :: !(f Double),
    fsMinRet :: !(f Double),
    fsEwmaA :: !(f Double),
    fsEwmaB :: !(f Double),
    fsLseMax :: !(f Double),
    fsLseSum :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (FinanceState Identity)

deriving stock instance Show (FinanceState Identity)

instance JanusStruct FinanceState

-- | Associative combine for @'FinanceState' 'Expr'@ (strictly left-to-right for
-- the non-commutative drawdown semi-direct product and EWMA affine composition).
instance Semigroup (FinanceState Expr) where
  l <> r =
    let w = fsWealth l * fsWealth r
        p = maxT (fsPeak l) (fsWealth l * fsPeak r)
        q = select (fsPeak r .> 0.0) (minT (fsMinPrefix l) (fsWealth l * fsMinPrefix r)) (fsMinPrefix l)
        crossDD =
          select
            ((fsPeak l .> 0.0) .&& (fsPeak r .> 0.0))
            (1.0 - (fsWealth l * fsMinPrefix r) / fsPeak l)
            0.0
        dd = maxT (maxT (fsMaxDD l) (fsMaxDD r)) crossDD
        m = maxT (fsLseMax l) (fsLseMax r)
        s1' = select (fsLseSum l .== 0.0) 0.0 (fsLseSum l * exp (fsLseMax l - m))
        s2' = select (fsLseSum r .== 0.0) 0.0 (fsLseSum r * exp (fsLseMax r - m))
     in FinanceState
          { fsWealth = w,
            fsPeak = p,
            fsMinPrefix = q,
            fsMaxDD = dd,
            fsCumLogRet = fsCumLogRet l + fsCumLogRet r,
            fsMinRet = minT (fsMinRet l) (fsMinRet r),
            fsEwmaA = fsEwmaA r * fsEwmaA l,
            fsEwmaB = fsEwmaA r * fsEwmaB l + fsEwmaB r,
            fsLseMax = m,
            fsLseSum = s1' + s2'
          }

instance Monoid (FinanceState Expr) where
  mempty =
    FinanceState
      { fsWealth = 1.0,
        fsPeak = 0.0,
        fsMinPrefix = lit (1.0 / 0.0),
        fsMaxDD = 0.0,
        fsCumLogRet = 0.0,
        fsMinRet = lit (1.0 / 0.0),
        fsEwmaA = 1.0,
        fsEwmaB = 0.0,
        fsLseMax = lit (negate (1.0 / 0.0)),
        fsLseSum = 0.0
      }

-- | Build one day's singleton 'FinanceState' packet for 'koggeStoneScan'.
dayFinanceState :: Expr Double -> Expr Double -> FinanceState Expr
dayFinanceState ewmaLam r =
  let g = 1.0 + r
   in FinanceState
        { fsWealth = g,
          fsPeak = g,
          fsMinPrefix = g,
          fsMaxDD = 0.0,
          fsCumLogRet = log1pT r,
          fsMinRet = r,
          fsEwmaA = ewmaLam,
          fsEwmaB = (1.0 - ewmaLam) * r * r,
          fsLseMax = negate (20.0 * r),
          fsLseSum = 1.0
        }

--------------------------------------------------------------------------------
-- Configuration, Synthetic Market Generator, and Fused Kernel
--------------------------------------------------------------------------------

data FinanceConfig = FinanceConfig
  { fcEwmaDecay :: !Double,
    fcRiskAversion :: !Double
  }
  deriving (Eq, Show)

defaultFinanceConfig :: FinanceConfig
defaultFinanceConfig =
  FinanceConfig
    { fcEwmaDecay = 0.94,
      fcRiskAversion = 3.0
    }

data FinanceResult = FinanceResult
  { frTotalReturn :: !Double,
    frMaxDrawdown :: !Double,
    frAnnualizedSharpe :: !Double,
    frFinalEwmaVol :: !Double,
    frWorstDailyReturn :: !Double,
    frSoftMaxLoss :: !Double,
    frScanParityErr :: !Double,
    frAdGradErr :: !Double,
    frWealthCurve :: !(VS.Vector Double),
    frRunningPeak :: !(VS.Vector Double),
    frDrawdownCurve :: !(VS.Vector Double),
    frEwmaVolCurve :: !(VS.Vector Double),
    frWeightGrads :: !(VS.Vector Double)
  }
  deriving (Eq, Show)

-- | Generate 256 trading days (~1 year) of correlated synthetic daily simple
-- returns for 4 assets (equities, tech, bonds, gold) including a mid-year
-- volatility shock.
generateMarketReturns :: Word64 -> VS.Vector Double
generateMarketReturns seed =
  let g0 = mkSMGen seed
      sampleN (0 :: Int) _ acc = reverse acc
      sampleN k g acc =
        let (u1Raw, gA) = nextDouble g
            (u2, gB) = nextDouble gA
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) gB (z : acc)
      zs = VS.fromList (sampleN (nDaysInt * 5) g0 [])
      drifts = VS.fromList [0.00045, 0.00065, 0.00018, 0.00028 :: Double]
      betas = VS.fromList [0.009, 0.014, -0.002, 0.001 :: Double]
      idios = VS.fromList [0.006, 0.010, 0.0035, 0.007 :: Double]
   in VS.generate (nDaysInt * 4) $ \idx ->
        let t = idx `div` 4
            a = idx `mod` 4
            mkt = zs VS.! (5 * t)
            shock = if t >= 110 && t <= 140 then -0.005 else 0.0
         in (drifts VS.! a)
              + shock * (if a < 2 then 1.0 else -0.3)
              + (betas VS.! a) * mkt
              + (idios VS.! a) * (zs VS.! (5 * t + 1 + a))

-- | Compute all parallel prefix-scan analytics in ONE single-pass
-- 'koggeStoneScan' over @'FinanceState' 'Expr'@ (@NDays = 256 >= 256@,
-- triggering CPU 2-pass Argobots parallel scan and multi-block CUDA scan):
-- returns @[5, 256]@ = @[wealth, runningPeak, cumLogRet, ewmaVar, runningMinRet]@
-- concatenated with @[NWin]@ rolling Sharpe + @[2]@ scalar summaries
-- @[softMaxLoss, maxDrawdown]@ read directly from the terminal scanned state.
portfolioAnalyticsKernel ::
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  Tab (IxSum (IxSum (IxProd (IxFin 5) DayIx) WinIx) (IxFin 2)) (Expr Double)
portfolioAnalyticsKernel ewmaLam retMat weights =
  let portRet = matvec retMat weights
      dayPackets :: Tab DayIx (FinanceState Expr)
      dayPackets = forIx @DayIx (\t -> dayFinanceState ewmaLam (portRet ! t))
      scanned :: Tab DayIx (FinanceState Expr)
      scanned = koggeStoneScan dayPackets
      term = scanned ! IxConst 255
      finalSoftMaxLoss = (fsLseMax term + log (fsLseSum term)) / 20.0
      maxDD = fsMaxDD term
      -- 16-day sliding-window Sharpe ratio via window1DTab + contractions
      wins :: MatrixTab NWin WinLen (Expr Double)
      wins = window1DTab 1 1 0 portRet
      winMu = fmap (/ 16.0) (contract $ \w -> sumOver $ \k -> ind wins w k)
      winCentered = forIx @(IxProd WinIx (IxFin WinLen)) (\(IxPair w k) -> (wins ! IxPair w k) - (winMu ! w))
      winVar = fmap (/ 16.0) (contract $ \w -> sumOver $ \k -> ind winCentered w k .* ind winCentered w k)
      rollSharpe =
        forIx @WinIx $ \w ->
          ((winMu ! w) / sqrt ((winVar ! w) + 1.0e-10)) * lit (sqrt 252.0)
      series5 =
        forIx @(IxProd (IxFin 5) DayIx) $ \(IxPair (IxOrd r) t) ->
          let st = scanned ! t
           in select
                (r .== 0)
                (fsWealth st)
                ( select
                    (r .== 1)
                    (fsPeak st)
                    ( select
                        (r .== 2)
                        (fsCumLogRet st)
                        (select (r .== 3) (fsEwmaB st) (fsMinRet st))
                    )
                )
      scalars = forIx @(IxFin 2) (\(IxOrd k) -> select (k .== 0) finalSoftMaxLoss maxDD)
   in concatTab (concatTab series5 rollSharpe) scalars

-- | Differentiable risk-adjusted terminal utility using parallel reduction and
-- parallel affine scan:
-- @U(w) = sum_t log(1 + r_t) - 0.5 * gamma * sum_t ewmaVar_t@.
portfolioUtility ::
  Expr Double ->
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  Expr Double
portfolioUtility ewmaLam riskAv retMat weights =
  let portRet = matvec retMat weights
      termLogRet = sumIx @DayIx (\t -> log1pT (portRet ! t))
      aSeq = forIx @DayIx (\_ -> ewmaLam)
      bSeq = forIx @DayIx (\t -> (1.0 - ewmaLam) * (portRet ! t) * (portRet ! t))
      ewmaVar = koggeStoneAffineScan aSeq bSeq
      sumVar = sumIx @DayIx (ewmaVar !)
   in termLogRet - 0.5 * riskAv * sumVar

-- | 8-lane shared-decay affine monoid for single-pass parallel FD EWMA scan
-- across all 8 perturbed portfolios simultaneously.
data Affine8 f = Affine8
  { a8A :: !(f Double),
    a8B0 :: !(f Double),
    a8B1 :: !(f Double),
    a8B2 :: !(f Double),
    a8B3 :: !(f Double),
    a8B4 :: !(f Double),
    a8B5 :: !(f Double),
    a8B6 :: !(f Double),
    a8B7 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Affine8 Identity)

instance JanusStruct Affine8

instance Semigroup (Affine8 Expr) where
  l <> r =
    let ar = a8A r
     in Affine8
          (ar * a8A l)
          (ar * a8B0 l + a8B0 r)
          (ar * a8B1 l + a8B1 r)
          (ar * a8B2 l + a8B2 r)
          (ar * a8B3 l + a8B3 r)
          (ar * a8B4 l + a8B4 r)
          (ar * a8B5 l + a8B5 r)
          (ar * a8B6 l + a8B6 r)
          (ar * a8B7 l + a8B7 r)

instance Monoid (Affine8 Expr) where
  mempty = Affine8 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0

-- | Single-launch batched central finite-difference gradient kernel for
-- 'portfolioUtility' across all @4 x 2 = 8@ perturbed portfolios simultaneously
-- via BLIS 'matmul' (@[256, 4] x [4, 8]@) and a single-pass 'Affine8'
-- 'assocScan' (zero unrolled Kogge-Stone stages).
portfolioUtilityFDBatch ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double)
portfolioUtilityFDBatch ewmaLam riskAv eps retMat weights =
  let wPert :: MatrixTab NAssets 8 (Expr Double)
      wPert = forIx @(IxProd (IxFin NAssets) (IxFin 8)) $ \(IxPair aIx (IxOrd col)) ->
        let k = quotBy2 col
            isPlus = (col - 2 * k) .== 0
            delta = select isPlus eps (negate eps)
         in (weights ! aIx) + select (ixOrd aIx .== k) delta 0.0
      retPert :: MatrixTab NDays 8 (Expr Double)
      retPert = matmul retMat wPert
      oneMinusLam = 1.0 - ewmaLam
      bOf t c =
        let r = retPert ! IxPair t (IxConst c)
         in oneMinusLam * r * r
      scanned :: Tab DayIx (Affine8 Expr)
      scanned =
        assocScan @DayIx $
          forIx @DayIx $ \t ->
            Affine8 ewmaLam (bOf t 0) (bOf t 1) (bOf t 2) (bOf t 3) (bOf t 4) (bOf t 5) (bOf t 6) (bOf t 7)
      ewmaAt t (IxOrd col) =
        let st = scanned ! t
         in select
              (col .== 0)
              (a8B0 st)
              ( select
                  (col .== 1)
                  (a8B1 st)
                  ( select
                      (col .== 2)
                      (a8B2 st)
                      ( select
                          (col .== 3)
                          (a8B3 st)
                          ( select
                              (col .== 4)
                              (a8B4 st)
                              (select (col .== 5) (a8B5 st) (select (col .== 6) (a8B6 st) (a8B7 st)))
                          )
                      )
                  )
              )
      utilTerms =
        forIx @(IxProd (IxFin 8) DayIx) $ \(IxPair col t) ->
          log1pT (retPert ! IxPair t col) - 0.5 * riskAv * ewmaAt t col
      utils = contract $ \col -> sumOver $ \t -> ind utilTerms col t
   in forIx @(IxFin NAssets) $ \(IxOrd k) ->
        ((utils ! IxOrd (2 * k)) - (utils ! IxOrd (2 * k + 1))) / (2.0 * eps)
  where
    quotBy2 x = select (x .> 5) 3 (select (x .> 3) 2 (select (x .> 1) 1 0))

runPrefixScanFinance :: CommonOpts -> FinanceConfig -> IO FinanceResult
runPrefixScanFinance opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      retFlat = generateMarketReturns seed
      weights = VS.fromList [0.35, 0.25, 0.25, 0.15 :: Double]
      lam = fcEwmaDecay cfg
      gamma = fcRiskAversion cfg

  out :&: adGrad :&: fdGrad <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \r w ->
          portfolioAnalyticsKernel (lit lam) r w
            :&: grad (portfolioUtility (lit lam) (lit gamma) r) w
            :&: portfolioUtilityFDBatch (lit lam) (lit gamma) 1.0e-6 r w
      )
      retFlat
      weights
  let wealth = VS.slice 0 nDaysInt out
      runPeak = VS.slice nDaysInt nDaysInt out
      cumLogRet = VS.slice (2 * nDaysInt) nDaysInt out
      ewmaVar = VS.slice (3 * nDaysInt) nDaysInt out
      runMin = VS.slice (4 * nDaysInt) nDaysInt out
      softMaxLoss = out VS.! (5 * nDaysInt + nWinInt)
      maxDD = out VS.! (5 * nDaysInt + nWinInt + 1)

      -- Host sequential verification of all fused prefix-scan analytics
      portRets =
        [ sum [(retFlat VS.! (4 * t + a)) * (weights VS.! a) | a <- [0 .. 3]]
          | t <- [0 .. nDaysInt - 1]
        ]
      refWealth = VS.fromList (drop 1 (scanl (\w r -> w * (1.0 + r)) 1.0 portRets))
      refPeak = VS.fromList (scanl1 max (VS.toList refWealth))
      refMaxDD = VS.maximum (VS.zipWith (\p w -> (p - w) / max 1.0e-12 p) refPeak refWealth)
      refCumLog = VS.fromList (drop 1 (scanl (\c r -> c + log (1.0 + r)) 0.0 portRets))
      refEwma = VS.fromList (drop 1 (scanl (\v r -> lam * v + (1.0 - lam) * r * r) 0.0 portRets))
      refMin = VS.fromList (scanl1 min portRets)
      scaledLosses = map (\r -> negate (20.0 * r)) portRets
      maxScaledLoss = maximum scaledLosses
      refSoftMaxLoss = (maxScaledLoss + log (sum [exp (x - maxScaledLoss) | x <- scaledLosses])) / 20.0
      maxDiff v1 v2 = VS.maximum (VS.zipWith (\a b -> abs (a - b)) v1 v2)
      scanParityErr =
        maximum
          [ maxDiff wealth refWealth,
            maxDiff runPeak refPeak,
            abs (maxDD - refMaxDD),
            maxDiff cumLogRet refCumLog,
            maxDiff ewmaVar refEwma,
            maxDiff runMin refMin,
            abs (softMaxLoss - refSoftMaxLoss)
          ]

      ddCurve = VS.zipWith (\p w -> (p - w) / max 1.0e-12 p) runPeak wealth
      ewmaVol = VS.map (sqrt . max 0.0) ewmaVar
      meanR = sum portRets / fromIntegral nDaysInt
      stdR = sqrt (sum [(r - meanR) ^ (2 :: Int) | r <- portRets] / fromIntegral nDaysInt)
      annSharpe = (meanR / max 1.0e-12 stdR) * sqrt 252.0
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  pure
    FinanceResult
      { frTotalReturn = (wealth VS.! (nDaysInt - 1)) - 1.0,
        frMaxDrawdown = maxDD,
        frAnnualizedSharpe = annSharpe,
        frFinalEwmaVol = (ewmaVol VS.! (nDaysInt - 1)) * sqrt 252.0,
        frWorstDailyReturn = runMin VS.! (nDaysInt - 1),
        frSoftMaxLoss = softMaxLoss,
        frScanParityErr = scanParityErr,
        frAdGradErr = adErr,
        frWealthCurve = wealth,
        frRunningPeak = runPeak,
        frDrawdownCurve = ddCurve,
        frEwmaVolCurve = ewmaVol,
        frWeightGrads = adGrad
      }

runWith :: CommonOpts -> FinanceConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runPrefixScanFinance opts cfg
  writeCSV
    (outDir </> "portfolio_analytics.csv")
    ["day", "wealth", "running_peak", "drawdown", "ewma_daily_vol"]
    [ [ fromIntegral t,
        frWealthCurve res VS.! t,
        frRunningPeak res VS.! t,
        frDrawdownCurve res VS.! t,
        frEwmaVolCurve res VS.! t
      ]
      | t <- [0 .. nDaysInt - 1]
    ]
  let days = [fromIntegral t :: Double | t <- [0 .. nDaysInt - 1]]
  writeLineSVGWith
    (outDir </> "portfolio_drawdown.svg")
    (defaultPlotConfig {plotTitle = "Single-Pass Fused Prefix-Scan Portfolio Wealth & Peak Equity", plotXLabel = "Trading Day", plotYLabel = "Equity"})
    [ ("Wealth", "#1f77b4", zip days (VS.toList (frWealthCurve res))),
      ("Running Peak", "#2ca02c", zip days (VS.toList (frRunningPeak res)))
    ]
  putStrLn "=== Janus Example: Single-Pass HKD Monoid Prefix-Scan Risk Analytics (FinanceState + window1DTab + AD) ==="
  printf "total_return_pct = %.3f\n" (100.0 * frTotalReturn res)
  printf "max_drawdown_pct = %.3f\n" (100.0 * frMaxDrawdown res)
  printf "annualized_sharpe = %.4f\n" (frAnnualizedSharpe res)
  printf "final_annualized_ewma_vol = %.4f\n" (frFinalEwmaVol res)
  printf "worst_daily_return_pct = %.3f\n" (100.0 * frWorstDailyReturn res)
  printf "soft_max_loss_pct = %.3f\n" (100.0 * frSoftMaxLoss res)
  printf "scan_vs_host_parity_err = %.3e\n" (frScanParityErr res)
  printf "ad_weight_grad_rel_err = %.3e\n" (frAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultFinanceConfig
