{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Parallel Financial Time-Series Risk Analytics & Portfolio Backtesting via
-- Multi-Monoid Kogge-Stone Prefix Scans & Sliding Windows in @Janus.Tensor@.
--
-- Exercises five distinct associative monoids and windowed reductions in one
-- fused portfolio analytics pipeline over @T = 256@ trading days and @K = 4@
-- correlated assets:
--
-- 1. __'AddOp' ('koggeStoneScan')__: cumulative log-returns in @O(log T)@ depth.
-- 2. __'MulOp' ('koggeStoneScan')__: compounding portfolio wealth curve.
-- 3. __'MaxOp' & 'MinOp' ('koggeStoneScan')__: running all-time high equity,
--    exact maximum drawdown, and running worst daily return.
-- 4. __'LogSumExpOp' ('koggeStoneScan')__: smooth running soft-maximum tail
--    loss risk monitor.
-- 5. __'AffineOp' ('koggeStoneAffineScan')__: exponentially weighted moving
--    average (EWMA / RiskMetrics) variance in @O(log T)@ parallel depth.
-- 6. __'window1DTab'__: 16-day rolling window realized mean & Sharpe ratio.
-- 7. __Reverse-Mode AD ('grad')__: exact sensitivity of risk-adjusted terminal
--    utility w.r.t. portfolio allocation weights, verified against central FD.
module Janus.Examples.PrefixScanFinance
  ( NDays,
    NAssets,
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

import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
  ( AddOp,
    Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    LogSumExpOp,
    MatrixTab,
    MaxOp,
    MinOp,
    MulOp,
    Tab,
    VectorTab,
    concatTab,
    emptyDimEnv,
    forIx,
    koggeStoneAffineScan,
    koggeStoneScan,
    lit,
    log1pT,
    matvec,
    maxIx,
    select,
    sumIx,
    window1DTab,
    (!),
    (.==),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NDays = 128

type NAssets = 4

type WinLen = 16

type NWin = 113 -- 128 - 16 + 1

type DayIx = IxFin NDays

type WinIx = IxFin NWin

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

-- | Generate 256 days of correlated synthetic daily simple returns for 4 assets
-- (equities, tech, bonds, gold) including a mid-year volatility shock.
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
      zs = sampleN (128 * 5) g0 [] -- 1 market factor + 4 idiosyncratic factors per day
      drifts = [0.00045, 0.00065, 0.00018, 0.00028 :: Double]
      betas = [0.009, 0.014, -0.002, 0.001 :: Double]
      idios = [0.006, 0.010, 0.0035, 0.007 :: Double]
      rows =
        [ let mkt = zs !! (5 * t)
              shock = if t >= 55 && t <= 70 then -0.005 else 0.0
           in [ (drifts !! a)
                  + shock * (if a < 2 then 1.0 else -0.3)
                  + (betas !! a) * mkt
                  + (idios !! a) * (zs !! (5 * t + 1 + a))
                | a <- [0 .. 3]
              ]
          | t <- [0 .. 127]
        ]
   in VS.fromList (concat rows)

-- | Compute all 6 parallel prefix-scan analytics in one fused kernel:
-- returns @[5, 256]@ = @[wealth, runningPeak, cumLogRet, ewmaVar, runningMinRet]@
-- concatenated with @[NWin]@ rolling Sharpe + @[2]@ scalar summaries @[softMaxLoss, maxDrawdown]@.
portfolioAnalyticsKernel ::
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  Tab (IxSum (IxSum (IxProd (IxFin 5) DayIx) WinIx) (IxFin 2)) (Expr Double)
portfolioAnalyticsKernel ewmaLam retMat weights =
  let portRet = matvec retMat weights
      logRet = fmap log1pT portRet
      grossRet = fmap (+ 1.0) portRet
      -- 1. AddOp prefix scan: cumulative log return
      cumLogRet = koggeStoneScan (Proxy @AddOp) logRet
      -- 2. MulOp prefix scan: compounding wealth
      wealth = koggeStoneScan (Proxy @MulOp) grossRet
      -- 3. MaxOp prefix scan: running peak equity
      runPeak = koggeStoneScan (Proxy @MaxOp) wealth
      -- 4. MinOp prefix scan: running worst daily return
      runMin = koggeStoneScan (Proxy @MinOp) portRet
      -- 5. LogSumExpOp prefix scan: smooth running worst loss
      softMaxLossScan = koggeStoneScan (Proxy @LogSumExpOp) (fmap (negate . (* 20.0)) portRet)
      finalSoftMaxLoss = (softMaxLossScan ! IxConst 127) / 20.0
      -- 6. AffineOp parallel scan: EWMA variance v_t = lam * v_{t-1} + (1 - lam) * r_t^2
      aSeq = forIx @DayIx (\_ -> ewmaLam)
      bSeq = forIx @DayIx (\t -> (1.0 - ewmaLam) * (portRet ! t) * (portRet ! t))
      ewmaVar = koggeStoneAffineScan aSeq bSeq
      -- 7. Max drawdown across entire horizon
      drawdowns = forIx @DayIx (\t -> ((runPeak ! t) - (wealth ! t)) / maxE 1.0e-12 (runPeak ! t))
      maxDD = maxIx @DayIx (drawdowns !)
      -- 8. 16-day sliding-window Sharpe ratio via window1DTab
      wins :: MatrixTab NWin WinLen (Expr Double)
      wins = window1DTab 1 1 0 portRet
      rollSharpe =
        forIx @WinIx $ \w ->
          let mu = sumIx @(IxFin WinLen) (\k -> wins ! IxPair w k) / 16.0
              var = sumIx @(IxFin WinLen) (\k -> let d = (wins ! IxPair w k) - mu in d * d) / 16.0
           in (mu / sqrt (var + 1.0e-10)) * lit (sqrt 252.0)
      series5 =
        forIx @(IxProd (IxFin 5) DayIx) $ \(IxPair (IxOrd r) t) ->
          select
            (r .== 0)
            (wealth ! t)
            ( select
                (r .== 1)
                (runPeak ! t)
                ( select
                    (r .== 2)
                    (cumLogRet ! t)
                    (select (r .== 3) (ewmaVar ! t) (runMin ! t))
                )
            )
      scalars = forIx @(IxFin 2) (\(IxOrd k) -> select (k .== 0) finalSoftMaxLoss maxDD)
   in concatTab (concatTab series5 rollSharpe) scalars

-- | Differentiable risk-adjusted terminal utility using parallel scans:
-- @U(w) = cumLogRet_T - 0.5 * gamma * mean(ewmaVar_t)@.
portfolioUtility ::
  Expr Double ->
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  Expr Double
portfolioUtility ewmaLam riskAv retMat weights =
  let portRet = matvec retMat weights
      cumLog = koggeStoneScan (Proxy @AddOp) (fmap log1pT portRet)
      termLogRet = cumLog ! IxConst 127
      aSeq = forIx @DayIx (\_ -> ewmaLam)
      bSeq = forIx @DayIx (\t -> (1.0 - ewmaLam) * (portRet ! t) * (portRet ! t))
      ewmaVar = koggeStoneAffineScan aSeq bSeq
      meanVar = sumIx @DayIx (ewmaVar !) / 128.0
   in termLogRet - 0.5 * riskAv * 128.0 * meanVar

runPrefixScanFinance :: CommonOpts -> FinanceConfig -> IO FinanceResult
runPrefixScanFinance opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      retFlat = generateMarketReturns seed
      weights = VS.fromList [0.35, 0.25, 0.25, 0.15 :: Double]
      lam = fcEwmaDecay cfg
      gamma = fcRiskAversion cfg

  out <- runTensorWith opts bCfg emptyDimEnv (portfolioAnalyticsKernel (lit lam)) retFlat weights
  let wealth = VS.slice 0 128 out
      runPeak = VS.slice 128 128 out
      cumLogRet = VS.slice 256 128 out
      ewmaVar = VS.slice 384 128 out
      runMin = VS.slice 512 128 out
      softMaxLoss = out VS.! (5 * 128 + 113)
      maxDD = out VS.! (5 * 128 + 113 + 1)

      -- Host sequential verification of all prefix scans (Add, Mul, Max, Min, Affine)
      portRets =
        [ sum [(retFlat VS.! (4 * t + a)) * (weights VS.! a) | a <- [0 .. 3]]
          | t <- [0 .. 127]
        ]
      refWealth = VS.fromList (drop 1 (scanl (\w r -> w * (1.0 + r)) 1.0 portRets))
      refPeak = VS.fromList (scanl1 max (VS.toList refWealth))
      refCumLog = VS.fromList (drop 1 (scanl (\c r -> c + log (1.0 + r)) 0.0 portRets))
      refEwma = VS.fromList (drop 1 (scanl (\v r -> lam * v + (1.0 - lam) * r * r) 0.0 portRets))
      refMin = VS.fromList (scanl1 min portRets)
      maxDiff v1 v2 = VS.maximum (VS.zipWith (\a b -> abs (a - b)) v1 v2)
      scanParityErr =
        maximum
          [ maxDiff wealth refWealth,
            maxDiff runPeak refPeak,
            maxDiff cumLogRet refCumLog,
            maxDiff ewmaVar refEwma,
            maxDiff runMin refMin
          ]

      ddCurve = VS.zipWith (\p w -> (p - w) / max 1.0e-12 p) runPeak wealth
      ewmaVol = VS.map (sqrt . max 0.0) ewmaVar
      meanR = sum portRets / 128.0
      stdR = sqrt (sum [(r - meanR) ^ (2 :: Int) | r <- portRets] / 128.0)
      annSharpe = (meanR / max 1.0e-12 stdR) * sqrt 252.0

  -- Verify AD gradient of scan-based utility w.r.t. weights vs central FD
  adGrad <- runTensorWith opts bCfg emptyDimEnv (\r w -> grad (portfolioUtility (lit lam) (lit gamma) r) w) retFlat weights
  let evalU w = fmap (VS.! 0) (runTensorWith opts bCfg emptyDimEnv (\r wt -> forIx @IxUnit (\_ -> portfolioUtility (lit lam) (lit gamma) r wt)) retFlat w)
      eps = 1.0e-6
  fdVals <-
    mapM
      ( \k -> do
          fp <- evalU (weights VS.// [(k, weights VS.! k + eps)])
          fm <- evalU (weights VS.// [(k, weights VS.! k - eps)])
          pure ((fp - fm) / (2.0 * eps))
      )
      [0 .. 3]
  let fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  pure
    FinanceResult
      { frTotalReturn = (wealth VS.! 127) - 1.0,
        frMaxDrawdown = maxDD,
        frAnnualizedSharpe = annSharpe,
        frFinalEwmaVol = (ewmaVol VS.! 127) * sqrt 252.0,
        frWorstDailyReturn = runMin VS.! 127,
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
      | t <- [0 .. 127]
    ]
  let days = [fromIntegral t :: Double | t <- [0 .. 127 :: Int]]
  writeLineSVGWith
    (outDir </> "portfolio_drawdown.svg")
    (defaultPlotConfig {plotTitle = "Parallel Prefix-Scan Portfolio Wealth & Peak Equity", plotXLabel = "Trading Day", plotYLabel = "Equity"})
    [ ("Wealth", "#1f77b4", zip days (VS.toList (frWealthCurve res))),
      ("Running Peak", "#2ca02c", zip days (VS.toList (frRunningPeak res)))
    ]
  putStrLn "=== Janus Example: Parallel Prefix-Scan Risk Analytics (Add/Mul/Max/Min/LogSumExp/Affine + window1DTab + AD) ==="
  printf "total_return_pct = %.3f\n" (100.0 * frTotalReturn res)
  printf "max_drawdown_pct = %.3f\n" (100.0 * frMaxDrawdown res)
  printf "annualized_sharpe = %.4f\n" (frAnnualizedSharpe res)
  printf "final_annualized_ewma_vol = %.4f\n" (frFinalEwmaVol res)
  printf "worst_daily_return_pct = %.3f\n" (100.0 * frWorstDailyReturn res)
  printf "scan_vs_host_parity_err = %.3e\n" (frScanParityErr res)
  printf "ad_weight_grad_rel_err = %.3e\n" (frAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultFinanceConfig
