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

-- | Parallel Financial Time-Series Risk Analytics & Portfolio Backtesting via
-- a Higher-Kinded Record ('CStruct' 'FinanceState') Custom 'TensorMonoid'
-- Kogge-Stone Prefix Scan & Sliding Windows in @Janus.Tensor@.
--
-- Defines a custom 10-'Double' higher-kinded record ('FinanceState' @f@) and
-- associative product monoid ('FinanceRiskOp' over @'CStruct' 'FinanceState'@)
-- that fuses all six associative monoids into __one single @O(log T)@-depth
-- 'koggeStoneScan' pass__ over @T = 128@ trading days and @K = 4@ correlated
-- assets — looping over the return series only once:
--
-- 1. __Compounding wealth ('MulOp') & running peak / exact max drawdown__:
--    non-commutative semi-direct product @(W, P, Q, D)@ combining segment
--    gross return @W@, max prefix wealth @P = max(P_1, W_1 P_2)@, min prefix
--    wealth @Q = min(Q_1, W_1 Q_2)@, and exact peak-to-trough max drawdown
--    @D = max(D_1, D_2, 1 - W_1 Q_2 / P_1)@.
-- 2. __Cumulative log-return ('AddOp')__: @c_1 + c_2@.
-- 3. __Running worst daily return ('MinOp')__: @min(r_1, r_2)@.
-- 4. __EWMA / RiskMetrics variance ('AffineOp')__: non-commutative affine
--    composition @(a_2 a_1, a_2 b_1 + b_2)@.
-- 5. __Smooth running soft-maximum tail loss ('LogSumExpOp')__: single-pass
--    numerically stable online @(runningMax, sumExp)@.
-- 6. __'window1DTab'__: 16-day rolling window realized mean & Sharpe ratio.
-- 7. __Reverse-Mode AD ('grad')__: exact sensitivity of risk-adjusted terminal
--    utility w.r.t. portfolio allocation weights, verified against central FD.
module Janus.Examples.PrefixScanFinance
  ( NDays,
    NAssets,
    FinanceState (..),
    FinanceRiskOp,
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
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Constraints (ExpJanus)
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
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
  ( AddOp,
    CStruct,
    Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    JanusStruct,
    MatrixTab,
    Tab,
    TensorMonoid (..),
    VectorTab,
    combineStruct,
    concatTab,
    emptyDimEnv,
    forIx,
    koggeStoneAffineScan,
    koggeStoneScan,
    lit,
    log1pT,
    matvec,
    packStruct,
    packStructE,
    select,
    sumIx,
    unpackStructE,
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

--------------------------------------------------------------------------------
-- Higher-Kinded Record & Custom Fused Associative Monoid (`FinanceRiskOp`)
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

-- | Tag for the single-pass fused portfolio risk analytics 'TensorMonoid'.
data FinanceRiskOp

maxD :: (ExpJanus e) => e Double -> e Double -> e Double
maxD a b = ifThenElse (a `gt` b) a b

minD :: (ExpJanus e) => e Double -> e Double -> e Double
minD a b = ifThenElse (a `lt` b) a b

-- | Identity element of 'FinanceRiskOp'.
emptyFinanceState :: (ExpJanus e) => FinanceState e
emptyFinanceState =
  FinanceState
    { fsWealth = 1.0,
      fsPeak = 0.0,
      fsMinPrefix = 1.0 / 0.0,
      fsMaxDD = 0.0,
      fsCumLogRet = 0.0,
      fsMinRet = 1.0 / 0.0,
      fsEwmaA = 1.0,
      fsEwmaB = 0.0,
      fsLseMax = negate (1.0 / 0.0),
      fsLseSum = 0.0
    }

-- | Associative combine for 'FinanceRiskOp' (strictly left-to-right for the
-- non-commutative drawdown semi-direct product and EWMA affine composition).
combineFinanceState ::
  (ExpJanus e) =>
  FinanceState e ->
  FinanceState e ->
  FinanceState e
combineFinanceState l r =
  let w = fsWealth l * fsWealth r
      p = maxD (fsPeak l) (fsWealth l * fsPeak r)
      q = ifThenElse (fsPeak r `gt` 0.0) (minD (fsMinPrefix l) (fsWealth l * fsMinPrefix r)) (fsMinPrefix l)
      crossDD =
        ifThenElse
          ((fsPeak l `gt` 0.0) `land` (fsPeak r `gt` 0.0))
          (1.0 - (fsWealth l * fsMinPrefix r) / fsPeak l)
          0.0
      dd = maxD (maxD (fsMaxDD l) (fsMaxDD r)) crossDD
      m = maxD (fsLseMax l) (fsLseMax r)
      s1' = ifThenElse (fsLseSum l `eq` 0.0) 0.0 (fsLseSum l * exp (fsLseMax l - m))
      s2' = ifThenElse (fsLseSum r `eq` 0.0) 0.0 (fsLseSum r * exp (fsLseMax r - m))
   in FinanceState
        { fsWealth = w,
          fsPeak = p,
          fsMinPrefix = q,
          fsMaxDD = dd,
          fsCumLogRet = fsCumLogRet l + fsCumLogRet r,
          fsMinRet = minD (fsMinRet l) (fsMinRet r),
          fsEwmaA = fsEwmaA r * fsEwmaA l,
          fsEwmaB = fsEwmaA r * fsEwmaB l + fsEwmaB r,
          fsLseMax = m,
          fsLseSum = s1' + s2'
        }

instance TensorMonoid FinanceRiskOp (CStruct FinanceState) where
  monoidTag _ _ = "FinanceRiskFused:hkd:f64x10"
  monoidEmpty _ _ = packStruct emptyFinanceState
  monoidCombine _ = combineStruct combineFinanceState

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

-- | Generate 128 days of correlated synthetic daily simple returns for 4 assets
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

-- | Compute all parallel prefix-scan analytics in ONE single-pass
-- 'koggeStoneScan' over 'FinanceRiskOp':
-- returns @[5, 128]@ = @[wealth, runningPeak, cumLogRet, ewmaVar, runningMinRet]@
-- concatenated with @[NWin]@ rolling Sharpe + @[2]@ scalar summaries
-- @[softMaxLoss, maxDrawdown]@ read directly from the terminal scanned state.
portfolioAnalyticsKernel ::
  Expr Double ->
  MatrixTab NDays NAssets (Expr Double) ->
  VectorTab NAssets (Expr Double) ->
  Tab (IxSum (IxSum (IxProd (IxFin 5) DayIx) WinIx) (IxFin 2)) (Expr Double)
portfolioAnalyticsKernel ewmaLam retMat weights =
  let portRet = matvec retMat weights
      -- Single fused Kogge-Stone parallel prefix scan over FinanceRiskOp
      -- (computes wealth, runPeak, maxDrawdown, cumLogRet, runMin, ewmaVar,
      -- and online LogSumExp tail loss in ONE loop over the 128-day horizon!)
      dayPackets :: Tab DayIx (Expr (CStruct FinanceState))
      dayPackets = forIx @DayIx (\t -> packStructE (dayFinanceState ewmaLam (portRet ! t)))
      scanned :: Tab DayIx (Expr (CStruct FinanceState))
      scanned = koggeStoneScan (Proxy @FinanceRiskOp) dayPackets
      term = unpackStructE (scanned ! IxConst 127)
      finalSoftMaxLoss = (fsLseMax term + log (fsLseSum term)) / 20.0
      maxDD = fsMaxDD term
      -- 16-day sliding-window Sharpe ratio via window1DTab
      wins :: MatrixTab NWin WinLen (Expr Double)
      wins = window1DTab 1 1 0 portRet
      rollSharpe =
        forIx @WinIx $ \w ->
          let mu = sumIx @(IxFin WinLen) (\k -> wins ! IxPair w k) / 16.0
              var = sumIx @(IxFin WinLen) (\k -> let d = (wins ! IxPair w k) - mu in d * d) / 16.0
           in (mu / sqrt (var + 1.0e-10)) * lit (sqrt 252.0)
      series5 =
        forIx @(IxProd (IxFin 5) DayIx) $ \(IxPair (IxOrd r) t) ->
          let st = unpackStructE (scanned ! t)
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

      -- Host sequential verification of all fused prefix-scan analytics
      portRets =
        [ sum [(retFlat VS.! (4 * t + a)) * (weights VS.! a) | a <- [0 .. 3]]
          | t <- [0 .. 127]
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
    (defaultPlotConfig {plotTitle = "Single-Pass Fused Prefix-Scan Portfolio Wealth & Peak Equity", plotXLabel = "Trading Day", plotYLabel = "Equity"})
    [ ("Wealth", "#1f77b4", zip days (VS.toList (frWealthCurve res))),
      ("Running Peak", "#2ca02c", zip days (VS.toList (frRunningPeak res)))
    ]
  putStrLn "=== Janus Example: Single-Pass HKD TensorMonoid Prefix-Scan Risk Analytics (FinanceRiskOp + window1DTab + AD) ==="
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
