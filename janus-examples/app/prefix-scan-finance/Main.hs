module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.PrefixScanFinance (FinanceConfig (..), defaultFinanceConfig, runWith)
import Options.Applicative

financeConfigParser :: Parser FinanceConfig
financeConfigParser =
  FinanceConfig
    <$> option
      auto
      ( long "ewma-decay"
          <> metavar "DOUBLE"
          <> value (fcEwmaDecay defaultFinanceConfig)
          <> showDefault
          <> help "RiskMetrics EWMA variance decay factor lambda"
      )
    <*> option
      auto
      ( long "risk-aversion"
          <> metavar "DOUBLE"
          <> value (fcRiskAversion defaultFinanceConfig)
          <> showDefault
          <> help "Mean-variance risk aversion parameter gamma"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "prefix-scan-finance" financeConfigParser
  runWith opts cfg
