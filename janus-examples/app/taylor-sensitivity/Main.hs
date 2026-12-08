module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.TaylorSensitivity (TaylorConfig (..), defaultTaylorConfig, runWith)
import Options.Applicative

taylorConfigParser :: Parser TaylorConfig
taylorConfigParser =
  TaylorConfig
    <$> option
      auto
      ( long "spot"
          <> metavar "DOUBLE"
          <> value (tcSpot defaultTaylorConfig)
          <> showDefault
          <> help "Underlying spot price S"
      )
    <*> option
      auto
      ( long "rate"
          <> metavar "DOUBLE"
          <> value (tcRate defaultTaylorConfig)
          <> showDefault
          <> help "Risk-free interest rate r"
      )
    <*> option
      auto
      ( long "vol"
          <> metavar "DOUBLE"
          <> value (tcVol defaultTaylorConfig)
          <> showDefault
          <> help "Annualized implied volatility sigma"
      )
    <*> option
      auto
      ( long "maturity"
          <> metavar "DOUBLE"
          <> value (tcMaturity defaultTaylorConfig)
          <> showDefault
          <> help "Time to maturity T in years"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "taylor-sensitivity" taylorConfigParser
  runWith opts cfg
