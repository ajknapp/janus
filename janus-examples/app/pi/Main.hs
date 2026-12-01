module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Pi
  ( PiConfig (..),
    defaultPiConfig,
    runWith,
  )
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    short,
    showDefault,
    value,
  )

piConfigParser :: Parser PiConfig
piConfigParser =
  PiConfig
    <$> option
      auto
      ( long "samples"
          <> short 'n'
          <> metavar "INT"
          <> value (pcSamples defaultPiConfig)
          <> showDefault
          <> help "Number of Monte Carlo samples per estimator"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "pi" piConfigParser
  runWith opts cfg
