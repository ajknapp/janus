module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.RejectionSampler
  ( RejectionConfig (..),
    defaultRejectionConfig,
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

rejectionConfigParser :: Parser RejectionConfig
rejectionConfigParser =
  RejectionConfig
    <$> option
      auto
      ( long "trials"
          <> short 'n'
          <> metavar "INT"
          <> value (rcTrials defaultRejectionConfig)
          <> showDefault
          <> help "Number of Binomial trials n"
      )
    <*> option
      auto
      ( long "prob"
          <> short 'p'
          <> metavar "DOUBLE"
          <> value (rcProb defaultRejectionConfig)
          <> showDefault
          <> help "Success probability p in [0, 1]"
      )
    <*> option
      auto
      ( long "samples"
          <> short 's'
          <> metavar "INT"
          <> value (rcSamples defaultRejectionConfig)
          <> showDefault
          <> help "Number of samples to draw via rejection sampling"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "rejection-sampler" rejectionConfigParser
  runWith opts cfg
