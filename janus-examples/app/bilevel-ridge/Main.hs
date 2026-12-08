module Main (main) where

import Janus.Examples.BilevelRidge (BilevelConfig (..), defaultBilevelConfig, runWith)
import Janus.Examples.Common.CLI (parseCommonOpts)
import Options.Applicative

bilevelConfigParser :: Parser BilevelConfig
bilevelConfigParser =
  BilevelConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (bcSteps defaultBilevelConfig)
          <> showDefault
          <> help "Number of outer bilevel hypergradient steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (bcLearningRate defaultBilevelConfig)
          <> showDefault
          <> help "Outer Adam learning rate"
      )
    <*> option
      auto
      ( long "noise-std"
          <> metavar "DOUBLE"
          <> value (bcNoiseStd defaultBilevelConfig)
          <> showDefault
          <> help "Observation noise standard deviation"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "bilevel-ridge" bilevelConfigParser
  runWith opts cfg
