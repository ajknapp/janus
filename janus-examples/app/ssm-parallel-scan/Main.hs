module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.SSMParallelScan (SSMConfig (..), defaultSSMConfig, runWith)
import Options.Applicative

ssmConfigParser :: Parser SSMConfig
ssmConfigParser =
  SSMConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (ssmSteps defaultSSMConfig)
          <> showDefault
          <> help "Number of Adam training iterations"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (ssmLearningRate defaultSSMConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "ssm-parallel-scan" ssmConfigParser
  runWith opts cfg
