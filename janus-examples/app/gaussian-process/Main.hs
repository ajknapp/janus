module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.GaussianProcess (GPConfig (..), defaultGPConfig, runWith)
import Options.Applicative

gpConfigParser :: Parser GPConfig
gpConfigParser =
  GPConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (gpSteps defaultGPConfig)
          <> showDefault
          <> help "Number of Adam MLL hyperparameter optimization steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (gpLearningRate defaultGPConfig)
          <> showDefault
          <> help "Adam learning rate for log-hyperparameters"
      )
    <*> option
      auto
      ( long "noise-std"
          <> metavar "DOUBLE"
          <> value (gpNoiseStd defaultGPConfig)
          <> showDefault
          <> help "Synthetic observation noise standard deviation"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "gaussian-process" gpConfigParser
  runWith opts cfg
