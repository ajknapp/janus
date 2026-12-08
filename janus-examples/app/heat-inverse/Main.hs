module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.HeatInverse (HeatInvConfig (..), defaultHeatInvConfig, runWith)
import Options.Applicative

heatInvConfigParser :: Parser HeatInvConfig
heatInvConfigParser =
  HeatInvConfig
    <$> option
      auto
      ( long "diffusivity"
          <> metavar "DOUBLE"
          <> value (hicDiffusivity defaultHeatInvConfig)
          <> showDefault
          <> help "Thermal diffusivity alpha"
      )
    <*> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (hicDt defaultHeatInvConfig)
          <> showDefault
          <> help "Backward-Euler time step dt"
      )
    <*> option
      auto
      ( long "noise-std"
          <> metavar "DOUBLE"
          <> value (hicNoiseStd defaultHeatInvConfig)
          <> showDefault
          <> help "Final-time observation noise standard deviation"
      )
    <*> option
      auto
      ( long "tikhonov-reg"
          <> metavar "DOUBLE"
          <> value (hicTikhonovReg defaultHeatInvConfig)
          <> showDefault
          <> help "Tikhonov smoothness regularization weight"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (hicSteps defaultHeatInvConfig)
          <> showDefault
          <> help "Number of Adam inverse-reconstruction steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (hicLearningRate defaultHeatInvConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "heat-inverse" heatInvConfigParser
  runWith opts cfg
