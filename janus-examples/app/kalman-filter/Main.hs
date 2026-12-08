module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.KalmanFilter (KalmanConfig (..), defaultKalmanConfig, runWith)
import Options.Applicative

kalmanConfigParser :: Parser KalmanConfig
kalmanConfigParser =
  KalmanConfig
    <$> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (kfDt defaultKalmanConfig)
          <> showDefault
          <> help "Sampling time interval dt"
      )
    <*> option
      auto
      ( long "process-std"
          <> metavar "DOUBLE"
          <> value (kfProcessStd defaultKalmanConfig)
          <> showDefault
          <> help "Process acceleration noise standard deviation"
      )
    <*> option
      auto
      ( long "obs-std"
          <> metavar "DOUBLE"
          <> value (kfObsStd defaultKalmanConfig)
          <> showDefault
          <> help "Radar position observation noise standard deviation"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "kalman-filter" kalmanConfigParser
  runWith opts cfg
