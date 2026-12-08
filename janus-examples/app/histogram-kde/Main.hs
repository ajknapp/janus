module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.HistogramKDE (KDEConfig (..), defaultKDEConfig, runWith)
import Options.Applicative

kdeConfigParser :: Parser KDEConfig
kdeConfigParser =
  KDEConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (kdeSteps defaultKDEConfig)
          <> showDefault
          <> help "Number of leave-one-out KDE bandwidth gradient descent steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (kdeLearningRate defaultKDEConfig)
          <> showDefault
          <> help "Bandwidth gradient descent step size"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "histogram-kde" kdeConfigParser
  runWith opts cfg
