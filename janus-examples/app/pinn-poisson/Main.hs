module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.PINNPoisson (PINNConfig (..), defaultPINNConfig, runWith)
import Options.Applicative

pinnConfigParser :: Parser PINNConfig
pinnConfigParser =
  PINNConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (pinnSteps defaultPINNConfig)
          <> showDefault
          <> help "Number of Adam PINN training iterations"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (pinnLearningRate defaultPINNConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "pinn-poisson" pinnConfigParser
  runWith opts cfg
