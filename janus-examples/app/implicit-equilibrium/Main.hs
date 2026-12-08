module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ImplicitEquilibrium (ImplicitEqConfig (..), defaultImplicitEqConfig, runWith)
import Options.Applicative

implicitEqConfigParser :: Parser ImplicitEqConfig
implicitEqConfigParser =
  ImplicitEqConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (iecSteps defaultImplicitEqConfig)
          <> showDefault
          <> help "Number of inverse identification Adam steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (iecLearningRate defaultImplicitEqConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "implicit-equilibrium" implicitEqConfigParser
  runWith opts cfg
