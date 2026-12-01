module Main (main) where

import Data.Maybe (fromMaybe)
import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.MD
  ( MDConfig (..),
    defaultMDConfig,
    runWith,
  )
import Options.Applicative

data MDCLI = MDCLI
  { cliParticles :: !(Maybe Int),
    cliSteps :: !(Maybe Int),
    cliDt :: !(Maybe Double),
    cliBox :: !(Maybe Double),
    cliTemp :: !(Maybe Double)
  }

cliParser :: Parser MDCLI
cliParser =
  MDCLI
    <$> optional
      ( option
          auto
          ( long "particles"
              <> metavar "INT"
              <> help "Number of Lennard-Jones particles N (default: 16)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "steps"
              <> metavar "INT"
              <> help "Number of Velocity-Verlet steps (default: 160)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "dt"
              <> metavar "DOUBLE"
              <> help "Integration time step dt (default: 0.003)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "box"
              <> metavar "DOUBLE"
              <> help "Periodic square box length L (default: 6.4)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "temp"
              <> metavar "DOUBLE"
              <> help "Initial velocity variance temperature scale (default: 0.45)"
          )
      )

main :: IO ()
main = do
  (opts, extra) <- parseCommonOpts "md" cliParser
  let def = defaultMDConfig
      cfg =
        def
          { mdParticles = fromMaybe (mdParticles def) (cliParticles extra),
            mdSteps = fromMaybe (mdSteps def) (cliSteps extra),
            mdDt = fromMaybe (mdDt def) (cliDt extra),
            mdBoxLength = fromMaybe (mdBoxLength def) (cliBox extra),
            mdInitTemp = fromMaybe (mdInitTemp def) (cliTemp extra)
          }
  runWith opts cfg
