module Main (main) where

import Data.Maybe (fromMaybe)
import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Schrodinger
  ( SchrodingerConfig (..),
    defaultSchrodingerConfig,
    runWith,
  )
import Options.Applicative

data SchrodingerCLI = SchrodingerCLI
  { cliGrid :: !(Maybe Int),
    cliSteps :: !(Maybe Int),
    cliDt :: !(Maybe Double),
    cliDomain :: !(Maybe Double),
    cliBarrier :: !(Maybe Double)
  }

cliParser :: Parser SchrodingerCLI
cliParser =
  SchrodingerCLI
    <$> optional
      ( option
          auto
          ( long "grid"
              <> metavar "INT"
              <> help "Power-of-2 grid size N for N x N domain (default: 64)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "steps"
              <> metavar "INT"
              <> help "Number of split-step propagation steps (default: 10)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "dt"
              <> metavar "DOUBLE"
              <> help "Time step size dt (default: 0.09)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "domain"
              <> metavar "DOUBLE"
              <> help "Spatial box side length L (default: 16.0)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "barrier"
              <> metavar "DOUBLE"
              <> help "Double-slit barrier height V0 (default: 22.0)"
          )
      )

main :: IO ()
main = do
  (opts, extra) <- parseCommonOpts "schrodinger" cliParser
  let def = defaultSchrodingerConfig
      cfg =
        def
          { scGridSize = fromMaybe (scGridSize def) (cliGrid extra),
            scSteps = fromMaybe (scSteps def) (cliSteps extra),
            scDt = fromMaybe (scDt def) (cliDt extra),
            scDomainLen = fromMaybe (scDomainLen def) (cliDomain extra),
            scBarrierHeight = fromMaybe (scBarrierHeight def) (cliBarrier extra)
          }
  runWith opts cfg
