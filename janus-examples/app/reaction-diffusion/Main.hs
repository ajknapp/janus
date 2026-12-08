module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ReactionDiffusion (RDConfig (..), defaultRDConfig, runWith)
import Options.Applicative

rdConfigParser :: Parser RDConfig
rdConfigParser =
  RDConfig
    <$> option
      auto
      ( long "du"
          <> metavar "DOUBLE"
          <> value (rdDu defaultRDConfig)
          <> showDefault
          <> help "Diffusion coefficient D_u"
      )
    <*> option
      auto
      ( long "dv"
          <> metavar "DOUBLE"
          <> value (rdDv defaultRDConfig)
          <> showDefault
          <> help "Diffusion coefficient D_v"
      )
    <*> option
      auto
      ( long "feed"
          <> metavar "DOUBLE"
          <> value (rdFeed defaultRDConfig)
          <> showDefault
          <> help "Gray-Scott feed rate F"
      )
    <*> option
      auto
      ( long "kill"
          <> metavar "DOUBLE"
          <> value (rdKill defaultRDConfig)
          <> showDefault
          <> help "Gray-Scott kill rate k"
      )
    <*> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (rdDt defaultRDConfig)
          <> showDefault
          <> help "Explicit Euler time step dt"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (rdSteps defaultRDConfig)
          <> showDefault
          <> help "Number of reaction-diffusion time steps"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "reaction-diffusion" rdConfigParser
  runWith opts cfg
