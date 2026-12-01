module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Sierpinski
  ( SierpinskiConfig (..),
    defaultSierpinskiConfig,
    runWith,
  )
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    short,
    showDefault,
    value,
  )

sierpinskiConfigParser :: Parser SierpinskiConfig
sierpinskiConfigParser =
  SierpinskiConfig
    <$> option
      auto
      ( long "steps"
          <> short 'n'
          <> metavar "INT"
          <> value (scSteps defaultSierpinskiConfig)
          <> showDefault
          <> help "Number of Chaos Game IFS steps"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "sierpinski" sierpinskiConfigParser
  runWith opts cfg
