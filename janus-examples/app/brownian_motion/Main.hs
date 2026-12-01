module Main (main) where

import Janus.Examples.BrownianMotion
  ( BrownianConfig (..),
    defaultBrownianConfig,
    runWith,
  )
import Janus.Examples.Common.CLI (parseCommonOpts)
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )

brownianConfigParser :: Parser BrownianConfig
brownianConfigParser =
  BrownianConfig
    <$> option
      auto
      ( long "points-1d"
          <> metavar "INT"
          <> value (bcPoints1D defaultBrownianConfig)
          <> showDefault
          <> help "Number of 1D Brownian bridge evaluation points on [0, 1]"
      )
    <*> option
      auto
      ( long "levels-1d"
          <> metavar "INT"
          <> value (bcLevels1D defaultBrownianConfig)
          <> showDefault
          <> help "Number of dyadic levels for the 1D Brownian bridge"
      )
    <*> option
      auto
      ( long "grid-2d"
          <> metavar "INT"
          <> value (bcGridSize2D defaultBrownianConfig)
          <> showDefault
          <> help "Side length of the 2D Brownian sheet grid"
      )
    <*> option
      auto
      ( long "levels-2d"
          <> metavar "INT"
          <> value (bcLevels2D defaultBrownianConfig)
          <> showDefault
          <> help "Number of dyadic levels per axis for the 2D Brownian sheet"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "brownian_motion" brownianConfigParser
  runWith opts cfg
