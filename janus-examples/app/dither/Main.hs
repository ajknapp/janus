module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Dither
  ( DitherConfig (..),
    defaultDitherConfig,
    runWith,
  )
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

ditherConfigParser :: Parser DitherConfig
ditherConfigParser =
  DitherConfig
    <$> option
      auto
      ( long "width"
          <> metavar "INT"
          <> value (dcWidth defaultDitherConfig)
          <> showDefault
          <> help "Image width in pixels"
      )
    <*> option
      auto
      ( long "height"
          <> metavar "INT"
          <> value (dcHeight defaultDitherConfig)
          <> showDefault
          <> help "Image height in pixels"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "dither" ditherConfigParser
  runWith opts cfg
