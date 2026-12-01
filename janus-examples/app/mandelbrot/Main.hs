module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Mandelbrot
  ( MandelbrotConfig (..),
    defaultMandelbrotConfig,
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

mandelbrotConfigParser :: Parser MandelbrotConfig
mandelbrotConfigParser =
  MandelbrotConfig
    <$> option
      auto
      ( long "width"
          <> metavar "INT"
          <> value (mcWidth defaultMandelbrotConfig)
          <> showDefault
          <> help "Image width in pixels"
      )
    <*> option
      auto
      ( long "height"
          <> metavar "INT"
          <> value (mcHeight defaultMandelbrotConfig)
          <> showDefault
          <> help "Image height in pixels"
      )
    <*> option
      auto
      ( long "max-iter"
          <> metavar "INT"
          <> value (mcMaxIter defaultMandelbrotConfig)
          <> showDefault
          <> help "Maximum escape iterations per pixel"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "mandelbrot" mandelbrotConfigParser
  runWith opts cfg
