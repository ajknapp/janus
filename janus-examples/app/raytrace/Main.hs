module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Raytrace
  ( RaytraceConfig (..),
    defaultRaytraceConfig,
    runWith,
  )
import Options.Applicative

raytraceConfigParser :: Parser RaytraceConfig
raytraceConfigParser =
  RaytraceConfig
    <$> option
      auto
      ( long "width"
          <> metavar "INT"
          <> value (rcWidth defaultRaytraceConfig)
          <> showDefault
          <> help "Image width in pixels"
      )
    <*> option
      auto
      ( long "height"
          <> metavar "INT"
          <> value (rcHeight defaultRaytraceConfig)
          <> showDefault
          <> help "Image height in pixels"
      )
    <*> option
      auto
      ( long "samples"
          <> metavar "INT"
          <> value (rcSamples defaultRaytraceConfig)
          <> showDefault
          <> help "Monte Carlo samples per pixel"
      )
    <*> option
      auto
      ( long "bounces"
          <> metavar "INT"
          <> value (rcMaxBounces defaultRaytraceConfig)
          <> showDefault
          <> help "Maximum path bounce depth"
      )
    <*> option
      auto
      ( long "max-steps"
          <> metavar "INT"
          <> value (rcMaxMarchSteps defaultRaytraceConfig)
          <> showDefault
          <> help "Maximum sphere-tracing steps per ray"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "raytrace" raytraceConfigParser
  runWith opts cfg
