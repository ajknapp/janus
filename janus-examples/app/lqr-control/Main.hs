module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.LQRControl (LQRConfig (..), defaultLQRConfig, runWith)
import Options.Applicative

lqrConfigParser :: Parser LQRConfig
lqrConfigParser =
  LQRConfig
    <$> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (lqrDt defaultLQRConfig)
          <> showDefault
          <> help "Discretization time step dt"
      )
    <*> option
      auto
      ( long "q-pos"
          <> metavar "DOUBLE"
          <> value (lqrQPos defaultLQRConfig)
          <> showDefault
          <> help "Cart position quadratic state penalty"
      )
    <*> option
      auto
      ( long "q-theta"
          <> metavar "DOUBLE"
          <> value (lqrQTheta defaultLQRConfig)
          <> showDefault
          <> help "Pendulum angle quadratic state penalty"
      )
    <*> option
      auto
      ( long "r-ctrl"
          <> metavar "DOUBLE"
          <> value (lqrRCtrl defaultLQRConfig)
          <> showDefault
          <> help "Control effort quadratic penalty R"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "lqr-control" lqrConfigParser
  runWith opts cfg
