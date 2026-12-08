module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.InverseNewton (InverseNewtonConfig (..), defaultInverseNewtonConfig, runWith)
import Options.Applicative

inverseNewtonConfigParser :: Parser InverseNewtonConfig
inverseNewtonConfigParser =
  InverseNewtonConfig
    <$> option
      auto
      ( long "max-steps"
          <> metavar "INT"
          <> value (incMaxSteps defaultInverseNewtonConfig)
          <> showDefault
          <> help "Maximum number of exact second-order Newton iterations"
      )
    <*> option
      auto
      ( long "tol"
          <> metavar "DOUBLE"
          <> value (incTol defaultInverseNewtonConfig)
          <> showDefault
          <> help "Gradient norm convergence tolerance"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "inverse-newton" inverseNewtonConfigParser
  runWith opts cfg
