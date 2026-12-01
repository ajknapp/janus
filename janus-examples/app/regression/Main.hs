module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.Regression
  ( RegressionConfig (..),
    defaultRegressionConfig,
    runRegression,
  )
import Options.Applicative
  ( Parser,
    eitherReader,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )
import Text.Read (readEither)

parseFiniteDouble :: String -> (Double -> Bool) -> String -> String -> Either String Double
parseFiniteDouble flagName predOk desc raw =
  case readEither raw of
    Left _ ->
      Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected a finite floating-point number.")
    Right v
      | isNaN v || isInfinite v || not (predOk v) ->
          Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected a finite number " ++ desc ++ ".")
      | otherwise -> Right (if v == 0.0 then 0.0 else v)

parsePositiveDouble :: String -> String -> Either String Double
parsePositiveDouble flagName = parseFiniteDouble flagName (> 0.0) "> 0"

parseNonNegDouble :: String -> String -> Either String Double
parseNonNegDouble flagName = parseFiniteDouble flagName (>= 0.0) ">= 0"

regressionConfigParser :: Parser RegressionConfig
regressionConfigParser =
  RegressionConfig
    <$> option
      (eitherReader (parseNonNegDouble "sigma"))
      ( long "sigma"
          <> metavar "FLOAT"
          <> value (rcNoiseSigma defaultRegressionConfig)
          <> showDefault
          <> help "Observation Gaussian noise standard deviation (>= 0)"
      )
    <*> option
      (eitherReader (parsePositiveDouble "lengthscale"))
      ( long "lengthscale"
          <> metavar "FLOAT"
          <> value (rcRbfLengthscale defaultRegressionConfig)
          <> showDefault
          <> help "RBF kernel lengthscale (> 0)"
      )
    <*> option
      (eitherReader (parseNonNegDouble "rbf-lambda"))
      ( long "rbf-lambda"
          <> metavar "FLOAT"
          <> value (rcRbfLambda defaultRegressionConfig)
          <> showDefault
          <> help "Ridge regularization for RBF kernel regression (>= 0)"
      )
    <*> option
      (eitherReader (parseNonNegDouble "basis-lambda"))
      ( long "basis-lambda"
          <> metavar "FLOAT"
          <> value (rcBasisLambda defaultRegressionConfig)
          <> showDefault
          <> help "Ridge regularization for Fourier + linear basis regression (>= 0)"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "regression" regressionConfigParser
  _ <- runRegression opts cfg
  pure ()
