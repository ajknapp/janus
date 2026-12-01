module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.SGD
  ( SGDConfig (..),
    defaultSGDConfig,
    runSGD,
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

parseStepSizeDouble :: String -> String -> Either String Double
parseStepSizeDouble flagName =
  parseFiniteDouble flagName (\v -> v > 0.0 && v <= 100.0) "in (0, 100]"

parseDecayDouble :: String -> Either String Double
parseDecayDouble =
  parseFiniteDouble "decay" (\v -> v >= 0.0 && v < 1.0) "in [0, 1)"

parseNonNegDouble :: String -> String -> Either String Double
parseNonNegDouble flagName = parseFiniteDouble flagName (>= 0.0) ">= 0"

parseBoundedSteps :: String -> String -> Either String Int
parseBoundedSteps flagName raw =
  case readEither raw of
    Left _ ->
      Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
    Right n
      | n < 1 || n > 100000 ->
          Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
      | otherwise -> Right n

sgdConfigParser :: Parser SGDConfig
sgdConfigParser =
  SGDConfig
    <$> option
      (eitherReader (parseStepSizeDouble "step-size"))
      ( long "step-size"
          <> long "lr"
          <> metavar "FLOAT"
          <> value (sgdStepSize defaultSGDConfig)
          <> showDefault
          <> help "SGD learning rate / step size in (0, 100]"
      )
    <*> option
      (eitherReader parseDecayDouble)
      ( long "decay"
          <> metavar "FLOAT"
          <> value (sgdDecay defaultSGDConfig)
          <> showDefault
          <> help "Momentum decay factor in [0, 1)"
      )
    <*> option
      (eitherReader (parseBoundedSteps "steps"))
      ( long "steps"
          <> metavar "INT"
          <> value (sgdSteps defaultSGDConfig)
          <> showDefault
          <> help "Number of SGD optimization steps in [1, 100000]"
      )
    <*> option
      (eitherReader (parseNonNegDouble "noise-sigma"))
      ( long "noise-sigma"
          <> metavar "FLOAT"
          <> value (sgdNoiseSigma defaultSGDConfig)
          <> showDefault
          <> help "Observation Gaussian noise standard deviation (>= 0)"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "sgd" sgdConfigParser
  _ <- runSGD opts cfg
  pure ()
