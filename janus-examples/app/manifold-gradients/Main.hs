module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ManifoldGradients
  ( ManifoldConfig (..),
    defaultManifoldConfig,
    runManifoldGradients,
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

parseBoundedSteps :: String -> String -> Either String Int
parseBoundedSteps flagName raw =
  case readEither raw of
    Left _ ->
      Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
    Right n
      | n < 1 || n > 100000 ->
          Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
      | otherwise -> Right n

manifoldConfigParser :: Parser ManifoldConfig
manifoldConfigParser =
  ManifoldConfig
    <$> option
      (eitherReader (parsePositiveDouble "step-size"))
      ( long "step-size"
          <> long "lr"
          <> metavar "FLOAT"
          <> value (mgStepSize defaultManifoldConfig)
          <> showDefault
          <> help "Riemannian gradient descent step size (> 0)"
      )
    <*> option
      (eitherReader (parseBoundedSteps "steps"))
      ( long "steps"
          <> metavar "INT"
          <> value (mgSteps defaultManifoldConfig)
          <> showDefault
          <> help "Number of Riemannian gradient descent steps in [1, 100000]"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "manifold-gradients" manifoldConfigParser
  _ <- runManifoldGradients opts cfg
  pure ()
