module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ConjugateGradientPDE (CGPDEConfig (..), defaultCGPDEConfig, runWith)
import Options.Applicative

cgPDEConfigParser :: Parser CGPDEConfig
cgPDEConfigParser =
  CGPDEConfig
    <$> option
      auto
      ( long "kappa"
          <> metavar "DOUBLE"
          <> value (cgKappa defaultCGPDEConfig)
          <> showDefault
          <> help "Screening parameter kappa in (-Delta + kappa^2) u = f"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "conjugate-gradient-pde" cgPDEConfigParser
  runWith opts cfg
