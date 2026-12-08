module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.FFTConvDeblur (DeblurConfig (..), defaultDeblurConfig, runWith)
import Options.Applicative

deblurConfigParser :: Parser DeblurConfig
deblurConfigParser =
  DeblurConfig
    <$> option
      auto
      ( long "psf-sigma"
          <> metavar "DOUBLE"
          <> value (dbPsfSigma defaultDeblurConfig)
          <> showDefault
          <> help "Gaussian point-spread-function width sigma (pixels)"
      )
    <*> option
      auto
      ( long "noise-std"
          <> metavar "DOUBLE"
          <> value (dbNoiseStd defaultDeblurConfig)
          <> showDefault
          <> help "Additive Gaussian image noise standard deviation"
      )
    <*> option
      auto
      ( long "wiener-reg"
          <> metavar "DOUBLE"
          <> value (dbWienerReg defaultDeblurConfig)
          <> showDefault
          <> help "Wiener deconvolution noise-to-signal regularization"
      )
    <*> option
      auto
      ( long "tv-weight"
          <> metavar "DOUBLE"
          <> value (dbTVWeight defaultDeblurConfig)
          <> showDefault
          <> help "Total-variation regularization weight"
      )
    <*> option
      auto
      ( long "tv-steps"
          <> metavar "INT"
          <> value (dbTVSteps defaultDeblurConfig)
          <> showDefault
          <> help "Number of AD Total-Variation Adam steps"
      )
    <*> option
      auto
      ( long "tv-lr"
          <> metavar "DOUBLE"
          <> value (dbTVLR defaultDeblurConfig)
          <> showDefault
          <> help "Adam learning rate for TV deblurring"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "fft-conv-deblur" deblurConfigParser
  runWith opts cfg
