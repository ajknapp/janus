-- | Executable entry point for the Janus Connectionist Temporal
-- Classification (CTC) example.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import qualified Janus.Examples.CTC as Example

main :: IO ()
main = do
  (opts, ()) <- parseCommonOpts "ctc" (pure ())
  Example.run opts
