-- | Executable entry point for the @quaternions@ example.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import qualified Janus.Examples.Quaternions as Example

main :: IO ()
main = do
  (opts, ()) <- parseCommonOpts "quaternions" (pure ())
  Example.run opts
