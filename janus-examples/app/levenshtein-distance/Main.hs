-- | Executable entry point for the Janus Levenshtein Distance example.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import qualified Janus.Examples.LevenshteinDistance as Example
import Options.Applicative
  ( Parser,
    help,
    long,
    metavar,
    optional,
    strOption,
  )

levOptsParser :: Parser Example.LevenshteinOpts
levOptsParser =
  Example.LevenshteinOpts
    <$> optional
      ( strOption
          ( long "string-a"
              <> metavar "STR"
              <> help "First input string for single-pair edit distance"
          )
      )
    <*> optional
      ( strOption
          ( long "string-b"
              <> metavar "STR"
              <> help "Second input string for single-pair edit distance"
          )
      )
    <*> optional
      ( strOption
          ( long "query"
              <> metavar "WORD"
              <> help "Query word for nearest-word dictionary lookup"
          )
      )
    <*> optional
      ( strOption
          ( long "dict"
              <> metavar "FILE"
              <> help "Optional dictionary file path (default: /usr/share/dict/words with embedded fallback)"
          )
      )

main :: IO ()
main = do
  (opts, levOpts) <- parseCommonOpts "levenshtein-distance" levOptsParser
  Example.runWithOpts opts levOpts
