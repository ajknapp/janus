{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Levenshtein (minimum edit) distance dynamic programming in @Janus.Tensor@
-- (ported from Dex @levenshtein-distance.dx@).
--
-- Strings are encoded directly as 'Int32' code-point tables over dynamic
-- 'IxDyn' (supporting 0-length empty strings natively without null padding).
module Janus.Examples.LevenshteinDistance
  ( LevenshteinOpts (..),
    encodeString,
    encodeStringPadded,
    embeddedDictionary,
    cleanDictLines,
    loadDictionary,
    levenshteinPairDP,
    levenshteinBatch,
    levenshteinDistance,
    levenshteinDistancesBatch,
    nearestWord,
    runWithOpts,
    run,
  )
where

import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Char (isAscii, isControl, isSpace, ord)
import Data.Int (Int32, Int64)
import Data.List (minimumBy, nub)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Storable as VS
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (writeStringCSV)
import Janus.Examples.Common.Tensor (minE)
import Janus.Tensor
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (readFile')
import System.IO.Error (catchIOError)

data LevenshteinOpts = LevenshteinOpts
  { levStringA :: !(Maybe String),
    levStringB :: !(Maybe String),
    levQuery :: !(Maybe String),
    levDictPath :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

encodeString :: String -> VS.Vector Int32
encodeString = VS.fromList . map (fromIntegral . ord)

encodeStringPadded :: String -> VS.Vector Int32
encodeStringPadded s = encodeString s <> VS.singleton 0

-- | Single Wagner-Fischer cell update @dp[i, j] = min(del+1, ins+1, sub+cost)@.
dpUpdateCell ::
  (IxSet r, IxSet c) =>
  MTab s ('IxProd r c) Int32 ->
  IxExpr r ->
  IxExpr r ->
  IxExpr c ->
  IxExpr c ->
  Expr Int32 ->
  Expr Int32 ->
  TensorST s ()
dpUpdateCell dp i iPrev j jPrev chA chB = do
  let m = liveMTab dp
      cost = select (chA .== chB) (0 :: Expr Int32) 1
      del = (m ! ixPair iPrev j) + 1
      ins = (m ! ixPair i jPrev) + 1
      sub = (m ! ixPair iPrev jPrev) + cost
  writeMTab dp (ixPair i j) (minE (minE del ins) sub)

-- | Full @(m + 1) x (n + 1)@ Levenshtein DP table in 'TensorST', accepting
-- exact 0-or-more-length dynamic string tables @'IxDyn "M"@ and @'IxDyn "N"@.
levenshteinPairDP ::
  Tab ('IxDyn "M") (Expr Int32) ->
  Tab ('IxDyn "N") (Expr Int32) ->
  Tab ('IxProd ('IxDyn "M1") ('IxDyn "N1")) (Expr Int32)
levenshteinPairDP strA strB = runTensorST $ do
  dp <- newMTab (forIx (\p -> select (ixOrd (ixFst p) .== 0) (castT (ixOrd (ixSnd p))) (select (ixOrd (ixSnd p) .== 0) (castT (ixOrd (ixFst p))) 0)))
  forST_ @('IxDyn "M1") $ \i ->
    whenST (ixOrd i .> 0) $ do
      let iPrev = ixFromOrd @('IxDyn "M1") (ixOrd i - 1)
          chA = strA ! ixFromOrd @('IxDyn "M") (ixOrd i - 1)
      forST_ @('IxDyn "N1") $ \j ->
        whenST (ixOrd j .> 0) $
          let jPrev = ixFromOrd @('IxDyn "N1") (ixOrd j - 1)
              chB = strB ! ixFromOrd @('IxDyn "N") (ixOrd j - 1)
           in dpUpdateCell dp i iPrev j jPrev chA chB
  freezeMTab dp

-- | Batched dictionary Levenshtein distances from a query to @K@ words.
levenshteinBatch ::
  Tab ('IxDyn "Q") (Expr Int32) ->
  Tab ('IxProd ('IxDyn "K") ('IxDyn "W")) (Expr Int32) ->
  Tab ('IxDyn "K") (Expr Int64) ->
  Tab ('IxDyn "K") (Expr Int32)
levenshteinBatch queryTab dictTab dictLens = runTensorST $ do
  dists <- newMTab (forIx @('IxDyn "K") (const (0 :: Expr Int32)))
  dp <- newMTab (forIx (\p -> select (ixOrd (ixFst p) .== 0) (castT (ixOrd (ixSnd p))) (select (ixOrd (ixSnd p) .== 0) (castT (ixOrd (ixFst p))) 0)))
  let lastQ = ixFromOrd @('IxDyn "Q1") (shapeSize @('IxDyn "Q1") - 1)
  forST_ @('IxDyn "K") $ \k -> do
    let nK = dictLens ! k
    forST_ @('IxDyn "Q1") $ \i ->
      whenST (ixOrd i .> 0) $ do
        let iPrev = ixFromOrd @('IxDyn "Q1") (ixOrd i - 1)
            qCh = queryTab ! ixFromOrd @('IxDyn "Q") (ixOrd i - 1)
        forST_ @('IxDyn "W1") $ \j ->
          whenST (ixOrd j .> 0 .&& ixOrd j .<= nK) $
            let jPrev = ixFromOrd @('IxDyn "W1") (ixOrd j - 1)
             in dpUpdateCell dp i iPrev j jPrev qCh (dictTab ! ixPair k (ixFromOrd @('IxDyn "W") (ixOrd j - 1)))
    writeMTab dists k (liveMTab dp ! ixPair lastQ (ixFromOrd nK))
  freezeMTab dists

levenshteinDistance :: CommonOpts -> CBuildConfig -> String -> String -> IO Int
levenshteinDistance opts bCfg strA strB = do
  let (m, n) = (length strA, length strB)
      dEnv = bindDim "N1" (n + 1) . bindDim "M1" (m + 1) . bindDim "N" n . bindDim "M" m $ emptyDimEnv
  dpOut <- runTensorWith opts bCfg dEnv levenshteinPairDP (encodeString strA) (encodeString strB)
  pure (fromIntegral (dpOut VS.! (m * (n + 1) + n)))

levenshteinDistancesBatch :: CommonOpts -> CBuildConfig -> String -> [String] -> IO [Int]
levenshteinDistancesBatch _ _ _ [] = pure []
levenshteinDistancesBatch opts bCfg query dictWords = do
  let wMax = maximum (map length dictWords)
      padWord w = map (fromIntegral . ord) w ++ replicate (wMax - length w) 0
      dictMat = VS.fromList (concatMap padWord dictWords)
      dictLens = VS.fromList (map (fromIntegral . length) dictWords)
      dEnv =
        bindDim "W1" (wMax + 1)
          . bindDim "W" wMax
          . bindDim "K" (length dictWords)
          . bindDim "Q1" (length query + 1)
          . bindDim "Q" (length query)
          $ emptyDimEnv
  map fromIntegral . VS.toList <$> runTensorWith opts bCfg dEnv levenshteinBatch (encodeString query) dictMat dictLens

nearestWord :: CommonOpts -> CBuildConfig -> String -> [String] -> IO (String, Int)
nearestWord _ _ _ [] = pure ("", 0)
nearestWord opts bCfg query dictWords =
  minimumBy (comparing snd) . zip dictWords <$> levenshteinDistancesBatch opts bCfg query dictWords

embeddedDictionary :: [String]
embeddedDictionary =
  words $
    unwords
      [ "algorithm algorithms alignment algebra apple apply array autumn backend banana benjamin berry birthday bitten block",
        "brownian buffer cache carlo chain chart cherry church cipher color compile curry descent dictionary digest distance",
        "dither double drawn dynamic east edge edit example filter fitting flaw float fluid forest friday function functor",
        "gambol gradient grape graph gumbo hash haskell hello hitting holiday horse house image index input integer isomorphism",
        "janus kernel kitchen kitten knitting lambda language lattice lawn lemon letter levenshtein light line mandelbrot",
        "manifold markov matrix melon memory mitten monad monday monoid monte mouse mouth neural node north number optic orange",
        "output parallel particle path peach pear pixel plot plum prism program programming quantum quaternion random ray",
        "regression sample saturday scalar scatter search seed semiring sequence setting signal simple single sitting south",
        "sphere spring state step stream string strings summer sunday swarm table tensor thursday today tomorrow trace tree",
        "tuesday turing value vector walk wall water wave wednesday west winter word words world written yesterday"
      ]

cleanDictLines :: String -> [String]
cleanDictLines =
  take 2000
    . nub
    . filter (\w -> not (null w) && length w <= 48 && all (\c -> isAscii c && not (isControl c) && not (isSpace c)) w)
    . map (reverse . dropWhile isSpace . reverse . dropWhile isSpace)
    . lines

loadDictionary :: Maybe FilePath -> IO (String, [String])
loadDictionary Nothing = do
  let candidate = "/usr/share/dict/words"
  exists <- doesFileExist candidate
  if not exists
    then pure ("embedded", embeddedDictionary)
    else
      ( do
          cleaned <- cleanDictLines <$> readFile' candidate
          n <- evaluate (length cleaned)
          pure (if n == 0 then ("embedded", embeddedDictionary) else ("system_dict", cleaned))
      )
        `catchIOError` (\_ -> pure ("embedded", embeddedDictionary))
loadDictionary (Just path) = do
  exists <- doesFileExist path
  when (not exists) $ ioError (userError ("levenshtein-distance: dictionary file not found: " ++ path))
  cleaned <- cleanDictLines <$> readFile' path
  n <- evaluate (length cleaned)
  when (n == 0) $ ioError (userError ("levenshtein-distance: dictionary file contains no valid ASCII words: " ++ path))
  pure ("custom_dict", cleaned)

runWithOpts :: CommonOpts -> LevenshteinOpts -> IO ()
runWithOpts opts levOpts = do
  mLoadedDict <- maybe (pure Nothing) (fmap Just . loadDictionary . Just) (levDictPath levOpts)
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  case (levStringA levOpts, levStringB levOpts) of
    (Just a, mB) -> runExplicitPair outDir bCfg a (fromMaybe "" mB)
    (Nothing, Just b) -> runExplicitPair outDir bCfg "" b
    (Nothing, Nothing) -> runFullDemo outDir bCfg mLoadedDict
  where
    runExplicitPair outDir bCfg a b = do
      d <- levenshteinDistance opts bCfg a b
      writeStringCSV (outDir </> "levenshtein_pairs.csv") ["source", "target", "distance"] [[a, b, show d]]
      putStrLn "Levenshtein Distance (Janus TensorST)"
      putStrLn ("distance (" ++ show a ++ " -> " ++ show b ++ "): " ++ show d)

    runFullDemo outDir bCfg mLoadedDict = do
      (dictSrc, dictWords) <- maybe (loadDictionary Nothing) pure mLoadedDict
      let benchPairs =
            [ ("kitten", "sitting"), ("saturday", "sunday"), ("hello", "hello"),
              ("", ""), ("", "abc"), ("abc", ""), ("flaw", "lawn"), ("gumbo", "gambol")
            ]
      dists <- mapM (uncurry (levenshteinDistance opts bCfg)) benchPairs
      let dAt k = case drop k dists of (v : _) -> v; [] -> 0
          (dKitten, dSaturday, dIdentical, dEmptyBoth, dEmptyLeft, dEmptyRight, dFlaw, dGumbo) =
            (dAt 0, dAt 1, dAt 2, dAt 3, dAt 4, dAt 5, dAt 6, dAt 7)
      symMismatches <-
        length . filter id
          <$> mapM (\(a, b) -> (/=) <$> levenshteinDistance opts bCfg a b <*> levenshteinDistance opts bCfg b a)
            [("kitten", "sitting"), ("saturday", "sunday"), ("flaw", "lawn"), ("", "abc")]
      triViolations <-
        length . filter id
          <$> mapM (\(a, b, c) -> (\dac dab dbc -> dac > dab + dbc) <$> levenshteinDistance opts bCfg a c <*> levenshteinDistance opts bCfg a b <*> levenshteinDistance opts bCfg b c)
            [("kitten", "mitten", "sitting"), ("saturday", "monday", "sunday"), ("flaw", "lawn", "drawn")]
      let queries = maybe ["algoritm", "tensr", "haskel", "gradiant", "benjamn", "janus"] pure (levQuery levOpts)
      nearestResults <- mapM (\q -> (\(w, d) -> (q, w, d)) <$> nearestWord opts bCfg q dictWords) queries
      writeStringCSV (outDir </> "levenshtein_pairs.csv") ["source", "target", "distance"] [[a, b, show d] | ((a, b), d) <- zip benchPairs dists]
      writeStringCSV (outDir </> "levenshtein_nearest.csv") ["query", "nearest_word", "distance", "dictionary_source", "dictionary_size"] [[q, w, show d, dictSrc, show (length dictWords)] | (q, w, d) <- nearestResults]
      putStrLn "Levenshtein Distance (Janus TensorST)"
      putStrLn ("dictionary_source = " ++ dictSrc)
      putStrLn ("dictionary_size = " ++ show (length dictWords))
      putStrLn ("kitten -> sitting: " ++ show dKitten)
      putStrLn ("saturday -> sunday: " ++ show dSaturday)
      putStrLn ("identical (\"hello\" -> \"hello\"): " ++ show dIdentical)
      putStrLn ("empty (\"\" -> \"\"): " ++ show dEmptyBoth)
      putStrLn ("empty_left (\"\" -> \"abc\"): " ++ show dEmptyLeft)
      putStrLn ("empty_right (\"abc\" -> \"\"): " ++ show dEmptyRight)
      putStrLn ("edit (\"flaw\" -> \"lawn\"): " ++ show dFlaw)
      putStrLn ("edit (\"gumbo\" -> \"gambol\"): " ++ show dGumbo)
      putStrLn ("symmetry_mismatches = " ++ show symMismatches)
      putStrLn ("triangle_violations = " ++ show triViolations)
      mapM_ (\(q, w, d) -> putStrLn ("nearest (" ++ show q ++ " -> " ++ show w ++ "): " ++ show d)) nearestResults

run :: CommonOpts -> IO ()
run opts = runWithOpts opts (LevenshteinOpts Nothing Nothing Nothing Nothing)
