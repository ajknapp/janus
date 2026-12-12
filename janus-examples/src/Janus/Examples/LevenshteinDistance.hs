{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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
    runTensorMultiWith,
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
  (IxSet r, IxSet c, STCanAccessMTab scope sCur sTab) =>
  MTab sTab (IxProd r c) Int32 ->
  IxExpr r ->
  IxExpr r ->
  IxExpr c ->
  IxExpr c ->
  Expr Int32 ->
  Expr Int32 ->
  TensorSTM scope sCur ()
dpUpdateCell dp i iPrev j jPrev chA chB = do
  let m = liveMTab dp
      cost = select (chA .== chB) (0 :: Expr Int32) 1
      del = (m ! IxPair iPrev j) + 1
      ins = (m ! IxPair i jPrev) + 1
      sub = (m ! IxPair iPrev jPrev) + cost
  writeMTab dp (IxPair i j) (minE (minE del ins) sub)

-- | Full @(m + 1) x (n + 1)@ Levenshtein DP table in 'TensorST' using
-- anti-diagonal wavefront parallelism ('parForST_' across every diagonal
-- @d = i + j@ so all independent cells on each wavefront execute concurrently
-- on CPU Argobots and CUDA), accepting exact 0-or-more-length dynamic string
-- tables @IxDyn "M"@ and @IxDyn "N"@.
levenshteinPairDP ::
  Tab (IxDyn "M") (Expr Int32) ->
  Tab (IxDyn "N") (Expr Int32) ->
  TensorTab '[Dyn "M1", Dyn "N1"] (Expr Int32)
levenshteinPairDP strA strB = runTensorST $ do
  let nLen = shapeSize @(IxDyn "N")
  dp <- newMTab (forIx (\(IxPair (IxOrd r) (IxOrd c)) -> select (r .== 0) (castT c) (select (c .== 0) (castT r) 0)))
  forST_ @(IxSum (IxDyn "M") (IxDyn "N")) $ \(IxOrd dOrd) -> do
    let d = dOrd + 2
    parForST_ @(IxDyn "M") $ \i0@(IxOrd i0Ord) -> do
      let i = i0Ord + 1
          j = d - i
      whenST (j .>= 1 .&& j .<= nLen) $ do
        let chA = strA ! i0
            chB = strB ! IxOrd (j - 1)
        dpUpdateCell dp (IxOrd i) (IxOrd i0Ord) (IxOrd j) (IxOrd (j - 1)) chA chB
  freezeMTab dp

-- | 2-row rolling Wagner-Fischer Levenshtein DP inside 'runTensorSTScalar',
-- taking @O(W)@ stack memory so outer 'forIx' runs every word\/pair in parallel
-- across CPU cores (Argobots) and GPU threads (CUDA).
levenshteinRowDP ::
  forall w1 q1.
  (IxSet w1, IxSet q1) =>
  Expr Int64 ->
  (Expr Int64 -> Expr Int32) ->
  Expr Int64 ->
  (Expr Int64 -> Expr Int32) ->
  Expr Int32
levenshteinRowDP qLen chAFn wLen chBFn =
  runTensorSTScalar @Int32 $ do
    prevRow <- newMTab (forIx @w1 (\(IxOrd j) -> castT j :: Expr Int32))
    curRow <- newMTab (forIx @w1 (const (0 :: Expr Int32)))
    forST_ @q1 $ \(IxOrd iOrd) ->
      whenST (iOrd .> 0 .&& iOrd .<= qLen) $ do
        let qCh = chAFn (iOrd - 1)
        writeMTab curRow (IxOrd 0) (castT iOrd)
        forST_ @w1 $ \j@(IxOrd jOrd) ->
          whenST (jOrd .> 0 .&& jOrd .<= wLen) $ do
            let jPrev = IxOrd (jOrd - 1)
                bCh = chBFn (jOrd - 1)
                cost = select (qCh .== bCh) (0 :: Expr Int32) 1
                del = (liveMTab prevRow ! j) + 1
                ins = (liveMTab curRow ! jPrev) + 1
                sub = (liveMTab prevRow ! jPrev) + cost
            writeMTab curRow j (minE (minE del ins) sub)
        forST_ @w1 $ \j@(IxOrd jOrd) ->
          whenST (jOrd .<= wLen) $
            writeMTab prevRow j (liveMTab curRow ! j)
    pure (liveMTab prevRow ! IxOrd wLen)

-- | Parallel batched dictionary Levenshtein distances from a query to @K@ words.
levenshteinBatch ::
  Tab (IxDyn "Q") (Expr Int32) ->
  TensorTab '[Dyn "K", Dyn "W"] (Expr Int32) ->
  Tab (IxDyn "K") (Expr Int64) ->
  Tab (IxDyn "K") (Expr Int32)
levenshteinBatch queryTab dictTab dictLens =
  let qLen = shapeSize @(IxDyn "Q")
   in forIx @(IxDyn "K") $ \k ->
        levenshteinRowDP @(IxDyn "W1") @(IxDyn "Q1")
          qLen
          (\i -> queryTab ! IxOrd i)
          (dictLens ! k)
          (\j -> dictTab ! IxPair k (IxOrd j))

-- | Parallel batched multi-query nearest-word kernel: evaluates all @NumQ * K@
-- edit distances in parallel via 'forIx' and selects each query's nearest
-- dictionary word index and distance on-device via 'argminIx'.
levenshteinNearestMultiBatch ::
  TensorTab '[Dyn "NumQ", Dyn "Q"] (Expr Int32) ->
  Tab (IxDyn "NumQ") (Expr Int64) ->
  TensorTab '[Dyn "K", Dyn "W"] (Expr Int32) ->
  Tab (IxDyn "K") (Expr Int64) ->
  TensorTab '[Dyn "NumQ", Sta 2] (Expr Int32)
levenshteinNearestMultiBatch queriesTab queryLens dictTab dictLens =
  let distMat =
        forIx @(IxProd (IxDyn "NumQ") (IxDyn "K")) $ \(IxPair q k) ->
          levenshteinRowDP @(IxDyn "W1") @(IxDyn "Q1")
            (queryLens ! q)
            (\i -> queriesTab ! IxPair q (IxOrd i))
            (dictLens ! k)
            (\j -> dictTab ! IxPair k (IxOrd j))
   in forIx @(IxProd (IxDyn "NumQ") (IxFin 2)) $ \(IxPair q (IxOrd col)) ->
        let bestIdx = argminIx @(IxDyn "K") (\k -> distMat ! IxPair q k)
         in select (col .== 0) (castT bestIdx) (distMat ! IxPair q (IxOrd bestIdx))

-- | Parallel batched string-pair distance kernel for @P@ independent pairs
-- (using distinct dynamic dimension names @PA, PA1, PB, PB1@ so it fuses
-- cleanly alongside 'levenshteinNearestMultiBatch' in a single invocation).
levenshteinPairsBatch ::
  TensorTab '[Dyn "P", Dyn "PA"] (Expr Int32) ->
  Tab (IxDyn "P") (Expr Int64) ->
  TensorTab '[Dyn "P", Dyn "PB"] (Expr Int32) ->
  Tab (IxDyn "P") (Expr Int64) ->
  Tab (IxDyn "P") (Expr Int32)
levenshteinPairsBatch aTab aLens bTab bLens =
  forIx @(IxDyn "P") $ \p ->
    levenshteinRowDP @(IxDyn "PB1") @(IxDyn "PA1")
      (aLens ! p)
      (\i -> aTab ! IxPair p (IxOrd i))
      (bLens ! p)
      (\j -> bTab ! IxPair p (IxOrd j))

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
          symPairs = [("kitten", "sitting"), ("saturday", "sunday"), ("flaw", "lawn"), ("", "abc")]
          triTriples = [("kitten", "mitten", "sitting"), ("saturday", "monday", "sunday"), ("flaw", "lawn", "drawn")]
          allPairs =
            benchPairs
              ++ concatMap (\(a, b) -> [(a, b), (b, a)]) symPairs
              ++ concatMap (\(a, b, c) -> [(a, c), (a, b), (b, c)]) triTriples
          nPairs = length allPairs
          maxA = max 1 (maximum (map (length . fst) allPairs))
          maxB = max 1 (maximum (map (length . snd) allPairs))
          padTo w s = map (fromIntegral . ord) s ++ replicate (w - length s) 0
          aMat = VS.fromList (concatMap (padTo maxA . fst) allPairs)
          aLens = VS.fromList (map (fromIntegral . length . fst) allPairs)
          bMat = VS.fromList (concatMap (padTo maxB . snd) allPairs)
          bLens = VS.fromList (map (fromIntegral . length . snd) allPairs)
          queries = maybe ["algoritm", "tensr", "haskel", "gradiant", "benjamn", "janus"] pure (levQuery levOpts)
          nQ = length queries
          qMax = max 1 (maximum (map length queries))
          wMax = max 1 (maximum (map length dictWords))
          qMat = VS.fromList (concatMap (padTo qMax) queries)
          qLens = VS.fromList (map (fromIntegral . length) queries)
          dictMat = VS.fromList (concatMap (padTo wMax) dictWords)
          dictLens = VS.fromList (map (fromIntegral . length) dictWords)
          dEnvAll =
            bindDim "P" nPairs
              . bindDim "PA" maxA
              . bindDim "PA1" (maxA + 1)
              . bindDim "PB" maxB
              . bindDim "PB1" (maxB + 1)
              . bindDim "NumQ" nQ
              . bindDim "Q" qMax
              . bindDim "Q1" (qMax + 1)
              . bindDim "K" (length dictWords)
              . bindDim "W" wMax
              . bindDim "W1" (wMax + 1)
              $ emptyDimEnv
      allPairDistsVec :&: nearestPacked <-
        runTensorMultiWith
          opts
          bCfg
          dEnvAll
          ( \aT aL bT bL qT qL dT dL ->
              levenshteinPairsBatch aT aL bT bL
                :&: levenshteinNearestMultiBatch qT qL dT dL
          )
          aMat
          aLens
          bMat
          bLens
          qMat
          qLens
          dictMat
          dictLens
      let allPairDists = map (fromIntegral :: Int32 -> Int) (VS.toList allPairDistsVec)
          (dists, rest1) = splitAt (length benchPairs) allPairDists
          (symDists, triDists) = splitAt (2 * length symPairs) rest1
          dAt k = case drop k dists of (v : _) -> v; [] -> 0
          (dKitten, dSaturday, dIdentical, dEmptyBoth, dEmptyLeft, dEmptyRight, dFlaw, dGumbo) =
            (dAt 0, dAt 1, dAt 2, dAt 3, dAt 4, dAt 5, dAt 6, dAt 7)
          pairsOf (x : y : xs) = (x, y) : pairsOf xs
          pairsOf _ = []
          triplesOf (x : y : z : xs) = (x, y, z) : triplesOf xs
          triplesOf _ = []
          symMismatches = length (filter (uncurry (/=)) (pairsOf symDists))
          triViolations = length (filter (\(dac, dab, dbc) -> dac > dab + dbc) (triplesOf triDists))
          nearestResults =
            [ let bestIdx = fromIntegral (nearestPacked VS.! (2 * qi)) :: Int
                  bestDist = fromIntegral (nearestPacked VS.! (2 * qi + 1)) :: Int
               in (q, dictWords !! bestIdx, bestDist)
              | (qi, q) <- zip [0 ..] queries
            ]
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
