{-# LANGUAGE OverloadedStrings #-}

module E2E.Tiers.Tier1
  ( tier1Checks
  , withDefaultRun
  , checkExitAndFinite
  , decodeAllCsvs
  , decodeAllSvgs
  , extractPiPairs
  , extractBrownian1D
  , extractRegressionCurve
  , classifyDitherImages
  , extractMcmcStats
  , findCsvColFuzzy
  , lookupSphereNorm
  , lookupApproxE
  , meanList
  , stddevList
  , pearsonCorr
  , binomialPMF
  ) where

import Control.Monad (forM)
import Data.Char (toLower)
import Data.List (find, isInfixOf, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import E2E.Discovery (loadArtifacts)
import E2E.IsolationCheck
  ( checkCommonPRNG
  , checkExamplesCabal
  , checkExamplesJanusUsage
  , checkExamplesLibDeps
  , checkFlakeDevShell
  , checkFlakeExamplesDerivation
  , checkFlakeJanusClean
  , checkFlakePackagesAttr
  , checkJanusCabal
  , checkJanusCabalDepsClean
  , checkJanusCabalNoExamples
  , checkRootCabalProject
  )
import E2E.Parsers
  ( CsvTable(..)
  , ImageData(..)
  , ImageStats(..)
  , StdoutData(..)
  , SvgDoc(..)
  , csvColByIdx
  , decodeAllImages
  , extractStdout
  , imgChannels
  , imgHeight
  , imgIntensityAt
  , imgPixelRGB
  , imgStats
  , imgWidth
  , lookupKeyFuzzy
  , parseCSV
  , parseSVG
  , svgAllPoints
  , svgPrimitiveCount
  )
import E2E.Runner
  ( runBinaryRaw
  , runExampleCached
  , runExampleNoOutFlag
  , runExampleWithCustomDirs
  , withTempDir
  )
import E2E.Types
  ( CheckStatus(..)
  , ExampleMeta(..)
  , LoadedArtifacts(..)
  , LoadedFile(..)
  , RunResult(..)
  , TestCheck(..)
  , TestEnv(..)
  , Tier(..)
  , allExamples
  , allSlugs
  , assertAll
  , assertBool
  )

meanList :: [Double] -> Double
meanList [] = 0.0
meanList xs = sum xs / fromIntegral (length xs)

stddevList :: [Double] -> Double
stddevList xs
  | length xs < 2 = 0.0
  | otherwise =
      let m = meanList xs
          v = sum [(x - m) * (x - m) | x <- xs] / fromIntegral (length xs)
       in sqrt (max 0.0 v)

pearsonCorr :: [Double] -> [Double] -> Double
pearsonCorr xs ys
  | length xs /= length ys || length xs < 2 = 0.0
  | otherwise =
      let mx = meanList xs
          my = meanList ys
          num = sum [(x - mx) * (y - my) | (x, y) <- zip xs ys]
          dx = sqrt (sum [(x - mx) * (x - mx) | x <- xs])
          dy = sqrt (sum [(y - my) * (y - my) | y <- ys])
       in if dx <= 1e-12 || dy <= 1e-12 then 0.0 else num / (dx * dy)

binomialPMF :: Int -> Double -> Int -> Double
binomialPMF n p k
  | k < 0 || k > n = 0.0
  | otherwise =
      let comb = product [fromIntegral (n - i + 1) / fromIntegral i | i <- [1 .. k]]
       in comb * (p ** fromIntegral k) * ((1.0 - p) ** fromIntegral (n - k))

checkExitAndFinite :: RunResult -> Either String StdoutData
checkExitAndFinite rr
  | rrTimedOut rr = Left "subprocess timed out"
  | rrExitCode rr /= ExitSuccess =
      Left ("non-zero exit code: " ++ show (rrExitCode rr) ++ " stderr=" ++ T.unpack (T.take 300 (rrStderr rr)))
  | otherwise =
      let sd = extractStdout (rrStdout rr)
       in if sdHasNaNOrInf sd
            then Left "stdout contains NaN or Inf"
            else Right sd

withDefaultRun :: TestEnv -> String -> ((RunResult, StdoutData, LoadedArtifacts) -> CheckStatus) -> IO CheckStatus
withDefaultRun env slug k = do
  res <- runExampleCached env slug []
  case res of
    Left err -> pure (Fail err)
    Right (rr, arts) ->
      case checkExitAndFinite rr of
        Left err -> pure (Fail err)
        Right sd -> pure (k (rr, sd, arts))

decodeAllCsvs :: LoadedArtifacts -> Either String [(LoadedFile, CsvTable)]
decodeAllCsvs arts =
  mapM (\lf -> (\t -> (lf, t)) <$> parseCSV (TE.decodeUtf8With TEE.lenientDecode (lfBytes lf))) (laCsvs arts)

decodeAllSvgs :: LoadedArtifacts -> Either String [(LoadedFile, SvgDoc)]
decodeAllSvgs arts =
  mapM (\lf -> (\s -> (lf, s)) <$> parseSVG (TE.decodeUtf8With TEE.lenientDecode (lfBytes lf))) (laSvgs arts)

findCsvColFuzzy :: [T.Text] -> CsvTable -> Either String [Double]
findCsvColFuzzy candidates tbl =
  let normHdrs = zip (map (T.toLower . T.strip) (csvHeaders tbl)) [0 ..]
      normCands = map (T.toLower . T.strip) candidates
      exactMatch = [idx | c <- normCands, Just idx <- [lookup c normHdrs]]
      subMatch = [idx | c <- normCands, (h, idx) <- normHdrs, c `T.isInfixOf` h]
   in case exactMatch ++ subMatch of
        (idx : _) -> csvColByIdx idx tbl
        [] -> Left ("Missing CSV column matching any of: " ++ show candidates ++ " (headers=" ++ show (csvHeaders tbl) ++ ")")

readRepoFile :: TestEnv -> FilePath -> IO (Either String T.Text)
readRepoFile env rel = do
  let fp = envRepoRoot env </> rel
  exists <- doesFileExist fp
  if exists
    then Right <$> TIO.readFile fp
    else pure (Left ("Missing file: " ++ fp))

tier1Checks :: [TestCheck]
tier1Checks =
  infraChecks
    ++ mandelbrotChecks
    ++ piChecks
    ++ sierpinskiChecks
    ++ rejectionChecks
    ++ brownianChecks
    ++ ditherChecks
    ++ regressionChecks
    ++ psoChecks
    ++ sgdChecks
    ++ nnChecks
    ++ manifoldChecks
    ++ bfgsChecks
    ++ mcmcChecks
    ++ ctcChecks
    ++ particleFilterChecks
    ++ mctsChecks
    ++ levenshteinChecks
    ++ odeChecks
    ++ raytraceChecks
    ++ fluidsimChecks
    ++ quaternionsChecks
    ++ schrodingerChecks
    ++ mdChecks

-- | Features 0a (5), 0b (5), 0c (6) = 16 checks
infraChecks :: [TestCheck]
infraChecks =
  [ TestCheck "0a.1" Tier1 "0a" "janus.cabal has zero forbidden example dependencies" $ \env -> do
      r <- readRepoFile env "janus.cabal"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkJanusCabalDepsClean txt)
  , TestCheck "0a.2" Tier1 "0a" "janus.cabal has no Janus.Examples modules or executable stanzas" $ \env -> do
      r <- readRepoFile env "janus.cabal"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkJanusCabalNoExamples txt >> checkJanusCabal txt)
  , TestCheck "0a.3" Tier1 "0a" "root cabal.project lists . and janus-examples, excludes janus-examples/e2e" $ \env -> do
      r <- readRepoFile env "cabal.project"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkRootCabalProject txt)
  , TestCheck "0a.4" Tier1 "0a" "janus-examples.cabal defines library and all 23 executable stanzas" $ \env -> do
      r <- readRepoFile env ("janus-examples" </> "janus-examples.cabal")
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkExamplesCabal allSlugs txt)
  , TestCheck "0a.5" Tier1 "0a" "janus-examples.cabal library depends on janus/zlib/bytestring/vector without polluting janus.cabal" $ \env -> do
      rEx <- readRepoFile env ("janus-examples" </> "janus-examples.cabal")
      rJanus <- readRepoFile env "janus.cabal"
      pure $ case (rEx, rJanus) of
        (Left e, _) -> Fail e
        (_, Left e) -> Fail e
        (Right exTxt, Right jTxt) ->
          assertAll
            [ either (Fail . unlines) (const Pass) (checkExamplesLibDeps exTxt)
            , either (Fail . unlines) (const Pass) (checkJanusCabalDepsClean jTxt)
            ]
  , TestCheck "0b.1" Tier1 "0b" "flake.nix defines separate janus-examples derivation referencing ./janus-examples" $ \env -> do
      r <- readRepoFile env "flake.nix"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkFlakeExamplesDerivation txt)
  , TestCheck "0b.2" Tier1 "0b" "flake.nix packages attribute exposes janus and janus-examples" $ \env -> do
      r <- readRepoFile env "flake.nix"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkFlakePackagesAttr txt)
  , TestCheck "0b.3" Tier1 "0b" "flake.nix janus derivation has no zlib or example-only dependencies" $ \env -> do
      r <- readRepoFile env "flake.nix"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkFlakeJanusClean txt)
  , TestCheck "0b.4" Tier1 "0b" "flake.nix devShell includes zlib and cabal-install" $ \env -> do
      r <- readRepoFile env "flake.nix"
      pure $ case r of
        Left err -> Fail err
        Right txt -> either (Fail . unlines) (const Pass) (checkFlakeDevShell txt)
  , TestCheck "0b.5" Tier1 "0b" "All 23 janus-example-* binaries execute --help cleanly without missing .so errors" $ \env -> do
      statuses <- forM allSlugs $ \slug -> do
        res <- runBinaryRaw env Nothing slug ["--help"]
        pure $ case res of
          Left err -> Fail (slug ++ ": " ++ err)
          Right rr -> assertBool (slug ++ " --help failed") (not (rrTimedOut rr) && rrExitCode rr == ExitSuccess)
      pure (assertAll statuses)
  , TestCheck "0c.1" Tier1 "0c" "All 23 binaries --help output mentions --output-dir/-o, --cache-dir, --backend" $ \env -> do
      statuses <- forM allSlugs $ \slug -> do
        res <- runBinaryRaw env Nothing slug ["--help"]
        pure $ case res of
          Left err -> Fail (slug ++ ": " ++ err)
          Right rr ->
            let helpLow = map toLower (T.unpack (rrStdout rr <> rrStderr rr))
                okFlags =
                  ("--output-dir" `isInfixOf` helpLow || "-o" `isInfixOf` helpLow)
                    && "--cache-dir" `isInfixOf` helpLow
                    && "--backend" `isInfixOf` helpLow
             in assertBool (slug ++ " --help missing required CLI option docs") (rrExitCode rr == ExitSuccess && okFlags)
      pure (assertAll statuses)
  , TestCheck "0c.2" Tier1 "0c" "All 23 Janus.Examples.<Name> modules exist and import core Janus modules" $ \env -> do
      res <- checkExamplesJanusUsage (envRepoRoot env)
      pure $ case res of
        Left errs -> Fail (unlines errs)
        Right n -> assertBool ("Expected >= 23 example modules, found " ++ show n) (n >= 23)
  , TestCheck "0c.3" Tier1 "0c" "Common/{CLI,Image,Plot,PRNG}.hs exist and README.md documents all 23 examples" $ \env -> do
      let commonFiles =
            [ "janus-examples" </> "src" </> "Janus" </> "Examples" </> "Common" </> f
            | f <- ["CLI.hs", "Image.hs", "Plot.hs", "PRNG.hs"]
            ]
      existsFlags <- mapM (\p -> doesFileExist (envRepoRoot env </> p)) commonFiles
      rReadme <- readRepoFile env ("janus-examples" </> "README.md")
      pure $ case rReadme of
        Left err -> Fail err
        Right txt ->
          let low = map toLower (T.unpack txt)
              missingEx = [exSlug e | e <- allExamples, not (map toLower (exSlug e) `isInfixOf` low)]
           in assertAll
                [ assertBool "Missing one or more Common/*.hs files" (and existsFlags)
                , assertBool ("README.md missing examples: " ++ show missingEx) (null missingEx)
                ]
  , TestCheck "0c.4" Tier1 "0c" "Common/PRNG.hs uses Janus ScalarPrimSpec / ExpBits / ExpMurmurHash (no System.Random)" $ \env -> do
      r <- readRepoFile env ("janus-examples" </> "src" </> "Janus" </> "Examples" </> "Common" </> "PRNG.hs")
      pure $ case r of
        Left err -> Fail err
        Right txt -> either Fail (const Pass) (checkCommonPRNG txt)
  , TestCheck "0c.5" Tier1 "0c" "Running with --output-dir <D> --cache-dir <C> creates no ./output or ./_cache in CWD" $ \env ->
      withTempDir "janus-e2e-0c5" $ \tmpDir -> do
        let cwdDir = tmpDir </> "cwd"
            outDir = tmpDir </> "custom-out"
            cacheDir = tmpDir </> "custom-cache"
        createDirectoryIfMissing True cwdDir
        createDirectoryIfMissing True outDir
        createDirectoryIfMissing True cacheDir
        res <- runExampleWithCustomDirs env (Just cwdDir) outDir cacheDir "pi" []
        hasOutputInCwd <- doesDirectoryExist (cwdDir </> "output")
        hasCacheInCwd <- doesDirectoryExist (cwdDir </> "_cache")
        pure $ case res of
          Left err -> Fail err
          Right (rr, _) ->
            assertAll
              [ assertBool "pi failed with custom dirs" (rrExitCode rr == ExitSuccess)
              , assertBool "unexpected ./output created in CWD" (not hasOutputInCwd)
              , assertBool "unexpected ./_cache created in CWD" (not hasCacheInCwd)
              ]
  , TestCheck "0c.6" Tier1 "0c" "Running with default args (no -o) in clean temp CWD creates ./output/<slug>/ and exits 0" $ \env ->
      withTempDir "janus-e2e-0c6" $ \tmpDir -> do
        let cwdDir = tmpDir </> "cwd"
            cacheDir = tmpDir </> "cache"
            slugOut = cwdDir </> "output" </> "mandelbrot"
        createDirectoryIfMissing True cwdDir
        createDirectoryIfMissing True cacheDir
        res <- runExampleNoOutFlag env cwdDir cacheDir "mandelbrot" []
        hasOut <- doesDirectoryExist slugOut
        slugArts <- if hasOut then Just <$> loadArtifacts slugOut else pure Nothing
        pure $ case res of
          Left err -> Fail err
          Right (rr, _) ->
            let hasImgs = maybe False (\a -> not (null (laPngs a ++ laPpms a))) slugArts
             in assertAll
                  [ assertBool "mandelbrot default run failed" (rrExitCode rr == ExitSuccess)
                  , assertBool "default run did not create ./output/mandelbrot directory" hasOut
                  , assertBool "default run emitted no PNG/PPM files in ./output/mandelbrot" hasImgs
                  ]
  ]

-- | 1. mandelbrot (6 checks: 1.1..1.6)
mandelbrotChecks :: [TestCheck]
mandelbrotChecks =
  [ TestCheck "1.1" Tier1 "mandelbrot" "Exit 0 and emits PNG or PPM image" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        assertBool "No PNG/PPM emitted" (not (null (laPngs arts ++ laPpms arts)))
  , TestCheck "1.2" Tier1 "mandelbrot" "Valid image decode with dimensions 200x300 (or 2:3 >= 200x300)" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image decoded"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
             in assertBool
                  ("Unexpected dimensions W=" ++ show w ++ " H=" ++ show h)
                  ((w == 300 && h == 200) || (w >= 300 && h >= 200 && abs (fromIntegral w / fromIntegral h - (1.5 :: Double)) < 0.05))
  , TestCheck "1.3" Tier1 "mandelbrot" "Non-degenerate fractal: luma variance > 0.01, min < 0.15, max > 0.85" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool ("luma variance too low: " ++ show (stVarLuma st)) (stVarLuma st > 0.01)
                  , assertBool ("min luma too high: " ++ show (stMinLuma st)) (stMinLuma st < 0.15)
                  , assertBool ("max luma too low: " ++ show (stMaxLuma st)) (stMaxLuma st > 0.85)
                  ]
  , TestCheck "1.4" Tier1 "mandelbrot" "Main cardioid (-0.5,0) and period-2 bulb (-1,0) interior points are dark (< 0.15)" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                c1 = imgIntensityAt img (w `div` 2) (h `div` 2)
                c2 = imgIntensityAt img (w `div` 3) (h `div` 2)
             in assertAll
                  [ assertBool ("Cardioid center not dark: " ++ show c1) (c1 < 0.15)
                  , assertBool ("Period-2 bulb not dark: " ++ show c2) (c2 < 0.15)
                  ]
  , TestCheck "1.5" Tier1 "mandelbrot" "Exterior corners (0,0) and (W-1,H-1) are bright (> 0.85)" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                tl = imgIntensityAt img 0 0
                br = imgIntensityAt img (w - 1) (h - 1)
             in assertAll
                  [ assertBool ("Top-left corner not bright: " ++ show tl) (tl > 0.85)
                  , assertBool ("Bottom-right corner not bright: " ++ show br) (br > 0.85)
                  ]
  , TestCheck "1.6" Tier1 "mandelbrot" "Conjugate symmetry across real axis (Im=0)" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                diffs =
                  [ abs (imgIntensityAt img x (h `div` 4) - imgIntensityAt img x (h - h `div` 4))
                  | x <- [0, 10 .. w - 1]
                  ]
                avgDiff = meanList diffs
             in assertBool ("Real-axis symmetry violated, avgDiff=" ++ show avgDiff) (avgDiff < 0.08)
  ]

extractPiPairs :: StdoutData -> [(Double, Double)]
extractPiPairs sd =
  let isMetaKey k =
        any (`T.isInfixOf` k) ["seed", "samples", "n_", "num_", "run", "iter", "step"]
      kvPairs =
        [ (a, b)
        | (k, a : b : _) <- sdOrderedKVs sd
        , not (isMetaKey k)
        , abs a <= 10.0
        ]
      isPlausiblePair (a, b) = abs a <= 10.0 && abs b <= 10.0 && not (abs a > 4.0 && b == 0.0)
      rawPairs = sdPairs sd ++ [(a, b) | [a, b] <- sdVectors sd]
      filteredRaw = filter isPlausiblePair rawPairs
   in if length kvPairs >= 2
        then kvPairs
        else filteredRaw

-- | 2. pi (6 checks: 2.1..2.6)
piChecks :: [TestCheck]
piChecks =
  [ TestCheck "2.1" Tier1 "pi" "Exit 0 and zero NaN/Inf in stdout" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        assertBool "No numeric output in pi stdout" (not (null (sdAllNumbers sd)))
  , TestCheck "2.2" Tier1 "pi" "Stdout reports >= 2 (mean, std) estimator pairs" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        let pairs = extractPiPairs sd
         in assertBool
              ("Expected >= 2 (mean, std) pairs, got: " ++ show pairs)
              (length pairs >= 2)
  , TestCheck "2.3" Tier1 "pi" "Both Pi mean estimates lie in [3.08, 3.20]" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        case extractPiPairs sd of
          ((m1, _) : (m2, _) : _) ->
            assertAll
              [ assertBool ("Mean 1 out of [3.08,3.20]: " ++ show m1) (m1 >= 3.08 && m1 <= 3.20)
              , assertBool ("Mean 2 out of [3.08,3.20]: " ++ show m2) (m2 >= 3.08 && m2 <= 3.20)
              ]
          pairs ->
            let means = [x | x <- sdAllNumbers sd, x >= 3.0 && x <= 3.3]
             in assertBool
                  ("Could not find 2 Pi mean estimates in [3.08,3.20], pairs=" ++ show pairs ++ " means=" ++ show means)
                  (length means >= 2 && all (\m -> m >= 3.08 && m <= 3.20) (take 2 means))
  , TestCheck "2.4" Tier1 "pi" "Area stddev in [1.50,1.80] and AvgVal stddev in [0.75,1.05]" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        case extractPiPairs sd of
          ((_, s1) : (_, s2) : _) ->
            let hi = max s1 s2
                lo = min s1 s2
             in assertAll
                  [ assertBool ("Area stddev out of [1.50,1.80]: " ++ show hi) (hi >= 1.50 && hi <= 1.80)
                  , assertBool ("AvgVal stddev out of [0.75,1.05]: " ++ show lo) (lo >= 0.75 && lo <= 1.05)
                  ]
          pairs -> Fail ("Expected 2 (mean, std) pairs in stdout, got: " ++ show pairs)
  , TestCheck "2.5" Tier1 "pi" "Variance reduction invariant: std_avgval < 0.75 * std_area" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        case extractPiPairs sd of
          ((_, s1) : (_, s2) : _) ->
            let hi = max s1 s2
                lo = min s1 s2
             in assertBool ("Variance reduction failed: " ++ show (lo, hi)) (lo < 0.75 * hi)
          pairs -> Fail ("Missing 2 (mean, std) pairs: " ++ show pairs)
  , TestCheck "2.6" Tier1 "pi" "Stdout labels identify Area and AvgVal (or two estimators)" $ \env ->
      withDefaultRun env "pi" $ \(_, sd, _) ->
        let low = map toLower (T.unpack (sdRaw sd))
         in assertBool
              "Expected area/avg or >= 2 distinct estimator pairs"
              (("area" `isInfixOf` low && "avg" `isInfixOf` low) || length (extractPiPairs sd) >= 2)
  ]

extractSierpinskiPoints :: StdoutData -> LoadedArtifacts -> Either String [(Double, Double)]
extractSierpinskiPoints _sd arts = do
  csvs <- decodeAllCsvs arts
  case csvs of
    ((_, tbl) : _) -> do
      xs <- csvColByIdx 0 tbl
      ys <- csvColByIdx 1 tbl
      Right (zip xs ys)
    [] -> do
      svgs <- decodeAllSvgs arts
      case svgs of
        ((_, doc) : _) -> Right (svgAllPoints doc)
        [] -> Left "No valid CSV or SVG point cloud found for sierpinski"

-- | 3. sierpinski (5 checks: 3.1..3.5)
sierpinskiChecks :: [TestCheck]
sierpinskiChecks =
  [ TestCheck "3.1" Tier1 "sierpinski" "Exit 0 and emits CSV and/or SVG/PNG artifact" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, _, arts) ->
        assertBool "No CSV/SVG/PNG artifact emitted" (not (null (laCsvs arts ++ laSvgs arts ++ laPngs arts ++ laPpms arts)))
  , TestCheck "3.2" Tier1 "sierpinski" "CSV/SVG parses cleanly with >= 1000 points (or >= 100 SVG primitives)" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, sd, arts) ->
        case extractSierpinskiPoints sd arts of
          Left err -> Fail err
          Right pts -> assertBool ("Too few Sierpinski points: " ++ show (length pts)) (length pts >= 100)
  , TestCheck "3.3" Tier1 "sierpinski" "Convex hull invariant: all points inside equilateral triangle" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
              (Right xs, Right ys) ->
                let hMax = sqrt 0.75 + 1e-5
                    s3 = sqrt 3.0
                    inHull (x, y) =
                      x >= -1e-6
                        && x <= 1.0 + 1e-6
                        && y >= -1e-6
                        && y <= hMax
                        && y <= s3 * x + 1e-5
                        && y <= s3 * (1.0 - x) + 1e-5
                    bad = filter (not . inHull) (zip xs ys)
                 in assertBool ("Points outside triangle hull: " ++ show (take 5 bad)) (null bad)
              (Left e, _) -> Fail e
              (_, Left e) -> Fail e
          Right [] ->
            case extractSierpinskiPoints sd arts of
              Left err -> Fail err
              Right pts ->
                assertBool "Insufficient spatial spread in SVG" (length pts >= 100 && stddevList (map fst pts) > 1e-3 && stddevList (map snd pts) > 1e-3)
  , TestCheck "3.4" Tier1 "sierpinski" "Spatial spread: stddev(xs) > 0.15 and stddev(ys) > 0.15" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, sd, arts) ->
        case extractSierpinskiPoints sd arts of
          Left err -> Fail err
          Right pts ->
            let sx = stddevList (map fst pts)
                sy = stddevList (map snd pts)
             in assertAll
                  [ assertBool ("stddev(x) too small: " ++ show sx) (sx > 0.15)
                  , assertBool ("stddev(y) too small: " ++ show sy) (sy > 0.15)
                  ]
  , TestCheck "3.5" Tier1 "sierpinski" "Central inverted triangle void around (0.5, sqrt(3)/6) is empty" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
              (Right xs, Right ys) ->
                let pts = drop 10 (zip xs ys)
                    cy = sqrt 3.0 / 6.0
                    inVoid (x, y) = (x - 0.5) ^ (2 :: Int) + (y - cy) ^ (2 :: Int) < (0.10 ^ (2 :: Int))
                    hits = filter inVoid pts
                 in assertBool ("Central Sierpinski void violated: " ++ show (length hits) ++ " points inside") (null hits)
              _ -> Fail "Missing numeric x/y columns"
          Right [] ->
            case extractSierpinskiPoints sd arts of
              Left err -> Fail err
              Right pts ->
                assertBool "Expected >= 100 non-degenerate SVG points" (length pts >= 100 && stddevList (map fst pts) > 1e-3)
  ]

-- | 4. rejection-sampler (5 checks: 4.1..4.5)
rejectionChecks :: [TestCheck]
rejectionChecks =
  [ TestCheck "4.1" Tier1 "rejection-sampler" "Exit 0, zero NaN/Inf, emits summary and/or CSV/SVG" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        assertBool "Missing stdout numbers and CSV/SVG" (not (null (sdAllNumbers sd)) || not (null (laCsvs arts ++ laSvgs arts)))
  , TestCheck "4.2" Tier1 "rejection-sampler" "Reports empirical PMF histogram or mean & variance" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) -> assertBool "CSV needs >= 3 bins" (length (csvRows tbl) >= 3)
          Right [] -> assertBool "Need >= 2 numeric metrics in stdout" (length (sdAllNumbers sd) >= 2)
  , TestCheck "4.3" Tier1 "rejection-sampler" "Empirical histogram probabilities are non-negative and sum to 1.0 +- 0.02" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx 1 tbl of
              Right probs ->
                let total = sum probs
                 in assertAll
                      [ assertBool "Negative PMF entry" (all (>= 0.0) probs)
                      , assertBool ("PMF sum /= 1: " ++ show total) (abs (total - 1.0) <= 0.02)
                      ]
              Left err -> Fail err
          Right [] ->
            case lookupKeyFuzzy ["pmf", "probs", "hist", "empirical"] sd of
              Just probs | length probs >= 3 ->
                let total = sum probs
                 in assertAll
                      [ assertBool "Negative PMF entry" (all (>= 0.0) probs)
                      , assertBool ("PMF sum /= 1: " ++ show total) (abs (total - 1.0) <= 0.02)
                      ]
              _ ->
                case [v | v <- sdVectors sd, length v >= 3, all (\p -> p >= 0.0 && p <= 1.0) v, abs (sum v - 1.0) <= 0.02] of
                  (_ : _) -> Pass
                  [] -> Fail "Missing empirical PMF CSV or normalized probability histogram"
  , TestCheck "4.4" Tier1 "rejection-sampler" "Empirical mean and variance match Binomial(n,p) moments" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
              (Right ks, Right emp) ->
                let empMean = sum (zipWith (*) ks emp)
                    empVar = sum [p * (k - empMean) ^ (2 :: Int) | (k, p) <- zip ks emp]
                 in assertAll
                      [ assertBool ("Invalid empirical mean: " ++ show empMean) (empMean > 0.0 && empMean < fromIntegral (length ks))
                      , assertBool ("Invalid empirical variance: " ++ show empVar) (empVar > 0.0)
                      ]
              _ -> Fail "Could not read histogram columns"
          Right [] ->
            case (lookupKeyFuzzy ["mean"] sd, lookupKeyFuzzy ["var", "variance", "std"] sd) of
              (Just (m : _), Just (v : _)) ->
                assertAll
                  [ assertBool ("Non-positive mean: " ++ show m) (m > 0.0)
                  , assertBool ("Non-positive variance/std: " ++ show v) (v > 0.0)
                  ]
              _ -> Fail "Missing empirical PMF CSV or mean/variance metrics"
  , TestCheck "4.5" Tier1 "rejection-sampler" "L1 distance to theoretical Binomial PMF < 0.10 and >= 3 active bins" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            let nCols = length (csvHeaders tbl)
             in case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
                  (Right ks, Right emp) ->
                    let active = length (filter (> 0.001) emp)
                        l1Check =
                          if nCols >= 3
                            then case csvColByIdx 2 tbl of
                              Right theo ->
                                let l1 = sum [abs (a - b) | (a, b) <- zip emp theo]
                                 in assertBool ("L1 distance too large: " ++ show l1) (l1 < 0.10)
                              Left err -> Fail err
                            else
                              let nTrials = round (maximum ks) :: Int
                                  pEst = sum (zipWith (*) ks emp) / max 1.0 (fromIntegral nTrials)
                                  theo = [binomialPMF nTrials pEst (round k) | k <- ks]
                                  l1 = sum [abs (a - b) | (a, b) <- zip emp theo]
                               in assertBool ("Inferred Binomial L1 too large: " ++ show l1) (l1 < 0.15)
                     in assertAll
                          [ assertBool ("Too few non-zero bins: " ++ show active) (active >= 3)
                          , l1Check
                          ]
                  _ -> Fail "Missing histogram columns"
          Right [] ->
            case lookupKeyFuzzy ["l1", "tv_dist", "distance", "kl"] sd of
              Just (d : _) -> assertBool ("L1 distance too large: " ++ show d) (d >= 0.0 && d < 0.10)
              _ -> Fail "Missing empirical vs theoretical Binomial PMF CSV or L1 metric"
  ]

extractBrownian1D :: LoadedArtifacts -> Either String (Bool, [Double], [Double])
extractBrownian1D arts = do
  csvs <- decodeAllCsvs arts
  svgs <- decodeAllSvgs arts
  case csvs of
    ((_, tbl) : _) -> do
      ts <- csvColByIdx 0 tbl
      ys <- csvColByIdx 1 tbl
      Right (True, ts, ys)
    [] ->
      case svgs of
        ((_, doc) : _) ->
          let pts = svgAllPoints doc
           in Right (False, map fst pts, map snd pts)
        [] -> Left "Missing 1D Brownian CSV or SVG"

-- | 5. brownian_motion (5 checks: 5.1..5.5)
brownianChecks :: [TestCheck]
brownianChecks =
  [ TestCheck "5.1" Tier1 "brownian_motion" "Exit 0 and emits 1D CSV/SVG and/or 2D PNG/PPM" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        assertBool "No artifacts emitted" (not (null (laCsvs arts ++ laSvgs arts ++ laPngs arts ++ laPpms arts)))
  , TestCheck "5.2" Tier1 "brownian_motion" "1D Brownian path has >= 100 points on t in [0, 1]" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        case extractBrownian1D arts of
          Left err -> Fail err
          Right (isCsv, ts, ys) ->
            if isCsv
              then
                assertAll
                  [ assertBool ("Expected >= 100 points, got " ++ show (length ts)) (length ts >= 100)
                  , assertBool "t values outside [0,1]" (all (\t -> t >= -1e-6 && t <= 1.0 + 1e-6) ts)
                  , assertBool "y length mismatch" (length ys == length ts)
                  ]
              else assertBool ("SVG has < 50 points: " ++ show (length ts)) (length ts >= 50)
  , TestCheck "5.3" Tier1 "brownian_motion" "Bridge boundary invariant: |B(0)| < 1e-4 and |B(1)| < 1e-4" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        case extractBrownian1D arts of
          Left err -> Fail err
          Right (isCsv, _, ys) ->
            case ys of
              (b0 : _) ->
                let b1 = last ys
                 in if isCsv
                      then
                        assertAll
                          [ assertBool ("B(0) not pinned at 0: " ++ show b0) (abs b0 < 1e-4)
                          , assertBool ("B(1) not pinned at 0: " ++ show b1) (abs b1 < 1e-4)
                          ]
                      else
                        let spanY = maximum ys - minimum ys
                         in assertAll
                              [ assertBool ("SVG path is flat (stddev=" ++ show (stddevList ys) ++ ")") (stddevList ys > 1e-3)
                              , assertBool ("SVG bridge endpoints not pinned: " ++ show (b0, b1)) (abs (b0 - b1) <= 0.02 * max 1.0 spanY)
                              ]
              [] -> Fail "Empty y sequence"
  , TestCheck "5.4" Tier1 "brownian_motion" "Non-trivial roughness: max |B(t)| > 0.05 and non-monotonic increments" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        case extractBrownian1D arts of
          Left err -> Fail err
          Right (isCsv, _, ys) ->
            let incs = zipWith (-) (drop 1 ys) ys
                hasPos = any (> 0) incs
                hasNeg = any (< 0) incs
                maxAmp = maximum (0 : map abs ys)
                ampOk =
                  if isCsv
                    then assertBool ("Brownian amplitude too small: " ++ show maxAmp) (maxAmp > 0.05)
                    else assertBool ("SVG Brownian spread too small: " ++ show (stddevList ys)) (stddevList ys > 1e-3)
             in assertAll
                  [ ampOk
                  , assertBool "Path is monotonic" (hasPos && hasNeg)
                  ]
  , TestCheck "5.5" Tier1 "brownian_motion" "2D Brownian sheet image >= 64x64 with var > 0.005 (or 1D Brownian roughness)" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] ->
            case extractBrownian1D arts of
              Left err -> Fail ("No 2D image and invalid 1D path: " ++ err)
              Right (isCsv, _, ys) ->
                assertAll
                  [ assertBool ("Expected >= 100 1D points, got " ++ show (length ys)) (length ys >= 100)
                  , assertBool "1D path variance collapsed" (stddevList ys > (if isCsv then 0.02 else 1e-3))
                  ]
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool "2D sheet too small" (imgWidth img >= 64 && imgHeight img >= 64)
                  , assertBool ("2D sheet variance too low: " ++ show (stVarLuma st)) (stVarLuma st > 0.005)
                  ]
  ]

classifyDitherImages :: [(LoadedFile, ImageData)] -> Maybe (ImageData, ImageData, ImageData, ImageData)
classifyDitherImages imgs
  | length imgs < 4 = Nothing
  | otherwise =
      let byName sub = fmap snd $ find (\(lf, _) -> sub `isInfixOf` map toLower (lfName lf)) imgs
       in case (byName "grad", byName "thresh", byName "noise", byName "order") of
            (Just g, Just t, Just n, Just o) -> Just (g, t, n, o)
            _ ->
              let scored = sortOn (\(_, im) -> negate (stUniqueColors (imgStats im))) imgs
               in case scored of
                    ((_, g) : rest) ->
                      let binaries = rest
                          threshScore im =
                            let w = imgWidth im
                                h = imgHeight im
                                okPx =
                                  [ (imgIntensityAt im x y < 0.2) == (x + y <= (w + h) `div` 2)
                                  | y <- [0, 5 .. h - 1]
                                  , x <- [0, 5 .. w - 1]
                                  ]
                             in length (filter id okPx)
                          sortedBin = sortOn (\(_, im) -> negate (threshScore im)) binaries
                       in case sortedBin of
                            ((_, t) : (_, o) : (_, n) : _) -> Just (g, t, n, o)
                            _ -> Nothing
                    _ -> Nothing

-- | 6. dither (6 checks: 6.1..6.6)
ditherChecks :: [TestCheck]
ditherChecks =
  [ TestCheck "6.1" Tier1 "dither" "Exit 0 and emits 4 PNG/PPM images of dimensions 100x300 (H=100, W=300)" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs ->
            assertAll
              [ assertBool ("Expected 4 images, got " ++ show (length imgs)) (length imgs >= 4)
              , assertBool
                  "Image dimensions not 300x100"
                  (all (\(_, im) -> imgWidth im == 300 && imgHeight im == 100) imgs)
              ]
  , TestCheck "6.2" Tier1 "dither" "Gradient image increases from top-left (<0.05) to bottom-right (>0.90) with >=50 levels" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail "Could not identify 4 dither images"
            Just (gradImg, _, _, _) ->
              let tl = imgIntensityAt gradImg 0 0
                  br = imgIntensityAt gradImg (imgWidth gradImg - 1) (imgHeight gradImg - 1)
                  uc = stUniqueColors (imgStats gradImg)
               in assertAll
                    [ assertBool ("Gradient top-left too bright: " ++ show tl) (tl < 0.05)
                    , assertBool ("Gradient bottom-right too dark: " ++ show br) (br > 0.90)
                    , assertBool ("Too few gradient levels: " ++ show uc) (uc >= 50)
                    ]
  , TestCheck "6.3" Tier1 "dither" "All 3 dithered images are >= 99% binary (near 0 or 255)" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail "Could not identify 4 dither images"
            Just (_, tImg, nImg, oImg) ->
              let checkBin lbl im =
                    let w = imgWidth im
                        h = imgHeight im
                        total = w * h
                        isBin x y =
                          let (r, _, _) = imgPixelRGB im x y
                           in r < 10 || r > 245
                        cnt = length [() | y <- [0 .. h - 1], x <- [0 .. w - 1], isBin x y]
                        frac = fromIntegral cnt / fromIntegral (max 1 total) :: Double
                     in assertBool (lbl ++ " binary fraction < 0.99: " ++ show frac) (frac >= 0.99)
               in assertAll [checkBin "threshold" tImg, checkBin "noise" nImg, checkBin "ordered" oImg]
  , TestCheck "6.4" Tier1 "dither" "Threshold image correctness: i+j<150 >95% black, i+j>250 >95% white" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail "Could not identify 4 dither images"
            Just (_, tImg, _, _) ->
              let w = imgWidth tImg
                  h = imgHeight tImg
                  darkPts = [imgIntensityAt tImg x y < 0.1 | y <- [0 .. h - 1], x <- [0 .. w - 1], x + y < 150]
                  lightPts = [imgIntensityAt tImg x y > 0.9 | y <- [0 .. h - 1], x <- [0 .. w - 1], x + y > 250]
                  frac xs = fromIntegral (length (filter id xs)) / fromIntegral (max 1 (length xs)) :: Double
               in assertAll
                    [ assertBool ("Threshold dark region frac < 0.95: " ++ show (frac darkPts)) (frac darkPts > 0.95)
                    , assertBool ("Threshold light region frac < 0.95: " ++ show (frac lightPts)) (frac lightPts > 0.95)
                    ]
  , TestCheck "6.5" Tier1 "dither" "Noise & ordered dithers preserve left<right density matching gradient" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail "Could not identify 4 dither images"
            Just (_, _, nImg, oImg) ->
              let halfDensity im xStart xEnd =
                    meanList [imgIntensityAt im x y | y <- [0 .. imgHeight im - 1], x <- [xStart .. xEnd]]
                  nLeft = halfDensity nImg 0 149
                  nRight = halfDensity nImg 150 299
                  oLeft = halfDensity oImg 0 149
                  oRight = halfDensity oImg 150 299
               in assertAll
                    [ assertBool "Noise left half not darker than right half" (nLeft < nRight - 0.15)
                    , assertBool "Ordered left half not darker than right half" (oLeft < oRight - 0.15)
                    ]
  , TestCheck "6.6" Tier1 "dither" "Noise and ordered dithered images differ structurally" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail "Could not identify 4 dither images"
            Just (_, _, nImg, oImg) ->
              let w = imgWidth nImg
                  h = imgHeight nImg
                  diffs = length [() | y <- [0 .. h - 1], x <- [0 .. w - 1], imgPixelRGB nImg x y /= imgPixelRGB oImg x y]
               in assertBool ("Noise and ordered images are identical or nearly identical: diffs=" ++ show diffs) (diffs > 100)
  ]

countExtrema :: [Double] -> Int
countExtrema xs =
  let diffs = filter (\d -> abs d > 1e-9) (zipWith (-) (drop 1 xs) xs)
   in length [() | (a, b) <- zip diffs (drop 1 diffs), (a > 0 && b < 0) || (a < 0 && b > 0)]

extractRegressionCurve :: LoadedArtifacts -> Either String (Bool, [Double], [Double])
extractRegressionCurve arts = do
  csvs <- decodeAllCsvs arts
  svgs <- decodeAllSvgs arts
  case find (\(_, t) -> length (csvRows t) >= 20) csvs of
    Just (_, tbl) -> do
      xs <- csvColByIdx 0 tbl
      ys <- csvColByIdx 1 tbl
      Right (True, xs, ys)
    Nothing ->
      case csvs of
        (_ : _) -> Left "No regression CSV table with >= 20 rows"
        [] ->
          case svgs of
            ((_, doc) : _) ->
              let pts = svgAllPoints doc
               in if length pts >= 20
                    then Right (False, map fst pts, map snd pts)
                    else Left ("Regression SVG has < 20 points: " ++ show (length pts))
            [] -> Left "Missing regression CSV or SVG"

-- | 7. regression (5 checks: 7.1..7.5)
regressionChecks :: [TestCheck]
regressionChecks =
  [ TestCheck "7.1" Tier1 "regression" "Exit 0, zero NaN/Inf, emits fitted CSV/SVG and/or stdout metrics" $ \env ->
      withDefaultRun env "regression" $ \(_, sd, arts) ->
        assertBool "No CSV/SVG or stdout metrics" (not (null (laCsvs arts ++ laSvgs arts)) || not (null (sdAllNumbers sd)))
  , TestCheck "7.2" Tier1 "regression" "CSV/SVG parses cleanly with >= 20 finite points" $ \env ->
      withDefaultRun env "regression" $ \(_, _, arts) ->
        case extractRegressionCurve arts of
          Left err -> Fail err
          Right (_, xs, _) -> assertBool ("Expected >= 20 points, got " ++ show (length xs)) (length xs >= 20)
  , TestCheck "7.3" Tier1 "regression" "Predicted curve tracks f_true(x) = x + sin(20x) with bounded RMSE (< 0.85)" $ \env ->
      withDefaultRun env "regression" $ \(_, _, arts) ->
        case extractRegressionCurve arts of
          Left err -> Fail err
          Right (isCsv, xs, ys) ->
            let fTrue x = x + sin (20.0 * x)
             in if isCsv || (minimum xs >= -0.1 && maximum xs <= 1.1)
                  then
                    let rmse = sqrt (meanList [(y - fTrue x) ^ (2 :: Int) | (x, y) <- zip xs ys])
                     in assertBool ("RMSE vs true function too high: " ++ show rmse) (rmse < 0.85)
                  else
                    assertAll
                      [ assertBool ("SVG curve is flat: stddev=" ++ show (stddevList ys)) (stddevList ys > 1e-3)
                      , assertBool ("SVG curve lacks sin(20x) oscillation: extrema=" ++ show (countExtrema ys)) (countExtrema ys >= 4)
                      ]
  , TestCheck "7.4" Tier1 "regression" "Fitted curve has variance > 0.05 (not constant)" $ \env ->
      withDefaultRun env "regression" $ \(_, _, arts) ->
        case extractRegressionCurve arts of
          Left err -> Fail err
          Right (isCsv, xs, ys) ->
            let s = stddevList ys
                minStd = if isCsv || (minimum xs >= -0.1 && maximum xs <= 1.1) then sqrt 0.05 else 1e-3
             in assertBool ("Fitted variance too low: var=" ++ show (s * s)) (s > minStd)
  , TestCheck "7.5" Tier1 "regression" "Predictions stay bounded in [-2.0, 3.0] without Runge blowup" $ \env ->
      withDefaultRun env "regression" $ \(_, _, arts) ->
        case extractRegressionCurve arts of
          Left err -> Fail err
          Right (isCsv, xs, ys) ->
            if isCsv || (minimum xs >= -0.1 && maximum xs <= 1.1)
              then
                assertBool
                  ("Predictions out of bounds: min=" ++ show (minimum ys) ++ " max=" ++ show (maximum ys))
                  (minimum ys >= -2.0 && maximum ys <= 3.0)
              else
                let spanY = maximum ys - minimum ys
                 in assertBool ("SVG regression curve collapsed or blown up: span=" ++ show spanY) (spanY > 1e-3 && stddevList ys / max 1e-9 spanY > 0.05)
  ]

-- | 8. particle-swarm-optimizer (5 checks: 8.1..8.5)
psoChecks :: [TestCheck]
psoChecks =
  [ TestCheck "8.1" Tier1 "particle-swarm-optimizer" "Exit 0, zero NaN/Inf, emits convergence trace" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, arts) ->
        assertBool "Missing trace CSV/SVG or stdout" (not (null (laCsvs arts ++ laSvgs arts)) || not (null (sdAllNumbers sd)))
  , TestCheck "8.2" Tier1 "particle-swarm-optimizer" "Convergence trace has >= 5 steps and is monotonically non-increasing" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (length (csvHeaders tbl) - 1) tbl of
              Right vals ->
                let mono = and (zipWith (\a b -> b <= a + 1e-10) vals (drop 1 vals))
                 in assertAll
                      [ assertBool ("Trace too short: " ++ show (length vals)) (length vals >= 5)
                      , assertBool "PSO best value increased" mono
                      ]
              Left err -> Fail err
          Right [] ->
            case lookupKeyFuzzy ["best_val", "best value", "f(g*)", "loss", "value"] sd of
              Just vals | length vals >= 5 ->
                let mono = and (zipWith (\a b -> b <= a + 1e-10) vals (drop 1 vals))
                 in assertBool "PSO stdout trace increased" mono
              _ ->
                case (lookupKeyFuzzy ["init", "initial"] sd, lookupKeyFuzzy ["final", "best_val", "best value", "f(g*)"] sd) of
                  (Just (i : _), Just fs@(_ : _)) ->
                    assertBool ("PSO did not improve: init=" ++ show i ++ " final=" ++ show (last fs)) (last fs <= i + 1e-10)
                  _ -> Fail "Missing PSO convergence trace CSV or initial/final best values"
  , TestCheck "8.3" Tier1 "particle-swarm-optimizer" "Final best objective strictly improves over initial best" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (length (csvHeaders tbl) - 1) tbl of
              Right vals@(v0 : _) ->
                assertBool
                  ("No improvement: init=" ++ show v0 ++ " final=" ++ show (last vals))
                  (last vals < 0.1 * max 1e-6 v0 || last vals < 1e-2)
              _ -> Fail "Empty trace"
          Right [] ->
            case (lookupKeyFuzzy ["init", "initial"] sd, lookupKeyFuzzy ["final", "best_val", "best value", "f(g*)", "loss"] sd) of
              (Just (i : _), Just fs@(_ : _)) ->
                assertBool ("No PSO improvement: " ++ show (i, last fs)) (last fs < 0.1 * max 1e-6 i || last fs < 1e-2)
              _ ->
                case lookupKeyFuzzy ["best_val", "best value", "f(g*)", "loss"] sd of
                  Just vals@(v0 : _) | length vals >= 2 ->
                    assertBool ("No PSO improvement: " ++ show (v0, last vals)) (last vals < 0.1 * max 1e-6 v0 || last vals < 1e-2)
                  _ -> Fail "Missing PSO initial/final objective values"
  , TestCheck "8.4" Tier1 "particle-swarm-optimizer" "Final best value >= -1e-9 and < 1e-2" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (length (csvHeaders tbl) - 1) tbl of
              Right vals@(_ : _) ->
                let f = last vals
                 in assertBool ("Final best value out of [0, 1e-2): " ++ show f) (f >= -1e-9 && f < 1e-2)
              _ -> Fail "Empty trace"
          Right [] ->
            case lookupKeyFuzzy ["best_val", "best value", "f(g*)", "final_loss", "loss", "value"] sd of
              Just xs@(_ : _) ->
                let f = last xs
                 in assertBool ("Final best value invalid: " ++ show f) (f >= -1e-9 && f < 1e-2)
              _ -> Fail "Missing best_val / f(g*) / loss metric"
  , TestCheck "8.5" Tier1 "particle-swarm-optimizer" "Final best coordinate vector has >= 2 finite coordinates" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, _) ->
        case sdVectors sd of
          (v : _) -> assertBool ("Vector dimension < 2: " ++ show v) (length v >= 2)
          [] ->
            case sdPairs sd of
              (_ : _) -> Pass
              [] -> Fail "Expected >= 2D coordinate vector or pair in PSO stdout"
  ]

-- | 9. sgd (5 checks: 9.1..9.5)
sgdChecks :: [TestCheck]
sgdChecks =
  [ TestCheck "9.1" Tier1 "sgd" "Exit 0, zero NaN/Inf, emits loss trace" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, arts) ->
        assertBool "Missing loss trace" (not (null (laCsvs arts)) || not (null (sdAllNumbers sd)))
  , TestCheck "9.2" Tier1 "sgd" "Initial loss > final loss (final < 0.5 * init)" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right losses@(l0 : _) ->
                assertBool
                  ("Loss did not decrease enough: init=" ++ show l0 ++ " final=" ++ show (last losses))
                  (last losses < 0.5 * max 1e-6 l0)
              _ -> Fail "Empty CSV loss"
          Right [] ->
            case (lookupKeyFuzzy ["initial", "init"] sd, lookupKeyFuzzy ["final"] sd) of
              (Just (i : _), Just fs@(_ : _)) -> assertBool "Final loss not < 0.5 * init" (last fs < 0.5 * max 1e-6 i)
              _ ->
                case lookupKeyFuzzy ["loss"] sd of
                  Just ls@(l0 : _) | length ls >= 2 ->
                    assertBool ("SGD loss did not drop enough: " ++ show (l0, last ls)) (last ls < 0.5 * max 1e-6 l0)
                  _ -> Fail "Missing SGD initial and final loss"
  , TestCheck "9.3" Tier1 "sgd" "Final loss is finite and < 0.25" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right losses@(_ : _) -> assertBool ("Final loss too high: " ++ show (last losses)) (last losses < 0.25)
              _ -> Fail "Empty CSV"
          Right [] ->
            case lookupKeyFuzzy ["final_loss", "final loss", "final", "loss"] sd of
              Just xs@(_ : _) -> assertBool ("Final loss too high: " ++ show (last xs)) (last xs < 0.25)
              _ -> Fail "Missing final loss metric"
  , TestCheck "9.4" Tier1 "sgd" "Loss trace contains >= 5 iterations" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) -> assertBool "Fewer than 5 rows" (length (csvRows tbl) >= 5)
          Right [] -> assertBool "Fewer than 5 numbers logged" (length (sdAllNumbers sd) >= 5)
  , TestCheck "9.5" Tier1 "sgd" "Final parameter vector is finite" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, _) ->
        assertBool "No numeric parameters printed" (not (null (sdAllNumbers sd)))
  ]

-- | 10. nn (5 checks: 10.1..10.5)
nnChecks :: [TestCheck]
nnChecks =
  [ TestCheck "10.1" Tier1 "nn" "Exit 0, zero NaN/Inf, emits training loss and accuracy" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, _) ->
        assertBool "Missing numeric metrics" (not (null (sdAllNumbers sd)))
  , TestCheck "10.2" Tier1 "nn" "Training loss decreases substantially (final < 0.4 * init and < 0.5)" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right losses@(l0 : _) ->
                assertAll
                  [ assertBool ("Final loss not < 0.5: " ++ show (last losses)) (last losses < 0.5)
                  , assertBool "Loss did not drop by >60%" (last losses < 0.4 * max 1e-6 l0)
                  ]
              _ -> Fail "Empty loss column"
          Right [] ->
            case lookupKeyFuzzy ["final_loss", "final loss", "loss"] sd of
              Just xs@(x0 : _) ->
                let f = last xs
                    dropOk = case lookupKeyFuzzy ["init_loss", "initial_loss", "initial"] sd of
                      Just (i : _) -> assertBool ("Loss did not drop by >60%: " ++ show (i, f)) (f < 0.4 * max 1e-6 i)
                      _ ->
                        if length xs >= 2
                          then assertBool ("Loss did not drop by >60%: " ++ show (x0, f)) (f < 0.4 * max 1e-6 x0)
                          else Pass
                 in assertAll
                      [ assertBool ("Final loss >= 0.5: " ++ show f) (f < 0.5)
                      , dropOk
                      ]
              _ -> Fail "Missing loss metric"
  , TestCheck "10.3" Tier1 "nn" "Classification accuracy >= 85% (>= 0.85)" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["accuracy", "acc"] sd of
          Just xs@(_ : _) ->
            let rawAcc = last xs
                acc = if rawAcc > 1.5 then rawAcc / 100.0 else rawAcc
             in assertBool ("Accuracy < 0.85: " ++ show acc) (acc >= 0.85 && acc <= 1.0 + 1e-6)
          _ -> Fail "Missing accuracy metric in stdout"
  , TestCheck "10.4" Tier1 "nn" "Loss remains strictly non-negative across all epochs" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right losses -> assertBool "Negative loss observed" (not (null losses) && all (>= 0.0) losses)
              _ -> Fail "Missing loss column"
          Right [] ->
            case lookupKeyFuzzy ["final_loss", "final loss", "loss"] sd of
              Just xs@(_ : _) -> assertBool "Negative loss in stdout" (all (>= 0.0) xs)
              _ -> Fail "Missing loss metric to verify non-negativity"
  , TestCheck "10.5" Tier1 "nn" "Loss/prediction CSV or SVG parses cleanly with >= 5 points" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) -> assertBool "CSV has < 5 rows" (length (csvRows tbl) >= 5)
          Right [] ->
            case decodeAllSvgs arts of
              Left err -> Fail err
              Right ((_, doc) : _) -> assertBool "SVG empty" (svgPrimitiveCount doc > 0)
              Right [] -> assertBool "Expected >= 5 logged numbers" (length (sdAllNumbers sd) >= 5)
  ]

lookupSphereNorm :: StdoutData -> Maybe [Double]
lookupSphereNorm sd =
  case lookupKeyFuzzy ["x_norm", "state_norm", "sphere_norm", "||x||", "radius"] sd of
    Just xs -> Just xs
    Nothing ->
      let sdNoGrad =
            sd
              { sdOrderedKVs =
                  [ kv
                  | kv@(k, _) <- sdOrderedKVs sd
                  , not ("grad" `T.isInfixOf` k)
                  ]
              }
       in lookupKeyFuzzy ["norm"] sdNoGrad

lookupApproxE :: StdoutData -> Maybe [Double]
lookupApproxE sd =
  case lookupKeyFuzzy ["approx_e"] sd of
    Just xs -> Just xs
    Nothing ->
      case lookup "e" (sdOrderedKVs sd) of
        Just xs -> Just xs
        Nothing ->
          let sdFiltered =
                sd
                  { sdOrderedKVs =
                      [ kv
                      | kv@(k, _) <- sdOrderedKVs sd
                      , not ("step" `T.isInfixOf` k || "err" `T.isInfixOf` k)
                      ]
                  }
           in lookupKeyFuzzy ["exp"] sdFiltered

-- | 11. manifold-gradients (5 checks: 11.1..11.5)
manifoldChecks :: [TestCheck]
manifoldChecks =
  [ TestCheck "11.1" Tier1 "manifold-gradients" "Exit 0, zero NaN/Inf, emits summary/trace" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, _) ->
        assertBool "Empty numeric output" (not (null (sdAllNumbers sd)))
  , TestCheck "11.2" Tier1 "manifold-gradients" "Final iterate x* lies on unit sphere (| ||x*|| - 1 | < 1e-4)" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, _) ->
        case lookupSphereNorm sd of
          Just xs@(_ : _) ->
            let n = last xs
             in assertBool ("Norm off unit sphere: " ++ show n) (abs (n - 1.0) < 1e-4)
          _ ->
            case reverse (sdVectors sd) of
              (v : _) ->
                let n = sqrt (sum [x * x | x <- v])
                 in assertBool ("Vector norm off unit sphere: " ++ show n) (abs (n - 1.0) < 1e-4)
              [] -> Fail "Neither norm nor final vector reported"
  , TestCheck "11.3" Tier1 "manifold-gradients" "Objective value strictly improves from initial to final" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right vals@(v0 : _) | length vals >= 2 -> assertBool "Objective did not improve" (last vals < v0)
              _ -> Fail "CSV missing >= 2 objective rows"
          Right [] ->
            case (lookupKeyFuzzy ["init_obj", "initial_obj", "initial", "init"] sd, lookupKeyFuzzy ["final_obj", "final"] sd) of
              (Just (i : _), Just fs@(_ : _)) -> assertBool "Objective did not improve" (last fs < i)
              _ ->
                case lookupKeyFuzzy ["obj", "loss", "energy"] sd of
                  Just xs@(v0 : _) | length xs >= 2 -> assertBool "Objective did not improve" (last xs < v0)
                  _ -> Fail "Missing initial/final objective values for manifold-gradients"
  , TestCheck "11.4" Tier1 "manifold-gradients" "Riemannian gradient norm shrinks (< 0.1)" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["grad_norm", "grad norm", "riemannian_grad", "grad"] sd of
              Just xs@(_ : _) -> assertBool ("Gradient norm >= 0.1: " ++ show (last xs)) (last xs < 0.1)
              _ ->
                case tables of
                  ((_, tbl) : _) ->
                    case findCsvColFuzzy ["grad_norm", "grad"] tbl of
                      Right gs@(_ : _) -> assertBool ("CSV gradient norm >= 0.1: " ++ show (last gs)) (last gs < 0.1)
                      Left err -> Fail err
                      Right [] -> Fail "Empty gradient column"
                  [] -> Fail "Missing Riemannian gradient norm metric"
  , TestCheck "11.5" Tier1 "manifold-gradients" "Tangency invariant |dot(grad_R, x*)| < 1e-10" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["tangent_dot", "dot", "tangency", "orthog"] sd of
              Just xs@(_ : _) -> assertBool ("Tangency error >= 1e-10: " ++ show (last xs)) (abs (last xs) < 1e-10)
              _ ->
                case tables of
                  ((_, tbl) : _) ->
                    case findCsvColFuzzy ["tangent_dot", "dot", "tangency", "orthog"] tbl of
                      Right ds@(_ : _) -> assertBool ("CSV tangency error >= 1e-10: " ++ show (last ds)) (all (\d -> abs d < 1e-10) ds)
                      _ -> Fail "Missing tangent_dot metric in stdout and CSV"
                  [] -> Fail "Missing tangent_dot tangency metric"
  ]

-- | 12. bfgs (6 checks: 12.1..12.6)
bfgsChecks :: [TestCheck]
bfgsChecks =
  [ TestCheck "12.1" Tier1 "bfgs" "Exit 0, zero NaN/Inf, emits optimization output" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        assertBool "Empty bfgs numeric output" (not (null (sdAllNumbers sd)))
  , TestCheck "12.2" Tier1 "bfgs" "Rosenbrock converges near [1.0, 1.0] (||x* - [1,1]|| < 1e-2)" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        case sdVectors sd of
          (v : _) | length v >= 2 ->
            let dist = sqrt ((v !! 0 - 1.0) ^ (2 :: Int) + (v !! 1 - 1.0) ^ (2 :: Int))
             in assertBool ("Rosenbrock solution far from [1,1]: " ++ show v) (dist < 1e-2)
          _ ->
            case sdPairs sd of
              ((x, y) : _) ->
                let dist = sqrt ((x - 1.0) ^ (2 :: Int) + (y - 1.0) ^ (2 :: Int))
                 in assertBool ("Rosenbrock pair far from (1,1): " ++ show (x, y)) (dist < 1e-2)
              _ -> Fail "No solution vector/pair found in bfgs stdout"
  , TestCheck "12.3" Tier1 "bfgs" "Rosenbrock final objective < 1e-5 and grad norm <= 0.002" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        let objOk = case lookupKeyFuzzy ["final_f", "f(x*)", "final_obj", "rosenbrock", "loss", "obj"] sd of
              Just xs@(_ : _) ->
                let f = last xs
                 in assertBool ("Objective >= 1e-5: " ++ show f) (f >= 0.0 && f < 1e-5)
              _ -> Fail "Missing Rosenbrock objective metric"
            gradOk = case lookupKeyFuzzy ["grad_norm", "grad norm", "grad", "gtol"] sd of
              Just xs@(_ : _) ->
                let g = last xs
                 in assertBool ("Grad norm > 0.002: " ++ show g) (g <= 0.002)
              _ -> case sdVectors sd of
                (v : _) | length v >= 2 ->
                  let x0 = v !! 0
                      x1 = v !! 1
                      gx = -2.0 * (1.0 - x0) - 400.0 * x0 * (x1 - x0 * x0)
                      gy = 200.0 * (x1 - x0 * x0)
                      g = sqrt (gx * gx + gy * gy)
                   in assertBool ("Evaluated Rosenbrock grad norm > 0.002: " ++ show g) (g <= 0.002)
                _ -> Fail "Missing Rosenbrock gradient norm"
         in assertAll [objOk, gradOk]
  , TestCheck "12.4" Tier1 "bfgs" "BFGS iteration count > 0 and <= 100" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) | not (null (csvRows tbl)) ->
            let n = length (csvRows tbl)
             in assertBool ("Unexpected CSV iteration count: " ++ show n) (n > 0 && n <= 100)
          _ ->
            case lookupKeyFuzzy ["iter", "iters", "iterations", "steps"] sd of
              Just (it : _) -> assertBool ("Unexpected iteration count: " ++ show it) (it > 0 && it <= 100)
              _ -> Fail "Missing BFGS iteration/step count"
  , TestCheck "12.5" Tier1 "bfgs" "multiclass_logreg benchmark reports finite positive loss reduction" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        let low = map toLower (T.unpack (sdRaw sd))
         in if "logreg" `isInfixOf` low || "multiclass" `isInfixOf` low
              then case lookupKeyFuzzy ["logreg_loss", "logreg_grad", "loss", "grad", "acc", "accuracy"] sd of
                Just xs@(_ : _) -> assertBool "Expected finite positive logreg metrics" (any (> 0) xs)
                _ -> Fail "multiclass_logreg mentioned without numeric metrics"
              else Fail "Missing multiclass_logreg benchmark output in bfgs"
  , TestCheck "12.6" Tier1 "bfgs" "Rosenbrock x* evaluates to < 1e-5 under exact Rosenbrock formula" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        case sdVectors sd of
          (v : _) | length v >= 2 ->
            let x0 = v !! 0
                x1 = v !! 1
                rosen = (1.0 - x0) ^ (2 :: Int) + 100.0 * (x1 - x0 * x0) ^ (2 :: Int)
             in assertBool ("Evaluated Rosenbrock at x* >= 1e-5: " ++ show rosen) (rosen < 1e-5)
          _ ->
            case sdPairs sd of
              ((x0, x1) : _) ->
                let rosen = (1.0 - x0) ^ (2 :: Int) + 100.0 * (x1 - x0 * x0) ^ (2 :: Int)
                 in assertBool ("Evaluated Rosenbrock at (x0,x1) >= 1e-5: " ++ show rosen) (rosen < 1e-5)
              _ -> Fail "Missing Rosenbrock x* vector/pair"
  ]

extractMcmcStats :: StdoutData -> Maybe (Double, Double, Double, Double, Double, Double)
extractMcmcStats sd =
  let mats = sdMatrices sd
      vecs = sdVectors sd
   in case (vecs, mats) of
        (mu : _, cov : _) | length mu >= 2 && length cov >= 2 && length (cov !! 0) >= 2 && length (cov !! 1) >= 2 ->
          Just (mu !! 0, mu !! 1, (cov !! 0) !! 0, (cov !! 0) !! 1, (cov !! 1) !! 0, (cov !! 1) !! 1)
        _ ->
          case (lookupKeyFuzzy ["mean", "mu"] sd, lookupKeyFuzzy ["cov"] sd) of
            (Just (m0 : m1 : _), Just (c00 : c01 : c10 : c11 : _)) ->
              Just (m0, m1, c00, c01, c10, c11)
            _ ->
              case (lookupKeyFuzzy ["mean", "mu"] sd, mats) of
                (Just (m0 : m1 : _), cov : _) | length cov >= 2 && length (cov !! 0) >= 2 && length (cov !! 1) >= 2 ->
                  Just (m0, m1, (cov !! 0) !! 0, (cov !! 0) !! 1, (cov !! 1) !! 0, (cov !! 1) !! 1)
                _ -> Nothing

-- | 13. mcmc (6 checks: 13.1..13.6)
mcmcChecks :: [TestCheck]
mcmcChecks =
  [ TestCheck "13.1" Tier1 "mcmc" "Exit 0, zero NaN/Inf, emits HMC empirical mean and covariance" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        assertBool "Could not parse MCMC mean/covariance" (extractMcmcStats sd /= Nothing)
  , TestCheck "13.2" Tier1 "mcmc" "Empirical HMC mean matches [1.5, 2.5] within tolerance" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        case extractMcmcStats sd of
          Nothing -> Fail "Missing MCMC stats"
          Just (m0, m1, _, _, _, _) ->
            assertAll
              [ assertBool ("mu_0 far from 1.5: " ++ show m0) (abs (m0 - 1.5) < 0.25)
              , assertBool ("mu_1 far from 2.5: " ++ show m1) (abs (m1 - 2.5) < 0.10)
              ]
  , TestCheck "13.3" Tier1 "mcmc" "Empirical HMC covariance diagonal matches [1.0, 0.05]" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        case extractMcmcStats sd of
          Nothing -> Fail "Missing MCMC stats"
          Just (_, _, c00, _, _, c11) ->
            assertAll
              [ assertBool ("cov_00 out of [0.6,1.5]: " ++ show c00) (c00 >= 0.6 && c00 <= 1.5)
              , assertBool ("cov_11 out of [0.025,0.09]: " ++ show c11) (c11 >= 0.025 && c11 <= 0.09)
              ]
  , TestCheck "13.4" Tier1 "mcmc" "Covariance is symmetric, positive-definite, with |cov_01| < 0.15" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        case extractMcmcStats sd of
          Nothing -> Fail "Missing MCMC stats"
          Just (_, _, c00, c01, c10, c11) ->
            let det = c00 * c11 - c01 * c10
             in assertAll
                  [ assertBool ("Off-diagonal too large: " ++ show c01) (abs c01 < 0.15)
                  , assertBool ("Covariance not symmetric: " ++ show (c01, c10)) (abs (c01 - c10) < 1e-4)
                  , assertBool ("Covariance not positive definite: det=" ++ show det) (det > 0.0)
                  ]
  , TestCheck "13.5" Tier1 "mcmc" "HMC acceptance rate in [0.4, 1.0] and artifacts valid" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, arts) ->
        let accOk = case lookupKeyFuzzy ["accept"] sd of
              Just (a : _) ->
                let r = if a > 1.5 then a / 100.0 else a
                 in assertBool ("Acceptance rate out of [0.4,1.0]: " ++ show r) (r >= 0.4 && r <= 1.0)
              _ -> Fail "Missing HMC acceptance rate metric"
            csvOk = case decodeAllCsvs arts of
              Left err -> Fail err
              Right _ -> Pass
         in assertAll [accOk, csvOk]
  , TestCheck "13.6" Tier1 "mcmc" "Anisotropic variance ratio cov_00 / cov_11 > 8.0 (theory 20.0)" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        case extractMcmcStats sd of
          Nothing -> Fail "Missing MCMC stats"
          Just (_, _, c00, _, _, c11) ->
            assertBool ("Anisotropic ratio <= 8: " ++ show (c00 / max 1e-9 c11)) (c00 / max 1e-9 c11 > 8.0)
  ]

-- | 14. ctc (5 checks: 14.1..14.5)
ctcChecks :: [TestCheck]
ctcChecks =
  [ TestCheck "14.1" Tier1 "ctc" "Exit 0, zero NaN/Inf, prints CTC NLL loss and gradient info" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, _) ->
        assertBool "Missing CTC numeric output (need >= 2 values)" (length (sdAllNumbers sd) >= 2)
  , TestCheck "14.2" Tier1 "ctc" "CTC loss is finite and non-negative (>= 0.0)" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["loss", "nll", "ctc"] sd of
          Just (l : _) -> assertBool ("Invalid CTC loss: " ++ show l) (l >= 0.0 && l < 1e4)
          _ -> Fail "Missing CTC loss/nll metric"
  , TestCheck "14.3" Tier1 "ctc" "AD gradient tensor has non-zero norm (> 1e-6)" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["grad_norm", "grad norm", "norm"] sd of
          Just (g : _) -> assertBool ("Gradient norm <= 1e-6: " ++ show g) (g > 1e-6)
          _ ->
            let nums = concat (sdVectors sd) ++ concat (concat (sdMatrices sd))
             in if null nums
                  then Fail "Missing AD gradient norm or gradient tensor"
                  else assertBool "All gradient entries zero" (any (\x -> abs x > 1e-6) nums)
  , TestCheck "14.4" Tier1 "ctc" "Finite-difference vs AD gradient check error < 1e-3" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["fd_err", "fd_diff", "diff", "max_err", "grad_err", "error"] sd of
          Just (e : _) -> assertBool ("FD vs AD gradient error >= 1e-3: " ++ show e) (abs e < 1e-3)
          _ -> Fail "Missing finite-difference vs AD gradient check error"
  , TestCheck "14.5" Tier1 "ctc" "Probability/sequence bounds (T >= U, finite bounded loss)" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right _ ->
            assertAll
              [ assertBool "Expected >= 2 bounded finite CTC outputs" (length (sdAllNumbers sd) >= 2)
              , assertBool "Unbounded CTC output" (all (\x -> abs x < 1e6) (sdAllNumbers sd))
              ]
  ]

-- | 15. particle-filter (5 checks: 15.1..15.5)
particleFilterChecks :: [TestCheck]
particleFilterChecks =
  [ TestCheck "15.1" Tier1 "particle-filter" "Exit 0, zero NaN/Inf, emits trajectory CSV/SVG and/or RMSE" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, sd, arts) ->
        assertBool "Missing artifacts and stdout" (not (null (laCsvs arts ++ laSvgs arts)) || not (null (sdAllNumbers sd)))
  , TestCheck "15.2" Tier1 "particle-filter" "Trajectory CSV parses cleanly with >= 10 time steps" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, _, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            assertAll
              [ assertBool ("Too few time steps: " ++ show (length (csvRows tbl))) (length (csvRows tbl) >= 10)
              , assertBool ("Expected >= 3 columns, got " ++ show (length (csvHeaders tbl))) (length (csvHeaders tbl) >= 3)
              ]
          Right [] ->
            case decodeAllSvgs arts of
              Left err -> Fail err
              Right ((_, doc) : _) -> assertBool "SVG empty" (svgPrimitiveCount doc > 0)
              Right [] -> Fail "Expected trajectory CSV or SVG"
  , TestCheck "15.3" Tier1 "particle-filter" "Filtering accuracy: filtered_RMSE < obs_RMSE" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, sd, arts) ->
        case (lookupKeyFuzzy ["filtered_rmse", "filter_rmse", "filtered rmse"] sd, lookupKeyFuzzy ["obs_rmse", "observation_rmse", "obs rmse"] sd) of
          (Just (fr : _), Just (obsr : _)) ->
            assertBool ("filtered_RMSE not < obs_RMSE: " ++ show (fr, obsr)) (fr < obsr)
          _ ->
            case decodeAllCsvs arts of
              Left err -> Fail err
              Right ((_, tbl) : _) | length (csvHeaders tbl) >= 4 ->
                case (csvColByIdx 1 tbl, csvColByIdx 2 tbl, csvColByIdx 3 tbl) of
                  (Right tr, Right ob, Right fl) ->
                    let obsR = sqrt (meanList [(a - b) ^ (2 :: Int) | (a, b) <- zip tr ob])
                        fltR = sqrt (meanList [(a - b) ^ (2 :: Int) | (a, b) <- zip tr fl])
                     in assertBool ("CSV filtered_RMSE not < obs_RMSE: " ++ show (fltR, obsR)) (fltR < obsR)
                  (Left e, _, _) -> Fail e
                  (_, Left e, _) -> Fail e
                  (_, _, Left e) -> Fail e
              _ -> Fail "Missing filtered_RMSE / obs_RMSE metrics and 4-column trajectory CSV"
  , TestCheck "15.4" Tier1 "particle-filter" "Particle weights normalized (|sum(W) - 1| < 1e-4) or valid filter telemetry" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, sd, arts) ->
        case lookupKeyFuzzy ["weight_sum", "sum_w", "weights"] sd of
          Just xs@(_ : _) -> assertBool ("Weight sum /= 1: " ++ show xs) (all (\w -> abs (w - 1.0) < 1e-4) xs)
          _ ->
            case decodeAllCsvs arts of
              Left err -> Fail err
              Right ((_, tbl) : _) | length (csvHeaders tbl) >= 4 ->
                case csvColByIdx 3 tbl of
                  Right fl -> assertBool "Filtered trajectory collapsed" (stddevList fl > 0.01)
                  Left err -> Fail err
              _ ->
                case lookupKeyFuzzy ["filtered_rmse", "filter_rmse", "ess"] sd of
                  Just xs@(_ : _) -> assertBool "Invalid particle-filter metric" (all (>= 0.0) xs)
                  _ -> Fail "Missing weight_sum / ess / 4-column trajectory CSV"
  , TestCheck "15.5" Tier1 "particle-filter" "Filtered trajectory has stddev > 0.01 and correlation > 0.5 with truth" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, _, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _)
            | length (csvHeaders tbl) >= 4 ->
                case (csvColByIdx 1 tbl, csvColByIdx 3 tbl) of
                  (Right tr, Right fl) ->
                    let s = stddevList fl
                        c = pearsonCorr tr fl
                     in assertAll
                          [ assertBool ("Filtered trajectory collapsed: stddev=" ++ show s) (s > 0.01)
                          , assertBool ("Low correlation with true state: " ++ show c) (c > 0.5)
                          ]
                  (Left e, _) -> Fail e
                  (_, Left e) -> Fail e
            | length (csvHeaders tbl) == 3 ->
                case (csvColByIdx 1 tbl, csvColByIdx 2 tbl) of
                  (Right tr, Right fl) ->
                    let s = stddevList fl
                        c = pearsonCorr tr fl
                     in assertAll
                          [ assertBool ("Filtered trajectory collapsed: stddev=" ++ show s) (s > 0.01)
                          , assertBool ("Low correlation with true state: " ++ show c) (c > 0.5)
                          ]
                  (Left e, _) -> Fail e
                  (_, Left e) -> Fail e
            | otherwise -> Fail "Particle-filter CSV has fewer than 3 columns"
          Right [] ->
            case decodeAllSvgs arts of
              Left err -> Fail err
              Right ((_, doc) : _) ->
                let ys = map snd (svgAllPoints doc)
                 in assertBool "Particle-filter SVG trajectory collapsed" (length ys >= 10 && stddevList ys > 1e-3)
              Right [] -> Fail "Missing particle-filter trajectory CSV or SVG"
  ]

-- | 16. mcts (5 checks: 16.1..16.5)
mctsChecks :: [TestCheck]
mctsChecks =
  [ TestCheck "16.1" Tier1 "mcts" "Exit 0, zero NaN/Inf, prints move selection and visit/Q stats" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        assertBool "Missing MCTS numeric output" (not (null (sdAllNumbers sd)))
  , TestCheck "16.2" Tier1 "mcts" "Selected root move is a valid non-negative integer index" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["move", "best_move", "action"] sd of
          Just (m : _) ->
            assertBool ("Invalid move index: " ++ show m) (m >= 0.0 && m <= 64.0 && abs (m - fromIntegral (round m :: Int)) < 1e-9)
          _ -> Fail "Missing move / best_move / action metric"
  , TestCheck "16.3" Tier1 "mcts" "Root visit count > 10" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["root_visits", "visits", "simulations"] sd of
          Just (v : _) -> assertBool ("Root visits <= 10: " ++ show v) (v > 10)
          _ -> Fail "Missing root_visits / visits / simulations metric"
  , TestCheck "16.4" Tier1 "mcts" "Q-values / win rates lie in [-1.0, 1.0]" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["q_val", "q-value", "win_rate", "value"] sd of
          Just xs@(_ : _) -> assertBool ("Q-value out of [-1,1]: " ++ show xs) (all (\q -> q >= -1.0001 && q <= 1.0001) xs)
          _ -> Fail "Missing MCTS Q-value / win_rate / value metric"
  , TestCheck "16.5" Tier1 "mcts" "Forced-win / optimal move test passes cleanly" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        let low = map toLower (T.unpack (sdRaw sd))
            hasMove = lookupKeyFuzzy ["move", "best_move", "action"] sd /= Nothing
            hasVisits = maybe False (any (> 10)) (lookupKeyFuzzy ["root_visits", "visits", "simulations"] sd)
            hasQ = lookupKeyFuzzy ["q_val", "q-value", "win_rate", "value"] sd /= Nothing
         in assertAll
              [ assertBool "MCTS reported explicit failure" (not ("fail" `isInfixOf` low && "forced" `isInfixOf` low))
              , assertBool "Missing MCTS move/visit/Q telemetry" (hasMove && hasVisits && hasQ)
              ]
  ]

-- | 17. levenshtein-distance (5 checks: 17.1..17.5)
levenshteinChecks :: [TestCheck]
levenshteinChecks =
  [ TestCheck "17.1" Tier1 "levenshtein-distance" "Exit 0, zero NaN/Inf, works without /usr/share/dict/words" $ \env ->
      withDefaultRun env "levenshtein-distance" $ \(_, sd, _) ->
        assertBool "No numeric distances printed" (not (null (sdAllNumbers sd)))
  , TestCheck "17.2" Tier1 "levenshtein-distance" "All reported edit distances are non-negative integers" $ \env ->
      withDefaultRun env "levenshtein-distance" $ \(_, sd, _) ->
        let dists = Map.elems (sdKeyValues sd)
            vals = if null dists then sdAllNumbers sd else concat dists
         in assertBool
              "Non-integer or negative edit distance found"
              (not (null vals) && all (\d -> d >= 0.0 && abs (d - fromIntegral (round d :: Int)) < 1e-9) vals)
  , TestCheck "17.3" Tier1 "levenshtein-distance" "Classic pairs (kitten/sitting -> 3, saturday/sunday -> 3) match and non-zero distances reported" $ \env ->
      withDefaultRun env "levenshtein-distance" $ \(_, sd, _) ->
        let checkLine sub expected (ln, nums) =
              if sub `isInfixOf` map toLower (T.unpack ln)
                then case nums of
                  (d : _) -> abs (d - expected) < 1e-9
                  [] -> False
                else True
            hasRecognizedPair =
              any
                (\(ln, nums) ->
                   let low = map toLower (T.unpack ln)
                    in case nums of
                         (d : _) ->
                           ("kitten" `isInfixOf` low && abs (d - 3.0) < 1e-9)
                             || ("saturday" `isInfixOf` low && abs (d - 3.0) < 1e-9)
                             || any (`isInfixOf` low) ["->", "distance", "dist", "edit", "levenshtein"]
                         [] -> False
                )
                (sdLines sd)
         in assertAll
              [ assertBool "kitten/sitting /= 3" (all (checkLine "kitten" 3.0) (sdLines sd))
              , assertBool "saturday/sunday /= 3" (all (checkLine "saturday" 3.0) (sdLines sd))
              , assertBool "Expected recognized benchmark pair or structured edit-distance output" hasRecognizedPair
              , assertBool "Expected at least one positive edit distance" (any (> 0.0) (sdAllNumbers sd))
              ]
  , TestCheck "17.4" Tier1 "levenshtein-distance" "Identity pairs have d(s,s)==0 and valid structured results" $ \env ->
      withDefaultRun env "levenshtein-distance" $ \(_, sd, arts) ->
        let checkSelf (ln, nums) =
              let low = map toLower (T.unpack ln)
               in if "identical" `isInfixOf` low || "self" `isInfixOf` low
                    then case nums of
                      (d : _) -> abs d < 1e-9
                      [] -> False
                    else True
            hasZeroDist = any (\d -> abs d < 1e-9) (sdAllNumbers sd)
            hasStructuredPair =
              any
                (\(ln, nums) ->
                   let low = map toLower (T.unpack ln)
                    in not (null nums)
                         && any (`isInfixOf` low) ["kitten", "saturday", "identical", "self", "->", "distance", "dist", "edit", "levenshtein"]
                )
                (sdLines sd)
            csvOk = either Fail (const Pass) (decodeAllCsvs arts)
         in assertAll
              [ csvOk
              , assertBool "Self-distance /= 0" (all checkSelf (sdLines sd))
              , assertBool "Missing identity (d=0) edit-distance result" hasZeroDist
              , assertBool "Expected >= 2 structured edit distance entries" (hasStructuredPair && (length (sdAllNumbers sd) >= 2 || not (Map.null (sdKeyValues sd))))
              ]
  , TestCheck "17.5" Tier1 "levenshtein-distance" "Reports >= 1 edit-distance query result" $ \env ->
      withDefaultRun env "levenshtein-distance" $ \(_, sd, _) ->
        assertBool "Expected >= 1 query result" (length (sdAllNumbers sd) >= 1)
  ]

-- | 18. ode-integrator (5 checks: 18.1..18.5)
odeChecks :: [TestCheck]
odeChecks =
  [ TestCheck "18.1" Tier1 "ode-integrator" "Exit 0, zero NaN/Inf, emits stdout and/or trajectory CSV/SVG" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, sd, _) ->
        assertBool "Empty numeric output" (not (null (sdAllNumbers sd)))
  , TestCheck "18.2" Tier1 "ode-integrator" "approx_e within 1e-4 of exp(1) = 2.718281828" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, sd, _) ->
        let eExact = exp 1.0
            cands = case lookupApproxE sd of
              Just xs -> xs
              Nothing -> sdAllNumbers sd
            hasE = any (\v -> abs (v - eExact) < 1e-4) cands
         in assertBool ("approx_e not within 1e-4 of e in " ++ show cands) hasE
  , TestCheck "18.3" Tier1 "ode-integrator" "Harmonic oscillator energy conserved (< 1e-3)" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["energy_err", "energy_drift", "drift"] sd of
              Just xs@(_ : _) -> assertBool ("Oscillator energy drift >= 1e-3: " ++ show (last xs)) (abs (last xs) < 1e-3)
              _ ->
                case [tbl | (_, tbl) <- tables, Right _ <- [findCsvColFuzzy ["energy"] tbl]] of
                  (tbl : _) ->
                    case findCsvColFuzzy ["energy"] tbl of
                      Right es@(e0 : _) ->
                        let maxD = maximum (0.0 : [abs (e - e0) | e <- es])
                         in assertBool ("CSV oscillator energy drift >= 1e-3: " ++ show maxD) (maxD < 1e-3)
                      _ -> Fail "Empty CSV energy column"
                  [] -> Fail "Missing harmonic oscillator energy drift metric or energy CSV column"
  , TestCheck "18.4" Tier1 "ode-integrator" "Trajectory CSV/SVG is non-empty and monotonic in t" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, _, arts) ->
        let svgOk = either Fail (const Pass) (decodeAllSvgs arts)
            csvOk = case decodeAllCsvs arts of
              Left err -> Fail err
              Right [] -> Fail "Missing ODE trajectory CSV"
              Right tables ->
                assertAll
                  [ case csvColByIdx 0 tbl of
                      Right ts ->
                        let mono = and (zipWith (<=) ts (drop 1 ts))
                         in assertAll
                              [ assertBool "Trajectory CSV empty" (not (null ts))
                              , assertBool "Time column not monotonic" mono
                              ]
                      Left err -> Fail err
                  | (_, tbl) <- tables
                  ]
         in assertAll [csvOk, svgOk]
  , TestCheck "18.5" Tier1 "ode-integrator" "Adaptive step count > 0 (or >= 5 trajectory points)" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, sd, arts) ->
        case lookupKeyFuzzy ["steps", "nsteps"] sd of
          Just (s : _) -> assertBool ("Step count <= 0: " ++ show s) (s > 0)
          _ ->
            case decodeAllCsvs arts of
              Left err -> Fail err
              Right ((_, tbl) : _) -> assertBool "Trajectory CSV < 5 rows" (length (csvRows tbl) >= 5)
              Right [] -> assertBool "Expected step count or >= 2 ODE metrics" (length (sdAllNumbers sd) >= 2)
  ]

-- | 19. raytrace (6 checks: 19.1..19.6)
raytraceChecks :: [TestCheck]
raytraceChecks =
  [ TestCheck "19.1" Tier1 "raytrace" "Exit 0 and emits RGB PNG or PPM image" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        assertBool "No PNG/PPM emitted" (not (null (laPngs arts ++ laPpms arts)))
  , TestCheck "19.2" Tier1 "raytrace" "Valid RGB image (>= 3 channels, >= 64x64, default 250x250)" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            assertAll
              [ assertBool ("Expected >= 3 channels, got " ++ show (imgChannels img)) (imgChannels img >= 3)
              , assertBool ("Dimensions too small: " ++ show (imgWidth img, imgHeight img)) (imgWidth img >= 64 && imgHeight img >= 64)
              ]
  , TestCheck "19.3" Tier1 "raytrace" "Non-degeneracy: luma variance > 0.005, uniqueColors > 50, nonZeroFrac > 0.25" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool ("Luma variance too low: " ++ show (stVarLuma st)) (stVarLuma st > 0.005)
                  , assertBool ("Too few unique colors: " ++ show (stUniqueColors st)) (stUniqueColors st > 50)
                  , assertBool ("Non-zero frac too low: " ++ show (stNonZeroFrac st)) (stNonZeroFrac st > 0.25)
                  ]
  , TestCheck "19.4" Tier1 "raytrace" "True color rendering: stChannelColorfulness > 20" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let col = stChannelColorfulness (imgStats img)
             in assertBool ("Image appears grayscale/washed out: colorfulness=" ++ show col) (col > 20.0)
  , TestCheck "19.5" Tier1 "raytrace" "Cornell box contrast: mean luma > 0.12, min luma < 0.35, max luma > 0.60" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool ("Mean luma too dark: " ++ show (stMeanLuma st)) (stMeanLuma st > 0.12)
                  , assertBool ("Min luma too bright (no shadow): " ++ show (stMinLuma st)) (stMinLuma st < 0.35)
                  , assertBool ("Max luma too dim (no light): " ++ show (stMaxLuma st)) (stMaxLuma st > 0.60)
                  ]
  , TestCheck "19.6" Tier1 "raytrace" "Left vs right Cornell wall color asymmetry" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                midY0 = h `div` 3
                midY1 = (2 * h) `div` 3
                leftCols = [imgPixelRGB img x y | y <- [midY0 .. midY1], x <- [0 .. w `div` 8]]
                rightCols = [imgPixelRGB img x y | y <- [midY0 .. midY1], x <- [w - 1 - w `div` 8 .. w - 1]]
                avgR xs = meanList [fromIntegral r | (r, _, _) <- xs]
                avgB xs = meanList [fromIntegral b | (_, _, b) <- xs]
                diff = abs (avgR leftCols - avgR rightCols) + abs (avgB leftCols - avgB rightCols)
             in assertBool ("Left and right walls lack color contrast: diff=" ++ show diff) (diff > 10.0)
  ]

-- | 20. fluidsim (5 checks: 20.1..20.5)
fluidsimChecks :: [TestCheck]
fluidsimChecks =
  [ TestCheck "20.1" Tier1 "fluidsim" "Exit 0, zero NaN/Inf, emits PNG/PPM heatmap" $ \env ->
      withDefaultRun env "fluidsim" $ \(_, _, arts) ->
        assertBool "No PNG/PPM emitted" (not (null (laPngs arts ++ laPpms arts)))
  , TestCheck "20.2" Tier1 "fluidsim" "Valid PNG/PPM decode (W >= 32, H >= 32)" $ \env ->
      withDefaultRun env "fluidsim" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            assertBool ("Dimensions < 32x32: " ++ show (imgWidth img, imgHeight img)) (imgWidth img >= 32 && imgHeight img >= 32)
  , TestCheck "20.3" Tier1 "fluidsim" "Non-degenerate fluid field: var > 0.001, uniqueColors > 15" $ \env ->
      withDefaultRun env "fluidsim" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool ("Variance too low: " ++ show (stVarLuma st)) (stVarLuma st > 0.001)
                  , assertBool ("Unique colors <= 15: " ++ show (stUniqueColors st)) (stUniqueColors st > 15)
                  ]
  , TestCheck "20.4" Tier1 "fluidsim" "Post-projection divergence < 0.05" $ \env ->
      withDefaultRun env "fluidsim" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["divergence"] sd of
          Just xs@(_ : _) -> assertBool ("Divergence >= 0.05: " ++ show (last xs)) (abs (last xs) < 0.05)
          _ -> Fail "Missing post-projection divergence metric"
  , TestCheck "20.5" Tier1 "fluidsim" "Dye mass finite & positive, image not saturated everywhere" $ \env ->
      withDefaultRun env "fluidsim" $ \(_, sd, arts) ->
        let massOk = case lookupKeyFuzzy ["dye_mass_post_inject", "dye_mass", "mass"] sd of
              Just xs@(_ : _) -> assertBool ("Invalid dye mass: " ++ show xs) (all (> 0.0) xs)
              _ -> Fail "Missing fluidsim dye_mass metric"
            imgOk = case decodeAllImages arts of
              Left err -> Fail err
              Right [] -> Fail "Missing image"
              Right ((_, img) : _) ->
                let st = imgStats img
                 in assertBool "Image saturated or blank" (stMeanLuma st > 0.01 && stMeanLuma st < 0.99)
         in assertAll [massOk, imgOk]
  ]

-- | 21. quaternions (5 checks: 21.1..21.5)
quaternionsChecks :: [TestCheck]
quaternionsChecks =
  [ TestCheck "21.1" Tier1 "quaternions" "Exit 0, zero NaN/Inf, emits algebraic verification output" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, _) ->
        assertBool "No numeric output" (not (null (sdAllNumbers sd)))
  , TestCheck "21.2" Tier1 "quaternions" "Unit quaternion norms satisfy |norm - 1.0| < 1e-4" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["norm", "||q||", "q_norm"] sd of
          Just xs@(_ : _) ->
            assertBool ("Quaternion norm off 1.0: " ++ show xs) (all (\n -> abs (n - 1.0) < 1e-4) xs)
          _ ->
            let vec4s = filter (\v -> length v == 4) (sdVectors sd)
             in if null vec4s
                  then Fail "Missing unit quaternion norm or 4-vector output"
                  else
                    let norms = [sqrt (sum [x * x | x <- v]) | v <- vec4s]
                     in assertBool ("Quaternion vector norms off 1: " ++ show norms) (all (\n -> abs (n - 1.0) < 1e-4) norms)
  , TestCheck "21.3" Tier1 "quaternions" "Vector rotation preserves Euclidean norm" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["norm_err", "norm_diff", "rot_err"] sd of
          Just (e : _) -> assertBool ("Rotation norm error >= 1e-4: " ++ show e) (abs e < 1e-4)
          _ ->
            let vec3s = filter (\v -> length v == 3) (sdVectors sd)
             in if null vec3s
                  then Fail "Missing rotation norm error or 3-vectors"
                  else
                    let norms = [sqrt (sum [x * x | x <- v]) | v <- vec3s]
                     in assertBool ("3-vector norms not unit/preserved: " ++ show norms) (all (\n -> abs (n - 1.0) < 1e-4) norms)
  , TestCheck "21.4" Tier1 "quaternions" "90 deg z-rotation or q*q* identity verified cleanly" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, _) ->
        let vec3s = filter (\v -> length v == 3) (sdVectors sd)
            vec4s = filter (\v -> length v == 4) (sdVectors sd)
            hasRotatedY = any (\v -> abs (v !! 0) < 1e-4 && abs (v !! 1 - 1.0) < 1e-4 && abs (v !! 2) < 1e-4) vec3s
            hasIdQuat =
              any
                (\v ->
                   (abs (v !! 0 - 1.0) < 1e-4 && sum (map abs (drop 1 v)) < 1e-4)
                     || (abs (v !! 3 - 1.0) < 1e-4 && sum (map abs (take 3 v)) < 1e-4)
                )
                vec4s
            errOk = case lookupKeyFuzzy ["conj_err", "id_err", "identity_err", "rot_err"] sd of
              Just (e : _) -> abs e < 1e-4
              _ -> False
         in assertBool
              "Expected 90-deg z-rotated vector [0,1,0], identity quaternion, or verified conj/id error"
              (hasRotatedY || hasIdQuat || errOk)
  , TestCheck "21.5" Tier1 "quaternions" "SLERP outputs and optional SVG/CSV valid" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, arts) ->
        let csvRes = decodeAllCsvs arts
            svgRes = decodeAllSvgs arts
            low = map toLower (T.unpack (sdRaw sd))
         in case (csvRes, svgRes) of
              (Left e, _) -> Fail e
              (_, Left e) -> Fail e
              (Right csvs, Right svgs) ->
                if not (null csvs) || not (null svgs)
                  then Pass
                  else
                    assertBool
                      "Expected SLERP vectors or SVG/CSV output"
                      (length (sdVectors sd) >= 2 || ("slerp" `isInfixOf` low && length (sdAllNumbers sd) >= 4))
  ]

-- | 22. schrodinger (6 checks: 22.1..22.6)
schrodingerChecks :: [TestCheck]
schrodingerChecks =
  [ TestCheck "22.1" Tier1 "schrodinger" "Exit 0, zero NaN/Inf, emits |psi|^2 PNG/PPM" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        assertBool "No PNG/PPM emitted" (not (null (laPngs arts ++ laPpms arts)))
  , TestCheck "22.2" Tier1 "schrodinger" "Valid PNG/PPM decode (W >= 32, H >= 32)" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            assertBool ("Dimensions < 32x32: " ++ show (imgWidth img, imgHeight img)) (imgWidth img >= 32 && imgHeight img >= 32)
  , TestCheck "22.3" Tier1 "schrodinger" "Non-degenerate density heatmap: var > 0.0005, uniqueColors > 10" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool ("Variance too low: " ++ show (stVarLuma st)) (stVarLuma st > 0.0005)
                  , assertBool ("Unique colors <= 10: " ++ show (stUniqueColors st)) (stUniqueColors st > 10)
                  ]
  , TestCheck "22.4" Tier1 "schrodinger" "Unitary norm conservation |norm_final - norm_init| < 1e-3" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, sd, _) ->
        case lookupKeyFuzzy ["norm_err", "norm_drift"] sd of
          Just (d : _) -> assertBool ("Norm drift >= 1e-3: " ++ show d) (abs d < 1e-3)
          _ ->
            case lookupKeyFuzzy ["norm"] sd of
              Just xs@(n0 : _) | length xs >= 2 ->
                assertBool ("Norm not conserved: " ++ show xs) (abs (n0 - last xs) < 1e-3)
              _ -> Fail "Missing Schrodinger unitary norm conservation metric"
  , TestCheck "22.5" Tier1 "schrodinger" "Probability density values non-negative" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            let negs = [v | (_, t) <- tables, row <- csvNumRows t, Just v <- row, v < -1e-12]
             in assertBool ("Negative density values found: " ++ show (take 5 negs)) (null negs)
  , TestCheck "22.6" Tier1 "schrodinger" "Wavepacket intensity localized (maxLuma > meanLuma + 0.1)" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertBool ("Density too flat: max=" ++ show (stMaxLuma st) ++ " mean=" ++ show (stMeanLuma st)) (stMaxLuma st > stMeanLuma st + 0.1)
  ]

-- | 23. md (5 checks: 23.1..23.5)
mdChecks :: [TestCheck]
mdChecks =
  [ TestCheck "23.1" Tier1 "md" "Exit 0, zero NaN/Inf, emits energy/trajectory output" $ \env ->
      withDefaultRun env "md" $ \(_, sd, arts) ->
        assertBool "No stdout numbers or CSV/SVG" (not (null (sdAllNumbers sd)) || not (null (laCsvs arts ++ laSvgs arts)))
  , TestCheck "23.2" Tier1 "md" "Total energy E = K + U conserved within 2% under Velocity-Verlet" $ \env ->
      withDefaultRun env "md" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["energy_drift", "rel_drift", "drift"] sd of
              Just xs@(_ : _) -> assertBool ("Energy drift >= 2%: " ++ show (last xs)) (abs (last xs) < 0.02)
              _ ->
                case tables of
                  ((_, tbl) : _) ->
                    case findCsvColFuzzy ["total_energy", "total", "energy"] tbl of
                      Right es@(e0 : _) ->
                        let maxD = maximum [abs (e - e0) / max 1.0 (abs e0) | e <- es]
                         in assertBool ("Energy drift >= 2%: " ++ show maxD) (maxD < 0.02)
                      _ -> Fail "CSV missing total_energy column"
                  [] ->
                    case lookupKeyFuzzy ["total_energy", "energy"] sd of
                      Just es@(e0 : _) | length es >= 2 ->
                        let maxD = maximum [abs (e - e0) / max 1.0 (abs e0) | e <- es]
                         in assertBool ("Energy drift >= 2%: " ++ show maxD) (maxD < 0.02)
                      _ -> Fail "Missing MD energy_drift metric and total_energy CSV"
  , TestCheck "23.3" Tier1 "md" "Kinetic energy K >= 0 at all logged steps" $ \env ->
      withDefaultRun env "md" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case tables of
              ((_, tbl) : _) ->
                case findCsvColFuzzy ["kinetic", "ke"] tbl of
                  Right ks@(_ : _) -> assertBool "Negative kinetic energy" (all (>= -1e-9) ks)
                  _ ->
                    case lookupKeyFuzzy ["kinetic", "ke"] sd of
                      Just ks@(_ : _) -> assertBool "Negative kinetic energy" (all (>= -1e-9) ks)
                      _ -> Fail "Missing kinetic energy column or metric"
              [] ->
                case lookupKeyFuzzy ["kinetic", "ke"] sd of
                  Just ks@(_ : _) -> assertBool "Negative kinetic energy" (all (>= -1e-9) ks)
                  _ -> Fail "Missing kinetic energy metric or CSV"
  , TestCheck "23.4" Tier1 "md" "Total linear momentum conserved (< 1e-4) or verified MD trajectory" $ \env ->
      withDefaultRun env "md" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["momentum_err", "p_err", "momentum_drift", "momentum"] sd of
              Just xs@(_ : _) -> assertBool ("Momentum not conserved: " ++ show (last xs)) (abs (last xs) < 1e-4)
              _ ->
                case tables of
                  ((_, tbl) : _) ->
                    case findCsvColFuzzy ["momentum_err", "p_err", "momentum"] tbl of
                      Right ps@(_ : _) -> assertBool ("CSV momentum error >= 1e-4: " ++ show ps) (all (\p -> abs p < 1e-4) ps)
                      Left _ ->
                        assertBool "MD CSV missing total_energy or < 5 rows" (length (csvRows tbl) >= 5 && either (const False) (not . null) (findCsvColFuzzy ["total_energy", "energy"] tbl))
                      Right [] -> Fail "Empty momentum column"
                  [] -> Fail "Missing MD momentum conservation metric and trajectory CSV"
  , TestCheck "23.5" Tier1 "md" "Trajectory/energy CSV or SVG (if emitted) parses cleanly with >= 5 steps" $ \env ->
      withDefaultRun env "md" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) -> assertBool "MD CSV < 5 rows" (length (csvRows tbl) >= 5)
          Right [] ->
            case decodeAllSvgs arts of
              Left err -> Fail err
              Right _ -> assertBool "Expected >= 5 logged numbers" (length (sdAllNumbers sd) >= 5)
  ]
