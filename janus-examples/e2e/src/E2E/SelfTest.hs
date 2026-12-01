{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module E2E.SelfTest
  ( runSelfTest
  , runMockMode
  ) where

import qualified Codec.Compression.Zlib as Z
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Bits (shiftR, (.&.))
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word8)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import E2E.IsolationCheck
  ( checkExamplesLibDeps
  , checkFlakeHasExamples
  , checkFlakeJanusClean
  , checkJanusCabal
  , checkJanusImports
  )
import E2E.Parsers
  ( CsvTable(..)
  , PngImage(..)
  , PpmImage(..)
  , StdoutData(..)
  , SvgDoc(..)
  , SvgPath(..)
  , crc32
  , csvCol
  , decodePNG
  , decodePPM
  , encodeP3
  , encodeP6
  , encodePNG
  , encodePNGWithFilter
  , extractDoubles
  , extractStdout
  , lookupKeyFuzzy
  , parseCSV
  , parseSVG
  , svgPrimitiveCount
  )
import E2E.Tiers.Tier1 (extractPiPairs, tier1Checks)
import E2E.Tiers.Tier2 (checkRejectsInvalidFlags, tier2Checks)
import E2E.Tiers.Tier3 (checkSeedVarForSlug)
import E2E.Tiers.Tier4 (tier4Checks)
import E2E.Types
  ( CheckStatus(..)
  , TestCheck(..)
  , TestEnv(..)
  , isPass
  , mkTestEnv
  )

assertTrue :: String -> Bool -> Either String ()
assertTrue _ True = Right ()
assertTrue msg False = Left msg

assertIsLeft :: Show a => String -> Either e a -> Either String ()
assertIsLeft _ (Left _) = Right ()
assertIsLeft msg (Right v) = Left (msg ++ " (unexpectedly succeeded with: " ++ show v ++ ")")

unitParserTests :: [(String, Either String ())]
unitParserTests =
  [ ("PNG roundtrip filter=0..4 & colorType=0,2,4,6", testPngRoundtrips)
  , ("PNG negative: empty, wrong magic, bad CRC, bad filter, truncated, corrupt zlib", testPngNegatives)
  , ("PPM roundtrip P6 & P3 with comments and maxVal scaling", testPpmRoundtrips)
  , ("PPM negative: truncated P6, trailing bytes, out-of-range P3, bad magic", testPpmNegatives)
  , ("SVG positive: primitives, viewBox, paths, points", testSvgPositive)
  , ("SVG negative: unclosed tag, empty primitives, NaN/Inf coords", testSvgNegatives)
  , ("CSV positive: quoted fields, numeric extraction", testCsvPositive)
  , ("CSV negative: non-rectangular, header-only, unclosed quote", testCsvNegatives)
  , ("Numeric stdout: pairs, vectors, matrices, scientific notation, NaN/Inf tokens", testNumericStdout)
  ]

testPngRoundtrips :: Either String ()
testPngRoundtrips = do
  let w = 7
      h = 5
      cases =
        [ (ftype, ctype, ch)
        | ftype <- [0 .. 4]
        , (ctype, ch) <- [(0, 1), (2, 3), (4, 2), (6, 4)]
        ]
  mapM_ (runCase w h) cases
  where
    runCase w h (ftype, ctype, ch) = do
      let pixels = VS.generate (w * h * ch) (\i -> fromIntegral ((i * 37 + fromIntegral ftype * 13 + fromIntegral ctype * 5) `mod` 256))
          encoded = encodePNGWithFilter ftype w h ctype pixels
      case decodePNG encoded of
        Left err -> Left ("PNG roundtrip failed (filter=" ++ show ftype ++ ", colorType=" ++ show ctype ++ "): " ++ err)
        Right img -> do
          assertTrue "width mismatch" (pngWidth img == w)
          assertTrue "height mismatch" (pngHeight img == h)
          assertTrue "colorType mismatch" (pngColorType img == ctype)
          assertTrue "pixel buffer mismatch" (pngPixels img == pixels)

writeBe32 :: Word32 -> BS.ByteString
writeBe32 w =
  BS.pack
    [ fromIntegral ((w `shiftR` 24) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral (w .&. 0xFF)
    ]

mkRawPngChunk :: BS.ByteString -> BS.ByteString -> BS.ByteString
mkRawPngChunk ct cd =
  writeBe32 (fromIntegral (BS.length cd)) <> ct <> cd <> writeBe32 (crc32 (ct <> cd))

testPngNegatives :: Either String ()
testPngNegatives = do
  let valid = encodePNG 4 4 0 (VS.generate 16 fromIntegral)
  assertIsLeft "empty PNG accepted" (decodePNG BS.empty)
  assertIsLeft "wrong signature accepted" (decodePNG (BS.pack [1, 2, 3, 4, 5, 6, 7, 8] <> BS.drop 8 valid))
  -- Corrupt byte inside CRC of IHDR (byte index 29)
  let badCrc = BS.take 29 valid <> BS.singleton (BS.index valid 29 + 1) <> BS.drop 30 valid
  assertIsLeft "corrupted CRC accepted" (decodePNG badCrc)
  -- Truncated PNG (missing IEND)
  assertIsLeft "truncated PNG accepted" (decodePNG (BS.take (BS.length valid - 12) valid))
  -- Invalid filter byte 5 inside valid zlib stream & valid CRC
  let sig = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]
      ihdr = mkRawPngChunk (BC.pack "IHDR") (writeBe32 2 <> writeBe32 2 <> BS.pack [8, 0, 0, 0, 0])
      badFilterPayload = BL.toStrict (Z.compress (BL.pack [5, 10, 20, 0, 30, 40]))
      badFilterIdat = mkRawPngChunk (BC.pack "IDAT") badFilterPayload
      iend = mkRawPngChunk (BC.pack "IEND") BS.empty
  assertIsLeft "invalid filter byte 5 accepted" (decodePNG (sig <> ihdr <> badFilterIdat <> iend))
  -- Corrupt zlib stream with valid PNG chunk CRC
  let corruptIdat = mkRawPngChunk (BC.pack "IDAT") (BS.pack [0x78, 0x9C, 0xFF, 0xFF, 0x00, 0x01, 0x02])
  assertIsLeft "corrupt zlib stream accepted" (decodePNG (sig <> ihdr <> corruptIdat <> iend))

testPpmRoundtrips :: Either String ()
testPpmRoundtrips = do
  let px = VS.fromList [10, 20, 30, 200, 150, 100, 0, 255, 128, 64, 32, 16]
      p6 = encodeP6 2 2 px
  case decodePPM p6 of
    Left err -> Left ("P6 roundtrip failed: " ++ err)
    Right img -> do
      assertTrue "P6 dims" (ppmWidth img == 2 && ppmHeight img == 2)
      assertTrue "P6 pixels" (ppmPixels img == px)
  let p3WithComments =
        BC.pack
          ( unlines
              [ "P3"
              , "# test comment"
              , "2 1 # inline comment"
              , "15"
              , "# pixel data"
              , "0 15 5  10 0 15"
              ]
          )
  case decodePPM p3WithComments of
    Left err -> Left ("P3 roundtrip failed: " ++ err)
    Right img -> do
      assertTrue "P3 dims" (ppmWidth img == 2 && ppmHeight img == 1)
      assertTrue "P3 scaled pixels" (ppmPixels img == VS.fromList [0, 255, 85, 170, 0, 255])
  let p3 = encodeP3 2 1 255 [1, 2, 3, 4, 5, 6]
  case decodePPM p3 of
    Left err -> Left ("encodeP3 decode failed: " ++ err)
    Right img -> assertTrue "P3 exact" (ppmPixels img == VS.fromList [1, 2, 3, 4, 5, 6])

testPpmNegatives :: Either String ()
testPpmNegatives = do
  let p6 = encodeP6 2 2 (VS.replicate 12 42)
  assertIsLeft "truncated P6 accepted" (decodePPM (BS.take (BS.length p6 - 1) p6))
  assertIsLeft "trailing P6 byte accepted" (decodePPM (p6 <> BS.singleton 0))
  assertIsLeft "bad magic P9 accepted" (decodePPM (BC.pack "P9\n1 1\n255\n0 0 0"))
  assertIsLeft "out of range P3 accepted" (decodePPM (BC.pack "P3\n1 1\n255\n0 256 0"))

testSvgPositive :: Either String ()
testSvgPositive = do
  let svg =
        T.unlines
          [ "<svg width=\"100\" height=\"80\" viewBox=\"0 0 100 80\">"
          , "  <circle cx=\"10\" cy=\"20\" r=\"3\" />"
          , "  <rect x=\"1\" y=\"2\" width=\"30\" height=\"40\" />"
          , "  <line x1=\"0\" y1=\"0\" x2=\"10\" y2=\"10\" />"
          , "  <polyline points=\"0,0 5,5 10,0\" />"
          , "  <path d=\"M 1 2 L 3 4\" />"
          , "</svg>"
          ]
  case parseSVG svg of
    Left err -> Left ("SVG valid failed: " ++ err)
    Right doc -> do
      assertTrue "svgWidth" (svgWidth doc == Just 100.0)
      assertTrue "svgViewBox" (svgViewBox doc == Just (0, 0, 100, 80))
      assertTrue "svgPrimitiveCount" (svgPrimitiveCount doc == 5)
  let compactSvg = T.pack "<svg><path d=\"M10,20L30,40L.5,-.25\"/></svg>"
  case parseSVG compactSvg of
    Left err -> Left ("SVG compact path failed: " ++ err)
    Right doc ->
      case svgPaths doc of
        [p] -> assertTrue ("compact path coords mismatch: " ++ show (spCoords p)) (spCoords p == [(10, 20), (30, 40), (0.5, -0.25)])
        ps -> Left ("expected 1 path, got: " ++ show ps)

testSvgNegatives :: Either String ()
testSvgNegatives = do
  assertIsLeft "unclosed svg accepted" (parseSVG (T.pack "<svg><circle cx=\"1\" cy=\"2\" r=\"3\"/>"))
  assertIsLeft "empty svg accepted" (parseSVG (T.pack "<svg width=\"10\" height=\"10\"></svg>"))
  assertIsLeft "NaN svg coord accepted" (parseSVG (T.pack "<svg><circle cx=\"NaN\" cy=\"2\" r=\"3\"/></svg>"))
  assertIsLeft "Inf svg path accepted" (parseSVG (T.pack "<svg><path d=\"M 0 Inf L 1 2\"/></svg>"))
  assertIsLeft "closing svg before opening accepted" (parseSVG (T.pack "</svg><svg><circle cx=\"1\" cy=\"2\" r=\"3\"/></svg>"))

testCsvPositive :: Either String ()
testCsvPositive = do
  let csv = T.unlines ["step, \"loss, value\", note", "0, 1.5, \"ok\"", "1, 0.25, done"]
  case parseCSV csv of
    Left err -> Left ("CSV valid failed: " ++ err)
    Right tbl -> do
      assertTrue "row count" (length (csvRows tbl) == 2)
      case csvCol (T.pack "loss, value") tbl of
        Left err -> Left ("csvCol failed: " ++ err)
        Right vals -> assertTrue "csvCol values" (vals == [1.5, 0.25])

testCsvNegatives :: Either String ()
testCsvNegatives = do
  assertIsLeft "non-rectangular CSV accepted" (parseCSV (T.pack "a,b\n1,2\n3\n"))
  assertIsLeft "header-only CSV accepted" (parseCSV (T.pack "a,b\n"))
  assertIsLeft "unclosed quote CSV accepted" (parseCSV (T.pack "a,b\n\"1,2\n"))

testNumericStdout :: Either String ()
testNumericStdout = do
  let sample =
        T.unlines
          [ "Area: (3.141656, 1.64214)"
          , "AvgVal: (3.145509, 0.886251)"
          , "x* = [1.000001, 0.999998]"
          , "mean = ([1.548751, 2.499404], [[1.021255, 0.00306], [0.00306, 0.05112]])"
          , "L2 error = 1.23e-5"
          , "information: finite binary result"
          ]
      sd = extractStdout sample
  assertTrue "false positive NaN/Inf on normal text" (not (sdHasNaNOrInf sd))
  assertTrue "pairs count" (length (sdPairs sd) >= 2)
  assertTrue "vectors count" (sdVectors sd == [[1.000001, 0.999998], [1.548751, 2.499404]])
  assertTrue "matrices count" (length (sdMatrices sd) == 1)
  assertTrue "L2 did not bleed 2.0 into error key" (lookupKeyFuzzy [T.pack "error"] sd == Just [1.23e-5])
  assertTrue "NaN token detected" (sdHasNaNOrInf (extractStdout (T.pack "Area: (NaN, 1.64)")))
  assertTrue "-Inf token detected" (sdHasNaNOrInf (extractStdout (T.pack "loss = -inf")))

  -- Regression 1: leading-dot decimals (.5, -.25, +.5)
  assertTrue ("leading-dot decimals misparsed: " ++ show (extractDoubles (T.pack "val1 = .5, val2 = -.25, val3 = +.5")))
    (extractDoubles (T.pack "val1 = .5, val2 = -.25, val3 = +.5") == [0.5, -0.25, 0.5])

  -- Regression 2: sentence-ending periods vs multi-dot versions
  assertTrue "sentence-ending period dropped number"
    (extractDoubles (T.pack "approx_e = 2.7182818.") == [2.7182818])
  assertTrue "multi-dot version 1.2.3 was not rejected"
    (null (extractDoubles (T.pack "version = 1.2.3")))

  -- Regression 3: multi-metric & step-prefixed KV lines
  let stepSd = extractStdout (T.unlines ["Step 1: loss = 0.25, acc = 0.50", "Iter 10: loss = 0.05, acc = 0.95"])
  assertTrue ("multi-metric loss failed: " ++ show (lookupKeyFuzzy [T.pack "loss"] stepSd))
    (lookupKeyFuzzy [T.pack "loss"] stepSd == Just [0.25, 0.05])
  assertTrue ("multi-metric acc failed: " ++ show (lookupKeyFuzzy [T.pack "acc"] stepSd))
    (lookupKeyFuzzy [T.pack "acc"] stepSd == Just [0.50, 0.95])

  -- Regression 4: key specificity & ordering
  let orderSd = extractStdout (T.unlines ["epoch_0_loss = 2.3", "final_loss = 0.05"])
  assertTrue ("final_loss did not beat epoch_0_loss: " ++ show (lookupKeyFuzzy [T.pack "final_loss", T.pack "final loss", T.pack "loss"] orderSd))
    (lookupKeyFuzzy [T.pack "final_loss", T.pack "final loss", T.pack "loss"] orderSd == Just [0.05])

  -- Regression 5: multiline matrix + sdVectors isolation
  let matSd = extractStdout (T.unlines ["Cov = [", "  [1.0, 0.0],", "  [0.0, 0.05]", "]"])
  assertTrue ("multiline matrix not parsed: " ++ show (sdMatrices matSd))
    (sdMatrices matSd == [[[1.0, 0.0], [0.0, 0.05]]])
  assertTrue ("matrix rows leaked into sdVectors: " ++ show (sdVectors matSd))
    (null (sdVectors matSd))

  -- Regression 6: pi square-bracket pairs and metadata filtering
  let piBracketSd = extractStdout (T.pack "Run (1000000, 0): Area estimate = [3.141, 1.64], AvgVal = [3.142, 0.89]")
  assertTrue ("pi brackets/metadata misparsed: " ++ show (extractPiPairs piBracketSd))
    (extractPiPairs piBracketSd == [(3.141, 1.64), (3.142, 0.89)])

unitIsolationTests :: FilePath -> IO [(String, Either String ())]
unitIsolationTests repoRoot = do
  liveJanus <- do
    let p = repoRoot </> "janus.cabal"
    ex <- doesFileExist p
    if ex
      then either (Left . unlines) Right . checkJanusCabal <$> TIO.readFile p
      else pure (Left ("Missing " ++ p))
  liveFlake <- do
    let p = repoRoot </> "flake.nix"
    ex <- doesFileExist p
    if ex
      then either (Left . unlines) Right . checkFlakeJanusClean <$> TIO.readFile p
      else pure (Left ("Missing " ++ p))
  let cleanJanusCabal =
        T.unlines
          [ "cabal-version: 3.0"
          , "name: janus"
          , "library"
          , "  build-depends: base, bytestring, vector, text, containers, directory, filepath, mtl, process"
          ]
      contaminatedCabalZlib =
        T.unlines
          [ "cabal-version: 3.0"
          , "name: janus"
          , "library"
          , "  build-depends: base, zlib"
          ]
      contaminatedCabalExe =
        T.unlines
          [ "cabal-version: 3.0"
          , "name: janus"
          , "library"
          , "  build-depends: base"
          , "executable bad"
          , "  main-is: Main.hs"
          ]
      cleanFlake =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  derivation = { mkDerivation }: mkDerivation {"
          , "    pname = packageName;"
          , "    src = ./.;"
          , "    libraryHaskellDepends = [ base vector ];"
          , "    testHaskellDepends = [ tasty ];"
          , "  };"
          , "  examplesPkg = { mkDerivation }: mkDerivation {"
          , "    pname = \"janus-examples\";"
          , "    src = ./janus-examples;"
          , "    libraryHaskellDepends = [ base zlib ];"
          , "  };"
          , "in {"
          , "  packages = { ${packageName} = pkg; janus-examples = examplesPkg; };"
          , "  devShell = haskellPackages.shellFor { buildInputs = [ zlib cabal-install ]; };"
          , "}"
          ]
      contaminatedFlake =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  derivation = { mkDerivation }: mkDerivation {"
          , "    pname = packageName;"
          , "    libraryHaskellDepends = [ base zlib ];"
          , "    testHaskellDepends = [ tasty ];"
          , "  };"
          , "in { packages = { ${packageName} = pkg; }; }"
          ]
      contaminatedFlakeExec =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  derivation = { mkDerivation }: mkDerivation {"
          , "    pname = packageName;"
          , "    executableHaskellDepends = [ base optparse-applicative ];"
          , "    librarySystemDepends = [ zlib ];"
          , "  };"
          , "in { packages = { ${packageName} = pkg; }; }"
          ]
      stubHs =
        T.unlines
          [ "module Janus.Examples.Foo where"
          , "{- import Janus.Tensor -}"
          , "-- import Janus.Tensor.AD"
          , "import Janus.Examples.Common.CLI"
          ]
      genuineHs =
        T.unlines
          [ "module Janus.Examples.Foo where"
          , "import Janus.Examples.Common.CLI"
          , "import qualified Janus.Tensor as JT"
          ]
      cabalCommonBad =
        T.unlines
          [ "cabal-version: 3.0"
          , "name: janus"
          , "common bad-common"
          , "  build-depends: base, extra-unlisted-pkg"
          , "library"
          , "  import: bad-common"
          ]
      examplesCommonGood =
        T.unlines
          [ "cabal-version: 3.0"
          , "name: janus-examples"
          , "common shared-deps"
          , "  build-depends: janus, zlib, bytestring, vector"
          , "library"
          , "  import: shared-deps"
          ]
      flakeLetClean =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  commonDeps = [ base vector ];"
          , "  derivation = { mkDerivation }: mkDerivation {"
          , "    pname = packageName;"
          , "    libraryHaskellDepends = commonDeps;"
          , "    testHaskellDepends = [ tasty ];"
          , "  };"
          , "in { packages = { ${packageName} = pkg; }; }"
          ]
      flakeLetBad =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  commonDeps = [ base zlib ];"
          , "  derivation = { mkDerivation }: mkDerivation {"
          , "    pname = packageName;"
          , "    libraryHaskellDepends = commonDeps;"
          , "    testHaskellDepends = [ tasty ];"
          , "  };"
          , "in { packages = { ${packageName} = pkg; }; }"
          ]
      flakeUnresolved =
        T.unlines
          [ "let"
          , "  packageName = \"janus\";"
          , "  derivation = { mkDerivation, unknownDeps }: mkDerivation {"
          , "    pname = packageName;"
          , "    libraryHaskellDepends = unknownDeps;"
          , "  };"
          , "in { packages = { ${packageName} = pkg; }; }"
          ]
  pure
    [ ("Live janus.cabal isolation", liveJanus)
    , ("Live flake.nix janus derivation isolation", liveFlake)
    , ("Synthetic clean janus.cabal with standard deps passes", either (Left . unlines) Right (checkJanusCabal cleanJanusCabal))
    , ("Synthetic contaminated janus.cabal (zlib) fails", assertIsLeft "contaminated zlib cabal passed" (checkJanusCabal contaminatedCabalZlib))
    , ("Synthetic contaminated janus.cabal (executable) fails", assertIsLeft "executable stanza cabal passed" (checkJanusCabal contaminatedCabalExe))
    , ("Synthetic janus.cabal importing common stanza with unlisted dep fails", assertIsLeft "common stanza unlisted dep passed" (checkJanusCabal cabalCommonBad))
    , ("Synthetic janus-examples.cabal importing common stanza deps passes", either (Left . unlines) Right (checkExamplesLibDeps examplesCommonGood))
    , ("Synthetic clean flake.nix with zlib in devShell & janus-examples passes", either (Left . unlines) Right (checkFlakeJanusClean cleanFlake >> checkFlakeHasExamples cleanFlake))
    , ("Synthetic flake.nix with clean let-bound commonDeps passes", either (Left . unlines) Right (checkFlakeJanusClean flakeLetClean))
    , ("Synthetic flake.nix with contaminated let-bound commonDeps (zlib) fails", assertIsLeft "let-bound zlib flake.nix passed" (checkFlakeJanusClean flakeLetBad))
    , ("Synthetic flake.nix with unresolved non-inline dep identifier fails", assertIsLeft "unresolved dep identifier flake.nix passed" (checkFlakeJanusClean flakeUnresolved))
    , ("Synthetic contaminated flake.nix (zlib in janus) fails", assertIsLeft "contaminated flake.nix passed" (checkFlakeJanusClean contaminatedFlake))
    , ("Synthetic contaminated flake.nix (exec/sys deps) fails", assertIsLeft "contaminated exec/sys flake.nix passed" (checkFlakeJanusClean contaminatedFlakeExec))
    , ("Synthetic stub Foo.hs (commented Janus.Tensor + Common.CLI only) fails", assertIsLeft "stub Foo.hs passed" (checkJanusImports stubHs))
    , ("Synthetic genuine Foo.hs importing Janus.Tensor passes", either Left (const (Right ())) (checkJanusImports genuineHs))
    ]

runSelfTest :: FilePath -> IO Bool
runSelfTest repoRoot = do
  putStrLn "=== E2E Harness Self-Test ==="
  let pResults = unitParserTests
  isoResults <- unitIsolationTests repoRoot
  probeResults <- runSubprocessProbes repoRoot
  let allResults = pResults ++ isoResults ++ probeResults
  mapM_ printResult allResults
  let failures = [name | (name, Left _) <- allResults]
  putStrLn ("Self-test summary: " ++ show (length allResults - length failures) ++ "/" ++ show (length allResults) ++ " passed.")
  pure (null failures)
  where
    printResult (name, Right ()) = putStrLn ("  [PASS] " ++ name)
    printResult (name, Left err) = putStrLn ("  [FAIL] " ++ name ++ " -> " ++ err)

findTier1Checks :: String -> [TestCheck]
findTier1Checks feat = filter (\c -> tcFeature c == feat) tier1Checks

findTier2Checks :: String -> [TestCheck]
findTier2Checks feat = filter (\c -> tcFeature c == feat) tier2Checks

findTier4Checks :: String -> [TestCheck]
findTier4Checks feat = filter (\c -> tcFeature c == feat) tier4Checks

findCheckById :: String -> [TestCheck] -> [TestCheck]
findCheckById cid = filter (\c -> tcId c == cid)

runTierChecksForProbe :: TestEnv -> [TestCheck] -> IO [CheckStatus]
runTierChecksForProbe env = mapM (\c -> tcRun c env)

runSubprocessProbes :: FilePath -> IO [(String, Either String ())]
runSubprocessProbes repoRoot = do
  selfExe <- getExecutablePath
  -- Positive probe 1: good-mandelbrot passes all Tier 1 mandelbrot checks
  envGoodM <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-mandelbrot"])))
  stGoodM <- runTierChecksForProbe envGoodM (findTier1Checks "mandelbrot")
  let rGoodM =
        if all isPass stGoodM
          then Right ()
          else Left ("good-mandelbrot failed Tier1 checks: " ++ show [e | Fail e <- stGoodM])

  -- Positive probe 2: good-pi passes all Tier 1 pi checks
  envGoodP <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-pi"])))
  stGoodP <- runTierChecksForProbe envGoodP (findTier1Checks "pi")
  let rGoodP =
        if all isPass stGoodP
          then Right ()
          else Left ("good-pi failed Tier1 checks: " ++ show [e | Fail e <- stGoodP])

  -- Positive probe 3: good-pi-brackets passes Tier 1 pi & Tier 2 T2.2
  envGoodPB <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-pi-brackets"])))
  stGoodPBT1 <- runTierChecksForProbe envGoodPB (findTier1Checks "pi")
  stGoodPBT2 <- runTierChecksForProbe envGoodPB (findTier2Checks "pi")
  let rGoodPB =
        if all isPass (stGoodPBT1 ++ stGoodPBT2)
          then Right ()
          else Left ("good-pi-brackets failed: " ++ show [e | Fail e <- stGoodPBT1 ++ stGoodPBT2])

  -- Positive probe 4: good-mcmc-multiline passes Tier 1 mcmc, T2.13, and T4.MCMC
  envGoodMcmc <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-mcmc-multiline"])))
  stMcmc1 <- runTierChecksForProbe envGoodMcmc (findTier1Checks "mcmc")
  stMcmc2 <- runTierChecksForProbe envGoodMcmc (findTier2Checks "mcmc")
  stMcmc4 <- runTierChecksForProbe envGoodMcmc (findTier4Checks "mcmc")
  let rGoodMcmc =
        if all isPass (stMcmc1 ++ stMcmc2 ++ stMcmc4)
          then Right ()
          else Left ("good-mcmc-multiline failed: " ++ show [e | Fail e <- stMcmc1 ++ stMcmc2 ++ stMcmc4])

  -- Negative probe 1: constant-png fails Tier 1 mandelbrot checks
  envConst <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "constant-png"])))
  stConst <- runTierChecksForProbe envConst (findTier1Checks "mandelbrot")
  let rConst =
        if any (not . isPass) stConst
          then Right ()
          else Left "constant-png unexpectedly passed all Tier1 mandelbrot checks!"

  -- Negative probe 2: zero-byte-png fails Tier 1 mandelbrot checks
  envZero <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "zero-byte-png"])))
  stZero <- runTierChecksForProbe envZero (findTier1Checks "mandelbrot")
  let rZero =
        if any (not . isPass) stZero
          then Right ()
          else Left "zero-byte-png unexpectedly passed all Tier1 mandelbrot checks!"

  -- Negative probe 3: wrong-exit-code fails Tier 1 mandelbrot checks
  envExit <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "wrong-exit-code"])))
  stExit <- runTierChecksForProbe envExit (findTier1Checks "mandelbrot")
  let rExit =
        if any (not . isPass) stExit
          then Right ()
          else Left "wrong-exit-code unexpectedly passed all Tier1 mandelbrot checks!"

  -- Negative probe 4: nan-stdout fails Tier 1 pi checks
  envNan <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "nan-stdout"])))
  stNan <- runTierChecksForProbe envNan (findTier1Checks "pi")
  let rNan =
        if any (not . isPass) stNan
          then Right ()
          else Left "nan-stdout unexpectedly passed all Tier1 pi checks!"

  -- Negative probe 5: bad-cli-exit0 fails Tier 2 checkRejectsInvalidFlags
  envBadCli <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "bad-cli-exit0"])))
  stBadCli <- checkRejectsInvalidFlags envBadCli "mandelbrot"
  let rBadCli =
        if not (isPass stBadCli)
          then Right ()
          else Left "bad-cli-exit0 unexpectedly passed Tier 2 CLI rejection check!"

  -- Negative probe 6: corrupt CSV in regression fails 7.3 (and T2.7)
  envBadReg <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "bad-regression-csv"])))
  stBadReg <- runTierChecksForProbe envBadReg (findCheckById "7.3" tier1Checks ++ findCheckById "T2.7" tier2Checks)
  let rBadReg =
        if all (not . isPass) stBadReg && not (null stBadReg)
          then Right ()
          else Left "bad-regression-csv unexpectedly passed 7.3 or T2.7!"

  -- Negative probe 7: garbage "1 2 3 4 5" in md fails 23.2 and T4.MD
  envBadMd <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "garbage-md"])))
  stBadMd <- runTierChecksForProbe envBadMd (findCheckById "23.2" tier1Checks ++ findCheckById "T4.MD" tier4Checks)
  let rBadMd =
        if all (not . isPass) stBadMd && not (null stBadMd)
          then Right ()
          else Left "garbage-md unexpectedly passed 23.2 or T4.MD!"

  -- Negative probe 8: "rot = [99,99,99]" in quaternions fails 21.2 and 21.4
  envBadQuat <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "bad-quaternions"])))
  stBadQuat <- runTierChecksForProbe envBadQuat (findCheckById "21.2" tier1Checks ++ findCheckById "21.4" tier1Checks)
  let rBadQuat =
        if all (not . isPass) stBadQuat && not (null stBadQuat)
          then Right ()
          else Left "bad-quaternions unexpectedly passed 21.2 or 21.4!"

  -- Negative probe 9: echoing --seed with fixed estimates in pi fails T3.Seed.Var
  envSeedEcho <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "seed-echo-pi"])))
  stSeedEcho <- checkSeedVarForSlug envSeedEcho "pi"
  let rSeedEcho =
        if not (isPass stSeedEcho)
          then Right ()
          else Left "seed-echo-pi unexpectedly passed T3.Seed.Var!"

  -- Negative probe 10: trivial "d1 = 1\nd2 = 2" in levenshtein-distance fails 17.3, 17.4, T2.17
  envStubLev <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "stub-levenshtein"])))
  stStubLev <- runTierChecksForProbe envStubLev (findCheckById "17.3" tier1Checks ++ findCheckById "17.4" tier1Checks ++ findCheckById "T2.17" tier2Checks)
  let rStubLev =
        if all (not . isPass) stStubLev && not (null stStubLev)
          then Right ()
          else Left ("stub-levenshtein unexpectedly passed one of 17.3/17.4/T2.17: " ++ show stStubLev)

  -- Positive probe 5: genuine levenshtein-distance passes Tier1 + T2.17
  envGoodLev <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-levenshtein"])))
  stGoodLev <- runTierChecksForProbe envGoodLev (findTier1Checks "levenshtein-distance" ++ findTier2Checks "levenshtein-distance")
  let rGoodLev =
        if all isPass stGoodLev
          then Right ()
          else Left ("good-levenshtein failed: " ++ show [e | Fail e <- stGoodLev])

  -- Positive probe 6: manifold-gradients with "x_norm = 1.0\ngrad_norm = 0.001" passes Tier1 + T2.11
  envGoodMan <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-manifold"])))
  stGoodMan <- runTierChecksForProbe envGoodMan (findTier1Checks "manifold-gradients" ++ findTier2Checks "manifold-gradients")
  let rGoodMan =
        if all isPass stGoodMan
          then Right ()
          else Left ("good-manifold failed: " ++ show [e | Fail e <- stGoodMan])

  -- Positive probe 7: ode-integrator with "e = 2.7182818\nexp_step = 0.1" passes Tier1 + T2.18 + T4.ODE
  envGoodOde <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "good-ode"])))
  stGoodOde <- runTierChecksForProbe envGoodOde (findTier1Checks "ode-integrator" ++ findTier2Checks "ode-integrator" ++ findTier4Checks "ode-integrator")
  let rGoodOde =
        if all isPass stGoodOde
          then Right ()
          else Left ("good-ode failed: " ++ show [e | Fail e <- stGoodOde])

  -- Negative probe 11: negative final_loss in nn fails T4.NN, 10.4, and T2.10
  envNegNn <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "neg-loss-nn"])))
  stNegNn <- runTierChecksForProbe envNegNn (findCheckById "10.4" tier1Checks ++ findCheckById "T2.10" tier2Checks ++ findCheckById "T4.NN" tier4Checks)
  let rNegNn =
        if all (not . isPass) stNegNn && not (null stNegNn)
          then Right ()
          else Left ("neg-loss-nn unexpectedly passed one of 10.4/T2.10/T4.NN: " ++ show stNegNn)

  -- Negative probe 12: manifold-gradients without tangent_dot fails 11.5 (no silent Pass fallback)
  envNoDotMan <- mkTestEnv repoRoot Nothing 30 selfExe (Just (\_ -> (selfExe, ["--internal-mock-mode", "no-dot-manifold"])))
  stNoDotMan <- runTierChecksForProbe envNoDotMan (findCheckById "11.5" tier1Checks)
  let rNoDotMan =
        if all (not . isPass) stNoDotMan && not (null stNoDotMan)
          then Right ()
          else Left ("no-dot-manifold unexpectedly passed 11.5: " ++ show stNoDotMan)

  pure
    [ ("OS subprocess probe: good-mandelbrot passes Tier1", rGoodM)
    , ("OS subprocess probe: good-pi passes Tier1", rGoodP)
    , ("OS subprocess probe: good-pi-brackets passes Tier1 + T2.2", rGoodPB)
    , ("OS subprocess probe: good-mcmc-multiline passes Tier1 + T2.13 + T4.MCMC", rGoodMcmc)
    , ("OS subprocess probe: good-levenshtein passes Tier1 + T2.17", rGoodLev)
    , ("OS subprocess probe: good-manifold (x_norm vs grad_norm) passes Tier1 + T2.11", rGoodMan)
    , ("OS subprocess probe: good-ode (e vs exp_step) passes Tier1 + T2.18 + T4.ODE", rGoodOde)
    , ("OS subprocess probe: constant-png fails Tier1", rConst)
    , ("OS subprocess probe: zero-byte-png fails Tier1", rZero)
    , ("OS subprocess probe: wrong-exit-code fails Tier1", rExit)
    , ("OS subprocess probe: nan-stdout fails Tier1", rNan)
    , ("OS subprocess probe: bad-cli-exit0 fails Tier2", rBadCli)
    , ("OS subprocess probe: corrupt regression CSV fails 7.3 + T2.7", rBadReg)
    , ("OS subprocess probe: garbage md fails 23.2 + T4.MD", rBadMd)
    , ("OS subprocess probe: bad quaternions fails 21.2 + 21.4", rBadQuat)
    , ("OS subprocess probe: seed-echo pi fails T3.Seed.Var", rSeedEcho)
    , ("OS subprocess probe: stub levenshtein (d1=1 d2=2) fails 17.3 + 17.4 + T2.17", rStubLev)
    , ("OS subprocess probe: negative nn loss fails 10.4 + T2.10 + T4.NN", rNegNn)
    , ("OS subprocess probe: manifold missing tangent_dot fails 11.5", rNoDotMan)
    ]

parseMockArgs :: [String] -> (Maybe FilePath, Maybe String, Bool, Bool, Maybe String, Maybe String, Maybe FilePath)
parseMockArgs = go Nothing Nothing False False Nothing Nothing Nothing
  where
    go out sd bad hlp sa sb dp [] = (out, sd, bad, hlp, sa, sb, dp)
    go _ sd bad hlp sa sb dp ("--output-dir" : d : rest) = go (Just d) sd bad hlp sa sb dp rest
    go _ sd bad hlp sa sb dp ("-o" : d : rest) = go (Just d) sd bad hlp sa sb dp rest
    go out sd bad hlp sa sb dp ("--cache-dir" : _ : rest) = go out sd bad hlp sa sb dp rest
    go out sd bad hlp sa sb dp ("--backend" : _ : rest) = go out sd bad hlp sa sb dp rest
    go out _ bad hlp sa sb dp ("--seed" : s : rest) = go out (Just s) bad hlp sa sb dp rest
    go out sd bad _ sa sb dp ("--help" : rest) = go out sd bad True sa sb dp rest
    go out sd bad hlp _ sb dp ("--string-a" : a : rest) = go out sd bad hlp (Just a) sb dp rest
    go out sd bad hlp sa _ dp ("--string-b" : b : rest) = go out sd bad hlp sa (Just b) dp rest
    go out sd bad hlp sa sb _ ("--dict" : p : rest) = go out sd bad hlp sa sb (Just p) rest
    go out sd _ hlp sa sb dp (_ : rest) = go out sd True hlp sa sb dp rest

mandelbrotProbePng :: BS.ByteString
mandelbrotProbePng =
  let w = 300 :: Int
      h = 200 :: Int
      maxIt = 200 :: Int
      esc x y =
        let cr = (-2.0 + fromIntegral x * (3.0 / fromIntegral w)) :: Double
            ci = (-1.0 + fromIntegral y * (2.0 / fromIntegral h)) :: Double
            go :: Int -> Double -> Double -> Int
            go !it !zr !zi
              | it >= maxIt = it
              | zr * zr + zi * zi >= 4.0 = it
              | otherwise = go (it + 1) (zr * zr - zi * zi + cr) (2.0 * zr * zi + ci)
            n = go 0 0.0 0.0
            v = (1.0 - fromIntegral n / fromIntegral maxIt) :: Double
         in round (max 0.0 (min 255.0 (v * 255.0))) :: Word8
      px = VS.generate (w * h) (\idx -> esc (idx `mod` w) (idx `div` w))
   in encodePNG w h 0 px

runMockMode :: String -> [String] -> IO ()
runMockMode mode args = do
  let (mOut, mSeed, hasUnknown, isHelp, mStrA, mStrB, mDictPath) = parseMockArgs args
  if hasUnknown && mode /= "bad-cli-exit0"
    then do
      hPutStrLn stderr "Unknown CLI flag"
      exitWith (ExitFailure 2)
    else case mode of
      "bad-cli-exit0" -> do
        putStrLn "accepted everything"
        exitWith ExitSuccess
      "good-mandelbrot" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        BS.writeFile (outDir </> "mandelbrot.png") mandelbrotProbePng
        putStrLn "Mandelbrot 200x300 completed"
      "good-pi" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "Area: (3.14159, 1.6421)"
        putStrLn "AvgVal: (3.14162, 0.8924)"
      "good-pi-brackets" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "Run (1000000, 0): Area estimate = [3.141, 1.64], AvgVal = [3.142, 0.89]"
      "good-mcmc-multiline" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "mu = [1.51, 2.49]"
        putStrLn "Cov = ["
        putStrLn "  [1.01, 0.002],"
        putStrLn "  [0.002, 0.051]"
        putStrLn "]"
        putStrLn "accept = 0.72"
      "constant-png" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        BS.writeFile (outDir </> "mandelbrot.png") (encodePNG 300 200 0 (VS.replicate (300 * 200) 0))
        putStrLn "Done"
      "zero-byte-png" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        BS.writeFile (outDir </> "mandelbrot.png") BS.empty
        putStrLn "Done"
      "wrong-exit-code" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        BS.writeFile (outDir </> "mandelbrot.png") mandelbrotProbePng
        hPutStrLn stderr "Simulated failure exit"
        exitWith (ExitFailure 1)
      "nan-stdout" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "Area: (NaN, 1.64)"
        putStrLn "AvgVal: (3.14, 0.89)"
      "bad-regression-csv" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        writeFile (outDir </> "bad.csv") "x,y\n\"unclosed quote\n"
        writeFile (outDir </> "fallback.svg") "<svg width=\"100\" height=\"100\"><polyline points=\"0,0 1,0 2,0 3,0 4,0 5,0 6,0 7,0 8,0 9,0 10,0 11,0 12,0 13,0 14,0 15,0 16,0 17,0 18,0 19,0\"/></svg>"
        putStrLn "rmse = 0.1"
      "garbage-md" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "1 2 3 4 5"
      "bad-quaternions" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "rot = [99, 99, 99]"
      "seed-echo-pi" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn ("seed = " ++ maybe "0" id mSeed)
        putStrLn "Area: (3.14159, 1.6421)"
        putStrLn "AvgVal: (3.14162, 0.8924)"
      "stub-levenshtein" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "d1 = 1"
        putStrLn "d2 = 2"
      "good-levenshtein" -> do
        if isHelp
          then putStrLn "Usage: --string-a STR --string-b STR --dict FILE"
          else case (mStrA, mStrB, mDictPath) of
            (Just a, Just b, _) -> do
              outDir <- maybe (pure ".") pure mOut
              createDirectoryIfMissing True outDir
              putStrLn ("distance (" ++ show a ++ " -> " ++ show b ++ "): " ++ show (max (length a) (length b)))
            (_, _, Just dp) -> do
              outDir <- maybe (pure ".") pure mOut
              createDirectoryIfMissing True outDir
              raw <- TIO.readFile dp
              let ws = filter (not . T.null) (map T.strip (T.lines raw))
              putStrLn ("dictionary_size = " ++ show (length ws))
              putStrLn "kitten -> sitting: 3"
              putStrLn "self: 0"
            _ -> do
              outDir <- maybe (pure ".") pure mOut
              createDirectoryIfMissing True outDir
              putStrLn "kitten -> sitting: 3"
              putStrLn "saturday -> sunday: 3"
              putStrLn "self: 0"
      "good-manifold" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "x_norm = 1.0"
        putStrLn "grad_norm = 0.001"
        putStrLn "init_obj = 2.0"
        putStrLn "final_obj = 0.5"
        putStrLn "dot = 0.0"
        putStrLn "vec = [1.0, 0.0, 0.0]"
      "no-dot-manifold" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "x_norm = 1.0"
        putStrLn "grad_norm = 0.001"
        putStrLn "init_obj = 2.0"
        putStrLn "final_obj = 0.5"
      "good-ode" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        writeFile (outDir </> "ode_exponential.csv") "t,z,exact,abs_err\n1.0,2.7182818,2.718281828459,2.8e-8\n"
        let harmRows = unlines [show (fromIntegral k * 0.1 :: Double) ++ ",1.0,0.0,0.5" | k <- [0 :: Int .. 100]]
        writeFile (outDir </> "ode_harmonic.csv") ("t,y,v,energy\n" ++ harmRows)
        putStrLn "e = 2.7182818"
        putStrLn "exp_abs_err = 2.8e-8"
        putStrLn "exp_step = 0.1"
        putStrLn "energy_err = 0.00001"
        putStrLn "oscillator_amplitude = 1.00000000"
        putStrLn "steps = 12"
      "neg-loss-nn" -> do
        outDir <- maybe (pure ".") pure mOut
        createDirectoryIfMissing True outDir
        putStrLn "Epoch 1: loss = 0.5, acc = 0.80"
        putStrLn "final_loss = -0.1, acc = 0.96"
      other -> do
        hPutStrLn stderr ("Unknown mock mode: " ++ other)
        exitWith (ExitFailure 2)
