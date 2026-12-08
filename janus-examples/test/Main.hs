{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import qualified Codec.Compression.Zlib as Zlib
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word64, Word8)
import Hedgehog (forAll, property, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (CBuildConfig (..))
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ExampleBackend (..),
    ExampleOpt (..),
    commonOptsParser,
    ensureOutputDir,
    mkCBuildConfig,
    parseBackend,
    parseOpt,
    parseSeed,
    runTensorWith,
    runValueAndGradWith,
  )
import Janus.Examples.Common.Image
  ( clamp01,
    encodePNGGray8,
    encodePNGRGB8,
    toByte01,
    viridisColor,
    viridisColorRGB8,
    writePNGGray,
    writePNGGray8,
    writePNGRGB,
    writePNGRGB8,
    writePNGViridis,
    writePPM,
    writePPMTriples,
  )
import Janus.Examples.Common.PRNG
  ( randBits,
    randIndex,
    randNormal01,
    randNormalPair01,
    randSplitKey,
    randUniform01,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    asciiPlot,
    defaultPlotConfig,
    escapeXML,
    writeCSV,
    writeLineSVG,
    writeLineSVGWith,
    writeScatterSVG,
    writeScatterSVGWith,
    writeStringCSV,
  )
import qualified Janus.Examples.FactorGraph as FactorGraph
import qualified Janus.Examples.FluidSim as FluidSim
import qualified Janus.Examples.GraphPaths as GraphPaths
import qualified Janus.Examples.LevenshteinDistance as Lev
import qualified Janus.Examples.MCTS as MCTS
import qualified Janus.Examples.MD as MD
import qualified Janus.Examples.TensorNetwork as TensorNetwork
import Janus.Tensor.AD (gradScalar)
import Janus.Tensor.Compile (runTensorC, runTensorIO)
import Janus.Tensor.DSL (IxExpr (IxConst), castT, forIx, ixOrd, lit, (!))
import Janus.Tensor.IR (Expr, Tab, VectorTab)
import Janus.Tensor.Index (bindDim, emptyDimEnv)
import Janus.Tensor.Lower.CPU (defaultCompileConfig)
import Options.Applicative
  ( ParserResult (..),
    defaultPrefs,
    execParserPure,
    helper,
    info,
    (<**>),
  )
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    getTemporaryDirectory,
    removeDirectoryRecursive,
  )
import System.FilePath ((</>))
import System.IO.Error (catchIOError)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

readBE32 :: BS.ByteString -> Int -> Word32
readBE32 bs off =
  (fromIntegral (BS.index bs off) `shiftL` 24)
    .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 16)
    .|. (fromIntegral (BS.index bs (off + 2)) `shiftL` 8)
    .|. fromIntegral (BS.index bs (off + 3))

-- | Parse PNG chunks starting at offset 8 (after 8-byte signature).
parsePNGChunks :: BS.ByteString -> Either String [(BS.ByteString, BS.ByteString)]
parsePNGChunks bs
  | BS.take 8 bs /= BS.pack [137, 80, 78, 71, 13, 10, 26, 10] =
      Left "Invalid PNG magic signature"
  | otherwise = go 8
  where
    go off
      | off == BS.length bs = Right []
      | off + 12 > BS.length bs = Left "Truncated PNG chunk header"
      | otherwise =
          let len = fromIntegral (readBE32 bs off)
              tag = BS.take 4 (BS.drop (off + 4) bs)
              dataStart = off + 8
              nextOff = dataStart + len + 4
           in if nextOff > BS.length bs
                then Left "Truncated PNG chunk payload"
                else do
                  let payload = BS.take len (BS.drop dataStart bs)
                  rest <- go nextOff
                  Right ((tag, payload) : rest)

expectedScanlines :: Int -> Int -> Int -> VS.Vector Word8 -> BS.ByteString
expectedScanlines w h channels pix =
  let rowBytes = w * channels
      raw = BS.pack (VS.toList pix)
   in BS.concat
        [ BS.cons 0 (BS.take rowBytes (BS.drop (y * rowBytes) raw))
          | y <- [0 .. h - 1]
        ]

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir name action = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("janus-examples-test-" ++ name)
  exists <- doesDirectoryExist dir
  if exists then removeDirectoryRecursive dir else pure ()
  res <- action dir
  existsAfter <- doesDirectoryExist dir
  if existsAfter then removeDirectoryRecursive dir else pure ()
  pure res

pngTests :: TestTree
pngTests =
  testGroup
    "Image (PNG / PPM / Viridis)"
    [ testCase "encodePNGGray8 magic, IHDR, zlib IDAT roundtrip, and IEND" $ do
        let w = 5
            h = 4
            pix = VS.generate (w * h) (\i -> fromIntegral ((i * 17) `mod` 256))
            encoded = BL.toStrict (encodePNGGray8 w h pix)
        assertEqual "PNG signature" (BS.pack [137, 80, 78, 71, 13, 10, 26, 10]) (BS.take 8 encoded)
        assertEqual
          "IEND trailer"
          (BS.pack [0, 0, 0, 0, 73, 69, 78, 68, 0xae, 0x42, 0x60, 0x82])
          (BS.drop (BS.length encoded - 12) encoded)
        case parsePNGChunks encoded of
          Left err -> assertFailure err
          Right chunks -> case chunks of
            [(_, ihdr), (_, idat), _] -> do
              assertEqual "chunk tags" [BS8.pack "IHDR", BS8.pack "IDAT", BS8.pack "IEND"] (map fst chunks)
              assertEqual "IHDR length" 13 (BS.length ihdr)
              assertEqual "IHDR width" (fromIntegral w) (readBE32 ihdr 0)
              assertEqual "IHDR height" (fromIntegral h) (readBE32 ihdr 4)
              assertEqual "IHDR bit depth" 8 (BS.index ihdr 8)
              assertEqual "IHDR colorType gray" 0 (BS.index ihdr 9)
              let decompressed = BL.toStrict (Zlib.decompress (BL.fromStrict idat))
              assertEqual "IDAT scanlines" (expectedScanlines w h 1 pix) decompressed
            _ -> assertFailure ("Unexpected PNG chunk count: " ++ show (map fst chunks)),
      testCase "encodePNGRGB8 magic, IHDR, zlib IDAT roundtrip" $ do
        let w = 3
            h = 2
            pix = VS.generate (3 * w * h) (\i -> fromIntegral ((i * 29 + 7) `mod` 256))
            encoded = BL.toStrict (encodePNGRGB8 w h pix)
        case parsePNGChunks encoded of
          Left err -> assertFailure err
          Right [(_, ihdr), (_, idat), _] -> do
            assertEqual "IHDR width" (fromIntegral w) (readBE32 ihdr 0)
            assertEqual "IHDR height" (fromIntegral h) (readBE32 ihdr 4)
            assertEqual "IHDR colorType RGB" 2 (BS.index ihdr 9)
            let decompressed = BL.toStrict (Zlib.decompress (BL.fromStrict idat))
            assertEqual "IDAT scanlines" (expectedScanlines w h 3 pix) decompressed
          Right chunks -> assertFailure ("Unexpected PNG chunks: " ++ show (map fst chunks)),
      testCase "writePNGGray, writePNGRGB, writePNGViridis, and writePPM files" $
        withTempDir "img" $ \dir -> do
          ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic) >>= \_ -> pure ()
          let grayVals = VS.fromList [-0.5, 0.0, 0.5, 1.0, 1.5, 0.0 / 0.0]
              rgbVals = VS.fromList [0.0, 0.5, 1.0, 1.0, 0.5, 0.0]
              ppmBytes = VS.fromList [10, 20, 30, 40, 50, 60]
          writePNGGray (dir </> "gray.png") 3 2 grayVals
          writePNGRGB (dir </> "rgb.png") 2 1 rgbVals
          writePNGViridis (dir </> "viridis.png") 3 2 grayVals
          writePPM (dir </> "out.ppm") 2 1 ppmBytes
          writePPMTriples (dir </> "triples.ppm") 2 1 [(10, 20, 30), (40, 50, 60)]

          grayBs <- BS.readFile (dir </> "gray.png")
          case parsePNGChunks grayBs of
            Left err -> assertFailure err
            Right [_, (_, idat), _] -> do
              let decompressed = BL.toStrict (Zlib.decompress (BL.fromStrict idat))
                  expectedGray = VS.fromList [0, 0, 128, 255, 255, 0]
              assertEqual "clamped gray scanlines" (expectedScanlines 3 2 1 expectedGray) decompressed
            Right chunks -> assertFailure ("Unexpected PNG chunks: " ++ show (map fst chunks))

          virBs <- BS.readFile (dir </> "viridis.png")
          case parsePNGChunks virBs of
            Left err -> assertFailure err
            Right [(_, ihdr), _, _] ->
              assertEqual "viridis colorType RGB" 2 (BS.index ihdr 9)
            Right chunks -> assertFailure ("Unexpected PNG chunks: " ++ show (map fst chunks))

          ppmBs <- BS.readFile (dir </> "out.ppm")
          ppmTriplesBs <- BS.readFile (dir </> "triples.ppm")
          assertEqual
            "PPM P6 header and payload"
            (BS8.pack "P6\n2 1\n255\n" <> BS.pack [10, 20, 30, 40, 50, 60])
            ppmBs
          assertEqual "writePPMTriples matches writePPM" ppmBs ppmTriplesBs,
      testCase "viridisColor bounds, clamp01, and invalid dims throw IOError" $ do
        assertEqual "clamp01 NaN" 0.0 (clamp01 (0.0 / 0.0))
        assertEqual "clamp01 -Inf" 0.0 (clamp01 (-1.0 / 0.0))
        assertEqual "clamp01 +Inf" 1.0 (clamp01 (1.0 / 0.0))
        assertEqual "toByte01 1.0" 255 (toByte01 1.0)
        mapM_
          ( \t -> do
              let (r, g, b) = viridisColor t
                  (r8, g8, b8) = viridisColorRGB8 t
              assertBool "r in [0,1]" (r >= 0.0 && r <= 1.0)
              assertBool "g in [0,1]" (g >= 0.0 && g <= 1.0)
              assertBool "b in [0,1]" (b >= 0.0 && b <= 1.0)
              assertBool "r8 == toByte01 r" (r8 == toByte01 r && g8 == toByte01 g && b8 == toByte01 b)
          )
          [-0.2, 0.0, 0.25, 0.5, 0.75, 1.0, 1.5, 0.0 / 0.0]
        caught <-
          (writePNGGray "/dev/null" 0 4 VS.empty >> pure False)
            `catchIOError` (\_ -> pure True)
        assertBool "invalid width throws IOError" caught,
      testCase "64-bit Int overflow and >Word32 dims throw IOError without writing file" $
        withTempDir "img-overflow" $ \dir -> do
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic)
          let badGray = dir </> "overflow_gray.png"
              badRgb = dir </> "overflow_rgb.png"
              bad32 = dir </> "over32.png"
          caughtGray <-
            (writePNGGray8 badGray (2 ^ (62 :: Int)) 4 VS.empty >> pure False)
              `catchIOError` (\_ -> pure True)
          assertBool "writePNGGray8 (2^62 x 4) throws IOError" caughtGray
          assertBool "overflow_gray.png must not be created" . not =<< doesFileExist badGray

          caughtRgb <-
            (writePNGRGB8 badRgb (2 ^ (62 :: Int)) 4 VS.empty >> pure False)
              `catchIOError` (\_ -> pure True)
          assertBool "writePNGRGB8 (2^62 x 4) throws IOError" caughtRgb
          assertBool "overflow_rgb.png must not be created" . not =<< doesFileExist badRgb

          let over32 :: Int
              over32 = fromIntegral (maxBound :: Word32) + 1
          caught32 <-
            (writePNGGray8 bad32 over32 1 VS.empty >> pure False)
              `catchIOError` (\_ -> pure True)
          assertBool "writePNGGray8 (>Word32) throws IOError" caught32
          assertBool "over32.png must not be created" . not =<< doesFileExist bad32

          encRes <- try (evaluate (BL.length (encodePNGGray8 (2 ^ (62 :: Int)) 4 VS.empty))) :: IO (Either SomeException Int64)
          case encRes of
            Left _ -> pure ()
            Right n -> assertFailure ("Expected ErrorCall on overflow, got bytes: " ++ show n),
      testProperty "PNG RGB zlib roundtrip for arbitrary small images" $
        property $ do
          w <- forAll (Gen.int (Range.linear 1 16))
          h <- forAll (Gen.int (Range.linear 1 16))
          bytes <- forAll (Gen.list (Range.singleton (3 * w * h)) (Gen.word8 Range.constantBounded))
          let pix = VS.fromList bytes
              encoded = BL.toStrict (encodePNGRGB8 w h pix)
          case parsePNGChunks encoded of
            Left err -> H.annotate err >> H.failure
            Right chunks -> do
              length chunks === 3
              let decompressed = BL.toStrict (Zlib.decompress (BL.fromStrict (snd (chunks !! 1))))
              decompressed === expectedScanlines w h 3 pix
    ]

plotTests :: TestTree
plotTests =
  testGroup
    "Plot (SVG / CSV / ASCII)"
    [ testCase "escapeXML escapes all 5 special characters" $
        assertEqual
          "escaped XML"
          "&lt;tag attr=&quot;a&quot; &amp; &apos;b&apos;&gt;"
          (escapeXML "<tag attr=\"a\" & 'b'>"),
      testCase "writeScatterSVG and writeLineSVG handle empty, NaN, zero-span, and XML chars" $
        withTempDir "plot" $ \dir -> do
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic)
          let emptySvg = dir </> "empty.svg"
              constSvg = dir </> "const.svg"
              lineSvg = dir </> "line.svg"
              customScatterSvg = dir </> "custom_scatter.svg"
              customLineSvg = dir </> "custom_line.svg"
              customCfg = defaultPlotConfig { plotTitle = "Custom", plotWidth = 720, plotHeight = 420 }
          writeScatterSVG emptySvg "Empty & <Test>" [(0.0 / 0.0, 1.0), (1.0 / 0.0, 2.0)]
          emptyTxt <- readFile emptySvg
          assertBool "SVG header" ("<svg " `isPrefixOf` emptyTxt)
          assertBool "SVG closing tag" ("</svg>" `isInfixOf` emptyTxt)
          assertBool "Numeric background rect 640x400 in empty SVG" ("<rect width=\"640\" height=\"400\" fill=\"#ffffff\" />" `isInfixOf` emptyTxt)
          assertBool "No 100% in empty SVG" (not ("100%" `isInfixOf` emptyTxt))
          assertBool "Title XML-escaped" ("Empty &amp; &lt;Test&gt;" `isInfixOf` emptyTxt)
          assertBool "No data label" ("No data" `isInfixOf` emptyTxt)
          assertBool "No NaN in SVG" (not ("NaN" `isInfixOf` emptyTxt))

          writeScatterSVG constSvg "Constant" [(3.5, 2.0), (3.5, 2.0)]
          constTxt <- readFile constSvg
          assertBool "Numeric background rect 640x400 in const SVG" ("<rect width=\"640\" height=\"400\" fill=\"#ffffff\" />" `isInfixOf` constTxt)
          assertBool "No 100% in const SVG" (not ("100%" `isInfixOf` constTxt))
          assertBool "No NaN on zero span" (not ("NaN" `isInfixOf` constTxt))
          assertBool "Has circle" ("<circle " `isInfixOf` constTxt)

          writeLineSVG lineSvg "Line <Plot>" [("S1 & A", [(1.0, 2.0)]), ("S2", [(0.0, 0.0), (2.0, 4.0)])]
          lineTxt <- readFile lineSvg
          assertBool "Numeric background rect 640x400 in line SVG" ("<rect width=\"640\" height=\"400\" fill=\"#ffffff\" />" `isInfixOf` lineTxt)
          assertBool "No 100% in line SVG" (not ("100%" `isInfixOf` lineTxt))
          assertBool "Has polyline" ("<polyline " `isInfixOf` lineTxt)
          assertBool "Legend escaped" ("S1 &amp; A" `isInfixOf` lineTxt)
          assertBool "No NaN in line SVG" (not ("NaN" `isInfixOf` lineTxt))

          writeScatterSVGWith customScatterSvg customCfg [(0.0, 0.0), (1.0, 1.0)]
          customScatterTxt <- readFile customScatterSvg
          assertBool "Custom scatter rect 720x420" ("<rect width=\"720\" height=\"420\" fill=\"#ffffff\" />" `isInfixOf` customScatterTxt)
          assertBool "Custom scatter no 100%" (not ("100%" `isInfixOf` customScatterTxt))

          writeLineSVGWith customLineSvg customCfg [("Series", "#1f77b4", [(0.0, 0.0), (1.0, 1.0)])]
          customLineTxt <- readFile customLineSvg
          assertBool "Custom line rect 720x420" ("<rect width=\"720\" height=\"420\" fill=\"#ffffff\" />" `isInfixOf` customLineTxt)
          assertBool "Custom line no 100%" (not ("100%" `isInfixOf` customLineTxt)),
      testCase "writeStringCSV and writeCSV RFC 4180 quoting" $
        withTempDir "csv" $ \dir -> do
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic)
          let strPath = dir </> "strings.csv"
              numPath = dir </> "nums.csv"
          writeStringCSV strPath ["col,1", "plain"] [["a\"b", "ok"], ["line1\nline2", "x"]]
          strTxt <- readFile strPath
          assertEqual
            "RFC 4180 CSV content"
            "\"col,1\",plain\n\"a\"\"b\",ok\n\"line1\nline2\",x\n"
            strTxt
          writeCSV numPath ["x", "y"] [[1.0, 2.5], [3.0, 4.5]]
          numTxt <- readFile numPath
          assertEqual "Numeric CSV content" "x,y\n1.0,2.5\n3.0,4.5\n" numTxt,
      testCase "asciiPlot handles empty and valid data" $ do
        assertEqual "empty asciiPlot" "(no data)" (asciiPlot 20 10 [])
        let out = asciiPlot 20 8 [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0)]
        assertBool "asciiPlot contains '*'" ('*' `elem` out)
        assertBool "asciiPlot bordered" ("+--------------------+" `isPrefixOf` out),
      testCase "extreme finite Double spans produce finite SVG coords, concise ticks, and distinct asciiPlot points" $
        withTempDir "plot-extreme" $ \dir -> do
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic)
          let widePts = [(-1.0e308, 0.0), (1.0e308, 0.0)]
              singleExtreme = [(1.0e308, -1.0e308)]
              scatterWide = dir </> "scatter_wide.svg"
              scatterSingle = dir </> "scatter_single.svg"
              lineWide = dir </> "line_wide.svg"
          writeScatterSVG scatterWide "Wide" widePts
          swTxt <- readFile scatterWide
          assertBool "scatter wide no NaN" (not ("NaN" `isInfixOf` swTxt))
          assertBool "scatter wide no Infinity" (not ("Infinity" `isInfixOf` swTxt))
          assertBool "scatter wide has circle" ("<circle " `isInfixOf` swTxt)
          assertBool "scatter wide uses scientific tick" ("1.00e308" `isInfixOf` swTxt)

          writeScatterSVG scatterSingle "SingleExtreme" singleExtreme
          ssTxt <- readFile scatterSingle
          assertBool "scatter single no NaN" (not ("NaN" `isInfixOf` ssTxt))
          assertBool "scatter single no Infinity" (not ("Infinity" `isInfixOf` ssTxt))
          assertBool "scatter single uses scientific tick" ("1.10e308" `isInfixOf` ssTxt)

          writeLineSVG lineWide "LineWide" [("Very Long Series Label Exceeding Twenty Two Chars", widePts)]
          lwTxt <- readFile lineWide
          assertBool "line wide no NaN" (not ("NaN" `isInfixOf` lwTxt))
          assertBool "line wide no Infinity" (not ("Infinity" `isInfixOf` lwTxt))
          assertBool "line wide has polyline" ("<polyline " `isInfixOf` lwTxt)

          let asciiWide = asciiPlot 20 8 widePts
              starCount = length (filter (== '*') asciiWide)
          assertEqual "asciiPlot wide plots both endpoints distinctly" 2 starCount
          let asciiSingle = asciiPlot 20 8 singleExtreme
          assertEqual "asciiPlot single extreme plots 1 point" 1 (length (filter (== '*') asciiSingle))
    ]

cliTests :: TestTree
cliTests =
  testGroup
    "CLI"
    [ testCase "parseBackend is case-insensitive and rejects unknown values" $ do
        assertEqual "c" (Right BackendC) (parseBackend "C")
        assertEqual "io" (Right BackendIO) (parseBackend "Io")
        assertEqual "cuda" (Right BackendCUDA) (parseBackend "CuDa")
        case parseBackend "tpu" of
          Left _ -> pure ()
          Right b -> assertFailure ("Unexpectedly parsed backend: " ++ show b)
        assertEqual "opt classic" (Right OptModeClassic) (parseOpt "Classic")
        assertEqual "opt ilp" (Right OptModeILP) (parseOpt "ILP")
        case parseOpt "greedy" of
          Left _ -> pure ()
          Right o -> assertFailure ("Unexpectedly parsed opt: " ++ show o),
      testCase "commonOptsParser parses defaults and flags" $ do
        let p = info (commonOptsParser "/tmp/cache" "mandelbrot" <**> helper) mempty
        case execParserPure defaultPrefs p [] of
          Success opts -> do
            assertEqual "default output" ("output" </> "mandelbrot") (optOutputDir opts)
            assertEqual "default cache" "/tmp/cache" (optCacheDir opts)
            assertEqual "default backend" BackendC (optBackend opts)
            assertEqual "default seed" Nothing (optSeed opts)
            assertEqual "default opt" OptModeClassic (optOptimizer opts)
          res -> assertFailure ("Default parse failed: " ++ show res)
        case execParserPure defaultPrefs p ["-o", "/tmp/out", "--cache-dir", "/tmp/c2", "--backend", "IO", "--seed", "42", "--opt", "ilp"] of
          Success opts -> do
            assertEqual "custom output" "/tmp/out" (optOutputDir opts)
            assertEqual "custom cache" "/tmp/c2" (optCacheDir opts)
            assertEqual "custom backend" BackendIO (optBackend opts)
            assertEqual "custom seed" (Just 42) (optSeed opts)
            assertEqual "custom opt" OptModeILP (optOptimizer opts)
          res -> assertFailure ("Flag parse failed: " ++ show res),
      testCase "parseSeed and --seed flag accept valid Word64 and reject negative/overflow/non-numeric inputs" $ do
        let p = info (commonOptsParser "/tmp/cache" "mandelbrot" <**> helper) mempty
            assertSeedAccepts arg expected =
              case execParserPure defaultPrefs p ["--seed", arg] of
                Success opts -> assertEqual ("--seed " ++ arg) (Just expected) (optSeed opts)
                res -> assertFailure ("Expected --seed " ++ arg ++ " to succeed, got: " ++ show res)
            assertSeedRejects arg =
              case execParserPure defaultPrefs p ["--seed", arg] of
                Failure _ -> pure ()
                res -> assertFailure ("Expected --seed " ++ arg ++ " to fail, got: " ++ show res)
        assertEqual "parseSeed 0" (Right 0) (parseSeed "0")
        assertEqual "parseSeed maxBound" (Right maxBound) (parseSeed "18446744073709551615")
        assertSeedAccepts "0" 0
        assertSeedAccepts "18446744073709551615" maxBound
        assertSeedRejects "-1"
        assertSeedRejects "-0"
        assertSeedRejects "18446744073709551616"
        assertSeedRejects "not_a_number",
      testCase "mkCBuildConfig, ensureOutputDir, runTensorWith, and runValueAndGradWith" $
        withTempDir "cli" $ \dir -> do
          let outDir = dir </> "out"
              cacheDir = dir </> "cache"
              optsIO = CommonOpts outDir cacheDir BackendIO (Just 7) OptModeClassic
              optsC = CommonOpts outDir cacheDir BackendC (Just 7) OptModeClassic
          createdOut <- ensureOutputDir optsIO
          assertEqual "ensureOutputDir returns path" outDir createdOut
          assertBool "output dir exists" =<< doesDirectoryExist outDir
          bCfg <- mkCBuildConfig optsC
          assertEqual "cache dir in CBuildConfig" cacheDir (_cBuildConfigCacheDir bCfg)
          assertBool "cache dir exists" =<< doesDirectoryExist cacheDir

          let prog :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
              prog x = forIx (\i -> (x ! i) * 2.0 + 1.0)
              xIn = VS.fromList [1.0, 2.0, 3.0, 4.0]
          yIO <- runTensorWith optsIO bCfg emptyDimEnv prog xIn
          yC <- runTensorWith optsC bCfg emptyDimEnv prog xIn
          assertEqual "runTensorWith IO" (VS.fromList [3.0, 5.0, 7.0, 9.0]) yIO
          assertEqual "runTensorWith C" yIO yC

          let lossFn :: VectorTab 2 (Expr Double) -> Expr Double
              lossFn v =
                let a = v ! IxConst 0
                    b = v ! IxConst 1
                 in a * a + 3.0 * b * b
          (vIO, gIO) <- runValueAndGradWith optsIO bCfg emptyDimEnv lossFn (VS.fromList [2.0, -1.0])
          (vC, gC) <- runValueAndGradWith optsC bCfg emptyDimEnv lossFn (VS.fromList [2.0, -1.0])
          assertBool "value near 7" (abs (vIO - 7.0) < 1e-12)
          assertBool "grad near (4, -6)" (abs (gIO VS.! 0 - 4.0) < 1e-12 && abs (gIO VS.! 1 + 6.0) < 1e-12)
          assertBool "C vs IO value parity" (abs (vIO - vC) < 1e-12)
          assertBool "C vs IO grad parity" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-12) gIO gC))
    ]

prngTests :: TestTree
prngTests =
  testGroup
    "PRNG (Janus.Tensor IO & C parity)"
    [ testCase "randUniform01 parity (|io - c| <= 1e-15) and [0, 1) bounds" $
        withTempDir "prng-u01" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let prog :: Expr Word64 -> VectorTab 1024 (Expr Double)
              prog seed = forIx (\i -> randUniform01 seed (castT (ixOrd i)))
              seedVal = 0x123456789abcdef0 :: Word64
          uIO <- runTensorIO defaultCompileConfig emptyDimEnv prog seedVal
          uC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog seedVal
          assertEqual "length 1024" 1024 (VS.length uIO)
          assertBool "all in [0, 1)" (VS.all (\x -> x >= 0.0 && x < 1.0) uIO)
          assertBool "IO vs C parity <= 1e-15" (VS.and (VS.zipWith (\a b -> abs (a - b) <= 1e-15) uIO uC)),
      testCase "randIndex bounds, n <= 0 guard, and IO/C parity" $
        withTempDir "prng-idx" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let prog :: Expr Word64 -> Expr Int64 -> VectorTab 256 (Expr Int64)
              prog seed n = forIx (\i -> randIndex seed (castT (ixOrd i)) n)
          idxIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 99 10
          idxC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 99 10
          assertEqual "IO == C for n=10" idxIO idxC
          assertBool "all in [0, 10)" (VS.all (\k -> k >= 0 && k < 10) idxIO)

          zeroIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 99 0
          zeroC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 99 0
          negIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 99 (-5)
          negC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 99 (-5)
          assertBool "n=0 returns 0 in IO" (VS.all (== 0) zeroIO)
          assertBool "n=0 returns 0 in C" (VS.all (== 0) zeroC)
          assertBool "n=-5 returns 0 in IO" (VS.all (== 0) negIO)
          assertBool "n=-5 returns 0 in C" (VS.all (== 0) negC),
      testCase "randNormal01 & randNormalPair01 parity, finite stats, and randSplitKey" $
        withTempDir "prng-norm" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let nSamples = 4096 :: Int
              prog :: Expr Word64 -> VectorTab 4096 (Expr Double)
              prog seed = forIx (\i -> randNormal01 seed (castT (ixOrd i)))
              pairProg :: Expr Word64 -> VectorTab 32 (Expr Double)
              pairProg seed =
                forIx
                  ( \i ->
                      let (z0, z1) = randNormalPair01 seed (castT (ixOrd i))
                       in z0 + z1
                  )
              splitProg :: Expr Word64 -> VectorTab 16 (Expr Word64)
              splitProg seed =
                let sub = randSplitKey seed (lit 777)
                 in forIx (\i -> randBits sub (castT (ixOrd i)))
              baseProg :: Expr Word64 -> VectorTab 16 (Expr Word64)
              baseProg seed = forIx (\i -> randBits seed (castT (ixOrd i)))

          zIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 424242
          zC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 424242
          assertBool "all finite" (VS.all (\x -> not (isNaN x || isInfinite x)) zIO)
          assertBool "IO vs C normal parity" (VS.and (VS.zipWith (\a b -> abs (a - b) <= 1e-13) zIO zC))
          let mean = VS.sum zIO / fromIntegral nSamples
              var = VS.sum (VS.map (\x -> (x - mean) * (x - mean)) zIO) / fromIntegral nSamples
          assertBool ("mean near 0, got " ++ show mean) (abs mean < 0.1)
          assertBool ("variance near 1, got " ++ show var) (abs (var - 1.0) < 0.15)

          pIO <- runTensorIO defaultCompileConfig emptyDimEnv pairProg 1337
          pC <- runTensorC bCfg defaultCompileConfig emptyDimEnv pairProg 1337
          assertBool "pair IO vs C parity" (VS.and (VS.zipWith (\a b -> abs (a - b) <= 1e-13) pIO pC))

          sIO <- runTensorIO defaultCompileConfig emptyDimEnv splitProg 101
          bIO <- runTensorIO defaultCompileConfig emptyDimEnv baseProg 101
          assertBool "randSplitKey produces distinct stream" (sIO /= bIO),
      testCase "gradScalar with CustomScalarADRule does not abort" $
        withTempDir "prng-ad" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let gradProg :: Expr Double -> Expr Double
              gradProg x0 =
                gradScalar (\x -> x * randNormal01 (lit 42) (lit 0)) x0
              refProg :: Expr Double
              refProg = randNormal01 (lit 42) (lit 0)
          gIO <- runTensorIO defaultCompileConfig emptyDimEnv gradProg 3.0
          gC <- runTensorC bCfg defaultCompileConfig emptyDimEnv gradProg 3.0
          rIO <- runTensorIO defaultCompileConfig emptyDimEnv refProg
          assertBool "grad IO matches randNormal01(42,0)" (abs (gIO - rIO) <= 1e-14)
          assertBool "grad C matches randNormal01(42,0)" (abs (gC - rIO) <= 1e-14),
      testProperty "Hedgehog: randUniform01 IO/C parity and [0,1) across seeds" $
        property $ do
          seed <- forAll (Gen.word64 Range.constantBounded)
          (uIO, uC) <- H.evalIO $
            withTempDir ("hh-" ++ show (seed `mod` 1000)) $ \dir -> do
              bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
              let prog :: Expr Word64 -> VectorTab 16 (Expr Double)
                  prog s = forIx (\i -> randUniform01 s (castT (ixOrd i)))
              a <- runTensorIO defaultCompileConfig emptyDimEnv prog seed
              b <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog seed
              pure (a, b)
          H.assert (VS.all (\x -> x >= 0.0 && x < 1.0) uIO)
          H.assert (VS.and (VS.zipWith (\a b -> abs (a - b) <= 1e-15) uIO uC))
    ]

validationAndLoadingTests :: TestTree
validationAndLoadingTests =
  testGroup
    "Validation & Dictionary Loading"
    [ testCase "FluidSim.validateConfig rejects non-finite/non-positive dt, non-finite/negative force, and invalid bounds" $ do
        let assertRejects label cfg = do
              threw <- (FluidSim.validateConfig cfg >> pure False) `catchIOError` (\_ -> pure True)
              assertBool ("Expected IOError for " ++ label) threw
            base = FluidSim.defaultFluidConfig
        mapM_
          (\(lbl, x) -> assertRejects ("dt=" ++ lbl) (base {FluidSim.fcDt = x}))
          [ ("NaN", 0.0 / 0.0),
            ("+Inf", 1.0 / 0.0),
            ("-Inf", -1.0 / 0.0),
            ("0.0", 0.0),
            ("-0.1", -0.1)
          ]
        mapM_
          (\(lbl, x) -> assertRejects ("force=" ++ lbl) (base {FluidSim.fcForceMag = x}))
          [ ("NaN", 0.0 / 0.0),
            ("+Inf", 1.0 / 0.0),
            ("-Inf", -1.0 / 0.0),
            ("-0.5", -0.5)
          ]
        assertRejects "width=3" (base {FluidSim.fcWidth = 3})
        assertRejects "height=3" (base {FluidSim.fcHeight = 3})
        assertRejects "width=2049" (base {FluidSim.fcWidth = 2049})
        assertRejects "height=2049" (base {FluidSim.fcHeight = 2049})
        assertRejects "width=2052" (base {FluidSim.fcWidth = 2052})
        assertRejects "steps=0" (base {FluidSim.fcSteps = 0})
        assertRejects "inject-steps=-1" (base {FluidSim.fcInjectSteps = -1})
        assertRejects "jacobi-iters=0" (base {FluidSim.fcJacobiIters = 0})

        FluidSim.validateConfig base
        FluidSim.validateConfig
          base
            { FluidSim.fcWidth = 2048,
              FluidSim.fcHeight = 2048
            }
        FluidSim.validateConfig
          base
            { FluidSim.fcWidth = 4,
              FluidSim.fcHeight = 4,
              FluidSim.fcSteps = 1,
              FluidSim.fcInjectSteps = 0,
              FluidSim.fcJacobiIters = 1,
              FluidSim.fcDt = 1.0e-6,
              FluidSim.fcForceMag = 0.0
            },
      testCase "FluidSim.floorClampedInt64 handles 2048 without 2047 clamp and oversized grid creates no output dir" $
        withTempDir "fluid-2048" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let prog :: Expr Double -> Expr Int64
              prog x = FluidSim.floorClampedInt64 (lit 2048) x
          fIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 2048.75
          fC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 2048.75
          assertEqual "floorClampedInt64 2048 IO" 2048 fIO
          assertEqual "floorClampedInt64 2048 C" 2048 fC
          let uncreatedOut = dir </> "oversize_out"
          threw <-
            ( FluidSim.runWith
                (CommonOpts uncreatedOut (dir </> "cache") BackendC Nothing OptModeClassic)
                (FluidSim.defaultFluidConfig {FluidSim.fcWidth = 2052, FluidSim.fcHeight = 4, FluidSim.fcSteps = 2})
                >> pure False
            )
              `catchIOError` (\_ -> pure True)
          assertBool "runWith width=2052 throws IOError" threw
          assertBool "oversize_out must not be created" . not =<< doesDirectoryExist uncreatedOut,
      testCase "MD.floorE, MD.wrapBoxE, MD.minImageE, AD ljPotential, and MD.runMD (--dt 2.0/--temp 100.0 and --dt 1e10/--temp 1e14) stay bounded in [0, L) on IO and C" $
        withTempDir "md-wrap" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic)
          let boxL = 6.4 :: Double
              inputs =
                [ -3.141592653589793e22,
                  -((4.5e15 + 0.5) * boxL),
                  -2.0869e7,
                  -849.469,
                  -1.0e-20,
                  0.0,
                  3.2,
                  6.4,
                  100.0,
                  2.0228e7,
                  (4.5e15 + 0.5) * boxL,
                  3.141592653589793e22
                ]
              floorProg :: VectorTab 2 (Expr Double) -> VectorTab 2 (Expr Double)
              floorProg ys = forIx (\i -> MD.floorE (ys ! i))
              wrapProg :: VectorTab 12 (Expr Double) -> VectorTab 12 (Expr Double)
              wrapProg xs = forIx (\i -> MD.wrapBoxE (lit boxL) (xs ! i))
              minImgProg :: VectorTab 12 (Expr Double) -> VectorTab 12 (Expr Double)
              minImgProg ds = forIx (\i -> MD.minImageE (lit boxL) (ds ! i))
              floorIn = VS.fromList [4.5e15 + 0.5, -(4.5e15 + 0.5)]
              inVec = VS.fromList inputs
          fIO <- runTensorIO defaultCompileConfig emptyDimEnv floorProg floorIn
          fC <- runTensorC bCfg defaultCompileConfig emptyDimEnv floorProg floorIn
          assertEqual "floorE (4.5e15 + 0.5) IO" (VS.fromList [4.5e15, -4.5e15 - 1.0]) fIO
          assertEqual "floorE (4.5e15 + 0.5) C" fIO fC

          wIO <- runTensorIO defaultCompileConfig emptyDimEnv wrapProg inVec
          wC <- runTensorC bCfg defaultCompileConfig emptyDimEnv wrapProg inVec
          mIO <- runTensorIO defaultCompileConfig emptyDimEnv minImgProg inVec
          mC <- runTensorC bCfg defaultCompileConfig emptyDimEnv minImgProg inVec
          assertBool "wrapBoxE IO all in [0, 6.4)" (VS.all (\v -> not (isNaN v || isInfinite v) && v >= 0.0 && v < boxL) wIO)
          assertBool "wrapBoxE C all in [0, 6.4)" (VS.all (\v -> not (isNaN v || isInfinite v) && v >= 0.0 && v < boxL) wC)
          assertBool "wrapBoxE IO/C close" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) wIO wC))
          assertBool "minImageE IO all in [-3.2, 3.2]" (VS.all (\v -> not (isNaN v || isInfinite v) && v >= -0.5 * boxL && v <= 0.5 * boxL) mIO)
          assertBool "minImageE C all in [-3.2, 3.2]" (VS.all (\v -> not (isNaN v || isInfinite v) && v >= -0.5 * boxL && v <= 0.5 * boxL) mC)
          assertBool "minImageE IO/C close" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) mIO mC))

          -- Verify reverse-mode AD of MD.ljPotential across periodic wrap boundary against central finite differences
          let posPair = VS.fromList [0.2, 1.0, 5.7, 1.4]
              dEnv2 = bindDim "N" 2 emptyDimEnv
              epsFd = 1.0e-6
              ljFn :: Tab MD.Pos2D (Expr Double) -> Expr Double
              ljFn = MD.ljPotential (lit boxL) (lit 2.5) (lit 1.0) (lit 1.0)
          (uPairIO, gPairIO) <- runValueAndGradWith (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic) bCfg dEnv2 ljFn posPair
          (uPairC, gPairC) <- runValueAndGradWith (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic) bCfg dEnv2 ljFn posPair
          assertBool "ljPotential IO vs C value" (abs (uPairIO - uPairC) < 1e-12)
          assertBool "ljPotential IO vs C grad" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-10) gPairIO gPairC))
          mapM_
            ( \k -> do
                let pPlus = posPair VS.// [(k, (posPair VS.! k) + epsFd)]
                    pMinus = posPair VS.// [(k, (posPair VS.! k) - epsFd)]
                uP <- runTensorIO defaultCompileConfig dEnv2 ljFn pPlus
                uM <- runTensorIO defaultCompileConfig dEnv2 ljFn pMinus
                let fd = (uP - uM) / (2.0 * epsFd)
                    adG = gPairC VS.! k
                assertBool ("AD vs FD mismatch at k=" ++ show k ++ ": ad=" ++ show adG ++ ", fd=" ++ show fd) (abs (adG - fd) < 1e-7)
            )
            [0 .. 3]

          let stableCfg =
                MD.defaultMDConfig
                  { MD.mdSteps = 5
                  }
              hotCfg =
                MD.defaultMDConfig
                  { MD.mdDt = 2.0,
                    MD.mdInitTemp = 100.0,
                    MD.mdSteps = 5
                  }
              extremeCfg =
                MD.defaultMDConfig
                  { MD.mdDt = 1.0e10,
                    MD.mdInitTemp = 1.0e14,
                    MD.mdSteps = 5
                  }
              checkMDRes tag res = do
                let ps = MD.mdrFinalPos res
                    recs = MD.mdrRecords res
                assertBool (tag ++ " finalPos all finite in [0, 6.4)") (VS.all (\v -> not (isNaN v || isInfinite v) && v >= 0.0 && v < boxL) ps)
                assertBool (tag ++ " records all finite") (all (\r -> not (isNaN (MD.mrPotential r) || isInfinite (MD.mrPotential r) || isNaN (MD.mrKinetic r) || isInfinite (MD.mrKinetic r))) recs)
              checkMDRun checkIOParity lbl sub cfg = do
                resIO <- MD.runMD (CommonOpts (dir </> (sub ++ "-io")) (dir </> "cache") BackendIO (Just 42) OptModeClassic) cfg
                resC <- MD.runMD (CommonOpts (dir </> (sub ++ "-c")) (dir </> "cache") BackendC (Just 42) OptModeClassic) cfg
                resILP <- MD.runMD (CommonOpts (dir </> (sub ++ "-ilp")) (dir </> "cache") BackendC (Just 42) OptModeILP) cfg
                checkMDRes (lbl ++ " IO") resIO
                checkMDRes (lbl ++ " C") resC
                checkMDRes (lbl ++ " C-ILP") resILP
                assertBool
                  (lbl ++ " C classic vs ILP parity")
                  (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) (MD.mdrFinalPos resC) (MD.mdrFinalPos resILP)))
                when checkIOParity $
                  assertBool
                    (lbl ++ " IO vs C parity")
                    (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) (MD.mdrFinalPos resIO) (MD.mdrFinalPos resC)))
          -- Well-conditioned NVE run checks full IO vs C parity; extreme/chaotic runs
          -- (K ~ 1e36 / v*dt ~ 1e17) amplify 1-ULP hardware FMA contraction (-mfma)
          -- by ~1e18 across periodic wrapping, so verify boundedness + C classic/ILP parity.
          checkMDRun True "MD stable" "stable" stableCfg
          checkMDRun False "MD hot" "hot" hotCfg
          checkMDRun False "MD extreme" "extreme" extremeCfg,
      testCase "MCTS.validateConfig rejects simulations <= 0 and non-finite exploration; allows finite negative exploration" $ do
        let assertRejects label cfg = do
              threw <- (MCTS.validateConfig cfg >> pure False) `catchIOError` (\_ -> pure True)
              assertBool ("Expected IOError for " ++ label) threw
            base = MCTS.defaultMCTSConfig
        assertRejects "simulations=0" (base {MCTS.mctsSimulations = 0})
        assertRejects "simulations=-1" (base {MCTS.mctsSimulations = -1})
        mapM_
          (\(lbl, x) -> assertRejects ("exploration=" ++ lbl) (base {MCTS.mctsExploration = x}))
          [ ("NaN", 0.0 / 0.0),
            ("+Inf", 1.0 / 0.0),
            ("-Inf", -1.0 / 0.0)
          ]

        MCTS.validateConfig base
        MCTS.validateConfig (base {MCTS.mctsSimulations = 1})
        MCTS.validateConfig (base {MCTS.mctsExploration = 0.0})
        MCTS.validateConfig (base {MCTS.mctsExploration = -1.0}),
      testCase "LevenshteinDistance.cleanDictLines, loadDictionary, and runWithOpts handle CRLF/whitespace, reject invalid --dict, and preserve fallback" $
        withTempDir "lev-dict" $ \dir -> do
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic)
          assertEqual
            "cleanDictLines CRLF"
            ["alpha", "beta", "gamma"]
            (Lev.cleanDictLines "alpha\r\nbeta\r\ngamma\r\n")
          assertEqual
            "cleanDictLines whitespace-only lines"
            ["alpha"]
            (Lev.cleanDictLines "\n  \n\t\nalpha\n")
          assertEqual
            "cleanDictLines trim + internal space rejection"
            ["alpha", "beta"]
            (Lev.cleanDictLines "  alpha  \r\nfoo bar\r\n\t\r\nbeta\r\n")

          let assertDictRejects label mPath = do
                threw <- (Lev.loadDictionary mPath >> pure False) `catchIOError` (\_ -> pure True)
                assertBool ("Expected IOError for " ++ label) threw
              missingPath = dir </> "missing.txt"
              emptyPath = dir </> "empty.txt"
              wsOnlyPath = dir </> "ws_only.txt"
              invalidPath = dir </> "invalid.txt"
              validPath = dir </> "valid.txt"
              crlfPath = dir </> "crlf.txt"
              uncreatedOut = dir </> "uncreated_out"

          writeFile emptyPath ""
          writeFile wsOnlyPath "\n  \r\n\t\n"
          writeFile invalidPath ("\n\x00e9\n" ++ replicate 49 'a' ++ "\n")
          writeFile validPath "alpha\nbeta\nalpha\n\n"
          BS.writeFile crlfPath (BS8.pack "alpha\r\nbeta\r\n  \r\n\t\r\ngamma\r\n")

          assertDictRejects "missing explicit path" (Just missingPath)
          assertDictRejects "directory path" (Just dir)
          assertDictRejects "empty explicit file" (Just emptyPath)
          assertDictRejects "whitespace-only explicit file" (Just wsOnlyPath)
          assertDictRejects "invalid-only explicit file" (Just invalidPath)

          (customSrc, customWords) <- Lev.loadDictionary (Just validPath)
          assertEqual "custom dict source" "custom_dict" customSrc
          assertEqual "custom dict words" ["alpha", "beta"] customWords

          (crlfSrc, crlfWords) <- Lev.loadDictionary (Just crlfPath)
          assertEqual "crlf dict source" "custom_dict" crlfSrc
          assertEqual "crlf dict words" ["alpha", "beta", "gamma"] crlfWords

          (defaultSrc, defaultWords) <- Lev.loadDictionary Nothing
          assertBool
            ("default source unexpected: " ++ defaultSrc)
            (defaultSrc == "system_dict" || defaultSrc == "embedded")
          assertBool "default dictionary non-empty" (not (null defaultWords))

          runThrew <-
            ( Lev.runWithOpts
                (CommonOpts uncreatedOut (dir </> "uncreated_cache") BackendIO Nothing OptModeClassic)
                (Lev.LevenshteinOpts Nothing Nothing Nothing (Just missingPath))
                >> pure False
            )
              `catchIOError` (\_ -> pure True)
          assertBool "runWithOpts rejects missing --dict" runThrew
          assertBool "missing --dict must not create output dir" . not =<< doesDirectoryExist uncreatedOut
    ]

semiringContractionTests :: TestTree
semiringContractionTests =
  testGroup
    "Semiring Tensor Contraction Examples"
    [ testCase "FactorGraph (LogSR, TropicalMaxSR, StandardSR, AD) matches oracle across IO, C classic, C ILP & CUDA" $
        withTempDir "factor-graph-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o
          resIO <- FactorGraph.runFactorGraph (mkOpts BackendIO OptModeClassic) FactorGraph.defaultFactorGraphConfig
          resC <- FactorGraph.runFactorGraph (mkOpts BackendC OptModeClassic) FactorGraph.defaultFactorGraphConfig
          resILP <- FactorGraph.runFactorGraph (mkOpts BackendC OptModeILP) FactorGraph.defaultFactorGraphConfig
          resCU <- FactorGraph.runFactorGraph (mkOpts BackendCUDA OptModeClassic) FactorGraph.defaultFactorGraphConfig
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": logZ vs oracle") (abs (FactorGraph.fgrLogZ r - FactorGraph.fgrOracleLogZ r) < 1e-11)
                assertBool (lbl ++ ": logZ StandardSR vs LogSR") (abs (FactorGraph.fgrLogZ r - FactorGraph.fgrLogZStandard r) < 1e-11)
                assertBool (lbl ++ ": AD vs LogSR marginals") (FactorGraph.fgrMaxAdErr r < 1e-11)
                assertBool (lbl ++ ": LogSR vs oracle marginals") (FactorGraph.fgrMaxOracleMargErr r < 1e-11)
                assertBool (lbl ++ ": TropicalMaxSR MAP score vs oracle") (abs (FactorGraph.fgrMapScore r - FactorGraph.fgrOracleMapScore r) < 1e-11)
                assertBool (lbl ++ ": max-marginal consistency") (FactorGraph.fgrMaxMapConsistErr r < 1e-11)
                assertEqual (lbl ++ ": MAP states match oracle") (FactorGraph.fgrOracleMapStates r) (FactorGraph.fgrMapStates r)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "GraphPaths (TropicalMinSR, BooleanSR, StandardSR Int64, custom WidestPathSR) matches oracles across IO, C classic, C ILP & CUDA" $
        withTempDir "graph-paths-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o
              cfg = GraphPaths.GraphPathsConfig {GraphPaths.gpVertices = 10, GraphPaths.gpEdgeProb = 0.25}
          resIO <- GraphPaths.runGraphPaths (mkOpts BackendIO OptModeClassic) cfg
          resC <- GraphPaths.runGraphPaths (mkOpts BackendC OptModeClassic) cfg
          resILP <- GraphPaths.runGraphPaths (mkOpts BackendC OptModeILP) cfg
          resCU <- GraphPaths.runGraphPaths (mkOpts BackendCUDA OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": TropicalMinSR APSP err") (GraphPaths.gprShortestErr r < 1e-11)
                assertBool (lbl ++ ": custom WidestPathSR err") (GraphPaths.gprWidestErr r < 1e-11)
                assertEqual (lbl ++ ": BooleanSR reachability vs APSP") 0 (GraphPaths.gprReachMismatch r)
                assertEqual (lbl ++ ": BooleanSR 3-hop vs Int64 walks & TropicalMinSR 3-hop") 0 (GraphPaths.gprSupport3Mismatch r)
                assertEqual (lbl ++ ": WidestPathSR support vs BooleanSR") 0 (GraphPaths.gprWidestReachMismatch r)
                assertBool (lbl ++ ": non-trivial reachability") (GraphPaths.gprReachablePairs r > 10 && GraphPaths.gprReachablePairs r < 100)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "TensorNetwork (StandardSR Double/Float, Tucker, AD, Potts chain) matches baselines across IO, C classic, C ILP & CUDA" $
        withTempDir "tensor-network-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o
              cfg = TensorNetwork.defaultTensorNetworkConfig {TensorNetwork.tnNumTemps = 4}
          resIO <- TensorNetwork.runTensorNetwork (mkOpts BackendIO OptModeClassic) cfg
          resC <- TensorNetwork.runTensorNetwork (mkOpts BackendC OptModeClassic) cfg
          resILP <- TensorNetwork.runTensorNetwork (mkOpts BackendC OptModeILP) cfg
          resCU <- TensorNetwork.runTensorNetwork (mkOpts BackendCUDA OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": planner beats naive FLOPs") (TensorNetwork.tnrChainOptFlops r < TensorNetwork.tnrChainNaiveFlops r)
                assertBool (lbl ++ ": chain Double parity") (TensorNetwork.tnrChainF64Err r < 1e-12)
                assertBool (lbl ++ ": chain Float parity") (TensorNetwork.tnrChainF32Err r < 1e-5)
                assertBool (lbl ++ ": chain AD vs FD") (TensorNetwork.tnrChainAdErr r < 1e-5)
                assertBool (lbl ++ ": Tucker AD vs FD") (TensorNetwork.tnrTuckerAdErr r < 1e-5)
                assertBool (lbl ++ ": Potts StandardSR vs LogSR") (TensorNetwork.tnrMaxIsingStdErr r < 1e-11)
                assertBool
                  (lbl ++ ": F(beta) <= E_0 for all temperatures")
                  (all (\p -> TensorNetwork.ipFreeEnergy p <= TensorNetwork.ipGroundEnergy p + 1e-12) (TensorNetwork.tnrIsingSweep r))
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)]
    ]

main :: IO ()
main =
  defaultMain $
    testGroup
      "janus-examples"
      [ pngTests,
        plotTests,
        cliTests,
        prngTests,
        validationAndLoadingTests,
        semiringContractionTests
      ]
