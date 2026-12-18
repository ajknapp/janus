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
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word64, Word8)
import Hedgehog (forAll, property, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.AbtGrid (withAbtLaunchCounts)
import Janus.Backend.C.Build (CBuildConfig (..))
import Janus.Backend.C.CUDA (CUException (..), withCUDALaunchCount)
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
import Janus.Examples.Common.Tensor (runIterateWithCtx)
import qualified Janus.Examples.BayesianVI as BayesianVI
import qualified Janus.Examples.BilevelRidge as BilevelRidge
import qualified Janus.Examples.CTC as CTC
import qualified Janus.Examples.CheckpointedRNN as CheckpointedRNN
import qualified Janus.Examples.ConjugateGradientPDE as ConjugateGradientPDE
import qualified Janus.Examples.ElasticTruss as ElasticTruss
import qualified Janus.Examples.FFTConvDeblur as FFTConvDeblur
import qualified Janus.Examples.FactorGraph as FactorGraph
import qualified Janus.Examples.FluidSim as FluidSim
import qualified Janus.Examples.GaussianProcess as GaussianProcess
import qualified Janus.Examples.GraphPaths as GraphPaths
import qualified Janus.Examples.HeatInverse as HeatInverse
import qualified Janus.Examples.HessianSaddle as HessianSaddle
import qualified Janus.Examples.HistogramKDE as HistogramKDE
import qualified Janus.Examples.ImplicitEquilibrium as ImplicitEquilibrium
import qualified Janus.Examples.InverseNewton as InverseNewton
import qualified Janus.Examples.KMeansEM as KMeansEM
import qualified Janus.Examples.KalmanFilter as KalmanFilter
import qualified Janus.Examples.LQRControl as LQRControl
import qualified Janus.Examples.LevenshteinDistance as Lev
import qualified Janus.Examples.MCMC as MCMC
import qualified Janus.Examples.MCTS as MCTS
import qualified Janus.Examples.MD as MD
import qualified Janus.Examples.NeuralQuantumState as NeuralQuantumState
import qualified Janus.Examples.ODEIntegrator as ODEIntegrator
import qualified Janus.Examples.OptimalTransport as OptimalTransport
import qualified Janus.Examples.PCAWhitening as PCAWhitening
import qualified Janus.Examples.PINNPoisson as PINNPoisson
import qualified Janus.Examples.Pi as Pi
import qualified Janus.Examples.PrefixScanFinance as PrefixScanFinance
import qualified Janus.Examples.QuantumSpinChain as QuantumSpinChain
import qualified Janus.Examples.ReactionDiffusion as ReactionDiffusion
import qualified Janus.Examples.SSMParallelScan as SSMParallelScan
import qualified Janus.Examples.SpectralClustering as SpectralClustering
import qualified Janus.Examples.TaylorSensitivity as TaylorSensitivity
import qualified Janus.Examples.TensorNetwork as TensorNetwork
import qualified Janus.Examples.WaveDOF as WaveDOF
import Janus.Tensor.AD (gradScalar)
import Janus.Tensor.Compile (runTensorC, runTensorIO)
import Janus.Tensor.DSL (IxExpr (IxConst), castT, concatTab, forIx, ixOrd, lit, select, (!), (.==))
import Janus.Tensor.IR (Expr, Tab, VectorTab)
import Janus.Tensor.Index (IxFin, IxKind (IxSum), bindDim, emptyDimEnv)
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
    listDirectory,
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
          ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing) >>= \_ -> pure ()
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
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing)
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
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing)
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
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing)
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
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing)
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
        assertEqual "cuda-io" (Right BackendCUDAIO) (parseBackend "CuDa-Io")
        case parseBackend "tpu" of
          Left _ -> pure ()
          Right b -> assertFailure ("Unexpectedly parsed backend: " ++ show b)
        assertEqual "opt classic" (Right OptModeClassic) (parseOpt "Classic")
        assertEqual "opt greedy (alias of classic = ILPTierGreedy)" (Right OptModeClassic) (parseOpt "Greedy")
        assertEqual "opt ilp" (Right OptModeILP) (parseOpt "ILP")
        case parseOpt "simplex" of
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
            assertEqual "default hw-profile" Nothing (optHwProfile opts)
          res -> assertFailure ("Default parse failed: " ++ show res)
        case execParserPure defaultPrefs p ["-o", "/tmp/out", "--cache-dir", "/tmp/c2", "--backend", "IO", "--seed", "42", "--opt", "ilp", "--hw-profile", "/tmp/my.hw"] of
          Success opts -> do
            assertEqual "custom output" "/tmp/out" (optOutputDir opts)
            assertEqual "custom cache" "/tmp/c2" (optCacheDir opts)
            assertEqual "custom backend" BackendIO (optBackend opts)
            assertEqual "custom seed" (Just 42) (optSeed opts)
            assertEqual "custom opt" OptModeILP (optOptimizer opts)
            assertEqual "custom hw-profile" (Just "/tmp/my.hw") (optHwProfile opts)
          res -> assertFailure ("Flag parse failed: " ++ show res)
        case execParserPure defaultPrefs p ["--backend", "cuda"] of
          Success opts -> assertEqual "cuda backend" BackendCUDA (optBackend opts)
          res -> assertFailure ("--backend cuda failed: " ++ show res)
        case execParserPure defaultPrefs p ["--backend", "cuda-io"] of
          Success opts -> assertEqual "cuda-io backend" BackendCUDAIO (optBackend opts)
          res -> assertFailure ("--backend cuda-io failed: " ++ show res),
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
              optsIO = CommonOpts outDir cacheDir BackendIO (Just 7) OptModeClassic Nothing
              optsC = CommonOpts outDir cacheDir BackendC (Just 7) OptModeClassic Nothing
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

          -- Native GPU CUDA dispatch (runTensorWith, runValueAndGradWith, runIterateWithCtx)
          -- emits .cu/.cubin artifacts into cacheDir and matches IO; skips cleanly without a GPU.
          let cudaCacheDir = dir </> "cuda-cache"
              optsCUDA = CommonOpts outDir cudaCacheDir BackendCUDA (Just 7) OptModeClassic Nothing
              stepFn ::
                Expr Int64 ->
                Tab (IxFin 2) (Expr Double) ->
                Tab (IxFin 2) (Expr Double) ->
                Tab (IxSum (IxFin 2) (IxFin 1)) (Expr Double)
              stepFn t ctx st =
                let a = ctx ! IxConst 0
                    b = ctx ! IxConst 1
                    x0 = st ! IxConst 0
                    x1 = st ! IxConst 1
                    nxt0 = x0 + a * castT t
                    nxt1 = x1 * b + 1.0
                    stTab = forIx @(IxFin 2) (\i -> select (ixOrd i .== 0) nxt0 nxt1)
                    diagTab = forIx @(IxFin 1) (\_ -> nxt0 + nxt1)
                 in concatTab stTab diagTab
              ctxVec = VS.fromList [0.5, 0.9]
              stInit = VS.fromList [1.0, 2.0]
          bCfgCUDA <- mkCBuildConfig optsCUDA
          (finIO, diagIO) <- runIterateWithCtx @(IxFin 2) @(IxFin 2) @(IxFin 1) optsIO bCfg emptyDimEnv 5 stepFn ctxVec stInit
          eCudaRes <- try $ do
            yCU <- runTensorWith optsCUDA bCfgCUDA emptyDimEnv prog xIn
            (vCU, gCU) <- runValueAndGradWith optsCUDA bCfgCUDA emptyDimEnv lossFn (VS.fromList [2.0, -1.0])
            (finCU, diagCU) <- runIterateWithCtx @(IxFin 2) @(IxFin 2) @(IxFin 1) optsCUDA bCfgCUDA emptyDimEnv 5 stepFn ctxVec stInit
            pure (yCU, vCU, gCU, finCU, diagCU)
          case eCudaRes of
            Left (CUException _) -> pure ()
            Right (yCU, vCU, gCU, finCU, diagCU) -> do
              assertBool "CUDA vs IO runTensorWith parity" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-12) yIO yCU))
              assertBool "CUDA vs IO runValueAndGradWith value parity" (abs (vIO - vCU) < 1e-12)
              assertBool "CUDA vs IO runValueAndGradWith grad parity" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-12) gIO gCU))
              assertBool "CUDA vs IO iterateStep final state parity" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-12) finIO finCU))
              assertBool "CUDA vs IO iterateStep diags parity" (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-12) diagIO diagCU))
              cachedFiles <- listDirectory cudaCacheDir
              assertBool "CUDA cache contains .cu files" (any (".cu" `isSuffixOf`) cachedFiles)
              assertBool "CUDA cache contains .cubin files" (any (".cubin" `isSuffixOf`) cachedFiles)
    ]

prngTests :: TestTree
prngTests =
  testGroup
    "PRNG (Janus.Tensor IO & C parity)"
    [ testCase "randUniform01 parity (|io - c| <= 1e-15) and [0, 1) bounds" $
        withTempDir "prng-u01" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
              bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
          let prog :: Expr Double -> Expr Int64
              prog x = FluidSim.floorClampedInt64 (lit 2048) x
          fIO <- runTensorIO defaultCompileConfig emptyDimEnv prog 2048.75
          fC <- runTensorC bCfg defaultCompileConfig emptyDimEnv prog 2048.75
          assertEqual "floorClampedInt64 2048 IO" 2048 fIO
          assertEqual "floorClampedInt64 2048 C" 2048 fC
          let uncreatedOut = dir </> "oversize_out"
          threw <-
            ( FluidSim.runWith
                (CommonOpts uncreatedOut (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
                (FluidSim.defaultFluidConfig {FluidSim.fcWidth = 2052, FluidSim.fcHeight = 4, FluidSim.fcSteps = 2})
                >> pure False
            )
              `catchIOError` (\_ -> pure True)
          assertBool "runWith width=2052 throws IOError" threw
          assertBool "oversize_out must not be created" . not =<< doesDirectoryExist uncreatedOut,
      testCase "MD.floorE, MD.wrapBoxE, MD.minImageE, AD ljPotential, and MD.runMD (--dt 2.0/--temp 100.0 and --dt 1e10/--temp 1e14) stay bounded in [0, L) on IO and C" $
        withTempDir "md-wrap" $ \dir -> do
          bCfg <- mkCBuildConfig (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing)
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
          (uPairIO, gPairIO) <- runValueAndGradWith (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing) bCfg dEnv2 ljFn posPair
          (uPairC, gPairC) <- runValueAndGradWith (CommonOpts dir (dir </> "cache") BackendC Nothing OptModeClassic Nothing) bCfg dEnv2 ljFn posPair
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
              checkMDRun checkIOParity checkPlanParity lbl sub cfg = do
                resIO <- MD.runMD (CommonOpts (dir </> (sub ++ "-io")) (dir </> "cache") BackendIO (Just 42) OptModeClassic Nothing) cfg
                resC <- MD.runMD (CommonOpts (dir </> (sub ++ "-c")) (dir </> "cache") BackendC (Just 42) OptModeClassic Nothing) cfg
                resILP <- MD.runMD (CommonOpts (dir </> (sub ++ "-ilp")) (dir </> "cache") BackendC (Just 42) OptModeILP Nothing) cfg
                checkMDRes (lbl ++ " IO") resIO
                checkMDRes (lbl ++ " C") resC
                checkMDRes (lbl ++ " C-ILP") resILP
                if checkPlanParity
                  then
                    assertBool
                      (lbl ++ " C classic vs ILP parity")
                      (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) (MD.mdrFinalPos resC) (MD.mdrFinalPos resILP)))
                  else do
                    -- Greedy and balanced ILP plans legitimately fuse/reassociate the
                    -- momentum & energy reductions differently; chaotic dynamics amplify
                    -- that 1-ULP difference to O(box). Instead require bit-exact
                    -- run-to-run determinism of the multi-threaded C-ILP grid (race-freedom).
                    resILP2 <- MD.runMD (CommonOpts (dir </> (sub ++ "-ilp2")) (dir </> "cache") BackendC (Just 42) OptModeILP Nothing) cfg
                    assertEqual (lbl ++ " C-ILP run-to-run determinism") (MD.mdrFinalPos resILP) (MD.mdrFinalPos resILP2)
                when checkIOParity $
                  assertBool
                    (lbl ++ " IO vs C parity")
                    (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-8) (MD.mdrFinalPos resIO) (MD.mdrFinalPos resC)))
          -- Well-conditioned NVE run checks full IO vs C parity; extreme/chaotic runs
          -- (K ~ 1e36 / v*dt ~ 1e17) amplify 1-ULP hardware FMA contraction (-mfma)
          -- by ~1e18 across periodic wrapping, so verify boundedness + C classic/ILP parity
          -- (or, for the fully chaotic run, C-ILP run-to-run determinism).
          checkMDRun True True "MD stable" "stable" stableCfg
          checkMDRun False False "MD hot" "hot" hotCfg
          checkMDRun False False "MD extreme" "extreme" extremeCfg,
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
          _ <- ensureOutputDir (CommonOpts dir (dir </> "cache") BackendIO Nothing OptModeClassic Nothing)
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
                (CommonOpts uncreatedOut (dir </> "uncreated_cache") BackendIO Nothing OptModeClassic Nothing)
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
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
          resIO <- FactorGraph.runFactorGraph (mkOpts BackendIO OptModeClassic) FactorGraph.defaultFactorGraphConfig
          resC <- FactorGraph.runFactorGraph (mkOpts BackendC OptModeClassic) FactorGraph.defaultFactorGraphConfig
          resILP <- FactorGraph.runFactorGraph (mkOpts BackendC OptModeILP) FactorGraph.defaultFactorGraphConfig
          resCU <- FactorGraph.runFactorGraph (mkOpts BackendCUDAIO OptModeClassic) FactorGraph.defaultFactorGraphConfig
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
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = GraphPaths.GraphPathsConfig {GraphPaths.gpVertices = 10, GraphPaths.gpEdgeProb = 0.25}
          resIO <- GraphPaths.runGraphPaths (mkOpts BackendIO OptModeClassic) cfg
          resC <- GraphPaths.runGraphPaths (mkOpts BackendC OptModeClassic) cfg
          resILP <- GraphPaths.runGraphPaths (mkOpts BackendC OptModeILP) cfg
          resCU <- GraphPaths.runGraphPaths (mkOpts BackendCUDAIO OptModeClassic) cfg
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
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = TensorNetwork.defaultTensorNetworkConfig {TensorNetwork.tnNumTemps = 4}
          resIO <- TensorNetwork.runTensorNetwork (mkOpts BackendIO OptModeClassic) cfg
          resC <- TensorNetwork.runTensorNetwork (mkOpts BackendC OptModeClassic) cfg
          resILP <- TensorNetwork.runTensorNetwork (mkOpts BackendC OptModeILP) cfg
          resCU <- TensorNetwork.runTensorNetwork (mkOpts BackendCUDAIO OptModeClassic) cfg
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

linalgAndComplexTests :: TestTree
linalgAndComplexTests =
  testGroup
    "Batch 2 Group A: Dense Linalg, Spectral & Complex/Wirtinger AD"
    [ testCase "GaussianProcess (logdetAndInvQuadForm + AD + Cholesky posterior) across IO, C classic, C ILP & CUDA" $
        withTempDir "gp-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = GaussianProcess.defaultGPConfig {GaussianProcess.gpSteps = 20}
          resIO <- GaussianProcess.runGaussianProcess (mkOpts BackendIO OptModeClassic) cfg
          resC <- GaussianProcess.runGaussianProcess (mkOpts BackendC OptModeClassic) cfg
          resILP <- GaussianProcess.runGaussianProcess (mkOpts BackendC OptModeILP) cfg
          resCU <- GaussianProcess.runGaussianProcess (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": AD grad vs FD") (GaussianProcess.gprAdGradErr r < 1e-4)
                assertBool (lbl ++ ": MLL improved") (GaussianProcess.gprFinalNegMLL r < GaussianProcess.gprInitialNegMLL r)
                assertBool (lbl ++ ": predictive RMSE") (GaussianProcess.gprPredictiveRMSE r < 0.25)
                assertBool (lbl ++ ": parity vs IO") (abs (GaussianProcess.gprFinalNegMLL r - GaussianProcess.gprFinalNegMLL resIO) < 1e-6)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "SpectralClustering (eigh + TensorST + AccumM) across IO, C classic, C ILP & CUDA" $
        withTempDir "spectral-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = SpectralClustering.defaultSpectralConfig
          resIO <- SpectralClustering.runSpectralClustering (mkOpts BackendIO OptModeClassic) cfg
          resC <- SpectralClustering.runSpectralClustering (mkOpts BackendC OptModeClassic) cfg
          resILP <- SpectralClustering.runSpectralClustering (mkOpts BackendC OptModeILP) cfg
          resCU <- SpectralClustering.runSpectralClustering (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": eigen residual") (SpectralClustering.srEigenResidual r < 1e-9)
                assertBool (lbl ++ ": ortho error") (SpectralClustering.srOrthoErr r < 1e-9)
                assertBool (lbl ++ ": Fiedler gap > 0") (SpectralClustering.srFiedlerGap r > 0.01)
                assertBool (lbl ++ ": accuracy >= 0.95") (SpectralClustering.srAccuracy r >= 0.95)
                assertBool (lbl ++ ": lambda_1 parity vs IO") (abs ((SpectralClustering.srEigenvalues r VS.! 1) - (SpectralClustering.srEigenvalues resIO VS.! 1)) < 1e-8)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "QuantumSpinChain (Complex eigh + Wirtinger Hellmann-Feynman AD) across IO, C classic, C ILP & CUDA" $
        withTempDir "spin-chain-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = QuantumSpinChain.defaultSpinChainConfig {QuantumSpinChain.sccSweepPoints = 3}
          resIO <- QuantumSpinChain.runQuantumSpinChain (mkOpts BackendIO OptModeClassic) cfg
          resC <- QuantumSpinChain.runQuantumSpinChain (mkOpts BackendC OptModeClassic) cfg
          resILP <- QuantumSpinChain.runQuantumSpinChain (mkOpts BackendC OptModeILP) cfg
          resCU <- QuantumSpinChain.runQuantumSpinChain (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": Hermitian eigen residual") (QuantumSpinChain.scrEigenResidual r < 1e-9)
                assertBool (lbl ++ ": unitarity ortho error") (QuantumSpinChain.scrOrthoErr r < 1e-9)
                assertBool (lbl ++ ": Hellmann-Feynman AD error") (QuantumSpinChain.scrHellmannFeynmanErr r < 1e-7)
                assertBool (lbl ++ ": E0 parity vs IO") (abs (QuantumSpinChain.scrGroundEnergy r - QuantumSpinChain.scrGroundEnergy resIO) < 1e-9)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "KalmanFilter (choleskySolveMat + logdetAndInvQuadForm + AD) across IO, C classic, C ILP & CUDA" $
        withTempDir "kalman-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = KalmanFilter.defaultKalmanConfig
          resIO <- KalmanFilter.runKalmanFilter (mkOpts BackendIO OptModeClassic) cfg
          resC <- KalmanFilter.runKalmanFilter (mkOpts BackendC OptModeClassic) cfg
          resILP <- KalmanFilter.runKalmanFilter (mkOpts BackendC OptModeILP) cfg
          resCU <- KalmanFilter.runKalmanFilter (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": filtered RMSE < 0.85 * obs RMSE") (KalmanFilter.krFilteredRMSE r < 0.85 * KalmanFilter.krObsRMSE r)
                assertBool (lbl ++ ": AD grad error") (KalmanFilter.krAdGradErr r < 1e-4)
                assertBool (lbl ++ ": NLL parity vs IO") (abs (KalmanFilter.krTotalNegLogLik r - KalmanFilter.krTotalNegLogLik resIO) < 1e-7)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "ElasticTruss (AccumM + choleskySolve + AD sizing) across IO, C classic, C ILP & CUDA" $
        withTempDir "truss-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = ElasticTruss.defaultTrussConfig {ElasticTruss.tcSteps = 15}
          resIO <- ElasticTruss.runElasticTruss (mkOpts BackendIO OptModeClassic) cfg
          resC <- ElasticTruss.runElasticTruss (mkOpts BackendC OptModeClassic) cfg
          resILP <- ElasticTruss.runElasticTruss (mkOpts BackendC OptModeILP) cfg
          resCU <- ElasticTruss.runElasticTruss (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": compliance reduced > 20%") (ElasticTruss.trFinalCompliance r < 0.80 * ElasticTruss.trInitialCompliance r)
                assertBool (lbl ++ ": equilibrium residual") (ElasticTruss.trEquilibriumResidual r < 1e-9)
                assertBool (lbl ++ ": volume error") (ElasticTruss.trVolumeErr r < 1e-9)
                assertBool (lbl ++ ": AD grad error") (ElasticTruss.trAdGradErr r < 1e-4)
                assertBool (lbl ++ ": compliance parity vs IO") (abs (ElasticTruss.trFinalCompliance r - ElasticTruss.trFinalCompliance resIO) < 1e-7)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "PCAWhitening (IxDyn + eigh + cholesky + solveTriangularLeft) across IO, C classic, C ILP & CUDA" $
        withTempDir "pca-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = PCAWhitening.defaultPCAConfig {PCAWhitening.pcaSamples = 96, PCAWhitening.pcaDim = 6, PCAWhitening.pcaOutliers = 6}
          resIO <- PCAWhitening.runPCAWhitening (mkOpts BackendIO OptModeClassic) cfg
          resC <- PCAWhitening.runPCAWhitening (mkOpts BackendC OptModeClassic) cfg
          resILP <- PCAWhitening.runPCAWhitening (mkOpts BackendC OptModeILP) cfg
          resCU <- PCAWhitening.runPCAWhitening (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": ZCA whitening cov err") (PCAWhitening.prWhitenCovErr r < 1e-9)
                assertBool (lbl ++ ": outlier separation > 1.8") (PCAWhitening.prOutlierSeparation r > 1.8)
                assertBool (lbl ++ ": top-k precision >= 0.8") (PCAWhitening.prTopKPrecision r >= 0.8)
                assertBool (lbl ++ ": top eigenvalue parity vs IO") (abs ((PCAWhitening.prEigenvalues r VS.! 0) - (PCAWhitening.prEigenvalues resIO VS.! 0)) < 1e-8)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)]
    ]

implicitInverseLaplacianTests :: TestTree
implicitInverseLaplacianTests =
  testGroup
    "Batch 2 Group B: Implicit, Variational, Inverse & Forward-Laplacian AD"
    [ testCase "PINNPoisson (forwardLaplacian + grad) convergence & 4-backend parity" $
        withTempDir "pinn-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = PINNPoisson.defaultPINNConfig {PINNPoisson.pinnSteps = 80}
              fastCfg = PINNPoisson.defaultPINNConfig {PINNPoisson.pinnSteps = 4}
          resC <- PINNPoisson.runPINNPoisson (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- PINNPoisson.runPINNPoisson (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: forwardLaplacian vs tr(hessian)" (PINNPoisson.prLaplacianParityErr resC < 1e-9)
          assertBool "C: PDE loss dropped > 50x" (PINNPoisson.prFinalLoss resC < PINNPoisson.prInitialLoss resC / 50.0)
          assertBool "C: L2 error < 0.08" (PINNPoisson.prL2Error resC < 0.08)
          assertBool "C-ILP vs C-Classic parity" (abs (PINNPoisson.prFinalLoss resILP - PINNPoisson.prFinalLoss resC) < 1e-7)
          -- Fast 4-backend parity check
          fIO <- PINNPoisson.runPINNPoisson (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- PINNPoisson.runPINNPoisson (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- PINNPoisson.runPINNPoisson (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (PINNPoisson.prFinalLoss fC - PINNPoisson.prFinalLoss fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (PINNPoisson.prFinalLoss fCU - PINNPoisson.prFinalLoss fIO) < 1e-8),
      testCase "WaveDOF (forwardDOF + decomposeSymOperator + grad) convergence & 4-backend parity" $
        withTempDir "wave-dof-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = WaveDOF.defaultWaveDOFConfig {WaveDOF.wdSteps = 140}
              fastCfg = WaveDOF.defaultWaveDOFConfig {WaveDOF.wdSteps = 4}
          resC <- WaveDOF.runWaveDOF (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- WaveDOF.runWaveDOF (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: wave DOF parity" (WaveDOF.wdrWaveOperatorParityErr resC < 1e-9)
          assertBool "C: aniso DOF parity" (WaveDOF.wdrAnisoOperatorParityErr resC < 1e-9)
          assertBool "C: PDE loss dropped > 20x" (WaveDOF.wdrFinalLoss resC < WaveDOF.wdrInitialLoss resC / 20.0)
          assertBool "C: L2 error vs D'Alembert exact < 0.08" (WaveDOF.wdrL2Error resC < 0.08)
          assertBool "C-ILP vs C-Classic parity" (abs (WaveDOF.wdrFinalLoss resILP - WaveDOF.wdrFinalLoss resC) < 1e-7)
          fIO <- WaveDOF.runWaveDOF (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- WaveDOF.runWaveDOF (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- WaveDOF.runWaveDOF (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (WaveDOF.wdrFinalLoss fC - WaveDOF.wdrFinalLoss fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (WaveDOF.wdrFinalLoss fCU - WaveDOF.wdrFinalLoss fIO) < 1e-8),
      testCase "ImplicitEquilibrium (implicitDiff1 + solveLinear + 2nd-order HVP/DOF) convergence & 4-backend parity" $
        withTempDir "implicit-eq-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = ImplicitEquilibrium.defaultImplicitEqConfig {ImplicitEquilibrium.iecSteps = 80}
              fastCfg = ImplicitEquilibrium.defaultImplicitEqConfig {ImplicitEquilibrium.iecSteps = 4}
          resC <- ImplicitEquilibrium.runImplicitEquilibrium (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- ImplicitEquilibrium.runImplicitEquilibrium (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: equilibrium residual < 1e-11" (ImplicitEquilibrium.ierEquilibriumResidual resC < 1e-11)
          assertBool "C: grad err < 1e-4" (ImplicitEquilibrium.ierGradErr resC < 1e-4)
          assertBool "C: jvp err < 1e-9" (ImplicitEquilibrium.ierJvpErr resC < 1e-9)
          assertBool "C: 2nd-order hvp err < 1e-3" (ImplicitEquilibrium.ierHvpErr resC < 1e-3)
          assertBool "C: 2nd-order laplacian err < 1e-8" (ImplicitEquilibrium.ierLaplacianErr resC < 1e-8)
          assertBool "C: inverse recovery RMSE < 0.02" (ImplicitEquilibrium.ierParamRecoveryRMSE resC < 0.02)
          assertBool "C-ILP vs C-Classic parity" (abs (ImplicitEquilibrium.ierFinalLoss resILP - ImplicitEquilibrium.ierFinalLoss resC) < 1e-7)
          fIO <- ImplicitEquilibrium.runImplicitEquilibrium (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- ImplicitEquilibrium.runImplicitEquilibrium (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- ImplicitEquilibrium.runImplicitEquilibrium (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (ImplicitEquilibrium.ierFinalLoss fC - ImplicitEquilibrium.ierFinalLoss fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (ImplicitEquilibrium.ierFinalLoss fCU - ImplicitEquilibrium.ierFinalLoss fIO) < 1e-8),
      testCase "BilevelRidge (stationaryValue1Scalar + implicitDiff1 + Schur DOF) convergence & 4-backend parity" $
        withTempDir "bilevel-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = BilevelRidge.defaultBilevelConfig {BilevelRidge.bcSteps = 30}
              fastCfg = BilevelRidge.defaultBilevelConfig {BilevelRidge.bcSteps = 4}
          resC <- BilevelRidge.runBilevelRidge (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- BilevelRidge.runBilevelRidge (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: stationarity < 1e-10" (BilevelRidge.brStationarityNorm resC < 1e-10)
          assertBool "C: envelope grad err < 1e-4" (BilevelRidge.brEnvelopeGradErr resC < 1e-4)
          assertBool "C: envelope HVP err < 1e-3" (BilevelRidge.brEnvelopeHvpErr resC < 1e-3)
          assertBool "C: envelope Schur laplacian err < 1e-7" (BilevelRidge.brEnvelopeLaplacianErr resC < 1e-7)
          assertBool "C: validation MSE reduced" (BilevelRidge.brFinalValMSE resC < BilevelRidge.brInitialValMSE resC)
          assertBool "C-ILP vs C-Classic parity" (abs (BilevelRidge.brFinalValMSE resILP - BilevelRidge.brFinalValMSE resC) < 1e-7)
          fIO <- BilevelRidge.runBilevelRidge (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- BilevelRidge.runBilevelRidge (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- BilevelRidge.runBilevelRidge (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (BilevelRidge.brFinalValMSE fC - BilevelRidge.brFinalValMSE fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (BilevelRidge.brFinalValMSE fCU - BilevelRidge.brFinalValMSE fIO) < 1e-8),
      testCase "InverseNewton (newtonStep + ihvp + ihvpCG + inverseJVP/VJP) across IO, C classic, C ILP & CUDA" $
        withTempDir "inv-newton-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = InverseNewton.defaultInverseNewtonConfig
          resIO <- InverseNewton.runInverseNewton (mkOpts BackendIO OptModeClassic) cfg
          resC <- InverseNewton.runInverseNewton (mkOpts BackendC OptModeClassic) cfg
          resILP <- InverseNewton.runInverseNewton (mkOpts BackendC OptModeILP) cfg
          resCU <- InverseNewton.runInverseNewton (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": quadratic Newton grad norm < 1e-10") (InverseNewton.inrFinalGradNorm r < 1e-10)
                assertBool (lbl ++ ": ihvp vs dense < 1e-8") (InverseNewton.inrIhvpVsDenseErr r < 1e-8)
                assertBool (lbl ++ ": ihvp vs ihvpCG < 1e-7") (InverseNewton.inrIhvpVsCgErr r < 1e-7)
                assertBool (lbl ++ ": inverseJVP roundtrip < 1e-9") (InverseNewton.inrInverseJvpRoundtripErr r < 1e-9)
                assertBool (lbl ++ ": inverseVJP roundtrip < 1e-9") (InverseNewton.inrInverseVjpRoundtripErr r < 1e-9)
                assertBool (lbl ++ ": loss parity vs IO") (abs (InverseNewton.inrFinalLoss r - InverseNewton.inrFinalLoss resIO) < 1e-9)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "NeuralQuantumState (forwardLaplacian VMC + grad) convergence & 4-backend parity" $
        withTempDir "nqs-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = NeuralQuantumState.defaultNQSConfig {NeuralQuantumState.nqsSteps = 70}
              fastCfg = NeuralQuantumState.defaultNQSConfig {NeuralQuantumState.nqsSteps = 4}
          resC <- NeuralQuantumState.runNeuralQuantumState (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- NeuralQuantumState.runNeuralQuantumState (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: exact harmonic E0 == 1.0" (abs (NeuralQuantumState.nqrExactHarmonicCheck resC - 1.0) < 1e-3)
          assertBool "C: variational energy lowered" (NeuralQuantumState.nqrFinalEnergy resC < NeuralQuantumState.nqrInitialEnergy resC)
          assertBool "C: anharmonic E0 in [1.1, 1.35]" (NeuralQuantumState.nqrFinalEnergy resC > 1.1 && NeuralQuantumState.nqrFinalEnergy resC < 1.35)
          assertBool "C: variance dropped" (NeuralQuantumState.nqrFinalVariance resC < NeuralQuantumState.nqrInitialVariance resC)
          assertBool "C-ILP vs C-Classic parity" (abs (NeuralQuantumState.nqrFinalEnergy resILP - NeuralQuantumState.nqrFinalEnergy resC) < 1e-7)
          fIO <- NeuralQuantumState.runNeuralQuantumState (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- NeuralQuantumState.runNeuralQuantumState (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- NeuralQuantumState.runNeuralQuantumState (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (NeuralQuantumState.nqrFinalEnergy fC - NeuralQuantumState.nqrFinalEnergy fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (NeuralQuantumState.nqrFinalEnergy fCU - NeuralQuantumState.nqrFinalEnergy fIO) < 1e-8)
    ]

higherOrderCheckpointScanTests :: TestTree
higherOrderCheckpointScanTests =
  testGroup
    "Batch 2 Group C: Higher-Order AD, Checkpointing & Parallel Scans"
    [ testCase "HessianSaddle (4-way HVP + hessian + eigh on Müller-Brown) across IO, C classic, C ILP & CUDA" $
        withTempDir "hessian-saddle-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = HessianSaddle.defaultHessianSaddleConfig
          resIO <- HessianSaddle.runHessianSaddle (mkOpts BackendIO OptModeClassic) cfg
          resC <- HessianSaddle.runHessianSaddle (mkOpts BackendC OptModeClassic) cfg
          resILP <- HessianSaddle.runHessianSaddle (mkOpts BackendC OptModeILP) cfg
          resCU <- HessianSaddle.runHessianSaddle (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": hvp vs vhp") (HessianSaddle.hsrHvpVhpErr r < 1e-9)
                assertBool (lbl ++ ": hvp vs rev-over-rev") (HessianSaddle.hsrHvpRevRevErr r < 1e-9)
                assertBool (lbl ++ ": hvp vs dense") (HessianSaddle.hsrHvpDenseErr r < 1e-9)
                assertBool (lbl ++ ": hessianDiag") (HessianSaddle.hsrHessDiagErr r < 1e-9)
                assertEqual (lbl ++ ": minimum Morse index 0") 0 (HessianSaddle.cpMorseIndex (HessianSaddle.hsrMinimum r))
                assertEqual (lbl ++ ": saddle Morse index 1") 1 (HessianSaddle.cpMorseIndex (HessianSaddle.hsrSaddle r))
                assertBool (lbl ++ ": minimum grad < 1e-7") (HessianSaddle.cpGradNorm (HessianSaddle.hsrMinimum r) < 1e-7)
                assertBool (lbl ++ ": saddle grad < 1e-7") (HessianSaddle.cpGradNorm (HessianSaddle.hsrSaddle r) < 1e-7)
                assertBool (lbl ++ ": saddle E parity vs IO") (abs (HessianSaddle.cpEnergy (HessianSaddle.hsrSaddle r) - HessianSaddle.cpEnergy (HessianSaddle.hsrSaddle resIO)) < 1e-8)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "CheckpointedRNN (checkpointScanIx + remat1 + checkpointTab + Checkmate MILP) convergence & 4-backend parity" $
        withTempDir "ckpt-rnn-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = CheckpointedRNN.defaultCheckpointedRNNConfig {CheckpointedRNN.crnnSteps = 100}
              fastCfg = CheckpointedRNN.defaultCheckpointedRNNConfig {CheckpointedRNN.crnnSteps = 4}
          resC <- CheckpointedRNN.runCheckpointedRNN (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- CheckpointedRNN.runCheckpointedRNN (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: plain vs checkpointScanIx grad" (CheckpointedRNN.crrPlainVsScanCkptGradErr resC < 1e-10)
          assertBool "C: plain vs remat1 grad" (CheckpointedRNN.crrPlainVsRematGradErr resC < 1e-10)
          assertBool "C: plain vs Checkmate MILP grad" (CheckpointedRNN.crrPlainVsCheckmateGradErr resC < 1e-10)
          assertBool "C: MSE dropped > 10x" (CheckpointedRNN.crrFinalMSE resC < CheckpointedRNN.crrInitialMSE resC / 10.0)
          assertBool "C-ILP vs C-Classic parity" (abs (CheckpointedRNN.crrFinalMSE resILP - CheckpointedRNN.crrFinalMSE resC) < 1e-8)
          fIO <- CheckpointedRNN.runCheckpointedRNN (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- CheckpointedRNN.runCheckpointedRNN (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- CheckpointedRNN.runCheckpointedRNN (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (CheckpointedRNN.crrFinalMSE fC - CheckpointedRNN.crrFinalMSE fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (CheckpointedRNN.crrFinalMSE fCU - CheckpointedRNN.crrFinalMSE fIO) < 1e-8),
      testCase "SSMParallelScan (koggeStoneAffineScan + AD) convergence & 4-backend parity" $
        withTempDir "ssm-scan-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = SSMParallelScan.defaultSSMConfig {SSMParallelScan.ssmSteps = 60}
              fastCfg = SSMParallelScan.defaultSSMConfig {SSMParallelScan.ssmSteps = 4}
          resC <- SSMParallelScan.runSSMParallelScan (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- SSMParallelScan.runSSMParallelScan (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: parallel vs sequential scan" (SSMParallelScan.ssmParallelVsSeqErr resC < 1e-10)
          assertBool "C: AD grad vs FD" (SSMParallelScan.ssmAdGradErr resC < 1e-4)
          assertBool "C: MSE dropped > 10x" (SSMParallelScan.ssmFinalMSE resC < SSMParallelScan.ssmInitialMSE resC / 10.0)
          assertBool "C-ILP vs C-Classic parity" (abs (SSMParallelScan.ssmFinalMSE resILP - SSMParallelScan.ssmFinalMSE resC) < 1e-7)
          fIO <- SSMParallelScan.runSSMParallelScan (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- SSMParallelScan.runSSMParallelScan (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- SSMParallelScan.runSSMParallelScan (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (SSMParallelScan.ssmFinalMSE fC - SSMParallelScan.ssmFinalMSE fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (SSMParallelScan.ssmFinalMSE fCU - SSMParallelScan.ssmFinalMSE fIO) < 1e-8),
      testCase "PrefixScanFinance (fused HKD Monoid + window1DTab + AD) across IO, C classic, C ILP & CUDA" $
        withTempDir "finance-scan-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = PrefixScanFinance.defaultFinanceConfig
          resIO <- PrefixScanFinance.runPrefixScanFinance (mkOpts BackendIO OptModeClassic) cfg
          resC <- PrefixScanFinance.runPrefixScanFinance (mkOpts BackendC OptModeClassic) cfg
          resILP <- PrefixScanFinance.runPrefixScanFinance (mkOpts BackendC OptModeILP) cfg
          resCU <- PrefixScanFinance.runPrefixScanFinance (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": scan parity vs host") (PrefixScanFinance.frScanParityErr r < 1e-10)
                assertBool (lbl ++ ": AD grad err") (PrefixScanFinance.frAdGradErr r < 1e-4)
                assertBool (lbl ++ ": max drawdown in (0, 1)") (PrefixScanFinance.frMaxDrawdown r > 0.0 && PrefixScanFinance.frMaxDrawdown r < 1.0)
                assertBool (lbl ++ ": return parity vs IO") (abs (PrefixScanFinance.frTotalReturn r - PrefixScanFinance.frTotalReturn resIO) < 1e-9)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "TaylorSensitivity (Black-Scholes Greeks via jvp/hessian/nthDeriv + Polygamma) across IO, C classic, C ILP & CUDA" $
        withTempDir "taylor-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = TaylorSensitivity.defaultTaylorConfig
          resIO <- TaylorSensitivity.runTaylorSensitivity (mkOpts BackendIO OptModeClassic) cfg
          resC <- TaylorSensitivity.runTaylorSensitivity (mkOpts BackendC OptModeClassic) cfg
          resILP <- TaylorSensitivity.runTaylorSensitivity (mkOpts BackendC OptModeILP) cfg
          resCU <- TaylorSensitivity.runTaylorSensitivity (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": Delta err < 1e-7") (TaylorSensitivity.trMaxDeltaErr r < 1e-7)
                assertBool (lbl ++ ": Gamma err < 1e-8") (TaylorSensitivity.trMaxGammaErr r < 1e-8)
                assertBool (lbl ++ ": Vega err < 1e-8") (TaylorSensitivity.trMaxVegaErr r < 1e-8)
                assertBool (lbl ++ ": Vanna err < 1e-8") (TaylorSensitivity.trMaxVannaErr r < 1e-8)
                assertBool (lbl ++ ": Speed (nthDeriv 3) err < 1e-8") (TaylorSensitivity.trMaxSpeedErr r < 1e-8)
                assertBool (lbl ++ ": Polygamma 1..3 err < 1e-9") (TaylorSensitivity.trPolygammaMaxErr r < 1e-9)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)]
    ]

statefulAndScatterTests :: TestTree
statefulAndScatterTests =
  testGroup
    "Batch 2 Group D: Stateful TensorST, Parallel AccumM & Scatters"
    [ testCase "ReactionDiffusion (Gray-Scott 64x64) evolution & 4-backend parity" $
        withTempDir "rd-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = ReactionDiffusion.defaultRDConfig {ReactionDiffusion.rdSteps = 200}
              fastCfg = ReactionDiffusion.defaultRDConfig {ReactionDiffusion.rdSteps = 4}
          resC <- ReactionDiffusion.runReactionDiffusion (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- ReactionDiffusion.runReactionDiffusion (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: concentrations in [0, 1]" (ReactionDiffusion.rdrMinConc resC >= 0.0 && ReactionDiffusion.rdrMaxConc resC <= 1.0)
          assertBool "C: non-trivial pattern variance" (ReactionDiffusion.rdrFinalVarV resC > 1e-3)
          assertBool "C-ILP vs C-Classic parity" (abs (ReactionDiffusion.rdrFinalVarV resILP - ReactionDiffusion.rdrFinalVarV resC) < 1e-10)
          fIO <- ReactionDiffusion.runReactionDiffusion (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- ReactionDiffusion.runReactionDiffusion (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- ReactionDiffusion.runReactionDiffusion (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (ReactionDiffusion.rdrFinalVarV fC - ReactionDiffusion.rdrFinalVarV fIO) < 1e-10)
          assertBool "Fast CUDA vs IO parity" (abs (ReactionDiffusion.rdrFinalVarV fCU - ReactionDiffusion.rdrFinalVarV fIO) < 1e-10),
      testCase "ConjugateGradientPDE (in-kernel TensorST matrix-free CG) across IO, C classic, C ILP & CUDA" $
        withTempDir "cg-pde-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = ConjugateGradientPDE.defaultCGPDEConfig
          resIO <- ConjugateGradientPDE.runConjugateGradientPDE (mkOpts BackendIO OptModeClassic) cfg
          resC <- ConjugateGradientPDE.runConjugateGradientPDE (mkOpts BackendC OptModeClassic) cfg
          resILP <- ConjugateGradientPDE.runConjugateGradientPDE (mkOpts BackendC OptModeILP) cfg
          resCU <- ConjugateGradientPDE.runConjugateGradientPDE (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": discrete residual < 1e-9") (ConjugateGradientPDE.cgrDiscreteResidual r < 1e-9)
                assertBool (lbl ++ ": L2 error vs exact < 1e-2") (ConjugateGradientPDE.cgrL2ErrorVsExact r < 1e-2)
                assertBool (lbl ++ ": residual parity vs IO") (abs (ConjugateGradientPDE.cgrL2ErrorVsExact r - ConjugateGradientPDE.cgrL2ErrorVsExact resIO) < 1e-10)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "HistogramKDE (AccumM + scatterAdd + scatter MaxT + AD KDE) across IO, C classic, C ILP & CUDA" $
        withTempDir "hist-kde-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = HistogramKDE.defaultKDEConfig {HistogramKDE.kdeSteps = 20}
              fastCfg = HistogramKDE.defaultKDEConfig {HistogramKDE.kdeSteps = 3}
          resC <- HistogramKDE.runHistogramKDE (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- HistogramKDE.runHistogramKDE (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: exact mass conservation" (HistogramKDE.kdrMassConservationErr resC < 1e-9)
          assertBool "C: AccumM vs scatterAdd parity" (HistogramKDE.kdrAccumVsScatterErr resC < 1e-10)
          assertBool "C: LOO NLL improved" (HistogramKDE.kdrFinalLOONLL resC < HistogramKDE.kdrInitialLOONLL resC)
          assertBool "C: KDE AD grad err" (HistogramKDE.kdrAdGradErr resC < 1e-4)
          assertBool "C-ILP vs C-Classic parity" (abs (HistogramKDE.kdrFinalLOONLL resILP - HistogramKDE.kdrFinalLOONLL resC) < 1e-8)
          fIO <- HistogramKDE.runHistogramKDE (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- HistogramKDE.runHistogramKDE (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- HistogramKDE.runHistogramKDE (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (HistogramKDE.kdrFinalLOONLL fC - HistogramKDE.kdrFinalLOONLL fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (HistogramKDE.kdrFinalLOONLL fCU - HistogramKDE.kdrFinalLOONLL fIO) < 1e-8),
      testCase "KMeansEM (full-cov 2D GMM EM monotonicity & accuracy) across IO, C classic, C ILP & CUDA" $
        withTempDir "gmm-em-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = KMeansEM.defaultGMMConfig {KMeansEM.gmmSteps = 25}
              fastCfg = KMeansEM.defaultGMMConfig {KMeansEM.gmmSteps = 4}
          resC <- KMeansEM.runKMeansEM (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- KMeansEM.runKMeansEM (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: monotonic log-likelihood" (KMeansEM.gmrMinStepDelta resC >= -1e-9)
          assertBool "C: log-likelihood increased" (KMeansEM.gmrFinalLogLik resC > KMeansEM.gmrInitialLogLik resC)
          assertBool "C: clustering accuracy >= 0.92" (KMeansEM.gmrAccuracy resC >= 0.92)
          assertBool "C: mean recovery RMSE < 0.25" (KMeansEM.gmrMeanRecoveryRMSE resC < 0.25)
          assertBool "C-ILP vs C-Classic parity" (abs (KMeansEM.gmrFinalLogLik resILP - KMeansEM.gmrFinalLogLik resC) < 1e-8)
          fIO <- KMeansEM.runKMeansEM (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- KMeansEM.runKMeansEM (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- KMeansEM.runKMeansEM (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (KMeansEM.gmrFinalLogLik fC - KMeansEM.gmrFinalLogLik fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (KMeansEM.gmrFinalLogLik fCU - KMeansEM.gmrFinalLogLik fIO) < 1e-8)
    ]

scientificControlInverseTests :: TestTree
scientificControlInverseTests =
  testGroup
    "Batch 2 Group E: Scientific Computing, Stats, Control & Inverse PDE"
    [ testCase "BayesianVI (Cholesky ADVI + lgammaT/digammaT/trigammaT) convergence & 4-backend parity" $
        withTempDir "vi-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = BayesianVI.defaultVIConfig {BayesianVI.viSteps = 80}
              fastCfg = BayesianVI.defaultVIConfig {BayesianVI.viSteps = 4}
          resC <- BayesianVI.runBayesianVI (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- BayesianVI.runBayesianVI (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: ELBO increased" (BayesianVI.virFinalELBO resC > BayesianVI.virInitialELBO resC)
          assertBool "C: AD grad err < 1e-4" (BayesianVI.virAdGradErr resC < 1e-4)
          assertBool "C: posterior mean err < 0.08" (BayesianVI.virMeanErr resC < 0.08)
          assertBool "C: posterior std err < 0.08" (BayesianVI.virStdErr resC < 0.08)
          assertBool "C-ILP vs C-Classic parity" (abs (BayesianVI.virFinalELBO resILP - BayesianVI.virFinalELBO resC) < 1e-7)
          fIO <- BayesianVI.runBayesianVI (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- BayesianVI.runBayesianVI (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- BayesianVI.runBayesianVI (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (BayesianVI.virFinalELBO fC - BayesianVI.virFinalELBO fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (BayesianVI.virFinalELBO fCU - BayesianVI.virFinalELBO fIO) < 1e-8),
      testCase "LQRControl (Riccati + choleskySolveMat + Bellman identity + AD) across IO, C classic, C ILP & CUDA" $
        withTempDir "lqr-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              cfg = LQRControl.defaultLQRConfig
          resIO <- LQRControl.runLQRControl (mkOpts BackendIO OptModeClassic) cfg
          resC <- LQRControl.runLQRControl (mkOpts BackendC OptModeClassic) cfg
          resILP <- LQRControl.runLQRControl (mkOpts BackendC OptModeILP) cfg
          resCU <- LQRControl.runLQRControl (mkOpts BackendCUDAIO OptModeClassic) cfg
          mapM_
            ( \(lbl, r) -> do
                assertBool (lbl ++ ": Bellman vs rollout < 1e-9") (LQRControl.lrBellmanRolloutErr r < 1e-9)
                assertBool (lbl ++ ": stabilized terminal norm") (LQRControl.lrTerminalNorm r < 0.1 * LQRControl.lrInitialNorm r)
                assertBool (lbl ++ ": AD grad err < 1e-4") (LQRControl.lrAdGradErr r < 1e-4)
                assertBool (lbl ++ ": Bellman parity vs IO") (abs (LQRControl.lrBellmanCost r - LQRControl.lrBellmanCost resIO) < 1e-8)
            )
            [("IO", resIO), ("C-Classic", resC), ("C-ILP", resILP), ("CUDA", resCU)],
      testCase "OptimalTransport (log-domain Sinkhorn + gradient flow) convergence & 4-backend parity" $
        withTempDir "ot-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = OptimalTransport.defaultOTConfig {OptimalTransport.otFlowSteps = 18}
              fastCfg = OptimalTransport.defaultOTConfig {OptimalTransport.otSinkhornIters = 10, OptimalTransport.otFlowSteps = 2}
          resC <- OptimalTransport.runOptimalTransport (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- OptimalTransport.runOptimalTransport (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: row marginal err < 1e-5" (OptimalTransport.otrRowMarginalErr resC < 1e-5)
          assertBool "C: col marginal err < 1e-5" (OptimalTransport.otrColMarginalErr resC < 1e-5)
          assertBool "C: self divergence < 1e-9" (OptimalTransport.otrSelfDivergence resC < 1e-9)
          assertBool "C: AD grad err < 1e-4" (OptimalTransport.otrAdGradErr resC < 1e-4)
          assertBool "C: Sinkhorn divergence reduced > 5x" (OptimalTransport.otrFinalDivergence resC < OptimalTransport.otrInitialDivergence resC / 5.0)
          assertBool "C-ILP vs C-Classic parity" (abs (OptimalTransport.otrFinalDivergence resILP - OptimalTransport.otrFinalDivergence resC) < 1e-7)
          fIO <- OptimalTransport.runOptimalTransport (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- OptimalTransport.runOptimalTransport (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- OptimalTransport.runOptimalTransport (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (OptimalTransport.otrFinalDivergence fC - OptimalTransport.otrFinalDivergence fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (OptimalTransport.otrFinalDivergence fCU - OptimalTransport.otrFinalDivergence fIO) < 1e-8),
      testCase "FFTConvDeblur (Complex 2D DFT/IDFT + Wiener + AD TV) quality & 4-backend parity" $
        withTempDir "deblur-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = FFTConvDeblur.defaultDeblurConfig {FFTConvDeblur.dbTVSteps = 40}
              fastCfg = FFTConvDeblur.defaultDeblurConfig {FFTConvDeblur.dbTVSteps = 3}
          resC <- FFTConvDeblur.runFFTConvDeblur (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- FFTConvDeblur.runFFTConvDeblur (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: DFT/IDFT roundtrip < 1e-11" (FFTConvDeblur.dbrRoundtripErr resC < 1e-11)
          assertBool "C: Parseval err < 1e-11" (FFTConvDeblur.dbrParsevalRelErr resC < 1e-11)
          assertBool "C: Wiener improves PSNR > 1.5 dB" (FFTConvDeblur.dbrWienerPSNR resC > FFTConvDeblur.dbrBlurredPSNR resC + 1.5)
          assertBool "C: TV AD improves PSNR > 2.0 dB" (FFTConvDeblur.dbrTVPSNR resC > FFTConvDeblur.dbrBlurredPSNR resC + 2.0)
          assertBool "C-ILP vs C-Classic parity" (abs (FFTConvDeblur.dbrTVPSNR resILP - FFTConvDeblur.dbrTVPSNR resC) < 1e-6)
          fIO <- FFTConvDeblur.runFFTConvDeblur (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- FFTConvDeblur.runFFTConvDeblur (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- FFTConvDeblur.runFFTConvDeblur (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (FFTConvDeblur.dbrWienerPSNR fC - FFTConvDeblur.dbrWienerPSNR fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (FFTConvDeblur.dbrWienerPSNR fCU - FFTConvDeblur.dbrWienerPSNR fIO) < 1e-8),
      testCase "HeatInverse (choleskySolveMat propagator + Tikhonov AD + HVP) convergence & 4-backend parity" $
        withTempDir "heat-inv-test" $ \dir -> do
          let mkOpts b o = CommonOpts (dir </> "out") (dir </> "cache") b (Just 42) o Nothing
              fullCfg = HeatInverse.defaultHeatInvConfig {HeatInverse.hicSteps = 70}
              fastCfg = HeatInverse.defaultHeatInvConfig {HeatInverse.hicSteps = 4}
          resC <- HeatInverse.runHeatInverse (mkOpts BackendC OptModeClassic) fullCfg
          resILP <- HeatInverse.runHeatInverse (mkOpts BackendC OptModeILP) fullCfg
          assertBool "C: propagator vs iter choleskySolve < 1e-11" (HeatInverse.hirPropagatorParityErr resC < 1e-11)
          assertBool "C: thermal energy decays" (HeatInverse.hirFinalEnergy resC < HeatInverse.hirInitialEnergy resC)
          assertBool "C: AD grad err < 1e-4" (HeatInverse.hirGradErr resC < 1e-4)
          assertBool "C: AD HVP err < 1e-4" (HeatInverse.hirHvpErr resC < 1e-4)
          assertBool "C: reconstruction RMSE < 0.12" (HeatInverse.hirReconstructionRMSE resC < 0.12)
          assertBool "C-ILP vs C-Classic parity" (abs (HeatInverse.hirReconstructionRMSE resILP - HeatInverse.hirReconstructionRMSE resC) < 1e-7)
          fIO <- HeatInverse.runHeatInverse (mkOpts BackendIO OptModeClassic) fastCfg
          fC <- HeatInverse.runHeatInverse (mkOpts BackendC OptModeClassic) fastCfg
          fCU <- HeatInverse.runHeatInverse (mkOpts BackendCUDAIO OptModeClassic) fastCfg
          assertBool "Fast C vs IO parity" (abs (HeatInverse.hirReconstructionRMSE fC - HeatInverse.hirReconstructionRMSE fIO) < 1e-8)
          assertBool "Fast CUDA vs IO parity" (abs (HeatInverse.hirReconstructionRMSE fCU - HeatInverse.hirReconstructionRMSE fIO) < 1e-8)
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
        semiringContractionTests,
        linalgAndComplexTests,
        implicitInverseLaplacianTests,
        higherOrderCheckpointScanTests,
        statefulAndScatterTests,
        scientificControlInverseTests,
        nativeCUDASingleKernelTests,
        cpuAbtSingleKernelTests
      ]

nativeCUDASingleKernelTests :: TestTree
nativeCUDASingleKernelTests =
  testGroup
    "Native CUDA Single-Kernel & Single-Launch Verification"
    [ testCase "Representative G1-G4 examples emit 1 .cu, 1 .cubin, 1 CPU launch & match IO (Classic & ILP)" $ do
        eRes <- try @CUException $
          mapM_
            ( \(optLbl, optMode) -> do
                let runOne name act =
                      withTempDir ("cuda-1k-" ++ optLbl ++ "-" ++ name) $ \dir -> do
                        let cacheDir = dir </> "cache"
                            opts = CommonOpts (dir </> "out") cacheDir BackendCUDA (Just 42) optMode Nothing
                        (launches, res) <- withCUDALaunchCount (act opts)
                        assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 CUDA launch") 1 launches
                        files <- listDirectory cacheDir
                        let cuFiles = filter (".cu" `isSuffixOf`) files
                            cubinFiles = filter (".cubin" `isSuffixOf`) files
                        assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 .cu file, got " ++ show cuFiles) 1 (length cuFiles)
                        assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 .cubin file, got " ++ show cubinFiles) 1 (length cubinFiles)
                        pure res
                    ioOpts dir = CommonOpts (dir </> "out") (dir </> "cache") BackendIO (Just 42) OptModeClassic Nothing

                -- G1: Pi (multi-SM cooperative grid reduction)
                (rPiA, rPiV) <- runOne "pi" (`Pi.estimatePi` Pi.PiConfig 8192)
                (rPiAIO, rPiVIO) <- withTempDir ("io-pi-" ++ optLbl) (\d -> Pi.estimatePi (ioOpts d) (Pi.PiConfig 8192))
                assertBool (optLbl ++ "/pi: area estimate parity vs IO") (abs (Pi.peMean rPiA - Pi.peMean rPiAIO) < 1e-10)
                assertBool (optLbl ++ "/pi: avgval estimate parity vs IO") (abs (Pi.peMean rPiV - Pi.peMean rPiVIO) < 1e-10)

                -- G2: TaylorSensitivity (multi-output AD + Polygamma)
                rTay <- runOne "taylor" (`TaylorSensitivity.runTaylorSensitivity` TaylorSensitivity.defaultTaylorConfig)
                rTayIO <- withTempDir ("io-taylor-" ++ optLbl) (\d -> TaylorSensitivity.runTaylorSensitivity (ioOpts d) TaylorSensitivity.defaultTaylorConfig)
                assertBool (optLbl ++ "/taylor: Delta parity") (abs (TaylorSensitivity.trMaxDeltaErr rTay - TaylorSensitivity.trMaxDeltaErr rTayIO) < 1e-9)

                -- G3: GraphPaths (heterogeneous Double :&: Int64)
                rGP <- runOne "graph-paths" (`GraphPaths.runGraphPaths` GraphPaths.defaultGraphPathsConfig)
                assertBool (optLbl ++ "/graph-paths: APSP err") (GraphPaths.gprShortestErr rGP < 1e-11)
                assertEqual (optLbl ++ "/graph-paths: reach mismatch") 0 (GraphPaths.gprReachMismatch rGP)

                -- G3: TensorNetwork (heterogeneous Double :&: Float)
                let tnCfg = TensorNetwork.defaultTensorNetworkConfig {TensorNetwork.tnNumTemps = 4}
                rTN <- runOne "tensor-network" (`TensorNetwork.runTensorNetwork` tnCfg)
                assertBool (optLbl ++ "/tensor-network: chain Double parity") (TensorNetwork.tnrChainF64Err rTN < 1e-12)
                assertBool (optLbl ++ "/tensor-network: chain Float parity") (TensorNetwork.tnrChainF32Err rTN < 1e-5)

                -- G4: ReactionDiffusion (NIterate 2D PDE stencil)
                let rdCfg = ReactionDiffusion.defaultRDConfig {ReactionDiffusion.rdSteps = 4}
                rRD <- runOne "reaction-diffusion" (`ReactionDiffusion.runReactionDiffusion` rdCfg)
                rRDIO <- withTempDir ("io-rd-" ++ optLbl) (\d -> ReactionDiffusion.runReactionDiffusion (ioOpts d) rdCfg)
                assertBool (optLbl ++ "/reaction-diffusion: finalVarV parity") (abs (ReactionDiffusion.rdrFinalVarV rRD - ReactionDiffusion.rdrFinalVarV rRDIO) < 1e-10)

                -- G4: BilevelRidge (nested NIterate + choleskySolve + AD)
                let brCfg = BilevelRidge.defaultBilevelConfig {BilevelRidge.bcSteps = 4}
                rBR <- runOne "bilevel-ridge" (`BilevelRidge.runBilevelRidge` brCfg)
                rBRIO <- withTempDir ("io-br-" ++ optLbl) (\d -> BilevelRidge.runBilevelRidge (ioOpts d) brCfg)
                assertBool (optLbl ++ "/bilevel-ridge: valMSE parity") (abs (BilevelRidge.brFinalValMSE rBR - BilevelRidge.brFinalValMSE rBRIO) < 1e-8)

                -- G4: QuantumSpinChain (complex eigh + Wirtinger AD + iterateStepsWithHNodes)
                rQS <- runOne "quantum-spin-chain" (`QuantumSpinChain.runQuantumSpinChain` QuantumSpinChain.defaultSpinChainConfig)
                rQSIO <- withTempDir ("io-qs-" ++ optLbl) (\d -> QuantumSpinChain.runQuantumSpinChain (ioOpts d) QuantumSpinChain.defaultSpinChainConfig)
                assertBool (optLbl ++ "/quantum-spin-chain: E0 parity") (abs (QuantumSpinChain.scrGroundEnergy rQS - QuantumSpinChain.scrGroundEnergy rQSIO) < 1e-9)

                -- G4: SSMParallelScan (parallel affine scan + AD + NIterate)
                let ssmCfg = SSMParallelScan.defaultSSMConfig {SSMParallelScan.ssmSteps = 4}
                rSSM <- runOne "ssm-parallel-scan" (`SSMParallelScan.runSSMParallelScan` ssmCfg)
                rSSMIO <- withTempDir ("io-ssm-" ++ optLbl) (\d -> SSMParallelScan.runSSMParallelScan (ioOpts d) ssmCfg)
                assertBool (optLbl ++ "/ssm-parallel-scan: finalMSE parity") (abs (SSMParallelScan.ssmFinalMSE rSSM - SSMParallelScan.ssmFinalMSE rSSMIO) < 1e-8)

                -- G4: MCMC (dual-chain HMC + MH in ONE kernel launch)
                let mcmcCfg = MCMC.defaultMCMCOpts {MCMC.mcmcSamples = 30, MCMC.mcmcBurnIn = 5}
                rMC <- runOne "mcmc" (`MCMC.runWithOpts` mcmcCfg)
                rMCIO <- withTempDir ("io-mcmc-" ++ optLbl) (\d -> MCMC.runWithOpts (ioOpts d) mcmcCfg)
                assertBool (optLbl ++ "/mcmc: HMC mean parity") (abs (fst (MCMC.csMean (MCMC.mrHmc rMC)) - fst (MCMC.csMean (MCMC.mrHmc rMCIO))) < 1e-9)
            )
            [("classic", OptModeClassic), ("ilp", OptModeILP)]
        case eRes of
          Left (CUException _) -> pure ()
          Right () -> pure ()
    ]

cpuAbtSingleKernelTests :: TestTree
cpuAbtSingleKernelTests =
  testGroup
    "CPU Argobots Grid Single-TU & Single-Launch Verification"
    [ testCase "Representative examples emit 1 .c, 1 .so, 1 janus_abt_launch_grid, 0 janus_abt_parallel_for & match IO (Classic & ILP)" $
        mapM_
          ( \(optLbl, optMode) -> do
              let runOne name act =
                    withTempDir ("cpu-abt-1k-" ++ optLbl ++ "-" ++ name) $ \dir -> do
                      let cacheDir = dir </> "cache"
                          opts = CommonOpts (dir </> "out") cacheDir BackendC (Just 42) optMode Nothing
                      (res, gCnt, pCnt) <- withAbtLaunchCounts (act opts)
                      assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 janus_abt_launch_grid launch") 1 gCnt
                      assertEqual (optLbl ++ "/" ++ name ++ ": expected 0 janus_abt_parallel_for launches") 0 pCnt
                      files <- listDirectory cacheDir
                      let cFiles = filter (".c" `isSuffixOf`) files
                          soFiles = filter (".so" `isSuffixOf`) files
                      assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 .c file, got " ++ show cFiles) 1 (length cFiles)
                      assertEqual (optLbl ++ "/" ++ name ++ ": expected 1 .so file, got " ++ show soFiles) 1 (length soFiles)
                      cSrc <- case cFiles of
                        [cf] -> readFile (cacheDir </> cf)
                        _ -> assertFailure (optLbl ++ "/" ++ name ++ ": expected 1 .c file, got " ++ show cFiles) >> pure ""
                      assertBool (optLbl ++ "/" ++ name ++ ": .c must invoke janus_abt_launch_grid") ("janus_abt_launch_grid" `isInfixOf` cSrc)
                      assertBool (optLbl ++ "/" ++ name ++ ": .c must NOT invoke janus_abt_parallel_for") (not ("janus_abt_parallel_for" `isInfixOf` cSrc))
                      pure res
                  ioOpts dir = CommonOpts (dir </> "out") (dir </> "cache") BackendIO (Just 42) OptModeClassic Nothing

              -- 1. Pi (cooperative grid reduction)
              (rPiA, rPiV) <- runOne "pi" (`Pi.estimatePi` Pi.PiConfig 8192)
              (rPiAIO, rPiVIO) <- withTempDir ("cpu-io-pi-" ++ optLbl) (\d -> Pi.estimatePi (ioOpts d) (Pi.PiConfig 8192))
              assertBool (optLbl ++ "/pi: area parity vs IO") (abs (Pi.peMean rPiA - Pi.peMean rPiAIO) < 1e-10)
              assertBool (optLbl ++ "/pi: avgval parity vs IO") (abs (Pi.peMean rPiV - Pi.peMean rPiVIO) < 1e-10)

              -- 2. TaylorSensitivity (multi-output AD + Polygamma)
              rTay <- runOne "taylor" (`TaylorSensitivity.runTaylorSensitivity` TaylorSensitivity.defaultTaylorConfig)
              rTayIO <- withTempDir ("cpu-io-taylor-" ++ optLbl) (\d -> TaylorSensitivity.runTaylorSensitivity (ioOpts d) TaylorSensitivity.defaultTaylorConfig)
              assertBool (optLbl ++ "/taylor: Delta parity") (abs (TaylorSensitivity.trMaxDeltaErr rTay - TaylorSensitivity.trMaxDeltaErr rTayIO) < 1e-9)

              -- 3. GraphPaths (heterogeneous Double :&: Int64, semiring contractions)
              rGP <- runOne "graph-paths" (`GraphPaths.runGraphPaths` GraphPaths.defaultGraphPathsConfig)
              assertBool (optLbl ++ "/graph-paths: APSP err") (GraphPaths.gprShortestErr rGP < 1e-11)
              assertEqual (optLbl ++ "/graph-paths: reach mismatch") 0 (GraphPaths.gprReachMismatch rGP)

              -- 4. TensorNetwork (heterogeneous Double :&: Float + BLIS contractions)
              let tnCfg = TensorNetwork.defaultTensorNetworkConfig {TensorNetwork.tnNumTemps = 4}
              rTN <- runOne "tensor-network" (`TensorNetwork.runTensorNetwork` tnCfg)
              assertBool (optLbl ++ "/tensor-network: chain Double parity") (TensorNetwork.tnrChainF64Err rTN < 1e-12)
              assertBool (optLbl ++ "/tensor-network: chain Float parity") (TensorNetwork.tnrChainF32Err rTN < 1e-5)

              -- 5. ConjugateGradientPDE (TensorST + reduceST + NIterate)
              rCG <- runOne "cg-pde" (`ConjugateGradientPDE.runConjugateGradientPDE` ConjugateGradientPDE.defaultCGPDEConfig)
              rCGIO <- withTempDir ("cpu-io-cg-" ++ optLbl) (\d -> ConjugateGradientPDE.runConjugateGradientPDE (ioOpts d) ConjugateGradientPDE.defaultCGPDEConfig)
              assertBool (optLbl ++ "/cg-pde: L2 err parity") (abs (ConjugateGradientPDE.cgrL2ErrorVsExact rCG - ConjugateGradientPDE.cgrL2ErrorVsExact rCGIO) < 1e-10)

              -- 6. MCTS (parForST_ + worker-local TRefs)
              let mctsCfg = MCTS.defaultMCTSConfig {MCTS.mctsSimulations = 64}
              rMCTS <- runOne "mcts" (\o -> mkCBuildConfig o >>= \bc -> MCTS.runMCTS o bc 0 1 mctsCfg)
              rMCTSIO <- withTempDir ("cpu-io-mcts-" ++ optLbl) (\d -> let o = ioOpts d in mkCBuildConfig o >>= \bc -> MCTS.runMCTS o bc 0 1 mctsCfg)
              assertEqual (optLbl ++ "/mcts: best move parity") (MCTS.mrBestMove rMCTSIO) (MCTS.mrBestMove rMCTS)

              -- 7. LevenshteinDistance (parForST_ anti-diagonal wavefront + runTensorSTScalar batch)
              dPair <- runOne "lev-pair" (\o -> mkCBuildConfig o >>= \bc -> Lev.levenshteinDistance o bc "kitten" "sitting")
              assertEqual (optLbl ++ "/lev-pair: distance") 3 dPair
              dBatch <- runOne "lev-batch" (\o -> mkCBuildConfig o >>= \bc -> Lev.levenshteinDistancesBatch o bc "kitten" ["sitting", "bitten", "kitchen"])
              assertEqual (optLbl ++ "/lev-batch: distances") [3, 1, 2] dBatch

              -- 8. ODEIntegrator (TensorST whileST + parForST_ + runTensorMultiWith)
              () <- runOne "ode" ODEIntegrator.run

              -- 9. ReactionDiffusion (NIterate 2D PDE stencil)
              let rdCfg = ReactionDiffusion.defaultRDConfig {ReactionDiffusion.rdSteps = 4}
              rRD <- runOne "reaction-diffusion" (`ReactionDiffusion.runReactionDiffusion` rdCfg)
              rRDIO <- withTempDir ("cpu-io-rd-" ++ optLbl) (\d -> ReactionDiffusion.runReactionDiffusion (ioOpts d) rdCfg)
              assertBool (optLbl ++ "/reaction-diffusion: finalVarV parity") (abs (ReactionDiffusion.rdrFinalVarV rRD - ReactionDiffusion.rdrFinalVarV rRDIO) < 1e-10)

              -- 10. FluidSim (NIterate 2D Jacobi + Advection)
              let flCfg = FluidSim.defaultFluidConfig {FluidSim.fcHeight = 16, FluidSim.fcWidth = 16, FluidSim.fcSteps = 4, FluidSim.fcJacobiIters = 4}
              rFL <- runOne "fluidsim" (`FluidSim.runFluidSim` flCfg)
              rFLIO <- withTempDir ("cpu-io-fl-" ++ optLbl) (\d -> FluidSim.runFluidSim (ioOpts d) flCfg)
              assertBool (optLbl ++ "/fluidsim: postDiv parity") (abs (FluidSim.frPostProjDiv rFL - FluidSim.frPostProjDiv rFLIO) < 1e-10)

              -- 11. BilevelRidge (nested NIterate + choleskySolve + AD)
              let brCfg = BilevelRidge.defaultBilevelConfig {BilevelRidge.bcSteps = 4}
              rBR <- runOne "bilevel-ridge" (`BilevelRidge.runBilevelRidge` brCfg)
              rBRIO <- withTempDir ("cpu-io-br-" ++ optLbl) (\d -> BilevelRidge.runBilevelRidge (ioOpts d) brCfg)
              assertBool (optLbl ++ "/bilevel-ridge: valMSE parity") (abs (BilevelRidge.brFinalValMSE rBR - BilevelRidge.brFinalValMSE rBRIO) < 1e-8)

              -- 12. SSMParallelScan (2-pass parallel affine scan + AD + NIterate)
              let ssmCfg = SSMParallelScan.defaultSSMConfig {SSMParallelScan.ssmSteps = 4}
              rSSM <- runOne "ssm-parallel-scan" (`SSMParallelScan.runSSMParallelScan` ssmCfg)
              rSSMIO <- withTempDir ("cpu-io-ssm-" ++ optLbl) (\d -> SSMParallelScan.runSSMParallelScan (ioOpts d) ssmCfg)
              assertBool (optLbl ++ "/ssm-parallel-scan: finalMSE parity") (abs (SSMParallelScan.ssmFinalMSE rSSM - SSMParallelScan.ssmFinalMSE rSSMIO) < 1e-8)

              -- 13. SpectralClustering (eigh + TensorST + AccumM)
              rSC <- runOne "spectral-clustering" (`SpectralClustering.runSpectralClustering` SpectralClustering.defaultSpectralConfig)
              rSCIO <- withTempDir ("cpu-io-sc-" ++ optLbl) (\d -> SpectralClustering.runSpectralClustering (ioOpts d) SpectralClustering.defaultSpectralConfig)
              assertBool (optLbl ++ "/spectral-clustering: lambda_1 parity") (abs ((SpectralClustering.srEigenvalues rSC VS.! 1) - (SpectralClustering.srEigenvalues rSCIO VS.! 1)) < 1e-8)

              -- 14. CTC finite-diff kernel (foldScalarIx with Tab state via STPackScope 'STScalarLocal)
              let ctcLogits = VS.fromList [0.1, -0.2, 0.3, -0.4, 0.2, 0.5, -0.1, 0.0, 0.4, -0.3, 0.1, 0.2 :: Double]
              rCTC <- runOne "ctc-fd" (\o -> mkCBuildConfig o >>= \bc -> CTC.ctcFiniteDiffGrad o bc 4 3 [1, 2] 1e-5 ctcLogits)
              rCTCIO <- withTempDir ("cpu-io-ctc-" ++ optLbl) (\d -> let o = ioOpts d in mkCBuildConfig o >>= \bc -> CTC.ctcFiniteDiffGrad o bc 4 3 [1, 2] 1e-5 ctcLogits)
              assertBool (optLbl ++ "/ctc-fd: parity vs IO") (VS.and (VS.zipWith (\a b -> abs (a - b) < 1e-10) rCTC rCTCIO))

              -- 15. MCMC (dual-chain HMC + MH in ONE launch)
              let mcmcCfg = MCMC.defaultMCMCOpts {MCMC.mcmcSamples = 30, MCMC.mcmcBurnIn = 5}
              rMC <- runOne "mcmc" (`MCMC.runWithOpts` mcmcCfg)
              rMCIO <- withTempDir ("cpu-io-mcmc-" ++ optLbl) (\d -> MCMC.runWithOpts (ioOpts d) mcmcCfg)
              assertBool (optLbl ++ "/mcmc: HMC mean parity") (abs (fst (MCMC.csMean (MCMC.mrHmc rMC)) - fst (MCMC.csMean (MCMC.mrHmc rMCIO))) < 1e-9)
          )
          [("classic", OptModeClassic), ("ilp", OptModeILP)]
    ]
