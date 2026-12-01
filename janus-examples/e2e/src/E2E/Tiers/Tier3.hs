module E2E.Tiers.Tier3
  ( tier3Checks
  , checkSeedVarForSlug
  ) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (isSuffixOf)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import E2E.Discovery (loadArtifacts)
import E2E.Parsers
  ( CsvTable(..)
  , ImageData(..)
  , StdoutData(..)
  , decodeAllImages
  , extractStdout
  , imgHeight
  , imgPixelRGB
  , imgWidth
  , svgAllPoints
  , svgPrimitiveCount
  )
import E2E.Runner
  ( runBinaryRaw
  , runExample
  , runExampleWithCustomDirs
  , withReadOnlyDir
  , withTempDir
  )
import E2E.Tiers.Tier1 (checkExitAndFinite, decodeAllCsvs, decodeAllSvgs)
import E2E.Types
  ( CheckStatus(..)
  , LoadedArtifacts(..)
  , LoadedFile(..)
  , RunResult(..)
  , TestCheck(..)
  , TestEnv
  , Tier(..)
  , allSlugs
  , assertAll
  , assertBool
  )

countSoFiles :: FilePath -> IO Int
countSoFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure 0
    else do
      entries <- listDirectory dir
      counts <- forM entries $ \e -> do
        let p = dir </> e
        isDir <- doesDirectoryExist p
        if isDir
          then countSoFiles p
          else pure (if ".so" `isSuffixOf` e then 1 else 0)
      pure (sum counts)

compareCsvsAcrossBackends :: String -> LoadedArtifacts -> LoadedArtifacts -> CheckStatus
compareCsvsAcrossBackends slug artsIo artsC =
  case (decodeAllCsvs artsIo, decodeAllCsvs artsC) of
    (Left err, _) -> Fail (slug ++ " io CSV decode error: " ++ err)
    (_, Left err) -> Fail (slug ++ " c CSV decode error: " ++ err)
    (Right csvs1, Right csvs2)
      | length csvs1 /= length csvs2 ->
          Fail (slug ++ " CSV count mismatch io vs c: " ++ show (length csvs1) ++ " vs " ++ show (length csvs2))
      | otherwise ->
          assertAll
            [ assertAll
                [ assertBool (slug ++ " CSV filename mismatch: " ++ lfRelPath lf1 ++ " vs " ++ lfRelPath lf2) (lfRelPath lf1 == lfRelPath lf2)
                , assertBool (slug ++ " CSV headers mismatch in " ++ lfRelPath lf1) (csvHeaders t1 == csvHeaders t2)
                , assertBool (slug ++ " CSV row count mismatch in " ++ lfRelPath lf1) (length (csvRows t1) == length (csvRows t2))
                , assertBool (slug ++ " CSV cell mismatch in " ++ lfRelPath lf1) (rowsMatch (csvRows t1) (csvRows t2) (csvNumRows t1) (csvNumRows t2))
                ]
            | ((lf1, t1), (lf2, t2)) <- zip csvs1 csvs2
            ]
  where
    rowsMatch r1 r2 n1 n2 =
      all and (zipWith (zipWith cellMatch) (zipWith zip r1 n1) (zipWith zip r2 n2))
    cellMatch (_, Just a) (_, Just b) = abs (a - b) / max 1.0 (abs a) < 1e-3
    cellMatch (s1, Nothing) (s2, Nothing) = s1 == s2
    cellMatch _ _ = False

compareSvgsAcrossBackends :: String -> LoadedArtifacts -> LoadedArtifacts -> CheckStatus
compareSvgsAcrossBackends slug artsIo artsC =
  case (decodeAllSvgs artsIo, decodeAllSvgs artsC) of
    (Left err, _) -> Fail (slug ++ " io SVG decode error: " ++ err)
    (_, Left err) -> Fail (slug ++ " c SVG decode error: " ++ err)
    (Right svgs1, Right svgs2)
      | length svgs1 /= length svgs2 ->
          Fail (slug ++ " SVG count mismatch io vs c: " ++ show (length svgs1) ++ " vs " ++ show (length svgs2))
      | otherwise ->
          assertAll
            [ assertAll
                [ assertBool (slug ++ " SVG filename mismatch: " ++ lfRelPath lf1 ++ " vs " ++ lfRelPath lf2) (lfRelPath lf1 == lfRelPath lf2)
                , assertBool (slug ++ " SVG primitive count mismatch in " ++ lfRelPath lf1) (svgPrimitiveCount d1 == svgPrimitiveCount d2)
                , let p1 = svgAllPoints d1
                      p2 = svgAllPoints d2
                   in assertBool
                        (slug ++ " SVG point coords mismatch in " ++ lfRelPath lf1)
                        (length p1 == length p2 && all (\((x1, y1), (x2, y2)) -> abs (x1 - x2) < 1e-2 && abs (y1 - y2) < 1e-2) (zip p1 p2))
                ]
            | ((lf1, d1), (lf2, d2)) <- zip svgs1 svgs2
            ]

compareImagesClose :: Int -> ImageData -> ImageData -> CheckStatus
compareImagesClose maxDiff img1 img2
  | imgWidth img1 /= imgWidth img2 || imgHeight img1 /= imgHeight img2 =
      Fail ("Image dimensions differ between backends: " ++ show (imgWidth img1, imgHeight img1) ++ " vs " ++ show (imgWidth img2, imgHeight img2))
  | otherwise =
      let w = imgWidth img1
          h = imgHeight img1
          maxD =
            maximum
              [ max
                  (abs (fromIntegral r1 - fromIntegral r2 :: Int))
                  (max (abs (fromIntegral g1 - fromIntegral g2 :: Int)) (abs (fromIntegral b1 - fromIntegral b2 :: Int)))
              | y <- [0 .. h - 1]
              , x <- [0 .. w - 1]
              , let (r1, g1, b1) = imgPixelRGB img1 x y
              , let (r2, g2, b2) = imgPixelRGB img2 x y
              ]
       in assertBool ("Pixel mismatch across backends: maxDiff=" ++ show maxD) (maxD <= maxDiff)

artifactSignature :: LoadedArtifacts -> [(FilePath, BS.ByteString)]
artifactSignature arts =
  [(lfRelPath lf, lfBytes lf) | lf <- laPngs arts ++ laPpms arts ++ laSvgs arts ++ laCsvs arts ++ laOthers arts]

stripSeedTokensFromStdout :: T.Text -> T.Text -> T.Text
stripSeedTokensFromStdout seedTxt =
  T.unlines . map cleanLine . T.lines
  where
    seedKey = T.pack "seed"
    cleanLine ln =
      if seedKey `T.isInfixOf` T.toLower ln
        then T.replace seedTxt T.empty ln
        else ln

checkSeedVarForSlug :: TestEnv -> String -> IO CheckStatus
checkSeedVarForSlug env slug = do
  r1 <- runExample env slug ["--seed", "12345"]
  r2 <- runExample env slug ["--seed", "99999"]
  pure $ case (r1, r2) of
    (Left err, _) -> Fail (slug ++ ": " ++ err)
    (_, Left err) -> Fail (slug ++ ": " ++ err)
    (Right (rr1, arts1), Right (rr2, arts2)) ->
      case (checkExitAndFinite rr1, checkExitAndFinite rr2) of
        (Left e, _) -> Fail (slug ++ " seed 12345: " ++ e)
        (_, Left e) -> Fail (slug ++ " seed 99999: " ++ e)
        (Right sd1, Right sd2) ->
          let c1 = stripSeedTokensFromStdout (T.pack "12345") (rrStdout rr1)
              c2 = stripSeedTokensFromStdout (T.pack "99999") (rrStdout rr2)
              n1 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd1)
              n2 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd2)
              diffOut =
                n1 /= n2
                  || T.strip c1 /= T.strip c2
                  || artifactSignature arts1 /= artifactSignature arts2
           in assertBool (slug ++ " ignored --seed (12345 and 99999 produced identical non-seed output)") diffOut

seedSensitiveCases :: [(String, [String])]
seedSensitiveCases =
  [ ("pi", [])
  , ("sierpinski", [])
  , ("rejection-sampler", [])
  , ("brownian_motion", [])
  , ("dither", [])
  , ("regression", [])
  , ("particle-swarm-optimizer", [])
  , ("sgd", [])
  , ("nn", ["--steps", "25"])
  , ("manifold-gradients", [])
  , ("bfgs", [])
  , ("mcmc", ["--samples", "400", "--burn-in", "100"])
  , ("ctc", [])
  , ("particle-filter", [])
  , ("mcts", [])
  , ("raytrace", ["--width", "16", "--height", "16", "--samples", "1"])
  , ("md", [])
  ]

ioFastSeedCases :: [(String, [String])]
ioFastSeedCases =
  [ ("pi", ["--samples", "10000"])
  , ("sierpinski", ["--steps", "300"])
  , ("rejection-sampler", ["--samples", "500"])
  , ("mcmc", ["--samples", "150", "--burn-in", "30", "--nsteps", "4"])
  , ("mcts", ["--simulations", "40"])
  , ("ctc", [])
  , ("md", ["--steps", "10"])
  ]

fastPerSlugArgs :: String -> [String]
fastPerSlugArgs "raytrace" = ["--width", "16", "--height", "16", "--samples", "1"]
fastPerSlugArgs "fluidsim" = ["--width", "16", "--height", "16", "--steps", "10", "--jacobi-iters", "20"]
fastPerSlugArgs "nn" = ["--steps", "25"]
fastPerSlugArgs "mcmc" = ["--samples", "400", "--burn-in", "100"]
fastPerSlugArgs _ = []

tier3Checks :: [TestCheck]
tier3Checks =
  [ TestCheck "T3.Backend.Det" Tier3 "0c" "Pairwise --backend io vs --backend c match (stdout, images, CSVs, SVGs, .so count) on deterministic examples" $ \env -> do
      let detCases =
            [ ("mandelbrot", [])
            , ("dither", [])
            , ("bfgs", [])
            , ("ode-integrator", [])
            , ("quaternions", [])
            , ("levenshtein-distance", [])
            , ("schrodinger", [])
            , ("ctc", [])
            , ("fluidsim", ["--width", "16", "--height", "16", "--steps", "10", "--jacobi-iters", "20"])
            ]
      statuses <- forM detCases $ \(slug, extraArgs) ->
        withTempDir ("janus-e2e-t3det-" ++ slug) $ \tmpDir -> do
          let outIo = tmpDir </> "out-io"
              outC = tmpDir </> "out-c"
              cacheIo = tmpDir </> "cache-io"
              cacheC = tmpDir </> "cache-c"
          createDirectoryIfMissing True outIo
          createDirectoryIfMissing True outC
          createDirectoryIfMissing True cacheIo
          createDirectoryIfMissing True cacheC
          rIo <- runExampleWithCustomDirs env Nothing outIo cacheIo slug (["--backend", "io", "--seed", "42"] ++ extraArgs)
          rC <- runExampleWithCustomDirs env Nothing outC cacheC slug (["--backend", "c", "--seed", "42"] ++ extraArgs)
          soIo <- countSoFiles cacheIo
          soC <- countSoFiles cacheC
          pure $ case (rIo, rC) of
            (Left err, _) -> Fail (slug ++ " io: " ++ err)
            (_, Left err) -> Fail (slug ++ " c: " ++ err)
            (Right (rrIo, artsIo), Right (rrC, artsC)) ->
              case (checkExitAndFinite rrIo, checkExitAndFinite rrC) of
                (Left e, _) -> Fail (slug ++ " io: " ++ e)
                (_, Left e) -> Fail (slug ++ " c: " ++ e)
                (Right sdIo, Right sdC) ->
                  case (decodeAllImages artsIo, decodeAllImages artsC) of
                    (Left err, _) -> Fail (slug ++ " io image decode error: " ++ err)
                    (_, Left err) -> Fail (slug ++ " c image decode error: " ++ err)
                    (Right imgs1, Right imgs2) ->
                      let hasImgs = not (null imgs1) || not (null imgs2)
                          imgCmp =
                            if hasImgs
                              then
                                assertAll
                                  [ assertBool (slug ++ " image count mismatch io vs c") (length imgs1 == length imgs2)
                                  , assertAll [compareImagesClose 2 im1 im2 | ((_, im1), (_, im2)) <- zip imgs1 imgs2]
                                  ]
                              else Pass
                          n1 = sdAllNumbers sdIo
                          n2 = sdAllNumbers sdC
                          hasNums = not (null n1) || not (null n2)
                          numCmp =
                            if not hasNums
                              then
                                if hasImgs
                                  then Pass
                                  else Fail (slug ++ " produced zero comparable images or numbers across backends")
                              else
                                if length n1 == length n2
                                  then
                                    let maxF = maximum [abs (a - b) / max 1.0 (abs a) | (a, b) <- zip n1 n2]
                                     in assertBool (slug ++ " numeric mismatch io vs c: relDiff=" ++ show maxF) (maxF < 1e-3)
                                  else Fail (slug ++ " numeric output count mismatch io vs c: " ++ show (length n1) ++ " vs " ++ show (length n2))
                          csvCmp = compareCsvsAcrossBackends slug artsIo artsC
                          svgCmp = compareSvgsAcrossBackends slug artsIo artsC
                          cacheCmp =
                            assertAll
                              [ assertBool (slug ++ " io backend unexpectedly compiled .so files: " ++ show soIo) (soIo == 0)
                              , assertBool (slug ++ " c backend produced zero .so files in cache") (soC >= 1)
                              ]
                       in assertAll [imgCmp, numCmp, csvCmp, svgCmp, cacheCmp]
      pure (assertAll statuses)
  , TestCheck "T3.Backend.Stoch" Tier3 "0c" "Pairwise --backend io vs --backend c exact stdout/artifact parity across all 14 seed-taking examples (--seed 42)" $ \env -> do
      let stochCases =
            [ ("pi", [])
            , ("sierpinski", [])
            , ("rejection-sampler", [])
            , ("brownian_motion", ["--points-1d", "200", "--grid-2d", "24"])
            , ("mcmc", [])
            , ("particle-filter", [])
            , ("raytrace", ["--width", "8", "--height", "8", "--samples", "1", "--bounces", "2", "--max-steps", "32"])
            , ("regression", [])
            , ("particle-swarm-optimizer", [])
            , ("sgd", [])
            , ("nn", ["--steps", "15"])
            , ("manifold-gradients", [])
            , ("mcts", [])
            , ("md", [])
            ]
      statuses <- forM stochCases $ \(slug, extraArgs) ->
        withTempDir ("janus-e2e-t3stoch-" ++ slug) $ \tmpDir -> do
          let outIo = tmpDir </> "out-io"
              outC = tmpDir </> "out-c"
              cacheIo = tmpDir </> "cache-io"
              cacheC = tmpDir </> "cache-c"
          createDirectoryIfMissing True outIo
          createDirectoryIfMissing True outC
          createDirectoryIfMissing True cacheIo
          createDirectoryIfMissing True cacheC
          rIo <- runExampleWithCustomDirs env Nothing outIo cacheIo slug (["--backend", "io", "--seed", "42"] ++ extraArgs)
          rC <- runExampleWithCustomDirs env Nothing outC cacheC slug (["--backend", "c", "--seed", "42"] ++ extraArgs)
          soIo <- countSoFiles cacheIo
          soC <- countSoFiles cacheC
          pure $ case (rIo, rC) of
            (Left err, _) -> Fail (slug ++ " io: " ++ err)
            (_, Left err) -> Fail (slug ++ " c: " ++ err)
            (Right (rrIo, artsIo), Right (rrC, artsC)) ->
              case (checkExitAndFinite rrIo, checkExitAndFinite rrC) of
                (Left e, _) -> Fail (slug ++ " io: " ++ e)
                (_, Left e) -> Fail (slug ++ " c: " ++ e)
                (Right _, Right _) ->
                  assertAll
                    [ assertBool (slug ++ " stdout mismatch io vs c under --seed 42") (rrStdout rrIo == rrStdout rrC)
                    , assertBool (slug ++ " artifact mismatch io vs c under --seed 42") (artifactSignature artsIo == artifactSignature artsC)
                    , assertBool (slug ++ " io backend unexpectedly compiled .so files: " ++ show soIo) (soIo == 0)
                    , assertBool (slug ++ " c backend produced zero .so files in cache") (soC >= 1)
                    ]
      pure (assertAll statuses)
  , TestCheck "T3.Seed.Det" Tier3 "0c" "--seed 12345 twice produces byte-for-byte identical stdout and output artifacts across all 17 seed slugs (C + IO)" $ \env -> do
      cStatuses <- forM seedSensitiveCases $ \(slug, extraArgs) -> do
        r1 <- runExample env slug (["--seed", "12345"] ++ extraArgs)
        r2 <- runExample env slug (["--seed", "12345"] ++ extraArgs)
        pure $ case (r1, r2) of
          (Left err, _) -> Fail (slug ++ ": " ++ err)
          (_, Left err) -> Fail (slug ++ ": " ++ err)
          (Right (rr1, arts1), Right (rr2, arts2)) ->
            assertAll
              [ assertBool (slug ++ " run1 failed") (rrExitCode rr1 == ExitSuccess)
              , assertBool (slug ++ " run2 failed") (rrExitCode rr2 == ExitSuccess)
              , assertBool (slug ++ " stdout not deterministic for --seed 12345") (rrStdout rr1 == rrStdout rr2)
              , assertBool (slug ++ " artifact bytes not deterministic for --seed 12345") (artifactSignature arts1 == artifactSignature arts2)
              ]
      ioStatuses <- forM ioFastSeedCases $ \(slug, extraArgs) -> do
        r1 <- runExample env slug (["--backend", "io", "--seed", "12345"] ++ extraArgs)
        r2 <- runExample env slug (["--backend", "io", "--seed", "12345"] ++ extraArgs)
        pure $ case (r1, r2) of
          (Left err, _) -> Fail (slug ++ " io: " ++ err)
          (_, Left err) -> Fail (slug ++ " io: " ++ err)
          (Right (rr1, arts1), Right (rr2, arts2)) ->
            assertAll
              [ assertBool (slug ++ " io run1 failed") (rrExitCode rr1 == ExitSuccess)
              , assertBool (slug ++ " io run2 failed") (rrExitCode rr2 == ExitSuccess)
              , assertBool (slug ++ " io stdout not deterministic for --seed 12345") (rrStdout rr1 == rrStdout rr2)
              , assertBool (slug ++ " io artifact bytes not deterministic for --seed 12345") (artifactSignature arts1 == artifactSignature arts2)
              ]
      pure (assertAll (cStatuses ++ ioStatuses))
  , TestCheck "T3.Seed.Var" Tier3 "0c" "--seed 12345 vs --seed 99999 produces distinct stochastic outputs across all 17 seed slugs (C + IO)" $ \env -> do
      cStatuses <- forM seedSensitiveCases $ \(slug, extraArgs) -> do
        r1 <- runExample env slug (["--seed", "12345"] ++ extraArgs)
        r2 <- runExample env slug (["--seed", "99999"] ++ extraArgs)
        pure $ case (r1, r2) of
          (Left err, _) -> Fail (slug ++ ": " ++ err)
          (_, Left err) -> Fail (slug ++ ": " ++ err)
          (Right (rr1, arts1), Right (rr2, arts2)) ->
            case (checkExitAndFinite rr1, checkExitAndFinite rr2) of
              (Left e, _) -> Fail (slug ++ " seed 12345: " ++ e)
              (_, Left e) -> Fail (slug ++ " seed 99999: " ++ e)
              (Right sd1, Right sd2) ->
                let c1 = stripSeedTokensFromStdout (T.pack "12345") (rrStdout rr1)
                    c2 = stripSeedTokensFromStdout (T.pack "99999") (rrStdout rr2)
                    n1 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd1)
                    n2 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd2)
                 in assertBool
                      (slug ++ " ignored --seed (12345 vs 99999 identical)")
                      (n1 /= n2 || T.strip c1 /= T.strip c2 || artifactSignature arts1 /= artifactSignature arts2)
      ioStatuses <- forM ioFastSeedCases $ \(slug, extraArgs) -> do
        r1 <- runExample env slug (["--backend", "io", "--seed", "12345"] ++ extraArgs)
        r2 <- runExample env slug (["--backend", "io", "--seed", "99999"] ++ extraArgs)
        pure $ case (r1, r2) of
          (Left err, _) -> Fail (slug ++ " io: " ++ err)
          (_, Left err) -> Fail (slug ++ " io: " ++ err)
          (Right (rr1, arts1), Right (rr2, arts2)) ->
            case (checkExitAndFinite rr1, checkExitAndFinite rr2) of
              (Left e, _) -> Fail (slug ++ " io seed 12345: " ++ e)
              (_, Left e) -> Fail (slug ++ " io seed 99999: " ++ e)
              (Right sd1, Right sd2) ->
                let c1 = stripSeedTokensFromStdout (T.pack "12345") (rrStdout rr1)
                    c2 = stripSeedTokensFromStdout (T.pack "99999") (rrStdout rr2)
                    n1 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd1)
                    n2 = filter (`notElem` [12345.0, 99999.0]) (sdAllNumbers sd2)
                 in assertBool
                      (slug ++ " io ignored --seed (12345 vs 99999 identical)")
                      (n1 /= n2 || T.strip c1 /= T.strip c2 || artifactSignature arts1 /= artifactSignature arts2)
      pure (assertAll (cStatuses ++ ioStatuses))
  , TestCheck "T3.OutIso" Tier3 "0c" "Shared parent --output-dir/<slug>, shared --cache-dir across all 23 slugs, and cold-vs-warm 0o555 cache parity" $ \env ->
      withTempDir "janus-e2e-t3iso" $ \tmpDir -> do
        let sharedOutParent = tmpDir </> "shared-out"
            sharedCache = tmpDir </> "shared-cache"
        createDirectoryIfMissing True sharedOutParent
        createDirectoryIfMissing True sharedCache
        runStatuses <- forM allSlugs $ \slug -> do
          let subOut = sharedOutParent </> slug
          createDirectoryIfMissing True subOut
          res <- runExampleWithCustomDirs env Nothing subOut sharedCache slug (fastPerSlugArgs slug)
          pure $ case res of
            Left err -> Fail (slug ++ ": " ++ err)
            Right (rr, arts) ->
              let hasAny = not (null (artifactSignature arts)) || not (null (sdAllNumbers (either (const (extractStdout T.empty)) id (checkExitAndFinite rr))))
               in assertAll
                    [ assertBool (slug ++ " failed with shared cache") (rrExitCode rr == ExitSuccess)
                    , assertBool (slug ++ " produced no output") hasAny
                    ]
        -- Re-read every subdirectory after all 23 runs finish to confirm zero cross-overwrite
        let artifactSlugs =
              [ "mandelbrot", "pi", "sierpinski", "rejection-sampler", "brownian_motion", "dither"
              , "regression", "particle-swarm-optimizer", "sgd", "nn", "manifold-gradients", "bfgs"
              , "particle-filter", "mcts", "levenshtein-distance", "ode-integrator", "raytrace"
              , "fluidsim", "quaternions", "schrodinger", "md"
              ]
        isoStatuses <- forM artifactSlugs $ \slug -> do
          arts <- loadArtifacts (sharedOutParent </> slug)
          pure (assertBool (slug ++ " subdir lost its artifacts after all 23 shared runs") (not (null (artifactSignature arts))))
        mArts <- loadArtifacts (sharedOutParent </> "mandelbrot")
        dArts <- loadArtifacts (sharedOutParent </> "dither")

        -- Cold vs warm shared --cache-dir parity under 0o555 read-only CWD
        let cwCwd = tmpDir </> "ro-cw"
            cwCache = tmpDir </> "cw-cache"
            cwOut1 = tmpDir </> "cw-out1"
            cwOut2 = tmpDir </> "cw-out2"
        createDirectoryIfMissing True cwCache
        createDirectoryIfMissing True cwOut1
        createDirectoryIfMissing True cwOut2
        cwStatus <- withReadOnlyDir cwCwd $ do
          rCold <- runExampleWithCustomDirs env (Just cwCwd) cwOut1 cwCache "mandelbrot" ["--width", "32", "--height", "32"]
          coldSo <- countSoFiles cwCache
          rWarm <- runExampleWithCustomDirs env (Just cwCwd) cwOut2 cwCache "mandelbrot" ["--width", "32", "--height", "32"]
          warmSo <- countSoFiles cwCache
          pure $ case (rCold, rWarm) of
            (Left e, _) -> Fail ("cold mandelbrot: " ++ e)
            (_, Left e) -> Fail ("warm mandelbrot: " ++ e)
            (Right (rr1, a1), Right (rr2, a2)) ->
              assertAll
                [ assertBool "cold mandelbrot failed under 0o555" (rrExitCode rr1 == ExitSuccess)
                , assertBool "warm mandelbrot failed under 0o555" (rrExitCode rr2 == ExitSuccess)
                , assertBool ("expected cold_so == 1, got " ++ show coldSo) (coldSo == 1)
                , assertBool ("expected warm_so == 1, got " ++ show warmSo) (warmSo == 1)
                , assertBool "cold vs warm stdout differed" (rrStdout rr1 == rrStdout rr2)
                , assertBool "cold vs warm PNG differed" (artifactSignature a1 == artifactSignature a2)
                ]

        pure $
          assertAll
            [ assertAll runStatuses
            , assertAll isoStatuses
            , assertBool "mandelbrot subdir lost its image" (not (null (laPngs mArts ++ laPpms mArts)))
            , assertBool "dither subdir lost its 4 images" (length (laPngs dArts ++ laPpms dArts) >= 4)
            , cwStatus
            ]
  , TestCheck "T3.Flags" Tier3 "0c" "CLI flag order & short/long/--opt=val syntax equivalence across all 23 examples" $ \env -> do
      statuses <- forM allSlugs $ \slug ->
        withTempDir ("janus-e2e-t3flags-" ++ slug) $ \tmpDir -> do
          let out1 = tmpDir </> "out1"
              out2 = tmpDir </> "out2"
              cache1 = tmpDir </> "cache1"
              cache2 = tmpDir </> "cache2"
          createDirectoryIfMissing True out1
          createDirectoryIfMissing True out2
          createDirectoryIfMissing True cache1
          createDirectoryIfMissing True cache2
          r1 <- runBinaryRaw env Nothing slug (["-o", out1, "--backend", "c", "--cache-dir", cache1, "--seed", "7"] ++ fastPerSlugArgs slug)
          r2 <- runBinaryRaw env Nothing slug (["--seed=7", "--cache-dir=" ++ cache2, "--output-dir=" ++ out2, "--backend=c"] ++ fastPerSlugArgs slug)
          a1 <- loadArtifacts out1
          a2 <- loadArtifacts out2
          pure $ case (r1, r2) of
            (Left err, _) -> Fail (slug ++ ": " ++ err)
            (_, Left err) -> Fail (slug ++ ": " ++ err)
            (Right rr1, Right rr2) ->
              assertAll
                [ assertBool (slug ++ " short/space flags failed") (rrExitCode rr1 == ExitSuccess)
                , assertBool (slug ++ " = syntax reordered flags failed") (rrExitCode rr2 == ExitSuccess)
                , assertBool (slug ++ " stdout differed across flag orderings") (rrStdout rr1 == rrStdout rr2)
                , assertBool (slug ++ " artifacts differed across flag orderings") (artifactSignature a1 == artifactSignature a2)
                ]
      pure (assertAll statuses)
  ]
