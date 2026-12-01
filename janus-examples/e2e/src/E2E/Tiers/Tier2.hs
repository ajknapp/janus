{-# LANGUAGE OverloadedStrings #-}

module E2E.Tiers.Tier2
  ( tier2Checks
  , checkRejectsInvalidFlags
  ) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toLower)
import Data.List (isInfixOf)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import E2E.Parsers
  ( CsvTable(..)
  , ImageData
  , ImageStats(..)
  , StdoutData(..)
  , csvColByIdx
  , decodeAllImages
  , imgHeight
  , imgIntensityAt
  , imgPixelRGB
  , imgStats
  , imgWidth
  , lookupKeyFuzzy
  , svgAllPoints
  )
import E2E.Runner
  ( runBinaryRaw
  , runExample
  , runExampleWithCustomDirs
  , withReadOnlyDir
  , withTempDir
  )
import E2E.Tiers.Tier1
  ( checkExitAndFinite
  , classifyDitherImages
  , decodeAllCsvs
  , decodeAllSvgs
  , extractBrownian1D
  , extractMcmcStats
  , extractPiPairs
  , extractRegressionCurve
  , findCsvColFuzzy
  , lookupSphereNorm
  , meanList
  , stddevList
  , withDefaultRun
  )
import E2E.Types
  ( CheckStatus(..)
  , LoadedArtifacts(..)
  , RunResult(..)
  , TestCheck(..)
  , TestEnv(..)
  , Tier(..)
  , allSlugs
  , assertAll
  , assertBool
  )

checkRejectsInvalidFlags :: TestEnv -> String -> IO CheckStatus
checkRejectsInvalidFlags env slug = do
  r1 <- runBinaryRaw env Nothing slug ["--nonexistent-flag"]
  r2 <- runBinaryRaw env Nothing slug ["--backend", "invalid_backend"]
  pure $ case (r1, r2) of
    (Left err, _) -> Fail (slug ++ ": " ++ err)
    (_, Left err) -> Fail (slug ++ ": " ++ err)
    (Right rr1, Right rr2) ->
      assertAll
        [ assertBool
            (slug ++ " accepted --nonexistent-flag with exit 0")
            (rrExitCode rr1 /= ExitSuccess && not (T.null (T.strip (rrStderr rr1 <> rrStdout rr1))))
        , assertBool
            (slug ++ " accepted --backend invalid_backend with exit 0")
            (rrExitCode rr2 /= ExitSuccess && not (T.null (T.strip (rrStderr rr2 <> rrStdout rr2))))
        ]

tier2Checks :: [TestCheck]
tier2Checks = globalCliAndFsChecks ++ domainBoundaryChecks ++ systematicBvaChecks

globalCliAndFsChecks :: [TestCheck]
globalCliAndFsChecks =
  [ TestCheck "T2.CLI.1" Tier2 "0c" "All 23 binaries reject --nonexistent-flag and --backend invalid_backend with non-zero exit" $ \env -> do
      statuses <- mapM (checkRejectsInvalidFlags env) allSlugs
      pure (assertAll statuses)
  , TestCheck "T2.CLI.2" Tier2 "0c" "Reject missing --output-dir argument and invalid/overflow --seed values" $ \env -> do
      statuses <- forM ["mandelbrot", "pi", "bfgs", "raytrace", "levenshtein-distance"] $ \slug -> do
        r1 <- runBinaryRaw env Nothing slug ["--output-dir"]
        badSeedResults <- forM ["not_a_number", "-1", "-0", "18446744073709551616"] $ \badS -> do
          res <- runBinaryRaw env Nothing slug ["--seed", badS]
          pure (badS, res)
        let r1Ok = case r1 of
              Left err -> Fail (slug ++ ": " ++ err)
              Right rr1 -> assertBool (slug ++ " accepted missing --output-dir arg") (rrExitCode rr1 /= ExitSuccess)
            seedOks =
              [ case res of
                  Left err -> Fail (slug ++ " --seed " ++ badS ++ ": " ++ err)
                  Right rr -> assertBool (slug ++ " accepted invalid --seed " ++ badS) (rrExitCode rr /= ExitSuccess)
              | (badS, res) <- badSeedResults
              ]
        pure (assertAll (r1Ok : seedOks))
      pure (assertAll statuses)
  , TestCheck "T2.FS.1" Tier2 "0c" "Auto-create deep non-existent --output-dir <tmp>/deep/nested/a/b/c" $ \env ->
      withTempDir "janus-e2e-t2fs1" $ \tmpDir -> do
        let deepOut = tmpDir </> "deep" </> "nested" </> "a" </> "b" </> "c"
            cacheDir = tmpDir </> "cache"
        createDirectoryIfMissing True cacheDir
        res <- runExampleWithCustomDirs env Nothing deepOut cacheDir "mandelbrot" []
        pure $ case res of
          Left err -> Fail err
          Right (rr, arts) ->
            assertAll
              [ assertBool "Failed with deep non-existent --output-dir" (rrExitCode rr == ExitSuccess)
              , assertBool "No image written inside nested --output-dir" (not (null (laPngs arts ++ laPpms arts)))
              ]
  , TestCheck "T2.FS.2" Tier2 "0c" "Auto-create deep non-existent --cache-dir with --backend c" $ \env ->
      withTempDir "janus-e2e-t2fs2" $ \tmpDir -> do
        let outDir = tmpDir </> "out"
            deepCache = tmpDir </> "deep" </> "cache" </> "dir"
        createDirectoryIfMissing True outDir
        res <- runExampleWithCustomDirs env Nothing outDir deepCache "pi" ["--backend", "c"]
        pure $ case res of
          Left err -> Fail err
          Right (rr, _) -> assertBool "Failed with deep non-existent --cache-dir" (rrExitCode rr == ExitSuccess)
  , TestCheck "T2.FS.3" Tier2 "0c" "Read-only CWD (0o555) succeeds across all 23 C-backend examples with writable --output-dir & --cache-dir" $ \env ->
      withTempDir "janus-e2e-t2fs3" $ \tmpDir -> do
        let roCwd = tmpDir </> "ro_cwd"
        withReadOnlyDir roCwd $ do
          statuses <- forM allSlugs $ \slug -> do
            let outDir = tmpDir </> ("out-" ++ slug)
                cacheDir = tmpDir </> ("cache-" ++ slug)
            createDirectoryIfMissing True outDir
            createDirectoryIfMissing True cacheDir
            res <- runExampleWithCustomDirs env (Just roCwd) outDir cacheDir slug ["--backend", "c"]
            pure $ case res of
              Left err -> Fail (slug ++ ": " ++ err)
              Right (rr, _) ->
                assertBool (slug ++ " failed under read-only CWD 0o555") (not (rrTimedOut rr) && rrExitCode rr == ExitSuccess)
          pure (assertAll statuses)
  , TestCheck "T2.FS.4" Tier2 "0c" "Spaces in --output-dir path handled cleanly" $ \env ->
      withTempDir "janus-e2e-t2fs4" $ \tmpDir -> do
        let spaceOut = tmpDir </> "dir with spaces" </> "sub folder"
            cacheDir = tmpDir </> "cache with spaces"
        res <- runExampleWithCustomDirs env Nothing spaceOut cacheDir "dither" []
        pure $ case res of
          Left err -> Fail err
          Right (rr, arts) ->
            assertAll
              [ assertBool "Failed with spaces in path" (rrExitCode rr == ExitSuccess)
              , assertBool "No images written in spaced path" (length (laPngs arts ++ laPpms arts) >= 4)
              ]
  ]

domainBoundaryChecks :: [TestCheck]
domainBoundaryChecks =
  [ TestCheck "T2.1" Tier2 "mandelbrot" "Boundary points c=-2+0i (dark) vs c=+0.99+0i (bright), luma in [0,1]" $ \env ->
      withDefaultRun env "mandelbrot" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No image"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                st = imgStats img
                leftBnd = imgIntensityAt img 1 (h `div` 2)
                rightBnd = imgIntensityAt img (w - 1) (h `div` 2)
             in assertAll
                  [ assertBool ("c=-2 boundary not dark: " ++ show leftBnd) (leftBnd < 0.5)
                  , assertBool ("c=+0.99 exterior not bright: " ++ show rightBnd) (rightBnd > 0.9)
                  , assertBool "Luma out of [0,1]" (stMinLuma st >= 0.0 && stMaxLuma st <= 1.0)
                  ]
  , TestCheck "T2.2" Tier2 "pi" "Multi-seed Pi boundary: std_avgval < std_area and estimates in [0,4]" $ \env -> do
      statuses <- forM ["42", "99"] $ \seedVal -> do
        res <- runExample env "pi" ["--seed", seedVal]
        pure $ case res of
          Left err -> Fail err
          Right (rr, _) -> case checkExitAndFinite rr of
            Left err -> Fail err
            Right sd ->
              case (lookupKeyFuzzy ["area"] sd, lookupKeyFuzzy ["avgval"] sd) of
                (Just (m1 : s1 : _), Just (m2 : s2 : _)) ->
                  assertAll
                    [ assertBool ("Mean out of [0,4]: " ++ show (m1, m2)) (m1 >= 0 && m1 <= 4 && m2 >= 0 && m2 <= 4)
                    , assertBool ("std_avgval >= std_area on seed " ++ seedVal ++ ": " ++ show (s2, s1)) (s2 < s1)
                    ]
                _ ->
                  case extractPiPairs sd of
                    ((m1, s1) : (m2, s2) : _) ->
                      assertAll
                        [ assertBool ("Mean out of [0,4]: " ++ show (m1, m2)) (m1 >= 0 && m1 <= 4 && m2 >= 0 && m2 <= 4)
                        , assertBool ("std_avgval >= std_area on seed " ++ seedVal ++ ": " ++ show (s2, s1)) (s2 < s1)
                        ]
                    pairs -> Fail ("Missing 2 (mean, std) pairs, got: " ++ show pairs)
      pure (assertAll statuses)
  , TestCheck "T2.3" Tier2 "sierpinski" "Corner attraction: points approach all 3 vertices (< 0.08) and stay in [0,1]x[0,sqrt(3)/2]" $ \env ->
      withDefaultRun env "sierpinski" $ \(_, _, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
              (Right xs, Right ys) ->
                let pts = zip xs ys
                    dist (ax, ay) (bx, by) = sqrt ((ax - bx) ^ (2 :: Int) + (ay - by) ^ (2 :: Int))
                    v0 = (0.0, 0.0)
                    v1 = (1.0, 0.0)
                    v2 = (0.5, sqrt 0.75)
                    yMax = sqrt 0.75
                    d0 = minimum (map (dist v0) pts)
                    d1 = minimum (map (dist v1) pts)
                    d2 = minimum (map (dist v2) pts)
                    inBounds = all (\(x, y) -> x >= -1e-9 && x <= 1.0 + 1e-9 && y >= -1e-9 && y <= yMax + 1e-9) pts
                 in assertAll
                      [ assertBool ("Sierpinski CSV point out of [0,1]x[0,sqrt(3)/2]") inBounds
                      , assertBool ("No point near v0: " ++ show d0) (d0 < 0.08)
                      , assertBool ("No point near v1: " ++ show d1) (d1 < 0.08)
                      , assertBool ("No point near v2: " ++ show d2) (d2 < 0.08)
                      ]
              (Left e, _) -> Fail e
              (_, Left e) -> Fail e
          Right [] ->
            case decodeAllSvgs arts of
              Left err -> Fail err
              Right ((_, doc) : _) ->
                let pts = svgAllPoints doc
                 in assertBool "Sierpinski SVG missing spread/points" (length pts >= 100 && stddevList (map fst pts) > 1e-3 && stddevList (map snd pts) > 1e-3)
              Right [] -> Fail "Missing Sierpinski CSV or SVG"
  , TestCheck "T2.4" Tier2 "rejection-sampler" "Support boundary 0 <= k <= n and probabilities bounded in [0, 1]" $ \env ->
      withDefaultRun env "rejection-sampler" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case (csvColByIdx 0 tbl, csvColByIdx 1 tbl) of
              (Right ks, Right ps) ->
                assertAll
                  [ assertBool "Empty support" (not (null ks))
                  , assertBool "Negative k in support" (all (>= -1e-9) ks)
                  , assertBool "Probabilities out of [0,1]" (all (\p -> p >= -1e-9 && p <= 1.0 + 1e-9) ps)
                  ]
              (Left e, _) -> Fail e
              (_, Left e) -> Fail e
          Right [] ->
            case lookupKeyFuzzy ["pmf", "probs", "hist", "empirical"] sd of
              Just ps@(_ : _) | length ps >= 3 ->
                assertBool "Probabilities out of [0,1]" (all (\p -> p >= -1e-9 && p <= 1.0 + 1e-9) ps)
              _ -> Fail "Missing rejection-sampler empirical PMF CSV or histogram"
  , TestCheck "T2.5" Tier2 "brownian_motion" "Endpoint pinning |B(0)|, |B(1)| < 1e-5 and non-trivial interior spread" $ \env ->
      withDefaultRun env "brownian_motion" $ \(_, _, arts) ->
        case extractBrownian1D arts of
          Left err -> Fail err
          Right (isCsv, _, ys) ->
            case ys of
              (b0 : _) | length ys >= 20 ->
                let b1 = last ys
                    interior = take (length ys - 2) (drop 1 ys)
                    spanY = maximum ys - minimum ys
                 in if isCsv
                      then
                        assertAll
                          [ assertBool ("B(0) not pinned: " ++ show b0) (abs b0 < 1e-5)
                          , assertBool ("B(1) not pinned: " ++ show b1) (abs b1 < 1e-5)
                          , assertBool "Interior Brownian amplitude too small" (not (null interior) && maximum (map abs interior) > 0.02)
                          , assertBool ("Interior stddev collapsed: " ++ show (stddevList interior)) (stddevList interior > 0.01)
                          ]
                      else
                        assertAll
                          [ assertBool ("SVG bridge endpoints not pinned: " ++ show (b0, b1)) (abs (b0 - b1) <= 0.02 * max 1.0 spanY)
                          , assertBool ("SVG Brownian interior collapsed: " ++ show (stddevList interior)) (stddevList interior > 1e-3)
                          ]
              _ -> Fail ("Expected >= 20 Brownian points, got " ++ show (length ys))
  , TestCheck "T2.6" Tier2 "dither" "Corner boundary pixels (0,0)=black and (299,99) bright across dithered outputs" $ \env ->
      withDefaultRun env "dither" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No dither images emitted"
          Right imgs -> case classifyDitherImages imgs of
            Nothing -> Fail ("Could not identify 4 dither images (got " ++ show (length imgs) ++ ")")
            Just (gradImg, tImg, nImg, oImg) ->
              let checkExactCorner :: String -> ImageData -> CheckStatus
                  checkExactCorner lbl im =
                    let (r0, _, _) = imgPixelRGB im 0 0
                        (r1, _, _) = imgPixelRGB im (imgWidth im - 1) (imgHeight im - 1)
                     in assertBool (lbl ++ " corner black/white boundary violated: " ++ show (r0, r1)) (r0 < 16 && r1 > 235)
                  nw = imgWidth nImg
                  nh = imgHeight nImg
                  (nr0, _, _) = imgPixelRGB nImg 0 0
                  patchMean =
                    meanList
                      [ imgIntensityAt nImg x y
                      | y <- [max 0 (nh - 8) .. nh - 1]
                      , x <- [max 0 (nw - 8) .. nw - 1]
                      ]
               in assertAll
                    [ checkExactCorner "gradient" gradImg
                    , checkExactCorner "threshold" tImg
                    , checkExactCorner "ordered" oImg
                    , assertBool ("noise top-left not black: " ++ show nr0) (nr0 < 16)
                    , assertBool ("noise 8x8 bottom-right patch mean <= 0.85: " ++ show patchMean) (patchMean > 0.85)
                    ]
  , TestCheck "T2.7" Tier2 "regression" "Boundary x=0, x=1 finite and adjacent smoothness bounded" $ \env ->
      withDefaultRun env "regression" $ \(_, _, arts) ->
        case extractRegressionCurve arts of
          Left err -> Fail err
          Right (isCsv, xs, ys) ->
            if length ys < 20
              then Fail ("Expected >= 20 regression points, got " ++ show (length ys))
              else
                let diffs = [abs (b - a) | (a, b) <- zip ys (drop 1 ys)]
                    spanY = maximum ys - minimum ys
                 in if isCsv || (minimum xs >= -0.1 && maximum xs <= 1.1)
                      then
                        assertAll
                          [ assertBool "x domain outside [0,1]" (all (\x -> x >= -1e-6 && x <= 1.0 + 1e-6) xs)
                          , assertBool ("Unbounded jump in regression curve: " ++ show (maximum diffs)) (maximum diffs < 2.0)
                          , assertBool ("Regression curve flat: stddev=" ++ show (stddevList ys)) (stddevList ys > 0.05)
                          ]
                      else
                        assertAll
                          [ assertBool ("SVG regression curve flat: stddev=" ++ show (stddevList ys)) (stddevList ys > 1e-3)
                          , assertBool "SVG regression curve has discontinuous jump" (maximum diffs < 0.5 * max 1.0 spanY)
                          ]
  , TestCheck "T2.8" Tier2 "particle-swarm-optimizer" "Boundary monotonic gbest: f(g_0) >= f(g_T) >= 0" $ \env ->
      withDefaultRun env "particle-swarm-optimizer" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (length (csvHeaders tbl) - 1) tbl of
              Right vals@(v0 : _) ->
                assertAll
                  [ assertBool "Negative objective" (all (>= -1e-9) vals)
                  , assertBool "f(g_T) > f(g_0)" (last vals <= v0 + 1e-9)
                  ]
              _ -> Fail "Empty PSO CSV trace"
          Right [] ->
            case lookupKeyFuzzy ["best_val", "best value", "f(g*)", "final_loss", "loss", "value"] sd of
              Just xs@(_ : _) ->
                assertAll
                  [ assertBool "Negative PSO objective" (all (>= -1e-9) xs)
                  , assertBool ("Final best value >= 1e-2: " ++ show (last xs)) (last xs < 1e-2)
                  ]
              _ -> Fail "Missing PSO convergence CSV or best objective value"
  , TestCheck "T2.9" Tier2 "sgd" "Objective non-negative and bounded without explosion" $ \env ->
      withDefaultRun env "sgd" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            case csvColByIdx (min 1 (length (csvHeaders tbl) - 1)) tbl of
              Right losses@(l0 : _) ->
                assertAll
                  [ assertBool "Negative SGD loss" (all (>= -1e-9) losses)
                  , assertBool "Loss exploded" (maximum losses <= l0 * 10.0 + 100.0)
                  ]
              _ -> Fail "Empty SGD CSV loss column"
          Right [] ->
            case lookupKeyFuzzy ["final_loss", "final loss", "final", "loss"] sd of
              Just xs@(_ : _) ->
                assertAll
                  [ assertBool "Negative SGD loss" (all (>= -1e-9) xs)
                  , assertBool "Unbounded SGD loss" (all (\x -> abs x < 1e8) xs)
                  ]
              _ -> Fail "Missing SGD loss trace"
  , TestCheck "T2.10" Tier2 "nn" "Softmax cross-entropy loss >= 0 and accuracy in [0, 1]" $ \env ->
      withDefaultRun env "nn" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right _ ->
            let accCheck = case lookupKeyFuzzy ["accuracy", "acc"] sd of
                  Just xs@(_ : _) ->
                    let a = last xs
                        acc = if a > 1.5 then a / 100.0 else a
                     in assertBool ("Accuracy out of [0,1]: " ++ show acc) (acc >= 0.0 && acc <= 1.0 + 1e-6)
                  _ -> Fail "Missing NN accuracy"
                lossCheck = case lookupKeyFuzzy ["final_loss", "final loss", "loss"] sd of
                  Just xs@(_ : _) -> assertBool ("Negative NN loss: " ++ show xs) (all (>= 0.0) xs)
                  _ -> Fail "Missing NN loss"
             in assertAll [accCheck, lossCheck]
  , TestCheck "T2.11" Tier2 "manifold-gradients" "Unit-sphere constraint | ||x_t|| - 1 | < 1e-4 at every logged step" $ \env ->
      withDefaultRun env "manifold-gradients" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right ((_, tbl) : _) ->
            let csvNoGrad = tbl { csvHeaders = [if "grad" `T.isInfixOf` T.toLower h then "" else h | h <- csvHeaders tbl] }
                csvNorm = case findCsvColFuzzy ["x_norm", "state_norm", "sphere_norm", "radius"] tbl of
                  Right ns@(_ : _) -> Right ns
                  _ -> findCsvColFuzzy ["norm"] csvNoGrad
             in case csvNorm of
                  Right ns@(_ : _) -> assertBool "Sphere drift in CSV" (all (\n -> abs (n - 1.0) < 1e-4) ns)
                  _ -> Fail "Manifold CSV missing norm column"
          Right [] ->
            let normOk = case lookupSphereNorm sd of
                  Just ns@(_ : _) -> assertBool "Sphere drift in stdout" (all (\n -> abs (n - 1.0) < 1e-4) ns)
                  _ ->
                    case sdVectors sd of
                      vs@(_ : _) ->
                        let norms = [sqrt (sum [x * x | x <- v]) | v <- vs]
                         in assertBool ("Vector norm off sphere: " ++ show norms) (all (\n -> abs (n - 1.0) < 1e-4) norms)
                      [] -> Fail "Missing sphere norm or vector"
                optOk =
                  assertBool
                    "Missing manifold optimization gradient/objective telemetry"
                    (lookupKeyFuzzy ["grad_norm", "grad norm", "grad", "init_obj", "initial_obj", "final_obj", "obj", "loss"] sd /= Nothing)
             in assertAll [normOk, optOk]
  , TestCheck "T2.12" Tier2 "bfgs" "Rosenbrock non-negativity and gtol stopping criterion" $ \env ->
      withDefaultRun env "bfgs" $ \(_, sd, _) ->
        let objOk = case lookupKeyFuzzy ["final_f", "f(x*)", "final_obj", "rosenbrock", "loss", "obj"] sd of
              Just xs@(_ : _) -> assertBool "Negative objective" (all (>= -1e-9) xs)
              _ -> Fail "Missing Rosenbrock objective metric"
            vecOk = assertBool "Missing Rosenbrock solution vector/pair" (not (null (sdVectors sd)) || not (null (sdPairs sd)))
            gradOk = case lookupKeyFuzzy ["grad_norm", "grad norm", "grad", "gtol"] sd of
              Just xs@(_ : _) -> assertBool ("Grad norm > 0.01: " ++ show (last xs)) (last xs <= 0.01)
              _ -> Fail "Missing Rosenbrock grad_norm metric"
         in assertAll [objOk, vecOk, gradOk]
  , TestCheck "T2.13" Tier2 "mcmc" "Anisotropic precision boundary: cov_00 > 0, cov_11 > 0, det > 0, ratio > 8" $ \env ->
      withDefaultRun env "mcmc" $ \(_, sd, _) ->
        case extractMcmcStats sd of
          Nothing -> Fail "Could not parse MCMC mean/covariance matrix"
          Just (_, _, c00, c01, _, c11) ->
            let det = c00 * c11 - c01 * c01
             in assertAll
                  [ assertBool "cov_00 <= 0" (c00 > 0)
                  , assertBool "cov_11 <= 0" (c11 > 0)
                  , assertBool "det <= 0" (det > 0)
                  , assertBool ("Anisotropic ratio <= 8: " ++ show (c00 / max 1e-9 c11)) (c00 / max 1e-9 c11 > 8.0)
                  ]
  , TestCheck "T2.14" Tier2 "ctc" "CTC NLL loss >= 0 and AD gradient telemetry present" $ \env ->
      withDefaultRun env "ctc" $ \(_, sd, _) ->
        let lossOk = case lookupKeyFuzzy ["loss", "nll", "ctc"] sd of
              Just xs@(_ : _) -> assertBool "Negative CTC NLL loss" (all (>= -1e-9) xs)
              _ -> Fail "Missing CTC NLL loss metric"
            gradOk =
              assertBool
                "Missing CTC gradient / FD check telemetry"
                (lookupKeyFuzzy ["fd_err", "fd_diff", "diff", "max_err", "grad_err", "error", "grad_norm", "grad norm", "norm"] sd /= Nothing
                   || not (null (sdVectors sd))
                   || not (null (sdMatrices sd)))
         in assertAll [lossOk, gradOk]
  , TestCheck "T2.15" Tier2 "particle-filter" "Non-negative RMSE and bounded particle estimates" $ \env ->
      withDefaultRun env "particle-filter" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["filtered_rmse", "filter_rmse", "obs_rmse", "rmse"] sd of
              Just xs@(_ : _) -> assertBool "Negative RMSE" (all (>= 0.0) xs)
              _ ->
                case tables of
                  ((_, tbl) : _) | length (csvHeaders tbl) >= 4 ->
                    case csvColByIdx 3 tbl of
                      Right fl -> assertBool "Filtered trajectory collapsed" (stddevList fl > 0.01)
                      Left err -> Fail err
                  _ -> Fail "Missing particle-filter RMSE metrics and 4-column trajectory CSV"
  , TestCheck "T2.16" Tier2 "mcts" "Legal move index bounds, root visits >= 1, UCT value in [-1,1]" $ \env ->
      withDefaultRun env "mcts" $ \(_, sd, _) ->
        let visitOk = case lookupKeyFuzzy ["root_visits", "visits", "simulations"] sd of
              Just (v : _) -> assertBool "Root visits < 1" (v >= 1.0)
              _ -> Fail "Missing MCTS visit/simulation count"
            moveOk = case lookupKeyFuzzy ["move", "best_move", "action"] sd of
              Just (m : _) -> assertBool ("Illegal move index: " ++ show m) (m >= 0.0 && m <= 64.0)
              _ -> Fail "Missing MCTS move index"
            qOk = case lookupKeyFuzzy ["q_val", "q-value", "win_rate", "value"] sd of
              Just xs@(_ : _) -> assertBool ("UCT Q-value out of [-1,1]: " ++ show xs) (all (\q -> q >= -1.0001 && q <= 1.0001) xs)
              _ -> Fail "Missing MCTS Q-value / win_rate / value"
         in assertAll [visitOk, moveOk, qOk]
  , TestCheck "T2.17" Tier2 "levenshtein-distance" "Metric axioms, empty-string CLI boundary, and CRLF/whitespace-only --dict handling" $ \env -> do
      baseSt <- withDefaultRun env "levenshtein-distance" $ \(_, sd, _) ->
        let hasZeroDist = any (\d -> abs d < 1e-9) (sdAllNumbers sd)
            hasStructuredPair =
              any
                (\(ln, nums) ->
                   let low = map toLower (T.unpack ln)
                    in not (null nums)
                         && any (`isInfixOf` low) ["kitten", "saturday", "identical", "self", "->", "distance", "dist", "edit", "levenshtein"]
                )
                (sdLines sd)
         in assertAll
              [ assertBool "Negative edit distance" (all (>= 0.0) (sdAllNumbers sd))
              , assertBool "Missing identity axiom (d=0) edit-distance result" hasZeroDist
              , assertBool "Missing recognized or structured edit-distance pair output" hasStructuredPair
              ]
      hRes <- runBinaryRaw env Nothing "levenshtein-distance" ["--help"]
      probeSt <- case hRes of
        Right rr | "--string-a" `isInfixOf` T.unpack (rrStdout rr) -> do
          rEmpty <- runExample env "levenshtein-distance" ["--string-a", "", "--string-b", "abc"]
          pure $ case rEmpty of
            Left err -> Fail err
            Right (rrE, _) -> case checkExitAndFinite rrE of
              Left err -> Fail err
              Right sdE -> assertBool "Expected d(\"\", \"abc\") == 3" (3.0 `elem` sdAllNumbers sdE)
        Right rr -> pure (Fail ("levenshtein-distance --help missing --string-a flag: " ++ T.unpack (rrStdout rr)))
        Left err -> pure (Fail err)
      dictSt <- withTempDir "janus-e2e-t217-dict" $ \tmpDir -> do
        let crlfDict = tmpDir </> "crlf_ws.dict"
        BS.writeFile crlfDict (BC.pack "alpha\r\nbeta\r\n  \r\n\t\r\ngamma\r\n")
        res <- runExample env "levenshtein-distance" ["--dict", crlfDict]
        pure $ case res of
          Left err -> Fail ("levenshtein-distance --dict crlf/ws: " ++ err)
          Right (rrD, _) -> case checkExitAndFinite rrD of
            Left err -> Fail ("levenshtein-distance --dict crlf/ws: " ++ err)
            Right sdD ->
              case lookupKeyFuzzy ["dictionary_size"] sdD of
                Just (n : _) -> assertBool ("Expected dictionary_size == 3 for CRLF/whitespace dict, got " ++ show n) (abs (n - 3.0) < 1e-9)
                _ -> Fail "levenshtein-distance --dict crlf/ws missing dictionary_size"
      pure (assertAll [baseSt, probeSt, dictSt])
  , TestCheck "T2.18" Tier2 "ode-integrator" "Boundary 2.718 < approx_e < 2.719 and oscillator amplitude <= 1.005" $ \env ->
      withDefaultRun env "ode-integrator" $ \(_, sd, _) ->
        let eOk = assertBool "approx_e out of (2.718, 2.719)" (any (\x -> x > 2.718 && x < 2.719) (sdAllNumbers sd))
            ampOk = case lookupKeyFuzzy ["oscillator_amplitude", "amplitude"] sd of
              Just (a : _) -> assertBool ("oscillator_amplitude out of (0.99, 1.005]: " ++ show a) (a > 0.99 && a <= 1.005)
              _ -> Fail "Missing oscillator_amplitude metric"
         in assertAll [eOk, ampOk]
  , TestCheck "T2.19" Tier2 "raytrace" "Pixel intensity boundaries and dark corner vs lit interior contrast" $ \env ->
      withDefaultRun env "raytrace" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool "Image completely flat" (stMaxLuma st > stMinLuma st + 0.3)
                  , assertBool "Out of [0,1] luma" (stMinLuma st >= 0.0 && stMaxLuma st <= 1.0)
                  ]
          Right [] -> Fail "No image"
  , TestCheck "T2.20" Tier2 "fluidsim" "Bounded dye field, non-zero activity, valid boundary grids, and oversized/invalid CLI rejections" $ \env -> do
      defSt <- withDefaultRun env "fluidsim" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertBool "Fluid field degenerate" (stMaxLuma st > stMinLuma st + 0.05)
          Right [] -> Fail "No image"
      validEdgeSts <- forM
        [ ("inject-steps=0", ["--width", "16", "--height", "16", "--steps", "5", "--inject-steps", "0", "--jacobi-iters", "10"])
        , ("rect-48x80", ["--width", "48", "--height", "80", "--steps", "5", "--jacobi-iters", "10"])
        , ("force=0", ["--width", "16", "--height", "16", "--steps", "5", "--jacobi-iters", "10", "--force", "0"])
        ]
        $ \(lbl, args) -> do
          res <- runExample env "fluidsim" args
          pure $ case res of
            Left err -> Fail ("fluidsim " ++ lbl ++ ": " ++ err)
            Right (rr, arts) -> case checkExitAndFinite rr of
              Left err -> Fail ("fluidsim " ++ lbl ++ ": " ++ err)
              Right _ -> case decodeAllImages arts of
                Left err -> Fail ("fluidsim " ++ lbl ++ " image decode: " ++ err)
                Right imgs -> assertBool ("fluidsim " ++ lbl ++ " missing 2 PNGs") (length imgs >= 2)
      rejSts <- forM
        [ ["--width", "3"]
        , ["--width", "2052"]
        , ["--height", "2049"]
        , ["--dt", "NaN"]
        , ["--force", "-1"]
        , ["--dt", "0"]
        , ["--jacobi-iters", "0"]
        ]
        $ \badArgs ->
          withTempDir "janus-e2e-t220-rej" $ \tmpDir -> do
            let outDir = tmpDir </> "uncreated_out"
                cacheDir = tmpDir </> "cache"
            createDirectoryIfMissing True cacheDir
            res <- runBinaryRaw env Nothing "fluidsim" (["--output-dir", outDir, "--cache-dir", cacheDir] ++ badArgs)
            outCreated <- doesDirectoryExist outDir
            pure $ case res of
              Left err -> Fail ("fluidsim " ++ unwords badArgs ++ ": " ++ err)
              Right rr ->
                assertAll
                  [ assertBool ("fluidsim accepted invalid args: " ++ unwords badArgs) (rrExitCode rr /= ExitSuccess)
                  , assertBool ("fluidsim created --output-dir on invalid args: " ++ unwords badArgs) (not outCreated)
                  ]
      pure (assertAll (defSt : validEdgeSts ++ rejSts))
  , TestCheck "T2.21" Tier2 "quaternions" "Unit quaternion product norm == 1 and rotation norm preservation" $ \env ->
      withDefaultRun env "quaternions" $ \(_, sd, _) ->
        let normOk = case lookupKeyFuzzy ["norm", "||q||", "q_norm"] sd of
              Just ns@(_ : _) -> assertBool "Quaternion norm drifted" (all (\n -> abs (n - 1.0) < 1e-4) ns)
              _ ->
                let vec4s = filter (\v -> length v == 4) (sdVectors sd)
                 in if null vec4s
                      then Fail "Missing unit quaternion norm or 4-vector"
                      else assertBool "Quaternion 4-vector norm drifted" (all (\v -> abs (sqrt (sum [x * x | x <- v]) - 1.0) < 1e-4) vec4s)
            rotOk = case lookupKeyFuzzy ["norm_err", "norm_diff", "rot_err"] sd of
              Just (e : _) -> assertBool ("Rotation norm error >= 1e-4: " ++ show e) (abs e < 1e-4)
              _ ->
                let vec3s = filter (\v -> length v == 3) (sdVectors sd)
                 in if null vec3s
                      then Fail "Missing rotation norm error or 3-vector"
                      else assertBool "3-vector norm drifted" (all (\v -> abs (sqrt (sum [x * x | x <- v]) - 1.0) < 1e-4) vec3s)
         in assertAll [normOk, rotOk]
  , TestCheck "T2.22" Tier2 "schrodinger" "Non-negative probability density and positive total intensity" $ \env ->
      withDefaultRun env "schrodinger" $ \(_, _, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right ((_, img) : _) ->
            let st = imgStats img
             in assertAll
                  [ assertBool "Mean luma <= 0" (stMeanLuma st > 0.0)
                  , assertBool "Max luma <= min luma" (stMaxLuma st > stMinLuma st)
                  ]
          Right [] -> Fail "No image"
  , TestCheck "T2.23" Tier2 "md" "Minimum-image LJ finite potential, NVE drift < 2%, and extreme-dt/temp box wrap in [0, 6.4)" $ \env -> do
      defSt <- withDefaultRun env "md" $ \(_, sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            case lookupKeyFuzzy ["energy_drift", "rel_drift", "drift"] sd of
              Just xs@(_ : _) -> assertBool ("MD NVE drift >= 2%: " ++ show (last xs)) (abs (last xs) < 0.02)
              _ ->
                case tables of
                  ((_, tbl) : _) ->
                    case findCsvColFuzzy ["total_energy", "total", "energy"] tbl of
                      Right (e0 : es) ->
                        let maxD = maximum (0.0 : [abs (e - e0) / max 1.0 (abs e0) | e <- es])
                         in assertBool ("MD NVE drift >= 2%: " ++ show maxD) (maxD < 0.02)
                      _ -> Fail "MD CSV missing total_energy column"
                  [] ->
                    case lookupKeyFuzzy ["total_energy", "energy"] sd of
                      Just (e0 : es) | not (null es) ->
                        let maxD = maximum [abs (e - e0) / max 1.0 (abs e0) | e <- es]
                         in assertBool ("MD NVE drift >= 2%: " ++ show maxD) (maxD < 0.02)
                      _ -> Fail "Missing MD energy drift metric and total_energy CSV"
      let checkWrapProbe lbl args = do
            probeRes <- runExample env "md" args
            pure $ case probeRes of
              Left err -> Fail (lbl ++ ": " ++ err)
              Right (rr, arts) -> case checkExitAndFinite rr of
                Left err -> Fail (lbl ++ ": " ++ err)
                Right sd ->
                  let potOk = case lookupKeyFuzzy ["potential_energy"] sd of
                        Just (u : _) -> assertBool (lbl ++ " potential_energy non-finite: " ++ show u) (not (isNaN u || isInfinite u))
                        _ -> Fail (lbl ++ " missing potential_energy")
                      posOk = case decodeAllCsvs arts of
                        Left err -> Fail err
                        Right tables ->
                          case [tbl | (lf, tbl) <- tables, "position" `isInfixOf` map toLower (show lf)] of
                            (tbl : _) ->
                              case (findCsvColFuzzy ["x"] tbl, findCsvColFuzzy ["y"] tbl) of
                                (Right xs, Right ys) ->
                                  assertAll
                                    [ assertBool (lbl ++ " md_positions.csv empty") (not (null xs) && length xs == length ys)
                                    , assertBool (lbl ++ " x escaped [0, 6.4)") (all (\v -> not (isNaN v || isInfinite v) && v >= 0.0 && v < 6.4) xs)
                                    , assertBool (lbl ++ " y escaped [0, 6.4)") (all (\v -> not (isNaN v || isInfinite v) && v >= 0.0 && v < 6.4) ys)
                                    ]
                                _ -> Fail (lbl ++ " md_positions.csv missing x/y columns")
                            [] -> Fail (lbl ++ " missing md_positions.csv")
                   in assertAll [potOk, posOk]
      hotSt <- checkWrapProbe "md hot wrap probe" ["--dt", "2.0", "--temp", "100.0", "--steps", "5"]
      extSt <- checkWrapProbe "md extreme wrap probe" ["--dt", "1e10", "--temp", "1e14", "--steps", "5"]
      pure (assertAll [defSt, hotSt, extSt])
  ]

systematicBvaChecks :: [TestCheck]
systematicBvaChecks =
  [ TestCheck "T2.BVA.Invalid" Tier2 "0c" "Systematic invalid CLI parameter rejections across examples without creating --output-dir" $ \env -> do
      let cases =
            [ ("mandelbrot", ["--width", "0"])
            , ("mandelbrot", ["--height", "0"])
            , ("mandelbrot", ["--max-iter", "0"])
            , ("pi", ["--samples", "0"])
            , ("pi", ["--samples", "-5"])
            , ("sierpinski", ["--steps", "0"])
            , ("rejection-sampler", ["--trials", "-1"])
            , ("rejection-sampler", ["--prob", "-0.1"])
            , ("rejection-sampler", ["--prob", "1.1"])
            , ("rejection-sampler", ["--prob", "NaN"])
            , ("rejection-sampler", ["--samples", "0"])
            , ("brownian_motion", ["--points-1d", "0"])
            , ("brownian_motion", ["--levels-1d", "0"])
            , ("brownian_motion", ["--grid-2d", "0"])
            , ("brownian_motion", ["--levels-2d", "0"])
            , ("dither", ["--width", "0"])
            , ("dither", ["--height", "0"])
            , ("regression", ["--sigma", "-1"])
            , ("regression", ["--lengthscale", "0"])
            , ("regression", ["--rbf-lambda", "-0.1"])
            , ("regression", ["--basis-lambda", "-1"])
            , ("regression", ["--sigma", "NaN"])
            , ("particle-swarm-optimizer", ["--objective", "invalid"])
            , ("sgd", ["--step-size", "0"])
            , ("sgd", ["--decay", "-0.1"])
            , ("sgd", ["--decay", "1.0"])
            , ("sgd", ["--steps", "0"])
            , ("sgd", ["--noise-sigma", "-1"])
            , ("nn", ["--lr", "0"])
            , ("nn", ["--steps", "0"])
            , ("nn", ["--weight-decay", "-1"])
            , ("nn", ["--lr", "NaN"])
            , ("manifold-gradients", ["--step-size", "0"])
            , ("manifold-gradients", ["--steps", "0"])
            , ("manifold-gradients", ["--step-size", "Inf"])
            , ("bfgs", ["--gtol", "0"])
            , ("bfgs", ["--max-iters", "0"])
            , ("bfgs", ["--max-ls", "0"])
            , ("bfgs", ["--l2", "-1"])
            , ("mcmc", ["--samples", "1"])
            , ("mcmc", ["--burn-in", "-1"])
            , ("mcmc", ["--nsteps", "0"])
            , ("mcmc", ["--dt", "0"])
            , ("mcmc", ["--mh-scale", "0"])
            , ("particle-filter", ["--particles", "0"])
            , ("particle-filter", ["--steps", "0"])
            , ("particle-filter", ["--process-noise", "-1"])
            , ("particle-filter", ["--obs-noise", "0"])
            , ("mcts", ["--simulations", "0"])
            , ("mcts", ["--exploration", "NaN"])
            , ("mcts", ["--exploration", "Inf"])
            , ("levenshtein-distance", ["--dict", "/nonexistent/janus_e2e_missing_dict.txt"])
            , ("raytrace", ["--width", "0"])
            , ("raytrace", ["--samples", "0"])
            , ("raytrace", ["--bounces", "0"])
            , ("raytrace", ["--max-steps", "0"])
            , ("schrodinger", ["--grid", "3"])
            , ("schrodinger", ["--grid", "6"])
            , ("schrodinger", ["--domain", "0"])
            , ("schrodinger", ["--dt", "0"])
            , ("schrodinger", ["--steps", "0"])
            , ("schrodinger", ["--barrier", "-1"])
            , ("md", ["--particles", "1"])
            , ("md", ["--box", "0"])
            , ("md", ["--dt", "0"])
            , ("md", ["--steps", "4"])
            , ("md", ["--temp", "-1"])
            ]
      statuses <- forM cases $ \(slug, badArgs) ->
        withTempDir ("janus-e2e-bva-inv-" ++ slug) $ \tmpDir -> do
          let outDir = tmpDir </> "uncreated_out"
              cacheDir = tmpDir </> "cache"
          createDirectoryIfMissing True cacheDir
          res <- runBinaryRaw env Nothing slug (["--output-dir", outDir, "--cache-dir", cacheDir] ++ badArgs)
          outCreated <- doesDirectoryExist outDir
          pure $ case res of
            Left err -> Fail (slug ++ " " ++ unwords badArgs ++ ": " ++ err)
            Right rr ->
              assertAll
                [ assertBool (slug ++ " accepted invalid args: " ++ unwords badArgs) (rrExitCode rr /= ExitSuccess)
                , assertBool (slug ++ " created --output-dir on invalid args: " ++ unwords badArgs) (not outCreated)
                ]
      pure (assertAll statuses)
  , TestCheck "T2.BVA.Minimal" Tier2 "0c" "Minimal valid boundary CLI configurations execute cleanly with finite outputs across examples" $ \env -> do
      let minCases =
            [ ("mandelbrot", ["--width", "8", "--height", "8", "--max-iter", "1"])
            , ("pi", ["--samples", "10"])
            , ("sierpinski", ["--steps", "5"])
            , ("rejection-sampler", ["--trials", "0", "--prob", "0.0", "--samples", "10"])
            , ("brownian_motion", ["--points-1d", "1", "--levels-1d", "1", "--grid-2d", "1", "--levels-2d", "1"])
            , ("dither", ["--width", "4", "--height", "4"])
            , ("regression", ["--sigma", "0.0", "--lengthscale", "0.1", "--rbf-lambda", "0.01", "--basis-lambda", "0.0"])
            , ("particle-swarm-optimizer", ["--objective", "sphere"])
            , ("sgd", ["--step-size", "0.01", "--decay", "0.0", "--steps", "1", "--noise-sigma", "0.0"])
            , ("nn", ["--lr", "0.05", "--steps", "2", "--weight-decay", "0.0"])
            , ("manifold-gradients", ["--step-size", "0.05", "--steps", "2"])
            , ("bfgs", ["--gtol", "1e-4", "--max-iters", "2", "--max-ls", "2", "--l2", "0.0"])
            , ("mcmc", ["--samples", "2", "--burn-in", "0", "--nsteps", "1", "--dt", "0.1", "--mh-scale", "0.5"])
            , ("particle-filter", ["--particles", "4", "--steps", "2", "--process-noise", "0.0", "--obs-noise", "0.1"])
            , ("mcts", ["--simulations", "1", "--exploration", "0.0"])
            , ("levenshtein-distance", ["--string-a", "", "--string-b", ""])
            , ("raytrace", ["--width", "4", "--height", "4", "--samples", "1", "--bounces", "1", "--max-steps", "8"])
            , ("fluidsim", ["--width", "4", "--height", "4", "--steps", "1", "--inject-steps", "0", "--jacobi-iters", "1", "--dt", "0.01", "--force", "0.0"])
            , ("schrodinger", ["--grid", "4", "--steps", "1", "--dt", "0.01", "--domain", "4.0", "--barrier", "0.0"])
            , ("md", ["--particles", "2", "--steps", "5", "--dt", "0.001", "--box", "6.4", "--temp", "0.0"])
            ]
      statuses <- forM minCases $ \(slug, args) -> do
        res <- runExample env slug args
        pure $ case res of
          Left err -> Fail (slug ++ " minimal: " ++ err)
          Right (rr, arts) -> case checkExitAndFinite rr of
            Left err -> Fail (slug ++ " minimal: " ++ err)
            Right sd ->
              let hasAny = not (null (sdAllNumbers sd)) || not (null (laPngs arts ++ laPpms arts ++ laSvgs arts ++ laCsvs arts))
               in assertBool (slug ++ " minimal produced empty output") hasAny
      pure (assertAll statuses)
  ]
