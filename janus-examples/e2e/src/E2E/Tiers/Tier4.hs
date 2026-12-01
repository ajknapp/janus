{-# LANGUAGE OverloadedStrings #-}

module E2E.Tiers.Tier4
  ( tier4Checks
  ) where

import Data.Char (toLower)
import Data.List (find, isInfixOf)
import E2E.Parsers
  ( CsvTable(..)
  , ImageStats(..)
  , StdoutData(..)
  , csvCol
  , csvColByIdx
  , decodeAllImages
  , imgChannels
  , imgHeight
  , imgIntensityAt
  , imgStats
  , imgWidth
  , lookupKeyFuzzy
  )
import E2E.Runner (runExample)
import E2E.Tiers.Tier1 (checkExitAndFinite, decodeAllCsvs, extractMcmcStats, lookupApproxE, meanList)
import E2E.Types
  ( CheckStatus(..)
  , LoadedArtifacts(..)
  , LoadedFile(..)
  , TestCheck(..)
  , TestEnv
  , Tier(..)
  , assertAll
  , assertBool
  )

withBackendC :: TestEnv -> String -> ((StdoutData, LoadedArtifacts) -> CheckStatus) -> IO CheckStatus
withBackendC env slug k = do
  res <- runExample env slug ["--backend", "c"]
  pure $ case res of
    Left err -> Fail err
    Right (rr, arts) ->
      case checkExitAndFinite rr of
        Left err -> Fail err
        Right sd -> k (sd, arts)

tier4Checks :: [TestCheck]
tier4Checks =
  [ TestCheck "T4.Raytrace" Tier4 "raytrace" "Full 250x250 RGB Cornell box lighting, colorfulness > 25, uniqueColors > 200" $ \env ->
      withBackendC env "raytrace" $ \(_, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right [] -> Fail "No raytrace image emitted"
          Right ((_, img) : _) ->
            let w = imgWidth img
                h = imgHeight img
                ch = imgChannels img
                st = imgStats img
                (vr, vg, vb) = stVarRGB st
                maxVar = max vr (max vg vb)
                topMean = meanList [imgIntensityAt img x y | y <- [0 .. h `div` 5], x <- [w `div` 4 .. (3 * w) `div` 4]]
                botCorner = meanList [imgIntensityAt img x y | y <- [h - h `div` 8 .. h - 1], x <- [0 .. w `div` 8]]
             in assertAll
                  [ assertBool ("Expected >= 250x250x3, got " ++ show (w, h, ch)) (w >= 250 && h >= 250 && ch >= 3)
                  , assertBool ("stChannelColorfulness <= 25: " ++ show (stChannelColorfulness st)) (stChannelColorfulness st > 25.0)
                  , assertBool ("stUniqueColors <= 200: " ++ show (stUniqueColors st)) (stUniqueColors st > 200)
                  , assertBool ("RGB variance <= 0.01: " ++ show maxVar) (maxVar > 0.01)
                  , assertBool ("Top light not brighter than bottom corner: " ++ show (topMean, botCorner)) (topMean > botCorner)
                  ]
  , TestCheck "T4.MCMC" Tier4 "mcmc" "Full-scale HMC resolves anisotropic 2D Gaussian (mu=[1.5,2.5], cov=diag(1.0,0.05))" $ \env ->
      withBackendC env "mcmc" $ \(sd, _) ->
        case extractMcmcStats sd of
          Just (m0, m1, c00, c01, _, c11) ->
            assertAll
              [ assertBool ("mu_0 out of [1.5+-0.18]: " ++ show m0) (abs (m0 - 1.5) <= 0.18)
              , assertBool ("mu_1 out of [2.5+-0.06]: " ++ show m1) (abs (m1 - 2.5) <= 0.06)
              , assertBool ("cov_00 out of [1.0+-0.25]: " ++ show c00) (abs (c00 - 1.0) <= 0.25)
              , assertBool ("cov_11 out of [0.05+-0.02]: " ++ show c11) (abs (c11 - 0.05) <= 0.02)
              , assertBool ("|cov_01| >= 0.08: " ++ show c01) (abs c01 < 0.08)
              ]
          Nothing -> Fail "Could not parse MCMC mean vector and 2x2 covariance matrix"
  , TestCheck "T4.Fluidsim" Tier4 "fluidsim" "Multi-step advection/projection stability, both 64x64 PNGs, divergence < 1e-3, dye conservation < 1e-12" $ \env ->
      withBackendC env "fluidsim" $ \(sd, arts) ->
        case decodeAllImages arts of
          Left err -> Fail err
          Right imgs -> case imgs of
            ((_, img) : _) | length imgs >= 2 ->
              let st = imgStats img
                  dimsOk =
                    assertAll
                      [ assertBool
                          ("PNG " ++ lfRelPath lf ++ " dimensions < 64x64: " ++ show (imgWidth im, imgHeight im))
                          (imgWidth im >= 64 && imgHeight im >= 64)
                      | (lf, im) <- imgs
                      ]
                  divOk = case (lookupKeyFuzzy ["pre_projection_div"] sd, lookupKeyFuzzy ["divergence"] sd) of
                    (Just (preD : _), Just (postD : _)) ->
                      assertAll
                        [ assertBool ("Post-projection div >= 1e-3: " ++ show postD) (abs postD < 1e-3)
                        , assertBool ("Projection failed to reduce divergence: pre=" ++ show preD ++ ", post=" ++ show postD) (preD > postD)
                        ]
                    _ -> Fail "Missing pre_projection_div or divergence metric"
                  massOk = case lookupKeyFuzzy ["dye_mass_post_inject"] sd of
                    Just (m : _) -> assertBool ("dye_mass_post_inject <= 0: " ++ show m) (m > 0.0)
                    _ -> Fail "Missing dye_mass_post_inject metric"
                  driftOk = case lookupKeyFuzzy ["conservation_rel_drift"] sd of
                    Just (d : _) -> assertBool ("conservation_rel_drift >= 1e-12: " ++ show d) (abs d < 1e-12)
                    _ -> Fail "Missing conservation_rel_drift metric"
               in assertAll
                    [ dimsOk
                    , assertBool ("Variance <= 0.002: " ++ show (stVarLuma st)) (stVarLuma st > 0.002)
                    , assertBool ("Unique colors <= 30: " ++ show (stUniqueColors st)) (stUniqueColors st > 30)
                    , divOk
                    , massOk
                    , driftOk
                    ]
            _ -> Fail ("Expected >= 2 fluidsim PNGs (dye & vorticity), got " ++ show (length imgs))
  , TestCheck "T4.Schrodinger" Tier4 "schrodinger" "Multi-step 2D split-step FFT evolution, all 3 PNGs, norm_drift < 1e-10, and schrodinger_norm.csv" $ \env ->
      withBackendC env "schrodinger" $ \(sd, arts) ->
        let imgOk = case decodeAllImages arts of
              Left err -> Fail err
              Right imgs -> case imgs of
                ((_, img) : _) | length imgs >= 3 ->
                  let st = imgStats img
                   in assertAll
                        [ assertAll
                            [ assertBool
                                ("PNG " ++ lfRelPath lf ++ " dimensions < 64x64: " ++ show (imgWidth im, imgHeight im))
                                (imgWidth im >= 64 && imgHeight im >= 64)
                            | (lf, im) <- imgs
                            ]
                        , assertBool ("Variance <= 0.001: " ++ show (stVarLuma st)) (stVarLuma st > 0.001)
                        , assertBool ("Unique colors <= 20: " ++ show (stUniqueColors st)) (stUniqueColors st > 20)
                        ]
                _ -> Fail ("Expected >= 3 schrodinger PNGs, got " ++ show (length imgs))
            normOk = case lookupKeyFuzzy ["norm_err", "norm_drift"] sd of
              Just (d : _) -> assertBool ("Norm drift >= 1e-10: " ++ show d) (abs d < 1e-10)
              _ -> Fail "Missing Schrodinger norm_drift metric"
            csvOk = case decodeAllCsvs arts of
              Left err -> Fail err
              Right tables ->
                case find (\(lf, _) -> "norm" `isInfixOf` map toLower (lfRelPath lf)) tables of
                  Nothing -> Fail "Missing schrodinger_norm.csv"
                  Just (_, tbl) ->
                    case (csvCol "norm" tbl, csvCol "norm_drift" tbl) of
                      (Right ns@(n0 : _), Right ds) ->
                        assertAll
                          [ assertBool ("Expected 11 data rows in schrodinger_norm.csv, got " ++ show (length ns)) (length ns == 11)
                          , assertBool "schrodinger_norm.csv norm_drift >= 1e-10" (all (\d -> abs d < 1e-10) ds)
                          , assertBool "schrodinger_norm.csv norm drifted >= 1e-10" (all (\n -> abs (n - n0) / max 1.0 (abs n0) < 1e-10) ns)
                          ]
                      (Left e, _) -> Fail e
                      (_, Left e) -> Fail e
                      (Right [], _) -> Fail "Empty schrodinger_norm.csv"
         in assertAll [imgOk, normOk, csvOk]
  , TestCheck "T4.NN" Tier4 "nn" "MLP + ReLU + softmax cross-entropy converges to > 90% accuracy and loss < 0.25" $ \env ->
      withBackendC env "nn" $ \(sd, _) ->
        let accCheck = case lookupKeyFuzzy ["accuracy", "acc"] sd of
              Just xs@(_ : _) ->
                let a = last xs
                    acc = if a > 1.5 then a / 100.0 else a
                 in assertBool ("Accuracy < 0.90: " ++ show acc) (acc >= 0.90)
              _ -> Fail "Missing NN accuracy"
            lossCheck = case lookupKeyFuzzy ["final_loss", "final loss", "loss"] sd of
              Just xs@(_ : _) ->
                let l = last xs
                 in assertBool ("Final loss out of [0, 0.25): " ++ show l) (l >= 0.0 && l < 0.25)
              _ -> Fail "Missing NN loss"
         in assertAll [accCheck, lossCheck]
  , TestCheck "T4.MCTS" Tier4 "mcts" "Full UCT search: root_visits == child_visits_sum, forced_win=2, forced_block=8, and CSV invariants" $ \env ->
      withBackendC env "mcts" $ \(sd, arts) ->
        let rootCheck = case (lookupKeyFuzzy ["root_visits"] sd, lookupKeyFuzzy ["child_visits_sum"] sd) of
              (Just (rv : _), Just (csum : _)) ->
                assertAll
                  [ assertBool ("Root visits < 50: " ++ show rv) (rv >= 50)
                  , assertBool ("root_visits /= child_visits_sum: " ++ show (rv, csum)) (abs (rv - csum) < 1e-6)
                  ]
              _ -> Fail "Missing MCTS root_visits or child_visits_sum metric"
            winCheck = case lookupKeyFuzzy ["forced_win_move"] sd of
              Just (m : _) -> assertBool ("forced_win_move /= 2: " ++ show m) (abs (m - 2.0) < 1e-6)
              _ -> Fail "Missing MCTS forced_win_move metric"
            blkCheck = case lookupKeyFuzzy ["forced_block_move"] sd of
              Just (m : _) -> assertBool ("forced_block_move /= 8: " ++ show m) (abs (m - 8.0) < 1e-6)
              _ -> Fail "Missing MCTS forced_block_move metric"
            qCheck = case lookupKeyFuzzy ["q_val", "q-value", "win_rate", "value"] sd of
              Just xs@(_ : _) -> assertBool "Q-value out of [-1,1]" (all (\q -> q >= -1.0001 && q <= 1.0001) xs)
              _ -> Fail "Missing MCTS Q-value / win_rate / value metric"
            csvCheck = case decodeAllCsvs arts of
              Left err -> Fail err
              Right tables ->
                let childCsv = find (\(lf, _) -> "children" `isInfixOf` map toLower (lfRelPath lf)) tables
                    traceCsv = find (\(lf, _) -> "trace" `isInfixOf` map toLower (lfRelPath lf)) tables
                    cOk = case (childCsv, lookupKeyFuzzy ["root_visits"] sd) of
                      (Just (_, tbl), Just (rv : _)) ->
                        case (csvCol "visits" tbl, csvCol "q_val" tbl) of
                          (Right vs, Right qs) ->
                            assertAll
                              [ assertBool ("Expected 9 root children rows, got " ++ show (length vs)) (length vs == 9)
                              , assertBool ("CSV child visit sum /= root_visits: " ++ show (sum vs, rv)) (abs (sum vs - rv) < 1e-6)
                              , assertBool "CSV q_val out of [-1, 1]" (all (\q -> q >= -1.0001 && q <= 1.0001) qs)
                              ]
                          (Left e, _) -> Fail e
                          (_, Left e) -> Fail e
                      (Nothing, _) -> Fail "Missing mcts_root_children.csv"
                      (_, _) -> Fail "Missing root_visits for CSV comparison"
                    tOk = case traceCsv of
                      Just (_, tbl) ->
                        case (csvCol "simulation" tbl, csvCol "root_visits" tbl) of
                          (Right sims, Right rvs) ->
                            assertAll
                              [ assertBool ("Expected 20 trace rows, got " ++ show (length sims)) (length sims == 20)
                              , assertBool "Trace simulation column not monotonic" (and (zipWith (<=) sims (drop 1 sims)))
                              , assertBool "Trace root_visits column not monotonic" (and (zipWith (<=) rvs (drop 1 rvs)))
                              ]
                          (Left e, _) -> Fail e
                          (_, Left e) -> Fail e
                      Nothing -> Fail "Missing mcts_trace.csv"
                 in assertAll [cOk, tOk]
         in assertAll [rootCheck, winCheck, blkCheck, qCheck, csvCheck]
  , TestCheck "T4.MD" Tier4 "md" "NVE Velocity-Verlet energy_drift < 5e-3, momentum_err < 1e-10, and md_energy/md_positions CSV validation" $ \env ->
      withBackendC env "md" $ \(sd, arts) ->
        case decodeAllCsvs arts of
          Left err -> Fail err
          Right tables ->
            let driftCheck = case lookupKeyFuzzy ["energy_drift", "rel_drift", "drift"] sd of
                  Just xs@(_ : _) -> assertBool ("MD energy drift >= 5e-3: " ++ show (last xs)) (abs (last xs) < 5e-3)
                  _ -> Fail "Missing MD energy_drift metric"
                momCheck = case lookupKeyFuzzy ["momentum_err", "p_err", "momentum_drift", "momentum"] sd of
                  Just xs@(_ : _) -> assertBool ("Momentum error >= 1e-10: " ++ show (last xs)) (abs (last xs) < 1e-10)
                  _ -> Fail "Missing MD momentum_err metric"
                kCheck = case lookupKeyFuzzy ["kinetic", "ke"] sd of
                  Just xs@(_ : _) -> assertBool "Kinetic energy not positive" (all (>= -1e-9) xs && any (> 0.0) xs)
                  _ -> Fail "Missing MD kinetic_energy metric"
                eCsvCheck = case find (\(lf, _) -> "energy" `isInfixOf` map toLower (lfRelPath lf)) tables of
                  Nothing -> Fail "Missing md_energy.csv"
                  Just (_, tbl) ->
                    case (csvCol "total_energy" tbl, csvCol "momentum_err" tbl, csvCol "kinetic_energy" tbl) of
                      (Right (e0 : es), Right ps, Right ks) ->
                        let maxD = maximum (0.0 : [abs (e - e0) / max 1.0 (abs e0) | e <- es])
                         in assertAll
                              [ assertBool ("Expected 161 rows in md_energy.csv, got " ++ show (length (e0 : es))) (length (e0 : es) == 161)
                              , assertBool ("md_energy.csv energy drift >= 5e-3: " ++ show maxD) (maxD < 5e-3)
                              , assertBool "md_energy.csv momentum_err >= 1e-10" (all (\p -> abs p < 1e-10) ps)
                              , assertBool "md_energy.csv kinetic_energy negative" (all (>= 0.0) ks && any (> 0.0) ks)
                              ]
                      (Left e, _, _) -> Fail e
                      (_, Left e, _) -> Fail e
                      (_, _, Left e) -> Fail e
                      (Right [], _, _) -> Fail "Empty md_energy.csv"
                pCsvCheck = case find (\(lf, _) -> "position" `isInfixOf` map toLower (lfRelPath lf)) tables of
                  Nothing -> Fail "Missing md_positions.csv"
                  Just (_, tbl) ->
                    case (csvCol "x" tbl, csvCol "y" tbl, csvCol "vx" tbl, csvCol "vy" tbl) of
                      (Right xs, Right ys, Right _, Right _) ->
                        assertAll
                          [ assertBool ("Expected 16 rows in md_positions.csv, got " ++ show (length xs)) (length xs == 16)
                          , assertBool "md_positions.csv x out of [0, 6.4)" (all (\v -> v >= 0.0 && v < 6.4) xs)
                          , assertBool "md_positions.csv y out of [0, 6.4)" (all (\v -> v >= 0.0 && v < 6.4) ys)
                          ]
                      (Left e, _, _, _) -> Fail e
                      (_, Left e, _, _) -> Fail e
                      (_, _, Left e, _) -> Fail e
                      (_, _, _, Left e) -> Fail e
             in assertAll [driftCheck, momCheck, kCheck, eCsvCheck, pCsvCheck]
  , TestCheck "T4.BFGS" Tier4 "bfgs" "Rosenbrock [10,10]->[1,1] (< 1e-3), f < 1e-6, logreg_grad < 0.01, logreg_accuracy > 0.85, and CSV convergence" $ \env ->
      withBackendC env "bfgs" $ \(sd, arts) ->
        let vecCheck = case sdVectors sd of
              (v : _) | length v >= 2 ->
                let dist = sqrt ((v !! 0 - 1.0) ^ (2 :: Int) + (v !! 1 - 1.0) ^ (2 :: Int))
                    rosen = (1.0 - v !! 0) ^ (2 :: Int) + 100.0 * (v !! 1 - (v !! 0) ^ (2 :: Int)) ^ (2 :: Int)
                 in assertAll
                      [ assertBool ("||x* - [1,1]|| >= 1e-3: " ++ show dist) (dist < 1e-3)
                      , assertBool ("Rosenbrock f(x*) >= 1e-6: " ++ show rosen) (rosen < 1e-6)
                      ]
              _ ->
                case sdPairs sd of
                  ((x0, x1) : _) ->
                    let dist = sqrt ((x0 - 1.0) ^ (2 :: Int) + (x1 - 1.0) ^ (2 :: Int))
                        rosen = (1.0 - x0) ^ (2 :: Int) + 100.0 * (x1 - x0 ^ (2 :: Int)) ^ (2 :: Int)
                     in assertAll
                          [ assertBool ("||x* - (1,1)|| >= 1e-3: " ++ show dist) (dist < 1e-3)
                          , assertBool ("Rosenbrock f(x*) >= 1e-6: " ++ show rosen) (rosen < 1e-6)
                          ]
                  _ -> Fail "Missing Rosenbrock x* vector/pair"
            logregGradCheck = case lookupKeyFuzzy ["logreg_grad"] sd of
              Just xs@(_ : _) -> assertBool ("logreg_grad >= 0.01: " ++ show (last xs)) (last xs < 0.01)
              _ -> Fail "Missing logreg_grad metric"
            logregAccCheck = case lookupKeyFuzzy ["logreg_accuracy"] sd of
              Just xs@(_ : _) -> assertBool ("logreg_accuracy <= 0.85: " ++ show (last xs)) (last xs > 0.85)
              _ -> Fail "Missing logreg_accuracy metric"
            csvCheck = case decodeAllCsvs arts of
              Left err -> Fail err
              Right tables ->
                let rbCsv = find (\(lf, _) -> "bfgs" `isInfixOf` map toLower (lfRelPath lf)) tables
                    lrCsv = find (\(lf, _) -> "logreg" `isInfixOf` map toLower (lfRelPath lf)) tables
                    checkTrace lbl mTbl = case mTbl of
                      Nothing -> Fail ("Missing " ++ lbl ++ " convergence CSV")
                      Just (_, tbl) -> case (csvCol "loss" tbl, csvCol "grad_norm" tbl) of
                        (Right ls@(l0 : _), Right gs) ->
                          assertAll
                            [ assertBool (lbl ++ " CSV has < 5 rows: " ++ show (length ls)) (length ls >= 5)
                            , assertBool (lbl ++ " CSV loss did not decrease: " ++ show (l0, last ls)) (last ls < l0)
                            , assertBool (lbl ++ " CSV final grad_norm >= 0.01: " ++ show (last gs)) (last gs < 0.01)
                            ]
                        (Left e, _) -> Fail e
                        (_, Left e) -> Fail e
                        (Right [], _) -> Fail (lbl ++ " CSV empty")
                 in assertAll [checkTrace "bfgs_convergence.csv" rbCsv, checkTrace "logreg_convergence.csv" lrCsv]
         in assertAll [vecCheck, logregGradCheck, logregAccCheck, csvCheck]
  , TestCheck "T4.ODE" Tier4 "ode-integrator" "Adaptive dopri5 |approx_e - e| < 1e-5, oscillator energy within 1e-4 of 0.5, and CSVs valid" $ \env ->
      withBackendC env "ode-integrator" $ \(sd, arts) ->
        let eExact = exp 1.0
            cands = maybe (sdAllNumbers sd) id (lookupApproxE sd)
            eOk = assertBool ("|approx_e - e| >= 1e-5 in " ++ show cands) (any (\v -> abs (v - eExact) < 1e-5) cands)
            expErrOk = case lookupKeyFuzzy ["exp_abs_err"] sd of
              Just (d : _) -> assertBool ("exp_abs_err >= 1e-5: " ++ show d) (abs d < 1e-5)
              _ -> Fail "Missing exp_abs_err metric"
            oscOk = case lookupKeyFuzzy ["energy_err", "energy_drift", "drift"] sd of
              Just (d : _) -> assertBool ("Oscillator drift >= 1e-4: " ++ show d) (abs d < 1e-4)
              _ -> Fail "Missing oscillator energy_drift metric"
            csvOk = case decodeAllCsvs arts of
              Left err -> Fail err
              Right tables ->
                let expCsv = find (\(lf, _) -> "exponential" `isInfixOf` map toLower (lfRelPath lf)) tables
                    harmCsv = find (\(lf, _) -> "harmonic" `isInfixOf` map toLower (lfRelPath lf)) tables
                    expC = case expCsv of
                      Nothing -> Fail "Missing ode_exponential.csv"
                      Just (_, tbl) -> case csvCol "abs_err" tbl of
                        Right errs@(_ : _) ->
                          assertAll
                            [ assertBool ("Expected 1 data row in ode_exponential.csv, got " ++ show (length errs)) (length errs == 1)
                            , assertBool ("ode_exponential.csv abs_err >= 1e-5: " ++ show errs) (all (\e -> abs e < 1e-5) errs)
                            ]
                        Left e -> Fail e
                        Right [] -> Fail "Empty ode_exponential.csv"
                    harmC = case harmCsv of
                      Nothing -> Fail "Missing ode_harmonic.csv"
                      Just (_, tbl) -> case (csvCol "t" tbl, csvCol "energy" tbl) of
                        (Right ts, Right es) ->
                          assertAll
                            [ assertBool ("Expected 101 data rows in ode_harmonic.csv, got " ++ show (length es)) (length es == 101)
                            , assertBool "ode_harmonic.csv t not monotonic" (and (zipWith (<=) ts (drop 1 ts)))
                            , assertBool "ode_harmonic.csv energy drifted > 1e-4 from 0.5" (all (\e -> abs (e - 0.5) < 1e-4) es)
                            ]
                        (Left e, _) -> Fail e
                        (_, Left e) -> Fail e
                 in assertAll [expC, harmC]
         in assertAll [eOk, expErrOk, oscOk, csvOk]
  , TestCheck "T4.ParticleFilter" Tier4 "particle-filter" "Full SMC tracking: filtered_RMSE < 0.85 * obs_RMSE" $ \env ->
      withBackendC env "particle-filter" $ \(sd, arts) ->
        case (lookupKeyFuzzy ["filtered_rmse", "filter_rmse", "filtered rmse"] sd, lookupKeyFuzzy ["obs_rmse", "observation_rmse", "obs rmse"] sd) of
          (Just (fr : _), Just (obsr : _)) ->
            assertBool ("filtered_RMSE >= 0.85 * obs_RMSE: " ++ show (fr, obsr)) (fr < 0.85 * obsr)
          _ ->
            case decodeAllCsvs arts of
              Left csvErr -> Fail csvErr
              Right ((_, tbl) : _) | length (csvHeaders tbl) >= 4 ->
                case (csvColByIdx 1 tbl, csvColByIdx 2 tbl, csvColByIdx 3 tbl) of
                  (Right tr, Right ob, Right fl) ->
                    let obsR = sqrt (meanList [(a - b) ^ (2 :: Int) | (a, b) <- zip tr ob])
                        fltR = sqrt (meanList [(a - b) ^ (2 :: Int) | (a, b) <- zip tr fl])
                     in assertBool ("filtered_RMSE >= 0.85 * obs_RMSE: " ++ show (fltR, obsR)) (fltR < 0.85 * obsR)
                  (Left e, _, _) -> Fail e
                  (_, Left e, _) -> Fail e
                  (_, _, Left e) -> Fail e
              Right _ -> Fail "Missing particle-filter RMSE metrics and trajectory CSV"
  ]
