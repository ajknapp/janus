{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Bayesian Factor Graph Inference & Viterbi MAP Decoding via Polymorphic
-- Semiring Tensor Contractions in @Janus.Tensor@.
--
-- Exercises three built-in commutative semirings over the /exact same/
-- 8-factor hypergraph (4 unary potentials, 3 pairwise chain couplings, and 1
-- 3-way ternary clique factor over @4@ discrete latent variables with @6@
-- states each):
--
-- 1. __@LogSR@ @(logaddexp, +)@__: exact log-partition function @log Z@ and
--    exact single-variable log-marginals via open-axis contractions.
-- 2. __Reverse-mode HKD AD through @NContract \@LogSR@__: differentiates
--    @log Z@ jointly w.r.t. all unary, pairwise, and ternary clique potentials
--    packed in the 'FTraversable' HKD record 'FactorPotentials', returning
--    exact node, edge, and clique marginals in ONE 'valueAndGrad' pass!
-- 3. __@TropicalMaxSR@ @(max, +)@__: exact Viterbi / MAP joint score and
--    max-marginals @M_t(s) = max_{x_{-t}} log P~(x_t = s, x_{-t})@ to decode
--    the exact MAP assignment @x*@.
-- 4. __@StandardSR@ @(+, *)@__: exact probability-space partition function @Z@
--    on exponentiated potentials, verifying @log Z_StandardSR == log Z_LogSR@.
module Janus.Examples.FactorGraph
  ( NNodes,
    NStates,
    FactorPotentials (..),
    FactorGraphConfig (..),
    defaultFactorGraphConfig,
    FactorGraphPotentials (..),
    generatePotentials,
    FactorGraphResult (..),
    contractFactorGraph,
    contractNodeMarginals,
    logPartitionAndAdMarginals,
    bruteForceOracle,
    runFactorGraph,
    runWith,
    run,
  )
where

import Control.Monad (when)
import qualified Data.Kind as K
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeLineSVGWith, writeStringCSV)
import Janus.Tensor
  ( Axis,
    Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxTerm,
    IxUnit,
    LogSR,
    MatrixTab,
    StandardSR,
    Tensor3Tab,
    TensorSemiring,
    TropicalMaxSR,
    VectorTab,
    contractScalarWith,
    contractWith,
    emptyDimEnv,
    forIx,
    ind,
    select,
    sumOver,
    (!),
    (.*),
    (.==),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    unAD,
    valueAndGrad,
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NNodes = 4

type NStates = 6

data FactorGraphConfig = FactorGraphConfig
  { fgCoupling :: !Double,
    fgTernaryStrength :: !Double
  }
  deriving (Eq, Show)

defaultFactorGraphConfig :: FactorGraphConfig
defaultFactorGraphConfig =
  FactorGraphConfig
    { fgCoupling = 0.85,
      fgTernaryStrength = 0.60
    }

-- | Structured HKD container holding all factor-graph log-potentials (unaries,
-- pairwise couplings, and the 3-way ternary clique) for joint marginal
-- inference via single-pass 'valueAndGrad'.
data FactorPotentials (f :: K.Type -> K.Type) = FactorPotentials
  { fpUnaries :: !(f (MatrixTab NNodes NStates (Expr Double))),
    fpPsi01 :: !(f (MatrixTab NStates NStates (Expr Double))),
    fpPsi12 :: !(f (MatrixTab NStates NStates (Expr Double))),
    fpPsi23 :: !(f (MatrixTab NStates NStates (Expr Double))),
    fpTheta012 :: !(f (Tensor3Tab NStates NStates NStates (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor FactorPotentials where ffmap = ffmapDefault

instance FFoldable FactorPotentials where ffoldMap = ffoldMapDefault

instance FTraversable FactorPotentials where ftraverse = gftraverse

instance FZip FactorPotentials where fzipWith = gfzipWith

data FactorGraphPotentials = FactorGraphPotentials
  { fgpUnaries :: !(VS.Vector Double), -- [4, 6]
    fgpPsi01 :: !(VS.Vector Double), -- [6, 6]
    fgpPsi12 :: !(VS.Vector Double), -- [6, 6]
    fgpPsi23 :: !(VS.Vector Double), -- [6, 6]
    fgpTheta012 :: !(VS.Vector Double) -- [6, 6, 6]
  }
  deriving (Eq, Show)

data FactorGraphResult = FactorGraphResult
  { fgrLogZ :: !Double,
    fgrLogZStandard :: !Double,
    fgrOracleLogZ :: !Double,
    fgrMapScore :: !Double,
    fgrOracleMapScore :: !Double,
    fgrMapStates :: ![Int],
    fgrOracleMapStates :: ![Int],
    fgrMarginalsContract :: !(VS.Vector Double), -- [4, 6]
    fgrMarginalsAD :: !(VS.Vector Double), -- [4, 6]
    fgrMaxMarginals :: !(VS.Vector Double), -- [4, 6]
    fgrMaxAdErr :: !Double,
    fgrMaxOracleMargErr :: !Double,
    fgrMaxMapConsistErr :: !Double
  }
  deriving (Eq, Show)

-- | Deterministic synthetic log-potentials for the 4-node, 6-state factor graph.
generatePotentials :: Word64 -> FactorGraphConfig -> FactorGraphPotentials
generatePotentials seed cfg =
  let g0 = mkSMGen seed
      sampleN (n :: Int) g = go n g []
        where
          go 0 cur acc = (reverse acc, cur)
          go k cur acc =
            let (u, cur') = nextDouble cur
             in go (k - 1) cur' ((2.0 * u - 1.0) : acc)
      (uRaw, g1) = sampleN (4 * 6) g0
      (p01Raw, g2) = sampleN (6 * 6) g1
      (p12Raw, g3) = sampleN (6 * 6) g2
      (p23Raw, g4) = sampleN (6 * 6) g3
      (thRaw, _) = sampleN (6 * 6 * 6) g4
      -- Add gentle diagonal affinity to pairwise couplings so MAP & marginals are structured.
      addSmooth raw =
        [ val * fgCoupling cfg + if i == j then 0.45 * fgCoupling cfg else -0.15 * abs (fromIntegral (i - j)) * fgCoupling cfg
          | (idx, val) <- zip [0 :: Int ..] raw,
            let (i, j) = idx `quotRem` 6
        ]
      unaries = VS.fromList [1.2 * v | v <- uRaw]
      psi01 = VS.fromList (addSmooth p01Raw)
      psi12 = VS.fromList (addSmooth p12Raw)
      psi23 = VS.fromList (addSmooth p23Raw)
      theta012 = VS.fromList [v * fgTernaryStrength cfg | v <- thRaw]
   in FactorGraphPotentials
        { fgpUnaries = unaries,
          fgpPsi01 = psi01,
          fgpPsi12 = psi12,
          fgpPsi23 = psi23,
          fgpTheta012 = theta012
        }

sliceUnary ::
  Int ->
  MatrixTab NNodes NStates (Expr Double) ->
  VectorTab NStates (Expr Double)
sliceUnary k unaries = forIx (\s -> unaries ! IxPair (IxConst k) s)

-- | Shared 8-factor hypergraph (4 unaries + 3 pairwise couplings + 1 ternary clique).
factorGraph ::
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  Axis (IxFin NStates) ->
  Axis (IxFin NStates) ->
  Axis (IxFin NStates) ->
  Axis (IxFin NStates) ->
  IxTerm Double
factorGraph unaries psi01 psi12 psi23 theta012 x0 x1 x2 x3 =
  ind (sliceUnary 0 unaries) x0
    .* ind (sliceUnary 1 unaries) x1
    .* ind (sliceUnary 2 unaries) x2
    .* ind (sliceUnary 3 unaries) x3
    .* ind psi01 x0 x1
    .* ind psi12 x1 x2
    .* ind psi23 x2 x3
    .* ind theta012 x0 x1 x2

-- | Polymorphic 8-factor hypergraph contraction over any commutative semiring:
--
-- * @\@LogSR@         -> exact log-partition function @log Z@
-- * @\@TropicalMaxSR@ -> exact Viterbi / MAP joint log-score
-- * @\@StandardSR@    -> exact partition function @Z@ (on @exp@-potentials)
contractFactorGraph ::
  forall sr.
  (TensorSemiring sr Double) =>
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  Expr Double
contractFactorGraph unaries psi01 psi12 psi23 theta012 =
  contractScalarWith @sr $
    sumOver $ factorGraph unaries psi01 psi12 psi23 theta012

-- | Open-axis factor-graph contraction leaving variable @nodeIdx@ uncontracted.
--
-- * @\@LogSR@         -> unnormalized log-marginal @log P~(x_k = s)@
-- * @\@TropicalMaxSR@ -> max-marginal @max_{x_{-k}} log P~(x_k = s, x_{-k})@
contractSingleMarginal ::
  forall sr.
  (TensorSemiring sr Double) =>
  Int ->
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  VectorTab NStates (Expr Double)
contractSingleMarginal nodeIdx unaries psi01 psi12 psi23 theta012 =
  let fg = factorGraph unaries psi01 psi12 psi23 theta012
   in contractWith @sr $ \x -> case nodeIdx of
        0 -> sumOver $ \x1 x2 x3 -> fg x x1 x2 x3
        1 -> sumOver $ \x0 x2 x3 -> fg x0 x x2 x3
        2 -> sumOver $ \x0 x1 x3 -> fg x0 x1 x x3
        _ -> sumOver $ \x0 x1 x2 -> fg x0 x1 x2 x

-- | Stack all 4 single-variable unnormalized marginals (or max-marginals) into
-- a single @[4, 6]@ matrix via polymorphic semiring contractions.
contractNodeMarginals ::
  forall sr.
  (TensorSemiring sr Double) =>
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  MatrixTab NNodes NStates (Expr Double)
contractNodeMarginals unaries psi01 psi12 psi23 theta012 =
  let m0 = contractSingleMarginal @sr 0 unaries psi01 psi12 psi23 theta012
      m1 = contractSingleMarginal @sr 1 unaries psi01 psi12 psi23 theta012
      m2 = contractSingleMarginal @sr 2 unaries psi01 psi12 psi23 theta012
      m3 = contractSingleMarginal @sr 3 unaries psi01 psi12 psi23 theta012
   in forIx $ \(IxPair (IxOrd t) s) ->
        select
          (t .== 0)
          (m0 ! s)
          (select (t .== 1) (m1 ! s) (select (t .== 2) (m2 ! s) (m3 ! s)))

-- | Joint log-partition function @log Z@ and exact unary, pairwise, and
-- ternary clique marginal probabilities @P(x_C) = d(log Z) / d(psi_C)@
-- computed in ONE reverse-mode AD pass over 'FactorPotentials'!
logPartitionAndAdMarginals ::
  FactorPotentials ADVal ->
  (Expr Double, FactorPotentials ADVal)
logPartitionAndAdMarginals =
  valueAndGrad $ \(FactorPotentials (ADTab u) (ADTab p01) (ADTab p12) (ADTab p23) (ADTab th)) ->
    contractFactorGraph @LogSR u p01 p12 p23 th

-- | Brute-force enumeration over all @6^4 = 1296@ joint assignments as an
-- independent reference oracle for @log Z@, marginals, and MAP assignment.
bruteForceOracle :: FactorGraphPotentials -> (Double, VS.Vector Double, Double, [Int])
bruteForceOracle fgp =
  let uAt t s = fgpUnaries fgp VS.! (t * 6 + s)
      p01At a b = fgpPsi01 fgp VS.! (a * 6 + b)
      p12At a b = fgpPsi12 fgp VS.! (a * 6 + b)
      p23At a b = fgpPsi23 fgp VS.! (a * 6 + b)
      thAt a b c = fgpTheta012 fgp VS.! ((a * 6 + b) * 6 + c)
      scores =
        [ ( uAt 0 x0 + uAt 1 x1 + uAt 2 x2 + uAt 3 x3
              + p01At x0 x1
              + p12At x1 x2
              + p23At x2 x3
              + thAt x0 x1 x2,
            [x0, x1, x2, x3]
          )
          | x0 <- [0 .. 5],
            x1 <- [0 .. 5],
            x2 <- [0 .. 5],
            x3 <- [0 .. 5]
        ]
      (maxScore, bestAssign) = foldl1 (\a b -> if fst b > fst a then b else a) scores
      logZ = maxScore + log (sum [exp (sc - maxScore) | (sc, _) <- scores])
      margVec =
        VS.fromList
          [ let lse =
                  maxScore
                    + log
                      ( sum
                          [ exp (sc - maxScore)
                            | (sc, xs) <- scores,
                              xs !! t == s
                          ]
                      )
             in exp (lse - logZ)
            | t <- [0 .. 3],
              s <- [0 .. 5]
          ]
   in (logZ, margVec, maxScore, bestAssign)

validateConfig :: FactorGraphConfig -> IO ()
validateConfig cfg = do
  when (isNaN (fgCoupling cfg) || isInfinite (fgCoupling cfg)) $
    ioError (userError "factor-graph: coupling must be finite")
  when (isNaN (fgTernaryStrength cfg) || isInfinite (fgTernaryStrength cfg)) $
    ioError (userError "factor-graph: ternary-strength must be finite")

-- | Execute all semiring contractions and cross-checks on the selected backend.
runFactorGraph :: CommonOpts -> FactorGraphConfig -> IO FactorGraphResult
runFactorGraph opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      fgp = generatePotentials seed cfg
      uVec = fgpUnaries fgp
      p01Vec = fgpPsi01 fgp
      p12Vec = fgpPsi12 fgp
      p23Vec = fgpPsi23 fgp
      thVec = fgpTheta012 fgp

  -- Execute LogSR (log Z + AD marginals + open-axis marginals), TropicalMaxSR
  -- (MAP score + max-marginals), and StandardSR (Z) in ONE multi-output call.
  logZVec :&: margsAD :&: unnormLogMargs :&: mapScoreVec :&: maxMargs :&: zStdVec <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \u p01 p12 p23 th ->
          let pots = FactorPotentials (ADTab u) (ADTab p01) (ADTab p12) (ADTab p23) (ADTab th)
              (lz, gPots) = logPartitionAndAdMarginals pots
              g = unAD (fpUnaries gPots)
              ms = contractFactorGraph @TropicalMaxSR u p01 p12 p23 th
              zs =
                contractFactorGraph @StandardSR
                  (fmap exp u)
                  (fmap exp p01)
                  (fmap exp p12)
                  (fmap exp p23)
                  (fmap exp th)
           in forIx @IxUnit (const lz)
                :&: g
                :&: contractNodeMarginals @LogSR u p01 p12 p23 th
                :&: forIx @IxUnit (const ms)
                :&: contractNodeMarginals @TropicalMaxSR u p01 p12 p23 th
                :&: forIx @IxUnit (const zs)
      )
      uVec
      p01Vec
      p12Vec
      p23Vec
      thVec
  let logZ = logZVec VS.! 0
      mapScore = mapScoreVec VS.! 0
      zStd = zStdVec VS.! 0
      margsContract = VS.map (\lm -> exp (lm - logZ)) unnormLogMargs
      logZStd = log zStd

  -- Decode MAP states from max-marginals and verify global MAP score consistency
  let decodeNode t =
        let row = [(maxMargs VS.! (t * 6 + s), s) | s <- [0 .. 5]]
            (bestVal, bestState) = foldl1 (\a b -> if fst b > fst a then b else a) row
         in (bestVal, bestState)
      decoded = map decodeNode [0 .. 3]
      mapStates = map snd decoded
      maxMapConsistErr = maximum [abs (v - mapScore) | (v, _) <- decoded]

      (oracleLogZ, oracleMargs, oracleMapScore, oracleMapStates) = bruteForceOracle fgp
      maxAdErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) margsContract margsAD)
      maxOracleMargErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) margsContract oracleMargs)

  pure
    FactorGraphResult
      { fgrLogZ = logZ,
        fgrLogZStandard = logZStd,
        fgrOracleLogZ = oracleLogZ,
        fgrMapScore = mapScore,
        fgrOracleMapScore = oracleMapScore,
        fgrMapStates = mapStates,
        fgrOracleMapStates = oracleMapStates,
        fgrMarginalsContract = margsContract,
        fgrMarginalsAD = margsAD,
        fgrMaxMarginals = maxMargs,
        fgrMaxAdErr = maxAdErr,
        fgrMaxOracleMargErr = maxOracleMargErr,
        fgrMaxMapConsistErr = maxMapConsistErr
      }

runWith :: CommonOpts -> FactorGraphConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runFactorGraph opts cfg

  let csvPath = outDir </> "marginals.csv"
      svgPath = outDir </> "marginals.svg"
      csvHeader = ["node", "state", "marginal_logsr", "marginal_ad", "max_marginal_tropical"]
      csvRows =
        [ [ show t,
            show s,
            printf "%.12f" (fgrMarginalsContract res VS.! (t * 6 + s)),
            printf "%.12f" (fgrMarginalsAD res VS.! (t * 6 + s)),
            printf "%.12f" (fgrMaxMarginals res VS.! (t * 6 + s))
          ]
          | t <- [0 .. 3],
            s <- [0 .. 5]
        ]
  writeStringCSV csvPath csvHeader csvRows

  let colors = ["#1f77b4", "#ff7f0e", "#2ca02c", "#d62728"]
      series =
        [ ( "node_" ++ show t,
            col,
            [(fromIntegral s, fgrMarginalsContract res VS.! (t * 6 + s)) | s <- [0 .. 5]]
          )
          | (t, col) <- zip [0 :: Int .. 3] colors
        ]
      plotCfg =
        defaultPlotConfig
          { plotTitle = "Factor Graph Node Marginals P(x_t = s) via LogSR Contraction",
            plotXLabel = "Discrete State s",
            plotYLabel = "Marginal Probability P(x_t = s)"
          }
  writeLineSVGWith svgPath plotCfg series

  putStrLn "=== Factor Graph Inference via Semiring Tensor Contraction ==="
  putStrLn $ "Model: 4 nodes x 6 states, 8 factors (4 unary + 3 pairwise + 1 ternary clique)"
  putStrLn $ printf "LogSR log Z              : %.12f" (fgrLogZ res)
  putStrLn $ printf "StandardSR log(Z)        : %.12f (diff = %.3e)" (fgrLogZStandard res) (abs (fgrLogZ res - fgrLogZStandard res))
  putStrLn $ printf "Brute-force oracle log Z : %.12f (diff = %.3e)" (fgrOracleLogZ res) (abs (fgrLogZ res - fgrOracleLogZ res))
  putStrLn $ printf "AD vs LogSR marginal err : %.3e" (fgrMaxAdErr res)
  putStrLn $ printf "LogSR vs oracle marg err : %.3e" (fgrMaxOracleMargErr res)
  putStrLn $ printf "TropicalMaxSR MAP score  : %.12f (oracle diff = %.3e)" (fgrMapScore res) (abs (fgrMapScore res - fgrOracleMapScore res))
  putStrLn $ printf "Max-marginal consistency : %.3e" (fgrMaxMapConsistErr res)
  putStrLn $ "MAP state sequence       : [" ++ intercalate ", " (map show (fgrMapStates res)) ++ "]"
  putStrLn $ "Oracle MAP sequence      : [" ++ intercalate ", " (map show (fgrOracleMapStates res)) ++ "]"
  putStrLn $ "Wrote: " ++ csvPath
  putStrLn $ "Wrote: " ++ svgPath

run :: CommonOpts -> IO ()
run opts = runWith opts defaultFactorGraphConfig
