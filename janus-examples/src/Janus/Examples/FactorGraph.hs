{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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
-- 2. __Reverse-mode AD through @NContract \@LogSR@__: computes
--    @d(log Z) / d(phi_t(s)) = P(x_t = s)@ and cross-checks against direct
--    open-axis @LogSR@ marginalization to machine precision.
-- 3. __@TropicalMaxSR@ @(max, +)@__: exact Viterbi / MAP joint score and
--    max-marginals @M_t(s) = max_{x_{-t}} log P~(x_t = s, x_{-t})@ to decode
--    the exact MAP assignment @x*@.
-- 4. __@StandardSR@ @(+, *)@__: exact probability-space partition function @Z@
--    on exponentiated potentials, verifying @log Z_StandardSR == log Z_LogSR@.
module Janus.Examples.FactorGraph
  ( NNodes,
    NStates,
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
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeLineSVGWith, writeStringCSV)
import Janus.Tensor
  ( AxisShape (..),
    Expr,
    IxKind (..),
    LogSR,
    MatrixTab,
    ScalarTab,
    StandardSR,
    Tensor3Tab,
    TensorSemiring,
    TropicalMaxSR,
    VectorTab,
    buildContract,
    emptyDimEnv,
    forIx,
    freshAxis,
    ixConst,
    ixFst,
    ixOrd,
    ixPair,
    ixSnd,
    select,
    useOperand,
    (!),
    (.==),
  )
import Janus.Tensor.AD (grad)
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
sliceUnary k unaries = forIx (\s -> unaries ! ixPair (ixConst k) s)

-- | Polymorphic 8-factor hypergraph contraction over any commutative semiring:
--
-- * @Proxy \@LogSR@         -> exact log-partition function @log Z@
-- * @Proxy \@TropicalMaxSR@ -> exact Viterbi / MAP joint log-score
-- * @Proxy \@StandardSR@    -> exact partition function @Z@ (on @exp@-potentials)
contractFactorGraph ::
  forall sr.
  (TensorSemiring sr Double) =>
  Proxy sr ->
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  ScalarTab (Expr Double)
contractFactorGraph pSR unaries psi01 psi12 psi23 theta012 =
  buildContract pSR $ do
    x0 <- freshAxis @('IxFin NStates)
    x1 <- freshAxis @('IxFin NStates)
    x2 <- freshAxis @('IxFin NStates)
    x3 <- freshAxis @('IxFin NStates)
    useOperand (sliceUnary 0 unaries) (Axis1 x0)
    useOperand (sliceUnary 1 unaries) (Axis1 x1)
    useOperand (sliceUnary 2 unaries) (Axis1 x2)
    useOperand (sliceUnary 3 unaries) (Axis1 x3)
    useOperand psi01 (AxisProd (Axis1 x0) (Axis1 x1))
    useOperand psi12 (AxisProd (Axis1 x1) (Axis1 x2))
    useOperand psi23 (AxisProd (Axis1 x2) (Axis1 x3))
    useOperand theta012 (AxisProd (Axis1 x0) (AxisProd (Axis1 x1) (Axis1 x2)))
    pure AxisUnit

-- | Open-axis factor-graph contraction leaving variable @nodeIdx@ uncontracted.
--
-- * @Proxy \@LogSR@         -> unnormalized log-marginal @log P~(x_k = s)@
-- * @Proxy \@TropicalMaxSR@ -> max-marginal @max_{x_{-k}} log P~(x_k = s, x_{-k})@
contractSingleMarginal ::
  forall sr.
  (TensorSemiring sr Double) =>
  Proxy sr ->
  Int ->
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  VectorTab NStates (Expr Double)
contractSingleMarginal pSR nodeIdx unaries psi01 psi12 psi23 theta012 =
  buildContract pSR $ do
    x0 <- freshAxis @('IxFin NStates)
    x1 <- freshAxis @('IxFin NStates)
    x2 <- freshAxis @('IxFin NStates)
    x3 <- freshAxis @('IxFin NStates)
    useOperand (sliceUnary 0 unaries) (Axis1 x0)
    useOperand (sliceUnary 1 unaries) (Axis1 x1)
    useOperand (sliceUnary 2 unaries) (Axis1 x2)
    useOperand (sliceUnary 3 unaries) (Axis1 x3)
    useOperand psi01 (AxisProd (Axis1 x0) (Axis1 x1))
    useOperand psi12 (AxisProd (Axis1 x1) (Axis1 x2))
    useOperand psi23 (AxisProd (Axis1 x2) (Axis1 x3))
    useOperand theta012 (AxisProd (Axis1 x0) (AxisProd (Axis1 x1) (Axis1 x2)))
    pure $ case nodeIdx of
      0 -> Axis1 x0
      1 -> Axis1 x1
      2 -> Axis1 x2
      _ -> Axis1 x3

-- | Stack all 4 single-variable unnormalized marginals (or max-marginals) into
-- a single @[4, 6]@ matrix via polymorphic semiring contractions.
contractNodeMarginals ::
  forall sr.
  (TensorSemiring sr Double) =>
  Proxy sr ->
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  MatrixTab NNodes NStates (Expr Double)
contractNodeMarginals pSR unaries psi01 psi12 psi23 theta012 =
  let m0 = contractSingleMarginal pSR 0 unaries psi01 psi12 psi23 theta012
      m1 = contractSingleMarginal pSR 1 unaries psi01 psi12 psi23 theta012
      m2 = contractSingleMarginal pSR 2 unaries psi01 psi12 psi23 theta012
      m3 = contractSingleMarginal pSR 3 unaries psi01 psi12 psi23 theta012
   in forIx $ \p ->
        let t = ixOrd (ixFst p)
            s = ixSnd p
         in select
              (t .== 0)
              (m0 ! s)
              (select (t .== 1) (m1 ! s) (select (t .== 2) (m2 ! s) (m3 ! s)))

-- | Exact marginal probabilities @P(x_t = s) = d(log Z) / d(phi_t(s))@ computed
-- via reverse-mode AD directly through the 8-operand @NContract \@LogSR@ node!
logPartitionAndAdMarginals ::
  MatrixTab NNodes NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  MatrixTab NStates NStates (Expr Double) ->
  Tensor3Tab NStates NStates NStates (Expr Double) ->
  MatrixTab NNodes NStates (Expr Double)
logPartitionAndAdMarginals unaries psi01 psi12 psi23 theta012 =
  grad
    (\u -> contractFactorGraph (Proxy @LogSR) u psi01 psi12 psi23 theta012 ! ixConst 0)
    unaries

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

  -- 1) LogSR: exact log Z and open-axis unnormalized log-marginals
  logZVec <- runTensorWith opts bCfg emptyDimEnv (contractFactorGraph (Proxy @LogSR)) uVec p01Vec p12Vec p23Vec thVec
  let logZ = logZVec VS.! 0
  unnormLogMargs <- runTensorWith opts bCfg emptyDimEnv (contractNodeMarginals (Proxy @LogSR)) uVec p01Vec p12Vec p23Vec thVec
  let margsContract = VS.map (\lm -> exp (lm - logZ)) unnormLogMargs

  -- 2) Reverse-mode AD through NContract @LogSR: d(log Z)/d(phi_t(s)) = P(x_t = s)
  margsAD <- runTensorWith opts bCfg emptyDimEnv logPartitionAndAdMarginals uVec p01Vec p12Vec p23Vec thVec

  -- 3) TropicalMaxSR: exact Viterbi / MAP joint score and max-marginals
  mapScoreVec <- runTensorWith opts bCfg emptyDimEnv (contractFactorGraph (Proxy @TropicalMaxSR)) uVec p01Vec p12Vec p23Vec thVec
  let mapScore = mapScoreVec VS.! 0
  maxMargs <- runTensorWith opts bCfg emptyDimEnv (contractNodeMarginals (Proxy @TropicalMaxSR)) uVec p01Vec p12Vec p23Vec thVec

  -- 4) StandardSR: exact probability-space Z on exponentiated potentials
  let stdFn u p01 p12 p23 th =
        contractFactorGraph
          (Proxy @StandardSR)
          (fmap exp u)
          (fmap exp p01)
          (fmap exp p12)
          (fmap exp p23)
          (fmap exp th)
  zStdVec <- runTensorWith opts bCfg emptyDimEnv stdFn uVec p01Vec p12Vec p23Vec thVec
  let logZStd = log (zStdVec VS.! 0)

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
