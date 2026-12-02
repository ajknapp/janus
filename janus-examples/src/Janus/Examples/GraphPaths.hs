{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Algebraic Graph Algorithms via Semiring Tensor Contractions in
-- @Janus.Tensor@.
--
-- Exercises four commutative semirings over the /same/ directed weighted graph
-- (with dynamic vertex count @IxDyn "V"@) using @buildContract@ and
-- @contract3@:
--
-- 1. __@TropicalMinSR@ @(min, +)@__: All-Pairs Shortest Paths (APSP) via
--    repeated tropical matrix squaring and 3-hop shortest paths via
--    @contract3 (Proxy \@TropicalMinSR)@.
-- 2. __@BooleanSR@ @(||, &&)@__: Transitive closure (all-pairs reachability)
--    and 3-hop support masks via native @Bool@ contractions.
-- 3. __@StandardSR@ over @Int64@ @(+, *)@__: Exact 3-hop directed walk
--    counting via @contract3 (Proxy \@StandardSR)@, cross-checked against the
--    @BooleanSR@ 3-hop support mask (@(walks3 > 0) == reach3@).
-- 4. __Custom open-world @WidestPathSR@ @(max, min)@__: User-defined
--    bottleneck/bandwidth semiring implementing 'TensorSemiring' directly in
--    user code to compute All-Pairs Maximum-Capacity Paths.
module Janus.Examples.GraphPaths
  ( WidestPathSR,
    GraphPathsConfig (..),
    defaultGraphPathsConfig,
    GraphData (..),
    generateGraph,
    GraphPathsResult (..),
    semiringMatMul,
    semiringClosure,
    boolClosureFromMask,
    boolThreeHopFromMask,
    walkCountThreeHop,
    shortestThreeHop,
    floydWarshallOracle,
    widestPathOracle,
    runGraphPaths,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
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
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot (writeStringCSV)
import Janus.Tensor
  ( AxisShape (..),
    BooleanSR,
    Expr,
    IxDyn,
    IxKind (..),
    MaxOp,
    MinOp,
    StandardSR,
    Tab,
    TensorSemiring (..),
    TropicalMinSR,
    bindDim,
    buildContract,
    commMonoidCombineVal,
    contract3,
    emptyDimEnv,
    forIx,
    freshAxis,
    select,
    useOperand,
    (!),
    (./=),
  )
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

-- | User-defined open-world commutative semiring @(max, min)@ with additive
-- identity @-inf@ and multiplicative identity @+inf@ for All-Pairs Widest Path
-- (maximum bottleneck bandwidth) routing.
data WidestPathSR

instance TensorSemiring WidestPathSR Double where
  type SemiringAdd WidestPathSR = MaxOp
  semiringTag _ _ = "WidestPathSR:f64"
  semiringOne _ _ = 1 / 0
  semiringMul _ = commMonoidCombineVal (Proxy @MinOp)

type DynMat a = Tab (IxProd (IxDyn "V") (IxDyn "V")) a

data GraphPathsConfig = GraphPathsConfig
  { gpVertices :: !Int,
    gpEdgeProb :: !Double
  }
  deriving (Eq, Show)

defaultGraphPathsConfig :: GraphPathsConfig
defaultGraphPathsConfig =
  GraphPathsConfig
    { gpVertices = 16,
      gpEdgeProb = 0.16
    }

data GraphData = GraphData
  { gdVertices :: !Int,
    gdEdgeCount :: !Int,
    gdAdjMask :: !(VS.Vector Int64), -- 0/1 directed adjacency (no forced self-loops)
    gdAdjRefl :: !(VS.Vector Int64), -- 0/1 reflexive adjacency (self-loops = 1)
    gdWeights :: !(VS.Vector Double), -- +inf for missing edge, 0 on diagonal
    gdWeightsNoLoop :: !(VS.Vector Double), -- +inf for missing edge & diagonal
    gdCapacities :: !(VS.Vector Double) -- -inf for missing edge, +inf on diagonal
  }
  deriving (Eq, Show)

data GraphPathsResult = GraphPathsResult
  { gprVertices :: !Int,
    gprEdgeCount :: !Int,
    gprShortest :: !(VS.Vector Double),
    gprThreeHopDist :: !(VS.Vector Double),
    gprReachable :: !(VS.Vector Int64),
    gprReach3 :: !(VS.Vector Int64),
    gprWalks3 :: !(VS.Vector Int64),
    gprWidest :: !(VS.Vector Double),
    gprShortestErr :: !Double,
    gprWidestErr :: !Double,
    gprReachMismatch :: !Int,
    gprSupport3Mismatch :: !Int,
    gprWidestReachMismatch :: !Int,
    gprReachablePairs :: !Int,
    gprTotalWalks3 :: !Int64
  }
  deriving (Eq, Show)

-- | Generate a sparse directed weighted graph with two lightly connected
-- clusters so both reachable and unreachable pairs exist for testing @+inf@ /
-- @-inf@ / @False@ identities cleanly.
generateGraph :: Word64 -> GraphPathsConfig -> GraphData
generateGraph seed cfg =
  let n = gpVertices cfg
      p = gpEdgeProb cfg
      g0 = mkSMGen seed
      sample3Pairs count g = go count g []
        where
          go 0 cur acc = (reverse acc, cur)
          go k cur acc =
            let (u1, cur1) = nextDouble cur
                (u2, cur2) = nextDouble cur1
                (u3, cur3) = nextDouble cur2
             in go (k - 1) cur3 ((u1, u2, u3) : acc)
      (triples, _) = sample3Pairs (n * n) g0
      -- Partition vertices into two components with one-way bridges so the
      -- reachability matrix is non-trivial (not all-True).
      half = max 1 (n `div` 2)
      entries =
        [ let (uProb, uW, uCap) = triples !! (i * n + j)
              sameCluster = (i < half && j < half) || (i >= half && j >= half)
              isForwardBridge = i == half - 1 && j == half
              hasEdge =
                i /= j
                  && ( isForwardBridge
                         || (sameCluster && uProb < p)
                     )
              w = if hasEdge then 1.0 + 9.0 * uW else (1.0 / 0.0)
              cap = if hasEdge then 10.0 + 90.0 * uCap else negate (1.0 / 0.0)
           in (hasEdge, w, cap)
          | i <- [0 .. n - 1],
            j <- [0 .. n - 1]
        ]
      edgeCount = length [() | (True, _, _) <- entries]
      adjMask = VS.fromList [if e then 1 else 0 | (e, _, _) <- entries]
      adjRefl =
        VS.fromList
          [ if i == j || e then 1 else 0
            | (idx, (e, _, _)) <- zip [0 :: Int ..] entries,
              let (i, j) = idx `quotRem` n
          ]
      weights =
        VS.fromList
          [ if i == j then 0.0 else w
            | (idx, (_, w, _)) <- zip [0 :: Int ..] entries,
              let (i, j) = idx `quotRem` n
          ]
      weightsNoLoop = VS.fromList [w | (_, w, _) <- entries]
      capacities =
        VS.fromList
          [ if i == j then (1.0 / 0.0) else c
            | (idx, (_, _, c)) <- zip [0 :: Int ..] entries,
              let (i, j) = idx `quotRem` n
          ]
   in GraphData
        { gdVertices = n,
          gdEdgeCount = edgeCount,
          gdAdjMask = adjMask,
          gdAdjRefl = adjRefl,
          gdWeights = weights,
          gdWeightsNoLoop = weightsNoLoop,
          gdCapacities = capacities
        }

-- | Polymorphic semiring matrix product @(i, k) x (k, j) -> (i, j)@ via
-- 'buildContract'.
semiringMatMul ::
  forall sr a.
  (TensorSemiring sr a) =>
  Proxy sr ->
  DynMat (Expr a) ->
  DynMat (Expr a) ->
  DynMat (Expr a)
semiringMatMul pSR a b =
  buildContract pSR $ do
    i <- freshAxis @(IxDyn "V")
    k <- freshAxis @(IxDyn "V")
    j <- freshAxis @(IxDyn "V")
    useOperand a (AxisProd (Axis1 i) (Axis1 k))
    useOperand b (AxisProd (Axis1 k) (Axis1 j))
    pure (AxisProd (Axis1 i) (Axis1 j))

-- | Compute the transitive closure @M^(2^rounds)@ via @rounds@ repeated
-- semiring matrix squarings over any commutative semiring.
semiringClosure ::
  forall sr a.
  (TensorSemiring sr a) =>
  Proxy sr ->
  Int ->
  DynMat (Expr a) ->
  DynMat (Expr a)
semiringClosure pSR rounds mat0 = go rounds mat0
  where
    go r m
      | r <= 0 = m
      | otherwise = go (r - 1) (semiringMatMul pSR m m)

-- | Boolean transitive closure via native 'BooleanSR' contractions over @Bool@
-- (with @Int64@ 0/1 FFI boundary).
boolClosureFromMask :: Int -> DynMat (Expr Int64) -> DynMat (Expr Int64)
boolClosureFromMask rounds maskTab =
  let b0 = forIx (\ix -> (maskTab ! ix) ./= 0)
      bStar = semiringClosure (Proxy @BooleanSR) rounds b0
   in forIx (\ix -> select (bStar ! ix) 1 0)

-- | Exact 3-hop reachability mask via 3-way 'BooleanSR' contraction
-- (@contract3 (Proxy \@BooleanSR)@).
boolThreeHopFromMask :: DynMat (Expr Int64) -> DynMat (Expr Int64)
boolThreeHopFromMask maskTab =
  let b0 = forIx (\ix -> (maskTab ! ix) ./= 0)
      b3 = contract3 (Proxy @BooleanSR) b0 b0 b0
   in forIx (\ix -> select (b3 ! ix) 1 0)

-- | Exact 3-hop directed walk count matrix via 3-way @StandardSR@ contraction
-- over @Int64@ (@contract3 (Proxy \@StandardSR)@).
walkCountThreeHop :: DynMat (Expr Int64) -> DynMat (Expr Int64)
walkCountThreeHop adj = contract3 (Proxy @StandardSR) adj adj adj

-- | Exact 3-hop shortest path distances via 3-way @TropicalMinSR@ contraction
-- (@contract3 (Proxy \@TropicalMinSR)@).
shortestThreeHop :: DynMat (Expr Double) -> DynMat (Expr Double)
shortestThreeHop w = contract3 (Proxy @TropicalMinSR) w w w

-- | Reference Floyd-Warshall APSP oracle in plain Haskell.
floydWarshallOracle :: Int -> VS.Vector Double -> VS.Vector Double
floydWarshallOracle n w0 = go 0 (VS.toList w0)
  where
    go k dist
      | k >= n = VS.fromList dist
      | otherwise =
          let at i j = dist !! (i * n + j)
              next =
                [ min (at i j) (at i k + at k j)
                  | i <- [0 .. n - 1],
                    j <- [0 .. n - 1]
                ]
           in go (k + 1) next

-- | Reference All-Pairs Widest Path oracle in plain Haskell.
widestPathOracle :: Int -> VS.Vector Double -> VS.Vector Double
widestPathOracle n c0 = go 0 (VS.toList c0)
  where
    go k cap
      | k >= n = VS.fromList cap
      | otherwise =
          let at i j = cap !! (i * n + j)
              next =
                [ max (at i j) (min (at i k) (at k j))
                  | i <- [0 .. n - 1],
                    j <- [0 .. n - 1]
                ]
           in go (k + 1) next

validateConfig :: GraphPathsConfig -> IO ()
validateConfig cfg = do
  when (gpVertices cfg < 2) $
    ioError (userError ("graph-paths: --vertices must be >= 2, got " ++ show (gpVertices cfg)))
  when (isNaN (gpEdgeProb cfg) || gpEdgeProb cfg < 0.0 || gpEdgeProb cfg > 1.0) $
    ioError (userError ("graph-paths: --edge-prob must be in [0, 1], got " ++ show (gpEdgeProb cfg)))

infSafeMaxErr :: VS.Vector Double -> VS.Vector Double -> Double
infSafeMaxErr xs ys =
  VS.maximum $
    VS.zipWith
      ( \a b ->
          if isInfinite a && isInfinite b && ((a > 0) == (b > 0))
            then 0.0
            else abs (a - b)
      )
      xs
      ys

-- | Execute all four semiring contractions and cross-check every identity.
runGraphPaths :: CommonOpts -> GraphPathsConfig -> IO GraphPathsResult
runGraphPaths opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      gd = generateGraph seed cfg
      n = gdVertices gd
      dEnv = bindDim "V" n emptyDimEnv
      nRounds = max 1 (ceiling (logBase (2.0 :: Double) (fromIntegral (max 2 (n - 1)))))

  -- 1) TropicalMinSR: APSP via repeated squaring + 3-hop shortest paths via contract3
  apsp <- runTensorWith opts bCfg dEnv (semiringClosure (Proxy @TropicalMinSR) nRounds) (gdWeights gd)
  dist3 <- runTensorWith opts bCfg dEnv shortestThreeHop (gdWeightsNoLoop gd)

  -- 2) BooleanSR: Transitive closure + 3-hop reachability support mask
  reach <- runTensorWith opts bCfg dEnv (boolClosureFromMask nRounds) (gdAdjRefl gd)
  reach3 <- runTensorWith opts bCfg dEnv boolThreeHopFromMask (gdAdjMask gd)

  -- 3) StandardSR on Int64: Exact 3-hop walk counting
  walks3 <- runTensorWith opts bCfg dEnv walkCountThreeHop (gdAdjMask gd)

  -- 4) Custom WidestPathSR (max, min): All-Pairs Maximum-Capacity Paths
  widest <- runTensorWith opts bCfg dEnv (semiringClosure (Proxy @WidestPathSR) nRounds) (gdCapacities gd)

  -- Cross-checks against textbook oracles and algebraic semiring correspondences
  let apspOracle = floydWarshallOracle n (gdWeights gd)
      widestOracle = widestPathOracle n (gdCapacities gd)
      shortestErr = infSafeMaxErr apsp apspOracle
      widestErr = infSafeMaxErr widest widestOracle
      reachMismatch =
        length
          [ ()
            | k <- [0 .. n * n - 1],
              (reach VS.! k /= 0) /= (not (isInfinite (apsp VS.! k)))
          ]
      support3Mismatch =
        length
          [ ()
            | k <- [0 .. n * n - 1],
              (reach3 VS.! k /= 0) /= (walks3 VS.! k > 0)
                || (reach3 VS.! k /= 0) /= (not (isInfinite (dist3 VS.! k)))
          ]
      widestReachMismatch =
        length
          [ ()
            | k <- [0 .. n * n - 1],
              (reach VS.! k /= 0) /= (widest VS.! k > negate (1.0 / 0.0))
          ]
      reachablePairs = length [() | k <- [0 .. n * n - 1], reach VS.! k /= 0]
      totalWalks3 = VS.foldl' (+) 0 walks3

  pure
    GraphPathsResult
      { gprVertices = n,
        gprEdgeCount = gdEdgeCount gd,
        gprShortest = apsp,
        gprThreeHopDist = dist3,
        gprReachable = reach,
        gprReach3 = reach3,
        gprWalks3 = walks3,
        gprWidest = widest,
        gprShortestErr = shortestErr,
        gprWidestErr = widestErr,
        gprReachMismatch = reachMismatch,
        gprSupport3Mismatch = support3Mismatch,
        gprWidestReachMismatch = widestReachMismatch,
        gprReachablePairs = reachablePairs,
        gprTotalWalks3 = totalWalks3
      }

runWith :: CommonOpts -> GraphPathsConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runGraphPaths opts cfg
  let n = gprVertices res
      distPath = outDir </> "shortest_paths.csv"
      widestPath = outDir </> "widest_paths.csv"
      reachPath = outDir </> "reachability.csv"
      imgPath = outDir </> "distance_matrix.png"

      fmtInf x
        | isInfinite x && x > 0 = "inf"
        | isInfinite x && x < 0 = "-inf"
        | otherwise = printf "%.6f" x

  writeStringCSV
    distPath
    ["src", "dst", "shortest_dist", "three_hop_dist"]
    [ [ show i,
        show j,
        fmtInf (gprShortest res VS.! (i * n + j)),
        fmtInf (gprThreeHopDist res VS.! (i * n + j))
      ]
      | i <- [0 .. n - 1],
        j <- [0 .. n - 1]
    ]
  writeStringCSV
    widestPath
    ["src", "dst", "widest_capacity"]
    [ [show i, show j, fmtInf (gprWidest res VS.! (i * n + j))]
      | i <- [0 .. n - 1],
        j <- [0 .. n - 1]
    ]
  writeStringCSV
    reachPath
    ["src", "dst", "reachable", "reach_3hop", "walks_3hop"]
    [ [ show i,
        show j,
        show (gprReachable res VS.! (i * n + j)),
        show (gprReach3 res VS.! (i * n + j)),
        show (gprWalks3 res VS.! (i * n + j))
      ]
      | i <- [0 .. n - 1],
        j <- [0 .. n - 1]
    ]

  -- Render an upscaled Viridis heatmap of the shortest-path matrix
  let finiteVals = [d | d <- VS.toList (gprShortest res), not (isInfinite d)]
      maxFinite = if null finiteVals then 1.0 else max 1.0 (maximum finiteVals)
      cellPx = max 1 (min 16 (256 `div` max 1 n))
      imgDim = n * cellPx
      imgVec =
        VS.generate (imgDim * imgDim) $ \px ->
          let (py, pxx) = px `quotRem` imgDim
              gi = py `div` cellPx
              gj = pxx `div` cellPx
              d = gprShortest res VS.! (gi * n + gj)
           in if isInfinite d then 1.0 else d / (maxFinite * 1.15)
  writePNGViridis imgPath imgDim imgDim imgVec

  putStrLn "=== Algebraic Graph Algorithms via Semiring Tensor Contractions ==="
  putStrLn $ printf "Graph: V=%d vertices, E=%d directed edges" n (gprEdgeCount res)
  putStrLn $ printf "TropicalMinSR APSP vs Floyd-Warshall max err : %.3e" (gprShortestErr res)
  putStrLn $ printf "WidestPathSR (custom) vs minimax oracle err  : %.3e" (gprWidestErr res)
  putStrLn $ printf "BooleanSR reachability vs finite APSP diff   : %d / %d" (gprReachMismatch res) (n * n)
  putStrLn $ printf "BooleanSR 3-hop vs Int64 StandardSR walks    : %d / %d" (gprSupport3Mismatch res) (n * n)
  putStrLn $ printf "WidestPathSR support vs BooleanSR reach diff : %d / %d" (gprWidestReachMismatch res) (n * n)
  putStrLn $ printf "Reachable pairs: %d / %d | Total 3-hop walks : %d" (gprReachablePairs res) (n * n) (gprTotalWalks3 res)
  putStrLn $ "Wrote: " ++ distPath
  putStrLn $ "Wrote: " ++ widestPath
  putStrLn $ "Wrote: " ++ reachPath
  putStrLn $ "Wrote: " ++ imgPath

run :: CommonOpts -> IO ()
run opts = runWith opts defaultGraphPathsConfig
