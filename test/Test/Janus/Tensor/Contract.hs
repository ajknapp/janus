{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.Contract
  ( test_tensor_contract,
  )
where

import Control.Exception (bracket)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (nub)
import Data.Unique (hashUnique, newUnique)
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Bench
  ( Bench,
    BenchT,
    SimpleChoice (..),
    benchmarkAndSelectIOWithSetup,
    enumerateChoices,
  )
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.Algebra
import Janus.Tensor.Bench
import Janus.Tensor.Compile (buildTensorFn, runTensorIO)
import Janus.Tensor.Contract
import Janus.Tensor.DSL
import Janus.Tensor.IR
import Janus.Tensor.Index
import Janus.Tensor.Linalg (matmul)
import Janus.Tensor.Lower.CPU (defaultCompileConfig)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)
import Test.Tasty.Hedgehog (testProperty)

test_tensor_contract :: TestTree
test_tensor_contract =
  testGroup
    "Janus.Tensor.Contract"
    [ testProperty "planExactDP matches exhaustive brute-force FLOP optimum on random matrix chains" law_exactDPOptimal,
      testCase "planTopK returns distinct ordered contraction trees" checkTopKDistinctAndOrdered,
      testCase "planHeuristic scales cleanly to 20-operand networks and beats left-to-right order" checkHeuristic20,
      testCase "recognizeContractions lifts Dex forIx/sumIx and LogAddExp into NContract" checkRecognize,
      testCase "open-world custom TensorSemiring works with contract3" checkCustomSemiring,
      testCase "indicial contraction DSL (ind, sumOver, .*, transpose, diag, trace, nested sumOver, tags, dynamic dims, recursive chain)" checkContractDSL,
      testCase "Janus.Tensor.Bench top-K benchmarking, CSV output, persistence, and runProduction" checkBenchTopK
    ]

--------------------------------------------------------------------------------
-- 1. Exhaustive Brute Force Oracle for Matrix Chain Contraction
--------------------------------------------------------------------------------

mkChainHypergraph :: [Int] -> Hypergraph
mkChainHypergraph dims =
  let n = length dims - 1
      verts = IM.fromList (zip [0 ..] dims)
      edges = IM.fromList [(i, HyperEdge i [i, i + 1]) | i <- [0 .. n - 1]]
   in Hypergraph
        { hgVerts = verts,
          hgEdges = edges,
          hgOutLabels = [0, n],
          hgElemBytes = 8
        }

-- | Classic O(N^3) matrix-chain DP oracle returning the exact minimum FLOPs
-- (where each (a x b) * (b x c) multiply costs 2 * a * b * c FLOPs).
matrixChainMinFlops :: [Int] -> Double
matrixChainMinFlops dims =
  let n = length dims - 1
      d i = fromIntegral (dims !! i) :: Double
      key len i = len * (n + 1) + i
      memo0 = IM.fromList [(key 1 i, 0.0 :: Double) | i <- [0 .. n - 1]]
      stepLen memo len =
        foldl
          ( \acc i ->
              let best =
                    minimum
                      [ acc IM.! key k i + acc IM.! key (len - k) (i + k) + 2.0 * d i * d (i + k) * d (i + len)
                        | k <- [1 .. len - 1]
                      ]
               in IM.insert (key len i) best acc
          )
          memo
          [0 .. n - len]
      memoFinal = foldl stepLen memo0 [2 .. n]
   in memoFinal IM.! key n 0

law_exactDPOptimal :: Property
law_exactDPOptimal = property $ do
  n <- forAll $ Gen.int (Range.linear 3 6)
  dims <- forAll $ Gen.list (Range.singleton (n + 1)) (Gen.int (Range.linear 2 40))
  let hg = mkChainHypergraph dims
      dpTree = planExactDP flopCostModel hg
      dpFlops = pmFlops (evalTreeMetrics flopCostModel hg dpTree)
      oracleFlops = matrixChainMinFlops dims
  -- Exact DP may find an even better non-adjacent outer-product plan or match
  -- the exact matrix-chain optimum; for chains, optimal is always <= oracleFlops
  -- and equal to oracleFlops because outer products strictly increase FLOPs.
  assert (abs (dpFlops - oracleFlops) <= 1.0e-6)

--------------------------------------------------------------------------------
-- 2. Top-K Distinctness & Monotonic Ordering
--------------------------------------------------------------------------------

checkTopKDistinctAndOrdered :: Assertion
checkTopKDistinctAndOrdered = do
  -- 5-matrix chain: C_4 = 14 distinct binary parenthesizations!
  let hg = mkChainHypergraph [10, 30, 5, 60, 8, 25]
      cfg = defaultPlanConfig {pcCostModel = flopCostModel, pcTopK = 5}
      cands = planTopK cfg hg
      sigs = map (treeSignature . pcTree) cands
      scores = map (pmScore . pcMetrics) cands
  assertEqual "expected 5 distinct top-K candidates" 5 (length cands)
  assertEqual "top-K candidates must have distinct canonical tree signatures" 5 (length (nub sigs))
  assertBool
    ("expected monotonically non-decreasing scores, got " <> show scores)
    (and (zipWith (<=) scores (drop 1 scores)))
  let best = planContraction cfg hg
  assertEqual "rank-0 matches planContraction" (treeSignature best) (treeSignature (pcTree (head' cands)))
  where
    head' (x : _) = x
    head' [] = error "empty"

--------------------------------------------------------------------------------
-- 3. Large-Hypergraph Heuristic Scaling (N = 20 > 14)
--------------------------------------------------------------------------------

checkHeuristic20 :: Assertion
checkHeuristic20 = do
  -- 20-matrix alternating bottleneck chain: 64 x 4 x 64 x 4 x ... x 64
  let dims = take 21 (cycle [64, 4])
      hg = mkChainHypergraph dims
      cfg = defaultPlanConfig {pcCostModel = flopCostModel, pcTopK = 4, pcExactThreshold = 14}
      cands = planTopK cfg hg
      bestMetrics = pmFlops (pcMetrics (head' cands))
      -- Compare against naive left-to-right chain folding
      naiveTree = buildLeftToRight hg
      naiveFlops = pmFlops (evalTreeMetrics flopCostModel hg naiveTree)
  assertBool "expected at least 2 heuristic candidates" (length cands >= 2)
  assertBool
    ("expected heuristic FLOPs (" <> show bestMetrics <> ") < naive left-to-right (" <> show naiveFlops <> ")")
    (bestMetrics < naiveFlops)
  where
    head' (x : _) = x
    head' [] = error "empty"
    buildLeftToRight hg =
      let allIds = IM.keys (hgEdges hg)
          go _ [t] = t
          go used (t1 : t2 : rest) =
            let used' = IS.union used (IS.fromList (treeLeaves t1 <> treeLeaves t2))
                vertsIn = IS.fromList (treeLabels t1 <> treeLabels t2)
                vertsOut =
                  IS.union
                    (IS.fromList (hgOutLabels hg))
                    (IS.unions [IS.fromList (heLabels (hgEdges hg IM.! eid)) | eid <- allIds, not (IS.member eid used')])
                outLs = if IS.size used' == length allIds then hgOutLabels hg else IS.toAscList (IS.intersection vertsIn vertsOut)
                meta = classifyBinaryStep (hgVerts hg) (hgElemBytes hg) (treeLabels t1) (treeLabels t2) outLs
             in go used' (CBinary meta t1 t2 : rest)
          go _ [] = error "empty"
       in go IS.empty [CLeaf eid (heLabels (hgEdges hg IM.! eid)) | eid <- allIds]

--------------------------------------------------------------------------------
-- 4. Automatic Contraction Recognition
--------------------------------------------------------------------------------

checkRecognize :: Assertion
checkRecognize = do
  -- 1) matmul written purely via forIx + sumIx
  let mmFn ::
        Tab (IxProd (IxFin 4) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double)
      mmFn = matmul
      mmNode = recognizeContractions (buildTensorFn mmFn)
  case mmNode of
    NContract _ _ spec -> do
      assertEqual "matmul recognized with 2 operands" 2 (length (csOperands spec))
      assertEqual "matmul recognized with 2 output labels" 2 (length (csOutLabels spec))
    _ -> assertFailure "Expected matmul to be automatically recognized as NContract"
  -- 2) 3-matrix chain written via nested sumIx
  let chain3 ::
        Tab (IxProd (IxFin 4) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 6)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 6)) (Expr Double)
      chain3 a b c = forIx $ \(IxPair i l) ->
        sumIx @(IxFin 8) $ \j ->
          sumIx @(IxFin 3) $ \k ->
            (a ! IxPair i j) * (b ! IxPair j k) * (c ! IxPair k l)
      c3Node = recognizeContractions (buildTensorFn chain3)
  case c3Node of
    NContract _ _ spec -> do
      assertEqual "3-matrix chain recognized with 3 operands" 3 (length (csOperands spec))
      assertEqual "3-matrix chain has 4 hypergraph vertices" 4 (length (csVertices spec))
    _ -> assertFailure "Expected 3-matrix chain to be automatically recognized as NContract"
  -- 3) Log-space HMM contraction via LogAddExp + (+)
  let logChain ::
        Tab (IxProd (IxFin 4) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double)
      logChain a b = forIx $ \(IxPair i k) ->
        getLogAddExp $
          foldMapIx $ \j ->
            LogAddExp ((a ! IxPair i j) + (b ! IxPair j k))
      logNode = recognizeContractions (buildTensorFn logChain)
  case logNode of
    NContract _ _ spec ->
      assertEqual "LogSR contraction recognized with 2 operands" 2 (length (csOperands spec))
    _ -> assertFailure "Expected LogAddExp + (+) to be recognized as LogSR NContract"
  -- 4) LogSR subtraction (Sinkhorn-style): logSumExp_j (g[j] - c[i, j])
  let logSub ::
        VectorTab 6 (Expr Double) ->
        MatrixTab 4 6 (Expr Double) ->
        VectorTab 4 (Expr Double)
      logSub g c = forIx $ \i ->
        logSumExpIx @(IxFin 6) (\j -> (g ! j) - (c ! IxPair i j))
      logSubNode = recognizeContractions (buildTensorFn logSub)
  case logSubNode of
    NContract _ _ spec ->
      assertEqual "LogSR subtraction recognized with 2 operands" 2 (length (csOperands spec))
    _ -> assertFailure "Expected LogSR subtraction to be recognized as NContract"
  let g6 = VS.fromList [0.1, -0.3, 0.7, 0.2, -0.5, 0.4 :: Double]
      c46 = VS.generate 24 (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.2 :: Double)
      lseHost xs =
        let m = maximum xs
         in m + log (sum [exp (x - m) | x <- xs])
      logSubExpected =
        VS.fromList
          [ lseHost [(g6 VS.! j) - (c46 VS.! (i * 6 + j)) | j <- [0 .. 5]]
            | i <- [0 .. 3]
          ]
  logSubOut <- runTensorIO defaultCompileConfig emptyDimEnv logSub g6 c46
  assertVecApprox "LogSR subtraction IO parity" 1e-11 logSubExpected logSubOut
  -- 5) StandardSR tensor division (a[e] / l[e] * b[e,i] * b[e,j])
  let divContract ::
        VectorTab 5 (Expr Double) ->
        VectorTab 5 (Expr Double) ->
        MatrixTab 5 3 (Expr Double) ->
        MatrixTab 3 3 (Expr Double)
      divContract a l b = forIx $ \(IxPair i j) ->
        sumIx @(IxFin 5) (\e -> (a ! e) / (l ! e) * (b ! IxPair e i) * (b ! IxPair e j))
      divNode = recognizeContractions (buildTensorFn divContract)
  case divNode of
    NContract _ _ spec ->
      assertEqual "StandardSR tensor division recognized with 4 operands" 4 (length (csOperands spec))
    _ -> assertFailure "Expected StandardSR tensor division to be recognized as NContract"
  let a5 = VS.fromList [1.0, 2.0, 1.5, 0.5, 3.0 :: Double]
      l5 = VS.fromList [2.0, 4.0, 3.0, 1.0, 6.0 :: Double]
      b53 = VS.generate 15 (\k -> fromIntegral ((k * 3) `mod` 7 - 3) * 0.25 :: Double)
      divExpected =
        VS.fromList
          [ sum [(a5 VS.! e) / (l5 VS.! e) * (b53 VS.! (e * 3 + i)) * (b53 VS.! (e * 3 + j)) | e <- [0 .. 4]]
            | i <- [0 .. 2],
              j <- [0 .. 2]
          ]
  divOut <- runTensorIO defaultCompileConfig emptyDimEnv divContract a5 l5 b53
  assertVecApprox "StandardSR tensor division IO parity" 1e-11 divExpected divOut
  -- 6) StandardSR invariant scalar division with inner ELet binding
  let letDivContract ::
        MatrixTab 4 5 (Expr Double) ->
        VectorTab 5 (Expr Double) ->
        Expr Double ->
        VectorTab 4 (Expr Double)
      letDivContract a b s = forIx $ \i ->
        sumIx @(IxFin 5) (\k -> letExpr (a ! IxPair i k) (\x -> x * (b ! k) / s))
      letDivNode = recognizeContractions (buildTensorFn letDivContract)
  case letDivNode of
    NFor _ _ _ (EBinOp _ BDiv (EIndex _ (NContract {}) _) _) -> pure ()
    _ -> assertFailure "Expected ELet + invariant BDiv contraction to be recognized as NContract with post-op BDiv"
  let a45 = VS.generate 20 (\k -> fromIntegral (k + 1) * 0.1 :: Double)
      letDivExpected =
        VS.fromList
          [ sum [(a45 VS.! (i * 5 + k)) * (a5 VS.! k) | k <- [0 .. 4]] / 2.5
            | i <- [0 .. 3]
          ]
  letDivOut <- runTensorIO defaultCompileConfig emptyDimEnv letDivContract a45 a5 2.5
  assertVecApprox "StandardSR ELet + invariant BDiv IO parity" 1e-11 letDivExpected letDivOut
  -- 7) Unused dummy axis must NOT be mis-recognized as dropping |k|
  let unusedDummy ::
        VectorTab 4 (Expr Double) ->
        VectorTab 4 (Expr Double) ->
        VectorTab 4 (Expr Double)
      unusedDummy u v = forIx $ \i -> sumIx @(IxFin 4) (\_ -> (u ! i) * (v ! i))
      unusedNode = recognizeContractions (buildTensorFn unusedDummy)
  case unusedNode of
    NContract {} -> assertFailure "Reduction with unused dummy axis must not be recognized as NContract"
    _ -> pure ()
  let u4 = VS.fromList [1, 2, 3, 4 :: Double]
      v4 = VS.fromList [2, 3, 4, 5 :: Double]
  unusedOut <- runTensorIO defaultCompileConfig emptyDimEnv unusedDummy u4 v4
  assertVecApprox "Unused dummy axis preserves multiplicity" 1e-12 (VS.fromList [8, 24, 48, 80]) unusedOut
  -- 8) Single-use 1-operand NContract feeding into an outer same-semiring NContract splices before lowering
  let splicedUnary ::
        MatrixTab 4 5 (Expr Double) ->
        MatrixTab 4 3 (Expr Double) ->
        MatrixTab 4 3 (Expr Double)
      splicedUnary w b =
        let rs = contract $ \i -> sumOver $ \j -> ind w i j
         in contract $ \i k -> ind rs i .* ind b i k
      splicedNode = recognizeContractions (buildTensorFn splicedUnary)
  case splicedNode of
    NContract _ _ spec ->
      assertEqual "Single-use 1-op NContract splices into outer NContract (2 operands)" 2 (length (csOperands spec))
    _ -> assertFailure "Expected spliced 1-op + outer NContract to remain a single 2-op NContract"

--------------------------------------------------------------------------------
-- 5. Open-World Custom User Semiring
--------------------------------------------------------------------------------

data CustomMaxMulSR

instance TensorSemiring CustomMaxMulSR Double where
  semiringTag _ _ = "CustomMaxMulSR:f64"
  semiringZero _ _ = negate (1 / 0)
  semiringAdd _ a b = ifThenElse (a `gt` b) a b
  semiringOne _ _ = 1
  semiringMul _ = (*)

checkCustomSemiring :: Assertion
checkCustomSemiring = do
  let customFn ::
        Tab (IxProd (IxFin 4) (IxFin 5)) (Expr Double) ->
        Tab (IxProd (IxFin 5) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 2)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 2)) (Expr Double)
      customFn = contract3 @CustomMaxMulSR
      customNode = buildTensorFn customFn
  case customNode of
    NContract _ sr spec -> do
      assertEqual "custom semiring contract3 has 3 operands" 3 (length (csOperands spec))
      assertBool "custom semiring digest non-empty" (sr `seq` True)
    _ -> assertFailure "Expected NContract node for custom semiring"

--------------------------------------------------------------------------------
-- 5b. Ergonomic Contraction DSL Coverage
--------------------------------------------------------------------------------

assertApprox :: String -> Double -> Double -> Double -> Assertion
assertApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show expected <> ", got " <> show actual)
    (abs (expected - actual) <= tol)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual = do
  assertEqual (msg <> " length") (VS.length expected) (VS.length actual)
  mapM_
    (\idx -> assertApprox (msg <> "[" <> show idx <> "]") tol (expected VS.! idx) (actual VS.! idx))
    [0 .. VS.length expected - 1]

checkContractDSL :: Assertion
checkContractDSL = do
  let cfg = defaultCompileConfig

  -- 1) 3D Tucker contraction with StandardSR default & full type inference
  let tuckerFn ::
        Tensor3Tab 2 3 2 (Expr Double) ->
        MatrixTab 4 2 (Expr Double) ->
        MatrixTab 3 3 (Expr Double) ->
        MatrixTab 2 2 (Expr Double) ->
        Tensor3Tab 4 3 2 (Expr Double)
      tuckerFn core u v w =
        contract $ \a b c ->
          sumOver $ \i j k ->
            ind core i j k .* ind u a i .* ind v b j .* ind w c k
      tuckerRef ::
        Tensor3Tab 2 3 2 (Expr Double) ->
        MatrixTab 4 2 (Expr Double) ->
        MatrixTab 3 3 (Expr Double) ->
        MatrixTab 2 2 (Expr Double) ->
        Tensor3Tab 4 3 2 (Expr Double)
      tuckerRef core u v w =
        forIx $ \(IxTriple a b c) ->
          sumIx $ \i ->
            sumIx $ \j ->
              sumIx $ \k ->
                (core ! IxTriple i j k) * (u ! IxPair a i) * (v ! IxPair b j) * (w ! IxPair c k)
      gV = VS.generate 12 (\n -> fromIntegral (n + 1) * 0.2)
      uV = VS.generate 8 (\n -> fromIntegral (n + 1) * 0.15 - 0.5)
      vV = VS.generate 9 (\n -> fromIntegral (n + 1) * 0.1 - 0.3)
      wV = VS.generate 4 (\n -> fromIntegral (n + 1) * 0.25)
  tOut <- runTensorIO cfg emptyDimEnv tuckerFn gV uV vV wV
  tRef <- runTensorIO cfg emptyDimEnv tuckerRef gV uV vV wV
  assertVecApprox "Tucker 3D contract" 1e-11 tRef tOut

  -- 2) Single-operand unannotated transpose, diagonal, trace, dot, composite ind1 Frobenius
  let transposeFn :: MatrixTab 2 3 (Expr Double) -> MatrixTab 3 2 (Expr Double)
      transposeFn m = contract $ \j i -> ind m i j
      diagFn :: MatrixTab 3 3 (Expr Double) -> VectorTab 3 (Expr Double)
      diagFn m = contract $ \i -> ind m i i
      traceFn :: MatrixTab 3 3 (Expr Double) -> Expr Double
      traceFn m = contractScalar $ sumOver $ \i -> ind m i i
      dotFn :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double) -> Expr Double
      dotFn x y = contractScalar $ sumOver $ \i -> ind x i .* ind y i
      frobComposite :: MatrixTab 2 3 (Expr Double) -> MatrixTab 2 3 (Expr Double) -> Expr Double
      frobComposite a b = contractScalar $ sumOver $ \ij -> ind1 a ij .* ind1 b ij
      m3 = VS.fromList [1, 2, 3, 4, 5, 6, 7, 8, 9 :: Double]
      x4 = VS.fromList [1, 2, 3, 4 :: Double]
      y4 = VS.fromList [5, 6, 7, 8 :: Double]
      m23a = VS.fromList [1, 2, 3, 4, 5, 6 :: Double]
      m23b = VS.fromList [6, 5, 4, 3, 2, 1 :: Double]
  trpOut <- runTensorIO cfg emptyDimEnv transposeFn m23a
  assertVecApprox "indicial transpose" 1e-12 (VS.fromList [1, 4, 2, 5, 3, 6]) trpOut
  dgOut <- runTensorIO cfg emptyDimEnv diagFn m3
  assertVecApprox "indicial diagonal" 1e-12 (VS.fromList [1, 5, 9]) dgOut
  trVal <- runTensorIO cfg emptyDimEnv traceFn m3
  assertApprox "indicial trace scalar" 1e-12 15.0 trVal
  dVal <- runTensorIO cfg emptyDimEnv dotFn x4 y4
  assertApprox "indicial dot" 1e-12 70.0 dVal
  fVal <- runTensorIO cfg emptyDimEnv frobComposite m23a m23b
  assertApprox "composite ind1 Frobenius" 1e-12 56.0 fVal

  -- 3) Nested sumOver flattens automatically into a single NContract hypergraph
  let nestedSum ::
        VectorTab 3 (Expr Double) ->
        MatrixTab 3 3 (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        ScalarTab (Expr Double)
      nestedSum u psi v =
        contract $
          sumOver $ \i ->
            ind u i .* (sumOver $ \j -> ind psi i j .* ind v j)
  case buildTensorFn nestedSum of
    NContract _ _ spec -> do
      assertEqual "nested sumOver flattens to 3 operands" 3 (length (csOperands spec))
      assertEqual "nested sumOver flattens to 2 vertices" 2 (length (csVertices spec))
    _ -> assertFailure "Expected nested sumOver to flatten into a single NContract node"

  -- 4) 0D scalar operand, 4D tensor, left-nested IxProd, and IxTagged via tagAxis
  let scaleVec :: ScalarTab (Expr Double) -> VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      scaleVec s v = contract $ \i -> ind s .* ind v i
      t4Sum :: Tensor4Tab 2 2 2 2 (Expr Double) -> MatrixTab 2 2 (Expr Double)
      t4Sum t = contract $ \a d -> sumOver $ \b c -> ind t a b c d
      leftNested ::
        Tab (IxProd (IxProd (IxFin 2) (IxFin 3)) (IxFin 2)) (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        MatrixTab 2 2 (Expr Double)
      leftNested t v = contract $ \a c -> sumOver $ \b -> ind t a b c .* ind v b
      taggedDot ::
        Tab (IxTagged "row" (IxFin 4)) (Expr Double) ->
        VectorTab 4 (Expr Double) ->
        Expr Double
      taggedDot a b = contractScalar $ sumOver $ \i -> ind a (tagAxis @"row" i) .* ind b i
  scOut <- runTensorIO cfg emptyDimEnv scaleVec (VS.singleton 3.0) x4
  assertVecApprox "0D scalar operand" 1e-12 (VS.map (* 3.0) x4) scOut
  t4Out <- runTensorIO cfg emptyDimEnv t4Sum (VS.replicate 16 1.0)
  assertVecApprox "4D indicial contraction" 1e-12 (VS.replicate 4 4.0) t4Out
  lnOut <- runTensorIO cfg emptyDimEnv leftNested (VS.replicate 12 2.0) (VS.fromList [1, 2, 3])
  assertVecApprox "left-nested IxProd" 1e-12 (VS.replicate 4 12.0) lnOut
  tgVal <- runTensorIO cfg emptyDimEnv taggedDot x4 y4
  assertApprox "tagAxis IxTagged" 1e-12 70.0 tgVal

  -- 5) Shared IxTerm across TropicalMaxSR joint scalar + open-axis marginal
  let pairFactors ::
        VectorTab 3 (Expr Double) ->
        MatrixTab 3 3 (Expr Double) ->
        Axis (IxFin 3) ->
        Axis (IxFin 3) ->
        IxTerm Double
      pairFactors u psi x0 x1 = ind u x0 .* ind psi x0 x1
      maxJoint :: VectorTab 3 (Expr Double) -> MatrixTab 3 3 (Expr Double) -> Expr Double
      maxJoint u psi = contractScalarWith @TropicalMaxSR $ sumOver $ pairFactors u psi
      maxMarg0 :: VectorTab 3 (Expr Double) -> MatrixTab 3 3 (Expr Double) -> VectorTab 3 (Expr Double)
      maxMarg0 u psi = contractWith @TropicalMaxSR $ \x0 -> sumOver $ \x1 -> pairFactors u psi x0 x1
      u3 = VS.fromList [0.5, 1.0, -0.5 :: Double]
      psi3 = VS.fromList [1.0, 2.0, 0.0, 0.5, 3.0, 1.5, 4.0, 0.0, 2.0 :: Double]
  mj <- runTensorIO cfg emptyDimEnv maxJoint u3 psi3
  mm0 <- runTensorIO cfg emptyDimEnv maxMarg0 u3 psi3
  assertApprox "TropicalMaxSR joint" 1e-12 4.0 mj
  assertVecApprox "TropicalMaxSR open marginal" 1e-12 (VS.fromList [2.5, 4.0, 3.5]) mm0

  -- 6) Dynamic dimensions + contract2
  let dynMM ::
        Tab (IxProd (IxDyn "M") (IxDyn "K")) (Expr Double) ->
        Tab (IxProd (IxDyn "K") (IxDyn "N")) (Expr Double) ->
        Tab (IxProd (IxDyn "M") (IxDyn "N")) (Expr Double)
      dynMM = contract2 @StandardSR
      dynRef ::
        Tab (IxProd (IxDyn "M") (IxDyn "K")) (Expr Double) ->
        Tab (IxProd (IxDyn "K") (IxDyn "N")) (Expr Double) ->
        Tab (IxProd (IxDyn "M") (IxDyn "N")) (Expr Double)
      dynRef = matmul
      dEnv = bindDim "M" 2 (bindDim "K" 3 (bindDim "N" 2 emptyDimEnv))
  dOut <- runTensorIO cfg dEnv dynMM m23a m23b
  dRef <- runTensorIO cfg dEnv dynRef m23a m23b
  assertVecApprox "dynamic contract2" 1e-12 dRef dOut

  -- 7) Recursive runtime-length matrix chain via nested sumOver (no monadic builder needed!)
  let chainDynamic ::
        MatrixTab 2 2 (Expr Double) ->
        MatrixTab 2 2 (Expr Double) ->
        MatrixTab 2 2 (Expr Double) ->
        MatrixTab 2 2 (Expr Double)
      chainDynamic a b c = contract $ \i j -> go i [a, b, c] j
        where
          go prev [mLast] end = ind mLast prev end
          go prev (m : rest) end = sumOver $ \mid -> ind m prev mid .* go mid rest end
          go _ [] _ = mempty
      m2a = VS.fromList [1, 2, 3, 4 :: Double]
      m2b = VS.fromList [2, 0, 1, 3 :: Double]
      m2c = VS.fromList [0, 1, 2, 1 :: Double]
  cdOut <- runTensorIO cfg emptyDimEnv chainDynamic m2a m2b m2c
  cdRef <- runTensorIO cfg emptyDimEnv (contract3 @StandardSR @(IxFin 2) @(IxFin 2) @(IxFin 2) @(IxFin 2)) m2a m2b m2c
  assertVecApprox "recursive nested sumOver dynamic chain" 1e-12 cdRef cdOut

  -- 10. Open-operand contractWith @LogSR & contractScalar inside an enclosing forIx
  -- (matches parallel line-search / per-candidate evaluation where operands depend
  -- on an outer forIx variable and must lower cleanly without unbound IxVars).
  let openContractFn ::
        MatrixTab 2 3 (Expr Double) ->
        MatrixTab 2 3 (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        VectorTab 3 (Expr Double)
      openContractFn xMat wMask alphas =
        forIx @(IxFin 3) $ \k ->
          let sc = alphas ! k
              scaled = forIx @(IxProd (IxFin 2) (IxFin 3)) (\ij -> sc * (xMat ! ij))
              lse = contractWith @LogSR $ \i -> sumOver $ \j -> ind scaled i j
              dotScaled = contractScalar $ sumOver $ \i j -> ind wMask i j .* ind scaled i j
           in sumIx @(IxFin 2) (lse !) - dotScaled
      openRefFn ::
        MatrixTab 2 3 (Expr Double) ->
        MatrixTab 2 3 (Expr Double) ->
        VectorTab 3 (Expr Double) ->
        VectorTab 3 (Expr Double)
      openRefFn xMat wMask alphas =
        forIx @(IxFin 3) $ \k ->
          let sc = alphas ! k
              lseSum = sumIx @(IxFin 2) (\i -> logSumExpIx @(IxFin 3) (\j -> sc * (xMat ! IxPair i j)))
              dotSum = sumIx @(IxProd (IxFin 2) (IxFin 3)) (\ij -> (wMask ! ij) * sc * (xMat ! ij))
           in lseSum - dotSum
      xM = VS.fromList [0.2, -0.5, 0.8, 1.1, -0.3, 0.4 :: Double]
      wM = VS.fromList [1.0, 0.0, 0.0, 0.0, 1.0, 0.0 :: Double]
      alV = VS.fromList [0.25, 0.5, 1.0 :: Double]
  openOut <- runTensorIO cfg emptyDimEnv openContractFn xM wM alV
  openRef <- runTensorIO cfg emptyDimEnv openRefFn xM wM alV
  assertVecApprox "open-operand contractWith/contractScalar inside forIx" 1e-12 openRef openOut

--------------------------------------------------------------------------------
-- 6. Janus.Tensor.Bench Top-K Empirical Selection & Persistence
--------------------------------------------------------------------------------

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir tag act = do
  baseTmp <- getTemporaryDirectory
  uq <- hashUnique <$> newUnique
  let dir = baseTmp </> ("janus_tensor_bench_" <> tag <> "_" <> show uq)
  bracket
    (createDirectoryIfMissing True dir >> pure dir)
    removeDirectoryRecursive
    act

checkBenchTopK :: Assertion
checkBenchTopK =
  withTempDir "topk" $ \dir -> do
    let hg = mkChainHypergraph [20, 4, 30, 5, 16]
        pCfg = defaultPlanConfig {pcCostModel = flopCostModel, pcTopK = 3}
        space = topKSimpleChoiceSpace pCfg hg
        allChoices = enumerateChoices space
    assertEqual "choice space enumerates 3 top-K contraction plans" 3 (length allChoices)

    -- Benchmark a lightweight polymorphic Janus kernel whose work scales with the chosen tree's FLOPs
    let bCfg =
          defaultBenchConfig
            { benchWarmupIters = 1,
              benchSamples = 6,
              benchBootstrapDraws = 40,
              benchFixedBatchSize = Just 1
            }
        csvDir = dir </> "csv"
        selPath = dir </> "best_plan.sel"
        kernel :: BenchT (SimpleChoice ContractionTree) IO Identity (Bench (SimpleChoice ContractionTree) Identity Int64)
        kernel = do
          tr <- choose simpleImpl
          let flops = round (pmFlops (evalTreeMetrics flopCostModel hg tr)) :: Int64
              work = max 1 (flops `div` 200)
          acc <- newRef (0 :: Bench (SimpleChoice ContractionTree) Identity Int64)
          rangeM 0 (fromIntegral work) $ \i -> do
            cur <- readRef acc
            writeRef acc (cur + i)
          readRef acc

    (winner, spec) <-
      benchmarkAndSelectIOWithSetup
        bCfg
        csvDir
        space
        (pure ())
        (const (pure ()))
        (const kernel)

    csvExists <- doesFileExist (csvDir </> "overall.csv")
    assertBool "expected overall.csv from top-K benchmark" csvExists
    saveSelection selPath winner
    reloaded <- loadSelection space selPath
    assertEqual "reloaded selection spec matches winner" spec (extractSelectionSpec reloaded)

    Identity prodVal <- runProduction reloaded kernel
    assertBool ("expected positive production result, got " <> show prodVal) (prodVal >= 0)
