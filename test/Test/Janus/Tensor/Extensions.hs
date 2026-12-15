{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Tensor.Extensions
  ( test_tensor_extensions,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, PortableC, withJanusC)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor
import Janus.Tensor.AD (grad, jvp, laplacian)
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

test_tensor_extensions :: TestTree
test_tensor_extensions =
  testGroup
    "Janus.Tensor.Extensions"
    [ testCase "letExpr sharing and forward/reverse/Laplacian AD parity (IO & C)" testLetExprAndAD,
      testCase "Memoized letTab handles 30-stage closed chain and open inner tables (IO & C)" testMemoizedLetTab,
      testCase "Short-circuiting ifT/condT avoids division-by-zero and NaN AD (IO & C)" testShortCircuitIfT,
      testCase "Scalar rounding (floorT/ceilT/truncT/roundT), fmodT, float->int castT, and AD (IO & C)" testRoundingFModCast,
      testCase "0-sized IxDyn tables, reductions, products, and argminIx (IO & C)" testZeroSizedIxDyn,
      testCase "TensorST nested runTensorSTScalar scoping, whileSTM, peekTRef, liveMTab (IO & C)" testTensorSTScopingAndWhile,
      testCase "argminIx and argmaxIx with ties, negatives, and IxDyn (IO & C)" testArgminArgmax,
      testCase "TensorPack loops (foldTabIx, iterateTab, whileScalar, scanTabIx, iterateStepPtrs) (IO & C)" testTensorPackLoops,
      testCase "Janus.Tensor.Linalg (solveLinear, cholesky, choleskySolve, eyeTab, linspaceTab) (IO & C)" testLinalg,
      testCase "Janus.Tensor.PRNG bit-exact IO/C parity and AD compatibility" testPRNG,
      testCase "Automatic table sharing handles 30-stage forIx chain without letTab (IO, C, OptILP)" testAutoTableSharing,
      testCase "Automatic scalar CSE handles 30-step plain Haskell let chain + Forward/Reverse/Laplacian AD" testAutoScalarCSEAndAD,
      testCase "Automatic LICM hoists invariant EReduce out of EReduce/STFor/STWhile and preserves EIf guards" testAutoLICMAndIfTSafety
    ]

mkTestBuildCfg :: IO CBuildConfig
mkTestBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "/tmp" id mtmp <> "/janus-test-ext-cache"
  createDirectoryIfMissing True dir
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

serialCfg :: CompileConfig
serialCfg = defaultCompileConfig {ccUseParallel = False}

assertApprox :: String -> Double -> Double -> Double -> Assertion
assertApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show expected <> ", got " <> show actual <> " (tol=" <> show tol <> ")")
    (not (isNaN actual) && not (isInfinite actual) && abs (expected - actual) <= tol)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual = do
  assertEqual (msg <> " length") (VS.length expected) (VS.length actual)
  forM_ [0 .. VS.length expected - 1] $ \i ->
    assertApprox (msg <> "[" <> show i <> "]") tol (expected VS.! i) (actual VS.! i)

--------------------------------------------------------------------------------
-- 1. letExpr + AD
--------------------------------------------------------------------------------

testLetExprAndAD :: Assertion
testLetExprAndAD = do
  bCfg <- mkTestBuildCfg
  let fn :: Tab (IxFin 3) (Expr Double) -> Expr Double
      fn xs =
        sumIx @(IxFin 3) $ \i ->
          letExpr (sin (xs ! i) + 0.5 * (xs ! i) * (xs ! i)) $ \u ->
            letExpr (u * u + exp (0.25 * u)) $ \v ->
              v + 0.1 * u * v
      xVec = VS.fromList [0.3, -0.7, 1.1]
      vVec = VS.fromList [0.2, 0.5, -0.4]
  valIO <- runTensorIO serialCfg emptyDimEnv fn xVec
  valC <- runTensorC bCfg serialCfg emptyDimEnv fn xVec
  assertApprox "letExpr IO vs C" 1e-12 valIO valC

  -- Reverse-mode grad vs central finite differences
  let gradFn :: Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      gradFn = grad fn
  gIO <- runTensorIO serialCfg emptyDimEnv gradFn xVec
  gC <- runTensorC bCfg serialCfg emptyDimEnv gradFn xVec
  assertVecApprox "letExpr grad IO vs C" 1e-11 gIO gC
  let eps = 1e-6
  forM_ [0 .. 2] $ \k -> do
    let xp = VS.imap (\i a -> if i == k then a + eps else a) xVec
        xm = VS.imap (\i a -> if i == k then a - eps else a) xVec
    fp <- runTensorIO serialCfg emptyDimEnv fn xp
    fm <- runTensorIO serialCfg emptyDimEnv fn xm
    let fd = (fp - fm) / (2 * eps)
    assertApprox ("letExpr grad vs FD[" <> show k <> "]") 1e-6 fd (gIO VS.! k)

  -- Forward-mode jvp vs dot(grad, v)
  let jvpFn :: Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Double) -> Expr Double
      jvpFn x v = snd (jvp (\t -> forIx @IxUnit (const (fn t))) x v) ! IxUnit
  jIO <- runTensorIO serialCfg emptyDimEnv jvpFn xVec vVec
  jC <- runTensorC bCfg serialCfg emptyDimEnv jvpFn xVec vVec
  let dotGV = VS.sum (VS.zipWith (*) gIO vVec)
  assertApprox "letExpr jvp vs grad.v" 1e-10 dotGV jIO
  assertApprox "letExpr jvp IO vs C" 1e-11 jIO jC

  -- Laplacian vs 2nd-order finite differences
  let lapFn :: Tab (IxFin 3) (Expr Double) -> Expr Double
      lapFn = laplacian fn
  lapIO <- runTensorIO serialCfg emptyDimEnv lapFn xVec
  lapC <- runTensorC bCfg serialCfg emptyDimEnv lapFn xVec
  assertApprox "letExpr laplacian IO vs C" 1e-10 lapIO lapC
  let h = 1e-4
  fdLap <- fmap sum $ mapM (\k -> do
    let xp = VS.imap (\i a -> if i == k then a + h else a) xVec
        xm = VS.imap (\i a -> if i == k then a - h else a) xVec
    fp <- runTensorIO serialCfg emptyDimEnv fn xp
    fm <- runTensorIO serialCfg emptyDimEnv fn xm
    pure ((fp - 2 * valIO + fm) / (h * h))) [0 .. 2]
  assertApprox "letExpr laplacian vs FD" 1e-4 fdLap lapIO

--------------------------------------------------------------------------------
-- 2. Memoized letTab
--------------------------------------------------------------------------------

testMemoizedLetTab :: Assertion
testMemoizedLetTab = do
  bCfg <- mkTestBuildCfg
  -- 30-stage closed letTab chain: without memoization, building the IR would
  -- take O(2^30) steps; with memoized letTab it takes O(30) steps.
  let chain30 :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      chain30 x0 = go (30 :: Int) (letTab x0)
        where
          go 0 t = t
          go n t =
            let next = letTab $ forIx @(IxFin 4) $ \i@(IxOrd iOrd) -> 0.5 * (t ! i) + 0.5 * (t ! IxOrd (remT (iOrd + 1) 4))
             in go (n - 1) next
      xVec = VS.fromList [1.0, 2.0, 3.0, 4.0]
  rIO <- runTensorIO serialCfg emptyDimEnv chain30 xVec
  rC <- runTensorC bCfg serialCfg emptyDimEnv chain30 xVec
  assertVecApprox "letTab 30-stage chain IO vs C" 1e-12 rIO rC
  -- Average is preserved by doubly stochastic averaging
  assertApprox "letTab 30-stage sum conservation" 1e-11 (VS.sum xVec) (VS.sum rIO)

  -- Open letTab inside forIx capturing outer index variable
  let openFn :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      openFn xs = forIx @(IxFin 4) $ \i ->
        let localT = letTab $ forIx @(IxFin 4) $ \j -> (xs ! j) + castT (ixOrd i)
         in sumIx @(IxFin 4) (\j -> (localT ! j) * (localT ! j))
  oIO <- runTensorIO serialCfg emptyDimEnv openFn xVec
  oC <- runTensorC bCfg serialCfg emptyDimEnv openFn xVec
  assertVecApprox "open letTab IO vs C" 1e-12 oIO oC
  forM_ [0 .. 3] $ \i -> do
    let expected = sum [(x + fromIntegral i) ** 2 | x <- VS.toList xVec]
    assertApprox ("open letTab[" <> show i <> "]") 1e-12 expected (oIO VS.! i)

--------------------------------------------------------------------------------
-- 3. Short-circuiting ifT / condT + NaN-free AD
--------------------------------------------------------------------------------

testShortCircuitIfT :: Assertion
testShortCircuitIfT = do
  bCfg <- mkTestBuildCfg
  let safeInv :: Expr Double -> Expr Double
      safeInv x = ifT (x ./= 0.0) (1.0 / x) 0.0
  v0IO <- runTensorIO serialCfg emptyDimEnv safeInv 0.0
  v0C <- runTensorC bCfg serialCfg emptyDimEnv safeInv 0.0
  v2IO <- runTensorIO serialCfg emptyDimEnv safeInv 2.0
  v2C <- runTensorC bCfg serialCfg emptyDimEnv safeInv 2.0
  assertApprox "ifT safeInv(0) IO" 1e-15 0.0 v0IO
  assertApprox "ifT safeInv(0) C" 1e-15 0.0 v0C
  assertApprox "ifT safeInv(2) IO" 1e-15 0.5 v2IO
  assertApprox "ifT safeInv(2) C" 1e-15 0.5 v2C

  -- NaN-free reverse & forward AD at singularity x = 0 and x = -4
  let safeSqrtSum :: Tab (IxFin 3) (Expr Double) -> Expr Double
      safeSqrtSum xs = sumIx @(IxFin 3) $ \i -> condT (xs ! i .> 0.0) (sqrt (xs ! i)) 0.0
      xVec = VS.fromList [0.0, -4.0, 4.0]
      vVec = VS.fromList [1.0, 1.0, 1.0]
  gIO <- runTensorIO serialCfg emptyDimEnv (grad safeSqrtSum) xVec
  gC <- runTensorC bCfg serialCfg emptyDimEnv (grad safeSqrtSum) xVec
  assertVecApprox "ifT grad NaN-free IO" 1e-12 (VS.fromList [0.0, 0.0, 0.25]) gIO
  assertVecApprox "ifT grad NaN-free C" 1e-12 (VS.fromList [0.0, 0.0, 0.25]) gC

  let jvpSqrt :: Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Double) -> Expr Double
      jvpSqrt x v = snd (jvp (\t -> forIx @IxUnit (const (safeSqrtSum t))) x v) ! IxUnit
  jIO <- runTensorIO serialCfg emptyDimEnv jvpSqrt xVec vVec
  jC <- runTensorC bCfg serialCfg emptyDimEnv jvpSqrt xVec vVec
  assertApprox "ifT jvp NaN-free IO" 1e-12 0.25 jIO
  assertApprox "ifT jvp NaN-free C" 1e-12 0.25 jC

--------------------------------------------------------------------------------
-- 4. Scalar rounding, fmodT, float-to-int castT, and AD
--------------------------------------------------------------------------------

testRoundingFModCast :: Assertion
testRoundingFModCast = do
  bCfg <- mkTestBuildCfg
  let xs = VS.fromList [-2.7, -2.5, -0.5, 0.0, 0.5, 2.5, 2.7, 4.5e15]
      fFloor :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      fFloor = fmap floorT
      fCeil :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      fCeil = fmap ceilT
      fTrunc :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      fTrunc = fmap truncT
      fRound :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      fRound = fmap roundT
  flIO <- runTensorIO serialCfg emptyDimEnv fFloor xs
  flC <- runTensorC bCfg serialCfg emptyDimEnv fFloor xs
  assertVecApprox "floorT expected" 1e-12 (VS.fromList [-3, -3, -1, 0, 0, 2, 2, 4.5e15]) flIO
  assertVecApprox "floorT IO vs C" 1e-12 flIO flC

  ceIO <- runTensorIO serialCfg emptyDimEnv fCeil xs
  ceC <- runTensorC bCfg serialCfg emptyDimEnv fCeil xs
  assertVecApprox "ceilT expected" 1e-12 (VS.fromList [-2, -2, 0, 0, 1, 3, 3, 4.5e15]) ceIO
  assertVecApprox "ceilT IO vs C" 1e-12 ceIO ceC

  trIO <- runTensorIO serialCfg emptyDimEnv fTrunc xs
  trC <- runTensorC bCfg serialCfg emptyDimEnv fTrunc xs
  assertVecApprox "truncT expected" 1e-12 (VS.fromList [-2, -2, 0, 0, 0, 2, 2, 4.5e15]) trIO
  assertVecApprox "truncT IO vs C" 1e-12 trIO trC

  rdIO <- runTensorIO serialCfg emptyDimEnv fRound xs
  rdC <- runTensorC bCfg serialCfg emptyDimEnv fRound xs
  assertVecApprox "roundT expected" 1e-12 (VS.fromList [-3, -3, -1, 0, 1, 3, 3, 4.5e15]) rdIO
  assertVecApprox "roundT IO vs C" 1e-12 rdIO rdC

  -- fmodT IO vs C
  let fmodFn :: Expr Double -> Expr Double -> Expr Double
      fmodFn = fmodT
  fm1IO <- runTensorIO serialCfg emptyDimEnv fmodFn 5.3 2.0
  fm1C <- runTensorC bCfg serialCfg emptyDimEnv fmodFn 5.3 2.0
  fm2IO <- runTensorIO serialCfg emptyDimEnv fmodFn (-5.3) 2.0
  fm2C <- runTensorC bCfg serialCfg emptyDimEnv fmodFn (-5.3) 2.0
  assertApprox "fmodT(5.3, 2.0) IO" 1e-12 1.3 fm1IO
  assertApprox "fmodT(5.3, 2.0) C" 1e-12 1.3 fm1C
  assertApprox "fmodT(-5.3, 2.0) IO" 1e-12 (-1.3) fm2IO
  assertApprox "fmodT(-5.3, 2.0) C" 1e-12 (-1.3) fm2C

  -- Float-to-int castT (Double/Float -> Int64/Int32/Word64/Word32)
  let cI64 :: Expr Double -> Expr Int64
      cI64 = castT
      cI32 :: Expr Double -> Expr Int32
      cI32 = castT
      cW64 :: Expr Double -> Expr Word64
      cW64 = castT
      cW32 :: Expr Float -> Expr Word32
      cW32 = castT
  i64IO <- runTensorIO serialCfg emptyDimEnv cI64 (-42.9)
  i64C <- runTensorC bCfg serialCfg emptyDimEnv cI64 (-42.9)
  assertEqual "castT Double->Int64 IO" (-42) i64IO
  assertEqual "castT Double->Int64 C" (-42) i64C

  i32IO <- runTensorIO serialCfg emptyDimEnv cI32 123.7
  i32C <- runTensorC bCfg serialCfg emptyDimEnv cI32 123.7
  assertEqual "castT Double->Int32 IO" 123 i32IO
  assertEqual "castT Double->Int32 C" 123 i32C

  w64IO <- runTensorIO serialCfg emptyDimEnv cW64 9876543210.4
  w64C <- runTensorC bCfg serialCfg emptyDimEnv cW64 9876543210.4
  assertEqual "castT Double->Word64 IO" 9876543210 w64IO
  assertEqual "castT Double->Word64 C" 9876543210 w64C

  w32IO <- runTensorIO serialCfg emptyDimEnv cW32 (77.9 :: Float)
  w32C <- runTensorC bCfg serialCfg emptyDimEnv cW32 (77.9 :: Float)
  assertEqual "castT Float->Word32 IO" 77 w32IO
  assertEqual "castT Float->Word32 C" 77 w32C

  -- AD through periodic wrap (x - L * floorT (x / L)) and fmodT
  let wrapFn :: Tab (IxFin 2) (Expr Double) -> Expr Double
      wrapFn t =
        let x = t ! IxConst 0
            boxL = t ! IxConst 1
            w = x - boxL * floorT (x / boxL)
         in 0.5 * w * w + fmodT x boxL
      inVec = VS.fromList [7.3, 3.0]
  gWrapIO <- runTensorIO serialCfg emptyDimEnv (grad wrapFn) inVec
  gWrapC <- runTensorC bCfg serialCfg emptyDimEnv (grad wrapFn) inVec
  -- At x=7.3, L=3.0: floor(7.3/3)=2, trunc(7.3/3)=2, w = 1.3
  -- d/dx = w * 1 + 1 = 2.3; d/dL = w * (-2) + (-2) = -4.6
  assertVecApprox "floorT/fmodT grad IO" 1e-11 (VS.fromList [2.3, -4.6]) gWrapIO
  assertVecApprox "floorT/fmodT grad C" 1e-11 (VS.fromList [2.3, -4.6]) gWrapC

--------------------------------------------------------------------------------
-- 5. 0-sized IxDyn
--------------------------------------------------------------------------------

testZeroSizedIxDyn :: Assertion
testZeroSizedIxDyn = do
  bCfg <- mkTestBuildCfg
  let env0 = bindDim "N" 0 emptyDimEnv
      mkVec :: Tab (IxDyn "N") (Expr Double)
      mkVec = forIx @(IxDyn "N") (\i -> castT (ixOrd i) + 1.0)
      mkSum :: Expr Double
      mkSum = sumIx @(IxDyn "N") (\i -> castT (ixOrd i) + 1.0)
      mkArgmin :: Expr Int64
      mkArgmin = argminIx @(IxDyn "N") (\i -> castT (ixOrd i) :: Expr Double)
      mkProdL :: Tab (IxProd (IxDyn "N") (IxFin 3)) (Expr Double)
      mkProdL = forIx (\(IxPair (IxOrd a) (IxOrd b)) -> castT (a + b))
      mkProdR :: Tab (IxProd (IxFin 3) (IxDyn "N")) (Expr Double)
      mkProdR = forIx (\(IxPair (IxOrd a) (IxOrd b)) -> castT (a + b))
  vIO <- runTensorIO serialCfg env0 mkVec
  vC <- runTensorC bCfg serialCfg env0 mkVec
  assertEqual "0-sized IxDyn vec IO len" 0 (VS.length vIO)
  assertEqual "0-sized IxDyn vec C len" 0 (VS.length vC)

  sIO <- runTensorIO serialCfg env0 mkSum
  sC <- runTensorC bCfg serialCfg env0 mkSum
  assertApprox "0-sized IxDyn sumIx IO" 1e-15 0.0 sIO
  assertApprox "0-sized IxDyn sumIx C" 1e-15 0.0 sC

  aIO <- runTensorIO serialCfg env0 mkArgmin
  aC <- runTensorC bCfg serialCfg env0 mkArgmin
  assertEqual "0-sized IxDyn argminIx IO" 0 aIO
  assertEqual "0-sized IxDyn argminIx C" 0 aC

  pLIO <- runTensorIO serialCfg env0 mkProdL
  pLC <- runTensorC bCfg serialCfg env0 mkProdL
  pRIO <- runTensorIO serialCfg env0 mkProdR
  pRC <- runTensorC bCfg serialCfg env0 mkProdR
  assertEqual "0-sized IxProd L IO len" 0 (VS.length pLIO)
  assertEqual "0-sized IxProd L C len" 0 (VS.length pLC)
  assertEqual "0-sized IxProd R IO len" 0 (VS.length pRIO)
  assertEqual "0-sized IxProd R C len" 0 (VS.length pRC)

--------------------------------------------------------------------------------
-- 6. TensorST scoping, whileSTM, peekTRef, liveMTab
--------------------------------------------------------------------------------

testTensorSTScopingAndWhile :: Assertion
testTensorSTScopingAndWhile = do
  bCfg <- mkTestBuildCfg
  -- Nested runTensorSTScalar allocates its own local TRef 0; verify outer TRef 0
  -- is preserved untouched on both IO and C.
  let nestedFn :: Expr Int64 -> Expr Int64
      nestedFn n = runTensorSTScalar @Int64 $ do
        outerRef <- newTRef (100 :: Expr Int64) -- TRef 0 in outer ST
        cntRef <- newTRef (0 :: Expr Int64) -- TRef 1 in outer ST
        whileSTM (pure (peekTRef cntRef .< n)) $ do
          let innerVal = runTensorSTScalar @Int64 $ do
                innerRef <- newTRef (1 :: Expr Int64) -- TRef 0 in inner ST!
                writeTRef innerRef (peekTRef innerRef + 6)
                readTRef innerRef
          cur <- readTRef outerRef
          writeTRef outerRef (cur + innerVal)
          c <- readTRef cntRef
          writeTRef cntRef (c + 1)
        readTRef outerRef
  rIO <- runTensorIO serialCfg emptyDimEnv nestedFn 5
  rC <- runTensorC bCfg serialCfg emptyDimEnv nestedFn 5
  assertEqual "nested TensorST scoping IO" 135 rIO
  assertEqual "nested TensorST scoping C" 135 rC

  -- Nested runTensorSTScalar inside letTab + foldScalarIx reading outer TRef
  -- (regression test for alphaCanonicalizeMulti preserving outer STRef env).
  let nestedCaptureFn :: Tab (IxFin 3) (Expr Int64) -> Tab (IxFin 3) (Expr Int64)
      nestedCaptureFn xs =
        let ys = letTab $ forIx @(IxFin 3) $ \i ->
              let x0 = xs ! i
               in foldScalarIx @(IxFin 3) @Int64
                    x0
                    ( \_ acc ->
                        whileScalar @Int64
                          (acc, 0 :: Expr Int64)
                          (\(_, k) -> k .< 2)
                          (\(v, k) -> (v + 1, k + 1))
                          fst
                    )
                    id
         in forIx @(IxFin 3) (\i -> ys ! i)
      capIn = VS.fromList [10, 20, 30]
  -- Each element runs 3 outer steps * 2 inner +1 steps = +6 -> [16, 26, 36]
  capIO <- runTensorIO serialCfg emptyDimEnv nestedCaptureFn capIn
  capC <- runTensorC bCfg serialCfg emptyDimEnv nestedCaptureFn capIn
  assertEqual "nested TensorST outer ref capture IO" (VS.fromList [16, 26, 36]) capIO
  assertEqual "nested TensorST outer ref capture C" (VS.fromList [16, 26, 36]) capC

  -- liveMTab with whileSTM
  let liveFn :: Tab (IxFin 5) (Expr Double) -> Tab (IxFin 5) (Expr Double)
      liveFn xs = runTensorST $ do
        mt <- newMTab xs
        let live = liveMTab mt
        idxR <- newTRef (1 :: Expr Int64)
        whileSTM (pure (peekTRef idxR .< 5)) $ do
          k <- readTRef idxR
          let prev = live ! IxOrd (k - 1)
              cur = live ! IxOrd k
          writeMTab mt (IxOrd k) (prev + cur)
          writeTRef idxR (k + 1)
        freezeMTab mt
      inV = VS.fromList [1, 2, 3, 4, 5]
  lIO <- runTensorIO serialCfg emptyDimEnv liveFn inV
  lC <- runTensorC bCfg serialCfg emptyDimEnv liveFn inV
  assertVecApprox "liveMTab + whileSTM IO" 1e-12 (VS.fromList [1, 3, 6, 10, 15]) lIO
  assertVecApprox "liveMTab + whileSTM C" 1e-12 (VS.fromList [1, 3, 6, 10, 15]) lC

--------------------------------------------------------------------------------
-- 7. argminIx and argmaxIx
--------------------------------------------------------------------------------

testArgminArgmax :: Assertion
testArgminArgmax = do
  bCfg <- mkTestBuildCfg
  let env5 = bindDim "N" 5 emptyDimEnv
      v = VS.fromList [3.0, -2.5, 4.0, -2.5, 4.0]
      fnMin :: Tab (IxDyn "N") (Expr Double) -> Expr Int64
      fnMin t = argminIx @(IxDyn "N") (t !)
      fnMax :: Tab (IxDyn "N") (Expr Double) -> Expr Int64
      fnMax t = argmaxIx @(IxDyn "N") (t !)
  minIO <- runTensorIO serialCfg env5 fnMin v
  minC <- runTensorC bCfg serialCfg env5 fnMin v
  maxIO <- runTensorIO serialCfg env5 fnMax v
  maxC <- runTensorC bCfg serialCfg env5 fnMax v
  -- Ties must return lowest ordinal index!
  assertEqual "argminIx tie-break IO" 1 minIO
  assertEqual "argminIx tie-break C" 1 minC
  assertEqual "argmaxIx tie-break IO" 2 maxIO
  assertEqual "argmaxIx tie-break C" 2 maxC

--------------------------------------------------------------------------------
-- 8. TensorPack multi-state loops + iterateStepPtrs
--------------------------------------------------------------------------------

testTensorPackLoops :: Assertion
testTensorPackLoops = do
  bCfg <- mkTestBuildCfg
  -- (a) Atomic simultaneous swap (x, y) -> (y, x) via foldTabIx
  let swapFn :: Expr Double -> Expr Double -> Tab (IxSum IxUnit IxUnit) (Expr Double)
      swapFn a b =
        let (x, y) = foldTabIx @(IxFin 3) @Double (a, b) (\_ (u, v) -> (v, u + 1.0))
         in packTab @Double (x, y)
  -- step 0: (a, b) -> (b, a+1)
  -- step 1: -> (a+1, b+1)
  -- step 2: -> (b+1, a+2)
  sIO <- runTensorIO serialCfg emptyDimEnv swapFn 10.0 20.0
  sC <- runTensorC bCfg serialCfg emptyDimEnv swapFn 10.0 20.0
  assertVecApprox "foldTabIx atomic swap IO" 1e-12 (VS.fromList [21.0, 12.0]) sIO
  assertVecApprox "foldTabIx atomic swap C" 1e-12 (VS.fromList [21.0, 12.0]) sC

  -- (b) Double-buffered stencil via iterateTab (verifies zero in-place aliasing)
  let stencilFn :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      stencilFn x0 =
        iterateTab @(IxFin 2) @Double x0 $ \_ cur ->
          forIx @(IxFin 4) $ \(IxOrd iOrd) ->
            cur ! IxOrd (remT (iOrd + 1) 4)
      inV = VS.fromList [10, 20, 30, 40]
  stIO <- runTensorIO serialCfg emptyDimEnv stencilFn inV
  stC <- runTensorC bCfg serialCfg emptyDimEnv stencilFn inV
  assertVecApprox "iterateTab cyclic shift IO" 1e-12 (VS.fromList [30, 40, 10, 20]) stIO
  assertVecApprox "iterateTab cyclic shift C" 1e-12 (VS.fromList [30, 40, 10, 20]) stC

  -- (c) Heterogeneous whileScalar nested inside forIx
  let escapeFn :: Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Int64)
      escapeFn cs = forIx @(IxFin 3) $ \i ->
        let c = cs ! i
         in whileScalar @Int64
              (0.0 :: Expr Double, 0 :: Expr Int64)
              (\(z, k) -> z * z .< 4.0 .&& k .< 20)
              (\(z, k) -> (z * z + c, k + 1))
              snd
      cVec = VS.fromList [0.0, 1.0, 3.0]
  -- c=0: stays 0 -> 20; c=1: 0->1->2 (2^2=4, stops at k=2); c=3: 0->3 (3^2=9, stops at k=1)
  eIO <- runTensorIO serialCfg emptyDimEnv escapeFn cVec
  eC <- runTensorC bCfg serialCfg emptyDimEnv escapeFn cVec
  assertEqual "whileScalar inside forIx IO" (VS.fromList [20, 2, 1]) eIO
  assertEqual "whileScalar inside forIx C" (VS.fromList [20, 2, 1]) eC

  -- (d) scanTabIx with V3 (Expr Double)
  let v3Scan :: Expr Double -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      v3Scan step =
        scanTabIx @(IxFin 3) @Double (V3 (0.0 :: Expr Double) 1.0 2.0) $ \_ (V3 x y z) ->
          V3 (x + step) (y * 2.0) (z + x)
  scIO <- runTensorIO serialCfg emptyDimEnv v3Scan 1.5
  scC <- runTensorC bCfg serialCfg emptyDimEnv v3Scan 1.5
  -- step 0: V3 1.5 2.0 2.0
  -- step 1: V3 3.0 4.0 3.5
  -- step 2: V3 4.5 8.0 6.5
  assertVecApprox "scanTabIx V3 IO" 1e-12 (VS.fromList [1.5, 2.0, 2.0, 3.0, 4.0, 3.5, 4.5, 8.0, 6.5]) scIO
  assertVecApprox "scanTabIx V3 C" 1e-12 (VS.fromList [1.5, 2.0, 2.0, 3.0, 4.0, 3.5, 4.5, 8.0, 6.5]) scC

  -- (e) iterateStepPtrs on IO vs C via withJanusC
  let stepFn ::
        Expr Int64 ->
        Tab (IxFin 1) (Expr Double) ->
        Tab (IxFin 2) (Expr Double) ->
        Tab (IxSum (IxFin 2) (IxFin 1)) (Expr Double)
      stepFn t ctx st =
        let rate = ctx ! IxConst 0
            nextSt = forIx @(IxFin 2) (\i -> (st ! i) + rate * (castT t + 1.0))
            diag = forIx @(IxFin 1) (const (sumIx @(IxFin 2) (nextSt !)))
         in packTab @Double (nextSt, diag)
      ctxV = VS.fromList [0.5]
      initV = VS.fromList [1.0, 2.0]
      nSteps = 4 :: Int
  mFinIO <- VSM.new 2
  mDiagIO <- VSM.new nSteps
  VS.unsafeWith ctxV $ \ctxP ->
    VS.unsafeWith initV $ \initP ->
      VSM.unsafeWith mFinIO $ \finP ->
        VSM.unsafeWith mDiagIO $ \diagP ->
          iterateStepPtrs @(IxFin 1) @(IxFin 2) @(IxFin 1) @Double @IO @Identity
            serialCfg
            emptyDimEnv
            stepFn
            (Identity (fromIntegral nSteps))
            (Identity ctxP)
            (Identity initP)
            (Identity finP)
            (Identity diagP)
  finIO <- VS.unsafeFreeze mFinIO
  diagIO <- VS.unsafeFreeze mDiagIO

  mFinC <- VSM.new 2
  mDiagC <- VSM.new nSteps
  withJanusC @PortableC
    bCfg
    ( (iterateStepPtrs @(IxFin 1) @(IxFin 2) @(IxFin 1) @Double @JanusCMCSE @JanusCCSE serialCfg emptyDimEnv stepFn) ::
        JanusCCSE Int64 ->
        JanusCCSE (Ptr Double) ->
        JanusCCSE (Ptr Double) ->
        JanusCCSE (Ptr Double) ->
        JanusCCSE (Ptr Double) ->
        JanusCMCSE ()
    )
    $ \runC ->
      VS.unsafeWith ctxV $ \ctxP ->
        VS.unsafeWith initV $ \initP ->
          VSM.unsafeWith mFinC $ \finP ->
            VSM.unsafeWith mDiagC $ \diagP ->
              runC (fromIntegral nSteps) ctxP initP finP diagP
  finC <- VS.unsafeFreeze mFinC
  diagC <- VS.unsafeFreeze mDiagC
  -- Sum_{t=0..3} 0.5*(t+1) = 0.5*(1+2+3+4) = 5.0 -> final = [6.0, 7.0]
  assertVecApprox "iterateStepPtrs final IO" 1e-12 (VS.fromList [6.0, 7.0]) finIO
  assertVecApprox "iterateStepPtrs final C" 1e-12 finIO finC
  assertVecApprox "iterateStepPtrs diags IO vs C" 1e-12 diagIO diagC

--------------------------------------------------------------------------------
-- 9. Janus.Tensor.Linalg
--------------------------------------------------------------------------------

testLinalg :: Assertion
testLinalg = do
  bCfg <- mkTestBuildCfg
  -- Static 3x3 linear solve requiring partial pivoting (zero on (0,0)!)
  let aVec = VS.fromList [0, 2, 1, 1, -2, -3, -1, 1, 2]
      bVec = VS.fromList [-8, 0, 3]
      -- True solution: x = [-4, -5, 2] -> check: 2*(-5)+2 = -8; -4+10-6 = 0; 4-5+4 = 3
      solve3 :: Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double) -> Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      solve3 = solveLinear
  xIO <- runTensorIO serialCfg emptyDimEnv solve3 aVec bVec
  xC <- runTensorC bCfg serialCfg emptyDimEnv solve3 aVec bVec
  assertVecApprox "solveLinear 3x3 pivoting IO" 1e-11 (VS.fromList [-4, -5, 2]) xIO
  assertVecApprox "solveLinear 3x3 pivoting C" 1e-11 (VS.fromList [-4, -5, 2]) xC

  -- Dynamic IxDyn solveLinear + choleskySolve on 4x4 SPD matrix
  let env4 = bindDim "N" 4 emptyDimEnv
      spdVec =
        VS.fromList
          [ 4, 1, 0.5, 0,
            1, 5, 1, 0.5,
            0.5, 1, 6, 1,
            0, 0.5, 1, 7
          ]
      rhs4 = VS.fromList [1, 2, 3, 4]
      solveDyn :: Tab (IxProd (IxDyn "N") (IxDyn "N")) (Expr Double) -> Tab (IxDyn "N") (Expr Double) -> Tab (IxDyn "N") (Expr Double)
      solveDyn = solveLinear
      cholDyn :: Tab (IxProd (IxDyn "N") (IxDyn "N")) (Expr Double) -> Tab (IxDyn "N") (Expr Double) -> Tab (IxDyn "N") (Expr Double)
      cholDyn = choleskySolve
      verifyRes :: Tab (IxProd (IxDyn "N") (IxDyn "N")) (Expr Double) -> Tab (IxDyn "N") (Expr Double) -> Tab (IxDyn "N") (Expr Double)
      verifyRes = matvec
  xDynIO <- runTensorIO serialCfg env4 solveDyn spdVec rhs4
  xDynC <- runTensorC bCfg serialCfg env4 solveDyn spdVec rhs4
  xCholIO <- runTensorIO serialCfg env4 cholDyn spdVec rhs4
  xCholC <- runTensorC bCfg serialCfg env4 cholDyn spdVec rhs4
  axIO <- runTensorIO serialCfg env4 verifyRes spdVec xCholIO
  assertVecApprox "solveLinear IxDyn IO vs C" 1e-12 xDynIO xDynC
  assertVecApprox "choleskySolve IxDyn vs solveLinear" 1e-11 xDynIO xCholIO
  assertVecApprox "choleskySolve IxDyn IO vs C" 1e-12 xCholIO xCholC
  assertVecApprox "choleskySolve A*x == b" 1e-11 rhs4 axIO

  -- linspaceTab, eyeTab, diagMatTab, tabFromList
  let gridFn :: Tab (IxFin 5) (Expr Double)
      gridFn = linspaceTab 0.0 1.0
  gIO <- runTensorIO serialCfg emptyDimEnv gridFn
  assertVecApprox "linspaceTab" 1e-12 (VS.fromList [0.0, 0.25, 0.5, 0.75, 1.0]) gIO

--------------------------------------------------------------------------------
-- 10. Janus.Tensor.PRNG
--------------------------------------------------------------------------------

testPRNG :: Assertion
testPRNG = do
  bCfg <- mkTestBuildCfg
  let seed = 0x123456789abcdef0 :: Word64
      uFn :: Expr Word64 -> Tab (IxFin 8) (Expr Double)
      uFn k = forIx @(IxFin 8) (randUniform01 k . castT . ixOrd)
      nFn :: Expr Word64 -> Tab (IxFin 8) (Expr Double)
      nFn k = forIx @(IxFin 8) (randNormal01 k . castT . ixOrd)
  uIO <- runTensorIO serialCfg emptyDimEnv uFn seed
  uC <- runTensorC bCfg serialCfg emptyDimEnv uFn seed
  nIO <- runTensorIO serialCfg emptyDimEnv nFn seed
  nC <- runTensorC bCfg serialCfg emptyDimEnv nFn seed
  assertEqual "PRNG uniform01 bit-exact IO vs C" uIO uC
  assertVecApprox "PRNG normal01 IO vs C" 1e-13 nIO nC
  assertBool "PRNG uniform01 in [0, 1)" (VS.all (\u -> u >= 0.0 && u < 1.0) uIO)

  -- AD through stochastic objective (reparameterization trick)
  let stochLoss :: Tab (IxFin 4) (Expr Double) -> Expr Double
      stochLoss theta =
        sumIx @(IxFin 4) $ \i ->
          let eps = randUniform01 (lit seed) (castT (ixOrd i))
           in (theta ! i) * eps
      theta0 = VS.fromList [1.0, 2.0, 3.0, 4.0]
  gIO <- runTensorIO serialCfg emptyDimEnv (grad stochLoss) theta0
  gC <- runTensorC bCfg serialCfg emptyDimEnv (grad stochLoss) theta0
  assertVecApprox "PRNG AD grad matches uniform draws IO" 1e-12 (VS.take 4 uIO) gIO
  assertVecApprox "PRNG AD grad matches uniform draws C" 1e-12 (VS.take 4 uIO) gC

--------------------------------------------------------------------------------
-- 11. Automatic Table Sharing, Automatic Scalar CSE, and Automatic LICM
--------------------------------------------------------------------------------

testAutoTableSharing :: Assertion
testAutoTableSharing = do
  bCfg <- mkTestBuildCfg
  -- 30-stage chain where every stage reads the previous stage TWICE,
  -- using ONLY plain `forIx` (ZERO manual `letTab`)!
  let chain30 :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      chain30 x0 = go (30 :: Int) x0
        where
          go 0 t = t
          go k t =
            let next = forIx @(IxFin 4) $ \i@(IxOrd iOrd) ->
                  let j = IxOrd (remT (iOrd + 1) 4)
                   in 0.5 * ((t ! i) + (t ! j)) + 0.01
             in go (k - 1) next
      xVec = VS.fromList [1.0, 2.0, 3.0, 4.0]
      -- Reference: each step averages neighbors + 0.01 (mean grows by 0.01/step -> 2.5 + 0.30 = 2.80)
      refStep v = VS.generate 4 (\i -> 0.5 * (v VS.! i + v VS.! ((i + 1) `mod` 4)) + 0.01)
      refOut = iterate refStep xVec !! 30
  outIO <- runTensorIO serialCfg emptyDimEnv chain30 xVec
  outC <- runTensorC bCfg serialCfg emptyDimEnv chain30 xVec
  let ilpCfg = serialCfg {ccILPConfig = defaultCPUILPConfig}
  outILP <- runTensorIO ilpCfg emptyDimEnv chain30 xVec
  assertVecApprox "auto-shared 30-stage forIx IO" 1e-12 refOut outIO
  assertVecApprox "auto-shared 30-stage forIx C" 1e-12 refOut outC
  assertVecApprox "auto-shared 30-stage forIx OptILP" 1e-12 refOut outILP

testAutoScalarCSEAndAD :: Assertion
testAutoScalarCSEAndAD = do
  bCfg <- mkTestBuildCfg
  -- 30-step plain Haskell `let` scalar diamond (ZERO manual `letExpr`)!
  -- Without ExprConst + cseRawNode this would be a 2^30 AST explosion.
  let stepD :: (Floating a) => a -> a
      stepD v = 0.5 * sin v + 0.25 * v * v + 0.1
      chainScalar :: Tab (IxFin 2) (Expr Double) -> Expr Double
      chainScalar xs =
        let go :: Int -> Expr Double -> Expr Double
            go 0 v = v
            go k v =
              let vNext = stepD v
               in go (k - 1) vNext
         in go 30 (xs ! IxConst 0) + go 30 (xs ! IxConst 1)
      refScalar x = iterate stepD x !! 30
      x0 = VS.fromList [0.4, -0.3]
      dx = VS.fromList [1.0, -0.5]
      eps = 1e-6
      refVal = refScalar 0.4 + refScalar (-0.3)
      fd0 = (refScalar (0.4 + eps) - refScalar (0.4 - eps)) / (2 * eps)
      fd1 = (refScalar (-0.3 + eps) - refScalar (-0.3 - eps)) / (2 * eps)
      fdLap =
        (refScalar (0.4 + eps) - 2 * refScalar 0.4 + refScalar (0.4 - eps)) / (eps * eps)
          + (refScalar (-0.3 + eps) - 2 * refScalar (-0.3) + refScalar (-0.3 - eps)) / (eps * eps)
  vIO <- runTensorIO serialCfg emptyDimEnv chainScalar x0
  vC <- runTensorC bCfg serialCfg emptyDimEnv chainScalar x0
  assertApprox "auto-CSE 30-step scalar IO" 1e-12 refVal vIO
  assertApprox "auto-CSE 30-step scalar C" 1e-12 refVal vC

  let jvpFn t dt = snd (jvp (\u -> forIx @IxUnit (\_ -> chainScalar u)) t dt) ! IxUnit
  jvpIO <- runTensorIO serialCfg emptyDimEnv jvpFn x0 dx
  jvpC <- runTensorC bCfg serialCfg emptyDimEnv jvpFn x0 dx
  assertApprox "auto-CSE 30-step forward AD (jvp) IO" 1e-7 (fd0 * 1.0 + fd1 * (-0.5)) jvpIO
  assertApprox "auto-CSE 30-step forward AD (jvp) C" 1e-7 (fd0 * 1.0 + fd1 * (-0.5)) jvpC

  gIO <- runTensorIO serialCfg emptyDimEnv (grad chainScalar) x0
  gC <- runTensorC bCfg serialCfg emptyDimEnv (grad chainScalar) x0
  assertVecApprox "auto-CSE 30-step reverse AD (grad) IO" 1e-7 (VS.fromList [fd0, fd1]) gIO
  assertVecApprox "auto-CSE 30-step reverse AD (grad) C" 1e-7 (VS.fromList [fd0, fd1]) gC

  lapIO <- runTensorIO serialCfg emptyDimEnv (laplacian chainScalar) x0
  assertApprox "auto-CSE 30-step Laplacian (DOF) IO" 1e-4 fdLap lapIO

  -- Also verify 30-step plain Haskell `let` chain starting from an `ExprOpen`
  -- leaf (`sumIx`), ensuring `ExprOpen` level-memoization prevents 2^30 blowup.
  let openChainScalar :: Tab (IxFin 2) (Expr Double) -> Expr Double
      openChainScalar xs =
        let go :: Int -> Expr Double -> Expr Double
            go 0 v = v
            go k v =
              let vNext = stepD v
               in go (k - 1) vNext
         in go 30 (sumIx @(IxFin 2) (xs !))
      refOpen = refScalar (0.4 + (-0.3))
  openIO <- runTensorIO serialCfg emptyDimEnv openChainScalar x0
  openC <- runTensorC bCfg serialCfg emptyDimEnv openChainScalar x0
  assertApprox "auto-CSE 30-step ExprOpen (sumIx) IO" 1e-12 refOpen openIO
  assertApprox "auto-CSE 30-step ExprOpen (sumIx) C" 1e-12 refOpen openC

testAutoLICMAndIfTSafety :: Assertion
testAutoLICMAndIfTSafety = do
  bCfg <- mkTestBuildCfg
  -- (a) Nested EReduce LICM: plain `let best = minIx ... in minIx (\i -> select (x!i <= best) ...)`
  -- without manual `letExpr` must hoist the inner `EReduce` into an outer `ELet`!
  let plainArgmin :: Tab (IxFin 8) (Expr Double) -> Expr Int64
      plainArgmin xs =
        let best = minIx @(IxFin 8) (xs !)
         in minIx @(IxFin 8) (\i -> select ((xs ! i) .<= best) (ixOrd i) 8)
      cseArgminNode = cseRawNode (buildTensorFn plainArgmin)
  case cseArgminNode of
    NFor _ SIxUnit _ (ELet _ _ (EReduce {}) (EReduce {})) -> pure ()
    _ -> assertFailure "Expected cseRawNode to hoist loop-invariant inner EReduce into outer ELet"
  let v8 = VS.fromList [3.0, 1.0, -2.5, 4.0, -2.5, 0.0, 7.0, 2.0]
  amIO <- runTensorIO serialCfg emptyDimEnv plainArgmin v8
  amC <- runTensorC bCfg serialCfg emptyDimEnv plainArgmin v8
  assertEqual "LICM plainArgmin IO" 2 amIO
  assertEqual "LICM plainArgmin C" 2 amC

  -- (b) TensorST STFor/STWhile LICM (FluidSim advectDyeCFL pattern without manual TRef hoisting!):
  -- `maxIx` reading immutable input inside `forST_` inside `whileST` must be hoisted BEFORE `STWhile`!
  let stLoopFn :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      stLoopFn xs = runTensorST @(IxFin 8) $ do
        outM <- newMTab (forIx @(IxFin 8) (const (0.0 :: Expr Double)))
        stepRef <- newTRef (0 :: Expr Int64)
        whileST (peekTRef stepRef .< 3) $ do
          let mx = maxIx @(IxFin 8) (xs !)
          forST_ @(IxFin 8) $ \i -> do
            cur <- readMTab outM i
            writeMTab outM i (cur + (xs ! i) / (mx + 1.0))
          modifyTRef stepRef (+ 1)
        freezeMTab outM
      cseSTNode = cseRawNode (buildTensorFn stLoopFn)
  case cseSTNode of
    NRunST _ _ (STProgram stms _) ->
      let hasHoistedBeforeWhile = case dropWhile (\case STWhile {} -> False; _ -> True) stms of
            (STWhile {} : _) ->
              any (\case STNewRef _ (EReduce {}) -> True; _ -> False) (takeWhile (\case STWhile {} -> False; _ -> True) stms)
            _ -> False
       in assertBool "Expected cseRawNode to hoist invariant EReduce into STNewRef before STWhile" hasHoistedBeforeWhile
    _ -> assertFailure "Expected NRunST for stLoopFn"
  let refST = VS.map (\x -> 3.0 * x / (7.0 + 1.0)) v8
  stIO <- runTensorIO serialCfg emptyDimEnv stLoopFn v8
  stC <- runTensorC bCfg serialCfg emptyDimEnv stLoopFn v8
  assertVecApprox "LICM TensorST STWhile/STFor IO" 1e-12 refST stIO
  assertVecApprox "LICM TensorST STWhile/STFor C" 1e-12 refST stC

  -- (c) EIf safety under auto-CSE: repeated `1/x` inside then-branch must NOT be hoisted above EIf!
  let guardedFn :: Tab (IxFin 2) (Expr Double) -> Expr Double
      guardedFn xs =
        let x = xs ! IxConst 0
            y = xs ! IxConst 1
         in ifT (x ./= 0.0) (1.0 / x + 1.0 / x + y * y) (y * y)
      zIn = VS.fromList [0.0, 3.0]
      nzIn = VS.fromList [2.0, 3.0]
  g0IO <- runTensorIO serialCfg emptyDimEnv guardedFn zIn
  g0C <- runTensorC bCfg serialCfg emptyDimEnv guardedFn zIn
  g2IO <- runTensorIO serialCfg emptyDimEnv guardedFn nzIn
  g2C <- runTensorC bCfg serialCfg emptyDimEnv guardedFn nzIn
  assertApprox "auto-CSE EIf guard at x=0 IO" 1e-12 9.0 g0IO
  assertApprox "auto-CSE EIf guard at x=0 C" 1e-12 9.0 g0C
  assertApprox "auto-CSE EIf guard at x=2 IO" 1e-12 10.0 g2IO
  assertApprox "auto-CSE EIf guard at x=2 C" 1e-12 10.0 g2C
  grad0IO <- runTensorIO serialCfg emptyDimEnv (grad guardedFn) zIn
  grad0C <- runTensorC bCfg serialCfg emptyDimEnv (grad guardedFn) zIn
  assertVecApprox "auto-CSE EIf guard grad at x=0 IO (no NaN)" 1e-12 (VS.fromList [0.0, 6.0]) grad0IO
  assertVecApprox "auto-CSE EIf guard grad at x=0 C (no NaN)" 1e-12 (VS.fromList [0.0, 6.0]) grad0C

  -- (d) Capture-avoiding substIxVar across nested ELet binders during fusion & OptILP inlining:
  let innerCapture :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      innerCapture xs = forIx @(IxFin 3) $ \(IxOrd iOrd) ->
        letExpr (iOrd .< 2) $ \c ->
          select c (xs ! IxOrd (select c iOrd 0)) (xs ! IxConst 3)
      outerCapture :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      outerCapture xs =
        let t = innerCapture xs
         in forIx @(IxFin 6) $ \(IxOrd jOrd) ->
              letExpr (jOrd .< 3) $ \c ->
                select c (xs ! IxOrd (select c jOrd 0)) (t ! IxOrd (select c 0 (jOrd - 3)))
      capIn = VS.fromList [10.0, 20.0, 30.0, 40.0]
      capRef = VS.fromList [10.0, 20.0, 30.0, 10.0, 20.0, 40.0]
      ilpCfg = serialCfg {ccILPConfig = defaultCPUILPConfig}
  capClassicIO <- runTensorIO serialCfg emptyDimEnv outerCapture capIn
  capClassicC <- runTensorC bCfg serialCfg emptyDimEnv outerCapture capIn
  capILPIO <- runTensorIO ilpCfg emptyDimEnv outerCapture capIn
  capILPC <- runTensorC bCfg ilpCfg emptyDimEnv outerCapture capIn
  assertVecApprox "capture-avoiding ELet fusion Classic IO" 1e-12 capRef capClassicIO
  assertVecApprox "capture-avoiding ELet fusion Classic C" 1e-12 capRef capClassicC
  assertVecApprox "capture-avoiding ELet fusion OptILP IO" 1e-12 capRef capILPIO
  assertVecApprox "capture-avoiding ELet fusion OptILP C" 1e-12 capRef capILPC
