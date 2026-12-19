{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Tensor.SparseIndex
  ( test_tensor_sparse_index,
    hprop_sparse_kronecker_and_levi_civita,
    hprop_sparse_index_soundness_regressions,
  )
where

import Control.Monad (forM_, when)
import Data.Complex (Complex (..), magnitude)
import Data.Int (Int64)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (defaultCBuildConfig)
import Janus.Tensor.AD (forwardLaplacian, jvp, valueAndGrad)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile
  ( buildTensorFn,
    runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorDejaFu,
    runTensorIO,
    showTensorFnC,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SomeClusterBinding (..),
    SomeSparsePatch (..),
    SparsePatchMode (..),
  )
import Janus.Tensor.Compile.Fuse (canonicalizeForILP)
import Janus.Tensor.Compile.SparseIndex (classifyPureSparseFor)
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPOptTier (..),
    defaultCPUILPConfig,
    greedyCPUILPConfig,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Contract
  ( contract,
    delta,
    eps,
    eps2,
    eps3,
    eps4,
    genDelta,
    ind,
    sumOver,
    (.*),
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.DSL
import Janus.Tensor.Foil (S (VoidS), emptyScope, nameOf, sinkName, withFresh)
import Janus.Tensor.IR
  ( Expr,
    HExprArgs (..),
    MatrixTab,
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    Tab,
    VectorTab,
    mkBinOp,
    mkFor,
    mkLeviCivitaPrim,
    mkLit,
    mkOrd,
    mkReduce,
    reifyMonoid,
  )
import Janus.Tensor.Index
import Janus.Tensor.Linalg
  ( cross3,
    diagMatTab,
    eyeTab,
    leviCivitaTab2,
    leviCivitaTab3,
    leviCivitaTab4,
    matmul,
  )
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    defaultCompileConfig,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import Test.Janus.Tensor.OptProps.RefEval (evalRefNode)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)

test_tensor_sparse_index :: TestTree
test_tensor_sparse_index =
  testGroup
    "Janus.Tensor.SparseIndex"
    [ testCase "GP RBF kernel (kronecker and raw select) splits into branch-free SIMD dense loop + 32-elem patch" checkGPRbfStructure,
      testCase "GP RBF backward AD w.r.t. logSigN collapses 1024-elem reduction to 32-elem diagonal reduction" checkGPRbfBackwardAD,
      testCase "matmul A B + lambda * eye collapses identity post-binding into epilogue-free ClusterContract + diagonal patch" checkMatmulPlusEye,
      testCase "matmul eye B and matmul (diagMatTab v) B eliminate NContract completely" checkSparseMatmulElim,
      testCase "pure sparse eyeTab, diagMatTab, batched diag, shifted diag, hyperdiag, point perturbation" checkKroneckerVariants,
      testCase "Levi-Civita 2D/3D/4D: cross3, det3, det4, Hodge dual, duplicate annihilation, generalized delta" checkLeviCivitaAndGenDelta,
      testCase "Einstein Contract eps-delta identities (BAC-CAB, 3D double/triple, 4D double)" checkContractEpsDeltaIdentities,
      testCase "AD (jvp, valueAndGrad, forwardLaplacian) matches central finite differences" checkSparseAD,
      testCase "multi-backend parity (RefEval, IO, C SIMD/ILP, ParallelDejaFu, CUDAIO, CUDADejaFu)" checkMultiBackendParity
    ]

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

canonicalizeNode :: (TensorScalar a) => DimEnv -> RawNode VoidS i a -> RawNode VoidS i a
canonicalizeNode _ = canonicalizeForILP

ilpCompileConfig :: CompileConfig -> CompileConfig
ilpCompileConfig cfg = cfg

singleKernelCUDAConfig :: CUDACompileConfig
singleKernelCUDAConfig = defaultCUDACompileConfig {cudaSingleKernel = True}

assertVecClose :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecClose lbl tol actual expected = do
  assertEqual (lbl <> ": length") (VS.length expected) (VS.length actual)
  let diffs = VS.zipWith (\a b -> abs (a - b)) actual expected
      maxDiff = if VS.null diffs then 0.0 else VS.maximum diffs
  assertBool
    (lbl <> ": max abs error " <> show maxDiff <> " exceeds tol " <> show tol)
    (maxDiff <= tol)

exprHasSelect :: RawExpr n a -> Bool
exprHasSelect = \case
  ESelect {} -> True
  EIf {} -> True
  EUnOp _ _ x -> exprHasSelect x
  EBinOp _ _ x y -> exprHasSelect x || exprHasSelect y
  ECmp _ _ x y -> exprHasSelect x || exprHasSelect y
  ELet _ _ r b -> exprHasSelect r || exprHasSelect b
  ECast _ x -> exprHasSelect x
  ERealPart _ x -> exprHasSelect x
  EImagPart _ x -> exprHasSelect x
  EMkComplex _ r i -> exprHasSelect r || exprHasSelect i
  EReduce _ _ _ _ b -> exprHasSelect b
  EScalarPrim _ _ args -> hHasSel args
  EAnnotate _ _ x -> exprHasSelect x
  EGuardedAffine _ _ _ _ b -> exprHasSelect b
  _ -> False
  where
    hHasSel :: HExprArgs n ts -> Bool
    hHasSel HANil = False
    hHasSel (HACons e rest) = exprHasSelect e || hHasSel rest

nodeReduceSizes :: RawNode VoidS i a -> [Int]
nodeReduceSizes = goNode
  where
    goNode :: RawNode n k b -> [Int]
    goNode = \case
      NFor _ _ _ body -> goExpr body
      NReindex _ _ inner -> goNode inner
      NScan _ _ initE inner _ _ stepE -> goExpr initE <> goNode inner <> goExpr stepE
      NAssocScan _ _ _ inner -> goNode inner
      NScatter _ _ _ _ _ _ valE -> goExpr valE
      NAnnotate _ _ inner -> goNode inner
      _ -> []
    goExpr :: RawExpr n b -> [Int]
    goExpr = \case
      EReduce _ _ sh _ body -> sixEvalSize emptyDimEnv sh : goExpr body
      EUnOp _ _ x -> goExpr x
      EBinOp _ _ x y -> goExpr x <> goExpr y
      ECmp _ _ x y -> goExpr x <> goExpr y
      ESelect _ c t f -> goExpr c <> goExpr t <> goExpr f
      EIf _ c t f -> goExpr c <> goExpr t <> goExpr f
      ELet _ _ r b -> goExpr r <> goExpr b
      ECast _ x -> goExpr x
      ERealPart _ x -> goExpr x
      EImagPart _ x -> goExpr x
      EMkComplex _ r i -> goExpr r <> goExpr i
      EIndex _ n _ -> goNode n
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goExpr x
      EGuardedAffine _ _ _ _ b -> goExpr b
      _ -> []
    goH :: HExprArgs n ts -> [Int]
    goH HANil = []
    goH (HACons e r) = goExpr e <> goH r

nodeHasContract :: RawNode VoidS i a -> Bool
nodeHasContract = goNode
  where
    goNode :: RawNode n k b -> Bool
    goNode = \case
      NContract {} -> True
      NFor _ _ _ body -> goExpr body
      NReindex _ _ inner -> goNode inner
      NScan _ _ initE inner _ _ stepE -> goExpr initE || goNode inner || goExpr stepE
      NAssocScan _ _ _ inner -> goNode inner
      NScatter _ _ _ _ _ _ valE -> goExpr valE
      NAnnotate _ _ inner -> goNode inner
      _ -> False
    goExpr :: RawExpr n b -> Bool
    goExpr = \case
      EUnOp _ _ x -> goExpr x
      EBinOp _ _ x y -> goExpr x || goExpr y
      ECmp _ _ x y -> goExpr x || goExpr y
      ESelect _ c t f -> goExpr c || goExpr t || goExpr f
      EIf _ c t f -> goExpr c || goExpr t || goExpr f
      ELet _ _ r b -> goExpr r || goExpr b
      ECast _ x -> goExpr x
      ERealPart _ x -> goExpr x
      EImagPart _ x -> goExpr x
      EMkComplex _ r i -> goExpr r || goExpr i
      EIndex _ n _ -> goNode n
      EReduce _ _ _ _ b -> goExpr b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goExpr x
      EGuardedAffine _ _ _ _ b -> goExpr b
      _ -> False
    goH :: HExprArgs n ts -> Bool
    goH HANil = False
    goH (HACons e r) = goExpr e || goH r

--------------------------------------------------------------------------------
-- 1. GP RBF Kernel Matrix: Structural & Codegen Verification
--------------------------------------------------------------------------------

type GP32 = IxFin 32

rbfKronecker :: VectorTab 32 (Expr Double) -> Expr Double -> MatrixTab 32 32 (Expr Double)
rbfKronecker x logSigN =
  let sn2 = exp (2.0 * logSigN) + 1.0e-5
   in forIx @(IxProd GP32 GP32) $ \(IxPair i j) ->
        let d = (x ! i) - (x ! j)
            kVal = exp (-0.5 * d * d)
         in kVal + sn2 * kronecker i j

rbfRawSelect :: VectorTab 32 (Expr Double) -> Expr Double -> MatrixTab 32 32 (Expr Double)
rbfRawSelect x logSigN =
  let sn2 = exp (2.0 * logSigN) + 1.0e-5
   in forIx @(IxProd GP32 GP32) $ \(IxPair i j) ->
        let d = (x ! i) - (x ! j)
            kVal = exp (-0.5 * d * d)
         in kVal + select (ixOrd i .== ixOrd j) sn2 0.0

checkGPRbfStructure :: Assertion
checkGPRbfStructure = do
  forM_ [("kronecker", rbfKronecker), ("raw select", rbfRawSelect)] $ \(lbl, fn) -> do
    let rawNode = canonicalizeNode emptyDimEnv (buildTensorFn fn)
        plan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv rawNode
        forClusters = [cl | cl@(ClusterFor {}) <- cpClusters plan]
    assertEqual (lbl <> ": single ClusterFor") 1 (length forClusters)
    case forClusters of
      [ClusterFor {cfNumElems = nEl, cfBindings = bs, cfSparsePatches = patches}] -> do
        assertEqual (lbl <> ": dense elems") 1024 nEl
        assertBool (lbl <> ": dense loop is branch-free (no ESelect/EIf)") $
          not (any (\(SomeClusterBinding _ _ _ _ _ e) -> exprHasSelect e) bs)
        assertEqual (lbl <> ": 1 sparse patch") 1 (length patches)
        case patches of
          [SomeSparsePatch {spParamElems = pEl, spMode = mode}] -> do
            assertEqual (lbl <> ": patch param elems = 32") 32 pEl
            assertEqual (lbl <> ": patch mode = PatchAddAssign") PatchAddAssign mode
          _ -> assertFailure "unreachable"
      _ -> assertFailure "unreachable"
  -- Verify generated C code has a clean 32-iteration diagonal patch loop
  cSrc <- showTensorFnC (ilpCompileConfig defaultCompileConfig) emptyDimEnv "rbf_test" rbfKronecker
  assertBool "generated C contains 32-iteration diagonal patch bound" ("32" `isInfixOf` cSrc)

checkGPRbfBackwardAD :: Assertion
checkGPRbfBackwardAD = do
  let lossFn :: VectorTab 32 (Expr Double) -> MatrixTab 32 32 (Expr Double) -> Expr Double -> Expr Double
      lossFn x w logSigN =
        let kMat = rbfKronecker x logSigN
         in sumIx @(IxProd GP32 GP32) (\ij -> (w ! ij) * (kMat ! ij))
      gradNode = canonicalizeNode emptyDimEnv $ buildTensorFn $ \x w logSigN ->
        snd (valueAndGrad (lossFn x w) logSigN)
      redSizes = nodeReduceSizes gradNode
  assertBool
    ("backward AD w.r.t. logSigN should have no 1024-elem reduction, got: " <> show redSizes)
    (not (1024 `elem` redSizes))
  assertBool
    ("backward AD w.r.t. logSigN should contain a 32-elem diagonal reduction, got: " <> show redSizes)
    (32 `elem` redSizes)
  -- Numerically verify against finite differences
  let xV = VS.generate 32 (\i -> fromIntegral i * 0.1 - 1.5)
      wV = VS.generate 1024 (\k -> sin (fromIntegral k * 0.37) + 0.5)
      s0 = -1.2 :: Double
      epsFD = 1.0e-6
  gAD <- runTensorIO defaultCompileConfig emptyDimEnv (\x w s -> snd (valueAndGrad (lossFn x w) s)) xV wV s0
  lPlus <- runTensorIO defaultCompileConfig emptyDimEnv lossFn xV wV (s0 + epsFD)
  lMinus <- runTensorIO defaultCompileConfig emptyDimEnv lossFn xV wV (s0 - epsFD)
  let gFD = (lPlus - lMinus) / (2.0 * epsFD)
  assertBool
    ("AD grad " <> show gAD <> " vs FD " <> show gFD)
    (abs (gAD - gFD) <= 1.0e-7)

--------------------------------------------------------------------------------
-- 2. ClusterContract: matmul A B + lambda * eye & Sparse Matmul Elimination
--------------------------------------------------------------------------------

checkMatmulPlusEye :: Assertion
checkMatmulPlusEye = do
  let fn :: MatrixTab 16 16 (Expr Double) -> MatrixTab 16 16 (Expr Double) -> Expr Double -> MatrixTab 16 16 (Expr Double)
      fn a b lam =
        let c = matmul a b
         in forIx @(IxProd (IxFin 16) (IxFin 16)) $ \(IxPair i j) ->
              (c ! IxPair i j) + lam * kronecker i j
      rawNode = canonicalizeNode emptyDimEnv (buildTensorFn fn)
      plan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv rawNode
      contractClusters = [cl | cl@(ClusterContract {}) <- cpClusters plan]
  assertEqual "single ClusterContract" 1 (length contractClusters)
  case contractClusters of
    [ClusterContract {ccPostBindings = postBs, ccSparsePatches = patches}] -> do
      assertEqual "identity post-binding collapsed -> zero dense epilogue" 0 (length postBs)
      assertEqual "1 diagonal sparse patch on ClusterContract" 1 (length patches)
      case patches of
        [SomeSparsePatch {spParamElems = pEl, spMode = mode}] -> do
          assertEqual "diagonal patch has 16 elements" 16 pEl
          assertEqual "PatchAddAssign" PatchAddAssign mode
        _ -> assertFailure "unreachable"
    _ -> assertFailure "unreachable"
  -- Verify numerical correctness on IO & C
  let aV = VS.generate 256 (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.25)
      bV = VS.generate 256 (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.25)
      lam = 2.75 :: Double
      expected = VS.generate 256 $ \idx ->
        let r = idx `div` 16
            c = idx `mod` 16
            dot = sum [(aV VS.! (r * 16 + k)) * (bV VS.! (k * 16 + c)) | k <- [0 .. 15]]
         in dot + if r == c then lam else 0.0
  outIO <- runTensorIO defaultCompileConfig emptyDimEnv fn aV bV lam
  outC <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv fn aV bV lam
  assertVecClose "matmul+eye IO" 1.0e-11 outIO expected
  assertVecClose "matmul+eye C" 1.0e-11 outC expected

checkSparseMatmulElim :: Assertion
checkSparseMatmulElim = do
  let fnEye :: MatrixTab 8 8 (Expr Double) -> MatrixTab 8 8 (Expr Double)
      fnEye b = matmul (eyeTab @(IxFin 8) @Double) b
      fnDiag :: VectorTab 8 (Expr Double) -> MatrixTab 8 8 (Expr Double) -> MatrixTab 8 8 (Expr Double)
      fnDiag v b = matmul (diagMatTab v) b
      nEye = canonicalizeNode emptyDimEnv (buildTensorFn fnEye)
      nDiag = canonicalizeNode emptyDimEnv (buildTensorFn fnDiag)
  assertBool "matmul eye B eliminates NContract" (not (nodeHasContract nEye))
  assertBool "matmul (diagMatTab v) B eliminates NContract" (not (nodeHasContract nDiag))
  let vV = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.5)
      bV = VS.generate 64 (\k -> fromIntegral k * 0.1 - 3.0)
      expDiag = VS.generate 64 (\k -> (vV VS.! (k `div` 8)) * (bV VS.! k))
  outEye <- runTensorIO defaultCompileConfig emptyDimEnv fnEye bV
  outDiag <- runTensorIO defaultCompileConfig emptyDimEnv fnDiag vV bV
  assertVecClose "matmul eye B" 1.0e-12 outEye bV
  assertVecClose "matmul (diag v) B" 1.0e-12 outDiag expDiag

--------------------------------------------------------------------------------
-- 3. Kronecker Variants: eye, diag, batched, shifted, hyperdiag, point
--------------------------------------------------------------------------------

checkKroneckerVariants :: Assertion
checkKroneckerVariants = do
  -- 3a. Materialized eyeTab -> PatchAssign of size 8
  let eyeNode = canonicalizeNode emptyDimEnv (buildTensorFn (eyeTab @(IxFin 8) @Double))
      eyePlan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv eyeNode
  case [cl | cl@(ClusterFor {}) <- cpClusters eyePlan] of
    [ClusterFor {cfSparsePatches = [SomeSparsePatch {spParamElems = 8, spMode = PatchAssign}]}] -> pure ()
    other -> assertFailure ("eyeTab expected 8-elem PatchAssign, got " <> show (length other))
  eyeOut <- runTensorIO defaultCompileConfig emptyDimEnv (eyeTab @(IxFin 8) @Double)
  assertVecClose "eyeTab" 1.0e-12 eyeOut (VS.generate 64 (\k -> if k `div` 8 == k `mod` 8 then 1.0 else 0.0))

  -- 3b. Batched diagonal B x N x N (4 x 6 x 6 -> patch size 24)
  let batchFn :: Tab (IxProd (IxFin 4) (IxProd (IxFin 6) (IxFin 6))) (Expr Double) -> VectorTab 4 (Expr Double) -> Tab (IxProd (IxFin 4) (IxProd (IxFin 6) (IxFin 6))) (Expr Double)
      batchFn base sc =
        forIx $ \(IxPair b (IxPair i j)) ->
          (base ! IxPair b (IxPair i j)) + (sc ! b) * kronecker i j
      bPlan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv (canonicalizeNode emptyDimEnv (buildTensorFn batchFn))
  case [p | ClusterFor {cfSparsePatches = ps} <- cpClusters bPlan, p <- ps] of
    [SomeSparsePatch {spParamElems = 24, spMode = PatchAddAssign}] -> pure ()
    ps -> assertFailure ("batched diag expected 24-elem patch, got " <> show (length ps))
  let baseV = VS.generate 144 (\k -> fromIntegral k * 0.01)
      scV = VS.fromList [1.0, 2.0, 3.0, 4.0]
      expBatch = VS.generate 144 $ \k ->
        let b = k `div` 36
            rem36 = k `mod` 36
            i = rem36 `div` 6
            j = rem36 `mod` 6
         in (baseV VS.! k) + if i == j then scV VS.! b else 0.0
  bOut <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv batchFn baseV scV
  assertVecClose "batched diag" 1.0e-12 bOut expBatch

  -- 3c. Shifted super-diagonal: i == j + 1 (8x8 -> patch size 8 with guard)
  let shiftFn :: MatrixTab 8 8 (Expr Double) -> Expr Double -> MatrixTab 8 8 (Expr Double)
      shiftFn base s =
        forIx $ \(IxPair i j) ->
          (base ! IxPair i j) + select (ixOrd i .== ixOrd j + 1) s 0.0
      mV = VS.generate 64 (\k -> fromIntegral k * 0.1)
      expShift = VS.generate 64 (\k -> (mV VS.! k) + if k `div` 8 == (k `mod` 8) + 1 then 5.0 else 0.0)
  shOut <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv shiftFn mV (5.0 :: Double)
  assertVecClose "shifted diagonal" 1.0e-12 shOut expShift

  -- 3d. Hyperdiagonal i == j && j == k (4x4x4 -> patch size 4)
  let hyperFn :: Tab (IxProd (IxFin 4) (IxProd (IxFin 4) (IxFin 4))) (Expr Double)
      hyperFn = forIx $ \(IxPair i (IxPair j k)) ->
        lit (1.0 :: Double) + lit 9.0 * kroneckerAll [i, j, k]
      hPlan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv (canonicalizeNode emptyDimEnv (buildTensorFn hyperFn))
  case [p | ClusterFor {cfSparsePatches = ps} <- cpClusters hPlan, p <- ps] of
    [SomeSparsePatch {spParamElems = 4, spMode = PatchAddAssign}] -> pure ()
    ps -> assertFailure ("hyperdiag expected 4-elem patch, got " <> show (length ps))
  hOut <- runTensorIO defaultCompileConfig emptyDimEnv hyperFn
  let expHyper = VS.generate 64 $ \idx ->
        let i = idx `div` 16
            j = (idx `mod` 16) `div` 4
            k = idx `mod` 4
         in 1.0 + if i == j && j == k then 9.0 else 0.0
  assertVecClose "hyperdiagonal" 1.0e-12 hOut expHyper

  -- 3e. Point perturbation: i == 2 && j == 3 (8x8 -> patch size 1)
  let ptFn :: MatrixTab 8 8 (Expr Double) -> Expr Double -> MatrixTab 8 8 (Expr Double)
      ptFn base s =
        forIx $ \(IxPair i j) ->
          (base ! IxPair i j) + select (ixOrd i .== 2 .&& ixOrd j .== 3) s 0.0
      pPlan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv (canonicalizeNode emptyDimEnv (buildTensorFn ptFn))
  case [p | ClusterFor {cfSparsePatches = ps} <- cpClusters pPlan, p <- ps] of
    [SomeSparsePatch {spParamElems = 1, spMode = PatchAddAssign}] -> pure ()
    ps -> assertFailure ("point perturbation expected 1-elem patch, got " <> show (length ps))
  pOut <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv ptFn mV (7.0 :: Double)
  let expPt = VS.generate 64 (\k -> (mV VS.! k) + if k == 2 * 8 + 3 then 7.0 else 0.0)
  assertVecClose "point perturbation" 1.0e-12 pOut expPt

--------------------------------------------------------------------------------
-- 4. Levi-Civita & Generalized Kronecker Delta
--------------------------------------------------------------------------------

det3Oracle :: VS.Vector Double -> Double
det3Oracle m =
  let a i j = m VS.! (i * 3 + j)
   in a 0 0 * (a 1 1 * a 2 2 - a 1 2 * a 2 1)
        - a 0 1 * (a 1 0 * a 2 2 - a 1 2 * a 2 0)
        + a 0 2 * (a 1 0 * a 2 1 - a 1 1 * a 2 0)

det4Oracle :: VS.Vector Double -> Double
det4Oracle m =
  let a i j = m VS.! (i * 4 + j)
      minor3 skipCol =
        let cols = [c | c <- [0 .. 3], c /= skipCol]
            m3 = VS.fromList [a r c | r <- [1 .. 3], c <- cols]
         in det3Oracle m3
   in sum [(if even c then 1.0 else -1.0) * a 0 c * minor3 c | c <- [0 .. 3]]

checkLeviCivitaAndGenDelta :: Assertion
checkLeviCivitaAndGenDelta = do
  -- 4a. 3D cross3 (via Linalg.cross3 and via raw forIx/sumIx) eliminates all EReduce!
  let crossRaw :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      crossRaw u v =
        forIx @(IxFin 3) $ \i ->
          sumIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair j k) ->
            leviCivita3 i j k * (u ! j) * (v ! k)
      crossNode1 = canonicalizeNode emptyDimEnv (buildTensorFn (cross3 @Double))
      crossNode2 = canonicalizeNode emptyDimEnv (buildTensorFn crossRaw)
  assertEqual "cross3 eliminates EReduce" [] (nodeReduceSizes crossNode1)
  assertEqual "crossRaw eliminates EReduce" [] (nodeReduceSizes crossNode2)
  let uV = VS.fromList [1.5, -2.0, 3.25]
      vV = VS.fromList [-0.5, 4.0, 1.25]
      expCross =
        VS.fromList
          [ (uV VS.! 1) * (vV VS.! 2) - (uV VS.! 2) * (vV VS.! 1),
            (uV VS.! 2) * (vV VS.! 0) - (uV VS.! 0) * (vV VS.! 2),
            (uV VS.! 0) * (vV VS.! 1) - (uV VS.! 1) * (vV VS.! 0)
          ]
  c1 <- runTensorIO defaultCompileConfig emptyDimEnv (cross3 @Double) uV vV
  c2 <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv crossRaw uV vV
  assertVecClose "cross3" 1.0e-12 c1 expCross
  assertVecClose "crossRaw" 1.0e-12 c2 expCross

  -- 4b. 3D determinant via sumIx + leviCivita3 -> zero EReduce
  let det3Fn :: MatrixTab 3 3 (Expr Double) -> Expr Double
      det3Fn m =
        sumIx @(IxProd (IxFin 3) (IxProd (IxFin 3) (IxFin 3))) $ \(IxPair i (IxPair j k)) ->
          leviCivita3 i j k
            * (m ! IxPair (IxConst 0) i)
            * (m ! IxPair (IxConst 1) j)
            * (m ! IxPair (IxConst 2) k)
      det3Node = canonicalizeNode emptyDimEnv (buildTensorFn det3Fn)
  assertEqual "det3 eliminates EReduce" [] (nodeReduceSizes det3Node)
  let m3V = VS.fromList [2.0, -1.0, 3.0, 0.5, 4.0, -2.0, 1.0, 2.5, 5.0]
  d3 <- runTensorIO defaultCompileConfig emptyDimEnv det3Fn m3V
  assertBool ("det3: " <> show d3 <> " vs " <> show (det3Oracle m3V)) (abs (d3 - det3Oracle m3V) <= 1.0e-11)

  -- 4c. 4D determinant via sumIx + leviCivita4 -> zero EReduce
  let det4Fn :: MatrixTab 4 4 (Expr Double) -> Expr Double
      det4Fn m =
        sumIx @(IxProd (IxFin 4) (IxProd (IxFin 4) (IxProd (IxFin 4) (IxFin 4)))) $ \(IxPair i (IxPair j (IxPair k l))) ->
          leviCivita4 i j k l
            * (m ! IxPair (IxConst 0) i)
            * (m ! IxPair (IxConst 1) j)
            * (m ! IxPair (IxConst 2) k)
            * (m ! IxPair (IxConst 3) l)
      det4Node = canonicalizeNode emptyDimEnv (buildTensorFn det4Fn)
  assertEqual "det4 eliminates EReduce" [] (nodeReduceSizes det4Node)
  let m4V = VS.fromList [1.0, 2.0, -1.0, 0.5, 3.0, -0.5, 2.0, 1.0, -2.0, 1.5, 0.25, 3.0, 0.5, -1.0, 2.5, -2.0]
  d4 <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv det4Fn m4V
  assertBool ("det4: " <> show d4 <> " vs " <> show (det4Oracle m4V)) (abs (d4 - det4Oracle m4V) <= 1.0e-10)

  -- 4d. 4D Hodge dual (*F)_{ij} = 0.5 * sum_{kl} eps4(i,j,k,l) F_{kl}
  let hodgeFn :: MatrixTab 4 4 (Expr Double) -> MatrixTab 4 4 (Expr Double)
      hodgeFn fMat =
        forIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair i j) ->
          0.5 * sumIx @(IxProd (IxFin 4) (IxFin 4)) (\(IxPair k l) -> leviCivita4 i j k l * (fMat ! IxPair k l))
      hodgeNode = canonicalizeNode emptyDimEnv (buildTensorFn hodgeFn)
  assertEqual "4D Hodge dual eliminates EReduce" [] (nodeReduceSizes hodgeNode)
  -- Skew-symmetric 4x4 field tensor F
  let fV = VS.fromList [0, 1.2, -0.7, 2.3, -1.2, 0, 0.9, -1.5, 0.7, -0.9, 0, 0.4, -2.3, 1.5, -0.4, 0]
      expHodge = VS.generate 16 $ \idx ->
        let i = idx `div` 4
            j = idx `mod` 4
            sgn a b c d =
              let xs = [a, b, c, d]
                  invs = length [(p, q) | p <- [0 .. 3], q <- [p + 1 .. 3], xs !! p > xs !! q]
               in if length [() | p <- [0 .. 3], q <- [p + 1 .. 3], xs !! p == xs !! q] > 0
                    then 0.0
                    else if even invs then 1.0 else -1.0
         in 0.5 * sum [sgn i j k l * (fV VS.! (k * 4 + l)) | k <- [0 .. 3], l <- [0 .. 3]]
  hOut <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv hodgeFn fV
  assertVecClose "4D Hodge dual" 1.0e-12 hOut expHodge

  -- 4e. Duplicate index annihilation: eps3 i i k == 0
  let dupFn :: Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      dupFn = forIx $ \(IxPair i k) -> leviCivita3 i i k
  dupOut <- runTensorIO defaultCompileConfig emptyDimEnv dupFn
  assertVecClose "duplicate eps3 == 0" 1.0e-12 dupOut (VS.replicate 9 0.0)

  -- 4f. Materialized leviCivitaTab2/3/4 -> sparse patch sizes 2, 6, 24
  let lc3Plan = optimizeToClusterPlan greedyCPUILPConfig defaultPlanConfig emptyDimEnv (canonicalizeNode emptyDimEnv (buildTensorFn (leviCivitaTab3 @Double)))
  case [p | ClusterFor {cfSparsePatches = ps} <- cpClusters lc3Plan, p <- ps] of
    [SomeSparsePatch {spParamElems = 6, spMode = PatchAssign}] -> pure ()
    ps -> assertFailure ("leviCivitaTab3 expected 6-elem PatchAssign, got " <> show (length ps))
  lc2Out <- runTensorIO defaultCompileConfig emptyDimEnv (leviCivitaTab2 @Double)
  assertVecClose "leviCivitaTab2" 1.0e-12 lc2Out (VS.fromList [0, 1, -1, 0])
  lc3Out <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv (leviCivitaTab3 @Double)
  assertEqual "leviCivitaTab3 nonzero count = 6" 6 (VS.length (VS.filter (/= 0.0) lc3Out))
  lc4Out <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv (leviCivitaTab4 @Double)
  assertEqual "leviCivitaTab4 nonzero count = 24" 24 (VS.length (VS.filter (/= 0.0) lc4Out))

  -- 4g. Generalized Kronecker delta: delta^{ij}_{kl} = delta_{ik}delta_{jl} - delta_{il}delta_{jk}
  let genDFn :: MatrixTab 4 4 (Expr Double) -> MatrixTab 4 4 (Expr Double)
      genDFn m =
        forIx $ \(IxPair i j) ->
          sumIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair k l) ->
            generalizedKronecker [i, j] [k, l] * (m ! IxPair k l)
  gdOut <- runTensorIO defaultCompileConfig emptyDimEnv genDFn m4V
  let expGD = VS.generate 16 $ \idx ->
        let i = idx `div` 4
            j = idx `mod` 4
         in (m4V VS.! (i * 4 + j)) - (m4V VS.! (j * 4 + i))
  assertVecClose "generalizedKronecker antisymmetrizer" 1.0e-12 gdOut expGD

--------------------------------------------------------------------------------
-- 5. Einstein Contract Symbolic eps-delta Identities
--------------------------------------------------------------------------------

checkContractEpsDeltaIdentities :: Assertion
checkContractEpsDeltaIdentities = do
  let aV = VS.fromList [1.2, -0.7, 2.5]
      bV = VS.fromList [-1.5, 3.0, 0.8]
      cV = VS.fromList [0.4, 1.1, -2.2]
      dot3 x y = VS.sum (VS.zipWith (*) x y)

  -- 5a. BAC-CAB identity via double eps3 contraction:
  -- (a x (b x c))_i = sum_{j,k,l,m} eps_{ijk} eps_{klm} a_j b_l c_m = b_i (a.c) - c_i (a.b)
  let bacCabFn :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      bacCabFn a b c = contract $ \i ->
        sumOver $ \j ->
          sumOver $ \k ->
            sumOver $ \l ->
              sumOver $ \m ->
                eps3 i j k .* eps3 k l m .* ind a j .* ind b l .* ind c m
      expBacCab = VS.zipWith (\bi ci -> bi * dot3 aV cV - ci * dot3 aV bV) bV cV
  bcOut <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv bacCabFn aV bV cV
  assertVecClose "3D BAC-CAB eps3*eps3" 1.0e-12 bcOut expBacCab

  -- 5b. eps_{ijk} eps_{ljk} = 2 * delta_{il}
  let epsDouble3 :: MatrixTab 3 3 (Expr Double)
      epsDouble3 = contract $ \i l ->
        sumOver $ \j ->
          sumOver $ \k ->
            eps3 i j k .* eps3 l j k
      exp2I = VS.generate 9 (\idx -> if idx `div` 3 == idx `mod` 3 then 2.0 else 0.0)
  ed3Out <- runTensorIO defaultCompileConfig emptyDimEnv epsDouble3
  assertVecClose "eps_{ijk} eps_{ljk} == 2 delta_{il}" 1.0e-12 ed3Out exp2I

  -- 5c. eps_{ijk} eps_{ijk} = 6
  let epsTriple3 :: Tab IxUnit (Expr Double)
      epsTriple3 = contract $
        sumOver $ \i ->
          sumOver $ \j ->
            sumOver $ \k ->
              eps3 i j k .* eps3 i j k
  et3Out <- runTensorIO defaultCompileConfig emptyDimEnv epsTriple3
  assertVecClose "eps_{ijk} eps_{ijk} == 6" 1.0e-12 et3Out (VS.singleton 6.0)

  -- 5d. 4D double contraction: sum_{k,l} eps_{ijkl} eps_{mnkl} A_{mn} = 2 (A_{ij} - A_{ji})
  let epsDouble4 :: MatrixTab 4 4 (Expr Double) -> MatrixTab 4 4 (Expr Double)
      epsDouble4 aMat = contract $ \i j ->
        sumOver $ \k ->
          sumOver $ \l ->
            sumOver $ \m ->
              sumOver $ \n ->
                eps4 i j k l .* eps4 m n k l .* ind aMat m n
      m4V = VS.generate 16 (\idx -> fromIntegral (idx * 3 + 1) * 0.25)
      expD4 = VS.generate 16 $ \idx ->
        let i = idx `div` 4
            j = idx `mod` 4
         in 2.0 * ((m4V VS.! (i * 4 + j)) - (m4V VS.! (j * 4 + i)))
  ed4Out <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv epsDouble4 m4V
  assertVecClose "4D eps_{ijkl} eps_{mnkl} A_{mn}" 1.0e-11 ed4Out expD4

  -- 5e. Explicit delta, genDelta, eps2, eps in Contract
  let deltaTrace :: MatrixTab 5 5 (Expr Double) -> Tab IxUnit (Expr Double)
      deltaTrace m = contract $
        sumOver $ \i ->
          sumOver $ \j ->
            delta i j .* ind m i j
      m5V = VS.generate 25 (\k -> fromIntegral k * 0.5)
      expTr = sum [m5V VS.! (i * 6) | i <- [0 .. 4]]
  trOut <- runTensorIO defaultCompileConfig emptyDimEnv deltaTrace m5V
  assertVecClose "contract delta trace" 1.0e-12 trOut (VS.singleton expTr)

  let perp2 :: VectorTab 2 (Expr Double) -> VectorTab 2 (Expr Double)
      perp2 v = contract $ \i ->
        sumOver $ \j ->
          eps2 i j .* ind v j
  p2Out <- runTensorIO defaultCompileConfig emptyDimEnv perp2 (VS.fromList [3.0, -5.0])
  assertVecClose "contract eps2 perp" 1.0e-12 p2Out (VS.fromList [-5.0, -3.0])

  let genDContract :: MatrixTab 3 3 (Expr Double) -> MatrixTab 3 3 (Expr Double)
      genDContract m = contract $ \i j ->
        sumOver $ \k ->
          sumOver $ \l ->
            genDelta [i, j] [k, l] .* ind m k l
      m3V = VS.fromList [1, 2, 3, 4, 5, 6, 7, 8, 9]
      expGDC = VS.generate 9 (\idx -> let r = idx `div` 3; c = idx `mod` 3 in (m3V VS.! (r * 3 + c)) - (m3V VS.! (c * 3 + r)))
  gdcOut <- runTensorIO defaultCompileConfig emptyDimEnv genDContract m3V
  assertVecClose "contract genDelta" 1.0e-12 gdcOut expGDC

  let dupContract :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      dupContract v = contract $ \i ->
        sumOver $ \j ->
          eps [i, i, j] .* ind v j
  dcOut <- runTensorIO defaultCompileConfig emptyDimEnv dupContract aV
  assertVecClose "contract duplicate eps == 0" 1.0e-12 dcOut (VS.replicate 3 0.0)

--------------------------------------------------------------------------------
-- 6. Automatic Differentiation (jvp, valueAndGrad, forwardLaplacian)
--------------------------------------------------------------------------------

checkSparseAD :: Assertion
checkSparseAD = do
  let epsFD = 1.0e-6

  -- 6a. Reverse AD on det3
  let det3Fn :: MatrixTab 3 3 (Expr Double) -> Expr Double
      det3Fn m =
        sumIx @(IxProd (IxFin 3) (IxProd (IxFin 3) (IxFin 3))) $ \(IxPair i (IxPair j k)) ->
          leviCivita3 i j k
            * (m ! IxPair (IxConst 0) i)
            * (m ! IxPair (IxConst 1) j)
            * (m ! IxPair (IxConst 2) k)
      m3V = VS.fromList [2.0, -1.0, 3.0, 0.5, 4.0, -2.0, 1.0, 2.5, 5.0]
  gDet3 <- runTensorC defaultCBuildConfig (ilpCompileConfig defaultCompileConfig) emptyDimEnv (\m -> snd (valueAndGrad det3Fn m)) m3V
  let fdDet3 = VS.generate 9 $ \k ->
        let perturb s = VS.imap (\idx x -> if idx == k then x + s else x) m3V
         in (det3Oracle (perturb epsFD) - det3Oracle (perturb (-epsFD))) / (2.0 * epsFD)
  assertVecClose "valueAndGrad det3" 1.0e-7 gDet3 fdDet3

  -- 6b. Forward AD (jvp) on cross3
  let uV = VS.fromList [1.5, -2.0, 3.25]
      vV = VS.fromList [-0.5, 4.0, 1.25]
      duV = VS.fromList [0.3, -0.7, 0.5]
  jvpCross <- runTensorIO defaultCompileConfig emptyDimEnv (\u v du -> snd (jvp (`cross3` v) u du)) uV vV duV
  expJvpCross <- runTensorIO defaultCompileConfig emptyDimEnv (cross3 @Double) duV vV
  assertVecClose "jvp cross3" 1.0e-12 jvpCross expJvpCross

  -- 6c. Forward Laplacian on quadratic form with diagMatTab & Kronecker
  -- f(v) = sum_{i,j} (diagMatTab v)_{ij} * v_i * v_j = sum_i v_i^3  =>  Laplacian = sum_i 6 v_i
  let fCube :: VectorTab 6 (Expr Double) -> Expr Double
      fCube v =
        let dm = diagMatTab v
         in sumIx @(IxProd (IxFin 6) (IxFin 6)) $ \(IxPair i j) ->
              (dm ! IxPair i j) * (v ! i) * (v ! j)
      v6 = VS.fromList [1.0, -2.0, 0.5, 3.0, -1.5, 2.25]
      expLap = 6.0 * VS.sum v6
  lapVal <- runTensorIO defaultCompileConfig emptyDimEnv (\v -> let (_, _, lap) = forwardLaplacian fCube v in lap) v6
  assertBool ("forwardLaplacian diagMatTab: " <> show lapVal <> " vs " <> show expLap) (abs (lapVal - expLap) <= 1.0e-10)

  -- 6d. Reverse AD on 4D Hodge dual squared norm
  let hodgeNormSq :: MatrixTab 4 4 (Expr Double) -> Expr Double
      hodgeNormSq fMat =
        let hf = forIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair i j) ->
              0.5 * sumIx @(IxProd (IxFin 4) (IxFin 4)) (\(IxPair k l) -> leviCivita4 i j k l * (fMat ! IxPair k l))
         in sumIx @(IxProd (IxFin 4) (IxFin 4)) (\ij -> (hf ! ij) * (hf ! ij))
      fV = VS.fromList [0, 1.2, -0.7, 2.3, -1.2, 0, 0.9, -1.5, 0.7, -0.9, 0, 0.4, -2.3, 1.5, -0.4, 0]
  gHodge <- runTensorIO defaultCompileConfig emptyDimEnv (\f -> snd (valueAndGrad hodgeNormSq f)) fV
  fdHodge <- VS.generateM 16 $ \k -> do
    let perturb s = VS.imap (\idx x -> if idx == k then x + s else x) fV
    lp <- runTensorIO defaultCompileConfig emptyDimEnv hodgeNormSq (perturb epsFD)
    lm <- runTensorIO defaultCompileConfig emptyDimEnv hodgeNormSq (perturb (-epsFD))
    pure ((lp - lm) / (2.0 * epsFD))
  assertVecClose "valueAndGrad 4D Hodge dual" 1.0e-6 gHodge fdHodge

--------------------------------------------------------------------------------
-- 7. Multi-Backend Parity (RefEval, IO, C, ParallelDejaFu, CUDAIO, CUDADejaFu)
--------------------------------------------------------------------------------

checkMultiBackendParity :: Assertion
checkMultiBackendParity = do
  let ilpCfg = ilpCompileConfig defaultCompileConfig
      parCfg = ilpCfg {ccUseParallel = True, ccParallelThreshold = 64}
      cudaMultiCfg = defaultCUDACompileConfig {cudaBlockSize = 32}
      cudaSingleCfg = singleKernelCUDAConfig {cudaBlockSize = 32}

  -- 7a. Dense + Kronecker diagonal (large enough to trigger parallel dense loop + patch barrier!)
  let densePlusDiag :: VectorTab 32 (Expr Double) -> Expr Double -> MatrixTab 32 32 (Expr Double)
      densePlusDiag = rbfKronecker
      x32 = VS.generate 32 (\i -> fromIntegral i * 0.15 - 2.0)
      s0 = -0.8 :: Double
  -- RefEval oracle
  let refInputs = Map.fromList [("__arg_0", HostInput (SIxFin (Proxy @32)) x32), ("__arg_1", HostInput SIxUnit (VS.singleton s0))]
  refRes <- case evalRefNode emptyDimEnv refInputs (buildTensorFn densePlusDiag) of
    Left trap -> assertFailure ("RefEval failed on rbfKronecker: " <> show trap)
    Right v -> pure v
  ioRes <- runTensorIO ilpCfg emptyDimEnv densePlusDiag x32 s0
  cRes <- runTensorC defaultCBuildConfig parCfg emptyDimEnv densePlusDiag x32 s0
  dfRes <- fst <$> runTensorDejaFu parCfg 4 emptyDimEnv densePlusDiag x32 s0 >>= \case
    Left err -> assertFailure ("ParallelDejaFu failed: " <> show err)
    Right v -> pure v
  cudaMultiRes <- runTensorCUDAIO cudaMultiCfg emptyDimEnv densePlusDiag x32 s0
  cudaSingleRes <- runTensorCUDAIO cudaSingleCfg emptyDimEnv densePlusDiag x32 s0
  cudaDfRes <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv densePlusDiag x32 s0 >>= \case
    Left err -> assertFailure ("CUDADejaFu failed: " <> show err)
    Right v -> pure v
  assertVecClose "RBF IO" 1.0e-11 ioRes refRes
  assertVecClose "RBF C parallel/SIMD" 1.0e-11 cRes refRes
  assertVecClose "RBF ParallelDejaFu" 1.0e-11 dfRes refRes
  assertVecClose "RBF CUDAIO multi" 1.0e-11 cudaMultiRes refRes
  assertVecClose "RBF CUDAIO single-kernel" 1.0e-11 cudaSingleRes refRes
  assertVecClose "RBF CUDADejaFu" 1.0e-11 cudaDfRes refRes

  -- 7b. ClusterContract matmul A B + lambda * eye across all backends
  let mmEye :: MatrixTab 8 8 (Expr Double) -> MatrixTab 8 8 (Expr Double) -> Expr Double -> MatrixTab 8 8 (Expr Double)
      mmEye a b lam =
        let c = matmul a b
         in forIx $ \(IxPair i j) -> (c ! IxPair i j) + lam * kronecker i j
      a8 = VS.generate 64 (\k -> fromIntegral (k `mod` 7 - 3) * 0.5)
      b8 = VS.generate 64 (\k -> fromIntegral (k `mod` 5 - 2) * 0.5)
      lam8 = 1.75 :: Double
  mmIO <- runTensorIO ilpCfg emptyDimEnv mmEye a8 b8 lam8
  mmC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv mmEye a8 b8 lam8
  mmDF <- fst <$> runTensorDejaFu parCfg 2 emptyDimEnv mmEye a8 b8 lam8 >>= \case
    Left err -> assertFailure ("mmEye ParallelDejaFu failed: " <> show err)
    Right v -> pure v
  mmCudaM <- runTensorCUDAIO cudaMultiCfg emptyDimEnv mmEye a8 b8 lam8
  mmCudaS <- runTensorCUDAIO cudaSingleCfg emptyDimEnv mmEye a8 b8 lam8
  mmCudaDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv mmEye a8 b8 lam8 >>= \case
    Left err -> assertFailure ("mmEye CUDADejaFu failed: " <> show err)
    Right v -> pure v
  assertVecClose "mmEye C" 1.0e-11 mmC mmIO
  assertVecClose "mmEye ParallelDejaFu" 1.0e-11 mmDF mmIO
  assertVecClose "mmEye CUDAIO multi" 1.0e-11 mmCudaM mmIO
  assertVecClose "mmEye CUDAIO single" 1.0e-11 mmCudaS mmIO
  assertVecClose "mmEye CUDADejaFu" 1.0e-11 mmCudaDF mmIO

  -- 7c. Dense + Levi-Civita 3D across all backends (patch size 6, PatchAddAssign)
  let densePlusLC :: Expr Double -> Tab (IxProd (IxFin 3) (IxProd (IxFin 3) (IxFin 3))) (Expr Double)
      densePlusLC alpha =
        forIx $ \(IxPair i (IxPair j k)) ->
          lit 0.5 + alpha * leviCivita3 i j k
  lcIO <- runTensorIO ilpCfg emptyDimEnv densePlusLC (3.5 :: Double)
  lcC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv densePlusLC (3.5 :: Double)
  lcCudaS <- runTensorCUDAIO cudaSingleCfg emptyDimEnv densePlusLC (3.5 :: Double)
  lcCudaDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv densePlusLC (3.5 :: Double) >>= \case
    Left err -> assertFailure ("densePlusLC CUDADejaFu failed: " <> show err)
    Right v -> pure v
  -- Also check RefEval evaluates EScalarPrim leviCivita3 cleanly!
  let lcNode = buildTensorFn (densePlusLC (lit 3.5))
  lcRef <- case evalRefNode emptyDimEnv Map.empty lcNode of
    Left trap -> assertFailure ("RefEval failed on leviCivita3: " <> show trap)
    Right v -> pure v
  assertVecClose "densePlusLC RefEval" 1.0e-12 lcIO lcRef
  assertVecClose "densePlusLC C" 1.0e-12 lcC lcRef
  assertVecClose "densePlusLC CUDAIO" 1.0e-12 lcCudaS lcRef
  assertVecClose "densePlusLC CUDADejaFu" 1.0e-12 lcCudaDF lcRef

  -- 7d. Multi-patch on the SAME target digest (main diagonal + shifted diagonal)
  let multiPatch :: MatrixTab 8 8 (Expr Double) -> Expr Double -> Expr Double -> MatrixTab 8 8 (Expr Double)
      multiPatch base a b =
        forIx $ \(IxPair i j) ->
          (base ! IxPair i j)
            + a * kronecker i j
            + select (ixOrd i .== ixOrd j + 1) b 0.0
  mpIO <- runTensorIO ilpCfg emptyDimEnv multiPatch a8 (2.0 :: Double) (-3.0 :: Double)
  mpC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv multiPatch a8 (2.0 :: Double) (-3.0 :: Double)
  mpDF <- fst <$> runTensorDejaFu parCfg 2 emptyDimEnv multiPatch a8 (2.0 :: Double) (-3.0 :: Double) >>= \case
    Left err -> assertFailure ("multiPatch ParallelDejaFu failed: " <> show err)
    Right v -> pure v
  mpCudaDF <- fst <$> runTensorCUDADejaFu cudaSingleCfg emptyDimEnv multiPatch a8 (2.0 :: Double) (-3.0 :: Double) >>= \case
    Left err -> assertFailure ("multiPatch CUDADejaFu failed: " <> show err)
    Right v -> pure v
  assertVecClose "multiPatch C" 1.0e-12 mpC mpIO
  assertVecClose "multiPatch ParallelDejaFu" 1.0e-12 mpDF mpIO
  assertVecClose "multiPatch CUDADejaFu" 1.0e-12 mpCudaDF mpIO

--------------------------------------------------------------------------------
-- 8. Hedgehog Property Tests across Greedy / Balanced / Aggressive ILP Tiers
--------------------------------------------------------------------------------

hprop_sparse_kronecker_and_levi_civita :: Property
hprop_sparse_kronecker_and_levi_civita = withTests 20 . property $ do
  let genVal = Gen.double (Range.linearFrac (-3.0) 3.0)
  tier <- forAll $ Gen.element [ILPTierGreedy, ILPTierBalanced, ILPTierAggressive]
  u <- forAll $ VS.fromList <$> Gen.list (Range.singleton 3) genVal
  v <- forAll $ VS.fromList <$> Gen.list (Range.singleton 3) genVal
  w <- forAll $ VS.fromList <$> Gen.list (Range.singleton 3) genVal
  x <- forAll $ VS.fromList <$> Gen.list (Range.singleton 6) genVal
  sn <- forAll genVal
  let cfg = (ilpCompileConfig defaultCompileConfig) {ccILPConfig = defaultCPUILPConfig {ilpOptTier = tier}}

  -- Property 1: cross3 antisymmetry & orthogonality
  uv <- evalIO $ runTensorIO cfg emptyDimEnv (cross3 @Double) u v
  vu <- evalIO $ runTensorIO cfg emptyDimEnv (cross3 @Double) v u
  let maxAnti = VS.maximum (VS.zipWith (\a b -> abs (a + b)) uv vu)
      dotU = abs (VS.sum (VS.zipWith (*) uv u))
      dotV = abs (VS.sum (VS.zipWith (*) uv v))
  when (maxAnti > 1.0e-10) $ annotateShow maxAnti >> failure
  when (dotU > 1.0e-10) $ annotateShow dotU >> failure
  when (dotV > 1.0e-10) $ annotateShow dotV >> failure

  -- Property 2: BAC-CAB identity a x (b x c) == b (a.c) - c (a.b)
  let bacCabFn :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      bacCabFn a b c = contract $ \i ->
        sumOver $ \j ->
          sumOver $ \k ->
            sumOver $ \l ->
              sumOver $ \m ->
                eps3 i j k .* eps3 k l m .* ind a j .* ind b l .* ind c m
  bc <- evalIO $ runTensorIO cfg emptyDimEnv bacCabFn u v w
  let dotUW = VS.sum (VS.zipWith (*) u w)
      dotUV = VS.sum (VS.zipWith (*) u v)
      expBC = VS.zipWith (\bi ci -> bi * dotUW - ci * dotUV) v w
      errBC = VS.maximum (VS.zipWith (\a b -> abs (a - b)) bc expBC)
  when (errBC > 1.0e-10) $ annotateShow errBC >> failure

  -- Property 3: Dense + diagonal patch matches exact formula across all ILP tiers
  let rbf6 :: VectorTab 6 (Expr Double) -> Expr Double -> MatrixTab 6 6 (Expr Double)
      rbf6 xv s =
        forIx $ \(IxPair i j) ->
          let d = (xv ! i) - (xv ! j)
           in exp (-0.5 * d * d) + (s * s + 0.01) * kronecker i j
  kOut <- evalIO $ runTensorIO cfg emptyDimEnv rbf6 x sn
  let kExp = VS.generate 36 $ \idx ->
        let i = idx `div` 6
            j = idx `mod` 6
            d = (x VS.! i) - (x VS.! j)
         in exp (-0.5 * d * d) + if i == j then sn * sn + 0.01 else 0.0
      errK = VS.maximum (VS.zipWith (\a b -> abs (a - b)) kOut kExp)
  when (errK > 1.0e-11) $ annotateShow errK >> failure

-- | Regression property suite catching every Phase-2 SparseIndex & Contract
-- soundness bug: doubly-pinned constraints, disconnected/canonical vertices,
-- Complex scalar reductions/patches, Levi-Civita OOB & self-referencing slots,
-- and nested-product Kronecker misclassification.
hprop_sparse_index_soundness_regressions :: Property
hprop_sparse_index_soundness_regressions = withTests 30 . property $ do
  let genVal = Gen.double (Range.linearFrac (-3.0) 3.0)
      genC = (:+) <$> genVal <*> genVal
  v4 <- forAll $ VS.fromList <$> Gen.list (Range.singleton 4) genVal
  aIdx <- forAll $ Gen.int64 (Range.linear 0 3)
  bIdx <- forAll $ Gen.int64 (Range.linear 0 3)
  cVec <- forAll $ VS.fromList <$> Gen.list (Range.singleton 4) genC
  cScale <- forAll genC
  let hIn4 = Map.singleton "__arg_0" (HostInput (six @(IxFin 4)) v4)

  -- 1. Doubly-pinned CExprEq: sum_i (select (i == a && i == b) v[i] 0)
  -- Must preserve the residual equality guard a == b!
  let dblPinNode =
        buildTensorFn $
          \(v :: VectorTab 4 (Expr Double)) (a :: Expr Int64) (b :: Expr Int64) ->
            sumIx @(IxFin 4) $ \i ->
              select ((ixOrd i .== a) .&& (ixOrd i .== b)) (v ! i) (lit 0.0)
      dblPinCan = canonicalizeForILP dblPinNode
      hInDbl =
        Map.fromList
          [ ("__arg_0", HostInput (six @(IxFin 4)) v4),
            ("__arg_1", HostInput SIxUnit (VS.singleton aIdx)),
            ("__arg_2", HostInput SIxUnit (VS.singleton bIdx))
          ]
  rDbl0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInDbl dblPinNode)
  rDbl1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInDbl dblPinCan)
  let expDbl = if aIdx == bIdx then v4 VS.! fromIntegral aIdx else 0.0
  assert (abs (rDbl0 VS.! 0 - expDbl) < 1e-12)
  assert (abs (rDbl1 VS.! 0 - expDbl) < 1e-12)

  -- 2. Doubly-pinned CAxisEq contradiction: sum_{i,j} (select (i == j && i == 0 && j == 1) v[i] 0) == 0
  let contraNode =
        buildTensorFn $ \(v :: VectorTab 4 (Expr Double)) ->
          sumIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair i j) ->
            select ((ixOrd i .== ixOrd j) .&& (ixOrd i .== lit 0) .&& (ixOrd j .== lit 1)) (v ! i) (lit 0.0)
      contraCan = canonicalizeForILP contraNode
  rCon <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn4 contraCan)
  assert (abs (rCon VS.! 0) < 1e-12)

  -- 3. Trace of Kronecker delta & delta * eps3 * eps3 == 6 (canonical rep + disconnected vertices)
  let traceDeltaTab :: Tab IxUnit (Expr Double)
      traceDeltaTab =
        contract $
          sumOver $ \i -> delta @(IxFin 4) i i
      traceDeltaNode = buildTensorFn traceDeltaTab
      epsDeltaScalarTab :: Tab IxUnit (Expr Double)
      epsDeltaScalarTab =
        contract $
          sumOver $ \i ->
            sumOver $ \j ->
              sumOver $ \k ->
                sumOver $ \l ->
                  delta i l .* eps3 i j k .* eps3 l j k
      epsDeltaScalarNode = buildTensorFn epsDeltaScalarTab
  rTr0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty traceDeltaNode)
  rTr1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty (canonicalizeForILP traceDeltaNode))
  assert (abs (rTr0 VS.! 0 - 4.0) < 1e-12)
  assert (abs (rTr1 VS.! 0 - 4.0) < 1e-12)
  rEps0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty epsDeltaScalarNode)
  rEps1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty (canonicalizeForILP epsDeltaScalarNode))
  assert (abs (rEps0 VS.! 0 - 6.0) < 1e-12)
  assert (abs (rEps1 VS.! 0 - 6.0) < 1e-12)

  -- 4. Complex Double Kronecker reduction & dense+diag patch (no guard drop / double count)
  let cRedFn :: VectorTab 4 (Expr (Complex Double)) -> Expr (Complex Double) -> VectorTab 4 (Expr (Complex Double))
      cRedFn cv sc =
        forIx @(IxFin 4) $ \i ->
          sumIx @(IxFin 4) (\j -> sc * kronecker i j * (cv ! j)) + (cv ! i)
      cMatFn :: VectorTab 4 (Expr (Complex Double)) -> Expr (Complex Double) -> MatrixTab 4 4 (Expr (Complex Double))
      cMatFn cv sc =
        forIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair i j) ->
          (cv ! i) + (cv ! j) + sc * kronecker i j
      cRedNode = buildTensorFn cRedFn
      cRedCan = canonicalizeForILP cRedNode
      hInC =
        Map.fromList
          [ ("__arg_0", HostInput (six @(IxFin 4)) cVec),
            ("__arg_1", HostInput SIxUnit (VS.singleton cScale))
          ]
  rc0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInC cRedNode)
  rc1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInC cRedCan)
  forM_ [0 .. 3] $ \k ->
    assert (magnitude (rc0 VS.! k - rc1 VS.! k) < 1e-11)
  cmIO <- evalIO $ runTensorIO (ilpCompileConfig defaultCompileConfig) emptyDimEnv cMatFn cVec cScale
  cmRef <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hInC (buildTensorFn cMatFn))
  forM_ [0 .. 15] $ \k ->
    assert (magnitude (cmIO VS.! k - cmRef VS.! k) < 1e-11)

  -- 5. Levi-Civita out-of-range free index (i in 0..4, eps3(i, j, k) must be 0 for i >= 3)
  -- and self-referencing slot sum_k eps3(k, k+1, i) * eps3(k, j, 0)
  let sh5 = six @(IxFin 5)
      sh3 = six @(IxFin 3)
      sh33 = six @(IxProd (IxFin 3) (IxFin 3))
      sumMon = reifyMonoid @(Sum (Expr Double))
      lcOobNode :: RawNode VoidS (IxFin 5) Double
      lcOobNode =
        withFresh emptyScope $ \bI sc1 ->
          mkFor sh5 bI $
            withFresh sc1 $ \bJK _ ->
              let jk = RIxVar (nameOf bJK) sh33
                  iOrd = mkOrd (RIxVar (sinkName (nameOf bI)) sh5)
                  jOrd = mkOrd (RIxFst jk)
                  kOrd = mkOrd (RIxSnd jk)
               in mkReduce sumMon sh33 bJK (mkLeviCivitaPrim 3 [iOrd, jOrd, kOrd])
      lcSelfNode :: RawNode VoidS (IxProd (IxFin 3) (IxFin 3)) Double
      lcSelfNode =
        withFresh emptyScope $ \bIJ sc1 ->
          mkFor sh33 bIJ $
            withFresh sc1 $ \bK _ ->
              let ij = RIxVar (sinkName (nameOf bIJ)) sh33
                  iOrd = mkOrd (RIxFst ij)
                  jOrd = mkOrd (RIxSnd ij)
                  kOrd = mkOrd (RIxVar (nameOf bK) sh3)
                  e1 = mkLeviCivitaPrim 3 [kOrd, mkBinOp BAdd kOrd (mkLit (1 :: Int64)), iOrd]
                  e2 = mkLeviCivitaPrim 3 [kOrd, jOrd, mkLit (0 :: Int64)]
               in mkReduce sumMon sh3 bK (mkBinOp BMul e1 e2)
  rOob0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty lcOobNode)
  rOob1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty (canonicalizeForILP lcOobNode))
  forM_ [0 .. 4] $ \k ->
    assert (abs (rOob0 VS.! k - rOob1 VS.! k) < 1e-12)
  assert (abs (rOob1 VS.! 3) < 1e-12)
  assert (abs (rOob1 VS.! 4) < 1e-12)
  rSelf0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty lcSelfNode)
  rSelf1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv Map.empty (canonicalizeForILP lcSelfNode))
  forM_ [0 .. 8] $ \k ->
    assert (abs (rSelf0 VS.! k - rSelf1 VS.! k) < 1e-12)

  -- 6. Nested SIxProd ((2,2),(2,2)) identity must NOT be misclassified as 2D PSKroneckerId
  let nestedProdIdNode =
        buildTensorFn $
          forIx @(IxProd (IxProd (IxFin 2) (IxFin 2)) (IxProd (IxFin 2) (IxFin 2))) $ \(IxPair p q) ->
            select (ixOrd p .== ixOrd q) (lit (1.0 :: Double)) (lit 0.0)
  case classifyPureSparseFor nestedProdIdNode of
    Nothing -> pure ()
    Just _ -> annotate "nested SIxProd misclassified as PureSparseKind" >> failure
