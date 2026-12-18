{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Test.Janus.Tensor.Core
  ( test_tensor_core,
    hprop_ix_iso,
    hprop_ix_prism,
    hprop_ix_affine,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor.Compile (buildTensorFn, runTensorC, runTensorCUDAIO, runTensorIO)
import Janus.Tensor.Compile.Cluster (ClusterPlan (..), FusedCluster (..), SomeClusterBinding (..))
import Janus.Tensor.Compile.ILP (defaultCPUILPConfig, optimizeToClusterPlan)
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.DSL
import Janus.Tensor.IR
import Janus.Tensor.Index
import Janus.Tensor.Linalg
import Janus.Tensor.Linear
import Janus.Tensor.Lower.CPU (CompileConfig (..), defaultCompileConfig)
import Janus.Tensor.Lower.CUDA (defaultCUDACompileConfig)
import Janus.Tensor.ST
import qualified Linear.V as LV
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)

test_tensor_core :: TestTree
test_tensor_core =
  testGroup
    "Janus.Tensor.Core"
    [ testCase "Merkle digest determinism, beta-reduction & eta-contraction" checkMerkleAndBetaEta,
      testCase "Rank-indexed static/dynamic table synonyms (ScalarTab..Tensor9Tab & TensorTab)" checkRankTabSynonyms,
      testCase "N-dimensional Ix [Sta 5, Sta 6, Dyn \"n\"] & bidirectional pattern synonyms" checkIxPatternsAndNDim,
      testCase "Kmett Representable/Applicative/Distributive, dot/trace & V2..V4/M33/V interop" checkLinearInterop,
      testCase "TensorST and AccumM construct well-typed Merkle-hashed IR nodes" checkStAndAccumIR
    ]

checkIsoLaws :: forall i j. (IxSet i, IxSet j) => IxIso i j -> PropertyT IO ()
checkIsoLaws iso = do
  let env = emptyDimEnv
      nSrc = sixEvalSize env (isoSrc iso)
      nDst = sixEvalSize env (isoDst iso)
  nSrc === nDst
  k <- forAll $ Gen.int (Range.linear 0 (nSrc - 1))
  let fwd = evalIsoOrd env iso k
      bwd = evalIsoOrd env (invIso iso) fwd
      fwdE = fromIntegral (runIdentity (evalIsoOrdE env iso (Identity (fromIntegral k :: Int64)))) :: Int
      bwdE = fromIntegral (runIdentity (evalIsoOrdE env (invIso iso) (Identity (fromIntegral fwd :: Int64)))) :: Int
  assert (fwd >= 0 && fwd < nDst)
  bwd === k
  fwdE === fwd
  bwdE === k

hprop_ix_iso :: Property
hprop_ix_iso = property $ do
  -- ixSwap on (3, 5)
  checkIsoLaws (ixSwap :: IxIso (IxProd (IxFin 3) (IxFin 5)) (IxProd (IxFin 5) (IxFin 3)))
  -- ixAssocL / ixAssocR on ((2, 3), 4)
  checkIsoLaws
    ( ixAssocR ::
        IxIso
          (IxProd (IxProd (IxFin 2) (IxFin 3)) (IxFin 4))
          (IxProd (IxFin 2) (IxProd (IxFin 3) (IxFin 4)))
    )
  checkIsoLaws
    ( ixAssocL ::
        IxIso
          (IxProd (IxFin 2) (IxProd (IxFin 3) (IxFin 4)))
          (IxProd (IxProd (IxFin 2) (IxFin 3)) (IxFin 4))
    )
  -- ixRev on Fin 7
  checkIsoLaws (ixRev :: IxIso (IxFin 7) (IxFin 7))
  -- ixShift on Fin 11
  sh <- forAll $ Gen.int (Range.linear (-25) 25)
  checkIsoLaws (ixShift sh :: IxIso (IxFin 11) (IxFin 11))
  -- ixReshape (3, 4) <-> (2, 6)
  checkIsoLaws
    ( ixReshape ::
        IxIso
          (IxProd (IxFin 3) (IxFin 4))
          (IxProd (IxFin 2) (IxFin 6))
    )
  -- Composed iso: swap >>> rev >>> shift
  let compIso =
        ixCompIso
          (ixCompIso (ixSwap :: IxIso (IxProd (IxFin 3) (IxFin 4)) (IxProd (IxFin 4) (IxFin 3))) ixRev)
          (ixShift sh)
  checkIsoLaws compIso

checkPrismLaws :: forall i j. (IxSet i, IxSet j) => IxPrism i j -> PropertyT IO ()
checkPrismLaws p = do
  let env = emptyDimEnv
      nSrc = sixEvalSize env (prismSrc p)
      nDst = sixEvalSize env (prismDst p)
  -- Forward then backward is identity
  k <- forAll $ Gen.int (Range.linear 0 (nSrc - 1))
  let dst = evalPrismForwardOrd env p k
      dstE = fromIntegral (runIdentity (evalPrismForwardOrdE env p (Identity (fromIntegral k :: Int64)))) :: Int
  assert (dst >= 0 && dst < nDst)
  dstE === dst
  evalPrismBackwardOrd env p dst === Just k
  let (okE, backE) = evalPrismBackwardOrdE env p (Identity (fromIntegral dst :: Int64))
  runIdentity okE === True
  fromIntegral (runIdentity backE) === k
  -- Backward on arbitrary dst agrees with embedded evaluation and round-trips when Just
  j <- forAll $ Gen.int (Range.linear 0 (nDst - 1))
  let mBack = evalPrismBackwardOrd env p j
      (okJ, idxJ) = evalPrismBackwardOrdE env p (Identity (fromIntegral j :: Int64))
  case mBack of
    Nothing -> runIdentity okJ === False
    Just k' -> do
      runIdentity okJ === True
      fromIntegral (runIdentity idxJ) === k'
      evalPrismForwardOrd env p k' === j

hprop_ix_prism :: Property
hprop_ix_prism = property $ do
  -- ixSlice
  off <- forAll $ Gen.int (Range.linear 0 6)
  checkPrismLaws (ixSlice off :: IxPrism (IxFin 4) (IxFin 10))
  -- ixStride
  checkPrismLaws (ixStride 1 2 :: IxPrism (IxFin 5) (IxFin 11))
  -- ixInL / ixInR
  checkPrismLaws (ixInL :: IxPrism (IxFin 3) (IxSum (IxFin 3) (IxFin 5)))
  checkPrismLaws (ixInR :: IxPrism (IxFin 5) (IxSum (IxFin 3) (IxFin 5)))
  -- ixDiag
  checkPrismLaws (ixDiag :: IxPrism (IxFin 6) (IxProd (IxFin 6) (IxFin 6)))
  -- Composed prism: slice then diag (standard categorical composition order)
  checkPrismLaws
    ( ixCompPrism
        (ixDiag :: IxPrism (IxFin 6) (IxProd (IxFin 6) (IxFin 6)))
        (ixSlice 1 :: IxPrism (IxFin 4) (IxFin 6))
    )

hprop_ix_affine :: Property
hprop_ix_affine = property $ do
  let env = emptyDimEnv
      bcast = ixBroadcast :: IxAffine (IxProd (IxFin 4) (IxFin 5)) IxUnit
  kB <- forAll $ Gen.int (Range.linear 0 19)
  let (okH, dH) = evalAffineForwardOrd env bcast kB
      (okB, dstB) = evalAffineForwardOrdE env bcast (Identity (fromIntegral kB :: Int64))
  runIdentity okB === okH
  okH === True
  dH === 0
  fromIntegral (runIdentity dstB) === dH
  -- 1D sliding window with stride=2, dilation=1, pad=1 on input length 8, kernel 3, output 4
  let win = ixWindow1D 2 1 1 :: IxAffine (IxProd (IxFin 4) (IxFin 3)) (IxFin 8)
  kW <- forAll $ Gen.int (Range.linear 0 11)
  let (okWH, dWH) = evalAffineForwardOrd env win kW
      (okW, dstW) = evalAffineForwardOrdE env win (Identity (fromIntegral kW :: Int64))
  runIdentity okW === okWH
  if okWH
    then do
      fromIntegral (runIdentity dstW) === dWH
      assert (dWH >= 0 && dWH < 8)
    else pure ()

checkMerkleAndBetaEta :: Assertion
checkMerkleAndBetaEta = do
  let idTab :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      idTab x = x
      -- Eta-contraction: forIx (\i -> x ! i) collapses to the exact same NInput digest
      etaTab :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      etaTab x = forIx (\i -> x ! i)
      dX = rawNodeDigest (buildTensorFn idTab)
      dEta = rawNodeDigest (buildTensorFn etaTab)
  assertEqual "eta-contraction preserves exact input node digest" dX dEta
  -- Alpha-equivalence: structurally identical expressions with different Haskell names hash identically
  let t1, t2, t3 :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      t1 x = forIx @(IxFin 8) (\i -> (x ! i) * 2 + 1)
      t2 y = forIx @(IxFin 8) (\j -> (y ! j) * 2 + 1)
      t3 y = forIx @(IxFin 8) (\j -> (y ! j) * 3 + 1)
  assertEqual "alpha-equivalent tables have identical Merkle digests"
    (rawNodeDigest (buildTensorFn t1))
    (rawNodeDigest (buildTensorFn t2))
  assertBool "distinct tables have distinct Merkle digests"
    (rawNodeDigest (buildTensorFn t1) /= rawNodeDigest (buildTensorFn t3))
  -- Beta-reduction: (tabulate f) ! ix directly applies f without creating an intermediate NFor node,
  -- while auto-shared (forIx f) ! ix beta-fuses via optimizeToClusterPlan into EBinOp over NInput!
  let rawBetaFn :: Tab (IxFin 8) (Expr Double) -> Expr Double
      rawBetaFn x = (tabulate @(Tab (IxFin 8)) (\i -> (x ! i) + 5)) ! IxConst 3
  case buildTensorFn rawBetaFn of
    NFor _ SIxUnit _ (EBinOp _ BAdd (EIndex _ (NInput _ _ _) (RIxConst 3 _)) (ELit _ 5.0)) -> pure ()
    _ -> assertFailure "Expected beta-reduced EBinOp over NInput for tabulate without intermediate NFor"
  let fusedFn :: Tab (IxFin 8) (Expr Double) -> Expr Double
      fusedFn x = (forIx @(IxFin 8) (\i -> (x ! i) + 5)) ! IxConst 3
      fusedPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn fusedFn)
  assertEqual "Expected 0 scratch bytes for beta-fused single-use auto-shared forIx" 0 (cpScratchBytes fusedPlan)
  case cpClusters fusedPlan of
    [ClusterFor _ SIxUnit _ _ [SomeClusterBinding _ _ _ _ _ (EBinOp _ BAdd (EIndex _ (NInput _ _ _) (RIxConst 3 _)) (ELit _ (v :: a)))] _ _]
      | Just Refl <- eqT @a @Double, v == 5.0 -> pure ()
    _ -> assertFailure "Expected optimizeToClusterPlan to beta-fuse single-use auto-shared forIx into EBinOp over NInput"

checkRankTabSynonyms :: Assertion
checkRankTabSynonyms = do
  -- Verify every rank 0..9 synonym is definitionally identical to TensorTab / DimsToIx
  let _r0 :: ScalarTab Double :~: TensorTab '[] Double
      _r0 = Refl
      _r1 :: VectorTab 2 Double :~: TensorTab '[Sta 2] Double
      _r1 = Refl
      _r2 :: MatrixTab 2 3 Double :~: TensorTab '[Sta 2, Sta 3] Double
      _r2 = Refl
      _r3 :: Tensor3Tab 2 3 4 Double :~: TensorTab '[Sta 2, Sta 3, Sta 4] Double
      _r3 = Refl
      _r4 :: Tensor4Tab 1 2 3 4 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4] Double
      _r4 = Refl
      _r5 :: Tensor5Tab 1 2 3 4 5 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4, Sta 5] Double
      _r5 = Refl
      _r6 :: Tensor6Tab 1 2 3 4 5 6 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4, Sta 5, Sta 6] Double
      _r6 = Refl
      _r7 :: Tensor7Tab 1 2 3 4 5 6 7 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4, Sta 5, Sta 6, Sta 7] Double
      _r7 = Refl
      _r8 :: Tensor8Tab 1 2 3 4 5 6 7 8 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4, Sta 5, Sta 6, Sta 7, Sta 8] Double
      _r8 = Refl
      _r9 :: Tensor9Tab 1 2 3 4 5 6 7 8 9 Double :~: TensorTab '[Sta 1, Sta 2, Sta 3, Sta 4, Sta 5, Sta 6, Sta 7, Sta 8, Sta 9] Double
      _r9 = Refl
      _ixMix ::
        Ix '[Sta 5, Sta 6, Dyn "n"]
          :~: IxExpr (IxProd (IxDim (Sta 5)) (IxProd (IxDim (Sta 6)) (IxDim (Dyn "n"))))
      _ixMix = Refl
      t9Fn ::
        Tensor9Tab 1 2 1 2 1 2 1 2 3 (Expr Double) ->
        Tensor9Tab 1 2 1 2 1 2 1 2 3 (Expr Double)
      t9Fn t = forIx (\i -> (t ! i) + 1.0)
      n9 = buildTensorFn t9Fn
  assertEqual "Tensor9Tab static element count" (Just 48) (sixStaticSize (rawNodeShape n9))

checkIxPatternsAndNDim :: Assertion
checkIxPatternsAndNDim = do
  -- 1. Exhaustive pattern matching under -Wall -Werror on every total pattern synonym
  let matchUnit :: Ix '[] -> Expr Int64
      matchUnit IxUnit = 0
      matchNil :: Ix '[] -> Expr Int64
      matchNil IxNil = 0
      match1D :: Ix '[Sta 5] -> Expr Int64
      match1D (IxOrd i :. IxNil) = i
      match3D :: Ix '[Sta 5, Sta 6, Dyn "n"] -> Expr Int64
      match3D (IxOrd i :. IxOrd j :. IxOrd k :. IxNil) = i * 100 + j * 10 + k
      matchPair :: IxExpr (IxProd (IxFin 3) (IxFin 4)) -> Expr Int64
      matchPair (IxPair (IxOrd a) (IxOrd b)) = a + b
      matchTriple :: IxExpr (IxProd (IxFin 2) (IxProd (IxFin 3) (IxFin 4))) -> Expr Int64
      matchTriple (IxTriple (IxOrd a) (IxOrd b) (IxOrd c)) = a + b + c
      matchQuad :: IxExpr (IxProd (IxFin 2) (IxProd (IxFin 2) (IxProd (IxFin 2) (IxFin 2)))) -> Expr Int64
      matchQuad (IxQuad (IxOrd a) (IxOrd b) (IxOrd c) (IxOrd d)) = a + b + c + d
      matchTag :: IxExpr (IxTagged "batch" (IxFin 4)) -> Expr Int64
      matchTag (IxTag (IxOrd b)) = b

  -- Verify all helpers type-check and build clean IR
  assertEqual "IxUnit match shape" (Just 1) (sixStaticSize (rawNodeShape (buildTensorFn (forDims @'[] matchUnit))))
  assertEqual "IxNil match shape" (Just 1) (sixStaticSize (rawNodeShape (buildTensorFn (forDims @'[] matchNil))))
  assertEqual "1D (:.) match shape" (Just 5) (sixStaticSize (rawNodeShape (buildTensorFn (forDims @'[Sta 5] match1D))))
  assertEqual "IxPair match shape" (Just 12) (sixStaticSize (rawNodeShape (buildTensorFn (forIx matchPair))))
  assertEqual "IxTriple match shape" (Just 24) (sixStaticSize (rawNodeShape (buildTensorFn (forIx matchTriple))))
  assertEqual "IxQuad match shape" (Just 16) (sixStaticSize (rawNodeShape (buildTensorFn (forIx matchQuad))))
  assertEqual "IxTag match shape" (Just 4) (sixStaticSize (rawNodeShape (buildTensorFn (forIx matchTag))))

  -- 2. Bidirectional IxInL / IxInR and IxConst matching
  case (IxInL (IxConst 2) :: IxExpr (IxSum (IxFin 4) (IxFin 3))) of
    IxInL (IxConst k) -> assertEqual "IxInL round-trip" 2 k
    _ -> assertFailure "Expected IxInL (IxConst 2) to match"
  case (IxInR (IxConst 1) :: IxExpr (IxSum (IxFin 4) (IxFin 3))) of
    IxInR (IxConst k) -> assertEqual "IxInR round-trip" 1 k
    _ -> assertFailure "Expected IxInR (IxConst 1) to match"

  -- 3. Eta-collapse Merkle digest preservation across IxPair, (:.), IxTag, IxOrd
  let etaPairId, etaPairPat :: MatrixTab 3 4 (Expr Double) -> MatrixTab 3 4 (Expr Double)
      etaPairId m = m
      etaPairPat m = forIx (\(IxPair i j) -> m ! IxPair i j)
  assertEqual
    "IxPair eta-collapse preserves exact Merkle digest"
    (rawNodeDigest (buildTensorFn etaPairId))
    (rawNodeDigest (buildTensorFn etaPairPat))

  let etaConsId, etaConsPat :: TensorTab '[Sta 5, Sta 6, Dyn "n"] (Expr Double) -> TensorTab '[Sta 5, Sta 6, Dyn "n"] (Expr Double)
      etaConsId t = t
      etaConsPat t = forDims (\(i :. j :. k :. IxNil) -> t ! (i :. j :. k :. IxNil))
  assertEqual
    "(:.)/IxNil 3D eta-collapse preserves exact Merkle digest"
    (rawNodeDigest (buildTensorFn etaConsId))
    (rawNodeDigest (buildTensorFn etaConsPat))

  let etaTagId, etaTagPat :: Tab (IxTagged "row" (IxFin 4)) (Expr Double) -> Tab (IxTagged "row" (IxFin 4)) (Expr Double)
      etaTagId t = t
      etaTagPat t = forIx (\(IxTag a) -> t ! IxTag a)
  assertEqual
    "IxTag eta-collapse preserves exact Merkle digest"
    (rawNodeDigest (buildTensorFn etaTagId))
    (rawNodeDigest (buildTensorFn etaTagPat))

  let etaOrdId, etaOrdPat :: VectorTab 6 (Expr Double) -> VectorTab 6 (Expr Double)
      etaOrdId v = v
      etaOrdPat v = forIx (\(IxOrd o) -> v ! IxOrd o)
  assertEqual
    "IxOrd eta-collapse preserves exact Merkle digest"
    (rawNodeDigest (buildTensorFn etaOrdId))
    (rawNodeDigest (buildTensorFn etaOrdPat))

  -- 4. End-to-end execution of TensorTab '[Sta 5, Sta 6, Dyn "n"] across IO, C-Classic, C-ILP, CUDAIO
  let scaleAndShift ::
        TensorTab '[Sta 5, Sta 6, Dyn "n"] (Expr Double) ->
        TensorTab '[Sta 5, Sta 6, Dyn "n"] (Expr Double)
      scaleAndShift t = forDims @'[Sta 5, Sta 6, Dyn "n"] $ \ix@(i :. j :. k :. IxNil) ->
        let base = t ! (i :. j :. k :. IxNil)
            coord = castT (match3D ix)
         in base * 2.0 + coord * 0.01

      reduceDyn ::
        TensorTab '[Sta 5, Sta 6, Dyn "n"] (Expr Double) ->
        TensorTab '[Sta 5] (Expr Double)
      reduceDyn t = forDims @'[Sta 5] $ \(i :. IxNil) ->
        sumDims @'[Sta 6, Dyn "n"] $ \(j :. k :. IxNil) ->
          t ! (i :. j :. k :. IxNil)

  mCache <- lookupEnv "JANUS_TEST_CACHE_DIR"
  let bCfg = case mCache of
        Just dir -> defaultCBuildConfig & cBuildConfigCacheDir .~ dir
        Nothing -> defaultCBuildConfig
      classicCfg = defaultCompileConfig
      ilpCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}
      cuCfg = defaultCUDACompileConfig

  forM_ [3, 7 :: Int] $ \nVal -> do
    let dEnv = bindDim "n" nVal emptyDimEnv
        inVec = VS.generate (5 * 6 * nVal) (\idx -> fromIntegral idx * 0.25 - 1.5 :: Double)
        expectedScale =
          VS.fromList
            [ (inVec VS.! ((i * 6 + j) * nVal + k)) * 2.0 + fromIntegral (i * 100 + j * 10 + k) * 0.01
              | i <- [0 .. 4],
                j <- [0 .. 5],
                k <- [0 .. nVal - 1]
            ]
        expectedRed =
          VS.fromList
            [ sum [inVec VS.! ((i * 6 + j) * nVal + k) | j <- [0 .. 5], k <- [0 .. nVal - 1]]
              | i <- [0 .. 4]
            ]
    sIO <- runTensorIO classicCfg dEnv scaleAndShift inVec
    sC <- runTensorC bCfg classicCfg dEnv scaleAndShift inVec
    sILP <- runTensorC bCfg ilpCfg dEnv scaleAndShift inVec
    sCU <- runTensorCUDAIO cuCfg dEnv scaleAndShift inVec
    let checkClose msg a b =
          assertBool
            (msg <> ": mismatch (max diff " <> show (VS.maximum (VS.zipWith (\x y -> abs (x - y)) a b)) <> ")")
            (VS.length a == VS.length b && VS.all (< 1e-11) (VS.zipWith (\x y -> abs (x - y)) a b))
    checkClose ("scaleAndShift IO n=" <> show nVal) expectedScale sIO
    checkClose ("scaleAndShift C-Classic n=" <> show nVal) expectedScale sC
    checkClose ("scaleAndShift C-ILP n=" <> show nVal) expectedScale sILP
    checkClose ("scaleAndShift CUDAIO n=" <> show nVal) expectedScale sCU

    rIO <- runTensorIO classicCfg dEnv reduceDyn inVec
    rC <- runTensorC bCfg classicCfg dEnv reduceDyn inVec
    rILP <- runTensorC bCfg ilpCfg dEnv reduceDyn inVec
    rCU <- runTensorCUDAIO cuCfg dEnv reduceDyn inVec
    checkClose ("reduceDyn IO n=" <> show nVal) expectedRed rIO
    checkClose ("reduceDyn C-Classic n=" <> show nVal) expectedRed rC
    checkClose ("reduceDyn C-ILP n=" <> show nVal) expectedRed rILP
    checkClose ("reduceDyn CUDAIO n=" <> show nVal) expectedRed rCU

checkLinearInterop :: Assertion
checkLinearInterop = do
  -- Representable + Applicative on Tab (IxFin 3)
  let u = v3ToTab (V3 (1 :: Expr Double) 2 3)
      v = v3ToTab (V3 (4 :: Expr Double) 5 6)
      w = liftA2 (+) (fmap (2 *) u) (liftA2 (-) v (pure 0))
      -- Host Tab Representable + Distributive check
      uHost = tabulate (\ix -> case ix of IxConst k -> fromIntegral (k + 1 :: Int); _ -> 0) :: Tab (IxFin 3) Double
      vHost = tabulate (\ix -> case ix of IxConst k -> fromIntegral (k + 4 :: Int); _ -> 0) :: Tab (IxFin 3) Double
  assertEqual "Representable index on host Tab" (2 + 5 :: Double) ((liftA2 (+) uHost vHost) ! IxConst 1)
  -- Closed dot / trace emit O(1) BLIS NContract nodes; open dot / trace fall back to EReduce!
  let dNode = buildExpr (dot u v)
  case dNode of
    EIndex _ (NContract {}) _ -> pure ()
    _ -> assertFailure "Expected closed dot to emit an NContract node"
  let openDot = buildNode (materialize (forIx @(IxFin 2) (\k -> dot (forIx @(IxFin 3) (\i -> (u ! i) + castT (ixOrd k))) v)))
  case openDot of
    NFor _ _ _ (EReduce {}) -> pure ()
    _ -> assertFailure "Expected open dot inside forIx to fuse via EReduce"
  let m33 = m33ToTab (V3 (V3 1 0 0) (V3 0 2 0) (V3 0 0 3) :: M33 (Expr Double))
      trNode = buildExpr (trace m33)
  case trNode of
    EIndex _ (NContract {}) _ -> pure ()
    _ -> assertFailure "Expected closed trace to emit an NContract node"
  -- Linear.V.V interop round-trip shape check
  let lv = LV.V (V.fromList [1 :: Expr Double, 2, 3, 4, 5]) :: LV.V 5 (Expr Double)
      t5 = linearVToTab lv
      LV.V vecBack = tabToLinearV t5
  assertEqual "Linear.V round-trip vector length" 5 (V.length vecBack)
  -- Ensure w materializes cleanly
  assertEqual "w shape" (Just 3) (sixStaticSize (rawNodeShape (buildNode (materialize w))))

checkStAndAccumIR :: Assertion
checkStAndAccumIR = do
  let stFn :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      stFn x = runTensorST $ do
        buf <- newMTab x
        acc <- newTRef (0 :: Expr Double)
        forST_ @(IxFin 4) $ \i -> do
          v <- readMTab buf i
          modifyTRef acc (+ v)
          s <- readTRef acc
          writeMTab buf i s
        freezeMTab buf
      accFn :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      accFn x = runAccumAdd $ \ref ->
        parForAccum @(IxFin 4) $ \i ->
          accumWrite ref i (Sum (x ! i))
  case buildTensorFn stFn of
    NRunST _ _ (STProgram stms _) -> assertEqual "TensorST emitted expected top-level stmts" 3 (length stms)
    _ -> assertFailure "Expected NRunST node"
  case buildTensorFn accFn of
    NRunAccum _ _ _ prog -> assertEqual "AccumM emitted expected top-level stmts" 1 (length (accumStmts prog))
    _ -> assertFailure "Expected NRunAccum node"
