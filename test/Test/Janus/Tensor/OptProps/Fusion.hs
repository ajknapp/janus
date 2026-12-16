{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Tensor DSL fusion, capture-avoiding
-- substitution, ILP canonicalization, alpha-canonicalization, and contraction
-- iso absorption ('Janus.Tensor.Compile.Fuse').
module Test.Janus.Tensor.OptProps.Fusion
  ( fusionTests,
  )
where

import Control.Monad (forM_)
import Control.Monad.State.Strict (evalState)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Algebra (StandardSR, someSemiring)
import Janus.Tensor.Compile.Fuse
  ( FuseConfig (..),
    absorbIsoOperand,
    alphaCanonicalizeMulti,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    defaultFuseConfig,
    fuseMultiNodes,
    fuseNode,
    substIxVar,
    substIxVarWithFresh,
  )
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    IxExpr (..),
    RawNode,
    ScalarBinOp (..),
    SomeRawNode (..),
    mkBinOp,
    mkContract,
    mkIndex,
    mkInput,
    mkReduce,
    mkReindex,
    rawNodeDigest,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxFin,
    IxMorph (..),
    ixRev,
    ixShift,
    ixSwap,
    six,
  )
import Janus.Tensor.Index (emptyDimEnv)
import Test.Janus.Tensor.OptProps.Gen
import Test.Janus.Tensor.OptProps.RefEval
import Test.Janus.Tensor.OptProps.Verify
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

fusionTests :: TestTree
fusionTests =
  testGroup
    "Fusion & Canonicalization"
    [ testProperty "substIxVar & substIxVarWithFresh: capture-avoiding substitution soundness" law_substIxVarCaptureAvoiding,
      testProperty "fuseNode: all 8 FuseConfig combinations preserve semantics & IR scope" law_fuseNodeAllConfigs,
      testProperty "fuseMultiNodes: multi-output diamond DAG soundness" law_fuseMultiNodesSound,
      testProperty "canonicalizeForILP & canonicalizeMultiForILP: soundness & idempotence" law_canonicalizeForILPSound,
      testProperty "alphaCanonicalizeMulti: soundness & identical digests for alpha-equivalent DAGs" law_alphaCanonicalizeSoundAndUnifies,
      testProperty "absorbIsoOperand: contraction operand iso absorption soundness" law_absorbIsoOperandSound
    ]

--------------------------------------------------------------------------------
-- 1. Capture-Avoiding Index Substitution (`substIxVar`, `substIxVarWithFresh`)
--------------------------------------------------------------------------------

law_substIxVarCaptureAvoiding :: Property
law_substIxVarCaptureAvoiding = withTests 120 . property $ do
  eSpec <- forAll (genExprSpec 3 True True)
  -- Deliberately pick replacement var IDs that can collide with inner EReduce / STFor / ELet vars!
  replVar <- forAll (Gen.element [0, 1, 2, 50, 150])
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
      body = compileExprSpec sh8 0 in0 in1 eSpec
      -- Wrap body in an expression containing an inner binder with ID `replVar` to force capture risk
      collidingBody =
        mkBinOp
          BAdd
          body
          ( mkReduce
              (reifyMonoidChoice MonSum)
              sh8
              replVar
              (mkBinOp BAdd (mkIndex in0 (RIxVar 0 sh8)) (mkIndex in1 (RIxVar replVar sh8)))
          )
      subIx = RIxApplyIso ixRev (RIxVar replVar sh8)
      subbed1 = substIxVar 0 subIx collidingBody
      subbed2 = evalState (substIxVarWithFresh 0 subIx collidingBody) 500
  either (\e -> annotate ("substIxVar scope error: " <> e) >> failure) pure (verifyRawExpr (IS.singleton replVar) IS.empty subbed1)
  either (\e -> annotate ("substIxVarWithFresh scope error: " <> e) >> failure) pure (verifyRawExpr (IS.singleton replVar) IS.empty subbed2)
  forM_ [0 .. 7] $ \k -> do
    -- Original meaning: evaluating collidingBody with var 0 = rev(k) = 7 - k
    let rOrig = evalRefExpr emptyDimEnv hIn (IM.singleton 0 (7 - k)) IM.empty collidingBody
        rSub1 = evalRefExpr emptyDimEnv hIn (IM.singleton replVar k) IM.empty subbed1
        rSub2 = evalRefExpr emptyDimEnv hIn (IM.singleton replVar k) IM.empty subbed2
    case (rOrig, rSub1, rSub2) of
      (Right a, Right b, Right c) -> do
        annotateShow (k, replVar, a, b, c)
        assert (approxDouble 1e-10 a b)
        assert (approxDouble 1e-10 a c)
      (Left _, Left _, Left _) -> pure ()
      other -> annotate ("substIxVar trap mismatch: " <> show other) >> failure

--------------------------------------------------------------------------------
-- 2. `fuseNode` & `fuseMultiNodes`
--------------------------------------------------------------------------------

law_fuseNodeAllConfigs :: Property
law_fuseNodeAllConfigs = withTests 100 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  dag2 <- forAll (genDag2DSpec 2 5)
  hIn1 <- forAllHostInputs1D
  hIn2 <- forAllHostInputs2D
  let raw1 = compileDag1DSpec dag1
      raw2 = compileDag2DSpec dag2
      allCfgs =
        [ FuseConfig r fi fr
          | r <- [False, True],
            fi <- [False, True],
            fr <- [False, True]
        ]
  ref1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 raw1)
  ref2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 raw2)
  forM_ allCfgs $ \cfg -> do
    let f1 = fuseNode cfg raw1
        f2 = fuseNode cfg raw2
    either (\e -> annotate ("fuseNode 1D " <> show cfg <> ": " <> e) >> failure) pure (verifyRawNode f1)
    either (\e -> annotate ("fuseNode 2D " <> show cfg <> ": " <> e) >> failure) pure (verifyRawNode f2)
    got1 <- either (\t -> annotateShow (cfg, t) >> failure) pure (evalRefNode emptyDimEnv hIn1 f1)
    got2 <- either (\t -> annotateShow (cfg, t) >> failure) pure (evalRefNode emptyDimEnv hIn2 f2)
    assert (approxVecD 1e-10 ref1 got1)
    assert (approxVecD 1e-10 ref2 got2)

law_fuseMultiNodesSound :: Property
law_fuseMultiNodesSound = withTests 100 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  hIn <- forAllHostInputs1D
  let roots0 = compileDag1DMulti dag1
      roots1 = fuseMultiNodes defaultFuseConfig roots0
  forM_ roots1 $ \(SomeRawNode n) ->
    either (\e -> annotate e >> failure) pure (verifyRawNode n)
  refs0 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots0)
  refs1 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots1)
  length refs0 === length refs1
  forM_ (zip refs0 refs1) $ \(SomeRefVec (v0 :: VS.Vector a), SomeRefVec (v1 :: VS.Vector b)) ->
    ( case eqT @a @b of
        Just Refl -> assert (approxHostVec 1e-10 v0 v1)
        Nothing -> annotate "type mismatch in fuseMultiNodes" >> failure
    ) :: PropertyT IO ()

--------------------------------------------------------------------------------
-- 3. `canonicalizeForILP` & `canonicalizeMultiForILP`
--------------------------------------------------------------------------------

law_canonicalizeForILPSound :: Property
law_canonicalizeForILPSound = withTests 100 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  dag2 <- forAll (genDag2DSpec 2 5)
  hIn1 <- forAllHostInputs1D
  hIn2 <- forAllHostInputs2D
  let raw1 = compileDag1DSpec dag1
      raw2 = compileDag2DSpec dag2
      can1 = canonicalizeForILP raw1
      can1b = canonicalizeForILP can1
      can2 = canonicalizeForILP raw2
      can2b = canonicalizeForILP can2
  either (\e -> annotate e >> failure) pure (verifyRawNode can1)
  either (\e -> annotate e >> failure) pure (verifyRawNode can2)
  rawNodeDigest can1b === rawNodeDigest can1
  rawNodeDigest can2b === rawNodeDigest can2
  ref1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 raw1)
  got1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 can1)
  ref2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 raw2)
  got2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 can2)
  assert (approxVecD 1e-10 ref1 got1)
  assert (approxVecD 1e-10 ref2 got2)

  -- Multi-output canonicalization
  let multi0 = compileDag1DMulti dag1
      multi1 = canonicalizeMultiForILP multi0
  refsM0 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1 multi0)
  refsM1 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1 multi1)
  length refsM0 === length refsM1
  forM_ (zip refsM0 refsM1) $ \(SomeRefVec (v0 :: VS.Vector a), SomeRefVec (v1 :: VS.Vector b)) ->
    ( case eqT @a @b of
        Just Refl -> assert (approxHostVec 1e-10 v0 v1)
        Nothing -> failure
    ) :: PropertyT IO ()

--------------------------------------------------------------------------------
-- 4. `alphaCanonicalizeMulti`: Semantics + Digest Unification
--------------------------------------------------------------------------------

law_alphaCanonicalizeSoundAndUnifies :: Property
law_alphaCanonicalizeSoundAndUnifies = withTests 100 . property $ do
  dag1 <- forAll (genDag1DSpec 2 5)
  stSpec <- forAll genSTProgSpec
  vOff <- forAll (Gen.int (Range.linear 1 50))
  rOff <- forAll (Gen.int (Range.linear 1 20))
  mOff <- forAll (Gen.int (Range.linear 1 20))
  hIn <- forAllHostInputs1D
  let n1 = compileDag1DSpec dag1
      n1Twin = scrambleNodeVarIds vOff rOff mOff n1
      nSt = compileSTProgSpec stSpec
      nStTwin = scrambleNodeVarIds vOff rOff mOff nSt
      out = alphaCanonicalizeMulti [SomeRawNode n1, SomeRawNode n1Twin, SomeRawNode nSt, SomeRawNode nStTwin]
  case out of
    [SomeRawNode (c1 :: RawNode sh1 a1), SomeRawNode c1Twin, SomeRawNode (cSt :: RawNode sh2 a2), SomeRawNode cStTwin] -> do
      either (\e -> annotate e >> failure) pure (verifyRawNode c1)
      either (\e -> annotate e >> failure) pure (verifyRawNode cSt)
      -- Alpha-equivalent DAGs MUST canonicalize to identical Merkle digests!
      rawNodeDigest c1 === rawNodeDigest c1Twin
      rawNodeDigest cSt === rawNodeDigest cStTwin
      -- Semantics preserved
      r1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn n1)
      rSt <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn nSt)
      g1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn c1)
      gSt <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn cSt)
      case (eqT @a1 @Double, eqT @a2 @Double) of
        (Just Refl, Just Refl) -> do
          assert (approxVecD 1e-10 r1 g1)
          assert (approxVecD 1e-10 rSt gSt)
        _ -> annotate "type changed under alphaCanonicalizeMulti" >> failure
    _ -> failure

--------------------------------------------------------------------------------
-- 5. `absorbIsoOperand`
--------------------------------------------------------------------------------

law_absorbIsoOperandSound :: Property
law_absorbIsoOperandSound = withTests 100 . property $ do
  swapA <- forAll Gen.bool
  swapB <- forAll Gen.bool
  revA <- forAll Gen.bool
  shiftB <- forAll (Gen.int (Range.linear 0 3))
  hIn <- forAllHostInputs2D
  let sh44 = six @Mat4
      m0 = mkInput "m0" sh44
      m1 = mkInput "m1" sh44
      a1 = if swapA then mkReindex (MorphIso ixSwap) m0 else m0
      a2 = if revA then mkReindex (MorphIso ixRev) a1 else a1
      b1 = if swapB then mkReindex (MorphIso ixSwap) m1 else m1
      b2 = if shiftB > 0 then mkReindex (MorphIso (ixShift shiftB)) b1 else b1
      opA = ContractOperand a2 [0, 1]
      opB = ContractOperand b2 [1, 2]
      verts = Map.fromList [(0, DimStatic 4), (1, DimStatic 4), (2, DimStatic 4)]
      specOrig = ContractSpec sh44 [0, 2] verts [opA, opB]
      specAbs = ContractSpec sh44 [0, 2] verts [absorbIsoOperand opA, absorbIsoOperand opB]
      nOrig = mkContract (someSemiring @StandardSR @Double) specOrig
      nAbs = mkContract (someSemiring @StandardSR @Double) specAbs
  either (\e -> annotate e >> failure) pure (verifyRawNode nAbs)
  r0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn nOrig)
  r1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn nAbs)
  assert (approxVecD 1e-10 r0 r1)
