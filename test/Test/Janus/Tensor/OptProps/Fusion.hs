{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Tensor DSL Foil capture-avoiding substitution,
-- scoped-node lifting, ILP canonicalization & optimization, alpha-canonicalization,
-- and contraction iso absorption ('Janus.Tensor.Subst',
-- 'Janus.Tensor.Compile.Fuse', 'Janus.Tensor.Compile.ILP').
module Test.Janus.Tensor.OptProps.Fusion
  ( hprop_subst_ix_var_capture_avoiding,
    hprop_lift_scoped_nodes_sound,
    hprop_optimize_ilp_all_tiers_sound,
    hprop_canonicalize_for_ilp_sound,
    hprop_alpha_canonicalize_sound_and_unifies,
    hprop_absorb_iso_operand_sound,
  )
where

import Control.Monad (forM_)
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
  ( absorbIsoOperand,
    alphaCanonicalizeMulti,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    liftScopedNodes,
    liftScopedNodesMulti,
  )
import Janus.Tensor.Compile.ILP
  ( aggressiveCPUILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    greedyCPUILPConfig,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.Foil
  ( S (VoidS),
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    unsafeBinderAtId,
    withFresh,
  )
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    RawIx (..),
    RawNode,
    ScalarBinOp (..),
    SomeRawNode (..),
    mkAssocScan,
    mkBinOp,
    mkContract,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkReduce,
    mkReindex,
    rawNodeDigest,
    sinkClosedNode,
    sinkIx,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxFin,
    IxMorph (..),
    emptyDimEnv,
    ixRev,
    ixShift,
    ixSwap,
    six,
  )
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    defaultCompileConfig,
    evalMultiTensorIO,
    evalTensorIO,
  )
import Janus.Tensor.Subst
  ( addSubstIx,
    idSub,
    substExpr,
    substSingleIx,
  )
import Test.Janus.Tensor.OptProps.Gen
import Test.Janus.Tensor.OptProps.RefEval
import Test.Janus.Tensor.OptProps.Verify

--------------------------------------------------------------------------------
-- 1. Capture-Avoiding Index Substitution (`substSingleIx`, `substExpr`, `addSubstIx`)
--------------------------------------------------------------------------------

hprop_subst_ix_var_capture_avoiding :: Property
hprop_subst_ix_var_capture_avoiding = withTests 120 . property $ do
  eSpec <- forAll (genExprSpec 3 True True)
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
  withFresh emptyScope $ \bRepl scR ->
    withFresh scR $ \bOuter scO -> do
      let replId = nameId (nameOf bRepl)
          outerId = nameId (nameOf bOuter)
          body = compileExprSpec scO sh8 (nameOf bOuter) in0 in1 eSpec
          -- Deliberately construct an inner EReduce binder whose ID collides
          -- with `bRepl` to verify capture avoidance under both `substSingleIx`
          -- and `substExpr` + `addSubstIx`.
          collidingBody =
            unsafeBinderAtId replId $ \bColl ->
              mkBinOp
                BAdd
                body
                ( mkReduce
                    (reifyMonoidChoice MonSum)
                    sh8
                    bColl
                    (mkBinOp BAdd (mkIndex (sinkClosedNode in0) (RIxVar (sinkName (nameOf bOuter)) sh8)) (mkIndex (sinkClosedNode in1) (RIxVar (nameOf bColl) sh8)))
                )
          subIx = RIxApplyIso ixRev (RIxVar (nameOf bRepl) sh8)
          subbed1 = substSingleIx scR bOuter subIx collidingBody
          subbed2 = substExpr scO (addSubstIx (nameOf bOuter) (sinkIx subIx) idSub) collidingBody
      either (\e -> annotate ("substSingleIx scope error: " <> e) >> failure) pure (verifyRawExpr (IS.singleton replId) IS.empty subbed1)
      either (\e -> annotate ("substExpr scope error: " <> e) >> failure) pure (verifyRawExpr (IS.singleton replId) IS.empty subbed2)
      forM_ [0 .. 7] $ \k -> do
        -- Original meaning: evaluating collidingBody with outerId = rev(k) = 7 - k
        let rOrig = evalRefExpr emptyDimEnv hIn (IM.singleton outerId (7 - k)) IM.empty collidingBody
            rSub1 = evalRefExpr emptyDimEnv hIn (IM.singleton replId k) IM.empty subbed1
            rSub2 = evalRefExpr emptyDimEnv hIn (IM.singleton replId k) IM.empty subbed2
        case (rOrig, rSub1, rSub2) of
          (Right a, Right b, Right c) -> do
            annotateShow (k, replId, a, b, c)
            assert (approxDouble 1e-10 a b)
            assert (approxDouble 1e-10 a c)
          (Left _, Left _, Left _) -> pure ()
          other -> annotate ("Foil subst trap mismatch: " <> show other) >> failure

--------------------------------------------------------------------------------
-- 2. `liftScopedNodes` & `liftScopedNodesMulti`
--------------------------------------------------------------------------------

hprop_lift_scoped_nodes_sound :: Property
hprop_lift_scoped_nodes_sound = withTests 100 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  dag2 <- forAll (genDag2DSpec 2 5)
  hIn1 <- forAllHostInputs1D
  hIn2 <- forAllHostInputs2D
  let raw1 = compileDag1DSpec dag1
      raw2 = compileDag2DSpec dag2
      lift1 = liftScopedNodes raw1
      lift2 = liftScopedNodes raw2
  either (\e -> annotate ("liftScopedNodes 1D: " <> e) >> failure) pure (verifyRawNode lift1)
  either (\e -> annotate ("liftScopedNodes 2D: " <> e) >> failure) pure (verifyRawNode lift2)
  rawNodeDigest (liftScopedNodes lift1) === rawNodeDigest lift1
  rawNodeDigest (liftScopedNodes lift2) === rawNodeDigest lift2
  ref1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 raw1)
  got1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 lift1)
  ref2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 raw2)
  got2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 lift2)
  assert (approxVecD 1e-10 ref1 got1)
  assert (approxVecD 1e-10 ref2 got2)

  -- Multi-output lifting
  let multi0 = compileDag1DMulti dag1
      multi1 = liftScopedNodesMulti multi0
  forM_ multi1 $ \(SomeRawNode n) ->
    either (\e -> annotate e >> failure) pure (verifyRawNode n)
  refsM0 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1 multi0)
  refsM1 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1 multi1)
  length refsM0 === length refsM1
  forM_ (zip refsM0 refsM1) $ \(SomeRefVec (v0 :: VS.Vector a), SomeRefVec (v1 :: VS.Vector b)) ->
    ( case eqT @a @b of
        Just Refl -> assert (approxHostVec 1e-10 v0 v1)
        Nothing -> annotate "type mismatch in liftScopedNodesMulti" >> failure
    ) :: PropertyT IO ()

  -- Targeted nested-scoped node (inner NAssocScan capturing outer NFor index var)
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
      nestedRaw :: RawNode VoidS (IxFin 8) Double
      nestedRaw =
        withFresh emptyScope $ \bOuter sc1 ->
          let innerFor =
                withFresh sc1 $ \bInner _ ->
                  mkFor sh8 bInner $
                    mkBinOp
                      BAdd
                      (mkIndex (sinkClosedNode in0) (RIxVar (sinkName (nameOf bOuter)) sh8))
                      (mkBinOp BMul (mkLit (0.25 :: Double)) (mkIndex (sinkClosedNode in1) (RIxVar (nameOf bInner) sh8)))
              innerScan = mkAssocScan (reifyMonoidChoice MonSum) sh8 innerFor
           in mkFor sh8 bOuter (mkIndex innerScan (RIxVar (nameOf bOuter) sh8))
      liftedNested = liftScopedNodes nestedRaw
  either (\e -> annotate ("liftedNested: " <> e) >> failure) pure (verifyRawNode liftedNested)
  rawNodeDigest (liftScopedNodes liftedNested) === rawNodeDigest liftedNested
  refN <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 nestedRaw)
  gotN <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 liftedNested)
  assert (approxVecD 1e-10 refN gotN)

--------------------------------------------------------------------------------
-- 3. `optimizeNodeILP` & `optimizeMultiNodeILP` Across All Tiers
--------------------------------------------------------------------------------

hprop_optimize_ilp_all_tiers_sound :: Property
hprop_optimize_ilp_all_tiers_sound = withTests 60 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  dag2 <- forAll (genDag2DSpec 2 5)
  hIn1 <- forAllHostInputs1D
  hIn2 <- forAllHostInputs2D
  let raw1 = compileDag1DSpec dag1
      raw2 = compileDag2DSpec dag2
      tiers =
        [ ("greedy", greedyCPUILPConfig),
          ("fast", fastCPUILPConfig),
          ("balanced", defaultCPUILPConfig),
          ("aggressive", aggressiveCPUILPConfig)
        ]
  ref1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn1 raw1)
  ref2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn2 raw2)
  forM_ tiers $ \(lbl, ilpC) -> do
    cp1 <- either (\e -> annotate ("1D " <> lbl <> ": " <> e) >> failure) pure (optimizeNodeILP ilpC defaultPlanConfig emptyDimEnv raw1)
    cp2 <- either (\e -> annotate ("2D " <> lbl <> ": " <> e) >> failure) pure (optimizeNodeILP ilpC defaultPlanConfig emptyDimEnv raw2)
    either (\e -> annotate ("verify 1D " <> lbl <> ": " <> e) >> failure) pure (verifyClusterPlan cp1)
    either (\e -> annotate ("verify 2D " <> lbl <> ": " <> e) >> failure) pure (verifyClusterPlan cp2)
    let cCfg = defaultCompileConfig {ccILPConfig = ilpC}
    got1 <- evalIO $ evalTensorIO cCfg emptyDimEnv hIn1 (rawNodeToTab raw1)
    got2 <- evalIO $ evalTensorIO cCfg emptyDimEnv hIn2 (rawNodeToTab raw2)
    assert (approxVecD 1e-9 ref1 got1)
    assert (approxVecD 1e-9 ref2 got2)

  -- Multi-output ILP soundness
  let roots0 = compileDag1DMulti dag1
  refsM <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1 roots0)
  forM_ [("greedy", greedyCPUILPConfig), ("balanced", defaultCPUILPConfig)] $ \(lbl, ilpC) -> do
    cpM <- either (\e -> annotate ("multi " <> lbl <> ": " <> e) >> failure) pure (optimizeMultiNodeILP ilpC defaultPlanConfig emptyDimEnv roots0)
    either (\e -> annotate ("verify multi " <> lbl <> ": " <> e) >> failure) pure (verifyClusterPlan cpM)
    gotM <- evalIO $ evalMultiTensorIO (defaultCompileConfig {ccILPConfig = ilpC}) emptyDimEnv hIn1 roots0
    length gotM === length refsM
    forM_ (zip refsM gotM) $ \(rV, cV) ->
      assert (approxSomeHostOutput 1e-9 rV cV)

--------------------------------------------------------------------------------
-- 4. `canonicalizeForILP` & `canonicalizeMultiForILP`
--------------------------------------------------------------------------------

hprop_canonicalize_for_ilp_sound :: Property
hprop_canonicalize_for_ilp_sound = withTests 100 . property $ do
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
-- 5. `alphaCanonicalizeMulti`: Semantics + Digest Unification
--------------------------------------------------------------------------------

hprop_alpha_canonicalize_sound_and_unifies :: Property
hprop_alpha_canonicalize_sound_and_unifies = withTests 100 . property $ do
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
    [SomeRawNode (c1 :: RawNode VoidS sh1 a1), SomeRawNode c1Twin, SomeRawNode (cSt :: RawNode VoidS sh2 a2), SomeRawNode cStTwin] -> do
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
-- 6. `absorbIsoOperand`
--------------------------------------------------------------------------------

hprop_absorb_iso_operand_sound :: Property
hprop_absorb_iso_operand_sound = withTests 100 . property $ do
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
