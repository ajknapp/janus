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
    hprop_fuse_phase2_soundness_regressions,
  )
where

import Control.Monad (forM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Algebra (StandardSR, TropicalMinSR, someSemiring)
import Janus.Tensor.Compile.Fuse
  ( absorbIsoOperand,
    alphaCanonicalizeMulti,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    liftScopedNodes,
    liftScopedNodesMulti,
    lowerSymbolicKernelContracts,
  )
import Janus.Tensor.Compile.Layout (TensorLayout (..), layoutHintAttrKey)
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
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    SomeRawNode (..),
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCmp,
    mkContract,
    mkFor,
    mkIf,
    mkIndex,
    mkInput,
    mkLet,
    mkLit,
    mkOrd,
    mkReduce,
    mkReindex,
    mkScalarVar,
    mkSelect,
    rawNodeDigest,
    sinkClosedNode,
    sinkIx,
  )
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, lookupPrimAttr, primTagAttrKey)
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
    HostInput (..),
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

--------------------------------------------------------------------------------
-- 7. Phase-2 Fuse / Lift / Optic / Canonicalize Regression Properties
--------------------------------------------------------------------------------

hprop_fuse_phase2_soundness_regressions :: Property
hprop_fuse_phase2_soundness_regressions = withTests 40 . property $ do
  let genVal = Gen.double (Range.linearFrac (-3.0) 3.0)
  v4 <- forAll $ VS.fromList <$> Gen.list (Range.singleton 4) genVal
  m4 <- forAll $ VS.fromList <$> Gen.list (Range.singleton 16) genVal
  let sh4 = six @(IxFin 4)
      sh44 = six @Mat4
      inV = mkInput @_ @Double "v" sh4
      inM = mkInput @_ @Double "m" sh44
      hIn =
        Map.fromList
          [ ("v", HostInput sh4 v4),
            ("m", HostInput sh44 m4),
            ("z", HostInput sh4 (VS.fromList ([0.0, 1.0, 0.0, 2.0] :: [Double])))
          ]

  -- 1. Nested trapping EIf MUST NOT collapse into eager BAnd (would divide by 0 when z == 0!)
  let inZ = mkInput @_ @Double "z" sh4
      trapGuardNode :: RawNode VoidS (IxFin 4) Double
      trapGuardNode =
        withFresh emptyScope $ \b _ ->
          let ix = RIxVar (nameOf b) sh4
              zv = mkIndex (sinkClosedNode inZ) ix
              yv = mkIndex (sinkClosedNode inV) ix
              c1 = mkCmp CNe zv (mkLit 0.0)
              c2 = mkCmp CGt (mkBinOp BDiv (mkLit 1.0) zv) (mkLit 0.25)
           in mkFor sh4 b (mkIf c1 (mkIf c2 yv (mkLit 0.0)) (mkLit 0.0))
      trapGuardCan = canonicalizeForILP trapGuardNode
  either (\e -> annotate ("trapGuard verify: " <> e) >> failure) pure (verifyRawNode trapGuardCan)
  rT0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn trapGuardNode)
  rT1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn trapGuardCan)
  assert (approxVecD 1e-12 rT0 rT1)

  -- 2. Non-StandardSR (TropicalMinSR) contraction with eyeTab MUST NOT be
  -- rewritten as a StandardSR Kronecker identity!
  let eye44 :: RawNode VoidS Mat4 Double
      eye44 =
        withFresh emptyScope $ \b _ ->
          let ix = RIxVar (nameOf b) sh44
           in mkFor sh44 b (mkSelect (mkCmp CEq (mkOrd (RIxFst ix)) (mkOrd (RIxSnd ix))) (mkLit 1.0) (mkLit 0.0))
      verts4 = Map.fromList [(0, DimStatic 4), (1, DimStatic 4), (2, DimStatic 4)]
      tropNode :: RawNode VoidS Mat4 Double
      tropNode =
        mkContract
          (someSemiring @TropicalMinSR @Double)
          (ContractSpec sh44 [0, 2] verts4 [ContractOperand eye44 [0, 1], ContractOperand inM [1, 2]])
      tropCan = canonicalizeForILP tropNode
  either (\e -> annotate ("trop verify: " <> e) >> failure) pure (verifyRawNode tropCan)
  rTr0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn tropNode)
  rTr1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn tropCan)
  assert (approxVecD 1e-12 rTr0 rTr1)

  -- 3. ELet whose binder is ONLY used inside an open NFor inside EIndex:
  -- canonicalizeForILP MUST NOT delete the ELet as dead code!
  let letInOpenEIndex :: RawNode VoidS (IxFin 4) Double
      letInOpenEIndex =
        withFresh emptyScope $ \bI sc1 ->
          let ixI = RIxVar (nameOf bI) sh4
              rhs = mkBinOp BAdd (mkIndex (sinkClosedNode inV) ixI) (mkLit 2.5)
           in mkFor sh4 bI $
                withFresh sc1 $ \bSc sc2 ->
                  let openInner =
                        withFresh sc2 $ \bJ _ ->
                          mkFor sh4 bJ $
                            mkBinOp BMul (mkScalarVar (sinkName (nameOf bSc)) "s") (mkIndex (sinkClosedNode inV) (RIxVar (nameOf bJ) sh4))
                   in mkLet bSc rhs (mkIndex openInner (RIxVar (sinkName (nameOf bI)) sh4))
      letCan = canonicalizeForILP letInOpenEIndex
  either (\e -> annotate ("letInOpenEIndex verify: " <> e) >> failure) pure (verifyRawNode letCan)
  rL0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn letInOpenEIndex)
  rL1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn letCan)
  assert (approxVecD 1e-12 rL0 rL1)

  -- 4. absorbIsoOperand preserves semantic NAnnotate (layoutHintAttrKey & remat_bwd:)
  let layAttrs = insertPrimAttr layoutHintAttrKey (LayoutStrided [1, 0] []) emptyPrimAttrs
      rematAttrs = insertPrimAttr primTagAttrKey (Text.pack "remat_bwd:k0") emptyPrimAttrs
      swappedM = mkReindex (MorphIso ixSwap) inM
      opLay = absorbIsoOperand (ContractOperand (mkAnnotateNode layAttrs swappedM) [0, 1])
      opRemat = absorbIsoOperand (ContractOperand (mkAnnotateNode rematAttrs swappedM) [0, 1])
  case opLay of
    ContractOperand (NAnnotate _ a _) _ ->
      lookupPrimAttr layoutHintAttrKey a === Just (LayoutStrided [1, 0] [])
    _ -> annotate "absorbIsoOperand stripped layoutHintAttrKey" >> failure
  case opRemat of
    ContractOperand (NAnnotate _ a _) _ ->
      lookupPrimAttr primTagAttrKey a === Just (Text.pack "remat_bwd:k0")
    _ -> annotate "absorbIsoOperand stripped remat_bwd:" >> failure

  -- 5. liftScopedNodes preserves remat_bwd: annotation and handles unliftable
  -- NAssocScan operand without producing an ill-scoped NRunST!
  let rematNested :: RawNode VoidS (IxFin 4) Double
      rematNested =
        withFresh emptyScope $ \bOuter sc1 ->
          let innerFor =
                withFresh sc1 $ \bInner _ ->
                  mkFor sh4 bInner $
                    mkBinOp BAdd (mkIndex (sinkClosedNode inV) (RIxVar (sinkName (nameOf bOuter)) sh4)) (mkIndex (sinkClosedNode inV) (RIxVar (nameOf bInner) sh4))
              annInner = mkAnnotateNode rematAttrs innerFor
           in mkFor sh4 bOuter (mkIndex annInner (RIxVar (nameOf bOuter) sh4))
      rematLifted = liftScopedNodes rematNested
  either (\e -> annotate ("rematLifted verify: " <> e) >> failure) pure (verifyRawNode rematLifted)
  rRm0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rematNested)
  rRm1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rematLifted)
  assert (approxVecD 1e-12 rRm0 rRm1)

  -- Unliftable NAssocScan operand: open NContract capturing outer bOuter inside NAssocScan
  let unliftableScan :: RawNode VoidS (IxFin 4) Double
      unliftableScan =
        withFresh emptyScope $ \bOuter sc1 ->
          let openOp =
                withFresh sc1 $ \bJ _ ->
                  mkFor sh4 bJ $
                    mkBinOp BAdd (mkIndex (sinkClosedNode inV) (RIxVar (sinkName (nameOf bOuter)) sh4)) (mkIndex (sinkClosedNode inV) (RIxVar (nameOf bJ) sh4))
              openContract =
                mkContract
                  (someSemiring @StandardSR @Double)
                  (ContractSpec sh4 [0] (Map.fromList [(0, DimStatic 4), (1, DimStatic 4)]) [ContractOperand (sinkClosedNode inM) [0, 1], ContractOperand openOp [1]])
              scanNode = mkAssocScan (reifyMonoidChoice MonSum) sh4 openContract
           in mkFor sh4 bOuter (mkIndex scanNode (RIxVar (nameOf bOuter) sh4))
      unliftableLifted = liftScopedNodes unliftableScan
  either (\e -> annotate ("unliftableScan verify: " <> e) >> failure) pure (verifyRawNode unliftableLifted)

  -- 6. Depth-28 expression diamond DAG: liftScopedNodes, canonicalizeForILP, and
  -- lowerSymbolicKernelContracts must all run in O(|DAG|) linear time!
  let diamondNode :: RawNode VoidS (IxFin 4) Double
      diamondNode =
        withFresh emptyScope $ \b _ ->
          let e0 = mkIndex (sinkClosedNode inV) (RIxVar (nameOf b) sh4)
              buildD 0 e = e
              buildD k e = buildD (k - 1) (mkBinOp BAdd e e)
           in mkFor sh4 b (buildD (28 :: Int) e0)
      dLift = liftScopedNodes diamondNode
      dSym = lowerSymbolicKernelContracts diamondNode
      dCan = canonicalizeForILP diamondNode
  either (\e -> annotate ("diamond lift verify: " <> e) >> failure) pure (verifyRawNode dLift)
  either (\e -> annotate ("diamond sym verify: " <> e) >> failure) pure (verifyRawNode dSym)
  either (\e -> annotate ("diamond can verify: " <> e) >> failure) pure (verifyRawNode dCan)
