{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Tensor DSL CSE, loop-invariant code motion
-- (LICM), contraction lifting, lowering-level hoisting/peeling,
-- iterate-invariant cluster splitting, and standalone @Janus.CSE.SyncOpt@.
module Test.Janus.Tensor.OptProps.CSEAndLifting
  ( hprop_cse_raw_expr_sound,
    hprop_cse_raw_node_sound_and_idempotent,
    hprop_cse_multi_raw_nodes_sound,
    hprop_licm_zero_trip_and_guarded_reduce,
    hprop_st_licm_dependency_safety,
    hprop_recognize_contractions_sound,
    hprop_lower_hoist_reduces_sound,
    hprop_lower_hoist_scalars_sound,
    hprop_peel_ix_zero_sound,
    hprop_split_cluster_plan_invariant_sound,
    hprop_sync_opt_random_grid_kernels,
    hprop_sync_opt_lead_loop_and_smem_coloring,
    hprop_cse_phase2_soundness_regressions,
    hprop_dagwalk_summary_and_diamond_sharing,
  )
where

import Control.Monad (forM_)
import Control.Monad.Reader (MonadReader, ask)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr, nullPtr)
import qualified Foreign.Storable as FS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.CUDA
  ( CUDADejaFu (..),
    CUDADejaFuM,
    CUDAThreadInfo (..),
    CmdSync (..),
    launchCUDADejaFuM,
    launchCUDADejaFuMWith,
    mkCUDAFeatureMapWithHints,
  )
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Backend.C.CUDA.SharedMem (CmdSharedMem (..))
import Janus.Backend.C.Target (SyncOptHints (..), cudaSM80)
import Janus.CSE (CSEExp, CSEM, withCSEWithFeatures)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdStorable (..), allocaAligned)
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (CmdWhile (..))
import Janus.Data.HKD (ExpPtrWord (..))
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Typed (JanusTyped)
import Janus.Tensor.Compile.CSE
  ( CSEAnyNode (..),
    cseMultiRawNodes,
    cseRawExpr,
    cseRawExprShallow,
    cseRawNode,
    cseRawNodeStopAt,
  )
import Janus.Tensor.Compile.Cluster
  ( SomeClusterBinding (..),
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.DagWalk (ExprSummary (..), analyzeExprSummary)
import Janus.Tensor.Compile.Fuse
  ( canonicalizeForILP,
    liftScopedNodes,
    lowerSymbolicKernelContracts,
  )
import Janus.Tensor.Compile.ILP
  ( aggressiveCPUILPConfig,
    defaultCPUILPConfig,
    greedyCPUILPConfig,
    optimizeToClusterPlan,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
import Janus.Tensor.Foil
  ( ExtEvidence (..),
    S (VoidS),
    Scope,
    binderExt,
    dExtTrans,
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    withFresh,
  )
import Janus.Tensor.IR
  ( RawExpr,
    RawExprS (..),
    RawIx (..),
    RawNode (NIterate),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
    iterStateInputName,
    iterStepInputName,
    mkAnnotateNode,
    mkBinOp,
    mkCast,
    mkCmp,
    mkFor,
    mkIf,
    mkIndex,
    mkInput,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReduce,
    mkRunSTScalar,
    mkUnOp,
    rawNodeDigest,
    sinkClosedExpr,
    sinkClosedNode,
    sinkExpr,
  )
import Janus.Tensor.Index (IxDyn, IxFin, bindDim, emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    defaultCompileConfig,
    emptyHostInputs,
    evalTensorIO,
    hoistBindingsInvariantReduces,
    hoistBindingsInvariantScalars,
    hoistExprInvariantReduces,
    hoistExprInvariantScalars,
    peelIxZeroBindings,
    peelIxZeroExpr,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
    evalTensorCUDAIO,
  )
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, lookupPrimAttr, primTagAttrKey)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Test.DejaFu.Schedule (roundRobinSchedNP)
import Test.DejaFu.Settings (defaultMemType)
import Test.Janus.Tensor.OptProps.Gen
import Test.Janus.Tensor.OptProps.RefEval
import Test.Janus.Tensor.OptProps.Verify

--------------------------------------------------------------------------------
-- 1. Scalar CSE & Trap-Safe Guard Preservation
--------------------------------------------------------------------------------

hprop_cse_raw_expr_sound :: Property
hprop_cse_raw_expr_sound = withTests 120 . property $ do
  eSpec <- forAll (genExprSpec 3 True True)
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
  withFresh emptyScope $ \bIx sc1 -> do
    let ixNm = nameOf bIx
        ixId = nameId ixNm
        expr0 = compileExprSpec sc1 sh8 ixNm in0 in1 eSpec
        exprCse = cseRawExpr sc1 expr0
        exprShallow = cseRawExprShallow sc1 expr0
    either (\e -> annotate e >> failure) pure (verifyRawExpr (IS.singleton ixId) IS.empty exprCse)
    either (\e -> annotate e >> failure) pure (verifyRawExpr (IS.singleton ixId) IS.empty exprShallow)
    forM_ [0 .. 7] $ \i -> do
      let ixEnv = IM.singleton ixId i
          r0 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty expr0
          r1 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty exprCse
          r2 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty exprShallow
      case (r0, r1, r2) of
        (Right v0, Right v1, Right v2) -> do
          annotateShow (i, v0, v1, v2)
          assert (approxDouble 1e-10 v0 v1)
          assert (approxDouble 1e-10 v0 v2)
        (Left t0, Left _, Left _) ->
          annotate ("all trapped as expected: " <> show t0)
        other -> do
          annotate ("trap mismatch at i=" <> show i <> ": " <> show other)
          failure

--------------------------------------------------------------------------------
-- 2. RawNode CSE: Soundness, Idempotence, Stop Boundary, and Multi-Output
--------------------------------------------------------------------------------

hprop_cse_raw_node_sound_and_idempotent :: Property
hprop_cse_raw_node_sound_and_idempotent = withTests 100 . property $ do
  dagSpec <- forAll (genDag1DSpec 2 6)
  hIn <- forAllHostInputs1D
  let raw0 = compileDag1DSpec dagSpec
      raw1 = cseRawNode raw0
      raw2 = cseRawNode raw1
  either (\e -> annotate e >> failure) pure (verifyRawNode raw1)
  either (\e -> annotate e >> failure) pure (verifyRawNode raw2)
  r0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw0)
  r1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw1)
  r2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw2)
  assert (approxVecD 1e-10 r0 r1)
  assert (approxVecD 1e-10 r1 r2)

  -- Test cseRawNodeStopAt leaves a tagged NAnnotate subtree untouched
  let stopAttrs = insertPrimAttr primTagAttrKey "STOP_BOUNDARY" emptyPrimAttrs
      wrapped = mkAnnotateNode stopAttrs raw0
      stopped = cseRawNodeStopAt (\attrs -> lookupPrimAttr primTagAttrKey attrs == Just "STOP_BOUNDARY") wrapped
  rawNodeDigest stopped === rawNodeDigest wrapped

hprop_cse_multi_raw_nodes_sound :: Property
hprop_cse_multi_raw_nodes_sound = withTests 100 . property $ do
  dagSpec <- forAll (genDag1DSpec 2 6)
  hIn <- forAllHostInputs1D
  let roots0 = compileDag1DMulti dagSpec
      roots1 = [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes [CSEAnyNode n | SomeRawNode n <- roots0]]
  forM_ roots1 $ \(SomeRawNode n) ->
    either (\e -> annotate e >> failure) pure (verifyRawNode n)
  refs0 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots0)
  refs1 <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots1)
  length refs0 === length refs1
  forM_ (zip refs0 refs1) $ \(SomeRefVec (v0 :: VS.Vector a), SomeRefVec (v1 :: VS.Vector b)) ->
    ( case eqT @a @b of
        Just Refl -> assert (approxHostVec 1e-10 v0 v1)
        Nothing -> annotate "type mismatch across multi-output CSE" >> failure
    ) :: PropertyT IO ()

--------------------------------------------------------------------------------
-- 3. NFor / EReduce LICM: Zero-Trip IxDyn & Guarded Reduction Trap Safety
--------------------------------------------------------------------------------

hprop_licm_zero_trip_and_guarded_reduce :: Property
hprop_licm_zero_trip_and_guarded_reduce = withTests 100 . property $ do
  nDyn <- forAll (Gen.element [0, 1, 2, 5])
  divVal <- forAll (Gen.element [0.0, 0.5, -2.0 :: Double])
  useGuard <- forAll Gen.bool
  let shDyn = six @(IxDyn "N")
      sh4 = six @(IxFin 4)
      dEnv = bindDim "N" nDyn emptyDimEnv
      -- A closed reduction that divides by `divVal` (traps if divVal == 0!).
      -- When nDyn == 0 OR when guarded by `if abs(divVal) > 0.1`, LICM MUST NOT
      -- speculate this reduction unconditionally!
      raw0 =
        withFresh emptyScope $ \b0 sc1 ->
          let unsafeRed =
                withFresh sc1 $ \b1 _ ->
                  mkReduce
                    (reifyMonoidChoice MonSum)
                    sh4
                    b1
                    (mkBinOp BDiv (mkBinOp BAdd (mkCast (mkOrd (RIxVar (nameOf b1) sh4))) (mkLit (1.0 :: Double))) (mkLit divVal))
              body =
                if useGuard
                  then mkIf (mkCmp CGt (mkUnOp UAbs (mkLit divVal)) (mkLit (0.1 :: Double))) unsafeRed (mkLit (0.0 :: Double))
                  else
                    -- When divVal == 0 and nDyn == 0, the NFor loop has 0 trips so it must NOT trap!
                    mkBinOp BAdd (mkCast (mkOrd (RIxVar (nameOf b0) shDyn))) unsafeRed
           in mkFor shDyn b0 body
      rawCse = cseRawNode raw0
  either (\e -> annotate e >> failure) pure (verifyRawNode rawCse)
  let r0 = evalRefNode dEnv emptyHostInputs raw0
      r1 = evalRefNode dEnv emptyHostInputs rawCse
  case (r0, r1) of
    (Right v0, Right v1) -> assert (approxVecD 1e-10 v0 v1)
    (Left _, Left _) -> pure ()
    other -> do
      annotate ("zero-trip / guarded LICM trap mismatch: " <> show other)
      failure

--------------------------------------------------------------------------------
-- 4. TensorST LICM Dependency & Trap Safety
--------------------------------------------------------------------------------

hprop_st_licm_dependency_safety :: Property
hprop_st_licm_dependency_safety = withTests 100 . property $ do
  stSpec <- forAll genSTProgSpec
  hIn <- forAllHostInputs1D
  let raw0 = compileSTProgSpec stSpec
      rawCse = cseRawNode raw0
  either (\e -> annotate e >> failure) pure (verifyRawNode rawCse)
  r0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw0)
  r1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawCse)
  assert (approxVecD 1e-10 r0 r1)
  ioRes <- evalIO $ evalTensorIO defaultCompileConfig emptyDimEnv hIn (rawNodeToTab raw0)
  assert (approxVecD 1e-10 r0 ioRes)

--------------------------------------------------------------------------------
-- 5. Contraction Lifting (`recognizeContractions` & `lowerUnaryContracts`)
--------------------------------------------------------------------------------

hprop_recognize_contractions_sound :: Property
hprop_recognize_contractions_sound = withTests 100 . property $ do
  icSpec <- forAll genImplicitContractSpec
  hIn <- forAllHostInputs2D
  let raw0 = compileImplicitContractSpec icSpec
      rawRec = recognizeContractions raw0
      rawLow = lowerUnaryContracts rawRec
  either (\e -> annotate e >> failure) pure (verifyRawNode rawRec)
  either (\e -> annotate e >> failure) pure (verifyRawNode rawLow)
  r0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw0)
  r1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawRec)
  r2 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawLow)
  assert (approxVecD 1e-10 r0 r1)
  assert (approxVecD 1e-10 r0 r2)
  ioRes <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}) emptyDimEnv hIn (rawNodeToTab raw0)
  assert (approxVecD 1e-10 r0 ioRes)

--------------------------------------------------------------------------------
-- 6. Lowering-Level Hoisting & Peeling (`Lower/CPU/Core.hs`)
--------------------------------------------------------------------------------

hprop_lower_hoist_reduces_sound :: Property
hprop_lower_hoist_reduces_sound = withTests 120 . property $ do
  eSpec1 <- forAll (genExprSpec 3 True False)
  eSpec2 <- forAll (genExprSpec 2 True False)
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
  withFresh emptyScope $ \bIx sc1 ->
    withFresh sc1 $ \bS0 sc2 ->
      withFresh sc2 $ \bS1 (sc3 :: Scope l3) ->
        case dExtTrans (binderExt bS0) (binderExt bS1) of
          Ext -> do
            let ixNm = sinkName (nameOf bIx)
                ixId = nameId ixNm
                sv0 = sinkName (nameOf bS0)
                sv1 = nameOf bS1
                e1 = compileExprSpec sc3 sh8 ixNm in0 in1 eSpec1
                e2 = compileExprSpec sc3 sh8 ixNm in0 in1 eSpec2
                -- Single expression hoisting
                (hReds1, e1') = hoistExprInvariantReduces emptyDimEnv ixId 8 e1
                b1 = SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e1'
                -- Multi-binding hoisting
                bs0 =
                  [ SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e1,
                    SomeClusterBinding (rawNodeDigest in1) sv1 True 8 8 e2
                  ]
                (hRedsB, bs') = hoistBindingsInvariantReduces emptyDimEnv ixId 8 bs0
            either (\e -> annotate e >> failure) pure (verifyHoistedReduces ixId hReds1 [b1])
            either (\e -> annotate e >> failure) pure (verifyHoistedReduces ixId hRedsB bs')
            forM_ [0 .. 7] $ \i -> do
              let ixEnv = IM.singleton ixId i
                  ref1 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty e1
                  got1 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty hReds1 [] e1'
              case (ref1, got1) of
                (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                (Left _, Left _) -> pure ()
                other -> annotate (show other) >> failure
              case bs' of
                [SomeClusterBinding _ _ _ _ _ (be1 :: RawExpr l3 a1), SomeClusterBinding _ _ _ _ _ (be2 :: RawExpr l3 a2)] ->
                  ( case (eqT @a1 @Double, eqT @a2 @Double) of
                      (Just Refl, Just Refl) -> do
                        let ref2 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty e2
                            gotB1 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty hRedsB [] be1
                            gotB2 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty hRedsB [] be2
                        case (ref1, gotB1) of
                          (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                          (Left _, Left _) -> pure ()
                          other -> annotate (show other) >> failure
                        case (ref2, gotB2) of
                          (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                          (Left _, Left _) -> pure ()
                          other -> annotate (show other) >> failure
                      _ -> failure
                  ) :: PropertyT IO ()
                _ -> failure

hprop_lower_hoist_scalars_sound :: Property
hprop_lower_hoist_scalars_sound = withTests 120 . property $ do
  eSpec1 <- forAll (genExprSpec 3 False False)
  eSpec2 <- forAll (genExprSpec 2 False False)
  markIn0Written <- forAll Gen.bool
  markIn1Written <- forAll Gen.bool
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
      written =
        Set.fromList $
          [rawNodeDigest in0 | markIn0Written]
            <> [rawNodeDigest in1 | markIn1Written]
  withFresh emptyScope $ \bIx sc1 ->
    withFresh sc1 $ \bS0 sc2 ->
      withFresh sc2 $ \bS1 (sc3 :: Scope l3) ->
        case dExtTrans (binderExt bS0) (binderExt bS1) of
          Ext -> do
            let ixNm = sinkName (nameOf bIx)
                ixId = nameId ixNm
                sv0 = sinkName (nameOf bS0)
                sv1 = nameOf bS1
                e1 = compileExprSpec sc3 sh8 ixNm in0 in1 eSpec1
                e2 = compileExprSpec sc3 sh8 ixNm in0 in1 eSpec2
                (hLets1, e1') = hoistExprInvariantScalars written ixId 8 e1
                b1 = SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e1'
                bs0 =
                  [ SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e1,
                    SomeClusterBinding (rawNodeDigest in1) sv1 True 8 8 e2
                  ]
                (hLetsB, bs') = hoistBindingsInvariantScalars written ixId 8 bs0
            either (\e -> annotate e >> failure) pure (verifyHoistedScalars written ixId hLets1 [b1])
            either (\e -> annotate e >> failure) pure (verifyHoistedScalars written ixId hLetsB bs')
            forM_ [0 .. 7] $ \i -> do
              let ixEnv = IM.singleton ixId i
                  ref1 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty e1
                  got1 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty [] hLets1 e1'
              case (ref1, got1) of
                (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                (Left _, Left _) -> pure ()
                other -> annotate (show other) >> failure
              case bs' of
                [SomeClusterBinding _ _ _ _ _ (be1 :: RawExpr l3 a1), SomeClusterBinding _ _ _ _ _ (be2 :: RawExpr l3 a2)] ->
                  ( case (eqT @a1 @Double, eqT @a2 @Double) of
                      (Just Refl, Just Refl) -> do
                        let ref2 = evalRefExpr emptyDimEnv hIn ixEnv IM.empty e2
                            gotB1 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty [] hLetsB be1
                            gotB2 = evalRefExprWithHoisted emptyDimEnv hIn ixEnv IM.empty [] hLetsB be2
                        case (ref1, gotB1) of
                          (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                          (Left _, Left _) -> pure ()
                          other -> annotate (show other) >> failure
                        case (ref2, gotB2) of
                          (Right a, Right b) -> assert (approxDouble 1e-10 a b)
                          (Left _, Left _) -> pure ()
                          other -> annotate (show other) >> failure
                      _ -> failure
                  ) :: PropertyT IO ()
                _ -> failure

hprop_peel_ix_zero_sound :: Property
hprop_peel_ix_zero_sound = withTests 120 . property $ do
  eSpec <- forAll (genExprSpec 3 True False)
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
  withFresh emptyScope $ \bIx sc1 ->
    withFresh sc1 $ \bS0 (sc2 :: Scope l2) -> do
      let ixNm = sinkName (nameOf bIx)
          ixId = nameId ixNm
          sv0 = nameOf bS0
          e0 = compileExprSpec sc2 sh8 ixNm in0 in1 eSpec
          eZero = peelIxZeroExpr ixId True e0
          ePos = peelIxZeroExpr ixId False e0
      (bZero :: RawExpr l2 Double) <- case peelIxZeroBindings ixId True [SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e0] of
        [SomeClusterBinding _ _ _ _ _ (be :: RawExpr l2 a)] ->
          case eqT @a @Double of
            Just Refl -> pure be
            Nothing -> failure
        _ -> failure
      (bPos :: RawExpr l2 Double) <- case peelIxZeroBindings ixId False [SomeClusterBinding (rawNodeDigest in0) sv0 True 8 8 e0] of
        [SomeClusterBinding _ _ _ _ _ (be :: RawExpr l2 a)] ->
          case eqT @a @Double of
            Just Refl -> pure be
            Nothing -> failure
        _ -> failure
      -- At ix == 0, eZero must match e0
      let rZeroRef = evalRefExpr emptyDimEnv hIn (IM.singleton ixId 0) IM.empty e0
          rZeroGot = evalRefExpr emptyDimEnv hIn (IM.singleton ixId 0) IM.empty eZero
          rZeroB = evalRefExpr emptyDimEnv hIn (IM.singleton ixId 0) IM.empty bZero
      case (rZeroRef, rZeroGot, rZeroB) of
        (Right a, Right b, Right c) -> do
          assert (approxDouble 1e-10 a b)
          assert (approxDouble 1e-10 a c)
        (Left _, Left _, Left _) -> pure ()
        other -> annotate (show other) >> failure
      -- At ix in 1..7, ePos must match e0
      forM_ [1 .. 7] $ \i -> do
        let rPosRef = evalRefExpr emptyDimEnv hIn (IM.singleton ixId i) IM.empty e0
            rPosGot = evalRefExpr emptyDimEnv hIn (IM.singleton ixId i) IM.empty ePos
            rPosB = evalRefExpr emptyDimEnv hIn (IM.singleton ixId i) IM.empty bPos
        case (rPosRef, rPosGot, rPosB) of
          (Right a, Right b, Right c) -> do
            assert (approxDouble 1e-10 a b)
            assert (approxDouble 1e-10 a c)
          (Left _, Left _, Left _) -> pure ()
          other -> annotate (show other) >> failure

--------------------------------------------------------------------------------
-- 7. Iterate-Invariant Cluster Splitting (`splitClusterPlanInvariant`)
--------------------------------------------------------------------------------

hprop_split_cluster_plan_invariant_sound :: Property
hprop_split_cluster_plan_invariant_sound = withTests 60 . property $ do
  itSpec <- forAll genIterateSpec
  hIn <- forAllHostInputs1D
  let rawIter = compileIterateSpec itSpec
      varIns = Set.fromList [iterStepInputName, iterStateInputName]
  -- Verify split invariants directly on the step body plan under all 3 tiers
  case rawIter of
    NIterate _ _ _ _ _ _ stepBody -> do
      forM_ [greedyCPUILPConfig, defaultCPUILPConfig, aggressiveCPUILPConfig] $ \ilpC -> do
        let cplan0 = optimizeToClusterPlan ilpC defaultPlanConfig emptyDimEnv stepBody
        either (\e -> annotate ("base step plan invalid: " <> e) >> failure) pure (verifyClusterPlan cplan0)
        case splitClusterPlanInvariant varIns cplan0 of
          Nothing -> pure ()
          Just (preP, loopP, totSc) -> do
            assert (totSc >= 0)
            either (\e -> annotate ("iterate split invalid: " <> e) >> failure) pure (verifyIterateSplit varIns preP loopP)
    _ -> failure
  -- Verify end-to-end execution parity vs RefEval across Greedy, Balanced, Aggressive, and CUDAIO
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawIter)
  forM_ [greedyCPUILPConfig, defaultCPUILPConfig, aggressiveCPUILPConfig] $ \ilpC -> do
    let cfg = defaultCompileConfig {ccILPConfig = ilpC}
    got <- evalIO $ evalTensorIO cfg emptyDimEnv hIn (rawNodeToTab rawIter)
    assert (approxVecD 1e-9 refOut got)
  let cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
  gotCU <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab rawIter)
  assert (approxVecD 1e-9 refOut gotCU)

--------------------------------------------------------------------------------
-- 8. Standalone `Janus.CSE.SyncOpt` Property Tests
--------------------------------------------------------------------------------

data SyncStageSpec
  = SSGlobalNbr !Int !Int !Int -- write buf(dst) at gid, syncGrid, read buf(src) at (gid+shift)&7
  | SSBlockSmem !Int !Int -- write smem[tid], syncBlock, read smem[(tid+shift)&3], add to buf(dst)[gid]
  | SSGuardBlock0 !Int !Bool -- whenM_ (bid == 0): write buf, syncBlock, tid==0 reads & writes buf
  | SSPingPong !Int -- 2-step rangeM loop exchanging across neighbors with syncGrid
  | SSNonExactGuard !Bool !Bool -- two independent ptr==0 guards (regresses SIOther collision!)
  deriving stock (Eq, Show)

data SyncKernelSpec = SyncKernelSpec
  { skGridX :: !Int,
    skBlockX :: !Int,
    skKnownGrid :: !Bool,
    skKnownBlock :: !Bool,
    skDisjoint :: !Bool,
    skStages :: ![SyncStageSpec]
  }
  deriving stock (Eq, Show)

genSyncKernelSpec :: Gen SyncKernelSpec
genSyncKernelSpec = do
  g <- Gen.element [1, 2]
  b <- Gen.element [2, 4]
  kg <- Gen.bool
  kb <- Gen.bool
  disj <- Gen.bool
  stages <-
    Gen.list
      (Range.linear 1 4)
      ( Gen.choice
          [ SSGlobalNbr <$> Gen.int (Range.linear 0 1) <*> Gen.int (Range.linear 0 1) <*> Gen.int (Range.linear 0 3),
            SSBlockSmem <$> Gen.int (Range.linear 0 1) <*> Gen.int (Range.linear 0 3),
            SSGuardBlock0 <$> Gen.int (Range.linear 0 1) <*> Gen.bool,
            SSPingPong <$> Gen.int (Range.linear 1 2),
            SSNonExactGuard <$> Gen.bool <*> Gen.bool
          ]
      )
  pure (SyncKernelSpec g b kg kb disj stages)

runSyncKernel ::
  forall m e.
  ( Monad m,
    CmdSync m,
    CmdCond m e,
    CmdRange m e,
    CmdSharedMem m e,
    CmdStorable m e Double,
    MonadReader (CUDAThreadInfo e) m,
    ExpPtrWord e,
    ExpIntegralCast e Int32 Int64,
    ExpBits e Int64,
    ExpEq e Int64,
    ExpEq e Word64,
    ExpOrd e Int64,
    Num (e Int32),
    Num (e Int64),
    Num (e Word64),
    Fractional (e Double)
  ) =>
  SyncKernelSpec ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Word8) ->
  e (Ptr Word8) ->
  m ()
runSyncKernel spec pA pB pOut pTag1 pTag2 = do
  ti <- ask
  let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
      tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
      gid = bid * bdim + tid
      nTot = fromIntegral (skGridX spec * skBlockX spec) :: e Int64
      nBlk = fromIntegral (skBlockX spec) :: e Int64
      pickBuf 0 = pA
      pickBuf _ = pB
  withSharedArray (Proxy @4) $ \(smem :: e (Ptr Double)) -> do
    forM_ (skStages spec) $ \case
      SSGlobalNbr dst src shift -> do
        let bDst = pickBuf dst
            bSrc = pickBuf src
            nbr = iand (gid + fromIntegral shift) (nTot - 1)
        v0 <- peekElemOff bSrc gid
        pokeElemOff bDst (v0 + 1.5) gid
        syncGrid
        vn <- peekElemOff bSrc nbr
        oldO <- peekElemOff pOut gid
        pokeElemOff pOut (oldO + vn) gid
        syncGrid
      SSBlockSmem dst shift -> do
        let bDst = pickBuf dst
            nbrT = iand (tid + fromIntegral shift) (nBlk - 1)
        v <- peekElemOff bDst gid
        pokeElemOff smem (v * 0.5 + 0.25) tid
        syncBlock
        vs <- peekElemOff smem nbrT
        oldO <- peekElemOff pOut gid
        pokeElemOff pOut (oldO + vs) gid
        syncBlock
      SSGuardBlock0 dst useNested -> do
        let bDst = pickBuf dst
        whenM_ (bid `eq` 0) $ do
          if useNested
            then whenM_ (bid `eq` 0) (pokeElemOff bDst (fromIntegral (dst + 2) :: e Double) tid)
            else pokeElemOff bDst (fromIntegral (dst + 3) :: e Double) tid
          syncBlock
          whenM_ (tid `eq` 0) $ do
            v <- peekElemOff bDst (nBlk - 1)
            oldO <- peekElemOff pOut 0
            pokeElemOff pOut (oldO + v) 0
          syncBlock
      SSPingPong nIters -> do
        rangeM 0 (fromIntegral nIters :: e Int64) $ \_ -> do
          let nbr = iand (gid + 1) (nTot - 1)
          va <- peekElemOff pA gid
          pokeElemOff pB (va + 0.5) gid
          syncGrid
          vb <- peekElemOff pB nbr
          pokeElemOff pA (vb * 0.5) gid
          syncGrid
      SSNonExactGuard _ _ -> do
        whenM_ (ptrToWord64Expr pTag1 `eq` (0 :: e Word64)) $ do
          syncBlock
          whenM_ (bid `eq` 0) $
            whenM_ (tid `eq` 0) $
              ifThenElseM_
                (ptrToWord64Expr pTag2 `eq` (0 :: e Word64))
                (do o <- peekElemOff pOut 0; pokeElemOff pOut (o + 10.0) 0)
                (do o <- peekElemOff pOut 0; pokeElemOff pOut (o + 20.0) 0)
        syncGrid

hprop_sync_opt_random_grid_kernels :: Property
hprop_sync_opt_random_grid_kernels = withTests 45 . property $ do
  spec <- forAll genSyncKernelSpec
  let nTot = skGridX spec * skBlockX spec
  initA <- forAll (Gen.list (Range.singleton nTot) (fromIntegral <$> Gen.int (Range.linear (-4) 4)))
  initB <- forAll (Gen.list (Range.singleton nTot) (fromIntegral <$> Gen.int (Range.linear (-4) 4)))
  tag1Null <- forAll Gen.bool
  tag2Null <- forAll Gen.bool
  let lcfg =
        CUlaunchConfig
          (fromIntegral (skGridX spec))
          1
          1
          (fromIntegral (skBlockX spec))
          1
          1
          0
          (CUstream nullPtr)
      hints =
        SyncOptHints
          { sohKnownGridDimX = if skKnownGrid spec then Just (skGridX spec) else Nothing,
            sohMaxGridDimX = Just (skGridX spec),
            sohKnownBlockDimX = if skKnownBlock spec then Just (skBlockX spec) else Nothing,
            sohDisjointParams = skDisjoint spec,
            sohSmemBudget = 16384
          }
      runOnce useOpt useNP =
        allocaAligned @Double nTot $ \pA ->
          allocaAligned @Double nTot $ \pB ->
            allocaAligned @Double nTot $ \pOut ->
              allocaAligned @Word8 8 $ \pDummy -> do
                forM_ (zip [0 ..] initA) $ \(i, v) -> FS.pokeElemOff pA i v
                forM_ (zip [0 ..] initB) $ \(i, v) -> FS.pokeElemOff pB i v
                forM_ [0 .. nTot - 1] $ \i -> FS.pokeElemOff pOut i (0.0 :: Double)
                let t1 = if tag1Null then nullPtr else pDummy
                    t2 = if tag2Null then nullPtr else pDummy
                    act =
                      if useOpt
                        then
                          withCSEWithFeatures
                            (mkCUDAFeatureMapWithHints cudaSM80 hints)
                            (runSyncKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu) spec)
                            (CUDADejaFu pA)
                            (CUDADejaFu pB)
                            (CUDADejaFu pOut)
                            (CUDADejaFu t1)
                            (CUDADejaFu t2)
                        else
                          runSyncKernel @CUDADejaFuM @CUDADejaFu
                            spec
                            (CUDADejaFu pA)
                            (CUDADejaFu pB)
                            (CUDADejaFu pOut)
                            (CUDADejaFu t1)
                            (CUDADejaFu t2)
                eRes <-
                  if useNP
                    then (\(r, _, _) -> r) <$> launchCUDADejaFuMWith roundRobinSchedNP defaultMemType () lcfg act
                    else fst <$> launchCUDADejaFuM lcfg act
                outA <- VS.generateM nTot (FS.peekElemOff pA)
                outB <- VS.generateM nTot (FS.peekElemOff pB)
                outO <- VS.generateM nTot (FS.peekElemOff pOut)
                pure (eRes, VS.concat [outA, outB, outO])
  (rRaw, vRaw) <- evalIO (runOnce False False)
  (rOptRR, vOptRR) <- evalIO (runOnce True False)
  (rOptNP, vOptNP) <- evalIO (runOnce True True)
  case (rRaw, rOptRR, rOptNP) of
    (Right (), Right (), Right ()) -> do
      assert (approxVecD 1e-10 vRaw vOptRR)
      assert (approxVecD 1e-10 vRaw vOptNP)
    other -> do
      annotate ("SyncOpt DejaFu failure: " <> show other)
      failure

--------------------------------------------------------------------------------
-- 9. Standalone `Janus.CSE.SyncOpt`: Lead-Loop, Broadcast & Smem Arena Coloring
--------------------------------------------------------------------------------

data LeadSmemSpec = LeadSmemSpec
  { lsGridX :: !Int,
    lsBlockX :: !Int,
    lsLeadIters :: !Int,
    lsUseTwoSmem :: !Bool,
    lsUseLeadWhile :: !Bool,
    lsSinkLoad :: !Bool,
    lsKnownDims :: !Bool
  }
  deriving stock (Eq, Show)

genLeadSmemSpec :: Gen LeadSmemSpec
genLeadSmemSpec =
  LeadSmemSpec
    <$> Gen.element [1, 2]
    <*> Gen.element [2, 4]
    <*> Gen.int (Range.linear 0 4)
    <*> Gen.bool
    <*> Gen.bool
    <*> Gen.bool
    <*> Gen.bool

runLeadSmemKernel ::
  forall m e.
  ( Monad m,
    CmdSync m,
    CmdCond m e,
    CmdRange m e,
    CmdWhile m e,
    CmdRef m e,
    JanusTyped e Int64,
    JanusTyped e Double,
    JanusTyped e Bool,
    CmdSharedMem m e,
    CmdStorable m e Double,
    MonadReader (CUDAThreadInfo e) m,
    ExpIntegralCast e Int32 Int64,
    ExpBits e Int64,
    ExpEq e Int64,
    ExpOrd e Int64,
    Num (e Int32),
    Num (e Int64),
    Fractional (e Double)
  ) =>
  LeadSmemSpec ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  m ()
runLeadSmemKernel spec pBuf pOut = do
  ti <- ask
  let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
      tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
      bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
      gid = bid * bdim + tid
      nBlk = fromIntegral (lsBlockX spec) :: e Int64
      nTot = fromIntegral (lsGridX spec * lsBlockX spec) :: e Int64
  -- Phase 1: Optional lead-thread while/range loop over pBuf[0..iters-1] + broadcast
  whenM_ (bid `eq` 0) $
    whenM_ (tid `eq` 0) $ do
      if lsUseLeadWhile spec
        then do
          iRef <- newRef (0 :: e Int64)
          accRef <- newRef (1.0 :: e Double)
          whileM true $ \cont -> do
            i <- readRef iRef
            ifThenElseM_
              (i `lt` fromIntegral (lsLeadIters spec))
              ( do
                  let idx = iand i (nTot - 1)
                  v <- peekElemOff pBuf idx
                  a <- readRef accRef
                  pokeElemOff pBuf (v + a) idx
                  writeRef accRef (a + 0.5)
                  writeRef iRef (i + 1)
              )
              (writeRef cont false)
        else
          rangeM 0 (fromIntegral (lsLeadIters spec) :: e Int64) $ \i -> do
            let idx = iand i (nTot - 1)
            v <- peekElemOff pBuf idx
            pokeElemOff pBuf (v + 1.0) idx
  syncGrid
  -- Phase 2: Two sequential shared-memory scopes testing arena coloring & release barriers
  withSharedArray (Proxy @4) $ \(sm1 :: e (Ptr Double)) -> do
    v <- peekElemOff pBuf gid
    pokeElemOff sm1 (v * 2.0 + 0.25) tid
    syncBlock
    let nbr = iand (tid + 1) (nBlk - 1)
    s1 <- peekElemOff sm1 nbr
    pokeElemOff pOut s1 gid
    syncBlock
  if lsUseTwoSmem spec
    then
      withSharedArray (Proxy @4) $ \(sm2 :: e (Ptr Double)) -> do
        -- Thread-guarded load sinking + broadcast pattern
        whenM_ (tid `eq` 0) $ do
          v0 <- peekElemOff pBuf (bid * bdim)
          pokeElemOff sm2 (v0 + 3.0) (0 :: e Int64)
        syncBlock
        bcast <- peekElemOff sm2 (0 :: e Int64)
        if lsSinkLoad spec
          then whenM_ (tid `eq` 0) $ do
            o <- peekElemOff pOut gid
            pokeElemOff pOut (o + bcast) gid
          else do
            o <- peekElemOff pOut gid
            pokeElemOff pOut (o + bcast) gid
        syncBlock
    else pure ()

hprop_sync_opt_lead_loop_and_smem_coloring :: Property
hprop_sync_opt_lead_loop_and_smem_coloring = withTests 45 . property $ do
  spec <- forAll genLeadSmemSpec
  let nTot = lsGridX spec * lsBlockX spec
  initBuf <- forAll (Gen.list (Range.singleton nTot) (fromIntegral <$> Gen.int (Range.linear (-4) 4)))
  let lcfg =
        CUlaunchConfig
          (fromIntegral (lsGridX spec))
          1
          1
          (fromIntegral (lsBlockX spec))
          1
          1
          0
          (CUstream nullPtr)
      hints =
        SyncOptHints
          { sohKnownGridDimX = if lsKnownDims spec then Just (lsGridX spec) else Nothing,
            sohMaxGridDimX = Just (lsGridX spec),
            sohKnownBlockDimX = if lsKnownDims spec then Just (lsBlockX spec) else Nothing,
            sohDisjointParams = True,
            sohSmemBudget = 16384
          }
      runOnce useOpt useNP =
        allocaAligned @Double nTot $ \pBuf ->
          allocaAligned @Double nTot $ \pOut -> do
            forM_ (zip [0 ..] initBuf) $ \(i, v) -> FS.pokeElemOff pBuf i v
            forM_ [0 .. nTot - 1] $ \i -> FS.pokeElemOff pOut i (0.0 :: Double)
            let act =
                  if useOpt
                    then
                      withCSEWithFeatures
                        (mkCUDAFeatureMapWithHints cudaSM80 hints)
                        (runLeadSmemKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu) spec)
                        (CUDADejaFu pBuf)
                        (CUDADejaFu pOut)
                    else
                      runLeadSmemKernel @CUDADejaFuM @CUDADejaFu spec (CUDADejaFu pBuf) (CUDADejaFu pOut)
            eRes <-
              if useNP
                then (\(r, _, _) -> r) <$> launchCUDADejaFuMWith roundRobinSchedNP defaultMemType () lcfg act
                else fst <$> launchCUDADejaFuM lcfg act
            outB <- VS.generateM nTot (FS.peekElemOff pBuf)
            outO <- VS.generateM nTot (FS.peekElemOff pOut)
            pure (eRes, VS.concat [outB, outO])
  (rRaw, vRaw) <- evalIO (runOnce False False)
  (rOptRR, vOptRR) <- evalIO (runOnce True False)
  (rOptNP, vOptNP) <- evalIO (runOnce True True)
  case (rRaw, rOptRR, rOptNP) of
    (Right (), Right (), Right ()) -> do
      assert (approxVecD 1e-10 vRaw vOptRR)
      assert (approxVecD 1e-10 vRaw vOptNP)
    other -> do
      annotate ("SyncOpt Lead/Smem DejaFu failure: " <> show other)
      failure

-- | Regression property suite catching Phase-2 CSE/LICM & DagWalk bugs:
-- 0-trip dynamic loop OOB EIndex/EReadMTab LICM, EIf-before-straight-line
-- sharing, sibling EReduce single LICM hoist, and STContractUpdate/STAtomicAddMTab
-- MTab read tracking in ExprSummary.
hprop_cse_phase2_soundness_regressions :: Property
hprop_cse_phase2_soundness_regressions = withTests 40 . property $ do
  x0 <- forAll $ VS.fromList <$> Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-3.0) 3.0))
  x1 <- forAll $ VS.fromList <$> Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-3.0) 3.0))
  let hIn =
        Map.fromList
          [ ("x0", HostInput (six @(IxFin 8)) x0),
            ("x1", HostInput (six @(IxFin 8)) x1)
          ]
      sh8 = six @(IxFin 8)
      shDyn = six @(IxDyn "m")
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
      inDyn = mkInput "xd" shDyn

  -- 1. 0-trip dynamic loop with EIndex at index 0 inside an invariant expression:
  -- When m == 0, hoisting (inDyn ! 0) out of NFor (IxDyn "m") would read OOB!
  let zeroTripNode :: RawNode VoidS (IxDyn "m") Double
      zeroTripNode =
        withFresh emptyScope $ \b _ ->
          let ix0 = RIxFromOrd shDyn (mkLit (0 :: Int64))
              invRead = mkIndex (sinkClosedNode inDyn) ix0
              redBody =
                withFresh emptyScope $ \bK _ ->
                  mkReduce
                    (reifyMonoidChoice MonSum)
                    sh8
                    bK
                    (mkBinOp BAdd (mkIndex (sinkClosedNode inDyn) ix0) (mkIndex (sinkClosedNode in0) (RIxVar (nameOf bK) sh8)))
           in mkFor shDyn b (mkBinOp BAdd invRead (sinkClosedExpr redBody))
      zeroTripCSE = cseRawNode zeroTripNode
      dEnv0 = Map.singleton "m" 0
      hIn0 = Map.insert "xd" (HostInput shDyn (VS.empty :: VS.Vector Double)) hIn
  either (\e -> annotate ("zeroTrip verify: " <> e) >> failure) pure (verifyRawNode zeroTripCSE)
  rZ0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode dEnv0 hIn0 zeroTripNode)
  rZ1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode dEnv0 hIn0 zeroTripCSE)
  VS.length rZ0 === 0
  VS.length rZ1 === 0

  -- 2. EIf-before-straight-line sharing: EIf c (big + 1) 0 + big must remain
  -- sound and idempotent under CSE.
  let eifShareNode :: RawNode VoidS (IxFin 8) Double
      eifShareNode =
        withFresh emptyScope $ \b _ ->
          let ix = RIxVar (nameOf b) sh8
              v0 = mkIndex (sinkClosedNode in0) ix
              v1 = mkIndex (sinkClosedNode in1) ix
              big = mkUnOp USin (mkBinOp BAdd (mkBinOp BMul v0 v0) (mkBinOp BMul v1 v1))
              cond = mkCmp CGt v0 (mkLit (0.0 :: Double))
           in mkFor sh8 b (mkBinOp BAdd (mkIf cond (mkBinOp BAdd big (mkLit 1.0)) (mkLit 0.0)) big)
      eifCSE = cseRawNode eifShareNode
  either (\e -> annotate ("eifShare verify: " <> e) >> failure) pure (verifyRawNode eifCSE)
  rawNodeDigest (cseRawNode eifCSE) === rawNodeDigest eifCSE
  rE0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn eifShareNode)
  rE1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn eifCSE)
  assert (approxVecD 1e-12 rE0 rE1)

  -- 3. Sibling EReduce LICM: two sibling EReduces sharing the same outer-invariant
  -- expression should both share a single hoisted binding and preserve semantics.
  let sibRedNode :: RawNode VoidS (IxFin 8) Double
      sibRedNode =
        withFresh emptyScope $ \bI sc1 ->
          let ixI = RIxVar (nameOf bI) sh8
              invE = mkUnOp UExp (mkUnOp USin (mkIndex (sinkClosedNode in0) ixI))
              red1 =
                withFresh sc1 $ \bK _ ->
                  mkReduce (reifyMonoidChoice MonSum) sh8 bK (mkBinOp BMul (sinkExpr invE) (mkIndex (sinkClosedNode in1) (RIxVar (nameOf bK) sh8)))
              red2 =
                withFresh sc1 $ \bK _ ->
                  mkReduce (reifyMonoidChoice MonSum) sh8 bK (mkBinOp BAdd (sinkExpr invE) (mkIndex (sinkClosedNode in1) (RIxVar (nameOf bK) sh8)))
           in mkFor sh8 bI (mkBinOp BAdd red1 red2)
      sibCSE = cseRawNode sibRedNode
  either (\e -> annotate ("sibRed verify: " <> e) >> failure) pure (verifyRawNode sibCSE)
  rawNodeDigest (cseRawNode sibCSE) === rawNodeDigest sibCSE
  rS0 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn sibRedNode)
  rS1 <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn sibCSE)
  assert (approxVecD 1e-11 rS0 rS1)

  -- 4. DagWalk.exprSummaryAlg tracks MTab reads in STAtomicAddMTab
  let atomicExpr :: RawExpr VoidS Double
      atomicExpr =
        withFresh emptyScope $ \bTab _ ->
          let tNm = nameOf bTab
              stms =
                [ STNewMTab tNm sh8 in0,
                  STAtomicAddMTab tNm sh8 (RIxConst 0 sh8) (mkLit (1.0 :: Double))
                ]
              resE = mkReadMTab tNm sh8 (RIxConst 0 sh8)
           in mkRunSTScalar (STProgram stms (RawExprS resE))
      stSum = analyzeExprSummary emptyDimEnv atomicExpr
  esHasRunST stSum === True
  esHasMemOrCtrl stSum === True
  -- Also verify an STAtomicAddMTab referencing an outer MTab records it in esReadMTabs
  let outerAtomicReads =
        withFresh emptyScope $ \bOuterTab _ ->
          let tOuter = nameOf bOuterTab
              e :: RawExpr VoidS Double
              e =
                mkRunSTScalar
                  ( STProgram
                      [STAtomicAddMTab tOuter sh8 (RIxConst 0 sh8) (mkLit (1.0 :: Double))]
                      (RawExprS (mkLit (0.0 :: Double)))
                  )
           in IS.member (nameId tOuter) (esReadMTabs (analyzeExprSummary emptyDimEnv e))
  outerAtomicReads === True

-- | Soundness of 'DagWalk.analyzeExprSummary' against 'RefEval', plus
-- depth-30 diamond DAG sharing / non-blowup tests for 'liftScopedNodes',
-- 'canonicalizeForILP', 'lowerSymbolicKernelContracts', and memoized
-- 'verifyRawNode'.
hprop_dagwalk_summary_and_diamond_sharing :: Property
hprop_dagwalk_summary_and_diamond_sharing = withTests 40 . property $ do
  eSpec <- forAll (genExprSpec 3 True False)
  hIn <- forAllHostInputs1D
  let sh8 = six @(IxFin 8)
      in0 = mkInput "x0" sh8
      in1 = mkInput "x1" sh8
  -- 1. DagWalk.analyzeExprSummary soundness against RefEval
  withFresh emptyScope $ \bIx sc1 -> do
    let ixNm = nameOf bIx
        ixId = nameId ixNm
        expr = compileExprSpec sc1 sh8 ixNm in0 in1 eSpec
        summ = analyzeExprSummary emptyDimEnv expr
    -- If esFreeIx does not mention ixId, evaluating at ix=0 vs ix=7 must agree!
    if not (IS.member ixId (esFreeIx summ))
      then do
        let r0 = evalRefExpr emptyDimEnv hIn (IM.singleton ixId 0) IM.empty expr
            r7 = evalRefExpr emptyDimEnv hIn (IM.singleton ixId 7) IM.empty expr
        case (r0, r7) of
          (Right v0, Right v7) -> assert (approxDouble 1e-12 v0 v7)
          (Left _, Left _) -> pure ()
          other -> annotate ("freeIx mismatch: " <> show other) >> failure
      else pure ()
    -- If esUnsafeSpec is False and esHasMemOrCtrl is False, evaluation on finite inputs must not trap!
    if not (esUnsafeSpec summ) && not (esHasMemOrCtrl summ)
      then case evalRefExpr emptyDimEnv hIn (IM.singleton ixId 0) IM.empty expr of
        Right _ -> pure ()
        Left tr -> annotate ("unexpected trap on safe ExprSummary: " <> show tr) >> failure
      else pure ()

  -- 2. Depth-30 diamond DAG: 2^30 paths if unmemoized, O(30) with Merkle DAG sharing!
  let buildDiamond :: Int -> RawNode VoidS (IxFin 8) Double -> RawNode VoidS (IxFin 8) Double
      buildDiamond 0 nd = nd
      buildDiamond k nd =
        let nxt =
              withFresh emptyScope $ \b _ ->
                let ix = RIxVar (nameOf b) sh8
                    v = mkIndex (sinkClosedNode nd) ix
                 in mkFor sh8 b (mkBinOp BMul (mkLit (0.5 :: Double)) (mkBinOp BAdd v v))
         in buildDiamond (k - 1) nxt
      diamond30 = buildDiamond 30 in0
      lifted30 = liftScopedNodes diamond30
      canon30 = canonicalizeForILP lifted30
      sym30 = lowerSymbolicKernelContracts canon30
  either (\e -> annotate ("diamond30 verify: " <> e) >> failure) pure (verifyRawNode diamond30)
  either (\e -> annotate ("lifted30 verify: " <> e) >> failure) pure (verifyRawNode lifted30)
  either (\e -> annotate ("canon30 verify: " <> e) >> failure) pure (verifyRawNode canon30)
  either (\e -> annotate ("sym30 verify: " <> e) >> failure) pure (verifyRawNode sym30)
  rOrig <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn diamond30)
  rSym <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn sym30)
  assert (approxVecD 1e-10 rOrig rSym)
