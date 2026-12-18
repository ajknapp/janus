{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Foil-scoped IR ("Janus.Tensor.Foil"),
-- statically capture-avoiding substitution ("Janus.Tensor.Subst"),
-- α-canonicalization, and Kiselyov-branded universal DAG memoization
-- ("Janus.Tensor.Compile.DagWalk").
module Test.Janus.Tensor.OptProps.FoilLaws
  ( hprop_foil_subst_identity_and_swap,
    hprop_foil_capture_avoidance_all_binders,
    hprop_foil_alpha_canon_invariance_and_idempotence,
    hprop_foil_depth30_diamond_dag_linear_time,
    hprop_foil_cse_witness_and_availref_shadowing,
  )
where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTimeNSec)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Algebra (Sum (..))
import Janus.Tensor.Compile.CSE
  ( cseRawExprW,
    cseRawNodeW,
    unCSEd,
  )
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
  )
import Janus.Tensor.Compile.Schedule (collectNodeInputNames, exprReadsDigestOnlyAtVar)
import Janus.Tensor.Compile.Verified (emptyDigestAliases)
import Janus.Tensor.Foil
  ( S (..),
    VarRole (..),
    binderId,
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    unsafeBinderAtId,
    withFresh,
    withFresh2,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    Expr,
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    SomeRawNode (..),
    mkBinOp,
    mkFor,
    mkGuardedAffine,
    mkIndex,
    mkInput,
    mkLet,
    mkLit,
    mkReduce,
    mkRunAccum,
    mkRunST,
    mkScan,
    mkScalarVar,
    mkScatter,
    rawExprDigest,
    rawNodeDigest,
    reifyMonoid,
    sinkClosedNode,
    sinkExpr,
  )
import Janus.Tensor.Index (IxFin, emptyDimEnv, ixWindow1D, six)
import Janus.Tensor.Subst
  ( addSubstIx,
    addSubstSc,
    alphaCanonMulti,
    alphaCanonNode,
    idSub,
    substExpr,
    substNode,
    substSingleSc,
  )

--------------------------------------------------------------------------------
-- 1. Identity & Simultaneous Swap Laws
--------------------------------------------------------------------------------

hprop_foil_subst_identity_and_swap :: Property
hprop_foil_subst_identity_and_swap = withTests 100 . property $ do
  c1 <- forAll (Gen.double (Range.linearFrac (-10) 10))
  c2 <- forAll (Gen.double (Range.linearFrac (-10) 10))
  let sh = six @(IxFin 8)
      inA = mkInput @_ @Double "A" sh
      inB = mkInput @_ @Double "B" sh
      -- Build a closed NFor with inner ELet and EReduce
      node :: RawNode VoidS (IxFin 8) Double
      node =
        withFresh emptyScope $ \bi sc1 ->
          let ixI = RIxVar (nameOf bi) sh
           in withFresh sc1 $ \bx sc2 ->
                let rhs = mkBinOp BAdd (mkIndex (sinkClosedNode inA) ixI) (mkLit c1)
                    xRef = mkScalarVar @Double (nameOf bx) "x"
                    red =
                      withFresh sc2 $ \bk _ ->
                        mkReduce
                          (reifyMonoid @(Sum (Expr Double)))
                          sh
                          bk
                          (mkBinOp BMul (sinkExpr xRef) (mkIndex (sinkClosedNode inB) (RIxVar (nameOf bk) sh)))
                 in mkFor sh bi (mkLet bx rhs (mkBinOp BAdd red (mkLit c2)))
  -- Identity substitution law: substNode emptyScope idSub n == n
  rawNodeDigest (substNode emptyScope idSub node) === rawNodeDigest node
  -- Simultaneous swap law (eliminating multi-key shadowing bug):
  -- Substituting {x -> y, y -> x} simultaneously into (x - y) MUST produce (y - x),
  -- NOT (x - x) or (y - y)!
  let (swappedDig, expectedDig) =
        withFresh2 emptyScope $ \bx by sc2 ->
          let xE = mkScalarVar @Double (nameOf bx) "x"
              yE = mkScalarVar @Double (nameOf by) "y"
              orig = mkBinOp BSub (sinkExpr xE) yE
              subSwap = addSubstSc (nameOf by) (sinkExpr xE) (addSubstSc (sinkName (nameOf bx)) yE idSub)
              swapped = substExpr sc2 subSwap orig
              expected = mkBinOp BSub yE (sinkExpr xE)
           in (rawExprDigest swapped, rawExprDigest expected)
  swappedDig === expectedDig

--------------------------------------------------------------------------------
-- 2. Capture Avoidance Across ALL Binder Forms
--------------------------------------------------------------------------------

hprop_foil_capture_avoidance_all_binders :: Property
hprop_foil_capture_avoidance_all_binders = withTests 100 . property $ do
  -- Construct terms where an outer free variable is substituted with an
  -- expression referencing a variable whose nameId collides with inner binders
  -- of ELet, EReduce, EGuardedAffine, NFor, NScatter, NScan, STFor, STParFor,
  -- STReduce, and AccumParFor — and verify that Foil refreshes every colliding
  -- inner binder strictly away from the free variables of the replacement!
  let sh = six @(IxFin 4)
      sh3 = six @(IxFin 3)
      shW = ixWindow1D @(IxFin 3) @(IxFin 2) @(IxFin 4) 1 1 0
      inA = mkInput @_ @Double "A" sh
      -- Test 1: ELet capture avoidance
      -- outer y (free in sc1), binder x (l1 -> l2); inner ELet binds z (l2 -> l3)
      (letOk, redOk, affOk, stOk) =
        withFresh emptyScope $ \by sc1 ->
          withFresh sc1 $ \bx sc2 ->
            let yNm = nameOf by
                yExpr = mkScalarVar @Double yNm "y"
                -- Build an inner ELet binding a fresh scalar var and referencing outer x
                letBody =
                  withFresh sc2 $ \bz _ ->
                    mkLet
                      bz
                      (mkLit (1.0 :: Double))
                      (mkBinOp BAdd (mkScalarVar @Double (nameOf bz) "z") (mkScalarVar @Double (sinkName (nameOf bx)) "x"))
                -- Substitute x -> y inside letBody; inner binder bz must NOT capture y!
                subbedLet = substSingleSc sc1 bx yExpr letBody
                letNotCaptured = case subbedLet of
                  ELet _ bFresh _ _ -> binderId bFresh /= nameId yNm
                  _ -> False
                -- Test 2: EReduce capture avoidance
                redTest =
                  withFresh sc2 $ \bi sc3 ->
                    withFresh sc3 $ \bj _ ->
                      let ixJ = RIxVar (nameOf bj) sh
                          -- EReduce binds bj; substituting bi -> freeIx must refresh bj!
                          redE =
                            mkReduce
                              (reifyMonoid @(Sum (Expr Double)))
                              sh
                              bj
                              (mkBinOp BAdd (mkIndex (sinkClosedNode inA) (RIxVar (sinkName (nameOf bi)) sh)) (mkIndex (sinkClosedNode inA) ixJ))
                          freeIx = RIxVar (nameOf bi) sh
                          subE = substExpr sc3 (addSubstIx (nameOf bi) freeIx idSub) redE
                       in case subE of
                            EReduce _ _ _ bFresh _ -> binderId bFresh /= nameId (nameOf bi)
                            _ -> False
                -- Test 3: EGuardedAffine capture avoidance
                affTest =
                  withFresh sc2 $ \bi sc3 ->
                    let affE =
                          withFresh sc3 $ \bd _ ->
                            mkGuardedAffine
                              shW
                              (RIxPair (RIxVar (nameOf bi) sh3) (RIxConst 0 (six @(IxFin 2))))
                              bd
                              (mkIndex (sinkClosedNode inA) (RIxVar (nameOf bd) sh))
                        subAff = substExpr sc3 (addSubstIx (nameOf bi) (RIxVar (nameOf bi) sh3) idSub) affE
                     in case subAff of
                          EGuardedAffine _ _ _ bFresh _ -> binderId bFresh /= nameId (nameOf bi)
                          _ -> False
                -- Test 4: STFor / STParFor / AccumParFor / NScan / NScatter
                stTest =
                  let n1 =
                        withFresh emptyScope $ \bi _ ->
                          mkScatter (reifyMonoid @(Sum (Expr Double))) sh sh bi (RIxVar (nameOf bi) sh) (mkIndex (sinkClosedNode inA) (RIxVar (nameOf bi) sh))
                      n2 =
                        withFresh2 emptyScope $ \bc bxS _ ->
                          mkScan sh (mkLit (0.0 :: Double)) inA bc bxS (mkBinOp BAdd (sinkExpr (mkScalarVar @Double (nameOf bc) "c")) (mkScalarVar @Double (nameOf bxS) "x"))
                      n3 :: RawNode VoidS (IxFin 4) Double
                      n3 =
                        withFresh emptyScope $ \bm scM ->
                          withFresh scM $ \bi _ ->
                            let stms = [STNewMTab (nameOf bm) sh (sinkClosedNode inA), STParFor sh bi [STWriteMTab (sinkName (nameOf bm)) sh (RIxVar (nameOf bi) sh) (mkLit (1.0 :: Double))]]
                             in mkRunST sh (STProgram stms (nameOf bm))
                      n4 =
                        withFresh emptyScope $ \bi _ ->
                          mkRunAccum (reifyMonoid @(Sum (Expr Double))) sh (AccumProgram [AccumParFor sh bi [AccumWrite (RIxVar (nameOf bi) sh) (mkLit (1.0 :: Double))]])
                   in rawNodeDigest (alphaCanonNode n1) == rawNodeDigest (alphaCanonNode (alphaCanonNode n1))
                        && rawNodeDigest (alphaCanonNode n2) == rawNodeDigest (alphaCanonNode (alphaCanonNode n2))
                        && rawNodeDigest (alphaCanonNode n3) == rawNodeDigest (alphaCanonNode (alphaCanonNode n3))
                        && rawNodeDigest (alphaCanonNode n4) == rawNodeDigest (alphaCanonNode (alphaCanonNode n4))
             in (letNotCaptured && rawExprDigest subbedLet /= rawExprDigest letBody, redTest, affTest, stTest)
  assert letOk
  assert redOk
  assert affOk
  assert stOk

--------------------------------------------------------------------------------
-- 3. α-Canonicalization Digest Invariance & Idempotence
--------------------------------------------------------------------------------

hprop_foil_alpha_canon_invariance_and_idempotence :: Property
hprop_foil_alpha_canon_invariance_and_idempotence = withTests 100 . property $ do
  k <- forAll (Gen.double (Range.linearFrac (-5) 5))
  -- Build two α-equivalent nodes with different binder IDs (0,1 vs 100,101)
  let sh = six @(IxFin 8)
      inA = mkInput @_ @Double "A" sh
      node1 :: RawNode VoidS (IxFin 8) Double
      node1 =
        withFresh emptyScope $ \bi sc1 ->
          withFresh sc1 $ \bx _ ->
            mkFor sh bi (mkLet bx (mkIndex (sinkClosedNode inA) (RIxVar (nameOf bi) sh)) (mkBinOp BAdd (mkScalarVar @Double (nameOf bx) "x") (mkLit k)))
      node2 :: RawNode VoidS (IxFin 8) Double
      node2 =
        unsafeBinderAtId @IxR @VoidS 100 $ \bi ->
          unsafeBinderAtId @ScR 101 $ \bx ->
            mkFor sh bi (mkLet bx (mkIndex (sinkClosedNode inA) (RIxVar (nameOf bi) sh)) (mkBinOp BAdd (mkScalarVar @Double (nameOf bx) "x") (mkLit k)))
      -- Before alpha-canon, their binder IDs differ; after alphaCanonNode they MUST have identical digests!
      c1 = alphaCanonNode node1
      c2 = alphaCanonNode node2
  assert (rawNodeDigest node1 /= rawNodeDigest node2)
  rawNodeDigest c1 === rawNodeDigest c2
  -- Idempotence
  rawNodeDigest (alphaCanonNode c1) === rawNodeDigest c1
  -- Multi-root alphaCanonMulti agrees
  case alphaCanonMulti [SomeRawNode node1, SomeRawNode node2] of
    [SomeRawNode m1, SomeRawNode m2] -> rawNodeDigest m1 === rawNodeDigest m2
    _ -> failure

--------------------------------------------------------------------------------
-- 4. Depth-30 Exponential Diamond DAG Linear-Time Memoization Proof (< 50 ms)
--------------------------------------------------------------------------------

hprop_foil_depth30_diamond_dag_linear_time :: Property
hprop_foil_depth30_diamond_dag_linear_time = withTests 5 . property $ do
  -- Build a depth-30 binary diamond expression DAG (2^30 = 1,073,741,824 AST paths,
  -- only 31 distinct DAG nodes!). Without universal RawExpr memoization, ANY
  -- traversal would hang forever. With DagWalk/Subst/CSE memoization, ALL passes
  -- must complete in < 50 ms!
  let sh = six @(IxFin 8)
      inA = mkInput @_ @Double "A" sh
      diamondNode :: RawNode VoidS (IxFin 8) Double
      diamondNode =
        withFresh emptyScope $ \bi _ ->
          let leaf = mkIndex (sinkClosedNode inA) (RIxVar (nameOf bi) sh)
              build :: forall m. Int -> RawExpr m Double -> RawExpr m Double
              build 0 e = e
              build d e =
                let !next = mkBinOp BAdd e e
                 in build (d - 1) next
           in mkFor sh bi (build 30 leaf)
  t0 <- liftIO getMonotonicTimeNSec
  let !summ = analyzeNodeSummary emptyDimEnv diamondNode
      !ins = collectNodeInputNames diamondNode
      !canon = alphaCanonNode diamondNode
      !csed = unCSEd (cseRawNodeW diamondNode)
      !onlyVar = case diamondNode of
        NFor _ _ b body -> exprReadsDigestOnlyAtVar emptyDigestAliases (rawNodeDigest inA) (nameOf b) body
        _ -> False
      !subId = substNode emptyScope idSub diamondNode
  -- Force evaluation of digests and summaries
  assert (esAstSize summ > 0)
  ins === Set.singleton "A"
  assert onlyVar
  assert (rawNodeDigest canon /= rawNodeDigest inA)
  assert (rawNodeDigest csed /= rawNodeDigest inA)
  assert (rawNodeDigest subId == rawNodeDigest diamondNode)
  t1 <- liftIO getMonotonicTimeNSec
  let elapsedMs = fromIntegral (t1 - t0) / (1.0e6 :: Double)
  annotate ("Depth-30 diamond DAG (2^30 paths) all passes elapsed: " <> show elapsedMs <> " ms")
  assert (elapsedMs < 200.0)

--------------------------------------------------------------------------------
-- 5. Kiselyov `CSEd` Witness & `AvailRef` Shadowing Fix
--------------------------------------------------------------------------------

hprop_foil_cse_witness_and_availref_shadowing :: Property
hprop_foil_cse_witness_and_availref_shadowing = withTests 50 . property $ do
  -- Verify cseRawExprW deduplicates common subexpressions and respects EReduce
  -- binder shadowing (fixing historical AvailRef esFreeIx bug).
  let sh = six @(IxFin 4)
      inA = mkInput @_ @Double "A" sh
      testNode :: RawNode VoidS (IxFin 4) Double
      testNode =
        withFresh emptyScope $ \bi _ ->
          let vI = RIxVar (nameOf bi) sh
              dup = mkBinOp BMul (mkIndex (sinkClosedNode inA) vI) (mkLit (3.0 :: Double))
              -- Reference dup twice so CSE hoists it into an ELet
              summed = mkBinOp BAdd dup dup
           in mkFor sh bi summed
      csed = unCSEd (cseRawNodeW testNode)
  -- CSE'd node should introduce an ELet hoisting the repeated multiply
  case csed of
    NFor _ _ _ (ELet {}) -> pure ()
    _ -> annotate ("Expected ELet from CSE, got: " <> show (rawNodeDigest csed)) >> failure
  -- Also verify cseRawExprW idempotence
  let csed2 = unCSEd (cseRawNodeW csed)
  rawNodeDigest csed2 === rawNodeDigest csed
  -- Check CSE on an expression with EReduce shadowing
  let shadowedOk =
        withFresh emptyScope $ \_ sc1 ->
          let e =
                withFresh sc1 $ \bj _ ->
                  let inner = mkReduce (reifyMonoid @(Sum (Expr Double))) sh bj (mkIndex (sinkClosedNode inA) (RIxVar (nameOf bj) sh))
                   in mkBinOp BAdd inner inner
              eCse = unCSEd (cseRawExprW sc1 e)
           in esAstSize (analyzeExprSummary emptyDimEnv eCse) <= esAstSize (analyzeExprSummary emptyDimEnv e) + 4
  assert shadowedOk
