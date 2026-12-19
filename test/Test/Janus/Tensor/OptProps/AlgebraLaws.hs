{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog algebraic law tests for "Janus.Tensor.Compile.Algebra.Lattice",
-- "Janus.Tensor.Compile.Algebra.GaloisT", "Janus.Tensor.Compile.DagWalk",
-- "Janus.Tensor.Compile.Verified", and "Janus.Tensor.Compile.Layout".
module Test.Janus.Tensor.OptProps.AlgebraLaws
  ( hprop_semilattice_join_lower_laws,
    hprop_semilattice_meet_upper_laws,
    hprop_full_lattice_absorption_and_widening_laws,
    hprop_tropical_semiring_and_fixpoint_laws,
    hprop_galois_interval_adjunction_and_soundness,
    hprop_galois_affine_interval_soundness,
    hprop_interval_boundary_overflow_soundness,
    hprop_topped_non_aliasing_exact_eq,
    hprop_galois_transformers_laws,
    hprop_alias_table_acyclicity_and_compression,
    hprop_verified_topo_clusters_laws,
    hprop_layout_addr_mask_isomorphism,
    hprop_layout_bijection_and_host_embedded_equiv,
    hprop_layout_validation_laws,
    hprop_layout_and_loop_schedule_phase3_regressions,
  )
where

import Control.Monad (forM_)
import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.Functor.Identity (Identity (..))
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Compile.Algebra.GaloisT
  ( GaloisId (..),
    GaloisM (..),
    MemoGT (..),
    evalMemoGT,
    liftMemoGT,
    memoGT,
    runMemoGTWith,
  )
import Janus.Tensor.Compile.Algebra.Lattice
  ( AffineForm (..),
    AffineInterval,
    AliasError (..),
    BoundedSet,
    ConcInts (..),
    Flat (..),
    GaloisConnection (..),
    Interval (IntClosed, IntEmpty, IntTop),
    Join (..),
    LatPair (..),
    Lower (..),
    MapJoin (..),
    MaxPlus (..),
    Meet (..),
    MinPlus (..),
    Residency (..),
    SyncHazard (..),
    ThreeVal (..),
    Topped (..),
    TropicalSemiring (..),
    Upper (..),
    Widening (..),
    abstractSet,
    affineAdd,
    affineEval,
    affineScale,
    affineSub,
    aiAdd,
    aiAffine,
    aiConst,
    aiInterval,
    aiReduce,
    aiRefineEq,
    aiRefineGe,
    aiRefineGt,
    aiRefineLe,
    aiRefineLt,
    aiScale,
    aiSub,
    aiVar,
    aliasFromMapChecked,
    aliasToMap,
    bsetFromList,
    bsetMember,
    compareTopped,
    concLeq,
    concMember,
    concretizeInterval,
    emptyAliases,
    exactEq,
    fromExact,
    gfp,
    insertAlias,
    insertAliasOrKeep,
    intAdd,
    intClosed,
    intDisjoint,
    intMember,
    intMulConst,
    intRange,
    intSingleton,
    intSub,
    intWidth,
    leqJoin,
    leqMeet,
    lfp,
    lfpWiden,
    mayEq,
    mkAffineInterval,
    resolveCanon,
    resolveKey,
    threeAnd,
    threeNot,
    threeOr,
    unCanonKey,
    unionAliases,
  )
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    defaultCPUProfile,
    gtx1650TiProfile,
  )
import Janus.Tensor.Compile.DagWalk (ExprSummary (..))
import Janus.Tensor.Compile.Layout
  ( DiagKind (..),
    DiagMode (..),
    HilbertMode (..),
    InterleaveStyle (..),
    LayoutAddr (..),
    LayoutAddrE (..),
    LayoutAddrMask (..),
    LayoutError (..),
    LayoutLevelSpec (..),
    MortonMode (..),
    PadSpec (..),
    TensorLayout (..),
    TriOrder (..),
    evalLayoutAddr,
    evalLayoutAddrE,
    evalLayoutDecode,
    evalLayoutDecodeE,
    evalValidatedLayoutAddr,
    evalValidatedLayoutDecode,
    layoutInnermostUnitAxis,
    layoutPhysicalSize,
    rowMajorLayout,
    validateLayout,
    validatedLayoutPhysicalSize,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUContractionSched (..),
    CPUMicroSchedule (..),
    ClusterSchedule (..),
    GPUMicroSchedule (..),
    TileTraversalOrder (..),
    cpuContractionToMicro,
    cpuMicroToContraction,
    defaultCPUMicroSchedule,
    defaultGPUMicroSchedule,
    validateClusterSchedule,
  )
import Janus.Tensor.Compile.Verified
  ( CanonDigest,
    StepIdx (..),
    TopoError (..),
    emptyDigestAliases,
    resolveCanonDigest,
    topoClusterStepIndices,
    unTopoClusters,
    verifyTopoClusters,
  )
import Janus.Tensor.IR (mkInput, rawNodeDigest)
import Janus.Tensor.Index (SIx (SIxUnit))

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genSmallInt :: Gen Int
genSmallInt = Gen.int (Range.linear (-20) 20)

-- | Mix small ints with extreme boundary values (minBound, maxBound, +/-1).
genBoundaryInt :: Gen Int
genBoundaryInt =
  Gen.frequency
    [ (6, genSmallInt),
      (1, pure minBound),
      (1, pure (minBound + 1)),
      (1, pure (maxBound - 1)),
      (1, pure maxBound)
    ]

genInterval :: Gen Interval
genInterval =
  Gen.choice
    [ pure IntEmpty,
      pure IntTop,
      do
        a <- genBoundaryInt
        b <- genBoundaryInt
        pure (intClosed (min a b) (max a b))
    ]

genSmallInterval :: Gen Interval
genSmallInterval =
  Gen.choice
    [ pure IntEmpty,
      pure IntTop,
      do
        a <- genSmallInt
        b <- genSmallInt
        pure (intClosed (min a b) (max a b))
    ]

genAffineForm :: Gen AffineForm
genAffineForm =
  Gen.choice
    [ pure AffineBot,
      pure AffineTop,
      Affine <$> Gen.int (Range.linear (-4) 4) <*> genSmallInt
    ]

genAffineInterval :: Gen AffineInterval
genAffineInterval = mkAffineInterval <$> genInterval <*> genAffineForm

genTopped :: Gen a -> Gen (Topped a)
genTopped g = Gen.choice [pure Top, Exact <$> g]

genFlat :: Gen a -> Gen (Flat a)
genFlat g = Gen.choice [pure FlatBot, pure FlatTop, FlatVal <$> g]

genBoundedSet4 :: Gen (BoundedSet 4 Int)
genBoundedSet4 = bsetFromList <$> Gen.list (Range.linear 0 6) (Gen.int (Range.linear (-5) 5))

genThreeVal :: Gen ThreeVal
genThreeVal = Gen.enumBounded

genMaxPlus :: Gen (MaxPlus Int)
genMaxPlus = Gen.choice [pure NegInf, MaxPlus <$> genSmallInt]

genMinPlus :: Gen (MinPlus Int)
genMinPlus = Gen.choice [pure PosInf, MinPlus <$> genSmallInt]

genSyncHazard :: Gen SyncHazard
genSyncHazard = Gen.enumBounded

genResidency :: Gen Residency
genResidency = Gen.enumBounded

genLayoutAddrMask :: Gen LayoutAddrMask
genLayoutAddrMask = Gen.enumBounded

genExprSummary :: Gen ExprSummary
genExprSummary = do
  fi <- IS.fromList <$> Gen.list (Range.linear 0 3) (Gen.int (Range.linear 0 5))
  fs <- IS.fromList <$> Gen.list (Range.linear 0 3) (Gen.int (Range.linear 0 5))
  rr <- IS.fromList <$> Gen.list (Range.linear 0 2) (Gen.int (Range.linear 0 3))
  rm <- IS.fromList <$> Gen.list (Range.linear 0 2) (Gen.int (Range.linear 0 3))
  b1 <- Gen.bool
  b2 <- Gen.bool
  b3 <- Gen.bool
  b4 <- Gen.bool
  b5 <- Gen.bool
  b6 <- Gen.bool
  b7 <- Gen.bool
  b8 <- Gen.bool
  fl <- fromIntegral <$> Gen.int (Range.linear 0 20)
  tr <- fromIntegral <$> Gen.int (Range.linear 0 10)
  ast <- Gen.int (Range.linear 0 50)
  rp <- genMaxPlus
  pure
    ExprSummary
      { esFreeIx = fi,
        esFreeSc = fs,
        esReadRefs = rr,
        esReadMTabs = rm,
        esHasRunST = b1,
        esHasReduce = b2,
        esHasMemOrCtrl = b3,
        esUnsafeSpec = b4,
        esHasExpensiveOp = b5,
        esHasWhile = b6,
        esHasSwap = b7,
        esHasStencil = b8,
        esExtReads = Map.empty,
        esFlops = fl,
        esTranscFlops = tr,
        esAstSize = ast,
        esRegPressure = rp
      }

checkJoinLowerLaws :: (Eq a, Show a, Join a, Lower a) => Gen a -> PropertyT IO ()
checkJoinLowerLaws gen = do
  a <- forAll gen
  b <- forAll gen
  c <- forAll gen
  (a \/ b) \/ c === a \/ (b \/ c)
  a \/ b === b \/ a
  a \/ a === a
  lowerBound \/ a === a
  a \/ lowerBound === a
  assert (leqJoin a a)
  assert (leqJoin a (a \/ b))
  assert (leqJoin b (a \/ b))
  assert (leqJoin lowerBound a)

checkMeetUpperLaws :: (Eq a, Show a, Meet a, Upper a) => Gen a -> PropertyT IO ()
checkMeetUpperLaws gen = do
  a <- forAll gen
  b <- forAll gen
  c <- forAll gen
  (a /\ b) /\ c === a /\ (b /\ c)
  a /\ b === b /\ a
  a /\ a === a
  upperBound /\ a === a
  a /\ upperBound === a
  assert (leqMeet a a)
  assert (leqMeet (a /\ b) a)
  assert (leqMeet (a /\ b) b)
  assert (leqMeet a upperBound)

checkFullLatticeLaws :: (Eq a, Show a, Join a, Lower a, Meet a, Upper a) => Gen a -> PropertyT IO ()
checkFullLatticeLaws gen = do
  a <- forAll gen
  b <- forAll gen
  -- Absorption
  a \/ (a /\ b) === a
  a /\ (a \/ b) === a
  -- Order consistency
  leqJoin a b === leqMeet a b

checkWideningLaws :: (Eq a, Show a, Widening a) => Gen a -> PropertyT IO ()
checkWideningLaws gen = do
  a <- forAll gen
  b <- forAll gen
  assert (leqJoin a (widen a b))
  assert (leqJoin b (widen a b))

--------------------------------------------------------------------------------
-- 1. Semilattice, Full Lattice & Widening Laws
--------------------------------------------------------------------------------

hprop_semilattice_join_lower_laws :: Property
hprop_semilattice_join_lower_laws = withTests 100 . property $ do
  checkJoinLowerLaws genInterval
  checkJoinLowerLaws genAffineForm
  checkJoinLowerLaws genAffineInterval
  checkJoinLowerLaws (genFlat genSmallInt)
  checkJoinLowerLaws genBoundedSet4
  checkJoinLowerLaws genThreeVal
  checkJoinLowerLaws genMaxPlus
  checkJoinLowerLaws genSyncHazard
  checkJoinLowerLaws genResidency
  checkJoinLowerLaws genLayoutAddrMask
  checkJoinLowerLaws genExprSummary
  checkJoinLowerLaws (LatPair <$> genInterval <*> genSyncHazard)
  checkJoinLowerLaws (MapJoin . Map.fromList <$> Gen.list (Range.linear 0 4) ((,) <$> Gen.int (Range.linear 0 3) <*> genInterval))
  -- Topped is a Join-semilattice with Top as absorbing element
  a <- forAll (genTopped genSmallInt)
  b <- forAll (genTopped genSmallInt)
  c <- forAll (genTopped genSmallInt)
  (a \/ b) \/ c === a \/ (b \/ c)
  a \/ b === b \/ a
  a \/ a === a
  Top \/ a === Top
  -- Kleene De Morgan & involution
  t1 <- forAll genThreeVal
  t2 <- forAll genThreeVal
  threeNot (threeNot t1) === t1
  threeNot (threeAnd t1 t2) === threeOr (threeNot t1) (threeNot t2)
  threeNot (threeOr t1 t2) === threeAnd (threeNot t1) (threeNot t2)

hprop_semilattice_meet_upper_laws :: Property
hprop_semilattice_meet_upper_laws = withTests 100 . property $ do
  checkMeetUpperLaws genInterval
  checkMeetUpperLaws genAffineForm
  checkMeetUpperLaws genAffineInterval
  checkMeetUpperLaws (genFlat genSmallInt)
  checkMeetUpperLaws genBoundedSet4
  checkMeetUpperLaws genThreeVal
  checkMeetUpperLaws genMinPlus
  checkMeetUpperLaws genSyncHazard
  checkMeetUpperLaws genResidency
  checkMeetUpperLaws genLayoutAddrMask
  checkMeetUpperLaws (LatPair <$> genInterval <*> genResidency)

hprop_full_lattice_absorption_and_widening_laws :: Property
hprop_full_lattice_absorption_and_widening_laws = withTests 100 . property $ do
  checkFullLatticeLaws genInterval
  checkFullLatticeLaws genAffineForm
  checkFullLatticeLaws genAffineInterval
  checkFullLatticeLaws (genFlat genSmallInt)
  checkFullLatticeLaws genBoundedSet4
  checkFullLatticeLaws genThreeVal
  checkFullLatticeLaws genSyncHazard
  checkFullLatticeLaws genResidency
  checkFullLatticeLaws genLayoutAddrMask
  checkWideningLaws genInterval
  checkWideningLaws genAffineForm
  checkWideningLaws genAffineInterval
  checkWideningLaws (genFlat genSmallInt)
  checkWideningLaws genBoundedSet4
  checkWideningLaws genThreeVal
  checkWideningLaws genSyncHazard
  checkWideningLaws genResidency
  -- BoundedSet membership sanity
  x <- forAll (Gen.int (Range.linear (-5) 5))
  bs <- forAll genBoundedSet4
  case bs of
    _ | bsetMember x bs == DefinitelyTrue -> assert (leqJoin (bsetFromList [x]) bs)
    _ -> pure ()
  -- aiReduce interior operator laws (idempotent, reductive, monotone)
  ai1 <- forAll genAffineInterval
  ai2 <- forAll genAffineInterval
  aiReduce (aiReduce ai1) === aiReduce ai1
  assert (leqJoin (aiReduce ai1) ai1)
  if leqJoin ai1 ai2
    then assert (leqJoin (aiReduce ai1) (aiReduce ai2))
    else pure ()

hprop_tropical_semiring_and_fixpoint_laws :: Property
hprop_tropical_semiring_and_fixpoint_laws = withTests 100 . property $ do
  let checkTropical :: (Eq s, Show s, TropicalSemiring s) => Gen s -> PropertyT IO ()
      checkTropical gen = do
        a <- forAll gen
        b <- forAll gen
        c <- forAll gen
        tsPlus (tsPlus a b) c === tsPlus a (tsPlus b c)
        tsPlus a b === tsPlus b a
        tsPlus a a === a
        tsPlus tsZero a === a
        tsMul (tsMul a b) c === tsMul a (tsMul b c)
        tsMul tsOne a === a
        tsMul a tsOne === a
        tsMul tsZero a === tsZero
        tsMul a tsZero === tsZero
        tsMul a (tsPlus b c) === tsPlus (tsMul a b) (tsMul a c)
        tsMul (tsPlus a b) c === tsPlus (tsMul a c) (tsMul b c)
  checkTropical genMaxPlus
  checkTropical genMinPlus
  -- lfp / gfp / lfpWiden laws on finite SyncHazard & Interval
  cap <- forAll (Gen.int (Range.linear 0 5))
  let stepSync SyncIndependent = SyncThreadLocal
      stepSync x = x
  lfp stepSync === SyncThreadLocal
  gfp (\x -> if x == SyncBarrier then SyncThreadLocal else x) === SyncThreadLocal
  -- lfpWiden must NOT over-widen once a post-fixed point is reached
  let boundedStep iv = iv \/ intClosed 0 cap
  lfpWiden 0 boundedStep === intClosed 0 cap
  lfpWiden 2 boundedStep === intClosed 0 cap

--------------------------------------------------------------------------------
-- 2. Galois Connection Laws (`abstract` / `concretize`) & Boundary Soundness
--------------------------------------------------------------------------------

hprop_galois_interval_adjunction_and_soundness :: Property
hprop_galois_interval_adjunction_and_soundness = withTests 150 . property $ do
  xs <- forAll (Gen.set (Range.linear 0 8) genBoundaryInt)
  ys <- forAll (Gen.set (Range.linear 0 8) genBoundaryInt)
  iv <- forAll genInterval
  iv2 <- forAll genInterval
  let ax = abstract (ConcFin xs) :: Interval
  -- Extensiveness: S ⊆ concretize (abstract S) (including maxBound / minBound!)
  assert (concLeq xs (concretize ax))
  -- Exact Galois adjunction for ALL iv (including IntTop!)
  leqJoin ax iv === concLeq xs (concretize iv)
  -- Monotonicity of abstract and concretize (including IntTop!)
  assert (leqJoin ax (abstract (ConcFin (Set.union xs ys)) :: Interval))
  if leqJoin iv iv2
    then forM_ (Set.toList xs) $ \x ->
      if concMember x (concretize iv)
        then assert (concMember x (concretize iv2))
        else pure ()
    else pure ()
  -- Abstract arithmetic soundness on small sets (no Int wraparound in concrete ops)
  sxs <- forAll (Gen.set (Range.linear 0 6) (Gen.int (Range.linear (-12) 12)))
  sys <- forAll (Gen.set (Range.linear 0 6) (Gen.int (Range.linear (-12) 12)))
  k <- forAll (Gen.int (Range.linear (-5) 5))
  let sax = abstractSet sxs
      say = abstractSet sys
      sumIv = intAdd sax say
      subIv = intSub sax say
      mulIv = intMulConst k sax
  forM_ (Set.toList sxs) $ \x -> do
    assert (intMember (k * x) mulIv)
    forM_ (Set.toList sys) $ \y -> do
      assert (intMember (x + y) sumIv)
      assert (intMember (x - y) subIv)
  -- Finite concretization & intDisjoint soundness
  siv <- forAll genSmallInterval
  case siv of
    IntClosed lo hi -> do
      Just conc <- pure (concretizeInterval siv)
      fromIntegral (Set.size conc) === (toInteger hi - toInteger lo + 1)
      intWidth siv === Just (toInteger hi - toInteger lo + 1)
      forM_ (Set.toList conc) $ \v -> assert (v >= lo && v <= hi)
    IntEmpty -> do
      concretizeInterval siv === Just Set.empty
      intWidth siv === Just 0
    IntTop -> do
      concretizeInterval siv === Nothing
      intWidth siv === Nothing
  siv2 <- forAll genSmallInterval
  if intDisjoint siv siv2
    then (siv /\ siv2) === IntEmpty
    else pure ()

hprop_interval_boundary_overflow_soundness :: Property
hprop_interval_boundary_overflow_soundness = withTests 100 . property $ do
  -- Regression tests for maxBound/minBound overflow bugs in intSingleton,
  -- aiRefine*, intWidth, and AffineForm arithmetic!
  assert (intMember maxBound (intSingleton maxBound))
  assert (intMember minBound (intSingleton minBound))
  intWidth (intSingleton maxBound) === Just 1
  intWidth (intClosed minBound maxBound) === Just (toInteger (maxBound :: Int) - toInteger (minBound :: Int) + 1)
  -- All 5 aiRefine* MUST be exact at minBound, minBound+1, maxBound-1, maxBound
  c <- forAll genBoundaryInt
  x <- forAll genBoundaryInt
  intMember x (aiRefineLe c IntTop) === (x <= c)
  intMember x (aiRefineLt c IntTop) === (x < c)
  intMember x (aiRefineGe c IntTop) === (x >= c)
  intMember x (aiRefineGt c IntTop) === (x > c)
  intMember x (aiRefineEq c IntTop) === (x == c)
  -- AffineForm overflow must widen to AffineTop / Top (never wrap around!)
  affineAdd (Affine 0 maxBound) (Affine 0 1) === AffineTop
  affineSub (Affine 0 minBound) (Affine 0 1) === AffineTop
  affineScale 2 (Affine 0 maxBound) === AffineTop
  affineEval (Affine 2 maxBound) 1 === Top

hprop_galois_affine_interval_soundness :: Property
hprop_galois_affine_interval_soundness = withTests 150 . property $ do
  lo <- forAll (Gen.int (Range.linear (-10) 10))
  len <- forAll (Gen.int (Range.linear 1 12))
  let dom = intRange lo (lo + len)
  k1 <- forAll (Gen.int (Range.linear (-4) 4))
  c1 <- forAll (Gen.int (Range.linear (-10) 10))
  c2 <- forAll (Gen.int (Range.linear (-10) 10))
  let a1 = aiAdd (aiScale k1 (aiVar dom)) (aiConst c1)
      a2 = aiSub a1 (aiConst c2)
  forM_ [lo .. lo + len - 1] $ \x -> do
    let exact1 = k1 * x + c1
        exact2 = exact1 - c2
    assert (intMember exact1 (aiInterval a1))
    assert (intMember exact2 (aiInterval a2))
    case aiAffine a1 of
      Affine s b -> affineEval (Affine s b) x === Exact exact1
      _ -> failure
  bound <- forAll (Gen.int (Range.linear (lo - 2) (lo + len + 2)))
  forM_ [lo .. lo + len - 1] $ \x -> do
    intMember x (aiRefineLt bound dom) === (x < bound)
    intMember x (aiRefineLe bound dom) === (x <= bound)
    intMember x (aiRefineGt bound dom) === (x > bound)
    intMember x (aiRefineGe bound dom) === (x >= bound)
    intMember x (aiRefineEq bound dom) === (x == bound)

--------------------------------------------------------------------------------
-- 3. `Topped` Non-Aliasing
--------------------------------------------------------------------------------

hprop_topped_non_aliasing_exact_eq :: Property
hprop_topped_non_aliasing_exact_eq = withTests 100 . property $ do
  x <- forAll genSmallInt
  y <- forAll genSmallInt
  exactEq (Exact x) (Exact y) === (x == y)
  exactEq (Top :: Topped Int) Top === False
  exactEq (Exact x) Top === False
  exactEq Top (Exact x) === False
  mayEq (Top :: Topped Int) Top === True
  mayEq (Exact x) Top === True
  mayEq Top (Exact x) === True
  mayEq (Exact x) (Exact y) === (x == y)
  compareTopped (Exact x) (Exact y) === (if x == y then DefinitelyTrue else DefinitelyFalse)
  compareTopped (Exact x) Top === Unknown
  fromExact (Exact x) === Just x
  fromExact (Top :: Topped Int) === Nothing

--------------------------------------------------------------------------------
-- 4. Galois Transformer Laws (`GaloisId`, `MemoGT`)
--------------------------------------------------------------------------------

hprop_galois_transformers_laws :: Property
hprop_galois_transformers_laws = withTests 100 . property $ do
  x <- forAll genSmallInt
  y <- forAll genSmallInt
  iv1 <- forAll genInterval
  iv2 <- forAll genInterval
  iv3 <- forAll genInterval
  -- GaloisM semilattice laws on MemoGT String Interval GaloisId
  let runM m = fst (runGaloisId (runMemoGT m Map.empty))
      p1 = pure iv1 :: MemoGT String Interval GaloisId Interval
      p2 = pure iv2 :: MemoGT String Interval GaloisId Interval
      p3 = pure iv3 :: MemoGT String Interval GaloisId Interval
  runM (mjoin (mjoin p1 p2) p3) === runM (mjoin p1 (mjoin p2 p3))
  runM (mjoin p1 p2) === runM (mjoin p2 p1)
  runM (mjoin p1 p1) === runM p1
  runM (mjoin mbot p1) === runM p1
  -- MemoGT evaluates each key at most once while matching pure result
  let countComp :: MemoGT String Int (State Int) Int
      countComp = do
        a <- memoGT "k1" (liftMemoGT (modify' (+ 1)) >> pure (x + y))
        b <- memoGT "k1" (liftMemoGT (modify' (+ 1)) >> pure (x + y))
        c <- memoGT "k2" (liftMemoGT (modify' (+ 1)) >> pure (x - y))
        d <- memoGT "k1" (liftMemoGT (modify' (+ 1)) >> pure (x + y))
        pure (a + b + c + d)
      (res, evalCount) = runState (evalMemoGT countComp) 0
  res === 3 * (x + y) + (x - y)
  evalCount === 2
  -- Persistent cache reuse via runMemoGTWith
  let ((r1, tbl1), c1) = runState (runMemoGTWith Map.empty (memoGT ("k1" :: String) (liftMemoGT (modify' (+ (1 :: Int))) >> pure (x + y)))) (0 :: Int)
      ((r2, _), c2) = runState (runMemoGTWith tbl1 (memoGT ("k1" :: String) (liftMemoGT (modify' (+ (1 :: Int))) >> pure (x + y)))) c1
  r1 === x + y
  r2 === x + y
  c2 === (1 :: Int)

--------------------------------------------------------------------------------
-- 5. Provably Acyclic `AliasTable` & `CanonKey` Laws
--------------------------------------------------------------------------------

hprop_alias_table_acyclicity_and_compression :: Property
hprop_alias_table_acyclicity_and_compression = withTests 150 . property $ do
  a <- forAll (Gen.int (Range.linear 1 5))
  b <- forAll (Gen.int (Range.linear 6 10))
  c <- forAll (Gen.int (Range.linear 11 15))
  -- Self-alias is always a no-op
  insertAlias a a emptyAliases === Right emptyAliases
  -- 2-cycle: a -> b, then b -> a MUST fail with AliasCycleError
  t1 <- either (const failure) pure (insertAlias a b emptyAliases)
  case insertAlias b a t1 of
    Left (AliasCycleError src dst) -> do
      src === b
      dst === a
    other -> annotate ("Expected AliasCycleError, got: " <> show other) >> failure
  -- Conflicting re-alias (NOT a cycle!): a -> b, then a -> c MUST return AliasConflictError
  case insertAlias a c t1 of
    Left (AliasConflictError src oldD newD) -> do
      src === a
      oldD === b
      newD === c
    other -> annotate ("Expected AliasConflictError, got: " <> show other) >> failure
  -- 3-cycle: a -> b -> c, then c -> a MUST fail with AliasCycleError
  t2 <- either (const failure) pure (insertAlias b c t1)
  case insertAlias c a t2 of
    Left (AliasCycleError src dst) -> do
      src === c
      dst === a
    other -> annotate ("Expected AliasCycleError on 3-cycle, got: " <> show other) >> failure
  -- Resolution is transitive and idempotent; aliasFromMapChecked round-trips
  unCanonKey (resolveCanon t2 a) === c
  unCanonKey (resolveCanon t2 b) === c
  unCanonKey (resolveCanon t2 c) === c
  resolveKey t2 (resolveKey t2 a) === resolveKey t2 a
  aliasFromMapChecked (aliasToMap t2) === Right t2
  -- Random insertion sequence: resolution is idempotent & single-hop
  edges <- forAll (Gen.list (Range.linear 1 25) ((,) <$> Gen.int (Range.linear 0 12) <*> Gen.int (Range.linear 0 12)))
  let tbl = foldl' (\acc (u, v) -> insertAliasOrKeep u v acc) emptyAliases edges
  forM_ [0 .. 12] $ \k -> do
    let r = unCanonKey (resolveCanon tbl k)
    unCanonKey (resolveCanon tbl r) === r
  -- unionAliases rejects cross-table cycle
  tRev <- either (const failure) pure (insertAlias b a emptyAliases)
  case unionAliases t1 tRev of
    Left (AliasCycleError {}) -> pure ()
    other -> annotate ("Expected AliasCycleError from unionAliases, got: " <> show other) >> failure

--------------------------------------------------------------------------------
-- 6. `Verified.verifyTopoClusters` Laws
--------------------------------------------------------------------------------

hprop_verified_topo_clusters_laws :: Property
hprop_verified_topo_clusters_laws = withTests 80 . property $ do
  let mkDig :: Int -> CanonDigest
      mkDig k = resolveCanonDigest emptyDigestAliases (rawNodeDigest (mkInput @_ @Double ("d" <> Text.pack (show k)) SIxUnit))
  n <- forAll (Gen.int (Range.linear 2 8))
  -- Valid DAG chain: step i produces dig i and reads dig (i-1) plus external input dig 999
  let validClusters =
        [ (StepIdx i, Set.singleton (mkDig i), Set.fromList ([mkDig 999] <> [mkDig (i - 1) | i > 0]))
          | i <- [0 .. n - 1]
        ]
  case verifyTopoClusters (\(s, _, _) -> s) (\(_, o, _) -> o) (\(_, _, d) -> d) validClusters of
    Right tc -> do
      unTopoClusters tc === validClusters
      topoClusterStepIndices tc === map StepIdx [0 .. n - 1]
    Left err -> annotate ("Unexpected TopoError on valid chain: " <> show err) >> failure
  -- Reversed chain MUST fail with TopoMissingDep
  case verifyTopoClusters (\(s, _, _) -> s) (\(_, o, _) -> o) (\(_, _, d) -> d) (reverse validClusters) of
    Left (TopoMissingDep {}) -> pure ()
    other -> annotate ("Expected TopoMissingDep on reversed chain, got: " <> show other) >> failure
  -- Duplicate StepIdx MUST fail with TopoDuplicateStepIdx
  let dupClusters = (StepIdx 0, Set.singleton (mkDig 100), Set.empty) : validClusters
  case verifyTopoClusters (\(s, _, _) -> s) (\(_, o, _) -> o) (\(_, _, d) -> d) dupClusters of
    Left (TopoDuplicateStepIdx (StepIdx 0)) -> pure ()
    other -> annotate ("Expected TopoDuplicateStepIdx, got: " <> show other) >> failure

--------------------------------------------------------------------------------
-- 7. `Layout` Algebra Laws (`LayoutAddrMask`, Bijection, Host ≡ Embedded, Validation)
--------------------------------------------------------------------------------

hprop_layout_addr_mask_isomorphism :: Property
hprop_layout_addr_mask_isomorphism = withTests 50 . property $ do
  m1 <- forAll genLayoutAddrMask
  m2 <- forAll genLayoutAddrMask
  let toFlags = \case
        MaskInMem -> (True, False)
        MaskImplicitUnit -> (False, True)
        MaskImplicitZero -> (False, False)
      fromFlags (inM, isU)
        | inM = MaskInMem
        | isU = MaskImplicitUnit
        | otherwise = MaskImplicitZero
      (oInMem, oIsUnit) = toFlags m1
      (iInMem, iIsUnit) = toFlags m2
      inMem' = oInMem && iInMem
      isUnit' = (oIsUnit && (iInMem || iIsUnit)) || (iIsUnit && oInMem)
  fromFlags (inMem', isUnit') === (m1 \/ m2)

hprop_layout_bijection_and_host_embedded_equiv :: Property
hprop_layout_bijection_and_host_embedded_equiv = withTests 80 . property $ do
  let layouts2D :: [([Int], TensorLayout)]
      layouts2D =
        [ ([6, 8], LayoutStrided [0, 1] [PadNone, PadNone]),
          ([6, 8], LayoutStrided [1, 0] [PadNone, PadNone]),
          ([6, 8], LayoutStrided [0, 1] [PadNone, PadAlign 4]),
          ([8, 8], LayoutTiled [(0, 4), (1, 4)] (LayoutStrided [0, 1] []) (LayoutStrided [1, 0] [])),
          ([8, 8], LayoutTiled [(0, 4), (1, 4)] (LayoutStrided [0, 1] []) (LayoutPackedTriangular [0, 1] [] TriUpper DiagImplicitUnit False)),
          ([8, 8], LayoutTiled [(0, 4), (1, 4)] (LayoutPackedTriangular [0, 1] [] TriLower DiagImplicitUnit False) (LayoutPackedTriangular [0, 1] [] TriLower DiagStored False)),
          ([8, 8], LayoutMorton [0, 1] [] MortonCompact),
          ([8, 8], LayoutMorton [0, 1] [] MortonPaddedPow2),
          ([8, 8], LayoutHilbert [0, 1] [] HilbertSkillingPow2),
          ([6, 8], LayoutDiagonal [0, 1] [] DiagDiff Nothing),
          ([6, 8], LayoutDiagonal [0, 1] [] DiagAntiSum Nothing),
          ([6, 6], LayoutDiagonal [0, 1] [] DiagDiff (Just (-1, 2))),
          ([6, 6], LayoutPackedTriangular [0, 1] [] TriUpper DiagStored False),
          ([6, 6], LayoutPackedTriangular [0, 1] [] TriLower DiagImplicitUnit False),
          ([6, 6], LayoutPackedTriangular [0, 1] [] TriUpper DiagImplicitZero False)
        ]
  (dims, lay) <- forAll (Gen.element layouts2D)
  assert (either (const False) (const True) (validateLayout dims lay))
  let physSz = layoutPhysicalSize dims lay
  assert (physSz >= 0)
  coords <- forAll (mapM (\d -> Gen.int (Range.linear 0 (d - 1))) dims)
  let hostAddr = evalLayoutAddr dims lay coords
      embAddr = evalLayoutAddrE @Identity dims lay (map (Identity . fromIntegral) coords)
      embInMem = runIdentity (laeInMemory embAddr)
      embIsUnit = runIdentity (laeIsImplicitUnit embAddr)
      embOff = fromIntegral (runIdentity (laeOffset embAddr)) :: Int
  case hostAddr of
    AddrSlot off -> do
      embInMem === True
      embIsUnit === False
      embOff === off
      assert (off >= 0 && off < physSz)
      case lay of
        LayoutTiled {} -> pure ()
        LayoutDiagonal _ _ _ (Just _) -> pure ()
        LayoutPackedTriangular {} -> pure ()
        _ -> evalLayoutDecode dims lay off === coords
    AddrImplicitUnit -> do
      embInMem === False
      embIsUnit === True
    AddrImplicitZero -> do
      embInMem === False
      embIsUnit === False

hprop_layout_validation_laws :: Property
hprop_layout_validation_laws = withTests 50 . property $ do
  d0 <- forAll (Gen.int (Range.linear 2 8))
  d1 <- forAll (Gen.int (Range.linear 2 8))
  assert (isLeft (validateLayout [d0, d1] (LayoutStrided [0, 0] [])))
  assert (isLeft (validateLayout [d0, d1] (LayoutStrided [0, 2] [])))
  assert (isLeft (validateLayout [d0, d1] (LayoutStrided [0] [])))
  assert (isLeft (validateLayout [d0, d1] (LayoutTiled [(0, 0)] (LayoutStrided [0, 1] []) (LayoutStrided [0, 1] []))))
  assert (isRight (validateLayout [d0, d1] (LayoutStrided [1, 0] [PadNone, PadAlign 4])))
  assert (isRight (validateLayout [d0, d1] (LayoutTiled [(0, 2), (1, 2)] (LayoutStrided [0, 1] []) (LayoutStrided [0, 1] []))))
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
    isRight = not . isLeft

-- | Targeted Phase-3 regression properties catching:
--   1. 3D+ DiagAntiSum embedded lookupTableE OOB default (must be 0, not last vs)
--   2. Non-square LayoutPackedTriangular rejected by validateLayout
--   3. InterleaveAoS physical size agreement even when baseL has padding
--   4. 1D InterleaveBankStripe rejected by validateLayout & bijective if evaluated
--   5. 3-level LayoutHierarchical layoutInnermostUnitAxis axis composition
--   6. Zero-dim evalLayoutDecode / evalLayoutDecodeE total without divide-by-zero
--   7. LayoutAddrMask Widening & ValidatedLayout evaluator agreement
--   8. LoopSchedule CPUContractionSched 4-axis prism & validateClusterSchedule
hprop_layout_and_loop_schedule_phase3_regressions :: Property
hprop_layout_and_loop_schedule_phase3_regressions = withTests 40 . property $ do
  -- 1. 3D DiagAntiSum host vs embedded exact parity across all coordinates
  d0 <- forAll (Gen.int (Range.linear 2 4))
  d1 <- forAll (Gen.int (Range.linear 2 4))
  d2 <- forAll (Gen.int (Range.linear 2 4))
  let dims3 = [d0, d1, d2]
      antiLay = LayoutDiagonal [0, 1, 2] [] DiagAntiSum Nothing
  vlAnti <- either (\e -> annotateShow e >> failure) pure (validateLayout dims3 antiLay)
  validatedLayoutPhysicalSize vlAnti === d0 * d1 * d2
  forM_ [(i, j, k) | i <- [0 .. d0 - 1], j <- [0 .. d1 - 1], k <- [0 .. d2 - 1]] $ \(i, j, k) -> do
    let cs = [i, j, k]
        LayoutAddrE (Identity embOff) (Identity embInMem) _ =
          evalLayoutAddrE @Identity dims3 antiLay (map (Identity . fromIntegral) cs)
    case evalValidatedLayoutAddr vlAnti cs of
      AddrSlot hostOff -> do
        embInMem === True
        fromIntegral embOff === hostOff
        evalValidatedLayoutDecode vlAnti hostOff === cs
      other -> annotateShow other >> failure

  -- 2. Non-square LayoutPackedTriangular MUST be rejected by validateLayout
  let nonSqDims = [d0, d0 + 1]
      triLay = LayoutPackedTriangular [0, 1] [] TriUpper DiagStored True
  case validateLayout nonSqDims triLay of
    Left (LayoutNonSquareSimplex [0, 1] _) -> pure ()
    other -> annotate ("Expected LayoutNonSquareSimplex, got " <> show other) >> failure

  -- 3. InterleaveAoS physical size must agree with aosLayout even when baseL is padded
  let paddedBase = LayoutStrided [0, 1, 2] [PadNone, PadNone, PadAlign 8]
      aosLay = LayoutInterleaved 0 InterleaveAoS paddedBase
      aosSz = layoutPhysicalSize dims3 aosLay
  aosSz === product dims3
  forM_ [(i, j, k) | i <- [0 .. d0 - 1], j <- [0 .. d1 - 1], k <- [0 .. d2 - 1]] $ \(i, j, k) -> do
    case evalLayoutAddr dims3 aosLay [i, j, k] of
      AddrSlot off -> do
        assert (off >= 0 && off < aosSz)
        evalLayoutDecode dims3 aosLay off === [i, j, k]
      other -> annotateShow other >> failure

  -- 4. 1D InterleaveBankStripe rejected by validateLayout, and direct eval remains bijective
  let bs1D = LayoutInterleaved 0 (InterleaveBankStripe 1 4) (rowMajorLayout 1)
  case validateLayout [8] bs1D of
    Left (LayoutInvalidBankStripe 1 1 4) -> pure ()
    other -> annotate ("Expected LayoutInvalidBankStripe, got " <> show other) >> failure
  forM_ [0 .. 7] $ \x -> do
    case evalLayoutAddr [8] bs1D [x] of
      AddrSlot off -> evalLayoutDecode [8] bs1D off === [x]
      other -> annotateShow other >> failure

  -- 5. 3-level LayoutHierarchical layoutInnermostUnitAxis composition
  let hier3 =
        LayoutHierarchical
          [ LayoutLevelSpec [(1, 8), (2, 8)] (rowMajorLayout 3),
            LayoutLevelSpec [(1, 4), (0, 4)] (rowMajorLayout 2),
            LayoutLevelSpec [] (LayoutStrided [0, 1] [])
          ]
      -- Level 0 inner axes: [1, 2]
      -- Level 1 tiles [(1,4),(0,4)] -> inner axes: [2, 1]
      -- Level 2 strided [0, 1] -> innermost local axis 1 -> logical axis 1!
  layoutInnermostUnitAxis 3 hier3 === Just 1
  case (evalLayoutAddr [4, 16, 16] hier3 [0, 0, 0], evalLayoutAddr [4, 16, 16] hier3 [0, 1, 0]) of
    (AddrSlot o0, AddrSlot o1) -> o1 - o0 === 1
    other -> annotateShow other >> failure

  -- 6. Zero-dim evalLayoutDecode / evalLayoutDecodeE are total (no divide-by-zero)
  let zLay = LayoutStrided [0, 1] []
  length (evalLayoutDecode [0, 4] zLay 0) === 2
  length (map runIdentity (evalLayoutDecodeE @Identity [0, 4] zLay (Identity 0))) === 2

  -- 7. LayoutAddrMask Widening laws
  m1 <- forAll (Gen.element [MaskInMem, MaskImplicitUnit, MaskImplicitZero])
  m2 <- forAll (Gen.element [MaskInMem, MaskImplicitUnit, MaskImplicitZero])
  assert (leqJoin m1 (widen m1 m2))
  assert (leqJoin m2 (widen m1 m2))

  -- 8. CPUContractionSched 4-axis [B,M,N,K] prism round-trip & validateClusterSchedule
  uk <- forAll (Gen.element [1, 2, 4])
  ord <- forAll (Gen.element [[0, 2, 3, 1], [0, 1, 3, 2]])
  let ccs =
        CPUContractionSched
          { ccsMR = 6,
            ccsNR = 8,
            ccsMC = 48,
            ccsKC = 64,
            ccsNC = 128,
            ccsVecWidth = 4,
            ccsPackA = True,
            ccsPackB = False,
            ccsUnrollK = uk,
            ccsTraversal = TravMortonZ,
            ccsPrefetchDist = 4,
            ccsGrainSize = 1,
            ccsLoopOrder = ord,
            ccsParallelAxes = [0, 1]
          }
      micro = cpuContractionToMicro ccs
  cpuMicroToContraction micro === Just ccs
  assert (isRight (validateClusterSchedule (HWProfileCPU defaultCPUProfile) (ClusterScheduleCPU micro)))
  -- Invalid schedules must be rejected
  assert (isLeft (validateClusterSchedule (HWProfileCPU defaultCPUProfile) (ClusterScheduleCPU ((defaultCPUMicroSchedule 3) {cmsLoopOrder = [0, 0, 1]}))))
  assert (isLeft (validateClusterSchedule (HWProfileCPU defaultCPUProfile) (ClusterScheduleCPU (micro {cmsTileL2 = [2]}))))
  assert (isLeft (validateClusterSchedule (HWProfileGPU gtx1650TiProfile) (ClusterScheduleGPU (defaultGPUMicroSchedule {gmsBlockDims = (2048, 1, 1)}))))
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
    isRight = not . isLeft
