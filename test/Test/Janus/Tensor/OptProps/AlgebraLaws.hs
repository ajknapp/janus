{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog algebraic law tests for "Janus.Tensor.Compile.Algebra.Lattice",
-- "Janus.Tensor.Compile.Algebra.GaloisT", and "Janus.Tensor.Compile.Layout".
--
-- Verifies:
-- 1. @semilattices@ laws (associativity, commutativity, idempotence, identity)
--    for every lattice domain: 'Topped', 'ThreeVal', 'Flat', 'Interval',
--    'AffineForm', 'AffineInterval', 'MaxPlus', 'MinPlus', 'SyncHazard',
--    'Residency', and 'LayoutAddrMask'.
-- 2. Galois connection laws ('abstract' / 'concretize' adjunction,
--    monotonicity, extensiveness, and abstract arithmetic soundness).
-- 3. 'Topped' non-aliasing ('exactEq' distinguishes 'Top' from 'Exact').
-- 4. Galois transformer laws ('ReaderGT', 'StateGT', 'WriterGT', 'BranchGT',
--    'MemoGT' single-evaluation guarantee).
-- 5. Provably acyclic 'AliasTable' laws (2-cycle and multi-hop cycle rejection,
--    self-alias no-op, path compression idempotence, 'unionAliases').
-- 6. 'Layout' algebra laws ('LayoutAddrMask' boolean isomorphism, 'validateLayout',
--    @decode . encode == id@, and host ≡ embedded 'evalLayoutAddrE' equivalence).
module Test.Janus.Tensor.OptProps.AlgebraLaws
  ( hprop_semilattice_join_lower_laws,
    hprop_semilattice_meet_upper_laws,
    hprop_galois_interval_adjunction_and_soundness,
    hprop_galois_affine_interval_soundness,
    hprop_topped_non_aliasing_exact_eq,
    hprop_galois_transformers_laws,
    hprop_alias_table_acyclicity_and_compression,
    hprop_layout_addr_mask_isomorphism,
    hprop_layout_bijection_and_host_embedded_equiv,
    hprop_layout_validation_laws,
  )
where

import Control.Monad (forM_)
import Data.Functor.Identity (Identity (..))
import qualified Data.Set as Set
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Compile.Algebra.GaloisT
  ( BranchGT (..),
    GaloisId (..),
    GaloisM (..),
    ReaderGT (..),
    StateGT (..),
    WriterGT (..),
    askGT,
    branchJoin,
    evalMemoGT,
    execStateGT,
    execWriterGT,
    liftMemoGT,
    memoGT,
    modifyGT,
    tellGT,
  )
import Janus.Tensor.Compile.Algebra.Lattice
  ( AffineForm (..),
    AffineInterval (..),
    AliasCycleError (..),
    Flat (..),
    GaloisConnection (..),
    Interval (..),
    Join (..),
    Lower (..),
    MaxPlus (..),
    Meet (..),
    MinPlus (..),
    Residency (..),
    SyncHazard (..),
    ThreeVal (..),
    Topped (..),
    Upper (..),
    affineEval,
    aiAdd,
    aiConst,
    aiReduce,
    aiRefineEq,
    aiRefineGe,
    aiRefineGt,
    aiRefineLe,
    aiRefineLt,
    aiScale,
    aiSub,
    aiVar,
    emptyAliases,
    exactEq,
    insertAlias,
    intAdd,
    intMember,
    intMulConst,
    intRange,
    intSub,
    leqJoin,
    mayEq,
    resolveCanon,
    resolveKey,
    threeAnd,
    threeNot,
    threeOr,
    unCanonKey,
    unionAliases,
  )
import Janus.Tensor.Compile.Layout
  ( DiagKind (..),
    DiagMode (..),
    HilbertMode (..),
    LayoutAddr (..),
    LayoutAddrE (..),
    LayoutAddrMask (..),
    MortonMode (..),
    PadSpec (..),
    TensorLayout (..),
    TriOrder (..),
    evalLayoutAddr,
    evalLayoutAddrE,
    evalLayoutDecode,
    layoutPhysicalSize,
    validateLayout,
  )

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genSmallInt :: Gen Int
genSmallInt = Gen.int (Range.linear (-20) 20)

genInterval :: Gen Interval
genInterval =
  Gen.choice
    [ pure IntEmpty,
      pure IntTop,
      do
        a <- genSmallInt
        b <- genSmallInt
        pure (intRange (min a b) (max a b + 1))
    ]

genAffineForm :: Gen AffineForm
genAffineForm =
  Gen.choice
    [ pure AffineBot,
      pure AffineTop,
      Affine <$> Gen.int (Range.linear (-4) 4) <*> genSmallInt
    ]

genAffineInterval :: Gen AffineInterval
genAffineInterval = aiReduce <$> (AffineInterval <$> genInterval <*> genAffineForm)

genTopped :: Gen a -> Gen (Topped a)
genTopped g = Gen.choice [pure Top, Exact <$> g]

genFlat :: Gen a -> Gen (Flat a)
genFlat g = Gen.choice [pure FlatBot, pure FlatTop, FlatVal <$> g]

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

checkJoinLowerLaws :: (Eq a, Show a, Join a, Lower a) => Gen a -> PropertyT IO ()
checkJoinLowerLaws gen = do
  a <- forAll gen
  b <- forAll gen
  c <- forAll gen
  -- Associativity
  (a \/ b) \/ c === a \/ (b \/ c)
  -- Commutativity
  a \/ b === b \/ a
  -- Idempotence
  a \/ a === a
  -- Bottom identity
  lowerBound \/ a === a
  a \/ lowerBound === a
  -- Partial order reflexivity & join upper bound
  assert (leqJoin a a)
  assert (leqJoin a (a \/ b))
  assert (leqJoin b (a \/ b))
  assert (leqJoin lowerBound a)

checkMeetUpperLaws :: (Eq a, Show a, Meet a, Upper a) => Gen a -> PropertyT IO ()
checkMeetUpperLaws gen = do
  a <- forAll gen
  b <- forAll gen
  c <- forAll gen
  -- Associativity
  (a /\ b) /\ c === a /\ (b /\ c)
  -- Commutativity
  a /\ b === b /\ a
  -- Idempotence
  a /\ a === a
  -- Top identity
  upperBound /\ a === a
  a /\ upperBound === a

--------------------------------------------------------------------------------
-- 1. Semilattice Laws
--------------------------------------------------------------------------------

hprop_semilattice_join_lower_laws :: Property
hprop_semilattice_join_lower_laws = withTests 100 . property $ do
  checkJoinLowerLaws genInterval
  checkJoinLowerLaws genAffineForm
  checkJoinLowerLaws genAffineInterval
  checkJoinLowerLaws (genFlat genSmallInt)
  checkJoinLowerLaws genMaxPlus
  checkJoinLowerLaws genSyncHazard
  checkJoinLowerLaws genResidency
  checkJoinLowerLaws genLayoutAddrMask
  -- Topped is a Join-semilattice (with Top as absorbing element)
  a <- forAll (genTopped genSmallInt)
  b <- forAll (genTopped genSmallInt)
  c <- forAll (genTopped genSmallInt)
  (a \/ b) \/ c === a \/ (b \/ c)
  a \/ b === b \/ a
  a \/ a === a
  Top \/ a === Top
  -- Kleene three-valued logic laws (associativity, commutativity, idempotence, De Morgan, involution)
  t1 <- forAll genThreeVal
  t2 <- forAll genThreeVal
  t3 <- forAll genThreeVal
  threeAnd (threeAnd t1 t2) t3 === threeAnd t1 (threeAnd t2 t3)
  threeAnd t1 t2 === threeAnd t2 t1
  threeAnd t1 t1 === t1
  threeOr (threeOr t1 t2) t3 === threeOr t1 (threeOr t2 t3)
  threeOr t1 t2 === threeOr t2 t1
  threeOr t1 t1 === t1
  threeNot (threeNot t1) === t1
  threeNot (threeAnd t1 t2) === threeOr (threeNot t1) (threeNot t2)
  threeNot (threeOr t1 t2) === threeAnd (threeNot t1) (threeNot t2)

hprop_semilattice_meet_upper_laws :: Property
hprop_semilattice_meet_upper_laws = withTests 100 . property $ do
  checkMeetUpperLaws genInterval
  checkMeetUpperLaws genAffineForm
  checkMeetUpperLaws genAffineInterval
  checkMeetUpperLaws (genFlat genSmallInt)
  checkMeetUpperLaws genMinPlus
  checkMeetUpperLaws genSyncHazard
  checkMeetUpperLaws genLayoutAddrMask

--------------------------------------------------------------------------------
-- 2. Galois Connection Laws (`abstract` / `concretize`) & Soundness
--------------------------------------------------------------------------------

hprop_galois_interval_adjunction_and_soundness :: Property
hprop_galois_interval_adjunction_and_soundness = withTests 150 . property $ do
  xs <- forAll (Gen.set (Range.linear 0 8) (Gen.int (Range.linear (-12) 12)))
  ys <- forAll (Gen.set (Range.linear 0 8) (Gen.int (Range.linear (-12) 12)))
  iv <- forAll genInterval
  let ax = abstract xs :: Interval
      ay = abstract ys :: Interval
  -- Extensiveness: S ⊆ concretize (abstract S)
  forM_ (Set.toList xs) $ \x -> assert (intMember x ax)
  -- Adjunction: abstract S ⊑ iv  <=>  forall x ∈ S. x ∈ concretize iv
  let lhs = leqJoin ax iv
      rhs = all (`intMember` iv) (Set.toList xs)
  lhs === rhs
  -- Monotonicity of abstract
  assert (leqJoin ax (abstract (Set.union xs ys) :: Interval))
  -- Abstract arithmetic soundness
  let sumIv = intAdd ax ay
      subIv = intSub ax ay
  k <- forAll (Gen.int (Range.linear (-5) 5))
  let mulIv = intMulConst k ax
  forM_ (Set.toList xs) $ \x -> do
    assert (intMember (k * x) mulIv)
    forM_ (Set.toList ys) $ \y -> do
      assert (intMember (x + y) sumIv)
      assert (intMember (x - y) subIv)
  -- Soundness of concretize for bounded intervals
  case iv of
    IntRange lo hi -> do
      let conc = concretize iv :: Set.Set Int
      Set.size conc === max 0 (hi - lo)
      forM_ (Set.toList conc) $ \v -> assert (v >= lo && v < hi)
    IntEmpty -> (concretize iv :: Set.Set Int) === Set.empty
    IntTop -> pure ()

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
  -- Refinement soundness
  bound <- forAll (Gen.int (Range.linear (lo - 2) (lo + len + 2)))
  forM_ [lo .. lo + len - 1] $ \x -> do
    whenTrue (x < bound) (assert (intMember x (aiRefineLt bound dom)))
    whenTrue (x <= bound) (assert (intMember x (aiRefineLe bound dom)))
    whenTrue (x > bound) (assert (intMember x (aiRefineGt bound dom)))
    whenTrue (x >= bound) (assert (intMember x (aiRefineGe bound dom)))
    whenTrue (x == bound) (assert (intMember x (aiRefineEq bound dom)))
  where
    whenTrue True act = act
    whenTrue False _ = pure ()

--------------------------------------------------------------------------------
-- 3. `Topped` Non-Aliasing (Fixes Historical `SIOther == SIOther` Bug)
--------------------------------------------------------------------------------

hprop_topped_non_aliasing_exact_eq :: Property
hprop_topped_non_aliasing_exact_eq = withTests 100 . property $ do
  x <- forAll genSmallInt
  y <- forAll genSmallInt
  exactEq (Exact x) (Exact y) === (x == y)
  -- Two unknown Top values MUST NOT compare definitely equal!
  exactEq (Top :: Topped Int) Top === False
  exactEq (Exact x) Top === False
  exactEq Top (Exact x) === False
  -- But mayEq is conservatively True whenever either side is Top
  mayEq (Top :: Topped Int) Top === True
  mayEq (Exact x) Top === True
  mayEq Top (Exact x) === True
  mayEq (Exact x) (Exact y) === (x == y)

--------------------------------------------------------------------------------
-- 4. Galois Transformer Laws (`ReaderGT`, `StateGT`, `WriterGT`, `BranchGT`, `MemoGT`)
--------------------------------------------------------------------------------

hprop_galois_transformers_laws :: Property
hprop_galois_transformers_laws = withTests 100 . property $ do
  x <- forAll genSmallInt
  y <- forAll genSmallInt
  iv1 <- forAll genInterval
  iv2 <- forAll genInterval
  -- ReaderGT mjoin distributes over environment
  let rProg = mjoin (ReaderGT (\e -> GaloisId (intRange e (e + 1)))) (ReaderGT (\e -> GaloisId (intRange (e + 2) (e + 3))))
  runGaloisId (runReaderGT rProg x) === (intRange x (x + 1) \/ intRange (x + 2) (x + 3))
  runGaloisId (runReaderGT (askGT >>= \e -> pure (e + 1)) x) === x + 1
  -- StateGT mjoin joins both result and final state
  let sProg1 = modifyGT (\/ iv1) >> pure iv1 :: StateGT Interval GaloisId Interval
      sProg2 = modifyGT (\/ iv2) >> pure iv2 :: StateGT Interval GaloisId Interval
  runGaloisId (execStateGT (mjoin sProg1 sProg2) lowerBound) === (iv1 \/ iv2)
  -- WriterGT accumulates effects across mjoin
  let wProg1 = tellGT iv1 >> pure iv1 :: WriterGT Interval GaloisId Interval
      wProg2 = tellGT iv2 >> pure iv2 :: WriterGT Interval GaloisId Interval
  runGaloisId (execWriterGT (mjoin wProg1 wProg2)) === (iv1 \/ iv2)
  -- BranchGT collapses finite nondeterministic branches via Join
  let bProg = branchJoin (pure iv1) (pure iv2) :: BranchGT GaloisId Interval
  runGaloisId (runBranchGT bProg) === (iv1 \/ iv2)
  -- MemoGT evaluates each key at most once while matching pure result!
  let countComp = do
        a <- memoGT ("k1" :: String) (liftMemoGT (modifyGT (+ (1 :: Int))) >> pure (x + y))
        b <- memoGT ("k1" :: String) (liftMemoGT (modifyGT (+ (1 :: Int))) >> pure (x + y))
        c <- memoGT ("k2" :: String) (liftMemoGT (modifyGT (+ (1 :: Int))) >> pure (x - y))
        d <- memoGT ("k1" :: String) (liftMemoGT (modifyGT (+ (1 :: Int))) >> pure (x + y))
        pure (a + b + c + d)
      (res, evalCount) = runGaloisId (runStateGT (evalMemoGT countComp) 0)
  res === 3 * (x + y) + (x - y)
  evalCount === 2

--------------------------------------------------------------------------------
-- 5. Provably Acyclic `AliasTable` & `CanonKey` Laws
--------------------------------------------------------------------------------

hprop_alias_table_acyclicity_and_compression :: Property
hprop_alias_table_acyclicity_and_compression = withTests 150 . property $ do
  -- Direct 2-cycle MUST be rejected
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
    Right _ -> annotate "2-cycle was NOT rejected!" >> failure
  -- 3-cycle: a -> b -> c, then c -> a MUST fail with AliasCycleError
  t2 <- either (const failure) pure (insertAlias b c t1)
  case insertAlias c a t2 of
    Left (AliasCycleError src dst) -> do
      src === c
      dst === a
    Right _ -> annotate "3-cycle was NOT rejected!" >> failure
  -- Resolution is transitive and idempotent
  unCanonKey (resolveCanon t2 a) === c
  unCanonKey (resolveCanon t2 b) === c
  unCanonKey (resolveCanon t2 c) === c
  resolveKey t2 (resolveKey t2 a) === resolveKey t2 a
  -- Random insertion sequence: whenever accepted, resolution is idempotent & acyclic
  edges <- forAll (Gen.list (Range.linear 1 25) ((,) <$> Gen.int (Range.linear 0 12) <*> Gen.int (Range.linear 0 12)))
  let tbl =
        foldl'
          (\acc (u, v) -> either (const acc) id (insertAlias u v acc))
          emptyAliases
          edges
  forM_ [0 .. 12] $ \k -> do
    let r = unCanonKey (resolveCanon tbl k)
    unCanonKey (resolveCanon tbl r) === r
  -- unionAliases rejects cross-table cycle
  tRev <- either (const failure) pure (insertAlias b a emptyAliases)
  case unionAliases t1 tRev of
    Left _ -> pure ()
    Right _ -> annotate "unionAliases allowed cross-table 2-cycle!" >> failure

--------------------------------------------------------------------------------
-- 6. `Layout` Algebra Laws (`LayoutAddrMask`, Bijection, Host ≡ Embedded, Validation)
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
  -- Test a broad suite of 2D/3D layouts covering Strided, Tiled (including
  -- masked triangular inner!), Morton, Hilbert, Diagonal, AntiDiag, PackedTriangular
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
  -- Host ≡ Embedded exact equivalence (including nested masked LayoutTiled!)
  case hostAddr of
    AddrSlot off -> do
      embInMem === True
      embIsUnit === False
      embOff === off
      assert (off >= 0 && off < physSz)
      -- Bijectivity on in-memory addresses for non-tiled-masked bijective layouts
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
  -- Invalid permutation (duplicate axis / out-of-range axis) MUST be rejected
  assert (isLeft (validateLayout [4, 4] (LayoutStrided [0, 0] [])))
  assert (isLeft (validateLayout [4, 4] (LayoutStrided [0, 2] [])))
  assert (isLeft (validateLayout [4, 4] (LayoutStrided [0] [])))
  -- Non-positive tile factor MUST be rejected
  assert (isLeft (validateLayout [4, 4] (LayoutTiled [(0, 0)] (LayoutStrided [0, 1] []) (LayoutStrided [0, 1] []))))
  -- Valid layouts MUST pass
  assert (isRight (validateLayout [4, 6] (LayoutStrided [1, 0] [PadNone, PadAlign 4])))
  assert (isRight (validateLayout [4, 6] (LayoutTiled [(0, 2), (1, 3)] (LayoutStrided [0, 1] []) (LayoutStrided [0, 1] []))))
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
    isRight = not . isLeft
