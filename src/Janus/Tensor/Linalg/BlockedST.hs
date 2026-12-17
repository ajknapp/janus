{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Target-independent high-level 'TensorST' implementations of the 4 core
-- blocked LAPACK factorizations:
--
-- * 'trsmBlockedST': Blocked triangular matrix solve ('TRSM') across all 12
--   @(SideLeft | SideRight) × (LowerTri | UpperTri) × (NoTrans | Trans | ConjTrans) × (NonUnitDiag | UnitDiag)@
--   flag combinations.
-- * 'choleskyBlockedST': Blocked Cholesky factorization ('POTRF') for both
--   'LowerTri' (\(L L^H = A\)) and 'UpperTri' (\(U^H U = A\)).
-- * 'luFactorBlockedST': Blocked LU factorization with partial pivoting
--   ('GETRF') returning @(LU, perm)@ via multi-output 'runTensorST2'.
-- * 'eighBlockedST' \/ 'eigvalshBlockedST': Blocked Householder
--   tridiagonalization ('LATRD' + 'SYR2K'\/'HER2K'), blocked WY reflector
--   accumulation ('ORGTR'\/'UNGTR'), Wilkinson-shift implicit QR ('STEQR'),
--   and ascending eigenpair sort returning @(w, Q)@ via 'runTensorST2' (or
--   eigenvalues-only @w@ via 'runTensorST').
--
-- Each factorization is written ONCE polymorphically over @Float@, @Double@,
-- @Complex Float@, and @Complex Double@ (and static\/dynamic 'IxSet's) using
-- structured 'parForST_' and 'contractUpdateST', so:
--
-- * On **CPU**: 'contractUpdateST' dispatches directly to BLIS-3 SIMD
--   ('blisGemmUpdateSIMD' \/ 'blisSyrkUpdateSIMD') and 'parForST_' dispatches
--   to Argobots parallel workers with Phase-3 'solvePhase3LinalgBlockSize'
--   cache-calibrated blocking.
-- * On **CUDA**: 'TensorST' lowers automatically into cooperative multi-thread
--   CTA kernels with @__syncthreads()@ barriers (verified race-free by
--   'CUDADejaFu') and native @float2@\/@double2@ complex arithmetic.
-- * In **Phase-1 ILP**: virtual 'NFor' input producers fuse directly into
--   'STNewMTab' initializers with zero intermediate scratch buffers.
module Janus.Tensor.Linalg.BlockedST
  ( BlockedLinalgScalar,
    trsmBlockedST,
    choleskyBlockedST,
    luFactorBlockedST,
    eighBlockedST,
    eigvalshBlockedST,
  )
where

import Control.Monad (when)
import Data.Complex (Complex)
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isNothing)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Foreign.Storable (Storable (sizeOf))
import qualified GHC.Generics as G
import Janus.Backend.C.Hardware (HardwareProfile (..), defaultCPUProfile)
import Janus.Tensor.Algebra
  ( MaxT (..),
    RealPart,
    StandardSR,
    TensorScalar,
    TensorSemiring,
  )
import Janus.Tensor.Compile.ILP.LoopModel (solvePhase3LinalgBlockSize)
import Janus.Tensor.DSL
  ( IxExpr (IxOrd, IxPair, IxUnit),
    conjT,
    forIx,
    imagPartT,
    ixOrd,
    lit,
    magSqT,
    mkComplexT,
    quotT,
    realPartT,
    select,
    shapeSize,
    (!),
    (.&&),
    (./=),
    (.<),
    (.<=),
    (.==),
    (.>),
    (.>=),
    (.||),
  )
import Janus.Tensor.IR
  ( Expr,
    STSliceOp (..),
    STTriMask (..),
    STUpdateMode (..),
    Tab,
    mkPairE,
    sndPairE,
  )
import Janus.Tensor.Index (IxFin, IxProd, IxSet (..), IxUnit, sixStaticSize)
import Janus.Tensor.Lower.CPU.BLIS (TriDiag (..), TriSide (..), TriTrans (..), TriUplo (..))
import Janus.Tensor.ST
  ( MTab,
    STCanAccessMTab,
    TensorST,
    TensorSTM,
    contractUpdateST,
    forST_,
    freezeMTab,
    liveMTab,
    mtabSlice2D,
    newMTab,
    newTRef,
    parForST_,
    peekTRef,
    readMTab,
    readTRef,
    reduceST,
    runTensorST,
    runTensorST2,
    sumST,
    whenST,
    whileST,
    writeMTab,
    writeTRef,
  )

--------------------------------------------------------------------------------
-- 0. Polymorphic Real/Complex & Loop Helpers
--------------------------------------------------------------------------------

type BlockedLinalgScalar a =
  ( TensorScalar a,
    TensorScalar (RealPart a),
    Floating a,
    Show a,
    Floating (RealPart a),
    Ord (RealPart a),
    Show (RealPart a),
    TensorSemiring StandardSR a
  )

letValST :: (TensorScalar a) => Expr a -> TensorSTM scope s (Expr a)
letValST e = do
  r <- newTRef e
  pure (peekTRef r)

forRangeST :: Expr Int64 -> Expr Int64 -> (Expr Int64 -> TensorSTM scope s ()) -> TensorSTM scope s ()
forRangeST lo hi body = do
  iRef <- newTRef lo
  whileST (peekTRef iRef .< hi) $ do
    i <- readTRef iRef
    body i
    writeTRef iRef (i + 1)

minI64 :: Expr Int64 -> Expr Int64 -> Expr Int64
minI64 x y = select (x .< y) x y

conjE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr a
conjE x =
  case (eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _) -> conjT x
    (_, Just Refl) -> conjT x
    _ -> x

realE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr (RealPart a)
realE x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> x
    (_, Just Refl, _, _) -> x
    (_, _, Just Refl, _) -> realPartT x
    (_, _, _, Just Refl) -> realPartT x
    _ -> error "BlockedST.realE: unexpected scalar type"

imagE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr (RealPart a)
imagE x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> 0
    (_, Just Refl, _, _) -> 0
    (_, _, Just Refl, _) -> imagPartT x
    (_, _, _, Just Refl) -> imagPartT x
    _ -> error "BlockedST.imagE: unexpected scalar type"

fromRealE :: forall a. (BlockedLinalgScalar a) => Expr (RealPart a) -> Expr a
fromRealE r =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> r
    (_, Just Refl, _, _) -> r
    (_, _, Just Refl, _) -> mkComplexT r 0
    (_, _, _, Just Refl) -> mkComplexT r 0
    _ -> error "BlockedST.fromRealE: unexpected scalar type"

mkComplexOrRealE :: forall a. (BlockedLinalgScalar a) => Expr (RealPart a) -> Expr (RealPart a) -> Expr a
mkComplexOrRealE r i =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> r
    (_, Just Refl, _, _) -> r
    (_, _, Just Refl, _) -> mkComplexT r i
    (_, _, _, Just Refl) -> mkComplexT r i
    _ -> error "BlockedST.mkComplexOrRealE: unexpected scalar type"

scaleRealE :: forall a. (BlockedLinalgScalar a) => Expr (RealPart a) -> Expr a -> Expr a
scaleRealE s x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> s * x
    (_, Just Refl, _, _) -> s * x
    (_, _, Just Refl, _) -> mkComplexT (s * realPartT x) (s * imagPartT x)
    (_, _, _, Just Refl) -> mkComplexT (s * realPartT x) (s * imagPartT x)
    _ -> error "BlockedST.scaleRealE: unexpected scalar type"

magSqE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr (RealPart a)
magSqE x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> x * x
    (_, Just Refl, _, _) -> x * x
    (_, _, Just Refl, _) -> magSqT x
    (_, _, _, Just Refl) -> magSqT x
    _ -> error "BlockedST.magSqE: unexpected scalar type"

l1NormE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr (RealPart a)
l1NormE x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> abs x
    (_, Just Refl, _, _) -> abs x
    (_, _, Just Refl, _) -> abs (realPartT x) + abs (imagPartT x)
    (_, _, _, Just Refl) -> abs (realPartT x) + abs (imagPartT x)
    _ -> error "BlockedST.l1NormE: unexpected scalar type"

maxAbsReImE :: forall a. (BlockedLinalgScalar a) => Expr a -> Expr (RealPart a)
maxAbsReImE x =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> abs x
    (_, Just Refl, _, _) -> abs x
    (_, _, Just Refl, _) ->
      let ar = abs (realPartT x)
          ai = abs (imagPartT x)
       in select (ar .>= ai) ar ai
    (_, _, _, Just Refl) ->
      let ar = abs (realPartT x)
          ai = abs (imagPartT x)
       in select (ar .>= ai) ar ai
    _ -> error "BlockedST.maxAbsReImE: unexpected scalar type"

hypotE :: (TensorScalar r, Floating r, Ord r, Show r) => Expr r -> Expr r -> Expr r
hypotE a b =
  let aa = abs a
      ab = abs b
      hi = select (aa .>= ab) aa ab
      lo = select (aa .>= ab) ab aa
      r = select (hi .> 0) (lo / hi) 0
   in hi * sqrt (1 + r * r)

toSliceOp :: TriTrans -> STSliceOp
toSliceOp = \case
  NoTrans -> STOpNoTrans
  Trans -> STOpTrans
  ConjTrans -> STOpConjTrans

effLowerTri :: TriUplo -> TriTrans -> Bool
effLowerTri LowerTri NoTrans = True
effLowerTri UpperTri NoTrans = False
effLowerTri LowerTri _ = False
effLowerTri UpperTri _ = True

matIx :: (IxSet r, IxSet c) => Expr Int64 -> Expr Int64 -> IxExpr (IxProd r c)
matIx r c = IxPair (IxOrd r) (IxOrd c)

readMat2 :: (IxSet r, IxSet c, TensorScalar a) => MTab s (IxProd r c) a -> Expr Int64 -> Expr Int64 -> Expr a
readMat2 m r c = liveMTab m ! matIx r c

writeMat2 ::
  (STCanAccessMTab scope s sTab, IxSet r, IxSet c, TensorScalar a) =>
  MTab sTab (IxProd r c) a ->
  Expr Int64 ->
  Expr Int64 ->
  Expr a ->
  TensorSTM scope s ()
writeMat2 m r c = writeMTab m (matIx r c)

readMatOp ::
  forall k a s.
  (IxSet k, BlockedLinalgScalar a) =>
  TriTrans ->
  MTab s (IxProd k k) a ->
  Expr Int64 ->
  Expr Int64 ->
  Expr a
readMatOp trans m r c =
  case trans of
    NoTrans -> readMat2 m r c
    Trans -> readMat2 m c r
    ConjTrans -> conjE (readMat2 m c r)

calibratedBlockSizeInt :: forall i a. (IxSet i, TensorScalar a) => Int
calibratedBlockSizeInt =
  let staticN = fromMaybe 0 (sixStaticSize (six @i))
      nb = solvePhase3LinalgBlockSize (HWProfileCPU defaultCPUProfile) staticN (sizeOf (undefined :: a))
   in if staticN >= 1024
        then max 64 nb
        else
          if staticN >= 256
            then max 32 nb
            else max 16 nb

-- | Runtime block size aligned to CUDA's @TILE_K=16@ and CPU BLIS panels for
-- both static and dynamic ('IxDyn') matrix dimensions.
dynamicBlockSizeE :: forall i a. (IxSet i, TensorScalar a) => Expr Int64 -> Expr Int64
dynamicBlockSizeE nE =
  let nbBase = lit (fromIntegral (calibratedBlockSizeInt @i @a))
   in select
        (nE .>= 1024)
        (select (nbBase .> 64) nbBase 64)
        (select (nE .>= 256) (select (nbBase .> 32) nbBase 32) nbBase)

-- | Single-pass associative\/commutative @(maxAbs, rowIdx)@ carrier for
-- parallel partial-pivoting 'reduceST' in 'luFactorBlockedST' (stores as
-- @SIMDPair r Int64@ using hardware CUDA @__shfl_down_sync@).
data ArgMaxPivot a = ArgMaxPivot !(Expr a) !(Expr Int64)
  deriving (G.Generic)

instance (TensorScalar a, Ord a, Num a, Show a) => Semigroup (ArgMaxPivot a) where
  ArgMaxPivot v1 i1 <> ArgMaxPivot v2 i2 =
    let take1 = (i2 .< 0) .|| ((i1 .>= 0) .&& ((v1 .> v2) .|| ((v1 .== v2) .&& (i1 .<= i2))))
     in ArgMaxPivot (select take1 v1 v2) (select take1 i1 i2)

instance (TensorScalar a, Ord a, Num a, Show a) => Monoid (ArgMaxPivot a) where
  mempty = ArgMaxPivot (lit (-1)) (lit (-1))

isSmallStatic :: forall i a. (IxSet i, TensorScalar a) => Bool
isSmallStatic =
  case sixStaticSize (six @i) of
    Just sn -> sn <= calibratedBlockSizeInt @i @a
    Nothing -> False

readTabOp ::
  forall k a.
  (IxSet k, BlockedLinalgScalar a) =>
  TriTrans ->
  Tab (IxProd k k) (Expr a) ->
  Expr Int64 ->
  Expr Int64 ->
  Expr a
readTabOp trans tab r c =
  case trans of
    NoTrans -> tab ! matIx r c
    Trans -> tab ! matIx c r
    ConjTrans -> conjE (tab ! matIx c r)

--------------------------------------------------------------------------------
-- 1. Blocked Triangular Linear Solve (TRSM)
--------------------------------------------------------------------------------

-- | General blocked triangular matrix solve in 'TensorST':
--
-- * 'SideLeft': @op(A) * X = B@ (@A :: k × k@, @B, X :: m × n@, @|k| == |m|@).
-- * 'SideRight': @X * op(A) = B@ (@A :: k × k@, @B, X :: m × n@, @|k| == |n|@).
trsmBlockedST ::
  forall k m n a.
  (IxSet k, IxSet m, IxSet n, BlockedLinalgScalar a) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Tab (IxProd k k) (Expr a) ->
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
trsmBlockedST side uplo trans diag aTab bTab
  | sixStaticSize (six @k) == Just 1 =
      case diag of
        UnitDiag -> bTab
        NonUnitDiag ->
          let d = readTabOp trans aTab 0 0
           in forIx @(IxProd m n) $ \ij ->
                select (l1NormE d .> 0) (bTab ! ij / d) 0
  | otherwise =
  runTensorST $ do
    xMut <- newMTab bTab
    let mE = shapeSize @m
        nE = shapeSize @n
        kE = shapeSize @k
        nbE = lit (fromIntegral (calibratedBlockSizeInt @k @a))
        isLower = effLowerTri uplo trans
        sOpA = toSliceOp trans
        panelLeftWith readA i0 curM =
          parForST_ @n $ \jIx -> do
            let j = ixOrd jIx
            forRangeST 0 curM $ \step -> do
              let p = if isLower then step else curM - 1 - step
                  row = i0 + p
              accRef <- newTRef (readMat2 xMut row j)
              if isLower
                then
                  forRangeST 0 p $ \q -> do
                    let aVal = readA row (i0 + q)
                        xVal = readMat2 xMut (i0 + q) j
                    cur <- readTRef accRef
                    writeTRef accRef (cur - aVal * xVal)
                else
                  forRangeST (p + 1) curM $ \q -> do
                    let aVal = readA row (i0 + q)
                        xVal = readMat2 xMut (i0 + q) j
                    cur <- readTRef accRef
                    writeTRef accRef (cur - aVal * xVal)
              s <- readTRef accRef
              let res = case diag of
                    UnitDiag -> s
                    NonUnitDiag ->
                      let d = readA row row
                       in select (l1NormE d .> 0) (s / d) 0
              writeMat2 xMut row j res
        panelRightWith readA j0 curN =
          parForST_ @m $ \iIx -> do
            let i = ixOrd iIx
            forRangeST 0 curN $ \step -> do
              let p = if not isLower then step else curN - 1 - step
                  col = j0 + p
              accRef <- newTRef (readMat2 xMut i col)
              if not isLower
                then
                  forRangeST 0 p $ \q -> do
                    let xVal = readMat2 xMut i (j0 + q)
                        aVal = readA (j0 + q) col
                    cur <- readTRef accRef
                    writeTRef accRef (cur - xVal * aVal)
                else
                  forRangeST (p + 1) curN $ \q -> do
                    let xVal = readMat2 xMut i (j0 + q)
                        aVal = readA (j0 + q) col
                    cur <- readTRef accRef
                    writeTRef accRef (cur - xVal * aVal)
              s <- readTRef accRef
              let res = case diag of
                    UnitDiag -> s
                    NonUnitDiag ->
                      let d = readA col col
                       in select (l1NormE d .> 0) (s / d) 0
              writeMat2 xMut i col res
    let isSmallTrsm =
          case sixStaticSize (six @k) of
            Just sn -> sn <= max 64 (calibratedBlockSizeInt @k @a)
            Nothing -> False
    if isSmallTrsm
      then case side of
        SideLeft -> panelLeftWith (readTabOp trans aTab) 0 mE
        SideRight -> panelRightWith (readTabOp trans aTab) 0 nE
      else do
        aMut <- newMTab aTab
        let panelLeft = panelLeftWith (readMatOp trans aMut)
            panelRight = panelRightWith (readMatOp trans aMut)
        case side of
          SideLeft -> do
            let nBlks = (mE + nbE - 1) `quotT` nbE
            if isLower
              then
                forRangeST 0 nBlks $ \bi -> do
                  i0 <- letValST (bi * nbE)
                  curM <- letValST (minI64 nbE (mE - i0))
                  panelLeft i0 curM
                  r0 <- letValST (i0 + curM)
                  remM <- letValST (mE - r0)
                  whenST (remM .> 0) $ do
                    let (aROff, aCOff) = case trans of NoTrans -> (r0, i0); _ -> (i0, r0)
                        sA = mtabSlice2D aMut aROff aCOff remM curM kE sOpA
                        sX = mtabSlice2D xMut i0 0 curM nE nE STOpNoTrans
                        sC = mtabSlice2D xMut r0 0 remM nE nE STOpNoTrans
                    contractUpdateST (Proxy @StandardSR) STSubAssign sA sX sC STTriNone
              else
                forRangeST 0 nBlks $ \rev -> do
                  let bi = nBlks - 1 - rev
                  i0 <- letValST (bi * nbE)
                  curM <- letValST (minI64 nbE (mE - i0))
                  panelLeft i0 curM
                  whenST (i0 .> 0) $ do
                    let (aROff, aCOff) = case trans of NoTrans -> (0, i0); _ -> (i0, 0)
                        sA = mtabSlice2D aMut aROff aCOff i0 curM kE sOpA
                        sX = mtabSlice2D xMut i0 0 curM nE nE STOpNoTrans
                        sC = mtabSlice2D xMut 0 0 i0 nE nE STOpNoTrans
                    contractUpdateST (Proxy @StandardSR) STSubAssign sA sX sC STTriNone
          SideRight -> do
            let nBlks = (nE + nbE - 1) `quotT` nbE
            if not isLower
              then
                forRangeST 0 nBlks $ \bj -> do
                  j0 <- letValST (bj * nbE)
                  curN <- letValST (minI64 nbE (nE - j0))
                  panelRight j0 curN
                  c0 <- letValST (j0 + curN)
                  remN <- letValST (nE - c0)
                  whenST (remN .> 0) $ do
                    let (aROff, aCOff) = case trans of NoTrans -> (j0, c0); _ -> (c0, j0)
                        sX = mtabSlice2D xMut 0 j0 mE curN nE STOpNoTrans
                        sA = mtabSlice2D aMut aROff aCOff curN remN kE sOpA
                        sC = mtabSlice2D xMut 0 c0 mE remN nE STOpNoTrans
                    contractUpdateST (Proxy @StandardSR) STSubAssign sX sA sC STTriNone
              else
                forRangeST 0 nBlks $ \rev -> do
                  let bj = nBlks - 1 - rev
                  j0 <- letValST (bj * nbE)
                  curN <- letValST (minI64 nbE (nE - j0))
                  panelRight j0 curN
                  whenST (j0 .> 0) $ do
                    let (aROff, aCOff) = case trans of NoTrans -> (j0, 0); _ -> (0, j0)
                        sX = mtabSlice2D xMut 0 j0 mE curN nE STOpNoTrans
                        sA = mtabSlice2D aMut aROff aCOff curN j0 kE sOpA
                        sC = mtabSlice2D xMut 0 0 mE j0 nE STOpNoTrans
                    contractUpdateST (Proxy @StandardSR) STSubAssign sX sA sC STTriNone
    freezeMTab xMut

--------------------------------------------------------------------------------
-- 2. Blocked Cholesky Factorization (POTRF)
--------------------------------------------------------------------------------

-- | Blocked Cholesky factorization in 'TensorST':
--
-- * 'LowerTri': lower-triangular @L@ satisfying @L * L^H = A@.
-- * 'UpperTri': upper-triangular @U@ satisfying @U^H * U = A@.
choleskyBlockedST ::
  forall n a.
  (IxSet n, BlockedLinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
choleskyBlockedST uplo aTab
  | sixStaticSize (six @n) == Just 1 =
      let diff = realE (aTab ! matIx 0 0)
          diag = select (diff .> 0) (sqrt diff) 0
       in forIx @(IxProd n n) (\_ -> fromRealE diag)
  | otherwise =
  runTensorST $ do
    lMut <- newMTab aTab
    let nE = shapeSize @n
        nbE = lit (fromIntegral (calibratedBlockSizeInt @n @a))
        nBlks = (nE + nbE - 1) `quotT` nbE
        potf2Block k0 r0 = case uplo of
          LowerTri ->
            forRangeST k0 r0 $ \j -> do
              accD <- newTRef (0 :: Expr (RealPart a))
              forRangeST k0 j $ \p -> do
                cur <- readTRef accD
                writeTRef accD (cur + magSqE (readMat2 lMut j p))
              sumSq <- readTRef accD
              let diff = realE (readMat2 lMut j j) - sumSq
                  diag = select (diff .> 0) (sqrt diff) 0
                  invDiag = select (diag .> 0) (1 / diag) 0
              diagVal <- letValST diag
              invD <- letValST invDiag
              writeMat2 lMut j j (fromRealE diagVal)
              forRangeST (j + 1) r0 $ \i -> do
                acc <- newTRef (0 :: Expr a)
                forRangeST k0 j $ \p -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + readMat2 lMut i p * conjE (readMat2 lMut j p))
                s <- readTRef acc
                writeMat2 lMut i j (scaleRealE invD (readMat2 lMut i j - s))
          UpperTri ->
            forRangeST k0 r0 $ \i -> do
              accD <- newTRef (0 :: Expr (RealPart a))
              forRangeST k0 i $ \p -> do
                cur <- readTRef accD
                writeTRef accD (cur + magSqE (readMat2 lMut p i))
              sumSq <- readTRef accD
              let diff = realE (readMat2 lMut i i) - sumSq
                  diag = select (diff .> 0) (sqrt diff) 0
                  invDiag = select (diag .> 0) (1 / diag) 0
              diagVal <- letValST diag
              invD <- letValST invDiag
              writeMat2 lMut i i (fromRealE diagVal)
              forRangeST (i + 1) r0 $ \j -> do
                acc <- newTRef (0 :: Expr a)
                forRangeST k0 i $ \p -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + conjE (readMat2 lMut p i) * readMat2 lMut p j)
                s <- readTRef acc
                writeMat2 lMut i j (scaleRealE invD (readMat2 lMut i j - s))
    -- Zero strictly inactive triangle and zero imaginary part of Hermitian diagonal
    let isComplexDiag = isNothing (eqT @a @(RealPart a))
    parForST_ @n $ \iIx -> do
      let i = ixOrd iIx
      forST_ @n $ \jIx -> do
        let j = ixOrd jIx
        case uplo of
          LowerTri -> do
            whenST (j .> i) (writeMat2 lMut i j 0)
            when isComplexDiag $
              whenST (j .== i) $ do
                v <- readMTab lMut (matIx i i)
                writeMat2 lMut i i (fromRealE (realE v))
          UpperTri -> do
            whenST (j .< i) (writeMat2 lMut i j 0)
            when isComplexDiag $
              whenST (j .== i) $ do
                v <- readMTab lMut (matIx i i)
                writeMat2 lMut i i (fromRealE (realE v))
    if isSmallStatic @n @a
      then potf2Block 0 nE
      else
        forRangeST 0 nBlks $ \bk -> do
          k0 <- letValST (bk * nbE)
          curK <- letValST (minI64 nbE (nE - k0))
          r0 <- letValST (k0 + curK)
          remN <- letValST (nE - r0)
          potf2Block k0 r0
          case uplo of
            LowerTri ->
              whenST (remN .> 0) $ do
                parForST_ @n $ \iIx -> do
                  let i = ixOrd iIx
                  whenST (i .>= r0) $
                    forRangeST k0 r0 $ \p -> do
                      acc <- newTRef (readMat2 lMut i p)
                      forRangeST k0 p $ \q -> do
                        cur <- readTRef acc
                        writeTRef acc (cur - readMat2 lMut i q * conjE (readMat2 lMut p q))
                      s <- readTRef acc
                      let d = realE (readMat2 lMut p p)
                          invD = select (d .> 0) (1 / d) 0
                      writeMat2 lMut i p (scaleRealE invD s)
                let sL21 = mtabSlice2D lMut r0 k0 remN curK nE STOpNoTrans
                    sL21H = mtabSlice2D lMut r0 k0 curK remN nE STOpConjTrans
                    sC22 = mtabSlice2D lMut r0 r0 remN remN nE STOpNoTrans
                contractUpdateST (Proxy @StandardSR) STSubAssign sL21 sL21H sC22 STTriLower
            UpperTri ->
              whenST (remN .> 0) $ do
                parForST_ @n $ \jIx -> do
                  let j = ixOrd jIx
                  whenST (j .>= r0) $
                    forRangeST k0 r0 $ \p -> do
                      acc <- newTRef (readMat2 lMut p j)
                      forRangeST k0 p $ \q -> do
                        cur <- readTRef acc
                        writeTRef acc (cur - conjE (readMat2 lMut q p) * readMat2 lMut q j)
                      s <- readTRef acc
                      let d = realE (readMat2 lMut p p)
                          invD = select (d .> 0) (1 / d) 0
                      writeMat2 lMut p j (scaleRealE invD s)
                let sU12H = mtabSlice2D lMut k0 r0 remN curK nE STOpConjTrans
                    sU12 = mtabSlice2D lMut k0 r0 curK remN nE STOpNoTrans
                    sC22 = mtabSlice2D lMut r0 r0 remN remN nE STOpNoTrans
                contractUpdateST (Proxy @StandardSR) STSubAssign sU12H sU12 sC22 STTriUpper
    freezeMTab lMut

--------------------------------------------------------------------------------
-- 3. Blocked LU Factorization with Partial Pivoting (GETRF)
--------------------------------------------------------------------------------

-- | Blocked LU factorization with partial pivoting returning @(LU, perm)@ from
-- a single multi-output 'runTensorST2' execution satisfying @P A = L U@.
luFactorBlockedST ::
  forall n a.
  (IxSet n, BlockedLinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  (Tab (IxProd n n) (Expr a), Tab n (Expr Int64))
luFactorBlockedST aTab =
  runTensorST2 $ do
    luMut <- newMTab aTab
    permMut <- newMTab (forIx @n ixOrd)
    let nE = shapeSize @n
    nbE <- letValST (dynamicBlockSizeE @n @a nE)
    let nBlks = (nE + nbE - 1) `quotT` nbE
    if isSmallStatic @n @a
      then
        forRangeST 0 nE $ \k -> do
          pivRef <- newTRef k
          maxRef <- newTRef (l1NormE (readMat2 luMut k k))
          forRangeST (k + 1) nE $ \r -> do
            let av = l1NormE (readMat2 luMut r k)
            curMax <- readTRef maxRef
            whenST (av .> curMax) $ do
              writeTRef maxRef av
              writeTRef pivRef r
          piv <- readTRef pivRef
          whenST (piv ./= k) $ do
            pk <- readMTab permMut (IxOrd k)
            pp <- readMTab permMut (IxOrd piv)
            writeMTab permMut (IxOrd k) pp
            writeMTab permMut (IxOrd piv) pk
            parForST_ @n $ \cIx -> do
              let c = ixOrd cIx
              v1 <- readMTab luMut (matIx k c)
              v2 <- readMTab luMut (matIx piv c)
              writeMat2 luMut k c v2
              writeMat2 luMut piv c v1
          diag <- readMTab luMut (matIx k k)
          whenST (l1NormE diag .> 0) $
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST (i .> k) $ do
                lik <- letValST (readMat2 luMut i k / diag)
                writeMat2 luMut i k lik
                forRangeST (k + 1) nE $ \c -> do
                  let aic = readMat2 luMut i c
                      ukc = readMat2 luMut k c
                  writeMat2 luMut i c (aic - lik * ukc)
      else do
        ipivMut <- newMTab (forIx @n (\_ -> lit (0 :: Int64)))
        forRangeST 0 nBlks $ \bk -> do
          k0 <- letValST (bk * nbE)
          curK <- letValST (minI64 nbE (nE - k0))
          r0 <- letValST (k0 + curK)
          remN <- letValST (nE - r0)
          -- 1. Unblocked GETF2 on panel columns [k0 .. r0)
          pivPairRef <- newTRef (mkPairE (lit (-1 :: RealPart a)) (lit (0 :: Int64)))
          forRangeST 0 curK $ \j -> do
            k <- letValST (k0 + j)
            reduceST @(ArgMaxPivot (RealPart a)) @n pivPairRef $ \rIx ->
              let r = ixOrd rIx
                  av = select (r .>= k) (l1NormE (readMat2 luMut r k)) (lit (-1))
               in ArgMaxPivot av r
            pivPair <- readTRef pivPairRef
            let pivIdx = sndPairE pivPair
            piv <- letValST (select (pivIdx .>= k) pivIdx k)
            writeMTab ipivMut (IxOrd j) piv
            whenST (piv ./= k) $ do
              pk <- readMTab permMut (IxOrd k)
              pp <- readMTab permMut (IxOrd piv)
              writeMTab permMut (IxOrd k) pp
              writeMTab permMut (IxOrd piv) pk
              forRangeST k0 r0 $ \c -> do
                v1 <- readMTab luMut (matIx k c)
                v2 <- readMTab luMut (matIx piv c)
                writeMat2 luMut k c v2
                writeMat2 luMut piv c v1
            diag <- readMTab luMut (matIx k k)
            whenST (l1NormE diag .> 0) $
              parForST_ @n $ \iIx -> do
                let i = ixOrd iIx
                whenST (i .> k) $ do
                  lik <- letValST (readMat2 luMut i k / diag)
                  writeMat2 luMut i k lik
                  forRangeST (k + 1) r0 $ \c -> do
                    let aic = readMat2 luMut i c
                        ukc = readMat2 luMut k c
                    writeMat2 luMut i c (aic - lik * ukc)
          -- 2. Deferred column-parallel row swaps on [0 .. k0) and [r0 .. n)
          whenST ((k0 .> 0) .|| (remN .> 0)) $
            parForST_ @n $ \cIx -> do
              let c = ixOrd cIx
              whenST ((c .< k0) .|| (c .>= r0)) $
                forRangeST 0 curK $ \j -> do
                  let rowK = k0 + j
                  piv <- readMTab ipivMut (IxOrd j)
                  whenST (piv ./= rowK) $ do
                    v1 <- readMTab luMut (matIx rowK c)
                    v2 <- readMTab luMut (matIx piv c)
                    writeMat2 luMut rowK c v2
                    writeMat2 luMut piv c v1
          -- 3. Panel unit-lower TRSM (L11 * U12 = A12) + Trailing GEMM
          whenST (remN .> 0) $ do
            parForST_ @n $ \cIx -> do
              let c = ixOrd cIx
              whenST (c .>= r0) $
                forRangeST k0 r0 $ \p -> do
                  acc <- newTRef (readMat2 luMut p c)
                  forRangeST k0 p $ \q -> do
                    cur <- readTRef acc
                    writeTRef acc (cur - readMat2 luMut p q * readMat2 luMut q c)
                  s <- readTRef acc
                  writeMat2 luMut p c s
            let sL21 = mtabSlice2D luMut r0 k0 remN curK nE STOpNoTrans
                sU12 = mtabSlice2D luMut k0 r0 curK remN nE STOpNoTrans
                sA22 = mtabSlice2D luMut r0 r0 remN remN nE STOpNoTrans
            contractUpdateST (Proxy @StandardSR) STSubAssign sL21 sU12 sA22 STTriNone
    pure (luMut, permMut)

--------------------------------------------------------------------------------
-- 4. Blocked Symmetric / Hermitian Eigensolver (SYEV / HEEV)
--------------------------------------------------------------------------------

type EighPanel = IxFin 32

-- | Householder reflector @larfg@ on column @col@ of @work[startRow .. n-1, col]@
-- such that @H^H x = beta * e_0@ with REAL @beta@ and @H = I - tau v v^H@,
-- storing @v[1..len-1]@ back into @work[startRow+1 .. n-1, col]@ and writing
-- @(beta, tau)@ into @eMut[col]@ and @tauMut[col]@.
larfgColST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  MTab s (IxProd n n) a ->
  MTab s n (RealPart a) ->
  MTab s n a ->
  Expr Int64 -> -- col index k
  Expr Int64 -> -- startRow = k + 1
  Expr Int64 -> -- n
  TensorST s ()
larfgColST workMut eMut tauMut col startRow _nE = do
  alpha <- readMTab workMut (matIx startRow col)
  ar <- letValST (realE alpha)
  ai <- letValST (imagE alpha)
  maxRef <- newTRef (0 :: Expr (RealPart a))
  reduceST @(MaxT (Expr (RealPart a))) @n maxRef $ \rIx ->
    let r = ixOrd rIx
     in MaxT (select (r .>= startRow) (maxAbsReImE (readMat2 workMut r col)) 0)
  maxA <- readTRef maxRef
  betaRef <- newTRef ar
  tauRef <- newTRef (0 :: Expr a)
  whenST (maxA .> 0) $ do
    invMax <- letValST (1 / maxA)
    ssqRef <- newTRef (0 :: Expr (RealPart a))
    sumST @n ssqRef $ \rIx ->
      let r = ixOrd rIx
          scaled = scaleRealE invMax (readMat2 workMut r col)
       in select (r .> startRow) (magSqE scaled) 0
    tailSq <- readTRef ssqRef
    whenST ((tailSq .> 0) .|| (ai ./= 0)) $ do
      let arS = ar * invMax
          aiS = ai * invMax
          xnorm = maxA * sqrt (arS * arS + aiS * aiS + tailSq)
          beta = select (ar .>= 0) (negate xnorm) xnorm
      betaV <- letValST beta
      let tauV = mkComplexOrRealE @a ((betaV - ar) / betaV) (negate ai / betaV)
          denom = mkComplexOrRealE @a (ar - betaV) ai
      denomV <- letValST denom
      writeTRef betaRef betaV
      writeTRef tauRef tauV
      parForST_ @n $ \rIx -> do
        let r = ixOrd rIx
        whenST (r .> startRow) $ do
          v <- readMTab workMut (matIx r col)
          writeMat2 workMut r col (v / denomV)
  bOut <- readTRef betaRef
  tOut <- readTRef tauRef
  writeMTab eMut (IxOrd col) bOut
  writeMTab tauMut (IxOrd col) tOut

-- | Stage 1: Blocked Householder tridiagonalization ('LATRD' + 'SYR2K'\/'HER2K'
-- via 'STContractUpdate') + unblocked tail ('HETD2') on the lower triangle of
-- @workMut (n × n)@.
tridiagBlockedST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  MTab s (IxProd n n) a ->
  MTab s n (RealPart a) -> -- d (diagonal)
  MTab s n (RealPart a) -> -- e (subdiagonal)
  MTab s n a -> -- tau
  MTab s (IxProd n EighPanel) a -> -- V panel (n × 32)
  MTab s (IxProd n EighPanel) a -> -- W panel (n × 32)
  MTab s (IxProd n (IxFin 1)) a -> -- pCol (n × 1)
  TensorST s ()
tridiagBlockedST workMut dMut eMut tauMut vPanel wPanel pCol = do
  let nE = shapeSize @n
      nbE = 32 :: Expr Int64
      skipBlocked = maybe False (<= 33) (sixStaticSize (six @n))
      nPanels = if skipBlocked then 0 else select (nE .> (nbE + 1)) ((nE - (nbE + 1) + (nbE - 1)) `quotT` nbE) 0
      mirrorUpper startR =
        parForST_ @(IxProd n n) $ \(IxPair rIx cIx) -> do
          let r = ixOrd rIx
              c = ixOrd cIx
          whenST ((r .>= startR) .&& (c .> r)) $ do
            v <- readMTab workMut (matIx c r)
            writeMat2 workMut r c (conjE v)
          whenST ((r .>= startR) .&& (c .== r)) $ do
            v <- readMTab workMut (matIx r r)
            writeMat2 workMut r r (fromRealE (realE v))
  t1Col <- newMTab (forIx @(IxProd EighPanel (IxFin 1)) (\_ -> 0 :: Expr a))
  t2Col <- newMTab (forIx @(IxProd EighPanel (IxFin 1)) (\_ -> 0 :: Expr a))
  -- 1a. Blocked panels via LATRD + two STTriLower STContractUpdates
  if skipBlocked
    then pure ()
    else do
      -- Mirror lower triangle to upper triangle once so dense GEMV reads contiguous rows
      mirrorUpper 0
      forRangeST 0 nPanels $ \bp -> do
        k0 <- letValST (bp * nbE)
        m <- letValST (nE - k0)
        forRangeST 0 nbE $ \j -> do
          k <- letValST (k0 + j)
          -- Update column k (rows k..n-1) from previous j panel reflectors
          whenST (j .> 0) $
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST ((i .>= j) .&& (i .< m)) $ do
                acc <- newTRef (0 :: Expr a)
                forRangeST 0 j $ \p -> do
                  let vip = readMat2 vPanel i p
                      wjp = readMat2 wPanel j p
                      wip = readMat2 wPanel i p
                      vjp = readMat2 vPanel j p
                  cur <- readTRef acc
                  writeTRef acc (cur + vip * conjE wjp + wip * conjE vjp)
                s <- readTRef acc
                old <- readMTab workMut (matIx (k0 + i) k)
                let upd = old - s
                    fin = select (i .== j) (fromRealE (realE upd)) upd
                writeMat2 workMut (k0 + i) k fin
          -- Record real diagonal
          writeMTab dMut (IxOrd k) (realE (readMat2 workMut k k))
          -- Generate Householder reflector on work[k+1..n-1, k]
          larfgColST workMut eMut tauMut k (k + 1) nE
          tauK <- readMTab tauMut (IxOrd k)
          -- Fill V[:, j]
          parForST_ @n $ \iIx -> do
            let i = ixOrd iIx
            whenST (i .< m) $ do
              let vVal =
                    select
                      (i .<= j)
                      0
                      (select (i .== (j + 1)) 1 (readMat2 workMut (k0 + i) k))
              writeMat2 vPanel i j vVal
          -- Compute W[:, j]
          let tauNonZero = l1NormE tauK .> 0
          whenST (select tauNonZero (lit False) (lit True)) $
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST (i .< m) (writeMat2 wPanel i j 0)
          whenST tauNonZero $ do
            -- Zero W[0..j, j]
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST (i .<= j) (writeMat2 wPanel i j 0)
            -- Hermitian matvec p[j+1..m-1] = A[k+1..n-1, k+1..n-1] * V[j+1..m-1, j]
            -- via STContractUpdate (AVX-512 GEMV on CPU, 16-SM coalesced warp-per-row GEMV on CUDA)
            subLen <- letValST (m - (j + 1))
            whenST (subLen .> 0) $ do
              let sA = mtabSlice2D workMut (k + 1) (k + 1) subLen subLen nE STOpNoTrans
                  sVCol = mtabSlice2D vPanel (j + 1) j subLen 1 nbE STOpNoTrans
                  sPSub = mtabSlice2D pCol (j + 1) 0 subLen 1 1 STOpNoTrans
              contractUpdateST (Proxy @StandardSR) STAssign sA sVCol sPSub STTriNone
            -- Deferred panel correction:
            --   t1 = W_prev^H * v, t2 = V_prev^H * v (parallel warp GEMV)
            --   p -= V_prev * t1 + W_prev * t2 (single parallel pass)
            whenST ((j .> 0) .&& (subLen .> 0)) $ do
              let sWHPrev = mtabSlice2D wPanel (j + 1) 0 j subLen nbE STOpConjTrans
                  sVHPrev = mtabSlice2D vPanel (j + 1) 0 j subLen nbE STOpConjTrans
                  sVCol = mtabSlice2D vPanel (j + 1) j subLen 1 nbE STOpNoTrans
                  sT1 = mtabSlice2D t1Col 0 0 j 1 1 STOpNoTrans
                  sT2 = mtabSlice2D t2Col 0 0 j 1 1 STOpNoTrans
              contractUpdateST (Proxy @StandardSR) STAssign sWHPrev sVCol sT1 STTriNone
              contractUpdateST (Proxy @StandardSR) STAssign sVHPrev sVCol sT2 STTriNone
              parForST_ @n $ \iIx -> do
                let i = ixOrd iIx
                whenST ((i .> j) .&& (i .< m)) $ do
                  acc <- newTRef (readMat2 pCol i 0)
                  forRangeST 0 j $ \p -> do
                    cur <- readTRef acc
                    let t1p = readMat2 t1Col p 0
                        t2p = readMat2 t2Col p 0
                    writeTRef acc (cur - readMat2 vPanel i p * t1p - readMat2 wPanel i p * t2p)
                  fin <- readTRef acc
                  writeMat2 pCol i 0 fin
            -- Scale p *= tau_k, alphaW = 0.5 * conj(tau_k) * (v^H p), W[:, j] = p - alphaW * v
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST ((i .> j) .&& (i .< m)) $ do
                pi0 <- readMTab pCol (matIx i 0)
                writeMat2 pCol i 0 (tauK * pi0)
            vpRef <- newTRef (0 :: Expr a)
            sumST @n vpRef $ \iIx ->
              let i = ixOrd iIx
               in select ((i .> j) .&& (i .< m)) (conjE (readMat2 vPanel i j) * readMat2 pCol i 0) 0
            vp <- readTRef vpRef
            alphaW <- letValST (scaleRealE 0.5 (conjE tauK) * vp)
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST ((i .> j) .&& (i .< m)) $ do
                let piS = readMat2 pCol i 0
                    vi = readMat2 vPanel i j
                writeMat2 wPanel i j (piS - alphaW * vi)
        -- Blocked HER2K/SYR2K trailing update: work[r0:, r0:] -= V_sub * W_sub^H + W_sub * V_sub^H
        r0 <- letValST (k0 + nbE)
        remN <- letValST (nE - r0)
        whenST (remN .> 0) $ do
          let sV = mtabSlice2D vPanel nbE 0 remN nbE nbE STOpNoTrans
              sWH = mtabSlice2D wPanel nbE 0 nbE remN nbE STOpConjTrans
              sW = mtabSlice2D wPanel nbE 0 remN nbE nbE STOpNoTrans
              sVH = mtabSlice2D vPanel nbE 0 nbE remN nbE STOpConjTrans
              sC = mtabSlice2D workMut r0 r0 remN remN nE STOpNoTrans
          contractUpdateST (Proxy @StandardSR) STSubAssign sV sWH sC STTriLower
          contractUpdateST (Proxy @StandardSR) STSubAssign sW sVH sC STTriLower
          -- Keep trailing Hermitian diagonal strictly real & mirror lower -> upper
          parForST_ @n $ \iIx -> do
            let i = ixOrd iIx
            whenST (i .>= r0) $ do
              v <- readMTab workMut (matIx i i)
              writeMat2 workMut i i (fromRealE (realE v))
          mirrorUpper r0
  -- 1b. Final unblocked HETD2 on trailing rows [startTail .. n-2]
  startTail <- letValST (nPanels * nbE)
  whenST (nE .> 1) $
    forRangeST startTail (nE - 1) $ \k -> do
      writeMTab dMut (IxOrd k) (realE (readMat2 workMut k k))
      larfgColST workMut eMut tauMut k (k + 1) nE
      tauK <- readMTab tauMut (IxOrd k)
      whenST (l1NormE tauK .> 0) $ do
        subLen <- letValST (nE - k - 1)
        -- Store v[0..subLen-1] in column 0 of vPanel
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let vVal = select (i .== 0) 1 (readMat2 workMut (k + 1 + i) k)
            writeMat2 vPanel i 0 vVal
        -- Parallel Hermitian matvec p = A_sub * v
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let rowI = k + 1 + i
            acc <- newTRef (scaleRealE (realE (readMat2 workMut rowI rowI)) (readMat2 vPanel i 0))
            forRangeST 0 i $ \c -> do
              cur <- readTRef acc
              writeTRef acc (cur + readMat2 workMut rowI (k + 1 + c) * readMat2 vPanel c 0)
            forRangeST (i + 1) subLen $ \c -> do
              cur <- readTRef acc
              writeTRef acc (cur + conjE (readMat2 workMut (k + 1 + c) rowI) * readMat2 vPanel c 0)
            s <- readTRef acc
            writeMat2 pCol i 0 (tauK * s)
        vpRef <- newTRef (0 :: Expr a)
        sumST @n vpRef $ \iIx ->
          let i = ixOrd iIx
           in select (i .< subLen) (conjE (readMat2 vPanel i 0) * readMat2 pCol i 0) 0
        vp <- readTRef vpRef
        alphaW <- letValST (scaleRealE 0.5 (conjE tauK) * vp)
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            piS <- readMTab pCol (matIx i 0)
            writeMat2 pCol i 0 (piS - alphaW * readMat2 vPanel i 0)
        -- Parallel rank-2 lower-triangle update
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let vi = readMat2 vPanel i 0
                wi = readMat2 pCol i 0
                rowI = k + 1 + i
            forRangeST 0 (i + 1) $ \c -> do
              let vc = readMat2 vPanel c 0
                  wc = readMat2 pCol c 0
                  colC = k + 1 + c
              old <- readMTab workMut (matIx rowI colC)
              let upd = old - (vi * conjE wc + wi * conjE vc)
                  fin = select (i .== c) (fromRealE (realE upd)) upd
              writeMat2 workMut rowI colC fin
  whenST (nE .> 0) $
    writeMTab dMut (IxOrd (nE - 1)) (realE (readMat2 workMut (nE - 1) (nE - 1)))

-- | Stage 2: Blocked @ORGTR@ / @UNGTR@ building @Q_1^H@ from the Householder
-- reflectors stored below the subdiagonal of @workMut@ via WY factor @T@ and
-- two Level-3 'STContractUpdate' GEMM calls per block.
formQHBlockedST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  MTab s (IxProd n n) a -> -- work (reflectors)
  MTab s n a -> -- tau
  MTab s (IxProd n n) a -> -- qh (out)
  MTab s (IxProd n EighPanel) a -> -- V panel (n × 32)
  MTab s (IxProd n EighPanel) a -> -- tmp panel (n × 32)
  MTab s (IxProd EighPanel EighPanel) a -> -- T (32 × 32)
  TensorST s ()
formQHBlockedST workMut tauMut qhMut vPanel tmpPanel tMat = do
  let nE = shapeSize @n
      nbE = 32 :: Expr Int64
  -- Initialize Q_1^H = I
  parForST_ @n $ \iIx -> do
    let i = ixOrd iIx
    forST_ @n $ \jIx -> do
      let j = ixOrd jIx
      writeMat2 qhMut i j (select (i .== j) 1 0)
  whenST (nE .> 1) $
    if maybe False (<= 16) (sixStaticSize (six @n))
      then
        -- Unblocked ORGTR/UNGTR for small static matrices (avoids emitting dead BLIS GEMM C code)
        forRangeST 0 (nE - 1) $ \rev -> do
          k <- letValST (nE - 2 - rev)
          tauK <- readMTab tauMut (IxOrd k)
          whenST (l1NormE tauK .> 0) $ do
            -- Q_1^H[k+1..n-1, k+1..n-1] -= tau_k^H * (Q_1^H * v) * v^H
            -- Wait: H_k = I - tau_k v v^H => H_k^H = I - conj(tau_k) v v^H, so Q_1^H <- Q_1^H * H_k^H
            let conjTau = conjE tauK
            parForST_ @n $ \iIx -> do
              let i = ixOrd iIx
              whenST (i .> k) $ do
                acc <- newTRef (readMat2 qhMut i (k + 1))
                forRangeST (k + 2) nE $ \c -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + readMat2 qhMut i c * readMat2 workMut c k)
                s <- readTRef acc
                w <- letValST (conjTau * s)
                writeMat2 qhMut i (k + 1) (readMat2 qhMut i (k + 1) - w)
                forRangeST (k + 2) nE $ \c -> do
                  let old = readMat2 qhMut i c
                  writeMat2 qhMut i c (old - w * conjE (readMat2 workMut c k))
      else do
        let nRefl = nE - 1
            nBlks = (nRefl + nbE - 1) `quotT` nbE
        forRangeST 0 nBlks $ \rev -> do
          let bi = nBlks - 1 - rev
          k0 <- letValST (bi * nbE)
          curB <- letValST (minI64 nbE (nRefl - k0))
          m <- letValST (nE - (k0 + 1))
          -- 1. Extract unit lower trapezoidal V (m × curB, stride 32)
          parForST_ @n $ \iIx -> do
            let i = ixOrd iIx
            whenST (i .< m) $
              forRangeST 0 curB $ \j -> do
                let vVal =
                      select
                        (i .< j)
                        0
                        (select (i .== j) 1 (readMat2 workMut (k0 + 1 + i) (k0 + j)))
                writeMat2 vPanel i j vVal
          -- 2. Build upper triangular WY factor T (curB × curB, stride 32)
          parForST_ @EighPanel $ \rIx -> do
            let r = ixOrd rIx
            forST_ @EighPanel $ \cIx -> writeMat2 tMat r (ixOrd cIx) 0
          forRangeST 0 curB $ \j -> do
            tauJ <- readMTab tauMut (IxOrd (k0 + j))
            writeMat2 tMat j j tauJ
            whenST (j .> 0) $ do
              forRangeST 0 j $ \p -> do
                acc <- newTRef (0 :: Expr a)
                forRangeST j m $ \i -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + conjE (readMat2 vPanel i p) * readMat2 vPanel i j)
                s <- readTRef acc
                writeMat2 tMat p j (negate tauJ * s)
              forRangeST 0 j $ \r -> do
                acc <- newTRef (0 :: Expr a)
                forRangeST r j $ \p -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + readMat2 tMat r p * readMat2 tMat p j)
                val <- readTRef acc
                writeMat2 tMat r j val
          -- 3. tmpPanel := qhSub * V  (m × curB)
          let sQH = mtabSlice2D qhMut (k0 + 1) (k0 + 1) m m nE STOpNoTrans
              sV = mtabSlice2D vPanel 0 0 m curB nbE STOpNoTrans
              sTmp = mtabSlice2D tmpPanel 0 0 m curB nbE STOpNoTrans
          contractUpdateST (Proxy @StandardSR) STAssign sQH sV sTmp STTriNone
          -- 4. tmpPanel <- tmpPanel * T^H  (parallel over rows i)
          parForST_ @n $ \iIx -> do
            let i = ixOrd iIx
            whenST (i .< m) $
              forRangeST 0 curB $ \j -> do
                acc <- newTRef (0 :: Expr a)
                forRangeST j curB $ \p -> do
                  cur <- readTRef acc
                  writeTRef acc (cur + readMat2 tmpPanel i p * conjE (readMat2 tMat j p))
                val <- readTRef acc
                writeMat2 tmpPanel i j val
          -- 5. qhSub -= tmpPanel * V^H
          let sVH = mtabSlice2D vPanel 0 0 curB m nbE STOpConjTrans
          contractUpdateST (Proxy @StandardSR) STSubAssign sTmp sVH sQH STTriNone

-- | Stage 3: Implicit QR algorithm with Wilkinson shift ('STEQR') on real
-- symmetric tridiagonal @(d, e)@, optionally applying real Givens rotations in
-- parallel to rows of @Q^H@.
steqrBlockedST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  Bool -> -- needVecs
  MTab s n (RealPart a) -> -- d
  MTab s n (RealPart a) -> -- e
  MTab s (IxProd n n) a -> -- qh (ignored when not needVecs)
  TensorST s ()
steqrBlockedST needVecs dMut eMut qhMut = do
  let nE = shapeSize @n
      epsE :: Expr (RealPart a)
      epsE = case eqT @(RealPart a) @Float of
        Just Refl -> 1.1920929e-7
        Nothing -> 2.220446049250313e-16
      maxIter = select (30 * nE .> 64) (30 * nE) 64
  if needVecs
    then do
      -- Batched-Givens STEQR for eigenvectors:
      -- Each QR sweep runs its deflation search and entire (m - l) bulge chase
      -- inside leader-coalesceable serial blocks (ZERO grid syncs per Givens!),
      -- storing (cVec[k], sVec[k]), then applies all (m - l) rotations to Q^H
      -- in ONE fused coalesced parForST_ carrying the rotating row in a register.
      cVec <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
      sVec <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
      mBox <- newMTab (forIx @IxUnit (\_ -> 0 :: Expr Int64))
      whenST (nE .> 1) $ do
        lRef <- newTRef (0 :: Expr Int64)
        iterRef <- newTRef (0 :: Expr Int64)
        doneRef <- newTRef (lit False)
        whileST ((peekTRef lRef .< nE) .&& select (peekTRef doneRef) (lit False) (lit True)) $ do
          l <- readTRef lRef
          -- Coalesceable leader-only deflation scan (zero inner grid barriers)
          whenST (lit True) $ do
            mRef <- newTRef l
            mDoneRef <- newTRef (lit False)
            whileST ((peekTRef mRef .< (nE - 1)) .&& select (peekTRef mDoneRef) (lit False) (lit True)) $ do
              mCur <- readTRef mRef
              em <- readMTab eMut (IxOrd mCur)
              dm <- readMTab dMut (IxOrd mCur)
              dm1 <- readMTab dMut (IxOrd (mCur + 1))
              let thresh = epsE * (abs dm + abs dm1)
                  deflate = abs em .<= thresh
              whenST deflate $ do
                writeMTab eMut (IxOrd mCur) 0
                writeTRef mDoneRef (lit True)
              whenST (select deflate (lit False) (lit True)) $
                writeTRef mRef (mCur + 1)
            mFin <- readTRef mRef
            writeMTab mBox IxUnit mFin
          m <- readMTab mBox IxUnit
          whenST (m .== l) $
            writeTRef lRef (l + 1)
          whenST (m ./= l) $ do
            it <- readTRef iterRef
            whenST (it .>= maxIter) $
              writeTRef doneRef (lit True)
            whenST (it .< maxIter) $ do
              writeTRef iterRef (it + 1)
              -- Coalesceable leader-only bulge chase recording (cVec, sVec)
              whenST (m .> l) $ do
                dm1 <- readMTab dMut (IxOrd (m - 1))
                dm <- readMTab dMut (IxOrd m)
                em1 <- readMTab eMut (IxOrd (m - 1))
                let delta = 0.5 * (dm1 - dm)
                    rShift = hypotE delta em1
                    denom = delta + select (delta .>= 0) rShift (negate rShift)
                    mu = select (denom .== 0) dm (dm - (em1 * em1) / denom)
                dl <- readMTab dMut (IxOrd l)
                el <- readMTab eMut (IxOrd l)
                xRef <- newTRef (dl - mu)
                zRef <- newTRef el
                forRangeST l m $ \k -> do
                  x <- readTRef xRef
                  z <- readTRef zRef
                  let rG = hypotE x z
                      cG = select (z .== 0) 1 (select (rG .== 0) 1 (x / rG))
                      sG = select (z .== 0) 0 (select (rG .== 0) 0 (z / rG))
                  cGV <- letValST cG
                  sGV <- letValST sG
                  writeMTab cVec (IxOrd k) cGV
                  writeMTab sVec (IxOrd k) sGV
                  whenST (k .> l) $
                    writeMTab eMut (IxOrd (k - 1)) (select (z .== 0) x rG)
                  dk <- readMTab dMut (IxOrd k)
                  dk1 <- readMTab dMut (IxOrd (k + 1))
                  ek <- readMTab eMut (IxOrd k)
                  let newDk = cGV * cGV * dk + 2 * cGV * sGV * ek + sGV * sGV * dk1
                      newDk1 = sGV * sGV * dk - 2 * cGV * sGV * ek + cGV * cGV * dk1
                      newEk = cGV * sGV * (dk1 - dk) + (cGV * cGV - sGV * sGV) * ek
                  newEkV <- letValST newEk
                  writeMTab dMut (IxOrd k) newDk
                  writeMTab dMut (IxOrd (k + 1)) newDk1
                  writeMTab eMut (IxOrd k) newEkV
                  whenST ((k + 1) .< m) $ do
                    ek1 <- readMTab eMut (IxOrd (k + 1))
                    writeTRef xRef newEkV
                    writeTRef zRef (sGV * ek1)
                    writeMTab eMut (IxOrd (k + 1)) (cGV * ek1)
              -- Single fused coalesced pass applying all (m - l) Givens rotations
              parForST_ @n $ \cIx -> do
                let c = ixOrd cIx
                curRef <- newTRef (readMat2 qhMut l c)
                forRangeST l m $ \k -> do
                  cGV <- readMTab cVec (IxOrd k)
                  sGV <- readMTab sVec (IxOrd k)
                  aVal <- readTRef curRef
                  bVal <- readMTab qhMut (matIx (k + 1) c)
                  writeMat2 qhMut k c (scaleRealE cGV aVal + scaleRealE sGV bVal)
                  writeTRef curRef (scaleRealE cGV bVal - scaleRealE sGV aVal)
                finVal <- readTRef curRef
                writeMat2 qhMut m c finVal
    else
      -- Eigenvalues-only STEQR: 100% collective-free so CUDA coalesces the entire
      -- QR iteration onto thread 0 with zero grid barriers.
      whenST (nE .> 1) $ do
        lRef <- newTRef (0 :: Expr Int64)
        iterRef <- newTRef (0 :: Expr Int64)
        doneRef <- newTRef (lit False)
        whileST ((peekTRef lRef .< nE) .&& select (peekTRef doneRef) (lit False) (lit True)) $ do
          l <- readTRef lRef
          mRef <- newTRef l
          mDoneRef <- newTRef (lit False)
          whileST ((peekTRef mRef .< (nE - 1)) .&& select (peekTRef mDoneRef) (lit False) (lit True)) $ do
            m <- readTRef mRef
            em <- readMTab eMut (IxOrd m)
            dm <- readMTab dMut (IxOrd m)
            dm1 <- readMTab dMut (IxOrd (m + 1))
            let thresh = epsE * (abs dm + abs dm1)
                deflate = abs em .<= thresh
            whenST deflate $ do
              writeMTab eMut (IxOrd m) 0
              writeTRef mDoneRef (lit True)
            whenST (select deflate (lit False) (lit True)) $
              writeTRef mRef (m + 1)
          m <- readTRef mRef
          whenST (m .== l) $
            writeTRef lRef (l + 1)
          whenST (m ./= l) $ do
            it <- readTRef iterRef
            whenST (it .>= maxIter) $
              writeTRef doneRef (lit True)
            whenST (it .< maxIter) $ do
              writeTRef iterRef (it + 1)
              dm1 <- readMTab dMut (IxOrd (m - 1))
              dm <- readMTab dMut (IxOrd m)
              em1 <- readMTab eMut (IxOrd (m - 1))
              let delta = 0.5 * (dm1 - dm)
                  rShift = hypotE delta em1
                  denom = delta + select (delta .>= 0) rShift (negate rShift)
                  mu = select (denom .== 0) dm (dm - (em1 * em1) / denom)
              dl <- readMTab dMut (IxOrd l)
              el <- readMTab eMut (IxOrd l)
              xRef <- newTRef (dl - mu)
              zRef <- newTRef el
              forRangeST l m $ \k -> do
                x <- readTRef xRef
                z <- readTRef zRef
                let rG = hypotE x z
                    cG = select (z .== 0) 1 (select (rG .== 0) 1 (x / rG))
                    sG = select (z .== 0) 0 (select (rG .== 0) 0 (z / rG))
                cGV <- letValST cG
                sGV <- letValST sG
                whenST (k .> l) $
                  writeMTab eMut (IxOrd (k - 1)) (select (z .== 0) x rG)
                dk <- readMTab dMut (IxOrd k)
                dk1 <- readMTab dMut (IxOrd (k + 1))
                ek <- readMTab eMut (IxOrd k)
                let newDk = cGV * cGV * dk + 2 * cGV * sGV * ek + sGV * sGV * dk1
                    newDk1 = sGV * sGV * dk - 2 * cGV * sGV * ek + cGV * cGV * dk1
                    newEk = cGV * sGV * (dk1 - dk) + (cGV * cGV - sGV * sGV) * ek
                newEkV <- letValST newEk
                writeMTab dMut (IxOrd k) newDk
                writeMTab dMut (IxOrd (k + 1)) newDk1
                writeMTab eMut (IxOrd k) newEkV
                whenST ((k + 1) .< m) $ do
                  ek1 <- readMTab eMut (IxOrd (k + 1))
                  writeTRef xRef newEkV
                  writeTRef zRef (sGV * ek1)
                  writeMTab eMut (IxOrd (k + 1)) (cGV * ek1)

-- | Stage 4: Ascending selection sort of eigenvalues (permuting rows of @Q^H@
-- in parallel) and conjugate-transpose @Q^H -> Q@ (parallel across rows).
sortAndFinishEighST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  Bool -> -- needVecs
  MTab s n (RealPart a) -> -- d (in/out)
  MTab s (IxProd n n) a -> -- qh
  MTab s (IxProd n n) a -> -- qOut (only written when needVecs)
  TensorST s ()
sortAndFinishEighST needVecs dMut qhMut qOutMut = do
  let nE = shapeSize @n
  forRangeST 0 nE $ \i -> do
    minIdxRef <- newTRef i
    di <- readMTab dMut (IxOrd i)
    minValRef <- newTRef di
    forRangeST (i + 1) nE $ \j -> do
      dj <- readMTab dMut (IxOrd j)
      mv <- readTRef minValRef
      whenST (dj .< mv) $ do
        writeTRef minValRef dj
        writeTRef minIdxRef j
    minIdx <- readTRef minIdxRef
    whenST (minIdx ./= i) $ do
      mv <- readTRef minValRef
      writeMTab dMut (IxOrd i) mv
      writeMTab dMut (IxOrd minIdx) di
      if needVecs
        then
          parForST_ @n $ \cIx -> do
            let c = ixOrd cIx
            v1 <- readMTab qhMut (matIx i c)
            v2 <- readMTab qhMut (matIx minIdx c)
            writeMat2 qhMut i c v2
            writeMat2 qhMut minIdx c v1
        else pure ()
  if needVecs
    then
      parForST_ @n $ \iIx -> do
        let i = ixOrd iIx
        forST_ @n $ \jIx -> do
          let j = ixOrd jIx
          writeMat2 qOutMut i j (conjE (readMat2 qhMut j i))
    else pure ()

-- | Unblocked Householder tridiagonalization ('HETD2' / 'SYTD2') for small
-- static matrices (@N <= 32@) using only 1D @vVec@ and @pVec@ workspaces
-- (avoiding dead @n × 32@ panels and dead BLIS GEMM code).
tridiagUnblockedST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  MTab s (IxProd n n) a ->
  MTab s n (RealPart a) ->
  MTab s n (RealPart a) ->
  MTab s n a ->
  MTab s n a ->
  MTab s n a ->
  TensorST s ()
tridiagUnblockedST workMut dMut eMut tauMut vVec pVec = do
  let nE = shapeSize @n
  whenST (nE .> 1) $
    forRangeST 0 (nE - 1) $ \k -> do
      writeMTab dMut (IxOrd k) (realE (readMat2 workMut k k))
      larfgColST workMut eMut tauMut k (k + 1) nE
      tauK <- readMTab tauMut (IxOrd k)
      whenST (l1NormE tauK .> 0) $ do
        subLen <- letValST (nE - k - 1)
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let vVal = select (i .== 0) 1 (readMat2 workMut (k + 1 + i) k)
            writeMTab vVec (IxOrd i) vVal
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let rowI = k + 1 + i
            acc <- newTRef (scaleRealE (realE (readMat2 workMut rowI rowI)) (liveMTab vVec ! IxOrd i))
            forRangeST 0 i $ \c -> do
              cur <- readTRef acc
              writeTRef acc (cur + readMat2 workMut rowI (k + 1 + c) * (liveMTab vVec ! IxOrd c))
            forRangeST (i + 1) subLen $ \c -> do
              cur <- readTRef acc
              writeTRef acc (cur + conjE (readMat2 workMut (k + 1 + c) rowI) * (liveMTab vVec ! IxOrd c))
            s <- readTRef acc
            writeMTab pVec (IxOrd i) (tauK * s)
        vpRef <- newTRef (0 :: Expr a)
        forRangeST 0 subLen $ \i -> do
          cur <- readTRef vpRef
          writeTRef vpRef (cur + conjE (liveMTab vVec ! IxOrd i) * (liveMTab pVec ! IxOrd i))
        vp <- readTRef vpRef
        alphaW <- letValST (scaleRealE 0.5 (conjE tauK) * vp)
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            piS <- readMTab pVec (IxOrd i)
            writeMTab pVec (IxOrd i) (piS - alphaW * (liveMTab vVec ! IxOrd i))
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .< subLen) $ do
            let vi = liveMTab vVec ! IxOrd i
                wi = liveMTab pVec ! IxOrd i
                rowI = k + 1 + i
            forRangeST 0 (i + 1) $ \c -> do
              let vc = liveMTab vVec ! IxOrd c
                  wc = liveMTab pVec ! IxOrd c
                  colC = k + 1 + c
              old <- readMTab workMut (matIx rowI colC)
              let upd = old - (vi * conjE wc + wi * conjE vc)
                  fin = select (i .== c) (fromRealE (realE upd)) upd
              writeMat2 workMut rowI colC fin
  whenST (nE .> 0) $
    writeMTab dMut (IxOrd (nE - 1)) (realE (readMat2 workMut (nE - 1) (nE - 1)))

-- | Unblocked @ORGTR@ / @UNGTR@ building @Q_1^H@ for small static matrices
-- (@N <= 32@) without allocating @n × 32@ or @32 × 32@ WY panels.
formQHUnblockedST ::
  forall n a s.
  (IxSet n, BlockedLinalgScalar a) =>
  MTab s (IxProd n n) a ->
  MTab s n a ->
  MTab s (IxProd n n) a ->
  TensorST s ()
formQHUnblockedST workMut tauMut qhMut = do
  let nE = shapeSize @n
  parForST_ @n $ \iIx -> do
    let i = ixOrd iIx
    forST_ @n $ \jIx -> do
      let j = ixOrd jIx
      writeMat2 qhMut i j (select (i .== j) 1 0)
  whenST (nE .> 1) $
    forRangeST 0 (nE - 1) $ \rev -> do
      k <- letValST (nE - 2 - rev)
      tauK <- readMTab tauMut (IxOrd k)
      whenST (l1NormE tauK .> 0) $ do
        let conjTau = conjE tauK
        parForST_ @n $ \iIx -> do
          let i = ixOrd iIx
          whenST (i .> k) $ do
            acc <- newTRef (readMat2 qhMut i (k + 1))
            forRangeST (k + 2) nE $ \c -> do
              cur <- readTRef acc
              writeTRef acc (cur + readMat2 qhMut i c * readMat2 workMut c k)
            s <- readTRef acc
            w <- letValST (conjTau * s)
            writeMat2 qhMut i (k + 1) (readMat2 qhMut i (k + 1) - w)
            forRangeST (k + 2) nE $ \c -> do
              let old = readMat2 qhMut i c
              writeMat2 qhMut i c (old - w * conjE (readMat2 workMut c k))

-- | Symmetric \/ Hermitian eigendecomposition returning @(w, Q)@ in ascending
-- eigenvalue order from a single multi-output 'runTensorST2' execution.
eighBlockedST ::
  forall n a.
  (IxSet n, BlockedLinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  (Tab n (Expr (RealPart a)), Tab (IxProd n n) (Expr a))
eighBlockedST aTab
  | sixStaticSize (six @n) == Just 1 =
      ( forIx @n (\_ -> realE (aTab ! matIx 0 0)),
        forIx @(IxProd n n) (\_ -> 1)
      )
  | sixStaticSize (six @n) == Just 2,
    Just Refl <- eqT @a @(RealPart a) =
      let a00 = aTab ! matIx 0 0
          a10 = aTab ! matIx 1 0
          a11 = aTab ! matIx 1 1
          tr = 0.5 * (a00 + a11)
          dm = 0.5 * (a00 - a11)
          rad = hypotE dm a10
          w = forIx @n (\ix -> select (ixOrd ix .== 0) (tr - rad) (tr + rad))
          u = select (dm .>= 0) (dm + rad) a10
          v = select (dm .>= 0) a10 (rad - dm)
          nrm = hypotE u v
          c = select (nrm .> 0) (u / nrm) 0
          s = select (nrm .> 0) (v / nrm) 1
          q =
            forIx @(IxProd n n) $ \ij ->
              let o = ixOrd ij
               in select ((o .== 0) .|| (o .== 3)) s (select (o .== 1) c (negate c))
       in (w, q)
  | maybe False (<= 32) (sixStaticSize (six @n)) =
      runTensorST2 $ do
        workMut <- newMTab aTab
        dMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        eMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        tauMut <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        vVec <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        pVec <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        qhMut <- newMTab (forIx @(IxProd n n) (\_ -> 0 :: Expr a))
        tridiagUnblockedST workMut dMut eMut tauMut vVec pVec
        formQHUnblockedST workMut tauMut qhMut
        steqrBlockedST True dMut eMut qhMut
        sortAndFinishEighST True dMut qhMut workMut
        pure (dMut, workMut)
  | otherwise =
      runTensorST2 $ do
        workMut <- newMTab aTab
        dMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        eMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        tauMut <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        vPanel <- newMTab (forIx @(IxProd n EighPanel) (\_ -> 0 :: Expr a))
        wPanel <- newMTab (forIx @(IxProd n EighPanel) (\_ -> 0 :: Expr a))
        pCol <- newMTab (forIx @(IxProd n (IxFin 1)) (\_ -> 0 :: Expr a))
        qhMut <- newMTab (forIx @(IxProd n n) (\_ -> 0 :: Expr a))
        tMat <- newMTab (forIx @(IxProd EighPanel EighPanel) (\_ -> 0 :: Expr a))
        tridiagBlockedST workMut dMut eMut tauMut vPanel wPanel pCol
        formQHBlockedST workMut tauMut qhMut vPanel wPanel tMat
        steqrBlockedST True dMut eMut qhMut
        sortAndFinishEighST True dMut qhMut workMut
        pure (dMut, workMut)

-- | Eigenvalues-only symmetric \/ Hermitian eigensolver in 'TensorST'
-- (skips @Q@ allocation, WY reflector accumulation, and eigenvector Givens).
eigvalshBlockedST ::
  forall n a.
  (IxSet n, BlockedLinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr (RealPart a))
eigvalshBlockedST aTab
  | sixStaticSize (six @n) == Just 1 =
      forIx @n (\_ -> realE (aTab ! matIx 0 0))
  | sixStaticSize (six @n) == Just 2,
    Just Refl <- eqT @a @(RealPart a) =
      let a00 = aTab ! matIx 0 0
          a10 = aTab ! matIx 1 0
          a11 = aTab ! matIx 1 1
          tr = 0.5 * (a00 + a11)
          dm = 0.5 * (a00 - a11)
          rad = hypotE dm a10
       in forIx @n (\ix -> select (ixOrd ix .== 0) (tr - rad) (tr + rad))
  | maybe False (<= 32) (sixStaticSize (six @n)) =
      runTensorST $ do
        workMut <- newMTab aTab
        dMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        eMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        tauMut <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        vVec <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        pVec <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        tridiagUnblockedST workMut dMut eMut tauMut vVec pVec
        steqrBlockedST False dMut eMut workMut
        sortAndFinishEighST False dMut workMut workMut
        freezeMTab dMut
  | otherwise =
      runTensorST $ do
        workMut <- newMTab aTab
        dMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        eMut <- newMTab (forIx @n (\_ -> 0 :: Expr (RealPart a)))
        tauMut <- newMTab (forIx @n (\_ -> 0 :: Expr a))
        vPanel <- newMTab (forIx @(IxProd n EighPanel) (\_ -> 0 :: Expr a))
        wPanel <- newMTab (forIx @(IxProd n EighPanel) (\_ -> 0 :: Expr a))
        pCol <- newMTab (forIx @(IxProd n (IxFin 1)) (\_ -> 0 :: Expr a))
        tridiagBlockedST workMut dMut eMut tauMut vPanel wPanel pCol
        steqrBlockedST False dMut eMut workMut
        sortAndFinishEighST False dMut workMut workMut
        freezeMTab dMut
