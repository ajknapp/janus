{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | High-performance BLIS-blocked and portable CPU dense linear algebra kernels
-- written directly in Janus, supporting @Float@, @Double@, @Complex Float@,
-- and @Complex Double@ across both static ('IxFin') and dynamic ('IxDyn')
-- tensor shapes:
--
-- * **Triangular Linear Solve ('TRSM' \/ 'TRSV')**: 'lowerTrsmCPUSIMD' and
--   'lowerTrsmCPUGeneric' supporting all combinations of
--   @(SideLeft | SideRight) × (LowerTri | UpperTri) × (NoTrans | Trans | ConjTrans) × (NonUnitDiag | UnitDiag)@.
-- * **Cholesky Decomposition ('POTRF')**: 'lowerCholeskyCPUSIMD' and
--   'lowerCholeskyCPUGeneric' for lower (\(L L^H = A\)) and upper
--   (\(U^H U = A\)) factorizations.
-- * **LU Decomposition with Partial Pivoting ('GETRF')**: 'lowerLUCPUSIMD'
--   and 'lowerLUCPUGeneric' returning packed @(LU, perm :: Int64)@.
-- * **Symmetric \/ Hermitian Eigensolver ('SYEV' \/ 'HEEV')**:
--   'lowerSymEighCPUSIMD' and 'lowerSymEighCPUGeneric' using blocked
--   Householder tridiagonalization ('LATRD' + 'SYR2K'\/'HER2K'), blocked
--   'ORGTR'\/'UNGTR' eigenvector accumulation, real Wilkinson-shift implicit QR
--   ('STEQR') with SIMD-vectorized row Givens rotations, ascending sort, and
--   L1-tiled conjugate transpose.
module Janus.Tensor.Lower.CPU.Linalg
  ( -- * Re-exported BLAS-3 \/ LAPACK Option Enums
    TriSide (..),
    TriUplo (..),
    TriTrans (..),
    TriDiag (..),

    -- * Scratch Sizing Helpers
    eighExtraScratchBytes,
    luExtraScratchBytes,
    choleskySolveExtraScratchBytes,
    solveLinearExtraScratchBytes,
    invQuadFormExtraScratchBytes,
    invBilinearFormExtraScratchBytes,
    invQuadFormMatExtraScratchBytes,
    logdetSPDExtraScratchBytes,

    -- * Triangular Linear Solve (TRSM / TRSV)
    lowerTrsmCPUSIMD,
    lowerTrsmCPUGeneric,

    -- * Cholesky Decomposition (POTRF) & Atomic SPD Solve (POSV)
    lowerCholeskyCPUSIMD,
    lowerCholeskyCPUGeneric,
    lowerCholeskySolveCPUSIMD,
    lowerCholeskySolveCPUGeneric,

    -- * Fused Inverse Quadratic, Bilinear, Matrix Quadratic, Trace & LogDet Forms
    lowerInvQuadFormCPUSIMD,
    lowerInvQuadFormCPUGeneric,
    lowerInvBilinearFormCPUSIMD,
    lowerInvBilinearFormCPUGeneric,
    lowerInvQuadFormMatCPUSIMD,
    lowerInvQuadFormMatCPUGeneric,
    lowerTraceInvQuadFormCPUSIMD,
    lowerTraceInvQuadFormCPUGeneric,
    lowerLogdetSPDCPUSIMD,
    lowerLogdetSPDCPUGeneric,
    lowerLogdetAndInvQuadFormCPUSIMD,
    lowerLogdetAndInvQuadFormCPUGeneric,

    -- * LU Decomposition with Partial Pivoting (GETRF) & Atomic General Solve (GESV)
    lowerLUCPUSIMD,
    lowerLUCPUGeneric,
    lowerSolveLinearCPUSIMD,
    lowerSolveLinearCPUGeneric,

    -- * Symmetric / Hermitian Eigensolver (SYEV / HEEV)
    lowerSymEighCPUSIMD,
    lowerSymEighCPUGeneric,
  )
where

import Data.Complex (Complex)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Typeable ((:~:) (Refl), eqT)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, natVal)
import Janus.Backend.C.Hardware (CPUProfile (..))
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..))
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDFloat (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.Tensor.Algebra (RealPart, TensorScalar)
import Janus.Tensor.Custom (CPULowerCtx (..))
import Janus.Tensor.Lower.CPU.BLIS
  ( TriDiag (..),
    TriSide (..),
    TriTrans (..),
    TriUplo (..),
    WritebackMode (..),
    blisGemmUpdateGeneric,
    blisGemmUpdateSIMD,
    blisSyr2kUpdateGeneric,
    blisSyr2kUpdateSIMD,
    blisSyrkUpdateGeneric,
    blisSyrkUpdateSIMD,
    lowerTiledTransposeCPU,
    withPanelBuffer,
  )
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. Scratch Sizing & Scalar Dispatch Helpers
--------------------------------------------------------------------------------

align64 :: Int -> Int
align64 x = ((max 0 x + 63) `div` 64) * 64

-- | Pre-planned 64-byte-aligned scratch bytes required by 'lowerSymEighCPUSIMD',
-- 'lowerSymEighCPUGeneric', and the CUDA eigensolver kernel.
eighExtraScratchBytes :: Int -> Int -> Int -> Bool -> Int
eighExtraScratchBytes n elemBytes realBytes _needVecs =
  let n' = max 1 n
      nb = 32
      eBytes = align64 (n' * realBytes)
      tauBytes = align64 (n' * elemBytes)
      vPanelBytes = align64 (n' * nb * elemBytes)
      wPanelBytes = align64 (n' * nb * elemBytes)
      tMatBytes = align64 (nb * nb * elemBytes)
      matBytes = align64 (n' * n' * elemBytes)
      vecBytes = align64 (n' * elemBytes)
   in eBytes + tauBytes + vPanelBytes + wPanelBytes + tMatBytes + matBytes + vecBytes + 256

-- | Pre-planned 64-byte-aligned scratch bytes required by LU (pivot buffer + CUDA
-- cooperative broadcast slot).
luExtraScratchBytes :: Int -> Int
luExtraScratchBytes n = align64 (max 64 n * sizeOf (undefined :: Int64)) + 64

-- | Pre-planned 64-byte-aligned transient scratch bytes required by
-- 'lowerCholeskySolveCPUSIMD' \/ 'lowerCholeskySolveCPUGeneric' \/ CUDA POSV.
choleskySolveExtraScratchBytes :: Int -> Int -> Int
choleskySolveExtraScratchBytes n elemBytes =
  let n' = max 1 n
   in align64 (n' * n' * elemBytes)

-- | Pre-planned 64-byte-aligned transient scratch bytes required by
-- 'lowerSolveLinearCPUSIMD' \/ 'lowerSolveLinearCPUGeneric' \/ CUDA GESV:
-- transient @LU (n × n)@, @perm (n × Int64)@, and LU pivot scratch.
solveLinearExtraScratchBytes :: Int -> Int -> Int
solveLinearExtraScratchBytes n elemBytes =
  let n' = max 1 n
   in align64 (n' * n' * elemBytes)
        + align64 (n' * sizeOf (undefined :: Int64))
        + luExtraScratchBytes n

-- | Pre-planned 64-byte-aligned transient scratch bytes required by
-- 'lowerInvQuadFormCPUSIMD', 'lowerInvQuadFormCPUGeneric', and
-- 'cudaInvQuadFormKernel': holds the Cholesky factor @(n × n)@ and solved
-- vector @y (n)@, reclaimed immediately after producing the scalar output.
invQuadFormExtraScratchBytes :: Int -> Int -> Int
invQuadFormExtraScratchBytes n elemBytes =
  let n' = max 1 n
      facBytes = align64 (n' * n' * elemBytes)
      vecBytes = align64 (n' * elemBytes)
   in facBytes + vecBytes

-- | Pre-planned transient scratch bytes for 'lowerInvBilinearForm*' (@x^H A^{-1} y@).
invBilinearFormExtraScratchBytes :: Int -> Int -> Int
invBilinearFormExtraScratchBytes n elemBytes =
  let n' = max 1 n
   in solveLinearExtraScratchBytes n elemBytes + align64 (n' * elemBytes)

-- | Pre-planned transient scratch bytes for 'lowerInvQuadFormMat*' (@B^H A^{-1} B@)
-- and 'lowerTraceInvQuadForm*' (@tr(B^H A^{-1} B)@).
invQuadFormMatExtraScratchBytes :: Int -> Int -> Int -> Int
invQuadFormMatExtraScratchBytes n k elemBytes =
  let n' = max 1 n
      k' = max 1 k
   in align64 (n' * n' * elemBytes) + align64 (n' * k' * elemBytes)

-- | Pre-planned transient scratch bytes for 'lowerLogdetSPD*' (@log det A@).
logdetSPDExtraScratchBytes :: Int -> Int -> Int
logdetSPDExtraScratchBytes = choleskySolveExtraScratchBytes

data ScalarTag a where
  TagFloat :: ScalarTag Float
  TagDouble :: ScalarTag Double
  TagCFloat :: ScalarTag (Complex Float)
  TagCDouble :: ScalarTag (Complex Double)

getScalarTag :: forall a. (TensorScalar a) => ScalarTag a
getScalarTag =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> TagFloat
    (_, Just Refl, _, _) -> TagDouble
    (_, _, Just Refl, _) -> TagCFloat
    (_, _, _, Just Refl) -> TagCDouble
    _ -> error "Janus.Tensor.Lower.CPU.Linalg: only Float, Double, Complex Float, and Complex Double are supported"

vwHintFor :: forall a. (TensorScalar a) => CPULowerCtx -> Int
vwHintFor ctx =
  let simdBytes = max 16 (cpuSimdBytes (clcHardwareProfile ctx))
      realBytes = case getScalarTag @a of
        TagFloat -> 4
        TagDouble -> 8
        TagCFloat -> 4
        TagCDouble -> 8
   in max 2 (simdBytes `div` realBytes)

-- | Compute @min x y@ on 'Int64' expressions.
minI64 :: (ExpOrd e Int64, ExpCond e, JanusTyped e Int64) => e Int64 -> e Int64 -> e Int64
minI64 x y = ifThenElse (x `lt` y) x y

-- | Overflow-safe @hypot(x, y) = sqrt(x^2 + y^2)@ for real scalars.
hypotE ::
  (Floating (e r), ExpOrd e r, ExpEq e r, ExpCond e, JanusTyped e r) =>
  e r ->
  e r ->
  e r
hypotE x y =
  let ax = abs x
      ay = abs y
      hi = ifThenElse (ax `ge` ay) ax ay
      lo = ifThenElse (ax `ge` ay) ay ax
      ratio = ifThenElse (hi `eq` 0) 0 (lo / hi)
   in ifThenElse (hi `eq` 0) 0 (hi * sqrt (1 + ratio * ratio))

-- | Smith's overflow-safe complex division @(ar + i ai) / (br + i bi)@,
-- returning @(0, 0)@ when the denominator is zero.
cDivE ::
  (Floating (e r), ExpOrd e r, ExpEq e r, ExpCond e, JanusTyped e r) =>
  (e r, e r) ->
  (e r, e r) ->
  (e r, e r)
cDivE (ar, ai) (br, bi) =
  let abr = abs br
      abi = abs bi
      geBranch =
        let r = ifThenElse (br `eq` 0) 0 (bi / br)
            d = br + bi * r
            re = ifThenElse (d `eq` 0) 0 ((ar + ai * r) / d)
            im = ifThenElse (d `eq` 0) 0 ((ai - ar * r) / d)
         in (re, im)
      ltBranch =
        let r = ifThenElse (bi `eq` 0) 0 (br / bi)
            d = bi + br * r
            re = ifThenElse (d `eq` 0) 0 ((ar * r + ai) / d)
            im = ifThenElse (d `eq` 0) 0 ((ai * r - ar) / d)
         in (re, im)
      cond = abr `ge` abi
   in (ifThenElse cond (fst geBranch) (fst ltBranch), ifThenElse cond (snd geBranch) (snd ltBranch))

cMulE :: (Num (e r)) => (e r, e r) -> (e r, e r) -> (e r, e r)
cMulE (ar, ai) (br, bi) = (ar * br - ai * bi, ar * bi + ai * br)

cMulConjE :: (Num (e r)) => (e r, e r) -> (e r, e r) -> (e r, e r)
cMulConjE (ar, ai) (br, bi) = (ar * br + ai * bi, ai * br - ar * bi)

cConjMulE :: (Num (e r)) => (e r, e r) -> (e r, e r) -> (e r, e r)
cConjMulE (ar, ai) (br, bi) = (ar * br + ai * bi, ar * bi - ai * br)

cAddE :: (Num (e r)) => (e r, e r) -> (e r, e r) -> (e r, e r)
cAddE (ar, ai) (br, bi) = (ar + br, ai + bi)

cSubE :: (Num (e r)) => (e r, e r) -> (e r, e r) -> (e r, e r)
cSubE (ar, ai) (br, bi) = (ar - br, ai - bi)

cConjE :: (Num (e r)) => (e r, e r) -> (e r, e r)
cConjE (ar, ai) = (ar, negate ai)

-- | Read complex element @(re, im)@ from a reinterpreted real pointer @Ptr r@.
peekC ::
  forall r m e.
  (CmdJanus m e, TensorScalar r) =>
  e (Ptr r) ->
  e Int64 ->
  m (e r, e r)
peekC pR idx =
  withJanusType @r @e $ do
    let off = 2 * idx
    vr <- peekElemOff pR off
    vi <- peekElemOff pR (off + 1)
    pure (vr, vi)

-- | Write complex element @(re, im)@ to a reinterpreted real pointer @Ptr r@.
pokeC ::
  forall r m e.
  (CmdJanus m e, TensorScalar r) =>
  e (Ptr r) ->
  (e r, e r) ->
  e Int64 ->
  m ()
pokeC pR (vr, vi) idx =
  withJanusType @r @e $ do
    let off = 2 * idx
    pokeElemOff pR vr off
    pokeElemOff pR vi (off + 1)

-- | Uniform Level-3 update callbacks allowing all blocked LAPACK algorithms to
-- share identical blocking logic between SIMD ('CmdParSIMDWorker') and portable
-- ('CmdParWorker') backends.
data Level3Ops m e a = Level3Ops
  { l3Gemm ::
      TriTrans ->
      TriTrans ->
      WritebackMode ->
      e Int64 ->
      e Int64 ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      m (),
    l3Syrk ::
      TriUplo ->
      TriTrans ->
      WritebackMode ->
      e Int64 ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      m (),
    l3Syr2k ::
      TriUplo ->
      WritebackMode ->
      e Int64 ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      e (Ptr a) ->
      e Int64 ->
      m (),
    l3UsePar :: !Bool,
    l3ParThresh :: !Int,
    l3NumCores :: !Int,
    l3VwHint :: !Int
  }

genericLevel3Ops ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a
genericLevel3Ops =
  Level3Ops
    { l3Gemm = blisGemmUpdateGeneric,
      l3Syrk = blisSyrkUpdateGeneric,
      l3Syr2k = blisSyr2kUpdateGeneric,
      l3UsePar = False,
      l3ParThresh = 4096,
      l3NumCores = 1,
      l3VwHint = 2
    }

simdLevel3Ops ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  Level3Ops m e a
simdLevel3Ops ctx =
  let usePar = clcUseParallel ctx
      numCores = max 1 (clcNumCores ctx)
      vw = vwHintFor @a ctx
   in Level3Ops
        { l3Gemm = blisGemmUpdateSIMD usePar numCores vw,
          l3Syrk = blisSyrkUpdateSIMD usePar numCores vw,
          l3Syr2k = blisSyr2kUpdateSIMD usePar numCores vw,
          l3UsePar = usePar,
          l3ParThresh = clcParallelThreshold ctx,
          l3NumCores = numCores,
          l3VwHint = vw
        }

--------------------------------------------------------------------------------
-- 2. Blocked Triangular Linear Solve (TRSM / TRSV)
--------------------------------------------------------------------------------

effLowerTri :: TriUplo -> TriTrans -> Bool
effLowerTri LowerTri NoTrans = True
effLowerTri UpperTri NoTrans = False
effLowerTri LowerTri _ = False
effLowerTri UpperTri _ = True

-- | Unblocked in-place TRSM operating on a strided sub-block @X (m x n, stride ldx)@
-- with triangular matrix @A (k x k, stride lda)@ where @k = m@ ('SideLeft') or
-- @k = n@ ('SideRight').
trsmPanelInPlace ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  e Int64 -> -- m (rows of X)
  e Int64 -> -- n (cols of X)
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- X (in-place)
  e Int64 -> -- ldx
  m ()
trsmPanelInPlace side uplo trans diag mE nE aPtr lda xPtr ldx =
  case getScalarTag @a of
    TagFloat -> trsmPanelReal @Float side uplo trans diag mE nE aPtr lda xPtr ldx
    TagDouble -> trsmPanelReal @Double side uplo trans diag mE nE aPtr lda xPtr ldx
    TagCFloat -> trsmPanelComplex @Float side uplo trans diag mE nE (fromVoidPtr (toVoidPtr aPtr)) lda (fromVoidPtr (toVoidPtr xPtr)) ldx
    TagCDouble -> trsmPanelComplex @Double side uplo trans diag mE nE (fromVoidPtr (toVoidPtr aPtr)) lda (fromVoidPtr (toVoidPtr xPtr)) ldx

trsmPanelReal ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  e Int64 ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  m ()
trsmPanelReal side uplo trans diag mE nE aPtr lda xPtr ldx =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      let isLower = effLowerTri uplo trans
          readOpA r c =
            case trans of
              NoTrans -> peekElemOff aPtr (r * lda + c)
              _ -> peekElemOff aPtr (c * lda + r)
      case side of
        SideLeft ->
          if isLower
            then rangeM 0 mE $ \i -> do
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA i i
                  let invD = ifThenElse (d `eq` 0) 0 (1 / d)
                  rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \j -> do
                    v <- peekElemOff xPtr (i * ldx + j)
                    pokeElemOff xPtr (v * invD) (i * ldx + j)
              rangeM (i + 1) mE $ \r -> do
                ark <- readOpA r i
                rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \j -> do
                  xij <- peekElemOff xPtr (i * ldx + j)
                  xrj <- peekElemOff xPtr (r * ldx + j)
                  pokeElemOff xPtr (xrj - ark * xij) (r * ldx + j)
            else rangeM 0 mE $ \rev -> do
              let i = mE - 1 - rev
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA i i
                  let invD = ifThenElse (d `eq` 0) 0 (1 / d)
                  rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \j -> do
                    v <- peekElemOff xPtr (i * ldx + j)
                    pokeElemOff xPtr (v * invD) (i * ldx + j)
              rangeM 0 i $ \r -> do
                ark <- readOpA r i
                rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \j -> do
                  xij <- peekElemOff xPtr (i * ldx + j)
                  xrj <- peekElemOff xPtr (r * ldx + j)
                  pokeElemOff xPtr (xrj - ark * xij) (r * ldx + j)
        SideRight ->
          if not isLower
            then -- X * U = B: forward over j = 0 .. n-1
              rangeM 0 nE $ \j -> do
                case diag of
                  UnitDiag -> pure ()
                  NonUnitDiag -> do
                    d <- readOpA j j
                    let invD = ifThenElse (d `eq` 0) 0 (1 / d)
                    rangeHintM (LoopHint (Just 4) True 1) 0 mE $ \i -> do
                      v <- peekElemOff xPtr (i * ldx + j)
                      pokeElemOff xPtr (v * invD) (i * ldx + j)
                rangeM (j + 1) nE $ \c -> do
                  ajc <- readOpA j c
                  rangeHintM (LoopHint (Just 4) True 1) 0 mE $ \i -> do
                    xij <- peekElemOff xPtr (i * ldx + j)
                    xic <- peekElemOff xPtr (i * ldx + c)
                    pokeElemOff xPtr (xic - xij * ajc) (i * ldx + c)
            else -- X * L = B: backward over j = n-1 .. 0
              rangeM 0 nE $ \rev -> do
                let j = nE - 1 - rev
                case diag of
                  UnitDiag -> pure ()
                  NonUnitDiag -> do
                    d <- readOpA j j
                    let invD = ifThenElse (d `eq` 0) 0 (1 / d)
                    rangeHintM (LoopHint (Just 4) True 1) 0 mE $ \i -> do
                      v <- peekElemOff xPtr (i * ldx + j)
                      pokeElemOff xPtr (v * invD) (i * ldx + j)
                rangeM 0 j $ \c -> do
                  ajc <- readOpA j c
                  rangeHintM (LoopHint (Just 4) True 1) 0 mE $ \i -> do
                    xij <- peekElemOff xPtr (i * ldx + j)
                    xic <- peekElemOff xPtr (i * ldx + c)
                    pokeElemOff xPtr (xic - xij * ajc) (i * ldx + c)

trsmPanelComplex ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  e Int64 ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  m ()
trsmPanelComplex side uplo trans diag mE nE aR lda xR ldx =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      let isLower = effLowerTri uplo trans
          readOpA r c =
            case trans of
              NoTrans -> peekC aR (r * lda + c)
              Trans -> peekC aR (c * lda + r)
              ConjTrans -> cConjE <$> peekC aR (c * lda + r)
      case side of
        SideLeft ->
          if isLower
            then rangeM 0 mE $ \i -> do
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA i i
                  rangeM 0 nE $ \j -> do
                    v <- peekC xR (i * ldx + j)
                    pokeC xR (cDivE v d) (i * ldx + j)
              rangeM (i + 1) mE $ \r -> do
                ark <- readOpA r i
                rangeM 0 nE $ \j -> do
                  xij <- peekC xR (i * ldx + j)
                  xrj <- peekC xR (r * ldx + j)
                  pokeC xR (cSubE xrj (cMulE ark xij)) (r * ldx + j)
            else rangeM 0 mE $ \rev -> do
              let i = mE - 1 - rev
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA i i
                  rangeM 0 nE $ \j -> do
                    v <- peekC xR (i * ldx + j)
                    pokeC xR (cDivE v d) (i * ldx + j)
              rangeM 0 i $ \r -> do
                ark <- readOpA r i
                rangeM 0 nE $ \j -> do
                  xij <- peekC xR (i * ldx + j)
                  xrj <- peekC xR (r * ldx + j)
                  pokeC xR (cSubE xrj (cMulE ark xij)) (r * ldx + j)
        SideRight ->
          if not isLower
            then rangeM 0 nE $ \j -> do
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA j j
                  rangeM 0 mE $ \i -> do
                    v <- peekC xR (i * ldx + j)
                    pokeC xR (cDivE v d) (i * ldx + j)
              rangeM (j + 1) nE $ \c -> do
                ajc <- readOpA j c
                rangeM 0 mE $ \i -> do
                  xij <- peekC xR (i * ldx + j)
                  xic <- peekC xR (i * ldx + c)
                  pokeC xR (cSubE xic (cMulE xij ajc)) (i * ldx + c)
            else rangeM 0 nE $ \rev -> do
              let j = nE - 1 - rev
              case diag of
                UnitDiag -> pure ()
                NonUnitDiag -> do
                  d <- readOpA j j
                  rangeM 0 mE $ \i -> do
                    v <- peekC xR (i * ldx + j)
                    pokeC xR (cDivE v d) (i * ldx + j)
              rangeM 0 j $ \c -> do
                ajc <- readOpA j c
                rangeM 0 mE $ \i -> do
                  xij <- peekC xR (i * ldx + j)
                  xic <- peekC xR (i * ldx + c)
                  pokeC xR (cSubE xic (cMulE xij ajc)) (i * ldx + c)

-- | Blocked in-place TRSM on strided sub-block @X (m x n, stride ldx)@.
trsmBlockedInPlace ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  e Int64 -> -- m
  e Int64 -> -- n
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- X (in-place)
  e Int64 -> -- ldx
  m ()
trsmBlockedInPlace ops side uplo trans diag mE nE aPtr lda xPtr ldx =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let nb = 48 :: Int64
          nbE = fromIntegral nb :: e Int64
          isLower = effLowerTri uplo trans
      case side of
        SideLeft ->
          ifThenElseM_
            ((mE `le` nbE) `lor` (nE `le` 4))
            (trsmPanelInPlace side uplo trans diag mE nE aPtr lda xPtr ldx)
            ( do
                let nBlks = (mE + nbE - 1) `quotient` nbE
                if isLower
                  then rangeM 0 nBlks $ \bi -> do
                    let i0 = bi * nbE
                        curM = minI64 nbE (mE - i0)
                        aDiag = ptrIndex aPtr (i0 * lda + i0)
                        xCur = ptrIndex xPtr (i0 * ldx)
                    trsmPanelInPlace SideLeft uplo trans diag curM nE aDiag lda xCur ldx
                    let r0 = i0 + curM
                        remM = mE - r0
                    whenM_ (remM `gt` 0) $ do
                      let aSub = case trans of
                            NoTrans -> ptrIndex aPtr (r0 * lda + i0)
                            _ -> ptrIndex aPtr (i0 * lda + r0)
                          xRem = ptrIndex xPtr (r0 * ldx)
                      l3Gemm ops trans NoTrans WBAccumSub remM nE curM aSub lda xCur ldx xRem ldx
                  else rangeM 0 nBlks $ \rev -> do
                    let bi = nBlks - 1 - rev
                        i0 = bi * nbE
                        curM = minI64 nbE (mE - i0)
                        aDiag = ptrIndex aPtr (i0 * lda + i0)
                        xCur = ptrIndex xPtr (i0 * ldx)
                    trsmPanelInPlace SideLeft uplo trans diag curM nE aDiag lda xCur ldx
                    whenM_ (i0 `gt` 0) $ do
                      let aSub = case trans of
                            NoTrans -> ptrIndex aPtr i0
                            _ -> ptrIndex aPtr (i0 * lda)
                      l3Gemm ops trans NoTrans WBAccumSub i0 nE curM aSub lda xCur ldx xPtr ldx
            )
        SideRight ->
          ifThenElseM_
            ((nE `le` nbE) `lor` (mE `le` 4))
            (trsmPanelInPlace side uplo trans diag mE nE aPtr lda xPtr ldx)
            ( do
                let nBlks = (nE + nbE - 1) `quotient` nbE
                if not isLower
                  then rangeM 0 nBlks $ \bj -> do
                    let j0 = bj * nbE
                        curN = minI64 nbE (nE - j0)
                        aDiag = ptrIndex aPtr (j0 * lda + j0)
                        xCur = ptrIndex xPtr j0
                    trsmPanelInPlace SideRight uplo trans diag mE curN aDiag lda xCur ldx
                    let c0 = j0 + curN
                        remN = nE - c0
                    whenM_ (remN `gt` 0) $ do
                      let aSub = case trans of
                            NoTrans -> ptrIndex aPtr (j0 * lda + c0)
                            _ -> ptrIndex aPtr (c0 * lda + j0)
                          xRem = ptrIndex xPtr c0
                      l3Gemm ops NoTrans trans WBAccumSub mE remN curN xCur ldx aSub lda xRem ldx
                  else rangeM 0 nBlks $ \rev -> do
                    let bj = nBlks - 1 - rev
                        j0 = bj * nbE
                        curN = minI64 nbE (nE - j0)
                        aDiag = ptrIndex aPtr (j0 * lda + j0)
                        xCur = ptrIndex xPtr j0
                    trsmPanelInPlace SideRight uplo trans diag mE curN aDiag lda xCur ldx
                    whenM_ (j0 `gt` 0) $ do
                      let aSub = case trans of
                            NoTrans -> ptrIndex aPtr (j0 * lda)
                            _ -> ptrIndex aPtr j0
                      l3Gemm ops NoTrans trans WBAccumSub mE j0 curN xCur ldx aSub lda xPtr ldx
            )

copyMatrixFlat ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
copyMatrixFlat total src dst =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      rangeM 0 total $ \idx -> do
        v <- peekElemOff src idx
        pokeElemOff dst v idx

-- | Portable blocked CPU 'TRSM' \/ 'TRSV' kernel (@op(A) * X = B@ or @X * op(A) = B@).
lowerTrsmCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Int -> -- m (rows of B/X)
  Int -> -- n (cols of B/X)
  e (Ptr a) -> -- A (m x m or n x n)
  e (Ptr a) -> -- B (m x n)
  e (Ptr a) -> -- X (m x n)
  m ()
lowerTrsmCPUGeneric side uplo trans diag mDim nDim aPtr bPtr xPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let mE = fromIntegral mDim :: e Int64
          nE = fromIntegral nDim :: e Int64
          lda = case side of SideLeft -> mE; SideRight -> nE
      whenM_ ((mE `gt` 0) `land` (nE `gt` 0)) $ do
        copyMatrixFlat (mE * nE) bPtr xPtr
        trsmBlockedInPlace genericLevel3Ops side uplo trans diag mE nE aPtr lda xPtr nE

-- | SIMD + Argobots BLIS-blocked CPU 'TRSM' \/ 'TRSV' kernel.
lowerTrsmCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Int -> -- m
  Int -> -- n
  e (Ptr a) -> -- A
  e (Ptr a) -> -- B
  e (Ptr a) -> -- X
  m ()
lowerTrsmCPUSIMD ctx side uplo trans diag mDim nDim aPtr bPtr xPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let mE = fromIntegral mDim :: e Int64
          nE = fromIntegral nDim :: e Int64
          lda = case side of SideLeft -> mE; SideRight -> nE
      whenM_ ((mE `gt` 0) `land` (nE `gt` 0)) $ do
        copyMatrixFlat (mE * nE) bPtr xPtr
        trsmBlockedInPlace (simdLevel3Ops ctx) side uplo trans diag mE nE aPtr lda xPtr nE

--------------------------------------------------------------------------------
-- 3. Blocked Cholesky Decomposition (POTRF)
--------------------------------------------------------------------------------

potf2InPlace ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  e Int64 -> -- block size k
  e (Ptr a) -> -- submatrix pointer
  e Int64 -> -- stride ld
  m ()
potf2InPlace uplo kE matPtr ld =
  case getScalarTag @a of
    TagFloat -> potf2Real @Float uplo kE matPtr ld
    TagDouble -> potf2Real @Double uplo kE matPtr ld
    TagCFloat -> potf2Complex @Float uplo kE (fromVoidPtr (toVoidPtr matPtr)) ld
    TagCDouble -> potf2Complex @Double uplo kE (fromVoidPtr (toVoidPtr matPtr)) ld

potf2Real ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriUplo ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  m ()
potf2Real uplo kE matPtr ld =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      case uplo of
        LowerTri ->
          rangeM 0 kE $ \j -> do
            accD <- newRef (0 :: e r)
            rangeM 0 j $ \p -> do
              v <- peekElemOff matPtr (j * ld + p)
              cur <- readRef accD
              writeRef accD (cur + v * v)
            ajj <- peekElemOff matPtr (j * ld + j)
            sumSq <- readRef accD
            let diff = ajj - sumSq
                diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
            pokeElemOff matPtr diag (j * ld + j)
            rangeM (j + 1) kE $ \i -> do
              acc <- newRef (0 :: e r)
              rangeM 0 j $ \p -> do
                vip <- peekElemOff matPtr (i * ld + p)
                vjp <- peekElemOff matPtr (j * ld + p)
                cur <- readRef acc
                writeRef acc (cur + vip * vjp)
              aij <- peekElemOff matPtr (i * ld + j)
              s <- readRef acc
              pokeElemOff matPtr ((aij - s) * invDiag) (i * ld + j)
        UpperTri ->
          rangeM 0 kE $ \i -> do
            accD <- newRef (0 :: e r)
            rangeM 0 i $ \p -> do
              v <- peekElemOff matPtr (p * ld + i)
              cur <- readRef accD
              writeRef accD (cur + v * v)
            aii <- peekElemOff matPtr (i * ld + i)
            sumSq <- readRef accD
            let diff = aii - sumSq
                diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
            pokeElemOff matPtr diag (i * ld + i)
            rangeM (i + 1) kE $ \j -> do
              acc <- newRef (0 :: e r)
              rangeM 0 i $ \p -> do
                vpi <- peekElemOff matPtr (p * ld + i)
                vpj <- peekElemOff matPtr (p * ld + j)
                cur <- readRef acc
                writeRef acc (cur + vpi * vpj)
              aij <- peekElemOff matPtr (i * ld + j)
              s <- readRef acc
              pokeElemOff matPtr ((aij - s) * invDiag) (i * ld + j)

potf2Complex ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriUplo ->
  e Int64 ->
  e (Ptr r) ->
  e Int64 ->
  m ()
potf2Complex uplo kE matR ld =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      case uplo of
        LowerTri ->
          rangeM 0 kE $ \j -> do
            accD <- newRef (0 :: e r)
            rangeM 0 j $ \p -> do
              (vr, vi) <- peekC matR (j * ld + p)
              cur <- readRef accD
              writeRef accD (cur + vr * vr + vi * vi)
            (ajjr, _) <- peekC matR (j * ld + j)
            sumSq <- readRef accD
            let diff = ajjr - sumSq
                diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
            pokeC matR (diag, 0) (j * ld + j)
            rangeM (j + 1) kE $ \i -> do
              accR <- newRef (0 :: e r)
              accI <- newRef (0 :: e r)
              rangeM 0 j $ \p -> do
                vip <- peekC matR (i * ld + p)
                vjp <- peekC matR (j * ld + p)
                let (pr, pi_) = cMulConjE vip vjp
                cr <- readRef accR
                ci <- readRef accI
                writeRef accR (cr + pr)
                writeRef accI (ci + pi_)
              (aijr, aiji) <- peekC matR (i * ld + j)
              sr <- readRef accR
              si <- readRef accI
              pokeC matR ((aijr - sr) * invDiag, (aiji - si) * invDiag) (i * ld + j)
        UpperTri ->
          rangeM 0 kE $ \i -> do
            accD <- newRef (0 :: e r)
            rangeM 0 i $ \p -> do
              (vr, vi) <- peekC matR (p * ld + i)
              cur <- readRef accD
              writeRef accD (cur + vr * vr + vi * vi)
            (aiir, _) <- peekC matR (i * ld + i)
            sumSq <- readRef accD
            let diff = aiir - sumSq
                diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
            pokeC matR (diag, 0) (i * ld + i)
            rangeM (i + 1) kE $ \j -> do
              accR <- newRef (0 :: e r)
              accI <- newRef (0 :: e r)
              rangeM 0 i $ \p -> do
                vpi <- peekC matR (p * ld + i)
                vpj <- peekC matR (p * ld + j)
                let (pr, pi_) = cConjMulE vpi vpj
                cr <- readRef accR
                ci <- readRef accI
                writeRef accR (cr + pr)
                writeRef accI (ci + pi_)
              (aijr, aiji) <- peekC matR (i * ld + j)
              sr <- readRef accR
              si <- readRef accI
              pokeC matR ((aijr - sr) * invDiag, (aiji - si) * invDiag) (i * ld + j)

choleskyBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
choleskyBlocked ops uplo nDim aPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          nb = if nDim <= 128 then 32 :: Int64 else 64
          nbE = fromIntegral nb :: e Int64
      whenM_ (nE `gt` 0) $ do
        -- Copy active triangle and zero strictly inactive triangle (and diagonal imag part)
        ( case getScalarTag @a of
            TagFloat -> copyActiveReal @Float uplo nE aPtr outPtr
            TagDouble -> copyActiveReal @Double uplo nE aPtr outPtr
            TagCFloat -> copyActiveComplex @Float uplo nE (fromVoidPtr (toVoidPtr aPtr)) (fromVoidPtr (toVoidPtr outPtr))
            TagCDouble -> copyActiveComplex @Double uplo nE (fromVoidPtr (toVoidPtr aPtr)) (fromVoidPtr (toVoidPtr outPtr))
          ) ::
            m ()
        let nBlks = (nE + nbE - 1) `quotient` nbE
        rangeM 0 nBlks $ \bk -> do
          let k0 = bk * nbE
              curK = minI64 nbE (nE - k0)
              diagBlk = ptrIndex outPtr (k0 * nE + k0)
          potf2InPlace uplo curK diagBlk nE
          let r0 = k0 + curK
              remN = nE - r0
          whenM_ (remN `gt` 0) $
            case uplo of
              LowerTri -> do
                let panelL = ptrIndex outPtr (r0 * nE + k0)
                    trailC = ptrIndex outPtr (r0 * nE + r0)
                trsmBlockedInPlace ops SideRight LowerTri ConjTrans NonUnitDiag remN curK diagBlk nE panelL nE
                l3Syrk ops LowerTri NoTrans WBAccumSub remN curK panelL nE trailC nE
              UpperTri -> do
                let panelU = ptrIndex outPtr (k0 * nE + r0)
                    trailC = ptrIndex outPtr (r0 * nE + r0)
                trsmBlockedInPlace ops SideLeft UpperTri ConjTrans NonUnitDiag curK remN diagBlk nE panelU nE
                l3Syrk ops UpperTri ConjTrans WBAccumSub remN curK panelU nE trailC nE
  where
    copyActiveReal ::
      forall r.
      (TensorScalar r, Num (e r)) =>
      TriUplo ->
      e Int64 ->
      e (Ptr r) ->
      e (Ptr r) ->
      m ()
    copyActiveReal u nE src dst =
      withJanusType @r @e $
        rangeM 0 nE $ \i ->
          rangeM 0 nE $ \j -> do
            let active = case u of LowerTri -> j `le` i; UpperTri -> j `ge` i
            ifThenElseM_
              active
              (peekElemOff src (i * nE + j) >>= \v -> pokeElemOff dst v (i * nE + j))
              (pokeElemOff dst 0 (i * nE + j))
    copyActiveComplex ::
      forall r.
      (TensorScalar r, Num (e r)) =>
      TriUplo ->
      e Int64 ->
      e (Ptr r) ->
      e (Ptr r) ->
      m ()
    copyActiveComplex u nE srcR dstR =
      withJanusType @r @e $
        rangeM 0 nE $ \i ->
          rangeM 0 nE $ \j -> do
            let active = case u of LowerTri -> j `le` i; UpperTri -> j `ge` i
            ifThenElseM_
              active
              ( do
                  (vr, vi) <- peekC srcR (i * nE + j)
                  pokeC dstR (vr, ifThenElse (i `eq` j) 0 vi) (i * nE + j)
              )
              (pokeC dstR (0, 0) (i * nE + j))

-- | Portable blocked CPU Cholesky ('POTRF') kernel.
lowerCholeskyCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerCholeskyCPUGeneric = choleskyBlocked genericLevel3Ops

-- | SIMD + Argobots BLIS-blocked CPU Cholesky ('POTRF') kernel.
lowerCholeskyCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerCholeskyCPUSIMD ctx = choleskyBlocked (simdLevel3Ops ctx)

--------------------------------------------------------------------------------
-- 3B. Fused Inverse Quadratic Form (x^H A^{-1} x -> scalar, transient Cholesky)
--------------------------------------------------------------------------------

invQuadFormBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
invQuadFormBlocked ops uplo nDim extraBuf aPtr xPtr outPtr =
  withJanusType @Int64 @e $ do
    let nE = fromIntegral nDim :: e Int64
        elemB = sizeOf (undefined :: a)
        n' = max 1 nDim
        facBytes = align64 (n' * n' * elemB)
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
        yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
        trTrans = case uplo of
          LowerTri -> NoTrans
          UpperTri -> ConjTrans
    if nDim <= 0
      then case getScalarTag @a of
        TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
        TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
        TagCFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
        TagCDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
      else do
        choleskyBlocked ops uplo nDim aPtr facPtr
        copyMatrixFlat nE xPtr yPtr
        trsmBlockedInPlace ops SideLeft uplo trTrans NonUnitDiag nE 1 facPtr nE yPtr 1
        case getScalarTag @a of
          TagFloat -> sumSqReal @Float nE yPtr outPtr
          TagDouble -> sumSqReal @Double nE yPtr outPtr
          TagCFloat -> sumSqComplex @Float nE (fromVoidPtr (toVoidPtr yPtr)) outPtr
          TagCDouble -> sumSqComplex @Double nE (fromVoidPtr (toVoidPtr yPtr)) outPtr
  where
    sumSqReal ::
      forall r.
      (TensorScalar r, Num (e r)) =>
      e Int64 ->
      e (Ptr r) ->
      e (Ptr r) ->
      m ()
    sumSqReal nE yP outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          v <- peekElemOff yP i
          cur <- readRef acc
          writeRef acc (cur + v * v)
        s <- readRef acc
        pokeElemOff outP s 0

    sumSqComplex ::
      forall r.
      (TensorScalar r, Num (e r)) =>
      e Int64 ->
      e (Ptr r) ->
      e (Ptr r) ->
      m ()
    sumSqComplex nE yR outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          (vr, vi) <- peekC yR i
          cur <- readRef acc
          writeRef acc (cur + vr * vr + vi * vi)
        s <- readRef acc
        pokeElemOff outP s 0

-- | Portable blocked CPU fused inverse quadratic form kernel (@x^H A^{-1} x@).
lowerInvQuadFormCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerInvQuadFormCPUGeneric = invQuadFormBlocked genericLevel3Ops

-- | SIMD + Argobots BLIS-blocked CPU fused inverse quadratic form kernel.
lowerInvQuadFormCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerInvQuadFormCPUSIMD ctx = invQuadFormBlocked (simdLevel3Ops ctx)

--------------------------------------------------------------------------------
-- 3C. Atomic Cholesky Solve (POSV), Matrix/Trace Quadratic Forms & LogDet
--------------------------------------------------------------------------------

choleskySolveBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr a) -> -- X (n x k)
  m ()
choleskySolveBlocked ops uplo nDim kDim extraBuf aPtr bPtr xPtr =
  withJanusType @Int64 @e $ do
    let nE = fromIntegral nDim :: e Int64
        kE = fromIntegral kDim :: e Int64
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
    whenM_ ((nE `gt` 0) `land` (kE `gt` 0)) $ do
      choleskyBlocked ops uplo nDim aPtr facPtr
      copyMatrixFlat (nE * kE) bPtr xPtr
      case uplo of
        LowerTri -> do
          trsmBlockedInPlace ops SideLeft LowerTri NoTrans NonUnitDiag nE kE facPtr nE xPtr kE
          trsmBlockedInPlace ops SideLeft LowerTri ConjTrans NonUnitDiag nE kE facPtr nE xPtr kE
        UpperTri -> do
          trsmBlockedInPlace ops SideLeft UpperTri ConjTrans NonUnitDiag nE kE facPtr nE xPtr kE
          trsmBlockedInPlace ops SideLeft UpperTri NoTrans NonUnitDiag nE kE facPtr nE xPtr kE

lowerCholeskySolveCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerCholeskySolveCPUGeneric = choleskySolveBlocked genericLevel3Ops

lowerCholeskySolveCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerCholeskySolveCPUSIMD ctx = choleskySolveBlocked (simdLevel3Ops ctx)

sumSqFlat ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  e Int64 ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
sumSqFlat total yPtr outPtr =
  withJanusType @Int64 @e $
    case getScalarTag @a of
      TagFloat -> goReal @Float total yPtr outPtr
      TagDouble -> goReal @Double total yPtr outPtr
      TagCFloat -> goComplex @Float total (fromVoidPtr (toVoidPtr yPtr)) outPtr
      TagCDouble -> goComplex @Double total (fromVoidPtr (toVoidPtr yPtr)) outPtr
  where
    goReal :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goReal len yP outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          v <- peekElemOff yP i
          cur <- readRef acc
          writeRef acc (cur + v * v)
        s <- readRef acc
        pokeElemOff outP s 0

    goComplex :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goComplex len yR outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          (vr, vi) <- peekC yR i
          cur <- readRef acc
          writeRef acc (cur + vr * vr + vi * vi)
        s <- readRef acc
        pokeElemOff outP s 0

logdetFromCholeskyDiag ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  e Int64 ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
logdetFromCholeskyDiag nE facPtr outPtr =
  withJanusType @Int64 @e $
    case getScalarTag @a of
      TagFloat -> goReal @Float nE facPtr outPtr
      TagDouble -> goReal @Double nE facPtr outPtr
      TagCFloat -> goComplex @Float nE (fromVoidPtr (toVoidPtr facPtr)) outPtr
      TagCDouble -> goComplex @Double nE (fromVoidPtr (toVoidPtr facPtr)) outPtr
  where
    goReal :: forall r. (TensorScalar r, Floating (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goReal len fP outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          d <- peekElemOff fP (i * len + i)
          cur <- readRef acc
          writeRef acc (cur + log d)
        s <- readRef acc
        pokeElemOff outP (2 * s) 0

    goComplex :: forall r. (TensorScalar r, Floating (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goComplex len fR outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          (d, _) <- peekC fR (i * len + i)
          cur <- readRef acc
          writeRef acc (cur + log d)
        s <- readRef acc
        pokeElemOff outP (2 * s) 0

zeroScalarRealPart ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  e (Ptr (RealPart a)) ->
  m ()
zeroScalarRealPart outPtr =
  case getScalarTag @a of
    TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
    TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
    TagCFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
    TagCDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0

invQuadFormMatBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr a) -> -- Q (k x k)
  m ()
invQuadFormMatBlocked ops uplo nDim kDim extraBuf aPtr bPtr qPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          kE = fromIntegral kDim :: e Int64
          elemB = sizeOf (undefined :: a)
          n' = max 1 nDim
          facBytes = align64 (n' * n' * elemB)
          facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
          yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
          trTrans = case uplo of
            LowerTri -> NoTrans
            UpperTri -> ConjTrans
      whenM_ (kE `gt` 0) $
        if nDim <= 0
          then case getScalarTag @a of
            TagFloat -> withJanusType @Float @e $ rangeM 0 (kE * kE) (\i -> pokeElemOff qPtr 0 i)
            TagDouble -> withJanusType @Double @e $ rangeM 0 (kE * kE) (\i -> pokeElemOff qPtr 0 i)
            TagCFloat -> withJanusType @Float @e $ rangeM 0 (2 * kE * kE) (\i -> pokeElemOff (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Float)) 0 i)
            TagCDouble -> withJanusType @Double @e $ rangeM 0 (2 * kE * kE) (\i -> pokeElemOff (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Double)) 0 i)
          else do
            choleskyBlocked ops uplo nDim aPtr facPtr
            copyMatrixFlat (nE * kE) bPtr yPtr
            trsmBlockedInPlace ops SideLeft uplo trTrans NonUnitDiag nE kE facPtr nE yPtr kE
            l3Gemm ops ConjTrans NoTrans WBStore kE kE nE yPtr kE yPtr kE qPtr kE

lowerInvQuadFormMatCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerInvQuadFormMatCPUGeneric = invQuadFormMatBlocked genericLevel3Ops

lowerInvQuadFormMatCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerInvQuadFormMatCPUSIMD ctx = invQuadFormMatBlocked (simdLevel3Ops ctx)

traceInvQuadFormBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr (RealPart a)) -> -- out (1)
  m ()
traceInvQuadFormBlocked ops uplo nDim kDim extraBuf aPtr bPtr outPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          kE = fromIntegral kDim :: e Int64
          elemB = sizeOf (undefined :: a)
          n' = max 1 nDim
          facBytes = align64 (n' * n' * elemB)
          facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
          yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
          trTrans = case uplo of
            LowerTri -> NoTrans
            UpperTri -> ConjTrans
      if nDim <= 0 || kDim <= 0
        then zeroScalarRealPart @a outPtr
        else do
          choleskyBlocked ops uplo nDim aPtr facPtr
          copyMatrixFlat (nE * kE) bPtr yPtr
          trsmBlockedInPlace ops SideLeft uplo trTrans NonUnitDiag nE kE facPtr nE yPtr kE
          sumSqFlat (nE * kE) yPtr outPtr

lowerTraceInvQuadFormCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerTraceInvQuadFormCPUGeneric = traceInvQuadFormBlocked genericLevel3Ops

lowerTraceInvQuadFormCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerTraceInvQuadFormCPUSIMD ctx = traceInvQuadFormBlocked (simdLevel3Ops ctx)

logdetSPDBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
logdetSPDBlocked ops uplo nDim extraBuf aPtr outPtr =
  withJanusType @Int64 @e $ do
    let nE = fromIntegral nDim :: e Int64
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
    if nDim <= 0
      then zeroScalarRealPart @a outPtr
      else do
        choleskyBlocked ops uplo nDim aPtr facPtr
        logdetFromCholeskyDiag nE facPtr outPtr

lowerLogdetSPDCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerLogdetSPDCPUGeneric = logdetSPDBlocked genericLevel3Ops

lowerLogdetSPDCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerLogdetSPDCPUSIMD ctx = logdetSPDBlocked (simdLevel3Ops ctx)

logdetAndInvQuadFormBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr a) -> -- x
  e (Ptr (RealPart a)) -> -- logdet out
  e (Ptr (RealPart a)) -> -- quad out
  m ()
logdetAndInvQuadFormBlocked ops uplo nDim extraBuf aPtr xPtr logdetOutPtr quadOutPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          elemB = sizeOf (undefined :: a)
          n' = max 1 nDim
          facBytes = align64 (n' * n' * elemB)
          facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
          yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
          trTrans = case uplo of
            LowerTri -> NoTrans
            UpperTri -> ConjTrans
      if nDim <= 0
        then do
          zeroScalarRealPart @a logdetOutPtr
          zeroScalarRealPart @a quadOutPtr
        else do
          choleskyBlocked ops uplo nDim aPtr facPtr
          logdetFromCholeskyDiag nE facPtr logdetOutPtr
          copyMatrixFlat nE xPtr yPtr
          trsmBlockedInPlace ops SideLeft uplo trTrans NonUnitDiag nE 1 facPtr nE yPtr 1
          sumSqFlat nE yPtr quadOutPtr

lowerLogdetAndInvQuadFormCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerLogdetAndInvQuadFormCPUGeneric = logdetAndInvQuadFormBlocked genericLevel3Ops

lowerLogdetAndInvQuadFormCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  e (Ptr (RealPart a)) ->
  m ()
lowerLogdetAndInvQuadFormCPUSIMD ctx = logdetAndInvQuadFormBlocked (simdLevel3Ops ctx)

--------------------------------------------------------------------------------
-- 4. Blocked LU Decomposition with Partial Pivoting (GETRF)
--------------------------------------------------------------------------------

swapRowsRange ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  e (Ptr a) ->
  e Int64 -> -- ld
  e Int64 -> -- row1
  e Int64 -> -- row2
  e Int64 -> -- colLo
  e Int64 -> -- colHi (exclusive)
  m ()
swapRowsRange matPtr ld r1 r2 colLo colHi =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      whenM_ ((r1 `ne` r2) `land` (colLo `lt` colHi)) $
        rangeM colLo colHi $ \c -> do
          v1 <- peekElemOff matPtr (r1 * ld + c)
          v2 <- peekElemOff matPtr (r2 * ld + c)
          pokeElemOff matPtr v2 (r1 * ld + c)
          pokeElemOff matPtr v1 (r2 * ld + c)

getf2Panel ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  e Int64 -> -- n (full rows & ld)
  e Int64 -> -- k0 (panel starting row/col)
  e Int64 -> -- curK (panel width)
  e (Ptr a) -> -- LU (n x n)
  e (Ptr Int64) -> -- perm (n)
  e (Ptr Int64) -> -- ipiv (curK)
  m ()
getf2Panel nE k0 curK luPtr permPtr ipivPtr =
  case getScalarTag @a of
    TagFloat -> getf2PanelReal @Float nE k0 curK luPtr permPtr ipivPtr
    TagDouble -> getf2PanelReal @Double nE k0 curK luPtr permPtr ipivPtr
    TagCFloat -> getf2PanelComplex @Float nE k0 curK luPtr (fromVoidPtr (toVoidPtr luPtr)) permPtr ipivPtr
    TagCDouble -> getf2PanelComplex @Double nE k0 curK luPtr (fromVoidPtr (toVoidPtr luPtr)) permPtr ipivPtr

getf2PanelReal ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr r) ->
  e (Ptr Int64) ->
  e (Ptr Int64) ->
  m ()
getf2PanelReal nE k0 curK luPtr permPtr ipivPtr =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      let colEnd = k0 + curK
      rangeM 0 curK $ \j -> do
        let k = k0 + j
        pivRef <- newRef k
        firstV <- peekElemOff luPtr (k * nE + k)
        maxRef <- newRef (abs firstV)
        rangeM (k + 1) nE $ \r -> do
          v <- peekElemOff luPtr (r * nE + k)
          let av = abs v
          curMax <- readRef maxRef
          whenM_ (av `gt` curMax) $ do
            writeRef maxRef av
            writeRef pivRef r
        piv <- readRef pivRef
        pokeElemOff ipivPtr piv j
        whenM_ (piv `ne` k) $ do
          pk <- peekElemOff permPtr k
          pp <- peekElemOff permPtr piv
          pokeElemOff permPtr pp k
          pokeElemOff permPtr pk piv
          swapRowsRange luPtr nE k piv k0 colEnd
        diag <- peekElemOff luPtr (k * nE + k)
        whenM_ (diag `ne` 0) $ do
          let invDiag = 1 / diag
          rangeM (k + 1) nE $ \i -> do
            lik0 <- peekElemOff luPtr (i * nE + k)
            let lik = lik0 * invDiag
            pokeElemOff luPtr lik (i * nE + k)
            rangeHintM (LoopHint (Just 4) True 1) (k + 1) colEnd $ \c -> do
              ukc <- peekElemOff luPtr (k * nE + c)
              aic <- peekElemOff luPtr (i * nE + c)
              pokeElemOff luPtr (aic - lik * ukc) (i * nE + c)

getf2PanelComplex ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, TensorScalar (Complex r), Floating (e r), ExpOrd e r, ExpEq e r) =>
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr (Complex r)) ->
  e (Ptr r) ->
  e (Ptr Int64) ->
  e (Ptr Int64) ->
  m ()
getf2PanelComplex nE k0 curK luPtr luR permPtr ipivPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let colEnd = k0 + curK
        rangeM 0 curK $ \j -> do
          let k = k0 + j
          pivRef <- newRef k
          (fr, fi) <- peekC luR (k * nE + k)
          maxRef <- newRef (abs fr + abs fi)
          rangeM (k + 1) nE $ \r -> do
            (vr, vi) <- peekC luR (r * nE + k)
            let av = abs vr + abs vi
            curMax <- readRef maxRef
            whenM_ (av `gt` curMax) $ do
              writeRef maxRef av
              writeRef pivRef r
          piv <- readRef pivRef
          pokeElemOff ipivPtr piv j
          whenM_ (piv `ne` k) $ do
            pk <- peekElemOff permPtr k
            pp <- peekElemOff permPtr piv
            pokeElemOff permPtr pp k
            pokeElemOff permPtr pk piv
            swapRowsRange luPtr nE k piv k0 colEnd
          diag@(dr, di) <- peekC luR (k * nE + k)
          whenM_ ((abs dr + abs di) `gt` 0) $
            rangeM (k + 1) nE $ \i -> do
              lik0 <- peekC luR (i * nE + k)
              let lik = cDivE lik0 diag
              pokeC luR lik (i * nE + k)
              rangeM (k + 1) colEnd $ \c -> do
                ukc <- peekC luR (k * nE + c)
                aic <- peekC luR (i * nE + c)
                pokeC luR (cSubE aic (cMulE lik ukc)) (i * nE + c)

luBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr a) -> -- LU out
  e (Ptr Int64) -> -- perm out
  m ()
luBlocked ops nDim extraBuf aPtr luPtr permPtr =
  withJanusType @a @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          nb = if nDim <= 128 then 32 :: Int64 else 64
          nbE = fromIntegral nb :: e Int64
          ipivPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr Int64)
      whenM_ (nE `gt` 0) $ do
        copyMatrixFlat (nE * nE) aPtr luPtr
        rangeM 0 nE $ \i -> pokeElemOff permPtr i i
        let nBlks = (nE + nbE - 1) `quotient` nbE
        rangeM 0 nBlks $ \bk -> do
          let k0 = bk * nbE
              curK = minI64 nbE (nE - k0)
              r0 = k0 + curK
              remN = nE - r0
          getf2Panel nE k0 curK luPtr permPtr ipivPtr
          -- Deferred row swaps on left columns [0 .. k0)
          whenM_ (k0 `gt` 0) $
            rangeM 0 curK $ \j -> do
              piv <- peekElemOff ipivPtr j
              swapRowsRange luPtr nE (k0 + j) piv 0 k0
          -- Deferred row swaps + panel TRSM + trailing GEMM on right columns [r0 .. n)
          whenM_ (remN `gt` 0) $ do
            rangeM 0 curK $ \j -> do
              piv <- peekElemOff ipivPtr j
              swapRowsRange luPtr nE (k0 + j) piv r0 nE
            let l11 = ptrIndex luPtr (k0 * nE + k0)
                u12 = ptrIndex luPtr (k0 * nE + r0)
                l21 = ptrIndex luPtr (r0 * nE + k0)
                a22 = ptrIndex luPtr (r0 * nE + r0)
            trsmBlockedInPlace ops SideLeft LowerTri NoTrans UnitDiag curK remN l11 nE u12 nE
            l3Gemm ops NoTrans NoTrans WBAccumSub remN remN curK l21 nE u12 nE a22 nE

-- | Portable blocked CPU LU ('GETRF') kernel producing @(LU, perm :: Int64)@.
lowerLUCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Int64) ->
  m ()
lowerLUCPUGeneric = luBlocked genericLevel3Ops

-- | SIMD + Argobots BLIS-blocked CPU LU ('GETRF') kernel producing @(LU, perm :: Int64)@.
lowerLUCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Int64) ->
  m ()
lowerLUCPUSIMD ctx = luBlocked (simdLevel3Ops ctx)

--------------------------------------------------------------------------------
-- 4B. Atomic General Linear Solve (GESV) & Inverse Bilinear Form (x^H A^{-1} y)
--------------------------------------------------------------------------------

solveLinearBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr a) -> -- X (n x k)
  m ()
solveLinearBlocked ops nDim kDim extraBuf aPtr bPtr xPtr =
  withJanusType @a @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $ do
        let nE = fromIntegral nDim :: e Int64
            kE = fromIntegral kDim :: e Int64
            elemB = sizeOf (undefined :: a)
            n' = max 1 nDim
            luBytes = align64 (n' * n' * elemB)
            permBytes = align64 (n' * sizeOf (undefined :: Int64))
            luPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
            permPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral luBytes))) :: e (Ptr Int64)
            luWork = ptrIndex extraBuf (fromIntegral (luBytes + permBytes))
        whenM_ ((nE `gt` 0) `land` (kE `gt` 0)) $ do
          luBlocked ops nDim luWork aPtr luPtr permPtr
          -- Permute rows: X[i, :] = B[perm[i], :]
          rangeM 0 nE $ \i -> do
            pi_ <- peekElemOff permPtr i
            copyMatrixFlat kE (ptrIndex bPtr (pi_ * kE)) (ptrIndex xPtr (i * kE))
          trsmBlockedInPlace ops SideLeft LowerTri NoTrans UnitDiag nE kE luPtr nE xPtr kE
          trsmBlockedInPlace ops SideLeft UpperTri NoTrans NonUnitDiag nE kE luPtr nE xPtr kE

lowerSolveLinearCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerSolveLinearCPUGeneric = solveLinearBlocked genericLevel3Ops

lowerSolveLinearCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  Int ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerSolveLinearCPUSIMD ctx = solveLinearBlocked (simdLevel3Ops ctx)

invBilinearFormBlocked ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Level3Ops m e a ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- x (n)
  e (Ptr a) -> -- y (n)
  e (Ptr a) -> -- out (1)
  m ()
invBilinearFormBlocked ops nDim extraBuf aPtr xPtr yPtr outPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          elemB = sizeOf (undefined :: a)
          solveBytes = solveLinearExtraScratchBytes nDim elemB
          vPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral solveBytes))) :: e (Ptr a)
      if nDim <= 0
        then case getScalarTag @a of
          TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
          TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
          TagCFloat -> withJanusType @Float @e $ pokeC (fromVoidPtr (toVoidPtr outPtr) :: e (Ptr Float)) (0, 0) 0
          TagCDouble -> withJanusType @Double @e $ pokeC (fromVoidPtr (toVoidPtr outPtr) :: e (Ptr Double)) (0, 0) 0
        else do
          solveLinearBlocked ops nDim 1 extraBuf aPtr yPtr vPtr
          case getScalarTag @a of
            TagFloat -> vdotReal @Float nE xPtr vPtr outPtr
            TagDouble -> vdotReal @Double nE xPtr vPtr outPtr
            TagCFloat -> vdotComplex @Float nE (fromVoidPtr (toVoidPtr xPtr)) (fromVoidPtr (toVoidPtr vPtr)) (fromVoidPtr (toVoidPtr outPtr))
            TagCDouble -> vdotComplex @Double nE (fromVoidPtr (toVoidPtr xPtr)) (fromVoidPtr (toVoidPtr vPtr)) (fromVoidPtr (toVoidPtr outPtr))
  where
    vdotReal :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> e (Ptr r) -> m ()
    vdotReal len xP vP outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          xv <- peekElemOff xP i
          vv <- peekElemOff vP i
          cur <- readRef acc
          writeRef acc (cur + xv * vv)
        s <- readRef acc
        pokeElemOff outP s 0

    vdotComplex :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> e (Ptr r) -> m ()
    vdotComplex len xR vR outR =
      withJanusType @r @e $ do
        accR <- newRef (0 :: e r)
        accI <- newRef (0 :: e r)
        rangeM 0 len $ \i -> do
          xv <- peekC xR i
          vv <- peekC vR i
          let (pr, pi_) = cConjMulE xv vv
          cr <- readRef accR
          ci <- readRef accI
          writeRef accR (cr + pr)
          writeRef accI (ci + pi_)
        sr <- readRef accR
        si <- readRef accI
        pokeC outR (sr, si) 0

lowerInvBilinearFormCPUGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerInvBilinearFormCPUGeneric = invBilinearFormBlocked genericLevel3Ops

lowerInvBilinearFormCPUSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  CPULowerCtx ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerInvBilinearFormCPUSIMD ctx = invBilinearFormBlocked (simdLevel3Ops ctx)

--------------------------------------------------------------------------------
-- 5. Blocked Symmetric / Hermitian Eigensolver (SYEV / HEEV)
--------------------------------------------------------------------------------

-- | Scratch layout carved from pre-planned 64-byte-aligned @extraBuf@.
data EighScratch e a r = EighScratch
  { esE :: !(e (Ptr r)),
    esTau :: !(e (Ptr a)),
    esVPanel :: !(e (Ptr a)),
    esWPanel :: !(e (Ptr a)),
    esTMat :: !(e (Ptr a)),
    esMat :: !(e (Ptr a)),
    esVec :: !(e (Ptr a))
  }

carveEighScratch ::
  forall a r e.
  (ExpPtr e Word8, ExpPtrCast e, Num (e Int64), JanusTyped e Word8, JanusTyped e a, JanusTyped e r, Storable a, Storable r) =>
  Int ->
  e (Ptr Word8) ->
  EighScratch e a r
carveEighScratch n base =
  let n' = max 1 n
      nb = 32
      elemB = sizeOf (undefined :: a)
      realB = sizeOf (undefined :: r)
      off0 = 0
      off1 = off0 + align64 (n' * realB)
      off2 = off1 + align64 (n' * elemB)
      off3 = off2 + align64 (n' * nb * elemB)
      off4 = off3 + align64 (n' * nb * elemB)
      off5 = off4 + align64 (nb * nb * elemB)
      off6 = off5 + align64 (n' * n' * elemB)
      at :: forall t. (JanusTyped e t) => Int -> e (Ptr t)
      at o = fromVoidPtr (toVoidPtr (ptrIndex base (fromIntegral o)))
   in EighScratch
        { esE = at @r off0,
          esTau = at @a off1,
          esVPanel = at @a off2,
          esWPanel = at @a off3,
          esTMat = at @a off4,
          esMat = at @a off5,
          esVec = at @a off6
        }

-- | Real Householder reflector @larfg@ on @x[0 .. len-1]@ (strided by @ld@)
-- such that @H x = beta * e_0@, storing @v[1..len-1]@ back into @x[1..len-1]@.
larfgReal ::
  forall r m e.
  (CmdJanus m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  e Int64 -> -- len (>= 1)
  e (Ptr r) -> -- x (elements at idx * ld)
  e Int64 -> -- ld
  m (e r, e r) -- (beta, tau)
larfgReal len xPtr ld =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      alpha <- peekElemOff xPtr 0
      -- Overflow-safe norm via maxAbs scaling
      maxRef <- newRef (abs alpha)
      rangeM 1 len $ \i -> do
        v <- peekElemOff xPtr (i * ld)
        let av = abs v
        cm <- readRef maxRef
        whenM_ (av `gt` cm) (writeRef maxRef av)
      maxA <- readRef maxRef
      betaRef <- newRef alpha
      tauRef <- newRef (0 :: e r)
      whenM_ (maxA `gt` 0) $ do
        ssqTail <- newRef (0 :: e r)
        rangeM 1 len $ \i -> do
          v <- peekElemOff xPtr (i * ld)
          let s = v / maxA
          c <- readRef ssqTail
          writeRef ssqTail (c + s * s)
        tailSq <- readRef ssqTail
        whenM_ (tailSq `gt` 0) $ do
          let aS = alpha / maxA
              xnorm = maxA * sqrt (aS * aS + tailSq)
              beta = ifThenElse (alpha `ge` 0) (negate xnorm) xnorm
              tau = (beta - alpha) / beta
              denom = alpha - beta
              invDenom = ifThenElse (denom `eq` 0) 0 (1 / denom)
          writeRef betaRef beta
          writeRef tauRef tau
          rangeM 1 len $ \i -> do
            v <- peekElemOff xPtr (i * ld)
            pokeElemOff xPtr (v * invDenom) (i * ld)
      (,) <$> readRef betaRef <*> readRef tauRef

-- | Complex Householder reflector @larfg@ on @x[0 .. len-1]@ (strided by @ld@)
-- such that @H^H x = beta * e_0@ with REAL @beta@ and @H = I - tau v v^H@,
-- storing @v[1..len-1]@ back into @x[1..len-1]@.
larfgComplex ::
  forall r m e.
  (CmdJanus m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  e Int64 -> -- len (>= 1)
  e (Ptr r) -> -- xR (complex interleaved, stride ld elements)
  e Int64 -> -- ld
  m (e r, (e r, e r)) -- (beta :: r, tau :: (r, r))
larfgComplex len xR ld =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      (ar, ai) <- peekC xR 0
      maxRef <- newRef (maxAbs2 ar ai)
      rangeM 1 len $ \i -> do
        (vr, vi) <- peekC xR (i * ld)
        let av = maxAbs2 vr vi
        cm <- readRef maxRef
        whenM_ (av `gt` cm) (writeRef maxRef av)
      maxA <- readRef maxRef
      betaRef <- newRef ar
      tauRRef <- newRef (0 :: e r)
      tauIRef <- newRef (0 :: e r)
      whenM_ (maxA `gt` 0) $ do
        ssqTail <- newRef (0 :: e r)
        rangeM 1 len $ \i -> do
          (vr, vi) <- peekC xR (i * ld)
          let sr = vr / maxA
              si = vi / maxA
          c <- readRef ssqTail
          writeRef ssqTail (c + sr * sr + si * si)
        tailSq <- readRef ssqTail
        whenM_ ((tailSq `gt` 0) `lor` (ai `ne` 0)) $ do
          let arS = ar / maxA
              aiS = ai / maxA
              xnorm = maxA * sqrt (arS * arS + aiS * aiS + tailSq)
              beta = ifThenElse (ar `ge` 0) (negate xnorm) xnorm
              tauR = (beta - ar) / beta
              tauI = negate ai / beta
              denom = (ar - beta, ai)
          writeRef betaRef beta
          writeRef tauRRef tauR
          writeRef tauIRef tauI
          rangeM 1 len $ \i -> do
            v <- peekC xR (i * ld)
            pokeC xR (cDivE v denom) (i * ld)
      b <- readRef betaRef
      tr <- readRef tauRRef
      ti <- readRef tauIRef
      pure (b, (tr, ti))
  where
    maxAbs2 x y = let ax = abs x; ay = abs y in ifThenElse (ax `ge` ay) ax ay

-- | Stage 1: Blocked Householder tridiagonalization (real) on lower triangle of @work (n x n)@.
-- Writes real diagonal @d[0..n-1]@, subdiagonal @e[0..n-2]@, @tau[0..n-2]@, and
-- Householder vectors below the subdiagonal in @work@.
tridiagReal ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Level3Ops m e r ->
  Int ->
  e (Ptr r) -> -- work (n x n)
  e (Ptr r) -> -- d (n)
  EighScratch e r r ->
  m ()
tridiagReal ops nDim work dPtr scr =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          nb = 32 :: Int64
          nbE = fromIntegral nb :: e Int64
          ePtr = esE scr
          tauPtr = esTau scr
          vPanel = esVPanel scr
          wPanel = esWPanel scr
          pVec = esVec scr
          -- Blocked loop while remaining size > nb + 1
          nPanels = if nDim > 33 then (nDim - 33 + 31) `div` 32 else 0
          nPanelsE = fromIntegral nPanels :: e Int64
      rangeM 0 nPanelsE $ \bp -> do
        let k0 = bp * nbE
            m = nE - k0
        -- LATRD on columns k0 .. k0 + nb - 1
        rangeM 0 nbE $ \j -> do
          let k = k0 + j
          -- 1. Update column k (rows k..n-1) from previous j panel steps
          whenM_ (j `gt` 0) $
            rangeM j m $ \i -> do
              acc <- newRef (0 :: e r)
              rangeM 0 j $ \p -> do
                vip <- peekElemOff vPanel (i * nbE + p)
                wjp <- peekElemOff wPanel (j * nbE + p)
                wip <- peekElemOff wPanel (i * nbE + p)
                vjp <- peekElemOff vPanel (j * nbE + p)
                cur <- readRef acc
                writeRef acc (cur + vip * wjp + wip * vjp)
              s <- readRef acc
              old <- peekElemOff work ((k0 + i) * nE + k)
              pokeElemOff work (old - s) ((k0 + i) * nE + k)
          -- 2. Record diagonal
          dk <- peekElemOff work (k * nE + k)
          pokeElemOff dPtr dk k
          -- 3. Generate Householder reflector on work[k+1..n-1, k]
          let subLen = m - j - 1
          (beta, tauK) <- larfgReal subLen (ptrIndex work ((k + 1) * nE + k)) nE
          pokeElemOff ePtr beta k
          pokeElemOff tauPtr tauK k
          -- Fill V[:, j]
          rangeM 0 (j + 1) $ \i -> pokeElemOff vPanel 0 (i * nbE + j)
          pokeElemOff vPanel 1 ((j + 1) * nbE + j)
          rangeM (j + 2) m $ \i -> do
            v <- peekElemOff work ((k0 + i) * nE + k)
            pokeElemOff vPanel v (i * nbE + j)
          -- 4. Compute W[:, j]
          rangeM 0 (j + 1) $ \i -> pokeElemOff wPanel 0 (i * nbE + j)
          ifThenElseM_
            (tauK `eq` 0)
            (rangeM (j + 1) m $ \i -> pokeElemOff wPanel 0 (i * nbE + j))
            ( do
                -- Symmetric matvec p[j+1..m-1] = A_orig[k+1..n-1, k+1..n-1] * v[j+1..m-1]
                rangeM (j + 1) m $ \i -> pokeElemOff pVec 0 i
                rangeM (j + 1) m $ \i -> do
                  vi <- peekElemOff vPanel (i * nbE + j)
                  let rowOff = (k0 + i) * nE
                  aii <- peekElemOff work (rowOff + (k0 + i))
                  piRef <- newRef (aii * vi)
                  rangeM (j + 1) i $ \c -> do
                    aic <- peekElemOff work (rowOff + (k0 + c))
                    vc <- peekElemOff vPanel (c * nbE + j)
                    curI <- readRef piRef
                    writeRef piRef (curI + aic * vc)
                    oldC <- peekElemOff pVec c
                    pokeElemOff pVec (oldC + aic * vi) c
                  curI <- readRef piRef
                  oldI <- peekElemOff pVec i
                  pokeElemOff pVec (oldI + curI) i
                -- Deferred panel correction: p -= V_prev (W_prev^T v) + W_prev (V_prev^T v)
                whenM_ (j `gt` 0) $
                  rangeM 0 j $ \p -> do
                    t1Ref <- newRef (0 :: e r)
                    t2Ref <- newRef (0 :: e r)
                    rangeM (j + 1) m $ \i -> do
                      vi <- peekElemOff vPanel (i * nbE + j)
                      wip <- peekElemOff wPanel (i * nbE + p)
                      vip <- peekElemOff vPanel (i * nbE + p)
                      c1 <- readRef t1Ref
                      c2 <- readRef t2Ref
                      writeRef t1Ref (c1 + wip * vi)
                      writeRef t2Ref (c2 + vip * vi)
                    t1 <- readRef t1Ref
                    t2 <- readRef t2Ref
                    rangeM (j + 1) m $ \i -> do
                      vip <- peekElemOff vPanel (i * nbE + p)
                      wip <- peekElemOff wPanel (i * nbE + p)
                      oldP <- peekElemOff pVec i
                      pokeElemOff pVec (oldP - vip * t1 - wip * t2) i
                -- Scale by tau and subtract 0.5 * tau * (v^T p) * v
                vpRef <- newRef (0 :: e r)
                rangeM (j + 1) m $ \i -> do
                  pi0 <- peekElemOff pVec i
                  let piScaled = tauK * pi0
                  pokeElemOff pVec piScaled i
                  vi <- peekElemOff vPanel (i * nbE + j)
                  c <- readRef vpRef
                  writeRef vpRef (c + vi * piScaled)
                vp <- readRef vpRef
                let alphaW = 0.5 * tauK * vp
                rangeM (j + 1) m $ \i -> do
                  piS <- peekElemOff pVec i
                  vi <- peekElemOff vPanel (i * nbE + j)
                  pokeElemOff wPanel (piS - alphaW * vi) (i * nbE + j)
            )
        -- 5. Blocked SYR2K trailing update
        let r0 = k0 + nbE
            remN = nE - r0
        whenM_ (remN `gt` 0) $
          l3Syr2k
            ops
            LowerTri
            WBAccumSub
            remN
            nbE
            (ptrIndex vPanel (nbE * nbE))
            nbE
            (ptrIndex wPanel (nbE * nbE))
            nbE
            (ptrIndex work (r0 * nE + r0))
            nE
      -- Final unblocked SYTD2 on trailing rows [startTail .. n-1]
      let startTail = nPanelsE * nbE
      rangeM startTail (nE - 1) $ \k -> do
        dk <- peekElemOff work (k * nE + k)
        pokeElemOff dPtr dk k
        let subLen = nE - k - 1
        (beta, tauK) <- larfgReal subLen (ptrIndex work ((k + 1) * nE + k)) nE
        pokeElemOff ePtr beta k
        pokeElemOff tauPtr tauK k
        whenM_ (tauK `ne` 0) $ do
          -- Put v into pVec? Use vPanel col 0 for v, pVec for w!
          pokeElemOff vPanel 1 0
          rangeM 1 subLen $ \i -> do
            v <- peekElemOff work ((k + 1 + i) * nE + k)
            pokeElemOff vPanel v i
          rangeM 0 subLen $ \i -> pokeElemOff pVec 0 i
          rangeM 0 subLen $ \i -> do
            vi <- peekElemOff vPanel i
            let rowOff = (k + 1 + i) * nE
            aii <- peekElemOff work (rowOff + (k + 1 + i))
            piRef <- newRef (aii * vi)
            rangeM 0 i $ \c -> do
              aic <- peekElemOff work (rowOff + (k + 1 + c))
              vc <- peekElemOff vPanel c
              curI <- readRef piRef
              writeRef piRef (curI + aic * vc)
              oldC <- peekElemOff pVec c
              pokeElemOff pVec (oldC + aic * vi) c
            curI <- readRef piRef
            oldI <- peekElemOff pVec i
            pokeElemOff pVec (oldI + curI) i
          vpRef <- newRef (0 :: e r)
          rangeM 0 subLen $ \i -> do
            piS <- (* tauK) <$> peekElemOff pVec i
            pokeElemOff pVec piS i
            vi <- peekElemOff vPanel i
            c <- readRef vpRef
            writeRef vpRef (c + vi * piS)
          vp <- readRef vpRef
          let alphaW = 0.5 * tauK * vp
          rangeM 0 subLen $ \i -> do
            piS <- peekElemOff pVec i
            vi <- peekElemOff vPanel i
            pokeElemOff pVec (piS - alphaW * vi) i
          rangeM 0 subLen $ \i -> do
            vi <- peekElemOff vPanel i
            wi <- peekElemOff pVec i
            let rowOff = (k + 1 + i) * nE
            rangeM 0 (i + 1) $ \c -> do
              vc <- peekElemOff vPanel c
              wc <- peekElemOff pVec c
              old <- peekElemOff work (rowOff + (k + 1 + c))
              pokeElemOff work (old - vi * wc - wi * vc) (rowOff + (k + 1 + c))
      -- Last diagonal element
      whenM_ (nE `gt` 0) $ do
        dLast <- peekElemOff work ((nE - 1) * nE + (nE - 1))
        pokeElemOff dPtr dLast (nE - 1)

-- | Stage 1: Blocked Householder tridiagonalization (complex Hermitian) on lower
-- triangle of @work (n x n)@. Produces real @d[0..n-1]@, real @e[0..n-2]@,
-- complex @tau[0..n-2]@, and complex reflectors in @work@.
tridiagComplex ::
  forall r m e.
  (CmdParWorker m e, TensorScalar r, TensorScalar (Complex r), Floating (e r), ExpOrd e r, ExpEq e r) =>
  Level3Ops m e (Complex r) ->
  Int ->
  e (Ptr (Complex r)) -> -- work (n x n)
  e (Ptr r) -> -- d (n)
  EighScratch e (Complex r) r ->
  m ()
tridiagComplex ops nDim work dPtr scr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let nE = fromIntegral nDim :: e Int64
            nb = 32 :: Int64
            nbE = fromIntegral nb :: e Int64
            workR = fromVoidPtr (toVoidPtr work) :: e (Ptr r)
            ePtr = esE scr
            tauR = fromVoidPtr (toVoidPtr (esTau scr)) :: e (Ptr r)
            vPanel = esVPanel scr
            wPanel = esWPanel scr
            vR = fromVoidPtr (toVoidPtr vPanel) :: e (Ptr r)
            wR = fromVoidPtr (toVoidPtr wPanel) :: e (Ptr r)
            pR = fromVoidPtr (toVoidPtr (esVec scr)) :: e (Ptr r)
            nPanels = if nDim > 33 then (nDim - 33 + 31) `div` 32 else 0
            nPanelsE = fromIntegral nPanels :: e Int64
        rangeM 0 nPanelsE $ \bp -> do
          let k0 = bp * nbE
              m = nE - k0
          rangeM 0 nbE $ \j -> do
            let k = k0 + j
            -- 1. Update column k from previous j panel reflectors
            whenM_ (j `gt` 0) $
              rangeM j m $ \i -> do
                accR <- newRef (0 :: e r)
                accI <- newRef (0 :: e r)
                rangeM 0 j $ \p -> do
                  vip <- peekC vR (i * nbE + p)
                  wjp <- peekC wR (j * nbE + p)
                  wip <- peekC wR (i * nbE + p)
                  vjp <- peekC vR (j * nbE + p)
                  let (sr, si) = cAddE (cMulConjE vip wjp) (cMulConjE wip vjp)
                  cr <- readRef accR
                  ci <- readRef accI
                  writeRef accR (cr + sr)
                  writeRef accI (ci + si)
                sr <- readRef accR
                si <- readRef accI
                (oldR, oldI) <- peekC workR ((k0 + i) * nE + k)
                let newI = ifThenElse (i `eq` j) 0 (oldI - si)
                pokeC workR (oldR - sr, newI) ((k0 + i) * nE + k)
            -- 2. Record real diagonal
            (dkr, _) <- peekC workR (k * nE + k)
            pokeElemOff dPtr dkr k
            -- 3. Generate complex Householder reflector on work[k+1..n-1, k]
            let subLen = m - j - 1
            (beta, tauK@(tauR0, tauI0)) <- larfgComplex subLen (ptrIndex workR (2 * ((k + 1) * nE + k))) nE
            pokeElemOff ePtr beta k
            pokeC tauR tauK k
            -- Fill V[:, j]
            rangeM 0 (j + 1) $ \i -> pokeC vR (0, 0) (i * nbE + j)
            pokeC vR (1, 0) ((j + 1) * nbE + j)
            rangeM (j + 2) m $ \i -> do
              v <- peekC workR ((k0 + i) * nE + k)
              pokeC vR v (i * nbE + j)
            -- 4. Compute W[:, j]
            rangeM 0 (j + 1) $ \i -> pokeC wR (0, 0) (i * nbE + j)
            ifThenElseM_
              ((tauR0 `eq` 0) `land` (tauI0 `eq` 0))
              (rangeM (j + 1) m $ \i -> pokeC wR (0, 0) (i * nbE + j))
              ( do
                  -- Hermitian matvec p = A_orig * v reading lower triangle (A[c,i] = conj(A[i,c]))
                  rangeM (j + 1) m $ \i -> pokeC pR (0, 0) i
                  rangeM (j + 1) m $ \i -> do
                    vi@(vir, vii) <- peekC vR (i * nbE + j)
                    let rowOff = (k0 + i) * nE
                    (aiir, _) <- peekC workR (rowOff + (k0 + i))
                    piR <- newRef (aiir * vir)
                    piI <- newRef (aiir * vii)
                    rangeM (j + 1) i $ \c -> do
                      aic <- peekC workR (rowOff + (k0 + c))
                      vc <- peekC vR (c * nbE + j)
                      let (pr, pi_) = cMulE aic vc
                      cr <- readRef piR
                      ci <- readRef piI
                      writeRef piR (cr + pr)
                      writeRef piI (ci + pi_)
                      -- Symmetric upper contribution: A[c, i] * v[i] = conj(A[i, c]) * v[i]
                      oldC <- peekC pR c
                      pokeC pR (cAddE oldC (cConjMulE aic vi)) c
                    curR <- readRef piR
                    curI <- readRef piI
                    oldI <- peekC pR i
                    pokeC pR (cAddE oldI (curR, curI)) i
                  -- Deferred panel correction: p -= V_prev (W_prev^H v) + W_prev (V_prev^H v)
                  whenM_ (j `gt` 0) $
                    rangeM 0 j $ \p -> do
                      t1R <- newRef (0 :: e r)
                      t1I <- newRef (0 :: e r)
                      t2R <- newRef (0 :: e r)
                      t2I <- newRef (0 :: e r)
                      rangeM (j + 1) m $ \i -> do
                        vi <- peekC vR (i * nbE + j)
                        wip <- peekC wR (i * nbE + p)
                        vip <- peekC vR (i * nbE + p)
                        let (d1r, d1i) = cConjMulE wip vi
                            (d2r, d2i) = cConjMulE vip vi
                        readRef t1R >>= \x -> writeRef t1R (x + d1r)
                        readRef t1I >>= \x -> writeRef t1I (x + d1i)
                        readRef t2R >>= \x -> writeRef t2R (x + d2r)
                        readRef t2I >>= \x -> writeRef t2I (x + d2i)
                      t1 <- (,) <$> readRef t1R <*> readRef t1I
                      t2 <- (,) <$> readRef t2R <*> readRef t2I
                      rangeM (j + 1) m $ \i -> do
                        vip <- peekC vR (i * nbE + p)
                        wip <- peekC wR (i * nbE + p)
                        oldP <- peekC pR i
                        pokeC pR (cSubE (cSubE oldP (cMulE vip t1)) (cMulE wip t2)) i
                  -- Scale p *= tau_k, alphaW = 0.5 * conj(tau_k) * (v^H p), W = p - alphaW * v
                  vpR <- newRef (0 :: e r)
                  vpI <- newRef (0 :: e r)
                  rangeM (j + 1) m $ \i -> do
                    pi0 <- peekC pR i
                    let piS = cMulE tauK pi0
                    pokeC pR piS i
                    vi <- peekC vR (i * nbE + j)
                    let (dr, di) = cConjMulE vi piS
                    readRef vpR >>= \x -> writeRef vpR (x + dr)
                    readRef vpI >>= \x -> writeRef vpI (x + di)
                  vp <- (,) <$> readRef vpR <*> readRef vpI
                  let (awR, awI) = cMulE (0.5 * tauR0, negate (0.5 * tauI0)) vp
                  rangeM (j + 1) m $ \i -> do
                    piS <- peekC pR i
                    vi <- peekC vR (i * nbE + j)
                    pokeC wR (cSubE piS (cMulE (awR, awI) vi)) (i * nbE + j)
              )
          -- 5. Blocked HER2K trailing update
          let r0 = k0 + nbE
              remN = nE - r0
          whenM_ (remN `gt` 0) $
            l3Syr2k
              ops
              LowerTri
              WBAccumSub
              remN
              nbE
              (ptrIndex vPanel (nbE * nbE))
              nbE
              (ptrIndex wPanel (nbE * nbE))
              nbE
              (ptrIndex work (r0 * nE + r0))
              nE
        -- Final unblocked HETD2 on trailing rows [startTail .. n-1]
        let startTail = nPanelsE * nbE
        rangeM startTail (nE - 1) $ \k -> do
          (dkr, _) <- peekC workR (k * nE + k)
          pokeElemOff dPtr dkr k
          let subLen = nE - k - 1
          (beta, tauK@(tauR0, tauI0)) <- larfgComplex subLen (ptrIndex workR (2 * ((k + 1) * nE + k))) nE
          pokeElemOff ePtr beta k
          pokeC tauR tauK k
          whenM_ ((tauR0 `ne` 0) `lor` (tauI0 `ne` 0)) $ do
            pokeC vR (1, 0) 0
            rangeM 1 subLen $ \i -> do
              v <- peekC workR ((k + 1 + i) * nE + k)
              pokeC vR v i
            rangeM 0 subLen $ \i -> pokeC pR (0, 0) i
            rangeM 0 subLen $ \i -> do
              vi@(vir, vii) <- peekC vR i
              let rowOff = (k + 1 + i) * nE
              (aiir, _) <- peekC workR (rowOff + (k + 1 + i))
              piR <- newRef (aiir * vir)
              piI <- newRef (aiir * vii)
              rangeM 0 i $ \c -> do
                aic <- peekC workR (rowOff + (k + 1 + c))
                vc <- peekC vR c
                let (pr, pi_) = cMulE aic vc
                readRef piR >>= \x -> writeRef piR (x + pr)
                readRef piI >>= \x -> writeRef piI (x + pi_)
                oldC <- peekC pR c
                pokeC pR (cAddE oldC (cConjMulE aic vi)) c
              curR <- readRef piR
              curI <- readRef piI
              oldI <- peekC pR i
              pokeC pR (cAddE oldI (curR, curI)) i
            vpR <- newRef (0 :: e r)
            vpI <- newRef (0 :: e r)
            rangeM 0 subLen $ \i -> do
              pi0 <- peekC pR i
              let piS = cMulE tauK pi0
              pokeC pR piS i
              vi <- peekC vR i
              let (dr, di) = cConjMulE vi piS
              readRef vpR >>= \x -> writeRef vpR (x + dr)
              readRef vpI >>= \x -> writeRef vpI (x + di)
            vp <- (,) <$> readRef vpR <*> readRef vpI
            let alphaW = cMulE (0.5 * tauR0, negate (0.5 * tauI0)) vp
            rangeM 0 subLen $ \i -> do
              piS <- peekC pR i
              vi <- peekC vR i
              pokeC pR (cSubE piS (cMulE alphaW vi)) i
            rangeM 0 subLen $ \i -> do
              vi <- peekC vR i
              wi <- peekC pR i
              let rowOff = (k + 1 + i) * nE
              rangeM 0 (i + 1) $ \c -> do
                vc <- peekC vR c
                wc <- peekC pR c
                (oldR, oldI) <- peekC workR (rowOff + (k + 1 + c))
                let (dr, di) = cAddE (cMulConjE vi wc) (cMulConjE wi vc)
                pokeC workR (oldR - dr, ifThenElse (i `eq` c) 0 (oldI - di)) (rowOff + (k + 1 + c))
        whenM_ (nE `gt` 0) $ do
          (dLast, _) <- peekC workR ((nE - 1) * nE + (nE - 1))
          pokeElemOff dPtr dLast (nE - 1)

-- | Stage 2: Blocked @ORGTR@ / @UNGTR@ building @Q_1^H@ directly into @esMat@
-- from the Householder reflectors stored below the subdiagonal of @work@.
-- Uses WY factor @T@ (upper triangular @b x b@) and Level-3 BLIS GEMM:
-- @Q_1^H <- Q_1^H - ((Q_1^H * V) * T^H) * V^H@.
formQHFromReflectors ::
  forall a r m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Level3Ops m e a ->
  Int ->
  e (Ptr a) -> -- work (contains reflectors in cols 0..n-2)
  EighScratch e a r ->
  m ()
formQHFromReflectors ops nDim work scr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let nE = fromIntegral nDim :: e Int64
          qhPtr = esMat scr
          vPanel = esVPanel scr
          tmpPanel = esWPanel scr
          tMat = esTMat scr
          tauPtr = esTau scr
          nb = 32 :: Int64
          nbE = fromIntegral nb :: e Int64
      -- Initialize Q_1^H = I
      ( case getScalarTag @a of
          TagFloat -> initIdentReal @Float nE qhPtr
          TagDouble -> initIdentReal @Double nE qhPtr
          TagCFloat -> initIdentComplex @Float nE (fromVoidPtr (toVoidPtr qhPtr))
          TagCDouble -> initIdentComplex @Double nE (fromVoidPtr (toVoidPtr qhPtr))
        ) ::
          m ()
      whenM_ (nE `gt` 1) $ do
        let nRefl = nE - 1
            nBlks = (nRefl + nbE - 1) `quotient` nbE
        -- Apply blocks in reverse order so Q_1 = H_0 H_1 ... H_{n-2}
        rangeM 0 nBlks $ \rev -> do
          let bi = nBlks - 1 - rev
              k0 = bi * nbE
              curB = minI64 nbE (nRefl - k0)
              m = nE - (k0 + 1) -- rows k0+1 .. n-1
          -- 1. Extract unit lower trapezoidal V (m x curB, stride curB)
          ( case getScalarTag @a of
              TagFloat -> extractVReal @Float nE k0 curB m work vPanel
              TagDouble -> extractVReal @Double nE k0 curB m work vPanel
              TagCFloat -> extractVComplex @Float nE k0 curB m (fromVoidPtr (toVoidPtr work)) (fromVoidPtr (toVoidPtr vPanel))
              TagCDouble -> extractVComplex @Double nE k0 curB m (fromVoidPtr (toVoidPtr work)) (fromVoidPtr (toVoidPtr vPanel))
            ) ::
              m ()
          -- 2. Build upper triangular WY factor T (curB x curB, stride curB)
          ( case getScalarTag @a of
              TagFloat -> buildTReal @Float k0 curB m vPanel tauPtr tMat
              TagDouble -> buildTReal @Double k0 curB m vPanel tauPtr tMat
              TagCFloat -> buildTComplex @Float k0 curB m (fromVoidPtr (toVoidPtr vPanel)) (fromVoidPtr (toVoidPtr tauPtr)) (fromVoidPtr (toVoidPtr tMat))
              TagCDouble -> buildTComplex @Double k0 curB m (fromVoidPtr (toVoidPtr vPanel)) (fromVoidPtr (toVoidPtr tauPtr)) (fromVoidPtr (toVoidPtr tMat))
            ) ::
              m ()
          -- 3. Apply Q_1^H[k0+1..n-1, k0+1..n-1] -= ((Q_1^H * V) * T^H) * V^H
          --    Note: rows 0..k0 of Q_1^H are zero in columns k0+1..n-1 because we go backward!
          let qhSub = ptrIndex qhPtr ((k0 + 1) * nE + (k0 + 1))
          -- tmpPanel (m x curB, stride curB) = qhSub * V
          l3Gemm ops NoTrans NoTrans WBStore m curB m qhSub nE vPanel curB tmpPanel curB
          -- tmpPanel <- tmpPanel * T^H (in-place per row, right multiply by lower triangular T^H)
          ( case getScalarTag @a of
              TagFloat -> mulRightTHReal @Float m curB tmpPanel tMat
              TagDouble -> mulRightTHReal @Double m curB tmpPanel tMat
              TagCFloat -> mulRightTHComplex @Float m curB (fromVoidPtr (toVoidPtr tmpPanel)) (fromVoidPtr (toVoidPtr tMat))
              TagCDouble -> mulRightTHComplex @Double m curB (fromVoidPtr (toVoidPtr tmpPanel)) (fromVoidPtr (toVoidPtr tMat))
            ) ::
              m ()
          -- qhSub -= tmpPanel * V^H
          l3Gemm ops NoTrans ConjTrans WBAccumSub m m curB tmpPanel curB vPanel curB qhSub nE
  where
    initIdentReal :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e (Ptr s) -> m ()
    initIdentReal nE p =
      withJanusType @s @e $
        rangeM 0 nE $ \i ->
          rangeM 0 nE $ \j ->
            pokeElemOff p (ifThenElse (i `eq` j) 1 0) (i * nE + j)
    initIdentComplex :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e (Ptr s) -> m ()
    initIdentComplex nE pR =
      withJanusType @s @e $
        rangeM 0 nE $ \i ->
          rangeM 0 nE $ \j ->
            pokeC pR (ifThenElse (i `eq` j) 1 0, 0) (i * nE + j)
    extractVReal :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> m ()
    extractVReal nE k0 curB m wP vP =
      withJanusType @s @e $
        rangeM 0 m $ \i ->
          rangeM 0 curB $ \j ->
            ifThenElseM_
              (i `lt` j)
              (pokeElemOff vP 0 (i * curB + j))
              ( ifThenElseM_
                  (i `eq` j)
                  (pokeElemOff vP 1 (i * curB + j))
                  (peekElemOff wP ((k0 + 1 + i) * nE + (k0 + j)) >>= \v -> pokeElemOff vP v (i * curB + j))
              )
    extractVComplex :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> m ()
    extractVComplex nE k0 curB m wR vR =
      withJanusType @s @e $
        rangeM 0 m $ \i ->
          rangeM 0 curB $ \j -> do
            ifThenElseM_
              (i `lt` j)
              (pokeC vR (0, 0) (i * curB + j))
              ( ifThenElseM_
                  (i `eq` j)
                  (pokeC vR (1, 0) (i * curB + j))
                  (peekC wR ((k0 + 1 + i) * nE + (k0 + j)) >>= \v -> pokeC vR v (i * curB + j))
              )
    buildTReal :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> e (Ptr s) -> m ()
    buildTReal k0 curB m vP tauP tP =
      withJanusType @s @e $ do
        rangeM 0 (curB * curB) $ \idx -> pokeElemOff tP 0 idx
        rangeM 0 curB $ \j -> do
          tauJ <- peekElemOff tauP (k0 + j)
          pokeElemOff tP tauJ (j * curB + j)
          whenM_ (j `gt` 0) $ do
            -- First compute c[0..j-1] = -tauJ * V[j..m-1, 0..j-1]^T * V[j..m-1, j]
            -- Store temporarily in T[0..j-1, j]
            rangeM 0 j $ \p -> do
              acc <- newRef (0 :: e s)
              rangeM j m $ \i -> do
                vip <- peekElemOff vP (i * curB + p)
                vij <- peekElemOff vP (i * curB + j)
                readRef acc >>= \cur -> writeRef acc (cur + vip * vij)
              s <- readRef acc
              pokeElemOff tP (negate tauJ * s) (p * curB + j)
            -- Multiply T[0..j-1, j] <- T[0..j-1, 0..j-1] * T[0..j-1, j] (upper triangular!)
            rangeM 0 j $ \r -> do
              acc <- newRef (0 :: e s)
              rangeM r j $ \p -> do
                trp <- peekElemOff tP (r * curB + p)
                cp <- peekElemOff tP (p * curB + j)
                readRef acc >>= \cur -> writeRef acc (cur + trp * cp)
              val <- readRef acc
              pokeElemOff tP val (r * curB + j)
    buildTComplex :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> e (Ptr s) -> m ()
    buildTComplex k0 curB m vR tauR tR =
      withJanusType @s @e $ do
        rangeM 0 (curB * curB) $ \idx -> pokeC tR (0, 0) idx
        rangeM 0 curB $ \j -> do
          tauJ@(tjr, tji) <- peekC tauR (k0 + j)
          let negTauJ = (negate tjr, negate tji)
          pokeC tR tauJ (j * curB + j)
          whenM_ (j `gt` 0) $ do
            rangeM 0 j $ \p -> do
              accR <- newRef (0 :: e s)
              accI <- newRef (0 :: e s)
              rangeM j m $ \i -> do
                vip <- peekC vR (i * curB + p)
                vij <- peekC vR (i * curB + j)
                let (dr, di) = cConjMulE vip vij
                readRef accR >>= \x -> writeRef accR (x + dr)
                readRef accI >>= \x -> writeRef accI (x + di)
              sr <- readRef accR
              si <- readRef accI
              pokeC tR (cMulE negTauJ (sr, si)) (p * curB + j)
            rangeM 0 j $ \r -> do
              accR <- newRef (0 :: e s)
              accI <- newRef (0 :: e s)
              rangeM r j $ \p -> do
                trp <- peekC tR (r * curB + p)
                cp <- peekC tR (p * curB + j)
                let (dr, di) = cMulE trp cp
                readRef accR >>= \x -> writeRef accR (x + dr)
                readRef accI >>= \x -> writeRef accI (x + di)
              vr <- readRef accR
              vi <- readRef accI
              pokeC tR (vr, vi) (r * curB + j)
    -- In-place right-multiply M (m x b) <- M * T^H where T is upper triangular (so T^H is lower triangular)
    -- Processing columns j = 0 .. b-1: (M * T^H)[i, j] = sum_{p=j..b-1} M[i, p] * conj(T[j, p])
    mulRightTHReal :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> m ()
    mulRightTHReal m curB matP tP =
      withJanusType @s @e $
        rangeM 0 m $ \i ->
          rangeM 0 curB $ \j -> do
            acc <- newRef (0 :: e s)
            rangeM j curB $ \p -> do
              mip <- peekElemOff matP (i * curB + p)
              tjp <- peekElemOff tP (j * curB + p)
              readRef acc >>= \cur -> writeRef acc (cur + mip * tjp)
            val <- readRef acc
            pokeElemOff matP val (i * curB + j)
    mulRightTHComplex :: forall s. (TensorScalar s, Num (e s)) => e Int64 -> e Int64 -> e (Ptr s) -> e (Ptr s) -> m ()
    mulRightTHComplex m curB matR tR =
      withJanusType @s @e $
        rangeM 0 m $ \i ->
          rangeM 0 curB $ \j -> do
            accR <- newRef (0 :: e s)
            accI <- newRef (0 :: e s)
            rangeM j curB $ \p -> do
              mip <- peekC matR (i * curB + p)
              tjp <- peekC tR (j * curB + p)
              let (dr, di) = cMulConjE mip tjp
              readRef accR >>= \x -> writeRef accR (x + dr)
              readRef accI >>= \x -> writeRef accI (x + di)
            vr <- readRef accR
            vi <- readRef accI
            pokeC matR (vr, vi) (i * curB + j)

-- | SIMD-vectorized real Givens row rotation on two contiguous rows of length
-- @rowLen@ real scalars:
-- @rowA' = c * rowA + s * rowB@, @rowB' = -s * rowA + c * rowB@.
applyGivensRowsSIMD ::
  forall v r m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v r,
    KnownNat v,
    TensorScalar r,
    Num (e r),
    JanusTyped e (SIMDVector e v r),
    ExpSIMDVec e v r,
    ExpSIMDArith e v r,
    ExpSIMDFloat e v r,
    CmdSIMDMem m e v r
  ) =>
  Proxy v ->
  e Int64 -> -- rowLen (n for real, 2*n for complex)
  e r -> -- c
  e r -> -- s
  e (Ptr r) -> -- rowA
  e (Ptr r) -> -- rowB
  m ()
applyGivensRowsSIMD pV rowLen cE sE rowA rowB =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal pV) :: Int64
          vE = fromIntegral vInt :: e Int64
          vecEnd = (rowLen `quotient` vE) * vE
          cVec = vsplat @e @v @r cE
          sVec = vsplat @e @v @r sE
          negSVec = vsplat @e @v @r (negate sE)
      rangeM 0 (rowLen `quotient` vE) $ \blk -> do
        let off = blk * vE
            pA = ptrIndex rowA off
            pB = ptrIndex rowB off
        va <- vload @m @e @v @r pA
        vb <- vload @m @e @v @r pB
        let na = vfma sVec vb (vmul cVec va)
            nb = vfma negSVec va (vmul cVec vb)
        vstore @m @e @v @r pA na
        vstore @m @e @v @r pB nb
      rangeM vecEnd rowLen $ \i -> do
        va <- peekElemOff rowA i
        vb <- peekElemOff rowB i
        pokeElemOff rowA (cE * va + sE * vb) i
        pokeElemOff rowB (negate sE * va + cE * vb) i

applyGivensRowsGeneric ::
  forall r m e.
  (CmdJanus m e, TensorScalar r, Num (e r)) =>
  e Int64 ->
  e r ->
  e r ->
  e (Ptr r) ->
  e (Ptr r) ->
  m ()
applyGivensRowsGeneric rowLen cE sE rowA rowB =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      rangeHintM (LoopHint (Just 4) True 1) 0 rowLen $ \i -> do
        va <- peekElemOff rowA i
        vb <- peekElemOff rowB i
        pokeElemOff rowA (cE * va + sE * vb) i
        pokeElemOff rowB (negate sE * va + cE * vb) i

-- | Stage 3: Implicit QR with Wilkinson shift ('STEQR') on real tridiagonal
-- @(d[0..n-1], e[0..n-2])@, optionally applying real Givens rotations to
-- contiguous rows of @Q^H@ (as @rowLen@ real scalars per row: @n@ for real,
-- @2*n@ for complex).
steqrCore ::
  forall r m e.
  (CmdJanus m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  e r -> -- machine epsilon for deflation
  Int -> -- n
  Bool -> -- needVecs
  e Int64 -> -- rowLen in real scalars (n or 2*n)
  (e Int64 -> e r -> e r -> e (Ptr r) -> e (Ptr r) -> m ()) -> -- row Givens callback
  e (Ptr r) -> -- d (in/out)
  e (Ptr r) -> -- e (in/out)
  e (Ptr r) -> -- qhR (as Ptr r, ignored when not needVecs)
  m ()
steqrCore epsE nDim needVecs rowLen applyGivens dPtr ePtr qhR =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let nE = fromIntegral nDim :: e Int64
            maxIter = fromIntegral (max 64 (30 * nDim)) :: e Int64
        whenM_ (nE `gt` 1) $ do
          lRef <- newRef (0 :: e Int64)
          iterRef <- newRef (0 :: e Int64)
          whileM true $ \outerCont -> do
            l <- readRef lRef
            ifThenElseM_
              (l `ge` nE)
              (writeRef outerCont false)
              ( do
                  -- Find smallest m >= l where e[m] is negligible
                  mRef <- newRef l
                  whileM true $ \findCont -> do
                    m <- readRef mRef
                    ifThenElseM_
                      (m `ge` (nE - 1))
                      (writeRef findCont false)
                      ( do
                          em <- peekElemOff ePtr m
                          dm <- peekElemOff dPtr m
                          dm1 <- peekElemOff dPtr (m + 1)
                          let thresh = epsE * (abs dm + abs dm1)
                          ifThenElseM_
                            (abs em `le` thresh)
                            ( do
                                pokeElemOff ePtr 0 m
                                writeRef findCont false
                            )
                            (writeRef mRef (m + 1))
                      )
                  m <- readRef mRef
                  ifThenElseM_
                    (m `eq` l)
                    (writeRef lRef (l + 1))
                    ( do
                        it <- readRef iterRef
                        ifThenElseM_
                          (it `ge` maxIter)
                          (writeRef outerCont false)
                          ( do
                              writeRef iterRef (it + 1)
                              -- Wilkinson shift from trailing 2x2 block (m-1, m)
                              dm1 <- peekElemOff dPtr (m - 1)
                              dm <- peekElemOff dPtr m
                              em1 <- peekElemOff ePtr (m - 1)
                              let delta = 0.5 * (dm1 - dm)
                                  rShift = hypotE delta em1
                                  denom = delta + ifThenElse (delta `ge` 0) rShift (negate rShift)
                                  mu = ifThenElse (denom `eq` 0) dm (dm - (em1 * em1) / denom)
                              dl <- peekElemOff dPtr l
                              el <- peekElemOff ePtr l
                              xRef <- newRef (dl - mu)
                              zRef <- newRef el
                              rangeM l m $ \k -> do
                                x <- readRef xRef
                                z <- readRef zRef
                                let rG = hypotE x z
                                    cG = ifThenElse (z `eq` 0) 1 (ifThenElse (rG `eq` 0) 1 (x / rG))
                                    sG = ifThenElse (z `eq` 0) 0 (ifThenElse (rG `eq` 0) 0 (z / rG))
                                whenM_ (k `gt` l) $
                                  pokeElemOff ePtr (ifThenElse (z `eq` 0) x rG) (k - 1)
                                dk <- peekElemOff dPtr k
                                dk1 <- peekElemOff dPtr (k + 1)
                                ek <- peekElemOff ePtr k
                                let newDk = cG * cG * dk + 2 * cG * sG * ek + sG * sG * dk1
                                    newDk1 = sG * sG * dk - 2 * cG * sG * ek + cG * cG * dk1
                                    newEk = cG * sG * (dk1 - dk) + (cG * cG - sG * sG) * ek
                                pokeElemOff dPtr newDk k
                                pokeElemOff dPtr newDk1 (k + 1)
                                pokeElemOff ePtr newEk k
                                whenM_ ((k + 1) `lt` m) $ do
                                  ek1 <- peekElemOff ePtr (k + 1)
                                  writeRef xRef newEk
                                  writeRef zRef (sG * ek1)
                                  pokeElemOff ePtr (cG * ek1) (k + 1)
                                if needVecs
                                  then
                                    applyGivens
                                      rowLen
                                      cG
                                      sG
                                      (ptrIndex qhR (k * rowLen))
                                      (ptrIndex qhR ((k + 1) * rowLen))
                                  else pure ()
                          )
                    )
              )

-- | Stage 4: Ascending selection sort of eigenvalues @d[0..n-1]@ (permuting
-- rows of @Q^H@) followed by L1-tiled transpose-conjugate @Q^H -> Q@.
sortAndFinishEigh ::
  forall a r m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Num (e r), ExpOrd e r) =>
  Level3Ops m e a ->
  Int ->
  Bool ->
  e (Ptr r) -> -- d (n)
  e (Ptr a) -> -- qh (n x n)
  e (Ptr a) -> -- qOut (n x n, only touched when needVecs)
  m ()
sortAndFinishEigh ops nDim needVecs dPtr qhPtr qOutPtr =
  withJanusType @a @e $
    withJanusType @r @e $
      withJanusType @Int64 @e $ do
        let nE = fromIntegral nDim :: e Int64
        rangeM 0 nE $ \i -> do
          minIdxRef <- newRef i
          di <- peekElemOff dPtr i
          minValRef <- newRef di
          rangeM (i + 1) nE $ \j -> do
            dj <- peekElemOff dPtr j
            mv <- readRef minValRef
            whenM_ (dj `lt` mv) $ do
              writeRef minValRef dj
              writeRef minIdxRef j
          minIdx <- readRef minIdxRef
          whenM_ (minIdx `ne` i) $ do
            mv <- readRef minValRef
            pokeElemOff dPtr mv i
            pokeElemOff dPtr di minIdx
            if needVecs
              then swapRowsRange qhPtr nE i minIdx 0 nE
              else pure ()
        if needVecs
          then case getScalarTag @a of
            TagFloat ->
              lowerTiledTransposeCPU (l3UsePar ops) (l3ParThresh ops) (l3NumCores ops) 16 nDim nDim qhPtr qOutPtr
            TagDouble ->
              lowerTiledTransposeCPU (l3UsePar ops) (l3ParThresh ops) (l3NumCores ops) 16 nDim nDim qhPtr qOutPtr
            TagCFloat ->
              tiledConjTranspose @Float nDim (fromVoidPtr (toVoidPtr qhPtr)) (fromVoidPtr (toVoidPtr qOutPtr))
            TagCDouble ->
              tiledConjTranspose @Double nDim (fromVoidPtr (toVoidPtr qhPtr)) (fromVoidPtr (toVoidPtr qOutPtr))
          else pure ()
  where
    tiledConjTranspose ::
      forall s.
      (TensorScalar s, Num (e s)) =>
      Int ->
      e (Ptr s) ->
      e (Ptr s) ->
      m ()
    tiledConjTranspose n srcR dstR =
      withJanusType @s @e $ do
        let nE = fromIntegral n :: e Int64
            t = 16 :: Int64
            tE = fromIntegral t :: e Int64
            nTiles = (nE + tE - 1) `quotient` tE
        withPanelBuffer @s (2 * 16 * 17) $ \tileBuf ->
          rangeM 0 nTiles $ \tr ->
            rangeM 0 nTiles $ \tc -> do
              let r0 = tr * tE
                  c0 = tc * tE
                  rLen = minI64 tE (nE - r0)
                  cLen = minI64 tE (nE - c0)
              rangeM 0 rLen $ \dr ->
                rangeM 0 cLen $ \dc -> do
                  (vr, vi) <- peekC srcR ((r0 + dr) * nE + (c0 + dc))
                  pokeC tileBuf (vr, negate vi) (dc * 17 + dr)
              rangeM 0 cLen $ \dc ->
                rangeM 0 rLen $ \dr -> do
                  v <- peekC tileBuf (dc * 17 + dr)
                  pokeC dstR v ((c0 + dc) * nE + (r0 + dr))

eighDriver ::
  forall a r m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Level3Ops m e a ->
  (e Int64 -> e r -> e r -> e (Ptr r) -> e (Ptr r) -> m ()) ->
  Int ->
  Bool ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (input)
  e (Ptr r) -> -- w (eigenvalues out)
  e (Ptr a) -> -- Q (eigenvectors out; ignored if not needVecs)
  m ()
eighDriver ops applyGivens nDim needVecs extraBuf aPtr wPtr qPtr =
  withJanusType @a @e $
    withJanusType @r @e $
      withJanusType @Word8 @e $
        withJanusType @Int64 @e $ do
        let nE = fromIntegral nDim :: e Int64
            scr = carveEighScratch @a @r nDim extraBuf
            -- When needVecs, reuse Q as work during Stage 1/2 (then Stage 4 writes Q^H^H into Q).
            -- When not needVecs, use esMat as work so Q is untouched.
            workPtr = if needVecs then qPtr else esMat scr
            epsE = case getScalarTag @a of
              TagFloat -> 1.1920929e-7
              TagDouble -> 2.220446049250313e-16
              TagCFloat -> 1.1920929e-7
              TagCDouble -> 2.220446049250313e-16
            rowLen = case getScalarTag @a of
              TagFloat -> nE
              TagDouble -> nE
              TagCFloat -> 2 * nE
              TagCDouble -> 2 * nE
        if nDim <= 0
          then pure ()
          else
            if nDim == 1
              then case getScalarTag @a of
                TagFloat -> do
                  v <- peekElemOff aPtr 0
                  pokeElemOff wPtr v 0
                  if needVecs then pokeElemOff qPtr 1 0 else pure ()
                TagDouble -> do
                  v <- peekElemOff aPtr 0
                  pokeElemOff wPtr v 0
                  if needVecs then pokeElemOff qPtr 1 0 else pure ()
                TagCFloat -> do
                  (vr, _) <- peekC (fromVoidPtr (toVoidPtr aPtr) :: e (Ptr Float)) 0
                  pokeElemOff wPtr vr 0
                  if needVecs then pokeC (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Float)) (1, 0) 0 else pure ()
                TagCDouble -> do
                  (vr, _) <- peekC (fromVoidPtr (toVoidPtr aPtr) :: e (Ptr Double)) 0
                  pokeElemOff wPtr vr 0
                  if needVecs then pokeC (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Double)) (1, 0) 0 else pure ()
              else do
                -- Copy A into workPtr (clamping diagonal imag part to 0 for complex)
                copyMatrixFlat (nE * nE) aPtr workPtr
                -- Stage 1: Blocked Householder tridiagonalization
                ( case getScalarTag @a of
                    TagFloat -> tridiagReal ops nDim workPtr wPtr scr
                    TagDouble -> tridiagReal ops nDim workPtr wPtr scr
                    TagCFloat -> tridiagComplex ops nDim workPtr wPtr scr
                    TagCDouble -> tridiagComplex ops nDim workPtr wPtr scr
                  ) ::
                    m ()
                -- Stage 2: Form Q_1^H via blocked ORGTR/UNGTR
                if needVecs
                  then formQHFromReflectors ops nDim workPtr scr
                  else pure ()
                -- Stage 3: Real Wilkinson-shift implicit QR (STEQR)
                let qhR = fromVoidPtr (toVoidPtr (esMat scr)) :: e (Ptr r)
                steqrCore epsE nDim needVecs rowLen applyGivens wPtr (esE scr) qhR
                -- Stage 4: Ascending sort + tiled conjugate transpose Q^H -> Q
                sortAndFinishEigh ops nDim needVecs wPtr (esMat scr) qPtr

-- | Portable blocked CPU symmetric \/ Hermitian eigensolver ('SYEV' \/ 'HEEV').
lowerSymEighCPUGeneric ::
  forall a r m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Int ->
  Bool -> -- needVecs
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr r) -> -- w out
  e (Ptr a) -> -- Q out (ignored if not needVecs)
  m ()
lowerSymEighCPUGeneric = eighDriver genericLevel3Ops applyGivensRowsGeneric

-- | SIMD + Argobots BLIS-blocked CPU symmetric \/ Hermitian eigensolver
-- ('SYEV' \/ 'HEEV') with SIMD-vectorized Givens row rotations.
lowerSymEighCPUSIMD ::
  forall a r m e.
  (CmdParSIMDWorker m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Floating (e r), ExpOrd e r, ExpEq e r) =>
  CPULowerCtx ->
  Int ->
  Bool -> -- needVecs
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr r) -> -- w out
  e (Ptr a) -> -- Q out (ignored if not needVecs)
  m ()
lowerSymEighCPUSIMD ctx nDim needVecs extraBuf aPtr wPtr qPtr =
  let ops = simdLevel3Ops ctx
      vw = l3VwHint ops
      applyGivens :: e Int64 -> e r -> e r -> e (Ptr r) -> e (Ptr r) -> m ()
      applyGivens =
        case getScalarTag @a of
          TagFloat ->
            if vw >= 16
              then applyGivensRowsSIMD (Proxy @16)
              else
                if vw >= 8
                  then applyGivensRowsSIMD (Proxy @8)
                  else applyGivensRowsSIMD (Proxy @4)
          TagDouble ->
            if vw >= 8
              then applyGivensRowsSIMD (Proxy @8)
              else
                if vw >= 4
                  then applyGivensRowsSIMD (Proxy @4)
                  else applyGivensRowsSIMD (Proxy @2)
          TagCFloat ->
            if vw >= 16
              then applyGivensRowsSIMD (Proxy @16)
              else
                if vw >= 8
                  then applyGivensRowsSIMD (Proxy @8)
                  else applyGivensRowsSIMD (Proxy @4)
          TagCDouble ->
            if vw >= 8
              then applyGivensRowsSIMD (Proxy @8)
              else
                if vw >= 4
                  then applyGivensRowsSIMD (Proxy @4)
                  else applyGivensRowsSIMD (Proxy @2)
   in eighDriver ops applyGivens nDim needVecs extraBuf aPtr wPtr qPtr
