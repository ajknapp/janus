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

-- | Polymorphic 'CmdCUDA' dense linear algebra kernels supporting @Float@,
-- @Double@, @Complex Float@, and @Complex Double@ across native GPU
-- ('JanusCUDAMCSE'), CPU CUDA simulator ('CUDAIOM'), and systematic
-- concurrency verification ('CUDADejaFuM').
--
-- Complex arithmetic is lowered exclusively through native @Ptr Float@ /
-- @Ptr Double@ interleaved @[re, im]@ memory views so generated CUDA C++
-- requires no @<complex.h>@ or C11 @_Complex@ types and produces bit-compatible
-- semantics across all CPU and GPU backends.
module Janus.Tensor.Lower.CUDA.Linalg
  ( -- * Launch Config Helpers
    cudaTrsmLaunch,
    cudaCholeskyLaunch,
    cudaCholeskySolveLaunch,
    cudaInvQuadFormLaunch,
    cudaInvBilinearFormLaunch,
    cudaInvQuadFormMatLaunch,
    cudaTraceInvQuadFormLaunch,
    cudaLogdetSPDLaunch,
    cudaLogdetAndInvQuadFormLaunch,
    cudaLULaunch,
    cudaSolveLinearLaunch,
    cudaSymEighLaunch,

    -- * Polymorphic CmdCUDA Kernels
    cudaTrsmKernel,
    cudaCholeskyKernel,
    cudaCholeskySolveKernel,
    cudaInvQuadFormKernel,
    cudaInvBilinearFormKernel,
    cudaInvQuadFormMatKernel,
    cudaTraceInvQuadFormKernel,
    cudaLogdetSPDKernel,
    cudaLogdetAndInvQuadFormKernel,
    cudaLUKernel,
    cudaSolveLinearKernel,
    cudaSymEighKernel,
  )
where

import Control.Monad.Reader (ask)
import Data.Complex (Complex)
import Data.Int (Int64)
import Data.Typeable ((:~:) (Refl), eqT)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable (sizeOf))
import Janus.Backend.C.CUDA (CUDAThreadInfo (..), CmdCUDA, CmdSync (..))
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..))
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.Algebra (RealPart, TensorScalar)
import Janus.Tensor.Lower.CPU.BLIS (TriDiag (..), TriSide (..), TriTrans (..), TriUplo (..))
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. Launch Configurations & Scalar Helpers
--------------------------------------------------------------------------------

mkCoopLaunch :: Int -> CUlaunchConfig
mkCoopLaunch workWidth =
  let bX = max 1 (min 32 (max 1 workWidth))
   in CUlaunchConfig
        { _cuLaunchConfigGridDimX = 1,
          _cuLaunchConfigGridDimY = 1,
          _cuLaunchConfigGridDimZ = 1,
          _cuLaunchConfigBlockDimX = fromIntegral bX,
          _cuLaunchConfigBlockDimY = 1,
          _cuLaunchConfigBlockDimZ = 1,
          _cuLaunchConfigSharedMemBytes = 0,
          _cuLaunchConfigStream = CUstream FPtr.nullPtr
        }

cudaTrsmLaunch :: TriSide -> Int -> Int -> CUlaunchConfig
cudaTrsmLaunch SideLeft _m n = mkCoopLaunch n
cudaTrsmLaunch SideRight m _n = mkCoopLaunch m

cudaCholeskyLaunch :: Int -> CUlaunchConfig
cudaCholeskyLaunch = mkCoopLaunch

cudaCholeskySolveLaunch :: Int -> Int -> CUlaunchConfig
cudaCholeskySolveLaunch n k = mkCoopLaunch (max n k)

cudaInvQuadFormLaunch :: Int -> CUlaunchConfig
cudaInvQuadFormLaunch = mkCoopLaunch

cudaInvBilinearFormLaunch :: Int -> CUlaunchConfig
cudaInvBilinearFormLaunch = mkCoopLaunch

cudaInvQuadFormMatLaunch :: Int -> Int -> CUlaunchConfig
cudaInvQuadFormMatLaunch n k = mkCoopLaunch (max n (k * k))

cudaTraceInvQuadFormLaunch :: Int -> Int -> CUlaunchConfig
cudaTraceInvQuadFormLaunch n k = mkCoopLaunch (max n k)

cudaLogdetSPDLaunch :: Int -> CUlaunchConfig
cudaLogdetSPDLaunch = mkCoopLaunch

cudaLogdetAndInvQuadFormLaunch :: Int -> CUlaunchConfig
cudaLogdetAndInvQuadFormLaunch = mkCoopLaunch

cudaLULaunch :: Int -> CUlaunchConfig
cudaLULaunch = mkCoopLaunch

cudaSolveLinearLaunch :: Int -> Int -> CUlaunchConfig
cudaSolveLinearLaunch n k = mkCoopLaunch (max n k)

cudaSymEighLaunch :: Int -> CUlaunchConfig
cudaSymEighLaunch = mkCoopLaunch

align64 :: Int -> Int
align64 x = ((max 0 x + 63) `div` 64) * 64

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
    _ -> error "Janus.Tensor.Lower.CUDA.Linalg: unsupported scalar type"

effLowerTri :: TriUplo -> TriTrans -> Bool
effLowerTri LowerTri NoTrans = True
effLowerTri UpperTri NoTrans = False
effLowerTri LowerTri _ = False
effLowerTri UpperTri _ = True

hypotE :: (Floating (e r), ExpOrd e r, ExpEq e r, ExpCond e, JanusTyped e r) => e r -> e r -> e r
hypotE x y =
  let ax = abs x
      ay = abs y
      hi = ifThenElse (ax `ge` ay) ax ay
      lo = ifThenElse (ax `ge` ay) ay ax
      ratio = ifThenElse (hi `eq` 0) 0 (lo / hi)
   in ifThenElse (hi `eq` 0) 0 (hi * sqrt (1 + ratio * ratio))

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

-- | Strided thread loop: runs @body idx@ for @idx = start + tid, start + tid + bdim, ... < limit@.
forThreadRange ::
  (CmdCUDA m e) =>
  e Int64 -> -- tid
  e Int64 -> -- bdim
  e Int64 -> -- start
  e Int64 -> -- limit (exclusive)
  (e Int64 -> m ()) ->
  m ()
forThreadRange tid bdim start limit body = do
  idxRef <- newRef (start + tid)
  whileM true $ \cont -> do
    idx <- readRef idxRef
    ifThenElseM_
      (idx `ge` limit)
      (writeRef cont false)
      ( do
          body idx
          writeRef idxRef (idx + bdim)
      )

--------------------------------------------------------------------------------
-- 2. CUDA Triangular Linear Solve (TRSM / TRSV)
--------------------------------------------------------------------------------

-- | Polymorphic 'CmdCUDA' triangular solve kernel (@op(A) * X = B@ or
-- @X * op(A) = B@). Each thread solves a disjoint set of RHS columns ('SideLeft')
-- or rows ('SideRight') with zero inter-thread write contention.
cudaTrsmKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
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
cudaTrsmKernel side uplo trans diag mDim nDim aPtr bPtr xPtr =
  case getScalarTag @a of
    TagFloat -> cudaTrsmReal @Float side uplo trans diag mDim nDim aPtr bPtr xPtr
    TagDouble -> cudaTrsmReal @Double side uplo trans diag mDim nDim aPtr bPtr xPtr
    TagCFloat ->
      cudaTrsmComplex @Float
        side
        uplo
        trans
        diag
        mDim
        nDim
        (fromVoidPtr (toVoidPtr aPtr))
        (fromVoidPtr (toVoidPtr bPtr))
        (fromVoidPtr (toVoidPtr xPtr))
    TagCDouble ->
      cudaTrsmComplex @Double
        side
        uplo
        trans
        diag
        mDim
        nDim
        (fromVoidPtr (toVoidPtr aPtr))
        (fromVoidPtr (toVoidPtr bPtr))
        (fromVoidPtr (toVoidPtr xPtr))

cudaTrsmReal ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Int ->
  Int ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr r) ->
  m ()
cudaTrsmReal side uplo trans diag mDim nDim aPtr bPtr xPtr =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          mE = fromIntegral mDim :: e Int64
          nE = fromIntegral nDim :: e Int64
          lda = case side of SideLeft -> mE; SideRight -> nE
          isLower = effLowerTri uplo trans
          readOpA r c = case trans of
            NoTrans -> peekElemOff aPtr (r * lda + c)
            _ -> peekElemOff aPtr (c * lda + r)
      whenM_ ((mE `gt` 0) `land` (nE `gt` 0)) $
        case side of
          SideLeft ->
            forThreadRange tid bdim 0 nE $ \j -> do
              rangeM 0 mE $ \i -> do
                v <- peekElemOff bPtr (i * nE + j)
                pokeElemOff xPtr v (i * nE + j)
              if isLower
                then rangeM 0 mE $ \i -> do
                  acc <- newRef =<< peekElemOff xPtr (i * nE + j)
                  rangeM 0 i $ \k -> do
                    aik <- readOpA i k
                    xkj <- peekElemOff xPtr (k * nE + j)
                    cur <- readRef acc
                    writeRef acc (cur - aik * xkj)
                  val <- readRef acc
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA i i
                      pure (ifThenElse (d `eq` 0) 0 (val / d))
                  pokeElemOff xPtr res (i * nE + j)
                else rangeM 0 mE $ \rev -> do
                  let i = mE - 1 - rev
                  acc <- newRef =<< peekElemOff xPtr (i * nE + j)
                  rangeM (i + 1) mE $ \k -> do
                    aik <- readOpA i k
                    xkj <- peekElemOff xPtr (k * nE + j)
                    cur <- readRef acc
                    writeRef acc (cur - aik * xkj)
                  val <- readRef acc
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA i i
                      pure (ifThenElse (d `eq` 0) 0 (val / d))
                  pokeElemOff xPtr res (i * nE + j)
          SideRight ->
            forThreadRange tid bdim 0 mE $ \i -> do
              rangeM 0 nE $ \j -> do
                v <- peekElemOff bPtr (i * nE + j)
                pokeElemOff xPtr v (i * nE + j)
              if not isLower
                then rangeM 0 nE $ \j -> do
                  acc <- newRef =<< peekElemOff xPtr (i * nE + j)
                  rangeM 0 j $ \k -> do
                    xik <- peekElemOff xPtr (i * nE + k)
                    akj <- readOpA k j
                    cur <- readRef acc
                    writeRef acc (cur - xik * akj)
                  val <- readRef acc
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA j j
                      pure (ifThenElse (d `eq` 0) 0 (val / d))
                  pokeElemOff xPtr res (i * nE + j)
                else rangeM 0 nE $ \rev -> do
                  let j = nE - 1 - rev
                  acc <- newRef =<< peekElemOff xPtr (i * nE + j)
                  rangeM (j + 1) nE $ \k -> do
                    xik <- peekElemOff xPtr (i * nE + k)
                    akj <- readOpA k j
                    cur <- readRef acc
                    writeRef acc (cur - xik * akj)
                  val <- readRef acc
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA j j
                      pure (ifThenElse (d `eq` 0) 0 (val / d))
                  pokeElemOff xPtr res (i * nE + j)

cudaTrsmComplex ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Int ->
  Int ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr r) ->
  m ()
cudaTrsmComplex side uplo trans diag mDim nDim aR bR xR =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          mE = fromIntegral mDim :: e Int64
          nE = fromIntegral nDim :: e Int64
          lda = case side of SideLeft -> mE; SideRight -> nE
          isLower = effLowerTri uplo trans
          readOpA r c = case trans of
            NoTrans -> peekC aR (r * lda + c)
            Trans -> peekC aR (c * lda + r)
            ConjTrans -> cConjE <$> peekC aR (c * lda + r)
      whenM_ ((mE `gt` 0) `land` (nE `gt` 0)) $
        case side of
          SideLeft ->
            forThreadRange tid bdim 0 nE $ \j -> do
              rangeM 0 mE $ \i -> peekC bR (i * nE + j) >>= \v -> pokeC xR v (i * nE + j)
              if isLower
                then rangeM 0 mE $ \i -> do
                  (b0r, b0i) <- peekC xR (i * nE + j)
                  accR <- newRef b0r
                  accI <- newRef b0i
                  rangeM 0 i $ \k -> do
                    aik <- readOpA i k
                    xkj <- peekC xR (k * nE + j)
                    let (pr, pi_) = cMulE aik xkj
                    readRef accR >>= \x -> writeRef accR (x - pr)
                    readRef accI >>= \x -> writeRef accI (x - pi_)
                  val <- (,) <$> readRef accR <*> readRef accI
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA i i
                      pure (cDivE val d)
                  pokeC xR res (i * nE + j)
                else rangeM 0 mE $ \rev -> do
                  let i = mE - 1 - rev
                  (b0r, b0i) <- peekC xR (i * nE + j)
                  accR <- newRef b0r
                  accI <- newRef b0i
                  rangeM (i + 1) mE $ \k -> do
                    aik <- readOpA i k
                    xkj <- peekC xR (k * nE + j)
                    let (pr, pi_) = cMulE aik xkj
                    readRef accR >>= \x -> writeRef accR (x - pr)
                    readRef accI >>= \x -> writeRef accI (x - pi_)
                  val <- (,) <$> readRef accR <*> readRef accI
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA i i
                      pure (cDivE val d)
                  pokeC xR res (i * nE + j)
          SideRight ->
            forThreadRange tid bdim 0 mE $ \i -> do
              rangeM 0 nE $ \j -> peekC bR (i * nE + j) >>= \v -> pokeC xR v (i * nE + j)
              if not isLower
                then rangeM 0 nE $ \j -> do
                  (b0r, b0i) <- peekC xR (i * nE + j)
                  accR <- newRef b0r
                  accI <- newRef b0i
                  rangeM 0 j $ \k -> do
                    xik <- peekC xR (i * nE + k)
                    akj <- readOpA k j
                    let (pr, pi_) = cMulE xik akj
                    readRef accR >>= \x -> writeRef accR (x - pr)
                    readRef accI >>= \x -> writeRef accI (x - pi_)
                  val <- (,) <$> readRef accR <*> readRef accI
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA j j
                      pure (cDivE val d)
                  pokeC xR res (i * nE + j)
                else rangeM 0 nE $ \rev -> do
                  let j = nE - 1 - rev
                  (b0r, b0i) <- peekC xR (i * nE + j)
                  accR <- newRef b0r
                  accI <- newRef b0i
                  rangeM (j + 1) nE $ \k -> do
                    xik <- peekC xR (i * nE + k)
                    akj <- readOpA k j
                    let (pr, pi_) = cMulE xik akj
                    readRef accR >>= \x -> writeRef accR (x - pr)
                    readRef accI >>= \x -> writeRef accI (x - pi_)
                  val <- (,) <$> readRef accR <*> readRef accI
                  res <- case diag of
                    UnitDiag -> pure val
                    NonUnitDiag -> do
                      d <- readOpA j j
                      pure (cDivE val d)
                  pokeC xR res (i * nE + j)

--------------------------------------------------------------------------------
-- 3. CUDA Cholesky Decomposition (POTRF)
--------------------------------------------------------------------------------

cudaCholeskyKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr a) -> -- A
  e (Ptr a) -> -- L or U out
  m ()
cudaCholeskyKernel uplo nDim aPtr outPtr =
  case getScalarTag @a of
    TagFloat -> cudaCholeskyReal @Float uplo nDim aPtr outPtr
    TagDouble -> cudaCholeskyReal @Double uplo nDim aPtr outPtr
    TagCFloat -> cudaCholeskyComplex @Float uplo nDim (fromVoidPtr (toVoidPtr aPtr)) (fromVoidPtr (toVoidPtr outPtr))
    TagCDouble -> cudaCholeskyComplex @Double uplo nDim (fromVoidPtr (toVoidPtr aPtr)) (fromVoidPtr (toVoidPtr outPtr))

cudaCholeskyReal ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriUplo ->
  Int ->
  e (Ptr r) ->
  e (Ptr r) ->
  m ()
cudaCholeskyReal uplo nDim aPtr outPtr =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
      whenM_ (nE `gt` 0) $ do
        forThreadRange tid bdim 0 (nE * nE) $ \idx -> do
          let r = idx `quotient` nE
              c = idx `remainder` nE
              active = case uplo of LowerTri -> c `le` r; UpperTri -> c `ge` r
          ifThenElseM_
            active
            (peekElemOff aPtr idx >>= \v -> pokeElemOff outPtr v idx)
            (pokeElemOff outPtr 0 idx)
        syncBlock
        case uplo of
          LowerTri ->
            rangeM 0 nE $ \j -> do
              whenM_ (tid `eq` 0) $ do
                acc <- newRef (0 :: e r)
                rangeM 0 j $ \p -> do
                  v <- peekElemOff outPtr (j * nE + p)
                  readRef acc >>= \cur -> writeRef acc (cur + v * v)
                ajj <- peekElemOff outPtr (j * nE + j)
                s <- readRef acc
                let diff = ajj - s
                    diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                pokeElemOff outPtr diag (j * nE + j)
              syncBlock
              diag <- peekElemOff outPtr (j * nE + j)
              let invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
              forThreadRange tid bdim (j + 1) nE $ \i -> do
                acc <- newRef (0 :: e r)
                rangeM 0 j $ \p -> do
                  vip <- peekElemOff outPtr (i * nE + p)
                  vjp <- peekElemOff outPtr (j * nE + p)
                  readRef acc >>= \cur -> writeRef acc (cur + vip * vjp)
                aij <- peekElemOff outPtr (i * nE + j)
                s <- readRef acc
                pokeElemOff outPtr ((aij - s) * invDiag) (i * nE + j)
              syncBlock
          UpperTri ->
            rangeM 0 nE $ \i -> do
              whenM_ (tid `eq` 0) $ do
                acc <- newRef (0 :: e r)
                rangeM 0 i $ \p -> do
                  v <- peekElemOff outPtr (p * nE + i)
                  readRef acc >>= \cur -> writeRef acc (cur + v * v)
                aii <- peekElemOff outPtr (i * nE + i)
                s <- readRef acc
                let diff = aii - s
                    diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                pokeElemOff outPtr diag (i * nE + i)
              syncBlock
              diag <- peekElemOff outPtr (i * nE + i)
              let invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
              forThreadRange tid bdim (i + 1) nE $ \j -> do
                acc <- newRef (0 :: e r)
                rangeM 0 i $ \p -> do
                  vpi <- peekElemOff outPtr (p * nE + i)
                  vpj <- peekElemOff outPtr (p * nE + j)
                  readRef acc >>= \cur -> writeRef acc (cur + vpi * vpj)
                aij <- peekElemOff outPtr (i * nE + j)
                s <- readRef acc
                pokeElemOff outPtr ((aij - s) * invDiag) (i * nE + j)
              syncBlock

cudaCholeskyComplex ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  TriUplo ->
  Int ->
  e (Ptr r) ->
  e (Ptr r) ->
  m ()
cudaCholeskyComplex uplo nDim aR outR =
  withJanusType @r @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
      whenM_ (nE `gt` 0) $ do
        forThreadRange tid bdim 0 (nE * nE) $ \idx -> do
          let r = idx `quotient` nE
              c = idx `remainder` nE
              active = case uplo of LowerTri -> c `le` r; UpperTri -> c `ge` r
          ifThenElseM_
            active
            ( do
                (vr, vi) <- peekC aR idx
                pokeC outR (vr, ifThenElse (r `eq` c) 0 vi) idx
            )
            (pokeC outR (0, 0) idx)
        syncBlock
        case uplo of
          LowerTri ->
            rangeM 0 nE $ \j -> do
              whenM_ (tid `eq` 0) $ do
                acc <- newRef (0 :: e r)
                rangeM 0 j $ \p -> do
                  (vr, vi) <- peekC outR (j * nE + p)
                  readRef acc >>= \cur -> writeRef acc (cur + vr * vr + vi * vi)
                (ajjr, _) <- peekC outR (j * nE + j)
                s <- readRef acc
                let diff = ajjr - s
                    diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                pokeC outR (diag, 0) (j * nE + j)
              syncBlock
              (diag, _) <- peekC outR (j * nE + j)
              let invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
              forThreadRange tid bdim (j + 1) nE $ \i -> do
                accR <- newRef (0 :: e r)
                accI <- newRef (0 :: e r)
                rangeM 0 j $ \p -> do
                  vip <- peekC outR (i * nE + p)
                  vjp <- peekC outR (j * nE + p)
                  let (pr, pi_) = cMulConjE vip vjp
                  readRef accR >>= \x -> writeRef accR (x + pr)
                  readRef accI >>= \x -> writeRef accI (x + pi_)
                (aijr, aiji) <- peekC outR (i * nE + j)
                sr <- readRef accR
                si <- readRef accI
                pokeC outR ((aijr - sr) * invDiag, (aiji - si) * invDiag) (i * nE + j)
              syncBlock
          UpperTri ->
            rangeM 0 nE $ \i -> do
              whenM_ (tid `eq` 0) $ do
                acc <- newRef (0 :: e r)
                rangeM 0 i $ \p -> do
                  (vr, vi) <- peekC outR (p * nE + i)
                  readRef acc >>= \cur -> writeRef acc (cur + vr * vr + vi * vi)
                (aiir, _) <- peekC outR (i * nE + i)
                s <- readRef acc
                let diff = aiir - s
                    diag = ifThenElse (diff `gt` 0) (sqrt diff) 0
                pokeC outR (diag, 0) (i * nE + i)
              syncBlock
              (diag, _) <- peekC outR (i * nE + i)
              let invDiag = ifThenElse (diag `gt` 0) (1 / diag) 0
              forThreadRange tid bdim (i + 1) nE $ \j -> do
                accR <- newRef (0 :: e r)
                accI <- newRef (0 :: e r)
                rangeM 0 i $ \p -> do
                  vpi <- peekC outR (p * nE + i)
                  vpj <- peekC outR (p * nE + j)
                  let (pr, pi_) = cConjMulE vpi vpj
                  readRef accR >>= \x -> writeRef accR (x + pr)
                  readRef accI >>= \x -> writeRef accI (x + pi_)
                (aijr, aiji) <- peekC outR (i * nE + j)
                sr <- readRef accR
                si <- readRef accI
                pokeC outR ((aijr - sr) * invDiag, (aiji - si) * invDiag) (i * nE + j)
              syncBlock

--------------------------------------------------------------------------------
-- 3B. CUDA Fused Inverse Quadratic Form (x^H A^{-1} x -> scalar)
--------------------------------------------------------------------------------

-- | Polymorphic 'CmdCUDA' fused inverse quadratic form kernel (@x^H A^{-1} x@).
-- Uses transient @extraBuf@ for Cholesky factor and solved vector @y@, writing
-- only the single scalar output to @outPtr[0]@.
cudaInvQuadFormKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
cudaInvQuadFormKernel uplo nDim extraBuf aPtr xPtr outPtr =
  withJanusType @Int64 @e $ do
    ti <- ask
    let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        nE = fromIntegral nDim :: e Int64
        elemB = sizeOf (undefined :: a)
        n' = max 1 nDim
        facBytes = align64 (n' * n' * elemB)
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
        yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
        trTrans = case uplo of
          LowerTri -> NoTrans
          UpperTri -> ConjTrans
    if nDim <= 0
      then whenM_ (tid `eq` 0) $
        case getScalarTag @a of
          TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
          TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
          TagCFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
          TagCDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
      else do
        cudaCholeskyKernel uplo nDim aPtr facPtr
        syncBlock
        cudaTrsmKernel SideLeft uplo trTrans NonUnitDiag nDim 1 facPtr xPtr yPtr
        syncBlock
        whenM_ (tid `eq` 0) $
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

--------------------------------------------------------------------------------
-- 3C. CUDA Atomic Cholesky Solve (POSV), Matrix/Trace Quadratic Forms & LogDet
--------------------------------------------------------------------------------

cudaSumSqFlat ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  e Int64 ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
cudaSumSqFlat len yPtr outPtr =
  withJanusType @Int64 @e $
    case getScalarTag @a of
      TagFloat -> goReal @Float len yPtr outPtr
      TagDouble -> goReal @Double len yPtr outPtr
      TagCFloat -> goComplex @Float len (fromVoidPtr (toVoidPtr yPtr)) outPtr
      TagCDouble -> goComplex @Double len (fromVoidPtr (toVoidPtr yPtr)) outPtr
  where
    goReal :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goReal nE yP outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          v <- peekElemOff yP i
          cur <- readRef acc
          writeRef acc (cur + v * v)
        s <- readRef acc
        pokeElemOff outP s 0

    goComplex :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e (Ptr r) -> e (Ptr r) -> m ()
    goComplex nE yR outP =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          (vr, vi) <- peekC yR i
          cur <- readRef acc
          writeRef acc (cur + vr * vr + vi * vi)
        s <- readRef acc
        pokeElemOff outP s 0

cudaLogdetFromCholeskyDiag ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  e Int64 ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
cudaLogdetFromCholeskyDiag nE facPtr outPtr =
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

cudaZeroRealPart ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  e (Ptr (RealPart a)) ->
  m ()
cudaZeroRealPart outPtr =
  case getScalarTag @a of
    TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
    TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
    TagCFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
    TagCDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0

cudaCholeskySolveKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr a) -> -- B
  e (Ptr a) -> -- X
  m ()
cudaCholeskySolveKernel uplo nDim kDim extraBuf aPtr bPtr xPtr =
  withJanusType @Int64 @e $ do
    let nE = fromIntegral nDim :: e Int64
        kE = fromIntegral kDim :: e Int64
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
    whenM_ ((nE `gt` 0) `land` (kE `gt` 0)) $ do
      cudaCholeskyKernel uplo nDim aPtr facPtr
      syncBlock
      case uplo of
        LowerTri -> do
          cudaTrsmKernel SideLeft LowerTri NoTrans NonUnitDiag nDim kDim facPtr bPtr xPtr
          syncBlock
          cudaTrsmKernel SideLeft LowerTri ConjTrans NonUnitDiag nDim kDim facPtr xPtr xPtr
          syncBlock
        UpperTri -> do
          cudaTrsmKernel SideLeft UpperTri ConjTrans NonUnitDiag nDim kDim facPtr bPtr xPtr
          syncBlock
          cudaTrsmKernel SideLeft UpperTri NoTrans NonUnitDiag nDim kDim facPtr xPtr xPtr
          syncBlock

cudaInvQuadFormMatKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr a) -> -- Q (k x k)
  m ()
cudaInvQuadFormMatKernel uplo nDim kDim extraBuf aPtr bPtr qPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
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
          then forThreadRange tid bdim 0 (kE * kE) $ \idx ->
            case getScalarTag @a of
              TagFloat -> withJanusType @Float @e $ pokeElemOff qPtr 0 idx
              TagDouble -> withJanusType @Double @e $ pokeElemOff qPtr 0 idx
              TagCFloat -> withJanusType @Float @e $ pokeC (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Float)) (0, 0) idx
              TagCDouble -> withJanusType @Double @e $ pokeC (fromVoidPtr (toVoidPtr qPtr) :: e (Ptr Double)) (0, 0) idx
          else do
            cudaCholeskyKernel uplo nDim aPtr facPtr
            syncBlock
            cudaTrsmKernel SideLeft uplo trTrans NonUnitDiag nDim kDim facPtr bPtr yPtr
            syncBlock
            forThreadRange tid bdim 0 (kE * kE) $ \idx -> do
              let p = idx `quotient` kE
                  q = idx `remainder` kE
              case getScalarTag @a of
                TagFloat -> dotColReal @Float nE kE p q yPtr qPtr idx
                TagDouble -> dotColReal @Double nE kE p q yPtr qPtr idx
                TagCFloat -> dotColComplex @Float nE kE p q (fromVoidPtr (toVoidPtr yPtr)) (fromVoidPtr (toVoidPtr qPtr)) idx
                TagCDouble -> dotColComplex @Double nE kE p q (fromVoidPtr (toVoidPtr yPtr)) (fromVoidPtr (toVoidPtr qPtr)) idx
  where
    dotColReal :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e Int64 -> e Int64 -> e Int64 -> e (Ptr r) -> e (Ptr r) -> e Int64 -> m ()
    dotColReal nE kE p q yP qP idx =
      withJanusType @r @e $ do
        acc <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          yip <- peekElemOff yP (i * kE + p)
          yiq <- peekElemOff yP (i * kE + q)
          cur <- readRef acc
          writeRef acc (cur + yip * yiq)
        s <- readRef acc
        pokeElemOff qP s idx

    dotColComplex :: forall r. (TensorScalar r, Num (e r)) => e Int64 -> e Int64 -> e Int64 -> e Int64 -> e (Ptr r) -> e (Ptr r) -> e Int64 -> m ()
    dotColComplex nE kE p q yR qR idx =
      withJanusType @r @e $ do
        accR <- newRef (0 :: e r)
        accI <- newRef (0 :: e r)
        rangeM 0 nE $ \i -> do
          yip <- peekC yR (i * kE + p)
          yiq <- peekC yR (i * kE + q)
          let (pr, pi_) = cConjMulE yip yiq
          cr <- readRef accR
          ci <- readRef accI
          writeRef accR (cr + pr)
          writeRef accI (ci + pi_)
        sr <- readRef accR
        si <- readRef accI
        pokeC qR (sr, si) idx

cudaTraceInvQuadFormKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
cudaTraceInvQuadFormKernel uplo nDim kDim extraBuf aPtr bPtr outPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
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
        then whenM_ (tid `eq` 0) (cudaZeroRealPart @a outPtr)
        else do
          cudaCholeskyKernel uplo nDim aPtr facPtr
          syncBlock
          cudaTrsmKernel SideLeft uplo trTrans NonUnitDiag nDim kDim facPtr bPtr yPtr
          syncBlock
          whenM_ (tid `eq` 0) (cudaSumSqFlat (nE * kE) yPtr outPtr)

cudaLogdetSPDKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) ->
  e (Ptr (RealPart a)) ->
  m ()
cudaLogdetSPDKernel uplo nDim extraBuf aPtr outPtr =
  withJanusType @Int64 @e $ do
    ti <- ask
    let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        nE = fromIntegral nDim :: e Int64
        facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
    if nDim <= 0
      then whenM_ (tid `eq` 0) (cudaZeroRealPart @a outPtr)
      else do
        cudaCholeskyKernel uplo nDim aPtr facPtr
        syncBlock
        whenM_ (tid `eq` 0) (cudaLogdetFromCholeskyDiag nE facPtr outPtr)

cudaLogdetAndInvQuadFormKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  TriUplo ->
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A
  e (Ptr a) -> -- x
  e (Ptr (RealPart a)) -> -- logdet out
  e (Ptr (RealPart a)) -> -- quad out
  m ()
cudaLogdetAndInvQuadFormKernel uplo nDim extraBuf aPtr xPtr logdetOutPtr quadOutPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
          elemB = sizeOf (undefined :: a)
          n' = max 1 nDim
          facBytes = align64 (n' * n' * elemB)
          facPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
          yPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral facBytes))) :: e (Ptr a)
          trTrans = case uplo of
            LowerTri -> NoTrans
            UpperTri -> ConjTrans
      if nDim <= 0
        then whenM_ (tid `eq` 0) $ do
          cudaZeroRealPart @a logdetOutPtr
          cudaZeroRealPart @a quadOutPtr
        else do
          cudaCholeskyKernel uplo nDim aPtr facPtr
          syncBlock
          cudaTrsmKernel SideLeft uplo trTrans NonUnitDiag nDim 1 facPtr xPtr yPtr
          syncBlock
          whenM_ (tid `eq` 0) $ do
            cudaLogdetFromCholeskyDiag nE facPtr logdetOutPtr
            cudaSumSqFlat nE yPtr quadOutPtr

--------------------------------------------------------------------------------
-- 4. CUDA LU Decomposition with Partial Pivoting (GETRF)
--------------------------------------------------------------------------------

cudaLUKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  e (Ptr Word8) -> -- extraBuf (broadcast pivot slot)
  e (Ptr a) -> -- A
  e (Ptr a) -> -- LU out
  e (Ptr Int64) -> -- perm out
  m ()
cudaLUKernel nDim extraBuf aPtr luPtr permPtr =
  case getScalarTag @a of
    TagFloat -> cudaLUReal @Float nDim extraBuf aPtr luPtr permPtr
    TagDouble -> cudaLUReal @Double nDim extraBuf aPtr luPtr permPtr
    TagCFloat ->
      cudaLUComplex @Float
        nDim
        extraBuf
        (fromVoidPtr (toVoidPtr aPtr))
        (fromVoidPtr (toVoidPtr luPtr))
        permPtr
    TagCDouble ->
      cudaLUComplex @Double
        nDim
        extraBuf
        (fromVoidPtr (toVoidPtr aPtr))
        (fromVoidPtr (toVoidPtr luPtr))
        permPtr

cudaLUReal ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Int ->
  e (Ptr Word8) ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr Int64) ->
  m ()
cudaLUReal nDim extraBuf aPtr luPtr permPtr =
  withJanusType @r @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
          pivSlot = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr Int64)
      whenM_ (nE `gt` 0) $ do
        forThreadRange tid bdim 0 (nE * nE) $ \idx ->
          peekElemOff aPtr idx >>= \v -> pokeElemOff luPtr v idx
        forThreadRange tid bdim 0 nE $ \i ->
          pokeElemOff permPtr i i
        syncBlock
        rangeM 0 nE $ \k -> do
          whenM_ (tid `eq` 0) $ do
            pivRef <- newRef k
            v0 <- peekElemOff luPtr (k * nE + k)
            maxRef <- newRef (abs v0)
            rangeM (k + 1) nE $ \r -> do
              v <- peekElemOff luPtr (r * nE + k)
              let av = abs v
              cm <- readRef maxRef
              whenM_ (av `gt` cm) $ do
                writeRef maxRef av
                writeRef pivRef r
            piv <- readRef pivRef
            pokeElemOff pivSlot piv 0
            whenM_ (piv `ne` k) $ do
              pk <- peekElemOff permPtr k
              pp <- peekElemOff permPtr piv
              pokeElemOff permPtr pp k
              pokeElemOff permPtr pk piv
          syncBlock
          piv <- peekElemOff pivSlot 0
          whenM_ (piv `ne` k) $
            forThreadRange tid bdim 0 nE $ \c -> do
              v1 <- peekElemOff luPtr (k * nE + c)
              v2 <- peekElemOff luPtr (piv * nE + c)
              pokeElemOff luPtr v2 (k * nE + c)
              pokeElemOff luPtr v1 (piv * nE + c)
          syncBlock
          diag <- peekElemOff luPtr (k * nE + k)
          whenM_ (diag `ne` 0) $ do
            let invDiag = 1 / diag
            forThreadRange tid bdim (k + 1) nE $ \i -> do
              lik0 <- peekElemOff luPtr (i * nE + k)
              let lik = lik0 * invDiag
              pokeElemOff luPtr lik (i * nE + k)
              rangeM (k + 1) nE $ \c -> do
                ukc <- peekElemOff luPtr (k * nE + c)
                aic <- peekElemOff luPtr (i * nE + c)
                pokeElemOff luPtr (aic - lik * ukc) (i * nE + c)
          syncBlock

cudaLUComplex ::
  forall r m e.
  (CmdCUDA m e, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Int ->
  e (Ptr Word8) ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr Int64) ->
  m ()
cudaLUComplex nDim extraBuf aR luR permPtr =
  withJanusType @r @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
          pivSlot = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr Int64)
      whenM_ (nE `gt` 0) $ do
        forThreadRange tid bdim 0 (nE * nE) $ \idx ->
          peekC aR idx >>= \v -> pokeC luR v idx
        forThreadRange tid bdim 0 nE $ \i ->
          pokeElemOff permPtr i i
        syncBlock
        rangeM 0 nE $ \k -> do
          whenM_ (tid `eq` 0) $ do
            pivRef <- newRef k
            (f0r, f0i) <- peekC luR (k * nE + k)
            maxRef <- newRef (abs f0r + abs f0i)
            rangeM (k + 1) nE $ \r -> do
              (vr, vi) <- peekC luR (r * nE + k)
              let av = abs vr + abs vi
              cm <- readRef maxRef
              whenM_ (av `gt` cm) $ do
                writeRef maxRef av
                writeRef pivRef r
            piv <- readRef pivRef
            pokeElemOff pivSlot piv 0
            whenM_ (piv `ne` k) $ do
              pk <- peekElemOff permPtr k
              pp <- peekElemOff permPtr piv
              pokeElemOff permPtr pp k
              pokeElemOff permPtr pk piv
          syncBlock
          piv <- peekElemOff pivSlot 0
          whenM_ (piv `ne` k) $
            forThreadRange tid bdim 0 nE $ \c -> do
              v1 <- peekC luR (k * nE + c)
              v2 <- peekC luR (piv * nE + c)
              pokeC luR v2 (k * nE + c)
              pokeC luR v1 (piv * nE + c)
          syncBlock
          diag@(dr, di) <- peekC luR (k * nE + k)
          whenM_ ((abs dr + abs di) `gt` 0) $
            forThreadRange tid bdim (k + 1) nE $ \i -> do
              lik0 <- peekC luR (i * nE + k)
              let lik = cDivE lik0 diag
              pokeC luR lik (i * nE + k)
              rangeM (k + 1) nE $ \c -> do
                ukc <- peekC luR (k * nE + c)
                aic <- peekC luR (i * nE + c)
                pokeC luR (cSubE aic (cMulE lik ukc)) (i * nE + c)
          syncBlock

--------------------------------------------------------------------------------
-- 4B. CUDA Atomic General Linear Solve (GESV) & Inverse Bilinear Form
--------------------------------------------------------------------------------

cudaSolveLinearKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int -> -- n
  Int -> -- k
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- B (n x k)
  e (Ptr a) -> -- X (n x k)
  m ()
cudaSolveLinearKernel nDim kDim extraBuf aPtr bPtr xPtr =
  withJanusType @a @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $ do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
            nE = fromIntegral nDim :: e Int64
            kE = fromIntegral kDim :: e Int64
            elemB = sizeOf (undefined :: a)
            n' = max 1 nDim
            luBytes = align64 (n' * n' * elemB)
            permBytes = align64 (n' * sizeOf (undefined :: Int64))
            luPtr = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr a)
            permPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral luBytes))) :: e (Ptr Int64)
            luWork = ptrIndex extraBuf (fromIntegral (luBytes + permBytes))
        whenM_ ((nE `gt` 0) `land` (kE `gt` 0)) $ do
          cudaLUKernel nDim luWork aPtr luPtr permPtr
          syncBlock
          forThreadRange tid bdim 0 (nE * kE) $ \idx -> do
            let r = idx `quotient` kE
                c = idx `remainder` kE
            pr <- peekElemOff permPtr r
            case getScalarTag @a of
              TagFloat -> withJanusType @Float @e $ peekElemOff bPtr (pr * kE + c) >>= \v -> pokeElemOff xPtr v idx
              TagDouble -> withJanusType @Double @e $ peekElemOff bPtr (pr * kE + c) >>= \v -> pokeElemOff xPtr v idx
              TagCFloat -> withJanusType @Float @e $ peekC (fromVoidPtr (toVoidPtr bPtr) :: e (Ptr Float)) (pr * kE + c) >>= \v -> pokeC (fromVoidPtr (toVoidPtr xPtr) :: e (Ptr Float)) v idx
              TagCDouble -> withJanusType @Double @e $ peekC (fromVoidPtr (toVoidPtr bPtr) :: e (Ptr Double)) (pr * kE + c) >>= \v -> pokeC (fromVoidPtr (toVoidPtr xPtr) :: e (Ptr Double)) v idx
          syncBlock
          cudaTrsmKernel SideLeft LowerTri NoTrans UnitDiag nDim kDim luPtr xPtr xPtr
          syncBlock
          cudaTrsmKernel SideLeft UpperTri NoTrans NonUnitDiag nDim kDim luPtr xPtr xPtr
          syncBlock

cudaInvBilinearFormKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  e (Ptr Word8) ->
  e (Ptr a) -> -- A (n x n)
  e (Ptr a) -> -- x (n)
  e (Ptr a) -> -- y (n)
  e (Ptr a) -> -- out (1)
  m ()
cudaInvBilinearFormKernel nDim extraBuf aPtr xPtr yPtr outPtr =
  withJanusType @Word8 @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
          nE = fromIntegral nDim :: e Int64
          elemB = sizeOf (undefined :: a)
          n' = max 1 nDim
          luBytes = align64 (n' * n' * elemB)
          permBytes = align64 (n' * sizeOf (undefined :: Int64))
          luWorkBytes = align64 (max 64 nDim * sizeOf (undefined :: Int64)) + 64
          solveBytes = luBytes + permBytes + luWorkBytes
          vPtr = fromVoidPtr (toVoidPtr (ptrIndex extraBuf (fromIntegral solveBytes))) :: e (Ptr a)
      if nDim <= 0
        then whenM_ (tid `eq` 0) $
          case getScalarTag @a of
            TagFloat -> withJanusType @Float @e $ pokeElemOff outPtr 0 0
            TagDouble -> withJanusType @Double @e $ pokeElemOff outPtr 0 0
            TagCFloat -> withJanusType @Float @e $ pokeC (fromVoidPtr (toVoidPtr outPtr) :: e (Ptr Float)) (0, 0) 0
            TagCDouble -> withJanusType @Double @e $ pokeC (fromVoidPtr (toVoidPtr outPtr) :: e (Ptr Double)) (0, 0) 0
        else do
          cudaSolveLinearKernel nDim 1 extraBuf aPtr yPtr vPtr
          syncBlock
          whenM_ (tid `eq` 0) $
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

--------------------------------------------------------------------------------
-- 5. CUDA Symmetric / Hermitian Eigensolver (SYEV / HEEV)
--------------------------------------------------------------------------------

data CUDAEighScratch e r = CUDAEighScratch
  { cesE :: !(e (Ptr r)),
    cesTauR :: !(e (Ptr r)), -- 1 real per elem (real) or 2 reals per elem (complex)
    cesVVecR :: !(e (Ptr r)),
    cesPVecR :: !(e (Ptr r)),
    cesBcastR :: !(e (Ptr r)),
    cesMatR :: !(e (Ptr r))
  }

carveCUDAEighScratch ::
  forall a r e.
  (ExpPtr e Word8, ExpPtrCast e, Num (e Int64), JanusTyped e Word8, JanusTyped e r, Storable a, Storable r) =>
  Int ->
  e (Ptr Word8) ->
  CUDAEighScratch e r
carveCUDAEighScratch n base =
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
      at o = fromVoidPtr (toVoidPtr (ptrIndex base (fromIntegral o))) :: e (Ptr r)
   in CUDAEighScratch
        { cesE = at off0,
          cesTauR = at off1,
          cesVVecR = at off2,
          cesPVecR = at off3,
          cesBcastR = at off4,
          cesMatR = at off5
        }

-- | Polymorphic 'CmdCUDA' symmetric \/ Hermitian eigensolver ('SYEV' \/ 'HEEV').
cudaSymEighKernel ::
  forall a r m e.
  (CmdCUDA m e, TensorScalar a, TensorScalar r, r ~ RealPart a, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Int ->
  Bool -> -- needVecs
  e (Ptr Word8) -> -- extraBuf
  e (Ptr a) -> -- A
  e (Ptr r) -> -- w out
  e (Ptr a) -> -- Q out (ignored if not needVecs)
  m ()
cudaSymEighKernel nDim needVecs extraBuf aPtr wPtr qPtr =
  case getScalarTag @a of
    TagFloat ->
      cudaSymEighCore @Float @Float False 1.1920929e-7 nDim needVecs extraBuf aPtr wPtr qPtr
    TagDouble ->
      cudaSymEighCore @Double @Double False 2.220446049250313e-16 nDim needVecs extraBuf aPtr wPtr qPtr
    TagCFloat ->
      cudaSymEighCore @(Complex Float) @Float
        True
        1.1920929e-7
        nDim
        needVecs
        extraBuf
        (fromVoidPtr (toVoidPtr aPtr))
        wPtr
        (fromVoidPtr (toVoidPtr qPtr))
    TagCDouble ->
      cudaSymEighCore @(Complex Double) @Double
        True
        2.220446049250313e-16
        nDim
        needVecs
        extraBuf
        (fromVoidPtr (toVoidPtr aPtr))
        wPtr
        (fromVoidPtr (toVoidPtr qPtr))

cudaSymEighCore ::
  forall a r m e.
  (CmdCUDA m e, TensorScalar a, TensorScalar r, Floating (e r), ExpOrd e r, ExpEq e r) =>
  Bool -> -- isComplex
  e r -> -- eps
  Int ->
  Bool -> -- needVecs
  e (Ptr Word8) ->
  e (Ptr r) -> -- aR
  e (Ptr r) -> -- wPtr
  e (Ptr r) -> -- qR
  m ()
cudaSymEighCore isComplex epsE nDim needVecs extraBuf aR wPtr qR =
  withJanusType @r @e $
    withJanusType @Word8 @e $
      withJanusType @Int64 @e $
        withJanusType @Bool @e $ do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            bdim = toIntegral (_cudaThreadInfoBlockDimX ti) :: e Int64
            nE = fromIntegral nDim :: e Int64
            scr = carveCUDAEighScratch @a @r nDim extraBuf
            ePtr = cesE scr
            tauR = cesTauR scr
            vR = cesVVecR scr
            pR = cesPVecR scr
            bcastR = cesBcastR scr
            qhR = cesMatR scr
            workR = if needVecs then qR else qhR
            rowLen = if isComplex then 2 * nE else nE
            totalReal = nE * rowLen
            maxAbs2 x y = let ax = abs x; ay = abs y in ifThenElse (ax `ge` ay) ax ay
        if nDim <= 0
          then pure ()
          else
            if nDim == 1
              then whenM_ (tid `eq` 0) $ do
                v0 <- peekElemOff aR 0
                pokeElemOff wPtr v0 0
                if needVecs
                  then
                    if isComplex
                      then pokeC qR (1, 0) 0
                      else pokeElemOff qR 1 0
                  else pure ()
              else do
                -- Copy A into workR
                forThreadRange tid bdim 0 totalReal $ \idx ->
                  peekElemOff aR idx >>= \v -> pokeElemOff workR v idx
                syncBlock
                -- Stage 1: Cooperative Householder tridiagonalization
                rangeM 0 (nE - 1) $ \k -> do
                  let subLen = nE - k - 1
                  whenM_ (tid `eq` 0) $ do
                    if not isComplex
                      then do
                        dk <- peekElemOff workR (k * nE + k)
                        pokeElemOff wPtr dk k
                        alpha <- peekElemOff workR ((k + 1) * nE + k)
                        maxRef <- newRef (abs alpha)
                        rangeM 1 subLen $ \i -> do
                          v <- peekElemOff workR ((k + 1 + i) * nE + k)
                          let av = abs v
                          cm <- readRef maxRef
                          whenM_ (av `gt` cm) (writeRef maxRef av)
                        maxA <- readRef maxRef
                        betaRef <- newRef alpha
                        tauRef <- newRef (0 :: e r)
                        whenM_ (maxA `gt` 0) $ do
                          ssq <- newRef (0 :: e r)
                          rangeM 1 subLen $ \i -> do
                            v <- peekElemOff workR ((k + 1 + i) * nE + k)
                            let s = v / maxA
                            readRef ssq >>= \c -> writeRef ssq (c + s * s)
                          tSq <- readRef ssq
                          whenM_ (tSq `gt` 0) $ do
                            let aS = alpha / maxA
                                xnorm = maxA * sqrt (aS * aS + tSq)
                                beta = ifThenElse (alpha `ge` 0) (negate xnorm) xnorm
                                tau = (beta - alpha) / beta
                                denom = alpha - beta
                                invD = ifThenElse (denom `eq` 0) 0 (1 / denom)
                            writeRef betaRef beta
                            writeRef tauRef tau
                            rangeM 1 subLen $ \i -> do
                              v <- peekElemOff workR ((k + 1 + i) * nE + k)
                              pokeElemOff workR (v * invD) ((k + 1 + i) * nE + k)
                        beta <- readRef betaRef
                        tau <- readRef tauRef
                        pokeElemOff ePtr beta k
                        pokeElemOff tauR tau k
                        pokeElemOff bcastR tau 0
                        pokeElemOff vR 1 0
                        rangeM 1 subLen $ \i -> do
                          v <- peekElemOff workR ((k + 1 + i) * nE + k)
                          pokeElemOff vR v i
                      else do
                        (dkr, _) <- peekC workR (k * nE + k)
                        pokeElemOff wPtr dkr k
                        (ar, ai) <- peekC workR ((k + 1) * nE + k)
                        maxRef <- newRef (maxAbs2 ar ai)
                        rangeM 1 subLen $ \i -> do
                          (vr, vi) <- peekC workR ((k + 1 + i) * nE + k)
                          let av = maxAbs2 vr vi
                          cm <- readRef maxRef
                          whenM_ (av `gt` cm) (writeRef maxRef av)
                        maxA <- readRef maxRef
                        betaRef <- newRef ar
                        trRef <- newRef (0 :: e r)
                        tiRef <- newRef (0 :: e r)
                        whenM_ (maxA `gt` 0) $ do
                          ssq <- newRef (0 :: e r)
                          rangeM 1 subLen $ \i -> do
                            (vr, vi) <- peekC workR ((k + 1 + i) * nE + k)
                            let sr = vr / maxA
                                si = vi / maxA
                            readRef ssq >>= \c -> writeRef ssq (c + sr * sr + si * si)
                          tSq <- readRef ssq
                          whenM_ ((tSq `gt` 0) `lor` (ai `ne` 0)) $ do
                            let arS = ar / maxA
                                aiS = ai / maxA
                                xnorm = maxA * sqrt (arS * arS + aiS * aiS + tSq)
                                beta = ifThenElse (ar `ge` 0) (negate xnorm) xnorm
                                tr = (beta - ar) / beta
                                ti_ = negate ai / beta
                                denom = (ar - beta, ai)
                            writeRef betaRef beta
                            writeRef trRef tr
                            writeRef tiRef ti_
                            rangeM 1 subLen $ \i -> do
                              v <- peekC workR ((k + 1 + i) * nE + k)
                              pokeC workR (cDivE v denom) ((k + 1 + i) * nE + k)
                        beta <- readRef betaRef
                        tr <- readRef trRef
                        ti_ <- readRef tiRef
                        pokeElemOff ePtr beta k
                        pokeC tauR (tr, ti_) k
                        pokeC bcastR (tr, ti_) 0
                        pokeC vR (1, 0) 0
                        rangeM 1 subLen $ \i -> do
                          v <- peekC workR ((k + 1 + i) * nE + k)
                          pokeC vR v i
                  syncBlock
                  if not isComplex
                    then do
                      tauK <- peekElemOff bcastR 0
                      whenM_ (tauK `ne` 0) $ do
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          acc <- newRef (0 :: e r)
                          rangeM 0 subLen $ \c -> do
                            vc <- peekElemOff vR c
                            let rIdx = ifThenElse (i `ge` c) (k + 1 + i) (k + 1 + c)
                                cIdx = ifThenElse (i `ge` c) (k + 1 + c) (k + 1 + i)
                            aic <- peekElemOff workR (rIdx * nE + cIdx)
                            readRef acc >>= \cur -> writeRef acc (cur + aic * vc)
                          s <- readRef acc
                          pokeElemOff pR (tauK * s) i
                        syncBlock
                        whenM_ (tid `eq` 0) $ do
                          vp <- newRef (0 :: e r)
                          rangeM 0 subLen $ \i -> do
                            vi <- peekElemOff vR i
                            pi_ <- peekElemOff pR i
                            readRef vp >>= \cur -> writeRef vp (cur + vi * pi_)
                          vDotP <- readRef vp
                          pokeElemOff bcastR (0.5 * tauK * vDotP) 1
                        syncBlock
                        alphaW <- peekElemOff bcastR 1
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          pi_ <- peekElemOff pR i
                          vi <- peekElemOff vR i
                          pokeElemOff pR (pi_ - alphaW * vi) i
                        syncBlock
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          vi <- peekElemOff vR i
                          wi <- peekElemOff pR i
                          let rowOff = (k + 1 + i) * nE
                          rangeM 0 (i + 1) $ \c -> do
                            vc <- peekElemOff vR c
                            wc <- peekElemOff pR c
                            old <- peekElemOff workR (rowOff + (k + 1 + c))
                            pokeElemOff workR (old - vi * wc - wi * vc) (rowOff + (k + 1 + c))
                        syncBlock
                    else do
                      tauK@(tr, ti_) <- peekC bcastR 0
                      whenM_ ((tr `ne` 0) `lor` (ti_ `ne` 0)) $ do
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          accR <- newRef (0 :: e r)
                          accI <- newRef (0 :: e r)
                          rangeM 0 subLen $ \c -> do
                            vc <- peekC vR c
                            let rIdx = ifThenElse (i `ge` c) (k + 1 + i) (k + 1 + c)
                                cIdx = ifThenElse (i `ge` c) (k + 1 + c) (k + 1 + i)
                            (rawR, rawI) <- peekC workR (rIdx * nE + cIdx)
                            let aicI = ifThenElse (i `eq` c) 0 (ifThenElse (i `gt` c) rawI (negate rawI))
                                (pr, pi_) = cMulE (rawR, aicI) vc
                            readRef accR >>= \x -> writeRef accR (x + pr)
                            readRef accI >>= \x -> writeRef accI (x + pi_)
                          sr <- readRef accR
                          si <- readRef accI
                          pokeC pR (cMulE tauK (sr, si)) i
                        syncBlock
                        whenM_ (tid `eq` 0) $ do
                          vpR <- newRef (0 :: e r)
                          vpI <- newRef (0 :: e r)
                          rangeM 0 subLen $ \i -> do
                            vi <- peekC vR i
                            pi_ <- peekC pR i
                            let (dr, di) = cConjMulE vi pi_
                            readRef vpR >>= \x -> writeRef vpR (x + dr)
                            readRef vpI >>= \x -> writeRef vpI (x + di)
                          vp <- (,) <$> readRef vpR <*> readRef vpI
                          let alphaW = cMulE (0.5 * tr, negate (0.5 * ti_)) vp
                          pokeC bcastR alphaW 1
                        syncBlock
                        alphaW <- peekC bcastR 1
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          pi_ <- peekC pR i
                          vi <- peekC vR i
                          pokeC pR (cSubE pi_ (cMulE alphaW vi)) i
                        syncBlock
                        forThreadRange tid bdim 0 subLen $ \i -> do
                          vi <- peekC vR i
                          wi <- peekC pR i
                          let rowOff = (k + 1 + i) * nE
                          rangeM 0 (i + 1) $ \c -> do
                            vc <- peekC vR c
                            wc <- peekC pR c
                            (oldR, oldI) <- peekC workR (rowOff + (k + 1 + c))
                            let (dr, di) = cAddE (cMulConjE vi wc) (cMulConjE wi vc)
                            pokeC workR (oldR - dr, ifThenElse (i `eq` c) 0 (oldI - di)) (rowOff + (k + 1 + c))
                        syncBlock
                whenM_ (tid `eq` 0) $ do
                  if not isComplex
                    then peekElemOff workR ((nE - 1) * nE + (nE - 1)) >>= \v -> pokeElemOff wPtr v (nE - 1)
                    else peekC workR ((nE - 1) * nE + (nE - 1)) >>= \(vr, _) -> pokeElemOff wPtr vr (nE - 1)
                syncBlock

                -- Stage 2: Build Q_1^H into qhR if needVecs
                if needVecs
                  then do
                    forThreadRange tid bdim 0 (nE * nE) $ \idx -> do
                      let r = idx `quotient` nE
                          c = idx `remainder` nE
                          oneOrZero = ifThenElse (r `eq` c) 1 0
                      if not isComplex
                        then pokeElemOff qhR oneOrZero idx
                        else pokeC qhR (oneOrZero, 0) idx
                    syncBlock
                    rangeM 0 (nE - 1) $ \rev -> do
                      let k = (nE - 2) - rev
                          subLen = nE - k - 1
                      whenM_ (tid `eq` 0) $
                        if not isComplex
                          then do
                            tauK <- peekElemOff tauR k
                            pokeElemOff bcastR tauK 0
                            pokeElemOff vR 1 0
                            rangeM 1 subLen $ \i ->
                              peekElemOff workR ((k + 1 + i) * nE + k) >>= \v -> pokeElemOff vR v i
                          else do
                            tauK <- peekC tauR k
                            pokeC bcastR tauK 0
                            pokeC vR (1, 0) 0
                            rangeM 1 subLen $ \i ->
                              peekC workR ((k + 1 + i) * nE + k) >>= \v -> pokeC vR v i
                      syncBlock
                      if not isComplex
                        then do
                          tauK <- peekElemOff bcastR 0
                          whenM_ (tauK `ne` 0) $
                            forThreadRange tid bdim (k + 1) nE $ \r -> do
                              acc <- newRef (0 :: e r)
                              rangeM 0 subLen $ \c -> do
                                qrc <- peekElemOff qhR (r * nE + (k + 1 + c))
                                vc <- peekElemOff vR c
                                readRef acc >>= \x -> writeRef acc (x + qrc * vc)
                              s <- (* tauK) <$> readRef acc
                              rangeM 0 subLen $ \c -> do
                                qrc <- peekElemOff qhR (r * nE + (k + 1 + c))
                                vc <- peekElemOff vR c
                                pokeElemOff qhR (qrc - s * vc) (r * nE + (k + 1 + c))
                          syncBlock
                        else do
                          (tr, ti_) <- peekC bcastR 0
                          let conjTau = (tr, negate ti_)
                          whenM_ ((tr `ne` 0) `lor` (ti_ `ne` 0)) $
                            forThreadRange tid bdim (k + 1) nE $ \r -> do
                              accR <- newRef (0 :: e r)
                              accI <- newRef (0 :: e r)
                              rangeM 0 subLen $ \c -> do
                                qrc <- peekC qhR (r * nE + (k + 1 + c))
                                vc <- peekC vR c
                                let (pr, pi_) = cMulE qrc vc
                                readRef accR >>= \x -> writeRef accR (x + pr)
                                readRef accI >>= \x -> writeRef accI (x + pi_)
                              dotV <- (,) <$> readRef accR <*> readRef accI
                              let s = cMulE dotV conjTau
                              rangeM 0 subLen $ \c -> do
                                qrc <- peekC qhR (r * nE + (k + 1 + c))
                                vc <- peekC vR c
                                pokeC qhR (cSubE qrc (cMulConjE s vc)) (r * nE + (k + 1 + c))
                          syncBlock
                  else pure ()

                -- Stage 3: Lockstep Wilkinson-shift implicit QR (STEQR) with parallel Givens
                let maxIter = fromIntegral (max 64 (30 * nDim)) :: e Int64
                lRef <- newRef (0 :: e Int64)
                iterRef <- newRef (0 :: e Int64)
                whileM true $ \outerCont -> do
                  l <- readRef lRef
                  ifThenElseM_
                    (l `ge` nE)
                    (writeRef outerCont false)
                    ( do
                        mRef <- newRef l
                        whileM true $ \findCont -> do
                          m <- readRef mRef
                          ifThenElseM_
                            (m `ge` (nE - 1))
                            (writeRef findCont false)
                            ( do
                                em <- peekElemOff ePtr m
                                dm <- peekElemOff wPtr m
                                dm1 <- peekElemOff wPtr (m + 1)
                                let thresh = epsE * (abs dm + abs dm1)
                                ifThenElseM_
                                  (abs em `le` thresh)
                                  (writeRef findCont false)
                                  (writeRef mRef (m + 1))
                            )
                        m <- readRef mRef
                        syncBlock
                        whenM_ ((tid `eq` 0) `land` (m `lt` (nE - 1))) $
                          pokeElemOff ePtr 0 m
                        syncBlock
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
                                    dm1 <- peekElemOff wPtr (m - 1)
                                    dm <- peekElemOff wPtr m
                                    em1 <- peekElemOff ePtr (m - 1)
                                    let delta = 0.5 * (dm1 - dm)
                                        rShift = hypotE delta em1
                                        denom = delta + ifThenElse (delta `ge` 0) rShift (negate rShift)
                                        mu = ifThenElse (denom `eq` 0) dm (dm - (em1 * em1) / denom)
                                    dl <- peekElemOff wPtr l
                                    el <- peekElemOff ePtr l
                                    xRef <- newRef (dl - mu)
                                    zRef <- newRef el
                                    rangeM l m $ \k -> do
                                      x <- readRef xRef
                                      z <- readRef zRef
                                      let rG = hypotE x z
                                          cG = ifThenElse (z `eq` 0) 1 (ifThenElse (rG `eq` 0) 1 (x / rG))
                                          sG = ifThenElse (z `eq` 0) 0 (ifThenElse (rG `eq` 0) 0 (z / rG))
                                      dk <- peekElemOff wPtr k
                                      dk1 <- peekElemOff wPtr (k + 1)
                                      ek <- peekElemOff ePtr k
                                      ek1Ref <- newRef (0 :: e r)
                                      whenM_ ((k + 1) `lt` m) $
                                        peekElemOff ePtr (k + 1) >>= writeRef ek1Ref
                                      ek1 <- readRef ek1Ref
                                      let newDk = cG * cG * dk + 2 * cG * sG * ek + sG * sG * dk1
                                          newDk1 = sG * sG * dk - 2 * cG * sG * ek + cG * cG * dk1
                                          newEk = cG * sG * (dk1 - dk) + (cG * cG - sG * sG) * ek
                                      whenM_ ((k + 1) `lt` m) $ do
                                        writeRef xRef newEk
                                        writeRef zRef (sG * ek1)
                                      syncBlock
                                      whenM_ (tid `eq` 0) $ do
                                        whenM_ (k `gt` l) $
                                          pokeElemOff ePtr (ifThenElse (z `eq` 0) x rG) (k - 1)
                                        pokeElemOff wPtr newDk k
                                        pokeElemOff wPtr newDk1 (k + 1)
                                        pokeElemOff ePtr newEk k
                                        whenM_ ((k + 1) `lt` m) $
                                          pokeElemOff ePtr (cG * ek1) (k + 1)
                                      if needVecs
                                        then
                                          forThreadRange tid bdim 0 rowLen $ \col -> do
                                            va <- peekElemOff qhR (k * rowLen + col)
                                            vb <- peekElemOff qhR ((k + 1) * rowLen + col)
                                            pokeElemOff qhR (cG * va + sG * vb) (k * rowLen + col)
                                            pokeElemOff qhR (negate sG * va + cG * vb) ((k + 1) * rowLen + col)
                                        else pure ()
                                      syncBlock
                                )
                          )
                    )

                -- Stage 4: Lockstep ascending sort + cooperative conj-transpose Q^H -> Q
                rangeM 0 nE $ \i -> do
                  minIdxRef <- newRef i
                  di <- peekElemOff wPtr i
                  minValRef <- newRef di
                  rangeM (i + 1) nE $ \j -> do
                    dj <- peekElemOff wPtr j
                    mv <- readRef minValRef
                    whenM_ (dj `lt` mv) $ do
                      writeRef minValRef dj
                      writeRef minIdxRef j
                  minIdx <- readRef minIdxRef
                  mv <- readRef minValRef
                  syncBlock
                  whenM_ (minIdx `ne` i) $ do
                    whenM_ (tid `eq` 0) $ do
                      pokeElemOff wPtr mv i
                      pokeElemOff wPtr di minIdx
                    if needVecs
                      then
                        forThreadRange tid bdim 0 rowLen $ \col -> do
                          va <- peekElemOff qhR (i * rowLen + col)
                          vb <- peekElemOff qhR (minIdx * rowLen + col)
                          pokeElemOff qhR vb (i * rowLen + col)
                          pokeElemOff qhR va (minIdx * rowLen + col)
                      else pure ()
                    syncBlock
                if needVecs
                  then do
                    forThreadRange tid bdim 0 (nE * nE) $ \idx -> do
                      let r = idx `quotient` nE
                          c = idx `remainder` nE
                      if not isComplex
                        then peekElemOff qhR (c * nE + r) >>= \v -> pokeElemOff qR v (r * nE + c)
                        else do
                          (vr, vi) <- peekC qhR (c * nE + r)
                          pokeC qR (vr, negate vi) (r * nE + c)
                    syncBlock
                  else pure ()
