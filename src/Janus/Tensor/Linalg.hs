{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Core dense linear algebra, BLIS-backed vector\/matrix operators, structured
-- table constructors, and BLIS\/LAPACK factorization & solver kernels for
-- @Janus.Tensor@ (polymorphic over both static 'IxFin' and dynamic 'IxDyn'
-- index sets, and over @Float@, @Double@, @Complex Float@, and @Complex Double@):
--
-- * **Structured table constructors**: 'eyeTab', 'diagMatTab', 'linspaceTab',
--   'tabFromList'.
-- * **BLIS-routed vector & matrix contractions**: 'dot', 'vdot', 'quadrance',
--   'norm', 'trace', 'outer', 'matmul', 'matvec', 'vecmat' (automatically
--   emitting 'NContract' targeting BLIS Level-1\/2\/3 SIMD kernels when
--   operands are closed, and fusing inline when capturing open loop variables).
-- * **Triangular linear solve ('TRSM' \/ 'TRSV')**: 'trsm',
--   'solveTriangularLeft', 'solveTriangularRight', 'solveTriangularVec',
--   'solveLowerTri', 'solveUpperTri'.
-- * **Cholesky decomposition ('POTRF')**: 'cholesky', 'choleskyWith',
--   'choleskySolve', 'choleskySolveMat'.
-- * **LU decomposition with partial pivoting ('GETRF')**: 'luFactor', 'lu',
--   'luSolve', 'luSolveMat', 'solveLinear', 'solveLinearMat'.
-- * **Symmetric \/ Hermitian eigensolver ('SYEV' \/ 'HEEV')**: 'eigh',
--   'eigvalsh'.
--
-- Every factorization and solver kernel lowers to:
-- 1. BLIS-blocked AVX-512\/AVX2\/SSE2 + Argobots CPU microkernels,
-- 2. Portable scalar CPU fallback ('PortableC' \/ 'IO' \/ 'ParallelDejaFu'),
-- 3. Polymorphic 'CmdCUDA' kernels (native GPU + 'CUDAIO' + 'CUDADejaFu'), and
-- 4. Analytic real & Wirtinger complex JVP\/VJP automatic differentiation rules.
module Janus.Tensor.Linalg
  ( -- * BLAS-3 / LAPACK Option Enums & Scalar Class
    TriSide (..),
    TriUplo (..),
    TriTrans (..),
    TriDiag (..),
    LinalgScalar,

    -- * Structured Table Constructors
    eyeTab,
    diagMatTab,
    linspaceTab,
    tabFromList,

    -- * BLIS-Routed Vector & Matrix Operators
    dot,
    vdot,
    quadrance,
    norm,
    trace,
    outer,
    matmul,
    matvec,
    vecmat,

    -- * Triangular Linear Solve (TRSM / TRSV)
    trsm,
    solveTriangularLeft,
    solveTriangularRight,
    solveTriangularVec,
    solveLowerTri,
    solveUpperTri,

    -- * Cholesky Decomposition (POTRF) & Atomic SPD Linear Solve (POSV)
    choleskyWith,
    cholesky,
    choleskySolveWith,
    choleskySolve,
    choleskySolveMatWith,
    choleskySolveMat,

    -- * Fused Inverse Quadratic, Bilinear, Matrix Quadratic, Trace & LogDet Forms
    invQuadFormWith,
    invQuadForm,
    invBilinearForm,
    invQuadFormMatWith,
    invQuadFormMat,
    traceInvQuadFormWith,
    traceInvQuadForm,
    logdetSPDWith,
    logdetSPD,
    logdetAndInvQuadFormWith,
    logdetAndInvQuadForm,

    -- * LU Decomposition with Partial Pivoting (GETRF) & Atomic General Solve (GESV)
    luFactor,
    lu,
    luSolve,
    luSolveMat,
    solveLinear,
    solveLinearMat,

    -- * Symmetric / Hermitian Eigensolver (SYEV / HEEV)
    eigh,
    eigvalsh,
  )
where

import Data.Complex (Complex)
import Data.Int (Int32, Int64)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
-- import qualified Data.Vector as V
import Data.Word (Word32, Word64)
import Foreign.Storable (Storable (sizeOf))
import Janus.Tensor.AD.Linalg
  ( choleskyADRule,
    choleskySolveMatADSpec,
    eighADRule,
    eigvalshADRule,
    invBilinearFormADSpec,
    invQuadFormADSpec,
    invQuadFormMatADSpec,
    logdetAndInvQuadFormADSpec,
    logdetSPDADSpec,
    luFactorADRule,
    solveLinearMatADSpec,
    traceInvQuadFormADSpec,
    trsmADRule,
  )
import Janus.Tensor.AD.Prim (attachTypedKernelAD)
import Janus.Tensor.AD.Types (attachKernelADRule)
import Janus.Tensor.Algebra
  ( AddOp,
    RealPart,
    StandardSR,
    TensorCommMonoid,
    TensorMonoid,
    TensorScalar (..),
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.Custom
  ( HShapes (..),
    HViews (..),
    KernelPrimSpec (..),
    mkMultiKernelPrimFull,
  )
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    callKernelPrim,
    callKernelPrim2,
    castT,
    conjT,
    forIx,
    ixOrd,
    ixSizeExpr,
    lit,
    reshapeTab,
    select,
    sumIx,
    (!),
    (.<),
    (.==),
    (.>),
    (.>=),
  )
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr (..),
    Tab,
    fromNode,
    liftRawNode,
    materialize,
    memoClosedNode,
    mkContract,
    mkIndex,
  )
import Janus.Tensor.Index
  ( IxFin,
    IxKind (..),
    IxSet (..),
    SIx (..),
    sixEvalSize,
    sixFlatDims,
  )
import Janus.Tensor.Lower.CPU.Linalg
  ( TriDiag (..),
    TriSide (..),
    TriTrans (..),
    TriUplo (..),
    choleskySolveExtraScratchBytes,
    eighExtraScratchBytes,
    invBilinearFormExtraScratchBytes,
    invQuadFormExtraScratchBytes,
    invQuadFormMatExtraScratchBytes,
    logdetSPDExtraScratchBytes,
    lowerCholeskyCPUGeneric,
    lowerCholeskyCPUSIMD,
    lowerCholeskySolveCPUGeneric,
    lowerCholeskySolveCPUSIMD,
    lowerInvBilinearFormCPUGeneric,
    lowerInvBilinearFormCPUSIMD,
    lowerInvQuadFormCPUGeneric,
    lowerInvQuadFormCPUSIMD,
    lowerInvQuadFormMatCPUGeneric,
    lowerInvQuadFormMatCPUSIMD,
    lowerLUCPUGeneric,
    lowerLUCPUSIMD,
    lowerLogdetAndInvQuadFormCPUGeneric,
    lowerLogdetAndInvQuadFormCPUSIMD,
    lowerLogdetSPDCPUGeneric,
    lowerLogdetSPDCPUSIMD,
    lowerSolveLinearCPUGeneric,
    lowerSolveLinearCPUSIMD,
    lowerSymEighCPUGeneric,
    lowerSymEighCPUSIMD,
    lowerTraceInvQuadFormCPUGeneric,
    lowerTraceInvQuadFormCPUSIMD,
    lowerTrsmCPUGeneric,
    lowerTrsmCPUSIMD,
    luExtraScratchBytes,
    solveLinearExtraScratchBytes,
  )
import Janus.Tensor.Lower.CUDA.Linalg
  ( cudaCholeskyKernel,
    cudaCholeskyLaunch,
    cudaCholeskySolveKernel,
    cudaCholeskySolveLaunch,
    cudaInvBilinearFormKernel,
    cudaInvBilinearFormLaunch,
    cudaInvQuadFormKernel,
    cudaInvQuadFormLaunch,
    cudaInvQuadFormMatKernel,
    cudaInvQuadFormMatLaunch,
    cudaLUKernel,
    cudaLULaunch,
    cudaLogdetAndInvQuadFormKernel,
    cudaLogdetAndInvQuadFormLaunch,
    cudaLogdetSPDKernel,
    cudaLogdetSPDLaunch,
    cudaSolveLinearKernel,
    cudaSolveLinearLaunch,
    cudaSymEighKernel,
    cudaSymEighLaunch,
    cudaTraceInvQuadFormKernel,
    cudaTraceInvQuadFormLaunch,
    cudaTrsmKernel,
    cudaTrsmLaunch,
  )
import Janus.Tensor.Types (TensorView (..))

--------------------------------------------------------------------------------
-- 1. Scalar Class for Dense Linear Algebra Kernels
--------------------------------------------------------------------------------

-- | Floating-point real and complex scalar types supported by the BLIS\/LAPACK
-- dense linear algebra kernels ('Float', 'Double', @Complex Float@, and
-- @Complex Double@).
class
  ( TensorScalar a,
    TensorScalar (RealPart a),
    Floating a,
    Show a,
    Floating (RealPart a),
    Ord (RealPart a),
    Show (RealPart a),
    TensorMonoid AddOp a,
    TensorCommMonoid AddOp a,
    TensorSemiring StandardSR a
  ) =>
  LinalgScalar a

instance LinalgScalar Float

instance LinalgScalar Double

instance LinalgScalar (Complex Float)

instance LinalgScalar (Complex Double)

withLinalgReal ::
  forall a r.
  (LinalgScalar a) =>
  ((RealPart a ~ Float) => r) ->
  ((RealPart a ~ Double) => r) ->
  r
withLinalgReal kF kD =
  case (eqT @(RealPart a) @Float, eqT @(RealPart a) @Double) of
    (Just Refl, _) -> kF
    (_, Just Refl) -> kD
    _ -> error "Janus.Tensor.Linalg: unexpected RealPart type"

withStandardSR ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((TensorSemiring StandardSR a) => r) ->
  r
withStandardSR fb k =
  case ( eqT @a @Float,
         eqT @a @Double,
         eqT @a @(Complex Float),
         eqT @a @(Complex Double),
         eqT @a @Int32,
         eqT @a @Int64,
         eqT @a @Word32,
         eqT @a @Word64
       ) of
    (Just Refl, _, _, _, _, _, _, _) -> k
    (_, Just Refl, _, _, _, _, _, _) -> k
    (_, _, Just Refl, _, _, _, _, _) -> k
    (_, _, _, Just Refl, _, _, _, _) -> k
    (_, _, _, _, Just Refl, _, _, _) -> k
    (_, _, _, _, _, Just Refl, _, _) -> k
    (_, _, _, _, _, _, Just Refl, _) -> k
    (_, _, _, _, _, _, _, Just Refl) -> k
    _ -> fb

conjAny :: forall a. (TensorScalar a) => Expr a -> Expr a
conjAny e =
  case (eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _) -> conjT e
    (_, Just Refl) -> conjT e
    _ -> e

--------------------------------------------------------------------------------
-- 2. Structured Table Constructors
--------------------------------------------------------------------------------

-- | Identity matrix @I@ over @i × i@.
eyeTab ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab (IxProd i i) (Expr a)
eyeTab =
  forIx $ \(IxPair (IxOrd i) (IxOrd j)) ->
    select (i .== j) (lit 1) (lit 0)

-- | Diagonal matrix with entries from vector @d@ on the main diagonal.
diagMatTab ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab (IxProd i i) (Expr a)
diagMatTab d =
  forIx $ \(IxPair i@(IxOrd io) (IxOrd jo)) ->
    select (io .== jo) (d ! i) (lit 0)

-- | Evenly spaced inclusive grid over @[start, stop]@ of length @|n|@.
linspaceTab ::
  forall n.
  (IxSet n) =>
  Expr Double ->
  Expr Double ->
  Tab n (Expr Double)
linspaceTab start stop =
  let nE = ixSizeExpr (six @n)
      denom = select (nE .> 1) (castT (nE - 1)) 1.0
   in forIx @n $ \(IxOrd io) -> start + (stop - start) * (castT io / denom)

-- | Build a small 'Tab' from a non-empty list of scalar expressions using an
-- @O(log N)@-depth balanced binary 'select' tree.
tabFromList ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  [Expr a] ->
  Tab i (Expr a)
tabFromList xs =
  forIx @i $ \ix ->
    case ix of
      IxConst k | k >= 0 && k < length xs -> xs !! k
      _ -> go 0 (length xs) xs (ixOrd ix)
  where
    go _ _ [] _ = error "Janus.Tensor.Linalg.tabFromList: empty list"
    go _ _ [x] _ = x
    go lo len ys ordE =
      let mid = len `div` 2
          (lPart, rPart) = splitAt mid ys
          midOrd = lit (fromIntegral (lo + mid) :: Int64)
       in select (ordE .< midOrd) (go lo mid lPart ordE) (go (lo + mid) (len - mid) rPart ordE)

--------------------------------------------------------------------------------
-- 3. BLIS-Routed Vector & Matrix Operators
--------------------------------------------------------------------------------

-- | Bilinear dot product @sum_i (u ! i) * (v ! i)@ over any 'IxSet' @i@.
-- Automatically lowers via a BLIS Level-1 SIMD 'NContract' when operands are
-- closed, and fuses inline via 'sumIx' when capturing open loop\/ST variables.
dot ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr a
dot u v =
  withStandardSR @a fallback $
    case (memoClosedNode (materialize u), memoClosedNode (materialize v)) of
      (Left uRaw, Left vRaw) ->
        let iDs = sixFlatDims (six @i)
            iLs = [0 .. length iDs - 1]
            spec =
              ContractSpec
                { csOutShape = SIxUnit,
                  csOutLabels = [],
                  csVertices = Map.fromList (zip iLs iDs),
                  csOperands =
                    [ ContractOperand uRaw iLs,
                      ContractOperand vRaw iLs
                    ]
                }
            cNode = mkContract (someSemiring @StandardSR @a) spec
         in ExprConst (mkIndex cNode IxUnit)
      _ -> fallback
  where
    fallback = sumIx @i (\ix -> (u ! ix) * (v ! ix))

-- | Hermitian (sesquilinear) inner product @sum_i conj(u ! i) * (v ! i)@.
-- Identical to 'dot' on real scalars; conjugates the first argument on complex
-- scalars (matching BLAS @DOTC@ \/ NumPy @vdot@).
vdot ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr a
vdot u v = dot (forIx @i (\ix -> conjAny (u ! ix))) v

-- | Squared Euclidean \/ Hermitian norm @vdot u u = sum_i |u ! i|^2@.
quadrance ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Expr a
quadrance u = vdot u u

-- | Euclidean \/ Hermitian L2 norm @sqrt (quadrance u)@.
norm ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Floating a, Show a) =>
  Tab i (Expr a) ->
  Expr a
norm u = sqrt (quadrance u)

-- | Matrix trace @sum_i m ! (i, i)@ over any square 'Tab' @Tab (IxProd i i) (Expr a)@.
-- Emits a BLIS SIMD trace 'NContract' when @m@ is closed, and fuses inline via
-- 'sumIx' when capturing open enclosing loop\/ST variables.
trace ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab (IxProd i i) (Expr a) ->
  Expr a
trace m =
  withStandardSR @a fallback $
    case memoClosedNode (materialize m) of
      Left mRaw ->
        let iDs = sixFlatDims (six @i)
            iLs = [0 .. length iDs - 1]
            spec =
              ContractSpec
                { csOutShape = SIxUnit,
                  csOutLabels = [],
                  csVertices = Map.fromList (zip iLs iDs),
                  csOperands = [ContractOperand mRaw (iLs <> iLs)]
                }
            cNode = mkContract (someSemiring @StandardSR @a) spec
         in ExprConst (mkIndex cNode IxUnit)
      _ -> fallback
  where
    fallback = sumIx @i (\ix -> m ! IxPair ix ix)

-- | Outer product @(u ⊗ v) ! (i, j) = (u ! i) * (v ! j)@.
outer ::
  (IxSet i, IxSet j, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  Tab (IxProd i j) (Expr a)
outer u v = forIx (\(IxPair i j) -> (u ! i) * (v ! j))

-- | Matrix multiplication @C[i, k] = sum_j A[i, j] * B[j, k]@ routing directly
-- through BLIS Level-3 SIMD 'NContract' when operands are closed, and falling
-- back to inline 'forIx'\/'sumIx' when capturing open enclosing variables.
matmul ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab (IxProd j k) (Expr a) ->
  Tab (IxProd i k) (Expr a)
matmul a b =
  withStandardSR @a fallback $
    case (memoClosedNode (materialize a), memoClosedNode (materialize b)) of
      (Left aRaw, Left bRaw) ->
        let iDs = sixFlatDims (six @i)
            jDs = sixFlatDims (six @j)
            kDs = sixFlatDims (six @k)
            iLs = [0 .. length iDs - 1]
            jStart = length iDs
            jLs = [jStart .. jStart + length jDs - 1]
            kStart = jStart + length jDs
            kLs = [kStart .. kStart + length kDs - 1]
            spec =
              ContractSpec
                { csOutShape = SIxProd (six @i) (six @k),
                  csOutLabels = iLs <> kLs,
                  csVertices = Map.fromList (zip iLs iDs <> zip jLs jDs <> zip kLs kDs),
                  csOperands =
                    [ ContractOperand aRaw (iLs <> jLs),
                      ContractOperand bRaw (jLs <> kLs)
                    ]
                }
         in fromNode (liftRawNode (mkContract (someSemiring @StandardSR @a) spec))
      _ -> fallback
  where
    fallback = forIx (\(IxPair i k) -> sumIx @j (\j -> (a ! IxPair i j) * (b ! IxPair j k)))

-- | Matrix-vector product @(A x) ! i = sum_j A[i, j] * x[j]@ routing directly
-- through BLIS Level-2 SIMD 'NContract' ('GEMV') when operands are closed.
matvec ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab (IxProd i j) (Expr a) ->
  Tab j (Expr a) ->
  Tab i (Expr a)
matvec a x =
  withStandardSR @a fallback $
    case (memoClosedNode (materialize a), memoClosedNode (materialize x)) of
      (Left aRaw, Left xRaw) ->
        let iDs = sixFlatDims (six @i)
            jDs = sixFlatDims (six @j)
            iLs = [0 .. length iDs - 1]
            jStart = length iDs
            jLs = [jStart .. jStart + length jDs - 1]
            spec =
              ContractSpec
                { csOutShape = six @i,
                  csOutLabels = iLs,
                  csVertices = Map.fromList (zip iLs iDs <> zip jLs jDs),
                  csOperands =
                    [ ContractOperand aRaw (iLs <> jLs),
                      ContractOperand xRaw jLs
                    ]
                }
         in fromNode (liftRawNode (mkContract (someSemiring @StandardSR @a) spec))
      _ -> fallback
  where
    fallback = forIx (\i -> sumIx @j (\j -> (a ! IxPair i j) * (x ! j)))

-- | Vector-matrix product @(x^T A) ! j = sum_i x[i] * A[i, j]@ routing directly
-- through BLIS Level-2 SIMD 'NContract' ('GEVM') when operands are closed.
vecmat ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, TensorMonoid AddOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab (IxProd i j) (Expr a) ->
  Tab j (Expr a)
vecmat x a =
  withStandardSR @a fallback $
    case (memoClosedNode (materialize x), memoClosedNode (materialize a)) of
      (Left xRaw, Left aRaw) ->
        let iDs = sixFlatDims (six @i)
            jDs = sixFlatDims (six @j)
            iLs = [0 .. length iDs - 1]
            jStart = length iDs
            jLs = [jStart .. jStart + length jDs - 1]
            spec =
              ContractSpec
                { csOutShape = six @j,
                  csOutLabels = jLs,
                  csVertices = Map.fromList (zip iLs iDs <> zip jLs jDs),
                  csOperands =
                    [ ContractOperand xRaw iLs,
                      ContractOperand aRaw (iLs <> jLs)
                    ]
                }
         in fromNode (liftRawNode (mkContract (someSemiring @StandardSR @a) spec))
      _ -> fallback
  where
    fallback = forIx (\j -> sumIx @i (\i -> (x ! i) * (a ! IxPair i j)))

--------------------------------------------------------------------------------
-- 4. Kernel Name Tags
--------------------------------------------------------------------------------

sideTag :: TriSide -> Text.Text
sideTag SideLeft = "L"
sideTag SideRight = "R"

uploTag :: TriUplo -> Text.Text
uploTag LowerTri = "L"
uploTag UpperTri = "U"

transTag :: TriTrans -> Text.Text
transTag NoTrans = "N"
transTag Trans = "T"
transTag ConjTrans = "C"

diagTag :: TriDiag -> Text.Text
diagTag NonUnitDiag = "N"
diagTag UnitDiag = "U"

--------------------------------------------------------------------------------
-- 5. Triangular Linear Solve (TRSM / TRSV)
--------------------------------------------------------------------------------

-- | General blocked triangular matrix solve:
--
-- * 'SideLeft': solves @op(A) * X = B@ where @A :: m × m@ and @B, X :: m × n@.
-- * 'SideRight': solves @X * op(A) = B@ where @A :: n × n@ and @B, X :: m × n@.
--
-- Supports 'Float', 'Double', @Complex Float@, and @Complex Double@, static and
-- dynamic index sets, BLIS SIMD CPU, portable CPU, CUDA, and analytic JVP\/VJP AD.
trsm ::
  forall k m n a.
  (IxSet k, IxSet m, IxSet n, LinalgScalar a) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Tab (IxProd k k) (Expr a) ->
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
trsm side uplo trans diag a b =
  let mSh = six @m
      nSh = six @n
      outSh = SIxProd mSh nSh
      nm =
        "blis_trsm_"
          <> sideTag side
          <> "_"
          <> uploTag uplo
          <> "_"
          <> transTag trans
          <> "_"
          <> diagTag diag
          <> "_"
          <> scalarName (Proxy @a)
      spec0 =
        ( mkMultiKernelPrimFull
            nm
            (HSCons outSh HSNil)
            (const 0)
            ( \_ (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let mDim = sixEvalSize (tvDims bV) mSh
                    nDim = sixEvalSize (tvDims bV) nSh
                 in lowerTrsmCPUGeneric side uplo trans diag mDim nDim (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
            ( \ctx _ (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let mDim = sixEvalSize (tvDims bV) mSh
                    nDim = sixEvalSize (tvDims bV) nSh
                 in lowerTrsmCPUSIMD ctx side uplo trans diag mDim nDim (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
            (\env -> cudaTrsmLaunch side (sixEvalSize env mSh) (sixEvalSize env nSh))
            ( \_ (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let mDim = sixEvalSize (tvDims bV) mSh
                    nDim = sixEvalSize (tvDims bV) nSh
                 in cudaTrsmKernel side uplo trans diag mDim nDim (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
        )
          { kpInPlaceInitFrom = [(1, 0)] }
      spec = attachKernelADRule (trsmADRule @k @m @n @a side uplo trans diag trsm) spec0
   in callKernelPrim spec (HTCons a (HTCons b HTNil))

-- | Solve @op(A) * X = B@ where @A :: m × m@ is triangular and @B :: m × n@.
solveTriangularLeft ::
  forall m n a.
  (IxSet m, IxSet n, LinalgScalar a) =>
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Tab (IxProd m m) (Expr a) ->
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
solveTriangularLeft = trsm SideLeft

-- | Solve @X * op(A) = B@ where @A :: n × n@ is triangular and @B :: m × n@.
solveTriangularRight ::
  forall m n a.
  (IxSet m, IxSet n, LinalgScalar a) =>
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
solveTriangularRight = trsm SideRight

-- | Solve triangular matrix-vector system @op(A) * x = b@ ('TRSV').
solveTriangularVec ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  TriTrans ->
  TriDiag ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
solveTriangularVec uplo trans diag a b =
  let bMat = reshapeTab @(IxProd n (IxFin 1)) b
      xMat = solveTriangularLeft uplo trans diag a bMat
   in reshapeTab @n xMat

-- | Forward substitution for lower-triangular system @L y = b@.
solveLowerTri ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
solveLowerTri = solveTriangularVec LowerTri NoTrans NonUnitDiag

-- | Back-substitution for upper-triangular system @U x = y@.
solveUpperTri ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
solveUpperTri = solveTriangularVec UpperTri NoTrans NonUnitDiag

--------------------------------------------------------------------------------
-- 6. Cholesky Decomposition (POTRF)
--------------------------------------------------------------------------------

-- | Blocked Cholesky factorization for symmetric \/ Hermitian positive-definite
-- matrices:
--
-- * 'LowerTri': returns lower triangular @L@ with @L * L^H = A@.
-- * 'UpperTri': returns upper triangular @U@ with @U^H * U = A@.
choleskyWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
choleskyWith uplo a =
  let nSh = six @n
      outSh = SIxProd nSh nSh
      nm = "blis_potrf_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      spec0 =
        ( mkMultiKernelPrimFull
            nm
            (HSCons outSh HSNil)
            (const 0)
            ( \_ (HVCons aV HVNil) (HVCons outV HVNil) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in lowerCholeskyCPUGeneric uplo nDim (tvPtr aV) (tvPtr outV)
            )
            ( \ctx _ (HVCons aV HVNil) (HVCons outV HVNil) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in lowerCholeskyCPUSIMD ctx uplo nDim (tvPtr aV) (tvPtr outV)
            )
            (\env -> cudaCholeskyLaunch (sixEvalSize env nSh))
            ( \_ (HVCons aV HVNil) (HVCons outV HVNil) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in cudaCholeskyKernel uplo nDim (tvPtr aV) (tvPtr outV)
            )
        )
          { kpInPlaceInitFrom = [(0, 0)] }
      spec = attachKernelADRule (choleskyADRule @n @a uplo (choleskyWith uplo) trsm) spec0
   in callKernelPrim spec (HTCons a HTNil)

-- | Lower-triangular Cholesky factorization @A = L * L^H@ (real: @L * L^T@).
cholesky ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
cholesky = choleskyWith LowerTri

-- | Atomic SPD \/ HPD multi-RHS linear solve @A X = B@ reading only the
-- triangle selected by 'TriUplo'.
--
-- Keeps the Cholesky factor @L@\/@U@ purely in transient pre-planned scratchpad
-- memory ('kpExtraScratchBytes'), emitting ONLY @X :: n × k@ onto the AD tape,
-- and differentiates via the Implicit Function Theorem ('implicitDiffSpec')
-- without differentiating through Cholesky factorization.
choleskySolveMatWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
choleskySolveMatWith uplo a bMat =
  let nSh = six @n
      kSh = six @k
      outSh = SIxProd nSh kSh
      elemB = sizeOf (undefined :: a)
      nm = "blis_posv_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      spec0 =
        ( mkMultiKernelPrimFull
            nm
            (HSCons outSh HSNil)
            (\env -> choleskySolveExtraScratchBytes (sixEvalSize env nSh) elemB)
            ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let nDim = sixEvalSize (tvDims bV) nSh
                    kDim = sixEvalSize (tvDims bV) kSh
                 in lowerCholeskySolveCPUGeneric uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
            ( \ctx extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let nDim = sixEvalSize (tvDims bV) nSh
                    kDim = sixEvalSize (tvDims bV) kSh
                 in lowerCholeskySolveCPUSIMD ctx uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
            (\env -> cudaCholeskySolveLaunch (sixEvalSize env nSh) (sixEvalSize env kSh))
            ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
                let nDim = sixEvalSize (tvDims bV) nSh
                    kDim = sixEvalSize (tvDims bV) kSh
                 in cudaCholeskySolveKernel uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
            )
        )
          { kpInPlaceInitFrom = [(1, 0)] }
      spec = attachTypedKernelAD (choleskySolveMatADSpec @n @k @a uplo (choleskySolveMatWith @n uplo)) spec0
   in callKernelPrim spec (HTCons a (HTCons bMat HTNil))

-- | Solve SPD \/ HPD multi-RHS system @A X = B@ via lower-triangular atomic
-- Cholesky solve (transient factor scratchpad + implicit AD).
choleskySolveMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
choleskySolveMat = choleskySolveMatWith LowerTri

-- | Solve SPD \/ HPD linear system @A x = b@ reading only the triangle
-- selected by 'TriUplo' (transient factor scratchpad + implicit AD).
choleskySolveWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
choleskySolveWith uplo a b =
  reshapeTab @n (choleskySolveMatWith uplo a (reshapeTab @(IxProd n (IxFin 1)) b))

-- | Solve SPD \/ HPD linear system @A x = b@ via lower-triangular atomic
-- Cholesky solve (transient factor scratchpad + implicit AD).
choleskySolve ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
choleskySolve = choleskySolveWith LowerTri

-- | Fused inverse quadratic form @x^T A^{-1} x@ (real) or @x^H A^{-1} x@
-- (complex, returning @RealPart a@) for an SPD\/HPD matrix @A@ (reading the
-- triangle selected by 'TriUplo') and vector @x@.
--
-- Uses a fused transient-scratchpad primal kernel emitting ONLY 1 scalar
-- (@IxUnit@) onto the AD tape, with JVP\/VJP\/higher-order AD\/DOF derived
-- automatically via 'Janus.Tensor.AD.Implicit.stationaryValueSpec'.
invQuadFormWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Expr (RealPart a)
invQuadFormWith uplo a x =
  let nSh = six @n
      elemB = sizeOf (undefined :: a)
      nm = "blis_inv_quad_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      mkSpec ::
        (TensorScalar (RealPart a)) =>
        KernelPrimSpec '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a)]
      mkSpec =
        mkMultiKernelPrimFull
          nm
          (HSCons SIxUnit HSNil)
          (\env -> invQuadFormExtraScratchBytes (sixEvalSize env nSh) elemB)
          ( \extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerInvQuadFormCPUGeneric uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr outV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerInvQuadFormCPUSIMD ctx uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr outV)
          )
          (\env -> cudaInvQuadFormLaunch (sixEvalSize env nSh))
          ( \extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in cudaInvQuadFormKernel uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr outV)
          )
      spec0 = withLinalgReal @a mkSpec mkSpec
      spec = attachTypedKernelAD (invQuadFormADSpec @n @a uplo (choleskySolveMatWith @n uplo)) spec0
   in callKernelPrim spec (HTCons a (HTCons x HTNil)) ! IxUnit

-- | Lower-triangular fused inverse quadratic form @x^T A^{-1} x@ (real) or
-- @x^H A^{-1} x@ (complex) for SPD\/HPD @A@.
invQuadForm ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Expr (RealPart a)
invQuadForm = invQuadFormWith LowerTri

-- | Fused general (non-symmetric) inverse bilinear form @x^T A^{-1} y@ (real)
-- or @x^H A^{-1} y@ (complex) for an invertible matrix @A@ and vectors @x, y@.
--
-- Emits ONLY 1 scalar (@IxUnit@) onto the AD tape using transient LU + solve
-- scratchpad memory, and differentiates via saddle-point 'stationaryValueSpec'.
invBilinearForm ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a) ->
  Expr a
invBilinearForm a x y =
  let nSh = six @n
      elemB = sizeOf (undefined :: a)
      nm = "blis_inv_bilin_" <> scalarName (Proxy @a)
      spec0 =
        mkMultiKernelPrimFull
          nm
          (HSCons SIxUnit HSNil)
          (\env -> invBilinearFormExtraScratchBytes (sixEvalSize env nSh) elemB)
          ( \extraBuf (HVCons aV (HVCons xV (HVCons yV HVNil))) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerInvBilinearFormCPUGeneric nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr yV) (tvPtr outV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons xV (HVCons yV HVNil))) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerInvBilinearFormCPUSIMD ctx nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr yV) (tvPtr outV)
          )
          (\env -> cudaInvBilinearFormLaunch (sixEvalSize env nSh))
          ( \extraBuf (HVCons aV (HVCons xV (HVCons yV HVNil))) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in cudaInvBilinearFormKernel nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr yV) (tvPtr outV)
          )
      spec = attachTypedKernelAD (invBilinearFormADSpec @n @a (solveLinearMat @n)) spec0
   in callKernelPrim spec (HTCons a (HTCons x (HTCons y HTNil))) ! IxUnit

-- | Fused matrix inverse quadratic form @B^H A^{-1} B :: k × k@ for SPD\/HPD
-- @A :: n × n@ (reading the triangle selected by 'TriUplo') and @B :: n × k@.
--
-- Keeps @L (n × n)@ and @Y = L^{-1} B (n × k)@ purely in transient scratchpad
-- memory, emitting ONLY @Q (k × k)@ onto the AD tape.
invQuadFormMatWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd k k) (Expr a)
invQuadFormMatWith uplo a bMat =
  let nSh = six @n
      kSh = six @k
      outSh = SIxProd kSh kSh
      elemB = sizeOf (undefined :: a)
      nm = "blis_inv_quad_mat_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      spec0 =
        mkMultiKernelPrimFull
          nm
          (HSCons outSh HSNil)
          (\env -> invQuadFormMatExtraScratchBytes (sixEvalSize env nSh) (sixEvalSize env kSh) elemB)
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons qV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerInvQuadFormMatCPUGeneric uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr qV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons qV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerInvQuadFormMatCPUSIMD ctx uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr qV)
          )
          (\env -> cudaInvQuadFormMatLaunch (sixEvalSize env nSh) (sixEvalSize env kSh))
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons qV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in cudaInvQuadFormMatKernel uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr qV)
          )
      spec = attachTypedKernelAD (invQuadFormMatADSpec @n @k @a uplo (choleskySolveMatWith @n uplo)) spec0
   in callKernelPrim spec (HTCons a (HTCons bMat HTNil))

-- | Lower-triangular fused matrix inverse quadratic form @B^H A^{-1} B@.
invQuadFormMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd k k) (Expr a)
invQuadFormMat = invQuadFormMatWith LowerTri

-- | Fused scalar trace inverse quadratic form @tr(B^H A^{-1} B) = ||L^{-1} B||_F^2@
-- for SPD\/HPD @A :: n × n@ and @B :: n × k@, emitting ONLY 1 scalar (@IxUnit@)
-- onto the AD tape.
traceInvQuadFormWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Expr (RealPart a)
traceInvQuadFormWith uplo a bMat =
  let nSh = six @n
      kSh = six @k
      elemB = sizeOf (undefined :: a)
      nm = "blis_trace_inv_quad_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      mkSpec ::
        (TensorScalar (RealPart a)) =>
        KernelPrimSpec '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxUnit, RealPart a)]
      mkSpec =
        mkMultiKernelPrimFull
          nm
          (HSCons SIxUnit HSNil)
          (\env -> invQuadFormMatExtraScratchBytes (sixEvalSize env nSh) (sixEvalSize env kSh) elemB)
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerTraceInvQuadFormCPUGeneric uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr outV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerTraceInvQuadFormCPUSIMD ctx uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr outV)
          )
          (\env -> cudaTraceInvQuadFormLaunch (sixEvalSize env nSh) (sixEvalSize env kSh))
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in cudaTraceInvQuadFormKernel uplo nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr outV)
          )
      spec0 = withLinalgReal @a mkSpec mkSpec
      spec = attachTypedKernelAD (traceInvQuadFormADSpec @n @k @a uplo (choleskySolveMatWith @n uplo)) spec0
   in callKernelPrim spec (HTCons a (HTCons bMat HTNil)) ! IxUnit

-- | Lower-triangular fused scalar trace inverse quadratic form @tr(B^H A^{-1} B)@.
traceInvQuadForm ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Expr (RealPart a)
traceInvQuadForm = traceInvQuadFormWith LowerTri

-- | Fused log-determinant @log det(A) = 2 sum_i log(Re(L_{ii}))@ for SPD\/HPD
-- @A :: n × n@, emitting ONLY 1 scalar (@IxUnit@) onto the AD tape with
-- transient Cholesky scratchpad memory.
logdetSPDWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Expr (RealPart a)
logdetSPDWith uplo a =
  let nSh = six @n
      elemB = sizeOf (undefined :: a)
      nm = "blis_logdet_spd_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      mkSpec ::
        (TensorScalar (RealPart a)) =>
        KernelPrimSpec '[ '(IxProd n n, a)] '[ '(IxUnit, RealPart a)]
      mkSpec =
        mkMultiKernelPrimFull
          nm
          (HSCons SIxUnit HSNil)
          (\env -> logdetSPDExtraScratchBytes (sixEvalSize env nSh) elemB)
          ( \extraBuf (HVCons aV HVNil) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerLogdetSPDCPUGeneric uplo nDim extraBuf (tvPtr aV) (tvPtr outV)
          )
          ( \ctx extraBuf (HVCons aV HVNil) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerLogdetSPDCPUSIMD ctx uplo nDim extraBuf (tvPtr aV) (tvPtr outV)
          )
          (\env -> cudaLogdetSPDLaunch (sixEvalSize env nSh))
          ( \extraBuf (HVCons aV HVNil) (HVCons outV HVNil) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in cudaLogdetSPDKernel uplo nDim extraBuf (tvPtr aV) (tvPtr outV)
          )
      spec0 = withLinalgReal @a mkSpec mkSpec
      spec = attachTypedKernelAD (logdetSPDADSpec @n @a uplo (choleskySolveMatWith @n uplo)) spec0
   in callKernelPrim spec (HTCons a HTNil) ! IxUnit

-- | Lower-triangular fused log-determinant @log det(A)@ for SPD\/HPD @A@.
logdetSPD ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Expr (RealPart a)
logdetSPD = logdetSPDWith LowerTri

-- | Fused Gaussian\/GP log-likelihood core returning @(log det(A), x^H A^{-1} x)@
-- from a SINGLE transient Cholesky factorization, emitting ONLY 2 scalars onto
-- the AD tape.
logdetAndInvQuadFormWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  (Expr (RealPart a), Expr (RealPart a))
logdetAndInvQuadFormWith uplo a x =
  let nSh = six @n
      elemB = sizeOf (undefined :: a)
      nm = "blis_logdet_inv_quad_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
      mkSpec ::
        (TensorScalar (RealPart a)) =>
        KernelPrimSpec '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a), '(IxUnit, RealPart a)]
      mkSpec =
        mkMultiKernelPrimFull
          nm
          (HSCons SIxUnit (HSCons SIxUnit HSNil))
          (\env -> invQuadFormExtraScratchBytes (sixEvalSize env nSh) elemB)
          ( \extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons ldV (HVCons qV HVNil)) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerLogdetAndInvQuadFormCPUGeneric uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr ldV) (tvPtr qV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons ldV (HVCons qV HVNil)) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in lowerLogdetAndInvQuadFormCPUSIMD ctx uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr ldV) (tvPtr qV)
          )
          (\env -> cudaLogdetAndInvQuadFormLaunch (sixEvalSize env nSh))
          ( \extraBuf (HVCons aV (HVCons xV HVNil)) (HVCons ldV (HVCons qV HVNil)) ->
              let nDim = sixEvalSize (tvDims aV) nSh
               in cudaLogdetAndInvQuadFormKernel uplo nDim extraBuf (tvPtr aV) (tvPtr xV) (tvPtr ldV) (tvPtr qV)
          )
      spec0 = withLinalgReal @a mkSpec mkSpec
      spec = attachTypedKernelAD (logdetAndInvQuadFormADSpec @n @a uplo (choleskySolveMatWith @n uplo)) spec0
      (ldTab, qTab) = callKernelPrim2 spec (HTCons a (HTCons x HTNil))
   in (ldTab ! IxUnit, qTab ! IxUnit)

-- | Lower-triangular fused @(log det(A), x^H A^{-1} x)@ for SPD\/HPD @A@.
logdetAndInvQuadForm ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  (Expr (RealPart a), Expr (RealPart a))
logdetAndInvQuadForm = logdetAndInvQuadFormWith LowerTri

--------------------------------------------------------------------------------
-- 7. LU Decomposition with Partial Pivoting (GETRF)
--------------------------------------------------------------------------------

-- | Blocked LU factorization with partial pivoting returning packed
-- @(LU, perm :: Tab n (Expr Int64))@ in a single multi-output 'NKernelPrim'
-- kernel call such that @(P * A)[i, j] = A[perm[i], j] = (L * U)[i, j]@.
luFactor ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  (Tab (IxProd n n) (Expr a), Tab n (Expr Int64))
luFactor a =
  let nSh = six @n
      nnSh = SIxProd nSh nSh
      nm = "blis_getrf_" <> scalarName (Proxy @a)
      spec0 =
        ( mkMultiKernelPrimFull
            nm
            (HSCons nnSh (HSCons nSh HSNil))
            (\env -> luExtraScratchBytes (sixEvalSize env nSh))
            ( \extraBuf (HVCons aV HVNil) (HVCons luV (HVCons permV HVNil)) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in lowerLUCPUGeneric nDim extraBuf (tvPtr aV) (tvPtr luV) (tvPtr permV)
            )
            ( \ctx extraBuf (HVCons aV HVNil) (HVCons luV (HVCons permV HVNil)) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in lowerLUCPUSIMD ctx nDim extraBuf (tvPtr aV) (tvPtr luV) (tvPtr permV)
            )
            (\env -> cudaLULaunch (sixEvalSize env nSh))
            ( \extraBuf (HVCons aV HVNil) (HVCons luV (HVCons permV HVNil)) ->
                let nDim = sixEvalSize (tvDims aV) nSh
                 in cudaLUKernel nDim extraBuf (tvPtr aV) (tvPtr luV) (tvPtr permV)
            )
        )
          { kpInPlaceInitFrom = [(0, 0)] }
      spec = attachKernelADRule (luFactorADRule @n @a luFactor trsm) spec0
   in callKernelPrim2 spec (HTCons a HTNil)

-- | Explicit @(L, U, perm)@ LU factorization with unit lower-triangular @L@,
-- upper-triangular @U@, and row permutation @perm@ satisfying @P A = L U@.
lu ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  (Tab (IxProd n n) (Expr a), Tab (IxProd n n) (Expr a), Tab n (Expr Int64))
lu a =
  let (luPacked, perm) = luFactor a
      lMat =
        forIx @(IxProd n n) $ \(IxPair i j) ->
          select (ixOrd j .< ixOrd i) (luPacked ! IxPair i j) (select (ixOrd j .== ixOrd i) 1 0)
      uMat =
        forIx @(IxProd n n) $ \(IxPair i j) ->
          select (ixOrd j .>= ixOrd i) (luPacked ! IxPair i j) 0
   in (lMat, uMat, perm)

-- | Solve @A x = b@ given packed @(LU, perm)@ from 'luFactor'.
luSolve ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr Int64) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
luSolve luPacked perm b =
  let pb = forIx @n (\i -> b ! IxOrd (perm ! i))
      y = solveTriangularVec LowerTri NoTrans UnitDiag luPacked pb
   in solveTriangularVec UpperTri NoTrans NonUnitDiag luPacked y

-- | Solve multi-RHS @A X = B@ given packed @(LU, perm)@ from 'luFactor'.
luSolveMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr Int64) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
luSolveMat luPacked perm bMat =
  let pb = forIx @(IxProd n k) (\(IxPair i j) -> bMat ! IxPair (IxOrd (perm ! i)) j)
      y = solveTriangularLeft LowerTri NoTrans UnitDiag luPacked pb
   in solveTriangularLeft UpperTri NoTrans NonUnitDiag luPacked y

-- | Atomic multi-RHS dense linear solve @A X = B@ via transient blocked LU
-- factorization with partial pivoting ('kpExtraScratchBytes').
--
-- Emits ONLY @X :: n × k@ onto the AD tape and differentiates via the Implicit
-- Function Theorem ('implicitDiffSpec') without differentiating through LU.
solveLinearMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
solveLinearMat a bMat =
  let nSh = six @n
      kSh = six @k
      outSh = SIxProd nSh kSh
      elemB = sizeOf (undefined :: a)
      nm = "blis_gesv_" <> scalarName (Proxy @a)
      spec0 =
        mkMultiKernelPrimFull
          nm
          (HSCons outSh HSNil)
          (\env -> solveLinearExtraScratchBytes (sixEvalSize env nSh) elemB)
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerSolveLinearCPUGeneric nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
          )
          ( \ctx extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in lowerSolveLinearCPUSIMD ctx nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
          )
          (\env -> cudaSolveLinearLaunch (sixEvalSize env nSh) (sixEvalSize env kSh))
          ( \extraBuf (HVCons aV (HVCons bV HVNil)) (HVCons xV HVNil) ->
              let nDim = sixEvalSize (tvDims bV) nSh
                  kDim = sixEvalSize (tvDims bV) kSh
               in cudaSolveLinearKernel nDim kDim extraBuf (tvPtr aV) (tvPtr bV) (tvPtr xV)
          )
      spec = attachTypedKernelAD (solveLinearMatADSpec @n @k @a (solveLinearMat @n)) spec0
   in callKernelPrim spec (HTCons a (HTCons bMat HTNil))

-- | Solve a dense linear system @A x = b@ via atomic transient-scratchpad LU
-- solve with implicit AD. Works for 'Float', 'Double', @Complex Float@, and
-- @Complex Double@ across both static and dynamic index sets.
solveLinear ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
solveLinear a b =
  reshapeTab @n (solveLinearMat a (reshapeTab @(IxProd n (IxFin 1)) b))

--------------------------------------------------------------------------------
-- 8. Symmetric / Hermitian Eigensolver (SYEV / HEEV)
--------------------------------------------------------------------------------

-- | Symmetric \/ Hermitian eigendecomposition returning @(w, Q)@ in a single
-- multi-output 'NKernelPrim' kernel call:
--
-- * @w :: Tab n (Expr (RealPart a))@: real eigenvalues in ascending order.
-- * @Q :: Tab (IxProd n n) (Expr a)@: orthonormal eigenvectors as columns
--   satisfying @A * Q = Q * diag(w)@ and @Q^H * Q = I@.
--
-- Reads only the lower triangle of @A@ (treating @A@ as symmetric\/Hermitian).
eigh ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  (Tab n (Expr (RealPart a)), Tab (IxProd n n) (Expr a))
eigh a =
  let nSh = six @n
      nnSh = SIxProd nSh nSh
      elemB = sizeOf (undefined :: a)
      realB = sizeOf (undefined :: RealPart a)
      nm = "blis_eigh_" <> scalarName (Proxy @a)
      spec0 =
        withLinalgReal @a
          ( mkMultiKernelPrimFull
              nm
              (HSCons nSh (HSCons nnSh HSNil))
              (\env -> eighExtraScratchBytes (sixEvalSize env nSh) elemB realB True)
              ( \extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUGeneric nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
              ( \ctx extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUSIMD ctx nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
              (\env -> cudaSymEighLaunch (sixEvalSize env nSh))
              ( \extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in cudaSymEighKernel nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
          )
          ( mkMultiKernelPrimFull
              nm
              (HSCons nSh (HSCons nnSh HSNil))
              (\env -> eighExtraScratchBytes (sixEvalSize env nSh) elemB realB True)
              ( \extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUGeneric nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
              ( \ctx extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUSIMD ctx nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
              (\env -> cudaSymEighLaunch (sixEvalSize env nSh))
              ( \extraBuf (HVCons aV HVNil) (HVCons wV (HVCons qV HVNil)) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in cudaSymEighKernel nDim True extraBuf (tvPtr aV) (tvPtr wV) (tvPtr qV)
              )
          )
      spec = attachKernelADRule (eighADRule @n @a eigh) (spec0 {kpInPlaceInitFrom = [(0, 1)]})
   in callKernelPrim2 spec (HTCons a HTNil)

-- | Eigenvalues-only symmetric \/ Hermitian eigensolver returning real
-- eigenvalues @w :: Tab n (Expr (RealPart a))@ in ascending order (skips
-- eigenvector accumulation at primal time; invokes 'eigh' lazily only when
-- differentiated).
eigvalsh ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr (RealPart a))
eigvalsh a =
  let nSh = six @n
      elemB = sizeOf (undefined :: a)
      realB = sizeOf (undefined :: RealPart a)
      nm = "blis_eigvalsh_" <> scalarName (Proxy @a)
      spec0 =
        withLinalgReal @a
          ( mkMultiKernelPrimFull
              nm
              (HSCons nSh HSNil)
              (\env -> eighExtraScratchBytes (sixEvalSize env nSh) elemB realB False)
              ( \extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUGeneric nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
              ( \ctx extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUSIMD ctx nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
              (\env -> cudaSymEighLaunch (sixEvalSize env nSh))
              ( \extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in cudaSymEighKernel nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
          )
          ( mkMultiKernelPrimFull
              nm
              (HSCons nSh HSNil)
              (\env -> eighExtraScratchBytes (sixEvalSize env nSh) elemB realB False)
              ( \extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUGeneric nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
              ( \ctx extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in lowerSymEighCPUSIMD ctx nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
              (\env -> cudaSymEighLaunch (sixEvalSize env nSh))
              ( \extraBuf (HVCons aV HVNil) (HVCons wV HVNil) ->
                  let nDim = sixEvalSize (tvDims aV) nSh
                   in cudaSymEighKernel nDim False extraBuf (tvPtr aV) (tvPtr wV) (tvPtr aV)
              )
          )
      spec = attachKernelADRule (eigvalshADRule @n @a eigh) spec0
   in callKernelPrim spec (HTCons a HTNil)
