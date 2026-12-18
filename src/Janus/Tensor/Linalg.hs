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
    leviCivitaTab2,
    leviCivitaTab3,
    leviCivitaTab4,
    cross3,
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

    -- * Matrix-Free Conjugate Gradient, Block-CG & GP Hutchinson Surrogate
    CGStateIx,
    BlockCGStateIx,
    cgSolveMatrixFree,
    blockCGSolveMatrixFree,
    cgInitState,
    cgExtractSolution,
    cgStepMatrixFree,
    blockCGInitState,
    blockCGExtractSolution,
    blockCGStepMatrixFree,
    gpHutchinsonSurrogateNLL,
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
import Janus.Tensor.AD.Prim (callADPrim, callADPrim2, callKernelADRule1, callKernelADRule2)
import Janus.Tensor.Algebra
  ( RealPart,
    StandardSR,
    TensorScalar (..),
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxConst, IxInL, IxInR, IxOrd, IxPair, IxQuad, IxTriple, IxUnit),
    castT,
    conjT,
    forIx,
    ixOrd,
    ixSizeExpr,
    letTab,
    leviCivita2,
    leviCivita3,
    leviCivita4,
    lit,
    magSqT,
    realPartT,
    reshapeTab,
    select,
    sumIx,
    (!),
    (.&&),
    (.<),
    (.==),
    (.>),
    (.>=),
  )
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr (..),
    MatrixTab,
    RawIx (RIxConst),
    Tab,
    Tensor3Tab,
    Tensor4Tab,
    VectorTab,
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
    sixFlatDims,
  )
import Janus.Tensor.Linalg.BlockedST
  ( choleskyBlockedST,
    eighBlockedST,
    eigvalshBlockedST,
    luFactorBlockedST,
    trsmBlockedST,
  )
import Janus.Tensor.Lower.CPU.BLIS
  ( TriDiag (..),
    TriSide (..),
    TriTrans (..),
    TriUplo (..),
  )
import Janus.Tensor.ST
  ( freezeMTab,
    liveMTab,
    modifyTRef,
    newMTab,
    newTRef,
    parForST_,
    peekTRef,
    readMTab,
    readTRef,
    runTensorST,
    sumST,
    whileSTM,
    writeMTab,
    writeTRef,
  )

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
    TensorSemiring StandardSR a
  ) =>
  LinalgScalar a

instance LinalgScalar Float

instance LinalgScalar Double

instance LinalgScalar (Complex Float)

instance LinalgScalar (Complex Double)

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

realPartAny :: forall a. (LinalgScalar a) => Expr a -> Expr (RealPart a)
realPartAny e =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> e
    (_, Just Refl, _, _) -> e
    (_, _, Just Refl, _) -> realPartT e
    (_, _, _, Just Refl) -> realPartT e
    _ -> error "Janus.Tensor.Linalg.realPartAny: unexpected scalar type"

magSqRealAny :: forall a. (LinalgScalar a) => Expr a -> Expr (RealPart a)
magSqRealAny e =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> e * e
    (_, Just Refl, _, _) -> e * e
    (_, _, Just Refl, _) -> magSqT e
    (_, _, _, Just Refl) -> magSqT e
    _ -> error "Janus.Tensor.Linalg.magSqRealAny: unexpected scalar type"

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

-- | 2D Levi-Civita tensor @eps_{i j}@ over @[2, 2]@.
leviCivitaTab2 ::
  forall a.
  (TensorScalar a, Num a, Show a) =>
  MatrixTab 2 2 (Expr a)
leviCivitaTab2 = forIx $ \(IxPair i j) -> leviCivita2 i j

-- | 3D Levi-Civita tensor @eps_{i j k}@ over @[3, 3, 3]@.
leviCivitaTab3 ::
  forall a.
  (TensorScalar a, Num a, Show a) =>
  Tensor3Tab 3 3 3 (Expr a)
leviCivitaTab3 = forIx $ \(IxTriple i j k) -> leviCivita3 i j k

-- | 4D Levi-Civita tensor @eps_{i j k l}@ over @[4, 4, 4, 4]@.
leviCivitaTab4 ::
  forall a.
  (TensorScalar a, Num a, Show a) =>
  Tensor4Tab 4 4 4 4 (Expr a)
leviCivitaTab4 = forIx $ \(IxQuad i j k l) -> leviCivita4 i j k l

-- | 3D vector cross product @(u x v)_i = sum_{j,k} eps_{i j k} u_j v_k@.
-- Compiles algebraically to 2 multiplies + 1 subtract per component with zero
-- inner loops.
cross3 ::
  forall a.
  (TensorScalar a, Num a, Show a) =>
  VectorTab 3 (Expr a) ->
  VectorTab 3 (Expr a) ->
  VectorTab 3 (Expr a)
cross3 u v =
  forIx @(IxFin 3) $ \i ->
    sumIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair j k) ->
      leviCivita3 i j k * (u ! j) * (v ! k)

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
  (IxSet i, TensorScalar a, Num a, Show a) =>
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
         in ExprConst (mkIndex cNode (RIxConst 0 SIxUnit))
      _ -> fallback
  where
    fallback = sumIx @i (\ix -> (u ! ix) * (v ! ix))

-- | Hermitian (sesquilinear) inner product @sum_i conj(u ! i) * (v ! i)@.
-- Identical to 'dot' on real scalars; conjugates the first argument on complex
-- scalars (matching BLAS @DOTC@ \/ NumPy @vdot@).
vdot ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Expr a
vdot u v = dot (forIx @i (\ix -> conjAny (u ! ix))) v

-- | Squared Euclidean \/ Hermitian norm @vdot u u = sum_i |u ! i|^2@.
quadrance ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Expr a
quadrance u = vdot u u

-- | Euclidean \/ Hermitian L2 norm @sqrt (quadrance u)@.
norm ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  Tab i (Expr a) ->
  Expr a
norm u = sqrt (quadrance u)

-- | Matrix trace @sum_i m ! (i, i)@ over any square 'Tab' @Tab (IxProd i i) (Expr a)@.
-- Emits a BLIS SIMD trace 'NContract' when @m@ is closed, and fuses inline via
-- 'sumIx' when capturing open enclosing loop\/ST variables.
trace ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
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
         in ExprConst (mkIndex cNode (RIxConst 0 SIxUnit))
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
  (IxSet i, IxSet j, IxSet k, TensorScalar a, Num a, Show a) =>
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
  (IxSet i, IxSet j, TensorScalar a, Num a, Show a) =>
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
  (IxSet i, IxSet j, TensorScalar a, Num a, Show a) =>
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
  let nm =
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
   in callKernelADRule1
        nm
        (trsmADRule @k @m @n @a side uplo trans diag trsm)
        (\(HTCons a' (HTCons b' HTNil)) -> trsmBlockedST side uplo trans diag a' b')
        (HTCons a (HTCons b HTNil))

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
  let nm = "blis_potrf_" <> uploTag uplo <> "_" <> scalarName (Proxy @a)
   in callKernelADRule1
        nm
        (choleskyADRule @n @a uplo (choleskyWith uplo) trsm)
        (\(HTCons a' HTNil) -> choleskyBlockedST uplo a')
        (HTCons a HTNil)

-- | Lower-triangular Cholesky factorization @A = L * L^H@ (real: @L * L^T@).
cholesky ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
cholesky = choleskyWith LowerTri

-- | SPD \/ HPD multi-RHS linear solve @A X = B@ reading only the triangle
-- selected by 'TriUplo'.
--
-- Expressed transparently in high-level Janus IR ('choleskyWith' + two
-- 'solveTriangularLeft' solves) wrapped in an 'NAnnotate' custom-AD boundary
-- ('callADPrim'): CSE\/Merkle hashing shares @choleskyWith uplo A@ across
-- sibling solvers, Phase-2 immediately reuses the factor scratchpad, Phase-1
-- can fuse downstream epilogues, and AD differentiates via the Implicit
-- Function Theorem ('choleskySolveMatADSpec') with only @X :: n × k@ on the
-- reverse-mode tape.
choleskySolveMatWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
choleskySolveMatWith uplo a bMat =
  callADPrim
    (choleskySolveMatADSpec @n @k @a uplo (choleskySolveMatWith @n uplo))
    ( \(HTCons a' (HTCons b' HTNil)) ->
        let fac = choleskyWith uplo a'
         in case uplo of
              LowerTri ->
                let y = solveTriangularLeft LowerTri NoTrans NonUnitDiag fac b'
                 in solveTriangularLeft LowerTri ConjTrans NonUnitDiag fac y
              UpperTri ->
                let y = solveTriangularLeft UpperTri ConjTrans NonUnitDiag fac b'
                 in solveTriangularLeft UpperTri NoTrans NonUnitDiag fac y
    )
    (HTCons a (HTCons bMat HTNil))

-- | Solve SPD \/ HPD multi-RHS system @A X = B@ via lower-triangular Cholesky
-- solve with transparent IR + implicit AD boundary.
choleskySolveMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
choleskySolveMat = choleskySolveMatWith LowerTri

-- | Solve SPD \/ HPD linear system @A x = b@ reading only the triangle
-- selected by 'TriUplo' (transparent IR + implicit AD boundary).
choleskySolveWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
choleskySolveWith uplo a b =
  reshapeTab @n (choleskySolveMatWith uplo a (reshapeTab @(IxProd n (IxFin 1)) b))

-- | Solve SPD \/ HPD linear system @A x = b@ via lower-triangular Cholesky
-- solve (transparent IR + implicit AD boundary).
choleskySolve ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a)
choleskySolve = choleskySolveWith LowerTri

-- | Inverse quadratic form @x^T A^{-1} x@ (real) or @x^H A^{-1} x@ (complex,
-- returning @RealPart a@) for an SPD\/HPD matrix @A@ (reading the triangle
-- selected by 'TriUplo') and vector @x@.
--
-- Expressed transparently in high-level IR ('choleskyWith' + triangular solve +
-- squared-norm reduction) wrapped in an 'NAnnotate' custom-AD boundary
-- ('callADPrim'), emitting ONLY 1 scalar (@IxUnit@) onto the AD tape with
-- JVP\/VJP\/HVP\/DOF derived automatically via 'stationaryValueSpec'.
invQuadFormWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Expr (RealPart a)
invQuadFormWith uplo a x =
  callADPrim
    (invQuadFormADSpec @n @a uplo (choleskySolveMatWith @n uplo))
    ( \(HTCons a' (HTCons x' HTNil)) ->
        let fac = choleskyWith uplo a'
            y = case uplo of
              LowerTri -> solveTriangularVec LowerTri NoTrans NonUnitDiag fac x'
              UpperTri -> solveTriangularVec UpperTri ConjTrans NonUnitDiag fac x'
         in forIx @IxUnit (\_ -> sumIx @n (\i -> magSqRealAny (y ! i)))
    )
    (HTCons a (HTCons x HTNil))
    ! IxUnit

-- | Lower-triangular inverse quadratic form @x^T A^{-1} x@ (real) or
-- @x^H A^{-1} x@ (complex) for SPD\/HPD @A@.
invQuadForm ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Expr (RealPart a)
invQuadForm = invQuadFormWith LowerTri

-- | General (non-symmetric) inverse bilinear form @x^T A^{-1} y@ (real) or
-- @x^H A^{-1} y@ (complex) for an invertible matrix @A@ and vectors @x, y@.
--
-- Expressed transparently in high-level IR ('luFactor' + 'luSolve' + 'vdot')
-- wrapped in 'callADPrim', emitting ONLY 1 scalar (@IxUnit@) onto the AD tape
-- and differentiating via saddle-point 'stationaryValueSpec'.
invBilinearForm ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  Tab n (Expr a) ->
  Expr a
invBilinearForm a x y =
  callADPrim
    (invBilinearFormADSpec @n @a (solveLinearMat @n))
    ( \(HTCons a' (HTCons x' (HTCons y' HTNil))) ->
        let (luP, perm) = luFactor a'
            z = luSolve luP perm y'
         in forIx @IxUnit (\_ -> vdot x' z)
    )
    (HTCons a (HTCons x (HTCons y HTNil)))
    ! IxUnit

-- | Matrix inverse quadratic form @B^H A^{-1} B :: k × k@ for SPD\/HPD
-- @A :: n × n@ (reading the triangle selected by 'TriUplo') and @B :: n × k@.
--
-- Expressed transparently in high-level IR ('choleskyWith' + single triangular
-- solve + BLIS 'matmul' @Y^H Y@) wrapped in 'callADPrim', emitting ONLY
-- @Q (k × k)@ onto the AD tape.
invQuadFormMatWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd k k) (Expr a)
invQuadFormMatWith uplo a bMat =
  callADPrim
    (invQuadFormMatADSpec @n @k @a uplo (choleskySolveMatWith @n uplo))
    ( \(HTCons a' (HTCons b' HTNil)) ->
        let fac = choleskyWith uplo a'
            y = case uplo of
              LowerTri -> solveTriangularLeft LowerTri NoTrans NonUnitDiag fac b'
              UpperTri -> solveTriangularLeft UpperTri ConjTrans NonUnitDiag fac b'
            yH = forIx @(IxProd k n) (\(IxPair j i) -> conjAny (y ! IxPair i j))
         in matmul yH y
    )
    (HTCons a (HTCons bMat HTNil))

-- | Lower-triangular matrix inverse quadratic form @B^H A^{-1} B@.
invQuadFormMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd k k) (Expr a)
invQuadFormMat = invQuadFormMatWith LowerTri

-- | Scalar trace inverse quadratic form @tr(B^H A^{-1} B) = ||L^{-1} B||_F^2@
-- for SPD\/HPD @A :: n × n@ and @B :: n × k@, expressed transparently in
-- high-level IR wrapped in 'callADPrim' (emitting ONLY 1 scalar onto the AD
-- tape).
traceInvQuadFormWith ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Expr (RealPart a)
traceInvQuadFormWith uplo a bMat =
  callADPrim
    (traceInvQuadFormADSpec @n @k @a uplo (choleskySolveMatWith @n uplo))
    ( \(HTCons a' (HTCons b' HTNil)) ->
        let fac = choleskyWith uplo a'
            y = case uplo of
              LowerTri -> solveTriangularLeft LowerTri NoTrans NonUnitDiag fac b'
              UpperTri -> solveTriangularLeft UpperTri ConjTrans NonUnitDiag fac b'
         in forIx @IxUnit (\_ -> sumIx @(IxProd n k) (\ij -> magSqRealAny (y ! ij)))
    )
    (HTCons a (HTCons bMat HTNil))
    ! IxUnit

-- | Lower-triangular scalar trace inverse quadratic form @tr(B^H A^{-1} B)@.
traceInvQuadForm ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Expr (RealPart a)
traceInvQuadForm = traceInvQuadFormWith LowerTri

-- | Log-determinant @log det(A) = 2 sum_i log(Re(L_{ii}))@ for SPD\/HPD
-- @A :: n × n@, expressed transparently in high-level IR ('choleskyWith' +
-- diagonal log sum) wrapped in 'callADPrim' (emitting ONLY 1 scalar onto the
-- AD tape; Merkle-shares @choleskyWith uplo A@ with sibling SPD solvers).
logdetSPDWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Expr (RealPart a)
logdetSPDWith uplo a =
  callADPrim
    (logdetSPDADSpec @n @a uplo (choleskySolveMatWith @n uplo))
    ( \(HTCons a' HTNil) ->
        let fac = choleskyWith uplo a'
         in forIx @IxUnit (\_ -> 2 * sumIx @n (\i -> log (realPartAny (fac ! IxPair i i))))
    )
    (HTCons a HTNil)
    ! IxUnit

-- | Lower-triangular log-determinant @log det(A)@ for SPD\/HPD @A@.
logdetSPD ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Expr (RealPart a)
logdetSPD = logdetSPDWith LowerTri

-- | Gaussian\/GP log-likelihood core returning @(log det(A), x^H A^{-1} x)@
-- from a SINGLE Merkle-shared Cholesky factorization in transparent high-level
-- IR wrapped in 'callADPrim2' (emitting ONLY 2 scalars onto the AD tape).
logdetAndInvQuadFormWith ::
  forall n a.
  (IxSet n, LinalgScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab n (Expr a) ->
  (Expr (RealPart a), Expr (RealPart a))
logdetAndInvQuadFormWith uplo a x =
  let (ldTab, qTab) =
        callADPrim2
          (logdetAndInvQuadFormADSpec @n @a uplo (choleskySolveMatWith @n uplo))
          ( \(HTCons a' (HTCons x' HTNil)) ->
              let fac = choleskyWith uplo a'
                  ldT = forIx @IxUnit (\_ -> 2 * sumIx @n (\i -> log (realPartAny (fac ! IxPair i i))))
                  y = case uplo of
                    LowerTri -> solveTriangularVec LowerTri NoTrans NonUnitDiag fac x'
                    UpperTri -> solveTriangularVec UpperTri ConjTrans NonUnitDiag fac x'
                  qT = forIx @IxUnit (\_ -> sumIx @n (\i -> magSqRealAny (y ! i)))
               in (ldT, qT)
          )
          (HTCons a (HTCons x HTNil))
   in (ldTab ! IxUnit, qTab ! IxUnit)

-- | Lower-triangular @(log det(A), x^H A^{-1} x)@ for SPD\/HPD @A@.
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
  let nm = "blis_getrf_" <> scalarName (Proxy @a)
   in callKernelADRule2
        nm
        (luFactorADRule @n @a luFactor trsm)
        (\(HTCons a' HTNil) -> luFactorBlockedST a')
        (HTCons a HTNil)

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

-- | Multi-RHS dense linear solve @A X = B@ via blocked LU factorization with
-- partial pivoting in transparent high-level IR ('luFactor' + 'luSolveMat')
-- wrapped in 'callADPrim'.
--
-- Emits ONLY @X :: n × k@ onto the AD tape and differentiates via the Implicit
-- Function Theorem ('solveLinearMatADSpec') without differentiating through LU.
solveLinearMat ::
  forall n k a.
  (IxSet n, IxSet k, LinalgScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n k) (Expr a) ->
  Tab (IxProd n k) (Expr a)
solveLinearMat a bMat =
  callADPrim
    (solveLinearMatADSpec @n @k @a (solveLinearMat @n))
    ( \(HTCons a' (HTCons b' HTNil)) ->
        let (luP, perm) = luFactor a'
         in luSolveMat luP perm b'
    )
    (HTCons a (HTCons bMat HTNil))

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
  let nm = "blis_eigh_" <> scalarName (Proxy @a)
   in callKernelADRule2
        nm
        (eighADRule @n @a eigh)
        (\(HTCons a' HTNil) -> eighBlockedST a')
        (HTCons a HTNil)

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
  let nm = "blis_eigvalsh_" <> scalarName (Proxy @a)
   in callKernelADRule1
        nm
        (eigvalshADRule @n @a eigh)
        (\(HTCons a' HTNil) -> eigvalshBlockedST a')
        (HTCons a HTNil)

--------------------------------------------------------------------------------
-- 9. Matrix-Free Conjugate Gradient, Block-CG & GP Hutchinson Surrogate
--------------------------------------------------------------------------------

-- | Packed state index set @(x, r, p)@ for 'cgStepMatrixFree' (compatible with
-- 'Janus.Tensor.Pack.iterateStepC' \/ 'Janus.Tensor.Pack.iterateStepCUDA').
type CGStateIx i = IxSum i (IxSum i i)

-- | Packed state index set @(X, R, P)@ for 'blockCGStepMatrixFree' (compatible
-- with 'Janus.Tensor.Pack.iterateStepC' \/ 'Janus.Tensor.Pack.iterateStepCUDA').
type BlockCGStateIx i p = IxSum (IxProd i p) (IxSum (IxProd i p) (IxProd i p))

packIxSum2 ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a) =>
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  Tab (IxSum i j) (Expr a)
packIxSum2 t1 t2 =
  let n1 = ixSizeExpr (six @i)
   in forIx @(IxSum i j) $ \(IxOrd o) ->
        select (o .< n1) (t1 ! IxOrd o) (t2 ! IxOrd (o - n1))

-- | Matrix-free Conjugate Gradient solver for symmetric positive definite
-- linear operators @A x = b@ in strictly @O(|i|)@ memory (never materializes
-- @A@). Runs up to @maxIters@ iterations inside 'TensorST' with early stopping
-- once @||r||^2 <= tol^2 * ||b||^2@.
--
-- Composes directly with symbolic kernel operators such as
-- @matvec (rbfMat x logSn)@ or @\\v -> forIx (\\i -> sumIx (\\j -> ...))@.
cgSolveMatrixFree ::
  forall i a.
  (IxSet i, TensorScalar a, Fractional a, Ord a, Show a) =>
  Int ->
  Expr a ->
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
cgSolveMatrixFree maxIters tol applyA b =
  runTensorST $ do
    xM <- newMTab (forIx @i (const (lit 0)))
    rM <- newMTab b
    pM <- newMTab b
    apM <- newMTab (forIx @i (const (lit 0)))
    rrRef <- newTRef (lit (0 :: a))
    sumST @i rrRef (\k -> let rk = liveMTab rM ! k in rk * rk)
    bNormSqRef <- newTRef (lit (0 :: a))
    sumST @i bNormSqRef (\k -> let bk = b ! k in bk * bk)
    bNormSq <- readTRef bNormSqRef
    let tolSq = tol * tol * bNormSq
    pApRef <- newTRef (lit (0 :: a))
    rrNewRef <- newTRef (lit (0 :: a))
    iterRef <- newTRef (lit (0 :: Int64))
    whileSTM
      (pure ((peekTRef iterRef .< lit (fromIntegral (max 0 maxIters))) .&& (peekTRef rrRef .> tolSq)))
      $ do
        let ap = applyA (liveMTab pM)
        parForST_ @i $ \k -> writeMTab apM k (ap ! k)
        sumST @i pApRef (\k -> (liveMTab pM ! k) * (liveMTab apM ! k))
        pAp <- readTRef pApRef
        rrOld <- readTRef rrRef
        let alpha = select (pAp .> lit 0) (rrOld / pAp) (lit 0)
        parForST_ @i $ \k -> do
          xk <- readMTab xM k
          pk <- readMTab pM k
          writeMTab xM k (xk + alpha * pk)
          rk <- readMTab rM k
          apk <- readMTab apM k
          writeMTab rM k (rk - alpha * apk)
        sumST @i rrNewRef (\k -> let rk = liveMTab rM ! k in rk * rk)
        rrNew <- readTRef rrNewRef
        let beta = select (rrOld .> lit 0) (rrNew / rrOld) (lit 0)
        parForST_ @i $ \k -> do
          rk <- readMTab rM k
          pk <- readMTab pM k
          writeMTab pM k (rk + beta * pk)
        writeTRef rrRef rrNew
        modifyTRef iterRef (+ lit 1)
    freezeMTab xM

-- | Matrix-free multi-RHS (simultaneous Block-CG) solver for @A X = B@ across
-- @|p|@ right-hand sides in strictly @O(|i| * |p|)@ memory, calling
-- @applyA@ ONCE per iteration across all @|p|@ search directions.
--
-- Maintains independent per-column step sizes @alpha_p, beta_p@ (freezing
-- columns individually as they converge) and stops early once total squared
-- residual satisfies @sum_p ||r_p||^2 <= tol^2 * sum_p ||b_p||^2@.
blockCGSolveMatrixFree ::
  forall i p a.
  (IxSet i, IxSet p, TensorScalar a, Fractional a, Ord a, Show a) =>
  Int ->
  Expr a ->
  (Tab (IxProd i p) (Expr a) -> Tab (IxProd i p) (Expr a)) ->
  Tab (IxProd i p) (Expr a) ->
  Tab (IxProd i p) (Expr a)
blockCGSolveMatrixFree maxIters tol applyA bMat =
  runTensorST $ do
    xM <- newMTab (forIx @(IxProd i p) (const (lit 0)))
    rM <- newMTab bMat
    pM <- newMTab bMat
    apM <- newMTab (forIx @(IxProd i p) (const (lit 0)))
    rrOldM <- newMTab (forIx @p (\q -> sumIx @i (\k -> let v = bMat ! IxPair k q in v * v)))
    pApM <- newMTab (forIx @p (const (lit 0)))
    rrNewM <- newMTab (forIx @p (const (lit 0)))
    alphaM <- newMTab (forIx @p (const (lit 0)))
    betaM <- newMTab (forIx @p (const (lit 0)))
    bTotRef <- newTRef (lit (0 :: a))
    sumST @p bTotRef (\q -> liveMTab rrOldM ! q)
    bTot <- readTRef bTotRef
    let tolSqTot = tol * tol * bTot
    rrTotRef <- newTRef bTot
    iterRef <- newTRef (lit (0 :: Int64))
    whileSTM
      (pure ((peekTRef iterRef .< lit (fromIntegral (max 0 maxIters))) .&& (peekTRef rrTotRef .> tolSqTot)))
      $ do
        let ap = applyA (liveMTab pM)
        parForST_ @(IxProd i p) $ \ip -> writeMTab apM ip (ap ! ip)
        parForST_ @p $ \q -> do
          let pAp = sumIx @i (\k -> (liveMTab pM ! IxPair k q) * (liveMTab apM ! IxPair k q))
          writeMTab pApM q pAp
          rrOld <- readMTab rrOldM q
          writeMTab alphaM q (select (pAp .> lit 0) (rrOld / pAp) (lit 0))
        parForST_ @(IxProd i p) $ \ip@(IxPair _ q) -> do
          aQ <- readMTab alphaM q
          xk <- readMTab xM ip
          pk <- readMTab pM ip
          writeMTab xM ip (xk + aQ * pk)
          rk <- readMTab rM ip
          apk <- readMTab apM ip
          writeMTab rM ip (rk - aQ * apk)
        parForST_ @p $ \q -> do
          let rrNew = sumIx @i (\k -> let rk = liveMTab rM ! IxPair k q in rk * rk)
          writeMTab rrNewM q rrNew
          rrOld <- readMTab rrOldM q
          writeMTab betaM q (select (rrOld .> lit 0) (rrNew / rrOld) (lit 0))
          writeMTab rrOldM q rrNew
        parForST_ @(IxProd i p) $ \ip@(IxPair _ q) -> do
          bQ <- readMTab betaM q
          rk <- readMTab rM ip
          pk <- readMTab pM ip
          writeMTab pM ip (rk + bQ * pk)
        sumST @p rrTotRef (\q -> liveMTab rrOldM ! q)
        modifyTRef iterRef (+ lit 1)
    freezeMTab xM

-- | Construct the initial packed CG state @(x = 0, r = b, p = b)@ for
-- 'cgStepMatrixFree' and 'Janus.Tensor.Pack.iterateStepC' \/ 'Janus.Tensor.Pack.iterateStepCUDA'.
cgInitState ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab (CGStateIx i) (Expr a)
cgInitState b =
  packIxSum2 (forIx @i (const (lit 0))) (packIxSum2 b b)

-- | Extract the solution vector @x@ from a packed 'CGStateIx' state.
cgExtractSolution ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  Tab (CGStateIx i) (Expr a) ->
  Tab i (Expr a)
cgExtractSolution st = forIx @i (\k -> st ! IxInL k)

-- | Pure single-iteration matrix-free CG step returning @(nextState, ||r_new||^2)@.
--
-- Designed to pass directly to 'Janus.Tensor.Pack.iterateStepC',
-- 'Janus.Tensor.Pack.iterateStepCUDA', 'Janus.Tensor.Pack.iterateStepIO', or
-- 'Janus.Tensor.Pack.iterateStepCUDAIO': every iteration runs through the full
-- ILP + KeOps 2D tiling + AVX2\/SLEEF + CUDA @__shared__@ pipeline in a single
-- compiled grid launch with @O(1)@ pointer ping-pong and zero @O(N^2)@ memory.
cgStepMatrixFree ::
  forall i a.
  (IxSet i, TensorScalar a, Fractional a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab (CGStateIx i) (Expr a) ->
  Tab (IxSum (CGStateIx i) IxUnit) (Expr a)
cgStepMatrixFree applyA st =
  let x = forIx @i (\k -> st ! IxInL k)
      r = forIx @i (\k -> st ! IxInR (IxInL k))
      p = forIx @i (\k -> st ! IxInR (IxInR k))
      ap = letTab (applyA p)
      rrOld = dot r r
      pAp = dot p ap
      alpha = select (pAp .> lit 0) (rrOld / pAp) (lit 0)
      xNext = forIx @i (\k -> (x ! k) + alpha * (p ! k))
      rNext = letTab (forIx @i (\k -> (r ! k) - alpha * (ap ! k)))
      rrNew = dot rNext rNext
      beta = select (rrOld .> lit 0) (rrNew / rrOld) (lit 0)
      pNext = forIx @i (\k -> (rNext ! k) + beta * (p ! k))
      stNext = packIxSum2 xNext (packIxSum2 rNext pNext)
      diagTab = forIx @IxUnit (const rrNew)
   in packIxSum2 stNext diagTab

-- | Construct the initial packed Block-CG state @(X = 0, R = B, P = B)@ for
-- 'blockCGStepMatrixFree' and 'Janus.Tensor.Pack.iterateStepC' \/ 'Janus.Tensor.Pack.iterateStepCUDA'.
blockCGInitState ::
  forall i p a.
  (IxSet i, IxSet p, TensorScalar a, Num a, Show a) =>
  Tab (IxProd i p) (Expr a) ->
  Tab (BlockCGStateIx i p) (Expr a)
blockCGInitState bMat =
  packIxSum2 (forIx @(IxProd i p) (const (lit 0))) (packIxSum2 bMat bMat)

-- | Extract the solution matrix @X@ from a packed 'BlockCGStateIx' state.
blockCGExtractSolution ::
  forall i p a.
  (IxSet i, IxSet p, TensorScalar a) =>
  Tab (BlockCGStateIx i p) (Expr a) ->
  Tab (IxProd i p) (Expr a)
blockCGExtractSolution st = forIx @(IxProd i p) (\ip -> st ! IxInL ip)

-- | Pure single-iteration matrix-free Block-CG step returning
-- @(nextState, sum_p ||r_p^{new}||^2)@.
--
-- Passing this step to 'Janus.Tensor.Pack.iterateStepC' or
-- 'Janus.Tensor.Pack.iterateStepCUDA' compiles @applyA pMat@ through the full
-- Multi-RHS KeOps 2D tiled pipeline (evaluating @K(x_i, x_j)@ **once** per
-- @(i, j)@ pair across all @|p|@ RHS columns, using transposed-L1 AVX2\/SLEEF
-- on CPU and @__shared__@ + unrolled register accumulators on CUDA!).
blockCGStepMatrixFree ::
  forall i p a.
  (IxSet i, IxSet p, TensorScalar a, Fractional a, Ord a, Show a) =>
  (Tab (IxProd i p) (Expr a) -> Tab (IxProd i p) (Expr a)) ->
  Tab (BlockCGStateIx i p) (Expr a) ->
  Tab (IxSum (BlockCGStateIx i p) IxUnit) (Expr a)
blockCGStepMatrixFree applyA st =
  let xMat = forIx @(IxProd i p) (\ip -> st ! IxInL ip)
      rMat = forIx @(IxProd i p) (\ip -> st ! IxInR (IxInL ip))
      pMat = forIx @(IxProd i p) (\ip -> st ! IxInR (IxInR ip))
      apMat = letTab (applyA pMat)
      rrOldV = letTab (forIx @p (\q -> sumIx @i (\k -> let rk = rMat ! IxPair k q in rk * rk)))
      pApV = letTab (forIx @p (\q -> sumIx @i (\k -> (pMat ! IxPair k q) * (apMat ! IxPair k q))))
      alphaV = letTab (forIx @p (\q -> let d = pApV ! q in select (d .> lit 0) ((rrOldV ! q) / d) (lit 0)))
      xNext = forIx @(IxProd i p) (\ip@(IxPair _ q) -> (xMat ! ip) + (alphaV ! q) * (pMat ! ip))
      rNext = letTab (forIx @(IxProd i p) (\ip@(IxPair _ q) -> (rMat ! ip) - (alphaV ! q) * (apMat ! ip)))
      rrNewV = letTab (forIx @p (\q -> sumIx @i (\k -> let rk = rNext ! IxPair k q in rk * rk)))
      betaV = letTab (forIx @p (\q -> let d = rrOldV ! q in select (d .> lit 0) ((rrNewV ! q) / d) (lit 0)))
      pNext = forIx @(IxProd i p) (\ip@(IxPair _ q) -> (rNext ! ip) + (betaV ! q) * (pMat ! ip))
      stNext = packIxSum2 xNext (packIxSum2 rNext pNext)
      rrTot = sumIx @p (\q -> rrNewV ! q)
      diagTab = forIx @IxUnit (const rrTot)
   in packIxSum2 stNext diagTab

-- | Matrix-free stochastic trace surrogate for Gaussian Process negative
-- marginal log-likelihood gradients (Gardner et al. 2018 \/ GPyTorch \/ KeOps):
--
-- Given pre-solved @alpha ≈ K(theta)^{-1} y@ and probe solves
-- @W ≈ K(theta)^{-1} Z@ (treated as constants w.r.t. @theta@), differentiating
--
-- @
--   surrogate(theta) = -0.5 * dot alpha (applyK alpha)
--                    + (0.5 / |p|) * sum_{i,q} W[i,q] * (applyKMat Z)[i,q]
-- @
--
-- with 'Janus.Tensor.AD.grad' yields an unbiased Hutchinson estimator of
-- @d\/dtheta [ 0.5 * y^T K^{-1} y + 0.5 * log det K ]@ using strictly
-- @O(|i| * |p|)@ memory in both the forward and reverse-mode AD passes!
gpHutchinsonSurrogateNLL ::
  forall i p a.
  (IxSet i, IxSet p, TensorScalar a, Fractional a, Show a) =>
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  (Tab (IxProd i p) (Expr a) -> Tab (IxProd i p) (Expr a)) ->
  Tab i (Expr a) ->
  Tab (IxProd i p) (Expr a) ->
  Tab (IxProd i p) (Expr a) ->
  Expr a
gpHutchinsonSurrogateNLL applyK applyKMat alpha zProbes wSolves =
  let ka = applyK alpha
      kz = applyKMat zProbes
      invP = lit (1 :: a) / castT (ixSizeExpr (six @p))
      dataTerm = lit (-0.5) * dot alpha ka
      traceTerm = lit 0.5 * invP * sumIx @(IxProd i p) (\ip -> (wSolves ! ip) * (kz ! ip))
   in dataTerm + traceTerm
