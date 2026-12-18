{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Analytic forward-mode (JVP) and reverse-mode (VJP) differentiation rules
-- for the BLIS\/LAPACK dense linear algebra kernels in "Janus.Tensor.Linalg":
--
-- * Triangular linear solve ('trsmADRule') across all 12 real\/complex flag
--   combinations @(SideLeft | SideRight) × (LowerTri | UpperTri) × (NoTrans | Trans | ConjTrans) × (NonUnitDiag | UnitDiag)@.
-- * Cholesky factorization ('choleskyADRule') for both 'LowerTri' (\(L L^H = A\))
--   and 'UpperTri' (\(U^H U = A\)).
-- * LU factorization with partial pivoting ('luFactorADRule') returning
--   @(LU, perm :: Int64)@.
-- * Symmetric \/ Hermitian eigensolver ('eighADRule', 'eigvalshADRule').
--
-- Every rule supports @Float@, @Double@, @Complex Float@, and @Complex Double@
-- under the Wirtinger Euclidean inner product \(\langle X, Y \rangle = \operatorname{Re}\operatorname{tr}(X^H Y)\),
-- reuses primal factorizations via Merkle SHA-256 sharing, and expresses its
-- derivatives in terms of differentiable 'Tab' / 'trsm' / BLIS 'NContract'
-- operations so higher-order AD ('hvp', 'hessian') works automatically.
module Janus.Tensor.AD.Linalg
  ( trsmADRule,
    choleskyADRule,
    choleskySolveMatADSpec,
    solveLinearMatADSpec,
    invQuadFormADSpec,
    invBilinearFormADSpec,
    invQuadFormMatADSpec,
    traceInvQuadFormADSpec,
    logdetSPDADSpec,
    logdetAndInvQuadFormADSpec,
    luFactorADRule,
    eighADRule,
    eigvalshADRule,
  )
where

import Data.Complex (Complex)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Implicit
  ( BatchLinSolver (..),
    ImplicitSpec (..),
    StationaryDOFSpec (..),
    StationarySpec (..),
    implicitDiffSpec,
    stationaryValueSpec,
  )
import Janus.Tensor.AD.Prim
  ( ADPrimSpec (..),
    TypedDOFRule (..),
    dofHAt,
    mkADPrimSpec,
    withTypedDOF,
  )
import Janus.Tensor.AD.Types
  ( CustomKernelADRule (..),
    SomeRawNodeAny (..),
    isZeroRawNode,
    rawNodeToTab,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( RealPart,
    StandardSR,
    Sum (..),
    TensorScalar,
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    conjT,
    forIx,
    ixOrd,
    mkComplexT,
    realPartT,
    reshapeTab,
    select,
    sumIx,
    (!),
    (.<),
    (.<=),
    (.==),
    (.>),
    (.>=),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR
  ( ContractOperand (..),
    ContractSpec (..),
    Expr,
    RawNode,
    Tab,
    buildNode,
    materialize,
    mkContract,
    rawNodeShape,
  )
import Janus.Tensor.Index (IxFin, IxKind (..), IxSet (..), SIx (..), eqSIx, sixFlatDims)
import Janus.Tensor.Lower.CPU.BLIS (TriDiag (..), TriSide (..), TriTrans (..), TriUplo (..))
import Janus.Tensor.ST (accumWrite, parForAccum, runAccumAdd)

--------------------------------------------------------------------------------
-- 1. Real / Complex Matrix Helpers (Zero-Overhead on Real Scalars)
--------------------------------------------------------------------------------

withLinalgDict ::
  forall a r.
  (TensorScalar a) =>
  ( ( Floating a,
      Show a,
      TensorScalar (RealPart a),
      Floating (RealPart a),
      Ord (RealPart a),
      Show (RealPart a),
      TensorSemiring StandardSR a
    ) =>
    r
  ) ->
  r
withLinalgDict k =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> k
    (_, Just Refl, _, _) -> k
    (_, _, Just Refl, _) -> k
    (_, _, _, Just Refl) -> k
    _ -> error "Janus.Tensor.AD.Linalg: unsupported scalar type"

conjExprA :: forall a. (TensorScalar a) => Expr a -> Expr a
conjExprA e =
  case (eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _) -> conjT e
    (_, Just Refl) -> conjT e
    _ -> e

realDiagExprA :: forall a. (TensorScalar a) => Expr a -> Expr a
realDiagExprA e =
  case (eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _) -> mkComplexT (realPartT e) 0
    (_, Just Refl) -> mkComplexT (realPartT e) 0
    _ -> e

realPartExprA :: forall a. (TensorScalar a) => Expr a -> Expr (RealPart a)
realPartExprA e =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> e
    (_, Just Refl, _, _) -> e
    (_, _, Just Refl, _) -> realPartT e
    (_, _, _, Just Refl) -> realPartT e
    _ -> error "realPartExprA: unsupported scalar"

liftRealExprA :: forall a. (TensorScalar a) => Expr (RealPart a) -> Expr a
liftRealExprA r =
  case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
    (Just Refl, _, _, _) -> r
    (_, Just Refl, _, _) -> r
    (_, _, Just Refl, _) -> mkComplexT r 0
    (_, _, _, Just Refl) -> mkComplexT r 0
    _ -> error "liftRealExprA: unsupported scalar"

eighDegEps :: forall a. (TensorScalar a, TensorScalar (RealPart a), Floating (RealPart a), Show (RealPart a)) => Expr (RealPart a)
eighDegEps =
  case (eqT @a @Float, eqT @a @(Complex Float)) of
    (Just Refl, _) -> 1.0e-6
    (_, Just Refl) -> 1.0e-6
    _ -> 1.0e-12

-- | Emit an optimal BLIS 'NContract' matrix multiplication @A (m x k) * B (k x n) -> C (m x n)@.
matMulAD ::
  forall m k n a.
  (IxSet m, IxSet k, IxSet n, TensorScalar a, TensorSemiring StandardSR a) =>
  Tab (IxProd m k) (Expr a) ->
  Tab (IxProd k n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
matMulAD a b =
  let aNode = buildNode (materialize a)
      bNode = buildNode (materialize b)
      mDs = sixFlatDims (six @m)
      kDs = sixFlatDims (six @k)
      nDs = sixFlatDims (six @n)
      mLs = [0 .. length mDs - 1]
      kStart = length mDs
      kLs = [kStart .. kStart + length kDs - 1]
      nStart = kStart + length kDs
      nLs = [nStart .. nStart + length nDs - 1]
      verts = Map.fromList (zip mLs mDs <> zip kLs kDs <> zip nLs nDs)
      spec =
        ContractSpec
          { csOutShape = SIxProd (six @m) (six @n),
            csOutLabels = mLs <> nLs,
            csVertices = verts,
            csOperands =
              [ ContractOperand aNode (mLs <> kLs),
                ContractOperand bNode (kLs <> nLs)
              ]
          }
   in rawNodeToTab (mkContract (someSemiring @StandardSR @a) spec)

matTransAD ::
  forall m n a.
  (IxSet m, IxSet n, TensorScalar a) =>
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd n m) (Expr a)
matTransAD a = forIx @(IxProd n m) (\(IxPair j i) -> a ! IxPair i j)

matConjTAD ::
  forall m n a.
  (IxSet m, IxSet n, TensorScalar a) =>
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd n m) (Expr a)
matConjTAD a = forIx @(IxProd n m) (\(IxPair j i) -> conjExprA (a ! IxPair i j))

matConjAD ::
  forall m n a.
  (IxSet m, IxSet n, TensorScalar a) =>
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
matConjAD a = forIx @(IxProd m n) (\ij -> conjExprA (a ! ij))

matNegAD ::
  forall m n a.
  (IxSet m, IxSet n, Num a, TensorScalar a, Show a) =>
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
matNegAD a = forIx @(IxProd m n) (\ij -> negate (a ! ij))

matSubAD ::
  forall m n a.
  (IxSet m, IxSet n, Num a, TensorScalar a, Show a) =>
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a) ->
  Tab (IxProd m n) (Expr a)
matSubAD a b = forIx @(IxProd m n) (\ij -> (a ! ij) - (b ! ij))

-- | Mask a square matrix to its active triangle (and zero diagonal when 'UnitDiag').
maskTriAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  TriUplo ->
  TriDiag ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
maskTriAD uplo diag m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
        keep = case (uplo, diag) of
          (LowerTri, NonUnitDiag) -> oj .<= oi
          (LowerTri, UnitDiag) -> oj .< oi
          (UpperTri, NonUnitDiag) -> oj .>= oi
          (UpperTri, UnitDiag) -> oj .> oi
     in select keep (m ! IxPair i j) 0

applyOpAD ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriTrans ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
applyOpAD NoTrans m = m
applyOpAD Trans m = matTransAD m
applyOpAD ConjTrans m = matConjTAD m

-- | @phi_lower(M)@: strictly lower triangle of @M@ + @0.5 * Re(diag(M))@.
phiLowerAD ::
  forall n a.
  (IxSet n, TensorScalar a, Fractional a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
phiLowerAD m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
        v = m ! IxPair i j
     in select (oj .< oi) v (select (oj .== oi) (0.5 * realDiagExprA v) 0)

-- | @phi_upper(M)@: strictly upper triangle of @M@ + @0.5 * Re(diag(M))@.
phiUpperAD ::
  forall n a.
  (IxSet n, TensorScalar a, Fractional a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
phiUpperAD m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
        v = m ! IxPair i j
     in select (oj .> oi) v (select (oj .== oi) (0.5 * realDiagExprA v) 0)

-- | Symmetrize\/Hermitianize from the lower triangle (with real diagonal),
-- matching kernels that read ONLY the lower triangle of their input.
symFromLowerAD ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
symFromLowerAD m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
     in select
          (oj .< oi)
          (m ! IxPair i j)
          (select (oj .== oi) (realDiagExprA (m ! IxPair i j)) (conjExprA (m ! IxPair j i)))

-- | Symmetrize\/Hermitianize from the upper triangle (with real diagonal).
symFromUpperAD ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
symFromUpperAD m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
     in select
          (oj .> oi)
          (m ! IxPair i j)
          (select (oj .== oi) (realDiagExprA (m ! IxPair i j)) (conjExprA (m ! IxPair j i)))

-- | Adjoint of 'symFromLowerAD': @diag(Re(S)) + strictTril(S + S^H)@ (zeros in
-- strict upper triangle). Exact for BOTH unconstrained and Hermitian perturbations!
trilSymAdjointAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
trilSymAdjointAD s =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
     in select
          (oj .< oi)
          ((s ! IxPair i j) + conjExprA (s ! IxPair j i))
          (select (oj .== oi) (realDiagExprA (s ! IxPair i j)) 0)

-- | Adjoint of 'symFromUpperAD': @diag(Re(S)) + strictTriu(S + S^H)@.
triuSymAdjointAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
triuSymAdjointAD s =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    let oi = ixOrd i
        oj = ixOrd j
     in select
          (oj .> oi)
          ((s ! IxPair i j) + conjExprA (s ! IxPair j i))
          (select (oj .== oi) (realDiagExprA (s ! IxPair i j)) 0)

strictTrilAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
strictTrilAD m =
  forIx @(IxProd n n) (\(IxPair i j) -> select (ixOrd j .< ixOrd i) (m ! IxPair i j) 0)

unitLowerAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
unitLowerAD m =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    select (ixOrd j .< ixOrd i) (m ! IxPair i j) (select (ixOrd j .== ixOrd i) 1 0)

triuAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
triuAD m =
  forIx @(IxProd n n) (\(IxPair i j) -> select (ixOrd j .>= ixOrd i) (m ! IxPair i j) 0)

toRawBox :: (TensorScalar a) => Tab i (Expr a) -> SomeRawNodeAny
toRawBox t =
  let n = buildNode (materialize t)
   in SomeRawNodeAny (rawNodeShape n) n

--------------------------------------------------------------------------------
-- 2. TRSM Analytic AD Rule
--------------------------------------------------------------------------------

-- | Analytic JVP & VJP rule for @trsm side uplo trans diag a b@.
trsmADRule ::
  forall k m n a.
  (IxSet k, IxSet m, IxSet n, TensorScalar a) =>
  TriSide ->
  TriUplo ->
  TriTrans ->
  TriDiag ->
  -- | Primal @trsm@ constructor (parameterized over flags so AD can invoke
  -- adjoint solves and compose cleanly for higher-order AD!)
  ( forall k' m' n'.
    (IxSet k', IxSet m', IxSet n') =>
    TriSide ->
    TriUplo ->
    TriTrans ->
    TriDiag ->
    Tab (IxProd k' k') (Expr a) ->
    Tab (IxProd m' n') (Expr a) ->
    Tab (IxProd m' n') (Expr a)
  ) ->
  CustomKernelADRule
trsmADRule side uplo trans diag trsmFn =
  withLinalgDict @a $
    CustomKernelADRule
      { ckadJVP = \pIns dIns ->
          case (pIns, dIns) of
            ( [SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA), SomeRawNodeAny shB (nB :: RawNode VoidS shBK bB)],
              [SomeRawNodeAny shDA (nDA :: RawNode VoidS shDAK bDA), SomeRawNodeAny shDB (nDB :: RawNode VoidS shDBK bDB)]
              )
                | Just Refl <- eqT @a @bA,
                  Just Refl <- eqT @a @bB,
                  Just Refl <- eqT @a @bDA,
                  Just Refl <- eqT @a @bDB,
                  Just Refl <- eqSIx (SIxProd (six @k) (six @k)) shA,
                  Just Refl <- eqSIx (SIxProd (six @m) (six @n)) shB,
                  Just Refl <- eqSIx shA shDA,
                  Just Refl <- eqSIx shB shDB ->
                    let aTab = rawNodeToTab nA
                        bTab = rawNodeToTab nB
                        daTab = rawNodeToTab nDA
                        dbTab = rawNodeToTab nDB
                        xTab = trsmFn @k @m @n side uplo trans diag aTab bTab
                        opDA = applyOpAD trans (maskTriAD uplo diag daTab)
                        rhs :: Tab (IxProd m n) (Expr a)
                        rhs = case side of
                          SideLeft ->
                            case eqSIx (six @k) (six @m) of
                              Just Refl -> matSubAD dbTab (matMulAD opDA xTab)
                              Nothing -> error "trsmADRule(JVP): SideLeft dimension mismatch"
                          SideRight ->
                            case eqSIx (six @k) (six @n) of
                              Just Refl -> matSubAD dbTab (matMulAD xTab opDA)
                              Nothing -> error "trsmADRule(JVP): SideRight dimension mismatch"
                        dxTab = trsmFn @k @m @n side uplo trans diag aTab rhs
                     in [toRawBox dxTab]
            _ -> error "trsmADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ( [SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA), SomeRawNodeAny shB (nB :: RawNode VoidS shBK bB)],
              [SomeRawNodeAny shX (nBarX :: RawNode VoidS shXK bX)]
              )
                | Just Refl <- eqT @a @bA,
                  Just Refl <- eqT @a @bB,
                  Just Refl <- eqT @a @bX,
                  Just Refl <- eqSIx (SIxProd (six @k) (six @k)) shA,
                  Just Refl <- eqSIx (SIxProd (six @m) (six @n)) shB,
                  Just Refl <- eqSIx shB shX ->
                    let aTab = rawNodeToTab nA
                        bTab = rawNodeToTab nB
                        barX = rawNodeToTab nBarX
                        xTab = trsmFn @k @m @n side uplo trans diag aTab bTab
                        -- Solve op(A)^H * barB = barX (SideLeft) or barB * op(A)^H = barX (SideRight)
                        barB = case trans of
                          NoTrans -> trsmFn @k @m @n side uplo ConjTrans diag aTab barX
                          ConjTrans -> trsmFn @k @m @n side uplo NoTrans diag aTab barX
                          Trans -> matConjAD (trsmFn @k @m @n side uplo NoTrans diag aTab (matConjAD barX))
                        rawG :: Tab (IxProd k k) (Expr a)
                        rawG = case side of
                          SideLeft ->
                            case eqSIx (six @k) (six @m) of
                              Just Refl -> matNegAD (matMulAD barB (matConjTAD xTab))
                              Nothing -> error "trsmADRule(VJP): SideLeft dimension mismatch"
                          SideRight ->
                            case eqSIx (six @k) (six @n) of
                              Just Refl -> matNegAD (matMulAD (matConjTAD xTab) barB)
                              Nothing -> error "trsmADRule(VJP): SideRight dimension mismatch"
                        barA = maskTriAD uplo diag $ case trans of
                          NoTrans -> rawG
                          Trans -> matTransAD rawG
                          ConjTrans -> matConjTAD rawG
                     in [toRawBox barA, toRawBox barB]
            _ -> error "trsmADRule(VJP): arity or type mismatch"
      }

--------------------------------------------------------------------------------
-- 3. Cholesky (POTRF) Analytic AD Rule
--------------------------------------------------------------------------------

-- | Analytic JVP & VJP rule for @choleskyWith uplo a@.
choleskyADRule ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  (Tab (IxProd n n) (Expr a) -> Tab (IxProd n n) (Expr a)) -> -- primal choleskyWith uplo
  ( TriSide ->
    TriUplo ->
    TriTrans ->
    TriDiag ->
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n n) (Expr a)
  ) ->
  CustomKernelADRule
choleskyADRule uplo cholFn trsmFn =
  withLinalgDict @a $
    CustomKernelADRule
      { ckadJVP = \pIns dIns ->
          case (pIns, dIns) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode VoidS shDAK bDA)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bDA,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shDA ->
                  let aTab = rawNodeToTab nA
                      daTab = rawNodeToTab nDA
                      fac = cholFn aTab
                      dFac = case uplo of
                        LowerTri ->
                          let daH = symFromLowerAD daTab
                              t1 = trsmFn SideLeft LowerTri NoTrans NonUnitDiag fac daH
                              t2 = trsmFn SideRight LowerTri ConjTrans NonUnitDiag fac t1
                           in matMulAD fac (phiLowerAD t2)
                        UpperTri ->
                          let daH = symFromUpperAD daTab
                              t1 = trsmFn SideLeft UpperTri ConjTrans NonUnitDiag fac daH
                              t2 = trsmFn SideRight UpperTri NoTrans NonUnitDiag fac t1
                           in matMulAD (phiUpperAD t2) fac
                   in [toRawBox dFac]
            _ -> error "choleskyADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shL (nBarL :: RawNode VoidS shLK bL)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bL,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shL ->
                  let aTab = rawNodeToTab nA
                      barFac = rawNodeToTab nBarL
                      fac = cholFn aTab
                      barA = case uplo of
                        LowerTri ->
                          let p = phiLowerAD (matMulAD (matConjTAD fac) barFac)
                              t1 = trsmFn SideRight LowerTri NoTrans NonUnitDiag fac p
                              s = trsmFn SideLeft LowerTri ConjTrans NonUnitDiag fac t1
                           in trilSymAdjointAD s
                        UpperTri ->
                          let p = phiUpperAD (matMulAD barFac (matConjTAD fac))
                              t1 = trsmFn SideLeft UpperTri NoTrans NonUnitDiag fac p
                              s = trsmFn SideRight UpperTri ConjTrans NonUnitDiag fac t1
                           in triuSymAdjointAD s
                   in [toRawBox barA]
            _ -> error "choleskyADRule(VJP): arity or type mismatch"
      }

--------------------------------------------------------------------------------
-- 4. LU Decomposition (GETRF) Analytic AD Rule
--------------------------------------------------------------------------------

-- | Analytic JVP & VJP rule for multi-output @luFactor a -> (LU, perm :: Int64)@.
luFactorADRule ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  (Tab (IxProd n n) (Expr a) -> (Tab (IxProd n n) (Expr a), Tab n (Expr Int64))) -> -- primal luFactor
  ( TriSide ->
    TriUplo ->
    TriTrans ->
    TriDiag ->
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n n) (Expr a)
  ) ->
  CustomKernelADRule
luFactorADRule luFn trsmFn =
  withLinalgDict @a $
    CustomKernelADRule
      { ckadJVP = \pIns dIns ->
          case (pIns, dIns) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode VoidS shDAK bDA)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bDA,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shDA ->
                  let aTab = rawNodeToTab nA
                      daTab = rawNodeToTab nDA
                      (luTab, permTab) = luFn aTab
                      pDA = forIx @(IxProd n n) (\(IxPair i j) -> daTab ! IxPair (IxOrd (permTab ! i)) j)
                      t1 = trsmFn SideLeft LowerTri NoTrans UnitDiag luTab pDA
                      m = trsmFn SideRight UpperTri NoTrans NonUnitDiag luTab t1
                      lMat = unitLowerAD luTab
                      uMat = triuAD luTab
                      dL = matMulAD lMat (strictTrilAD m)
                      dU = matMulAD (triuAD m) uMat
                      dLU =
                        forIx @(IxProd n n) $ \(IxPair i j) ->
                          select (ixOrd j .< ixOrd i) (dL ! IxPair i j) (dU ! IxPair i j)
                      dPerm = zeroRawNode (six @n) :: RawNode VoidS n Int64
                   in [toRawBox dLU, SomeRawNodeAny (six @n) dPerm]
            _ -> error "luFactorADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], SomeRawNodeAny shLU (nBarLU :: RawNode VoidS shLUK bLU) : _)
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bLU,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shLU ->
                  let aTab = rawNodeToTab nA
                      barLU = rawNodeToTab nBarLU
                      (luTab, permTab) = luFn aTab
                      lMat = unitLowerAD luTab
                      uMat = triuAD luTab
                      barL = strictTrilAD barLU
                      barU = triuAD barLU
                      lhBarL = matMulAD (matConjTAD lMat) barL
                      barUUh = matMulAD barU (matConjTAD uMat)
                      kMat =
                        forIx @(IxProd n n) $ \(IxPair i j) ->
                          select (ixOrd j .< ixOrd i) (lhBarL ! IxPair i j) (barUUh ! IxPair i j)
                      t1 = trsmFn SideLeft LowerTri ConjTrans UnitDiag luTab kMat
                      gMat = trsmFn SideRight UpperTri ConjTrans NonUnitDiag luTab t1
                      -- Scatter P^T * G: row perm[i] receives row i of G
                      barA :: Tab (IxProd n n) (Expr a)
                      barA = runAccumAdd $ \acc ->
                        parForAccum @(IxProd n n) $ \(IxPair i j) ->
                          accumWrite acc (IxPair (IxOrd @n (permTab ! i)) j) (Sum (gMat ! IxPair i j))
                   in [toRawBox barA]
            _ -> error "luFactorADRule(VJP): arity or type mismatch"
      }

--------------------------------------------------------------------------------
-- 5. Symmetric / Hermitian Eigensolver (eigh & eigvalsh) Analytic AD Rules
--------------------------------------------------------------------------------

-- | Analytic JVP & VJP rule for multi-output @eigh a -> (w :: RealPart a, Q :: a)@.
eighADRule ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  (Tab (IxProd n n) (Expr a) -> (Tab n (Expr (RealPart a)), Tab (IxProd n n) (Expr a))) ->
  CustomKernelADRule
eighADRule eighFn =
  withLinalgDict @a $
    CustomKernelADRule
      { ckadJVP = \pIns dIns ->
          case (pIns, dIns) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode VoidS shDAK bDA)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bDA,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shDA ->
                  let aTab = rawNodeToTab nA
                      daTab = rawNodeToTab nDA
                      (wTab, qTab) = eighFn aTab
                      daH = symFromLowerAD daTab
                      m = matMulAD (matConjTAD qTab) (matMulAD daH qTab)
                      dw = forIx @n (\i -> realPartExprA (m ! IxPair i i))
                      eps = eighDegEps @a
                      omega = forIx @(IxProd n n) $ \(IxPair i j) ->
                        let diff = (wTab ! j) - (wTab ! i)
                            safeInv = select (abs diff .> eps) (1 / diff) 0
                         in select (ixOrd i .== ixOrd j) 0 (liftRealExprA @a safeInv * (m ! IxPair i j))
                      dQ = matMulAD qTab omega
                   in [toRawBox dw, toRawBox dQ]
            _ -> error "eighADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ( [SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)],
              [SomeRawNodeAny shW (nBarW :: RawNode VoidS shWK bW), SomeRawNodeAny shQ (nBarQ :: RawNode VoidS shQK bQ)]
              )
                | Just Refl <- eqT @a @bA,
                  Just Refl <- eqT @(RealPart a) @bW,
                  Just Refl <- eqT @a @bQ,
                  Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                  Just Refl <- eqSIx (six @n) shW,
                  Just Refl <- eqSIx shA shQ ->
                    let aTab = rawNodeToTab nA
                        barW = rawNodeToTab nBarW
                        barQ = rawNodeToTab nBarQ
                        (wTab, qTab) = eighFn aTab
                        sMat
                          | isZeroRawNode nBarQ =
                              let qScaled = forIx @(IxProd n n) (\(IxPair i j) -> (qTab ! IxPair i j) * liftRealExprA @a (barW ! j))
                               in matMulAD qScaled (matConjTAD qTab)
                          | otherwise =
                              let bMat = matMulAD (matConjTAD qTab) barQ
                                  eps = eighDegEps @a
                                  fB = forIx @(IxProd n n) $ \(IxPair i j) ->
                                    let diff = (wTab ! j) - (wTab ! i)
                                        safeInv = select (abs diff .> eps) (1 / diff) 0
                                     in select
                                          (ixOrd i .== ixOrd j)
                                          (liftRealExprA @a (barW ! i))
                                          (liftRealExprA @a safeInv * (bMat ! IxPair i j))
                               in matMulAD qTab (matMulAD fB (matConjTAD qTab))
                        barA = trilSymAdjointAD sMat
                     in [toRawBox barA]
            _ -> error "eighADRule(VJP): arity or type mismatch"
      }

-- | Analytic JVP & VJP rule for eigenvalue-only @eigvalsh a -> w :: RealPart a@.
-- Invokes primal @eigh@ lazily only when differentiated.
eigvalshADRule ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  (Tab (IxProd n n) (Expr a) -> (Tab n (Expr (RealPart a)), Tab (IxProd n n) (Expr a))) ->
  CustomKernelADRule
eigvalshADRule eighFn =
  withLinalgDict @a $
    CustomKernelADRule
      { ckadJVP = \pIns dIns ->
          case (pIns, dIns) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode VoidS shDAK bDA)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @a @bDA,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx shA shDA ->
                  let aTab = rawNodeToTab nA
                      daTab = rawNodeToTab nDA
                      (_, qTab) = eighFn aTab
                      daH = symFromLowerAD daTab
                      m = matMulAD (matConjTAD qTab) (matMulAD daH qTab)
                      dw = forIx @n (\i -> realPartExprA (m ! IxPair i i))
                   in [toRawBox dw]
            _ -> error "eigvalshADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ([SomeRawNodeAny shA (nA :: RawNode VoidS shAK bA)], [SomeRawNodeAny shW (nBarW :: RawNode VoidS shWK bW)])
              | Just Refl <- eqT @a @bA,
                Just Refl <- eqT @(RealPart a) @bW,
                Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                Just Refl <- eqSIx (six @n) shW ->
                  let aTab = rawNodeToTab nA
                      barW = rawNodeToTab nBarW
                      (_, qTab) = eighFn aTab
                      qScaled = forIx @(IxProd n n) (\(IxPair i j) -> (qTab ! IxPair i j) * liftRealExprA @a (barW ! j))
                      sMat = matMulAD qScaled (matConjTAD qTab)
                      barA = trilSymAdjointAD sMat
                   in [toRawBox barA]
            _ -> error "eigvalshADRule(VJP): arity or type mismatch"
      }

--------------------------------------------------------------------------------
-- 6. Implicit Linear Solves & Variational Inverse-Form AD Specifications
--------------------------------------------------------------------------------

symByUploAD ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
symByUploAD LowerTri = symFromLowerAD
symByUploAD UpperTri = symFromUpperAD

symAdjointByUploAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  TriUplo ->
  Tab (IxProd n n) (Expr a) ->
  Tab (IxProd n n) (Expr a)
symAdjointByUploAD LowerTri = trilSymAdjointAD
symAdjointByUploAD UpperTri = triuSymAdjointAD

eyeMatAD ::
  forall n a.
  (IxSet n, TensorScalar a, Num a, Show a) =>
  Tab (IxProd n n) (Expr a)
eyeMatAD =
  forIx @(IxProd n n) $ \(IxPair i j) ->
    select (ixOrd i .== ixOrd j) 1 0

-- | Implicit-differentiation 'ADPrimSpec' (JVP, VJP, higher-order AD, and
-- 2nd-order Forward-Laplacian DOF) for the atomic SPD\/HPD Cholesky linear
-- solve @choleskySolveMatWith uplo A B = A^{-1} B@.
--
-- Derived automatically via 'implicitDiffSpec' on the residual
-- @F((A, B), X) = symByUplo(A) * X - B = 0@ — never differentiating through
-- Cholesky factorization!
choleskySolveMatADSpec ::
  forall n k a.
  (IxSet n, IxSet k, TensorScalar a) =>
  TriUplo ->
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxProd n k, a)]
choleskySolveMatADSpec uplo posvFn =
  withLinalgDict @a $
    implicitDiffSpec
      (\(HTCons aTab (HTCons bTab HTNil)) -> posvFn @k aTab bTab)
      ( ImplicitSpec
          { impName = "cholesky_solve_mat",
            impResidual = \(HTCons aTab (HTCons bTab HTNil)) xTab ->
              matSubAD (matMulAD (symByUploAD uplo aTab) xTab) bTab,
            impLinSolve = \(HTCons aTab _) _ rhs -> posvFn @k aTab rhs,
            impAdjSolve = \(HTCons aTab _) _ barX -> posvFn @k aTab barX,
            impBatchLinSolve =
              Just $
                BatchLinSolver $ \(HTCons aTab _) _ (rhs :: Tab (IxProd r (IxProd n k)) (Expr a)) ->
                  let rhsMat :: Tab (IxProd n (IxProd r k)) (Expr a)
                      rhsMat = forIx @(IxProd n (IxProd r k)) $ \(IxPair i (IxPair rIx j)) ->
                        rhs ! IxPair rIx (IxPair i j)
                      solMat = posvFn @(IxProd r k) aTab rhsMat
                   in forIx @(IxProd r (IxProd n k)) $ \(IxPair rIx (IxPair i j)) ->
                        solMat ! IxPair i (IxPair rIx j)
          }
      )

-- | Implicit-differentiation 'ADPrimSpec' (JVP, VJP, higher-order AD, and
-- 2nd-order Forward-Laplacian DOF) for the atomic general linear solve
-- @solveLinearMat A B = A^{-1} B@.
--
-- Derived automatically via 'implicitDiffSpec' on @F((A, B), X) = A * X - B = 0@
-- — never differentiating through LU factorization!
solveLinearMatADSpec ::
  forall n k a.
  (IxSet n, IxSet k, TensorScalar a) =>
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxProd n k, a)]
solveLinearMatADSpec gesvFn =
  withLinalgDict @a $
    implicitDiffSpec
      (\(HTCons aTab (HTCons bTab HTNil)) -> gesvFn @k aTab bTab)
      ( ImplicitSpec
          { impName = "solve_linear_mat",
            impResidual = \(HTCons aTab (HTCons bTab HTNil)) xTab ->
              matSubAD (matMulAD aTab xTab) bTab,
            impLinSolve = \(HTCons aTab _) _ rhs -> gesvFn @k aTab rhs,
            impAdjSolve = \(HTCons aTab _) _ barX -> gesvFn @k (matConjTAD aTab) barX,
            impBatchLinSolve =
              Just $
                BatchLinSolver $ \(HTCons aTab _) _ (rhs :: Tab (IxProd r (IxProd n k)) (Expr a)) ->
                  let rhsMat :: Tab (IxProd n (IxProd r k)) (Expr a)
                      rhsMat = forIx @(IxProd n (IxProd r k)) $ \(IxPair i (IxPair rIx j)) ->
                        rhs ! IxPair rIx (IxPair i j)
                      solMat = gesvFn @(IxProd r k) aTab rhsMat
                   in forIx @(IxProd r (IxProd n k)) $ \(IxPair rIx (IxPair i j)) ->
                        solMat ! IxPair i (IxPair rIx j)
          }
      )

-- | Variational / Envelope-Theorem 'ADPrimSpec' (JVP, VJP, higher-order AD,
-- and 2nd-order Forward-Laplacian DOF) for @invQuadFormWith uplo A x = x^H A^{-1} x@.
--
-- Derived directly via 'stationaryValueSpec' from the concave quadratic
-- variational objective @L((A, x), v) = 2 Re(v^H x) - Re(v^H A_sym v)@
-- stationary at @v* = A_sym^{-1} x@.
invQuadFormADSpec ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  -- | Polymorphic atomic SPD solve @choleskySolveMatWith uplo@
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a)]
invQuadFormADSpec uplo posvFn =
  withLinalgDict @a $
    stationaryValueSpec
      ( StationarySpec
          { svName = "inv_quad_form",
            svObj = \(HTCons aTab (HTCons xTab HTNil)) vTab ->
              let vDotX = sumIx @n (\i -> conjExprA (vTab ! i) * (xTab ! i))
                  vDotAv = sumIx @(IxProd n n) $ \ij@(IxPair i j) ->
                    let oi = ixOrd i
                        oj = ixOrd j
                        term = realPartExprA (conjExprA (vTab ! i) * (aTab ! ij) * (vTab ! j))
                     in case uplo of
                          LowerTri -> select (oj .< oi) (2 * term) (select (oj .== oi) term 0)
                          UpperTri -> select (oj .> oi) (2 * term) (select (oj .== oi) term 0)
               in forIx @IxUnit (\_ -> 2 * realPartExprA vDotX - vDotAv),
            svSolve = \(HTCons aTab (HTCons xTab HTNil)) ->
              reshapeTab @n (posvFn @(IxFin 1) aTab (reshapeTab @(IxProd n (IxFin 1)) xTab)),
            svDOF =
              Just
                ( StationaryDOFScalar
                    { sdofGradZ = Just $ \(HTCons aTab (HTCons xTab HTNil)) vTab ->
                        let aSym = symByUploAD uplo aTab
                         in forIx @n (\i -> 2 * ((xTab ! i) - sumIx @n (\j -> (aSym ! IxPair i j) * (vTab ! j)))),
                      sdofBatchNegHessSolve = \(HTCons aTab _) _ (wTab :: Tab (IxProd r n) (Expr a)) ->
                        let wMat :: Tab (IxProd n r) (Expr a)
                            wMat = forIx @(IxProd n r) (\(IxPair i rIx) -> 0.5 * (wTab ! IxPair rIx i))
                            solMat = posvFn @r aTab wMat
                         in forIx @(IxProd r n) (\(IxPair rIx i) -> solMat ! IxPair i rIx)
                    }
                )
          }
      )

-- | Saddle-point Variational / Envelope-Theorem 'ADPrimSpec' (JVP, VJP,
-- higher-order AD, and 2nd-order DOF) for the general (non-symmetric) inverse
-- bilinear form @invBilinearForm A x y = x^H A^{-1} y@.
--
-- Derived via 'stationaryValueSpec' on the saddle-point objective
-- @L((A, x, y), (u, v)) = x^H v + u^H y - u^H A v@ stationary at
-- @u* = A^{-H} x@, @v* = A^{-1} y@.
invBilinearFormADSpec ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(n, a), '(n, a)] '[ '(IxUnit, a)]
invBilinearFormADSpec gesvFn =
  withLinalgDict @a $
    stationaryValueSpec
      ( StationarySpec
          { svName = "inv_bilinear_form",
            svObj = \(HTCons aTab (HTCons xTab (HTCons yTab HTNil))) (uvTab :: Tab (IxProd (IxFin 2) n) (Expr a)) ->
              let u i = uvTab ! IxPair (IxConst 0) i
                  v i = uvTab ! IxPair (IxConst 1) i
                  xDotV = sumIx @n (\i -> conjExprA (xTab ! i) * v i)
                  uDotY = sumIx @n (\i -> conjExprA (u i) * (yTab ! i))
                  uDotAv = sumIx @(IxProd n n) (\ij@(IxPair i j) -> conjExprA (u i) * (aTab ! ij) * v j)
               in forIx @IxUnit (\_ -> xDotV + uDotY - uDotAv),
            svSolve = \(HTCons aTab (HTCons xTab (HTCons yTab HTNil))) ->
              let uVec = reshapeTab @n (gesvFn @(IxFin 1) (matConjTAD aTab) (reshapeTab @(IxProd n (IxFin 1)) xTab))
                  vVec = reshapeTab @n (gesvFn @(IxFin 1) aTab (reshapeTab @(IxProd n (IxFin 1)) yTab))
               in forIx @(IxProd (IxFin 2) n) $ \(IxPair tag i) ->
                    select (ixOrd tag .== 0) (uVec ! i) (vVec ! i),
            svDOF =
              Just
                ( StationaryDOFScalar
                    { sdofGradZ = Just $ \(HTCons aTab (HTCons xTab (HTCons yTab HTNil))) uvTab ->
                        let u i = uvTab ! IxPair (IxConst 0) i
                            v i = uvTab ! IxPair (IxConst 1) i
                         in forIx @(IxProd (IxFin 2) n) $ \(IxPair tag i) ->
                              select
                                (ixOrd tag .== 0)
                                ((yTab ! i) - sumIx @n (\j -> (aTab ! IxPair i j) * v j))
                                ((xTab ! i) - sumIx @n (\j -> (aTab ! IxPair j i) * u j)),
                      sdofBatchNegHessSolve = \(HTCons aTab _) _ (wTab :: Tab (IxProd r (IxProd (IxFin 2) n)) (Expr a)) ->
                        let wuMat :: Tab (IxProd n r) (Expr a)
                            wuMat = forIx @(IxProd n r) (\(IxPair i rIx) -> wTab ! IxPair rIx (IxPair (IxConst 0) i))
                            wvMat :: Tab (IxProd n r) (Expr a)
                            wvMat = forIx @(IxProd n r) (\(IxPair i rIx) -> wTab ! IxPair rIx (IxPair (IxConst 1) i))
                            gvMat = gesvFn @r aTab wuMat
                            guMat = gesvFn @r (matTransAD aTab) wvMat
                         in forIx @(IxProd r (IxProd (IxFin 2) n)) $ \(IxPair rIx (IxPair tag i)) ->
                              select (ixOrd tag .== 0) (guMat ! IxPair i rIx) (gvMat ! IxPair i rIx)
                    }
                )
          }
      )

-- | Variational / Envelope-Theorem 'ADPrimSpec' for @traceInvQuadFormWith uplo A B = tr(B^H A^{-1} B)@.
traceInvQuadFormADSpec ::
  forall n k a.
  (IxSet n, IxSet k, TensorScalar a) =>
  TriUplo ->
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxUnit, RealPart a)]
traceInvQuadFormADSpec uplo posvFn =
  withLinalgDict @a $
    stationaryValueSpec
      ( StationarySpec
          { svName = "trace_inv_quad_form",
            svObj = \(HTCons aTab (HTCons bTab HTNil)) vTab ->
              let av = matMulAD (symByUploAD uplo aTab) vTab
                  trVB = sumIx @(IxProd n k) (\ij -> conjExprA (vTab ! ij) * (bTab ! ij))
                  trVAV = sumIx @(IxProd n k) (\ij -> conjExprA (vTab ! ij) * (av ! ij))
               in forIx @IxUnit (\_ -> 2 * realPartExprA trVB - realPartExprA trVAV),
            svSolve = \(HTCons aTab (HTCons bTab HTNil)) -> posvFn @k aTab bTab,
            svDOF =
              Just
                ( StationaryDOFScalar
                    { sdofGradZ = Just $ \(HTCons aTab (HTCons bTab HTNil)) vTab ->
                        let av = matMulAD (symByUploAD uplo aTab) vTab
                         in forIx @(IxProd n k) (\ij -> 2 * ((bTab ! ij) - (av ! ij))),
                      sdofBatchNegHessSolve = \(HTCons aTab _) _ (wTab :: Tab (IxProd r (IxProd n k)) (Expr a)) ->
                        let wMat :: Tab (IxProd n (IxProd r k)) (Expr a)
                            wMat = forIx @(IxProd n (IxProd r k)) $ \(IxPair i (IxPair rIx j)) ->
                              0.5 * (wTab ! IxPair rIx (IxPair i j))
                            solMat = posvFn @(IxProd r k) aTab wMat
                         in forIx @(IxProd r (IxProd n k)) $ \(IxPair rIx (IxPair i j)) ->
                              solMat ! IxPair i (IxPair rIx j)
                    }
                )
          }
      )

-- | Matrix-valued Variational / Envelope-Theorem 'ADPrimSpec' for
-- @invQuadFormMatWith uplo A B = B^H A^{-1} B :: k x k@.
invQuadFormMatADSpec ::
  forall n k a.
  (IxSet n, IxSet k, TensorScalar a) =>
  TriUplo ->
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxProd k k, a)]
invQuadFormMatADSpec uplo posvFn =
  withLinalgDict @a $
    let objFn ::
          HNodesDSL '[ '(IxProd n n, a), '(IxProd n k, a)] ->
          Tab (IxProd n k) (Expr a) ->
          Tab (IxProd k k) (Expr a)
        objFn (HTCons aTab (HTCons bTab HTNil)) vTab =
          let aSym = symByUploAD uplo aTab
              bhV = matMulAD (matConjTAD bTab) vTab
              vhB = matMulAD (matConjTAD vTab) bTab
              vhAV = matMulAD (matConjTAD vTab) (matMulAD aSym vTab)
           in forIx @(IxProd k k) (\pq -> (bhV ! pq) + (vhB ! pq) - (vhAV ! pq))

        dofRule :: TypedDOFRule '[ '(IxProd n n, a), '(IxProd n k, a)] '[ '(IxProd k k, a)]
        dofRule = TypedDOFRule $ \(diagD :: Tab r (Expr b)) pIns@(HTCons aTab (HTCons bTab HTNil)) gIns sIns ->
          case eqT @a @b of
            Just Refl ->
              let vStar = posvFn @k aTab bTab
                  (_, gQ, sQ0) = dofHAt diagD objFn pIns vStar gIns sIns
                  wFn (HTCons a' (HTCons b' HTNil)) v' = matSubAD b' (matMulAD (symByUploAD uplo a') v')
                  (_, wTab, _) = dofHAt diagD wFn pIns vStar gIns sIns
                  wMat :: Tab (IxProd n (IxProd r k)) (Expr a)
                  wMat = forIx @(IxProd n (IxProd r k)) $ \(IxPair i (IxPair rIx j)) ->
                    wTab ! IxPair rIx (IxPair i j)
                  gvMat = posvFn @(IxProd r k) aTab wMat
                  sQ = forIx @(IxProd k k) $ \(IxPair p q) ->
                    (sQ0 ! IxPair p q)
                      + 2
                        * sumIx @r
                          ( \rIx ->
                              (diagD ! rIx)
                                * sumIx @n (\i -> (gvMat ! IxPair i (IxPair rIx p)) * (wTab ! IxPair rIx (IxPair i q)))
                          )
               in (HTCons gQ HTNil, HTCons sQ HTNil)
            Nothing -> error "invQuadFormMatADSpec(DOF): requires real Float/Double"
     in stationaryValueSpec
          ( StationarySpec
              { svName = "inv_quad_form_mat",
                svObj = objFn,
                svSolve = \(HTCons aTab (HTCons bTab HTNil)) -> posvFn @k aTab bTab,
                svDOF = Just (StationaryDOFCustom dofRule)
              }
          )

-- | Strongly-typed 'ADPrimSpec' (JVP, VJP, higher-order AD, and 2nd-order DOF)
-- for @logdetSPDWith uplo A = log det(A)@.
logdetSPDADSpec ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a)] '[ '(IxUnit, RealPart a)]
logdetSPDADSpec uplo posvFn =
  withLinalgDict @a $
    let jvpRule (HTCons aTab HTNil) _ (HTCons daTab HTNil) =
          let invA = posvFn @n aTab (eyeMatAD @n @a)
              daSym = symByUploAD uplo daTab
              dq = sumIx @(IxProd n n) (\(IxPair i j) -> realPartExprA ((invA ! IxPair i j) * (daSym ! IxPair j i)))
           in HTCons (forIx @IxUnit (\_ -> dq)) HTNil

        vjpRule (HTCons aTab HTNil) _ (HTCons barYTab HTNil) =
          let invA = posvFn @n aTab (eyeMatAD @n @a)
              yBar = liftRealExprA @a (barYTab ! IxUnit)
              sMat = forIx @(IxProd n n) (\ij -> yBar * (invA ! ij))
           in HTCons (symAdjointByUploAD uplo sMat) HTNil

        dofRule :: TypedDOFRule '[ '(IxProd n n, a)] '[ '(IxUnit, RealPart a)]
        dofRule = TypedDOFRule $ \(diagD :: Tab r (Expr b)) (HTCons aTab HTNil) (HTCons gATab HTNil) (HTCons sATab HTNil) ->
          case (eqT @a @b, eqT @(RealPart a) @b) of
            (Just Refl, Just Refl) ->
              let invA = posvFn @n aTab (eyeMatAD @n @a)
                  symGA rIx i j = case uplo of
                    LowerTri -> select (ixOrd j .<= ixOrd i) (gATab ! IxPair rIx (IxPair i j)) (gATab ! IxPair rIx (IxPair j i))
                    UpperTri -> select (ixOrd j .>= ixOrd i) (gATab ! IxPair rIx (IxPair i j)) (gATab ! IxPair rIx (IxPair j i))
                  gAMat :: Tab (IxProd n (IxProd r n)) (Expr a)
                  gAMat = forIx @(IxProd n (IxProd r n)) (\(IxPair i (IxPair rIx j)) -> symGA rIx i j)
                  -- M[i, (r, j)] = (A^{-1} G_r)[i, j]
                  mMat = posvFn @(IxProd r n) aTab gAMat
                  gY = forIx @(IxProd r IxUnit) $ \(IxPair rIx _) ->
                    sumIx @n (\i -> mMat ! IxPair i (IxPair rIx i))
                  sAH = symByUploAD uplo sATab
                  trInvSA = sumIx @(IxProd n n) (\(IxPair i j) -> (invA ! IxPair i j) * (sAH ! IxPair j i))
                  quadTr =
                    sumIx @r $ \rIx ->
                      (diagD ! rIx)
                        * sumIx @(IxProd n n)
                          (\(IxPair i j) -> (mMat ! IxPair i (IxPair rIx j)) * (mMat ! IxPair j (IxPair rIx i)))
                  sY = forIx @IxUnit (\_ -> trInvSA - quadTr)
               in (HTCons gY HTNil, HTCons sY HTNil)
            _ -> error "logdetSPDADSpec(DOF): requires real Float/Double"
     in withTypedDOF dofRule (mkADPrimSpec "logdet_spd" jvpRule vjpRule)

-- | Strongly-typed multi-output 'ADPrimSpec' (JVP, VJP, higher-order AD, and
-- 2nd-order DOF) for @logdetAndInvQuadFormWith uplo A x = (log det A, x^H A^{-1} x)@.
-- Shares a single Cholesky inversion when both outputs are differentiated, and
-- skips @A^{-1}@ completely when only the quadratic term has a nonzero cotangent.
logdetAndInvQuadFormADSpec ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  ( forall k'.
    (IxSet k') =>
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n k') (Expr a) ->
    Tab (IxProd n k') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a), '(IxUnit, RealPart a)]
logdetAndInvQuadFormADSpec uplo posvFn =
  withLinalgDict @a $
    let matVecInv invA xTab =
          forIx @n (\i -> sumIx @n (\j -> (invA ! IxPair i j) * (xTab ! j)))

        jvpRule (HTCons aTab (HTCons xTab HTNil)) _ (HTCons daTab (HTCons dxTab HTNil)) =
          let invA = posvFn @n aTab (eyeMatAD @n @a)
              v = matVecInv invA xTab
              daSym = symByUploAD uplo daTab
              dLD = sumIx @(IxProd n n) (\(IxPair i j) -> realPartExprA ((invA ! IxPair i j) * (daSym ! IxPair j i)))
              vDotDx = sumIx @n (\i -> conjExprA (v ! i) * (dxTab ! i))
              daV = forIx @n (\i -> sumIx @n (\j -> (daSym ! IxPair i j) * (v ! j)))
              vDotDAv = sumIx @n (\i -> conjExprA (v ! i) * (daV ! i))
              dQ = 2 * realPartExprA vDotDx - realPartExprA vDotDAv
           in HTCons (forIx @IxUnit (\_ -> dLD)) (HTCons (forIx @IxUnit (\_ -> dQ)) HTNil)

        vjpRule (HTCons aTab (HTCons xTab HTNil)) _ (HTCons barLDTab (HTCons barQTab HTNil)) =
          let barLDNode = buildNode (materialize barLDTab)
              qBar = liftRealExprA @a (barQTab ! IxUnit)
           in if isZeroRawNode barLDNode
                then
                  let v = reshapeTab @n (posvFn @(IxFin 1) aTab (reshapeTab @(IxProd n (IxFin 1)) xTab))
                      barX = forIx @n (\i -> 2 * qBar * (v ! i))
                      sMat = forIx @(IxProd n n) (\(IxPair i j) -> negate qBar * (v ! i) * conjExprA (v ! j))
                   in HTCons (symAdjointByUploAD uplo sMat) (HTCons barX HTNil)
                else
                  let invA = posvFn @n aTab (eyeMatAD @n @a)
                      v = matVecInv invA xTab
                      ldBar = liftRealExprA @a (barLDTab ! IxUnit)
                      barX = forIx @n (\i -> 2 * qBar * (v ! i))
                      sMat =
                        forIx @(IxProd n n) $ \(IxPair i j) ->
                          ldBar * (invA ! IxPair i j) - qBar * (v ! i) * conjExprA (v ! j)
                   in HTCons (symAdjointByUploAD uplo sMat) (HTCons barX HTNil)

        dofRule :: TypedDOFRule '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a), '(IxUnit, RealPart a)]
        dofRule = TypedDOFRule $ \(diagD :: Tab r (Expr b)) (HTCons aTab (HTCons xTab HTNil)) (HTCons gATab (HTCons gXTab HTNil)) (HTCons sATab (HTCons sXTab HTNil)) ->
          case (eqT @a @b, eqT @(RealPart a) @b) of
            (Just Refl, Just Refl) ->
              let invA = posvFn @n aTab (eyeMatAD @n @a)
                  v = matVecInv invA xTab
                  symGA rIx i j = case uplo of
                    LowerTri -> select (ixOrd j .<= ixOrd i) (gATab ! IxPair rIx (IxPair i j)) (gATab ! IxPair rIx (IxPair j i))
                    UpperTri -> select (ixOrd j .>= ixOrd i) (gATab ! IxPair rIx (IxPair i j)) (gATab ! IxPair rIx (IxPair j i))
                  gAMat :: Tab (IxProd n (IxProd r n)) (Expr a)
                  gAMat = forIx @(IxProd n (IxProd r n)) (\(IxPair i (IxPair rIx j)) -> symGA rIx i j)
                  mMat = posvFn @(IxProd r n) aTab gAMat
                  gLD = forIx @(IxProd r IxUnit) $ \(IxPair rIx _) ->
                    sumIx @n (\i -> mMat ! IxPair i (IxPair rIx i))
                  sAH = symByUploAD uplo sATab
                  trInvSA = sumIx @(IxProd n n) (\(IxPair i j) -> (invA ! IxPair i j) * (sAH ! IxPair j i))
                  quadTr =
                    sumIx @r $ \rIx ->
                      (diagD ! rIx)
                        * sumIx @(IxProd n n)
                          (\(IxPair i j) -> (mMat ! IxPair i (IxPair rIx j)) * (mMat ! IxPair j (IxPair rIx i)))
                  sLD = forIx @IxUnit (\_ -> trInvSA - quadTr)
                  wMat :: Tab (IxProd n r) (Expr a)
                  wMat = forIx @(IxProd n r) $ \(IxPair i rIx) ->
                    (gXTab ! IxPair rIx i) - sumIx @n (\j -> symGA rIx i j * (v ! j))
                  gvMat = posvFn @r aTab wMat
                  gQ = forIx @(IxProd r IxUnit) $ \(IxPair rIx _) ->
                    sumIx @n (\i -> (v ! i) * ((gXTab ! IxPair rIx i) + (wMat ! IxPair i rIx)))
                  quadCorr =
                    sumIx @r $ \rIx ->
                      (diagD ! rIx) * sumIx @n (\i -> (gvMat ! IxPair i rIx) * (wMat ! IxPair i rIx))
                  sQVal =
                    2 * sumIx @n (\i -> (v ! i) * (sXTab ! i))
                      - sumIx @n (\i -> (v ! i) * sumIx @n (\j -> (sAH ! IxPair i j) * (v ! j)))
                      + 2 * quadCorr
                  sQ = forIx @IxUnit (\_ -> sQVal)
               in (HTCons gLD (HTCons gQ HTNil), HTCons sLD (HTCons sQ HTNil))
            _ -> error "logdetAndInvQuadFormADSpec(DOF): requires real Float/Double"
     in withTypedDOF dofRule (mkADPrimSpec "logdet_and_inv_quad_form" jvpRule vjpRule)
