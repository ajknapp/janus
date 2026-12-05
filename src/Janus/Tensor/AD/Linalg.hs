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
    invQuadFormADSpec,
    luFactorADRule,
    eighADRule,
    eigvalshADRule,
  )
where

import Data.Complex (Complex)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Prim (ADPrimSpec (..), mkADPrimSpec)
import Janus.Tensor.AD.Types
  ( CustomKernelADRule (..),
    CustomKernelDOFRule (..),
    SomeRawNodeAny (..),
    isZeroRawNode,
    rawNodeToTab,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( AddOp,
    RealPart,
    StandardSR,
    TensorCommMonoid,
    TensorScalar,
    TensorSemiring,
    someSemiring,
  )
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxOrd, IxPair, IxUnit),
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
import Janus.Tensor.ST (accumWrite, parForAccum, runAccum)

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
      TensorCommMonoid AddOp a,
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
            ( [SomeRawNodeAny shA (nA :: RawNode shAK bA), SomeRawNodeAny shB (nB :: RawNode shBK bB)],
              [SomeRawNodeAny shDA (nDA :: RawNode shDAK bDA), SomeRawNodeAny shDB (nDB :: RawNode shDBK bDB)]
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
            ( [SomeRawNodeAny shA (nA :: RawNode shAK bA), SomeRawNodeAny shB (nB :: RawNode shBK bB)],
              [SomeRawNodeAny shX (nBarX :: RawNode shXK bX)]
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode shDAK bDA)])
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shL (nBarL :: RawNode shLK bL)])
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode shDAK bDA)])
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
                      dPerm = zeroRawNode (six @n) :: RawNode n Int64
                   in [toRawBox dLU, SomeRawNodeAny (six @n) dPerm]
            _ -> error "luFactorADRule(JVP): arity or type mismatch",
        ckadVJP = \pIns outCots ->
          case (pIns, outCots) of
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], SomeRawNodeAny shLU (nBarLU :: RawNode shLUK bLU) : _)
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
                      barA = runAccum (Proxy @AddOp) $ \acc ->
                        parForAccum @(IxProd n n) $ \(IxPair i j) ->
                          accumWrite acc (IxPair (IxOrd @n (permTab ! i)) j) (gMat ! IxPair i j)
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode shDAK bDA)])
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
            ( [SomeRawNodeAny shA (nA :: RawNode shAK bA)],
              [SomeRawNodeAny shW (nBarW :: RawNode shWK bW), SomeRawNodeAny shQ (nBarQ :: RawNode shQK bQ)]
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shDA (nDA :: RawNode shDAK bDA)])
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
            ([SomeRawNodeAny shA (nA :: RawNode shAK bA)], [SomeRawNodeAny shW (nBarW :: RawNode shWK bW)])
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
-- 6. Inverse Quadratic Form (x^H A^{-1} x) Typed AD Primitive Specification
--------------------------------------------------------------------------------

-- | Strongly-typed 'ADPrimSpec' (JVP, VJP, and second-order Forward-Laplacian
-- DOF rule) for the fused inverse quadratic form @invQuadFormWith uplo A x = x^H A^{-1} x@.
--
-- * Forward pass emits ONLY the 1-scalar output @q@ (@IxUnit@) using transient
--   Cholesky scratchpad memory.
-- * VJP transiently solves @A v = x@ via Cholesky + two @O(n^2)@ triangular
--   vector solves and returns @bar_x = 2 * bar_q * v@ and
--   @bar_A = symAdjoint(-bar_q * v v^H)@.
-- * DOF computes @(g_q, s_q)@ in a single pass using one Cholesky + one
--   blocked Level-3 @trsm@ over all @r@ directional derivatives.
invQuadFormADSpec ::
  forall n a.
  (IxSet n, TensorScalar a) =>
  TriUplo ->
  -- | Primal @choleskyWith uplo@
  (Tab (IxProd n n) (Expr a) -> Tab (IxProd n n) (Expr a)) ->
  -- | Polymorphic @trsm@ for single-RHS vector solves and multi-RHS DOF solves
  ( forall m'.
    (IxSet m') =>
    TriSide ->
    TriUplo ->
    TriTrans ->
    TriDiag ->
    Tab (IxProd n n) (Expr a) ->
    Tab (IxProd n m') (Expr a) ->
    Tab (IxProd n m') (Expr a)
  ) ->
  ADPrimSpec '[ '(IxProd n n, a), '(n, a)] '[ '(IxUnit, RealPart a)]
invQuadFormADSpec uplo cholFn trsmFn =
  withLinalgDict @a $
    let solveWithFactor ::
          Tab (IxProd n n) (Expr a) ->
          Tab n (Expr a) ->
          Tab n (Expr a)
        solveWithFactor fac xTab =
          let xMat = reshapeTab @(IxProd n (IxFin 1)) xTab
              vMat = case uplo of
                LowerTri ->
                  let yMat = trsmFn @(IxFin 1) SideLeft LowerTri NoTrans NonUnitDiag fac xMat
                   in trsmFn @(IxFin 1) SideLeft LowerTri ConjTrans NonUnitDiag fac yMat
                UpperTri ->
                  let yMat = trsmFn @(IxFin 1) SideLeft UpperTri ConjTrans NonUnitDiag fac xMat
                   in trsmFn @(IxFin 1) SideLeft UpperTri NoTrans NonUnitDiag fac yMat
           in reshapeTab @n vMat

        symByUplo :: Tab (IxProd n n) (Expr a) -> Tab (IxProd n n) (Expr a)
        symByUplo = case uplo of
          LowerTri -> symFromLowerAD
          UpperTri -> symFromUpperAD

        symAdjointByUplo :: Tab (IxProd n n) (Expr a) -> Tab (IxProd n n) (Expr a)
        symAdjointByUplo = case uplo of
          LowerTri -> trilSymAdjointAD
          UpperTri -> triuSymAdjointAD

        jvpRule ::
          HNodesDSL '[ '(IxProd n n, a), '(n, a)] ->
          HNodesDSL '[ '(IxUnit, RealPart a)] ->
          HNodesDSL '[ '(IxProd n n, a), '(n, a)] ->
          HNodesDSL '[ '(IxUnit, RealPart a)]
        jvpRule (HTCons aTab (HTCons xTab HTNil)) _ (HTCons daTab (HTCons dxTab HTNil)) =
          let fac = cholFn aTab
              v = solveWithFactor fac xTab
              daH = symByUplo daTab
              vDotDx = sumIx @n (\i -> conjExprA (v ! i) * (dxTab ! i))
              daHv = forIx @n (\i -> sumIx @n (\j -> (daH ! IxPair i j) * (v ! j)))
              vDotDAv = sumIx @n (\i -> conjExprA (v ! i) * (daHv ! i))
              dq = 2 * realPartExprA vDotDx - realPartExprA vDotDAv
           in HTCons (forIx @IxUnit (\_ -> dq)) HTNil

        vjpRule ::
          HNodesDSL '[ '(IxProd n n, a), '(n, a)] ->
          HNodesDSL '[ '(IxUnit, RealPart a)] ->
          HNodesDSL '[ '(IxUnit, RealPart a)] ->
          HNodesDSL '[ '(IxProd n n, a), '(n, a)]
        vjpRule (HTCons aTab (HTCons xTab HTNil)) _ (HTCons barQTab HTNil) =
          let fac = cholFn aTab
              v = solveWithFactor fac xTab
              qBar = liftRealExprA @a (barQTab ! IxUnit)
              barX = forIx @n (\i -> 2 * qBar * (v ! i))
              sMat = forIx @(IxProd n n) (\(IxPair i j) -> negate qBar * (v ! i) * conjExprA (v ! j))
              barA = symAdjointByUplo sMat
           in HTCons barA (HTCons barX HTNil)

        dofRule :: CustomKernelDOFRule
        dofRule = CustomKernelDOFRule $ \(diagD :: Tab r (Expr b)) pIns gIns sIns ->
          case (pIns, gIns, sIns) of
            ( [SomeRawNodeAny shA (nA :: RawNode shAK bA), SomeRawNodeAny shX (nX :: RawNode shXK bX)],
              [SomeRawNodeAny shGA (nGA :: RawNode shGAK bGA), SomeRawNodeAny shGX (nGX :: RawNode shGXK bGX)],
              [SomeRawNodeAny shSA (nSA :: RawNode shSAK bSA), SomeRawNodeAny shSX (nSX :: RawNode shSXK bSX)]
              )
                | Just Refl <- eqT @a @b,
                  Just Refl <- eqT @a @bA,
                  Just Refl <- eqT @a @bX,
                  Just Refl <- eqT @a @bGA,
                  Just Refl <- eqT @a @bGX,
                  Just Refl <- eqT @a @bSA,
                  Just Refl <- eqT @a @bSX,
                  Just Refl <- eqT @(RealPart a) @a,
                  Just Refl <- eqSIx (SIxProd (six @n) (six @n)) shA,
                  Just Refl <- eqSIx (six @n) shX,
                  Just Refl <- eqSIx (SIxProd (six @r) shA) shGA,
                  Just Refl <- eqSIx (SIxProd (six @r) shX) shGX,
                  Just Refl <- eqSIx shA shSA,
                  Just Refl <- eqSIx shX shSX ->
                    let aTab = rawNodeToTab nA
                        xTab = rawNodeToTab nX
                        gATab = rawNodeToTab nGA
                        gXTab = rawNodeToTab nGX
                        sATab = rawNodeToTab nSA
                        sXTab = rawNodeToTab nSX
                        fac = cholFn aTab
                        v = solveWithFactor fac xTab
                        symGA k i j = case uplo of
                          LowerTri -> select (ixOrd j .<= ixOrd i) (gATab ! IxPair k (IxPair i j)) (gATab ! IxPair k (IxPair j i))
                          UpperTri -> select (ixOrd j .>= ixOrd i) (gATab ! IxPair k (IxPair i j)) (gATab ! IxPair k (IxPair j i))
                        -- wMat[i, k] = gX[k, i] - sum_j (symGA k i j) * v[j]
                        wMat :: Tab (IxProd n r) (Expr a)
                        wMat = forIx @(IxProd n r) $ \(IxPair i k) ->
                          (gXTab ! IxPair k i) - sumIx @n (\j -> symGA k i j * (v ! j))
                        -- gQ[k, ()] = 2 v^T gX_k - v^T gA_k v = v^T (gX_k + w_k)
                        gQ :: Tab (IxProd r IxUnit) (Expr a)
                        gQ = forIx @(IxProd r IxUnit) $ \(IxPair k _) ->
                          sumIx @n (\i -> (v ! i) * ((gXTab ! IxPair k i) + (wMat ! IxPair i k)))
                        trTrans = case uplo of
                          LowerTri -> NoTrans
                          UpperTri -> ConjTrans
                        zMat :: Tab (IxProd n r) (Expr a)
                        zMat = trsmFn @r SideLeft uplo trTrans NonUnitDiag fac wMat
                        sAH = symByUplo sATab
                        quadTerm =
                          sumIx @r $ \k ->
                            (diagD ! k) * sumIx @n (\i -> let z = zMat ! IxPair i k in z * z)
                        sQVal =
                          2 * sumIx @n (\i -> (v ! i) * (sXTab ! i))
                            - sumIx @n (\i -> (v ! i) * sumIx @n (\j -> (sAH ! IxPair i j) * (v ! j)))
                            + 2 * quadTerm
                        sQ :: Tab IxUnit (Expr a)
                        sQ = forIx @IxUnit (\_ -> sQVal)
                     in ([toRawBox gQ], [toRawBox sQ])
            _ -> error "invQuadFormADSpec(DOF): arity, scalar, or shape mismatch"
     in (mkADPrimSpec "inv_quad_form" jvpRule vjpRule) {adpDOF = Just dofRule}
