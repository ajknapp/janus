{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

-- | Ergonomic purely functional, Dex-inspired, index-first surface DSL for
-- @Janus.Tensor@.
module Janus.Tensor.DSL
  ( -- * Scalar Literals, Arithmetic, Special Math, Comparisons & Conditionals
    lit,
    trueT,
    falseT,
    bnot,
    (.&&),
    (.||),
    (.==),
    (./=),
    (.<),
    (.<=),
    (.>),
    (.>=),
    select,
    maxT,
    minT,
    logAddExpT,
    ifT,
    condT,
    letExpr,
    castT,
    quotT,
    remT,
    floorT,
    ceilT,
    truncT,
    roundT,
    fmodT,
    lgammaT,
    digammaT,
    trigammaT,
    tetragammaT,
    erfT,
    erfcT,
    erfinvT,
    log1pT,
    expm1T,
    rsqrtT,
    conjT,
    realPartT,
    imagPartT,
    mkComplexT,
    magSqT,
    magT,

    -- * Kronecker Deltas & Levi-Civita Symbols
    kronecker,
    kroneckerScale,
    kroneckerOrd,
    kroneckerAll,
    generalizedKronecker,
    leviCivita2,
    leviCivita3,
    leviCivita4,
    leviCivita,

    -- * Index Expressions, N-Dimensional Patterns & Dex-Style Tables (`forIx`, `(!)`)
    AutoShareTab (..),
    IxConsShape (..),
    IxExpr
      ( IxUnit,
        IxNil,
        (:.),
        IxPair,
        IxTriple,
        IxQuad,
        IxTag,
        IxOrd,
        IxConst,
        IxInL,
        IxInR
      ),
    forIx,
    forDims,
    (!),
    ixOrd,
    ixCase,
    ixSizeExpr,
    shapeSize,
    inputNode,
    inputTab,
    letTab,
    curryTab,
    uncurryTab,

    -- * Structured Optic Views (`Reindex`)
    reindex,
    reindexIso,
    reindexPrism,
    reindexAffine,
    transposeTab,
    reshapeTab,
    reverseTab,
    sliceTab,
    strideTab,
    diagTab,
    window1DTab,
    concatTab,

    -- * Monoid Carriers, Wrappers & Reductions (`Monoid`)
    TensorStorage,
    TensorCarrier (..),
    CommutativeMonoid,
    Sum (..),
    Product (..),
    MaxT (..),
    MinT (..),
    LogSumExp (..),
    LogAddExp (..),
    AllT (..),
    AnyT (..),
    XorT (..),
    foldMapIx,
    reduceIx,
    sumIx,
    sumDims,
    prodIx,
    maxIx,
    minIx,
    argminIx,
    argmaxIx,
    logSumExpIx,
    anyIx,
    allIx,

    -- * Commutative-Monoid Scatter (`CommutativeMonoid`)
    scatter,
    scatterM,
    scatterAdd,

    -- * Sequential & Parallel Associative / Kogge-Stone Scans & On-Device Iteration
    scanIx,
    assocScan,
    assocScanIx,
    koggeStoneScan,
    koggeStoneAccum,
    koggeStoneScanPoly,
    koggeStoneAffineScan,
    iterateSteps,
    iterateStepsWithCtx,
    iterateStepsWithIterCtx,
    IterCtx (..),
    GIterCtx (..),

    -- * Open-World Backdoor Primitives & Metadata Annotations
    (:&:) (..),
    HExprsDSL (..),
    KernelArgSpecs,
    KernelArgs (..),
    callScalarPrim,
    mkPairE,
    fstPairE,
    sndPairE,
    GStructPackDSL (..),
    GStructUnpackDSL (..),
    packStructE,
    unpackStructE,
    callKernelPrim,
    callKernelPrimOut,
    callKernelPrim2,
    callKernelPrim3,
    annotateExpr,
    annotateTab,
    withLayoutHint,
  )
where

import Data.Complex (Complex)
import Data.Functor.Rep (Representable (..))
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import qualified GHC.Generics as G
import GHC.TypeLits (KnownSymbol)
import GHC.TypeNats (KnownNat, natVal)
import Janus.Tensor.Algebra
  ( AllT (..),
    AnyT (..),
    CommutativeMonoid,
    LogAddExp (..),
    LogSumExp (..),
    MaxT (..),
    MinT (..),
    Product (..),
    Sum (..),
    TensorScalar (..),
    XorT (..),
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutHintAttrKey)
import Janus.Tensor.Custom (KernelPrimSpec, OutIdx (..), ScalarPrimSpec)
import Janus.Tensor.Foil
  ( Distinct,
    Scope,
    mkHOASName,
    nameOf,
    withFresh,
    withFresh2,
  )
import Janus.Tensor.IR
  ( (:&:) (..),
    Expr (..),
    GStructPackDSL (..),
    GStructUnpackDSL (..),
    HExprsDSL (..),
    HNodeArgs (..),
    Ix,
    IxExpr (..),
    RawExpr (EOrd),
    RawIx (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeHNodeArgs (..),
    TNode (..),
    Tab (..),
    TensorCarrier (..),
    TensorStorage,
    TensorTab,
    appendSomeHNodeArgs,
    buildNode,
    evalHExprsDSL,
    evalHExprsDSLConst,
    evalIxExpr,
    fromNode,
    fstPairE,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    ixExprFromVar,
    ixExprShape,
    liftRawNode,
    logAddExpT,
    mapExpr1,
    mapExpr2,
    mapExpr3,
    materialize,
    memoClosedNode,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkExprOpen,
    mkGuardedAffine,
    mkIf,
    AffineScanAttr (..),
    affineScanAttrKey,
    mkImagPart,
    mkIndex,
    mkInput,
    mkIterate,
    mkKernelCall,
    mkKernelPrimNode,
    mkKernelPrimOut,
    mkLet,
    mkLeviCivitaPrim,
    mkLit,
    mkMkComplex,
    mkOrd,
    mkPairE,
    mkRawIxPair,
    mkRawIxTag,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkScalarPrim,
    mkScalarVar,
    mkScan,
    mkScatter,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    packStructE,
    rawIxShape,
    rawNodeShape,
    reifyMonoid,
    sinkClosedNode,
    sndPairE,
    tryCloseNode,
    unExpr,
    unpackStructE,
  )
import Janus.Tensor.Index
  ( Dim,
    DimsToIx,
    IxAffine,
    IxFin,
    IxIso,
    IxKind (..),
    IxMorph (..),
    IxPrism,
    IxSet (..),
    SIx (..),
    affineDst,
    affineSrc,
    eqSIx,
    isoDst,
    isoSrc,
    ixDiag,
    ixRev,
    ixReshape,
    ixSlice,
    ixStride,
    ixSwap,
    ixWindow1D,
    prismDst,
    prismSrc,
    sixStaticSize,
  )
import Janus.Tensor.Types (PrimAttrMap, emptyPrimAttrs, insertPrimAttr)

--------------------------------------------------------------------------------
-- 1. Scalar Literals (Num / Fractional / Floating instances live in Janus.Tensor.IR)
--------------------------------------------------------------------------------

lit :: (TensorScalar a, Show a) => a -> Expr a
lit x = ExprConst (mkLit x)

--------------------------------------------------------------------------------
-- 2. Special Math, Booleans, Comparisons, Casts, & Conditionals
--------------------------------------------------------------------------------

lgammaT, digammaT, trigammaT, erfT, erfcT, erfinvT, log1pT, expm1T, rsqrtT ::
  (TensorScalar a, Floating a) => Expr a -> Expr a
lgammaT = mapExpr1 (mkUnOp ULGamma)
digammaT = mapExpr1 (mkUnOp UDigamma)
trigammaT = mapExpr1 (mkUnOp UTrigamma)
erfT = mapExpr1 (mkUnOp UErf)
erfcT = mapExpr1 (mkUnOp UErfc)
erfinvT = mapExpr1 (mkUnOp UErfInv)
log1pT = mapExpr1 (mkUnOp ULog1p)
expm1T = mapExpr1 (mkUnOp UExpm1)
rsqrtT = mapExpr1 (mkUnOp URsqrt)

-- | Complex conjugate (identity on real\/integral scalars, complex conjugate
-- on 'Complex Float' and 'Complex Double').
conjT :: (TensorScalar a) => Expr a -> Expr a
conjT = mapExpr1 (mkUnOp UConj)

-- | Real part of a staged complex scalar expression.
realPartT :: (TensorScalar (Complex a), TensorScalar a) => Expr (Complex a) -> Expr a
realPartT = mapExpr1 mkRealPart

-- | Imaginary part of a staged complex scalar expression.
imagPartT :: (TensorScalar (Complex a), TensorScalar a) => Expr (Complex a) -> Expr a
imagPartT = mapExpr1 mkImagPart

-- | Construct a staged complex scalar expression @r :+ i@.
mkComplexT :: (TensorScalar (Complex a), TensorScalar a) => Expr a -> Expr a -> Expr (Complex a)
mkComplexT = mapExpr2 mkMkComplex

-- | Squared magnitude @|z|^2 = re(z)^2 + im(z)^2@ of a complex scalar.
magSqT :: (TensorScalar (Complex a), TensorScalar a, Num a, Show a) => Expr (Complex a) -> Expr a
magSqT z =
  let r = realPartT z
      i = imagPartT z
   in r * r + i * i

-- | Magnitude @|z| = sqrt(re(z)^2 + im(z)^2)@ of a complex scalar.
magT :: (TensorScalar (Complex a), TensorScalar a, Floating a, Show a) => Expr (Complex a) -> Expr a
magT = sqrt . magSqT

-- | Branch-free unrolled recurrence + Bernoulli asymptotic series for the
-- tetragamma function @psi_2(x) = d/dx trigamma(x)@ for @x > 0@ (accurate to
-- @< 1e-13@ in Double across all Janus CPU and CUDA backends).
tetragammaT ::
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Expr a ->
  Expr a
tetragammaT x0 =
  -- O(8) linear-AST shift (zero exponential select nesting):
  -- For k = 0..7, x_k = x0 + k is shifted whenever x_k < 8.
  let ks = [0 .. 7 :: Int]
      shifts = [select ((x0 + lit (fromIntegral k)) .< 8) 1 0 | k <- ks]
      x = x0 + foldl (+) 0 shifts
      acc =
        foldl
          (+)
          0
          [ let xk = x0 + lit (fromIntegral k)
             in select (xk .< 8) (negate 2 / (xk * xk * xk)) 0
            | k <- ks
          ]
      invX = 1 / x
      invX2 = invX * invX
      invX3 = invX2 * invX
      invX4 = invX2 * invX2
   in acc
        - invX2
        - invX3
        - invX4
          * ( (1 / 2)
                - invX2
                  * ( (1 / 6)
                        - invX2
                          * ( (1 / 6)
                                - invX2 * ((3 / 10) - invX2 * (5 / 6))
                            )
                    )
            )

trueT, falseT :: Expr Bool
trueT = lit True
falseT = lit False

bnot :: Expr Bool -> Expr Bool
bnot = mapExpr1 (mkUnOp UNot)

(.&&), (.||) :: Expr Bool -> Expr Bool -> Expr Bool
(.&&) = mapExpr2 (mkBinOp BAnd)
(.||) = mapExpr2 (mkBinOp BOr)
infixr 3 .&&
infixr 2 .||

(.==), (./=), (.<), (.<=), (.>), (.>=) :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr Bool
(.==) = mapExpr2 (mkCmp CEq)
(./=) = mapExpr2 (mkCmp CNe)
(.<) = mapExpr2 (mkCmp CLt)
(.<=) = mapExpr2 (mkCmp CLe)
(.>) = mapExpr2 (mkCmp CGt)
(.>=) = mapExpr2 (mkCmp CGe)
infix 4 .==, ./=, .<, .<=, .>, .>=

select :: (TensorScalar a) => Expr Bool -> Expr a -> Expr a -> Expr a
select = mapExpr3 mkSelect

-- | Branch-free staged maximum @select (a .> b) a b@.
maxT :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
maxT a b = select (a .> b) a b

-- | Branch-free staged minimum @select (a .< b) a b@.
minT :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
minT a b = select (a .< b) a b

-- | Short-circuiting scalar conditional: evaluates the condition first and
-- executes only the taken branch (safe for division-by-zero, @log(<=0)@,
-- and reverse-mode AD guards without NaN leakage from the untaken branch).
ifT :: (TensorScalar a) => Expr Bool -> Expr a -> Expr a -> Expr a
ifT = mapExpr3 mkIf

-- | Alias for 'ifT'.
condT :: (TensorScalar a) => Expr Bool -> Expr a -> Expr a -> Expr a
condT = ifT

--------------------------------------------------------------------------------
-- 2B. Kronecker Deltas & Levi-Civita Symbols
--------------------------------------------------------------------------------

-- | Kronecker delta @delta_{i, j}@ over any index set @i@: returns @1@ when
-- @i == j@ and @0@ otherwise. Automatically triggers sparse-support lowering
-- in 'forIx', index unification in 'sumIx'/'EReduce', and optimal diagonal
-- updates in 'ClusterFor'/'ClusterContract'.
kronecker :: (TensorScalar a, Num a, Show a) => IxExpr i -> IxExpr i -> Expr a
kronecker i j = select (ixOrd i .== ixOrd j) (lit 1) (lit 0)

-- | Scaled Kronecker delta @delta_{i, j} * val@ encoded directly as
-- @select (ixOrd i .== ixOrd j) val 0@ (exact even for non-finite @val@, with
-- zero multiplication overhead).
kroneckerScale :: (TensorScalar a, Num a, Show a) => IxExpr i -> IxExpr i -> Expr a -> Expr a
kroneckerScale i j val = select (ixOrd i .== ixOrd j) val (lit 0)

-- | Ordinal-level Kronecker delta @delta(a, b)@ on raw @Expr Int64@ ordinals
-- (useful for shifted/banded diagonals such as @kroneckerOrd (ixOrd i) (ixOrd j + 1)@
-- or cross-shape index comparisons).
kroneckerOrd :: (TensorScalar a, Num a, Show a) => Expr Int64 -> Expr Int64 -> Expr a
kroneckerOrd a b = select (a .== b) (lit 1) (lit 0)

-- | Multi-way hyperdiagonal Kronecker delta @delta_{i_1, i_2, ..., i_r}@:
-- returns @1@ when all indices in the list are equal and @0@ otherwise.
kroneckerAll :: (TensorScalar a, Num a, Show a) => [IxExpr i] -> Expr a
kroneckerAll [] = lit 1
kroneckerAll [_] = lit 1
kroneckerAll (x : xs) =
  let xOrd = ixOrd x
      cond = foldr1 (.&&) [xOrd .== ixOrd y | y <- xs]
   in select cond (lit 1) (lit 0)

-- | Generalized antisymmetric Kronecker delta
-- @delta^{i_1 ... i_k}_{j_1 ... j_k} = sum_{sigma in S_k} sgn(sigma) prod_r delta_{i_r, j_{sigma(r)}}@.
generalizedKronecker :: (TensorScalar a, Num a, Show a) => [IxExpr i] -> [IxExpr i] -> Expr a
generalizedKronecker is js
  | length is /= length js =
      error ("generalizedKronecker: mismatched index list lengths (" <> show (length is) <> " vs " <> show (length js) <> ")")
  | null is = lit 1
  | length is == 1 =
      case (is, js) of
        ([i0], [j0]) -> kronecker i0 j0
        _ -> lit 1
  | otherwise =
      let k = length is
          iOrds = map ixOrd is
          jOrds = map ixOrd js
          perms = permsWithParity [0 .. k - 1]
          mkTerm (sgn, perm) =
            let cond = foldr1 (.&&) [io .== (jOrds !! p) | (io, p) <- zip iOrds perm]
             in select cond (lit (fromIntegral sgn)) (lit 0)
       in foldl1 (+) (map mkTerm perms)
  where
    permsWithParity :: [Int] -> [(Int, [Int])]
    permsWithParity [] = [(1, [])]
    permsWithParity xs =
      [ (if even pos then s else negate s, x : rest)
        | (pos, x) <- zip [0 :: Int ..] xs,
          let remXs = take pos xs <> drop (pos + 1) xs,
          (s, rest) <- permsWithParity remXs
      ]

-- | Arbitrary $d$-dimensional symbolic Levi-Civita symbol @eps_{i_1 ... i_d}@
-- over @IxFin d@. Simplifies algebraically in 'Fuse' / 'EReduce' / 'Contract'
-- (duplicate-index annihilation, generalized epsilon-delta contraction, exact
-- $d!$ / $q!$ permutation expansion, and $d!$-element sparse patch lowering).
leviCivita :: forall d a. (KnownNat d, TensorScalar a, Num a, Show a) => [IxExpr (IxFin d)] -> Expr a
leviCivita ixs =
  let d = fromIntegral (natVal (Proxy @d)) :: Int
   in if length ixs /= d
        then error ("leviCivita: expected " <> show d <> " indices, got " <> show (length ixs))
        else
          let ordEs = map ixOrd ixs
           in mkExprOpen (\sc -> mkLeviCivitaPrim d (map (`unExpr` sc) ordEs))

-- | 2D Levi-Civita symbol @eps_{i j}@ on @IxFin 2@.
leviCivita2 :: (TensorScalar a, Num a, Show a) => IxExpr (IxFin 2) -> IxExpr (IxFin 2) -> Expr a
leviCivita2 i j = leviCivita @2 [i, j]

-- | 3D Levi-Civita symbol @eps_{i j k}@ on @IxFin 3@.
leviCivita3 :: (TensorScalar a, Num a, Show a) => IxExpr (IxFin 3) -> IxExpr (IxFin 3) -> IxExpr (IxFin 3) -> Expr a
leviCivita3 i j k = leviCivita @3 [i, j, k]

-- | 4D Levi-Civita symbol @eps_{i j k l}@ on @IxFin 4@.
leviCivita4 :: (TensorScalar a, Num a, Show a) => IxExpr (IxFin 4) -> IxExpr (IxFin 4) -> IxExpr (IxFin 4) -> IxExpr (IxFin 4) -> Expr a
leviCivita4 i j k l = leviCivita @4 [i, j, k, l]

-- | Scoped scalar let-binding preventing HOAS AST duplication inside 'forIx'
-- and scalar expressions. Evaluates @rhs@ once and binds it to a fresh scalar
-- variable in @body@.
letExpr ::
  (TensorScalar a, TensorScalar b) =>
  Expr a ->
  (Expr a -> Expr b) ->
  Expr b
letExpr rhsE bodyF = mkExprOpen $ \sc ->
  let rhs = unExpr rhsE sc
   in withFresh sc $ \b sc' ->
        let vRef = mkExprOpen (\scUse -> mkScalarVar (mkHOASName (nameOf b) scUse) "let_v")
            body = unExpr (bodyF vRef) sc'
         in mkLet b rhs body

castT :: (TensorScalar a, TensorScalar b) => Expr a -> Expr b
castT = mapExpr1 mkCast

quotT, remT :: (TensorScalar a, Integral a) => Expr a -> Expr a -> Expr a
quotT = mapExpr2 (mkBinOp BQuot)
remT = mapExpr2 (mkBinOp BRem)

floorT, ceilT, truncT, roundT :: (TensorScalar a, Floating a) => Expr a -> Expr a
floorT = mapExpr1 (mkUnOp UFloor)
ceilT = mapExpr1 (mkUnOp UCeil)
truncT = mapExpr1 (mkUnOp UTrunc)
roundT = mapExpr1 (mkUnOp URound)

fmodT :: (TensorScalar a, Floating a) => Expr a -> Expr a -> Expr a
fmodT = mapExpr2 (mkBinOp BFMod)

--------------------------------------------------------------------------------
-- 3. Index Expressions & Dex-Style Tables
--------------------------------------------------------------------------------

-- | Automatic DAG sharing for closed scalar tables built with 'forIx':
-- closed @Tab i (Expr a)@ tables are memoized once into a canonical 'RawNode'
-- (so downstream fusion / ILP scheduling decides what to fuse vs. materialize
-- without exponential HOAS blowup), while open inner tables and non-'Expr'
-- host/curried tables remain pure functions.
class AutoShareTab (a :: K.Type) where
  autoShareTab :: (IxSet i) => (IxExpr i -> a) -> Tab i a

instance {-# OVERLAPPING #-} (TensorScalar b) => AutoShareTab (Expr b) where
  autoShareTab f = letTab (Tab six f)

instance {-# OVERLAPPABLE #-} AutoShareTab a where
  autoShareTab = Tab six

-- | Dex-style table builder: @forIx (\\i -> body i)@.
-- Automatically shares closed @Tab i (Expr a)@ tables into canonical IR DAG
-- nodes so manual 'letTab' annotations are unnecessary.
forIx :: forall i a. (IxSet i, AutoShareTab a) => (IxExpr i -> a) -> Tab i a
forIx = autoShareTab

-- | N-dimensional table builder accepting a @[Dim]@ type application directly,
-- e.g. @forDims \@[Sta 5, Sta 6, Dyn "n"] $ \\(i :. j :. k :. IxNil) -> ...@.
forDims :: forall ds a. (IxSet (DimsToIx ds), AutoShareTab a) => (Ix ds -> a) -> TensorTab ds a
forDims = forIx @(DimsToIx ds)

-- | Dex-style table indexing: @t ! i@.
(!) :: Tab i a -> IxExpr i -> a
(!) = tabIndex
infixl 9 !

ixOrd :: IxExpr i -> Expr Int64
ixOrd (IxExprConst (RIxFromOrd _ e)) = ExprConst e
ixOrd (IxExprConst ix) = ExprConst (mkOrd ix)
ixOrd ix = mkExprOpen (\sc -> case evalIxExpr sc ix of RIxFromOrd _ e -> e; r -> mkOrd r)

ixFstView :: IxExpr (IxProd i j) -> IxExpr i
ixFstView (IxExprConst (RIxPair a _)) = IxExprConst a
ixFstView (IxExprConst p) = IxExprConst (RIxFst p)
ixFstView ix =
  let SIxProd sa _ = ixExprShape ix
   in IxExprOpen sa (\sc -> case evalIxExpr sc ix of RIxPair a _ -> a; p -> RIxFst p)

ixSndView :: IxExpr (IxProd i j) -> IxExpr j
ixSndView (IxExprConst (RIxPair _ b)) = IxExprConst b
ixSndView (IxExprConst p) = IxExprConst (RIxSnd p)
ixSndView ix =
  let SIxProd _ sb = ixExprShape ix
   in IxExprOpen sb (\sc -> case evalIxExpr sc ix of RIxPair _ b -> b; p -> RIxSnd p)

-- | Smart pair constructor with η-collapse: @IxPair (RIxFst p) (RIxSnd p) === p@,
-- preserving 1-to-1 'RIxVar' identity for fusion, contraction recognition, and ILP.
mkIxPair :: IxExpr i -> IxExpr j -> IxExpr (IxProd i j)
mkIxPair (IxExprConst a) (IxExprConst b) = IxExprConst (mkRawIxPair a b)
mkIxPair a b =
  IxExprOpen (SIxProd (ixExprShape a) (ixExprShape b)) (\sc -> mkRawIxPair (evalIxExpr sc a) (evalIxExpr sc b))

ixUntagView :: IxExpr (IxTagged s i) -> IxExpr i
ixUntagView (IxExprConst (RIxTag _ a)) = IxExprConst a
ixUntagView (IxExprConst p) = IxExprConst (RIxUntag p)
ixUntagView ix =
  let SIxTagged _ s = ixExprShape ix
   in IxExprOpen s (\sc -> case evalIxExpr sc ix of RIxTag _ a -> a; p -> RIxUntag p)

mkIxTag :: (KnownSymbol s) => Proxy s -> IxExpr i -> IxExpr (IxTagged s i)
mkIxTag p (IxExprConst a) = IxExprConst (mkRawIxTag p a)
mkIxTag p a =
  IxExprOpen (SIxTagged p (ixExprShape a)) (\sc -> mkRawIxTag p (evalIxExpr sc a))

mkIxFromOrd :: SIx i -> Expr Int64 -> IxExpr i
mkIxFromOrd sh (ExprConst (EOrd _ ix))
  | Just Refl <- eqSIx sh (rawIxShape ix) = IxExprConst ix
mkIxFromOrd sh (ExprConst e) = IxExprConst (RIxFromOrd sh e)
mkIxFromOrd sh (ExprOpen f) =
  IxExprOpen sh $ \sc ->
    case f sc of
      EOrd _ ix | Just Refl <- eqSIx sh (rawIxShape ix) -> ix
      e -> RIxFromOrd sh e

ixConstView :: IxExpr i -> Maybe Int
ixConstView (IxExprConst (RIxConst k _)) = Just k
ixConstView _ = Nothing

ixInLView :: IxExpr (IxSum i j) -> Maybe (IxExpr i)
ixInLView (IxExprInL _ a) = Just a
ixInLView (IxExprConst (RIxInL _ a)) = Just (IxExprConst a)
ixInLView (IxExprConst (RIxConst k (SIxSum sa _)))
  | Just nA <- sixStaticSize sa,
    k >= 0 && k < nA =
      Just (IxExprConst (RIxConst k sa))
ixInLView _ = Nothing

ixInRView :: IxExpr (IxSum i j) -> Maybe (IxExpr j)
ixInRView (IxExprInR _ b) = Just b
ixInRView (IxExprConst (RIxInR _ b)) = Just (IxExprConst b)
ixInRView (IxExprConst (RIxConst k (SIxSum sa sb)))
  | Just nA <- sixStaticSize sa,
    k >= nA =
      Just (IxExprConst (RIxConst (k - nA) sb))
ixInRView _ = Nothing

-- | Structural cons/uncons witness for N-dimensional indices @Ix (d ': ds)@
-- over 'DimsToIx' (zero trailing 'IxUnit').
class IxConsShape (d :: Dim) (ds :: [Dim]) where
  ixSplitCons :: Ix (d ': ds) -> (Ix '[d], Ix ds)
  ixMkCons :: Ix '[d] -> Ix ds -> Ix (d ': ds)

instance IxConsShape d '[] where
  ixSplitCons x = (x, IxExprConst (RIxConst 0 SIxUnit))
  ixMkCons x _ = x

instance IxConsShape d (d2 ': ds) where
  ixSplitCons p = (ixFstView p, ixSndView p)
  ixMkCons = mkIxPair

-- | Unit index pattern (bidirectional, exhaustive for @IxExpr IxUnit@).
pattern IxUnit :: IxExpr IxUnit
pattern IxUnit <- (const () -> ())
  where
    IxUnit = IxExprConst (RIxConst 0 SIxUnit)

{-# COMPLETE IxUnit :: IxExpr #-}

-- | Empty N-dimensional index terminator @Ix '[]@ (alias for 'IxUnit').
pattern IxNil :: Ix '[]
pattern IxNil = IxUnit

{-# COMPLETE IxNil :: IxExpr #-}

-- | N-dimensional index cons/uncons pattern, e.g. @i :. j :. k :. IxNil@ for
-- @Ix [Sta 5, Sta 6, Dyn "n"]@.
infixr 5 :.

pattern (:.) :: (IxConsShape d ds) => Ix '[d] -> Ix ds -> Ix (d ': ds)
pattern x :. xs <- (ixSplitCons -> (x, xs))
  where
    x :. xs = ixMkCons x xs

{-# COMPLETE (:.) :: IxExpr #-}

-- | Product pair index pattern (bidirectional, exhaustive for @IxExpr (IxProd i j)@).
pattern IxPair :: IxExpr i -> IxExpr j -> IxExpr (IxProd i j)
pattern IxPair a b <- ((\p -> (ixFstView p, ixSndView p)) -> (a, b))
  where
    IxPair = mkIxPair

{-# COMPLETE IxPair :: IxExpr #-}

-- | Right-nested 3D index pattern matching 'Tensor3Tab' and @Ix [d1, d2, d3]@.
pattern IxTriple :: IxExpr i -> IxExpr j -> IxExpr k -> IxExpr (IxProd i (IxProd j k))
pattern IxTriple i j k = IxPair i (IxPair j k)

{-# COMPLETE IxTriple :: IxExpr #-}

-- | Right-nested 4D index pattern matching 'Tensor4Tab' and @Ix [d1, d2, d3, d4]@.
pattern IxQuad :: IxExpr i -> IxExpr j -> IxExpr k -> IxExpr l -> IxExpr (IxProd i (IxProd j (IxProd k l)))
pattern IxQuad i j k l = IxPair i (IxPair j (IxPair k l))

{-# COMPLETE IxQuad :: IxExpr #-}

-- | Tagged index pattern (bidirectional, exhaustive for @IxExpr (IxTagged s i)@).
pattern IxTag :: (KnownSymbol s) => IxExpr i -> IxExpr (IxTagged s i)
pattern IxTag a <- (ixUntagView -> a)
  where
    IxTag = mkIxTag Proxy

{-# COMPLETE IxTag :: IxExpr #-}

-- | Ordinal @Expr Int64@ view & constructor (bidirectional, exhaustive for any @IxSet i@).
pattern IxOrd :: (IxSet i) => Expr Int64 -> IxExpr i
pattern IxOrd e <- (ixOrd -> e)
  where
    IxOrd e = mkIxFromOrd six e

{-# COMPLETE IxOrd :: IxExpr #-}

-- | Static constant index literal (bidirectional; partial match for host 'tabulate').
pattern IxConst :: (IxSet i) => Int -> IxExpr i
pattern IxConst k <- (ixConstView -> Just k)
  where
    IxConst k = IxExprConst (RIxConst k six)

-- | Left sum injection (bidirectional for static/const sums; use 'ixCase' for
-- runtime branching on @IxSum@ loop variables).
pattern IxInL :: (IxSet j) => IxExpr i -> IxExpr (IxSum i j)
pattern IxInL a <- (ixInLView -> Just a)
  where
    IxInL a = case a of
      IxExprConst r -> IxExprConst (RIxInL six r)
      _ -> IxExprInL six a

-- | Right sum injection (bidirectional for static/const sums; use 'ixCase' for
-- runtime branching on @IxSum@ loop variables).
pattern IxInR :: (IxSet i) => IxExpr j -> IxExpr (IxSum i j)
pattern IxInR b <- (ixInRView -> Just b)
  where
    IxInR b = case b of
      IxExprConst r -> IxExprConst (RIxInR six r)
      _ -> IxExprInR six b

-- | Eliminator for coproduct index sets @IxSum i j@ (enables pure block concat
-- and piecewise padding without collective primitives!).
ixCase ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a) =>
  IxExpr (IxSum i j) ->
  (IxExpr i -> Expr a) ->
  (IxExpr j -> Expr a) ->
  Expr a
ixCase ix fL fR =
  let sa = six @i
      sb = six @j
      o = ixOrd ix
      nA = ixSizeExpr sa
      isL = o .< nA
      ixL = mkIxFromOrd sa (select isL o 0)
      ixR = mkIxFromOrd sb (select isL 0 (o - nA))
   in select isL (fL ixL) (fR ixR)

ixSizeExpr :: SIx i -> Expr Int64
ixSizeExpr sh = ExprConst (mkShapeSize sh)

-- | Runtime cardinality of an index set @i@ as @Expr Int64@.
shapeSize :: forall i. (IxSet i) => Expr Int64
shapeSize = ixSizeExpr (six @i)

inputNode :: forall i a. (IxSet i, TensorScalar a) => Text.Text -> TNode i a
inputNode nm = TNode (\_ -> mkInput nm (six @i))

inputTab :: forall i a. (IxSet i, TensorScalar a) => Text.Text -> Tab i (Expr a)
inputTab = fromNode . inputNode

-- | Explicitly share/materialize a 'Tab' into a named DAG node (now performed
-- automatically by 'forIx' and 'fromNode' for closed tables).
letTab :: (TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
letTab tab =
  case memoClosedNode (materialize tab) of
    Left raw ->
      Tab (rawNodeShape raw) $ \case
        IxExprConst rIx -> ExprConst (mkIndex raw rIx)
        ix -> mkExprOpen (\sc -> mkIndex (sinkClosedNode raw) (evalIxExpr sc ix))
    Right _ -> tab

--------------------------------------------------------------------------------
-- 4. Structured Optic Views (`Reindex`)
--------------------------------------------------------------------------------

reindex :: (TensorScalar a) => IxMorph i j -> Tab j (Expr a) -> Tab i (Expr a)
reindex morph tab =
  case memoClosedNode (materialize tab) of
    Left raw -> fromNode (liftRawNode (mkReindex morph raw))
    Right _ -> case morph of
      MorphIso iso ->
        Tab (isoSrc iso) $ \case
          IxExprConst r -> tab ! IxExprConst (RIxApplyIso iso r)
          ix -> tab ! IxExprOpen (isoDst iso) (\sc -> RIxApplyIso iso (evalIxExpr sc ix))
      MorphPrism pr ->
        Tab (prismSrc pr) $ \case
          IxExprConst r -> tab ! IxExprConst (RIxApplyPrism pr r)
          ix -> tab ! IxExprOpen (prismDst pr) (\sc -> RIxApplyPrism pr (evalIxExpr sc ix))
      MorphAffine aff ->
        Tab (affineSrc aff) $ \ix ->
          mkExprOpen $ \sc ->
            let rIx = evalIxExpr sc ix
             in withFresh sc $ \b sc' ->
                  mkGuardedAffine aff rIx b (unExpr (tab ! ixExprFromVar (nameOf b) (affineDst aff)) sc')

reindexIso :: (TensorScalar a) => IxIso i j -> Tab j (Expr a) -> Tab i (Expr a)
reindexIso = reindex . MorphIso

reindexPrism :: (TensorScalar a) => IxPrism i j -> Tab j (Expr a) -> Tab i (Expr a)
reindexPrism = reindex . MorphPrism

reindexAffine :: (TensorScalar a) => IxAffine i j -> Tab j (Expr a) -> Tab i (Expr a)
reindexAffine = reindex . MorphAffine

transposeTab :: (IxSet i, IxSet j, TensorScalar a) => Tab (IxProd i j) (Expr a) -> Tab (IxProd j i) (Expr a)
transposeTab = reindexIso ixSwap

reshapeTab :: (IxSet i, IxSet j, TensorScalar a) => Tab j (Expr a) -> Tab i (Expr a)
reshapeTab = reindexIso ixReshape

reverseTab :: (IxSet i, TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
reverseTab = reindexIso ixRev

sliceTab :: (IxSet i, IxSet j, TensorScalar a) => Int -> Tab j (Expr a) -> Tab i (Expr a)
sliceTab off = reindexPrism (ixSlice off)

strideTab :: (IxSet i, IxSet j, TensorScalar a) => Int -> Int -> Tab j (Expr a) -> Tab i (Expr a)
strideTab off st = reindexPrism (ixStride off st)

diagTab :: (IxSet i, TensorScalar a) => Tab (IxProd i i) (Expr a) -> Tab i (Expr a)
diagTab = reindexPrism ixDiag

window1DTab ::
  (IxSet o, IxSet k, IxSet inp, TensorScalar a) =>
  Int ->
  Int ->
  Int ->
  Tab inp (Expr a) ->
  Tab (IxProd o k) (Expr a)
window1DTab st dil pad = reindexAffine (ixWindow1D st dil pad)

concatTab ::
  (IxSet i, IxSet j, TensorScalar a) =>
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  Tab (IxSum i j) (Expr a)
concatTab tL tR = forIx $ \ix -> ixCase ix (tL !) (tR !)

--------------------------------------------------------------------------------
-- 5. Monoid Reductions (`Monoid`)
--------------------------------------------------------------------------------

-- | Parallel reduction over index set @i@ into any standard Haskell 'Monoid'
-- carrier @m@ (e.g. 'Sum', 'Product', 'MaxT', 'MinT', 'LogSumExp', tuples,
-- custom @newtype@\/@data@ records, or 'Janus.Data.HKD.JanusStruct' records
-- @s Expr@).
foldMapIx ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  (IxExpr i -> m) ->
  m
foldMapIx bodyFn =
  fromStorageExpr $
    mkExprOpen $ \sc ->
      let sh = six @i
       in withFresh sc $ \b sc' ->
            let body = unExpr (toStorageExpr (bodyFn (ixExprFromVar (nameOf b) sh))) sc'
             in mkReduce (reifyMonoid @m) sh b body

-- | Alias for 'foldMapIx'.
reduceIx ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  (IxExpr i -> m) ->
  m
reduceIx = foldMapIx

sumIx :: (IxSet i, TensorScalar a, Num a, Show a) => (IxExpr i -> Expr a) -> Expr a
sumIx f = getSum (foldMapIx (Sum . f))

-- | N-dimensional sum accepting a @[Dim]@ type application directly,
-- e.g. @sumDims \@[Sta 5, Dyn "n"] $ \\(i :. j :. k :. IxNil) -> ...@.
sumDims :: forall ds a. (IxSet (DimsToIx ds), TensorScalar a, Num a, Show a) => (Ix ds -> Expr a) -> Expr a
sumDims = sumIx @(DimsToIx ds)

prodIx :: (IxSet i, TensorScalar a, Num a, Show a) => (IxExpr i -> Expr a) -> Expr a
prodIx f = getProduct (foldMapIx (Product . f))

maxIx :: (IxSet i, TensorScalar a, Ord a, Show a) => (IxExpr i -> Expr a) -> Expr a
maxIx f = getMaxT (foldMapIx (MaxT . f))

minIx :: (IxSet i, TensorScalar a, Ord a, Show a) => (IxExpr i -> Expr a) -> Expr a
minIx f = getMinT (foldMapIx (MinT . f))

-- | Single-pass associative/commutative @(bestVal, bestIdx)@ monoid carriers
-- for 'argminIx' and 'argmaxIx' (stores as 'SIMDPair' supporting hardware
-- CUDA warp-shuffle reductions with zero intermediate array materialization!).
data ArgMinPair a = ArgMinPair !(Expr a) !(Expr Int64)
  deriving (G.Generic)

instance (TensorScalar a, Ord a, Show a) => Semigroup (ArgMinPair a) where
  ArgMinPair v1 i1 <> ArgMinPair v2 i2 =
    let take1 = (i2 .< 0) .|| ((i1 .>= 0) .&& ((v1 .< v2) .|| ((v1 .== v2) .&& (i1 .<= i2))))
     in ArgMinPair (select take1 v1 v2) (select take1 i1 i2)

instance (TensorScalar a, Ord a, Show a) => Monoid (ArgMinPair a) where
  mempty =
    case scalarMaxIdentity (Proxy @a) of
      Just hi -> ArgMinPair (lit hi) (lit (-1))
      Nothing -> error ("argminIx: no identity element for scalar type " <> show (scalarName (Proxy @a)))

data ArgMaxPair a = ArgMaxPair !(Expr a) !(Expr Int64)
  deriving (G.Generic)

instance (TensorScalar a, Ord a, Show a) => Semigroup (ArgMaxPair a) where
  ArgMaxPair v1 i1 <> ArgMaxPair v2 i2 =
    let take1 = (i2 .< 0) .|| ((i1 .>= 0) .&& ((v1 .> v2) .|| ((v1 .== v2) .&& (i1 .<= i2))))
     in ArgMaxPair (select take1 v1 v2) (select take1 i1 i2)

instance (TensorScalar a, Ord a, Show a) => Monoid (ArgMaxPair a) where
  mempty =
    case scalarMinIdentity (Proxy @a) of
      Just lo -> ArgMaxPair (lit lo) (lit (-1))
      Nothing -> error ("argmaxIx: no identity element for scalar type " <> show (scalarName (Proxy @a)))

-- | Lowest-ordinal index @k in [0, |i|)@ attaining the minimum of @f@
-- (returns @0@ if @|i| == 0@). Single-pass @(bestVal, bestIdx)@ monoid
-- reduction evaluating @f@ once per index with zero intermediate buffer!
argminIx ::
  forall i a.
  (IxSet i, TensorScalar a, Ord a, Show a) =>
  (IxExpr i -> Expr a) ->
  Expr Int64
argminIx f =
  let ArgMinPair _ bestIdx = foldMapIx @i (\ix -> ArgMinPair (f ix) (ixOrd ix))
   in select (bestIdx .>= 0) bestIdx 0

-- | Lowest-ordinal index @k in [0, |i|)@ attaining the maximum of @f@
-- (returns @0@ if @|i| == 0@). Single-pass @(bestVal, bestIdx)@ monoid
-- reduction evaluating @f@ once per index with zero intermediate buffer!
argmaxIx ::
  forall i a.
  (IxSet i, TensorScalar a, Ord a, Show a) =>
  (IxExpr i -> Expr a) ->
  Expr Int64
argmaxIx f =
  let ArgMaxPair _ bestIdx = foldMapIx @i (\ix -> ArgMaxPair (f ix) (ixOrd ix))
   in select (bestIdx .>= 0) bestIdx 0

logSumExpIx :: (IxSet i, TensorScalar a, Floating a, Ord a, Show a) => (IxExpr i -> Expr a) -> Expr a
logSumExpIx f = getLogSumExp (foldMapIx (LogSumExp . f))

anyIx :: (IxSet i) => (IxExpr i -> Expr Bool) -> Expr Bool
anyIx f = getAnyT (foldMapIx (AnyT . f))

allIx :: (IxSet i) => (IxExpr i -> Expr Bool) -> Expr Bool
allIx f = getAllT (foldMapIx (AllT . f))

--------------------------------------------------------------------------------
-- 6. Commutative-Monoid Scatter (`CommutativeMonoid`)
--------------------------------------------------------------------------------

-- | Generalized parallel scatter parameterized by ANY Haskell
-- 'CommutativeMonoid' (using native hardware @atomicAdd@\/@atomicMax@\/@atomicMin@
-- when recognized from the IR, and generic lock-free 32\/64-bit @atomicCAS@ for
-- arbitrary user commutative monoids).
scatter ::
  forall i j m.
  (IxSet i, IxSet j, CommutativeMonoid m, TensorCarrier m) =>
  (IxExpr j -> IxExpr i) ->
  (IxExpr j -> m) ->
  Tab i m
scatter dstIxFn valFn =
  fmap fromStorageExpr $
    fromNode $
      TNode $ \sc ->
        let si = six @i
            sj = six @j
         in withFresh sc $ \b sc' ->
              let ixVar = ixExprFromVar (nameOf b) sj
                  dstIx = evalIxExpr sc' (dstIxFn ixVar)
                  valE = unExpr (toStorageExpr (valFn ixVar)) sc'
               in mkScatter (reifyMonoid @m) si sj b dstIx valE

-- | Alias for 'scatter'.
scatterM ::
  forall i j m.
  (IxSet i, IxSet j, CommutativeMonoid m, TensorCarrier m) =>
  (IxExpr j -> IxExpr i) ->
  (IxExpr j -> m) ->
  Tab i m
scatterM = scatter

scatterAdd ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Num a, Show a) =>
  (IxExpr j -> IxExpr i) ->
  (IxExpr j -> Expr a) ->
  Tab i (Expr a)
scatterAdd dstIxFn valFn = fmap getSum (scatter dstIxFn (Sum . valFn))

--------------------------------------------------------------------------------
-- 7. Sequential & Parallel Associative Scans
--------------------------------------------------------------------------------

-- | Sequential scan over @i@: @out[t] = step(carry_{t-1}, xs ! t)@ with
-- @carry_{-1} = initCarry@.
scanIx ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  Expr a ->
  Tab i (Expr a) ->
  (Expr a -> Expr a -> Expr a) ->
  Tab i (Expr a)
scanIx initE xs stepFn = fromNode $ TNode $ \sc ->
  let sh = six @i
      initR = unExpr initE sc
      xsR = unTNode (materialize xs) sc
   in withFresh2 sc $ \bC bX sc2 ->
        let cExpr = mkExprOpen (\scUse -> mkScalarVar (mkHOASName (nameOf bC) scUse) "scan_c")
            xExpr = mkExprOpen (\scUse -> mkScalarVar (mkHOASName (nameOf bX) scUse) "scan_x")
            stepBody = unExpr (stepFn cExpr xExpr) sc2
         in mkScan sh initR xsR bC bX stepBody

-- | Work-efficient parallel associative inclusive prefix scan over any standard
-- Haskell 'Monoid' (order-preserving for non-commutative monoids on both
-- Argobots CPU and CUDA GPU, with selectable serial fallback via 'CompileConfig').
assocScan ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  Tab i m ->
  Tab i m
assocScan xs =
  let rawIn = fmap toStorageExpr xs
      rawOut = fromNode $ TNode $ \lvl ->
        mkAssocScan (reifyMonoid @m) (six @i) (unTNode (materialize rawIn) lvl)
   in fmap fromStorageExpr rawOut

-- | Alias for 'assocScan'.
assocScanIx ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  Tab i m ->
  Tab i m
assocScanIx = assocScan

-- | Parallel Kogge-Stone associative inclusive prefix scan over any standard
-- Haskell 'Monoid' (alias for 'assocScan').
koggeStoneScan ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  Tab i m ->
  Tab i m
koggeStoneScan = assocScan

-- | Parallel Kogge-Stone monoid accumulation: runs 'koggeStoneScan' and returns
-- the terminal accumulated monoid value (or 'mempty' when @|i| == 0@).
koggeStoneAccum ::
  forall i m.
  (IxSet i, Monoid m, TensorCarrier m) =>
  Tab i m ->
  m
koggeStoneAccum xs =
  let scanned = fmap toStorageExpr (koggeStoneScan xs)
      n = ixSizeExpr (six @i)
      lastIx = IxOrd @i (select (n .> 0) (n - 1) 0)
      emptyE = toStorageExpr (mempty :: m)
   in fromStorageExpr (select (n .> 0) (scanned ! lastIx) emptyE)

-- | Purely polymorphic @ceil(log2 n)@-stage Kogge-Stone parallel prefix
-- network over ANY associative binary operator @combine@ on a statically-sized
-- 'Tab'. Preserves left-to-right order for non-commutative monoids (such as
-- affine SSM/Mamba recurrences) and composes directly with polymorphic AD
-- numbers ('Dual', 'Rev', 'DOFJet').
koggeStoneScanPoly ::
  forall i a.
  (IxSet i) =>
  -- | Per-stage sharing barrier (e.g. 'letTab' for @Expr@ tables, or @id@).
  (Tab i a -> Tab i a) ->
  -- | Associative combine @(left <> right)@.
  (a -> a -> a) ->
  -- | Conditional element selector @sel cond thenVal elseVal@.
  (Expr Bool -> a -> a -> a) ->
  Tab i a ->
  Tab i a
koggeStoneScanPoly share combine sel xs0 =
  case sixStaticSize (six @i) of
    Just n ->
      let offsets = takeWhile (< n) (iterate (* 2) (1 :: Int))
       in foldl step (share xs0) offsets
    Nothing ->
      error "Janus.Tensor.DSL.koggeStoneScanPoly: requires statically-sized IxSet; use koggeStoneScan for IxDyn"
  where
    step cur d =
      share $
        Tab (six @i) $ \ix@(IxOrd o) ->
          let dE = lit (fromIntegral d :: Int64)
              hasPrev = o .>= dE
              prevIx = IxOrd @i (select hasPrev (o - dE) 0)
           in sel hasPrev (combine (cur ! prevIx) (cur ! ix)) (cur ! ix)

-- | Associative affine recurrence monoid carrier @(a, b)@ with composition
-- @(a1, b1) <> (a2, b2) = (a2 * a1, a2 * b1 + b2)@ backed by 'SIMDPair'.
data AffineScanPair a = AffineScanPair !(Expr a) !(Expr a)
  deriving (G.Generic)

instance (TensorScalar a, Num a, Show a) => Semigroup (AffineScanPair a) where
  AffineScanPair a1 b1 <> AffineScanPair a2 b2 = AffineScanPair (a2 * a1) (a2 * b1 + b2)

instance (TensorScalar a, Num a, Show a) => Monoid (AffineScanPair a) where
  mempty = AffineScanPair (lit 1) (lit 0)

-- | Parallel @O(log n)@-depth associative affine recurrence scan computing
-- @h[t] = a[t] * h[t-1] + b[t]@ with @h[-1] = 0@ (the non-commutative affine
-- monoid for linear RNNs / SSMs / Mamba). Lowered via a single 'NAssocScan'
-- over 'SIMDPair' @(a, b)@ (supports both static and dynamic 'IxDyn' shapes,
-- zero intermediate barrier stages, and barrier-free parallel AD).
koggeStoneAffineScan ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
koggeStoneAffineScan as0 bs0 =
  let asN = materialize as0
      bsN = materialize bs0
      asT = fromNode asN
      bsT = fromNode bsN
      scanned = assocScan (forIx @i (\ix -> AffineScanPair (asT ! ix) (bsT ! ix)))
      outTab = forIx @i (\ix -> let AffineScanPair _ h = scanned ! ix in h)
      outNode = materialize outTab
   in fromNode $ TNode $ \sc ->
        let asR = unTNode asN sc
            bsR = unTNode bsN sc
            outR = unTNode outNode sc
         in case (tryCloseNode asR, tryCloseNode bsR) of
              (Just asC, Just bsC) ->
                let attrs = insertPrimAttr affineScanAttrKey (AffineScanAttr (six @i) asC bsC) emptyPrimAttrs
                 in mkAnnotateNode attrs outR
              _ -> outR

--------------------------------------------------------------------------------
-- 8. Open-World Backdoor Primitives & Metadata Annotations
--------------------------------------------------------------------------------

-- | Maps any Haskell product of 'Tab's (unit @()@, a single @Tab sh (Expr a)@,
-- right-associated @Tab :&: rest@, or 2..5-tuples of 'Tab's) to the exact
-- type-level @(shape, scalar)@ spec list expected by 'KernelPrimSpec'.
type family KernelArgSpecs (x :: K.Type) :: [(IxKind, K.Type)] where
  KernelArgSpecs () = '[]
  KernelArgSpecs (Tab sh (Expr a)) = '[ '(sh, a)]
  KernelArgSpecs (Tab sh (Expr a) :&: rest) = '(sh, a) ': KernelArgSpecs rest
  KernelArgSpecs (Tab s1 (Expr a1), Tab s2 (Expr a2)) = '[ '(s1, a1), '(s2, a2)]
  KernelArgSpecs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3)) =
    '[ '(s1, a1), '(s2, a2), '(s3, a3)]
  KernelArgSpecs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3), Tab s4 (Expr a4)) =
    '[ '(s1, a1), '(s2, a2), '(s3, a3), '(s4, a4)]
  KernelArgSpecs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3), Tab s4 (Expr a4), Tab s5 (Expr a5)) =
    '[ '(s1, a1), '(s2, a2), '(s3, a3), '(s4, a4), '(s5, a5)]

-- | Typed argument marshaling for 'callKernelPrim' \/ 'callKernelPrimOut' \/
-- 'callKernelPrim2' \/ 'callKernelPrim3' without @HNodesDSL@\/@HTCons@\/@HTNil@.
class KernelArgs (x :: K.Type) where
  evalKernelArgs :: (Distinct n) => Scope n -> x -> HNodeArgs n (KernelArgSpecs x)

instance KernelArgs () where
  evalKernelArgs _ () = HNNil

instance (TensorScalar a) => KernelArgs (Tab sh (Expr a)) where
  evalKernelArgs sc t = HNCons (unTNode (materialize t) sc) HNNil

instance (TensorScalar a, KernelArgs rest) => KernelArgs (Tab sh (Expr a) :&: rest) where
  evalKernelArgs sc (t :&: rest) = HNCons (unTNode (materialize t) sc) (evalKernelArgs sc rest)

instance (TensorScalar a1, TensorScalar a2) => KernelArgs (Tab s1 (Expr a1), Tab s2 (Expr a2)) where
  evalKernelArgs sc (t1, t2) =
    HNCons (unTNode (materialize t1) sc) (HNCons (unTNode (materialize t2) sc) HNNil)

instance
  (TensorScalar a1, TensorScalar a2, TensorScalar a3) =>
  KernelArgs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3))
  where
  evalKernelArgs sc (t1, t2, t3) =
    HNCons
      (unTNode (materialize t1) sc)
      (HNCons (unTNode (materialize t2) sc) (HNCons (unTNode (materialize t3) sc) HNNil))

instance
  (TensorScalar a1, TensorScalar a2, TensorScalar a3, TensorScalar a4) =>
  KernelArgs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3), Tab s4 (Expr a4))
  where
  evalKernelArgs sc (t1, t2, t3, t4) =
    HNCons
      (unTNode (materialize t1) sc)
      ( HNCons
          (unTNode (materialize t2) sc)
          (HNCons (unTNode (materialize t3) sc) (HNCons (unTNode (materialize t4) sc) HNNil))
      )

instance
  (TensorScalar a1, TensorScalar a2, TensorScalar a3, TensorScalar a4, TensorScalar a5) =>
  KernelArgs (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3), Tab s4 (Expr a4), Tab s5 (Expr a5))
  where
  evalKernelArgs sc (t1, t2, t3, t4, t5) =
    HNCons
      (unTNode (materialize t1) sc)
      ( HNCons
          (unTNode (materialize t2) sc)
          ( HNCons
              (unTNode (materialize t3) sc)
              (HNCons (unTNode (materialize t4) sc) (HNCons (unTNode (materialize t5) sc) HNNil))
          )
      )

-- | Generic representation helper for 'IterCtx'.
class GIterCtx (f :: K.Type -> K.Type) where
  gEvalIterCtx :: (Distinct n) => Scope n -> f p -> SomeHNodeArgs n
  gMkSymIterCtx :: Int -> f p -> (f p, Int)

instance GIterCtx G.U1 where
  gEvalIterCtx _ G.U1 = SomeHNodeArgs HNNil
  gMkSymIterCtx k G.U1 = (G.U1, k)

instance (IterCtx c) => GIterCtx (G.K1 i c) where
  gEvalIterCtx sc (G.K1 x) = evalIterCtx sc x
  gMkSymIterCtx k (G.K1 x) =
    let (sx, k') = mkSymIterCtx k x
     in (G.K1 sx, k')

instance (GIterCtx f) => GIterCtx (G.M1 i t f) where
  gEvalIterCtx sc (G.M1 x) = gEvalIterCtx sc x
  gMkSymIterCtx k (G.M1 x) =
    let (sx, k') = gMkSymIterCtx k x
     in (G.M1 sx, k')

instance (GIterCtx f, GIterCtx g) => GIterCtx (f G.:*: g) where
  gEvalIterCtx sc (a G.:*: b) = appendSomeHNodeArgs (gEvalIterCtx sc a) (gEvalIterCtx sc b)
  gMkSymIterCtx k0 (a G.:*: b) =
    let (sa, k1) = gMkSymIterCtx k0 a
        (sb, k2) = gMkSymIterCtx k1 b
     in (sa G.:*: sb, k2)

-- | Class of arbitrary heterogeneous loop-invariant contexts for on-device
-- compiled iteration ('iterateStepsWithIterCtx', 'Janus.Tensor.Pack.iterateWithCtx'):
-- supports @()@, @Tab sh (Expr a)@, @Expr a@, @a :&: b@, tuples up to 6-tuples,
-- and any 'G.Generic' product record.
class IterCtx (x :: K.Type) where
  evalIterCtx :: (Distinct n) => Scope n -> x -> SomeHNodeArgs n
  mkSymIterCtx :: Int -> x -> (x, Int)

instance IterCtx () where
  evalIterCtx _ () = SomeHNodeArgs HNNil
  mkSymIterCtx k () = ((), k)

instance (TensorScalar a) => IterCtx (Tab sh (Expr a)) where
  evalIterCtx sc t = SomeHNodeArgs (HNCons (unTNode (materialize t) sc) HNNil)
  mkSymIterCtx !k t = (fromNode (liftRawNode (mkInput (iterCtxInputName k) (tabShape t))), k + 1)

instance (TensorScalar a) => IterCtx (Expr a) where
  evalIterCtx sc e = SomeHNodeArgs (HNCons (unTNode (materialize (forIx @IxUnit (const e))) sc) HNNil)
  mkSymIterCtx !k _ = (fromNode (liftRawNode (mkInput (iterCtxInputName k) SIxUnit)) ! IxUnit, k + 1)

instance (IterCtx a, IterCtx b) => IterCtx (a :&: b) where
  evalIterCtx sc (a :&: b) = appendSomeHNodeArgs (evalIterCtx sc a) (evalIterCtx sc b)
  mkSymIterCtx k0 (a :&: b) =
    let (sa, k1) = mkSymIterCtx k0 a
        (sb, k2) = mkSymIterCtx k1 b
     in (sa :&: sb, k2)

instance (IterCtx a, IterCtx b) => IterCtx (a, b) where
  evalIterCtx sc (a, b) = appendSomeHNodeArgs (evalIterCtx sc a) (evalIterCtx sc b)
  mkSymIterCtx k0 (a, b) =
    let (sa, k1) = mkSymIterCtx k0 a
        (sb, k2) = mkSymIterCtx k1 b
     in ((sa, sb), k2)

instance (IterCtx a, IterCtx b, IterCtx c) => IterCtx (a, b, c) where
  evalIterCtx sc (a, b, c) =
    appendSomeHNodeArgs (evalIterCtx sc a) (appendSomeHNodeArgs (evalIterCtx sc b) (evalIterCtx sc c))
  mkSymIterCtx k0 (a, b, c) =
    let (sa, k1) = mkSymIterCtx k0 a
        (sb, k2) = mkSymIterCtx k1 b
        (sc', k3) = mkSymIterCtx k2 c
     in ((sa, sb, sc'), k3)

instance (IterCtx a, IterCtx b, IterCtx c, IterCtx d) => IterCtx (a, b, c, d) where
  evalIterCtx sc (a, b, c, d) =
    appendSomeHNodeArgs (evalIterCtx sc (a, b)) (evalIterCtx sc (c, d))
  mkSymIterCtx k0 (a, b, c, d) =
    let ((sa, sb), k1) = mkSymIterCtx k0 (a, b)
        ((sc', sd), k2) = mkSymIterCtx k1 (c, d)
     in ((sa, sb, sc', sd), k2)

instance (IterCtx a, IterCtx b, IterCtx c, IterCtx d, IterCtx e) => IterCtx (a, b, c, d, e) where
  evalIterCtx sc (a, b, c, d, e) =
    appendSomeHNodeArgs (evalIterCtx sc (a, b, c)) (evalIterCtx sc (d, e))
  mkSymIterCtx k0 (a, b, c, d, e) =
    let ((sa, sb, sc'), k1) = mkSymIterCtx k0 (a, b, c)
        ((sd, se), k2) = mkSymIterCtx k1 (d, e)
     in ((sa, sb, sc', sd, se), k2)

instance (IterCtx a, IterCtx b, IterCtx c, IterCtx d, IterCtx e, IterCtx f) => IterCtx (a, b, c, d, e, f) where
  evalIterCtx sc (a, b, c, d, e, f) =
    appendSomeHNodeArgs (evalIterCtx sc (a, b, c)) (evalIterCtx sc (d, e, f))
  mkSymIterCtx k0 (a, b, c, d, e, f) =
    let ((sa, sb, sc'), k1) = mkSymIterCtx k0 (a, b, c)
        ((sd, se, sf), k2) = mkSymIterCtx k1 (d, e, f)
     in ((sa, sb, sc', sd, se, sf), k2)

instance {-# OVERLAPPABLE #-} (G.Generic x, GIterCtx (G.Rep x)) => IterCtx x where
  evalIterCtx sc x = gEvalIterCtx sc (G.from x)
  mkSymIterCtx k x =
    let (gx, k') = gMkSymIterCtx k (G.from x)
     in (G.to gx, k')

-- | First-class on-device iterative loop with arbitrary heterogeneous
-- loop-invariant context ('IterCtx': @Tab@, @Expr@, @:&:@, tuples, or 'G.Generic' records).
--
-- Runs @|steps|@ iterations of @stepFn@ entirely inside the compiled CPU or
-- single cooperative CUDA kernel using O(1) ping-pong buffers (with automatic
-- loop-invariant code motion of step-independent subgraphs), returning
-- @(finalState, allDiagnostics)@ projected over a single shared 'NIterate' IR
-- node.
iterateStepsWithIterCtx ::
  forall steps ctx st diag a.
  (IxSet steps, IterCtx ctx, IxSet st, IxSet diag, TensorScalar a) =>
  (Expr Int64 -> ctx -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  ctx ->
  Tab st (Expr a) ->
  (Tab st (Expr a), Tab (IxProd steps diag) (Expr a))
iterateStepsWithIterCtx stepFn ctxVal initTab =
  let !symT = fromNode (liftRawNode (mkInput iterStepInputName SIxUnit)) ! IxUnit
      !symSt = fromNode (liftRawNode (mkInput iterStateInputName (six @st)))
      !(symCtx, _) = mkSymIterCtx 0 ctxVal
      !stepBody = buildNode (materialize (stepFn symT symCtx symSt))
      !rawRes =
        fromNode $
          TNode $ \lvl ->
            case evalIterCtx lvl ctxVal of
              SomeHNodeArgs ctxArgs ->
                mkIterate
                  (six @steps)
                  ctxArgs
                  (six @st)
                  (six @diag)
                  (unTNode (materialize initTab) lvl)
                  stepBody
      finalSt = Tab (six @st) (\i -> rawRes ! IxInL i)
      allDiags = Tab (six @(IxProd steps diag)) (\j -> rawRes ! IxInR j)
   in (finalSt, allDiags)

-- | Single-context specialization of 'iterateStepsWithIterCtx' (context element
-- type @c@ may differ from state\/diagnostic element type @a@).
iterateStepsWithCtx ::
  forall steps ctx st diag c a.
  (IxSet steps, IxSet ctx, IxSet st, IxSet diag, TensorScalar c, TensorScalar a) =>
  (Expr Int64 -> Tab ctx (Expr c) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Tab ctx (Expr c) ->
  Tab st (Expr a) ->
  (Tab st (Expr a), Tab (IxProd steps diag) (Expr a))
iterateStepsWithCtx = iterateStepsWithIterCtx @steps @(Tab ctx (Expr c)) @st @diag @a

-- | Context-free specialization of 'iterateStepsWithIterCtx'.
iterateSteps ::
  forall steps st diag a.
  (IxSet steps, IxSet st, IxSet diag, TensorScalar a) =>
  (Expr Int64 -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Tab st (Expr a) ->
  (Tab st (Expr a), Tab (IxProd steps diag) (Expr a))
iterateSteps stepFn =
  iterateStepsWithIterCtx @steps @() @st @diag @a (\t () st -> stepFn t st) ()

callScalarPrim ::
  (TensorScalar ret) =>
  ScalarPrimSpec args ret ->
  HExprsDSL args ->
  Expr ret
callScalarPrim spec args =
  case evalHExprsDSLConst args of
    Just rArgs -> ExprConst (mkScalarPrim spec rArgs)
    Nothing -> mkExprOpen (\l -> mkScalarPrim spec (evalHExprsDSL l args))

-- | Invoke a single-output 'KernelPrimSpec'.
callKernelPrim ::
  (KernelArgs args, KernelArgSpecs args ~ inSpecs, TensorScalar a) =>
  KernelPrimSpec inSpecs '[ '(outShape, a)] ->
  args ->
  Tab outShape (Expr a)
callKernelPrim spec args = fromNode $ TNode (\l -> mkKernelPrimNode spec (evalKernelArgs l args))

-- | Project output @idx@ from a multi-output 'KernelPrimSpec'. Multiple
-- projections of the same @(spec, args)@ share one canonical Merkle-hashed
-- 'KernelCall' and execute the kernel ONCE.
callKernelPrimOut ::
  (KernelArgs args, KernelArgSpecs args ~ inSpecs, TensorScalar a) =>
  KernelPrimSpec inSpecs outSpecs ->
  args ->
  OutIdx outSpecs outShape a ->
  Tab outShape (Expr a)
callKernelPrimOut spec args idx =
  fromNode $ TNode (\l -> mkKernelPrimOut (mkKernelCall spec (evalKernelArgs l args)) idx)

-- | Invoke a 2-output 'KernelPrimSpec', returning both typed output tables
-- backed by a single shared 'KernelCall'.
callKernelPrim2 ::
  (KernelArgs args, KernelArgSpecs args ~ inSpecs, TensorScalar a1, TensorScalar a2) =>
  KernelPrimSpec inSpecs '[ '(sh1, a1), '(sh2, a2)] ->
  args ->
  (Tab sh1 (Expr a1), Tab sh2 (Expr a2))
callKernelPrim2 spec args =
  ( callKernelPrimOut spec args OZ,
    callKernelPrimOut spec args (OS OZ)
  )

-- | Invoke a 3-output 'KernelPrimSpec', returning all three typed output
-- tables backed by a single shared 'KernelCall'.
callKernelPrim3 ::
  (KernelArgs args, KernelArgSpecs args ~ inSpecs, TensorScalar a1, TensorScalar a2, TensorScalar a3) =>
  KernelPrimSpec inSpecs '[ '(sh1, a1), '(sh2, a2), '(sh3, a3)] ->
  args ->
  (Tab sh1 (Expr a1), Tab sh2 (Expr a2), Tab sh3 (Expr a3))
callKernelPrim3 spec args =
  ( callKernelPrimOut spec args OZ,
    callKernelPrimOut spec args (OS OZ),
    callKernelPrimOut spec args (OS (OS OZ))
  )

-- | Curry a 2D table @Tab (IxProd i j) a@ into @Tab i (Tab j a)@.
curryTab :: (IxSet i, IxSet j) => Tab (IxProd i j) a -> Tab i (Tab j a)
curryTab t = tabulate (\i -> tabulate (\j -> t ! IxPair i j))

-- | Uncurry a nested table @Tab i (Tab j a)@ into @Tab (IxProd i j) a@.
uncurryTab :: (IxSet i, IxSet j) => Tab i (Tab j a) -> Tab (IxProd i j) a
uncurryTab t = tabulate (\(IxPair i j) -> (t ! i) ! j)

annotateExpr :: (TensorScalar a) => PrimAttrMap -> Expr a -> Expr a
annotateExpr attrs = mapExpr1 (mkAnnotateExpr attrs)

annotateTab :: (TensorScalar a) => PrimAttrMap -> Tab i (Expr a) -> Tab i (Expr a)
annotateTab attrs tab = fromNode $ TNode (\l -> mkAnnotateNode attrs (unTNode (materialize tab) l))

-- | Attach an explicit physical 'TensorLayout' hint (e.g., Morton Z-order,
-- N-D Hilbert, tiled, diagonal, packed triangular, interleaved, or
-- hierarchical) to an intermediate table for the ILP optimizer and lowerings.
withLayoutHint :: (TensorScalar a) => TensorLayout -> Tab i (Expr a) -> Tab i (Expr a)
withLayoutHint lay = annotateTab (insertPrimAttr layoutHintAttrKey lay emptyPrimAttrs)
