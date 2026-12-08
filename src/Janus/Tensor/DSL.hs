{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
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

    -- * Open-World Reductions (`TensorMonoid`)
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

    -- * Open-World Commutative-Monoid Scatter (`TensorCommMonoid`)
    scatterM,
    scatterAdd,

    -- * Sequential & Parallel Associative / Kogge-Stone Scans
    scanIx,
    assocScanIx,
    koggeStoneScan,
    koggeStoneAccum,
    koggeStoneScanPoly,
    koggeStoneAffineScan,

    -- * Open-World Backdoor Primitives & Metadata Annotations
    HExprsDSL (..),
    HNodesDSL (..),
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
import Data.Functor.Identity (Identity (..))
import Data.Functor.Rep (Representable (..))
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import qualified GHC.Generics as G
import GHC.TypeLits (KnownSymbol, sameSymbol, symbolVal)
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Data.HKD
  ( CStruct (..),
    ExpStructVal (..),
    GJanusStructBuild (..),
    GStructPackTypes,
    HStructFields (..),
    JanusStruct,
  )
import Janus.SPMD.Types (ExpPair (..), SIMDPair)
import Janus.Tensor.Algebra
  ( AddOp,
    AndOp,
    LogSumExpOp,
    MaxOp,
    MinOp,
    MulOp,
    OrOp,
    TensorCommMonoid,
    TensorMonoid,
    TensorScalar (..),
    someCommMonoid,
    someMonoid,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutHintAttrKey)
import Janus.Tensor.Custom (HExprs (..), KernelPrimSpec, OutIdx (..), ScalarPrimSpec)
import qualified Janus.Tensor.Custom as Custom
import Janus.Tensor.IR
  ( Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    Ix,
    IxExpr (..),
    RawExpr (EOrd),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    TNode (..),
    Tab (..),
    TensorTab,
    buildExpr,
    fromNode,
    ixExprDigest,
    ixExprShape,
    mapExpr1,
    mapExpr2,
    mapExpr3,
    materialize,
    mkExprOpen,
    memoClosedNode,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkIf,
    mkImagPart,
    mkIndex,
    mkInput,
    mkKernelCall,
    mkKernelPrimNode,
    mkKernelPrimOut,
    mkLet,
    mkLit,
    mkMkComplex,
    mkOrd,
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
    rawNodeShape,
    unExpr,
  )
import Janus.Tensor.Index
  ( Dim,
    DimsToIx,
    IxAffine,
    IxIso,
    IxKind (..),
    IxMorph (..),
    IxPrism,
    IxSet (..),
    SIx (..),
    eqSIx,
    ixDiag,
    ixRev,
    ixReshape,
    ixSlice,
    ixStride,
    ixSwap,
    ixWindow1D,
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

-- | Short-circuiting scalar conditional: evaluates the condition first and
-- executes only the taken branch (safe for division-by-zero, @log(<=0)@,
-- and reverse-mode AD guards without NaN leakage from the untaken branch).
ifT :: (TensorScalar a) => Expr Bool -> Expr a -> Expr a -> Expr a
ifT = mapExpr3 mkIf

-- | Alias for 'ifT'.
condT :: (TensorScalar a) => Expr Bool -> Expr a -> Expr a -> Expr a
condT = ifT

-- | Scoped scalar let-binding preventing HOAS AST duplication inside 'forIx'
-- and scalar expressions. Evaluates @rhs@ once and binds it to a fresh scalar
-- variable in @body@.
letExpr ::
  (TensorScalar a, TensorScalar b) =>
  Expr a ->
  (Expr a -> Expr b) ->
  Expr b
letExpr rhsE bodyF = mkExprOpen $ \l ->
  let rhs = unExpr rhsE l
      vRef = ExprConst (mkScalarVar l (Text.pack ("let_" <> show l)))
      body = unExpr (bodyF vRef) (l + 1)
   in mkLet l rhs body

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
ixOrd (RIxFromOrd _ e) = ExprConst e
ixOrd ix = ExprConst (mkOrd ix)

ixFstView :: IxExpr (IxProd i j) -> IxExpr i
ixFstView (RIxPair a _) = a
ixFstView p = RIxFst p

ixSndView :: IxExpr (IxProd i j) -> IxExpr j
ixSndView (RIxPair _ b) = b
ixSndView p = RIxSnd p

-- | Smart pair constructor with η-collapse: @IxPair (RIxFst p) (RIxSnd p) === p@,
-- preserving 1-to-1 'RIxVar' identity for fusion, contraction recognition, and ILP.
mkIxPair :: IxExpr i -> IxExpr j -> IxExpr (IxProd i j)
mkIxPair (RIxFst p) (RIxSnd q)
  | Just Refl <- eqSIx (ixExprShape p) (ixExprShape q),
    ixExprDigest p == ixExprDigest q =
      p
mkIxPair a b = RIxPair a b

ixUntagView :: IxExpr (IxTagged s i) -> IxExpr i
ixUntagView (RIxTag _ a) = a
ixUntagView p = RIxUntag p

mkIxTag :: (KnownSymbol s) => Proxy s -> IxExpr i -> IxExpr (IxTagged s i)
mkIxTag p (RIxUntag q)
  | SIxTagged p' _ <- ixExprShape q,
    Just Refl <- sameSymbol p p' =
      q
mkIxTag p a = RIxTag p a

mkIxFromOrd :: SIx i -> Expr Int64 -> IxExpr i
mkIxFromOrd sh (ExprConst (EOrd _ ix))
  | Just Refl <- eqSIx sh (ixExprShape ix) = ix
mkIxFromOrd sh e = RIxFromOrd sh (buildExpr e)

ixInLView :: IxExpr (IxSum i j) -> Maybe (IxExpr i)
ixInLView (RIxInL _ a) = Just a
ixInLView (RIxConst k (SIxSum sa _))
  | Just nA <- sixStaticSize sa,
    k >= 0 && k < nA =
      Just (RIxConst k sa)
ixInLView _ = Nothing

ixInRView :: IxExpr (IxSum i j) -> Maybe (IxExpr j)
ixInRView (RIxInR _ b) = Just b
ixInRView (RIxConst k (SIxSum sa sb))
  | Just nA <- sixStaticSize sa,
    k >= nA =
      Just (RIxConst (k - nA) sb)
ixInRView _ = Nothing

-- | Structural cons/uncons witness for N-dimensional indices @Ix (d ': ds)@
-- over 'DimsToIx' (zero trailing 'IxUnit').
class IxConsShape (d :: Dim) (ds :: [Dim]) where
  ixSplitCons :: Ix (d ': ds) -> (Ix '[d], Ix ds)
  ixMkCons :: Ix '[d] -> Ix ds -> Ix (d ': ds)

instance IxConsShape d '[] where
  ixSplitCons x = (x, RIxConst 0 SIxUnit)
  ixMkCons x _ = x

instance IxConsShape d (d2 ': ds) where
  ixSplitCons p = (ixFstView p, ixSndView p)
  ixMkCons = mkIxPair

-- | Unit index pattern (bidirectional, exhaustive for @IxExpr IxUnit@).
pattern IxUnit :: IxExpr IxUnit
pattern IxUnit <- (const () -> ())
  where
    IxUnit = RIxConst 0 SIxUnit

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
pattern IxConst k <- RIxConst k _
  where
    IxConst k = RIxConst k six

-- | Left sum injection (bidirectional for static/const sums; use 'ixCase' for
-- runtime branching on @IxSum@ loop variables).
pattern IxInL :: (IxSet j) => IxExpr i -> IxExpr (IxSum i j)
pattern IxInL a <- (ixInLView -> Just a)
  where
    IxInL = RIxInL six

-- | Right sum injection (bidirectional for static/const sums; use 'ixCase' for
-- runtime branching on @IxSum@ loop variables).
pattern IxInR :: (IxSet i) => IxExpr j -> IxExpr (IxSum i j)
pattern IxInR b <- (ixInRView -> Just b)
  where
    IxInR = RIxInR six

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
      ixL = RIxFromOrd sa (buildExpr (select isL o 0))
      ixR = RIxFromOrd sb (buildExpr (select isL 0 (o - nA)))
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
    Left raw -> Tab (rawNodeShape raw) (\ix -> ExprConst (mkIndex raw ix))
    Right _ -> tab

--------------------------------------------------------------------------------
-- 4. Structured Optic Views (`Reindex`)
--------------------------------------------------------------------------------

reindex :: (TensorScalar a) => IxMorph i j -> Tab j (Expr a) -> Tab i (Expr a)
reindex morph tab = fromNode (TNode (\l -> mkReindex morph (unTNode (materialize tab) l)))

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
-- 5. Open-World Reductions (`TensorMonoid`)
--------------------------------------------------------------------------------

reduceIx ::
  forall op i a.
  (IxSet i, TensorMonoid op a) =>
  Proxy op ->
  (IxExpr i -> Expr a) ->
  Expr a
reduceIx _ bodyFn = mkExprOpen $ \lvl ->
  let sh = six @i
      body = unExpr (bodyFn (RIxVar lvl sh)) (lvl + 1)
   in mkReduce (someMonoid @op @a) sh lvl body

sumIx :: (IxSet i, TensorMonoid AddOp a) => (IxExpr i -> Expr a) -> Expr a
sumIx = reduceIx (Proxy @AddOp)

-- | N-dimensional sum accepting a @[Dim]@ type application directly,
-- e.g. @sumDims \@[Sta 5, Dyn "n"] $ \\(i :. j :. IxNil) -> ...@.
sumDims :: forall ds a. (IxSet (DimsToIx ds), TensorMonoid AddOp a) => (Ix ds -> Expr a) -> Expr a
sumDims = sumIx @(DimsToIx ds)

prodIx :: (IxSet i, TensorMonoid MulOp a) => (IxExpr i -> Expr a) -> Expr a
prodIx = reduceIx (Proxy @MulOp)

maxIx :: (IxSet i, TensorMonoid MaxOp a) => (IxExpr i -> Expr a) -> Expr a
maxIx = reduceIx (Proxy @MaxOp)

minIx :: (IxSet i, TensorMonoid MinOp a) => (IxExpr i -> Expr a) -> Expr a
minIx = reduceIx (Proxy @MinOp)

-- | Lowest-ordinal index @k in [0, |i|)@ attaining the minimum of @f@
-- (returns @0@ if @|i| == 0@). Evaluates @f@ once per index on closed tables.
argminIx ::
  forall i a.
  (IxSet i, TensorScalar a, Ord a, TensorMonoid MinOp a) =>
  (IxExpr i -> Expr a) ->
  Expr Int64
argminIx f =
  let vals = letTab (forIx @i f)
      n = ixSizeExpr (six @i)
   in letExpr (minIx @i (vals !)) $ \best ->
        select
          (n .> 0)
          (minIx @i (\ix -> select ((vals ! ix) .<= best) (ixOrd ix) (lit maxBound)))
          0

-- | Lowest-ordinal index @k in [0, |i|)@ attaining the maximum of @f@
-- (returns @0@ if @|i| == 0@). Evaluates @f@ once per index on closed tables.
argmaxIx ::
  forall i a.
  (IxSet i, TensorScalar a, Ord a, TensorMonoid MaxOp a) =>
  (IxExpr i -> Expr a) ->
  Expr Int64
argmaxIx f =
  let vals = letTab (forIx @i f)
      n = ixSizeExpr (six @i)
   in letExpr (maxIx @i (vals !)) $ \best ->
        select
          (n .> 0)
          (minIx @i (\ix -> select ((vals ! ix) .>= best) (ixOrd ix) (lit maxBound)))
          0

logSumExpIx :: (IxSet i, TensorMonoid LogSumExpOp a) => (IxExpr i -> Expr a) -> Expr a
logSumExpIx = reduceIx (Proxy @LogSumExpOp)

anyIx :: (IxSet i) => (IxExpr i -> Expr Bool) -> Expr Bool
anyIx = reduceIx (Proxy @OrOp)

allIx :: (IxSet i) => (IxExpr i -> Expr Bool) -> Expr Bool
allIx = reduceIx (Proxy @AndOp)

--------------------------------------------------------------------------------
-- 6. Open-World Commutative-Monoid Scatter (`TensorCommMonoid`)
--------------------------------------------------------------------------------

-- | Generalized parallel scatter parameterized by ANY open-world
-- 'TensorCommMonoid'.
scatterM ::
  forall op i j a.
  (IxSet i, IxSet j, TensorCommMonoid op a) =>
  Proxy op ->
  (IxExpr j -> IxExpr i) ->
  (IxExpr j -> Expr a) ->
  Tab i (Expr a)
scatterM _ dstIxFn valFn = fromNode $ TNode $ \lvl ->
  let si = six @i
      sj = six @j
      ixVar = RIxVar lvl sj
      dstIx = dstIxFn ixVar
      valE = unExpr (valFn ixVar) (lvl + 1)
   in mkScatter (someCommMonoid @op @a) si sj lvl dstIx valE

scatterAdd ::
  forall i j a.
  (IxSet i, IxSet j, TensorCommMonoid AddOp a) =>
  (IxExpr j -> IxExpr i) ->
  (IxExpr j -> Expr a) ->
  Tab i (Expr a)
scatterAdd = scatterM (Proxy @AddOp)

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
scanIx initE xs stepFn = fromNode $ TNode $ \lvl ->
  let sh = six @i
      cVar = lvl
      xVar = lvl + 1
      cExpr = ExprConst (mkScalarVar cVar "scan_c")
      xExpr = ExprConst (mkScalarVar xVar "scan_x")
      stepBody = unExpr (stepFn cExpr xExpr) (lvl + 2)
   in mkScan sh (unExpr initE lvl) (unTNode (materialize xs) lvl) cVar xVar stepBody

-- | Work-efficient parallel associative inclusive prefix scan over any
-- open-world 'TensorMonoid' (parallel Kogge-Stone on GPU & Argobots CPU, with
-- selectable serial fallback via 'CompileConfig').
assocScanIx ::
  forall op i a.
  (IxSet i, TensorMonoid op a) =>
  Proxy op ->
  Tab i (Expr a) ->
  Tab i (Expr a)
assocScanIx _ xs = fromNode $ TNode $ \lvl ->
  mkAssocScan (someMonoid @op @a) (six @i) (unTNode (materialize xs) lvl)

-- | Parallel Kogge-Stone associative inclusive prefix scan over any open-world
-- 'TensorMonoid' (alias for 'assocScanIx', lowered via double-buffered parallel
-- Kogge-Stone on Argobots CPU and single-/multi-block Kogge-Stone on CUDA).
koggeStoneScan ::
  forall op i a.
  (IxSet i, TensorMonoid op a) =>
  Proxy op ->
  Tab i (Expr a) ->
  Tab i (Expr a)
koggeStoneScan = assocScanIx

-- | Parallel Kogge-Stone monoid accumulation: runs 'koggeStoneScan' over @op@
-- and returns the final accumulated scalar element.
koggeStoneAccum ::
  forall op i a.
  (IxSet i, TensorMonoid op a) =>
  Proxy op ->
  Tab i (Expr a) ->
  Expr a
koggeStoneAccum p xs =
  let scanned = koggeStoneScan p xs
      n = ixSizeExpr (six @i)
      lastIx = IxOrd @i (select (n .> 0) (n - 1) 0)
   in scanned ! lastIx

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

-- | Parallel @O(log n)@-depth Kogge-Stone affine recurrence scan computing
-- @h[t] = a[t] * h[t-1] + b[t]@ with @h[-1] = 0@ (the non-commutative
-- 'AffineOp' monoid for linear RNNs / SSMs / Mamba).
koggeStoneAffineScan ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
koggeStoneAffineScan as0 bs0 =
  let step (aCur, bCur) d =
        ( forIx @i $ \ix@(IxOrd o) ->
            let dE = lit (fromIntegral d :: Int64)
                hasPrev = o .>= dE
                prevIx = IxOrd @i (select hasPrev (o - dE) 0)
             in select hasPrev ((aCur ! ix) * (aCur ! prevIx)) (aCur ! ix),
          forIx @i $ \ix@(IxOrd o) ->
            let dE = lit (fromIntegral d :: Int64)
                hasPrev = o .>= dE
                prevIx = IxOrd @i (select hasPrev (o - dE) 0)
             in select hasPrev ((aCur ! ix) * (bCur ! prevIx) + (bCur ! ix)) (bCur ! ix)
        )
   in case sixStaticSize (six @i) of
        Just n ->
          let offsets = takeWhile (< n) (iterate (* 2) (1 :: Int))
              (_, bFinal) = foldl step (letTab as0, letTab bs0) offsets
           in bFinal
        Nothing ->
          error "Janus.Tensor.DSL.koggeStoneAffineScan: requires statically-sized IxSet"

--------------------------------------------------------------------------------
-- 8. Open-World Backdoor Primitives & Metadata Annotations
--------------------------------------------------------------------------------

data HExprsDSL (ts :: [K.Type]) where
  HDNil :: HExprsDSL '[]
  HDCons :: (TensorScalar a) => !(Expr a) -> !(HExprsDSL ts) -> HExprsDSL (a ': ts)

evalHExprsDSL :: Int -> HExprsDSL ts -> HExprArgs ts
evalHExprsDSL _ HDNil = HANil
evalHExprsDSL l (HDCons e rest) = HACons (unExpr e l) (evalHExprsDSL l rest)

evalHExprsDSLConst :: HExprsDSL ts -> Maybe (HExprArgs ts)
evalHExprsDSLConst HDNil = Just HANil
evalHExprsDSLConst (HDCons (ExprConst r) rest) = HACons r <$> evalHExprsDSLConst rest
evalHExprsDSLConst (HDCons (ExprOpen _) _) = Nothing

data HNodesDSL (specs :: [(IxKind, K.Type)]) where
  HTNil :: HNodesDSL '[]
  HTCons :: (TensorScalar a) => !(Tab sh (Expr a)) -> !(HNodesDSL rest) -> HNodesDSL ('(sh, a) ': rest)

evalHNodesDSL :: Int -> HNodesDSL specs -> HNodeArgs specs
evalHNodesDSL _ HTNil = HNNil
evalHNodesDSL l (HTCons t rest) = HNCons (unTNode (materialize t) l) (evalHNodesDSL l rest)

callScalarPrim ::
  (TensorScalar ret) =>
  ScalarPrimSpec args ret ->
  HExprsDSL args ->
  Expr ret
callScalarPrim spec args =
  case evalHExprsDSLConst args of
    Just rArgs -> ExprConst (mkScalarPrim spec rArgs)
    Nothing -> mkExprOpen (\l -> mkScalarPrim spec (evalHExprsDSL l args))

-- | Pack two scalar expressions into a fused 'SIMDPair' tensor element.
mkPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr a ->
  Expr b ->
  Expr (SIMDPair a b)
mkPairE ea eb =
  callScalarPrim
    (Custom.mkScalarPrim "pair_mk" lowerPairMk)
    (HDCons ea (HDCons eb HDNil))
  where
    lowerPairMk :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[a, b] -> e (SIMDPair a b)
    lowerPairMk (HECons a (HECons b HENil)) = withJanusType @a @e (withJanusType @b @e (mkPair a b))

-- | Project the first component from a 'SIMDPair' tensor element.
fstPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr (SIMDPair a b) ->
  Expr a
fstPairE ep =
  callScalarPrim
    (Custom.mkScalarPrim "pair_fst" lowerPairFst)
    (HDCons ep HDNil)
  where
    lowerPairFst :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[SIMDPair a b] -> e a
    lowerPairFst (HECons p HENil) = withJanusType @a @e (withJanusType @b @e (fstPair p))

-- | Project the second component from a 'SIMDPair' tensor element.
sndPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr (SIMDPair a b) ->
  Expr b
sndPairE ep =
  callScalarPrim
    (Custom.mkScalarPrim "pair_snd" lowerPairSnd)
    (HDCons ep HDNil)
  where
    lowerPairSnd :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[SIMDPair a b] -> e b
    lowerPairSnd (HECons p HENil) = withJanusType @a @e (withJanusType @b @e (sndPair p))

hExprsToStructFields :: [String] -> HExprs e ts -> HStructFields e ts
hExprsToStructFields _ HENil = HSFNil
hExprsToStructFields (nm : nms) (HECons x rest) = HSFCons nm x (hExprsToStructFields nms rest)
hExprsToStructFields [] (HECons _ _) = error "Janus.Tensor.DSL.hExprsToStructFields: missing field name"

-- | Generic packer collecting an HKD record @s Expr@ into a single
-- 'ScalarPrimSpec' call constructing @Expr (CStruct s)@.
class (GJanusStructBuild repId) => GStructPackDSL (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gPackDSLFields ::
    String ->
    repE p ->
    ([String], HExprsDSL rest) ->
    ([String], HExprsDSL (GStructPackTypes repId rest))

instance (GStructPackDSL fId fE) => GStructPackDSL (G.D1 c fId) (G.D1 c fE) where
  gPackDSLFields nm (G.M1 x) = gPackDSLFields @fId @fE nm x

instance (GStructPackDSL fId fE) => GStructPackDSL (G.C1 c fId) (G.C1 c fE) where
  gPackDSLFields nm (G.M1 x) = gPackDSLFields @fId @fE nm x

instance
  (KnownSymbol name, GStructPackDSL fId fE) =>
  GStructPackDSL (G.S1 ('G.MetaSel ('Just name) u s l) fId) (G.S1 ('G.MetaSel ('Just name) u s l) fE)
  where
  gPackDSLFields _ (G.M1 x) = gPackDSLFields @fId @fE (symbolVal (Proxy @name)) x

instance
  (GStructPackDSL fId fE, GStructPackDSL gId gE) =>
  GStructPackDSL (fId G.:*: gId) (fE G.:*: gE)
  where
  gPackDSLFields nm (fx G.:*: gx) acc =
    gPackDSLFields @fId @fE nm fx (gPackDSLFields @gId @gE nm gx acc)

instance (TensorScalar a) => GStructPackDSL (G.K1 i (Identity a)) (G.K1 i (Expr a)) where
  gPackDSLFields fname (G.K1 x) (nms, rest) = (fname : nms, HDCons x rest)

instance
  ( JanusStruct sub,
    TensorScalar (CStruct sub),
    G.Generic (sub Expr),
    GStructPackDSL (G.Rep (sub Identity)) (G.Rep (sub Expr))
  ) =>
  GStructPackDSL (G.K1 i (sub Identity)) (G.K1 i (sub Expr))
  where
  gPackDSLFields fname (G.K1 subVal) (nms, rest) = (fname : nms, HDCons (packStructE subVal) rest)

-- | Pack a higher-kinded tensor record @s Expr@ into a single by-value
-- @Expr (CStruct s)@ (fuses directly inside @forIx@ / @ClusterAssocScan@!).
packStructE ::
  forall s.
  ( JanusStruct s,
    TensorScalar (CStruct s),
    G.Generic (s Expr),
    GStructPackDSL (G.Rep (s Identity)) (G.Rep (s Expr))
  ) =>
  s Expr ->
  Expr (CStruct s)
packStructE val =
  let (fnames, hArgs) = gPackDSLFields @(G.Rep (s Identity)) @(G.Rep (s Expr)) "" (G.from val) ([], HDNil)
      build :: HStructFields Identity (GStructPackTypes (G.Rep (s Identity)) '[]) -> s Identity
      build fs = G.to (fst (gBuildStructId @(G.Rep (s Identity)) @'[] fs))
      lowerPack ::
        forall e.
        (ExpJanus e, ExpPair e) =>
        HExprs e (GStructPackTypes (G.Rep (s Identity)) '[]) ->
        e (CStruct s)
      lowerPack hs = withJanusType @(CStruct s) @e (mkStructVal build (hExprsToStructFields fnames hs))
   in callScalarPrim
        (Custom.mkScalarPrim ("struct_pack:" <> scalarName (Proxy @(CStruct s))) lowerPack)
        hArgs

structFieldE ::
  forall s a.
  (JanusStruct s, TensorScalar (CStruct s), TensorScalar a) =>
  (s Identity -> a) ->
  String ->
  Expr (CStruct s) ->
  Expr a
structFieldE getter fname es =
  callScalarPrim
    (Custom.mkScalarPrim ("struct_field:" <> scalarName (Proxy @(CStruct s)) <> "." <> Text.pack fname) lowerField)
    (HDCons es HDNil)
  where
    lowerField :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[CStruct s] -> e a
    lowerField (HECons sVal HENil) =
      withJanusType @(CStruct s) @e $
        withJanusType @a @e $
          structFieldVal sVal getter fname

-- | Generic unpacker lazily projecting @Expr (CStruct s)@ into @s Expr@.
class GStructUnpackDSL (s :: (K.Type -> K.Type) -> K.Type) (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gUnpackDSLFields ::
    Expr (CStruct s) ->
    (s Identity -> repId ()) ->
    String ->
    repE ()

instance (GStructUnpackDSL s fId fE) => GStructUnpackDSL s (G.D1 c fId) (G.D1 c fE) where
  gUnpackDSLFields es get nm = G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) nm)

instance (GStructUnpackDSL s fId fE) => GStructUnpackDSL s (G.C1 c fId) (G.C1 c fE) where
  gUnpackDSLFields es get nm = G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) nm)

instance
  (KnownSymbol name, GStructUnpackDSL s fId fE) =>
  GStructUnpackDSL s (G.S1 ('G.MetaSel ('Just name) u ss l) fId) (G.S1 ('G.MetaSel ('Just name) u ss l) fE)
  where
  gUnpackDSLFields es get _ =
    G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) (symbolVal (Proxy @name)))

instance
  (GStructUnpackDSL s fId fE, GStructUnpackDSL s gId gE) =>
  GStructUnpackDSL s (fId G.:*: gId) (fE G.:*: gE)
  where
  gUnpackDSLFields es get nm =
    gUnpackDSLFields @s @fId @fE es ((\(x G.:*: _) -> x) . get) nm
      G.:*: gUnpackDSLFields @s @gId @gE es ((\(_ G.:*: y) -> y) . get) nm

instance
  (JanusStruct s, TensorScalar (CStruct s), TensorScalar a) =>
  GStructUnpackDSL s (G.K1 i (Identity a)) (G.K1 i (Expr a))
  where
  gUnpackDSLFields es get fname =
    G.K1 (structFieldE (runIdentity . G.unK1 . get) fname es)

instance
  ( JanusStruct s,
    JanusStruct sub,
    TensorScalar (CStruct s),
    TensorScalar (CStruct sub),
    G.Generic (sub Expr),
    GStructUnpackDSL sub (G.Rep (sub Identity)) (G.Rep (sub Expr))
  ) =>
  GStructUnpackDSL s (G.K1 i (sub Identity)) (G.K1 i (sub Expr))
  where
  gUnpackDSLFields es get fname =
    let subE = structFieldE (CStruct . G.unK1 . get) fname es :: Expr (CStruct sub)
     in G.K1 (unpackStructE subE)

-- | Lazily unpack @Expr (CStruct s)@ into a higher-kinded tensor record @s Expr@.
-- Unused fields emit zero IR or C instructions.
unpackStructE ::
  forall s.
  ( JanusStruct s,
    TensorScalar (CStruct s),
    G.Generic (s Expr),
    GStructUnpackDSL s (G.Rep (s Identity)) (G.Rep (s Expr))
  ) =>
  Expr (CStruct s) ->
  s Expr
unpackStructE es = G.to (gUnpackDSLFields @s @(G.Rep (s Identity)) @(G.Rep (s Expr)) es G.from "")

-- | Invoke a single-output 'KernelPrimSpec'.
callKernelPrim ::
  (TensorScalar a) =>
  KernelPrimSpec inSpecs '[ '(outShape, a)] ->
  HNodesDSL inSpecs ->
  Tab outShape (Expr a)
callKernelPrim spec args = fromNode $ TNode (\l -> mkKernelPrimNode spec (evalHNodesDSL l args))

-- | Project output @idx@ from a multi-output 'KernelPrimSpec'. Multiple
-- projections of the same @(spec, args)@ share one canonical Merkle-hashed
-- 'KernelCall' and execute the kernel ONCE.
callKernelPrimOut ::
  (TensorScalar a) =>
  KernelPrimSpec inSpecs outSpecs ->
  HNodesDSL inSpecs ->
  OutIdx outSpecs outShape a ->
  Tab outShape (Expr a)
callKernelPrimOut spec args idx =
  fromNode $ TNode (\l -> mkKernelPrimOut (mkKernelCall spec (evalHNodesDSL l args)) idx)

-- | Invoke a 2-output 'KernelPrimSpec', returning both typed output tables
-- backed by a single shared 'KernelCall'.
callKernelPrim2 ::
  (TensorScalar a1, TensorScalar a2) =>
  KernelPrimSpec inSpecs '[ '(sh1, a1), '(sh2, a2)] ->
  HNodesDSL inSpecs ->
  (Tab sh1 (Expr a1), Tab sh2 (Expr a2))
callKernelPrim2 spec args =
  ( callKernelPrimOut spec args OZ,
    callKernelPrimOut spec args (OS OZ)
  )

-- | Invoke a 3-output 'KernelPrimSpec', returning all three typed output
-- tables backed by a single shared 'KernelCall'.
callKernelPrim3 ::
  (TensorScalar a1, TensorScalar a2, TensorScalar a3) =>
  KernelPrimSpec inSpecs '[ '(sh1, a1), '(sh2, a2), '(sh3, a3)] ->
  HNodesDSL inSpecs ->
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
