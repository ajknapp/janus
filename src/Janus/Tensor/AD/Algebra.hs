{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Differentiation rules for the three algebraic strata of
-- @Janus.Tensor.Algebra@:
--
-- 1. Standard Haskell 'Monoid' ('EReduce' & parallel Kogge-Stone 'NAssocScan'):
--    'Sum', 'Product' (100% zero-safe via exclusive prefix/suffix products),
--    'MaxT', 'MinT' (tie-normalized subgradients), 'LogSumExp' &
--    'LogAddExp' (overflow-free softmax-weighted affine/Kogge-Stone scans).
-- 2. 'CommutativeMonoid' ('NRunAccum' / 'AccumM' & 'NScatter'):
--    Dex-style @for@/@accum@ duality for 'Sum', softmax weights for
--    'LogAddExp'/'LogSumExp', tie-normalized routing for 'MaxT'/'MinT',
--    and zero-safe product rules for 'Product'.
-- 3. 'DiffSemiring' ('NContract'):
--    * 'StandardSR': forward sum of contractions, reverse N-ary 'NContract'
--      (feeding directly into the optimal contraction planner & ILP fusion!),
--      and generalized Leibniz contractions for DOF.
--    * 'LogSR': overflow-free posterior-marginal contractions.
--    * 'TropicalMaxSR' / 'TropicalMinSR': tie-normalized Viterbi/shortest-path
--      routing.
module Janus.Tensor.AD.Algebra
  ( -- * Open-World Differentiable Semiring Class
    DiffSemiring (..),

    -- * Reified Built-In Monoid Helpers
    addMonoidSpec,
    mulMonoidSpec,

    -- * IR-Level Dispatch for `EReduce` & Parallel Kogge-Stone `NAssocScan`
    jvpReduceIR,
    vjpReduceWeightIR,
    dofReduceIR,
    jvpAssocScanIR,
    vjpAssocScanIR,
    dofAssocScanIR,
    dofAffineScanIR,

    -- * IR-Level Dispatch for `NScatter` & `NRunAccum` (`AccumM`)
    jvpScatterIR,
    vjpScatterWeightsIR,
    dofScatterIR,
    commMonoidIsAdd,
    commMonoidElementWeight,

    -- * IR-Level Dispatch for `NContract` (Commutative Semirings)
    jvpContractIR,
    vjpContractIR,
    dofContractIR,

    -- * Helpers
    shiftRightTab,
    shiftLeftTab,
    affineScanGeneral,
    reverseAffineScanGeneral,
    dimSpecToSIx,
  )
where

import Data.Complex (Complex)
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import GHC.TypeLits (SomeSymbol (..), someSymbolVal)
import GHC.TypeNats (SomeNat (..), someNatVal)
import qualified Data.Text as Text
import Janus.Tensor.AD.Types
  ( addRawNode,
    conjRawNode,
    isZeroRawNode,
    rawExprInScope,
    rawIxInScope,
    rawNodeInScope,
    tabToRawNode,
    withIxSet,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( LogSR,
    Product (..),
    SomeSemiring (..),
    StandardSR,
    Sum (..),
    TensorScalar,
    TensorSemiring,
    TropicalMaxSR,
    TropicalMinSR,
    someSemiring,
  )
import Janus.Tensor.DSL
  ( IxExpr (IxConst, IxOrd, IxPair),
    forIx,
    ixOrd,
    koggeStoneAffineScan,
    koggeStoneScan,
    lit,
    reverseTab,
    select,
    sumIx,
    (!),
    (.==),
    (.>),
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    NameBinder (..),
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    emptyScope,
    extendScope,
    nameOf,
    withDistinctExt,
    withFresh,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Expr (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    Tab (..),
    fromNode,
    ixExprFromVar,
    mapExpr2,
    materialize,
    mkBinOp,
    mkContract,
    mkLit,
    mkReduce,
    mkRunAccum,
    mkShapeSize,
    rawNodeShape,
    reifyMonoid,
    sinkExpr,
    sinkIx,
    unExpr,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxKind (..),
    IxSet (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    sixFlatDims,
    sixStaticSize,
  )
import Janus.Tensor.ST
  ( accumWrite,
    parForAccum,
    runAccumAdd,
    runTensorST,
    newMTab,
    readMTab,
    writeMTab,
    freezeMTab,
    forST_,
  )

--------------------------------------------------------------------------------
-- 1. Open-World Differentiable Semiring Typeclass & Monoid Helpers
--------------------------------------------------------------------------------

addMonoidSpec :: forall a. (TensorScalar a, Num a, Show a) => MonoidSpec a
addMonoidSpec = reifyMonoid @(Sum (Expr a))

mulMonoidSpec :: forall a. (TensorScalar a, Num a, Show a) => MonoidSpec a
mulMonoidSpec = reifyMonoid @(Product (Expr a))

-- | Open-world witness that a 'TensorSemiring' supports forward, reverse, and
-- DOF differentiation of N-ary 'NContract' hypergraphs.
class (TensorSemiring sr a, Floating a, Ord a, Show a) => DiffSemiring (sr :: K.Type) (a :: K.Type) where
  diffSemiringTag :: Proxy sr -> Proxy a -> Text.Text

--------------------------------------------------------------------------------
-- 2. Shift & Parallel/Dynamic Affine Scan Helpers
--------------------------------------------------------------------------------

-- | Shift a 1D/flat table right by 1 position, inserting @padVal@ at ordinal 0.
shiftRightTab ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  Expr a ->
  Tab i (Expr a) ->
  Tab i (Expr a)
shiftRightTab padVal xs =
  forIx @i $ \ix ->
    let o = ixOrd ix
        isFirst = o .== 0
        prevIx = IxOrd @i (select isFirst 0 (o - 1))
     in select isFirst padVal (xs ! prevIx)

-- | Shift a 1D/flat table left by 1 position, inserting @padVal@ at ordinal @n-1@.
shiftLeftTab ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  Expr a ->
  Tab i (Expr a) ->
  Tab i (Expr a)
shiftLeftTab padVal xs =
  let n = ExprConst (mkShapeSize (six @i))
   in forIx @i $ \ix ->
        let o = ixOrd ix
            isLast = o .== (n - 1)
            nextIx = IxOrd @i (select isLast 0 (o + 1))
         in select isLast padVal (xs ! nextIx)

-- | Solve @h[t] = a[t] * h[t-1] + b[t]@ with @h[-1] = 0@ using parallel
-- @O(log n)@ 'koggeStoneAffineScan' for static shapes, and a clean 'TensorST'
-- loop for dynamic 'IxDyn' shapes.
affineScanGeneral ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
affineScanGeneral as bs =
  case sixStaticSize (six @i) of
    Just _ -> koggeStoneAffineScan as bs
    Nothing ->
      runTensorST $ do
        out <- newMTab (forIx @i (\_ -> 0))
        forST_ @i $ \ix -> do
          let o = ixOrd ix
              isFirst = o .== 0
              prevIx = IxOrd @i (select isFirst 0 (o - 1))
          prev <- readMTab out prevIx
          let hPrev = select isFirst 0 prev
          writeMTab out ix ((as ! ix) * hPrev + (bs ! ix))
        freezeMTab out

-- | Reverse affine recurrence @q[t] = b[t] + a[t] * q[t+1]@ with @q[n] = 0@
-- via reversed 'affineScanGeneral' (parallel Kogge-Stone for static shapes!).
reverseAffineScanGeneral ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
reverseAffineScanGeneral as bs =
  reverseTab (affineScanGeneral (reverseTab as) (reverseTab bs))

--------------------------------------------------------------------------------
-- 3. Closed-Form Parallel AD Rules for Built-in Monoids
--------------------------------------------------------------------------------

-- Sum (addition)
addJvpReduce :: (IxSet i, TensorScalar a, Num a, Show a) => (IxExpr i -> Expr a) -> (IxExpr i -> Expr a) -> Expr a -> Expr a
addJvpReduce _ df _ = sumIx df

addVjpWeight :: (Num (Expr a)) => (IxExpr i -> Expr a) -> Expr a -> IxExpr i -> Expr a
addVjpWeight _ _ _ = 1

addJvpScan :: (IxSet i, TensorScalar a, Num a, Show a) => Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a)
addJvpScan _ _ dx = fmap getSum (koggeStoneScan (fmap Sum dx))

addVjpScan :: (IxSet i, TensorScalar a, Num a, Show a) => Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a)
addVjpScan _ _ cot = reverseTab (fmap getSum (koggeStoneScan (fmap Sum (reverseTab cot))))

-- Product (100% zero-safe via exclusive prefix * suffix products!)
mulExclWeights ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a)
mulExclWeights xs =
  let pref = shiftRightTab 1 (fmap getProduct (koggeStoneScan (fmap Product xs)))
      suff = shiftLeftTab 1 (reverseTab (fmap getProduct (koggeStoneScan (fmap Product (reverseTab xs)))))
   in forIx @i (\ix -> (pref ! ix) * (suff ! ix))

mulJvpReduce ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
mulJvpReduce f df _ =
  let w = mulExclWeights (forIx @i f)
   in sumIx (\ix -> (w ! ix) * df ix)

mulVjpWeight ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  (IxExpr i -> Expr a) ->
  Expr a ->
  IxExpr i ->
  Expr a
mulVjpWeight f _ =
  let w = mulExclWeights (forIx @i f)
   in (w !)

mulJvpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
mulJvpScan xs ys dxs =
  let yPrev = shiftRightTab 1 ys
      bs = forIx @i (\ix -> (yPrev ! ix) * (dxs ! ix))
   in affineScanGeneral xs bs

mulVjpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
mulVjpScan xs ys cot =
  -- q[t] = cot[t] + x[t+1] * q[t+1]; bar_x[t] = y[t-1] * q[t]
  let xNext = shiftLeftTab 0 xs
      q = reverseAffineScanGeneral xNext cot
      yPrev = shiftRightTab 1 ys
   in forIx @i (\ix -> (yPrev ! ix) * (q ! ix))

-- MaxT / MinT (tie-normalized indicator weights for reductions; winning-prefix routing for scans)
extremumVjpWeight ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (IxExpr i -> Expr a) ->
  Expr a ->
  IxExpr i ->
  Expr a
extremumVjpWeight f outE =
  let ties = sumIx @i (\k -> select (f k .== outE) 1 0)
      safeTies = select (ties .> 0) ties 1
   in \ix -> select (f ix .== outE) (1 / safeTies) 0

extremumJvpReduce ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
extremumJvpReduce f df outE =
  let w = extremumVjpWeight f outE
   in sumIx (\ix -> w ix * df ix)

-- For prefix Max/Min scan: y[t] = op(y[t-1], x[t]).
-- If x[t] == y[t] and (t == 0 or y[t-1] /= y[t]), take dx[t]; else carry dy[t-1]
-- (when tied y[t-1] == x[t] == y[t], split 0.5/0.5).
extremumJvpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Fractional a, Ord a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
extremumJvpScan xs ys dxs =
  let yPrev = shiftRightTab 0 ys
      -- a[t] = weight on previous dy[t-1], b[t] = weight on dx[t] * dx[t]
      as = forIx @i $ \ix ->
        let isFirst = ixOrd ix .== 0
            xWins = (xs ! ix) .== (ys ! ix)
            pWins = (yPrev ! ix) .== (ys ! ix)
         in select isFirst 0 (select pWins (select xWins 0.5 1) 0)
      bs = forIx @i $ \ix ->
        let isFirst = ixOrd ix .== 0
            xWins = (xs ! ix) .== (ys ! ix)
            pWins = (yPrev ! ix) .== (ys ! ix)
            wx = select isFirst 1 (select xWins (select pWins 0.5 1) 0)
         in wx * (dxs ! ix)
   in affineScanGeneral as bs

extremumVjpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Fractional a, Ord a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
extremumVjpScan xs ys cot =
  let yPrev = shiftRightTab 0 ys
      aCur = forIx @i $ \ix ->
        let isFirst = ixOrd ix .== 0
            xWins = (xs ! ix) .== (ys ! ix)
            pWins = (yPrev ! ix) .== (ys ! ix)
         in select isFirst 0 (select pWins (select xWins 0.5 1) 0)
      wX = forIx @i $ \ix ->
        let isFirst = ixOrd ix .== 0
            xWins = (xs ! ix) .== (ys ! ix)
            pWins = (yPrev ! ix) .== (ys ! ix)
         in select isFirst 1 (select xWins (select pWins 0.5 1) 0)
      aNext = shiftLeftTab 0 aCur
      q = reverseAffineScanGeneral aNext cot
   in forIx @i (\ix -> (wX ! ix) * (q ! ix))

-- LogSumExp / LogAddExp (100% overflow-free softmax-weighted affine Kogge-Stone scans!)
lseVjpWeight :: (Floating (Expr a)) => (IxExpr i -> Expr a) -> Expr a -> IxExpr i -> Expr a
lseVjpWeight f outE ix = exp (f ix - outE)

lseJvpReduce ::
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
lseJvpReduce f df outE = sumIx (\ix -> exp (f ix - outE) * df ix)

lseJvpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
lseJvpScan xs ys dxs =
  -- dy[t] = exp(y[t-1] - y[t]) * dy[t-1] + exp(x[t] - y[t]) * dx[t]
  -- Both exponents <= 0 so every exp is strictly in [0, 1]!
  let yPrev = shiftRightTab 0 ys
      as = forIx @i $ \ix ->
        let isFirst = ixOrd ix .== 0
         in select isFirst 0 (exp ((yPrev ! ix) - (ys ! ix)))
      bs = forIx @i $ \ix ->
        exp ((xs ! ix) - (ys ! ix)) * (dxs ! ix)
   in affineScanGeneral as bs

lseVjpScan ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
lseVjpScan xs ys cot =
  -- q[t] = cot[t] + exp(y[t] - y[t+1]) * q[t+1]; bar_x[t] = exp(x[t] - y[t]) * q[t]
  let yNext = shiftLeftTab 0 ys
      n = ExprConst (mkShapeSize (six @i))
      aNext = forIx @i $ \ix ->
        let isLast = ixOrd ix .== (n - 1)
         in select isLast 0 (exp ((ys ! ix) - (yNext ! ix)))
      q = reverseAffineScanGeneral aNext cot
   in forIx @i (\ix -> exp ((xs ! ix) - (ys ! ix)) * (q ! ix))

-- Built-in DiffSemiring instances
instance DiffSemiring StandardSR Float where diffSemiringTag _ _ = "StandardSR:f32"
instance DiffSemiring StandardSR Double where diffSemiringTag _ _ = "StandardSR:f64"
instance DiffSemiring LogSR Float where diffSemiringTag _ _ = "LogSR:f32"
instance DiffSemiring LogSR Double where diffSemiringTag _ _ = "LogSR:f64"
instance DiffSemiring TropicalMaxSR Float where diffSemiringTag _ _ = "TropicalMaxSR:f32"
instance DiffSemiring TropicalMaxSR Double where diffSemiringTag _ _ = "TropicalMaxSR:f64"
instance DiffSemiring TropicalMinSR Float where diffSemiringTag _ _ = "TropicalMinSR:f32"
instance DiffSemiring TropicalMinSR Double where diffSemiringTag _ _ = "TropicalMinSR:f64"

--------------------------------------------------------------------------------
-- 4. Runtime Dispatch for `EReduce` & `NAssocScan`
--------------------------------------------------------------------------------

withFloatAddMonoid ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ( ( TensorSemiring StandardSR a,
      TensorSemiring LogSR a,
      Floating a,
      Ord a,
      Show a
    ) =>
    r
  ) ->
  r
withFloatAddMonoid fb k =
  case eqT @a @Double of
    Just Refl -> k
    Nothing -> case eqT @a @Float of
      Just Refl -> k
      Nothing -> fb

withDiffAddMonoid ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ( ( TensorSemiring StandardSR a,
      Floating a,
      Show a
    ) =>
    r
  ) ->
  r
withDiffAddMonoid fb k =
  case (eqT @a @Double, eqT @a @Float, eqT @a @(Complex Double), eqT @a @(Complex Float)) of
    (Just Refl, _, _, _) -> k
    (_, Just Refl, _, _) -> k
    (_, _, Just Refl, _) -> k
    (_, _, _, Just Refl) -> k
    _ -> fb

jvpReduceIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  MonoidSpec a ->
  SIx i ->
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
jvpReduceIR mon sh f df outE =
  withIxSet sh $
    case msFastKind mon of
      MonoidFastAdd -> withDiffAddMonoid @a 0 (addJvpReduce f df outE)
      MonoidFastMul -> withFloatAddMonoid @a 0 (mulJvpReduce f df outE)
      MonoidFastMax -> withFloatAddMonoid @a 0 (extremumJvpReduce f df outE)
      MonoidFastMin -> withFloatAddMonoid @a 0 (extremumJvpReduce f df outE)
      MonoidFastLogAddExp -> withFloatAddMonoid @a 0 (lseJvpReduce f df outE)
      _ -> error "jvpReduceIR: unsupported non-fast MonoidSpec (expected loop desugaring)"

vjpReduceWeightIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  MonoidSpec a ->
  SIx i ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  IxExpr i ->
  Expr a
vjpReduceWeightIR mon sh f outE =
  withIxSet sh $
    case msFastKind mon of
      MonoidFastAdd -> withDiffAddMonoid @a (const 0) (addVjpWeight f outE)
      MonoidFastMul -> withFloatAddMonoid @a (const 0) (mulVjpWeight f outE)
      MonoidFastMax -> withFloatAddMonoid @a (const 0) (extremumVjpWeight f outE)
      MonoidFastMin -> withFloatAddMonoid @a (const 0) (extremumVjpWeight f outE)
      MonoidFastLogAddExp -> withFloatAddMonoid @a (const 0) (lseVjpWeight f outE)
      _ -> error "vjpReduceWeightIR: unsupported non-fast MonoidSpec (expected loop desugaring)"

-- | DOF (second-order differential operator) rule for 'EReduce':
-- given primal body @v(ix)@, transformed grad @g(r, ix)@, laplacian @s(ix)@,
-- diagonal metric @diagD(r)@, and primal reduction output @outV@, returns
-- @(outGrad :: Tab r (Expr a), outLap :: Expr a)@.
dofReduceIR ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  MonoidSpec a ->
  SIx i ->
  Tab r (Expr a) ->
  (IxExpr i -> Expr a) ->
  (IxExpr r -> IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  (Tab r (Expr a), Expr a)
dofReduceIR mon sh diagD fv fg fs outV =
  withIxSet sh $
    withFloatAddMonoid @a (forIx @r (const 0), 0) $
      case msFastKind mon of
        MonoidFastAdd ->
          ( forIx @r (\k -> sumIx @i (\ix -> fg k ix)),
            sumIx @i fs
          )
        MonoidFastLogAddExp ->
          -- Exact variance-of-gradient identity for LogSumExp:
          --   g_out[k] = sum_i p_i * g_i[k]
          --   s_out    = sum_i p_i * (s_i + ||g_i||_D^2) - ||g_out||_D^2
          let gOut = forIx @r (\k -> sumIx @i (\ix -> exp (fv ix - outV) * fg k ix))
              sOut =
                sumIx @i
                  ( \ix ->
                      let p = exp (fv ix - outV)
                          gNorm2 = sumIx @r (\k -> (diagD ! k) * fg k ix * fg k ix)
                       in p * (fs ix + gNorm2)
                  )
                  - sumIx @r (\k -> (diagD ! k) * (gOut ! k) * (gOut ! k))
           in (gOut, sOut)
        MonoidFastMax ->
          let w = extremumVjpWeight fv outV
           in ( forIx @r (\k -> sumIx @i (\ix -> w ix * fg k ix)),
                sumIx @i (\ix -> w ix * fs ix)
              )
        MonoidFastMin ->
          let w = extremumVjpWeight fv outV
           in ( forIx @r (\k -> sumIx @i (\ix -> w ix * fg k ix)),
                sumIx @i (\ix -> w ix * fs ix)
              )
        MonoidFastMul ->
          -- Zero-safe exact product DOF via prefix recurrence
          let xsTab = forIx @i fv
              gTab = forIx @(IxProd r i) (\(IxPair a b) -> fg a b)
              sTab = forIx @i fs
              (_, gScan, sScan) = dofMulScanRecurrence diagD xsTab gTab sTab
              n = ExprConst (mkShapeSize sh)
              lastIx = IxOrd @i (select (n .> 0) (n - 1) 0)
           in ( forIx @r (\k -> gScan ! IxPair k lastIx),
                sScan ! lastIx
              )
        _ -> error "dofReduceIR: unsupported non-fast MonoidSpec (expected loop desugaring)"

-- | Zero-safe exact DOF recurrence for prefix product @y_t = prod_{k <= t} x_k@:
--   v_t = v_{t-1} * x_t
--   g_t = v_{t-1} * g_{x_t} + x_t * g_{t-1}
--   s_t = v_{t-1} * s_{x_t} + x_t * s_{t-1} + 2 * <g_{t-1}, g_{x_t}>_D
-- | Apply a 1D scan cleanly to every @r@-slice of a 2D table @Tab ('IxProd r i)@
-- without capturing an enclosing @forIx@ loop variable inside a materialized
-- 'RawNode' stage!
mapRowScan ::
  forall r i a.
  (IxSet r, IxSet i, TensorScalar a, Num a, Show a) =>
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab (IxProd r i) (Expr a) ->
  Tab (IxProd r i) (Expr a)
mapRowScan scanSlice mat =
  case sixStaticSize (six @r) of
    Just rN ->
      let matClosed = fromNode (materialize mat)
          rows =
            [ fromNode (materialize (scanSlice (forIx @i (\u -> matClosed ! IxPair (IxConst c) u))))
              | c <- [0 .. rN - 1]
            ]
       in forIx @(IxProd r i) $ \(IxPair rIx tIx) ->
            let rOrd = ixOrd rIx
             in foldr
                  (\(c, rowTab) acc -> select (rOrd .== lit (fromIntegral c :: Int64)) (rowTab ! tIx) acc)
                  0
                  (zip [0 :: Int ..] rows)
    Nothing ->
      forIx @(IxProd r i) $ \(IxPair k t) ->
        scanSlice (forIx @i (\u -> mat ! IxPair k u)) ! t

dofMulScanRecurrence ::
  forall r i a.
  (IxSet r, IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Tab i (Expr a) ->
  Tab (IxProd r i) (Expr a) ->
  Tab i (Expr a) ->
  (Tab i (Expr a), Tab (IxProd r i) (Expr a), Tab i (Expr a))
dofMulScanRecurrence diagD xs gXs sXs =
  let vTab = fmap getProduct (koggeStoneScan (fmap Product xs))
      vPrev = shiftRightTab 1 vTab
      -- For each r-slice k, g_k[t] = x[t] * g_k[t-1] + vPrev[t] * gX[k, t]
      bAll = forIx @(IxProd r i) (\p@(IxPair _ tIx) -> (vPrev ! tIx) * (gXs ! p))
      gOut = mapRowScan (affineScanGeneral xs) bAll
      -- s[t] = x[t] * s[t-1] + vPrev[t] * sX[t] + 2 * <gOut[:, t-1], gX[:, t]>_D
      sB = forIx @i $ \ix ->
        let o = ixOrd ix
            isFirst = o .== 0
            prevIx = IxOrd @i (select isFirst 0 (o - 1))
            cross =
              select
                isFirst
                0
                (sumIx @r (\k -> (diagD ! k) * (gOut ! IxPair k prevIx) * (gXs ! IxPair k ix)))
         in (vPrev ! ix) * (sXs ! ix) + 2 * cross
      sOut = affineScanGeneral xs sB
   in (vTab, gOut, sOut)

jvpAssocScanIR ::
  forall n i a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  RawNode n i a ->
  RawNode n i a ->
  RawNode n i a ->
  RawNode n i a
jvpAssocScanIR sc mon sh xsNode ysNode dxsNode =
  withIxSet sh $
    case msFastKind mon of
      MonoidFastAdd ->
        withDiffAddMonoid @a (zeroRawNode sh) $
          tabToRawNode sc (addJvpScan (rawNodeInScope sc xsNode) (rawNodeInScope sc ysNode) (rawNodeInScope sc dxsNode))
      kind ->
        withFloatAddMonoid @a (zeroRawNode sh) $
          let xs = rawNodeInScope sc xsNode
              ys = rawNodeInScope sc ysNode
              dxs = rawNodeInScope sc dxsNode
              resTab = case kind of
                MonoidFastMul -> mulJvpScan xs ys dxs
                MonoidFastMax -> extremumJvpScan xs ys dxs
                MonoidFastMin -> extremumJvpScan xs ys dxs
                MonoidFastLogAddExp -> lseJvpScan xs ys dxs
                _ -> error "jvpAssocScanIR: unsupported non-fast MonoidSpec for Kogge-Stone scan JVP"
           in tabToRawNode sc resTab

vjpAssocScanIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  MonoidSpec a ->
  SIx i ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a
vjpAssocScanIR mon sh xsNode ysNode cotNode =
  withIxSet sh $
    case msFastKind mon of
      MonoidFastAdd ->
        withDiffAddMonoid @a (zeroRawNode sh) $
          tabToRawNode emptyScope (addVjpScan (rawNodeInScope emptyScope xsNode) (rawNodeInScope emptyScope ysNode) (rawNodeInScope emptyScope cotNode))
      kind ->
        withFloatAddMonoid @a (zeroRawNode sh) $
          let xs = rawNodeInScope emptyScope xsNode
              ys = rawNodeInScope emptyScope ysNode
              cot = rawNodeInScope emptyScope cotNode
              resTab = case kind of
                MonoidFastMul -> mulVjpScan xs ys cot
                MonoidFastMax -> extremumVjpScan xs ys cot
                MonoidFastMin -> extremumVjpScan xs ys cot
                MonoidFastLogAddExp -> lseVjpScan xs ys cot
                _ -> error "vjpAssocScanIR: unsupported non-fast MonoidSpec for Kogge-Stone scan VJP"
           in tabToRawNode emptyScope resTab

dofAssocScanIR ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  Tab r (Expr a) ->
  RawNode n i a ->
  RawNode n i a ->
  RawNode n (IxProd r i) a ->
  RawNode n i a ->
  (RawNode n (IxProd r i) a, RawNode n i a)
dofAssocScanIR sc mon sh diagD xsNode ysNode gXsNode sXsNode =
  withIxSet sh $
    withFloatAddMonoid @a (zeroRawNode (SIxProd (six @r) sh), zeroRawNode sh) $
      let xs = rawNodeInScope sc xsNode
          ys = rawNodeInScope sc ysNode
          gXs = rawNodeInScope sc gXsNode
          sXs = rawNodeInScope sc sXsNode
       in case msFastKind mon of
            MonoidFastAdd ->
              let sumScan t = fmap getSum (koggeStoneScan (fmap Sum t))
                  gOut = mapRowScan sumScan gXs
                  sOut = sumScan sXs
               in (tabToRawNode sc gOut, tabToRawNode sc sOut)
            MonoidFastMul ->
              let (_, gOut, sOut) = dofMulScanRecurrence diagD xs gXs sXs
               in (tabToRawNode sc gOut, tabToRawNode sc sOut)
            MonoidFastLogAddExp ->
              -- y_t = lse(y_{t-1}, x_t):
              -- g_t = alpha_t * g_{t-1} + beta_t * g_{x_t}
              -- s_t = alpha_t * s_{t-1} + beta_t * s_{x_t}
              --       + alpha_t * beta_t * ||g_{t-1} - g_{x_t}||_D^2
              -- where alpha_t = exp(y_{t-1} - y_t), beta_t = exp(x_t - y_t)!
              let yPrev = shiftRightTab 0 ys
                  alpha = forIx @i (\t -> select (ixOrd t .== 0) 0 (exp ((yPrev ! t) - (ys ! t))))
                  beta = forIx @i (\t -> exp ((xs ! t) - (ys ! t)))
                  bAll = forIx @(IxProd r i) (\p@(IxPair _ tIx) -> (beta ! tIx) * (gXs ! p))
                  gOut = mapRowScan (affineScanGeneral alpha) bAll
                  sB = forIx @i $ \t ->
                    let o = ixOrd t
                        isFirst = o .== 0
                        prevIx = IxOrd @i (select isFirst 0 (o - 1))
                        diffNorm2 =
                          select
                            isFirst
                            0
                            ( sumIx @r $ \k ->
                                let diff = (gOut ! IxPair k prevIx) - (gXs ! IxPair k t)
                                 in (diagD ! k) * diff * diff
                            )
                     in (beta ! t) * (sXs ! t) + (alpha ! t) * (beta ! t) * diffNorm2
                  sOut = affineScanGeneral alpha sB
               in (tabToRawNode sc gOut, tabToRawNode sc sOut)
            MonoidFastMax ->
              let gOut = mapRowScan (extremumJvpScan xs ys) gXs
                  sOut = extremumJvpScan xs ys sXs
               in (tabToRawNode sc gOut, tabToRawNode sc sOut)
            MonoidFastMin ->
              let gOut = mapRowScan (extremumJvpScan xs ys) gXs
                  sOut = extremumJvpScan xs ys sXs
               in (tabToRawNode sc gOut, tabToRawNode sc sOut)
            _ -> error "dofAssocScanIR: unsupported non-fast MonoidSpec for DOF scan"

-- | Exact 2nd-order DOF propagation through parallel associative affine scan
-- @y[t] = a[t] * y[t-1] + b[t]@ (with @y[-1] = 0@):
--   @g_y[k, t] = a[t] * g_y[k, t-1] + (g_a[k, t] * y[t-1] + g_b[k, t])@
--   @s_y[t]    = a[t] * s_y[t-1] + (s_a[t] * y[t-1] + s_b[t] + 2 * <g_a[:, t], g_y[:, t-1]>_D)@
dofAffineScanIR ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  SIx i ->
  Tab r (Expr a) ->
  RawNode n i a ->
  RawNode n i a ->
  RawNode n (IxProd r i) a ->
  RawNode n i a ->
  RawNode n (IxProd r i) a ->
  RawNode n i a ->
  (RawNode n (IxProd r i) a, RawNode n i a)
dofAffineScanIR sc sh diagD asNode ysNode gANode sANode gBNode sBNode =
  withIxSet sh $
    let as = rawNodeInScope sc asNode
        ys = rawNodeInScope sc ysNode
        gA = rawNodeInScope sc gANode
        sA = rawNodeInScope sc sANode
        gB = rawNodeInScope sc gBNode
        sB = rawNodeInScope sc sBNode
        yPrev = shiftRightTab 0 ys
        bAll = forIx @(IxProd r i) (\p@(IxPair _ tIx) -> (yPrev ! tIx) * (gA ! p) + (gB ! p))
        gOut = mapRowScan (koggeStoneAffineScan as) bAll
        gOutNode = tabToRawNode sc gOut
        gOutT = rawNodeInScope sc gOutNode
        sRhs = forIx @i $ \t ->
          let o = ixOrd t
              isFirst = o .== 0
              prevIx = IxOrd @i (select isFirst 0 (o - 1))
              cross =
                select
                  isFirst
                  0
                  (sumIx @r (\k -> (diagD ! k) * (gOutT ! IxPair k prevIx) * (gA ! IxPair k t)))
           in (yPrev ! t) * (sA ! t) + (sB ! t) + 2 * cross
        sOut = koggeStoneAffineScan as sRhs
     in (gOutNode, tabToRawNode sc sOut)

--------------------------------------------------------------------------------
-- 5. Runtime Dispatch for `NScatter` & `NRunAccum` (`AccumM`)
--------------------------------------------------------------------------------

commMonoidIsAdd :: MonoidSpec a -> Bool
commMonoidIsAdd cm = msFastKind cm == MonoidFastAdd

commMonoidElementWeight ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  MonoidSpec a ->
  Expr a ->
  Expr a ->
  Expr a
commMonoidElementWeight cm v outV =
  case msFastKind cm of
    MonoidFastAdd -> 1
    MonoidFastLogAddExp -> exp (v - outV)
    MonoidFastMax -> select (v .== outV) 1 0
    MonoidFastMin -> select (v .== outV) 1 0
    MonoidFastMul -> select (v .== 0) 0 (outV / v)
    _ -> error "commMonoidElementWeight: unsupported non-fast CommutativeMonoid for scatter/accum AD"

jvpScatterIR ::
  forall n l i j a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  SIx j ->
  NameBinder IxR n l ->
  RawIx l i ->
  RawExpr l a ->
  RawExpr l a ->
  RawNode n i a ->
  RawNode n i a
jvpScatterIR sc cm si sj b@(Binder _) dstIx valE dValE primalOut =
  withIxSet si $
    withIxSet sj $
      withDistinctExt (binderExt b) $
        let scL = extendScope sc b
         in case msFastKind cm of
              MonoidFastAdd ->
                withDiffAddMonoid @a (zeroRawNode si) $
                  mkRunAccum (addMonoidSpec @a) si (AccumProgram [AccumParFor sj b [AccumWrite dstIx dValE]])
              kind ->
                withFloatAddMonoid @a (zeroRawNode si) $
                  let outTab = rawNodeInScope sc primalOut
                      dstIxE = rawIxInScope scL dstIx
                      valExpr = rawExprInScope scL valE
                      dValExpr = rawExprInScope scL dValE
                      wExpr = case kind of
                        MonoidFastLogAddExp ->
                          let w = exp (valExpr - (outTab ! dstIxE))
                           in unExpr (w * dValExpr) scL
                        k | k == MonoidFastMax || k == MonoidFastMin ->
                          let isWin = valExpr .== (outTab ! dstIxE)
                              cntNode =
                                mkRunAccum
                                  (addMonoidSpec @a)
                                  si
                                  ( AccumProgram
                                      [ AccumParFor
                                          sj
                                          b
                                          [ AccumWrite
                                              dstIx
                                              (unExpr (select isWin 1 0) scL)
                                          ]
                                      ]
                                  )
                              cntTab = rawNodeInScope sc cntNode
                              c = cntTab ! dstIxE
                              w = select isWin (1 / select (c .> 0) c 1) 0
                           in unExpr (w * dValExpr) scL
                        MonoidFastMul ->
                          -- Zero-safe Product scatter JVP: for each bin, compute zero count and non-zero product
                          let nzProdNode =
                                mkRunAccum
                                  (mulMonoidSpec @a)
                                  si
                                  ( AccumProgram
                                      [ AccumParFor
                                          sj
                                          b
                                          [ AccumWrite
                                              dstIx
                                              (unExpr (select (valExpr .== 0) 1 valExpr) scL)
                                          ]
                                      ]
                                  )
                              zCntNode =
                                mkRunAccum
                                  (addMonoidSpec @a)
                                  si
                                  ( AccumProgram
                                      [ AccumParFor
                                          sj
                                          b
                                          [ AccumWrite
                                              dstIx
                                              (unExpr (select (valExpr .== 0) 1 0) scL)
                                          ]
                                      ]
                                  )
                              nzP = rawNodeInScope sc nzProdNode ! dstIxE
                              zc = rawNodeInScope sc zCntNode ! dstIxE
                              w =
                                select
                                  (zc .== 0)
                                  (nzP / select (valExpr .== 0) 1 valExpr)
                                  (select ((zc .== 1) `andB` (valExpr .== 0)) nzP 0)
                           in unExpr (w * dValExpr) scL
                        _ ->
                          let w = commMonoidElementWeight cm valExpr (outTab ! dstIxE)
                           in unExpr (w * dValExpr) scL
                   in mkRunAccum (addMonoidSpec @a) si (AccumProgram [AccumParFor sj b [AccumWrite dstIx wExpr]])
  where
    andB :: Expr Bool -> Expr Bool -> Expr Bool
    andB = mapExpr2 (mkBinOp BAnd)

-- | Compute per-source-element weight @d(out[dstIx]) / d(val)@ for a closed 'NScatter'.
vjpScatterWeightsIR ::
  forall l i j a.
  (TensorScalar a, Floating a, Show a) =>
  MonoidSpec a ->
  SIx i ->
  SIx j ->
  NameBinder IxR VoidS l ->
  RawIx l i ->
  RawExpr l a ->
  RawNode VoidS i a ->
  RawExpr l a
vjpScatterWeightsIR = vjpScatterWeightsIRIn emptyScope

vjpScatterWeightsIRIn ::
  forall n l i j a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  SIx j ->
  NameBinder IxR n l ->
  RawIx l i ->
  RawExpr l a ->
  RawNode n i a ->
  RawExpr l a
vjpScatterWeightsIRIn sc cm si sj b@(Binder _) dstIx valE primalOut =
  withIxSet si $
    withIxSet sj $
      withDistinctExt (binderExt b) $
        let scL = extendScope sc b
         in case msFastKind cm of
              MonoidFastAdd -> mkLit 1
              kind ->
                withFloatAddMonoid @a (mkLit 0) $
                  let outTab = rawNodeInScope sc primalOut
                      dstIxE = rawIxInScope scL dstIx
                      vE = rawExprInScope scL valE
                   in case kind of
                        k | k == MonoidFastMax || k == MonoidFastMin ->
                          let isWin = vE .== (outTab ! dstIxE)
                              cntNode =
                                mkRunAccum
                                  (addMonoidSpec @a)
                                  si
                                  (AccumProgram [AccumParFor sj b [AccumWrite dstIx (unExpr (select isWin 1 0) scL)]])
                              c = rawNodeInScope sc cntNode ! dstIxE
                           in unExpr (select isWin (1 / select (c .> 0) c 1) 0) scL
                        MonoidFastMul ->
                          let nzProdNode =
                                mkRunAccum
                                  (mulMonoidSpec @a)
                                  si
                                  (AccumProgram [AccumParFor sj b [AccumWrite dstIx (unExpr (select (vE .== 0) 1 vE) scL)]])
                              zCntNode =
                                mkRunAccum
                                  (addMonoidSpec @a)
                                  si
                                  (AccumProgram [AccumParFor sj b [AccumWrite dstIx (unExpr (select (vE .== 0) 1 0) scL)]])
                              nzP = rawNodeInScope sc nzProdNode ! dstIxE
                              zc = rawNodeInScope sc zCntNode ! dstIxE
                              andB = mapExpr2 (mkBinOp BAnd)
                           in unExpr
                                ( select
                                    (zc .== 0)
                                    (nzP / select (vE .== 0) 1 vE)
                                    (select ((zc .== 1) `andB` (vE .== 0)) nzP 0)
                                )
                                scL
                        _ -> unExpr (commMonoidElementWeight cm vE (outTab ! dstIxE)) scL

dofScatterIR ::
  forall n l r i j a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  SIx j ->
  Tab r (Expr a) ->
  NameBinder IxR n l ->
  RawIx l i ->
  RawExpr l a ->
  (forall m. (Distinct m, DExt l m) => Scope m -> RawIx m r -> RawExpr m a) ->
  RawExpr l a ->
  RawNode n i a ->
  (RawNode n (IxProd r i) a, RawNode n i a)
dofScatterIR sc cm si sj diagD b@(Binder _) dstIx valE gValFn sValE primalOut =
  withIxSet si $
    withIxSet sj $
      withDistinctExt (binderExt b) $
        withFloatAddMonoid @a (zeroRawNode (SIxProd (six @r) si), zeroRawNode si) $
          let scL = extendScope sc b
              sr = six @r
              outShG = SIxProd sr si
              isAdd = commMonoidIsAdd cm
              w = vjpScatterWeightsIRIn sc cm si sj b dstIx valE primalOut
              gOut =
                mkRunAccum
                  (addMonoidSpec @a)
                  outShG
                  ( AccumProgram
                      [ AccumParFor
                          sj
                          b
                          [ withFresh scL $ \bR scLR ->
                              let rIx = RIxVar (nameOf bR) sr
                                  gVal = gValFn scLR rIx
                                  rhs =
                                    if isAdd
                                      then gVal
                                      else mkBinOp BMul (sinkExpr w) gVal
                               in AccumParFor
                                    sr
                                    bR
                                    [AccumWrite (RIxPair rIx (sinkIx dstIx)) rhs]
                          ]
                      ]
                  )
              sOut
                | isAdd =
                    mkRunAccum (addMonoidSpec @a) si (AccumProgram [AccumParFor sj b [AccumWrite dstIx sValE]])
                | msFastKind cm == MonoidFastLogAddExp =
                    let outTab = rawNodeInScope sc primalOut
                        gOutTab = rawNodeInScope sc gOut
                        gNorm2E =
                          withFresh scL $ \bK scLK ->
                            let kIx = RIxVar (nameOf bK) sr
                                dK = unExpr (diagD ! ixExprFromVar (nameOf bK) sr) scLK
                                gK = gValFn scLK kIx
                             in mkReduce (addMonoidSpec @a) sr bK (mkBinOp BMul (mkBinOp BMul dK gK) gK)
                        wSumNode =
                          mkRunAccum
                            (addMonoidSpec @a)
                            si
                            ( AccumProgram
                                [ AccumParFor
                                    sj
                                    b
                                    [ AccumWrite
                                        dstIx
                                        ( unExpr
                                            ( let p = exp (rawExprInScope scL valE - (outTab ! rawIxInScope scL dstIx))
                                               in p * (rawExprInScope scL sValE + rawExprInScope scL gNorm2E)
                                            )
                                            scL
                                        )
                                    ]
                                ]
                            )
                        wSumTab = rawNodeInScope sc wSumNode
                     in tabToRawNode sc $
                          forIx @i $ \ix ->
                            (wSumTab ! ix) - sumIx @r (\k -> (diagD ! k) * (gOutTab ! IxPair k ix) * (gOutTab ! IxPair k ix))
                | otherwise =
                    mkRunAccum (addMonoidSpec @a) si (AccumProgram [AccumParFor sj b [AccumWrite dstIx (mkBinOp BMul w sValE)]])
           in (gOut, sOut)

--------------------------------------------------------------------------------
-- 6. Runtime Existential Dispatch for `NContract` (Commutative Semirings)
--------------------------------------------------------------------------------

-- | Reify a 'DimSpec' into an existential 'SomeSIx'.
dimSpecToSIx :: DimSpec -> SomeSIx
dimSpecToSIx (DimStatic n) =
  case someNatVal (fromIntegral (max 0 n)) of
    SomeNat p -> SomeSIx (SIxFin p)
dimSpecToSIx (DimDyn nm) =
  case someSymbolVal (Text.unpack nm) of
    SomeSymbol p -> SomeSIx (SIxDyn p)

-- | Build a product 'SomeSIx' for an ordered list of contraction vertex labels.
labelsToSIx :: Map.Map Int DimSpec -> [Int] -> SomeSIx
labelsToSIx _ [] = SomeSIx SIxUnit
labelsToSIx verts [v] =
  dimSpecToSIx (Map.findWithDefault (DimStatic 1) v verts)
labelsToSIx verts (v : vs) =
  case (dimSpecToSIx (Map.findWithDefault (DimStatic 1) v verts), labelsToSIx verts vs) of
    (SomeSIx s1, SomeSIx s2) -> SomeSIx (SIxProd s1 s2)

-- | Build a flat row-major ordinal @Expr Int64@ for a list of labels from an
-- environment mapping vertex ID -> @(coord :: Expr Int64, size :: Expr Int64)@.
labelsToIxExpr ::
  Map.Map Int (Expr Int64, Expr Int64) ->
  SIx sh ->
  [Int] ->
  IxExpr sh
labelsToIxExpr coordMap sh ls =
  let flatOrd =
        foldl'
          ( \acc v ->
              let (c, sz) = Map.findWithDefault (0, 1) v coordMap
               in acc * sz + c
          )
          (0 :: Expr Int64)
          ls
   in withIxSet sh (IxOrd flatOrd)

-- | Decompose a flat ordinal over an ordered list of labels into per-label
-- @(coord, dimSize)@ pairs.
decomposeLabelsOrd ::
  Map.Map Int DimSpec ->
  [Int] ->
  Expr Int64 ->
  Map.Map Int (Expr Int64, Expr Int64)
decomposeLabelsOrd verts ls flatOrd =
  let dimExprOf v =
        case dimSpecToSIx (Map.findWithDefault (DimStatic 1) v verts) of
          SomeSIx s -> ExprConst (mkShapeSize s)
      go [] _ = []
      go [v] remOrd =
        let d = dimExprOf v
         in [(v, (remOrd, d))]
      go (v : vs) remOrd =
        let d = dimExprOf v
            restSizes = foldr (\u acc -> dimExprOf u * acc) (1 :: Expr Int64) vs
            q = mapExpr2 (mkBinOp BQuot) remOrd restSizes
            r = mapExpr2 (mkBinOp BRem) remOrd restSizes
         in (v, (q, d)) : go vs r
   in Map.fromList (go ls flatOrd)

-- | Forward-mode (JVP) differentiation of an N-ary semiring contraction 'NContract'.
jvpContractIR ::
  forall n i a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  SomeSemiring a ->
  ContractSpec n i a ->
  RawNode n i a ->
  -- | Tangents corresponding 1-to-1 with @csOperands spec@
  [ContractOperand n a] ->
  RawNode n i a
jvpContractIR sc (SomeSemiring (_ :: Proxy sr)) spec primalOut dOps =
  let outSh = csOutShape spec
      ops = csOperands spec
   in withIxSet outSh $
        if isOp @sr @StandardSR
          then
            withDiffAddMonoid @a (zeroRawNode outSh) $
              -- StandardSR (+, *): product rule over M operands, emitting NContract per term!
              let terms =
                    [ mkContract
                        (someSemiring @StandardSR @a)
                        (spec {csOperands = take m ops <> [dOp] <> drop (m + 1) ops})
                      | (m, dOp@(ContractOperand dN _)) <- zip [0 :: Int ..] dOps,
                        not (isZeroRawNode dN)
                    ]
               in case terms of
                    [] -> zeroRawNode outSh
                    (t : ts) -> foldl' addRawNode t ts
          else
            withFloatAddMonoid @a (zeroRawNode outSh) $
              if isOp @sr @LogSR
                then jvpLogOrTropicalContract sc True spec primalOut dOps
                else
                  if isOp @sr @TropicalMaxSR || isOp @sr @TropicalMinSR
                    then jvpLogOrTropicalContract sc False spec primalOut dOps
                    else error "jvpContractIR: unsupported TensorSemiring"

jvpLogOrTropicalContract ::
  forall n i a.
  (Distinct n, IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  Bool -> -- True = LogSR, False = TropicalMax/Min
  ContractSpec n i a ->
  RawNode n i a ->
  [ContractOperand n a] ->
  RawNode n i a
jvpLogOrTropicalContract sc isLog spec primalOut dOps =
  let outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
      kLs = [v | v <- allLs, v `notElem` outLs]
      outTab = rawNodeInScope sc primalOut
   in case labelsToSIx verts kLs of
        SomeSIx (kSh :: SIx kIxK) ->
          withIxSet kSh $
            tabToRawNode sc $
              forIx @i $ \outIx ->
                let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                    sumTerm (kIx :: IxExpr kIxK) =
                      let kCoords = decomposeLabelsOrd verts kLs (ixOrd kIx)
                          coords = Map.union outCoords kCoords
                          pSum =
                            foldl'
                              (+)
                              (0 :: Expr a)
                              [ rawNodeInScope sc opN ! labelsToIxExpr coords (rawNodeShape opN) ls
                                | ContractOperand opN ls <- ops
                              ]
                          dSum =
                            foldl'
                              (+)
                              (0 :: Expr a)
                              [ rawNodeInScope sc dN ! labelsToIxExpr coords (rawNodeShape dN) ls
                                | ContractOperand dN ls <- dOps,
                                  not (isZeroRawNode dN)
                              ]
                       in (pSum, dSum)
                    outV = outTab ! outIx
                 in if isLog
                      then
                        sumIx @kIxK $ \kIx ->
                          let (pSum, dSum) = sumTerm kIx
                           in exp (pSum - outV) * dSum
                      else
                        let ties =
                              sumIx @kIxK $ \kIx ->
                                let (pSum, _) = sumTerm kIx
                                 in select (pSum .== outV) (1 :: Expr a) 0
                            safeTies = select (ties .> 0) ties 1
                         in sumIx @kIxK $ \kIx ->
                              let (pSum, dSum) = sumTerm kIx
                               in select (pSum .== outV) (dSum / safeTies) 0

-- | Reverse-mode (VJP) differentiation of an N-ary semiring contraction 'NContract'.
-- Returns one cotangent 'ContractOperand' per primal operand in @csOperands spec@.
-- For 'StandardSR' with distinct operand labels, each operand gradient is
-- ITSELF an optimal N-ary 'NContract' node! For complex scalars, non-target
-- operands are conjugated in accordance with the Wirtinger inner product.
vjpContractIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  SomeSemiring a ->
  ContractSpec VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  [ContractOperand VoidS a]
vjpContractIR (SomeSemiring (_ :: Proxy sr)) spec primalOut cotNode =
  let outSh = csOutShape spec
      ops = csOperands spec
      sc = emptyScope
   in withIxSet outSh $
        if isOp @sr @StandardSR
          then
            withDiffAddMonoid @a [ContractOperand (zeroRawNode (rawNodeShape n)) ls | ContractOperand n ls <- ops] $
              [ vjpStandardOperand m op
                | (m, op) <- zip [0 :: Int ..] ops
              ]
          else
            withFloatAddMonoid @a [ContractOperand (zeroRawNode (rawNodeShape n)) ls | ContractOperand n ls <- ops] $
              if isOp @sr @LogSR
                then vjpLogOrTropicalContract sc True spec primalOut cotNode
                else
                  if isOp @sr @TropicalMaxSR || isOp @sr @TropicalMinSR
                    then vjpLogOrTropicalContract sc False spec primalOut cotNode
                    else error "vjpContractIR: unsupported TensorSemiring"
  where
    vjpStandardOperand ::
      (TensorSemiring StandardSR a) =>
      Int ->
      ContractOperand VoidS a ->
      ContractOperand VoidS a
    vjpStandardOperand m (ContractOperand opN opLs) =
      let opSh = rawNodeShape opN
          otherOps =
            ContractOperand cotNode (csOutLabels spec)
              : [ContractOperand (conjRawNode n) ls | (k, ContractOperand n ls) <- zip [0 :: Int ..] (csOperands spec), k /= m]
          uniqLs = nub opLs
       in if length uniqLs == length opLs
            then
              -- Distinct operand labels: emit an exact N-ary NContract feeding
              -- straight into Janus.Tensor's optimal contraction planner!
              let adjSpec =
                    ContractSpec
                      { csOutShape = opSh,
                        csOutLabels = opLs,
                        csVertices = csVertices spec,
                        csOperands = otherOps
                      }
               in ContractOperand (mkContract (someSemiring @StandardSR @a) adjSpec) opLs
            else
              -- Repeated labels in operand (e.g., input trace A_{ii}):
              -- contract to uniqLs, then scatter-add onto the diagonal via AccumM!
              case labelsToSIx (csVertices spec) uniqLs of
                SomeSIx (uSh :: SIx uIx) ->
                  withIxSet uSh $
                    withIxSet opSh $
                      let adjSpec =
                            ContractSpec
                              { csOutShape = uSh,
                                csOutLabels = uniqLs,
                                csVertices = csVertices spec,
                                csOperands = otherOps
                              }
                          diagNode = mkContract (someSemiring @StandardSR @a) adjSpec
                          diagTab = rawNodeInScope emptyScope diagNode
                          scatTab = runAccumAdd $ \acc ->
                            parForAccum @uIx $ \uIx ->
                              let coords = decomposeLabelsOrd (csVertices spec) uniqLs (ixOrd uIx)
                                  dstIx = labelsToIxExpr coords opSh opLs
                               in accumWrite acc dstIx (Sum (diagTab ! uIx))
                       in ContractOperand (tabToRawNode emptyScope scatTab) opLs

data SomeMsgTab a where
  SomeMsgTab :: !(Tab msgIx (Expr a)) -> !(SIx msgIx) -> ![Int] -> SomeMsgTab a

vjpLogOrTropicalContract ::
  forall n i a.
  (Distinct n, IxSet i, TensorScalar a, TensorSemiring LogSR a, Floating a, Ord a, Show a) =>
  Scope n ->
  Bool ->
  ContractSpec n i a ->
  RawNode n i a ->
  RawNode n i a ->
  [ContractOperand n a]
vjpLogOrTropicalContract sc isLog spec primalOut cotNode
  | isLog =
      [ gradLogOp m op
        | (m, op) <- zip [0 :: Int ..] ops
      ]
  | otherwise = map gradBruteOp ops
  where
    outLs = csOutLabels spec
    verts = csVertices spec
    ops = csOperands spec
    allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
    kLs = [v | v <- allLs, v `notElem` outLs]
    outTab = rawNodeInScope sc primalOut
    cotTab = rawNodeInScope sc cotNode

    -- Optimal LogSR VJP via hypergraph message contraction:
    --   msg_m(out, x_m) = LogContract(otherOps)
    --   bar_phi_m(x_m)  = sum_{out \ opLs} cot(out) * exp(phi_m(x_m) + msg_m(out, x_m) - primalOut(out))
    -- Stays 100% in overflow-free log-space and feeds straight into the optimal
    -- contraction tree planner (O(D^{tw+1}) instead of O(prod D_i)) with zero atomics!
    gradLogOp :: Int -> ContractOperand n a -> ContractOperand n a
    gradLogOp m op@(ContractOperand opN opLs)
      | length (nub opLs) /= length opLs = gradBruteOp op
      | otherwise =
          let opSh = rawNodeShape opN
              opTab = rawNodeInScope sc opN
              otherOps = [o | (k, o) <- zip [0 :: Int ..] ops, k /= m]
              otherVerts = Set.fromList (concatMap (\(ContractOperand _ ls) -> ls) otherOps)
              msgLs = [l | l <- nub (outLs <> opLs), Set.member l otherVerts]
              remOutLs = [l | l <- outLs, l `notElem` opLs]
              mMsg :: Maybe (SomeMsgTab a)
              mMsg = case otherOps of
                [] -> Nothing
                [ContractOperand n1 ls1]
                  | ls1 == msgLs -> Just (SomeMsgTab (rawNodeInScope sc n1) (rawNodeShape n1) ls1)
                _ ->
                  case labelsToSIx verts msgLs of
                    SomeSIx (msgSh :: SIx msgIx) ->
                      let msgSpec =
                            ContractSpec
                              { csOutShape = msgSh,
                                csOutLabels = msgLs,
                                csVertices = verts,
                                csOperands = otherOps
                              }
                          msgNode = mkContract (someSemiring @LogSR @a) msgSpec
                       in Just (SomeMsgTab (rawNodeInScope sc msgNode) msgSh msgLs)
           in withIxSet opSh $
                let barTab =
                      if null remOutLs
                        then forIx $ \opIx ->
                          let coords = decomposeLabelsOrd verts opLs (ixOrd opIx)
                              outIx = labelsToIxExpr coords (rawNodeShape primalOut) outLs
                              msgV = case mMsg of
                                Nothing -> 0
                                Just (SomeMsgTab msgTab msgSh msgLs') ->
                                  msgTab ! labelsToIxExpr coords msgSh msgLs'
                           in (cotTab ! outIx) * exp ((opTab ! opIx) + msgV - (outTab ! outIx))
                        else case labelsToSIx verts remOutLs of
                          SomeSIx (remSh :: SIx remIx) ->
                            withIxSet remSh $
                              forIx $ \opIx ->
                                let opCoords = decomposeLabelsOrd verts opLs (ixOrd opIx)
                                    opV = opTab ! opIx
                                 in sumIx @remIx $ \remIx ->
                                      let remCoords = decomposeLabelsOrd verts remOutLs (ixOrd remIx)
                                          coords = Map.union opCoords remCoords
                                          outIx = labelsToIxExpr coords (rawNodeShape primalOut) outLs
                                          msgV = case mMsg of
                                            Nothing -> 0
                                            Just (SomeMsgTab msgTab msgSh msgLs') ->
                                              msgTab ! labelsToIxExpr coords msgSh msgLs'
                                       in (cotTab ! outIx) * exp (opV + msgV - (outTab ! outIx))
                 in ContractOperand (tabToRawNode sc barTab) opLs

    gradBruteOp :: ContractOperand n a -> ContractOperand n a
    gradBruteOp (ContractOperand opN opLs) =
      case labelsToSIx verts kLs of
        SomeSIx (kSh :: SIx kIxK) ->
          withIxSet kSh $
            let tieTab =
                  forIx @i $ \outIx ->
                    let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                        outV = outTab ! outIx
                        t = sumIx @kIxK $ \kIx ->
                          let kCoords = decomposeLabelsOrd verts kLs (ixOrd kIx)
                              coords = Map.union outCoords kCoords
                              pSum =
                                foldl'
                                  (+)
                                  (0 :: Expr a)
                                  [ rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls
                                    | ContractOperand n ls <- ops
                                  ]
                           in select (pSum .== outV) (1 :: Expr a) 0
                     in select (t .> 0) t 1
                opSh = rawNodeShape opN
             in withIxSet opSh $
                  let barTab = runAccumAdd $ \acc ->
                        parForAccum @i $ \outIx ->
                          parForAccum @kIxK $ \kIx ->
                            let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                                kCoords = decomposeLabelsOrd verts kLs (ixOrd kIx)
                                coords = Map.union outCoords kCoords
                                pSum =
                                  foldl'
                                    (+)
                                    (0 :: Expr a)
                                    [ rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls
                                      | ContractOperand n ls <- ops
                                    ]
                                outV = outTab ! outIx
                                w =
                                  if isLog
                                    then exp (pSum - outV)
                                    else select (pSum .== outV) (1 / (tieTab ! outIx)) 0
                                dstIx = labelsToIxExpr coords opSh opLs
                             in accumWrite acc dstIx (Sum ((cotTab ! outIx) * w))
                   in ContractOperand (tabToRawNode sc barTab) opLs

-- | Second-order DOF (Forward Laplacian) differentiation of an N-ary semiring
-- contraction 'NContract'. For 'StandardSR', applies the generalized Leibniz
-- rule emitting pure 'NContract' nodes!
dofContractIR ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  SomeSemiring a ->
  ContractSpec n i a ->
  Tab r (Expr a) ->
  RawNode n i a ->
  -- | Per-operand @(gradNode :: RawNode n ('IxProd r j) a, lapNode :: RawNode n j a)@
  [(ContractOperand n a, ContractOperand n a)] ->
  (RawNode n (IxProd r i) a, RawNode n i a)
dofContractIR sc (SomeSemiring (_ :: Proxy sr)) spec diagD primalOut opDOFs =
  let outSh = csOutShape spec
      outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      srSh = six @r
      outShG = SIxProd srSh outSh
      -- Fresh vertex IDs for the DOF rank axis r (handles arbitrary rank IxKind!)
      maxV = if Map.null verts then 0 else fst (Map.findMax verts) + 1
      rFlatDims = sixFlatDims srSh
      rLabels = [maxV .. maxV + length rFlatDims - 1]
      vertsWithR = Map.union (Map.fromList (zip rLabels rFlatDims)) verts
   in withIxSet outSh $
        withFloatAddMonoid @a (zeroRawNode outShG, zeroRawNode outSh) $
          if isOp @sr @StandardSR
            then
              let -- First-order transformed gradient: g_C[r, out] = sum_m Contract(..., g_m[r, ...], ...)
                  gTerms =
                    [ mkContract
                        (someSemiring @StandardSR @a)
                        ContractSpec
                          { csOutShape = outShG,
                            csOutLabels = rLabels <> outLs,
                            csVertices = vertsWithR,
                            csOperands =
                              take m ops
                                <> [ContractOperand gN (rLabels <> gLs)]
                                <> drop (m + 1) ops
                          }
                      | (m, (ContractOperand gN gLs, _)) <- zip [0 :: Int ..] opDOFs,
                        not (isZeroRawNode gN)
                    ]
                  gOut = case gTerms of
                    [] -> zeroRawNode outShG
                    (t : ts) -> foldl' addRawNode t ts
                  -- Second-order linear terms: sum_m Contract(..., s_m, ...)
                  sLinTerms =
                    [ mkContract
                        (someSemiring @StandardSR @a)
                        (spec {csOperands = take m ops <> [sOp] <> drop (m + 1) ops})
                      | (m, (_, sOp@(ContractOperand sN _))) <- zip [0 :: Int ..] opDOFs,
                        not (isZeroRawNode sN)
                    ]
                  -- Second-order cross terms: 2 * sum_{m < m'} sum_r D_r * Contract(..., g_m[r,..], ..., g_{m'}[r,..], ...)
                  diagNode = tabToRawNode sc diagD
                  crossTerms =
                    [ let cNode =
                            mkContract
                              (someSemiring @StandardSR @a)
                              ContractSpec
                                { csOutShape = outSh,
                                  csOutLabels = outLs,
                                  csVertices = vertsWithR,
                                  csOperands =
                                    ContractOperand diagNode rLabels
                                      : [ if k == m1
                                            then ContractOperand gN1 (rLabels <> gLs1)
                                            else
                                              if k == m2
                                                then ContractOperand gN2 (rLabels <> gLs2)
                                                else o
                                          | (k, o) <- zip [0 :: Int ..] ops
                                        ]
                                }
                       in tabToRawNode sc (forIx @i (\ix -> 2 * (rawNodeInScope sc cNode ! ix)))
                      | (m1, (ContractOperand gN1 gLs1, _)) <- zip [0 :: Int ..] opDOFs,
                        not (isZeroRawNode gN1),
                        (m2, (ContractOperand gN2 gLs2, _)) <- zip [0 :: Int ..] opDOFs,
                        m1 < m2,
                        not (isZeroRawNode gN2)
                    ]
                  sOut = case sLinTerms <> crossTerms of
                    [] -> zeroRawNode outSh
                    (t : ts) -> foldl' addRawNode t ts
               in (gOut, sOut)
            else
              if isOp @sr @LogSR || isOp @sr @TropicalMaxSR || isOp @sr @TropicalMinSR
                then dofLogOrTropicalContract sc (isOp @sr @LogSR) spec diagD primalOut opDOFs
                else error "dofContractIR: unsupported TensorSemiring"

dofLogOrTropicalContract ::
  forall n r i a.
  (Distinct n, IxSet r, IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  Bool ->
  ContractSpec n i a ->
  Tab r (Expr a) ->
  RawNode n i a ->
  [(ContractOperand n a, ContractOperand n a)] ->
  (RawNode n (IxProd r i) a, RawNode n i a)
dofLogOrTropicalContract sc isLog spec diagD primalOut opDOFs =
  let outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
      kLs = [v | v <- allLs, v `notElem` outLs]
      outTab = rawNodeInScope sc primalOut
   in case labelsToSIx verts kLs of
        SomeSIx (kSh :: SIx kIxK) ->
          withIxSet kSh $
            let gOutTab =
                  forIx @(IxProd r i) $ \(IxPair rIx outIx) ->
                    let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                        outV = outTab ! outIx
                        ties =
                          if isLog
                            then 1
                            else
                              let t = sumIx @kIxK $ \kIx ->
                                    let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                                        pSum = foldl' (+) 0 [rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                                     in select (pSum .== outV) (1 :: Expr a) 0
                               in select (t .> 0) t 1
                     in sumIx @kIxK $ \kIx ->
                          let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                              pSum = foldl' (+) 0 [rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                              gSum =
                                foldl'
                                  (+)
                                  (0 :: Expr a)
                                  [ case rawNodeShape gN of
                                      SIxProd sr' opSh
                                        | Just Refl <- eqSIx (six @r) sr' ->
                                            rawNodeInScope sc gN ! IxPair rIx (labelsToIxExpr coords opSh gLs)
                                      _ -> 0
                                    | (ContractOperand gN gLs, _) <- opDOFs,
                                      not (isZeroRawNode gN)
                                  ]
                              w = if isLog then exp (pSum - outV) else select (pSum .== outV) (1 / ties) 0
                           in w * gSum
                sOutTab =
                  forIx @i $ \outIx ->
                    let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                        outV = outTab ! outIx
                        ties =
                          if isLog
                            then 1
                            else
                              let t = sumIx @kIxK $ \kIx ->
                                    let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                                        pSum = foldl' (+) 0 [rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                                     in select (pSum .== outV) (1 :: Expr a) 0
                               in select (t .> 0) t 1
                        weighted = sumIx @kIxK $ \kIx ->
                          let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                              pSum = foldl' (+) 0 [rawNodeInScope sc n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                              sSum =
                                foldl'
                                  (+)
                                  (0 :: Expr a)
                                  [ rawNodeInScope sc sN ! labelsToIxExpr coords (rawNodeShape sN) sLs
                                    | (_, ContractOperand sN sLs) <- opDOFs,
                                      not (isZeroRawNode sN)
                                  ]
                              w = if isLog then exp (pSum - outV) else select (pSum .== outV) (1 / ties) 0
                              gNorm2 =
                                if isLog
                                  then sumIx @r $ \rIx ->
                                    let gSumR =
                                          foldl'
                                            (+)
                                            (0 :: Expr a)
                                            [ case rawNodeShape gN of
                                                SIxProd sr' opSh
                                                  | Just Refl <- eqSIx (six @r) sr' ->
                                                      rawNodeInScope sc gN ! IxPair rIx (labelsToIxExpr coords opSh gLs)
                                                _ -> 0
                                              | (ContractOperand gN gLs, _) <- opDOFs,
                                                not (isZeroRawNode gN)
                                            ]
                                     in (diagD ! rIx) * gSumR * gSumR
                                  else 0
                           in w * (sSum + gNorm2)
                        gOutNorm2 =
                          if isLog
                            then sumIx @r (\rIx -> (diagD ! rIx) * (gOutTab ! IxPair rIx outIx) * (gOutTab ! IxPair rIx outIx))
                            else 0
                     in weighted - gOutNorm2
             in (tabToRawNode sc gOutTab, tabToRawNode sc sOutTab)

isOp :: forall a b. (Typeable a, Typeable b) => Bool
isOp = case eqT @a @b of
  Just Refl -> True
  Nothing -> False
