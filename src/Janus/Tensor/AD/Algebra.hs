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

-- | Open-world differentiation rules for the three algebraic strata of
-- @Janus.Tensor.Algebra@:
--
-- 1. 'DiffMonoid' ('EReduce' & parallel Kogge-Stone 'NAssocScan'):
--    'AddOp', 'MulOp' (100% zero-safe via exclusive prefix/suffix products),
--    'MaxOp', 'MinOp' (tie-normalized subgradients), 'LogSumExpOp' &
--    'LogAddExpOp' (overflow-free softmax-weighted affine/Kogge-Stone scans).
-- 2. 'DiffCommMonoid' ('NRunAccum' / 'AccumM' & 'NScatter'):
--    Dex-style @for@/@accum@ duality for 'AddOp', softmax weights for
--    'LogAddExpOp'/'LogSumExpOp', tie-normalized routing for 'MaxOp'/'MinOp',
--    and zero-safe product rules for 'MulOp'.
-- 3. 'DiffSemiring' ('NContract'):
--    * 'StandardSR': forward sum of contractions, reverse N-ary 'NContract'
--      (feeding directly into the optimal contraction planner & ILP fusion!),
--      and generalized Leibniz contractions for DOF.
--    * 'LogSR': overflow-free posterior-marginal contractions.
--    * 'TropicalMaxSR' / 'TropicalMinSR': tie-normalized Viterbi/shortest-path
--      routing.
module Janus.Tensor.AD.Algebra
  ( -- * Open-World Differentiable Algebra Classes
    DiffMonoid (..),
    DiffCommMonoid (..),
    DiffSemiring (..),

    -- * IR-Level Dispatch for `EReduce` & Parallel Kogge-Stone `NAssocScan`
    jvpReduceIR,
    vjpReduceWeightIR,
    dofReduceIR,
    jvpAssocScanIR,
    vjpAssocScanIR,
    dofAssocScanIR,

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
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import GHC.TypeLits (SomeSymbol (..), someSymbolVal)
import GHC.TypeNats (SomeNat (..), someNatVal)
import qualified Data.Text as Text
import Janus.Tensor.AD.Types
  ( addRawNode,
    conjRawNode,
    isZeroRawNode,
    maxVarInExpr,
    maxVarInNode,
    rawExprToExpr,
    rawNodeToTab,
    tabToRawNode,
    withIxSet,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( AddOp,
    LogAddExpOp,
    LogSumExpOp,
    MaxOp,
    MinOp,
    MulOp,
    SomeCommMonoid (..),
    SomeMonoid (..),
    SomeSemiring (..),
    StandardSR,
    LogSR,
    TropicalMaxSR,
    TropicalMinSR,
    TensorCommMonoid,
    TensorMonoid,
    TensorScalar,
    TensorSemiring,
    someCommMonoid,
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
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Expr (..),
    IxExpr (..),
    RawExpr (..),
    RawNode (..),
    ScalarBinOp (..),
    Tab (..),
    buildNode,
    mapExpr2,
    materialize,
    mkBinOp,
    mkContract,
    mkLit,
    mkRunAccum,
    mkShapeSize,
    rawNodeShape,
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
    runAccum,
    runTensorST,
    newMTab,
    readMTab,
    writeMTab,
    freezeMTab,
    forST_,
  )

--------------------------------------------------------------------------------
-- 1. Open-World Differentiable Algebra Typeclasses
--------------------------------------------------------------------------------

-- | Open-world witness that a 'TensorMonoid' supports forward, reverse, and
-- second-order (DOF) differentiation.
class (TensorMonoid op a, Floating a, Ord a, Show a) => DiffMonoid (op :: K.Type) (a :: K.Type) where
  diffMonoidJvpReduce ::
    (IxSet i) =>
    Proxy op ->
    -- | Primal body @i -> Expr a@
    (IxExpr i -> Expr a) ->
    -- | Tangent body @i -> Expr a@
    (IxExpr i -> Expr a) ->
    -- | Primal reduction result
    Expr a ->
    Expr a

  diffMonoidVjpReduceWeight ::
    (IxSet i) =>
    Proxy op ->
    -- | Primal body @i -> Expr a@
    (IxExpr i -> Expr a) ->
    -- | Primal reduction result
    Expr a ->
    -- | Partial weight @d(reduce body) / d(body ix)@
    (IxExpr i -> Expr a)

  diffMonoidJvpScan ::
    (IxSet i) =>
    Proxy op ->
    -- | Primal input sequence
    Tab i (Expr a) ->
    -- | Primal scan output
    Tab i (Expr a) ->
    -- | Tangent input sequence
    Tab i (Expr a) ->
    Tab i (Expr a)

  diffMonoidVjpScan ::
    (IxSet i) =>
    Proxy op ->
    -- | Primal input sequence
    Tab i (Expr a) ->
    -- | Primal scan output
    Tab i (Expr a) ->
    -- | Output cotangent
    Tab i (Expr a) ->
    Tab i (Expr a)

-- | Open-world witness that a 'TensorCommMonoid' supports differentiation in
-- 'NRunAccum' ('AccumM') and 'NScatter'.
class (TensorCommMonoid op a, DiffMonoid op a) => DiffCommMonoid (op :: K.Type) (a :: K.Type) where
  diffCommMonoidWeight ::
    Proxy op ->
    -- | Individual contributed element
    Expr a ->
    -- | Final accumulated output value at target index
    Expr a ->
    -- | Local sensitivity weight @d(out)/d(elem)@
    Expr a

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
-- 3. Built-in `DiffMonoid` Instances (`AddOp`, `MulOp`, `MaxOp`, `MinOp`, `LogSumExpOp`, `LogAddExpOp`)
--------------------------------------------------------------------------------

-- AddOp
addJvpReduce :: (IxSet i, TensorMonoid AddOp a) => (IxExpr i -> Expr a) -> (IxExpr i -> Expr a) -> Expr a -> Expr a
addJvpReduce _ df _ = sumIx df

addVjpWeight :: (Num (Expr a)) => (IxExpr i -> Expr a) -> Expr a -> IxExpr i -> Expr a
addVjpWeight _ _ _ = 1

addJvpScan :: (IxSet i, TensorMonoid AddOp a) => Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a)
addJvpScan _ _ dx = koggeStoneScan (Proxy @AddOp) dx

addVjpScan :: (IxSet i, TensorMonoid AddOp a) => Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a) -> Tab i (Expr a)
addVjpScan _ _ cot = reverseTab (koggeStoneScan (Proxy @AddOp) (reverseTab cot))

instance DiffMonoid AddOp Float where
  diffMonoidJvpReduce _ = addJvpReduce
  diffMonoidVjpReduceWeight _ = addVjpWeight
  diffMonoidJvpScan _ = addJvpScan
  diffMonoidVjpScan _ = addVjpScan

instance DiffMonoid AddOp Double where
  diffMonoidJvpReduce _ = addJvpReduce
  diffMonoidVjpReduceWeight _ = addVjpWeight
  diffMonoidJvpScan _ = addJvpScan
  diffMonoidVjpScan _ = addVjpScan

-- MulOp (100% zero-safe via exclusive prefix * suffix products!)
mulExclWeights ::
  forall i a.
  (IxSet i, TensorMonoid MulOp a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab i (Expr a)
mulExclWeights xs =
  let pref = shiftRightTab 1 (koggeStoneScan (Proxy @MulOp) xs)
      suff = shiftLeftTab 1 (reverseTab (koggeStoneScan (Proxy @MulOp) (reverseTab xs)))
   in forIx @i (\ix -> (pref ! ix) * (suff ! ix))

mulJvpReduce ::
  forall i a.
  (IxSet i, TensorMonoid AddOp a, TensorMonoid MulOp a, Num a, Show a) =>
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
mulJvpReduce f df _ =
  let w = mulExclWeights (forIx @i f)
   in sumIx (\ix -> (w ! ix) * df ix)

mulVjpWeight ::
  forall i a.
  (IxSet i, TensorMonoid MulOp a, Num a, Show a) =>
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

instance DiffMonoid MulOp Float where
  diffMonoidJvpReduce _ = mulJvpReduce
  diffMonoidVjpReduceWeight _ = mulVjpWeight
  diffMonoidJvpScan _ = mulJvpScan
  diffMonoidVjpScan _ = mulVjpScan

instance DiffMonoid MulOp Double where
  diffMonoidJvpReduce _ = mulJvpReduce
  diffMonoidVjpReduceWeight _ = mulVjpWeight
  diffMonoidJvpScan _ = mulJvpScan
  diffMonoidVjpScan _ = mulVjpScan

-- MaxOp / MinOp (tie-normalized indicator weights for reductions; winning-prefix routing for scans)
extremumVjpWeight ::
  forall i a.
  (IxSet i, TensorMonoid AddOp a, Floating a, Ord a, Show a) =>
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
  (IxSet i, TensorMonoid AddOp a, Floating a, Ord a, Show a) =>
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

instance DiffMonoid MaxOp Float where
  diffMonoidJvpReduce _ = extremumJvpReduce
  diffMonoidVjpReduceWeight _ = extremumVjpWeight
  diffMonoidJvpScan _ = extremumJvpScan
  diffMonoidVjpScan _ = extremumVjpScan

instance DiffMonoid MaxOp Double where
  diffMonoidJvpReduce _ = extremumJvpReduce
  diffMonoidVjpReduceWeight _ = extremumVjpWeight
  diffMonoidJvpScan _ = extremumJvpScan
  diffMonoidVjpScan _ = extremumVjpScan

instance DiffMonoid MinOp Float where
  diffMonoidJvpReduce _ = extremumJvpReduce
  diffMonoidVjpReduceWeight _ = extremumVjpWeight
  diffMonoidJvpScan _ = extremumJvpScan
  diffMonoidVjpScan _ = extremumVjpScan

instance DiffMonoid MinOp Double where
  diffMonoidJvpReduce _ = extremumJvpReduce
  diffMonoidVjpReduceWeight _ = extremumVjpWeight
  diffMonoidJvpScan _ = extremumJvpScan
  diffMonoidVjpScan _ = extremumVjpScan

-- LogSumExpOp / LogAddExpOp (100% overflow-free softmax-weighted affine Kogge-Stone scans!)
lseVjpWeight :: (Floating (Expr a)) => (IxExpr i -> Expr a) -> Expr a -> IxExpr i -> Expr a
lseVjpWeight f outE ix = exp (f ix - outE)

lseJvpReduce ::
  (IxSet i, TensorMonoid AddOp a, Floating a, Show a) =>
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

instance DiffMonoid LogSumExpOp Float where
  diffMonoidJvpReduce _ = lseJvpReduce
  diffMonoidVjpReduceWeight _ = lseVjpWeight
  diffMonoidJvpScan _ = lseJvpScan
  diffMonoidVjpScan _ = lseVjpScan

instance DiffMonoid LogSumExpOp Double where
  diffMonoidJvpReduce _ = lseJvpReduce
  diffMonoidVjpReduceWeight _ = lseVjpWeight
  diffMonoidJvpScan _ = lseJvpScan
  diffMonoidVjpScan _ = lseVjpScan

instance DiffMonoid LogAddExpOp Float where
  diffMonoidJvpReduce _ = lseJvpReduce
  diffMonoidVjpReduceWeight _ = lseVjpWeight
  diffMonoidJvpScan _ = lseJvpScan
  diffMonoidVjpScan _ = lseVjpScan

instance DiffMonoid LogAddExpOp Double where
  diffMonoidJvpReduce _ = lseJvpReduce
  diffMonoidVjpReduceWeight _ = lseVjpWeight
  diffMonoidJvpScan _ = lseJvpScan
  diffMonoidVjpScan _ = lseVjpScan

-- Built-in DiffCommMonoid instances
instance DiffCommMonoid AddOp Float where diffCommMonoidWeight _ _ _ = 1
instance DiffCommMonoid AddOp Double where diffCommMonoidWeight _ _ _ = 1
instance DiffCommMonoid LogAddExpOp Float where diffCommMonoidWeight _ v out = exp (v - out)
instance DiffCommMonoid LogAddExpOp Double where diffCommMonoidWeight _ v out = exp (v - out)
instance DiffCommMonoid LogSumExpOp Float where diffCommMonoidWeight _ v out = exp (v - out)
instance DiffCommMonoid LogSumExpOp Double where diffCommMonoidWeight _ v out = exp (v - out)
instance DiffCommMonoid MaxOp Float where diffCommMonoidWeight _ v out = select (v .== out) 1 0
instance DiffCommMonoid MaxOp Double where diffCommMonoidWeight _ v out = select (v .== out) 1 0
instance DiffCommMonoid MinOp Float where diffCommMonoidWeight _ v out = select (v .== out) 1 0
instance DiffCommMonoid MinOp Double where diffCommMonoidWeight _ v out = select (v .== out) 1 0
instance DiffCommMonoid MulOp Float where diffCommMonoidWeight _ v out = select (v .== 0) 0 (out / v)
instance DiffCommMonoid MulOp Double where diffCommMonoidWeight _ v out = select (v .== 0) 0 (out / v)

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
-- 4. Runtime Existential Dispatch for `EReduce` & `NAssocScan`
--------------------------------------------------------------------------------

withFloatAddMonoid ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ( ( TensorMonoid AddOp a,
      TensorCommMonoid AddOp a,
      TensorMonoid MulOp a,
      TensorCommMonoid MulOp a,
      TensorSemiring StandardSR a,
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
  ( ( TensorMonoid AddOp a,
      TensorCommMonoid AddOp a,
      TensorMonoid MulOp a,
      TensorCommMonoid MulOp a,
      TensorSemiring StandardSR a,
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
  SomeMonoid a ->
  SIx i ->
  (IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  Expr a
jvpReduceIR (SomeMonoid (_ :: Proxy op)) sh f df outE =
  withIxSet sh $
    if isOp @op @AddOp
      then withDiffAddMonoid @a 0 (addJvpReduce f df outE)
      else
        withFloatAddMonoid @a 0 $
          if isOp @op @MulOp
            then mulJvpReduce f df outE
            else
              if isOp @op @MaxOp || isOp @op @MinOp
                then extremumJvpReduce f df outE
                else
                  if isOp @op @LogSumExpOp || isOp @op @LogAddExpOp
                    then lseJvpReduce f df outE
                    else error "jvpReduceIR: unsupported TensorMonoid for differentiation"

vjpReduceWeightIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  SomeMonoid a ->
  SIx i ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  IxExpr i ->
  Expr a
vjpReduceWeightIR (SomeMonoid (_ :: Proxy op)) sh f outE =
  withIxSet sh $
    if isOp @op @AddOp
      then withDiffAddMonoid @a (const 0) (addVjpWeight f outE)
      else
        withFloatAddMonoid @a (const 0) $
          if isOp @op @MulOp
            then mulVjpWeight f outE
            else
              if isOp @op @MaxOp || isOp @op @MinOp
                then extremumVjpWeight f outE
                else
                  if isOp @op @LogSumExpOp || isOp @op @LogAddExpOp
                    then lseVjpWeight f outE
                    else error "vjpReduceWeightIR: unsupported TensorMonoid for differentiation"

-- | DOF (second-order differential operator) rule for 'EReduce':
-- given primal body @v(ix)@, transformed grad @g(r, ix)@, laplacian @s(ix)@,
-- diagonal metric @diagD(r)@, and primal reduction output @outV@, returns
-- @(outGrad :: Tab r (Expr a), outLap :: Expr a)@.
dofReduceIR ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  SomeMonoid a ->
  SIx i ->
  Tab r (Expr a) ->
  (IxExpr i -> Expr a) ->
  (IxExpr r -> IxExpr i -> Expr a) ->
  (IxExpr i -> Expr a) ->
  Expr a ->
  (Tab r (Expr a), Expr a)
dofReduceIR (SomeMonoid (_ :: Proxy op)) sh diagD fv fg fs outV =
  withIxSet sh $
    withFloatAddMonoid @a (forIx @r (const 0), 0) $
      if isOp @op @AddOp
        then
          ( forIx @r (\k -> sumIx @i (\ix -> fg k ix)),
            sumIx @i fs
          )
        else
          if isOp @op @LogSumExpOp || isOp @op @LogAddExpOp
            then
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
            else
              if isOp @op @MaxOp || isOp @op @MinOp
                then
                  let w = extremumVjpWeight fv outV
                   in ( forIx @r (\k -> sumIx @i (\ix -> w ix * fg k ix)),
                        sumIx @i (\ix -> w ix * fs ix)
                      )
                else
                  if isOp @op @MulOp
                    then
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
                    else error "dofReduceIR: unsupported TensorMonoid for DOF"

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
      let matClosed = rawNodeToTab (buildNode (materialize mat))
          rows =
            [ rawNodeToTab (buildNode (materialize (scanSlice (forIx @i (\u -> matClosed ! IxPair (IxConst c) u)))))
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
  (IxSet r, IxSet i, TensorScalar a, TensorMonoid AddOp a, TensorMonoid MulOp a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Tab i (Expr a) ->
  Tab (IxProd r i) (Expr a) ->
  Tab i (Expr a) ->
  (Tab i (Expr a), Tab (IxProd r i) (Expr a), Tab i (Expr a))
dofMulScanRecurrence diagD xs gXs sXs =
  let vTab = koggeStoneScan (Proxy @MulOp) xs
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
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  SomeMonoid a ->
  SIx i ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a
jvpAssocScanIR (SomeMonoid (_ :: Proxy op)) sh xsNode ysNode dxsNode =
  withIxSet sh $
    if isOp @op @AddOp
      then
        withDiffAddMonoid @a (zeroRawNode sh) $
          let lvl = 1 + maximum [maxVarInNode xsNode, maxVarInNode ysNode, maxVarInNode dxsNode]
           in tabToRawNode lvl (addJvpScan (rawNodeToTab xsNode) (rawNodeToTab ysNode) (rawNodeToTab dxsNode))
      else
        withFloatAddMonoid @a (zeroRawNode sh) $
          let xs = rawNodeToTab xsNode
              ys = rawNodeToTab ysNode
              dxs = rawNodeToTab dxsNode
              lvl = 1 + maximum [maxVarInNode xsNode, maxVarInNode ysNode, maxVarInNode dxsNode]
              resTab
                | isOp @op @MulOp = mulJvpScan xs ys dxs
                | isOp @op @MaxOp || isOp @op @MinOp = extremumJvpScan xs ys dxs
                | isOp @op @LogSumExpOp || isOp @op @LogAddExpOp = lseJvpScan xs ys dxs
                | otherwise = error "jvpAssocScanIR: unsupported TensorMonoid for Kogge-Stone scan JVP"
           in tabToRawNode lvl resTab

vjpAssocScanIR ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  SomeMonoid a ->
  SIx i ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a
vjpAssocScanIR (SomeMonoid (_ :: Proxy op)) sh xsNode ysNode cotNode =
  withIxSet sh $
    if isOp @op @AddOp
      then
        withDiffAddMonoid @a (zeroRawNode sh) $
          let lvl = 1 + maximum [maxVarInNode xsNode, maxVarInNode ysNode, maxVarInNode cotNode]
           in tabToRawNode lvl (addVjpScan (rawNodeToTab xsNode) (rawNodeToTab ysNode) (rawNodeToTab cotNode))
      else
        withFloatAddMonoid @a (zeroRawNode sh) $
          let xs = rawNodeToTab xsNode
              ys = rawNodeToTab ysNode
              cot = rawNodeToTab cotNode
              lvl = 1 + maximum [maxVarInNode xsNode, maxVarInNode ysNode, maxVarInNode cotNode]
              resTab
                | isOp @op @MulOp = mulVjpScan xs ys cot
                | isOp @op @MaxOp || isOp @op @MinOp = extremumVjpScan xs ys cot
                | isOp @op @LogSumExpOp || isOp @op @LogAddExpOp = lseVjpScan xs ys cot
                | otherwise = error "vjpAssocScanIR: unsupported TensorMonoid for Kogge-Stone scan VJP"
           in tabToRawNode lvl resTab

dofAssocScanIR ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  SomeMonoid a ->
  SIx i ->
  Tab r (Expr a) ->
  RawNode i a ->
  RawNode i a ->
  RawNode (IxProd r i) a ->
  RawNode i a ->
  (RawNode (IxProd r i) a, RawNode i a)
dofAssocScanIR (SomeMonoid (_ :: Proxy op)) sh diagD xsNode ysNode gXsNode sXsNode =
  withIxSet sh $
    withFloatAddMonoid @a (zeroRawNode (SIxProd (six @r) sh), zeroRawNode sh) $
      let xs = rawNodeToTab xsNode
          ys = rawNodeToTab ysNode
          gXs = rawNodeToTab gXsNode
          sXs = rawNodeToTab sXsNode
          lvl = 1 + maximum [maxVarInNode xsNode, maxVarInNode ysNode, maxVarInNode gXsNode, maxVarInNode sXsNode]
       in if isOp @op @AddOp
            then
              let gOut = mapRowScan (koggeStoneScan (Proxy @AddOp)) gXs
                  sOut = koggeStoneScan (Proxy @AddOp) sXs
               in (tabToRawNode lvl gOut, tabToRawNode lvl sOut)
            else
              if isOp @op @MulOp
                then
                  let (_, gOut, sOut) = dofMulScanRecurrence diagD xs gXs sXs
                   in (tabToRawNode lvl gOut, tabToRawNode lvl sOut)
                else
                  if isOp @op @LogSumExpOp || isOp @op @LogAddExpOp
                    then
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
                       in (tabToRawNode lvl gOut, tabToRawNode lvl sOut)
                    else
                      if isOp @op @MaxOp || isOp @op @MinOp
                        then
                          let gOut = mapRowScan (extremumJvpScan xs ys) gXs
                              sOut = extremumJvpScan xs ys sXs
                           in (tabToRawNode lvl gOut, tabToRawNode lvl sOut)
                        else error "dofAssocScanIR: unsupported TensorMonoid for DOF scan"

--------------------------------------------------------------------------------
-- 5. Runtime Existential Dispatch for `NScatter` & `NRunAccum` (`AccumM`)
--------------------------------------------------------------------------------

commMonoidIsAdd :: SomeCommMonoid a -> Bool
commMonoidIsAdd (SomeCommMonoid (_ :: Proxy op)) = isOp @op @AddOp

commMonoidElementWeight ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  SomeCommMonoid a ->
  Expr a ->
  Expr a ->
  Expr a
commMonoidElementWeight (SomeCommMonoid (_ :: Proxy op)) v outV
  | isOp @op @AddOp = 1
  | isOp @op @LogAddExpOp || isOp @op @LogSumExpOp = exp (v - outV)
  | isOp @op @MaxOp || isOp @op @MinOp = select (v .== outV) 1 0
  | isOp @op @MulOp = select (v .== 0) 0 (outV / v)
  | otherwise = error "commMonoidElementWeight: unsupported TensorCommMonoid"

jvpScatterIR ::
  forall i j a.
  (TensorScalar a, Floating a, Show a) =>
  SomeCommMonoid a ->
  SIx i ->
  SIx j ->
  Int ->
  IxExpr i ->
  RawExpr a ->
  RawExpr a ->
  RawNode i a ->
  RawNode i a
jvpScatterIR cm@(SomeCommMonoid (_ :: Proxy op)) si sj srcVar dstIx valE dValE primalOut =
  withIxSet si $
    withIxSet sj $
      if isOp @op @AddOp
        then withDiffAddMonoid @a (zeroRawNode si) $
          mkRunAccum (someCommMonoid @AddOp @a) si (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx dValE]])
        else
          withFloatAddMonoid @a (zeroRawNode si) $
            let outTab = rawNodeToTab primalOut
                wExpr
                  | isOp @op @LogAddExpOp || isOp @op @LogSumExpOp =
                      let w = exp (rawExprToExpr valE - (outTab ! dstIx))
                       in unExpr (w * rawExprToExpr dValE) (1 + max srcVar (maxVarInExpr valE))
                  | isOp @op @MaxOp || isOp @op @MinOp =
                      let isWin = rawExprToExpr valE .== (outTab ! dstIx)
                          -- Normalize ties via AddOp scatter count
                          cntNode =
                            mkRunAccum
                              (someCommMonoid @AddOp @a)
                              si
                              ( AccumProgram
                                  [ AccumParFor
                                      sj
                                      srcVar
                                      [ AccumWrite
                                          dstIx
                                          (unExpr (select isWin 1 0) (1 + max srcVar (maxVarInExpr valE)))
                                      ]
                                  ]
                              )
                          cntTab = rawNodeToTab cntNode
                          c = cntTab ! dstIx
                          w = select isWin (1 / select (c .> 0) c 1) 0
                       in unExpr (w * rawExprToExpr dValE) (1 + max srcVar (maxVarInExpr valE))
                  | isOp @op @MulOp =
                      -- Zero-safe MulOp scatter JVP: for each bin, compute zero count and non-zero product
                      let nzProdNode =
                            mkRunAccum
                              (someCommMonoid @MulOp @a)
                              si
                              ( AccumProgram
                                  [ AccumParFor
                                      sj
                                      srcVar
                                      [ AccumWrite
                                          dstIx
                                          (unExpr (select (rawExprToExpr valE .== 0) 1 (rawExprToExpr valE)) (1 + max srcVar (maxVarInExpr valE)))
                                      ]
                                  ]
                              )
                          zCntNode =
                            mkRunAccum
                              (someCommMonoid @AddOp @a)
                              si
                              ( AccumProgram
                                  [ AccumParFor
                                      sj
                                      srcVar
                                      [ AccumWrite
                                          dstIx
                                          (unExpr (select (rawExprToExpr valE .== 0) 1 0) (1 + max srcVar (maxVarInExpr valE)))
                                      ]
                                  ]
                              )
                          nzP = rawNodeToTab nzProdNode ! dstIx
                          zc = rawNodeToTab zCntNode ! dstIx
                          vE = rawExprToExpr valE
                          w =
                            select
                              (zc .== 0)
                              (nzP / select (vE .== 0) 1 vE)
                              (select ((zc .== 1) `andB` (vE .== 0)) nzP 0)
                       in unExpr (w * rawExprToExpr dValE) (1 + max srcVar (maxVarInExpr valE))
                  | otherwise =
                      let w = commMonoidElementWeight cm (rawExprToExpr valE) (outTab ! dstIx)
                       in unExpr (w * rawExprToExpr dValE) (1 + max srcVar (maxVarInExpr valE))
             in mkRunAccum (someCommMonoid @AddOp @a) si (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx wExpr]])
  where
    andB :: Expr Bool -> Expr Bool -> Expr Bool
    andB = mapExpr2 (mkBinOp BAnd)

-- | Compute per-source-element weight @d(out[dstIx]) / d(val)@ for 'NScatter'.
vjpScatterWeightsIR ::
  forall i j a.
  (TensorScalar a, Floating a, Show a) =>
  SomeCommMonoid a ->
  SIx i ->
  SIx j ->
  Int ->
  IxExpr i ->
  RawExpr a ->
  RawNode i a ->
  RawExpr a
vjpScatterWeightsIR cm@(SomeCommMonoid (_ :: Proxy op)) si sj srcVar dstIx valE primalOut =
  withIxSet si $
    withIxSet sj $
      if isOp @op @AddOp
        then mkLit 1
        else
          withFloatAddMonoid @a (mkLit 0) $
            let outTab = rawNodeToTab primalOut
                lvl = 1 + max srcVar (maxVarInExpr valE)
             in if isOp @op @MaxOp || isOp @op @MinOp
                  then
                    let isWin = rawExprToExpr valE .== (outTab ! dstIx)
                        cntNode =
                          mkRunAccum
                            (someCommMonoid @AddOp @a)
                            si
                            (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx (unExpr (select isWin 1 0) lvl)]])
                        c = rawNodeToTab cntNode ! dstIx
                     in unExpr (select isWin (1 / select (c .> 0) c 1) 0) lvl
                  else
                    if isOp @op @MulOp
                      then
                        let vE = rawExprToExpr valE
                            nzProdNode =
                              mkRunAccum
                                (someCommMonoid @MulOp @a)
                                si
                                (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx (unExpr (select (vE .== 0) 1 vE) lvl)]])
                            zCntNode =
                              mkRunAccum
                                (someCommMonoid @AddOp @a)
                                si
                                (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx (unExpr (select (vE .== 0) 1 0) lvl)]])
                            nzP = rawNodeToTab nzProdNode ! dstIx
                            zc = rawNodeToTab zCntNode ! dstIx
                            andB = mapExpr2 (mkBinOp BAnd)
                         in unExpr
                              ( select
                                  (zc .== 0)
                                  (nzP / select (vE .== 0) 1 vE)
                                  (select ((zc .== 1) `andB` (vE .== 0)) nzP 0)
                              )
                              lvl
                      else unExpr (commMonoidElementWeight cm (rawExprToExpr valE) (outTab ! dstIx)) lvl

dofScatterIR ::
  forall r i j a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  SomeCommMonoid a ->
  SIx i ->
  SIx j ->
  Tab r (Expr a) ->
  Int ->
  IxExpr i ->
  RawExpr a ->
  (IxExpr r -> RawExpr a) ->
  RawExpr a ->
  RawNode i a ->
  (RawNode (IxProd r i) a, RawNode i a)
dofScatterIR cm@(SomeCommMonoid (_ :: Proxy op)) si sj diagD srcVar dstIx valE gValFn sValE primalOut =
  withIxSet si $
    withIxSet sj $
      withFloatAddMonoid @a (zeroRawNode (SIxProd (six @r) si), zeroRawNode si) $
        let lvl = 2 + maximum [srcVar, maxVarInExpr valE, maxVarInExpr sValE]
            sr = six @r
            rVar = lvl
            outShG = SIxProd sr si
            gOut =
              mkRunAccum
                (someCommMonoid @AddOp @a)
                outShG
                ( AccumProgram
                    [ AccumParFor
                        sr
                        rVar
                        [ AccumParFor
                            sj
                            srcVar
                            [ AccumWrite
                                (RIxPair (RIxVar rVar sr) dstIx)
                                ( if isOp @op @AddOp
                                    then gValFn (RIxVar rVar sr)
                                    else
                                      let w = vjpScatterWeightsIR cm si sj srcVar dstIx valE primalOut
                                       in mkBinOp BMul w (gValFn (RIxVar rVar sr))
                                )
                            ]
                        ]
                    ]
                )
            sOut
              | isOp @op @AddOp =
                  mkRunAccum (someCommMonoid @AddOp @a) si (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx sValE]])
              | isOp @op @LogAddExpOp || isOp @op @LogSumExpOp =
                  let outTab = rawNodeToTab primalOut
                      gOutTab = rawNodeToTab gOut
                      wSumNode =
                        mkRunAccum
                          (someCommMonoid @AddOp @a)
                          si
                          ( AccumProgram
                              [ AccumParFor
                                  sj
                                  srcVar
                                  [ AccumWrite
                                      dstIx
                                      ( unExpr
                                          ( let p = exp (rawExprToExpr valE - (outTab ! dstIx))
                                                gNorm2 = sumIx @r (\k -> (diagD ! k) * rawExprToExpr (gValFn k) * rawExprToExpr (gValFn k))
                                             in p * (rawExprToExpr sValE + gNorm2)
                                          )
                                          (lvl + 1)
                                      )
                                  ]
                              ]
                          )
                      wSumTab = rawNodeToTab wSumNode
                   in tabToRawNode (lvl + 2) $
                        forIx @i $ \ix ->
                          (wSumTab ! ix) - sumIx @r (\k -> (diagD ! k) * (gOutTab ! IxPair k ix) * (gOutTab ! IxPair k ix))
              | otherwise =
                  let w = vjpScatterWeightsIR cm si sj srcVar dstIx valE primalOut
                   in mkRunAccum (someCommMonoid @AddOp @a) si (AccumProgram [AccumParFor sj srcVar [AccumWrite dstIx (mkBinOp BMul w sValE)]])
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
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  SomeSemiring a ->
  ContractSpec i a ->
  RawNode i a ->
  -- | Tangents corresponding 1-to-1 with @csOperands spec@
  [ContractOperand a] ->
  RawNode i a
jvpContractIR (SomeSemiring (_ :: Proxy sr)) spec primalOut dOps =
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
                then jvpLogOrTropicalContract True spec primalOut dOps
                else
                  if isOp @sr @TropicalMaxSR || isOp @sr @TropicalMinSR
                    then jvpLogOrTropicalContract False spec primalOut dOps
                    else error "jvpContractIR: unsupported TensorSemiring"

jvpLogOrTropicalContract ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, Floating a, Ord a, Show a) =>
  Bool -> -- True = LogSR, False = TropicalMax/Min
  ContractSpec i a ->
  RawNode i a ->
  [ContractOperand a] ->
  RawNode i a
jvpLogOrTropicalContract isLog spec primalOut dOps =
  let outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
      kLs = [v | v <- allLs, v `notElem` outLs]
      outTab = rawNodeToTab primalOut
      lvl = 1 + maximum (0 : [maxVarInNode n | ContractOperand n _ <- ops <> dOps])
   in case labelsToSIx verts kLs of
        SomeSIx (kSh :: SIx kIxK) ->
          withIxSet kSh $
            tabToRawNode lvl $
              forIx @i $ \outIx ->
                let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                    sumTerm (kIx :: IxExpr kIxK) =
                      let kCoords = decomposeLabelsOrd verts kLs (ixOrd kIx)
                          coords = Map.union outCoords kCoords
                          pSum =
                            foldl'
                              (+)
                              (0 :: Expr a)
                              [ rawNodeToTab opN ! labelsToIxExpr coords (rawNodeShape opN) ls
                                | ContractOperand opN ls <- ops
                              ]
                          dSum =
                            foldl'
                              (+)
                              (0 :: Expr a)
                              [ rawNodeToTab dN ! labelsToIxExpr coords (rawNodeShape dN) ls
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
  ContractSpec i a ->
  RawNode i a ->
  RawNode i a ->
  [ContractOperand a]
vjpContractIR (SomeSemiring (_ :: Proxy sr)) spec primalOut cotNode =
  let outSh = csOutShape spec
      ops = csOperands spec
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
                then vjpLogOrTropicalContract True spec primalOut cotNode
                else
                  if isOp @sr @TropicalMaxSR || isOp @sr @TropicalMinSR
                    then vjpLogOrTropicalContract False spec primalOut cotNode
                    else error "vjpContractIR: unsupported TensorSemiring"
  where
    vjpStandardOperand ::
      (TensorMonoid AddOp a, TensorCommMonoid AddOp a, TensorSemiring StandardSR a) =>
      Int ->
      ContractOperand a ->
      ContractOperand a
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
                          diagTab = rawNodeToTab diagNode
                          lvl = 1 + maxVarInNode diagNode
                          scatTab = runAccum (Proxy @AddOp) $ \acc ->
                            parForAccum @uIx $ \uIx ->
                              let coords = decomposeLabelsOrd (csVertices spec) uniqLs (ixOrd uIx)
                                  dstIx = labelsToIxExpr coords opSh opLs
                               in accumWrite acc dstIx (diagTab ! uIx)
                       in ContractOperand (tabToRawNode lvl scatTab) opLs

vjpLogOrTropicalContract ::
  forall i a.
  (IxSet i, TensorScalar a, TensorMonoid AddOp a, TensorCommMonoid AddOp a, Floating a, Ord a, Show a) =>
  Bool ->
  ContractSpec i a ->
  RawNode i a ->
  RawNode i a ->
  [ContractOperand a]
vjpLogOrTropicalContract isLog spec primalOut cotNode =
  let outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
      kLs = [v | v <- allLs, v `notElem` outLs]
      outTab = rawNodeToTab primalOut
      cotTab = rawNodeToTab cotNode
      lvl = 1 + maximum (maxVarInNode cotNode : [maxVarInNode n | ContractOperand n _ <- ops])
   in case labelsToSIx verts kLs of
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
                                  [ rawNodeToTab opN ! labelsToIxExpr coords (rawNodeShape opN) ls
                                    | ContractOperand opN ls <- ops
                                  ]
                           in select (pSum .== outV) (1 :: Expr a) 0
                     in select (t .> 0) t 1
                gradForOp (ContractOperand opN opLs) =
                  let opSh = rawNodeShape opN
                   in withIxSet opSh $
                        let barTab = runAccum (Proxy @AddOp) $ \acc ->
                              parForAccum @i $ \outIx ->
                                parForAccum @kIxK $ \kIx ->
                                  let outCoords = decomposeLabelsOrd verts outLs (ixOrd outIx)
                                      kCoords = decomposeLabelsOrd verts kLs (ixOrd kIx)
                                      coords = Map.union outCoords kCoords
                                      pSum =
                                        foldl'
                                          (+)
                                          (0 :: Expr a)
                                          [ rawNodeToTab n ! labelsToIxExpr coords (rawNodeShape n) ls
                                            | ContractOperand n ls <- ops
                                          ]
                                      outV = outTab ! outIx
                                      w =
                                        if isLog
                                          then exp (pSum - outV)
                                          else select (pSum .== outV) (1 / (tieTab ! outIx)) 0
                                      dstIx = labelsToIxExpr coords opSh opLs
                                   in accumWrite acc dstIx ((cotTab ! outIx) * w)
                         in ContractOperand (tabToRawNode lvl barTab) opLs
             in map gradForOp ops

-- | Second-order DOF (Forward Laplacian) differentiation of an N-ary semiring
-- contraction 'NContract'. For 'StandardSR', applies the generalized Leibniz
-- rule emitting pure 'NContract' nodes!
dofContractIR ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  SomeSemiring a ->
  ContractSpec i a ->
  Tab r (Expr a) ->
  RawNode i a ->
  -- | Per-operand @(gradNode :: RawNode ('IxProd r j) a, lapNode :: RawNode j a)@
  [(ContractOperand a, ContractOperand a)] ->
  (RawNode (IxProd r i) a, RawNode i a)
dofContractIR (SomeSemiring (_ :: Proxy sr)) spec diagD primalOut opDOFs =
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
      lvl = 1 + maxVarInNode primalOut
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
                  diagNode = tabToRawNode lvl diagD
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
                       in tabToRawNode (lvl + 1) (forIx @i (\ix -> 2 * (rawNodeToTab cNode ! ix)))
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
                then dofLogOrTropicalContract (isOp @sr @LogSR) spec diagD primalOut opDOFs
                else error "dofContractIR: unsupported TensorSemiring"

dofLogOrTropicalContract ::
  forall r i a.
  (IxSet r, IxSet i, TensorScalar a, TensorMonoid AddOp a, Floating a, Ord a, Show a) =>
  Bool ->
  ContractSpec i a ->
  Tab r (Expr a) ->
  RawNode i a ->
  [(ContractOperand a, ContractOperand a)] ->
  (RawNode (IxProd r i) a, RawNode i a)
dofLogOrTropicalContract isLog spec diagD primalOut opDOFs =
  let outLs = csOutLabels spec
      verts = csVertices spec
      ops = csOperands spec
      allLs = nub (outLs <> concatMap (\(ContractOperand _ ls) -> ls) ops)
      kLs = [v | v <- allLs, v `notElem` outLs]
      outTab = rawNodeToTab primalOut
      lvl = 1 + maxVarInNode primalOut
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
                                        pSum = foldl' (+) 0 [rawNodeToTab n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                                     in select (pSum .== outV) (1 :: Expr a) 0
                               in select (t .> 0) t 1
                     in sumIx @kIxK $ \kIx ->
                          let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                              pSum = foldl' (+) 0 [rawNodeToTab n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                              gSum =
                                foldl'
                                  (+)
                                  (0 :: Expr a)
                                  [ case rawNodeShape gN of
                                      SIxProd sr' opSh
                                        | Just Refl <- eqSIx (six @r) sr' ->
                                            rawNodeToTab gN ! IxPair rIx (labelsToIxExpr coords opSh gLs)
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
                                        pSum = foldl' (+) 0 [rawNodeToTab n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                                     in select (pSum .== outV) (1 :: Expr a) 0
                               in select (t .> 0) t 1
                        weighted = sumIx @kIxK $ \kIx ->
                          let coords = Map.union outCoords (decomposeLabelsOrd verts kLs (ixOrd kIx))
                              pSum = foldl' (+) 0 [rawNodeToTab n ! labelsToIxExpr coords (rawNodeShape n) ls | ContractOperand n ls <- ops]
                              sSum =
                                foldl'
                                  (+)
                                  (0 :: Expr a)
                                  [ rawNodeToTab sN ! labelsToIxExpr coords (rawNodeShape sN) sLs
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
                                                      rawNodeToTab gN ! IxPair rIx (labelsToIxExpr coords opSh gLs)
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
             in (tabToRawNode lvl gOutTab, tabToRawNode (lvl + 1) sOutTab)

isOp :: forall a b. (Typeable a, Typeable b) => Bool
isOp = case eqT @a @b of
  Just Refl -> True
  Nothing -> False
