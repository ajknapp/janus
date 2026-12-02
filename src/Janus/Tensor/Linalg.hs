{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Core dense linear algebra and structured table constructors for
-- @Janus.Tensor@ (polymorphic over both static 'IxFin' and dynamic 'IxDyn'
-- index sets).
module Janus.Tensor.Linalg
  ( -- * Structured Table Constructors
    eyeTab,
    diagMatTab,
    linspaceTab,
    tabFromList,

    -- * Dense Linear Solvers & Factorizations
    solveLinear,
    cholesky,
    solveLowerTri,
    solveUpperTri,
    choleskySolve,
  )
where

import Data.Int (Int64)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( IxExpr (IxConst, IxOrd, IxPair),
    castT,
    forIx,
    ixOrd,
    ixSizeExpr,
    letTab,
    lit,
    maxIx,
    select,
    sumIx,
    (!),
    (./=),
    (.<),
    (.==),
    (.>),
    (.>=),
  )
import Janus.Tensor.IR (Expr, Tab)
import Janus.Tensor.Index (IxKind (..), IxSet (..))
import Janus.Tensor.ST
  ( forST_,
    freezeMTab,
    liveMTab,
    newMTab,
    newTRef,
    readMTab,
    readTRef,
    runTensorST,
    whenST,
    writeMTab,
    writeTRef,
  )

--------------------------------------------------------------------------------
-- 1. Structured Table Constructors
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
-- 2. Dense Linear Solvers & Factorizations
--------------------------------------------------------------------------------

-- | Solve a dense linear system @A x = b@ via Gaussian elimination with
-- partial pivoting inside 'TensorST'. Works uniformly for both static
-- ('IxFin') and dynamic ('IxDyn') index sets; singular pivots below relative
-- tolerance @max(1e-300, 1e-15 * max |A_ij|)@ are skipped safely without NaN.
solveLinear ::
  forall n.
  (IxSet n) =>
  Tab (IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveLinear aIn bIn =
  let aShared = letTab aIn
      maxA = maxIx @(IxProd n n) (\p -> abs (aShared ! p))
      tol = select (1.0e-15 * maxA .>= 1.0e-300) (1.0e-15 * maxA) 1.0e-300
      nOrd = ixSizeExpr (six @n)
   in runTensorST $ do
        aMat <- newMTab aShared
        bVec <- newMTab bIn
        xVec <- newMTab (forIx @n (const 0.0))
        pivValR <- newTRef (0.0 :: Expr Double)
        pivRowR <- newTRef (0 :: Expr Int64)
        let a = liveMTab aMat
            b = liveMTab bVec
            x = liveMTab xVec
        -- Forward elimination with partial pivoting
        forST_ @n $ \k@(IxOrd kOrd) -> do
          writeTRef pivValR (abs (a ! IxPair k k))
          writeTRef pivRowR kOrd
          forST_ @n $ \r@(IxOrd rOrd) ->
            whenST (rOrd .> kOrd) $ do
              let cand = abs (a ! IxPair r k)
              curMax <- readTRef pivValR
              whenST (cand .> curMax) $ do
                writeTRef pivValR cand
                writeTRef pivRowR rOrd
          pOrd <- readTRef pivRowR
          whenST (pOrd ./= kOrd) $ do
            let pIx = IxOrd @n pOrd
            forST_ @n $ \j@(IxOrd jOrd) ->
              whenST (jOrd .>= kOrd) $ do
                akj <- readMTab aMat (IxPair k j)
                apj <- readMTab aMat (IxPair pIx j)
                writeMTab aMat (IxPair k j) apj
                writeMTab aMat (IxPair pIx j) akj
            bk <- readMTab bVec k
            bp <- readMTab bVec pIx
            writeMTab bVec k bp
            writeMTab bVec pIx bk
          diagVal <- readMTab aMat (IxPair k k)
          whenST (abs diagVal .> tol) $ do
            bk <- readMTab bVec k
            forST_ @n $ \i@(IxOrd iOrd) ->
              whenST (iOrd .> kOrd) $ do
                aik <- readMTab aMat (IxPair i k)
                let f = aik / diagVal
                writeMTab aMat (IxPair i k) 0.0
                forST_ @n $ \j@(IxOrd jOrd) ->
                  whenST (jOrd .> kOrd) $
                    writeMTab aMat (IxPair i j) ((a ! IxPair i j) - f * (a ! IxPair k j))
                writeMTab bVec i ((b ! i) - f * bk)
        -- Back-substitution using functional sumIx over liveMTab
        forST_ @n $ \(IxOrd tOrd) -> do
          let iOrd = nOrd - 1 - tOrd
              iIx = IxOrd @n iOrd
              s = sumIx @n (\j@(IxOrd jOrd) -> select (jOrd .> iOrd) ((a ! IxPair iIx j) * (x ! j)) 0.0)
              aii = a ! IxPair iIx iIx
          whenST (abs aii .> tol) $
            writeMTab xVec iIx (((b ! iIx) - s) / aii)
        freezeMTab xVec

-- | Lower-triangular Cholesky factorization @A = L L^T@ for a symmetric
-- positive-definite matrix @A@. Non-positive diagonal remainders are clamped
-- to @0@ to prevent @NaN@.
cholesky ::
  forall n.
  (IxSet n) =>
  Tab (IxProd n n) (Expr Double) ->
  Tab (IxProd n n) (Expr Double)
cholesky aIn =
  let aShared = letTab aIn
   in runTensorST $ do
        lMat <- newMTab (forIx @(IxProd n n) (const 0.0))
        let l = liveMTab lMat
        forST_ @n $ \i@(IxOrd iOrd) -> do
          forST_ @n $ \j@(IxOrd jOrd) -> do
            whenST (jOrd .< iOrd) $ do
              let s = sumIx @n (\k@(IxOrd kOrd) -> select (kOrd .< jOrd) ((l ! IxPair i k) * (l ! IxPair j k)) 0.0)
                  ljj = l ! IxPair j j
              whenST (ljj .> 1.0e-300) $
                writeMTab lMat (IxPair i j) (((aShared ! IxPair i j) - s) / ljj)
          let sDiag = sumIx @n (\k@(IxOrd kOrd) -> select (kOrd .< iOrd) (let v = l ! IxPair i k in v * v) 0.0)
              remDiag = (aShared ! IxPair i i) - sDiag
          writeMTab lMat (IxPair i i) (select (remDiag .> 0.0) (sqrt (select (remDiag .> 0.0) remDiag 0.0)) 0.0)
        freezeMTab lMat

-- | Forward substitution for lower-triangular system @L y = b@.
solveLowerTri ::
  forall n.
  (IxSet n) =>
  Tab (IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveLowerTri lIn bIn =
  let lShared = letTab lIn
      bShared = letTab bIn
   in runTensorST $ do
        yVec <- newMTab (forIx @n (const 0.0))
        let y = liveMTab yVec
        forST_ @n $ \i@(IxOrd iOrd) -> do
          let s = sumIx @n (\j@(IxOrd jOrd) -> select (jOrd .< iOrd) ((lShared ! IxPair i j) * (y ! j)) 0.0)
              lii = lShared ! IxPair i i
          whenST (abs lii .> 1.0e-300) $
            writeMTab yVec i (((bShared ! i) - s) / lii)
        freezeMTab yVec

-- | Back-substitution for upper-triangular system @U x = y@.
solveUpperTri ::
  forall n.
  (IxSet n) =>
  Tab (IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveUpperTri uIn yIn =
  let uShared = letTab uIn
      yShared = letTab yIn
      nOrd = ixSizeExpr (six @n)
   in runTensorST $ do
        xVec <- newMTab (forIx @n (const 0.0))
        let x = liveMTab xVec
        forST_ @n $ \(IxOrd tOrd) -> do
          let iOrd = nOrd - 1 - tOrd
              iIx = IxOrd @n iOrd
              s = sumIx @n (\j@(IxOrd jOrd) -> select (jOrd .> iOrd) ((uShared ! IxPair iIx j) * (x ! j)) 0.0)
              uii = uShared ! IxPair iIx iIx
          whenST (abs uii .> 1.0e-300) $
            writeMTab xVec iIx (((yShared ! iIx) - s) / uii)
        freezeMTab xVec

-- | Solve SPD linear system @A x = b@ via Cholesky factorization
-- @A = L L^T@, forward substitution @L y = b@, and back-substitution @L^T x = y@.
choleskySolve ::
  forall n.
  (IxSet n) =>
  Tab (IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
choleskySolve aIn bIn =
  let l = letTab (cholesky aIn)
      lT = forIx @(IxProd n n) (\(IxPair i j) -> l ! IxPair j i)
      y = letTab (solveLowerTri l bIn)
   in solveUpperTri lT y
