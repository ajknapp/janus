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
  ( castT,
    forIx,
    ixFromOrd,
    ixFst,
    ixOrd,
    ixPair,
    ixSizeExpr,
    ixSnd,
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
import Janus.Tensor.IR (Expr, IxExpr (IxConst), Tab)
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
  Tab ('IxProd i i) (Expr a)
eyeTab =
  forIx $ \p ->
    select (ixOrd (ixFst p) .== ixOrd (ixSnd p)) (lit 1) (lit 0)

-- | Diagonal matrix with entries from vector @d@ on the main diagonal.
diagMatTab ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  Tab i (Expr a) ->
  Tab ('IxProd i i) (Expr a)
diagMatTab d =
  forIx $ \p ->
    select (ixOrd (ixFst p) .== ixOrd (ixSnd p)) (d ! ixFst p) (lit 0)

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
   in forIx @n $ \i -> start + (stop - start) * (castT (ixOrd i) / denom)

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
      IxConst k _ | k >= 0 && k < length xs -> xs !! k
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
  Tab ('IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveLinear aIn bIn =
  let aShared = letTab aIn
      maxA = maxIx @('IxProd n n) (\p -> abs (aShared ! p))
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
        forST_ @n $ \k -> do
          let kOrd = ixOrd k
          writeTRef pivValR (abs (a ! ixPair k k))
          writeTRef pivRowR kOrd
          forST_ @n $ \r ->
            whenST (ixOrd r .> kOrd) $ do
              let cand = abs (a ! ixPair r k)
              curMax <- readTRef pivValR
              whenST (cand .> curMax) $ do
                writeTRef pivValR cand
                writeTRef pivRowR (ixOrd r)
          pOrd <- readTRef pivRowR
          whenST (pOrd ./= kOrd) $ do
            let pIx = ixFromOrd @n pOrd
            forST_ @n $ \j ->
              whenST (ixOrd j .>= kOrd) $ do
                akj <- readMTab aMat (ixPair k j)
                apj <- readMTab aMat (ixPair pIx j)
                writeMTab aMat (ixPair k j) apj
                writeMTab aMat (ixPair pIx j) akj
            bk <- readMTab bVec k
            bp <- readMTab bVec pIx
            writeMTab bVec k bp
            writeMTab bVec pIx bk
          diagVal <- readMTab aMat (ixPair k k)
          whenST (abs diagVal .> tol) $ do
            bk <- readMTab bVec k
            forST_ @n $ \i ->
              whenST (ixOrd i .> kOrd) $ do
                aik <- readMTab aMat (ixPair i k)
                let f = aik / diagVal
                writeMTab aMat (ixPair i k) 0.0
                forST_ @n $ \j ->
                  whenST (ixOrd j .> kOrd) $
                    writeMTab aMat (ixPair i j) ((a ! ixPair i j) - f * (a ! ixPair k j))
                writeMTab bVec i ((b ! i) - f * bk)
        -- Back-substitution using functional sumIx over liveMTab
        forST_ @n $ \t -> do
          let iOrd = nOrd - 1 - ixOrd t
              iIx = ixFromOrd @n iOrd
              s = sumIx @n (\j -> select (ixOrd j .> iOrd) ((a ! ixPair iIx j) * (x ! j)) 0.0)
              aii = a ! ixPair iIx iIx
          whenST (abs aii .> tol) $
            writeMTab xVec iIx (((b ! iIx) - s) / aii)
        freezeMTab xVec

-- | Lower-triangular Cholesky factorization @A = L L^T@ for a symmetric
-- positive-definite matrix @A@. Non-positive diagonal remainders are clamped
-- to @0@ to prevent @NaN@.
cholesky ::
  forall n.
  (IxSet n) =>
  Tab ('IxProd n n) (Expr Double) ->
  Tab ('IxProd n n) (Expr Double)
cholesky aIn =
  let aShared = letTab aIn
   in runTensorST $ do
        lMat <- newMTab (forIx @('IxProd n n) (const 0.0))
        let l = liveMTab lMat
        forST_ @n $ \i -> do
          let iOrd = ixOrd i
          forST_ @n $ \j -> do
            let jOrd = ixOrd j
            whenST (jOrd .< iOrd) $ do
              let s = sumIx @n (\k -> select (ixOrd k .< jOrd) ((l ! ixPair i k) * (l ! ixPair j k)) 0.0)
                  ljj = l ! ixPair j j
              whenST (ljj .> 1.0e-300) $
                writeMTab lMat (ixPair i j) (((aShared ! ixPair i j) - s) / ljj)
          let sDiag = sumIx @n (\k -> select (ixOrd k .< iOrd) (let v = l ! ixPair i k in v * v) 0.0)
              remDiag = (aShared ! ixPair i i) - sDiag
          writeMTab lMat (ixPair i i) (select (remDiag .> 0.0) (sqrt (select (remDiag .> 0.0) remDiag 0.0)) 0.0)
        freezeMTab lMat

-- | Forward substitution for lower-triangular system @L y = b@.
solveLowerTri ::
  forall n.
  (IxSet n) =>
  Tab ('IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveLowerTri lIn bIn =
  let lShared = letTab lIn
      bShared = letTab bIn
   in runTensorST $ do
        yVec <- newMTab (forIx @n (const 0.0))
        let y = liveMTab yVec
        forST_ @n $ \i -> do
          let iOrd = ixOrd i
              s = sumIx @n (\j -> select (ixOrd j .< iOrd) ((lShared ! ixPair i j) * (y ! j)) 0.0)
              lii = lShared ! ixPair i i
          whenST (abs lii .> 1.0e-300) $
            writeMTab yVec i (((bShared ! i) - s) / lii)
        freezeMTab yVec

-- | Back-substitution for upper-triangular system @U x = y@.
solveUpperTri ::
  forall n.
  (IxSet n) =>
  Tab ('IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
solveUpperTri uIn yIn =
  let uShared = letTab uIn
      yShared = letTab yIn
      nOrd = ixSizeExpr (six @n)
   in runTensorST $ do
        xVec <- newMTab (forIx @n (const 0.0))
        let x = liveMTab xVec
        forST_ @n $ \t -> do
          let iOrd = nOrd - 1 - ixOrd t
              iIx = ixFromOrd @n iOrd
              s = sumIx @n (\j -> select (ixOrd j .> iOrd) ((uShared ! ixPair iIx j) * (x ! j)) 0.0)
              uii = uShared ! ixPair iIx iIx
          whenST (abs uii .> 1.0e-300) $
            writeMTab xVec iIx (((yShared ! iIx) - s) / uii)
        freezeMTab xVec

-- | Solve SPD linear system @A x = b@ via Cholesky factorization
-- @A = L L^T@, forward substitution @L y = b@, and back-substitution @L^T x = y@.
choleskySolve ::
  forall n.
  (IxSet n) =>
  Tab ('IxProd n n) (Expr Double) ->
  Tab n (Expr Double) ->
  Tab n (Expr Double)
choleskySolve aIn bIn =
  let l = letTab (cholesky aIn)
      lT = forIx @('IxProd n n) (\p -> l ! ixPair (ixSnd p) (ixFst p))
      y = letTab (solveLowerTri l bIn)
   in solveUpperTri lT y
