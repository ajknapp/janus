{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Shared functional combinators and multi-step state-loop runners for
-- @janus-examples@.
--
-- Isolates reusable pure Tensor DSL helpers ('tabFromList', 'linspace',
-- 'eyeTab', 'clampE', 'maxE', 'minE', 'shapeSize'), a generic single-compile
-- multi-step iterator ('runIterate', 'runIterateWithCtx') supporting all three
-- backends (@BackendC@, @BackendIO@, @BackendCUDA@), and minimal bridges for
-- currently missing core @Janus.Tensor@ primitives ('floorClamped',
-- 'readTRefLive', 'liveMTab', 'V3Ref').
module Janus.Examples.Common.Tensor
  ( -- * Pure Tensor DSL Helpers
    shareTab,
    tabFromList,
    clampE,
    maxE,
    minE,
    shapeSize,
    linspace,
    eyeTab,

    -- * Clamped Integer Floor (until core Janus adds float-to-int / floor)
    bitPowersUpTo,
    floorClamped,
    floorClampedDyn,

    -- * Minimal TensorST Bridges (until core Janus adds whileSTM / live views)
    readTRefLive,
    liveMTab,
    V3Ref (..),
    newV3Ref,
    readV3Ref,
    readV3RefLive,
    writeV3Ref,
    modifyV3Ref,

    -- * Multi-Step Functional State Iterators (C / IO / CUDA)
    runIterate,
    runIterateWithCtx,
  )
where

import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BS8
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign.Ptr (Ptr)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, PortableC, withJanusC)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdMem (..),
    CmdRefPtr (..),
    CmdStorable (..),
    ExpSized (..),
  )
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (withJanusType)
import Janus.Examples.Common.CLI (CommonOpts (..), ExampleBackend (..))
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Tensor
import Janus.Tensor.DSL (inputTab)

--------------------------------------------------------------------------------
-- 1. Pure Tensor DSL Helpers
--------------------------------------------------------------------------------

-- | Memoize a closed materialized 'Tab' into a single shared 'RawNode' so
-- multi-stage pipelines (e.g. 2D FFT stages, Stable Fluids PDE operators) build
-- linear-size IR graphs instead of re-invoking HOAS 'TNode' builders on every
-- @(!)@ read. Safe for closed tables (no enclosing 'forIx' index variables).
shareTab :: (TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
shareTab tab =
  let !raw = buildNode (materialize tab)
   in fromNode (TNode (\_ -> raw))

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
    go _ _ [] _ = error "Janus.Examples.Common.Tensor.tabFromList: empty list"
    go _ _ [x] _ = x
    go lo len ys ordE =
      let mid = len `div` 2
          (lPart, rPart) = splitAt mid ys
          midOrd = lit (fromIntegral (lo + mid) :: Int64)
       in select (ordE .< midOrd) (go lo mid lPart ordE) (go (lo + mid) (len - mid) rPart ordE)

-- | Clamp a scalar expression to @[lo, hi]@.
clampE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a -> Expr a
clampE lo hi x = select (x .< lo) lo (select (x .> hi) hi x)

-- | Scalar maximum via 'select'.
maxE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
maxE a b = select (a .>= b) a b

-- | Scalar minimum via 'select'.
minE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
minE a b = select (a .<= b) a b

-- | Runtime cardinality of an index set @i@ as @Expr Int64@.
shapeSize :: forall i. (IxSet i) => Expr Int64
shapeSize = liftRawExpr (mkShapeSize (six @i))

-- | Evenly spaced inclusive grid over @[start, stop]@.
linspace :: forall n. (IxSet n) => Expr Double -> Expr Double -> Tab n (Expr Double)
linspace start stop =
  let nE = shapeSize @n
      denom = select (nE .> 1) (castT (nE - 1)) 1.0
   in forIx @n $ \i -> start + (stop - start) * (castT (ixOrd i) / denom)

-- | Identity matrix @I@ over @i x i@.
eyeTab :: (IxSet i) => Tab ('IxProd i i) (Expr Double)
eyeTab = forIx $ \p -> select (ixOrd (ixFst p) .== ixOrd (ixSnd p)) 1.0 0.0

--------------------------------------------------------------------------------
-- 2. Clamped Integer Floor
--------------------------------------------------------------------------------

-- | Descending powers of two @[2^k, ..., 2, 1]@ covering @[0, maxVal]@.
bitPowersUpTo :: Int -> [Int64]
bitPowersUpTo maxVal
  | maxVal <= 0 = []
  | otherwise = reverse (takeWhile (<= fromIntegral maxVal) (iterate (* 2) 1))

-- | Exact integer @floor(x)@ clamped to @[0, maxIdx]@ using a @forM_@ binary
-- search over powers of two (needed because core @Janus.Tensor@ does not yet
-- provide scalar @floor@ or @Double -> Int64@ casts).
floorClamped :: Int -> Expr Double -> Expr Int64
floorClamped maxIdx = floorClampedDyn (lit (fromIntegral maxIdx)) maxIdx

-- | Dynamic-upper-bound variant of 'floorClamped' for @0 <= maxIdx <= maxCap@.
floorClampedDyn :: Expr Int64 -> Int -> Expr Double -> Expr Int64
floorClampedDyn maxIdx maxCap x = runTensorSTScalar @Int64 $ do
  maxRef <- newTRef maxIdx
  xRef <- newTRef x
  accRef <- newTRef (0 :: Expr Int64)
  forM_ (bitPowersUpTo maxCap) $ \b -> do
    let cand = readTRefLive accRef + lit b
    whenST (cand .<= readTRefLive maxRef .&& castT cand .<= readTRefLive xRef) $
      writeTRef accRef cand
  readTRef accRef

--------------------------------------------------------------------------------
-- 3. Minimal TensorST Bridges
--------------------------------------------------------------------------------

-- | Live read of a 'TRef' inside 'TensorST' (required for 'whileST' conditions
-- because 'readTRef' emits a pre-loop snapshot statement).
readTRefLive :: forall a s. (TensorScalar a) => TRef s a -> Expr a
readTRefLive (TRef rid) =
  liftRawExpr (EReadSTRef (mkIRDigest "LiveTRef" [BS8.pack (show rid)] []) rid)

-- | Live read-only 'Tab' view over a mutable 'MTab' inside 'TensorST'.
liveMTab :: forall a s i. (TensorScalar a) => MTab s i a -> Tab i (Expr a)
liveMTab (MTab tid sh) =
  Tab
    sh
    ( \ix ->
        liftRawExpr
          ( EReadMTab
              (mkIRDigest "LiveMTab" [BS8.pack (show tid), sixDigest sh] [ixExprDigest ix])
              tid
              sh
              ix
          )
    )

-- | Grouped 3-vector of scalar 'TRef's for compact 3D vector state in 'TensorST'.
data V3Ref s = V3Ref
  { v3RefX :: !(TRef s Double),
    v3RefY :: !(TRef s Double),
    v3RefZ :: !(TRef s Double)
  }

newV3Ref :: V3 (Expr Double) -> TensorST s (V3Ref s)
newV3Ref (V3 x y z) = V3Ref <$> newTRef x <*> newTRef y <*> newTRef z

readV3Ref :: V3Ref s -> TensorST s (V3 (Expr Double))
readV3Ref (V3Ref rx ry rz) = V3 <$> readTRef rx <*> readTRef ry <*> readTRef rz

readV3RefLive :: V3Ref s -> V3 (Expr Double)
readV3RefLive (V3Ref rx ry rz) = V3 (readTRefLive rx) (readTRefLive ry) (readTRefLive rz)

writeV3Ref :: V3Ref s -> V3 (Expr Double) -> TensorST s ()
writeV3Ref (V3Ref rx ry rz) (V3 x y z) = do
  writeTRef rx x
  writeTRef ry y
  writeTRef rz z

modifyV3Ref :: V3Ref s -> (V3 (Expr Double) -> V3 (Expr Double)) -> TensorST s ()
modifyV3Ref r f = readV3Ref r >>= writeV3Ref r . f

--------------------------------------------------------------------------------
-- 4. Multi-Step Functional State Iterators (BackendC / BackendIO / BackendCUDA)
--------------------------------------------------------------------------------

iterateJanus ::
  forall ctx st diag m e.
  (IxSet ctx, IxSet st, IxSet diag, CmdParWorker m e) =>
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr Double) -> Tab st (Expr Double) -> Tab ('IxSum st diag) (Expr Double)) ->
  e Int64 ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  e (Ptr Double) ->
  m ()
iterateJanus dEnv stepFn nSteps ctxPtr initPtr finalPtr diagsPtr =
  withJanusType @Double @e $
    withJanusType @Int64 @e $ do
      let stSize = sixEvalSize dEnv (six @st)
          diagSize = sixEvalSize dEnv (six @diag)
          stI64 = fromIntegral stSize :: Int64
          diagI64 = fromIntegral diagSize :: Int64
          stE = fromIntegral stI64 :: e Int64
          diagE = fromIntegral diagI64 :: e Int64
          doubleBytes = sizeOf (Proxy @Double)
          stBytes = fromIntegral (max 1 stSize) * doubleBytes
          outBytes = fromIntegral (max 1 (stSize + diagSize)) * doubleBytes
          simdAlign = 64 :: e Int64
          !stepFused =
            fuseNode defaultFuseConfig $
              buildNode $
                materialize $
                  stepFn
                    (inputTab @'IxUnit @Int64 "__iter_t" ! ixConst 0)
                    (inputTab @ctx @Double "__iter_ctx")
                    (inputTab @st @Double "__iter_st")
          stepCfg = defaultCompileConfig {ccFuseConfig = FuseConfig False False False, ccUseParallel = False}
      curVoid <- alignedMalloc stBytes simdAlign
      outVoid <- alignedMalloc outBytes simdAlign
      let curPtr = fromVoidPtr curVoid :: e (Ptr Double)
          outPtr = fromVoidPtr outVoid :: e (Ptr Double)
          ctxView = mkTensorView (six @ctx) ctxPtr
          curView = mkTensorView (six @st) curPtr
          outView = mkTensorView (six @('IxSum st diag)) outPtr
          baseInputs =
            bindInputView "__iter_ctx" ctxView $
              bindInputView "__iter_st" curView emptyInputs
      rangeM 0 stE $ \k -> peekElemOff initPtr k >>= \v -> pokeElemOff curPtr v k
      rangeM 0 nSteps $ \t -> do
        tRef <- newRef t
        withRefPtr tRef $ \tPtr ->
          let fullIn = bindInputView "__iter_t" (mkTensorView (six @'IxUnit) tPtr) baseInputs
           in lowerNodeCPU stepCfg dEnv fullIn stepFused outView
        rangeM 0 stE $ \k -> peekElemOff outPtr k >>= \v -> pokeElemOff curPtr v k
        let rowBase = t * diagE
        rangeM 0 diagE $ \k -> peekElemOff outPtr (stE + k) >>= \v -> pokeElemOff diagsPtr v (rowBase + k)
      rangeM 0 stE $ \k -> peekElemOff curPtr k >>= \v -> pokeElemOff finalPtr v k
      free curVoid
      free outVoid

-- | Iterate a purely functional step function
-- @stepFn :: Expr Int64 -> Tab ctx (Expr Double) -> Tab st (Expr Double) -> Tab ('IxSum st diag) (Expr Double)@
-- for @nSteps@ iterations, collecting per-step diagnostics @diag@ into a flat
-- @[nSteps, size(diag)]@ vector and returning @(finalState, allDiags)@.
--
-- On @BackendC@, the entire loop compiles into a single cached C shared library
-- via 'withJanusC'. On @BackendIO@, the fused IR is reused across all steps.
runIterateWithCtx ::
  forall ctx st diag.
  (IxSet ctx, IxSet st, IxSet diag) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  Int ->
  (Expr Int64 -> Tab ctx (Expr Double) -> Tab st (Expr Double) -> Tab ('IxSum st diag) (Expr Double)) ->
  VS.Vector Double ->
  VS.Vector Double ->
  IO (VS.Vector Double, VS.Vector Double)
runIterateWithCtx opts bCfg dEnv nSteps stepFn ctxVec initVec
  | nSteps <= 0 = pure (initVec, VS.empty)
  | otherwise = do
      let stSize = sixEvalSize dEnv (six @st)
          diagSize = sixEvalSize dEnv (six @diag)
          nStepsI = fromIntegral nSteps :: Int64
      mFinal <- VSM.new stSize
      mDiags <- VSM.new (nSteps * diagSize)
      VS.unsafeWith ctxVec $ \pCtx ->
        VS.unsafeWith initVec $ \pInit ->
          VSM.unsafeWith mFinal $ \pFinal ->
            VSM.unsafeWith mDiags $ \pDiags ->
              case optBackend opts of
                BackendC ->
                  let cLoop ::
                        JanusCCSE Int64 ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCMCSE ()
                      cLoop = iterateJanus @ctx @st @diag dEnv stepFn
                   in withJanusC @PortableC bCfg cLoop (\fn -> fn nStepsI pCtx pInit pFinal pDiags)
                BackendIO ->
                  iterateJanus @ctx @st @diag
                    dEnv
                    stepFn
                    (Identity nStepsI)
                    (Identity pCtx)
                    (Identity pInit)
                    (Identity pFinal)
                    (Identity pDiags)
                BackendCUDA -> do
                  let loop t cur
                        | t >= nSteps =
                            forM_ [0 .. stSize - 1] $ \k -> VSM.write mFinal k (cur VS.! k)
                        | otherwise = do
                            out <-
                              runTensorCUDAIO
                                defaultCUDACompileConfig
                                dEnv
                                stepFn
                                (fromIntegral t :: Int64)
                                ctxVec
                                cur
                            let nextSt = VS.slice 0 stSize out
                                base = t * diagSize
                            forM_ [0 .. diagSize - 1] $ \k -> VSM.write mDiags (base + k) (out VS.! (stSize + k))
                            loop (t + 1) nextSt
                  loop 0 initVec
      (,) <$> VS.unsafeFreeze mFinal <*> VS.unsafeFreeze mDiags

-- | Context-free specialization of 'runIterateWithCtx'.
runIterate ::
  forall st diag.
  (IxSet st, IxSet diag) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  Int ->
  (Expr Int64 -> Tab st (Expr Double) -> Tab ('IxSum st diag) (Expr Double)) ->
  VS.Vector Double ->
  IO (VS.Vector Double, VS.Vector Double)
runIterate opts bCfg dEnv nSteps stepFn =
  runIterateWithCtx @'IxUnit opts bCfg dEnv nSteps (\t _ st -> stepFn t st) (VS.singleton 0.0)
