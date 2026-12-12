{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Surface Structure-of-Arrays (SoA) compound tensor packing ('TensorPack',
-- 'TensorHomPack') and ergonomic multi-state functional loop combinators
-- ('foldTabIx', 'iterateTab', 'whileTab', 'scanTabIx', 'whileScalar',
-- 'foldScalarIx', 'iterateStepPtrs') compiled over the existing 'TensorST'
-- and 'Janus.Tensor.Compile' IR.
--
-- * 'TensorPack' supports arbitrary **heterogeneous** compound states inside
--   'TensorST' (mixing scalars @Expr Double@, @Expr Int64@, @Expr Bool@,
--   tables @Tab i (Expr a)@, @V2@/@V3@/@V4@, and tuples) with atomic
--   simultaneous staging ('stagePackMut' / 'writePackMut') so swaps like
--   @(x, y) -> (y, x)@ and stencil updates never alias in-place.
-- * 'TensorHomPack' packs homogeneous-element compound values into a single
--   flat 'Tab' over a coproduct index set ('IxSum'), enabling pure
--   multi-output 'runTensorSTPack', 'foldTabIx', 'whileTab', and 'scanTabIx'
--   with a single fused kernel and zero redundant recomputation.
module Janus.Tensor.Pack
  ( -- * Heterogeneous Compound Mutable State (`TensorPack`)
    MTabPair (..),
    STPackScope (..),
    TensorPack (..),
    writePackMut,
    modifyPackMut,

    -- * Homogeneous Flat Packing (`TensorHomPack`)
    TensorHomPack (..),

    -- * Pure Functional Multi-State Loops
    runTensorSTPack,
    foldTabIx,
    foldTabIxWith,
    foldScalarIx,
    iterateTab,
    whileTab,
    whileTabWith,
    whileScalar,
    scanTabIx,
    scanTabIxWith,

    -- * Single-Compile Iterative Step Driver (`compileTensorPtrs`)
    iterateStepPtrs,
    iterateStepPtrsSIMD,
    iterateStepC,
    iterateStepIO,
    iterateStepCUDA,
    iterateStepCUDAIO,
    iterateStepCacheKey,
    iterateStepCacheKeySIMD,
  )
where

import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS8
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Typeable (typeRep)
import Data.Word (Word8)
import qualified Foreign.Marshal.Alloc as FMA
import qualified Foreign.Marshal.Array as FMAr
import Foreign.Ptr (Ptr, castPtr)
import qualified Foreign.Storable as FS
import Janus.Command.Cond (whenM_)
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdMem (..),
    CmdRefPtr (..),
    CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
    ExpSized (..),
    allocaAligned,
  )
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (withJanusType)
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile (buildTensorFn)
import Janus.Tensor.DSL
  ( IxExpr (IxConst, IxInL, IxInR, IxOrd, IxPair, IxUnit),
    forIx,
    ifT,
    ixSizeExpr,
    letTab,
    lit,
    (!),
    (.<),
    (.==),
  )
import Janus.Tensor.IR (Digest (..), Expr, Tab, rawNodeDigest)
import Janus.Tensor.Index (DimEnv, IxFin, IxKind (..), IxSet (..), sixEvalSize)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    PreparedNode,
    bindInputView,
    compileConfigCacheKey,
    emptyInputs,
    evalIterateC,
    lowerPreparedNodeCPU,
    lowerPreparedNodeCPUIO,
    lowerPreparedNodeCPUSIMD,
    prepareNodeCPU,
    preparedScratchBytes,
    splitPreparedNodeInvariant,
  )
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Tensor.Compile.Schedule (ScratchPolicy (ScratchCallerBuf))
import Janus.Tensor.Types (mkTensorView)
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig,
    evalIterateCUDA,
    evalPreparedCUDAIO,
    prepareNodeCUDA,
    preparedCUDAScratchBytes,
    splitPreparedCUDAInvariant,
  )
import Janus.Tensor.ST
  ( MTab,
    STScope (..),
    TRef,
    TensorST,
    TensorSTM,
    forST_,
    freezeMTab,
    liveMTab,
    newMTab,
    newTRef,
    parForST_,
    peekTRef,
    readTRef,
    runTensorST,
    runTensorSTScalar,
    whileSTM,
    writeMTab,
    writeTRef,
  )
import Linear.V2 (V2 (..))
import Linear.V3 (V3 (..))
import Linear.V4 (V4 (..))

scalarZeroExpr :: forall a. (TensorScalar a, Show a) => Expr a
scalarZeroExpr = lit (runIdentity (scalarZeroE (Proxy @a)))

--------------------------------------------------------------------------------
-- 1. Heterogeneous Compound State (`TensorPack`)
--------------------------------------------------------------------------------

-- | Double-buffered mutable table pair @(current, staging)@ inside 'TensorST'
-- so functional updates @newTab = f (liveMTab cur)@ never alias in-place and
-- perform zero allocations inside loops.
data MTabPair s (i :: IxKind) a = MTabPair
  { mtpCurrent :: !(MTab s i a),
    mtpScratch :: !(MTab s i a)
  }

-- | Execution scope allowed to allocate and copy compound 'TensorPack' state:
--
-- * 'STCollective' ('TensorST') copies mutable tables in grid-parallel via
--   'parForST_'.
-- * 'STScalarLocal' ('TensorScalarST') copies element-local mutable tables
--   sequentially via 'forST_', preserving the invariant that 'ERunSTScalar'
--   never contains collective 'STParFor' nodes.
class STPackScope (scope :: STScope) where
  packNewMTab ::
    forall i a s.
    (IxSet i, TensorScalar a) =>
    Tab i (Expr a) ->
    TensorSTM scope s (MTab s i a)
  packCopyMTab ::
    forall i a s.
    (IxSet i, TensorScalar a) =>
    MTab s i a ->
    Tab i (Expr a) ->
    TensorSTM scope s ()

instance STPackScope 'STCollective where
  packNewMTab = newMTab
  packCopyMTab (dst :: MTab s i a) src = parForST_ @i $ \ix -> writeMTab dst ix (src ! ix)

instance STPackScope 'STScalarLocal where
  packNewMTab = newMTab
  packCopyMTab (dst :: MTab s i a) src = forST_ @i $ \ix -> writeMTab dst ix (src ! ix)

-- | Compound tensor values (scalars, tables, small vectors, tuples) that can
-- be allocated and updated atomically inside 'TensorST' or 'TensorScalarST'.
class TensorPack (p :: K.Type) where
  data PackMut (s :: K.Type) p :: K.Type

  -- | Allocate mutable state initialized to @p@ (any 'Tab' leaves must be
  -- closed/external to the enclosing 'TensorST' block).
  newPackMut :: (STPackScope scope) => p -> TensorSTM scope s (PackMut s p)

  -- | Pure live view over the current mutable state (zero-copy; ideal for
  -- 'whileSTM' predicates and loop bodies).
  peekPackMut :: PackMut s p -> p

  -- | Snapshot read of the current mutable state (for scalars, emits a
  -- 'readTRef'; for tables, returns the live view).
  readPackMut :: (STPackScope scope) => PackMut s p -> TensorSTM scope s p

  -- | Stage an update @newVal@ into scratch storage and return the commit
  -- action that writes the staged values into the live slots. Composing
  -- 'stagePackMut' across product fields guarantees atomic simultaneous
  -- updates (e.g., @(x, y) -> (y, x)@ and cross-index stencils).
  stagePackMut ::
    (STPackScope scope) =>
    PackMut s p ->
    p ->
    TensorSTM scope s (TensorSTM scope s ())

-- | Atomically overwrite a compound mutable handle with a new value.
writePackMut :: (STPackScope scope, TensorPack p) => PackMut s p -> p -> TensorSTM scope s ()
writePackMut m v = stagePackMut m v >>= id

-- | Atomically apply a pure functional step @p -> p@ to a mutable handle.
modifyPackMut :: (STPackScope scope, TensorPack p) => PackMut s p -> (p -> p) -> TensorSTM scope s ()
modifyPackMut m f = writePackMut m (f (peekPackMut m))

instance (TensorScalar a) => TensorPack (Expr a) where
  newtype PackMut s (Expr a) = PMExpr (TRef s a)
  newPackMut v = PMExpr <$> newTRef v
  peekPackMut (PMExpr r) = peekTRef r
  readPackMut (PMExpr r) = readTRef r
  stagePackMut (PMExpr r) v = do
    tmp <- newTRef v
    pure (readTRef tmp >>= writeTRef r)

instance (IxSet i, TensorScalar a) => TensorPack (Tab i (Expr a)) where
  newtype PackMut s (Tab i (Expr a)) = PMTab (MTabPair s i a)
  newPackMut initTab = do
    cur <- packNewMTab initTab
    tmp <- packNewMTab initTab
    pure (PMTab (MTabPair cur tmp))
  peekPackMut (PMTab (MTabPair cur _)) = liveMTab cur
  readPackMut (PMTab (MTabPair cur _)) = pure (liveMTab cur)
  stagePackMut (PMTab (MTabPair cur tmp)) newTab = do
    packCopyMTab tmp newTab
    pure (packCopyMTab cur (liveMTab tmp))

instance (TensorPack p) => TensorPack (V2 p) where
  newtype PackMut s (V2 p) = PMV2 (V2 (PackMut s p))
  newPackMut (V2 a b) = PMV2 <$> (V2 <$> newPackMut a <*> newPackMut b)
  peekPackMut (PMV2 (V2 a b)) = V2 (peekPackMut a) (peekPackMut b)
  readPackMut (PMV2 (V2 a b)) = V2 <$> readPackMut a <*> readPackMut b
  stagePackMut (PMV2 (V2 ma mb)) (V2 va vb) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    pure (ca >> cb)

instance (TensorPack p) => TensorPack (V3 p) where
  newtype PackMut s (V3 p) = PMV3 (V3 (PackMut s p))
  newPackMut (V3 a b c) = PMV3 <$> (V3 <$> newPackMut a <*> newPackMut b <*> newPackMut c)
  peekPackMut (PMV3 (V3 a b c)) = V3 (peekPackMut a) (peekPackMut b) (peekPackMut c)
  readPackMut (PMV3 (V3 a b c)) = V3 <$> readPackMut a <*> readPackMut b <*> readPackMut c
  stagePackMut (PMV3 (V3 ma mb mc)) (V3 va vb vc) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    cc <- stagePackMut mc vc
    pure (ca >> cb >> cc)

instance (TensorPack p) => TensorPack (V4 p) where
  newtype PackMut s (V4 p) = PMV4 (V4 (PackMut s p))
  newPackMut (V4 a b c d) = PMV4 <$> (V4 <$> newPackMut a <*> newPackMut b <*> newPackMut c <*> newPackMut d)
  peekPackMut (PMV4 (V4 a b c d)) = V4 (peekPackMut a) (peekPackMut b) (peekPackMut c) (peekPackMut d)
  readPackMut (PMV4 (V4 a b c d)) = V4 <$> readPackMut a <*> readPackMut b <*> readPackMut c <*> readPackMut d
  stagePackMut (PMV4 (V4 ma mb mc md)) (V4 va vb vc vd) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    cc <- stagePackMut mc vc
    cd <- stagePackMut md vd
    pure (ca >> cb >> cc >> cd)

instance (TensorPack p1, TensorPack p2) => TensorPack (p1, p2) where
  data PackMut s (p1, p2) = PM2 !(PackMut s p1) !(PackMut s p2)
  newPackMut (a, b) = PM2 <$> newPackMut a <*> newPackMut b
  peekPackMut (PM2 a b) = (peekPackMut a, peekPackMut b)
  readPackMut (PM2 a b) = (,) <$> readPackMut a <*> readPackMut b
  stagePackMut (PM2 ma mb) (va, vb) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    pure (ca >> cb)

instance (TensorPack p1, TensorPack p2, TensorPack p3) => TensorPack (p1, p2, p3) where
  data PackMut s (p1, p2, p3) = PM3 !(PackMut s p1) !(PackMut s p2) !(PackMut s p3)
  newPackMut (a, b, c) = PM3 <$> newPackMut a <*> newPackMut b <*> newPackMut c
  peekPackMut (PM3 a b c) = (peekPackMut a, peekPackMut b, peekPackMut c)
  readPackMut (PM3 a b c) = (,,) <$> readPackMut a <*> readPackMut b <*> readPackMut c
  stagePackMut (PM3 ma mb mc) (va, vb, vc) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    cc <- stagePackMut mc vc
    pure (ca >> cb >> cc)

instance (TensorPack p1, TensorPack p2, TensorPack p3, TensorPack p4) => TensorPack (p1, p2, p3, p4) where
  data PackMut s (p1, p2, p3, p4) = PM4 !(PackMut s p1) !(PackMut s p2) !(PackMut s p3) !(PackMut s p4)
  newPackMut (a, b, c, d) = PM4 <$> newPackMut a <*> newPackMut b <*> newPackMut c <*> newPackMut d
  peekPackMut (PM4 a b c d) = (peekPackMut a, peekPackMut b, peekPackMut c, peekPackMut d)
  readPackMut (PM4 a b c d) = (,,,) <$> readPackMut a <*> readPackMut b <*> readPackMut c <*> readPackMut d
  stagePackMut (PM4 ma mb mc md) (va, vb, vc, vd) = do
    ca <- stagePackMut ma va
    cb <- stagePackMut mb vb
    cc <- stagePackMut mc vc
    cd <- stagePackMut md vd
    pure (ca >> cb >> cc >> cd)

--------------------------------------------------------------------------------
-- 2. Homogeneous Flat Packing (`TensorHomPack`)
--------------------------------------------------------------------------------

-- | Compound tensor values whose leaves all share scalar element type @a@,
-- packable into a single flat @Tab (PackIx a p) (Expr a)@ using coproduct
-- index sets ('IxSum').
class (TensorScalar a, Show a, IxSet (PackIx a p)) => TensorHomPack a (p :: K.Type) where
  type PackIx a p :: IxKind
  packTab :: p -> Tab (PackIx a p) (Expr a)
  unpackTab :: Tab (PackIx a p) (Expr a) -> p

instance (TensorScalar a, Show a) => TensorHomPack a (Expr a) where
  type PackIx a (Expr a) = IxUnit
  packTab x = forIx @IxUnit (const x)
  unpackTab t = t ! IxUnit

instance (IxSet i, TensorScalar a, Show a) => TensorHomPack a (Tab i (Expr a)) where
  type PackIx a (Tab i (Expr a)) = i
  packTab = id
  unpackTab = id

instance (TensorScalar a, Show a) => TensorHomPack a (V2 (Expr a)) where
  type PackIx a (V2 (Expr a)) = IxFin 2
  packTab (V2 x y) = forIx @(IxFin 2) (\(IxOrd o) -> ifT (o .== 0) x y)
  unpackTab t =
    let s = letTab t
     in V2 (s ! IxConst 0) (s ! IxConst 1)

instance (TensorScalar a, Show a) => TensorHomPack a (V3 (Expr a)) where
  type PackIx a (V3 (Expr a)) = IxFin 3
  packTab (V3 x y z) =
    forIx @(IxFin 3) (\(IxOrd o) -> ifT (o .== 0) x (ifT (o .== 1) y z))
  unpackTab t =
    let s = letTab t
     in V3 (s ! IxConst 0) (s ! IxConst 1) (s ! IxConst 2)

instance (TensorScalar a, Show a) => TensorHomPack a (V4 (Expr a)) where
  type PackIx a (V4 (Expr a)) = IxFin 4
  packTab (V4 x y z w) =
    forIx @(IxFin 4) $ \(IxOrd o) ->
      ifT (o .< 2) (ifT (o .== 0) x y) (ifT (o .== 2) z w)
  unpackTab t =
    let s = letTab t
     in V4 (s ! IxConst 0) (s ! IxConst 1) (s ! IxConst 2) (s ! IxConst 3)

instance (TensorHomPack a p1, TensorHomPack a p2) => TensorHomPack a (p1, p2) where
  type PackIx a (p1, p2) = IxSum (PackIx a p1) (PackIx a p2)
  packTab (v1, v2) =
    let t1 = packTab @a @p1 v1
        t2 = packTab @a @p2 v2
        n1 = ixSizeExpr (six @(PackIx a p1))
     in forIx @(IxSum (PackIx a p1) (PackIx a p2)) $ \(IxOrd o) ->
          ifT (o .< n1) (t1 ! IxOrd o) (t2 ! IxOrd (o - n1))
  unpackTab t =
    let s = letTab t
     in ( unpackTab @a @p1 (forIx (\i -> s ! IxInL i)),
          unpackTab @a @p2 (forIx (\j -> s ! IxInR j))
        )

instance
  (TensorHomPack a p1, TensorHomPack a p2, TensorHomPack a p3) =>
  TensorHomPack a (p1, p2, p3)
  where
  type PackIx a (p1, p2, p3) = IxSum (PackIx a p1) (IxSum (PackIx a p2) (PackIx a p3))
  packTab (v1, v2, v3) = packTab @a @(p1, (p2, p3)) (v1, (v2, v3))
  unpackTab t =
    let (v1, (v2, v3)) = unpackTab @a @(p1, (p2, p3)) t
     in (v1, v2, v3)

instance
  (TensorHomPack a p1, TensorHomPack a p2, TensorHomPack a p3, TensorHomPack a p4) =>
  TensorHomPack a (p1, p2, p3, p4)
  where
  type
    PackIx a (p1, p2, p3, p4) =
      IxSum (IxSum (PackIx a p1) (PackIx a p2)) (IxSum (PackIx a p3) (PackIx a p4))
  packTab (v1, v2, v3, v4) = packTab @a @((p1, p2), (p3, p4)) ((v1, v2), (v3, v4))
  unpackTab t =
    let ((v1, v2), (v3, v4)) = unpackTab @a @((p1, p2), (p3, p4)) t
     in (v1, v2, v3, v4)

--------------------------------------------------------------------------------
-- 3. Pure Functional Multi-State Loops
--------------------------------------------------------------------------------

-- | Run a 'TensorST' block returning any homogeneous compound value @r@
-- (scalars, vectors, tables, or nested tuples), compiled as a single shared
-- 'NRunST' kernel.
runTensorSTPack ::
  forall a r.
  (TensorHomPack a r) =>
  (forall s. TensorST s r) ->
  r
runTensorSTPack action =
  unpackTab @a @r $
    letTab $
      runTensorST $ do
        res <- action
        out <- newMTab (forIx @(PackIx a r) (const (scalarZeroExpr @a)))
        let packed = packTab @a @r res
        parForST_ @(PackIx a r) $ \ix -> writeMTab out ix (packed ! ix)
        freezeMTab out

-- | Indexed sequential fold over @n@ with an arbitrary (possibly heterogeneous)
-- loop state @p@ and a homogeneous packed result @r@.
foldTabIxWith ::
  forall n a p r.
  (IxSet n, TensorPack p, TensorHomPack a r) =>
  p ->
  (IxExpr n -> p -> p) ->
  (p -> r) ->
  r
foldTabIxWith initSt step extract =
  runTensorSTPack @a @r $ do
    m <- newPackMut initSt
    forST_ @n $ \ix -> writePackMut m (step ix (peekPackMut m))
    pure (extract (peekPackMut m))

-- | Indexed sequential fold over @n@ returning the final compound state @p@.
foldTabIx ::
  forall n a p.
  (IxSet n, TensorPack p, TensorHomPack a p) =>
  p ->
  (IxExpr n -> p -> p) ->
  p
foldTabIx initSt step = foldTabIxWith @n @a @p @p initSt step id

-- | Alias for 'foldTabIx' when iterating a stateful step for @|n|@ iterations.
iterateTab ::
  forall n a p.
  (IxSet n, TensorPack p, TensorHomPack a p) =>
  p ->
  (IxExpr n -> p -> p) ->
  p
iterateTab = foldTabIx @n @a @p

-- | Indexed sequential fold over @n@ with heterogeneous state @p@ returning a
-- single scalar @Expr a@. Compiles via 'runTensorSTScalar' so it can be nested
-- directly inside parallel 'forIx' comprehensions!
foldScalarIx ::
  forall n a p.
  (IxSet n, TensorScalar a, TensorPack p) =>
  p ->
  (IxExpr n -> p -> p) ->
  (p -> Expr a) ->
  Expr a
foldScalarIx initSt step extract =
  runTensorSTScalar @a $ do
    m <- newPackMut initSt
    forST_ @n $ \ix -> writePackMut m (step ix (peekPackMut m))
    pure (extract (peekPackMut m))

-- | Pure functional @while@ loop with heterogeneous state @p@ and homogeneous
-- compound result @r@.
whileTabWith ::
  forall a p r.
  (TensorPack p, TensorHomPack a r) =>
  p ->
  (p -> Expr Bool) ->
  (p -> p) ->
  (p -> r) ->
  r
whileTabWith initSt cond step extract =
  runTensorSTPack @a @r $ do
    m <- newPackMut initSt
    whileSTM (pure (cond (peekPackMut m))) $
      writePackMut m (step (peekPackMut m))
    pure (extract (peekPackMut m))

-- | Pure functional @while@ loop over a homogeneous compound state @p@.
whileTab ::
  forall a p.
  (TensorPack p, TensorHomPack a p) =>
  (p -> Expr Bool) ->
  (p -> p) ->
  p ->
  p
whileTab cond step initSt = whileTabWith @a @p @p initSt cond step id

-- | Pure functional @while@ loop with heterogeneous state @p@ returning a
-- single scalar @Expr a@. Compiles via 'runTensorSTScalar' so it can be nested
-- inside parallel 'forIx' comprehensions (e.g., per-pixel Mandelbrot escape or
-- rejection sampling)!
whileScalar ::
  forall a p.
  (TensorScalar a, TensorPack p) =>
  p ->
  (p -> Expr Bool) ->
  (p -> p) ->
  (p -> Expr a) ->
  Expr a
whileScalar initSt cond step extract =
  runTensorSTScalar @a $ do
    m <- newPackMut initSt
    whileSTM (pure (cond (peekPackMut m))) $
      writePackMut m (step (peekPackMut m))
    pure (extract (peekPackMut m))

-- | Indexed sequential scan over @n@ with heterogeneous state @p@, recording a
-- per-step output @r@ into a flat @Tab ('IxProd n (PackIx a r)) (Expr a)@.
scanTabIxWith ::
  forall n a p r.
  (IxSet n, TensorPack p, TensorHomPack a r) =>
  p ->
  (IxExpr n -> p -> (p, r)) ->
  Tab (IxProd n (PackIx a r)) (Expr a)
scanTabIxWith initSt step =
  runTensorST $ do
    m <- newPackMut initSt
    hist <- newMTab (forIx @(IxProd n (PackIx a r)) (const (scalarZeroExpr @a)))
    forST_ @n $ \ix -> do
      let (nextSt, emitVal) = step ix (peekPackMut m)
          packed = packTab @a @r emitVal
      commit <- stagePackMut m nextSt
      parForST_ @(PackIx a r) $ \k -> writeMTab hist (IxPair ix k) (packed ! k)
      commit
    freezeMTab hist

-- | Indexed sequential scan over @n@ recording the updated state @p@ after
-- each step into @Tab ('IxProd n (PackIx a p)) (Expr a)@.
scanTabIx ::
  forall n a p.
  (IxSet n, TensorPack p, TensorHomPack a p) =>
  p ->
  (IxExpr n -> p -> p) ->
  Tab (IxProd n (PackIx a p)) (Expr a)
scanTabIx initSt step =
  runTensorST $ do
    m <- newPackMut initSt
    hist <- newMTab (forIx @(IxProd n (PackIx a p)) (const (scalarZeroExpr @a)))
    forST_ @n $ \ix -> do
      writePackMut m (step ix (peekPackMut m))
      let packed = packTab @a @p (peekPackMut m)
      parForST_ @(PackIx a p) $ \k -> writeMTab hist (IxPair ix k) (packed ! k)
    freezeMTab hist

--------------------------------------------------------------------------------
-- 4. Single-Compile Iterative Step Driver (`compileTensorPtrs`)
--------------------------------------------------------------------------------

-- | Compile a purely functional iterative step
-- @stepFn :: Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab ('IxSum st diag) (Expr a)@
-- ONCE via 'compileTensorPtrs' (hoisting IR building, fusion, and scheduling
-- outside the loop) and run it for @nSteps@ iterations inside any
-- 'CmdParWorker' monad ('IO', 'JanusCMCSE', 'LinuxX86_64CMCSE',
-- 'ParallelDejaFuM').
--
-- Ideal for steps that invoke automatic differentiation ('valueAndGrad',
-- 'grad'), contractions, or parallel reductions that cannot be nested inside
-- 'TensorST'.
iterateStepVariantInputs :: Set.Set Text.Text
iterateStepVariantInputs = Set.fromList ["__arg_0", "__arg_2"]

iterateStepPtrsWith ::
  forall ctx st diag a m e.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  ( CompileConfig ->
    DimEnv ->
    PreparedNode (IxSum st diag) a ->
    e (Ptr Word8) ->
    e (Ptr Int64) ->
    e (Ptr a) ->
    e (Ptr a) ->
    e (Ptr a) ->
    m ()
  ) ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
iterateStepPtrsWith cfg dEnv runPrepared stepFn nSteps ctxPtr initPtr finalPtr diagsPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let cfg' = cfg {ccScratchPolicy = ScratchCallerBuf}
          !rawNode = buildTensorFn stepFn
          !prep0 = prepareNodeCPU cfg' dEnv rawNode
          !(mPrePrep, loopPrep) = case splitPreparedNodeInvariant iterateStepVariantInputs prep0 of
            Just (preP, lpP) -> (Just preP, lpP)
            Nothing -> (Nothing, prep0)
          !scratchBytes = preparedScratchBytes loopPrep
          stSize = sixEvalSize dEnv (six @st)
          diagSize = sixEvalSize dEnv (six @diag)
          stE = fromIntegral (fromIntegral stSize :: Int64) :: e Int64
          diagE = fromIntegral (fromIntegral diagSize :: Int64) :: e Int64
          elemBytes = sizeOf (Proxy @a)
          bufBytes = fromIntegral (max 1 (stSize + diagSize)) * elemBytes
          simdAlign = 64 :: e Int64
          withStepScratch :: (e (Ptr Word8) -> m ()) -> m ()
          withStepScratch k
            | scratchBytes <= 0 = k nullPtr
            | scratchBytes <= 65536 = withStackBytes scratchBytes k
            | otherwise = do
                raw <- alignedMalloc (fromIntegral scratchBytes) simdAlign
                k (fromVoidPtr raw)
                free raw
      bufAVoid <- alignedMalloc bufBytes simdAlign
      bufBVoid <- alignedMalloc bufBytes simdAlign
      let bufAPtr = fromVoidPtr bufAVoid :: e (Ptr a)
          bufBPtr = fromVoidPtr bufBVoid :: e (Ptr a)
      rangeM 0 stE $ \k -> peekElemOff initPtr k >>= \v -> pokeElemOff bufAPtr v k
      curRef <- newRef bufAPtr
      nxtRef <- newRef bufBPtr
      withStepScratch $ \scratchPtr -> do
        case mPrePrep of
          Just prePrep ->
            whenM_ (nSteps `gt` 0) $
              runPrepared cfg' dEnv prePrep scratchPtr nullPtr ctxPtr bufAPtr bufBPtr
          Nothing -> pure ()
        rangeM 0 nSteps $ \t -> do
          curPtr <- readRef curRef
          nxtPtr <- readRef nxtRef
          tRef <- newRef t
          withRefPtr tRef $ \tPtr ->
            runPrepared cfg' dEnv loopPrep scratchPtr tPtr ctxPtr curPtr nxtPtr
          let rowBase = t * diagE
          rangeM 0 diagE $ \k -> peekElemOff nxtPtr (stE + k) >>= \v -> pokeElemOff diagsPtr v (rowBase + k)
          -- O(1) pointer ping-pong swap (eliminates O(stSize) state copy per iteration!)
          writeRef curRef nxtPtr
          writeRef nxtRef curPtr
      finPtr <- readRef curRef
      rangeM 0 stE $ \k -> peekElemOff finPtr k >>= \v -> pokeElemOff finalPtr v k
      free bufAVoid
      free bufBVoid

iterateStepPtrs ::
  forall ctx st diag a m e.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a, CmdParWorker m e) =>
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
iterateStepPtrs cfg dEnv stepFn =
  iterateStepPtrsWith @ctx @st @diag @a cfg dEnv runStep stepFn
  where
    runStep c de prep scratchPtr tPtr ctxPtr curPtr nxtPtr =
      let inMap =
            bindInputView "__arg_2" (mkTensorView (six @st) curPtr)
              $ bindInputView "__arg_1" (mkTensorView (six @ctx) ctxPtr)
              $ bindInputView "__arg_0" (mkTensorView (six @IxUnit) tPtr) emptyInputs
       in lowerPreparedNodeCPU c Nothing de inMap (Just scratchPtr) prep (mkTensorView (six @(IxSum st diag)) nxtPtr)

-- | SIMD-accelerated variant of 'iterateStepPtrs' targeting 'CmdParSIMDWorker'
-- backends ('LinuxX86_64CMCSE', 'IO', 'ParallelDejaFuM'), unlocking AVX2\/AVX-512
-- SIMD vectorization and BLIS register microkernels inside iterative steps.
iterateStepPtrsSIMD ::
  forall ctx st diag a m e.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a, CmdParSIMDWorker m e) =>
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
iterateStepPtrsSIMD cfg dEnv stepFn =
  iterateStepPtrsWith @ctx @st @diag @a cfg dEnv runStep stepFn
  where
    runStep c de prep scratchPtr tPtr ctxPtr curPtr nxtPtr =
      let inMap =
            bindInputView "__arg_2" (mkTensorView (six @st) curPtr)
              $ bindInputView "__arg_1" (mkTensorView (six @ctx) ctxPtr)
              $ bindInputView "__arg_0" (mkTensorView (six @IxUnit) tPtr) emptyInputs
       in lowerPreparedNodeCPUSIMD c Nothing de inMap (Just scratchPtr) prep (mkTensorView (six @(IxSum st diag)) nxtPtr)

-- | Compile and run @nSteps@ iterations of a purely functional step function
-- inside a SINGLE Argobots CUDA-emulating C grid launch (1 @.c@, 1 @.so@,
-- 1 @janus_abt_launch_grid@ covering all @nSteps@ iterations!).
iterateStepC ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Int64 ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
iterateStepC buildCfg cfg dEnv stepFn nSteps ctxPtr initPtr finalPtr diagsPtr =
  let !stSize = sixEvalSize dEnv (six @st)
      !diagSize = sixEvalSize dEnv (six @diag)
      !rawNode = buildTensorFn stepFn
   in evalIterateC @ctx @st @diag @a
        buildCfg
        cfg
        dEnv
        iterateStepVariantInputs
        ("__arg_0", "__arg_1", "__arg_2")
        stSize
        diagSize
        nSteps
        rawNode
        ctxPtr
        initPtr
        finalPtr
        diagsPtr

-- | Prepare a purely functional iterative step ONCE via 'prepareNodeCPU' and
-- execute @nSteps@ iterations on concrete 'IO' via 'lowerPreparedNodeCPUIO'
-- (unlocking the zero-allocation unboxed fast-path evaluator, outer LICM, and
-- O(1) ping-pong state buffers).
iterateStepIO ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Int64 ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
iterateStepIO cfg dEnv stepFn nSteps ctxPtr initPtr finalPtr diagsPtr = do
  let !stSize = sixEvalSize dEnv (six @st)
      !diagSize = sixEvalSize dEnv (six @diag)
      !bufElems = max 1 (stSize + diagSize)
      !rawNode = buildTensorFn stepFn
      !prep0 = prepareNodeCPU cfg dEnv rawNode
      !(mPrePrep, loopPrep) = case splitPreparedNodeInvariant iterateStepVariantInputs prep0 of
        Just (preP, lpP) -> (Just preP, lpP)
        Nothing -> (Nothing, prep0)
      !nScratch = max 8 (preparedScratchBytes loopPrep)
      !cfgCaller = cfg {ccScratchPolicy = ScratchCallerBuf}
      copyArr :: Ptr a -> Int -> Ptr a -> Int -> Int -> IO ()
      copyArr src srcOff dst dstOff !cnt = go 0
        where
          go !k
            | k >= cnt = pure ()
            | otherwise = do
                v <- FS.peekElemOff src (srcOff + k)
                FS.pokeElemOff dst (dstOff + k) v
                go (k + 1)
  allocaAligned @Word8 nScratch $ \scratchP ->
    allocaAligned @a bufElems $ \bufA ->
      allocaAligned @a bufElems $ \bufB ->
        FMA.alloca @Int64 $ \tBox -> do
          copyArr initPtr 0 bufA 0 stSize
          let baseIn =
                bindInputView "__arg_1" (mkTensorView (six @ctx) (Identity ctxPtr))
                  $ bindInputView "__arg_0" (mkTensorView (six @IxUnit) (Identity tBox)) emptyInputs
          case mPrePrep of
            Just prePrep | nSteps > 0 -> do
              FS.poke tBox 0
              let preIn = bindInputView "__arg_2" (mkTensorView (six @st) (Identity bufA)) baseIn
                  preOut = mkTensorView (six @(IxSum st diag)) (Identity bufB)
              lowerPreparedNodeCPUIO cfgCaller Nothing dEnv preIn (Just (Identity scratchP)) prePrep preOut
            _ -> pure ()
          let loop !t !curPtr !nxtPtr
                | t >= nSteps = copyArr curPtr 0 finalPtr 0 stSize
                | otherwise = do
                    FS.poke tBox t
                    let inMap = bindInputView "__arg_2" (mkTensorView (six @st) (Identity curPtr)) baseIn
                        outView = mkTensorView (six @(IxSum st diag)) (Identity nxtPtr)
                    lowerPreparedNodeCPUIO cfgCaller Nothing dEnv inMap (Just (Identity scratchP)) loopPrep outView
                    let !rowBase = fromIntegral t * diagSize
                    copyArr nxtPtr stSize diagsPtr rowBase diagSize
                    loop (t + 1) nxtPtr curPtr
          loop 0 bufA bufB

-- | Prepare a purely functional iterative step
-- @stepFn :: Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab ('IxSum st diag) (Expr a)@
-- ONCE via 'prepareNodeCUDA' and run @nSteps@ iterations on native CUDA GPU
-- device 0 (hoisting CUDA context setup, kernel compilation\/loading,
-- loop-invariant pre-stages, and device allocations outside the loop).
iterateStepCUDA ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Int64 ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
iterateStepCUDA buildCfg cfg dEnv stepFn nSteps ctxPtr initPtr finalPtr diagsPtr =
  let !ctxSize = sixEvalSize dEnv (six @ctx)
      !stSize = sixEvalSize dEnv (six @st)
      !diagSize = sixEvalSize dEnv (six @diag)
      !rawNode = buildTensorFn stepFn
      !inNames = ["__arg_0", "__arg_1", "__arg_2"]
   in evalIterateCUDA
        buildCfg
        cfg
        dEnv
        iterateStepVariantInputs
        inNames
        ctxSize
        stSize
        diagSize
        nSteps
        rawNode
        ctxPtr
        initPtr
        finalPtr
        diagsPtr

-- | Prepare a purely functional iterative step
-- @stepFn :: Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab ('IxSum st diag) (Expr a)@
-- ONCE via 'prepareNodeCUDA' (hoisting IR building, fusion, Classic\/ILP
-- scheduling, and loop-invariant pre-stages outside the loop) and run @nSteps@
-- iterations on the CPU CUDA simulator ('CUDAIOM') with preallocated scratchpad
-- and O(1) ping-pong state buffers.
iterateStepCUDAIO ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CUDACompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  Int64 ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  Ptr a ->
  IO ()
iterateStepCUDAIO cfg dEnv stepFn nSteps ctxPtr initPtr finalPtr diagsPtr = do
  let !ctxSize = sixEvalSize dEnv (six @ctx)
      !stSize = sixEvalSize dEnv (six @st)
      !diagSize = sixEvalSize dEnv (six @diag)
      !bufElems = max 1 (stSize + diagSize)
      !rawNode = buildTensorFn stepFn
      !prep0 = prepareNodeCUDA cfg dEnv rawNode
      !(mPrePrep, loopPrep) = case splitPreparedCUDAInvariant iterateStepVariantInputs prep0 of
        Just (preP, lpP) -> (Just preP, lpP)
        Nothing -> (Nothing, prep0)
      !nScratch = max 8 (preparedCUDAScratchBytes loopPrep)
      !inNames = ["__arg_0", "__arg_1", "__arg_2"]
      copyArr :: Ptr a -> Int -> Ptr a -> Int -> Int -> IO ()
      copyArr src srcOff dst dstOff !cnt = go 0
        where
          go !k
            | k >= cnt = pure ()
            | otherwise = do
                v <- FS.peekElemOff src (srcOff + k)
                FS.pokeElemOff dst (dstOff + k) v
                go (k + 1)
  allocaAligned @Word8 nScratch $ \scratchP ->
    allocaAligned @a (max 1 ctxSize) $ \ctxAligned ->
      allocaAligned @a bufElems $ \bufA ->
        allocaAligned @a bufElems $ \bufB ->
          allocaAligned @Int64 1 $ \tBox ->
            FMAr.allocaArray 3 $ \inArr ->
              FMAr.allocaArray 1 $ \outArr -> do
                copyArr ctxPtr 0 ctxAligned 0 ctxSize
                copyArr initPtr 0 bufA 0 stSize
                FS.pokeElemOff inArr 0 (castPtr tBox :: Ptr Word8)
                FS.pokeElemOff inArr 1 (castPtr ctxAligned :: Ptr Word8)
                case mPrePrep of
                  Just prePrep | nSteps > 0 -> do
                    FS.poke tBox 0
                    FS.pokeElemOff inArr 2 (castPtr bufA :: Ptr Word8)
                    FS.pokeElemOff outArr 0 (castPtr bufB :: Ptr Word8)
                    evalPreparedCUDAIO prePrep cfg dEnv inNames inArr scratchP outArr
                  _ -> pure ()
                let loop !t !curPtr !nxtPtr
                      | t >= nSteps = copyArr curPtr 0 finalPtr 0 stSize
                      | otherwise = do
                          FS.poke tBox t
                          FS.pokeElemOff inArr 2 (castPtr curPtr :: Ptr Word8)
                          FS.pokeElemOff outArr 0 (castPtr nxtPtr :: Ptr Word8)
                          evalPreparedCUDAIO loopPrep cfg dEnv inNames inArr scratchP outArr
                          let !rowBase = fromIntegral t * diagSize
                          copyArr nxtPtr stSize diagsPtr rowBase diagSize
                          loop (t + 1) nxtPtr curPtr
                loop 0 bufA bufB

iterateStepCacheKeyTagged ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  String ->
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  String
iterateStepCacheKeyTagged tag cfg dEnv stepFn =
  let raw = buildTensorFn stepFn
   in intercalate
        "|"
        [ tag,
          BS8.unpack (B16.encode (getDigest (rawNodeDigest raw))),
          show (six @ctx),
          show (six @st),
          show (six @diag),
          show (typeRep (Proxy @a)),
          show (Map.toAscList dEnv),
          compileConfigCacheKey cfg
        ]

-- | Deterministic pre-optimization semantic cache key for 'iterateStepPtrs',
-- enabling 'Janus.Backend.C.withJanusCCachedByKey' callers to skip redundant
-- HiGHS ILP solving, IR lowering, and C-AST CSE when the step graph and
-- configuration are already cached in memory or on disk.
iterateStepCacheKey ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  String
iterateStepCacheKey = iterateStepCacheKeyTagged @ctx @st @diag @a "iterateStepPtrs-v3"

-- | Semantic cache key for 'iterateStepPtrsSIMD' (distinct from
-- 'iterateStepCacheKey' so SIMD '@LinuxX86_64' artifacts never collide with
-- '@PortableC' artifacts).
iterateStepCacheKeySIMD ::
  forall ctx st diag a.
  (IxSet ctx, IxSet st, IxSet diag, TensorScalar a) =>
  CompileConfig ->
  DimEnv ->
  (Expr Int64 -> Tab ctx (Expr a) -> Tab st (Expr a) -> Tab (IxSum st diag) (Expr a)) ->
  String
iterateStepCacheKeySIMD = iterateStepCacheKeyTagged @ctx @st @diag @a "iterateStepPtrsSIMD-v3"
