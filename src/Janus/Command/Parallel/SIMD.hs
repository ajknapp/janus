{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | SIMD-capable Argobots parallel loop dispatch ('CmdParSIMD') enabling
-- explicit AVX2\/SSE2 vector intrinsics ('ExpSIMD', 'CmdSIMDMem',
-- 'ExpSIMDReduce') inside multi-threaded CPU workers across 'IO',
-- 'ParallelDejaFuM', 'LinuxX86_64CM', and 'CSEM'.
module Janus.Command.Parallel.SIMD
  ( CPUSIMDCaps,
    CmdParSIMD (..),
    CmdParSIMDWorker,
  )
where

import qualified Control.Concurrent.Async as Async
import Control.Monad.IO.Class (liftIO)
import Data.Coerce (coerce)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.Kind as K
import Foreign.Storable (Storable)
import Janus.Backend.C.CUDA.CPUSIMD ()
import Janus.Backend.C.CUDA.Runtime (CUDADejaFuM, CUDAIOM)
import Janus.Backend.C.CUDA.Types (CUDADejaFu, CUDAIO)
import Janus.Backend.C.LinuxX86_64
  ( LinuxX86_64C,
    LinuxX86_64CM,
  )
import Janus.CSE.Instances ()
import Janus.CSE.Types (CSEExp, CSEM, HArgs (..), emitEffectUnit)
import Janus.Command.Cond (whenM_)
import Janus.Command.Parallel
  ( CmdParWorker,
    CmdParallel (..),
    ParallelDejaFu (..),
    ParallelDejaFuM (..),
    emitArgobotsParallelFor,
    janusAbtNumXstreams,
    partitionChunks,
    runParallelDejaFuChunks,
  )
import Janus.Expression.Math (FMA)
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDCmp (..),
    ExpSIMDFloat (..),
    ExpSIMDMask (..),
    ExpSIMDReduce (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.Fix (LocalArgs (..))
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. ParallelDejaFu SIMD Instances (Delegated to Identity / IO)
--------------------------------------------------------------------------------

instance ExpSIMD ParallelDejaFu where
  newtype SIMDVector ParallelDejaFu n a = ParallelDejaFuSIMDVector {getPDFSIMDVector :: SIMDVector Identity n a}
    deriving stock (Eq, Ord, Show)
  newtype SIMDMask ParallelDejaFu n a = ParallelDejaFuSIMDMask {getPDFSIMDMask :: SIMDMask Identity n a}
    deriving stock (Eq, Ord, Show)

deriving newtype instance (SIMDShape n a) => Storable (SIMDVector ParallelDejaFu n a)
deriving newtype instance (SIMDShape n a) => Storable (SIMDMask ParallelDejaFu n a)
deriving newtype instance (SIMDShape n a, Num a) => Num (SIMDVector ParallelDejaFu n a)
deriving newtype instance (SIMDShape n a, Fractional a) => Fractional (SIMDVector ParallelDejaFu n a)
deriving newtype instance (SIMDShape n a, Floating a) => Floating (SIMDVector ParallelDejaFu n a)

instance (SIMDShape n a, Num a) => ExpSIMDVec ParallelDejaFu n a where
  vzero = coerce (vzero @Identity @n @a)
  vsplat = coerce (vsplat @Identity @n @a)
  viota = coerce (viota @Identity @n @a)
  vfromLanes = coerce (vfromLanes @Identity @n @a)
  vextractLane p = coerce (vextractLane @Identity @n @a p)
  vinsertLane p = coerce (vinsertLane @Identity @n @a p)

instance (SIMDShape n a) => ExpSIMDMask ParallelDejaFu n a where
  mfalse = coerce (mfalse @Identity @n @a)
  mtrue = coerce (mtrue @Identity @n @a)
  mand = coerce (mand @Identity @n @a)
  mor = coerce (mor @Identity @n @a)
  mxor = coerce (mxor @Identity @n @a)
  mandnot = coerce (mandnot @Identity @n @a)
  mnot = coerce (mnot @Identity @n @a)
  vselect = coerce (vselect @Identity @n @a)
  mmovemask = coerce (mmovemask @Identity @n @a)
  mpopcount = coerce (mpopcount @Identity @n @a)
  mfirstTrue = coerce (mfirstTrue @Identity @n @a)
  mallOf = coerce (mallOf @Identity @n @a)
  manyOf = coerce (manyOf @Identity @n @a)
  mnoneOf = coerce (mnoneOf @Identity @n @a)

instance (SIMDShape n a) => ExpSIMDCmp ParallelDejaFu n a where
  veq = coerce (veq @Identity @n @a)
  vne = coerce (vne @Identity @n @a)
  vlt = coerce (vlt @Identity @n @a)
  vle = coerce (vle @Identity @n @a)
  vgt = coerce (vgt @Identity @n @a)
  vge = coerce (vge @Identity @n @a)

instance (SIMDShape n a, Num a) => ExpSIMDArith ParallelDejaFu n a where
  vadd = coerce (vadd @Identity @n @a)
  vsub = coerce (vsub @Identity @n @a)
  vmul = coerce (vmul @Identity @n @a)
  vneg = coerce (vneg @Identity @n @a)
  vabs = coerce (vabs @Identity @n @a)
  vmin = coerce (vmin @Identity @n @a)
  vmax = coerce (vmax @Identity @n @a)

instance (SIMDShape n a, Floating a, FMA a) => ExpSIMDFloat ParallelDejaFu n a where
  vdiv = coerce (vdiv @Identity @n @a)
  vsqrt = coerce (vsqrt @Identity @n @a)
  vrsqrtApprox = coerce (vrsqrtApprox @Identity @n @a)
  vrcpApprox = coerce (vrcpApprox @Identity @n @a)
  vfma = coerce (vfma @Identity @n @a)
  vfms = coerce (vfms @Identity @n @a)
  vfnma = coerce (vfnma @Identity @n @a)
  vfnms = coerce (vfnms @Identity @n @a)
  vmulAdd = coerce (vmulAdd @Identity @n @a)
  vfloor = coerce (vfloor @Identity @n @a)
  vceil = coerce (vceil @Identity @n @a)
  vtrunc = coerce (vtrunc @Identity @n @a)
  vroundNearest = coerce (vroundNearest @Identity @n @a)

instance (SIMDShape n a, Num a) => ExpSIMDReduce ParallelDejaFu n a where
  vreduceAdd = coerce (vreduceAdd @Identity @n @a)
  vreduceMin = coerce (vreduceMin @Identity @n @a)
  vreduceMax = coerce (vreduceMax @Identity @n @a)
  vreduceAnd = coerce (vreduceAnd @Identity @n @a)
  vreduceOr = coerce (vreduceOr @Identity @n @a)
  vreduceXor = coerce (vreduceXor @Identity @n @a)

instance (SIMDShape n a) => CmdSIMDMem ParallelDejaFuM ParallelDejaFu n a where
  vload (ParallelDejaFu p) =
    liftIO (coerce <$> vload @IO @Identity @n @a (Identity p))
  vloadAligned (ParallelDejaFu p) =
    liftIO (coerce <$> vloadAligned @IO @Identity @n @a (Identity p))
  vstore (ParallelDejaFu p) v =
    liftIO (vstore @IO @Identity @n @a (Identity p) (coerce v))
  vstoreAligned (ParallelDejaFu p) v =
    liftIO (vstoreAligned @IO @Identity @n @a (Identity p) (coerce v))
  vloadMasked m fb (ParallelDejaFu p) =
    liftIO (coerce <$> vloadMasked @IO @Identity @n @a (coerce m) (coerce fb) (Identity p))
  vstoreMasked m (ParallelDejaFu p) v =
    liftIO (vstoreMasked @IO @Identity @n @a (coerce m) (Identity p) (coerce v))
  vgather (ParallelDejaFu p) idxs =
    liftIO (coerce <$> vgather @IO @Identity @n @a (Identity p) (coerce idxs))
  vgatherMasked m fb (ParallelDejaFu p) idxs =
    liftIO (coerce <$> vgatherMasked @IO @Identity @n @a (coerce m) (coerce fb) (Identity p) (coerce idxs))

--------------------------------------------------------------------------------
-- 2. SIMD-Capable Parallel Worker Bundle (`CmdParSIMD`)
--------------------------------------------------------------------------------

-- | Full x86-64 SSE2\/AVX2\/AVX-512 floating-point SIMD capability bundle
-- (128-bit, 256-bit, and 512-bit 'Float' and 'Double' registers, FMA, masked
-- loads\/stores, and horizontal shuffle-tree reductions).
type CPUSIMDCaps m e =
  ( CmdParWorker m e,
    ExpSIMD e,
    JanusTyped e (SIMDVector e 4 Float),
    JanusTyped e (SIMDVector e 8 Float),
    JanusTyped e (SIMDVector e 16 Float),
    JanusTyped e (SIMDVector e 2 Double),
    JanusTyped e (SIMDVector e 4 Double),
    JanusTyped e (SIMDVector e 8 Double),
    ExpSIMDVec e 4 Float,
    ExpSIMDVec e 8 Float,
    ExpSIMDVec e 16 Float,
    ExpSIMDVec e 2 Double,
    ExpSIMDVec e 4 Double,
    ExpSIMDVec e 8 Double,
    ExpSIMDMask e 4 Float,
    ExpSIMDMask e 8 Float,
    ExpSIMDMask e 16 Float,
    ExpSIMDMask e 2 Double,
    ExpSIMDMask e 4 Double,
    ExpSIMDMask e 8 Double,
    ExpSIMDCmp e 4 Float,
    ExpSIMDCmp e 8 Float,
    ExpSIMDCmp e 16 Float,
    ExpSIMDCmp e 2 Double,
    ExpSIMDCmp e 4 Double,
    ExpSIMDCmp e 8 Double,
    ExpSIMDArith e 4 Float,
    ExpSIMDArith e 8 Float,
    ExpSIMDArith e 16 Float,
    ExpSIMDArith e 2 Double,
    ExpSIMDArith e 4 Double,
    ExpSIMDArith e 8 Double,
    ExpSIMDFloat e 4 Float,
    ExpSIMDFloat e 8 Float,
    ExpSIMDFloat e 16 Float,
    ExpSIMDFloat e 2 Double,
    ExpSIMDFloat e 4 Double,
    ExpSIMDFloat e 8 Double,
    Floating (e (SIMDVector e 4 Float)),
    Floating (e (SIMDVector e 8 Float)),
    Floating (e (SIMDVector e 16 Float)),
    Floating (e (SIMDVector e 2 Double)),
    Floating (e (SIMDVector e 4 Double)),
    Floating (e (SIMDVector e 8 Double)),
    ExpSIMDReduce e 4 Float,
    ExpSIMDReduce e 8 Float,
    ExpSIMDReduce e 16 Float,
    ExpSIMDReduce e 2 Double,
    ExpSIMDReduce e 4 Double,
    ExpSIMDReduce e 8 Double,
    CmdSIMDMem m e 4 Float,
    CmdSIMDMem m e 8 Float,
    CmdSIMDMem m e 16 Float,
    CmdSIMDMem m e 2 Double,
    CmdSIMDMem m e 4 Double,
    CmdSIMDMem m e 8 Double
  )

type CmdParSIMDWorker m e = (CPUSIMDCaps m e, CmdParSIMD m e)

class (CPUSIMDCaps m e) => CmdParSIMD (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) | m -> e, e -> m where
  parallelForRangeSIMDM ::
    String ->
    e Int64 ->
    e Int64 ->
    e Int64 ->
    LocalArgs e ts ->
    ( forall m0 e0.
      (CmdParSIMDWorker m0 e0) =>
      e0 Int32 ->
      e0 Int64 ->
      e0 Int64 ->
      LocalArgs e0 ts ->
      m0 ()
    ) ->
    m ()

instance CmdParSIMD IO Identity where
  parallelForRangeSIMDM _ (Identity lo) (Identity hi) (Identity minGrain) args body = do
    nEs <- janusAbtNumXstreams
    let chunks = partitionChunks nEs lo hi minGrain
    case chunks of
      [] -> pure ()
      [(wid, cLo, cHi)] -> body (Identity wid) (Identity cLo) (Identity cHi) args
      _ ->
        Async.forConcurrently_ chunks $ \(wid, cLo, cHi) ->
          body (Identity wid) (Identity cLo) (Identity cHi) args

instance CmdParSIMD ParallelDejaFuM ParallelDejaFu where
  parallelForRangeSIMDM _ lo hi minGrain args body =
    runParallelDejaFuChunks lo hi minGrain args body

instance CmdParSIMD LinuxX86_64CM LinuxX86_64C where
  parallelForRangeSIMDM label lo hi minGrain args body =
    emitArgobotsParallelFor label lo hi minGrain args body

localToH :: LocalArgs f ts -> HArgs f ts
localToH LANil = HNil
localToH (LACons x rest) = HCons x (localToH rest)

rebuildLocal :: LocalArgs proxy ts -> HArgs f ts -> LocalArgs f ts
rebuildLocal LANil HNil = LANil
rebuildLocal (LACons _ pRest) (HCons x rest) = LACons x (rebuildLocal pRest rest)

instance
  ( CmdParSIMD m e,
    CPUSIMDCaps (CSEM m e) (CSEExp e)
  ) =>
  CmdParSIMD (CSEM m e) (CSEExp e)
  where
  parallelForRangeSIMDM label lo hi minGrain args body =
    emitEffectUnit
      (HCons lo (HCons hi (HCons minGrain (localToH args))))
      (\(HCons lo' (HCons hi' (HCons grain' hArgs'))) -> parallelForRangeSIMDM label lo' hi' grain' (rebuildLocal args hArgs') body)

instance CmdParallel CUDAIOM CUDAIO where
  parallelForRangeM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)

instance CmdParSIMD CUDAIOM CUDAIO where
  parallelForRangeSIMDM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)

instance CmdParallel CUDADejaFuM CUDADejaFu where
  parallelForRangeM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)

instance CmdParSIMD CUDADejaFuM CUDADejaFu where
  parallelForRangeSIMDM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)
