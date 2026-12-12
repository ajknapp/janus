{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Core types for the Argobots CUDA-emulating C grid backend
-- ('AbtGridT', 'AbtGridE', 'JanusAbtGridM', 'JanusAbtGrid').
module Janus.Backend.C.AbtGrid.Types
  ( AbtGridE (..),
    getAbtGridE,
    liftAbtGridE,
    AbtGridRef (..),
    getAbtGridRef,
    AbtGridT (..),
    runAbtGridT,
    liftAbtGridM,
    abtGridReaderSpec,

    -- * Concrete Target-Indexed C Grid Aliases
    JanusAbtGrid,
    JanusAbtGridM,
    JanusAbtGridRef,
    JanusAbtGridCCSE,
    JanusAbtGridMCSE,
    JanusAbtGridRefCSE,
  )
where

import Control.Monad.Fix (MonadFix)
import Control.Monad.Reader (MonadReader (..), ReaderT (..), lift)
import qualified Data.Kind as K
import Janus.Backend.C.CUDA.Types (CUDAThreadInfo (..), mapCUDAThreadInfo)
import Janus.Backend.C.Raw (JanusCMT, JanusCT, MonadJanusC, MonadTargetFeatures)
import Janus.CSE.Types (CSEExp, CSEM, CSERef)
import Janus.Command.Ref (Ref)
import Janus.Control.Reader.Base (ExpNewtype (..), ReaderExp (..), ReaderRef (..))
import Janus.Control.Reader.TH (JanusReaderSpec (..))
import Janus.Data.HKD (ExpPtrWord, ExpStructPtr, ExpStructVal (..), mapHStructFields)
import Janus.Expression.Bool (ExpBool)
import Janus.Expression.Cast (ExpPtrCast)
import Janus.Expression.Cond (ExpCond)
import Janus.Expression.Let (ExpLet)
import Janus.Expression.SpecialMath (ExpSpecialMath (..))
import Janus.SPMD.Types (ExpPair)
import Janus.Typed (JanusTyped)

-- | Zero-cost expression wrapper for an Argobots CUDA-emulating grid kernel,
-- backed by @'ReaderExp' ('CUDAThreadInfo' e) e@.
newtype AbtGridE (e :: K.Type -> K.Type) (a :: K.Type) = AbtGridE
  { unAbtGridE :: ReaderExp (CUDAThreadInfo e) e a
  }
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable)
  deriving newtype
    ( Applicative,
      Monad,
      ExpNewtype,
      ExpBool,
      ExpPtrCast,
      ExpCond,
      ExpLet,
      ExpPtrWord,
      ExpStructPtr,
      ExpPair
    )

type instance JanusTyped (AbtGridE e) = JanusTyped e

instance (ExpStructVal e) => ExpStructVal (AbtGridE e) where
  mkStructVal build fields = AbtGridE (mkStructVal build (mapHStructFields unAbtGridE fields))
  structFieldVal (AbtGridE s) getter fname = AbtGridE (structFieldVal s getter fname)

-- | Unwrap an 'AbtGridE' expression to the underlying @e a@.
getAbtGridE :: AbtGridE e a -> e a
getAbtGridE = getReaderExp . unAbtGridE

-- | Lift an underlying @e a@ into 'AbtGridE'.
liftAbtGridE :: e a -> AbtGridE e a
liftAbtGridE = AbtGridE . ReaderExp

-- | Mutable reference wrapper for 'AbtGridT'.
newtype AbtGridRef (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) (a :: K.Type) = AbtGridRef
  { unAbtGridRef :: ReaderRef (CUDAThreadInfo e) m e a
  }

getAbtGridRef :: AbtGridRef m e a -> Ref m e a
getAbtGridRef = getReaderRef . unAbtGridRef

-- | Monadic kernel builder for an Argobots CUDA-emulating grid, wrapping
-- @'ReaderT' ('CUDAThreadInfo' e) m@.
newtype AbtGridT (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) (a :: K.Type) = AbtGridT
  { unAbtGridT :: ReaderT (CUDAThreadInfo e) m a
  }
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadFix,
      MonadTargetFeatures,
      MonadJanusC
    )

runAbtGridT :: CUDAThreadInfo e -> AbtGridT m e a -> m a
runAbtGridT ti (AbtGridT m) = runReaderT m ti

liftAbtGridM :: (Monad m) => m a -> AbtGridT m e a
liftAbtGridM = AbtGridT . lift

instance (Monad m) => MonadReader (CUDAThreadInfo (AbtGridE e)) (AbtGridT m e) where
  ask = AbtGridT (mapCUDAThreadInfo liftAbtGridE <$> ask)
  local f (AbtGridT m) =
    AbtGridT $
      local (mapCUDAThreadInfo getAbtGridE . f . mapCUDAThreadInfo liftAbtGridE) m

instance (ExpSpecialMath e a, Floating (AbtGridE e a)) => ExpSpecialMath (AbtGridE e) a where
  lgammaE = liftAbtGridE . lgammaE . getAbtGridE
  digammaE = liftAbtGridE . digammaE . getAbtGridE
  trigammaE = liftAbtGridE . trigammaE . getAbtGridE
  erfE = liftAbtGridE . erfE . getAbtGridE
  erfcE = liftAbtGridE . erfcE . getAbtGridE
  erfinvE = liftAbtGridE . erfinvE . getAbtGridE
  log1pE = liftAbtGridE . log1pE . getAbtGridE
  expm1E = liftAbtGridE . expm1E . getAbtGridE
  rsqrtE = liftAbtGridE . rsqrtE . getAbtGridE
  floorE = liftAbtGridE . floorE . getAbtGridE
  ceilE = liftAbtGridE . ceilE . getAbtGridE
  truncE = liftAbtGridE . truncE . getAbtGridE
  roundE = liftAbtGridE . roundE . getAbtGridE
  fmodE a b = liftAbtGridE (fmodE (getAbtGridE a) (getAbtGridE b))
  truncToInt64E = liftAbtGridE . truncToInt64E . getAbtGridE
  truncToInt32E = liftAbtGridE . truncToInt32E . getAbtGridE
  truncToWord64E = liftAbtGridE . truncToWord64E . getAbtGridE
  truncToWord32E = liftAbtGridE . truncToWord32E . getAbtGridE

abtGridReaderSpec :: JanusReaderSpec
abtGridReaderSpec =
  JanusReaderSpec
    { jrsInstantiate = \mQ eQ -> do
        envTy <- [t|CUDAThreadInfo $eQ|]
        mTy <- [t|AbtGridT $mQ $eQ|]
        eTy <- [t|AbtGridE $eQ|]
        refTy <- [t|AbtGridRef $mQ $eQ|]
        pure (envTy, mTy, eTy, refTy, []),
      jrsExpCon = 'AbtGridE,
      jrsUnExp = 'unAbtGridE,
      jrsRefCon = 'AbtGridRef,
      jrsUnRef = 'unAbtGridRef,
      jrsMonadCon = 'AbtGridT,
      jrsUnMonad = 'unAbtGridT,
      jrsSIMDPrefix = "AbtGrid"
    }

type JanusAbtGrid t = AbtGridE (JanusCT t)

type JanusAbtGridM t = AbtGridT (JanusCMT t) (JanusCT t)

type JanusAbtGridRef t = AbtGridRef (JanusCMT t) (JanusCT t)

type JanusAbtGridCCSE t = CSEExp (JanusAbtGrid t)

type JanusAbtGridMCSE t = CSEM (JanusAbtGridM t) (JanusAbtGrid t)

type JanusAbtGridRefCSE t = CSERef (JanusAbtGridM t) (JanusAbtGrid t)
