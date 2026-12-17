{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Open-world algebraic hierarchy for 'Janus.Tensor':
--
-- 1. Standard Haskell 'Semigroup' and 'Monoid' instances power parallel
--    reductions ('foldMapIx') and work-efficient parallel associative prefix
--    scans ('assocScan' / 'koggeStoneScan'), including non-commutative monoids
--    (SSM/Mamba affine recurrences, drawdown semi-direct products) and arbitrary
--    multi-field records or 'JanusStruct' C-ABI structs.
-- 2. 'CommutativeMonoid': zero-method law-only marker subclass of 'Monoid',
--    powering order-independent Dex-style 'AccumM' and generalized 'scatter',
--    with hardware atomics (@atomicAdd@, @atomicMax@, @atomicMin@) inferred
--    automatically from the reified 'Monoid' IR and a generic lock-free
--    32/64-bit @atomicCAS@ fallback for arbitrary user-defined monoids.
-- 3. 'TensorSemiring': open-world commutative semirings @(⊕, ⊗)@, powering
--    optimal N-ary Einstein tensor contractions ('StandardSR', 'LogSR',
--    'TropicalMaxSR', 'TropicalMinSR', 'BooleanSR', and any user-defined
--    semiring).
module Janus.Tensor.Algebra
  ( -- * Scalar & Atomic Capability Bundles
    RealPart,
    TensorScalar (..),
    GStructTensorScalar (..),
    CStruct (..),
    JanusStruct (..),
    ExpStructVal (..),
    packStruct,
    unpackStruct,
    letStruct,
    combineStruct,
    ExpPair (..),
    SIMDPair (..),
    CmdAtomicAll,
    genericAtomicCAS32Update,
    genericAtomicCAS64Update,
    genericAtomicCAS32UpdateM,
    genericAtomicCAS64UpdateM,
    atomicAddComplex,

    -- * Commutative Monoid Marker & Built-In Monoid Wrappers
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

    -- * Open-World Commutative Semirings
    TensorSemiring (..),
    SomeSemiring (..),
    someSemiring,
    semiringDigest,

    -- * SIMD-Accelerated Semirings
    ExpSemiringSIMD (..),

    -- * Built-in Semiring Tag Types
    StandardSR,
    LogSR,
    TropicalMaxSR,
    TropicalMinSR,
    MaxMinSR,
    MinMaxSR,
    BooleanSR,

    -- * Embedded Numerically Stable Helpers
    logAddExpE,
    onlineLSEEmpty,
    onlineLSEInject,
    onlineLSECombine,
    onlineLSEAccum,
    onlineLSEFinalize,
  )
where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import Data.Complex (Complex (..))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.Kind as K
import Data.Maybe (fromMaybe)
import Data.Monoid (Product (..), Sum (..))
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable)
import GHC.Generics (C1, D1, Generic (..), K1 (..), M1 (..), Meta (..), S1, (:*:) (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import GHC.TypeNats (Nat)
import Janus.Backend.C.CUDA.Atomic
  ( CmdAtomic (..),
    CmdAtomicAdd (..),
    CmdAtomicBits (..),
    CmdAtomicMinMax (..),
  )
import Janus.Backend.C.Raw (JanusCTyped)
import Janus.Command.Cond (CmdCond (..))
import Janus.Command.Memory (CmdRefPtr (..), CmdStorable (..), ExpPtr (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (CmdJanus, ExpJanus, withJanusType)
import Janus.Data.HKD
  ( CStruct (..),
    ExpStructVal (..),
    GJanusStructBuild (..),
    GStructPackTypes,
    HStructFields (..),
    JanusStruct (..),
    combineStruct,
    letStruct,
    packStruct,
    unpackStruct,
  )
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.Expression.Math (ExpComplex (..), FMA (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDFloat (..),
    ExpSIMDVec (..),
  )
import Janus.SPMD.Types (ExpPair (..), SIMDPair (..))

--------------------------------------------------------------------------------
-- 1. Scalar Element Witnesses & Atomic Capability Bundle
--------------------------------------------------------------------------------

-- | Uniform atomic capability bundle satisfied by 'JanusCUDAM', 'CUDAIOM',
-- 'CUDADejaFuM', 'JanusCMT', 'IO', 'ParallelDejaFuM', and 'CSEM'.
type CmdAtomicAll m e =
  ( CmdJanus m e,
    ExpPair e,
    CmdAtomic m e,
    CmdAtomicAdd m e Int32,
    CmdAtomicAdd m e Word32,
    CmdAtomicAdd m e Int64,
    CmdAtomicAdd m e Word64,
    CmdAtomicAdd m e Float,
    CmdAtomicAdd m e Double,
    CmdAtomicMinMax m e Int32,
    CmdAtomicMinMax m e Word32,
    CmdAtomicMinMax m e Int64,
    CmdAtomicMinMax m e Word64,
    CmdAtomicMinMax m e Float,
    CmdAtomicMinMax m e Double,
    CmdAtomicBits m e Int32,
    CmdAtomicBits m e Word32,
    CmdAtomicBits m e Int64,
    CmdAtomicBits m e Word64
  )

-- | Underlying real scalar type for any 'TensorScalar' (@Float@ for
-- @Complex Float@, @Double@ for @Complex Double@, identity for real/integral).
type family RealPart (a :: K.Type) :: K.Type where
  RealPart Float = Float
  RealPart Double = Double
  RealPart (Complex Float) = Float
  RealPart (Complex Double) = Double
  RealPart Int32 = Int32
  RealPart Int64 = Int64
  RealPart Word32 = Word32
  RealPart Word64 = Word64
  RealPart Bool = Bool

-- | Scalar types supported as tensor storage elements across all Janus backends.
class (Typeable a, Storable a, JanusCTyped a, Eq a) => TensorScalar a where
  scalarName :: Proxy a -> Text.Text
  scalarZeroE :: (ExpJanus e, ExpPair e) => Proxy a -> e a
  scalarOneE :: (ExpJanus e, ExpPair e) => Proxy a -> e a
  scalarConjE :: (ExpJanus e) => Proxy a -> e a -> e a
  scalarConjE _ = id

  -- | Whether reverse-mode AD can accumulate additive cotangents for @a@
  -- (floating-point scalars, complex scalars, 'SIMDPair's, and 'CStruct's
  -- containing differentiable fields).
  scalarIsDiff :: Proxy a -> Bool
  scalarIsDiff _ = False

  -- | Field-wise additive cotangent merge for reverse-mode AD.
  scalarCotAddE :: (ExpJanus e, ExpPair e) => Proxy a -> e a -> e a -> e a
  scalarCotAddE _ _ _ = scalarZeroE (Proxy @a)

  -- | Construct a cotangent of type @a@ (typically a 'CStruct') with a single
  -- named field populated and all other fields zeroed.
  scalarInjectFieldE :: (ExpJanus e, ExpPair e, TensorScalar b) => Proxy a -> String -> e b -> e a
  scalarInjectFieldE _ _ _ = scalarZeroE (Proxy @a)

  -- | Project a named field out of a cotangent of type @a@ (typically a 'CStruct').
  scalarProjectFieldE :: (ExpJanus e, ExpPair e, TensorScalar b) => Proxy a -> String -> e a -> e b
  scalarProjectFieldE _ _ _ = scalarZeroE Proxy

  -- | Identity bound for 'MaxT' (@-Infinity@ for floats, 'minBound' for bounded integrals).
  scalarMinIdentity :: Proxy a -> Maybe a
  scalarMinIdentity _ = Nothing

  -- | Identity bound for 'MinT' (@+Infinity@ for floats, 'maxBound' for bounded integrals).
  scalarMaxIdentity :: Proxy a -> Maybe a
  scalarMaxIdentity _ = Nothing

  scalarDefaultAtomic ::
    (CmdAtomicAll m e) =>
    (forall e0. (ExpJanus e0) => e0 a -> e0 a -> e0 a) ->
    e (Ptr a) ->
    e a ->
    m ()

-- | Monadic generic lock-free 32-bit @atomicCAS@ update loop for any 4-byte
-- scalar type @a@ and arbitrary monadic binary combine action @combineM@.
genericAtomicCAS32UpdateM ::
  forall m e a.
  (CmdAtomicAll m e, Storable a, JanusCTyped a) =>
  (e a -> e a -> m (e a)) ->
  e (Ptr a) ->
  e a ->
  m ()
genericAtomicCAS32UpdateM combineM ptrA valA =
  withJanusType @a @e $
    withJanusType @Word32 @e $
      withJanusType @(Ptr Word32) @e $
        withJanusType @Bool @e $ do
          let ptrU = fromVoidPtr (toVoidPtr ptrA) :: e (Ptr Word32)
          rOldU <- newRef =<< peek ptrU
          rOldA <- newRef' @m @e @a
          rNewA <- newRef' @m @e @a
          rNewU <- newRef' @m @e @Word32
          whileM true $ \cont -> do
            expectedU <- readRef rOldU
            writeRef rNewU expectedU
            curA <- withRefPtr rNewU $ \pU -> peek (fromVoidPtr (toVoidPtr pU) :: e (Ptr a))
            writeRef rOldA curA
            nextA <- combineM curA valA >>= letM
            writeRef rNewA nextA
            desiredU <- withRefPtr rNewA $ \pA -> peek (fromVoidPtr (toVoidPtr pA) :: e (Ptr Word32))
            observedU <- atomicCAS32Ptr ptrU expectedU desiredU
            ifThenElseM_
              (observedU `eq` expectedU)
              (writeRef cont false)
              (writeRef rOldU observedU)

-- | Pure-combinator wrapper around 'genericAtomicCAS32UpdateM'.
genericAtomicCAS32Update ::
  forall m e a.
  (CmdAtomicAll m e, Storable a, JanusCTyped a) =>
  (e a -> e a -> e a) ->
  e (Ptr a) ->
  e a ->
  m ()
genericAtomicCAS32Update combine = genericAtomicCAS32UpdateM (\x y -> pure (combine x y))

-- | Monadic generic lock-free 64-bit @atomicCAS@ update loop for any 8-byte
-- scalar type @a@ and arbitrary monadic binary combine action @combineM@.
genericAtomicCAS64UpdateM ::
  forall m e a.
  (CmdAtomicAll m e, Storable a, JanusCTyped a) =>
  (e a -> e a -> m (e a)) ->
  e (Ptr a) ->
  e a ->
  m ()
genericAtomicCAS64UpdateM combineM ptrA valA =
  withJanusType @a @e $
    withJanusType @Word64 @e $
      withJanusType @(Ptr Word64) @e $
        withJanusType @Bool @e $ do
          let ptrU = fromVoidPtr (toVoidPtr ptrA) :: e (Ptr Word64)
          rOldU <- newRef =<< peek ptrU
          rNewA <- newRef' @m @e @a
          rNewU <- newRef' @m @e @Word64
          whileM true $ \cont -> do
            expectedU <- readRef rOldU
            writeRef rNewU expectedU
            curA <- withRefPtr rNewU $ \pU -> peek (fromVoidPtr (toVoidPtr pU) :: e (Ptr a))
            nextA <- combineM curA valA >>= letM
            writeRef rNewA nextA
            desiredU <- withRefPtr rNewA $ \pA -> peek (fromVoidPtr (toVoidPtr pA) :: e (Ptr Word64))
            observedU <- atomicCAS64Ptr ptrU expectedU desiredU
            ifThenElseM_
              (observedU `eq` expectedU)
              (writeRef cont false)
              (writeRef rOldU observedU)

-- | Pure-combinator wrapper around 'genericAtomicCAS64UpdateM'.
genericAtomicCAS64Update ::
  forall m e a.
  (CmdAtomicAll m e, Storable a, JanusCTyped a) =>
  (e a -> e a -> e a) ->
  e (Ptr a) ->
  e a ->
  m ()
genericAtomicCAS64Update combine = genericAtomicCAS64UpdateM (\x y -> pure (combine x y))

-- | Lock-free dual-component @atomicAdd@ for 'Complex Float' and 'Complex Double'.
atomicAddComplex ::
  forall r m e.
  (CmdAtomicAll m e, CmdAtomicAdd m e r, ExpComplex e r, Storable r, JanusCTyped r, Storable (Complex r), JanusCTyped (Complex r)) =>
  e (Ptr (Complex r)) ->
  e (Complex r) ->
  m ()
atomicAddComplex p v =
  withJanusType @r @e $ do
    let pR = fromVoidPtr (toVoidPtr p) :: e (Ptr r)
    _ <- atomicAddPtr pR (rePart v)
    _ <- atomicAddPtr (ptrIndex pR 1) (imPart v)
    pure ()

instance TensorScalar Float where
  scalarName _ = "f32"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarIsDiff _ = True
  scalarCotAddE _ = (+)
  scalarMinIdentity _ = Just (negate (1 / 0))
  scalarMaxIdentity _ = Just (1 / 0)
  scalarDefaultAtomic combine p v = genericAtomicCAS32Update combine p v

instance TensorScalar Double where
  scalarName _ = "f64"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarIsDiff _ = True
  scalarCotAddE _ = (+)
  scalarMinIdentity _ = Just (negate (1 / 0))
  scalarMaxIdentity _ = Just (1 / 0)
  scalarDefaultAtomic combine p v = genericAtomicCAS64Update combine p v

instance TensorScalar Int32 where
  scalarName _ = "i32"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarMinIdentity _ = Just minBound
  scalarMaxIdentity _ = Just maxBound
  scalarDefaultAtomic combine p v = genericAtomicCAS32Update combine p v

instance TensorScalar Int64 where
  scalarName _ = "i64"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarMinIdentity _ = Just minBound
  scalarMaxIdentity _ = Just maxBound
  scalarDefaultAtomic combine p v = genericAtomicCAS64Update combine p v

instance TensorScalar Word32 where
  scalarName _ = "u32"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarMinIdentity _ = Just minBound
  scalarMaxIdentity _ = Just maxBound
  scalarDefaultAtomic combine p v = genericAtomicCAS32Update combine p v

instance TensorScalar Word64 where
  scalarName _ = "u64"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarMinIdentity _ = Just minBound
  scalarMaxIdentity _ = Just maxBound
  scalarDefaultAtomic combine p v = genericAtomicCAS64Update combine p v

instance TensorScalar Bool where
  scalarName _ = "bool"
  scalarZeroE _ = false
  scalarOneE _ = true
  scalarMinIdentity _ = Just False
  scalarMaxIdentity _ = Just True
  scalarDefaultAtomic combine p v = do
    cur <- peek p
    poke p (combine cur v)

instance TensorScalar (Complex Float) where
  scalarName _ = "cf32"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarConjE _ = conjE
  scalarIsDiff _ = True
  scalarCotAddE _ = (+)
  scalarDefaultAtomic combine p v = genericAtomicCAS64Update combine p v

instance TensorScalar (Complex Double) where
  scalarName _ = "cf64"
  scalarZeroE _ = 0
  scalarOneE _ = 1
  scalarConjE _ = conjE
  scalarIsDiff _ = True
  scalarCotAddE _ = (+)
  scalarDefaultAtomic combine p v = do
    cur <- peek p
    poke p (combine cur v)

-- | Product storage pairs ('SIMDPair') are first-class tensor elements,
-- enabling fused multi-component 'Monoid' parallel prefix scans and
-- reductions over composite state without separate passes.
instance (TensorScalar a, TensorScalar b) => TensorScalar (SIMDPair a b) where
  scalarName _ = "pair(" <> scalarName (Proxy @a) <> "," <> scalarName (Proxy @b) <> ")"
  scalarZeroE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (SIMDPair a b)
      go =
        withJanusType @a @e $
          withJanusType @b @e $
            mkPair (scalarZeroE (Proxy @a)) (scalarZeroE (Proxy @b))
  scalarOneE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (SIMDPair a b)
      go =
        withJanusType @a @e $
          withJanusType @b @e $
            mkPair (scalarOneE (Proxy @a)) (scalarOneE (Proxy @b))
  scalarConjE _ = id
  scalarIsDiff _ = scalarIsDiff (Proxy @a) || scalarIsDiff (Proxy @b)
  scalarCotAddE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (SIMDPair a b) -> e (SIMDPair a b) -> e (SIMDPair a b)
      go p1 p2 =
        withJanusType @a @e $
          withJanusType @b @e $
            mkPair
              (scalarCotAddE (Proxy @a) (fstPair p1) (fstPair p2))
              (scalarCotAddE (Proxy @b) (sndPair p1) (sndPair p2))
  scalarDefaultAtomic combine p v = do
    cur <- peek p
    poke p (combine cur v)

-- | Generic 'TensorScalar' witness over a 'JanusStruct' @Rep (s Identity)@.
class (GJanusStructBuild repId) => GStructTensorScalar (repId :: K.Type -> K.Type) where
  gStructScalarFields :: Proxy repId -> String -> [Text.Text]
  gStructIsDiff :: Proxy repId -> Bool
  gStructScalarZeroFields ::
    (ExpJanus e, ExpPair e) =>
    Proxy repId ->
    String ->
    HStructFields e rest ->
    HStructFields e (GStructPackTypes repId rest)
  gStructScalarOneFields ::
    (ExpJanus e, ExpPair e) =>
    Proxy repId ->
    String ->
    HStructFields e rest ->
    HStructFields e (GStructPackTypes repId rest)
  gStructAddFields ::
    (JanusStruct s, TensorScalar (CStruct s), ExpJanus e, ExpPair e) =>
    Proxy repId ->
    e (CStruct s) ->
    e (CStruct s) ->
    (s Identity -> repId ()) ->
    String ->
    HStructFields e rest ->
    HStructFields e (GStructPackTypes repId rest)
  gStructInjectField ::
    (ExpJanus e, ExpPair e, TensorScalar b) =>
    Proxy repId ->
    String ->
    String ->
    e b ->
    HStructFields e rest ->
    HStructFields e (GStructPackTypes repId rest)
  gStructProjectField ::
    (JanusStruct s, TensorScalar (CStruct s), ExpJanus e, ExpPair e, TensorScalar b) =>
    Proxy repId ->
    e (CStruct s) ->
    (s Identity -> repId ()) ->
    String ->
    String ->
    Maybe (e b)

instance (GStructTensorScalar fId) => GStructTensorScalar (D1 c fId) where
  gStructScalarFields _ = gStructScalarFields (Proxy @fId)
  gStructIsDiff _ = gStructIsDiff (Proxy @fId)
  gStructScalarZeroFields _ = gStructScalarZeroFields (Proxy @fId)
  gStructScalarOneFields _ = gStructScalarOneFields (Proxy @fId)
  gStructAddFields _ s1 s2 get = gStructAddFields (Proxy @fId) s1 s2 (unM1 . get)
  gStructInjectField _ = gStructInjectField (Proxy @fId)
  gStructProjectField _ sv get = gStructProjectField (Proxy @fId) sv (unM1 . get)

instance (GStructTensorScalar fId) => GStructTensorScalar (C1 c fId) where
  gStructScalarFields _ = gStructScalarFields (Proxy @fId)
  gStructIsDiff _ = gStructIsDiff (Proxy @fId)
  gStructScalarZeroFields _ = gStructScalarZeroFields (Proxy @fId)
  gStructScalarOneFields _ = gStructScalarOneFields (Proxy @fId)
  gStructAddFields _ s1 s2 get = gStructAddFields (Proxy @fId) s1 s2 (unM1 . get)
  gStructInjectField _ = gStructInjectField (Proxy @fId)
  gStructProjectField _ sv get = gStructProjectField (Proxy @fId) sv (unM1 . get)

instance
  (KnownSymbol name, GStructTensorScalar fId) =>
  GStructTensorScalar (S1 ('MetaSel ('Just name) u s l) fId)
  where
  gStructScalarFields _ _ = gStructScalarFields (Proxy @fId) (symbolVal (Proxy @name))
  gStructIsDiff _ = gStructIsDiff (Proxy @fId)
  gStructScalarZeroFields _ _ = gStructScalarZeroFields (Proxy @fId) (symbolVal (Proxy @name))
  gStructScalarOneFields _ _ = gStructScalarOneFields (Proxy @fId) (symbolVal (Proxy @name))
  gStructAddFields _ s1 s2 get _ = gStructAddFields (Proxy @fId) s1 s2 (unM1 . get) (symbolVal (Proxy @name))
  gStructInjectField _ _ = gStructInjectField (Proxy @fId) (symbolVal (Proxy @name))
  gStructProjectField _ sv get _ = gStructProjectField (Proxy @fId) sv (unM1 . get) (symbolVal (Proxy @name))

instance (GStructTensorScalar fId, GStructTensorScalar gId) => GStructTensorScalar (fId :*: gId) where
  gStructScalarFields _ nm = gStructScalarFields (Proxy @fId) nm <> gStructScalarFields (Proxy @gId) nm
  gStructIsDiff _ = gStructIsDiff (Proxy @fId) || gStructIsDiff (Proxy @gId)
  gStructScalarZeroFields _ nm rest =
    gStructScalarZeroFields (Proxy @fId) nm (gStructScalarZeroFields (Proxy @gId) nm rest)
  gStructScalarOneFields _ nm rest =
    gStructScalarOneFields (Proxy @fId) nm (gStructScalarOneFields (Proxy @gId) nm rest)
  gStructAddFields _ s1 s2 get nm rest =
    gStructAddFields (Proxy @fId) s1 s2 ((\(x :*: _) -> x) . get) nm
      (gStructAddFields (Proxy @gId) s1 s2 ((\(_ :*: y) -> y) . get) nm rest)
  gStructInjectField _ nm target val rest =
    gStructInjectField (Proxy @fId) nm target val
      (gStructInjectField (Proxy @gId) nm target val rest)
  gStructProjectField _ sv get nm target =
    case gStructProjectField (Proxy @fId) sv ((\(x :*: _) -> x) . get) nm target of
      Just x -> Just x
      Nothing -> gStructProjectField (Proxy @gId) sv ((\(_ :*: y) -> y) . get) nm target

instance (TensorScalar a) => GStructTensorScalar (K1 i (Identity a)) where
  gStructScalarFields _ fname = [Text.pack fname <> ":" <> scalarName (Proxy @a)]
  gStructIsDiff _ = scalarIsDiff (Proxy @a)
  gStructScalarZeroFields _ fname rest = HSFCons fname (scalarZeroE (Proxy @a)) rest
  gStructScalarOneFields _ fname rest = HSFCons fname (scalarOneE (Proxy @a)) rest
  gStructAddFields _ (s1 :: e (CStruct s)) s2 get fname rest =
    let getter = runIdentity . unK1 . get
        v1 = withJanusType @(CStruct s) @e (withJanusType @a @e (structFieldVal s1 getter fname))
        v2 = withJanusType @(CStruct s) @e (withJanusType @a @e (structFieldVal s2 getter fname))
     in HSFCons fname (scalarCotAddE (Proxy @a) v1 v2) rest
  gStructInjectField _ fname target (val :: e b) rest =
    case (fname == target, eqT @a @b) of
      (True, Just Refl) -> HSFCons fname val rest
      _ -> HSFCons fname (scalarZeroE (Proxy @a)) rest
  gStructProjectField _ (sv :: e (CStruct s)) get fname target = goP
    where
      goP :: forall b. (TensorScalar b) => Maybe (e b)
      goP =
        case (fname == target, eqT @a @b) of
          (True, Just Refl) ->
            Just (withJanusType @(CStruct s) @e (withJanusType @a @e (structFieldVal sv (runIdentity . unK1 . get) fname)))
          _ -> Nothing

instance (TensorScalar (CStruct sub)) => GStructTensorScalar (K1 i (sub Identity)) where
  gStructScalarFields _ fname = [Text.pack fname <> ":" <> scalarName (Proxy @(CStruct sub))]
  gStructIsDiff _ = scalarIsDiff (Proxy @(CStruct sub))
  gStructScalarZeroFields _ fname rest = HSFCons fname (scalarZeroE (Proxy @(CStruct sub))) rest
  gStructScalarOneFields _ fname rest = HSFCons fname (scalarOneE (Proxy @(CStruct sub))) rest
  gStructAddFields _ (s1 :: e (CStruct s)) s2 get fname rest =
    let getter = CStruct . unK1 . get
        v1 = withJanusType @(CStruct s) @e (withJanusType @(CStruct sub) @e (structFieldVal s1 getter fname))
        v2 = withJanusType @(CStruct s) @e (withJanusType @(CStruct sub) @e (structFieldVal s2 getter fname))
     in HSFCons fname (scalarCotAddE (Proxy @(CStruct sub)) v1 v2) rest
  gStructInjectField _ fname target (val :: e b) rest =
    case (fname == target, eqT @(CStruct sub) @b) of
      (True, Just Refl) -> HSFCons fname val rest
      _ -> HSFCons fname (scalarZeroE (Proxy @(CStruct sub))) rest
  gStructProjectField _ (sv :: e (CStruct s)) get fname target = goP
    where
      goP :: forall b. (TensorScalar b) => Maybe (e b)
      goP =
        case (fname == target, eqT @(CStruct sub) @b) of
          (True, Just Refl) ->
            Just (withJanusType @(CStruct s) @e (withJanusType @(CStruct sub) @e (structFieldVal sv (CStruct . unK1 . get) fname)))
          _ -> Nothing

-- | Any higher-kinded 'JanusStruct' record whose fields are 'TensorScalar's is
-- automatically a first-class 'TensorScalar' (@CStruct s@), enabling fused
-- single-pass 'Monoid' parallel scans and reductions with named record fields.
instance
  ( JanusStruct s,
    Eq (s Identity),
    GStructTensorScalar (Rep (s Identity))
  ) =>
  TensorScalar (CStruct s)
  where
  scalarName _ =
    "struct(" <> Text.intercalate "," (gStructScalarFields (Proxy @(Rep (s Identity))) "") <> ")"
  scalarZeroE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (CStruct s)
      go =
        withJanusType @(CStruct s) @e $
          let fields = gStructScalarZeroFields (Proxy @(Rep (s Identity))) "" HSFNil
              build :: HStructFields Identity (GStructPackTypes (Rep (s Identity)) '[]) -> s Identity
              build fs = to (fst (gBuildStructId @(Rep (s Identity)) @'[] fs))
           in mkStructVal build fields
  scalarOneE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (CStruct s)
      go =
        withJanusType @(CStruct s) @e $
          let fields = gStructScalarOneFields (Proxy @(Rep (s Identity))) "" HSFNil
              build :: HStructFields Identity (GStructPackTypes (Rep (s Identity)) '[]) -> s Identity
              build fs = to (fst (gBuildStructId @(Rep (s Identity)) @'[] fs))
           in mkStructVal build fields
  scalarConjE _ = id
  scalarIsDiff _ = gStructIsDiff (Proxy @(Rep (s Identity)))
  scalarCotAddE _ = go
    where
      go :: forall e. (ExpJanus e, ExpPair e) => e (CStruct s) -> e (CStruct s) -> e (CStruct s)
      go s1 s2 =
        withJanusType @(CStruct s) @e $
          let fields = gStructAddFields (Proxy @(Rep (s Identity))) s1 s2 from "" HSFNil
              build :: HStructFields Identity (GStructPackTypes (Rep (s Identity)) '[]) -> s Identity
              build fs = to (fst (gBuildStructId @(Rep (s Identity)) @'[] fs))
           in mkStructVal build fields
  scalarInjectFieldE _ targetName = go
    where
      go :: forall e b. (ExpJanus e, ExpPair e, TensorScalar b) => e b -> e (CStruct s)
      go val =
        withJanusType @(CStruct s) @e $
          let fields = gStructInjectField (Proxy @(Rep (s Identity))) "" targetName val HSFNil
              build :: HStructFields Identity (GStructPackTypes (Rep (s Identity)) '[]) -> s Identity
              build fs = to (fst (gBuildStructId @(Rep (s Identity)) @'[] fs))
           in mkStructVal build fields
  scalarProjectFieldE _ targetName sv =
    fromMaybe (scalarZeroE Proxy) (gStructProjectField (Proxy @(Rep (s Identity))) sv from "" targetName)
  scalarDefaultAtomic combine p v = do
    cur <- peek p
    poke p (combine cur v)

--------------------------------------------------------------------------------
-- 2. Embedded Numerically Stable Helpers
--------------------------------------------------------------------------------

-- | Numerically stable @log(exp(a) + exp(b))@ handling @-inf@ identities safely.
logAddExpE ::
  forall e a.
  (ExpJanus e, Floating (e a), ExpOrd e a, ExpEq e a, Storable a, JanusCTyped a) =>
  e a ->
  e a ->
  e a
logAddExpE a b =
  withJanusType @a @e $
    withJanusType @Bool @e $
      let_ (ifThenElse (a `gt` b) a b) $ \hi ->
        let_ (ifThenElse (a `gt` b) b a) $ \lo ->
          ifThenElse
            (lo `eq` negate (1 / 0))
            hi
            (hi + log (1 + exp (lo - hi)))

-- | Single-pass online numerically stable @(runningMax, sumExp)@ representation
-- used automatically by CPU and CUDA backends when lowering 'LogSumExp' /
-- 'LogAddExp' reductions and parallel associative scans.
onlineLSEEmpty :: forall e a. (ExpJanus e, ExpPair e, Floating (e a), Storable a, JanusCTyped a) => e (SIMDPair a a)
onlineLSEEmpty = withJanusType @a @e (mkPair (negate (1 / 0)) 0)

onlineLSEInject :: forall e a. (ExpJanus e, ExpPair e, Num (e a), Storable a, JanusCTyped a) => e a -> e (SIMDPair a a)
onlineLSEInject x = withJanusType @a @e (mkPair x 1)

-- | Branchless, single-@exp@ associative online LogSumExp combiner.
-- Computes only ONE @exp@ (instead of two) with zero warp divergence on GPU
-- and exact @-inf@ / empty-identity safety (@s == 0@ or @m1 == m2@).
onlineLSECombine ::
  forall e a.
  (ExpJanus e, ExpPair e, Floating (e a), ExpOrd e a, ExpEq e a, Storable a, JanusCTyped a) =>
  e (SIMDPair a a) ->
  e (SIMDPair a a) ->
  e (SIMDPair a a)
onlineLSECombine p1 p2 =
  withJanusType @a @e $
    withJanusType @Bool @e $
      let_ (fstPair p1) $ \m1 ->
        let_ (sndPair p1) $ \s1 ->
          let_ (fstPair p2) $ \m2 ->
            let_ (sndPair p2) $ \s2 ->
              let_ (s1 `eq` 0) $ \e1 ->
                let_ (s2 `eq` 0) $ \e2 ->
                  let_ (m1 `ge` m2) $ \ge12 ->
                    let_ (ifThenElse e1 m2 (ifThenElse e2 m1 (ifThenElse ge12 m1 m2))) $ \m ->
                      let_ (ifThenElse (e1 `lor` e2 `lor` (m1 `eq` m2)) 0 (ifThenElse ge12 (m2 - m1) (m1 - m2))) $ \d ->
                        let_ (exp d) $ \w ->
                          let_
                            ( ifThenElse
                                e1
                                s2
                                ( ifThenElse
                                    e2
                                    s1
                                    (ifThenElse ge12 (s1 + s2 * w) (s2 + s1 * w))
                                )
                            )
                            $ \s ->
                              mkPair m s

-- | Specialized single-@exp@ branchless online LogSumExp step folding a new
-- scalar @x@ (implicit weight @1.0@) into running accumulator @(m1, s1)@.
onlineLSEAccum ::
  forall e a.
  (ExpJanus e, ExpPair e, Floating (e a), ExpOrd e a, ExpEq e a, Storable a, JanusCTyped a) =>
  e (SIMDPair a a) ->
  e a ->
  e (SIMDPair a a)
onlineLSEAccum p1 x =
  withJanusType @a @e $
    withJanusType @Bool @e $
      let_ (fstPair p1) $ \m1 ->
        let_ (sndPair p1) $ \s1 ->
          let_ (s1 `eq` 0) $ \e1 ->
            let_ (m1 `ge` x) $ \ge1 ->
              let_ (ifThenElse e1 x (ifThenElse ge1 m1 x)) $ \m ->
                let_ (ifThenElse (e1 `lor` (m1 `eq` x)) 0 (ifThenElse ge1 (x - m1) (m1 - x))) $ \d ->
                  let_ (exp d) $ \w ->
                    let_ (ifThenElse e1 1 (ifThenElse ge1 (s1 + w) (s1 * w + 1))) $ \s ->
                      mkPair m s

onlineLSEFinalize ::
  forall e a.
  (ExpJanus e, ExpPair e, Floating (e a), ExpEq e a, Storable a, JanusCTyped a) =>
  e (SIMDPair a a) ->
  e a
onlineLSEFinalize p =
  withJanusType @a @e $
    withJanusType @Bool @e $
      let_ (fstPair p) $ \m ->
        let_ (sndPair p) $ \s ->
          ifThenElse (s `eq` 0) (negate (1 / 0)) (m + log s)

--------------------------------------------------------------------------------
-- 3. Commutative Monoid Marker & Built-In Monoid Wrappers
--------------------------------------------------------------------------------

-- | Zero-method marker subclass of Haskell's standard 'Monoid', witnessing that
-- @a <> b == b <> a@ so the monoid may be used in order-independent parallel
-- 'Janus.Tensor.DSL.scatter' and 'Janus.Tensor.ST.runAccum' ('Janus.Tensor.ST.AccumM').
--
-- Native hardware atomics (@atomicAdd@, @atomicMax@, @atomicMin@) are inferred
-- automatically from the reified 'Monoid' IR, falling back to a generic
-- lock-free 32/64-bit @atomicCAS@ loop for arbitrary user-defined commutative
-- monoids.
class (Monoid m) => CommutativeMonoid m

instance (Num a) => CommutativeMonoid (Sum a)

instance (Num a) => CommutativeMonoid (Product a)

instance (CommutativeMonoid a, CommutativeMonoid b) => CommutativeMonoid (a, b)

instance (CommutativeMonoid a, CommutativeMonoid b, CommutativeMonoid c) => CommutativeMonoid (a, b, c)

-- | Maximum monoid wrapper for staged tensor expressions (@mempty = -Infinity@
-- or 'minBound'; @MaxT x <> MaxT y = MaxT (max x y)@).
newtype MaxT a = MaxT {getMaxT :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Minimum monoid wrapper for staged tensor expressions (@mempty = +Infinity@
-- or 'maxBound'; @MinT x <> MinT y = MinT (min x y)@).
newtype MinT a = MinT {getMinT :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Numerically stable @log(exp(x) + exp(y))@ monoid wrapper (@mempty = -Infinity@).
-- Automatically strength-reduced by CPU and CUDA backends to a single-pass
-- online @(runningMax, sumExp)@ accumulator in reductions and associative scans.
newtype LogSumExp a = LogSumExp {getLogSumExp :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Alias wrapper for @log(exp(x) + exp(y))@ (@mempty = -Infinity@), sharing the
-- same numerically stable monoid and hardware @atomicCAS@ / online scan paths
-- as 'LogSumExp'.
newtype LogAddExp a = LogAddExp {getLogAddExp :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Logical conjunction (@&&@) monoid wrapper over staged boolean expressions
-- (@mempty = AllT trueT@).
newtype AllT a = AllT {getAllT :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Logical disjunction (@||@) monoid wrapper over staged boolean expressions
-- (@mempty = AnyT falseT@).
newtype AnyT a = AnyT {getAnyT :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

-- | Logical exclusive-or (@xor@) monoid wrapper over staged boolean expressions
-- (@mempty = XorT falseT@).
newtype XorT a = XorT {getXorT :: a}
  deriving stock (Eq, Ord, Show, Read, Functor, Generic)

--------------------------------------------------------------------------------
-- 4. Open-World Commutative Semirings (`TensorSemiring`)
--------------------------------------------------------------------------------

-- | Open-world commutative semiring @(⊕, ⊗)@ for N-ary Einstein tensor
-- contractions.
class (Typeable sr, TensorScalar a) => TensorSemiring (sr :: K.Type) (a :: K.Type) where
  semiringTag :: Proxy sr -> Proxy a -> Text.Text
  semiringZero :: (ExpJanus e, ExpPair e) => Proxy sr -> Proxy a -> e a
  semiringOne :: (ExpJanus e, ExpPair e) => Proxy sr -> Proxy a -> e a
  semiringAdd :: (ExpJanus e, ExpPair e) => Proxy sr -> e a -> e a -> e a
  semiringMul :: (ExpJanus e, ExpPair e) => Proxy sr -> e a -> e a -> e a
  semiringFMA :: (ExpJanus e, ExpPair e) => Proxy sr -> e a -> e a -> e a -> e a
  semiringFMA p acc x y = semiringAdd p acc (semiringMul p x y)

data SomeSemiring (a :: K.Type) where
  SomeSemiring :: (TensorSemiring sr a) => !(Proxy sr) -> SomeSemiring a

someSemiring :: forall sr a. (TensorSemiring sr a) => SomeSemiring a
someSemiring = SomeSemiring (Proxy @sr)

semiringDigest :: forall a. SomeSemiring a -> BS.ByteString
semiringDigest (SomeSemiring (p :: Proxy sr)) =
  SHA256.hash (Text.encodeUtf8 ("Semiring:" <> semiringTag p (Proxy @a)))

--------------------------------------------------------------------------------
-- 5. Built-In Semiring Tag Types and Instances
--------------------------------------------------------------------------------

data StandardSR
data LogSR
data TropicalMaxSR
data TropicalMinSR
data MaxMinSR
data MinMaxSR
data BooleanSR

maxE ::
  forall e a.
  (ExpJanus e, ExpOrd e a, Storable a, JanusCTyped a) =>
  e a ->
  e a ->
  e a
maxE a b = withJanusType @a @e (withJanusType @Bool @e (ifThenElse (a `gt` b) a b))

minE ::
  forall e a.
  (ExpJanus e, ExpOrd e a, Storable a, JanusCTyped a) =>
  e a ->
  e a ->
  e a
minE a b = withJanusType @a @e (withJanusType @Bool @e (ifThenElse (a `lt` b) a b))

-- StandardSR (+, *, fma)
instance TensorSemiring StandardSR Float where
  semiringTag _ _ = "StandardSR:f32"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)
  semiringFMA _ acc x y = fma x y acc

instance TensorSemiring StandardSR Double where
  semiringTag _ _ = "StandardSR:f64"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)
  semiringFMA _ acc x y = fma x y acc

instance TensorSemiring StandardSR Int32 where
  semiringTag _ _ = "StandardSR:i32"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

instance TensorSemiring StandardSR Int64 where
  semiringTag _ _ = "StandardSR:i64"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

instance TensorSemiring StandardSR Word32 where
  semiringTag _ _ = "StandardSR:u32"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

instance TensorSemiring StandardSR Word64 where
  semiringTag _ _ = "StandardSR:u64"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

instance TensorSemiring StandardSR (Complex Float) where
  semiringTag _ _ = "StandardSR:cf32"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

instance TensorSemiring StandardSR (Complex Double) where
  semiringTag _ _ = "StandardSR:cf64"
  semiringZero _ _ = 0
  semiringOne _ _ = 1
  semiringAdd _ = (+)
  semiringMul _ = (*)

-- LogSR (logaddexp, +) — Bayesian log-space marginalization / factor graphs!
instance TensorSemiring LogSR Float where
  semiringTag _ _ = "LogSR:f32"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 0
  semiringAdd _ = logAddExpE
  semiringMul _ = (+)

instance TensorSemiring LogSR Double where
  semiringTag _ _ = "LogSR:f64"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 0
  semiringAdd _ = logAddExpE
  semiringMul _ = (+)

-- TropicalMaxSR (max, +) — Viterbi / MAP inference!
instance TensorSemiring TropicalMaxSR Float where
  semiringTag _ _ = "TropicalMaxSR:f32"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 0
  semiringAdd _ = maxE
  semiringMul _ = (+)

instance TensorSemiring TropicalMaxSR Double where
  semiringTag _ _ = "TropicalMaxSR:f64"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 0
  semiringAdd _ = maxE
  semiringMul _ = (+)

-- TropicalMinSR (min, +) — shortest-path / dynamic programming!
instance TensorSemiring TropicalMinSR Float where
  semiringTag _ _ = "TropicalMinSR:f32"
  semiringZero _ _ = 1 / 0
  semiringOne _ _ = 0
  semiringAdd _ = minE
  semiringMul _ = (+)

instance TensorSemiring TropicalMinSR Double where
  semiringTag _ _ = "TropicalMinSR:f64"
  semiringZero _ _ = 1 / 0
  semiringOne _ _ = 0
  semiringAdd _ = minE
  semiringMul _ = (+)

-- MaxMinSR (max, min) — widest-path / max-capacity network flow!
instance TensorSemiring MaxMinSR Float where
  semiringTag _ _ = "MaxMinSR:f32"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 1 / 0
  semiringAdd _ = maxE
  semiringMul _ = minE

instance TensorSemiring MaxMinSR Double where
  semiringTag _ _ = "MaxMinSR:f64"
  semiringZero _ _ = negate (1 / 0)
  semiringOne _ _ = 1 / 0
  semiringAdd _ = maxE
  semiringMul _ = minE

-- MinMaxSR (min, max) — bottleneck / minimax paths!
instance TensorSemiring MinMaxSR Float where
  semiringTag _ _ = "MinMaxSR:f32"
  semiringZero _ _ = 1 / 0
  semiringOne _ _ = negate (1 / 0)
  semiringAdd _ = minE
  semiringMul _ = maxE

instance TensorSemiring MinMaxSR Double where
  semiringTag _ _ = "MinMaxSR:f64"
  semiringZero _ _ = 1 / 0
  semiringOne _ _ = negate (1 / 0)
  semiringAdd _ = minE
  semiringMul _ = maxE

-- BooleanSR (||, &&) — support & reachability masks!
instance TensorSemiring BooleanSR Bool where
  semiringTag _ _ = "BooleanSR:bool"
  semiringZero _ _ = false
  semiringOne _ _ = true
  semiringAdd _ = lor
  semiringMul _ = land

--------------------------------------------------------------------------------
-- 6. SIMD-Accelerated Semirings (`ExpSemiringSIMD`)
--------------------------------------------------------------------------------

-- | Lane-parallel SIMD semiring operations parameterizing the BLIS register
-- microkernel so 'StandardSR', 'TropicalMaxSR', and 'TropicalMinSR' all lower
-- through one unified AVX-512\/AVX2\/SSE2 contraction engine.
class (TensorSemiring sr a, ExpSIMDVec e v a) => ExpSemiringSIMD (sr :: K.Type) (e :: K.Type -> K.Type) (v :: Nat) (a :: K.Type) where
  vSrZero :: Proxy sr -> Proxy v -> Proxy a -> e (SIMDVector e v a)
  vSrAdd :: Proxy sr -> e (SIMDVector e v a) -> e (SIMDVector e v a) -> e (SIMDVector e v a)
  vSrMul :: Proxy sr -> e (SIMDVector e v a) -> e (SIMDVector e v a) -> e (SIMDVector e v a)
  vSrFma :: Proxy sr -> e (SIMDVector e v a) -> e (SIMDVector e v a) -> e (SIMDVector e v a) -> e (SIMDVector e v a)
  vSrFma pSR a b acc = vSrAdd pSR acc (vSrMul pSR a b)

instance (TensorSemiring StandardSR a, ExpSIMDFloat e v a) => ExpSemiringSIMD StandardSR e v a where
  vSrZero _ _ _ = vzero
  vSrAdd _ = vadd
  vSrMul _ = vmul
  vSrFma _ = vfma

instance (TensorSemiring TropicalMaxSR a, ExpSIMDArith e v a, Fractional (e a)) => ExpSemiringSIMD TropicalMaxSR e v a where
  vSrZero _ _ _ = vsplat (negate (1 / 0))
  vSrAdd _ = vmax
  vSrMul _ = vadd

instance (TensorSemiring TropicalMinSR a, ExpSIMDArith e v a, Fractional (e a)) => ExpSemiringSIMD TropicalMinSR e v a where
  vSrZero _ _ _ = vsplat (1 / 0)
  vSrAdd _ = vmin
  vSrMul _ = vadd

instance (TensorSemiring MaxMinSR a, ExpSIMDArith e v a, Fractional (e a)) => ExpSemiringSIMD MaxMinSR e v a where
  vSrZero _ _ _ = vsplat (negate (1 / 0))
  vSrAdd _ = vmax
  vSrMul _ = vmin

instance (TensorSemiring MinMaxSR a, ExpSIMDArith e v a, Fractional (e a)) => ExpSemiringSIMD MinMaxSR e v a where
  vSrZero _ _ _ = vsplat (1 / 0)
  vSrAdd _ = vmin
  vSrMul _ = vmax
