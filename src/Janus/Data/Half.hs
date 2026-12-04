{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Half-precision floating-point types for @Janus@ and @Janus.Tensor@:
--
-- * 'Half' (IEEE-754 binary16), re-exported from Hackage's @half@ package
--   ('Numeric.Half'), mapped to @__half@ (@<cuda_fp16.h>@) on CUDA and
--   16-bit storage on CPU.
-- * 'BFloat16' (Brain Floating Point 16-bit, 1-8-7 format), mapped to
--   @__nv_bfloat16@ (@<cuda_bf16.h>@) on CUDA SM >= 8.0 and software RNE
--   conversion on CPU.
-- * 'roundToTF32': exact 10-bit mantissa IEEE round-to-nearest-even truncation
--   matching NVIDIA Ampere/Hopper Tensor Core TF32 (@wmma::precision::tf32@)
--   semantics for CPU simulation and differential testing.
module Janus.Data.Half
  ( -- * IEEE-754 Binary16 (Re-exported from @half@)
    Half (..),
    toHalf,
    fromHalf,

    -- * Brain Floating Point 16-bit (`BFloat16`)
    BFloat16 (..),
    toBFloat16,
    fromBFloat16,

    -- * TF32 Reference Rounding (For CPU Simulation & Verification)
    roundToTF32,
  )
where

import Control.Monad.Reader (asks)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Loc (noLoc)
import Data.Proxy (Proxy (..))
import Data.Word (Word16, Word32)
import Foreign.Storable (Storable)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import GHC.Generics (Generic)
import Janus.Backend.C.Raw
  ( JCType (..),
    JanusCBackend (..),
    JanusCTyped (..),
    _jcfiBackend,
    addHeader,
  )
import Janus.FFI.Arg (FFIArg (..))
import Language.C.Syntax (Decl (..), DeclSpec (..), Id (..), TypeSpec (..))
import Numeric.Half (Half (..), fromHalf, toHalf)

--------------------------------------------------------------------------------
-- 1. Janus Backend Instances for Hackage `Numeric.Half.Half`
--------------------------------------------------------------------------------

instance JanusCTyped Half where
  jctype _ = do
    backend <- asks _jcfiBackend
    case backend of
      JCUDA -> do
        addHeader "cuda_fp16.h"
        pure $ JCType (DeclSpec [] [] (Tnamed (Id "__half" noLoc) [] noLoc) noLoc) (DeclRoot noLoc)
      JC -> do
        addHeader "stdint.h"
        pure $ JCType (DeclSpec [] [] (Tnamed (Id "uint16_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc)

instance FFIArg Half where
  arg (Half w) = arg (fromIntegral w :: Word16)
  ffiTHParamSpec _ = ffiTHParamSpec (Proxy @Word16)

--------------------------------------------------------------------------------
-- 2. Brain Floating Point (`BFloat16`)
--------------------------------------------------------------------------------

-- | 16-bit Brain Floating Point (1 sign bit, 8 exponent bits, 7 mantissa bits).
newtype BFloat16 = BFloat16 {getBFloat16 :: Word16}
  deriving stock (Eq, Generic)
  deriving newtype (Storable)

-- | Convert IEEE-754 'Float' to 'BFloat16' using round-to-nearest-even (RNE),
-- preserving NaNs.
toBFloat16 :: Float -> BFloat16
toBFloat16 x =
  let u = castFloatToWord32 x
      expBits = u .&. 0x7F800000
      manBits = u .&. 0x007FFFFF
   in if expBits == 0x7F800000 && manBits /= 0
        then -- Quiet NaN
          BFloat16 (fromIntegral ((u `shiftR` 16) .|. 0x0040))
        else
          let lsb = (u `shiftR` 16) .&. 1
              roundingBias = 0x7FFF + lsb
              rounded = u + roundingBias
           in BFloat16 (fromIntegral (rounded `shiftR` 16))

-- | Exact lossless widening from 'BFloat16' to IEEE-754 'Float'.
fromBFloat16 :: BFloat16 -> Float
fromBFloat16 (BFloat16 w) =
  castWord32ToFloat ((fromIntegral w :: Word32) `shiftL` 16)

instance Ord BFloat16 where
  compare a b = compare (fromBFloat16 a) (fromBFloat16 b)

instance Show BFloat16 where
  showsPrec d = showsPrec d . fromBFloat16

instance Read BFloat16 where
  readsPrec d s = [(toBFloat16 f, r) | (f, r) <- readsPrec d s]

instance Num BFloat16 where
  a + b = toBFloat16 (fromBFloat16 a + fromBFloat16 b)
  a - b = toBFloat16 (fromBFloat16 a - fromBFloat16 b)
  a * b = toBFloat16 (fromBFloat16 a * fromBFloat16 b)
  negate = toBFloat16 . negate . fromBFloat16
  abs = toBFloat16 . abs . fromBFloat16
  signum = toBFloat16 . signum . fromBFloat16
  fromInteger = toBFloat16 . fromInteger

instance Fractional BFloat16 where
  a / b = toBFloat16 (fromBFloat16 a / fromBFloat16 b)
  fromRational = toBFloat16 . fromRational

instance JanusCTyped BFloat16 where
  jctype _ = do
    backend <- asks _jcfiBackend
    case backend of
      JCUDA -> do
        addHeader "cuda_bf16.h"
        pure $ JCType (DeclSpec [] [] (Tnamed (Id "__nv_bfloat16" noLoc) [] noLoc) noLoc) (DeclRoot noLoc)
      JC -> do
        addHeader "stdint.h"
        pure $ JCType (DeclSpec [] [] (Tnamed (Id "uint16_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc)

instance FFIArg BFloat16 where
  arg (BFloat16 w) = arg w
  ffiTHParamSpec _ = ffiTHParamSpec (Proxy @Word16)

--------------------------------------------------------------------------------
-- 3. TF32 Reference Rounding (19-bit: 1 sign, 8 exponent, 10 mantissa)
--------------------------------------------------------------------------------

-- | Round an IEEE-754 'Float' to NVIDIA TensorFloat-32 (TF32) precision
-- (round-to-nearest-even to 10 mantissa bits, zeroing the lower 13 bits).
roundToTF32 :: Float -> Float
roundToTF32 x =
  let u = castFloatToWord32 x
      expBits = u .&. 0x7F800000
   in if expBits == 0x7F800000
        then x
        else
          let lsb = (u `shiftR` 13) .&. 1
              rounded = (u + 0x0FFF + lsb) .&. 0xFFFFE000
           in castWord32ToFloat rounded
