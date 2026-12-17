{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Counter-based stateless pseudo-random number generation (PRNG) for
-- @Janus.Tensor@.
--
-- Built as pure, fusible 'ScalarPrimSpec' primitives over SplitMix64 +
-- MurmurHash64 mixing, so random variate generation fuses directly into
-- parallel CPU, C, and CUDA tensor loops with identical bit-for-bit results
-- across backends. Every PRNG primitive attaches a zero-derivative
-- 'CustomScalarADRule' so forward-, reverse-, and Laplacian-mode AD pass
-- cleanly through stochastic objectives (e.g., reparameterized variational
-- inference and stochastic gradient descent).
module Janus.Tensor.PRNG
  ( -- * Low-Level Fusible Primitives
    splitMix64Prim,
    threefryHash2Prim,
    splitKeyPrim,
    randUniform01Prim,
    randUniform01F32Prim,

    -- * High-Level Tensor DSL Combinators
    randBits,
    randSplitKey,
    randUniform01,
    randUniform01F32,
    randIndex,
    randNormal01,
    randNormal01F32,
    randNormalPair01,
    randNormalPair01F32,
  )
where

import Data.Int (Int64)
import Data.Word (Word64)
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cast (ExpFloatingCast (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.Expression.MurmurHash (hash64WithSalt)
import Janus.Tensor.AD.Types
  ( CustomScalarADRule (..),
    CustomScalarDOFRule (..),
    attachScalarADRule,
  )
import Janus.Tensor.Custom (HExprs (..), ScalarPrimSpec, mkScalarPrim)
import Janus.Tensor.DSL
  ( HExprsDSL (..),
    callScalarPrim,
    castT,
    forIx,
    letExpr,
    lit,
    remT,
    select,
    (.<),
    (.<=),
    (.>),
  )
import Janus.Tensor.IR (Expr)

-- | Non-differentiable custom AD rule so PRNG draws do not abort AD passes
-- (e.g., reparameterized variational inference or stochastic objectives).
nonDiffPRNGRule :: CustomScalarADRule
nonDiffPRNGRule =
  CustomScalarADRule
    { csadJVP = \_ _ -> 0,
      csadVJP = \xs _ -> map (const 0) xs,
      csadDOF = Just $ CustomScalarDOFRule $ \_ _ _ _ -> (forIx (const 0), 0)
    }

-- | SplitMix64 mixing step expressed in 'ExpJanus'.
splitMix64Mix :: forall e. (ExpJanus e) => e Word64 -> e Word64
splitMix64Mix seed = withJanusType @Word64 @e $
  let_ (seed + 0x9e3779b97f4a7c15) $ \s1 ->
    let_ ((s1 `ieor` (s1 `rshift` 30)) * 0xbf58476d1ce4e5b9) $ \z1 ->
      let_ ((z1 `ieor` (z1 `rshift` 27)) * 0x94d049bb133111eb) $ \z2 ->
        z2 `ieor` (z2 `rshift` 31)

-- | Stateless 64-bit SplitMix64 hash primitive.
splitMix64Prim :: ScalarPrimSpec '[Word64] Word64
splitMix64Prim =
  attachScalarADRule nonDiffPRNGRule $
    mkScalarPrim "prng_splitmix64" $ \(HECons seed HENil) ->
      splitMix64Mix seed

threefryHash2Core :: forall e. (ExpJanus e) => e Word64 -> e Word64 -> e Word64
threefryHash2Core key ctr =
  withJanusType @Word64 @e $
    splitMix64Mix (hash64WithSalt key ctr)

-- | Two-input counter-based hash primitive (key, counter -> 64 random bits).
threefryHash2Prim :: ScalarPrimSpec '[Word64, Word64] Word64
threefryHash2Prim =
  attachScalarADRule nonDiffPRNGRule $
    mkScalarPrim "prng_hash2" $ \(HECons key (HECons ctr HENil)) ->
      threefryHash2Core key ctr

splitKeyCore :: forall e. (ExpJanus e) => e Word64 -> e Word64 -> e Word64
splitKeyCore key salt =
  withJanusType @Word64 @e $
    splitMix64Mix (hash64WithSalt (key `ieor` 0xd6e8feb86659fd93) salt)

-- | Domain-separated key splitter primitive (key, salt -> subkey).
splitKeyPrim :: ScalarPrimSpec '[Word64, Word64] Word64
splitKeyPrim =
  attachScalarADRule nonDiffPRNGRule $
    mkScalarPrim "prng_split_key" $ \(HECons key (HECons salt HENil)) ->
      splitKeyCore key salt

randUniform01Core :: forall e. (ExpJanus e) => e Word64 -> e Word64 -> e Double
randUniform01Core key ctr =
  withJanusType @Word64 @e $
    withJanusType @Double @e $
      let_ (splitMix64Mix (hash64WithSalt key ctr) `rshift` 11) $ \top53 ->
        toFloating top53 * (1.0 / 9007199254740992.0)

-- | Uniform @[0, 1)@ 'Double' draw primitive using top 53 bits of the hash.
randUniform01Prim :: ScalarPrimSpec '[Word64, Word64] Double
randUniform01Prim =
  attachScalarADRule nonDiffPRNGRule $
    mkScalarPrim "prng_uniform01" $ \(HECons key (HECons ctr HENil)) ->
      randUniform01Core key ctr

randUniform01F32Core :: forall e. (ExpJanus e) => e Word64 -> e Word64 -> e Float
randUniform01F32Core key ctr =
  withJanusType @Word64 @e $
    withJanusType @Float @e $
      let_ (splitMix64Mix (hash64WithSalt key ctr) `rshift` 40) $ \top24 ->
        toFloating top24 * (1.0 / 16777216.0)

-- | Uniform @[0, 1)@ 'Float' draw primitive using top 24 bits of the hash
-- (avoids 64-bit FP64 promotion on F32 CPU and GPU backends).
randUniform01F32Prim :: ScalarPrimSpec '[Word64, Word64] Float
randUniform01F32Prim =
  attachScalarADRule nonDiffPRNGRule $
    mkScalarPrim "prng_uniform01_f32" $ \(HECons key (HECons ctr HENil)) ->
      randUniform01F32Core key ctr

-- | Draw 64 pseudo-random bits from @(key, counter)@.
randBits :: Expr Word64 -> Expr Word64 -> Expr Word64
randBits key ctr = callScalarPrim threefryHash2Prim (HDCons key (HDCons ctr HDNil))

-- | Derive an independent subkey from @(key, salt)@.
randSplitKey :: Expr Word64 -> Expr Word64 -> Expr Word64
randSplitKey key salt = callScalarPrim splitKeyPrim (HDCons key (HDCons salt HDNil))

-- | Draw a uniform 'Double' in @[0, 1)@ from @(key, counter)@.
randUniform01 :: Expr Word64 -> Expr Word64 -> Expr Double
randUniform01 key ctr = callScalarPrim randUniform01Prim (HDCons key (HDCons ctr HDNil))

-- | Draw a uniform 'Float' in @[0, 1)@ from @(key, counter)@.
randUniform01F32 :: Expr Word64 -> Expr Word64 -> Expr Float
randUniform01F32 key ctr = callScalarPrim randUniform01F32Prim (HDCons key (HDCons ctr HDNil))

-- | Draw a uniform integer index in @[0, n)@, returning @0@ when @n <= 0@.
randIndex :: Expr Word64 -> Expr Word64 -> Expr Int64 -> Expr Int64
randIndex key ctr n =
  letExpr n $ \nVal ->
    let safeN = select (nVal .> 0) nVal 1
        w = randBits key ctr
        idx = castT (remT w (castT safeN :: Expr Word64)) :: Expr Int64
     in select (nVal .<= 0) 0 idx

-- | Draw a standard normal @N(0, 1)@ variate via Box-Muller transform.
randNormal01 :: Expr Word64 -> Expr Word64 -> Expr Double
randNormal01 key ctr =
  letExpr (randUniform01 key ctr) $ \u1Raw ->
    let u1 = select (u1Raw .< 1.0e-15) 1.0e-15 u1Raw
        u2 = randUniform01 (randSplitKey key (lit 0x9e3779b97f4a7c15)) ctr
     in sqrt ((-2.0) * log u1) * cos (2.0 * pi * u2)

-- | Draw a standard normal @N(0, 1)@ 'Float' variate via Box-Muller transform.
randNormal01F32 :: Expr Word64 -> Expr Word64 -> Expr Float
randNormal01F32 key ctr =
  letExpr (randUniform01F32 key ctr) $ \u1Raw ->
    let u1 = select (u1Raw .< 1.0e-7) 1.0e-7 u1Raw
        u2 = randUniform01F32 (randSplitKey key (lit 0x9e3779b97f4a7c15)) ctr
     in sqrt ((-2.0) * log u1) * cos (2.0 * pi * u2)

-- | Draw a pair of independent standard normal @N(0, 1)@ variates via Box-Muller.
randNormalPair01 :: Expr Word64 -> Expr Word64 -> (Expr Double, Expr Double)
randNormalPair01 key ctr =
  let u1Raw = randUniform01 key ctr
      u1 = select (u1Raw .< 1.0e-15) 1.0e-15 u1Raw
      u2 = randUniform01 (randSplitKey key (lit 0x9e3779b97f4a7c15)) ctr
      r = sqrt ((-2.0) * log u1)
      theta = 2.0 * pi * u2
   in (r * cos theta, r * sin theta)

-- | Draw a pair of independent standard normal @N(0, 1)@ 'Float' variates via Box-Muller.
randNormalPair01F32 :: Expr Word64 -> Expr Word64 -> (Expr Float, Expr Float)
randNormalPair01F32 key ctr =
  let u1Raw = randUniform01F32 key ctr
      u1 = select (u1Raw .< 1.0e-7) 1.0e-7 u1Raw
      u2 = randUniform01F32 (randSplitKey key (lit 0x9e3779b97f4a7c15)) ctr
      r = sqrt ((-2.0) * log u1)
      theta = 2.0 * pi * u2
   in (r * cos theta, r * sin theta)
