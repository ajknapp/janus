{-# LANGUAGE DataKinds #-}

-- | Re-exports core counter-based PRNG primitives ('ScalarPrimSpec') and
-- combinators from "Janus.Tensor.PRNG".
module Janus.Examples.Common.PRNG
  ( splitMix64Prim,
    threefryHash2Prim,
    splitKeyPrim,
    randUniform01Prim,
    randBits,
    randSplitKey,
    randUniform01,
    randIndex,
    randNormal01,
    randNormalPair01,
    ScalarPrimSpec,
  )
where

import Janus.Tensor.Custom (ScalarPrimSpec)
import Janus.Tensor.PRNG
  ( randBits,
    randIndex,
    randNormal01,
    randNormalPair01,
    randSplitKey,
    randUniform01,
    randUniform01Prim,
    splitKeyPrim,
    splitMix64Prim,
    threefryHash2Prim,
  )
