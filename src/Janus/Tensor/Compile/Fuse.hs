-- | Pre-ILP IR canonicalization, scoped-node lifting, and optic absorption
-- facade for @Janus.Tensor@.
--
-- Re-exports the decomposed pipeline stages from:
--
-- * "Janus.Tensor.Compile.Optic" — optic simplification and contraction iso absorption
-- * "Janus.Tensor.Compile.Lift" — Foil-scoped node lifting and local-@STRef@ inlining
-- * "Janus.Tensor.Compile.Canonicalize" — algebraic canonicalization and sparse/symbolic lowering
module Janus.Tensor.Compile.Fuse
  ( Lifted (..),
    liftScopedNodes,
    liftScopedNodesW,
    liftScopedNodesMulti,
    lowerSymbolicKernelContracts,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    alphaCanonicalizeMulti,
    absorbIsoOperand,
    simplifyReindex,
    simplifyApplyIso,
  )
where

import Janus.Tensor.Compile.Canonicalize
  ( canonicalizeForILP,
    canonicalizeMultiForILP,
    lowerSymbolicKernelContracts,
  )
import Janus.Tensor.Compile.Lift
  ( Lifted (..),
    liftScopedNodes,
    liftScopedNodesMulti,
    liftScopedNodesW,
  )
import Janus.Tensor.Compile.Optic
  ( absorbIsoOperand,
    simplifyApplyIso,
    simplifyReindex,
  )
import Janus.Tensor.IR (SomeRawNode)
import Janus.Tensor.Subst (alphaCanonMulti)

-- | Alias for Foil α-canonicalization ('alphaCanonMulti').
alphaCanonicalizeMulti :: [SomeRawNode] -> [SomeRawNode]
alphaCanonicalizeMulti = alphaCanonMulti
{-# INLINE alphaCanonicalizeMulti #-}
