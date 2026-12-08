{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | @Janus.Tensor.AD@: composable, higher-order automatic differentiation for
-- @Janus.Tensor@, uniting four complementary AD modes across every algebraic
-- and stateful construct in the Tensor DSL:
--
-- * **Forward Mode via Dual Numbers** ("Janus.Tensor.AD.Forward"): polymorphic
--   rank-2 scoped 'Dual' numbers and staged whole-tensor 'jvp' / 'jacobianFwd'.
-- * **Reverse Mode via Delimited Continuations** ("Janus.Tensor.AD.Reverse",
--   <https://arxiv.org/abs/1803.10228>): 'RevT' ('MonadTrans'), pure-'ST'
--   'RevM', staged 'vjp' / 'grad' / 'valueAndGrad' / 'jacobianRev' (with joint
--   multi-output runners & Checkmate MILP rematerialization), and polymorphic
--   'Rev' with benign rank-2 scoped continuation callbacks.
-- * **Forward-on-Laplacian & General Second-Order Differential Operators**
--   ("Janus.Tensor.AD.Laplacian", <https://arxiv.org/abs/2402.09730>):
--   single-pass 'forwardLaplacian', 'forwardDOF', 'DOFJet', and
--   'decomposeSymOperator' (@A = L^T D L@), composable with reverse-mode 'grad'.
-- * **Inverse Accumulation Mode** ("Janus.Tensor.AD.Inverse",
--   <https://arxiv.org/abs/2411.18786>): 'inverseJVP' (@J^{-1} v@),
--   'inverseVJP' (@J^{-T} v@), exact 'ihvp' (@H^{-1} v@ via inverse
--   accumulation of 'grad'), 'newtonStep', and matrix-free 'ihvpCG'.
-- * **Full Tensor DSL Coverage**: explicit & @O(sqrt T)@ scan checkpointing
--   ("Janus.Tensor.AD.Checkpoint"), 'TensorST', parallel Kogge-Stone monoid
--   accumulation, Dex 'AccumM', and commutative semiring tensor contractions.
module Janus.Tensor.AD
  ( -- * Re-exported Submodules
    module Janus.Tensor.AD.Types,
    module Janus.Tensor.AD.Algebra,
    module Janus.Tensor.AD.Checkpoint,
    module Janus.Tensor.AD.Forward,
    module Janus.Tensor.AD.Reverse,
    module Janus.Tensor.AD.Laplacian,
    module Janus.Tensor.AD.Inverse,
    module Janus.Tensor.AD.Prim,
    module Janus.Tensor.AD.Implicit,

    -- * Composable Higher-Order AD Combinators
    hvp,
    vhp,
    hvpRevOverRev,
    hessian,
    hessianDiag,
    laplacian,
    nthDeriv,
  )
where

import Janus.Tensor.AD.Algebra
import Janus.Tensor.AD.Checkpoint
import Janus.Tensor.AD.Forward
import Janus.Tensor.AD.Implicit
import Janus.Tensor.AD.Inverse
import Janus.Tensor.AD.Laplacian
import Janus.Tensor.AD.Prim
import Janus.Tensor.AD.Reverse
import Janus.Tensor.AD.Types
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL (IxExpr (IxPair), forIx, (!))
import Janus.Tensor.IR (Expr, Tab)
import Janus.Tensor.Index (IxKind (..), IxSet)

-- | Forward-over-Reverse Hessian-vector product @H_f(x) * v@ in O(1) passes.
hvp ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
hvp f x v = snd (jvp (grad f) x v)

-- | Reverse-over-Forward Hessian-vector product @H_f(x)^T * v = H_f(x) * v@.
vhp ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
vhp f x v = grad (\t -> snd (jvpScalar f t v)) x

-- | Reverse-over-Reverse Hessian-vector product @d/dx (grad f(x) . v) = H_f(x) * v@.
hvpRevOverRev ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
hvpRevOverRev f x v = snd (vjp (grad f) x v)

-- | Exact Hessian matrix @H[i, j] = d^2 f / (dx_i dx_j)@ via Forward-over-Reverse
-- @jacobianFwd (grad f)@.
hessian ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab (IxProd i i) (Expr a)
hessian f = jacobianFwd (grad f)

-- | Diagonal of the Hessian @diag(H_f(x))@.
hessianDiag ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
hessianDiag f x =
  let h = hessian f x
   in forIx @i (\ix -> h ! IxPair ix ix)

-- | Fast single-pass Laplacian @Delta f(x) = tr(H_f(x))@ via Forward Laplacian
-- / DOF (<https://arxiv.org/abs/2402.09730>).
laplacian ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Expr a
laplacian f x =
  let (_, _, lap) = forwardLaplacian f x
   in lap

-- | Exact @k@-th order scalar derivative @f^{(k)}(x)@ via iterated forward-mode AD.
nthDeriv ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Int ->
  (Expr a -> Expr a) ->
  Expr a ->
  Expr a
nthDeriv k f
  | k <= 0 = f
  | otherwise = nthDeriv (k - 1) (\x -> snd (jvpScalar1 f x 1))
