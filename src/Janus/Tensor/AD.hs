{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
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
    module Janus.Tensor.AD.HKD,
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
    hvpF,
    vhp,
    vhpF,
    hvpRevOverRev,
    hvpRevOverRevF,
    hessian,
    hessianF,
    hessianDiag,
    hessianDiagF,
    laplacian,
    laplacianF,
    nthDeriv,
  )
where

import Control.Monad.State.Strict (State, evalState, get, put)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Algebra
import Janus.Tensor.AD.Checkpoint
import Janus.Tensor.AD.Forward
import Janus.Tensor.AD.HKD
import Janus.Tensor.AD.Implicit
import Janus.Tensor.AD.Inverse
import Janus.Tensor.AD.Laplacian
import Janus.Tensor.AD.Prim
import Janus.Tensor.AD.Reverse
import Janus.Tensor.AD.Types
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL (forIx, inputTab, ixOrd, lit, select, (!), (.==))
import Janus.Tensor.Foil (S (VoidS), emptyScope, nameOf, withFresh)
import Janus.Tensor.IR (Expr, RawIx (..), RawNode, ScalarCmpOp (..), Tab, buildNode, evalIxExpr, materialize, mkCmp, mkExprOpen, mkFor, mkIndex, mkLit, mkOrd, mkSelect)
import Janus.Tensor.Index (IxKind (..), IxSet (..), eqSIx, sixStaticSize)

-- | Forward-over-Reverse Hessian-vector product @H_f(x) * v@ in O(1) passes
-- over any structured 'ADArg'.
hvp ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  x ->
  x
hvp f x v = snd (jvp (grad f) x v)

-- | Direct 'FTraversable'-constrained 'hvp' on HKD records.
hvpF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal ->
  t ADVal
hvpF = hvp

-- | Reverse-over-Forward Hessian-vector product @H_f(x)^T * v = H_f(x) * v@
-- over any structured 'ADArg'.
vhp ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  x ->
  x
vhp f x v = grad (\t -> snd (jvpScalar f t v)) x

-- | Direct 'FTraversable'-constrained 'vhp' on HKD records.
vhpF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal ->
  t ADVal
vhpF = vhp

-- | Reverse-over-Reverse Hessian-vector product @d/dx (grad f(x) . v) = H_f(x) * v@
-- over any structured 'ADArg'.
hvpRevOverRev ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  x ->
  x
hvpRevOverRev f x v = snd (vjp (grad f) x v)

-- | Direct 'FTraversable'-constrained 'hvpRevOverRev' on HKD records.
hvpRevOverRevF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal ->
  t ADVal
hvpRevOverRevF = hvpRevOverRev

-- | Exact Hessian matrix @H[i, j] = d^2 f / (dx_i dx_j)@ via Forward-over-Reverse
-- @jacobianFwd (grad f)@.
hessian ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab (IxProd i i) (Expr a)
hessian f = jacobianFwd (grad f)

-- | Exact structured block Hessian @t (JacRow t)@ via Forward-over-Reverse
-- @jacobianFwdF (gradF f)@ for any 'FTraversable' HKD parameter record.
hessianF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t (JacRow t)
hessianF f = jacobianFwdF (gradF f)

-- | Diagonal of the Hessian @diag(H_f(x))@ over any structured 'ADArg'.
hessianDiag ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  (x -> Expr a) ->
  x ->
  x
hessianDiag f x =
  let used0 = adCollectInputNames x
      (symX, namedX) = adMkSymbolic "__ad_hd_x" used0 x
      inNms = map fst namedX
      replMap = Map.fromList namedX
      used1 = inNms <> used0
      gradSym = grad f symX
      gradBoxes = adToNodes gradSym
   in evalState (adTraverseTabs (diagLeaf used1 replMap) x) (zip inNms gradBoxes)
  where
    diagLeaf ::
      forall i s.
      (IxSet i, TensorScalar s, Floating s, Show s) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      Tab i (Expr s) ->
      State [(Text.Text, SomeRawNodeAny)] (Tab i (Expr s))
    diagLeaf used1 replMap _ = do
      pairs <- get
      case pairs of
        ((nmI, SomeRawNodeAny shG (gNode :: RawNode VoidS iG sG)) : rest) -> do
          put rest
          case (eqT @s @sG, eqSIx (six @i) shG) of
            (Just Refl, Just Refl) ->
              let shI = six @i
                  nmV = freshADInputName "__ad_hd_v" used1
                  vNode = buildNode (materialize (inputTab @i @s nmV))
                  (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny shI vNode)) gNode
                  dSym = substInputNodeHetero replMap d0
               in case sixStaticSize shI of
                    Just n ->
                      let oneHot c =
                            withFresh emptyScope $ \bv _ ->
                              mkFor shI bv (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf bv) shI)) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0)) :: RawNode VoidS i s
                          cols =
                            [ rawNodeToTab (substInputNodeHetero (Map.singleton nmV (SomeRawNodeAny shI (oneHot c))) dSym)
                              | c <- [0 .. n - 1]
                            ]
                       in pure $
                            forIx @i $ \ix ->
                              let iOrd = ixOrd ix
                               in foldr
                                    (\(c, colTab) acc -> select (iOrd .== lit (fromIntegral c :: Int64)) (colTab ! ix) acc)
                                    0
                                    (zip [0 :: Int ..] cols)
                    Nothing ->
                      pure $
                        forIx @i $ \ix ->
                          mkExprOpen $ \sc ->
                            let basis = tabToRawNode sc (forIx @i (\k -> select (ixOrd k .== ixOrd ix) (1 :: Expr s) 0))
                                col = substInputNodeOpen sc nmV shI basis dSym
                             in mkIndex col (evalIxExpr sc ix)
            _ -> error "hessianDiag: internal gradient leaf shape/scalar mismatch"
        [] -> error "hessianDiag: internal leaf count mismatch"

-- | Direct 'FTraversable'-constrained 'hessianDiag' on HKD records.
hessianDiagF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal
hessianDiagF = hessianDiag

-- | Fast single-pass Laplacian @Delta f(x) = tr(H_f(x))@ via Forward Laplacian
-- / DOF (<https://arxiv.org/abs/2402.09730>) over any structured 'ADArg'.
laplacian ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  (x -> Expr a) ->
  x ->
  Expr a
laplacian f x =
  let (_, _, lap) = forwardLaplacian f x
   in lap

-- | Direct 'FTraversable'-constrained 'laplacian' on HKD records.
laplacianF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  Expr a
laplacianF = laplacian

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
