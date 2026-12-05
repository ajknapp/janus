{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | General, strongly-typed mechanism for defining new automatic
-- differentiation primitives across BOTH AD engines in @Janus.Tensor.AD@:
--
-- 1. **Staged Tensor IR AD Primitives** ('ADPrimSpec'):
--    * **Pure Tensor-DSL primitives** ('callADPrim', 'callADPrim2', 'customAD1',
--      'customAD1Scalar', 'customAD2', 'customAD2Scalar', 'customVJP1',
--      'customVJP2', 'customVJP2Scalar', 'customVJPWithResiduals'): wrap any
--      pure @Tab@/@Expr@ computation as an atomic AD boundary via 'NAnnotate'
--      (zero C/CUDA boilerplate, zero-copy in all backends, interior nodes
--      excluded from the reverse-mode AD tape).
--    * **Typed 'KernelPrimSpec' AD primitives** ('attachTypedKernelAD',
--      'attachKernelAD1', 'attachKernelAD2', 'attachKernelAD2Scalar'): attach
--      strongly-typed JVP, VJP, and optional second-order DOF rules to fused
--      CPU\/SIMD\/CUDA kernels with zero @SomeRawNodeAny@ / @eqT@ / @eqSIx@
--      boilerplate.
-- 2. **Polymorphic Value-Level AD Primitives** ('ADMode'):
--    * Unified typeclass lifting custom scalar-output and multi-output
--      primitives seamlessly across plain 'Double'/'Float', forward-mode 'Dual',
--      reverse-mode 'Rev' (recording strictly 1 scalar on 'RevTape' for
--      scalar-output primitives!), and arbitrary higher-order nesting
--      (@Dual s1 (Rev s2 Double)@, @Rev s1 (Dual s2 Double)@, @Rev s1 (Rev s2 Double)@).
--    * Includes 'invQuadFormPoly' / 'invQuadFormWithPoly', evaluating
--      @x^T A^{-1} x@ with strictly **1 scalar** recorded on 'RevTape'.
module Janus.Tensor.AD.Prim
  ( -- * Typed Heterogeneous IR Tensor Lists
    HShapesIx (..),

    -- * Staged Tensor IR Typed AD Primitive Specification
    ADPrimSpec (..),
    mkADPrimSpec,

    -- * Typed KernelPrimSpec AD Attachment (CPU / SIMD / CUDA Fused Primitives)
    attachTypedKernelAD,
    attachKernelAD1,
    attachKernelAD2,
    attachKernelAD2Scalar,

    -- * Pure Tensor-DSL Custom AD Primitives (Zero C/CUDA Boilerplate)
    callADPrim,
    callADPrim2,
    customAD1,
    customAD1Scalar,
    customAD2,
    customAD2Scalar,
    customVJP1,
    customVJP2,
    customVJP2Scalar,
    customVJPWithResiduals,

    -- * Polymorphic Value-Level AD Primitives (`ADMode`)
    ADMode (..),
    adPrim2Scalar,
  )
where

import Data.Functor.Product (Product (..))
import qualified Data.Kind as K
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Forward
  ( Dual (..),
    customPrimDual,
    customPrimDualScalar,
  )
import Janus.Tensor.AD.Reverse
  ( Rev (..),
    customPrimRev,
    customPrimRevScalar,
  )
import Janus.Tensor.AD.Types
  ( CustomKernelADRule (..),
    CustomKernelDOFRule (..),
    CustomNodeADCall (..),
    SomeRawNodeAny (..),
    attachKernelADRule,
    attachKernelDOFRule,
    computeCustomADCallId,
    mkCustomNodeADAttrs,
    rawNodeToTab,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..), OutIdx (..))
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxUnit),
    annotateTab,
    callKernelPrimOut,
    forIx,
    (!),
  )
import Janus.Tensor.IR (Expr, RawNode, Tab, buildNode, materialize, rawNodeShape)
import Janus.Tensor.Index (IxKind (..), IxSet (..), eqSIx)
import Janus.Tensor.Types (emptyPrimAttrs)

--------------------------------------------------------------------------------
-- 1. Typed Heterogeneous IR Tensor List Conversion (`HShapesIx`)
--------------------------------------------------------------------------------

-- | Witness that every @(shape, scalar)@ entry in a heterogeneous tensor list
-- satisfies 'IxSet' and 'TensorScalar', enabling automatic, type-safe
-- conversion between typed 'HNodesDSL' lists and existential @[SomeRawNodeAny]@.
class HShapesIx (specs :: [(IxKind, K.Type)]) where
  hShapesReify :: HShapes specs
  fromSomeRawNodes :: String -> [SomeRawNodeAny] -> HNodesDSL specs
  toSomeRawNodes :: HNodesDSL specs -> [SomeRawNodeAny]

instance HShapesIx '[] where
  hShapesReify = HSNil
  fromSomeRawNodes _ [] = HTNil
  fromSomeRawNodes lbl _ = error (lbl <> ": unexpected extra tensor arguments")
  toSomeRawNodes HTNil = []

instance (IxSet sh, TensorScalar a, HShapesIx rest) => HShapesIx ('(sh, a) ': rest) where
  hShapesReify = HSCons (six @sh) (hShapesReify @rest)
  fromSomeRawNodes lbl (SomeRawNodeAny sh' (n :: RawNode sh' b) : rest)
    | Just Refl <- eqT @a @b,
      Just Refl <- eqSIx (six @sh) sh' =
        HTCons (rawNodeToTab n) (fromSomeRawNodes @rest lbl rest)
    | otherwise =
        error (lbl <> ": tensor shape or scalar type mismatch")
  fromSomeRawNodes lbl [] = error (lbl <> ": too few tensor arguments")
  toSomeRawNodes (HTCons t rest) =
    let n = buildNode (materialize t)
     in SomeRawNodeAny (rawNodeShape n) n : toSomeRawNodes rest

--------------------------------------------------------------------------------
-- 2. Staged Tensor IR Typed AD Primitive Specification (`ADPrimSpec`)
--------------------------------------------------------------------------------

-- | Strongly-typed specification of a custom AD primitive over staged Tensor IR
-- tables, usable with BOTH fused 'KernelPrimSpec's ('attachTypedKernelAD') and
-- pure Tensor-DSL primitives ('callADPrim', 'callADPrim2').
data ADPrimSpec (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = ADPrimSpec
  { adpName :: !Text.Text,
    -- | Optional forward-mode JVP: @(primalIns, primalOuts, tangentIns) -> tangentOuts@.
    adpJVP :: !(Maybe (HNodesDSL inSpecs -> HNodesDSL outSpecs -> HNodesDSL inSpecs -> HNodesDSL outSpecs)),
    -- | Optional reverse-mode VJP: @(primalIns, primalOuts, outCotangents) -> inCotangents@.
    adpVJP :: !(Maybe (HNodesDSL inSpecs -> HNodesDSL outSpecs -> HNodesDSL outSpecs -> HNodesDSL inSpecs)),
    -- | Optional second-order Forward-Laplacian / DOF rule.
    adpDOF :: !(Maybe CustomKernelDOFRule)
  }

-- | Construct an 'ADPrimSpec' with typed JVP and VJP rules (and optional DOF
-- rule via record update).
mkADPrimSpec ::
  Text.Text ->
  (HNodesDSL inSpecs -> HNodesDSL outSpecs -> HNodesDSL inSpecs -> HNodesDSL outSpecs) ->
  (HNodesDSL inSpecs -> HNodesDSL outSpecs -> HNodesDSL outSpecs -> HNodesDSL inSpecs) ->
  ADPrimSpec inSpecs outSpecs
mkADPrimSpec nm jvpFn vjpFn =
  ADPrimSpec
    { adpName = nm,
      adpJVP = Just jvpFn,
      adpVJP = Just vjpFn,
      adpDOF = Nothing
    }

--------------------------------------------------------------------------------
-- 3. Typed `KernelPrimSpec` AD Attachment
--------------------------------------------------------------------------------

buildKernelOuts ::
  forall inSpecs outSpecs.
  KernelPrimSpec inSpecs outSpecs ->
  HNodesDSL inSpecs ->
  HNodesDSL outSpecs
buildKernelOuts spec pIns = go id (kpOutShapes spec)
  where
    go ::
      forall os.
      (forall sh a. OutIdx os sh a -> OutIdx outSpecs sh a) ->
      HShapes os ->
      HNodesDSL os
    go _ HSNil = HTNil
    go liftIdx (HSCons _ rest) =
      HTCons (callKernelPrimOut spec pIns (liftIdx OZ)) (go (liftIdx . OS) rest)

-- | Attach a strongly-typed 'ADPrimSpec' (JVP, VJP, and optional DOF rule) to
-- any single- or multi-output 'KernelPrimSpec', eliminating all manual
-- @SomeRawNodeAny@ / @eqT@ / @eqSIx@ unpacking boilerplate.
attachTypedKernelAD ::
  forall inSpecs outSpecs.
  (HShapesIx inSpecs, HShapesIx outSpecs) =>
  ADPrimSpec inSpecs outSpecs ->
  KernelPrimSpec inSpecs outSpecs ->
  KernelPrimSpec inSpecs outSpecs
attachTypedKernelAD adSpec baseSpec = specWithAD
  where
    lbl = Text.unpack (adpName adSpec)
    kRule =
      CustomKernelADRule
        { ckadJVP = \pInsRaw dInsRaw ->
            case adpJVP adSpec of
              Just jvpFn ->
                let pIns = fromSomeRawNodes @inSpecs (lbl <> "(JVP primalIns)") pInsRaw
                    dIns = fromSomeRawNodes @inSpecs (lbl <> "(JVP tangentIns)") dInsRaw
                    pOuts = buildKernelOuts specWithAD pIns
                 in toSomeRawNodes (jvpFn pIns pOuts dIns)
              Nothing ->
                error ("attachTypedKernelAD: " <> lbl <> " has no JVP rule"),
          ckadVJP = \pInsRaw outCotsRaw ->
            case adpVJP adSpec of
              Just vjpFn ->
                let pIns = fromSomeRawNodes @inSpecs (lbl <> "(VJP primalIns)") pInsRaw
                    outCots = fromSomeRawNodes @outSpecs (lbl <> "(VJP outCots)") outCotsRaw
                    pOuts = buildKernelOuts specWithAD pIns
                 in toSomeRawNodes (vjpFn pIns pOuts outCots)
              Nothing ->
                error ("attachTypedKernelAD: " <> lbl <> " has no VJP rule")
        }
    spec1 = attachKernelADRule kRule baseSpec
    specWithAD = case adpDOF adSpec of
      Just dofRule -> attachKernelDOFRule dofRule spec1
      Nothing -> spec1

-- | Attach typed JVP + VJP rules to a 1-input, 1-output 'KernelPrimSpec'.
attachKernelAD1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, TensorScalar b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  KernelPrimSpec '[ '(i, a)] '[ '(o, b)] ->
  KernelPrimSpec '[ '(i, a)] '[ '(o, b)]
attachKernelAD1 nm jvpFn vjpFn =
  attachTypedKernelAD
    ( mkADPrimSpec
        nm
        (\(HTCons x HTNil) (HTCons y HTNil) (HTCons dx HTNil) -> HTCons (jvpFn x y dx) HTNil)
        (\(HTCons x HTNil) (HTCons y HTNil) (HTCons barY HTNil) -> HTCons (vjpFn x y barY) HTNil)
    )

-- | Attach typed JVP + VJP rules to a 2-input, 1-output 'KernelPrimSpec'.
attachKernelAD2 ::
  forall i1 i2 o a1 a2 b.
  (IxSet i1, IxSet i2, IxSet o, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(o, b)] ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(o, b)]
attachKernelAD2 nm jvpFn vjpFn =
  attachTypedKernelAD
    ( mkADPrimSpec
        nm
        ( \(HTCons x1 (HTCons x2 HTNil)) (HTCons y HTNil) (HTCons dx1 (HTCons dx2 HTNil)) ->
            HTCons (jvpFn x1 x2 y dx1 dx2) HTNil
        )
        ( \(HTCons x1 (HTCons x2 HTNil)) (HTCons y HTNil) (HTCons barY HTNil) ->
            let (b1, b2) = vjpFn x1 x2 y barY
             in HTCons b1 (HTCons b2 HTNil)
        )
    )

-- | Attach typed JVP + VJP rules (and optional DOF rule) to a 2-input,
-- scalar-output ('IxUnit') 'KernelPrimSpec'.
attachKernelAD2Scalar ::
  forall i1 i2 a1 a2 b.
  (IxSet i1, IxSet i2, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Maybe CustomKernelDOFRule ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(IxUnit, b)] ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(IxUnit, b)]
attachKernelAD2Scalar nm jvpFn vjpFn mDOF =
  attachTypedKernelAD
    ( ( mkADPrimSpec
          nm
          ( \(HTCons x1 (HTCons x2 HTNil)) (HTCons y HTNil) (HTCons dx1 (HTCons dx2 HTNil)) ->
              HTCons (forIx @IxUnit (\_ -> jvpFn x1 x2 (y ! IxUnit) dx1 dx2)) HTNil
          )
          ( \(HTCons x1 (HTCons x2 HTNil)) (HTCons y HTNil) (HTCons barY HTNil) ->
              let (b1, b2) = vjpFn x1 x2 (y ! IxUnit) (barY ! IxUnit)
               in HTCons b1 (HTCons b2 HTNil)
          )
      )
        { adpDOF = mDOF }
    )

--------------------------------------------------------------------------------
-- 4. Pure Tensor-DSL Custom AD Primitives (`NAnnotate` Atomic Boundaries)
--------------------------------------------------------------------------------

buildCustomCall ::
  forall inSpecs outSpecs.
  (HShapesIx inSpecs, HShapesIx outSpecs) =>
  ADPrimSpec inSpecs outSpecs ->
  HNodesDSL inSpecs ->
  HNodesDSL outSpecs ->
  CustomNodeADCall
buildCustomCall spec inTabs outTabs =
  let lbl = Text.unpack (adpName spec)
      inBoxes = toSomeRawNodes inTabs
      outBoxes = toSomeRawNodes outTabs
      cid = computeCustomADCallId (adpName spec) inBoxes (length outBoxes)
      jvpWrapped = fmap (\jvpFn pInsRaw pOutsRaw dInsRaw ->
        let pIns = fromSomeRawNodes @inSpecs (lbl <> "(JVP primalIns)") pInsRaw
            pOuts = fromSomeRawNodes @outSpecs (lbl <> "(JVP primalOuts)") pOutsRaw
            dIns = fromSomeRawNodes @inSpecs (lbl <> "(JVP tangentIns)") dInsRaw
         in toSomeRawNodes (jvpFn pIns pOuts dIns)) (adpJVP spec)
      vjpWrapped = fmap (\vjpFn pInsRaw pOutsRaw outCotsRaw ->
        let pIns = fromSomeRawNodes @inSpecs (lbl <> "(VJP primalIns)") pInsRaw
            pOuts = fromSomeRawNodes @outSpecs (lbl <> "(VJP primalOuts)") pOutsRaw
            outCots = fromSomeRawNodes @outSpecs (lbl <> "(VJP outCots)") outCotsRaw
         in toSomeRawNodes (vjpFn pIns pOuts outCots)) (adpVJP spec)
   in CustomNodeADCall
        { cnacId = cid,
          cnacName = adpName spec,
          cnacInputs = inBoxes,
          cnacOutputs = outBoxes,
          cnacJVP = jvpWrapped,
          cnacVJP = vjpWrapped,
          cnacDOF = adpDOF spec
        }

-- | Invoke a single-output pure Tensor-DSL custom AD primitive.
--
-- During compilation, the primitive is transparent (zero-copy alias to its
-- primal body). During AD, forward/reverse/DOF engines treat it atomically over
-- the declared @inTabs@, never expanding its internal primal subgraph onto the
-- reverse-mode AD tape.
callADPrim ::
  forall inSpecs outSh b.
  (HShapesIx inSpecs, IxSet outSh, TensorScalar b) =>
  ADPrimSpec inSpecs '[ '(outSh, b)] ->
  (HNodesDSL inSpecs -> Tab outSh (Expr b)) ->
  HNodesDSL inSpecs ->
  Tab outSh (Expr b)
callADPrim spec primalFn inTabs =
  let outTab = primalFn inTabs
      call = buildCustomCall spec inTabs (HTCons outTab HTNil)
   in annotateTab (mkCustomNodeADAttrs call 0 emptyPrimAttrs) outTab

-- | Invoke a 2-output pure Tensor-DSL custom AD primitive backed by one shared
-- 'CustomNodeADCall' (VJP fires once after both output cotangents accumulate;
-- JVP fires once and caches both tangent outputs).
callADPrim2 ::
  forall inSpecs sh1 b1 sh2 b2.
  (HShapesIx inSpecs, IxSet sh1, TensorScalar b1, IxSet sh2, TensorScalar b2) =>
  ADPrimSpec inSpecs '[ '(sh1, b1), '(sh2, b2)] ->
  (HNodesDSL inSpecs -> (Tab sh1 (Expr b1), Tab sh2 (Expr b2))) ->
  HNodesDSL inSpecs ->
  (Tab sh1 (Expr b1), Tab sh2 (Expr b2))
callADPrim2 spec primalFn inTabs =
  let (o1, o2) = primalFn inTabs
      call = buildCustomCall spec inTabs (HTCons o1 (HTCons o2 HTNil))
   in ( annotateTab (mkCustomNodeADAttrs call 0 emptyPrimAttrs) o1,
        annotateTab (mkCustomNodeADAttrs call 1 emptyPrimAttrs) o2
      )

-- | 1-input, 1-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, TensorScalar b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
customAD1 nm primalFn jvpFn vjpFn x =
  callADPrim
    ( mkADPrimSpec
        nm
        (\(HTCons px HTNil) (HTCons py HTNil) (HTCons dx HTNil) -> HTCons (jvpFn px py dx) HTNil)
        (\(HTCons px HTNil) (HTCons py HTNil) (HTCons barY HTNil) -> HTCons (vjpFn px py barY) HTNil)
    )
    (\(HTCons px HTNil) -> primalFn px)
    (HTCons x HTNil)

-- | 1-input, scalar-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD1Scalar ::
  forall i a b.
  (IxSet i, TensorScalar a, TensorScalar b) =>
  Text.Text ->
  (Tab i (Expr a) -> Expr b) ->
  (Tab i (Expr a) -> Expr b -> Tab i (Expr a) -> Expr b) ->
  (Tab i (Expr a) -> Expr b -> Expr b -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Expr b
customAD1Scalar nm primalFn jvpFn vjpFn x =
  let yTab =
        customAD1
          nm
          (\px -> forIx @IxUnit (\_ -> primalFn px))
          (\px py dx -> forIx @IxUnit (\_ -> jvpFn px (py ! IxUnit) dx))
          (\px py barY -> vjpFn px (py ! IxUnit) (barY ! IxUnit))
          x
   in yTab ! IxUnit

-- | 2-input, 1-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD2 ::
  forall i1 i2 o a1 a2 b.
  (IxSet i1, IxSet i2, IxSet o, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
customAD2 nm primalFn jvpFn vjpFn x1 x2 =
  callADPrim
    ( mkADPrimSpec
        nm
        ( \(HTCons px1 (HTCons px2 HTNil)) (HTCons py HTNil) (HTCons dx1 (HTCons dx2 HTNil)) ->
            HTCons (jvpFn px1 px2 py dx1 dx2) HTNil
        )
        ( \(HTCons px1 (HTCons px2 HTNil)) (HTCons py HTNil) (HTCons barY HTNil) ->
            let (b1, b2) = vjpFn px1 px2 py barY
             in HTCons b1 (HTCons b2 HTNil)
        )
    )
    (\(HTCons px1 (HTCons px2 HTNil)) -> primalFn px1 px2)
    (HTCons x1 (HTCons x2 HTNil))

-- | 2-input, scalar-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD2Scalar ::
  forall i1 i2 a1 a2 b.
  (IxSet i1, IxSet i2, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
customAD2Scalar nm primalFn jvpFn vjpFn x1 x2 =
  let yTab =
        customAD2
          nm
          (\px1 px2 -> forIx @IxUnit (\_ -> primalFn px1 px2))
          (\px1 px2 py dx1 dx2 -> forIx @IxUnit (\_ -> jvpFn px1 px2 (py ! IxUnit) dx1 dx2))
          (\px1 px2 py barY -> vjpFn px1 px2 (py ! IxUnit) (barY ! IxUnit))
          x1
          x2
   in yTab ! IxUnit

-- | 1-input, 1-output VJP-only custom AD primitive (forward-mode JVP falls back
-- to differentiating the primal body automatically).
customVJP1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, TensorScalar b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
customVJP1 nm primalFn vjpFn x =
  callADPrim
    ( ADPrimSpec
        { adpName = nm,
          adpJVP = Nothing,
          adpVJP = Just (\(HTCons px HTNil) (HTCons py HTNil) (HTCons barY HTNil) -> HTCons (vjpFn px py barY) HTNil),
          adpDOF = Nothing
        }
    )
    (\(HTCons px HTNil) -> primalFn px)
    (HTCons x HTNil)

-- | 2-input, 1-output VJP-only custom AD primitive.
customVJP2 ::
  forall i1 i2 o a1 a2 b.
  (IxSet i1, IxSet i2, IxSet o, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
customVJP2 nm primalFn vjpFn x1 x2 =
  callADPrim
    ( ADPrimSpec
        { adpName = nm,
          adpJVP = Nothing,
          adpVJP =
            Just
              ( \(HTCons px1 (HTCons px2 HTNil)) (HTCons py HTNil) (HTCons barY HTNil) ->
                  let (b1, b2) = vjpFn px1 px2 py barY
                   in HTCons b1 (HTCons b2 HTNil)
              ),
          adpDOF = Nothing
        }
    )
    (\(HTCons px1 (HTCons px2 HTNil)) -> primalFn px1 px2)
    (HTCons x1 (HTCons x2 HTNil))

-- | 2-input, scalar-output VJP-only custom AD primitive.
customVJP2Scalar ::
  forall i1 i2 a1 a2 b.
  (IxSet i1, IxSet i2, TensorScalar a1, TensorScalar a2, TensorScalar b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
customVJP2Scalar nm primalFn vjpFn x1 x2 =
  let yTab =
        customVJP2
          nm
          (\px1 px2 -> forIx @IxUnit (\_ -> primalFn px1 px2))
          (\px1 px2 py barY -> vjpFn px1 px2 (py ! IxUnit) (barY ! IxUnit))
          x1
          x2
   in yTab ! IxUnit

-- | JAX @custom_vjp@-style primitive with explicit forward residual control:
--
-- * @fwd x@ produces @(output, residual)@.
-- * Forward-only evaluation drops @residual@ as dead code.
-- * Reverse-mode AD passes @(residual, barOutput)@ into @bwd@ while keeping the
--   primal computation atomic on the AD tape (supporting higher-order AD via
--   'substInputNode' rewriting both outputs).
customVJPWithResiduals ::
  forall i o r a b c.
  (IxSet i, IxSet o, IxSet r, TensorScalar a, TensorScalar b, TensorScalar c) =>
  Text.Text ->
  (Tab i (Expr a) -> (Tab o (Expr b), Tab r (Expr c))) ->
  (Tab r (Expr c) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
customVJPWithResiduals nm fwdFn bwdFn x =
  let (outTab, _) =
        callADPrim2
          ( ADPrimSpec
              { adpName = nm,
                adpJVP = Nothing,
                adpVJP =
                  Just
                    ( \_ (HTCons _ (HTCons res HTNil)) (HTCons barOut (HTCons _ HTNil)) ->
                        HTCons (bwdFn res barOut) HTNil
                    ),
                adpDOF = Nothing
              }
          )
          (\(HTCons px HTNil) -> fwdFn px)
          (HTCons x HTNil)
   in outTab

--------------------------------------------------------------------------------
-- 5. Polymorphic Value-Level AD Primitives (`ADMode`) & `invQuadFormPoly`
--------------------------------------------------------------------------------

-- | Unified polymorphic AD mode class supporting custom primitives across plain
-- scalars ('Double', 'Float'), forward-mode 'Dual', reverse-mode 'Rev', and
-- arbitrary higher-order nesting (@Dual s1 (Rev s2 Double)@,
-- @Rev s1 (Dual s2 Double)@, @Rev s1 (Rev s2 Double)@).
class (Floating a) => ADMode a where
  -- | Lift a scalar-output custom AD primitive @(primal, jvp, vjp)@ into mode @a@.
  -- Under 'Rev s a', evaluates @fwd@ on plain primals and records strictly ONE
  -- scalar ('RevVar') and ONE callback on 'RevTape'.
  adPrimScalar ::
    (Traversable f) =>
    (forall b. (ADMode b) => f b -> b) ->
    (forall b. (ADMode b) => f b -> b -> f b -> b) ->
    (forall b. (ADMode b) => f b -> b -> b -> f b) ->
    f a ->
    a

  -- | Lift a multi-output custom AD primitive @(primal, jvp, vjp)@ into mode @a@.
  adPrim ::
    (Traversable f, Traversable g) =>
    (forall b. (ADMode b) => f b -> g b) ->
    (forall b. (ADMode b) => f b -> g b -> f b -> g b) ->
    (forall b. (ADMode b) => f b -> g b -> g b -> f b) ->
    f a ->
    g a

instance ADMode Double where
  adPrimScalar fwd _ _ = fwd
  adPrim fwd _ _ = fwd

instance ADMode Float where
  adPrimScalar fwd _ _ = fwd
  adPrim fwd _ _ = fwd

instance (ADMode a) => ADMode (Dual s a) where
  adPrimScalar fwd jvpFn _ = customPrimDualScalar fwd jvpFn
  adPrim fwd jvpFn _ = customPrimDual fwd jvpFn

instance (ADMode a) => ADMode (Rev s a) where
  adPrimScalar fwd _ vjpFn = customPrimRevScalar fwd vjpFn
  adPrim fwd _ vjpFn = customPrimRev fwd vjpFn

-- | Two-container scalar-output custom AD primitive over any 'ADMode' (plain
-- scalar, 'Dual', 'Rev', or nested higher-order AD).
adPrim2Scalar ::
  (ADMode a, Traversable f, Traversable g) =>
  (forall b. (ADMode b) => f b -> g b -> b) ->
  (forall b. (ADMode b) => f b -> g b -> b -> f b -> g b -> b) ->
  (forall b. (ADMode b) => f b -> g b -> b -> b -> (f b, g b)) ->
  f a ->
  g a ->
  a
adPrim2Scalar fwd jvpFn vjpFn xs ys =
  adPrimScalar
    (\(Pair a b) -> fwd a b)
    (\(Pair a b) out (Pair da db) -> jvpFn a b out da db)
    (\(Pair a b) out dz -> let (ba, bb) = vjpFn a b out dz in Pair ba bb)
    (Pair xs ys)
