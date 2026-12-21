{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | General, strongly-typed mechanism for defining new automatic
-- differentiation primitives across BOTH AD engines in @Janus.Tensor.AD@:
--
-- 1. **Staged Tensor IR AD Primitives** ('ADPrimSpec', 'customAD', 'customVJP'):
--    * **Pure Tensor-DSL primitives** ('callADPrim', 'customAD', 'customVJP',
--      'customAD1', 'customAD1Scalar', 'customAD2', 'customAD2Scalar',
--      'customVJP1', 'customVJP2', 'customVJP2Scalar', 'customVJPWithResiduals'):
--      wrap any pure function @x -> y@ over plain 'ADArg' types ('Tab', 'Expr',
--      '(:&:)', tuples, or 'GHC.Generics.Generic' records) as an atomic AD
--      boundary via 'NAnnotate' (zero C/CUDA boilerplate, zero-copy in all
--      backends, interior nodes excluded from the reverse-mode AD tape).
--    * **Typed 'KernelPrimSpec' AD primitives** ('attachTypedKernelAD',
--      'attachKernelAD1', 'attachKernelAD2', 'attachKernelAD2Scalar'): attach
--      strongly-typed JVP, VJP, and optional second-order DOF rules to fused
--      CPU\/SIMD\/CUDA kernels with zero @SomeRawNodeAny@ / @eqT@ / @eqSIx@
--      boilerplate.
-- 2. **Polymorphic Value-Level AD Primitives** ('ADMode'):
--    * Unified typeclass lifting custom scalar-output and multi-output
--      primitives seamlessly across plain 'Double'/'Float', forward-mode 'Dual',
--      reverse-mode 'Rev', and arbitrary higher-order nesting.
module Janus.Tensor.AD.Prim
  ( -- * Typed Staged AD Primitive Shape Helpers
    LiftGrad,
    ADDOFArg (..),
    KernelADArg (..),

    -- * Staged Tensor IR Typed AD Primitive Specification
    ADPrimSpec (..),
    TypedDOFRule (..),
    mkADPrimSpec,
    compileTypedDOFRule,
    withTypedDOF,

    -- * Structured Partial AD Helpers (`jvpAt`, `vjpAt`, `dofAt`)
    jvpAt,
    vjpAt,
    dofAt,

    -- * Typed KernelPrimSpec AD Attachment (CPU / SIMD / CUDA Fused Primitives)
    attachTypedKernelAD,
    attachKernelAD1,
    attachKernelAD2,
    attachKernelAD2Scalar,

    -- * Pure Tensor-DSL Custom AD Primitives (Zero C/CUDA Boilerplate)
    callADPrim,
    callKernelADRule1,
    callKernelADRule2,
    customAD,
    customVJP,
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

import Control.Monad.State.Strict (State, evalState, get, put)
import Data.Functor.Product (Product (..))
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Forward
  ( Dual (..),
    adCollectInputNames,
    adSubstInputs,
    collectInputNamesNode,
    customPrimDual,
    customPrimDualScalar,
    jvpMultiNodeHetero,
    substInputNodeHetero,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    adExtractGrads,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Laplacian (DOFInputSeed (..), DOFTripleNode (..), dofNode)
import Janus.Tensor.AD.Reverse
  ( Rev (..),
    customPrimRev,
    customPrimRevScalar,
    vjpMultiNodeHeteroWith,
  )
import Janus.Tensor.AD.Types
  ( CustomKernelADRule (..),
    CustomKernelDOFRule (..),
    CustomNodeADCall (..),
    SomeRawNodeAny (..),
    attachKernelADRule,
    attachKernelDOFRule,
    computeCustomADCallId,
    defaultADConfig,
    mkCustomNodeADAttrs,
    rawNodeToTab,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Custom (KernelPrimSpec, OutIdx (..))
import Janus.Tensor.Types (emptyPrimAttrs)
import Janus.Tensor.DSL
  ( (:&:) (..),
    IxExpr (IxPair, IxUnit),
    KernelArgSpecs,
    KernelArgs,
    annotateTab,
    callKernelPrimOut,
    forIx,
    (!),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (Expr, RawNode, Tab, buildNode, materialize)
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx (SIxProd, SIxUnit), eqSIx)

--------------------------------------------------------------------------------
-- 1. Typed Grad-Lifting & Static Shape Reconstruction (`LiftGrad`, `ADDOFArg`, `KernelADArg`)
--------------------------------------------------------------------------------

-- | Lift every differentiable tensor leaf of @x@ to its @r@-directional
-- first-order gradient shape (@Tab (IxProd r sh) (Expr a)@ for @Tab sh (Expr a)@,
-- @Tab r (Expr a)@ for scalar @Expr a@) in Forward Laplacian \/ DOF.
type family LiftGrad (r :: IxKind) (x :: K.Type) :: K.Type where
  LiftGrad _ () = ()
  LiftGrad r (Tab sh (Expr a)) = Tab (IxProd r sh) (Expr a)
  LiftGrad r (Expr a) = Tab r (Expr a)
  LiftGrad r (a :&: b) = LiftGrad r a :&: LiftGrad r b
  LiftGrad r (a, b) = (LiftGrad r a, LiftGrad r b)
  LiftGrad r (a, b, c) = (LiftGrad r a, LiftGrad r b, LiftGrad r c)
  LiftGrad r (a, b, c, d) = (LiftGrad r a, LiftGrad r b, LiftGrad r c, LiftGrad r d)
  LiftGrad r (a, b, c, d, e) = (LiftGrad r a, LiftGrad r b, LiftGrad r c, LiftGrad r d, LiftGrad r e)

-- | Class of statically-shaped 'ADArg's supporting typed second-order
-- Forward-Laplacian \/ DOF rules ('TypedDOFRule', 'dofAt', 'withTypedDOF').
class (ADArg x) => ADDOFArg (x :: K.Type) where
  adFromNodesStatic :: String -> [SomeRawNodeAny] -> (x, [SomeRawNodeAny])
  adFromNodesGradStatic :: (IxSet r) => Proxy r -> String -> [SomeRawNodeAny] -> (LiftGrad r x, [SomeRawNodeAny])
  adToNodesGrad :: (IxSet r) => Proxy r -> LiftGrad r x -> [SomeRawNodeAny]
  adMkDOFSeedMap ::
    (IxSet r, TensorScalar a) =>
    Proxy r ->
    [Text.Text] ->
    LiftGrad r x ->
    x ->
    (Map.Map Text.Text (DOFInputSeed r a), [Text.Text])

adFromNodesExact :: forall x. (ADDOFArg x) => String -> [SomeRawNodeAny] -> x
adFromNodesExact lbl ns =
  case adFromNodesStatic @x lbl ns of
    (x, []) -> x
    (_, _ : _) -> error (lbl <> ": unexpected extra tensor arguments")

adFromNodesGradExact :: forall x r. (ADDOFArg x, IxSet r) => Proxy r -> String -> [SomeRawNodeAny] -> LiftGrad r x
adFromNodesGradExact pr lbl ns =
  case adFromNodesGradStatic @x pr lbl ns of
    (gx, []) -> gx
    (_, _ : _) -> error (lbl <> ": unexpected extra gradient tensor arguments")

instance ADDOFArg () where
  adFromNodesStatic _ ns = ((), ns)
  adFromNodesGradStatic _ _ ns = ((), ns)
  adToNodesGrad _ () = []
  adMkDOFSeedMap _ nms () () = (Map.empty, nms)

instance (IxSet sh, TensorScalar a, Floating a, Show a) => ADDOFArg (Tab sh (Expr a)) where
  adFromNodesStatic lbl (SomeRawNodeAny sh' (n :: RawNode VoidS sh' b) : rest)
    | Just Refl <- eqT @a @b,
      Just Refl <- eqSIx (six @sh) sh' =
        (rawNodeToTab n, rest)
    | otherwise =
        error (lbl <> ": tensor shape or scalar type mismatch")
  adFromNodesStatic lbl [] = error (lbl <> ": too few tensor arguments")

  adFromNodesGradStatic (_ :: Proxy r) lbl (SomeRawNodeAny sh' (n :: RawNode VoidS sh' b) : rest)
    | Just Refl <- eqT @a @b,
      Just Refl <- eqSIx (SIxProd (six @r) (six @sh)) sh' =
        (rawNodeToTab n, rest)
    | otherwise =
        error (lbl <> ": gradient tensor shape or scalar type mismatch")
  adFromNodesGradStatic _ lbl [] = error (lbl <> ": too few gradient tensor arguments")

  adToNodesGrad (_ :: Proxy r) t =
    let n = buildNode (materialize t)
     in [SomeRawNodeAny (SIxProd (six @r) (six @sh)) n]

  adMkDOFSeedMap ::
    forall r c.
    (IxSet r, TensorScalar c) =>
    Proxy r ->
    [Text.Text] ->
    Tab (IxProd r sh) (Expr a) ->
    Tab sh (Expr a) ->
    (Map.Map Text.Text (DOFInputSeed r c), [Text.Text])
  adMkDOFSeedMap _ (nm : rest) gTab sTab =
    case eqT @a @c of
      Just Refl ->
        ( Map.singleton
            nm
            (DOFInputSeed (six @sh) (buildNode (materialize gTab)) (buildNode (materialize sTab))),
          rest
        )
      Nothing -> (Map.empty, rest)
  adMkDOFSeedMap _ [] _ _ = (Map.empty, [])

instance (TensorScalar a, Floating a, Show a) => ADDOFArg (Expr a) where
  adFromNodesStatic lbl (SomeRawNodeAny sh' (n :: RawNode VoidS sh' b) : rest)
    | Just Refl <- eqT @a @b,
      Just Refl <- eqSIx SIxUnit sh' =
        (rawNodeToTab n ! IxUnit, rest)
    | otherwise =
        error (lbl <> ": scalar shape or type mismatch")
  adFromNodesStatic lbl [] = error (lbl <> ": too few scalar arguments")

  adFromNodesGradStatic (_ :: Proxy r) lbl (SomeRawNodeAny sh' (n :: RawNode VoidS sh' b) : rest)
    | Just Refl <- eqT @a @b,
      Just Refl <- eqSIx (SIxProd (six @r) SIxUnit) sh' =
        let gTab = rawNodeToTab n
         in (forIx @r (\k -> gTab ! IxPair k IxUnit), rest)
    | otherwise =
        error (lbl <> ": scalar gradient shape or type mismatch")
  adFromNodesGradStatic _ lbl [] = error (lbl <> ": too few scalar gradient arguments")

  adToNodesGrad (_ :: Proxy r) t =
    let tProd = forIx @(IxProd r IxUnit) (\(IxPair k _) -> t ! k)
        n = buildNode (materialize tProd)
     in [SomeRawNodeAny (SIxProd (six @r) SIxUnit) n]

  adMkDOFSeedMap ::
    forall r c.
    (IxSet r, TensorScalar c) =>
    Proxy r ->
    [Text.Text] ->
    Tab r (Expr a) ->
    Expr a ->
    (Map.Map Text.Text (DOFInputSeed r c), [Text.Text])
  adMkDOFSeedMap _ (nm : rest) gTab sExpr =
    case eqT @a @c of
      Just Refl ->
        let gProd = forIx @(IxProd r IxUnit) (\(IxPair k _) -> gTab ! k)
            sTab = forIx @IxUnit (const sExpr)
         in ( Map.singleton
                nm
                (DOFInputSeed SIxUnit (buildNode (materialize gProd)) (buildNode (materialize sTab))),
              rest
            )
      Nothing -> (Map.empty, rest)
  adMkDOFSeedMap _ [] _ _ = (Map.empty, [])

instance (ADDOFArg a, ADDOFArg b) => ADDOFArg (a :&: b) where
  adFromNodesStatic lbl ns0 =
    let (a, ns1) = adFromNodesStatic @a lbl ns0
        (b, ns2) = adFromNodesStatic @b lbl ns1
     in (a :&: b, ns2)
  adFromNodesGradStatic pr lbl ns0 =
    let (ga, ns1) = adFromNodesGradStatic @a pr lbl ns0
        (gb, ns2) = adFromNodesGradStatic @b pr lbl ns1
     in (ga :&: gb, ns2)
  adToNodesGrad pr (ga :&: gb) = adToNodesGrad @a pr ga <> adToNodesGrad @b pr gb
  adMkDOFSeedMap pr nms0 (ga :&: gb) (sa :&: sb) =
    let (m1, nms1) = adMkDOFSeedMap @a pr nms0 ga sa
        (m2, nms2) = adMkDOFSeedMap @b pr nms1 gb sb
     in (Map.union m1 m2, nms2)

instance (ADDOFArg a, ADDOFArg b) => ADDOFArg (a, b) where
  adFromNodesStatic lbl ns0 =
    let (a, ns1) = adFromNodesStatic @a lbl ns0
        (b, ns2) = adFromNodesStatic @b lbl ns1
     in ((a, b), ns2)
  adFromNodesGradStatic pr lbl ns0 =
    let (ga, ns1) = adFromNodesGradStatic @a pr lbl ns0
        (gb, ns2) = adFromNodesGradStatic @b pr lbl ns1
     in ((ga, gb), ns2)
  adToNodesGrad pr (ga, gb) = adToNodesGrad @a pr ga <> adToNodesGrad @b pr gb
  adMkDOFSeedMap pr nms0 (ga, gb) (sa, sb) =
    let (m1, nms1) = adMkDOFSeedMap @a pr nms0 ga sa
        (m2, nms2) = adMkDOFSeedMap @b pr nms1 gb sb
     in (Map.union m1 m2, nms2)

instance (ADDOFArg a, ADDOFArg b, ADDOFArg c) => ADDOFArg (a, b, c) where
  adFromNodesStatic lbl ns0 =
    let (a, ns1) = adFromNodesStatic @a lbl ns0
        ((b, c), ns2) = adFromNodesStatic @(b, c) lbl ns1
     in ((a, b, c), ns2)
  adFromNodesGradStatic pr lbl ns0 =
    let (ga, ns1) = adFromNodesGradStatic @a pr lbl ns0
        ((gb, gc), ns2) = adFromNodesGradStatic @(b, c) pr lbl ns1
     in ((ga, gb, gc), ns2)
  adToNodesGrad pr (ga, gb, gc) = adToNodesGrad @a pr ga <> adToNodesGrad @(b, c) pr (gb, gc)
  adMkDOFSeedMap pr nms0 (ga, gb, gc) (sa, sb, sc) =
    let (m1, nms1) = adMkDOFSeedMap @a pr nms0 ga sa
        (m2, nms2) = adMkDOFSeedMap @(b, c) pr nms1 (gb, gc) (sb, sc)
     in (Map.union m1 m2, nms2)

instance (ADDOFArg a, ADDOFArg b, ADDOFArg c, ADDOFArg d) => ADDOFArg (a, b, c, d) where
  adFromNodesStatic lbl ns0 =
    let ((a, b), ns1) = adFromNodesStatic @(a, b) lbl ns0
        ((c, d), ns2) = adFromNodesStatic @(c, d) lbl ns1
     in ((a, b, c, d), ns2)
  adFromNodesGradStatic pr lbl ns0 =
    let ((ga, gb), ns1) = adFromNodesGradStatic @(a, b) pr lbl ns0
        ((gc, gd), ns2) = adFromNodesGradStatic @(c, d) pr lbl ns1
     in ((ga, gb, gc, gd), ns2)
  adToNodesGrad pr (ga, gb, gc, gd) = adToNodesGrad @(a, b) pr (ga, gb) <> adToNodesGrad @(c, d) pr (gc, gd)
  adMkDOFSeedMap pr nms0 (ga, gb, gc, gd) (sa, sb, sc, sd) =
    let (m1, nms1) = adMkDOFSeedMap @(a, b) pr nms0 (ga, gb) (sa, sb)
        (m2, nms2) = adMkDOFSeedMap @(c, d) pr nms1 (gc, gd) (sc, sd)
     in (Map.union m1 m2, nms2)

instance (ADDOFArg a, ADDOFArg b, ADDOFArg c, ADDOFArg d, ADDOFArg e) => ADDOFArg (a, b, c, d, e) where
  adFromNodesStatic lbl ns0 =
    let ((a, b), ns1) = adFromNodesStatic @(a, b) lbl ns0
        ((c, d, e), ns2) = adFromNodesStatic @(c, d, e) lbl ns1
     in ((a, b, c, d, e), ns2)
  adFromNodesGradStatic pr lbl ns0 =
    let ((ga, gb), ns1) = adFromNodesGradStatic @(a, b) pr lbl ns0
        ((gc, gd, ge), ns2) = adFromNodesGradStatic @(c, d, e) pr lbl ns1
     in ((ga, gb, gc, gd, ge), ns2)
  adToNodesGrad pr (ga, gb, gc, gd, ge) =
    adToNodesGrad @(a, b) pr (ga, gb) <> adToNodesGrad @(c, d, e) pr (gc, gd, ge)
  adMkDOFSeedMap pr nms0 (ga, gb, gc, gd, ge) (sa, sb, sc, sd, se) =
    let (m1, nms1) = adMkDOFSeedMap @(a, b) pr nms0 (ga, gb) (sa, sb)
        (m2, nms2) = adMkDOFSeedMap @(c, d, e) pr nms1 (gc, gd, ge) (sc, sd, se)
     in (Map.union m1 m2, nms2)

-- | Output projection helper for 'attachTypedKernelAD' mapping any 'KernelArgs'
-- output structure @y@ to its 'callKernelPrimOut' projections.
class (KernelArgs y, ADDOFArg y) => KernelADArg (y :: K.Type) where
  projectKernelOuts ::
    forall outSpecs.
    (KernelArgSpecs y ~ outSpecs) =>
    (forall sh a. (IxSet sh, TensorScalar a) => OutIdx outSpecs sh a -> Tab sh (Expr a)) ->
    y

instance KernelADArg () where
  projectKernelOuts _ = ()

instance (IxSet sh, TensorScalar a, Floating a, Show a) => KernelADArg (Tab sh (Expr a)) where
  projectKernelOuts proj = proj OZ

instance (IxSet sh, TensorScalar a, Floating a, Show a, KernelADArg rest) => KernelADArg (Tab sh (Expr a) :&: rest) where
  projectKernelOuts proj = proj OZ :&: projectKernelOuts @rest (proj . OS)

instance
  (IxSet s1, TensorScalar a1, Floating a1, Show a1, IxSet s2, TensorScalar a2, Floating a2, Show a2) =>
  KernelADArg (Tab s1 (Expr a1), Tab s2 (Expr a2))
  where
  projectKernelOuts proj = (proj OZ, proj (OS OZ))

instance
  ( IxSet s1, TensorScalar a1, Floating a1, Show a1,
    IxSet s2, TensorScalar a2, Floating a2, Show a2,
    IxSet s3, TensorScalar a3, Floating a3, Show a3
  ) =>
  KernelADArg (Tab s1 (Expr a1), Tab s2 (Expr a2), Tab s3 (Expr a3))
  where
  projectKernelOuts proj = (proj OZ, proj (OS OZ), proj (OS (OS OZ)))

--------------------------------------------------------------------------------
-- 2. Staged Tensor IR Typed AD Primitive Specification (`ADPrimSpec`)
--------------------------------------------------------------------------------

-- | Strongly-typed second-order Forward-Laplacian / DOF rule for a custom AD
-- primitive over plain 'ADDOFArg' inputs @x@ and outputs @y@ ('Tab', 'Expr',
-- '(:&:)', tuples).
newtype TypedDOFRule x y = TypedDOFRule
  { runTypedDOF ::
      forall r a.
      (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
      Tab r (Expr a) ->
      x ->
      LiftGrad r x ->
      x ->
      (LiftGrad r y, y)
  }

-- | Compile a strongly-typed 'TypedDOFRule' into the low-level existential
-- 'CustomKernelDOFRule' stored in 'PrimAttrMap'.
compileTypedDOFRule ::
  forall x y.
  (ADDOFArg x, ADDOFArg y) =>
  Text.Text ->
  TypedDOFRule x y ->
  CustomKernelDOFRule
compileTypedDOFRule nm (TypedDOFRule f) =
  CustomKernelDOFRule $ \(diagD :: Tab r (Expr a)) pInsRaw gInsRaw sInsRaw ->
    let lbl = Text.unpack nm
        pIns = adFromNodesExact @x (lbl <> "(DOF primalIns)") pInsRaw
        gIns = adFromNodesGradExact @x (Proxy @r) (lbl <> "(DOF gradIns)") gInsRaw
        sIns = adFromNodesExact @x (lbl <> "(DOF lapIns)") sInsRaw
        (gOuts, sOuts) = f diagD pIns gIns sIns
     in (adToNodesGrad @y (Proxy @r) gOuts, adToNodes sOuts)

-- | Strongly-typed specification of a custom AD primitive over plain 'ADArg'
-- types @x@ and @y@ ('Tab', 'Expr', '(:&:)', tuples, or 'GHC.Generics.Generic' records),
-- usable with BOTH fused 'KernelPrimSpec's ('attachTypedKernelAD') and pure
-- Tensor-DSL primitives ('callADPrim').
data ADPrimSpec x y = ADPrimSpec
  { adpName :: !Text.Text,
    -- | Optional forward-mode JVP: @(primalIns, primalOuts, tangentIns) -> tangentOuts@.
    adpJVP :: !(Maybe (x -> y -> x -> y)),
    -- | Optional reverse-mode VJP: @(primalIns, primalOuts, outCotangents) -> inCotangents@.
    adpVJP :: !(Maybe (x -> y -> y -> x)),
    -- | Optional second-order Forward-Laplacian / DOF rule (attach strongly-typed
    -- rules via 'withTypedDOF').
    adpDOF :: !(Maybe CustomKernelDOFRule)
  }

-- | Construct an 'ADPrimSpec' with typed JVP and VJP rules (and optional DOF
-- rule via 'withTypedDOF').
mkADPrimSpec ::
  Text.Text ->
  (x -> y -> x -> y) ->
  (x -> y -> y -> x) ->
  ADPrimSpec x y
mkADPrimSpec nm jvpFn vjpFn =
  ADPrimSpec
    { adpName = nm,
      adpJVP = Just jvpFn,
      adpVJP = Just vjpFn,
      adpDOF = Nothing
    }

-- | Attach a strongly-typed 'TypedDOFRule' to an 'ADPrimSpec'.
withTypedDOF ::
  forall x y.
  (ADDOFArg x, ADDOFArg y) =>
  TypedDOFRule x y ->
  ADPrimSpec x y ->
  ADPrimSpec x y
withTypedDOF dofRule spec =
  spec {adpDOF = Just (compileTypedDOFRule @x @y (adpName spec) dofRule)}

--------------------------------------------------------------------------------
-- 2B. Structured Partial Staged AD Helpers (`jvpAt`, `vjpAt`, `dofAt`)
--------------------------------------------------------------------------------

collectInputNamesBoxes :: [SomeRawNodeAny] -> [Text.Text]
collectInputNamesBoxes = concatMap (\(SomeRawNodeAny _ n) -> collectInputNamesNode n)

-- | Partial JVP holding an auxiliary parameter @z@ constant during 1st-order
-- differentiation (zero traversal into @z@), while substituting @z@ back into
-- the returned IR so higher-order AD differentiates through @z(p)@ automatically.
jvpAt ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  (p -> z -> y) ->
  p ->
  z ->
  p ->
  (y, y)
jvpAt f p z dp =
  let used0 = adCollectInputNames p <> adCollectInputNames z <> adCollectInputNames dp
      (symP, namedP) = adMkSymbolic "__ad_ja_p" used0 p
      inNmsP = map fst namedP
      (symZ, namedZ) = adMkSymbolic "__ad_ja_z" (inNmsP <> used0) z
      dpBoxes = adToNodes dp
      tangMap = Map.fromList (zipWithChecked "jvpAt: tangent mismatch" inNmsP dpBoxes)
      replMap = Map.fromList (namedP <> namedZ)
      ySym = f symP symZ
      outPairs = jvpMultiNodeHetero tangMap (adToNodes ySym)
      pBoxes = map (\(SomeRawNodeAny sh pN, _) -> SomeRawNodeAny sh (substInputNodeHetero replMap pN)) outPairs
      dBoxes = map (\(_, SomeRawNodeAny sh dN) -> SomeRawNodeAny sh (substInputNodeHetero replMap dN)) outPairs
   in ( adRebuildFromNodes "jvpAt(primal)" pBoxes ySym,
        adRebuildFromNodes "jvpAt(tangent)" dBoxes ySym
      )

-- | Partial VJP holding an auxiliary parameter @z@ constant during 1st-order
-- reverse differentiation, while substituting @z@ back into the resulting
-- gradient IR so higher-order AD differentiates through @z(p)@ automatically.
vjpAt ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  (p -> z -> y) ->
  p ->
  z ->
  y ->
  (y, p)
vjpAt f p z barY =
  let used0 = adCollectInputNames p <> adCollectInputNames z <> adCollectInputNames barY
      (symP, namedP) = adMkSymbolic "__ad_va_p" used0 p
      inNmsP = map fst namedP
      (symZ, namedZ) = adMkSymbolic "__ad_va_z" (inNmsP <> used0) z
      replMap = Map.fromList (namedP <> namedZ)
      ySym = f symP symZ
      rootCots = zipWithChecked "vjpAt: output/cotangent mismatch" (adToNodes ySym) (adToNodes barY)
      (pOutBoxes0, grads0) = vjpMultiNodeHeteroWith defaultADConfig rootCots
      pOutBoxes = map (\(SomeRawNodeAny sh n) -> SomeRawNodeAny sh (substInputNodeHetero replMap n)) pOutBoxes0
      pOut = adRebuildFromNodes "vjpAt(primal)" pOutBoxes ySym
      barP0 = adExtractGrads grads0 inNmsP p
   in (pOut, adSubstInputs replMap barP0)

-- | Partial 2nd-order Forward-Laplacian / DOF propagation holding an auxiliary
-- parameter @z@ constant (zero gradient and zero Laplacian) while substituting
-- @z@ back into the output triple.
dofAt ::
  forall p z r o a.
  (ADDOFArg p, ADArg z, IxSet r, IxSet o, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  (p -> z -> Tab o (Expr a)) ->
  p ->
  z ->
  LiftGrad r p ->
  p ->
  (Tab o (Expr a), Tab (IxProd r o) (Expr a), Tab o (Expr a))
dofAt diagD f p z gP sP =
  let gBoxes = adToNodesGrad @p (Proxy @r) gP
      dNode = buildNode (materialize diagD)
      used0 =
        adCollectInputNames p
          <> adCollectInputNames z
          <> collectInputNamesBoxes gBoxes
          <> adCollectInputNames sP
          <> collectInputNamesNode dNode
      (symP, namedP) = adMkSymbolic "__ad_da_p" used0 p
      inNmsP = map fst namedP
      (symZ, namedZ) = adMkSymbolic "__ad_da_z" (inNmsP <> used0) z
      rawOut = buildNode (materialize (f symP symZ))
      (seedMap, _) = adMkDOFSeedMap @p (Proxy @r) inNmsP gP sP
      DOFTripleNode pOut0 gOut0 sOut0 = dofNode diagD seedMap rawOut
      replMap = Map.fromList (namedP <> namedZ)
   in ( rawNodeToTab (substInputNodeHetero replMap pOut0),
        rawNodeToTab (substInputNodeHetero replMap gOut0),
        rawNodeToTab (substInputNodeHetero replMap sOut0)
      )

--------------------------------------------------------------------------------
-- 3. Typed `KernelPrimSpec` AD Attachment
--------------------------------------------------------------------------------

-- | Attach a strongly-typed 'ADPrimSpec' (JVP, VJP, and optional DOF rule) to
-- any single- or multi-output 'KernelPrimSpec', eliminating all manual
-- @SomeRawNodeAny@ / @eqT@ / @eqSIx@ unpacking boilerplate.
attachTypedKernelAD ::
  forall x y inSpecs outSpecs.
  (KernelArgs x, ADDOFArg x, KernelADArg y, KernelArgSpecs x ~ inSpecs, KernelArgSpecs y ~ outSpecs) =>
  ADPrimSpec x y ->
  KernelPrimSpec inSpecs outSpecs ->
  KernelPrimSpec inSpecs outSpecs
attachTypedKernelAD adSpec baseSpec = specWithAD
  where
    lbl = Text.unpack (adpName adSpec)
    mkOuts pIns = projectKernelOuts @y (callKernelPrimOut specWithAD pIns)
    kRule =
      CustomKernelADRule
        { ckadJVP = \pInsRaw dInsRaw ->
            case adpJVP adSpec of
              Just jvpFn ->
                let pIns = adFromNodesExact @x (lbl <> "(JVP primalIns)") pInsRaw
                    dIns = adFromNodesExact @x (lbl <> "(JVP tangentIns)") dInsRaw
                    pOuts = mkOuts pIns
                 in adToNodes (jvpFn pIns pOuts dIns)
              Nothing ->
                error ("attachTypedKernelAD: " <> lbl <> " has no JVP rule"),
          ckadVJP = \pInsRaw outCotsRaw ->
            case adpVJP adSpec of
              Just vjpFn ->
                let pIns = adFromNodesExact @x (lbl <> "(VJP primalIns)") pInsRaw
                    outCots = adFromNodesExact @y (lbl <> "(VJP outCots)") outCotsRaw
                    pOuts = mkOuts pIns
                 in adToNodes (vjpFn pIns pOuts outCots)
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
  (IxSet i, IxSet o, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  KernelPrimSpec '[ '(i, a)] '[ '(o, b)] ->
  KernelPrimSpec '[ '(i, a)] '[ '(o, b)]
attachKernelAD1 nm jvpFn vjpFn =
  attachTypedKernelAD @(Tab i (Expr a)) @(Tab o (Expr b)) (mkADPrimSpec nm jvpFn vjpFn)

-- | Attach typed JVP + VJP rules to a 2-input, 1-output 'KernelPrimSpec'.
attachKernelAD2 ::
  forall i1 i2 o a1 a2 b.
  ( IxSet i1, IxSet i2, IxSet o,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(o, b)] ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(o, b)]
attachKernelAD2 nm jvpFn vjpFn =
  attachTypedKernelAD @(Tab i1 (Expr a1), Tab i2 (Expr a2)) @(Tab o (Expr b))
    ( mkADPrimSpec
        nm
        (\(x1, x2) y (dx1, dx2) -> jvpFn x1 x2 y dx1 dx2)
        (\(x1, x2) y barY -> vjpFn x1 x2 y barY)
    )

-- | Attach typed JVP + VJP rules (and optional DOF rule) to a 2-input,
-- scalar-output ('IxUnit') 'KernelPrimSpec'.
attachKernelAD2Scalar ::
  forall i1 i2 a1 a2 b.
  ( IxSet i1, IxSet i2,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Maybe CustomKernelDOFRule ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(IxUnit, b)] ->
  KernelPrimSpec '[ '(i1, a1), '(i2, a2)] '[ '(IxUnit, b)]
attachKernelAD2Scalar nm jvpFn vjpFn mDOF =
  attachTypedKernelAD @(Tab i1 (Expr a1), Tab i2 (Expr a2)) @(Tab IxUnit (Expr b))
    ( ( mkADPrimSpec
          nm
          (\(x1, x2) y (dx1, dx2) -> forIx @IxUnit (\_ -> jvpFn x1 x2 (y ! IxUnit) dx1 dx2))
          (\(x1, x2) y barY -> vjpFn x1 x2 (y ! IxUnit) (barY ! IxUnit))
      )
        { adpDOF = mDOF }
    )

--------------------------------------------------------------------------------
-- 4. Pure Tensor-DSL Custom AD Primitives (`NAnnotate` Atomic Boundaries)
--------------------------------------------------------------------------------

annotateADOut :: (ADArg y) => CustomNodeADCall -> y -> y
annotateADOut call yOut = evalState (adTraverseTabs step yOut) (0 :: Int)
  where
    step :: (TensorScalar s) => Tab i (Expr s) -> State Int (Tab i (Expr s))
    step tab = do
      idx <- get
      put (idx + 1)
      pure (annotateTab (mkCustomNodeADAttrs call idx emptyPrimAttrs) tab)

-- | Invoke a pure Tensor-DSL custom AD primitive over any 'ADArg' input @x@
-- and output @y@ ('Tab', 'Expr', '(:&:)', tuples, or 'GHC.Generics.Generic' records).
--
-- During compilation, the primitive is transparent (zero-copy alias to its
-- primal body). During AD, forward/reverse/DOF engines treat it atomically over
-- the declared @x@, never expanding its internal primal subgraph onto the
-- reverse-mode AD tape.
callADPrim ::
  forall x y.
  (ADArg x, ADArg y) =>
  ADPrimSpec x y ->
  (x -> y) ->
  x ->
  y
callADPrim spec primalFn x =
  let lbl = Text.unpack (adpName spec)
      yOut = primalFn x
      inBoxes = adToNodes x
      outBoxes = adToNodes yOut
      cid = computeCustomADCallId (adpName spec) inBoxes (length outBoxes)
      jvpWrapped =
        fmap
          ( \jvpFn pInsRaw pOutsRaw dInsRaw ->
              let pIn = adRebuildFromNodes (lbl <> "(JVP primalIns)") pInsRaw x
                  pOut = adRebuildFromNodes (lbl <> "(JVP primalOuts)") pOutsRaw yOut
                  dIn = adRebuildFromNodes (lbl <> "(JVP tangentIns)") dInsRaw x
               in adToNodes (jvpFn pIn pOut dIn)
          )
          (adpJVP spec)
      vjpWrapped =
        fmap
          ( \vjpFn pInsRaw pOutsRaw outCotsRaw ->
              let pIn = adRebuildFromNodes (lbl <> "(VJP primalIns)") pInsRaw x
                  pOut = adRebuildFromNodes (lbl <> "(VJP primalOuts)") pOutsRaw yOut
                  outCot = adRebuildFromNodes (lbl <> "(VJP outCots)") outCotsRaw yOut
               in adToNodes (vjpFn pIn pOut outCot)
          )
          (adpVJP spec)
      call =
        CustomNodeADCall
          { cnacId = cid,
            cnacName = adpName spec,
            cnacInputs = inBoxes,
            cnacOutputs = outBoxes,
            cnacJVP = jvpWrapped,
            cnacVJP = vjpWrapped,
            cnacDOF = adpDOF spec
          }
   in annotateADOut call yOut

-- | Wrap a single-output pure Tensor-DSL computation in an 'NAnnotate' atomic
-- AD boundary backed by an existing 'CustomKernelADRule' (JVP + VJP).
callKernelADRule1 ::
  forall x outSh b.
  (ADArg x, IxSet outSh, TensorScalar b) =>
  Text.Text ->
  CustomKernelADRule ->
  (x -> Tab outSh (Expr b)) ->
  x ->
  Tab outSh (Expr b)
callKernelADRule1 nm rule primalFn x =
  let outTab = primalFn x
      inBoxes = adToNodes x
      outBoxes = [SomeRawNodeAny (six @outSh) (buildNode (materialize outTab))]
      cid = computeCustomADCallId nm inBoxes 1
      call =
        CustomNodeADCall
          { cnacId = cid,
            cnacName = nm,
            cnacInputs = inBoxes,
            cnacOutputs = outBoxes,
            cnacJVP = Just (\pIns _ dIns -> ckadJVP rule pIns dIns),
            cnacVJP = Just (\pIns _ outCots -> ckadVJP rule pIns outCots),
            cnacDOF = Nothing
          }
   in annotateTab (mkCustomNodeADAttrs call 0 emptyPrimAttrs) outTab

-- | Wrap a 2-output pure Tensor-DSL computation in a shared 'NAnnotate' atomic
-- AD boundary backed by an existing 'CustomKernelADRule' (JVP + VJP).
callKernelADRule2 ::
  forall x sh1 b1 sh2 b2.
  (ADArg x, IxSet sh1, TensorScalar b1, IxSet sh2, TensorScalar b2) =>
  Text.Text ->
  CustomKernelADRule ->
  (x -> (Tab sh1 (Expr b1), Tab sh2 (Expr b2))) ->
  x ->
  (Tab sh1 (Expr b1), Tab sh2 (Expr b2))
callKernelADRule2 nm rule primalFn x =
  let (o1, o2) = primalFn x
      inBoxes = adToNodes x
      outBoxes =
        [ SomeRawNodeAny (six @sh1) (buildNode (materialize o1)),
          SomeRawNodeAny (six @sh2) (buildNode (materialize o2))
        ]
      cid = computeCustomADCallId nm inBoxes 2
      call =
        CustomNodeADCall
          { cnacId = cid,
            cnacName = nm,
            cnacInputs = inBoxes,
            cnacOutputs = outBoxes,
            cnacJVP = Just (\pIns _ dIns -> ckadJVP rule pIns dIns),
            cnacVJP = Just (\pIns _ outCots -> ckadVJP rule pIns outCots),
            cnacDOF = Nothing
          }
   in ( annotateTab (mkCustomNodeADAttrs call 0 emptyPrimAttrs) o1,
        annotateTab (mkCustomNodeADAttrs call 1 emptyPrimAttrs) o2
      )

-- | Structured custom AD primitive (JVP + VJP) over ANY 'ADArg' input @x@ and
-- output @y@ ('Tab', 'Expr', '(:&:)', tuples, or 'GHC.Generics.Generic' records).
customAD ::
  forall x y.
  (ADArg x, ADArg y) =>
  Text.Text ->
  (x -> y) ->
  (x -> y -> x -> y) ->
  (x -> y -> y -> x) ->
  x ->
  y
customAD nm primalFn jvpFn vjpFn =
  callADPrim (mkADPrimSpec nm jvpFn vjpFn) primalFn

-- | Structured VJP-only custom AD primitive over ANY 'ADArg' input @x@ and
-- output @y@ (forward-mode JVP differentiates the primal body automatically).
customVJP ::
  forall x y.
  (ADArg x, ADArg y) =>
  Text.Text ->
  (x -> y) ->
  (x -> y -> y -> x) ->
  x ->
  y
customVJP nm primalFn vjpFn =
  callADPrim
    ( ADPrimSpec
        { adpName = nm,
          adpJVP = Nothing,
          adpVJP = Just vjpFn,
          adpDOF = Nothing
        }
    )
    primalFn

-- | 1-input, 1-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
customAD1 = customAD

-- | 1-input, scalar-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD1Scalar ::
  forall i a b.
  (IxSet i, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Expr b) ->
  (Tab i (Expr a) -> Expr b -> Tab i (Expr a) -> Expr b) ->
  (Tab i (Expr a) -> Expr b -> Expr b -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Expr b
customAD1Scalar = customAD

-- | 2-input, 1-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD2 ::
  forall i1 i2 o a1 a2 b.
  ( IxSet i1, IxSet i2, IxSet o,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
customAD2 nm primalFn jvpFn vjpFn x1 x2 =
  customAD
    nm
    (\(a, b) -> primalFn a b)
    (\(a, b) y (da, db) -> jvpFn a b y da db)
    (\(a, b) y barY -> vjpFn a b y barY)
    (x1, x2)

-- | 2-input, scalar-output pure Tensor-DSL custom AD primitive (JVP + VJP).
customAD2Scalar ::
  forall i1 i2 a1 a2 b.
  ( IxSet i1, IxSet i2,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
customAD2Scalar nm primalFn jvpFn vjpFn x1 x2 =
  customAD
    nm
    (\(a, b) -> primalFn a b)
    (\(a, b) y (da, db) -> jvpFn a b y da db)
    (\(a, b) y barY -> vjpFn a b y barY)
    (x1, x2)

-- | 1-input, 1-output VJP-only custom AD primitive.
customVJP1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  (Tab i (Expr a) -> Tab o (Expr b) -> Tab o (Expr b) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
customVJP1 = customVJP

-- | 2-input, 1-output VJP-only custom AD primitive.
customVJP2 ::
  forall i1 i2 o a1 a2 b.
  ( IxSet i1, IxSet i2, IxSet o,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b) -> Tab o (Expr b) -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
customVJP2 nm primalFn vjpFn x1 x2 =
  customVJP
    nm
    (\(a, b) -> primalFn a b)
    (\(a, b) y barY -> vjpFn a b y barY)
    (x1, x2)

-- | 2-input, scalar-output VJP-only custom AD primitive.
customVJP2Scalar ::
  forall i1 i2 a1 a2 b.
  ( IxSet i1, IxSet i2,
    TensorScalar a1, Floating a1, Show a1,
    TensorScalar a2, Floating a2, Show a2,
    TensorScalar b, Floating b, Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b -> Expr b -> (Tab i1 (Expr a1), Tab i2 (Expr a2))) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
customVJP2Scalar nm primalFn vjpFn x1 x2 =
  customVJP
    nm
    (\(a, b) -> primalFn a b)
    (\(a, b) y barY -> vjpFn a b y barY)
    (x1, x2)

-- | JAX @custom_vjp@-style primitive with explicit forward residual control
-- over any 'ADArg' types:
--
-- * @fwd x@ produces @(output, residual)@.
-- * Forward-only evaluation drops @residual@ as dead code.
-- * Reverse-mode AD passes @(residual, barOutput)@ into @bwd@ while keeping the
--   primal computation atomic on the AD tape.
customVJPWithResiduals ::
  forall x y res.
  (ADArg x, ADArg y, ADArg res) =>
  Text.Text ->
  (x -> (y, res)) ->
  (res -> y -> x) ->
  x ->
  y
customVJPWithResiduals nm fwdFn bwdFn x =
  fst (customVJP nm fwdFn (\_ (_, res) (barOut, _) -> bwdFn res barOut) x)

--------------------------------------------------------------------------------
-- 5. Polymorphic Value-Level AD Primitives (`ADMode`)
--------------------------------------------------------------------------------

-- | Unified polymorphic AD mode class supporting custom primitives across plain
-- scalars ('Double', 'Float'), forward-mode 'Dual', reverse-mode 'Rev', and
-- arbitrary higher-order nesting (@Dual s1 (Rev s2 Double)@,
-- @Rev s1 (Dual s2 Double)@, @Rev s1 (Rev s2 Double)@).
class (Floating a) => ADMode a where
  adPrimScalar ::
    (Traversable f) =>
    (forall b. (ADMode b) => f b -> b) ->
    (forall b. (ADMode b) => f b -> b -> f b -> b) ->
    (forall b. (ADMode b) => f b -> b -> b -> f b) ->
    f a ->
    a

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
