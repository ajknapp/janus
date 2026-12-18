{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Activation checkpointing & scoped rematerialization combinators for
-- reverse-mode automatic differentiation in @Janus.Tensor.AD@:
--
-- 1. **Explicit-boundary scoped rematerialization** ('remat', 'remat1',
--    'remat1Scalar', 'remat2', 'remat2Scalar', 'rematOut2'): wraps any pure
--    @Tab@/@Expr@ function as an atomic reverse-mode boundary with explicit
--    typed inputs. Interior activations are excluded from the outer AD tape and
--    rematerialized transiently during VJP with zero-copy fwd\/bwd CSE
--    isolation, freeing forward scratchpad memory immediately even without
--    enabling Checkmate MILP. Forward-mode JVP and 2nd-order Forward Laplacian
--    (DOF) pass straight through with zero recomputation.
-- 2. **Explicit region checkpointing** ('checkpoint', 'checkpointTab',
--    'checkpointExpr', 'checkpointFn'): tags IR subgraphs via 'PrimAttrMap'
--    (@\"ad_checkpoint\"@) so reverse-mode AD stops at nested checkpoint/custom
--    boundaries, discards interior activations, and rematerializes each region
--    in @O(K)@ total work with fwd\/bwd CSE isolation.
-- 3. **Segmented @O(sqrt T)@ scan checkpointing** ('checkpointScanIx'): marks
--    sequential 'NScan' nodes with a segment stride @B@ so reverse-mode AD
--    stores only @ceil(T / B)@ boundary carries and recomputes each segment
--    locally in reverse.
-- 4. **Integration with Checkmate MILP rematerialization**
--    ("Janus.Tensor.Compile.ILP.Remat") via 'withMemoryBudget'.
module Janus.Tensor.AD.Checkpoint
  ( -- * Explicit-Boundary Scoped Rematerialization (`remat`)
    remat,
    rematF,
    rematOut2,
    remat1,
    remat1Scalar,
    remat2,
    remat2Scalar,

    -- * Explicit Region Checkpointing
    checkpoint,
    checkpointAD,
    checkpointTab,
    checkpointExpr,
    checkpointFn,

    -- * Checkpointed Sequential Scan
    checkpointScanIx,

    -- * IR Inspection Helpers
    isCheckpointNode,
    isCheckpointExpr,

    -- * Checkmate MILP Memory-Budget Helper
    withMemoryBudget,
  )
where

import Control.Monad.State.Strict (State, evalState, get, put)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Forward (adCollectInputNames, adSubstInputs, collectInputNamesNode)
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    adExtractGrads,
    adMapTabs,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Prim
  ( ADPrimSpec (..),
    HShapesIx (..),
    callADPrim,
    callADPrim2,
  )
import Janus.Tensor.AD.Reverse (vjpMultiNodeHeteroWith, vjpNodeHeteroWith)
import Janus.Tensor.AD.Types
  ( CheckpointAttr (..),
    CustomNodeADCall (..),
    SomeRawNodeAny (..),
    addRawNode,
    checkpointAttrKey,
    computeCustomADCallId,
    defaultADConfig,
    isCheckpointExpr,
    isCheckpointNode,
    isZeroRawNode,
    mkCustomNodeADAttrs,
    mkRematBarrierAttrs,
    withDiffScalar,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.ILP (ILPConfig (..), ILPOptTier (..), defaultCPUILPConfig)
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxUnit),
    annotateExpr,
    annotateTab,
    forIx,
    scanIx,
    (!),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR (Expr, RawNode, Tab, buildNode, materialize, mkAnnotateNode)
import Janus.Tensor.Index (IxKind (..), IxSet, eqSIx)
import Janus.Tensor.Lower.CPU (CompileConfig (..))
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr)

--------------------------------------------------------------------------------
-- 1. Explicit-Boundary Scoped Rematerialization (`remat`)
--------------------------------------------------------------------------------

buildRematReplMap :: Text.Text -> [Text.Text] -> [SomeRawNodeAny] -> Map.Map Text.Text SomeRawNodeAny
buildRematReplMap scopeTag inNms pBoxes =
  Map.fromList
    [ (nm, SomeRawNodeAny sh (mkAnnotateNode (mkRematBarrierAttrs (scopeTag <> ":" <> nm)) n))
      | (nm, SomeRawNodeAny sh n) <- zip inNms pBoxes
    ]

mergeHeteroGrads ::
  Map.Map Text.Text SomeRawNodeAny ->
  Map.Map Text.Text SomeRawNodeAny ->
  Map.Map Text.Text SomeRawNodeAny
mergeHeteroGrads = Map.unionWith combineBox
  where
    combineBox
      (SomeRawNodeAny sh1 (n1 :: RawNode VoidS i1 a1))
      (SomeRawNodeAny sh2 (n2 :: RawNode VoidS i2 a2)) =
        case (eqT @a1 @a2, eqSIx sh1 sh2) of
          (Just Refl, Just Refl) ->
            withDiffScalar @a1
              (SomeRawNodeAny sh1 n1)
              (SomeRawNodeAny sh1 (addRawNode n1 n2))
          _ -> SomeRawNodeAny sh1 n1

-- | General explicit-boundary scoped rematerialization combinator for any
-- single-output pure Tensor-DSL function @f :: HNodesDSL inSpecs -> Tab outSh (Expr b)@.
--
-- * Forward pass executes @f inTabs@ with zero copy overhead.
-- * Outer reverse-mode AD stops at @inTabs@, excluding all interior activations
--   from the AD tape.
-- * Backward VJP recomputes interior nodes over zero-copy remat-tagged boundary
--   inputs so Merkle CSE never merges forward and backward activations — freeing
--   forward scratchpad buffers immediately after the forward region finishes.
-- * Forward-mode JVP and 2nd-order Forward Laplacian (DOF) pass straight through.
remat ::
  forall inSpecs outSh b.
  (HShapesIx inSpecs, IxSet outSh, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (HNodesDSL inSpecs -> Tab outSh (Expr b)) ->
  HNodesDSL inSpecs ->
  Tab outSh (Expr b)
remat nm f inTabs =
  let spec :: ADPrimSpec inSpecs '[ '(outSh, b)]
      spec =
        ADPrimSpec
          { adpName = "remat:" <> nm,
            adpJVP = Nothing,
            adpVJP = Just $ \pIns _ (HTCons barOut HTNil) ->
              let pBoxes = toSomeRawNodes pIns
                  barNode = buildNode (materialize barOut)
                  used =
                    concatMap (\(SomeRawNodeAny _ n) -> collectInputNamesNode n) pBoxes
                      <> collectInputNamesNode barNode
                  (symIns, inNms) = mkSymbolicHNodes @inSpecs "__ad_remat" used
                  rawOut = buildNode (materialize (f symIns))
                  (_, grads0) = vjpNodeHeteroWith defaultADConfig rawOut barNode
                  cid = computeCustomADCallId ("remat:" <> nm) pBoxes 1
                  scopeTag = nm <> ":" <> Text.pack (show cid)
                  replMap = buildRematReplMap scopeTag inNms pBoxes
                  barIns0 = extractGradHNodes @inSpecs grads0 inNms
               in substHNodes @inSpecs replMap barIns0,
            adpDOF = Nothing
          }
   in callADPrim spec f inTabs

-- | Two-output explicit-boundary scoped rematerialization combinator.
rematOut2 ::
  forall inSpecs sh1 b1 sh2 b2.
  ( HShapesIx inSpecs,
    IxSet sh1,
    TensorScalar b1,
    Floating b1,
    Show b1,
    IxSet sh2,
    TensorScalar b2,
    Floating b2,
    Show b2
  ) =>
  Text.Text ->
  (HNodesDSL inSpecs -> (Tab sh1 (Expr b1), Tab sh2 (Expr b2))) ->
  HNodesDSL inSpecs ->
  (Tab sh1 (Expr b1), Tab sh2 (Expr b2))
rematOut2 nm f inTabs =
  let spec :: ADPrimSpec inSpecs '[ '(sh1, b1), '(sh2, b2)]
      spec =
        ADPrimSpec
          { adpName = "remat2:" <> nm,
            adpJVP = Nothing,
            adpVJP = Just $ \pIns _ (HTCons bar1 (HTCons bar2 HTNil)) ->
              let pBoxes = toSomeRawNodes pIns
                  bar1Node = buildNode (materialize bar1)
                  bar2Node = buildNode (materialize bar2)
                  used =
                    concatMap (\(SomeRawNodeAny _ n) -> collectInputNamesNode n) pBoxes
                      <> collectInputNamesNode bar1Node
                      <> collectInputNamesNode bar2Node
                  (symIns, inNms) = mkSymbolicHNodes @inSpecs "__ad_remat2" used
                  (out1, out2) = f symIns
                  grads1 =
                    if isZeroRawNode bar1Node
                      then Map.empty
                      else snd (vjpNodeHeteroWith defaultADConfig (buildNode (materialize out1)) bar1Node)
                  grads2 =
                    if isZeroRawNode bar2Node
                      then Map.empty
                      else snd (vjpNodeHeteroWith defaultADConfig (buildNode (materialize out2)) bar2Node)
                  gradsAll = mergeHeteroGrads grads1 grads2
                  cid = computeCustomADCallId ("remat2:" <> nm) pBoxes 2
                  scopeTag = nm <> ":" <> Text.pack (show cid)
                  replMap = buildRematReplMap scopeTag inNms pBoxes
                  barIns0 = extractGradHNodes @inSpecs gradsAll inNms
               in substHNodes @inSpecs replMap barIns0,
            adpDOF = Nothing
          }
   in callADPrim2 spec f inTabs

-- | Structured explicit-boundary scoped rematerialization for ANY pure
-- Tensor-DSL function @f :: x -> y@ over 'ADArg's ('Tab', 'Expr',
-- 'FTraversable' HKD records @t ADVal@, tuples, etc.).
-- Excludes all interior activations from the outer reverse-mode AD tape and
-- recomputes them transiently during backprop with fwd\/bwd CSE isolation.
rematF ::
  forall x y.
  (ADArg x, ADArg y) =>
  Text.Text ->
  (x -> y) ->
  x ->
  y
rematF nm f x =
  let yOut = f x
      inBoxes = adToNodes x
      outBoxes = adToNodes yOut
      cid = computeCustomADCallId ("rematF:" <> nm) inBoxes (length outBoxes)
      vjpFn pInsRaw _ outCotsRaw =
        let pIn = adRebuildFromNodes ("rematF(" <> Text.unpack nm <> "):primalIns") pInsRaw x
            outCot = adRebuildFromNodes ("rematF(" <> Text.unpack nm <> "):outCots") outCotsRaw yOut
            used = adCollectInputNames pIn <> adCollectInputNames outCot
            (symX, namedX) = adMkSymbolic "__ad_rematf" used pIn
            inNms = map fst namedX
            ySym = f symX
            ySymBoxes = adToNodes ySym
            cotBoxes = adToNodes outCot
            rootCots = zipWithChecked ("rematF(" <> Text.unpack nm <> "): output/cotangent mismatch") ySymBoxes cotBoxes
            (_, grads0) = vjpMultiNodeHeteroWith defaultADConfig rootCots
            scopeTag = nm <> ":" <> Text.pack (show cid)
            replMap = buildRematReplMap scopeTag inNms pInsRaw
            barIn0 = adExtractGrads grads0 inNms pIn
            barIn = adSubstInputs replMap barIn0
         in adToNodes barIn
      call =
        CustomNodeADCall
          { cnacId = cid,
            cnacName = "rematF:" <> nm,
            cnacInputs = inBoxes,
            cnacOutputs = outBoxes,
            cnacJVP = Nothing,
            cnacVJP = Just vjpFn,
            cnacDOF = Nothing
          }
   in evalState (adTraverseTabs (annotateOut call) yOut) (0 :: Int)
  where
    annotateOut ::
      (TensorScalar s) =>
      CustomNodeADCall ->
      Tab i (Expr s) ->
      State Int (Tab i (Expr s))
    annotateOut call tab = do
      idx <- get
      put (idx + 1)
      pure (annotateTab (mkCustomNodeADAttrs call idx emptyPrimAttrs) tab)

-- | 1-input, 1-output scoped rematerialization.
remat1 ::
  forall i o a b.
  (IxSet i, IxSet o, TensorScalar a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
remat1 nm f x =
  remat nm (\(HTCons px HTNil) -> f px) (HTCons x HTNil)

-- | 1-input, scalar-output scoped rematerialization.
remat1Scalar ::
  forall i a b.
  (IxSet i, TensorScalar a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Expr b) ->
  Tab i (Expr a) ->
  Expr b
remat1Scalar nm f x =
  remat1 nm (\px -> forIx @IxUnit (\_ -> f px)) x ! IxUnit

-- | 2-input, 1-output scoped rematerialization.
remat2 ::
  forall i1 i2 o a1 a2 b.
  (IxSet i1, IxSet i2, IxSet o, TensorScalar a1, TensorScalar a2, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
remat2 nm f x1 x2 =
  remat nm (\(HTCons px1 (HTCons px2 HTNil)) -> f px1 px2) (HTCons x1 (HTCons x2 HTNil))

-- | 2-input, scalar-output scoped rematerialization.
remat2Scalar ::
  forall i1 i2 a1 a2 b.
  (IxSet i1, IxSet i2, TensorScalar a1, TensorScalar a2, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
remat2Scalar nm f x1 x2 =
  remat2 nm (\px1 px2 -> forIx @IxUnit (\_ -> f px1 px2)) x1 x2 ! IxUnit

--------------------------------------------------------------------------------
-- 2. Explicit Region Checkpointing & Checkpointed Scan
--------------------------------------------------------------------------------

-- | Mark a tensor table as a reverse-mode AD checkpoint boundary: interior
-- activations inside @tab@ will not be retained across the outer backward pass
-- and will instead be rematerialized during the backward callback.
checkpoint :: (TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
checkpoint = checkpointTab

-- | Mark every tensor\/scalar leaf in a structured 'ADArg' as a reverse-mode
-- AD checkpoint boundary.
checkpointAD :: (ADArg x) => x -> x
checkpointAD = adMapTabs checkpointTab

-- | Alias for 'checkpoint' on tensor tables.
checkpointTab :: (TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
checkpointTab =
  annotateTab (insertPrimAttr checkpointAttrKey CheckpointRegion emptyPrimAttrs)

-- | Mark a scalar expression as a reverse-mode AD checkpoint boundary.
checkpointExpr :: (TensorScalar a) => Expr a -> Expr a
checkpointExpr =
  annotateExpr (insertPrimAttr checkpointAttrKey CheckpointRegion emptyPrimAttrs)

-- | Wrap a pure tensor function so its output is checkpointed for reverse-mode AD.
checkpointFn ::
  (TensorScalar b) =>
  (Tab i (Expr a) -> Tab j (Expr b)) ->
  Tab i (Expr a) ->
  Tab j (Expr b)
checkpointFn f x = checkpointTab (f x)

-- | Sequential scan 'scanIx' annotated with a checkpoint segment stride @B@
-- (e.g., @B = ceiling (sqrt T)@). Reverse-mode AD stores only boundary carries
-- every @B@ steps and rematerializes each @B@-element segment locally.
checkpointScanIx ::
  (IxSet i, TensorScalar a) =>
  Int ->
  Expr a ->
  Tab i (Expr a) ->
  (Expr a -> Expr a -> Expr a) ->
  Tab i (Expr a)
checkpointScanIx stride initE xs stepFn =
  let b = max 1 stride
      attrs = insertPrimAttr checkpointAttrKey (CheckpointScan b) emptyPrimAttrs
   in annotateTab attrs (scanIx initE xs stepFn)

-- | Configure a 'CompileConfig' to use the HiGHS ILP optimizer with
-- Checkmate-style activation checkpointing/rematerialization under the given
-- scratchpad memory budget in bytes.
withMemoryBudget :: Int -> CompileConfig -> CompileConfig
withMemoryBudget budgetBytes cfg =
  let ilpCfg = case ilpOptTier (ccILPConfig cfg) of
        ILPTierGreedy -> defaultCPUILPConfig {ilpMemoryBudgetBytes = Just budgetBytes}
        _ -> (ccILPConfig cfg) {ilpMemoryBudgetBytes = Just budgetBytes}
   in cfg {ccILPConfig = ilpCfg}
