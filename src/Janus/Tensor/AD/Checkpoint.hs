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
--    'remat1Scalar', 'remat2', 'remat2Scalar'): wraps any pure function
--    @f :: x -> y@ over plain 'ADArg' types ('Tab', 'Expr', '(:&:)', tuples,
--    or 'GHC.Generics.Generic' records) as an atomic reverse-mode boundary.
--    Interior activations are excluded from the outer AD tape and
--    rematerialized transiently during VJP with zero-copy fwd\/bwd CSE
--    isolation, freeing forward scratchpad memory immediately even without
--    enabling Checkmate MILP. Forward-mode JVP and 2nd-order Forward Laplacian
--    (DOF) pass straight through with zero recomputation.
-- 2. **Explicit region checkpointing** ('checkpoint', 'checkpointAD',
--    'checkpointTab', 'checkpointExpr', 'checkpointFn'): tags IR subgraphs via
--    'PrimAttrMap' (@\"ad_checkpoint\"@) so reverse-mode AD stops at nested
--    checkpoint\/custom boundaries, discards interior activations, and
--    rematerializes each region in @O(K)@ total work with fwd\/bwd CSE
--    isolation.
-- 3. **Segmented @O(sqrt T)@ scan checkpointing** ('checkpointScanIx'): marks
--    sequential 'NScan' nodes with a segment stride @B@ so reverse-mode AD
--    stores only @ceil(T / B)@ boundary carries and recomputes each segment
--    locally in reverse.
-- 4. **Integration with Checkmate MILP rematerialization**
--    ("Janus.Tensor.Compile.ILP.Remat") via 'withMemoryBudget'.
module Janus.Tensor.AD.Checkpoint
  ( -- * Explicit-Boundary Scoped Rematerialization (`remat`)
    remat,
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
import Janus.Tensor.AD.Forward (adCollectInputNames, adSubstInputs)
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    adExtractGrads,
    adMapTabs,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Reverse (vjpMultiNodeHeteroWith)
import Janus.Tensor.AD.Types
  ( CheckpointAttr (..),
    CustomNodeADCall (..),
    SomeRawNodeAny (..),
    checkpointAttrKey,
    computeCustomADCallId,
    defaultADConfig,
    isCheckpointExpr,
    isCheckpointNode,
    mkCustomNodeADAttrs,
    mkRematBarrierAttrs,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.ILP (ILPConfig (..), ILPOptTier (..), defaultCPUILPConfig)
import Janus.Tensor.DSL
  ( annotateExpr,
    annotateTab,
    scanIx,
  )
import Janus.Tensor.IR (Expr, Tab, mkAnnotateNode)
import Janus.Tensor.Index (IxSet)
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

-- | Explicit-boundary scoped rematerialization for ANY pure Tensor-DSL
-- function @f :: x -> y@ over plain 'ADArg' types ('Tab', 'Expr', '(:&:)',
-- tuples, or 'GHC.Generics.Generic' records).
--
-- * Forward pass executes @f x@ with zero copy overhead.
-- * Outer reverse-mode AD stops at @x@, excluding all interior activations from
--   the AD tape.
-- * Backward VJP recomputes interior nodes over zero-copy remat-tagged boundary
--   inputs so Merkle CSE never merges forward and backward activations.
-- * Forward-mode JVP and 2nd-order Forward Laplacian (DOF) pass straight through.
remat ::
  forall x y.
  (ADArg x, ADArg y) =>
  Text.Text ->
  (x -> y) ->
  x ->
  y
remat nm f x =
  let yOut = f x
      inBoxes = adToNodes x
      outBoxes = adToNodes yOut
      cid = computeCustomADCallId ("remat:" <> nm) inBoxes (length outBoxes)
      vjpFn pInsRaw _ outCotsRaw =
        let pIn = adRebuildFromNodes ("remat(" <> Text.unpack nm <> "):primalIns") pInsRaw x
            outCot = adRebuildFromNodes ("remat(" <> Text.unpack nm <> "):outCots") outCotsRaw yOut
            used = adCollectInputNames pIn <> adCollectInputNames outCot
            (symX, namedX) = adMkSymbolic "__ad_remat" used pIn
            inNms = map fst namedX
            ySym = f symX
            ySymBoxes = adToNodes ySym
            cotBoxes = adToNodes outCot
            rootCots = zipWithChecked ("remat(" <> Text.unpack nm <> "): output/cotangent mismatch") ySymBoxes cotBoxes
            (_, grads0) = vjpMultiNodeHeteroWith defaultADConfig rootCots
            scopeTag = nm <> ":" <> Text.pack (show cid)
            replMap = buildRematReplMap scopeTag inNms pInsRaw
            barIn0 = adExtractGrads grads0 inNms pIn
            barIn = adSubstInputs replMap barIn0
         in adToNodes barIn
      call =
        CustomNodeADCall
          { cnacId = cid,
            cnacName = "remat:" <> nm,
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
  (IxSet i, IxSet o, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab o (Expr b)) ->
  Tab i (Expr a) ->
  Tab o (Expr b)
remat1 = remat

-- | 1-input, scalar-output scoped rematerialization.
remat1Scalar ::
  forall i a b.
  (IxSet i, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Expr b) ->
  Tab i (Expr a) ->
  Expr b
remat1Scalar = remat

-- | 2-input, 1-output scoped rematerialization.
remat2 ::
  forall i1 i2 o a1 a2 b.
  ( IxSet i1,
    IxSet i2,
    IxSet o,
    TensorScalar a1,
    Floating a1,
    Show a1,
    TensorScalar a2,
    Floating a2,
    Show a2,
    TensorScalar b,
    Floating b,
    Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab o (Expr b)) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab o (Expr b)
remat2 nm f x1 x2 = remat nm (\(a, b) -> f a b) (x1, x2)

-- | 2-input, scalar-output scoped rematerialization.
remat2Scalar ::
  forall i1 i2 a1 a2 b.
  ( IxSet i1,
    IxSet i2,
    TensorScalar a1,
    Floating a1,
    Show a1,
    TensorScalar a2,
    Floating a2,
    Show a2,
    TensorScalar b,
    Floating b,
    Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Expr b) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr b
remat2Scalar nm f x1 x2 = remat nm (\(a, b) -> f a b) (x1, x2)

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
