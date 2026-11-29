{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Activation checkpointing combinators for reverse-mode automatic
-- differentiation in @Janus.Tensor.AD@:
--
-- 1. Explicit region checkpointing ('checkpoint', 'checkpointTab',
--    'checkpointExpr', 'checkpointFn'): tags IR subgraphs via 'PrimAttrMap'
--    (@\"ad_checkpoint\"@) so reverse-mode AD discards interior activations and
--    rematerializes the subgraph inside its backward continuation callback.
-- 2. Segmented @O(sqrt T)@ scan checkpointing ('checkpointScanIx'): marks
--    sequential 'NScan' nodes with a segment stride @B@ so reverse-mode AD
--    stores only @ceil(T / B)@ boundary carries and recomputes each segment
--    locally in reverse.
-- 3. Integration with Checkmate MILP rematerialization
--    ("Janus.Tensor.Compile.ILP.Remat") via 'withMemoryBudget'.
module Janus.Tensor.AD.Checkpoint
  ( -- * Explicit Region Checkpointing
    checkpoint,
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

import Janus.Tensor.AD.Types (CheckpointAttr (..), checkpointAttrKey)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.ILP (ILPConfig (..), OptBackend (..), defaultCPUILPConfig)
import Janus.Tensor.DSL (annotateExpr, annotateTab, scanIx)
import Janus.Tensor.IR (Expr, RawExpr (..), RawNode (..), Tab)
import Janus.Tensor.Index (IxSet)
import Janus.Tensor.Lower.CPU (CompileConfig (..))
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, lookupPrimAttr)

-- | Mark a tensor table as a reverse-mode AD checkpoint boundary: interior
-- activations inside @tab@ will not be retained across the outer backward pass
-- and will instead be rematerialized during the backward callback.
checkpoint :: (TensorScalar a) => Tab i (Expr a) -> Tab i (Expr a)
checkpoint = checkpointTab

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

-- | Check whether a 'RawNode' carries an AD checkpoint annotation.
isCheckpointNode :: RawNode i a -> Maybe CheckpointAttr
isCheckpointNode (NAnnotate _ attrs _) = lookupPrimAttr checkpointAttrKey attrs
isCheckpointNode _ = Nothing

-- | Check whether a 'RawExpr' carries an AD checkpoint annotation.
isCheckpointExpr :: RawExpr a -> Maybe CheckpointAttr
isCheckpointExpr (EAnnotate _ attrs _) = lookupPrimAttr checkpointAttrKey attrs
isCheckpointExpr _ = Nothing

-- | Configure a 'CompileConfig' to use the HiGHS ILP optimizer with
-- Checkmate-style activation checkpointing/rematerialization under the given
-- scratchpad memory budget in bytes.
withMemoryBudget :: Int -> CompileConfig -> CompileConfig
withMemoryBudget budgetBytes cfg =
  let ilpCfg = case ccOptBackend cfg of
        OptILP c -> c {ilpMemoryBudgetBytes = Just budgetBytes}
        OptClassic -> defaultCPUILPConfig {ilpMemoryBudgetBytes = Just budgetBytes}
   in cfg {ccOptBackend = OptILP ilpCfg}
