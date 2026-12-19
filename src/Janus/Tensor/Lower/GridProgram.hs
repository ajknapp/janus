{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Shared cooperative grid wave driver for both CPU Argobots
-- ("Janus.Tensor.Lower.CPU.Grid") and CUDA single-kernel cooperative lowering
-- ("Janus.Tensor.Lower.CUDA").
--
-- Centralizes wavefront scheduling, extra-scratch base alignment, block-0
-- contiguous-run collapse, and barrier insertion so both backends share one
-- authoritative wave execution model.
module Janus.Tensor.Lower.GridProgram
  ( planClusterWaves,
    execGridWaves,
    execGridWavesWithBlock0,
  )
where

import Control.Monad (unless)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.Schedule (BufferSlot (..), align64)
import Janus.Tensor.IR (Digest)
import Janus.Tensor.Lower.GridSync
  ( GridStageAccess (..),
    resolveDigestAlias,
    scheduleGridWavesWithMinWaves,
  )

-- | Compute @(extraBaseOff, waves)@ for a 'ClusterPlan' using a backend's
-- per-cluster 'GridStageAccess' analyzer.
planClusterWaves ::
  ClusterPlan ->
  (Int -> Map.Map Digest (Int, Int) -> Int -> FusedCluster -> GridStageAccess) ->
  (Int, [[((Int, FusedCluster), GridStageAccess)]])
planClusterWaves plan mkAccess =
  let allSlots = Map.elems (cpSlots plan) <> concatMap Map.elems (IM.elems (cpStepSlots plan))
      interPeak = foldl' (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 allSlots
      extraBaseOff = align64 interPeak
      aliases = cpAliases plan
      resolveA = resolveDigestAlias aliases
      digMeta =
        Map.fromList
          [(resolveA d, (nEl, eB)) | cl <- cpClusters plan, (d, nEl, eB) <- clusterManifestOutputs cl]
      minWaves =
        if IM.size (cpClusterWaves plan) == length (cpClusters plan)
          then cpClusterWaves plan
          else IM.empty
      waves =
        scheduleGridWavesWithMinWaves
          minWaves
          [ ((stepIdx, cl), mkAccess extraBaseOff digMeta stepIdx cl)
            | (stepIdx, cl) <- zip [0 :: Int ..] (cpClusters plan)
          ]
   in (extraBaseOff, waves)

-- | Execute scheduled waves sequentially with @syncGridAct@ strictly between
-- consecutive waves (zero trailing barrier after the final wave).
{-# INLINABLE execGridWaves #-}
execGridWaves ::
  (Monad m) =>
  m () -> -- ^ Grid-wide barrier between waves
  (a -> m ()) -> -- ^ Execute a single stage in a wave
  [[(a, GridStageAccess)]] ->
  m ()
execGridWaves syncGridAct runOne = go
  where
    go [] = pure ()
    go [w] = mapM_ (runOne . fst) w
    go (w : rest) = do
      mapM_ (runOne . fst) w
      syncGridAct
      go rest

-- | Execute scheduled waves with CUDA block-0 contiguous-run collapse:
-- runs of 2+ consecutive all-'gsaBlock0Only' waves execute inside a single
-- @withBlock0@ guard using fast CTA @syncBlockAct@ barriers, emitting
-- @syncGridAct@ only when transitioning back to grid-wide waves.
{-# INLINABLE execGridWavesWithBlock0 #-}
execGridWavesWithBlock0 ::
  (Monad m) =>
  m () -> -- ^ Grid-wide barrier
  m () -> -- ^ CTA-local block barrier
  (m () -> m ()) -> -- ^ Guard executing action only on block 0
  (a -> m ()) -> -- ^ Execute a single stage in a wave
  [[(a, GridStageAccess)]] ->
  m ()
execGridWavesWithBlock0 syncGridAct syncBlockAct withBlock0 runOne = go
  where
    isB0Wave w = not (null w) && all (gsaBlock0Only . snd) w
    goB [] = pure ()
    goB [bw] = mapM_ (runOne . fst) bw
    goB (bw : bRest) = do
      mapM_ (runOne . fst) bw
      syncBlockAct
      goB bRest
    go [] = pure ()
    go ws@(w : rest)
      | isB0Wave w =
          let (b0Runs, afterB0) = span isB0Wave ws
           in if length b0Runs >= 2
                then do
                  withBlock0 (goB b0Runs)
                  unless (null afterB0) syncGridAct
                  go afterB0
                else do
                  mapM_ (runOne . fst) w
                  unless (null rest) syncGridAct
                  go rest
      | otherwise = do
          mapM_ (runOne . fst) w
          unless (null rest) syncGridAct
          go rest
