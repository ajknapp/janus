{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Shared scalar helpers and multi-backend iterative runners for
-- @janus-examples@.
--
-- Delegates iterative compilation and execution to core
-- 'Janus.Tensor.Pack.iterateStepPtrs' (which hoists IR fusion and scheduling
-- via 'Janus.Tensor.Compile.compileTensorPtrs').
module Janus.Examples.Common.Tensor
  ( -- * Scalar Helpers
    clampE,
    maxE,
    minE,

    -- * Multi-Step Functional State Iterators (C / IO / CUDA)
    runIterate,
    runIterateWithCtx,
  )
where

import Control.Monad (forM_)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign.Ptr (Ptr)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, PortableC, withJanusCCachedByKey)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI (CommonOpts (..), ExampleBackend (..), mkCUDACompileConfig, mkCompileConfig)
import Janus.Tensor

-- | Clamp a scalar expression to @[lo, hi]@.
clampE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a -> Expr a
clampE lo hi x = select (x .< lo) lo (select (x .> hi) hi x)

-- | Scalar maximum via 'select'.
maxE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
maxE a b = select (a .>= b) a b

-- | Scalar minimum via 'select'.
minE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
minE a b = select (a .<= b) a b

-- | Iterate a purely functional step function
-- @stepFn :: Expr Int64 -> Tab ctx (Expr Double) -> Tab st (Expr Double) -> Tab ('IxSum st diag) (Expr Double)@
-- for @nSteps@ iterations, collecting per-step diagnostics @diag@ into a flat
-- @[nSteps, size(diag)]@ vector and returning @(finalState, allDiags)@.
runIterateWithCtx ::
  forall ctx st diag.
  (IxSet ctx, IxSet st, IxSet diag) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  Int ->
  (Expr Int64 -> Tab ctx (Expr Double) -> Tab st (Expr Double) -> Tab (IxSum st diag) (Expr Double)) ->
  VS.Vector Double ->
  VS.Vector Double ->
  IO (VS.Vector Double, VS.Vector Double)
runIterateWithCtx opts bCfg dEnv nSteps stepFn ctxVec initVec
  | nSteps <= 0 = pure (initVec, VS.empty)
  | otherwise = do
      let stSize = sixEvalSize dEnv (six @st)
          diagSize = sixEvalSize dEnv (six @diag)
          nStepsI = fromIntegral nSteps :: Int64
          stepCfg = (mkCompileConfig opts) {ccUseParallel = False}
      mFinal <- VSM.new stSize
      mDiags <- VSM.new (nSteps * diagSize)
      VS.unsafeWith ctxVec $ \pCtx ->
        VS.unsafeWith initVec $ \pInit ->
          VSM.unsafeWith mFinal $ \pFinal ->
            VSM.unsafeWith mDiags $ \pDiags ->
              case optBackend opts of
                BackendC ->
                  let semKey = iterateStepCacheKey @ctx @st @diag @Double stepCfg dEnv stepFn
                      cLoop ::
                        JanusCCSE Int64 ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCCSE (Ptr Double) ->
                        JanusCMCSE ()
                      cLoop = iterateStepPtrs @ctx @st @diag @Double stepCfg dEnv stepFn
                   in withJanusCCachedByKey @PortableC semKey bCfg cLoop (\fn -> fn nStepsI pCtx pInit pFinal pDiags)
                BackendIO ->
                  iterateStepPtrs @ctx @st @diag @Double
                    stepCfg
                    dEnv
                    stepFn
                    (Identity nStepsI)
                    (Identity pCtx)
                    (Identity pInit)
                    (Identity pFinal)
                    (Identity pDiags)
                BackendCUDA -> do
                  let loop t cur
                        | t >= nSteps =
                            forM_ [0 .. stSize - 1] $ \k -> VSM.write mFinal k (cur VS.! k)
                        | otherwise = do
                            out <-
                              runTensorCUDAIO
                                (mkCUDACompileConfig opts)
                                dEnv
                                stepFn
                                (fromIntegral t :: Int64)
                                ctxVec
                                cur
                            let nextSt = VS.slice 0 stSize out
                                base = t * diagSize
                            forM_ [0 .. diagSize - 1] $ \k -> VSM.write mDiags (base + k) (out VS.! (stSize + k))
                            loop (t + 1) nextSt
                  loop 0 initVec
      (,) <$> VS.unsafeFreeze mFinal <*> VS.unsafeFreeze mDiags

-- | Context-free specialization of 'runIterateWithCtx'.
runIterate ::
  forall st diag.
  (IxSet st, IxSet diag) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  Int ->
  (Expr Int64 -> Tab st (Expr Double) -> Tab (IxSum st diag) (Expr Double)) ->
  VS.Vector Double ->
  IO (VS.Vector Double, VS.Vector Double)
runIterate opts bCfg dEnv nSteps stepFn =
  runIterateWithCtx @IxUnit opts bCfg dEnv nSteps (\t _ st -> stepFn t st) (VS.singleton 0.0)
