{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Janus.Command.Range
  ( LoopHint (..),
    defaultLoopHint,
    unrollHint,
    ivdepHint,
    stepHint,
    CmdRange (..),
  )
where

import Control.Lens ((%~), (&))
import Control.Monad (when)
import Control.Monad.Reader (asks)
import Data.Functor.Identity (Identity (..))
import Data.Int
import Data.Loc (noLoc)
import Data.Proxy
import GHC.Generics (Generic)
import Janus.Backend.C.Quote (captureBlock_, freshCVar, getCType, jcStms)
import Janus.Backend.C.Raw
import Janus.Command.Ref
import Janus.Command.While
import Janus.Expression.Ord
import Janus.Typed
import Language.C.Syntax (BlockItem (..), Stm (..))

-- | Compiler codegen hints attached to a structured 'rangeHintM' loop.
data LoopHint = LoopHint
  { -- | @Just 0@ = full unroll (@#pragma unroll@), @Just k@ (@k > 1@) = unroll by @k@.
    lhUnroll :: !(Maybe Int),
    -- | Emit @#pragma GCC ivdep@ on CPU C backends (safe when pointers are non-aliasing).
    lhIvdep :: !Bool,
    -- | Positive compile-time loop stride (@1@ = standard @i++@).
    lhStep :: !Int64
  }
  deriving stock (Eq, Ord, Show, Read, Generic)

defaultLoopHint :: LoopHint
defaultLoopHint = LoopHint Nothing False 1

unrollHint :: Int -> LoopHint
unrollHint k = defaultLoopHint {lhUnroll = Just k}

ivdepHint :: LoopHint
ivdepHint = defaultLoopHint {lhIvdep = True}

stepHint :: Int64 -> LoopHint
stepHint s = defaultLoopHint {lhStep = max 1 s}

class (JanusTyped e Int64, ExpOrd e Int64, Num (e Int64)) => CmdRange m e | m -> e, e -> m where
  rangeM :: e Int64 -> e Int64 -> (e Int64 -> m ()) -> m ()
  default rangeM ::
    (JanusTyped e Bool, CmdRef m e, CmdWhile m e) =>
    e Int64 ->
    e Int64 ->
    (e Int64 -> m ()) ->
    m ()
  rangeM l u body = do
    r <- newRef l
    whileM (l `lt` u) $ \c -> do
      r' <- readRef r
      r'' <- letM $ r' + 1
      body r'
      writeRef r r''
      writeRef c (r'' `lt` u)

  rangeHintM :: LoopHint -> e Int64 -> e Int64 -> (e Int64 -> m ()) -> m ()
  default rangeHintM ::
    (JanusTyped e Bool, CmdRef m e, CmdWhile m e) =>
    LoopHint ->
    e Int64 ->
    e Int64 ->
    (e Int64 -> m ()) ->
    m ()
  rangeHintM hint l u body
    | lhStep hint <= 1 = rangeM l u body
    | otherwise = do
        let st = fromIntegral (lhStep hint)
        r <- newRef l
        whileM (l `lt` u) $ \c -> do
          r' <- readRef r
          r'' <- letM $ r' + st
          body r'
          writeRef r r''
          writeRef c (r'' `lt` u)

instance CmdRange IO Identity where

instance CmdRange (JanusCMT t) (JanusCT t) where
  rangeM ::
    forall a.
    (JanusCTyped a) =>
    JanusCT t a ->
    JanusCT t a ->
    (JanusCT t a -> JanusCMT t ()) ->
    JanusCMT t ()
  rangeM (JanusC l) (JanusC u) body = do
    RVal l' <- liftJanusCM l
    RVal u' <- liftJanusCM u
    idxTy <- getCType (Proxy @a)
    (idxId, idxExp) <- freshCVar "i"
    bodyItems <- captureBlock_ (body (JanusC (pure (RVal idxExp))))
    [jcStms| for ($ty:idxTy $id:idxId = $exp:l'; $id:idxId < $exp:u'; $id:idxId++) { $items:bodyItems } |]

  rangeHintM hint (JanusC l) (JanusC u) body = do
    RVal l' <- liftJanusCM l
    RVal u' <- liftJanusCM u
    backend <- asks _jcfiBackend
    idxTy <- getCType (Proxy @Int64)
    (idxId, idxExp) <- freshCVar "i"
    bodyItems <- captureBlock_ (body (JanusC (pure (RVal idxExp))))
    let emitPragma p =
          modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (Pragma p noLoc)])
    case lhUnroll hint of
      Just 0 ->
        case backend of
          JCUDA -> emitPragma "unroll"
          JC -> emitPragma "GCC unroll 16"
      Just k | k > 1 ->
        case backend of
          JCUDA -> emitPragma ("unroll " <> show k)
          JC -> emitPragma ("GCC unroll " <> show k)
      _ -> pure ()
    when (lhIvdep hint && backend == JC) $
      emitPragma "GCC ivdep"
    let stepVal = max 1 (lhStep hint)
    if stepVal <= 1
      then [jcStms| for ($ty:idxTy $id:idxId = $exp:l'; $id:idxId < $exp:u'; $id:idxId++) { $items:bodyItems } |]
      else
        let stExp = signedIntConst stepVal
         in [jcStms| for ($ty:idxTy $id:idxId = $exp:l'; $id:idxId < $exp:u'; $id:idxId += $exp:stExp) { $items:bodyItems } |]
