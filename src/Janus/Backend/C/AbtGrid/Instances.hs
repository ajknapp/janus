{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Derived Janus scalar, SIMD, fixpoint, CSE, atomic, sync, shared-memory,
-- warp-shuffle, async-copy, and WMMA instances for the Argobots CUDA-emulating
-- C grid backend ('JanusAbtGridM', 'JanusAbtGrid').
module Janus.Backend.C.AbtGrid.Instances
  ( SIMDVector (..),
    SIMDMask (..),
  )
where

import Control.Lens ((%~), (&), (.~), (^.))
import Control.Lens.At (ix)
import Control.Monad (when)
import Control.Monad.Reader (ReaderT (..), ask, lift, local)
import Control.Monad.State (gets, modify)
import Data.Constraint (Dict (..))
import Data.Data (Data, gmapQ)
import Data.Int (Int32, Int64)
import qualified Data.Kind as K
import Data.List (isInfixOf)
import Data.Loc (noLoc)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Monoid (appEndo)
import qualified Data.Set as Set
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, cast)
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Backend.C.AbtGrid.Types
import Janus.Backend.C.CUDA.AsyncCopy (CmdAsyncCopy (..))
import Janus.Backend.C.CUDA.Atomic
  ( CmdAtomic (..),
    CmdAtomicAdd (..),
    CmdAtomicBits (..),
    CmdAtomicMinMax (..),
  )
import Janus.Backend.C.CUDA.SharedMem (CmdSharedMem (..))
import Janus.Backend.C.CUDA.Types (CmdSync (..))
import Janus.Backend.C.CUDA.WMMA (CmdWMMA (..))
import Janus.Backend.C.CUDA.Warp (CmdWarpShuffle (..))
import Janus.Backend.C.Quote (freshCVar, getCType, jcStms)
import Janus.Backend.C.Raw
  ( JCType (..),
    JanusCM,
    JanusCMT,
    JanusCT (..),
    JanusCTyped,
    RVal (..),
    addHeader,
    appendBlock,
    finishFunction_,
    getFunction,
    getJanusCType,
    jcfBlock,
    jcfParams,
    jcfProtos,
    jcfSharedCurOff,
    jcfSharedPeakBytes,
    jcfType,
    jcfiIsLocal,
    jcfiName,
    jcTypeQuals,
    liftJanusCM,
    mangleJanusLocalName,
    mkArgId,
    modifyFunction,
    setTypeQualifiers,
  )
import Janus.CSE.Instances ()
import Janus.Constraints (CmdJanus, CmdLocalFun (..))
import Janus.CSE.Types
  ( CSEExp,
    CSESIMDTarget (..),
    CSETargetExp (..),
    SIMDMaskWitness (..),
    SIMDVecWitness (..),
  )
import Janus.Command.Cond (whenM_)
import Janus.Command.Memory (CmdPrefetch (..), CmdStackArray (..))
import Janus.Command.Parallel (CmdParallel (..))
import Janus.Control.Reader.Base (ReaderExp (..), SIMDMask (..), SIMDVector (..))
import Janus.Control.Reader.TH (deriveJanusReader)
import Janus.Expression.Ord (lt)
import Janus.Expression.SIMD (SIMDShape)
import Janus.Fix
  ( ExpFix (..),
    LocalArgs (..),
    jfixLocalArgsM,
    localArgsTypeReps,
    mapLocalArgs,
  )
import Janus.SPMD.Types (SIMDPair)
import Janus.Typed (JanusTyped)
import Language.C.Syntax
  ( BlockItem (..),
    Decl (..),
    DeclSpec (..),
    Exp (..),
    Id (..),
    Init (..),
    InitGroup (..),
    Param (..),
    Params (..),
    Stm (..),
    TypeQual (..),
    TypeSpec (..),
  )
import Text.PrettyPrint.Mainland (pretty)
import Text.PrettyPrint.Mainland.Class (ppr)

deriveJanusReader abtGridReaderSpec

abtThreadCtxParam :: Param
abtThreadCtxParam =
  Param
    (Just (Id "janus_tctx" noLoc))
    (DeclSpec [] [Tconst noLoc] (Tnamed (Id "janus_abt_thread_ctx" noLoc) [] noLoc) noLoc)
    (Ptr [] (DeclRoot noLoc) noLoc)
    noLoc

paramsHasTctx :: Params -> Bool
paramsHasTctx (Params (Param (Just (Id "janus_tctx" _)) _ _ _ : _) _ _) = True
paramsHasTctx _ = False

blockMentionsTctx :: [BlockItem] -> Bool
blockMentionsTctx = go
  where
    go :: forall d. (Data d) => d -> Bool
    go x =
      case cast x of
        Just (Id nm _) -> nm == "janus_tctx"
        _ -> case cast x of
          Just (EscStm s _) -> "janus_tctx" `isInfixOf` s
          _ -> case cast x of
            Just (EscExp s _) -> "janus_tctx" `isInfixOf` s
            _ -> or (gmapQ go x)

extractAbtLocalArgsC :: LocalArgs (JanusCT t) ts -> JanusCM [Exp]
extractAbtLocalArgsC LANil = pure []
extractAbtLocalArgsC (LACons (JanusCT m) rest) = do
  RVal e <- m
  es <- extractAbtLocalArgsC rest
  pure (e : es)

makeFormalAbtLocalArgsC :: forall t proxy ts. Int -> LocalArgs proxy ts -> (Int, JanusCM [Param], LocalArgs (JanusCT t) ts)
makeFormalAbtLocalArgsC n LANil = (n, pure [], LANil)
makeFormalAbtLocalArgsC n (LACons (_ :: proxy a) rest) =
  let aid = mkArgId n
      mkP = do
        JCType spec dec <- getJanusCType (Proxy @a)
        pure (Param (Just aid) spec dec noLoc)
      formalHead = JanusCT (pure (RVal (Var aid noLoc)))
      (n', mkPs, formalRest) = makeFormalAbtLocalArgsC (n + 1) rest
   in (n', (:) <$> mkP <*> mkPs, LACons formalHead formalRest)

emitAbtVoidCallSite :: String -> Maybe Params -> JanusCM [Exp] -> JanusCMT t ()
emitAbtVoidCallSite name mbParams argsM = do
  args' <- liftJanusCM argsM
  let callExp = FnCall (Var (Id name noLoc) noLoc) args' noLoc
  case mbParams of
    Nothing -> pure ()
    Just params'' -> do
      fi <- ask
      let rSpec = DeclSpec [] [] (Tvoid noLoc) noLoc
          rDec = DeclRoot noLoc
          proto =
            InitGroup
              (setTypeQualifiers (jcTypeQuals fi) rSpec)
              []
              [Init (Id name noLoc) (Proto rDec params'' noLoc) Nothing Nothing [] noLoc]
              noLoc
      modifyFunction $ \f -> f & jcfProtos %~ Set.insert proto
  modifyFunction $ \fn -> fn & jcfBlock %~ flip appendBlock [BlockStm $ Exp (Just callExp) noLoc]

instance {-# OVERLAPPING #-} CmdLocalFun (JanusAbtGridM t) (JanusAbtGrid t) where
  emitLocalFunArgsM name step args =
    AbtGridT $
      ReaderT $ \ti ->
        liftAbtGridE
          <$> jfixLocalArgsM
            name
            ( \selfC argsC ->
                runAbtGridT ti $
                  getAbtGridE
                    <$> step
                      (\a -> AbtGridT (lift (liftAbtGridE <$> selfC (mapLocalArgs getAbtGridE a))))
                      (mapLocalArgs liftAbtGridE argsC)
            )
            (mapLocalArgs getAbtGridE args)
  emitLocalFunArgsM_ name step actualArgs =
    AbtGridT $
      ReaderT $ \ti -> do
        fi <- ask
        let cActualArgs = mapLocalArgs getAbtGridE actualArgs
            inTys = localArgsTypeReps cActualArgs
            mangled = mangleJanusLocalName name inTys []
            funInfo = fi & jcfiName .~ mangled & jcfiIsLocal .~ True
            (_, paramsM, formalCArgs) = makeFormalAbtLocalArgsC @t 0 cActualArgs
        _ <- liftJanusCM paramsM
        mExisting <- gets (Map.lookup mangled)
        (paramsFinal, needsTctx) <- case mExisting of
          Just fn
            | isJust (fn ^. jcfType) ->
                let ps = fn ^. jcfParams
                 in pure (ps, paramsHasTctx ps)
          _ -> do
            localParams <- liftJanusCM (local (const funInfo) paramsM)
            let baseParams = Params localParams False noLoc
                selfFake callArgs =
                  AbtGridT $
                    lift $
                      emitAbtVoidCallSite mangled Nothing (extractAbtLocalArgsC (mapLocalArgs getAbtGridE callArgs))
            local (const funInfo) $ do
              _ <- getFunction
              modify $ \s -> s & ix mangled . jcfParams .~ baseParams
              runAbtGridT ti (step selfFake (mapLocalArgs liftAbtGridE formalCArgs))
              finishFunction_
            mBuilt <- gets (Map.lookup mangled)
            let usesTctx = maybe False (\fn -> blockMentionsTctx (appEndo (fn ^. jcfBlock) [])) mBuilt
                finalPs =
                  if usesTctx
                    then Params (abtThreadCtxParam : localParams) False noLoc
                    else baseParams
            when usesTctx $
              modify $ \s -> s & ix mangled . jcfParams .~ finalPs
            pure (finalPs, usesTctx)
        let callArgsM =
              if needsTctx
                then (Var (Id "janus_tctx" noLoc) noLoc :) <$> extractAbtLocalArgsC cActualArgs
                else extractAbtLocalArgsC cActualArgs
        emitAbtVoidCallSite mangled (Just paramsFinal) callArgsM

instance {-# OVERLAPPING #-} CmdJanus (JanusAbtGridM t) (JanusAbtGrid t)

instance (CSESIMDTarget e) => CSESIMDTarget (AbtGridE e) where
  cseSIMDVecWitness :: forall n a. (SIMDShape n a) => SIMDVecWitness (AbtGridE e) n a
  cseSIMDVecWitness =
    case cseSIMDVecWitness @e @n @a of
      SIMDVecWitness p -> SIMDVecWitness p
  cseSIMDMaskWitness :: forall n a. (SIMDShape n a) => SIMDMaskWitness (AbtGridE e) n a
  cseSIMDMaskWitness =
    case cseSIMDMaskWitness @e @n @a of
      SIMDMaskWitness p -> SIMDMaskWitness p
  cseOptimalGangWidth = cseOptimalGangWidth @e

instance (CSETargetExp e) => CSETargetExp (AbtGridE e) where
  cseTargetBool = cseTargetBool @e
  cseTargetInt32 = cseTargetInt32 @e
  cseTargetWord32 = cseTargetWord32 @e
  cseTargetInt64 = cseTargetInt64 @e
  cseTargetWord64 = cseTargetWord64 @e
  cseTargetCInt = cseTargetCInt @e
  cseTargetCFileP = cseTargetCFileP @e
  cseTargetCStr = cseTargetCStr @e
  cseTargetVoidPtr = cseTargetVoidPtr @e
  cseTargetPtr :: forall a. (JanusTyped (AbtGridE e) a) => Dict (JanusTyped (AbtGridE e) (Ptr a))
  cseTargetPtr = cseTargetPtr @e @a
  cseTargetPair :: forall a b. (JanusTyped (AbtGridE e) a, JanusTyped (AbtGridE e) b) => Dict (JanusTyped (AbtGridE e) (SIMDPair a b))
  cseTargetPair = cseTargetPair @e @a @b
  cseWrapVoidPtr (AbtGridE p) = AbtGridE (cseWrapVoidPtr p)
  cseUnwrapVoidPtr (AbtGridE p) = AbtGridE (cseUnwrapVoidPtr p)

class AbtGridCSEFix (e :: K.Type -> K.Type) (fn :: K.Type) | fn -> e where
  type AbtGridCSEFixInner fn :: K.Type
  toAbtGridCSEFix :: fn -> AbtGridCSEFixInner fn
  fromAbtGridCSEFix :: AbtGridCSEFixInner fn -> fn

instance AbtGridCSEFix e (AbtGridE (CSEExp e) a) where
  type AbtGridCSEFixInner (AbtGridE (CSEExp e) a) = CSEExp e a
  toAbtGridCSEFix (AbtGridE (ReaderExp x)) = x
  fromAbtGridCSEFix x = AbtGridE (ReaderExp x)

instance (AbtGridCSEFix e fn) => AbtGridCSEFix e (AbtGridE (CSEExp e) a -> fn) where
  type AbtGridCSEFixInner (AbtGridE (CSEExp e) a -> fn) = CSEExp e a -> AbtGridCSEFixInner fn
  toAbtGridCSEFix f = toAbtGridCSEFix . f . AbtGridE . ReaderExp
  fromAbtGridCSEFix g (AbtGridE (ReaderExp x)) = fromAbtGridCSEFix (g x)

instance
  (AbtGridCSEFix e fn, ExpFix (CSEExp e) (AbtGridCSEFixInner fn)) =>
  ExpFix (AbtGridE (CSEExp e)) fn
  where
  fun _ name step =
    fromAbtGridCSEFix $
      fun (Proxy @(CSEExp e)) name (toAbtGridCSEFix . step . fromAbtGridCSEFix)

--------------------------------------------------------------------------------
-- Stack Array, Prefetch & Atomic Instances on `(JanusAbtGridM t, JanusAbtGrid t)`
--------------------------------------------------------------------------------

instance CmdStackArray (JanusAbtGridM t) (JanusAbtGrid t) where
  withStackBytes n k =
    AbtGridT $
      ReaderT $ \ti ->
        withStackBytes n (\p -> runAbtGridT ti (k (liftAbtGridE p)))

instance CmdPrefetch (JanusAbtGridM t) (JanusAbtGrid t) where
  prefetchRead loc p = liftAbtGridM (prefetchRead loc (getAbtGridE p))
  prefetchWrite loc p = liftAbtGridM (prefetchWrite loc (getAbtGridE p))

instance CmdAtomic (JanusAbtGridM t) (JanusAbtGrid t) where
  atomicCAS32Ptr p c v = liftAbtGridE <$> liftAbtGridM (atomicCAS32Ptr (getAbtGridE p) (getAbtGridE c) (getAbtGridE v))
  atomicCAS64Ptr p c v = liftAbtGridE <$> liftAbtGridM (atomicCAS64Ptr (getAbtGridE p) (getAbtGridE c) (getAbtGridE v))

instance (CmdAtomicAdd (JanusCMT t) (JanusCT t) a) => CmdAtomicAdd (JanusAbtGridM t) (JanusAbtGrid t) a where
  atomicAddPtr p v = liftAbtGridE <$> liftAbtGridM (atomicAddPtr (getAbtGridE p) (getAbtGridE v))

instance (CmdAtomicMinMax (JanusCMT t) (JanusCT t) a) => CmdAtomicMinMax (JanusAbtGridM t) (JanusAbtGrid t) a where
  atomicMinPtr p v = liftAbtGridE <$> liftAbtGridM (atomicMinPtr (getAbtGridE p) (getAbtGridE v))
  atomicMaxPtr p v = liftAbtGridE <$> liftAbtGridM (atomicMaxPtr (getAbtGridE p) (getAbtGridE v))

instance (CmdAtomicBits (JanusCMT t) (JanusCT t) a) => CmdAtomicBits (JanusAbtGridM t) (JanusAbtGrid t) a where
  atomicAndPtr p v = liftAbtGridE <$> liftAbtGridM (atomicAndPtr (getAbtGridE p) (getAbtGridE v))
  atomicOrPtr p v = liftAbtGridE <$> liftAbtGridM (atomicOrPtr (getAbtGridE p) (getAbtGridE v))
  atomicXorPtr p v = liftAbtGridE <$> liftAbtGridM (atomicXorPtr (getAbtGridE p) (getAbtGridE v))

-- | Zero-launch serial 'CmdParallel' inside a single Argobots grid ULT,
-- intended for lead-thread (@globalTid == 0@) execution of legacy
-- 'KernelPrimSpec' CPU callbacks without spawning nested @parallel_for@ pools.
instance CmdParallel (JanusAbtGridM t) (JanusAbtGrid t) where
  parallelForRangeM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)

--------------------------------------------------------------------------------
-- CUDA-Emulating Synchronization, Shared Memory, Warp Shuffles, AsyncCopy, WMMA
--------------------------------------------------------------------------------

emitAbtSync :: String -> String -> JanusAbtGridM t ()
emitAbtSync hookName fnName =
  liftAbtGridM $
    modifyFunction
      ( \fn ->
          fn
            & jcfBlock
              %~ flip
                appendBlock
                [ BlockStm
                    ( EscStm
                        ( "if ("
                            <> hookName
                            <> " != NULL) { "
                            <> hookName
                            <> "(janus_tctx); } else { "
                            <> fnName
                            <> "(janus_tctx); }"
                        )
                        noLoc
                    )
                ]
      )

instance CmdSync (JanusAbtGridM t) where
  syncWarp = emitAbtSync "janus_abt_sync_warp_hook" "janus_abt_sync_warp"
  syncBlock = emitAbtSync "janus_abt_sync_block_hook" "janus_abt_sync_block"
  syncGrid = emitAbtSync "janus_abt_sync_grid_hook" "janus_abt_sync_grid"

instance CmdSharedMem (JanusAbtGridM t) (JanusAbtGrid t) where
  withSharedArray ::
    forall (n :: Nat) a r.
    (KnownNat n, Typeable a, Storable a, JanusCTyped a) =>
    Proxy n ->
    (JanusAbtGrid t (Ptr a) -> JanusAbtGridM t r) ->
    JanusAbtGridM t r
  withSharedArray pn k = do
    let len = max 1 (fromIntegral (natVal pn) :: Int)
        elemBytes = max 1 (sizeOf (undefined :: a))
        nBytes = ((len * elemBytes + 15) `div` 16) * 16
    elemTy <- getCType (Proxy @a)
    (vid, vexp) <- freshCVar "smem"
    curOff <- liftAbtGridM $ do
      addHeader "stdint.h"
      fn <- getFunction
      let off0 = fn ^. jcfSharedCurOff
          off1 = off0 + nBytes
      modifyFunction (\f -> f & jcfSharedCurOff .~ off1 & jcfSharedPeakBytes %~ max off1)
      pure off0
    let tyStr = pretty 200 (ppr elemTy)
        initCode = "(" <> tyStr <> " *)(void *)(janus_tctx->shared_mem + " <> show curOff <> ")"
        initExp = EscExp initCode noLoc
    [jcStms| $ty:elemTy *$id:vid = $exp:initExp; |]
    res <- k (liftAbtGridE (JanusCT (pure (RVal vexp))))
    liftAbtGridM $ modifyFunction (\f -> f & jcfSharedCurOff .~ curOff)
    pure res

emitAbtShfl ::
  forall t a.
  (JanusCTyped a) =>
  String ->
  JanusAbtGrid t a ->
  JanusAbtGrid t Int32 ->
  JanusAbtGridM t (JanusAbtGrid t a)
emitAbtShfl mode valE deltaE = do
  elemTy <- getCType (Proxy @a)
  (resId, resExp) <- freshCVar "shfl"
  RVal ev <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE valE)))
  RVal ed <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE deltaE)))
  let tyStr = pretty 200 (ppr elemTy)
      resStr = pretty 200 (ppr resId)
      sv = pretty 200 (ppr ev)
      sd = pretty 200 (ppr ed)
      syncCall =
        "if (janus_abt_sync_warp_hook != NULL) { janus_abt_sync_warp_hook(janus_tctx); } else { janus_abt_sync_warp(janus_tctx); }"
      srcExpr = case mode of
        "down" -> "int32_t _s = _lane + _d; _src = (_s >= 0 && _s < _ws) ? _s : _lane;"
        "up" -> "int32_t _s = _lane - _d; _src = (_s >= 0 && _s < _ws) ? _s : _lane;"
        "xor" -> "int32_t _s = _lane ^ _d; _src = (_s >= 0 && _s < _ws) ? _s : _lane;"
        _ -> "int32_t _s = _d & 31; _src = (_s < _ws) ? _s : 0;"
      code =
        unlines
          [ tyStr <> " " <> resStr <> ";",
            "{",
            "  volatile " <> tyStr <> " *_wb = (volatile " <> tyStr <> " *)janus_tctx->warp_buf;",
            "  int32_t _lane = (int32_t)janus_tctx->lane_id;",
            "  int32_t _ws = (int32_t)janus_tctx->warp_size;",
            "  int32_t _d = (int32_t)(" <> sd <> ");",
            "  _wb[_lane] = (" <> sv <> ");",
            "  " <> syncCall,
            "  int32_t _src = _lane;",
            "  " <> srcExpr,
            "  " <> resStr <> " = _wb[_src];",
            "  " <> syncCall,
            "}"
          ]
  liftAbtGridM $ do
    addHeader "stdint.h"
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])
  pure (liftAbtGridE (JanusCT (pure (RVal resExp))))

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Int32 where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Word32 where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Int64 where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Word64 where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Float where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdWarpShuffle (JanusAbtGridM t) (JanusAbtGrid t) Double where
  shflDownSync _ = emitAbtShfl "down"
  shflUpSync _ = emitAbtShfl "up"
  shflXorSync _ = emitAbtShfl "xor"
  shflSync _ = emitAbtShfl "idx"

instance CmdAsyncCopy (JanusAbtGridM t) (JanusAbtGrid t) where
  cpAsyncBytes dst src nBytes = do
    RVal edst <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE dst)))
    RVal esrc <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE src)))
    let code = "memcpy(" <> pretty 200 (ppr edst) <> ", " <> pretty 200 (ppr esrc) <> ", " <> show nBytes <> ");"
    liftAbtGridM $ do
      addHeader "string.h"
      modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])
  cpAsyncCommit = pure ()
  cpAsyncWaitGroup _ = pure ()

-- | Inline C conversion snippet for WMMA software emulation on CPU.
wmmaReadElemC :: String -> String -> String
wmmaReadElemC "fp16" ptrExpr =
  "({ uint16_t _h = *(const uint16_t *)(" <> ptrExpr <> "); "
    <> "uint32_t _s = (uint32_t)(_h >> 15) << 31; "
    <> "uint32_t _e = (_h >> 10) & 0x1Fu; uint32_t _m = _h & 0x3FFu; uint32_t _u; "
    <> "if (_e == 0u) { if (_m == 0u) { _u = _s; } else { int _k = 0; while ((_m & 0x400u) == 0u) { _m <<= 1; _k++; } _u = _s | ((uint32_t)(127 - 14 - _k) << 23) | ((_m & 0x3FFu) << 13); } } "
    <> "else if (_e == 31u) { _u = _s | 0x7F800000u | (_m << 13); } "
    <> "else { _u = _s | ((_e + 112u) << 23) | (_m << 13); } "
    <> "float _f; memcpy(&_f, &_u, 4); _f; })"
wmmaReadElemC "bf16" ptrExpr =
  "({ uint16_t _b = *(const uint16_t *)(" <> ptrExpr <> "); uint32_t _u = ((uint32_t)_b) << 16; float _f; memcpy(&_f, &_u, 4); _f; })"
wmmaReadElemC _ ptrExpr =
  "({ float _raw = *(const float *)(" <> ptrExpr <> "); uint32_t _u; memcpy(&_u, &_raw, 4); _u &= 0xFFFFE000u; float _f; memcpy(&_f, &_u, 4); _f; })"

emitAbtWmmaTile ::
  String ->
  Int ->
  Bool ->
  JanusAbtGrid t (Ptr a) ->
  JanusAbtGrid t Int64 ->
  JanusAbtGrid t (Ptr a) ->
  JanusAbtGrid t Int64 ->
  JanusAbtGrid t (Ptr Float) ->
  JanusAbtGrid t Int64 ->
  JanusAbtGridM t ()
emitAbtWmmaTile kind kDim doAccum pa lda pb ldb pc ldc = do
  RVal ea <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pa)))
  RVal elda <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE lda)))
  RVal eb <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pb)))
  RVal eldb <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE ldb)))
  RVal ec <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pc)))
  RVal eldc <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE ldc)))
  let syncCall =
        "if (janus_abt_sync_warp_hook != NULL) { janus_abt_sync_warp_hook(janus_tctx); } else { janus_abt_sync_warp(janus_tctx); }"
      elemSz = if kind == "tf32" then "4" else "2"
      sa = "(const uint8_t *)(" <> pretty 200 (ppr ea) <> ")"
      sb = "(const uint8_t *)(" <> pretty 200 (ppr eb) <> ")"
      sc = pretty 200 (ppr ec)
      slda = pretty 200 (ppr elda)
      sldb = pretty 200 (ppr eldb)
      sldc = pretty 200 (ppr eldc)
      initAcc = if doAccum then "(" <> sc <> ")[_r * (" <> sldc <> ") + _c]" else "0.0f"
      readA = wmmaReadElemC kind (sa <> " + (size_t)(_r * (" <> slda <> ") + _k) * " <> elemSz)
      readB = wmmaReadElemC kind (sb <> " + (size_t)(_k * (" <> sldb <> ") + _c) * " <> elemSz)
      code =
        unlines
          [ syncCall,
            "if (janus_tctx->lane_id == 0u) {",
            "  for (int _r = 0; _r < 16; ++_r) {",
            "    for (int _c = 0; _c < 16; ++_c) {",
            "      float _acc = " <> initAcc <> ";",
            "      for (int _k = 0; _k < " <> show kDim <> "; ++_k) {",
            "        _acc += " <> readA <> " * " <> readB <> ";",
            "      }",
            "      (" <> sc <> ")[_r * (" <> sldc <> ") + _c] = _acc;",
            "    }",
            "  }",
            "}",
            syncCall
          ]
  liftAbtGridM $ do
    addHeader "stdint.h"
    addHeader "string.h"
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitAbtWmmaAccInit :: Int -> Int -> JanusAbtGridM t ()
emitAbtWmmaAccInit slot _ = do
  let fragC = "_janus_wmma_c_" <> show slot
      code =
        unlines
          [ "float " <> fragC <> "[256];",
            "if (janus_tctx->lane_id == 0u) { memset(" <> fragC <> ", 0, sizeof(" <> fragC <> ")); }"
          ]
  liftAbtGridM $ do
    addHeader "string.h"
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitAbtWmmaAccMma ::
  String ->
  Int ->
  Int ->
  JanusAbtGrid t (Ptr a) ->
  JanusAbtGrid t Int64 ->
  JanusAbtGrid t (Ptr a) ->
  JanusAbtGrid t Int64 ->
  JanusAbtGridM t ()
emitAbtWmmaAccMma kind kDim slot pa lda pb ldb = do
  RVal ea <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pa)))
  RVal elda <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE lda)))
  RVal eb <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pb)))
  RVal eldb <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE ldb)))
  let fragC = "_janus_wmma_c_" <> show slot
      syncCall =
        "if (janus_abt_sync_warp_hook != NULL) { janus_abt_sync_warp_hook(janus_tctx); } else { janus_abt_sync_warp(janus_tctx); }"
      elemSz = if kind == "tf32" then "4" else "2"
      sa = "(const uint8_t *)(" <> pretty 200 (ppr ea) <> ")"
      sb = "(const uint8_t *)(" <> pretty 200 (ppr eb) <> ")"
      slda = pretty 200 (ppr elda)
      sldb = pretty 200 (ppr eldb)
      readA = wmmaReadElemC kind (sa <> " + (size_t)(_r * (" <> slda <> ") + _k) * " <> elemSz)
      readB = wmmaReadElemC kind (sb <> " + (size_t)(_k * (" <> sldb <> ") + _c) * " <> elemSz)
      code =
        unlines
          [ syncCall,
            "if (janus_tctx->lane_id == 0u) {",
            "  for (int _r = 0; _r < 16; ++_r) {",
            "    for (int _c = 0; _c < 16; ++_c) {",
            "      float _acc = " <> fragC <> "[_r * 16 + _c];",
            "      for (int _k = 0; _k < " <> show kDim <> "; ++_k) {",
            "        _acc += " <> readA <> " * " <> readB <> ";",
            "      }",
            "      " <> fragC <> "[_r * 16 + _c] = _acc;",
            "    }",
            "  }",
            "}",
            syncCall
          ]
  liftAbtGridM $ do
    addHeader "stdint.h"
    addHeader "string.h"
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitAbtWmmaAccStore :: Int -> JanusAbtGrid t (Ptr Float) -> JanusAbtGrid t Int64 -> JanusAbtGridM t ()
emitAbtWmmaAccStore slot pc ldc = do
  RVal ec <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE pc)))
  RVal eldc <- liftAbtGridM (liftJanusCM (getJanusCT (getAbtGridE ldc)))
  let fragC = "_janus_wmma_c_" <> show slot
      syncCall =
        "if (janus_abt_sync_warp_hook != NULL) { janus_abt_sync_warp_hook(janus_tctx); } else { janus_abt_sync_warp(janus_tctx); }"
      sc = pretty 200 (ppr ec)
      sldc = pretty 200 (ppr eldc)
      code =
        unlines
          [ "if (janus_tctx->lane_id == 0u) {",
            "  for (int _r = 0; _r < 16; ++_r) {",
            "    for (int _c = 0; _c < 16; ++_c) {",
            "      (" <> sc <> ")[_r * (" <> sldc <> ") + _c] = " <> fragC <> "[_r * 16 + _c];",
            "    }",
            "  }",
            "}",
            syncCall
          ]
  liftAbtGridM $
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

instance CmdWMMA (JanusAbtGridM t) (JanusAbtGrid t) where
  wmmaMmaTileFP16 = emitAbtWmmaTile "fp16" 16
  wmmaMmaTileBF16 = emitAbtWmmaTile "bf16" 16
  wmmaMmaTileTF32 = emitAbtWmmaTile "tf32" 8
  wmmaAccInit = emitAbtWmmaAccInit
  wmmaAccMmaFP16 = emitAbtWmmaAccMma "fp16" 16
  wmmaAccMmaBF16 = emitAbtWmmaAccMma "bf16" 16
  wmmaAccMmaTF32 = emitAbtWmmaAccMma "tf32" 8
  wmmaAccStore = emitAbtWmmaAccStore
