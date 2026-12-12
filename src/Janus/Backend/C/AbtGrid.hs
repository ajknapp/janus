{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | CUDA-emulating Argobots C backend ('JanusAbtGridM', 'JanusAbtGrid').
--
-- Compiles a full 'CmdCUDA' (and x86-64 'CPUSIMDCaps' on 'LinuxX86_64') kernel
-- into a single outlined @static void janus_abt_grid_*(const janus_abt_thread_ctx *, void *)@
-- invoked from @janus_main@ via **one** @janus_abt_launch_grid@ runtime call,
-- rendered into a single @.c@ translation unit and @.so@ shared library.
module Janus.Backend.C.AbtGrid
  ( module Janus.Backend.C.AbtGrid.Types,
    module Janus.Backend.C.AbtGrid.Instances,

    -- * Host-to-Grid Single-Entry Launch Emitters
    AbtGridDims (..),
    mkAbtGridDims1D,
    emitAbtGridLaunch,
    emitAbtGridLaunchCSE,
    emitAbtGridLaunchCSEWithHints,
    queryAbtNumXstreamsC,

    -- * Standalone CmdCUDA-on-Argobots Execution Helpers
    withJanusAbtGrid,
    withJanusAbtGridPortable,
    withJanusAbtGridCachedByKey,
    showJanusAbtGrid,

    -- * Argobots Launch Telemetry & Pool Configuration
    getAbtGridLaunchCount,
    resetAbtGridLaunchCount,
    getAbtPforLaunchCount,
    resetAbtPforLaunchCount,
    withAbtGridLaunchCount,
    withAbtLaunchCounts,
    withArgobotsXstreams,
  )
where

import Control.Lens ((%~), (&), (+~), (.~), (^.))
import Control.Monad (unless)
import Control.Monad.Reader (asks)
import Control.Monad.State (gets, modify)
import Data.Data (Data, gmapQ)
import qualified Data.Dependent.HashMap as DHM
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32)
import Data.List (isPrefixOf)
import Data.Loc (noLoc)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Typeable (cast)
import Data.Word (Word32)
import Janus.Backend.C.AbtGrid.Gang ()
import Janus.Backend.C.AbtGrid.Instances
import Janus.Backend.C.AbtGrid.Types
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA (CmdCUDA)
import Janus.Backend.C.CUDA.Types (CUDAThreadInfo (..))
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Backend.C.Quote (captureBlock_, freshCVar, jcFuncs, jcStms)
import Janus.Backend.C.Target (SyncOptHints, defaultSyncOptHints, syncOptHintsKey)
import Janus.Backend.C.Raw
  ( JCType (..),
    JCTypedef (..),
    JanusCEval,
    JanusCEvaluate,
    JanusCM,
    JanusCMT,
    JanusCParam,
    JanusCT (..),
    JanusCTarget,
    PortableC,
    RVal (..),
    addHeader,
    acquireRawJanusCNamedCachedByKey,
    getFunction,
    getJanusCType,
    jcfProtos,
    jcfSharedCurOff,
    jcfSharedPeakBytes,
    jcfType,
    jcfTypedefs,
    jcfVarCounter,
    jcfiTargetFeatures,
    liftJanusCM,
    mangleJanusLocalName,
    modifyFunction,
    resolveCTargetFeatures,
    showRawJanusC,
    voidPtrType,
    withRawJanusC,
    withRawJanusCNamedWith,
  )
import Janus.CBits.Argobots
  ( getAbtGridLaunchCount,
    getAbtPforLaunchCount,
    resetAbtGridLaunchCount,
    resetAbtPforLaunchCount,
    withAbtGridLaunchCount,
    withAbtLaunchCounts,
    withArgobotsXstreams,
  )
import Janus.CSE.Interpret
  ( CSEEnv,
    emptyCSEEnv,
    extendCSEEnv,
    interpretCSEMWithEnvAndFeatures,
  )
import Janus.CSE.Optimize (SomeTargetVal (..), cseWithFeatures)
import Janus.CSE.Types
  ( CSEExp,
    CSETargetExp,
    VarId (..),
    VarKey (..),
    mkExpVar,
  )
import Janus.Command.Cond (whenM_)
import Janus.Command.Parallel.SIMD (CmdParSIMD (..))
import Janus.Expression.Ord (lt)
import Janus.Fix (LocalArgs (..), localArgsTypeReps)
import Language.C.Syntax
  ( BlockItem (..),
    Decl (..),
    DeclSpec (..),
    Definition (..),
    Exp (..),
    Field (..),
    FieldGroup (..),
    Id (..),
    Init (..),
    InitGroup (..),
    Initializer (..),
    Type (..),
    TypeSpec (..),
    Typedef (..),
    UnOp (..),
  )
import qualified Type.Reflection as TR
import System.Environment (lookupEnv)

-- | Zero-launch serial 'CmdParSIMD' inside a single Argobots grid ULT, used
-- under lead-thread guard (@globalTid == 0@) for legacy 'kpLowerCPUSIMD' hooks.
instance CmdParSIMD (JanusAbtGridM LinuxX86_64) (JanusAbtGrid LinuxX86_64) where
  parallelForRangeSIMDM _ lo hi _ args body =
    whenM_ (lo `lt` hi) (body 0 lo hi args)

-- | Compile-time witness that 'JanusAbtGridMCSE LinuxX86_64' satisfies full
-- 'CmdCUDA' (alongside full x86-64 'CPUSIMDCaps').
_abtGridCmdCUDAWitness ::
  ( (CmdCUDA (JanusAbtGridMCSE LinuxX86_64) (JanusAbtGridCCSE LinuxX86_64)) =>
    r
  ) ->
  r
_abtGridCmdCUDAWitness k = k

-- | 3D grid and block dimensions passed to 'emitAbtGridLaunch' /
-- 'emitAbtGridLaunchCSE'.
data AbtGridDims t = AbtGridDims
  { agdGridX :: !(JanusCT t Word32),
    agdGridY :: !(JanusCT t Word32),
    agdGridZ :: !(JanusCT t Word32),
    agdBlockX :: !(JanusCT t Word32),
    agdBlockY :: !(JanusCT t Word32),
    agdBlockZ :: !(JanusCT t Word32)
  }

mkAbtGridDims1D :: JanusCT t Word32 -> JanusCT t Word32 -> AbtGridDims t
mkAbtGridDims1D gx bx =
  AbtGridDims
    { agdGridX = gx,
      agdGridY = 1,
      agdGridZ = 1,
      agdBlockX = bx,
      agdBlockY = 1,
      agdBlockZ = 1
    }

-- | Query the runtime Argobots worker count (@janus_abt_num_xstreams()@) from
-- generated host C code via the weak runtime hook (falling back to @1@ if
-- unbound).
queryAbtNumXstreamsC :: JanusCMT t (JanusCT t Int32)
queryAbtNumXstreamsC = do
  addHeader "stdint.h"
  addHeader "stddef.h"
  [jcFuncs|
    extern int janus_abt_num_xstreams(void) __attribute__((weak));
    int (*janus_abt_num_xstreams_hook)(void) __attribute__((weak)) = NULL;
  |]
  (vid, vexp) <- freshCVar "abt_nx"
  [jcStms|
    int32_t $id:vid = (janus_abt_num_xstreams_hook != NULL)
        ? (int32_t)janus_abt_num_xstreams_hook()
        : (janus_abt_num_xstreams != NULL ? (int32_t)janus_abt_num_xstreams() : 1);
    if ($id:vid < 1) { $id:vid = 1; }
  |]
  pure (JanusCT (pure (RVal vexp)))

abtThreadInfoC :: CUDAThreadInfo (JanusCT t)
abtThreadInfoC =
  let field grp fld =
        let p = PtrMember (Var (Id "janus_tctx" noLoc) noLoc) (Id grp noLoc) noLoc
            m = Member p (Id fld noLoc) noLoc
         in JanusCT (pure (RVal (Cast (jcType int32Ty) m noLoc)))
      int32Ty = JCType (DeclSpec [] [] (Tnamed (Id "int32_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc)
      jcType (JCType spec dec) = Language.C.Syntax.Type spec dec noLoc
   in CUDAThreadInfo
        { _cudaThreadInfoBlockIdxX = field "blockIdx" "x",
          _cudaThreadInfoBlockIdxY = field "blockIdx" "y",
          _cudaThreadInfoBlockIdxZ = field "blockIdx" "z",
          _cudaThreadInfoBlockDimX = field "blockDim" "x",
          _cudaThreadInfoBlockDimY = field "blockDim" "y",
          _cudaThreadInfoBlockDimZ = field "blockDim" "z",
          _cudaThreadInfoThreadIdxX = field "threadIdx" "x",
          _cudaThreadInfoThreadIdxY = field "threadIdx" "y",
          _cudaThreadInfoThreadIdxZ = field "threadIdx" "z",
          _cudaThreadInfoGridDimX = field "gridDim" "x",
          _cudaThreadInfoGridDimY = field "gridDim" "y",
          _cudaThreadInfoGridDimZ = field "gridDim" "z"
        }

extractGridArgsExps :: LocalArgs (JanusCT t) ts -> JanusCM [Exp]
extractGridArgsExps LANil = pure []
extractGridArgsExps (LACons (JanusCT m) rest) = do
  RVal e <- m
  es <- extractGridArgsExps rest
  pure (e : es)

buildGridCtxFields :: Int -> LocalArgs (JanusCT t) ts -> JanusCM [FieldGroup]
buildGridCtxFields _ LANil = pure []
buildGridCtxFields idx (LACons (_ :: JanusCT t a) rest) = do
  JCType spec dec <- getJanusCType (Proxy @a)
  let fid = Id ("f_" <> show idx) noLoc
      fg = FieldGroup spec [Field (Just fid) (Just dec) Nothing noLoc] noLoc
  fgs <- buildGridCtxFields (idx + 1) rest
  pure (fg : fgs)

-- | Unpack grid kernel context fields WITHOUT @__restrict__@ so cross-barrier
-- reads/writes to shared global/scratch pointers cannot be mis-hoisted by C
-- optimizers.
unpackGridCtxArgs :: forall t ts. Exp -> Int -> LocalArgs (JanusCT t) ts -> JanusCMT t (LocalArgs (JanusCT t) ts)
unpackGridCtxArgs _ _ LANil = pure LANil
unpackGridCtxArgs pctxExp idx (LACons (_ :: JanusCT t a) rest) = do
  JCType spec dec <- liftJanusCM (getJanusCType (Proxy @a))
  let localId = Id ("grid_arg_" <> show idx) noLoc
      fld = PtrMember pctxExp (Id ("f_" <> show idx) noLoc) noLoc
      declItem =
        BlockDecl $
          InitGroup
            spec
            []
            [Init localId dec Nothing (Just (ExpInitializer fld noLoc)) [] noLoc]
            noLoc
  [jcStms| $item:declItem |]
  restArgs <- unpackGridCtxArgs pctxExp (idx + 1) rest
  pure (LACons (JanusCT (pure (RVal (Var localId noLoc)))) restArgs)

-- | Emit a single Argobots CUDA-emulating grid kernel function (without CSE
-- wrapping) and invoke it via ONE @janus_abt_launch_grid@ call.
emitAbtGridLaunch ::
  forall t ts.
  String ->
  AbtGridDims t ->
  LocalArgs (JanusCT t) ts ->
  (LocalArgs (JanusAbtGrid t) ts -> JanusAbtGridM t ()) ->
  JanusCMT t ()
emitAbtGridLaunch label dims actualArgs kernelBody = do
  RVal gxExp <- liftJanusCM (getJanusCT (agdGridX dims))
  RVal gyExp <- liftJanusCM (getJanusCT (agdGridY dims))
  RVal gzExp <- liftJanusCM (getJanusCT (agdGridZ dims))
  RVal bxExp <- liftJanusCM (getJanusCT (agdBlockX dims))
  RVal byExp <- liftJanusCM (getJanusCT (agdBlockY dims))
  RVal bzExp <- liftJanusCM (getJanusCT (agdBlockZ dims))
  let inTys = localArgsTypeReps actualArgs
  callerFn <- getFunction
  let callSiteId = callerFn ^. jcfVarCounter
  modifyFunction (\f -> f & jcfVarCounter +~ 1)
  let mangledKernel = mangleJanusLocalName ("abt_grid_" <> label <> "_" <> show callSiteId) inTys []
      ctxStructName = mangleJanusLocalName "abt_grid_ctx" inTys []
      isEmptyArgs = case actualArgs of
        LANil -> True
        LACons {} -> False
  ctxTypedefDecls <-
    if isEmptyArgs
      then pure []
      else do
        fields <- liftJanusCM (buildGridCtxFields 0 actualArgs)
        let structSpec = DeclSpec [] [] (Tstruct Nothing (Just fields) [] noLoc) noLoc
            td = TypedefGroup structSpec [] [Typedef (Id ctxStructName noLoc) (DeclRoot noLoc) [] noLoc] noLoc
        pure [DecDef td noLoc]
  alreadyDefined <- gets (maybe False (isJust . (^. jcfType)) . Map.lookup mangledKernel)
  (kernelItems, kernelSharedBytes) <-
    if alreadyDefined
      then pure ([], 0)
      else do
        fnBefore <- getFunction
        let prevOff = fnBefore ^. jcfSharedCurOff
            prevPeak = fnBefore ^. jcfSharedPeakBytes
        modifyFunction (\f -> f & jcfSharedCurOff .~ 0 & jcfSharedPeakBytes .~ 0)
        items <- captureBlock_ $ do
          addHeader "stdint.h"
          addHeader "stddef.h"
          formalArgs <-
            if isEmptyArgs
              then do
                [jcStms| (void)raw_ctx; |]
                pure actualArgs
              else do
                [jcStms| const typename $id:ctxStructName * __restrict pctx = (const typename $id:ctxStructName *)raw_ctx; |]
                unpackGridCtxArgs (Var (Id "pctx" noLoc) noLoc) 0 actualArgs
          let liftedArgs = liftArgs formalArgs
          runAbtGridT abtThreadInfoC (kernelBody liftedArgs)
        fnAfter <- getFunction
        let peakBytes = fnAfter ^. jcfSharedPeakBytes
        modifyFunction (\f -> f & jcfSharedCurOff .~ prevOff & jcfSharedPeakBytes .~ prevPeak)
        pure (items, peakBytes)
  [jcFuncs|
    #include <stdint.h>
    #include <stddef.h>
    typedef struct janus_abt_dim3 {
      uint32_t x;
      uint32_t y;
      uint32_t z;
    } janus_abt_dim3;
    typedef struct janus_abt_grid_config {
      janus_abt_dim3 gridDim;
      janus_abt_dim3 blockDim;
      size_t shared_mem_bytes;
    } janus_abt_grid_config;
    typedef struct janus_abt_thread_ctx {
      janus_abt_dim3 blockIdx;
      janus_abt_dim3 blockDim;
      janus_abt_dim3 threadIdx;
      janus_abt_dim3 gridDim;
      uint32_t warp_size;
      uint32_t lane_id;
      uint32_t warp_id;
      uint32_t _pad0;
      uint8_t *shared_mem;
      void *warp_buf;
      void *warp_barrier;
      void *block_barrier;
      void *grid_barrier;
    } janus_abt_thread_ctx;
    $edecls:ctxTypedefDecls
    extern void janus_abt_launch_grid(const janus_abt_grid_config *, void *, void (*)(const janus_abt_thread_ctx *, void *)) __attribute__((weak));
    void (*janus_abt_launch_grid_hook)(const janus_abt_grid_config *, void *, void (*)(const janus_abt_thread_ctx *, void *)) __attribute__((weak)) = NULL;
    extern void janus_abt_sync_warp(const janus_abt_thread_ctx *) __attribute__((weak));
    void (*janus_abt_sync_warp_hook)(const janus_abt_thread_ctx *) __attribute__((weak)) = NULL;
    extern void janus_abt_sync_block(const janus_abt_thread_ctx *) __attribute__((weak));
    void (*janus_abt_sync_block_hook)(const janus_abt_thread_ctx *) __attribute__((weak)) = NULL;
    extern void janus_abt_sync_grid(const janus_abt_thread_ctx *) __attribute__((weak));
    void (*janus_abt_sync_grid_hook)(const janus_abt_thread_ctx *) __attribute__((weak)) = NULL;

    void $id:mangledKernel(const janus_abt_thread_ctx *janus_tctx, void *raw_ctx) {
      (void)janus_tctx;
      $items:kernelItems
    }
  |]
  let collectCIds :: (Data d) => d -> Set.Set String -> Set.Set String
      collectCIds x acc =
        let acc1 = case cast x of
              Just (Id nm _) -> Set.insert nm acc
              _ -> acc
         in foldr ($) acc1 (gmapQ collectCIds x)
      bodyIds = collectCIds kernelItems Set.empty
      typedefName td = case td of
        JCTypedef _ nm -> nm
        JCTypedefFull _ _ nm -> nm
      keepKernelTypedef td =
        let nm = typedefName td
         in not ("janus_local_abt_grid_ctx_" `isPrefixOf` nm)
              || nm == ctxStructName
              || Set.member nm bodyIds
      isOtherGridProto ig =
        case ig of
          InitGroup _ _ [Init (Id nm _) (Proto {}) _ _ _ _] _ ->
            "janus_local_abt_grid_" `isPrefixOf` nm && not (Set.member nm bodyIds)
          _ -> False
      trimKernelFn fn =
        fn
          & jcfTypedefs %~ filter keepKernelTypedef
          & jcfProtos %~ Set.filter (not . isOtherGridProto)
  unless alreadyDefined $
    modify (Map.adjust trimKernelFn mangledKernel)
  ctxPtrExp <-
    if isEmptyArgs
      then pure (Var (Id "NULL" noLoc) noLoc)
      else do
        argExps <- liftJanusCM (extractGridArgsExps actualArgs)
        let argInits = [ExpInitializer e noLoc | e <- argExps]
        (ctxId, ctxVar) <- freshCVar "abt_ctx"
        [jcStms| typename $id:ctxStructName $id:ctxId = { $inits:argInits }; |]
        pure (Cast (jcTypeC voidPtrType) (UnOp AddrOf ctxVar noLoc) noLoc)
  (cfgId, _) <- freshCVar "abt_cfg"
  let smemBytesInt = toInteger kernelSharedBytes
  [jcStms|
    typename janus_abt_grid_config $id:cfgId;
    $id:cfgId.gridDim.x = (uint32_t)($exp:gxExp);
    $id:cfgId.gridDim.y = (uint32_t)($exp:gyExp);
    $id:cfgId.gridDim.z = (uint32_t)($exp:gzExp);
    $id:cfgId.blockDim.x = (uint32_t)($exp:bxExp);
    $id:cfgId.blockDim.y = (uint32_t)($exp:byExp);
    $id:cfgId.blockDim.z = (uint32_t)($exp:bzExp);
    $id:cfgId.shared_mem_bytes = (size_t)$ulint:smemBytesInt;
    if (janus_abt_launch_grid_hook != NULL) {
      janus_abt_launch_grid_hook(&$id:cfgId, $exp:ctxPtrExp, $id:mangledKernel);
    } else {
      janus_abt_launch_grid(&$id:cfgId, $exp:ctxPtrExp, $id:mangledKernel);
    }
  |]
  where
    jcTypeC (JCType spec dec) = Language.C.Syntax.Type spec dec noLoc
    liftArgs :: LocalArgs (JanusCT t) us -> LocalArgs (JanusAbtGrid t) us
    liftArgs LANil = LANil
    liftArgs (LACons x rest) = LACons (liftAbtGridE x) (liftArgs rest)

-- | Emit a CSE-optimized (including 'Janus.CSE.SyncOpt.optimizeSyncProgTree'
-- global synchronization optimization) Argobots CUDA-emulating grid kernel and
-- invoke it via ONE @janus_abt_launch_grid@ call.
emitAbtGridLaunchCSE ::
  forall t ts.
  (CSETargetExp (JanusAbtGrid t)) =>
  String ->
  AbtGridDims t ->
  LocalArgs (JanusCT t) ts ->
  (LocalArgs (JanusAbtGridCCSE t) ts -> JanusAbtGridMCSE t ()) ->
  JanusCMT t ()
emitAbtGridLaunchCSE label dims actualArgs =
  emitAbtGridLaunchCSEWithHints label dims defaultSyncOptHints actualArgs

-- | Like 'emitAbtGridLaunchCSE', threading explicit 'SyncOptHints' into the
-- 'TargetFeatureMap' for global synchronization optimization.
emitAbtGridLaunchCSEWithHints ::
  forall t ts.
  (CSETargetExp (JanusAbtGrid t)) =>
  String ->
  AbtGridDims t ->
  SyncOptHints ->
  LocalArgs (JanusCT t) ts ->
  (LocalArgs (JanusAbtGridCCSE t) ts -> JanusAbtGridMCSE t ()) ->
  JanusCMT t ()
emitAbtGridLaunchCSEWithHints label dims hints actualArgs cseBody = do
  tfm0 <- asks (^. jcfiTargetFeatures)
  let tfm = DHM.insert syncOptHintsKey (Identity hints) tfm0
  emitAbtGridLaunch label dims actualArgs $ \formalArgs ->
    let (cseArgs, env) = bindGridCSEArgs 0 formalArgs emptyCSEEnv
        optAct = cseWithFeatures tfm (cseBody cseArgs)
     in interpretCSEMWithEnvAndFeatures tfm env optAct
  where
    bindGridCSEArgs ::
      forall us.
      Int ->
      LocalArgs (JanusAbtGrid t) us ->
      CSEEnv (JanusAbtGridM t) (JanusAbtGrid t) ->
      (LocalArgs (CSEExp (JanusAbtGrid t)) us, CSEEnv (JanusAbtGridM t) (JanusAbtGrid t))
    bindGridCSEArgs _ LANil env = (LANil, env)
    bindGridCSEArgs k (LACons (v :: JanusAbtGrid t a) rest) env =
      let tr = TR.typeRep @a
          vid = VarId (VarParam k) tr Nothing
          env1 = extendCSEEnv [(VarParam k, SomeTargetVal tr v)] [] env
          (restCSE, env2) = bindGridCSEArgs (k + 1) rest env1
       in (LACons (mkExpVar vid) restCSE, env2)

--------------------------------------------------------------------------------
-- Standalone CmdCUDA-on-Argobots Execution Helpers
--------------------------------------------------------------------------------

-- | Compile and run a host wrapper invoking 'emitAbtGridLaunchCSE' on
-- 'LinuxX86_64' (with full AVX-512/AVX2/SSE2 + 'CmdCUDA' support).
withJanusAbtGrid ::
  forall r a.
  (JanusCParam LinuxX86_64 r, JanusCEvaluate LinuxX86_64 r) =>
  CBuildConfig ->
  r ->
  (JanusCEval r -> IO a) ->
  IO a
withJanusAbtGrid = withRawJanusC @LinuxX86_64

-- | Compile and run a host wrapper invoking 'emitAbtGridLaunchCSE' on
-- 'PortableC'.
withJanusAbtGridPortable ::
  forall r a.
  (JanusCParam PortableC r, JanusCEvaluate PortableC r) =>
  CBuildConfig ->
  r ->
  (JanusCEval r -> IO a) ->
  IO a
withJanusAbtGridPortable = withRawJanusC @PortableC

-- | Compile (with semantic-key caching across disk & memory) and execute a
-- host wrapper invoking 'emitAbtGridLaunchCSE'.
withJanusAbtGridCachedByKey ::
  forall t r a.
  (JanusCTarget t, JanusCParam t r, JanusCEvaluate t r) =>
  String ->
  CBuildConfig ->
  r ->
  (JanusCEval r -> IO a) ->
  IO a
withJanusAbtGridCachedByKey semanticKey config a k = do
  fs <- resolveCTargetFeatures (Proxy @t) config
  mLogPath <- lookupEnv "JANUS_EXEC_TIMING_FILE"
  case mLogPath of
    Nothing -> fst <$> acquireRawJanusCNamedCachedByKey @t @r semanticKey "janus_main" fs config a >>= k
    Just "" -> fst <$> acquireRawJanusCNamedCachedByKey @t @r semanticKey "janus_main" fs config a >>= k
    Just _ -> withRawJanusCNamedWith @t @r @a "janus_main" fs config a k

-- | Render the generated C code for an Argobots grid host+kernel program.
showJanusAbtGrid ::
  forall t r.
  (JanusCTarget t, JanusCParam t r) =>
  String ->
  r ->
  IO String
showJanusAbtGrid = showRawJanusC @t
