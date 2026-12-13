{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Global synchronization optimization pass for 'Janus.CSE' structured blocks
-- ('Block' and 'ProgTree'), shared uniformly by generated CUDA ('JanusCUDAM')
-- and cooperative-grid C ('JanusAbtGridM') kernels.
--
-- Runs 4 phases:
--   * Phase A: Global pointer-provenance, integer-interval, symbolic-index,
--     and thread-predicate analysis.
--   * Phase B: Sound barrier-unlocking IR rewrites:
--       1. Shared-memory scope widening / arena coloring ('widenSharedArraysBlock')
--       2. Thread-guarded and race-free cross-barrier load sinking ('sinkLoadsBlock')
--       3. Hierarchical ASAP barrier-coalescing scheduler ('coalesceBarriersBlock')
--   * Phase C: Global inter-barrier CFG dependence cut-set dataflow.
--   * Phase D: Exact weighted minimum-cost hitting-set solver and AST rewrite.
module Janus.CSE.SyncOpt
  ( optimizeSyncBlock,
    optimizeSyncProgTree,
  )
where

import Control.Monad.State.Strict (State, execState, get, modify', put, runState)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.Dependent.HashMap as DHM
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Proxy (Proxy (..))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Types (CInt)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, natVal)
import Janus.Backend.C.CUDA.Types (CUDAThreadInfo (..))
import Janus.Backend.C.Target
  ( SyncOptHints (..),
    TargetFeatureMap,
    defaultSyncOptHints,
    syncOptHintsKey,
  )
import Janus.CSE.Types
import qualified Type.Reflection as TR

--------------------------------------------------------------------------------
-- Public Entrypoints
--------------------------------------------------------------------------------

optimizeSyncProgTree :: TargetFeatureMap -> Bool -> ProgTree m e r -> ProgTree m e r
optimizeSyncProgTree tfm isRoot = \case
  ProgLinear blk ret -> ProgLinear (optimizeSyncBlock tfm isRoot blk) ret
  ProgOptimalGang tr b2 b4 b8 b16 b32 ->
    ProgOptimalGang
      tr
      (optimizeSyncProgTree tfm isRoot b2)
      (optimizeSyncProgTree tfm isRoot b4)
      (optimizeSyncProgTree tfm isRoot b8)
      (optimizeSyncProgTree tfm isRoot b16)
      (optimizeSyncProgTree tfm isRoot b32)

optimizeSyncBlock :: forall m e. TargetFeatureMap -> Bool -> Block m e -> Block m e
optimizeSyncBlock tfm isRoot blk0
  | not (blockHasSync blk0) = blk0
  | otherwise =
      let hints = lookupSyncOptHints tfm
          -- Phase B1: Shared-memory arena coloring / scope widening
          blk1 = widenSharedArraysBlock hints 0 blk0
          -- Phase B2: Thread-guarded & cross-barrier scalar load sinking (fixed point, capped at 4)
          blk2 = sinkLoadsFixpoint hints isRoot blk1
          -- Phase B3: Hierarchical ASAP barrier coalescing
          blk3 = coalesceBarriersBlock hints isRoot blk2
          -- Phase C + D: Global inter-barrier CFG dependence dataflow + weighted hitting-set rewrite
          blk4 = solveAndRewriteSyncBlock hints isRoot blk3
       in blk4
lookupSyncOptHints :: TargetFeatureMap -> SyncOptHints
lookupSyncOptHints tfm =
  case DHM.lookup syncOptHintsKey tfm of
    Just (Identity h) -> h
    Nothing -> defaultSyncOptHints

--------------------------------------------------------------------------------
-- Shared Helper Types & Utilities
--------------------------------------------------------------------------------

data SomeCSEExp e where
  SomeCSEExp :: !(CSEExp e a) -> SomeCSEExp e

hargsLookup :: Int -> HArgs (CSEExp e) ts -> Maybe (SomeCSEExp e)
hargsLookup !idx0 = go idx0
  where
    go :: Int -> HArgs (CSEExp e) us -> Maybe (SomeCSEExp e)
    go _ HNil = Nothing
    go 0 (HCons x _) = Just (SomeCSEExp x)
    go n (HCons _ xs) = go (n - 1) xs

effectiveSyncKind :: SyncKind -> SyncKind
effectiveSyncKind SyncBlockSmem = SyncBlock
effectiveSyncKind k = k

sharedArrayBytes :: forall n a. (KnownNat n, Storable a) => Proxy n -> Proxy a -> Int
sharedArrayBytes pn _ =
  let len = max 1 (fromIntegral (natVal pn) :: Int)
      eb = max 1 (sizeOf (undefined :: a))
   in ((len * eb + 15) `div` 16) * 16

isPtrTypeRep :: TR.TypeRep a -> Bool
isPtrTypeRep (TR.App con _)
  | Just TR.HRefl <- TR.eqTypeRep con (TR.typeRep @Ptr) = True
isPtrTypeRep _ = False

ptrElemBytesOfExp :: CSEExp e a -> Int
ptrElemBytesOfExp e =
  case emBind (expMeta e) of
    Just (TR.App con elemTR, _)
      | Just TR.HRefl <- TR.eqTypeRep con (TR.typeRep @Ptr) ->
          typeRepElemBytes elemTR
    _ -> 0

decodeInt64LE :: BS.ByteString -> Maybe Int64
decodeInt64LE bs
  | BS.length bs == 8 =
      let b i = fromIntegral (BS.index bs i) :: Word64
          w =
            b 0
              .|. shiftL (b 1) 8
              .|. shiftL (b 2) 16
              .|. shiftL (b 3) 24
              .|. shiftL (b 4) 32
              .|. shiftL (b 5) 40
              .|. shiftL (b 6) 48
              .|. shiftL (b 7) 56
       in Just (fromIntegral w)
  | otherwise = Nothing

--------------------------------------------------------------------------------
-- Phase A: Pointer Provenance, Intervals, Symbolic Index & Thread Predicate
--------------------------------------------------------------------------------

data PtrBase
  = PBLocal !VarKey
  | PBShared !Int !Int
  | PBParam !Int
  | PBParamElem !Int !Int
  | PBAlloc !VarKey
  | PBAllocLock
  | PBUnknown
  deriving stock (Eq, Ord, Show)

data ThreadPred
  = TPSingleThread
  | TPBlock0Only
  | TPBlockLead
  | TPAll
  deriving stock (Eq, Ord, Show)

refinePred :: ThreadPred -> ThreadPred -> ThreadPred
refinePred TPSingleThread _ = TPSingleThread
refinePred _ TPSingleThread = TPSingleThread
refinePred TPBlock0Only TPBlockLead = TPSingleThread
refinePred TPBlockLead TPBlock0Only = TPSingleThread
refinePred TPBlock0Only _ = TPBlock0Only
refinePred _ TPBlock0Only = TPBlock0Only
refinePred TPBlockLead _ = TPBlockLead
refinePred _ TPBlockLead = TPBlockLead
refinePred TPAll TPAll = TPAll

data ThreadIdxForm
  = TIFConst !Int64
  | TIFBlockIdxX
  | TIFBlockDimX
  | TIFThreadIdxX
  | TIFGridDimX
  | TIFGlobalThreads
  | TIFGlobalTid
  | TIFGridStrided
  | TIFBlockStrided
  | TIFCPUChunked !SymInt
  | TIFCPUChunkedLo !SymInt
  | TIFCPUChunkedVec !SymInt !Int64
  | TIFCPUChunkedVecIdx !SymInt !Int64
  | TIFChunkSlice !Int64 !Int64 !SymInt
  | TIFRangeOf !VarKey
  | TIFLinear !Int64 !Int64 !ThreadIdxForm
  | TIFArbitrary
  deriving stock (Eq, Ord, Show)

data IdxVal = IdxVal
  { ivLo :: !(Maybe Int64),
    ivHi :: !(Maybe Int64),
    ivForm :: !ThreadIdxForm
  }
  deriving stock (Eq, Ord, Show)

idxTop :: IdxVal
idxTop = IdxVal Nothing Nothing TIFArbitrary

idxConst :: Int64 -> IdxVal
idxConst c = IdxVal (Just c) (Just c) (TIFConst c)

data SymInt
  = SIConst !Int64
  | SIVar !VarKey
  | SICUDAField !Int
  | SIGlobalTid
  | SIGlobalThreads
  | SIChunkLo !SymInt
  | SIChunkHi !SymInt
  | SIIndicator !SymBool
  | SIAdd !SymInt !SymInt
  | SISub !SymInt !SymInt
  | SIMul !SymInt !SymInt
  | SIQuot !SymInt !SymInt
  | SIRem !SymInt !SymInt
  | SIMin !SymInt !SymInt
  | SIMax !SymInt !SymInt
  | SIOther
  deriving stock (Eq, Ord, Show)

data SymBool
  = SBConst !Bool
  | SBLt !(Maybe VarKey) !SymInt !(Maybe VarKey) !SymInt
  | SBLe !(Maybe VarKey) !SymInt !(Maybe VarKey) !SymInt
  | SBEq !(Maybe VarKey) !SymInt !(Maybe VarKey) !SymInt
  | SBNe !(Maybe VarKey) !SymInt !(Maybe VarKey) !SymInt
  | SBAnd !SymBool !SymBool
  | SBOr !SymBool !SymBool
  | SBNot !SymBool
  | SBOther
  deriving stock (Eq, Ord, Show)
data PtrVal = PtrVal
  { pvBase :: !PtrBase,
    pvOff :: !IdxVal
  }
  deriving stock (Eq, Ord, Show)

type PtrSet = Set.Set PtrVal

unknownPtrSet :: PtrSet
unknownPtrSet = Set.singleton (PtrVal PBUnknown idxTop)

unionPtrSet :: PtrSet -> PtrSet -> PtrSet
unionPtrSet a b
  | a == unknownPtrSet || b == unknownPtrSet = unknownPtrSet
  | otherwise =
      let u = Set.union a b
       in if Set.size u > 8 then unknownPtrSet else u

data FunEffectSummary = FunEffectSummary
  { fesHasSync :: !Bool,
    fesOpaque :: !Bool,
    fesReadParams :: !(IntMap.IntMap (Maybe Int64, Maybe Int64)),
    fesWriteParams :: !(IntMap.IntMap (Maybe Int64, Maybe Int64))
  }
  deriving stock (Eq, Show)

opaqueFunSummary :: Bool -> FunEffectSummary
opaqueFunSummary hasSync = FunEffectSummary hasSync True IntMap.empty IntMap.empty

data AnaEnv = AnaEnv
  { aeHints :: !SyncOptHints,
    aeFunSummaries :: !(Map.Map Digest FunEffectSummary),
    aePtrVars :: !(Map.Map VarKey PtrSet),
    aeIdxVars :: !(Map.Map VarKey IdxVal),
    aeSymInts :: !(Map.Map VarKey SymInt),
    aeSymBools :: !(Map.Map VarKey SymBool),
    aeRefPtrs :: !(Map.Map RefKey PtrSet),
    aeWrittenBases :: !(Set.Set PtrBase),
    aeSlotPtrs :: !(Map.Map (PtrBase, Int64) PtrSet),
    aeSlotWritten :: !(Set.Set (PtrBase, Int64)),
    aeFieldHi :: !(IntMap.IntMap Int64),
    aeZeroMods :: !(Set.Set (SymInt, Int64)),
    aePred :: !ThreadPred,
    aeSmemOff :: !Int
  }

initAnaEnv :: SyncOptHints -> Block m e -> AnaEnv
initAnaEnv hints blk =
  initAnaEnvWithSummaries hints (collectBlockFunSummaries hints Set.empty 0 blk) blk

initAnaEnvWithSummaries :: SyncOptHints -> Map.Map Digest FunEffectSummary -> Block m e -> AnaEnv
initAnaEnvWithSummaries hints funSums blk =
  let basePred =
        case (sohKnownGridDimX hints, sohKnownBlockDimX hints) of
          (Just 1, Just 1) -> TPSingleThread
          (Just 1, _) -> TPBlock0Only
          (_, Just 1) -> TPBlockLead
          _ -> TPAll
      e0 =
        AnaEnv
          { aeHints = hints,
            aeFunSummaries = funSums,
            aePtrVars = Map.empty,
            aeIdxVars = Map.empty,
            aeSymInts = Map.empty,
            aeSymBools = Map.empty,
            aeRefPtrs = Map.empty,
            aeWrittenBases = Set.empty,
            aeSlotPtrs = Map.empty,
            aeSlotWritten = Set.empty,
            aeFieldHi = IntMap.empty,
            aeZeroMods = Set.empty,
            aePred = basePred,
            aeSmemOff = 0
          }
   in prescanRefsAndSlots e0 blk

progTreeBlocks :: ProgTree m e r -> [Block m e]
progTreeBlocks = \case
  ProgLinear blk _ -> [blk]
  ProgOptimalGang _ b2 b4 b8 b16 b32 ->
    concatMap progTreeBlocks [b2, b4, b8, b16, b32]

-- | Collect memoized bottom-up 'FunEffectSummary' for all 'StmFixCall' targets
-- reachable from a block (bounded recursion depth <= 2).
collectBlockFunSummaries ::
  SyncOptHints ->
  Set.Set Digest ->
  Int ->
  Block m e ->
  Map.Map Digest FunEffectSummary
collectBlockFunSummaries hints visited depth blk0 =
  foldl' goItem Map.empty (toList blk0)
  where
    goBlk acc blk = foldl' goItem acc (toList blk)
    goItem acc = \case
      ItemStm stm -> case stm of
        StmFixCall _ mfd _ ->
          let k = mfdKey mfd
           in if Map.member k acc
                then acc
                else Map.insert k (summarizeMonadicFun hints visited depth mfd) acc
        StmIf _ t f -> goBlk (goBlk acc t) f
        StmWhile _ _ b -> goBlk acc b
        StmRange _ _ _ _ b -> goBlk acc b
        StmSwitch _ cs defB -> foldl' (\a (_, b) -> goBlk a b) (goBlk acc defB) cs
        _ -> acc
      ItemWithRefPtr _ _ b -> goBlk acc b
      ItemWithString _ _ b -> goBlk acc b
      ItemWithSharedArray _ _ b -> goBlk acc b
      ItemWithStackBytes _ _ b -> goBlk acc b
      ItemOptimalGang _ b2 b4 b8 b16 b32 ->
        foldl' goBlk acc [b2, b4, b8, b16, b32]

summarizeMonadicFun ::
  SyncOptHints ->
  Set.Set Digest ->
  Int ->
  MonadicFunDef m e params rets ->
  FunEffectSummary
summarizeMonadicFun hints visited depth mfd
  | depth >= 2 || Set.member (mfdKey mfd) visited = opaqueFunSummary True
  | otherwise =
      let (_, tree) = unCSEM (mfdBody mfd) DHM.empty 0
          blks = progTreeBlocks tree
       in if any blockHasSync blks
            then opaqueFunSummary True
            else
              let visited' = Set.insert (mfdKey mfd) visited
                  nestedSums =
                    foldl'
                      (\acc b -> Map.union acc (collectBlockFunSummaries hints visited' (depth + 1) b))
                      Map.empty
                      blks
                  evs =
                    concatMap
                      ( \b ->
                          let envB = (initAnaEnvWithSummaries hints nestedSums b) {aePred = TPAll}
                           in collectBlockAllEvents envB b
                      )
                      blks
                  mergeRng (lo1, hi1) (lo2, hi2) = (min <$> lo1 <*> lo2, max <$> hi1 <*> hi2)
                  addRng i rng = IntMap.insertWith mergeRng i rng
                  step (!opq, !rM, !wM) ev =
                    case meBase ev of
                      PBLocal _ -> (opq, rM, wM)
                      PBParam i ->
                        let rng = (meByteLo ev, meByteHi ev)
                            rM' = if meKind ev /= MAWrite then addRng i rng rM else rM
                            wM' = if isWriteKind (meKind ev) then addRng i rng wM else wM
                         in (opq, rM', wM')
                      PBParamElem i _ ->
                        let rng = (Nothing, Nothing)
                            rM' = if meKind ev /= MAWrite then addRng i rng rM else rM
                            wM' = if isWriteKind (meKind ev) then addRng i rng wM else wM
                         in (opq, rM', wM')
                      _ -> (True, rM, wM)
                  (isOpq, rMap, wMap) = foldl' step (False, IntMap.empty, IntMap.empty) evs
               in FunEffectSummary False isOpq rMap wMap

fixCallEvents ::
  AnaEnv ->
  MonadicFunDef m e params rets ->
  HArgs (CSEExp e) params ->
  [MemEvent]
fixCallEvents env mfd callArgs =
  case Map.lookup (mfdKey mfd) (aeFunSummaries env) of
    Just fes
      | not (fesHasSync fes) && not (fesOpaque fes) ->
          projectMap MARead (fesReadParams fes) ++ projectMap MAWrite (fesWriteParams fes)
    _ -> [opaqueEvent {meThreadPred = aePred env}]
  where
    projectMap kind mp =
      concatMap (projectOne kind) (IntMap.toList mp)
    projectOne kind (paramIdx, (calLo, calHi)) =
      case hargsLookup paramIdx callArgs of
        Nothing -> [opaqueEvent {meThreadPred = aePred env}]
        Just (SomeCSEExp argE) ->
          [ MemEvent
              { meKind = kind,
                meBase = pvBase pv,
                meByteLo = (+) <$> ivLo (pvOff pv) <*> calLo,
                meByteHi = (+) <$> ivHi (pvOff pv) <*> calHi,
                meAccessBytes = 0,
                meThreadPred = aePred env,
                meIdxForm = TIFArbitrary
              }
            | pv <- Set.toList (evalPtrExp env argE)
          ]

isOpaqueFixCall :: AnaEnv -> MonadicFunDef m e params rets -> Bool
isOpaqueFixCall env mfd =
  case Map.lookup (mfdKey mfd) (aeFunSummaries env) of
    Just fes -> fesHasSync fes || fesOpaque fes
    Nothing -> True

-- | Pre-scan local pointer 'CSERef's (e.g. ping-pong refs) and pointer-valued
-- memory slots (e.g. BLIS shared panel slot) to a bounded fixed point.
prescanRefsAndSlots :: forall m e. AnaEnv -> Block m e -> AnaEnv
prescanRefsAndSlots env0 blk = go (0 :: Int) env0
  where
    go 4 env = env
    go iter env =
      let (refMap, slotMap, slotWr, baseWr) = scanBlock env blk
          env' =
            env
              { aeRefPtrs = refMap,
                aeSlotPtrs = slotMap,
                aeSlotWritten = slotWr,
                aeWrittenBases = baseWr
              }
       in if aeRefPtrs env' == aeRefPtrs env
            && aeSlotPtrs env' == aeSlotPtrs env
            && aeSlotWritten env' == aeSlotWritten env
            && aeWrittenBases env' == aeWrittenBases env
            then env'
            else go (iter + 1) env'

    scanBlock ::
      AnaEnv ->
      Block m e ->
      (Map.Map RefKey PtrSet, Map.Map (PtrBase, Int64) PtrSet, Set.Set (PtrBase, Int64), Set.Set PtrBase)
    scanBlock envIn b =
      let (_, acc) = foldl' stepItem (envIn, (aeRefPtrs envIn, aeSlotPtrs envIn, aeSlotWritten envIn, aeWrittenBases envIn)) b
       in acc
      where
        stepItem (env, st@(rm, sm, sw, bw)) item = case item of
          ItemStm stm -> case stm of
            StmLetM vid _ rhs ->
              (bindPureVar env vid rhs, st)
            StmEffectVal vid eff args _ ->
              (bindEffectVal env vid eff args, st)
            StmEffectUnit eff args _ ->
              let st' = recordEffectWrites env eff args st
               in (env, st')
            StmNewRef ref (Just initExp)
              | isPtrTypeRep (cseRefTypeRep ref) ->
                  let pv = evalPtrExp env initExp
                      rm' = Map.insertWith unionPtrSet (cseRefKey ref) pv rm
                   in (env, (rm', sm, sw, bw))
              | otherwise -> (env, st)
            StmNewRef _ Nothing -> (env, st)
            StmReadRef vid ref
              | isPtrTypeRep (vidTypeRep vid) ->
                  let pv = Map.findWithDefault unknownPtrSet (cseRefKey ref) rm
                   in (env {aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)}, st)
              | otherwise -> (env, st)
            StmWriteRef ref valExp
              | isPtrTypeRep (cseRefTypeRep ref) ->
                  let pv = evalPtrExp env valExp
                      rm' = Map.insertWith unionPtrSet (cseRefKey ref) pv rm
                   in (env, (rm', sm, sw, bw))
              | otherwise -> (env, st)
            StmIf _ tB fB ->
              let st1 = scanWith env st tB
                  st2 = scanWith env st1 fB
               in (env, st2)
            StmWhile _ _ bodyB ->
              (env, scanWith env st bodyB)
            StmRange _ lo hi iv bodyB ->
              let envB = bindRangeVar env lo hi iv
               in (env, scanWith envB st bodyB)
            StmSwitch _ cs defB ->
              let st1 = foldl' (\acc (_, cb) -> scanWith env acc cb) st cs
               in (env, scanWith env st1 defB)
            StmComputedGoto _ arms ->
              let st1 = foldl' (\acc arm -> scanTree env acc arm) st arms
               in (env, st1)
            StmCUDAAsk {} -> (env, st)
            StmSync {} -> (env, st)
            StmFixCall {} -> (env, st)
          ItemWithRefPtr _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
             in (env, scanWith envIn' st inner)
          ItemWithString _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
             in (env, scanWith envIn' st inner)
          ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) inner ->
            let off0 = aeSmemOff env
                sz = sharedArrayBytes pn (Proxy @a)
                pv = Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))
                envIn' =
                  env
                    { aeSmemOff = off0 + sz,
                      aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)
                    }
             in (env, scanWith envIn' st inner)
          ItemWithStackBytes _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
             in (env, scanWith envIn' st inner)
          ItemOptimalGang _ b2 b4 b8 b16 b32 ->
            let st' = foldl' (\acc bi -> scanWith env acc bi) st [b2, b4, b8, b16, b32]
             in (env, st')

        scanWith env (rm, sm, sw, bw) b' =
          scanBlock (env {aeRefPtrs = rm, aeSlotPtrs = sm, aeSlotWritten = sw, aeWrittenBases = bw}) b'

        scanTree env st = \case
          ProgLinear b' _ -> scanWith env st b'
          ProgOptimalGang _ b2 b4 b8 b16 b32 ->
            foldl' (scanTree env) st [b2, b4, b8, b16, b32]

        recordEffectWrites env eff args st = case eff of
          EffMem ops ->
            foldl' (recordOp env args) st ops
          _ -> st

        recordOp env args (rm, sm, sw, bw) op
          | amoKind op == MARead = (rm, sm, sw, bw)
          | otherwise =
              case hargsLookup (amoPtrArgIdx op) args of
                Nothing -> (rm, sm, sw, bw)
                Just (SomeCSEExp ptrE) ->
                  let pvs = evalPtrExp env ptrE
                      mbIdxOff = case amoIdxArgIdx op of
                        Nothing -> Just (idxConst 0)
                        Just ii ->
                          case hargsLookup ii args of
                            Just (SomeCSEExp ie)
                              | amoElemBytes op > 0 ->
                                  Just (scaleIdx (fromIntegral (amoElemBytes op)) (evalIdxExp env ie))
                            _ -> Nothing
                      -- Check if this is a pointer-typed poke (arg 1 is value)
                      mbWrittenPtr = case hargsLookup 1 args of
                        Just (SomeCSEExp ve)
                          | Just (tr, _) <- emBind (expMeta ve),
                            isPtrTypeRep tr ->
                              Just (evalPtrExp env ve)
                        _ -> Nothing
                      stepPV (smA, swA, bwA) (PtrVal base off) =
                        let totOff = case mbIdxOff of
                              Just io -> addIdx off io
                              Nothing -> idxTop
                         in case (ivLo totOff, ivHi totOff) of
                              (Just c1, Just c2) | c1 == c2 ->
                                let key = (base, c1)
                                    swA' = Set.insert key swA
                                    smA' = case mbWrittenPtr of
                                      Just wpv -> Map.insertWith unionPtrSet key wpv smA
                                      Nothing -> Map.insert key unknownPtrSet smA
                                 in (smA', swA', bwA)
                              _ ->
                                (smA, swA, Set.insert base bwA)
                      (sm', sw', bw') = foldl' stepPV (sm, sw, bw) (Set.toList pvs)
                   in (rm, sm', sw', bw')

isIntTypeRep :: TR.TypeRep a -> Bool
isIntTypeRep tr
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Int64) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Int32) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Word64) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Word32) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @CInt) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Int16) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Word16) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Int8) = True
  | Just TR.HRefl <- TR.eqTypeRep tr (TR.typeRep @Word8) = True
  | otherwise = False

symIntSize :: SymInt -> Int
symIntSize = \case
  SIConst {} -> 1
  SIVar {} -> 1
  SICUDAField {} -> 1
  SIGlobalTid -> 1
  SIGlobalThreads -> 1
  SIChunkLo n -> 1 + symIntSize n
  SIChunkHi n -> 1 + symIntSize n
  SIIndicator b -> 1 + symBoolSize b
  SIOther -> 1
  SIAdd a b -> 1 + symIntSize a + symIntSize b
  SISub a b -> 1 + symIntSize a + symIntSize b
  SIMul a b -> 1 + symIntSize a + symIntSize b
  SIQuot a b -> 1 + symIntSize a + symIntSize b
  SIRem a b -> 1 + symIntSize a + symIntSize b
  SIMin a b -> 1 + symIntSize a + symIntSize b
  SIMax a b -> 1 + symIntSize a + symIntSize b

symBoolSize :: SymBool -> Int
symBoolSize = \case
  SBConst {} -> 1
  SBOther -> 1
  SBNot a -> 1 + symBoolSize a
  SBAnd a b -> 1 + symBoolSize a + symBoolSize b
  SBOr a b -> 1 + symBoolSize a + symBoolSize b
  SBLt _ a _ b -> 1 + symIntSize a + symIntSize b
  SBLe _ a _ b -> 1 + symIntSize a + symIntSize b
  SBEq _ a _ b -> 1 + symIntSize a + symIntSize b
  SBNe _ a _ b -> 1 + symIntSize a + symIntSize b

bindPureVar :: AnaEnv -> VarId e a -> CSEExp e a -> AnaEnv
bindPureVar env vid rhs =
  let k = vidKey vid
      tr = vidTypeRep vid
   in if isPtrTypeRep tr
        then env {aePtrVars = Map.insert k (evalPtrExp env rhs) (aePtrVars env)}
        else case TR.eqTypeRep tr (TR.typeRep @Bool) of
          Just TR.HRefl ->
            let sb = evalSymBool env rhs
             in if symBoolSize sb <= 20
                  then env {aeSymBools = Map.insert k sb (aeSymBools env)}
                  else env
          Nothing
            | isIntTypeRep tr ->
                let si = evalSymInt env rhs
                    iv = evalIdxExp env rhs
                    siStore = if symIntSize si <= 20 then si else SIVar k
                 in env
                      { aeIdxVars = Map.insert k iv (aeIdxVars env),
                        aeSymInts = Map.insert k siStore (aeSymInts env)
                      }
            | otherwise -> env

bindEffectVal :: AnaEnv -> VarId e res -> EffectInfo -> HArgs (CSEExp e) ts -> AnaEnv
bindEffectVal env vid eff args =
  let k = vidKey vid
   in case eff of
        EffAlloc ->
          env {aePtrVars = Map.insert k (Set.singleton (PtrVal (PBAlloc k) (idxConst 0))) (aePtrVars env)}
        EffMem [op]
          | amoKind op == MARead,
            isPtrTypeRep (vidTypeRep vid) ->
              let pv = resolveLoadedPtr env op args
               in env {aePtrVars = Map.insert k pv (aePtrVars env)}
        _
          | isPtrTypeRep (vidTypeRep vid) ->
              env {aePtrVars = Map.insert k unknownPtrSet (aePtrVars env)}
          | otherwise -> env

resolveLoadedPtr :: AnaEnv -> ArgMemOp -> HArgs (CSEExp e) ts -> PtrSet
resolveLoadedPtr env op args =
  case hargsLookup (amoPtrArgIdx op) args of
    Nothing -> unknownPtrSet
    Just (SomeCSEExp ptrE) ->
      let pvs = evalPtrExp env ptrE
          idxIv = case amoIdxArgIdx op of
            Nothing -> idxConst 0
            Just ii -> case hargsLookup ii args of
              Just (SomeCSEExp ie) -> evalIdxExp env ie
              Nothing -> idxTop
          eb = fromIntegral (max 0 (amoElemBytes op)) :: Int64
          resolveOne (PtrVal base off) =
            let totOff = if eb > 0 then addIdx off (scaleIdx eb idxIv) else idxTop
             in case (ivLo totOff, ivHi totOff) of
                  (Just c1, Just c2)
                    | c1 == c2 ->
                        if Set.member base (aeWrittenBases env)
                          then unknownPtrSet
                          else
                            if Set.member (base, c1) (aeSlotWritten env)
                              then Map.findWithDefault unknownPtrSet (base, c1) (aeSlotPtrs env)
                              else case base of
                                PBParam pIdx
                                  | eb > 0, c1 `rem` eb == 0 ->
                                      Set.singleton (PtrVal (PBParamElem pIdx (fromIntegral (c1 `quot` eb))) (idxConst 0))
                                _ -> unknownPtrSet
                  _ -> unknownPtrSet
       in foldl' unionPtrSet Set.empty (map resolveOne (Set.toList pvs))

--------------------------------------------------------------------------------
-- Symbolic Integer, Interval, ThreadIdxForm, and Pointer Evaluators
--------------------------------------------------------------------------------

varKeyOfExp :: CSEExp e a -> Maybe VarKey
varKeyOfExp = \case
  ExpVar _ (VarId (VarCUDAField _) _ _) -> Nothing
  ExpVar _ (VarId k _ _) -> Just k
  ExpOp _ "ExpIntegralCast.toIntegral" _ _ _ (HCons x HNil) _ -> varKeyOfExp x
  ExpOp _ "coerceExpNewtype" _ _ _ (HCons x HNil) _ -> varKeyOfExp x
  _ -> Nothing

evalSymInt :: AnaEnv -> CSEExp e a -> SymInt
evalSymInt env = go (0 :: Int)
  where
    go :: Int -> CSEExp e b -> SymInt
    go !d e
      | d >= 8 = SIOther
      | otherwise =
          case emConstVal (expMeta e) of
            Just (CVInt n)
              | n >= toInteger (minBound :: Int64),
                n <= toInteger (maxBound :: Int64) ->
                  SIConst (fromInteger n)
            _ -> case e of
              ExpVar _ (VarId (VarCUDAField i) _ _) -> SICUDAField i
              ExpVar _ (VarId k _ _) ->
                case Map.lookup k (aeSymInts env) of
                  Just si -> si
                  Nothing -> SIVar k
              ExpCondNode _ cond tE fE _ ->
                let cs = evalSymBool env cond
                    ts = go (d + 1) tE
                    fs = go (d + 1) fE
                 in cap $ case cs of
                      SBLt _ a _ b
                        | ts == a && fs == b -> SIMin a b
                        | ts == b && fs == a -> SIMax a b
                      SBLe _ a _ b
                        | ts == a && fs == b -> SIMin a b
                        | ts == b && fs == a -> SIMax a b
                      _
                        | ts == SIConst 1 && fs == SIConst 0 -> SIIndicator cs
                        | ts == SIConst 0 && fs == SIConst 1 -> SIIndicator (SBNot cs)
                        | otherwise -> SIOther
              ExpOp _ tag _ _ _ args _ -> case (tag, args) of
                ("ExpIntegralCast.toIntegral", HCons x HNil) -> go d x
                ("coerceExpNewtype", HCons x HNil) -> go d x
                ("Num.+", HCons a (HCons b HNil)) -> cap (simplifySymInt (SIAdd (go (d + 1) a) (go (d + 1) b)))
                ("Num.-", HCons a (HCons b HNil)) -> cap (simplifySymInt (SISub (go (d + 1) a) (go (d + 1) b)))
                ("Num.*", HCons a (HCons b HNil)) -> cap (simplifySymInt (SIMul (go (d + 1) a) (go (d + 1) b)))
                ("ExpIntegral.quotient", HCons a (HCons b HNil)) -> cap (simplifySymInt (SIQuot (go (d + 1) a) (go (d + 1) b)))
                ("ExpIntegral.remainder", HCons a (HCons b HNil)) -> cap (simplifySymInt (SIRem (go (d + 1) a) (go (d + 1) b)))
                ("Meet./\\", HCons a (HCons b HNil)) -> cap (SIMin (go (d + 1) a) (go (d + 1) b))
                ("Join.\\/", HCons a (HCons b HNil)) -> cap (SIMax (go (d + 1) a) (go (d + 1) b))
                _ -> SIOther
              _ -> SIOther
    cap si = if symIntSize si <= 28 then si else SIOther

simplifySymInt :: SymInt -> SymInt
simplifySymInt = \case
  SIAdd (SIConst a) (SIConst b) -> SIConst (a + b)
  SIAdd x (SIConst 0) -> x
  SIAdd (SIConst 0) x -> x
  SISub (SIConst a) (SIConst b) -> SIConst (a - b)
  SISub x (SIConst 0) -> x
  SIMul (SIConst a) (SIConst b) -> SIConst (a * b)
  SIMul _ (SIConst 0) -> SIConst 0
  SIMul (SIConst 0) _ -> SIConst 0
  SIMul x (SIConst 1) -> x
  SIMul (SIConst 1) x -> x
  -- Canonical atomic thread/grid coordinates
  SIMul (SICUDAField 9) (SICUDAField 3) -> SIGlobalThreads
  SIMul (SICUDAField 3) (SICUDAField 9) -> SIGlobalThreads
  SIAdd (SIMul (SICUDAField 0) (SICUDAField 3)) (SICUDAField 6) -> SIGlobalTid
  SIAdd (SIMul (SICUDAField 3) (SICUDAField 0)) (SICUDAField 6) -> SIGlobalTid
  SIAdd (SICUDAField 6) (SIMul (SICUDAField 0) (SICUDAField 3)) -> SIGlobalTid
  SIAdd (SICUDAField 6) (SIMul (SICUDAField 3) (SICUDAField 0)) -> SIGlobalTid
  -- Recognize CPU gridRangeNoSync balanced-remainder chunk start:
  --   cLo = gTid * (N / P) + min(gTid, N % P)  where P = min(N, gThreads) or gThreads
  SIAdd a b
    | Just n <- matchBalancedChunkLo a b -> SIChunkLo n
    | Just n <- matchBalancedChunkLo b a -> SIChunkLo n
  -- Recognize CPU gridRangeNoSync balanced-remainder chunk end:
  --   cHi = (cLo + (N / P)) + ind(gTid < N % P)  or  cLo + ((N / P) + ind(gTid < N % P))
  SIAdd a b
    | Just n <- matchBalancedChunkHi a b -> SIChunkHi n
    | Just n <- matchBalancedChunkHi b a -> SIChunkHi n
  -- Recognize (v % m) + ((v / m) % k) * m  ==>  v % (m * k)
  SIAdd (SIRem v1 (SIConst m1)) (SIMul (SIRem (SIQuot v2 (SIConst m2)) (SIConst k)) (SIConst m3))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 && k > 0 ->
        SIRem v1 (SIConst (m1 * k))
  SIAdd (SIMul (SIRem (SIQuot v2 (SIConst m2)) (SIConst k)) (SIConst m3)) (SIRem v1 (SIConst m1))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 && k > 0 ->
        SIRem v1 (SIConst (m1 * k))
  SIAdd (SIRem v1 (SIConst m1)) (SIMul (SIConst m3) (SIRem (SIQuot v2 (SIConst m2)) (SIConst k)))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 && k > 0 ->
        SIRem v1 (SIConst (m1 * k))
  SIAdd (SIMul (SIConst m3) (SIRem (SIQuot v2 (SIConst m2)) (SIConst k))) (SIRem v1 (SIConst m1))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 && k > 0 ->
        SIRem v1 (SIConst (m1 * k))
  -- Also (v % m) + (v / m) * m ==> v
  SIAdd (SIRem v1 (SIConst m1)) (SIMul (SIQuot v2 (SIConst m2)) (SIConst m3))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 -> v1
  SIAdd (SIMul (SIQuot v2 (SIConst m2)) (SIConst m3)) (SIRem v1 (SIConst m1))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 -> v1
  SIAdd (SIRem v1 (SIConst m1)) (SIMul (SIConst m3) (SIQuot v2 (SIConst m2)))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 -> v1
  SIAdd (SIMul (SIConst m3) (SIQuot v2 (SIConst m2))) (SIRem v1 (SIConst m1))
    | v1 == v2 && m1 == m2 && m1 == m3 && m1 > 0 -> v1
  x -> x
  where
    isChunkDivisor n = \case
      SIGlobalThreads -> True
      SIMin a b -> (a == n && b == SIGlobalThreads) || (b == n && a == SIGlobalThreads)
      _ -> False

    matchBaseSz = \case
      SIQuot n d | n /= SIOther && isChunkDivisor n d -> Just (n, d)
      _ -> Nothing

    matchRemSz n d = \case
      SIRem n' d' -> n == n' && d == d'
      _ -> False

    matchTidTimesBase = \case
      SIMul SIGlobalTid b -> matchBaseSz b
      SIMul b SIGlobalTid -> matchBaseSz b
      _ -> Nothing

    matchExtraBefore n d = \case
      SIMin SIGlobalTid r -> matchRemSz n d r
      SIMin r SIGlobalTid -> matchRemSz n d r
      _ -> False

    matchBalancedChunkLo a b =
      case matchTidTimesBase a of
        Just (n, d) | matchExtraBefore n d b -> Just n
        _ -> Nothing

    matchHasExtra n d = \case
      SIIndicator (SBLt _ SIGlobalTid _ r) -> matchRemSz n d r
      _ -> False

    matchBalancedChunkHi a b =
      case (a, b) of
        -- (cLo + baseSz) + hasExtra
        (SIAdd (SIChunkLo n) baseS, ind)
          | Just (n', d) <- matchBaseSz baseS,
            n == n',
            matchHasExtra n d ind ->
              Just n
        (SIAdd baseS (SIChunkLo n), ind)
          | Just (n', d) <- matchBaseSz baseS,
            n == n',
            matchHasExtra n d ind ->
              Just n
        -- cLo + (baseSz + hasExtra)
        (SIChunkLo n, SIAdd baseS ind)
          | Just (n', d) <- matchBaseSz baseS,
            n == n',
            matchHasExtra n d ind ->
              Just n
        (SIChunkLo n, SIAdd ind baseS)
          | Just (n', d) <- matchBaseSz baseS,
            n == n',
            matchHasExtra n d ind ->
              Just n
        _ -> Nothing

evalSymBool :: AnaEnv -> CSEExp e a -> SymBool
evalSymBool env = go (0 :: Int)
  where
    go :: Int -> CSEExp e b -> SymBool
    go !d e
      | d >= 6 = SBOther
      | otherwise =
          case emConstVal (expMeta e) of
            Just (CVBool b) -> SBConst b
            _ -> case e of
              ExpVar _ (VarId k _ _) ->
                Map.findWithDefault SBOther k (aeSymBools env)
              ExpShortCircuit _ SCLand a b _ -> SBAnd (go (d + 1) a) (go (d + 1) b)
              ExpShortCircuit _ SCLor a b _ -> SBOr (go (d + 1) a) (go (d + 1) b)
              ExpOp _ tag _ _ _ args _ -> case (tag, args) of
                ("ExpBool.lnot", HCons a HNil) -> SBNot (go (d + 1) a)
                ("ExpOrd.lt", HCons a (HCons b HNil)) -> SBLt (varKeyOfExp a) (evalSymInt env a) (varKeyOfExp b) (evalSymInt env b)
                ("ExpOrd.le", HCons a (HCons b HNil)) -> SBLe (varKeyOfExp a) (evalSymInt env a) (varKeyOfExp b) (evalSymInt env b)
                ("ExpOrd.gt", HCons a (HCons b HNil)) -> SBLt (varKeyOfExp b) (evalSymInt env b) (varKeyOfExp a) (evalSymInt env a)
                ("ExpOrd.ge", HCons a (HCons b HNil)) -> SBLe (varKeyOfExp b) (evalSymInt env b) (varKeyOfExp a) (evalSymInt env a)
                ("ExpEq.eq", HCons a (HCons b HNil)) -> SBEq (varKeyOfExp a) (evalSymInt env a) (varKeyOfExp b) (evalSymInt env b)
                ("ExpEq.ne", HCons a (HCons b HNil)) -> SBNe (varKeyOfExp a) (evalSymInt env a) (varKeyOfExp b) (evalSymInt env b)
                _ -> SBOther
              _ -> SBOther

evalIdxSym :: AnaEnv -> SymInt -> IdxVal
evalIdxSym env = \case
  SIConst c -> idxConst c
  SICUDAField 0 ->
    let hintHi = fmap (\g -> fromIntegral g - 1) (sohKnownGridDimX (aeHints env))
        hi = combineMinHi hintHi (IntMap.lookup 0 (aeFieldHi env))
     in case hi of
          Just 0 -> idxConst 0
          _ -> IdxVal (Just 0) hi TIFBlockIdxX
  SICUDAField 3 ->
    case sohKnownBlockDimX (aeHints env) of
      Just b -> IdxVal (Just (fromIntegral b)) (Just (fromIntegral b)) TIFBlockDimX
      Nothing -> IdxVal (Just 1) Nothing TIFBlockDimX
  SICUDAField 6 ->
    let hintHi = fmap (\b -> fromIntegral b - 1) (sohKnownBlockDimX (aeHints env))
        hi = combineMinHi hintHi (IntMap.lookup 6 (aeFieldHi env))
     in case hi of
          Just 0 -> idxConst 0
          _ -> IdxVal (Just 0) hi TIFThreadIdxX
  SICUDAField 9 ->
    case sohKnownGridDimX (aeHints env) of
      Just 1 -> IdxVal (Just 1) (Just 1) TIFGridDimX
      Just g -> IdxVal (Just 1) (Just (fromIntegral g)) TIFGridDimX
      Nothing -> IdxVal (Just 1) Nothing TIFGridDimX
  SICUDAField i -> IdxVal (Just 0) (IntMap.lookup i (aeFieldHi env)) TIFArbitrary
  SIGlobalTid ->
    let hi = case (sohKnownGridDimX (aeHints env), sohKnownBlockDimX (aeHints env)) of
          (Just g, Just b) -> Just (fromIntegral (g * b) - 1)
          _ -> Nothing
     in IdxVal (Just 0) hi TIFGlobalTid
  SIGlobalThreads ->
    case (sohKnownGridDimX (aeHints env), sohKnownBlockDimX (aeHints env)) of
      (Just 1, Just b) -> IdxVal (Just (fromIntegral b)) (Just (fromIntegral b)) TIFGlobalThreads
      (Just g, Just b) -> IdxVal (Just (fromIntegral b)) (Just (fromIntegral (g * b))) TIFGlobalThreads
      (_, Just b) -> IdxVal (Just (fromIntegral b)) Nothing TIFGlobalThreads
      _ -> IdxVal (Just 1) Nothing TIFGlobalThreads
  SIChunkLo n ->
    let hi = case n of
          SIConst c | c >= 0 -> Just c
          _ -> Nothing
     in IdxVal (Just 0) hi (TIFCPUChunkedLo n)
  SIChunkHi n ->
    let hi = case n of
          SIConst c | c >= 0 -> Just c
          _ -> Nothing
     in IdxVal (Just 0) hi TIFArbitrary
  SIIndicator _ -> IdxVal (Just 0) (Just 1) TIFArbitrary
  SIVar k -> Map.findWithDefault idxTop k (aeIdxVars env)
  SIAdd a b -> addIdx (evalIdxSym env a) (evalIdxSym env b)
  SISub a b -> subIdx (evalIdxSym env a) (evalIdxSym env b)
  SIMul a b -> mulIdx (evalIdxSym env a) (evalIdxSym env b)
  SIQuot a b -> quotIdx (evalIdxSym env a) (evalIdxSym env b)
  SIRem a b -> remIdx (evalIdxSym env a) (evalIdxSym env b)
  SIMin a b ->
    let ia = evalIdxSym env a
        ib = evalIdxSym env b
     in IdxVal (min <$> ivLo ia <*> ivLo ib) (combineMinHi (ivHi ia) (ivHi ib)) TIFArbitrary
  SIMax a b ->
    let ia = evalIdxSym env a
        ib = evalIdxSym env b
     in IdxVal (combineMaxLo (ivLo ia) (ivLo ib)) (max <$> ivHi ia <*> ivHi ib) TIFArbitrary
  SIOther -> idxTop
  where
    combineMinHi (Just x) (Just y) = Just (min x y)
    combineMinHi (Just x) Nothing = Just x
    combineMinHi Nothing (Just y) = Just y
    combineMinHi Nothing Nothing = Nothing

    combineMaxLo (Just x) (Just y) = Just (max x y)
    combineMaxLo (Just x) Nothing = Just x
    combineMaxLo Nothing (Just y) = Just y
    combineMaxLo Nothing Nothing = Nothing

evalIdxExp :: AnaEnv -> CSEExp e a -> IdxVal
evalIdxExp env e =
  case emConstVal (expMeta e) of
    Just (CVInt n)
      | n >= toInteger (minBound :: Int64),
        n <= toInteger (maxBound :: Int64) ->
          idxConst (fromInteger n)
    _ -> case e of
      ExpVar _ (VarId (VarCUDAField i) _ _) -> evalIdxSym env (SICUDAField i)
      ExpVar _ (VarId k _ _)
        | Just iv <- Map.lookup k (aeIdxVars env) -> iv
      ExpOp _ tag _ _ _ args _ -> case (tag, args) of
        ("ExpIntegralCast.toIntegral", HCons x HNil) -> evalIdxExp env x
        ("coerceExpNewtype", HCons x HNil) -> evalIdxExp env x
        ("Num.+", HCons a (HCons b HNil)) ->
          let direct = addIdx (evalIdxExp env a) (evalIdxExp env b)
           in case ivForm direct of
                TIFArbitrary ->
                  let symRes = evalIdxSym env (evalSymInt env e)
                   in if ivForm symRes /= TIFArbitrary
                        then symRes
                        else direct
                _ -> direct
        ("Num.-", HCons a (HCons b HNil)) -> subIdx (evalIdxExp env a) (evalIdxExp env b)
        ("Num.*", HCons a (HCons b HNil)) -> mulIdx (evalIdxExp env a) (evalIdxExp env b)
        ("ExpIntegral.quotient", HCons a (HCons b HNil)) -> quotIdx (evalIdxExp env a) (evalIdxExp env b)
        ("ExpIntegral.remainder", HCons a (HCons b HNil)) -> remIdx (evalIdxExp env a) (evalIdxExp env b)
        _ -> evalIdxSym env (evalSymInt env e)
      _ -> evalIdxSym env (evalSymInt env e)

addIdx :: IdxVal -> IdxVal -> IdxVal
addIdx a b =
  let lo = (+) <$> ivLo a <*> ivLo b
      hi = (+) <$> ivHi a <*> ivHi b
      form = case (ivForm a, ivForm b) of
        (TIFConst x, TIFConst y) -> TIFConst (x + y)
        (f, TIFConst 0) -> f
        (TIFConst 0, f) -> f
        (TIFLinear sc off f, TIFConst c) -> TIFLinear sc (off + c) f
        (TIFConst c, TIFLinear sc off f) -> TIFLinear sc (off + c) f
        (TIFGlobalTid, _) | isNonNegStride TIFGlobalThreads b -> TIFGridStrided
        (_, TIFGlobalTid) | isNonNegStride TIFGlobalThreads a -> TIFGridStrided
        (TIFThreadIdxX, _) | isNonNegStride TIFBlockDimX b -> TIFBlockStrided
        (_, TIFThreadIdxX) | isNonNegStride TIFBlockDimX a -> TIFBlockStrided
        -- CPU SIMD chunked vector index: cLo + iv * w (where iv in [0, (cHi - cLo) / w))
        (TIFCPUChunkedLo n1, TIFLinear w1 0 (TIFCPUChunkedVec n2 w2))
          | n1 == n2 && w1 == w2 && w1 > 0 -> TIFCPUChunkedVecIdx n1 w1
        (TIFLinear w1 0 (TIFCPUChunkedVec n2 w2), TIFCPUChunkedLo n1)
          | n1 == n2 && w1 == w2 && w1 > 0 -> TIFCPUChunkedVecIdx n1 w1
        (TIFBlockIdxX, _) -> TIFArbitrary
        (f, TIFConst c) | isThreadOwnedForm f -> TIFLinear 1 c f
        (TIFConst c, f) | isThreadOwnedForm f -> TIFLinear 1 c f
        (TIFLinear 1 0 TIFGlobalTid, _) | isNonNegStride TIFGlobalThreads b -> TIFGridStrided
        _ -> TIFArbitrary
      -- Special pattern: blockIdx.x * blockDim.x + threadIdx.x
      form' = case (ivForm a, ivForm b) of
        (TIFLinear (-1) 0 TIFBlockIdxX, TIFThreadIdxX) -> TIFGlobalTid
        (TIFThreadIdxX, TIFLinear (-1) 0 TIFBlockIdxX) -> TIFGlobalTid
        _ -> form
   in IdxVal lo hi form'
  where
    isNonNegStride expected iv =
      case (ivForm iv, ivLo iv) of
        (TIFLinear (-2) 0 s, Just l) | s == expected && l >= 0 -> True
        (s, Just l) | s == expected && l >= 0 -> True
        _ -> False

subIdx :: IdxVal -> IdxVal -> IdxVal
subIdx a b =
  let lo = (-) <$> ivLo a <*> ivHi b
      hi = (-) <$> ivHi a <*> ivLo b
      form = case (ivForm a, ivForm b) of
        (TIFConst x, TIFConst y) -> TIFConst (x - y)
        (f, TIFConst 0) -> f
        (TIFLinear sc off f, TIFConst c) -> TIFLinear sc (off - c) f
        (f, TIFConst c) | isThreadOwnedForm f -> TIFLinear 1 (negate c) f
        _ -> TIFArbitrary
   in IdxVal lo hi form

scaleIdx :: Int64 -> IdxVal -> IdxVal
scaleIdx 0 _ = idxConst 0
scaleIdx 1 x = x
scaleIdx sc x
  | sc > 0 =
      let lo = (* sc) <$> ivLo x
          hi = (* sc) <$> ivHi x
          form = case ivForm x of
            TIFConst c -> TIFConst (sc * c)
            TIFLinear a b f | a > 0 -> TIFLinear (sc * a) (sc * b) f
            f | isThreadOwnedForm f -> TIFLinear sc 0 f
            _ -> TIFArbitrary
       in IdxVal lo hi form
  | otherwise =
      IdxVal ((* sc) <$> ivHi x) ((* sc) <$> ivLo x) TIFArbitrary

mulIdx :: IdxVal -> IdxVal -> IdxVal
mulIdx a b = case (ivForm a, ivForm b) of
  (TIFConst c, _) -> scaleIdx c b
  (_, TIFConst c) -> scaleIdx c a
  (TIFBlockIdxX, TIFBlockDimX) ->
    IdxVal (mulNonNeg (ivLo a) (ivLo b)) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-1) 0 TIFBlockIdxX)
  (TIFBlockDimX, TIFBlockIdxX) ->
    IdxVal (mulNonNeg (ivLo a) (ivLo b)) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-1) 0 TIFBlockIdxX)
  (TIFGridDimX, TIFBlockDimX) ->
    IdxVal (mulNonNeg (ivLo a) (ivLo b)) (mulNonNeg (ivHi a) (ivHi b)) TIFGlobalThreads
  (TIFBlockDimX, TIFGridDimX) ->
    IdxVal (mulNonNeg (ivLo a) (ivLo b)) (mulNonNeg (ivHi a) (ivHi b)) TIFGlobalThreads
  (TIFRangeOf _, TIFGlobalThreads)
    | maybe False (>= 0) (ivLo a) ->
        IdxVal (Just 0) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-2) 0 TIFGlobalThreads)
  (TIFGlobalThreads, TIFRangeOf _)
    | maybe False (>= 0) (ivLo b) ->
        IdxVal (Just 0) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-2) 0 TIFGlobalThreads)
  (TIFRangeOf _, TIFBlockDimX)
    | maybe False (>= 0) (ivLo a) ->
        IdxVal (Just 0) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-2) 0 TIFBlockDimX)
  (TIFBlockDimX, TIFRangeOf _)
    | maybe False (>= 0) (ivLo b) ->
        IdxVal (Just 0) (mulNonNeg (ivHi a) (ivHi b)) (TIFLinear (-2) 0 TIFBlockDimX)
  _ ->
    IdxVal (mulNonNeg (ivLo a) (ivLo b)) (mulNonNeg (ivHi a) (ivHi b)) TIFArbitrary
  where
    mulNonNeg (Just x) (Just y) | x >= 0 && y >= 0 = Just (x * y)
    mulNonNeg _ _ = Nothing

quotIdx :: IdxVal -> IdxVal -> IdxVal
quotIdx a b = case (ivForm a, ivForm b) of
  (TIFConst x, TIFConst y) | y /= 0 -> idxConst (x `quot` y)
  (_, TIFConst y)
    | y > 0 ->
        IdxVal ((`quot` y) <$> ivLo a) ((`quot` y) <$> ivHi a) TIFArbitrary
  _
    | maybe False (>= 0) (ivLo a),
      maybe False (>= 1) (ivLo b) ->
        let lo = case (ivLo a, ivHi b) of
              (Just l, Just h) | h > 0 -> Just (l `quot` h)
              _ -> Just 0
            hi = (`quot` fromMaybe 1 (ivLo b)) <$> ivHi a
         in IdxVal lo hi TIFArbitrary
    | otherwise -> idxTop

remIdx :: IdxVal -> IdxVal -> IdxVal
remIdx a b = case (ivForm a, ivForm b) of
  (TIFConst x, TIFConst y) | y /= 0 -> idxConst (x `rem` y)
  (_, TIFConst y)
    | y > 0,
      Just l <- ivLo a,
      l >= 0 ->
        case ivHi a of
          Just h | h < y -> a -- Algebraic identity: 0 <= v < m ==> v % m == v
          _ -> IdxVal (Just 0) (Just (y - 1)) TIFArbitrary
  _ -> idxTop

isThreadOwnedForm :: ThreadIdxForm -> Bool
isThreadOwnedForm = \case
  TIFGlobalTid -> True
  TIFGridStrided -> True
  TIFThreadIdxX -> True
  TIFBlockStrided -> True
  TIFBlockIdxX -> True
  TIFCPUChunked _ -> True
  TIFCPUChunkedVec _ _ -> True
  TIFCPUChunkedVecIdx _ _ -> True
  _ -> False

-- | Recognize canonical CPU/CUDA range patterns for @StmRange lo hi iv body@.
bindRangeVar :: AnaEnv -> CSEExp e Int64 -> CSEExp e Int64 -> VarId e Int64 -> AnaEnv
bindRangeVar env loE hiE iv =
  let loSym = evalSymInt env loE
      hiSym = evalSymInt env hiE
      loIv = evalIdxExp env loE
      hiIv = evalIdxExp env hiE
      k = vidKey iv
      ivHiBound = fmap (subtract 1) (ivHi hiIv)
      mbChunkN = matchCPUChunkedRange loSym hiSym
      mbChunkVec = matchCPUChunkedVecRange loSym hiSym
      (form, loB, hiB)
        | Just n <- mbChunkN =
            let hiN = case n of
                  SIConst c | c > 0 -> Just (c - 1)
                  _ -> ivHiBound
             in (TIFCPUChunked n, Just 0, hiN)
        | Just (n, w) <- mbChunkVec =
            let hiN = case n of
                  SIConst c | c >= w -> Just ((c `quot` w) - 1)
                  _ -> ivHiBound
             in (TIFCPUChunkedVec n w, Just 0, hiN)
        | ivForm loIv == TIFThreadIdxX && isPlusOneOrMin loSym hiSym = (TIFThreadIdxX, ivLo loIv, ivHiBound)
        | ivForm loIv == TIFGlobalTid && isPlusOneOrMin loSym hiSym = (TIFGlobalTid, ivLo loIv, ivHiBound)
        | otherwise = (TIFRangeOf k, ivLo loIv, ivHiBound)
      ivVal = IdxVal loB hiB form
      env1 =
        env
          { aeIdxVars = Map.insert k ivVal (aeIdxVars env),
            aeSymInts = Map.insert k (SIVar k) (aeSymInts env)
          }
      pred' = case (form, ivHi hiIv) of
        (TIFGlobalTid, Just h) | h <= 1 -> refinePred (aePred env1) TPSingleThread
        (TIFGlobalTid, Just h)
          | Just bDim <- sohKnownBlockDimX (aeHints env1),
            h <= fromIntegral bDim ->
              refinePred (aePred env1) TPBlock0Only
        (TIFThreadIdxX, Just h) | h <= 1 -> refinePred (aePred env1) TPBlockLead
        _ -> aePred env1
   in env1 {aePred = pred'}
  where
    isPlusOneOrMin loS = \case
      SIAdd a (SIConst 1) | a == loS -> True
      SIAdd (SIConst 1) a | a == loS -> True
      SIMin a b -> isPlusOneOrMin loS a || isPlusOneOrMin loS b
      _ -> False

    matchCPUChunkedRange loS hiS =
      case (loS, hiS) of
        -- 1. Balanced-remainder CPU gridRangeNoSync: [SIChunkLo n, SIChunkHi n)
        (SIChunkLo n1, SIChunkHi n2) | n1 == n2 -> Just n1
        -- 2. Scalar tail after SIMD chunked loop: [cLo + ((cHi - cLo) / w) * w, cHi)
        (SIAdd (SIChunkLo n1) (SIMul (SIQuot (SISub (SIChunkHi n2) (SIChunkLo n3)) (SIConst w1)) (SIConst w2)), SIChunkHi n4)
          | n1 == n2 && n1 == n3 && n1 == n4 && w1 == w2 && w1 > 0 -> Just n1
        (SIAdd (SIChunkLo n1) (SIMul (SIConst w2) (SIQuot (SISub (SIChunkHi n2) (SIChunkLo n3)) (SIConst w1))), SIChunkHi n4)
          | n1 == n2 && n1 == n3 && n1 == n4 && w1 == w2 && w1 > 0 -> Just n1
        -- 3. Classic integer-division chunking: [(gTid * N) / gThreads, ((gTid + 1) * N) / gThreads)
        (SIQuot numL SIGlobalThreads, SIQuot numH SIGlobalThreads) ->
          SIConst <$> matchChunkNums numL numH
        _ -> Nothing

    matchCPUChunkedVecRange loS hiS =
      case (loS, hiS) of
        (SIConst 0, SIQuot (SISub (SIChunkHi n1) (SIChunkLo n2)) (SIConst w))
          | n1 == n2 && w > 0 -> Just (n1, w)
        _ -> Nothing

    matchChunkNums numL numH =
      case (extractTidMulN numL, extractTidPlus1MulN numH) of
        (Just n1, Just n2) | n1 == n2 && n1 > 0 -> Just n1
        _ -> Nothing

    extractTidMulN = \case
      SIMul SIGlobalTid (SIConst n) -> Just n
      SIMul (SIConst n) SIGlobalTid -> Just n
      _ -> Nothing

    extractTidPlus1MulN = \case
      SIMul (SIAdd SIGlobalTid (SIConst 1)) (SIConst n) -> Just n
      SIMul (SIAdd (SIConst 1) SIGlobalTid) (SIConst n) -> Just n
      SIMul (SIConst n) (SIAdd SIGlobalTid (SIConst 1)) -> Just n
      SIMul (SIConst n) (SIAdd (SIConst 1) SIGlobalTid) -> Just n
      _ -> Nothing

-- | Refine 'AnaEnv' intervals and 'ThreadPred' using a branch condition.
refineByCond :: AnaEnv -> Bool -> CSEExp e Bool -> AnaEnv
refineByCond env truth condE = refineSymBool env truth (evalSymBool env condE)

refineSymBool :: AnaEnv -> Bool -> SymBool -> AnaEnv
refineSymBool env True = \case
  SBAnd a b -> refineSymBool (refineSymBool env True a) True b
  SBNot a -> refineSymBool env False a
  SBLt kL lhs _ (SIConst c) -> refineUpper env kL lhs (c - 1)
  SBLe kL lhs _ (SIConst c) -> refineUpper env kL lhs c
  SBLt _ (SIConst c) kR rhs -> refineLower env kR rhs (c + 1)
  SBLe _ (SIConst c) kR rhs -> refineLower env kR rhs c
  SBEq kL lhs _ (SIConst c) -> refineEqConst env kL lhs c
  SBEq _ (SIConst c) kR rhs -> refineEqConst env kR rhs c
  _ -> env
refineSymBool env False = \case
  SBOr a b -> refineSymBool (refineSymBool env False a) False b
  SBNot a -> refineSymBool env True a
  SBLt kL lhs _ (SIConst c) -> refineLower env kL lhs c
  SBLe kL lhs _ (SIConst c) -> refineLower env kL lhs (c + 1)
  SBLt _ (SIConst c) kR rhs -> refineUpper env kR rhs c
  SBLe _ (SIConst c) kR rhs -> refineUpper env kR rhs (c - 1)
  SBNe kL lhs _ (SIConst c) -> refineEqConst env kL lhs c
  SBNe _ (SIConst c) kR rhs -> refineEqConst env kR rhs c
  _ -> env

refineVarUpper :: Maybe VarKey -> Int64 -> AnaEnv -> AnaEnv
refineVarUpper Nothing _ env = env
refineVarUpper (Just k) hiB env =
  let old = Map.findWithDefault idxTop k (aeIdxVars env)
      newHi = maybe (Just hiB) (Just . min hiB) (ivHi old)
   in env {aeIdxVars = Map.insert k (old {ivHi = newHi}) (aeIdxVars env)}

refineVarLower :: Maybe VarKey -> Int64 -> AnaEnv -> AnaEnv
refineVarLower Nothing _ env = env
refineVarLower (Just k) loB env =
  let old = Map.findWithDefault idxTop k (aeIdxVars env)
      newLo = maybe (Just loB) (Just . max loB) (ivLo old)
   in env {aeIdxVars = Map.insert k (old {ivLo = newLo}) (aeIdxVars env)}

refineVarEq :: Maybe VarKey -> Int64 -> AnaEnv -> AnaEnv
refineVarEq Nothing _ env = env
refineVarEq (Just k) c env =
  let old = Map.findWithDefault idxTop k (aeIdxVars env)
   in env {aeIdxVars = Map.insert k (old {ivLo = Just c, ivHi = Just c}) (aeIdxVars env)}

refineUpper :: AnaEnv -> Maybe VarKey -> SymInt -> Int64 -> AnaEnv
refineUpper env mbK sym hiB =
  let iv = case mbK of
        Just k | Just ivK <- Map.lookup k (aeIdxVars env) -> ivK
        _ -> evalIdxSym env sym
      env1 = refineVarUpper mbK hiB env
      env2 = case sym of
        SIVar k -> refineVarUpper (Just k) hiB env1
        SICUDAField i -> env1 {aeFieldHi = IntMap.insertWith min i hiB (aeFieldHi env1)}
        _ -> env1
      pred' = case ivForm iv of
        TIFGlobalTid | hiB <= 0 -> refinePred (aePred env2) TPSingleThread
        TIFGridStrided | hiB <= 0 -> refinePred (aePred env2) TPSingleThread
        TIFGlobalTid
          | Just bDim <- sohKnownBlockDimX (aeHints env2),
            hiB < fromIntegral bDim ->
              refinePred (aePred env2) TPBlock0Only
        TIFGridStrided
          | Just bDim <- sohKnownBlockDimX (aeHints env2),
            hiB < fromIntegral bDim ->
              refinePred (aePred env2) TPBlock0Only
        TIFBlockIdxX | hiB <= 0 -> refinePred (aePred env2) TPBlock0Only
        TIFThreadIdxX | hiB <= 0 -> refinePred (aePred env2) TPBlockLead
        TIFBlockStrided | hiB <= 0 -> refinePred (aePred env2) TPBlockLead
        _ -> aePred env2
   in env2 {aePred = pred'}

refineLower :: AnaEnv -> Maybe VarKey -> SymInt -> Int64 -> AnaEnv
refineLower env mbK sym loB =
  let env1 = refineVarLower mbK loB env
   in case sym of
        SIVar k -> refineVarLower (Just k) loB env1
        _ -> env1

refineEqConst :: AnaEnv -> Maybe VarKey -> SymInt -> Int64 -> AnaEnv
refineEqConst env mbK sym c =
  let iv = case mbK of
        Just k | Just ivK <- Map.lookup k (aeIdxVars env) -> ivK
        _ -> evalIdxSym env sym
      env1 = refineVarEq mbK c env
      env2 = case sym of
        SIVar k -> refineVarEq (Just k) c env1
        SICUDAField i -> env1 {aeFieldHi = IntMap.insertWith min i c (aeFieldHi env1)}
        _ -> env1
      pred' = case ivForm iv of
        TIFGlobalTid -> refinePred (aePred env2) TPSingleThread
        TIFGridStrided | c == 0 -> refinePred (aePred env2) TPSingleThread
        TIFBlockIdxX | c == 0 -> refinePred (aePred env2) TPBlock0Only
        TIFThreadIdxX -> refinePred (aePred env2) TPBlockLead
        TIFBlockStrided | c == 0 -> refinePred (aePred env2) TPBlockLead
        _ -> aePred env2
      env3 = env2 {aePred = pred'}
   in case sym of
        -- Warp-0 / lane-0 conjunction: (v / m == 0) implies 0 <= v <= m - 1;
        -- combined with (v % m == 0) implies v == 0 (e.g. warpId == 0 && lane == 0 ==> tid == 0).
        SIQuot inner (SIConst m)
          | c == 0 && m > 0 && maybe False (>= 0) (ivLo (evalIdxSym env3 inner)) ->
              let env4 = refineUpper env3 Nothing inner (m - 1)
               in if Set.member (inner, m) (aeZeroMods env4)
                    then refineEqConst env4 Nothing inner 0
                    else env4
        SIRem inner (SIConst m)
          | m > 0 && c >= 0 && c < m && maybe False (>= 0) (ivLo (evalIdxSym env3 inner)) ->
              case ivHi (evalIdxSym env3 inner) of
                Just h | h < m -> refineEqConst env3 Nothing inner c
                _
                  | c == 0 -> env3 {aeZeroMods = Set.insert (inner, m) (aeZeroMods env3)}
                  | otherwise -> env3
        _ -> env3

evalPtrExp :: AnaEnv -> CSEExp e a -> PtrSet
evalPtrExp env e = case e of
  ExpVar _ (VarId (VarParam i) _ _) ->
    Set.singleton (PtrVal (PBParam i) (idxConst 0))
  ExpVar _ (VarId k@(VarLocalFun _ i) _ _) ->
    Map.findWithDefault (Set.singleton (PtrVal (PBParam i) (idxConst 0))) k (aePtrVars env)
  ExpVar _ (VarId k _ _) ->
    Map.findWithDefault unknownPtrSet k (aePtrVars env)
  ExpOp _ tag imms _ _ args _ -> case (tag, args) of
    ("ExpPtrCast.ptrCast", HCons p HNil) -> evalPtrExp env p
    ("ExpPtrCast.toVoidPtr", HCons p HNil) -> evalPtrExp env p
    ("ExpPtrCast.fromVoidPtr", HCons p HNil) -> evalPtrExp env p
    ("ExpPair.mkVoidPtr", HCons p HNil) -> evalPtrExp env p
    ("ExpPair.unVoidPtr", HCons p HNil) -> evalPtrExp env p
    ("ExpPair.coerceExp", HCons p HNil) -> evalPtrExp env p
    ("coerceExpNewtype", HCons p HNil) -> evalPtrExp env p
    ("ExpPtr.ptrAdd", HCons p (HCons delta HNil)) ->
      let pvs = evalPtrExp env p
          dIv = evalIdxExp env delta
       in Set.map (\(PtrVal b off) -> PtrVal b (addIdx off dIv)) pvs
    ("ExpPtr.ptrIndex", HCons p (HCons idxE HNil)) ->
      let pvs = evalPtrExp env p
          eb = ptrElemBytesOfExp e
          eb' = if eb > 0 then eb else ptrElemBytesOfExp p
          dIv =
            if eb' > 0
              then scaleIdx (fromIntegral eb') (evalIdxExp env idxE)
              else idxTop
       in Set.map (\(PtrVal b off) -> PtrVal b (addIdx off dIv)) pvs
    ("ExpStructPtr.structFieldPtr", HCons p HNil) ->
      let pvs = evalPtrExp env p
          dIv = case imms of
            (offBs : _) | Just off <- decodeInt64LE offBs -> idxConst off
            _ -> idxTop
       in Set.map (\(PtrVal b off) -> PtrVal b (addIdx off dIv)) pvs
    _ -> unknownPtrSet
  ExpCondNode _ _ tE fE _ ->
    unionPtrSet (evalPtrExp env tE) (evalPtrExp env fE)
  ExpLetNode _ vid _ _ rhs body ->
    let env' = bindPureVar env vid rhs
     in evalPtrExp env' body
  _ -> unknownPtrSet

--------------------------------------------------------------------------------
-- Memory Events & Hazard Classification
--------------------------------------------------------------------------------

data MemEvent = MemEvent
  { meKind :: !MemAccessKind,
    meBase :: !PtrBase,
    meByteLo :: !(Maybe Int64),
    meByteHi :: !(Maybe Int64), -- exclusive byte upper bound
    meAccessBytes :: !Int,
    meThreadPred :: !ThreadPred,
    meIdxForm :: !ThreadIdxForm
  }
  deriving stock (Eq, Ord, Show)

opaqueEvent :: MemEvent
opaqueEvent =
  MemEvent
    { meKind = MAReadWrite,
      meBase = PBUnknown,
      meByteLo = Nothing,
      meByteHi = Nothing,
      meAccessBytes = 0,
      meThreadPred = TPAll,
      meIdxForm = TIFArbitrary
    }

effectEvents :: AnaEnv -> EffectInfo -> HArgs (CSEExp e) ts -> [MemEvent]
effectEvents env eff args = case eff of
  EffNone -> []
  EffWarp -> []
  EffOpaque -> [opaqueEvent]
  EffAlloc ->
    [ MemEvent
        { meKind = MAWrite,
          meBase = PBAllocLock,
          meByteLo = Nothing,
          meByteHi = Nothing,
          meAccessBytes = 0,
          meThreadPred = aePred env,
          meIdxForm = TIFArbitrary
        }
    ]
  EffFree argIdx ->
    let lockEv =
          MemEvent
            { meKind = MAWrite,
              meBase = PBAllocLock,
              meByteLo = Nothing,
              meByteHi = Nothing,
              meAccessBytes = 0,
              meThreadPred = aePred env,
              meIdxForm = TIFArbitrary
            }
        ptrEvs = case hargsLookup argIdx args of
          Nothing -> [opaqueEvent]
          Just (SomeCSEExp pE) ->
            [ MemEvent
                { meKind = MAWrite,
                  meBase = pvBase pv,
                  meByteLo = Nothing,
                  meByteHi = Nothing,
                  meAccessBytes = 0,
                  meThreadPred = aePred env,
                  meIdxForm = TIFArbitrary
                }
              | pv <- Set.toList (evalPtrExp env pE)
            ]
     in lockEv : ptrEvs
  EffMem ops -> concatMap (opEvents env args) ops

opEvents :: AnaEnv -> HArgs (CSEExp e) ts -> ArgMemOp -> [MemEvent]
opEvents env args op =
  case hargsLookup (amoPtrArgIdx op) args of
    Nothing -> [opaqueEvent]
    Just (SomeCSEExp ptrE) ->
      let pvs = evalPtrExp env ptrE
          eb = amoElemBytes op
          idxOff = case amoIdxArgIdx op of
            Nothing -> idxConst 0
            Just ii -> case hargsLookup ii args of
              Just (SomeCSEExp ie)
                | eb > 0 -> scaleIdx (fromIntegral eb) (evalIdxExp env ie)
              _ -> idxTop
          (accBytes, lenHi) = case amoLenArgIdx op of
            Just li -> case hargsLookup li args of
              Just (SomeCSEExp le) ->
                let lv = evalIdxExp env le
                 in case (ivLo lv, ivHi lv) of
                      (Just l1, Just l2) | l1 == l2 && l1 > 0 -> (fromIntegral l1, Just l1)
                      (_, Just l2) | l2 > 0 -> (0, Just l2)
                      _ -> (0, Nothing)
              Nothing -> (0, Nothing)
            Nothing
              | amoAccessBytes op > 0 -> (amoAccessBytes op, Just (fromIntegral (amoAccessBytes op)))
              | otherwise -> (0, Nothing)
          mkEv (PtrVal base off) =
            let tot = addIdx off idxOff
                lo = ivLo tot
                hiExcl = (+) <$> ivHi tot <*> lenHi
                normForm = case ivForm tot of
                  TIFLinear sc baseOff (TIFCPUChunked n)
                    | sc > 0 && accBytes > 0 && fromIntegral accBytes <= sc ->
                        TIFChunkSlice baseOff sc n
                  TIFCPUChunked n
                    | accBytes == 1 ->
                        TIFChunkSlice 0 1 n
                  TIFLinear sc baseOff (TIFCPUChunkedVecIdx n w)
                    | sc > 0 && w > 0 && accBytes > 0 && fromIntegral accBytes <= sc * w ->
                        TIFChunkSlice baseOff sc n
                  other -> other
             in MemEvent
                  { meKind = amoKind op,
                    meBase = base,
                    meByteLo = lo,
                    meByteHi = hiExcl,
                    meAccessBytes = accBytes,
                    meThreadPred = aePred env,
                    meIdxForm = normForm
                  }
       in map mkEv (Set.toList pvs)

isWriteKind :: MemAccessKind -> Bool
isWriteKind MARead = False
isWriteKind MAWrite = True
isWriteKind MAReadWrite = True

basesMayAlias :: SyncOptHints -> PtrBase -> PtrBase -> Bool
basesMayAlias hints b1 b2 = case (b1, b2) of
  (PBLocal k1, PBLocal k2) -> k1 == k2
  (PBLocal _, _) -> False
  (_, PBLocal _) -> False
  (PBShared a1 a2, PBShared b1' b2') -> a1 < b2' && b1' < a2
  (PBShared {}, _) -> False
  (_, PBShared {}) -> False
  (PBAllocLock, PBAllocLock) -> True
  (PBAllocLock, _) -> False
  (_, PBAllocLock) -> False
  (PBAlloc k1, PBAlloc k2) -> k1 == k2
  (PBAlloc _, PBUnknown) -> True
  (PBUnknown, PBAlloc _) -> True
  (PBAlloc _, _) -> False
  (_, PBAlloc _) -> False
  (PBUnknown, _) -> True
  (_, PBUnknown) -> True
  (PBParam i, PBParam j) -> i == j || not (sohDisjointParams hints)
  (PBParamElem p1 i1, PBParamElem p2 i2) -> (p1 == p2 && i1 == i2) || not (sohDisjointParams hints)
  (PBParam _, PBParamElem _ _) -> not (sohDisjointParams hints)
  (PBParamElem _ _, PBParam _) -> not (sohDisjointParams hints)

-- | Check whether two memory events may access overlapping memory locations
-- (ignoring thread identity — used for same-thread dependence and load sinking).
eventsMayOverlap :: SyncOptHints -> MemEvent -> MemEvent -> Bool
eventsMayOverlap hints u v
  | not (isWriteKind (meKind u) || isWriteKind (meKind v)) = False
  | not (basesMayAlias hints (meBase u) (meBase v)) = False
  | meBase u == meBase v,
    Just hi1 <- meByteHi u,
    Just lo2 <- meByteLo v,
    hi1 <= lo2 =
      False
  | meBase u == meBase v,
    Just hi2 <- meByteHi v,
    Just lo1 <- meByteLo u,
    hi2 <= lo1 =
      False
  | otherwise = True

-- | Exact cross-thread hazard classification between two memory events.
-- Returns 'Nothing' when no cross-thread synchronization is required,
-- 'Just SyncBlock' when intra-block synchronization suffices, or
-- 'Just SyncGrid' when full grid synchronization is required.
hazardScope :: SyncOptHints -> MemEvent -> MemEvent -> Maybe SyncKind
hazardScope hints u v
  | not (isWriteKind (meKind u) || isWriteKind (meKind v)) = Nothing
  | isLocalBase (meBase u) || isLocalBase (meBase v) = Nothing
  | not (eventsMayOverlap hints u v) = Nothing
  -- Single-thread execution on both sides: same thread, no cross-thread hazard
  | meThreadPred u == TPSingleThread && meThreadPred v == TPSingleThread = Nothing
  -- Shared memory with single-thread blocks is thread-private
  | isSharedBase (meBase u) && sohKnownBlockDimX hints == Just 1 = Nothing
  -- Single-thread grid overall: no cross-thread hazard anywhere
  | sohKnownGridDimX hints == Just 1 && sohKnownBlockDimX hints == Just 1 = Nothing
  -- Same-thread index ownership check on the exact same base
  | meBase u == meBase v && sameThreadAccess hints u v = Nothing
  -- Shared memory arena overlap is always intra-block
  | isSharedBase (meBase u) && isSharedBase (meBase v) =
      if sohKnownBlockDimX hints == Just 1 then Nothing else Just SyncBlock
  -- Both strictly in block 0, or known 1-block grid
  | sohKnownGridDimX hints == Just 1 || (isBlock0Pred (meThreadPred u) && isBlock0Pred (meThreadPred v)) =
      if sohKnownBlockDimX hints == Just 1 then Nothing else Just SyncBlock
  | otherwise = Just SyncGrid
  where
    isLocalBase (PBLocal _) = True
    isLocalBase _ = False

    isSharedBase (PBShared _ _) = True
    isSharedBase _ = False

    isBlock0Pred TPSingleThread = True
    isBlock0Pred TPBlock0Only = True
    isBlock0Pred _ = False

-- | Prove that two accesses to the exact same 'PtrBase' can only touch
-- overlapping bytes if executed by the exact same thread.
sameThreadAccess :: SyncOptHints -> MemEvent -> MemEvent -> Bool
sameThreadAccess hints u v
  | meAccessBytes u <= 0 || meAccessBytes v <= 0 = False
  | otherwise =
      case (meIdxForm u, meIdxForm v) of
        -- Disjoint CPU balanced-remainder / integer-division chunk slices
        -- (covers scalar, SIMD vector, and tail loops on the same partition N).
        (TIFChunkSlice bo1 eb1 n1, TIFChunkSlice bo2 eb2 n2) ->
          eb1 == eb2
            && n1 == n2
            && let bMin = min bo1 bo2
                   r1 = bo1 - bMin
                   r2 = bo2 - bMin
                in r1 + fromIntegral (meAccessBytes u) <= eb1
                     && r2 + fromIntegral (meAccessBytes v) <= eb1
        -- Thread-0 scalar access at base offset b0 vs index-0 of thread-indexed access:
        -- only thread 0 ever touches [b0, b0 + a) in the thread-indexed form.
        (TIFConst b0, fv) ->
          constMatchesThread0 hints (meBase u) (meThreadPred u) b0 (meAccessBytes u) (meThreadPred v) fv (meAccessBytes v)
        (fu, TIFConst b0) ->
          constMatchesThread0 hints (meBase u) (meThreadPred v) b0 (meAccessBytes v) (meThreadPred u) fu (meAccessBytes u)
        -- Shifted-origin linear theorem:
        -- [a * f1 + b1, a * f1 + b1 + w1) and [a * f2 + b2, a * f2 + b2 + w2)
        -- overlap ONLY IF f1 == f2 whenever (b1 - min b1 b2) + w1 <= a and (b2 - min b1 b2) + w2 <= a.
        _ ->
          case (unpackLinear (meIdxForm u), unpackLinear (meIdxForm v)) of
            (Just (a1, b1, f1), Just (a2, b2, f2))
              | a1 == a2,
                a1 > 0,
                let bMin = min b1 b2
                    r1 = b1 - bMin
                    r2 = b2 - bMin,
                r1 + fromIntegral (meAccessBytes u) <= a1,
                r2 + fromIntegral (meAccessBytes v) <= a1 ->
                  formsSameThread hints (meBase u) (meThreadPred u) f1 (meThreadPred v) f2
            _ -> False
  where
    unpackLinear :: ThreadIdxForm -> Maybe (Int64, Int64, ThreadIdxForm)
    unpackLinear = \case
      TIFLinear a b f | a > 0 -> Just (a, b, f)
      f | isThreadOwnedForm f -> Just (1, 0, f)
      _ -> Nothing

    constMatchesThread0 ::
      SyncOptHints -> PtrBase -> ThreadPred -> Int64 -> Int -> ThreadPred -> ThreadIdxForm -> Int -> Bool
    constMatchesThread0 h base pConst b0 wConst pLin fLin wLin =
      case unpackLinear fLin of
        Just (a, b1, f)
          | a > 0,
            let bMin = min b0 b1
                r0 = b0 - bMin
                r1 = b1 - bMin,
            r0 + fromIntegral wConst <= a,
            r1 + fromIntegral wLin <= a ->
              let isSmem = case base of PBShared {} -> True; _ -> False
                  bothBlock0 = (pConst == TPBlock0Only || pConst == TPSingleThread) && (pLin == TPBlock0Only || pLin == TPSingleThread)
                  singleBlock = sohKnownGridDimX h == Just 1
               in case f of
                    TIFGlobalTid -> pConst == TPSingleThread
                    TIFGridStrided -> pConst == TPSingleThread
                    TIFThreadIdxX -> (pConst == TPBlockLead || pConst == TPSingleThread) && (isSmem || bothBlock0 || singleBlock)
                    TIFBlockStrided -> (pConst == TPBlockLead || pConst == TPSingleThread) && (isSmem || bothBlock0 || singleBlock)
                    _ -> False
        _ -> False

formsSameThread :: SyncOptHints -> PtrBase -> ThreadPred -> ThreadIdxForm -> ThreadPred -> ThreadIdxForm -> Bool
formsSameThread hints base p1 f1 p2 f2 =
  let isSmem = case base of PBShared {} -> True; _ -> False
      bothBlock0 = (p1 == TPBlock0Only || p1 == TPSingleThread) && (p2 == TPBlock0Only || p2 == TPSingleThread)
      singleBlock = sohKnownGridDimX hints == Just 1
      isGridForm = \case
        TIFGlobalTid -> True
        TIFGridStrided -> True
        _ -> False
      isBlockForm = \case
        TIFThreadIdxX -> True
        TIFBlockStrided -> True
        _ -> False
      bothBlockLead = (p1 == TPBlockLead || p1 == TPSingleThread) && (p2 == TPBlockLead || p2 == TPSingleThread)
   in case (f1, f2) of
        _ | isGridForm f1 && isGridForm f2 -> True
        _ | isBlockForm f1 && isBlockForm f2 && (isSmem || bothBlock0 || singleBlock) -> True
        _ | isGridForm f1 && isBlockForm f2 && (bothBlock0 || singleBlock) -> True
        _ | isBlockForm f1 && isGridForm f2 && (bothBlock0 || singleBlock) -> True
        (TIFCPUChunked n1, TIFCPUChunked n2) -> n1 == n2
        (TIFBlockIdxX, TIFBlockIdxX) -> bothBlockLead || sohKnownBlockDimX hints == Just 1
        _ -> False

--------------------------------------------------------------------------------
-- AST Free-Var, Def-Var, Ref-Access, & Sync Inspection Helpers
--------------------------------------------------------------------------------

blockFreeVars :: Block m e -> Set.Set VarKey
blockFreeVars = foldr step Set.empty
  where
    step it acc = Set.union (itemFreeVars it) (Set.difference acc (itemDefinedVars it))

itemDefinedVars :: ScopeItem m e -> Set.Set VarKey
itemDefinedVars = \case
  ItemStm stm -> case stm of
    StmLetM vid _ _ -> Set.singleton (vidKey vid)
    StmEffectVal vid _ _ _ -> Set.singleton (vidKey vid)
    StmReadRef vid _ -> Set.singleton (vidKey vid)
    StmCUDAAsk ti ->
      Set.fromList
        [ vidKey (_cudaThreadInfoBlockIdxX ti),
          vidKey (_cudaThreadInfoBlockIdxY ti),
          vidKey (_cudaThreadInfoBlockIdxZ ti),
          vidKey (_cudaThreadInfoBlockDimX ti),
          vidKey (_cudaThreadInfoBlockDimY ti),
          vidKey (_cudaThreadInfoBlockDimZ ti),
          vidKey (_cudaThreadInfoThreadIdxX ti),
          vidKey (_cudaThreadInfoThreadIdxY ti),
          vidKey (_cudaThreadInfoThreadIdxZ ti),
          vidKey (_cudaThreadInfoGridDimX ti),
          vidKey (_cudaThreadInfoGridDimY ti),
          vidKey (_cudaThreadInfoGridDimZ ti)
        ]
    StmFixCall vids _ _ -> hargVarKeys vids
    _ -> Set.empty
  _ -> Set.empty

hargVarKeys :: HArgs (VarId e) ts -> Set.Set VarKey
hargVarKeys HNil = Set.empty
hargVarKeys (HCons v vs) = Set.insert (vidKey v) (hargVarKeys vs)

itemFreeVars :: ScopeItem m e -> Set.Set VarKey
itemFreeVars = \case
  ItemStm stm -> case stm of
    StmLetM _ _ rhs -> emFreeVars (expMeta rhs)
    StmEffectVal _ _ args _ -> hargsFreeVars args
    StmEffectUnit _ args _ -> hargsFreeVars args
    StmNewRef _ mb -> maybe Set.empty (emFreeVars . expMeta) mb
    StmReadRef _ _ -> Set.empty
    StmWriteRef _ v -> emFreeVars (expMeta v)
    StmIf c t f -> Set.unions [emFreeVars (expMeta c), blockFreeVars t, blockFreeVars f]
    StmWhile c _ b -> Set.union (emFreeVars (expMeta c)) (blockFreeVars b)
    StmRange _ lo hi iv b ->
      Set.unions [emFreeVars (expMeta lo), emFreeVars (expMeta hi), Set.delete (vidKey iv) (blockFreeVars b)]
    StmSwitch tag cs defB ->
      Set.unions (emFreeVars (expMeta tag) : blockFreeVars defB : [blockFreeVars b | (_, b) <- cs])
    StmComputedGoto initE arms ->
      Set.unions (emFreeVars (expMeta initE) : map treeFreeVars arms)
    StmCUDAAsk {} -> Set.empty
    StmSync {} -> Set.empty
    StmFixCall _ _ args -> hargsFreeVars args
  ItemWithRefPtr _ vid b -> Set.delete (vidKey vid) (blockFreeVars b)
  ItemWithString _ vid b -> Set.delete (vidKey vid) (blockFreeVars b)
  ItemWithSharedArray _ vid b -> Set.delete (vidKey vid) (blockFreeVars b)
  ItemWithStackBytes _ vid b -> Set.delete (vidKey vid) (blockFreeVars b)
  ItemOptimalGang _ b2 b4 b8 b16 b32 ->
    Set.unions (map blockFreeVars [b2, b4, b8, b16, b32])
  where
    treeFreeVars :: ProgTree m e (CSEExp e Int64) -> Set.Set VarKey
    treeFreeVars = \case
      ProgLinear b ret ->
        -- Conservative union (over-approximating ret FVs)
        Set.union (blockFreeVars b) (emFreeVars (expMeta ret))
      ProgOptimalGang _ b2 b4 b8 b16 b32 ->
        Set.unions (map treeFreeVars [b2, b4, b8, b16, b32])

-- | @(refsRead, refsWritten)@ touched by an item.
itemRefAccesses :: ScopeItem m e -> (Set.Set RefKey, Set.Set RefKey)
itemRefAccesses = \case
  ItemStm stm -> case stm of
    StmNewRef r _ -> (Set.empty, Set.singleton (cseRefKey r))
    StmReadRef _ r -> (Set.singleton (cseRefKey r), Set.empty)
    StmWriteRef r _ -> (Set.empty, Set.singleton (cseRefKey r))
    StmIf _ t f -> unionPairs (blockRefAccesses t) (blockRefAccesses f)
    StmWhile _ r b -> unionPairs (Set.singleton (cseRefKey r), Set.singleton (cseRefKey r)) (blockRefAccesses b)
    StmRange _ _ _ _ b -> blockRefAccesses b
    StmSwitch _ cs defB ->
      foldl' (\acc (_, b) -> unionPairs acc (blockRefAccesses b)) (blockRefAccesses defB) cs
    _ -> (Set.empty, Set.empty)
  ItemWithRefPtr r _ b ->
    unionPairs (Set.singleton (cseRefKey r), Set.singleton (cseRefKey r)) (blockRefAccesses b)
  ItemWithString _ _ b -> blockRefAccesses b
  ItemWithSharedArray _ _ b -> blockRefAccesses b
  ItemWithStackBytes _ _ b -> blockRefAccesses b
  ItemOptimalGang _ b2 b4 b8 b16 b32 ->
    foldl' (\acc b -> unionPairs acc (blockRefAccesses b)) (Set.empty, Set.empty) [b2, b4, b8, b16, b32]
  where
    unionPairs (r1, w1) (r2, w2) = (Set.union r1 r2, Set.union w1 w2)
    blockRefAccesses = foldl' (\acc it -> unionPairs acc (itemRefAccesses it)) (Set.empty, Set.empty)

blockHasSync :: Block m e -> Bool
blockHasSync = any itemHasSync

itemHasSync :: ScopeItem m e -> Bool
itemHasSync = \case
  ItemStm stm -> case stm of
    StmSync {} -> True
    StmIf _ t f -> blockHasSync t || blockHasSync f
    StmWhile _ _ b -> blockHasSync b
    StmRange _ _ _ _ b -> blockHasSync b
    StmSwitch _ cs defB -> blockHasSync defB || any (blockHasSync . snd) cs
    StmComputedGoto {} -> True
    StmFixCall {} -> True
    _ -> False
  ItemWithRefPtr _ _ b -> blockHasSync b
  ItemWithString _ _ b -> blockHasSync b
  ItemWithSharedArray _ _ b -> blockHasSync b
  ItemWithStackBytes _ _ b -> blockHasSync b
  ItemOptimalGang _ b2 b4 b8 b16 b32 -> any blockHasSync [b2, b4, b8, b16, b32]

blockHasBlockOrGridSync :: Block m e -> Bool
blockHasBlockOrGridSync = any itemHasBlockOrGridSync

itemHasBlockOrGridSync :: ScopeItem m e -> Bool
itemHasBlockOrGridSync = \case
  ItemStm stm -> case stm of
    StmSync SyncBlock -> True
    StmSync SyncGrid -> True
    StmIf _ t f -> blockHasBlockOrGridSync t || blockHasBlockOrGridSync f
    StmWhile _ _ b -> blockHasBlockOrGridSync b
    StmRange _ _ _ _ b -> blockHasBlockOrGridSync b
    StmSwitch _ cs defB -> blockHasBlockOrGridSync defB || any (blockHasBlockOrGridSync . snd) cs
    StmComputedGoto {} -> True
    StmFixCall {} -> True
    _ -> False
  ItemWithRefPtr _ _ b -> blockHasBlockOrGridSync b
  ItemWithString _ _ b -> blockHasBlockOrGridSync b
  ItemWithSharedArray _ _ b -> blockHasBlockOrGridSync b
  ItemWithStackBytes _ _ b -> blockHasBlockOrGridSync b
  ItemOptimalGang _ b2 b4 b8 b16 b32 -> any blockHasBlockOrGridSync [b2, b4, b8, b16, b32]

--------------------------------------------------------------------------------
-- Phase B1: Shared-Memory Scope Widening / Arena Coloring
--------------------------------------------------------------------------------

blockSmemPeak :: Block m e -> Int
blockSmemPeak = foldl' (\acc it -> max acc (itemSmemPeak it)) 0

itemSmemPeak :: ScopeItem m e -> Int
itemSmemPeak = \case
  ItemStm stm -> case stm of
    StmIf _ t f -> max (blockSmemPeak t) (blockSmemPeak f)
    StmWhile _ _ b -> blockSmemPeak b
    StmRange _ _ _ _ b -> blockSmemPeak b
    StmSwitch _ cs defB -> foldl' (\acc (_, b) -> max acc (blockSmemPeak b)) (blockSmemPeak defB) cs
    _ -> 0
  ItemWithSharedArray (pn :: Proxy n) (_ :: VarId e (Ptr a)) b ->
    sharedArrayBytes pn (Proxy @a) + blockSmemPeak b
  ItemWithRefPtr _ _ b -> blockSmemPeak b
  ItemWithString _ _ b -> blockSmemPeak b
  ItemWithStackBytes _ _ b -> blockSmemPeak b
  ItemOptimalGang _ b2 b4 b8 b16 b32 -> maximum (map blockSmemPeak [b2, b4, b8, b16, b32])

-- | Widen consecutive sibling 'ItemWithSharedArray' scopes within a straight-line
-- 'Block' when their combined peak fits inside 'sohSmemBudget', assigning them
-- disjoint arena byte intervals and flattening their bodies into a single scope
-- so subsequent phases can eliminate release barriers and coalesce reductions.
widenSharedArraysBlock :: forall m e. SyncOptHints -> Int -> Block m e -> Block m e
widenSharedArraysBlock hints curOff blk = Seq.fromList (goList (toList blk))
  where
    budget = sohSmemBudget hints

    goList :: [ScopeItem m e] -> [ScopeItem m e]
    goList [] = []
    goList (ItemWithSharedArray (pn1 :: Proxy n1) (vid1 :: VarId e (Ptr a1)) inner1 : rest) =
      let b1 = sharedArrayBytes pn1 (Proxy @a1)
          (wrapped, remaining) =
            mergeSharedChain
              [ItemWithSharedArray pn1 vid1]
              inner1
              b1
              (blockSmemPeak inner1)
              rest
       in wrapped : goList remaining
    goList (it : rest) = widenChild it : goList rest

    mergeSharedChain ::
      [Block m e -> ScopeItem m e] ->
      Block m e ->
      Int ->
      Int ->
      [ScopeItem m e] ->
      (ScopeItem m e, [ScopeItem m e])
    mergeSharedChain wrappers accBody usedBytes maxPeak rest =
      case splitToNextShared rest of
        Just (mid, ItemWithSharedArray (pn2 :: Proxy n2) (vid2 :: VarId e (Ptr a2)) inner2, after)
          | let b2 = sharedArrayBytes pn2 (Proxy @a2)
                midPeak = blockSmemPeak (Seq.fromList mid)
                in2Peak = blockSmemPeak inner2
                newMaxPeak = max (max maxPeak midPeak) in2Peak
                totalPeak = curOff + usedBytes + b2 + newMaxPeak,
            totalPeak <= budget,
            not (Set.member (vidKey vid2) (blockFreeVars accBody)),
            not (Set.member (vidKey vid2) (blockFreeVars (Seq.fromList mid))) ->
              mergeSharedChain
                (wrappers ++ [ItemWithSharedArray pn2 vid2])
                (accBody <> Seq.fromList mid <> inner2)
                (usedBytes + b2)
                newMaxPeak
                after
        _ ->
          let innerOpt = widenSharedArraysBlock hints (curOff + usedBytes) accBody
              wrapped = applySharedWrappers wrappers innerOpt
           in (wrapped, rest)

    -- Find the next sibling 'ItemWithSharedArray' separated only by safe
    -- non-barrier, non-control-fence items.
    splitToNextShared :: [ScopeItem m e] -> Maybe ([ScopeItem m e], ScopeItem m e, [ScopeItem m e])
    splitToNextShared = goSplit []
      where
        goSplit _ [] = Nothing
        goSplit acc (it@ItemWithSharedArray {} : xs) = Just (reverse acc, it, xs)
        goSplit acc (it : xs)
          | canCrossForSmemWidening it = goSplit (it : acc) xs
          | otherwise = Nothing

    canCrossForSmemWidening :: ScopeItem m e -> Bool
    canCrossForSmemWidening = \case
      ItemStm stm -> case stm of
        StmSync SyncBlock -> False
        StmSync SyncGrid -> False
        StmSync SyncBlockSmem -> True
        StmSync SyncWarp -> True
        StmWhile {} -> False
        StmComputedGoto {} -> False
        StmFixCall {} -> False
        StmEffectVal _ EffOpaque _ _ -> False
        StmEffectUnit EffOpaque _ _ -> False
        StmIf _ t f -> not (blockHasBlockOrGridSync t || blockHasBlockOrGridSync f)
        StmRange _ _ _ _ b -> not (blockHasBlockOrGridSync b)
        StmSwitch _ cs defB -> not (blockHasBlockOrGridSync defB || any (blockHasBlockOrGridSync . snd) cs)
        _ -> True
      ItemWithRefPtr {} -> False
      ItemWithString {} -> False
      ItemWithStackBytes _ _ b -> not (blockHasBlockOrGridSync b)
      ItemOptimalGang {} -> False
      ItemWithSharedArray {} -> False

    widenChild :: ScopeItem m e -> ScopeItem m e
    widenChild = \case
      ItemStm stm -> ItemStm $ case stm of
        StmIf c t f -> StmIf c (widenSharedArraysBlock hints curOff t) (widenSharedArraysBlock hints curOff f)
        StmWhile c r b -> StmWhile c r (widenSharedArraysBlock hints curOff b)
        StmRange h lo hi iv b -> StmRange h lo hi iv (widenSharedArraysBlock hints curOff b)
        StmSwitch tag cs defB ->
          StmSwitch tag [(k, widenSharedArraysBlock hints curOff b) | (k, b) <- cs] (widenSharedArraysBlock hints curOff defB)
        StmComputedGoto initE arms -> StmComputedGoto initE (map widenTree arms)
        other -> other
      ItemWithRefPtr r vid b -> ItemWithRefPtr r vid (widenSharedArraysBlock hints curOff b)
      ItemWithString s vid b -> ItemWithString s vid (widenSharedArraysBlock hints curOff b)
      ItemWithStackBytes nb vid b -> ItemWithStackBytes nb vid (widenSharedArraysBlock hints curOff b)
      ItemOptimalGang tr b2 b4 b8 b16 b32 ->
        ItemOptimalGang
          tr
          (widenSharedArraysBlock hints curOff b2)
          (widenSharedArraysBlock hints curOff b4)
          (widenSharedArraysBlock hints curOff b8)
          (widenSharedArraysBlock hints curOff b16)
          (widenSharedArraysBlock hints curOff b32)
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
        ItemWithSharedArray pn vid (widenSharedArraysBlock hints (curOff + sharedArrayBytes pn (Proxy @a)) b)

    widenTree :: ProgTree m e r -> ProgTree m e r
    widenTree = \case
      ProgLinear b r -> ProgLinear (widenSharedArraysBlock hints curOff b) r
      ProgOptimalGang tr b2 b4 b8 b16 b32 ->
        ProgOptimalGang tr (widenTree b2) (widenTree b4) (widenTree b8) (widenTree b16) (widenTree b32)


applySharedWrappers :: [Block m e -> ScopeItem m e] -> Block m e -> ScopeItem m e
applySharedWrappers [] _ = error "Janus.CSE.SyncOpt: empty shared wrapper list"
applySharedWrappers [w] body = w body
applySharedWrappers (w : ws) body = w (Seq.singleton (applySharedWrappers ws body))

--------------------------------------------------------------------------------
-- Phase B2: Thread-Guarded & Cross-Barrier Scalar Load Sinking
--------------------------------------------------------------------------------

sinkLoadsFixpoint :: forall m e. SyncOptHints -> Bool -> Block m e -> Block m e
sinkLoadsFixpoint hints isRoot = go (0 :: Int)
  where
    go 4 blk = blk
    go n blk =
      let env0 = initAnaEnv hints blk
          extWrites = if isRoot then [] else [opaqueEvent]
          (changed, blk') = sinkLoadsBlock env0 extWrites blk
       in if changed then go (n + 1) blk' else blk'

collectBlockWrites :: AnaEnv -> Block m e -> [MemEvent]
collectBlockWrites env0 blk = snd (foldl' step (env0, []) blk)
  where
    step (env, acc) item =
      let (env', evs) = collectItemEvents env item
       in (env', filter (isWriteKind . meKind) evs ++ acc)

collectItemEvents :: AnaEnv -> ScopeItem m e -> (AnaEnv, [MemEvent])
collectItemEvents env = \case
  ItemStm stm -> case stm of
    StmLetM vid _ rhs -> (bindPureVar env vid rhs, [])
    StmEffectVal vid eff args _ ->
      (bindEffectVal env vid eff args, effectEvents env eff args)
    StmEffectUnit eff args _ ->
      (env, effectEvents env eff args)
    StmNewRef {} -> (env, [])
    StmReadRef vid ref
      | isPtrTypeRep (vidTypeRep vid) ->
          let pv = Map.findWithDefault unknownPtrSet (cseRefKey ref) (aeRefPtrs env)
           in (env {aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)}, [])
      | otherwise -> (env, [])
    StmWriteRef {} -> (env, [])
    StmIf cond t f ->
      let envT = refineByCond env True cond
          envF = refineByCond env False cond
       in (env, collectBlockAllEvents envT t ++ collectBlockAllEvents envF f)
    StmWhile _ _ b -> (env, collectBlockAllEvents env b)
    StmRange _ lo hi iv b ->
      let envB = bindRangeVar env lo hi iv
       in (env, collectBlockAllEvents envB b)
    StmSwitch _ cs defB ->
      (env, collectBlockAllEvents env defB ++ concatMap (collectBlockAllEvents env . snd) cs)
    StmComputedGoto {} -> (env, [opaqueEvent])
    StmCUDAAsk {} -> (env, [])
    StmSync {} -> (env, [])
    StmFixCall _ mfd callArgs -> (env, fixCallEvents env mfd callArgs)
  ItemWithRefPtr _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
     in (env, collectBlockAllEvents envIn b)
  ItemWithString _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
     in (env, collectBlockAllEvents envIn b)
  ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
    let off0 = aeSmemOff env
        sz = sharedArrayBytes pn (Proxy @a)
        envIn =
          env
            { aeSmemOff = off0 + sz,
              aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
            }
     in (env, collectBlockAllEvents envIn b)
  ItemWithStackBytes _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
     in (env, collectBlockAllEvents envIn b)
  ItemOptimalGang _ b2 b4 b8 b16 b32 ->
    (env, concatMap (collectBlockAllEvents env) [b2, b4, b8, b16, b32])

collectBlockAllEvents :: AnaEnv -> Block m e -> [MemEvent]
collectBlockAllEvents env0 blk = snd (foldl' step (env0, []) blk)
  where
    step (env, acc) item =
      let (env', evs) = collectItemEvents env item
       in (env', evs ++ acc)

-- | Sink pure scalar/vector loads into thread-guarded branches (Rule 1) or
-- across barriers when race-free (Rule 2).
sinkLoadsBlock :: forall m e. AnaEnv -> [MemEvent] -> Block m e -> (Bool, Block m e)
sinkLoadsBlock env0 extAfterWrites blk0 =
  let (ch1, items1) = sinkSeq env0 (toList blk0)
      (ch2, items2) = sinkChildren env0 items1
   in (ch1 || ch2, Seq.fromList items2)
  where
    hints = aeHints env0


    readsAliasAnyWrite :: [MemEvent] -> [MemEvent] -> Bool
    readsAliasAnyWrite readEvs writeEvs =
      any (\r -> any (\w -> eventsMayOverlap hints r w) writeEvs) readEvs

    -- Collect writes in items up to the first top-level barrier >= minScope (or end).
    -- Returns (writesBeforeStop, hitBarrier).
    writesUntilBarrier :: AnaEnv -> SyncKind -> [ScopeItem m e] -> ([MemEvent], Bool)
    writesUntilBarrier _ _ [] = ([], False)
    writesUntilBarrier env minSc (it : rest) = case it of
      ItemStm (StmSync sk)
        | effectiveSyncKind sk >= minSc -> ([], True)
        | otherwise -> writesUntilBarrier env minSc rest
      _ ->
        let (env', evs) = collectItemEvents env it
            ws = filter (isWriteKind . meKind) evs
            (wsRest, hit) = writesUntilBarrier env' minSc rest
         in (ws ++ wsRest, hit)

    sinkSeq :: AnaEnv -> [ScopeItem m e] -> (Bool, [ScopeItem m e])
    sinkSeq _ [] = (False, [])
    sinkSeq env (it : rest) =
      let envAfterIt = fst (collectItemEvents env it)
       in case it of
            ItemStm (StmEffectVal vid eff@(EffMem ops) args _)
              | not (null ops),
                all (\op -> amoKind op == MARead) ops,
                not (hargsHasTrapOrFix args) ->
                  let readEvs = effectEvents env eff args
                      vk = vidKey vid
                   in case trySinkLoad env vk readEvs it rest of
                        Just newRest ->
                          let (_, rest') = sinkSeq env newRest
                           in (True, rest')
                        Nothing ->
                          let (ch, rest') = sinkSeq envAfterIt rest
                           in (ch, it : rest')
            _ ->
              let (ch, rest') = sinkSeq envAfterIt rest
               in (ch, it : rest')

    trySinkLoad :: AnaEnv -> VarKey -> [MemEvent] -> ScopeItem m e -> [ScopeItem m e] -> Maybe [ScopeItem m e]
    trySinkLoad env vk readEvs loadItem = go env []
      where
        go _ _ [] = Nothing
        go curEnv revMid (nxt : after) =
          let midOut = reverse revMid
           in case nxt of
                -- Rule 2: Sink across a barrier if no aliasing write before next >= barrier (or extAfterWrites)
                ItemStm (StmSync sk) ->
                  let (wsAfter, hitBarrier) = writesUntilBarrier curEnv (effectiveSyncKind sk) after
                      safeAfter =
                        not (readsAliasAnyWrite readEvs wsAfter)
                          && (hitBarrier || not (readsAliasAnyWrite readEvs extAfterWrites))
                   in if safeAfter
                        then Just (midOut ++ [nxt, loadItem] ++ after)
                        else Nothing
                -- Rule 1a: Sink into StmIf branch when vk is free only in that branch
                ItemStm (StmIf cond tBlk fBlk)
                  | not (Set.member vk (emFreeVars (expMeta cond))),
                    not (Set.member vk (blockFreeVars (Seq.fromList after))) ->
                      let inT = Set.member vk (blockFreeVars tBlk)
                          inF = Set.member vk (blockFreeVars fBlk)
                       in if inT && not inF
                            then Just (midOut ++ [ItemStm (StmIf cond (loadItem Seq.<| tBlk) fBlk)] ++ after)
                            else
                              if inF && not inT
                                then Just (midOut ++ [ItemStm (StmIf cond tBlk (loadItem Seq.<| fBlk))] ++ after)
                                else continueScan curEnv revMid nxt after
                -- Rule 1b: Sink into a single-thread StmIf inside StmRange when loop body has no aliasing write
                ItemStm (StmRange h lo hi iv bodyBlk)
                  | not (Set.member vk (emFreeVars (expMeta lo))),
                    not (Set.member vk (emFreeVars (expMeta hi))),
                    not (Set.member vk (blockFreeVars (Seq.fromList after))),
                    let envB = bindRangeVar curEnv lo hi iv
                        bodyWs = collectBlockWrites envB bodyBlk,
                    not (readsAliasAnyWrite readEvs bodyWs),
                    Just bodyBlk' <- sinkIntoSingleThreadIf envB vk loadItem bodyBlk ->
                      Just (midOut ++ [ItemStm (StmRange h lo hi iv bodyBlk')] ++ after)
                _ -> continueScan curEnv revMid nxt after

        continueScan curEnv revMid nxt after
          | Set.member vk (itemFreeVars nxt) = Nothing
          | itemHasSync nxt = Nothing
          | isOpaqueOrControl nxt = Nothing
          | otherwise =
              let (curEnv', evs) = collectItemEvents curEnv nxt
                  ws = filter (isWriteKind . meKind) evs
               in if readsAliasAnyWrite readEvs ws
                    then Nothing
                    else go curEnv' (nxt : revMid) after

    isOpaqueOrControl :: ScopeItem m e -> Bool
    isOpaqueOrControl = \case
      ItemStm (StmEffectVal _ EffOpaque _ _) -> True
      ItemStm (StmEffectUnit EffOpaque _ _) -> True
      ItemStm (StmFixCall _ mfd _) -> isOpaqueFixCall env0 mfd
      ItemStm (StmComputedGoto {}) -> True
      _ -> False

    -- Sink loadItem into a unique top-level @if (guard) { innerT }@ inside a loop
    -- body whose guard refines ThreadPred to TPSingleThread and with no barrier before it.
    sinkIntoSingleThreadIf :: AnaEnv -> VarKey -> ScopeItem m e -> Block m e -> Maybe (Block m e)
    sinkIntoSingleThreadIf envB vk loadItem blk = goB envB [] (toList blk)
      where
        goB _ _ [] = Nothing
        goB curEnv revPre (it : rest) = case it of
          ItemStm (StmIf guard innerT innerF)
            | Seq.null innerF,
              not (Set.member vk (emFreeVars (expMeta guard))),
              not (Set.member vk (blockFreeVars (Seq.fromList rest))),
              aePred (refineByCond curEnv True guard) == TPSingleThread,
              Set.member vk (blockFreeVars innerT) ->
                Just (Seq.fromList (reverse revPre ++ [ItemStm (StmIf guard (loadItem Seq.<| innerT) innerF)] ++ rest))
          _
            | itemHasSync it || Set.member vk (itemFreeVars it) -> Nothing
            | otherwise ->
                let (curEnv', _) = collectItemEvents curEnv it
                 in goB curEnv' (it : revPre) rest

    sinkChildren :: AnaEnv -> [ScopeItem m e] -> (Bool, [ScopeItem m e])
    sinkChildren _ [] = (False, [])
    sinkChildren env (it : rest) =
      let (envNext, _) = collectItemEvents env it
          -- Writes after 'it' in this block up to the next SyncGrid (plus extAfterWrites if no barrier)
          (wsFollow, hitGrid) = writesUntilBarrier envNext SyncGrid rest
          afterWs = wsFollow ++ if hitGrid then [] else extAfterWrites
          (chIt, it') = case it of
            ItemStm stm -> case stm of
              StmIf c t f ->
                let (ct, t') = sinkLoadsBlock (refineByCond env True c) afterWs t
                    (cf, f') = sinkLoadsBlock (refineByCond env False c) afterWs f
                 in (ct || cf, ItemStm (StmIf c t' f'))
              StmWhile c r b ->
                let loopWs = collectBlockWrites env b ++ afterWs
                    (cb, b') = sinkLoadsBlock env loopWs b
                 in (cb, ItemStm (StmWhile c r b'))
              StmRange h lo hi iv b ->
                let envB = bindRangeVar env lo hi iv
                    loopWs = collectBlockWrites envB b ++ afterWs
                    (cb, b') = sinkLoadsBlock envB loopWs b
                 in (cb, ItemStm (StmRange h lo hi iv b'))
              StmSwitch tag cs defB ->
                let (cd, defB') = sinkLoadsBlock env afterWs defB
                    csRes = [(k, sinkLoadsBlock env afterWs b) | (k, b) <- cs]
                    cc = any (fst . snd) csRes
                 in (cd || cc, ItemStm (StmSwitch tag [(k, b') | (k, (_, b')) <- csRes] defB'))
              _ -> (False, it)
            ItemWithRefPtr r vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                  (cb, b') = sinkLoadsBlock envIn afterWs b
               in (cb, ItemWithRefPtr r vid b')
            ItemWithString s vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                  (cb, b') = sinkLoadsBlock envIn afterWs b
               in (cb, ItemWithString s vid b')
            ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
              let off0 = aeSmemOff env
                  sz = sharedArrayBytes pn (Proxy @a)
                  envIn =
                    env
                      { aeSmemOff = off0 + sz,
                        aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                      }
                  (cb, b') = sinkLoadsBlock envIn afterWs b
               in (cb, ItemWithSharedArray pn vid b')
            ItemWithStackBytes nb vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                  (cb, b') = sinkLoadsBlock envIn afterWs b
               in (cb, ItemWithStackBytes nb vid b')
            ItemOptimalGang tr b2 b4 b8 b16 b32 ->
              let (c2, b2') = sinkLoadsBlock env afterWs b2
                  (c4, b4') = sinkLoadsBlock env afterWs b4
                  (c8, b8') = sinkLoadsBlock env afterWs b8
                  (c16, b16') = sinkLoadsBlock env afterWs b16
                  (c32, b32') = sinkLoadsBlock env afterWs b32
               in (c2 || c4 || c8 || c16 || c32, ItemOptimalGang tr b2' b4' b8' b16' b32')
          (chRest, rest') = sinkChildren envNext rest
       in (chIt || chRest, it' : rest')


--------------------------------------------------------------------------------
-- Phase B3: Hierarchical ASAP Barrier-Coalescing Scheduler
--------------------------------------------------------------------------------

scopeWeight :: SyncKind -> Int
scopeWeight SyncWarp = 1
scopeWeight SyncBlockSmem = 10
scopeWeight SyncBlock = 10
scopeWeight SyncGrid = 1000

coalesceBarriersBlock :: forall m e. SyncOptHints -> Bool -> Block m e -> Block m e
coalesceBarriersBlock hints isRoot blk0 =
  let env0 = initAnaEnv hints blk0
      extEvs = if isRoot then [] else [opaqueEvent]
   in coalesceInBlock env0 extEvs extEvs blk0

coalesceInBlock :: forall m e. AnaEnv -> [MemEvent] -> [MemEvent] -> Block m e -> Block m e
coalesceInBlock env0 extBefore extAfter blk0 =
  let -- Step 1: recursively coalesce inside compound children first
      itemsRec = mapRecurse env0 (toList blk0)
      -- Step 2: partition into straight-line segments split at control/opaque fences
      -- Track prefix/suffix memory events so boundary sentinels are 100% sound.
      itemsRes = processSegments env0 extBefore itemsRec
   in Seq.fromList itemsRes
  where
    hints = aeHints env0

    isSegFence :: ScopeItem m e -> Bool
    isSegFence = \case
      ItemStm stm -> case stm of
        StmSync {} -> False
        StmEffectVal _ EffOpaque _ _ -> True
        StmEffectUnit EffOpaque _ _ -> True
        StmWhile {} -> True
        StmComputedGoto {} -> True
        StmFixCall _ mfd _ -> isOpaqueFixCall env0 mfd
        StmIf _ t f -> blockHasSync t || blockHasSync f
        StmRange _ _ _ _ b -> blockHasSync b
        StmSwitch _ cs defB -> blockHasSync defB || any (blockHasSync . snd) cs
        _ -> False
      ItemWithRefPtr {} -> True
      ItemWithString {} -> True
      ItemOptimalGang {} -> True
      ItemWithSharedArray _ _ b -> blockHasSync b
      ItemWithStackBytes _ _ b -> blockHasSync b

    mapRecurse :: AnaEnv -> [ScopeItem m e] -> [ScopeItem m e]
    mapRecurse _ [] = []
    mapRecurse env (it : rest)
      | not (itemHasSync it) = it : mapRecurse (fst (collectItemEvents env it)) rest
      | otherwise =
      let (envNext, _) = collectItemEvents env it
          afterEvs = collectBlockAllEvents envNext (Seq.fromList rest) ++ extAfter
          it' = case it of
            ItemStm stm -> ItemStm $ case stm of
              StmIf c t f ->
                StmIf
                  c
                  (coalesceInBlock (refineByCond env True c) extBefore afterEvs t)
                  (coalesceInBlock (refineByCond env False c) extBefore afterEvs f)
              StmWhile c r b ->
                let loopEvs = collectBlockAllEvents env b
                 in StmWhile c r (coalesceInBlock env (extBefore ++ loopEvs) (loopEvs ++ afterEvs) b)
              StmRange h lo hi iv b ->
                let envB = bindRangeVar env lo hi iv
                    loopEvs = collectBlockAllEvents envB b
                 in StmRange h lo hi iv (coalesceInBlock envB (extBefore ++ loopEvs) (loopEvs ++ afterEvs) b)
              StmSwitch tag cs defB ->
                StmSwitch
                  tag
                  [(k, coalesceInBlock env extBefore afterEvs b) | (k, b) <- cs]
                  (coalesceInBlock env extBefore afterEvs defB)
              other -> other
            ItemWithRefPtr r vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
               in ItemWithRefPtr r vid (coalesceInBlock envIn extBefore afterEvs b)
            ItemWithString s vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
               in ItemWithString s vid (coalesceInBlock envIn extBefore afterEvs b)
            ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
              let off0 = aeSmemOff env
                  sz = sharedArrayBytes pn (Proxy @a)
                  envIn =
                    env
                      { aeSmemOff = off0 + sz,
                        aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                      }
               in ItemWithSharedArray pn vid (coalesceInBlock envIn extBefore afterEvs b)
            ItemWithStackBytes nb vid b ->
              let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
               in ItemWithStackBytes nb vid (coalesceInBlock envIn extBefore afterEvs b)
            ItemOptimalGang tr b2 b4 b8 b16 b32 ->
              ItemOptimalGang
                tr
                (coalesceInBlock env extBefore afterEvs b2)
                (coalesceInBlock env extBefore afterEvs b4)
                (coalesceInBlock env extBefore afterEvs b8)
                (coalesceInBlock env extBefore afterEvs b16)
                (coalesceInBlock env extBefore afterEvs b32)
       in it' : mapRecurse envNext rest

    processSegments :: AnaEnv -> [MemEvent] -> [ScopeItem m e] -> [ScopeItem m e]
    processSegments _ _ [] = []
    processSegments env befEvs xs =
      let (seg, rest) = break isSegFence xs
          (envAfterSeg, segEvs) = foldl' (\(eAcc, evAcc) it -> let (e', evs) = collectItemEvents eAcc it in (e', evs ++ evAcc)) (env, []) seg
          aftEvs = collectBlockAllEvents envAfterSeg (Seq.fromList rest) ++ extAfter
          seg' = coalesceSegment env befEvs aftEvs seg
       in case rest of
            [] -> seg'
            (fence : rest') ->
              let (envAfterFence, fenceEvs) = collectItemEvents envAfterSeg fence
               in seg' ++ (fence : processSegments envAfterFence (fenceEvs ++ segEvs ++ befEvs) rest')

    isTopSync :: ScopeItem m e -> Maybe SyncKind
    isTopSync (ItemStm (StmSync k)) = Just k
    isTopSync _ = Nothing

    coalesceSegment :: AnaEnv -> [MemEvent] -> [MemEvent] -> [ScopeItem m e] -> [ScopeItem m e]
    coalesceSegment env befEvs aftEvs seg =
      let -- Keep leading and trailing top-level barriers verbatim so cross-segment/back-edge
          -- barriers remain visible to Phase C & D.
          (leadSyncs, mid0) = span (\it -> case isTopSync it of Just _ -> True; Nothing -> False) seg
          (revTrailSyncs, revCore) = span (\it -> case isTopSync it of Just _ -> True; Nothing -> False) (reverse mid0)
          core = reverse revCore
          trailSyncs = reverse revTrailSyncs
          syncCount = length [() | ItemStm (StmSync _) <- core]
       in if syncCount < 2
            then seg
            else case findMkSync core of
              Nothing -> seg
              Just mkSync ->
                let resCore = scheduleCore env befEvs aftEvs mkSync core
                 in leadSyncs ++ resCore ++ trailSyncs

    findMkSync :: [ScopeItem m e] -> Maybe (SyncKind -> ScopeItem m e)
    findMkSync [] = Nothing
    findMkSync (ItemStm (StmSync _) : _) = Just (ItemStm . StmSync)
    findMkSync (_ : xs) = findMkSync xs

    scheduleCore ::
      AnaEnv ->
      [MemEvent] ->
      [MemEvent] ->
      (SyncKind -> ScopeItem m e) ->
      [ScopeItem m e] ->
      [ScopeItem m e]
    scheduleCore env befEvs aftEvs mkSync core =
      let -- Extract nodes and their cumulative barrier-sequence positions
          -- For each barrier between nodes, record its effectiveSyncKind.
          -- Tag each node with (idx, item, defs, fvs, refReads, refWrites, memEvs, syncPos).
          (_, revNodes, revSyncs) = foldl' extractNode (env, [], []) core
          nodes = reverse revNodes
          syncArr = reverse revSyncs -- [(afterNodeCount, SyncKind)]
          origCost = sum [scopeWeight sk | (_, sk) <- syncArr]

          maxSyncBetween :: Int -> Int -> Maybe SyncKind
          maxSyncBetween i j =
            let relevant = [effectiveSyncKind sk | (pos, sk) <- syncArr, pos > i && pos <= j]
             in case relevant of
                  [] -> Nothing
                  ms -> Just (maximum ms)

          -- Max original barrier before node j (from start of core)
          maxSyncBefore :: Int -> Maybe SyncKind
          maxSyncBefore j =
            let relevant = [effectiveSyncKind sk | (pos, sk) <- syncArr, pos <= j]
             in case relevant of
                  [] -> Nothing
                  ms -> Just (maximum ms)

          -- Max original barrier after node i (to end of core)
          maxSyncAfter :: Int -> Maybe SyncKind
          maxSyncAfter i =
            let relevant = [effectiveSyncKind sk | (pos, sk) <- syncArr, pos > i]
             in case relevant of
                  [] -> Nothing
                  ms -> Just (maximum ms)

          -- Compute hierarchical ASAP wave (gridWave, blockWave, warpWave) for each node [0..k-1]
          waves :: IntMap.IntMap (Int, Int, Int)
          waves = foldl' computeWave IntMap.empty nodes

          computeWave ::
            IntMap.IntMap (Int, Int, Int) ->
            (Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent]) ->
            IntMap.IntMap (Int, Int, Int)
          computeWave wMap (j, _itJ, _defsJ, fvsJ, rReadsJ, rWritesJ, evsJ) =
            let -- Boundary constraint from befEvs: if any event in befEvs conflicts with evsJ
                -- AND there was an original barrier before j in core, j cannot move before wave (1,0,0)/(0,1,0)
                w0 =
                  case maxSyncBefore j of
                    Nothing -> (0, 0, 0)
                    Just sBef ->
                      let reqs =
                            [ min r sBef
                              | u <- befEvs,
                                v <- evsJ,
                                Just r <- [hazardScope hints u v]
                            ]
                       in case reqs of
                            [] -> (0, 0, 0)
                            rs -> advanceWave (0, 0, 0) (maximum rs)
                -- Pairwise constraints from prior nodes i < j
                wFinal = foldl' stepPred w0 (take j nodes)
                stepPred curW (i, _itI, defsI, _fvsI, rReadsI, rWritesI, evsI) =
                  let wi = wMap IntMap.! i
                      hasSoft =
                        not (Set.disjoint defsI fvsJ)
                          || not (Set.disjoint rWritesI rReadsJ)
                          || not (Set.disjoint rWritesI rWritesJ)
                          || not (Set.disjoint rReadsI rWritesJ)
                          || any (\u -> any (\v -> eventsMayOverlap hints u v) evsJ) evsI
                      hardReqs =
                        case maxSyncBetween i j of
                          Nothing -> []
                          Just sMid ->
                            [ min r sMid
                              | u <- evsI,
                                v <- evsJ,
                                Just r <- [hazardScope hints u v]
                            ]
                      w1 = if hasSoft then max curW wi else curW
                   in case hardReqs of
                        [] -> w1
                        rs -> max w1 (advanceWave wi (maximum rs))
             in IntMap.insert j wFinal wMap

          -- Check boundary constraint to aftEvs: if node i conflicts with aftEvs AND had an original
          -- barrier after it in core, make sure a barrier of >= rEff still follows node i!
          maxNodeWave =
            if IntMap.null waves
              then (0, 0, 0)
              else maximum (IntMap.elems waves)

          endWave =
            foldl'
              ( \curW (i, _, _, _, _, _, evsI) ->
                  let wi = waves IntMap.! i
                   in case maxSyncAfter i of
                        Nothing -> curW
                        Just sAft ->
                          let reqs =
                                [ min r sAft
                                  | u <- evsI,
                                    v <- aftEvs,
                                    Just r <- [hazardScope hints u v]
                                ]
                           in case reqs of
                                [] -> curW
                                rs -> max curW (advanceWave wi (maximum rs))
              )
              maxNodeWave
              nodes

          -- Group sorted nodes by wave and emit minimal barriers between consecutive waves
          sortedNodes = sortBy (comparing (\(i, _, _, _, _, _, _) -> (waves IntMap.! i, i))) nodes
          (emittedCore, newCost) = emitWaves mkSync waves endWave sortedNodes
       in if newCost < origCost
            then emittedCore
            else core
      where
        extractNode (curEnv, ns, ss) it = case it of
          ItemStm (StmSync sk) -> (curEnv, ns, (length ns, sk) : ss)
          _ ->
            let (curEnv', evs) = collectItemEvents curEnv it
                (rR, rW) = itemRefAccesses it
                idx = length ns
                node = (idx, it, itemDefinedVars it, itemFreeVars it, rR, rW, evs)
             in (curEnv', node : ns, ss)

        advanceWave (g, b, w) = \case
          SyncGrid -> (g + 1, 0, 0)
          SyncBlock -> (g, b + 1, 0)
          SyncBlockSmem -> (g, b + 1, 0)
          SyncWarp -> (g, b, w + 1)

        emitWaves mkS wMap endW sorted =
          let (revItems, cost, lastW) = foldl' stepEmit ([], 0, (0, 0, 0)) sorted
              -- If endWave > lastW, emit the needed trailing barrier inside core
              (revItems', cost') =
                if endW > lastW
                  then
                    let sk = waveDiffSync lastW endW
                     in (mkS sk : revItems, cost + scopeWeight sk)
                  else (revItems, cost)
           in (reverse revItems', cost')
          where
            stepEmit (acc, c, prevW) (i, it, _, _, _, _, _) =
              let wi = wMap IntMap.! i
               in if wi > prevW
                    then
                      let sk = waveDiffSync prevW wi
                       in (it : mkS sk : acc, c + scopeWeight sk, wi)
                    else (it : acc, c, prevW)

        waveDiffSync (g1, b1, _) (g2, b2, _)
          | g2 > g1 = SyncGrid
          | b2 > b1 = SyncBlock
          | otherwise = SyncWarp

--------------------------------------------------------------------------------
-- Phase C: Global Inter-Barrier CFG Dependence Dataflow
--------------------------------------------------------------------------------

data BarrierInfo = BarrierInfo
  { biOrigScope :: !SyncKind,
    biLoopDepth :: !Int
  }
  deriving stock (Eq, Ord, Show)

data SyncClause = SyncClause
  { scScope :: !SyncKind,
    scCands :: !IntSet.IntSet
  }
  deriving stock (Eq, Ord, Show)

-- | A set of barrier IDs crossed on a path from an event, paired with the
-- maximum 'biOrigScope' among those barrier IDs (for sound antichain pruning).
data BarrierCut = BarrierCut
  { bcMaxScope :: !(Maybe SyncKind),
    bcIds :: !IntSet.IntSet
  }
  deriving stock (Eq, Ord, Show)

emptyCut :: BarrierCut
emptyCut = BarrierCut Nothing IntSet.empty

addBarrierToCut :: Int -> SyncKind -> BarrierCut -> BarrierCut
addBarrierToCut bid sk (BarrierCut mb s) =
  BarrierCut (Just (maybe sk (max sk) mb)) (IntSet.insert bid s)

-- | c1 subsumes c2 iff every barrier assignment satisfying c1 also satisfies c2
-- at every possible hazard level: i.e. c1.ids ⊆ c2.ids AND c1.maxScope >= c2.maxScope.
cutSubsumes :: BarrierCut -> BarrierCut -> Bool
cutSubsumes c1 c2 =
  bcMaxScope c1 >= bcMaxScope c2 && IntSet.isSubsetOf (bcIds c1) (bcIds c2)

-- | Antichain of 'BarrierCut's (capped at 16; overflow forces unit clauses).
type CutFamily = [BarrierCut]

-- | Compact event key for 'SyncState'.
data EventKey = EventKey
  { ekKind :: !MemAccessKind,
    ekBase :: !PtrBase,
    ekByteLo :: !(Maybe Int64),
    ekByteHi :: !(Maybe Int64),
    ekAccessBytes :: !Int,
    ekPred :: !ThreadPred,
    ekForm :: !ThreadIdxForm
  }
  deriving stock (Eq, Ord, Show)

eventToKey :: MemEvent -> EventKey
eventToKey ev =
  EventKey
    { ekKind = meKind ev,
      ekBase = meBase ev,
      ekByteLo = meByteLo ev,
      ekByteHi = meByteHi ev,
      ekAccessBytes = meAccessBytes ev,
      ekPred = meThreadPred ev,
      ekForm = meIdxForm ev
    }

keyToEvent :: EventKey -> MemEvent
keyToEvent k =
  MemEvent
    { meKind = ekKind k,
      meBase = ekBase k,
      meByteLo = ekByteLo k,
      meByteHi = ekByteHi k,
      meAccessBytes = ekAccessBytes k,
      meThreadPred = ekPred k,
      meIdxForm = ekForm k
    }

type SyncState = Map.Map EventKey CutFamily

data CFGRecord = CFGRecord
  { cfgNextBid :: !Int,
    cfgBarriers :: !(IntMap.IntMap BarrierInfo),
    cfgClauses :: ![SyncClause]
  }


solveAndRewriteSyncBlock :: forall m e. SyncOptHints -> Bool -> Block m e -> Block m e
solveAndRewriteSyncBlock hints isRoot blk0 =
  let env0 = initAnaEnv hints blk0
      -- Phase C: Number every StmSync and collect global CFG dependence clauses
      (_, rec1) =
        runState
          ( do
              stFinal <- analyzeBlock env0 0 initState blk0
              if not isRoot
                then recordEvent env0 opaqueEvent stFinal >> pure stFinal
                else pure stFinal
          )
          (CFGRecord 0 IntMap.empty [])
      -- Phase D: Solve weighted minimum-cost hitting set
      assignment = solveHittingSet hints isRoot (cfgBarriers rec1) (cfgClauses rec1)
      -- Rewrite AST with exact same deterministic barrier-ID traversal
      (blkOut, _) = runState (rewriteBlock assignment blk0) 0
   in blkOut
  where
    initState :: SyncState
    initState =
      if isRoot
        then Map.empty
        else Map.singleton (eventToKey opaqueEvent) [emptyCut]

    allocBarrier :: SyncKind -> Int -> State CFGRecord Int
    allocBarrier sk depth = do
      r <- get
      let bid = cfgNextBid r
          effSk = effectiveSyncKind sk
          info = BarrierInfo effSk depth
      put r {cfgNextBid = bid + 1, cfgBarriers = IntMap.insert bid info (cfgBarriers r)}
      pure bid

    emitClause :: SyncClause -> State CFGRecord ()
    emitClause cl = modify' (\r -> r {cfgClauses = cl : cfgClauses r})

    forceCutsToOrig :: [BarrierCut] -> State CFGRecord ()
    forceCutsToOrig cuts = do
      bs <- cfgBarriers <$> get
      let allIds = foldl' (\acc c -> IntSet.union acc (bcIds c)) IntSet.empty cuts
      mapM_
        ( \bid ->
            case IntMap.lookup bid bs of
              Just bi -> emitClause (SyncClause (biOrigScope bi) (IntSet.singleton bid))
              Nothing -> pure ()
        )
        (IntSet.toList allIds)

    insertCut :: BarrierCut -> CutFamily -> State CFGRecord CutFamily
    insertCut c fam
      | any (`cutSubsumes` c) fam = pure fam
      | otherwise =
          let fam' = c : filter (not . cutSubsumes c) fam
           in if length fam' <= 16
                then pure fam'
                else do
                  let (kept, dropped) = splitAt 16 fam'
                  forceCutsToOrig dropped
                  pure kept

    joinCutFamily :: CutFamily -> CutFamily -> State CFGRecord CutFamily
    joinCutFamily famA famB = foldlM' (flip insertCut) famA famB

    joinSyncState :: SyncState -> SyncState -> State CFGRecord SyncState
    joinSyncState sA sB =
      foldlM'
        ( \acc (k, fam) ->
            case Map.lookup k acc of
              Nothing -> pure (Map.insert k fam acc)
              Just fam0 -> do
                fam' <- joinCutFamily fam0 fam
                pure (Map.insert k fam' acc)
        )
        sA
        (Map.toList sB)

    advanceStateBarrier :: Int -> SyncKind -> SyncState -> State CFGRecord SyncState
    advanceStateBarrier bid sk st =
      let effSk = effectiveSyncKind sk
       in mapM (dedupCuts . map (addBarrierToCut bid effSk)) st
      where
        dedupCuts :: [BarrierCut] -> State CFGRecord CutFamily
        dedupCuts = foldlM' (flip insertCut) []

    recordEvent :: AnaEnv -> MemEvent -> SyncState -> State CFGRecord SyncState
    recordEvent _env v st = do
      bs <- cfgBarriers <$> get
      -- Emit clauses for every active event u in st that hazards with v
      mapM_
        ( \(kU, cuts) ->
            let u = keyToEvent kU
             in case hazardScope hints u v of
                  Nothing -> pure ()
                  Just r ->
                    mapM_
                      ( \bc ->
                          case bcMaxScope bc of
                            Nothing -> pure ()
                            Just sMax ->
                              let rEff = min r sMax
                                  cands =
                                    IntSet.filter
                                      (\bid -> maybe False (\bi -> biOrigScope bi >= rEff) (IntMap.lookup bid bs))
                                      (bcIds bc)
                               in if IntSet.null cands
                                    then pure ()
                                    else emitClause (SyncClause rEff cands)
                      )
                      cuts
        )
        (Map.toList st)
      -- Insert v into state (widen if too many constant byte-range keys on same base)
      let kRaw = eventToKey v
          kIns =
            if countKeysForBase (ekBase kRaw) st >= 64
              then kRaw {ekByteLo = Nothing, ekByteHi = Nothing, ekAccessBytes = 0, ekForm = TIFArbitrary}
              else kRaw
      case Map.lookup kIns st of
        Nothing -> pure (Map.insert kIns [emptyCut] st)
        Just fam -> do
          fam' <- insertCut emptyCut fam
          pure (Map.insert kIns fam' st)

    countKeysForBase :: PtrBase -> SyncState -> Int
    countKeysForBase base =
      Map.foldlWithKey' (\acc k _ -> if ekBase k == base then acc + 1 else acc) 0

    -- Deterministic traversal assigning barrier IDs once, then running CFG dataflow.
    -- Because loops execute body 2+ times during dataflow, we pre-assign barrier IDs
    -- on a lightweight indexed mirror (IntMap / tree of bids) OR run a single State
    -- that allocates barrier IDs on Pass 1 and replays the EXACT same IDs on Pass 2!
    -- Even cleaner: pre-collect the flat list of barrier IDs in a quick pass (`assignBids`),
    -- and carry the replay cursor! No, even simpler: allocate IDs during Pass 1 AND
    -- save/restore the barrier-ID cursor for Pass 2 of a loop so Pass 2 reuses the
    -- exact same barrier IDs!
    analyzeBlock :: AnaEnv -> Int -> SyncState -> Block m e -> State CFGRecord SyncState
    analyzeBlock env0' depth st0 blk =
      snd <$> foldlM' (analyzeItem depth) (env0', st0) (toList blk)

    analyzeItem :: Int -> (AnaEnv, SyncState) -> ScopeItem m e -> State CFGRecord (AnaEnv, SyncState)
    analyzeItem depth (env, st) item = case item of
      ItemStm stm -> case stm of
        StmLetM vid _ rhs -> pure (bindPureVar env vid rhs, st)
        StmEffectVal vid eff args _ -> do
          let evs = effectEvents env eff args
          st' <- foldlM' (\s ev -> recordEvent env ev s) st evs
          pure (bindEffectVal env vid eff args, st')
        StmEffectUnit eff args _ -> do
          let evs = effectEvents env eff args
          st' <- foldlM' (\s ev -> recordEvent env ev s) st evs
          pure (env, st')
        StmNewRef {} -> pure (env, st)
        StmReadRef vid ref
          | isPtrTypeRep (vidTypeRep vid) ->
              let pv = Map.findWithDefault unknownPtrSet (cseRefKey ref) (aeRefPtrs env)
               in pure (env {aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)}, st)
          | otherwise -> pure (env, st)
        StmWriteRef {} -> pure (env, st)
        StmSync sk -> do
          bid <- allocBarrier sk depth
          st' <- advanceStateBarrier bid sk st
          pure (env, st')
        StmIf cond tBlk fBlk -> do
          let envT = refineByCond env True cond
              envF = refineByCond env False cond
          stT <- analyzeBlock envT depth st tBlk
          stF <- analyzeBlock envF depth st fBlk
          stJ <- joinSyncState stT stF
          pure (env, stJ)
        StmSwitch _ cs defB -> do
          stD <- analyzeBlock env depth st defB
          stCs <- mapM (\(_, b) -> analyzeBlock env depth st b) cs
          stJ <- foldlM' joinSyncState stD stCs
          pure (env, stJ)
        StmRange _ lo hi iv bodyBlk -> do
          let loIv = evalIdxExp env lo
              hiIv = evalIdxExp env hi
              mustExec = case (ivHi loIv, ivLo hiIv) of
                (Just l, Just h) -> l < h
                _ -> False
              envB = bindRangeVar env lo hi iv
          stOut <- analyzeLoop envB (depth + 1) mustExec st bodyBlk
          pure (env, stOut)
        StmWhile _ _ bodyBlk -> do
          stOut <- analyzeLoop env (depth + 1) False st bodyBlk
          pure (env, stOut)
        StmComputedGoto _ _ -> do
          st' <- recordEvent env opaqueEvent st
          pure (env, st')
        StmCUDAAsk {} -> pure (env, st)
        StmFixCall _ mfd callArgs -> do
          let evs = fixCallEvents env mfd callArgs
          st' <- foldlM' (\s ev -> recordEvent env ev s) st evs
          pure (env, st')
      ItemWithRefPtr _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        st' <- analyzeBlock envIn depth st b
        pure (env, st')
      ItemWithString _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        st' <- analyzeBlock envIn depth st b
        pure (env, st')
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b -> do
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
        st' <- analyzeBlock envIn depth st b
        pure (env, st')
      ItemWithStackBytes _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        st' <- analyzeBlock envIn depth st b
        pure (env, st')
      ItemOptimalGang _ b2 b4 b8 b16 b32 -> do
        s2 <- analyzeBlock env depth st b2
        s4 <- analyzeBlock env depth st b4
        s8 <- analyzeBlock env depth st b8
        s16 <- analyzeBlock env depth st b16
        s32 <- analyzeBlock env depth st b32
        sAll <- foldlM' joinSyncState s2 [s4, s8, s16, s32]
        pure (env, sAll)

    -- Two-pass (up to 3-pass) loop fixed point:
    -- Pass 1 allocates barrier IDs [startBid .. endBid-1].
    -- Subsequent passes replay the exact same barrier IDs by resetting cfgNextBid
    -- to startBid and restoring cfgNextBid to endBid afterward!
    analyzeLoop :: AnaEnv -> Int -> Bool -> SyncState -> Block m e -> State CFGRecord SyncState
    analyzeLoop envB depth mustExec stIn bodyBlk = do
      startBid <- cfgNextBid <$> get
      out1 <- analyzeBlock envB depth stIn bodyBlk
      endBid <- cfgNextBid <$> get
      -- Pass 2: from join(stIn, out1), replaying exact barrier IDs [startBid .. endBid-1]
      stLoop2 <- joinSyncState stIn out1
      modify' (\r -> r {cfgNextBid = startBid})
      out2 <- analyzeBlock envB depth stLoop2 bodyBlk
      -- Pass 3 if state still grew (e.g. distance-2 mixed-scope loop-carried path)
      outFinal <-
        if out2 == out1
          then pure out2
          else do
            stLoop3 <- joinSyncState stLoop2 out2
            modify' (\r -> r {cfgNextBid = startBid})
            analyzeBlock envB depth stLoop3 bodyBlk
      modify' (\r -> r {cfgNextBid = endBid})
      if mustExec
        then pure outFinal
        else joinSyncState stIn outFinal

    -- Rewrite Block using the exact same pre-order barrier-ID traversal!
    rewriteBlock :: IntMap.IntMap SyncKind -> Block m e -> State Int (Block m e)
    rewriteBlock assign blk = do
      items <- concat <$> mapM (rewriteItem assign) (toList blk)
      pure (Seq.fromList items)

    rewriteItem :: IntMap.IntMap SyncKind -> ScopeItem m e -> State Int [ScopeItem m e]
    rewriteItem assign item = case item of
      ItemStm stm -> case stm of
        StmSync origSk -> do
          bid <- get
          put (bid + 1)
          case IntMap.lookup bid assign of
            Nothing -> pure []
            Just newSk ->
              -- Never upgrade beyond effective origSk, and never downgrade SyncBlock -> SyncWarp
              let effOrig = effectiveSyncKind origSk
                  clamped = min effOrig newSk
                  finalSk =
                    if effOrig == SyncBlock && clamped == SyncWarp
                      then SyncBlock
                      else clamped
               in pure [ItemStm (StmSync finalSk)]
        StmIf c tBlk fBlk -> do
          tBlk' <- rewriteBlock assign tBlk
          fBlk' <- rewriteBlock assign fBlk
          if Seq.null tBlk' && Seq.null fBlk' && not (emHasTrapOrFix (expMeta c))
            then pure []
            else pure [ItemStm (StmIf c tBlk' fBlk')]
        StmSwitch tag cs defB -> do
          defB' <- rewriteBlock assign defB
          cs' <- mapM (\(k, b) -> (k,) <$> rewriteBlock assign b) cs
          pure [ItemStm (StmSwitch tag cs' defB')]
        StmRange h lo hi iv b -> do
          b' <- rewriteBlock assign b
          pure [ItemStm (StmRange h lo hi iv b')]
        StmWhile c r b -> do
          b' <- rewriteBlock assign b
          pure [ItemStm (StmWhile c r b')]
        StmComputedGoto initE arms ->
          let arms' = map (optimizeSyncProgTree (DHM.singleton syncOptHintsKey (Identity hints)) False) arms
           in pure [ItemStm (StmComputedGoto initE arms')]
        _ -> pure [item]
      ItemWithRefPtr r vid b -> (: []) . ItemWithRefPtr r vid <$> rewriteBlock assign b
      ItemWithString s vid b -> (: []) . ItemWithString s vid <$> rewriteBlock assign b
      ItemWithSharedArray pn vid b -> (: []) . ItemWithSharedArray pn vid <$> rewriteBlock assign b
      ItemWithStackBytes nb vid b -> (: []) . ItemWithStackBytes nb vid <$> rewriteBlock assign b
      ItemOptimalGang tr b2 b4 b8 b16 b32 -> do
        b2' <- rewriteBlock assign b2
        b4' <- rewriteBlock assign b4
        b8' <- rewriteBlock assign b8
        b16' <- rewriteBlock assign b16
        b32' <- rewriteBlock assign b32
        pure [ItemOptimalGang tr b2' b4' b8' b16' b32']

foldlM' :: (Monad m) => (b -> a -> m b) -> b -> [a] -> m b
foldlM' _ !acc [] = pure acc
foldlM' f !acc (x : xs) = do
  acc' <- f acc x
  foldlM' f acc' xs

--------------------------------------------------------------------------------
-- Phase D: Exact Weighted Minimum-Cost Hitting-Set Solver
--------------------------------------------------------------------------------

solveHittingSet ::
  SyncOptHints ->
  Bool ->
  IntMap.IntMap BarrierInfo ->
  [SyncClause] ->
  IntMap.IntMap SyncKind
solveHittingSet hints isRoot barriers rawClauses
  | isRoot && sohKnownGridDimX hints == Just 1 && sohKnownBlockDimX hints == Just 1 =
      IntMap.empty
  | otherwise =
      let clauses1 =
            if isRoot && sohKnownBlockDimX hints == Just 1
              then filter (\cl -> scScope cl == SyncGrid) rawClauses
              else rawClauses
          clauses2 =
            if isRoot && sohKnownGridDimX hints == Just 1
              then map (\cl -> if scScope cl == SyncGrid then cl {scScope = SyncBlock} else cl) clauses1
              else clauses1
          -- Solve lexicographically top-down: SyncGrid, then SyncBlock, then SyncWarp
          a1 = solveLevel barriers SyncGrid clauses2 IntMap.empty
          a2 = solveLevel barriers SyncBlock clauses2 a1
          a3 = solveLevel barriers SyncWarp clauses2 a2
       in a3

barrierCost :: IntMap.IntMap BarrierInfo -> Int -> SyncKind -> Int
barrierCost barriers bid sk =
  let depth = maybe 0 biLoopDepth (IntMap.lookup bid barriers)
      mult = (10 :: Int) ^ min 5 depth
   in scopeWeight sk * mult

solveLevel ::
  IntMap.IntMap BarrierInfo ->
  SyncKind ->
  [SyncClause] ->
  IntMap.IntMap SyncKind ->
  IntMap.IntMap SyncKind
solveLevel barriers lvl allClauses assigned0 =
  let -- Keep clauses at this level not yet satisfied by higher-level assignments
      uncovered =
        [ scCands cl
          | cl <- allClauses,
            scScope cl == lvl,
            not (IntSet.null (scCands cl)),
            not (any (\b -> maybe False (>= lvl) (IntMap.lookup b assigned0)) (IntSet.toList (scCands cl)))
        ]
      costOf b = barrierCost barriers b lvl
      chosen = solveWeightedHittingSet costOf uncovered
   in foldl' (\acc b -> IntMap.insert b lvl acc) assigned0 (IntSet.toList chosen)

solveWeightedHittingSet :: (Int -> Int) -> [IntSet.IntSet] -> IntSet.IntSet
solveWeightedHittingSet costOf clauses0 =
  let (forced, reduced) = reduceInstance costOf clauses0
      comps = connectedComponents reduced
      compSols = map (solveComponent costOf) comps
   in foldl' IntSet.union forced compSols

-- | Exact reduction loop: unit propagation, clause subsumption, dominated-variable elimination.
reduceInstance :: (Int -> Int) -> [IntSet.IntSet] -> (IntSet.IntSet, [IntSet.IntSet])
reduceInstance costOf = go IntSet.empty
  where
    go !forced cls =
      let -- 1. Clause subsumption (sort by ascending size, drop supersets)
          deduped = subsumeClauses cls
          -- 2. Unit propagation
          units = [IntSet.findMin c | c <- deduped, IntSet.size c == 1]
       in if not (null units)
            then
              let uSet = IntSet.fromList units
                  forced' = IntSet.union forced uSet
                  remCls = filter (\c -> IntSet.disjoint c uSet) deduped
               in go forced' remCls
            else
              -- 3. Dominated-variable elimination
              let (changed, clsDom) = elimDominatedVars costOf deduped
               in if changed
                    then go forced clsDom
                    else (forced, clsDom)

subsumeClauses :: [IntSet.IntSet] -> [IntSet.IntSet]
subsumeClauses cls =
  let sorted = sortBy (comparing IntSet.size) (filter (not . IntSet.null) cls)
   in foldl' addClause [] sorted
  where
    addClause acc c
      | any (`IntSet.isSubsetOf` c) acc = acc
      | otherwise = acc ++ [c]

elimDominatedVars :: (Int -> Int) -> [IntSet.IntSet] -> (Bool, [IntSet.IntSet])
elimDominatedVars costOf cls =
  let indexed = zip [0 :: Int ..] cls
      varCls :: IntMap.IntMap IntSet.IntSet
      varCls =
        foldl'
          ( \acc (ci, c) ->
              IntSet.foldl' (\m v -> IntMap.insertWith IntSet.union v (IntSet.singleton ci) m) acc c
          )
          IntMap.empty
          indexed
      vars = IntMap.toList varCls
      dominated =
        IntSet.fromList
          [ v1
            | (v1, s1) <- vars,
              let c1 = costOf v1,
              any
                ( \(v2, s2) ->
                    v1 /= v2
                      && IntSet.isSubsetOf s1 s2
                      && ( costOf v2 < c1
                             || (costOf v2 == c1 && (IntSet.size s2 > IntSet.size s1 || (s1 == s2 && v2 < v1)))
                         )
                )
                vars
          ]
   in if IntSet.null dominated
        then (False, cls)
        else (True, map (`IntSet.difference` dominated) cls)

connectedComponents :: [IntSet.IntSet] -> [[IntSet.IntSet]]
connectedComponents [] = []
connectedComponents cls =
  let indexed = zip [0 :: Int ..] cls
      varToCls =
        foldl'
          ( \acc (ci, c) ->
              IntSet.foldl' (\m v -> IntMap.insertWith IntSet.union v (IntSet.singleton ci) m) acc c
          )
          IntMap.empty
          indexed
      clMap = IntMap.fromList indexed
      go _ [] acc = acc
      go visited (ci : rest) acc
        | IntSet.member ci visited = go visited rest acc
        | otherwise =
            let (compIds, visited') = bfs visited [ci] IntSet.empty
                compCls = [clMap IntMap.! k | k <- IntSet.toList compIds]
             in go visited' rest (compCls : acc)
      bfs vis [] comp = (comp, vis)
      bfs vis (ci : q) comp
        | IntSet.member ci vis = bfs vis q comp
        | otherwise =
            let vis' = IntSet.insert ci vis
                comp' = IntSet.insert ci comp
                c = clMap IntMap.! ci
                nbrs =
                  IntSet.toList $
                    IntSet.foldl'
                      (\acc v -> IntSet.union acc (IntMap.findWithDefault IntSet.empty v varToCls))
                      IntSet.empty
                      c
             in bfs vis' (nbrs ++ q) comp'
   in go IntSet.empty (map fst indexed) []

greedyHittingSet :: (Int -> Int) -> [IntSet.IntSet] -> (Int, IntSet.IntSet)
greedyHittingSet costOf = go 0 IntSet.empty
  where
    go !totCost !chosen [] = (totCost, chosen)
    go !totCost !chosen remCls =
      let counts :: IntMap.IntMap Int
          counts =
            foldl'
              (\m c -> IntSet.foldl' (\m' v -> IntMap.insertWith (+) v 1 m') m c)
              IntMap.empty
              remCls
          bestV =
            fst $
              foldl1
                ( \a@(v1, h1) b@(v2, h2) ->
                    let lhs = toInteger (costOf v1) * toInteger h2
                        rhs = toInteger (costOf v2) * toInteger h1
                     in if lhs < rhs || (lhs == rhs && v1 < v2) then a else b
                )
                (IntMap.toList counts)
          remCls' = filter (not . IntSet.member bestV) remCls
       in go (totCost + costOf bestV) (IntSet.insert bestV chosen) remCls'

-- | Disjoint-clause packing lower bound.
disjointLowerBound :: (Int -> Int) -> [IntSet.IntSet] -> Int
disjointLowerBound costOf cls =
  let sorted = sortBy (comparing IntSet.size) cls
   in go 0 IntSet.empty sorted
  where
    go !lb _ [] = lb
    go !lb !used (c : cs)
      | IntSet.disjoint c used =
          let minC = minimum (map costOf (IntSet.toList c))
           in go (lb + minC) (IntSet.union used c) cs
      | otherwise = go lb used cs

data BBState = BBState
  { bbBestCost :: !Int,
    bbBestSol :: !IntSet.IntSet,
    bbBudget :: !Int
  }

solveComponent :: (Int -> Int) -> [IntSet.IntSet] -> IntSet.IntSet
solveComponent costOf cls =
  let (gCost, gSol) = greedyHittingSet costOf cls
      st0 = BBState gCost gSol 10000
      stFinal = execState (bnb 0 IntSet.empty cls) st0
   in bbBestSol stFinal
  where
    bnb :: Int -> IntSet.IntSet -> [IntSet.IntSet] -> State BBState ()
    bnb !curCost !curSol remCls = do
      st <- get
      if bbBudget st <= 0
        then pure ()
        else do
          put st {bbBudget = bbBudget st - 1}
          let (forced, redCls) = reduceInstance costOf remCls
              forcedCost = sum [costOf v | v <- IntSet.toList forced]
              curCost' = curCost + forcedCost
              curSol' = IntSet.union curSol forced
          if curCost' >= bbBestCost st
            then pure ()
            else case redCls of
              [] ->
                modify' (\s -> if curCost' < bbBestCost s then s {bbBestCost = curCost', bbBestSol = curSol'} else s)
              _ -> do
                let lb = disjointLowerBound costOf redCls
                st' <- get
                if curCost' + lb >= bbBestCost st'
                  then pure ()
                  else do
                    -- Pick variable from a smallest clause with best cost/hit ratio
                    let smallest = minimumBySize redCls
                        hitCount v = length (filter (IntSet.member v) redCls)
                        cands = sortBy (comparing (\v -> (costOf v, negate (hitCount v), v))) (IntSet.toList smallest)
                    branchVars curCost' curSol' redCls cands

    branchVars :: Int -> IntSet.IntSet -> [IntSet.IntSet] -> [Int] -> State BBState ()
    branchVars _ _ _ [] = pure ()
    branchVars !curCost !curSol redCls (v : vs) = do
      -- Branch 1: include v
      let redWith = filter (not . IntSet.member v) redCls
      bnb (curCost + costOf v) (IntSet.insert v curSol) redWith
      -- Branch 2: exclude v from all clauses (abort if any clause becomes empty)
      let redWithout = map (IntSet.delete v) redCls
      if any IntSet.null redWithout
        then pure ()
        else branchVars curCost curSol redWithout vs

    minimumBySize :: [IntSet.IntSet] -> IntSet.IntSet
    minimumBySize = foldl1 (\a b -> if IntSet.size a <= IntSet.size b then a else b)
