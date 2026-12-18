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

import Control.Monad (when)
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
import Janus.Tensor.Compile.Algebra.Lattice (Topped (..), exactEq)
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
          -- Phase B0: Identical-guard coalescing & redundant nested guard flattening
          blk0a = mergeGuardsBlock hints blk0
          -- Phase B0.5: General lead-thread serial loop collapse
          blk0b = collapseLeadLoopsBlock hints isRoot blk0a
          -- Phase B1: Shared-memory arena coloring / scope widening (+ trailing consumer absorption)
          blk1 = widenSharedArraysBlock hints 0 blk0b
          -- Phase B2: Thread-guarded & cross-barrier scalar load sinking (fixed point, capped at 4)
          blk2 = sinkLoadsFixpoint hints isRoot blk1
          -- Phase B3: Hierarchical ASAP + ALAP barrier-coalescing scheduler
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
  | -- | Ping-pong pointer pair inside a single loop iteration:
    -- @(pairId, polarity in {0,1}, baseA, offA, baseB, offB, spanBytes)@.
    -- Within the same iteration, @polarity 0@ and @polarity 1@ of the same
    -- @pairId@ do not overlap when offsets stay within @[0, spanBytes)@
    -- (always disjoint when @spanBytes == maxBound@). Across loop back-edges,
    -- @polarity@ is flipped @0 <-> 1@.
    PBPingPong !Int !Int !PtrBase !Int64 !PtrBase !Int64 !Int64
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
    fesHasAlloc :: !Bool,
    fesReadParams :: !(IntMap.IntMap (Maybe Int64, Maybe Int64)),
    fesWriteParams :: !(IntMap.IntMap (Maybe Int64, Maybe Int64))
  }
  deriving stock (Eq, Show)

opaqueFunSummary :: Bool -> FunEffectSummary
opaqueFunSummary hasSync = FunEffectSummary hasSync True False IntMap.empty IntMap.empty

data AnaEnv = AnaEnv
  { aeHints :: !SyncOptHints,
    aeFunSummaries :: !(Map.Map Digest FunEffectSummary),
    aePtrVars :: !(Map.Map VarKey PtrSet),
    aeIdxVars :: !(Map.Map VarKey IdxVal),
    aeSymInts :: !(Map.Map VarKey SymInt),
    aeSymBools :: !(Map.Map VarKey SymBool),
    aeRefPtrs :: !(Map.Map RefKey PtrSet),
    aeRefInitPtrs :: !(Map.Map RefKey PtrSet),
    aeRefWriteCount :: !(Map.Map RefKey Int),
    aeRefAddrTaken :: !(Set.Set RefKey),
    aeRefConstInts :: !(Map.Map RefKey Int64),
    aeLoopPingPong :: !(Map.Map RefKey PtrBase),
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
  let effGrid1 = sohKnownGridDimX hints == Just 1 || sohMaxGridDimX hints == Just 1
      basePred =
        case (effGrid1, sohKnownBlockDimX hints) of
          (True, Just 1) -> TPSingleThread
          (True, _) -> TPBlock0Only
          (False, Just 1) -> TPBlockLead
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
            aeRefInitPtrs = Map.empty,
            aeRefWriteCount = Map.empty,
            aeRefAddrTaken = Set.empty,
            aeRefConstInts = Map.empty,
            aeLoopPingPong = Map.empty,
            aeWrittenBases = Set.empty,
            aeSlotPtrs = Map.empty,
            aeSlotWritten = Set.empty,
            aeFieldHi = IntMap.empty,
            aeZeroMods = Set.empty,
            aePred = basePred,
            aeSmemOff = 0
          }
   in prescanRefsAndSlots e0 blk

-- | Preserve pure SSA bindings emitted inside a transparent C/CUDA scope
-- ('ItemWithSharedArray', 'ItemWithStackBytes', 'ItemWithRefPtr', 'ItemWithString')
-- when exiting the scope, removing only the scope-local pointer binder and
-- restoring the outer shared-memory cursor.
exitTransparentScope :: AnaEnv -> VarKey -> AnaEnv -> AnaEnv
exitTransparentScope outerEnv scopedVk innerEnv =
  outerEnv
    { aePtrVars = Map.delete scopedVk (aePtrVars innerEnv),
      aeIdxVars = Map.delete scopedVk (aeIdxVars innerEnv),
      aeSymInts = Map.delete scopedVk (aeSymInts innerEnv),
      aeSymBools = Map.delete scopedVk (aeSymBools innerEnv),
      aeRefConstInts = aeRefConstInts innerEnv
    }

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
  | depth >= 4 || Set.member (mfdKey mfd) visited = opaqueFunSummary True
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
                  step (!opq, !hasAl, !rM, !wM) ev =
                    case meBase ev of
                      PBLocal _ -> (opq, hasAl, rM, wM)
                      PBAlloc _ -> (opq, hasAl, rM, wM)
                      PBAllocLock -> (opq, True, rM, wM)
                      PBParam i ->
                        let rng = (meByteLo ev, meByteHi ev)
                            rM' = if meKind ev /= MAWrite then addRng i rng rM else rM
                            wM' = if isWriteKind (meKind ev) then addRng i rng wM else wM
                         in (opq, hasAl, rM', wM')
                      PBParamElem i _ ->
                        let rng = (Nothing, Nothing)
                            rM' = if meKind ev /= MAWrite then addRng i rng rM else rM
                            wM' = if isWriteKind (meKind ev) then addRng i rng wM else wM
                         in (opq, hasAl, rM', wM')
                      _ -> (True, hasAl, rM, wM)
                  (isOpq, hasAlloc, rMap, wMap) = foldl' step (False, False, IntMap.empty, IntMap.empty) evs
               in FunEffectSummary False isOpq hasAlloc rMap wMap

fixCallEvents ::
  AnaEnv ->
  MonadicFunDef m e params rets ->
  HArgs (CSEExp e) params ->
  [MemEvent]
fixCallEvents env mfd callArgs =
  case Map.lookup (mfdKey mfd) (aeFunSummaries env) of
    Just fes
      | not (fesHasSync fes) && not (fesOpaque fes) ->
          allocEvs ++ projectMap MARead (fesReadParams fes) ++ projectMap MAWrite (fesWriteParams fes)
      where
        allocEvs =
          [ MemEvent
              { meKind = MAWrite,
                meBase = PBAllocLock,
                meByteLo = Nothing,
                meByteHi = Nothing,
                meAccessBytes = 0,
                meThreadPred = aePred env,
                meIdxForm = TIFArbitrary
              }
            | fesHasAlloc fes
          ]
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
prescanRefsAndSlots env0 blk =
  let (wCnt, addrSet) = countRefWritesAndAddr blk
      envStart = env0 {aeRefWriteCount = wCnt, aeRefAddrTaken = addrSet}
   in go (0 :: Int) envStart
  where
    countRefWritesAndAddr :: Block m e -> (Map.Map RefKey Int, Set.Set RefKey)
    countRefWritesAndAddr = foldl' stepC (Map.empty, Set.empty)
      where
        mergeC (m1, s1) (m2, s2) = (Map.unionWith (+) m1 m2, Set.union s1 s2)
        stepC acc = \case
          ItemStm stm -> case stm of
            StmWriteRef r _ -> (Map.insertWith (+) (cseRefKey r) 1 (fst acc), snd acc)
            StmIf _ t f -> mergeC (mergeC acc (countRefWritesAndAddr t)) (countRefWritesAndAddr f)
            StmWhile _ _ b -> mergeC acc (countRefWritesAndAddr b)
            StmRange _ _ _ _ b -> mergeC acc (countRefWritesAndAddr b)
            StmSwitch _ cs defB ->
              foldl' (\a (_, b) -> mergeC a (countRefWritesAndAddr b)) (mergeC acc (countRefWritesAndAddr defB)) cs
            StmComputedGoto _ arms ->
              foldl' (\a arm -> mergeC a (countTree arm)) acc arms
            _ -> acc
          ItemWithRefPtr r _ b ->
            mergeC (fst acc, Set.insert (cseRefKey r) (snd acc)) (countRefWritesAndAddr b)
          ItemWithString _ _ b -> mergeC acc (countRefWritesAndAddr b)
          ItemWithSharedArray _ _ b -> mergeC acc (countRefWritesAndAddr b)
          ItemWithStackBytes _ _ b -> mergeC acc (countRefWritesAndAddr b)
          ItemOptimalGang _ b2 b4 b8 b16 b32 ->
            foldl' (\a b -> mergeC a (countRefWritesAndAddr b)) acc [b2, b4, b8, b16, b32]
        countTree = \case
          ProgLinear b _ -> countRefWritesAndAddr b
          ProgOptimalGang _ b2 b4 b8 b16 b32 ->
            foldl' (\a t -> mergeC a (countTree t)) (Map.empty, Set.empty) [b2, b4, b8, b16, b32]

    go 4 env = env
    go iter env =
      let (_, (refMap, refInitMap, slotMap, slotWr, baseWr)) = scanBlock env blk
          env' =
            env
              { aeRefPtrs = refMap,
                aeRefInitPtrs = refInitMap,
                aeSlotPtrs = slotMap,
                aeSlotWritten = slotWr,
                aeWrittenBases = baseWr
              }
       in if aeRefPtrs env' == aeRefPtrs env
            && aeRefInitPtrs env' == aeRefInitPtrs env
            && aeSlotPtrs env' == aeSlotPtrs env
            && aeSlotWritten env' == aeSlotWritten env
            && aeWrittenBases env' == aeWrittenBases env
            then env'
            else go (iter + 1) env'

    scanBlock ::
      AnaEnv ->
      Block m e ->
      ( AnaEnv,
        ( Map.Map RefKey PtrSet,
          Map.Map RefKey PtrSet,
          Map.Map (PtrBase, Int64) PtrSet,
          Set.Set (PtrBase, Int64),
          Set.Set PtrBase
        )
      )
    scanBlock envIn b =
      foldl'
        stepItem
        (envIn, (aeRefPtrs envIn, aeRefInitPtrs envIn, aeSlotPtrs envIn, aeSlotWritten envIn, aeWrittenBases envIn))
        b
      where
        stepItem (env, st@(rm, ri, sm, sw, bw)) item = case item of
          ItemStm stm -> case stm of
            StmLetM vid _ rhs ->
              (bindPureVar env vid rhs, st)
            StmEffectVal vid eff args _ ->
              (bindEffectVal env vid eff args, st)
            StmEffectUnit eff args _ ->
              let (rm', sm', sw', bw') = recordEffectWrites env eff args (rm, sm, sw, bw)
               in (env, (rm', ri, sm', sw', bw'))
            StmNewRef ref (Just initExp)
              | isPtrTypeRep (cseRefTypeRep ref) ->
                  let pv = evalPtrExp env initExp
                      rk = cseRefKey ref
                      rm' = Map.insertWith unionPtrSet rk pv rm
                      ri' = Map.insert rk pv ri
                   in (env, (rm', ri', sm, sw, bw))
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
                   in (env, (rm', ri, sm, sw, bw))
              | otherwise -> (env, st)
            StmIf _ tB fB ->
              let (_, st1) = scanWith env st tB
                  (_, st2) = scanWith env st1 fB
               in (env, st2)
            StmWhile _ _ bodyB ->
              (env, snd (scanWith env st bodyB))
            StmRange _ lo hi iv bodyB ->
              let envB = bindRangeVar env lo hi iv
               in (env, snd (scanWith envB st bodyB))
            StmSwitch _ cs defB ->
              let st1 = foldl' (\acc (_, cb) -> snd (scanWith env acc cb)) st cs
               in (env, snd (scanWith env st1 defB))
            StmComputedGoto _ arms ->
              let st1 = foldl' (\acc arm -> scanTree env acc arm) st arms
               in (env, st1)
            StmCUDAAsk {} -> (env, st)
            StmSync {} -> (env, st)
            StmFixCall {} -> (env, st)
          ItemWithRefPtr _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                (envOut, st') = scanWith envIn' st inner
             in (exitTransparentScope env (vidKey vid) envOut, st')
          ItemWithString _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                (envOut, st') = scanWith envIn' st inner
             in (exitTransparentScope env (vidKey vid) envOut, st')
          ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) inner ->
            let off0 = aeSmemOff env
                sz = sharedArrayBytes pn (Proxy @a)
                pv = Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))
                envIn' =
                  env
                    { aeSmemOff = off0 + sz,
                      aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)
                    }
                (envOut, st') = scanWith envIn' st inner
             in (exitTransparentScope env (vidKey vid) envOut, st')
          ItemWithStackBytes _ vid inner ->
            let envIn' = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                (envOut, st') = scanWith envIn' st inner
             in (exitTransparentScope env (vidKey vid) envOut, st')
          ItemOptimalGang _ b2 b4 b8 b16 b32 ->
            let st' = foldl' (\acc bi -> snd (scanWith env acc bi)) st [b2, b4, b8, b16, b32]
             in (env, st')

        scanWith env (rm, ri, sm, sw, bw) b' =
          scanBlock (env {aeRefPtrs = rm, aeRefInitPtrs = ri, aeSlotPtrs = sm, aeSlotWritten = sw, aeWrittenBases = bw}) b'

        scanTree env st = \case
          ProgLinear b' _ -> snd (scanWith env st b')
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

-- | Collect all 'RefKey's created via 'StmNewRef' anywhere inside a 'Block'.
blockNewRefs :: Block m e -> Set.Set RefKey
blockNewRefs = foldl' step Set.empty
  where
    step acc = \case
      ItemStm stm -> case stm of
        StmNewRef r _ -> Set.insert (cseRefKey r) acc
        StmIf _ t f -> Set.union acc (Set.union (blockNewRefs t) (blockNewRefs f))
        StmWhile _ _ b -> Set.union acc (blockNewRefs b)
        StmRange _ _ _ _ b -> Set.union acc (blockNewRefs b)
        StmSwitch _ cs defB ->
          foldl' (\a (_, b) -> Set.union a (blockNewRefs b)) (Set.union acc (blockNewRefs defB)) cs
        _ -> acc
      ItemWithRefPtr _ _ b -> Set.union acc (blockNewRefs b)
      ItemWithString _ _ b -> Set.union acc (blockNewRefs b)
      ItemWithSharedArray _ _ b -> Set.union acc (blockNewRefs b)
      ItemWithStackBytes _ _ b -> Set.union acc (blockNewRefs b)
      ItemOptimalGang _ b2 b4 b8 b16 b32 ->
        foldl' (\a b -> Set.union a (blockNewRefs b)) acc [b2, b4, b8, b16, b32]

-- | Detect canonical ping-pong pointer ref pairs @(rA, rB)@ inside a loop body:
-- both initialized to disjoint constant-offset singletons before the loop, read
-- at the top of the loop into @(vA, vB)@, and updated exclusively by the
-- unconditional swap @rA := vB; rB := vA@ at the end of the loop body.
-- Returns @(pairIds, Map RefKey PtrBase)@ mapping @rA -> PBPingPong pid 0 ...@
-- and @rB -> PBPingPong pid 1 ...@.
detectLoopPingPong :: AnaEnv -> Block m e -> ([Int], Map.Map RefKey PtrBase)
detectLoopPingPong env bodyBlk =
  let items = toList bodyBlk
      hints = aeHints env
      newRefsInBody = blockNewRefs bodyBlk
      basePid = 1 + Map.size (aeLoopPingPong env)
      -- Collect top-level reads (first occurrence index) and top-level writes
      collectTop ::
        Int ->
        [ScopeItem m e] ->
        Map.Map RefKey (Int, VarKey) ->
        Map.Map RefKey (Int, VarKey) ->
        (Map.Map RefKey (Int, VarKey), Map.Map RefKey (Int, VarKey))
      collectTop _ [] rMap wMap = (rMap, wMap)
      collectTop idx (it : rest) rMap wMap = case it of
        ItemStm (StmReadRef vid ref)
          | isPtrTypeRep (vidTypeRep vid),
            not (Map.member (cseRefKey ref) wMap),
            not (Map.member (cseRefKey ref) rMap) ->
              collectTop (idx + 1) rest (Map.insert (cseRefKey ref) (idx, vidKey vid) rMap) wMap
        ItemStm (StmWriteRef ref valE)
          | isPtrTypeRep (cseRefTypeRep ref),
            Just valVk <- varKeyOfExp valE ->
              collectTop (idx + 1) rest rMap (Map.insert (cseRefKey ref) (idx, valVk) wMap)
        _ -> collectTop (idx + 1) rest rMap wMap
      (topReads, topWrites) = collectTop 0 items Map.empty Map.empty
      -- Ensure no read of a candidate ref occurs at or after its write index
      noLaterRead :: RefKey -> Int -> Bool
      noLaterRead rk wIdx =
        all
          (\(idx, it) -> idx < wIdx || not (Set.member rk (fst (itemRefAccesses it))))
          (zip [0 :: Int ..] items)
      -- Extract singleton constant-offset init PtrVal
      singletonConstInit :: RefKey -> Maybe (PtrBase, Int64)
      singletonConstInit rk =
        case Map.lookup rk (aeRefInitPtrs env) of
          Just ps | Set.size ps == 1 ->
            case Set.findMin ps of
              PtrVal base off
                | base /= PBUnknown,
                  Just c1 <- ivLo off,
                  Just c2 <- ivHi off,
                  c1 == c2 ->
                    Just (base, c1)
              _ -> Nothing
          _ -> Nothing
      -- Check each unordered pair (rA, rB)
      candRefs = Map.keys topWrites
      pairs =
        [ (rA, rB, bA, oA, bB, oB, spanB)
          | rA <- candRefs,
            rB <- candRefs,
            rA < rB,
            not (Set.member rA newRefsInBody),
            not (Set.member rB newRefsInBody),
            not (Set.member rA (aeRefAddrTaken env)),
            not (Set.member rB (aeRefAddrTaken env)),
            Map.lookup rA (aeRefWriteCount env) == Just 1,
            Map.lookup rB (aeRefWriteCount env) == Just 1,
            Just (rIdxA, vA) <- [Map.lookup rA topReads],
            Just (rIdxB, vB) <- [Map.lookup rB topReads],
            Just (wIdxA, wvA) <- [Map.lookup rA topWrites],
            Just (wIdxB, wvB) <- [Map.lookup rB topWrites],
            wvA == vB && wvB == vA,
            rIdxA < wIdxA && rIdxA < wIdxB && rIdxB < wIdxA && rIdxB < wIdxB,
            noLaterRead rA (min wIdxA wIdxB),
            noLaterRead rB (min wIdxA wIdxB),
            Just (bA, oA) <- [singletonConstInit rA],
            Just (bB, oB) <- [singletonConstInit rB],
            Just spanB <-
              [ if not (basesMayAlias hints bA bB)
                  then Just maxBound
                  else
                    if bA == bB && oA /= oB
                      then Just (abs (oB - oA))
                      else Nothing
              ]
        ]
      mkPair (pid, (rA, rB, bA, oA, bB, oB, spanB)) =
        ( pid,
          [ (rA, PBPingPong pid 0 bA oA bB oB spanB),
            (rB, PBPingPong pid 1 bA oA bB oB spanB)
          ]
        )
      built = map mkPair (zip [basePid ..] pairs)
   in (map fst built, Map.fromList (concatMap snd built))

flipPingPongBase :: IntSet.IntSet -> PtrBase -> PtrBase
flipPingPongBase pids = \case
  PBPingPong pid pol bA oA bB oB sp
    | IntSet.member pid pids -> PBPingPong pid (1 - pol) bA oA bB oB sp
  other -> other

demotePingPongEvent :: IntSet.IntSet -> MemEvent -> [MemEvent]
demotePingPongEvent pids ev = case meBase ev of
  PBPingPong pid _ bA oA bB oB _
    | IntSet.member pid pids ->
        [ ev
            { meBase = bA,
              meByteLo = (+ oA) <$> meByteLo ev,
              meByteHi = (+ oA) <$> meByteHi ev,
              meIdxForm = shiftForm oA (meIdxForm ev)
            },
          ev
            { meBase = bB,
              meByteLo = (+ oB) <$> meByteLo ev,
              meByteHi = (+ oB) <$> meByteHi ev,
              meIdxForm = shiftForm oB (meIdxForm ev)
            }
        ]
  _ -> [ev]
  where
    shiftForm off = \case
      TIFConst c -> TIFConst (c + off)
      TIFLinear a b f -> TIFLinear a (b + off) f
      TIFChunkSlice bo eb n -> TIFChunkSlice (bo + off) eb n
      f | isThreadOwnedForm f -> TIFLinear 1 off f
      other -> other

-- | Update straight-line constant integer tracking for a non-address-taken 'CSERef'.
updateRefConstInt :: AnaEnv -> CSERef m e a -> Maybe (CSEExp e a) -> AnaEnv
updateRefConstInt env ref mbExp
  | not (isIntTypeRep (cseRefTypeRep ref)) = env
  | Set.member rk (aeRefAddrTaken env) = env
  | otherwise = case mbExp of
      Just e ->
        let iv = evalIdxExp env e
         in case (ivLo iv, ivHi iv) of
              (Just c1, Just c2) | c1 == c2 ->
                env {aeRefConstInts = Map.insert rk c1 (aeRefConstInts env)}
              _ ->
                env {aeRefConstInts = Map.delete rk (aeRefConstInts env)}
      Nothing ->
        env {aeRefConstInts = Map.delete rk (aeRefConstInts env)}
  where
    rk = cseRefKey ref

-- | Clear straight-line constant integer entries for any refs written in a set.
clearWrittenRefConsts :: Set.Set RefKey -> AnaEnv -> AnaEnv
clearWrittenRefConsts written env
  | Set.null written || Map.null (aeRefConstInts env) = env
  | otherwise = env {aeRefConstInts = Map.withoutKeys (aeRefConstInts env) written}

-- | Bind a 'StmReadRef' result into 'AnaEnv' (ping-pong pointer, ref pointer, or
-- straight-line constant integer).
bindReadRefVar :: AnaEnv -> VarId e a -> CSERef m e a -> AnaEnv
bindReadRefVar env vid ref
  | isPtrTypeRep (vidTypeRep vid) =
      let pv = case Map.lookup rk (aeLoopPingPong env) of
            Just ppBase -> Set.singleton (PtrVal ppBase (idxConst 0))
            Nothing -> Map.findWithDefault unknownPtrSet rk (aeRefPtrs env)
       in env {aePtrVars = Map.insert (vidKey vid) pv (aePtrVars env)}
  | isIntTypeRep (vidTypeRep vid) =
      case Map.lookup rk (aeRefConstInts env) of
        Just c ->
          env
            { aeIdxVars = Map.insert (vidKey vid) (idxConst c) (aeIdxVars env),
              aeSymInts = Map.insert (vidKey vid) (SIConst c) (aeSymInts env)
            }
        Nothing -> env
  | otherwise = env
  where
    rk = cseRefKey ref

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
                    tsT = toppedSymInt ts
                    fsT = toppedSymInt fs
                 in cap $ case cs of
                      SBLt _ a _ b
                        | exactEq tsT (toppedSymInt a) && exactEq fsT (toppedSymInt b) -> SIMin a b
                        | exactEq tsT (toppedSymInt b) && exactEq fsT (toppedSymInt a) -> SIMax a b
                      SBLe _ a _ b
                        | exactEq tsT (toppedSymInt a) && exactEq fsT (toppedSymInt b) -> SIMin a b
                        | exactEq tsT (toppedSymInt b) && exactEq fsT (toppedSymInt a) -> SIMax a b
                      _
                        | exactEq tsT (Exact (SIConst 1)) && exactEq fsT (Exact (SIConst 0)) -> SIIndicator cs
                        | exactEq tsT (Exact (SIConst 0)) && exactEq fsT (Exact (SIConst 1)) -> SIIndicator (SBNot cs)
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

effMaxGridDimX :: SyncOptHints -> Maybe Int
effMaxGridDimX h = case (sohKnownGridDimX h, sohMaxGridDimX h) of
  (Just a, Just b) -> Just (min a b)
  (Just a, Nothing) -> Just a
  (Nothing, Just b) -> Just b
  (Nothing, Nothing) -> Nothing

isSingleBlockGrid :: SyncOptHints -> Bool
isSingleBlockGrid h = effMaxGridDimX h == Just 1

evalIdxSym :: AnaEnv -> SymInt -> IdxVal
evalIdxSym env = \case
  SIConst c -> idxConst c
  SICUDAField 0 ->
    let hintHi = fmap (\g -> fromIntegral g - 1) (effMaxGridDimX (aeHints env))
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
    case (sohKnownGridDimX (aeHints env), effMaxGridDimX (aeHints env)) of
      (Just g, _) -> IdxVal (Just (fromIntegral g)) (Just (fromIntegral g)) TIFGridDimX
      (Nothing, Just 1) -> IdxVal (Just 1) (Just 1) TIFGridDimX
      (Nothing, Just g) -> IdxVal (Just 1) (Just (fromIntegral g)) TIFGridDimX
      (Nothing, Nothing) -> IdxVal (Just 1) Nothing TIFGridDimX
  SICUDAField i -> IdxVal (Just 0) (IntMap.lookup i (aeFieldHi env)) TIFArbitrary
  SIGlobalTid ->
    let hi = case (effMaxGridDimX (aeHints env), sohKnownBlockDimX (aeHints env)) of
          (Just g, Just b) -> Just (fromIntegral (g * b) - 1)
          _ -> Nothing
     in IdxVal (Just 0) hi TIFGlobalTid
  SIGlobalThreads ->
    case (sohKnownGridDimX (aeHints env), effMaxGridDimX (aeHints env), sohKnownBlockDimX (aeHints env)) of
      (Just g, _, Just b) ->
        let tot = fromIntegral (g * b)
         in IdxVal (Just tot) (Just tot) TIFGlobalThreads
      (Nothing, Just 1, Just b) ->
        IdxVal (Just (fromIntegral b)) (Just (fromIntegral b)) TIFGlobalThreads
      (Nothing, Just g, Just b) ->
        IdxVal (Just (fromIntegral b)) (Just (fromIntegral (g * b))) TIFGlobalThreads
      (_, _, Just b) -> IdxVal (Just (fromIntegral b)) Nothing TIFGlobalThreads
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
      ExpVar _ (VarId k _ _) ->
        let ivVar = Map.findWithDefault idxTop k (aeIdxVars env)
         in case Map.lookup k (aeSymInts env) of
              Just si | si /= SIVar k ->
                let ivSym = evalIdxSym env si
                    lo = case (ivLo ivVar, ivLo ivSym) of
                      (Just x, Just y) -> Just (max x y)
                      (Just x, Nothing) -> Just x
                      (Nothing, Just y) -> Just y
                      (Nothing, Nothing) -> Nothing
                    hi = case (ivHi ivVar, ivHi ivSym) of
                      (Just x, Just y) -> Just (min x y)
                      (Just x, Nothing) -> Just x
                      (Nothing, Just y) -> Just y
                      (Nothing, Nothing) -> Nothing
                    form = if ivForm ivVar /= TIFArbitrary then ivForm ivVar else ivForm ivSym
                 in IdxVal lo hi form
              _ -> ivVar
      ExpCondNode _ _ tE fE _ ->
        let it = evalIdxExp env tE
            if_ = evalIdxExp env fE
         in IdxVal (min <$> ivLo it <*> ivLo if_) (max <$> ivHi it <*> ivHi if_) TIFArbitrary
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
        | isPlusOneOrMin loSym hiSym && isThreadOwnedOrLin (ivForm loIv) =
            let hiPlus1 = case (ivHi loIv, ivHiBound) of
                  (Just a, Just b) -> Just (min a b)
                  (Just a, Nothing) -> Just a
                  (Nothing, Just b) -> Just b
                  (Nothing, Nothing) -> Nothing
             in (ivForm loIv, ivLo loIv, hiPlus1)
        | otherwise = (TIFRangeOf k, ivLo loIv, ivHiBound)
      ivVal = IdxVal loB hiB form
      env1 =
        env
          { aeIdxVars = Map.insert k ivVal (aeIdxVars env),
            aeSymInts = Map.insert k (SIVar k) (aeSymInts env)
          }
      pred' = case (form, ivHi hiIv) of
        (TIFGlobalTid, Just h) | h <= 1 -> refinePred (aePred env1) TPSingleThread
        (TIFGridStrided, Just h) | h <= 1 -> refinePred (aePred env1) TPSingleThread
        (TIFGlobalTid, Just h)
          | Just bDim <- sohKnownBlockDimX (aeHints env1),
            h <= fromIntegral bDim ->
              refinePred (aePred env1) TPBlock0Only
        (TIFGridStrided, Just h)
          | Just bDim <- sohKnownBlockDimX (aeHints env1),
            h <= fromIntegral bDim ->
              refinePred (aePred env1) TPBlock0Only
        (TIFThreadIdxX, Just h) | h <= 1 -> refinePred (aePred env1) TPBlockLead
        (TIFBlockStrided, Just h) | h <= 1 -> refinePred (aePred env1) TPBlockLead
        _ -> aePred env1
   in env1 {aePred = pred'}
  where
    isThreadOwnedOrLin = \case
      TIFLinear _ _ f -> isThreadOwnedForm f
      f -> isThreadOwnedForm f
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
  (PBPingPong id1 p1 bA1 _ bB1 _ sp1, PBPingPong id2 p2 bA2 _ bB2 _ _)
    | id1 == id2 && p1 == p2 -> True
    | id1 == id2 && p1 /= p2 -> sp1 /= maxBound
    | otherwise ->
        basesMayAlias hints bA1 bA2
          || basesMayAlias hints bA1 bB2
          || basesMayAlias hints bB1 bA2
          || basesMayAlias hints bB1 bB2
  (PBPingPong _ _ bA _ bB _ _, other) ->
    basesMayAlias hints bA other || basesMayAlias hints bB other
  (other, PBPingPong _ _ bA _ bB _ _) ->
    basesMayAlias hints other bA || basesMayAlias hints other bB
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
  | otherwise = case (meBase u, meBase v) of
      (PBPingPong id1 p1 _ _ _ _ sp1, PBPingPong id2 p2 _ _ _ _ _)
        | id1 == id2 && p1 /= p2 ->
            if sp1 == maxBound
              then False
              else case (meByteLo u, meByteHi u, meByteLo v, meByteHi v) of
                (Just l1, Just h1, Just l2, Just h2)
                  | l1 >= 0 && h1 <= sp1 && l2 >= 0 && h2 <= sp1 -> False
                _ -> True
        | id1 == id2 && p1 == p2 -> rangesOverlap u v
        | otherwise ->
            any (\u' -> any (eventsMayOverlap hints u') (expandPP v)) (expandPP u)
      (PBPingPong {}, _) ->
        any (\u' -> eventsMayOverlap hints u' v) (expandPP u)
      (_, PBPingPong {}) ->
        any (\v' -> eventsMayOverlap hints u v') (expandPP v)
      _ -> rangesOverlap u v
  where
    rangesOverlap a b
      | meBase a == meBase b,
        Just hi1 <- meByteHi a,
        Just lo2 <- meByteLo b,
        hi1 <= lo2 =
          False
      | meBase a == meBase b,
        Just hi2 <- meByteHi b,
        Just lo1 <- meByteLo a,
        hi2 <= lo1 =
          False
      | otherwise = True

    expandPP ev = case meBase ev of
      PBPingPong _ _ bA oA bB oB _ ->
        [ ev {meBase = bA, meByteLo = (+ oA) <$> meByteLo ev, meByteHi = (+ oA) <$> meByteHi ev},
          ev {meBase = bB, meByteLo = (+ oB) <$> meByteLo ev, meByteHi = (+ oB) <$> meByteHi ev}
        ]
      _ -> [ev]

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
  | isSingleBlockGrid hints && sohKnownBlockDimX hints == Just 1 = Nothing
  -- Same-thread index ownership check on the exact same base
  | meBase u == meBase v && sameThreadAccess hints u v = Nothing
  -- Shared memory arena overlap is always intra-block
  | isSharedBase (meBase u) && isSharedBase (meBase v) =
      if sohKnownBlockDimX hints == Just 1 then Nothing else Just SyncBlock
  -- Both strictly in block 0, or known 1-block grid
  | isSingleBlockGrid hints || (isBlock0Pred (meThreadPred u) && isBlock0Pred (meThreadPred v)) =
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
                  singleBlock = isSingleBlockGrid h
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
      singleBlock = isSingleBlockGrid hints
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

varFreeInBlock :: VarKey -> Block m e -> Bool
varFreeInBlock vk = varFreeInList vk . toList

varFreeInList :: VarKey -> [ScopeItem m e] -> Bool
varFreeInList _ [] = False
varFreeInList vk (it : rest) =
  varFreeInItem vk it || (not (Set.member vk (itemDefinedVars it)) && varFreeInList vk rest)

varFreeInItem :: VarKey -> ScopeItem m e -> Bool
varFreeInItem vk = \case
  ItemStm stm -> case stm of
    StmLetM _ _ rhs -> Set.member vk (emFreeVars (expMeta rhs))
    StmEffectVal _ _ args _ -> hargsHasFreeVar vk args
    StmEffectUnit _ args _ -> hargsHasFreeVar vk args
    StmNewRef _ mbE -> maybe False (Set.member vk . emFreeVars . expMeta) mbE
    StmReadRef _ _ -> False
    StmWriteRef _ e -> Set.member vk (emFreeVars (expMeta e))
    StmIf c t f -> Set.member vk (emFreeVars (expMeta c)) || varFreeInBlock vk t || varFreeInBlock vk f
    StmWhile c _ b -> Set.member vk (emFreeVars (expMeta c)) || varFreeInBlock vk b
    StmRange _ lo hi iv b ->
      Set.member vk (emFreeVars (expMeta lo))
        || Set.member vk (emFreeVars (expMeta hi))
        || (vk /= vidKey iv && varFreeInBlock vk b)
    StmSwitch tag cs defB ->
      Set.member vk (emFreeVars (expMeta tag))
        || varFreeInBlock vk defB
        || any (varFreeInBlock vk . snd) cs
    StmComputedGoto initE arms ->
      Set.member vk (emFreeVars (expMeta initE)) || any (varFreeInProgTree vk) arms
    StmCUDAAsk {} -> False
    StmSync {} -> False
    StmFixCall _ _ args -> hargsHasFreeVar vk args
  ItemWithRefPtr _ vid b -> vk /= vidKey vid && varFreeInBlock vk b
  ItemWithString _ vid b -> vk /= vidKey vid && varFreeInBlock vk b
  ItemWithSharedArray _ vid b -> vk /= vidKey vid && varFreeInBlock vk b
  ItemWithStackBytes _ vid b -> vk /= vidKey vid && varFreeInBlock vk b
  ItemOptimalGang _ b2 b4 b8 b16 b32 -> any (varFreeInBlock vk) [b2, b4, b8, b16, b32]
  where
    hargsHasFreeVar :: VarKey -> HArgs (CSEExp e) ts -> Bool
    hargsHasFreeVar _ HNil = False
    hargsHasFreeVar k (HCons e xs) = Set.member k (emFreeVars (expMeta e)) || hargsHasFreeVar k xs

    varFreeInProgTree :: VarKey -> ProgTree m e (CSEExp e a) -> Bool
    varFreeInProgTree k = \case
      ProgLinear b ret -> varFreeInBlock k b || (not (Set.member k (blockAllDefinedVars b)) && Set.member k (emFreeVars (expMeta ret)))
      ProgOptimalGang _ b2 b4 b8 b16 b32 -> any (varFreeInProgTree k) [b2, b4, b8, b16, b32]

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

blockRefAccesses :: Block m e -> (Set.Set RefKey, Set.Set RefKey)
blockRefAccesses = foldl' (\acc it -> unionPairs acc (itemRefAccesses it)) (Set.empty, Set.empty)
  where
    unionPairs (r1, w1) (r2, w2) = (Set.union r1 r2, Set.union w1 w2)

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

blockHasSyncWith :: AnaEnv -> Block m e -> Bool
blockHasSyncWith env = any (itemHasSyncWith env)

itemHasSyncWith :: AnaEnv -> ScopeItem m e -> Bool
itemHasSyncWith env = \case
  ItemStm stm -> case stm of
    StmSync {} -> True
    StmIf _ t f -> blockHasSyncWith env t || blockHasSyncWith env f
    StmWhile _ _ b -> blockHasSyncWith env b
    StmRange _ _ _ _ b -> blockHasSyncWith env b
    StmSwitch _ cs defB -> blockHasSyncWith env defB || any (blockHasSyncWith env . snd) cs
    StmComputedGoto {} -> True
    StmFixCall _ mfd _ -> isOpaqueFixCall env mfd
    _ -> False
  ItemWithRefPtr _ _ b -> blockHasSyncWith env b
  ItemWithString _ _ b -> blockHasSyncWith env b
  ItemWithSharedArray _ _ b -> blockHasSyncWith env b
  ItemWithStackBytes _ _ b -> blockHasSyncWith env b
  ItemOptimalGang _ b2 b4 b8 b16 b32 -> any (blockHasSyncWith env) [b2, b4, b8, b16, b32]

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

blockAllDefinedVars :: Block m e -> Set.Set VarKey
blockAllDefinedVars = foldl' (\acc it -> Set.union acc (itemAllDefinedVars it)) Set.empty

itemAllDefinedVars :: ScopeItem m e -> Set.Set VarKey
itemAllDefinedVars = \case
  it@(ItemStm stm) -> case stm of
    StmIf _ t f -> Set.union (blockAllDefinedVars t) (blockAllDefinedVars f)
    StmWhile _ _ b -> blockAllDefinedVars b
    StmRange _ _ _ iv b -> Set.insert (vidKey iv) (blockAllDefinedVars b)
    StmSwitch _ cs defB ->
      foldl' (\acc (_, b) -> Set.union acc (blockAllDefinedVars b)) (blockAllDefinedVars defB) cs
    _ -> itemDefinedVars it
  ItemWithRefPtr _ vid b -> Set.insert (vidKey vid) (blockAllDefinedVars b)
  ItemWithString _ vid b -> Set.insert (vidKey vid) (blockAllDefinedVars b)
  ItemWithSharedArray _ vid b -> Set.insert (vidKey vid) (blockAllDefinedVars b)
  ItemWithStackBytes _ vid b -> Set.insert (vidKey vid) (blockAllDefinedVars b)
  ItemOptimalGang _ b2 b4 b8 b16 b32 ->
    Set.unions (map blockAllDefinedVars [b2, b4, b8, b16, b32])

--------------------------------------------------------------------------------
-- Phase B0: Identical-Guard Coalescing & Redundant Nested Guard Flattening
--------------------------------------------------------------------------------

data GuardKey
  = GKVar !VarKey
  | GKSym !SymBool
  deriving stock (Eq, Ord)

symIntIsExact :: SymInt -> Bool
symIntIsExact = \case
  SIConst _ -> True
  SIVar _ -> True
  SICUDAField _ -> True
  SIGlobalTid -> True
  SIGlobalThreads -> True
  SIChunkLo a -> symIntIsExact a
  SIChunkHi a -> symIntIsExact a
  SIIndicator b -> symBoolIsExact b
  SIAdd a b -> symIntIsExact a && symIntIsExact b
  SISub a b -> symIntIsExact a && symIntIsExact b
  SIMul a b -> symIntIsExact a && symIntIsExact b
  SIQuot a b -> symIntIsExact a && symIntIsExact b
  SIRem a b -> symIntIsExact a && symIntIsExact b
  SIMin a b -> symIntIsExact a && symIntIsExact b
  SIMax a b -> symIntIsExact a && symIntIsExact b
  SIOther -> False

symBoolIsExact :: SymBool -> Bool
symBoolIsExact = \case
  SBConst _ -> True
  SBLt mvA a mvB b -> opExact mvA a && opExact mvB b
  SBLe mvA a mvB b -> opExact mvA a && opExact mvB b
  SBEq mvA a mvB b -> opExact mvA a && opExact mvB b
  SBNe mvA a mvB b -> opExact mvA a && opExact mvB b
  SBAnd a b -> symBoolIsExact a && symBoolIsExact b
  SBOr a b -> symBoolIsExact a && symBoolIsExact b
  SBNot a -> symBoolIsExact a
  SBOther -> False
  where
    opExact mv si = symIntIsExact si || maybe False (const True) mv

toppedSymInt :: SymInt -> Topped SymInt
toppedSymInt si = if symIntIsExact si then Exact si else Top

toppedSymBool :: SymBool -> Topped SymBool
toppedSymBool sb = if symBoolIsExact sb then Exact sb else Top

guardKeysOf :: AnaEnv -> CSEExp e Bool -> Set.Set GuardKey
guardKeysOf env condE
  | emHasTrapOrFix (expMeta condE) = Set.empty
  | otherwise =
      let sVar = maybe Set.empty (Set.singleton . GKVar) (varKeyOfExp condE)
          sSym = case toppedSymBool (evalSymBool env condE) of
            Exact (SBConst _) -> Set.empty
            Exact sb -> Set.singleton (GKSym sb)
            Top -> Set.empty
       in Set.union sVar sSym

samePureGuard :: AnaEnv -> CSEExp e Bool -> AnaEnv -> CSEExp e Bool -> Bool
samePureGuard env1 c1 env2 c2 =
  let k1 = guardKeysOf env1 c1
      k2 = guardKeysOf env2 c2
   in not (Set.null k1) && not (Set.disjoint k1 k2)

-- | Merge adjacent identical-guard @StmIf@ statements (hoisting intervening pure
-- non-trapping @StmLetM@ bindings) and flatten redundant nested identical guards.
mergeGuardsBlock :: forall m e. SyncOptHints -> Block m e -> Block m e
mergeGuardsBlock hints blk0 =
  let env0 = initAnaEnv hints blk0
   in snd (mergeInBlock env0 Set.empty blk0)
  where
    mergeInBlock :: AnaEnv -> Set.Set GuardKey -> Block m e -> (AnaEnv, Block m e)
    mergeInBlock env active blk =
      let (env', items') = mergeList env active (toList blk)
       in (env', Seq.fromList items')

    mergeList :: AnaEnv -> Set.Set GuardKey -> [ScopeItem m e] -> (AnaEnv, [ScopeItem m e])
    mergeList env _ [] = (env, [])
    mergeList env active (it : rest) = case it of
      ItemStm (StmIf c t f)
        | let gks = guardKeysOf env c,
          not (Set.null gks),
          not (Set.disjoint gks active) ->
            -- Redundant nested identical guard: condition is provably True here.
            let (envT, t') = mergeInBlock env active t
                (envRest, rest') = mergeList envT active rest
             in (envRest, toList t' ++ rest')
        | Seq.null f,
          let gks = guardKeysOf env c,
          not (Set.null gks) ->
            let activeIn = Set.union active gks
                envIn = refineByCond env True c
                (_, t1') = mergeInBlock envIn activeIn t
                envAfter1 = clearWrittenRefConsts (snd (blockRefAccesses t1')) env
                (envMerged, hoistedLets, mergedBody, afterRest) =
                  absorbMatchingIfs env c gks activeIn envAfter1 (blockAllDefinedVars t1') t1' rest
                (envEnd, rest') = mergeList envMerged active afterRest
             in (envEnd, hoistedLets ++ [ItemStm (StmIf c mergedBody Seq.empty)] ++ rest')
      _ ->
        let (envNext, it') = mergeChild env active it
            (envEnd, rest') = mergeList envNext active rest
         in (envEnd, it' : rest')

    absorbMatchingIfs ::
      AnaEnv ->
      CSEExp e Bool ->
      Set.Set GuardKey ->
      Set.Set GuardKey ->
      AnaEnv ->
      Set.Set VarKey ->
      Block m e ->
      [ScopeItem m e] ->
      (AnaEnv, [ScopeItem m e], Block m e, [ScopeItem m e])
    absorbMatchingIfs envBase c1 gks1 activeIn curEnv defsSoFar accT rest =
      case splitPureLets curEnv defsSoFar [] rest of
        Just (scanEnv, lets, ItemStm (StmIf c2 t2 f2), after2)
          | Seq.null f2,
            not (Set.disjoint gks1 (guardKeysOf scanEnv c2)) ->
              let (_, t2') = mergeInBlock (refineByCond scanEnv True c1) activeIn t2
                  accT' = accT <> t2'
                  defs' = Set.union defsSoFar (blockAllDefinedVars t2')
                  nextEnv = clearWrittenRefConsts (snd (blockRefAccesses t2')) scanEnv
                  (envFinal, moreLets, bodyFinal, remRest) =
                    absorbMatchingIfs envBase c1 gks1 activeIn nextEnv defs' accT' after2
               in (envFinal, lets ++ moreLets, bodyFinal, remRest)
        _ -> (curEnv, [], accT, rest)

    splitPureLets ::
      AnaEnv ->
      Set.Set VarKey ->
      [ScopeItem m e] ->
      [ScopeItem m e] ->
      Maybe (AnaEnv, [ScopeItem m e], ScopeItem m e, [ScopeItem m e])
    splitPureLets _ _ _ [] = Nothing
    splitPureLets scanEnv defsSoFar revLets (x : xs) = case x of
      ItemStm (StmLetM vid _ rhs)
        | not (emHasTrapOrFix (expMeta rhs)),
          Set.disjoint (emFreeVars (expMeta rhs)) defsSoFar ->
            splitPureLets (bindPureVar scanEnv vid rhs) defsSoFar (x : revLets) xs
      ItemStm StmIf {} -> Just (scanEnv, reverse revLets, x, xs)
      _ -> Nothing

    mergeChild :: AnaEnv -> Set.Set GuardKey -> ScopeItem m e -> (AnaEnv, ScopeItem m e)
    mergeChild env active it = case it of
      ItemStm stm -> case stm of
        StmLetM vid _ rhs -> (bindPureVar env vid rhs, it)
        StmEffectVal vid eff args _ -> (bindEffectVal env vid eff args, it)
        StmNewRef ref mbInit -> (updateRefConstInt env ref mbInit, it)
        StmReadRef vid ref -> (bindReadRefVar env vid ref, it)
        StmWriteRef ref valE -> (updateRefConstInt env ref (Just valE), it)
        StmIf c t f ->
          let gks = guardKeysOf env c
              (_, t') = mergeInBlock (refineByCond env True c) (Set.union active gks) t
              (_, f') = mergeInBlock (refineByCond env False c) active f
              env' = clearWrittenRefConsts (Set.union (snd (blockRefAccesses t')) (snd (blockRefAccesses f'))) env
           in (env', ItemStm (StmIf c t' f'))
        StmWhile c r b ->
          let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
              (_, b') = mergeInBlock envCleared active b
           in (envCleared, ItemStm (StmWhile c r b'))
        StmRange h lo hi iv b ->
          let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
              envB = bindRangeVar envCleared lo hi iv
              (_, b') = mergeInBlock envB active b
           in (envCleared, ItemStm (StmRange h lo hi iv b'))
        StmSwitch tag cs defB ->
          let wrs = Set.unions (snd (blockRefAccesses defB) : [snd (blockRefAccesses b) | (_, b) <- cs])
              env' = clearWrittenRefConsts wrs env
              (_, defB') = mergeInBlock env active defB
              cs' = [(k, snd (mergeInBlock env active b)) | (k, b) <- cs]
           in (env', ItemStm (StmSwitch tag cs' defB'))
        StmComputedGoto {} -> (env {aeRefConstInts = Map.empty}, it)
        _ -> (env, it)
      ItemWithRefPtr r vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, b') = mergeInBlock envIn active b
         in (exitTransparentScope env (vidKey vid) envOut, ItemWithRefPtr r vid b')
      ItemWithString s vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, b') = mergeInBlock envIn active b
         in (exitTransparentScope env (vidKey vid) envOut, ItemWithString s vid b')
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
            (envOut, b') = mergeInBlock envIn active b
         in (exitTransparentScope env (vidKey vid) envOut, ItemWithSharedArray pn vid b')
      ItemWithStackBytes nb vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, b') = mergeInBlock envIn active b
         in (exitTransparentScope env (vidKey vid) envOut, ItemWithStackBytes nb vid b')
      ItemOptimalGang tr b2 b4 b8 b16 b32 ->
        let bs = [b2, b4, b8, b16, b32]
            env' = clearWrittenRefConsts (Set.unions (map (snd . blockRefAccesses) bs)) env
         in ( env',
              ItemOptimalGang
                tr
                (snd (mergeInBlock env active b2))
                (snd (mergeInBlock env active b4))
                (snd (mergeInBlock env active b8))
                (snd (mergeInBlock env active b16))
                (snd (mergeInBlock env active b32))
            )

--------------------------------------------------------------------------------
-- Phase B0.5: General Lead-Thread Serial Loop Collapse
--------------------------------------------------------------------------------

-- | Collapse @StmWhile@/@StmRange@ loops that contain internal barriers when
-- all memory writes are guarded by a single loop-invariant lead-thread guard,
-- all non-guarded control/ref expressions are thread-uniform, no collective/
-- opaque/shared-memory operations appear, and all written local refs are dead
-- after the loop. Wraps the barrier-free loop inside @if (leadGuard)@ framed
-- by a leading and trailing barrier (which Phase C+D eliminates if unneeded).
collapseLeadLoopsBlock :: forall m e. SyncOptHints -> Bool -> Block m e -> Block m e
collapseLeadLoopsBlock hints _isRoot blk0 =
  let env0 = initAnaEnv hints blk0
      nonUBlock0 = Set.fromList [VarCUDAField 6, VarCUDAField 7, VarCUDAField 8]
      nonUGrid0 = Set.fromList [VarCUDAField 0, VarCUDAField 1, VarCUDAField 2, VarCUDAField 6, VarCUDAField 7, VarCUDAField 8]
      (_, _, _, _, _, blk') = collapseBlock env0 nonUBlock0 nonUGrid0 Set.empty Set.empty Set.empty blk0
   in blk'
  where
    collapseBlock ::
      AnaEnv ->
      Set.Set VarKey ->
      Set.Set VarKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      Block m e ->
      (AnaEnv, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, Block m e)
    collapseBlock env nuB nuG nurB nurG liveAfter blk =
      let itemList = toList blk
          suffixLives =
            case scanr (\x acc -> Set.union (fst (itemRefAccesses x)) acc) liveAfter itemList of
              (_ : tl) -> tl
              [] -> []
          (env', nuB', nuG', nurB', nurG', items') =
            collapseList env nuB nuG nurB nurG (zip itemList suffixLives)
       in (env', nuB', nuG', nurB', nurG', Seq.fromList items')

    collapseList ::
      AnaEnv ->
      Set.Set VarKey ->
      Set.Set VarKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      [(ScopeItem m e, Set.Set RefKey)] ->
      (AnaEnv, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [ScopeItem m e])
    collapseList env nuB nuG nurB nurG [] = (env, nuB, nuG, nurB, nurG, [])
    collapseList env nuB nuG nurB nurG items@((it, restLive) : rest) =
      case tryCollapseLeadLoop env nuB nuG nurB nurG items of
        Just (collapsedItems, remItems) ->
          let (envAfter, _) = foldl' (\(eA, _) x -> collectItemEvents eA x) (env, []) collapsedItems
              (envEnd, nuB', nuG', nurB', nurG', rem') = collapseList envAfter nuB nuG nurB nurG remItems
           in (envEnd, nuB', nuG', nurB', nurG', collapsedItems ++ rem')
        Nothing ->
          let (envNext, nuB', nuG', nurB', nurG', it') =
                collapseChild env nuB nuG nurB nurG restLive it
              (envEnd, nuB'', nuG'', nurB'', nurG'', rest') = collapseList envNext nuB' nuG' nurB' nurG' rest
           in (envEnd, nuB'', nuG'', nurB'', nurG'', it' : rest')

    tryCollapseLeadLoop ::
      AnaEnv ->
      Set.Set VarKey ->
      Set.Set VarKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      [(ScopeItem m e, Set.Set RefKey)] ->
      Maybe ([ScopeItem m e], [(ScopeItem m e, Set.Set RefKey)])
    tryCollapseLeadLoop env nuB nuG nurB nurG items = do
      -- Optionally gather immediately preceding StmNewRef items before a loop
      let (preRefPairs, afterPre) = span (isNewRefItem . fst) items
          preRefs = map fst preRefPairs
      (loopItem, body, liveAfterLoop, remItems) <- case afterPre of
        ((li@(ItemStm (StmWhile _ _ b)), liveAft) : rs) | blockHasSync b -> Just (li, b, liveAft, rs)
        ((li@(ItemStm (StmRange _ _ _ _ b)), liveAft) : rs) | blockHasSync b -> Just (li, b, liveAft, rs)
        _ -> Nothing
      -- Only absorb preRefs that are dead after the loop; leave others outside
      let (keptOutside, absorbedPre) =
            span (\rIt -> not (Set.disjoint (snd (itemRefAccesses rIt)) liveAfterLoop)) preRefs
      -- Ensure loopItem + absorbedPre write only local refs dead after the loop
      let writtenRefs = Set.unions (snd (itemRefAccesses loopItem) : map (snd . itemRefAccesses) absorbedPre)
      if not (Set.disjoint writtenRefs liveAfterLoop)
        then Nothing
        else pure ()
      if not (all isLocalRefKey (Set.toList writtenRefs))
        then Nothing
        else pure ()
      -- Collect max sync scope and ensure no forbidden ops inside body
      (maxSk, mkSync) <- inspectLoopSyncsAndSafety body
      let nu = if maxSk == SyncGrid then nuG else nuB
          nur = if maxSk == SyncGrid then nurG else nurB
      -- Check preRefs init expressions are uniform
      if not (all (newRefIsUniform nu) absorbedPre)
        then Nothing
        else pure ()
      -- Find a candidate loop-invariant lead-thread guard inside body
      let bodyDefs = blockAllDefinedVars body
      (leadC, mkIf) <- findLeadGuard env maxSk bodyDefs body
      -- Verify loop headers and body are uniform outside samePureGuard leadC
      let envCleared = clearWrittenRefConsts (snd (blockRefAccesses body)) env
      if not (checkLoopItemUniform envCleared nu nur leadC loopItem)
        then Nothing
        else pure ()
      let bodyStripped = stripSyncsItem loopItem
          wrapped = mkIf leadC (Seq.fromList (absorbedPre ++ [bodyStripped])) Seq.empty
       in Just (keptOutside ++ [mkSync maxSk, wrapped, mkSync maxSk], remItems)

    isNewRefItem :: ScopeItem m e -> Bool
    isNewRefItem (ItemStm (StmNewRef {})) = True
    isNewRefItem _ = False

    isLocalRefKey :: RefKey -> Bool
    isLocalRefKey (RefLocal _) = True
    isLocalRefKey _ = False

    newRefIsUniform :: Set.Set VarKey -> ScopeItem m e -> Bool
    newRefIsUniform nu = \case
      ItemStm (StmNewRef _ Nothing) -> True
      ItemStm (StmNewRef _ (Just e)) -> Set.disjoint (emFreeVars (expMeta e)) nu
      _ -> False

    inspectLoopSyncsAndSafety :: Block m e -> Maybe (SyncKind, SyncKind -> ScopeItem m e)
    inspectLoopSyncsAndSafety blk = case goBlock blk Nothing of
      Just (Just res) -> Just res
      _ -> Nothing
      where
        goBlock ::
          Block m e ->
          Maybe (SyncKind, SyncKind -> ScopeItem m e) ->
          Maybe (Maybe (SyncKind, SyncKind -> ScopeItem m e))
        goBlock b acc = foldlM' goItem acc (toList b)
        goItem ::
          Maybe (SyncKind, SyncKind -> ScopeItem m e) ->
          ScopeItem m e ->
          Maybe (Maybe (SyncKind, SyncKind -> ScopeItem m e))
        goItem acc = \case
          ItemStm stm -> case stm of
            StmSync sk ->
              let eff = effectiveSyncKind sk
                  mkS k = ItemStm (StmSync k)
                  acc' = case acc of
                    Nothing -> Just (eff, mkS)
                    Just (prev, mk) -> Just (max prev eff, mk)
               in Just acc'
            StmEffectVal _ EffWarp _ _ -> Nothing
            StmEffectUnit EffWarp _ _ -> Nothing
            StmEffectVal _ EffOpaque _ _ -> Nothing
            StmEffectUnit EffOpaque _ _ -> Nothing
            StmEffectVal _ EffAlloc _ _ -> Nothing
            StmEffectUnit EffAlloc _ _ -> Nothing
            StmEffectVal _ (EffFree _) _ _ -> Nothing
            StmEffectUnit (EffFree _) _ _ -> Nothing
            StmComputedGoto {} -> Nothing
            StmFixCall {} -> Nothing
            StmIf _ t f -> goBlock t acc >>= goBlock f
            StmWhile _ _ b -> goBlock b acc
            StmRange _ _ _ _ b -> goBlock b acc
            StmSwitch _ cs defB -> goBlock defB acc >>= \a -> foldlM' (\a' (_, cb) -> goBlock cb a') a cs
            _ -> Just acc
          ItemWithSharedArray {} -> Nothing
          ItemWithRefPtr {} -> Nothing
          ItemWithString {} -> Nothing
          ItemWithStackBytes {} -> Nothing
          ItemOptimalGang {} -> Nothing

    findLeadGuard ::
      AnaEnv ->
      SyncKind ->
      Set.Set VarKey ->
      Block m e ->
      Maybe (CSEExp e Bool, CSEExp e Bool -> Block m e -> Block m e -> ScopeItem m e)
    findLeadGuard env maxSk bodyDefs = goBlk
      where
        goBlk b = firstJust (map goIt (toList b))
        goIt = \case
          ItemStm (StmIf c t f)
            | Seq.null f,
              not (emHasTrapOrFix (expMeta c)),
              Set.disjoint (emFreeVars (expMeta c)) bodyDefs,
              not (Set.null (guardKeysOf env c)),
              let pTrue = aePred (refineByCond env True c),
              if maxSk == SyncGrid
                then pTrue == TPSingleThread
                else pTrue == TPSingleThread || pTrue == TPBlockLead ->
                  Just (c, \cond tb fb -> ItemStm (StmIf cond tb fb))
            | otherwise -> firstJust [goBlk t, goBlk f]
          ItemStm (StmWhile _ _ b) -> goBlk b
          ItemStm (StmRange _ _ _ _ b) -> goBlk b
          ItemStm (StmSwitch _ cs defB) -> firstJust (goBlk defB : map (goBlk . snd) cs)
          _ -> Nothing

        firstJust [] = Nothing
        firstJust (Just x : _) = Just x
        firstJust (Nothing : xs) = firstJust xs

    checkLoopItemUniform ::
      AnaEnv ->
      Set.Set VarKey ->
      Set.Set RefKey ->
      CSEExp e Bool ->
      ScopeItem m e ->
      Bool
    checkLoopItemUniform env nu0 nur0 leadC = \case
      ItemStm (StmWhile cond condRef body) ->
        Set.disjoint (emFreeVars (expMeta cond)) nu0
          && not (Set.member (cseRefKey condRef) nur0)
          && isJust (checkBlockUniform env nu0 nur0 body)
      ItemStm (StmRange _ lo hi _ body) ->
        Set.disjoint (emFreeVars (expMeta lo)) nu0
          && Set.disjoint (emFreeVars (expMeta hi)) nu0
          && isJust (checkBlockUniform env nu0 nur0 body)
      _ -> False
      where
        isJust (Just _) = True
        isJust Nothing = False

        checkBlockUniform ::
          AnaEnv ->
          Set.Set VarKey ->
          Set.Set RefKey ->
          Block m e ->
          Maybe (AnaEnv, Set.Set VarKey, Set.Set RefKey)
        checkBlockUniform e0 nu nur = foldlM' checkIt (e0, nu, nur) . toList

        checkIt (e, nu, nur) = \case
          ItemStm stm -> case stm of
            StmLetM vid _ rhs ->
              let nu' = if Set.disjoint (emFreeVars (expMeta rhs)) nu then nu else Set.insert (vidKey vid) nu
               in Just (bindPureVar e vid rhs, nu', nur)
            StmEffectVal vid eff args _ -> case eff of
              EffNone ->
                let nu' = if Set.disjoint (hargsFreeVars args) nu then nu else Set.insert (vidKey vid) nu
                 in Just (bindEffectVal e vid eff args, nu', nur)
              EffMem ops | all (\op -> amoKind op == MARead) ops ->
                let nu' = if Set.disjoint (hargsFreeVars args) nu then nu else Set.insert (vidKey vid) nu
                 in Just (bindEffectVal e vid eff args, nu', nur)
              _ -> Nothing
            StmEffectUnit eff _ _ -> case eff of
              EffNone -> Just (e, nu, nur)
              EffMem ops | all (\op -> amoKind op == MARead) ops -> Just (e, nu, nur)
              _ -> Nothing
            StmNewRef r mbInit ->
              case mbInit of
                Nothing -> Just (updateRefConstInt e r Nothing, nu, nur)
                Just initE
                  | Set.disjoint (emFreeVars (expMeta initE)) nu ->
                      Just (updateRefConstInt e r (Just initE), nu, nur)
                  | otherwise -> Nothing
            StmReadRef vid r ->
              let nu' = if Set.member (cseRefKey r) nur then Set.insert (vidKey vid) nu else nu
               in Just (bindReadRefVar e vid r, nu', nur)
            StmWriteRef r valE
              | Set.disjoint (emFreeVars (expMeta valE)) nu ->
                  Just (updateRefConstInt e r (Just valE), nu, nur)
              | otherwise -> Nothing
            StmIf c t f
              | Seq.null f,
                samePureGuard env leadC e c ->
                  -- Inside lead-thread branch: memory writes allowed; forbid writing outer refs
                  let innerNew = blockNewRefs t
                      innerWr = snd (blockRefAccesses t)
                   in if Set.isSubsetOf innerWr innerNew
                        then Just (e, nu, nur)
                        else Nothing
              | Set.disjoint (emFreeVars (expMeta c)) nu -> do
                  (_, nuT, nurT) <- checkBlockUniform (refineByCond e True c) nu nur t
                  (_, nuF, nurF) <- checkBlockUniform (refineByCond e False c) nu nur f
                  let e' = clearWrittenRefConsts (Set.union (snd (blockRefAccesses t)) (snd (blockRefAccesses f))) e
                  Just (e', Set.union nuT nuF, Set.union nurT nurF)
              | otherwise -> Nothing
            StmWhile c r b
              | Set.disjoint (emFreeVars (expMeta c)) nu,
                not (Set.member (cseRefKey r) nur) -> do
                  let eCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) e
                  (_, nuB', nurB') <- checkBlockUniform eCleared nu nur b
                  if Set.member (cseRefKey r) nurB'
                    then Nothing
                    else Just (eCleared, nuB', nurB')
              | otherwise -> Nothing
            StmRange _ lo hi iv b
              | Set.disjoint (emFreeVars (expMeta lo)) nu,
                Set.disjoint (emFreeVars (expMeta hi)) nu -> do
                  let eCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) e
                      eB = bindRangeVar eCleared lo hi iv
                  (_, nuB', nurB') <- checkBlockUniform eB nu nur b
                  Just (eCleared, nuB', nurB')
              | otherwise -> Nothing
            StmSwitch tag cs defB
              | Set.disjoint (emFreeVars (expMeta tag)) nu -> do
                  (_, nuD, nurD) <- checkBlockUniform e nu nur defB
                  resCs <- mapM (\(_, cb) -> checkBlockUniform e nu nur cb) cs
                  let nuAll = Set.unions (nuD : [n | (_, n, _) <- resCs])
                      nurAll = Set.unions (nurD : [nr | (_, _, nr) <- resCs])
                      wrs = Set.unions (snd (blockRefAccesses defB) : [snd (blockRefAccesses cb) | (_, cb) <- cs])
                  Just (clearWrittenRefConsts wrs e, nuAll, nurAll)
              | otherwise -> Nothing
            StmSync {} -> Just (e, nu, nur)
            StmCUDAAsk {} -> Just (e, nu, nur)
            _ -> Nothing
          _ -> Nothing

    stripSyncsBlock :: Block m e -> Block m e
    stripSyncsBlock = Seq.fromList . concatMap stripSyncsList . toList

    stripSyncsList :: ScopeItem m e -> [ScopeItem m e]
    stripSyncsList = \case
      ItemStm (StmSync {}) -> []
      other -> [stripSyncsItem other]

    stripSyncsItem :: ScopeItem m e -> ScopeItem m e
    stripSyncsItem = \case
      ItemStm stm -> ItemStm $ case stm of
        StmIf c t f -> StmIf c (stripSyncsBlock t) (stripSyncsBlock f)
        StmWhile c r b -> StmWhile c r (stripSyncsBlock b)
        StmRange h lo hi iv b -> StmRange h lo hi iv (stripSyncsBlock b)
        StmSwitch tag cs defB ->
          StmSwitch tag [(k, stripSyncsBlock cb) | (k, cb) <- cs] (stripSyncsBlock defB)
        other -> other
      other -> other

    collapseChild ::
      AnaEnv ->
      Set.Set VarKey ->
      Set.Set VarKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      Set.Set RefKey ->
      ScopeItem m e ->
      (AnaEnv, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, ScopeItem m e)
    collapseChild env nuB nuG nurB nurG liveAfter it = case it of
      ItemStm stm -> case stm of
        StmLetM vid _ rhs ->
          let fvs = emFreeVars (expMeta rhs)
              nuB' = if Set.disjoint fvs nuB then nuB else Set.insert (vidKey vid) nuB
              nuG' = if Set.disjoint fvs nuG then nuG else Set.insert (vidKey vid) nuG
           in (bindPureVar env vid rhs, nuB', nuG', nurB, nurG, it)
        StmEffectVal vid eff args _ ->
          let fvs = hargsFreeVars args
              nuB' = if Set.disjoint fvs nuB then nuB else Set.insert (vidKey vid) nuB
              nuG' = if Set.disjoint fvs nuG then nuG else Set.insert (vidKey vid) nuG
           in (bindEffectVal env vid eff args, nuB', nuG', nurB, nurG, it)
        StmNewRef r mbInit ->
          let fvs = maybe Set.empty (emFreeVars . expMeta) mbInit
              nurB' = if Set.disjoint fvs nuB then nurB else Set.insert (cseRefKey r) nurB
              nurG' = if Set.disjoint fvs nuG then nurG else Set.insert (cseRefKey r) nurG
           in (updateRefConstInt env r mbInit, nuB, nuG, nurB', nurG', it)
        StmReadRef vid r ->
          let nuB' = if Set.member (cseRefKey r) nurB then Set.insert (vidKey vid) nuB else nuB
              nuG' = if Set.member (cseRefKey r) nurG then Set.insert (vidKey vid) nuG else nuG
           in (bindReadRefVar env vid r, nuB', nuG', nurB, nurG, it)
        StmWriteRef r valE ->
          let fvs = emFreeVars (expMeta valE)
              nurB' = if Set.disjoint fvs nuB then nurB else Set.insert (cseRefKey r) nurB
              nurG' = if Set.disjoint fvs nuG then nurG else Set.insert (cseRefKey r) nurG
           in (updateRefConstInt env r (Just valE), nuB, nuG, nurB', nurG', it)
        StmIf c t f ->
          let cFvs = emFreeVars (expMeta c)
              wrs = Set.union (snd (blockRefAccesses t)) (snd (blockRefAccesses f))
              nurB' = if Set.disjoint cFvs nuB then nurB else Set.union nurB wrs
              nurG' = if Set.disjoint cFvs nuG then nurG else Set.union nurG wrs
              (_, _, _, _, _, t') = collapseBlock (refineByCond env True c) nuB nuG nurB' nurG' liveAfter t
              (_, _, _, _, _, f') = collapseBlock (refineByCond env False c) nuB nuG nurB' nurG' liveAfter f
              env' = clearWrittenRefConsts wrs env
           in (env', nuB, nuG, nurB', nurG', ItemStm (StmIf c t' f'))
        StmWhile c r b ->
          let wrs = snd (blockRefAccesses b)
              envCleared = clearWrittenRefConsts wrs env
              innerLive = Set.union liveAfter (fst (blockRefAccesses b))
              (_, _, _, _, _, b') = collapseBlock envCleared nuB nuG nurB nurG innerLive b
           in (envCleared, nuB, nuG, nurB, nurG, ItemStm (StmWhile c r b'))
        StmRange h lo hi iv b ->
          let wrs = snd (blockRefAccesses b)
              envCleared = clearWrittenRefConsts wrs env
              envB = bindRangeVar envCleared lo hi iv
              loHiFvs = Set.union (emFreeVars (expMeta lo)) (emFreeVars (expMeta hi))
              nuB' = if Set.disjoint loHiFvs nuB then nuB else Set.insert (vidKey iv) nuB
              nuG' = if Set.disjoint loHiFvs nuG then nuG else Set.insert (vidKey iv) nuG
              innerLive = Set.union liveAfter (fst (blockRefAccesses b))
              (_, _, _, _, _, b') = collapseBlock envB nuB' nuG' nurB nurG innerLive b
           in (envCleared, nuB, nuG, nurB, nurG, ItemStm (StmRange h lo hi iv b'))
        StmSwitch tag cs defB ->
          let wrs = Set.unions (snd (blockRefAccesses defB) : [snd (blockRefAccesses b) | (_, b) <- cs])
              env' = clearWrittenRefConsts wrs env
              (_, _, _, _, _, defB') = collapseBlock env nuB nuG nurB nurG liveAfter defB
              cs' = [(k, let (_, _, _, _, _, cb') = collapseBlock env nuB nuG nurB nurG liveAfter b in cb') | (k, b) <- cs]
           in (env', nuB, nuG, nurB, nurG, ItemStm (StmSwitch tag cs' defB'))
        StmComputedGoto {} -> (env {aeRefConstInts = Map.empty}, nuB, nuG, nurB, nurG, it)
        _ -> (env, nuB, nuG, nurB, nurG, it)
      ItemWithRefPtr r vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, nuB', nuG', nurB', nurG', b') = collapseBlock envIn nuB nuG nurB nurG liveAfter b
         in (exitTransparentScope env (vidKey vid) envOut, nuB', nuG', nurB', nurG', ItemWithRefPtr r vid b')
      ItemWithString s vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, nuB', nuG', nurB', nurG', b') = collapseBlock envIn nuB nuG nurB nurG liveAfter b
         in (exitTransparentScope env (vidKey vid) envOut, nuB', nuG', nurB', nurG', ItemWithString s vid b')
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
            (envOut, nuB', nuG', nurB', nurG', b') = collapseBlock envIn nuB nuG nurB nurG liveAfter b
         in (exitTransparentScope env (vidKey vid) envOut, nuB', nuG', nurB', nurG', ItemWithSharedArray pn vid b')
      ItemWithStackBytes nb vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, nuB', nuG', nurB', nurG', b') = collapseBlock envIn nuB nuG nurB nurG liveAfter b
         in (exitTransparentScope env (vidKey vid) envOut, nuB', nuG', nurB', nurG', ItemWithStackBytes nb vid b')
      ItemOptimalGang tr b2 b4 b8 b16 b32 ->
        let bs = [b2, b4, b8, b16, b32]
            env' = clearWrittenRefConsts (Set.unions (map (snd . blockRefAccesses) bs)) env
            runB b = let (_, _, _, _, _, b') = collapseBlock env nuB nuG nurB nurG liveAfter b in b'
         in ( env',
              nuB,
              nuG,
              nurB,
              nurG,
              ItemOptimalGang tr (runB b2) (runB b4) (runB b8) (runB b16) (runB b32)
            )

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
          let (accBody', rest') = absorbTrailingConsumers accBody rest
              innerOpt = widenSharedArraysBlock hints (curOff + usedBytes) accBody'
              wrapped = applySharedWrappers wrappers innerOpt
           in (wrapped, rest')

    -- Absorb immediately following non-shared-allocating, non-barrier items up
    -- through the last consumer of a variable defined inside the shared scope
    -- (adds 0 bytes to smem peak and enables Phase B2 load sinking across the
    -- closing boundary of 'ItemWithSharedArray', e.g. block-reduce broadcasts).
    absorbTrailingConsumers :: Block m e -> [ScopeItem m e] -> (Block m e, [ScopeItem m e])
    absorbTrailingConsumers accBody rest =
      let cand = takeWhile (\it -> canCrossForSmemWidening it && itemSmemPeak it == 0) rest
          initDefs = blockAllDefinedVars accBody
          findLastUse _ _ lastHit [] = lastHit
          findLastUse !idx defs lastHit (x : xs) =
            let uses = not (Set.disjoint (itemFreeVars x) defs)
                defs' = if uses then Set.union defs (itemAllDefinedVars x) else defs
                lastHit' = if uses then Just idx else lastHit
             in findLastUse (idx + 1) defs' lastHit' xs
       in case findLastUse (0 :: Int) initDefs Nothing cand of
            Nothing -> (accBody, rest)
            Just lastIdx ->
              let (absorbed, remRest) = splitAt (lastIdx + 1) rest
               in (accBody <> Seq.fromList absorbed, remRest)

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
    StmNewRef ref mbInit ->
      (updateRefConstInt env ref mbInit, [])
    StmReadRef vid ref ->
      (bindReadRefVar env vid ref, [])
    StmWriteRef ref valE ->
      (updateRefConstInt env ref (Just valE), [])
    StmIf cond t f ->
      let envT = refineByCond env True cond
          envF = refineByCond env False cond
          env' = clearWrittenRefConsts (Set.union (snd (blockRefAccesses t)) (snd (blockRefAccesses f))) env
       in (env', collectBlockAllEvents envT t ++ collectBlockAllEvents envF f)
    StmWhile _ _ b ->
      let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
          (pids, ppMap) = detectLoopPingPong envCleared b
          pidSet = IntSet.fromList pids
          envLoop =
            if Map.null ppMap
              then envCleared
              else envCleared {aeLoopPingPong = Map.union ppMap (aeLoopPingPong envCleared)}
          evsRaw = collectBlockAllEvents envLoop b
          evs = if IntSet.null pidSet then evsRaw else concatMap (demotePingPongEvent pidSet) evsRaw
       in (envCleared, evs)
    StmRange _ lo hi iv b ->
      let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
          envB = bindRangeVar envCleared lo hi iv
          (pids, ppMap) = detectLoopPingPong envB b
          pidSet = IntSet.fromList pids
          envLoop =
            if Map.null ppMap
              then envB
              else envB {aeLoopPingPong = Map.union ppMap (aeLoopPingPong envB)}
          evsRaw = collectBlockAllEvents envLoop b
          evs = if IntSet.null pidSet then evsRaw else concatMap (demotePingPongEvent pidSet) evsRaw
       in (envCleared, evs)
    StmSwitch _ cs defB ->
      let wrs = Set.unions (snd (blockRefAccesses defB) : [snd (blockRefAccesses b) | (_, b) <- cs])
          env' = clearWrittenRefConsts wrs env
       in (env', collectBlockAllEvents env defB ++ concatMap (collectBlockAllEvents env . snd) cs)
    StmComputedGoto {} -> (env {aeRefConstInts = Map.empty}, [opaqueEvent])
    StmCUDAAsk {} -> (env, [])
    StmSync {} -> (env, [])
    StmFixCall _ mfd callArgs -> (env, fixCallEvents env mfd callArgs)
  ItemWithRefPtr _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, evs) = collectBlockAllEventsWithEnv envIn b
     in (exitTransparentScope env (vidKey vid) envOut, evs)
  ItemWithString _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, evs) = collectBlockAllEventsWithEnv envIn b
     in (exitTransparentScope env (vidKey vid) envOut, evs)
  ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
    let off0 = aeSmemOff env
        sz = sharedArrayBytes pn (Proxy @a)
        envIn =
          env
            { aeSmemOff = off0 + sz,
              aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
            }
        (envOut, evs) = collectBlockAllEventsWithEnv envIn b
     in (exitTransparentScope env (vidKey vid) envOut, evs)
  ItemWithStackBytes _ vid b ->
    let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, evs) = collectBlockAllEventsWithEnv envIn b
     in (exitTransparentScope env (vidKey vid) envOut, evs)
  ItemOptimalGang _ b2 b4 b8 b16 b32 ->
    let bs = [b2, b4, b8, b16, b32]
        env' = clearWrittenRefConsts (Set.unions (map (snd . blockRefAccesses) bs)) env
     in (env', concatMap (collectBlockAllEvents env) bs)

collectBlockAllEventsWithEnv :: AnaEnv -> Block m e -> (AnaEnv, [MemEvent])
collectBlockAllEventsWithEnv env0 blk = foldl' step (env0, []) blk
  where
    step (env, acc) item =
      let (env', evs) = collectItemEvents env item
       in (env', evs ++ acc)

collectBlockAllEvents :: AnaEnv -> Block m e -> [MemEvent]
collectBlockAllEvents env0 blk = snd (collectBlockAllEventsWithEnv env0 blk)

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
                  | not (Set.member vk (emFreeVars (expMeta cond))) ->
                      let inT = varFreeInBlock vk tBlk
                          inF = varFreeInBlock vk fBlk
                       in if inT && not inF && not (varFreeInList vk after)
                            then Just (midOut ++ [ItemStm (StmIf cond (loadItem Seq.<| tBlk) fBlk)] ++ after)
                            else
                              if inF && not inT && not (varFreeInList vk after)
                                then Just (midOut ++ [ItemStm (StmIf cond tBlk (loadItem Seq.<| fBlk))] ++ after)
                                else continueScan curEnv revMid nxt after
                -- Rule 1b: Sink into a single-thread StmIf inside StmRange when loop body has no aliasing write
                ItemStm (StmRange h lo hi iv bodyBlk)
                  | not (Set.member vk (emFreeVars (expMeta lo))),
                    not (Set.member vk (emFreeVars (expMeta hi))),
                    vk /= vidKey iv,
                    varFreeInBlock vk bodyBlk,
                    not (varFreeInList vk after),
                    let envB = bindRangeVar curEnv lo hi iv
                        bodyWs = collectBlockWrites envB bodyBlk,
                    not (readsAliasAnyWrite readEvs bodyWs),
                    Just bodyBlk' <- sinkIntoSingleThreadIf envB vk loadItem bodyBlk ->
                      Just (midOut ++ [ItemStm (StmRange h lo hi iv bodyBlk')] ++ after)
                _ -> continueScan curEnv revMid nxt after

        continueScan curEnv revMid nxt after
          | varFreeInItem vk nxt = Nothing
          | itemHasSyncWith curEnv nxt = Nothing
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
              aePred (refineByCond curEnv True guard) == TPSingleThread,
              varFreeInBlock vk innerT,
              not (varFreeInList vk rest) ->
                Just (Seq.fromList (reverse revPre ++ [ItemStm (StmIf guard (loadItem Seq.<| innerT) innerF)] ++ rest))
          _
            | itemHasSyncWith curEnv it || varFreeInItem vk it -> Nothing
            | otherwise ->
                let (curEnv', _) = collectItemEvents curEnv it
                 in goB curEnv' (it : revPre) rest

    sinkChildren :: AnaEnv -> [ScopeItem m e] -> (Bool, [ScopeItem m e])
    sinkChildren envStart items0 =
      let -- Forward pass: record (item, envBefore, writesOfItem, isStopBarrier) in O(N)
          stopScope = if isSingleBlockGrid hints then SyncBlock else SyncGrid
          fwd [] _ = []
          fwd (it : rest) curEnv =
            let (envNext, evs) = collectItemEvents curEnv it
                ws = filter (isWriteKind . meKind) evs
                isStop = case it of
                  ItemStm (StmSync sk) -> effectiveSyncKind sk >= stopScope
                  _ -> False
             in (it, curEnv, ws, isStop) : fwd rest envNext
          annotated = fwd items0 envStart
          -- Backward pass: compute suffix writes until next stop-barrier in O(N)
          suffixAfterWs =
            case scanr
              (\(_, _, ws, isStop) acc -> if isStop then [] else ws ++ acc)
              extAfterWrites
              annotated of
              (_ : tl) -> tl
              [] -> []
          goChild [] = (False, [])
          goChild (((it, env, _, _), afterWs) : rest) =
            let (chIt, it') = case it of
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
                (chRest, rest') = goChild rest
             in (chIt || chRest, it' : rest')
       in goChild (zip annotated suffixAfterWs)


--------------------------------------------------------------------------------
-- Phase B3: Hierarchical ASAP + Barrier-Absorbing ALAP Coalescing Scheduler
--------------------------------------------------------------------------------

scopeWeight :: SyncKind -> Int
scopeWeight SyncWarp = 1
scopeWeight SyncBlockSmem = 10
scopeWeight SyncBlock = 10
scopeWeight SyncGrid = 1000

-- | Barrier-bounded boundary memory events for Phase B3:
--   * 'beNoGrid': events not separated from the boundary by a 'SyncGrid'
--   * 'beNoBlock': subset of 'beNoGrid' not separated by a 'SyncBlock' or 'SyncGrid'
data BoundaryEvs = BoundaryEvs
  { beNoGrid :: ![MemEvent],
    beNoBlock :: ![MemEvent]
  }

emptyBoundaryEvs :: BoundaryEvs
emptyBoundaryEvs = BoundaryEvs [] []

opaqueBoundaryEvs :: BoundaryEvs
opaqueBoundaryEvs = BoundaryEvs [opaqueEvent] [opaqueEvent]

unionBoundaryEvs :: BoundaryEvs -> BoundaryEvs -> BoundaryEvs
unionBoundaryEvs a b =
  BoundaryEvs
    { beNoGrid = beNoGrid a ++ beNoGrid b,
      beNoBlock = beNoBlock a ++ beNoBlock b
    }

addBoundaryEvs :: Bool -> [MemEvent] -> BoundaryEvs -> BoundaryEvs
addBoundaryEvs trackGrid evs b =
  BoundaryEvs
    { beNoGrid = if trackGrid then evs ++ beNoGrid b else beNoGrid b,
      beNoBlock = evs ++ beNoBlock b
    }

clearBoundaryBySync :: SyncKind -> BoundaryEvs -> BoundaryEvs
clearBoundaryBySync sk b = case effectiveSyncKind sk of
  SyncGrid -> emptyBoundaryEvs
  SyncBlock -> b {beNoBlock = []}
  SyncBlockSmem -> b {beNoBlock = []}
  SyncWarp -> b

flipBoundaryPingPong :: IntSet.IntSet -> BoundaryEvs -> BoundaryEvs
flipBoundaryPingPong pids b
  | IntSet.null pids = b
  | otherwise =
      let fl ev = ev {meBase = flipPingPongBase pids (meBase ev)}
       in BoundaryEvs (map fl (beNoGrid b)) (map fl (beNoBlock b))

-- | Advance a backward-looking 'BoundaryEvs' forward across a list of items,
-- clearing 'beNoBlock' at unconditional top-level 'SyncBlock' and both at 'SyncGrid'.
advanceBoundaryForward :: AnaEnv -> BoundaryEvs -> [ScopeItem m e] -> (AnaEnv, BoundaryEvs)
advanceBoundaryForward env0 bev0 = foldl' step (env0, bev0)
  where
    trackGrid = not (isSingleBlockGrid (aeHints env0))
    step (env, bev) it = case it of
      ItemStm (StmSync sk) -> (env, clearBoundaryBySync sk bev)
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
            (envOut, bev') = advanceBoundaryForward envIn bev (toList b)
         in (exitTransparentScope env (vidKey vid) envOut, bev')
      ItemWithStackBytes _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, bev') = advanceBoundaryForward envIn bev (toList b)
         in (exitTransparentScope env (vidKey vid) envOut, bev')
      ItemWithRefPtr _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, bev') = advanceBoundaryForward envIn bev (toList b)
         in (exitTransparentScope env (vidKey vid) envOut, bev')
      ItemWithString _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, bev') = advanceBoundaryForward envIn bev (toList b)
         in (exitTransparentScope env (vidKey vid) envOut, bev')
      _ ->
        let (env', evs) = collectItemEvents env it
         in (env', addBoundaryEvs trackGrid evs bev)

-- | Collect forward-looking 'BoundaryEvs' from a sequence of items followed by
-- an external continuation 'BoundaryEvs', stopping 'beNoBlock' at the first
-- unconditional top-level 'SyncBlock'/'SyncGrid' and stopping 'beNoGrid' at
-- the first unconditional top-level 'SyncGrid'.
collectForwardBoundary :: AnaEnv -> [ScopeItem m e] -> BoundaryEvs -> BoundaryEvs
collectForwardBoundary env0 items0 extAfter =
  let initHitG = isSingleBlockGrid (aeHints env0)
      (_, ng, nb, hitG, hitB) = go env0 initHitG False items0
   in BoundaryEvs
        { beNoGrid = if initHitG then [] else ng ++ if hitG then [] else beNoGrid extAfter,
          beNoBlock = nb ++ if hitB then [] else beNoBlock extAfter
        }
  where
    go env hitG hitB [] = (env, [], [], hitG, hitB)
    go env True True _ = (env, [], [], True, True)
    go env hitG hitB (it : rest) = case it of
      ItemStm (StmSync sk) ->
        case effectiveSyncKind sk of
          SyncGrid -> (env, [], [], True, True)
          SyncBlock -> go env hitG True rest
          SyncBlockSmem -> go env hitG True rest
          SyncWarp -> go env hitG hitB rest
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
            (envOut, ng1, nb1, hitG1, hitB1) = go envIn hitG hitB (toList b)
            (envEnd, ng2, nb2, hitG2, hitB2) = go (exitTransparentScope env (vidKey vid) envOut) hitG1 hitB1 rest
         in (envEnd, ng1 ++ ng2, nb1 ++ nb2, hitG2, hitB2)
      ItemWithStackBytes _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, ng1, nb1, hitG1, hitB1) = go envIn hitG hitB (toList b)
            (envEnd, ng2, nb2, hitG2, hitB2) = go (exitTransparentScope env (vidKey vid) envOut) hitG1 hitB1 rest
         in (envEnd, ng1 ++ ng2, nb1 ++ nb2, hitG2, hitB2)
      ItemWithRefPtr _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, ng1, nb1, hitG1, hitB1) = go envIn hitG hitB (toList b)
            (envEnd, ng2, nb2, hitG2, hitB2) = go (exitTransparentScope env (vidKey vid) envOut) hitG1 hitB1 rest
         in (envEnd, ng1 ++ ng2, nb1 ++ nb2, hitG2, hitB2)
      ItemWithString _ vid b ->
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
            (envOut, ng1, nb1, hitG1, hitB1) = go envIn hitG hitB (toList b)
            (envEnd, ng2, nb2, hitG2, hitB2) = go (exitTransparentScope env (vidKey vid) envOut) hitG1 hitB1 rest
         in (envEnd, ng1 ++ ng2, nb1 ++ nb2, hitG2, hitB2)
      _ ->
        let (env', evs) = collectItemEvents env it
            (envEnd, ngRest, nbRest, hitG', hitB') = go env' hitG hitB rest
            ng' = if hitG then ngRest else evs ++ ngRest
            nb' = if hitB then nbRest else evs ++ nbRest
         in (envEnd, ng', nb', hitG', hitB')

coalesceBarriersBlock :: forall m e. SyncOptHints -> Bool -> Block m e -> Block m e
coalesceBarriersBlock hints isRoot blk0 =
  let env0 = initAnaEnv hints blk0
      extEvs = if isRoot then emptyBoundaryEvs else opaqueBoundaryEvs
   in coalesceInBlock env0 extEvs extEvs blk0

coalesceInBlock :: forall m e. AnaEnv -> BoundaryEvs -> BoundaryEvs -> Block m e -> Block m e
coalesceInBlock env0 extBefore extAfter blk0 =
  let -- Step 1: recursively coalesce inside compound children first
      itemsRec = mapRecurse env0 extBefore (toList blk0)
      -- Step 2: partition into straight-line segments split at control/opaque fences
      -- Track barrier-bounded prefix/suffix memory events so boundary sentinels are sound & tight.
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
        StmIf _ t f -> blockHasSyncWith env0 t || blockHasSyncWith env0 f
        StmRange _ _ _ _ b -> blockHasSyncWith env0 b
        StmSwitch _ cs defB -> blockHasSyncWith env0 defB || any (blockHasSyncWith env0 . snd) cs
        _ -> False
      ItemWithRefPtr {} -> True
      ItemWithString {} -> True
      ItemOptimalGang {} -> True
      ItemWithSharedArray _ _ b -> blockHasSyncWith env0 b
      ItemWithStackBytes _ _ b -> blockHasSyncWith env0 b

    mapRecurse :: AnaEnv -> BoundaryEvs -> [ScopeItem m e] -> [ScopeItem m e]
    mapRecurse _ _ [] = []
    mapRecurse env curBef (it : rest)
      | not (itemHasSyncWith env it) =
          let (envNext, curBef') = advanceBoundaryForward env curBef [it]
           in it : mapRecurse envNext curBef' rest
      | otherwise =
          let (envNext, curBef') = advanceBoundaryForward env curBef [it]
              afterEvs = collectForwardBoundary envNext rest extAfter
              it' = case it of
                ItemStm stm -> ItemStm $ case stm of
                  StmIf c t f ->
                    StmIf
                      c
                      (coalesceInBlock (refineByCond env True c) curBef afterEvs t)
                      (coalesceInBlock (refineByCond env False c) curBef afterEvs f)
                  StmWhile c r b ->
                    let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
                        (pids, ppMap) = detectLoopPingPong envCleared b
                        pidSet = IntSet.fromList pids
                        envLoop =
                          if Map.null ppMap
                            then envCleared
                            else envCleared {aeLoopPingPong = Map.union ppMap (aeLoopPingPong envCleared)}
                        (_, loopTail) = advanceBoundaryForward envLoop emptyBoundaryEvs (toList b)
                        loopHead = collectForwardBoundary envLoop (toList b) emptyBoundaryEvs
                        befLoop = unionBoundaryEvs curBef (flipBoundaryPingPong pidSet loopTail)
                        aftLoop = unionBoundaryEvs (flipBoundaryPingPong pidSet loopHead) afterEvs
                     in StmWhile c r (coalesceInBlock envLoop befLoop aftLoop b)
                  StmRange h lo hi iv b ->
                    let envCleared = clearWrittenRefConsts (snd (blockRefAccesses b)) env
                        envB = bindRangeVar envCleared lo hi iv
                        (pids, ppMap) = detectLoopPingPong envB b
                        pidSet = IntSet.fromList pids
                        envLoop =
                          if Map.null ppMap
                            then envB
                            else envB {aeLoopPingPong = Map.union ppMap (aeLoopPingPong envB)}
                        (_, loopTail) = advanceBoundaryForward envLoop emptyBoundaryEvs (toList b)
                        loopHead = collectForwardBoundary envLoop (toList b) emptyBoundaryEvs
                        befLoop = unionBoundaryEvs curBef (flipBoundaryPingPong pidSet loopTail)
                        aftLoop = unionBoundaryEvs (flipBoundaryPingPong pidSet loopHead) afterEvs
                     in StmRange h lo hi iv (coalesceInBlock envLoop befLoop aftLoop b)
                  StmSwitch tag cs defB ->
                    StmSwitch
                      tag
                      [(k, coalesceInBlock env curBef afterEvs b) | (k, b) <- cs]
                      (coalesceInBlock env curBef afterEvs defB)
                  other -> other
                ItemWithRefPtr r vid b ->
                  let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                   in ItemWithRefPtr r vid (coalesceInBlock envIn curBef afterEvs b)
                ItemWithString s vid b ->
                  let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                   in ItemWithString s vid (coalesceInBlock envIn curBef afterEvs b)
                ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b ->
                  let off0 = aeSmemOff env
                      sz = sharedArrayBytes pn (Proxy @a)
                      envIn =
                        env
                          { aeSmemOff = off0 + sz,
                            aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                          }
                   in ItemWithSharedArray pn vid (coalesceInBlock envIn curBef afterEvs b)
                ItemWithStackBytes nb vid b ->
                  let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
                   in ItemWithStackBytes nb vid (coalesceInBlock envIn curBef afterEvs b)
                ItemOptimalGang tr b2 b4 b8 b16 b32 ->
                  ItemOptimalGang
                    tr
                    (coalesceInBlock env curBef afterEvs b2)
                    (coalesceInBlock env curBef afterEvs b4)
                    (coalesceInBlock env curBef afterEvs b8)
                    (coalesceInBlock env curBef afterEvs b16)
                    (coalesceInBlock env curBef afterEvs b32)
           in it' : mapRecurse envNext curBef' rest

    processSegments :: AnaEnv -> BoundaryEvs -> [ScopeItem m e] -> [ScopeItem m e]
    processSegments _ _ [] = []
    processSegments env befEvs xs =
      let (seg, rest) = break isSegFence xs
          (envAfterSeg, befAfterSeg) = advanceBoundaryForward env befEvs seg
          aftEvs = collectForwardBoundary envAfterSeg rest extAfter
          seg' = coalesceSegment env befEvs aftEvs seg
       in case rest of
            [] -> seg'
            (fence : rest') ->
              let (envAfterFence, befAfterFence) = advanceBoundaryForward envAfterSeg befAfterSeg [fence]
               in seg' ++ (fence : processSegments envAfterFence befAfterFence rest')

    isTopSync :: ScopeItem m e -> Maybe SyncKind
    isTopSync (ItemStm (StmSync k)) = Just k
    isTopSync _ = Nothing

    coalesceSegment :: AnaEnv -> BoundaryEvs -> BoundaryEvs -> [ScopeItem m e] -> [ScopeItem m e]
    coalesceSegment env befEvs aftEvs seg =
      let -- Keep leading and trailing top-level barriers verbatim so cross-segment/back-edge
          -- barriers remain visible to Phase C & D.
          (leadSyncs, mid0) = span (\it -> case isTopSync it of Just _ -> True; Nothing -> False) seg
          (revTrailSyncs, revCore) = span (\it -> case isTopSync it of Just _ -> True; Nothing -> False) (reverse mid0)
          core = reverse revCore
          trailSyncs = reverse revTrailSyncs
          syncCount = length [() | ItemStm (StmSync _) <- core]
          -- Leading barriers already separate befEvs from core; trailing barriers separate core from aftEvs.
          befCore = foldl' (\b it -> maybe b (`clearBoundaryBySync` b) (isTopSync it)) befEvs leadSyncs
          aftCore = foldl' (\b it -> maybe b (`clearBoundaryBySync` b) (isTopSync it)) aftEvs trailSyncs
       in if syncCount < 2
            then seg
            else case findMkSync core of
              Nothing -> seg
              Just mkSync ->
                let resCore = scheduleCore env befCore aftCore mkSync core
                 in leadSyncs ++ resCore ++ trailSyncs

    findMkSync :: [ScopeItem m e] -> Maybe (SyncKind -> ScopeItem m e)
    findMkSync [] = Nothing
    findMkSync (ItemStm (StmSync _) : _) = Just (ItemStm . StmSync)
    findMkSync (_ : xs) = findMkSync xs

    boundaryHazardReqs :: BoundaryEvs -> SyncKind -> [MemEvent] -> [SyncKind]
    boundaryHazardReqs bEvs sLimit evs =
      let blockReqs =
            [ min r sLimit
              | u <- beNoBlock bEvs,
                v <- evs,
                Just r <- [hazardScope hints u v]
            ]
          gridReqs =
            [ min r sLimit
              | u <- beNoGrid bEvs,
                v <- evs,
                Just r <- [hazardScope hints u v],
                r == SyncGrid
            ]
       in blockReqs ++ gridReqs

    scheduleCore ::
      AnaEnv ->
      BoundaryEvs ->
      BoundaryEvs ->
      (SyncKind -> ScopeItem m e) ->
      [ScopeItem m e] ->
      [ScopeItem m e]
    scheduleCore env befEvs aftEvs mkSync core =
      let -- Extract nodes and their cumulative barrier-sequence positions
          -- For each barrier between nodes, record its effectiveSyncKind.
          -- Tag each node with (idx, item, defs, fvs, refReads, refWrites, memEvs).
          (_, !nNodes, revNodes, revSyncs) = foldl' extractNode (env, 0 :: Int, [], []) core
          nodes = reverse revNodes
          syncArr = reverse revSyncs -- [(afterNodeCount, SyncKind)]
          origCost = sum [scopeWeight sk | (_, sk) <- syncArr]

          -- Precompute cumulative (nGrid, nBlock, nWarp) barrier counts at each node count 0..nNodes
          -- so maxSyncBetween/Before/After are O(log N) instead of O(B) scans!
          syncPrefix :: IntMap.IntMap (Int, Int, Int)
          syncPrefix = buildPrefix 0 (0, 0, 0) syncArr IntMap.empty
            where
              buildPrefix !k !counts ss !acc
                | k > nNodes = acc
                | otherwise =
                    let (!counts', ss') = consume k counts ss
                     in buildPrefix (k + 1) counts' ss' (IntMap.insert k counts' acc)
              consume !k (!g, !b, !w) ((pos, sk) : rest)
                | pos <= k =
                    let !counts' = case effectiveSyncKind sk of
                          SyncGrid -> (g + 1, b, w)
                          SyncBlock -> (g, b + 1, w)
                          SyncBlockSmem -> (g, b + 1, w)
                          SyncWarp -> (g, b, w + 1)
                     in consume k counts' rest
              consume _ counts rest = (counts, rest)

          syncBetweenCounts :: (Int, Int, Int) -> (Int, Int, Int) -> Maybe SyncKind
          syncBetweenCounts (g1, b1, w1) (g2, b2, w2)
            | g2 > g1 = Just SyncGrid
            | b2 > b1 = Just SyncBlock
            | w2 > w1 = Just SyncWarp
            | otherwise = Nothing

          maxSyncBetween :: Int -> Int -> Maybe SyncKind
          maxSyncBetween i j =
            syncBetweenCounts (syncPrefix IntMap.! i) (syncPrefix IntMap.! j)

          -- Max original barrier before node j (from start of core)
          maxSyncBefore :: Int -> Maybe SyncKind
          maxSyncBefore j =
            syncBetweenCounts (0, 0, 0) (syncPrefix IntMap.! j)

          -- Max original barrier after node i (to end of core)
          maxSyncAfter :: Int -> Maybe SyncKind
          maxSyncAfter i =
            syncBetweenCounts (syncPrefix IntMap.! i) (syncPrefix IntMap.! nNodes)

          -- Pairwise edge classification between nodes i < j
          edgeSoftAndHard ::
            (Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent]) ->
            (Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent]) ->
            (Bool, Maybe SyncKind)
          edgeSoftAndHard (i, _, defsI, _, rReadsI, rWritesI, evsI) (j, _, _, fvsJ, rReadsJ, rWritesJ, evsJ) =
            let hasMem = not (null evsI) && not (null evsJ)
                hasSoft =
                  not (Set.disjoint defsI fvsJ)
                    || not (Set.disjoint rWritesI rReadsJ)
                    || not (Set.disjoint rWritesI rWritesJ)
                    || not (Set.disjoint rReadsI rWritesJ)
                    || (hasMem && any (\u -> any (\v -> eventsMayOverlap hints u v) evsJ) evsI)
                hardReq =
                  if not hasMem
                    then Nothing
                    else case maxSyncBetween i j of
                      Nothing -> Nothing
                      Just sMid ->
                        case [min r sMid | u <- evsI, v <- evsJ, Just r <- [hazardScope hints u v]] of
                          [] -> Nothing
                          rs -> Just (maximum rs)
             in (hasSoft, hardReq)

          aftReqOf ::
            (Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent]) ->
            Maybe SyncKind
          aftReqOf (i, _, _, _, _, _, evsI) =
            if null evsI
              then Nothing
              else case maxSyncAfter i of
                Nothing -> Nothing
                Just sAft ->
                  case boundaryHazardReqs aftEvs sAft evsI of
                    [] -> Nothing
                    rs -> Just (maximum rs)

          -- Compute hierarchical ASAP wave (gridWave, blockWave, warpWave) for each node [0..k-1]
          wavesASAP :: IntMap.IntMap (Int, Int, Int)
          wavesASAP = fst (foldl' computeWave (IntMap.empty, []) nodes)

          computeWave ::
            (IntMap.IntMap (Int, Int, Int), [(Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent])]) ->
            (Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent]) ->
            (IntMap.IntMap (Int, Int, Int), [(Int, ScopeItem m e, Set.Set VarKey, Set.Set VarKey, Set.Set RefKey, Set.Set RefKey, [MemEvent])])
          computeWave (wMap, revPrev) nodeJ@(j, _, _, _, _, _, evsJ) =
            let w0 =
                  if null evsJ
                    then (0, 0, 0)
                    else case maxSyncBefore j of
                      Nothing -> (0, 0, 0)
                      Just sBef ->
                        case boundaryHazardReqs befEvs sBef evsJ of
                          [] -> (0, 0, 0)
                          rs -> advanceWave (0, 0, 0) (maximum rs)
                -- Traverse revPrev (j-1 down to 0) so curW reaches its high wave quickly
                -- and the exact short-circuit below skips almost all earlier predecessors!
                wFinal = foldl' stepPred w0 revPrev
                stepPred curW nodeI@(i, _, _, _, _, _, _) =
                  let wi = wMap IntMap.! i
                      canImproveSoft = wi > curW
                      canImproveHard =
                        case maxSyncBetween i j of
                          Nothing -> False
                          Just sMid -> advanceWave wi sMid > curW
                   in if not canImproveSoft && not canImproveHard
                        then curW
                        else
                          let (hasSoft, hardReq) = edgeSoftAndHard nodeI nodeJ
                              w1 = if hasSoft then max curW wi else curW
                           in case hardReq of
                                Nothing -> w1
                                Just r -> max w1 (advanceWave wi r)
             in (IntMap.insert j wFinal wMap, nodeJ : revPrev)

          -- Check boundary constraint to aftEvs: if node i conflicts with aftEvs AND had an original
          -- barrier after it in core, make sure a barrier of >= rEff still follows node i!
          maxNodeWave =
            if IntMap.null wavesASAP
              then (0, 0, 0)
              else maximum (IntMap.elems wavesASAP)

          endWave =
            foldl'
              ( \curW nodeI@(i, _, _, _, _, _, _) ->
                  let wi = wavesASAP IntMap.! i
                   in case aftReqOf nodeI of
                        Nothing -> curW
                        Just r -> max curW (advanceWave wi r)
              )
              maxNodeWave
              nodes

          -- Barrier-absorbing ALAP wave compaction:
          -- For each grid wave g < gEnd (right-to-left), if promoting all sub-waves
          -- (g, b, w) with (b > 0 || w > 0) into grid wave g + 1 preserves every
          -- intra-core and boundary constraint, absorb the SyncBlock/SyncWarp into
          -- the following SyncGrid!
          (gMaxNode, _, _) = maxNodeWave
          (gEnd, _, _) = endWave
          nodeArr = IntMap.fromList [(i, nd) | nd@(i, _, _, _, _, _, _) <- nodes]
          waves =
            foldl' compactGridWave wavesASAP [min gMaxNode (gEnd - 1), min gMaxNode (gEnd - 1) - 1 .. 0]

          compactGridWave :: IntMap.IntMap (Int, Int, Int) -> Int -> IntMap.IntMap (Int, Int, Int)
          compactGridWave wMap g
            | g < 0 = wMap
            | otherwise =
                let subNodes =
                      [ i
                        | (i, (gi, bi, wi)) <- IntMap.toList wMap,
                          gi == g && (bi > 0 || wi > 0)
                      ]
                 in if null subNodes
                      then wMap
                      else
                        let subSet = IntSet.fromList subNodes
                            minB = minimum [bi | i <- subNodes, let (_, bi, _) = wMap IntMap.! i]
                            minW = minimum [wi | i <- subNodes, let (_, _, wi) = wMap IntMap.! i]
                            shiftW (_, bi, wi)
                              | minB > 0 = (g + 1, bi - minB, wi)
                              | otherwise = (g + 1, 0, wi - minW)
                            wMap' = foldl' (\m i -> IntMap.adjust shiftW i m) wMap subNodes
                            validNode i =
                              let ndI = nodeArr IntMap.! i
                                  wI' = wMap' IntMap.! i
                                  aftOk = case aftReqOf ndI of
                                    Nothing -> True
                                    Just r -> endWave >= advanceWave wI' r
                                  outOk =
                                    all
                                      ( \ndJ@(j, _, _, _, _, _, _) ->
                                          let (hasSoft, hardReq) = edgeSoftAndHard ndI ndJ
                                              wJ' = wMap' IntMap.! j
                                           in (not hasSoft || wJ' >= wI')
                                                && case hardReq of
                                                  Nothing -> True
                                                  Just r -> wJ' >= advanceWave wI' r
                                      )
                                      (drop (i + 1) nodes)
                                  -- Only commit if every shifted node stays <= endWave
                                  inEndOk = wI' <= endWave
                               in inEndOk && aftOk && outOk
                         in if not (IntSet.null subSet) && all validNode subNodes
                              then wMap'
                              else wMap

          -- Group sorted nodes by wave and emit minimal barriers between consecutive waves
          sortedNodes = sortBy (comparing (\(i, _, _, _, _, _, _) -> (waves IntMap.! i, i))) nodes
          (emittedCore, newCost) = emitWaves mkSync waves endWave sortedNodes
       in if newCost < origCost
            then emittedCore
            else core
      where
        extractNode (curEnv, !idx, ns, ss) it = case it of
          ItemStm (StmSync sk) -> (curEnv, idx, ns, (idx, sk) : ss)
          _ ->
            let (curEnv', evs) = collectItemEvents curEnv it
                (rR, rW) = itemRefAccesses it
                node = (idx, it, itemAllDefinedVars it, itemFreeVars it, rR, rW, evs)
             in (curEnv', idx + 1, node : ns, ss)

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

type SyncState = Map.Map PtrBase (Map.Map EventKey CutFamily)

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
        else Map.singleton (meBase opaqueEvent) (Map.singleton (eventToKey opaqueEvent) [emptyCut])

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
        ( \acc (base, subB) ->
            case Map.lookup base acc of
              Nothing -> pure (Map.insert base subB acc)
              Just subA -> do
                sub' <-
                  foldlM'
                    ( \m (k, fam) ->
                        case Map.lookup k m of
                          Nothing -> pure (Map.insert k fam m)
                          Just fam0 -> do
                            fam' <- joinCutFamily fam0 fam
                            pure (Map.insert k fam' m)
                    )
                    subA
                    (Map.toList subB)
                pure (Map.insert base sub' acc)
        )
        sA
        (Map.toList sB)

    advanceStateBarrier :: Int -> SyncKind -> SyncState -> State CFGRecord SyncState
    advanceStateBarrier bid sk st =
      let effSk = effectiveSyncKind sk
       in mapM (mapM (dedupCuts . map (addBarrierToCut bid effSk))) st
      where
        dedupCuts :: [BarrierCut] -> State CFGRecord CutFamily
        dedupCuts = foldlM' (flip insertCut) []

    recordEvent :: AnaEnv -> MemEvent -> SyncState -> State CFGRecord SyncState
    recordEvent _env v st
      | PBLocal {} <- meBase v = pure st
      | otherwise = do
          bs <- cfgBarriers <$> get
          let vIsWrite = isWriteKind (meKind v)
              vBase = meBase v
          -- Emit clauses for every active event u in aliasing PtrBase buckets that hazards with v
          mapM_
            ( \(baseU, subU) ->
                when (basesMayAlias hints baseU vBase) $
                  mapM_
                    ( \(kU, cuts) ->
                        when (vIsWrite || isWriteKind (ekKind kU)) $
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
                    (Map.toList subU)
            )
            (Map.toList st)
          -- Insert v into state (widen if too many constant byte-range keys on same base)
          let kRaw = eventToKey v
              sub0 = Map.findWithDefault Map.empty vBase st
              kIns =
                if Map.size sub0 >= 256
                  then kRaw {ekByteLo = Nothing, ekByteHi = Nothing, ekAccessBytes = 0, ekForm = TIFArbitrary}
                  else kRaw
          sub' <- case Map.lookup kIns sub0 of
            Nothing -> pure (Map.insert kIns [emptyCut] sub0)
            Just fam -> do
              fam' <- insertCut emptyCut fam
              pure (Map.insert kIns fam' sub0)
          pure (Map.insert vBase sub' st)

    -- Deterministic traversal assigning barrier IDs once, then running CFG dataflow.
    -- Because loops execute body 2+ times during dataflow, we pre-assign barrier IDs
    -- on a lightweight indexed mirror (IntMap / tree of bids) OR run a single State
    -- that allocates barrier IDs on Pass 1 and replays the EXACT same IDs on Pass 2!
    -- Even cleaner: pre-collect the flat list of barrier IDs in a quick pass (`assignBids`),
    -- and carry the replay cursor! No, even simpler: allocate IDs during Pass 1 AND
    -- save/restore the barrier-ID cursor for Pass 2 of a loop so Pass 2 reuses the
    -- exact same barrier IDs!
    analyzeBlockWithEnv :: AnaEnv -> Int -> SyncState -> Block m e -> State CFGRecord (AnaEnv, SyncState)
    analyzeBlockWithEnv env0' depth st0 blk =
      foldlM' (analyzeItem depth) (env0', st0) (toList blk)

    analyzeBlock :: AnaEnv -> Int -> SyncState -> Block m e -> State CFGRecord SyncState
    analyzeBlock env0' depth st0 blk =
      snd <$> analyzeBlockWithEnv env0' depth st0 blk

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
        StmNewRef ref mbInit -> pure (updateRefConstInt env ref mbInit, st)
        StmReadRef vid ref -> pure (bindReadRefVar env vid ref, st)
        StmWriteRef ref valE -> pure (updateRefConstInt env ref (Just valE), st)
        StmSync sk -> do
          bid <- allocBarrier sk depth
          st' <- advanceStateBarrier bid sk st
          pure (env, st')
        StmIf cond tBlk fBlk -> do
          let envT = refineByCond env True cond
              envF = refineByCond env False cond
              env' = clearWrittenRefConsts (Set.union (snd (blockRefAccesses tBlk)) (snd (blockRefAccesses fBlk))) env
          stT <- analyzeBlock envT depth st tBlk
          stF <- analyzeBlock envF depth st fBlk
          stJ <- joinSyncState stT stF
          pure (env', stJ)
        StmSwitch _ cs defB -> do
          let wrs = Set.unions (snd (blockRefAccesses defB) : [snd (blockRefAccesses b) | (_, b) <- cs])
              env' = clearWrittenRefConsts wrs env
          stD <- analyzeBlock env depth st defB
          stCs <- mapM (\(_, b) -> analyzeBlock env depth st b) cs
          stJ <- foldlM' joinSyncState stD stCs
          pure (env', stJ)
        StmRange _ lo hi iv bodyBlk -> do
          let loIv = evalIdxExp env lo
              hiIv = evalIdxExp env hi
              mustExec = case (ivHi loIv, ivLo hiIv) of
                (Just l, Just h) -> l < h
                _ -> False
              envCleared = clearWrittenRefConsts (snd (blockRefAccesses bodyBlk)) env
              envB = bindRangeVar envCleared lo hi iv
          stOut <- analyzeLoop envB (depth + 1) mustExec st bodyBlk
          pure (envCleared, stOut)
        StmWhile _ _ bodyBlk -> do
          let envCleared = clearWrittenRefConsts (snd (blockRefAccesses bodyBlk)) env
          stOut <- analyzeLoop envCleared (depth + 1) False st bodyBlk
          pure (envCleared, stOut)
        StmComputedGoto _ _ -> do
          st' <- recordEvent env opaqueEvent st
          pure (env {aeRefConstInts = Map.empty}, st')
        StmCUDAAsk {} -> pure (env, st)
        StmFixCall _ mfd callArgs -> do
          let evs = fixCallEvents env mfd callArgs
          st' <- foldlM' (\s ev -> recordEvent env ev s) st evs
          pure (env, st')
      ItemWithRefPtr _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, st') <- analyzeBlockWithEnv envIn depth st b
        pure (exitTransparentScope env (vidKey vid) envOut, st')
      ItemWithString _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, st') <- analyzeBlockWithEnv envIn depth st b
        pure (exitTransparentScope env (vidKey vid) envOut, st')
      ItemWithSharedArray (pn :: Proxy n) (vid :: VarId e (Ptr a)) b -> do
        let off0 = aeSmemOff env
            sz = sharedArrayBytes pn (Proxy @a)
            envIn =
              env
                { aeSmemOff = off0 + sz,
                  aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBShared off0 (off0 + sz)) (idxConst 0))) (aePtrVars env)
                }
        (envOut, st') <- analyzeBlockWithEnv envIn depth st b
        pure (exitTransparentScope env (vidKey vid) envOut, st')
      ItemWithStackBytes _ vid b -> do
        let envIn = env {aePtrVars = Map.insert (vidKey vid) (Set.singleton (PtrVal (PBLocal (vidKey vid)) (idxConst 0))) (aePtrVars env)}
        (envOut, st') <- analyzeBlockWithEnv envIn depth st b
        pure (exitTransparentScope env (vidKey vid) envOut, st')
      ItemOptimalGang _ b2 b4 b8 b16 b32 -> do
        let bs = [b2, b4, b8, b16, b32]
            env' = clearWrittenRefConsts (Set.unions (map (snd . blockRefAccesses) bs)) env
        s2 <- analyzeBlock env depth st b2
        s4 <- analyzeBlock env depth st b4
        s8 <- analyzeBlock env depth st b8
        s16 <- analyzeBlock env depth st b16
        s32 <- analyzeBlock env depth st b32
        sAll <- foldlM' joinSyncState s2 [s4, s8, s16, s32]
        pure (env', sAll)

    insertSyncStateKey :: EventKey -> CutFamily -> SyncState -> State CFGRecord SyncState
    insertSyncStateKey k' fam acc =
      let base' = ekBase k'
          sub0 = Map.findWithDefault Map.empty base' acc
       in case Map.lookup k' sub0 of
            Nothing -> pure (Map.insert base' (Map.insert k' fam sub0) acc)
            Just fam0 -> do
              fam' <- joinCutFamily fam0 fam
              pure (Map.insert base' (Map.insert k' fam' sub0) acc)

    flipSyncState :: IntSet.IntSet -> SyncState -> State CFGRecord SyncState
    flipSyncState pids st
      | IntSet.null pids = pure st
      | otherwise =
          foldlM'
            ( \acc (_, sub) ->
                foldlM'
                  ( \acc' (k, fam) ->
                      let k' = k {ekBase = flipPingPongBase pids (ekBase k)}
                       in insertSyncStateKey k' fam acc'
                  )
                  acc
                  (Map.toList sub)
            )
            Map.empty
            (Map.toList st)

    demoteSyncState :: IntSet.IntSet -> SyncState -> State CFGRecord SyncState
    demoteSyncState pids st
      | IntSet.null pids = pure st
      | otherwise =
          foldlM'
            ( \acc (_, sub) ->
                foldlM'
                  ( \acc' (k, fam) ->
                      let ks = map eventToKey (demotePingPongEvent pids (keyToEvent k))
                       in foldlM' (\a k' -> insertSyncStateKey k' fam a) acc' ks
                  )
                  acc
                  (Map.toList sub)
            )
            Map.empty
            (Map.toList st)

    -- Two-pass (up to 3-pass) loop fixed point with ping-pong polarity flipping:
    -- Pass 1 allocates barrier IDs [startBid .. endBid-1].
    -- Subsequent passes replay the exact same barrier IDs by resetting cfgNextBid
    -- to startBid and restoring cfgNextBid to endBid afterward!
    analyzeLoop :: AnaEnv -> Int -> Bool -> SyncState -> Block m e -> State CFGRecord SyncState
    analyzeLoop envB depth mustExec stIn bodyBlk = do
      let (pids, ppMap) = detectLoopPingPong envB bodyBlk
          pidSet = IntSet.fromList pids
          envLoop =
            if Map.null ppMap
              then envB
              else envB {aeLoopPingPong = Map.union ppMap (aeLoopPingPong envB)}
      startBid <- cfgNextBid <$> get
      out1 <- analyzeBlock envLoop depth stIn bodyBlk
      endBid <- cfgNextBid <$> get
      -- Pass 2: from join(stIn, flip(out1)), replaying exact barrier IDs [startBid .. endBid-1]
      out1Flip <- flipSyncState pidSet out1
      stLoop2 <- joinSyncState stIn out1Flip
      modify' (\r -> r {cfgNextBid = startBid})
      out2 <- analyzeBlock envLoop depth stLoop2 bodyBlk
      -- Pass 3 if state still grew (e.g. distance-2 mixed-scope loop-carried path or ping-pong parity)
      outFinal <-
        if out2 == out1 && IntSet.null pidSet
          then pure out2
          else do
            out2Flip <- flipSyncState pidSet out2
            stLoop3 <- joinSyncState stLoop2 out2Flip
            if stLoop3 == stLoop2 && out2 == out1
              then pure out2
              else do
                modify' (\r -> r {cfgNextBid = startBid})
                analyzeBlock envLoop depth stLoop3 bodyBlk
      modify' (\r -> r {cfgNextBid = endBid})
      outExit <- demoteSyncState pidSet outFinal
      if mustExec
        then pure outExit
        else joinSyncState stIn outExit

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
  | isRoot && isSingleBlockGrid hints && sohKnownBlockDimX hints == Just 1 =
      IntMap.empty
  | otherwise =
      let clauses1 =
            if isRoot && sohKnownBlockDimX hints == Just 1
              then filter (\cl -> scScope cl == SyncGrid) rawClauses
              else rawClauses
          clauses2 =
            if isRoot && isSingleBlockGrid hints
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
  let uniq = Set.toList (Set.fromList (filter (not . IntSet.null) cls))
      sorted = sortBy (comparing IntSet.size) uniq
   in reverse (foldl' addClause [] sorted)
  where
    addClause acc c
      | any (`IntSet.isSubsetOf` c) acc = acc
      | otherwise = c : acc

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
