{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Command.Goto where

import Control.Lens ((&), (.~))
import Control.Monad.Cont (ContT)
import Control.Monad.Reader (ReaderT (..), ask)
import Control.Monad.Trans.Class (lift)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Proxy (Proxy (..))
import Foreign.Ptr (Ptr)
import GHC.Generics (Generic)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, withJanusC)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.CUDA (JanusCUDACSE, JanusCUDAMCSE, showJanusCUDA)
import Janus.Command.Cond (ifThenElseM)
import Janus.Command.Goto
  ( CmdComputedGoto (..),
    HasTag (..),
    Tag (..),
    computedGotoAuto,
    computedGotoCont,
    computedGotoHalt,
    haltTag,
    ifThenElseC,
    unsafeTag,
  )
import qualified Janus.Command.Memory as M
import Janus.Command.Ref (CmdRef (..), modifyRef)
import Janus.Constraints (CmdJanus)
import Janus.Control.Reader (ReaderExp (..))
import Janus.Expression.Cond (ifThenElse)
import Janus.Expression.Ord (ExpOrd (..))
import Janus.SPMD (SPMD, SPMDM, runSPMDM, spmdHostFromList, spmdHostToList)
import System.Environment (lookupEnv)
import Test.Tasty.HUnit (assertBool, (@?=))

getTestBuildConfig :: IO CBuildConfig
getTestBuildConfig = do
  mtmp <- lookupEnv "TMPDIR"
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ maybe "_cache" id mtmp)

-- | 3-state counter automaton built directly on 'computedGoto':
--   * State 0: acc += 1, steps -= 1 -> if steps > 0 then state 1 else halt
--   * State 1: acc += 10, steps -= 1 -> if steps > 0 then state 2 else halt
--   * State 2: acc += 100, steps -= 1 -> direct jump to state 0 if steps > 0 else halt
threeStateCounter ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
threeStateCounter initState nSteps = do
  acc <- newRef (0 :: e Int64)
  remSteps <- newRef nSteps
  let step delta nextLbl = do
        r <- readRef remSteps
        ifThenElseM
          (r `gt` 0)
          ( do
              modifyRef acc (+ delta)
              writeRef remSteps (r - 1)
              pure nextLbl
          )
          (pure computedGotoHalt)
  computedGoto
    initState
    [ step 1 1,
      step 10 2,
      step 100 0
    ]
  readRef acc

-- | Machine with a compile-time constant arm (to verify direct @goto L_k@ folding)
-- and a dynamic arm (to verify @goto *jt[next]@ emission).
mixedDirectAndDynamic ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
mixedDirectAndDynamic initState n = do
  acc <- newRef (0 :: e Int64)
  k <- newRef n
  computedGoto
    initState
    [ do
        -- Always jumps directly to state 1 (constant target)
        modifyRef acc (+ 7)
        pure 1,
      do
        -- Dynamic jump: loops back to 0 while k > 0, else halts
        kv <- readRef k
        writeRef k (kv - 1)
        pure (ifThenElse (kv `gt` 0) 0 computedGotoHalt)
    ]
  readRef acc

-- | Empty block list should exit cleanly without touching the accumulator.
emptyGotoKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  m (e Int64)
emptyGotoKernel initState = do
  r <- newRef (42 :: e Int64)
  computedGoto initState []
  readRef r

unit_computed_goto_basic_io_and_c :: IO ()
unit_computed_goto_basic_io_and_c = do
  cfg <- getTestBuildConfig
  withJanusC cfg (threeStateCounter @JanusCMCSE @JanusCCSE) $ \fC -> do
    forMTest [(0, 0), (0, 1), (0, 4), (1, 5), (2, 3), (-1, 5), (3, 5), (99, 2)] $ \(s0, steps) -> do
      Identity resIO <- threeStateCounter @IO @Identity (Identity s0) (Identity steps)
      resC <- fC s0 steps
      resC @?= resIO

  -- Check specific expected values:
  -- Start at state 1, 5 steps: 10 + 100 + 1 + 10 + 100 = 221
  Identity v1 <- threeStateCounter @IO @Identity 1 5
  v1 @?= 221
  -- Out-of-range start exits immediately with 0
  Identity vBad <- threeStateCounter @IO @Identity (-1) 10
  vBad @?= 0

  -- Empty block list
  Identity emptyIO <- emptyGotoKernel @IO @Identity 0
  emptyIO @?= 42
  emptyC <- withJanusC cfg (emptyGotoKernel @JanusCMCSE @JanusCCSE) (\f -> f 0)
  emptyC @?= 42

  -- Mixed direct + dynamic jumps
  Identity mixIO <- mixedDirectAndDynamic @IO @Identity 0 4
  mixIO @?= 35 -- enters 0 (+7) -> 1 (4>0 -> 0) -> ... 5 times total = 35
  mixC <- withJanusC cfg (mixedDirectAndDynamic @JanusCMCSE @JanusCCSE) (\f -> f 0 4)
  mixC @?= 35

unit_computed_goto_c_codegen_structure :: IO ()
unit_computed_goto_c_codegen_structure = do
  cpuSrc <- showJanusC "mixed_direct_and_dynamic" (mixedDirectAndDynamic @JanusCMCSE @JanusCCSE)
  assertBool
    ("Expected GNU computed-goto jump table (&&L_goto_) in CPU C:\n" <> cpuSrc)
    ("&&L_goto_" `isInfixOf` cpuSrc)
  assertBool
    ("Expected indirect computed goto (goto *jt_) in CPU C:\n" <> cpuSrc)
    ("goto *jt_" `isInfixOf` cpuSrc)
  assertBool
    ("Expected folded direct jump (goto L_goto_) for constant arm in CPU C:\n" <> cpuSrc)
    ("goto L_goto_" `isInfixOf` cpuSrc)

  -- CUDA device code must NOT emit GNU computed goto (uses while + switch fallback)
  let cudaKernel :: JanusCUDACSE Int64 -> JanusCUDACSE Int64 -> JanusCUDACSE (Ptr Int64) -> JanusCUDAMCSE ()
      cudaKernel s0 n outPtr = do
        res <- threeStateCounter s0 n
        M.poke outPtr res
      cudaSrc = showJanusCUDA "goto_cuda_test" cudaKernel
  assertBool
    ("Expected no GNU &&label in CUDA C:\n" <> cudaSrc)
    (not ("&&L_goto_" `isInfixOf` cudaSrc))
  assertBool
    ("Expected no GNU goto * in CUDA C:\n" <> cudaSrc)
    (not ("goto *jt_" `isInfixOf` cudaSrc))
  assertBool
    ("Expected switch fallback in CUDA C:\n" <> cudaSrc)
    ("switch" `isInfixOf` cudaSrc)

-- | CSE stress test: repeated pure subexpressions before and inside arms must
-- evaluate identically in IO and CSE-compiled C without leaking arm-local vars.
cseGotoKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
cseGotoKernel initState x = do
  let shared = (x * x + 3) * (x * x + 3)
  acc <- newRef shared
  cnt <- newRef (3 :: e Int64)
  computedGoto
    initState
    [ do
        c <- readRef cnt
        let localSq = (c + x) * (c + x)
        modifyRef acc (+ (localSq + localSq + shared))
        writeRef cnt (c - 1)
        pure (ifThenElse (c `gt` 1) 1 computedGotoHalt),
      do
        c <- readRef cnt
        let localCub = (c + 1) * (c + 1) * (c + 1)
        modifyRef acc (+ (localCub + localCub))
        writeRef cnt (c - 1)
        pure (ifThenElse (c `gt` 1) 0 computedGotoHalt)
    ]
  readRef acc

unit_computed_goto_cse_isolation :: IO ()
unit_computed_goto_cse_isolation = do
  cfg <- getTestBuildConfig
  withJanusC cfg (cseGotoKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forMTest [(0, 5), (1, 5), (0, -3), (1, 11), (2, 7)] $ \(s0, x) -> do
      Identity resIO <- cseGotoKernel @IO @Identity (Identity s0) (Identity x)
      resC <- fC s0 x
      resC @?= resIO

-- | ReaderT and SPMD (4 divergent lanes starting in states 0, 1, 2, 3) tests.
unit_computed_goto_reader_and_spmd :: IO ()
unit_computed_goto_reader_and_spmd = do
  -- ReaderT lifting
  let readerProg :: ReaderT Int64 IO (ReaderExp Int64 Identity Int64)
      readerProg = do
        bias <- ask
        res <- threeStateCounter (ReaderExp (Identity 0)) (ReaderExp (Identity 3))
        pure (ReaderExp (Identity (runIdentity (getReaderExp res) + bias)))
  ReaderExp (Identity rVal) <- runReaderT readerProg 1000
  rVal @?= 1111

  -- SPMD 4-lane divergent computedGoto:
  -- Lane 0 starts in state 0 (runs 0->1->2 -> 111)
  -- Lane 1 starts in state 1 (runs 1->2->0 -> 111)
  -- Lane 2 starts in state 2 (runs 2->0->1 -> 111)
  -- Lane 3 starts in state 3 (out of range -> halts immediately -> 0)
  spmdRes <-
    runSPMDM $ do
      let initStates :: SPMD 4 Identity Int64
          initStates = spmdHostFromList [0, 1, 2, 3 :: Int64]
          stepCounts :: SPMD 4 Identity Int64
          stepCounts = spmdHostFromList [3, 4, 2, 5 :: Int64]
      acc <- newRef (0 :: SPMD 4 Identity Int64)
      remSteps <- newRef stepCounts
      let step delta nextLbl = do
            r <- readRef remSteps
            ifThenElseM
              (r `gt` 0)
              ( do
                  modifyRef acc (+ delta)
                  writeRef remSteps (r - 1)
                  pure nextLbl
              )
              (pure computedGotoHalt)
      computedGoto @(SPMDM 4 IO Identity) @(SPMD 4 Identity) initStates [step 1 1, step 10 2, step 100 0]
      readRef acc
  -- Lane 0 (s=0, 3 steps): 1 + 10 + 100 = 111
  -- Lane 1 (s=1, 4 steps): 10 + 100 + 1 + 10 = 121
  -- Lane 2 (s=2, 2 steps): 100 + 1 = 101
  -- Lane 3 (s=3, out of range): 0
  spmdHostToList spmdRes @?= [111, 121, 101, 0]

forMTest :: [a] -> (a -> IO ()) -> IO ()
forMTest = flip mapM_

-- | Sum type returned from @ContT (Tag e ()) m (GotoAction e)@ carrying Janus values.
data GotoAction e
  = AddAndJump (e Int64) Int
  | HaltWithBonus (e Int64)

contSumKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
contSumKernel initState nSteps = do
  acc <- newRef (0 :: e Int64)
  remRef <- newRef nSteps
  let extract :: GotoAction e -> m (Tag e ())
      extract (AddAndJump delta nextIdx) = do
        modifyRef acc (+ delta)
        pure (unsafeTag (fromIntegral nextIdx))
      extract (HaltWithBonus bonus) = do
        modifyRef acc (+ bonus)
        pure haltTag
      stepBlk :: e Int64 -> Int -> e Int64 -> ContT (Tag e ()) m (GotoAction e)
      stepBlk delta nextIdx bonus = do
        r <- lift (readRef remRef)
        ifThenElseC
          (r `gt` 0)
          (lift (writeRef remRef (r - 1)) >> pure (AddAndJump (delta * r) nextIdx))
          (pure (HaltWithBonus bonus))
  computedGotoCont
    (unsafeTag initState)
    extract
    [ stepBlk 1 1 500,
      stepBlk 10 0 900
    ]
  readRef acc

unit_computed_goto_cont_sum_type :: IO ()
unit_computed_goto_cont_sum_type = do
  cfg <- getTestBuildConfig
  withJanusC cfg (contSumKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forMTest [(0, 0), (1, 0), (0, 3), (1, 4), (0, 5), (-1, 3)] $ \(s0, steps) -> do
      Identity resIO <- contSumKernel @IO @Identity (Identity s0) (Identity steps)
      resC <- fC s0 steps
      resC @?= resIO
  -- Trace (s0=0, steps=3):
  -- state 0 (r=3): +3 -> state 1 (r=2): +20 -> state 0 (r=1): +1 -> state 1 (r=0): +900 halt = 924
  Identity v <- contSumKernel @IO @Identity 0 3
  v @?= 924

-- | Generic sum type whose constructors automatically become tags 0, 1, 2
-- (with tag 2 >= 2 blocks acting as an automatic halt!).
data AutoStep e
  = GoZero (e Int64)
  | GoOne (e Int64)
  | FinishWith (e Int64)
  deriving (Generic)

instance HasTag (AutoStep e)

autoTagKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
autoTagKernel initState nSteps = do
  acc <- newRef (0 :: e Int64)
  remRef <- newRef nSteps
  let handlePayload :: AutoStep e -> m ()
      handlePayload (GoZero d) = modifyRef acc (+ d)
      handlePayload (GoOne d) = modifyRef acc (+ d)
      handlePayload (FinishWith bonus) = modifyRef acc (+ bonus)
      blk :: (e Int64 -> AutoStep e) -> e Int64 -> e Int64 -> ContT (Tag e (AutoStep e)) m (AutoStep e)
      blk ctor mult bonus = do
        r <- lift (readRef remRef)
        ifThenElseC
          (r `gt` 0)
          (lift (writeRef remRef (r - 1)) >> pure (ctor (mult * r)))
          (pure (FinishWith bonus))
  computedGotoAuto
    (unsafeTag initState)
    handlePayload
    [ blk GoOne 1 500,
      blk GoZero 10 900
    ]
  readRef acc

autoMaybeTagKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
autoMaybeTagKernel initState nSteps = do
  acc <- newRef (0 :: e Int64)
  remRef <- newRef nSteps
  let handlePayload :: Maybe (AutoStep e) -> m ()
      handlePayload Nothing = pure ()
      handlePayload (Just (GoZero d)) = modifyRef acc (+ d)
      handlePayload (Just (GoOne d)) = modifyRef acc (+ d)
      handlePayload (Just (FinishWith _)) = pure ()
      blk ctor mult = do
        r <- lift (readRef remRef)
        ifThenElseC
          (r `gt` 0)
          (lift (writeRef remRef (r - 1)) >> pure (Just (ctor (mult * r))))
          (pure Nothing)
  computedGotoAuto
    (unsafeTag initState)
    handlePayload
    [ blk GoOne 1,
      blk GoZero 10
    ]
  readRef acc

unit_computed_goto_generic_auto_tag :: IO ()
unit_computed_goto_generic_auto_tag = do
  -- Verify generic constructor tag indices and count
  tagCount (Proxy @(AutoStep Identity)) @?= 3
  tagIndex (GoZero (Identity 42)) @?= 0
  tagIndex (GoOne (Identity 99)) @?= 1
  tagIndex (FinishWith (Identity 7)) @?= 2

  cfg <- getTestBuildConfig
  withJanusC cfg (autoTagKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forMTest [(0, 0), (1, 0), (0, 3), (1, 4), (-1, 2)] $ \(s0, steps) -> do
      Identity resIO <- autoTagKernel @IO @Identity (Identity s0) (Identity steps)
      resC <- fC s0 steps
      resC @?= resIO
  Identity v <- autoTagKernel @IO @Identity 0 3
  v @?= 924

  withJanusC cfg (autoMaybeTagKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forMTest [(0, 3), (1, 4), (0, 0)] $ \(s0, steps) -> do
      Identity resIO <- autoMaybeTagKernel @IO @Identity (Identity s0) (Identity steps)
      resC <- fC s0 steps
      resC @?= resIO
  Identity vMaybe <- autoMaybeTagKernel @IO @Identity 0 3
  vMaybe @?= 24
