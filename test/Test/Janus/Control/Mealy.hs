{-# LANGUAGE Arrows #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Control.Mealy where

import Control.Arrow (Arrow (..), ArrowChoice (..), returnA, (>>>))
import Control.Lens ((&), (.~))
import Control.Monad (when, forM_)
import Control.Monad.Cont (ContT)
import Control.Monad.Trans.Class (lift)
import Data.Char (ord)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Proxy (Proxy (..))
import Data.Word (Word8)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import GHC.Generics (Generic)
import Hedgehog (Property, evalIO, forAll, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C (JanusCCSE, JanusCMCSE, showJanusC, withJanusC)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import qualified Janus.Command.Memory as M
import Janus.Command.Ref (CmdRef (..), modifyRef)
import Janus.Constraints (CmdJanus)
import Janus.Control.Fold (Fold (..), sumF)
import Janus.Control.Mealy
import Janus.Control.Stream (rangeS)
import Janus.Expression.Cast (toIntegral)
import Janus.Expression.Eq (eq)
import Janus.Expression.Integral (remainder)
import Janus.Expression.Ord (ge)
import System.Environment (lookupEnv)
import Test.Tasty.HUnit (assertBool, (@?=))

getMealyTestConfig :: IO CBuildConfig
getMealyTestConfig = do
  mtmp <- lookupEnv "TMPDIR"
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ maybe "_cache" id mtmp)

--------------------------------------------------------------------------------
-- Example Machines
--------------------------------------------------------------------------------

data Parity = Even | Odd
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum Parity

data Bit = Zero | One
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum Bit

-- | Pure unpointed parity transducer: outputs the running XOR parity after each bit.
parityMealy :: Mealy Bit Bit Parity
parityMealy = mealy $ \case
  Even -> \case
    Zero -> Zero ~> Even
    One -> One ~> Odd
  Odd -> \case
    Zero -> One ~> Odd
    One -> Zero ~> Even

-- | Redundant 4-state machine behaviorally equivalent to 'parityMealy'
-- (EvenA ~ EvenB, OddA ~ OddB) for testing 'minimizeMealy'.
data RedundantParity = EvenA | OddA | EvenB | OddB
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum RedundantParity

redundantParityMealy :: Mealy Bit Bit RedundantParity
redundantParityMealy = mealy $ \case
  EvenA -> \case Zero -> Zero ~> EvenB; One -> One ~> OddA
  OddA -> \case Zero -> One ~> OddB; One -> Zero ~> EvenA
  EvenB -> \case Zero -> Zero ~> EvenA; One -> One ~> OddB
  OddB -> \case Zero -> One ~> OddA; One -> Zero ~> EvenB

-- | A 3-state modulo-3 accumulator over ternary alphabet {A0, A1, A2}.
data Mod3 = M0 | M1 | M2
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum Mod3

data Sym3 = A0 | A1 | A2
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum Sym3

mod3Mealy :: Mealy Sym3 Int64 Mod3
mod3Mealy = mealy $ \s i ->
  let nextIdx = (toFinite s + toFinite i) `mod` 3
      outVal = fromIntegral (toFinite s * 10 + toFinite i)
   in outVal ~> fromFinite nextIdx

-- | Buffer kernel running 'parityMealy' with staged transition effects:
--   * counts state flips via 'onTransitionM' (emitted ONLY on flipping edges!)
--   * counts entries into 'Odd' via 'onEnterM'
--   * writes each output bit into @outBuf@
--   * writes @[finalState, flipCount, oddEntries, sumOfOutputs]@ into @statsBuf@
parityEffectKernel ::
  forall m e.
  (CmdJanus m e) =>
  CompileConfig ->
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  e (Ptr Word8) ->
  e (Ptr Int64) ->
  m ()
parityEffectKernel cfg initStRaw inBuf len outBuf statsBuf = do
  flips <- newRef (0 :: e Int64)
  oddEnters <- newRef (0 :: e Int64)
  outIdx <- newRef (0 :: e Int64)
  let machine =
        liftMealyMC
          . onEnter (\s' -> when (s' == Odd) (modifyRef oddEnters (+ 1)))
          . onTransition (\s _ st -> when (s /= stepNext st) (modifyRef flips (+ 1)))
          $ liftMealy parityMealy
      sink bitOut = do
        k <- readRef outIdx
        M.pokeElemOff outBuf (fromIntegral (toFinite bitOut)) k
        writeRef outIdx (k + 1)
  (finalSt, onesSum) <-
    withFold
      ( Fold
          (newRef (0 :: e Int64))
          readRef
          (\acc b -> sink b >> pure (acc + fromIntegral (toFinite b)))
          writeRef
          readRef
      )
      (runMealyBufferWith cfg machine (unsafeTag . toIntegral) initStRaw inBuf len)
  nFlips <- readRef flips
  nOdd <- readRef oddEnters
  M.pokeElemOff statsBuf finalSt 0
  M.pokeElemOff statsBuf nFlips 1
  M.pokeElemOff statsBuf nOdd 2
  M.pokeElemOff statsBuf onesSum 3

unit_mealy_parity_and_transition_effects :: IO ()
unit_mealy_parity_and_transition_effects = do
  cfg <- getMealyTestConfig
  let bits = [One, Zero, One, One, Zero, One, Zero :: Bit]
      inBytes = map (fromIntegral . toFinite) bits :: [Word8]
      n = fromIntegral (length bits) :: Int64

  -- Inspect TransitionThreaded C codegen: genuine computed goto, ZERO switch statements
  let threadedCfg = CompileConfig TransitionThreaded
      stateCfg = CompileConfig StateThreaded
  threadedSrc <- showJanusC "parity_threaded" (parityEffectKernel @JanusCMCSE @JanusCCSE threadedCfg)
  assertBool
    ("Expected &&L_goto_ in TransitionThreaded C:\n" <> threadedSrc)
    ("&&L_goto_" `isInfixOf` threadedSrc)
  assertBool
    ("Expected goto *jt_ in TransitionThreaded C:\n" <> threadedSrc)
    ("goto *jt_" `isInfixOf` threadedSrc)
  assertBool
    ("Expected zero switch statements in TransitionThreaded C:\n" <> threadedSrc)
    (not ("switch" `isInfixOf` threadedSrc))

  -- Verify both strategies and both unpointed starting states (Even and Odd)
  forM_ [threadedCfg, stateCfg] $ \mCfg ->
    withJanusC cfg (parityEffectKernel @JanusCMCSE @JanusCCSE mCfg) $ \fC ->
      forM_ [Even, Odd] $ \s0 -> do
        let (expectedFinal, expectedOuts) = evalMealyPure parityMealy s0 bits
            expectedFlips = fromIntegral (length (filter (== One) bits)) :: Int64
            expectedOddEnters = fromIntegral (length (filter (== One) expectedOuts)) :: Int64
            expectedSum = expectedOddEnters
            expectedBytes = map (fromIntegral . toFinite) expectedOuts :: [Word8]
            expectedStats =
              [ fromIntegral (toFinite expectedFinal),
                expectedFlips,
                expectedOddEnters,
                expectedSum
              ]

        withArray inBytes $ \pIn ->
          withArray (replicate (length bits) (0 :: Word8)) $ \pOut ->
            withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
              parityEffectKernel @IO @Identity mCfg (Identity (fromIntegral (toFinite s0))) (Identity pIn) (Identity n) (Identity pOut) (Identity pStats)
              outsIO <- mapM (peekElemOff pOut) [0 .. length bits - 1]
              statsIO <- mapM (peekElemOff pStats) [0 .. 3]
              outsIO @?= expectedBytes
              statsIO @?= expectedStats

        withArray inBytes $ \pIn ->
          withArray (replicate (length bits) (0 :: Word8)) $ \pOut ->
            withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
              fC (fromIntegral (toFinite s0)) pIn n pOut pStats
              outsC <- mapM (peekElemOff pOut) [0 .. length bits - 1]
              statsC <- mapM (peekElemOff pStats) [0 .. 3]
              outsC @?= expectedBytes
              statsC @?= expectedStats

--------------------------------------------------------------------------------
-- Categorical & Bicategorical Combinators + Minimization
--------------------------------------------------------------------------------

unit_mealy_categorical_combinators :: IO ()
unit_mealy_categorical_combinators = do
  let bits = [Zero, One, One, Zero, One, Zero, One, One :: Bit]

  -- 1. Cascade composition (parity >>> parity)
  let cascaded = composeMealy parityMealy parityMealy
      (s1', mid) = evalMealyPure parityMealy Even bits
      (s2', out2) = evalMealyPure parityMealy Odd mid
      (sPair', outCasc) = evalMealyPure cascaded (Even, Odd) bits
  sPair' @?= (s1', s2')
  outCasc @?= out2

  -- 2. Fanout & parallel composition
  let fanned = fanoutMealy parityMealy (stateless (\b -> if b == One then Zero else One))
      (_, fanOuts) = evalMealyPure fanned (Odd, ()) bits
      (_, parOuts) = evalMealyPure parityMealy Odd bits
  map fst fanOuts @?= parOuts
  map snd fanOuts @?= map (\b -> if b == One then Zero else One) bits

  -- 3. State-space coproduct (Either Parity Parity)
  let coprod = coproductMealy parityMealy (rmapMealy (\b -> if b == One then Zero else One) parityMealy)
      (cL, outL) = evalMealyPure coprod (Left Even) bits
      (cR, outR) = evalMealyPure coprod (Right Even) bits
  cL @?= Left s1'
  outL @?= mid
  cR @?= Right s1'
  outR @?= map (\b -> if b == One then Zero else One) mid

  -- 4. Moore minimization: 4-state redundantParityMealy collapses to exactly 2 states
  minimizeMealy redundantParityMealy $ \quotMap (minM :: Mealy Bit Bit (Fin n)) -> do
    finiteCard (Proxy @(Fin n)) @?= 2
    forM_ (finiteValues @RedundantParity) $ \s0 -> do
      let (_, expected) = evalMealyPure redundantParityMealy s0 bits
          (_, minimized) = evalMealyPure minM (quotMap s0) bits
      minimized @?= expected

  -- 5. Behavioral synchronization product in Mealy(Bit, Bit)
  productMealy redundantParityMealy parityMealy $ \p1 p2 (prodM :: Mealy Bit Bit (Fin n)) -> do
    finiteCard (Proxy @(Fin n)) @?= 4
    forM_ (finiteValues @(Fin n)) $ \q0 -> do
      let (_, oProd) = evalMealyPure prodM q0 bits
          (_, o1) = evalMealyPure redundantParityMealy (p1 q0) bits
          (_, o2) = evalMealyPure parityMealy (p2 q0) bits
      oProd @?= o1
      oProd @?= o2

--------------------------------------------------------------------------------
-- Fused Stream -> MealyC -> Fold Hylomorphism
--------------------------------------------------------------------------------

streamHyloKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
streamHyloKernel initStRaw n = do
  let inpStream = fmap (\i -> unsafeTag (i `remainder` 3)) (rangeS 0 n)
  (finalSt, total) <-
    hyloMealy
      (fmap fromIntegral (liftMealyC mod3Mealy))
      initStRaw
      inpStream
      sumF
  pure (finalSt * 100000 + total)

unit_mealy_stream_hylomorphism :: IO ()
unit_mealy_stream_hylomorphism = do
  cfg <- getMealyTestConfig
  withJanusC cfg (streamHyloKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forM_ [(M0, 0), (M0, 12), (M1, 17), (M2, 25)] $ \(s0, n) -> do
      let inputs = [fromFinite (fromIntegral (i `mod` 3)) | i <- [0 .. n - 1 :: Int64]]
          (expSt, expOuts) = evalMealyPure mod3Mealy s0 inputs
          expected = fromIntegral (toFinite expSt) * 100000 + sum expOuts
      Identity resIO <- streamHyloKernel @IO @Identity (Identity (fromIntegral (toFinite s0))) (Identity n)
      resC <- fC (fromIntegral (toFinite s0)) n
      resIO @?= expected
      resC @?= expected

--------------------------------------------------------------------------------
-- Single-Datatype HKD Lexer (`LexState f` for BOTH States & Payloads!)
--------------------------------------------------------------------------------

-- | One datatype serves both as the finite state skeleton (@LexState Proxy@)
-- and as the payload-carrying transition result (@LexState e@), with identical
-- constructor tags derived automatically via @Generic@ ('Finite' & 'HasTag').
data LexState f
  = Normal (f Int64)
  | InQuote (f Word8)
  | Escaped
  deriving (Generic)

instance Finite (LexState Proxy)

instance HasTag (LexState f)

-- | Total byte-stream CSV lexer using ONLY @LexState@ (via 'runStateMachineBufferAuto'):
-- counts unquoted commas, backslash escapes, and sum of escaped bytes.
csvLexKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  e (Ptr Int64) ->
  m ()
csvLexKernel initStRaw buf len outStats = do
  commasRef <- newRef (0 :: e Int64)
  escapesRef <- newRef (0 :: e Int64)
  escSumRef <- newRef (0 :: e Int64)
  let quoteByte = fromIntegral (ord '"') :: e Word8
      commaByte = fromIntegral (ord ',') :: e Word8
      bslashByte = fromIntegral (ord '\\') :: e Word8
      step :: LexState Proxy -> e Word8 -> ContT (Tag e (LexState Proxy)) m (LexState e)
      step = \case
        Normal _ -> \ch ->
          ifThenElseC
            (ch `eq` quoteByte)
            (pure (InQuote 0))
            ( ifThenElseC
                (ch `eq` commaByte)
                (pure (Normal 1))
                (pure (Normal 0))
            )
        InQuote _ -> \ch ->
          ifThenElseC
            (ch `eq` bslashByte)
            (pure Escaped)
            ( ifThenElseC
                (ch `eq` quoteByte)
                (pure (Normal 0))
                (pure (InQuote 0))
            )
        Escaped -> \ch -> do
          lift (modifyRef escapesRef (+ 1))
          pure (InQuote ch)
      handlePayload :: LexState e -> m ()
      handlePayload = \case
        Normal inc -> modifyRef commasRef (+ inc)
        InQuote esc -> modifyRef escSumRef (+ toIntegral esc)
        Escaped -> pure ()
  finalSt <- runMachineBuffer step id handlePayload (unsafeTag initStRaw) buf len
  commas <- readRef commasRef
  escapes <- readRef escapesRef
  escSum <- readRef escSumRef
  M.pokeElemOff outStats (getTag finalSt) 0
  M.pokeElemOff outStats commas 1
  M.pokeElemOff outStats escapes 2
  M.pokeElemOff outStats escSum 3

-- | Same single @LexState@ datatype with early abort on @'!'@ carrying the
-- offending @e Word8@ via @'GotoResult' (e Word8) (LexState e)@ and the exact
-- same 'runMachineBuffer' runner!
csvLexAbortKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  e (Ptr Int64) ->
  m ()
csvLexAbortKernel initStRaw buf len outStats = do
  commasRef <- newRef (0 :: e Int64)
  escSumRef <- newRef (0 :: e Int64)
  abortedRef <- newRef (-1 :: e Int64)
  let quoteByte = fromIntegral (ord '"') :: e Word8
      commaByte = fromIntegral (ord ',') :: e Word8
      bslashByte = fromIntegral (ord '\\') :: e Word8
      bangByte = fromIntegral (ord '!') :: e Word8
      step :: LexState Proxy -> e Word8 -> ContT (Tag e (LexState Proxy)) m (GotoResult (e Word8) (LexState e))
      step = \case
        Normal _ -> \ch ->
          ifThenElseC
            (ch `eq` bangByte)
            (pure (Halt ch))
            ( ifThenElseC
                (ch `eq` quoteByte)
                (pure (Next (InQuote 0)))
                ( ifThenElseC
                    (ch `eq` commaByte)
                    (pure (Next (Normal 1)))
                    (pure (Next (Normal 0)))
                )
            )
        InQuote _ -> \ch ->
          ifThenElseC
            (ch `eq` bslashByte)
            (pure (Next Escaped))
            ( ifThenElseC
                (ch `eq` quoteByte)
                (pure (Next (Normal 0)))
                (pure (Next (InQuote 0)))
            )
        Escaped -> \ch ->
          pure (Next (InQuote ch))
      handleResult = \case
        Halt bad -> writeRef abortedRef (toIntegral bad)
        Next (Normal inc) -> modifyRef commasRef (+ inc)
        Next (InQuote esc) -> modifyRef escSumRef (+ toIntegral esc)
        Next Escaped -> pure ()
  finalSt <- runMachineBuffer step id handleResult (unsafeTag initStRaw) buf len
  commas <- readRef commasRef
  escSum <- readRef escSumRef
  aborted <- readRef abortedRef
  M.pokeElemOff outStats (getTag finalSt) 0
  M.pokeElemOff outStats commas 1
  M.pokeElemOff outStats escSum 2
  M.pokeElemOff outStats aborted 3

unit_mealy_single_datatype_hkd_lexer :: IO ()
unit_mealy_single_datatype_hkd_lexer = do
  -- Confirm LexState Proxy (Finite) and LexState Identity (HasTag) align 1-to-1!
  finiteCard (Proxy @(LexState Proxy)) @?= 3
  tagCount (Proxy @(LexState Identity)) @?= 3
  toFinite (Normal Proxy) @?= tagIndex (Normal (Identity 1))
  toFinite (InQuote Proxy) @?= tagIndex (InQuote (Identity 65))
  toFinite (Escaped :: LexState Proxy) @?= tagIndex (Escaped :: LexState Identity)

  cfg <- getMealyTestConfig

  -- 1. Total lexer: a,"b,c\"d\\e",f,g
  -- Unquoted commas: 3; escapes: 2 ('"'=34 and '\\'=92, sum=126); final state: Normal (0)
  let sample = "a,\"b,c\\\"d\\\\e\",f,g"
      bytes = map (fromIntegral . ord) sample :: [Word8]
      n = fromIntegral (length bytes) :: Int64
      normalIdx = fromIntegral (toFinite (Normal Proxy)) :: Int64
      expectedTotal = [normalIdx, 3, 2, fromIntegral (ord '"' + ord '\\') :: Int64]

  withArray bytes $ \pIn ->
    withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
      csvLexKernel @IO @Identity (Identity normalIdx) (Identity pIn) (Identity n) (Identity pStats)
      resIO <- mapM (peekElemOff pStats) [0 .. 3]
      resIO @?= expectedTotal

  withJanusC cfg (csvLexKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    withArray bytes $ \pIn ->
      withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
        fC normalIdx pIn n pStats
        resC <- mapM (peekElemOff pStats) [0 .. 3]
        resC @?= expectedTotal

  -- 2. Early-abort lexer via Either (e Word8) (LexState e):
  withJanusC cfg (csvLexAbortKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forM_
      [ ("a,\"b\\\"c\",d,e", [normalIdx, 3, fromIntegral (ord '"'), -1 :: Int64]),
        ("a,\"b\\\"c\"!d,e", [normalIdx, 1, fromIntegral (ord '"'), fromIntegral (ord '!') :: Int64])
      ]
      $ \(inpStr, expected) -> do
        let bs = map (fromIntegral . ord) inpStr :: [Word8]
            lenBs = fromIntegral (length bs) :: Int64
        withArray bs $ \pIn ->
          withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
            csvLexAbortKernel @IO @Identity (Identity normalIdx) (Identity pIn) (Identity lenBs) (Identity pStats)
            resIO <- mapM (peekElemOff pStats) [0 .. 3]
            resIO @?= expected
        withArray bs $ \pIn ->
          withArray (replicate 4 (0 :: Int64)) $ \pStats -> do
            fC normalIdx pIn lenBs pStats
            resC <- mapM (peekElemOff pStats) [0 .. 3]
            resC @?= expected

--------------------------------------------------------------------------------
-- Runtime-Guarded Transition Inside a Static Finite-Alphabet Machine
--------------------------------------------------------------------------------

data GateState = Open | Locked
  deriving (Eq, Ord, Enum, Bounded, Show)
  deriving (Finite) via FiniteEnum GateState

-- | Static finite-alphabet (@Bit@) machine that uses 'ifThenElseC' on a
-- runtime threshold @Ref@ to transition from 'Open' to 'Locked' once @limit@
-- 'One' bits have been seen — compiled under BOTH 'TransitionThreaded' and
-- 'StateThreaded'!
guardedGateKernel ::
  forall m e.
  (CmdJanus m e) =>
  CompileConfig ->
  e Int64 ->
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  m (e Int64)
guardedGateKernel cfg initStRaw limit buf len = do
  seenOnes <- newRef (0 :: e Int64)
  let gate :: MealyC m e Bit (e Int64)
      gate = mealyC $ \case
        Open -> \case
          Zero -> pure (0 ~> Open)
          One -> do
            c <- lift (readRef seenOnes)
            let c' = c + 1
            lift (writeRef seenOnes c')
            ifThenElseC
              (c' `ge` limit)
              (pure (100 ~> Locked))
              (pure (1 ~> Open))
        Locked -> \_ ->
          pure (0 ~> Locked)
  (finalSt, total) <-
    withFold sumF (runMealyBufferWith cfg gate (unsafeTag . toIntegral) initStRaw buf len)
  pure (finalSt * 10000 + total)

unit_mealy_runtime_guarded_static_alphabet :: IO ()
unit_mealy_runtime_guarded_static_alphabet = do
  cfg <- getMealyTestConfig
  -- Bits: [1, 0, 1, 1, 1] with limit = 3:
  -- 1 -> c'=1 (+1, Open), 0 -> (+0, Open), 1 -> c'=2 (+1, Open),
  -- 1 -> c'=3 >= 3 (+100, Locked), 1 -> (+0, Locked) => final=Locked(1), total=102 => 10102
  let bits = [1, 0, 1, 1, 1 :: Word8]
      n = fromIntegral (length bits) :: Int64
      expected = 10102 :: Int64
  forM_ [CompileConfig TransitionThreaded, CompileConfig StateThreaded] $ \mCfg -> do
    withArray bits $ \pIn -> do
      Identity resIO <- guardedGateKernel @IO @Identity mCfg 0 3 (Identity pIn) (Identity n)
      resIO @?= expected
    withJanusC cfg (guardedGateKernel @JanusCMCSE @JanusCCSE mCfg) $ \fC ->
      withArray bits $ \pIn -> do
        resC <- fC 0 3 pIn n
        resC @?= expected

--------------------------------------------------------------------------------
-- Hedgehog Property: Pure vs IO vs Compiled C Across Unpointed States & Inputs
--------------------------------------------------------------------------------

mod3BufferKernel ::
  forall m e.
  (CmdJanus m e) =>
  CompileConfig ->
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  m (e Int64)
mod3BufferKernel cfg initStRaw ptr len = do
  (finalSt, total) <-
    withFold
      sumF
      ( runMealyBufferWith
          cfg
          (fmap fromIntegral (liftMealyC mod3Mealy))
          (unsafeTag . toIntegral)
          initStRaw
          ptr
          len
      )
  pure (finalSt * 1000000 + total)

--------------------------------------------------------------------------------
-- `MealyC` Arrow, ArrowChoice, `proc` Notation, & Numeric Instances
--------------------------------------------------------------------------------

-- | Demonstrates Arrow composition ('>>>', 'proc', '&&&', '+++', '|||'),
-- 'Num' lifting ('+', '*'), 'arrM', and 'tapMealyC' compiling cleanly to C!
arrowPipelineKernel ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 ->
  e (Ptr Word8) ->
  e Int64 ->
  m (e Int64)
arrowPipelineKernel initStRaw buf len = do
  sideEffects <- newRef (0 :: e Int64)
  let p1 :: MealyC m e Bit Bit
      p1 = liftMealyC parityMealy
      -- Arrow proc notation + ArrowChoice (route Zero left, One right) + Num lifting!
      routed :: MealyC m e Bit (e Int64)
      routed = proc bitIn -> do
        pBit <- p1 -< bitIn
        let tagged = case pBit of
              Zero -> Left bitIn
              One -> Right bitIn
        -- Left branch runs a second parity machine; right branch doubles bit tag
        res <- (p1 >>> arr (\b -> fromIntegral (toFinite b) * 10 :: e Int64)) ||| arr (\b -> fromIntegral (toFinite b) + 100 :: e Int64) -< tagged
        returnA -< res
      -- Combine with Num (+, *) and effectful arrM / tapMealyC
      pipeline :: MealyC m e Bit (e Int64)
      pipeline =
        tapMealyC (\_ out -> modifyRef sideEffects (+ out)) $
          (routed * 2 + 1) >>> arrM (\x -> pure (x + 3))
  (finalSt, total) <- hyloMealyBuffer pipeline (unsafeTag . toIntegral) initStRaw buf len sumF
  eff <- readRef sideEffects
  pure (finalSt * 1000000 + total + eff)

unit_mealy_arrow_and_typeclasses :: IO ()
unit_mealy_arrow_and_typeclasses = do
  -- State counts compose multiplicatively under >>> / <*> / +++
  let p = liftMealyC parityMealy :: MealyC IO Identity Bit Bit
  mealyStateCount p @?= 2
  mealyStateCount (p >>> p) @?= 4
  mealyStateCount (p &&& p) @?= 4
  mealyStateCount (p +++ p) @?= 4
  mealyStateCount (coproductMealyC p p) @?= 4
  mealyStateCount (arr id :: MealyC IO Identity Bit Bit) @?= 1

  cfg <- getMealyTestConfig
  let bits = [1, 0, 1, 1, 0, 1 :: Word8]
      n = fromIntegral (length bits) :: Int64
  withJanusC cfg (arrowPipelineKernel @JanusCMCSE @JanusCCSE) $ \fC ->
    forM_ [0, 1, 2, 3 :: Int64] $ \s0 -> do
      withArray bits $ \pIn -> do
        Identity resIO <- arrowPipelineKernel @IO @Identity (Identity s0) (Identity pIn) (Identity n)
        resC <- fC s0 pIn n
        resC @?= resIO

hprop_mealy_pure_io_c_equivalence :: Property
hprop_mealy_pure_io_c_equivalence = property $ do
  s0 <- forAll (Gen.element (finiteValues @Mod3))
  syms <- forAll (Gen.list (Range.linear 0 40) (Gen.element (finiteValues @Sym3)))
  strat <- forAll (Gen.element [TransitionThreaded, StateThreaded])
  let (expSt, expOuts) = evalMealyPure mod3Mealy s0 syms
      expected = fromIntegral (toFinite expSt) * 1000000 + sum expOuts
      bytes = map (fromIntegral . toFinite) syms :: [Word8]
      n = fromIntegral (length bytes) :: Int64
      mCfg = CompileConfig strat
  resIO <-
    evalIO $
      withArray bytes $ \pIn -> do
        Identity v <- mod3BufferKernel @IO @Identity mCfg (Identity (fromIntegral (toFinite s0))) (Identity pIn) (Identity n)
        pure v
  resIO === expected

  resC <-
    evalIO $ do
      cfg <- getMealyTestConfig
      withJanusC cfg (mod3BufferKernel @JanusCMCSE @JanusCCSE mCfg) $ \fC ->
        withArray bytes $ \pIn ->
          fC (fromIntegral (toFinite s0)) pIn n
  resC === expected

