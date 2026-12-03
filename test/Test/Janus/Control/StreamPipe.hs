{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Control.StreamPipe where

import Control.Applicative (Alternative (..))
import Control.Arrow (Arrow (..), ArrowPlus (..), ArrowZero (..))
import Control.Category ((>>>))
import Control.Lens ((&), (.~))
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import qualified Data.Semialign as SA
import Data.These (These (..))
import Data.Zip (zip, zipWith, Zippy (..))
import GHC.Generics (Generic)
import Janus.Backend.C (JanusCCSE, JanusCMCSE, withJanusC)
import Janus.Backend.C.Build (cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Command.Case (CmdCase)
import Janus.Command.Cond (CmdCond)
import Janus.Command.Ref (CmdRef, modifyRef, newRef, readRef)
import Janus.Command.While (CmdWhile)
import Janus.Control.Drain (drainFold, drainLength, drainSum, runDrain)
import Janus.Control.Fold (lengthF, sumF)
import Janus.Control.Mealy
  ( Finite (..),
    FiniteEnum (..),
    MealyC,
    liftMealyC,
    mealy,
    unsafeTag,
    (~>),
  )
import Janus.Control.Pipe
  ( Pipe,
    branchPipe,
    decodePipe,
    delayP,
    dropP,
    equalizerPipe,
    fiberProductPipe,
    filterP,
    foldToDrain,
    hyloPipe,
    mealyToPipe,
    mealyToPipeRef,
    onStopP,
    onYieldP,
    parallelPipe,
    pipeM,
    premapPipeD,
    productPipe,
    pullbackPipe,
    runPipe,
    switchPipe,
    takeP,
    tapPipe,
  )
import Janus.Control.Stream
  ( Stream,
    alignWithS,
    bracketS,
    dropS,
    filterS,
    rangeS,
    runStream,
    scanS,
    streamM,
    takeS,
    theseS,
  )
import Janus.Expression.Bool (ExpBool)
import Janus.Expression.Eq (ExpEq, eq)
import Janus.Expression.Integral (ExpIntegral, remainder)
import Janus.Expression.Ord (ExpOrd, lt)
import Janus.Typed (JanusTyped)
import Prelude hiding (zip, zipWith)
import System.Environment (getEnv)
import Test.Tasty.HUnit ((@?=))

pipelineSum ::
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpOrd e Int64,
    ExpIntegral e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
pipelineSum n =
  let evens = filterP (\x -> (x `remainder` 2) `eq` 0)
      window = dropP 2 >>> takeP 4
      doubled = pipeM (\x -> pure (x * 2))
   in runDrain drainSum $ runPipe (evens >>> window >>> doubled) (rangeS 0 n)

unit_pipe_stream_io_and_c :: IO ()
unit_pipe_stream_io_and_c = do
  -- Evens in [0..19]: 0,2,4,6,8,10,12,14,16,18 -> drop 2: 4,6,8,10 -> take 4: 4,6,8,10 -> *2: 8+12+16+20 = 56
  Identity resIO <- pipelineSum @IO @Identity 20
  resIO @?= 56

  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  resC <- withJanusC cfg (pipelineSum @JanusCMCSE @JanusCCSE) (\f -> f 20)
  resC @?= 56

cartesianWeightedSum ::
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
cartesianWeightedSum n =
  runDrain drainSum $ do
    i <- rangeS 0 n
    j <- rangeS 0 i
    pure (10 * i + j)

unit_stream_monad_bind :: IO ()
unit_stream_monad_bind = do
  -- i = 0: empty inner stream (rangeS 0 0) -> must not stop outer stream!
  -- i = 1: j = 0 -> 10
  -- i = 2: j = 0, 1 -> 20 + 21 = 41
  -- i = 3: j = 0, 1, 2 -> 30 + 31 + 32 = 93
  -- Total = 144
  Identity resIO <- cartesianWeightedSum @IO @Identity 4
  resIO @?= 144

  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  resC <- withJanusC cfg (cartesianWeightedSum @JanusCMCSE @JanusCCSE) (\f -> f 4)
  resC @?= 144

unit_stream_combinators_and_bracket :: IO ()
unit_stream_combinators_and_bracket = do
  -- dropS over filtered stream (must skip Skips and stop cleanly when n > remaining elements)
  let evens = filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS (0 :: Identity Int64) 10)
  -- evens: 0, 2, 4, 6, 8 -> dropS 2: 4, 6, 8 -> takeS 2: 4, 6 -> sum = 10
  Identity s1 <- runDrain drainSum (takeS 2 (dropS 2 evens))
  s1 @?= 10

  -- dropS past stream end -> 0 elements
  Identity lenEmpty <- runDrain drainLength (dropS 10 evens)
  lenEmpty @?= 0

  -- zipWith + scanS + delayP
  let zipped = zipWith (+) (rangeS (1 :: Identity Int64) 5) (scanS 0 (+) (rangeS 1 5))
  -- range: 1,2,3,4; scan: 1,3,6,10; zipped: 2,5,9,14 -> delayP 100: 100,2,5,9 -> sum = 116
  Identity s2 <- runDrain drainSum (runPipe (delayP 100) zipped)
  s2 @?= 116

  -- bracketS setup & teardown verification
  released <- newIORef False
  acc <- newRef (0 :: Identity Int64)
  let sBracket =
        bracketS
          (pure (10 :: Int64))
          (\_ -> writeIORef released True)
          (\base -> streamM (rangeS (0 :: Identity Int64) 3) (\x -> modifyRef acc (+ (x + Identity base))))
  runStream sBracket
  Identity total <- readRef acc
  wasReleased <- readIORef released
  total @?= 33
  wasReleased @?= True

alternativeStreamDigest ::
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpOrd e Int64,
    ExpIntegral e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
alternativeStreamDigest n =
  let evens = filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS 1 n)
      combined = empty <|> evens <|> pure 7 <|> rangeS 8 10 <|> empty
   in runDrain (drainFold 0 (\acc x -> acc * 10 + x)) combined

alternativeBindDigest ::
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
alternativeBindDigest n =
  runDrain (drainFold 0 (\acc x -> acc * 10 + x)) $ do
    i <- rangeS 1 3 <|> pure n
    pure i <|> pure (i + 1)

alternativeZipSum ::
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpOrd e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
alternativeZipSum n =
  let lhs = empty <|> rangeS 1 3 <|> empty <|> rangeS 3 n <|> empty
      rhs = rangeS 10 20
   in runDrain drainSum $ zipWith (\a b -> 100 * a + b) lhs rhs

unit_stream_alternative :: IO ()
unit_stream_alternative = do
  -- empty yields 0 elements
  Identity lenEmpty <- runDrain drainLength (empty :: Stream IO (Identity Int64))
  lenEmpty @?= 0

  -- Sequential concatenation with empty, filtered stream (Skips), pure, and rangeS in IO and C
  -- n = 6 -> evens in [1..5]: 2, 4; then 7; then 8, 9 -> 24789
  Identity digestIO <- alternativeStreamDigest @IO @Identity 6
  digestIO @?= 24789

  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  digestC <- withJanusC cfg (alternativeStreamDigest @JanusCMCSE @JanusCCSE) (\f -> f 6)
  digestC @?= 24789

  -- Interaction with Monad (>>=): i in [1, 2, 5] >>= [i, i + 1] -> [1, 2, 2, 3, 5, 6] -> 122356
  Identity bindIO <- alternativeBindDigest @IO @Identity 5
  bindIO @?= 122356

  bindC <- withJanusC cfg (alternativeBindDigest @JanusCMCSE @JanusCCSE) (\f -> f 5)
  bindC @?= 122356

  -- Lockstep zipWith across (<|>) and empty transitions (no spurious Skip ticks) in IO and C:
  -- n = 5 -> (1,10), (2,11), (3,12), (4,13) -> 110 + 211 + 312 + 413 = 1046
  Identity zipIO <- alternativeZipSum @IO @Identity 5
  zipIO @?= 1046

  zipC <- withJanusC cfg (alternativeZipSum @JanusCMCSE @JanusCCSE) (\f -> f 5)
  zipC @?= 1046

  -- Step-level Alternative laws under lockstep zipWith
  let s1 = rangeS (1 :: Identity Int64) 3 -- 1, 2
      s2 = rangeS 3 6 -- 3, 4, 5
      s3 = rangeS 6 8 -- 6, 7
      sRef = rangeS (10 :: Identity Int64) 30
      foldDigits = runDrain (drainFold 0 (\acc x -> acc * 10 + x))
  Identity baseZip <- foldDigits (zipWith (+) s1 sRef)
  Identity leftIdZip <- foldDigits (zipWith (+) (empty <|> s1) sRef)
  Identity rightIdZip <- foldDigits (zipWith (+) (s1 <|> empty) sRef)
  leftIdZip @?= baseZip
  rightIdZip @?= baseZip

  Identity assocL <- foldDigits (zipWith (+) ((s1 <|> s2) <|> s3) sRef)
  Identity assocR <- foldDigits (zipWith (+) (s1 <|> (s2 <|> s3)) sRef)
  assocL @?= assocR

  -- dropS 1 >>> takeS 3 across s1 (1, 2) <|> s2 (3, 4, 5) -> 2, 3, 4 -> 234
  Identity sliced <- foldDigits (takeS 3 (dropS 1 (s1 <|> s2)))
  sliced @?= 234

  stepsLeft <- newIORef (0 :: Int)
  let effLeft = takeS 1 (streamM (rangeS (1 :: Identity Int64) 10) (\x -> modifyIORef' stepsLeft (+ 1) >> pure x))
  Identity effRes <- foldDigits (effLeft <|> rangeS 2 6)
  effRes @?= 12345
  leftCount <- readIORef stepsLeft
  leftCount @?= 2

  -- Early termination via takeS still runs bracketS teardown for both branches
  relLeft <- newIORef False
  relRight <- newIORef False
  let leftB = bracketS (pure ()) (\_ -> writeIORef relLeft True) (\_ -> rangeS (1 :: Identity Int64) 4)
      rightB = bracketS (pure ()) (\_ -> writeIORef relRight True) (\_ -> rangeS 4 7)
  Identity early <- foldDigits (takeS 2 (leftB <|> rightB))
  early @?= 12
  wasRelLeft <- readIORef relLeft
  wasRelRight <- readIORef relRight
  wasRelLeft @?= True
  wasRelRight @?= True

--------------------------------------------------------------------------------
-- Pipe Typeclasses, Categorical Combinators, & MealyC / Fold Bridges
--------------------------------------------------------------------------------

data Lane3 = Lane0 | Lane1 | Lane2
  deriving (Eq, Ord, Enum, Bounded, Show, Generic)
  deriving (Finite) via FiniteEnum Lane3

pipeCategoricalKernel ::
  forall m e.
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdCase m e,
    CmdWhile m e,
    ExpBool e,
    ExpEq e Int64,
    ExpOrd e Int64,
    ExpIntegral e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
pipeCategoricalKernel n = do
  -- 1. ArrowPlus (<+>) fallback on Skip + zeroArrow + Num lifting (negate, *, +)
  let classified :: Pipe m (e Int64) (e Int64)
      classified =
        zeroArrow
          <+> (filterP (\x -> (x `remainder` 3) `eq` 0) >>> arr (* 100))
          <+> (filterP (\x -> (x `remainder` 2) `eq` 0) >>> arr (* 10))
          <+> (arr (+ 1) * 2 - negate (pure 1))
  -- For x in [0..5]:
  -- 0 -> 0; 1 -> (2*2 - (-1))=5; 2 -> 20; 3 -> 300; 4 -> 40; 5 -> (6*2 - (-1))=13 => sum = 378
  s1 <- hyloPipe classified sumF (rangeS 0 n)

  -- 2. branchPipe with stateful branches: untouched branch MUST NOT advance its state!
  let branched :: Pipe m (e Int64) (e Int64)
      branched =
        branchPipe
          (\x -> (x `remainder` 2) `eq` 0)
          (delayP 10)
          (delayP 100)
  -- For x in [0..5]:
  -- 0 (even) -> 10 (state=0); 1 (odd) -> 100 (state=1); 2 (even) -> 0 (state=2);
  -- 3 (odd) -> 1 (state=3); 4 (even) -> 2 (state=4); 5 (odd) -> 3 (state=5) => sum = 116
  s2 <- runDrain (premapPipeD branched (foldToDrain sumF)) (rangeS 0 n)

  -- 3. switchPipe over Finite Lane3 with stateful arm + tapPipe/onYieldP/onStopP hooks
  yieldedSum <- newRef (0 :: e Int64)
  stoppedCount <- newRef (0 :: e Int64)
  let switched :: Pipe m (e Int64) (e Int64)
      switched =
        onStopP (modifyRef stoppedCount (+ 1)) $
          onYieldP (\y -> modifyRef yieldedSum (+ y)) $
            tapPipe (\_ _ -> pure ()) $
              switchPipe (\x -> unsafeTag (x `remainder` 3)) $ \case
                Lane0 -> arr (* 1)
                Lane1 -> delayP 7
                Lane2 -> arr (+ 20)
  -- For x in [0..5]:
  -- 0 (L0)->0; 1 (L1)->7 (st=1); 2 (L2)->22; 3 (L0)->3; 4 (L1)->1 (st=4); 5 (L2)->25 => sum = 58
  s3 <- hyloPipe switched sumF (rangeS 0 n)
  ySum <- readRef yieldedSum
  stCnt <- readRef stoppedCount

  -- 4. equalizerPipe: agrees where (x `rem` 2) == (x `rem` 3) -> x = 0 (0==0), x = 1 (1==1) => sum = 1
  let eqP = equalizerPipe eq (arr (`remainder` 2)) (arr (`remainder` 3))
  s4 <- hyloPipe eqP sumF (rangeS 0 n)

  -- 5. pullbackPipe & fiberProductPipe on paired streams (x, y) where x in [0..5], y in [2..7]
  -- Agree when (x `rem` 3) == (y `rem` 2):
  -- (0,2):0==0 -> c=0, x+y=2; (1,3):1==1 -> c=1, x+y=4; (2,4):2!=0; (3,5):0!=1; (4,6):1!=0; (5,7):2!=1
  let pairs = zip (rangeS 0 n) (rangeS 2 (n + 2))
      pb = pullbackPipe eq (arr (`remainder` 3)) (arr (`remainder` 2))
      fp = fiberProductPipe eq (arr (`remainder` 3)) (arr (`remainder` 2)) >>> arr (uncurry (+))
  s5 <- hyloPipe pb sumF pairs
  s6 <- hyloPipe fp sumF pairs

  -- 6. productPipe & parallelPipe lockstep pairing
  -- productPipe (arr (+1)) (arr (*2)) on [0..5]: sum of (x+1 + 2x) = sum (3x+1) = 45 + 6 = 51
  s7 <- hyloPipe (productPipe (arr (+ 1)) (arr (* 2)) >>> arr (uncurry (+))) sumF (rangeS 0 n)
  -- parallelPipe (arr (+1)) (arr (*10)) on (0,2)..(5,7): sum of (x+1 + 10*(x+2)) = 21 + 270 = 291
  -- Wait: sum_{x=0}^5 (x+1) = 21; sum_{x=0}^5 10*(x+2) = 10*(2+3+4+5+6+7) = 270 => 291
  s8 <- hyloPipe (parallelPipe (arr (+ 1)) (arr (* 10)) >>> arr (uncurry (+))) sumF pairs

  -- Count check via foldToDrain lengthF on equalizer (2 elements)
  eqLen <- hyloPipe eqP lengthF (rangeS 0 n)

  pure (s1 + s2 + s3 + ySum + stCnt * 1000 + s4 + s5 + s6 + s7 + s8 + eqLen * 10000)

unit_pipe_categorical_and_typeclasses :: IO ()
unit_pipe_categorical_and_typeclasses = do
  -- Expected for n = 6:
  -- s1=378, s2=116, s3=58, ySum=58, stCnt=1 (1000), s4=1, s5=1, s6=6, s7=51, s8=291, eqLen=2 (20000)
  -- Total = 378+116+58+58+1000+1+1+6+51+291+20000 = 21960
  let expected = 21960 :: Int64
  Identity resIO <- pipeCategoricalKernel @IO @Identity 6
  resIO @?= expected

  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  resC <- withJanusC cfg (pipeCategoricalKernel @JanusCMCSE @JanusCCSE) (\f -> f 6)
  resC @?= expected

data Toggle = T0 | T1
  deriving (Eq, Ord, Enum, Bounded, Show, Generic)
  deriving (Finite) via FiniteEnum Toggle

pipeMealyBridgeKernel ::
  forall m e.
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdCase m e,
    CmdWhile m e,
    ExpBool e,
    ExpEq e Int64,
    ExpOrd e Int64,
    ExpIntegral e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  e Int64 ->
  m (e Int64)
pipeMealyBridgeKernel initSt n = do
  let parityMachine :: MealyC m e Toggle (e Int64)
      parityMachine = liftMealyC $ mealy $ \s inp -> case (s, inp) of
        (T0, T0) -> 0 ~> T0
        (T0, T1) -> 1 ~> T1
        (T1, T0) -> 1 ~> T1
        (T1, T1) -> 0 ~> T0

  -- 1. Embed MealyC inside a Pipe with filterP + takeP + decodePipe + mealyToPipeRef
  stRef <- newRef initSt
  let pipe1 :: Pipe m (e Int64) (e Int64)
      pipe1 =
        filterP (\x -> x `lt` 8)
          >>> takeP 5
          >>> decodePipe (\x -> unsafeTag (x `remainder` 2))
          >>> mealyToPipeRef stRef parityMachine
  -- Inputs [0..n-1] for n=10 -> filter (<8): 0..7 -> rem 2: 0,1,0,1,0,1,0,1 -> take 5: 0,1,0,1,0
  -- Starting from T0 (0): 0->(0,T0), 1->(1,T1), 0->(1,T1), 1->(0,T0), 0->(0,T0) => sum = 2, finalSt = 0
  -- Starting from T1 (1): 0->(1,T1), 1->(0,T0), 0->(0,T0), 1->(1,T1), 0->(1,T1) => sum = 3, finalSt = 1
  total1 <- hyloPipe pipe1 sumF (rangeS 0 n)
  finalSt <- readRef stRef

  -- 2. Convenience mealyToPipe (self-allocated Ref) over dynamic inputs (no decodePipe needed!)
  let dynParity :: MealyC m e (e Int64) (e Int64)
      dynParity = liftMealyC $ mealy $ \s x -> case s of
        T0 -> x ~> T1
        T1 -> (x * 10) ~> T0
  -- For [0..4] (takeP 5) starting from T0: 0, 10, 2, 30, 4 => sum = 46
  total2 <- hyloPipe (takeP 5 >>> mealyToPipe 0 dynParity) sumF (rangeS 0 n)

  pure (finalSt * 10000 + total1 * 100 + total2)

unit_pipe_mealy_bridge :: IO ()
unit_pipe_mealy_bridge = do
  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  withJanusC cfg (pipeMealyBridgeKernel @JanusCMCSE @JanusCCSE) $ \fC -> do
    -- initSt = 0 -> finalSt=0, total1=2, total2=46 => 246
    Identity rIO0 <- pipeMealyBridgeKernel @IO @Identity 0 10
    rC0 <- fC 0 10
    rIO0 @?= 246
    rC0 @?= 246

    -- initSt = 1 -> finalSt=1, total1=3, total2=46 => 10346
    Identity rIO1 <- pipeMealyBridgeKernel @IO @Identity 1 10
    rC1 <- fC 1 10
    rIO1 @?= 10346
    rC1 @?= 10346

--------------------------------------------------------------------------------
-- `theseS` / `alignWithS`: Skip-Invariance, Stop-Safety, & Semialign Laws
--------------------------------------------------------------------------------

theseKernel ::
  forall m e.
  ( Monad m,
    CmdRef m e,
    CmdCond m e,
    CmdWhile m e,
    ExpBool e,
    ExpEq e Int64,
    ExpOrd e Int64,
    ExpIntegral e Int64,
    Num (e Int64),
    JanusTyped e Int64,
    JanusTyped e Bool
  ) =>
  e Int64 ->
  m (e Int64)
theseKernel n = do
  let encode :: These (e Int64) (e Int64) -> e Int64
      encode = \case
        This a -> 100 + a
        That b -> 200 + b
        These a b -> 300 + a * 10 + b
      digest :: Stream m (e Int64) -> m (e Int64)
      digest = runDrain (drainFold 0 (\acc x -> acc * 1000 + x))

  -- 1. Skip-invariance: [0, 1] aligned with filterS isEven [1..4] = [2, 4]
  -- Expected: [These 0 2, These 1 4] -> [302, 314] -> digest = 302314
  let evens = filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS 1 (n + 1))
  dSkip <- digest (alignWithS encode (rangeS 0 2) evens)

  -- 2. Right longer than left with Skips on left:
  -- dropS 2 [0..3] = [2, 3] aligned with [10, 11, 12]
  -- Expected: [These 2 10, These 3 11, That 12] -> [330, 341, 212] -> digest = 330341212
  dRightLonger <- digest (alignWithS encode (dropS 2 (rangeS 0 n)) (rangeS 10 13))

  -- 3. Left longer than right + never re-poll stopped right stream!
  rightPolls <- newRef (0 :: e Int64)
  let shortRight =
        takeS 1 $
          streamM (rangeS 5 15) (\x -> modifyRef rightPolls (+ 1) >> pure x)
  -- [1, 2, 3] aligned with [5]: [These 1 5, This 2, This 3] -> [315, 102, 103] -> digest = 315102103
  -- shortRight must be polled only twice (once to yield 5, once to emit Stop), NEVER on elements 2 & 3!
  dLeftLonger <- digest (alignWithS encode (rangeS 1 n) shortRight)
  polls <- readRef rightPolls

  -- 4. Semialign associativity on nested `theseS` (no RefCell needed on `These`!):
  let s1 = filterS (\x -> (x `remainder` 2) `eq` 0) (rangeS 0 n) -- [0, 2]
      s2 = rangeS 1 4 -- [1, 2, 3]
      s3 = dropS 1 (rangeS 0 2) -- [1]
      enc3L = \case
        These (These a b) c -> 1000 + a * 100 + b * 10 + c
        These (This a) c -> 2000 + a * 100 + c
        These (That b) c -> 3000 + b * 10 + c
        This (These a b) -> 4000 + a * 100 + b * 10
        This (This a) -> 5000 + a * 100
        This (That b) -> 6000 + b * 10
        That c -> 7000 + c
      enc3R = \case
        These a (These b c) -> 1000 + a * 100 + b * 10 + c
        These a (That c) -> 2000 + a * 100 + c
        That (These b c) -> 3000 + b * 10 + c
        These a (This b) -> 4000 + a * 100 + b * 10
        This a -> 5000 + a * 100
        That (This b) -> 6000 + b * 10
        That (That c) -> 7000 + c
  assocL <- runDrain drainSum (enc3L <$> theseS (theseS s1 s2) s3)
  assocR <- runDrain drainSum (enc3R <$> theseS s1 (theseS s2 s3))

  -- 5. Align (`nil`), Repeat (`repeat`), Zip (`Skip`-invariant `zip`/`zipWith`), Unzip, Zippy, & Absorption law
  idL <- runDrain drainSum (SA.alignWith encode SA.nil s2)
  idR <- runDrain drainSum (SA.alignWith encode s2 SA.nil)
  symDiff <-
    (-)
      <$> runDrain drainSum (SA.alignWith encode s1 s2)
      <*> runDrain drainSum (SA.alignWith (encode . swapThese) s2 s1)

  -- Skip-invariant Data.Semialign.zipWith: [0, 2] zipped with [1, 2, 3] -> [1, 4] -> sum = 5
  zSkip <- runDrain drainSum (SA.zipWith (+) s1 s2)
  -- Absorption law: fst <$> zip s1 (align s1 s2) == s1 -> sum [0, 2] = 2
  absL <- runDrain drainSum (fst <$> SA.zip s1 (SA.align s1 s2))
  -- Repeat unit + Zippy Applicative: (+) <$> Zippy s1 <*> Zippy (SA.repeat 10) -> [10, 12] -> sum = 22
  zippySum <- runDrain drainSum (getZippy ((+) <$> Zippy s1 <*> Zippy (SA.repeat 10)))
  -- Unzip right-inverse: uncurry SA.zip (SA.unzip (SA.zip s1 s2)) -> [(0,1), (2,2)] -> sum of a+b = 5
  let (uA, uB) = SA.unzip (SA.zip s1 s2)
  unzipSum <- runDrain drainSum (SA.zipWith (+) uA uB)

  pure
    ( dSkip
        + dRightLonger
        + dLeftLonger
        + polls * 1000000000
        + (assocL - assocR)
        + idL
        + idR
        + symDiff
        + zSkip
        + absL
        + zippySum
        + unzipSum
    )
  where
    swapThese = \case
      This a -> That a
      That b -> This b
      These a b -> These b a

unit_stream_these_semialign :: IO ()
unit_stream_these_semialign = do
  -- For n = 4:
  -- dSkip = 302314
  -- dRightLonger = 330341212
  -- dLeftLonger = 315102103
  -- polls = 2 -> 2000000000
  -- assocL - assocR = 0
  -- idL = (201 + 202 + 203) = 606
  -- idR = (101 + 102 + 103) = 306
  -- symDiff = 0
  -- zSkip = 5, absL = 2, zippySum = 22, unzipSum = 5 => +34
  -- Total = 2645746541 + 34 = 2645746575
  let expected = 2645746575 :: Int64
  Identity resIO <- theseKernel @IO @Identity 4
  resIO @?= expected

  tmpdir <- getEnv "TMPDIR"
  let cfg = defaultCBuildConfig & cBuildConfigCacheDir .~ tmpdir
  resC <- withJanusC cfg (theseKernel @JanusCMCSE @JanusCCSE) (\f -> f 4)
  resC @?= expected
