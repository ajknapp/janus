{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Janus.Backend.C.CUDA.Kernel where

import Control.Exception (bracket)
import Control.Lens ((&), (%~), (.~), (^.), ix)
import Control.Monad.Reader (ReaderT (..), lift)
import Control.Monad.State (StateT (..), modify)
import Data.Bits (Bits (..))
import Data.Coerce (coerce)
import Data.Complex (Complex)
import Data.Functor.Identity (Identity (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Loc (noLoc)
import Data.Monoid (appEndo)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Foreign.C (CDouble, CFloat, CInt, withCString)
import Foreign.Marshal.Alloc (alloca, free, mallocBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable (alignment, peek, poke, pokeElemOff, sizeOf))
import System.IO.Unsafe (unsafePerformIO)
import Janus.Backend.C.Raw
import Janus.Backend.C.Build
import Janus.Backend.C.CUDA.Foreign
import Janus.Backend.C.CUDA.Types
import Janus.Backend.C.Target
import qualified Janus.Command.Memory as M
import Janus.Command.Case
import Janus.Command.Cond
import Janus.Command.Goto
import Janus.Command.Format
import Janus.Command.IO
import Janus.Command.Range
import Janus.Command.Ref
import Janus.Command.While
import Janus.Constraints (CmdJanus, CmdJanusIO, CmdLocalFun (..), ExpJanus)
import Janus.Data.HKD (ExpPtrWord (..), ExpStructPtr (..), ExpStructVal (..), mapHStructFields)
import Janus.Expression.Bits
import Janus.Expression.Bool
import Janus.Expression.Cast
import Janus.Expression.Cond
import Janus.Expression.Eq
import Janus.Expression.Extract
import Janus.Expression.Inject
import Janus.Expression.Integral
import Janus.Expression.Let
import Janus.Expression.Math
import Janus.Expression.MurmurHash
import Janus.Expression.Ord
import Janus.Typed (JanusTyped)
import Janus.Fix
  ( ExpFix (..),
    JanusCFix (..),
    JanusCFixElem,
    JanusCFixField (..),
    JanusCFixMonRet (..),
    JanusCFixParam (..),
    jfix,
    jfixLocalArgsM,
    jfixLocalArgsM_,
    mapLocalArgs,
  )
import Language.C.Quote as C

deriving via JanusC a instance (JanusLitC a, Num a) => Num (JanusCUDA a)

deriving via JanusC a instance (JanusLitC a, Bounded a) => Bounded (JanusCUDA a)

deriving via JanusC a instance (JanusLitC a, Fractional a) => Fractional (JanusCUDA a)

deriving via JanusC Float instance Floating (JanusCUDA Float)

deriving via JanusC Double instance Floating (JanusCUDA Double)

deriving via JanusC CFloat instance Floating (JanusCUDA CFloat)

deriving via JanusC CDouble instance Floating (JanusCUDA CDouble)

-- | CUDA device code represents @Complex Float@ as @float2@ and
-- @Complex Double@ as @double2@ (plain structs without C++ arithmetic
-- operators or C99 @<complex.h>@ functions). Provide explicit component-wise
-- @Num@, @Fractional@, @Floating@, and @ExpEq@ instances so all complex CUDA
-- kernels compile cleanly with @nvcc@.
cudaComplexAdd ::
  (ExpComplex JanusCUDA r, JanusTyped JanusCUDA (Complex r), Num (JanusCUDA r)) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexAdd z1 z2 =
  let_ z1 $ \a ->
    let_ z2 $ \b ->
      mkComplex (rePart a + rePart b) (imPart a + imPart b)

cudaComplexSub ::
  (ExpComplex JanusCUDA r, JanusTyped JanusCUDA (Complex r), Num (JanusCUDA r)) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexSub z1 z2 =
  let_ z1 $ \a ->
    let_ z2 $ \b ->
      mkComplex (rePart a - rePart b) (imPart a - imPart b)

cudaComplexMul ::
  (ExpComplex JanusCUDA r, JanusTyped JanusCUDA (Complex r), Num (JanusCUDA r)) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexMul z1 z2 =
  let_ z1 $ \a ->
    let_ z2 $ \b ->
      mkComplex
        (rePart a * rePart b - imPart a * imPart b)
        (rePart a * imPart b + imPart a * rePart b)

cudaComplexNeg ::
  (ExpComplex JanusCUDA r, JanusTyped JanusCUDA (Complex r), Num (JanusCUDA r)) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexNeg z =
  let_ z $ \a ->
    mkComplex (negate (rePart a)) (negate (imPart a))

cudaComplexAbs ::
  (ExpComplex JanusCUDA r, JanusTyped JanusCUDA (Complex r), Hypot (JanusCUDA r), Num (JanusCUDA r)) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexAbs z =
  let_ z $ \a ->
    mkComplex (hypot (rePart a) (imPart a)) 0

cudaComplexSignum ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Hypot (JanusCUDA r),
    ExpEq JanusCUDA r,
    Fractional (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexSignum z =
  let_ z $ \a ->
    let_ (hypot (rePart a) (imPart a)) $ \r ->
      ifThenElse (r `eq` 0) (mkComplex 0 0) (mkComplex (rePart a / r) (imPart a / r))

cudaComplexDiv ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    ExpOrd JanusCUDA r,
    Fractional (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexDiv z1 z2 =
  let_ z1 $ \a ->
    let_ z2 $ \b ->
      let_ (rePart a) $ \ar ->
        let_ (imPart a) $ \ai ->
          let_ (rePart b) $ \br ->
            let_ (imPart b) $ \bi ->
              ifThenElse
                (abs br `ge` abs bi)
                ( let_ (bi / br) $ \r ->
                    let_ (br + bi * r) $ \d ->
                      mkComplex ((ar + ai * r) / d) ((ai - ar * r) / d)
                )
                ( let_ (br / bi) $ \r ->
                    let_ (bi + br * r) $ \d ->
                      mkComplex ((ar * r + ai) / d) ((ai * r - ar) / d)
                )

cudaComplexExp ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexExp z =
  let_ z $ \a ->
    let_ (exp (rePart a)) $ \er ->
      let_ (imPart a) $ \y ->
        mkComplex (er * cos y) (er * sin y)

cudaComplexLog ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    Hypot (JanusCUDA r),
    Floating (JanusCUDA r)
  ) =>
  (JanusCUDA r -> JanusCUDA r -> JanusCUDA r) ->
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexLog atan2Fn z =
  let_ z $ \a ->
    mkComplex (log (hypot (rePart a) (imPart a))) (atan2Fn (imPart a) (rePart a))

cudaComplexSqrt ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Hypot (JanusCUDA r),
    ExpEq JanusCUDA r,
    ExpOrd JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexSqrt z =
  let_ z $ \a ->
    let_ (rePart a) $ \x ->
      let_ (imPart a) $ \y ->
        let_ (hypot x y) $ \r ->
          let_ (sqrt (0.5 * (r + abs x))) $ \u ->
            let_ (ifThenElse (u `eq` 0) 0 (0.5 * y / u)) $ \v ->
              ifThenElse
                (x `ge` 0)
                (mkComplex u v)
                (mkComplex (abs v) (ifThenElse (y `lt` 0) (negate u) u))

cudaComplexSin ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexSin z =
  let_ z $ \a ->
    let_ (rePart a) $ \x ->
      let_ (imPart a) $ \y ->
        mkComplex (sin x * cosh y) (cos x * sinh y)

cudaComplexCos ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexCos z =
  let_ z $ \a ->
    let_ (rePart a) $ \x ->
      let_ (imPart a) $ \y ->
        mkComplex (cos x * cosh y) (negate (sin x * sinh y))

cudaComplexSinh ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexSinh z =
  let_ z $ \a ->
    let_ (rePart a) $ \x ->
      let_ (imPart a) $ \y ->
        mkComplex (sinh x * cos y) (cosh x * sin y)

cudaComplexCosh ::
  ( ExpComplex JanusCUDA r,
    JanusTyped JanusCUDA (Complex r),
    JanusTyped JanusCUDA r,
    Floating (JanusCUDA r)
  ) =>
  JanusCUDA (Complex r) ->
  JanusCUDA (Complex r)
cudaComplexCosh z =
  let_ z $ \a ->
    let_ (rePart a) $ \x ->
      let_ (imPart a) $ \y ->
        mkComplex (cosh x * cos y) (sinh x * sin y)

cudaBinMath :: String -> JanusCUDA r -> JanusCUDA r -> JanusCUDA r
cudaBinMath fn (JanusCUDA a) (JanusCUDA b) = JanusCUDA (binMathFun fn a b)

instance {-# OVERLAPPING #-} Num (JanusCUDA (Complex Float)) where
  (+) = cudaComplexAdd
  (-) = cudaComplexSub
  (*) = cudaComplexMul
  negate = cudaComplexNeg
  abs = cudaComplexAbs
  signum = cudaComplexSignum
  fromInteger n = mkComplex (fromInteger n) 0

instance {-# OVERLAPPING #-} Num (JanusCUDA (Complex Double)) where
  (+) = cudaComplexAdd
  (-) = cudaComplexSub
  (*) = cudaComplexMul
  negate = cudaComplexNeg
  abs = cudaComplexAbs
  signum = cudaComplexSignum
  fromInteger n = mkComplex (fromInteger n) 0

instance {-# OVERLAPPING #-} Fractional (JanusCUDA (Complex Float)) where
  (/) = cudaComplexDiv
  fromRational q = mkComplex (fromRational q) 0

instance {-# OVERLAPPING #-} Fractional (JanusCUDA (Complex Double)) where
  (/) = cudaComplexDiv
  fromRational q = mkComplex (fromRational q) 0

instance Floating (JanusCUDA (Complex Float)) where
  pi = mkComplex pi 0
  exp = cudaComplexExp
  log = cudaComplexLog (cudaBinMath "atan2f")
  sqrt = cudaComplexSqrt
  sin = cudaComplexSin
  cos = cudaComplexCos
  tan z = let_ z $ \a -> sin a / cos a
  sinh = cudaComplexSinh
  cosh = cudaComplexCosh
  tanh z = let_ z $ \a -> sinh a / cosh a
  asin z = let_ z $ \a -> negate (mkComplex 0 1) * log (mkComplex 0 1 * a + sqrt (1 - a * a))
  acos z = let_ z $ \a -> negate (mkComplex 0 1) * log (a + mkComplex 0 1 * sqrt (1 - a * a))
  atan z = let_ z $ \a -> mkComplex 0 0.5 * log ((1 - mkComplex 0 1 * a) / (1 + mkComplex 0 1 * a))
  asinh z = let_ z $ \a -> log (a + sqrt (a * a + 1))
  acosh z = let_ z $ \a -> log (a + sqrt (a + 1) * sqrt (a - 1))
  atanh z = let_ z $ \a -> 0.5 * log ((1 + a) / (1 - a))

instance Floating (JanusCUDA (Complex Double)) where
  pi = mkComplex pi 0
  exp = cudaComplexExp
  log = cudaComplexLog (cudaBinMath "atan2")
  sqrt = cudaComplexSqrt
  sin = cudaComplexSin
  cos = cudaComplexCos
  tan z = let_ z $ \a -> sin a / cos a
  sinh = cudaComplexSinh
  cosh = cudaComplexCosh
  tanh z = let_ z $ \a -> sinh a / cosh a
  asin z = let_ z $ \a -> negate (mkComplex 0 1) * log (mkComplex 0 1 * a + sqrt (1 - a * a))
  acos z = let_ z $ \a -> negate (mkComplex 0 1) * log (a + mkComplex 0 1 * sqrt (1 - a * a))
  atan z = let_ z $ \a -> mkComplex 0 0.5 * log ((1 - mkComplex 0 1 * a) / (1 + mkComplex 0 1 * a))
  asinh z = let_ z $ \a -> log (a + sqrt (a * a + 1))
  acosh z = let_ z $ \a -> log (a + sqrt (a + 1) * sqrt (a - 1))
  atanh z = let_ z $ \a -> 0.5 * log ((1 + a) / (1 - a))

instance ExpComplex JanusCUDA Float where
  rePart (JanusCUDA (JanusC z)) = JanusCUDA $ JanusC $ do
    RVal z' <- z
    pure $ RVal $ Member z' (Id "x" noLoc) noLoc
  imPart (JanusCUDA (JanusC z)) = JanusCUDA $ JanusC $ do
    RVal z' <- z
    pure $ RVal $ Member z' (Id "y" noLoc) noLoc
  mkComplex (JanusCUDA (JanusC r)) (JanusCUDA (JanusC i)) = JanusCUDA $ JanusC $ do
    RVal r' <- r
    RVal i' <- i
    pure $ RVal $ FnCall (Var (Id "make_float2" noLoc) noLoc) [r', i'] noLoc

instance ExpComplex JanusCUDA Double where
  rePart (JanusCUDA (JanusC z)) = JanusCUDA $ JanusC $ do
    RVal z' <- z
    pure $ RVal $ Member z' (Id "x" noLoc) noLoc
  imPart (JanusCUDA (JanusC z)) = JanusCUDA $ JanusC $ do
    RVal z' <- z
    pure $ RVal $ Member z' (Id "y" noLoc) noLoc
  mkComplex (JanusCUDA (JanusC r)) (JanusCUDA (JanusC i)) = JanusCUDA $ JanusC $ do
    RVal r' <- r
    RVal i' <- i
    pure $ RVal $ FnCall (Var (Id "make_double2" noLoc) noLoc) [r', i'] noLoc

deriving via JanusC instance ExpBool JanusCUDA

instance (ExpBits JanusC a) => ExpBits JanusCUDA a where
  iand = coerce (iand @JanusC @a)
  ior = coerce (ior @JanusC @a)
  ieor = coerce (ieor @JanusC @a)
  inot = coerce (inot @JanusC @a)
  lshift = coerce (lshift @JanusC @a)
  rshift = coerce (rshift @JanusC @a)

instance (ExpBoolCast JanusC a) => ExpBoolCast JanusCUDA a where
  toBool = coerce (toBool @JanusC @a)
  fromBool = coerce (fromBool @JanusC @a)

instance (ExpFloatingCast JanusC a b) => ExpFloatingCast JanusCUDA a b where
  toFloating = coerce (toFloating @JanusC @a @b)

instance (ExpIntegralCast JanusC a b) => ExpIntegralCast JanusCUDA a b where
  toIntegral = coerce (toIntegral @JanusC @a @b)

deriving via JanusC instance ExpCond JanusCUDA

deriving via JanusC instance ExpPtrCast JanusCUDA

instance ExpPtrWord JanusCUDA where
  ptrToWord64Expr (JanusCUDA p) = JanusCUDA (ptrToWord64Expr p)
  word64ToPtrExpr (JanusCUDA w) = JanusCUDA (word64ToPtrExpr w)

instance ExpStructPtr JanusCUDA where
  structFieldPtr (JanusCUDA p) off fname = JanusCUDA (structFieldPtr p off fname)

instance ExpStructVal JanusCUDA where
  mkStructVal build fields = JanusCUDA (mkStructVal build (mapHStructFields (\(JanusCUDA x) -> x) fields))
  structFieldVal (JanusCUDA s) getter fname = JanusCUDA (structFieldVal s getter fname)

instance (ExpEq JanusC a) => ExpEq JanusCUDA a where
  eq = coerce (eq @JanusC @a)
  ne = coerce (ne @JanusC @a)

instance {-# OVERLAPPING #-} ExpEq JanusCUDA (Complex Float) where
  eq z1 z2 = let_ z1 $ \a -> let_ z2 $ \b -> (rePart a `eq` rePart b) `land` (imPart a `eq` imPart b)
  ne z1 z2 = let_ z1 $ \a -> let_ z2 $ \b -> (rePart a `ne` rePart b) `lor` (imPart a `ne` imPart b)

instance {-# OVERLAPPING #-} ExpEq JanusCUDA (Complex Double) where
  eq z1 z2 = let_ z1 $ \a -> let_ z2 $ \b -> (rePart a `eq` rePart b) `land` (imPart a `eq` imPart b)
  ne z1 z2 = let_ z1 $ \a -> let_ z2 $ \b -> (rePart a `ne` rePart b) `lor` (imPart a `ne` imPart b)

instance (ExpExtract JanusC a) => ExpExtract JanusCUDA a where
  extract = coerce (extract @JanusC @a)

instance (ExpInject JanusC a) => ExpInject JanusCUDA a where
  inject = coerce (inject @JanusC @a)

instance (Num a, JanusLitC a, ExpIntegral JanusC a) => ExpIntegral JanusCUDA a where
  remainder = coerce (remainder @JanusC @a)
  quotient = coerce (quotient @JanusC @a)

deriving via JanusC instance ExpLet JanusCUDA

deriving via JanusC a instance (FMA (JanusC a), JanusLitC a, Num a) => FMA (JanusCUDA a)

deriving via JanusC a instance (Hypot (JanusC a), JanusLitC a, Floating (JanusCUDA a)) => Hypot (JanusCUDA a)

instance (ExpMurmurHash JanusC (JanusC a)) => ExpMurmurHash JanusCUDA (JanusCUDA a) where
  murmurHashWithSalt = coerce (murmurHashWithSalt @JanusC @(JanusC a))

instance (ExpOrd JanusC a) => ExpOrd JanusCUDA a where
  lt = coerce (lt @JanusC @a)
  le = coerce (le @JanusC @a)
  gt = coerce (gt @JanusC @a)
  ge = coerce (ge @JanusC @a)

instance (JanusCTyped a, M.ExpSized JanusC a) => M.ExpSized JanusCUDA a where
  sizeOf = coerce (M.sizeOf @JanusC @a)
  alignOf = coerce (M.alignOf @JanusC @a)

instance (M.ExpPtr JanusC a) => M.ExpPtr JanusCUDA a where
  nullPtr = coerce (M.nullPtr @JanusC @a)
  ptrAdd = coerce (M.ptrAdd @JanusC @a)
  ptrIndex = coerce (M.ptrIndex @JanusC @a)

instance M.CmdMem JanusCUDAM JanusCUDA where
  malloc n = JanusCUDAM $ lift $ coerce (M.malloc @JanusCM @JanusC) n
  calloc n m = JanusCUDAM $ lift $ coerce (M.calloc @JanusCM @JanusC) n m
  realloc p n = JanusCUDAM $ lift $ coerce (M.realloc @JanusCM @JanusC) p n
  free p = JanusCUDAM $ lift $ coerce (M.free @JanusCM @JanusC) p

instance M.CmdDynamicAligned JanusCUDAM JanusCUDA where
  alignedMalloc sz al = JanusCUDAM $ lift $ coerce (M.alignedMalloc @JanusCM @JanusC) sz al

instance M.CmdMemCopy JanusCUDAM JanusCUDA where
  cmdMemcpy dst src n = JanusCUDAM $ lift $ coerce (M.cmdMemcpy @JanusCM @JanusC) dst src n
  cmdMemmove dst src n = JanusCUDAM $ lift $ coerce (M.cmdMemmove @JanusCM @JanusC) dst src n
  cmdMemset dst val n = JanusCUDAM $ lift $ coerce (M.cmdMemset @JanusCM @JanusC) dst val n

instance (M.ExpSized JanusCUDA a, JanusCTyped a) => M.CmdStorable JanusCUDAM JanusCUDA a where
  peek p = JanusCUDAM $ lift $ coerce (M.peek @JanusCM @JanusC @a) p
  poke p a = JanusCUDAM $ lift $ coerce (M.poke @JanusCM @JanusC @a) p a
  peekElemOff p n = JanusCUDAM $ lift $ coerce (M.peekElemOff @JanusCM @JanusC @a) p n
  pokeElemOff p a n = JanusCUDAM $ lift $ coerce (M.pokeElemOff @JanusCM @JanusC @a) p a n

instance (JanusCTyped a) => M.CmdRefPtr JanusCUDAM JanusCUDA a where
  withRefPtr (JanusCUDARef r) f =
    JanusCUDAM $ ReaderT $ \env ->
      M.withRefPtr r (\p -> runReaderT (getJanusCUDAM (f (JanusCUDA p))) env)

instance M.CmdStackArray JanusCUDAM JanusCUDA where
  withStackBytes nBytes f =
    JanusCUDAM $ ReaderT $ \env ->
      M.withStackBytes nBytes (\p -> runReaderT (getJanusCUDAM (f (JanusCUDA p))) env)

instance M.CmdPrefetch JanusCUDAM JanusCUDA

instance CmdCase JanusCUDAM JanusCUDA where
  switchCase_ tag cases def = JanusCUDAM $ lift $ switchCase_ (getJanusCUDA tag) (fmap (\(i, m) -> (i, runJanusCUDAM m)) cases) (runJanusCUDAM def)

instance CmdComputedGoto JanusCUDAM JanusCUDA where
  computedGoto initIdx arms =
    JanusCUDAM $ lift $ computedGoto (getJanusCUDA initIdx) [fmap getJanusCUDA (runJanusCUDAM arm) | arm <- arms]

instance CmdCond JanusCUDAM JanusCUDA where
  ifThenElseM_ b t f = JanusCUDAM $ lift $ ifThenElseM_ (getJanusCUDA b) (runJanusCUDAM t) (runJanusCUDAM f)

instance CmdIO JanusCUDAM JanusCUDA where
  stdout = coerce (stdout @JanusCM @JanusC)
  stderr = coerce (stderr @JanusCM @JanusC)
  fopen h m = JanusCUDAM $ lift $ JanusCUDA <$> fopen @JanusCM @JanusC (getJanusCUDA h) (getJanusCUDA m)
  fclose h = JanusCUDAM $ lift $ JanusCUDA <$> fclose (getJanusCUDA h)

instance CmdString JanusCUDAM JanusCUDA where
  withString s f = JanusCUDAM $ lift $ withString s (runJanusCUDAM . f . JanusCUDA)

instance CmdPutString JanusCUDAM JanusCUDA where
  hputString h s = JanusCUDAM $ lift $ hputString (getJanusCUDA h) (getJanusCUDA s)

instance (CmdFormat JanusCM JanusC a) => CmdFormat JanusCUDAM JanusCUDA a where
  hformat h a s = JanusCUDAM $ lift $ hformat (getJanusCUDA h) (getJanusCUDA a) s

instance CmdRef JanusCUDAM JanusCUDA where
  type Ref JanusCUDAM JanusCUDA a = JanusCUDARef a
  letM (JanusCUDA a) = JanusCUDAM $ lift $ JanusCUDA <$> letM a
  newRef (JanusCUDA a) = JanusCUDAM $ lift $ JanusCUDARef <$> newRef a
  newRef' = JanusCUDAM $ lift $ JanusCUDARef <$> newRef'
  readRef (JanusCUDARef r) = JanusCUDAM $ lift $ JanusCUDA <$> readRef r
  writeRef (JanusCUDARef r) (JanusCUDA a) = JanusCUDAM $ lift $ writeRef r a

instance (JanusCTyped a) => RefCell JanusCUDAM JanusCUDA (JanusCUDA a) where
  newCell x = do
    r <- newRef x
    pure (Cell (readRef r) (writeRef r))
  newCell' = do
    r <- newRef'
    pure (Cell (readRef r) (writeRef r))

instance CmdRange JanusCUDAM JanusCUDA where
  rangeM l u f = JanusCUDAM $ lift $ rangeM (getJanusCUDA l) (getJanusCUDA u) (runJanusCUDAM . f . JanusCUDA)
  rangeHintM hint l u f = JanusCUDAM $ lift $ rangeHintM hint (getJanusCUDA l) (getJanusCUDA u) (runJanusCUDAM . f . JanusCUDA)

instance CmdWhile JanusCUDAM JanusCUDA where
  whileM i f = JanusCUDAM $ lift $ whileM (getJanusCUDA i) (runJanusCUDAM . f . JanusCUDARef)

instance (JanusCFixElem a) => JanusCFixField PortableC (JanusCUDA a) where
  jcfixFieldTypes pt _ = jcfixFieldTypes pt (Proxy @(JanusC a))
  jcfixFieldElemCTypes pt _ = jcfixFieldElemCTypes pt (Proxy @(JanusC a))
  jcfixFieldExtractExps pt (JanusCUDA x) = jcfixFieldExtractExps pt x
  jcfixFieldMakeParams pt n0 =
    let (n1, mp, x) = jcfixFieldMakeParams @PortableC @(JanusC a) pt n0
     in (n1, mp, JanusCUDA x)
  jcfixFieldRebuild pt es0 =
    let (x, es1) = jcfixFieldRebuild @PortableC @(JanusC a) pt es0
     in (JanusCUDA x, es1)

instance (JanusCFixElem a) => JanusCFixParam PortableC (JanusCUDA a) where
  jcfixParamTypes pt _ = jcfixParamTypes pt (Proxy @(JanusC a))
  jcfixExtractArgs pt (JanusCUDA x) = jcfixExtractArgs pt x
  jcfixMakeFormal pt n0 =
    let (n1, mp, x) = jcfixMakeFormal @PortableC @(JanusC a) pt n0
     in (n1, mp, JanusCUDA x)

instance (JanusCFixElem a) => JanusCFixMonRet PortableC (JanusCUDA a) where
  jcfixRetTypes pt _ = jcfixRetTypes pt (Proxy @(JanusC a))
  jcfixRetElemCTypes pt _ = jcfixRetElemCTypes pt (Proxy @(JanusC a))
  jcfixExtractRetExps pt (JanusCUDA x) = jcfixExtractRetExps pt x
  jcfixRebuildRet pt es0 =
    let (x, es1) = jcfixRebuildRet @PortableC @(JanusC a) pt es0
     in (JanusCUDA x, es1)

instance (JanusCFixElem a) => JanusCFix PortableC (JanusCUDA a) where
  jcfixSigTypes _ = jcfixSigTypes @PortableC @(JanusC a) (Proxy @(JanusC a))
  jcfun name argsM paramsM n (JanusCUDA body) =
    JanusCUDA (jcfun name argsM paramsM n body)
  jcfake _ name argsM =
    JanusCUDA (jcfake (Proxy @(JanusC a)) name argsM)

instance (JanusCFixMonRet PortableC res) => JanusCFix PortableC (JanusCUDAM res) where
  jcfixSigTypes _ = jcfixSigTypes @PortableC @(JanusCM res) (Proxy @(JanusCM res))
  jcfun name argsM paramsM n act =
    JanusCUDAM (lift (jcfun name argsM paramsM n (runJanusCUDAM act)))
  jcfake _ name argsM =
    JanusCUDAM (lift (jcfake (Proxy @(JanusCM res)) name argsM))

instance (JanusCFix PortableC r) => ExpFix JanusCUDA r where
  fun _ = jfix

instance CmdLocalFun JanusCUDAM JanusCUDA where
  emitLocalFunArgsM name step args =
    JanusCUDAM $
      lift $
        JanusCUDA
          <$> jfixLocalArgsM
            name
            ( \selfC argsC ->
                runJanusCUDAM $
                  getJanusCUDA
                    <$> step
                      (\a -> JanusCUDAM (lift (JanusCUDA <$> selfC (mapLocalArgs getJanusCUDA a))))
                      (mapLocalArgs JanusCUDA argsC)
            )
            (mapLocalArgs getJanusCUDA args)
  emitLocalFunArgsM_ name step args =
    JanusCUDAM $
      lift $
        jfixLocalArgsM_
          name
          ( \selfC argsC ->
              runJanusCUDAM $
                step
                  (\a -> JanusCUDAM (lift (selfC (mapLocalArgs getJanusCUDA a))))
                  (mapLocalArgs JanusCUDA argsC)
          )
          (mapLocalArgs getJanusCUDA args)

instance ExpJanus JanusCUDA

instance CmdJanus JanusCUDAM JanusCUDA

instance CmdJanusIO JanusCUDAM JanusCUDA

--------------------------------------------------------------------------------

class JanusCUDAParam r where
  jcudaparamWithBounds :: CUDAFeatures -> Maybe (Int, Int) -> Bool -> String -> Int -> JanusCUDAM [Param] -> r -> [JCFunc]

jcudaparamWithFeatures :: (JanusCUDAParam r) => CUDAFeatures -> String -> Int -> JanusCUDAM [Param] -> r -> [JCFunc]
jcudaparamWithFeatures fs = jcudaparamWithBounds fs Nothing False

jcudaparam :: (JanusCUDAParam r) => String -> Int -> JanusCUDAM [Param] -> JanusCBackend -> r -> [JCFunc]
jcudaparam name n params _ = jcudaparamWithFeatures cudaSM80 name n params

mkCUDAFuncInfoWithBounds :: CUDAFeatures -> Maybe (Int, Int) -> String -> JCFuncInfo
mkCUDAFuncInfoWithBounds fs mBounds name =
  (mkCUDAFuncInfo fs name) {_jcfiLaunchBounds = mBounds}

addRestrictDecl :: Bool -> Decl -> Decl
addRestrictDecl True (Ptr tqs inner loc) = Ptr (tqs <> [EscTypeQual "__restrict__" noLoc]) inner loc
addRestrictDecl _ d = d

-- | Strip @__restrict__@ from direct 1st-level pointer parameters (e.g.
-- @uint8_t *arg_1@) whenever the kernel contains @__syncthreads@ or
-- @this_grid().sync()@. This prevents @nvcc@ 12.9 (@cicc@) from hoisting loads
-- of @noalias@ shared-mutable buffers across block/grid barriers while keeping
-- @__restrict__@ on read-only pointer-to-pointer tables (@arg_0@, @arg_2@) and
-- on sync-free kernels.
stripDirectRestrictParam :: Param -> Param
stripDirectRestrictParam (Param mId spec (Ptr tqs inner loc) pLoc)
  | case inner of Ptr {} -> False; _ -> True =
      let isRestrict (EscTypeQual "__restrict__" _) = True
          isRestrict _ = False
       in Param mId spec (Ptr (filter (not . isRestrict) tqs) inner loc) pLoc
stripDirectRestrictParam p = p

finalizeCUDAParams :: String -> [Param] -> JanusCM ()
finalizeCUDAParams name revPs =
  modify $ \s ->
    s
      & ix name
        %~ ( \fn ->
               let used = collectUsedCIds (appEndo (_jcfBlock fn) [])
                   hasBarrier = Set.member "__syncthreads" used || Set.member "this_grid" used
                   ps = reverse revPs
                   ps' = if hasBarrier then map stripDirectRestrictParam ps else ps
                in fn & jcfParams .~ Params ps' False noLoc
           )

instance (JanusCTyped a) => JanusCUDAParam (JanusCUDA a) where
  jcudaparamWithBounds fs mBounds _ name _ params (JanusCUDA a) =
    runJCCodegen (mkCUDAFuncInfoWithBounds fs mBounds name) $ do
      ps <- runJanusCUDAM params
      finishFunction a
      finalizeCUDAParams name ps

instance (JanusCTyped a) => JanusCUDAParam (JanusCUDAM (JanusCUDA a)) where
  jcudaparamWithBounds fs mBounds _ name _ params ma =
    runJCCodegen (mkCUDAFuncInfoWithBounds fs mBounds name) $ do
      ps <- runJanusCUDAM params
      JanusCUDA a <- runJanusCUDAM ma
      finishFunction a
      finalizeCUDAParams name ps

instance JanusCUDAParam (JanusCUDAM ()) where
  jcudaparamWithBounds fs mBounds _ name _ params ma =
    runJCCodegen (mkCUDAFuncInfoWithBounds fs mBounds name) $ do
      ps <- runJanusCUDAM params
      runJanusCUDAM ma
      finishFunction_
      finalizeCUDAParams name ps

instance (JanusCTyped a, JanusCUDAParam r) => JanusCUDAParam (JanusCUDA a -> r) where
  jcudaparamWithBounds fs mBounds restrictPtrs name n params f =
    let aid = mkArgId n
        params' = do
          ps <- params
          JCType spec dec <- JanusCUDAM (lift (getJanusCType (Proxy @a)))
          pure (Param (Just aid) spec (addRestrictDecl restrictPtrs dec) noLoc : ps)
        argExp = JanusCUDA (JanusC (pure (RVal (Var aid noLoc))))
     in jcudaparamWithBounds fs mBounds restrictPtrs name (n + 1) params' (f argExp)

type family JanusCUDAEval r where
  JanusCUDAEval (JanusCUDAM ()) = IO ()
  JanusCUDAEval (JanusCUDA a -> r) = JanusCUDAEval' a -> JanusCUDAEval r

showRawJanusCUDAWithBounds :: forall a. (JanusCUDAParam a) => CUDAFeatures -> Maybe (Int, Int) -> Bool -> String -> a -> String
showRawJanusCUDAWithBounds fs mBounds restrictPtrs name a =
  let jcs = jcudaparamWithBounds fs mBounds restrictPtrs name 0 (pure []) a
      banner = "/* janus-cuda-target: sm_" <> show (cudaSMMajor fs) <> show (cudaSMMinor fs) <> " */\n"
   in banner <> renderJCProgram name jcs

showRawJanusCUDAWith :: forall a. (JanusCUDAParam a) => CUDAFeatures -> String -> a -> String
showRawJanusCUDAWith fs = showRawJanusCUDAWithBounds fs Nothing False

showRawJanusCUDA :: forall a. (JanusCUDAParam a) => String -> a -> String
showRawJanusCUDA = showRawJanusCUDAWith cudaSM80

printRawJanusCUDAWith :: (JanusCUDAParam r) => CUDAFeatures -> r -> IO ()
printRawJanusCUDAWith fs = putStrLn . showRawJanusCUDAWith fs "janus_main"

printRawJanusCUDA :: (JanusCUDAParam r) => r -> IO ()
printRawJanusCUDA = putStrLn . showRawJanusCUDA "janus_main"

-- this is required for GHC to infer enough injectivity for jcudaeval to compile
type family JanusCUDAEval' a where
  JanusCUDAEval' (Ptr a) = CUdeviceptr
  JanusCUDAEval' a = a

-- | Global monotonic counter of host-side native CUDA kernel launches
-- ('cuLaunchKernel' and 'cuLaunchCooperativeKernel'), used by tests to assert
-- exact single-launch execution.
{-# NOINLINE cudaLaunchCounterRef #-}
cudaLaunchCounterRef :: IORef Int
cudaLaunchCounterRef = unsafePerformIO (newIORef 0)

bumpCUDALaunchCount :: IO ()
bumpCUDALaunchCount = atomicModifyIORef' cudaLaunchCounterRef (\n -> let !n' = n + 1 in (n', ()))

getCUDALaunchCount :: IO Int
getCUDALaunchCount = readIORef cudaLaunchCounterRef

withCUDALaunchCount :: IO a -> IO (Int, a)
withCUDALaunchCount act = do
  c0 <- readIORef cudaLaunchCounterRef
  res <- act
  c1 <- readIORef cudaLaunchCounterRef
  pure (c1 - c0, res)

launchStandardCUFunction :: CUfunction -> CUlaunchConfig -> Ptr (Ptr ()) -> IO ()
launchStandardCUFunction fn args argPtrs = do
  bumpCUDALaunchCount
  cuLaunchKernel
    fn
    (args ^. cuLaunchConfigGridDimX)
    (args ^. cuLaunchConfigGridDimY)
    (args ^. cuLaunchConfigGridDimZ)
    (args ^. cuLaunchConfigBlockDimX)
    (args ^. cuLaunchConfigBlockDimY)
    (args ^. cuLaunchConfigBlockDimZ)
    (args ^. cuLaunchConfigSharedMemBytes)
    (args ^. cuLaunchConfigStream)
    argPtrs
    nullPtr

launchCooperativeCUFunction :: CUdevice -> CUfunction -> CUlaunchConfig -> Ptr (Ptr ()) -> IO ()
launchCooperativeCUFunction dev fn args argPtrs = do
  (coopOk, numSMs) <- alloca $ \(pAttr :: Ptr CInt) -> do
    cuDeviceGetAttribute pAttr CU_DEVICE_ATTRIBUTE_COOPERATIVE_LAUNCH dev
    ok <- peek pAttr
    cuDeviceGetAttribute pAttr CU_DEVICE_ATTRIBUTE_MULTIPROCESSOR_COUNT dev
    sms <- peek pAttr
    pure (ok /= 0, max 1 (fromIntegral sms :: Int))
  let bx = max 1 (args ^. cuLaunchConfigBlockDimX)
      by = max 1 (args ^. cuLaunchConfigBlockDimY)
      bz = max 1 (args ^. cuLaunchConfigBlockDimZ)
      blkSize = fromIntegral (bx * by * bz) :: Int
      shmemBytes = args ^. cuLaunchConfigSharedMemBytes
      reqGridX = max 1 (args ^. cuLaunchConfigGridDimX)
  if not coopOk
    then error "launchCooperativeCUFunction: CUDA device does not support cooperative kernel launch"
    else do
      maxBlksPerSM <- fromIntegral <$> cuOccupancyMaxActiveBlocksPerMultiprocessor fn (fromIntegral blkSize) (fromIntegral shmemBytes)
      if maxBlksPerSM <= (0 :: Int)
        then
          error
            ( "launchCooperativeCUFunction: kernel exceeds SM resource limits for blockSize="
                <> show blkSize
                <> ", shmemBytes="
                <> show shmemBytes
            )
        else do
          let maxGrid = fromIntegral (max 1 (maxBlksPerSM * numSMs))
              clampedGridX = max 1 (min reqGridX maxGrid)
          bumpCUDALaunchCount
          cuLaunchCooperativeKernel
            fn
            clampedGridX
            1
            1
            bx
            by
            bz
            shmemBytes
            (args ^. cuLaunchConfigStream)
            argPtrs

class JanusCUDAEvaluate r where
  jcudaevalWith ::
    (CUfunction -> CUlaunchConfig -> Ptr (Ptr ()) -> IO ()) ->
    CUfunction ->
    Ptr () ->
    Int ->
    Ptr (Ptr ()) ->
    Int ->
    IO () ->
    CUlaunchConfig ->
    r ->
    JanusCUDAEval r

jcudaeval :: (JanusCUDAEvaluate r) => CUfunction -> Ptr () -> Int -> Ptr (Ptr ()) -> Int -> IO () -> CUlaunchConfig -> r -> JanusCUDAEval r
jcudaeval = jcudaevalWith launchStandardCUFunction

instance JanusCUDAEvaluate (JanusCUDAM ()) where
  jcudaevalWith launchFn fn _ _ argPtrs _ pack args _ =
    pack >> launchFn fn args argPtrs

instance (Storable (JanusCUDAEval' a), JanusCUDAEvaluate r) => JanusCUDAEvaluate (JanusCUDA a -> r) where
  jcudaevalWith launchFn fn argBuf nbuf argPtrs nptrs pack cuargs k a =
    jcudaevalWith
      launchFn
      fn
      argBuf
      (alignedOff + sizeOf proxy)
      argPtrs
      (nptrs + 1)
      pack'
      cuargs
      (k $ JanusCUDA $ JanusC $ pure $ RVal $ Var (Id "this_is_a_bug_if_you_see_this" noLoc) noLoc)
    where
      proxy = undefined :: JanusCUDAEval' a
      al = max 1 (alignment proxy)
      alignedOff = (nbuf + al - 1) .&. complement (al - 1)
      pack' = do
        if alignedOff + sizeOf proxy > cudaArgMaxSize
          then error "jcudaeval: too much space used"
          else do
            let pa = castPtr (argBuf `plusPtr` alignedOff)
            poke @(JanusCUDAEval' a) pa a
            pokeElemOff argPtrs nptrs (castPtr pa)
            pack

withRawJanusCUDAFnWithBoundsAndFiles ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  Bool ->
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ([FilePath] -> CUfunction -> (CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAFnWithBoundsAndFiles isCoop reqFeatures mBounds restrictPtrs dev ctx config f k = do
  observed <- observeCUDAFeatures dev
  ensureCUDAAdmitted observed reqFeatures
  let dir = config ^. cBuildConfigCacheDir
  cufiles <- writeJanusCUDAProgram dir "janus_main" (jcudaparamWithBounds reqFeatures mBounds restrictPtrs "janus_main" 0 (pure []) f)
  withJanusCUmoduleWithFeatures reqFeatures dev ctx dir cufiles $ \pmod ->
    bracket (mallocBytes cudaArgMaxSize) free $ \argbuf ->
      bracket (mallocBytes (cudaArgMaxSize * sizeOf (undefined :: Ptr ()))) free $ \argPtrs ->
        alloca $ \pfn -> withCString "janus_main" $ \s -> do
          m <- peek pmod
          fn <- cuModuleGetFunction pfn m s >> peek pfn
          let launcher = if isCoop then launchCooperativeCUFunction dev else launchStandardCUFunction
          k cufiles fn (\kernelArgs -> jcudaevalWith launcher fn argbuf 0 argPtrs 0 (pure ()) kernelArgs f)

launchCachedJanusCUDA3Ptrs ::
  CUDAFeatures ->
  Bool ->
  CUdevice ->
  CUctx ->
  FilePath ->
  [FilePath] ->
  CUlaunchConfig ->
  CUdeviceptr ->
  CUdeviceptr ->
  CUdeviceptr ->
  IO ()
launchCachedJanusCUDA3Ptrs reqFeatures isCoop dev ctx dir cufiles lcfg d0 d1 d2 = do
  observed <- observeCUDAFeatures dev
  ensureCUDAAdmitted observed reqFeatures
  withJanusCUmoduleWithFeatures reqFeatures dev ctx dir cufiles $ \pmod ->
    bracket (mallocBytes cudaArgMaxSize) free $ \argbuf ->
      bracket (mallocBytes (cudaArgMaxSize * sizeOf (undefined :: Ptr ()))) free $ \argPtrs ->
        alloca $ \pfn -> withCString "janus_main" $ \s -> do
          m <- peek pmod
          fn <- cuModuleGetFunction pfn m s >> peek pfn
          let align = alignment (undefined :: CUdeviceptr)
              sz = sizeOf (undefined :: CUdeviceptr)
              off0 = 0
              off1 = ((off0 + sz + align - 1) `div` align) * align
              off2 = ((off1 + sz + align - 1) `div` align) * align
              p0 = castPtr (plusPtr argbuf off0) :: Ptr CUdeviceptr
              p1 = castPtr (plusPtr argbuf off1) :: Ptr CUdeviceptr
              p2 = castPtr (plusPtr argbuf off2) :: Ptr CUdeviceptr
          poke p0 d0
          pokeElemOff argPtrs 0 (castPtr p0)
          poke p1 d1
          pokeElemOff argPtrs 1 (castPtr p1)
          poke p2 d2
          pokeElemOff argPtrs 2 (castPtr p2)
          let launcher = if isCoop then launchCooperativeCUFunction dev else launchStandardCUFunction
          launcher fn lcfg argPtrs
          cuCtxSynchronize

withRawJanusCUDAFnWithBounds ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAFnWithBounds reqFeatures mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDAFnWithBoundsAndFiles False reqFeatures mBounds restrictPtrs dev ctx config f (const k)

withRawJanusCUDACooperativeFnWithBounds ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDACooperativeFnWithBounds reqFeatures mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDAFnWithBoundsAndFiles True reqFeatures mBounds restrictPtrs dev ctx config f (const k)

withRawJanusCUDACooperativeWithBounds ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDACooperativeWithBounds fs mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDACooperativeFnWithBounds fs mBounds restrictPtrs dev ctx config f (const k)

withRawJanusCUDAFnWith ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAFnWith reqFeatures = withRawJanusCUDAFnWithBounds reqFeatures Nothing False

withRawJanusCUDAWithBounds ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAWithBounds fs mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDAFnWithBounds fs mBounds restrictPtrs dev ctx config f (const k)

withRawJanusCUDAWith ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAWith fs dev ctx config f k = withRawJanusCUDAFnWith fs dev ctx config f (const k)

withRawJanusCUDAFn ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDAFn dev ctx config f k = do
  fs <- observeCUDAFeatures dev
  withRawJanusCUDAFnWith fs dev ctx config f k

withRawJanusCUDA ::
  (JanusCUDAParam r, JanusCUDAEvaluate r) =>
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDAEval r) -> IO a) ->
  IO a
withRawJanusCUDA dev ctx config f k = withRawJanusCUDAFn dev ctx config f (const k)

-- -- class CmdCudaSynchronized m e | m -> e where
-- --   synchronized :: (CUDAThreadInfo e -> m ()) -> CUDAT e m ()

-- -- newtype CUDAT e m a = CUDAT {getCUDAT :: ReaderT (CUDAThreadInfo e) m a}
-- --   deriving newtype (Functor, Applicative, Monad, MonadFix, MonadReader (CUDAThreadInfo e), MonadTrans)

-- -- instance CmdCudaSynchronized JanusCUDAM JanusCUDA where
-- --   synchronized f = ask >>= lift . f >> lift syncthreads
-- --     where syncthreads :: JanusCUDAM ()
-- --           syncthreads = JanusCUDAM $ janusCFFICall Nothing "__syncthreads"

-- -- instance CmdCudaSynchronized JanusCM JanusC where
-- --   synchronized f = do
-- --     info <- ask
-- --     lift $ rangeM (0 :: JanusC Int64) (toIntegral $ info ^. cudaThreadInfoBlockDimX) $ \idxX ->
-- --       rangeM 0 (toIntegral $ info ^. cudaThreadInfoBlockDimY) $ \idxY ->
-- --         rangeM 0 (toIntegral $ info ^. cudaThreadInfoBlockDimZ) $ \idxZ ->
-- --           f $
-- --             info
-- --               & cudaThreadInfoThreadIdxX .~ toIntegral idxX
-- --               & cudaThreadInfoThreadIdxY .~ toIntegral idxY
-- --               & cudaThreadInfoThreadIdxZ .~ toIntegral idxZ

-- -- runCUDAT_ :: CUDAT JanusCUDA JanusCUDAM () -> JanusCUDAM ()
-- -- runCUDAT_ (CUDAT m) =
-- --   runReaderT
-- --     m
-- --     CUDAThreadInfo
-- --       { _cudaThreadInfoBlockDimX = magicCUDAVar "blockDim" "x",
-- --         _cudaThreadInfoBlockDimY = magicCUDAVar "blockDim" "y",
-- --         _cudaThreadInfoBlockDimZ = magicCUDAVar "blockDim" "z",
-- --         _cudaThreadInfoBlockIdxX = magicCUDAVar "blockIdx" "x",
-- --         _cudaThreadInfoBlockIdxY = magicCUDAVar "blockIdx" "y",
-- --         _cudaThreadInfoBlockIdxZ = magicCUDAVar "blockIdx" "z",
-- --         _cudaThreadInfoThreadIdxX = magicCUDAVar "threadIdx" "x",
-- --         _cudaThreadInfoThreadIdxY = magicCUDAVar "threadIdx" "y",
-- --         _cudaThreadInfoThreadIdxZ = magicCUDAVar "threadIdx" "z",
-- --         _cudaThreadInfoGridDimX = magicCUDAVar "gridDim" "x",
-- --         _cudaThreadInfoGridDimY = magicCUDAVar "gridDim" "y",
-- --         _cudaThreadInfoGridDimZ = magicCUDAVar "gridDim" "z"
-- --       }
-- --   where
-- --     magicCUDAVar var mem = JanusCUDA $ JanusC $ pure $ RVal (Member (Var (Id var noLoc) noLoc) (Id mem noLoc) noLoc)

-- -- runEmulatedCUDAT_ ::
-- --   ( JanusTyped e Int64,
-- --     ExpOrd e Int64,
-- --     CmdRange m e,
-- --     Num (e Int64),
-- --     Num (e Int32),
-- --     ExpIntegralCast e Int64 Int32
-- --   ) =>
-- --   CUlaunchConfig ->
-- --   CUDAT e m () ->
-- --   m ()
-- -- runEmulatedCUDAT_ conf (CUDAT m) =
-- --   rangeM 0 (fromIntegral $ conf ^. cuLaunchConfigGridDimX) $ \blockIdxX ->
-- --     rangeM 0 (fromIntegral $ conf ^. cuLaunchConfigGridDimY) $ \blockIdxY ->
-- --       rangeM 0 (fromIntegral $ conf ^. cuLaunchConfigGridDimZ) $ \blockIdxZ ->
-- --         runReaderT m $
-- --           CUDAThreadInfo
-- --             { _cudaThreadInfoBlockIdxX = toIntegral blockIdxX,
-- --               _cudaThreadInfoBlockIdxY = toIntegral blockIdxY,
-- --               _cudaThreadInfoBlockIdxZ = toIntegral blockIdxZ,
-- --               _cudaThreadInfoBlockDimX = fromIntegral (conf ^. cuLaunchConfigBlockDimX),
-- --               _cudaThreadInfoBlockDimY = fromIntegral (conf ^. cuLaunchConfigBlockDimY),
-- --               _cudaThreadInfoBlockDimZ = fromIntegral (conf ^. cuLaunchConfigBlockDimZ),
-- --               _cudaThreadInfoThreadIdxX = undefined,
-- --               _cudaThreadInfoThreadIdxY = undefined,
-- --               _cudaThreadInfoThreadIdxZ = undefined,
-- --               _cudaThreadInfoGridDimX = fromIntegral (conf ^. cuLaunchConfigGridDimX),
-- --               _cudaThreadInfoGridDimY = fromIntegral (conf ^. cuLaunchConfigGridDimY),
-- --               _cudaThreadInfoGridDimZ = fromIntegral (conf ^. cuLaunchConfigGridDimZ)
-- --             }
