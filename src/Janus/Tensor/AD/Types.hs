{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Core AD configuration, 'ADScalar' special-math class, verified first- and
-- second-order scalar derivative tables, 'PrimAttrMap' extension hooks
-- (checkpointing & custom primitive JVP/VJP/DOF rules), and typed IR helpers
-- shared by Forward, Reverse, Forward-Laplacian (DOF), and Inverse Accumulation
-- AD modes.
module Janus.Tensor.AD.Types
  ( -- * AD Configuration
    ADConfig (..),
    defaultADConfig,

    -- * Differentiable Scalar Class (`ADScalar`)
    ADScalar (..),
    pentagammaT,

    -- * Verified First- and Second-Order Scalar Derivative Tables
    unOpDeriv1,
    unOpDeriv1Diff,
    unOpDeriv2,
    binOpDeriv1,
    binOpDeriv1Diff,
    binOpDeriv2,
    scalarUnOp1,
    scalarUnOp2,
    scalarBinOp1,
    scalarBinOp2,

    -- * Open-World `PrimAttrMap` AD Extension Hooks
    CheckpointAttr (..),
    CustomScalarDOFRule (..),
    CustomScalarADRule (..),
    CustomKernelADRule (..),
    CustomKernelDOFRule (..),
    CustomNodeADCall (..),
    CustomNodeADAttr (..),
    checkpointAttrKey,
    scalarADRuleKey,
    kernelADRuleKey,
    kernelDOFRuleKey,
    customNodeADKey,
    attachScalarADRule,
    attachKernelADRule,
    attachKernelDOFRule,
    computeCustomADCallId,
    mkCustomNodeADAttrs,
    mkRematBarrierAttrs,
    isCheckpointNode,
    isCheckpointExpr,
    rebuildCustomAnnotatedOuts,
    customNodeAllOutDigests,
    normalizeCustomADNode,
    normalizeCustomADNodeWith,

    -- * Typed Singleton & IR Helpers
    SomeRawNodeBox (..),
    SomeRawNodeAny (..),
    RawNodeDyn (..),
    withIxSet,
    isFloatScalar,
    withFloatScalar,
    isDiffScalar,
    withDiffScalar,
    conjRawExpr,
    conjRawNode,
    zeroRawExpr,
    oneRawExpr,
    zeroRawNode,
    addRawExpr,
    subRawExpr,
    mulRawExpr,
    addRawNode,
    addCotRawExpr,
    addCotRawNode,
    isCotAdditiveScalar,
    scaleRawNode,
    isZeroRawExpr,
    isOneRawExpr,
    isZeroRawNode,
    maxVarInExpr,
    maxVarInNode,
    maxVarInIx,
    rawExprToExpr,
    rawNodeToTab,
    tabToRawNode,
    rawExprInScope,
    rawIxInScope,
    rawNodeInScope,
    bindIxExprInScope,
    bindIx2ExprInScope,
    enterSTScope,
    collectLocalSTNames,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify')
import qualified Data.ByteString.Char8 as BS8
import Data.Complex (Complex)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word32, Word64)
import Janus.Expression.SpecialMath (ExpSpecialMath (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Custom (HExprs (..), KernelPrimSpec (..), ScalarPrimSpec (..))
import qualified Janus.Tensor.Custom as Custom
import Janus.Tensor.Compile.DagWalk (ExprSummary (..), analyzeExprSummary, analyzeIxSummary, analyzeNodeSummary)
import Janus.Tensor.DSL
  ( digammaT,
    erfT,
    erfcT,
    erfinvT,
    expm1T,
    lgammaT,
    lit,
    log1pT,
    rsqrtT,
    select,
    tetragammaT,
    trigammaT,
    truncT,
    (.<),
    (.<=),
    (.==),
    (.||),
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    S (..),
    Scope,
    VarRole (..),
    binderId,
    emptyScope,
    extendScopeTo,
    nameId,
    nameOf,
    scopeNext,
    unsafeAdvanceScope,
    unsafeBinderAtId,
    unsafeCoerceBinderScope,
    withDistinctExt,
    withFresh,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    AffineScanAttr (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarUnOp (..),
    TNode (..),
    Tab (..),
    affineScanAttrKey,
    fromNode,
    liftRawExpr,
    liftRawNode,
    materialize,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkExprOpen,
    mkFor,
    mkGuardedAffine,
    mkIRDigest,
    mkIf,
    mkImagPart,
    mkIndex,
    mkIterate,
    mkKernelCall,
    mkKernelPrimOut,
    mkLet,
    mkLit,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    evalIxExpr,
    rawExprDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedNode,
    sinkExpr,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index (IxSet (..), SIx (..), emptyDimEnv, eqSIx)
import Janus.Tensor.Subst (extendSubSubstIx, idSub, substExpr, substSingleIx)
import Janus.Tensor.Types
  ( PrimAttrKey,
    PrimAttrMap,
    PrimAttrOf,
    emptyPrimAttrs,
    insertPrimAttr,
    lookupPrimAttr,
    primAttrKey,
    primTagAttrKey,
  )
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. AD Configuration
--------------------------------------------------------------------------------

data ADConfig = ADConfig
  { -- | Maximum trip count recorded for data-dependent 'STWhile' loops in
    -- reverse-mode 'TensorST' differentiation (keeps static stack scratchpads
    -- zero-allocation in C/CUDA).
    adMaxWhileIters :: !Int,
    -- | Optional default segment stride @B@ for checkpointed 'NScan' reverse
    -- passes (@Nothing@ saves full scan carry sequence; @Just b@ saves every
    -- @b@-th carry and recomputes segments).
    adScanCheckpointStride :: !(Maybe Int),
    -- | Maximum active variable swell dimension @d_max@ allowed for exact
    -- affine-preimage / Schur-complement elimination in Inverse Accumulation
    -- Mode ('Janus.Tensor.AD.Inverse').
    adInverseMaxSwell :: !Int,
    -- | Numerical pivot threshold for Schur-complement elimination in Inverse
    -- Accumulation Mode.
    adInversePivotEps :: !Double
  }
  deriving stock (Eq, Ord, Show)

defaultADConfig :: ADConfig
defaultADConfig =
  ADConfig
    { adMaxWhileIters = 256,
      adScanCheckpointStride = Nothing,
      adInverseMaxSwell = 64,
      adInversePivotEps = 1.0e-12
    }

--------------------------------------------------------------------------------
-- 2. Differentiable Scalar Class (`ADScalar`) & `pentagammaT`
--------------------------------------------------------------------------------

-- | Special mathematical functions closed under arbitrary-order differentiation,
-- implemented for host scalars ('Double', 'Float'), staged 'Expr's, and all
-- polymorphic AD wrappers ('Dual', 'Rev', 'DOFJet').
class (Floating a) => ADScalar a where
  adLGamma :: a -> a
  adDigamma :: a -> a
  adTrigamma :: a -> a
  adTetragamma :: a -> a
  adPentagamma :: a -> a
  adErf :: a -> a
  adErfc :: a -> a
  adErfInv :: a -> a
  adLog1p :: a -> a
  adExpm1 :: a -> a
  adRsqrt :: a -> a
  adRsqrt x = 1 / sqrt x

-- | Embedded branch-free recurrence + Bernoulli asymptotic series for the
-- pentagamma function @psi_3(x) = d/dx tetragamma(x)@ for @x > 0@
-- (satisfies @psi_3(x) = psi_3(x+1) + 6/x^4@).
pentagammaT ::
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Expr a ->
  Expr a
pentagammaT x0 =
  let ks = [0 .. 7 :: Int]
      shifts = [select ((x0 + lit (fromIntegral k)) .< 8) 1 0 | k <- ks]
      x = x0 + foldl (+) 0 shifts
      acc =
        foldl
          (+)
          0
          [ let xk = x0 + lit (fromIntegral k)
             in select (xk .< 8) (6 / (xk * xk * xk * xk)) 0
            | k <- ks
          ]
      invX = 1 / x
      invX2 = invX * invX
      invX3 = invX2 * invX
      invX4 = invX2 * invX2
      invX5 = invX4 * invX
   in acc
        + 2 * invX3
        + 3 * invX4
        + invX5
          * ( 2
                - invX2
                  * ( 1
                        - invX2
                          * ( (4 / 3)
                                - invX2 * (3 - invX2 * 10)
                            )
                    )
            )

tetragammaHost :: (Floating a, Ord a) => a -> a
tetragammaHost x0 = go (8 :: Int) x0 0
  where
    go 0 x acc =
      let invX = 1 / x
          invX2 = invX * invX
          invX3 = invX2 * invX
          invX4 = invX2 * invX2
       in acc
            - invX2
            - invX3
            - invX4
              * ( (1 / 2)
                    - invX2
                      * ( (1 / 6)
                            - invX2
                              * ( (1 / 6)
                                    - invX2 * ((3 / 10) - invX2 * (5 / 6))
                                )
                        )
                )
    go k x acc
      | x < 8 = go (k - 1) (x + 1) (acc - 2 / (x * x * x))
      | otherwise = go (k - 1) x acc

pentagammaHost :: (Floating a, Ord a) => a -> a
pentagammaHost x0 = go (8 :: Int) x0 0
  where
    go 0 x acc =
      let invX = 1 / x
          invX2 = invX * invX
          invX3 = invX2 * invX
          invX4 = invX2 * invX2
          invX5 = invX4 * invX
       in acc
            + 2 * invX3
            + 3 * invX4
            + invX5 * (2 - invX2 * (1 - invX2 * ((4 / 3) - invX2 * (3 - invX2 * 10))))
    go k x acc
      | x < 8 = go (k - 1) (x + 1) (acc + 6 / (x * x * x * x))
      | otherwise = go (k - 1) x acc

instance ADScalar Double where
  adLGamma = runIdentity . lgammaE . Identity
  adDigamma = runIdentity . digammaE . Identity
  adTrigamma = runIdentity . trigammaE . Identity
  adTetragamma = tetragammaHost
  adPentagamma = pentagammaHost
  adErf = runIdentity . erfE . Identity
  adErfc = runIdentity . erfcE . Identity
  adErfInv = runIdentity . erfinvE . Identity
  adLog1p = runIdentity . log1pE . Identity
  adExpm1 = runIdentity . expm1E . Identity
  adRsqrt = runIdentity . rsqrtE . Identity

instance ADScalar Float where
  adLGamma = runIdentity . lgammaE . Identity
  adDigamma = runIdentity . digammaE . Identity
  adTrigamma = runIdentity . trigammaE . Identity
  adTetragamma = tetragammaHost
  adPentagamma = pentagammaHost
  adErf = runIdentity . erfE . Identity
  adErfc = runIdentity . erfcE . Identity
  adErfInv = runIdentity . erfinvE . Identity
  adLog1p = runIdentity . log1pE . Identity
  adExpm1 = runIdentity . expm1E . Identity
  adRsqrt = runIdentity . rsqrtE . Identity

instance ADScalar (Expr Double) where
  adLGamma = lgammaT
  adDigamma = digammaT
  adTrigamma = trigammaT
  adTetragamma = tetragammaT
  adPentagamma = pentagammaT
  adErf = erfT
  adErfc = erfcT
  adErfInv = erfinvT
  adLog1p = log1pT
  adExpm1 = expm1T
  adRsqrt = rsqrtT

instance ADScalar (Expr Float) where
  adLGamma = lgammaT
  adDigamma = digammaT
  adTrigamma = trigammaT
  adTetragamma = tetragammaT
  adPentagamma = pentagammaT
  adErf = erfT
  adErfc = erfcT
  adErfInv = erfinvT
  adLog1p = log1pT
  adExpm1 = expm1T
  adRsqrt = rsqrtT

--------------------------------------------------------------------------------
-- 3. Verified First- and Second-Order Scalar Derivative Tables
--------------------------------------------------------------------------------

-- | First derivative @f'(x)@ for any 'ScalarUnOp' at staged primal @x@.
unOpDeriv1 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ScalarUnOp a ->
  Expr a ->
  Expr a
unOpDeriv1 op x = case op of
  UNeg -> negate 1
  UAbs -> signum x
  USignum -> 0
  URecip -> negate (1 / (x * x))
  UExp -> exp x
  ULog -> 1 / x
  USqrt -> 0.5 / sqrt x
  USin -> cos x
  UCos -> negate (sin x)
  UTan ->
    let t = tan x
     in 1 + t * t
  UAsin -> rsqrtT (1 - x * x)
  UAcos -> negate (rsqrtT (1 - x * x))
  UAtan -> 1 / (1 + x * x)
  USinh -> cosh x
  UCosh -> sinh x
  UTanh ->
    let t = tanh x
     in 1 - t * t
  UAsinh -> rsqrtT (1 + x * x)
  UAcosh -> rsqrtT (x * x - 1)
  UAtanh -> 1 / (1 - x * x)
  ULGamma -> digammaT x
  UDigamma -> trigammaT x
  UTrigamma -> tetragammaT x
  UErf -> (2 / sqrt pi) * exp (negate (x * x))
  UErfc -> negate ((2 / sqrt pi) * exp (negate (x * x)))
  UErfInv ->
    let y = erfinvT x
     in (sqrt pi * 0.5) * exp (y * y)
  ULog1p -> 1 / (1 + x)
  UExpm1 -> exp x
  URsqrt ->
    let r = rsqrtT x
     in negate 0.5 * r * r * r
  UFloor -> 0
  UCeil -> 0
  UTrunc -> 0
  URound -> 0
  UConj -> 1
  UNot -> error "unOpDeriv1: UNot is not differentiable"

-- | Holomorphic first derivative @f'(x)@ for any 'ScalarUnOp' on real OR
-- complex differentiable scalars (no 'Ord a' required; falls back to
-- 'unOpDeriv1' on real scalars for real-only special functions).
unOpDeriv1Diff ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  ScalarUnOp a ->
  Expr a ->
  Expr a
unOpDeriv1Diff op x =
  withFloatScalar @a
    ( case op of
        UNeg -> negate 1
        USignum -> 0
        URecip -> negate (1 / (x * x))
        UExp -> exp x
        ULog -> 1 / x
        USqrt -> 0.5 / sqrt x
        USin -> cos x
        UCos -> negate (sin x)
        UTan -> let t = tan x in 1 + t * t
        UAsin -> 1 / sqrt (1 - x * x)
        UAcos -> negate (1 / sqrt (1 - x * x))
        UAtan -> 1 / (1 + x * x)
        USinh -> cosh x
        UCosh -> sinh x
        UTanh -> let t = tanh x in 1 - t * t
        UAsinh -> 1 / sqrt (1 + x * x)
        UAcosh -> 1 / sqrt (x * x - 1)
        UAtanh -> 1 / (1 - x * x)
        ULog1p -> 1 / (1 + x)
        UExpm1 -> exp x
        URsqrt -> let r = 1 / sqrt x in negate 0.5 * r * r * r
        UConj -> 1
        _ -> error "unOpDeriv1Diff: non-holomorphic or real-only unary op on complex scalar"
    )
    (unOpDeriv1 op x)

-- | Second derivative @f''(x)@ for any 'ScalarUnOp' at staged primal @x@
-- (used directly by Forward Laplacian / DOF).
unOpDeriv2 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ScalarUnOp a ->
  Expr a ->
  Expr a
unOpDeriv2 op x = case op of
  UNeg -> 0
  UAbs -> 0
  USignum -> 0
  URecip -> 2 / (x * x * x)
  UExp -> exp x
  ULog -> negate (1 / (x * x))
  USqrt -> negate 0.25 / (x * sqrt x)
  USin -> negate (sin x)
  UCos -> negate (cos x)
  UTan ->
    let t = tan x
     in 2 * t * (1 + t * t)
  UAsin ->
    let r = rsqrtT (1 - x * x)
     in x * r * r * r
  UAcos ->
    let r = rsqrtT (1 - x * x)
     in negate (x * r * r * r)
  UAtan ->
    let d = 1 + x * x
     in negate (2 * x) / (d * d)
  USinh -> sinh x
  UCosh -> cosh x
  UTanh ->
    let t = tanh x
     in negate 2 * t * (1 - t * t)
  UAsinh ->
    let r = rsqrtT (1 + x * x)
     in negate (x * r * r * r)
  UAcosh ->
    let r = rsqrtT (x * x - 1)
     in negate (x * r * r * r)
  UAtanh ->
    let d = 1 - x * x
     in (2 * x) / (d * d)
  ULGamma -> trigammaT x
  UDigamma -> tetragammaT x
  UTrigamma -> pentagammaT x
  UErf -> negate (4 / sqrt pi) * x * exp (negate (x * x))
  UErfc -> (4 / sqrt pi) * x * exp (negate (x * x))
  UErfInv ->
    let y = erfinvT x
        fp = (sqrt pi * 0.5) * exp (y * y)
     in 2 * y * fp * fp
  ULog1p ->
    let d = 1 + x
     in negate (1 / (d * d))
  UExpm1 -> exp x
  URsqrt ->
    let r = rsqrtT x
        r2 = r * r
     in 0.75 * r2 * r2 * r
  UFloor -> 0
  UCeil -> 0
  UTrunc -> 0
  URound -> 0
  UConj -> 0
  UNot -> error "unOpDeriv2: UNot is not differentiable"

-- | First partial derivatives @(df/dx, df/dy)@ for any 'ScalarBinOp'.
binOpDeriv1 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ScalarBinOp a ->
  Expr a ->
  Expr a ->
  (Expr a, Expr a)
binOpDeriv1 op x y = case op of
  BAdd -> (1, 1)
  BSub -> (1, negate 1)
  BMul -> (y, x)
  BDiv -> (1 / y, negate x / (y * y))
  BPow ->
    let dx = select ((x .== 0) .|| (y .== 0)) 0 (y * (x ** (y - 1)))
        dy = select (x .<= 0) 0 ((x ** y) * log (select (x .<= 0) 1 x))
     in (dx, dy)
  BFMod -> (1, negate (truncT (x / y)))
  BQuot -> (0, 0)
  BRem -> (0, 0)
  BAnd -> error "binOpDeriv1: BAnd is not differentiable"
  BOr -> error "binOpDeriv1: BOr is not differentiable"

-- | Holomorphic first partial derivatives @(df/dx, df/dy)@ for real OR complex
-- differentiable scalars (no 'Ord a' required).
binOpDeriv1Diff ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  ScalarBinOp a ->
  Expr a ->
  Expr a ->
  (Expr a, Expr a)
binOpDeriv1Diff op x y =
  withFloatScalar @a
    ( case op of
        BAdd -> (1, 1)
        BSub -> (1, negate 1)
        BMul -> (y, x)
        BDiv -> (1 / y, negate x / (y * y))
        BPow -> (y * (x ** (y - 1)), (x ** y) * log x)
        _ -> error "binOpDeriv1Diff: unsupported binary op on complex scalar"
    )
    (binOpDeriv1 op x y)

-- | Second partial derivatives @(d2f/dx2, d2f/dxdy, d2f/dy2)@ for any 'ScalarBinOp'.
binOpDeriv2 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ScalarBinOp a ->
  Expr a ->
  Expr a ->
  (Expr a, Expr a, Expr a)
binOpDeriv2 op x y = case op of
  BAdd -> (0, 0, 0)
  BSub -> (0, 0, 0)
  BMul -> (0, 1, 0)
  BDiv -> (0, negate 1 / (y * y), (2 * x) / (y * y * y))
  BPow ->
    let safeX = select (x .<= 0) 1 x
        lx = log safeX
        dxx = select ((x .== 0) .|| (y .== 0) .|| (y .== 1)) 0 (y * (y - 1) * (x ** (y - 2)))
        dxy = select (x .<= 0) 0 ((safeX ** (y - 1)) * (1 + y * lx))
        dyy = select (x .<= 0) 0 ((safeX ** y) * lx * lx)
     in (dxx, dxy, dyy)
  BFMod -> (0, 0, 0)
  BQuot -> (0, 0, 0)
  BRem -> (0, 0, 0)
  BAnd -> error "binOpDeriv2: BAnd is not differentiable"
  BOr -> error "binOpDeriv2: BOr is not differentiable"

-- | Polymorphic host/ADScalar first derivative helper (used by 'Dual' / 'Rev' / 'DOFJet').
scalarUnOp1 :: (ADScalar a) => String -> a -> a
scalarUnOp1 nm x = case nm of
  "recip" -> negate (1 / (x * x))
  "exp" -> exp x
  "log" -> 1 / x
  "sqrt" -> 0.5 / sqrt x
  "sin" -> cos x
  "cos" -> negate (sin x)
  "tan" -> let t = tan x in 1 + t * t
  "asin" -> adRsqrt (1 - x * x)
  "acos" -> negate (adRsqrt (1 - x * x))
  "atan" -> 1 / (1 + x * x)
  "sinh" -> cosh x
  "cosh" -> sinh x
  "tanh" -> let t = tanh x in 1 - t * t
  "asinh" -> adRsqrt (1 + x * x)
  "acosh" -> adRsqrt (x * x - 1)
  "atanh" -> 1 / (1 - x * x)
  "lgamma" -> adDigamma x
  "digamma" -> adTrigamma x
  "trigamma" -> adTetragamma x
  "tetragamma" -> adPentagamma x
  "erf" -> (2 / sqrt pi) * exp (negate (x * x))
  "erfc" -> negate ((2 / sqrt pi) * exp (negate (x * x)))
  "erfinv" -> let y = adErfInv x in (sqrt pi * 0.5) * exp (y * y)
  "log1p" -> 1 / (1 + x)
  "expm1" -> exp x
  "rsqrt" -> let r = adRsqrt x in negate 0.5 * r * r * r
  _ -> 0

-- | Polymorphic host/ADScalar second derivative helper (used by 'DOFJet').
scalarUnOp2 :: (ADScalar a) => String -> a -> a
scalarUnOp2 nm x = case nm of
  "recip" -> 2 / (x * x * x)
  "exp" -> exp x
  "log" -> negate (1 / (x * x))
  "sqrt" -> negate 0.25 / (x * sqrt x)
  "sin" -> negate (sin x)
  "cos" -> negate (cos x)
  "tan" -> let t = tan x in 2 * t * (1 + t * t)
  "asin" -> let r = adRsqrt (1 - x * x) in x * r * r * r
  "acos" -> let r = adRsqrt (1 - x * x) in negate (x * r * r * r)
  "atan" -> let d = 1 + x * x in negate (2 * x) / (d * d)
  "sinh" -> sinh x
  "cosh" -> cosh x
  "tanh" -> let t = tanh x in negate 2 * t * (1 - t * t)
  "asinh" -> let r = adRsqrt (1 + x * x) in negate (x * r * r * r)
  "acosh" -> let r = adRsqrt (x * x - 1) in negate (x * r * r * r)
  "atanh" -> let d = 1 - x * x in (2 * x) / (d * d)
  "lgamma" -> adTrigamma x
  "digamma" -> adTetragamma x
  "trigamma" -> adPentagamma x
  "erf" -> negate (4 / sqrt pi) * x * exp (negate (x * x))
  "erfc" -> (4 / sqrt pi) * x * exp (negate (x * x))
  "erfinv" ->
    let y = adErfInv x
        fp = (sqrt pi * 0.5) * exp (y * y)
     in 2 * y * fp * fp
  "log1p" -> let d = 1 + x in negate (1 / (d * d))
  "expm1" -> exp x
  "rsqrt" -> let r = adRsqrt x; r2 = r * r in 0.75 * r2 * r2 * r
  _ -> 0

scalarBinOp1 :: (Floating a) => String -> a -> a -> (a, a)
scalarBinOp1 nm x y = case nm of
  "div" -> (1 / y, negate x / (y * y))
  "pow" -> (y * (x ** (y - 1)), (x ** y) * log x)
  _ -> (0, 0)

scalarBinOp2 :: (Floating a) => String -> a -> a -> (a, a, a)
scalarBinOp2 nm x y = case nm of
  "div" -> (0, negate 1 / (y * y), (2 * x) / (y * y * y))
  "pow" ->
    let lx = log x
     in (y * (y - 1) * (x ** (y - 2)), (x ** (y - 1)) * (1 + y * lx), (x ** y) * lx * lx)
  _ -> (0, 0, 0)

--------------------------------------------------------------------------------
-- 4. Open-World `PrimAttrMap` AD Extension Hooks
--------------------------------------------------------------------------------

-- | Annotation payload attached via 'PrimAttrOf' @"ad_checkpoint"@.
data CheckpointAttr
  = -- | Rematerialize the wrapped subgraph during reverse-mode AD instead of
    -- keeping its internal activations alive.
    CheckpointRegion
  | -- | Segment stride @B@ for checkpointed 'NScan' reverse-mode AD
    -- (stores every @B@-th carry, recomputes each @B@-step segment locally).
    CheckpointScan !Int
  deriving stock (Eq, Ord, Show)

type instance PrimAttrOf "ad_checkpoint" = CheckpointAttr

checkpointAttrKey :: PrimAttrKey CheckpointAttr
checkpointAttrKey = primAttrKey @"ad_checkpoint"

-- | Check whether a 'RawNode' carries an AD checkpoint annotation.
isCheckpointNode :: RawNode n i a -> Maybe CheckpointAttr
isCheckpointNode (NAnnotate _ attrs _) = lookupPrimAttr checkpointAttrKey attrs
isCheckpointNode _ = Nothing

-- | Check whether a 'RawExpr' carries an AD checkpoint annotation.
isCheckpointExpr :: RawExpr n a -> Maybe CheckpointAttr
isCheckpointExpr (EAnnotate _ attrs _) = lookupPrimAttr checkpointAttrKey attrs
isCheckpointExpr _ = Nothing

-- | Zero-copy 'NAnnotate' attribute map carrying a unique rematerialization
-- barrier tag in 'primTagAttrKey'. Wrapping boundary inputs with this tag
-- during backward rematerialization gives recomputed interior nodes distinct
-- Merkle SHA-256 digests from their forward-pass twins (preventing CSE from
-- re-merging fwd/bwd activations and keeping forward buffers alive), while
-- compilation strips the wrapper as a zero-copy alias.
mkRematBarrierAttrs :: Text.Text -> PrimAttrMap
mkRematBarrierAttrs tag =
  insertPrimAttr primTagAttrKey ("remat_bwd:" <> tag) emptyPrimAttrs

-- | Wrapper avoiding impredicative polymorphism inside 'Maybe' for custom
-- scalar DOF rules.
newtype CustomScalarDOFRule = CustomScalarDOFRule
  { runCustomScalarDOF ::
      forall r a.
      (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
      Tab r (Expr a) ->
      [Expr a] ->
      [Tab r (Expr a)] ->
      [Expr a] ->
      (Tab r (Expr a), Expr a)
  }

-- | Open-world custom AD rule for a 'ScalarPrimSpec' attached via
-- 'PrimAttrOf' @"ad_scalar_rule"@.
data CustomScalarADRule = CustomScalarADRule
  { -- | Forward-mode JVP: given primal & tangent lists of homogeneous scalar
    -- expressions (matching @a@), return the tangent expression.
    csadJVP ::
      forall a.
      (TensorScalar a, Floating a, Ord a, Show a) =>
      [Expr a] ->
      [Expr a] ->
      Expr a,
    -- | Reverse-mode VJP: given primal arguments and output cotangent, return
    -- one cotangent contribution per argument.
    csadVJP ::
      forall a.
      (TensorScalar a, Floating a, Ord a, Show a) =>
      [Expr a] ->
      Expr a ->
      [Expr a],
    -- | Optional second-order DOF rule.
    csadDOF :: !(Maybe CustomScalarDOFRule)
  }

type instance PrimAttrOf "ad_scalar_rule" = CustomScalarADRule

scalarADRuleKey :: PrimAttrKey CustomScalarADRule
scalarADRuleKey = primAttrKey @"ad_scalar_rule"

-- | Open-world custom AD rule for a (single- or multi-output, possibly
-- heterogeneous-scalar) 'KernelPrimSpec' attached via
-- 'PrimAttrOf' @"ad_kernel_rule"@.
data CustomKernelADRule = CustomKernelADRule
  { -- | Forward-mode JVP: given primal input nodes and tangent input nodes,
    -- return one tangent node per output of the kernel call.
    ckadJVP ::
      [SomeRawNodeAny] ->
      [SomeRawNodeAny] ->
      [SomeRawNodeAny],
    -- | Reverse-mode VJP: given primal input nodes and one accumulated
    -- cotangent node per output of the kernel call, return one cotangent
    -- contribution per input.
    ckadVJP ::
      [SomeRawNodeAny] ->
      [SomeRawNodeAny] ->
      [SomeRawNodeAny]
  }

type instance PrimAttrOf "ad_kernel_rule" = CustomKernelADRule

kernelADRuleKey :: PrimAttrKey CustomKernelADRule
kernelADRuleKey = primAttrKey @"ad_kernel_rule"

attachScalarADRule :: CustomScalarADRule -> ScalarPrimSpec args ret -> ScalarPrimSpec args ret
attachScalarADRule rule spec =
  spec {spAttrs = insertPrimAttr scalarADRuleKey rule (spAttrs spec)}

attachKernelADRule :: CustomKernelADRule -> KernelPrimSpec inSpecs outSpecs -> KernelPrimSpec inSpecs outSpecs
attachKernelADRule rule spec =
  spec {kpAttrs = insertPrimAttr kernelADRuleKey rule (kpAttrs spec)}

-- | Optional second-order Forward-Laplacian / DOF rule for a 'KernelPrimSpec'
-- or pure-DSL 'CustomNodeADCall', attached to a kernel via
-- 'PrimAttrOf' @"ad_kernel_dof_rule"@.
newtype CustomKernelDOFRule = CustomKernelDOFRule
  { runCustomKernelDOF ::
      forall r a.
      (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
      Tab r (Expr a) -> -- ^ Diagonal metric @D :: Tab r (Expr a)@
      [SomeRawNodeAny] -> -- ^ Primal input nodes
      [SomeRawNodeAny] -> -- ^ Input first-order gradients (shape @r × inShape@)
      [SomeRawNodeAny] -> -- ^ Input second-order Laplacians (shape @inShape@)
      ([SomeRawNodeAny], [SomeRawNodeAny]) -- ^ @(output gradients, output Laplacians)@
  }

type instance PrimAttrOf "ad_kernel_dof_rule" = CustomKernelDOFRule

kernelDOFRuleKey :: PrimAttrKey CustomKernelDOFRule
kernelDOFRuleKey = primAttrKey @"ad_kernel_dof_rule"

attachKernelDOFRule :: CustomKernelDOFRule -> KernelPrimSpec inSpecs outSpecs -> KernelPrimSpec inSpecs outSpecs
attachKernelDOFRule rule spec =
  spec {kpAttrs = insertPrimAttr kernelDOFRuleKey rule (kpAttrs spec)}

-- | Shared single- or multi-output pure-DSL custom AD primitive invocation
-- attached to 'NAnnotate' via 'PrimAttrOf' @"ad_custom_node_rule"@.
--
-- During compilation, 'NAnnotate' is a zero-copy alias to its wrapped primal
-- node; during AD, the engine treats the call atomically over 'cnacInputs'
-- without traversing into the wrapped primal subgraph.
data CustomNodeADCall = CustomNodeADCall
  { cnacId :: !Digest,
    cnacName :: !Text.Text,
    cnacInputs :: ![SomeRawNodeAny],
    -- | Unwrapped primal output nodes (acyclic; annotated outputs are rebuilt on
    -- demand via 'rebuildCustomAnnotatedOuts').
    cnacOutputs :: ![SomeRawNodeAny],
    -- | Optional forward-mode JVP: @(primalIns, primalOuts, tangentIns) -> tangentOuts@.
    cnacJVP :: !(Maybe ([SomeRawNodeAny] -> [SomeRawNodeAny] -> [SomeRawNodeAny] -> [SomeRawNodeAny])),
    -- | Optional reverse-mode VJP: @(primalIns, primalOuts, outCotangents) -> inCotangents@.
    cnacVJP :: !(Maybe ([SomeRawNodeAny] -> [SomeRawNodeAny] -> [SomeRawNodeAny] -> [SomeRawNodeAny])),
    -- | Optional second-order DOF rule.
    cnacDOF :: !(Maybe CustomKernelDOFRule)
  }

data CustomNodeADAttr = CustomNodeADAttr
  { cnaCall :: !CustomNodeADCall,
    cnaOutIdx :: !Int
  }

type instance PrimAttrOf "ad_custom_node_rule" = CustomNodeADAttr

customNodeADKey :: PrimAttrKey CustomNodeADAttr
customNodeADKey = primAttrKey @"ad_custom_node_rule"

-- | Deterministic Merkle SHA-256 identity for a 'CustomNodeADCall'.
computeCustomADCallId :: Text.Text -> [SomeRawNodeAny] -> Int -> Digest
computeCustomADCallId nm ins numOuts =
  mkIRDigest
    "CustomADCall"
    [Text.encodeUtf8 nm, BS8.pack (show numOuts)]
    [rawNodeDigest n | SomeRawNodeAny _ n <- ins]

-- | Build the 'PrimAttrMap' for output @outIdx@ of a 'CustomNodeADCall',
-- including a unique 'primTagAttrKey' so distinct rules never collide in Merkle
-- digests.
mkCustomNodeADAttrs :: CustomNodeADCall -> Int -> PrimAttrMap -> PrimAttrMap
mkCustomNodeADAttrs call outIdx base =
  let tag = cnacName call <> ":" <> Text.pack (show (cnacId call)) <> ":" <> Text.pack (show outIdx)
   in insertPrimAttr primTagAttrKey tag $
        insertPrimAttr customNodeADKey (CustomNodeADAttr call outIdx) base

-- | Reconstruct the annotated primal output nodes for a 'CustomNodeADCall'
-- (preserving higher-order AD if a VJP/JVP rule differentiates through outputs).
rebuildCustomAnnotatedOuts :: CustomNodeADCall -> [SomeRawNodeAny]
rebuildCustomAnnotatedOuts call =
  [ SomeRawNodeAny sh (mkAnnotateNode (mkCustomNodeADAttrs call k emptyPrimAttrs) n)
    | (k, SomeRawNodeAny sh n) <- zip [0 :: Int ..] (cnacOutputs call)
  ]

-- | Digests of all annotated outputs of a 'CustomNodeADCall' in output order.
customNodeAllOutDigests :: CustomNodeADCall -> [Digest]
customNodeAllOutDigests call =
  [rawNodeDigest n | SomeRawNodeAny _ n <- rebuildCustomAnnotatedOuts call]

withRawExprScalar :: RawExpr m b -> ((TensorScalar b) => r) -> r
withRawExprScalar expr k = case expr of
  ELit {} -> k
  EScalarVar {} -> k
  EOrd {} -> k
  EShapeSize {} -> k
  EUnOp {} -> k
  EBinOp {} -> k
  ECmp {} -> k
  ESelect {} -> k
  EIf {} -> k
  ELet {} -> k
  ECast {} -> k
  ERealPart {} -> k
  EImagPart {} -> k
  EMkComplex {} -> k
  EIndex {} -> k
  EReduce {} -> k
  EScalarPrim {} -> k
  EAnnotate {} -> k
  EReadSTRef {} -> k
  EReadMTab {} -> k
  ERunSTScalar {} -> k
  EGuardedAffine {} -> k

data NormNodeBox where
  NormNodeBox :: (TensorScalar b) => !(SIx k) -> !(RawNode m k b) -> NormNodeBox

data NormExprBox where
  NormExprBox :: (TensorScalar b) => !(RawExpr m b) -> NormExprBox

data NormADState = NormADState
  { nasNodes :: !(Map.Map Digest NormNodeBox),
    nasBoxes :: !(Map.Map Digest SomeRawNodeAny),
    nasExprs :: !(Map.Map Digest NormExprBox)
  }

-- | Synchronize 'cnacInputs' and 'cnacOutputs' inside any 'CustomNodeADAttr'
-- annotations with a bottom-up node normalizer (e.g. 'cseRawNode') so input
-- digests inside custom AD attributes match the CSE'd parent nodes in the DAG.
normalizeCustomADNode ::
  forall i a.
  (TensorScalar a) =>
  (forall k b. (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b) ->
  RawNode VoidS i a ->
  RawNode VoidS i a
normalizeCustomADNode = normalizeCustomADNodeWith (const False)

-- | Like 'normalizeCustomADNode', but treats any 'CustomNodeADCall' satisfying
-- @isAtomic@ as an opaque AD boundary (synchronizing its 'cnacInputs' without
-- traversing into its opaque primal @inner@ subgraph).
normalizeCustomADNodeWith ::
  forall i a.
  (TensorScalar a) =>
  (CustomNodeADCall -> Bool) ->
  (forall k b. (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b) ->
  RawNode VoidS i a ->
  RawNode VoidS i a
normalizeCustomADNodeWith isAtomic normFn rootNode =
  evalState (goN rootNode) (NormADState Map.empty Map.empty Map.empty)
  where
    goBox :: SomeRawNodeAny -> State NormADState SomeRawNodeAny
    goBox (SomeRawNodeAny _ n) = do
      let dig = rawNodeDigest n
      mHit <- gets (Map.lookup dig . nasBoxes)
      case mHit of
        Just box -> pure box
        Nothing -> do
          let nNorm = normFn n
          n' <- goN nNorm
          let box = SomeRawNodeAny (rawNodeShape n') n'
          modify' (\st -> st {nasBoxes = Map.insert dig box (nasBoxes st)})
          pure box

    goN :: forall m k b. (TensorScalar b) => RawNode m k b -> State NormADState (RawNode m k b)
    goN node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig . nasNodes)
      case mCached of
        Just (NormNodeBox sh' (n' :: RawNode m' k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure (unsafeCoerce n')
        _ -> do
          res <- computeN node
          modify' (\st -> st {nasNodes = Map.insert dig (NormNodeBox sh0 res) (nasNodes st)})
          pure res

    computeN :: forall m k b. (TensorScalar b) => RawNode m k b -> State NormADState (RawNode m k b)
    computeN = \case
      n@(NInput {}) -> pure n
      NFor _ s v body -> mkFor s v <$> goE body
      NReindex _ m inner -> mkReindex m <$> goN inner
      NScatter _ cm si sj v ix e -> mkScatter cm si sj v <$> goIxN ix <*> goE e
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM goAccN stms
      NRunST _ s (STProgram stms r) -> mkRunST s . (`STProgram` r) <$> mapM goSTN stms
      NRunSTOut _ (STMultiCall _ stms outs) idx -> (\stms' -> mkRunSTOut (mkSTMultiCall stms' outs) idx) <$> mapM goSTN stms
      NScan _ s initE xs cv xv stepE -> (\ie xn se -> mkScan s ie xn cv xv se) <$> goE initE <*> goN xs <*> goE stepE
      NAssocScan _ m s xs -> mkAssocScan m s <$> goN xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand n ls) -> (`ContractOperand` ls) <$> goN n) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> do
        args' <- goHNodes (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> goHNodes ctxs <*> pure st <*> pure diag <*> goN initN <*> goN stepBody
      NAnnotate _ attrs inner ->
        case lookupPrimAttr customNodeADKey attrs of
          Just (CustomNodeADAttr call outIdx)
            | isAtomic call -> do
                ins' <- mapM goBox (cnacInputs call)
                let outs' = cnacOutputs call
                    newId = computeCustomADCallId (cnacName call) ins' (length outs')
                    call' = call {cnacId = newId, cnacInputs = ins', cnacOutputs = outs'}
                    attrs' = mkCustomNodeADAttrs call' outIdx attrs
                pure (mkAnnotateNode attrs' inner)
          _ -> do
            inner' <- goN inner
            attrs1 <- case lookupPrimAttr affineScanAttrKey attrs of
              Nothing -> pure attrs
              Just (AffineScanAttr shA asN bsN) -> do
                asN' <- goN asN
                bsN' <- goN bsN
                pure (insertPrimAttr affineScanAttrKey (AffineScanAttr shA asN' bsN') attrs)
            case lookupPrimAttr customNodeADKey attrs1 of
              Nothing -> pure (mkAnnotateNode attrs1 inner')
              Just (CustomNodeADAttr call outIdx) -> do
                ins' <- mapM goBox (cnacInputs call)
                outs' <-
                  mapM
                    ( \(k, box) ->
                        if k == outIdx
                          then case tryCloseNode inner' of
                            Just closedInner -> pure (SomeRawNodeAny (rawNodeShape closedInner) closedInner)
                            Nothing -> goBox box
                          else goBox box
                    )
                    (zip [0 :: Int ..] (cnacOutputs call))
                let newId = computeCustomADCallId (cnacName call) ins' (length outs')
                    call' = call {cnacId = newId, cnacInputs = ins', cnacOutputs = outs'}
                    attrs' = mkCustomNodeADAttrs call' outIdx attrs1
                pure (mkAnnotateNode attrs' inner')

    goHNodes :: HNodeArgs m specs -> State NormADState (HNodeArgs m specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goN n <*> goHNodes rest

    goE :: forall m b. RawExpr m b -> State NormADState (RawExpr m b)
    goE expr = withRawExprScalar expr $ do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . nasExprs)
      case mHit of
        Just (NormExprBox (e' :: RawExpr m' b'))
          | Just Refl <- eqT @b @b' -> pure (unsafeCoerce e')
        _ -> do
          res <- case expr of
            EOrd _ ix -> mkOrd <$> goIxN ix
            EUnOp _ op x -> mkUnOp op <$> goE x
            ERealPart _ x -> mkRealPart <$> goE x
            EImagPart _ x -> mkImagPart <$> goE x
            EMkComplex _ re im -> mkMkComplex <$> goE re <*> goE im
            EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
            ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
            ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
            EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
            ELet _ v rhs body -> mkLet v <$> goE rhs <*> goE body
            ECast _ x -> mkCast <$> goE x
            EIndex _ n ix -> mkIndex <$> goN n <*> goIxN ix
            EReduce _ mon s v body -> mkReduce mon s v <$> goE body
            EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
            EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goE x
            EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIxN ix
            ERunSTScalar _ (STProgram stms (RawExprS r)) ->
              mkRunSTScalar <$> (STProgram <$> mapM goSTN stms <*> (RawExprS <$> goE r))
            EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIxN ix <*> goE body
            other -> pure other
          modify' (\st -> st {nasExprs = Map.insert dig (NormExprBox res) (nasExprs st)})
          pure res

    goHExprs :: HExprArgs m ts -> State NormADState (HExprArgs m ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goE e <*> goHExprs rest

    goIxN :: RawIx m k -> State NormADState (RawIx m k)
    goIxN = \case
      RIxPair x y -> RIxPair <$> goIxN x <*> goIxN y
      RIxFst p -> RIxFst <$> goIxN p
      RIxSnd p -> RIxSnd <$> goIxN p
      RIxInL s x -> RIxInL s <$> goIxN x
      RIxInR s x -> RIxInR s <$> goIxN x
      RIxTag p x -> RIxTag p <$> goIxN x
      RIxUntag x -> RIxUntag <$> goIxN x
      RIxApplyIso iso x -> RIxApplyIso iso <$> goIxN x
      RIxApplyPrism pr x -> RIxApplyPrism pr <$> goIxN x
      RIxFromOrd s e -> RIxFromOrd s <$> goE e
      other -> pure other

    goAccN :: AccumStmt m k b -> State NormADState (AccumStmt m k b)
    goAccN = \case
      AccumWrite ix e -> AccumWrite <$> goIxN ix <*> goE e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAccN body
      AccumWhen c body -> AccumWhen <$> goE c <*> mapM goAccN body

    goSliceN :: STMTabSlice m b -> State NormADState (STMTabSlice m b)
    goSliceN s =
      STMTabSlice (smsTabId s)
        <$> goE (smsRowOff s)
        <*> goE (smsColOff s)
        <*> goE (smsRows s)
        <*> goE (smsCols s)
        <*> goE (smsRowStride s)
        <*> pure (smsOp s)

    goSTN :: STStmt m -> State NormADState (STStmt m)
    goSTN = \case
      STNewRef r e -> STNewRef r <$> goE e
      STWriteRef r e -> STWriteRef r <$> goE e
      STNewMTab t s n -> STNewMTab t s <$> goN n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIxN ix <*> goE e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIxN ix <*> goE e
      STFor s v body -> STFor s v <$> mapM goSTN body
      STWhile c body -> STWhile <$> goE c <*> mapM goSTN body
      STWhen c body -> STWhen <$> goE c <*> mapM goSTN body
      STParFor s v body -> STParFor s v <$> mapM goSTN body
      STReduce m s v body rid -> STReduce m s v <$> goE body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSliceN sA <*> goSliceN sB <*> goSliceN sC <*> pure tri

--------------------------------------------------------------------------------
-- 5. Typed Singleton & IR Helpers
--------------------------------------------------------------------------------

data SomeRawNodeBox a where
  SomeRawNodeBox :: !(RawNode VoidS i a) -> SomeRawNodeBox a

-- | Heterogeneous existential closed 'RawNode' carrying both shape and
-- 'TensorScalar' witnesses (used by multi-output 'CustomKernelADRule' and
-- mixed real/complex AD).
data SomeRawNodeAny where
  SomeRawNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode VoidS i b) -> SomeRawNodeAny

-- | Existential closed tangent/cotangent tensor binding indexed by shape @i@.
data RawNodeDyn a where
  RawNodeDyn :: !(SIx i) -> !(RawNode VoidS i a) -> RawNodeDyn a

-- | Reify an 'IxSet' dictionary from any runtime 'SIx' singleton.
withIxSet :: SIx i -> ((IxSet i) => r) -> r
withIxSet SIxUnit k = k
withIxSet (SIxFin _) k = k
withIxSet (SIxDyn _) k = k
withIxSet (SIxProd a b) k = withIxSet a (withIxSet b k)
withIxSet (SIxSum a b) k = withIxSet a (withIxSet b k)
withIxSet (SIxTagged _ a) k = withIxSet a k

-- | Check whether a 'TensorScalar' is floating-point ('Float' or 'Double').
isFloatScalar :: forall a. (TensorScalar a) => Bool
isFloatScalar =
  case eqT @a @Double of
    Just Refl -> True
    Nothing -> case eqT @a @Float of
      Just Refl -> True
      Nothing -> False

-- | Recover @(Floating a, Ord a, Show a)@ dictionary for 'Float'/'Double' scalars.
withFloatScalar ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Floating a, Ord a, Show a) => r) ->
  r
withFloatScalar fallback k =
  case eqT @a @Double of
    Just Refl -> k
    Nothing -> case eqT @a @Float of
      Just Refl -> k
      Nothing -> fallback

-- | Check whether a 'TensorScalar' is differentiable ('Float', 'Double',
-- 'Complex Float', or 'Complex Double').
isDiffScalar :: forall a. (TensorScalar a) => Bool
isDiffScalar = withDiffScalar @a False True

-- | Recover @(Floating a, Show a)@ for real and complex floating-point scalars.
withDiffScalar ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Floating a, Show a) => r) ->
  r
withDiffScalar fallback k =
  case (eqT @a @Double, eqT @a @Float, eqT @a @(Complex Double), eqT @a @(Complex Float)) of
    (Just Refl, _, _, _) -> k
    (_, Just Refl, _, _) -> k
    (_, _, Just Refl, _) -> k
    (_, _, _, Just Refl) -> k
    _ -> fallback

-- | Complex conjugate of a 'RawExpr n a' (identity for real scalars).
conjRawExpr :: forall n a. (TensorScalar a) => RawExpr n a -> RawExpr n a
conjRawExpr e =
  case (eqT @a @(Complex Double), eqT @a @(Complex Float)) of
    (Just Refl, _) -> mkUnOp UConj e
    (_, Just Refl) -> mkUnOp UConj e
    _ -> e

-- | Elementwise complex conjugate of a 'RawNode n i a' (zero-cost identity for real scalars).
conjRawNode :: forall n i a. (TensorScalar a) => RawNode n i a -> RawNode n i a
conjRawNode n =
  case (eqT @a @(Complex Double), eqT @a @(Complex Float)) of
    (Just Refl, _) ->
      let sh = rawNodeShape n
          v = max 0 (1 + maxVarInNode n)
       in unsafeBinderAtId v $ \b ->
            mkFor sh b (mkUnOp UConj (mkIndex (sinkNode n) (RIxVar (nameOf b) sh)))
    (_, Just Refl) ->
      let sh = rawNodeShape n
          v = max 0 (1 + maxVarInNode n)
       in unsafeBinderAtId v $ \b ->
            mkFor sh b (mkUnOp UConj (mkIndex (sinkNode n) (RIxVar (nameOf b) sh)))
    _ -> n

zeroRawExpr :: forall n a. (TensorScalar a) => RawExpr n a
zeroRawExpr =
  withDiffScalar @a
    ( case (eqT @a @Bool, eqT @a @Int64, eqT @a @Int32, eqT @a @Word32, eqT @a @Word64) of
        (Just Refl, _, _, _, _) -> mkLit False
        (_, Just Refl, _, _, _) -> mkLit 0
        (_, _, Just Refl, _, _) -> mkLit 0
        (_, _, _, Just Refl, _) -> mkLit 0
        (_, _, _, _, Just Refl) -> mkLit 0
        _ ->
          mkScalarPrim
            (Custom.mkScalarPrim ("scalar_zero:" <> scalarName (Proxy @a)) (\HENil -> scalarZeroE (Proxy @a)))
            HANil
    )
    (mkLit 0)

oneRawExpr :: forall n a. (TensorScalar a) => RawExpr n a
oneRawExpr =
  withDiffScalar @a
    ( case (eqT @a @Bool, eqT @a @Int64, eqT @a @Int32, eqT @a @Word32, eqT @a @Word64) of
        (Just Refl, _, _, _, _) -> mkLit True
        (_, Just Refl, _, _, _) -> mkLit 1
        (_, _, Just Refl, _, _) -> mkLit 1
        (_, _, _, Just Refl, _) -> mkLit 1
        (_, _, _, _, Just Refl) -> mkLit 1
        _ ->
          mkScalarPrim
            (Custom.mkScalarPrim ("scalar_one:" <> scalarName (Proxy @a)) (\HENil -> scalarOneE (Proxy @a)))
            HANil
    )
    (mkLit 1)

isZeroRawExpr :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isZeroRawExpr (ELit _ v) =
  withDiffScalar @a
    ( case (eqT @a @Int64, eqT @a @Int32, eqT @a @Word32, eqT @a @Word64) of
        (Just Refl, _, _, _) -> v == 0
        (_, Just Refl, _, _) -> v == 0
        (_, _, Just Refl, _) -> v == 0
        (_, _, _, Just Refl) -> v == 0
        _ -> False
    )
    (v == 0)
isZeroRawExpr (EScalarPrim _ sp HANil) = Text.isPrefixOf "scalar_zero:" (spName sp)
isZeroRawExpr _ = False

isOneRawExpr :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isOneRawExpr (ELit _ v) =
  withDiffScalar @a False (v == 1)
isOneRawExpr _ = False

isZeroRawNode :: forall n i a. (TensorScalar a) => RawNode n i a -> Bool
isZeroRawNode (NFor _ _ _ body) = isZeroRawExpr body
isZeroRawNode _ = False

addRawExpr :: (TensorScalar a, Num a, Show a) => RawExpr n a -> RawExpr n a -> RawExpr n a
addRawExpr a b
  | isZeroRawExpr a = b
  | isZeroRawExpr b = a
  | otherwise = mkBinOp BAdd a b

subRawExpr :: (TensorScalar a, Num a, Show a) => RawExpr n a -> RawExpr n a -> RawExpr n a
subRawExpr a b
  | isZeroRawExpr b = a
  | otherwise = mkBinOp BSub a b

mulRawExpr :: (TensorScalar a, Num a, Show a) => RawExpr n a -> RawExpr n a -> RawExpr n a
mulRawExpr a b
  | isZeroRawExpr a = mkLit 0
  | isZeroRawExpr b = mkLit 0
  | isOneRawExpr a = b
  | isOneRawExpr b = a
  | otherwise = mkBinOp BMul a b

zeroRawNode :: forall n i a. (TensorScalar a) => SIx i -> RawNode n i a
zeroRawNode sh =
  sinkClosedNode (withFresh emptyScope $ \b _ -> mkFor sh b zeroRawExpr)

addRawNode :: (TensorScalar a, Num a, Show a) => RawNode n i a -> RawNode n i a -> RawNode n i a
addRawNode a b
  | isZeroRawNode a = b
  | isZeroRawNode b = a
  | otherwise =
      let sh = rawNodeShape a
          v = max 0 (1 + max (maxVarInNode a) (maxVarInNode b))
       in unsafeBinderAtId v $ \bv ->
            let ix = RIxVar (nameOf bv) sh
             in mkFor sh bv (mkBinOp BAdd (mkIndex (sinkNode a) ix) (mkIndex (sinkNode b) ix))

-- | Whether reverse-mode AD can accumulate additive cotangents for @a@
-- (floats, complex floats, 'SIMDPair's, and 'CStruct's with differentiable fields).
isCotAdditiveScalar :: forall a. (TensorScalar a) => Bool
isCotAdditiveScalar = scalarIsDiff (Proxy @a)

-- | Polymorphic cotangent addition working on both primitive diff scalars
-- (via 'BAdd') and composite 'CStruct' / 'SIMDPair' values (via 'scalarCotAddE').
addCotRawExpr :: forall n a. (TensorScalar a) => RawExpr n a -> RawExpr n a -> RawExpr n a
addCotRawExpr a b
  | isZeroRawExpr a = b
  | isZeroRawExpr b = a
  | otherwise =
      withDiffScalar @a
        ( mkScalarPrim
            ( Custom.mkScalarPrim
                ("cot_add:" <> scalarName (Proxy @a))
                (\(HECons x (HECons y HENil)) -> scalarCotAddE (Proxy @a) x y)
            )
            (HACons a (HACons b HANil))
        )
        (mkBinOp BAdd a b)

-- | Elementwise cotangent node addition for any cotangent-additive 'TensorScalar'.
addCotRawNode :: forall n i a. (TensorScalar a) => RawNode n i a -> RawNode n i a -> RawNode n i a
addCotRawNode a b
  | isZeroRawNode a = b
  | isZeroRawNode b = a
  | otherwise =
      let sh = rawNodeShape a
          v = max 0 (1 + max (maxVarInNode a) (maxVarInNode b))
       in unsafeBinderAtId v $ \bv ->
            let ix = RIxVar (nameOf bv) sh
             in mkFor sh bv (addCotRawExpr (mkIndex (sinkNode a) ix) (mkIndex (sinkNode b) ix))

scaleRawNode :: (TensorScalar a, Num a, Show a) => RawExpr n a -> RawNode n i a -> RawNode n i a
scaleRawNode s a
  | isZeroRawExpr s || isZeroRawNode a = zeroRawNode (rawNodeShape a)
  | isOneRawExpr s = a
  | otherwise =
      let sh = rawNodeShape a
          v = max 0 (1 + max (maxVarInExpr s) (maxVarInNode a))
       in unsafeBinderAtId v $ \bv ->
            mkFor sh bv (mkBinOp BMul (sinkExpr s) (mkIndex (sinkNode a) (RIxVar (nameOf bv) sh)))

maxVarInIx :: RawIx n i -> Int
maxVarInIx ix = snd (execState (goIx ix) (Set.empty, -1))

maxVarInExpr :: RawExpr n a -> Int
maxVarInExpr expr = snd (execState (goExpr expr) (Set.empty, -1))

bumpMV :: Int -> State (Set.Set Digest, Int) ()
bumpMV v = modify' (\(s, m) -> if v > m then (s, v) else (s, m))

goIx :: RawIx n i -> State (Set.Set Digest, Int) ()
goIx = \case
  RIxVar v _ -> bumpMV (nameId v)
  RIxConst {} -> pure ()
  RIxPair a b -> goIx a >> goIx b
  RIxFst a -> goIx a
  RIxSnd a -> goIx a
  RIxInL _ a -> goIx a
  RIxInR _ a -> goIx a
  RIxTag _ a -> goIx a
  RIxUntag a -> goIx a
  RIxApplyIso _ a -> goIx a
  RIxApplyPrism _ a -> goIx a
  RIxFromOrd _ e -> goExpr e

goExpr :: RawExpr n a -> State (Set.Set Digest, Int) ()
goExpr expr = do
  let d = rawExprDigest expr
  seen <- gets (Set.member d . fst)
  if seen
    then pure ()
    else do
      modify' (\(s, m) -> (Set.insert d s, m))
      case expr of
        ELit {} -> pure ()
        EScalarVar _ v _ -> bumpMV (nameId v)
        EOrd _ ix -> goIx ix
        EShapeSize {} -> pure ()
        EUnOp _ _ x -> goExpr x
        ERealPart _ x -> goExpr x
        EImagPart _ x -> goExpr x
        EMkComplex _ re im -> goExpr re >> goExpr im
        EBinOp _ _ x y -> goExpr x >> goExpr y
        ECmp _ _ x y -> goExpr x >> goExpr y
        ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
        EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
        ELet _ b rhs body -> bumpMV (binderId b) >> goExpr rhs >> goExpr body
        ECast _ x -> goExpr x
        EIndex _ _ ix -> goIx ix
        EReduce _ _ _ b body -> bumpMV (binderId b) >> goExpr body
        EScalarPrim _ _ args -> goHExpr args
        EAnnotate _ _ x -> goExpr x
        EReadSTRef _ rid -> bumpMV (nameId rid)
        EReadMTab _ tid _ ix -> bumpMV (nameId tid) >> goIx ix
        ERunSTScalar _ (STProgram stms (RawExprS r)) -> mapM_ goST stms >> goExpr r
        EGuardedAffine _ _ ix dv body -> bumpMV (binderId dv) >> goIx ix >> goExpr body
  where
    goHExpr :: HExprArgs m ts -> State (Set.Set Digest, Int) ()
    goHExpr HANil = pure ()
    goHExpr (HACons e rest) = goExpr e >> goHExpr rest

goSliceMV :: STMTabSlice m b -> State (Set.Set Digest, Int) ()
goSliceMV s =
  bumpMV (nameId (smsTabId s))
    >> goExpr (smsRowOff s)
    >> goExpr (smsColOff s)
    >> goExpr (smsRows s)
    >> goExpr (smsCols s)
    >> goExpr (smsRowStride s)

goST :: STStmt m -> State (Set.Set Digest, Int) ()
goST = \case
  STNewRef r e -> bumpMV (nameId r) >> goExpr e
  STWriteRef r e -> bumpMV (nameId r) >> goExpr e
  STNewMTab t _ _ -> bumpMV (nameId t)
  STWriteMTab t _ ix e -> bumpMV (nameId t) >> goIx ix >> goExpr e
  STAtomicAddMTab t _ ix e -> bumpMV (nameId t) >> goIx ix >> goExpr e
  STFor _ b body -> bumpMV (binderId b) >> mapM_ goST body
  STWhile c body -> goExpr c >> mapM_ goST body
  STWhen c body -> goExpr c >> mapM_ goST body
  STParFor _ b body -> bumpMV (binderId b) >> mapM_ goST body
  STReduce _ _ b body rid -> bumpMV (binderId b) >> bumpMV (nameId rid) >> goExpr body
  STContractUpdate _ _ sA sB sC _ -> goSliceMV sA >> goSliceMV sB >> goSliceMV sC

goAcc :: AccumStmt m i a -> State (Set.Set Digest, Int) ()
goAcc = \case
  AccumWrite ix e -> goIx ix >> goExpr e
  AccumParFor _ b body -> bumpMV (binderId b) >> mapM_ goAcc body
  AccumWhen c body -> goExpr c >> mapM_ goAcc body

maxVarInNode :: RawNode n i a -> Int
maxVarInNode node = snd (execState (goN node) (Set.empty, -1))
  where
    goN :: forall m k b. RawNode m k b -> State (Set.Set Digest, Int) ()
    goN = \case
      NInput {} -> pure ()
      NFor _ _ b body -> bumpMV (binderId b) >> goExpr body
      NReindex {} -> pure ()
      NScatter _ _ _ _ b ix e -> bumpMV (binderId b) >> goIx ix >> goExpr e
      NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
      NRunST _ _ (STProgram stms _) -> mapM_ goST stms
      NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ goST stms
      NScan _ _ initE _ bC bX stepE -> bumpMV (binderId bC) >> bumpMV (binderId bX) >> goExpr initE >> goExpr stepE
      NAssocScan {} -> pure ()
      NContract {} -> pure ()
      NKernelPrim {} -> pure ()
      NIterate {} -> pure ()
      NAnnotate _ attrs inner -> do
        goN inner
        case lookupPrimAttr affineScanAttrKey attrs of
          Just (AffineScanAttr _ asN bsN) -> goN asN >> goN bsN
          Nothing -> pure ()
        case lookupPrimAttr customNodeADKey attrs of
          Just (CustomNodeADAttr call _) ->
            mapM_ (\(SomeRawNodeAny _ n) -> goN n) (cnacInputs call)
          Nothing -> pure ()

rawExprToExpr :: RawExpr VoidS a -> Expr a
rawExprToExpr = liftRawExpr

rawNodeToTab :: (TensorScalar a) => RawNode VoidS i a -> Tab i (Expr a)
rawNodeToTab = fromNode . liftRawNode

tabToRawNode :: (TensorScalar a, Distinct n) => Scope n -> Tab i (Expr a) -> RawNode n i a
tabToRawNode sc tab = unTNode (materialize tab) sc

summaryFreeVarsBelow :: Int -> ExprSummary -> Bool
summaryFreeVarsBelow hi summ =
  let okSet s = IS.null s || IS.findMax s < hi
   in okSet (esFreeIx summ)
        && okSet (esFreeSc summ)
        && okSet (esReadRefs summ)
        && okSet (esReadMTabs summ)

allFreeVarsBelow :: Int -> RawExpr m a -> Bool
allFreeVarsBelow hi = summaryFreeVarsBelow hi . analyzeExprSummary emptyDimEnv

-- | Lift a scoped 'RawExpr n a' valid in @sc0 :: Scope n@ into a surface HOAS
-- 'Expr a' for evaluation in any extending scope (trapping immediately if an
-- open expression ever escapes its enclosing scope).
rawExprInScope :: Scope n -> RawExpr n a -> Expr a
rawExprInScope sc0 e =
  mkExprOpen $ \sc ->
    if scopeNext sc >= scopeNext sc0 || allFreeVarsBelow (scopeNext sc) e
      then unsafeCoerce e
      else
        error $
          "Janus.Tensor.AD.Types.rawExprInScope: open RawExpr (scopeNext="
            <> show (scopeNext sc0)
            <> ") escaped its enclosing scope (current scopeNext="
            <> show (scopeNext sc)
            <> ")"

-- | Lift a scoped 'RawIx n i' valid in @sc0 :: Scope n@ into a surface HOAS
-- 'IxExpr i'.
rawIxInScope :: Scope n -> RawIx n i -> IxExpr i
rawIxInScope sc0 ix =
  IxExprOpen (rawIxShape ix) $ \sc ->
    if scopeNext sc >= scopeNext sc0 || summaryFreeVarsBelow (scopeNext sc) (analyzeIxSummary emptyDimEnv ix)
      then unsafeCoerce ix
      else
        error $
          "Janus.Tensor.AD.Types.rawIxInScope: open RawIx (scopeNext="
            <> show (scopeNext sc0)
            <> ") escaped its enclosing scope (current scopeNext="
            <> show (scopeNext sc)
            <> ")"

-- | Lift a scoped 'RawNode n i a' valid in @sc0 :: Scope n@ into a surface
-- 'Tab i (Expr a)'.
rawNodeInScope :: (TensorScalar a) => Scope n -> RawNode n i a -> Tab i (Expr a)
rawNodeInScope sc0 n =
  fromNode $ TNode $ \sc ->
    if scopeNext sc >= scopeNext sc0 || summaryFreeVarsBelow (scopeNext sc) (analyzeNodeSummary emptyDimEnv n)
      then unsafeCoerce n
      else
        error $
          "Janus.Tensor.AD.Types.rawNodeInScope: open RawNode (scopeNext="
            <> show (scopeNext sc0)
            <> ") escaped its enclosing scope (current scopeNext="
            <> show (scopeNext sc)
            <> ")"

-- | Build a capture-avoiding HOAS function @IxExpr i -> Expr a@ from a scoped
-- index binder @b :: NameBinder IxR n l@ and body @RawExpr l a@.
bindIxExprInScope ::
  forall n l i a.
  (TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l ->
  RawExpr l a ->
  IxExpr i ->
  Expr a
bindIxExprInScope sc0 b@(Binder _) body ix =
  mkExprOpen $ \scUse ->
    let rawIx = evalIxExpr scUse ix
     in if scopeNext scUse >= scopeNext sc0
          then case unsafeCoerceBinderScope b of
            b'@(Binder _) -> substSingleIx scUse b' rawIx body
          else
            extendScopeTo sc0 (scopeNext scUse) $ \scBig ->
              let resBig = case unsafeCoerceBinderScope b of
                    b'@(Binder _) -> substSingleIx scBig b' (unsafeCoerce rawIx) body
               in if allFreeVarsBelow (scopeNext scUse) resBig
                    then unsafeCoerce resBig
                    else
                      error $
                        "Janus.Tensor.AD.Types.bindIxExprInScope: open body (scopeNext="
                          <> show (scopeNext sc0)
                          <> ") escaped its enclosing scope (current scopeNext="
                          <> show (scopeNext scUse)
                          <> ")"

-- | Build a capture-avoiding HOAS function @IxExpr i -> IxExpr j -> Expr a@
-- from two nested scoped index binders.
bindIx2ExprInScope ::
  forall n l1 l2 i j a.
  (TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l1 ->
  NameBinder IxR l1 l2 ->
  RawExpr l2 a ->
  IxExpr i ->
  IxExpr j ->
  Expr a
bindIx2ExprInScope sc0 b1@(Binder _) b2@(Binder _) body ix1 ix2 =
  mkExprOpen $ \scUse ->
    let r1 = evalIxExpr scUse ix1
        r2 = evalIxExpr scUse ix2
     in if scopeNext scUse >= scopeNext sc0
          then case unsafeCoerceBinderScope b1 of
            b1'@(Binder _) ->
              let s1 = extendSubSubstIx b1' r1 idSub
                  s2 = extendSubSubstIx b2 r2 s1
               in substExpr scUse s2 body
          else
            extendScopeTo sc0 (scopeNext scUse) $ \scBig ->
              let resBig = case unsafeCoerceBinderScope b1 of
                    b1'@(Binder _) ->
                      let s1 = extendSubSubstIx b1' (unsafeCoerce r1) idSub
                          s2 = extendSubSubstIx b2 (unsafeCoerce r2) s1
                       in substExpr scBig s2 body
               in if allFreeVarsBelow (scopeNext scUse) resBig
                    then unsafeCoerce resBig
                    else
                      error $
                        "Janus.Tensor.AD.Types.bindIx2ExprInScope: open body (scopeNext="
                          <> show (scopeNext sc0)
                          <> ") escaped its enclosing scope (current scopeNext="
                          <> show (scopeNext scUse)
                          <> ")"

-- | Enter an already-opened 'STProgram' \/ 'STMultiCall' scope @l@ extending @n@,
-- advancing the monotonic counter past @hi@ so subsequent 'withRefreshedList' \/
-- 'withFresh' allocations never collide with existing local 'RefR'\/'MTabR' IDs.
enterSTScope ::
  forall n l r.
  (Distinct n, DExt n l) =>
  Scope n ->
  Int ->
  ((Distinct l) => Scope l -> r) ->
  r
enterSTScope sc hi k =
  withDistinctExt (Ext :: ExtEvidence n l) $
    k (unsafeAdvanceScope (unsafeCoerce sc) hi)

-- | Collect all deduplicated local 'RefR' and 'MTabR' declarations inside a
-- 'TensorST' statement block in declaration order.
collectLocalSTNames :: [STStmt l] -> ([Name RefR l], [Name MTabR l])
collectLocalSTNames stms0 =
  let (rs, ms) = go ([], []) stms0
   in (dedup (reverse rs), dedup (reverse ms))
  where
    go :: ([Name RefR m], [Name MTabR m]) -> [STStmt m] -> ([Name RefR m], [Name MTabR m])
    go acc [] = acc
    go (rs, ms) (st : rest) =
      let acc' = case st of
            STNewRef r _ -> (r : rs, ms)
            STNewMTab t _ _ -> (rs, t : ms)
            STFor _ _ b ->
              let (rs', ms') = go ([], []) b
               in (map unsafeCoerce rs' <> rs, map unsafeCoerce ms' <> ms)
            STParFor _ _ b ->
              let (rs', ms') = go ([], []) b
               in (map unsafeCoerce rs' <> rs, map unsafeCoerce ms' <> ms)
            STWhile _ b ->
              let (rs', ms') = go ([], []) b
               in (rs' <> rs, ms' <> ms)
            STWhen _ b ->
              let (rs', ms') = go ([], []) b
               in (rs' <> rs, ms' <> ms)
            _ -> (rs, ms)
       in go acc' rest
    dedup :: [Name r m] -> [Name r m]
    dedup = reverse . snd . foldl' step (Set.empty, [])
    step (seen, acc) v
      | Set.member (nameId v) seen = (seen, acc)
      | otherwise = (Set.insert (nameId v) seen, v : acc)
