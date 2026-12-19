{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Independent, unoptimized denotational reference evaluator for @Janus.Tensor@
-- IR ('RawNode', 'RawExpr', 'RawIx', 'STStmt', 'AccumStmt').
--
-- Performs ZERO fusion, ZERO CSE, ZERO code lifting, ZERO clustering, and ZERO
-- scratchpad slot reuse. Strictly short-circuits 'EIf', 'EGuardedAffine',
-- 'STWhen', 'STWhile', and 'AccumWhen', and explicitly traps on division by
-- zero, invalid math domains (@log(<=0)@, @sqrt(<0)@), and out-of-bounds
-- memory accesses so unsafe speculation or hoisting fails immediately.
module Test.Janus.Tensor.OptProps.RefEval
  ( RefTrap (..),
    SomeRefVal (..),
    SomeRefVec (..),
    evalRefNode,
    evalRefMulti,
    evalRefExpr,
    evalRefExprWithHoisted,
    approxDouble,
    approxDoubleWithNaN,
    approxVecD,
    approxHostVec,
    approxSomeHostOutput,
    vecFromHostOutput,
  )
where

import Control.Monad (foldM, when)
import Control.Monad.State.Strict (StateT, evalStateT, get, gets, lift, modify', put)
import Data.Complex (Complex (..), conjugate, magnitude)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT, typeRep)
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word64)
import Janus.Tensor.Algebra
  ( SomeSemiring (..),
    TensorScalar (..),
    TensorSemiring (..),
  )
import Janus.Tensor.Custom (HExprs (..), OutIdx (..), ScalarPrimSpec (..))
import Janus.Tensor.Foil (S (VoidS), binderId, nameId)
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STSliceOp (..),
    STStmt (..),
    STTriMask (..),
    STUpdateMode (..),
    ScalarBinOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    leviCivitaDimAttrKey,
    nodeIsClosed,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Types (lookupPrimAttr)
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxKind (IxSum),
    IxMorph (..),
    SIx (..),
    evalAffineForwardOrd,
    evalIsoOrd,
    evalPrismForwardOrd,
    lookupDim,
    morphSrc,
    sixEvalSize,
    sixFlatDims,
  )
import Janus.Tensor.Lower.CPU
  ( HostInput (..),
    HostInputMap,
    HoistedLet (..),
    HoistedReduce (..),
    SomeHostOutput,
    resolveBinOpE,
    resolveCastE,
    resolveCmpOpE,
    resolveUnOpE,
    unwrapHostOutput,
  )

--------------------------------------------------------------------------------
-- 1. Trap & Dynamic Value Types
--------------------------------------------------------------------------------

data RefTrap
  = TrapDivByZero !String
  | TrapDomain !String
  | TrapOOB !String !Int !Int
  | TrapUnboundVar !String !Int
  | TrapTypeMismatch !String
  | TrapMissingInput !Text.Text
  | TrapStepLimit !String
  | TrapUnsupported !String
  deriving (Eq, Show)

data SomeRefVal where
  SomeRefVal :: (TensorScalar a) => !a -> SomeRefVal

data SomeRefVec where
  SomeRefVec :: (TensorScalar a) => !(VS.Vector a) -> SomeRefVec

data RefEnv = RefEnv
  { reDimEnv :: !DimEnv,
    reInputs :: !HostInputMap,
    reIxVars :: !(IM.IntMap Int),
    reScVars :: !(IM.IntMap SomeRefVal)
  }

data RefState = RefState
  { rsNodeMemo :: !(Map.Map Digest SomeRefVec),
    rsSTRefs :: !(IM.IntMap SomeRefVal),
    rsSTMTabs :: !(IM.IntMap SomeRefVec)
  }

type RefM = StateT RefState (Either RefTrap)

emptyRefState :: RefState
emptyRefState = RefState Map.empty IM.empty IM.empty

--------------------------------------------------------------------------------
-- 2. Public Entry Points
--------------------------------------------------------------------------------

evalRefNode ::
  forall n i a.
  (TensorScalar a) =>
  DimEnv ->
  HostInputMap ->
  RawNode n i a ->
  Either RefTrap (VS.Vector a)
evalRefNode dEnv hIn node =
  evalStateT (evalNodeM (RefEnv dEnv hIn IM.empty IM.empty) node) emptyRefState

evalRefMulti ::
  DimEnv ->
  HostInputMap ->
  [SomeRawNode] ->
  Either RefTrap [SomeRefVec]
evalRefMulti dEnv hIn nodes =
  evalStateT
    (mapM (\(SomeRawNode n) -> SomeRefVec <$> evalNodeM (RefEnv dEnv hIn IM.empty IM.empty) n) nodes)
    emptyRefState

evalRefExpr ::
  forall n a.
  (TensorScalar a) =>
  DimEnv ->
  HostInputMap ->
  IM.IntMap Int ->
  IM.IntMap SomeRefVal ->
  RawExpr n a ->
  Either RefTrap a
evalRefExpr dEnv hIn ixVars scVars expr =
  evalStateT (evalExprM (RefEnv dEnv hIn ixVars scVars) expr) emptyRefState

-- | Evaluate a rewritten expression after first evaluating hoisted reductions
-- and hoisted scalar lets in topological order, binding them into @reScVars@.
evalRefExprWithHoisted ::
  forall n a.
  (TensorScalar a) =>
  DimEnv ->
  HostInputMap ->
  IM.IntMap Int ->
  IM.IntMap SomeRefVal ->
  [HoistedReduce] ->
  [HoistedLet] ->
  RawExpr n a ->
  Either RefTrap a
evalRefExprWithHoisted dEnv hIn ixVars scVars0 hReds hLets expr =
  evalStateT go emptyRefState
  where
    go :: RefM a
    go = do
      sc1 <- foldM evalHRed scVars0 hReds
      sc2 <- foldM evalHLet sc1 hLets
      evalExprM (RefEnv dEnv hIn ixVars sc2) expr

    evalHLet :: IM.IntMap SomeRefVal -> HoistedLet -> RefM (IM.IntMap SomeRefVal)
    evalHLet sc (HoistedLet vid rhs) = do
      v <- evalExprM (RefEnv dEnv hIn ixVars sc) rhs
      pure (IM.insert vid (SomeRefVal v) sc)

    evalHRed :: IM.IntMap SomeRefVal -> HoistedReduce -> RefM (IM.IntMap SomeRefVal)
    evalHRed sc (HoistedReduce vid (mon :: MonoidSpec b) rSh rVar body hInnerLets guards) = do
      scInner <- foldM evalHLet sc hInnerLets
      let envG = RefEnv dEnv hIn ixVars scInner
      guardOk <- and <$> mapM (evalExprM envG) guards
      val <-
        if guardOk
          then evalReduceM envG mon rSh rVar body
          else pure (runIdentity (scalarZeroE (Proxy @b)))
      pure (IM.insert vid (SomeRefVal val) sc)

--------------------------------------------------------------------------------
-- 3. Index Evaluation
--------------------------------------------------------------------------------

evalIxM :: forall n k. RefEnv -> RawIx n k -> RefM Int
evalIxM env = \case
  RIxVar v _ ->
    case IM.lookup (nameId v) (reIxVars env) of
      Just o -> pure o
      Nothing -> lift (Left (TrapUnboundVar "RIxVar" (nameId v)))
  RIxConst c _ -> pure c
  RIxPair a b -> do
    oa <- evalIxM env a
    ob <- evalIxM env b
    let sb = sixEvalSize (reDimEnv env) (rawIxShape b)
    pure (oa * sb + ob)
  RIxFst p -> do
    op <- evalIxM env p
    case rawIxShape p of
      SIxProd _ sb ->
        let nB = sixEvalSize (reDimEnv env) sb
         in if nB <= 0
              then lift (Left (TrapDivByZero "RIxFst zero inner dim"))
              else pure (op `div` nB)
  RIxSnd p -> do
    op <- evalIxM env p
    case rawIxShape p of
      SIxProd _ sb ->
        let nB = sixEvalSize (reDimEnv env) sb
         in if nB <= 0
              then lift (Left (TrapDivByZero "RIxSnd zero inner dim"))
              else pure (op `mod` nB)
  RIxInL _ a -> evalIxM env a
  RIxInR sa b -> do
    ob <- evalIxM env b
    pure (sixEvalSize (reDimEnv env) sa + ob)
  RIxTag _ a -> evalIxM env a
  RIxUntag a -> evalIxM env a
  RIxApplyIso iso a -> do
    oa <- evalIxM env a
    pure (evalIsoOrd (reDimEnv env) iso oa)
  RIxApplyPrism pr a -> do
    oa <- evalIxM env a
    pure (evalPrismForwardOrd (reDimEnv env) pr oa)
  RIxFromOrd _ e -> do
    v <- evalExprM env e
    pure (fromIntegral v)

--------------------------------------------------------------------------------
-- 4. Trap Checks & Scalar Expression Evaluation
--------------------------------------------------------------------------------

checkUnOpTrap :: forall a. (TensorScalar a) => ScalarUnOp a -> a -> Either RefTrap ()
checkUnOpTrap op x = case op of
  URecip
    | Just Refl <- eqT @a @Double, x == 0 -> Left (TrapDivByZero "URecip Double 0")
    | Just Refl <- eqT @a @Float, x == 0 -> Left (TrapDivByZero "URecip Float 0")
    | Just Refl <- eqT @a @(Complex Double), magnitude x == 0 -> Left (TrapDivByZero "URecip Complex Double 0")
    | Just Refl <- eqT @a @(Complex Float), magnitude x == 0 -> Left (TrapDivByZero "URecip Complex Float 0")
  ULog
    | Just Refl <- eqT @a @Double, x <= 0 -> Left (TrapDomain ("ULog Double " <> show x))
    | Just Refl <- eqT @a @Float, x <= 0 -> Left (TrapDomain ("ULog Float " <> show x))
  ULog1p
    | Just Refl <- eqT @a @Double, x <= -1 -> Left (TrapDomain ("ULog1p Double " <> show x))
    | Just Refl <- eqT @a @Float, x <= -1 -> Left (TrapDomain ("ULog1p Float " <> show x))
  USqrt
    | Just Refl <- eqT @a @Double, x < 0 -> Left (TrapDomain ("USqrt Double " <> show x))
    | Just Refl <- eqT @a @Float, x < 0 -> Left (TrapDomain ("USqrt Float " <> show x))
  URsqrt
    | Just Refl <- eqT @a @Double, x <= 0 -> Left (TrapDomain ("URsqrt Double " <> show x))
    | Just Refl <- eqT @a @Float, x <= 0 -> Left (TrapDomain ("URsqrt Float " <> show x))
  UAsin
    | Just Refl <- eqT @a @Double, abs x > 1 -> Left (TrapDomain ("UAsin Double " <> show x))
    | Just Refl <- eqT @a @Float, abs x > 1 -> Left (TrapDomain ("UAsin Float " <> show x))
  UAcos
    | Just Refl <- eqT @a @Double, abs x > 1 -> Left (TrapDomain ("UAcos Double " <> show x))
    | Just Refl <- eqT @a @Float, abs x > 1 -> Left (TrapDomain ("UAcos Float " <> show x))
  UAcosh
    | Just Refl <- eqT @a @Double, x < 1 -> Left (TrapDomain ("UAcosh Double " <> show x))
    | Just Refl <- eqT @a @Float, x < 1 -> Left (TrapDomain ("UAcosh Float " <> show x))
  UAtanh
    | Just Refl <- eqT @a @Double, abs x >= 1 -> Left (TrapDomain ("UAtanh Double " <> show x))
    | Just Refl <- eqT @a @Float, abs x >= 1 -> Left (TrapDomain ("UAtanh Float " <> show x))
  UErfInv
    | Just Refl <- eqT @a @Double, abs x >= 1 -> Left (TrapDomain ("UErfInv Double " <> show x))
    | Just Refl <- eqT @a @Float, abs x >= 1 -> Left (TrapDomain ("UErfInv Float " <> show x))
  ULGamma
    | Just Refl <- eqT @a @Double, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("ULGamma Double pole " <> show x))
    | Just Refl <- eqT @a @Float, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("ULGamma Float pole " <> show x))
  UDigamma
    | Just Refl <- eqT @a @Double, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("UDigamma Double pole " <> show x))
    | Just Refl <- eqT @a @Float, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("UDigamma Float pole " <> show x))
  UTrigamma
    | Just Refl <- eqT @a @Double, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("UTrigamma Double pole " <> show x))
    | Just Refl <- eqT @a @Float, x <= 0 && fromIntegral (round x :: Int64) == x -> Left (TrapDomain ("UTrigamma Float pole " <> show x))
  _ -> Right ()

checkBinOpTrap :: forall a. (TensorScalar a) => ScalarBinOp a -> a -> a -> Either RefTrap ()
checkBinOpTrap op x y = case op of
  BPow
    | Just Refl <- eqT @a @Double,
      (x < 0 && fromIntegral (round y :: Int64) /= y) || (x == 0 && y < 0) ->
        Left (TrapDomain ("BPow Double " <> show (x, y)))
    | Just Refl <- eqT @a @Float,
      (x < 0 && fromIntegral (round y :: Int64) /= y) || (x == 0 && y < 0) ->
        Left (TrapDomain ("BPow Float " <> show (x, y)))
  BDiv
    | Just Refl <- eqT @a @Double, y == 0 -> Left (TrapDivByZero "BDiv Double 0")
    | Just Refl <- eqT @a @Float, y == 0 -> Left (TrapDivByZero "BDiv Float 0")
    | Just Refl <- eqT @a @(Complex Double), magnitude y == 0 -> Left (TrapDivByZero "BDiv Complex Double 0")
    | Just Refl <- eqT @a @(Complex Float), magnitude y == 0 -> Left (TrapDivByZero "BDiv Complex Float 0")
  BQuot
    | Just Refl <- eqT @a @Int64, y == 0 -> Left (TrapDivByZero "BQuot Int64 0")
    | Just Refl <- eqT @a @Int32, y == 0 -> Left (TrapDivByZero "BQuot Int32 0")
    | Just Refl <- eqT @a @Word64, y == 0 -> Left (TrapDivByZero "BQuot Word64 0")
    | Just Refl <- eqT @a @Word32, y == 0 -> Left (TrapDivByZero "BQuot Word32 0")
  BRem
    | Just Refl <- eqT @a @Int64, y == 0 -> Left (TrapDivByZero "BRem Int64 0")
    | Just Refl <- eqT @a @Int32, y == 0 -> Left (TrapDivByZero "BRem Int32 0")
    | Just Refl <- eqT @a @Word64, y == 0 -> Left (TrapDivByZero "BRem Word64 0")
    | Just Refl <- eqT @a @Word32, y == 0 -> Left (TrapDivByZero "BRem Word32 0")
  BFMod
    | Just Refl <- eqT @a @Double, y == 0 -> Left (TrapDivByZero "BFMod Double 0")
    | Just Refl <- eqT @a @Float, y == 0 -> Left (TrapDivByZero "BFMod Float 0")
  _ -> Right ()

evalExprM :: forall n a. (TensorScalar a) => RefEnv -> RawExpr n a -> RefM a
evalExprM env = \case
  ELit _ v -> pure v
  EScalarVar _ v _ ->
    let vid = nameId v
     in case IM.lookup vid (reScVars env) of
          Just (SomeRefVal (val :: b)) ->
            case eqT @a @b of
              Just Refl -> pure val
              Nothing -> lift (Left (TrapTypeMismatch ("EScalarVar " <> show vid)))
          Nothing -> lift (Left (TrapUnboundVar "EScalarVar" vid))
  EOrd _ ix -> fromIntegral <$> evalIxM env ix
  EShapeSize _ s -> pure (fromIntegral (sixEvalSize (reDimEnv env) s))
  EUnOp _ op x -> do
    vx <- evalExprM env x
    lift (checkUnOpTrap op vx)
    pure (runIdentity (resolveUnOpE @Identity op (Identity vx)))
  EBinOp _ op x y -> do
    vx <- evalExprM env x
    vy <- evalExprM env y
    lift (checkBinOpTrap op vx vy)
    pure (runIdentity (resolveBinOpE @Identity op (Identity vx) (Identity vy)))
  ECmp _ op x y -> do
    vx <- evalExprM env x
    vy <- evalExprM env y
    pure (runIdentity (resolveCmpOpE @Identity op (Identity vx) (Identity vy)))
  ESelect _ c t f -> do
    vc <- evalExprM env c
    -- Short-circuit only when either branch reads memory/runs control;
    -- otherwise evaluate both (matching backend select semantics).
    if exprHasMemOrCtrl t || exprHasMemOrCtrl f
      then if vc then evalExprM env t else evalExprM env f
      else do
        vt <- evalExprM env t
        vf <- evalExprM env f
        pure (if vc then vt else vf)
  EIf _ c t f -> do
    vc <- evalExprM env c
    if vc then evalExprM env t else evalExprM env f
  ELet _ b rhs body -> do
    vr <- evalExprM env rhs
    let env' = env {reScVars = IM.insert (binderId b) (SomeRefVal vr) (reScVars env)}
    evalExprM env' body
  ECast _ x -> do
    vx <- evalExprM env x
    pure (runIdentity (resolveCastE @Identity (Identity vx)))
  ERealPart _ x -> do
    (r :+ _) <- evalExprM env x
    pure r
  EImagPart _ x -> do
    (_ :+ im) <- evalExprM env x
    pure im
  EMkComplex _ r im -> (:+) <$> evalExprM env r <*> evalExprM env im
  EIndex _ node ix -> do
    vec <- evalNodeM env node
    o <- evalIxM env ix
    if o < 0 || o >= VS.length vec
      then lift (Left (TrapOOB "EIndex" o (VS.length vec)))
      else pure (vec VS.! o)
  EReduce _ mon sh b body ->
    evalReduceM env mon sh (binderId b) body
  EScalarPrim _ (ScalarPrimSpec {spLower = lowerFn}) args -> do
    hVals <- evalHArgs env args
    pure (runIdentity (lowerFn hVals))
    where
      evalHArgs :: forall s ts. RefEnv -> HExprArgs s ts -> RefM (HExprs Identity ts)
      evalHArgs _ HANil = pure HENil
      evalHArgs eEnv (HACons ex rest) = do
        v <- evalExprM eEnv ex
        r <- evalHArgs eEnv rest
        pure (HECons (Identity v) r)
  EAnnotate _ _ x -> evalExprM env x
  EReadSTRef _ r -> do
    let rid = nameId r
    refs <- gets rsSTRefs
    case IM.lookup rid refs of
      Just (SomeRefVal (val :: b)) ->
        case eqT @a @b of
          Just Refl -> pure val
          Nothing -> lift (Left (TrapTypeMismatch ("EReadSTRef " <> show rid)))
      Nothing -> lift (Left (TrapUnboundVar "EReadSTRef" rid))
  EReadMTab _ t _ ix -> do
    let tid = nameId t
    o <- evalIxM env ix
    mtabs <- gets rsSTMTabs
    case IM.lookup tid mtabs of
      Just (SomeRefVec (vec :: VS.Vector b)) ->
        case eqT @a @b of
          Just Refl ->
            if o < 0 || o >= VS.length vec
              then lift (Left (TrapOOB ("EReadMTab " <> show tid) o (VS.length vec)))
              else pure (vec VS.! o)
          Nothing -> lift (Left (TrapTypeMismatch ("EReadMTab " <> show tid)))
      Nothing -> lift (Left (TrapUnboundVar "EReadMTab" tid))
  ERunSTScalar _ (STProgram stms (RawExprS resE)) -> do
    saved <- get
    -- Isolate local ST refs/mtabs while preserving memoized closed nodes
    modify' (\s -> s {rsSTRefs = IM.empty, rsSTMTabs = IM.empty})
    mapM_ (evalSTStmtM env) stms
    res <- evalExprM env resE
    curMemo <- gets rsNodeMemo
    put (saved {rsNodeMemo = curMemo})
    pure res
  EGuardedAffine _ aff ix dstB body -> do
    o <- evalIxM env ix
    case evalAffineForwardOrd (reDimEnv env) aff o of
      (False, _) -> pure (runIdentity (scalarZeroE (Proxy @a)))
      (True, dstO) ->
        let env' = env {reIxVars = IM.insert (binderId dstB) dstO (reIxVars env)}
         in evalExprM env' body

exprHasMemOrCtrl :: RawExpr n a -> Bool
exprHasMemOrCtrl = \case
  ELit {} -> False
  EScalarVar {} -> False
  EOrd _ ix -> ixHasMemOrCtrl ix
  EShapeSize {} -> False
  EUnOp _ _ x -> exprHasMemOrCtrl x
  EBinOp _ _ x y -> exprHasMemOrCtrl x || exprHasMemOrCtrl y
  ECmp _ _ x y -> exprHasMemOrCtrl x || exprHasMemOrCtrl y
  ESelect _ c t f -> exprHasMemOrCtrl c || exprHasMemOrCtrl t || exprHasMemOrCtrl f
  EIf _ c t f -> exprHasMemOrCtrl c || exprHasMemOrCtrl t || exprHasMemOrCtrl f
  ELet _ _ r b -> exprHasMemOrCtrl r || exprHasMemOrCtrl b
  ECast _ x -> exprHasMemOrCtrl x
  ERealPart _ x -> exprHasMemOrCtrl x
  EImagPart _ x -> exprHasMemOrCtrl x
  EMkComplex _ r im -> exprHasMemOrCtrl r || exprHasMemOrCtrl im
  EIndex {} -> True
  EReduce {} -> True
  EScalarPrim _ sp args ->
    case lookupPrimAttr leviCivitaDimAttrKey (spAttrs sp) of
      Just _ -> hArgsHasMemOrCtrl args
      Nothing -> True
    where
      hArgsHasMemOrCtrl :: forall s ts. HExprArgs s ts -> Bool
      hArgsHasMemOrCtrl HANil = False
      hArgsHasMemOrCtrl (HACons ex rest) = exprHasMemOrCtrl ex || hArgsHasMemOrCtrl rest
  EAnnotate _ _ x -> exprHasMemOrCtrl x
  EReadSTRef {} -> True
  EReadMTab {} -> True
  ERunSTScalar {} -> True
  EGuardedAffine {} -> True

ixHasMemOrCtrl :: RawIx n k -> Bool
ixHasMemOrCtrl = \case
  RIxPair a b -> ixHasMemOrCtrl a || ixHasMemOrCtrl b
  RIxFst p -> ixHasMemOrCtrl p
  RIxSnd p -> ixHasMemOrCtrl p
  RIxInL _ a -> ixHasMemOrCtrl a
  RIxInR _ b -> ixHasMemOrCtrl b
  RIxTag _ a -> ixHasMemOrCtrl a
  RIxUntag a -> ixHasMemOrCtrl a
  RIxApplyIso _ a -> ixHasMemOrCtrl a
  RIxApplyPrism _ a -> ixHasMemOrCtrl a
  RIxFromOrd _ e -> exprHasMemOrCtrl e
  _ -> False

evalMonoidCombineM :: (TensorScalar a) => RefEnv -> MonoidSpec a -> a -> a -> RefM a
evalMonoidCombineM env (MonoidSpec {msLhsBinder = bL, msRhsBinder = bR, msCombine = combE}) lhs rhs =
  let env' =
        env
          { reScVars =
              IM.insert (binderId bR) (SomeRefVal rhs)
                . IM.insert (binderId bL) (SomeRefVal lhs)
                $ reScVars env
          }
   in evalExprM env' combE

evalReduceM :: (TensorScalar a) => RefEnv -> MonoidSpec a -> SIx r -> Int -> RawExpr n a -> RefM a
evalReduceM env mon sh v body = do
  let n = sixEvalSize (reDimEnv env) sh
  acc0 <- evalExprM env (msEmpty mon)
  foldM
    ( \acc idx -> do
        let env' = env {reIxVars = IM.insert v idx (reIxVars env)}
        el <- evalExprM env' body
        evalMonoidCombineM env mon acc el
    )
    acc0
    [0 .. n - 1]

--------------------------------------------------------------------------------
-- 5. Table Node Evaluation
--------------------------------------------------------------------------------

evalNodeM :: forall n i a. (TensorScalar a) => RefEnv -> RawNode n i a -> RefM (VS.Vector a)
evalNodeM env node = do
  let closed = nodeIsClosed node
      dig = rawNodeDigest node
  if closed
    then do
      mHit <- gets (Map.lookup dig . rsNodeMemo)
      case mHit of
        Just (SomeRefVec (v :: VS.Vector b)) ->
          case eqT @a @b of
            Just Refl -> pure v
            Nothing -> lift (Left (TrapTypeMismatch "node memo digest collision"))
        Nothing -> do
          v <- evalNodeWork env node
          modify' (\s -> s {rsNodeMemo = Map.insert dig (SomeRefVec v) (rsNodeMemo s)})
          pure v
    else evalNodeWork env node

evalNodeWork :: forall n i a. (TensorScalar a) => RefEnv -> RawNode n i a -> RefM (VS.Vector a)
evalNodeWork env = \case
  NInput _ nm sh ->
    case Map.lookup nm (reInputs env) of
      Just (HostInput _ (vec :: VS.Vector b)) ->
        case eqT @a @b of
          Just Refl -> do
            let n = sixEvalSize (reDimEnv env) sh
            if VS.length vec < n
              then lift (Left (TrapOOB ("NInput " <> Text.unpack nm) n (VS.length vec)))
              else pure (VS.take n vec)
          Nothing -> lift (Left (TrapTypeMismatch ("NInput " <> Text.unpack nm)))
      Nothing -> lift (Left (TrapMissingInput nm))
  NFor _ sh b body -> do
    let n = sixEvalSize (reDimEnv env) sh
        v = binderId b
    vals <- mapM (\o -> evalExprM (env {reIxVars = IM.insert v o (reIxVars env)}) body) [0 .. n - 1]
    pure (VS.fromList vals)
  NReindex _ morph inner -> do
    inVec <- evalNodeM env inner
    let dEnv = reDimEnv env
        nOut = sixEvalSize dEnv (morphSrc morph)
        zeroVal = runIdentity (scalarZeroE (Proxy @a))
        readIn o =
          if o < 0 || o >= VS.length inVec
            then lift (Left (TrapOOB "NReindex" o (VS.length inVec)))
            else pure (inVec VS.! o)
    vals <-
      mapM
        ( \o -> case morph of
            MorphIso iso -> readIn (evalIsoOrd dEnv iso o)
            MorphPrism pr -> readIn (evalPrismForwardOrd dEnv pr o)
            MorphAffine aff ->
              case evalAffineForwardOrd dEnv aff o of
                (False, _) -> pure zeroVal
                (True, d) -> readIn d
        )
        [0 .. nOut - 1]
    pure (VS.fromList vals)
  NScatter _ cm si sj b dstIx valE -> do
    let nDst = sixEvalSize (reDimEnv env) si
        nSrc = sixEvalSize (reDimEnv env) sj
        v = binderId b
    e0 <- evalExprM env (msEmpty cm)
    arr0 <- pure (IM.fromList [(k, e0) | k <- [0 .. nDst - 1]])
    arrF <-
      foldM
        ( \arr o -> do
            let env' = env {reIxVars = IM.insert v o (reIxVars env)}
            d <- evalIxM env' dstIx
            if d < 0 || d >= nDst
              then lift (Left (TrapOOB "NScatter" d nDst))
              else do
                val <- evalExprM env' valE
                let cur = arr IM.! d
                nxt <- evalMonoidCombineM env cm cur val
                pure (IM.insert d nxt arr)
        )
        arr0
        [0 .. nSrc - 1]
    pure (VS.generate nDst (arrF IM.!))
  NRunAccum _ cm si (AccumProgram stms) -> do
    let nDst = sixEvalSize (reDimEnv env) si
    e0 <- evalExprM env (msEmpty cm)
    let arr0 = IM.fromList [(k, e0) | k <- [0 .. nDst - 1]]
    arrF <- foldM (evalAccumStmtM env cm nDst) arr0 stms
    pure (VS.generate nDst (arrF IM.!))
  NRunST _ _ (STProgram stms resNm) -> do
    let resId = nameId resNm
    saved <- get
    modify' (\s -> s {rsSTRefs = IM.empty, rsSTMTabs = IM.empty})
    mapM_ (evalSTStmtM env) stms
    mtabs <- gets rsSTMTabs
    res <- case IM.lookup resId mtabs of
      Just (SomeRefVec (v :: VS.Vector b)) ->
        case eqT @a @b of
          Just Refl -> pure v
          Nothing -> lift (Left (TrapTypeMismatch ("NRunST result " <> show resId)))
      Nothing -> lift (Left (TrapUnboundVar "NRunST result" resId))
    curMemo <- gets rsNodeMemo
    put (saved {rsNodeMemo = curMemo})
    pure res
  NRunSTOut _ (STMultiCall _ stms outs) outIdx -> do
    saved <- get
    modify' (\s -> s {rsSTRefs = IM.empty, rsSTMTabs = IM.empty})
    mapM_ (evalSTStmtM env) stms
    mtabs <- gets rsSTMTabs
    let resId = lookupSTOutId outs outIdx
    res <- case IM.lookup resId mtabs of
      Just (SomeRefVec (v :: VS.Vector b)) ->
        case eqT @a @b of
          Just Refl -> pure v
          Nothing -> lift (Left (TrapTypeMismatch ("NRunSTOut result " <> show resId)))
      Nothing -> lift (Left (TrapUnboundVar "NRunSTOut result" resId))
    curMemo <- gets rsNodeMemo
    put (saved {rsNodeMemo = curMemo})
    pure res
  NScan _ sh initE xs bC bX stepE -> do
    let n = sixEvalSize (reDimEnv env) sh
        cv = binderId bC
        xv = binderId bX
    inVec <- evalNodeM env xs
    c0 <- evalExprM env initE
    (_, revVals) <-
      foldM
        ( \(carry, acc) o -> do
            let x = inVec VS.! o
                env' =
                  env
                    { reScVars =
                        IM.insert xv (SomeRefVal x)
                          . IM.insert cv (SomeRefVal carry)
                          $ reScVars env
                    }
            nxt <- evalExprM env' stepE
            pure (nxt, nxt : acc)
        )
        (c0, [])
        [0 .. n - 1]
    pure (VS.fromList (reverse revVals))
  NAssocScan _ mon sh xs -> do
    let n = sixEvalSize (reDimEnv env) sh
    inVec <- evalNodeM env xs
    e0 <- evalExprM env (msEmpty mon)
    (_, revVals) <-
      foldM
        ( \(acc, ys) o -> do
            nxt <- evalMonoidCombineM env mon acc (inVec VS.! o)
            pure (nxt, nxt : ys)
        )
        (e0, [])
        [0 .. n - 1]
    pure (VS.fromList (reverse revVals))
  NContract _ (SomeSemiring (pSr :: Proxy sr)) spec ->
    evalContractM env pSr spec
  NKernelPrim {} ->
    lift (Left (TrapUnsupported "NKernelPrim"))
  NIterate _ stepsSh ctxs stSh diagSh initN stepBody ->
    evalIterateM env stepsSh ctxs stSh diagSh initN stepBody
  NAnnotate _ _ inner -> evalNodeM env inner

lookupSTOutId :: STOutSpecs n outs -> OutIdx outs i a -> Int
lookupSTOutId specs = \case
  OZ -> case specs of STOCons _ rid _ -> nameId rid
  OS idx -> case specs of STOCons _ _ rest -> lookupSTOutId rest idx

--------------------------------------------------------------------------------
-- 6. AccumM, TensorST, NContract, and NIterate Reference Semantics
--------------------------------------------------------------------------------

evalAccumStmtM ::
  (TensorScalar a) =>
  RefEnv ->
  MonoidSpec a ->
  Int ->
  IM.IntMap a ->
  AccumStmt n i a ->
  RefM (IM.IntMap a)
evalAccumStmtM env cm nDst arr = \case
  AccumWrite ix valE -> do
    d <- evalIxM env ix
    if d < 0 || d >= nDst
      then lift (Left (TrapOOB "AccumWrite" d nDst))
      else do
        val <- evalExprM env valE
        nxt <- evalMonoidCombineM env cm (arr IM.! d) val
        pure (IM.insert d nxt arr)
  AccumParFor sh b body -> do
    let n = sixEvalSize (reDimEnv env) sh
        v = binderId b
    foldM
      ( \a o ->
          let env' = env {reIxVars = IM.insert v o (reIxVars env)}
           in foldM (evalAccumStmtM env' cm nDst) a body
      )
      arr
      [0 .. n - 1]
  AccumWhen c body -> do
    vc <- evalExprM env c
    if vc then foldM (evalAccumStmtM env cm nDst) arr body else pure arr

evalSTStmtM :: RefEnv -> STStmt n -> RefM ()
evalSTStmtM env = \case
  STNewRef r e -> do
    v <- evalExprM env e
    modify' (\s -> s {rsSTRefs = IM.insert (nameId r) (SomeRefVal v) (rsSTRefs s)})
  STWriteRef r e -> do
    let rid = nameId r
    v <- evalExprM env e
    refs <- gets rsSTRefs
    if IM.member rid refs
      then modify' (\s -> s {rsSTRefs = IM.insert rid (SomeRefVal v) (rsSTRefs s)})
      else lift (Left (TrapUnboundVar "STWriteRef" rid))
  STNewMTab t _ initN -> do
    vec <- evalNodeM env initN
    modify' (\s -> s {rsSTMTabs = IM.insert (nameId t) (SomeRefVec vec) (rsSTMTabs s)})
  STWriteMTab t _ ix (e :: RawExpr n b) -> do
    let tid = nameId t
    o <- evalIxM env ix
    v <- evalExprM env e
    mtabs <- gets rsSTMTabs
    case IM.lookup tid mtabs of
      Just (SomeRefVec (vec :: VS.Vector c)) ->
        case eqT @b @c of
          Just Refl ->
            if o < 0 || o >= VS.length vec
              then lift (Left (TrapOOB ("STWriteMTab " <> show tid) o (VS.length vec)))
              else
                let vec' = vec VS.// [(o, v)]
                 in modify' (\s -> s {rsSTMTabs = IM.insert tid (SomeRefVec vec') (rsSTMTabs s)})
          Nothing -> lift (Left (TrapTypeMismatch ("STWriteMTab " <> show tid)))
      Nothing -> lift (Left (TrapUnboundVar "STWriteMTab" tid))
  STAtomicAddMTab t _ ix (e :: RawExpr n b) -> do
    let tid = nameId t
    o <- evalIxM env ix
    v <- evalExprM env e
    mtabs <- gets rsSTMTabs
    case IM.lookup tid mtabs of
      Just (SomeRefVec (vec :: VS.Vector c)) ->
        case eqT @b @c of
          Just Refl ->
            if o < 0 || o >= VS.length vec
              then lift (Left (TrapOOB ("STAtomicAddMTab " <> show tid) o (VS.length vec)))
              else do
                let cur = vec VS.! o
                    nxt = addScalarAny cur v
                    vec' = vec VS.// [(o, nxt)]
                modify' (\s -> s {rsSTMTabs = IM.insert tid (SomeRefVec vec') (rsSTMTabs s)})
          Nothing -> lift (Left (TrapTypeMismatch ("STAtomicAddMTab " <> show tid)))
      Nothing -> lift (Left (TrapUnboundVar "STAtomicAddMTab" tid))
  STFor sh b body -> do
    let n = sixEvalSize (reDimEnv env) sh
        v = binderId b
    mapM_ (\o -> mapM_ (evalSTStmtM (env {reIxVars = IM.insert v o (reIxVars env)})) body) [0 .. n - 1]
  STParFor sh b body -> do
    let n = sixEvalSize (reDimEnv env) sh
        v = binderId b
    mapM_ (\o -> mapM_ (evalSTStmtM (env {reIxVars = IM.insert v o (reIxVars env)})) body) [0 .. n - 1]
  STWhile c body -> goWhile (0 :: Int)
    where
      goWhile !iter
        | iter > 100000 = lift (Left (TrapStepLimit "STWhile exceeded 100000 iterations"))
        | otherwise = do
            vc <- evalExprM env c
            when vc $ do
              mapM_ (evalSTStmtM env) body
              goWhile (iter + 1)
  STWhen c body -> do
    vc <- evalExprM env c
    when vc $ mapM_ (evalSTStmtM env) body
  STReduce mon sh b body r -> do
    let rid = nameId r
    res <- evalReduceM env mon sh (binderId b) body
    refs <- gets rsSTRefs
    if IM.member rid refs
      then modify' (\s -> s {rsSTRefs = IM.insert rid (SomeRefVal res) (rsSTRefs s)})
      else lift (Left (TrapUnboundVar "STReduce target ref" rid))
  STContractUpdate (SomeSemiring (pSr :: Proxy sr)) mode sA sB sC tri ->
    evalSTContractUpdateM env pSr mode sA sB sC tri

addScalarAny :: forall a. (TensorScalar a) => a -> a -> a
addScalarAny x y
  | Just Refl <- eqT @a @Double = x + y
  | Just Refl <- eqT @a @Float = x + y
  | Just Refl <- eqT @a @Int64 = x + y
  | Just Refl <- eqT @a @Int32 = x + y
  | Just Refl <- eqT @a @Word64 = x + y
  | Just Refl <- eqT @a @Word32 = x + y
  | Just Refl <- eqT @a @(Complex Double) = x + y
  | Just Refl <- eqT @a @(Complex Float) = x + y
  | otherwise = error ("RefEval.addScalarAny: unsupported scalar " <> show (typeRep (Proxy @a)))

subScalarAny :: forall a. (TensorScalar a) => a -> a -> a
subScalarAny x y
  | Just Refl <- eqT @a @Double = x - y
  | Just Refl <- eqT @a @Float = x - y
  | Just Refl <- eqT @a @Int64 = x - y
  | Just Refl <- eqT @a @Int32 = x - y
  | Just Refl <- eqT @a @Word64 = x - y
  | Just Refl <- eqT @a @Word32 = x - y
  | Just Refl <- eqT @a @(Complex Double) = x - y
  | Just Refl <- eqT @a @(Complex Float) = x - y
  | otherwise = error ("RefEval.subScalarAny: unsupported scalar " <> show (typeRep (Proxy @a)))

applySliceOp :: forall a. (TensorScalar a) => STSliceOp -> a -> a
applySliceOp STOpNoTrans v = v
applySliceOp STOpTrans v = v
applySliceOp STOpConjTrans v
  | Just Refl <- eqT @a @(Complex Double) = conjugate v
  | Just Refl <- eqT @a @(Complex Float) = conjugate v
  | otherwise = v

evalSTContractUpdateM ::
  forall n sr a.
  (TensorSemiring sr a) =>
  RefEnv ->
  Proxy sr ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STTriMask ->
  RefM ()
evalSTContractUpdateM env pSr mode sA sB sC tri = do
  rOffA <- fromIntegral <$> evalExprM env (smsRowOff sA)
  cOffA <- fromIntegral <$> evalExprM env (smsColOff sA)
  mA <- fromIntegral <$> evalExprM env (smsRows sA)
  kA <- fromIntegral <$> evalExprM env (smsCols sA)
  ldA <- fromIntegral <$> evalExprM env (smsRowStride sA)

  rOffB <- fromIntegral <$> evalExprM env (smsRowOff sB)
  cOffB <- fromIntegral <$> evalExprM env (smsColOff sB)
  ldB <- fromIntegral <$> evalExprM env (smsRowStride sB)

  rOffC <- fromIntegral <$> evalExprM env (smsRowOff sC)
  cOffC <- fromIntegral <$> evalExprM env (smsColOff sC)
  nC <- fromIntegral <$> evalExprM env (smsCols sC)
  ldC <- fromIntegral <$> evalExprM env (smsRowStride sC)

  mtabs <- gets rsSTMTabs
  let lookupVec tid lbl = case IM.lookup tid mtabs of
        Just (SomeRefVec (v :: VS.Vector b)) ->
          case eqT @a @b of
            Just Refl -> pure v
            Nothing -> lift (Left (TrapTypeMismatch lbl))
        Nothing -> lift (Left (TrapUnboundVar lbl tid))
  vecA <- lookupVec (nameId (smsTabId sA)) "STContractUpdate A"
  vecB <- lookupVec (nameId (smsTabId sB)) "STContractUpdate B"
  vecC0 <- lookupVec (nameId (smsTabId sC)) "STContractUpdate C"

  let readMat vec rOff cOff ld op r c =
        let (pr, pc) = case op of
              STOpNoTrans -> (rOff + r, cOff + c)
              STOpTrans -> (rOff + c, cOff + r)
              STOpConjTrans -> (rOff + c, cOff + r)
            idx = pr * ld + pc
         in if idx < 0 || idx >= VS.length vec
              then Left (TrapOOB "STContractUpdate read" idx (VS.length vec))
              else Right (applySliceOp op (vec VS.! idx))
      srZero = runIdentity (semiringZero pSr (Proxy @a))
      srAdd x y = runIdentity (semiringAdd pSr (Identity x) (Identity y))
      srMul x y = runIdentity (semiringMul pSr (Identity x) (Identity y))
      triOk r c = case tri of
        STTriNone -> True
        STTriLower -> r >= c
        STTriUpper -> r <= c
      updatesE =
        sequence
          [ do
              acc <-
                foldM
                  ( \s p -> do
                      va <- readMat vecA rOffA cOffA ldA (smsOp sA) r p
                      vb <- readMat vecB rOffB cOffB ldB (smsOp sB) p c
                      pure (srAdd s (srMul va vb))
                  )
                  srZero
                  [0 .. kA - 1]
              let idxC = (rOffC + r) * ldC + (cOffC + c)
              if idxC < 0 || idxC >= VS.length vecC0
                then Left (TrapOOB "STContractUpdate C write" idxC (VS.length vecC0))
                else
                  let oldC = vecC0 VS.! idxC
                      newC = case mode of
                        STAssign -> acc
                        STAddAssign -> addScalarAny oldC acc
                        STSubAssign -> subScalarAny oldC acc
                   in Right (idxC, newC)
            | r <- [0 .. mA - 1],
              c <- [0 .. nC - 1],
              triOk r c
          ]
  updates <- lift updatesE
  let vecC' = vecC0 VS.// updates
  modify' (\s -> s {rsSTMTabs = IM.insert (nameId (smsTabId sC)) (SomeRefVec vecC') (rsSTMTabs s)})

evalContractM ::
  forall n sr i a.
  (TensorSemiring sr a) =>
  RefEnv ->
  Proxy sr ->
  ContractSpec n i a ->
  RefM (VS.Vector a)
evalContractM env pSr spec = do
  let dEnv = reDimEnv env
      dimSize (DimStatic n) = n
      dimSize (DimDyn nm) = lookupDim nm dEnv
      vertSizes = Map.map dimSize (csVertices spec)
      outLs = csOutLabels spec
      outSet = Map.fromList [(l, ()) | l <- outLs]
      allLs = Map.keys vertSizes
      sumLs = [l | l <- allLs, Map.notMember l outSet]
      srZero = runIdentity (semiringZero pSr (Proxy @a))
      srOne = runIdentity (semiringOne pSr (Proxy @a))
      srAdd x y = runIdentity (semiringAdd pSr (Identity x) (Identity y))
      srMul x y = runIdentity (semiringMul pSr (Identity x) (Identity y))
  opDatas <-
    mapM
      ( \(ContractOperand opN opLs) -> do
          v <- evalNodeM env opN
          let dims = map dimSize (sixFlatDims (rawNodeShape opN))
              strides = scanr (*) 1 (drop 1 dims)
          pure (v, opLs, strides)
      )
      (csOperands spec)
  let enumAssignments :: [Int] -> [IM.IntMap Int]
      enumAssignments [] = [IM.empty]
      enumAssignments (l : ls) =
        let sz = Map.findWithDefault 1 l vertSizes
         in [IM.insert l k m | k <- [0 .. sz - 1], m <- enumAssignments ls]
      evalAt outAssign =
        foldl
          ( \acc sumAssign ->
              let full = IM.union outAssign sumAssign
                  prodVal =
                    foldl
                      ( \p (vec, opLs, strides) ->
                          let idx = sum (zipWith (\l st -> (full IM.! l) * st) opLs strides)
                           in srMul p (vec VS.! idx)
                      )
                      srOne
                      opDatas
               in srAdd acc prodVal
          )
          srZero
          (enumAssignments sumLs)
  let outAssigns = enumAssignments outLs
  pure (VS.fromList (map evalAt outAssigns))

evalIterateM ::
  forall n steps ctxSpecs st diag a.
  (TensorScalar a) =>
  RefEnv ->
  SIx steps ->
  HNodeArgs n ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode n st a ->
  RawNode VoidS (IxSum st diag) a ->
  RefM (VS.Vector a)
evalIterateM env stepsSh ctxs stSh diagSh initN stepBody = do
  let dEnv = reDimEnv env
      nSteps = sixEvalSize dEnv stepsSh
      nSt = sixEvalSize dEnv stSh
      nDiag = sixEvalSize dEnv diagSh
  ctxMap <- bindCtxArgs 0 ctxs (reInputs env)
  st0 <- evalNodeM env initN
  (stF, revDiags) <-
    foldM
      ( \(curSt, accD) stepIdx -> do
          let stepInputs =
                Map.insert iterStepInputName (HostInput SIxUnit (VS.singleton (fromIntegral stepIdx :: Int64)))
                  . Map.insert iterStateInputName (HostInput stSh curSt)
                  $ ctxMap
          stepOut <-
            lift (evalRefNode dEnv stepInputs stepBody)
          let nxtSt = VS.take nSt stepOut
              thisDiag = VS.take nDiag (VS.drop nSt stepOut)
          pure (nxtSt, thisDiag : accD)
      )
      (st0, [])
      [0 .. nSteps - 1]
  pure (VS.concat (stF : reverse revDiags))
  where
    bindCtxArgs :: forall specs. Int -> HNodeArgs n specs -> HostInputMap -> RefM HostInputMap
    bindCtxArgs _ HNNil hIn = pure hIn
    bindCtxArgs !k (HNCons (nd :: RawNode n sh b) rest) hIn = do
      v <- evalNodeM env nd
      let nm = iterCtxInputName k
          hIn' = Map.insert nm (HostInput (rawNodeShape nd) v) hIn
      bindCtxArgs (k + 1) rest hIn'

--------------------------------------------------------------------------------
-- 7. Approximate Equality Helpers
--------------------------------------------------------------------------------

approxDouble :: Double -> Double -> Double -> Bool
approxDouble tol x y
  | isNaN x || isNaN y = False
  | isInfinite x && isInfinite y = (x > 0) == (y > 0)
  | isInfinite x || isInfinite y = False
  | otherwise = abs (x - y) <= tol + tol * max (abs x) (abs y)

-- | Like 'approxDouble', treating @NaN == NaN@ for IEEE-754 parity checks.
approxDoubleWithNaN :: Double -> Double -> Double -> Bool
approxDoubleWithNaN tol x y
  | isNaN x && isNaN y = True
  | otherwise = approxDouble tol x y

approxVecD :: Double -> VS.Vector Double -> VS.Vector Double -> Bool
approxVecD tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (approxDouble tol) a b)

approxHostVec :: forall a. (TensorScalar a) => Double -> VS.Vector a -> VS.Vector a -> Bool
approxHostVec tol a b
  | VS.length a /= VS.length b = False
  | Just Refl <- eqT @a @Double =
      VS.and (VS.zipWith (approxDouble tol) a b)
  | Just Refl <- eqT @a @Float =
      VS.and (VS.zipWith (\x y -> approxDouble tol (realToFrac x) (realToFrac y)) a b)
  | Just Refl <- eqT @a @(Complex Double) =
      VS.and
        ( VS.zipWith
            (\(r1 :+ i1) (r2 :+ i2) -> approxDouble tol r1 r2 && approxDouble tol i1 i2)
            a
            b
        )
  | Just Refl <- eqT @a @(Complex Float) =
      VS.and
        ( VS.zipWith
            ( \(r1 :+ i1) (r2 :+ i2) ->
                approxDouble tol (realToFrac r1) (realToFrac r2)
                  && approxDouble tol (realToFrac i1) (realToFrac i2)
            )
            a
            b
        )
  | otherwise = a == b

vecFromHostOutput :: forall a. (TensorScalar a) => SomeHostOutput -> Either String (VS.Vector a)
vecFromHostOutput sho =
  case unwrapHostOutput @a sho of
    Just v -> Right v
    Nothing -> Left ("vecFromHostOutput: type mismatch expecting " <> show (typeRep (Proxy @a)))

approxSomeHostOutput :: Double -> SomeRefVec -> SomeHostOutput -> Bool
approxSomeHostOutput tol (SomeRefVec (refV :: VS.Vector a)) sho =
  case unwrapHostOutput @a sho of
    Just gotV -> approxHostVec tol refV gotV
    Nothing -> False
