{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Automatic scalar Common Subexpression Elimination (CSE) and Loop-Invariant
-- Code Motion (LICM) for @Janus.Tensor@ IR graphs.
--
-- Combined with automatic closed-table sharing ('forIx' / 'fromNode') and
-- heap-sharing-preserving 'ExprConst', this pass eliminates the need for manual
-- 'letExpr', 'letTab', or manual 'TRef' reduction-hoisting in user code:
--
-- 1. **DAG-edge-counted scalar CSE ('ELet' insertion)**: within every
--    straight-line scalar scope, any non-trivial subexpression referenced by
--    @>= 2@ parent edges in the Merkle DAG is bound once via 'ELet' in
--    topological (children-before-parents) order, running in strict
--    @O(|V| + |E|)@ time.
-- 2. **Short-circuit & guard safety**: never hoists subexpressions out of
--    'EIf' branches or 'EGuardedAffine' bodies, preserving division-by-zero
--    guards, @log(<=0)@ guards, out-of-bounds memory guards, and AD safety.
-- 3. **Reduction & 'TensorST' LICM**: hoists loop-invariant 'EReduce'
--    subexpressions out of enclosing 'EReduce', 'STFor', and 'STWhile' loops
--    (eliminating accidental @O(N^2)@ nested reductions such as @argminIx@ or
--    CFL @maxIx@ inside @forST_@/@whileST@) while respecting all mutable
--    'TRef'/'MTab' read/write dependencies and AD speculation safety.
module Janus.Tensor.Compile.CSE
  ( cseRawNode,
    cseRawExpr,
    cseRawExprShallowAbove,
    maxVarInRawNode,
    maxVarInRawExpr,
    maxVarInIx,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify', runState)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    MonoidSpec (..),
    RawExpr (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (CGt),
    ScalarUnOp (..),
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkKernelCall,
    mkKernelPrimOut,
    mkLet,
    mkLit,
    mkMkComplex,
    mkMonoidSpecWithKind,
    mkOrd,
    mkReadMTab,
    mkReadSTRef,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScalarVar,
    mkScan,
    mkScatter,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (SIx (SIxUnit), eqSIx, sixStaticSize)

--------------------------------------------------------------------------------
-- 0. Existential Boxes & Core Helpers
--------------------------------------------------------------------------------

data CSENodeBox where
  CSENodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode j b) -> CSENodeBox

data CSEExprBox where
  CSEExprBox :: (TensorScalar b) => !(RawExpr b) -> CSEExprBox

data LetBinding where
  LetBinding :: (TensorScalar b) => !Int -> !(RawExpr b) -> LetBinding

withExprScalar :: RawExpr a -> ((TensorScalar a) => r) -> r
withExprScalar expr k = case expr of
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

-- | Trivial O(1) atomic expressions that should never be wrapped in 'ELet'.
isTrivialExpr :: RawExpr a -> Bool
isTrivialExpr = \case
  ELit {} -> True
  EScalarVar {} -> True
  EShapeSize {} -> True
  EReadSTRef {} -> True
  EOrd _ (RIxVar {}) -> True
  EOrd _ (RIxConst {}) -> True
  _ -> False

--------------------------------------------------------------------------------
-- 1. Memoized Max Variable ID & Max ST ID Scanning (O(|V| + |E|))
--------------------------------------------------------------------------------

data MaxVarSt = MaxVarSt
  { mvSeenNodes :: !(Set.Set Digest),
    mvSeenExprs :: !(Set.Set Digest),
    mvMax :: !Int
  }

bumpMax :: Int -> State MaxVarSt ()
bumpMax v = modify' (\st -> if v > mvMax st then st {mvMax = v} else st)

maxVarInRawNode :: RawNode i a -> Int
maxVarInRawNode root =
  mvMax (execState (goNode root) (MaxVarSt Set.empty Set.empty 0))
  where
    goNode :: RawNode j b -> State MaxVarSt ()
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d . mvSeenNodes)
      if seen
        then pure ()
        else do
          modify' (\st -> st {mvSeenNodes = Set.insert d (mvSeenNodes st)})
          case n of
            NInput {} -> pure ()
            NFor _ _ v body -> bumpMax v >> goExpr body
            NReindex _ _ inner -> goNode inner
            NScatter _ _ _ _ v ix e -> bumpMax v >> goIx ix >> goExpr e
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
            NScan _ _ initE xs cv xv stepE ->
              bumpMax cv >> bumpMax xv >> goExpr initE >> goNode xs >> goExpr stepE
            NAssocScan _ _ _ xs -> goNode xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes (kcArgs call)
            NAnnotate _ _ inner -> goNode inner

    goHNodes :: HNodeArgs specs -> State MaxVarSt ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goHExprs :: HExprArgs ts -> State MaxVarSt ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goIx :: IxExpr k -> State MaxVarSt ()
    goIx = \case
      RIxVar v _ -> bumpMax v
      RIxConst {} -> pure ()
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goExpr e

    goExpr :: RawExpr b -> State MaxVarSt ()
    goExpr e = do
      let d = rawExprDigest e
      seen <- gets (Set.member d . mvSeenExprs)
      if seen
        then pure ()
        else do
          modify' (\st -> st {mvSeenExprs = Set.insert d (mvSeenExprs st)})
          case e of
            ELit {} -> pure ()
            EScalarVar _ v _ -> bumpMax v
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure ()
            EUnOp _ _ x -> goExpr x
            EBinOp _ _ x y -> goExpr x >> goExpr y
            ECmp _ _ x y -> goExpr x >> goExpr y
            ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
            EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
            ELet _ v rhs body -> bumpMax v >> goExpr rhs >> goExpr body
            ECast _ x -> goExpr x
            ERealPart _ x -> goExpr x
            EImagPart _ x -> goExpr x
            EMkComplex _ r i -> goExpr r >> goExpr i
            EIndex _ n ix -> goNode n >> goIx ix
            EReduce _ _ _ v body -> bumpMax v >> goExpr body
            EScalarPrim _ _ args -> goHExprs args
            EAnnotate _ _ x -> goExpr x
            EReadSTRef {} -> pure ()
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goExpr r
            EGuardedAffine _ _ ix dv body -> bumpMax dv >> goIx ix >> goExpr body

    goAcc :: AccumStmt k b -> State MaxVarSt ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ v body -> bumpMax v >> mapM_ goAcc body
      AccumWhen c body -> goExpr c >> mapM_ goAcc body

    goSlice :: STMTabSlice b -> State MaxVarSt ()
    goSlice s =
      goExpr (smsRowOff s)
        >> goExpr (smsColOff s)
        >> goExpr (smsRows s)
        >> goExpr (smsCols s)
        >> goExpr (smsRowStride s)

    goST :: STStmt -> State MaxVarSt ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> goNode n
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ v body -> bumpMax v >> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ v body -> bumpMax v >> mapM_ goST body
      STReduce _ _ v body _ -> bumpMax v >> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

maxVarInIx :: IxExpr k -> Int
maxVarInIx = \case
  RIxVar v _ -> v
  RIxConst {} -> 0
  RIxPair a b -> max (maxVarInIx a) (maxVarInIx b)
  RIxFst p -> maxVarInIx p
  RIxSnd p -> maxVarInIx p
  RIxInL _ a -> maxVarInIx a
  RIxInR _ b -> maxVarInIx b
  RIxTag _ a -> maxVarInIx a
  RIxUntag a -> maxVarInIx a
  RIxApplyIso _ a -> maxVarInIx a
  RIxApplyPrism _ a -> maxVarInIx a
  RIxFromOrd _ e -> maxVarInRawExpr e

maxVarInRawExpr :: RawExpr a -> Int
maxVarInRawExpr root =
  mvMax (execState (goExpr root) (MaxVarSt Set.empty Set.empty 0))
  where
    goExpr :: RawExpr b -> State MaxVarSt ()
    goExpr e = do
      let d = rawExprDigest e
      seen <- gets (Set.member d . mvSeenExprs)
      if seen
        then pure ()
        else do
          modify' (\st -> st {mvSeenExprs = Set.insert d (mvSeenExprs st)})
          case e of
            ELit {} -> pure ()
            EScalarVar _ v _ -> bumpMax v
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure ()
            EUnOp _ _ x -> goExpr x
            EBinOp _ _ x y -> goExpr x >> goExpr y
            ECmp _ _ x y -> goExpr x >> goExpr y
            ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
            EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
            ELet _ v rhs body -> bumpMax v >> goExpr rhs >> goExpr body
            ECast _ x -> goExpr x
            ERealPart _ x -> goExpr x
            EImagPart _ x -> goExpr x
            EMkComplex _ r i -> goExpr r >> goExpr i
            EIndex _ n ix -> bumpMax (maxVarInRawNode n) >> goIx ix
            EReduce _ _ _ v body -> bumpMax v >> goExpr body
            EScalarPrim _ _ args -> goHExprs args
            EAnnotate _ _ x -> goExpr x
            EReadSTRef {} -> pure ()
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goExpr r
            EGuardedAffine _ _ ix dv body -> bumpMax dv >> goIx ix >> goExpr body

    goHExprs :: HExprArgs ts -> State MaxVarSt ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goIx :: IxExpr k -> State MaxVarSt ()
    goIx = \case
      RIxVar v _ -> bumpMax v
      RIxConst {} -> pure ()
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goExpr e

    goSlice :: STMTabSlice b -> State MaxVarSt ()
    goSlice s =
      goExpr (smsRowOff s)
        >> goExpr (smsColOff s)
        >> goExpr (smsRows s)
        >> goExpr (smsCols s)
        >> goExpr (smsRowStride s)

    goST :: STStmt -> State MaxVarSt ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> bumpMax (maxVarInRawNode n)
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ v body -> bumpMax v >> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ v body -> bumpMax v >> mapM_ goST body
      STReduce _ _ v body _ -> bumpMax v >> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

-- | Maximum local 'STNewRef'/'STNewMTab' ID used inside an 'STProgram'.
maxSTIdInProg :: [STStmt] -> Maybe (RawExpr a) -> Int
maxSTIdInProg stms mRes =
  mvMax (execState (mapM_ goST stms >> maybe (pure ()) goE mRes) (MaxVarSt Set.empty Set.empty 0))
  where
    goSlice :: STMTabSlice b -> State MaxVarSt ()
    goSlice s =
      bumpMax (smsTabId s)
        >> goE (smsRowOff s)
        >> goE (smsColOff s)
        >> goE (smsRows s)
        >> goE (smsCols s)
        >> goE (smsRowStride s)

    goST :: STStmt -> State MaxVarSt ()
    goST = \case
      STNewRef rid e -> bumpMax rid >> goE e
      STWriteRef rid e -> bumpMax rid >> goE e
      STNewMTab tid _ _ -> bumpMax tid
      STWriteMTab tid _ ix e -> bumpMax tid >> goIx ix >> goE e
      STFor _ _ b -> mapM_ goST b
      STWhile c b -> goE c >> mapM_ goST b
      STWhen c b -> goE c >> mapM_ goST b
      STParFor _ _ b -> mapM_ goST b
      STReduce _ _ _ body rid -> bumpMax rid >> goE body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

    goIx :: IxExpr k -> State MaxVarSt ()
    goIx = \case
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> pure ()

    goE :: RawExpr b -> State MaxVarSt ()
    goE e = do
      let d = rawExprDigest e
      seen <- gets (Set.member d . mvSeenExprs)
      if seen
        then pure ()
        else do
          modify' (\st -> st {mvSeenExprs = Set.insert d (mvSeenExprs st)})
          case e of
            EReadSTRef _ rid -> bumpMax rid
            EReadMTab _ tid _ ix -> bumpMax tid >> goIx ix
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> goE x >> goE y
            ECmp _ _ x y -> goE x >> goE y
            ESelect _ c t f -> goE c >> goE t >> goE f
            EIf _ c t f -> goE c >> goE t >> goE f
            ELet _ _ rhs body -> goE rhs >> goE body
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> goE r >> goE i
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ _ body -> goE body
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EGuardedAffine _ _ ix _ body -> goIx ix >> goE body
            -- Nested ERunSTScalar has its own independent local ST ID namespace.
            ERunSTScalar {} -> pure ()
            _ -> pure ()

    goH :: HExprArgs ts -> State MaxVarSt ()
    goH HANil = pure ()
    goH (HACons e rest) = goE e >> goH rest

--------------------------------------------------------------------------------
-- 2. Memoized Effect, Free-Variable & Speculation Analysis
--------------------------------------------------------------------------------

data ExprInfo = ExprInfo
  { eiFreeIx :: !IS.IntSet,
    eiFreeSc :: !IS.IntSet,
    eiReadRefs :: !IS.IntSet,
    eiReadMTabs :: !IS.IntSet,
    eiHasRunST :: !Bool,
    eiHasReduce :: !Bool,
    eiSpecSafe :: !Bool
  }

emptyExprInfo :: ExprInfo
emptyExprInfo =
  ExprInfo
    { eiFreeIx = IS.empty,
      eiFreeSc = IS.empty,
      eiReadRefs = IS.empty,
      eiReadMTabs = IS.empty,
      eiHasRunST = False,
      eiHasReduce = False,
      eiSpecSafe = True
    }

mergeExprInfo :: ExprInfo -> ExprInfo -> ExprInfo
mergeExprInfo a b =
  ExprInfo
    { eiFreeIx = IS.union (eiFreeIx a) (eiFreeIx b),
      eiFreeSc = IS.union (eiFreeSc a) (eiFreeSc b),
      eiReadRefs = IS.union (eiReadRefs a) (eiReadRefs b),
      eiReadMTabs = IS.union (eiReadMTabs a) (eiReadMTabs b),
      eiHasRunST = eiHasRunST a || eiHasRunST b,
      eiHasReduce = eiHasReduce a || eiHasReduce b,
      eiSpecSafe = eiSpecSafe a && eiSpecSafe b
    }

unOpSpecSafe :: ScalarUnOp a -> Bool
unOpSpecSafe = \case
  UNeg -> True
  UAbs -> True
  USignum -> True
  UExp -> True
  USin -> True
  UCos -> True
  UTan -> True
  UAtan -> True
  USinh -> True
  UCosh -> True
  UTanh -> True
  UAsinh -> True
  UErf -> True
  UErfc -> True
  UExpm1 -> True
  UFloor -> True
  UCeil -> True
  UTrunc -> True
  URound -> True
  UConj -> True
  UNot -> True
  _ -> False

binOpSpecSafe :: ScalarBinOp a -> Bool
binOpSpecSafe = \case
  BAdd -> True
  BSub -> True
  BMul -> True
  BAnd -> True
  BOr -> True
  _ -> False

analyzeExpr :: RawExpr a -> State (Map.Map Digest ExprInfo) ExprInfo
analyzeExpr expr = do
  let dig = rawExprDigest expr
  mHit <- gets (Map.lookup dig)
  case mHit of
    Just info -> pure info
    Nothing -> do
      info <- case expr of
        ELit {} -> pure emptyExprInfo
        EScalarVar _ v _ -> pure (emptyExprInfo {eiFreeSc = IS.singleton v})
        EOrd _ ix -> analyzeIx ix
        EShapeSize {} -> pure emptyExprInfo
        EUnOp _ op x -> do
          ix <- analyzeExpr x
          pure ix {eiSpecSafe = eiSpecSafe ix && unOpSpecSafe op}
        EBinOp _ op x y -> do
          ix <- analyzeExpr x
          iy <- analyzeExpr y
          let m = mergeExprInfo ix iy
          pure m {eiSpecSafe = eiSpecSafe m && binOpSpecSafe op}
        ECmp _ _ x y -> mergeExprInfo <$> analyzeExpr x <*> analyzeExpr y
        ESelect _ c t f -> do
          ic <- analyzeExpr c
          it <- analyzeExpr t
          iff <- analyzeExpr f
          pure (mergeExprInfo ic (mergeExprInfo it iff))
        EIf _ c t f -> do
          ic <- analyzeExpr c
          it <- analyzeExpr t
          iff <- analyzeExpr f
          let m = mergeExprInfo ic (mergeExprInfo it iff)
          pure m {eiSpecSafe = False}
        ELet _ v rhs body -> do
          ir <- analyzeExpr rhs
          ib <- analyzeExpr body
          pure (mergeExprInfo ir (ib {eiFreeSc = IS.delete v (eiFreeSc ib)}))
        ECast _ x -> analyzeExpr x
        ERealPart _ x -> analyzeExpr x
        EImagPart _ x -> analyzeExpr x
        EMkComplex _ r i -> mergeExprInfo <$> analyzeExpr r <*> analyzeExpr i
        -- Collect free variables/ST reads from BOTH the index expression `ix`
        -- AND any open `RawNode` captured inside `EIndex`!
        EIndex _ node ix -> mergeExprInfo <$> analyzeNode node <*> analyzeIx ix
        EReduce _ _ _ v body -> do
          ib <- analyzeExpr body
          pure ib {eiFreeIx = IS.delete v (eiFreeIx ib), eiHasReduce = True}
        EScalarPrim _ _ args -> do
          ia <- analyzeHExprs args
          pure ia {eiSpecSafe = False}
        EAnnotate _ _ x -> analyzeExpr x
        EReadSTRef _ rid -> pure (emptyExprInfo {eiReadRefs = IS.singleton rid})
        EReadMTab _ tid _ ix -> do
          iix <- analyzeIx ix
          pure iix {eiReadMTabs = IS.insert tid (eiReadMTabs iix)}
        ERunSTScalar {} -> pure (emptyExprInfo {eiHasRunST = True, eiSpecSafe = False})
        EGuardedAffine _ _ ix dv body -> do
          iix <- analyzeIx ix
          ib <- analyzeExpr body
          let m = mergeExprInfo iix (ib {eiFreeIx = IS.delete dv (eiFreeIx ib)})
          pure m {eiSpecSafe = False}
      modify' (Map.insert dig info)
      pure info
  where
    analyzeIx :: IxExpr k -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeIx = \case
      RIxVar v _ -> pure (emptyExprInfo {eiFreeIx = IS.singleton v})
      RIxConst {} -> pure emptyExprInfo
      RIxPair a b -> mergeExprInfo <$> analyzeIx a <*> analyzeIx b
      RIxFst p -> analyzeIx p
      RIxSnd p -> analyzeIx p
      RIxInL _ a -> analyzeIx a
      RIxInR _ b -> analyzeIx b
      RIxTag _ a -> analyzeIx a
      RIxUntag a -> analyzeIx a
      RIxApplyIso _ a -> analyzeIx a
      RIxApplyPrism _ a -> analyzeIx a
      RIxFromOrd _ e -> analyzeExpr e

    analyzeHExprs :: HExprArgs ts -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeHExprs HANil = pure emptyExprInfo
    analyzeHExprs (HACons e rest) = mergeExprInfo <$> analyzeExpr e <*> analyzeHExprs rest

    analyzeNode :: RawNode k b -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeNode node = do
      let dig = rawNodeDigest node
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just info -> pure info
        Nothing -> do
          info <- case node of
            NInput {} -> pure emptyExprInfo
            NFor _ _ v body -> do
              ib <- analyzeExpr body
              pure ib {eiFreeIx = IS.delete v (eiFreeIx ib)}
            NReindex _ _ inner -> analyzeNode inner
            NScatter _ _ _ _ v ix valE -> do
              iix <- analyzeIx ix
              iv <- analyzeExpr valE
              let m = mergeExprInfo iix iv
              pure m {eiFreeIx = IS.delete v (eiFreeIx m)}
            NRunAccum _ _ _ (AccumProgram stms) -> analyzeAccList stms
            -- NRunST / NRunSTOut are closed, non-inlinable tensor stages: indexing
            -- them from an expression is a pure buffer load and cannot alias or
            -- mutate any TRef/MTab of an enclosing STProgram.
            NRunST {} -> pure emptyExprInfo
            NRunSTOut {} -> pure emptyExprInfo
            NScan _ _ initE xs cv xv stepE -> do
              ii <- analyzeExpr initE
              ixs <- analyzeNode xs
              ist <- analyzeExpr stepE
              let ist' = ist {eiFreeSc = IS.delete cv (IS.delete xv (eiFreeSc ist))}
              pure (mergeExprInfo ii (mergeExprInfo ixs ist'))
            NAssocScan _ _ _ xs -> analyzeNode xs
            NContract _ _ spec ->
              foldl' mergeExprInfo emptyExprInfo <$> mapM (\(ContractOperand opN _) -> analyzeNode opN) (csOperands spec)
            NKernelPrim _ call _ -> analyzeHNodes (kcArgs call)
            NAnnotate _ _ inner -> analyzeNode inner
          modify' (Map.insert dig info)
          pure info

    analyzeHNodes :: HNodeArgs specs -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeHNodes HNNil = pure emptyExprInfo
    analyzeHNodes (HNCons n rest) = mergeExprInfo <$> analyzeNode n <*> analyzeHNodes rest

    analyzeAccList :: [AccumStmt k b] -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeAccList [] = pure emptyExprInfo
    analyzeAccList (s : ss) = mergeExprInfo <$> analyzeAcc s <*> analyzeAccList ss

    analyzeAcc :: AccumStmt k b -> State (Map.Map Digest ExprInfo) ExprInfo
    analyzeAcc = \case
      AccumWrite ix e -> mergeExprInfo <$> analyzeIx ix <*> analyzeExpr e
      AccumParFor _ v body -> do
        ib <- analyzeAccList body
        pure ib {eiFreeIx = IS.delete v (eiFreeIx ib)}
      AccumWhen c body -> mergeExprInfo <$> analyzeExpr c <*> analyzeAccList body

--------------------------------------------------------------------------------
-- 3. Global Pass State & Top-Level Entry Points
--------------------------------------------------------------------------------

data CSEGlobal = CSEGlobal
  { cgNextVar :: !Int,
    cgRecurseNodes :: !Bool,
    cgNodeCache :: !(Map.Map Digest CSENodeBox),
    cgExprInfo :: !(Map.Map Digest ExprInfo)
  }

type CSEM = State CSEGlobal

allocFreshVar :: CSEM Int
allocFreshVar = do
  v <- gets cgNextVar
  modify' (\st -> st {cgNextVar = v + 1})
  pure v

getExprInfo :: RawExpr a -> CSEM ExprInfo
getExprInfo expr = do
  cache0 <- gets cgExprInfo
  let (info, cache1) = runState (analyzeExpr expr) cache0
  modify' (\st -> st {cgExprInfo = cache1})
  pure info

-- | Derive a deterministic, canonical, collision-free 'ELet' variable-ID base
-- in @[10_000_000_000_000 .. 14_400_000_000_000)@ from a node's Merkle 'Digest'
-- (disjoint from surface levels @0..99_999@, 'letTab' probe @100_000@, and
-- 'digestBaseLevel' @[1_000_000 .. 4.4e12)@). Because each 'RawNode' allocates
-- strictly from its own digest-derived range, multi-output DAGs produce
-- bit-for-bit identical Merkle digests on shared subgraphs and fused clusters
-- never collide on 'ELet' variable IDs.
cseBaseLevel :: Digest -> Int
cseBaseLevel dig =
  let bs = getDigest dig
      b i = fromIntegral (BS.index bs i) :: Int
      h32 =
        if BS.length bs >= 4
          then b 0 + b 1 * 256 + b 2 * 65536 + b 3 * 16777216
          else 0
   in 10000000000000 + h32 * 1024

-- | Derive a node-unique CSE variable-ID base strictly greater than @minVar@
-- while ALWAYS preserving the node's 32-bit digest hash slot (by advancing in
-- multiples of @5e12 > 2^32 * 1024@ instead of clamping to @1 + minVar@).
cseBaseLevelAbove :: Digest -> Int -> Int
cseBaseLevelAbove dig minVar =
  let base = cseBaseLevel dig
      stride = 5000000000000
   in if minVar < base
        then base
        else base + (((minVar - base) `div` stride) + 1) * stride

-- | Run automatic scalar CSE and reduction/'TensorST' LICM across an entire
-- 'RawNode' DAG (memoized by Merkle 'Digest' in @O(|V| + |E|)@ time).
cseRawNode :: (TensorScalar a) => RawNode i a -> RawNode i a
cseRawNode root =
  let startVar = cseBaseLevelAbove (rawNodeDigest root) (maxVarInRawNode root)
   in evalState (cseNodeM root) (CSEGlobal startVar True Map.empty Map.empty)

-- | Run automatic scalar CSE and reduction/'TensorST' LICM on a single
-- 'RawExpr'.
cseRawExpr :: RawExpr a -> RawExpr a
cseRawExpr expr =
  let startVar = cseBaseLevelAbove (rawExprDigest expr) (maxVarInRawExpr expr)
   in evalState (cseExprScope expr) (CSEGlobal startVar True Map.empty Map.empty)

-- | Run post-fusion scalar CSE & LICM on a reconstructed cluster expression
-- without mutating referenced manifest 'RawNode's (preserving buffer digests)
-- and allocating fresh 'ELet' IDs strictly above @minVar@.
cseRawExprShallowAbove :: Int -> RawExpr a -> RawExpr a
cseRawExprShallowAbove minVar expr =
  let startVar = cseBaseLevelAbove (rawExprDigest expr) (max minVar (maxVarInRawExpr expr))
   in evalState (cseExprScope expr) (CSEGlobal startVar False Map.empty Map.empty)

-- | Run automatic scalar CSE on a reified 'MonoidSpec' while preserving its
-- pre-classified hardware 'MonoidFastKind'.
cseMonoidSpec :: (TensorScalar a) => MonoidSpec a -> MonoidSpec a
cseMonoidSpec ms =
  let minVar = max (msLhsVar ms) (msRhsVar ms) + 1
      empty' = cseRawExpr (msEmpty ms)
      combStart = cseBaseLevelAbove (rawExprDigest (msCombine ms)) (max minVar (maxVarInRawExpr (msCombine ms)))
      comb' = evalState (cseExprScope (msCombine ms)) (CSEGlobal combStart True Map.empty Map.empty)
   in mkMonoidSpecWithKind (msFastKind ms) empty' (msLhsVar ms) (msRhsVar ms) comb'

--------------------------------------------------------------------------------
-- 4. RawNode DAG Traversal
--------------------------------------------------------------------------------

cseNodeM :: forall i a. (TensorScalar a) => RawNode i a -> CSEM (RawNode i a)
cseNodeM node = do
  recNodes <- gets cgRecurseNodes
  if not recNodes
    then pure node
    else cseNodeMRec node

cseNodeMRec :: forall i a. (TensorScalar a) => RawNode i a -> CSEM (RawNode i a)
cseNodeMRec node = do
  let dig = rawNodeDigest node
      sh0 = rawNodeShape node
  mHit <- gets (Map.lookup dig . cgNodeCache)
  case mHit of
    Just (CSENodeBox sh' (n' :: RawNode j' b'))
      | Just Refl <- eqT @a @b', Just Refl <- eqSIx sh0 sh' -> pure n'
    _ -> do
      savedNextVar <- gets cgNextVar
      let localStart = cseBaseLevelAbove dig (maxVarInSingleNode node)
      modify' (\st -> st {cgNextVar = localStart})
      res <- case node of
        n@(NInput {}) -> pure n
        NFor _ sh v body -> do
          let allowSpec = case sixStaticSize sh of
                Just n -> n > 0
                Nothing -> False
              isScalarSh = case sh of SIxUnit -> True; _ -> False
          -- Hoist closed loop-invariant EReduce expressions BEFORE cseExprScope
          -- so outer ELet extraction cannot capture a scalar variable inside an
          -- otherwise closed reduction (e.g. mean/variance diagnostics).
          body1 <-
            if isScalarSh
              then pure body
              else hoistNForClosedReduces allowSpec body
          body2 <- cseExprScope body1
          pure (mkFor sh v body2)
        NReindex _ m inner -> mkReindex m <$> cseNodeM inner
        NScatter _ cm si sj v dstIx valE ->
          mkScatter (cseMonoidSpec cm) si sj v <$> cseIxInOuter dstIx <*> cseExprScope valE
        NRunAccum _ cm sh (AccumProgram stms) ->
          mkRunAccum (cseMonoidSpec cm) sh . AccumProgram <$> mapM cseAccumStmt stms
        NRunST _ sh (STProgram stms resId) -> do
          let startSTId = 1 + maxSTIdInProg stms (Nothing :: Maybe (RawExpr Int64))
          (stms', _) <- cseSTProg startSTId stms (Nothing :: Maybe (RawExpr Int64))
          pure (mkRunST sh (STProgram stms' resId))
        NRunSTOut _ call idx -> do
          let stms = smcStmts call
              startSTId = 1 + maxSTIdInProg stms (Nothing :: Maybe (RawExpr Int64))
          (stms', _) <- cseSTProg startSTId stms (Nothing :: Maybe (RawExpr Int64))
          pure (mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx)
        NScan _ sh initE xs cv xv stepE ->
          (\ie xn se -> mkScan sh ie xn cv xv se)
            <$> cseExprScope initE
            <*> cseNodeM xs
            <*> cseExprScope stepE
        NAssocScan _ m sh xs -> mkAssocScan (cseMonoidSpec m) sh <$> cseNodeM xs
        NContract _ sr spec -> do
          ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> cseNodeM opN) (csOperands spec)
          pure (mkContract sr (spec {csOperands = ops'}))
        NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> cseHNodes (kcArgs call)
        NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> cseNodeM inner
      modify'
        ( \st ->
            st
              { cgNextVar = savedNextVar,
                cgNodeCache = Map.insert dig (CSENodeBox sh0 res) (cgNodeCache st)
              }
        )
      pure res

-- | Maximum variable ID appearing directly in a single 'RawNode's expressions
-- (without traversing into child 'RawNode's).
maxVarInSingleNode :: RawNode i a -> Int
maxVarInSingleNode = \case
  NInput {} -> 0
  NFor _ _ v body -> max v (maxVarInRawExpr body)
  NReindex {} -> 0
  NScatter _ _ _ _ v ix e -> max v (max (maxVarInRawExpr (mkOrd ix)) (maxVarInRawExpr e))
  NRunAccum _ _ _ (AccumProgram stms) -> foldl max 0 (map maxAcc stms)
  NRunST _ _ (STProgram stms _) -> foldl max 0 (map maxST stms)
  NRunSTOut _ call _ -> foldl max 0 (map maxST (smcStmts call))
  NScan _ _ initE _ cv xv stepE -> maximum [cv, xv, maxVarInRawExpr initE, maxVarInRawExpr stepE]
  NAssocScan {} -> 0
  NContract {} -> 0
  NKernelPrim {} -> 0
  NAnnotate {} -> 0
  where
    maxAcc = \case
      AccumWrite ix e -> max (maxVarInRawExpr (mkOrd ix)) (maxVarInRawExpr e)
      AccumParFor _ v b -> foldl max v (map maxAcc b)
      AccumWhen c b -> foldl max (maxVarInRawExpr c) (map maxAcc b)
    maxSlice s =
      maximum
        [ maxVarInRawExpr (smsRowOff s),
          maxVarInRawExpr (smsColOff s),
          maxVarInRawExpr (smsRows s),
          maxVarInRawExpr (smsCols s),
          maxVarInRawExpr (smsRowStride s)
        ]
    maxST = \case
      STNewRef _ e -> maxVarInRawExpr e
      STWriteRef _ e -> maxVarInRawExpr e
      STNewMTab {} -> 0
      STWriteMTab _ _ ix e -> max (maxVarInRawExpr (mkOrd ix)) (maxVarInRawExpr e)
      STFor _ v b -> foldl max v (map maxST b)
      STWhile c b -> foldl max (maxVarInRawExpr c) (map maxST b)
      STWhen c b -> foldl max (maxVarInRawExpr c) (map maxST b)
      STParFor _ v b -> foldl max v (map maxST b)
      STReduce _ _ v body _ -> max v (maxVarInRawExpr body)
      STContractUpdate _ _ sA sB sC _ -> max (maxSlice sA) (max (maxSlice sB) (maxSlice sC))

cseHNodes :: HNodeArgs specs -> CSEM (HNodeArgs specs)
cseHNodes HNNil = pure HNNil
cseHNodes (HNCons n rest) = HNCons <$> cseNodeM n <*> cseHNodes rest

cseIxInOuter :: IxExpr k -> CSEM (IxExpr k)
cseIxInOuter = \case
  RIxPair a b -> RIxPair <$> cseIxInOuter a <*> cseIxInOuter b
  RIxFst p -> RIxFst <$> cseIxInOuter p
  RIxSnd p -> RIxSnd <$> cseIxInOuter p
  RIxInL sb a -> RIxInL sb <$> cseIxInOuter a
  RIxInR sa b -> RIxInR sa <$> cseIxInOuter b
  RIxTag p a -> RIxTag p <$> cseIxInOuter a
  RIxUntag a -> RIxUntag <$> cseIxInOuter a
  RIxApplyIso iso a -> RIxApplyIso iso <$> cseIxInOuter a
  RIxApplyPrism pr a -> RIxApplyPrism pr <$> cseIxInOuter a
  RIxFromOrd s e -> RIxFromOrd s <$> cseExprScope e
  other -> pure other

cseAccumStmt :: AccumStmt i a -> CSEM (AccumStmt i a)
cseAccumStmt = \case
  AccumWrite ix e -> AccumWrite <$> cseIxInOuter ix <*> cseExprScope e
  AccumParFor sh v body -> AccumParFor sh v <$> mapM cseAccumStmt body
  AccumWhen c body -> AccumWhen <$> cseExprScope c <*> mapM cseAccumStmt body

--------------------------------------------------------------------------------
-- 5. Straight-Line Scalar CSE + EReduce LICM
--------------------------------------------------------------------------------

-- | Count parent edges to every subexpression within a single straight-line
-- scope (strictly @O(|V| + |E|)@, never crossing into 'EIf' branches, 'ELet'
-- bodies, 'EReduce' bodies, 'EGuardedAffine' bodies, or 'ERunSTScalar').
countScopeEdges :: RawExpr a -> Map.Map Digest Int
countScopeEdges root =
  snd (execState (go root) (Set.empty, Map.empty))
  where
    go :: RawExpr b -> State (Set.Set Digest, Map.Map Digest Int) ()
    go e = do
      let dig = rawExprDigest e
      modify' (\(seen, cnts) -> (seen, Map.insertWith (+) dig 1 cnts))
      already <- gets (Set.member dig . fst)
      if already
        then pure ()
        else do
          modify' (\(seen, cnts) -> (Set.insert dig seen, cnts))
          case e of
            ELit {} -> pure ()
            EScalarVar {} -> pure ()
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure ()
            EUnOp _ _ x -> go x
            EBinOp _ _ x y -> go x >> go y
            ECmp _ _ x y -> go x >> go y
            ESelect _ c t f -> go c >> go t >> go f
            -- Conditional branches are separate scopes: count condition only!
            EIf _ c _ _ -> go c
            -- Let body binds `v`, so only RHS belongs to the outer scope!
            ELet _ _ rhs _ -> go rhs
            ECast _ x -> go x
            ERealPart _ x -> go x
            EImagPart _ x -> go x
            EMkComplex _ r i -> go r >> go i
            EIndex _ _ ix -> goIx ix
            -- Reduction body binds `v` and runs in a loop: do not descend.
            EReduce {} -> pure ()
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> go x
            EReadSTRef {} -> pure ()
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar {} -> pure ()
            -- Guarded affine body is conditional and binds `dv`: index only!
            EGuardedAffine _ _ ix _ _ -> goIx ix

    goIx :: IxExpr k -> State (Set.Set Digest, Map.Map Digest Int) ()
    goIx = \case
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> go e
      _ -> pure ()

    goH :: HExprArgs ts -> State (Set.Set Digest, Map.Map Digest Int) ()
    goH HANil = pure ()
    goH (HACons e rest) = go e >> goH rest

data ScopeSt = ScopeSt
  { ssDone :: !(Map.Map Digest CSEExprBox),
    ssRevBindings :: ![LetBinding]
  }

-- | CSE a single straight-line scalar expression scope, inserting 'ELet'
-- bindings in topological order and hoisting loop-invariant inner 'EReduce's.
cseExprScope :: RawExpr a -> CSEM (RawExpr a)
cseExprScope root = do
  -- First, hoist any loop-invariant inner EReduce from root if root itself or
  -- any EReduce inside it contains invariant EReduces.
  let counts = countScopeEdges root
  (root', finalScope) <- runScope (rewriteE counts root) (ScopeSt Map.empty [])
  pure (wrapLetBindings (ssRevBindings finalScope) root')
  where
    wrapLetBindings :: [LetBinding] -> RawExpr b -> RawExpr b
    wrapLetBindings bindings body =
      withExprScalar body $
        foldl
          (\acc (LetBinding vid rhs) -> mkLet vid rhs acc)
          body
          bindings

    runScope :: (ScopeSt -> CSEM (r, ScopeSt)) -> ScopeSt -> CSEM (r, ScopeSt)
    runScope f = f

    -- Rewrite within the current straight-line scope, threading `ScopeSt`.
    rewriteE ::
      forall b.
      Map.Map Digest Int ->
      RawExpr b ->
      ScopeSt ->
      CSEM (RawExpr b, ScopeSt)
    rewriteE counts expr st0 = withExprScalar expr $
      let dig = rawExprDigest expr
       in case Map.lookup dig (ssDone st0) of
            Just (CSEExprBox (cached :: RawExpr c))
              | Just Refl <- eqT @b @c -> pure (cached, st0)
            _ -> do
              (rebuilt, st1) <- rewriteChildren counts expr st0
              let refCnt = Map.findWithDefault 1 dig counts
                  shouldBind = refCnt >= 2 && not (isTrivialExpr expr) && not (isTrivialExpr rebuilt)
              if shouldBind
                then withExprScalar rebuilt $ do
                  vid <- allocFreshVar
                  let vRef = mkScalarVar vid ("cse_" <> Text.pack (show vid))
                      st2 =
                        st1
                          { ssDone = Map.insert dig (CSEExprBox vRef) (ssDone st1),
                            ssRevBindings = LetBinding vid rebuilt : ssRevBindings st1
                          }
                  pure (vRef, st2)
                else withExprScalar rebuilt $ do
                  let st2 = st1 {ssDone = Map.insert dig (CSEExprBox rebuilt) (ssDone st1)}
                  pure (rebuilt, st2)

    rewriteChildren ::
      forall b.
      Map.Map Digest Int ->
      RawExpr b ->
      ScopeSt ->
      CSEM (RawExpr b, ScopeSt)
    rewriteChildren counts expr st0 = case expr of
      ELit {} -> pure (expr, st0)
      EScalarVar {} -> pure (expr, st0)
      EOrd _ ix -> do
        (ix', st1) <- rewriteIx counts ix st0
        pure (mkOrd ix', st1)
      EShapeSize {} -> pure (expr, st0)
      EUnOp _ op x -> do
        (x', st1) <- rewriteE counts x st0
        pure (mkUnOp op x', st1)
      EBinOp _ op x y -> do
        (x', st1) <- rewriteE counts x st0
        (y', st2) <- rewriteE counts y st1
        pure (mkBinOp op x' y', st2)
      ECmp _ op x y -> do
        (x', st1) <- rewriteE counts x st0
        (y', st2) <- rewriteE counts y st1
        pure (mkCmp op x' y', st2)
      ESelect _ c t f -> do
        (c', st1) <- rewriteE counts c st0
        (t', st2) <- rewriteE counts t st1
        (f', st3) <- rewriteE counts f st2
        pure (mkSelect c' t' f', st3)
      EIf _ c t f -> do
        -- Condition is in current scope; branches are independent scopes!
        (c', st1) <- rewriteE counts c st0
        t' <- cseExprScope t
        f' <- cseExprScope f
        pure (mkIf c' t' f', st1)
      ELet _ v rhs body -> do
        (rhs', st1) <- rewriteE counts rhs st0
        body' <- cseExprScope body
        pure (mkLet v rhs' body', st1)
      ECast _ x -> do
        (x', st1) <- rewriteE counts x st0
        pure (mkCast x', st1)
      ERealPart _ x -> do
        (x', st1) <- rewriteE counts x st0
        pure (mkRealPart x', st1)
      EImagPart _ x -> do
        (x', st1) <- rewriteE counts x st0
        pure (mkImagPart x', st1)
      EMkComplex _ r i -> do
        (r', st1) <- rewriteE counts r st0
        (i', st2) <- rewriteE counts i st1
        pure (mkMkComplex r' i', st2)
      EIndex _ node ix -> do
        node' <- cseNodeM node
        (ix', st1) <- rewriteIx counts ix st0
        pure (mkIndex node' ix', st1)
      EReduce _ mon sh v body -> do
        -- LICM: hoist loop-invariant inner EReduce subexpressions out of this
        -- EReduce into the enclosing scope's `ELet` bindings!
        let nonEmpty = case sixStaticSize sh of
              Just n -> n > 0
              Nothing -> False
        (bodyHoisted, revHoists) <- hoistInvariantReduces nonEmpty (IS.singleton v) IS.empty body
        -- CSE each hoisted reduction in the OUTER scope and bind it before this EReduce!
        st1 <- foldlM'
          (\stAcc (LetBinding vid hExpr) -> do
            hExpr' <- cseExprScope hExpr
            pure (stAcc {ssRevBindings = LetBinding vid hExpr' : ssRevBindings stAcc})
          )
          st0
          (reverse revHoists)
        body' <- cseExprScope bodyHoisted
        pure (mkReduce (cseMonoidSpec mon) sh v body', st1)
      EScalarPrim _ spec args -> do
        (args', st1) <- rewriteH counts args st0
        pure (mkScalarPrim spec args', st1)
      EAnnotate _ attrs x -> do
        (x', st1) <- rewriteE counts x st0
        pure (mkAnnotateExpr attrs x', st1)
      EReadSTRef {} -> pure (expr, st0)
      EReadMTab _ tid sh ix -> do
        (ix', st1) <- rewriteIx counts ix st0
        pure (mkReadMTab tid sh ix', st1)
      ERunSTScalar _ (STProgram stms resE) -> do
        let startSTId = 1 + maxSTIdInProg stms (Just resE)
        (stms', mResE') <- cseSTProg startSTId stms (Just resE)
        let resE' = maybe resE id mResE'
        pure (mkRunSTScalar (STProgram stms' resE'), st0)
      EGuardedAffine _ aff ix dv body -> do
        (ix', st1) <- rewriteIx counts ix st0
        body' <- cseExprScope body
        pure (mkGuardedAffine aff ix' dv body', st1)

    rewriteIx :: Map.Map Digest Int -> IxExpr k -> ScopeSt -> CSEM (IxExpr k, ScopeSt)
    rewriteIx counts ix st0 = case ix of
      RIxPair a b -> do
        (a', st1) <- rewriteIx counts a st0
        (b', st2) <- rewriteIx counts b st1
        pure (RIxPair a' b', st2)
      RIxFst p -> do
        (p', st1) <- rewriteIx counts p st0
        pure (RIxFst p', st1)
      RIxSnd p -> do
        (p', st1) <- rewriteIx counts p st0
        pure (RIxSnd p', st1)
      RIxInL sb a -> do
        (a', st1) <- rewriteIx counts a st0
        pure (RIxInL sb a', st1)
      RIxInR sa b -> do
        (b', st1) <- rewriteIx counts b st0
        pure (RIxInR sa b', st1)
      RIxTag p a -> do
        (a', st1) <- rewriteIx counts a st0
        pure (RIxTag p a', st1)
      RIxUntag a -> do
        (a', st1) <- rewriteIx counts a st0
        pure (RIxUntag a', st1)
      RIxApplyIso iso a -> do
        (a', st1) <- rewriteIx counts a st0
        pure (RIxApplyIso iso a', st1)
      RIxApplyPrism pr a -> do
        (a', st1) <- rewriteIx counts a st0
        pure (RIxApplyPrism pr a', st1)
      RIxFromOrd s e -> do
        (e', st1) <- rewriteE counts e st0
        pure (RIxFromOrd s e', st1)
      other -> pure (other, st0)

    rewriteH :: Map.Map Digest Int -> HExprArgs ts -> ScopeSt -> CSEM (HExprArgs ts, ScopeSt)
    rewriteH _ HANil st0 = pure (HANil, st0)
    rewriteH counts (HACons e rest) st0 = do
      (e', st1) <- rewriteE counts e st0
      (rest', st2) <- rewriteH counts rest st1
      pure (HACons e' rest', st2)

foldlM' :: (Monad m) => (a -> b -> m a) -> a -> [b] -> m a
foldlM' _ !acc [] = pure acc
foldlM' f !acc (x : xs) = do
  acc' <- f acc x
  foldlM' f acc' xs

-- | Whether an expression is non-trivial enough to justify loop-invariant
-- hoisting out of an enclosing 'EReduce' or 'STFor'/'STWhile' loop.
isExpensiveUnOp :: ScalarUnOp a -> Bool
isExpensiveUnOp = \case
  UNeg -> False
  UAbs -> False
  UNot -> False
  UConj -> False
  _ -> True

isWorthHoisting :: RawExpr a -> Bool
isWorthHoisting = \case
  EReduce {} -> True
  EUnOp _ op _ -> isExpensiveUnOp op
  EBinOp _ op _ _ -> case op of
    BDiv -> True
    BPow -> True
    BFMod -> True
    _ -> False
  EIndex {} -> True
  EScalarPrim {} -> True
  _ -> False

-- | Hoist closed, loop-invariant 'EReduce' expressions out of a non-unit
-- 'NFor' body into a scalar @NFor SIxUnit@ table so @O(N^2)@ expressions like
-- @forIx (\i -> x!i / sumIx (\k -> x!k))@ become @O(N)@.
hoistNForClosedReduces :: Bool -> RawExpr a -> CSEM (RawExpr a)
hoistNForClosedReduces allowSpeculate = go
  where
    go :: forall b. RawExpr b -> CSEM (RawExpr b)
    go expr = withExprScalar expr $ do
      info <- getExprInfo expr
      if not (eiHasReduce info)
        then pure expr
        else case expr of
          EReduce {} ->
            let isClosed =
                  IS.null (eiFreeIx info)
                    && IS.null (eiFreeSc info)
                    && IS.null (eiReadRefs info)
                    && IS.null (eiReadMTabs info)
                    && not (eiHasRunST info)
                    && (allowSpeculate || eiSpecSafe info)
             in if isClosed
                  then pure (mkIndex (mkFor SIxUnit 0 expr) (RIxConst 0 SIxUnit))
                  else pure expr
          -- Never hoist out of EIf branches or EGuardedAffine body
          EIf _ c t f -> (\c' -> mkIf c' t f) <$> go c
          EGuardedAffine {} -> pure expr
          ELet _ v rhs body -> mkLet v <$> go rhs <*> go body
          EUnOp _ op x -> mkUnOp op <$> go x
          EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
          ECmp _ op x y -> mkCmp op <$> go x <*> go y
          ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
          ECast _ x -> mkCast <$> go x
          ERealPart _ x -> mkRealPart <$> go x
          EImagPart _ x -> mkImagPart <$> go x
          EMkComplex _ r i -> mkMkComplex <$> go r <*> go i
          EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go x
          EScalarPrim _ spec args -> mkScalarPrim spec <$> goH args
          other -> pure other

    goH :: HExprArgs ts -> CSEM (HExprArgs ts)
    goH HANil = pure HANil
    goH (HACons e rest) = HACons <$> go e <*> goH rest

-- | Hoist unconditionally-executed, loop-invariant inner 'EReduce' and
-- expensive scalar expressions (transcendentals, divisions, invariant 'EIndex'
-- loads) out of an enclosing 'EReduce' body (memoized per digest in @O(|V| + |E|)@).
hoistInvariantReduces ::
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  RawExpr a ->
  CSEM (RawExpr a, [LetBinding])
hoistInvariantReduces allowSpeculate initForbIx initForbSc root = do
  (res, (_, _, revHoists)) <- go initForbIx initForbSc root (Map.empty, Map.empty, [])
  pure (res, revHoists)
  where
    go ::
      forall b.
      IS.IntSet ->
      IS.IntSet ->
      RawExpr b ->
      (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]) ->
      CSEM (RawExpr b, (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]))
    go forbIx forbSc expr st@(memoMap, hoistedMap, revHoists) = withExprScalar expr $ do
      let dig = rawExprDigest expr
          mKey = (dig, forbIx, forbSc)
      case Map.lookup mKey memoMap of
        Just (CSEExprBox (cached :: RawExpr c))
          | Just Refl <- eqT @b @c -> pure (cached, st)
        _ -> do
          info <- getExprInfo expr
          let invariant =
                IS.disjoint (eiFreeIx info) forbIx
                  && IS.disjoint (eiFreeSc info) forbSc
                  && IS.null (eiReadRefs info)
                  && IS.null (eiReadMTabs info)
                  && not (eiHasRunST info)
                  && (allowSpeculate || eiSpecSafe info)
          if isWorthHoisting expr && invariant
            then case Map.lookup dig hoistedMap of
              Just (CSEExprBox (vRef :: RawExpr c))
                | Just Refl <- eqT @b @c -> pure (vRef, st)
              _ -> do
                vid <- allocFreshVar
                let vRef = mkScalarVar vid ("licm_" <> Text.pack (show vid))
                    st' = (Map.insert mKey (CSEExprBox vRef) memoMap, Map.insert dig (CSEExprBox vRef) hoistedMap, LetBinding vid expr : revHoists)
                pure (vRef, st')
            else do
              (res, (memo1, hoist1, rev1)) <- case expr of
                EReduce _ mon sh v body -> do
                  (body', st') <- go (IS.insert v forbIx) forbSc body st
                  pure (mkReduce mon sh v body', st')
                -- Never hoist out of conditional EIf branches or EGuardedAffine body!
                EIf _ c t f -> do
                  (c', st1) <- go forbIx forbSc c st
                  pure (mkIf c' t f, st1)
                EGuardedAffine _ aff ix dv body -> do
                  (ix', st1) <- goIx forbIx forbSc ix st
                  pure (mkGuardedAffine aff ix' dv body, st1)
                ELet _ v rhs body -> do
                  (rhs', st1) <- go forbIx forbSc rhs st
                  (body', st2) <- go forbIx (IS.insert v forbSc) body st1
                  pure (mkLet v rhs' body', st2)
                EOrd _ ix -> do
                  (ix', st1) <- goIx forbIx forbSc ix st
                  pure (mkOrd ix', st1)
                EUnOp _ op x -> do
                  (x', st1) <- go forbIx forbSc x st
                  pure (mkUnOp op x', st1)
                EBinOp _ op x y -> do
                  (x', st1) <- go forbIx forbSc x st
                  (y', st2) <- go forbIx forbSc y st1
                  pure (mkBinOp op x' y', st2)
                ECmp _ op x y -> do
                  (x', st1) <- go forbIx forbSc x st
                  (y', st2) <- go forbIx forbSc y st1
                  pure (mkCmp op x' y', st2)
                ESelect _ c t f -> do
                  (c', st1) <- go forbIx forbSc c st
                  (t', st2) <- go forbIx forbSc t st1
                  (f', st3) <- go forbIx forbSc f st2
                  pure (mkSelect c' t' f', st3)
                ECast _ x -> do
                  (x', st1) <- go forbIx forbSc x st
                  pure (mkCast x', st1)
                ERealPart _ x -> do
                  (x', st1) <- go forbIx forbSc x st
                  pure (mkRealPart x', st1)
                EImagPart _ x -> do
                  (x', st1) <- go forbIx forbSc x st
                  pure (mkImagPart x', st1)
                EMkComplex _ r i -> do
                  (r', st1) <- go forbIx forbSc r st
                  (i', st2) <- go forbIx forbSc i st1
                  pure (mkMkComplex r' i', st2)
                EIndex _ n ix -> do
                  (ix', st1) <- goIx forbIx forbSc ix st
                  pure (mkIndex n ix', st1)
                EScalarPrim _ spec args -> do
                  (args', st1) <- goH forbIx forbSc args st
                  pure (mkScalarPrim spec args', st1)
                EAnnotate _ attrs x -> do
                  (x', st1) <- go forbIx forbSc x st
                  pure (mkAnnotateExpr attrs x', st1)
                EReadMTab _ tid sh ix -> do
                  (ix', st1) <- goIx forbIx forbSc ix st
                  pure (mkReadMTab tid sh ix', st1)
                _ -> pure (expr, st)
              withExprScalar res $
                pure (res, (Map.insert mKey (CSEExprBox res) memo1, hoist1, rev1))

    goIx ::
      IS.IntSet ->
      IS.IntSet ->
      IxExpr k ->
      (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]) ->
      CSEM (IxExpr k, (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]))
    goIx forbIx forbSc ix st = case ix of
      RIxPair a b -> do
        (a', st1) <- goIx forbIx forbSc a st
        (b', st2) <- goIx forbIx forbSc b st1
        pure (RIxPair a' b', st2)
      RIxFst p -> do
        (p', st1) <- goIx forbIx forbSc p st
        pure (RIxFst p', st1)
      RIxSnd p -> do
        (p', st1) <- goIx forbIx forbSc p st
        pure (RIxSnd p', st1)
      RIxInL sb a -> do
        (a', st1) <- goIx forbIx forbSc a st
        pure (RIxInL sb a', st1)
      RIxInR sa b -> do
        (b', st1) <- goIx forbIx forbSc b st
        pure (RIxInR sa b', st1)
      RIxTag p a -> do
        (a', st1) <- goIx forbIx forbSc a st
        pure (RIxTag p a', st1)
      RIxUntag a -> do
        (a', st1) <- goIx forbIx forbSc a st
        pure (RIxUntag a', st1)
      RIxApplyIso iso a -> do
        (a', st1) <- goIx forbIx forbSc a st
        pure (RIxApplyIso iso a', st1)
      RIxApplyPrism pr a -> do
        (a', st1) <- goIx forbIx forbSc a st
        pure (RIxApplyPrism pr a', st1)
      RIxFromOrd s e -> do
        (e', st1) <- go forbIx forbSc e st
        pure (RIxFromOrd s e', st1)
      other -> pure (other, st)

    goH ::
      IS.IntSet ->
      IS.IntSet ->
      HExprArgs ts ->
      (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]) ->
      CSEM (HExprArgs ts, (Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [LetBinding]))
    goH _ _ HANil st = pure (HANil, st)
    goH forbIx forbSc (HACons e rest) st = do
      (e', st1) <- go forbIx forbSc e st
      (rest', st2) <- goH forbIx forbSc rest st1
      pure (HACons e' rest', st2)

--------------------------------------------------------------------------------
-- 6. TensorST Statement CSE & Loop-Invariant Reduction Hoisting (LICM)
--------------------------------------------------------------------------------

data STWrites = STWrites
  { stWrittenRefs :: !IS.IntSet,
    stLocalRefs :: !IS.IntSet,
    stWrittenMTabs :: !IS.IntSet,
    stLocalMTabs :: !IS.IntSet
  }

emptySTWrites :: STWrites
emptySTWrites = STWrites IS.empty IS.empty IS.empty IS.empty

mergeSTWrites :: STWrites -> STWrites -> STWrites
mergeSTWrites a b =
  STWrites
    { stWrittenRefs = IS.union (stWrittenRefs a) (stWrittenRefs b),
      stLocalRefs = IS.union (stLocalRefs a) (stLocalRefs b),
      stWrittenMTabs = IS.union (stWrittenMTabs a) (stWrittenMTabs b),
      stLocalMTabs = IS.union (stLocalMTabs a) (stLocalMTabs b)
    }

collectSTWrites :: [STStmt] -> STWrites
collectSTWrites = foldl (\acc stm -> mergeSTWrites acc (go stm)) emptySTWrites
  where
    go = \case
      STNewRef rid _ -> emptySTWrites {stLocalRefs = IS.singleton rid}
      STWriteRef rid _ -> emptySTWrites {stWrittenRefs = IS.singleton rid}
      STNewMTab tid _ _ -> emptySTWrites {stLocalMTabs = IS.singleton tid}
      STWriteMTab tid _ _ _ -> emptySTWrites {stWrittenMTabs = IS.singleton tid}
      STFor _ _ b -> collectSTWrites b
      STWhile _ b -> collectSTWrites b
      STWhen _ b -> collectSTWrites b
      STParFor _ _ b -> collectSTWrites b
      STReduce _ _ _ _ rid -> emptySTWrites {stWrittenRefs = IS.singleton rid}
      STContractUpdate _ _ _ _ sC _ -> emptySTWrites {stWrittenMTabs = IS.singleton (smsTabId sC)}

data AvailRef = AvailRef
  { arRefId :: !Int,
    _arExpr :: !CSEExprBox,
    arReadRefs :: !IS.IntSet,
    arReadMTabs :: !IS.IntSet
  }

invalidateAvail :: STWrites -> Map.Map Digest AvailRef -> Map.Map Digest AvailRef
invalidateAvail w =
  Map.filter $ \ar ->
    not (IS.member (arRefId ar) (stWrittenRefs w))
      && IS.disjoint (arReadRefs ar) (stWrittenRefs w)
      && IS.disjoint (arReadMTabs ar) (stWrittenMTabs w)

-- | CSE and hoist loop-invariant reductions across an entire 'STProgram'.
cseSTProg :: Int -> [STStmt] -> Maybe (RawExpr a) -> CSEM ([STStmt], Maybe (RawExpr a))
cseSTProg startSTId stms mRes = do
  (stms', (nextId1, availEnd)) <- cseSTBlock stms (startSTId, Map.empty)
  mRes' <- case mRes of
    Nothing -> pure Nothing
    Just r -> do
      let rSub = substAvailInExpr availEnd r
      Just <$> cseExprScope rSub
  let _ = nextId1
  pure (stms', mRes')

-- | Process a flat block of 'STStmt's:
--   1. Substitute previously hoisted/available invariant reductions in straight-line statements.
--   2. Recursively process 'STFor'/'STWhile'/'STWhen' bodies and hoist invariant
--      'EReduce's (and invariant 'STNewRef's containing 'EReduce's) before loops.
--   3. Run 'cseExprScope' on every expression.
cseSTBlock ::
  [STStmt] ->
  (Int, Map.Map Digest AvailRef) ->
  CSEM ([STStmt], (Int, Map.Map Digest AvailRef))
cseSTBlock [] st = pure ([], st)
cseSTBlock (stm : rest) (nextId0, avail0) = do
  (emitted, (nextId1, avail1)) <- case stm of
    STNewRef rid e -> do
      let eSub = substAvailInExpr avail0 e
      e' <- cseExprScope eSub
      info <- getExprInfo e'
      let avail' =
            if eiHasReduce info && not (eiHasRunST info) && IS.null (eiFreeSc info)
              then
                Map.insert
                  (rawExprDigest e)
                  (AvailRef rid (CSEExprBox (mkReadSTRef rid `asTypeOf` e')) (eiReadRefs info) (eiReadMTabs info))
                  ( Map.insert
                      (rawExprDigest e')
                      (AvailRef rid (CSEExprBox (mkReadSTRef rid `asTypeOf` e')) (eiReadRefs info) (eiReadMTabs info))
                      avail0
                  )
              else avail0
      pure ([STNewRef rid e'], (nextId0, avail'))
    STWriteRef rid e -> do
      let eSub = substAvailInExpr avail0 e
      e' <- cseExprScope eSub
      let avail' = invalidateAvail (emptySTWrites {stWrittenRefs = IS.singleton rid}) avail0
      pure ([STWriteRef rid e'], (nextId0, avail'))
    STNewMTab tid sh n -> do
      n' <- cseNodeM n
      pure ([STNewMTab tid sh n'], (nextId0, avail0))
    STWriteMTab tid sh ix e -> do
      let ixSub = substAvailInIx avail0 ix
          eSub = substAvailInExpr avail0 e
      ix' <- cseIxInOuter ixSub
      e' <- cseExprScope eSub
      let avail' = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton tid}) avail0
      pure ([STWriteMTab tid sh ix' e'], (nextId0, avail'))
    STWhen c body -> do
      let cSub = substAvailInExpr avail0 c
      c' <- cseExprScope cSub
      let w = collectSTWrites body
      (body', (nextId1', _)) <- cseSTBlock body (nextId0, avail0)
      let avail' = invalidateAvail w avail0
      pure ([STWhen c' body'], (nextId1', avail'))
    STFor sh v body -> do
      let w = collectSTWrites body
          forbRefs = IS.union (stWrittenRefs w) (stLocalRefs w)
          forbMTabs = IS.union (stWrittenMTabs w) (stLocalMTabs w)
          nonEmpty = case sixStaticSize sh of
            Just n -> n > 0
            Nothing -> False
      -- First hoist invariant EReduce expressions directly out of the STFor body.
      -- For dynamic shapes (`not nonEmpty`), we still allow hoisting and wrap
      -- non-speculation-safe hoisted statements + the loop in `STWhen (size > 0)`
      -- so zero-length loops never speculate while non-empty loops avoid O(N^2).
      (bodyHoisted, hoistedStms1, nextId1') <-
        hoistSTLoopReduces True (IS.singleton v) forbRefs forbMTabs body nextId0
      (hoistedProc1, (nextId1b', availAfter1)) <- cseSTBlock hoistedStms1 (nextId1', avail0)
      let availForBody = invalidateAvail w availAfter1
      -- Recursively CSE the loop body with loop-invariant AvailRefs in scope.
      (bodyCSE, (nextId2', _)) <- cseSTBlock bodyHoisted (nextId1b', availForBody)
      -- Also hoist any invariant STNewRef (containing an EReduce) emitted at the
      -- top of bodyCSE out before STFor.
      let w2 = collectSTWrites bodyCSE
          forbRefs2 = IS.union (stWrittenRefs w2) (stLocalRefs w2)
          forbMTabs2 = IS.union (stWrittenMTabs w2) (stLocalMTabs w2)
      (hoistedStms2, bodyFinal) <-
        hoistInvariantNewRefs True (IS.singleton v) (stWrittenRefs w2) forbRefs2 forbMTabs2 bodyCSE
      (hoistedProc2, (nextId3', availAfterHoist)) <- cseSTBlock hoistedStms2 (nextId2', availAfter1)
      let hoistedProcessed = hoistedProc1 <> hoistedProc2
      allSpecSafe <- stmsSpecSafe hoistedProcessed
      if nonEmpty || null hoistedProcessed || allSpecSafe
        then do
          let avail' = invalidateAvail w2 availAfterHoist
          pure (hoistedProcessed <> [STFor sh v bodyFinal], (nextId3', avail'))
        else do
          let guardCond = mkCmp CGt (mkShapeSize sh) (mkLit (0 :: Int64))
              avail' = invalidateAvail w2 avail0
          pure ([STWhen guardCond (hoistedProcessed <> [STFor sh v bodyFinal])], (nextId3', avail'))
    STWhile c body -> do
      let w = collectSTWrites body
          forbRefs = IS.union (stWrittenRefs w) (stLocalRefs w)
          forbMTabs = IS.union (stWrittenMTabs w) (stLocalMTabs w)
      -- Hoist invariant EReduce expressions out of STWhile. If any hoisted
      -- expression is not speculation-safe, guard `hoisted <> [STWhile ...]`
      -- with `STWhen c'` so 0-trip while loops never speculate.
      (bodyHoisted, hoistedStms1, nextId1') <-
        hoistSTLoopReduces True IS.empty forbRefs forbMTabs body nextId0
      -- `c'` is evaluated before any hoisted statements (both as the optional
      -- `STWhen c'` guard and as the `STWhile` condition), so substitute using
      -- `avail0` only.
      c' <- cseExprScope (substAvailInExpr avail0 c)
      (hoistedProc1, (nextId1b', availAfter1)) <- cseSTBlock hoistedStms1 (nextId1', avail0)
      let availForBody = invalidateAvail w availAfter1
      (bodyCSE, (nextId2', _)) <- cseSTBlock bodyHoisted (nextId1b', availForBody)
      let w2 = collectSTWrites bodyCSE
          forbRefs2 = IS.union (stWrittenRefs w2) (stLocalRefs w2)
          forbMTabs2 = IS.union (stWrittenMTabs w2) (stLocalMTabs w2)
      (hoistedStms2, bodyFinal) <-
        hoistInvariantNewRefs True IS.empty (stWrittenRefs w2) forbRefs2 forbMTabs2 bodyCSE
      (hoistedProc2, (nextId3', availAfterHoist)) <- cseSTBlock hoistedStms2 (nextId2', availAfter1)
      let hoistedProcessed = hoistedProc1 <> hoistedProc2
      allSpecSafe <- stmsSpecSafe hoistedProcessed
      if null hoistedProcessed || allSpecSafe
        then do
          let avail' = invalidateAvail w2 availAfterHoist
          pure (hoistedProcessed <> [STWhile c' bodyFinal], (nextId3', avail'))
        else do
          let avail' = invalidateAvail w2 avail0
          pure ([STWhen c' (hoistedProcessed <> [STWhile c' bodyFinal])], (nextId3', avail'))
    STParFor sh v body -> do
      let w = collectSTWrites body
      (bodyCSE, (nextId1', _)) <- cseSTBlock body (nextId0, Map.empty)
      let avail' = invalidateAvail w avail0
      pure ([STParFor sh v bodyCSE], (nextId1', avail'))
    STReduce m sh v body rid -> do
      body' <- cseExprScope body
      let avail' = invalidateAvail (emptySTWrites {stWrittenRefs = IS.singleton rid}) avail0
      pure ([STReduce (cseMonoidSpec m) sh v body' rid], (nextId0, avail'))
    STContractUpdate sr mode sA sB sC tri -> do
      let cseSl s =
            STMTabSlice (smsTabId s)
              <$> cseExprScope (substAvailInExpr avail0 (smsRowOff s))
              <*> cseExprScope (substAvailInExpr avail0 (smsColOff s))
              <*> cseExprScope (substAvailInExpr avail0 (smsRows s))
              <*> cseExprScope (substAvailInExpr avail0 (smsCols s))
              <*> cseExprScope (substAvailInExpr avail0 (smsRowStride s))
              <*> pure (smsOp s)
      sA' <- cseSl sA
      sB' <- cseSl sB
      sC' <- cseSl sC
      let avail' = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (smsTabId sC)}) avail0
      pure ([STContractUpdate sr mode sA' sB' sC' tri], (nextId0, avail'))
  (rest', stFinal) <- cseSTBlock rest (nextId1, avail1)
  pure (emitted <> rest', stFinal)

-- | Replace any subexpression whose Merkle digest is already held in an
-- immutable 'AvailRef' with 'EReadSTRef' (memoized in @O(|V| + |E|)@).
substAvailInExpr :: forall a. Map.Map Digest AvailRef -> RawExpr a -> RawExpr a
substAvailInExpr avail
  | Map.null avail = id
  | otherwise = \root -> evalState (go root) Map.empty
  where
    go :: forall b. RawExpr b -> State (Map.Map Digest CSEExprBox) (RawExpr b)
    go expr = withExprScalar expr $ do
      let dig = rawExprDigest expr
      case Map.lookup dig avail of
        Just (AvailRef _ (CSEExprBox (refE :: RawExpr c)) _ _)
          | Just Refl <- eqT @b @c -> pure refE
        _ -> do
          mHit <- gets (Map.lookup dig)
          case mHit of
            Just (CSEExprBox (cached :: RawExpr c))
              | Just Refl <- eqT @b @c -> pure cached
            _ -> do
              res <- case expr of
                EOrd _ ix -> mkOrd <$> goIx ix
                EUnOp _ op x -> mkUnOp op <$> go x
                EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
                ECmp _ op x y -> mkCmp op <$> go x <*> go y
                ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
                EIf _ c t f -> mkIf <$> go c <*> go t <*> go f
                ELet _ v rhs body -> mkLet v <$> go rhs <*> go body
                ECast _ x -> mkCast <$> go x
                ERealPart _ x -> mkRealPart <$> go x
                EImagPart _ x -> mkImagPart <$> go x
                EMkComplex _ r i -> mkMkComplex <$> go r <*> go i
                EIndex _ n ix -> mkIndex n <$> goIx ix
                EReduce _ mon sh v body -> mkReduce mon sh v <$> go body
                EScalarPrim _ spec args -> mkScalarPrim spec <$> goH args
                EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go x
                EReadMTab _ tid sh ix -> mkReadMTab tid sh <$> goIx ix
                EGuardedAffine _ aff ix dv body -> mkGuardedAffine aff <$> goIx ix <*> pure dv <*> go body
                other -> pure other
              withExprScalar res $ modify' (Map.insert dig (CSEExprBox res))
              pure res

    goIx :: IxExpr m -> State (Map.Map Digest CSEExprBox) (IxExpr m)
    goIx = \case
      RIxPair a b -> RIxPair <$> goIx a <*> goIx b
      RIxFst p -> RIxFst <$> goIx p
      RIxSnd p -> RIxSnd <$> goIx p
      RIxInL sb a -> RIxInL sb <$> goIx a
      RIxInR sa b -> RIxInR sa <$> goIx b
      RIxTag p a -> RIxTag p <$> goIx a
      RIxUntag a -> RIxUntag <$> goIx a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIx a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
      RIxFromOrd s e -> RIxFromOrd s <$> go e
      other -> pure other

    goH :: HExprArgs ts -> State (Map.Map Digest CSEExprBox) (HExprArgs ts)
    goH HANil = pure HANil
    goH (HACons e rest) = HACons <$> go e <*> goH rest

substAvailInIx :: Map.Map Digest AvailRef -> IxExpr k -> IxExpr k
substAvailInIx avail
  | Map.null avail = id
  | otherwise = go
  where
    go :: IxExpr m -> IxExpr m
    go = \case
      RIxPair a b -> RIxPair (go a) (go b)
      RIxFst p -> RIxFst (go p)
      RIxSnd p -> RIxSnd (go p)
      RIxInL sb a -> RIxInL sb (go a)
      RIxInR sa b -> RIxInR sa (go b)
      RIxTag p a -> RIxTag p (go a)
      RIxUntag a -> RIxUntag (go a)
      RIxApplyIso iso a -> RIxApplyIso iso (go a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (go a)
      RIxFromOrd s e -> RIxFromOrd s (substAvailInExpr avail e)
      other -> other

-- | Return 'True' iff every hoisted statement is an 'STNewRef' whose RHS is
-- speculation-safe (can be evaluated even if a loop executes 0 iterations).
stmsSpecSafe :: [STStmt] -> CSEM Bool
stmsSpecSafe [] = pure True
stmsSpecSafe (STNewRef _ e : ss) = do
  info <- getExprInfo e
  if eiSpecSafe info then stmsSpecSafe ss else pure False
stmsSpecSafe (_ : _) = pure False

-- | Hoist loop-invariant 'STNewRef' statements (containing an 'EReduce') from
-- the top-level of a loop body to before the loop.
hoistInvariantNewRefs ::
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  [STStmt] ->
  CSEM ([STStmt], [STStmt])
hoistInvariantNewRefs allowSpeculate forbIx writtenRefs forbRefs forbMTabs stms =
  go stms
  where
    go [] = pure ([], [])
    go (s@(STNewRef rid rhs) : rest) = do
      info <- getExprInfo rhs
      let canHoist =
            eiHasReduce info
              && not (IS.member rid writtenRefs)
              && IS.disjoint (eiFreeIx info) forbIx
              && IS.null (eiFreeSc info)
              && IS.disjoint (eiReadRefs info) forbRefs
              && IS.disjoint (eiReadMTabs info) forbMTabs
              && not (eiHasRunST info)
              && (allowSpeculate || eiSpecSafe info)
      (hs, ks) <- go rest
      if canHoist
        then pure (s : hs, ks)
        else pure (hs, s : ks)
    go (s : rest) = do
      (hs, ks) <- go rest
      pure (hs, s : ks)

-- | Hoist unconditionally-executed, loop-invariant 'EReduce' subexpressions
-- inside an 'STFor' or 'STWhile' body into fresh 'STNewRef' statements emitted
-- before the loop (memoized in @O(|V| + |E|)@).
hoistSTLoopReduces ::
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  [STStmt] ->
  Int ->
  CSEM ([STStmt], [STStmt], Int)
hoistSTLoopReduces allowSpeculate initForbIx forbRefs forbMTabs stms startId = do
  (stms', (nextId', _, _, revHoisted)) <- goStmts allowSpeculate initForbIx stms (startId, Map.empty, Map.empty, [])
  pure (stms', reverse revHoisted, nextId')
  where
    goStmts _ _ [] st = pure ([], st)
    goStmts curSpec forbIx (s : ss) st = do
      (s', st1) <- goStmt curSpec forbIx s st
      (ss', st2) <- goStmts curSpec forbIx ss st1
      pure (s' : ss', st2)

    goStmt curSpec forbIx stm st = case stm of
      STNewRef rid e -> do
        (e', st1) <- goExpr curSpec forbIx IS.empty e st
        pure (STNewRef rid e', st1)
      STWriteRef rid e -> do
        (e', st1) <- goExpr curSpec forbIx IS.empty e st
        pure (STWriteRef rid e', st1)
      STNewMTab {} -> pure (stm, st)
      STWriteMTab tid sh ix e -> do
        (ix', st1) <- goIx curSpec forbIx IS.empty ix st
        (e', st2) <- goExpr curSpec forbIx IS.empty e st1
        pure (STWriteMTab tid sh ix' e', st2)
      -- Do not hoist out of conditional STWhen body (cond itself is unconditional).
      STWhen c b -> do
        (c', st1) <- goExpr curSpec forbIx IS.empty c st
        pure (STWhen c' b, st1)
      -- Nested STFor: always safe to descend with narrowed speculation flag
      -- (`curSpec && innerNonEmpty`), since `goExpr` enforces `eiSpecSafe` when False.
      STFor sh v b -> do
        let innerNonEmpty = case sixStaticSize sh of
              Just n -> n > 0
              Nothing -> False
        (b', st1) <- goStmts (curSpec && innerNonEmpty) (IS.insert v forbIx) b st
        pure (STFor sh v b', st1)
      -- Nested STWhile: condition is unconditional; body may execute 0 times.
      STWhile c b -> do
        (c', st1) <- goExpr curSpec forbIx IS.empty c st
        pure (STWhile c' b, st1)
      STParFor {} -> pure (stm, st)
      STReduce {} -> pure (stm, st)
      STContractUpdate {} -> pure (stm, st)

    goExpr ::
      forall b.
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr b ->
      (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]) ->
      CSEM (RawExpr b, (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]))
    goExpr curSpec forbIx forbSc expr st@(nextId, memoMap, hoistedMap, revStms) = withExprScalar expr $ do
      let dig = rawExprDigest expr
          mKey = (dig, forbIx, forbSc)
      case Map.lookup mKey memoMap of
        Just (CSEExprBox (cached :: RawExpr c))
          | Just Refl <- eqT @b @c -> pure (cached, st)
        _ -> do
          info <- getExprInfo expr
          let invariant =
                IS.disjoint (eiFreeIx info) forbIx
                  && IS.disjoint (eiFreeSc info) forbSc
                  && IS.disjoint (eiReadRefs info) forbRefs
                  && IS.disjoint (eiReadMTabs info) forbMTabs
                  && not (eiHasRunST info)
                  && (curSpec || eiSpecSafe info)
          if isWorthHoisting expr && invariant
            then case Map.lookup dig hoistedMap of
              Just (CSEExprBox (refE :: RawExpr c))
                | Just Refl <- eqT @b @c -> pure (refE, st)
              _ -> do
                let rid = nextId
                    refE = mkReadSTRef rid `asTypeOf` expr
                    st' =
                      ( nextId + 1,
                        Map.insert mKey (CSEExprBox refE) memoMap,
                        Map.insert dig (CSEExprBox refE) hoistedMap,
                        STNewRef rid expr : revStms
                      )
                pure (refE, st')
            else do
              (res, (nextId1, memo1, hoist1, rev1)) <- case expr of
                EReduce _ mon sh v body -> do
                  (body', st') <- goExpr curSpec (IS.insert v forbIx) forbSc body st
                  pure (mkReduce mon sh v body', st')
                -- Never hoist out of EIf branches or EGuardedAffine body!
                EIf _ c t f -> do
                  (c', st1) <- goExpr curSpec forbIx forbSc c st
                  pure (mkIf c' t f, st1)
                EGuardedAffine _ aff ix dv body -> do
                  (ix', st1) <- goIx curSpec forbIx forbSc ix st
                  pure (mkGuardedAffine aff ix' dv body, st1)
                ELet _ v rhs body -> do
                  (rhs', st1) <- goExpr curSpec forbIx forbSc rhs st
                  (body', st2) <- goExpr curSpec forbIx (IS.insert v forbSc) body st1
                  pure (mkLet v rhs' body', st2)
                EOrd _ ix -> do
                  (ix', st1) <- goIx curSpec forbIx forbSc ix st
                  pure (mkOrd ix', st1)
                EUnOp _ op x -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  pure (mkUnOp op x', st1)
                EBinOp _ op x y -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  (y', st2) <- goExpr curSpec forbIx forbSc y st1
                  pure (mkBinOp op x' y', st2)
                ECmp _ op x y -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  (y', st2) <- goExpr curSpec forbIx forbSc y st1
                  pure (mkCmp op x' y', st2)
                ESelect _ c t f -> do
                  (c', st1) <- goExpr curSpec forbIx forbSc c st
                  (t', st2) <- goExpr curSpec forbIx forbSc t st1
                  (f', st3) <- goExpr curSpec forbIx forbSc f st2
                  pure (mkSelect c' t' f', st3)
                ECast _ x -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  pure (mkCast x', st1)
                ERealPart _ x -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  pure (mkRealPart x', st1)
                EImagPart _ x -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  pure (mkImagPart x', st1)
                EMkComplex _ r i -> do
                  (r', st1) <- goExpr curSpec forbIx forbSc r st
                  (i', st2) <- goExpr curSpec forbIx forbSc i st1
                  pure (mkMkComplex r' i', st2)
                EIndex _ n ix -> do
                  (ix', st1) <- goIx curSpec forbIx forbSc ix st
                  pure (mkIndex n ix', st1)
                EScalarPrim _ spec args -> do
                  (args', st1) <- goH curSpec forbIx forbSc args st
                  pure (mkScalarPrim spec args', st1)
                EAnnotate _ attrs x -> do
                  (x', st1) <- goExpr curSpec forbIx forbSc x st
                  pure (mkAnnotateExpr attrs x', st1)
                EReadMTab _ tid sh ix -> do
                  (ix', st1) <- goIx curSpec forbIx forbSc ix st
                  pure (mkReadMTab tid sh ix', st1)
                _ -> pure (expr, st)
              withExprScalar res $
                pure (res, (nextId1, Map.insert mKey (CSEExprBox res) memo1, hoist1, rev1))

    goIx ::
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      IxExpr k ->
      (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]) ->
      CSEM (IxExpr k, (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]))
    goIx curSpec forbIx forbSc ix st = case ix of
      RIxPair a b -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        (b', st2) <- goIx curSpec forbIx forbSc b st1
        pure (RIxPair a' b', st2)
      RIxFst p -> do
        (p', st1) <- goIx curSpec forbIx forbSc p st
        pure (RIxFst p', st1)
      RIxSnd p -> do
        (p', st1) <- goIx curSpec forbIx forbSc p st
        pure (RIxSnd p', st1)
      RIxInL sb a -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        pure (RIxInL sb a', st1)
      RIxInR sa b -> do
        (b', st1) <- goIx curSpec forbIx forbSc b st
        pure (RIxInR sa b', st1)
      RIxTag p a -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        pure (RIxTag p a', st1)
      RIxUntag a -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        pure (RIxUntag a', st1)
      RIxApplyIso iso a -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        pure (RIxApplyIso iso a', st1)
      RIxApplyPrism pr a -> do
        (a', st1) <- goIx curSpec forbIx forbSc a st
        pure (RIxApplyPrism pr a', st1)
      RIxFromOrd s e -> do
        (e', st1) <- goExpr curSpec forbIx forbSc e st
        pure (RIxFromOrd s e', st1)
      other -> pure (other, st)

    goH ::
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      HExprArgs ts ->
      (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]) ->
      CSEM (HExprArgs ts, (Int, Map.Map (Digest, IS.IntSet, IS.IntSet) CSEExprBox, Map.Map Digest CSEExprBox, [STStmt]))
    goH _ _ _ HANil st = pure (HANil, st)
    goH curSpec forbIx forbSc (HACons e rest) st = do
      (e', st1) <- goExpr curSpec forbIx forbSc e st
      (rest', st2) <- goH curSpec forbIx forbSc rest st1
      pure (HACons e' rest', st2)
