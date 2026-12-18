{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Automatic scalar Common Subexpression Elimination (CSE) and Loop-Invariant
-- Code Motion (LICM) for Foil-scoped @Janus.Tensor@ IR graphs.
--
-- Combined with automatic closed-table sharing ('forIx' / 'fromNode') and
-- heap-sharing-preserving 'ExprConst', this pass eliminates the need for manual
-- 'letExpr', 'letTab', or manual 'TRef' reduction-hoisting in user code:
--
-- 1. **DAG-edge-counted scalar CSE ('ELet' insertion)**: within every
--    straight-line scalar scope, any non-trivial subexpression referenced by
--    @>= 2@ parent edges in the Merkle DAG is bound once via 'ELet' in
--    topological (children-before-parents) order, running in strict
--    @O(|V| + |E|)@ time with Foil-scoped fresh 'NameBinder' allocation.
-- 2. **Short-circuit & guard safety**: never hoists subexpressions out of
--    'EIf' branches or 'EGuardedAffine' bodies, nor unsafe/memory/control ops
--    out of 'ESelect', preserving division-by-zero guards, @log(<=0)@ guards,
--    out-of-bounds memory guards, and AD safety.
-- 3. **Reduction & 'TensorST' LICM**: hoists loop-invariant 'EReduce'
--    subexpressions out of enclosing 'EReduce', 'NFor', 'STFor', and 'STWhile'
--    loops (eliminating accidental @O(N^2)@ nested reductions such as @argminIx@
--    or CFL @maxIx@ inside @forST_@/@whileST@) while respecting all mutable
--    'TRef'/'MTab' read/write dependencies, index/scalar binder shadowing, and
--    AD speculation safety.
-- 4. **Kiselyov Lightweight Static Guarantee ('CSEd')**: witnessed entry points
--    return an opaque 'CSEd' proof token (constructor unexported) so downstream
--    stages such as @Cluster.hs@ can statically require CSE before lowering.
module Janus.Tensor.Compile.CSE
  ( -- * Kiselyov Lightweight Static Guarantee Witness (`CSEd`)
    CSEd (unCSEd),
    cseWitness,
    cseCombine,

    -- * Existential Wrappers
    CSEAnyNode (..),
    SomeScopedExpr (..),

    -- * Witnessed Entry Points
    cseRawNodeW,
    cseMultiRawNodesW,
    cseRawExprW,
    cseRawExprShallowW,
    cseSiblingExprsW,

    -- * Unwrapped Entry Points
    cseRawNode,
    cseRawNodeStopAt,
    cseMultiRawNodes,
    cseRawExpr,
    cseRawExprShallow,
    cseMonoidSpec,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Algebra.Lattice (Join (..), Lower (..))
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    analyzeExprSummary,
    analyzeIxSummary,
    analyzeNodeSummary,
    binOpSpecSafe,
    unOpSpecSafe,
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    NameMap,
    S (..),
    Scope,
    Sinkable (..),
    VarRole (..),
    binderExt,
    binderId,
    dExtRefl,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    nameOf,
    nmEmpty,
    nmInsert,
    nmLookup,
    nmSink,
    scopeNext,
    sink,
    sinkName,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withDistinctExt,
    withFresh,
    withRefreshed,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawIxS (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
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
    mkIterate,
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
    nodeIsClosed,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedExpr,
    sinkClosedNode,
    sinkExpr,
    sinkIx,
    sinkNode,
    tryCloseExpr,
    tryCloseNode,
  )
import Janus.Tensor.Index (SIx (SIxUnit), SomeSIx (..), emptyDimEnv, eqSIx, sixStaticSize)
import Janus.Tensor.Subst
  ( Sub,
    addRenameRef,
    extendSubBinderIx,
    extendSubBinderSc,
    extendSubSubstIx,
    extendSubSubstSc,
    idSub,
    sinkSub,
    substExpr,
    substNode,
    substSTProgramExpr,
    substSTStmts,
  )
import Janus.Tensor.Types (PrimAttrMap)

--------------------------------------------------------------------------------
-- 0. Kiselyov `CSEd` Witness, Scope Helpers, & Existential Boxes
--------------------------------------------------------------------------------

-- | Kiselyov-style Lightweight Static Guarantee witness proving that a term
-- (or collection of terms) has passed through 'Janus.Tensor.Compile.CSE'.
-- The constructor 'UnsafeCSEd' is strictly unexported.
newtype CSEd a = UnsafeCSEd {unCSEd :: a}
  deriving stock (Eq, Ord, Show)

-- | Erase the payload of a 'CSEd' value into a unit proof token @CSEd ()@
-- (used to seal downstream cluster plans).
cseWitness :: CSEd a -> CSEd ()
cseWitness _ = UnsafeCSEd ()
{-# INLINE cseWitness #-}

-- | Combine two independent 'CSEd' witnesses into a joint witness.
cseCombine :: CSEd a -> CSEd b -> CSEd (a, b)
cseCombine (UnsafeCSEd a) (UnsafeCSEd b) = UnsafeCSEd (a, b)
{-# INLINE cseCombine #-}

-- | Existential wrapper for heterogeneous multi-root closed CSE
-- ('cseMultiRawNodesW' / 'cseMultiRawNodes').
data CSEAnyNode where
  CSEAnyNode :: (TensorScalar a) => !(RawNode VoidS i a) -> CSEAnyNode

-- | Existential wrapper for heterogeneous scoped expressions in a shared Foil
-- scope @n@ ('cseSiblingExprsW').
data SomeScopedExpr (n :: S) where
  SomeScopedExpr :: (TensorScalar a) => !(RawExpr n a) -> SomeScopedExpr n

-- | O(1) 'Sinkable' wrapper for 'Scope'.
newtype ScopeS (n :: S) = ScopeS {unScopeS :: Scope n}

instance Sinkable ScopeS where
  sinkabilityProof _ = error "ScopeS.sinkabilityProof: use O(1) sinkScope"

sinkScope :: (DExt n l) => Scope n -> Scope l
sinkScope = unScopeS . sink . ScopeS
{-# INLINE sinkScope #-}

withExtendedScope ::
  forall r n l a.
  (Distinct n) =>
  Scope n ->
  NameBinder r n l ->
  ((Distinct l, DExt n l) => Scope l -> a) ->
  a
withExtendedScope sc b@(Binder _) k =
  withDistinctExt (binderExt b) (k (extendScope sc b))
{-# INLINE withExtendedScope #-}

maxLocalSTId :: [STStmt m] -> Int
maxLocalSTId = foldl' go (-1)
  where
    go !acc = \case
      STNewRef r _ -> max acc (nameId r)
      STWriteRef r _ -> max acc (nameId r)
      STNewMTab t _ _ -> max acc (nameId t)
      STWriteMTab t _ _ _ -> max acc (nameId t)
      STAtomicAddMTab t _ _ _ -> max acc (nameId t)
      STFor _ _ bd -> max acc (maxLocalSTId bd)
      STParFor _ _ bd -> max acc (maxLocalSTId bd)
      STWhile _ bd -> max acc (maxLocalSTId bd)
      STWhen _ bd -> max acc (maxLocalSTId bd)
      STReduce _ _ _ _ r -> max acc (nameId r)
      STContractUpdate _ _ sA sB sC _ ->
        max acc (max (nameId (smsTabId sA)) (max (nameId (smsTabId sB)) (nameId (smsTabId sC))))

-- | Obtain @(Distinct l, Scope l)@ from @(Distinct n, DExt n l)@ by advancing
-- the fresh counter past any local 'STNewRef'/'STNewMTab' IDs in @stms@.
withSTBlockScope ::
  forall n l r.
  (Distinct n, DExt n l) =>
  Scope n ->
  [STStmt l] ->
  ((Distinct l) => Scope l -> r) ->
  r
withSTBlockScope sc stms k =
  withDistinctExt (Ext @n @l) $
    let maxId = maxLocalSTId stms
        scL = unsafeAdvanceScope (sinkScope sc :: Scope l) (maxId + 1)
     in k scL
{-# INLINE withSTBlockScope #-}

data CSENodeBox (n :: S) where
  CSENodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode n j b) -> CSENodeBox n

data CSEExprBox (n :: S) where
  CSEExprBox :: (TensorScalar b) => !(RawExpr n b) -> CSEExprBox n

newtype ExprBoxMap (k :: K.Type) (n :: S) = ExprBoxMap {unExprBoxMap :: Map.Map k (CSEExprBox n)}

instance Sinkable (ExprBoxMap k) where
  sinkabilityProof _ = error "ExprBoxMap.sinkabilityProof: use O(1) sinkBoxMap"

sinkBoxMap :: (DExt n l) => Map.Map k (CSEExprBox n) -> Map.Map k (CSEExprBox l)
sinkBoxMap = unExprBoxMap . sink . ExprBoxMap
{-# INLINE sinkBoxMap #-}

data CSEMultiCallBox where
  CSEMultiCallBox :: !(STMultiCall VoidS outs) -> CSEMultiCallBox

eqSTOutSpecs :: STOutSpecs l1 os1 -> STOutSpecs l2 os2 -> Maybe (os1 :~: os2)
eqSTOutSpecs STONil STONil = Just Refl
eqSTOutSpecs (STOCons s1 _ r1) (STOCons s2 _ r2) = eqCons s1 s2 r1 r2
  where
    eqCons ::
      forall a1 a2 i1 i2 rs1 rs2 m1 m2.
      (TensorScalar a1, TensorScalar a2) =>
      SIx i1 ->
      SIx i2 ->
      STOutSpecs m1 rs1 ->
      STOutSpecs m2 rs2 ->
      Maybe (('(i1, a1) ': rs1) :~: ('(i2, a2) ': rs2))
    eqCons sh1 sh2 rest1 rest2 = do
      Refl <- eqSIx sh1 sh2
      Refl <- eqT @a1 @a2
      Refl <- eqSTOutSpecs rest1 rest2
      pure Refl
eqSTOutSpecs _ _ = Nothing

-- | Witness 'TensorScalar' from any 'RawExpr' value.
withExprScalar :: RawExpr n a -> ((TensorScalar a) => r) -> r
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
isTrivialExpr :: RawExpr n a -> Bool
isTrivialExpr = \case
  ELit {} -> True
  EScalarVar {} -> True
  EShapeSize {} -> True
  EReadSTRef {} -> True
  EOrd _ (RIxVar {}) -> True
  EOrd _ (RIxConst {}) -> True
  _ -> False

--------------------------------------------------------------------------------
-- 1. Cached `ExprSummary` Analysis (Delegating to `DagWalk`)
--------------------------------------------------------------------------------

-- | Persistent O(|V| + |E|) memoized 'ExprSummary' query backed by
-- "Janus.Tensor.Compile.DagWalk".
--
-- Preserves exact free-variable / ST-dependency tracking even for open
-- 'RawNode's captured inside 'EIndex', and marks short-circuiting control
-- guards ('EIf', 'EGuardedAffine') as non-speculation-safe.
getExprSummary :: RawExpr n a -> CSEM ExprSummary
getExprSummary expr = do
  let !dig = rawExprDigest expr
  mHit <- gets (Map.lookup dig . cgExprSummary)
  case mHit of
    Just s -> pure s
    Nothing -> do
      s <- case expr of
        ELit {} -> pure (analyzeExprSummary emptyDimEnv expr)
        EScalarVar {} -> pure (analyzeExprSummary emptyDimEnv expr)
        EShapeSize {} -> pure (analyzeExprSummary emptyDimEnv expr)
        EReadSTRef {} -> pure (analyzeExprSummary emptyDimEnv expr)
        EOrd _ ix -> pure (analyzeIxSummary emptyDimEnv ix)
        EUnOp _ op x -> do
          sx <- getExprSummary x
          pure sx {esUnsafeSpec = esUnsafeSpec sx || not (unOpSpecSafe op)}
        EBinOp _ op x y -> do
          sx <- getExprSummary x
          sy <- getExprSummary y
          let !sc = sx \/ sy
          pure sc {esUnsafeSpec = esUnsafeSpec sc || not (binOpSpecSafe op)}
        ECmp _ _ x y -> (\/) <$> getExprSummary x <*> getExprSummary y
        ESelect _ c t f -> do
          sc <- getExprSummary c
          st <- getExprSummary t
          sf <- getExprSummary f
          pure (sc \/ st \/ sf)
        EIf _ c t f -> do
          sc <- getExprSummary c
          st <- getExprSummary t
          sf <- getExprSummary f
          let !m = sc \/ st \/ sf
          pure m {esHasMemOrCtrl = True, esUnsafeSpec = True}
        ELet _ b rhs body -> do
          sr <- getExprSummary rhs
          sb <- getExprSummary body
          pure (sr \/ sb {esFreeSc = IS.delete (binderId b) (esFreeSc sb)})
        ECast _ x -> getExprSummary x
        ERealPart _ x -> getExprSummary x
        EImagPart _ x -> getExprSummary x
        EMkComplex _ r im -> (\/) <$> getExprSummary r <*> getExprSummary im
        EIndex _ node ix -> do
          let !sIx = analyzeIxSummary emptyDimEnv ix
          if nodeIsClosed node
            then pure sIx {esHasMemOrCtrl = True}
            else
              let !sNode = analyzeNodeSummary emptyDimEnv node
               in pure
                    sIx
                      { esFreeIx = IS.union (esFreeIx sIx) (esFreeIx sNode),
                        esFreeSc = IS.union (esFreeSc sIx) (esFreeSc sNode),
                        esReadRefs = IS.union (esReadRefs sIx) (esReadRefs sNode),
                        esReadMTabs = IS.union (esReadMTabs sIx) (esReadMTabs sNode),
                        esHasMemOrCtrl = True
                      }
        EReduce _ _ _ b body -> do
          sb <- getExprSummary body
          pure
            sb
              { esFreeIx = IS.delete (binderId b) (esFreeIx sb),
                esHasReduce = True,
                esHasMemOrCtrl = True
              }
        EScalarPrim _ _ args -> do
          sa <- getHExprSummary args
          pure sa {esUnsafeSpec = True}
        EAnnotate _ _ x -> getExprSummary x
        EReadMTab _ tid _ ix ->
          let !sIx = analyzeIxSummary emptyDimEnv ix
           in pure sIx {esReadMTabs = IS.insert (nameId tid) (esReadMTabs sIx), esHasMemOrCtrl = True}
        ERunSTScalar {} -> pure (analyzeExprSummary emptyDimEnv expr)
        EGuardedAffine _ _ ix b body -> do
          let !sIx = analyzeIxSummary emptyDimEnv ix
          sb <- getExprSummary body
          let !m = sIx \/ sb {esFreeIx = IS.delete (binderId b) (esFreeIx sb)}
          pure m {esHasMemOrCtrl = True, esUnsafeSpec = True}
      modify' (\st -> st {cgExprSummary = Map.insert dig s (cgExprSummary st)})
      pure s
  where
    getHExprSummary :: HExprArgs m ts -> CSEM ExprSummary
    getHExprSummary HANil = pure lowerBound
    getHExprSummary (HACons e rest) = (\/) <$> getExprSummary e <*> getHExprSummary rest

-- | Return 'True' when either branch of 'ESelect' performs a memory load,
-- control/reduction effect, or speculation-unsafe operation, meaning CSE/LICM
-- must keep both branches as separate scopes.
selectShortCircuits :: RawExpr n a -> RawExpr n a -> CSEM Bool
selectShortCircuits t f = do
  st <- getExprSummary t
  if esHasMemOrCtrl st || esUnsafeSpec st
    then pure True
    else do
      sf <- getExprSummary f
      pure (esHasMemOrCtrl sf || esUnsafeSpec sf)

--------------------------------------------------------------------------------
-- 2. Global Pass State & Public Entry Points
--------------------------------------------------------------------------------

data CSEGlobal = CSEGlobal
  { cgRecurseNodes :: !Bool,
    cgStopAtAnnotate :: !(PrimAttrMap -> Bool),
    cgNodeCache :: !(Map.Map Digest (CSENodeBox VoidS)),
    cgSTMultiCache :: !(Map.Map Digest CSEMultiCallBox),
    cgExprSummary :: !(Map.Map Digest ExprSummary)
  }

emptyCSEGlobal :: Bool -> (PrimAttrMap -> Bool) -> CSEGlobal
emptyCSEGlobal recNodes stopAt =
  CSEGlobal
    { cgRecurseNodes = recNodes,
      cgStopAtAnnotate = stopAt,
      cgNodeCache = Map.empty,
      cgSTMultiCache = Map.empty,
      cgExprSummary = Map.empty
    }

type CSEM = State CSEGlobal

-- | Run automatic scalar CSE and reduction/'TensorST' LICM across a closed
-- 'RawNode' DAG (memoized by Merkle 'Digest' in @O(|V| + |E|)@ time),
-- returning a Kiselyov 'CSEd' witness.
cseRawNodeW :: (TensorScalar a) => RawNode VoidS i a -> CSEd (RawNode VoidS i a)
cseRawNodeW root =
  UnsafeCSEd $
    evalState (cseNodeClosedM root) (emptyCSEGlobal True (const False))

-- | Convenience unwrapped wrapper around 'cseRawNodeW'.
cseRawNode :: (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
cseRawNode = unCSEd . cseRawNodeW

-- | Like 'cseRawNode', but stops descending into 'NAnnotate' nodes whose
-- attributes satisfy @stopAt@ (used by AD engines so atomic custom AD
-- primitives remain untouched opaque boundaries during differentiation).
cseRawNodeStopAt :: (TensorScalar a) => (PrimAttrMap -> Bool) -> RawNode VoidS i a -> RawNode VoidS i a
cseRawNodeStopAt stopAt root =
  evalState (cseNodeClosedM root) (emptyCSEGlobal True stopAt)

-- | Run automatic scalar CSE and reduction/'TensorST' LICM jointly across a
-- multi-output DAG (e.g. 'valueAndGrad' @[valNode, gradNode]@) sharing one
-- memo table so identical primal subgraphs produce bit-for-bit identical
-- Merkle digests across all roots.
cseMultiRawNodesW :: [CSEAnyNode] -> CSEd [CSEAnyNode]
cseMultiRawNodesW [] = UnsafeCSEd []
cseMultiRawNodesW roots =
  UnsafeCSEd $
    evalState
      (mapM (\(CSEAnyNode n) -> CSEAnyNode <$> cseNodeClosedM n) roots)
      (emptyCSEGlobal True (const False))

-- | Convenience unwrapped wrapper around 'cseMultiRawNodesW'.
cseMultiRawNodes :: [CSEAnyNode] -> [CSEAnyNode]
cseMultiRawNodes = unCSEd . cseMultiRawNodesW

-- | Run automatic scalar CSE and reduction/'TensorST' LICM on a single
-- Foil-scoped 'RawExpr', returning a Kiselyov 'CSEd' witness.
cseRawExprW :: (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> CSEd (RawExpr n a)
cseRawExprW sc expr =
  UnsafeCSEd $
    evalState (cseExprScope sc expr) (emptyCSEGlobal True (const False))

-- | Convenience unwrapped wrapper around 'cseRawExprW'.
cseRawExpr :: (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> RawExpr n a
cseRawExpr sc = unCSEd . cseRawExprW sc

-- | Run post-fusion scalar CSE & LICM on a reconstructed cluster expression
-- without mutating referenced manifest 'RawNode's (preserving buffer digests),
-- allocating fresh 'ELet' binders in Foil scope @sc@.
cseRawExprShallowW :: (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> CSEd (RawExpr n a)
cseRawExprShallowW sc expr =
  UnsafeCSEd $
    evalState (cseExprScope sc expr) (emptyCSEGlobal False (const False))

-- | Convenience unwrapped wrapper around 'cseRawExprShallowW'.
cseRawExprShallow :: (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> RawExpr n a
cseRawExprShallow sc = unCSEd . cseRawExprShallowW sc

-- | Run shallow scalar CSE & LICM on a list of sibling expressions in a shared
-- Foil scope @n@ (without mutating manifest 'RawNode's), returning a single
-- 'CSEd' witness over all sibling expressions.
cseSiblingExprsW :: (Distinct n) => Scope n -> [SomeScopedExpr n] -> CSEd [SomeScopedExpr n]
cseSiblingExprsW sc exprs =
  UnsafeCSEd $
    evalState
      (mapM (\(SomeScopedExpr e) -> SomeScopedExpr <$> cseExprScope sc e) exprs)
      (emptyCSEGlobal False (const False))

-- | Run automatic scalar CSE on a reified 'MonoidSpec' while preserving its
-- pre-classified hardware 'MonoidFastKind'.
cseMonoidSpec :: (TensorScalar a) => MonoidSpec a -> MonoidSpec a
cseMonoidSpec (MonoidSpec _ emptyE bL bR combE _ _ fk) =
  let empty' = cseRawExpr emptyScope emptyE
      comb' =
        withExtendedScope emptyScope bL $ \sc1 ->
          withExtendedScope sc1 bR $ \sc2 ->
            cseRawExpr sc2 combE
   in mkMonoidSpecWithKind fk empty' bL bR comb'

--------------------------------------------------------------------------------
-- 3. RawNode DAG Traversal
--------------------------------------------------------------------------------

cseNodeM :: forall n i a. (Distinct n, TensorScalar a) => Scope n -> RawNode n i a -> CSEM (RawNode n i a)
cseNodeM sc node = do
  recNodes <- gets cgRecurseNodes
  if not recNodes
    then pure node
    else case tryCloseNode node of
      Just closed -> sinkClosedNode <$> cseNodeClosedM closed
      Nothing -> cseNodeOpenM sc node

cseNodeClosedM :: forall i a. (TensorScalar a) => RawNode VoidS i a -> CSEM (RawNode VoidS i a)
cseNodeClosedM node = do
  recNodes <- gets cgRecurseNodes
  if not recNodes
    then pure node
    else do
      let !dig = rawNodeDigest node
          !sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . cgNodeCache)
      case mHit of
        Just (CSENodeBox sh' (n' :: RawNode VoidS j' b'))
          | Just Refl <- eqT @a @b',
            Just Refl <- eqSIx sh0 sh' ->
              pure n'
        _ -> do
          res <- case node of
            NRunSTOut _ (STMultiCall callDig stms outs) idx -> do
              mCall <- gets (Map.lookup callDig . cgSTMultiCache)
              case mCall of
                Just (CSEMultiCallBox cachedCall@(STMultiCall _ _ cachedOuts))
                  | Just Refl <- eqSTOutSpecs outs cachedOuts ->
                      pure (mkRunSTOut cachedCall idx)
                _ ->
                  withSTBlockScope emptyScope stms $ \(scL :: Scope lST) -> do
                    (stms', _) <- cseSTProg scL stms (Nothing :: Maybe (RawExpr lST Int64))
                    let !call' = mkSTMultiCall stms' outs
                    modify' (\st -> st {cgSTMultiCache = Map.insert callDig (CSEMultiCallBox call') (cgSTMultiCache st)})
                    pure (mkRunSTOut call' idx)
            _ -> cseNodeOpenM emptyScope node
          modify' (\st -> st {cgNodeCache = Map.insert dig (CSENodeBox sh0 res) (cgNodeCache st)})
          pure res

cseNodeOpenM :: forall n i a. (Distinct n, TensorScalar a) => Scope n -> RawNode n i a -> CSEM (RawNode n i a)
cseNodeOpenM sc node = case node of
  n@(NInput {}) -> pure n
  NFor _ sh b body ->
    withExtendedScope sc b $ \sc' -> do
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
          else hoistNForClosedReduces (Just (SomeSIx sh)) allowSpec body
      body2 <- cseExprScope sc' body1
      pure (mkFor sh b body2)
  NReindex _ m inner -> mkReindex m <$> cseNodeM sc inner
  NScatter _ cm si sj b dstIx valE ->
    withExtendedScope sc b $ \sc' -> do
      let allowSpec = case sixStaticSize sj of
            Just n -> n > 0
            Nothing -> False
          isScalarSh = case sj of SIxUnit -> True; _ -> False
      val1 <-
        if isScalarSh
          then pure valE
          else hoistNForClosedReduces (Just (SomeSIx sj)) allowSpec valE
      mkScatter (cseMonoidSpec cm) si sj b <$> cseIxInOuter sc' dstIx <*> cseExprScope sc' val1
  NRunAccum _ cm sh (AccumProgram stms) ->
    mkRunAccum (cseMonoidSpec cm) sh . AccumProgram <$> mapM (cseAccumStmt sc False True) stms
  NRunST _ sh (STProgram stms resId) ->
    withSTBlockScope sc stms $ \(scL :: Scope lST) -> do
      (stms', _) <- cseSTProg scL stms (Nothing :: Maybe (RawExpr lST Int64))
      pure (mkRunST sh (STProgram stms' resId))
  NRunSTOut _ (STMultiCall _ stms outs) idx ->
    withSTBlockScope sc stms $ \(scL :: Scope lST) -> do
      (stms', _) <- cseSTProg scL stms (Nothing :: Maybe (RawExpr lST Int64))
      pure (mkRunSTOut (mkSTMultiCall stms' outs) idx)
  NScan _ sh initE xs bC bX stepE -> do
    initE' <- cseExprScope sc initE
    xs' <- cseNodeM sc xs
    stepE' <-
      withExtendedScope sc bC $ \sc1 ->
        withExtendedScope sc1 bX $ \sc2 ->
          cseExprScope sc2 stepE
    pure (mkScan sh initE' xs' bC bX stepE')
  NAssocScan _ m sh xs -> mkAssocScan (cseMonoidSpec m) sh <$> cseNodeM sc xs
  NContract _ sr spec -> do
    ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> cseNodeM sc opN) (csOperands spec)
    pure (mkContract sr (spec {csOperands = ops'}))
  NKernelPrim _ call idx ->
    (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> cseHNodes sc (kcArgs call)
  NIterate _ steps ctxs st diag initN stepBody ->
    mkIterate steps
      <$> cseHNodes sc ctxs
      <*> pure st
      <*> pure diag
      <*> cseNodeM sc initN
      <*> cseNodeClosedM stepBody
  NAnnotate _ attrs inner -> do
    stopAt <- gets cgStopAtAnnotate
    if stopAt attrs
      then pure node
      else mkAnnotateNode attrs <$> cseNodeM sc inner

cseHNodes :: (Distinct n) => Scope n -> HNodeArgs n specs -> CSEM (HNodeArgs n specs)
cseHNodes _ HNNil = pure HNNil
cseHNodes sc (HNCons n rest) = HNCons <$> cseNodeM sc n <*> cseHNodes sc rest

cseIxInOuter :: (Distinct n) => Scope n -> RawIx n k -> CSEM (RawIx n k)
cseIxInOuter sc = \case
  RIxPair a b -> RIxPair <$> cseIxInOuter sc a <*> cseIxInOuter sc b
  RIxFst p -> RIxFst <$> cseIxInOuter sc p
  RIxSnd p -> RIxSnd <$> cseIxInOuter sc p
  RIxInL sb a -> RIxInL sb <$> cseIxInOuter sc a
  RIxInR sa b -> RIxInR sa <$> cseIxInOuter sc b
  RIxTag p a -> RIxTag p <$> cseIxInOuter sc a
  RIxUntag a -> RIxUntag <$> cseIxInOuter sc a
  RIxApplyIso iso a -> RIxApplyIso iso <$> cseIxInOuter sc a
  RIxApplyPrism pr a -> RIxApplyPrism pr <$> cseIxInOuter sc a
  RIxFromOrd s e -> RIxFromOrd s <$> cseExprScope sc e
  other -> pure other

cseAccumStmt :: (Distinct n, TensorScalar a) => Scope n -> Bool -> Bool -> AccumStmt n i a -> CSEM (AccumStmt n i a)
cseAccumStmt sc inLoop allowSpec = \case
  AccumWrite ix e -> do
    e1 <- if inLoop then hoistNForClosedReduces Nothing allowSpec e else pure e
    AccumWrite <$> cseIxInOuter sc ix <*> cseExprScope sc e1
  AccumParFor sh b body ->
    withExtendedScope sc b $ \sc' -> do
      let innerNonEmpty = case sixStaticSize sh of
            Just n -> n > 0
            Nothing -> False
          isScalarSh = case sh of SIxUnit -> True; _ -> False
      AccumParFor sh b <$> mapM (cseAccumStmt sc' (inLoop || not isScalarSh) (allowSpec && innerNonEmpty)) body
  AccumWhen c body -> do
    c1 <- if inLoop then hoistNForClosedReduces Nothing allowSpec c else pure c
    -- Inside a conditional AccumWhen, never speculate unsafe reductions!
    AccumWhen <$> cseExprScope sc c1 <*> mapM (cseAccumStmt sc inLoop False) body

--------------------------------------------------------------------------------
-- 4. Foil-Scoped Straight-Line Scalar CSE + EReduce LICM
--------------------------------------------------------------------------------

-- | Lightweight simultaneous renaming environment from source scope @i@ to
-- target scope @o@: O(log N) leaf lookup, O(1) sinking, and backed by a Foil
-- 'Sub i o' for rare nested 'STProgram' / open 'RawNode' substitutions.
newtype RenameMap (r :: VarRole) (i :: S) (o :: S) = RenameMap {unRenameMap :: NameMap r i (Name r o)}

instance Sinkable (RenameMap r i) where
  sinkabilityProof _ = error "RenameMap.sinkabilityProof: use O(1) sinkRenameMap"

sinkRenameMap :: (DExt o o') => RenameMap r i o -> RenameMap r i o'
sinkRenameMap = sink
{-# INLINE sinkRenameMap #-}

data RenameEnv (i :: S) (o :: S) = RenameEnv
  { rnIx :: !(RenameMap IxR i o),
    rnSc :: !(RenameMap ScR i o),
    rnSub :: !(Sub i o)
  }

instance Sinkable (RenameEnv i) where
  sinkabilityProof _ = error "RenameEnv.sinkabilityProof: use O(1) sinkRenameEnv"

sinkRenameEnv :: (DExt o o') => RenameEnv i o -> RenameEnv i o'
sinkRenameEnv = sink
{-# INLINE sinkRenameEnv #-}

idRenameEnv :: RenameEnv n n
idRenameEnv = RenameEnv (RenameMap nmEmpty) (RenameMap nmEmpty) idSub

extendRenameIx ::
  (DExt i i', DExt o o') =>
  NameBinder IxR i i' ->
  NameBinder IxR o o' ->
  RenameEnv i o ->
  RenameEnv i' o'
extendRenameIx b b' rn =
  RenameEnv
    { rnIx = RenameMap (nmInsert (nameOf b) (nameOf b') (nmSink (unRenameMap (sinkRenameMap (rnIx rn))))),
      rnSc = RenameMap (nmSink (unRenameMap (sinkRenameMap (rnSc rn)))),
      rnSub = extendSubBinderIx b b' (rnSub rn)
    }

extendRenameSc ::
  (DExt i i', DExt o o') =>
  NameBinder ScR i i' ->
  NameBinder ScR o o' ->
  RenameEnv i o ->
  RenameEnv i' o'
extendRenameSc b b' rn =
  RenameEnv
    { rnIx = RenameMap (nmSink (unRenameMap (sinkRenameMap (rnIx rn)))),
      rnSc = RenameMap (nmInsert (nameOf b) (nameOf b') (nmSink (unRenameMap (sinkRenameMap (rnSc rn))))),
      rnSub = extendSubBinderSc b b' (rnSub rn)
    }

-- | Widen source scope @i -> i'@ across an unused 'IxR' binder (used when
-- collecting loop-invariant expressions to hoist out of an enclosing binder).
widenRenameIx :: (DExt i i') => NameBinder IxR i i' -> RenameEnv i o -> RenameEnv i' o
widenRenameIx b rn =
  RenameEnv
    { rnIx = RenameMap (nmSink (unRenameMap (rnIx rn))),
      rnSc = RenameMap (nmSink (unRenameMap (rnSc rn))),
      rnSub = extendSubSubstIx b (RIxConst 0 SIxUnit) (rnSub rn)
    }

-- | Widen source scope @i -> i'@ across an unused 'ScR' binder.
widenRenameSc :: (DExt i i') => NameBinder ScR i i' -> RenameEnv i o -> RenameEnv i' o
widenRenameSc b rn =
  RenameEnv
    { rnIx = RenameMap (nmSink (unRenameMap (rnIx rn))),
      rnSc = RenameMap (nmSink (unRenameMap (rnSc rn))),
      rnSub = extendSubSubstSc b (mkLit (0 :: Int64)) (rnSub rn)
    }

lookupRenameIx :: RenameEnv i o -> Name IxR i -> Name IxR o
lookupRenameIx rn v =
  case nmLookup v (unRenameMap (rnIx rn)) of
    Just v' -> v'
    Nothing -> unsafeNameInScope (nameId v)
{-# INLINE lookupRenameIx #-}

lookupRenameSc :: RenameEnv i o -> Name ScR i -> Name ScR o
lookupRenameSc rn v =
  case nmLookup v (unRenameMap (rnSc rn)) of
    Just v' -> v'
    Nothing -> unsafeNameInScope (nameId v)
{-# INLINE lookupRenameSc #-}

-- | Dominator binding entry keyed by source expression Merkle 'Digest',
-- tracking source free variables so shadowed binders can be filtered in O(1)
-- in the unshadowed common case.
data BoundEntry (o :: S) = BoundEntry
  { beExpr :: !(CSEExprBox o),
    beSrcFreeIx :: !IS.IntSet,
    beSrcFreeSc :: !IS.IntSet
  }

data BoundMap (o :: S) = BoundMap
  { bmMap :: !(Map.Map Digest (BoundEntry o)),
    bmAllFreeIx :: !IS.IntSet,
    bmAllFreeSc :: !IS.IntSet
  }

instance Sinkable BoundMap where
  sinkabilityProof _ = error "BoundMap.sinkabilityProof: use O(1) sinkBoundMap"

sinkBoundMap :: (DExt o o') => BoundMap o -> BoundMap o'
sinkBoundMap = sink
{-# INLINE sinkBoundMap #-}

emptyBoundMap :: BoundMap o
emptyBoundMap = BoundMap Map.empty IS.empty IS.empty

insertBoundMap :: Digest -> CSEExprBox o -> IS.IntSet -> IS.IntSet -> BoundMap o -> BoundMap o
insertBoundMap dig box fIx fSc bm =
  BoundMap
    { bmMap = Map.insert dig (BoundEntry box fIx fSc) (bmMap bm),
      bmAllFreeIx = IS.union fIx (bmAllFreeIx bm),
      bmAllFreeSc = IS.union fSc (bmAllFreeSc bm)
    }

filterBoundIx :: Int -> BoundMap o -> BoundMap o
filterBoundIx ixId bm
  | not (IS.member ixId (bmAllFreeIx bm)) = bm
  | otherwise =
      let m' = Map.filter (\be -> not (IS.member ixId (beSrcFreeIx be))) (bmMap bm)
          (aIx, aSc) =
            Map.foldl'
              (\(!fi, !fs) be -> (IS.union fi (beSrcFreeIx be), IS.union fs (beSrcFreeSc be)))
              (IS.empty, IS.empty)
              m'
       in BoundMap m' aIx aSc

filterBoundSc :: Int -> BoundMap o -> BoundMap o
filterBoundSc scId bm
  | not (IS.member scId (bmAllFreeSc bm)) = bm
  | otherwise =
      let m' = Map.filter (\be -> not (IS.member scId (beSrcFreeSc be))) (bmMap bm)
          (aIx, aSc) =
            Map.foldl'
              (\(!fi, !fs) be -> (IS.union fi (beSrcFreeIx be), IS.union fs (beSrcFreeSc be)))
              (IS.empty, IS.empty)
              m'
       in BoundMap m' aIx aSc

-- | Snoc-list telescope of Foil-scoped 'ELet' bindings extending scope @n@ to @l@.
data LetTele (n :: S) (l :: S) where
  TeleNil :: LetTele n n
  TeleSnoc ::
    (TensorScalar b, DExt m l) =>
    !(LetTele n m) ->
    !(NameBinder ScR m l) ->
    !(RawExpr m b) ->
    LetTele n l

wrapTele :: (TensorScalar a) => LetTele n l -> RawExpr l a -> RawExpr n a
wrapTele TeleNil body = body
wrapTele (TeleSnoc prev b rhs) body = wrapTele prev (mkLet b rhs body)

-- | Straight-line CSE state at extended scope @l@ (extending outer scope @o@).
data ScopeSt (o :: S) (l :: S) = ScopeSt
  { ssScope :: !(Scope l),
    ssExt :: !(ExtEvidence o l),
    ssDone :: !(Map.Map Digest (CSEExprBox l)),
    ssBound :: !(BoundMap l),
    ssTele :: !(LetTele o l)
  }

-- | Existential result of rewriting a subexpression from scope @l@ into some
-- extended scope @l'@ with @(Distinct l', DExt l l')@.
data ScopedRes (o :: S) (l :: S) (f :: S -> K.Type) where
  ScopedRes ::
    (Distinct l', DExt l l') =>
    !(f l') ->
    !(ScopeSt o l') ->
    ScopedRes o l f

data ChildScopeBox where
  ChildScopeBox :: !IS.IntSet -> !IS.IntSet -> !(RawExpr m b) -> ChildScopeBox

-- | Count parent edges to every subexpression within a single straight-line
-- scope (strictly @O(|V| + |E|)@), AND bump counts for any outer-scope
-- subexpression that is ALSO referenced inside dominated child scopes ('EIf'
-- branches, short-circuiting 'ESelect' branches, 'EGuardedAffine' bodies) so
-- the dominating outer scope binds it once via 'ELet' and passes the bound
-- scalar variable down to all child scopes.
countScopeEdgesM :: Map.Map Digest (BoundEntry o) -> RawExpr i a -> CSEM (Map.Map Digest Int)
countScopeEdgesM outerDone root = do
  (seen, cnts0, childScopes) <- go root (Set.empty, Map.empty, [])
  if null childScopes || Set.null seen
    then pure cnts0
    else snd <$> foldlM' (bumpScope seen) (Set.empty, cnts0) childScopes
  where
    go ::
      RawExpr m b ->
      (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox]) ->
      CSEM (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox])
    go e (seen, cnts, kids) = do
      let !dig = rawExprDigest e
      if Map.member dig outerDone
        then pure (seen, cnts, kids)
        else do
          let cnts1 = Map.insertWith (+) dig 1 cnts
          if Set.member dig seen
            then pure (seen, cnts1, kids)
            else do
              let st1 = (Set.insert dig seen, cnts1, kids)
              case e of
                ELit {} -> pure st1
                EScalarVar {} -> pure st1
                EOrd _ ix -> goIx ix st1
                EShapeSize {} -> pure st1
                EUnOp _ _ x -> go x st1
                EBinOp _ _ x y -> go x st1 >>= go y
                ECmp _ _ x y -> go x st1 >>= go y
                ESelect _ c t f -> do
                  sc <- selectShortCircuits t f
                  (s2, c2, k2) <- go c st1
                  if sc
                    then pure (s2, c2, ChildScopeBox IS.empty IS.empty t : ChildScopeBox IS.empty IS.empty f : k2)
                    else go t (s2, c2, k2) >>= go f
                -- Conditional branches are separate scopes: count condition in outer scope,
                -- defer branches for outer-reuse bumping!
                EIf _ c t f -> do
                  (s2, c2, k2) <- go c st1
                  pure (s2, c2, ChildScopeBox IS.empty IS.empty t : ChildScopeBox IS.empty IS.empty f : k2)
                -- Let body binds `b`, so only RHS belongs to the outer scope!
                -- (Never scan `body` here so deep AD `ELet` chains remain strictly O(N).)
                ELet _ _ rhs _ -> go rhs st1
                ECast _ x -> go x st1
                ERealPart _ x -> go x st1
                EImagPart _ x -> go x st1
                EMkComplex _ r im -> go r st1 >>= go im
                EIndex _ _ ix -> goIx ix st1
                -- Reduction body binds `b` and runs in a loop: handled by LICM, not outer edge counting.
                EReduce {} -> pure st1
                EScalarPrim _ _ args -> goH args st1
                EAnnotate _ _ x -> go x st1
                EReadSTRef {} -> pure st1
                EReadMTab _ _ _ ix -> goIx ix st1
                ERunSTScalar {} -> pure st1
                -- Guarded affine body is conditional and binds `b`: index in outer scope, defer body!
                EGuardedAffine _ _ ix b body -> do
                  (s2, c2, k2) <- goIx ix st1
                  pure (s2, c2, ChildScopeBox (IS.singleton (binderId b)) IS.empty body : k2)

    goIx ::
      RawIx m k ->
      (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox]) ->
      CSEM (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox])
    goIx ix st = case ix of
      RIxPair a b -> goIx a st >>= goIx b
      RIxFst p -> goIx p st
      RIxSnd p -> goIx p st
      RIxInL _ a -> goIx a st
      RIxInR _ b -> goIx b st
      RIxTag _ a -> goIx a st
      RIxUntag a -> goIx a st
      RIxApplyIso _ a -> goIx a st
      RIxApplyPrism _ a -> goIx a st
      RIxFromOrd _ e -> go e st
      _ -> pure st

    goH ::
      HExprArgs m ts ->
      (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox]) ->
      CSEM (Set.Set Digest, Map.Map Digest Int, [ChildScopeBox])
    goH HANil st = pure st
    goH (HACons e rest) st = go e st >>= goH rest

    bumpScope ::
      Set.Set Digest ->
      (Set.Set Digest, Map.Map Digest Int) ->
      ChildScopeBox ->
      CSEM (Set.Set Digest, Map.Map Digest Int)
    bumpScope seenOuter st0 (ChildScopeBox bIx bSc expr) = bumpE seenOuter bIx bSc expr st0

    bumpE ::
      Set.Set Digest ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr m b ->
      (Set.Set Digest, Map.Map Digest Int) ->
      CSEM (Set.Set Digest, Map.Map Digest Int)
    bumpE seenOuter bIx bSc e st@(vis, cnts) = do
      let !dig = rawExprDigest e
      if Set.member dig vis || Map.member dig outerDone
        then pure st
        else
          if Set.member dig seenOuter && not (isTrivialExpr e)
            then do
              info <- getExprSummary e
              let unshadowed = IS.disjoint (esFreeIx info) bIx && IS.disjoint (esFreeSc info) bSc
              if unshadowed
                then pure (Set.insert dig vis, Map.insertWith (+) dig 1 cnts)
                else bumpChildren seenOuter bIx bSc e (Set.insert dig vis, cnts)
            else bumpChildren seenOuter bIx bSc e (Set.insert dig vis, cnts)

    bumpChildren ::
      Set.Set Digest ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr m b ->
      (Set.Set Digest, Map.Map Digest Int) ->
      CSEM (Set.Set Digest, Map.Map Digest Int)
    bumpChildren seenOuter bIx bSc e st = case e of
      ELit {} -> pure st
      EScalarVar {} -> pure st
      EOrd _ ix -> bumpIx seenOuter bIx bSc ix st
      EShapeSize {} -> pure st
      EUnOp _ _ x -> bumpE seenOuter bIx bSc x st
      EBinOp _ _ x y -> bumpE seenOuter bIx bSc x st >>= bumpE seenOuter bIx bSc y
      ECmp _ _ x y -> bumpE seenOuter bIx bSc x st >>= bumpE seenOuter bIx bSc y
      ESelect _ c t f -> bumpE seenOuter bIx bSc c st >>= bumpE seenOuter bIx bSc t >>= bumpE seenOuter bIx bSc f
      EIf _ c t f -> bumpE seenOuter bIx bSc c st >>= bumpE seenOuter bIx bSc t >>= bumpE seenOuter bIx bSc f
      ELet _ _ rhs _ -> bumpE seenOuter bIx bSc rhs st
      ECast _ x -> bumpE seenOuter bIx bSc x st
      ERealPart _ x -> bumpE seenOuter bIx bSc x st
      EImagPart _ x -> bumpE seenOuter bIx bSc x st
      EMkComplex _ r im -> bumpE seenOuter bIx bSc r st >>= bumpE seenOuter bIx bSc im
      EIndex _ _ ix -> bumpIx seenOuter bIx bSc ix st
      EReduce {} -> pure st
      EScalarPrim _ _ args -> bumpH seenOuter bIx bSc args st
      EAnnotate _ _ x -> bumpE seenOuter bIx bSc x st
      EReadSTRef {} -> pure st
      EReadMTab _ _ _ ix -> bumpIx seenOuter bIx bSc ix st
      ERunSTScalar {} -> pure st
      EGuardedAffine _ _ ix b body ->
        bumpIx seenOuter bIx bSc ix st >>= bumpE seenOuter (IS.insert (binderId b) bIx) bSc body

    bumpIx ::
      Set.Set Digest ->
      IS.IntSet ->
      IS.IntSet ->
      RawIx m k ->
      (Set.Set Digest, Map.Map Digest Int) ->
      CSEM (Set.Set Digest, Map.Map Digest Int)
    bumpIx seenOuter bIx bSc ix st = case ix of
      RIxPair a b -> bumpIx seenOuter bIx bSc a st >>= bumpIx seenOuter bIx bSc b
      RIxFst p -> bumpIx seenOuter bIx bSc p st
      RIxSnd p -> bumpIx seenOuter bIx bSc p st
      RIxInL _ a -> bumpIx seenOuter bIx bSc a st
      RIxInR _ b -> bumpIx seenOuter bIx bSc b st
      RIxTag _ a -> bumpIx seenOuter bIx bSc a st
      RIxUntag a -> bumpIx seenOuter bIx bSc a st
      RIxApplyIso _ a -> bumpIx seenOuter bIx bSc a st
      RIxApplyPrism _ a -> bumpIx seenOuter bIx bSc a st
      RIxFromOrd _ e -> bumpE seenOuter bIx bSc e st
      _ -> pure st

    bumpH ::
      Set.Set Digest ->
      IS.IntSet ->
      IS.IntSet ->
      HExprArgs m ts ->
      (Set.Set Digest, Map.Map Digest Int) ->
      CSEM (Set.Set Digest, Map.Map Digest Int)
    bumpH _ _ _ HANil st = pure st
    bumpH seenOuter bIx bSc (HACons e rest) st = bumpE seenOuter bIx bSc e st >>= bumpH seenOuter bIx bSc rest

-- | CSE a single straight-line scalar expression scope, inserting Foil-scoped
-- 'ELet' bindings in topological order and hoisting loop-invariant inner
-- 'EReduce's.
cseExprScope :: (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> CSEM (RawExpr n a)
cseExprScope sc = cseExprScopeWith sc idRenameEnv emptyBoundMap

-- | Dominator-aware Foil-scoped CSE: @outerBound@ maps source Merkle digests
-- already bound to dominating 'ELet' scalar variables in enclosing scopes.
cseExprScopeWith ::
  forall i o a.
  (Distinct o, TensorScalar a) =>
  Scope o ->
  RenameEnv i o ->
  BoundMap o ->
  RawExpr i a ->
  CSEM (RawExpr o a)
cseExprScopeWith sc0 rn outerBound root = do
  counts <- countScopeEdgesM (bmMap outerBound) root
  let initDone = Map.map beExpr (bmMap outerBound)
      stInit = ScopeSt sc0 dExtRefl initDone outerBound TeleNil
  ScopedRes (RawExprS root') finalSt <- rewriteE counts root stInit
  pure (wrapTele (ssTele finalSt) root')
  where
    rewriteE ::
      forall l b.
      (Distinct l, TensorScalar b) =>
      Map.Map Digest Int ->
      RawExpr i b ->
      ScopeSt o l ->
      CSEM (ScopedRes o l (RawExprS b))
    rewriteE counts expr st0 =
      let !dig = rawExprDigest expr
       in case Map.lookup dig (ssDone st0) of
            Just (CSEExprBox (cached :: RawExpr l c))
              | Just Refl <- eqT @b @c ->
                  case dExtRefl @l of
                    Ext -> pure (ScopedRes (RawExprS cached) st0)
            _ -> do
              ScopedRes (RawExprS rebuilt) (st1 :: ScopeSt o l1) <- rewriteChildren counts expr st0
              let refCnt = Map.findWithDefault 1 dig counts
                  shouldBind = refCnt >= 2 && not (isTrivialExpr expr) && not (isTrivialExpr rebuilt)
              if shouldBind
                then do
                  info <- getExprSummary expr
                  withFresh (ssScope st1) $ \b sc2 ->
                    let vRef = mkScalarVar (nameOf b) ("cse_" <> Text.pack (show (binderId b)))
                        box = CSEExprBox vRef
                        st2 =
                          ScopeSt
                            { ssScope = sc2,
                              ssExt = dExtTrans (ssExt st1) (binderExt b),
                              ssDone = Map.insert dig box (sinkBoxMap (ssDone st1)),
                              ssBound = insertBoundMap dig box (esFreeIx info) (esFreeSc info) (sinkBoundMap (ssBound st1)),
                              ssTele = TeleSnoc (ssTele st1) b rebuilt
                            }
                     in case dExtTrans (Ext @l @l1) (binderExt b) of
                          Ext -> pure (ScopedRes (RawExprS vRef) st2)
                else
                  let st2 = st1 {ssDone = Map.insert dig (CSEExprBox rebuilt) (ssDone st1)}
                   in pure (ScopedRes (RawExprS rebuilt) st2)

    rewriteChildren ::
      forall l b.
      (Distinct l, TensorScalar b) =>
      Map.Map Digest Int ->
      RawExpr i b ->
      ScopeSt o l ->
      CSEM (ScopedRes o l (RawExprS b))
    rewriteChildren counts expr st0 = case expr of
      ELit d v ->
        case dExtRefl @l of
          Ext -> pure (ScopedRes (RawExprS (ELit d v)) st0)
      EScalarVar _ v nm ->
        case ssExt st0 of
          Ext ->
            case dExtRefl @l of
              Ext ->
                let v' = sinkName (lookupRenameSc rn v)
                 in pure (ScopedRes (RawExprS (mkScalarVar v' nm)) st0)
      EOrd _ ix -> do
        ScopedRes (RawIxS ix') st1 <- rewriteIx counts ix st0
        pure (ScopedRes (RawExprS (mkOrd ix')) st1)
      EShapeSize d sh ->
        case dExtRefl @l of
          Ext -> pure (ScopedRes (RawExprS (EShapeSize d sh)) st0)
      EUnOp _ op x -> do
        ScopedRes (RawExprS x') st1 <- rewriteE counts x st0
        pure (ScopedRes (RawExprS (mkUnOp op x')) st1)
      EBinOp _ op x y -> do
        ScopedRes (RawExprS x') (st1 :: ScopeSt o l1) <- rewriteE counts x st0
        ScopedRes (RawExprS y') (st2 :: ScopeSt o l2) <- rewriteE counts y st1
        case dExtTrans (Ext @l @l1) (Ext @l1 @l2) of
          Ext -> pure (ScopedRes (RawExprS (mkBinOp op (sinkExpr x') y')) st2)
      ECmp _ op x y -> do
        ScopedRes (RawExprS x') (st1 :: ScopeSt o l1) <- rewriteE counts x st0
        ScopedRes (RawExprS y') (st2 :: ScopeSt o l2) <- rewriteE counts y st1
        case dExtTrans (Ext @l @l1) (Ext @l1 @l2) of
          Ext -> pure (ScopedRes (RawExprS (mkCmp op (sinkExpr x') y')) st2)
      ESelect _ c t f -> do
        sc <- selectShortCircuits t f
        ScopedRes (RawExprS c') (st1 :: ScopeSt o l1) <- rewriteE counts c st0
        if sc
          then case ssExt st1 of
            Ext -> do
              let rn1 = sinkRenameEnv rn
                  dom = ssBound st1
              t' <- cseExprScopeWith (ssScope st1) rn1 dom t
              f' <- cseExprScopeWith (ssScope st1) rn1 dom f
              pure (ScopedRes (RawExprS (mkSelect c' t' f')) st1)
          else do
            ScopedRes (RawExprS t') (st2 :: ScopeSt o l2) <- rewriteE counts t st1
            ScopedRes (RawExprS f') (st3 :: ScopeSt o l3) <- rewriteE counts f st2
            case dExtTrans (Ext @l @l1) (dExtTrans (Ext @l1 @l2) (Ext @l2 @l3)) of
              Ext ->
                case dExtTrans (Ext @l1 @l2) (Ext @l2 @l3) of
                  Ext -> pure (ScopedRes (RawExprS (mkSelect (sinkExpr c') (sinkExpr t') f')) st3)
      EIf _ c t f -> do
        -- Condition is in current scope; branches inherit dominating ELet bindings!
        ScopedRes (RawExprS c') st1 <- rewriteE counts c st0
        case ssExt st1 of
          Ext -> do
            let rn1 = sinkRenameEnv rn
                dom = ssBound st1
            t' <- cseExprScopeWith (ssScope st1) rn1 dom t
            f' <- cseExprScopeWith (ssScope st1) rn1 dom f
            pure (ScopedRes (RawExprS (mkIf c' t' f')) st1)
      ELet _ b@(Binder _) rhs body -> do
        ScopedRes (RawExprS rhs') st1 <- rewriteE counts rhs st0
        case ssExt st1 of
          Ext ->
            withRefreshed (ssScope st1) (nameOf b) $ \b' scBody -> do
              let rnBody = extendRenameSc b b' (sinkRenameEnv rn)
                  domBody = filterBoundSc (binderId b) (sinkBoundMap (ssBound st1))
              body' <- cseExprScopeWith scBody rnBody domBody body
              pure (ScopedRes (RawExprS (mkLet b' rhs' body')) st1)
      ECast _ x -> do
        ScopedRes (RawExprS x') st1 <- rewriteE counts x st0
        pure (ScopedRes (RawExprS (mkCast x')) st1)
      ERealPart _ x -> do
        ScopedRes (RawExprS x') st1 <- rewriteE counts x st0
        pure (ScopedRes (RawExprS (mkRealPart x')) st1)
      EImagPart _ x -> do
        ScopedRes (RawExprS x') st1 <- rewriteE counts x st0
        pure (ScopedRes (RawExprS (mkImagPart x')) st1)
      EMkComplex _ r im -> do
        ScopedRes (RawExprS r') (st1 :: ScopeSt o l1) <- rewriteE counts r st0
        ScopedRes (RawExprS im') (st2 :: ScopeSt o l2) <- rewriteE counts im st1
        case dExtTrans (Ext @l @l1) (Ext @l1 @l2) of
          Ext -> pure (ScopedRes (RawExprS (mkMkComplex (sinkExpr r') im')) st2)
      EIndex _ node ix -> do
        node' <- case tryCloseNode node of
          Just closed -> sinkClosedNode <$> cseNodeClosedM closed
          Nothing -> case ssExt st0 of
            Ext ->
              let nodeInL = substNode (ssScope st0) (sinkSub (rnSub rn)) node
               in cseNodeM (ssScope st0) nodeInL
        ScopedRes (RawIxS ix') st1 <- rewriteIx counts ix st0
        pure (ScopedRes (RawExprS (mkIndex (sinkNode node') ix')) st1)
      EReduce _ mon sh b@(Binder _) body ->
        -- LICM: hoist loop-invariant inner EReduce and worth-hoisting scalar
        -- subexpressions out of this EReduce into the enclosing scope's ELet
        -- telescope!
        case ssExt st0 of
          Ext -> do
            let nonEmpty = case sixStaticSize sh of
                  Just n -> n > 0
                  Nothing -> False
                rnForHoist = widenRenameIx b (sinkRenameEnv rn)
            hoists <- collectInvariantReduces nonEmpty (IS.singleton (binderId b)) IS.empty (bmMap (ssBound st0)) rnForHoist body
            ScopedRes licmBounds st1 <- bindHoists st0 (ssBound st0) hoists
            case ssExt st1 of
              Ext ->
                withRefreshed (ssScope st1) (nameOf b) $ \b' scBody -> do
                  let rnBody = extendRenameIx b b' (sinkRenameEnv rn)
                      domBody = filterBoundIx (binderId b) (sinkBoundMap licmBounds)
                  body' <- cseExprScopeWith scBody rnBody domBody body
                  pure (ScopedRes (RawExprS (mkReduce (cseMonoidSpec mon) sh b' body')) st1)
      EScalarPrim _ spec args -> do
        ScopedRes (HExprArgsBox args') st1 <- rewriteH counts args st0
        pure (ScopedRes (RawExprS (mkScalarPrim spec args')) st1)
      EAnnotate _ attrs x -> do
        ScopedRes (RawExprS x') st1 <- rewriteE counts x st0
        pure (ScopedRes (RawExprS (mkAnnotateExpr attrs x')) st1)
      EReadSTRef _ rid ->
        case dExtRefl @l of
          Ext -> pure (ScopedRes (RawExprS (mkReadSTRef (unsafeNameInScope (nameId rid)))) st0)
      EReadMTab _ tid sh ix -> do
        ScopedRes (RawIxS ix') st1 <- rewriteIx counts ix st0
        pure (ScopedRes (RawExprS (mkReadMTab (unsafeNameInScope (nameId tid)) sh ix')) st1)
      ERunSTScalar _ prog ->
        case ssExt st0 of
          Ext ->
            case substSTProgramExpr (ssScope st0) (sinkSub (rnSub rn)) prog of
              STProgram stms (RawExprS resE) ->
                withSTBlockScope (ssScope st0) stms $ \scL -> do
                  (stms', mResE') <- cseSTProg scL stms (Just resE)
                  let resE' = maybe resE id mResE'
                  case dExtRefl @l of
                    Ext -> pure (ScopedRes (RawExprS (mkRunSTScalar (STProgram stms' (RawExprS resE')))) st0)
      EGuardedAffine _ aff ix b@(Binder _) body -> do
        ScopedRes (RawIxS ix') st1 <- rewriteIx counts ix st0
        case ssExt st1 of
          Ext ->
            withRefreshed (ssScope st1) (nameOf b) $ \b' scBody -> do
              let rnBody = extendRenameIx b b' (sinkRenameEnv rn)
                  domBody = filterBoundIx (binderId b) (sinkBoundMap (ssBound st1))
              body' <- cseExprScopeWith scBody rnBody domBody body
              pure (ScopedRes (RawExprS (mkGuardedAffine aff ix' b' body')) st1)

    bindHoists ::
      forall lCur.
      (Distinct lCur) =>
      ScopeSt o lCur ->
      BoundMap lCur ->
      HoistList lCur ->
      CSEM (ScopedRes o lCur BoundMap)
    bindHoists stCur boundsCur (HoistList []) =
      case dExtRefl @lCur of
        Ext -> pure (ScopedRes boundsCur stCur)
    bindHoists stCur boundsCur (HoistList (HoistCandidate hDig hRn hExpr hFIx hFSc : rest)) = do
      hExpr' <- cseExprScopeWith (ssScope stCur) hRn (ssBound stCur) hExpr
      withFresh (ssScope stCur) $ \(hb :: NameBinder ScR lCur lNext) scNext -> do
        let vRef = mkScalarVar (nameOf hb) ("licm_" <> Text.pack (show (binderId hb))) `asTypeOf` sinkExpr hExpr'
            box = CSEExprBox vRef
            stNext =
              ScopeSt
                { ssScope = scNext,
                  ssExt = dExtTrans (ssExt stCur) (binderExt hb),
                  ssDone = sinkBoxMap (ssDone stCur),
                  ssBound = sinkBoundMap (ssBound stCur),
                  ssTele = TeleSnoc (ssTele stCur) hb hExpr'
                }
            boundsNext = insertBoundMap hDig box hFIx hFSc (sinkBoundMap boundsCur)
        ScopedRes boundsEnd (stEnd :: ScopeSt o lEnd) <- bindHoists stNext boundsNext (sink (HoistList rest))
        case dExtTrans (binderExt hb) (Ext @lNext @lEnd) of
          Ext -> pure (ScopedRes boundsEnd stEnd)

    rewriteIx ::
      forall l k.
      (Distinct l) =>
      Map.Map Digest Int ->
      RawIx i k ->
      ScopeSt o l ->
      CSEM (ScopedRes o l (RawIxS k))
    rewriteIx counts ix st0 = case ix of
      RIxVar v sh ->
        case ssExt st0 of
          Ext ->
            case dExtRefl @l of
              Ext -> pure (ScopedRes (RawIxS (RIxVar (sinkName (lookupRenameIx rn v)) sh)) st0)
      RIxConst c sh ->
        case dExtRefl @l of
          Ext -> pure (ScopedRes (RawIxS (RIxConst c sh)) st0)
      RIxPair a b -> do
        ScopedRes (RawIxS a') (st1 :: ScopeSt o l1) <- rewriteIx counts a st0
        ScopedRes (RawIxS b') (st2 :: ScopeSt o l2) <- rewriteIx counts b st1
        case dExtTrans (Ext @l @l1) (Ext @l1 @l2) of
          Ext -> pure (ScopedRes (RawIxS (RIxPair (sinkIx a') b')) st2)
      RIxFst p -> do
        ScopedRes (RawIxS p') st1 <- rewriteIx counts p st0
        pure (ScopedRes (RawIxS (RIxFst p')) st1)
      RIxSnd p -> do
        ScopedRes (RawIxS p') st1 <- rewriteIx counts p st0
        pure (ScopedRes (RawIxS (RIxSnd p')) st1)
      RIxInL sb a -> do
        ScopedRes (RawIxS a') st1 <- rewriteIx counts a st0
        pure (ScopedRes (RawIxS (RIxInL sb a')) st1)
      RIxInR sa b -> do
        ScopedRes (RawIxS b') st1 <- rewriteIx counts b st0
        pure (ScopedRes (RawIxS (RIxInR sa b')) st1)
      RIxTag p a -> do
        ScopedRes (RawIxS a') st1 <- rewriteIx counts a st0
        pure (ScopedRes (RawIxS (RIxTag p a')) st1)
      RIxUntag a -> do
        ScopedRes (RawIxS a') st1 <- rewriteIx counts a st0
        pure (ScopedRes (RawIxS (RIxUntag a')) st1)
      RIxApplyIso iso a -> do
        ScopedRes (RawIxS a') st1 <- rewriteIx counts a st0
        pure (ScopedRes (RawIxS (RIxApplyIso iso a')) st1)
      RIxApplyPrism pr a -> do
        ScopedRes (RawIxS a') st1 <- rewriteIx counts a st0
        pure (ScopedRes (RawIxS (RIxApplyPrism pr a')) st1)
      RIxFromOrd s e -> do
        ScopedRes (RawExprS e') st1 <- rewriteE counts e st0
        pure (ScopedRes (RawIxS (RIxFromOrd s e')) st1)

    rewriteH ::
      forall l ts.
      (Distinct l) =>
      Map.Map Digest Int ->
      HExprArgs i ts ->
      ScopeSt o l ->
      CSEM (ScopedRes o l (HExprArgsBox ts))
    rewriteH _ HANil st0 =
      case dExtRefl @l of
        Ext -> pure (ScopedRes (HExprArgsBox HANil) st0)
    rewriteH counts (HACons e rest) st0 = do
      ScopedRes (RawExprS e') (st1 :: ScopeSt o l1) <- rewriteE counts e st0
      ScopedRes (HExprArgsBox rest') (st2 :: ScopeSt o l2) <- rewriteH counts rest st1
      case dExtTrans (Ext @l @l1) (Ext @l1 @l2) of
        Ext -> pure (ScopedRes (HExprArgsBox (HACons (sinkExpr e') rest')) st2)

newtype HExprArgsBox (ts :: [K.Type]) (n :: S) = HExprArgsBox (HExprArgs n ts)

data HoistCandidate (o :: S) where
  HoistCandidate ::
    (TensorScalar b) =>
    !Digest ->
    !(RenameEnv i o) ->
    !(RawExpr i b) ->
    !IS.IntSet ->
    !IS.IntSet ->
    HoistCandidate o

newtype HoistList (o :: S) = HoistList [HoistCandidate o]

instance Sinkable HoistList where
  sinkabilityProof _ = error "HoistList.sinkabilityProof: use O(1) sink"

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

-- | Strictly O(1) (depth/budget-bounded) check for whether an invariant
-- expression contains enough work (an expensive op, load, reduction, scalar
-- primitive, or >= 3 arithmetic/bitwise ops such as SplitMix64 hashes) to
-- hoist as a single maximal loop-invariant scalar.
exprHoistBudget :: Int -> RawExpr n a -> Int
exprHoistBudget budget _ | budget <= 0 = 0
exprHoistBudget budget e = case e of
  EReduce {} -> 0
  EScalarPrim {} -> 0
  EIndex {} -> 0
  EUnOp _ op x ->
    if isExpensiveUnOp op then 0 else exprHoistBudget (budget - 1) x
  EBinOp _ op x y -> case op of
    BDiv -> 0
    BPow -> 0
    BFMod -> 0
    BQuot -> 0
    BRem -> 0
    _ ->
      let b1 = exprHoistBudget (budget - 1) x
       in if b1 <= 0 then 0 else exprHoistBudget b1 y
  ECmp _ _ x y ->
    let b1 = exprHoistBudget (budget - 1) x
     in if b1 <= 0 then 0 else exprHoistBudget b1 y
  ESelect _ c t f ->
    let b1 = exprHoistBudget (budget - 1) c
        b2 = if b1 <= 0 then 0 else exprHoistBudget b1 t
     in if b2 <= 0 then 0 else exprHoistBudget b2 f
  ECast _ x -> exprHoistBudget (budget - 1) x
  ERealPart _ x -> exprHoistBudget (budget - 1) x
  EImagPart _ x -> exprHoistBudget (budget - 1) x
  EMkComplex _ r im ->
    let b1 = exprHoistBudget (budget - 1) r
     in if b1 <= 0 then 0 else exprHoistBudget b1 im
  EAnnotate _ _ x -> exprHoistBudget budget x
  _ -> budget

isWorthHoisting :: RawExpr n a -> Bool
isWorthHoisting e =
  not (isTrivialExpr e) && exprHoistBudget 3 e <= 0

-- | Hoist closed, loop-invariant 'EReduce' expressions out of a non-unit
-- 'NFor' body into a scalar @NFor SIxUnit@ table so @O(N^2)@ expressions like
-- @forIx (\i -> x!i / sumIx (\k -> x!k))@ become @O(N)@.
--
-- For dynamic outer shapes where @sixStaticSize outerSh == Nothing@:
-- * If the reduction iterates over the exact same shape @rSh == outerSh@, the
--   reduction executes zero iterations whenever @outerSh@ is empty, so it is
--   always 100% sound to hoist unconditionally (enabling parallel GPU/CPU
--   reduction lowering without an enclosing branch).
-- * Otherwise, non-spec-safe closed reductions are guarded by @shapeSize outerSh > 0@.
hoistNForClosedReduces ::
  forall n a.
  (TensorScalar a) =>
  Maybe SomeSIx ->
  Bool ->
  RawExpr n a ->
  CSEM (RawExpr n a)
hoistNForClosedReduces mOuterSh allowSpeculate root = do
  rootInfo <- getExprSummary root
  if not (esHasReduce rootInfo)
    then pure root
    else fst <$> go root Map.empty
  where
    go ::
      forall b.
      (TensorScalar b) =>
      RawExpr n b ->
      Map.Map Digest (CSEExprBox n) ->
      CSEM (RawExpr n b, Map.Map Digest (CSEExprBox n))
    go expr memo0 = do
      let !dig = rawExprDigest expr
      case Map.lookup dig memo0 of
        Just (CSEExprBox (cached :: RawExpr n c))
          | Just Refl <- eqT @b @c -> pure (cached, memo0)
        _ -> do
          info <- getExprSummary expr
          if not (esHasReduce info)
            then pure (expr, Map.insert dig (CSEExprBox expr) memo0)
            else do
              (res, memo1) <- case expr of
                EReduce _ mon rSh _ _ ->
                  case tryCloseExpr expr of
                    Nothing -> pure (expr, memo0)
                    Just closedExpr ->
                      let sameAsOuter = case mOuterSh of
                            Just (SomeSIx oSh) -> case eqSIx oSh rSh of
                              Just _ -> True
                              Nothing -> False
                            Nothing -> False
                       in if allowSpeculate || not (esUnsafeSpec info) || sameAsOuter
                            then do
                              let unitNode =
                                    withFresh emptyScope $ \bUnit _ ->
                                      mkFor SIxUnit bUnit (sinkClosedExpr closedExpr)
                              n <- cseNodeClosedM unitNode
                              pure (mkIndex (sinkClosedNode n) (RIxConst 0 SIxUnit), memo0)
                            else case mOuterSh of
                              Just (SomeSIx oSh) -> do
                                let guardCond = mkCmp CGt (mkShapeSize oSh) (mkLit (0 :: Int64))
                                    guardedBody = mkIf guardCond closedExpr (msEmpty mon)
                                    unitNode =
                                      withFresh emptyScope $ \bUnit _ ->
                                        mkFor SIxUnit bUnit (sinkClosedExpr guardedBody)
                                n <- cseNodeClosedM unitNode
                                pure (mkIndex (sinkClosedNode n) (RIxConst 0 SIxUnit), memo0)
                              Nothing -> pure (expr, memo0)
                -- Never hoist out of EIf branches or EGuardedAffine body!
                EIf _ c t f -> do
                  (c', m1) <- go c memo0
                  pure (mkIf c' t f, m1)
                EGuardedAffine {} -> pure (expr, memo0)
                ELet _ b rhs body -> do
                  (rhs', m1) <- go rhs memo0
                  body' <- hoistNForClosedReduces mOuterSh allowSpeculate body
                  pure (mkLet b rhs' body', m1)
                EUnOp _ op x -> do
                  (x', m1) <- go x memo0
                  pure (mkUnOp op x', m1)
                EBinOp _ op x y -> do
                  (x', m1) <- go x memo0
                  (y', m2) <- go y m1
                  pure (mkBinOp op x' y', m2)
                ECmp _ op x y -> do
                  (x', m1) <- go x memo0
                  (y', m2) <- go y m1
                  pure (mkCmp op x' y', m2)
                ESelect _ c t f -> do
                  sc <- selectShortCircuits t f
                  (c', m1) <- go c memo0
                  if sc
                    then pure (mkSelect c' t f, m1)
                    else do
                      (t', m2) <- go t m1
                      (f', m3) <- go f m2
                      pure (mkSelect c' t' f', m3)
                ECast _ x -> do
                  (x', m1) <- go x memo0
                  pure (mkCast x', m1)
                ERealPart _ x -> do
                  (x', m1) <- go x memo0
                  pure (mkRealPart x', m1)
                EImagPart _ x -> do
                  (x', m1) <- go x memo0
                  pure (mkImagPart x', m1)
                EMkComplex _ r im -> do
                  (r', m1) <- go r memo0
                  (im', m2) <- go im m1
                  pure (mkMkComplex r' im', m2)
                EAnnotate _ attrs x -> do
                  (x', m1) <- go x memo0
                  pure (mkAnnotateExpr attrs x', m1)
                EScalarPrim _ spec args -> do
                  (args', m1) <- goH args memo0
                  pure (mkScalarPrim spec args', m1)
                other -> pure (other, memo0)
              pure (res, Map.insert dig (CSEExprBox res) memo1)

    goH ::
      HExprArgs n ts ->
      Map.Map Digest (CSEExprBox n) ->
      CSEM (HExprArgs n ts, Map.Map Digest (CSEExprBox n))
    goH HANil m = pure (HANil, m)
    goH (HACons e rest) m0 = do
      (e', m1) <- go e m0
      (rest', m2) <- goH rest m1
      pure (HACons e' rest', m2)

-- | Collect maximal unconditionally-executed, loop-invariant inner 'EReduce'
-- and worth-hoisting scalar expressions out of an enclosing 'EReduce' body
-- (memoized per @(Digest, forbIx, forbSc)@ in @O(|V| + |E|)@).
collectInvariantReduces ::
  forall i o a.
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  Map.Map Digest (BoundEntry o) ->
  RenameEnv i o ->
  RawExpr i a ->
  CSEM (HoistList o)
collectInvariantReduces allowSpeculate initForbIx initForbSc alreadyBound initRn root = do
  (_, _, revHoists) <-
    go allowSpeculate initForbIx initForbSc initRn root (Set.empty, Map.keysSet alreadyBound, [])
  pure (HoistList (reverse revHoists))
  where
    go ::
      forall m b.
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      RenameEnv m o ->
      RawExpr m b ->
      (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o]) ->
      CSEM (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o])
    go curSpec forbIx forbSc rnCur expr st@(vis, hoistedSet, revHoists) = withExprScalar expr $ do
      let !dig = rawExprDigest expr
          !mKey = (dig, forbIx, forbSc)
      if Set.member mKey vis || Set.member dig hoistedSet
        then pure st
        else do
          let vis1 = Set.insert mKey vis
              st1 = (vis1, hoistedSet, revHoists)
          canHoist <-
            if isWorthHoisting expr
              then do
                info <- getExprSummary expr
                let isRed = case expr of EReduce {} -> True; _ -> False
                    invariant =
                      IS.disjoint (esFreeIx info) forbIx
                        && IS.disjoint (esFreeSc info) forbSc
                        && IS.null (esReadRefs info)
                        && IS.null (esReadMTabs info)
                        && not (esHasRunST info)
                        && (curSpec || not (esUnsafeSpec info))
                pure (if invariant && (isRed || not (esHasReduce info)) then Just info else Nothing)
              else pure Nothing
          case canHoist of
            Just info ->
              pure
                ( vis1,
                  Set.insert dig hoistedSet,
                  HoistCandidate dig rnCur expr (esFreeIx info) (esFreeSc info) : revHoists
                )
            Nothing -> case expr of
              EReduce _ _ sh b@(Binder _) body ->
                let innerNonEmpty = case sixStaticSize sh of
                      Just n -> n > 0
                      Nothing -> False
                 in go (curSpec && innerNonEmpty) (IS.insert (binderId b) forbIx) forbSc (widenRenameIx b rnCur) body st1
              -- Never hoist out of conditional EIf branches or EGuardedAffine body!
              EIf _ c _ _ -> go curSpec forbIx forbSc rnCur c st1
              EGuardedAffine _ _ ix _ _ -> goIx curSpec forbIx forbSc rnCur ix st1
              ELet _ b@(Binder _) rhs body -> do
                st2 <- go curSpec forbIx forbSc rnCur rhs st1
                go curSpec forbIx (IS.insert (binderId b) forbSc) (widenRenameSc b rnCur) body st2
              EOrd _ ix -> goIx curSpec forbIx forbSc rnCur ix st1
              EUnOp _ _ x -> go curSpec forbIx forbSc rnCur x st1
              EBinOp _ _ x y -> go curSpec forbIx forbSc rnCur x st1 >>= go curSpec forbIx forbSc rnCur y
              ECmp _ _ x y -> go curSpec forbIx forbSc rnCur x st1 >>= go curSpec forbIx forbSc rnCur y
              ESelect _ c t f -> do
                sc <- selectShortCircuits t f
                st2 <- go curSpec forbIx forbSc rnCur c st1
                if sc
                  then pure st2
                  else go curSpec forbIx forbSc rnCur t st2 >>= go curSpec forbIx forbSc rnCur f
              ECast _ x -> go curSpec forbIx forbSc rnCur x st1
              ERealPart _ x -> go curSpec forbIx forbSc rnCur x st1
              EImagPart _ x -> go curSpec forbIx forbSc rnCur x st1
              EMkComplex _ r im -> go curSpec forbIx forbSc rnCur r st1 >>= go curSpec forbIx forbSc rnCur im
              EIndex _ _ ix -> goIx curSpec forbIx forbSc rnCur ix st1
              EScalarPrim _ _ args -> goH curSpec forbIx forbSc rnCur args st1
              EAnnotate _ _ x -> go curSpec forbIx forbSc rnCur x st1
              EReadMTab _ _ _ ix -> goIx curSpec forbIx forbSc rnCur ix st1
              _ -> pure st1

    goIx ::
      forall m k.
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      RenameEnv m o ->
      RawIx m k ->
      (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o]) ->
      CSEM (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o])
    goIx curSpec forbIx forbSc rnCur ix st = case ix of
      RIxPair a b -> goIx curSpec forbIx forbSc rnCur a st >>= goIx curSpec forbIx forbSc rnCur b
      RIxFst p -> goIx curSpec forbIx forbSc rnCur p st
      RIxSnd p -> goIx curSpec forbIx forbSc rnCur p st
      RIxInL _ a -> goIx curSpec forbIx forbSc rnCur a st
      RIxInR _ b -> goIx curSpec forbIx forbSc rnCur b st
      RIxTag _ a -> goIx curSpec forbIx forbSc rnCur a st
      RIxUntag a -> goIx curSpec forbIx forbSc rnCur a st
      RIxApplyIso _ a -> goIx curSpec forbIx forbSc rnCur a st
      RIxApplyPrism _ a -> goIx curSpec forbIx forbSc rnCur a st
      RIxFromOrd _ e -> go curSpec forbIx forbSc rnCur e st
      _ -> pure st

    goH ::
      forall m ts.
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      RenameEnv m o ->
      HExprArgs m ts ->
      (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o]) ->
      CSEM (Set.Set (Digest, IS.IntSet, IS.IntSet), Set.Set Digest, [HoistCandidate o])
    goH _ _ _ _ HANil st = pure st
    goH curSpec forbIx forbSc rnCur (HACons e rest) st =
      go curSpec forbIx forbSc rnCur e st >>= goH curSpec forbIx forbSc rnCur rest

--------------------------------------------------------------------------------
-- 5. TensorST Statement CSE & Loop-Invariant Reduction Hoisting (LICM)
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

collectSTWrites :: [STStmt n] -> STWrites
collectSTWrites = foldl' (\acc stm -> mergeSTWrites acc (go stm)) emptySTWrites
  where
    go :: STStmt m -> STWrites
    go = \case
      STNewRef rid _ -> emptySTWrites {stLocalRefs = IS.singleton (nameId rid)}
      STWriteRef rid _ -> emptySTWrites {stWrittenRefs = IS.singleton (nameId rid)}
      STNewMTab tid _ _ -> emptySTWrites {stLocalMTabs = IS.singleton (nameId tid)}
      STWriteMTab tid _ _ _ -> emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}
      STAtomicAddMTab tid _ _ _ -> emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}
      STFor _ _ b -> collectSTWrites b
      STWhile _ b -> collectSTWrites b
      STWhen _ b -> collectSTWrites b
      STParFor _ _ b -> collectSTWrites b
      STReduce _ _ _ _ rid -> emptySTWrites {stWrittenRefs = IS.singleton (nameId rid)}
      STContractUpdate _ _ _ _ sC _ -> emptySTWrites {stWrittenMTabs = IS.singleton (nameId (smsTabId sC))}

-- | Available immutable 'STNewRef' binding in scope @n@, storing BOTH free
-- index variables ('arFreeIx') and free scalar variables ('arFreeSc') alongside
-- ST read sets so binder shadowing is accurately respected when descending
-- under ANY index or scalar binder.
data AvailRef (n :: S) = AvailRef
  { arRefId :: !Int,
    _arExpr :: !(CSEExprBox n),
    arReadRefs :: !IS.IntSet,
    arReadMTabs :: !IS.IntSet,
    arFreeIx :: !IS.IntSet,
    arFreeSc :: !IS.IntSet
  }

newtype AvailMap (n :: S) = AvailMap {unAvailMap :: Map.Map Digest (AvailRef n)}

instance Sinkable AvailMap where
  sinkabilityProof _ = error "AvailMap.sinkabilityProof: use O(1) sinkAvailMap"

sinkAvailMap :: (DExt n l) => Map.Map Digest (AvailRef n) -> Map.Map Digest (AvailRef l)
sinkAvailMap = unAvailMap . sink . AvailMap
{-# INLINE sinkAvailMap #-}

invalidateAvail :: STWrites -> Map.Map Digest (AvailRef n) -> Map.Map Digest (AvailRef n)
invalidateAvail w =
  Map.filter $ \ar ->
    not (IS.member (arRefId ar) (stWrittenRefs w))
      && IS.disjoint (arReadRefs ar) (stWrittenRefs w)
      && IS.disjoint (arReadMTabs ar) (stWrittenMTabs w)

filterAvailIx :: Int -> Map.Map Digest (AvailRef n) -> Map.Map Digest (AvailRef n)
filterAvailIx ixId = Map.filter (\ar -> not (IS.member ixId (arFreeIx ar)))

filterAvailSc :: Int -> Map.Map Digest (AvailRef n) -> Map.Map Digest (AvailRef n)
filterAvailSc scId = Map.filter (\ar -> not (IS.member scId (arFreeSc ar)))

-- | CSE and hoist loop-invariant reductions across an entire 'STProgram'.
cseSTProg ::
  (Distinct l, TensorScalar a) =>
  Scope l ->
  [STStmt l] ->
  Maybe (RawExpr l a) ->
  CSEM ([STStmt l], Maybe (RawExpr l a))
cseSTProg sc0 stms mRes = do
  (stms', (sc1, availEnd)) <- cseSTBlock sc0 stms Map.empty
  mRes' <- case mRes of
    Nothing -> pure Nothing
    Just r -> do
      let rSub = substAvailInExpr availEnd r
      Just <$> cseExprScope sc1 rSub
  pure (stms', mRes')

-- | State-epoch key identifying a pure subexpression at a specific point in a
-- straight-line 'TensorST' statement sequence: two occurrences share an
-- 'STEpochKey' iff they have the same Merkle digest AND no intervening
-- 'STWriteRef'/'STWriteMTab' modified any ref or mtab they read.
type STEpochKey = (Digest, [(Int, Int)], [(Int, Int)])

isStraightSTStmt :: STStmt n -> Bool
isStraightSTStmt = \case
  STNewRef {} -> True
  STWriteRef {} -> True
  STWriteMTab {} -> True
  STAtomicAddMTab {} -> True
  _ -> False

-- | Extract shared subexpressions occurring across @>= 2@ distinct statements
-- within a straight-line run of 'STNewRef'/'STWriteRef'/'STWriteMTab'
-- statements while preserving exact RAW/WAR/WAW memory ordering via per-ref
-- and per-mtab write-epoch counters.
cseSTStraightRun ::
  forall l.
  (Distinct l) =>
  [STStmt l] ->
  (Scope l, Map.Map Digest (AvailRef l)) ->
  CSEM ([STStmt l], (Scope l, Map.Map Digest (AvailRef l)))
cseSTStraightRun run0 (sc0, avail0) = do
  -- Pass 0: substitute any outer AvailRefs along the run (respecting writes).
  let subRun :: Map.Map Digest (AvailRef l) -> [STStmt l] -> [STStmt l]
      subRun _ [] = []
      subRun av (s : ss) = case s of
        STNewRef rid e ->
          STNewRef rid (substAvailInExpr av e) : subRun av ss
        STWriteRef rid e ->
          let av' = invalidateAvail (emptySTWrites {stWrittenRefs = IS.singleton (nameId rid)}) av
           in STWriteRef rid (substAvailInExpr av e) : subRun av' ss
        STWriteMTab tid sh ix e ->
          let av' = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}) av
           in STWriteMTab tid sh (substAvailInIx av ix) (substAvailInExpr av e) : subRun av' ss
        STAtomicAddMTab tid sh ix e ->
          let av' = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}) av
           in STAtomicAddMTab tid sh (substAvailInIx av ix) (substAvailInExpr av e) : subRun av' ss
        other -> other : subRun av ss
      run1 = subRun avail0 run0
  -- Pass 1: count distinct statements referencing each state-epoch subexpression.
  stmtCounts <- countRun run1 IM.empty IM.empty Map.empty
  let hasShared = any (>= (2 :: Int)) (Map.elems stmtCounts)
  (runHoisted, sc1) <-
    if not hasShared
      then pure (run1, sc0)
      else
        let writtenInRun = stWrittenRefs (collectSTWrites run1)
         in rewriteRun writtenInRun stmtCounts run1 IM.empty IM.empty Map.empty sc0
  -- Pass 2: run per-statement cseExprScope and maintain AvailRef map.
  finalizeRun runHoisted (sc1, avail0)
  where
    mkEpochKey :: IM.IntMap Int -> IM.IntMap Int -> RawExpr l b -> CSEM (Maybe STEpochKey)
    mkEpochKey rVer mVer expr
      | isTrivialExpr expr = pure Nothing
      | otherwise = do
          info <- getExprSummary expr
          if IS.null (esFreeSc info) && not (esHasRunST info)
            then
              let rks = [(r, IM.findWithDefault 0 r rVer) | r <- IS.toList (esReadRefs info)]
                  mks = [(m, IM.findWithDefault 0 m mVer) | m <- IS.toList (esReadMTabs info)]
               in pure (Just (rawExprDigest expr, rks, mks))
            else pure Nothing

    advanceVers :: STStmt l -> IM.IntMap Int -> IM.IntMap Int -> (IM.IntMap Int, IM.IntMap Int)
    advanceVers s rVer mVer = case s of
      STWriteRef rid _ -> (IM.insertWith (+) (nameId rid) 1 rVer, mVer)
      STWriteMTab tid _ _ _ -> (rVer, IM.insertWith (+) (nameId tid) 1 mVer)
      STAtomicAddMTab tid _ _ _ -> (rVer, IM.insertWith (+) (nameId tid) 1 mVer)
      _ -> (rVer, mVer)

    countRun ::
      [STStmt l] ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      Map.Map STEpochKey Int ->
      CSEM (Map.Map STEpochKey Int)
    countRun [] _ _ !cnts = pure cnts
    countRun (s : ss) rVer mVer !cnts = do
      (_, cnts1) <- case s of
        STNewRef _ e -> countE rVer mVer e (Set.empty, cnts)
        STWriteRef _ e -> countE rVer mVer e (Set.empty, cnts)
        STWriteMTab _ _ ix e -> countIx rVer mVer ix (Set.empty, cnts) >>= countE rVer mVer e
        STAtomicAddMTab _ _ ix e -> countIx rVer mVer ix (Set.empty, cnts) >>= countE rVer mVer e
        _ -> pure (Set.empty, cnts)
      let (rVer', mVer') = advanceVers s rVer mVer
      countRun ss rVer' mVer' cnts1

    countE ::
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawExpr l b ->
      (Set.Set Digest, Map.Map STEpochKey Int) ->
      CSEM (Set.Set Digest, Map.Map STEpochKey Int)
    countE rVer mVer e st@(seen, cnts) = do
      let !dig = rawExprDigest e
      if Set.member dig seen
        then pure st
        else do
          mKey <- mkEpochKey rVer mVer e
          let seen1 = Set.insert dig seen
              cnts1 = case mKey of
                Just k -> Map.insertWith (+) k 1 cnts
                Nothing -> cnts
              st1 = (seen1, cnts1)
          case e of
            ELit {} -> pure st1
            EScalarVar {} -> pure st1
            EOrd _ ix -> countIx rVer mVer ix st1
            EShapeSize {} -> pure st1
            EUnOp _ _ x -> countE rVer mVer x st1
            EBinOp _ _ x y -> countE rVer mVer x st1 >>= countE rVer mVer y
            ECmp _ _ x y -> countE rVer mVer x st1 >>= countE rVer mVer y
            ESelect _ c t f -> do
              sc <- selectShortCircuits t f
              st2 <- countE rVer mVer c st1
              if sc then pure st2 else countE rVer mVer t st2 >>= countE rVer mVer f
            EIf _ c _ _ -> countE rVer mVer c st1
            ELet _ _ rhs _ -> countE rVer mVer rhs st1
            ECast _ x -> countE rVer mVer x st1
            ERealPart _ x -> countE rVer mVer x st1
            EImagPart _ x -> countE rVer mVer x st1
            EMkComplex _ r im -> countE rVer mVer r st1 >>= countE rVer mVer im
            EIndex _ _ ix -> countIx rVer mVer ix st1
            EReduce {} -> pure st1
            EScalarPrim _ _ args -> countH rVer mVer args st1
            EAnnotate _ _ x -> countE rVer mVer x st1
            EReadSTRef {} -> pure st1
            EReadMTab _ _ _ ix -> countIx rVer mVer ix st1
            ERunSTScalar {} -> pure st1
            EGuardedAffine _ _ ix _ _ -> countIx rVer mVer ix st1

    countIx ::
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawIx l k ->
      (Set.Set Digest, Map.Map STEpochKey Int) ->
      CSEM (Set.Set Digest, Map.Map STEpochKey Int)
    countIx rVer mVer ix st = case ix of
      RIxPair a b -> countIx rVer mVer a st >>= countIx rVer mVer b
      RIxFst p -> countIx rVer mVer p st
      RIxSnd p -> countIx rVer mVer p st
      RIxInL _ a -> countIx rVer mVer a st
      RIxInR _ b -> countIx rVer mVer b st
      RIxTag _ a -> countIx rVer mVer a st
      RIxUntag a -> countIx rVer mVer a st
      RIxApplyIso _ a -> countIx rVer mVer a st
      RIxApplyPrism _ a -> countIx rVer mVer a st
      RIxFromOrd _ e -> countE rVer mVer e st
      _ -> pure st

    countH ::
      IM.IntMap Int ->
      IM.IntMap Int ->
      HExprArgs l ts ->
      (Set.Set Digest, Map.Map STEpochKey Int) ->
      CSEM (Set.Set Digest, Map.Map STEpochKey Int)
    countH _ _ HANil st = pure st
    countH rVer mVer (HACons e rest) st = countE rVer mVer e st >>= countH rVer mVer rest

    rewriteRun ::
      IS.IntSet ->
      Map.Map STEpochKey Int ->
      [STStmt l] ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      Map.Map STEpochKey (CSEExprBox l) ->
      Scope l ->
      CSEM ([STStmt l], Scope l)
    rewriteRun _ _ [] _ _ _ sc = pure ([], sc)
    rewriteRun writtenInRun cnts (s : ss) rVer mVer hoisted0 sc0' = do
      (emitted, hoisted1, sc1') <- case s of
        STNewRef rid rhs -> withExprScalar rhs $ do
          mKey <- mkEpochKey rVer mVer rhs
          case mKey of
            Just k
              | Just (CSEExprBox (refE :: RawExpr l c)) <- Map.lookup k hoisted0,
                Just Refl <- eqT_rhs rhs refE ->
                  pure ([STNewRef rid refE], hoisted0, sc0')
              | Map.findWithDefault 0 k cnts >= 2 && not (IS.member (nameId rid) writtenInRun) -> do
                  -- Reuse `rid` itself as the hoisted ref for its whole RHS!
                  (rhs', (hoisted', sc', revPre)) <-
                    rwChildren cnts rVer mVer rhs (hoisted0, sc0', [])
                  let refE = mkReadSTRef rid `asTypeOf` rhs'
                      hoisted'' = Map.insert k (CSEExprBox refE) hoisted'
                  pure (reverse revPre <> [STNewRef rid rhs'], hoisted'', sc')
            _ -> do
              (rhs', (hoisted', sc', revPre)) <-
                rwE cnts rVer mVer rhs (hoisted0, sc0', [])
              pure (reverse revPre <> [STNewRef rid rhs'], hoisted', sc')
        STWriteRef rid rhs -> do
          (rhs', (hoisted', sc', revPre)) <-
            rwE cnts rVer mVer rhs (hoisted0, sc0', [])
          pure (reverse revPre <> [STWriteRef rid rhs'], hoisted', sc')
        STWriteMTab tid sh ix rhs -> do
          (ix', st1) <- rwIx cnts rVer mVer ix (hoisted0, sc0', [])
          (rhs', (hoisted', sc', revPre)) <- rwE cnts rVer mVer rhs st1
          pure (reverse revPre <> [STWriteMTab tid sh ix' rhs'], hoisted', sc')
        STAtomicAddMTab tid sh ix rhs -> do
          (ix', st1) <- rwIx cnts rVer mVer ix (hoisted0, sc0', [])
          (rhs', (hoisted', sc', revPre)) <- rwE cnts rVer mVer rhs st1
          pure (reverse revPre <> [STAtomicAddMTab tid sh ix' rhs'], hoisted', sc')
        other -> pure ([other], hoisted0, sc0')
      let (rVer', mVer') = advanceVers s rVer mVer
      (restOut, scFinal) <- rewriteRun writtenInRun cnts ss rVer' mVer' hoisted1 sc1'
      pure (emitted <> restOut, scFinal)

    eqT_rhs :: forall a b. (TensorScalar a, TensorScalar b) => RawExpr l a -> RawExpr l b -> Maybe (a :~: b)
    eqT_rhs _ _ = eqT @a @b

    rwE ::
      forall b.
      Map.Map STEpochKey Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawExpr l b ->
      (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]) ->
      CSEM (RawExpr l b, (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]))
    rwE cnts rVer mVer expr st@(hoisted, _, _) = withExprScalar expr $ do
      mKey <- mkEpochKey rVer mVer expr
      case mKey of
        Just k ->
          case Map.lookup k hoisted of
            Just (CSEExprBox (refE :: RawExpr l c))
              | Just Refl <- eqT @b @c -> pure (refE, st)
            _ -> do
              (rebuilt, (h1, sc1', pre1)) <- rwChildren cnts rVer mVer expr st
              if Map.findWithDefault 0 k cnts >= 2 && not (isTrivialExpr rebuilt)
                then withExprScalar rebuilt $ do
                  let (newRid, sc2') = unsafeFreshBinderIn sc1'
                      refE = mkReadSTRef newRid `asTypeOf` rebuilt
                      st' = (Map.insert k (CSEExprBox refE) h1, sc2', STNewRef newRid rebuilt : pre1)
                  pure (refE, st')
                else pure (rebuilt, (h1, sc1', pre1))
        Nothing -> rwChildren cnts rVer mVer expr st

    rwChildren ::
      forall b.
      Map.Map STEpochKey Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawExpr l b ->
      (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]) ->
      CSEM (RawExpr l b, (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]))
    rwChildren cnts rVer mVer expr st0 = case expr of
      ELit {} -> pure (expr, st0)
      EScalarVar {} -> pure (expr, st0)
      EOrd _ ix -> do
        (ix', st1) <- rwIx cnts rVer mVer ix st0
        pure (mkOrd ix', st1)
      EShapeSize {} -> pure (expr, st0)
      EUnOp _ op x -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        pure (mkUnOp op x', st1)
      EBinOp _ op x y -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        (y', st2) <- rwE cnts rVer mVer y st1
        pure (mkBinOp op x' y', st2)
      ECmp _ op x y -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        (y', st2) <- rwE cnts rVer mVer y st1
        pure (mkCmp op x' y', st2)
      ESelect _ c t f -> do
        sc <- selectShortCircuits t f
        (c', st1) <- rwE cnts rVer mVer c st0
        if sc
          then pure (mkSelect c' t f, st1)
          else do
            (t', st2) <- rwE cnts rVer mVer t st1
            (f', st3) <- rwE cnts rVer mVer f st2
            pure (mkSelect c' t' f', st3)
      EIf _ c t f -> do
        (c', st1) <- rwE cnts rVer mVer c st0
        pure (mkIf c' t f, st1)
      ELet _ b rhs body -> do
        (rhs', st1) <- rwE cnts rVer mVer rhs st0
        pure (mkLet b rhs' body, st1)
      ECast _ x -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        pure (mkCast x', st1)
      ERealPart _ x -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        pure (mkRealPart x', st1)
      EImagPart _ x -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        pure (mkImagPart x', st1)
      EMkComplex _ r im -> do
        (r', st1) <- rwE cnts rVer mVer r st0
        (im', st2) <- rwE cnts rVer mVer im st1
        pure (mkMkComplex r' im', st2)
      EIndex _ n ix -> do
        (ix', st1) <- rwIx cnts rVer mVer ix st0
        pure (mkIndex n ix', st1)
      EReduce {} -> pure (expr, st0)
      EScalarPrim _ spec args -> do
        (args', st1) <- rwH cnts rVer mVer args st0
        pure (mkScalarPrim spec args', st1)
      EAnnotate _ attrs x -> do
        (x', st1) <- rwE cnts rVer mVer x st0
        pure (mkAnnotateExpr attrs x', st1)
      EReadSTRef {} -> pure (expr, st0)
      EReadMTab _ tid sh ix -> do
        (ix', st1) <- rwIx cnts rVer mVer ix st0
        pure (mkReadMTab tid sh ix', st1)
      ERunSTScalar {} -> pure (expr, st0)
      EGuardedAffine _ aff ix b body -> do
        (ix', st1) <- rwIx cnts rVer mVer ix st0
        pure (mkGuardedAffine aff ix' b body, st1)

    rwIx ::
      Map.Map STEpochKey Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawIx l k ->
      (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]) ->
      CSEM (RawIx l k, (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]))
    rwIx cnts rVer mVer ix st0 = case ix of
      RIxPair a b -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        (b', st2) <- rwIx cnts rVer mVer b st1
        pure (RIxPair a' b', st2)
      RIxFst p -> do
        (p', st1) <- rwIx cnts rVer mVer p st0
        pure (RIxFst p', st1)
      RIxSnd p -> do
        (p', st1) <- rwIx cnts rVer mVer p st0
        pure (RIxSnd p', st1)
      RIxInL sb a -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        pure (RIxInL sb a', st1)
      RIxInR sa b -> do
        (b', st1) <- rwIx cnts rVer mVer b st0
        pure (RIxInR sa b', st1)
      RIxTag p a -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        pure (RIxTag p a', st1)
      RIxUntag a -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        pure (RIxUntag a', st1)
      RIxApplyIso iso a -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        pure (RIxApplyIso iso a', st1)
      RIxApplyPrism pr a -> do
        (a', st1) <- rwIx cnts rVer mVer a st0
        pure (RIxApplyPrism pr a', st1)
      RIxFromOrd s e -> do
        (e', st1) <- rwE cnts rVer mVer e st0
        pure (RIxFromOrd s e', st1)
      other -> pure (other, st0)

    rwH ::
      Map.Map STEpochKey Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      HExprArgs l ts ->
      (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]) ->
      CSEM (HExprArgs l ts, (Map.Map STEpochKey (CSEExprBox l), Scope l, [STStmt l]))
    rwH _ _ _ HANil st0 = pure (HANil, st0)
    rwH cnts rVer mVer (HACons e rest) st0 = do
      (e', st1) <- rwE cnts rVer mVer e st0
      (rest', st2) <- rwH cnts rVer mVer rest st1
      pure (HACons e' rest', st2)

    finalizeRun ::
      [STStmt l] ->
      (Scope l, Map.Map Digest (AvailRef l)) ->
      CSEM ([STStmt l], (Scope l, Map.Map Digest (AvailRef l)))
    finalizeRun [] st = pure ([], st)
    finalizeRun (s : ss) (scCur, av) = do
      (s', av') <- case s of
        STNewRef rid e -> do
          let eSub = substAvailInExpr av e
          e' <- cseExprScope scCur eSub
          info' <- getExprSummary e'
          av1 <-
            if not (isTrivialExpr e') && not (esHasRunST info') && IS.null (esFreeSc info')
              then do
                infoOrig <- getExprSummary e
                let refBox = CSEExprBox (mkReadSTRef rid `asTypeOf` e')
                    ar' =
                      AvailRef
                        (nameId rid)
                        refBox
                        (esReadRefs info')
                        (esReadMTabs info')
                        (esFreeIx info')
                        (esFreeSc info')
                    arOrig =
                      AvailRef
                        (nameId rid)
                        refBox
                        (IS.union (esReadRefs infoOrig) (esReadRefs info'))
                        (IS.union (esReadMTabs infoOrig) (esReadMTabs info'))
                        (esFreeIx infoOrig)
                        (esFreeSc infoOrig)
                pure (Map.insert (rawExprDigest e) arOrig (Map.insert (rawExprDigest e') ar' av))
              else pure av
          pure (STNewRef rid e', av1)
        STWriteRef rid e -> do
          let eSub = substAvailInExpr av e
          e' <- cseExprScope scCur eSub
          let av1 = invalidateAvail (emptySTWrites {stWrittenRefs = IS.singleton (nameId rid)}) av
          pure (STWriteRef rid e', av1)
        STWriteMTab tid sh ix e -> do
          let ixSub = substAvailInIx av ix
              eSub = substAvailInExpr av e
          ix' <- cseIxInOuter scCur ixSub
          e' <- cseExprScope scCur eSub
          let av1 = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}) av
          pure (STWriteMTab tid sh ix' e', av1)
        STAtomicAddMTab tid sh ix e -> do
          let ixSub = substAvailInIx av ix
              eSub = substAvailInExpr av e
          ix' <- cseIxInOuter scCur ixSub
          e' <- cseExprScope scCur eSub
          let av1 = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (nameId tid)}) av
          pure (STAtomicAddMTab tid sh ix' e', av1)
        other -> pure (other, av)
      (rest', stEnd) <- finalizeRun ss (scCur, av')
      pure (s' : rest', stEnd)

-- | Process a flat block of 'STStmt's:
--   1. Run epoch-tracked cross-statement CSE over maximal straight-line runs of
--      'STNewRef'/'STWriteRef'/'STWriteMTab' statements.
--   2. Recursively process 'STFor'/'STWhile'/'STWhen' bodies and hoist invariant
--      'EReduce's (and invariant 'STNewRef's containing 'EReduce's) before loops.
--   3. Run 'cseExprScope' on every expression.
cseSTBlock ::
  forall l.
  (Distinct l) =>
  Scope l ->
  [STStmt l] ->
  Map.Map Digest (AvailRef l) ->
  CSEM ([STStmt l], (Scope l, Map.Map Digest (AvailRef l)))
cseSTBlock sc0 [] avail0 = pure ([], (sc0, avail0))
cseSTBlock sc0 stms@(stm : rest) avail0
  | isStraightSTStmt stm = do
      let (run, afterRun) = span isStraightSTStmt stms
      (emitted, (sc1, avail1)) <- cseSTStraightRun run (sc0, avail0)
      (rest', stFinal) <- cseSTBlock sc1 afterRun avail1
      pure (emitted <> rest', stFinal)
  | otherwise = do
      (emitted, (sc1, avail1)) <- case stm of
        STNewMTab tid sh n -> do
          n' <- cseNodeM sc0 n
          pure ([STNewMTab tid sh n'], (sc0, avail0))
        STWhen c body -> do
          let cSub = substAvailInExpr avail0 c
          c' <- cseExprScope sc0 cSub
          let w = collectSTWrites body
          (body', (sc1', _)) <- cseSTBlock sc0 body avail0
          let avail' = invalidateAvail w avail0
          pure ([STWhen c' body'], (sc1', avail'))
        STFor sh b@(Binder _) body -> do
          let w = collectSTWrites body
              forbRefs = IS.union (stWrittenRefs w) (stLocalRefs w)
              forbMTabs = IS.union (stWrittenMTabs w) (stLocalMTabs w)
              nonEmpty = case sixStaticSize sh of
                Just n -> n > 0
                Nothing -> False
              subBodyToOuter = extendSubSubstIx b (RIxConst 0 SIxUnit) idSub
          -- First hoist invariant EReduce expressions directly out of the STFor body.
          -- For dynamic shapes (`not nonEmpty`), we still allow hoisting and wrap
          -- non-speculation-safe hoisted statements + the loop in `STWhen (size > 0)`
          -- so zero-length loops never speculate while non-empty loops avoid O(N^2).
          (bodyHoisted, hoistedStms1, sc1') <-
            hoistSTLoopReduces sc0 True (IS.singleton (binderId b)) forbRefs forbMTabs subBodyToOuter body
          (hoistedProc1, (sc1b', availAfter1)) <- cseSTBlock sc1' hoistedStms1 avail0
          let availForBody = filterAvailIx (binderId b) (sinkAvailMap (invalidateAvail w availAfter1))
          -- Recursively CSE the loop body with loop-invariant AvailRefs in scope.
          (bodyCSE, sc2') <-
            withExtendedScope sc1b' b $ \scBody0 -> do
              (bCSE, (scBodyEnd, _)) <- cseSTBlock scBody0 bodyHoisted availForBody
              pure (bCSE, unsafeAdvanceScope sc1b' (scopeNext scBodyEnd))
          -- Also hoist any invariant STNewRef (containing an EReduce) emitted at the
          -- top of bodyCSE out before STFor.
          let w2 = collectSTWrites bodyCSE
              forbRefs2 = IS.union (stWrittenRefs w2) (stLocalRefs w2)
              forbMTabs2 = IS.union (stWrittenMTabs w2) (stLocalMTabs w2)
          (hoistedStms2, bodyFinal, sc2b') <-
            hoistInvariantNewRefsInLoop sc2' True b (stWrittenRefs w2) forbRefs2 forbMTabs2 bodyCSE
          (hoistedProc2, (sc3', availAfterHoist)) <- cseSTBlock sc2b' hoistedStms2 availAfter1
          let hoistedProcessed = hoistedProc1 <> hoistedProc2
          allSpecSafe <- stmsSpecSafe hoistedProcessed
          if nonEmpty || null hoistedProcessed || allSpecSafe
            then do
              let avail' = invalidateAvail w2 availAfterHoist
              pure (hoistedProcessed <> [STFor sh b bodyFinal], (sc3', avail'))
            else do
              let guardCond = mkCmp CGt (mkShapeSize sh) (mkLit (0 :: Int64))
                  avail' = invalidateAvail w2 avail0
              pure ([STWhen guardCond (hoistedProcessed <> [STFor sh b bodyFinal])], (sc3', avail'))
        STWhile c body -> do
          let w = collectSTWrites body
              forbRefs = IS.union (stWrittenRefs w) (stLocalRefs w)
              forbMTabs = IS.union (stWrittenMTabs w) (stLocalMTabs w)
          -- Hoist invariant EReduce expressions out of STWhile. If any hoisted
          -- expression is not speculation-safe, guard `hoisted <> [STWhile ...]`
          -- with `STWhen c'` so 0-trip while loops never speculate.
          (bodyHoisted, hoistedStms1, sc1') <-
            case dExtRefl @l of
              Ext -> hoistSTLoopReduces sc0 True IS.empty forbRefs forbMTabs idSub body
          -- `c'` is evaluated before any hoisted statements (both as the optional
          -- `STWhen c'` guard and as the `STWhile` condition), so substitute using
          -- `avail0` only.
          c' <- cseExprScope sc0 (substAvailInExpr avail0 c)
          (hoistedProc1, (sc1b', availAfter1)) <- cseSTBlock sc1' hoistedStms1 avail0
          let availForBody = invalidateAvail w availAfter1
          (bodyCSE, (sc2', _)) <- cseSTBlock sc1b' bodyHoisted availForBody
          let w2 = collectSTWrites bodyCSE
              forbRefs2 = IS.union (stWrittenRefs w2) (stLocalRefs w2)
              forbMTabs2 = IS.union (stWrittenMTabs w2) (stLocalMTabs w2)
          (hoistedStms2, bodyFinal) <-
            hoistInvariantNewRefsSameScope True (stWrittenRefs w2) forbRefs2 forbMTabs2 bodyCSE
          (hoistedProc2, (sc3', availAfterHoist)) <- cseSTBlock sc2' hoistedStms2 availAfter1
          let hoistedProcessed = hoistedProc1 <> hoistedProc2
          allSpecSafe <- stmsSpecSafe hoistedProcessed
          if null hoistedProcessed || allSpecSafe
            then do
              let avail' = invalidateAvail w2 availAfterHoist
              pure (hoistedProcessed <> [STWhile c' bodyFinal], (sc3', avail'))
            else do
              let avail' = invalidateAvail w2 avail0
              pure ([STWhen c' (hoistedProcessed <> [STWhile c' bodyFinal])], (sc3', avail'))
        STParFor sh b@(Binder _) body -> do
          let w = collectSTWrites body
          (bodyCSE, sc1') <-
            withExtendedScope sc0 b $ \scBody0 -> do
              (bCSE, (scBodyEnd, _)) <- cseSTBlock scBody0 body Map.empty
              pure (bCSE, unsafeAdvanceScope sc0 (scopeNext scBodyEnd))
          let avail' = invalidateAvail w avail0
          pure ([STParFor sh b bodyCSE], (sc1', avail'))
        STReduce m sh b@(Binder _) body rid -> do
          body' <- withExtendedScope sc0 b $ \scBody -> cseExprScope scBody body
          let avail' = invalidateAvail (emptySTWrites {stWrittenRefs = IS.singleton (nameId rid)}) avail0
          pure ([STReduce (cseMonoidSpec m) sh b body' rid], (sc0, avail'))
        STContractUpdate sr mode sA sB sC tri -> do
          let cseSl s =
                STMTabSlice (smsTabId s)
                  <$> cseExprScope sc0 (substAvailInExpr avail0 (smsRowOff s))
                  <*> cseExprScope sc0 (substAvailInExpr avail0 (smsColOff s))
                  <*> cseExprScope sc0 (substAvailInExpr avail0 (smsRows s))
                  <*> cseExprScope sc0 (substAvailInExpr avail0 (smsCols s))
                  <*> cseExprScope sc0 (substAvailInExpr avail0 (smsRowStride s))
                  <*> pure (smsOp s)
          sA' <- cseSl sA
          sB' <- cseSl sB
          sC' <- cseSl sC
          let avail' = invalidateAvail (emptySTWrites {stWrittenMTabs = IS.singleton (nameId (smsTabId sC))}) avail0
          pure ([STContractUpdate sr mode sA' sB' sC' tri], (sc0, avail'))
        other -> pure ([other], (sc0, avail0))
      (rest', stFinal) <- cseSTBlock sc1 rest avail1
      pure (emitted <> rest', stFinal)

-- | Replace any subexpression whose Merkle digest is already held in an
-- immutable 'AvailRef' with 'EReadSTRef' (memoized per scope in @O(|V| + |E|)@),
-- accurately filtering out any 'AvailRef' whose free index OR scalar variables
-- are shadowed by an inner 'ELet', 'EReduce', or 'EGuardedAffine' binder.
substAvailInExpr :: forall n a. (TensorScalar a) => Map.Map Digest (AvailRef n) -> RawExpr n a -> RawExpr n a
substAvailInExpr avail
  | Map.null avail = id
  | otherwise = \root -> evalState (go root) Map.empty
  where
    go :: forall b. (TensorScalar b) => RawExpr n b -> State (Map.Map Digest (CSEExprBox n)) (RawExpr n b)
    go expr = do
      let !dig = rawExprDigest expr
      case Map.lookup dig avail of
        Just (AvailRef _ (CSEExprBox (refE :: RawExpr n c)) _ _ _ _)
          | Just Refl <- eqT @b @c -> pure refE
        _ -> do
          mHit <- gets (Map.lookup dig)
          case mHit of
            Just (CSEExprBox (cached :: RawExpr n c))
              | Just Refl <- eqT @b @c -> pure cached
            _ -> do
              res <- case expr of
                EOrd _ ix -> mkOrd <$> goIx ix
                EUnOp _ op x -> mkUnOp op <$> go x
                EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
                ECmp _ op x y -> mkCmp op <$> go x <*> go y
                ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
                EIf _ c t f -> mkIf <$> go c <*> go t <*> go f
                ELet _ b@(Binder _) rhs body -> do
                  rhs' <- go rhs
                  let avail' = filterAvailSc (binderId b) (sinkAvailMap avail)
                      body' = substAvailInExpr avail' body
                  pure (mkLet b rhs' body')
                ECast _ x -> mkCast <$> go x
                ERealPart _ x -> mkRealPart <$> go x
                EImagPart _ x -> mkImagPart <$> go x
                EMkComplex _ r im -> mkMkComplex <$> go r <*> go im
                EIndex _ n ix -> mkIndex n <$> goIx ix
                EReduce _ mon sh b@(Binder _) body ->
                  let avail' = filterAvailIx (binderId b) (sinkAvailMap avail)
                   in pure (mkReduce mon sh b (substAvailInExpr avail' body))
                EScalarPrim _ spec args -> mkScalarPrim spec <$> goH args
                EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go x
                EReadMTab _ tid sh ix -> mkReadMTab tid sh <$> goIx ix
                EGuardedAffine _ aff ix b@(Binder _) body -> do
                  ix' <- goIx ix
                  let avail' = filterAvailIx (binderId b) (sinkAvailMap avail)
                      body' = substAvailInExpr avail' body
                  pure (mkGuardedAffine aff ix' b body')
                other -> pure other
              modify' (Map.insert dig (CSEExprBox res))
              pure res

    goIx :: RawIx n k -> State (Map.Map Digest (CSEExprBox n)) (RawIx n k)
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

    goH :: HExprArgs n ts -> State (Map.Map Digest (CSEExprBox n)) (HExprArgs n ts)
    goH HANil = pure HANil
    goH (HACons e rest) = HACons <$> go e <*> goH rest

substAvailInIx :: forall n k. Map.Map Digest (AvailRef n) -> RawIx n k -> RawIx n k
substAvailInIx avail
  | Map.null avail = id
  | otherwise = go
  where
    go :: RawIx n m -> RawIx n m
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
stmsSpecSafe :: [STStmt n] -> CSEM Bool
stmsSpecSafe [] = pure True
stmsSpecSafe (STNewRef _ e : ss) = do
  info <- getExprSummary e
  if not (esUnsafeSpec info) then stmsSpecSafe ss else pure False
stmsSpecSafe (_ : _) = pure False

-- | Hoist loop-invariant 'STNewRef' statements (containing an 'EReduce') from
-- the top-level of an 'STWhile' body (same scope @l@) to before the loop.
hoistInvariantNewRefsSameScope ::
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  [STStmt l] ->
  CSEM ([STStmt l], [STStmt l])
hoistInvariantNewRefsSameScope allowSpeculate writtenRefs forbRefs forbMTabs = go
  where
    go [] = pure ([], [])
    go (s@(STNewRef rid rhs) : rest) = do
      info <- getExprSummary rhs
      let canHoist =
            esHasReduce info
              && not (IS.member (nameId rid) writtenRefs)
              && IS.null (esFreeSc info)
              && IS.disjoint (esReadRefs info) forbRefs
              && IS.disjoint (esReadMTabs info) forbMTabs
              && not (esHasRunST info)
              && (allowSpeculate || not (esUnsafeSpec info))
      (hs, ks) <- go rest
      if canHoist
        then pure (s : hs, ks)
        else pure (hs, s : ks)
    go (s : rest) = do
      (hs, ks) <- go rest
      pure (hs, s : ks)

-- | Hoist loop-invariant 'STNewRef' statements (containing an 'EReduce') from
-- the top-level of an 'STFor' body (scope @l1@) out to the enclosing scope @l@,
-- allocating fresh outer 'Name RefR l' binders and renaming references in the
-- remaining loop body via 'substSTStmts'.
hoistInvariantNewRefsInLoop ::
  forall l l1.
  (Distinct l, DExt l l1) =>
  Scope l ->
  Bool ->
  NameBinder IxR l l1 ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  [STStmt l1] ->
  CSEM ([STStmt l], [STStmt l1], Scope l)
hoistInvariantNewRefsInLoop sc0 allowSpeculate b writtenRefs forbRefs forbMTabs stms = do
  let forbIx = IS.singleton (binderId b)
      subToOuter = extendSubSubstIx b (RIxConst 0 SIxUnit) idSub
  (revHoisted, revKept, scEnd, renameSub, anyHoisted) <-
    go forbIx subToOuter sc0 idSub False [] [] stms
  let hoisted = reverse revHoisted
      kept0 = reverse revKept
      keptFinal =
        if anyHoisted
          then withExtendedScope scEnd b $ \scBody -> substSTStmts scBody renameSub kept0
          else kept0
  pure (hoisted, keptFinal, scEnd)
  where
    go ::
      IS.IntSet ->
      Sub l1 l ->
      Scope l ->
      Sub l1 l1 ->
      Bool ->
      [STStmt l] ->
      [STStmt l1] ->
      [STStmt l1] ->
      CSEM ([STStmt l], [STStmt l1], Scope l, Sub l1 l1, Bool)
    go _ _ scCur refSub anyH revH revK [] = pure (revH, revK, scCur, refSub, anyH)
    go forbIx subToOuter scCur refSub anyH revH revK (s@(STNewRef rid rhs) : rest) = do
      info <- getExprSummary rhs
      let canHoist =
            esHasReduce info
              && not (IS.member (nameId rid) writtenRefs)
              && IS.disjoint (esFreeIx info) forbIx
              && IS.null (esFreeSc info)
              && IS.disjoint (esReadRefs info) forbRefs
              && IS.disjoint (esReadMTabs info) forbMTabs
              && not (esHasRunST info)
              && (allowSpeculate || not (esUnsafeSpec info))
      if canHoist
        then
          let (ridOuter, scNext) = unsafeFreshBinderIn scCur
              rhsOuter = substExpr scNext subToOuter rhs
              refSub' = addRenameRef rid (sinkName ridOuter) refSub
           in go forbIx subToOuter scNext refSub' True (STNewRef ridOuter rhsOuter : revH) revK rest
        else go forbIx subToOuter scCur refSub anyH revH (s : revK) rest
    go forbIx subToOuter scCur refSub anyH revH revK (s : rest) =
      go forbIx subToOuter scCur refSub anyH revH (s : revK) rest

-- | Hoist unconditionally-executed, loop-invariant 'EReduce' and worth-hoisting
-- scalar subexpressions inside an 'STFor' or 'STWhile' body into fresh
-- 'STNewRef' statements emitted before the loop (memoized per scope in
-- @O(|V| + |E|)@).
hoistSTLoopReduces ::
  forall l lBody.
  (Distinct l, DExt l lBody) =>
  Scope l ->
  Bool ->
  IS.IntSet ->
  IS.IntSet ->
  IS.IntSet ->
  Sub lBody l ->
  [STStmt lBody] ->
  CSEM ([STStmt lBody], [STStmt l], Scope l)
hoistSTLoopReduces scOuter0 allowSpeculate initForbIx forbRefs forbMTabs initSub stms = do
  (stms', (scOuterEnd, _, revHoisted)) <-
    goStmts allowSpeculate initForbIx initSub stms (scOuter0, Map.empty, [])
  pure (stms', reverse revHoisted, scOuterEnd)
  where
    goStmts ::
      forall m.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      Sub m l ->
      [STStmt m] ->
      (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]) ->
      CSEM ([STStmt m], (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]))
    goStmts _ _ _ [] st = pure ([], st)
    goStmts curSpec forbIx subM (s : ss) st = do
      (s', st1) <- goStmt curSpec forbIx subM s st
      (ss', st2) <- goStmts curSpec forbIx subM ss st1
      pure (s' : ss', st2)

    goStmt ::
      forall m.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      Sub m l ->
      STStmt m ->
      (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]) ->
      CSEM (STStmt m, (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]))
    goStmt curSpec forbIx subM stm st = case stm of
      STNewRef rid e -> do
        (e', st1) <- runExprScope curSpec forbIx IS.empty subM e st
        pure (STNewRef rid e', st1)
      STWriteRef rid e -> do
        (e', st1) <- runExprScope curSpec forbIx IS.empty subM e st
        pure (STWriteRef rid e', st1)
      STNewMTab {} -> pure (stm, st)
      STWriteMTab tid sh ix e -> do
        (ix', (st1, memo1)) <- goIx curSpec forbIx IS.empty subM ix (st, Map.empty)
        (e', (st2, _)) <- goExpr curSpec forbIx IS.empty subM e (st1, memo1)
        pure (STWriteMTab tid sh ix' e', st2)
      STAtomicAddMTab tid sh ix e -> do
        (ix', (st1, memo1)) <- goIx curSpec forbIx IS.empty subM ix (st, Map.empty)
        (e', (st2, _)) <- goExpr curSpec forbIx IS.empty subM e (st1, memo1)
        pure (STAtomicAddMTab tid sh ix' e', st2)
      -- Do not hoist out of conditional STWhen body (cond itself is unconditional).
      STWhen c b -> do
        (c', st1) <- runExprScope curSpec forbIx IS.empty subM c st
        pure (STWhen c' b, st1)
      -- Nested STFor: always safe to descend with narrowed speculation flag
      -- (`curSpec && innerNonEmpty`), since `goExpr` enforces `not esUnsafeSpec` when False.
      STFor sh b@(Binder _) body ->
        case dExtTrans (Ext @l @m) (binderExt b) of
          Ext -> do
            let innerNonEmpty = case sixStaticSize sh of
                  Just n -> n > 0
                  Nothing -> False
                subInner = extendSubSubstIx b (RIxConst 0 SIxUnit) subM
            (body', st1) <- goStmts (curSpec && innerNonEmpty) (IS.insert (binderId b) forbIx) subInner body st
            pure (STFor sh b body', st1)
      -- Nested STWhile: condition is unconditional; body may execute 0 times.
      STWhile c b -> do
        (c', st1) <- runExprScope curSpec forbIx IS.empty subM c st
        pure (STWhile c' b, st1)
      STParFor {} -> pure (stm, st)
      STReduce {} -> pure (stm, st)
      STContractUpdate {} -> pure (stm, st)

    runExprScope ::
      forall m b.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      Sub m l ->
      RawExpr m b ->
      (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]) ->
      CSEM (RawExpr m b, (Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]))
    runExprScope curSpec forbIx forbSc subM expr st = do
      (res, (st', _)) <- goExpr curSpec forbIx forbSc subM expr (st, Map.empty)
      pure (res, st')

    goExpr ::
      forall m b.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      Sub m l ->
      RawExpr m b ->
      ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)) ->
      CSEM (RawExpr m b, ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)))
    goExpr curSpec forbIx forbSc subM expr fullSt@((scCur, hoistedMap, revStms), memoMap) = withExprScalar expr $ do
      let !dig = rawExprDigest expr
      case Map.lookup dig memoMap of
        Just (CSEExprBox (cached :: RawExpr m c))
          | Just Refl <- eqT @b @c -> pure (cached, fullSt)
        _ -> do
          canHoist <-
            if isWorthHoisting expr
              then do
                info <- getExprSummary expr
                let isRed = case expr of EReduce {} -> True; _ -> False
                    invariant =
                      IS.disjoint (esFreeIx info) forbIx
                        && IS.disjoint (esFreeSc info) forbSc
                        && IS.disjoint (esReadRefs info) forbRefs
                        && IS.disjoint (esReadMTabs info) forbMTabs
                        && not (esHasRunST info)
                        && (curSpec || not (esUnsafeSpec info))
                pure (invariant && (isRed || not (esHasReduce info)))
              else pure False
          if canHoist
            then case Map.lookup dig hoistedMap of
              Just (CSEExprBox (refE :: RawExpr l c))
                | Just Refl <- eqT @b @c ->
                    let refM = sinkExpr refE
                     in pure (refM, ((scCur, hoistedMap, revStms), Map.insert dig (CSEExprBox refM) memoMap))
              _ -> do
                let (rid, scNext) = unsafeFreshBinderIn scCur
                    exprOuter = substExpr scNext subM expr
                    refOuter = mkReadSTRef rid `asTypeOf` exprOuter
                    refM = sinkExpr refOuter
                    st' = (scNext, Map.insert dig (CSEExprBox refOuter) hoistedMap, STNewRef rid exprOuter : revStms)
                pure (refM, (st', Map.insert dig (CSEExprBox refM) memoMap))
            else do
              (res, (st1, memo1)) <- case expr of
                EReduce _ mon sh b@(Binder _) body ->
                  case dExtTrans (Ext @l @m) (binderExt b) of
                    Ext -> do
                      let innerNonEmpty = case sixStaticSize sh of
                            Just n -> n > 0
                            Nothing -> False
                          subInner = extendSubSubstIx b (RIxConst 0 SIxUnit) subM
                      (body', st1') <-
                        runExprScope (curSpec && innerNonEmpty) (IS.insert (binderId b) forbIx) forbSc subInner body (scCur, hoistedMap, revStms)
                      pure (mkReduce mon sh b body', (st1', memoMap))
                -- Never hoist out of EIf branches or EGuardedAffine body!
                EIf _ c t f -> do
                  (c', s1) <- goExpr curSpec forbIx forbSc subM c fullSt
                  pure (mkIf c' t f, s1)
                EGuardedAffine _ aff ix b body -> do
                  (ix', s1) <- goIx curSpec forbIx forbSc subM ix fullSt
                  pure (mkGuardedAffine aff ix' b body, s1)
                ELet _ b@(Binder _) rhs body -> do
                  (rhs', (st1', memo1')) <- goExpr curSpec forbIx forbSc subM rhs fullSt
                  case dExtTrans (Ext @l @m) (binderExt b) of
                    Ext -> do
                      let subInner = extendSubSubstSc b (mkLit (0 :: Int64)) subM
                      (body', st2') <-
                        runExprScope curSpec forbIx (IS.insert (binderId b) forbSc) subInner body st1'
                      pure (mkLet b rhs' body', (st2', memo1'))
                EOrd _ ix -> do
                  (ix', s1) <- goIx curSpec forbIx forbSc subM ix fullSt
                  pure (mkOrd ix', s1)
                EUnOp _ op x -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  pure (mkUnOp op x', s1)
                EBinOp _ op x y -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  (y', s2) <- goExpr curSpec forbIx forbSc subM y s1
                  pure (mkBinOp op x' y', s2)
                ECmp _ op x y -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  (y', s2) <- goExpr curSpec forbIx forbSc subM y s1
                  pure (mkCmp op x' y', s2)
                ESelect _ c t f -> do
                  sc <- selectShortCircuits t f
                  (c', s1) <- goExpr curSpec forbIx forbSc subM c fullSt
                  if sc
                    then pure (mkSelect c' t f, s1)
                    else do
                      (t', s2) <- goExpr curSpec forbIx forbSc subM t s1
                      (f', s3) <- goExpr curSpec forbIx forbSc subM f s2
                      pure (mkSelect c' t' f', s3)
                ECast _ x -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  pure (mkCast x', s1)
                ERealPart _ x -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  pure (mkRealPart x', s1)
                EImagPart _ x -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  pure (mkImagPart x', s1)
                EMkComplex _ r im -> do
                  (r', s1) <- goExpr curSpec forbIx forbSc subM r fullSt
                  (im', s2) <- goExpr curSpec forbIx forbSc subM im s1
                  pure (mkMkComplex r' im', s2)
                EIndex _ n ix -> do
                  (ix', s1) <- goIx curSpec forbIx forbSc subM ix fullSt
                  pure (mkIndex n ix', s1)
                EScalarPrim _ spec args -> do
                  (args', s1) <- goH curSpec forbIx forbSc subM args fullSt
                  pure (mkScalarPrim spec args', s1)
                EAnnotate _ attrs x -> do
                  (x', s1) <- goExpr curSpec forbIx forbSc subM x fullSt
                  pure (mkAnnotateExpr attrs x', s1)
                EReadMTab _ tid sh ix -> do
                  (ix', s1) <- goIx curSpec forbIx forbSc subM ix fullSt
                  pure (mkReadMTab tid sh ix', s1)
                _ -> pure (expr, fullSt)
              withExprScalar res $
                pure (res, (st1, Map.insert dig (CSEExprBox res) memo1))

    goIx ::
      forall m k.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      Sub m l ->
      RawIx m k ->
      ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)) ->
      CSEM (RawIx m k, ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)))
    goIx curSpec forbIx forbSc subM ix fullSt = case ix of
      RIxPair a b -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        (b', s2) <- goIx curSpec forbIx forbSc subM b s1
        pure (RIxPair a' b', s2)
      RIxFst p -> do
        (p', s1) <- goIx curSpec forbIx forbSc subM p fullSt
        pure (RIxFst p', s1)
      RIxSnd p -> do
        (p', s1) <- goIx curSpec forbIx forbSc subM p fullSt
        pure (RIxSnd p', s1)
      RIxInL sb a -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        pure (RIxInL sb a', s1)
      RIxInR sa b -> do
        (b', s1) <- goIx curSpec forbIx forbSc subM b fullSt
        pure (RIxInR sa b', s1)
      RIxTag p a -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        pure (RIxTag p a', s1)
      RIxUntag a -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        pure (RIxUntag a', s1)
      RIxApplyIso iso a -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        pure (RIxApplyIso iso a', s1)
      RIxApplyPrism pr a -> do
        (a', s1) <- goIx curSpec forbIx forbSc subM a fullSt
        pure (RIxApplyPrism pr a', s1)
      RIxFromOrd s e -> do
        (e', s1) <- goExpr curSpec forbIx forbSc subM e fullSt
        pure (RIxFromOrd s e', s1)
      other -> pure (other, fullSt)

    goH ::
      forall m ts.
      (DExt l m) =>
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      Sub m l ->
      HExprArgs m ts ->
      ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)) ->
      CSEM (HExprArgs m ts, ((Scope l, Map.Map Digest (CSEExprBox l), [STStmt l]), Map.Map Digest (CSEExprBox m)))
    goH _ _ _ _ HANil fullSt = pure (HANil, fullSt)
    goH curSpec forbIx forbSc subM (HACons e rest) fullSt = do
      (e', s1) <- goExpr curSpec forbIx forbSc subM e fullSt
      (rest', s2) <- goH curSpec forbIx forbSc subM rest s1
      pure (HACons e' rest', s2)
