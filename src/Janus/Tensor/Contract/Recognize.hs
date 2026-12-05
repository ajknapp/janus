{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Automatic IR pass ('recognizeContractions') that lifts nested @For@ +
-- @Reduce@ + semiring product expressions into multi-tensor 'NContract'
-- hypergraphs.
module Janus.Tensor.Contract.Recognize
  ( -- * Automatic IR Contraction Recognition
    recognizeContractions,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify', runState)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, eqT, (:~:) (..))
import Janus.Tensor.Algebra
  ( AddOp,
    BooleanSR,
    LogAddExpOp,
    LogSR,
    MaxOp,
    MinOp,
    OrOp,
    SomeMonoid (..),
    SomeSemiring (..),
    StandardSR,
    TensorScalar,
    TropicalMaxSR,
    TropicalMinSR,
    someSemiring,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    RawExpr (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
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
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkScalarPrim,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxIso (..),
    IxKind (..),
    SIx (..),
    eqSIx,
    sixFlatDims,
  )

--------------------------------------------------------------------------------
-- Automatic IR Contraction Recognition Pass
--------------------------------------------------------------------------------

data RecNodeBox where
  RecNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode j b) -> RecNodeBox

data RecExprBox where
  RecExprBox :: (Typeable b) => !(RawExpr b) -> RecExprBox

type RecState = (Map.Map Digest RecNodeBox, Map.Map Digest RecExprBox)

-- | Walk a 'RawNode' DAG (memoized by 'Digest' for both nodes and expressions,
-- strictly @O(|V| + |E|)@) and automatically lift nested @NFor@ + @EReduce@ +
-- semiring product trees (including contractions nested inside pointwise
-- epilogues, scatters, accumulators, and ST blocks!) into multi-tensor
-- 'NContract' hypergraph nodes.
recognizeContractions :: forall i a. (TensorScalar a) => RawNode i a -> RawNode i a
recognizeContractions root = evalState (recNode root) (Map.empty, Map.empty)
  where
    recNode :: forall j b. (TensorScalar b) => RawNode j b -> State RecState (RawNode j b)
    recNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just (RecNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- recNodeWork node
          modify' (\(nm, em) -> (Map.insert dig (RecNodeBox sh0 res) nm, em))
          pure res

    recNodeWork :: forall j b. (TensorScalar b) => RawNode j b -> State RecState (RawNode j b)
    recNodeWork = \case
      n@(NInput {}) -> pure n
      NFor _ outSh outVar body -> do
        body1 <- recExpr body
        case tryRecognizeFor outSh outVar body1 of
          Just contracted -> pure contracted
          Nothing -> do
            let body2 = liftInnerContractions outSh outVar body1
            pure (mkFor outSh outVar body2)
      NReindex _ m inner -> mkReindex m <$> recNode inner
      NScatter _ cm si sj v dstIx valE -> mkScatter cm si sj v <$> recIx dstIx <*> recExpr valE
      NRunAccum _ cm sh (AccumProgram stms) -> mkRunAccum cm sh . AccumProgram <$> mapM recAcc stms
      NRunST _ sh (STProgram stms res) -> mkRunST sh . (`STProgram` res) <$> mapM recST stms
      NScan _ s initE xs cv xv step -> (\ie xn se -> mkScan s ie xn cv xv se) <$> recExpr initE <*> recNode xs <*> recExpr step
      NAssocScan _ m s xs -> mkAssocScan m s <$> recNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> recNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> recHNodes (kcArgs call)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> recNode inner

    recHNodes :: HNodeArgs specs -> State RecState (HNodeArgs specs)
    recHNodes HNNil = pure HNNil
    recHNodes (HNCons n rest) = HNCons <$> recNode n <*> recHNodes rest

    recHExprs :: HExprArgs ts -> State RecState (HExprArgs ts)
    recHExprs HANil = pure HANil
    recHExprs (HACons e rest) = HACons <$> recExpr e <*> recHExprs rest

    recIx :: IxExpr k -> State RecState (IxExpr k)
    recIx = \case
      RIxPair a b -> RIxPair <$> recIx a <*> recIx b
      RIxFst p -> RIxFst <$> recIx p
      RIxSnd p -> RIxSnd <$> recIx p
      RIxInL sb a -> RIxInL sb <$> recIx a
      RIxInR sa b -> RIxInR sa <$> recIx b
      RIxTag p a -> RIxTag p <$> recIx a
      RIxUntag a -> RIxUntag <$> recIx a
      RIxApplyIso iso a -> RIxApplyIso iso <$> recIx a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> recIx a
      RIxFromOrd s e -> RIxFromOrd s <$> recExpr e
      other -> pure other

    recExpr :: forall b. (Typeable b) => RawExpr b -> State RecState (RawExpr b)
    recExpr expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just (RecExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- recExprWork expr
          modify' (\(nm, em) -> (nm, Map.insert dig (RecExprBox res) em))
          pure res

    recExprWork :: forall b. RawExpr b -> State RecState (RawExpr b)
    recExprWork = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> recIx ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> recExpr x
      EBinOp _ op x y -> mkBinOp op <$> recExpr x <*> recExpr y
      ECmp _ op x y -> mkCmp op <$> recExpr x <*> recExpr y
      ESelect _ c t f -> mkSelect <$> recExpr c <*> recExpr t <*> recExpr f
      EIf _ c t f -> mkIf <$> recExpr c <*> recExpr t <*> recExpr f
      ELet _ v rhs body -> mkLet v <$> recExpr rhs <*> recExpr body
      ECast _ x -> mkCast <$> recExpr x
      ERealPart _ x -> mkRealPart <$> recExpr x
      EImagPart _ x -> mkImagPart <$> recExpr x
      EMkComplex _ r i -> mkMkComplex <$> recExpr r <*> recExpr i
      EIndex _ node ix -> mkIndex <$> recNode node <*> recIx ix
      EReduce _ m s v body -> mkReduce m s v <$> recExpr body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> recHExprs args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> recExpr x
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> recIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM recST stms <*> recExpr r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> recIx ix <*> recExpr body

    recAcc :: (Typeable b) => AccumStmt k b -> State RecState (AccumStmt k b)
    recAcc = \case
      AccumWrite ix e -> AccumWrite <$> recIx ix <*> recExpr e
      AccumParFor s v body -> AccumParFor s v <$> mapM recAcc body
      AccumWhen c body -> AccumWhen <$> recExpr c <*> mapM recAcc body

    recST :: STStmt -> State RecState STStmt
    recST = \case
      STNewRef r e -> STNewRef r <$> recExpr e
      STWriteRef r e -> STWriteRef r <$> recExpr e
      STNewMTab t s n -> STNewMTab t s <$> recNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> recIx ix <*> recExpr e
      STFor s v body -> STFor s v <$> mapM recST body
      STWhile c body -> STWhile <$> recExpr c <*> mapM recST body
      STWhen c body -> STWhen <$> recExpr c <*> mapM recST body

-- | Lift pure contraction 'EReduce' subexpressions embedded inside a pointwise
-- 'NFor' epilogue (memoized by 'rawExprDigest' for strictly @O(|V| + |E|)@ time).
liftInnerContractions ::
  forall i a.
  (Typeable a) =>
  SIx i ->
  Int ->
  RawExpr a ->
  RawExpr a
liftInnerContractions outSh outVar expr0 = evalState (go expr0) Map.empty
  where
    go :: forall b. (Typeable b) => RawExpr b -> State (Map.Map Digest RecExprBox) (RawExpr b)
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (RecExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- goWork expr
          modify' (Map.insert dig (RecExprBox res))
          pure res

    goWork :: forall b. RawExpr b -> State (Map.Map Digest RecExprBox) (RawExpr b)
    goWork = \case
      r@(EReduce {}) ->
        pure $ case tryRecognizeFor outSh outVar r of
          Just cNode -> mkIndex cNode (RIxVar outVar outSh)
          Nothing -> r
      EUnOp _ op x -> mkUnOp op <$> go x
      EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
      ECmp _ op x y -> mkCmp op <$> go x <*> go y
      ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
      EIf _ c t f -> (\c' -> mkIf c' t f) <$> go c
      ELet _ v rhs body -> mkLet v <$> go rhs <*> go body
      ECast _ x -> mkCast <$> go x
      ERealPart _ x -> mkRealPart <$> go x
      EImagPart _ x -> mkImagPart <$> go x
      EMkComplex _ r im -> mkMkComplex <$> go r <*> go im
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go x
      other -> pure other

-- | Peel nested 'EReduce' binders over the same monoid and check if the inner
-- scalar expression is a pure semiring product of at least 2 indexed tensors.
tryRecognizeFor ::
  forall i a.
  (TensorScalar a) =>
  SIx i ->
  Int ->
  RawExpr a ->
  Maybe (RawNode i a)
tryRecognizeFor outSh outVar body =
  let (redBinders, innerExpr) = peelReduces body
   in case redBinders of
        [] -> Nothing
        ((firstMonoid, _, _) : _) -> do
          -- Ensure all nested reductions use the exact same monoid
          sr <- monoidToSemiring firstMonoid innerExpr
          -- Ensure every binder in redBinders matches the first monoid
          if all (\(m, _, _) -> sameMonoidTag m firstMonoid) redBinders
            then do
              -- Assign flat vertex IDs to outer variable and each reduction variable
              let ((outLabels, varLabelMap), vertMap) =
                    runState
                      ( do
                          oLs <- allocVarAxes outSh
                          let m0 = IM.singleton outVar (SomeSIxBox outSh, oLs)
                          mFinal <-
                            foldr
                              ( \(_, rSh, rVar) accM -> do
                                  acc <- accM
                                  rLs <- allocVarAxesBox rSh
                                  pure (IM.insert rVar (rSh, rLs) acc)
                              )
                              (pure m0)
                              redBinders
                          pure (oLs, mFinal)
                      )
                      (0 :: Int, Map.empty :: Map.Map Int DimSpec)
              operands <- extractSemiringFactors sr varLabelMap innerExpr
              let opVertSet = IS.fromList (concatMap coLabels operands)
                  allOutBound = all (`IS.member` opVertSet) outLabels
              if length operands >= 2 && allOutBound
                then
                  let spec =
                        ContractSpec
                          { csOutShape = outSh,
                            csOutLabels = outLabels,
                            csVertices = snd vertMap,
                            csOperands = operands
                          }
                   in Just (mkContract sr spec)
                else Nothing
            else Nothing

peelReduces :: RawExpr a -> ([(SomeMonoid a, SomeSIxBox, Int)], RawExpr a)
peelReduces (EReduce _ m s v inner) =
  let (rest, core) = peelReduces inner
   in ((m, SomeSIxBox s, v) : rest, core)
peelReduces e = ([], e)

data SomeSIxBox where
  SomeSIxBox :: !(SIx j) -> SomeSIxBox

allocVarAxes :: SIx j -> State (Int, Map.Map Int DimSpec) [Int]
allocVarAxes sh = do
  let dims = sixFlatDims sh
  (nextId, vMap) <- gets id
  let ids = [nextId .. nextId + length dims - 1]
      vMap' = Map.union (Map.fromList (zip ids dims)) vMap
  modify' (const (nextId + length dims, vMap'))
  pure ids

allocVarAxesBox :: SomeSIxBox -> State (Int, Map.Map Int DimSpec) [Int]
allocVarAxesBox (SomeSIxBox s) = allocVarAxes s

sameMonoidTag :: SomeMonoid a -> SomeMonoid a -> Bool
sameMonoidTag (SomeMonoid (_ :: Proxy op1)) (SomeMonoid (_ :: Proxy op2)) =
  case eqT @op1 @op2 of
    Just Refl -> True
    Nothing -> False

-- | Infer the semiring from the reduction monoid and the top-level product op.
monoidToSemiring :: forall a. (TensorScalar a) => SomeMonoid a -> RawExpr a -> Maybe (SomeSemiring a)
monoidToSemiring (SomeMonoid (_ :: Proxy op)) expr =
  case expr of
    EBinOp _ BMul _ _ -> do
      Refl <- eqT @op @AddOp
      tryStandardSR @a
    EBinOp _ BAdd _ _ ->
      case eqT @op @LogAddExpOp of
        Just Refl -> tryLogSR @a
        Nothing ->
          case eqT @op @MaxOp of
            Just Refl -> tryTropMaxSR @a
            Nothing ->
              case eqT @op @MinOp of
                Just Refl -> tryTropMinSR @a
                Nothing -> Nothing
    EBinOp _ BAnd _ _ -> do
      Refl <- eqT @op @OrOp
      Refl <- eqT @a @Bool
      Just (someSemiring @BooleanSR @Bool)
    _ -> Nothing

tryStandardSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryStandardSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @StandardSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @StandardSR @Double)
      Nothing -> case eqT @a @Int32 of
        Just Refl -> Just (someSemiring @StandardSR @Int32)
        Nothing -> case eqT @a @Int64 of
          Just Refl -> Just (someSemiring @StandardSR @Int64)
          Nothing -> Nothing

tryLogSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryLogSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @LogSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @LogSR @Double)
      Nothing -> Nothing

tryTropMaxSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryTropMaxSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @TropicalMaxSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @TropicalMaxSR @Double)
      Nothing -> Nothing

tryTropMinSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryTropMinSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @TropicalMinSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @TropicalMinSR @Double)
      Nothing -> Nothing

-- | Extract a flat list of indexed tensor operands from a semiring product tree.
extractSemiringFactors ::
  SomeSemiring a ->
  IM.IntMap (SomeSIxBox, [Int]) ->
  RawExpr a ->
  Maybe [ContractOperand a]
extractSemiringFactors (SomeSemiring (_ :: Proxy srTy)) varMap = go
  where
    isMulOp :: ScalarBinOp a -> Bool
    isMulOp op = case op of
      BMul -> maybe False (const True) (eqT @srTy @StandardSR)
      BAdd ->
        maybe False (const True) (eqT @srTy @LogSR)
          || maybe False (const True) (eqT @srTy @TropicalMaxSR)
          || maybe False (const True) (eqT @srTy @TropicalMinSR)
      BAnd -> maybe False (const True) (eqT @srTy @BooleanSR)
      _ -> False

    go (EBinOp _ op l r) | isMulOp op = do
      ls <- go l
      rs <- go r
      pure (ls <> rs)
    go (EIndex _ node ix) = do
      labels <- resolveIxLabels varMap ix
      pure [ContractOperand node labels]
    go _ = Nothing

-- | Map an 'IxExpr' composed of bound variables, projections ('IxFst'/'IxSnd'),
-- pairs ('IxPair'), and tags to its flat list of hypergraph vertex IDs.
resolveIxLabels :: IM.IntMap (SomeSIxBox, [Int]) -> IxExpr j -> Maybe [Int]
resolveIxLabels varMap = go
  where
    go :: IxExpr k -> Maybe [Int]
    go (RIxVar v _) = snd <$> IM.lookup v varMap
    go (RIxPair a b) = (<>) <$> go a <*> go b
    go (RIxFst p) = do
      (shL, ls) <- goWithSplit p
      pure (take (length (sixFlatDims shL)) ls)
    go (RIxSnd p) = do
      (shL, ls) <- goWithSplit p
      pure (drop (length (sixFlatDims shL)) ls)
    go (RIxTag _ a) = go a
    go (RIxUntag a) = go a
    go (RIxApplyIso (IsoRefl _) a) = go a
    go (RIxApplyIso (IsoSwap shL _) p) = do
      ls <- go p
      let nL = length (sixFlatDims shL)
      pure (drop nL ls <> take nL ls)
    go _ = Nothing

    goWithSplit :: IxExpr (IxProd a b) -> Maybe (SIx a, [Int])
    goWithSplit (RIxVar v (SIxProd shL _)) = do
      (_, ls) <- IM.lookup v varMap
      pure (shL, ls)
    goWithSplit (RIxPair a b) = do
      lsA <- go a
      lsB <- go b
      pure (ixExprShape' a, lsA <> lsB)
    goWithSplit _ = Nothing

    ixExprShape' :: IxExpr k -> SIx k
    ixExprShape' (RIxVar _ s) = s
    ixExprShape' (RIxConst _ s) = s
    ixExprShape' (RIxPair a b) = SIxProd (ixExprShape' a) (ixExprShape' b)
    ixExprShape' (RIxFst p) = case ixExprShape' p of SIxProd a _ -> a
    ixExprShape' (RIxSnd p) = case ixExprShape' p of SIxProd _ b -> b
    ixExprShape' (RIxInL sb a) = SIxSum (ixExprShape' a) sb
    ixExprShape' (RIxInR sa b) = SIxSum sa (ixExprShape' b)
    ixExprShape' (RIxTag p a) = SIxTagged p (ixExprShape' a)
    ixExprShape' (RIxUntag a) = case ixExprShape' a of SIxTagged _ s -> s
    ixExprShape' (RIxApplyIso _ _) = error "resolveIxLabels: RIxApplyIso not directly contracted"
    ixExprShape' (RIxApplyPrism _ _) = error "resolveIxLabels: RIxApplyPrism not directly contracted"
    ixExprShape' (RIxFromOrd s _) = s
