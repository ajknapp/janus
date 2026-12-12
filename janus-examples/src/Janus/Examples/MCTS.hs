{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Array-backed root-parallel UCT Monte Carlo Tree Search in @Janus.Tensor@
-- (ported from Dex @mcts.dx@).
--
-- Stores each worker's search tree in flat fixed-capacity SoA 'MTab' tables
-- inside 'runTensorST' and executes @NWorkers = 4@ independent UCT subtrees
-- concurrently via 'parForST_' (4 parallel workers for 'mctsSearchKernel`,
-- 12 concurrent workers across 3 boards for 'mctsBatch3Kernel`), then
-- deterministically aggregates root child visits, wins, and convergence
-- checkpoints.
module Janus.Examples.MCTS
  ( MaxNodes,
    NumMoves,
    MaxTrace,
    OutLen,
    NWorkers,
    MCTSConfig (..),
    defaultMCTSConfig,
    validateConfig,
    ChildStat (..),
    TracePoint (..),
    MCTSResult (..),
    mctsSearchKernel,
    mctsBatch3Kernel,
    encodeBoard,
    decodeBoard,
    formatBoard,
    runMCTS,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeLineSVGWith, writeStringCSV)
import Janus.Tensor
import Numeric (showFFloat)
import System.Exit (exitFailure)
import System.FilePath ((</>))

type MaxNodes = 1024
type NumMoves = 9
type MaxTrace = 20
type OutLen = 104
type NWorkers = 4

data MCTSConfig = MCTSConfig
  { mctsSimulations :: !Int,
    mctsExploration :: !Double
  }
  deriving (Eq, Show)

defaultMCTSConfig :: MCTSConfig
defaultMCTSConfig = MCTSConfig {mctsSimulations = 400, mctsExploration = sqrt 2.0}

validateConfig :: MCTSConfig -> IO ()
validateConfig cfg = do
  when (mctsSimulations cfg <= 0) $
    ioError (userError ("mcts: --simulations must be >= 1, got " ++ show (mctsSimulations cfg)))
  when (isNaN (mctsExploration cfg) || isInfinite (mctsExploration cfg)) $
    ioError (userError ("mcts: --exploration must be finite, got " ++ show (mctsExploration cfg)))

data ChildStat = ChildStat
  { csMove :: !Int,
    csRow :: !Int,
    csCol :: !Int,
    csVisits :: !Int,
    csTotalW :: !Double,
    csQVal :: !Double
  }
  deriving (Eq, Show)

data TracePoint = TracePoint
  { tpSimulation :: !Int,
    tpBestMove :: !Int,
    tpBestQ :: !Double,
    tpRootVisits :: !Int
  }
  deriving (Eq, Show)

data MCTSResult = MCTSResult
  { mrRootVisits :: !Int,
    mrRootWins :: !Double,
    mrBestMove :: !Int,
    mrBestQ :: !Double,
    mrNodesAllocated :: !Int,
    mrChildren :: ![ChildStat],
    mrTrace :: ![TracePoint]
  }
  deriving (Eq, Show)

pow4Tab :: VectorTab NumMoves (Expr Int64)
pow4Tab = tabFromList [lit (4 ^ k) | k <- [0 :: Int .. 8]]

cellAtE :: Expr Int64 -> Expr Int64 -> Expr Int64
cellAtE b k = remT (quotT b (pow4Tab ! IxOrd k)) 4

setCellE :: Expr Int64 -> Expr Int64 -> Expr Int64 -> Expr Int64
setCellE b k p = b + p * (pow4Tab ! IxOrd k)

-- | Terminal status of a base-4 packed 3x3 board: 0=ongoing, 1=X, 2=O, 3=draw.
checkTerminalE :: Expr Int64 -> Expr Int64
checkTerminalE b =
  let c k = remT (quotT b (lit (4 ^ k))) 4
      winLines :: [[Int]]
      winLines = [[0, 1, 2], [3, 4, 5], [6, 7, 8], [0, 3, 6], [1, 4, 7], [2, 5, 8], [0, 4, 8], [2, 4, 6]]
      hasWin p = foldr1 (.||) [foldr1 (.&&) [c k .== p | k <- ln] | ln <- winLines]
      isFull = foldr1 (.&&) [c k ./= 0 | k <- [0 :: Int .. 8]]
   in select (hasWin 1) 1 (select (hasWin 2) 2 (select isFull 3 0))

-- | Per-worker SoA search tree and checkpoint aggregation buffers indexed by
-- worker slot @slot@.
data MCTSTreeBufs s slot = MCTSTreeBufs
  { tbBoards :: !(MTab s (IxProd slot (IxFin MaxNodes)) Int64),
    tbPlayers :: !(MTab s (IxProd slot (IxFin MaxNodes)) Int64),
    tbParents :: !(MTab s (IxProd slot (IxFin MaxNodes)) Int64),
    tbVisits :: !(MTab s (IxProd slot (IxFin MaxNodes)) Int64),
    tbWins :: !(MTab s (IxProd slot (IxFin MaxNodes)) Double),
    tbTerms :: !(MTab s (IxProd slot (IxFin MaxNodes)) Int64),
    tbChildren :: !(MTab s (IxProd slot (IxProd (IxFin MaxNodes) (IxFin NumMoves))) Int64),
    tbUntried :: !(MTab s (IxProd slot (IxFin NumMoves)) Int64),
    tbLegal :: !(MTab s (IxProd slot (IxFin NumMoves)) Int64),
    tbWChildVisits :: !(MTab s (IxProd slot (IxFin NumMoves)) Int64),
    tbWChildWins :: !(MTab s (IxProd slot (IxFin NumMoves)) Double),
    tbWRootVisits :: !(MTab s slot Int64),
    tbWRootWins :: !(MTab s slot Double),
    tbWNodes :: !(MTab s slot Int64),
    tbCkptChildVisits :: !(MTab s (IxProd slot (IxProd (IxFin MaxTrace) (IxFin NumMoves))) Int64),
    tbCkptChildWins :: !(MTab s (IxProd slot (IxProd (IxFin MaxTrace) (IxFin NumMoves))) Double),
    tbCkptRootVisits :: !(MTab s (IxProd slot (IxFin MaxTrace)) Int64)
  }

allocMCTSTreeBufs :: forall slot s. (IxSet slot) => TensorST s (MCTSTreeBufs s slot)
allocMCTSTreeBufs = do
  boards <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  players <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (1 :: Expr Int64)))
  parents <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (-1 :: Expr Int64)))
  visits <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  wins <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (0.0 :: Expr Double)))
  terms <- newMTab (forIx @(IxProd slot (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  children <- newMTab (forIx @(IxProd slot (IxProd (IxFin MaxNodes) (IxFin NumMoves))) (const (-1 :: Expr Int64)))
  untried <- newMTab (forIx @(IxProd slot (IxFin NumMoves)) (const (0 :: Expr Int64)))
  legal <- newMTab (forIx @(IxProd slot (IxFin NumMoves)) (const (0 :: Expr Int64)))
  wChildVisits <- newMTab (forIx @(IxProd slot (IxFin NumMoves)) (const (0 :: Expr Int64)))
  wChildWins <- newMTab (forIx @(IxProd slot (IxFin NumMoves)) (const (0.0 :: Expr Double)))
  wRootVisits <- newMTab (forIx @slot (const (0 :: Expr Int64)))
  wRootWins <- newMTab (forIx @slot (const (0.0 :: Expr Double)))
  wNodes <- newMTab (forIx @slot (const (0 :: Expr Int64)))
  ckptChildVisits <- newMTab (forIx @(IxProd slot (IxProd (IxFin MaxTrace) (IxFin NumMoves))) (const (0 :: Expr Int64)))
  ckptChildWins <- newMTab (forIx @(IxProd slot (IxProd (IxFin MaxTrace) (IxFin NumMoves))) (const (0.0 :: Expr Double)))
  ckptRootVisits <- newMTab (forIx @(IxProd slot (IxFin MaxTrace)) (const (0 :: Expr Int64)))
  pure
    MCTSTreeBufs
      { tbBoards = boards,
        tbPlayers = players,
        tbParents = parents,
        tbVisits = visits,
        tbWins = wins,
        tbTerms = terms,
        tbChildren = children,
        tbUntried = untried,
        tbLegal = legal,
        tbWChildVisits = wChildVisits,
        tbWChildWins = wChildWins,
        tbWRootVisits = wRootVisits,
        tbWRootWins = wRootWins,
        tbWNodes = wNodes,
        tbCkptChildVisits = ckptChildVisits,
        tbCkptChildWins = ckptChildWins,
        tbCkptRootVisits = ckptRootVisits
      }

-- | Deterministic unrolled sum across the @NWorkers = 4@ root-parallel workers.
sumWorkers :: (Num a) => (IxExpr (IxFin NWorkers) -> a) -> a
sumWorkers f = f (IxConst 0) + f (IxConst 1) + f (IxConst 2) + f (IxConst 3)

-- | Execute one root-parallel UCT MCTS worker subtree in slice @slotIx@.
-- All worker-local 'TRef's are allocated inside this action so enclosing
-- 'parForST_' loops remain strictly race-free on CPU Argobots and CUDA.
mctsRunSubtreeST ::
  (IxSet slot, STCanAccessMTab scope sCur sTab) =>
  MCTSTreeBufs sTab slot ->
  IxExpr slot ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Word64 ->
  TensorSTM scope sCur ()
mctsRunSubtreeST bufs slotIx wOrd initBoard safePlayer safeSims safeExplC seed = do
  let boards = liveMTab (tbBoards bufs)
      players = liveMTab (tbPlayers bufs)
      parents = liveMTab (tbParents bufs)
      visits = liveMTab (tbVisits bufs)
      wins = liveMTab (tbWins bufs)
      terms = liveMTab (tbTerms bufs)
      children = liveMTab (tbChildren bufs)
      wSims = quotT (safeSims + (3 - wOrd)) 4
      ckptCount = select (safeSims .< 20) safeSims 20
      wTarget ck = quotT (quotT (safeSims * (ck + 1)) ckptCount + (3 - wOrd)) 4
      wSeed = randSplitKey seed (castT (wOrd + 1))

  writeMTab (tbBoards bufs) (IxPair slotIx (IxConst 0)) initBoard
  writeMTab (tbPlayers bufs) (IxPair slotIx (IxConst 0)) safePlayer
  writeMTab (tbTerms bufs) (IxPair slotIx (IxConst 0)) (checkTerminalE initBoard)

  simR <- newTRef (0 :: Expr Int64)
  nodeCountR <- newTRef (1 :: Expr Int64)
  curNodeR <- newTRef (0 :: Expr Int64)
  selDoneR <- newTRef falseT
  depthR <- newTRef (0 :: Expr Int64)
  nUntriedR <- newTRef (0 :: Expr Int64)
  bestChildR <- newTRef (-1 :: Expr Int64)
  bestUctR <- newTRef (-1.0e30 :: Expr Double)
  rollBoardR <- newTRef (0 :: Expr Int64)
  rollPlayerR <- newTRef (1 :: Expr Int64)
  rollTermR <- newTRef (0 :: Expr Int64)
  rollStepR <- newTRef (0 :: Expr Int64)
  nLegalR <- newTRef (0 :: Expr Int64)
  bpNodeR <- newTRef (-1 :: Expr Int64)
  bpValR <- newTRef (0.0 :: Expr Double)
  bpGuardR <- newTRef (0 :: Expr Int64)
  ckR <- newTRef (0 :: Expr Int64)

  -- Skip checkpoints where this worker's target simulation count is 0 (buffer is already zeroed).
  whileSTM (pure (peekTRef ckR .< ckptCount .&& wTarget (peekTRef ckR) .== 0)) $
    modifyTRef ckR (+ 1)

  whileSTM (pure (peekTRef simR .< wSims)) $ do
    -- Phase 1 & 2: UCT Selection and single-child Expansion.
    writeTRef curNodeR 0
    writeTRef selDoneR falseT
    writeTRef depthR 0
    whileSTM (pure (bnot (peekTRef selDoneR) .&& peekTRef depthR .< 10)) $ do
      cur <- readTRef curNodeR
      let curIx = IxOrd cur
          curTerm = terms ! IxPair slotIx curIx
      whenST (curTerm ./= 0) (writeTRef selDoneR trueT)
      whenST (curTerm .== 0) $ do
        let curBoard = boards ! IxPair slotIx curIx
            curPlayer = players ! IxPair slotIx curIx
            curVisits = visits ! IxPair slotIx curIx
            logParent = log (castT (select (curVisits .< 1) 1 curVisits))
        writeTRef nUntriedR 0
        writeTRef bestChildR (-1)
        writeTRef bestUctR (-1.0e30)
        forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) ->
          whenST (cellAtE curBoard mOrd .== 0) $ do
            let cid = children ! IxPair slotIx (IxPair curIx m)
            whenST (cid .< 0) $ do
              nu <- readTRef nUntriedR
              writeMTab (tbUntried bufs) (IxPair slotIx (IxOrd nu)) mOrd
              writeTRef nUntriedR (nu + 1)
            whenST (cid .>= 0) $ do
              let cv = visits ! IxPair slotIx (IxOrd cid)
                  safeCv = castT (select (cv .< 1) 1 cv) :: Expr Double
                  uct = (wins ! IxPair slotIx (IxOrd cid)) / safeCv + safeExplC * sqrt (logParent / safeCv)
              bUct <- readTRef bestUctR
              whenST (uct .> bUct) $ do
                writeTRef bestUctR uct
                writeTRef bestChildR cid
        nu <- readTRef nUntriedR
        nc <- readTRef nodeCountR
        whenST (nu .> 0) $ do
          whenST (nc .< 1024) $ do
            sim <- readTRef simR
            chosenMove <- readMTab (tbUntried bufs) (IxPair slotIx (IxOrd (randIndex wSeed (castT (sim * 256)) nu)))
            let nextBoard = setCellE curBoard chosenMove curPlayer
                ncIx = IxOrd nc
            writeMTab (tbBoards bufs) (IxPair slotIx ncIx) nextBoard
            writeMTab (tbPlayers bufs) (IxPair slotIx ncIx) (3 - curPlayer)
            writeMTab (tbParents bufs) (IxPair slotIx ncIx) cur
            writeMTab (tbVisits bufs) (IxPair slotIx ncIx) 0
            writeMTab (tbWins bufs) (IxPair slotIx ncIx) 0.0
            writeMTab (tbTerms bufs) (IxPair slotIx ncIx) (checkTerminalE nextBoard)
            writeMTab (tbChildren bufs) (IxPair slotIx (IxPair curIx (IxOrd chosenMove))) nc
            writeTRef nodeCountR (nc + 1)
            writeTRef curNodeR nc
            writeTRef selDoneR trueT
          whenST (nc .>= 1024) (writeTRef selDoneR trueT)
        whenST (nu .== 0) $ do
          bc <- readTRef bestChildR
          whenST (bc .>= 0) (writeTRef curNodeR bc >> modifyTRef depthR (+ 1))
          whenST (bc .< 0) (writeTRef selDoneR trueT)

    -- Phase 3: Random Rollout from leafNode to terminal state.
    leafNode <- readTRef curNodeR
    let leafIx = IxOrd leafNode
        leafPlayer = players ! IxPair slotIx leafIx
    writeTRef rollBoardR (boards ! IxPair slotIx leafIx)
    writeTRef rollPlayerR leafPlayer
    writeTRef rollTermR (terms ! IxPair slotIx leafIx)
    writeTRef rollStepR 0
    whileSTM (pure (peekTRef rollTermR .== 0 .&& peekTRef rollStepR .< 9)) $ do
      rb <- readTRef rollBoardR
      rp <- readTRef rollPlayerR
      rStep <- readTRef rollStepR
      sim <- readTRef simR
      writeTRef nLegalR 0
      forST_ @(IxFin NumMoves) $ \(IxOrd mOrd) ->
        whenST (cellAtE rb mOrd .== 0) $ do
          nl <- readTRef nLegalR
          writeMTab (tbLegal bufs) (IxPair slotIx (IxOrd nl)) mOrd
          writeTRef nLegalR (nl + 1)
      nl <- readTRef nLegalR
      whenST (nl .> 0) $ do
        rMove <- readMTab (tbLegal bufs) (IxPair slotIx (IxOrd (randIndex wSeed (castT (sim * 256 + 1 + rStep)) nl)))
        let rb' = setCellE rb rMove rp
        writeTRef rollBoardR rb'
        writeTRef rollPlayerR (3 - rp)
        writeTRef rollTermR (checkTerminalE rb')
      whenST (nl .== 0) (writeTRef rollTermR 3)
      writeTRef rollStepR (rStep + 1)

    -- Phase 4: Backpropagation with alternating sign per ply.
    finTerm <- readTRef rollTermR
    let reward = select (finTerm .== (3 - leafPlayer)) (1.0 :: Expr Double) (select (finTerm .== leafPlayer) (-1.0) 0.0)
    writeTRef bpNodeR leafNode
    writeTRef bpValR reward
    writeTRef bpGuardR 0
    whileSTM (pure (peekTRef bpNodeR .>= 0 .&& peekTRef bpGuardR .< 16)) $ do
      bn <- readTRef bpNodeR
      bv <- readTRef bpValR
      let bnIx = IxOrd bn
      writeMTab (tbVisits bufs) (IxPair slotIx bnIx) ((visits ! IxPair slotIx bnIx) + 1)
      writeMTab (tbWins bufs) (IxPair slotIx bnIx) ((wins ! IxPair slotIx bnIx) + bv)
      writeTRef bpNodeR (parents ! IxPair slotIx bnIx)
      writeTRef bpValR (negate bv)
      modifyTRef bpGuardR (+ 1)

    -- Record per-worker root stats at every checkpoint matching sim1.
    simNow <- readTRef simR
    let sim1 = simNow + 1
    whileSTM (pure (peekTRef ckR .< ckptCount .&& wTarget (peekTRef ckR) .== sim1)) $ do
      ck <- readTRef ckR
      let ckIx = IxOrd ck
      forST_ @(IxFin NumMoves) $ \m -> do
        let cid = children ! IxPair slotIx (IxPair (IxConst 0) m)
        whenST (cid .>= 0) $ do
          writeMTab (tbCkptChildVisits bufs) (IxPair slotIx (IxPair ckIx m)) (visits ! IxPair slotIx (IxOrd cid))
          writeMTab (tbCkptChildWins bufs) (IxPair slotIx (IxPair ckIx m)) (wins ! IxPair slotIx (IxOrd cid))
      writeMTab (tbCkptRootVisits bufs) (IxPair slotIx ckIx) (visits ! IxPair slotIx (IxConst 0))
      writeTRef ckR (ck + 1)

    writeTRef simR sim1

  -- Export final per-worker root statistics for deterministic aggregation.
  forST_ @(IxFin NumMoves) $ \m -> do
    let cid = children ! IxPair slotIx (IxPair (IxConst 0) m)
    whenST (cid .>= 0) $ do
      writeMTab (tbWChildVisits bufs) (IxPair slotIx m) (visits ! IxPair slotIx (IxOrd cid))
      writeMTab (tbWChildWins bufs) (IxPair slotIx m) (wins ! IxPair slotIx (IxOrd cid))
  finNC <- readTRef nodeCountR
  writeMTab (tbWRootVisits bufs) slotIx (visits ! IxPair slotIx (IxConst 0))
  writeMTab (tbWRootWins bufs) slotIx (wins ! IxPair slotIx (IxConst 0))
  writeMTab (tbWNodes bufs) slotIx (select (wSims .> 0) finNC 0)

-- | Deterministically aggregate root child statistics, summary scalars, and
-- convergence checkpoints across the @NWorkers = 4@ root-parallel workers.
mctsMergeWorkersST ::
  (IxSet slot, STCanAccessMTab scope sCur sTab) =>
  MCTSTreeBufs sTab slot ->
  (IxExpr (IxFin NWorkers) -> IxExpr slot) ->
  Expr Int64 ->
  (IxExpr (IxFin OutLen) -> Expr Double -> TensorSTM scope sCur ()) ->
  TensorSTM scope sCur ()
mctsMergeWorkersST bufs slotOf safeSims writeOut = do
  let wChildV = liveMTab (tbWChildVisits bufs)
      wChildW = liveMTab (tbWChildWins bufs)
      wRootV = liveMTab (tbWRootVisits bufs)
      wRootW = liveMTab (tbWRootWins bufs)
      wNodes = liveMTab (tbWNodes bufs)
      ckptCV = liveMTab (tbCkptChildVisits bufs)
      ckptCW = liveMTab (tbCkptChildWins bufs)
      ckptRV = liveMTab (tbCkptRootVisits bufs)
      ckptCount = select (safeSims .< 20) safeSims 20

  bestMoveR <- newTRef (-1 :: Expr Int64)
  bestVisitsR <- newTRef (-1 :: Expr Int64)
  bestQR <- newTRef (-2.0 :: Expr Double)

  -- Final aggregated root child statistics and best move.
  forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) -> do
    let cv = sumWorkers (\w -> wChildV ! IxPair (slotOf w) m)
        cw = sumWorkers (\w -> wChildW ! IxPair (slotOf w) m)
    writeOut (IxOrd mOrd) (castT cv)
    writeOut (IxOrd (9 + mOrd)) cw
    whenST (cv .> 0) $ do
      let cq = cw / castT cv
      curBV <- readTRef bestVisitsR
      curBQ <- readTRef bestQR
      whenST (cv .> curBV .|| (cv .== curBV .&& cq .> curBQ)) $ do
        writeTRef bestVisitsR cv
        writeTRef bestQR cq
        writeTRef bestMoveR mOrd

  finBM <- readTRef bestMoveR
  finBQ <- readTRef bestQR
  let totRootV = sumWorkers (\w -> wRootV ! slotOf w)
      totRootW = sumWorkers (\w -> wRootW ! slotOf w)
      totNodes = sumWorkers (\w -> wNodes ! slotOf w)
  writeOut (IxConst 18) (castT totRootV)
  writeOut (IxConst 19) totRootW
  writeOut (IxConst 20) (castT (select (finBM .< 0) 0 finBM))
  writeOut (IxConst 21) (select (finBM .< 0) 0.0 finBQ)
  writeOut (IxConst 22) (castT totNodes)
  writeOut (IxConst 23) (castT ckptCount)

  -- Aggregated convergence trace checkpoints.
  forST_ @(IxFin MaxTrace) $ \ckIx@(IxOrd ckOrd) ->
    whenST (ckOrd .< ckptCount) $ do
      writeTRef bestMoveR (-1)
      writeTRef bestVisitsR (-1)
      writeTRef bestQR (-2.0)
      forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) -> do
        let cv = sumWorkers (\w -> ckptCV ! IxPair (slotOf w) (IxPair ckIx m))
            cw = sumWorkers (\w -> ckptCW ! IxPair (slotOf w) (IxPair ckIx m))
        whenST (cv .> 0) $ do
          let cq = cw / castT cv
          curBV <- readTRef bestVisitsR
          curBQ <- readTRef bestQR
          whenST (cv .> curBV .|| (cv .== curBV .&& cq .> curBQ)) $ do
            writeTRef bestVisitsR cv
            writeTRef bestQR cq
            writeTRef bestMoveR mOrd
      bm <- readTRef bestMoveR
      bq <- readTRef bestQR
      let simTarget = quotT (safeSims * (ckOrd + 1)) ckptCount
          rv = sumWorkers (\w -> ckptRV ! IxPair (slotOf w) ckIx)
          base = 24 + ckOrd * 4
      writeOut (IxOrd base) (castT simTarget)
      writeOut (IxOrd (base + 1)) (castT (select (bm .< 0) 0 bm))
      writeOut (IxOrd (base + 2)) (select (bm .< 0) 0.0 bq)
      writeOut (IxOrd (base + 3)) (castT rv)

-- | Core Janus 4-way root-parallel UCT Monte Carlo Tree Search kernel inside
-- 'runTensorST' ('parForST_' across @NWorkers = 4@ independent subtrees with
-- deterministic root-child and checkpoint aggregation).
mctsSearchKernel ::
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Word64 ->
  VectorTab OutLen (Expr Double)
mctsSearchKernel initBoard initPlayer numSims explC seed = runTensorST $ do
  bufs <- allocMCTSTreeBufs @(IxFin NWorkers)
  outTab <- newMTab (forIx @(IxFin OutLen) (const (0.0 :: Expr Double)))
  let safePlayer = select (initPlayer .== 2) 2 1
      safeSims = select (numSims .< 1) 1 numSims
      safeExplC = select (explC .>= 0.0 .&& explC .<= 1.0e9) explC 0.0
  parForST_ @(IxFin NWorkers) $ \wIx@(IxOrd wOrd) ->
    mctsRunSubtreeST bufs wIx wOrd initBoard safePlayer safeSims safeExplC seed
  mctsMergeWorkersST bufs id safeSims (writeMTab outTab)
  freezeMTab outTab

-- | Batched 3-board root-parallel UCT MCTS kernel executing all @3 x 4 = 12@
-- independent worker subtrees concurrently via 'parForST_' in a single
-- compiled launch (producing bit-for-bit identical results to 'mctsSearchKernel'
-- on every board).
mctsBatch3Kernel ::
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Double) ->
  Expr Word64 ->
  MatrixTab 3 OutLen (Expr Double)
mctsBatch3Kernel initBoards initPlayers numSimsV explCV seed = runTensorST $ do
  bufs <- allocMCTSTreeBufs @(IxProd (IxFin 3) (IxFin NWorkers))
  outTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin OutLen)) (const (0.0 :: Expr Double)))
  parForST_ @(IxProd (IxFin 3) (IxFin NWorkers)) $ \slotIx@(IxPair bIx (IxOrd wOrd)) -> do
    let initBoard = initBoards ! bIx
        initPlayer = initPlayers ! bIx
        numSims = numSimsV ! bIx
        explC = explCV ! bIx
        safePlayer = select (initPlayer .== 2) 2 1
        safeSims = select (numSims .< 1) 1 numSims
        safeExplC = select (explC .>= 0.0 .&& explC .<= 1.0e9) explC 0.0
    mctsRunSubtreeST bufs slotIx wOrd initBoard safePlayer safeSims safeExplC seed
  parForST_ @(IxFin 3) $ \bIx -> do
    let numSims = numSimsV ! bIx
        safeSims = select (numSims .< 1) 1 numSims
    mctsMergeWorkersST bufs (IxPair bIx) safeSims (\o -> writeMTab outTab (IxPair bIx o))
  freezeMTab outTab

encodeBoard :: [Int] -> Int64
encodeBoard cells = sum [fromIntegral (c `mod` 4) * (4 ^ k) | (k, c) <- zip [0 :: Int .. 8] cells]

decodeBoard :: Int64 -> [Int]
decodeBoard b = [fromIntegral ((b `quot` (4 ^ k)) `rem` 4) | k <- [0 :: Int .. 8]]

formatBoard :: Int64 -> String
formatBoard b =
  let cells = map (\c -> case c of 1 -> "X"; 2 -> "O"; _ -> ".") (decodeBoard b)
   in intercalate " | " (map unwords [take 3 cells, take 3 (drop 3 cells), drop 6 cells])

decodeResult :: VS.Vector Double -> MCTSResult
decodeResult vec =
  let at i = vec VS.! i
      children =
        [ let v = round (at m); w = at (9 + m)
           in ChildStat m (m `quot` 3) (m `rem` 3) v w (if v > 0 then w / fromIntegral v else 0.0)
          | m <- [0 .. 8]
        ]
      ckptN = max 0 (min 20 (round (at 23)))
      tracePts =
        [ let b = 24 + k * 4 in TracePoint (round (at b)) (round (at (b + 1))) (at (b + 2)) (round (at (b + 3)))
          | k <- [0 .. ckptN - 1]
        ]
   in MCTSResult (round (at 18)) (at 19) (round (at 20)) (at 21) (round (at 22)) children tracePts

sanitizeExploration :: Double -> Double
sanitizeExploration c = if isNaN c || isInfinite c || c <= 0.0 then 0.0 else c

runMCTS :: CommonOpts -> CBuildConfig -> Int64 -> Int -> MCTSConfig -> IO MCTSResult
runMCTS opts bCfg initBoard initPlayer cfg = do
  validateConfig cfg
  let seed = fromMaybe 42 (optSeed opts)
      p = if initPlayer == 2 then 2 else 1
  decodeResult
    <$> runTensorWith opts bCfg emptyDimEnv mctsSearchKernel initBoard p (fromIntegral (mctsSimulations cfg)) (sanitizeExploration (mctsExploration cfg)) seed

runWith :: CommonOpts -> MCTSConfig -> IO ()
runWith opts cfg = do
  validateConfig cfg
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      sims = mctsSimulations cfg
      expl = sanitizeExploration (mctsExploration cfg)
      tacticalSims = max 300 (min 400 sims)
      tacticalExpl = sanitizeExploration (mctsExploration defaultMCTSConfig)
      forcedWinBoard = encodeBoard [1, 1, 0, 2, 2, 0, 0, 0, 0]
      forcedBlockBoard = encodeBoard [0, 1, 0, 1, 0, 0, 2, 2, 0]
  -- Run all 3 boards x 4 root-parallel subtrees (12 workers) concurrently in ONE parForST_ launch
  batchOut <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      mctsBatch3Kernel
      (VS.fromList [0, forcedWinBoard, forcedBlockBoard :: Int64])
      (VS.fromList [1, 1, 1 :: Int64])
      (VS.fromList [fromIntegral sims, fromIntegral tacticalSims, fromIntegral tacticalSims :: Int64])
      (VS.fromList [expl, tacticalExpl, tacticalExpl :: Double])
      seed
  let mainRes = decodeResult (VS.slice 0 104 batchOut)
      fwRes = decodeResult (VS.slice 104 104 batchOut)
      fbRes = decodeResult (VS.slice 208 104 batchOut)
  let fmtD x = showFFloat (Just 6) x ""
  writeStringCSV
    (outDir </> "mcts_root_children.csv")
    ["move", "row", "col", "visits", "total_w", "q_val"]
    [[show (csMove c), show (csRow c), show (csCol c), show (csVisits c), fmtD (csTotalW c), fmtD (csQVal c)] | c <- mrChildren mainRes]
  writeStringCSV
    (outDir </> "mcts_trace.csv")
    ["simulation", "best_move", "best_q", "root_visits"]
    [[show (tpSimulation pt), show (tpBestMove pt), fmtD (tpBestQ pt), show (tpRootVisits pt)] | pt <- mrTrace mainRes]
  writeLineSVGWith
    (outDir </> "mcts_convergence.svg")
    (defaultPlotConfig {plotTitle = "MCTS Root Best Q-Value Convergence (Tic-Tac-Toe)", plotXLabel = "Simulation", plotYLabel = "Best Move Q-Value"})
    [("Best Q-Value", "#1f77b4", [(fromIntegral (tpSimulation pt), tpBestQ pt) | pt <- mrTrace mainRes])]
  let childVisitSum = sum (map csVisits (mrChildren mainRes))
      isFin x = not (isNaN x || isInfinite x)
      invariantsOk =
        mrRootVisits mainRes == sims
          && childVisitSum == mrRootVisits mainRes
          && mrBestMove mainRes >= 0
          && mrBestMove mainRes < 9
          && mrBestMove fwRes == 2
          && mrBestMove fbRes == 8
          && isFin (mrBestQ mainRes)
          && all (isFin . csQVal) (mrChildren mainRes)
          && isFin (mrBestQ fwRes)
          && isFin (mrBestQ fbRes)
  putStrLn "=== Janus MCTS (3x3 Tic-Tac-Toe, UCT) ==="
  putStrLn ("seed: " ++ show seed)
  putStrLn ("simulations: " ++ show sims)
  putStrLn ("exploration_c: " ++ fmtD expl)
  putStrLn ("root_visits: " ++ show (mrRootVisits mainRes))
  putStrLn ("child_visits_sum: " ++ show childVisitSum)
  putStrLn ("nodes_allocated: " ++ show (mrNodesAllocated mainRes))
  putStrLn ("best_move: " ++ show (mrBestMove mainRes))
  putStrLn ("q_val: " ++ fmtD (mrBestQ mainRes))
  putStrLn "Root children:"
  mapM_
    (\c -> putStrLn ("  cell " ++ show (csMove c) ++ " (" ++ show (csRow c) ++ "," ++ show (csCol c) ++ "): visits=" ++ show (csVisits c) ++ ", total_w=" ++ fmtD (csTotalW c) ++ ", q_val=" ++ fmtD (csQVal c)))
    (mrChildren mainRes)
  putStrLn ("Forced-win board: " ++ formatBoard forcedWinBoard)
  putStrLn ("forced_win_move: " ++ show (mrBestMove fwRes))
  putStrLn ("forced_win_q_val: " ++ fmtD (mrBestQ fwRes))
  putStrLn ("Forced-block board: " ++ formatBoard forcedBlockBoard)
  putStrLn ("forced_block_move: " ++ show (mrBestMove fbRes))
  putStrLn ("forced_block_q_val: " ++ fmtD (mrBestQ fbRes))
  putStrLn "artifacts: mcts_root_children.csv, mcts_trace.csv, mcts_convergence.svg"
  if invariantsOk then putStrLn "invariant_checks: passed" else putStrLn "invariant_checks: mismatch" >> exitFailure

run :: CommonOpts -> IO ()
run opts = runWith opts defaultMCTSConfig
