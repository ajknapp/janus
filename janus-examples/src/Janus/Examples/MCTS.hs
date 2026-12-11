{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Array-backed UCT Monte Carlo Tree Search in @Janus.Tensor@ (ported from
-- Dex @mcts.dx@).
--
-- Stores the search tree in flat fixed-capacity SoA 'MTab' tables inside
-- 'runTensorST' (needed because @Janus.Tensor@ lacks record-valued 'MTab'
-- elements and monadic 'whileSTM'), using 'Common.Tensor.readTRefLive',
-- 'liveMTab', and 'tabFromList'.
module Janus.Examples.MCTS
  ( MaxNodes,
    NumMoves,
    MaxTrace,
    OutLen,
    MCTSConfig (..),
    defaultMCTSConfig,
    validateConfig,
    ChildStat (..),
    TracePoint (..),
    MCTSResult (..),
    mctsSearchKernel,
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

-- | Core Janus UCT Monte Carlo Tree Search kernel inside 'runTensorST'.
mctsSearchKernel ::
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Word64 ->
  VectorTab OutLen (Expr Double)
mctsSearchKernel initBoard initPlayer numSims explC seed = runTensorST $ do
  boardTab <- newMTab (forIx @(IxFin MaxNodes) (const (0 :: Expr Int64)))
  playerTab <- newMTab (forIx @(IxFin MaxNodes) (const (1 :: Expr Int64)))
  parentTab <- newMTab (forIx @(IxFin MaxNodes) (const (-1 :: Expr Int64)))
  visitsTab <- newMTab (forIx @(IxFin MaxNodes) (const (0 :: Expr Int64)))
  winsTab <- newMTab (forIx @(IxFin MaxNodes) (const (0.0 :: Expr Double)))
  terminalTab <- newMTab (forIx @(IxFin MaxNodes) (const (0 :: Expr Int64)))
  childrenTab <- newMTab (forIx @(IxProd (IxFin MaxNodes) (IxFin NumMoves)) (const (-1 :: Expr Int64)))
  untriedBuf <- newMTab (forIx @(IxFin NumMoves) (const (0 :: Expr Int64)))
  legalBuf <- newMTab (forIx @(IxFin NumMoves) (const (0 :: Expr Int64)))
  outTab <- newMTab (forIx @(IxFin OutLen) (const (0.0 :: Expr Double)))

  let safePlayer = select (initPlayer .== 2) 2 1
      safeSims = select (numSims .< 1) 1 numSims
      safeExplC = select (explC .>= 0.0 .&& explC .<= 1.0e9) explC 0.0
      ckptStep = quotT (safeSims + 19) 20
      (boards, players, parents, visits, wins, terms, children) =
        (liveMTab boardTab, liveMTab playerTab, liveMTab parentTab, liveMTab visitsTab, liveMTab winsTab, liveMTab terminalTab, liveMTab childrenTab)

  writeMTab boardTab (IxConst 0) initBoard
  writeMTab playerTab (IxConst 0) safePlayer
  writeMTab terminalTab (IxConst 0) (checkTerminalE initBoard)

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
  ckptCountR <- newTRef (0 :: Expr Int64)
  bestMoveR <- newTRef (-1 :: Expr Int64)
  bestVisitsR <- newTRef (-1 :: Expr Int64)
  bestQR <- newTRef (-2.0 :: Expr Double)

  let scanRootBest recordStats = do
        writeTRef bestMoveR (-1)
        writeTRef bestVisitsR (-1)
        writeTRef bestQR (-2.0)
        forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) -> do
          let cid = children ! IxPair (IxConst 0) m
          whenST (cid .>= 0) $ do
            let cv = visits ! IxOrd cid
                cw = wins ! IxOrd cid
                cq = select (cv .> 0) (cw / castT cv) 0.0
            when recordStats $ do
              writeMTab outTab (IxOrd mOrd) (castT cv)
              writeMTab outTab (IxOrd (9 + mOrd)) cw
            curBV <- readTRef bestVisitsR
            curBQ <- readTRef bestQR
            whenST (cv .> curBV .|| (cv .== curBV .&& cq .> curBQ)) $ do
              writeTRef bestVisitsR cv
              writeTRef bestQR cq
              writeTRef bestMoveR mOrd

  whileSTM (pure (peekTRef simR .< safeSims)) $ do
    -- Phase 1 & 2: UCT Selection and single-child Expansion.
    writeTRef curNodeR 0
    writeTRef selDoneR falseT
    writeTRef depthR 0
    whileSTM (pure (bnot (peekTRef selDoneR) .&& peekTRef depthR .< 10)) $ do
      cur <- readTRef curNodeR
      let curIx = IxOrd cur
          curTerm = terms ! curIx
      whenST (curTerm ./= 0) (writeTRef selDoneR trueT)
      whenST (curTerm .== 0) $ do
        let curBoard = boards ! curIx
            curPlayer = players ! curIx
            curVisits = visits ! curIx
            logParent = log (castT (select (curVisits .< 1) 1 curVisits))
        writeTRef nUntriedR 0
        writeTRef bestChildR (-1)
        writeTRef bestUctR (-1.0e30)
        forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) ->
          whenST (cellAtE curBoard mOrd .== 0) $ do
            let cid = children ! IxPair curIx m
            whenST (cid .< 0) $ do
              nu <- readTRef nUntriedR
              writeMTab untriedBuf (IxOrd nu) mOrd
              writeTRef nUntriedR (nu + 1)
            whenST (cid .>= 0) $ do
              let cv = visits ! IxOrd cid
                  safeCv = castT (select (cv .< 1) 1 cv) :: Expr Double
                  uct = (wins ! IxOrd cid) / safeCv + safeExplC * sqrt (logParent / safeCv)
              bUct <- readTRef bestUctR
              whenST (uct .> bUct) $ do
                writeTRef bestUctR uct
                writeTRef bestChildR cid
        nu <- readTRef nUntriedR
        nc <- readTRef nodeCountR
        whenST (nu .> 0) $ do
          whenST (nc .< 1024) $ do
            sim <- readTRef simR
            chosenMove <- readMTab untriedBuf (IxOrd (randIndex seed (castT (sim * 256)) nu))
            let nextBoard = setCellE curBoard chosenMove curPlayer
                ncIx = IxOrd nc
            writeMTab boardTab ncIx nextBoard
            writeMTab playerTab ncIx (3 - curPlayer)
            writeMTab parentTab ncIx cur
            writeMTab visitsTab ncIx 0
            writeMTab winsTab ncIx 0.0
            writeMTab terminalTab ncIx (checkTerminalE nextBoard)
            writeMTab childrenTab (IxPair curIx (IxOrd chosenMove)) nc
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
        leafPlayer = players ! leafIx
    writeTRef rollBoardR (boards ! leafIx)
    writeTRef rollPlayerR leafPlayer
    writeTRef rollTermR (terms ! leafIx)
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
          writeMTab legalBuf (IxOrd nl) mOrd
          writeTRef nLegalR (nl + 1)
      nl <- readTRef nLegalR
      whenST (nl .> 0) $ do
        rMove <- readMTab legalBuf (IxOrd (randIndex seed (castT (sim * 256 + 1 + rStep)) nl))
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
      writeMTab visitsTab bnIx ((visits ! bnIx) + 1)
      writeMTab winsTab bnIx ((wins ! bnIx) + bv)
      writeTRef bpNodeR (parents ! bnIx)
      writeTRef bpValR (negate bv)
      modifyTRef bpGuardR (+ 1)

    -- Record convergence checkpoint.
    simNow <- readTRef simR
    let sim1 = simNow + 1
    whenST (remT sim1 ckptStep .== 0 .|| sim1 .== safeSims) $ do
      ck <- readTRef ckptCountR
      whenST (ck .< 20) $ do
        scanRootBest False
        bm <- readTRef bestMoveR
        bq <- readTRef bestQR
        let base = 24 + ck * 4
        writeMTab outTab (IxOrd base) (castT sim1)
        writeMTab outTab (IxOrd (base + 1)) (castT (select (bm .< 0) 0 bm))
        writeMTab outTab (IxOrd (base + 2)) (select (bm .< 0) 0.0 bq)
        writeMTab outTab (IxOrd (base + 3)) (castT (visits ! IxConst 0))
        writeTRef ckptCountR (ck + 1)

    modifyTRef simR (+ 1)

  -- Extract final root child statistics and summary scalars.
  scanRootBest True
  finBM <- readTRef bestMoveR
  finBQ <- readTRef bestQR
  finNC <- readTRef nodeCountR
  finCK <- readTRef ckptCountR
  writeMTab outTab (IxConst 18) (castT (visits ! IxConst 0))
  writeMTab outTab (IxConst 19) (wins ! IxConst 0)
  writeMTab outTab (IxConst 20) (castT (select (finBM .< 0) 0 finBM))
  writeMTab outTab (IxConst 21) (select (finBM .< 0) 0.0 finBQ)
  writeMTab outTab (IxConst 22) (castT finNC)
  writeMTab outTab (IxConst 23) (castT finCK)
  freezeMTab outTab

-- | Batched 3-board concurrent UCT MCTS kernel executing all 3 independent
-- Tic-Tac-Toe searches simultaneously via 'parForST_' in a single compiled
-- launch (preserving exact single-tree UCT semantics for each board).
mctsBatch3Kernel ::
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Int64) ->
  VectorTab 3 (Expr Double) ->
  Expr Word64 ->
  MatrixTab 3 OutLen (Expr Double)
mctsBatch3Kernel initBoards initPlayers numSimsV explCV seed = runTensorST $ do
  boardTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  playerTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (1 :: Expr Int64)))
  parentTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (-1 :: Expr Int64)))
  visitsTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  winsTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (0.0 :: Expr Double)))
  terminalTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin MaxNodes)) (const (0 :: Expr Int64)))
  childrenTab <- newMTab (forIx @(IxProd (IxFin 3) (IxProd (IxFin MaxNodes) (IxFin NumMoves))) (const (-1 :: Expr Int64)))
  untriedBuf <- newMTab (forIx @(IxProd (IxFin 3) (IxFin NumMoves)) (const (0 :: Expr Int64)))
  legalBuf <- newMTab (forIx @(IxProd (IxFin 3) (IxFin NumMoves)) (const (0 :: Expr Int64)))
  outTab <- newMTab (forIx @(IxProd (IxFin 3) (IxFin OutLen)) (const (0.0 :: Expr Double)))

  let (boards, players, parents, visits, wins, terms, children) =
        (liveMTab boardTab, liveMTab playerTab, liveMTab parentTab, liveMTab visitsTab, liveMTab winsTab, liveMTab terminalTab, liveMTab childrenTab)

  parForST_ @(IxFin 3) $ \bIx -> do
    let initBoard = initBoards ! bIx
        initPlayer = initPlayers ! bIx
        numSims = numSimsV ! bIx
        explC = explCV ! bIx
        safePlayer = select (initPlayer .== 2) 2 1
        safeSims = select (numSims .< 1) 1 numSims
        safeExplC = select (explC .>= 0.0 .&& explC .<= 1.0e9) explC 0.0
        ckptStep = quotT (safeSims + 19) 20

    writeMTab boardTab (IxPair bIx (IxConst 0)) initBoard
    writeMTab playerTab (IxPair bIx (IxConst 0)) safePlayer
    writeMTab terminalTab (IxPair bIx (IxConst 0)) (checkTerminalE initBoard)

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
    ckptCountR <- newTRef (0 :: Expr Int64)
    bestMoveR <- newTRef (-1 :: Expr Int64)
    bestVisitsR <- newTRef (-1 :: Expr Int64)
    bestQR <- newTRef (-2.0 :: Expr Double)

    let scanRootBest recordStats = do
          writeTRef bestMoveR (-1)
          writeTRef bestVisitsR (-1)
          writeTRef bestQR (-2.0)
          forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) -> do
            let cid = children ! IxPair bIx (IxPair (IxConst 0) m)
            whenST (cid .>= 0) $ do
              let cv = visits ! IxPair bIx (IxOrd cid)
                  cw = wins ! IxPair bIx (IxOrd cid)
                  cq = select (cv .> 0) (cw / castT cv) 0.0
              when recordStats $ do
                writeMTab outTab (IxPair bIx (IxOrd mOrd)) (castT cv)
                writeMTab outTab (IxPair bIx (IxOrd (9 + mOrd))) cw
              curBV <- readTRef bestVisitsR
              curBQ <- readTRef bestQR
              whenST (cv .> curBV .|| (cv .== curBV .&& cq .> curBQ)) $ do
                writeTRef bestVisitsR cv
                writeTRef bestQR cq
                writeTRef bestMoveR mOrd

    whileSTM (pure (peekTRef simR .< safeSims)) $ do
      writeTRef curNodeR 0
      writeTRef selDoneR falseT
      writeTRef depthR 0
      whileSTM (pure (bnot (peekTRef selDoneR) .&& peekTRef depthR .< 10)) $ do
        cur <- readTRef curNodeR
        let curIx = IxOrd cur
            curTerm = terms ! IxPair bIx curIx
        whenST (curTerm ./= 0) (writeTRef selDoneR trueT)
        whenST (curTerm .== 0) $ do
          let curBoard = boards ! IxPair bIx curIx
              curPlayer = players ! IxPair bIx curIx
              curVisits = visits ! IxPair bIx curIx
              logParent = log (castT (select (curVisits .< 1) 1 curVisits))
          writeTRef nUntriedR 0
          writeTRef bestChildR (-1)
          writeTRef bestUctR (-1.0e30)
          forST_ @(IxFin NumMoves) $ \m@(IxOrd mOrd) ->
            whenST (cellAtE curBoard mOrd .== 0) $ do
              let cid = children ! IxPair bIx (IxPair curIx m)
              whenST (cid .< 0) $ do
                nu <- readTRef nUntriedR
                writeMTab untriedBuf (IxPair bIx (IxOrd nu)) mOrd
                writeTRef nUntriedR (nu + 1)
              whenST (cid .>= 0) $ do
                let cv = visits ! IxPair bIx (IxOrd cid)
                    safeCv = castT (select (cv .< 1) 1 cv) :: Expr Double
                    uct = (wins ! IxPair bIx (IxOrd cid)) / safeCv + safeExplC * sqrt (logParent / safeCv)
                bUct <- readTRef bestUctR
                whenST (uct .> bUct) $ do
                  writeTRef bestUctR uct
                  writeTRef bestChildR cid
          nu <- readTRef nUntriedR
          nc <- readTRef nodeCountR
          whenST (nu .> 0) $ do
            whenST (nc .< 1024) $ do
              sim <- readTRef simR
              chosenMove <- readMTab untriedBuf (IxPair bIx (IxOrd (randIndex seed (castT (sim * 256)) nu)))
              let nextBoard = setCellE curBoard chosenMove curPlayer
                  ncIx = IxOrd nc
              writeMTab boardTab (IxPair bIx ncIx) nextBoard
              writeMTab playerTab (IxPair bIx ncIx) (3 - curPlayer)
              writeMTab parentTab (IxPair bIx ncIx) cur
              writeMTab visitsTab (IxPair bIx ncIx) 0
              writeMTab winsTab (IxPair bIx ncIx) 0.0
              writeMTab terminalTab (IxPair bIx ncIx) (checkTerminalE nextBoard)
              writeMTab childrenTab (IxPair bIx (IxPair curIx (IxOrd chosenMove))) nc
              writeTRef nodeCountR (nc + 1)
              writeTRef curNodeR nc
              writeTRef selDoneR trueT
            whenST (nc .>= 1024) (writeTRef selDoneR trueT)
          whenST (nu .== 0) $ do
            bc <- readTRef bestChildR
            whenST (bc .>= 0) (writeTRef curNodeR bc >> modifyTRef depthR (+ 1))
            whenST (bc .< 0) (writeTRef selDoneR trueT)

      leafNode <- readTRef curNodeR
      let leafIx = IxOrd leafNode
          leafPlayer = players ! IxPair bIx leafIx
      writeTRef rollBoardR (boards ! IxPair bIx leafIx)
      writeTRef rollPlayerR leafPlayer
      writeTRef rollTermR (terms ! IxPair bIx leafIx)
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
            writeMTab legalBuf (IxPair bIx (IxOrd nl)) mOrd
            writeTRef nLegalR (nl + 1)
        nl <- readTRef nLegalR
        whenST (nl .> 0) $ do
          rMove <- readMTab legalBuf (IxPair bIx (IxOrd (randIndex seed (castT (sim * 256 + 1 + rStep)) nl)))
          let rb' = setCellE rb rMove rp
          writeTRef rollBoardR rb'
          writeTRef rollPlayerR (3 - rp)
          writeTRef rollTermR (checkTerminalE rb')
        whenST (nl .== 0) (writeTRef rollTermR 3)
        writeTRef rollStepR (rStep + 1)

      finTerm <- readTRef rollTermR
      let reward = select (finTerm .== (3 - leafPlayer)) (1.0 :: Expr Double) (select (finTerm .== leafPlayer) (-1.0) 0.0)
      writeTRef bpNodeR leafNode
      writeTRef bpValR reward
      writeTRef bpGuardR 0
      whileSTM (pure (peekTRef bpNodeR .>= 0 .&& peekTRef bpGuardR .< 16)) $ do
        bn <- readTRef bpNodeR
        bv <- readTRef bpValR
        let bnIx = IxOrd bn
        writeMTab visitsTab (IxPair bIx bnIx) ((visits ! IxPair bIx bnIx) + 1)
        writeMTab winsTab (IxPair bIx bnIx) ((wins ! IxPair bIx bnIx) + bv)
        writeTRef bpNodeR (parents ! IxPair bIx bnIx)
        writeTRef bpValR (negate bv)
        modifyTRef bpGuardR (+ 1)

      simNow <- readTRef simR
      let sim1 = simNow + 1
      whenST (remT sim1 ckptStep .== 0 .|| sim1 .== safeSims) $ do
        ck <- readTRef ckptCountR
        whenST (ck .< 20) $ do
          scanRootBest False
          bm <- readTRef bestMoveR
          bq <- readTRef bestQR
          let base = 24 + ck * 4
          writeMTab outTab (IxPair bIx (IxOrd base)) (castT sim1)
          writeMTab outTab (IxPair bIx (IxOrd (base + 1))) (castT (select (bm .< 0) 0 bm))
          writeMTab outTab (IxPair bIx (IxOrd (base + 2))) (select (bm .< 0) 0.0 bq)
          writeMTab outTab (IxPair bIx (IxOrd (base + 3))) (castT (visits ! IxPair bIx (IxConst 0)))
          writeTRef ckptCountR (ck + 1)

      modifyTRef simR (+ 1)

    scanRootBest True
    finBM <- readTRef bestMoveR
    finBQ <- readTRef bestQR
    finNC <- readTRef nodeCountR
    finCK <- readTRef ckptCountR
    writeMTab outTab (IxPair bIx (IxConst 18)) (castT (visits ! IxPair bIx (IxConst 0)))
    writeMTab outTab (IxPair bIx (IxConst 19)) (wins ! IxPair bIx (IxConst 0))
    writeMTab outTab (IxPair bIx (IxConst 20)) (castT (select (finBM .< 0) 0 finBM))
    writeMTab outTab (IxPair bIx (IxConst 21)) (select (finBM .< 0) 0.0 finBQ)
    writeMTab outTab (IxPair bIx (IxConst 22)) (castT finNC)
    writeMTab outTab (IxPair bIx (IxConst 23)) (castT finCK)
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
  -- Run all 3 independent UCT board searches concurrently in ONE parForST_ launch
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
