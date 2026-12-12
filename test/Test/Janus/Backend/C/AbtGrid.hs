{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Test.Janus.Backend.C.AbtGrid
  ( test_abt_grid,
  )
where

import Control.Exception (bracket)
import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Control.Monad.Reader (asks)
import Data.Bits (xor)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf)
import Data.Proxy (Proxy (..))
import Data.Word (Word32)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff, pokeElemOff, sizeOf)
import Janus.Backend.C (JanusCMT, JanusCT, PortableC)
import Janus.Backend.C.AbtGrid
  ( AbtGridDims (..),
    JanusAbtGridCCSE,
    emitAbtGridLaunchCSE,
    mkAbtGridDims1D,
    showJanusAbtGrid,
    withAbtLaunchCounts,
    withArgobotsXstreams,
    withJanusAbtGrid,
    withJanusAbtGridPortable,
  )
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDAThreadInfo (..),
    CmdAtomicAdd (..),
    CmdSharedMem (..),
    CmdSync (..),
    CmdWarpShuffle (..),
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Command.Cond (whenM_)
import qualified Janus.Command.Memory as M
import Janus.Command.Range (rangeM)
import Janus.Command.Ref (letM)
import Janus.Constraints (LocalArgs (..))
import Janus.Expression.Cast (ExpFloatingCast (..), ExpIntegralCast (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

withTempBuildCfg :: String -> (CBuildConfig -> IO a) -> IO a
withTempBuildCfg tag k = do
  mTmp <- lookupEnv "TMPDIR"
  let base = maybe "/tmp" id mTmp
      dir = base </> ("janus-abtgrid-test-" <> tag)
  bracket
    (createDirectoryIfMissing True dir >> pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir))
    (\_ -> doesDirectoryExist dir >>= \e -> if e then removeDirectoryRecursive dir else pure ())
    k

test_abt_grid :: TestTree
test_abt_grid =
  testGroup
    "Janus.Backend.C.AbtGrid"
    [ testCase "3D threadIdx/blockIdx/blockDim/gridDim on LinuxX86_64 and PortableC (1 grid launch, 0 pfor)" test3DIndices,
      testCase "Per-block withSharedArray + syncBlock block isolation" testSharedMemIsolation,
      testCase "Warp shuffles (shflDownSync/shflUpSync/shflXorSync/shflSync): partial (13), full (32), multi-warp (64)" testWarpShuffles,
      testCase "Multi-phase syncGrid + atomicAdd across blocks" testMultiPhaseSyncGridAtomics,
      testCase "Oversubscription deadlock-freedom: 256 ULTs (8x32) on 2 Argobots ESs with warp+block+grid barriers" testOversubscribedDeadlockFreedom,
      testCase "Generated C codegen emits 1 janus_abt_launch_grid and 0 janus_abt_parallel_for" testCodegenInspection
    ]

--------------------------------------------------------------------------------
-- 1. 3D Thread & Block Indices (LinuxX86_64 + PortableC)
--------------------------------------------------------------------------------

test3DIndices :: Assertion
test3DIndices = do
  let gx = 2 :: Int
      gy = 2 :: Int
      gz = 2 :: Int
      bx = 3 :: Int
      by = 2 :: Int
      bz = 2 :: Int
      nBlocks = gx * gy * gz
      nPerBlock = bx * by * bz
      nTotal = nBlocks * nPerBlock
      dimsFor :: forall t. AbtGridDims t
      dimsFor =
        AbtGridDims
          { agdGridX = fromIntegral gx,
            agdGridY = fromIntegral gy,
            agdGridZ = fromIntegral gz,
            agdBlockX = fromIntegral bx,
            agdBlockY = fromIntegral by,
            agdBlockZ = fromIntegral bz
          }
      kernel ::
        forall t.
        ( t ~ LinuxX86_64
        ) =>
        JanusCT t (Ptr Int64) ->
        JanusCMT t ()
      kernel outP =
        emitAbtGridLaunchCSE "idx3d" (dimsFor @t) (LACons outP LANil) $ \(LACons gOut LANil) -> do
          tix <- asks _cudaThreadInfoThreadIdxX
          tiy <- asks _cudaThreadInfoThreadIdxY
          tiz <- asks _cudaThreadInfoThreadIdxZ
          bix <- asks _cudaThreadInfoBlockIdxX
          biy <- asks _cudaThreadInfoBlockIdxY
          biz <- asks _cudaThreadInfoBlockIdxZ
          bdx <- asks _cudaThreadInfoBlockDimX
          bdy <- asks _cudaThreadInfoBlockDimY
          bdz <- asks _cudaThreadInfoBlockDimZ
          gdx <- asks _cudaThreadInfoGridDimX
          gdy <- asks _cudaThreadInfoGridDimY
          gdz <- asks _cudaThreadInfoGridDimZ
          blkLin <- letM $ (biz * gdy + biy) * gdx + bix
          tidLin <- letM $ (tiz * bdy + tiy) * bdx + tix
          gid <- letM $ toIntegral @_ @Int32 @Int64 (blkLin * (bdx * bdy * bdz) + tidLin)
          let packed =
                toIntegral @_ @Int32 @Int64 bix
                  + 10 * toIntegral @_ @Int32 @Int64 biy
                  + 100 * toIntegral @_ @Int32 @Int64 biz
                  + 1000 * toIntegral @_ @Int32 @Int64 tix
                  + 10000 * toIntegral @_ @Int32 @Int64 tiy
                  + 100000 * toIntegral @_ @Int32 @Int64 tiz
                  + 1000000 * toIntegral @_ @Int32 @Int64 (gdx + gdy * 10 + gdz * 100)
                  + 1000000000 * toIntegral @_ @Int32 @Int64 (bdx + bdy * 10 + bdz * 100)
          M.pokeElemOff gOut packed gid

      kernelPortable :: JanusCT PortableC (Ptr Int64) -> JanusCMT PortableC ()
      kernelPortable outP =
        emitAbtGridLaunchCSE "idx3d_p" (dimsFor @PortableC) (LACons outP LANil) $ \(LACons gOut LANil) -> do
          tix <- asks _cudaThreadInfoThreadIdxX
          tiy <- asks _cudaThreadInfoThreadIdxY
          tiz <- asks _cudaThreadInfoThreadIdxZ
          bix <- asks _cudaThreadInfoBlockIdxX
          biy <- asks _cudaThreadInfoBlockIdxY
          biz <- asks _cudaThreadInfoBlockIdxZ
          bdx <- asks _cudaThreadInfoBlockDimX
          bdy <- asks _cudaThreadInfoBlockDimY
          bdz <- asks _cudaThreadInfoBlockDimZ
          gdx <- asks _cudaThreadInfoGridDimX
          gdy <- asks _cudaThreadInfoGridDimY
          gdz <- asks _cudaThreadInfoGridDimZ
          blkLin <- letM $ (biz * gdy + biy) * gdx + bix
          tidLin <- letM $ (tiz * bdy + tiy) * bdx + tix
          gid <- letM $ toIntegral @_ @Int32 @Int64 (blkLin * (bdx * bdy * bdz) + tidLin)
          let packed =
                toIntegral @_ @Int32 @Int64 bix
                  + 10 * toIntegral @_ @Int32 @Int64 biy
                  + 100 * toIntegral @_ @Int32 @Int64 biz
                  + 1000 * toIntegral @_ @Int32 @Int64 tix
                  + 10000 * toIntegral @_ @Int32 @Int64 tiy
                  + 100000 * toIntegral @_ @Int32 @Int64 tiz
                  + 1000000 * toIntegral @_ @Int32 @Int64 (gdx + gdy * 10 + gdz * 100)
                  + 1000000000 * toIntegral @_ @Int32 @Int64 (bdx + bdy * 10 + bdz * 100)
          M.pokeElemOff gOut packed gid

      expectedAt gid =
        let blkLin = gid `div` nPerBlock
            tidLin = gid `mod` nPerBlock
            bix = blkLin `mod` gx
            biy = (blkLin `div` gx) `mod` gy
            biz = blkLin `div` (gx * gy)
            tix = tidLin `mod` bx
            tiy = (tidLin `div` bx) `mod` by
            tiz = tidLin `div` (bx * by)
         in fromIntegral
              ( bix
                  + 10 * biy
                  + 100 * biz
                  + 1000 * tix
                  + 10000 * tiy
                  + 100000 * tiz
                  + 1000000 * (gx + gy * 10 + gz * 100)
                  + 1000000000 * (bx + by * 10 + bz * 100)
              ) ::
              Int64

  withTempBuildCfg "idx3d" $ \bCfg ->
    allocaBytes (nTotal * sizeOf (undefined :: Int64)) $ \pOut -> do
      -- Native LinuxX86_64
      forM_ [0 .. nTotal - 1] $ \i -> pokeElemOff pOut i (-1 :: Int64)
      ((), gCnt, pCnt) <- withAbtLaunchCounts $ withJanusAbtGrid bCfg (kernel @LinuxX86_64) (\fn -> fn pOut)
      assertEqual "LinuxX86_64 grid launch count" 1 gCnt
      assertEqual "LinuxX86_64 pfor launch count" 0 pCnt
      forM_ [0 .. nTotal - 1] $ \i -> do
        v <- peekElemOff pOut i
        assertEqual ("LinuxX86_64 idx3d[" <> show i <> "]") (expectedAt i) v

      -- PortableC
      forM_ [0 .. nTotal - 1] $ \i -> pokeElemOff pOut i (-1 :: Int64)
      ((), gCntP, pCntP) <- withAbtLaunchCounts $ withJanusAbtGridPortable bCfg kernelPortable (\fn -> fn pOut)
      assertEqual "PortableC grid launch count" 1 gCntP
      assertEqual "PortableC pfor launch count" 0 pCntP
      forM_ [0 .. nTotal - 1] $ \i -> do
        v <- peekElemOff pOut i
        assertEqual ("PortableC idx3d[" <> show i <> "]") (expectedAt i) v

--------------------------------------------------------------------------------
-- 2. Per-Block Shared Memory & syncBlock Isolation
--------------------------------------------------------------------------------

testSharedMemIsolation :: Assertion
testSharedMemIsolation = do
  let nBlocks = 4 :: Int
      bDim = 8 :: Int
      nTotal = nBlocks * bDim
      hostProg :: JanusCT LinuxX86_64 (Ptr Int64) -> JanusCMT LinuxX86_64 ()
      hostProg outP =
        emitAbtGridLaunchCSE "smem_iso" (mkAbtGridDims1D (fromIntegral nBlocks) (fromIntegral bDim)) (LACons outP LANil) $
          \(LACons gOut LANil) ->
            withSharedArray (Proxy @8) $ \(smem :: JanusAbtGridCCSE LinuxX86_64 (Ptr Int64)) -> do
              bix <- asks _cudaThreadInfoBlockIdxX
              tix <- asks _cudaThreadInfoThreadIdxX
              bdx <- asks _cudaThreadInfoBlockDimX
              let val = toIntegral @_ @Int32 @Int64 (bix * 100 + tix)
              M.pokeElemOff smem val (toIntegral tix)
              syncBlock
              nbr <- letM $ (tix + 1) `remainder` bdx
              got <- M.peekElemOff smem (toIntegral nbr)
              gid <- letM $ toIntegral @_ @Int32 @Int64 (bix * bdx + tix)
              M.pokeElemOff gOut got gid
  withTempBuildCfg "smem" $ \bCfg ->
    allocaBytes (nTotal * sizeOf (undefined :: Int64)) $ \pOut -> do
      ((), gCnt, pCnt) <- withAbtLaunchCounts $ withJanusAbtGrid bCfg hostProg (\fn -> fn pOut)
      assertEqual "smem grid launches" 1 gCnt
      assertEqual "smem pfor launches" 0 pCnt
      forM_ [0 .. nBlocks - 1] $ \b ->
        forM_ [0 .. bDim - 1] $ \t -> do
          let idx = b * bDim + t
              expected = fromIntegral (b * 100 + ((t + 1) `mod` bDim)) :: Int64
          got <- peekElemOff pOut idx
          assertEqual ("smem block=" <> show b <> " tid=" <> show t) expected got

--------------------------------------------------------------------------------
-- 3. Warp Shuffles (Partial, Full, and Multi-Warp)
--------------------------------------------------------------------------------

testWarpShuffles :: Assertion
testWarpShuffles =
  forM_ [13 :: Int, 32, 64] $ \bDim -> do
    let nBlocks = 2 :: Int
        nTotal = nBlocks * bDim
        fullMask = 0xffffffff :: Word32
        hostProg ::
          JanusCT LinuxX86_64 (Ptr Int32) ->
          JanusCT LinuxX86_64 (Ptr Int32) ->
          JanusCT LinuxX86_64 (Ptr Int32) ->
          JanusCT LinuxX86_64 (Ptr Double) ->
          JanusCMT LinuxX86_64 ()
        hostProg pDown pUp pXor pBcast =
          emitAbtGridLaunchCSE
            ("shfl_" <> show bDim)
            (mkAbtGridDims1D (fromIntegral nBlocks) (fromIntegral bDim))
            (LACons pDown (LACons pUp (LACons pXor (LACons pBcast LANil))))
            $ \(LACons gDown (LACons gUp (LACons gXor (LACons gBcast LANil)))) -> do
              bix <- asks _cudaThreadInfoBlockIdxX
              tix <- asks _cudaThreadInfoThreadIdxX
              bdx <- asks _cudaThreadInfoBlockDimX
              gid <- letM $ toIntegral @_ @Int32 @Int64 (bix * bdx + tix)
              vI32 <- letM $ bix * 1000 + tix
              d1 <- shflDownSync (fromIntegral fullMask) vI32 1
              u1 <- shflUpSync (fromIntegral fullMask) vI32 1
              x1 <- shflXorSync (fromIntegral fullMask) vI32 1
              let vF64 = fromIntegral (bDim * 10) + toFloating @_ @Int32 @Double vI32
              bc <- shflSync (fromIntegral fullMask) vF64 0
              M.pokeElemOff gDown d1 gid
              M.pokeElemOff gUp u1 gid
              M.pokeElemOff gXor x1 gid
              M.pokeElemOff gBcast bc gid
    withTempBuildCfg ("shfl-" <> show bDim) $ \bCfg ->
      allocaBytes (nTotal * sizeOf (undefined :: Int32)) $ \pDown ->
        allocaBytes (nTotal * sizeOf (undefined :: Int32)) $ \pUp ->
          allocaBytes (nTotal * sizeOf (undefined :: Int32)) $ \pXor ->
            allocaBytes (nTotal * sizeOf (undefined :: Double)) $ \pBcast -> do
              ((), gCnt, pCnt) <-
                withAbtLaunchCounts $
                  withJanusAbtGrid bCfg hostProg (\fn -> fn pDown pUp pXor pBcast)
              assertEqual ("shfl bDim=" <> show bDim <> " grid launches") 1 gCnt
              assertEqual ("shfl bDim=" <> show bDim <> " pfor launches") 0 pCnt
              forM_ [0 .. nBlocks - 1] $ \b ->
                forM_ [0 .. bDim - 1] $ \t -> do
                  let idx = b * bDim + t
                      warpId = t `div` 32
                      warpBase = warpId * 32
                      lane = t `mod` 32
                      wSize = min 32 (bDim - warpBase)
                      srcDown = if lane + 1 < wSize then warpBase + lane + 1 else t
                      srcUp = if lane - 1 >= 0 then warpBase + lane - 1 else t
                      xorLane = lane `xor` 1
                      srcXor = if xorLane < wSize then warpBase + xorLane else t
                      expDown = fromIntegral (b * 1000 + srcDown) :: Int32
                      expUp = fromIntegral (b * 1000 + srcUp) :: Int32
                      expXor = fromIntegral (b * 1000 + srcXor) :: Int32
                      expBcast = fromIntegral (bDim * 10 + b * 1000 + warpBase) :: Double
                  gotDown <- peekElemOff pDown idx
                  gotUp <- peekElemOff pUp idx
                  gotXor <- peekElemOff pXor idx
                  gotBcast <- peekElemOff pBcast idx
                  assertEqual ("shflDown bDim=" <> show bDim <> " idx=" <> show idx) expDown gotDown
                  assertEqual ("shflUp bDim=" <> show bDim <> " idx=" <> show idx) expUp gotUp
                  assertEqual ("shflXor bDim=" <> show bDim <> " idx=" <> show idx) expXor gotXor
                  assertEqual ("shflSync bDim=" <> show bDim <> " idx=" <> show idx) expBcast gotBcast

--------------------------------------------------------------------------------
-- 4. Multi-Phase syncGrid + Atomics Across Blocks
--------------------------------------------------------------------------------

testMultiPhaseSyncGridAtomics :: Assertion
testMultiPhaseSyncGridAtomics = do
  let nBlocks = 4 :: Int
      bDim = 8 :: Int
      nTotal = nBlocks * bDim
      hostProg ::
        JanusCT LinuxX86_64 (Ptr Int64) ->
        JanusCT LinuxX86_64 (Ptr Int64) ->
        JanusCMT LinuxX86_64 ()
      hostProg counterP outP =
        emitAbtGridLaunchCSE
          "grid_atomic"
          (mkAbtGridDims1D (fromIntegral nBlocks) (fromIntegral bDim))
          (LACons counterP (LACons outP LANil))
          $ \(LACons gCounter (LACons gOut LANil)) -> do
            bix <- asks _cudaThreadInfoBlockIdxX
            tix <- asks _cudaThreadInfoThreadIdxX
            bdx <- asks _cudaThreadInfoBlockDimX
            gid <- letM $ toIntegral @_ @Int32 @Int64 (bix * bdx + tix)
            -- Phase 1: all blocks atomically accumulate into counter[0]
            _ <- atomicAddPtr gCounter (gid + 1)
            syncGrid
            -- Phase 2: every ULT reads global sum and writes counter[0] + gid
            tot <- M.peekElemOff gCounter (0 :: JanusAbtGridCCSE LinuxX86_64 Int64)
            M.pokeElemOff gOut (tot + gid) gid
            syncGrid
            -- Phase 3: global thread 0 aggregates out[0..nTotal-1] into counter[1]
            whenM_ (gid `eq` 0) $
              rangeM 0 (fromIntegral nTotal :: JanusAbtGridCCSE LinuxX86_64 Int64) $ \k -> do
                v <- M.peekElemOff gOut k
                cur <- M.peekElemOff gCounter (1 :: JanusAbtGridCCSE LinuxX86_64 Int64)
                M.pokeElemOff gCounter (cur + v) (1 :: JanusAbtGridCCSE LinuxX86_64 Int64)
  withTempBuildCfg "grid-atomic" $ \bCfg ->
    allocaBytes (2 * sizeOf (undefined :: Int64)) $ \pCounter ->
      allocaBytes (nTotal * sizeOf (undefined :: Int64)) $ \pOut -> do
        pokeElemOff pCounter 0 (0 :: Int64)
        pokeElemOff pCounter 1 (0 :: Int64)
        ((), gCnt, pCnt) <-
          withAbtLaunchCounts $
            withJanusAbtGrid bCfg hostProg (\fn -> fn pCounter pOut)
        assertEqual "grid-atomic grid launches" 1 gCnt
        assertEqual "grid-atomic pfor launches" 0 pCnt
        let expectedSum = fromIntegral (nTotal * (nTotal + 1) `div` 2) :: Int64
            expectedPhase3 = fromIntegral nTotal * expectedSum + fromIntegral ((nTotal - 1) * nTotal `div` 2) :: Int64
        c0 <- peekElemOff pCounter 0
        c1 <- peekElemOff pCounter 1
        assertEqual "counter[0]" expectedSum c0
        assertEqual "counter[1]" expectedPhase3 c1
        forM_ [0 .. nTotal - 1] $ \i -> do
          v <- peekElemOff pOut i
          assertEqual ("out[" <> show i <> "]") (expectedSum + fromIntegral i) v

--------------------------------------------------------------------------------
-- 5. Oversubscription Deadlock-Freedom (256 ULTs on 2 ESs)
--------------------------------------------------------------------------------

testOversubscribedDeadlockFreedom :: Assertion
testOversubscribedDeadlockFreedom =
  withArgobotsXstreams 2 $ do
    let nBlocks = 8 :: Int
        bDim = 32 :: Int
        nTotal = nBlocks * bDim
        fullMask = 0xffffffff :: Word32
        hostProg ::
          JanusCT LinuxX86_64 (Ptr Int64) ->
          JanusCT LinuxX86_64 (Ptr Int64) ->
          JanusCT LinuxX86_64 (Ptr Int64) ->
          JanusCMT LinuxX86_64 ()
        hostProg pGlobal pBlkSums pOut =
          emitAbtGridLaunchCSE
            "oversub_256"
            (mkAbtGridDims1D (fromIntegral nBlocks) (fromIntegral bDim))
            (LACons pGlobal (LACons pBlkSums (LACons pOut LANil)))
            $ \(LACons gGlobal (LACons gBlkSums (LACons gOut LANil))) ->
              withSharedArray (Proxy @1) $ \(smem :: JanusAbtGridCCSE LinuxX86_64 (Ptr Int64)) -> do
                bix <- asks _cudaThreadInfoBlockIdxX
                tix <- asks _cudaThreadInfoThreadIdxX
                bdx <- asks _cudaThreadInfoBlockDimX
                gdx <- asks _cudaThreadInfoGridDimX
                gid <- letM $ toIntegral @_ @Int32 @Int64 (bix * bdx + tix)
                -- Phase 1: full 32-lane warp butterfly reduction via shflXorSync (uses syncWarp)
                v0 <- letM (gid + 1)
                v1 <- shflXorSync (fromIntegral fullMask) v0 16 >>= \x -> letM (v0 + x)
                v2 <- shflXorSync (fromIntegral fullMask) v1 8 >>= \x -> letM (v1 + x)
                v3 <- shflXorSync (fromIntegral fullMask) v2 4 >>= \x -> letM (v2 + x)
                v4 <- shflXorSync (fromIntegral fullMask) v3 2 >>= \x -> letM (v3 + x)
                v5 <- shflXorSync (fromIntegral fullMask) v4 1 >>= \x -> letM (v4 + x)
                whenM_ (tix `eq` 0) $ M.pokeElemOff smem v5 (0 :: JanusAbtGridCCSE LinuxX86_64 Int64)
                syncBlock
                -- Phase 2: thread 0 of each block publishes block sum & adds to globalAcc
                blkSum <- M.peekElemOff smem (0 :: JanusAbtGridCCSE LinuxX86_64 Int64)
                whenM_ (tix `eq` 0) $ do
                  M.pokeElemOff gBlkSums blkSum (toIntegral bix)
                  _ <- atomicAddPtr gGlobal blkSum
                  pure ()
                syncGrid
                -- Phase 3: every ULT reads globalAcc + neighbor block's sum
                tot <- M.peekElemOff gGlobal (0 :: JanusAbtGridCCSE LinuxX86_64 Int64)
                nbrBlk <- letM $ (bix + 1) `remainder` gdx
                nbrSum <- M.peekElemOff gBlkSums (toIntegral nbrBlk)
                M.pokeElemOff gOut (tot + nbrSum + toIntegral tix) gid
                syncGrid
    withTempBuildCfg "oversub" $ \bCfg ->
      allocaBytes (sizeOf (undefined :: Int64)) $ \pGlobal ->
        allocaBytes (nBlocks * sizeOf (undefined :: Int64)) $ \pBlkSums ->
          allocaBytes (nTotal * sizeOf (undefined :: Int64)) $ \pOut -> do
            pokeElemOff pGlobal 0 (0 :: Int64)
            ((), gCnt, pCnt) <-
              withAbtLaunchCounts $
                withJanusAbtGrid bCfg hostProg (\fn -> fn pGlobal pBlkSums pOut)
            assertEqual "oversub grid launches" 1 gCnt
            assertEqual "oversub pfor launches" 0 pCnt
            let expectedTotal = fromIntegral (nTotal * (nTotal + 1) `div` 2) :: Int64
                blkSumOf b =
                  let lo = b * bDim + 1
                      hi = (b + 1) * bDim
                   in fromIntegral ((lo + hi) * bDim `div` 2) :: Int64
            gotTotal <- peekElemOff pGlobal 0
            assertEqual "oversub global total" expectedTotal gotTotal
            forM_ [0 .. nBlocks - 1] $ \b ->
              forM_ [0 .. bDim - 1] $ \t -> do
                let idx = b * bDim + t
                    expected = expectedTotal + blkSumOf ((b + 1) `mod` nBlocks) + fromIntegral t
                got <- peekElemOff pOut idx
                assertEqual ("oversub out[" <> show idx <> "]") expected got

--------------------------------------------------------------------------------
-- 6. Generated C Inspection
--------------------------------------------------------------------------------

testCodegenInspection :: Assertion
testCodegenInspection = do
  let hostProg :: JanusCT LinuxX86_64 (Ptr Int64) -> JanusCMT LinuxX86_64 ()
      hostProg outP =
        emitAbtGridLaunchCSE "inspect" (mkAbtGridDims1D 2 4) (LACons outP LANil) $ \(LACons gOut LANil) -> do
          bix <- asks _cudaThreadInfoBlockIdxX
          tix <- asks _cudaThreadInfoThreadIdxX
          bdx <- asks _cudaThreadInfoBlockDimX
          gid <- letM $ toIntegral @_ @Int32 @Int64 (bix * bdx + tix)
          M.pokeElemOff gOut gid gid
  cSrc <- showJanusAbtGrid @LinuxX86_64 "janus_main" hostProg
  assertBool "generated C must invoke janus_abt_launch_grid" ("janus_abt_launch_grid" `isInfixOf` cSrc)
  assertBool "generated C must NOT invoke janus_abt_parallel_for" (not ("janus_abt_parallel_for" `isInfixOf` cSrc))
  assertBool "generated C must define static grid kernel" ("janus_local_abt_grid_" `isInfixOf` cSrc)
