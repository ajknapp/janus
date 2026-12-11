{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Janus.Examples.Raytrace
-- Description : Multi-bounce Monte Carlo SDF Cornell box raytracer in Janus.Tensor.
--
-- Port of the Dex @raytrace@ example. Implements sphere-traced signed distance
-- fields ('Wall', 'Block', 'Sphere') inside parallel 'forIx' pixel kernels,
-- using reverse-mode AD ('Janus.Tensor.AD.Reverse.gradRev') for exact surface
-- normals, 'Linear.V3' vector algebra + 'Common.Tensor.V3Ref', Next Event
-- Estimation (NEE) shadow rays, and diffuse\/mirror bounces.
module Janus.Examples.Raytrace
  ( RaytraceConfig (..),
    defaultRaytraceConfig,
    ObjectGeom (..),
    MaterialKind (..),
    SceneObj (..),
    Grid2D,
    sdObject,
    calcNormalAD,
    calcNormalStaged,
    cornellObjects,
    lightCenter,
    lightRadius,
    lightEmission,
    floorClampedInt64,
    raytracePacked,
    raytraceTensor,
    renderRaytrace,
    runWith,
    run,
  )
where

import Control.Monad (forM_, when)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGRGB)
import Janus.Examples.Common.Tensor (clampE, maxE)
import Janus.Tensor
import Janus.Tensor.AD (grad)
import Janus.Tensor.AD.Reverse (gradRev)
import qualified Linear.Metric as LM
import Linear.V3 (cross)
import Numeric (showFFloat)
import System.FilePath ((</>))

-- | 2D pixel grid index set @(H, W)@.
type Grid2D = IxProd (IxDyn "H") (IxDyn "W")

data RaytraceConfig = RaytraceConfig
  { rcWidth :: !Int,
    rcHeight :: !Int,
    rcSamples :: !Int,
    rcMaxBounces :: !Int,
    rcMaxMarchSteps :: !Int
  }
  deriving (Eq, Show)

defaultRaytraceConfig :: RaytraceConfig
defaultRaytraceConfig =
  RaytraceConfig
    { rcWidth = 250,
      rcHeight = 250,
      rcSamples = 12,
      rcMaxBounces = 4,
      rcMaxMarchSteps = 64
    }

data ObjectGeom
  = Wall !(V3 Double) !Double
  | Block !(V3 Double) !(V3 Double) !Double
  | Sphere !(V3 Double) !Double
  deriving (Eq, Show)

data MaterialKind = Matte | Mirror deriving (Eq, Show)

data SceneObj = SceneObj
  { soGeom :: !ObjectGeom,
    soMat :: !MaterialKind,
    soAlbedo :: !(Double, Double, Double)
  }
  deriving (Eq, Show)

validateConfig :: RaytraceConfig -> IO ()
validateConfig cfg = do
  when (rcWidth cfg <= 0 || rcHeight cfg <= 0) $
    ioError (userError ("raytrace: width and height must be positive, got " ++ show (rcWidth cfg) ++ "x" ++ show (rcHeight cfg)))
  when (rcSamples cfg <= 0) $
    ioError (userError ("raytrace: samples must be positive, got " ++ show (rcSamples cfg)))
  when (rcMaxBounces cfg <= 0) $
    ioError (userError ("raytrace: bounces must be positive, got " ++ show (rcMaxBounces cfg)))
  when (rcMaxMarchSteps cfg <= 0) $
    ioError (userError ("raytrace: max-steps must be positive, got " ++ show (rcMaxMarchSteps cfg)))

--------------------------------------------------------------------------------
-- Pure SDF Geometry & Reverse-Mode AD Surface Normals
--------------------------------------------------------------------------------

maxA, minA :: (Fractional a) => a -> a -> a
maxA a b = 0.5 * (a + b + abs (a - b))
minA a b = 0.5 * (a + b - abs (a - b))

-- | Polymorphic SDF for 'Wall', 'Block', and 'Sphere' (smooth @abs@-based
-- @min@/@max@ and @+ 1e-24@ in @sqrt@ keep reverse-mode AD NaN-free).
sdObject :: (Floating a) => ObjectGeom -> V3 a -> a
sdObject (Wall n d) p = LM.dot p (fmap realToFrac n) + realToFrac d
sdObject (Sphere c r) p =
  let d = p ^-^ fmap realToFrac c
   in sqrt (LM.dot d d + 1.0e-24) - realToFrac r
sdObject (Block c h angle) p =
  let V3 qx qy qz = p ^-^ fmap realToFrac c
      cA = realToFrac (cos angle)
      sA = realToFrac (sin angle)
      qRot = V3 (cA * qx + sA * qz) qy (-sA * qx + cA * qz)
      V3 dx dy dz = fmap abs qRot ^-^ fmap realToFrac h
      o = V3 (maxA dx 0.0) (maxA dy 0.0) (maxA dz 0.0)
   in sqrt (LM.dot o o + 1.0e-24) + minA (maxA dx (maxA dy dz)) 0.0

normalizeV3E :: V3 (Expr Double) -> V3 (Expr Double)
normalizeV3E v = (1.0 / sqrt (LM.dot v v + 1.0e-24)) *^ v

-- | Exact unit surface normal via reverse-mode AD ('gradRev').
calcNormalAD :: ObjectGeom -> V3 (Expr Double) -> V3 (Expr Double)
calcNormalAD obj = normalizeV3E . gradRev (sdObject obj)

-- | Staged reverse-mode AD unit normal via 'grad' on a 3-vector 'VectorTab'.
calcNormalStaged :: ObjectGeom -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
calcNormalStaged obj pTab =
  let g = grad (sdObject obj . tabToV3) pTab
      invL = 1.0 / sqrt (quadrance g + 1.0e-24)
   in fmap (* invL) g

cornellObjects :: [SceneObj]
cornellObjects =
  [ SceneObj (Wall (V3 0.0 0.0 1.0) 2.0) Matte (0.76, 0.76, 0.76),
    SceneObj (Wall (V3 1.0 0.0 0.0) 2.0) Matte (0.85, 0.12, 0.12),
    SceneObj (Wall (V3 (-1.0) 0.0 0.0) 2.0) Matte (0.12, 0.28, 0.88),
    SceneObj (Wall (V3 0.0 1.0 0.0) 2.0) Matte (0.76, 0.76, 0.76),
    SceneObj (Wall (V3 0.0 (-1.0) 0.0) 2.0) Matte (0.76, 0.76, 0.76),
    SceneObj (Block (V3 (-0.70) (-0.80) (-0.45)) (V3 0.55 1.20 0.55) 0.40) Matte (0.84, 0.80, 0.72),
    SceneObj (Sphere (V3 0.75 (-1.25) 0.45) 0.75) Mirror (0.90, 0.92, 0.95)
  ]

lightCenter :: V3 Double
lightCenter = V3 0.0 1.9 0.0

lightRadius :: Double
lightRadius = 0.55

lightEmission :: (Double, Double, Double)
lightEmission = (18.0, 17.0, 15.0)

lightObjId :: Int64
lightObjId = fromIntegral (length cornellObjects)

-- | Clamped integer floor @[0, maxIdx]@ using native 'floorT' and 'castT'.
floorClampedInt64 :: Int -> Expr Double -> Expr Int64
floorClampedInt64 maxIdx x = castT (floorT (clampE 0.0 (lit (fromIntegral maxIdx)) x))

--------------------------------------------------------------------------------
-- Parallel Per-Pixel Monte Carlo Path Tracer
--------------------------------------------------------------------------------

-- | Parallel 2D path tracer packing RGB channels into 20-bit lanes of @Int64@
-- (because 'runTensorSTScalar' returns a single scalar).
raytracePacked ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab Grid2D (Expr Int64)
raytracePacked seedE hF wF samplesF maxStepsE = forIx $ \p@(IxPair (IxOrd row) (IxOrd col)) ->
  let pixKey = randSplitKey seedE (castT (ixOrd p) + 1)
      (leR, leG, leB) = lightEmission
      lightEmit = V3 (lit leR) (lit leG) (lit leB)
      lightC = fmap lit lightCenter
      rL = lit lightRadius
      twoRL2 = lit (2.0 * lightRadius * lightRadius)
      indexedObjs = zip [0 :: Int64 ..] cornellObjects
   in runTensorSTScalar @Int64 $ do
        accRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
        roRef <- newPackMut (V3 (0 :: Expr Double) 0 10)
        rdRef <- newPackMut (V3 (0 :: Expr Double) 0 (-1))
        tpRef <- newPackMut (V3 (1 :: Expr Double) 1 1)
        alive <- newTRef trueT
        lastSpec <- newTRef trueT

        -- Sphere-marching & hit-point refs
        marchT <- newTRef (0.0 :: Expr Double)
        marchStep <- newTRef (0 :: Expr Int64)
        marchActive <- newTRef trueT
        hitId <- newTRef (-1 :: Expr Int64)
        minDRef <- newTRef (1.0e9 :: Expr Double)
        candDRef <- newTRef (0.0 :: Expr Double)
        mObjIdRef <- newTRef (-1 :: Expr Int64)
        mPosRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
        hitPosRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
        normRef <- newPackMut (V3 (0 :: Expr Double) 1 0)
        albRef <- newPackMut (V3 (0.5 :: Expr Double) 0.5 0.5)
        shORef <- newPackMut (V3 (0 :: Expr Double) 0 0)
        isMirRef <- newTRef falseT

        -- NEE / bounce scratch refs (prevents scalar AST duplication)
        u1Ref <- newTRef (0.0 :: Expr Double)
        u2Ref <- newTRef (0.0 :: Expr Double)
        s1Ref <- newTRef (0.0 :: Expr Double)
        s2Ref <- newTRef (1.0 :: Expr Double)
        nlRef <- newPackMut (V3 (0 :: Expr Double) (-1) 0)
        v1Ref <- newPackMut (V3 (0 :: Expr Double) 0 0)
        v2Ref <- newPackMut (V3 (0 :: Expr Double) 0 0)
        wiRef <- newPackMut (V3 (0 :: Expr Double) 1 0)
        cosSurfRef <- newTRef (0.0 :: Expr Double)
        cosLightRef <- newTRef (0.0 :: Expr Double)
        shT <- newTRef (0.0 :: Expr Double)
        shStep <- newTRef (0 :: Expr Int64)
        shActive <- newTRef trueT
        shOccluded <- newTRef falseT

        let evalMinOccluders pos = do
              writePackMut mPosRef pos
              writeTRef minDRef 1.0e9
              writeTRef mObjIdRef (-1)
              let curP = peekPackMut mPosRef
              forM_ indexedObjs $ \(i, obj) -> do
                writeTRef candDRef (sdObject (soGeom obj) curP)
                whenST (peekTRef candDRef .< peekTRef minDRef) $ do
                  writeTRef minDRef (peekTRef candDRef)
                  writeTRef mObjIdRef (lit i)

            normalizeInto ref v = do
              writePackMut ref v
              let cur = peekPackMut ref
              writeTRef s1Ref (1.0 / sqrt (LM.dot cur cur + 1.0e-24))
              writePackMut ref (peekTRef s1Ref *^ cur)

        forST_ @(IxDyn "Samples") $ \sIx -> do
          let sKey = randSplitKey pixKey (castT (ixOrd sIx) + 1)
          writeTRef u1Ref (-0.3 + ((castT col + randUniform01 sKey 0) / wF) * 0.6)
          writeTRef u2Ref (0.3 - ((castT row + randUniform01 sKey 1) / hF) * 0.6)
          writePackMut roRef (V3 0.0 0.0 10.0)
          normalizeInto rdRef (V3 (peekTRef u1Ref) (peekTRef u2Ref) (-1.0))
          writePackMut tpRef (V3 1.0 1.0 1.0)
          writeTRef alive trueT
          writeTRef lastSpec trueT

          forST_ @(IxDyn "Bounces") $ \bIx -> do
            isAlive <- readTRef alive
            whenST isAlive $ do
              rO <- readPackMut roRef
              rD <- readPackMut rdRef

              -- Sphere march primary/bounce ray
              writeTRef marchT 0.0
              writeTRef marchStep 0
              writeTRef marchActive trueT
              writeTRef hitId (-1)
              whileSTM (pure (peekTRef marchActive .&& peekTRef marchStep .< maxStepsE)) $ do
                let tCur = peekTRef marchT
                evalMinOccluders (rO ^+^ tCur *^ rD)
                writeTRef candDRef (sdObject (Sphere lightCenter lightRadius) (peekPackMut mPosRef))
                whenST (peekTRef candDRef .< peekTRef minDRef) $ do
                  writeTRef minDRef (peekTRef candDRef)
                  writeTRef mObjIdRef (lit lightObjId)
                let mD = peekTRef minDRef
                whenST (mD .< 1.0e-3) $ do
                  writeTRef hitId (peekTRef mObjIdRef)
                  writeTRef marchActive falseT
                whenST (mD .>= 1.0e-3 .&& tCur .> 40.0) $ do
                  writeTRef hitId (-1)
                  writeTRef marchActive falseT
                whenST (mD .>= 1.0e-3 .&& tCur .<= 40.0) $ do
                  writeTRef marchT (tCur + mD)
                  modifyTRef marchStep (+ 1)

              hId <- readTRef hitId
              tHit <- readTRef marchT
              curTp <- readPackMut tpRef
              wasSpec <- readTRef lastSpec

              whenST (hId .< 0) (writeTRef alive falseT)
              whenST (hId .== lit lightObjId) $ do
                whenST wasSpec (modifyPackMut accRef (^+^ (curTp * lightEmit)))
                writeTRef alive falseT

              whenST (hId .>= 0 .&& hId .< lit lightObjId) $ do
                writePackMut hitPosRef (rO ^+^ tHit *^ rD)
                let hPos = peekPackMut hitPosRef
                forM_ indexedObjs $ \(i, obj) ->
                  whenST (hId .== lit i) $ do
                    let (ar, ag, ab) = soAlbedo obj
                    writePackMut normRef (gradRev (sdObject (soGeom obj)) hPos)
                    writePackMut albRef (V3 (lit ar) (lit ag) (lit ab))
                    writeTRef isMirRef (case soMat obj of Mirror -> trueT; Matte -> falseT)

                normalizeInto normRef (peekPackMut normRef)
                whenST (LM.dot (peekPackMut normRef) rD .> 0.0) $
                  writePackMut normRef (negate (peekPackMut normRef))

                let nVec = peekPackMut normRef
                    alb = peekPackMut albRef
                    bKey = randSplitKey sKey (castT (ixOrd bIx) + 17)
                writePackMut shORef (hPos ^+^ (3.0e-3 *^ nVec))
                let shO = peekPackMut shORef

                -- Mirror specular reflection
                whenST (peekTRef isMirRef) $ do
                  writeTRef s1Ref (LM.dot rD nVec)
                  writePackMut roRef shO
                  normalizeInto rdRef (rD ^-^ ((2.0 * peekTRef s1Ref) *^ nVec))
                  writePackMut tpRef (curTp * alb)
                  writeTRef lastSpec trueT

                -- Diffuse NEE direct lighting + cosine-weighted hemisphere bounce
                whenST (bnot (peekTRef isMirRef)) $ do
                  writeTRef u1Ref (randUniform01 bKey 0)
                  writeTRef u2Ref (2.0 * lit pi * randUniform01 bKey 1)
                  let cosTL = peekTRef u1Ref
                      phiL = peekTRef u2Ref
                  writeTRef s1Ref (sqrt (maxE 0.0 (1.0 - cosTL * cosTL)))
                  let sinTL = peekTRef s1Ref
                  writePackMut nlRef (V3 (sinTL * cos phiL) (-cosTL) (sinTL * sin phiL))
                  writePackMut v1Ref ((lightC ^+^ rL *^ peekPackMut nlRef) ^-^ shO)
                  let toL = peekPackMut v1Ref
                  writeTRef s1Ref (LM.dot toL toL)
                  writeTRef s2Ref (sqrt (peekTRef s1Ref + 1.0e-24))
                  let dL = peekTRef s2Ref
                  writePackMut wiRef ((1.0 / dL) *^ toL)
                  let wi = peekPackMut wiRef
                  writeTRef cosSurfRef (LM.dot nVec wi)
                  writeTRef cosLightRef (negate (LM.dot (peekPackMut nlRef) wi))

                  whenST (peekTRef cosSurfRef .> 0.0 .&& peekTRef cosLightRef .> 0.0) $ do
                    writeTRef shT 0.0
                    writeTRef shStep 0
                    writeTRef shActive trueT
                    writeTRef shOccluded falseT
                    whileSTM (pure (peekTRef shActive .&& peekTRef shStep .< maxStepsE)) $ do
                      let stCur = peekTRef shT
                      evalMinOccluders (shO ^+^ stCur *^ wi)
                      let minOcc = peekTRef minDRef
                      whenST (stCur .>= dL - 0.03) (writeTRef shActive falseT)
                      whenST (stCur .< dL - 0.03 .&& minOcc .< 1.0e-3) $ do
                        writeTRef shOccluded trueT
                        writeTRef shActive falseT
                      whenST (stCur .< dL - 0.03 .&& minOcc .>= 1.0e-3) $ do
                        writeTRef shT (stCur + minOcc)
                        modifyTRef shStep (+ 1)
                    occ <- readTRef shOccluded
                    whenST (bnot occ) $ do
                      let geomW = twoRL2 * peekTRef cosSurfRef * peekTRef cosLightRef / maxE 0.25 (peekTRef s1Ref)
                      modifyPackMut accRef (^+^ (geomW *^ (curTp * alb * lightEmit)))

                  -- Cosine-weighted diffuse bounce in orthonormal tangent basis
                  writeTRef u1Ref (randUniform01 bKey 2)
                  writeTRef u2Ref (2.0 * lit pi * randUniform01 bKey 3)
                  let u1 = peekTRef u1Ref
                      phiH = peekTRef u2Ref
                      rH = sqrt u1
                      V3 nx _ _ = nVec
                      isSmallX = abs nx .< 0.9
                      upVec = V3 (select isSmallX 1.0 0.0) (select isSmallX 0.0 1.0) 0.0
                  writeTRef s2Ref (sqrt (maxE 0.0 (1.0 - u1)))
                  writePackMut v2Ref (V3 (rH * cos phiH) (rH * sin phiH) (peekTRef s2Ref))
                  normalizeInto v1Ref (cross upVec nVec)
                  let tVec = peekPackMut v1Ref
                  writePackMut wiRef (cross nVec tVec)
                  let bVec = peekPackMut wiRef
                      V3 lx ly lz = peekPackMut v2Ref
                  writePackMut roRef shO
                  normalizeInto rdRef (lx *^ tVec ^+^ ly *^ bVec ^+^ lz *^ nVec)
                  writePackMut tpRef (curTp * alb)
                  writeTRef lastSpec falseT

        V3 finR finG finB <- readPackMut accRef
        let tone20 c =
              let s = (c / samplesF) * 1.1
               in floorClampedInt64 1048575 ((clampE 0.0 1.0 (s / (1.0 + s)) ** (1.0 / 2.2)) * 1048575.0)
        pure ((tone20 finR * 1048576 + tone20 finG) * 1048576 + tone20 finB)

-- | Parallel per-sample Monte Carlo ray tracer executing all
-- @H x W x Samples@ ray paths concurrently via 'parForST_' in full @Double@
-- precision (smoothing straggler load imbalance across threads and eliminating
-- 20-bit RGB quantization), followed by deterministic 'sumIx' sample averaging.
raytraceSamples ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab (IxProd (IxProd Grid2D (IxDyn "Samples")) (IxFin 3)) (Expr Double)
raytraceSamples seedE hF wF maxStepsE = runTensorST $ do
  outTab <- newMTab (forIx @(IxProd (IxProd Grid2D (IxDyn "Samples")) (IxFin 3)) (const (0.0 :: Expr Double)))
  let (leR, leG, leB) = lightEmission
      lightEmit = V3 (lit leR) (lit leG) (lit leB)
      lightC = fmap lit lightCenter
      rL = lit lightRadius
      twoRL2 = lit (2.0 * lightRadius * lightRadius)
      indexedObjs = zip [0 :: Int64 ..] cornellObjects
  parForST_ @(IxProd Grid2D (IxDyn "Samples")) $ \ps@(IxPair p@(IxPair (IxOrd row) (IxOrd col)) sIx) -> do
    let pixKey = randSplitKey seedE (castT (ixOrd p) + 1)
        sKey = randSplitKey pixKey (castT (ixOrd sIx) + 1)
    accRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
    roRef <- newPackMut (V3 (0 :: Expr Double) 0 10)
    rdRef <- newPackMut (V3 (0 :: Expr Double) 0 (-1))
    tpRef <- newPackMut (V3 (1 :: Expr Double) 1 1)
    alive <- newTRef trueT
    lastSpec <- newTRef trueT

    marchT <- newTRef (0.0 :: Expr Double)
    marchStep <- newTRef (0 :: Expr Int64)
    marchActive <- newTRef trueT
    hitId <- newTRef (-1 :: Expr Int64)
    minDRef <- newTRef (1.0e9 :: Expr Double)
    candDRef <- newTRef (0.0 :: Expr Double)
    mObjIdRef <- newTRef (-1 :: Expr Int64)
    mPosRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
    hitPosRef <- newPackMut (V3 (0 :: Expr Double) 0 0)
    normRef <- newPackMut (V3 (0 :: Expr Double) 1 0)
    albRef <- newPackMut (V3 (0.5 :: Expr Double) 0.5 0.5)
    shORef <- newPackMut (V3 (0 :: Expr Double) 0 0)
    isMirRef <- newTRef falseT

    u1Ref <- newTRef (0.0 :: Expr Double)
    u2Ref <- newTRef (0.0 :: Expr Double)
    s1Ref <- newTRef (0.0 :: Expr Double)
    s2Ref <- newTRef (1.0 :: Expr Double)
    nlRef <- newPackMut (V3 (0 :: Expr Double) (-1) 0)
    v1Ref <- newPackMut (V3 (0 :: Expr Double) 0 0)
    v2Ref <- newPackMut (V3 (0 :: Expr Double) 0 0)
    wiRef <- newPackMut (V3 (0 :: Expr Double) 1 0)
    cosSurfRef <- newTRef (0.0 :: Expr Double)
    cosLightRef <- newTRef (0.0 :: Expr Double)
    shT <- newTRef (0.0 :: Expr Double)
    shStep <- newTRef (0 :: Expr Int64)
    shActive <- newTRef trueT
    shOccluded <- newTRef falseT

    let evalMinOccluders pos = do
          writePackMut mPosRef pos
          writeTRef minDRef 1.0e9
          writeTRef mObjIdRef (-1)
          let curP = peekPackMut mPosRef
          forM_ indexedObjs $ \(i, obj) -> do
            writeTRef candDRef (sdObject (soGeom obj) curP)
            whenST (peekTRef candDRef .< peekTRef minDRef) $ do
              writeTRef minDRef (peekTRef candDRef)
              writeTRef mObjIdRef (lit i)

        normalizeInto ref v = do
          writePackMut ref v
          let cur = peekPackMut ref
          writeTRef s1Ref (1.0 / sqrt (LM.dot cur cur + 1.0e-24))
          writePackMut ref (peekTRef s1Ref *^ cur)

    writeTRef u1Ref (-0.3 + ((castT col + randUniform01 sKey 0) / wF) * 0.6)
    writeTRef u2Ref (0.3 - ((castT row + randUniform01 sKey 1) / hF) * 0.6)
    writePackMut roRef (V3 0.0 0.0 10.0)
    normalizeInto rdRef (V3 (peekTRef u1Ref) (peekTRef u2Ref) (-1.0))

    forST_ @(IxDyn "Bounces") $ \bIx -> do
      isAlive <- readTRef alive
      whenST isAlive $ do
        rO <- readPackMut roRef
        rD <- readPackMut rdRef

        writeTRef marchT 0.0
        writeTRef marchStep 0
        writeTRef marchActive trueT
        writeTRef hitId (-1)
        whileSTM (pure (peekTRef marchActive .&& peekTRef marchStep .< maxStepsE)) $ do
          let tCur = peekTRef marchT
          evalMinOccluders (rO ^+^ tCur *^ rD)
          writeTRef candDRef (sdObject (Sphere lightCenter lightRadius) (peekPackMut mPosRef))
          whenST (peekTRef candDRef .< peekTRef minDRef) $ do
            writeTRef minDRef (peekTRef candDRef)
            writeTRef mObjIdRef (lit lightObjId)
          let mD = peekTRef minDRef
          whenST (mD .< 1.0e-3) $ do
            writeTRef hitId (peekTRef mObjIdRef)
            writeTRef marchActive falseT
          whenST (mD .>= 1.0e-3 .&& tCur .> 40.0) $ do
            writeTRef hitId (-1)
            writeTRef marchActive falseT
          whenST (mD .>= 1.0e-3 .&& tCur .<= 40.0) $ do
            writeTRef marchT (tCur + mD)
            modifyTRef marchStep (+ 1)

        hId <- readTRef hitId
        tHit <- readTRef marchT
        curTp <- readPackMut tpRef
        wasSpec <- readTRef lastSpec

        whenST (hId .< 0) (writeTRef alive falseT)
        whenST (hId .== lit lightObjId) $ do
          whenST wasSpec (modifyPackMut accRef (^+^ (curTp * lightEmit)))
          writeTRef alive falseT

        whenST (hId .>= 0 .&& hId .< lit lightObjId) $ do
          writePackMut hitPosRef (rO ^+^ tHit *^ rD)
          let hPos = peekPackMut hitPosRef
          forM_ indexedObjs $ \(i, obj) ->
            whenST (hId .== lit i) $ do
              let (ar, ag, ab) = soAlbedo obj
              writePackMut normRef (gradRev (sdObject (soGeom obj)) hPos)
              writePackMut albRef (V3 (lit ar) (lit ag) (lit ab))
              writeTRef isMirRef (case soMat obj of Mirror -> trueT; Matte -> falseT)

          normalizeInto normRef (peekPackMut normRef)
          whenST (LM.dot (peekPackMut normRef) rD .> 0.0) $
            writePackMut normRef (negate (peekPackMut normRef))

          let nVec = peekPackMut normRef
              alb = peekPackMut albRef
              bKey = randSplitKey sKey (castT (ixOrd bIx) + 17)
          writePackMut shORef (hPos ^+^ (3.0e-3 *^ nVec))
          let shO = peekPackMut shORef

          whenST (peekTRef isMirRef) $ do
            writeTRef s1Ref (LM.dot rD nVec)
            writePackMut roRef shO
            normalizeInto rdRef (rD ^-^ ((2.0 * peekTRef s1Ref) *^ nVec))
            writePackMut tpRef (curTp * alb)
            writeTRef lastSpec trueT

          whenST (bnot (peekTRef isMirRef)) $ do
            writeTRef u1Ref (randUniform01 bKey 0)
            writeTRef u2Ref (2.0 * lit pi * randUniform01 bKey 1)
            let cosTL = peekTRef u1Ref
                phiL = peekTRef u2Ref
            writeTRef s1Ref (sqrt (maxE 0.0 (1.0 - cosTL * cosTL)))
            let sinTL = peekTRef s1Ref
            writePackMut nlRef (V3 (sinTL * cos phiL) (-cosTL) (sinTL * sin phiL))
            writePackMut v1Ref ((lightC ^+^ rL *^ peekPackMut nlRef) ^-^ shO)
            let toL = peekPackMut v1Ref
            writeTRef s1Ref (LM.dot toL toL)
            writeTRef s2Ref (sqrt (peekTRef s1Ref + 1.0e-24))
            let dL = peekTRef s2Ref
            writePackMut wiRef ((1.0 / dL) *^ toL)
            let wi = peekPackMut wiRef
            writeTRef cosSurfRef (LM.dot nVec wi)
            writeTRef cosLightRef (negate (LM.dot (peekPackMut nlRef) wi))

            whenST (peekTRef cosSurfRef .> 0.0 .&& peekTRef cosLightRef .> 0.0) $ do
              writeTRef shT 0.0
              writeTRef shStep 0
              writeTRef shActive trueT
              writeTRef shOccluded falseT
              whileSTM (pure (peekTRef shActive .&& peekTRef shStep .< maxStepsE)) $ do
                let stCur = peekTRef shT
                evalMinOccluders (shO ^+^ stCur *^ wi)
                let minOcc = peekTRef minDRef
                whenST (stCur .>= dL - 0.03) (writeTRef shActive falseT)
                whenST (stCur .< dL - 0.03 .&& minOcc .< 1.0e-3) $ do
                  writeTRef shOccluded trueT
                  writeTRef shActive falseT
                whenST (stCur .< dL - 0.03 .&& minOcc .>= 1.0e-3) $ do
                  writeTRef shT (stCur + minOcc)
                  modifyTRef shStep (+ 1)
              occ <- readTRef shOccluded
              whenST (bnot occ) $ do
                let geomW = twoRL2 * peekTRef cosSurfRef * peekTRef cosLightRef / maxE 0.25 (peekTRef s1Ref)
                modifyPackMut accRef (^+^ (geomW *^ (curTp * alb * lightEmit)))

            writeTRef u1Ref (randUniform01 bKey 2)
            writeTRef u2Ref (2.0 * lit pi * randUniform01 bKey 3)
            let u1 = peekTRef u1Ref
                phiH = peekTRef u2Ref
                rH = sqrt u1
                V3 nx _ _ = nVec
                isSmallX = abs nx .< 0.9
                upVec = V3 (select isSmallX 1.0 0.0) (select isSmallX 0.0 1.0) 0.0
            writeTRef s2Ref (sqrt (maxE 0.0 (1.0 - u1)))
            writePackMut v2Ref (V3 (rH * cos phiH) (rH * sin phiH) (peekTRef s2Ref))
            normalizeInto v1Ref (cross upVec nVec)
            let tVec = peekPackMut v1Ref
            writePackMut wiRef (cross nVec tVec)
            let bVec = peekPackMut wiRef
                V3 lx ly lz = peekPackMut v2Ref
            writePackMut roRef shO
            normalizeInto rdRef (lx *^ tVec ^+^ ly *^ bVec ^+^ lz *^ nVec)
            writePackMut tpRef (curTp * alb)
            writeTRef lastSpec falseT

    V3 finR finG finB <- readPackMut accRef
    writeMTab outTab (IxPair ps (IxConst 0)) finR
    writeMTab outTab (IxPair ps (IxConst 1)) finG
    writeMTab outTab (IxPair ps (IxConst 2)) finB
  freezeMTab outTab

-- | Parallel @[H, W, 3]@ tone-mapped RGB image reduced deterministically over
-- all @H x W x Samples@ parallel rays.
raytraceTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab (IxProd Grid2D (IxFin 3)) (Expr Double)
raytraceTensor seedE hF wF samplesF maxStepsE =
  let samplesRgb = raytraceSamples seedE hF wF maxStepsE
   in forIx @(IxProd Grid2D (IxFin 3)) $ \(IxPair gridIx ch) ->
        let c = sumIx @(IxDyn "Samples") (\sIx -> samplesRgb ! IxPair (IxPair gridIx sIx) ch)
            s = (c / samplesF) * 1.1
         in clampE 0.0 1.0 (s / (1.0 + s)) ** (1.0 / 2.2)

-- | Fused image render + parallel luminance summary @[pixels..., meanLuma, maxLuma]@.
raytraceWithStats ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab (IxSum (IxProd Grid2D (IxFin 3)) (IxFin 2)) (Expr Double)
raytraceWithStats seedE hF wF samplesF maxStepsE =
  let pix = raytraceTensor seedE hF wF samplesF maxStepsE
      lumas =
        forIx @Grid2D $ \p ->
          0.2126 * (pix ! IxPair p (IxConst 0))
            + 0.7152 * (pix ! IxPair p (IxConst 1))
            + 0.0722 * (pix ! IxPair p (IxConst 2))
      nPixF = maxE 1.0 (hF * wF)
      meanLuma = sumIx @Grid2D (lumas !) / nPixF
      maxLuma = maxIx @Grid2D (lumas !)
   in concatTab pix (tabFromList @(IxFin 2) [meanLuma, maxLuma])

renderRaytrace :: CommonOpts -> RaytraceConfig -> IO (VS.Vector Double)
renderRaytrace opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      dEnv =
        bindDim "H" (rcHeight cfg)
          . bindDim "W" (rcWidth cfg)
          . bindDim "Samples" (rcSamples cfg)
          . bindDim "Bounces" (rcMaxBounces cfg)
          $ emptyDimEnv
  runTensorWith opts bCfg dEnv raytraceTensor seed (fromIntegral (rcHeight cfg)) (fromIntegral (rcWidth cfg)) (fromIntegral (rcSamples cfg)) (fromIntegral (rcMaxMarchSteps cfg))

fmtFixed :: Int -> Double -> String
fmtFixed n x = showFFloat (Just n) (if x == 0.0 then 0.0 else x) ""

runWith :: CommonOpts -> RaytraceConfig -> IO ()
runWith opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      w = rcWidth cfg
      h = rcHeight cfg
      nPix = w * h
      dEnv =
        bindDim "H" h
          . bindDim "W" w
          . bindDim "Samples" (rcSamples cfg)
          . bindDim "Bounces" (rcMaxBounces cfg)
          $ emptyDimEnv
  outBuf <- runTensorWith opts bCfg dEnv raytraceWithStats seed (fromIntegral h) (fromIntegral w) (fromIntegral (rcSamples cfg)) (fromIntegral (rcMaxMarchSteps cfg))
  let pixels = VS.slice 0 (3 * nPix) outBuf
      meanLuma = outBuf VS.! (3 * nPix)
      maxLuma = outBuf VS.! (3 * nPix + 1)
  outDir <- ensureOutputDir opts
  writePNGRGB (outDir </> "raytrace.png") w h pixels
  -- IMPORTANT (T3.Flags): Never print optOutputDir, outPath, or optCacheDir to stdout.
  putStrLn "=== Janus Monte Carlo SDF Raytracer (Cornell Box) ==="
  putStrLn ("resolution: " ++ show w ++ "x" ++ show h)
  putStrLn ("samples: " ++ show (rcSamples cfg))
  putStrLn ("bounces: " ++ show (rcMaxBounces cfg))
  putStrLn ("mean_luma: " ++ fmtFixed 6 meanLuma)
  putStrLn ("max_luma: " ++ fmtFixed 6 maxLuma)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultRaytraceConfig
