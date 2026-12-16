{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Janus.Examples.Raytrace
-- Description : Multi-bounce Monte Carlo SDF Cornell box raytracer in purely functional Janus.Tensor.
--
-- Port of the Dex @raytrace@ example. Implements sphere-traced signed distance
-- fields ('Wall', 'Block', 'Sphere') inside parallel 'forIx' ray kernels using
-- HKD 'JanusStruct' loop states ('whileScalar' / 'foldScalarIx'), reverse-mode
-- AD ('Janus.Tensor.AD.Reverse.gradRev') for exact surface normals, Next Event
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

import Control.Monad (when)
import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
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
-- HKD By-Value Structs for Purely Functional Ray Tracing
--------------------------------------------------------------------------------

data RayRGB f = RayRGB
  { rgbR :: !(f Double),
    rgbG :: !(f Double),
    rgbB :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (RayRGB Identity)

deriving stock instance Show (RayRGB Identity)

instance JanusStruct RayRGB

instance Semigroup (RayRGB Expr) where
  RayRGB r1 g1 b1 <> RayRGB r2 g2 b2 = RayRGB (r1 + r2) (g1 + g2) (b1 + b2)

instance Monoid (RayRGB Expr) where
  mempty = RayRGB 0.0 0.0 0.0

data MarchHit f = MarchHit
  { mhT :: !(f Double),
    mhObjId :: !(f Int64)
  }
  deriving stock (Generic)

deriving stock instance Eq (MarchHit Identity)

deriving stock instance Show (MarchHit Identity)

instance JanusStruct MarchHit

data MarchState f = MarchState
  { msT :: !(f Double),
    msStep :: !(f Int64),
    msActive :: !(f Bool),
    msHitId :: !(f Int64)
  }
  deriving stock (Generic)

deriving stock instance Eq (MarchState Identity)

deriving stock instance Show (MarchState Identity)

instance JanusStruct MarchState

data ShadowState f = ShadowState
  { ssT :: !(f Double),
    ssStep :: !(f Int64),
    ssActive :: !(f Bool),
    ssOcc :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance Eq (ShadowState Identity)

deriving stock instance Show (ShadowState Identity)

instance JanusStruct ShadowState

data SurfHit f = SurfHit
  { shNx :: !(f Double),
    shNy :: !(f Double),
    shNz :: !(f Double),
    shAlbR :: !(f Double),
    shAlbG :: !(f Double),
    shAlbB :: !(f Double),
    shIsMir :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance Eq (SurfHit Identity)

deriving stock instance Show (SurfHit Identity)

instance JanusStruct SurfHit

data RayState f = RayState
  { rsAccR :: !(f Double),
    rsAccG :: !(f Double),
    rsAccB :: !(f Double),
    rsRoX :: !(f Double),
    rsRoY :: !(f Double),
    rsRoZ :: !(f Double),
    rsRdX :: !(f Double),
    rsRdY :: !(f Double),
    rsRdZ :: !(f Double),
    rsTpR :: !(f Double),
    rsTpG :: !(f Double),
    rsTpB :: !(f Double),
    rsAlive :: !(f Bool),
    rsLastSpec :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance Eq (RayState Identity)

deriving stock instance Show (RayState Identity)

instance JanusStruct RayState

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

-- | Staged reverse-mode AD unit normal differentiating 'sdObject' directly
-- over @V3 (Expr Double)@ via 'grad'.
calcNormalStaged :: ObjectGeom -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
calcNormalStaged obj pTab =
  v3ToTab (normalizeV3E (grad (sdObject obj) (tabToV3 pTab)))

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

indexedCornellObjects :: [(Int64, SceneObj)]
indexedCornellObjects = zip [0 :: Int64 ..] cornellObjects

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
-- Purely Functional Sphere Marching & Multi-Bounce Monte Carlo Path Tracer
--------------------------------------------------------------------------------

letV3 :: (TensorScalar a) => V3 (Expr Double) -> (V3 (Expr Double) -> Expr a) -> Expr a
letV3 (V3 x y z) k = letExpr x (\x' -> letExpr y (\y' -> letExpr z (\z' -> k (V3 x' y' z'))))

letNormV3 :: (TensorScalar a) => V3 (Expr Double) -> (V3 (Expr Double) -> Expr a) -> Expr a
letNormV3 v k =
  letV3 v $ \v' ->
    letExpr (1.0 / sqrt (LM.dot v' v' + 1.0e-24)) $ \invL ->
      letV3 (invL *^ v') k

-- | Fast non-AD SDF for sphere marching ('marchPrimary' / 'marchShadow'):
-- avoids @0.0 * x@ IEEE multiplies on axis-aligned walls and uses hardware
-- @minE@/@maxE@ instead of @abs@-based @minA@/@maxA@ while keeping 'sdObject'
-- for exact reverse-mode AD surface normals in 'evalSurfaceHit'.
sdObjectFast :: ObjectGeom -> V3 (Expr Double) -> Expr Double
sdObjectFast (Wall (V3 nx ny nz) d) (V3 px py pz) =
  let term c coord
        | c == 0.0 = Nothing
        | c == 1.0 = Just coord
        | c == -1.0 = Just (negate coord)
        | otherwise = Just (lit c * coord)
      parts = [t | Just t <- [term nx px, term ny py, term nz pz]]
   in case parts of
        [] -> lit d
        (t0 : ts) -> foldl (+) t0 ts + lit d
sdObjectFast (Sphere c r) p =
  let d = p ^-^ fmap lit c
   in sqrt (LM.dot d d + 1.0e-24) - lit r
sdObjectFast (Block c h angle) p =
  let V3 qx qy qz = p ^-^ fmap lit c
      cA = lit (cos angle)
      sA = lit (sin angle)
      qRot = V3 (cA * qx + sA * qz) qy (-sA * qx + cA * qz)
      V3 dx dy dz = fmap abs qRot ^-^ fmap lit h
      o = V3 (maxT dx 0.0) (maxT dy 0.0) (maxT dz 0.0)
   in sqrt (LM.dot o o + 1.0e-24) + minT (maxT dx (maxT dy dz)) 0.0

-- | Nearest occluder distance and object ID via pure functional sharing.
withMinOccluders ::
  (TensorScalar a) =>
  V3 (Expr Double) ->
  (Expr Double -> Expr Int64 -> Expr a) ->
  Expr a
withMinOccluders pos k = go indexedCornellObjects (1.0e9 :: Expr Double) (-1 :: Expr Int64)
  where
    go [] minD minId = k minD minId
    go ((i, obj) : rest) minD minId =
      letExpr (sdObjectFast (soGeom obj) pos) $ \d ->
        let better = d .< minD
         in letExpr (select better d minD) $ \minD' ->
              letExpr (select better (lit i) minId) $ \minId' ->
                go rest minD' minId'

-- | Short-circuiting reverse-mode AD surface normal and material lookup.
evalSurfaceHit :: Expr Int64 -> V3 (Expr Double) -> Expr (CStruct SurfHit)
evalSurfaceHit hId hPos = go indexedCornellObjects
  where
    go [] = packStructE (SurfHit 0.0 1.0 0.0 0.5 0.5 0.5 falseT)
    go [(_, obj)] = mkSurf obj
    go ((i, obj) : rest) = ifT (hId .== lit i) (mkSurf obj) (go rest)
    mkSurf obj =
      let V3 nx ny nz = gradRev (sdObject (soGeom obj)) hPos
          (ar, ag, ab) = soAlbedo obj
          isMir = case soMat obj of Mirror -> trueT; Matte -> falseT
       in packStructE (SurfHit nx ny nz (lit ar) (lit ag) (lit ab) isMir)

-- | Purely functional primary/bounce ray sphere marcher via 'whileScalar'.
marchPrimary :: V3 (Expr Double) -> V3 (Expr Double) -> Expr Int64 -> Expr (CStruct MarchHit)
marchPrimary ro rd maxStepsE =
  whileScalar @(CStruct MarchHit)
    (packStructE (MarchState 0.0 0 trueT (-1)))
    (\stE -> let st = unpackStructE stE in msActive st .&& msStep st .< maxStepsE)
    ( \stE ->
        let st = unpackStructE stE
            tCur = msT st
            stp = msStep st
         in letV3 (ro ^+^ tCur *^ rd) $ \pos ->
              withMinOccluders pos $ \occD occId ->
                letExpr (sdObjectFast (Sphere lightCenter lightRadius) pos) $ \lightD ->
                  let hitL = lightD .< occD
                   in letExpr (select hitL lightD occD) $ \mD ->
                        letExpr (select hitL (lit lightObjId) occId) $ \mId ->
                          let hitNow = mD .< 1.0e-3
                              escaped = bnot hitNow .&& tCur .> 40.0
                              done = hitNow .|| escaped
                           in packStructE
                                ( MarchState
                                    (select done tCur (tCur + mD))
                                    (select done stp (stp + 1))
                                    (select done falseT (msActive st))
                                    (select hitNow mId (select escaped (-1) (msHitId st)))
                                )
    )
    (\stE -> let st = unpackStructE stE in packStructE (MarchHit (msT st) (msHitId st)))

-- | Purely functional NEE shadow ray sphere marcher via 'whileScalar'.
marchShadow :: V3 (Expr Double) -> V3 (Expr Double) -> Expr Double -> Expr Int64 -> Expr Bool
marchShadow shO wi dL maxStepsE =
  whileScalar @Bool
    (packStructE (ShadowState 0.0 0 trueT falseT))
    (\stE -> let st = unpackStructE stE in ssActive st .&& ssStep st .< maxStepsE)
    ( \stE ->
        let st = unpackStructE stE
            stCur = ssT st
            stp = ssStep st
         in ifT
              (stCur .>= dL - 0.03)
              (packStructE (ShadowState stCur stp falseT (ssOcc st)))
              ( letV3 (shO ^+^ stCur *^ wi) $ \pos ->
                  withMinOccluders pos $ \minOcc _ ->
                    let hit = minOcc .< 1.0e-3
                     in packStructE
                          ( ShadowState
                              (select hit stCur (stCur + minOcc))
                              (select hit stp (stp + 1))
                              (select hit falseT trueT)
                              (select hit trueT (ssOcc st))
                          )
              )
    )
    (ssOcc . unpackStructE)

mkRayState ::
  V3 (Expr Double) ->
  V3 (Expr Double) ->
  V3 (Expr Double) ->
  V3 (Expr Double) ->
  Expr Bool ->
  Expr Bool ->
  Expr (CStruct RayState)
mkRayState (V3 ar ag ab) (V3 ox oy oz) (V3 dx dy dz) (V3 tr tg tb) alive lastSpec =
  packStructE (RayState ar ag ab ox oy oz dx dy dz tr tg tb alive lastSpec)

selectV3 :: Expr Bool -> V3 (Expr Double) -> V3 (Expr Double) -> V3 (Expr Double)
selectV3 c (V3 x1 y1 z1) (V3 x2 y2 z2) = V3 (select c x1 x2) (select c y1 y2) (select c z1 z2)

-- | Purely functional single-sample multi-bounce path tracer via 'foldScalarIx'
-- with short-circuiting 'ifT' (zero 'TensorST', zero 'TRef's, zero duplication).
traceRaySample ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  IxExpr Grid2D ->
  Expr Int64 ->
  Expr Int64 ->
  IxExpr (IxDyn "Samples") ->
  Expr (CStruct RayRGB)
traceRaySample seedE hF wF maxStepsE p row col sIx =
  let (leR, leG, leB) = lightEmission
      lightEmit = V3 (lit leR) (lit leG) (lit leB)
      lightC = fmap lit lightCenter
      rL = lit lightRadius
      twoRL2 = lit (2.0 * lightRadius * lightRadius)
   in letExpr (randSplitKey seedE (castT (ixOrd p) + 1)) $ \pixKey ->
        letExpr (randSplitKey pixKey (castT (ixOrd sIx) + 1)) $ \sKey ->
          let u1Init = -0.3 + ((castT col + randUniform01 sKey 0) / wF) * 0.6
              u2Init = 0.3 - ((castT row + randUniform01 sKey 1) / hF) * 0.6
              initSt =
                letNormV3 (V3 u1Init u2Init (-1.0)) $ \rd0 ->
                  mkRayState (V3 0.0 0.0 0.0) (V3 0.0 0.0 10.0) rd0 (V3 1.0 1.0 1.0) trueT trueT
              bounceStep bIx stE =
                let st = unpackStructE stE
                    acc = V3 (rsAccR st) (rsAccG st) (rsAccB st)
                    ro = V3 (rsRoX st) (rsRoY st) (rsRoZ st)
                    rd = V3 (rsRdX st) (rsRdY st) (rsRdZ st)
                    tp = V3 (rsTpR st) (rsTpG st) (rsTpB st)
                    wasSpec = rsLastSpec st
                 in ifT
                      (bnot (rsAlive st))
                      stE
                      ( letExpr (marchPrimary ro rd maxStepsE) $ \hitE ->
                          let hit = unpackStructE hitE
                              hId = mhObjId hit
                              tHit = mhT hit
                              deadSt = mkRayState acc ro rd tp falseT wasSpec
                              lightAcc = selectV3 wasSpec (acc ^+^ (tp * lightEmit)) acc
                              lightHitSt = mkRayState lightAcc ro rd tp falseT wasSpec
                              surfaceStep =
                                letV3 (ro ^+^ tHit *^ rd) $ \hPos ->
                                  letExpr (evalSurfaceHit hId hPos) $ \surfE ->
                                    let surf = unpackStructE surfE
                                        rawN = V3 (shNx surf) (shNy surf) (shNz surf)
                                        alb = V3 (shAlbR surf) (shAlbG surf) (shAlbB surf)
                                        isMir = shIsMir surf
                                        bKey = randSplitKey sKey (castT (ixOrd bIx) + 17)
                                     in letNormV3 rawN $ \nUnit ->
                                          letExpr (select (LM.dot nUnit rd .> 0.0) (-1.0 :: Expr Double) 1.0) $ \nSign ->
                                            letV3 (nSign *^ nUnit) $ \nVec ->
                                              letV3 (hPos ^+^ (3.0e-3 *^ nVec)) $ \shO ->
                                                ifT
                                                  isMir
                                                  ( letExpr (LM.dot rd nVec) $ \rdDotN ->
                                                      letNormV3 (rd ^-^ ((2.0 * rdDotN) *^ nVec)) $ \rdRefl ->
                                                        mkRayState acc shO rdRefl (tp * alb) trueT trueT
                                                  )
                                                  ( -- Diffuse NEE direct lighting + cosine-weighted hemisphere bounce
                                                    letExpr (randUniform01 bKey 0) $ \cosTL ->
                                                      letExpr (2.0 * lit pi * randUniform01 bKey 1) $ \phiL ->
                                                        letExpr (sqrt (maxE 0.0 (1.0 - cosTL * cosTL))) $ \sinTL ->
                                                          letV3 (V3 (sinTL * cos phiL) (-cosTL) (sinTL * sin phiL)) $ \nl ->
                                                            letV3 ((lightC ^+^ rL *^ nl) ^-^ shO) $ \toL ->
                                                              letExpr (LM.dot toL toL) $ \dist2 ->
                                                                letExpr (sqrt (dist2 + 1.0e-24)) $ \dL ->
                                                                  letV3 ((1.0 / dL) *^ toL) $ \wi ->
                                                                    letExpr (LM.dot nVec wi) $ \cosSurf ->
                                                                      letExpr (negate (LM.dot nl wi)) $ \cosLight ->
                                                                        letExpr
                                                                          ( ifT
                                                                              (cosSurf .> 0.0 .&& cosLight .> 0.0)
                                                                              ( ifT
                                                                                  (marchShadow shO wi dL maxStepsE)
                                                                                  0.0
                                                                                  (twoRL2 * cosSurf * cosLight / maxE 0.25 dist2)
                                                                              )
                                                                              0.0
                                                                          )
                                                                          $ \geomW ->
                                                                            letV3 (acc ^+^ (geomW *^ (tp * alb * lightEmit))) $ \acc' ->
                                                                              letExpr (randUniform01 bKey 2) $ \u1 ->
                                                                                letExpr (2.0 * lit pi * randUniform01 bKey 3) $ \phiH ->
                                                                                  letExpr (sqrt u1) $ \rH ->
                                                                                    letExpr (sqrt (maxE 0.0 (1.0 - u1))) $ \lz ->
                                                                                      let V3 nx _ _ = nVec
                                                                                          isSmallX = abs nx .< 0.9
                                                                                          upVec = V3 (select isSmallX 1.0 0.0) (select isSmallX 0.0 1.0) 0.0
                                                                                       in letNormV3 (cross upVec nVec) $ \tVec ->
                                                                                            letV3 (cross nVec tVec) $ \bVec ->
                                                                                              letNormV3 ((rH * cos phiH) *^ tVec ^+^ (rH * sin phiH) *^ bVec ^+^ lz *^ nVec) $ \rdDiff ->
                                                                                                mkRayState acc' shO rdDiff (tp * alb) trueT falseT
                                                  )
                           in ifT (hId .< 0) deadSt (ifT (hId .== lit lightObjId) lightHitSt surfaceStep)
                      )
              extractRGB stE =
                let st = unpackStructE stE
                 in packStructE (RayRGB (rsAccR st) (rsAccG st) (rsAccB st))
           in foldScalarIx @(IxDyn "Bounces") @(CStruct RayRGB) initSt bounceStep extractRGB

-- | Parallel 2D path tracer packing RGB channels into 20-bit lanes of @Int64@
-- purely functionally via 'forIx' + 'foldMapIx'.
raytracePacked ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab Grid2D (Expr Int64)
raytracePacked seedE hF wF samplesF maxStepsE = forIx $ \p@(IxPair (IxOrd row) (IxOrd col)) ->
  let RayRGB finR finG finB =
        foldMapIx @(IxDyn "Samples") $ \sIx ->
          unpackStructE (traceRaySample seedE hF wF maxStepsE p row col sIx)
      tone20 c =
        let s = (c / samplesF) * 1.1
         in floorClampedInt64 1048575 ((clampE 0.0 1.0 (s / (1.0 + s)) ** (1.0 / 2.2)) * 1048575.0)
   in (tone20 finR * 1048576 + tone20 finG) * 1048576 + tone20 finB

-- | Parallel @[H, W, 3]@ tone-mapped RGB image accumulating samples directly
-- per pixel via 'foldMapIx' (avoiding the 18 MB intermediate sample buffer).
raytraceTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab (IxProd Grid2D (IxFin 3)) (Expr Double)
raytraceTensor seedE hF wF samplesF maxStepsE =
  let pixelRgb =
        letTab $
          forIx @Grid2D $ \gridIx@(IxPair (IxOrd row) (IxOrd col)) ->
            packStructE $
              foldMapIx @(IxDyn "Samples") (\sIx -> unpackStructE (traceRaySample seedE hF wF maxStepsE gridIx row col sIx) :: RayRGB Expr)
   in forIx @(IxProd Grid2D (IxFin 3)) $ \(IxPair gridIx (IxOrd ch)) ->
        let RayRGB r g b = unpackStructE (pixelRgb ! gridIx)
            c = select (ch .== 0) r (select (ch .== 1) g b)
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
