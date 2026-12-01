{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Unit quaternion algebra, 3D spatial rotations, and spherical linear
-- interpolation (SLERP) implemented purely functionally in @Janus.Tensor@,
-- ported from Dex's @examples/quaternions.dx@.
--
-- Quaternions follow Dex's field ordering @(x, y, z, w)@ with vector part
-- @(x, y, z)@ and scalar part @w@. Intermediate tables are shared via 'letTab'.
module Janus.Examples.Quaternions
  ( run,
    Quat (..),
    quatToTab,
    tabToQuat,
    qAdd,
    qSub,
    qScale,
    qNeg,
    qDot,
    qNorm,
    qNormalize,
    qConj,
    qMul,
    qFromAxisAngle,
    qRotateVec,
    qSlerp,
    projectPoint2D,
    demoInvariants,
    demoIdentityQuat,
    demoRotateZ90,
    demoSlerpTrajectory,
    demoProjectedCube,
  )
where

import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (maxE, minE, shareTab, tabFromList)
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | Quaternion @x*i + y*j + z*k + w@ matching Dex's @(x, y, z, w)@ layout.
data Quat a = Quat
  { qx :: !a,
    qy :: !a,
    qz :: !a,
    qw :: !a
  }
  deriving (Eq, Show, Functor)

instance Applicative Quat where
  pure a = Quat a a a a
  Quat fx fy fz fw <*> Quat x y z w = Quat (fx x) (fy y) (fz z) (fw w)

qIdent :: Quat (Expr Double)
qIdent = Quat 0.0 0.0 0.0 1.0

-- | Pack a Janus 'Quat' into a 4-element @VectorTab 4 (Expr Double)@.
quatToTab :: Quat (Expr Double) -> VectorTab 4 (Expr Double)
quatToTab (Quat x y z w) = tabFromList [x, y, z, w]

-- | Unpack a 4-element @VectorTab 4 (Expr Double)@ into a 'Quat'.
tabToQuat :: VectorTab 4 (Expr Double) -> Quat (Expr Double)
tabToQuat t = Quat (t ! ixConst 0) (t ! ixConst 1) (t ! ixConst 2) (t ! ixConst 3)

-- | Share a closed 'Quat' through a 4-element 'shareTab' boundary.
shareQuat :: Quat (Expr Double) -> Quat (Expr Double)
shareQuat = tabToQuat . shareTab . quatToTab

-- | Componentwise sum of two quaternions.
qAdd :: Quat (Expr Double) -> Quat (Expr Double) -> Quat (Expr Double)
qAdd = liftA2 (+)

-- | Componentwise difference of two quaternions.
qSub :: Quat (Expr Double) -> Quat (Expr Double) -> Quat (Expr Double)
qSub = liftA2 (-)

-- | Scalar multiplication of a quaternion.
qScale :: Expr Double -> Quat (Expr Double) -> Quat (Expr Double)
qScale s = fmap (s *)

-- | Additive inverse of a quaternion.
qNeg :: Quat (Expr Double) -> Quat (Expr Double)
qNeg = fmap negate

-- | 4D inner product of two quaternions.
qDot :: Quat (Expr Double) -> Quat (Expr Double) -> Expr Double
qDot (Quat x1 y1 z1 w1) (Quat x2 y2 z2 w2) = x1 * x2 + y1 * y2 + z1 * z2 + w1 * w2

-- | Euclidean norm @||q||@ of a quaternion.
qNorm :: Quat (Expr Double) -> Expr Double
qNorm q = sqrt (qDot q q)

-- | Normalize a quaternion to unit length, guarding against near-zero norms
-- by returning the multiplicative identity @(0, 0, 0, 1)@.
qNormalize :: Quat (Expr Double) -> Quat (Expr Double)
qNormalize q =
  let n = qNorm q
      isTiny = n .< 1.0e-15
      safeN = select isTiny 1.0 n
   in select <$> pure isTiny <*> qIdent <*> qScale (1.0 / safeN) q

-- | Quaternion conjugate @(-x, -y, -z, w)@ (inverse for unit quaternions).
qConj :: Quat (Expr Double) -> Quat (Expr Double)
qConj (Quat x y z w) = Quat (-x) (-y) (-z) w

-- | Hamilton product @q1 (*) q2@.
qMul :: Quat (Expr Double) -> Quat (Expr Double) -> Quat (Expr Double)
qMul (Quat x1 y1 z1 w1) (Quat x2 y2 z2 w2) =
  Quat
    (w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2)
    (w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2)
    (w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2)
    (w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2)

-- | Build a unit quaternion from a 3D rotation axis and angle (radians).
qFromAxisAngle :: VectorTab 3 (Expr Double) -> Expr Double -> Quat (Expr Double)
qFromAxisAngle axis angle =
  let V3 ax ay az = tabToV3 axis
      n = normT axis
      isZero = n .< 1.0e-15
      safeN = select isZero 1.0 n
      half = 0.5 * angle
      s = select isZero 0.0 (sin half / safeN)
      c = select isZero 1.0 (cos half)
   in Quat (ax * s) (ay * s) (az * s) c

-- | Rotate a 3D vector @p@ by unit quaternion @q@ via @q (*) (p, 0) (*) q*@.
qRotateVec :: Quat (Expr Double) -> VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
qRotateVec q p =
  let V3 px py pz = tabToV3 p
      qu = qNormalize q
      rq = (qu `qMul` Quat px py pz 0.0) `qMul` qConj qu
   in v3ToTab (V3 (qx rq) (qy rq) (qz rq))

-- | Shortest-path spherical linear interpolation (SLERP) between @q0@ and @q1@
-- at fraction @t in [0, 1]@, handling antipodal sign flips (@dot < 0@) and the
-- small-angle normalized linear fallback.
qSlerp :: Quat (Expr Double) -> Quat (Expr Double) -> Expr Double -> Quat (Expr Double)
qSlerp q0 q1 t =
  let a = qNormalize q0
      b0 = qNormalize q1
      d0 = qDot a b0
      flipSign = d0 .< 0.0
      b = select <$> pure flipSign <*> qNeg b0 <*> b0
      dClamp = minE 1.0 (abs d0)
      omega = acos dClamp
      sinOmega = sin omega
      nearZero = sinOmega .< 1.0e-6
      safeSin = select nearZero 1.0 sinOmega
      qLin = qNormalize (qAdd (qScale (1.0 - t) a) (qScale t b))
      w0 = sin ((1.0 - t) * omega) / safeSin
      w1 = sin (t * omega) / safeSin
      qSph = qAdd (qScale w0 a) (qScale w1 b)
   in select <$> pure nearZero <*> qLin <*> qSph

-- | Weak-perspective 3D-to-2D projection @(x, y, z) -> (x', y')@.
projectPoint2D :: VectorTab 3 (Expr Double) -> (Expr Double, Expr Double)
projectPoint2D p =
  let V3 px py pz = tabToV3 p
      safeDepth = maxE 0.2 (3.0 - pz)
   in (px / safeDepth, py / safeDepth)

sampleQuat1 :: Quat (Expr Double)
sampleQuat1 = Quat 0.3 (-0.7) 0.5 0.4

sampleQuat2 :: Quat (Expr Double)
sampleQuat2 = shareQuat (qFromAxisAngle (v3ToTab (V3 1.0 1.0 1.0)) (2.0 * lit pi / 3.0))

-- | Compute quaternion algebraic invariants:
-- @[q_norm, rot_err, conj_err, comp_err, slerp_zero_err, slerp_antipodal_err]@.
demoInvariants :: VectorTab 6 (Expr Double)
demoInvariants =
  let q1 = shareQuat (qNormalize sampleQuat1)
      q2 = sampleQuat2
      q12 = shareQuat (q1 `qMul` q2)
      p = shareTab (v3ToTab (V3 1.2 (-0.5) 0.8))
      rp1 = shareTab (qRotateVec q1 p)
      rp2 = shareTab (qRotateVec q2 p)
      rp12Seq = shareTab (qRotateVec q1 rp2)
      rp12Mul = shareTab (qRotateVec q12 p)
      conjDiff = shareQuat (qSub (q1 `qMul` qConj q1) qIdent)
      slerpSame = shareQuat (qSlerp q1 q1 0.37)
      slerpAnti = shareQuat (qSlerp q1 (qNeg q1) 0.5)
   in tabFromList
        [ qNorm q1,
          abs (normT rp1 - normT p),
          qNorm conjDiff,
          normT (rp12Seq ^-^ rp12Mul),
          qNorm (qSub slerpSame q1),
          qNorm (qSub slerpAnti q1)
        ]

-- | Verify @q (*) q* = (0, 0, 0, 1)@.
demoIdentityQuat :: VectorTab 4 (Expr Double)
demoIdentityQuat =
  let q1 = shareQuat (qNormalize sampleQuat1)
   in quatToTab (q1 `qMul` qConj q1)

-- | Verify 90-degree z-axis rotation of @(1, 0, 0)@ maps to @(0, 1, 0)@.
demoRotateZ90 :: VectorTab 3 (Expr Double)
demoRotateZ90 =
  let qzRot = shareQuat (qFromAxisAngle (v3ToTab (V3 0.0 0.0 1.0)) (0.5 * lit pi))
   in qRotateVec qzRot (v3ToTab (V3 1.0 0.0 0.0))

-- | Compute a 33-step SLERP trajectory of quaternions, rotated unit vectors,
-- and 2D projections: columns @[qx, qy, qz, qw, vx, vy, vz, px, py]@.
demoSlerpTrajectory :: MatrixTab 33 9 (Expr Double)
demoSlerpTrajectory =
  let qStart = shareQuat (qFromAxisAngle (v3ToTab (V3 0.0 0.0 1.0)) 0.2)
      qEnd = sampleQuat2
      qs :: MatrixTab 33 4 (Expr Double)
      qs = shareTab $ forIx $ \kc ->
        let t = castT (ixOrd (ixFst kc)) / 32.0
         in quatToTab (qSlerp qStart qEnd t) ! ixSnd kc
      qRow k = tabToQuat (forIx (\c -> qs ! ixPair k c))
      vs :: MatrixTab 33 3 (Expr Double)
      vs = shareTab $ forIx $ \kc ->
        qRotateVec (qRow (ixFst kc)) (v3ToTab (V3 1.0 0.0 0.0)) ! ixSnd kc
      vRow k = forIx @('IxFin 3) (\c -> vs ! ixPair k c)
   in forIx $ \kc ->
        let k = ixFst kc
            (px, py) = projectPoint2D (vRow k)
            row =
              tabFromList @('IxFin 9)
                [ qs ! ixPair k (ixConst 0),
                  qs ! ixPair k (ixConst 1),
                  qs ! ixPair k (ixConst 2),
                  qs ! ixPair k (ixConst 3),
                  vs ! ixPair k (ixConst 0),
                  vs ! ixPair k (ixConst 1),
                  vs ! ixPair k (ixConst 2),
                  px,
                  py
                ]
         in row ! ixSnd kc

-- | Rotate the 8 vertices of a centered 3D cube @[-0.5, 0.5]^3@ by the SLERP
-- midpoint quaternion and project to 2D.
demoProjectedCube :: MatrixTab 8 2 (Expr Double)
demoProjectedCube =
  let qStart = shareQuat (qFromAxisAngle (v3ToTab (V3 0.0 0.0 1.0)) 0.2)
      qMid = shareQuat (qSlerp qStart sampleQuat2 0.5)
      rotVerts :: MatrixTab 8 3 (Expr Double)
      rotVerts = shareTab $ forIx $ \vc ->
        let idx = ixOrd (ixFst vc)
            vx = select (remT idx 2 .== 0) (-0.5) 0.5
            vy = select (remT (quotT idx 2) 2 .== 0) (-0.5) 0.5
            vz = select (quotT idx 4 .== 0) (-0.5) 0.5
         in qRotateVec qMid (v3ToTab (V3 vx vy vz)) ! ixSnd vc
   in forIx $ \vc ->
        let v = ixFst vc
            (px, py) = projectPoint2D (forIx (\c -> rotVerts ! ixPair v c))
         in select (ixOrd (ixSnd vc) .== 0) px py

fmtFixed :: Int -> Double -> String
fmtFixed n x = showFFloat (Just n) (if x == 0.0 then 0.0 else x) ""

fmtSci :: Int -> Double -> String
fmtSci n x = showEFloat (Just n) (if x == 0.0 then 0.0 else x) ""

fmtVec :: [Double] -> String
fmtVec xs = "[" ++ go xs ++ "]"
  where
    go [] = ""
    go [v] = fmtFixed 6 v
    go (v : vs) = fmtFixed 6 v ++ ", " ++ go vs

-- | Entry point for the Quaternions example.
run :: CommonOpts -> IO ()
run opts = do
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts

  invVec <- runTensorWith opts bCfg emptyDimEnv demoInvariants
  identVec <- runTensorWith opts bCfg emptyDimEnv demoIdentityQuat
  rotZ90Vec <- runTensorWith opts bCfg emptyDimEnv demoRotateZ90
  slerpMat <- runTensorWith opts bCfg emptyDimEnv demoSlerpTrajectory
  cubeMat <- runTensorWith opts bCfg emptyDimEnv demoProjectedCube

  let nSteps = 33 :: Int
      slerpRows =
        [ fromIntegral k / 32.0 : [slerpMat VS.! (k * 9 + c) | c <- [0 .. 8]]
          | k <- [0 .. nSteps - 1]
        ]
      arcPts = [(slerpMat VS.! (k * 9 + 7), slerpMat VS.! (k * 9 + 8)) | k <- [0 .. nSteps - 1]]
      slerpV k = [slerpMat VS.! (k * 9 + c) | c <- [4 .. 6]]
      cubeVerts = [(cubeMat VS.! (v * 2), cubeMat VS.! (v * 2 + 1)) | v <- [0 .. 7]]
      cubeEdges =
        [(0, 1), (2, 3), (4, 5), (6, 7), (0, 2), (1, 3), (4, 6), (5, 7), (0, 4), (1, 5), (2, 6), (3, 7)]
      cubeSeries =
        [ (if idx == (0 :: Int) then "cube_wireframe" else "", "#1f77b4", [cubeVerts !! a, cubeVerts !! b])
          | (idx, (a, b)) <- zip [0 ..] cubeEdges
        ]

  writeCSV
    (outDir </> "quaternions_slerp.csv")
    ["t", "qx", "qy", "qz", "qw", "vx", "vy", "vz", "proj_x", "proj_y"]
    slerpRows
  writeLineSVGWith
    (outDir </> "quaternions_projection.svg")
    defaultPlotConfig
      { plotTitle = "Quaternion SLERP Geodesic & Rotated 3D Cube Projection",
        plotXLabel = "proj_x",
        plotYLabel = "proj_y"
      }
    (cubeSeries ++ [("slerp_arc", "#d62728", arcPts)])

  putStrLn "=== Janus Quaternions (x, y, z, w) ==="
  putStrLn ("q_norm: " ++ fmtFixed 12 (invVec VS.! 0))
  putStrLn ("rot_err: " ++ fmtSci 6 (invVec VS.! 1))
  putStrLn ("conj_err: " ++ fmtSci 6 (invVec VS.! 2))
  putStrLn ("comp_err: " ++ fmtSci 6 (invVec VS.! 3))
  putStrLn ("slerp_zero_err: " ++ fmtSci 6 (invVec VS.! 4))
  putStrLn ("slerp_antipodal_err: " ++ fmtSci 6 (invVec VS.! 5))
  putStrLn ("identity_quat: " ++ fmtVec [identVec VS.! k | k <- [0 .. 3]])
  putStrLn ("rotated_x_z90: " ++ fmtVec [rotZ90Vec VS.! k | k <- [0 .. 2]])
  putStrLn ("slerp_t0: " ++ fmtVec (slerpV 0))
  putStrLn ("slerp_t05: " ++ fmtVec (slerpV 16))
  putStrLn ("slerp_t1: " ++ fmtVec (slerpV 32))
