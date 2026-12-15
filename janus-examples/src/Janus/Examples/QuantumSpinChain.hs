{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Exact Diagonalization & Hellmann-Feynman Sensitivity of a 1D Chiral
-- Quantum Spin-1/2 Chain (XXZ + Dzyaloshinskii-Moriya Interaction) in
-- @Janus.Tensor@.
--
-- Showcases native @Complex Double@ tensors, complex Hermitian eigensolving
-- ('eigh' / 'eigvalsh'), and Wirtinger automatic differentiation over a
-- structured 'FTraversable' HKD record ('SpinChainParams') through complex
-- Hermitian eigenvalues:
--
-- * Hilbert space dimension @2^4 = 16@ (@L = 4@ spin-1/2 sites, periodic).
-- * Chiral Hamiltonian:
--   @H(J_xy, J_z, D, h) = sum_i [ J_xy (S^x_i S^x_{i+1} + S^y_i S^y_{i+1})
--                               + J_z S^z_i S^z_{i+1}
--                               + D (S^x_i S^y_{i+1} - S^y_i S^x_{i+1})
--                               - h S^z_i ]@
--   where the Dzyaloshinskii-Moriya coupling @D@ introduces genuinely complex
--   off-diagonal Hermitian matrix elements @+i D / 2@ and @-i D / 2@.
-- * Verifies Hermitian eigen-residual @||H Q - Q Lambda||_F < 1e-10@ and
--   verifies the __Hellmann-Feynman Theorem__:
--   @d E_0 / d lambda = <psi_0 | dH / d lambda | psi_0>@
--   computed automatically via 'grad' on 'SpinChainParams' through complex 'eigvalsh'!
module Janus.Examples.QuantumSpinChain
  ( HilbDim,
    SpinChainParams (..),
    spinChainTemplate,
    SpinChainConfig (..),
    defaultSpinChainConfig,
    SweepPoint (..),
    SpinChainResult (..),
    buildChiralXXZHamiltonian,
    groundStateEnergy,
    spinChainEigh,
    runQuantumSpinChain,
    runWith,
    run,
  )
where

import Data.Bits (shiftL, testBit, xor)
import Data.Complex (Complex)
import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    HNodesDSL (..),
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Tab,
    bindDim,
    concatTab,
    conjT,
    eigh,
    eigvalsh,
    emptyDimEnv,
    forIx,
    iterateStepsWithHNodes,
    ixOrd,
    magSqT,
    matmul,
    matvec,
    mkComplexT,
    realPartT,
    select,
    sumIx,
    tabFromList,
    vdot,
    (!),
    (:&:) (..),
    (.==),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adPackVec,
    adUnpackVec,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type HilbDim = 16

type HilbIx = IxFin HilbDim

-- | Structured HKD Hamiltonian couplings @(J_xy, J_z, D, h)@ differentiated
-- directly through complex Hermitian 'eigvalsh' via Wirtinger AD.
data SpinChainParams (f :: K.Type -> K.Type) = SpinChainParams
  { scpJxy :: !(f (Expr Double)),
    scpJz :: !(f (Expr Double)),
    scpDM :: !(f (Expr Double)),
    scpField :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor SpinChainParams where ffmap = ffmapDefault

instance FFoldable SpinChainParams where ffoldMap = ffoldMapDefault

instance FTraversable SpinChainParams where ftraverse = gftraverse

instance FZip SpinChainParams where fzipWith = gfzipWith

spinChainTemplate :: SpinChainParams ADVal
spinChainTemplate = SpinChainParams (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0)

data SpinChainConfig = SpinChainConfig
  { sccJxy :: !Double,
    sccJz :: !Double,
    sccDM :: !Double,
    sccField :: !Double,
    sccSweepPoints :: !Int
  }
  deriving (Eq, Show)

defaultSpinChainConfig :: SpinChainConfig
defaultSpinChainConfig =
  SpinChainConfig
    { sccJxy = 1.0,
      sccJz = 0.75,
      sccDM = 0.45,
      sccField = 0.35,
      sccSweepPoints = 9
    }

data SweepPoint = SweepPoint
  { spJz :: !Double,
    spGroundEnergy :: !Double,
    spFirstExcited :: !Double,
    spSpectralGap :: !Double
  }
  deriving (Eq, Show)

data SpinChainResult = SpinChainResult
  { scrEigenvalues :: !(VS.Vector Double),
    scrGroundEnergy :: !Double,
    scrSpectralGap :: !Double,
    scrEigenResidual :: !Double,
    scrOrthoErr :: !Double,
    scrAdGrad :: !(VS.Vector Double),
    scrHellmannFeynman :: !(VS.Vector Double),
    scrHellmannFeynmanErr :: !Double,
    scrGroundMagnetization :: !Double,
    scrSweep :: ![SweepPoint]
  }
  deriving (Eq, Show)

-- | Basis operator matrices on the 4-site (16-state) Hilbert space:
-- @(H_xy, H_z, H_dm_imag, H_field)@ where @H = J_xy H_xy + J_z H_z + i D H_dm_imag - h H_field@.
basisOperatorMatrices :: (VS.Vector Double, VS.Vector Double, VS.Vector Double, VS.Vector Double)
basisOperatorMatrices =
  let nSites = 4 :: Int
      dim = 16 :: Int
      entry r c =
        let -- Diagonal terms (S^z_i S^z_{i+1} and S^z_i)
            (hz, hf) =
              if r == c
                then
                  let sz i = if testBit r i then 0.5 else -0.5 :: Double
                      zz = sum [sz i * sz ((i + 1) `mod` nSites) | i <- [0 .. nSites - 1]]
                      mag = sum [sz i | i <- [0 .. nSites - 1]]
                   in (zz, mag)
                else (0.0, 0.0)
            -- Off-diagonal spin-flip terms on bond (i, (i+1) mod L):
            -- S^x_i S^x_j + S^y_i S^y_j = 0.5 (S^+_i S^-_j + S^-_i S^+_j)
            -- S^x_i S^y_j - S^y_i S^x_j = (i / 2) (S^+_i S^-_j - S^-_i S^+_j)
            (hxy, hdmIm) =
              foldr
                ( \i (accXY, accDM) ->
                    let j = (i + 1) `mod` nSites
                        bi = testBit r i
                        bj = testBit r j
                        flipped = r `xor` (1 `shiftL` i) `xor` (1 `shiftL` j)
                     in if bi /= bj && flipped == c
                          then
                            let dmSign = if bi && not bj then 0.5 else -0.5
                             in (accXY + 0.5, accDM + dmSign)
                          else (accXY, accDM)
                )
                (0.0, 0.0)
                [0 .. nSites - 1]
         in (hxy, hz, hdmIm, hf)
      allEntries = [entry r c | r <- [0 .. dim - 1], c <- [0 .. dim - 1]]
   in ( VS.fromList [a | (a, _, _, _) <- allEntries],
        VS.fromList [b | (_, b, _, _) <- allEntries],
        VS.fromList [c | (_, _, c, _) <- allEntries],
        VS.fromList [d | (_, _, _, d) <- allEntries]
      )

-- | Assemble complex Hermitian Hamiltonian @H(params)@ inside @Janus.Tensor@ from
-- precomputed real basis operator matrices and structured 'SpinChainParams'.
buildChiralXXZHamiltonian ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  SpinChainParams ADVal ->
  MatrixTab HilbDim HilbDim (Expr (Complex Double))
buildChiralXXZHamiltonian hXY hZ hDMIm hF (SpinChainParams (ADExpr jxy) (ADExpr jz) (ADExpr dm) (ADExpr hField)) =
  forIx @(IxProd HilbIx HilbIx) $ \ij ->
    let rePart = jxy * (hXY ! ij) + jz * (hZ ! ij) - hField * (hF ! ij)
        imPart = dm * (hDMIm ! ij)
     in mkComplexT rePart imPart

-- | Ground-state energy @E_0(params)@ via complex Hermitian 'eigvalsh' (differentiable via Wirtinger AD!).
groundStateEnergy ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  SpinChainParams ADVal ->
  Expr Double
groundStateEnergy hXY hZ hDMIm hF params =
  let evals = eigvalsh (buildChiralXXZHamiltonian hXY hZ hDMIm hF params)
   in evals ! IxConst 0

-- | Full complex Hermitian eigendecomposition packing @(w, Q)@ into a single
-- @Complex Double@ output tensor @[HilbDim + HilbDim*HilbDim]@.
spinChainEigh ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  SpinChainParams ADVal ->
  Tab (IxSum HilbIx (IxProd HilbIx HilbIx)) (Expr (Complex Double))
spinChainEigh hXY hZ hDMIm hF params =
  let (w, q) = eigh (buildChiralXXZHamiltonian hXY hZ hDMIm hF params)
   in concatTab (fmap (\r -> mkComplexT r 0.0) w) q

-- | Full complex Hermitian eigendecomposition plus in-kernel verification of
-- @||H Q - Q Lambda||_F@, @||Q^H Q - I||_F@, and the 4 analytical
-- Hellmann-Feynman expectations @<psi_0 | dH / d lambda_k | psi_0>@,
-- replacing host-side @O(dim^3)@ list comprehensions with BLIS complex 'matmul'.
spinChainAnalyze ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  SpinChainParams ADVal ->
  Tab (IxSum HilbIx (IxFin 6)) (Expr Double)
spinChainAnalyze hXY hZ hDMIm hF params =
  let hMat = buildChiralXXZHamiltonian hXY hZ hDMIm hF params
      (w, q) = eigh hMat
      hq = matmul hMat q
      eigResSq =
        sumIx @(IxProd HilbIx HilbIx) $ \ij@(IxPair _ c) ->
          magSqT ((hq ! ij) - (q ! ij) * mkComplexT (w ! c) 0.0)
      qH = forIx @(IxProd HilbIx HilbIx) (\(IxPair r c) -> conjT (q ! IxPair c r))
      qhq = matmul qH q
      orthoSq =
        sumIx @(IxProd HilbIx HilbIx) $ \ij@(IxPair r c) ->
          let tgt = mkComplexT (select (ixOrd r .== ixOrd c) 1.0 0.0) 0.0
           in magSqT ((qhq ! ij) - tgt)
      psi0 = forIx @HilbIx (\r -> q ! IxPair r (IxConst 0))
      expectOp opC =
        let opPsi = matvec opC psi0
         in realPartT (vdot psi0 opPsi)
      hfXY = expectOp (fmap (`mkComplexT` 0.0) hXY)
      hfZ = expectOp (fmap (`mkComplexT` 0.0) hZ)
      hfDM = expectOp (fmap (mkComplexT 0.0) hDMIm)
      hfF = negate (expectOp (fmap (`mkComplexT` 0.0) hF))
      summary = tabFromList @(IxFin 6) [sqrt eigResSq, sqrt orthoSq, hfXY, hfZ, hfDM, hfF]
   in concatTab w summary

-- | Purely functional single @J_z@ sweep step using core complex Hermitian
-- 'eigvalsh', returning @[E_0, E_1]@ as diagnostics via 'iterateStepsWithHNodes'.
spinChainJzSweepStep ::
  Expr Int64 ->
  HNodesDSL
    '[ '(IxProd HilbIx HilbIx, Double),
       '(IxProd HilbIx HilbIx, Double),
       '(IxProd HilbIx HilbIx, Double),
       '(IxProd HilbIx HilbIx, Double),
       '(IxFin 4, Double),
       '(IxDyn "B", Double)
     ] ->
  Tab IxUnit (Expr Double) ->
  Tab (IxSum IxUnit (IxFin 2)) (Expr Double)
spinChainJzSweepStep stepIdx (HTCons hXY (HTCons hZ (HTCons hDMIm (HTCons hF (HTCons baseP (HTCons jzV HTNil)))))) st =
  let params =
        SpinChainParams
          { scpJxy = ADExpr (baseP ! IxConst 0),
            scpJz = ADExpr (jzV ! IxOrd stepIdx),
            scpDM = ADExpr (baseP ! IxConst 2),
            scpField = ADExpr (baseP ! IxConst 3)
          }
      evals = eigvalsh (buildChiralXXZHamiltonian hXY hZ hDMIm hF params)
   in concatTab st (tabFromList @(IxFin 2) [evals ! IxConst 0, evals ! IxConst 1])

runQuantumSpinChain :: CommonOpts -> SpinChainConfig -> IO SpinChainResult
runQuantumSpinChain opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (hXY, hZ, hDMIm, hF) = basisOperatorMatrices
      dim = 16 :: Int
      paramsVec = VS.fromList [sccJxy cfg, sccJz cfg, sccDM cfg, sccField cfg]
      nSweep = max 2 (sccSweepPoints cfg)
      jzVals = VS.generate nSweep (\k -> -1.5 + 3.0 * fromIntegral k / fromIntegral (nSweep - 1))
      dEnvB = bindDim "B" nSweep emptyDimEnv

  -- Complex Hermitian eigh + Wirtinger AD + J_z anisotropy sweep in ONE launch
  anOut :&: adGrad :&: sweepMat <-
    runTensorMultiWith
      opts
      bCfg
      dEnvB
      ( \a b c d p (jzV :: Tab (IxDyn "B") (Expr Double)) ->
          let pRec = adUnpackVec spinChainTemplate p
              an = spinChainAnalyze a b c d pRec
              gAd = adPackVec @4 (grad (groundStateEnergy a b c d) pRec)
              st0 = forIx @IxUnit (\_ -> (0.0 :: Expr Double))
              (_, sw) =
                iterateStepsWithHNodes @(IxDyn "B")
                  spinChainJzSweepStep
                  (HTCons a (HTCons b (HTCons c (HTCons d (HTCons p (HTCons jzV HTNil))))))
                  st0
           in an :&: gAd :&: sw
      )
      hXY
      hZ
      hDMIm
      hF
      paramsVec
      jzVals
  let evals = VS.slice 0 dim anOut
      eigRes = anOut VS.! dim
      orthoErr = anOut VS.! (dim + 1)
      hfVec = VS.slice (dim + 2) 4 anOut
      hfF = hfVec VS.! 3
      hfErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) adGrad hfVec)
      magZ = negate hfF
      sweep =
        [ let jzVal = jzVals VS.! k
              e0 = sweepMat VS.! (2 * k)
              e1 = sweepMat VS.! (2 * k + 1)
           in SweepPoint jzVal e0 e1 (e1 - e0)
          | k <- [0 .. nSweep - 1]
        ]

  pure
    SpinChainResult
      { scrEigenvalues = evals,
        scrGroundEnergy = evals VS.! 0,
        scrSpectralGap = (evals VS.! 1) - (evals VS.! 0),
        scrEigenResidual = eigRes,
        scrOrthoErr = orthoErr,
        scrAdGrad = adGrad,
        scrHellmannFeynman = hfVec,
        scrHellmannFeynmanErr = hfErr,
        scrGroundMagnetization = magZ,
        scrSweep = sweep
      }

runWith :: CommonOpts -> SpinChainConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runQuantumSpinChain opts cfg
  writeCSV
    (outDir </> "spin_chain_spectrum.csv")
    ["level", "energy"]
    [[fromIntegral k, scrEigenvalues res VS.! k] | k <- [0 .. VS.length (scrEigenvalues res) - 1]]
  writeCSV
    (outDir </> "spin_chain_sweep.csv")
    ["Jz", "E0", "E1", "gap"]
    [[spJz p, spGroundEnergy p, spFirstExcited p, spSpectralGap p] | p <- scrSweep res]
  writeLineSVGWith
    (outDir </> "spin_chain_spectrum.svg")
    (defaultPlotConfig {plotTitle = "Chiral XXZ+DM Spin-1/2 Chain Spectrum vs J_z", plotXLabel = "J_z", plotYLabel = "Energy"})
    [ ("Ground E0", "#1f77b4", [(spJz p, spGroundEnergy p) | p <- scrSweep res]),
      ("Excited E1", "#ff7f0e", [(spJz p, spFirstExcited p) | p <- scrSweep res]),
      ("Gap (E1-E0)", "#2ca02c", [(spJz p, spSpectralGap p) | p <- scrSweep res])
    ]
  putStrLn "=== Janus Example: Quantum Chiral XXZ+DM Spin-1/2 Chain (Complex eigh + Wirtinger AD) ==="
  printf "ground_energy_E0 = %.8f\n" (scrGroundEnergy res)
  printf "spectral_gap = %.8f\n" (scrSpectralGap res)
  printf "ground_magnetization_Sz = %.6f\n" (scrGroundMagnetization res)
  printf "hermitian_eigen_residual = %.3e\n" (scrEigenResidual res)
  printf "unitarity_ortho_error = %.3e\n" (scrOrthoErr res)
  printf "hellmann_feynman_ad_err = %.3e\n" (scrHellmannFeynmanErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultSpinChainConfig
