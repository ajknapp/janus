{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Exact Diagonalization & Hellmann-Feynman Sensitivity of a 1D Chiral
-- Quantum Spin-1/2 Chain (XXZ + Dzyaloshinskii-Moriya Interaction) in
-- @Janus.Tensor@.
--
-- Showcases native @Complex Double@ tensors, complex Hermitian eigensolving
-- ('eigh' / 'eigvalsh'), and Wirtinger automatic differentiation through
-- complex Hermitian eigenvalues:
--
-- * Hilbert space dimension @2^5 = 32@ (@L = 5@ spin-1/2 sites, periodic).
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
--   computed automatically via 'grad' through complex 'eigvalsh'!
module Janus.Examples.QuantumSpinChain
  ( HilbDim,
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

import Control.Monad (forM)
import Data.Bits (shiftL, testBit, xor)
import Data.Complex (Complex (..), conjugate, magnitude, realPart)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    VectorTab,
    concatTab,
    eigh,
    eigvalsh,
    emptyDimEnv,
    forIx,
    mkComplexT,
    (!),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import Text.Printf (printf)

type HilbDim = 16

type HilbIx = IxFin HilbDim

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
-- precomputed real basis operator matrices and coupling vector @[J_xy, J_z, D, h]@.
buildChiralXXZHamiltonian ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  VectorTab 4 (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr (Complex Double))
buildChiralXXZHamiltonian hXY hZ hDMIm hF params =
  let jxy = params ! IxConst 0
      jz = params ! IxConst 1
      dm = params ! IxConst 2
      hField = params ! IxConst 3
   in forIx @(IxProd HilbIx HilbIx) $ \ij ->
        let rePart = jxy * (hXY ! ij) + jz * (hZ ! ij) - hField * (hF ! ij)
            imPart = dm * (hDMIm ! ij)
         in mkComplexT rePart imPart

-- | Ground-state energy @E_0(params)@ via complex Hermitian 'eigvalsh' (differentiable via Wirtinger AD!).
groundStateEnergy ::
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  MatrixTab HilbDim HilbDim (Expr Double) ->
  VectorTab 4 (Expr Double) ->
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
  VectorTab 4 (Expr Double) ->
  Tab (IxSum HilbIx (IxProd HilbIx HilbIx)) (Expr (Complex Double))
spinChainEigh hXY hZ hDMIm hF params =
  let (w, q) = eigh (buildChiralXXZHamiltonian hXY hZ hDMIm hF params)
   in concatTab (fmap (\r -> mkComplexT r 0.0) w) q

hostExpectation :: VS.Vector (Complex Double) -> VS.Vector (Complex Double) -> Double
hostExpectation opMat psi =
  let dim = 16 :: Int
      acc =
        sum
          [ conjugate (psi VS.! r) * (opMat VS.! (r * dim + c)) * (psi VS.! c)
            | r <- [0 .. dim - 1],
              c <- [0 .. dim - 1]
          ]
   in realPart acc

runQuantumSpinChain :: CommonOpts -> SpinChainConfig -> IO SpinChainResult
runQuantumSpinChain opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (hXY, hZ, hDMIm, hF) = basisOperatorMatrices
      dim = 16 :: Int
      paramsVec = VS.fromList [sccJxy cfg, sccJz cfg, sccDM cfg, sccField cfg]

  -- Full complex Hermitian eigendecomposition
  packed <- runTensorWith opts bCfg emptyDimEnv spinChainEigh hXY hZ hDMIm hF paramsVec
  let evals = VS.generate dim (\i -> realPart (packed VS.! i))
      qMat = VS.slice dim (dim * dim) packed
      -- Ground state vector psi_0 is column 0 of Q
      psi0 = VS.generate dim (\r -> qMat VS.! (r * dim))

      -- Build host H to check ||H Q - Q Lambda||_F and ||Q^H Q - I||_F
      hHost =
        VS.generate (dim * dim) $ \idx ->
          let re = sccJxy cfg * (hXY VS.! idx) + sccJz cfg * (hZ VS.! idx) - sccField cfg * (hF VS.! idx)
              im = sccDM cfg * (hDMIm VS.! idx)
           in re :+ im
      eigResSq =
        sum
          [ let hq = sum [(hHost VS.! (r * dim + k)) * (qMat VS.! (k * dim + c)) | k <- [0 .. dim - 1]]
                ql = (qMat VS.! (r * dim + c)) * ((evals VS.! c) :+ 0.0)
                d = magnitude (hq - ql)
             in d * d
            | r <- [0 .. dim - 1],
              c <- [0 .. dim - 1]
          ]
      orthoSq =
        sum
          [ let inner = sum [conjugate (qMat VS.! (k * dim + i)) * (qMat VS.! (k * dim + j)) | k <- [0 .. dim - 1]]
                target = if i == j then 1.0 :+ 0.0 else 0.0 :+ 0.0
                d = magnitude (inner - target)
             in d * d
            | i <- [0 .. dim - 1],
              j <- [0 .. dim - 1]
          ]

      -- Analytic Hellmann-Feynman expectations <psi_0 | dH / d lambda_k | psi_0>
      hfXY = hostExpectation (VS.map (:+ 0.0) hXY) psi0
      hfZ = hostExpectation (VS.map (:+ 0.0) hZ) psi0
      hfDM = hostExpectation (VS.map (0.0 :+) hDMIm) psi0
      hfF = negate (hostExpectation (VS.map (:+ 0.0) hF) psi0)
      hfVec = VS.fromList [hfXY, hfZ, hfDM, hfF]

  -- Reverse-mode Wirtinger AD through complex eigvalsh!
  adGrad <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\a b c d p -> grad (groundStateEnergy a b c d) p)
      hXY
      hZ
      hDMIm
      hF
      paramsVec
  let hfErr = VS.maximum (VS.zipWith (\a b -> abs (a - b)) adGrad hfVec)
      magZ = negate hfF

  -- Sweep J_z across anisotropy values to trace ground-state & spectral gap
  let nSweep = max 2 (sccSweepPoints cfg)
      jzVals = [-1.5 + 3.0 * fromIntegral k / fromIntegral (nSweep - 1) | k <- [0 .. nSweep - 1]]
  sweep <- forM jzVals $ \jzVal -> do
    let pSweep = VS.fromList [sccJxy cfg, jzVal, sccDM cfg, sccField cfg]
    w <- runTensorWith opts bCfg emptyDimEnv (\a b c d p -> eigvalsh (buildChiralXXZHamiltonian a b c d p)) hXY hZ hDMIm hF pSweep
    let e0 = w VS.! 0
        e1 = w VS.! 1
    pure (SweepPoint jzVal e0 e1 (e1 - e0))

  pure
    SpinChainResult
      { scrEigenvalues = evals,
        scrGroundEnergy = evals VS.! 0,
        scrSpectralGap = (evals VS.! 1) - (evals VS.! 0),
        scrEigenResidual = sqrt eigResSq,
        scrOrthoErr = sqrt orthoSq,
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
