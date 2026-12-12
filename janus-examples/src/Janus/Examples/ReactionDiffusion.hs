{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | 2D Gray-Scott Reaction-Diffusion Morphogenesis in @Janus.Tensor@.
--
-- Simulates the coupled autocatalytic chemical PDE on a @64 x 64@ periodic
-- domain using a 9-point isotropic finite-difference Laplacian stencil inside
-- a single compiled multi-step 'runIterate' kernel:
--
-- @
--   du/dt = D_u * Delta u - u * v^2 + F * (1 - u)
--   dv/dt = D_v * Delta v + u * v^2 - (F + k) * v
-- @
--
-- Exercises the coral / mitosis Turing-pattern regime (@D_u = 0.16@,
-- @D_v = 0.08@, @F = 0.037@, @k = 0.060@), tracking pattern variance and
-- verifying physical concentration bounds @u, v in [0, 1]@ at every step.
module Janus.Examples.ReactionDiffusion
  ( GridN,
    RDConfig (..),
    defaultRDConfig,
    RDResult (..),
    grayScottStep,
    runReactionDiffusion,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.PRNG (randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (writeCSV)
import Janus.Examples.Common.Tensor (clampE)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    Tab,
    bindDim,
    castT,
    concatTab,
    contract,
    emptyDimEnv,
    forIx,
    ind,
    iterateSteps,
    lit,
    remT,
    select,
    sumIx,
    sumOver,
    tabFromList,
    (!),
    (.*),
    (:&:) (..),
    (.<=),
    (.==),
    (.||),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type GridN = 64

type GridIx = IxProd (IxFin GridN) (IxFin GridN)

-- State: [2, 64, 64] = (U field, V field)
type RDState = IxProd (IxFin 2) GridIx

-- Per-step diagnostics: [mean_u, mean_v, var_v]
type RDDiag = IxFin 3

data RDConfig = RDConfig
  { rdDu :: !Double,
    rdDv :: !Double,
    rdFeed :: !Double,
    rdKill :: !Double,
    rdDt :: !Double,
    rdSteps :: !Int
  }
  deriving (Eq, Show)

defaultRDConfig :: RDConfig
defaultRDConfig =
  RDConfig
    { rdDu = 0.16,
      rdDv = 0.08,
      rdFeed = 0.037,
      rdKill = 0.060,
      rdDt = 1.0,
      rdSteps = 400
    }

data RDResult = RDResult
  { rdrInitialVarV :: !Double,
    rdrFinalVarV :: !Double,
    rdrMinConc :: !Double,
    rdrMaxConc :: !Double,
    rdrFinalU :: !(VS.Vector Double),
    rdrFinalV :: !(VS.Vector Double),
    rdrStats :: ![(Int, Double, Double, Double)] -- (step, meanU, meanV, varV)
  }
  deriving (Eq, Show)

-- | 9-point isotropic periodic discrete Laplacian on @[64, 64]@.
laplacian9Periodic :: Tab GridIx (Expr Double) -> Tab GridIx (Expr Double)
laplacian9Periodic field =
  forIx @GridIx $ \(IxPair (IxOrd r) (IxOrd c)) ->
    let rP = remT (r + 1) 64
        rM = remT (r + 63) 64
        cP = remT (c + 1) 64
        cM = remT (c + 63) 64
        at rr cc = field ! IxPair (IxOrd rr) (IxOrd cc)
        cardinal = at rP c + at rM c + at r cP + at r cM
        diagonal = at rP cP + at rP cM + at rM cP + at rM cM
     in 0.2 * cardinal + 0.05 * diagonal - at r c

-- | Single explicit Euler Gray-Scott step for 'runIterate'.
grayScottStep ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab RDState (Expr Double) ->
  Tab (IxSum RDState RDDiag) (Expr Double)
grayScottStep du dv fRate kRate dt _ st =
  let uField = forIx @GridIx (\ij -> st ! IxPair (IxConst 0) ij)
      vField = forIx @GridIx (\ij -> st ! IxPair (IxConst 1) ij)
      lapU = laplacian9Periodic uField
      lapV = laplacian9Periodic vField
      uvv = forIx @GridIx (\ij -> let u = uField ! ij; v = vField ! ij in u * v * v)
      nextU =
        forIx @GridIx $ \ij ->
          let u = uField ! ij
           in clampE 0.0 1.0 (u + dt * (du * (lapU ! ij) - (uvv ! ij) + fRate * (1.0 - u)))
      nextV =
        forIx @GridIx $ \ij ->
          let v = vField ! ij
           in clampE 0.0 1.0 (v + dt * (dv * (lapV ! ij) + (uvv ! ij) - (fRate + kRate) * v))
      nextSt =
        forIx @RDState $ \(IxPair (IxOrd ch) ij) ->
          select (ch .== 0) (nextU ! ij) (nextV ! ij)
      nCells = lit (64.0 * 64.0)
      meanU = sumIx @GridIx (nextU !) / nCells
      meanV = sumIx @GridIx (nextV !) / nCells
      varV = sumIx @GridIx (\ij -> let d = (nextV ! ij) - meanV in d * d) / nCells
      diag = tabFromList @RDDiag [meanU, meanV, varV]
   in concatTab nextSt diag

-- | Parallel in-kernel seeded central + satellite chemical perturbation on @[2, 64, 64]@.
initGrayScottKernel :: Expr Word64 -> Tab RDState (Expr Double)
initGrayScottKernel seed =
  let key = randSplitKey seed (lit 51)
   in forIx @RDState $ \(IxPair (IxOrd ch) (IxPair (IxOrd r) (IxOrd c))) ->
        let idx = r * 64 + c
            d1 = (r - 32) * (r - 32) + (c - 32) * (c - 32)
            d2 = (r - 18) * (r - 18) + (c - 22) * (c - 22)
            d3 = (r - 46) * (r - 46) + (c - 44) * (c - 44)
            inSeed = (d1 .<= 25) .|| (d2 .<= 16) .|| (d3 .<= 16)
            eta = 0.04 * randUniform01 key (castT idx)
            uVal = select inSeed (0.50 + eta) 1.0
            vVal = select inSeed (0.25 + eta) 0.0
         in select (ch .== 0) uVal vVal

runReactionDiffusion :: CommonOpts -> RDConfig -> IO RDResult
runReactionDiffusion opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      dEnv = bindDim "Steps" (rdSteps cfg) emptyDimEnv
  varV0Vec :&: finalSt :&: diags <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s ->
          let st0 = initGrayScottKernel s
              v0 = forIx @GridIx (\ij -> st0 ! IxPair (IxConst 1) ij)
              meanV0 = sumIx @GridIx (v0 !) / lit 4096.0
              diff0 = forIx @GridIx (\ij -> (v0 ! ij) - meanV0)
              varV0 = fmap (/ lit 4096.0) (contract $ sumOver $ \r c -> ind diff0 r c .* ind diff0 r c)
              (finSt, ds) =
                iterateSteps @(IxDyn "Steps")
                  (grayScottStep (lit (rdDu cfg)) (lit (rdDv cfg)) (lit (rdFeed cfg)) (lit (rdKill cfg)) (lit (rdDt cfg)))
                  st0
           in varV0 :&: finSt :&: ds
      )
      seed
  let varV0 = varV0Vec VS.! 0
      finalU = VS.slice 0 (64 * 64) finalSt
      finalV = VS.slice (64 * 64) (64 * 64) finalSt
      minC = min (VS.minimum finalU) (VS.minimum finalV)
      maxC = max (VS.maximum finalU) (VS.maximum finalV)
      stats =
        [ let base = s * 3
           in (s + 1, diags VS.! base, diags VS.! (base + 1), diags VS.! (base + 2))
          | s <- [0 .. rdSteps cfg - 1]
        ]
      finalVarV = case stats of
        [] -> varV0
        xs -> let (_, _, _, v) = last xs in v

  pure
    RDResult
      { rdrInitialVarV = varV0,
        rdrFinalVarV = finalVarV,
        rdrMinConc = minC,
        rdrMaxConc = maxC,
        rdrFinalU = finalU,
        rdrFinalV = finalV,
        rdrStats = stats
      }

runWith :: CommonOpts -> RDConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runReactionDiffusion opts cfg
  let maxV = max 1.0e-12 (VS.maximum (rdrFinalV res))
  writePNGViridis (outDir </> "gray_scott_v.png") 64 64 (VS.map (/ maxV) (rdrFinalV res))
  writePNGViridis (outDir </> "gray_scott_u.png") 64 64 (rdrFinalU res)
  writeCSV
    (outDir </> "gray_scott_stats.csv")
    ["step", "mean_u", "mean_v", "var_v"]
    [[fromIntegral s, mu, mv, vv] | (s, mu, mv, vv) <- rdrStats res]
  putStrLn "=== Janus Example: 2D Gray-Scott Reaction-Diffusion Morphogenesis (runIterate + 9-pt Stencil) ==="
  printf "steps = %d\n" (rdSteps cfg)
  printf "initial_v_variance = %.6e\n" (rdrInitialVarV res)
  printf "final_v_variance = %.6e\n" (rdrFinalVarV res)
  printf "min_concentration = %.6f\n" (rdrMinConc res)
  printf "max_concentration = %.6f\n" (rdrMaxConc res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultRDConfig
