# `janus-examples`

Production examples and documentation for [Janus](../README.org), ported from the
[Dex language examples](https://google-research.github.io/dex-lang/).

## Package Isolation

`janus-examples` lives in its own Cabal package (`janus-examples/janus-examples.cabal`)
and separate Nix flake output (`packages.<system>.janus-examples` in `../flake.nix`),
depending on `janus` without adding any example-only dependencies (`zlib`,
`optparse-applicative`, `random`, `splitmix`, etc.) to `janus` itself.

## Building, Testing & Running

### With Nix

```bash
# Build all janus-examples library modules and executables
nix build .#janus-examples

# Enter the development shell (includes janus, janus-examples deps, and zlib)
nix develop
```

### With Cabal

From the repository root, `cabal.project` includes both `.` and `janus-examples`:

```bash
# Build the main library, all 52 example executables, and test suites
cabal build all

# Run the janus-examples unit & multi-backend parity test suite
cabal test janus-examples:janus-examples-test

# Run an individual example
cabal run janus-example-mandelbrot -- --backend c --output-dir output/mandelbrot

# Build and run the opaque-box E2E verification suite (separate project in janus-examples/e2e/)
cabal test --project-dir=janus-examples/e2e
cabal run --project-dir=janus-examples/e2e janus-examples-e2e -- --all --repo-root .
```

> **Note on RTS flags**: Executables and tests in `janus-examples` intentionally omit GHC's `-threaded` RTS flag. Janus already parallelizes compiled C kernels internally via Argobots pthreads, so `-threaded` is unnecessary and avoids GHC threaded RTS / `janus_abt` teardown conflicts.

## Common CLI Flags

Every `janus-example-<slug>` executable supports:

- `-o DIR`, `--output-dir DIR`: Output directory for generated images, CSVs, SVGs, and logs (default: `output/<slug>`).
- `--cache-dir DIR`: Directory for Janus compiled C/CUDA kernel cache (default: `<tmp>/janus-examples-cache`).
- `--backend c|io|cuda|cuda-io`: Execution backend (`c` = Argobots/GCC, `io` = Haskell IO reference, `cuda` = native NVIDIA CUDA GPU, `cuda-io` = CPU CUDA simulator; default: `c`).
- `--seed WORD64`: Optional non-negative 64-bit unsigned integer PRNG seed (`0..18446744073709551615`).
- `--help`: Print option usage and example-specific flags.

## Common Infrastructure Modules

- `Janus.Examples.Common.CLI`: Unified `CommonOpts`, backend dispatch (`runTensorWith`, `runValueAndGradWith`), and C cache setup (`mkCBuildConfig`).
- `Janus.Examples.Common.Image`: Pure-Haskell PNG writer (`zlib` + CRC-32) for grayscale/RGB/Viridis images, plus binary P6 PPM writers.
- `Janus.Examples.Common.Plot`: XML-escaped SVG scatter and multi-series line plots, RFC 4180 CSV writers, and ASCII terminal plots.
- `Janus.Examples.Common.PRNG`: Stateless counter-based PRNG primitives (`ScalarPrimSpec`) running identically on `IO`, Argobots `C`, and `CUDA` backends, with zero-derivative `CustomScalarADRule` support.

## Example Index (23 Ported Dex Examples)

| # | Dex Source | Executable | Library Module | Milestone | Status |
|---|---|---|---|---|---|
| 1 | `mandelbrot.dx` | `janus-example-mandelbrot` | `Janus.Examples.Mandelbrot` | M2 | Implemented |
| 2 | `pi.dx` | `janus-example-pi` | `Janus.Examples.Pi` | M2 | Implemented |
| 3 | `sierpinski.dx` | `janus-example-sierpinski` | `Janus.Examples.Sierpinski` | M2 | Implemented |
| 4 | `rejection-sampler.dx` | `janus-example-rejection-sampler` | `Janus.Examples.RejectionSampler` | M2 | Implemented |
| 5 | `brownian_motion.dx` | `janus-example-brownian_motion` | `Janus.Examples.BrownianMotion` | M2 | Implemented |
| 6 | `dither.dx` | `janus-example-dither` | `Janus.Examples.Dither` | M2 | Implemented |
| 7 | `regression.dx` | `janus-example-regression` | `Janus.Examples.Regression` | M3 | Implemented |
| 8 | `particle-swarm-optimizer.dx` | `janus-example-particle-swarm-optimizer` | `Janus.Examples.ParticleSwarmOptimizer` | M3 | Implemented |
| 9 | `sgd.dx` | `janus-example-sgd` | `Janus.Examples.SGD` | M3 | Implemented |
| 10 | `nn.dx` | `janus-example-nn` | `Janus.Examples.NN` | M3 | Implemented |
| 11 | `manifold-gradients.dx` | `janus-example-manifold-gradients` | `Janus.Examples.ManifoldGradients` | M3 | Implemented |
| 12 | `bfgs.dx` | `janus-example-bfgs` | `Janus.Examples.BFGS` | M3 | Implemented |
| 13 | `mcmc.dx` | `janus-example-mcmc` | `Janus.Examples.MCMC` | M4 | Implemented |
| 14 | `ctc.dx` | `janus-example-ctc` | `Janus.Examples.CTC` | M4 | Implemented |
| 15 | `particle-filter.dx` | `janus-example-particle-filter` | `Janus.Examples.ParticleFilter` | M4 | Implemented |
| 16 | `mcts.dx` | `janus-example-mcts` | `Janus.Examples.MCTS` | M4 | Implemented |
| 17 | `levenshtein-distance.dx` | `janus-example-levenshtein-distance` | `Janus.Examples.LevenshteinDistance` | M4 | Implemented |
| 18 | `ode-integrator.dx` | `janus-example-ode-integrator` | `Janus.Examples.ODEIntegrator` | M5 | Implemented |
| 19 | `raytrace.dx` | `janus-example-raytrace` | `Janus.Examples.Raytrace` | M5 | Implemented |
| 20 | `fluidsim.dx` | `janus-example-fluidsim` | `Janus.Examples.FluidSim` | M5 | Implemented |
| 21 | `quaternions.dx` | `janus-example-quaternions` | `Janus.Examples.Quaternions` | M5 | Implemented |
| 22 | `schrodinger.dx` | `janus-example-schrodinger` | `Janus.Examples.Schrodinger` | M5 | Implemented |
| 23 | `md.dx` | `janus-example-md` | `Janus.Examples.MD` | M5 | Implemented |

## Semiring Tensor Contraction Examples

| # | Semirings Exercised | Executable | Library Module | Description |
|---|---|---|---|---|
| 24 | `LogSR`, `TropicalMaxSR`, `StandardSR` (+ AD) | `janus-example-factor-graph` | `Janus.Examples.FactorGraph` | Bayesian factor-graph marginalization (`log Z`, AD vs open-axis marginals) & Viterbi MAP decoding |
| 25 | `TropicalMinSR`, `BooleanSR`, `StandardSR @Int64`, custom `WidestPathSR` | `janus-example-graph-paths` | `Janus.Examples.GraphPaths` | All-pairs shortest paths, reachability masks, 3-hop walk counting, and custom `(max, min)` widest-path routing |
| 26 | `StandardSR` (`Double` & `Float`), `LogSR`, `TropicalMaxSR` (+ AD) | `janus-example-tensor-network` | `Janus.Examples.TensorNetwork` | Optimal N-ary matrix-chain & 3D Tucker contractions, planner diagnostics, AD, and 1D Potts transfer matrices |

## Batch 2: Modern `Janus.Tensor` Feature Showcase (26 Examples)

### Group A — Dense Linear Algebra, Spectral Methods & Complex/Wirtinger AD

| # | Primary Janus APIs | Executable | Library Module | Description |
|---|---|---|---|---|
| 27 | `logdetAndInvQuadForm`, `cholesky`, `solveTriangularLeft`, `choleskySolve`, `grad` | `janus-example-gaussian-process` | `Janus.Examples.GaussianProcess` | Exact 1D RBF Gaussian Process regression with MLL hyperparameter optimization & uncertainty bands |
| 28 | `eigh`, `diagMatTab`, HKD `JanusStruct` `Monoid`, `foldMapIx` | `janus-example-spectral-clustering` | `Janus.Examples.SpectralClustering` | Normalized graph Laplacian spectral clustering on concentric two-rings |
| 29 | `Complex Double`, complex `eigh`/`eigvalsh`, Wirtinger AD | `janus-example-quantum-spin-chain` | `Janus.Examples.QuantumSpinChain` | Exact diagonalization & Hellmann–Feynman sensitivity of a chiral XXZ+DM quantum spin-1/2 chain |
| 30 | `choleskySolveMat`, `logdetAndInvQuadForm`, `runIterateWithCtx`, `grad` | `janus-example-kalman-filter` | `Janus.Examples.KalmanFilter` | 4D Joseph-form linear-Gaussian radar tracking Kalman filter & differentiable innovation log-likelihood |
| 31 | `forIx`, `sumIx`, `foldScalarIx`, `choleskySolve`, `grad` | `janus-example-elastic-truss` | `Janus.Examples.ElasticTruss` | 2D 10-bar cantilever truss FEM stiffness assembly & volume-constrained minimum-compliance sizing |
| 32 | `IxDyn`, `eigh`, `cholesky`, `solveTriangularLeft` | `janus-example-pca-whitening` | `Janus.Examples.PCAWhitening` | Runtime-dimension (`IxDyn`) PCA, ZCA whitening, and Mahalanobis anomaly detection |

### Group B — Implicit, Variational, Inverse & Forward-Laplacian AD

| # | Primary Janus APIs | Executable | Library Module | Description |
|---|---|---|---|---|
| 33 | `forwardLaplacian`, `grad`, `hessian` | `janus-example-pinn-poisson` | `Janus.Examples.PINNPoisson` | 2D Physics-Informed Neural Network solving the Poisson PDE via single-pass Forward Laplacian |
| 34 | `forwardDOF`, `decomposeSymOperator`, `grad` | `janus-example-wave-dof` | `Janus.Examples.WaveDOF` | Indefinite 1+1D D'Alembert wave operator & anisotropic cross-derivative PDE via Forward DOF |
| 35 | `implicitDiff1`, `solveLinear`, `grad`, `jvp`, `hvp`, `laplacian` | `janus-example-implicit-equilibrium` | `Janus.Examples.ImplicitEquilibrium` | Coupled nonlinear equilibrium with opaque Newton solver, 1st/2nd-order implicit AD & parameter recovery |
| 36 | `stationaryValue1Scalar`, `implicitDiff1`, `choleskySolve`, `choleskySolveMat` | `janus-example-bilevel-ridge` | `Janus.Examples.BilevelRidge` | Variational Envelope Theorem optimal energy, Schur-complement Laplacian & bilevel hypergradient descent |
| 37 | `newtonStep`, `ihvp`, `ihvpCG`, `inverseJVP`, `inverseVJP` | `janus-example-inverse-newton` | `Janus.Examples.InverseNewton` | Matrix-free quadratic Newton optimization & invertible shear sensitivity via Inverse Accumulation AD |
| 38 | `forwardLaplacian`, `grad`, `logSumExpIx`, `log1pT` | `janus-example-neural-quantum-state` | `Janus.Examples.NeuralQuantumState` | 2D anharmonic quantum oscillator ground-state Variational Monte Carlo using Forward Laplacian |

### Group C — Higher-Order AD, Checkpointing & Parallel Scans

| # | Primary Janus APIs | Executable | Library Module | Description |
|---|---|---|---|---|
| 39 | `hessian`, `hessianDiag`, `hvp`, `vhp`, `hvpRevOverRev`, `eigh` | `janus-example-hessian-saddle` | `Janus.Examples.HessianSaddle` | Müller–Brown potential surface minimum & transition-state saddle search with 4-way HVP parity |
| 40 | `checkpointScanIx`, `remat1`, `checkpointTab`, `withMemoryBudget` | `janus-example-checkpointed-rnn` | `Janus.Examples.CheckpointedRNN` | Memory-efficient BPTT comparing plain, $O(\sqrt{T})$ scan checkpointing, scoped `remat1` & Checkmate MILP |
| 41 | `koggeStoneAffineScan`, `grad` | `janus-example-ssm-parallel-scan` | `Janus.Examples.SSMParallelScan` | 4-channel selective State-Space Model (S4/Mamba recurrence) trained via parallel affine prefix scan |
| 42 | Custom HKD `Monoid` (`FinanceState Expr`), `koggeStoneScan`, `window1DTab`, `grad` | `janus-example-prefix-scan-finance` | `Janus.Examples.PrefixScanFinance` | Single-pass parallel financial time-series wealth, max drawdown, EWMA vol, soft-max loss, rolling Sharpe & weight sensitivities |
| 43 | `jvpScalar`, `hessian`, `nthDeriv`, `erfT`, `lgammaT`/`digammaT`/`trigammaT`/`tetragammaT` | `janus-example-taylor-sensitivity` | `Janus.Examples.TaylorSensitivity` | Higher-order Black–Scholes Greeks (Delta/Gamma/Vega/Vanna/Speed) & polygamma cumulant ladder |

### Group D — Stateful `TensorST`, Parallel `AccumM` & Algebraic Scatters

| # | Primary Janus APIs | Executable | Library Module | Description |
|---|---|---|---|---|
| 44 | `runIterate`, 9-point periodic stencil, `writePNGViridis` | `janus-example-reaction-diffusion` | `Janus.Examples.ReactionDiffusion` | 2D Gray–Scott reaction-diffusion Turing pattern morphogenesis |
| 45 | `runIterate`, `foldTabIxWith`, `dot`, 5-point stencil | `janus-example-conjugate-gradient-pde` | `Janus.Examples.ConjugateGradientPDE` | Functional matrix-free Conjugate Gradient solver for 2D screened Poisson PDE |
| 46 | `AccumM` (`parForAccum`), `scatterAdd`, `scatter` (`MaxT`), `PRNG`, `grad` | `janus-example-histogram-kde` | `Janus.Examples.HistogramKDE` | Mass-conserving 2D Cloud-in-Cell particle deposition, peak-speed scatter & differentiable LOO KDE |
| 47 | `logSumExpIx`, `argmaxIx`, `runIterateWithCtx` | `janus-example-kmeans-em` | `Janus.Examples.KMeansEM` | Full-covariance 2D Gaussian Mixture Model EM with strict log-likelihood monotonicity verification |

### Group E — Scientific Computing, Statistics, Control & Inverse PDE

| # | Primary Janus APIs | Executable | Library Module | Description |
|---|---|---|---|---|
| 48 | `lgammaT`, `digammaT`, `trigammaT`, `PRNG`, `grad` | `janus-example-bayesian-vi` | `Janus.Examples.BayesianVI` | Full-rank Cholesky ADVI maximizing ELBO on a Gamma–Poisson model verified vs exact conjugate moments |
| 49 | `choleskySolveMat`, `matmul`, `runIterateWithCtx`, `grad` | `janus-example-lqr-control` | `Janus.Examples.LQRControl` | Finite-horizon cart-pole LQR Riccati recursion, Bellman-vs-rollout identity & cost-weight AD |
| 50 | `logSumExpIx`, `runIterateWithCtx`, `grad` | `janus-example-optimal-transport` | `Janus.Examples.OptimalTransport` | Log-domain Sinkhorn–Knopp Optimal Transport & differentiable Sinkhorn divergence gradient flow |
| 51 | `Complex Double`, `conjT`, `magSqT`, `matmul`, `grad` | `janus-example-fft-conv-deblur` | `Janus.Examples.FFTConvDeblur` | 2D complex separable DFT/IDFT, Parseval check, Fourier Wiener deconvolution & AD TV deblurring |
| 52 | `choleskySolveMat`, `choleskySolve`, `grad`, `hvp` | `janus-example-heat-inverse` | `Janus.Examples.HeatInverse` | 1D backward-Euler inverse heat conduction reconstructing initial temperature via Tikhonov AD + HVP |
