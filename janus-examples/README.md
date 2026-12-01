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
# Build the main library, all 23 example executables, and test suites
cabal build all

# Run the janus-examples common infrastructure tests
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
- `--cache-dir DIR`: Directory for Janus compiled C shared-object cache (default: `<tmp>/janus-examples-cache`).
- `--backend c|io|cuda`: Execution backend (`c` = Argobots/GCC, `io` = Haskell IO reference, `cuda` = CPU CUDA simulator; default: `c`).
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
