# Studio Reverse AD Benchmark Comparison (Issue #34)

Reproducible binary64 comparison of correctness, setup/compile cost, steady-state latency, and isolated memory across **FastHs**, **CppAD**, **GHC + horde-ad**, and **JAX CPU (64-bit)**.

> **Historical series preserved separately:** The prior CppAD and ADOL-C Rosenbrock gradient + H*v results remain untouched in [`reverse.csv`](reverse.csv) and [`reverse.json`](reverse.json).

## Environment, Pinning, and Thread Budget

- **Host CPU**: 13th Gen Intel(R) Core(TM) i7-13700 (20 logical CPUs)
- **Kernel / OS**: `6.18.58.1-microsoft-standard-WSL2` (WSL2: `True`)
- **CPU affinity / thread budget**: pinned to core `5`, single-threaded (`1` thread across OpenMP, BLAS, XLA Eigen, GHC RTS `-N1`, and FastHs serial execution)
- **Rounds / warm-up / order seed**: `15` measured rounds per supported case after `3` warm-up evaluations per isolated process; runner order randomized per round with seed `20260034`
- **Mode**: `full`

### Pinned Toolchains and Flags

| Runner | Library / Mechanism | Toolchain & Flags |
|---|---|---|
| `FastHs` | Numeric.Reverse + Numeric.AutoDiff (`explicit_scalar_tape_and_dual`) | `bin/fhs --allow-io --legacy-regions -O2 -march=native --recursion-limit=1024` |
| `FastHs/Expr` | Numeric.Reverse.compileFunction + Data.Tensor (`traced_scalar_tape`) | `bin/fhs --allow-io --legacy-regions -O2 -march=native --recursion-limit=1024` |
| `CppAD/Clang` | CppAD 2024.00.00.4 (`traced_optimized_scalar_tape`) | `clang++ -std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG -DUSE_CPPAD` |
| `CppAD/GCC` | CppAD 2024.00.00.4 (`traced_optimized_scalar_tape`) | `g++ -std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG -DUSE_CPPAD` |
| `HordeAd/GHC` | horde-ad 0.3.0.0 + ox-arrays (`compiled_symbolic_ast_artifact`) | `ghc 9.12.4 -O2 -fexpose-all-unfoldings -fspecialise-aggressively -fdicts-cheap -flate-dmd-anal -rtsopts -threaded -with-rtsopts=-N1 -T` |
| `JAX/CPU` | jax 0.8.3 + jaxlib 0.8.3 (x64, CPU) (`traced_xla_generated_kernel`) | `jax_enable_x64=True JAX_PLATFORMS=cpu XLA_FLAGS='--xla_cpu_multi_thread_eigen=false intra_op_parallelism_threads=1'` |

## Workload Specifications and Verification Tolerances

| Workload | Shapes | Differentiated Args | Non-Diff Args | Outputs | Tolerance (`rtol`, `atol`) |
|---|---|---|---|---|---|
| `rosenbrock_grad` (Historical Studio reverse AD benchmark) | 256, 2048, 8192 | `x` | `none` | [value (scalar), grad_x ([n])] | `1e-12`, `1e-12` |
| `least_squares_grad` (Issue #29) | 32x24x16, 64x32x16 | `W, b` | `A, Y` | [loss (scalar), grad_W ([k, p] row-major), grad_b ([p])] | `1e-12`, `1e-12` |
| `tensor_jvp` (Issue #30) | 16x12x8, 32x24x16 | `W, b` | `X` | [Z ([m, p] row-major), dZ ([m, p] row-major)] | `1e-12`, `1e-12` |
| `tensor_vjp` (Issue #30) | 16x12x8, 32x24x16 | `W, b` | `X` | [Z ([m, p] row-major), bar_W ([k, p] row-major), bar_b ([p])] | `1e-12`, `1e-12` |

- **`rosenbrock_grad`**: `f(x) = sum_{i=0}^{n-2} (100*(x[i+1] - x[i]^2)^2 + (1 - x[i])^2)`. Reduction order: Canonical left-to-right index order i=0..n-2; XLA/horde-ad array sum may reassociate.
- **`least_squares_grad`**: `R = A @ W + broadcast(b, [m, p]) - Y; L(W, b; A, Y) = (1 / (2*m*p)) * sum_{i,j} R[i,j]^2`. Reduction order: Matmul inner index t=0..k-1; squared-residual sum row-major i=0..m-1, j=0..p-1; bias gradient sum over i=0..m-1.
- **`tensor_jvp`**: `F(W, b; X) = tanh(X @ W + broadcast(b, [m, p])); dZ = J_{W,b} F(W, b; X) . (dW, db)`. Reduction order: Matmul inner index t=0..k-1; elementwise tanh.
- **`tensor_vjp`**: `F(W, b; X) = tanh(X @ W + broadcast(b, [m, p])); (bar_W, bar_b) = (J_{W,b} F)^T . cotZ`. Reduction order: Matmul inner index t=0..k-1; pullback sums over i=0..m-1.

## Correctness, Adjoint Identity, and Small Explicit Jacobian Validation

Every measured execution checks all returned outputs for finiteness (`NaN`/`Inf` rejected) and verifies them against an independent exact rational (`fractions.Fraction`) or analytic binary64 reference before accepting timing results.

### Adjoint Identity (`<cotZ, JVP(dW, db)> == <bar_W, dW> + <bar_b, db>`)

| Runner | Shape | JVP / VJP Mode | `lhs` | `rhs` | Abs Err | Rel Err |
|---|---|---|---:|---:|---:|---:|
| `FastHs` | `3x4x2` | `supported` / `fallback` | `0.147614716953` | `0.147614716953` | `0.00e+00` | `0.00e+00` |
| `FastHs` | `16x12x8` | `supported` / `fallback` | `-3.63735349135` | `-3.63735349135` | `8.88e-16` | `2.44e-16` |
| `FastHs` | `32x24x16` | `supported` / `fallback` | `-0.185218727894` | `-0.185218727894` | `2.22e-16` | `1.20e-15` |
| `CppAD/Clang` | `3x4x2` | `supported` / `supported` | `0.147614716953` | `0.147614716953` | `5.55e-17` | `3.76e-16` |
| `CppAD/Clang` | `16x12x8` | `supported` / `supported` | `-3.63735349135` | `-3.63735349135` | `1.33e-15` | `3.66e-16` |
| `CppAD/Clang` | `32x24x16` | `supported` / `supported` | `-0.185218727894` | `-0.185218727894` | `1.36e-15` | `7.34e-15` |
| `CppAD/GCC` | `3x4x2` | `supported` / `supported` | `0.147614716953` | `0.147614716953` | `5.55e-17` | `3.76e-16` |
| `CppAD/GCC` | `16x12x8` | `supported` / `supported` | `-3.63735349135` | `-3.63735349135` | `1.33e-15` | `3.66e-16` |
| `CppAD/GCC` | `32x24x16` | `supported` / `supported` | `-0.185218727894` | `-0.185218727894` | `1.36e-15` | `7.34e-15` |
| `HordeAd/GHC` | `3x4x2` | `supported` / `supported` | `0.147614716953` | `0.147614716953` | `0.00e+00` | `0.00e+00` |
| `HordeAd/GHC` | `16x12x8` | `supported` / `supported` | `-3.63735349135` | `-3.63735349135` | `8.88e-16` | `2.44e-16` |
| `HordeAd/GHC` | `32x24x16` | `supported` / `supported` | `-0.185218727894` | `-0.185218727894` | `9.71e-16` | `5.24e-15` |
| `JAX/CPU` | `3x4x2` | `supported` / `supported` | `0.147614716953` | `0.147614716953` | `0.00e+00` | `0.00e+00` |
| `JAX/CPU` | `16x12x8` | `supported` / `supported` | `-3.63735349135` | `-3.63735349135` | `3.11e-15` | `8.55e-16` |
| `JAX/CPU` | `32x24x16` | `supported` / `supported` | `-0.185218727894` | `-0.185218727894` | `5.55e-17` | `3.00e-16` |

### Small Explicit Jacobian (`3x4x2`, 6x10 matrix)

| Runner | Status | JVP vs Analytic (max abs) | VJP vs Analytic (max abs) | JVP vs VJP (max abs) |
|---|---|---:|---:|---:|
| `FastHs` | `passed` (`supported`/`fallback`) | `1.11e-16` | `1.11e-16` | `0.00e+00` |
| `FastHs/Expr` | `unsupported` | — | — | — |
| `CppAD/Clang` | `passed` (`supported`/`supported`) | `5.55e-17` | `0.00e+00` | `5.55e-17` |
| `CppAD/GCC` | `passed` (`supported`/`supported`) | `5.55e-17` | `0.00e+00` | `5.55e-17` |
| `HordeAd/GHC` | `passed` (`supported`/`supported`) | `0.00e+00` | `0.00e+00` | `0.00e+00` |
| `JAX/CPU` | `passed` (`supported`/`supported`) | `1.11e-16` | `1.11e-16` | `1.11e-16` |

## Steady-State Warmed Latency (Median +/- MAD per Evaluation)

Matched speedup compares `FastHs` only against **matched** peers (`matched=True`). Fallback and unsupported cases are reported separately and excluded from speedup claims.

| Workload | Size | `FastHs` | `FastHs/Expr` | `CppAD/Clang` | `CppAD/GCC` | `HordeAd/GHC` | `JAX/CPU` | Best Matched Peer | FastHs vs Best Peer |
|---|---|---:|---:|---:|---:|---:|---:|---|---:|
| `rosenbrock_grad` | `256` | 10.02 us +/- 0.41 us | 9.64 us +/- 0.29 us | 10.64 us +/- 0.40 us | 11.94 us +/- 0.44 us | 93.42 us +/- 5.38 us | 20.02 us +/- 1.14 us | `CppAD/Clang` (10.64 us) | 1.06x |
| `rosenbrock_grad` | `2048` | 84.76 us +/- 7.33 us | 80.98 us +/- 2.60 us | 84.81 us +/- 2.11 us | 94.37 us +/- 3.14 us | 216.45 us +/- 21.07 us | 26.90 us +/- 1.59 us | `JAX/CPU` (26.90 us) | 0.32x (FastHs slower) |
| `rosenbrock_grad` | `8192` | 330.20 us +/- 21.90 us | 315.18 us +/- 6.98 us | 343.76 us +/- 6.32 us | 376.73 us +/- 15.91 us | 506.55 us +/- 26.82 us | 40.31 us +/- 1.31 us | `JAX/CPU` (40.31 us) | 0.12x (FastHs slower) |
| `least_squares_grad` | `32x24x16` | 137.24 us +/- 4.45 us | 307.53 us +/- 8.84 us | 102.22 us +/- 3.37 us | 96.11 us +/- 3.02 us | 141.09 us +/- 10.06 us | 27.89 us +/- 0.76 us | `JAX/CPU` (27.89 us) | 0.20x (FastHs slower) |
| `least_squares_grad` | `64x32x16` | 354.03 us +/- 15.44 us | 850.56 us +/- 29.17 us | 241.99 us +/- 4.29 us | 250.42 us +/- 7.36 us | 169.56 us +/- 12.86 us | 36.90 us +/- 1.09 us | `JAX/CPU` (36.90 us) | 0.10x (FastHs slower) |
| `tensor_jvp` | `16x12x8` | 4.75 us +/- 0.10 us | unsupported | 18.30 us +/- 0.78 us | 17.42 us +/- 0.34 us | 92.59 us +/- 6.00 us | 22.61 us +/- 1.05 us | `CppAD/GCC` (17.42 us) | 3.67x |
| `tensor_jvp` | `32x24x16` | 27.08 us +/- 0.66 us | unsupported | 117.70 us +/- 6.62 us | 113.95 us +/- 3.63 us | 132.68 us +/- 7.06 us | 28.00 us +/- 1.74 us | `JAX/CPU` (28.00 us) | 1.03x |
| `tensor_vjp` | `16x12x8` | 45.27 us +/- 1.36 us *(fallback)* | unsupported | 15.22 us +/- 1.47 us | 17.14 us +/- 0.82 us | 98.01 us +/- 5.40 us | 24.73 us +/- 1.04 us | excluded (unmatched) | excluded |
| `tensor_vjp` | `32x24x16` | 312.76 us +/- 29.32 us *(fallback)* | unsupported | 107.54 us +/- 3.28 us | 105.05 us +/- 4.57 us | 134.82 us +/- 5.31 us | 31.75 us +/- 0.89 us | excluded (unmatched) | excluded |

## Setup, Tracing/Compilation, and First Execution Cost (Median +/- MAD)

| Workload | Size | Runner | Mechanism | Cold Setup | Trace / Compile | First Execution | Warmed Eval |
|---|---|---|---|---:|---:|---:|---:|
| `rosenbrock_grad` | `256` | `FastHs` | `explicit_scalar_tape` | 1.73 us +/- 0.06 us | 77.22 us +/- 3.62 us | 19.43 us +/- 1.06 us | 10.02 us +/- 0.41 us |
| `rosenbrock_grad` | `256` | `FastHs/Expr` | `traced_scalar_tape` | 1.73 us +/- 0.08 us | 444.28 us +/- 22.95 us | 21.15 us +/- 1.26 us | 9.64 us +/- 0.29 us |
| `rosenbrock_grad` | `256` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 1.58 us +/- 0.21 us | 279.92 us +/- 14.57 us | 17.15 us +/- 0.51 us | 10.64 us +/- 0.40 us |
| `rosenbrock_grad` | `256` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 1.06 us +/- 0.10 us | 292.50 us +/- 16.05 us | 18.64 us +/- 1.71 us | 11.94 us +/- 0.44 us |
| `rosenbrock_grad` | `256` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 46.20 us +/- 6.25 us | 524.07 us +/- 70.40 us | 199.27 us +/- 24.33 us | 93.42 us +/- 5.38 us |
| `rosenbrock_grad` | `256` | `JAX/CPU` | `traced_xla_generated_kernel` | 1.86 ms +/- 152.01 us | 186.95 ms +/- 5.43 ms | 638.35 us +/- 35.69 us | 20.02 us +/- 1.14 us |
| `rosenbrock_grad` | `2048` | `FastHs` | `explicit_scalar_tape` | 9.38 us +/- 0.29 us | 674.96 us +/- 53.96 us | 165.79 us +/- 14.99 us | 84.76 us +/- 7.33 us |
| `rosenbrock_grad` | `2048` | `FastHs/Expr` | `traced_scalar_tape` | 9.55 us +/- 0.40 us | 5.28 ms +/- 696.09 us | 168.67 us +/- 7.56 us | 80.98 us +/- 2.60 us |
| `rosenbrock_grad` | `2048` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 8.70 us +/- 0.75 us | 1.35 ms +/- 41.48 us | 97.13 us +/- 3.03 us | 84.81 us +/- 2.11 us |
| `rosenbrock_grad` | `2048` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 9.26 us +/- 0.69 us | 1.45 ms +/- 39.33 us | 100.33 us +/- 2.85 us | 94.37 us +/- 3.14 us |
| `rosenbrock_grad` | `2048` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 53.92 us +/- 3.92 us | 469.68 us +/- 31.79 us | 330.49 us +/- 19.57 us | 216.45 us +/- 21.07 us |
| `rosenbrock_grad` | `2048` | `JAX/CPU` | `traced_xla_generated_kernel` | 1.76 ms +/- 130.06 us | 209.81 ms +/- 7.08 ms | 690.49 us +/- 37.42 us | 26.90 us +/- 1.59 us |
| `rosenbrock_grad` | `8192` | `FastHs` | `explicit_scalar_tape` | 38.45 us +/- 1.13 us | 3.26 ms +/- 158.68 us | 701.14 us +/- 43.75 us | 330.20 us +/- 21.90 us |
| `rosenbrock_grad` | `8192` | `FastHs/Expr` | `traced_scalar_tape` | 37.74 us +/- 0.60 us | 23.73 ms +/- 1.77 ms | 646.11 us +/- 29.44 us | 315.18 us +/- 6.98 us |
| `rosenbrock_grad` | `8192` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 28.26 us +/- 4.04 us | 6.01 ms +/- 197.25 us | 405.85 us +/- 22.46 us | 343.76 us +/- 6.32 us |
| `rosenbrock_grad` | `8192` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 32.07 us +/- 1.23 us | 6.63 ms +/- 346.96 us | 426.82 us +/- 14.43 us | 376.73 us +/- 15.91 us |
| `rosenbrock_grad` | `8192` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 92.87 us +/- 2.93 us | 471.10 us +/- 16.31 us | 827.23 us +/- 41.79 us | 506.55 us +/- 26.82 us |
| `rosenbrock_grad` | `8192` | `JAX/CPU` | `traced_xla_generated_kernel` | 1.94 ms +/- 123.08 us | 201.23 ms +/- 5.23 ms | 742.87 us +/- 23.38 us | 40.31 us +/- 1.31 us |
| `least_squares_grad` | `32x24x16` | `FastHs` | `explicit_scalar_tape` | 5.71 us +/- 0.17 us | 906.00 us +/- 72.73 us | 258.09 us +/- 13.88 us | 137.24 us +/- 4.45 us |
| `least_squares_grad` | `32x24x16` | `FastHs/Expr` | `traced_scalar_tape` | 6.06 us +/- 0.35 us | 14.51 ms +/- 803.56 us | 558.61 us +/- 22.91 us | 307.53 us +/- 8.84 us |
| `least_squares_grad` | `32x24x16` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 10.19 us +/- 0.81 us | 1.95 ms +/- 60.75 us | 115.56 us +/- 7.53 us | 102.22 us +/- 3.37 us |
| `least_squares_grad` | `32x24x16` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 10.94 us +/- 0.43 us | 2.02 ms +/- 119.10 us | 104.46 us +/- 4.07 us | 96.11 us +/- 3.02 us |
| `least_squares_grad` | `32x24x16` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 73.69 us +/- 6.72 us | 674.15 us +/- 40.29 us | 226.62 us +/- 19.91 us | 141.09 us +/- 10.06 us |
| `least_squares_grad` | `32x24x16` | `JAX/CPU` | `traced_xla_generated_kernel` | 5.27 ms +/- 91.88 us | 223.51 ms +/- 5.93 ms | 831.21 us +/- 38.23 us | 27.89 us +/- 0.76 us |
| `least_squares_grad` | `64x32x16` | `FastHs` | `explicit_scalar_tape` | 10.58 us +/- 0.47 us | 2.59 ms +/- 158.44 us | 667.70 us +/- 25.61 us | 354.03 us +/- 15.44 us |
| `least_squares_grad` | `64x32x16` | `FastHs/Expr` | `traced_scalar_tape` | 10.38 us +/- 0.41 us | 39.09 ms +/- 1.59 ms | 1.59 ms +/- 112.81 us | 850.56 us +/- 29.17 us |
| `least_squares_grad` | `64x32x16` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 21.45 us +/- 1.28 us | 5.18 ms +/- 301.02 us | 276.58 us +/- 15.71 us | 241.99 us +/- 4.29 us |
| `least_squares_grad` | `64x32x16` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 23.39 us +/- 1.03 us | 5.33 ms +/- 228.37 us | 262.69 us +/- 11.13 us | 250.42 us +/- 7.36 us |
| `least_squares_grad` | `64x32x16` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 94.95 us +/- 5.98 us | 638.15 us +/- 30.71 us | 248.70 us +/- 17.46 us | 169.56 us +/- 12.86 us |
| `least_squares_grad` | `64x32x16` | `JAX/CPU` | `traced_xla_generated_kernel` | 8.95 ms +/- 291.53 us | 263.78 ms +/- 12.91 ms | 831.88 us +/- 31.50 us | 36.90 us +/- 1.09 us |
| `tensor_jvp` | `16x12x8` | `FastHs` | `scalar_dual_forward` | 1.76 us +/- 0.06 us | 0.00 us +/- 0.00 us | 6.85 us +/- 0.24 us | 4.75 us +/- 0.10 us |
| `tensor_jvp` | `16x12x8` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 4.11 us +/- 0.51 us | 320.78 us +/- 15.64 us | 30.21 us +/- 1.82 us | 18.30 us +/- 0.78 us |
| `tensor_jvp` | `16x12x8` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 3.65 us +/- 0.17 us | 362.68 us +/- 15.05 us | 23.37 us +/- 1.14 us | 17.42 us +/- 0.34 us |
| `tensor_jvp` | `16x12x8` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 68.87 us +/- 2.65 us | 521.62 us +/- 11.88 us | 175.86 us +/- 7.32 us | 92.59 us +/- 6.00 us |
| `tensor_jvp` | `16x12x8` | `JAX/CPU` | `traced_xla_generated_kernel` | 3.59 ms +/- 453.61 us | 196.02 ms +/- 6.57 ms | 759.87 us +/- 48.26 us | 22.61 us +/- 1.05 us |
| `tensor_jvp` | `32x24x16` | `FastHs` | `scalar_dual_forward` | 5.43 us +/- 0.13 us | 0.00 us +/- 0.00 us | 34.87 us +/- 1.75 us | 27.08 us +/- 0.66 us |
| `tensor_jvp` | `32x24x16` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 12.58 us +/- 0.79 us | 1.76 ms +/- 49.10 us | 137.20 us +/- 8.13 us | 117.70 us +/- 6.62 us |
| `tensor_jvp` | `32x24x16` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 14.13 us +/- 2.00 us | 1.96 ms +/- 121.14 us | 129.98 us +/- 5.79 us | 113.95 us +/- 3.63 us |
| `tensor_jvp` | `32x24x16` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 94.56 us +/- 7.70 us | 512.92 us +/- 22.56 us | 242.00 us +/- 16.02 us | 132.68 us +/- 7.06 us |
| `tensor_jvp` | `32x24x16` | `JAX/CPU` | `traced_xla_generated_kernel` | 6.14 ms +/- 195.56 us | 245.63 ms +/- 7.46 ms | 781.99 us +/- 24.68 us | 28.00 us +/- 1.74 us |
| `tensor_vjp` | `16x12x8` | `FastHs` | `scalar_inner_product_pullback_fallback` | 2.96 us +/- 0.09 us | 92.60 us +/- 6.02 us | 120.74 us +/- 6.09 us | 45.27 us +/- 1.36 us |
| `tensor_vjp` | `16x12x8` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 4.83 us +/- 0.52 us | 310.67 us +/- 8.67 us | 25.39 us +/- 1.35 us | 15.22 us +/- 1.47 us |
| `tensor_vjp` | `16x12x8` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 3.71 us +/- 0.14 us | 368.77 us +/- 19.27 us | 22.09 us +/- 1.00 us | 17.14 us +/- 0.82 us |
| `tensor_vjp` | `16x12x8` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 69.44 us +/- 3.03 us | 527.73 us +/- 25.65 us | 192.64 us +/- 14.07 us | 98.01 us +/- 5.40 us |
| `tensor_vjp` | `16x12x8` | `JAX/CPU` | `traced_xla_generated_kernel` | 2.98 ms +/- 124.56 us | 185.82 ms +/- 4.17 ms | 776.70 us +/- 26.85 us | 24.73 us +/- 1.04 us |
| `tensor_vjp` | `32x24x16` | `FastHs` | `scalar_inner_product_pullback_fallback` | 9.14 us +/- 0.41 us | 711.52 us +/- 45.21 us | 975.78 us +/- 71.87 us | 312.76 us +/- 29.32 us |
| `tensor_vjp` | `32x24x16` | `CppAD/Clang` | `traced_optimized_scalar_tape` | 12.57 us +/- 0.41 us | 1.82 ms +/- 61.34 us | 124.08 us +/- 6.37 us | 107.54 us +/- 3.28 us |
| `tensor_vjp` | `32x24x16` | `CppAD/GCC` | `traced_optimized_scalar_tape` | 13.59 us +/- 1.00 us | 1.88 ms +/- 54.24 us | 113.50 us +/- 4.69 us | 105.05 us +/- 4.57 us |
| `tensor_vjp` | `32x24x16` | `HordeAd/GHC` | `compiled_symbolic_ast_artifact` | 96.95 us +/- 8.00 us | 545.40 us +/- 32.40 us | 241.28 us +/- 9.51 us | 134.82 us +/- 5.31 us |
| `tensor_vjp` | `32x24x16` | `JAX/CPU` | `traced_xla_generated_kernel` | 6.06 ms +/- 148.19 us | 217.86 ms +/- 6.70 ms | 808.41 us +/- 51.78 us | 31.75 us +/- 0.89 us |

## Memory Usage: Isolated Peak Process RSS and Runtime Baselines

Peak RSS sampling method: /usr/bin/time -f %M (Linux wait4 rusage.ru_maxrss from minimal C parent to avoid Python fork RSS floor), cross-checked with /proc/self/status VmHWM where supported. Backend-specific allocation metrics are reported in a separate column/schema with their own units.

### Runtime Baselines (`--baseline`, empty startup)

| Runner | Baseline Peak RSS (KiB) | Baseline Peak RSS (MiB) | Baseline Wall Time |
|---|---:|---:|---:|
| `FastHs` | 1296 +/- 0 | 1.27 | 3.09 ms |
| `FastHs/Expr` | 1292 +/- 4 | 1.26 | 2.57 ms |
| `CppAD/Clang` | 4124 +/- 20 | 4.03 | 4.98 ms |
| `CppAD/GCC` | 4064 +/- 0 | 3.97 | 3.54 ms |
| `HordeAd/GHC` | 5608 +/- 4 | 5.48 | 4.34 ms |
| `JAX/CPU` | 177852 +/- 60 | 173.68 | 539.26 ms |

### Workload Peak RSS (KiB, median +/- MAD, and Delta above Baseline)

| Workload | Size | Runner | Peak RSS (KiB) | Delta vs Baseline (KiB) | Backend-Specific Metrics (Separate Units) |
|---|---|---|---:|---:|---|
| `rosenbrock_grad` | `256` | `FastHs` | 1616 +/- 0 | +320 | `region_eval_bytes=38904, region_setup_bytes=218848, tape_nodes=2299` |
| `rosenbrock_grad` | `256` | `FastHs/Expr` | 2736 +/- 0 | +1444 | `region_eval_bytes=38904, region_setup_bytes=1362088, tape_nodes=2299` |
| `rosenbrock_grad` | `256` | `CppAD/Clang` | 4768 +/- 40 | +644 | `cppad_size_op=1789, cppad_size_var=1788, cppad_tape_bytes=30437, glibc_heap_bytes=90272` |
| `rosenbrock_grad` | `256` | `CppAD/GCC` | 4708 +/- 36 | +644 | `cppad_size_op=1789, cppad_size_var=1788, cppad_tape_bytes=30437, glibc_heap_bytes=90272` |
| `rosenbrock_grad` | `256` | `HordeAd/GHC` | 22672 +/- 12 | +17064 | `ghc_allocated_bytes=12521184, ghc_gcs=4, ghc_max_live_bytes=58416, ghc_max_mem_in_use_bytes=7340032` |
| `rosenbrock_grad` | `256` | `JAX/CPU` | 204584 +/- 156 | +26732 | `python_tracemalloc_peak_bytes=2005725, xla_argument_bytes=2048, xla_generated_code_bytes=0, xla_output_bytes=2072, xla_temp_bytes=2112` |
| `rosenbrock_grad` | `2048` | `FastHs` | 3376 +/- 0 | +2080 | `region_eval_bytes=311288, region_setup_bytes=1752800, tape_nodes=18427` |
| `rosenbrock_grad` | `2048` | `FastHs/Expr` | 11216 +/- 0 | +9924 | `region_eval_bytes=311288, region_setup_bytes=9777320, tape_nodes=18427` |
| `rosenbrock_grad` | `2048` | `CppAD/Clang` | 5332 +/- 20 | +1208 | `cppad_size_op=14333, cppad_size_var=14332, cppad_tape_bytes=243685, glibc_heap_bytes=104464` |
| `rosenbrock_grad` | `2048` | `CppAD/GCC` | 5300 +/- 12 | +1236 | `cppad_size_op=14333, cppad_size_var=14332, cppad_tape_bytes=243685, glibc_heap_bytes=104464` |
| `rosenbrock_grad` | `2048` | `HordeAd/GHC` | 25864 +/- 20 | +20256 | `ghc_allocated_bytes=12961232, ghc_gcs=3, ghc_max_live_bytes=138496, ghc_max_mem_in_use_bytes=11534336` |
| `rosenbrock_grad` | `2048` | `JAX/CPU` | 207892 +/- 112 | +30040 | `python_tracemalloc_peak_bytes=2008765, xla_argument_bytes=16384, xla_generated_code_bytes=0, xla_output_bytes=16408, xla_temp_bytes=16888` |
| `rosenbrock_grad` | `8192` | `FastHs` | 9456 +/- 0 | +8160 | `region_eval_bytes=1245176, region_setup_bytes=7012064, tape_nodes=73723` |
| `rosenbrock_grad` | `8192` | `FastHs/Expr` | 40336 +/- 0 | +39044 | `region_eval_bytes=1245176, region_setup_bytes=38629544, tape_nodes=73723` |
| `rosenbrock_grad` | `8192` | `CppAD/Clang` | 8280 +/- 20 | +4156 | `cppad_size_op=57341, cppad_size_var=57340, cppad_tape_bytes=974821, glibc_heap_bytes=153616` |
| `rosenbrock_grad` | `8192` | `CppAD/GCC` | 8392 +/- 0 | +4328 | `cppad_size_op=57341, cppad_size_var=57340, cppad_tape_bytes=974821, glibc_heap_bytes=153616` |
| `rosenbrock_grad` | `8192` | `HordeAd/GHC` | 25420 +/- 16 | +19812 | `ghc_allocated_bytes=19764712, ghc_gcs=5, ghc_max_live_bytes=319104, ghc_max_mem_in_use_bytes=11534336` |
| `rosenbrock_grad` | `8192` | `JAX/CPU` | 208568 +/- 220 | +30716 | `python_tracemalloc_peak_bytes=2058076, xla_argument_bytes=65536, xla_generated_code_bytes=0, xla_output_bytes=65560, xla_temp_bytes=67576` |
| `least_squares_grad` | `32x24x16` | `FastHs` | 3696 +/- 0 | +2400 | `region_eval_bytes=447960, region_setup_bytes=2038512, tape_nodes=27793` |
| `least_squares_grad` | `32x24x16` | `FastHs/Expr` | 24172 +/- 4 | +22880 | `region_eval_bytes=841352, region_setup_bytes=22460344, tape_nodes=52380` |
| `least_squares_grad` | `32x24x16` | `CppAD/Clang` | 5816 +/- 24 | +1692 | `cppad_size_op=13716, cppad_size_var=13715, cppad_tape_bytes=311403, glibc_heap_bytes=93536` |
| `least_squares_grad` | `32x24x16` | `CppAD/GCC` | 5796 +/- 28 | +1732 | `cppad_size_op=13716, cppad_size_var=13715, cppad_tape_bytes=311403, glibc_heap_bytes=93536` |
| `least_squares_grad` | `32x24x16` | `HordeAd/GHC` | 19828 +/- 8 | +14220 | `ghc_allocated_bytes=3166704, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=7340032` |
| `least_squares_grad` | `32x24x16` | `JAX/CPU` | 206576 +/- 784 | +28724 | `python_tracemalloc_peak_bytes=2027381, xla_argument_bytes=13440, xla_generated_code_bytes=0, xla_output_bytes=3232, xla_temp_bytes=4096` |
| `least_squares_grad` | `64x32x16` | `FastHs` | 7696 +/- 0 | +6400 | `region_eval_bytes=1159640, region_setup_bytes=5281520, tape_nodes=72209` |
| `least_squares_grad` | `64x32x16` | `FastHs/Expr` | 61296 +/- 0 | +60004 | `region_eval_bytes=2292168, region_setup_bytes=59100928, tape_nodes=142992` |
| `least_squares_grad` | `64x32x16` | `CppAD/Clang` | 8132 +/- 16 | +4008 | `cppad_size_op=35348, cppad_size_var=35347, cppad_tape_bytes=799467, glibc_heap_bytes=94768` |
| `least_squares_grad` | `64x32x16` | `CppAD/GCC` | 8144 +/- 40 | +4080 | `cppad_size_op=35348, cppad_size_var=35347, cppad_tape_bytes=799467, glibc_heap_bytes=94768` |
| `least_squares_grad` | `64x32x16` | `HordeAd/GHC` | 19860 +/- 8 | +14252 | `ghc_allocated_bytes=2687616, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=7340032` |
| `least_squares_grad` | `64x32x16` | `JAX/CPU` | 210664 +/- 100 | +32812 | `python_tracemalloc_peak_bytes=2014499, xla_argument_bytes=28800, xla_generated_code_bytes=0, xla_output_bytes=4256, xla_temp_bytes=16384` |
| `tensor_jvp` | `16x12x8` | `FastHs` | 1296 +/- 0 | +0 | `region_eval_bytes=5880, region_setup_bytes=4296, tape_nodes=0` |
| `tensor_jvp` | `16x12x8` | `CppAD/Clang` | 5160 +/- 20 | +1036 | `cppad_size_op=1898, cppad_size_var=2025, cppad_tape_bytes=59536, glibc_heap_bytes=99328` |
| `tensor_jvp` | `16x12x8` | `CppAD/GCC` | 5072 +/- 68 | +1008 | `cppad_size_op=1898, cppad_size_var=2025, cppad_tape_bytes=59536, glibc_heap_bytes=99328` |
| `tensor_jvp` | `16x12x8` | `HordeAd/GHC` | 18280 +/- 40 | +12672 | `ghc_allocated_bytes=3936760, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=6291456` |
| `tensor_jvp` | `16x12x8` | `JAX/CPU` | 202236 +/- 216 | +24384 | `python_tracemalloc_peak_bytes=1914742, xla_argument_bytes=3200, xla_generated_code_bytes=0, xla_output_bytes=2064, xla_temp_bytes=1024` |
| `tensor_jvp` | `32x24x16` | `FastHs` | 1456 +/- 0 | +160 | `region_eval_bytes=22904, region_setup_bytes=16712, tape_nodes=0` |
| `tensor_jvp` | `32x24x16` | `CppAD/Clang` | 5680 +/- 28 | +1556 | `cppad_size_op=13714, cppad_size_var=14225, cppad_tape_bytes=415928, glibc_heap_bytes=101888` |
| `tensor_jvp` | `32x24x16` | `CppAD/GCC` | 5640 +/- 24 | +1576 | `cppad_size_op=13714, cppad_size_var=14225, cppad_tape_bytes=415928, glibc_heap_bytes=101888` |
| `tensor_jvp` | `32x24x16` | `HordeAd/GHC` | 19576 +/- 52 | +13968 | `ghc_allocated_bytes=3130320, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=7340032` |
| `tensor_jvp` | `32x24x16` | `JAX/CPU` | 202956 +/- 604 | +25104 | `python_tracemalloc_peak_bytes=1915251, xla_argument_bytes=12544, xla_generated_code_bytes=0, xla_output_bytes=8208, xla_temp_bytes=4096` |
| `tensor_vjp` | `16x12x8` | `FastHs` | 1936 +/- 0 | +640 | `region_eval_bytes=323480, region_setup_bytes=258904, tape_nodes=3879` |
| `tensor_vjp` | `16x12x8` | `CppAD/Clang` | 5124 +/- 36 | +1000 | `cppad_size_op=1898, cppad_size_var=2025, cppad_tape_bytes=43336, glibc_heap_bytes=99792` |
| `tensor_vjp` | `16x12x8` | `CppAD/GCC` | 5012 +/- 80 | +948 | `cppad_size_op=1898, cppad_size_var=2025, cppad_tape_bytes=43336, glibc_heap_bytes=99792` |
| `tensor_vjp` | `16x12x8` | `HordeAd/GHC` | 18316 +/- 40 | +12708 | `ghc_allocated_bytes=4089056, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=6291456` |
| `tensor_vjp` | `16x12x8` | `JAX/CPU` | 204308 +/- 116 | +26456 | `python_tracemalloc_peak_bytes=1950364, xla_argument_bytes=3392, xla_generated_code_bytes=0, xla_output_bytes=1880, xla_temp_bytes=1024` |
| `tensor_vjp` | `32x24x16` | `FastHs` | 5296 +/- 0 | +4000 | `region_eval_bytes=2274520, region_setup_bytes=1819672, tape_nodes=27791` |
| `tensor_vjp` | `32x24x16` | `CppAD/Clang` | 5648 +/- 56 | +1524 | `cppad_size_op=13714, cppad_size_var=14225, cppad_tape_bytes=302128, glibc_heap_bytes=100992` |
| `tensor_vjp` | `32x24x16` | `CppAD/GCC` | 5644 +/- 20 | +1580 | `cppad_size_op=13714, cppad_size_var=14225, cppad_tape_bytes=302128, glibc_heap_bytes=100992` |
| `tensor_vjp` | `32x24x16` | `HordeAd/GHC` | 18940 +/- 40 | +13332 | `ghc_allocated_bytes=2276848, ghc_gcs=1, ghc_max_live_bytes=0, ghc_max_mem_in_use_bytes=6291456` |
| `tensor_vjp` | `32x24x16` | `JAX/CPU` | 204996 +/- 112 | +27144 | `python_tracemalloc_peak_bytes=1952672, xla_argument_bytes=13440, xla_generated_code_bytes=0, xla_output_bytes=7320, xla_temp_bytes=4096` |

### Backend-Specific Allocation Metric Definitions

- **`FastHs`**: System.Region.remainingRegionBytes (allocation-free region watermark delta inside withRegion). Fields: `region_setup_bytes` (bytes), `region_eval_bytes` (bytes), `tape_nodes` (nodes).
- **`FastHs/Expr`**: System.Region.remainingRegionBytes (allocation-free region watermark delta inside withRegion). Fields: `region_setup_bytes` (bytes), `region_eval_bytes` (bytes), `tape_nodes` (nodes).
- **`CppAD/Clang`**: CppAD::ADFun::Memory()/size_op()/size_var() + glibc mallinfo2().uordblks. Fields: `cppad_tape_bytes` (bytes), `cppad_size_op` (ops), `cppad_size_var` (vars), `glibc_heap_bytes` (bytes).
- **`CppAD/GCC`**: CppAD::ADFun::Memory()/size_op()/size_var() + glibc mallinfo2().uordblks. Fields: `cppad_tape_bytes` (bytes), `cppad_size_op` (ops), `cppad_size_var` (vars), `glibc_heap_bytes` (bytes).
- **`HordeAd/GHC`**: GHC.Stats.getRTSStats (+RTS -T) cumulative allocation, max_live_bytes, max_mem_in_use_bytes, gcs. Fields: `ghc_allocated_bytes` (bytes), `ghc_max_live_bytes` (bytes), `ghc_max_mem_in_use_bytes` (bytes), `ghc_gcs` (count).
- **`JAX/CPU`**: Compiled.memory_analysis() (XLA static buffer analysis) + Python tracemalloc.get_traced_memory() peak. Fields: `xla_temp_bytes` (bytes), `xla_argument_bytes` (bytes), `xla_output_bytes` (bytes), `xla_generated_code_bytes` (bytes), `python_tracemalloc_peak_bytes` (bytes).

## Unsupported Cases, Fallbacks, and Limitations

### Excluded Fallback and Unsupported Cases

| Workload | Size | Runner | Classification | Reason |
|---|---|---|---|---|
| `tensor_jvp` | `16x12x8` | `FastHs/Expr` | `unsupported` (`unsupported`) | Unsupported: Numeric.Reverse.compileFunction builds reverse-mode scalar-output tapes only, not forward-mode tensor JVP. |
| `tensor_jvp` | `32x24x16` | `FastHs/Expr` | `unsupported` (`unsupported`) | Unsupported: Numeric.Reverse.compileFunction builds reverse-mode scalar-output tapes only, not forward-mode tensor JVP. |
| `tensor_vjp` | `16x12x8` | `FastHs` | `fallback` (`scalar_inner_product_pullback_fallback`) | Fallback: Numeric.Reverse only supports scalar-output tapes, so VJP is emulated via grad of <cotZ, tanh(X@W+b)> on general Tape with cotZ as extra tape inputs (which also yields primal Z as d/dcotZ). Excluded from matched speedup claims. |
| `tensor_vjp` | `16x12x8` | `FastHs/Expr` | `unsupported` (`unsupported`) | Unsupported: Numeric.Reverse.compileFunction is restricted to scalar-output reverse tapes; see FastHs fallback lane. |
| `tensor_vjp` | `32x24x16` | `FastHs` | `fallback` (`scalar_inner_product_pullback_fallback`) | Fallback: Numeric.Reverse only supports scalar-output tapes, so VJP is emulated via grad of <cotZ, tanh(X@W+b)> on general Tape with cotZ as extra tape inputs (which also yields primal Z as d/dcotZ). Excluded from matched speedup claims. |
| `tensor_vjp` | `32x24x16` | `FastHs/Expr` | `unsupported` (`unsupported`) | Unsupported: Numeric.Reverse.compileFunction is restricted to scalar-output reverse tapes; see FastHs fallback lane. |

### Key Limitations and Cases Where FastHs Is Slower

- **Scalar-tape lowering vs tensor-primitive AD (`least_squares_grad`)**: FastHs at revision `1f806c7` differentiates scalar expressions (`Numeric.Reverse`), not dense tensor primitives. On rectangular least squares (`32x24x16`, `64x32x16`), FastHs and CppAD expand matmul + broadcast bias into tens of thousands of scalar tape nodes, whereas JAX XLA and `horde-ad` differentiate dense matrix operations directly. FastHs is consequently slower than JAX/CPU (and CppAD) on steady-state rectangular least squares, and tracing `FastHs/Expr` over `Data.Tensor` incurs high trace setup cost as node count grows.
- **No native vector-output VJP in `Numeric.Reverse` (`tensor_vjp`)**: `Numeric.Reverse` supports scalar outputs only. `FastHs` computes `tensor_vjp` via an explicit scalar inner-product pullback fallback (`grad <cotZ, tanh(X@W+b)>`) on the general non-packed `Tape` (because `Tanh` is not in the packed `Basic` arithmetic subset), making it significantly slower than CppAD, `horde-ad`, and JAX on larger shapes. It is validated for correctness, adjoint identity, and explicit Jacobian, but excluded from matched speedup claims.
- **Setup/compilation trade-offs**: JAX CPU incurs hundreds of milliseconds of Python tracing + XLA compilation per shape and a ~170+ MiB Python/XLA runtime baseline RSS, which dominates cold-start workloads even when warmed XLA matmul kernels are fastest. `HordeAd/GHC` pays symbolic AST simplification cost upfront and runs inside the GHC runtime (see setup and baseline RSS tables above).
- **Execution environment**: Measured single-threaded on one pinned logical core under WSL2 Linux x86-64. Results do not represent multi-threaded throughput, GPU accelerators, or native bare-metal Linux/macOS/Windows.

## Preserved Historical Series (CppAD & ADOL-C Rosenbrock)

The original CppAD and ADOL-C Rosenbrock chain gradient and Hessian-vector product series is preserved untouched in [`reverse.csv`](reverse.csv) and [`reverse.json`](reverse.json).

| Task | Size | FastHs (ns) | FastHs/Expr (ns) | Best Peer | Peer (ns) | Historical Speedup |
|---|---:|---:|---:|---|---:|---:|
| `gradient` | 256 | 9328 | 9294 | `CppAD/Clang` | 9607 | 1.030x |
| `gradient` | 2048 | 72691 | 73427 | `CppAD/Clang` | 72098 | 0.992x |
| `gradient` | 8192 | 308661 | 299103 | `CppAD/Clang` | 305330 | 0.989x |
| `H*v` | 256 | 13869 | 14146 | `CppAD/Clang` | 18452 | 1.330x |
| `H*v` | 2048 | 111935 | 114118 | `CppAD/Clang` | 142892 | 1.277x |
| `H*v` | 8192 | 466266 | 492243 | `CppAD/Clang` | 585191 | 1.255x |
