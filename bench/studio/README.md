# Scientific, reverse AD, and media workloads

[Studio](../../docs/STUDIO.md) covers several workloads. Check each result independently.

## Reverse AD comparison (Issue #34)

The extended comparison in [`reverse.py`](reverse.py) evaluates correctness, setup cost, tracing/compilation cost, first execution, steady-state latency, isolated process peak RSS, and backend-specific allocations across four AD stacks using identical deterministic binary64 inputs and a single-core, single-thread budget:

- **FastHs** (`FastHs` explicit packed scalar tape / forward `Dual` / fallback scalar VJP; `FastHs/Expr` traced `Data.Tensor` + `Numeric.Reverse.compileFunction`)
- **CppAD** (`CppAD/Clang`, `CppAD/GCC`: traced scalar `ADFun` with dynamic parameters and `optimize()`)
- **GHC + `horde-ad`** (`HordeAd/GHC`: GHC 9.12.4 + `horde-ad 0.3.0.0` simplified symbolic tensor AST artifacts over `ox-arrays`, pinned in [`horde/cabal.project.freeze`](horde/cabal.project.freeze))
- **JAX CPU (64-bit)** (`JAX/CPU`: `jax 0.8.3` / `jaxlib 0.8.3` with `jax_enable_x64=True` and single-thread XLA Eigen/BLAS, pinned by SHA-256 in [`jax.requirements.txt`](jax.requirements.txt))

Published results, methodology, runner classifications, and limitations (including cases where FastHs is slower and unmatched fallbacks excluded from speedup claims) are in [`results/reverse_ad_report.md`](results/reverse_ad_report.md) with machine-readable artifacts [`results/reverse_ad_report.json`](results/reverse_ad_report.json), [`results/reverse_ad_raw.csv`](results/reverse_ad_raw.csv), [`results/reverse_ad_memory.csv`](results/reverse_ad_memory.csv), and [`results/reverse_ad_checks.json`](results/reverse_ad_checks.json).

### Preserved historical series (CppAD and ADOL-C)

The prior CppAD and ADOL-C Rosenbrock chain gradient and Hessian-vector product results are preserved separately and untouched in [`results/reverse.csv`](results/reverse.csv) and [`results/reverse.json`](results/reverse.json). Re-run that legacy sweep with `python3 bench/studio/reverse.py --legacy --rounds 15 --core 2 --out build/studio/legacy`.

### Tests and replay (no heavyweight peers required)

The unit/regression suite and raw-data replay check need only Python and NumPy (heavyweight peers stay optional for `make test` and `make test-studio`):

~~~sh
python3 bench/studio/test_runner.py
python3 bench/studio/reverse.py --replay --out bench/studio/results
python3 bench/studio/replay.py --reverse-ad --out bench/studio/results
~~~

Replay verifies source, raw CSV, memory CSV, checks JSON, and input digests, rejects missing or duplicate rounds, checks runner order permutations against the recorded seed, re-validates recorded outputs, adjoint identities, and the small explicit Jacobian against independent oracles in [`reverse_spec.py`](reverse_spec.py), and checks exact summary reproduction.

### Optional local peer installation

All optional peer binaries and toolchains install strictly inside `build/studio/` using verified HTTPS downloads (`ad.sha256`, `ghc.sha256`, `jax.requirements.txt`, `horde/cabal.project.freeze`):

~~~sh
make all
bash bench/studio/build_reverse.sh --fetch-all
~~~

Individual peers can also be fetched selectively with `--fetch` (CppAD/ADOL-C), `--fetch-jax` (JAX CPU x64), or `--fetch-horde` (GHC 9.12.4 + `horde-ad`).

### Smoke test

Runs all four workloads on the small smoke matrix, validates every output against independent exact rational/analytic references, checks the adjoint identity and the `3x4x2` (`6x10`) explicit Jacobian, measures isolated runtime baselines and peak RSS, and replays the output directory including binary hashes:

~~~sh
python3 bench/studio/reverse.py --smoke --core 2 --out build/studio/smoke
python3 bench/studio/replay.py --reverse-ad --out build/studio/smoke --binaries
~~~

### Full reproducible benchmark

Collects 15 measured rounds per supported case after warm-up across randomized runner orders (recorded seed `20260034`) on a single pinned core with thread budget `1`, plus isolated peak RSS and runtime baseline measurements, and verifies the archive via replay:

~~~sh
python3 bench/studio/reverse.py --rounds 15 --warmup 3 --core 2 --seed 20260034 --out build/studio/recheck
python3 bench/studio/replay.py --reverse-ad --out build/studio/recheck --binaries
~~~

## Forward AD and media workloads

Replaying the forward/media archive uses Python, NumPy, and matching source digests. For a live run, prepare the Eigen/Boost headers and native peers, then use an available CPU:

~~~sh
bash bench/numerics/build.sh --fetch
bash bench/studio/build.sh
python3 bench/studio/run.py --rounds 15 --core 2 --out build/studio/recheck
python3 bench/studio/replay.py --out build/studio/recheck --binaries
~~~
