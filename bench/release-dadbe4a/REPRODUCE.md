# Reproducing the FastHs preview study

## Check the archived results

Use this branch at the repository root. The [report](README.md) measures [dadbe4a](https://github.com/fasths-lang/FastHs/commit/dadbe4a12ef33b0098d1c3939a12079088f193d4). Commits in this branch add files only in the current report directory. To check existing measurements without a GPU, compiler builds or external repositories, use Python 3.12 and NumPy 1.26.4 on Linux.

~~~sh
B=bench/release-dadbe4a
python3 -B "$B/test_results.py"
python3 -B "$B/report.py" --check
python3 -B bench/rattle/score.py "$B/a.json" --pair "$B/b.json"
~~~

The expected outputs are 13 passing tests, 1,110 matching CSV rows and a paired status of `met`. Removing `--check` regenerates the CSV from the JSON files beside the script. Save new runs in a separate directory. The archival tests check this specific dataset, including sample counts and observed wins.

The [CSV](summary.csv) stores median, unscaled median absolute deviation, minimum and maximum in milliseconds. Its sample count is per row. RSS is KiB. Sizes are bytes. Read `reference_over_tool` as the reference median divided by the row's median. Most rows use FastHs as the reference, so a ratio below one favors FastHs. The hash experiment uses serial FastHs. Empty fields indicate no comparison or missing metadata.

[report.py](report.py) resamples the same block indices for both implementations, within each seed, 10,000 times with NumPy seed 20261221. The reported limits are the 2.5th and 97.5th percentiles of the ratios of medians. Ratios strictly between 0.95 and 1.05 or intervals including 1 are inconclusive. These are descriptive pointwise intervals. No adjustment for multiple comparisons or system drift was applied. The repository's Rattle scorer counts raw median wins separately. Other suites use their own sample schedules.

## Environment and source identity

- One Intel Core Ultra 9 285K, 24 logical CPUs, Windows Balanced power plan. Linux ran in Ubuntu 24.04.4 under WSL2, kernel 6.18.58.1-microsoft-standard-WSL2, about 23 GiB visible memory. Single-core CPU tests used logical CPU 2. Affinity in a VM cannot guarantee physical core placement or clock rate.
- Linux used Clang 18.1.3, GNU ld 2.42, glibc 2.39, GHC 9.4.7, Rust 1.100.1, OCaml 4.14.1, Zig 0.13, Python 3.12.3 and NumPy 1.26.4. Both verifier builds used z3-solver 4.13.3.0. GPU tests used an RTX 5070 Ti with driver 610.88.
- Native Windows x64 used LLVM 20.1.8, MSVC 14.50.35729, Rust 1.96.0-nightly, Python 3.13, NumPy 2.4.6 and SciPy 1.18.1 on logical CPU 2.
- The Linux and Windows bootstrap fixed points agreed on the SHA-256 of `bin/fhs.ll`, `1c25c2461b359f1305ea772807ca30c3b4549e1cb1527dd8cefae1abb3c91a1b`. The candidate Linux compiler digest was `3317097cec2009b37540744e70a6eaf118c05efe6f42aa0a8e79169abf9bb1d4`.
- The parent was `5950afd782eb6e92a4108643a6e5087cb32b30ee`. The candidate changed verification, its tests and documentation. After checking compiler and runtime inputs, the parent tree reused identical compiler and runtime products with the parent verifier.
- The older development tag `v0.5.0-rc.1` was built from an archive of `0fc27cc2c048229d7103bc3bcc8770bebe92d739` in the development repository. It is outside the public history. Its bootstrap passed and its Linux executable digest was `7c001816caea84c95c9356ee145d2214ecb310de5c92b5816025999fa9e0ec8c`. The candidate also reports version 0.5.0-rc.1, so use commit IDs and digests to distinguish them. Without the older checkout omit the optional tag argument and expect fewer rows.

## Repeat the Linux measurements

Use a fresh checkout on a Linux filesystem with the tools above, GNU time, taskset, bubblewrap, make and Python pip. The commands below use Bash. Run suites sequentially on an idle machine and use absolute paths for external checkouts. The host stack limit was raised for the compiler and runtime. This leaves FastHs verification budgets in effect.

~~~bash
set -eo pipefail
ulimit -s unlimited
export RUSTUP_TOOLCHAIN=1.100.1 LC_ALL=C.UTF-8
B=bench/release-dadbe4a
OUT=$(mktemp -d)
PARENT="$OUT/parent"
git worktree add --detach "$PARENT" 5950afd782eb6e92a4108643a6e5087cb32b30ee
make verify-deps
make -j3 bin/fhs rt/fastrt.o rt/parallel.o bootstrap-check
python3 -B tests/stack_gate.py
make -C "$PARENT" verify-deps
make -C "$PARENT" -j3 bin/fhs rt/fastrt.o rt/parallel.o
tag_args=()
if [[ -n "$RC1_TREE" ]]
then
  make -C "$RC1_TREE" verify-deps
  make -C "$RC1_TREE" -j3 bin/fhs rt/fastrt.o rt/parallel.o bootstrap-check
  tag_args=(--tag "$RC1_TREE")
fi
~~~

The candidate passed all 40 stack gate tests. This study ran the performance suites and focused checks. Full compiler CI and the full Z3 coverage audit remain separate release steps.

### Independent Rattle comparison

Supply the independent source tree at revision `3237c1496` in `RATTLE_SRC` and its matching compiler file in `RATTLE_BIN`. [build_rattle.py](../rattle/build_rattle.py) checks the compiler hash. The FastHs build uses `-O2 -march=x86-64-v3 --recursion-limit=4096`. Both Rust variants use x86-64-v3, optimization level 3 and panic abort. One adds overflow checks. Each batch uses seeds 20261219, 20261220 and 20261221, with three warm-ups and 15 measurements per seed. Both batches reuse the same compiled products.

~~~bash
python3 -B bench/rattle/build_rattle.py "$RATTLE_SRC" "$RATTLE_BIN" "$OUT/rattle" --rebuilds 5
python3 -B bench/rattle/build_local.py "$PWD" "$OUT/local" --rebuilds 5
for id in a b
do
  bash bench/rattle/measure.sh "$OUT/rattle" "$OUT/local" "$OUT/$id"
  python3 -B bench/rattle/summarize.py "$OUT/$id" --archive "$OUT/$id.json"
done
python3 -B bench/rattle/score.py "$OUT/a.json" --pair "$OUT/b.json"
~~~

### Portable and build measurements

[measure.py](measure.py) uses seeded random order with two warm-ups followed by 15 measured blocks for each of 419 and 20261221. Portable FastHs, Clang and GHC use `-O2`. Rust uses optimization level 2. The FastHs dot and sieve programs set a recursion limit of 4,096. The extra Rattle rows in core.json reuse the independently built Rattle binary. The calibrated Rattle score uses the separate matched batches above. The port study uses ocamlopt, Zig ReleaseFast with baseline x86-64 and Clang -O2.

~~~bash
RUNS=9 BENCH_OUT="$OUT/make-bench.md" taskset -c 2 make bench
for phase in core build verify proof parallel
do
  python3 -B "$B/measure.py" "$phase" "${tag_args[@]}" --parent "$PARENT" \
    --rattle "$OUT/rattle" --out "$OUT/$phase.json"
done
for job in ports channel design
do
  python3 -B "$B/$job.py" --out "$OUT/$job.json"
done
taskset -c 2 python3 -B bench/incremental.py
cp build/perf-goal/incremental/samples.json "$OUT/incremental.json"
taskset -c 2 python3 -B bench/comparison.py --batch --runs 15 --output-dir "$OUT/dependent"
cp "$OUT/dependent/samples.json" "$OUT/batch.json"
~~~

[Channel quantiles](channel.json) include a SHA-256 for each 100,000-message sample. [channel.py](channel.py) also writes `build/channel-message-ns.bin`, concatenating 60 blocks of unsigned little-endian 64-bit nanosecond measurements in recorded order, skipping rows with negative offset. The original 48,000,000-byte file was retained locally with digest `dc33b679dd757a00e53738d0083057ed828c3987145fb8bf2632fe3c1c3f5bcc`. New observations naturally have different digests.

### Applications and search

Set `KOSTYA_SRC` to a checkout of [kostya/benchmarks at the measured revision](https://github.com/kostya/benchmarks/tree/83852b246c4f6342ba676d3f2eabc21c3089ef18). The driver checks both fixture digests and uses the [repository build flags](../kostya/prepare.py). Search uses ripgrep 14.1.0 and musl-dev 1.2.4-2 installed on Linux or extracted to `bench/build/grep/sysroot`. Keep the measured candidate commit in the local Git history for corpus generation.

~~~bash
mkdir -p build/kostya
cp "$KOSTYA_SRC/brainfuck/bench.b" "$KOSTYA_SRC/brainfuck/mandel.b" build/kostya/
python3 -B "$B/applications.py" --out "$OUT/applications.json"
python3 -B "$B/search.py" --out "$OUT/search.json"
python3 -B "$B/search_build.py" --parent "$PARENT" --out "$OUT/search_build.json"
~~~

### GPU and 3D

Provide a compatible NVIDIA driver, the KUDA build dependencies, double-precision Bullet 3.24 and ODE 0.16.2. Set `BULLET_PREFIX` and `ODE_PREFIX` for a nonstandard library installation. The driver uses the native KUDA path. The CPU and GPU share a workstation.

~~~bash
make build/kuda-bench build/kuda-launch build/tiny
NVIDIA_TF32_OVERRIDE=0 RUNS=15 TINY_RUNS=7 KUDA_BENCH_JSON="$OUT/kuda.json" python3 -B bench/kuda.py
OPENBLAS_NUM_THREADS=6 python3 -B bench/kuda_scale.py --runs 11 --rounds 3 --out "$OUT/scale.json"
BENCH_CPU=2 python3 -B bench/studio3d/run.py
cp build/studio3d/results.json "$OUT/studio.json"
~~~

### Native Windows measurements

Run this section in native Windows PowerShell 7.4 or newer, separately from Linux. Build the Windows compiler with its local verifier requirements. Supply a directory containing Boost and eigen3, a CppAD include root and paths to the LP64 runtime DLLs for oneMKL and SciPy OpenBLAS as described in [windows.ps1](../windows.ps1). The Windows build uses native CPU flags. Copy `build/win-bench/results.json` to the new measurement directory as `windows.json`.

~~~powershell
.\bootstrap\build.ps1 -Check
.\bench\windows.ps1 -Include $Include -CppAD $CppAD -Mkl $Mkl -OpenBlas $OpenBlas -Core 2 -Rounds 9 -BuildDir build/win-bench
~~~
