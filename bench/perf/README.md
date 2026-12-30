# Paired FastHs performance checks

The [local commit checks](../../qa/README.md#local-commit-checks) and the
[manual release workflow](../../.github/workflows/p0.yml) build three Git
archives on one Linux x86-64 host. They compare the candidate separately
with its first parent (the current HEAD for staged changes) and
[v0.5.0-rc.1](https://github.com/fasths-lang/FastHs/tree/v0.5.0-rc.1),
pinned to `dadbe4a12ef33b0098d1c3939a12079088f193d4`. A long series of
small slowdowns can show up against the anchor even if none reaches the
threshold against its immediate predecessor.

## Run locally

Use a full Git clone, Ubuntu 24.04 x86-64 and Python 3.12. Install the native
tools and pinned verifier dependencies once. The measurement command builds
**committed HEAD**. It does not benchmark unstaged compiler edits. The local
Python harness drives all three archives. Use a trusted checkout.

```sh
sudo apt-get install build-essential binutils clang-18 llvm-18 time valgrind libc6-dbg python3-pip
export PATH=/usr/lib/llvm-18/bin:$PATH
make verify-deps
make test-perf
make perf-smoke
PERF_BASE=origin/main make perf
make perf-full
```

| Target | Inputs | Purpose |
|---|---:|---|
| `test-perf` | synthetic | Test the harness with Python alone |
| `perf-smoke` | 5 | Exercise all collectors with fewer blocks and no timing verdict |
| `perf` | 12 | Local pre-commit checks |
| `perf-full` | 50 | Manual release checks, including odd sizes |

The [matrix](workloads.py) has 25 workloads at two sizes across nine
programs. It covers arithmetic, Collatz, MIR simplifications, lists, bounds,
region lifetimes, enum and record layouts, byte strings, reductions, scans,
prefixes and filters. Native measurements and instrumentation have different
input sizes. Both use independent output checks. Recompute the four expensive
cached reference answers with `python3 -B -m bench.perf.workloads`.

Use `make perf PERF_ARGS='--out build/my-report'` to keep a separate run.
Default outputs are `build/performance/summary.md` and `report.json`.
The workflow publishes a job summary and a downloadable artifact per run.
Set `PERF_BASE=HEAD` for a same-revision noise check. Keep the release
anchor in place. Compare historical reports only when inputs, tools,
environment and measurement policy match.

## What is measured

Every tree must reach the bootstrap fixpoint. All three builds use the same
candidate benchmark sources, Clang and LLVM 18.1.3, Valgrind 3.22.0, the
same verifier dependency specification and one pinned logical CPU during
sampling. The report identifies the host, libc, runner image when available,
tool versions, compilers, source hashes, IR, binaries and inputs.
Timed applications and allocation probes receive only `LC_ALL=C`,
`FASTHS_SIMD=baseline` and `FASTHS_HW=off`. The Cachegrind launcher also
accepts `VALGRIND_LIB` for a relocated tool. User rc files and
`VALGRIND_OPTS` are disabled for that probe. This keeps the loader and
runtime from scanning a different number of CI variables on each host.
Differences in system libraries and tool installations can still affect
whole-process counts. Use the paired ratios for decisions.
Applications use `-O2 -march=x86-64 --json` with a recursion limit of 64
for Fibonacci. Before any performance verdict the harness requires matching
source, IR and binary hashes, stack and call-depth proofs, and all expected
solver results, including the allocator reachability witness. Each execution
including warmups must match the expected bytes.

* **P0.** Cachegrind counts guest instructions (Ir), reads and writes
  (Dr, Dw), conditional branches (Bc), simulated mispredictions (Bcm) and
  simulated data read misses (D1mr, DLmr). I1 and D1 each use 32 KiB and
  eight ways. The last-level cache uses 8 MiB and 16 ways. All lines are
  64 bytes. Compare whole-process Ir and the sum attributed to symbols
  listed in the native stack certificate separately. The latter excludes
  unrecognized symbols and helps isolate startup cost. Check the per-function
  table for the dominant contributor and where counts grew. Cachegrind runs
  the certified executable outside the native timing lane.
* **P1.** For each of `loop`, `adt` and `mir`, Clang re-lowers that IR for
  Skylake, Alder Lake, Zen 4 and Apple M1 with vectorization, unrolling
  and jump tables disabled. The scanner requires a single identifiable
  straight-line inner loop in `fast_main` with a conditional back edge.
  llvm-mca simulates 1,000 iterations. Inspect the extracted code, total
  cycles, IPC, micro-ops, reciprocal throughput and resource pressure in
  the JSON. These projections describe a scalar loop under a scheduling
  model. They do not measure host cycles, prove that the loop dominates a
  workload or predict end-to-end latency on other hardware.
* **P2.** A separate build instruments the same generated IR with
  [runtime allocation counters](../../qa/runtime/README.md). It counts
  successful inline and fallback allocations, peak live region bytes and
  region depth. External library allocations are outside those counters.
  The same single-threaded probe records dynamic full `%L` store bytes
  (`bytes_copied`, including target padding) and marked constructor
  writes (`aggregate_materializations`) before LLVM optimization.
  Missing constructor markers on either revision disable just that
  comparison. They provide no evidence of zero constructions.
  The counters exclude individual field stores from the byte metric.
  Machine-code store traffic, instructions and elapsed time require
  separate measurements. See [aggregate optimization](../../docs/AGGREGATE_OPTIMIZATION.md).
  GNU time supplies peak RSS in KiB. LLVM size supplies ELF `.text` bytes.
  Static stack and call depth come from the native certificate. These
  metrics have different scopes. Compiler phases include a fresh verified
  build and link of `loop`, verification of one identical anchor-produced
  IR file, and emission of the anchor compiler's own IR using fixed sources
  and libraries. The last phase checks LLVM validity and within-revision
  repeatability. Clean bootstrap wall time and RSS are single observations
  for context only. The IR verifier timing includes process and driver
  overhead.

## Decisions

Use two seeded orders. Each block executes the three roles serially in
shuffled order. Per seed, native executables and IR verification get two
warmups followed by 15 measured blocks. Verified builds and self-compilation
get one warmup and three measured blocks because of their cost. Smoke runs
use one warmup and two blocks. The JSON retains all rows, including slow
runs and warmups (negative indices). Native wall time includes process launch,
GNU time, I/O and teardown. Output comparison is outside the timer.

For each reference, report the median of within-block candidate/reference
ratios, both seed medians, per-role medians, MAD, extrema and a 95% percentile
interval from 10,000 seeded paired resamples stratified by seed. A timing or
RSS regression must clear its threshold on both seed medians and the lower
confidence bound. An interval crossing 1 or a change under 5% is inconclusive.
Wall-time samples with either median under 100 ms are marked short. For
constant-folded or closed-form work, use the instruction and size results
instead. No improvement offsets a regression in another row.

| Metric | Warning | Regression |
|---|---:|---:|
| Whole process or verified-frame Ir | +2% | +5% |
| Modeled cycles | +3% | +8% |
| Executable text, proven stack, allocations, peak region, peak RSS | +5% | +15% |
| Full record store bytes, marked constructor writes | +5% | +15% |
| Wall time | +5% | +10% |

New allocations or region usage from a zero baseline count as regressions.
Missing evidence, invalid model output, verification failure, tool errors
and wrong answers fail the run even in advisory mode. For the initial
two-week calibration, CI reports performance findings without blocking
merges. Review the observed variation, inspect losses and adjust policy
explicitly before enabling enforcement. There is no timer that silently
changes repository policy. Test the blocking exit status with
`make perf PERF_ARGS=--enforce` or manual workflow dispatch. The report
is written first.

Hardware counters, concurrent throughput, tail latency and native macOS
timings require separate experiments on appropriate hardware.
