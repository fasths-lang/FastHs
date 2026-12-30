# FastHs performance comparison plan

For the current compiler-to-compiler regression suite, see the
[paired runner](perf/README.md). The peer comparison below has a separate matrix.

**Status: proposed measurements.** This is the test plan for the public preview.
The [historical results](../docs/BENCHMARKS.md) used different versions and
methods. A link in the table identifies a starting implementation. It does
not certify that every port exists or that any new run has passed.

## Comparison matrix

P0 is the first report on Linux x86-64. P1 adds ports and application workloads.
P2 measures specialized libraries separately. Every row includes FastHs.
“Core” means C (Clang), Rust and GHC Haskell. All input sizes are per implementation.

| ID | Priority | Workload and starting point | Peers | Timed input | Independent check | Primary metric |
|---|---|---|---|---|---|---|
| C01 | P0 | [Fibonacci](fasths/fib.hs), recursive source vs fast doubling | Core | 25, 31, 38 | Iterative big integers, F(38) = 39088169 | Process ms per algorithm |
| C02 | P0 | [Weighted remainder sum](fasths/loop.hs) | Core | 1,000,001 and 100,000,000 terms | Sum each residue class with exact integers | Process ms |
| C03 | P0 | [Collatz maximum](fasths/adt.hs) with a two-field state | Core, Rattle | 17,411 and 500,000 starting values | Memoized reference for every starting value | Process ms, peak RSS |
| C04 | P0 | [Map, filter, sum](comparison/) with 40 changing upper bounds | Core | 8,192 and 5,000,000 elements | Sum even multiples of three for each bound | Process ms, peak RSS |
| C05 | P0 | [Packed dot product](rattle/Kernels.hs) | Rust, Rattle, C | 8,193 and 2,000,003 pairs | Scalar sum modulo 2⁶⁴, including the tail | ns per pair |
| C06 | P0 | [Prime sieve](rattle/Kernels.hs) | Rust, Rattle, C | 65,537 and 2,000,003 | Compare prime sets to an independent sieve | Process ms, peak RSS |
| I01 | P0 | [Read lines](comparison/fhs_lines.hs) | Core | 8,192 and 131,072 nonempty ASCII lines | Sum lengths and final bytes, include a final line without LF | MiB/s, peak RSS |
| B01 | P0 | [Build a command line program](build_modes.py) | Core | C01–C04, clean output directory per run | Run the binaries on held-out inputs | Build ms, file bytes, peak RSS |
| B02 | P0 | [Verification cost](verification.py) | Previous FastHs tag | Arithmetic, scalar contracts, parallel SIMD | Compare outputs and inspect both reports on identical source | Verified build ms |
| B03 | P0 | [Proof boundary](fasths/fib.hs) | FastHs configurations | Input 20 with -O2, -O0, and -O0 limits 4 and 64 | Expect 6765, refusal, runtime guard, 6765 in order | Decision, stack bytes, live frames |
| C07 | P1 | [Kernel ports](comparison.py) | OCaml native, Zig, Core | Same inputs as C01–C04 | Reuse the four independent checks | Process ms, peak RSS |
| I02 | P1 | [JSON column means](kostya/JsonColumns.hs) | C, C++, Rust | 524,288 rows, original and reordered keys | Count rows, compare means to independently parsed high-precision sums | MiB/s, peak RSS |
| I03 | P1 | [Base64 round trip](kostya/Base64Bytes.hs) | C, C++, Rust | 128 KiB × 8,192 plus 1- and 2-byte tails | Compare encoded and decoded bytes, reject malformed padding | GiB/s by direction |
| I04 | P1 | [Byte search](grep.md) | bgrep, ripgrep | Same 20 queries, 64 and 512 MiB | Match full output, stderr and exit status with the byte oracle | MiB/s by query |
| P01 | P1 | [Scoped parallel fold](parallel.py) | Rust Rayon, C++ threads, FastHs serial | 100,000,000 elements at 1, 2, 4, 8 participants | Same scalar checksum at every worker count | Wall ms, speedup vs own serial |
| P02 | P1 | [SPSC handoff](fasths/channel.hs) | C11 atomics, Rust | 1,000,000 messages, two pinned workers, matched capacity | Ordered sequence, count and checksum, no drops | Messages/s, sampled p50/p99/p99.9 |
| B04 | P1 | [Edit and rebuild](incremental.py) | FastHs fresh process, GHC incremental | Body change, exported type change, unchanged rebuild | Match a clean build or the expected diagnostic | Edit-to-result ms |
| N01 | P2 | [FP64 matrix multiply](numerics/README.md) | Eigen, OpenBLAS, oneMKL, Rust | Square 128, 384, 1024, 1500 and 1536 | Compare entries and residuals against an extended-precision reference | GFLOP/s, workspace bytes |
| N02 | P2 | [Forward differentiation](numerics/README.md) | Rust autodiff, Boost | 4,000,000 evaluations of x/(1+x²) | Analytic derivative (1−x²)/(1+x²)² | ns per evaluation |
| A01 | P2 | [Interpreter](kostya/README.md) | C, C++, Rust | bench.b and mandel.b | Compare output bytes and reference checksums 23280 and 11962 | Process ms by program |

## Rules to freeze before timing

1. Record source commit, input generator, seed, input digest, CPU, OS, power
   policy, physical cores, tool versions, linker, flags, library versions,
   thread placement and executable digests. Use one quiet host per comparison.
   Repeat the release subset on Apple Silicon and Windows x64
   as separate reports. Label WSL2 explicitly.
2. Build the portable lane with FastHs, Clang and GHC `-O2`, rustc
   `-C opt-level=2`, OCaml `ocamlopt` and Zig `ReleaseFast`. Keep a separate
   lane for host ISA tuning, explicit SIMD, LTO, PGO or specialized libraries.
   Use one thread unless the row specifies otherwise. Keep native verification
   enabled and publish all recursion limits, runtime and GC settings.
3. Use matching numeric semantics. Avoid undefined overflow in C. Use
   unsigned arithmetic for modular workloads. Record checked variants
   separately. Split strict FP64, FMA and reassociated reductions. For I02,
   N01 and N02, reject nonfinite results and require
   `abs(error) <= 1e-12 + 2e-10 * abs(reference)` per checked value.
4. Keep the same source algorithm lane separate from tuned implementations.
   For C01/C02/C04, inspect the emitted loops and include hand-optimized
   counterparts when the compiler changes the algorithm. For I02 report
   column extraction separately from full tree construction. Publish time
   spent reading and parsing. Never rank a zero-work timing.
5. Check every run. Test zero, one, odd sizes, vector tails, malformed
   data and overflow boundaries where defined before timing. Use separate
   immutable fixtures for training and measurement. Consume the full result.
   Mark missing ports, verification refusals, wrong answers, timeouts,
   crashes and out-of-memory exits individually. B03 tests expected failures.

## Measurement and reporting

- Alternate implementations in seeded randomized blocks. Warm up twice
  and record 15 paired blocks per input. Repeat with a second seed on the
  same machine. Record medians, MAD, min/max and paired 95% bootstrap
  intervals for ratios (10,000 resamples, fixed seed). Preserve slow runs.
  Label differences below 5% or intervals crossing 1 as inconclusive.
- Report whole-process wall time including startup and teardown. Record
  in-process kernel times separately, with the same input preparation
  boundary. Batch very short kernels for at least 100 ms, varying inputs
  and consuming each output. Record the iteration count. Keep cold and warm
  filesystem runs separate. Measure peak RSS separately from virtual
  reservation and from statically proved stack bounds.
- For P02, sample one timestamped message in ten with a seeded offset,
  at least 100,000 samples per block. Measure the same run with timing off.
  Report latency from enqueue attempt to receive, including backpressure.
  Never infer request percentiles from 15 process durations.
- B01 includes verification and linking. Record clean and warm toolchain
  cache states separately. B02 compares verified builds across releases.
  Attribute solver time only with phase measurements. B03 has no speed ranking.
- Publish the full per-input table and raw rows, including losses. A time
  ratio is FastHs median divided by peer median, so lower is faster.
  If summarizing, use a geometric mean over a predeclared complete set of
  comparable rows, weighting each workload once. Keep platforms, tiers,
  compilation, throughput and latency separate. A missing cell prevents a
  headline ratio for that set.

Suggested raw row fields

```text
run_id,manifest_id,case_id,lane,input_sha256,tool,seed,block,order,phase,iterations,wall_ns,peak_rss_bytes,output_sha256,exit_code,verdict,detail
```

## Reproduce an existing comparison

This checks two archived Rattle comparisons with Python. It does not run a
new benchmark. See the [original report](rattle/REPORT.md) for the
measurements and limitations.

```sh
d=bench/rattle/race-20261220
python3 -B bench/rattle/score.py "$d/a.json" --pair "$d/b.json"
```
