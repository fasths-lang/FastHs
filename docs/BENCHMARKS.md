# FastHs Benchmarks

These are historical measurements of specific builds. For new comparisons use the [current protocol](../bench/PLAN.md). The [Rattle report](../bench/rattle/REPORT.md) includes the paired input files.

Revision IDs in the tables refer to development builds made before the public repository began. The public checkout has no parent history. Historical comparison scripts that read those revisions with Git need a separate copy of the original baseline. For a new run, use the commands below with a baseline you have built and record the exact revisions of both builds.

## December 12, 2026 grep and Blood bgrep

The [grep benchmark and reproduction guide](../bench/grep.md) verifies full output and exit codes for 20 byte-oriented searches. On an i7-9750H, FastHs had lower median latency than bgrep 0.1.7 in 20 of 20 cases. In a separate comparison including the previous FastHs binary, the highest sampled RSS fell from 67,548 to 456 KiB. The Linux build uses static musl and reusable read buffers. Both programs receive explicit paths.

## December 12, 2026 parallel hardware defaults

On the same Xeon Platinum 8573C VM as the next comparison, each workload was compiled once. Three runtime configurations rotated on the same binary. Each cell is the whole-process median in milliseconds over 21 runs after one warm-up. Every checksum was verified. Compute cases used eight participants.

| Workload | New defaults | Pinning, UMWAIT and RTM off | `FASTHS_HW=off` |
|---|---:|---:|---:|
| 64-bit hash, 100M inputs | 9.007 | 11.129 | 31.792 |
| Packed, sum of squares plus offset, 4M × 25 | 24.176 | 23.991 | 28.424 |
| Range, XOR, 4M × 25 | 9.319 | 9.544 | 20.810 |
| Channel, 1M messages | 10.502 | 29.141 | 33.551 |

The first two columns both allowed automatic AVX-512 dispatch. The second used `FASTHS_AFFINITY=off FASTHS_WAIT=off FASTHS_STEAL=off` to match the previous policy. The last also capped SIMD at baseline. Compared with the previous policy, channel throughput reached 2.77× and the packed sum took 0.8% longer. These figures measure the combined settings and depend on workload and scheduling.

## December 12, 2026 work stealing, SIMD and loop fusion

Compared `6be1fca` and `4d370c8`. Each checkout used its own compiler, standard library and runtime to build identical sources at the default `-O2`. Linux x86-64 VM, Intel Xeon Platinum 8573C, 9 available logical CPUs, Clang 19.1.7. Compute cases request 8 participants. The channel has one producer and one consumer. The harness shuffles cases, alternates which version runs first and checks every checksum. Each median covers nine whole-process timings after one warm-up, including startup, input preparation and exit. Compilation is excluded. Pinning, RTM and UMWAIT were off.

| Workload | Inputs | Prior ms | Current ms | Speedup |
|---|---:|---:|---:|---:|
| 64-bit hash | 100M | 35.301 | 9.318 | 3.79× |
| Packed, sum of squares plus offset | 4M × 8 | 46.494 | 18.755 | 2.48× |
| Range, quadratic | 4M × 8 | 73.783 | 1.209 | 61.04× |
| Range, XOR | 4M × 8 | 78.914 | 4.394 | 17.96× |
| Channel | 1M messages | 55.676 | 26.317 | 2.12× |
| 64-bit hash | 100M | 30.970 | 10.342 | 2.99× |
| Packed, sum of squares plus offset | 4M × 25 | 95.980 | 24.727 | 3.88× |
| Range, quadratic | 4M × 25 | 178.577 | 1.307 | 136.61× |
| Range, XOR | 4M × 25 | 174.808 | 8.852 | 19.75× |
| Channel | 1M messages | 70.859 | 27.829 | 2.55× |

The quadratic progression exceeds 100× at the larger size because a proven finite-difference identity eliminates both traversal and allocation. Process startup matters more for smaller sizes. The packed case must read real inputs. The XOR case rules out the shortcut and still visits every index. Hash and channel sizes are identical across both runs and show scheduling variability. A speedup on a progression does not predict speedups for arbitrary code.

The [fusion benchmark](../bench/fasths/fused.hs) changes an offset on every iteration and initializes the packed input once. The harness also checks the quadratic cases using arbitrary-precision Python formulas truncated to 64 bits. Put the baseline source in `../FastHs-before`. Run these commands from a built checkout to match the runtime settings of this comparison. Omit the export to measure the new defaults.

```sh
make -C ../FastHs-before verify-deps
make -C ../FastHs-before bin/fhs rt/fastrt.o rt/parallel.o
(
  export FASTHS_AFFINITY=off FASTHS_WAIT=off FASTHS_STEAL=off
  python3 bench/compare_parallel.py ../FastHs-before
  python3 bench/compare_parallel.py ../FastHs-before --repeat 25
)
```

## December 12, 2026 initial parallel runtime (`6be1fca`)

Linux x86-64 VM, Intel Xeon Platinum 8573C, 9 logical CPUs available, Debian Clang 19.1.7 and FastHs `-O2`. Run `RUNS=9 python3 bench/parallel.py`. One warm-up precedes nine samples per configuration in alternating order. Medians include process startup and thread shutdown.

The workload sums independent integer mixing results for 100 million indices. The reference is a serial tail loop. The parallel variant uses `parFoldMap` with grain 16,384. Every checksum was `-6675705937983193021`.

| Participants | Median time | Speedup vs serial |
|---|---:|---:|
| Serial loop | 145.36 ms | 1.00× |
| 1 | 144.89 ms | 1.00× |
| 2 | 79.05 ms | 1.84× |
| 4 | 48.57 ms | 2.99× |
| 8 | 37.86 ms | 3.84× |

`withChannel` transferred and summed one million `Int` messages in a median 60.64 ms, or 16.49 million messages/s. Results depend on placement, scheduling, task size and workload.

## December 11, 2026 Optimization Release (Core i7-13700, Linux + Windows)

This release adds linear single-use `CLet` list-pipeline fusion (`map`/`filter`/`filterMap`/`mapFilter`/`reverse`/`concatMap`/`sum`/`product`/`length`/`foldl`/`foldr`/ranges with zero intermediate allocations), small value-ADT (`<= 64` B) `SLoop` tail recursion, `fastcc` + `nounwind` + leaf `inlinehint`, by-value register return for unboxed ADTs `<= 16` B, direct primitive `Int`/`Char`/`Str`/`Word`/`Int8..64` class methods, inline `<= 8` B `strEq` + pointer-equality fast path, `fast_alloc_inline` + 8-byte ASCII widening, and Windows `rt/fastrt.o` reuse.

### Linux x86-64 Heavy Workloads (WSL2 Ubuntu 24.04, i7-13700, clang 18.1.3, GHC 9.4.7, fastest of 5 / max peak RSS)

| Benchmark | Input | FastHs `-O2` (ms / KiB) | FastHs `-O0` (ms / KiB) | GHC `-O2` (ms / KiB) | C `-O2` (ms / KiB) | GHC / FastHs | FastHs / C |
|---|---:|---:|---:|---:|---:|---:|---:|
| fib | 38 | **61.83** / 1,444 | 170.53 / 1,444 | 161.40 / 6,116 | 75.05 / 1,508 | **2.61x** | **0.82x** |
| loop | 100000000 | **53.72** / 1,448 | 202.73 / 1,468 | 211.33 / 6,280 | 59.56 / 1,512 | **3.93x** | **0.90x** |
| adt | 500000 | **50.12** / 1,448 | 257.48 / 1,452 | 151.50 / 10,344 | 49.90 / 1,512 | **3.02x** | **1.00x** |
| lists | 100000 | **1.43** / 1,452 | 8.85 / 1,452 | 31.53 / 15,304 | 22.81 / 8,552 | **22.10x** | **0.06x** |

- Linux single-file compilation (`adt.hs`): FastHs `-O2` **91.6 ms** vs GHC `-O2` 347.8 ms (**3.80x faster**) vs GHC `-O0` 306.4 ms (**3.34x faster**); self-compiling `src/Main.hs` (`-O1 -S`) takes **1288.6 ms**.
- On `lists 100k`, zero-allocation fusion makes FastHs `-O2` (`1.43 ms / 1,452 KiB`) **22.10x faster than GHC `-O2`** at **1/10.5th peak RSS** and **16.0x faster than C**; even FastHs `-O0` (`8.85 ms`) is **3.56x faster than GHC `-O2`**.

### Native Windows x64 Heavy Workloads & Compile Time (i7-13700, LLVM clang 23.1.7 `-O2`, 7 interleaved runs)

| Benchmark | Input | FastHs `-O2` min / med (ms) | C `-O2` min / med (ms) | FastHs / C | C / FastHs |
|---|---:|---:|---:|---:|---:|
| fib | 38 | **92.30** / 95.41 | 95.76 / 98.58 | **0.96x** | 1.04x |
| fib | 41 | **318.23** / 319.72 | 334.89 / 336.21 | **0.95x** | 1.05x |
| loop | 100000000 | **73.56** / 75.59 | 80.02 / 83.40 | **0.92x** | 1.09x |
| loop | 500000000 | **283.30** / 285.58 | 312.36 / 317.25 | **0.91x** | 1.10x |
| adt | 500000 | **71.96** / 72.75 | 71.71 / 72.18 | **1.00x** | 1.00x |
| adt | 2000000 | 253.09 / 254.05 | 247.30 / 248.22 | 1.02x | 0.98x |
| lists | 100000 | **19.67** / 20.63 | 43.68 / 45.42 | **0.45x** | **2.22x** |
| lists | 200000 | **20.54** / 21.22 | 67.04 / 70.65 | **0.31x** | **3.26x** |
| lists | 1000000 | **25.18** / 29.19 | — (exceeds C arena) | — | — |

- **Windows compile time & binary size**: reusing precompiled `rt/fastrt.o` cuts single-file `-O2` build time from `867–892 ms` to **201.4–239.0 ms** (**~4.2x faster**, on par with C `clang -O2` at `181–268 ms`), emitting **12,800–13,824 B** PE executables.
- **Multi-stage `let` list pipeline before/after (40 rounds × 1M elements with `map`/`filter`/`xorI`/`sum`)**: baseline `fhs0` took `237.15 ms` wall (`217.6 ms` compute after ~19.5 ms Win32 startup, needing 1.5 GiB region); optimized `fhs` emits **0 list allocations**, dropping to **30.93 ms** wall (**7.67x faster**) and **11.4 ms** compute (**19.04x faster**).

## Historical Linux Rerun (November 29, 2026, Core i7-9750H)

The November 29, 2026 measurements used an Intel Core i7-9750H running WSL2 Linux x86-64, Ubuntu clang 18.1.3 and GHC 9.12.4.20261102.

### How contiguous arrays affected the list workload

The program builds `[1..n]`, triples each element, keeps the even values, reverses the result and sums it, for 40 rounds. At `c5e4b3d` each integer occupied a 24-byte list node. Both `map` and `filter` built their output backwards and copied it to restore order. The explicit `reverse` copied every retained element again. With 100,000 input elements this took 450,000 nodes per round. [FastHs benchmark](../bench/fasths/lists.hs)

At `6ee7ac5` the range and map each reserve one array, using eight bytes per integer. The filter starts with one slot and doubles its capacity when full. Reverse returns an array view and sum visits its elements in logical order. In a separately instrumented run, region allocations across all 40 rounds fell from 18,000,000 to 760. Peak region use per round fell from 10,800,000 to 2,649,024 bytes. Both versions printed `300006000000`. [List storage and append](LANGUAGE.md#list-storage-and-append)

All four binaries below used `-O2`. Each had one warmup followed by nine measured runs with interleaved execution order. Every output was checked. Each cell gives **median whole-process time (ms) / maximum peak RSS (KiB)**. The C benchmark uses the repository's original linked lists. [Individual samples](../bench/lists-comparison.csv) · [C benchmark](../bench/c/lists.c)

| Input per round | Previous FastHs | Array-backed FastHs | GHC | C | FastHs speedup |
|---|---:|---:|---:|---:|---:|
| 50000 | 39.75 / 6,632 | 18.08 / 2,536 | 27.54 / 11,360 | 20.49 / 5,284 | 2.20× |
| 100000 | 102.45 / 11,880 | 33.63 / 3,816 | 74.39 / 14,416 | 41.46 / 8,740 | 3.05× |

### Standard workloads (5 runs, `-O2`)

Both tables below use `6ee7ac5` and report the fastest whole-process time, including startup. The raw reports also include `-O0` results and maximum peak RSS across repeats. [Standard report](../bench/results.md) · [Heavy report](../bench/results-heavy.md)

| Benchmark | Input | FastHs (ms) | GHC (ms) | C (ms) | GHC / FastHs |
|---|---:|---:|---:|---:|---:|
| fib | 32 | 7.67 | 21.16 | 8.63 | 2.76x |
| loop | 5000000 | 6.77 | 39.77 | 7.27 | 5.88x |
| adt | 50000 | 18.21 | 26.61 | 6.29 | 1.46x |
| lists | 50000 | 20.26 | 36.83 | 28.61 | 1.82x |

### Heavy workloads (3 runs, `-O2`)

| Benchmark | Input | FastHs (ms) | GHC (ms) | C (ms) | GHC / FastHs |
|---|---:|---:|---:|---:|---:|
| fib | 38 | 109.24 | 278.90 | 120.09 | 2.55x |
| loop | 100000000 | 106.99 | 701.09 | 108.94 | 6.55x |
| adt | 500000 | 198.96 | 240.04 | 55.31 | 1.21x |
| lists | 100000 | 30.97 | 60.86 | 36.36 | 1.97x |

In the standard run, compiling and linking `adt.hs` once took 838.4 ms with FastHs `-O2`, 1057.7 ms with GHC `-O2` and 606.4 ms with GHC `-O0`. Emitting the compiler's own LLVM IR (`-O1 -S`) took 1809.7 ms. The four FastHs `-O2` executables ranged from 16,624 to 21,040 bytes and GHC's from 1,335,752 to 1,337,488 bytes.

## Native platform measurements

These historical results include a retired Intel Mac runner. Current macOS builds require Apple Silicon.

Each cell shows **FastHs / C** in milliseconds at `-O2` on the same runner, using the standard inputs and the fastest of three runs. Each row uses different hardware. Windows used LLVM clang 20.1.8, both macOS targets used Apple clang 17.0.0 and Linux used Ubuntu clang 18.1.3.

| Host | fib 32 | loop 5000000 | adt 50000 | lists 50000 |
|---|---:|---:|---:|---:|
| Windows x64 · AMD | 10.70 / 10.05 | 10.26 / 9.80 | 18.53 / 8.33 | 15.94 / 23.96 |
| macOS arm64 · Apple M1 VM | 12.62 / 12.48 | 9.06 / 9.75 | 63.50 / 12.34 | 23.14 / 22.10 |
| macOS x86-64 · Core i7-8700B | 25.72 / 19.83 | 16.03 / 17.39 | 32.42 / 16.63 | 27.88 / 37.56 |
| Linux x86-64 · Xeon 6975P-C | 5.61 / 6.17 | 4.61 / 4.94 | 17.46 / 6.24 | 8.71 / 15.18 |

## Upstream Hackage library benchmarks (FastHs `-O2` vs GHC 9.12.4 `-O2`)

Measured on Linux x86-64 (Intel Core i7-9750H, Ubuntu clang 18.1.3, GHC 9.12.4.20261102), compiling unmodified upstream Hackage sources (`dlist-1.0`, `filepath-1.4.2.2`, `transformers-0.6.1.1`, `parsec-3.1.18.0`) with identical benchmark drivers and verified byte-identical stdout. Fastest wall-clock time / max peak RSS across 5 runs (all FastHs executables have zero `malloc`/`free` imports):

| Library | Workload | FastHs `-O2` (ms / KiB) | GHC 9.12.4 `-O2` (ms / KiB) | Speedup (GHC / FastHs) | RSS (GHC / FastHs) | Binary (FHS / GHC) |
|---|---|---:|---:|---:|---:|---:|
| `dlist-1.0` | 5,000 elems × 500 rounds (5M ops) | 49.3 / 1,724 | 158.1 / 9,512 | **3.20x** | **5.52x** | 38.1 KB / 1.32 MB |
| `filepath-1.4.2.2` | 50,000 POSIX+Windows path pipelines | 358.0 / 4,204 | 1,764.0 / 9,584 | **4.93x** | **2.28x** | 89.5 KB / 1.46 MB |
| `transformers-0.6.1.1` | 20M steps in `ReaderT+StateT+ExceptT+Identity` | 94.4 / 1,340 | 385.7 / 9,280 | **4.09x** | **6.93x** | 38.0 KB / 1.32 MB |
| `parsec-3.1.18.0` (`String`) | 20,000 structured records (~360 KB) | 21.7 / 4,364 | 34.7 / 9,644 | **1.60x** | **2.21x** | 189.7 KB / 1.43 MB |
| `parsec-3.1.18.0` (`ByteString`) | 20,000 structured records (~360 KB) | 22.8 / 4,500 | 45.7 / 9,500 | **2.01x** | **2.11x** | 197.9 KB / 1.43 MB |

## Reproducing the results

On Linux or macOS, run these commands from the checkout. The benchmark requires Python 3.9+ and `/usr/bin/time`. GHC is an optional comparison.

```sh
RUNS=5 make bench
RUNS=3 BENCH_LIST='fib:38 loop:100000000 adt:500000 lists:100000' \
  BENCH_OUT=bench/results-heavy.md make bench
```

The same runner works from Windows PowerShell. `BENCH_OUT` selects the report path and defaults to `bench/results.md`. Memory is the maximum working set on Windows or peak RSS on POSIX, expressed in KiB. Every measured execution is checked against the numeric C output.

```powershell
$env:RUNS = '5'
python bench/run.py
```
