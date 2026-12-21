# FastHs public preview performance · 21 December 2026

Measured [dadbe4a](https://github.com/fasths-lang/FastHs/commit/dadbe4a12ef33b0098d1c3939a12079088f193d4) on one Core Ultra 9 285K workstation. [Download or filter the 1,110-row table](summary.csv) for individual timings, dispersion, memory and paired comparisons. [Reproduce the measurements](REPRODUCE.md) or check the [original plan](../PLAN.md).

**Release assessment.** The 15 portable runtime inputs showed no conclusive change against the earlier development tag. Both paired 11-kernel comparisons passed the repository's Rattle thresholds. The largest caveat is an optimized system-libc build of `fhgrep` that the native verifier refuses. This also happens on the immediate parent. Keep this limitation in the release notes. No cross-platform release approval or universal performance ranking follows from these measurements.

## What changed in the latest commit

The [change to stack verification](https://github.com/fasths-lang/FastHs/compare/5950afd...dadbe4a) affects builds. The three input programs below produced identical LLVM IR, executables, entry stack bounds, frame bounds and outputs under the parent and candidate. Both trees used their own verifier with identical compiler and runtime inputs. A first diagnostic run found two absolute directory names in SIMD diagnostic constants. The final run uses the same relative library path for that case.

[Verified build times](verify.json) include the full compiler, verifier and link. Each median uses 30 builds with fresh output directories. Intervals compare candidate time divided by parent time.

| Program | Earlier rc.1 ms | Parent 5950afd ms | Candidate ms | Candidate vs parent | Paired 95% interval |
|---|---:|---:|---:|---:|---:|
| Arithmetic | 508.78 | 448.49 | 438.40 | −2.25% | 0.943–1.012 |
| Scalar contracts | 499.74 | 447.34 | 438.16 | −2.05% | 0.950–1.009 |
| Parallel SIMD | 1,097.61 | 1,045.31 | 1,021.76 | −2.25% | 0.961–1.0004 |

All three intervals include 1. The reduction versus the older tag is 6.9–13.8%, spanning multiple changes. The data cannot attribute that gain to the last commit alone.

[Clean-output builds](build.json) include verification for FastHs. All products were run on held-out inputs. The Rust file specializes the shared CLI to a fixed job. Binary sizes are on-disk bytes with the toolchains' own linking and stripping defaults. Build RSS is a separate GNU time observation.

| CLI | FastHs ms | Clang ms | Rust ms | GHC ms | FastHs bytes | Build RSS KiB |
|---|---:|---:|---:|---:|---:|---:|
| Fibonacci | 467.69 | 34.10 | 91.51 | 210.71 | 16,904 | 117,408 |
| Remainder | 474.54 | 35.77 | 93.10 | 218.89 | 16,904 | 117,328 |
| Collatz | 476.02 | 35.87 | 96.09 | 220.96 | 16,904 | 117,368 |
| List reduction | 476.10 | 37.38 | 97.48 | 299.36 | 16,952 | 117,484 |

- [Incremental compilation](incremental.json) emitted IR for 11 modules in 42.06 ms from a fresh process, 15.59 ms after a leaf edit, and 0.452 ms unchanged. Nine observations each. Final linking is outside these times.
- [Design review](design.json) took 72.33 ms for a signature-only graph, 675.68 ms for example tests, 112.32 ms for the delivery graph with evidence, 34.74 ms for task extraction, 106.11 ms for rewiring, 629.38 ms for a scalar proof and 103.46 ms for its graph. Each command ran nine times after one warm-up.
- [Recursion decisions](proof.json) matched all four expected outcomes on input 20. Optimized Fibonacci printed 6765 with 1,120 bytes and 7 frames. Unbounded `-O0` was refused. A limit of 4 produced a guard failure at runtime with bounds of 1,792 bytes and 11 frames. A limit of 64 printed 6765 with 12,352 bytes and 71 frames.

## Portable single-core runtime

[All 15 inputs](core.json) total 2,310 timed processes plus separate warm-ups, boundary checks and memory runs. Whole-process medians in milliseconds include startup, input preparation inside the program and teardown. RSS is the maximum of three untimed FastHs runs. A dash marks a missing peer.

| Workload | Input | FastHs | C | Rust | GHC | Earlier rc.1 | FastHs KiB |
|---|---:|---:|---:|---:|---:|---:|---:|
| Fibonacci | 25 | 0.2720 | 0.3719 | 0.4301 | 0.9290 | 0.2759 | 1,192 |
| Fibonacci | 31 | 0.2915 | 2.0548 | 2.0246 | 10.5572 | 0.2866 | 1,192 |
| Fibonacci | 38 | 0.4547 | 51.7041 | 50.6468 | 110.9868 | 0.4699 | 1,192 |
| Weighted remainder | 1,000,001 | 0.3050 | 0.8776 | 0.9964 | 10.6858 | 0.3235 | 1,192 |
| Weighted remainder | 100,000,000 | 0.5011 | 57.5001 | 58.9895 | 191.1448 | 0.5046 | 1,192 |
| Collatz | 17,411 | 1.5556 | 1.5739 | 1.6795 | 10.7165 | 1.5411 | 1,192 |
| Collatz | 500,000 | 45.1466 | 46.1932 | 45.8492 | 131.2555 | 44.9822 | 1,192 |
| Map, filter, sum × 40 | 8,192 | 0.2692 | 0.3218 | 0.3836 | 0.8659 | 0.2716 | 1,192 |
| Map, filter, sum × 40 | 5,000,000 | 0.4190 | 28.0378 | 26.5107 | 90.9357 | 0.3811 | 1,192 |
| Generated dot product | 8,193 | 0.2738 | 0.3036 | 0.3687 | — | 0.2704 | 1,228 |
| Generated dot product | 2,000,003 | 2.2352 | 11.2902 | 11.4973 | — | 2.2426 | 1,228 |
| Sieve | 65,537 | 0.5542 | 0.5532 | 0.6219 | — | 0.5666 | 1,804 |
| Sieve | 2,000,003 | 12.6803 | 12.3995 | 12.6559 | — | 12.7307 | 16,780 |
| ASCII lines | 8,192 | 0.7015 | 0.4889 | 0.6402 | 20.7527 | 0.7398 | 1,200 |
| ASCII lines | 131,072 | 7.4219 | 4.3867 | 5.2773 | 211.3864 | 7.3409 | 1,200 |

The larger file contains 33,554,431 bytes in 131,072 lines of 255 ASCII characters each. The final line has no LF. On the larger file, FastHs handled about 4,312 MiB/s with warm filesystem caches. Its time was 1.69× C's and 1.41× Rust's. The larger dot product took 1.12 ns per generated pair including process startup. Its fused input generation and small RSS make this a poor estimate for reading two existing arrays.

### Algorithm controls

The emitted IR reduces the Fibonacci recurrence, groups the remainder loop by seven and uses an arithmetic sum for the list reduction. An independent [second series](ports.json) timed hand-reduced C alongside FastHs and the [OCaml](ports.ml) and [Zig](ports.zig) ports. The three large formula comparisons were all inconclusive. For short cases process overhead dominates.

| Input | FastHs ms | OCaml ms | Zig ms | Reduced C ms |
|---|---:|---:|---:|---:|
| Fibonacci 38 | 0.4670 | 87.0914 | 52.2956 | 0.4848 |
| Remainder 100M | 0.4925 | 66.2691 | 58.2531 | 0.5043 |
| Collatz 500k | 46.4883 | 122.3487 | 47.2009 | — |
| List 5M × 40 | 0.3805 | 93.5239 | 26.0911 | 0.4524 |

The [dependent batch](batch.json) combines related kernels with 3 million changing inputs. Default FastHs took 82.42 ms and hand-reduced C took 85.46 ms. The separate [make bench smoke report](make-bench.md) uses minima, unlike the medians above.

## Matched x86-64-v3 kernels

[Batch A](a.json) and [batch B](b.json) each used a fresh series of three seeds and 45 measured processes per implementation and input. The [repository scorer](../rattle/score.py) accepted the pair. Each ratio below is the geometric mean of per-case FastHs median time divided by peer median time. Each case carries the same weight.

| Ratio or count | A | B |
|---|---:|---:|
| Small vs Rattle | 0.8575 | 0.8579 |
| Large vs Rattle | 0.6546 | 0.6533 |
| Large vs Rattle, excluding dot | 0.7319 | 0.7313 |
| Large vs release Rust | 0.6537 | 0.6512 |
| Large, lower median vs Rattle | 10/11 | 10/11 |
| Large, lower by at least 5% with interval below 1 vs Rattle | 8/11 | 8/11 |

The large inputs saved 34.54% and 34.67% of elapsed time against Rattle by this metric. GCD and lower bound were close. Sieve took 3.3–3.6% longer. The pipeline exploits periodicity (65,521), and the dot product fuses generation. Both have an outsized effect. As a sensitivity check, dropping both leaves ratios of 0.8666 and 0.8638 for the other nine large inputs. This subset was selected after measuring. Small inputs had 8 and 7 lower medians respectively. Minimal process times favored Rattle, 0.159 vs 0.252 ms in A and 0.158 vs 0.256 ms in B.

| Large workload | Input | A FastHs ms | A Rattle ms | A Rust ms | B FastHs ms | B Rattle ms |
|---|---:|---:|---:|---:|---:|---:|
| Collatz | 400,000 | 36.336 | 43.025 | 36.721 | 36.174 | 42.428 |
| GCD | 800,003 | 27.390 | 27.579 | 27.890 | 26.795 | 27.028 |
| Sieve | 2,000,003 | 12.372 | 11.973 | 11.986 | 12.695 | 12.253 |
| Generated dot | 2,000,003 | 2.497 | 11.640 | 10.565 | 2.508 | 11.866 |
| Histogram | 16,000,003 | 8.270 | 8.831 | 7.843 | 8.463 | 9.094 |
| Levenshtein | 5,003 | 18.439 | 22.357 | 13.423 | 18.857 | 22.683 |
| Matrix | 384 | 4.431 | 5.926 | 8.037 | 4.272 | 5.685 |
| Sort | 800,003 | 5.442 | 8.705 | 8.816 | 5.431 | 8.735 |
| Integral | 16,000,003 | 6.218 | 6.873 | 11.131 | 5.828 | 6.603 |
| Pipeline | 3,000,003 | 0.347 | 2.167 | 2.361 | 0.329 | 2.012 |
| Lower bound | 500,003 | 39.419 | 40.484 | 40.584 | 38.823 | 40.530 |

Rust here uses the release configuration. The CSV also contains the checked Rust configuration and separate FastHs variants. For example, release Rust has a clear lead over FastHs on Levenshtein. The portable series uses different drivers and flags.

### Compression and decompression

The zlib interoperability checks passed across the 10 inputs in each of six rounds. The compression workloads are outside the 11-kernel score. On random data FastHs took 9.30× and 8.99× as long to decompress. This is the largest consistent weakness across the application comparisons.

| 1 MiB input | A FastHs ms | A Rattle ms | B FastHs ms | B Rattle ms |
|---|---:|---:|---:|---:|
| Random, compress | 13.189 | 3.427 | 13.272 | 3.539 |
| Random, decompress | 14.336 | 1.542 | 14.235 | 1.583 |
| Four symbols, decompress | 21.032 | 1.469 | 21.082 | 1.483 |
| Repeating, decompress | 7.893 | 1.055 | 8.061 | 1.111 |

## Parallel execution and message latency

The [100M element hash](parallel.json) took 61.301 ms serially. With 1, 2, 4 and 8 participants it took 30.501, 15.781, 8.382 and 5.468 ms. The 11.21× gain against serial includes vectorization. Scaling from one to eight participants gives 5.58×. The channel program delivered one million messages in 4.059 ms including startup, about 246 million messages/s.

A [second test](channel.json) linked the runtime object to a [C driver](channel.c) and compared it to a C11 queue on CPUs 2 and 3. Both used capacity 1,024. Each instrumented block sampled one in ten messages, with 30 blocks yielding three million observations per implementation. Values below are medians of block metrics. Timestamping itself adds visible overhead.

| Implementation | Uninstrumented ms | Instrumented ms | p50 µs | p99 µs | p99.9 µs |
|---|---:|---:|---:|---:|---:|
| FastHs runtime | 2.746 | 4.313 | 1.859 | 3.463 | 9.923 |
| C11 | 4.047 | 7.752 | 7.638 | 11.041 | 29.076 |

## GPU and Windows numerics

[KUDA on an RTX 5070 Ti](kuda.json) used 15 samples for FP32 square matrix products. Each number is a median in milliseconds. The GPU column includes synchronization. The last two columns include copies.

| Dimension | CPU | GPU | CPU with copies | GPU with copies |
|---|---:|---:|---:|---:|
| 32 | 0.00175 | 0.01889 | 0.00180 | 0.08391 |
| 1,024 | 4.00009 | 0.09431 | 4.80061 | 0.84309 |

At 1,024 the compute ratio was 42.41×, falling to 5.69× with copies. A [separate sweep](scale.json) at 4,096 reached 4.064 ms (33.82 TFLOP/s at 2n³) or 22.528 ms with copies across 33 observations. There was no cuBLAS comparison. Small jobs can lose time on the GPU. TinyGPT training for 600 steps took 215.39 ms on CPU and 239.78 ms on GPU. End-to-end medians were 226.96 and 440.57 ms respectively.

The [native Windows suite](windows.json) covered 57 cases and 2,376 measured process trials. The groups were numeric (22), stream (11), studio (10), linear (8) and reverse (6). The selected medians use the primary internal timer. Warm repetitions and separate solve times appear in the CSV.

| Workload | FastHs default ms | Other FastHs ms | Peer medians in ms |
|---|---:|---:|---|
| FP64 GEMM, 128 | 0.0902 | — | MKL 0.1228, OpenBLAS 0.0938 |
| FP64 GEMM, 384 | 2.3240 | — | MKL 2.3754, OpenBLAS 2.5914 |
| FP64 GEMM, 1,024 | 47.6946 | 44.4272 fast | MKL 45.0287, OpenBLAS 45.6628 |
| FP64 GEMM, 1,500 | 145.9278 | 128.6478 fast | MKL 137.4297, OpenBLAS 141.2987 |
| FP64 GEMM, 1,536 | 158.7438 | 133.6489 fast | MKL 147.1608, OpenBLAS 151.7184, Eigen 167.7740, Rust 214.6615 |
| Forward AD, 4M | 7.2192 | 3.6132 direct | Boost 7.2192, Rust autodiff 3.8070 |
| Reverse gradient, 8,192 | 0.2528 | 0.2529 expression | CppAD 0.4224 |
| Hessian-vector, 8,192 | 0.5332 | 0.4885 expression | CppAD 0.7592 |
| Conjugate gradient, 8,192 | 0.1607 | — | Eigen 0.5009 |

The fast GEMM and direct derivative are explicit variants. At 1,024, 1,500 and 1,536 the default GEMM took longer than MKL and OpenBLAS. Comparisons depend on precision, operation order and library configuration.

## 3D and physics

[Single-core scene times](studio.json) are medians of nine observations, in milliseconds. The engines have different solvers and collision behavior. The comparison covers only these scenes. No Blender benchmark ran in this study.

| Scene | Bodies | FastHs | Bullet 3.24 | ODE 0.16.2 |
|---|---:|---:|---:|---:|
| Free fall | 576 | 5.420 | 44.508 | 18.730 |
| Spheres and floor | 576 | 15.035 | 73.457 | 44.310 |
| Four-box stacks | 256 | 17.535 | 77.196 | 91.105 |
| Mixed spinning | 256 | 23.390 | 62.954 | 32.652 |

The 960 × 540 viewport took 1.732 ms compared with 3.840 ms on the reference path. Eleven pixels differed at boundaries.

## Applications and release caveats

- [JSON columns](applications.json) with 524,288 generated rows and 20,189,206 bytes took 22.570 ms for xyz keys and 22.416 ms for zxy keys. Means were checked against exact sums.
- Repeated in-memory Base64 processing of 1 GiB of raw input took 30.994 ms to encode and 29.648 ms to decode. Each pass reused a 128 KiB input. The timing checks cover lengths. They cannot establish byte-level correctness on arbitrary data.
- The interpreter ran bench.b in 143.953 ms and mandel.b in 3,805.543 ms with checksums 23280 and 11962. These medians use five samples each.
- [Static musl search](search.json) passed 201 fixtures. Across the 64 and 512 MiB suites, FastHs had lower medians than ripgrep 14.1.0 in 19/20 and 17/20 queries. Seventeen in each met the 5% and interval rule. Some queries inspect source files or stop early. On the large 512 MiB file, counting `Int` took 52.35 vs 64.02 ms single-threaded. Counting `strSlice` took 40.12 vs 33.87 ms single-threaded, or 13.76 vs 37.07 ms with four workers. Caches were warm. Every measured search checked stdout and exit status.
- **Build limitation.** The timed musl recipe emits IR with `-S` and links externally. It provides no final native stack certificate. In the [system-libc build check](search_build.json), `-O2 -march=x86-64-v3` refused an unsupported `andn` instruction on the candidate and parent. Neither wrote an executable. Baseline x86-64 encountered recursive stack growth. A v3 limit of 4,096 encountered a control-flow error at `-O2`. At `-O0 -march=x86-64-v3 --recursion-limit=6000` the candidate passed verification and all 201 fixtures, with a 29,299,696-byte stack bound. A limit of 8,192 exceeded the depth budget. Release notes should distinguish the two build paths.

## Scope of evidence

Eleven of the 15 portable input rows use byte-identical executable files between the candidate and the earlier tag. The median of all 15 candidate-to-tag ratios was 0.9960. The largest movement was a 9.95% increase on the large list task with identical executable bytes. The confidence interval includes 1.

The 1,110 rows include variants, repeat batches, operation phases and alternative timers. They are correlated. Some drivers record only summary measures for memory, numerical checks or latencies. The machine ran WSL2 and native Windows. This study does not include macOS, bare-metal Linux, forced cold-cache trials or controlled temperatures. Windows coverage centers on numerical workloads. Some timings of short tasks are dominated by process startup. The dependent batch also falls short of the proposed 100 ms target.

The [plan](../PLAN.md) has additional comparisons. Missing here are GHC incremental and exported-type edits, C/C++/Rust application ports, bgrep, Rayon and C++ parallel peers, and a Rust queue. The sieve checks the count of primes. The application checks do not cover every invalid input. The [bootstrap checks and stack tests](REPRODUCE.md) are separate from a full compiler CI and Z3 audit. No compiler, verifier or runtime code was changed for these results.
