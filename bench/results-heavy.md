# Benchmark Results

- Host: Linux x86_64, Intel(R) Core(TM) i7-9750H CPU @ 2.60GHz
- Clang: Ubuntu clang version 18.1.3 (1ubuntu1)
- FastHs rev: 6ee7ac5
- GHC: The Glorious Glasgow Haskell Compilation System, version 9.12.4.20261102
- Repetitions: fastest whole-process wall time / largest peak RSS of 3 runs

## Runtime performance

| Benchmark | Input | FastHs -O2 (ms / KiB) | FastHs -O0 (ms / KiB) | GHC -O2 (ms / KiB) | GHC -O0 (ms / KiB) | C clang -O2 (ms / KiB) | GHC -O2 / FastHs -O2 | FastHs -O2 / C -O2 |
|---|---|---|---|---|---|---|---|---|
| fib | 38 | 109.24 / 1380 | 404.41 / 1380 | 278.90 / 5208 | 2524.70 / 9448 | 120.09 / 1700 | 2.55x | 0.91x |
| loop | 100000000 | 106.99 / 1380 | 1041.93 / 1380 | 701.09 / 5292 | 4333.05 / 9324 | 108.94 / 1700 | 6.55x | 0.98x |
| adt | 500000 | 198.96 / 1380 | 1493.49 / 1384 | 240.04 / 9320 | 4022.69 / 9348 | 55.31 / 1700 | 1.21x | 3.60x |
| lists | 100000 | 30.97 / 3816 | 228.52 / 3824 | 60.86 / 14444 | 398.07 / 14892 | 36.36 / 8740 | 1.97x | 0.85x |

## Compile time

| Target | Compiler | Wall time (ms) |
|---|---|---:|
| adt.hs | FastHs -O2 | 708.0 |
| adt.hs | GHC -O2 | 753.7 |
| adt.hs | GHC -O0 | 660.9 |
| src/Main.hs | FastHs -O1 -S | 1794.6 |
