# Benchmark Results

- Host: Linux x86_64, Intel(R) Core(TM) Ultra 9 285K
- Clang: Ubuntu clang version 18.1.3 (1ubuntu1)
- FastHs rev: dadbe4a
- GHC: The Glorious Glasgow Haskell Compilation System, version 9.4.7
- FastHs fib uses `--recursion-limit=64` at both optimization levels.
- Repetitions: fastest whole-process wall time / largest peak RSS of 9 runs

## Runtime performance

| Benchmark | Input | FastHs -O2 (ms / KiB) | FastHs -O0 (ms / KiB) | GHC -O2 (ms / KiB) | GHC -O0 (ms / KiB) | C clang -O2 (ms / KiB) | GHC -O2 / FastHs -O2 | FastHs -O2 / C -O2 |
|---|---|---|---|---|---|---|---|---|
| fib | 32 | 0.57 / 1192 | 7.34 / 1192 | 10.81 / 6496 | 51.26 / 10588 | 3.02 / 1576 | 18.89x | 0.19x |
| loop | 5000000 | 0.58 / 1192 | 9.26 / 1192 | 10.79 / 6440 | 71.44 / 10612 | 3.27 / 1576 | 18.72x | 0.18x |
| adt | 50000 | 4.06 / 1192 | 16.80 / 1192 | 20.96 / 10316 | 121.47 / 10656 | 4.14 / 1576 | 5.16x | 0.98x |
| lists | 50000 | 0.59 / 1192 | 4.27 / 1192 | 10.90 / 12240 | 61.58 / 14472 | 8.81 / 5032 | 18.58x | 0.07x |

## Compile time

| Target | Compiler | Wall time (ms) |
|---|---|---:|
| adt.hs | FastHs -O2 | 470.6 |
| adt.hs | GHC -O2 | 221.1 |
| adt.hs | GHC -O0 | 189.9 |
| src/Main.hs | FastHs -O1 -S | 2471.9 |
