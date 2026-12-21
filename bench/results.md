# Benchmark Results

- Host: Linux x86_64, 13th Gen Intel(R) Core(TM) i7-13700
- Clang: Ubuntu clang version 18.1.3 (1ubuntu1)
- FastHs rev: 1bade48
- GHC: The Glorious Glasgow Haskell Compilation System, version 9.4.7
- Repetitions: fastest whole-process wall time / largest peak RSS of 3 runs

## Runtime performance

| Benchmark | Input | FastHs -O2 (ms / KiB) | FastHs -O0 (ms / KiB) | GHC -O2 (ms / KiB) | GHC -O0 (ms / KiB) | C clang -O2 (ms / KiB) | GHC -O2 / FastHs -O2 | FastHs -O2 / C -O2 |
|---|---|---|---|---|---|---|---|---|
| fib | 32 | 4.24 / 1132 | 10.34 / 1132 | 11.61 / 6116 | 71.69 / 10416 | 5.04 / 1512 | 2.74x | 0.84x |
| loop | 5000000 | 3.54 / 1132 | 11.21 / 1132 | 21.51 / 6100 | 111.94 / 10556 | 3.84 / 1512 | 6.08x | 0.92x |
| adt | 50000 | 4.89 / 1132 | 21.94 / 1132 | 21.67 / 10232 | 171.68 / 10588 | 4.91 / 1512 | 4.43x | 1.00x |
| lists | 50000 | 1.19 / 1132 | 4.94 / 1132 | 21.67 / 12104 | 81.91 / 14436 | 12.02 / 5032 | 18.23x | 0.10x |

## Compile time

| Target | Compiler | Wall time (ms) |
|---|---|---:|
| adt.hs | FastHs -O2 | 99.9 |
| adt.hs | GHC -O2 | 338.6 |
| adt.hs | GHC -O0 | 308.2 |
| src/Main.hs | FastHs -O1 -S | 1969.6 |
