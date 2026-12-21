# Six workloads from kostya/benchmarks

The [archived run](results/) compares FastHs, C, C++ and Rust on two Brainfuck programs, dense matrix multiplication, prime search, Base64 and JSON. Separate the two interpreter inputs. They exercise different control flow. The [report](report.py) distinguishes kernel time, elapsed process time and sampled resident memory.

Rebuild the historical tables with Python. These commands do not rerun a compiler.

~~~sh
mkdir -p build/kostya
python3 bench/kostya/summarize.py > build/kostya/summary.csv
python3 bench/kostya/report.py > build/kostya/report.html
python3 bench/kostya/paired_report.py --out build/kostya/paired
~~~

For new measurements use Linux with the peer compilers and libraries listed in [prepare.py](prepare.py). Preparation downloads pinned dependencies. Reserve loopback port 9001 and leave `/tmp/1.json` free. Run from a Git checkout.

~~~sh
make verify-deps
make all
python3 bench/kostya/prepare.py
python3 bench/kostya/test_bench.py -v
python3 bench/kostya/run.py --out build/kostya/new.jsonl
python3 bench/kostya/run.py --gcc --out build/kostya/new-gcc.jsonl
python3 bench/kostya/summarize.py build/kostya/new.jsonl --gcc build/kostya/new-gcc.jsonl > build/kostya/new.csv
~~~

Read the [paired comparison](OPTIMIZATION.md) and [SIMD notes](SIMD.md) before drawing conclusions across versions.
