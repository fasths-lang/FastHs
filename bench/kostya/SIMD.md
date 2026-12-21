# SIMD reruns

After [preparing the peers](README.md), pin the process to an available core. Keep the [SIMD results](results/simd.csv) separate from scalar runs. Vector dispatch depends on the target and CPU.

~~~sh
python3 bench/kostya/run.py --simd --rounds 5 --cpu 2 --out build/kostya/recheck.jsonl
python3 bench/kostya/summarize.py --simd build/kostya/recheck.jsonl
python3 bench/kostya/test_bench.py -v
~~~

[Runtime differential tests](../../tests/simd_runtime.c) compare bytes, full matrices and decimal conversions. See the [numeric API notes](../../docs/NUMERICS.md) for input limits.
