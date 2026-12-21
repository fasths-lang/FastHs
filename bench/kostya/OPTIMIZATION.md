# Paired measurement

Inspect the [five-round archive](results/paired.json) with the [report generator](paired_report.py). It compares matching inputs for the earlier and optimized kernels. Speedup is old median divided by new median. A separate JSON variant keeps the application source fixed to isolate library and runtime effects.

~~~sh
mkdir -p build/kostya
python3 bench/kostya/paired_report.py --input bench/kostya/results/paired.json --out build/kostya/paired
~~~

The base release used in this experiment predates the public source tree. Rebuilding that exact historical executable with [baseline.py](baseline.py) requires the archived checkout. Use [the fresh-run procedure](README.md) for a new baseline.

| Workload | Difference to check |
|---|---|
| Interpreter | Include bytecode preparation and verify the full checksum. |
| JSON | Compare the same fields and summation order. Record whether a DOM is built. |
| Primes | Include index construction and verify the ordered results. |
| Base64 | Check both encoded and decoded bytes. |
| Matrix product | Keep each dot product in the same order when comparing blocking strategies. |
