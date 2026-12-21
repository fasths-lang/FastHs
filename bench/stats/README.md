# Statistics benchmarks

Compare the [FastHs](Bench.hs), [R](peer.R), [C++](peer.cpp), [Rust](peer.rs) and [Python](run.py) implementations and the [generalized linear model](GLM.hs) driver. Refer to the [statistics guide](../../docs/STATISTICS.md) for conventions. Check missing observations, quantile definitions and variance denominators before comparing throughput.

~~~sh
python3 bench/stats/test_runner.py
python3 bench/stats/run.py --replay --out bench/stats/results/windows-1048576.json
python3 bench/stats/run_glm.py --replay --out bench/stats/results/windows-glm.json
~~~

The [archives](results/) record the Windows environment. Run each driver with `--help` for the peer executable paths and output options on a new machine.
