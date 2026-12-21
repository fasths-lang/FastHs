# Scientific and media workloads

[Studio](../../docs/STUDIO.md) covers several workloads. Check each result independently. Replaying the [archive](results/) needs Python, NumPy and matching source digests. Rebuilt binaries may differ because of path, target or toolchain differences.

~~~sh
python3 bench/studio/replay.py --out bench/studio/results
~~~

For a live run, prepare the Eigen headers and native peers, then use an available CPU. The fetch steps require network access.

~~~sh
make all
bash bench/numerics/build.sh --fetch
bash bench/studio/build.sh
bash bench/studio/build_reverse.sh --fetch
python3 bench/studio/test_runner.py
python3 bench/studio/run.py --rounds 15 --core 2 --out build/studio/recheck
python3 bench/studio/reverse.py --rounds 15 --core 2 --out build/studio/recheck
python3 bench/studio/replay.py --out build/studio/recheck --binaries
~~~
