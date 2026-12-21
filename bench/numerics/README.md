# Numerical kernels

The [runner](run.py) compares native kernels using the same inputs, with a separate correctness check. See the [numeric guide](../../docs/NUMERICS.md) for supported operations. The preparation script downloads peer dependencies with `--fetch`.

~~~sh
make all
bash bench/numerics/build.sh --fetch
python3 bench/numerics/test_runner.py
python3 bench/numerics/run.py --cpu 2 --rounds 11 --seed 419 --out build/numerics/recheck
python3 bench/numerics/run.py --replay --out bench/numerics/results
~~~

[Archived matrices](results/) use multiples of 1/128, which make many intermediate products exact. Check cancellation and rounding separately with other distributions before changing reduction order.
