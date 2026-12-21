# Reusable buffers and linear solves

Measure buffer operations separately from allocation and distinguish factorization, iteration and repeated solves. The [API notes](../../docs/FLOW.md) describe when the prepared state can be reused.

Run the archived checks first. Live comparisons require Linux x86-64 with AVX2 and FMA, Eigen, and the dependencies used by the [Studio benchmarks](../studio/README.md). Select a CPU available to the process.

~~~sh
make all test-flow test-studio
python3 bench/flow/media.py --replay
python3 bench/flow/linear.py --replay --require-lead
python3 bench/flow/media.py --core 2 --rounds 15 --out build/flow/recheck
python3 bench/flow/linear.py --core 2 --rounds 15 --out build/flow/recheck
~~~

The optional `--require-lead` check needs both comparison builds and at least 15 rounds at every scale. A tie fails. The first observation is kept separately in `first_ns` or `first_solve_ns`. Check [archived results](results/) before using a published ranking for another system.
