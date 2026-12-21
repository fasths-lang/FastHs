# Numerical computing

Choose the representation before choosing a solver. Use integer or scaled decimal operations for exact units. Use floating point for continuous models and report an error criterion appropriate to the conditioning of the problem.

~~~sh
bin/fhs -O2 --recursion-limit=1024 examples/numeric/Analysis.hs -o build/analysis
build/analysis
bin/fhs -O2 --recursion-limit=1024 examples/numeric/Sensitivity.hs -o build/sensitivity
build/sensitivity
~~~

| Problem | Start here | Suggested independent check |
|---|---|---|
| Differentiate a scalar function | [Forward derivatives](../lib/Numeric/AutoDiff.hs) · [Reverse derivatives](../lib/Numeric/Reverse.hs) | Compare to an analytic derivative away from singularities. |
| Optimize or integrate | [Quasi-Newton](../lib/Numeric/QuasiNewton.hs) · [Quadrature](../lib/Numeric/Quadrature.hs) · [ODEs](../lib/Numeric/ODE.hs) | Vary starting point and tolerance, inspect convergence. |
| Solve systems | [Factorizations](../lib/Numeric/Factorization.hs) · [SVD](../lib/Numeric/SVD.hs) · [Sparse](../lib/Numeric/Sparse.hs) | Check the residual and sensitivity to input perturbations. |
| Work with dates and cash flows | [Example](../examples/numeric/Finance.hs) · [Yield curves](../lib/Finance/YieldCurve.hs) | Check schedule and units independently of the solver. |
| Process samples | [Statistics](STATISTICS.md) · [Signals](../lib/Numeric/Signal.hs) | Compare against an independent implementation. |

## Performance

Compare [matrix kernels](../bench/numerics/README.md) on the same machine and thread count. Report packing and allocation boundaries. Separate scalar order, reassociated reductions and fused multiply-add. An exactly representable synthetic input can hide differences that appear with cancellation. See [solver and buffer examples](FLOW.md) for other workload shapes.
