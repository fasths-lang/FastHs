# Statistics and graphics

[Statistics.hs](../examples/numeric/Statistics.hs) combines numerical summaries, statistical models and graphics. Use a dedicated output directory for generated files.

~~~sh
bin/fhs -O2 --recursion-limit=2048 examples/numeric/Statistics.hs -o build/stats
mkdir -p build/plots
(cd build/plots && ../stats)
~~~

## Selecting an API

- [Sample statistics](../lib/Statistics/Sample.hs) include several quantile definitions. Choose the same convention in the reference implementation, especially for small samples.
- [Distributions](../lib/Statistics/Distribution.hs), [exact tests](../lib/Statistics/Exact.hs) and [inference](../lib/Statistics/Inference.hs) have distinct input assumptions. Check tails, support and degenerate samples.
- For a [generalized linear model](../lib/Statistics/GLM.hs), compare fitted values and convergence as well as coefficients. A singular design or separated classes can make coefficients unstable.
- [Column batches](../lib/Statistics/Batch.hs) provide a separate interface for repeated computations. Report construction and conversion costs separately.

## Verification

`make test-stats` runs the reference, GLM, native and SVG checks. Inspect [the reference driver](../tests/stats_reference.py) for its external dependencies. See [reproduction commands](../bench/stats/README.md) for the comparison with R, C++ and Rust. The optional [R bridge](CRAN.md) has a separate installation and runtime.
