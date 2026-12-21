# Calling R packages

[Statistics.CRAN](../lib/Statistics/CRAN.hs) calls exported R functions and can retain remote objects for later calls in the same session. Native [statistics](STATISTICS.md) work independently.

## Run the example

Use Python 3 and a local `Rscript`. Package installation uses the configured repository and can require a compiler, Fortran or platform libraries. Review the selected packages before installing them. The project library defaults to `build/cran-library`.

~~~sh
python3 tools/cran/cran.py init
python3 tools/cran/cran.py deps ggplot2
python3 tools/cran/cran.py install matrixStats RColorBrewer ggplot2
python3 tools/cran/cran.py installed
bin/fhs -O2 --recursion-limit=4096 examples/numeric/CRAN.hs -o build/cran-example
python3 tools/cran/cran.py run -- ./build/cran-example
~~~

The [example](../examples/numeric/CRAN.hs) computes a weighted median and plots observed and fitted values. It overwrites `poisson.svg` in the working directory. Record the R version and installed package versions when comparing output.

## Session boundaries

Copy small JSON results back to FastHs. Keep large models and plots in R and reuse their handles while the session is alive. Rebuild objects after a restart. R's allocator and package code are outside native FastHs resource proofs. Use `make test-cran` for the bridge checks.
