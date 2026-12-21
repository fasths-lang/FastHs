# Reusable buffers and numerical solvers

[Mix.hs](../examples/flow/Mix.hs) demonstrates processing PCM blocks. [Data.Media.Buffer](../lib/Data/Media/Buffer.hs) allocates fixed-length mutable byte storage in a region. Allocate before the block loop, carry the valid length separately and check the last partial block. Views must not escape the owning region.

For general real matrices use [Numeric.Schur](../lib/Numeric/Schur.hs). Validate the reconstruction and orthogonality of the basis. Compare complex-conjugate eigenvalues as pairs and account for block ordering. For sparse matrices start with [Numeric.Sparse](../lib/Numeric/Sparse.hs) and the [linear examples](../bench/flow/Linear.hs). A solver reaching the iteration budget is not evidence of convergence. Inspect the residual, preconditioner and matrix assumptions.

Install the [scientific test dependencies](STUDIO.md#local-checks) and run `make test-flow`. This includes native kernels, independent numerical checks, storage behavior and benchmark harness tests. [Replaying old measurements](../bench/flow/README.md) does not time a fresh executable.
