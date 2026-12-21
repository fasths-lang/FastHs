# FastHs language and library tour

[Quick start](../README.md#quick-start) · [Reference](LANGUAGE.md) · [Compiler and runtime](DESIGN.md)

## Effects and dependent types

`Effect [FileSystem, Console] a` permits file and console operations in a `do` block. A wrapper of type `Effect e a -> Effect [Console, e] a` adds console access to its caller's row. The compiler checks these rows and erases them before specialization. Existing `IO` callers can use these actions. [Language rules](LANGUAGE.md#explicit-effects) · [File example](../examples/effects/PrintFile.hs)

[Native dependent types](LANGUAGE.md#native-dependent-types) are enabled by default. Use `foreach` for results indexed by a value and `some` to package a dynamic size with its vector. The [dot product example](../examples/dependent/Dot.hs) checks two sizes before combining the vectors. The [media frame example](../examples/dependent/Frames.hs) combines a format index with a length. [Closed type families](../examples/dependent/Static.hs) compute indices before specialization. The [structural examples](../tests/ok/dependent_structures.hs) include lists, trees, nested `Maybe`, lexicographic recursion and checked mutual recursion.

The checker supports [nested quotient and remainder identities](../tests/ok/dependent_nested_div.hs), [powers and weighted squares](../tests/ok/dependent_powers.hs) and [reasoning about residues](../tests/ok/dependent_congruence.hs). A local recursive function may [change the vector length](../tests/ok/dependent_rec_shape.hs) or [return just one of several indexed inputs](../tests/ok/dependent_projection.hs) without a local signature. The optimizer can track [bounds across branches](../tests/ok/dependent_join.hs), combine [interleaved reductions](../tests/ok/dependent_flow.hs) and vectorize [bitwise folds](../tests/ok/dependent_bits.hs). Compile-time computation includes [kind-polymorphic structural recursion](../tests/ok/dependent_poly_kind.hs), [heterogeneous arguments and polymorphic result kinds](../tests/ok/dependent_multi_kind.hs), [fixed strides and nested sums](../tests/ok/dependent_stride.hs) and [symbolic sums with accumulators](../tests/ok/dependent_cubic.hs).

[Polynomial intervals](../tests/ok/dependent_intervals.hs) and [quadratic projection](../tests/ok/dependent_project.hs) help prove integer bounds. [Structured local contracts](../tests/ok/dependent_structured.hs) can retain several independent indices and [infer required inequalities](../tests/ok/dependent_infer_needs.hs). [Constructor parameters](../tests/ok/dependent_head.hs) allow recursive fields such as `Bush f (f a)`, and [matrix powers](../tests/ok/dependent_companion.hs) evaluate linear recurrences with a known counter and symbolic initial values. [Higher-order slots](../tests/ok/dependent_higher_head.hs) accept `Bush (Pair Bool) Nat`. [Recurrence windows](../tests/ok/dependent_window.hs) handle symbolic offsets, varying coefficients and nonlinear updates. [Matrix dimensions](../tests/ok/dependent_dimensions.hs) and [sparse and media sizes](../tests/ok/dependent_shaped.hs) can determine vector lengths directly.

[Weighted product inequalities](../tests/ok/dependent_geometric.hs) and [recursive contracts across branches](../tests/ok/dependent_branch_join.hs) can be checked without enumerating input lengths. [Higher-order type families](../tests/ok/dependent_functions.hs) accept and return partially applied functions. [Polynomial recurrence formulas](../tests/ok/dependent_certificate.hs) are checked against every base case and the general step.

[Anonymous type-level functions](../tests/ok/dependent_lambda.hs) can capture indices. The compiler can infer [mutual recursion contracts](../tests/ok/dependent_scc.hs) and optimize [independent affine views](../tests/ok/dependent_affine_views.hs) with a runtime dependence check. See [index proofs and their limits](DEPENDENT.md).

## Classes and data types

Use `class` and `instance` for single- and multi-parameter type classes, functional dependencies (`| a -> b`), type equalities (`a ~ b`), higher-kinded type classes (`Semigroup`, `Monoid`, `Functor`, `Applicative`, `Alternative`, `Monad`, `MonadFail`, `MonadPlus`, `Foldable`, `Traversable` with generic `do` notation), flexible contexts/instances, Rank-2 CPS `newtype`s, built-in CPP (`-D`), and kind checking. FastHs compiles unmodified upstream Hackage packages including `dlist-1.0`, `filepath-1.4.2.2`, `transformers-0.6.1.1`, and `parsec-3.1.18.0`. [Type classes & HKT](LANGUAGE.md#type-classes-higher-kinded-types--monads)

`data` and `newtype` can derive structural instances with `deriving (Eq, Ord, Show, Read, Enum, Bounded)`. All `newtype` declarations are uniformly nominal with zero runtime representation overhead. [Deriving instances](LANGUAGE.md#deriving-instances)

## Libraries

`Float` and `Double` support IEEE 754 single and double precision with `Num`, `Real`, `Fractional`, `RealFrac`, and pure IEEE-754 `Floating` (zero `libm` dependency). See the [library index](LANGUAGE.md#3-fastprelude--standard-library-modules) for module names.

- [Numerical and financial libraries](NUMERICS.md) include forward differentiation, adaptive integration, sparse and dense matrices, SVD, exact linear solves, yield curves, options and constrained rebalancing. See the [examples](../examples/numeric), [single-core numerical benchmarks](../bench/numerics/README.md) and [six application benchmarks](../bench/kostya/SIMD.md).
- [Statistics and graphics](STATISTICS.md) cover common distributions, all nine sample quantile types, exact tests, generalized linear models and layered SVG plots. The optional [CRAN interface](CRAN.md) runs third-party packages through local R. See the [native example](../examples/numeric/Statistics.hs), [ggplot2 example](../examples/numeric/CRAN.hs) and [single-core benchmarks](../bench/stats/README.md).
- [Differentiation, scientific computing and media](STUDIO.md) cover reverse gradients, Hessian-vector products, L-BFGS, tensors, ODE solvers, digital filters and offline graphics, audio and video. See the [rendering demo](../examples/studio/Studio.hs) and [C++ and Rust comparisons](../bench/studio/README.md).
- [FastHs Studio 3D](STUDIO3D.md) combines an offline editor with rotational collision sweeps, joints, soft-body surface contacts, two-way sphere, box and triangle mesh coupling, skeletal IK, rational mesh Booleans, UV editing and modifier stacks. Its WebGPU and CPU path tracers support material nodes, dielectric glass and guided denoising. An optional Windows DXR renderer exports stills and turntable movies. Run `make studio3d` or try the [headless demo](../examples/studio3d/Demo.hs). See the [GPU, Blender, Cycles, Bullet and ODE benchmarks](../bench/studio3d/README.md).
- [Reusable media buffers and linear solvers](FLOW.md) cover aligned region storage, real Schur decomposition, sparse LDLᵀ, Jacobi CG and BiCGSTAB. See the [PCM mixer](../examples/flow/Mix.hs), [single-core benchmarks](../bench/flow/README.md) and [GPU execution](KUDA.md).
- [Fixed-point arithmetic, fixed-capacity storage and Linux system libraries](SYSTEM_LIBRARIES.md) include checked NUMERIC(38,12), typed units and precision, shared memory, an append log and database drivers. The optional Linux C adapters and client libraries manage resources outside the FastHs region pool. See [native integration tests](../tests/native/run.py) for build and usage examples.
- **Containers, Algorithms & Monad Transformers**: `Data.Map`, `Data.Set`, `Data.IntMap`, `Data.Sequence`, `Data.DList`, `Data.Heap` (leftist Min/Max priority queues & `heapSort`), `Data.Graph` (BFS/DFS/topSort/Kosaraju SCC/Dijkstra), `Data.Trie` (prefix tree & longest-prefix match), `System.FilePath`, `Control.Monad.Trans.{Class,Reader,State,Writer,Except,Maybe}`
- **Parsing, Text & Pretty-Printing**: `Text.Parsec` (Rank-2 CPS), `Text.Regex`, `Text.Pretty` (Wadler-Leijen combinators), `Data.CSV`, `Data.TOML` (TOML v1.0 parser & serializer)
- **JSON, Compression & Encoding**: `Data.Aeson` / `Data.JSON` (RFC 8259 + `ToJSON`/`FromJSON`), `Codec.Compression.Zlib` (pure FastHs RFC 1951 Deflate/Inflate incl. dynamic Huffman, RFC 1950 Zlib & RFC 1952 Gzip), `Data.Digest.CRC32` (CRC-32 IEEE / CRC-32C / Adler-32), `Data.UUID` (RFC 9562 v4/v5/v7), `Data.Base64`, `Data.Hex`
- **Cryptography (NIST/RFC vector verified)**: `Crypto.Hash.{SHA256,SHA512,MD5}`, `Crypto.MAC.HMAC`, `Crypto.KDF.PBKDF2`, `Crypto.Cipher.{AES,ChaCha20}` (incl. ChaCha20-Poly1305 AEAD), `Crypto.Random` (POSIX `/dev/urandom` & Windows CNG `BCryptGenRandom`)
- [**Binary data and wide products**](LANGUAGE.md#binary-data-and-wide-products) include zero-copy record views, endian-aware encoding, native `Int128` and `Word128`, chunked SHA-224/256 and bulk buffer transfers.
- [**Atomic operations and SPSC queues**](CONCURRENCY.md#atomic-integers-and-spsc-queues) support scoped two-worker communication with explicit acquire/release ordering.
- **Networking, Calendar & Utilities**: `Network.URI`, `Network.Socket` (native POSIX & WinSock2 TCP), `Network.HTTP` (HTTP/1.1 client & server), `System.Time` (POSIX `clock_gettime` & Win32 QPC), `Data.Time.Calendar` (O(1) civil calendar & ISO-8601/RFC 3339), `System.Console.GetOpt`. [Floating point and numeric hierarchy](LANGUAGE.md#floating-point-and-numeric-inference)

[Linux backend libraries](BACKEND.md) add readiness polling, scoped requests, bounded database pools, subscriptions, WebSockets, typed handlers and tracing. Run `make test-backend` with the [local dependencies](BACKEND.md).

## Scoped concurrency

[`Control.Concurrent`](CONCURRENCY.md) offers `parGenerate`, `parMap`, `parPair`, `parFoldMap` and a bounded `withChannel` on a reusable native thread pool. Tasks can borrow read-only inputs and finish before the call returns. The compiler checks the worker call graph for mutation, `Ref` captures, region allocation and FFI. Run `python3 bench/parallel.py` to measure scaling and channel throughput.

On x86-64, the default `-O2` build selects parallel kernels at runtime. Use `-march=native` or an explicit x86-64 target for a fixed deployment. An `Int` sum over `parMap` can reduce directly without allocating the mapped list.

The runtime automatically spreads helper threads across allowed CPUs, waits with UMWAIT and tries TSX RTM for work stealing where supported. Run `FASTHS_HW=off ./app` to use OS scheduling, software waits, CAS and baseline SIMD. Set `FASTHS_AFFINITY=off`, `FASTHS_WAIT=off` or `FASTHS_STEAL=off` to disable just one of the three new defaults. See [runtime options](CONCURRENCY.md) for platform limits.

## GPU parallelism and native language models

On Linux and WSL2, run `make kuda-examples` to build the optional [KUDA library](../rt/kuda/README.md) and two native examples. Programs using `withKUDA` link it automatically. The default selects CUDA on the first visible NVIDIA GPU with compute capability 7.0 or higher, with CPU fallback when the driver or a compatible device is absent. Existing `Control.Concurrent` operations stay on the CPU.

| Module | Guide |
|---|---|
| `Control.KUDA` | [Tensors, device selection and measurements](KUDA.md) |
| `AI.LLM` | [Train a character Transformer from scratch](LLM_FROM_SCRATCH.md) |
| `AI.Qwen` | [Post-train Qwen3.5-2B with LoRA on a 6 GB GPU](QWEN_LORA.md) |

```sh
make kuda-examples
build/tiny
make test-kuda
# With a compatible GPU
make test-kuda-gpu
python3 bench/kuda.py
```

These three additional modules use the external KUDA driver layer, which manages native handles, CPU simulation buffers and device memory and uses the C allocator and libm. The core allocation guarantee applies to FastHs-managed objects. The Qwen example requires a separate weight download and CUDA.
