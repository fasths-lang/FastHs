# FastHs KUDA port

This is an optional Linux x86-64 and WSL2 library. The [EwokOS overview](https://github.com/MisaZhu/ewokos/tree/master) describes the original split between a driver core and board backends. We imported the [KUDA sources](https://github.com/MisaZhu/ewokos.projects/tree/4f31cad6ba5899ce7db02a850832fb79d36b7293/kuda/libs/kuda) from the `projects` submodule pinned at `4f31cad6ba5899ce7db02a850832fb79d36b7293`. See [Apache-2.0](upstream/LICENSE) and the repository [NOTICE](../../NOTICE).

## Build and use

Run these commands at the FastHs root with GNU Make, Python 3.9+ and Clang 18+ built with the NVPTX backend. The build requires no device, CUDA SDK or nvcc. The program loads `libcuda.so.1` at runtime.

```sh
make bin/fhs kuda
bin/fhs -O2 --recursion-limit=4096 examples/llm/TinyGPT.hs -o build/tiny
FASTHS_KUDA=cpu build/tiny
FASTHS_KUDA=cuda build/tiny
```

The compiler links `build/libkuda.a` and its system dependencies when the reachable program uses `withKUDA`. The default `FASTHS_KUDA=auto` probes CUDA device 0. Use `CUDA_VISIBLE_DEVICES` to select a different physical device. The PTX target is SM 7.0. If the driver, device or required capability is absent, auto mode selects the CPU simulator. A forced CUDA request fails in that case. Errors after backend selection propagate to the caller.

## Native stack checks

Use the same Clang when building and linking. After switching compilers, run `make -B kuda`.
For each FastHs link the verifier rebuilds the pinned sources privately, compares the
archive bytes and links the private copy. It checks both static backend tables,
the built-in simulator invocations and the matrix worker on separate main and
worker stack budgets. Inspect `native_stack.kuda` and `native_stack.entries` with
`bin/fhs verify --json -O2 --recursion-limit=4096 tests/kuda.hs -o build/probe`.
The example limit bounds growing recursive calls. Exceeding it stops execution.

The ordinary Linux profile admits the bundled tensor signatures and the system
clock. Other FFI, exported callbacks, custom archives and closed resource
contracts are outside this profile. The driver and libc must fit the external
reserve without calling back into FastHs. Device code, driver internals and
standalone C clients are outside the certificate. `make test-kuda` runs CPU
checks, including rejected builds. `make test-kuda-gpu` requires a real device.

## C interface

C applications can use the original [driver API](upstream/include/kuda.h). This example exercises memory, kernel launch, streams, events, a stale handle and, on a recent driver, a custom PTX module.

```sh
clang -Irt/kuda/upstream/include tests/kuda_driver.c build/libkuda.a -ldl -lm -o build/driver
build/driver
```

Use `kuModuleLoadData(&mod, &kuda_sim_module_ops)` on either backend. Only trusted in-process C descriptors belong in this API. The CUDA backend also accepts trusted PTX and cubin input via the [CUDA module API](https://docs.nvidia.com/cuda/cuda-driver-api/group__CUDA__MODULE.html). Additional named kernels require [cuFuncGetParamInfo](https://docs.nvidia.com/cuda/cuda-driver-api/group__CUDA__EXEC.html) and must fit the KUDA parameter and function limits. The simulator runs CPU twins, including C descriptors supplied by an application. It cannot execute arbitrary PTX. The C layer follows the upstream single-owner model. The CUDA backend permits one active context, and occupancy is an estimate from the upstream device model.

## Imported code and modifications

* `upstream/src` contains the core driver, simulator and container readers. The port adds backend selection, on-demand kernel lookup, a guard against treating file bytes as host pointers, and strong backend bindings for one archive. The public headers describe this subset.
* `upstream/ops` includes nine dual-source kernels. We adapted the host math includes for a freestanding CUDA build and removed debug printing from RMSNorm. The original board-specific binaries, firmware, QMD builder, graphics and quantized inference stacks are outside this port.
* `cuda.c` implements the Linux backend. `kernels.cu` and `train.cu` add tiled matrix products, training derivatives and Qwen operations. Clang generates PTX once, then `ptx.S` embeds it. `device.h` provides the small set of math and warp operations used by these kernels. Approximate GPU math and fused operations can differ slightly from CPU results.
* `descriptors.py` derives the simulator's packing table from the C signatures. Use simple scalar or pointer arguments and per-thread independent code for new CPU twins. A kernel requiring block cooperation needs a separate CPU implementation, as in `mm`. The driver checks layouts against the CUDA function metadata when supported.
* `tensor.c` and `qwen.c` connect the [FastHs API](../../lib/Control/KUDA.hs) to the driver. The CPU matrix implementation borrows the FastHs pool for larger products. A standalone C program uses a single CPU thread. Native KUDA handles and simulation buffers use C allocation. CUDA buffers belong to the context. FastHs values continue to use their own regions.

See the [KUDA guide and benchmark](../../docs/KUDA.md). Run `make test-kuda` for portable CPU checks on Linux and `make test-kuda-gpu` to require an actual GPU.
