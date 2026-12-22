# KUDA tensors

On Linux x86-64 or WSL2, build with an LLVM toolchain that includes NVPTX. The [native driver](../rt/kuda/README.md) can use the CUDA driver or CPU simulation. A CUDA toolkit is not required to build the examples. A GPU run requires a working driver and a compatible device.

~~~sh
make kuda-examples
FASTHS_KUDA=cpu build/tiny
make test-kuda
~~~

`withKUDA` owns the computation context. Keep tensor use inside that scope. The default selection can fall back to the CPU. To require CUDA, use `FASTHS_KUDA=cuda` or `make test-kuda-gpu`. Record the printed device name. The host simulator and CUDA buffers have their own allocation rules outside the region pool. See [the public API](../lib/Control/KUDA.hs).

## Reading the website chart

The [website chart](../site/index.html#bench) uses the [December preview measurements](https://github.com/fasths-lang/FastHs/blob/cdc8a760a357cef92fefc330cd02e2b51024be0e/bench/release-dadbe4a/README.md) on a Core Ultra 9 285K and RTX 5070 Ti. Toggle transfers to see when copying data changes the result.

The following table shows **archived** FP32 square matrix multiplication medians in milliseconds from nine runs on a Core i7-9750H and GeForce RTX 2060 6 GB under WSL2 Ubuntu 24.04. Resident inputs and operations including transfers answer different questions.

| Side | CPU resident | GPU resident | CPU including copies | GPU including copies |
|---:|---:|---:|---:|---:|
| 32 | 0.0055 | 0.0451 | 0.0056 | 0.1347 |
| 128 | 0.5485 | 0.0547 | 0.6005 | 0.1894 |
| 512 | 4.4403 | 0.8184 | 5.0794 | 1.7077 |
| 1024 | 40.3662 | 5.8751 | 42.6500 | 9.4387 |

The ratio is CPU time divided by GPU time. A ratio below one favors CPU. Synchronize before stopping a device timer. Use [the benchmark harness](../bench/kuda.py) on your own hardware. Keep initialization, transfers, optimization steps and checkpoint I/O identifiable.

Continue with [a small Transformer](LLM_FROM_SCRATCH.md) or [a low-rank adapter](QWEN_LORA.md).
