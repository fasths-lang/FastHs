# Studio 3D measurements

Start with [the application and native tests](../../docs/STUDIO3D.md). Select a CPU and a compatible Blender installation. Keep physics, rendering and browser measurements separate.

~~~sh
BENCH_CPU=2 make bench-studio3d
BLENDER=/path/to/blender BENCH_CPU=2 make bench-studio3d-blender
BLENDER=/path/to/blender BENCH_CPU=2 make bench-studio3d-cycles
BLENDER=/path/to/blender BENCH_CPU=2 TRACE_SCALE=2 make bench-studio3d-cycles
~~~

The [browser probe](webgpu.cjs) requires Chromium with hardware WebGPU and Playwright Core. Run `make bench-studio3d-webgpu`. Inspect the [archived adapter and cold times](webgpu.json). Check resolution, ray count, bounce limit, materials and denoising settings before comparing engines. The [GPU Cycles test](gpu_cycles.py) and [CPU runs](linux-a.json) use different execution environments.
