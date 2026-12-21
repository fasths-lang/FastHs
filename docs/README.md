# FastHs documentation

Start with the [four-build experiment](../README.md#one-program-four-builds). It shows what changes when the optimizer removes recursion, the verifier refuses an executable or a guard limits recursive calls. The [playground](PLAYGROUND.md) works offline.

| Task | Guides |
|---|---|
| Build, run and edit | [Bootstrap](BOOTSTRAP.md) · [Build flags and interactive tools](BUILD_GUIDE.md) · [VS Code](../editors/vscode/README.md) |
| Write a program | [Language](LANGUAGE.md) · [Feature tour](FEATURES.md) · [Dependent types](DEPENDENT.md) · [Effects](EFFECTS.md) · [Concurrency](CONCURRENCY.md) |
| Understand the compiler | [Compiler pipeline](DESIGN.md) · [Stack and resource contracts](RESOURCES.md) · [Z3 scope](Z3.md) · [Verification profiles](../qa/README.md) |
| Design an interface | [Design builds and evidence](SPEC_DESIGN.md) · [Editor integration](../editors/serena/README.md) |
| Work with services | [Linux system libraries](SYSTEM_LIBRARIES.md) · [Backend APIs](BACKEND.md) · [Loopback measurements](../bench/backend/README.md) |
| Work with data | [Numerics](NUMERICS.md) · [Statistics](STATISTICS.md) · [R integration](CRAN.md) |
| Build graphics and media | [Studio](STUDIO.md) · [Studio 3D](STUDIO3D.md) · [Reusable buffers and solvers](FLOW.md) |
| Train a model | [KUDA](KUDA.md) · [TinyGPT](LLM_FROM_SCRATCH.md) · [Qwen LoRA](QWEN_LORA.md) |
| Reproduce a result | [Benchmark plan](../bench/PLAN.md) · [Historical measurements](BENCHMARKS.md) · [Rattle comparison](../bench/rattle/REPORT.md) |

## Scope of this preview

The host tools are built from the bundled seed. Application checks apply to the selected build, target and entry points. A browser demonstration, a bootstrap fixpoint and a native stack report establish different properties. For the assumptions behind each report see the [verification guide](BUILD_GUIDE.md#when-is-stack-overflow-impossible).

Linux x86-64 is the reference platform for the optional backend adapters, KUDA and the playground editor. The native build matrix also covers macOS on Apple Silicon and Intel and Windows x64. Platform-specific libraries have their own tests. A source preview does not certify the [stable release profile](../qa/README.md#release-collection).
