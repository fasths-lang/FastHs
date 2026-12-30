# FastHs

**A strict Haskell dialect with explicit effects and checked native stack bounds.**

[Website](https://fasths-lang.github.io/FastHs/) · [Playground](https://fasths-lang.github.io/FastHs/playground.html) · [3D design review](https://fasths-lang.github.io/FastHs/design.html) · [Quick start](#quick-start) · [Language](docs/LANGUAGE.md) · [Benchmarks](#performance) · [Documentation](docs/README.md)

FastHs is a self-hosted compiler in public preview (0.5.0-rc.1). It specializes higher-order functions, manages
dynamic data in explicit regions and emits LLVM IR. FastHs-managed objects
need no tracing garbage collector. Before publishing an executable, the
compiler checks the linked machine code for bounded stack growth.

## One program, four builds

How much stack does this [recursive program](bench/fasths/fib.hs) need?
The answer depends on the code that survives optimization.

~~~haskell
module Fib where

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

main :: Effect [Console] ()
main = do
  n <- readInt
  printInt (fib n)
~~~

The signature limits `main` to console operations. The compiler checks both
`readInt` and `printInt` against that declaration. [Try effect rows in the playground](https://fasths-lang.github.io/FastHs/playground.html#example=effects)
to see how one function can add console access to another action.

| Compiler flags | What happens with input 20 |
|---|---|
| `-O2` | FastHs recognizes the recurrence, lowers it to a loop and prints `6765`. |
| `-O0` | The checker finds a recursive call that grows the stack. No executable is published. |
| `-O0 --recursion-limit=64` | The checker proves a bound with a runtime guard. The program prints `6765`. |
| `-O0 --recursion-limit=4` | The build passes. Execution stops with `recursion limit exceeded`. |

**Try it without installing a compiler.** [Download the source ZIP](https://github.com/fasths-lang/FastHs/archive/refs/heads/main.zip),
extract it and open `site/playground.html`. Change the input and switch builds.
The browser runs precompiled WebAssembly. The disassembly and stack reports
come from the corresponding Linux x86-64 builds. On Linux you can also
[edit the source and recompile locally](docs/PLAYGROUND.md#edit-source-locally).

## Quick start

### Ubuntu 24.04 LTS (amd64)

The FastHs [Launchpad PPA](https://launchpad.net/~rng0/+archive/ubuntu/fasths)
packages the compiler, REPL, formatter and language server. Check the
[package list](https://launchpad.net/~rng0/+archive/ubuntu/fasths/+packages)
for a **Published** Noble package with a successful amd64 build before adding the PPA.

~~~bash
sudo add-apt-repository ppa:rng0/fasths
sudo apt update
sudo apt install fasths
fhs --version
fhsi -q -e '6 * 7'
~~~

The last command prints `42`. If `add-apt-repository` is missing, install
`software-properties-common` first.

### Build from source

Build from the LLVM IR seed in this repository. No GHC installation is required.
Python and Z3 run at build time. The resulting application runs without them.

| Host | Required tools |
|---|---|
| Linux x86-64 | Git, Clang 18+, LLVM `opt`, GNU `objdump`, GNU Make, gzip, Python 3.9+ and pip |
| macOS on Apple Silicon (arm64) | Xcode Command Line Tools, Homebrew LLVM with `opt` and `llvm-objdump` on PATH, Make, gzip, Python 3.9+ and pip |
| Windows x64 | Git, LLVM for MSVC including `lld-link` and `llvm-objdump`, Visual Studio C++ Build Tools, Windows SDK, Python 3.10+ and pip |

**Linux and macOS** · On macOS run `export PATH="$(brew --prefix llvm)/bin:$PATH"` first.
On Linux the compiler needs a hard stack limit of at least 256 MiB.

~~~sh
git clone https://github.com/fasths-lang/FastHs.git
cd FastHs
make verify-deps
make
bin/fhs -O2 bench/fasths/fib.hs -o build/fib
echo 20 | build/fib
~~~

**Windows x64**

~~~powershell
git clone https://github.com/fasths-lang/FastHs.git
cd FastHs
python -m pip install --only-binary=:all: --target build/verify-python -r tools/verify/requirements.txt
.\bootstrap\build.ps1
.\bin\fhs.exe -O2 bench/fasths/fib.hs -o build/fib.exe
20 | .\build\fib.exe
~~~

Expect `6765`. To inspect the decision, add `--json` to the compiler command.
Try `-O0` with a **different output path**. A failed build leaves any earlier
executable untouched. Only run the result of a successful build.

The verifier dependencies live in `build/verify-python`. Reinstall them after
`make clean`. For a self-hosting check, run `make bootstrap-check` or
`.\bootstrap\build.ps1 -Check`. See [bootstrap details](docs/BOOTSTRAP.md).

## How FastHs differs from Haskell

- **Evaluation is strict.** Use finite ranges. Infinite lists are rejected,
  and a lazy pattern such as `~p` is treated as strict.
- **Storage has a scope.** `withRegion` reserves space from a bounded pool
  and releases it as a unit. Region objects still consume memory. The
  [resource profile](qa/profile/README.md) can check a kernel for zero allocation.
  User-defined pure functions default to zero additional Region storage.
  Use a [function budget](docs/RESOURCES.md#function-budgets) for bounded temporary data.
- **Declare effects explicitly.** Use `Effect [Console] ()` for console output.
  Unrestricted `IO` is deprecated and requires `--allow-io` at compilation.
  The separate `--legacy-regions` switch is for migrating old allocating functions.
- **Higher-order functions specialize at compile time.** Local bindings are
  monomorphic. Move polymorphic helpers to the top level.
- **Types can describe effects and dimensions.** See a [file reader](examples/effects/PrintFile.hs)
  and a [dot product](examples/dependent/Dot.hs) that checks the lengths of
  two vectors before combining them.

## When is stack overflow impossible?

For each verified entry, the checker bounds stack bytes and live frames
across covered calls. The default ceilings are 100 MiB and 25,600 frames.
The bound holds for every input **under the [documented assumptions](docs/BUILD_GUIDE.md#when-is-stack-overflow-impossible)**.

1. Run the unchanged executable from a successful build. Check `binary_written`,
   `native_stack.status` and the matching binary and candidate SHA-256 values.
2. Provide at least `required_stack_bytes` of writable stack at entry. This
   includes 64 KiB of headroom for unmodelled system calls and library frames.
3. Respect the runtime and ABI contracts, including no foreign re-entry and
   separate signal stacks. The compiler, verifier, loader and toolchain are trusted.

A bounded stack says nothing about termination. Region capacity, foreign
library internals and the compiler's own host stack have separate limits.
Relinking the IR or changing a binary requires fresh verification.

## Contributing

On Ubuntu, [install the local commit checks](qa/README.md#local-commit-checks)
with `make install-hooks` after provisioning the dependencies. GitHub Actions
runs only when a maintainer requests release checks on `main`.

## Performance

In [two archived single-core comparisons](bench/rattle/REPORT.md) on an
Intel Core Ultra 9 285K under WSL2, the FastHs candidate had a lower median
time than Rattle on 10 of 11 large inputs in both runs. The prime sieve was
slower in both. The [raw samples](bench/rattle/race-20261220/) identify the
programs and inputs. These measurements describe those builds and that host.

[Aggregate optimization and profile training](docs/AGGREGATE_OPTIMIZATION.md) · [Paired regression checks](bench/perf/README.md) · [Historical measurements](docs/BENCHMARKS.md) · [Comparison plan and correctness checks](bench/PLAN.md)

## Explore the project

| Topic | Start here |
|---|---|
| Language and runtime | [Language reference](docs/LANGUAGE.md) · [Compiler design](docs/DESIGN.md) · [Concurrency](docs/CONCURRENCY.md) |
| Examples and libraries | [Feature tour](docs/FEATURES.md) · [Design builds](docs/SPEC_DESIGN.md) · [Example programs](examples/) |
| Development | [Build, REPL and formatting](docs/BUILD_GUIDE.md) · [VS Code](editors/vscode/README.md) · [Verification and release criteria](qa/README.md) |
| Applications | [Linux backend libraries](docs/BACKEND.md) · [Scientific computing](docs/NUMERICS.md) · [Train a Transformer](docs/LLM_FROM_SCRATCH.md) |

See [the validation profiles](qa/README.md) for the checks required before a stable release. The preview makes no production suitability claim.

## License and acknowledgments

FastHs is licensed under [Apache-2.0](LICENSE). The original bootstrap used
[MicroHs](https://github.com/augustss/MicroHs). See [NOTICE](NOTICE) for credits.
