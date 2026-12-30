# FastHs build and verification guide

[Build the compiler](../README.md#quick-start) first. Run the commands here from the repository root.
For a sample source file, use [bench/fasths/fib.hs](../bench/fasths/fib.hs).

## Native stack and Z3 verification

`bin/fhs` requires Z3 to check the allocator fast path, region balance, integer division and shift guards, and all declared scalar contracts before invoking Clang. Each incremental build repeats verification. A counterexample, impossible precondition, timeout or missing dependency leaves LLVM IR, returns a nonzero exit code and preserves any previous executable. Use `-S` for IR alone.

```sh
bin/fhs verify --json --entry qa_update qa/profile/zero.hs -o build/zero
bin/fhs --require-contracts qa/profile/zero.hs -o build/zero
```

Both commands link in private. The first keeps only IR and a report. The second requires a contract and atomically publishes the checked image. See [sample contracts](../qa/profile/zero.hs.contracts.json) and [verification scope](Z3.md).

Every application, including I/O, incremental builds and REPL evaluations, must pass the [native stack gate](RESOURCES.md). Each entry has a **100 MiB (104,857,600 bytes) stack budget and a maximum of 25,600 live frames**. Standalone `--max-stack` and `--max-call-depth` tighten the limits. The verifier traces the linked machine code and Z3 checks the stack and depth invariants across calls. Unguarded stack growth, unresolved transfers, dynamic frames and opaque link inputs prevent publication. Tail recursion must lower to a bounded loop or a jump with the stack restored. See `native_stack.entries` in the JSON report.

For non-tail recursion, opt in with `bin/fhs -O0 --recursion-limit=64 bench/fasths/fib.hs -o build/fib`. The limit counts active calls along one path within each recursive component of optimized MIR. Exhaustion stops the program with `recursion limit exceeded`. A loop already lowered by MIR needs no counter. The linked stack and depth bounds still apply, including the failure path. Unverified C recursion remains unsupported.

### When is stack overflow impossible?

**Under all of the following conditions, the verified entry cannot overflow its stack through frame or call-depth growth, regardless of input length or loop count.** The proof covers ordinary calls, error paths, reviewed runtime dispatch and each worker. It permits nontermination. Region capacity is a separate property.

1. Run the unchanged image published by this `bin/fhs --json` build. Require exit code zero, `binary_written=true`, `native_stack.status=proven` and a file SHA-256 matching both `binary_sha256` and `native_stack.candidate_sha256`. Trust the toolchain, verifier, runtime and loader. A standalone `verify` checks only its private candidate.
2. At each entry the thread has at least `native_stack.entries.<entry>.required_stack_bytes` **remaining writable bytes**. This is the proved bound `bytes` plus 64 KiB. Account separately for startup arguments, environment, CRT, existing caller frames and guard pages. The OS must honor the reservation and back the memory.
3. All simultaneously active unmodelled frames, including system libraries, TLS and ABI helpers, fit the 64 KiB allowance. Asynchronous handlers use a separate stack. Foreign code obeys the ABI and memory contracts, avoids re-entry and preserves stack, return addresses and callback targets. C callers provide enough space on every invocation.

| Execution context | Stack provision and evidence |
|---|---|
| Linux x86-64 GNU / WSL2 `fast_main` | Checked ELF stack switch and 100 MiB + 64 KiB writable static area |
| macOS on Apple Silicon `fast_main` | Request 256 MiB and inspect Mach-O `LC_MAIN.stacksize` |
| Windows x64 `fast_main` | Request 256 MiB and inspect PE `SizeOfStackReserve` |
| Each parallel worker | Reviewed runtime requests 128 MiB, with a separate proof of `worker_main` |
| C export | Caller thread supplies the capacity in the report for that entry |

**If these assumptions are uncertain**, isolate the critical computation in an entry checked with `--resources --no-alloc`. Keep I/O and opaque libraries outside it. Tighten `--max-stack` and `--max-call-depth` in CI. Use a dedicated thread with a known stack for C callers and a separate signal stack or handling thread. Move libraries with unbounded stack needs into a separate process. Stress tests and high-water marks help catch regressions but cannot prove safety for all inputs. Relinking `-S` output or modifying an image requires fresh verification.

The compiler and [bootstrap tools](BOOTSTRAP.md) rely on the host stack. On Linux build machines, allow a hard stack limit of at least 256 MiB so the compiler can raise its soft limit to that size. This setting does not bound compiler stack use on arbitrary inputs.

## Static resource contracts

On all three targets, `--resources` checks `fast_main` and all public exports. Use `--resource-entry=NAME` to select a kernel. A [resource file](../examples/resources/Meter.hs.resources.json) next to the root source automatically adds its own entry requirements to every build.

```sh
bin/fhs verify --json -O2 --pool=4096 examples/resources/Meter.hs -o build/meter
bin/fhs -O2 --pool=4096 --max-memory=134217728 examples/resources/Meter.hs -o build/meter
```

Resource checks require `--safe` MIR, bounded regions and native stack, no heap calls and no potentially blocking operations. `--no-alloc` additionally forbids region reservations and bumps. The first command inspects a private linked image and discards it. The second publishes the checked image only after all budgets pass. `--max-memory` counts loaded image bytes plus the entry stack bound. Process RSS, scheduling latency and termination are outside this scope. See [the resource profile](../qa/profile/README.md) and [CLI and JSON guide](RESOURCES.md).

## Incremental builds and optimization experiments

Run `bin/fhs --incremental -O2 bench/fasths/fib.hs -o build/fib` and send `build` on its own line after each save. The compiler reports module reuse and whether the checked MIR was reused. It reads dependencies and expands CPP again on every request. LLVM emission, Z3 verification and linking also run each time. Use `quit` or EOF to end the session. Start a new session after a compile error or to change the options.

Ordinary `-O2` builds enable `bounds,sink,escape,stack,reuse,update,regions` and the four algebraic passes below. The `bounds` pass reuses proofs from indexed interfaces and checks that hold on every incoming branch. Sinking delays safe computations until their results are needed. In straight-line scopes of known capacity, the compiler checks that the original allocations fit before moving nonescaping boxes into budgeted stack slots. Slots can be reused after the last visible read, and an in-place update can skip unchanged constant fields. Eligible local `Ref Int` actions expose their reads and writes to the same placement checks. See [function budgets](RESOURCES.md#function-budgets) for limits. Even a scope with no remaining allocations or nesting retains its capacity and depth checks. The linked machine code still has to pass stack and call-depth verification. The default for `--safe` and closed resource contracts remains `sink` plus the algebraic passes. See the [verification cost and measurement procedure](../bench/PLAN.md).

The algebraic passes `recurrence,periodic,affine,doubling` recognize pure second-order affine recurrences, periodic countdown sums and affine range sums with optional divisibility tests. `affine` also interchanges and tiles [independent rectangular integer folds](../tests/ok/dependent_tiles.hs) in groups of two or four rows. Run [`python3 bench/dependent_tiles.py`](../bench/dependent_tiles.py) on Linux to compare the two paths. For [packed integer arrays](../tests/ok/dependent_memory.hs), the same pass can reorder up to four loops after checking read and write addresses. Transposes between disjoint ranges use strips chosen from the stride and L1 cache geometry. [Multi-array loops](../tests/ok/dependent_zip.hs) can use AVX2 after checking both source ranges against the destination. Overlapping copies retain their scalar order. [Measure these loops](../bench/dependent_zip.py) with `python3 bench/dependent_zip.py`. [Measure the two memory kernels](../bench/dependent_memory.py) with `python3 bench/dependent_memory.py`. `doubling` specializes recurrences with zero constant term. `-O0` and `-O1` default to `none`. An explicit `--mir-passes=` replaces the defaults. Use `--mir-passes=none` as a control or `--mir-passes=all` for the experimental set. See the [performance plan](../bench/PLAN.md) for controls and separate tuning comparisons.

## Interactive shell

Run `bin/fhsi` for an interactive session. Use Tab for completion, Ctrl+R for history search,
`:load` for a module, `:t` for a type and `:k` for a kind. History lives in `~/.fhsi_history`.
Batch evaluation is available through `-e`.

```sh
./bin/fhsi
# fhsi> 1 + 2
# 3
# fhsi> :t map
# map :: (a -> b) -> [a] -> [b]
# fhsi> :k Monad
# Monad :: (* -> *) -> Constraint
# fhsi> :load bench/fasths/fib.hs
# fhsi[Fib]> fib 20
# 6765

./bin/fhsi -e "sum [1..100 :: Int]"
```

## Formatter

Use `bin/fhsfmt` to format files or check them against the project's formatting rules.
Paths in `.fhsfmtignore` are excluded.

```sh
./bin/fhsfmt              # Recursively format all .hs files in the project (or `make fmt`)
./bin/fhsfmt --check      # CI check mode; exits non-zero if any file differs (`make fmt-check`)
./bin/fhsfmt --diff src/  # Preview line diffs without writing files
./bin/fhsfmt - < Foo.hs   # Format from stdin to stdout (editor integration)
```

## Editor support

`bin/fhsls` provides an LSP server with definitions, references, hover, completion,
formatting, rename and diagnostics. See [VS Code](../editors/vscode/README.md)
or [Serena](../editors/serena/README.md) for setup.
