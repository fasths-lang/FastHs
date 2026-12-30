# FastHs P0 verification

**Release status stays pending until every required result is present.** Use a clean, trusted checkout. The entry profile targets Linux x86-64 SysV. The native regression, ABI and seed matrix also requires Apple Silicon and Windows x64. The existing native workflow remains in place. No command here publishes anything.

## Local commit checks

Ordinary pushes, pull requests, tags and the clock do not start GitHub jobs.
Install the hook once in each trusted Ubuntu 24.04 x86-64 clone. Keep the
Python packages available to `python3` when committing.

~~~sh
sudo apt-get install build-essential binutils clang-18 llvm-18 libclang-rt-18-dev clang-19 llvm-19 libclang-rt-19-dev ghc nodejs time valgrind libc6-dbg python3-venv python3-pip python3-markdown-it python3-pygments
make verify-deps
make install-hooks
# Stage your changes first.
make ci-local
~~~

The last command is an optional rehearsal. A commit runs the checks again.
The local installer preserves the previous pre-commit check and links the
other existing executable hooks, including pre-push. It changes only this
clone's hook directory. Git does not install hooks for other clones.

The hook reads the staged tree and builds temporary local checkouts with
a synthetic commit whose parent is HEAD. Unstaged edits stay in place. Four
jobs run in parallel, so provision space for four builds and allow tens of
minutes. The hook blocks the commit on a failed check, missing tool, timeout
or changed tree. Logs and summaries remain under `build/local-ci/`. Synthetic
commit IDs are for local validation only. Release evidence must use the
actual release commit. A full history including the performance anchor is
required. These checks run staged code, so review external contributions
before staging them.

| Job | Local checks |
|---|---|
| Documentation | Hook and trigger tests, guides, preview tests, Apple tool selection, playground snapshots and benchmark fixture |
| Native | LLVM 18 bootstrap and tests, sanitizers, series, KUDA CPU, native benchmarks and Z3 coverage |
| Proof | LLVM 19 PR profile, design examples and editor tests |
| Performance | [Paired performance checks](../bench/perf/README.md) with 12 inputs, two references and the calibration policy |

## Run locally

Use Python 3.9+, GNU Make, gzip, matching Clang/LLVM 19 including sanitizer runtimes, GNU binutils, GNU time and a 64-bit GHC. The Linux jobs use `opt`, `llvm-extract`, `clang`, `ghc` and `objdump` on PATH. Set `FASTHS_TIME` for GNU time outside /usr/bin. Every native build requires z3-solver 4.13.3.0 in the active Python environment or in `build/verify-python`. The nightly and release translation tests import it directly from the active Python environment. Release additionally requires a compatible Alive2 `alive-tv` on PATH or `ALIVE_TV`. Use a matching LLVM build with the exception support required by Alive2. A missing required tool blocks the corresponding job.

~~~sh
python3 -m pip install -r tools/verify/requirements.txt
make qa-pr
make qa-nightly QA_SEED=419
python3 qa/profile/verify.py qa/profile/zero.hs -o build/step --entry qa_step \
  --safe --no-alloc --bounded --max-region 0 --max-stack 4096 \
  --emit-verification-report build/step.json
~~~

Each job creates a fresh directory under build. Use `QA_OUT=build/name` for an explicit one. Keep inputs immutable for the entire run. The job writes a pending report first, retains per-command logs, then binds the observed outcomes and binaries in a SHA-256 manifest. Validate the manifest against a trusted CI artifact digest. A manifest alone does not authenticate its producer. A nonzero command, unexpected exit, timeout, absent tool or missing evidence prevents acceptance. Individual PR and nightly successes cover their own checks only.

| Job | Mandatory work |
|---|---|
| PR | Bootstrap fixpoint, existing regressions, ABI and Marshal cases, control tests, LLVM, GHC, 24 valid / 20 negative / 56 parser cases, 240 series comparisons, ASan, UBSan, TSan, 10,000 runtime operations, both static profiles and one million synthetic events |
| Nightly | PR mechanisms with a date-derived seed in CI, 60 / 120 / 1,000 cases, 100 million operations per runtime sanitizer campaign, MSan, mutation tests, Z3, CPU fallback, native benchmarks and at least 100 million events over at least 15 seconds |
| Release | Linux release job, 64 independent corpus shards totaling 100,000 / 100,000 / 1,000,000 cases, native evidence from the other two targets, Z3 and Alive2, and one uninterrupted 168-hour soak |

## Release collection

Run jobs independently on isolated checkouts of the **same commit**. Linux jobs must use the same compiler binary and LLVM toolchain. Use the same versions of GHC and the verifier on every shard. Move each job directory as a whole into a separate subdirectory of build/parts on the collector. No executable in a downloaded evidence directory is run by the collector.

~~~sh
# One invocation for each integer SHARD in [0,63] on the Linux workers
make qa-shard SHARD=0 QA_OUT=build/parts/shard-0
# On each other native platform, use a distinct output directory
python qa/gate.py native --out build/parts/native-platform
# Run once on an isolated, persistent Linux worker outside hosted job time limits
make qa-soak QA_OUT=build/parts/soak
# On the Linux collector with the remaining job directories already present
make qa-release QA_PARTS=build/parts
# Recheck previously collected evidence, without rerunning any workloads
make qa-accept QA_PARTS=build/parts
~~~

In Actions select **Release checks**, **Run workflow** and branch **main**.
Choose one mode. A single dispatch runs all jobs for the selected mode on
the same revision. Other branches and tags cannot start these jobs.

- `preflight` is the default. It runs the native platform matrix, expanded Linux profile, native ABI checks and the full performance suite. A green preflight does not certify a release.
- `release` includes preflight. Only after it passes can the 64 Debian 13 shards start. This consumes substantial runner time. Prepare the isolated acceptance runner and exact-commit soak evidence before dispatching.
- `apple-silicon` repeats only the macOS native job for diagnosis.

Each shard has three isolated workers and invokes GHC separately for each compatible program. The collector reconstructs ordered inputs, feature counts, normalized shapes and expected GHC observations from the pinned seed. It checks execution reports against those expectations and counts distinct source hashes across all shards. No reconstructed test counts as an execution. Each shard has to pass on its own.

The `p0-matrix-*` artifact holds the collected job folders and `partial.json`. A successful hosted collection requires exactly 66 hosted jobs (64 shards and two native jobs). It still reports `pending` with Linux release and soak missing. Check the downloaded archive against the Actions artifact digest before importing its folders. Reproduce the partial result with `python3 qa/accept.py --parts build/collected --out build/partial.json` and expect exit 2. Compare commits, toolchain, seed and compiler hashes before collecting the other two jobs.

The manual release workflow runs from main and reads a completed soak directory from `$FASTHS_SOAK_ROOT/$GITHUB_SHA` on the isolated `fasths-acceptance` runner. Provision the same Linux toolchain as the shard runners. Preserve the soak manifest and binaries unchanged. The native harness checks each counter transition and rolling checksum against C. A monotonic clock measures continuous process lifetime. It never adds disjoint runs. Timing samples include two calls and clock overhead every 1,024 events. The upper histogram bin starts at 16,383 ns. The workload is synthetic. No latency bound, real production trace coverage or termination proof follows from it.

## Production boundary and trusted inputs

- The normal pipeline loads and infers strict source, specializes closures and class methods, performs fusion, lowers loops/storage to MIR, runs R1–R11, then emits LLVM. O0 still uses specialization and some rewrites. Comparing levels alone can miss shared errors. The independent [typed model](semantics/README.md) and [mutation and translation checks](mutation/README.md) cover different failure modes.
- `bin/fhs --safe` checks the post-CPP module graph and specialized MIR reachable from main and every export. Only the trusted FastPrelude can define primitives. Raw Foreign modules, user imports of C, unmodelled primitives, concurrency, extra link inputs and non-i64/IO exports are outside the profile. The ordinary dialect still permits raw addresses as integers. Its nominal address checks cannot recover provenance after an explicit cast. Keep such code outside the certified entry graph.
- The [application driver](profile/README.md) checks the compiler's static resource evidence against an independent IR emission and the exact ELF artifact. The compiler compares LLVM effects with a closed [runtime contract set](ffi/contracts.json), checks both bump paths and the native call graph, and rejects unresolved recursion, growing loops, unbounded sizes, unknown calls and blocking operations. It can accept tail loops with invariant memory usage. Stack and region budgets are per entry under the stated preconditions. Execution time is unknown. Growth of dynamic containers is outside this bounded subset.
- The trusted base includes the seed, loader, inference and specialization, MIR checking, lowering and ABI descriptors, runtime and prelude, LLVM and the native linker, OS process and stack conventions, independent test oracles, solver encodings, toolchain and evidence producer. The runtime assumes a single owner and no external mutation. The [ABI probes](abi/README.md) test specific fixed-width conventions. They never authorize arbitrary C functions. KUDA, callbacks, raw pointers, platform-dependent C typedefs and the parallel runtime remain outside the certified application subset.
- [Runtime controls](runtime/README.md) separately exercise C and generated LLVM, including successful inline allocation. The C model counts checked operations. The Linux compiler guard diagnoses finite original-thread stack exhaustion on x86-64 and AArch64 when it can install its alternate signal stack. No general stack guarantee applies to the compiler or arbitrary unverified programs. A hard limit is never raised. Runtime panics terminate with status 1.

## Implementation checklist

- [x] Reproduce the baseline, test new compiler and runtime invariants, regenerate and compare the self-hosting seed.
- [x] Provide deterministic differential and parser campaigns, shrinking, C ABI checks, sanitizer controls and mutation witnesses.
- [x] Separate compiler evidence, per-entry static claims and observed stream metrics. Gate release collection on complete, consistent inputs.
- [ ] Complete all 64 shards, cross-platform native matrix, release translation checks and uninterrupted soak for the chosen release commit.
- [ ] Independently review unresolved failures before any release. Changes to the profile or trusted code require fresh evidence.
