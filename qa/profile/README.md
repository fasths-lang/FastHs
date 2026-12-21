# Application resource profile

Run from the repository root on Linux x86-64 GNU, with a freshly bootstrapped
compiler, Python 3.9+, Z3, Clang, LLVM `opt` and GNU `objdump`. Set `CLANG`, `OPT`
and `OBJDUMP` to executable paths for versioned installations.

```sh
make verify-deps
make bootstrap-check
python3 -m unittest discover -s qa/profile -p 'test_*.py'
python3 qa/profile/verify.py qa/profile/zero.hs -o build/zero \
  --entry qa_step --safe --no-alloc --bounded \
  --max-stack 4096 --max-region 0 \
  --emit-verification-report build/application.json
```

## Compiler interface

`bin/fhs --resources` adds a closed, nonblocking resource check for every
public entry. Repeat `--resource-entry=NAME` to select specific entries.
The compiler automatically enforces `SOURCE.resources.json` and combines it
with any `--resource-contract=FILE` and CLI limits using the tightest budget.
Each [version 1 file](../../examples/resources/Meter.hs.resources.json) supplies
an `entries` array. Its keys match the CLI switches with underscores.
`--max-stack`, `--max-region`, `--max-region-depth` and `--max-call-depth`
bound native stack bytes, required region capacity, additional region depth
and native call depth respectively. `--max-static` counts ELF `PT_LOAD` bytes
including zero-fill. `--max-memory` adds the entry stack to that count. The
static pool is already included if retained by the linker. These limits
exclude page rounding, shared libraries, the host and OS memory.

```sh
bin/fhs verify --json --pool=4096 examples/resources/Meter.hs -o build/meter
bin/fhs -O2 --no-blocking --no-alloc --resource-entry=qa_step \
  --max-stack=4096 --max-region=0 qa/profile/zero.hs -o build/step
```

Both commands inspect the actual linked candidate without executing it.
`verify` discards the private image. A normal build publishes the exact
checked image atomically. Check the exit code, `resources.status`, the
requested entries under `resources.entries` and `binary_written` before use.
An inconclusive result or failed budget leaves any old executable in place.
The compiler requires the reviewed runtime sources and `qa/ffi/contracts.json`.

## Acceptance evidence

The QA driver independently emits and verifies `--safe` LLVM IR, then
compares its digest with the compiler's verified resource build. It also
checks the candidate digest, ELF load segments and source manifest before
publishing. The report includes the compiler results under `properties.z3`.
Each QA report covers a **single entry** plus any adjacent contracts.
The default `fast_main`
includes runtime initialization and flushing. A named scalar C export such
as `qa_step` covers one call with any ABI-valid arguments, with the runtime
initialized and no active regions. Running the executable starts its ordinary
main. An exported entry needs a separate caller for dynamic testing.
The image retains all public exports. Repeat the command with
`--entry qa_update` and a different report file to check the other replay
kernel. Require identical artifact digests before combining their evidence.

- `--no-alloc` forbids all reachable dynamic allocation and region reservations,
  even zero-sized ones. It allows fixed stack storage. The Linux runtime pool
  is fixed static storage. `--max-region` limits live reservation span within
  that pool, including alignment and temporary children. It does not bound RSS.
- `--bounded` requires both byte budgets. All runs check for finite native
  stack and region bounds and reject unknown reachable effects. Each function
  summarizes caller-cursor growth, peak reserved span and extra nesting.
  The analysis traverses both branch arms and checks back edges for identical
  region state. Tail calls lowered to loops can pass. Unresolved recursion,
  sizes without a proved interval, unmodelled list growth, I/O, user FFI, indirect
  calls and dynamic native stack frames fail closed.
- For integer size expressions within one SSA block, Z3 proposes bounds
  and a separate bit-vector query checks that no value falls outside them.
  The upper bound is charged to the parent. The lower bound must suffice
  for the child. Function contract preconditions do not narrow this proof.
- The stack bound uses Clang static stack records and traces stack-pointer
  changes and control transfers in the final ELF. Per frame it charges the
  larger of the two sizes plus 8 bytes for the return address and 128 bytes
  for the SysV red zone. It adds the largest child bound including tail jumps.
  MIR local sizes are advisory. The bound excludes host, CRT and asynchronous
  signal stacks. Loop termination and execution time remain unknown.
- Trust includes the compiler and safe checker, Linux single-owner runtime,
  LLVM, linker, ABI, disassembler and this analysis. The checked runtime
  contracts cover normal paths. The only excluded machine edges are panic on
  statically excluded region errors and writing an empty output buffer after
  a closed non-I/O main. The report lists each exclusion. The allocator
  definition and contract digests require review when their contents change.
- Verification binds the compiler binary, source commit, candidate source
  modules in both loader search roots, runtime inputs, generated IR, compiler
  and linker options, and output digest. Source trees containing CPP includes
  or linked module directories are currently outside this profile. Run on
  immutable inputs. For acceptance use a clean checkout and compare the
  report with the exact artifact and commit. An unsuccessful attempt leaves
  any earlier binary untouched and invalidates the report. Always require
  exit status zero and successful evidence for the requested properties.
