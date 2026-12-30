# Reducing aggregate traffic

Use ordinary `-O2` to run the `demand` MIR pass. A program that consumes one
field of a returned pair can often skip both the pair and the unused field.
For instance, if all callers project the first field of `calc x = (x*7,x+20)`,
the private function can return `x*7` directly. Replacing the second field
with a possibly trapping division still requires evaluating that division.

The pass uses the closed set of MIR functions. The entry point, foreign
exports and parallel workers retain their signatures. The compiler checks
MIR before and after optimization and applies the existing effect and
resource checks. The closed resource profile keeps its original default
selection. Explicit pass lists still select exactly the named passes.
Use `--mir-passes=none` for a control or `--mir-passes=demand` for an
isolated pass. Neither flag changes Clang's optimization level.

## What may change

| Stage | Transformation | Evidence required by the implementation |
|---|---|---|
| P0 | Narrow pair results | All callers immediately project one field, or every return passes through the same immutable parameter. Propagate a known projection through a tail call in the next sweep. Reconstruct that parameter at callers that need it. |
| P0 | Pass up to three selected integer fields | All uses of the immutable product parameter are accounted for by those projections. An unused product parameter can disappear. |
| P0 | Delay work until a branch needs it | Only total operations with one definition and all uses inside that arm may move. |
| P1 | Reuse a record slot | The previous value came from a call into a private local slot. A straight-line single-definition block contains its final read and the replacement. Keep only stores to changed fields. |
| P1 | Construct into the return destination | The final constructor uses the large child exactly once, both results use indirect return and the other fields are small enough to return by value. Exposing a large sibling to the callee can defeat scalar replacement. The enclosing output has a no-alias contract. |
| P1 | Remove a constructor followed by a match | Follow immutable operands only. A known tag selects exactly its original arm. Keep traps and effects even when no field survives. |
| P1 | Pack short integer lists | One to four consecutive appends from empty, no live intermediate alias, restricted consumers and a literal reservation of at least 128 bytes. The existing stack placement and escape checks decide whether local storage is legal. |
| P2 | Fuse two integer reductions | Same initial index, signed upper bound and unit step, with independent total arithmetic and simultaneous back-edge assignments. |
| P2 | Fuse two strict integer list folds | Both read the same list. Share its tag, head and tail, retaining the first traversal's match failure. Accumulators remain separate. Disable this transformation with `--no-list-fusion`. |
| P2 | Compact private records | Group separated flags after integers for eligible products of up to eight fields. Remap constructor operands and projections together. Exclude nested, exposed and foreign layouts. Narrow integer tags only when the separate tags pass is requested. Narrowing an enum in a padded record can increase byte loads without shrinking the record. |
| P2 | Limit scalar inlining | Spend at most 32 operations per caller. Repeated sites normally allow three operations, single-use or literal sites five. |
| P3 | Use recorded hot functions | A hot leaf can use up to eight operations within the same budget. The effect, arithmetic, frame and alias checks still apply. |

[Demand analysis](../src/Fhs/MirDemand.hs) runs two bounded result sweeps.
A name collision with the reserved temporary prefix or an oversized proposed
frame abandons the group of function rewrites. [Storage planning](../src/Fhs/MirMemory.hs)
and [LLVM emission](../src/Fhs/LLVM.hs) handle slots and destinations.
Short-list packing retains the original outer reservation. The worst prefix
uses three 24-byte headers and seven eight-byte integer slots. A smaller
reservation might have trapped before the transformation. A list returned
to a caller must still have storage that outlives its callee.

## Lists built across calls

A function that returns a list cannot put its nodes in its own stack frame.
The caller that enters a region can lend part of its frame to several
builders. This also works when a returned record contains the list.
The caller keeps the original region reservation. Public entry points,
exports, parallel workers and recursive components keep their existing ABI.

The compiler walks acyclic calls from callees to callers. It sums writes
along a sequence and takes the longer of two alternative branches. For each
eligible region it chooses one element layout and one representation.
The reservation includes two control words, a packed header when needed,
and storage for the elements. Linked cells also need a tail. Packed arrays
round the count up to a power of two. The remaining frame budget and a
4 KiB private storage ceiling bound the request. If one element cannot fit,
the compiler keeps ordinary allocation.

Only a suffix free of cursor observations and unrelated allocations can
use the buffer. A caller outside that suffix passes a null pointer. The
compiler never carries the buffer through a loop edge or nested region.
A selected writer passes the destination on to its own selected calls.
The result remains a standard list view. A single-use record immediately
consumed by a selected append or cons can be constructed field by field
in the final slot. The compiler rechecks definitions and reads after MIR
optimization and skips this shortcut when other placement plans exist.

Linked nodes occupy distinct aligned slots. Packed growth requires the
original base and the latest odd span. Older views keep their original
length. Appending to a stale prefix, switching bases or exceeding the
physical buffer retires it for the rest of the scope. The runtime keeps
the live data and resumes ordinary list operations.

The runtime also tracks the aligned bytes the original allocations would
have used, including every doubling of a packed array. Each successful
reservation must fit both the frame and the remaining region. Before any
fallback, the runtime charges the accumulated bytes once, then retries
the current operation through the ordinary allocator. This preserves
capacity failures and the exact behavior of short, unaligned reservations.
At a normal region exit the cursor is restored anyway. The analysis
retains the original allocation effects for resource contracts.

The [builder tests](../tests/demand/Builders.hs) compare four optimized
configurations with a pass-disabled control. The Linux tracking build
counts successful region allocations for the following inputs.

| Input in mode, capacity, value order | Control | Default | Reason |
|---|---:|---:|---|
| `0 4096 3` | 4 | 0 | Five packed records, four array capacities |
| `1 4096 3` | 4 | 0 | Three linked nodes and one prepended node |
| `2 4096 3` | 5 | 3 | Branch from a retained prefix and continue both branches |
| `3 4096 3` | 4 | 4 | The caller reads remaining capacity |
| `4 4096 3` | 1 | 0 | Construct the record inside a linked node |
| `5 4096 3` | 4 | 4 | Recursive producer |
| `0 4096 0` | 5 | 0 | Nine packed records, two allocations with `--max-frame=384` |

The [return buffer checks](../tools/z3_verify/return_buffers.py) compare
LLVM emitted with and without the pass for [two programs](../tests/demand/BufferTV.hs).
Clang simplifies the probes in a fixed 4096-byte region. Z3 checks the
resulting scalar arithmetic for every 64-bit input against each other
and a separate specification. The model covers the initial empty-list
growth of a two-word element. Native tests exercise the full C growth
path. A mutant that writes every linked node to one address must produce
a counterexample.

## Train a profile locally

Use a trusted single-process application, representative input and a Linux
host with Valgrind. Training runs the program with Callgrind. The example
uses a deliberately low threshold for a tiny test.

```sh
make
mkdir -p build/training
printf '4\n' > build/training/input
python3 tools/pgo.py tests/demand/Demand.hs --input build/training/input \
  --min-calls 2 -o build/training/calls.profile
bin/fhs -O2 --profile-use=build/training/calls.profile \
  tests/demand/Demand.hs -o build/training/app
build/training/app < build/training/input
```

Choose a fresh profile path on each run. Use `--include` for module roots.
Training selects at most 256 frequently called functions. The compiler
requires a versioned header, unique known names and an exact match with the
unoptimized MIR dump. A profile contains program structure and literals.
Keep it private. Retrain when the dump changes. Profile feedback affects
profitability only and requires a single compilation with `demand` enabled.

## Reproduce and interpret the checks

```sh
python3 -B tests/demand_gate.py
python3 tools/aggregate_stats.py build/training/app.ll --input build/training/input
make test-perf
make bootstrap-check test
make z3-coverage-check
```

The [public compiler tests](../tests/demand_gate.py) compare results with
a pass-disabled control, check the optimized shapes and exercise aliases,
different ranges, distinct lists, conflicting consumers, capacity failure,
division by zero and invalid profiles. The [proof suite](../tools/z3_verify/verify_compiler_passes.py)
checks algebraic obligations, negative mutants and before/after LLVM
examples. The counting loop uses bounds from -1 through 6 in translation
validation. The shared-list example covers empty and three-element inputs
with a symbolic seed. A separate lockstep invariant checks the reduction
step. The original list growth runtime is outside the symbolic executor,
so the packed example checks the optimized result against a scalar
specification and compares both real executables in the native gate.
These checks do not establish equivalence of every possible program.

The [paired harness](../bench/perf/README.md) measures dynamic full-record
store bytes and marked constructor writes before LLVM optimization in a
separate executable. Inspect the final machine code and measured instruction
counts for effects that survive LLVM. Host timings require repeated samples
on the same configuration.
