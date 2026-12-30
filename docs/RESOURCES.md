# Reading a native resource report

Build in a fresh directory. A failed verification preserves an older output at the same path. Run an executable only if the current command succeeded.

~~~sh
mkdir -p build/reports
bin/fhs --json -O2 bench/fasths/fib.hs -o build/reports/fib > build/reports/fib.json
python3 - <<'PY'
import hashlib, json
from pathlib import Path
image = Path("build/reports/fib")
report = json.loads(image.with_suffix(".json").read_text())
stack = report["native_stack"]
assert report["binary_written"] and stack["status"] == "proven"
assert hashlib.sha256(image.read_bytes()).hexdigest() == report["binary_sha256"] == stack["candidate_sha256"]
print(stack["entries"]["fast_main"])
PY
~~~

Read `bytes` as the bound on the analyzed frames. Provision at least `required_stack_bytes` at entry. This includes 65,536 bytes of headroom. A worker has its own entry and stack. Check [platform requirements](BUILD_GUIDE.md#when-is-stack-overflow-impossible) before using a foreign entry.

On macOS, the ordinary profile resolves the POSIX clock and socket functions used by `System.Time` and `Network.Socket` through the Mach-O import stubs. Library internals consume the external reserve. If a call has no matching stub or the mapping is ambiguous, verification fails. The closed profile rejects these external calls.

## Automatic entry summaries

A successful native build prints a summary per public entry. With `--json`,
inspect `resource_summary`. The stack bound and live call depth come from the
linked image. The Region fields describe the verified IR. An entry with
`basis: ir` has an inferred bound. A successfully enforced resource profile
has `basis: closed`. Unsupported calls, opaque I/O or unknown sizes can give
`status: unknown`, a reason and null Region fields. Treat those fields as
missing evidence. A missing bound cannot satisfy a required policy.

Keep `--resources --no-alloc --max-region=0` for an explicit closed application
gate. It requires nonblocking behavior, runtime models and native checks
in addition to the source checks below. `-S` checks source budgets but has no
linked image and cannot provide a native stack certificate.

## Function budgets

The compiler checks each reachable specialization of a user-defined top-level
function with a pure result. Its default allowance is zero additional Region
bytes, including calls to library code. A local binding is charged to its
enclosing function. Effectful entry points can perform I/O and own Regions.
An explicit pragma also works on an effectful function.

~~~haskell
data Node = End | Cell Int Node

{-# MaxRegion 24 #-}
make :: Int -> Node
make x = Cell x End

{-# NoAlloc #-}
inspect :: Node -> Int
inspect End = 0
inspect (Cell x _) = x
~~~

For this layout the caller provides the Region. The bound on `make` covers
the tag and two fields rounded for eight-byte alignment. A 23-byte budget
fails. A pure caller that constructs a cell still needs its own bound.
See the [box fixture](../tests/resources/box.hs) and [tests](../tests/resource_defaults.py).

Place one pragma immediately before a single top-level name. Supply a canonical
decimal integer from 0 through 2^60. Duplicate, misplaced and unreachable
declarations fail. The numeric analysis conservatively combines successive
costs, branch maxima and nested reservations. A positive budget can fail
when the compiler cannot establish a finite cost, for example on allocating
recursion. A separate call-graph check propagates possible allocation through
loops and recursive calls. `MaxRegion 0` and `NoAlloc` reject a remaining
reservation, even when its payload is empty. A capacity-only guard consumes
no bytes. Stack and register values remain available under either policy.

The [local cell example](../tests/resources/cell.hs) becomes a private stack
slot under ordinary `-O2`. Only bounded, straight-line action expansion with
scalar operations and direct reads and writes qualifies. The compiler checks
the original reservation, element type, lifetime and frame budget. Write
order and the original Region capacity and depth checks remain intact even
after all payloads move to the stack. A smaller frame budget or different
pass selection can therefore change whether a zero budget passes.

### Migration

Use `--legacy-regions` temporarily for sources written before the pure default.
It leaves explicit pragmas enabled and grants no IO permission. Use
`--allow-io` separately for [deprecated IO](EFFECTS.md#migrating-from-io).
The trusted bootstrap and historical corpus select both explicitly. No flags
are required for ordinary scalar code with explicit effects.

## How the stack bound is checked

The verifier checks every frame and outgoing edge against the advertised subtree bound. A frame needs room for its own stack use. An ordinary call also needs room for the child. A verified tail jump can reuse the caller's space. Guarded recursion requires a separate check of the capacity released by one unit of the recursion budget.

For a lower bound `B` and a requirement `T`, a failure at any unsigned capacity `R >= B` is possible exactly when `B < T`. Taking `R = B` witnesses the failure. The [stack tests](../tests/stack_gate.py) prove both implications over 64-bit values and exercise the default depth boundary. Z3 still checks both byte and call-depth obligations. A timeout or unknown result blocks publication.

## Try the failure paths

1. Repeat the compile with `-O0` and a fresh name. A growing recursive native call prevents publication. Inspect the diagnostic and retained IR.
2. Add `--recursion-limit=4`. Input 4 succeeds, while input 5 stops at the guard. The limit counts active calls in a recursive component. It does not count total calls.
3. Inspect [Meter](../examples/resources/Meter.hs.resources.json) and the [static resource profile](../qa/profile/README.md). Allocation, blocking operations, entry budgets and unresolved effects have distinct checks.

The verifier cannot predict elapsed time, scheduler behavior or available physical memory. The [trusted inputs](../qa/README.md#production-boundary-and-trusted-inputs) include the runtime, toolchain and host ABI. Recheck a modified image.
