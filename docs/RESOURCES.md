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

## Try the failure paths

1. Repeat the compile with `-O0` and a fresh name. A growing recursive native call prevents publication. Inspect the diagnostic and retained IR.
2. Add `--recursion-limit=4`. Input 4 succeeds, while input 5 stops at the guard. The limit counts active calls in a recursive component. It does not count total calls.
3. Inspect [Meter](../examples/resources/Meter.hs.resources.json) and the [static resource profile](../qa/profile/README.md). Allocation, blocking operations, entry budgets and unresolved effects have distinct checks.

The verifier cannot predict elapsed time, scheduler behavior or available physical memory. The [trusted inputs](../qa/README.md#production-boundary-and-trusted-inputs) include the runtime, toolchain and host ABI. Recheck a modified image.
