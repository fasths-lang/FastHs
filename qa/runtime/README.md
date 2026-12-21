# Runtime diagnostic builds

Run from the repository root on Linux with Clang and its sanitizer runtimes.

~~~sh
make bin/fhs
python3 qa/runtime/check.py --sanitizer address --operations 100000000 --seed 12345 --report build/asan.json
python3 qa/runtime/check.py --sanitizer memory --operations 100000000 --seed 67890 --report build/msan.json
python3 qa/runtime/parallel.py --report build/parallel.json
~~~

The first run instruments C with ASan and UBSan. The second uses MSan,
including a fresh allocation marker when an address is reused. Both runs
compile generated code at each of -O0, -O1 and -O2 and set the corresponding
LLVM address or memory sanitizer attributes. UBSan does not add source-level
checks to pre-existing LLVM IR. The separate parallel script exercises the
scheduler and generated SIMD under TSan and ASan. LeakSanitizer can require a
less restricted host. If it is disabled, record that separately.

The parallel gate runs `tests/sanitize_parallel.sh` in a fresh directory.
It checks exact compiler arguments and outputs, rejects unexpected diagnostics
even with a zero exit code, and inspects the linked scheduler and SIMD range
functions for instrumented reads and writes. The four clean executions are
counted separately from two controls in the same `race.c` executable.
The worker writes first, then signals readiness. Relaxed atomics avoid
simultaneous accesses to TSan metadata while deliberately leaving the two
data writes unordered in the C memory model. Release/acquire orders the same
writes in the second mode. The first mode requires exactly one report of the
two four-byte writes at the same address and exit 86. The second requires
empty output and exit 0. All eight trials in each mode must match, including
the recorded diagnostic and image hashes. No failing run is retried. The launcher sets its own sanitizer options, preserving only an
explicit `ASAN_OPTIONS=detect_leaks=0` and recording the effective values.

The runtime tests require an exact exit status, diagnostic and allocation
telemetry for controlled panics. Positive controls must produce the specified
sanitizer finding in an isolated child. A missing compiler, missing control
diagnostic or failed process fails the run. A C-only or unsanitized invocation
is partial and exits nonzero. The seeded C model counts each checked operation
once. Its report breaks down region entry, exit, C allocation, fast bump,
packed lists and strings. Rerunning a seed does not expand input diversity.

The runtime uses a single owner for mutable state. Compile diagnostic builds
with FAST_RT_TRACK and pass freshly emitted LLVM text through
instrument.py's instrument() before linking. This inserts the allocation hook
only on a successful LLVM bump. Slow-path calls and list helpers are counted
by the C allocator. It rejects unexpected cursor users. The active high-water
mark includes alignment and simultaneous live regions. It excludes unused
capacity. Stack samples at allocator and region boundaries can miss deeper
calls. No counter measures allocations by external libraries or OS services.

Normal builds preserve the existing capacities. Invalid sizes, region limit
violations, underflow, depth overflow and invalid raw memory ranges terminate
with a diagnostic and exit 1. Exhausted handle slots close the new descriptor
and return EMFILE for openMode or panic for openOut. The FFI range check
cannot establish a raw pointer's lifetime or object size. ASan poisons unused
pool bytes, padding and retired scopes, but a reused address can conceal a
stale alias and adjacent live allocations lack red zones. The Str builder
check assumes a valid object extent and rejects non-pool destinations.
