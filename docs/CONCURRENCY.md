# Scoped concurrency

Import `Control.Concurrent` and use the operations inside `withRegion`. The owning thread prepares inputs, allocates the result and waits for all work before returning. Programs without parallel sites do not link the thread pool. See the [complete examples](../tests/ok/parallel.hs) and [channel loops](../tests/ok/channel.hs).

```haskell
module Main where

import Control.Concurrent

main :: IO ()
main = withRegion (1024 * 1024) $ do
  let xs = parMap 4 (\x -> x * x) [1..1000]
      total = parFoldMap 4 1024 100000 (+) 0 (\i -> i * i)
      (a, b) = parPair (\_ -> sum xs) (\_ -> last xs)
  printInt a
  printInt b
  printInt total
```

| Operation | Semantics |
|---|---|
| `parGenerate workers n f` | Compute indices in `[0,n)` exactly once and store in index order. A nonpositive count yields an empty list. |
| `parMap workers f xs` | Map in input order. Borrow forward and reverse packed lists directly. Pack a linked list once on the caller. |
| `parPair left right` | Run `left ()` and `right ()` once each. Explicit thunks defer strict evaluation. Results may have different types. |
| `parFoldMap workers grain n combine z f` | Fold fixed groups of `grain` indices from `z`, then left-fold partials in order from `z`. Only the partials are materialized. |
| `withChannel produce consume` | Run a producer on one helper and the consumer on the caller. Return the consumer's result after both finish. |

`workers` is in 1..64 including the caller. The runtime caps participation at the item count and calls the range directly for one participant. Use positive `grain`, an associative operation and its identity. Floating-point addition can round differently if the grain changes. Scheduling does not change grouping.

## Channels and safety

```haskell
withChannel :: ((Int -> IO Bool) -> IO ()) -> (IO (Maybe Int) -> IO a) -> IO a
```

`withChannelBatches` accepts messages of one to four integers via `One`, `Two`, `Three` and `Four`. Each batch occupies one slot and is delivered as a unit. Use the smaller constructors for a short tail.

A 1,024-slot FIFO supports the full 64-bit `Int` domain. Send waits for space and returns `False` on observing an early consumer exit. Success means enqueued. Receive waits for data and returns persistent `Nothing` after the producer returns and the queue drains. Stop an unbounded producer on `False`. Both sides must terminate. After a short spin, supported hosts try bounded hardware waits before yielding and sleeping. There is no asynchronous cancellation, detached `forkIO` or STM.

MirCheck R11 checks the specialized call graph at every optimization level. Callbacks may borrow immutable lists, strings and ADTs. Results must be region-free, including tuples and value ADTs. Workers cannot capture even a nested `Ref`, mutate a buffer, allocate in a region, enter another scope, perform ordinary I/O or call foreign code. Channel callbacks can sequence their own endpoint operations. The owner is the only thread allowed to enter the FastHs runtime from external C code. A trap is process-fatal. Only the first reporter flushes buffered output.

Each lifted worker has an explicit input and captures. Scalar loops call specialized `fastcc` functions directly. The pool starts lazily and balances ranges with work stealing. The same mutex publishes the stack capture record and joins all helpers before the owner may reuse storage. The pool persists between scopes and joins its threads on normal exit. No general-purpose heap allocation is requested per task. The runtime requests 128 MiB of stack per helper. The native verifier checks `worker_main` and all retained worker kernels before publication. Each helper has a default application budget of 100 MiB and 25,600 live frames. Thread startup, guards and library calls need their own headroom. See the [stack guarantee](../README.md#when-is-stack-overflow-impossible).

Each endpoint owns its cursor. Each slot has an atomic occupancy flag. A release store publishes a slot and an acquire load precedes its consumption. The reverse handoff permits slot reuse. After acquiring the producer close flag the consumer rechecks the slot so EOF cannot overtake the last item. The next scope clears abandoned slots only after both endpoints join.

## SIMD, fusion and CPU selection

```haskell
energy :: Int -> [Int] -> Int
energy workers xs = sum (parMap workers (\x -> x*x + 3) xs)
```

Call `energy` inside `withRegion`. For a packed list, the launch wrapper derives the count and the direction from the very same list view. Its ranges are disjoint subsets of that count. The generated loop loads the input directly and each thread accumulates into a private integer. No mapped list or per-element index check is needed. Ordinary indexing inside the callback still checks bounds. A linked input needs one packing pass. A shared result that other code reads still requires storage.

The specializer fuses an immediate `Int` sum over `parMap` or `parGenerate`, including a single-use binding followed by a sum. `[lo..hi]` with `Int` endpoints can also disappear from the fused path. Integer additions wrap modulo 2^64. Floating reductions keep their original order. The compiler emits explicit vector IR at `-O2` for straight-line arithmetic with homogeneous inputs, captures and results of type `Int`, `Float` or `Double`. It rounds down each chunk to whole vectors and runs a scalar tail. Complex callbacks retain their ordinary scalar implementation and LLVM can still optimize them. No fast-math flags are required.

For consecutive indices only, the compiler can prove a polynomial degree bound by examining every instruction. Constants and captures have degree 0, the index has degree 1, sums use the maximum and multiplication adds degrees. Any branch, unrecognized operation, bitwise operation or degree above 4 rules out this shortcut. Through degree four the sum is `Σ C(n,k+1)*Δᵏp(0)` for k from zero to the degree bound. Denominators cancel before unsigned modular multiplication. The caller validates the worker count and evaluates this constant-size expression without starting the pool. A packed list never qualifies by its contents.

| Option | Behavior |
|---|---|
| `-O2` on x86-64 | Emit baseline, AVX2 and AVX-512 range kernels. Choose once per launch using cached CPUID and XCR0 checks. The baseline remains legal on older machines. |
| `-march=native` | Ask Clang to target the build CPU. Use the executable only on a compatible host. |
| `-march=x86-64`, `-march=x86-64-v3`, `-march=x86-64-v4` | Build for one fixed x86-64 target. With `-S`, pass the same flag to the final Clang invocation. |
| `FASTHS_SIMD=baseline` or `avx2` | Cap the portable dispatcher for diagnosis. Cannot enable unsupported instructions or downgrade a fixed-target executable. |
| `FASTHS_SCHED=fixed` | Restore up to eight slices per participant and disable small-job worker limits for certified straight-line arithmetic. Channels always retain two participants. |
| `FASTHS_NUMA=local` | Prefer local first writes for large array outputs. Unknown topology permits remote stealing. Existing pages are never migrated. |
| `FASTHS_AFFINITY=spread` (default), `compact` or `off` | Spread helpers across the allowed CPUs or pin them compactly on Linux and single-group Windows. The caller keeps its affinity. The OS schedules helpers when pinning is off, unavailable or fails. |
| `FASTHS_WAIT=umwait` (default) or `off` | Use bounded hardware waits on x86-64 hosts exposing WAITPKG. Recheck the slot after arming the monitor and on every wake. If disabled or unavailable, spin, yield and sleep. |
| `FASTHS_STEAL=rtm` (default) or `off` | Try a transactional steal when the CPU exposes TSX RTM without the always-abort bit. No user code enters the transaction. Stealing continues via CAS on abort or when RTM is disabled or unavailable. |
| `FASTHS_HW=off` | Override individual settings. Disable pinning, UMWAIT and RTM and cap runtime SIMD dispatch at baseline. Threads, work stealing and compiler optimizations stay enabled. |

Set environment variables before launching the program. The first kernel selection or thread pool startup caches these settings. The four switches above also accept `0` and `false` for `off`. On VMs with unreliable feature reporting, use `FASTHS_HW=off ./app`. A fixed-target binary still requires a compatible CPU. In PowerShell, set `$env:FASTHS_HW = "off"` before running the program and use `Remove-Item Env:FASTHS_HW` to restore the default.

Each participant reserves its first slice, then drains the front of its own deque and steals from the back of others. On Linux and Windows it prefers workers reporting the same NUMA node. The runtime does not migrate pages, and missing topology information still permits stealing. A single atomic word holds both deque ends. No work is pushed during a scope, and a deque is never recycled until join.

Inspect [regressions](../tests/ok/parallel_simd.hs) and [benchmark results](BENCHMARKS.md). On Linux run `sh tests/sanitize_parallel.sh` after a build to instrument both the scheduler and the generated machine-code inputs.

## GHC regressions

[FastHs behavioral ports](../tests/ok/ghc_concurrent.hs) run at both optimization levels. The links pin the upstream tests to a single revision.

| GHC source | FastHs assertion and differences |
|---|---|
| [conc001](https://github.com/ghc/ghc/blob/00958be20d0dbe88d9d35917d201a22223daa619/testsuite/tests/concurrent/should_run/conc001.hs) | A single integer message determines the length of a borrowed greeting. The original transfers a string via an MVar. |
| [conc002](https://github.com/ghc/ghc/blob/00958be20d0dbe88d9d35917d201a22223daa619/testsuite/tests/concurrent/should_run/conc002.hs) | Check each streamed character through the newline and print the verified prefix after joining. |
| [conc006](https://github.com/ghc/ghc/blob/00958be20d0dbe88d9d35917d201a22223daa619/testsuite/tests/concurrent/should_run/conc006.hs) | Both workers read the same strict input and return 50005000. Lazy black-hole blocking is specific to GHC. |
| [setnumcapabilities001](https://github.com/ghc/ghc/blob/00958be20d0dbe88d9d35917d201a22223daa619/testsuite/tests/concurrent/should_run/setnumcapabilities001.hs) | Solve 12-queens with 8, 1 and 3 participants. Verify 14200 solutions. Change counts between scopes, using bit masks for the board. |

## Validation

Run `make bootstrap-check test` or `./bootstrap/build.ps1 -Check -Test`. The [native harness](../tests/parallel_runtime.c) requires a four-way rendezvous and tests 512 launches, exact range coverage, FIFO ordering and cursor wrap. Linux CI runs it under ASan/UBSan and TSan separately. These regression checks cover the observed executions. Other schedules remain possible.

Run `python3 bench/parallel.py` to compare whole-process medians including startup and shutdown, checking every checksum against a serial loop. It also measures one million channel messages. Set `RUNS` and `COUNT` to vary the sample count and compute workload. Small tasks can cost more to dispatch than to execute serially.

## Atomic integers and SPSC queues

[`Control.Concurrent.Atomic`](../lib/Control/Concurrent/Atomic.hs) provides region-owned `AtomicInt` and `AtomicArray`. Create them on the owner thread with `newAtomicInt value` or `newAtomicArray length value`. The array length must be positive. Indices start at zero and invalid indices trap. The owner and scoped channel callbacks can execute these operations. They do not grant access to ordinary mutable `Ref` values in a worker. The modules use internal primitives outside the current `--safe` profile.

| Operations | Ordering and result |
| --- | --- |
| `loadRelaxed`, `storeRelaxed` | Atomic access to one location, no publication of other writes |
| `loadAcquire`, `storeRelease` | Acquire and release, including publication when a load observes the release |
| `fetchAdd`, `exchange` | Acquire/release, return the old value. Addition wraps at 64 bits |
| `compareExchange cell expected next` | Strong CAS, returns the observed value. Equality with `expected` indicates success. Success uses acquire/release, failure uses acquire |

Loads and stores also have indexed `At` variants. The initial length word and all payload slots occupy `8 * (length + 1)` region bytes.

[`Control.Concurrent.SPSC`](../lib/Control/Concurrent/SPSC.hs) supports one producer and one consumer. `newSPSC n` accepts positive capacities, including one and non-powers of two. A queue reserves `8 * (n + 50)` region bytes for data, one spare slot, cursors, padding and length. No operation grows the buffer. Only the producer calls `tryWrite q x`, which returns `False` on full. Only the consumer calls `tryRead q`, which returns `Nothing` on empty. Both return immediately, and an unsuccessful operation leaves the contents unchanged. Each endpoint acquires the other cursor when it reaches its cached position. Release stores publish completed writes or release slots for reuse. Concurrent calls by multiple producers or multiple consumers are unsupported.

`withSPSC n producer consumer` uses the existing two-worker scope and passes each callback its own nonblocking operation. Both callbacks must agree on a termination protocol such as a known count or a final message. Empty is temporary and does not signal EOF. A callback that retries forever after its peer exits will prevent the join. Use `withChannel` if you need close notification. The region remains live until the join and is reclaimed by the enclosing `withRegion`. See [the benchmark](../bench/fasths/systems.hs) for a counted transfer.
