# Local backend measurements

Run from the repository root on Linux. The Rust comparison requires the
Cargo.lock dependencies in the local registry. The loader uses loopback,
inherited sockets, taskset and /proc. Install the [backend test dependencies](../../docs/BACKEND.md) first. No test contacts a deployed service.

```sh
ulimit -s unlimited
make bootstrap-check test-native test-backend
python3 -B bench/backend/run.py
```

To compare the current dispatcher with an API-compatible baseline, run
`python3 -B bench/backend/compare_dispatch.py --base REV` in a Git checkout.
Replace `REV` with a local tag or commit that contains `lib/Network/HTTP/Route.hs`.
Use `--base HEAD` for a harness check with identical sources.

The benchmark writes build/backend-bench/results.json. See the
[recorded samples](local-linux.json) for a local WSL2 run on an i7-13700
with Ubuntu Clang 18.1.3, GCC 13.3.0 and rustc 1.100.0. Only the Linux
target was exercised. Other operating systems and production workloads
require separate measurements.

## Echo protocol

Each process inherited 1 or 32 connected TCP sockets. The client sent
one byte per socket, received replies in order and verified every byte.
Each run warmed up for 256 batches and measured 32,768 additional
responses. Eight rounds rotated the four implementations, totaling
2,097,152 measured responses. The server and client ran on logical CPUs
0 and 10. The single-owner competitors used these builds.

- FastHs -O2 with the normal native stack checks and 64 readiness events per region.
- C++23 -O3, with either blocking round robin or level-triggered epoll.
- Rust release with Tokio 1.54.1, one current-thread runtime and one task per socket.

The serial baseline can stall on an inactive socket. All peers were active
in the timing comparison. The separate reactor test includes a stalled peer.
Latency includes client-side waiting for earlier sockets within each batch.
The table reports medians across rounds, except Max is the largest response
time observed. CPU includes warmup. The kernel accounted 100 ticks per second.
Across all 250 ms idle samples each server consumed zero **measurable** CPU ticks.
RSS is the median server high-water mark before shutdown.

| Clients | Implementation | Responses/s | p50 µs | p99 µs | Max µs | CPU ticks | RSS KiB |
|---:|---|---:|---:|---:|---:|---:|---:|
| 1 | C++ serial | 35,905 | 26.54 | 57.32 | 1,015 | 39 | 1,280 |
| 1 | C++ epoll | 35,141 | 26.91 | 59.30 | 1,090 | 40 | 1,282 |
| 1 | Tokio | 34,627 | 27.16 | 61.74 | 2,775 | 43 | 2,246 |
| 1 | FastHs | 35,211 | 26.79 | 60.19 | 1,449 | 40 | 1,312 |
| 32 | C++ serial | 305,033 | 38.02 | 100.87 | 1,026 | 11 | 1,280 |
| 32 | C++ epoll | 284,851 | 39.68 | 118.07 | 1,067 | 11 | 1,280 |
| 32 | Tokio | 223,124 | 46.65 | 138.33 | 1,008 | 15 | 2,268 |
| 32 | FastHs | 281,882 | 39.82 | 118.72 | 983 | 12 | 1,316 |

FastHs delivered 26.3% higher throughput than Tokio at 32 connections and
1.0% less than raw C++ epoll. Differences near 1% are small for a shared
workstation. The serial baseline led throughput under this synchronized
load. These results cannot establish an overall backend ranking. In particular
they omit HTTP, database transactions, external network latency and TLS.

## Route lookup and tracing

The dispatch comparison runs 20,000 dynamic selections among 64 templates,
checking both the selected operation and the captured page. Both builds use
the same FastHs compiler, test executable source, and native stack verification.
The old module is loaded directly from Git with a local module rename.
In nine alternating rounds on CPU 0, median lookup time fell from 7,260.75 ns
to 123.00 ns (59.0×). This is a lookup improvement over the prior implementation.
The fixture uses distinct leading segments. Many routes sharing a prefix
can still share one bucket. Setup cost and HTTP parsing are outside the timer.

TraceBench times 100,000 samples per round. Both paths read the monotonic
clock, scope scratch space and return a checksum. Beginning and rendering
one structured span raised median time from 20.72 to 192.18 ns per sample.
It uses an existing context and excludes the asynchronous worker, datagram
transmission and collector. The backend integration tests separately check
queue pressure and export with a missing receiver.
