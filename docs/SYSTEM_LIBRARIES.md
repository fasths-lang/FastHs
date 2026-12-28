# System libraries

The core runtime manages FastHs values in regions. Optional Linux adapters operate on resources such as files, mapped pages, sockets and foreign library handles with their own lifetimes.

| Need | Entry point | Check |
|---|---|---|
| Decimal amounts with an explicit scale | [Data.Decimal.Scaled](../lib/Data/Decimal/Scaled.hs) and [Finance.Money](../lib/Finance/Money.hs) | Test signs, rounding, overflow and invalid scales at the conversion boundary. |
| Ordered data with bounded capacity | [Data.Queue.Ring](../lib/Data/Queue/Ring.hs) | Handle the full and empty results before changing an index. See also [concurrent channels](CONCURRENCY.md). |
| File views and append records | [System.FileView](../lib/System/FileView.hs) · [System.DurableLog](../lib/System/DurableLog.hs) | Bound the lifetime of views by the backing file. Check the result of each append and flush. |
| PostgreSQL, SQLite and Redis | [Native fixture](../tests/native/run.py) · [Backend libraries](BACKEND.md) | Keep connection state separate from application state. Reconcile unknown outcomes before retrying writes. |

## Linux daemon lifecycle

Link `native/linux.c`. On the main thread, call `System.Posix.watchShutdown` before starting workers. It blocks SIGINT and SIGTERM and returns a nonblocking [signalfd](https://man7.org/linux/man-pages/man2/signalfd.2.html) handle. Poll on that thread using `pollShutdown`. Zero means idle, 2 means SIGINT, 15 means SIGTERM and negative values indicate errors. A second watcher on the same thread fails with `-EBUSY`. After stopping workers, drain pending signals before `closeShutdown`. Closing restores the mask bits the watcher added. Any remaining pending signals can then take their normal action.

Use `System.Process.spawnSupervised "/path/to/worker" args` for a directly executed worker. The child restores default handling of SIGINT and SIGTERM, unblocks both, arms [PR_SET_PDEATHSIG](https://man7.org/linux/man-pages/man2/pr_set_pdeathsig.2const.html) with SIGTERM, then rechecks the parent PID before executing. Spawn from the long-lived main thread. Linux tracks the creating thread, and a privileged executable can clear the setting. A worker can handle or ignore SIGTERM. Keep using `wait` to reap children on normal shutdown. Ordinary `spawn` retains its PATH search and strips the watcher's extra signal mask from the child.

`System.Posix.mkdir "state" 448` requests mode 0700 subject to the umask. `System.Posix.unlink "state/item"` removes a file. Both return zero on success or a negative errno. Paths containing NUL and modes outside 0 through 511 are rejected.

## Reproduce the integration checks

Build as an ordinary Linux user. Install the dependencies listed in [the backend guide](BACKEND.md). Use `make test-native` for the original adapters and `make test-backend` for scoped requests, subscriptions, generated contracts, time and precision. The tests start their own temporary databases.

The native fixture passes an explicit set of C translation units. The verifier checks the reviewed adapter paths and file digests. Merely adding a file under `native/` does not authorize it. Changing an adapter requires reviewing its resource assumptions and refreshing the corresponding evidence. See [adapter selection](../tools/verify/adapters.py).
