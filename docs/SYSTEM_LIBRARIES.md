# System libraries

The core runtime manages FastHs values in regions. Optional Linux adapters operate on resources such as files, mapped pages, sockets and foreign library handles with their own lifetimes.

| Need | Entry point | Check |
|---|---|---|
| Decimal amounts with an explicit scale | [Data.Decimal.Scaled](../lib/Data/Decimal/Scaled.hs) and [Finance.Money](../lib/Finance/Money.hs) | Test signs, rounding, overflow and invalid scales at the conversion boundary. |
| Ordered data with bounded capacity | [Data.Queue.Ring](../lib/Data/Queue/Ring.hs) | Handle the full and empty results before changing an index. See also [concurrent channels](CONCURRENCY.md). |
| File views and append records | [System.FileView](../lib/System/FileView.hs) · [System.DurableLog](../lib/System/DurableLog.hs) | Bound the lifetime of views by the backing file. Check the result of each append and flush. |
| PostgreSQL, SQLite and Redis | [Native fixture](../tests/native/run.py) · [Backend libraries](BACKEND.md) | Keep connection state separate from application state. Reconcile unknown outcomes before retrying writes. |

## Reproduce the integration checks

Build as an ordinary Linux user. Install the dependencies listed in [the backend guide](BACKEND.md). Use `make test-native` for the original adapters and `make test-backend` for scoped requests, subscriptions, generated contracts, time and precision. The tests start their own temporary databases.

The native fixture passes an explicit set of C translation units. The verifier checks the reviewed adapter paths and file digests. Merely adding a file under `native/` does not authorize it. Changing an adapter requires reviewing its resource assumptions and refreshing the corresponding evidence. See [adapter selection](../tools/verify/adapters.py).
