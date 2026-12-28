# FastHs backend libraries

All commands run from the repository root on Linux with the normal verified toolchain.
Run `ulimit -s unlimited` for the compiler. Test servers use private Unix sockets or
loopback. Never pass deployment credentials to a fixture.

Install the pinned test dependencies in a local directory and run the complete
backend acceptance suite as an unprivileged user with Python assertions enabled.

```sh
make verify-deps
python3 -m pip install --only-binary=:all: --target build/backend-deps -r tests/backend/requirements.txt
make bootstrap-check test-native test-backend
```

Supply PostgreSQL server tools (PGBIN if needed), libpq headers, psql, Redis,
hiredis, SQLite, libcrypto.so.3 and zdump. Service tests use disposable data
directories. Each generated binary must pass the native stack checker, including
the binary digest and exact adapter set. The contract suite invokes an independent
OpenAPI validator. The native suite checks the original integrations with the
five adapters it actually links. The backend suite rejects a changed adapter in
a temporary copy.

See [local throughput, latency and CPU measurements](../bench/backend/README.md)
for the workload, build settings, raw samples and limits of comparison.

## Readiness

Link `native/reactor.c` for `Network.Reactor` and `native/linux.c` for binary socket
operations. See [the one-byte TCP server](../examples/backend/Echo.hs) and run
`python3 -B tests/backend/reactor.py`. The harness passes connected descriptors,
leaves one client stalled and exercises a hot stream alongside four small clients.

One owner watches up to the requested capacity (1 to 1,048,576). Tickets belong to
one loop. Only the owner changes registrations, reads events or closes the loop.
Unregister **before** closing a descriptor. Each new registration gets a fresh
generation, including when a kernel batch still contains an event for a removed
slot. Treat readiness as a hint. Check the actual read or write, handle short
transfers and drain readable bytes before processing EOF. Maintain a bounded
output queue for pipelined protocols. The example requires one outstanding byte
per client and exits on a blocked write.

Each next call delivers at most one event. Linux rotates across batches of up to
128 level-triggered events. Bound work per event and call next again even if the
previous socket could make more progress. Timeouts are relative milliseconds,
recomputed against CLOCK_MONOTONIC on EINTR. Wakeups coalesce. A native producer
using the C wake operation must stop before owner shutdown and must never share a
FastHs region. All other operations are single-owner. Negative results carry errno.

The native stack certificate checks the linked image and adapter digest. Kernel
operations, descriptor lifetime in application code, heap allocation and libc
behavior remain outside the proof. The loop uses one allocation at creation and
no per-event C allocations.

## Scoped tasks

`Control.Concurrent.Scope` is cooperative. Call `spawn` for an available slot,
`resume` for one nonblocking step on readiness and `join` to poll for a result.
Use the same monotonic clock for the scope and its steps. Durations are in ns.
The caller drives readiness and must poll at deadlines. Each nested scope drains
on return. Pass the remaining outer time when setting a nested deadline.
`race` cancels the pending loser, with left preference for simultaneous results.
Declare potentially mutating steps **before** issuing I/O. Cancellation and
expiry report whether effects may need reconciliation. They never undo a write.

A slot stays reserved until the scope returns. Bind resources by slot index and
supply a nonblocking release action. This runs once per admitted slot on normal
scope exit, including unfinished tasks. Cleanup must make outstanding I/O safe
before its storage expires. A non-cancellable foreign operation belongs in a
worker with independent storage. Report it as outstanding until joined or reaped.
A process trap needs separate isolation. Never dispatch arbitrary code in an
uninterruptible step. See `python3 -B tests/backend/scope.py`, including a
compile-time rejection of a task escaping its region.

## PostgreSQL pool

Link the same adapter and flags as Database.PostgreSQL. Run
`python3 -B tests/backend/pool.py` for a complete two-connection example.
Open and replenish on a dedicated database owner with a connection timeout.
Both can block. Never run these operations in an HTTP event turn or concurrently
access one pool. Maximum size is 1,024. Checkout takes an absolute monotonic
deadline in nanoseconds. Retry EAGAIN on availability with the same deadline and
arrival time for timedCheckout. That age includes previous attempts. Record
elapsedNs separately for each successful query and commit.

Use start with bound parameters, then poll on socket readiness and on timeout.
wantsWrite flushes output and returns 1 for write interest, 0 for read interest
or a negative value on failure. A statement gets a relative timeout in ns. Set a
server statement_timeout too. Limit result sizes in SQL. libpq buffers results
outside FastHs regions. COPY and pipelining are unsupported. Do not transfer
ownership of a lease or retain a registration after closing a socket.

Server contains SQLSTATE. Local represents local rejection. Unknown means a
response could not be established. Cancel drops the session and reports Unknown
for an outstanding call. Closing a socket does not establish a server rollback.
Never automatically replay an uncertain write. Reconcile using a durable
application identifier. On the success path explicitly commit, or roll back a
failed transaction. Poll reset to completion and release only after DISCARD ALL.
Discard a lease on cleanup failure. Drain outstanding leases before pool shutdown.

## Admission and isolation

`System.RequestBudget` debits cumulative input, temporary, streamed output and
external bytes plus buffer, handle and queue counts. Reserve before allocation,
each streamed chunk and each work submission. Refused reservations change
nothing. Cancellation and deadlines are checked at admission points. Keep one
budget per request and enforce actual region limits separately. Costs are
declared by the application. The compiler checks region escape, while these
runtime counters cannot measure third-party memory or catch a process trap.

Run untrusted-size transformations in a dedicated single-process executable
using `isolated` from a supervisor, never the reactor. Only NotStarted rules
out an external effect. Reconcile the request identifier after any other
failure and retain Outstanding until reaped. Close inherited descriptors on
exec. This is fault isolation, with no automatic OS memory or filesystem limits.
`tests/backend/BudgetTest.hs` covers each resource, 50,000 failed admissions
in short regions, timeout, child failure and a subsequent successful request.

## WebSocket server

Link `native/websocket.c -l:libcrypto.so.3` on Linux. The handshake uses the
OpenSSL one-shot digest required by RFC 6455. Verify the HTTP request length,
method, path, Origin and admission policy before creating a subscription.
`upgrade` validates the protocol fields and invokes the application hook before
returning a 101 response. No extensions or subprotocols are negotiated.

Allocate one session per accepted client. Bound both frame and aggregate message
sizes. Bound the output ring separately. Process one input frame at a time.
receive returns -11 for incomplete input and -115 after a non-final fragment.
The owner must close on invalid frames, invalid UTF-8 or an oversized message.
Queue Pong for Ping and reply once to Close. For a full transmit ring (-105)
either wait for writable readiness and retry that entire message, or explicitly
disconnect the slow client. flush advances the ring by the short write, returning
bytes still pending or negative errno. Check expired on timer turns, unregister
the socket, release subscriptions and close the session independently of socket
ownership. Each call uses region temporaries. Budget at least one maximum message
plus copies in a per-turn region. On reconnect, fetch a fresh application snapshot
and resume from its revision before consuming later notifications.

`tests/backend/websocket_test.py` uses an independent Python client. Install
test dependencies into build/backend-deps from tests/backend/requirements.txt
and include that directory in PYTHONPATH. The fixture performs the refresh
exchange on each connection.

## Redis commands

Link `native/redis.c -lhiredis`. Use `Database.Redis.commandBytes db ["MGET", key1, key2] cap` for RESP2. Each `Str` argument carries its own byte count, including empty strings and embedded NULs. A successful exchange returns `Right` with a `Bulk`, `Status`, `IntegerReply`, `Nil`, `Array` or `ServerError`. Inspect the bytes of `ServerError` for diagnostics such as `NOSCRIPT`. A missing key in an array occupies its own `Nil` position.

Allow nine bytes for every reply node including arrays, plus all string, status and error bytes. The reply buffer is limited to 16 MiB and the adapter traverses at most 64 open nonempty arrays. A short buffer returns `Left (-90)` and excess depth returns `Left (-75)`. These limits apply to the adapter's copy after hiredis receives the reply. A mutation can have succeeded even when copying fails. Avoid automatic retries.

The scalar `command` API keeps its original payload-only capacity, `-61` for nil, `-121` for server errors and `-71` for unsupported reply shapes.

## SQLite parameters and results

Link `native/sqlite.c -lsqlite3`. `Database.SQLite.executeNullable` accepts `[Maybe String]`, mapping `Nothing` to SQL NULL. Use `executeTyped` for mixed values such as `[Int64 42, Text "label", Blob bytes, Null]`. Use `Blob` for arbitrary bytes. `column` preserves blob bytes, returns `Right ""` for empty values and `Left (-61)` for SQL NULL. Text-only argument lists and SQL source reject embedded NULs.

Each connection has one forward cursor and caches eight prepared statements with round-robin eviction. Each native execution resets the prior cursor and [clears its bindings](https://sqlite.org/c3ref/reset.html). Only single statements are admitted. A result of 1 indicates a row, 0 means completion and a negative SQLite code means failure. Read `extendedErrcode` immediately after a failed execution or step to obtain the [extended result](https://sqlite.org/c3ref/errcode.html), for example 2067 for a UNIQUE constraint. A later execution can replace this value, including a batch rollback. `changes` reads [SQLite's count of rows directly affected by the last completed INSERT, UPDATE or DELETE](https://sqlite.org/c3ref/changes.html).

## Redis Pub/Sub

Link `native/subscription.c native/linux.c`. Supply a numeric IPv4 endpoint on
a trusted network. Dedicated RESP2 connections support exact channels and raw
binary messages. This adapter does not negotiate authentication, TLS or cluster
redirection. Set a wire-size cap per connection and a connect timeout. Connect
and reconnect on a supervisor, outside the poll loop. Call next until Pending
with a per-turn work limit. Register the descriptor for read readiness only.
Each turn needs temporary region space for up to two frame copies.

Treat Gap (including overflow, malformed input and EOF) as loss of continuity.
Stop applying messages, renew the stream via reconnect and check every expected
Subscribed acknowledgement. Rebuild from an authoritative revision and
deduplicate buffered changes. If the application's own queue fills, close the
connection and follow the same procedure. Unsubscribe all, drain confirmations
to count zero and close on shutdown. Redis Pub/Sub has no durable replay.
See `tests/backend/subscription.py` for a private Redis and binary protocol test.

## HTTP route tables

Compile a list of up to 256 Spec values once at startup. Overlapping templates
for one method, repeated captures and duplicate operation names are configuration
errors. An immutable vector groups routes by their first literal path segment.
Routes starting with a capture use a fallback list. Lookup always checks the
whole path even on a hash collision. Worst-case lookup scans all entries. Each
admitted JSON request passes through method and path selection, byte limits,
required headers, a policy hook, schema checks and the handler-specific typed
decoder. The handler output type must agree with its response encoder. Use the
existing HTTP parser only on an already bounded request. Enforce HTTP framing,
raw UTF-8, request line and header limits before constructing HttpRequest.

The flat-object codec preserves exact numeric lexemes, allows at most 128 fields
and rejects duplicate decoded keys, malformed escapes and nested structures.
Absent and explicit null are distinct. Match path segments as transmitted and
decode query parameters once. This initial route profile requires JSON objects
and names for required query and header fields. Do not silently model a nested
or custom wire format with it. Application status codes use declared schemas.
Built-in rejection responses have a numeric error field.
Run `python3 -B tests/backend/routes.py`. The unoptimized fixture explicitly
uses the compiler's checked recursion budget of 512 for large tuple arguments.
The optimized fixture passes native verification without that option.

## Offline OpenAPI

Edit [service.json](../examples/backend/service.json) and run
`python3 tools/backend/openapi.py examples/backend/service.json examples/backend/generated`.
Repeat with `--check` in CI to reject stale output. Import the generated Routes
module from FastHs. Version 3.1.0 describes the same flat request alternatives
and response records. Required and nullable are independent. Decimal strings
preserve the exact spelling and UTC timestamps use nine fractional digits.
Custom validation in a policy hook is outside the schema. The generator rejects
unsupported field encodings. The independent validator and compiled handler
comparison live in tests/backend/schema.py.

## Structured tracing

Use `System.Trace` with `native/worker.c -lpthread`. Pass Context explicitly to
each scoped task. Supply fresh lowercase hexadecimal trace and span IDs. Child
spans retain the parent ID. Use distinct Acquire, Query, Commit, Dispatch and
Encode phases. Wall time anchors each span. Durations use monotonic samples.
Only IDs, phase, status and timestamps enter the structured event. Arbitrary
headers, SQL, bound parameters and connection strings have no fields here.

Provide a connected local datagram socket to an OTLP/JSON bridge. Keep it open
until close joins the worker. The bridge forwards one complete JSON document
per datagram to a collector. Export runs off the owner, using fixed 512-byte
slots. Drain collect regularly. Queue rejection and failed transmissions are
counted separately from the uncollected completions returned on shutdown.
Delivery is best effort. `tests/backend/trace.py` covers overflow, a missing
receiver, monotonic duration and isolation between two traces.

## Exact decimal and civil time boundaries

`Data.Decimal.Scaled` adds a separate typed Value with explicit precision 1–76
and scale 0–precision. Parsing rejects excess fractional digits. Accumulate
and productSum retain exact Integer coefficients without per-row rounding.
Apply a rounding mode only in finish or convert. Keep the original Data.Decimal
for fixed NUMERIC(38,12) operations. Size regions for the intermediate Integer
limbs. Serialize exact values as decimal strings.

`Data.Time.Zoned` separates whole seconds and fractional nanoseconds. Use
parseUtc and formatUtc on canonical UTC text. exactMicros rejects precision
loss. Generate versioned transitions offline with
`python3 tools/backend/timezone_table.py America/New_York 2024 2027`.
Store this expression with the application and review tzdata revisions. The
last year is exclusive. local uses binary search. resolve returns the two
instants of a fold in chronological order and reports gaps or unsupported
dates explicitly. The caller decides how to resolve a fold. Civil times must
never drive monotonic deadlines. See `tests/backend/financial.py`.

## PostgreSQL generation

Use tools/backend/catalog.sql with psql on a reviewed base table. Check in
the JSON output. Generate the row and verify drift using

```sh
python3 tools/backend/pg_types.py examples/backend/generated/{sample.json,SampleRow.hs} --check
```

Omit `--check` to regenerate. This checks the supplied snapshot. CI must also
compare the snapshot against a database built from the current migrations.
The catalog digest covers names, column order, precision, enum labels and
nullability. Query projections, including outer joins, require a separate
reviewed mapping with explicit nullability. Unsupported types and names that
cannot be mapped uniquely fail generation. The profile supports simple ASCII
names and up to 128 columns.

Select columns explicitly in snapshot order. Use UTC and ISO date formatting
on the session. The decoder accepts canonical UUIDs, finite decimal values,
years 0001–9999, and timestamps up to the declared fractional precision.
Date and local time fields have separate types. A failed conversion reports
the expected column and type. Never log raw row data. Use the generated
params function and executeNullable or Pool.startNullable to distinguish SQL
NULL from empty text. See tests/backend/pg_types_test.py for the isolated
catalog check, round trips and drift cases.

## Pure transition proofs

Run the following check against the pinned verifier installation.

```sh
PYTHONPATH=build/verify-python python3 -B tools/backend/machine.py \
  examples/backend/lifecycle.json examples/backend/generated/Lifecycle.hs --check
```

Fields give an inclusive signed 64-bit domain and initial value. Events form
a finite input alphabet. requires is the machine-checked input assumption,
with boolean combinations of comparisons of fields and literals. A false
precondition returns Nothing. when controls a simultaneous update. Omitted
fields stay unchanged. Expressions support comparisons, addition, subtraction,
and boolean conjunction and disjunction. No general FastHs source is parsed.

The generator emits a pure transition and Z3 formulas from the same expression
nodes. It checks initialization, every admitted transition, signed arithmetic
intermediates, field domains, named invariants over mathematical integers,
and immediate repeated delivery of each event. The example also tracks
identities across intervening events. Its assumptions about identity stability,
execution quantities and event classification are external obligations.

A successful inductive check applies at arbitrary sequence length from the
specified initial state. Failure includes a model and a separate bounded
search for a reachable trace. No trace within the bound is inconclusive.
The positive CLI only emits a module after proof. Check mode compares the
module byte for byte and always reruns the proof. Reports bind the input,
implementation, checker and solver version. The generator, compiler and Z3
are trusted. This check does not establish properties of database or network
side effects. tests/backend/machine_test.py injects duplicate counting,
compiles both transitions and runs the concrete witness against both.
