"""Selected library properties. Separate actual LLVM evaluation from
mathematical transition models. The latter do not verify libc or DB engines.
"""
import hashlib
from pathlib import Path

import adapters
import z3

from compiler_bridge import ROOT, compile_file_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor

LIMIT = 10**38
MAX = 2**63 - 1
CAP = 1 << 24


def compiled(ledger, auditor):
    def load(path, label):
        code, _ = compile_file_ir(path, flags=("-O0", "--mir-passes=none"))
        auditor.record_ir(label, code, verify_ir_safety(code, require_main=True))
        return SymbolicExecutor(parse_module(code))

    def check(module, func, args, spec, valid=True, detail=""):
        ok, actual, truncated, _ = ex.call(ex.find_function(func), args)
        ledger.prove_valid(module, "infra_ir_" + func, z3.Implies(
            valid, z3.And(ok, z3.Not(truncated), actual == spec)),
            detail="Emitted LLVM, -O0 without MIR passes. " + detail)

    ex = load(Path(__file__).with_name("InfrastructureTV.hs"), "InfrastructureTV")
    a, b, c, d = z3.BitVecs("infra_a infra_b infra_c infra_d", 64)
    x, y = z3.Concat(a, b), z3.Concat(c, d)
    inside = lambda v: z3.And(v > -LIMIT, v < LIMIT)
    check("Data.Decimal", "InfrastructureTV_decValid", [a, b], inside(x))
    check("Data.Decimal", "InfrastructureTV_decAdd", [a, b, c, d],
          z3.And(inside(x), inside(y), inside(z3.SignExt(1, x) + z3.SignExt(1, y))),
          detail="Exact acceptance and value with a signed 129-bit reference sum")
    check("Data.FixedPoint", "InfrastructureTV_unitSum", [a, b], (a+b)*10**12,
          detail="Low coefficient word of a same-unit sum of two whole Int amounts")
    check("System.Clock", "InfrastructureTV_deadline", [a, b],
          z3.And(b >= 0, z3.SignExt(1, a) + z3.SignExt(1, b) <= MAX))
    check("Data.Binary", "Data_Binary_validRange", [a, b, c],
          z3.And(b >= 0, c >= 0, z3.SignExt(1, b) + z3.SignExt(1, c) <= z3.SignExt(1, a)))
    for module, name, lo, hi in [
        ("System.CPU", "validCPU", 0, 1023),
        ("System.Process", "validSignal", 1, 64),
        ("System.Posix", "validMode", 0, 0o777),
        ("System.DurableLog", "validSize", 1, CAP),
        ("Database.PostgreSQL", "validIndex", 0, 2**31-2),
        ("Database.SQLite", "validBusyTimeout", 0, 2**31-1),
        ("Network.Socket", "validTimeout", 0, 2**31-1),
        ("Foreign.Native", "validBuffer", 0, CAP),
    ]:
        check(module, module.replace(".", "_") + "_" + name, [a],
              z3.ULE(a-lo, hi-lo), detail=f"Admissible inclusive interval [{lo},{hi}]")
    check("Database.SQL", "Database_SQL_successful", [a], z3.Extract(63, 63, a) == 0)
    check("Database.Redis", "Database_Redis_validEndpoint", [a, b],
          z3.And(z3.ULE(a, 65535), z3.ULT(b-1, 2**31-1)))
    check("System.Config", "System_Config_newer", [a, b], z3.And(a >= 0, b > a))
    check("System.SharedMemory", "System_SharedMemory_validLayout", [a, b],
          z3.And(z3.ULT(a-1, CAP), z3.ULT(b-1, CAP)))
    check("Control.Concurrent.Worker", "Control_Concurrent_Worker_validCapacity", [a, b],
          z3.And(z3.ULT(a-1, 2**20), z3.ULT(b-1, CAP-8), z3.ULE(a*b, 2**30)))

    # Actual shared PostgreSQL/SQLite control flow, with arbitrary return
    # codes. Two materialized writes are a bounded harness, not induction
    # over a database or an assumption that rollback always succeeds.
    ex.max_loop_iters = 4
    rollback = z3.BitVec("rollback", 64)
    failure = z3.If(b < 0, b, z3.If(c < 0, c, d))
    ok, result, truncated, _ = ex.call(ex.find_function("InfrastructureTV_twoRows"),
                                      [a, b, c, d, rollback, z3.BitVecVal(0, 8)])
    expected = z3.If(a != 0, a, z3.If(z3.Or(failure == 0, rollback == 0), failure, rollback))
    ledger.prove_valid("Database.SQL", "infra_ir_two_rows",
                       z3.And(ok, z3.Not(truncated), result == expected), kind="bounded",
                       detail="Emitted LLVM runBatch, two rows, all five symbolic Int return codes")

    ex = load(Path(__file__).with_name("BackendTypesTV.hs"), "BackendBoundaryIR")
    # Specialization erases this newtype accessor. Check the compiled wrapper
    # on both fields of an arbitrary list descriptor, including empty lists.
    pointer = ("ptr", "uuid_chars", ())
    ok, projected, cut, _ = ex.call(ex.find_function("BackendTypesTV_uuidProjection"),
                                    [(pointer, a)])
    prop = "uuid_text_preserves_pointer_and_length"
    ledger.prove_valid("Database.PostgreSQL.Codec", prop,
                       z3.And(ok, z3.Not(cut), projected[0] == pointer, projected[1] == a),
                       detail="Compiled uuidText projection preserves both fields of the erased list.")
    auditor.builtins["Database.PostgreSQL.Codec.uuidText"] = prop
    check("Data.Decimal.Scaled", "BackendTypesTV_validFormat", [a, b],
          z3.And(z3.ULE(a-1, 75), z3.ULE(b, a)),
          detail="Precision 1 through 76, scale from zero to precision.")
    check("Data.Time.Zoned", "BackendTypesTV_validInstant", [a, b],
          z3.And(z3.ULE(a + 62135596800, 253402300799 + 62135596800),
                 z3.ULT(b, 1000000000)), detail="Years 1 through 9999 and fractional nanoseconds.")

    ex = load(ROOT / "tests/ok/bounded.hs", "InfrastructureContainers")
    check("Data.Slab", "Data_Slab_matches", [a, b, c], z3.And(a == b, ~c == 0))
    check("Data.HashMap.Fixed", "Data_HashMap_Fixed_nextSlot", [a, b],
          z3.If(b == a-1, 0, b+1), z3.And(a > 0, b >= 0, b < a), "Occupied probe with valid slot")
    check("Control.Concurrent.SPSC", "Control_Concurrent_SPSC_advance", [a, b],
          z3.If(b < a, b+1, 0), z3.And(a > 0, b >= 0, b <= a), "SPSC cursor in [0,n]")

    ex = load(ROOT / "tests/ok/decimal.hs", "InfrastructureDecimal")
    q, r, denom = z3.BitVecs("quotient remainder divisor", 128)
    negative = z3.Bool("negative")
    twice = z3.ZeroExt(1, r)*2
    extended = z3.ZeroExt(1, denom)
    specs = [False, z3.And(negative, r != 0), z3.And(z3.Not(negative), r != 0),
             z3.Or(z3.UGT(twice, extended), z3.And(twice == extended, q & 1 == 1))]
    for tag, spec in enumerate(specs):
        ok, actual, truncated, _ = ex.call(ex.find_function("Data_Decimal_roundUp"),
                                          [(z3.BitVecVal(tag, 64),), negative, q, r, denom])
        ledger.prove_valid("Data.Decimal", "infra_ir_round_" + str(tag), z3.Implies(
            z3.ULT(r, denom), z3.And(ok, z3.Not(truncated), actual == spec)),
            detail="Compiled rounding decision, unsigned remainder < divisor, 129-bit reference")


def models(ledger):
    """Inductive steps and mathematical bounds, independent of LLVM execution."""
    # The Linux ownership adapter widens unsigned uid_t to the signed FastHs Int.
    # Check every pair, including high-bit IDs. The OS supplies both values.
    effective, owner = z3.BitVecs("linux_euid linux_owner", 32)
    uid = z3.ZeroExt(32, effective)
    ledger.prove_valid("Linux", "infra_model_effective_uid",
                       z3.And(uid >= 0, (uid == z3.ZeroExt(32, owner)) == (effective == owner)),
                       detail="Linux uid_t widening and equality in the ownership fixture")

    def prove(module, name, hypotheses, result, note):
        ledger.prove_valid(module, "infra_model_" + name, z3.Implies(z3.And(*hypotheses), result),
                           logic=None, detail="Model. " + note)

    # These are boundary models. Adapter I/O, timing and the OS are checked
    # separately with the disposable fixtures in tests/backend.
    original, current = z3.BitVecs("original_mask current_mask", 64)
    watched = z3.BitVecVal((1 << (2-1)) | (1 << (15-1)), 64)
    added = watched & ~original
    restored = current & ~added
    prove("System.Posix", "restore_watched_signals", [current & watched == watched],
          z3.And(restored & watched == original & watched, restored & ~watched == current & ~watched),
          "Watch SIGINT and SIGTERM. Close and ordinary spawn remove only newly blocked signals.")
    armed, checked, died = z3.Ints("armed checked died")
    can_exec = died > checked
    prove("System.Process", "parent_death_window", [armed < checked, died != checked],
          z3.And(z3.Implies(died < armed, z3.Not(can_exec)),
                 z3.Implies(can_exec, armed < died)),
          "For a single-threaded parent, recheck its PID after arming, assuming Linux reparenting. "
          "Delivery and worker response are exercised separately.")
    slot, count, size = z3.Ints("task_slot task_count payload_size")
    prove("Control.Concurrent.Scope", "task_slot_separation",
          [0 <= slot, slot < count, count <= 1048576],
          z3.And(4*slot >= 0, 4*slot+3 < 4*count, 4*slot+3 < 4*(slot+1), 4*count <= MAX),
          "Four task words, including the dispatch guard, fit the allocated array.")
    budget, debit = z3.BitVecs("remaining debit", 64)
    prove("System.RequestBudget", "admitted_debit",
          [budget >= 0, debit >= 0, debit <= budget],
          z3.And(budget-debit >= 0, budget-debit <= budget,
                 z3.ZeroExt(1, budget-debit) + z3.ZeroExt(1, debit) == z3.ZeroExt(1, budget)),
          "Each admitted nonnegative cost component preserves the original total.")
    lost, status = z3.BitVecs("trace_lost trace_status", 64)
    updated = z3.If(z3.And(status < 0, lost < MAX), lost+1, lost)
    prove("System.Trace", "loss_counter", [lost >= 0],
          z3.And(updated >= lost, (updated > lost) == z3.And(status < 0, lost != MAX)),
          "Failures increment the loss counter unless already at the signed maximum.")
    tick, previous, idle, grace = z3.BitVecs("tick previous idle grace", 64)
    duration = z3.If(z3.Bool("closing_session"), grace, idle)
    prove("Network.WebSocket", "elapsed_clock",
          [tick >= 0, previous >= 0, idle > 0, grace > 0],
          z3.Or(tick < previous, tick-previous >= duration) ==
          z3.Or(tick < previous, z3.ZeroExt(1, tick) >=
                z3.ZeroExt(1, previous) + z3.ZeroExt(1, duration)),
          "Subtraction after a monotonic clock sample matches a widened absolute deadline.")
    ticket, flags = z3.BitVecs("event_ticket event_flags", 64)
    packet = (ticket << 3) | flags
    prove("Network.Reactor", "ready_ticket_bit_fields",
          [ticket > 0, ticket <= MAX >> 3, z3.ULE(flags, 7)],
          z3.And(packet > 1, packet >> 3 == ticket, packet & 7 == flags),
          "Valid tickets survive packing with the three readiness bits and avoid wake and timeout.")
    bucket, char, length = z3.Ints("bucket char_code channel_length")
    prove("Network.HTTP.Route", "bucket_index",
          [count > 0, count <= 256, bucket >= 0, bucket < count, char >= 0, char <= 0x10ffff],
          z3.And(bucket*31 + char <= MAX, (bucket*31+char) % count >= 0,
                 (bucket*31+char) % count < count),
          "One rolling hash step for at most 256 routes and a Unicode scalar.")
    prove("Database.Redis.Subscription", "channel_and_data_slices",
          [size >= 7, size <= CAP, length >= 0, length <= size-7],
          z3.And(7+length <= size, size-7-length >= 0, 7+length+(size-7-length) == size),
          "After native frame validation the header, channel and payload partition the buffer.")
    prove("Database.PostgreSQL.Codec", "timestamp_fraction_padding",
          [0 <= count, count <= 6, 0 <= length, length <= count],
          z3.And(9-length >= 3, 19+1+length+(9-length)+1 == 30),
          "PostgreSQL microsecond precision expands to the canonical UTC timestamp width.")
    waiting, unknown = status == 0, status == -115
    local = z3.Not(z3.Or(waiting, unknown))
    prove("Database.PostgreSQL.Pool", "unknown_submission_keeps_responsibility", [],
          z3.And(z3.If(status == 0, 0, z3.If(status == -115, 1, 2)) ==
                 z3.If(local, 2, z3.If(unknown, 1, 0)), z3.Not(z3.And(local, unknown))),
          "An ambiguous native submission is distinct from a local failure and from waiting.")

    q, r, whole, part, d, bit = z3.Ints("q r whole part d bit")
    scaled = [0 < d, d < LIMIT, q >= 0, q < LIMIT, 0 <= r, r < d, whole >= 0, whole < LIMIT,
              0 <= part, part < d, z3.Or(bit == 0, bit == 1)]
    t = 2*r + bit*part
    carry = z3.If(t >= 2*d, 2, z3.If(t >= d, 1, 0))
    next_q, next_r = 2*q + bit*whole + carry, t-carry*d
    prove("Data.Decimal", "wide_product_prefix", scaled,
          z3.And(next_r >= 0, next_r < d, t < 2**128, next_q < 2**128, next_q >= 0,
                 next_q*d + next_r == 2*(q*d+r) + bit*(whole*d+part)),
          "Binary multiplication step from quotient and remainder zero. Inputs below 10^38.")
    prove("Data.Decimal", "decimal_digit", [0 <= q, q < LIMIT, 0 <= bit, bit < 10],
          (q < LIMIT//10) == (10*q + bit < LIMIT), "Parser precheck before multiplication.")

    for unit in (10**12, 10**10, 10**8):
        prove("Data.FixedPoint", f"quantum_closure_{unit}",
              [-LIMIT < q*unit, -LIMIT < r*unit, q*unit < LIMIT, r*unit < LIMIT],
              z3.And((q*unit+r*unit) % unit == 0, (q*unit-r*unit) % unit == 0),
              "Adding or subtracting signed multiples preserves granularity. Separate overflow guard.")

    size, off, n, i, width = z3.Ints("size off n i width")
    prove("Data.ByteString", "slice_index", [0 <= off, 0 <= n, off+n <= size, size <= MAX,
                                            0 <= i, i < n],
          z3.And(off+i >= 0, off+i < size, off+i <= MAX), "Index into a borrowed slice.")
    prove("Data.Binary", "exact_frame_size", [0 <= n, n <= 0xffffffff, 0 <= size, size <= MAX],
          z3.And(n+10 <= MAX, (size-10 == n) == (size == n+10)),
          "Ten bytes of header and exactly one unsigned 32-bit payload.")
    hi, lo = z3.BitVecs("uuid_hi uuid_lo", 64)
    wire = [z3.Extract(k+7, k, w) for w in (hi, lo) for k in range(56, -1, -8)]
    ledger.prove_valid("Data.UUID", "infra_model_uuid_network_order",
                       z3.And(z3.Concat(*wire[:8]) == hi, z3.Concat(*wire[8:]) == lo),
                       detail="Model of two consecutive BE64 fields. No UUID version normalization.")

    gen, key = z3.Ints("generation key")
    prove("Data.Slab", "reuse_or_retire", [0 <= key, key <= gen, gen <= MAX],
          z3.Or(gen == MAX, z3.And(gen+1 <= MAX, gen+1 != key)),
          "A freed occupied slot is either permanently retired or gets a fresh generation.")
    start, steps, prev = z3.Ints("start steps prev")
    def slot(k):
        return z3.If(start+k >= n, start+k-n, start+k)
    prove("Data.HashMap.Fixed", "bounded_linear_probe",
          [0 < n, 0 <= start, start < n, 0 <= prev, prev <= steps, steps < n],
          z3.And(0 <= slot(steps), slot(steps) < n, (slot(prev) == slot(steps)) == (prev == steps),
                 slot(n) == start), "Distinct slots until wrap. Tombstones do not terminate lookup.")
    bp = z3.Int("basis_points")
    # Split off complete groups before multiplying. Check both products
    # independently so even the top percentile is defined at maxBound.
    rank = (n/10000)*bp + ((n%10000)*bp+9999)/10000
    prove("System.Telemetry", "nearest_rank", [1 <= n, n <= MAX, 1 <= bp, bp <= 10000],
          z3.And(rank >= 1, rank <= n, (n%10000)*bp+9999 <= MAX,
                 (rank-1)*10000 < n*bp, n*bp <= rank*10000),
          "Nearest rank rounded up, no signed overflow.")
    words = z3.Array("counter", z3.IntSort(), z3.IntSort())
    after = z3.Store(words, i, words[i]+1)
    prove("Control.Concurrent.Atomic", "fetch_add_at", [i != off, words[i] < MAX],
          z3.And(after[off] == words[off], after[i] == words[i]+1, after[i] <= MAX),
          "Single linearization point, disjoint slots unaffected. Assumes runtime atomic semantics.")
    ns = z3.Int("unix_100ns")
    prove("System.Time", "epoch_units", [0 <= ns, ns <= MAX//100],
          z3.And(ns*100 <= MAX, (ns*100)/1000000 == ns/10000),
          "Post-1970 Windows ticks within the signed nanosecond time horizon.")
    rev, expected, proposed = z3.Ints("revision expected proposed")
    publish = z3.And(expected >= 0, proposed > expected, proposed < n, rev == expected)
    final = z3.If(publish, proposed, rev)
    prove("System.Config", "immutable_revision", [0 <= rev, rev < n],
          z3.And(rev <= final, final < n, z3.Implies(expected != rev, final == rev)),
          "CAS on the index of validated immutable snapshots. One linearization point.")

    prove("System.SharedMemory", "mapped_slot", [1 <= n, n <= CAP, 1 <= width, width <= CAP,
                                                0 <= i, i <= n],
          z3.And(192 + (n+1)*width <= MAX, 192+i*width >= 192,
                 192+i*width+width <= 192+(n+1)*width),
          "ABI v1 header and one spare slot. Both cursors checked against the private capacity.")
    w, rd = z3.Ints("write_cursor read_cursor")
    def used(a, b):
        return z3.If(a >= b, a-b, n+1+a-b)
    inc = lambda v: z3.If(v == n, 0, v+1)
    filled = used(w, rd)
    prove("Control.Concurrent.SPSC", "one_spare_slot", [0 <= w, w <= n, 0 <= rd, rd <= n, n > 0],
          z3.And((inc(w) == rd) == (filled == n), (rd == w) == (filled == 0),
                 z3.Implies(filled < n, used(inc(w), rd) == filled+1),
                 z3.Implies(filled > 0, used(w, inc(rd)) == filled-1)),
          "Serialized cursor steps assuming acquire/release visibility and a single writer per endpoint.")
    queued, ready = z3.Ints("queued ready")
    transitions = [(queued+1, ready, queued < n), (queued, ready+1, ready < queued),
                   (queued-1, ready-1, ready > 0)]
    prove("Control.Concurrent.Worker", "bounded_jobs", [n > 0, ready >= 0, ready <= queued, queued <= n],
          z3.And(*[z3.Implies(guard, z3.And(0 <= y, y <= x, x <= n)) for x,y,guard in transitions]),
          "Submit, finish, collect under the same mutex. A pending result owns its slot.")
    prove("Control.Concurrent.Worker", "scratch_size", [0 < n, n <= 2**20, 0 < width, width <= CAP-8],
          z3.And((n+1)*width <= MAX, 8+width <= CAP), "Job buffer plus one scratch slot and status word.")

    remaining = size-off
    valid = z3.Bool("complete_valid_header")
    short = z3.Or(remaining < 24, z3.And(valid, remaining-24 < n))
    advance = z3.And(valid, remaining >= 24, n <= remaining-24)
    prove("System.DurableLog", "durable_prefix",
          [0 <= off, off < size, size <= MAX, 1 <= n, n <= CAP],
          z3.And(z3.Implies(advance, z3.And(off+24+n <= size, off+24+n > off, z3.Not(short))),
                 z3.Implies(z3.And(remaining >= 24, z3.Not(valid)), z3.Not(short))),
          "Validated header includes CRC and next sequence. Only an incomplete tail admits repair.")
    written, synced, fenced = z3.Bools("written synced fenced")
    ack = z3.And(z3.Not(fenced), written, synced)
    count = z3.If(ack, n+1, n)
    prove("System.DurableLog", "commit_after_sync", [0 <= n, n <= MAX//25],
          z3.And(count <= MAX, z3.Implies(z3.Or(fenced, z3.Not(synced), z3.Not(written)), count == n)),
          "Publish sequence only after successful write and fdatasync. A lost response is ambiguous.")
    owner, client, ttl = z3.Ints("owner client ttl")
    renew = z3.If(owner == client, n, ttl)
    unlink = z3.If(owner == client, 0, owner)
    prove("Database.Redis", "lease_ownership", [owner != 0, client != 0, ttl > 0, n > 0],
          z3.And((unlink == 0) == (client == owner),
                 z3.Implies(owner != client, renew == ttl), renew > 0),
          "Atomic GET/compare then DEL or PEXPIRE. Distinct fresh tokens, live key, no time elapse.")
    prove("Database.PostgreSQL", "row_column_bounds", [n > 0, width > 0, n < 2**31, width < 2**31,
                                                        0 <= i, i < n, 0 <= off, off < width],
          z3.And(i*width+off >= 0, i*width+off < n*width, n*width <= MAX),
          "Text result coordinates after libpq row and field bounds, excluding client internals.")
    prove("Database.Redis", "argv_byte_lengths", [0 <= i, i < n, n <= 65535],
          z3.And(8*i+8 <= 8*n, 8*(n+i) >= 8*n, 8*(n+i)+8 <= 16*n, 16*n <= MAX),
          "Pointer and size_t arrays are disjoint. Each argument has a full 64-bit length.")
    prove("Database.Redis", "framed_reply_bounds",
          [0 <= off, 9 <= size-off, size <= CAP, n >= 0, n <= size-off-9],
          z3.And(off+9+n > off, off+9+n <= size, off+9+n <= MAX),
          "One type byte, a 64-bit word and exactly the validated number of bulk bytes.")
    victim, advances = z3.Ints("cache_victim cache_misses")
    prove("Database.SQLite", "cache_eviction", [0 <= victim, victim < 8, 0 < advances, advances <= 8],
          z3.And((victim+1) % 8 < 8, (victim+1) % 8 >= 0,
                 (((victim+advances) % 8) == victim) == (advances == 8)),
          "Round-robin admission visits each of the eight slots once before reuse.")
    prove("Database.SQLite", "typed_parameters", [0 <= i, i < n, n <= 65535],
          z3.And(24*i >= 0, 24*i+16+8 <= 24*n, 24*n <= MAX),
          "Three 64-bit words per parameter. Tag, pointer or integer, byte length.")
    prove("Database.SQLite", "one_based_binding", [n <= 65535, 0 <= i, i < n],
          z3.And(1 <= i+1, i+1 <= n, i+1 <= 2**31-1), "Arity checked before binding a text, integer, blob or NULL parameter.")
    prove("Foreign.Native", "argv_terminator", [0 <= n, n <= 65535, 0 <= i, i <= n],
          z3.And(8*i+8 <= 8*(n+1), 8*(n+1) <= MAX), "64-bit pointer slots including null sentinel.")


def run_all(ledger, auditor):
    for name, expected in adapters.DIGEST.items():
        require(hashlib.sha256((adapters.ROOT / name).read_bytes()).hexdigest() == expected,
                "unreviewed native adapter " + name)
    compiled(ledger, auditor)
    models(ledger)
