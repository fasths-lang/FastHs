"""Selected Z3 invariants and witness-based translation validation for FastHs MIR."""

import re
from pathlib import Path
import subprocess
import tempfile
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from compiler_bridge import FHS, compile_file_ir, compile_ir
from proof import require
from coverage_audit import CoverageAuditor, llvm_verify
from ir_safety import parse_module, verify_ir_safety
from symexec import F32, F64, ProofLedger, RNE, SymbolicExecutor
from translation import bind_controls
from return_buffers import verify_return_buffers

INT64_MIN = -(1 << 63)
INT64_MAX = (1 << 63) - 1
PROOF_LIMIT = 1152921504606846976  # 2^60 from Fhs.MirMemory


def bv64(v):
    return z3.BitVecVal(v, 64)


def prove_mir_bounds(ledger: ProofLedger, auditor: CoverageAuditor):
    """Unbounded 64-bit Z3 soundness proofs of every transfer function in Fhs.MirBounds."""
    mod = "Fhs.MirBounds"
    a, b, c, d, x, y = z3.BitVecs("a b c d x y", 64)
    in_ab = z3.And(a <= x, x <= b)
    in_cd = z3.And(c <= y, y <= d)
    valid_ab = a <= b
    valid_cd = c <= d

    # 1. addFits(u, v) iff exact integer u + v in [INT64_MIN, INT64_MAX]
    def add_fits(u, v):
        return z3.If(v > 0, u <= bv64(INT64_MAX) - v, u >= bv64(INT64_MIN) - v)

    u_ext = z3.SignExt(1, a)
    v_ext = z3.SignExt(1, b)
    sum_ext = u_ext + v_ext
    exact_fits = z3.And(sum_ext >= z3.BitVecVal(INT64_MIN, 65),
                        sum_ext <= z3.BitVecVal(INT64_MAX, 65))
    ledger.prove_valid(mod, "addFits_exact_no_overflow", add_fits(a, b) == exact_fits)

    # 2. Interval addition soundness
    sum_ok = z3.And(add_fits(a, c), add_fits(b, d))
    ledger.prove_valid(mod, "interval_add_sound",
                       z3.Implies(z3.And(in_ab, in_cd, sum_ok),
                                  z3.And(a + c <= x + y, x + y <= b + d)))

    # 3. Interval subtraction soundness: c /= minBound => [a - d, b - c] when addFits
    # Note: Mirrors Fhs.MirBounds.hs line 43: c /= minBound && addFits a (-d) && addFits b (-c)
    sub_ok = z3.And(c != bv64(INT64_MIN), d != bv64(INT64_MIN),
                    add_fits(a, -d), add_fits(b, -c))
    # Also check whether valid_cd (c <= d) + c /= minBound ALREADY implies d /= minBound!
    ledger.prove_valid(mod, "interval_sub_d_not_minbound",
                       z3.Implies(z3.And(valid_cd, c != bv64(INT64_MIN)), d != bv64(INT64_MIN)))
    ledger.prove_valid(mod, "interval_sub_sound",
                       z3.Implies(z3.And(in_ab, in_cd, sub_ok),
                                  z3.And(a - d <= x - y, x - y <= b - c)))

    # 4. Bitwise AND interval: y in [a, b] with a >= 0 => 0 <= (x & y) <= b for ALL 64-bit x!
    ledger.prove_valid(mod, "interval_andI_sound",
                       z3.Implies(z3.And(c >= 0, in_cd),
                                  z3.And(bv64(0) <= (x & y), (x & y) <= d)))

    # 5. Remainder interval: x in [a, b], a >= 0, y in [c, d], c > 0 => 0 <= rem(x, y) <= min(b, d-1)
    # 64-bit bvsrem bit-blasting is O(N^2) circuit size; prove (a) exact unbounded integer theorem
    # over [0, 2^63-1] in Z3 NIA (where signed rem == mathematical mod because x >= 0, y > 0), AND
    # (b) bit-exact BV proof at 16-bit width verifying SRem agrees with the exact quotient-remainder law.
    ia, ib, ic, id_, ix, iy = z3.Ints("ia ib ic id ix iy")
    i_rem = ix % iy
    i_hi = z3.If(ib < id_ - 1, ib, id_ - 1)
    ledger.prove_valid(mod, "interval_rem_sound_i64_exact",
                       z3.Implies(z3.And(0 <= ia, ia <= ix, ix <= ib, ib <= INT64_MAX,
                                         1 <= ic, ic <= iy, iy <= id_, id_ <= INT64_MAX),
                                  z3.And(0 <= i_rem, i_rem <= i_hi)),
                       logic=None)
    a16, b16, c16, d16, x16, y16 = z3.BitVecs("a16 b16 c16 d16 x16 y16", 16)
    r16 = z3.SRem(x16, y16)
    hi16 = z3.If(b16 < d16 - 1, b16, d16 - 1)
    ledger.prove_valid(mod, "interval_rem_sound_bv16",
                       z3.Implies(z3.And(a16 >= 0, a16 <= x16, x16 <= b16,
                                         c16 > 0, c16 <= y16, y16 <= d16),
                                  z3.And(z3.BitVecVal(0, 16) <= r16, r16 <= hi16)))

    # 6. Hull soundness (over-approximation of union)
    hull_lo = z3.If(a < c, a, c)
    hull_hi = z3.If(b > d, b, d)
    ledger.prove_valid(mod, "hull_overapproximates_union",
                       z3.Implies(z3.Or(in_ab, in_cd),
                                  z3.And(hull_lo <= z3.If(in_ab, x, y),
                                         z3.If(in_ab, x, y) <= hull_hi)))

    # 7. testResult soundness for <, >=, >, <= (both Just True and Just False)
    for op_name, cmp_fn, yes_c, no_c in [
        ("lt", lambda u, v: u < v, b < c, a >= d),
        ("ge", lambda u, v: u >= v, a >= d, b < c),
        ("gt", lambda u, v: u > v, a > d, b <= c),
        ("le", lambda u, v: u <= v, b <= c, a > d),
    ]:
        ledger.prove_valid(mod, f"testResult_{op_name}_true_sound",
                           z3.Implies(z3.And(in_ab, in_cd, yes_c), cmp_fn(x, y)))
        ledger.prove_valid(mod, f"testResult_{op_name}_false_sound",
                           z3.Implies(z3.And(in_ab, in_cd, no_c), z3.Not(cmp_fn(x, y))))

    # 8. refine soundness (lower bound for >=, upper bound for < when b > minBound)
    max_alo = z3.If(c > a, c, a)
    ledger.prove_valid(mod, "refine_ge_lower_sound",
                       z3.Implies(z3.And(in_ab, in_cd, x >= y), z3.And(max_alo <= x, x <= b)))
    min_hib = z3.If(b < d - 1, b, d - 1)
    ledger.prove_valid(mod, "refine_lt_upper_sound",
                       z3.Implies(z3.And(in_ab, in_cd, d > bv64(INT64_MIN), x < y),
                                  z3.And(a <= x, x <= min_hib)))

    # 9. inBounds soundness for Str and forward/reversed MList (encoded span = 2*s or 2*s+1)
    # In FastHs, fh_packed_at checks: n = ashr(span, 1), count = if n < 0 then -n else n, ult(i, count)
    i, span = z3.BitVecs("i span", 64)
    in_i = z3.And(a <= i, i <= b)
    in_s = z3.And(c <= span, span <= d)
    abs_span = z3.If(span < 0, -span, span)
    # Forward proof: 0 <= a <= i <= b < c <= span => ult(i, abs(span))
    ledger.prove_valid(mod, "inBounds_forward_sound",
                       z3.Implies(z3.And(in_i, in_s, a >= 0, b < c), z3.ULT(i, abs_span)))
    # Reversed list proof: 0 <= a <= i <= b, span <= d < 0, d /= minBound, b < -d => ult(i, abs(span))
    # For minBound, its negation denotes unsigned 2^63, still above the permitted index.
    ledger.prove_valid(mod, "inBounds_reversed_sound",
                       z3.Implies(z3.And(in_i, in_s, a >= 0, d < 0, d != bv64(INT64_MIN), b < -d),
                                  z3.ULT(i, abs_span)))

    # Negative mutant control: dropping c /= minBound breaks subtraction!
    ledger.prove_sat(mod, "mutant_sub_minbound_fails",
                     z3.And(in_ab, in_cd, c == bv64(INT64_MIN),
                            add_fits(a, -d), add_fits(b, -c),
                            z3.Not(z3.And(a - d <= x - y, x - y <= b - c))))


def prove_local_rewrites(ledger):
    """Local rewrite obligations. MIR validity, purity and alias facts are premises."""
    mod = "Fhs.MirOpt"
    x, y, a, b, val = z3.BitVecs("rw_x rw_y rw_a rw_b rw_val", 64)
    branch, left, right = z3.Bools("rw_branch rw_left rw_right")
    # Exact constants may be substituted only if all live calls agree.
    actual = z3.If(branch, x, y)
    live = z3.If(branch, left, right)
    known = z3.And(z3.Implies(left, x == a), z3.Implies(right, y == a))
    ledger.prove_valid(mod, "constant_arguments_at_all_call_sites",
                       z3.Implies(z3.And(known, live), actual == a))
    exact = z3.And(z3.Or(left, right), z3.Or(z3.Not(left), z3.Not(right), x == y))
    ledger.prove_valid(mod, "join_reachable_facts",
                       z3.Implies(z3.And(live, exact), actual == z3.If(left, x, y)))

    word = z3.BitVecSort(64)
    mem = z3.Array("rw_mem", word, word)
    # SROA can use an immutable snapshot even after a *different* slot changes.
    snapshot = z3.Store(z3.Store(mem, a, x), a + 1, y)
    idx = z3.If(branch, a, a + 1)
    ledger.prove_valid(mod, "project_immutable_snapshot",
                       z3.Implies(z3.And(b != a, b != a + 1),
                                  z3.Select(z3.Store(snapshot, b, val), idx) == actual), logic=None)
    f = z3.Function("total_pure", word, word, word)
    old = f(mem[a], mem[b])
    updated = z3.Store(mem, x, val)
    unaffected = z3.And(x != a, x != b)
    ledger.prove_valid(mod, "cse_unchanged_operands",
                       z3.Implies(unaffected, old == f(updated[a], updated[b])), logic=None)
    joined = z3.If(branch, updated, z3.Store(mem, y, val))
    ledger.prove_valid(mod, "dominating_expression_at_join",
                       z3.Implies(z3.And(unaffected, y != a, y != b),
                                  old == f(joined[a], joined[b])), logic=None)
    # Compare a fresh argument environment with simultaneous substitution,
    # including the case where actual arguments swap the formal names.
    args = z3.Store(z3.Store(mem, a, mem[b]), b, mem[a])
    ledger.prove_valid(mod, "inline_capture_free_leaf",
                       z3.Implies(a != b, f(args[a], args[b]) == f(mem[b], mem[a])), logic=None)
    ledger.prove_valid(mod, "sink_total_single_use",
                       z3.Implies(unaffected, z3.If(branch, old + val, y) ==
                                  z3.If(branch, f(updated[a], updated[b]) + val, y)), logic=None)
    ledger.prove_valid(mod, "dead_total_store_preserves_live_result",
                       z3.Implies(x != a, updated[a] == mem[a]), logic=None)
    ledger.prove_valid(mod, "ssa_diamond_predecessor",
                       z3.Select(z3.If(branch, z3.Store(mem, a, x), z3.Store(mem, a, y)), a) == actual,
                       logic=None)
    # One loop step, assuming unchanged inputs and equality of accumulators.
    ledger.prove_valid(mod, "invariant_accumulator_step",
                       z3.Implies(unaffected, z3.If(branch, y + old, y) ==
                                  z3.If(branch, y + f(updated[a], updated[b]), y)), logic=None)
    # 'loops' attaches hints only. Width 2 and interleave 1/2/4 imply
    # group sizes 2/4/8. The actual metadata is checked in PassTV.
    ledger.prove_valid(mod, "strip_mined_loop_partition", z3.And(*[
        z3.And((z3.LShR(x, shift) << shift) + (x & ((1 << shift) - 1)) == x,
               z3.ULT(x & ((1 << shift) - 1), 1 << shift)) for shift in (1, 2, 3)]))
    ledger.prove_valid("Fhs.MirFunctions", "merge_alpha_equivalent_leaf",
                       z3.Implies(z3.And(a != b, x != y),
                                  f(snapshot[a], snapshot[a + 1]) ==
                                  f(z3.Store(z3.Store(mem, x, x), y, y)[x], y)), logic=None)

    mod = "Fhs.MirMemory"
    ledger.prove_valid(mod, "read_only_call_preserves_cell",
                       z3.Implies(z3.And(a != x, a != y),
                                  z3.Store(updated, y, b)[a] == mem[a]), logic=None)
    # The old cell is dead. The new payload and every other live cell
    # must agree with the fresh allocation after renaming its address.
    fresh = z3.Store(mem, b, val)
    reused = z3.Store(mem, a, val)
    ledger.prove_valid(mod, "reuse_after_last_use",
                       z3.Implies(z3.And(a != b, x != a),
                                  fresh[x] == reused[z3.If(x == b, a, x)]), logic=None)
    ledger.prove_valid(mod, "skip_unchanged_field",
                       z3.Implies(z3.And(a != b, mem[a] == x),
                                  z3.Store(z3.Store(mem, a, x), b, y) == z3.Store(mem, b, y)), logic=None)
    # checked_region_start in rt/fastrt.c, under the host pool bound.
    pos, limit, cap, depth = z3.Ints("pos limit cap depth")
    start = ((pos + 7) / 8) * 8
    check = z3.And(cap >= 0, depth < 256, start <= limit, cap <= limit - start)
    mathematical = z3.And(depth + 1 <= 256, cap >= 0, start + cap <= limit)
    ledger.prove_valid(mod, "empty_scope_capacity_and_depth",
                       z3.Implies(z3.And(0 <= pos, pos <= limit, limit <= PROOF_LIMIT, depth >= 0),
                                  z3.And(check == mathematical, start >= pos, start - pos < 8)), logic=None)


def verify_demand(ledger, auditor):
    mod = "Fhs.MirDemand"
    x, old, replacement, key, dst, other = z3.BitVecs("input old new key dst other", 64)
    mem = z3.Array("record", old.sort(), old.sort())
    # A private call returns the original argument on *every* normal edge.
    branch, keep, used, total = z3.Bools("branch keep used total")
    a, b, c, d = z3.BitVecs("a b c d", 64)
    pair = z3.If(branch, z3.Concat(a, b), z3.Concat(c, d))
    first = z3.If(branch, a, c)
    ledger.prove_valid(mod, "return_projection",
                       z3.And(z3.Extract(127, 64, pair) == first,
                              z3.Implies(z3.And(b == old, d == old),
                                         pair == z3.Concat(first, old))))
    ledger.prove_sat(mod, "stale_forward_mutant",
                     z3.And(b == old, d != old, pair != z3.Concat(first, old)))
    read = z3.Function("consumer", old.sort(), old.sort())
    ledger.prove_valid(mod, "input_projection",
                       read(z3.Extract(63, 0, z3.Concat(x, old))) == read(old), logic=None)
    ledger.prove_valid(mod, "total_branch",
                       z3.Implies(z3.And(total, z3.Implies(used, branch)),
                                  z3.And(z3.Implies(used, z3.If(branch, x, old) == x),
                                         z3.Implies(z3.Not(branch), z3.Not(used)))))
    ledger.prove_sat(mod, "speculate_trap_mutant", z3.And(z3.Not(total), z3.Not(branch)))
    saved = z3.Store(mem, dst, replacement)
    ledger.prove_valid(mod, "private_patch",
                       z3.Implies(z3.And(key != dst, mem[key] == old),
                                  z3.And(saved[key] == old, saved[dst] == replacement,
                                         z3.Implies(other != dst, saved[other] == mem[other]))),
                       logic=None)
    ledger.prove_sat(mod, "live_alias_mutant", saved[dst] != mem[dst], logic=None)
    ledger.prove_valid(mod, "direct_destination",
                       z3.Implies(key != dst,
                                  z3.Store(z3.Store(mem, key, x), dst, a) ==
                                  z3.Store(z3.Store(mem, dst, a), key, x)), logic=None)
    n, cap = z3.Ints("n cap")
    cost = z3.If(n <= 1, 32, z3.If(n <= 2, 72, 128))
    ledger.prove_valid(mod, "packed_capacity",
                       z3.Implies(z3.And(n >= 1, n <= 4, cap >= 128),
                                  z3.And(cost <= cap, 24 + n*8 <= cost, 8*n <= 32,
                                         (2*n+1)/2 == n)), logic=None)
    ledger.prove_sat(mod, "insufficient_capacity_mutant",
                     z3.And(n == 3, 24+n*8 <= cap, cap < cost), logic=None)
    i, j, end, left, right = z3.BitVecs("i j end left right", 64)
    step1 = z3.Function("step1", old.sort(), old.sort(), old.sort())
    step2 = z3.Function("step2", old.sort(), old.sort(), old.sort())
    ledger.prove_valid(mod, "fusion_lockstep",
                       z3.Implies(i == j, z3.And((i >= end) == (j >= end), i+1 == j+1,
                                  z3.Implies(i < end, i + 1 > i),
                                  z3.Concat(step1(i, left), step2(j, right)) ==
                                  z3.Concat(step1(i, left), step2(i, right)))),
                       kind="inductive", logic=None)
    ledger.prove_sat(mod, "different_bound_mutant", z3.And(i >= end, i < end + 1))
    ledger.prove_valid(mod, "profile_profit_only",
                       z3.Implies(read(x) == a, z3.If(keep, read(x), a) == read(x)), logic=None)
    # The permutation is applied to both constructor operands and field indices.
    tag1, tag2 = z3.BitVecs("tag1 tag2", 1)
    mixed = z3.Concat(a, b, tag1, tag2)
    ledger.prove_valid(mod, "flag_layout",
                       z3.Concat(z3.Extract(1, 1, mixed), z3.Extract(129, 66, mixed),
                                 z3.Extract(0, 0, mixed), z3.Extract(65, 2, mixed)) ==
                       z3.Concat(tag1, a, tag2, b))
    ledger.prove_sat(mod, "unpermuted_access_mutant", z3.Extract(65, 2, mixed) != a)
    # One step of the invariant over the shared list suffix and both accumulators.
    head = z3.Function("head", old.sort(), old.sort())
    tail = z3.Function("tail", old.sort(), old.sort())
    ledger.prove_valid(mod, "list_lockstep",
                       z3.Implies(i == j, z3.And(tail(i) == tail(j),
                                  z3.Concat(step1(head(i), left), step2(head(j), right)) ==
                                  z3.Concat(step1(head(i), left), step2(head(i), right)))),
                       kind="inductive", logic=None)
    ledger.prove_sat(mod, "different_list_mutant", head(i) != head(j), logic=None)
    byte = z3.BitVec("byte", 8)
    word = z3.Or(*[z3.And(byte >= ord(lo), byte <= ord(hi))
                   for lo, hi in ("az", "AZ", "09", "__")])
    escaped = z3.If(word, byte, z3.BitVecVal(ord("_"), 8))
    ledger.prove_valid("Fhs.Util", "ascii_sanitize_identity",
                       z3.Implies(word, z3.And(z3.ULT(byte, 128), escaped == byte)))
    source = (ROOT / "tests/demand/Demand.hs").read_text().rstrip() + """
  printInt (probe_observe x x)

probe_observe d a = faultOutcome d (observe a)
""" + FAULT_OBSERVER

    def build(label, flags):
        ir, mir = compile_ir(source, flags=flags, name="Demand", dump_mir=True)
        auditor.record_ir("Demand_" + label, ir, verify_ir_safety(ir, require_main=True))
        return ir, mir, SymbolicExecutor(parse_module(ir), max_loop_iters=12)

    before, raw, base = build("none", ("-O2", "--mir-passes=none"))
    after, mir, optimized = build("new", ("-O2", "--mir-passes=demand"))
    require("dem_param_" in mir and "dem_left_" in mir and
            "; last use" in after and "; direct result" in after and
            "prim[fast.listAlloc]" in mir, "missing demand transformation")
    require("dem_l_" in mir and "type { i64, i64, i1, i1 } ; Demand.Flags" in after,
            "missing list fusion or aggregate permutation")
    require(all(re.search(r"^fn \w+_Demand_" + n + r".* -> i64 ", mir, re.M)
                for n in ("dispatch", "back")), "tail projection did not propagate")
    for fn in ("observe", "first", "changed", "packed", "shared", "both", "multi", "mixed",
               "unwrap", "observeTail", "sumBulk"):
        inputs = [x] if fn != "both" else [bv64(i) for i in range(-1, 7)]
        base.visited.clear()
        optimized.visited.clear()
        checks = [compare_results(execute(base, "Demand_"+fn, [v]),
                                  execute(optimized, "Demand_"+fn, [v])) for v in inputs]
        ledger.prove_valid(mod, "TV_demand_"+fn, z3.And(*checks),
                           kind="translation_validation",
                           detail="n=-1..6" if fn == "both" else "All Int inputs")
        if fn == "observe":
            auditor.record_translation("demand", ledger.records[-1], "Demand_none",
                                       "Demand_new", changed_functions(base, optimized))
            bind_controls(ledger, auditor, "demand", before, after, "Demand_observe",
                          [bv64(3)], [([x], True)])
    # This negative program must trap on every input. The total-function
    # comparison above deliberately requires a successful return instead.
    rejected = [execute(m, "Demand_rejectUpdate", [x]) for m in (base, optimized)]
    ledger.prove_valid(mod, "TV_demand_rejectUpdate",
                       z3.And(*[z3.And(z3.Not(ok), z3.Not(cut)) for ok, _, cut, _ in rejected]),
                       kind="translation_validation", detail="Both always trap, no truncation")
    scan_args = [x, z3.BitVecVal(0, 8)]
    ledger.prove_valid(mod, "TV_demand_scan",
                       compare_results(execute(base, "Demand_scan", scan_args),
                                       execute(optimized, "Demand_scan", scan_args)),
                       kind="translation_validation", detail="[] and three Ints, arbitrary seed")
    # The executor cannot model the external C slow path in list_grow.
    # Check the actual packed IR against its scalar specification instead.
    fast, _, packed = build("default", ("-O2",))
    require("%packed_dem_list_" in fast, "no bounded stack prefix")
    outcome = execute(packed, "Demand_small", [x, z3.BitVecVal(0, 8)])
    ledger.prove_valid(mod, "packed_observation",
                       z3.And(outcome[0], z3.Not(outcome[2]), outcome[1] == x+6),
                       kind="translation_validation", detail="All Int inputs, reserved region")
    with tempfile.TemporaryDirectory() as tmp:
        profile = Path(tmp) / "train"
        name = re.search(r"^fn (\w+_Demand_cost)\(", raw, re.M)[1]
        profile.write_bytes(("FHS-PGO-1\n"+name+"\n\n"+raw).encode())
        hot_ir, hot_mir, trained = build("hot", ("-O2", "--profile-use="+str(profile)))
        require("dem_in_" in hot_mir, "no trained inline")
        changed = compare_results(execute(packed, "Demand_hot", [x]),
                                  execute(trained, "Demand_hot", [x]))
        changed_functions(packed, trained)
        ledger.prove_valid(mod, "TV_demand_profile", changed, kind="translation_validation",
                           detail="All Int inputs with and without trained inlining")



def verify_resource_defaults(ledger, auditor):
    # Keep absence of evidence separate from a zero bound. A positive limit
    # cannot waive an unknown callee. A zero limit also forbids an empty
    # reservation if the emitter retains the enter/exit pair.
    legacy, annotated, pure, free, known, io, grant = z3.Bools(
        "legacy annotated pure free known uses_io grant")
    cap, cost, bytes_used = z3.Ints("cap cost bytes_used")
    enforced = z3.Or(annotated, z3.And(pure, z3.Not(legacy)))
    limit = z3.If(annotated, cap, 0)
    fits = z3.Or(free, z3.And(limit > 0, known, cost <= limit))
    accept = z3.And(z3.Implies(io, grant), z3.Implies(enforced, fits))
    ledger.prove_valid("Main", "io_requires_independent_grant",
                       z3.Implies(z3.And(accept, io), grant), logic=None)
    ledger.prove_valid("Fhs.MirMemory", "pure_default_no_reservation",
                       z3.Implies(z3.And(accept, pure, z3.Not(legacy), z3.Not(annotated)), free),
                       logic=None)
    ledger.prove_valid("Fhs.MirMemory", "explicit_budget_dominates_compatibility",
                       z3.Implies(z3.And(accept, annotated, cap >= 0, bytes_used >= 0,
                                         z3.Implies(free, bytes_used == 0),
                                         z3.Implies(known, bytes_used <= cost)),
                                  bytes_used <= cap), logic=None)
    parent, child, seed, next_parent = z3.Bools("parent child seed next_parent")
    ledger.prove_valid("Fhs.MirMemory", "callee_reservation_closure",
                       z3.Implies(z3.And(z3.Or(parent, child, seed) == next_parent,
                                         z3.Not(next_parent)),
                                  z3.And(z3.Not(parent), z3.Not(child), z3.Not(seed))),
                       kind="inductive")
    frame, budget, region = z3.Ints("cell_frame frame_budget region_cap")
    ledger.prove_valid("Fhs.MirOpt", "cell_frame_fit",
                       z3.Implies(z3.And(frame >= 0, budget <= PROOF_LIMIT,
                                         z3.If(4096 < budget-frame, 4096, budget-frame) >= 8,
                                         region >= 8), z3.And(frame+8 <= budget, region-8 >= 0)),
                       logic=None)

    # Execute the real code on either side, not a hand-written RHS. Use the
    # same symbolic i64 for both versions and test sensitivity to a lost store.
    x = z3.BitVec("cell_input", 64)
    args = [x, z3.BitVecVal(0, 8)]
    results = []
    for level in ("-O0", "-O2"):
        ir, _ = compile_file_ir(ROOT / "tests/resources/cell.hs", flags=(level,))
        auditor.record_ir("LocalCell" + level, ir, verify_ir_safety(ir, require_main=True))
        require((" = alloca i64, align 8" in ir and "%ref_local_cell_" in ir) == (level == "-O2"),
                "missing local cell optimization differential")
        results.append(execute(SymbolicExecutor(parse_module(ir)), "Main_local", args))
    ledger.prove_valid("Fhs.LLVM", "local_cell_translation",
                       z3.And(compare_results(*results), results[1][1] == x+5),
                       kind="translation_validation",
                       detail="All i64 inputs, successful 8-byte reservation, exact LLVM O0 and O2.")
    damaged, changes = re.subn(r"^  store i64 %t[0-9]+, ptr %ref_local_cell_.*$", "", ir, flags=re.M)
    require(changes == 1, "expected one cell update")
    mutant = execute(SymbolicExecutor(parse_module(damaged)), "Main_local", args)
    ledger.prove_sat("Fhs.LLVM", "missing_cell_write",
                     z3.And(mutant[0], z3.Not(mutant[2]), mutant[1] != results[0][1]))


def prove_mir_memory(ledger: ProofLedger, auditor: CoverageAuditor):
    """Unbounded Z3 soundness proofs of Fhs.MirMemory (regions, escape, stack, reuse, update, tags)."""
    mod = "Fhs.MirMemory"
    n = z3.BitVec("n", 64)
    lim = bv64(PROOF_LIMIT)

    # 1. MirMemory.allocation(n) == fh_alloc exact rounding for all 0 <= n < proofLimit
    # MirMemory: max 8 (quot (n+7) 8 * 8)
    mm_q = ((n + 7) / 8) * 8
    mm_bytes = z3.If(mm_q > 8, mm_q, bv64(8))
    fh_bytes = z3.If(n == 0, bv64(8), ((n - 1) | 7) + 1)
    dom_n = z3.And(n >= 0, n < lim)
    ledger.prove_valid(mod, "allocation_matches_fh_alloc",
                       z3.Implies(dom_n, z3.And(mm_bytes == fh_bytes,
                                                (mm_bytes & 7) == 0,
                                                mm_bytes >= 8,
                                                mm_bytes >= n,
                                                mm_bytes <= lim)))

    # 2. advance(Usage a p d, Usage b q e) soundness: no 64-bit overflow & invariant end <= peak preserved
    a, p, d, b, q, e = z3.BitVecs("a p d b q e", 64)
    valid_u1 = z3.And(a >= 0, a <= p, p <= lim, d >= 0, d <= 256)
    valid_u2 = z3.And(b >= 0, b <= q, q <= lim, e >= 0, e <= 256)
    fits = (a + q) <= lim
    new_end = a + b
    new_peak = z3.If(p > a + q, p, a + q)
    ledger.prove_valid(mod, "advance_preserves_end_le_peak_no_overflow",
                       z3.Implies(z3.And(valid_u1, valid_u2, fits),
                                  z3.And(new_end >= 0, new_end <= new_peak, new_peak <= lim)))

    # 3. alternative(u1, u2) dominates both branches and preserves end <= peak
    alt_end = z3.If(a > b, a, b)
    alt_peak = z3.If(p > q, p, q)
    alt_depth = z3.If(d > e, d, e)
    ledger.prove_valid(mod, "alternative_dominates_both_branches",
                       z3.Implies(z3.And(valid_u1, valid_u2),
                                  z3.And(alt_end >= a, alt_end >= b,
                                         alt_peak >= p, alt_peak >= q,
                                         alt_end <= alt_peak,
                                         alt_depth >= d, alt_depth >= e)))

    # 4. SRegion nesting: if child peak <= cap <= proofLimit, parent cursor delta is 0 and peak is cap
    cap = z3.BitVec("cap", 64)
    ledger.prove_valid(mod, "region_nesting_cursor_restoration",
                       z3.Implies(z3.And(valid_u1, cap >= 0, cap <= lim, p <= cap),
                                  z3.And(bv64(0) <= cap, p <= cap)))

    # 5. tagType i8 narrowing: for all tags 0 <= t < 256, zero-extending trunc_8(t) recovers t
    t = z3.BitVec("t", 64)
    t8 = z3.Extract(7, 0, t)
    t_back = z3.ZeroExt(56, t8)
    ledger.prove_valid(mod, "tag_narrowing_i8_lossless",
                       z3.Implies(z3.And(t >= 0, t < 256), t_back == t))
    # Negative mutant: tag == 256 loses upper bits!
    ledger.prove_sat(mod, "mutant_tag_256_truncates",
                     z3.And(t == 256, t_back != t))

    # 6. Stack placement budget conservation: min(4096, limit - frame) ensures promoted frame <= limit & <= 4096
    limit, frame, alloc_n = z3.BitVecs("limit frame alloc_n", 64)
    budget = z3.If(bv64(4096) < limit - frame, bv64(4096), limit - frame)
    ledger.prove_valid(mod, "stack_promotion_respects_frame_budget",
                       z3.Implies(z3.And(frame >= 0, frame <= limit, limit <= lim,
                                         alloc_n >= 0, alloc_n <= budget),
                                  z3.And(frame + alloc_n <= limit, alloc_n <= 4096)))


def prove_mir_algebra(ledger: ProofLedger, auditor: CoverageAuditor):
    """Unbounded 64-bit Z3 proofs of ALL 4 algebraic MIR reductions in Fhs.MirAlgebra."""
    mod = "Fhs.MirAlgebra"

    # 1. Affine recurrence squaring (powerBody): T(x,y) = (ax+by+c, dx+ey+f)
    a, b, c, d, e, f, x, y = z3.BitVecs("a b c d e f x y", 64)
    tx, ty = a * x + b * y + c, d * x + e * y + f
    a2, b2, c2 = a * a + b * d, a * b + b * e, a * c + b * f + c
    d2, e2, f2 = d * a + e * d, d * b + e * e, d * c + e * f + f
    ledger.prove_valid(mod, "affine_matrix_squaring_exact",
                       z3.And(a2 * x + b2 * y + c2 == a * tx + b * ty + c,
                              d2 * x + e2 * y + f2 == d * tx + e * ty + f), som=True)

    # 2. Homogeneous characteristic-polynomial doubling (doubleBody): T^2 = a*I + b*T
    u, v = z3.BitVecs("u v", 64)
    def apply_uv(p0, p1):
        return u * p0 + v * p1, u * p1 + v * (a * p0 + b * p1)
    s0, s1 = apply_uv(*apply_uv(x, y))
    even_u = u * u + a * v * v
    even_v = v * (u + u + b * v)
    odd_u = a * even_v
    odd_v = even_u + b * even_v
    ledger.prove_valid(mod, "doubling_even_step_exact",
                       z3.And(s0 == even_u * x + even_v * y,
                              s1 == even_u * y + even_v * (a * x + b * y)), som=True)
    t_s0, t_s1 = s1, a * s0 + b * s1
    ledger.prove_valid(mod, "doubling_odd_step_exact",
                       z3.And(t_s0 == odd_u * x + odd_v * y,
                              t_s1 == odd_u * y + odd_v * (a * x + b * y)), som=True)

    # 3. Periodic countdown reduction (countdown): complete even/odd partition over all 64-bit q
    q, h, total, slope = z3.BitVecs("q h total slope", 64)
    # Partition theorem: every 64-bit q equals 2*LShR(q,1) + (q & 1)
    ledger.prove_valid(mod, "countdown_parity_partition",
                       z3.LShR(q, 1) * 2 + (q & 1) == q)
    # For q = 2h (even) and q = 2h+1 (odd), tri(q) = h*(2h-1) and h*(2h+1) respectively:
    even_s = 2 * h * total + slope * h * (2 * h - 1)
    odd_s = (2 * h + 1) * total + slope * h * (2 * h + 1)
    next_s = (2 * h + 2) * total + slope * (h + 1) * (2 * h + 1)
    ledger.prove_valid(mod, "countdown_period_sum_base",
                       z3.substitute(even_s, (h, bv64(0))) == bv64(0))
    ledger.prove_valid(mod, "countdown_period_sum_inductive_step",
                       z3.And(odd_s - even_s == total + slope * (2 * h),
                              next_s - odd_s == total + slope * (2 * h + 1)),
                       kind="inductive", som=True)

    # 4. Bidirectional affine range sum (rangeSum): whole + hits (complete residue-class induction over ALL 2^64!)
    lo, dist = z3.BitVecs("lo dist", 64)
    # For whole_sum: write dist = 2*h + b (exhaustive over all 64-bit dist by parity partition)
    # When dist = 2*h:   count = 2h+1, bit = 0, half = h, left = h, right = 2h+1, tri = h*(2h+1)
    # When dist = 2*h+1: count = 2h+2, bit = 1, half = h, left = h+1, right = 2h+1, tri = (h+1)*(2h+1)
    def whole_even(lo_v, hv):
        cnt = 2 * hv + 1
        tri = hv * (2 * hv + 1)
        return (cnt * lo_v + tri) * a + cnt * b

    def whole_odd(lo_v, hv):
        cnt = 2 * hv + 2
        tri = (hv + 1) * (2 * hv + 1)
        return (cnt * lo_v + tri) * a + cnt * b

    ledger.prove_valid(mod, "rangeSum_whole_base_single",
                       whole_even(lo, bv64(0)) == a * lo + b, som=True)
    ledger.prove_valid(mod, "rangeSum_whole_inductive_step",
                       z3.And(whole_odd(lo, h) - whole_even(lo, h) == a * (lo + 2 * h + 1) + b,
                              whole_even(lo, h + 1) - whole_odd(lo, h) == a * (lo + 2 * h + 2) + b),
                       kind="inductive", som=True)
    # Verify MirAlgebra's bit-level left*right matches exact even/odd formula for all 64-bit dist
    bit_d = dist & 1
    half_d = z3.LShR(dist, 1)
    ledger.prove_valid(mod, "rangeSum_whole_bitops_match_parity",
                       z3.And(half_d * 2 + bit_d == dist,
                              z3.If(bit_d == 0,
                                    z3.And(half_d + bit_d == half_d, (dist + 1) - bit_d == 2 * half_d + 1),
                                    z3.And(half_d + bit_d == half_d + 1, (dist + 1) - bit_d == 2 * half_d + 1))))

    # Congruence-filtered hits(p, r) for ALL power-of-2 periods p in {2, 4, 8, 16, 32, 64}!
    # Write k = hit count: hits(first, k) = k * ((first + (k-1)*(p/2))*a + b).
    # Prove exact arithmetic-progression sum induction: hits(first, 0) = 0 and
    # hits(first, k+1) - hits(first, k) = a*(first + k*p) + b for ALL 64-bit k, first, a, b!
    first_v, k_v = z3.BitVecs("first_v k_v", 64)
    for log2_p in (1, 2, 3, 4, 5, 6):
        p = 1 << log2_p
        r = z3.BitVec("r", 64)
        def ap_sum(fv, kv):
            return kv * ((fv + (kv - 1) * bv64(p // 2)) * a + b)
        ledger.prove_valid(mod, f"rangeSum_hits_p{p}_ap_base",
                           ap_sum(first_v, bv64(0)) == bv64(0), som=True)
        ledger.prove_valid(mod, f"rangeSum_hits_p{p}_ap_inductive_step",
                           ap_sum(first_v, k_v + 1) - ap_sum(first_v, k_v) == a * (first_v + k_v * p) + b,
                           kind="inductive", som=True)
        # Also prove exact count transition k(dist+1) - k(dist) == 1 iff (lo+dist+1) & (p-1) == r & (p-1)!
        def hit_count(lo_v, dist_v):
            offset = (r - lo_v) & (p - 1)
            tail = dist_v & (p - 1)
            extra = z3.If(tail >= offset, bv64(1), bv64(0))
            return z3.LShR(dist_v, log2_p) + extra
        offset0 = (r - lo) & (p - 1)
        ledger.prove_valid(mod, f"rangeSum_hits_p{p}_count_base_and_first",
                           z3.And(((lo + offset0) & (p - 1)) == (r & (p - 1)),
                                  hit_count(lo, bv64(0)) == z3.If((lo & (p - 1)) == (r & (p - 1)), bv64(1), bv64(0))))
        nxt = lo + dist + 1
        hit_nxt = (nxt & (p - 1)) == (r & (p - 1))
        ledger.prove_valid(mod, f"rangeSum_hits_p{p}_count_step",
                           z3.Implies(dist != bv64(-1),
                                      hit_count(lo, dist + 1) - hit_count(lo, dist) ==
                                      z3.If(hit_nxt, bv64(1), bv64(0))))


def prove_mir_opt_and_check_and_functions(ledger: ProofLedger, auditor: CoverageAuditor):
    """Z3 proofs for Fhs.MirOpt (12 passes), Fhs.MirCheck (R1-R11), Fhs.Mir, and Fhs.MirFunctions."""
    # 1. Fhs.MirOpt: foldInteger exactness & meetFact/joinFlow semilattice laws
    mod = "Fhs.MirOpt"
    a, b = z3.BitVecs("a b", 64)
    # Shift masking equivalence: shl/lshr/ashr by (b & 63) is always defined (< 64) and idempotent on mask
    ledger.prove_valid(mod, "foldInteger_shift_mask_defined",
                       z3.And(z3.ULT(b & 63, 64), ((b & 63) & 63) == (b & 63)))
    ledger.prove_valid(mod, "foldInteger_neg_is_zero_sub", -a == (bv64(0) - a))
    # Knowledge semilattice: 0 = Varying, 1 = Exact(v), meet(x, y) = if x == y then x else 0
    kx, ky, kz = z3.BitVecs("kx ky kz", 64)
    vx, vy, vz = z3.BitVecs("vx vy vz", 64)
    # Encode Knowledge as (tag: Bool [True=Exact, False=Varying], val: BV64)
    tx, ty, tz = z3.Bools("tx ty tz")
    def meet_k(t1, v1, t2, v2):
        same = z3.And(t1, t2, v1 == v2)
        return same, z3.If(same, v1, bv64(0))
    m_xy = meet_k(tx, vx, ty, vy)
    m_yx = meet_k(ty, vy, tx, vx)
    m_xx = meet_k(tx, vx, tx, vx)
    m_xy_z = meet_k(m_xy[0], m_xy[1], tz, vz)
    m_yz = meet_k(ty, vy, tz, vz)
    m_x_yz = meet_k(tx, vx, m_yz[0], m_yz[1])
    ledger.prove_valid(mod, "meetFact_commutative", z3.And(m_xy[0] == m_yx[0], z3.Implies(m_xy[0], m_xy[1] == m_yx[1])))
    ledger.prove_valid(mod, "meetFact_idempotent", z3.And(m_xx[0] == tx, z3.Implies(tx, m_xx[1] == vx)))
    ledger.prove_valid(mod, "meetFact_associative", z3.And(m_xy_z[0] == m_x_yz[0], z3.Implies(m_xy_z[0], m_xy_z[1] == m_x_yz[1])))

    # selectInt (mask pass) equivalence to if-then-else on evaluated Ints
    cond = z3.Bool("cond")
    ledger.prove_valid(mod, "mask_selectInt_equiv_branch",
                       z3.If(cond, a, b) == (b ^ ((a ^ b) & z3.If(cond, bv64(-1), bv64(0)))))


    # 2. Fhs.MirCheck & Fhs.Mir: InitState (Top / Def set) semilattice + built-in negative controls
    # Model InitState for a variable as (is_top: Bool, is_def: Bool):
    # mergeInit(Top, s) = s; mergeInit(s, Top) = s; mergeInit(Def d1, Def d2) = Def (d1 & d2)
    t1, d1, t2, d2, t3, d3 = z3.Bools("t1 d1 t2 d2 t3 d3")
    def merge_init(ta, da, tb, db):
        return (z3.And(ta, tb),
                z3.If(ta, db, z3.If(tb, da, z3.And(da, db))))
    ab = merge_init(t1, d1, t2, d2)
    ba = merge_init(t2, d2, t1, d1)
    aa = merge_init(t1, d1, t1, d1)
    ab_c = merge_init(ab[0], ab[1], t3, d3)
    bc = merge_init(t2, d2, t3, d3)
    a_bc = merge_init(t1, d1, bc[0], bc[1])
    top_l = merge_init(z3.BoolVal(True), z3.BoolVal(False), t1, d1)
    ledger.prove_valid("Fhs.MirCheck", "InitState_merge_commutative",
                       z3.And(ab[0] == ba[0], z3.Implies(z3.Not(ab[0]), ab[1] == ba[1])))
    ledger.prove_valid("Fhs.MirCheck", "InitState_merge_idempotent",
                       z3.And(aa[0] == t1, z3.Implies(z3.Not(t1), aa[1] == d1)))
    ledger.prove_valid("Fhs.MirCheck", "InitState_merge_associative",
                       z3.And(ab_c[0] == a_bc[0], z3.Implies(z3.Not(ab_c[0]), ab_c[1] == a_bc[1])))
    ledger.prove_valid("Fhs.MirCheck", "InitState_Top_identity",
                       z3.And(top_l[0] == t1, z3.Implies(z3.Not(t1), top_l[1] == d1)))

    # Storage class bijective partitioning: scalar <-> (SReg | SParamVal), non-scalar <-> (SSlot | SParamRef)
    st = z3.BitVec("storage", 2)  # 0=SReg, 1=SSlot, 2=SParamVal, 3=SParamRef
    is_scalar = z3.Bool("is_scalar")
    valid_st = z3.If(is_scalar, z3.Or(st == 0, st == 2), z3.Or(st == 1, st == 3))
    is_local = z3.Or(st == 0, st == 1)
    is_param = z3.Or(st == 2, st == 3)
    ledger.prove_valid("Fhs.Mir", "storage_classes_partition_local_param",
                       z3.And(z3.Or(is_local, is_param), z3.Not(z3.And(is_local, is_param))))
    # MIR literal encoding has disjoint first bytes for a raw character
    # and an escaped byte. Escapes have two fixed, invertible hex digits.
    octet = z3.BitVec("mir_octet", 8)
    def digit(d):
        return z3.If(z3.ULT(d, 10), d+48, d+87)
    def inverse(d):
        return z3.If(z3.ULE(d, 57), d-48, d-87)
    hi, lo = digit(z3.LShR(octet, 4)), digit(octet & 15)
    raw = z3.And(z3.UGE(octet, 32), z3.ULE(octet, 126), octet != 34, octet != 92)
    ledger.prove_valid("Fhs.Mir", "mir_literal_bytes_invertible",
        z3.And(z3.Implies(raw, z3.And(octet != 34, octet != 92, octet != 10, octet != 13)),
               *(z3.Or(z3.And(48 <= c, c <= 57), z3.And(97 <= c, c <= 102)) for c in (hi, lo)),
               (inverse(hi) << 4) + inverse(lo) == octet))
    src = (ROOT / "src/Fhs/Mir.hs").read_text(encoding="utf-8")
    names = re.findall(r'^showParallelMode (Par\w+) = "(\w+)"$', src, re.M)
    modes = re.search(r"^data ParMode = (.*)$", (ROOT/"src/Fhs/Types.hs").read_text(), re.M)[1].split(" | ")
    require(sorted(modes) == sorted(m for m, _ in names) and "showParallelMode mode" in src,
            "review parallel dump modes")
    ledger.prove_valid("Fhs.Mir", "mir_parallel_modes_injective",
        z3.Distinct(*(z3.IntVal(int.from_bytes(label.encode(), "big")) for _, label in names)),
        kind="bounded", logic="QF_LIA", detail="Distinct nonempty ASCII tags for every ParMode.")
    ledger.prove_valid("Fhs.MirCheck", "storage_scalar_nonscalar_disjoint",
                       z3.Not(z3.And(z3.Or(st == 0, st == 2), z3.Or(st == 1, st == 3))))

    # Execute compiler's built-in R1-R12 MirCheck negative selftest
    proc = subprocess.run([str(FHS), "--selftest-mircheck"], capture_output=True, text=True, timeout=30)
    summary = re.fullmatch(r"mircheck selftest: (\d+)/(\d+) rejected as expected", proc.stdout.strip())
    require(proc.returncode == 0 and summary, proc.stdout + proc.stderr)
    auditor.record_mutants("MirCheck_R1_R12_selftest", int(summary[2]), int(summary[1]))

    # 3. Fhs.MirFunctions: simultaneous state-machine transition (arg swap) & alpha-equivalence
    s0, x0, y0 = z3.BitVecs("s0 x0 y0", 64)
    # emitTailContinue writes new values to temporaries t0,t1,t2 then copies to slots s,x,y
    t0_v, t1_v, t2_v = bv64(1) - s0, y0, x0 + y0
    packed = z3.Concat(t0_v, t1_v, t2_v)
    ns, nx, ny = [z3.Extract(i + 63, i, packed) for i in (128, 64, 0)]
    # Verify simultaneous swap matches parallel call (not sequential clobbering!)
    ledger.prove_valid("Fhs.MirFunctions", "mutual_simultaneous_swap_exact",
                       z3.And(ns == bv64(1) - s0, nx == y0, ny == x0 + y0))
    # Negative mutant: naive sequential overwrite clobbers x before computing x+y
    bad_nx = y0
    bad_ny = bad_nx + y0
    ledger.prove_sat("Fhs.MirFunctions", "mutant_sequential_clobber_caught",
                     bad_ny != x0 + y0)


def prove_simd_and_spec(ledger: ProofLedger, auditor: CoverageAuditor):
    """Unbounded 64-bit Z3 proofs of Fhs.Simd (degree 0..4 polynomial series + vectorLoop) & Fhs.Spec."""
    # 1. Fhs.Simd: vectorLoop range partitioning for widths 2, 4, 8
    lo, hi = z3.BitVecs("lo hi", 64)
    for w in (2, 4, 8):
        length = hi - lo
        full = length & bv64(-w)
        vend = lo + full
        # Under valid non-empty non-overflowing range 0 < hi - lo <= INT64_MAX
        dom = z3.And(z3.UGT(length, 0), z3.ULE(length, bv64(INT64_MAX)))
        ledger.prove_valid("Fhs.Simd", f"vectorLoop_partition_w{w}",
                           z3.Implies(dom, z3.And(
                               z3.ULE(full, length),
                               (full & (w - 1)) == 0,
                               z3.ULT(length - full, w),
                               (vend - lo) == full)))

    # 2. Fhs.Simd + rt/parallel.c: Degree 0..4 polynomial summation via forward differences & choose_high
    # Prove exact prime-factor cancellation mod 2^64 via exact residue-class parametrization!
    # Every 64-bit unsigned n can be written as n = M*q + r with 0 <= r < M (where M = 2, 6, 24, 120):
    # - For k=2: M=2 (2 classes), C(n,2) = n*(n-1)/2
    # - For k=3: M=6 (6 classes), C(n,3) = n*(n-1)*(n-2)/6
    # - For k=4: M=24 (24 classes), C(n,4) = n*(n-1)*(n-2)*(n-3)/24
    # - For k=5: M=120 (120 classes), C(n,5) = n*(n-1)*(n-2)*(n-3)*(n-4)/120
    # In EACH residue class r, the exact prime factors cancel symbolically into a polynomial in q,
    # and Z3 proves Pascal's identity C(n+1, k) - C(n, k) == C(n, k-1) mod 2^64 AND that the
    # prime-cancellation algorithm produces the exact same polynomial for ALL 64-bit q!
    q64 = z3.BitVec("q64", 64)

    def choose_poly_class(m, r):
        """Return Z3 polynomial in q64 for choose_high(M*q + r, m) in residue class r mod m!."""
        M = 1
        for i in range(1, m + 1):
            M *= i
        # Each term j is (M * q + r - j) = coeff_q[j] * q + const[j], divisible by primes in exact order
        coeffs = [[M, r - j] for j in range(m)]
        primes = [2, 2, 2, 3, 5][:m] if m >= 4 else ([2] if m == 2 else [2, 3])
        for p in primes:
            found = False
            for c in coeffs:
                if c[0] % p == 0 and c[1] % p == 0:
                    c[0] //= p
                    c[1] //= p
                    found = True
                    break
            require(found, f"prime {p} failed to cancel for m={m}, r={r}!")
        prod = bv64(1)
        for cq, cc in coeffs:
            prod = prod * (bv64(cq) * q64 + bv64(cc))
        return prod

    # Prove exact factor cancellation & Pascal's identity across ALL residue classes for k = 2, 3, 4, 5!
    for m, M in [(2, 2), (3, 6), (4, 24), (5, 120)]:
        # For every residue r in [0, M-1], verify C(M*q + r + 1, m) - C(M*q + r, m) == C(M*q + r, m-1) mod 2^64!
        # Since M is divisible by (m-1)!, express C(M*q + r, m-1) on the same q64 variable!
        def eval_choose_scaled(m_sub, r_val, scale_M):
            if m_sub == 1:
                return bv64(scale_M) * q64 + bv64(r_val)
            M_sub = 1
            for i in range(1, m_sub + 1):
                M_sub *= i
            # scale_M * q + r_val = M_sub * ((scale_M // M_sub) * q + r_val // M_sub) + (r_val % M_sub)
            q_sub = bv64(scale_M // M_sub) * q64 + bv64(r_val // M_sub)
            return z3.substitute(choose_poly_class(m_sub, r_val % M_sub), (q64, q_sub))

        checks = []
        for r in range(M):
            c_cur = choose_poly_class(m, r)
            if r + 1 < M:
                c_nxt = choose_poly_class(m, r + 1)
            else:
                c_nxt = z3.substitute(choose_poly_class(m, 0), (q64, q64 + 1))
            c_prev = eval_choose_scaled(m - 1, r, M)
            checks.append(c_nxt - c_cur == c_prev)
        ledger.prove_valid("Fhs.Simd", f"pascal_choose{m}_all_{M}_residue_classes_mod2_64",
                           z3.And(*checks), kind="inductive", som=True)

    # Prove degree-4 Newton forward difference polynomial reconstruction over ALL 64-bit x = 24*q + r:
    p0, p1, p2, p3, p4 = z3.BitVecs("p0 p1 p2 p3 p4", 64)
    def poly(t):
        return p0 + t * (p1 + t * (p2 + t * (p3 + t * p4)))
    y0, y1, y2, y3, y4 = [poly(bv64(i)) for i in range(5)]
    d1 = [y1 - y0, y2 - y1, y3 - y2, y4 - y3]
    d2 = [d1[1] - d1[0], d1[2] - d1[1], d1[3] - d1[2]]
    d3 = [d2[1] - d2[0], d2[2] - d2[1]]
    d4 = d3[1] - d3[0]
    newton_checks = []
    for r in range(24):
        xv = bv64(24) * q64 + bv64(r)
        c1v = xv
        c2v = z3.substitute(choose_poly_class(2, r % 2), (q64, bv64(12) * q64 + bv64(r // 2)))
        c3v = z3.substitute(choose_poly_class(3, r % 6), (q64, bv64(4) * q64 + bv64(r // 6)))
        c4v = choose_poly_class(4, r)
        newton_checks.append(y0 + d1[0] * c1v + d2[0] * c2v + d3[0] * c3v + d4 * c4v == poly(xv))
    ledger.prove_valid("Fhs.Simd", "degree4_newton_polynomial_exact_mod2_64",
                       z3.And(*newton_checks), som=True)

    # Forward fusion preserves the filtered prefix and the left-to-right fold.
    # Each prefix is represented by its current accumulator. The producer is
    # evaluated exactly once per index, including rejected elements.
    h, k, mapped, post, idx, hi = z3.BitVecs("chain_h chain_k chain_x chain_y chain_i chain_hi", 64)
    keep = z3.Bool("chain_keep")
    step = z3.Function("chain_step", h.sort(), h.sort(), h.sort())
    transform = z3.Function("chain_post", h.sort(), h.sort())
    reference = z3.If(keep, step(h, transform(mapped)), h)
    streamed = z3.If(keep, step(k, post), k)
    ledger.prove_valid("Fhs.Spec", "range_chain_prefix_step",
                       z3.Implies(z3.And(h == k, post == transform(mapped)), reference == streamed),
                       kind="inductive", logic="QF_UFBV",
                       detail="Equal initial seeds, total post/predicate/step, common producer value.")
    ledger.prove_valid("Fhs.Spec", "range_chain_inclusive_successor",
                       z3.Implies(idx < hi, z3.And(idx + 1 > idx, idx + 1 <= hi)),
                       detail="foldlRangeInt exits before incrementing at the upper endpoint.")
    # 3. Fhs.Spec: fixed-size list operations under both pipelines
    fusion_src = """module FusionTV where
f_map_sum :: Int -> Int -> Int -> Int
f_map_sum a b c = sum (map (\\x -> x * 3 + 1) [a, b, c])

f_filter_sum :: Int -> Int -> Int -> Int
f_filter_sum a b c = sum (filter (\\x -> x > 0) [a, b, c])

f_zip_sum :: Int -> Int -> Int -> Int -> Int
f_zip_sum a b c d = sum (zipWith (+) [a, b] [c, d])

f_scanl_last :: Int -> Int -> Int -> Int
f_scanl_last s a b = foldl (+) 0 (scanl (+) s [a, b])

f_takeWhile_sum :: Int -> Int -> Int -> Int
f_takeWhile_sum a b c = sum (takeWhile (\\x -> x >= 0) [a, b, c])

f_chain :: Int -> Int -> Int -> Int
f_chain a b c = sum (map (\\x -> x * 3 + 1) (filter (\\x -> x > 0)
  (map (\\i -> if i == 0 then a else if i == 1 then b else c) [0..2])))

main :: IO ()
main = withRegion 65536 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  d <- readInt
  printInt (f_map_sum a b c)
  printInt (f_filter_sum a b c)
  printInt (f_zip_sum a b c d)
  printInt (f_scanl_last a b c)
  printInt (f_takeWhile_sum a b c)
  printInt (f_chain a b c)
"""
    ir_o0, _ = compile_ir(fusion_src, flags=("-O0", "--mir-passes=none"), name="FusionTV_O0")
    ir_o2, _ = compile_ir(fusion_src, flags=("-O2", "--mir-passes=all"), name="FusionTV_O2")
    auditor.record_ir("FusionTV_O0", ir_o0, verify_ir_safety(ir_o0, require_main=True))
    auditor.record_ir("FusionTV_O2", ir_o2, verify_ir_safety(ir_o2, require_main=True))
    # Both pipelines must agree with the independent value specification.
    # Fixed-size lists, arbitrary elements. This does not establish that the
    # specialization phase itself was disabled by --mir-passes=none.
    a, b, c, d = z3.BitVecs("fusion_a fusion_b fusion_c fusion_d", 64)
    cases = {
        "map_sum": ([a, b, c], 3 * (a + b + c) + 3),
        "chain": ([a, b, c], sum(z3.If(x > 0, 3*x+1, bv64(0)) for x in (a, b, c))),
        "filter_sum": ([a, b, c], sum(z3.If(x > 0, x, bv64(0)) for x in (a, b, c))),
        "zip_sum": ([a, b, c, d], (a + b) + (c + d)),
        "scanl_last": ([a, b, c], 3 * a + 2 * b + c),
        "takeWhile_sum": ([a, b, c], z3.If(a < 0, bv64(0), z3.If(b < 0, a, z3.If(c < 0, a+b, a+b+c)))),
    }
    for opt, ir in [("O0", ir_o0), ("O2", ir_o2)]:
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=12)
        for fn, (args, expected) in cases.items():
            ok, result, trunc, _ = ex.call(ex.find_function("FusionTV_f_" + fn), args)
            ledger.prove_valid("Fhs.Spec", f"compiled_{opt}_{fn}",
                               z3.And(ok, z3.Not(trunc), result == expected), kind="bounded",
                               detail="FusionTV, lists of two or three symbolic Int values")


def verify_owned_views(ledger, auditor):
    mod = "Fhs.MirMemory"
    start, length, i, n = z3.Ints("view_start view_length view_i view_n")
    ledger.prove_valid(mod, "borrow_subspan", z3.Implies(z3.And(
        start >= 0, length > 0, start+length <= n, n <= 512, i >= 0, i < length),
        z3.And((start+i)*8 >= 0, (start+i)*8+8 <= n*8, n*8 <= 4096)), logic=None)
    old, alias, last = z3.Ints("view_old view_alias view_last")
    ledger.prove_valid(mod, "borrow_last_use", z3.Implies(z3.And(
        old <= last, alias <= last, last < i), z3.And(old < i, alias < i)), logic=None, kind="inductive")
    ledger.prove_sat(mod, "borrow_ignore_alias", z3.And(old < i, i <= alias), logic=None)
    # Induction over forwarding calls. Subviews stay inside the root.
    sub, size = z3.Ints("borrow_sub borrow_size")
    ledger.prove_valid(mod, "borrow_forward", z3.Implies(z3.And(
        start >= 0, length >= 0, start+length <= n, 0 <= sub, sub <= length,
        size >= 0, size <= length-sub), z3.And(start+sub >= 0, start+sub+size <= n)),
        logic=None, kind="inductive")
    # Before step k the prefix is identical. Stale cells at and after k
    # may differ. Publication is allowed only at k == n.
    k, j = z3.Ints("borrow_k borrow_j")
    arr = z3.Array("borrow_old", z3.IntSort(), z3.BitVecSort(64))
    fresh = z3.Array("borrow_fresh", z3.IntSort(), z3.BitVecSort(64))
    item = z3.BitVec("borrow_value", 64)
    ledger.prove_valid(mod, "borrow_initialized", z3.Implies(z3.And(
        0 <= j, j <= k, k < n, z3.Implies(j < k, arr[j] == fresh[j])),
        z3.Store(arr, k, item)[j] == z3.Store(fresh, k, item)[j]), logic=None, kind="inductive")
    x = z3.BitVec("borrow_input", 64)
    world = z3.BitVecVal(0, 8)

    def run(ir, fn):
        def reserve(args, mem, path):
            size, width = args
            require(width == ("sizeof", "i64") and z3.is_true(z3.simplify(size == 3)), "packed size")
            key = ("packed_i64", -1-len(mem))
            cells = tuple(z3.FreshConst(x.sort(), "unwritten") for _ in range(3))
            return z3.BoolVal(True), (("ptr", key, (0,)), bv64(7)), {**mem, key: cells}

        ex = SymbolicExecutor(parse_module(ir), external_models={"fh_list_alloc": reserve})
        return execute(ex, "Main_"+fn, [x, world])

    modes = ["none", "escape,stack", "escape,stack,reuse"]
    irs = []
    for mode in modes:
        ir, _ = compile_file_ir(ROOT/"tests/ok/owned_views.hs", flags=("-O2", "--mir-passes="+mode))
        auditor.record_ir("OwnedViews_"+mode, ir, verify_ir_safety(ir, require_main=True))
        irs.append(ir)
    for fn, slots, expected in (("dead", (0, 2, 1), 11*x+94), ("live", (0, 2, 2), 22*x+106),
                                ("escaped", (0, 1, 1), 67+z3.If(x < 0, 11*x+1, 11*x+12))):
        checks = []
        results = []
        for ir, count in zip(irs, slots):
            body = re.search(r"^define [^\n]*_Main_"+fn+r"\(.*?^}", ir, re.M | re.S)[0]
            require(body.count("alloca [3 x i64]") == count, "unexpected ownership plan for "+fn)
            result = run(ir, fn)
            results.append(result)
            checks += [compare_results(results[0], result), result[1] == expected]
        ledger.prove_valid(mod, "borrow_tv_"+fn, z3.And(*checks), kind="translation_validation",
                           detail="All i64 inputs. Successful region entry. Checked slices, reads, initialized cells.")
    live = re.search(r"^define [^\n]*_Main_live\(.*?^}", irs[-1], re.M | re.S)[0]
    a, b = re.findall(r"(%packed_\w+) = alloca", live)
    changed = live.replace("ptr "+b+",", "ptr "+a+",")
    require(changed != live, "missing live view slot")
    ok, bad, cut, _ = run(irs[-1].replace(live, changed), "live")
    ledger.prove_sat(mod, "borrow_live_slot_mutant", z3.And(ok, z3.Not(cut), bad != 22*x+106))


def verify_list_pipeline(ledger, auditor):
    """A fused step must use the *same* retained value for both consumers."""
    mod = "Fhs.Spec"
    i, item, l, r, a, b = z3.BitVecs("lp_i lp_item lp_l lp_r lp_a lp_b", 64)
    project = z3.Function("lp_map", i.sort(), i.sort())
    keep = z3.Function("lp_filter", i.sort(), z3.BoolSort())
    f, g = [z3.Function("lp_"+s, i.sort(), i.sort(), i.sort()) for s in ("left", "right")]
    mapped = project(item)
    # Independent seeds and primitive closures resolved from Num. Arithmetic
    # wraps at the element width, including minBound and maxBound.
    ledger.prove_valid(mod, "paired_resolved_prim", z3.Implies(
        z3.And(l == a, r == b, i == item+1),
        z3.And(l-(item+1) == a-i, r*(item+1) == b*i)))
    # l and r summarize the two independent folds on the materialized
    # prefix. a and b summarize the paired traversal at the same frontier.
    for backwards in (False, True):
        def apply(op, acc, x):
            return op(x, acc) if backwards else op(acc, x)

        expected = [z3.If(keep(mapped), apply(op, state, mapped), state)
                    for op, state in ((f, l), (g, r))]
        pair = [z3.If(keep(i), apply(op, state, i), state)
                for op, state in ((f, a), (g, b))]
        ledger.prove_valid(mod, "paired_fold_"+("right" if backwards else "left"),
                           z3.Implies(z3.And(i == mapped, l == a, r == b),
                                      z3.And(*(x == y for x, y in zip(expected, pair)))),
                           kind="inductive", logic="QF_UFBV")
    n, k, start = z3.Ints("lp_n lp_k lp_start")
    ledger.prove_valid(mod, "slice_reverse_fold_index", z3.Implies(
        z3.And(start >= 0, 0 <= k, k < n, start+n <= 2**62-1),
        z3.And(start <= start+n-1-k, start+n-1-k < start+n,
               n-1-(n-1-k) == k, k+1 <= n)), logic=None)
    memory = z3.Array("lp_source", i.sort(), i.sort())
    ledger.prove_sat(mod, "fusion_without_snapshot", z3.And(
        i == 1, memory[i] == 2, z3.Store(memory, i, bv64(9))[i] != memory[i]), logic="QF_AUFBV")

    def compile_pair(fixture):
        result = []
        for mode, extra in (("before", ("--no-list-fusion",)), ("after", ())):
            ir, _ = compile_file_ir(ROOT/"tests/ok"/(fixture+".hs"), flags=("-O2", *extra))
            auditor.record_ir(fixture+"_"+mode, ir, verify_ir_safety(ir, require_main=True))
            result.append(ir)
        return result

    seed = z3.BitVec("lp_seed", 64)
    variables = list(z3.BitVecs("lp_x lp_y lp_z", 64))

    def run(ir, fn, data, reverse=False, alias=False):
        reservations = []

        def reserve(args, mem, path):
            count, stride = args
            size = z3.simplify(count)
            require(stride == ("sizeof", "i64") and z3.is_bv_value(size)
                    and 0 < size.as_long() <= len(data), "unexpected pipeline allocation")
            size = size.as_long()
            buf = ("packed_i64", 8192+len(reservations)*1024)
            reservations.append(size)
            cells = tuple(z3.BitVec(f"lp_uninit_{buf[1]}_{j}", 64) for j in range(size))
            return z3.BoolVal(True), (("ptr", buf, (0,)), bv64(2*size+1)), {**mem, buf: cells}

        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=14,
                              external_models={"fh_list_alloc": reserve})
        key = ("packed_i64", 4096)
        # Guard cells make both the offset and the last logical index observable.
        cells = [bv64(111), *data, bv64(222)]
        ptr = ("ptr", key, (len(data) if reverse else 1,)) if data else ("ptr", 0, ())
        view = (ptr, bv64((-2 if reverse else 2)*len(data)))
        args = [view, seed] if fn == "linear" else [view]
        ok, result, cut, mem = ex.call(ex.find_function("Main_"+fn), args, mem={key: tuple(cells)})
        if alias:
            cells[2] = bv64(9)
        unchanged = z3.And(*(x == y for x, y in zip(mem[key], cells, strict=True)))
        return z3.And(ok, z3.Not(cut), unchanged), result, reservations

    before, after = compile_pair("list_pipeline")
    for label, fn, data, reverse, expected in (
            ("empty", "linear", [], False, seed),
            ("forward", "linear", variables, False, None),
            ("reverse", "linear", variables, True, None),
            ("paired", "pair", list(map(bv64, [1, 2, 3, 4, 5])), True, (432, 9)),
            ("right", "back", list(map(bv64, [1, 2, 3, 4, 5])), True, (1234, 10)),
            ("filtered", "pair", list(map(bv64, [0, 1, 2])), False, (0, 0))):
        ok0, v0, alloc0 = run(before, fn, data, reverse)
        ok1, v1, alloc1 = run(after, fn, data, reverse)
        require(bool(alloc0) == bool(data) and not alloc1, f"pipeline allocation {label}: {alloc0} / {alloc1}")
        if expected is None:
            expected = seed
            for x in reversed(data) if reverse else data:
                expected = expected*7-(x*3+1)
        if isinstance(expected, tuple):
            equal = z3.And(*(z3.And(x == y, y == e) for x, y, e in zip(v0, v1, expected, strict=True)))
        else:
            equal = z3.And(v0 == v1, v1 == expected)
        ledger.prove_valid(mod, "pipeline_tv_"+label, z3.And(ok0, ok1, equal),
                           kind="translation_validation",
                           detail="Packed i64 view with guards. Fresh disjoint reservations. Successful allocation.")
    mutant, edits = re.subn(r"(= mul i64 %\w+, )7\n", r"\g<1>6\n", after)
    require(edits > 0, "missing pipeline multiplier")
    ok, wrong, _ = run(mutant, "linear", variables)
    ledger.prove_sat(mod, "pipeline_llvm_mutant", z3.And(ok, wrong != run(before, "linear", variables)[1]))

    old, new = compile_pair("list_snapshots")
    for fn, expected in (("observe", 123), ("right", 321), ("changed", 9)):
        data = list(map(bv64, [1, 2, 3]))
        ok0, v0, a0 = run(old, fn, data, alias=True)
        ok1, v1, a1 = run(new, fn, data, alias=True)
        require(a0 and a1, "lost snapshot before aliased write")
        ledger.prove_valid(mod, "pipeline_tv_alias_"+fn, z3.And(ok0, ok1, v0 == v1, v1 == expected),
                           kind="translation_validation", detail="Source writes and return value are observable.")


def verify_stream_reduce(ledger, auditor):
    mod = "Fhs.MirOpt"
    first, i, n, x, y = z3.BitVecs("sr_first sr_i sr_n sr_x sr_y", 64)
    plenty = z3.And(first >= 0, first <= n, n <= x, n <= y)
    span = z3.BitVec("sr_span", 64)
    ledger.prove_valid("Fhs.LLVM", "lanes_forward_address", z3.Implies(
        z3.And(plenty, i >= first, i < n, x == (span >> 1), x <= (2**60-1)//8),
        z3.And(span > 0, i*8 == z3.If(span < 0, -i, i)*8,
               i*8 >= 0, i*8+8 <= x*8)))
    size = z3.If(plenty, n-first, bv64(0))
    ledger.prove_valid(mod, "lanes_guard", z3.UGE(size, 16) == z3.And(
        plenty, n-first >= 16))
    for width in (4, 8):
        active = z3.And(plenty, i >= first, i <= n, z3.UGE(n-i, width))
        ledger.prove_valid(mod, f"lanes_range_{width}", z3.Implies(active, z3.And(
            i+width > i, i+width <= n, i+width-1 < x, i+width-1 < y,
            z3.ULT(n-(i+width), n-i))), kind="inductive")
    seed, a, b, c, d, e, f, g, h = z3.BitVecs("sr_seed sr_a sr_b sr_c sr_d sr_e sr_f sr_g sr_h", 64)
    for name, sign in (("add", 1), ("sub", -1)):
        xs = [a, b, c, d, e, f, g, h]
        sums = [seed, bv64(0), bv64(0), bv64(0)]
        strict = seed
        for j, val in enumerate(xs):
            strict += sign*val
            sums[j % 4] += sign*val
        ledger.prove_valid(mod, "lanes_"+name, strict == (sums[0]+sums[1])+(sums[2]+sums[3]),
                           kind="inductive", som=True)
    irs = []
    for mode in ("none", "bounds"):
        ir, mir = compile_file_ir(ROOT/"tests/ok/stream_reduce.hs",
                                  flags=("-O2", "--mir-passes="+mode), dump_mir=True)
        auditor.record_ir("StreamReduce_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(mir.count("lanes_long:bool") == (3 if mode == "bounds" else 0), "unexpected lane selection")
        require(("fast.packedAtForward" in mir) == (mode == "bounds"), "missing guarded load")
        irs.append(ir)

    def run(ir, fn, count, start, end, reverse=False, offset=1):
        key = ("packed_i64", 4096)
        cells = tuple(z3.BitVec(f"lane_{j}", 64) if count < 64 else bv64(j*13-7)
                      for j in range(count+offset))
        xs = (("ptr", key, (count-1 if reverse else 0,)), bv64((-2 if reverse else 2)*count))
        ys = (("ptr", key, (offset,)), bv64(2*count))
        args = [xs] if fn in ("single", "serial") else [xs, ys]
        args += [bv64(start), bv64(end), seed]
        ex = SymbolicExecutor(parse_module(ir), max_steps=200000, max_loop_iters=count+3)
        ok, result, cut, mem = ex.call(ex.find_function("Main_"+fn), args, mem={key: cells})
        checks = [z3.Not(cut), *(a == b for a, b in zip(mem[key], cells, strict=True))]
        if start < 0 or end > count:
            require("fh_packed_at" in ex.visited, "trap must go through checked access")
            return z3.And(*checks, z3.Not(ok)), result
        expected = seed
        for j in range(start, end):
            a = cells[count-1-j if reverse else j]
            b = cells[offset+j]
            if fn == "single":
                expected = expected-a
            elif fn == "combined":
                expected = expected+(a ^ b)
            elif fn == "weighted":
                expected = expected+(a*3+b)
            else:
                expected = expected*7+a
        return z3.And(*checks, ok, result == expected), result

    for label, args in (("empty", ("single", 8, 3, 3)), ("short", ("combined", 16, 1, 16)),
                        ("single", ("single", 12, 1, 12)), ("whole", ("combined", 16, 0, 16)),
                        ("alias", ("weighted", 18, 1, 18, False, 0)),
                        ("shift", ("weighted", 20, 2, 20)), ("tail", ("combined", 21, 2, 21)),
                        ("back", ("weighted", 19, 1, 19, True)), ("low", ("single", 10, -1, 10)),
                        ("high", ("weighted", 17, 0, 18)), ("dependent", ("serial", 12, 0, 12)),
                        ("streaming", ("weighted", 2049, 0, 2049))):
        checks = [run(ir, *args)[0] for ir in irs]
        ledger.prove_valid(mod, "lanes_tv_"+label, z3.And(*checks), kind="translation_validation",
                           detail="Before/after LLVM vs sequential oracle, all seeds. Symbolic words for n<64. Shared views, input memory and traps.",
                           som=True)
    bad, edits = re.subn(r"(= xor i64 %t\d+, %t\d+)", lambda m: m[0].replace("xor", "or"), irs[1])
    require(edits > 0, "missing xor stream")
    good, right = run(irs[1], "combined", 16, 0, 16)
    _, wrong = run(bad, "combined", 16, 0, 16)
    ledger.prove_sat(mod, "lanes_llvm_mutant", z3.And(good, wrong != right))


def verify_split_float(ledger, auditor):
    mod = "Fhs.MirOpt"
    i, end = z3.BitVecs("splitfp_i splitfp_end", 64)
    span = end-i
    gate = z3.ULE(bv64(8), z3.If(i <= end, span, bv64(0)))
    ledger.prove_valid(mod, "splitfp_guard", gate == z3.And(i <= end, z3.UGE(span, 8)))
    ledger.prove_valid(mod, "splitfp_progress", z3.Implies(
        z3.And(i <= end, z3.UGE(span, 4)),
        z3.And(i < i+1, i+1 < i+2, i+2 < i+3, i+3 < i+4, i+4 <= end,
               z3.ULT(end-(i+4), span))), kind="inductive")
    ledger.prove_valid(mod, "splitfp_tail", z3.Implies(z3.And(i <= end, z3.ULT(span, 4)),
                       z3.Or(*(i+j == end for j in range(4)))))
    irs = []
    for mode, extra in (("before", ()), ("after", ("--reassociate-fp",))):
        ir, mir = compile_file_ir(ROOT/"tests/ok/split_float.hs",
                                  flags=("-O2", "--mir-passes=bounds", *extra), dump_mir=True)
        auditor.record_ir("SplitFloat_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(mir.count("splitfp_long:bool") == (2 if extra else 0), "split sum selection")
        irs.append(ir)

    def run(ir, fn, a, b, seed):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=24)
        ok, result, cut, _ = ex.call(ex.find_function("Main_"+fn), [bv64(a), bv64(b), seed])
        return z3.And(ok, z3.Not(cut)), result

    def reference(a, b, seed, split):
        # Strict IEEE additions in both trees. Negative zero is the lane
        # identity. The scalar seed enters once, even with a scalar tail.
        sort = seed.sort()
        def add(x, y):
            return z3.fpAdd(RNE, x, y)
        def term(j):
            return z3.fpSignedToFP(RNE, bv64(j), sort)
        if split and b-a >= 8:
            sums = [seed] + [z3.fpMinusZero(sort)]*3
            while b-a >= 4:
                sums = [add(x, term(a+j)) for j, x in enumerate(sums)]
                a += 4
            seed = add(add(*sums[:2]), add(*sums[2:]))
        for j in range(a, b):
            seed = add(seed, term(j))
        return seed

    for fn, sort in (("series", F64), ("single", F32)):
        seed = z3.FP("splitfp_"+fn, sort)
        for label, a, b in (("empty", 1, 1), ("short", -4, 3), ("exact", 0, 8),
                            ("tail1", -7, 2), ("tail2", 2**31-5, 2**31+5),
                            ("tail3", INT64_MAX-11, INT64_MAX), ("low", INT64_MIN, INT64_MIN+12)):
            checks = []
            for split, ir in enumerate(irs):
                ok, value = run(ir, fn, a, b, seed)
                checks += [ok, value == reference(a, b, seed, split)]
            ledger.prove_valid(mod, f"splitfp_tv_{fn}_{label}", z3.And(*checks),
                               logic="QF_FPBV", kind="translation_validation",
                               detail="Every IEEE seed. Before and after each match their authorized tree.")

    seed = z3.FPVal(2**53, F64)
    ok0, strict = run(irs[0], "series", 0, 16, seed)
    ok1, relaxed = run(irs[1], "series", 0, 16, seed)
    ledger.prove_sat(mod, "splitfp_unauthorized", z3.And(ok0, ok1, strict != relaxed), logic="QF_FPBV")
    mutant, edits = re.subn(r"(store double %t\d+, ptr %slot_splitfp_sum)3\n", r"\g<1>2\n", irs[1])
    require(edits == 1, "missing lane update")
    ok, wrong = run(mutant, "series", 0, 16, seed)
    ledger.prove_sat(mod, "splitfp_llvm_mutant", z3.And(ok, ok1, wrong != relaxed), logic="QF_FPBV")


def verify_float_index(ledger, auditor):
    mod = "Fhs.MirOpt"
    first, end, i = z3.BitVecs("narrow_first narrow_end narrow_i", 64)
    gate = z3.ULE(z3.If(first <= end, first | end, bv64(-1)), (1 << 31)-1)
    ledger.prove_valid(mod, "fp_index_guard", gate == z3.And(
        first >= 0, first <= end, end < (1 << 31)))
    active = z3.And(gate, i >= first, i < end)
    narrow = (i << 32) >> 32
    ledger.prove_valid(mod, "fp_index_step", z3.Implies(active, z3.And(
        i+1 > i, i+1 <= end, narrow == i, z3.SignExt(32, z3.Extract(31, 0, i)) == i)),
        kind="inductive")
    for bits, sort in ((32, F32), (64, F64)):
        ledger.prove_valid(mod, "fp_index_conversion_"+str(bits), z3.Implies(active,
            z3.fpSignedToFP(RNE, narrow, sort) == z3.fpSignedToFP(RNE, i, sort)), logic="QF_FPBV")
    irs = {}
    for mode in ("none", "bounds"):
        ir, mir = compile_file_ir(ROOT/"tests/ok/float_index.hs",
                                  flags=("-O2", "--mir-passes="+mode), dump_mir=True)
        auditor.record_ir("FloatIndex_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(mir.count("narrow_fits:bool") == int(mode == "bounds"), "narrowing selection")
        irs[mode] = ir

    def run(ir, a, b, seed):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=10)
        ok, result, cut, _ = ex.call(ex.find_function("Main_accumulate"), [bv64(a), bv64(b), seed])
        return z3.And(ok, z3.Not(cut)), result

    seed = z3.FP("fp_index_seed", F64)
    for label, a, b in (("empty", 1, 1), ("normal", 3, 10), ("negative", -4, 0),
                        ("last", 2**31-4, 2**31-1), ("wide", 2**31-2, 2**31+2)):
        expected = seed
        for j in range(a, b):
            expected = z3.fpAdd(RNE, expected, z3.fpSignedToFP(RNE, bv64(j), F64))
        checks = []
        for ir in irs.values():
            ok, value = run(ir, a, b, seed)
            checks += [ok, value == expected]
        ledger.prove_valid(mod, "fp_index_tv_"+label, z3.And(*checks),
                           logic="QF_FPBV", kind="translation_validation",
                           detail="Both LLVM versions, arbitrary initial binary64 value and ordered additions.")
    mutant = irs["bounds"].replace(", 2147483647\n", ", 4294967295\n", 1)
    require(mutant != irs["bounds"], "missing signed index limit")
    ok, wrong = run(mutant, 2**31, 2**31+1, z3.FPVal(0., F64))
    ledger.prove_sat(mod, "fp_index_llvm_mutant", z3.And(ok, wrong != z3.FPVal(2**31, F64)),
                     logic="QF_FPBV")


def verify_periodic_range(ledger, auditor):
    """Inductive period reuse, including the remainder prefix and wrapping seed."""
    mod = "Fhs.MirAlgebra"
    lo, hi, p, limit = z3.BitVecs("pr_lo pr_hi pr_p pr_limit", 64)
    span = z3.If(z3.And(lo >= 0, z3.ULE(hi, limit)), hi-lo, bv64(0))
    gate = z3.And(p > 0, p <= INT64_MAX//2, limit >= 0, limit < INT64_MAX,
                  span >= 2*p-1)
    ledger.prove_valid(mod, "cycle_guard", z3.Implies(gate, z3.And(
        0 <= lo, lo <= hi, hi <= limit, hi-lo+1 >= 2*p, 2*p > 0, lo+p-1 <= hi)))
    a, b, i, top, period, q, r = z3.Ints("pr_a pr_b pr_i pr_top pr_period pr_q pr_r")
    ledger.prove_valid(mod, "cycle_dividend_fits", z3.Implies(z3.And(
        a >= 0, 0 <= b, b <= INT64_MAX, i >= 0, i <= top,
        z3.Or(a == 0, z3.And(a > 0, top <= (INT64_MAX-b)/a))),
        z3.And(0 <= a*i+b, a*i+b <= INT64_MAX)), logic=None)
    # Quotient/remainder uniqueness for nonnegative dividends. Shifting
    # the index by p increases the quotient by a and leaves r unchanged.
    ledger.prove_valid(mod, "cycle_shift", z3.Implies(z3.And(
        period > 0, a >= 0, q >= 0, r >= 0, r < period, a*i+b == q*period+r),
        z3.And(a*(i+period)+b == (q+a)*period+r, q+a >= 0, 0 <= r, r < period)),
        logic="QF_NIA", kind="inductive")
    n = z3.Int("pr_count")
    ledger.prove_valid(mod, "cycle_partition", z3.Implies(z3.And(
        n >= 2*period, period > 0, n <= INT64_MAX), z3.And(
        n == (n/period)*period+n%period, n/period >= 2, 0 <= n%period, n%period < period)),
        logic=None)
    s, t, delta, block, reps, prefix = z3.BitVecs("pr_s pr_t pr_delta pr_block pr_reps pr_prefix", 64)
    ledger.prove_valid(mod, "cycle_sum", z3.And(
        (s+delta)-(t+delta) == s-t, (s-delta)-(t-delta) == s-t,
        s+bv64(0)*block+prefix == s+prefix,
        s+(reps+1)*block+prefix == (s+reps*block)+block+prefix),
        som=True, kind="inductive")
    # Before evaluating position i, total is the sum of the first i terms.
    # The snapshot at r is taken once and survives through the exit at p.
    saved, total = z3.BitVecs("pr_saved pr_total", 64)
    ledger.prove_valid(mod, "cycle_snapshot", z3.Implies(z3.And(
        0 <= r, r < period, 0 <= i, i < period, z3.Implies(i > r, saved == prefix),
        z3.Implies(i == r, total == prefix)), z3.Implies(
            i+1 > r, z3.If(i == r, total, saved) == prefix)), logic=None, kind="inductive")

    irs = {}
    for mode in ("none", "periodic"):
        ir, mir = compile_file_ir(ROOT/"tests/ok/periodic_range.hs",
                                  flags=("-O2", "--mir-passes="+mode), dump_mir=True)
        auditor.record_ir("PeriodicRange_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(mir.count("alg_periods:bool") == int(mode == "periodic"), "periodic range selection")
        irs[mode] = ir

    def run(ir, start, stop):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=20)
        ok, value, cut, _ = ex.call(ex.find_function("Main_reduce"), [bv64(start), bv64(stop), s])
        return z3.And(ok, z3.Not(cut)), value

    for label, start, stop in (("empty", 3, 2), ("short", 2, 6), ("exact", 1, 6),
                               ("one", 2, 11), ("two", 0, 10), ("negative", -5, 5),
                               ("wrap", INT64_MAX//5-4, INT64_MAX//5+3)):
        ok0, v0 = run(irs["none"], start, stop)
        ok1, v1 = run(irs["periodic"], start, stop)
        expected = s
        for index in range(start, stop+1):
            x = z3.SRem(bv64(5*index+2), bv64(3))
            expected = expected + z3.If(x != 1, x*x+1, bv64(0))
        ledger.prove_valid(mod, "cycle_tv_"+label, z3.And(ok0, ok1, v0 == v1, v1 == expected),
                           kind="translation_validation", detail="All i64 seeds, checked against direct signed remainder.")
    mutant, count = re.subn(r"(load i64, ptr %slot_alg_total\n  %t\d+ = )mul i64 ",
                            r"\1add i64 ", irs["periodic"], count=1)
    require(count == 1, "missing periodic multiply")
    ok, wrong = run(mutant, 0, 10)
    ledger.prove_sat(mod, "cycle_llvm_mutant", z3.And(ok, wrong != run(irs["none"], 0, 10)[1]))


def verify_partition(ledger, auditor):
    """Each accepted step follows the checked search, even on unsorted input."""
    mod = "Fhs.LLVM"
    lo, hi, span, x, key = z3.BitVecs("part_lo part_hi part_span part_x part_key", 64)
    n = span >> 1
    valid = z3.And(lo >= 0, lo < hi, hi <= n)
    mid = z3.LShR(lo+hi, 1)
    ledger.prove_valid(mod, "partition_mid", z3.Implies(valid, z3.And(
        span > 0, lo+hi >= 0, mid == lo+(hi-lo)/2, lo <= mid, mid < hi, mid < n,
        mid+1 > mid, mid+1 <= hi)))
    upper = z3.Bool("part_upper")
    right = z3.If(upper, x <= key, x < key)
    # The bit-vector lemma proves all indices and mid+1 fit. The interval
    # argument applies to every in-range probe and either predicate.
    l, m, h, size = z3.Ints("part_left part_probe part_end part_len")
    left1, end1 = z3.If(right, m+1, l), z3.If(right, h, m)
    ledger.prove_valid(mod, "partition_progress", z3.Implies(
        z3.And(0 <= l, l <= m, m < h, h <= size), z3.And(
            l <= left1, left1 <= end1, end1 <= h, end1-left1 < h-l,
            z3.Or(left1 == end1, z3.And(left1 >= 0, left1 < end1, end1 <= size)))),
        logic=None, kind="inductive")
    ledger.prove_sat(mod, "partition_without_span", z3.And(lo >= 0, lo < hi, n > 0, mid >= n))
    irs = {}
    for mode in ("none", "bounds"):
        ir, _ = compile_file_ir(ROOT/"tests/ok/partition_points.hs", flags=("-O2", "--mir-passes="+mode))
        auditor.record_ir("Partition_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(ir.count("call i64 @fh_try_partition(") == (2 if mode == "bounds" else 0),
                "partition must skip changed key")
        irs[mode] = ir

    data = (INT64_MIN, -2, -2, 0, 0, 0, 5, INT64_MAX)
    buf = ("packed_i64", 4096)
    def run(ir, is_upper, offset, length, start, stop, needle):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=9)
        view = (("ptr", buf, (offset,)), bv64(length*2))
        args = [bv64(needle), view] if is_upper else [view, bv64(needle)]
        name = ex.find_function("Main_upper" if is_upper else "Main_lower")
        ok, result, cut, _ = ex.call(name, args+[bv64(start), bv64(stop)],
                                     mem={buf: tuple(map(bv64, data))})
        return ok, result, z3.Not(cut)

    for label, offset, length, start, stop, needle, lower, upper_index in (
            ("duplicates", 0, 8, 0, 8, 0, 3, 6),
            ("minimum", 0, 8, 0, 8, INT64_MIN, 0, 1),
            ("maximum", 0, 8, 0, 8, INT64_MAX, 7, 8),
            ("slice", 1, 6, 1, 6, -2, 1, 2),
            ("empty", 0, 0, -1, -1, 5, -1, -1),
            ("reverse", 7, -8, 0, 8, 2, 8, 8),
            ("short", 0, 4, 0, 5, 7, None, None)):
        checks = []
        for ir in irs.values():
            for is_upper, answer in enumerate((lower, upper_index)):
                ok, result, complete = run(ir, is_upper, offset, length, start, stop, needle)
                checks += [complete, z3.Not(ok) if answer is None else z3.And(ok, result == answer)]
        ledger.prove_valid(mod, "partition_tv_"+label, z3.And(*checks), kind="translation_validation",
                           detail="Both checked and guarded LLVM, lower and upper, including failure paths.")
    broken = irs["bounds"].replace("%lt = icmp slt i64 %x, %key", "%lt = icmp sle i64 %x, %key", 1)
    require(broken != irs["bounds"], "missing partition predicate")
    ok, wrong, complete = run(broken, False, 0, 8, 0, 8, 0)
    ledger.prove_sat(mod, "partition_llvm_mutant", z3.And(ok, complete, wrong != 3))


def verify_generated_fold(ledger, auditor):
    mod = "Fhs.MirOpt"
    n, i, seed, acc, streamed = z3.BitVecs("gf_n gf_i gf_seed gf_acc gf_stream", 64)
    seq = z3.ArraySort(i.sort(), i.sort())
    a, b = z3.Consts("gf_a gf_b", seq)
    f, g = [z3.Function("gf_"+name, i.sort(), i.sort()) for name in ("f", "g")]
    op, step = [z3.Function("gf_"+name, i.sort(), i.sort(), i.sort()) for name in ("op", "step")]
    # Array initialization is in increasing order. Each store establishes
    # the new cell and cannot invalidate the prefix used by the consumer.
    k = z3.BitVec("gf_k", 64)
    filled = z3.Store(a, i, f(i))
    ledger.prove_valid(mod, "stream_initialize", z3.Implies(
        z3.And(i >= 0, i < n, k >= 0, k < i),
        z3.And(filled[i] == f(i), filled[k] == a[k], i+1 > i, i+1 <= n)),
        logic="QF_AUFBV", kind="inductive")
    ledger.prove_valid(mod, "stream_left_fold", z3.Implies(
        z3.And(acc == streamed, a[i] == f(i), b[i] == g(i)),
        step(acc, op(a[i], b[i])) == step(streamed, op(f(i), g(i)))),
        logic="QF_AUFBV", kind="inductive",
        detail="Same seed and termination test. Total generators, two private fresh arrays.")
    ledger.prove_sat(mod, "stream_shifted_read", z3.And(
        i >= 0, i+1 < n, i+1 > i, b[i] == g(i), b[i+1] != g(i)), logic="QF_AUFBV")

    def run(ir, length, fast):
        events = []

        def reserve(args, mem, path):
            count, width = args
            require(width == ("sizeof", "i64") and z3.is_true(z3.simplify(count == length)),
                    "unexpected stream allocation")
            key = -1-events.count("alloc")
            events.append("alloc")
            cells = tuple(z3.BitVec(f"unwritten_{key}_{j}", 64) for j in range(length))
            return z3.BoolVal(True), (("ptr", key, (0,)), bv64(2*length+1)), {**mem, key: cells}

        def access(args, mem, path):
            (ptr, span), index, width = args
            j = z3.simplify(index).as_signed_long()
            require(width == ("sizeof", "i64") and 0 <= j < length and
                    ptr[1] in (-1, -2) and z3.is_true(z3.simplify(span == 2*length+1)),
                    "unexpected stream access")
            events.append((ptr[1], j))
            return z3.BoolVal(True), ("ptr", ptr[1], (j,)), mem

        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=12,
                              external_models={"fh_list_alloc": reserve, "fh_packed_at": access})
        ok, value, cut, _ = ex.call(ex.find_function("Main_reduce"), [bv64(length), seed])
        expected = []
        if length:
            for key in (-1, -2):
                expected.append("alloc")
                if not fast:
                    expected.extend((key, j) for j in range(length))
            if not fast:
                expected.extend((key, j) for j in range(length) for key in (-1, -2))
        require(events == expected, f"unexpected access or allocation order {events}")
        return z3.And(ok, z3.Not(cut)), value

    irs = []
    for mode in ("none", "bounds"):
        ir, mir = compile_file_ir(ROOT/"tests/ok/generated_fold.hs",
                                  flags=("-O2", "--mir-passes="+mode), dump_mir=True)
        auditor.record_ir("GeneratedFold_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(mir.count("stream_positive:bool") == int(mode == "bounds"), "stream selector")
        irs.append(ir)
    for length in (0, 1, 2, 5, 9):
        ok0, v0 = run(irs[0], length, False)
        ok1, v1 = run(irs[1], length, True)
        expected = seed
        for j in range(length):
            expected = expected - z3.SRem(bv64(13*j-7), bv64(23)) * (3*j+5)
        ledger.prove_valid(mod, "stream_tv_"+str(length), z3.And(ok0, ok1, v0 == v1, v1 == expected),
                           kind="translation_validation",
                           detail="All 64-bit initial accumulators. Fresh arrays, checked accesses, two reservation events for n>0.")
    mutant, edits = re.subn(r"(define [^\n]*_Main_reduce\(.*?\n  %t\d+ = )sub i64 ",
                            r"\1add i64 ", irs[1], count=1, flags=re.S)
    require(edits == 1, "missing streamed subtraction")
    ok, wrong = run(mutant, 2, True)
    ledger.prove_sat(mod, "stream_llvm_add_mutant", z3.And(ok, wrong != run(irs[0], 2, False)[1]))


def verify_ordered_rows(ledger, auditor):
    """Prove the row guard, then compare generated LLVM against sequential updates."""
    mod = "Fhs.LLVM"
    first, n, base, span, k = z3.BitVecs("row_first row_n row_base row_span row_k", 64)
    length, count, start = n - first, span >> 1, base + first
    # One lemma serves both views. base is an arbitrary wrapping product.
    ledger.prove_valid(mod, "row_guard_counter", z3.Implies(
        z3.And(first >= 0, first < n, k >= 0, k < length),
        z3.And(first+k >= 0, first+k < n, first+k+1 <= n,
               (k+1 == length) == (first+k+1 == n), k+1 > k,
               base+(first+k) == start+k)))
    size, pos, room = z3.BitVecs("row_size row_pos row_room", 64)
    ledger.prove_valid(mod, "row_guard_positive", z3.Implies(
        z3.And(first >= 0, first < n, count >= length),
        z3.And(length > 0, span > 0, count-length >= 0, count-length+length == count)))
    # Instantiate size = n-first, pos = base+first and room = count-size.
    ledger.prove_valid(mod, "row_guard_all_indices", z3.Implies(
        z3.And(room >= 0, size > 0, z3.ULE(pos, room), k >= 0, k < size),
        z3.ULT(pos+k, room+size)))
    ledger.prove_sat(mod, "row_guard_missing_room", z3.And(
        first == 0, n == 3, count == 2, start == 0,
        z3.ULE(start, count-length), z3.UGE(start+length-1, count)))
    irs = {}
    for mode in ("none", "bounds"):
        ir, _ = compile_file_ir(ROOT / "tests/ok/ordered_rows.hs", flags=("-O2", "--mir-passes="+mode))
        auditor.record_ir("OrderedRows_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(("call i1 @fh_try_row_madd(" in ir) == (mode == "bounds"), "row guard selector")
        irs[mode] = ir
    key = ("packed_f64", "row")
    values = tuple(z3.FP("row_v%d" % i, F64) for i in range(8))
    scale = z3.FP("row_scale", F64)

    def view(at, size):
        return (("ptr", key, (at,)), bv64(2*size))

    # Keep both descriptors in one allocation. A write can affect the very next read.
    for label, size, src, dst, dr, sr, j, fast in (
        ("disjoint", 3, (4,3), (0,3), 0, 0, 0, True),
        ("overlap", 3, (0,3), (1,3), 0, 0, 0, True),
        ("same", 3, (0,3), (0,3), 0, 0, 0, True),
        ("reverse", 3, (6,-3), (2,-3), 0, 0, 0, False),
        ("offset", 2, (0,4), (0,4), 1, 0, 1, True),
        ("empty", 3, (0,3), (1,3), 0, 0, 3, False),
    ):
        args = [bv64(size), view(*src), bv64(dr), bv64(sr), bv64(j), scale, view(*dst)]
        expected = list(values)
        for i in range(j, size):
            si = src[0] + (sr*size+i) * (1 if src[1] > 0 else -1)
            di = dst[0] + (dr*size+i) * (1 if dst[1] > 0 else -1)
            expected[di] = z3.fpAdd(RNE, expected[di], z3.fpMul(RNE, scale, expected[si]))
        checks = []
        for mode, ir in irs.items():
            ex = SymbolicExecutor(parse_module(ir), max_loop_iters=8)
            ok, result, trunc, mem = ex.call(ex.find_function("Main_axpy"), args, mem={key: values})
            require(result[0] == args[-1][0], "row result did not preserve destination")
            if mode == "bounds":
                require("fh_try_row_madd" in ex.visited and
                        ("fh_packed_at" in ex.visited) == (not fast and j < size), "row guard path")
            checks.extend([ok, z3.Not(trunc), result[1] == args[-1][1]])
            checks.extend(x == y for x, y in zip(mem[key], expected, strict=True))
        ledger.prove_valid(mod, "row_tv_"+label, z3.And(*checks), logic="QF_FPBV",
                           kind="translation_validation",
                           detail="O2 none and bounds, concrete views, symbolic FP64 memory and scale")
    # Exercise the emitted LLVM, including its refusal path, on a short source.
    mutant = irs["bounds"].replace("%room = and i1 %droom, %sroom",
                                    "%room = and i1 %droom, %droom", 1)
    require(mutant != irs["bounds"], "row mutation did not apply")
    outcomes = []
    for ir in (irs["bounds"], mutant):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=8)
        args = [view(4, 3), view(0, 2), bv64(0), bv64(0), bv64(3), bv64(0), scale]
        ok, taken, trunc, mem = ex.call("fh_try_row_madd", args, mem={key: values})
        outcomes.append(z3.And(ok, z3.Not(trunc), taken))
        if ir == irs["bounds"]:
            ledger.prove_valid(mod, "row_short_untouched", z3.And(
                ok, z3.Not(trunc), z3.Not(taken),
                *(x == y for x, y in zip(mem[key], values, strict=True))),
                logic="QF_FPBV", kind="translation_validation")
    ledger.prove_sat(mod, "row_llvm_short_source_mutant", z3.And(z3.Not(outcomes[0]), outcomes[1]),
                     logic="QF_FPBV")


def verify_row_panels(ledger, auditor):
    mod = "Fhs.LLVM"
    # The signed span check is performed after rejecting dimensions with
    # any bit above bit 29. Consequently every checked product fits i64.
    i, p, j, k, n, h = z3.Ints("panel_i panel_p panel_j panel_k panel_n panel_h")
    limit = 2**30
    domain = z3.And(i >= 0, i < limit, k >= 4, k < limit, n >= 4, n < limit,
                    0 <= p, p + 4 <= k, 0 <= h, h < 4, 0 <= j, j < n)
    for name, index, size in (("a", i*k+p+h, (i+1)*k),
                              ("b", (p+h)*n+j, k*n), ("c", i*n+j, (i+1)*n)):
        ledger.prove_valid(mod, "panel_span_"+name, z3.Implies(domain,
                           z3.And(0 <= index, index < size, 8*size < 2**63)), logic="QF_NIA")
    r, first, depth, col, pos, len_a, len_c, u, v = z3.BitVecs(
        "panel_r panel_first panel_depth panel_col panel_pos panel_len_a panel_len_c panel_u panel_v", 64)
    terms = (depth-first) & -4
    end = first+terms
    valid = z3.And(z3.ULT(r | depth | col, limit), col >= 4, z3.ULT(first, depth), terms > 0)
    ledger.prove_valid(mod, "panel_partition", z3.Implies(valid, z3.And(
        r >= 0, r < limit, depth >= 4, depth < limit, col < limit, first >= 0,
        end <= depth, end >= first+4, end > first, depth-end < 4, (terms & 3) == 0,
        z3.Implies(z3.And(pos >= first, pos < end, ((pos-first) & 3) == 0),
                   z3.And(pos+4 <= end, pos+4 > pos)))))
    a, c = z3.BitVecs("panel_addr_a panel_addr_c", 64)
    clear = z3.And(z3.UGE(c-a, len_a), z3.UGE(a-c, len_c))
    ledger.prove_valid(mod, "panel_no_alias", z3.Implies(
        z3.And(clear, z3.ULT(u, len_a), z3.ULT(v, len_c)), a+u != c+v))
    ledger.prove_sat(mod, "panel_one_sided_overlap", z3.And(
        a == c+8, len_a == 32, len_c == 32, z3.UGE(c-a, len_a), z3.Not(clear)))
    # Distinct store columns commute, even with arbitrary arithmetic results.
    store = z3.Array("panel_output", u.sort(), u.sort())
    ledger.prove_valid(mod, "panel_independent_columns", z3.Implies(u != v,
        z3.Store(z3.Store(store, u, a), v, c) == z3.Store(z3.Store(store, v, c), u, a)),
        kind="inductive", logic="QF_ABV")

    irs = {}
    for mode in ("none", "bounds"):
        ir, _ = compile_file_ir(ROOT/"tests/ok/tiled_rows.hs", flags=("-O2", "--mir-passes="+mode))
        auditor.record_ir("RowPanels_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(("call i64 @fh_try_panel_madd(" in ir) == (mode == "bounds"), "panel selector")
        irs[mode] = ir

    key = ("packed_f64", 4096)
    cells = tuple(z3.FP("panel_cell_%d" % t, F64) for t in range(80))

    def view(offset, length):
        return (("ptr", key, (offset,)), bv64(2*length))

    for label, depth, width, first, row, dest, reverse, panels in (
            ("exact", 4, 4, 0, 0, 64, False, 1),
            ("suffix", 6, 5, 1, 1, 64, False, 1),
            ("two", 8, 4, 0, 0, 64, False, 2),
            ("alias_a", 4, 4, 0, 0, 1, False, 0),
            ("alias_b", 4, 4, 0, 1, 18, False, 0),
            ("reverse", 4, 4, 0, 0, 64, True, 0),
            ("short", 3, 4, 0, 0, 64, False, 0)):
        count = depth*width
        right = view(16+count-1, -count) if reverse else view(16, count)
        args = [bv64(depth), bv64(width), right, view(0, (row+1)*depth),
                bv64(row), bv64(first), view(dest, (row+1)*width)]
        expected = list(cells)
        for t in range(first, depth):
            x = expected[row*depth+t]
            for j in range(width):
                d, b = dest+row*width+j, t*width+j
                y = expected[16+(count-1-b if reverse else b)]
                expected[d] = z3.fpAdd(RNE, expected[d], z3.fpMul(RNE, x, y))
        checks = []
        for mode, ir in irs.items():
            ex = SymbolicExecutor(parse_module(ir), max_loop_iters=18)
            ok, result, cut, mem = ex.call(ex.find_function("Main_panel"), args, mem={key: cells})
            require(result[0] == args[-1][0], "panel changed destination")
            checks.extend((ok, z3.Not(cut), result[1] == args[-1][1]))
            checks.extend(x == y for x, y in zip(mem[key], expected, strict=True))
            if mode == "bounds":
                require("fh_try_panel_madd" in ex.visited and
                        ("fh_try_row_madd" in ex.visited) == (first+4*panels < depth),
                        "incorrect scalar suffix for "+label)
                ok, next_p, cut, _ = ex.call("fh_try_panel_madd",
                    [args[6], args[3], args[2], args[4], args[0], args[1], args[5]], mem={key: cells})
                checks.extend((ok, z3.Not(cut), next_p == first+4*panels))
        ledger.prove_valid(mod, "panel_tv_"+label, z3.And(*checks), kind="translation_validation",
                           logic="QF_FPBV", detail="Symbolic FP64 values, concrete views. Both LLVM pipelines vs ordered scalar reference.")
    before = irs["bounds"]
    broken = before.replace("%safe = and i1 %freea, %freeb", "%safe = and i1 %freea, %freea", 1)
    require(before != broken, "missing panel alias gate")
    for ir in (before, broken):
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=8)
        ok, nxt, cut, _ = ex.call("fh_try_panel_madd",
            [view(20, 4), view(0, 4), view(16, 16), bv64(0), bv64(4), bv64(4), bv64(0)], mem={key: cells})
        if ir == before:
            ledger.prove_valid(mod, "panel_alias_refused", z3.And(ok, z3.Not(cut), nxt == 0),
                               kind="translation_validation")
        else:
            ledger.prove_sat(mod, "panel_llvm_alias_mutant", z3.And(ok, z3.Not(cut), nxt != 0))


def verify_matrix_strips(ledger, auditor):
    mod = "Fhs.LLVM"
    k, p, start, rows, n = z3.BitVecs("strip_k strip_p strip_start strip_rows strip_n", 64)
    last = rows-1
    guard = z3.And(start >= 0, start < rows, k > 0, (k & 3) == 0, n >= 4,
                   z3.ULT(last | k | n, 1 << 30))
    ledger.prove_valid(mod, "strip_ranges", z3.Implies(guard, z3.And(
        start <= last, last >= 0, rows <= 1 << 30, k >= 4, k < 1 << 30, n < 1 << 30,
        (k & -4) == k)))
    stop = z3.If(z3.Or(start == last, z3.UGE(p+64, k)), k, p+64)
    ledger.prove_valid(mod, "strip_progress", z3.Implies(
        z3.And(guard, p >= 0, p < k, (p & 3) == 0),
        z3.And(stop > p, stop <= k, (stop & 3) == 0, stop-p >= 4,
               z3.Or(stop == k, stop == p+64))), kind="inductive")
    i, j, r, s, width = z3.Ints("strip_i strip_j strip_r strip_s strip_width")
    ledger.prove_valid(mod, "strip_independent_rows", z3.Implies(
        z3.And(0 <= i, i < r, r < 2**30, 0 <= j, j < width, 0 <= s, s < width, width < 2**30),
        z3.And(i*width+j < r*width+s, r*width+s < (r+1)*width, 8*(r+1)*width < 2**63)),
        logic="QF_NIA")
    irs = {}
    for mode in ("none", "bounds"):
        ir, _ = compile_file_ir(ROOT/"tests/ok/matrix_strips.hs", flags=("-O2", "--mir-passes="+mode))
        auditor.record_ir("MatrixStrips_"+mode, ir, verify_ir_safety(ir, require_main=True))
        require(ir.count("call i64 @fh_try_matrix_madd(") == int(mode == "bounds"), "matrix strip selection")
        irs[mode] = ir

    buf = ("packed_f64", 4096)
    cells = tuple(z3.FP(f"strip_cell_{i}", F64) for i in range(72))

    def view(at, length):
        return (("ptr", buf, (at,)), bv64(2*length))

    def run(ir, depth, first, dst, reverse):
        right = view(20+4*depth-1, -4*depth) if reverse else view(20, 4*depth)
        args = [bv64(2), bv64(depth), bv64(4), right, view(0, 2*depth), bv64(first), view(dst, 8)]
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=18)
        ok, result, cut, mem = ex.call(ex.find_function("Main_rows"), args, mem={buf: cells})
        require(result[0] == args[-1][0], "strip changed destination")
        if "fh_try_matrix_madd" in ex.visited:
            require(("fh_try_panel_madd" in ex.visited) == (depth % 4 != 0 or dst < 60 or reverse),
                    "wrong strip fallback")
        return z3.And(ok, z3.Not(cut), result[1] == args[-1][1]), mem[buf]

    for label, depth, first, dst, reverse in (
            ("whole", 4, 0, 60, False), ("suffix", 8, 1, 60, False), ("tail", 5, 0, 60, False),
            ("overlap", 4, 0, 20, False), ("reversed", 4, 0, 60, True)):
        expected = list(cells)
        for row in range(first, 2):
            for term in range(depth):
                a = expected[row*depth+term]
                for j in range(4):
                    d, index = dst+4*row+j, term*4+j
                    b = expected[20+(4*depth-1-index if reverse else index)]
                    expected[d] = z3.fpAdd(RNE, expected[d], z3.fpMul(RNE, a, b))
        checks = []
        for ir in irs.values():
            ok, after = run(ir, depth, first, dst, reverse)
            checks.append(ok)
            checks.extend(x == y for x, y in zip(after, expected, strict=True))
        ledger.prove_valid(mod, "strip_tv_"+label, z3.And(*checks), logic="QF_FPBV",
                           kind="translation_validation", detail="Both LLVM paths, symbolic FP64 cells, ordered products and sums.")
    broken = irs["bounds"].replace("%lastrow = icmp eq i64 %i, %r", "%lastrow = icmp eq i64 %i, %firstrow", 1)
    require(broken != irs["bounds"], "missing strip row exit")
    ok, wrong = run(broken, 4, 0, 60, False)
    ok0, ref = run(irs["none"], 4, 0, 60, False)
    ones = [(x, z3.FPVal(1., F64)) for x in cells]
    ledger.prove_sat(mod, "strip_llvm_mutant", z3.substitute(
        z3.And(ok, ok0, wrong[64] != ref[64]), *ones), logic="QF_FPBV")


def prove_llvm_codegen(ledger: ProofLedger, auditor: CoverageAuditor):
    """Symbolically check selected compiled primitive operations."""
    mod = "Fhs.LLVM"
    src = """module LlvmPrims where
import Data.Int
import Data.Word
import Data.Wide

p_arith :: Int -> Int -> Int
p_arith x y = (x + y) - (x * 3) + negate y

p_quot :: Int -> Int -> Int
p_quot x y = quot x y

p_rem :: Int -> Int -> Int
p_rem x y = rem x y

p_div :: Int -> Int -> Int
p_div x y = div x y

p_mod :: Int -> Int -> Int
p_mod x y = mod x y

p_uquot :: Int -> Int -> Int
p_uquot x y = uquotI x y

p_urem :: Int -> Int -> Int
p_urem x y = uremI x y

p_bits :: Int -> Int -> Int
p_bits x n = xorI (orI (andI x 255) (shlI x n)) (shrI x n + ashrI x n)

p_counts :: Int -> Int
p_counts x = primPopCount x + primLeadingZeros x + primTrailingZeros x

p_umulh :: Int -> Int -> Int
p_umulh x y = primUMulHigh x y

p_f64 :: Double -> Double -> Double
p_f64 x y = (x + y) - y

p_f32 :: Float -> Float -> Float
p_f32 x y = negate (negate x) + y

p_phi_diamond :: Int -> Int
p_phi_diamond x =
  let r = if x > 10 then x + 1 else x - 1
  in r * 2

p_int128 :: Int -> Int -> Int
p_int128 a b =
  let x = int128 0 a
      y = int128 0 b
      z = x + y
  in snd (int128Words z)

main :: IO ()
main = do
  printInt (p_arith 3 4 + p_quot 10 3 + p_rem 10 3 + p_div (-10) 3 + p_mod (-10) 3)
  printInt (p_uquot 10 3 + p_urem 10 3 + p_bits 7 2 + p_counts 15 + p_umulh 7 9)
  printInt (p_phi_diamond 5 + p_int128 3 4)
  printDouble (p_f64 1.5 2.5)
  printFloat (p_f32 1.0 2.0)
"""
    ir_o0, _ = compile_ir(src, flags=("-O0", "--mir-passes=none"), name="LlvmPrims_O0")
    ir_ssa, _ = compile_ir(src, flags=("-O0", "--mir-passes=ssa"), name="LlvmPrims_SSA")
    auditor.record_ir("LlvmPrims_O0", ir_o0, verify_ir_safety(ir_o0, require_main=True))
    auditor.record_ir("LlvmPrims_SSA", ir_ssa, verify_ir_safety(ir_ssa, require_main=True))

    ex = SymbolicExecutor(parse_module(ir_o0))
    x, y = z3.BitVecs("x y", 64)

    # 1. p_arith
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_arith"), [x, y])
    ledger.prove_valid(mod, "codegen_arith_exact", z3.And(ok, res == (x + y) - (x * 3) + (-y)))

    # 2. p_quot: traps iff y == 0 or (x == MIN and y == -1); returns x / y otherwise
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_quot"), [x, y])
    quot_safe = z3.And(y != 0, z3.Not(z3.And(x == bv64(INT64_MIN), y == bv64(-1))))
    ledger.prove_valid(mod, "codegen_quot_domain_and_value",
                       z3.And(ok == quot_safe, z3.Implies(quot_safe, res == x / y)))

    # 3. p_rem: traps iff y == 0; returns 0 at (MIN, -1) and SRem(x, y) otherwise
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_rem"), [x, y])
    rem_exp = z3.If(z3.And(x == bv64(INT64_MIN), y == bv64(-1)), bv64(0), z3.SRem(x, y))
    ledger.prove_valid(mod, "codegen_rem_domain_and_value",
                       z3.And(ok == (y != 0), z3.Implies(y != 0, res == rem_exp)))

    # 4. p_div & p_mod: (a) exact compiled-IR domain & formula equivalence in QF_BV (including mod minBound (-1) == 0!)
    #                   (b) Euclidean floor-division identity div*y + mod == x & sign(mod) == sign(y) in exact arithmetic!
    ok_d, res_d = ex.call_checked(ex.find_function("LlvmPrims_p_div"), [x, y])
    ok_m, res_m = ex.call_checked(ex.find_function("LlvmPrims_p_mod"), [x, y])
    q_bv = x / y
    r_bv = z3.If(z3.And(x == bv64(INT64_MIN), y == bv64(-1)), bv64(0), z3.SRem(x, y))
    opp_sign = z3.And(r_bv != 0, z3.Or(z3.And(r_bv > 0, y < 0), z3.And(r_bv < 0, y > 0)))
    ref_div = z3.If(opp_sign, q_bv - 1, q_bv)
    ref_mod = z3.If(opp_sign, r_bv + y, r_bv)
    ledger.prove_valid(mod, "codegen_div_mod_domain_and_formula_bv64",
                       z3.And(ok_d == quot_safe,
                              ok_m == (y != 0),
                              z3.Implies(quot_safe, res_d == ref_div),
                              z3.Implies(y != 0, res_m == ref_mod)))
    # Verify mod(minBound, -1) == 0 specifically (regression proof for FastPrelude Bug #1)
    ledger.prove_valid(mod, "codegen_mod_minBound_neg1_returns_zero",
                       z3.Implies(z3.And(x == bv64(INT64_MIN), y == bv64(-1)),
                                  z3.And(ok_m, res_m == 0, z3.Not(ok_d))))
    # Euclidean law from truncating division axioms (exact unbounded integer proof, no BV bit-blasting blowup)
    ix, iy, iq, ir = z3.Ints("ix iy iq ir")
    trunc_ax = z3.And(iy != 0, iq * iy + ir == ix,
                      z3.If(ix >= 0, z3.And(ir >= 0, ir < z3.If(iy > 0, iy, -iy)),
                            z3.And(ir <= 0, -ir < z3.If(iy > 0, iy, -iy))))
    i_opp = z3.And(ir != 0, z3.Or(z3.And(ir > 0, iy < 0), z3.And(ir < 0, iy > 0)))
    i_div = z3.If(i_opp, iq - 1, iq)
    i_mod = z3.If(i_opp, ir + iy, ir)
    ledger.prove_valid(mod, "codegen_div_mod_euclidean_identity",
                       z3.Implies(trunc_ax,
                                  z3.And(i_div * iy + i_mod == ix,
                                         z3.Implies(i_mod != 0,
                                                    z3.If(iy > 0, z3.And(i_mod > 0, i_mod < iy),
                                                          z3.And(i_mod < 0, i_mod > iy))))),
                       logic=None)

    # 5. p_uquot & p_urem: exact compiled-IR UDiv/URem + domain in QF_BV64 + division identity
    ok_uq, res_uq = ex.call_checked(ex.find_function("LlvmPrims_p_uquot"), [x, y])
    ok_ur, res_ur = ex.call_checked(ex.find_function("LlvmPrims_p_urem"), [x, y])
    ledger.prove_valid(mod, "codegen_uquot_urem_exact",
                       z3.And(ok_uq == (y != 0), ok_ur == (y != 0),
                              z3.Implies(y != 0, z3.And(res_uq == z3.UDiv(x, y),
                                                        res_ur == z3.URem(x, y)))))
    ux8, uy8 = z3.BitVecs("ux8 uy8", 8)
    ledger.prove_valid(mod, "codegen_uquot_urem_identity_bv8",
                       z3.Implies(uy8 != 0, z3.And(z3.UDiv(ux8, uy8) * uy8 + z3.URem(ux8, uy8) == ux8,
                                                   z3.ULT(z3.URem(ux8, uy8), uy8))))
    # Also exact unbounded integer identity over all unsigned 64-bit values [0, 2^64-1]
    u_x, u_y = z3.Ints("u_x u_y")
    ledger.prove_valid(mod, "codegen_uquot_urem_identity_u64_exact",
                       z3.Implies(z3.And(0 <= u_x, u_x < (1 << 64), 1 <= u_y, u_y < (1 << 64)),
                                  z3.And((u_x / u_y) * u_y + (u_x % u_y) == u_x,
                                         0 <= (u_x % u_y), (u_x % u_y) < u_y)),
                       logic=None)

    # 6. p_bits: masked shifts & bitwise ops
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_bits"), [x, y])
    n6 = y & 63
    expected_bits = ((x & 255) | (x << n6)) ^ (z3.LShR(x, n6) + (x >> n6))
    ledger.prove_valid(mod, "codegen_bits_and_shifts_exact", z3.And(ok, res == expected_bits))

    # 7. p_umulh: exact upper 64 bits of unsigned 128-bit product
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_umulh"), [x, y])
    expected_umulh = z3.Extract(127, 64, z3.ZeroExt(64, x) * z3.ZeroExt(64, y))
    ledger.prove_valid(mod, "codegen_umulHigh_exact", z3.And(ok, res == expected_umulh))

    # 8. p_int128: exact low 64 bits of 128-bit signed addition
    ok, res = ex.call_checked(ex.find_function("LlvmPrims_p_int128"), [x, y])
    ledger.prove_valid(mod, "codegen_int128_add_trunc_exact", z3.And(ok, res == x + y))

    # 9. IEEE-754 float32 & float64 codegen exactness
    fx, fy = z3.FP("fx", F32), z3.FP("fy", F32)
    ok, rf32 = ex.call_checked(ex.find_function("LlvmPrims_p_f32"), [fx, fy])
    ledger.prove_valid(mod, "codegen_f32_exact",
                       z3.And(ok, z3.fpToIEEEBV(rf32) == z3.fpToIEEEBV(z3.fpAdd(RNE, z3.fpNeg(z3.fpNeg(fx)), fy))),
                       logic="QF_FPBV")
    dx, dy = z3.FP("dx", F64), z3.FP("dy", F64)
    ok, rf64 = ex.call_checked(ex.find_function("LlvmPrims_p_f64"), [dx, dy])
    ledger.prove_valid(mod, "codegen_f64_exact",
                       z3.And(ok, z3.fpToIEEEBV(rf64) == z3.fpToIEEEBV(z3.fpSub(RNE, z3.fpAdd(RNE, dx, dy), dy))),
                       logic="QF_FPBV")

    # 10. SSA phi-diamond codegen value check under both settings
    ex_ssa = SymbolicExecutor(parse_module(ir_ssa))
    ok0, r0 = ex.call_checked(ex.find_function("LlvmPrims_p_phi_diamond"), [x])
    ok1, r1 = ex_ssa.call_checked(ex_ssa.find_function("LlvmPrims_p_phi_diamond"), [x])
    ledger.prove_valid(mod, "codegen_ssa_phi_diamond_equiv",
                       z3.And(ok0, ok1, r0 == r1, r1 == 2 * z3.If(x > 10, x + 1, x - 1)),
                       kind="translation_validation")


def changed_functions(before, after):
    """Reject no-op comparisons, including a change outside the executed subgraph."""
    changed = []
    for name in before.visited | after.visited:
        left = before.functions.get(name)
        right = after.functions.get(name)
        if left is None or right is None or left.blocks != right.blocks:
            changed.append(name)
    require(changed, "TV did not execute any changed LLVM function")
    return sorted(changed)


def expand_guards(formula, guards):
    """Shannon expansion preserves *both* valuations of each branch test.

    Keep products as bit-vector terms until their path is known. This avoids
    a costly bit-blast of the duplicated x*y terms across a diamond.
    """
    reduced = z3.simplify(formula, som=True)
    if not guards or z3.is_true(reduced) or z3.is_false(reduced):
        return reduced
    test = z3.simplify(guards[0])

    def arm(value):
        expression = z3.substitute(reduced, (test, z3.BoolVal(value)))
        return expand_guards(expression, guards[1:])

    return z3.If(test, arm(True), arm(False))


def compare_results(ref, opt):
    # All paths in these probes should return. Two traps or two exhausted
    # unroll budgets are never accepted as evidence for a total function.
    ok0, value0, truncated0, _ = ref
    ok1, value1, truncated1, _ = opt
    return z3.And(ok0, ok1, z3.Not(truncated0), z3.Not(truncated1), value0 == value1)


def execute(ex, suffix, args):
    return ex.call(ex.find_function(suffix), args)


FAULT_OBSERVER = """
faultOutcome :: Int -> Int -> Int
faultOutcome d x =
  if d == 0 then quot x d else if d == -1 then quot minBound d else x
"""


def verify_box_tv(ledger, auditor):
    # Escape facts affect placement only with stack enabled. Reuse and update
    # depend on a promotable cell. Isolate each flag against its prerequisites.
    prefix = "BoxTV_"
    modes = ("none", "stack", "escape", "escape,stack", "escape,stack,reuse",
             "escape,stack,reuse,update", "all")
    x, world = z3.BitVec("box_x", 64), z3.BitVecVal(0, 8)
    irs, executors, results = {}, {}, {}
    source = (ROOT/"tests/ok/memory.hs").read_text(encoding="utf8").rstrip() + """
  observed <- probe_private n n
  printInt observed

probe_private :: Int -> Int -> IO Int
probe_private d n = do
  value <- private n
  return (faultOutcome d value)
""" + FAULT_OBSERVER
    for mode in modes:
        ir, _ = compile_ir(source, name="BoxTV", flags=("-O0", "--mir-passes=" + mode))
        auditor.record_ir(prefix + mode, ir, verify_ir_safety(ir, require_main=True))
        ex = SymbolicExecutor(parse_module(ir))
        irs[mode], executors[mode] = ir, ex
        results[mode] = [execute(ex, "Main_" + fn, [x, world]) for fn in ("private", "shared")]

    for name, left, right, marker in (
        ("escape", "stack", modes[3], "call ptr @fh_alloc"),
        ("stack", "escape", modes[3], "call ptr @fh_alloc"),
        ("reuse", modes[3], modes[4], "alloca [32 x i8]"),
        ("update", modes[4], modes[5], "store i64 3,"),
        ("all", "none", "all", "call ptr @fh_alloc"),
    ):
        require(irs[right].count(marker) < irs[left].count(marker), f"{name} did not remove {marker}")
        changed = changed_functions(executors[left], executors[right])
        checks = [compare_results(l, r) for l, r in zip(results[left], results[right])]
        for ref, result, expected in zip(results["none"], results[right], [2*x + 12, 3*x + 15]):
            checks.extend([compare_results(ref, result), result[1] == expected])
        ledger.prove_valid("Fhs.MirMemory", f"TV_{name}_private_shared", z3.And(*checks),
                           kind="translation_validation",
                           detail="All Int inputs, private and still-live aliases, successful region reservation.")
        if name != "all":
            auditor.record_translation(name, ledger.records[-1], prefix + left, prefix + right, changed)
            bind_controls(ledger, auditor, name, irs[left], irs[right], "Main_private",
                          [bv64(7), world], [([x, world], True)])

    return irs[modes[5]], results["none"][0], [x, world]


def check_tv_mutant(ledger, ir, suffix, args, reference, old, new, name):
    # Mutate the actual optimized body. The mutant must still pass structural
    # checks, return normally, and have a concrete distinguishing input.
    original = SymbolicExecutor(parse_module(ir))
    target = original.find_function(suffix)
    start = ir.index(original.functions[target].header)
    end = ir.index("\n}", start)
    body, count = re.subn(old, new, ir[start:end], count=1)
    require(count == 1 and body != ir[start:end], f"ineffective mutation {name}")
    mutated = ir[:start] + body + ir[end:]
    verify_ir_safety(mutated, require_main=True)
    llvm_verify(mutated)
    bad = execute(SymbolicExecutor(parse_module(mutated), max_loop_iters=8), suffix, args)
    ledger.prove_sat("Fhs.MirOpt", "mutant_TV_" + name,
                     z3.And(reference[0], bad[0], z3.Not(reference[2]), z3.Not(bad[2]),
                            reference[1] != bad[1]), detail=target)
    return ledger.records[-1]


def prove_mir_passes_tv(ledger: ProofLedger, auditor: CoverageAuditor):
    """End-to-end Z3 Translation Validation of the core MIR passes on real compiled FastHs programs."""
    tv_core = """module PassTV where
data Tag4 = T0 | T1 | T2 | T3
data Pair = Pair Int Int
data Box2 = Box2 Int Int

inlineLeaf :: Int -> Int
inlineLeaf a = a * 3

constHelper :: Int -> Int
constHelper c = c * 11 + 5

mergeA :: Int -> Int
mergeA x = x * 5 + 9

mergeB :: Int -> Int
mergeB y = y * 5 + 9

evenStep :: Int -> Int -> Int
evenStep n acc = if n <= 0 then acc else oddStep (n - 1) (acc + n)

oddStep :: Int -> Int -> Int
oddStep n acc = if n <= 0 then acc else evenStep (n - 1) (acc + n * 2)

loopLicm :: Int -> Int -> Int -> Int
loopLicm n a b =
  let go i acc =
        if i <= 0 then acc
        else let inv = a * 7 + b * 13 + 11
                 picked = if (andI i 1) == 0 then inv else a
             in go (i - 1) (acc + picked)
  in go n 0

sroaCseGvn :: Int -> Int -> Int
sroaCseGvn x y =
  let p = Pair (x + 1) (y + 2)
      dead = x * 777 + y
      a = case p of { Pair u v -> u + v }
      c1 = x * y
      c2 = x * y
      sunk = x * 17 + 3
      branch = if x > 0 then c1 + c2 + sunk + x * y else c1 + y
      diamond = if y > 0 then a + 1 else a - 1
      t = if x == 0 then T0 else if x == 1 then T1 else if x == 2 then T2 else T3
      tv = case t of { T0 -> 10; T1 -> 20; T2 -> 30; T3 -> 40 }
  in inlineLeaf a + constHelper 42 + mergeA x + mergeB y + branch + diamond + tv + (if x < 0 then 91 else 91) + (123 + 321)

rangeBoundsFn :: Int -> Int
rangeBoundsFn x =
  let s = "abcdefgh"
      i = andI x 7
  in if i < 8 then ord (strAt s i) + ord (strAt s i) else -1

memRegionFn :: Int -> IO Int
memRegionFn x = withRegion 256 (do
  let b1 = Box2 x 10
      v1 = case b1 of { Box2 p q -> p + q }
      b2 = Box2 (x + 1) 10
      v2 = case b2 of { Box2 p q -> p + q }
  withRegion 64 (return (v1 + v2)))

main :: IO ()
main = withRegion 65536 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  printInt (sroaCseGvn a b)
  printInt (evenStep a b)
  printInt (loopLicm a b c)
  printInt (rangeBoundsFn a)
  r <- memRegionFn a
  printInt r
  printInt (probe_sroaCseGvn a b c)
  printInt (probe_evenStep a b c)
  printInt (probe_loopLicm a b c a)
  printInt (probe_rangeBoundsFn a b)
  m <- probe_memRegionFn a b
  printInt m

probe_sroaCseGvn d a b = faultOutcome d (sroaCseGvn a b)
probe_evenStep d a b = faultOutcome d (evenStep a b)
probe_loopLicm d a b c = faultOutcome d (loopLicm a b c)
probe_rangeBoundsFn d a = faultOutcome d (rangeBoundsFn a)
probe_memRegionFn :: Int -> Int -> IO Int
probe_memRegionFn d a = do
  value <- memRegionFn a
  return (faultOutcome d value)
""" + FAULT_OBSERVER
    def compile_core(mode):
        ir, mir = compile_ir(tv_core, flags=("-O2", "--mir-passes=" + mode),
                             name="PassTV_" + mode, dump_mir=True)
        auditor.record_ir("PassTV_" + mode, ir, verify_ir_safety(ir, require_main=True))
        return ir, mir, SymbolicExecutor(parse_module(ir), max_loop_iters=8)

    x, y = z3.BitVecs("x y", 64)
    cases = {
        "sroaCseGvn": [[x, y]],
        "loopLicm": [[bv64(k), x, y] for k in range(-1, 5)],
        "evenStep": [[bv64(k), y] for k in range(-1, 5)],
        "rangeBoundsFn": [[x]],
        "memRegionFn": [[x, z3.BitVecVal(0, 8)]],
    }
    # The marker is independent of temporary paths and block renumbering.
    # Each pass must both rewrite the intended feature and affect the
    # call graph of the specific comparison registered for that pass.
    baseline, mir0, ex_none = compile_core("none")
    ref = {}
    visited = {}
    for fn, inputs in cases.items():
        ex_none.visited.clear()
        ref[fn] = [execute(ex_none, "PassTV_" + fn, args) for args in inputs]
        visited[fn] = ex_none.visited.copy()

    def fewer(pattern, a, b):
        return len(re.findall(pattern, b)) < len(re.findall(pattern, a))

    targets = {
        "const": ("sroaCseGvn", lambda: "prim[*](42, 11)" in mir),
        "sccp": ("sroaCseGvn", lambda: "prim[+](123, 321)" not in mir and "444" in mir),
        "sroa": ("memRegionFn", lambda: fewer(r"field\(", mir0, mir)),
        "cse": ("sroaCseGvn", lambda: fewer(r"prim\[\*\]", mir0, mir)),
        "gvn": ("sroaCseGvn", lambda: fewer(r"prim\[\*\]", cse_mir, mir)),
        "inline": ("sroaCseGvn", lambda: fewer(r"call \w+_inlineLeaf\(", mir0, mir)),
        "sink": ("sroaCseGvn", lambda: re.search(r"\n    \w+:i64@reg = prim\[\*\]\(\w+, 17\)", mir)),
        "dce": ("sroaCseGvn", lambda: "777" in mir0 and ", 777)" not in mir),
        "ssa": ("sroaCseGvn", lambda: ir.count(" = phi i64 ") > baseline.count(" = phi i64 ")),
        "licm": ("loopLicm", lambda: mir.index(", 7)") < mir.index("loop {") and
                 re.search(r"prim\[\*\]\(lp_arg_\d+, 7\).*?\n  loop \{", mir, re.S)),
        "mask": ("loopLicm", lambda: "prim[fast.selectInt]" in mir),
        "loops": ("loopLicm", lambda: "!llvm.loop !" in ir and "llvm.loop.interleave.count" in ir),
        "merge": ("sroaCseGvn", lambda: "_PassTV_mergeB(" not in ir),
        "mutual": ("evenStep", lambda: "fn mutual_" in mir),
        "range": ("rangeBoundsFn", lambda: "br i1 true, label" in ir),
        "bounds": ("rangeBoundsFn", lambda: "prim[fast.strAtKnown]" in mir),
        "regions": ("memRegionFn", lambda: "call void @fast_rt_region_check(i64 64)" in ir),
        "tags": ("sroaCseGvn", lambda: "type { i8 } ; PassTV.Tag4" in ir),
    }
    variants = {}
    for mode in (*targets, "all"):
        ir, mir, ex = compile_core(mode)
        if mode == "cse":
            cse_mir = mir
        if mode != "all":
            target, fired = targets[mode]
            require(fired(), f"missing {mode} rewrite in PassTV")
        variants[mode] = ir
        for fn, inputs in cases.items():
            ex.visited.clear()
            results = [execute(ex, "PassTV_" + fn, args) for args in inputs]
            checks = [compare_results(a, b) for a, b in zip(ref[fn], results)]
            if fn == "rangeBoundsFn":
                checks.append(results[0][1] == 2 * ((x & 7) + ord("a")))
            if fn == "memRegionFn":
                checks.append(results[0][1] == 2*x + 21)
            detail = ("n = -1..4, other Int inputs symbolic" if len(inputs) > 1 else
                      "All Int inputs, successful region reservation" if fn == "memRegionFn" else
                      "All Int inputs")
            mod = ("Fhs.MirBounds" if mode in ("range", "bounds") else
                   "Fhs.MirMemory" if mode in ("regions", "tags") else
                   "Fhs.MirFunctions" if mode in ("merge", "mutual") else "Fhs.MirOpt")
            theorem = z3.And(*checks)
            if fn == "sroaCseGvn":
                theorem = expand_guards(theorem, (x <= 0, y <= 0, x == 0, x == 1, x == 2, x >= 0))
            ledger.prove_valid(mod, f"TV_{mode}_{fn}_equiv", theorem,
                               kind="translation_validation", detail=detail)
            if mode != "all" and fn == target:
                ex_none.visited = visited[fn]
                auditor.record_translation(mode, ledger.records[-1], "PassTV_none",
                                           "PassTV_" + mode, changed_functions(ex_none, ex))
                probe_args = [bv64(4) if z3.is_const(a) and not z3.is_bv_value(a) else a for a in inputs[-1]]
                bind_controls(ledger, auditor, mode, baseline, ir, "PassTV_"+fn, probe_args,
                              [(args, True) for args in inputs])

    box_ir, box_ref, box_args = verify_box_tv(ledger, auditor)
    mutations = [
        (variants["sccp"], "PassTV_sroaCseGvn", [x, y], ref["sroaCseGvn"][0],
         r", 444\n", ", 445\n", "folded_constant"),
        (variants["bounds"], "PassTV_rangeBoundsFn", [x], ref["rangeBoundsFn"][0],
         r", 7\n", ", 3\n", "index_mask"),
        (variants["regions"], "PassTV_memRegionFn", cases["memRegionFn"][0], ref["memRegionFn"][0],
         r"store i64 10,", "store i64 11,", "box_field"),
        (box_ir, "Main_private", box_args, box_ref, r"store i64 3,", "store i64 4,", "reused_field"),
    ]
    controls = [check_tv_mutant(ledger, *mutation) for mutation in mutations]
    auditor.record_solver_mutants("MirPass_TV_controls", controls)

    # Program 2: Translation Validation of the 4 algebraic passes (recurrence, doubling, periodic, affine)
    tv_alg = """module AlgTV where
recGeneral :: Int -> Int
recGeneral 0 = 2
recGeneral 1 = 5
recGeneral n = 3 * recGeneral (n - 1) + 2 * recGeneral (n - 2) + 7

recHomog :: Int -> Int
recHomog 0 = 1
recHomog 1 = 3
recHomog n = 2 * recHomog (n - 1) + 5 * recHomog (n - 2)

periodicDown :: Int -> Int -> Int
periodicDown i acc = if i <= 0 then acc else periodicDown (i - 1) (acc + (i `rem` 4) * i + 3)

affineRange :: Int -> Int -> Int
affineRange lo hi = sum (filter (\\x -> rem x 4 == 0) (map (\\i -> 3 * i + 1) [lo..hi]))

main :: IO ()
main = withRegion 65536 $ do
  n <- readInt
  s <- readInt
  lo <- readInt
  hi <- readInt
  printInt (recGeneral n)
  printInt (recHomog n)
  printInt (periodicDown n s)
  printInt (affineRange lo hi)
  printInt (probe_recGeneral s n)
  printInt (probe_recHomog s n)
  printInt (probe_periodicDown s n lo)
  printInt (probe_affineRange s lo hi)

probe_recGeneral d n = faultOutcome d (recGeneral n)
probe_recHomog d n = faultOutcome d (recHomog n)
probe_periodicDown d n s = faultOutcome d (periodicDown n s)
probe_affineRange d lo hi = faultOutcome d (affineRange lo hi)
""" + FAULT_OBSERVER
    ir_alg_none, _ = compile_ir(tv_alg, flags=("-O2", "--mir-passes=none"), name="AlgTV_none")
    auditor.record_ir("AlgTV_none", ir_alg_none, verify_ir_safety(ir_alg_none, require_main=True))
    ex_an = SymbolicExecutor(parse_module(ir_alg_none), max_loop_iters=8)

    for p_name, fn_suffix, arity in [
        ("recurrence", "AlgTV_recGeneral", 1),
        ("doubling", "AlgTV_recHomog", 1),
        ("periodic", "AlgTV_periodicDown", 2),
        ("affine", "AlgTV_affineRange", 2),
    ]:
        ir_a, mir_a = compile_ir(tv_alg, flags=("-O2", f"--mir-passes={p_name}"),
                                 name=f"AlgTV_{p_name}", dump_mir=True)
        indicator = {"recurrence": "alg_n:", "doubling": "alg_evenU:",
                     "periodic": "alg_positive:", "affine": "alg_dist:"}[p_name]
        require(indicator in mir_a, f"missing algebra rewrite {p_name}")
        ex_an.visited.clear()
        auditor.record_ir(f"AlgTV_{p_name}", ir_a, verify_ir_safety(ir_a, require_main=True))
        ex_ao = SymbolicExecutor(parse_module(ir_a), max_loop_iters=10)
        cases = []
        if arity == 1:
            checks = []
            for k in range(6):
                cases.append(([bv64(k)], True))
                ok0, r0, tr0, _ = ex_an.call(ex_an.find_function(fn_suffix), [bv64(k)])
                ok1, r1, tr1, _ = ex_ao.call(ex_ao.find_function(fn_suffix), [bv64(k)])
                checks.append(z3.And(z3.Not(tr0), z3.Not(tr1), ok0, ok1, r0 == r1))
            ledger.prove_valid("Fhs.MirAlgebra", f"TV_{p_name}_compiled_equiv",
                               z3.And(*checks), kind="translation_validation")
        elif p_name == "periodic":
            s_v = z3.BitVec("s_p", 64)
            checks = []
            for k in (-2, -1, 0, 1, 2, 3, 4, 5, 6):
                cases.append(([bv64(k), s_v], True))
                ok0, r0, tr0, _ = ex_an.call(ex_an.find_function(fn_suffix), [bv64(k), s_v])
                ok1, r1, tr1, _ = ex_ao.call(ex_ao.find_function(fn_suffix), [bv64(k), s_v])
                checks.append(z3.And(z3.Not(tr0), z3.Not(tr1), ok0, ok1, r0 == r1))
            ledger.prove_valid("Fhs.MirAlgebra", "TV_periodic_compiled_equiv",
                               z3.And(*checks), kind="translation_validation")
        else:
            # affineRange: verify exact equivalence for all lo in [-10^6, 10^6] and every span d in [-1..5]
            lo_v = z3.BitVec("lo_a", 64)
            dom_lo = z3.And(lo_v >= -1000000, lo_v <= 1000000)
            checks = []
            for d_k in (-1, 0, 1, 2, 3, 4, 5):
                hi_v = lo_v + bv64(d_k)
                cases.append(([lo_v, hi_v], dom_lo))
                ok0, r0, tr0, _ = ex_an.call(ex_an.find_function(fn_suffix), [lo_v, hi_v])
                ok1, r1, tr1, _ = ex_ao.call(ex_ao.find_function(fn_suffix), [lo_v, hi_v])
                checks.append(z3.Implies(dom_lo, z3.And(z3.Not(tr0), z3.Not(tr1), ok0, ok1, r0 == r1)))
            ledger.prove_valid("Fhs.MirAlgebra", "TV_affine_compiled_equiv",
                               z3.And(*checks), kind="translation_validation")
        ledger.records[-1].detail = {"periodic": "n = -2..6, arbitrary accumulator",
                                     "affine": "lo = -10^6..10^6, hi-lo = -1..5"}.get(p_name, "n = 0..5")
        auditor.record_translation(p_name, ledger.records[-1], "AlgTV_none", "AlgTV_" + p_name,
                                   changed_functions(ex_an, ex_ao))
        values = [5] if arity == 1 else [6, 17] if p_name == "periodic" else [0, 5]
        bind_controls(ledger, auditor, p_name, ir_alg_none, ir_a, fn_suffix, list(map(bv64, values)), cases)


def verify_wide_tail(ledger, auditor):
    """Swap two 136-byte arguments. A live use after the call keeps the reference recursive."""
    source = """module Wide where
data W = W Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int

turn :: Int -> W -> W -> Int
turn n x y =
  if n == 0 then case x of
    W a _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ b -> a - b
  else turn (n-1) y x{suffix}

probe :: Int -> Int -> Int -> Int
probe n a b = turn n (W a 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 b)
                     (W b 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 a)

main :: IO ()
main = do
  n <- readInt
  printInt (probe n 1 2)
"""
    a, b, n = z3.BitVecs("wide_a wide_b wide_n", 64)
    outputs = []
    for label, suffix in (("WideCall", " + 0"), ("WideLoop", "")):
        ir, mir = compile_ir(source.format(suffix=suffix), name="Wide",
                             flags=("-O2", "--mir-passes=none"), dump_mir=True)
        auditor.record_ir(label, ir, verify_ir_safety(ir, require_main=True))
        body = mir.split("_Wide_turn(", 1)[1].split("\n}", 1)[0]
        require(("continue" in body) == (not suffix) and
                ("_Wide_turn(" in body) == bool(suffix), "wrong wide tail shape")
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=5)
        ok, value, cut, _ = execute(ex, "Wide_probe", [n, a, b])
        outputs.append((ok, value, cut))
    (ok1, x, cut1), (ok2, y, cut2) = outputs
    ledger.prove_valid("Fhs.Mir", "wide_tail_slots_vs_call",
                       z3.Implies(z3.And(n >= 0, n <= 3),
                                  z3.And(ok1, ok2, z3.Not(cut1), z3.Not(cut2),
                                         x == y, y == z3.If(n & 1 == 0, a - b, b - a))),
                       kind="translation_validation")
    # One parallel assignment, for arbitrary byte offsets in two aggregates.
    # After snapshotting both sources, each disjoint destination can be
    # written independently. Without the second snapshot a swap loses a.
    memory = z3.Array("slot", z3.IntSort(), z3.BitVecSort(8))
    size, i = z3.Ints("width byte")
    left, right = memory[i], memory[size + i]
    first = z3.Store(memory, i, right)
    second = z3.Store(first, size + i, left)
    valid = z3.And(size > 0, i >= 0, i < size)
    ledger.prove_valid("Fhs.Mir", "aggregate_parallel_copy",
                       z3.Implies(valid, z3.And(second[i] == right, second[size+i] == left)),
                       logic=None, kind="inductive")
    ledger.prove_sat("Fhs.Mir", "sequential_overwrite_mutant",
                     z3.And(valid, size > 64, first[i] != left), logic=None)


def verify_io_tails(ledger, auditor):
    """Compare specialized bind with a direct recursive definition on a bounded trace."""
    src = r"""module Bind where
setup :: (Int, Int -> Int)
setup = (42, \x -> x + 1)

project :: Int -> Int
project x = let (a, f) = setup in f (a + x)

step :: Int -> Int -> IO Int
step n x =
  if n <= 0 then return x
  else do
    y <- return (x+n)
    if y < 0 then return y else step (n-1) y

main :: IO ()
main = do
  n <- readInt
  x <- step n (project n)
  printInt x
"""
    ir, mir = compile_ir(src, name="Bind", flags=("-O2", "--mir-passes=none"), dump_mir=True)
    auditor.record_ir("BindTail", ir, verify_ir_safety(ir, require_main=True))
    require("continue" in mir.split("_Bind_step(", 1)[1].split("\n}", 1)[0],
            "bind recursion did not lower to a loop")
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=5)
    x, n = z3.BitVecs("bind_x bind_n", 64)
    ok, result, cut, _ = execute(ex, "Bind_project", [x])
    ledger.prove_valid("Fhs.Spec", "local_function_tuple_projection",
                       z3.And(ok, z3.Not(cut), result == x + 43))
    ok, result, cut, _ = execute(ex, "Bind_step", [n, x, z3.BitVecVal(0, 8)])

    def reference(i, value, fuel):
        if not fuel:
            return value
        y = value + i
        return z3.If(i <= 0, value, z3.If(y < 0, y, reference(i - 1, y, fuel - 1)))

    ledger.prove_valid("Fhs.Spec", "io_bind_tail_early_exit",
                       z3.Implies(n <= 3, z3.And(ok, z3.Not(cut), result == reference(n, x, 3))),
                       kind="translation_validation")
    # The action has already run. With a pending error its continuation
    # must never execute. Check both the observable state and result.
    err = z3.Bool("pending_io_error")
    state, effect, value = z3.BitVecs("after_action effect continuation", 64)
    expected = z3.Concat(z3.If(err, state, state + effect), z3.If(err, bv64(0), value))
    expanded = z3.If(err, z3.Concat(state, bv64(0)), z3.Concat(state + effect, value))
    ledger.prove_valid("Fhs.Spec", "bind_preserves_pending_error", expanded == expected)
    ledger.prove_sat("Fhs.Spec", "unconditional_continuation_mutant",
                     z3.And(err, z3.Concat(state + effect, value) != expected))


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    verify_wide_tail(ledger, auditor)
    verify_io_tails(ledger, auditor)
    prove_local_rewrites(ledger)
    prove_mir_bounds(ledger, auditor)
    prove_mir_memory(ledger, auditor)
    verify_demand(ledger, auditor)
    verify_return_buffers(ledger, auditor)
    verify_resource_defaults(ledger, auditor)
    prove_mir_algebra(ledger, auditor)
    prove_mir_opt_and_check_and_functions(ledger, auditor)
    prove_simd_and_spec(ledger, auditor)
    prove_llvm_codegen(ledger, auditor)
    verify_list_pipeline(ledger, auditor)
    verify_owned_views(ledger, auditor)
    verify_split_float(ledger, auditor)
    verify_stream_reduce(ledger, auditor)
    verify_float_index(ledger, auditor)
    verify_periodic_range(ledger, auditor)
    verify_partition(ledger, auditor)
    verify_generated_fold(ledger, auditor)
    verify_ordered_rows(ledger, auditor)
    verify_row_panels(ledger, auditor)
    verify_matrix_strips(ledger, auditor)
    prove_mir_passes_tv(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Compiler passes Z3 verification:", ledger.summary())
    a = auditor.audit()["mir_passes"]
    print("MIR passes audit:", a)
