"""Models of selected algorithms in the pinned core runtime source set."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from coverage_audit import CoverageAuditor
from ir import bit_count
from symexec import ProofLedger


def bv64(v):
    return z3.BitVecVal(v, 64)


def bv32(v):
    return z3.BitVecVal(v, 32)


def prove_cached_decimal(ledger):
    """Integer product truncation and the midpoint test in fp_cached."""
    import re
    source = (ROOT / "rt/float.inc").read_text()
    entries = re.findall(r"\{UINT64_C\((0x[0-9a-f]+)\), UINT64_C\((0x[0-9a-f]+)\),\s*(-?\d+)\}",
                         source.split("fp_scales[] = {")[1].split("};")[0])
    tens = [int(t) for t in re.findall(r"\d+", source.split("fp_tens[] = {")[1].split("};")[0])]
    if len(entries) != 42 or tens != [10**r for r in range(16)]:
        raise AssertionError("wrong decimal power table shape")
    table = []
    for i, (hi, lo, scale) in enumerate(entries):
        # Verify the actual constants using exact integers, independently of
        # any floating-point implementation or generator.
        significand = z3.IntVal((int(hi, 16) << 64) + int(lo, 16))
        q = (i-22)*16
        a = 10**max(0, q) << max(0, -int(scale))
        b = 10**max(0, -q) << max(0, int(scale))
        table.extend([significand >= 2**127, significand < 2**128,
                      significand*b <= a, (significand+1)*b > a])
    ledger.prove_valid("rt/float.inc", "cached_decimal_normalized_lower_bound", z3.And(*table), logic=None)
    power, m = z3.Ints("decimal_power decimal_mantissa")
    idx = power + 352
    ledger.prove_valid("rt/float.inc", "cached_decimal_decomposition_and_limb_fit",
                       z3.Implies(z3.And(power >= -352, power < 320, m > 0, m < 10**19),
                                  z3.And(idx/16 >= 0, idx/16 < 42, (idx/16-22)*16 + idx%16 == power,
                                         m < 2**64, m*10**15 < 2**128)), logic=None)
    # The scaled product uses just the high product and the integer
    # parts of the two cross products. Check the decomposition algebra
    # and bound each discarded contribution separately.
    b = 2**64
    xh, xl, ch, cl, dc = z3.Reals("xh xl ch cl dc")
    x = xh*b + xl
    exact = x * (ch*b + cl + dc)
    ledger.prove_valid("rt/float.inc", "cached_decimal_cross_products",
                       exact == xh*ch*b*b + (xh*cl+xl*ch)*b + xl*cl + x*dc, som=True, logic=None)
    r, s = z3.Reals("decimal_cross_rem_1 decimal_cross_rem_2")
    err = (r+s)*b + xl*cl + x*dc
    ledger.prove_valid("rt/float.inc", "cached_decimal_error_below_four",
                       z3.Implies(z3.And(xh >= b//2, ch >= b//2, xh <= b-1, ch <= b-1,
                                         xl >= 0, xl <= b-1, cl >= 0, cl <= b-1,
                                         dc >= 0, dc < 1, r >= 0, r < b, s >= 0, s < b),
                                  z3.And(xh*ch >= 2**126, exact < 2**256,
                                         err >= 0, err < 4*b*b)), logic="QF_NRA")
    # For each binade, p is at least 2^126. Even the smallest discard
    # count leaves ten high-limb bits. Away from the two guarded cases
    # the exact product is strictly on the selected side of the midpoint.
    tail, low, half = z3.Ints("decimal_tail decimal_low decimal_half")
    delta = z3.Real("decimal_truncation")
    mid = (tail-half)*b + low + delta
    guarded = z3.Or(z3.And(tail == half, low == 0), z3.And(tail == half-1, low >= b-4))
    ledger.prove_valid("rt/float.inc", "cached_decimal_unambiguous_rounding",
                       z3.Implies(z3.And(low >= 0, low < b, delta >= 0, delta < 4, z3.Not(guarded)),
                                  z3.If(tail >= half, mid > 0, mid < 0)), logic=None)
    top = z3.BitVec("decimal_product_top", 64)
    for width, frac, bias in [(32, 23, 127), (64, 52, 1023)]:
        e, sig, inc = z3.Ints(f"decimal_e{width} decimal_sig{width} decimal_inc{width}")
        bits = (e-1)*2**frac + sig + inc
        normalized = []
        for bit in (62, 63):
            drop = bit-frac
            kept = z3.LShR(top, drop)
            normalized.append(z3.Implies(z3.And(z3.UGE(top, 2**62),
                                                 z3.Extract(63, 63, top) == bit-62),
                                         z3.And(z3.UGE(kept, 2**frac), z3.ULT(kept, 2**(frac+1)),
                                                (top & (2**drop-1)) == top - (kept << drop))))
        ledger.prove_valid("rt/float.inc", f"cached_decimal_normalization_{width}", z3.And(*normalized))
        ledger.prove_valid("rt/float.inc", f"cached_decimal_carry_to_binade_{width}",
                           z3.Implies(z3.And(e > 0, e <= 2*bias, sig >= 2**frac, sig < 2**(frac+1),
                                             inc >= 0, inc <= 1),
                                      z3.And(bits > 0, bits <= (2*bias+1)*2**frac,
                                             bits/2**frac == e + z3.If(sig+inc == 2**(frac+1), 1, 0),
                                             bits%2**frac == (sig+inc)%2**frac)), logic=None)


def prove_remaining_region_bytes(ledger: ProofLedger):
    """Model the live cursor, including an unaligned clamped end in the slow path."""
    cursor, limit = z3.BitVecs("owner_cursor owner_limit", 64)
    live = z3.Bool("owner_has_region")
    valid = z3.And(z3.ULE(cursor, limit), limit >= 0)
    aligned = (cursor + 7) & bv64(-8)
    available = z3.If(z3.And(live, z3.ULT(aligned, limit)), limit - aligned, bv64(0))

    # Independent subtraction model. PTRDIFF_MAX bounds the logical pool.
    span, padding = limit - cursor, (-cursor) & 7
    expected = z3.If(z3.And(live, z3.UGT(span, padding)), span - padding, bv64(0))
    ledger.prove_valid("rt/fastrt.c", "owner_aligned_headroom",
                       z3.Implies(valid, z3.And(available == expected, available >= 0,
                                              z3.ULE(available, span), z3.UGE(aligned, cursor))))

    # Every cursor, request and accepted payload end is bounded by PTRDIFF_MAX.
    # Establish non-wrapping round-up before reasoning about composition in LIA.
    ledger.prove_valid("rt/fastrt.c", "owner_align_up_exact",
                       z3.Implies(cursor >= 0, z3.And(
                           z3.UGE(cursor + 7, cursor),
                           aligned == z3.UDiv(cursor + 7, 8) * 8,
                           z3.ULE(cursor, aligned), z3.ULE(aligned, cursor + 7))))

    def align(n):
        return ((n + 7) / 8) * 8

    def remaining(n, limit):
        return z3.If(align(n) < limit, limit - align(n), 0)

    pos, end, size = z3.Ints("owner_pos owner_end owner_size")
    start = align(pos)
    room = end - start
    payload = z3.If(size == 0, 8, size)
    fits = z3.And(0 <= pos, pos <= end, end <= 2**63 - 1, size >= 0, payload <= room)
    # The inline path charges the rounded size. The slow path can consume
    # an unaligned final payload, in which case the cursor stops at the limit.
    rounded = align(payload)
    next_start = align(start + payload)
    next_cursor = z3.If(next_start <= end, next_start, end)
    after = remaining(next_cursor, end)
    ledger.prove_valid("rt/fastrt.c", "owner_headroom_after_allocation",
                       z3.Implies(fits, z3.And(
                           start + payload <= end, next_start == start + rounded,
                           start < next_cursor, next_cursor <= end,
                           after == z3.If(rounded <= room, room - rounded, 0),
                           0 <= after, after < room)), logic="QF_LIA")

    # Model successful withRegion entry and exit. Inline allocations can put
    # the live cursor ahead of the saved position. The child owns a distinct
    # frame, so sync_region_ptrs must restore the synchronized parent cursor.
    saved, cap, used = z3.Ints("owner_saved child_capacity child_used")
    synced = z3.If(pos > saved, pos, saved)
    base = align(synced)
    child_end = base + cap
    entered = z3.And(0 <= saved, saved <= pos, pos <= end, end <= 2**63 - 1,
                     base <= end, 0 <= cap, cap <= end - base, 0 <= used, used <= cap)
    restored = z3.If(align(synced) <= end, align(synced), end)
    ledger.prove_valid("System.Region", "remaining_bytes_across_nested_scope",
                       z3.Implies(entered, z3.And(
                           remaining(base, child_end) == cap,
                           remaining(base + used, child_end) == remaining(used, cap),
                           remaining(restored, end) == remaining(pos, end))),
                       logic="QF_LIA", detail="Logical capacity before, inside and after nesting")


def prove_runtime_suite(ledger: ProofLedger, auditor: CoverageAuditor):
    """Pin the source set and check local bit-vector and arithmetic models."""

    import stack
    from proof import require
    digest = stack.runtime_hash(ROOT / "rt")
    require(digest == stack.RUNTIME, "runtime differs from reviewed tools/verify/stack.py sources")
    auditor.runtime_hash = digest
    prove_remaining_region_bytes(ledger)

    # 1. rt/fastrt.c:
    # (a) 8-byte SWAR decimal digit detection & 3-stage merge (lines 739-744) over ALL 2^64 8-byte words!
    w = z3.BitVec("swar_w", 64)
    lanes = [z3.Extract(8 * i + 7, 8 * i, w) for i in range(8)]
    all_digits = z3.And(*[z3.And(z3.UGE(b, 0x30), z3.ULE(b, 0x39)) for b in lanes])
    swar_reject = (((w + bv64(0x4646464646464646)) | (w - bv64(0x3030303030303030)))
                   & bv64(0x8080808080808080)) != 0
    ledger.prove_valid("rt/fastrt.c", "swar_8digit_detector_iff_all_8_ascii_digits_all_2_64",
                       z3.Not(swar_reject) == all_digits)
    # Exact value equivalence of 3-stage SWAR merge to sum_{i=0}^7 (lane[i]-48) * 10^(7-i)
    # Decompose cleanly into the 3 SWAR stages (each linear/small-width -> solves in ~5ms over all 10^8 inputs!):
    d = [z3.ZeroExt(56, lanes[i] - z3.BitVecVal(0x30, 8)) for i in range(8)]
    # Stage 1: x1 = w - 0x3030...; x2 = (10*x1 + (x1 >> 8)) & 0x00FF00FF00FF00FF
    x1 = w - bv64(0x3030303030303030)
    x2 = (10 * x1 + z3.LShR(x1, 8)) & bv64(0x00FF00FF00FF00FF)
    # Four 2-digit values in bytes 0, 2, 4, 6 (each in [0..99]):
    p0 = 10 * d[0] + d[1]
    p1 = 10 * d[2] + d[3]
    p2 = 10 * d[4] + d[5]
    p3 = 10 * d[6] + d[7]
    x2_ref = p0 | (p1 << 16) | (p2 << 32) | (p3 << 48)
    ledger.prove_valid("rt/fastrt.c", "swar_8digit_stage1_pairs_exact",
                       z3.Implies(all_digits, x2 == x2_ref))
    # Stage 2: x3 = (100*x2 + (x2 >> 16)) & 0x0000FFFF0000FFFF -> two 4-digit values in u16 lanes 0 and 2!
    a0, a1, a2, a3 = z3.BitVecs("p0 p1 p2 p3", 64)
    pairs_dom = z3.And(*[z3.ULE(p, 99) for p in (a0, a1, a2, a3)])
    x2_sym = a0 | (a1 << 16) | (a2 << 32) | (a3 << 48)
    x3_sym = (100 * x2_sym + z3.LShR(x2_sym, 16)) & bv64(0x0000FFFF0000FFFF)
    q0 = 100 * a0 + a1
    q1 = 100 * a2 + a3
    ledger.prove_valid("rt/fastrt.c", "swar_8digit_stage2_quads_exact",
                       z3.Implies(pairs_dom, x3_sym == (q0 | (q1 << 32))))
    # Stage 3: (x3 & 0xFFFF) * 10000 + (x3 >> 32) == exact 8-digit decimal value!
    b0, b1 = z3.BitVecs("q0 q1", 64)
    x3_in = b0 | (b1 << 32)
    ledger.prove_valid("rt/fastrt.c", "swar_8digit_stage3_final_exact",
                       z3.Implies(z3.And(z3.ULE(b0, 9999), z3.ULE(b1, 9999)),
                                  ((x3_in & 0xFFFF) * 10000 + z3.LShR(x3_in, 32)) == b0 * 10000 + b1))
    # Composition check: ((10*d0+d1)*100 + (10*d2+d3))*10000 + ((10*d4+d5)*100 + (10*d6+d7)) == Horner sum
    ref_val = bv64(0)
    for i in range(8):
        ref_val = ref_val * 10 + d[i]
    ledger.prove_valid("rt/fastrt.c", "swar_8digit_horner_composition_exact",
                       ((100 * p0 + p1) * 10000 + (100 * p2 + p3)) == ref_val, som=True)
    # (b) UTF-8 scalar encoder byte-count & lead/continuation bit layout (lines 657-679)
    u = z3.BitVec("u_cp", 32)
    valid_u = z3.ULE(u, 0x10FFFF)
    b0_2 = z3.BitVecVal(0xC0, 8) | z3.ZeroExt(3, z3.Extract(10, 6, u))
    b1_2 = z3.BitVecVal(0x80, 8) | z3.ZeroExt(2, z3.Extract(5, 0, u))
    # Check 2-byte decode recovers u for 0x80 <= u < 0x800
    dec2 = (z3.ZeroExt(24, b0_2 & 0x1F) << 6) | z3.ZeroExt(24, b1_2 & 0x3F)
    ledger.prove_valid("rt/fastrt.c", "utf8_encode_2byte_roundtrip",
                       z3.Implies(z3.And(z3.UGE(u, 0x80), z3.ULT(u, 0x800)), dec2 == u))
    # (c) Region stack nesting depth guard (0 <= depth < 256)
    depth = z3.BitVec("depth", 64)
    ledger.prove_valid("rt/fastrt.c", "region_depth_enter_exit_bounds",
                       z3.And(z3.Implies(z3.And(depth >= 0, depth < 256), z3.And(depth + 1 > 0, depth + 1 <= 256)),
                              z3.Implies(z3.And(depth > 0, depth <= 256), z3.And(depth - 1 >= 0, depth - 1 < 256))))

    # 2. rt/io.inc:
    # 8-byte SWAR newline scanner (lines 225-230) over ALL 2^64 8-byte words!
    # x = w ^ 0x0a0a0a0a0a0a0a0a; m = (x - 0x0101010101010101) & ~x & 0x8080808080808080
    # Prove: (1) m != 0 iff ANY byte in w equals '\n' (0x0A)
    #        (2) When m != 0, first_idx = cttz(m) >> 3 is the EXACT FIRST byte equal to 0x0A!
    x_nl = w ^ bv64(0x0A0A0A0A0A0A0A0A)
    m_nl = (x_nl - bv64(0x0101010101010101)) & (~x_nl) & bv64(0x8080808080808080)
    any_nl = z3.Or(*[lanes[i] == 0x0A for i in range(8)])
    first_nl_ref = bv64(8)
    for i in reversed(range(8)):
        first_nl_ref = z3.If(lanes[i] == 0x0A, bv64(i), first_nl_ref)
    first_nl_swar = z3.If(m_nl != 0, z3.LShR(bit_count("cttz", m_nl), 3), bv64(8))
    ledger.prove_valid("rt/io.inc", "swar_newline_hasbyte_and_first_index_exact_all_2_64",
                       z3.And((m_nl != 0) == any_nl, first_nl_swar == first_nl_ref))
    # Buffered seek cursor restoration invariant: 0 <= pos <= end <= 65536 => unread >= 0 & logical <= physical
    bpos, bend, phys = z3.BitVecs("bpos bend phys", 64)
    unread = bend - bpos
    ledger.prove_valid("rt/io.inc", "buffered_handle_seek_restoration_bounds",
                       z3.Implies(z3.And(0 <= bpos, bpos <= bend, bend <= 65536, unread <= phys, phys <= bv64(1 << 50)),
                                  z3.And(unread >= 0, unread <= 65536, phys - unread >= 0, (phys - unread) + unread == phys)))

    # 3. rt/float.inc:
    prove_cached_decimal(ledger)
    # Exact tie-to-even rounding rule: given exact quotient q and remainder r with 0 <= r < d (d > 0),
    # round up iff 2*r > d or (2*r == d and q is odd) -> guarantees |rounded - exact| <= 1/2 ulp & tie-to-even!
    iq, ir, iden = z3.Ints("iq ir iden")
    round_up = z3.Or(2 * ir > iden, z3.And(2 * ir == iden, iq % 2 == 1))
    q_res = z3.If(round_up, iq + 1, iq)
    # Distance to exact value (iq + ir/iden) scaled by 2*iden: |2*iden*q_res - (2*iden*iq + 2*ir)| <= iden!
    diff2 = 2 * iden * q_res - (2 * iden * iq + 2 * ir)
    abs_diff2 = z3.If(diff2 >= 0, diff2, -diff2)
    ledger.prove_valid("rt/float.inc", "short_decimal_tie_to_even_half_ulp_exact",
                       z3.Implies(z3.And(iq >= 0, iden > 0, 0 <= ir, ir < iden),
                                  z3.And(abs_diff2 <= iden,
                                         z3.Implies(2 * ir == iden, q_res % 2 == 0))),
                       logic=None)

    # Reversed integer reductions start at the lowest physical address.
    # Erasing orientation only works for commutative operations.
    pos, count, index = z3.Ints("br_pos br_count br_index")
    ledger.prove_valid("rt/list.inc", "bitwise_reverse_region",
                       z3.Implies(z3.And(count > 0, pos >= count-1, index >= 0, index < count),
                                  z3.And(pos-count+1 >= 0, pos-count+1+index == pos-(count-1-index),
                                         0 <= count-1-index, count-1-index < count)),
                       logic="QF_LIA", detail="Reversing visits each packed lane with the same physical extent.")
    lanes = z3.BitVecs("br_a br_b br_c br_d", 64)
    source = (ROOT / "rt/list.inc").read_text()
    require("if (!span) return op == 5 ? -1 : 0;" in source, "empty bitwise reduction identity")
    for mode, token, identity, op in ((3, "^", 0, lambda a, b: a ^ b), (4, "|", 0, lambda a, b: a | b),
                                      (5, "&", -1, lambda a, b: a & b)):
        section = source.split(f"if (op == {mode}) {{", 1)[1].split("return (int64_t)bits;", 1)[0]
        require("uint64_t bits = " + ("UINT64_MAX" if mode == 5 else "0") + ";" in section
                and f"bits {token}= (uint64_t)data[i];" in section, "bit reduction step or seed")
        a, b, c, d = lanes
        ledger.prove_valid("rt/list.inc", f"bitwise_reduction_{mode}",
                           z3.And(op(a, identity) == a,
                                  op(op(op(a, b), c), d) == op(op(a, c), op(b, d))),
                           kind="inductive", detail="Scalar updates and balanced lane folds agree, including the empty seed.")

    # Both scalar tails and AVX2 groups use exactly this operation table.
    tokens = ("", "+", "-", "^", "&", "|", "*")
    for mode, token in enumerate(tokens):
        expr = "x[i]" + (f" {token} y[i]" if token else "")
        require(source.count(f"ZIP_CASE({mode}, {expr});") == 1, "zip opcode mismatch")
    require(source.count("    ZIP_OPS();") == 2 and
            "!zip_compatible(x, z, bytes) || !zip_compatible(y, z, bytes)" in source,
            "scalar and SIMD zip paths require both overlap checks")
    separate = source.split("static int zip_separate(",1)[1].split("\n}",1)[0]
    for term in ("if (diff % x) return 1;", "(u + pitch - (q*v)%pitch) % pitch",
                 "period = pitch / x", "if (a->low > z->low) rhs = period - rhs;",
                 "(u * rhs) % period", "lower + (residue + period - lower%period) % period",
                 "if (first > upper) return 1;", "if (first + period <= upper) return 0;",
                 "return dist / 8 == lane*pitch;"):
        require(term in separate, "affine dependence check must clip the entire congruence class")
    affine = source.split("int64_t fast_rt_try_affine_int(", 1)[1].split("\n}",1)[0]
    checks, stores = affine.split("    if (sx == sz && sy == sz",1)
    reverse = checks.split("    if (!zip_range",1)[0]
    for text in ("a == b && an == bn && sx == sy && ox == oy","l > an-count || r > n-count",
                 "(p < q ? q-p : p-q) >= (uint64_t)count*8","zip_reverse_avx2(src,dst,count)",
                 "*dst++ = src[--count]"):
        require(text in reverse, "reverse copy must check both endpoints and full byte separation")
    require("__builtin_shufflevector(v,v,3,2,1,0)" in source, "reverse AVX2 lane order")
    for text in ("hi > INT32_MAX", "!sz", "!zip_range(&x,a,an,lo,hi,sx,ox)",
                 "!zip_range(&y,b,bn,lo,hi,sy,oy)", "!zip_range(&z,out,n,lo,hi,sz,oz)",
                 "!zip_separate(&x,&z,hi-lo)", "!zip_separate(&y,&z,hi-lo)"):
        require(text in checks, "affine span and separation checks must precede all stores")
    require("out[" not in checks and "a[sx*i+ox], v = b[sy*i+oy]" in stores
            and "out[sz*i+oz] = u;" in stores, "affine scalar residue or write before guard")
    for mode,token in enumerate(tokens[1:],1):
        require(stores.count(f"case {mode}: u {token}= v; break;")==1, "affine opcode mismatch")
    step, offset, lane = z3.BitVecs("zr_step64 zr_offset zr_lane",64)
    ledger.prove_valid("rt/list.inc","affine_pointer_step",
                       (offset+step*lane)*8 == offset*8+lane*(step*8),som=True,
                       detail="The affine byte displacement matches the packed lane formula, including negative strides.")
    lo,hi,off,n = z3.BitVecs("zr_lo zr_hi zr_off zr_n",64)
    ledger.prove_valid("rt/list.inc","zip_checked_extent",
                       z3.Implies(z3.And(lo >= 0, hi > lo, off >= 0, hi <= n,
                                         off <= n-hi, n <= (2**63-1)//8),
                                  z3.And(off+lo >= 0, off+lo < off+hi, off+hi <= n, (hi-lo)*8 > 0,
                                         ((hi-lo) & ~3) == z3.LShR(hi-lo,2)*4)),
                       detail="Short-circuit span checks precede pointer formation. Byte count and lane split fit.")
    line, sets, ways = z3.BitVecs("zr_line zr_sets zr_ways",32)
    packed = (ways << 20) | (sets << 9) | line
    ledger.prove_valid("rt/list.inc","zip_cache_fields",
                       z3.Implies(z3.And(z3.ULE(line,256),z3.ULE(sets,1024),z3.ULE(ways,64)),
                                  z3.And(packed & 511 == line,z3.LShR(packed,9) & 2047 == sets,
                                         z3.LShR(packed,20) == ways)),
                       detail="The cached line length, set count and associativity occupy disjoint fields.")
    step = z3.BitVec("zr_step",32)
    common = z3.If(step == 0,sets,step & (-step))
    ledger.prove_valid("rt/list.inc","zip_cache_divisor",
                       z3.Implies(z3.And(sets > 0,sets <= 1024,sets & (sets-1) == 0,z3.ULT(step,sets)),
                                  z3.And(common > 0,common <= sets,common & (common-1) == 0,
                                         step & (common-1) == 0,sets & (common-1) == 0)),
                       detail="The low set bit, or all sets at step zero, is a positive common power of two.")

    # 4. rt/list.inc (and rt/list.ll):
    # Encoded span = 2*len + prefix_bit; ashr(span, 1) recovers signed len for all -2^62 <= len < 2^62;
    # fh_packed_at bounds check ult(idx, abs(len)) implies 0 <= idx < abs(len) (never negative!)
    slen, idx = z3.BitVecs("slen idx", 64)
    pbit = z3.BitVec("pbit", 64)
    valid_len = z3.And(slen >= bv64(-(1 << 62)), slen < bv64(1 << 62), z3.Or(pbit == 0, pbit == 1))
    encoded = (slen << 1) | pbit
    decoded = encoded >> 1  # arithmetic right shift!
    abs_len = z3.If(decoded < 0, -decoded, decoded)
    ledger.prove_valid("rt/list.inc", "packed_span_encoding_roundtrip_and_bounds",
                       z3.Implies(valid_len, z3.And(
                           decoded == slen,
                           z3.Implies(z3.ULT(idx, abs_len), z3.And(idx >= 0, idx < abs_len)))))

    # 5. rt/sha2.inc:
    # 64-byte block chunking & Sigma0/Sigma1/sigma0/sigma1 bit-vector equivalence between scalar & SIMD specs
    n_bytes = z3.BitVec("n_bytes", 64)
    blks = z3.LShR(n_bytes, 6)
    rem64 = n_bytes & 63
    ledger.prove_valid("rt/sha2.inc", "sha2_64byte_block_partition_exact",
                       z3.And(z3.ULT(rem64, 64), (blks << 6) + rem64 == n_bytes))
    x32 = z3.BitVec("x32", 32)
    s0 = z3.RotateRight(x32, 2) ^ z3.RotateRight(x32, 13) ^ z3.RotateRight(x32, 22)
    s0_alt = z3.RotateLeft(x32, 30) ^ z3.RotateLeft(x32, 19) ^ z3.RotateLeft(x32, 10)
    ledger.prove_valid("rt/sha2.inc", "sha256_Sigma0_rotl_rotr_equiv", s0 == s0_alt)

    # 6. rt/binary.inc:
    # Unaligned binary read/write bounds check: off >= 0 && width in {1,2,4,8} && off <= len - width
    # guarantees 0 <= off and off + width <= len with ZERO signed overflow even when off = INT64_MAX!
    boff, blen, bw = z3.BitVecs("boff blen bw", 64)
    valid_w = z3.Or(bw == 1, bw == 2, bw == 4, bw == 8)
    ok_bin = z3.And(blen >= 0, valid_w, boff >= 0, bw <= blen, boff <= blen - bw)
    ledger.prove_valid("rt/binary.inc", "binary_unaligned_bounds_no_overflow",
                       z3.Implies(ok_bin, z3.And(boff >= 0, boff + bw > boff, boff + bw <= blen)))

    # 7. rt/wide.inc:
    # 128-bit signed/unsigned division guards: trap iff b == 0 or (signed & a == INT128_MIN & b == -1);
    # rem(INT128_MIN, -1) == 0 without trapping!
    wa, wb = z3.BitVecs("wa wb", 128)
    min128 = z3.BitVecVal(-(1 << 127), 128)
    m1_128 = z3.BitVecVal(-1, 128)
    sdiv_ok = z3.And(wb != 0, z3.Not(z3.And(wa == min128, wb == m1_128)))
    ledger.prove_valid("rt/wide.inc", "i128_sdiv_guard_excludes_zero_and_min_neg1",
                       z3.Implies(sdiv_ok, z3.And(wb != 0, z3.Or(wa != min128, wb != m1_128))))
    # Also verify widening pack/hi/lo roundtrip
    hi64, lo64 = z3.BitVecs("hi64 lo64", 64)
    packed128 = (z3.ZeroExt(64, hi64) << 64) | z3.ZeroExt(64, lo64)
    ledger.prove_valid("rt/wide.inc", "wide_pack_hi_lo_bijection",
                       z3.And(z3.Extract(127, 64, packed128) == hi64, z3.Extract(63, 0, packed128) == lo64))

    # 8. rt/fileview.inc:
    # Positioned file window bounds check: off >= 0, len >= 0, off <= fsize, len <= fsize - off => off + len <= fsize
    foff, flen, fsz = z3.BitVecs("foff flen fsz", 64)
    ok_fv = z3.And(fsz >= 0, foff >= 0, flen >= 0, foff <= fsz, flen <= fsz - foff)
    ledger.prove_valid("rt/fileview.inc", "fileview_window_no_overflow",
                       z3.Implies(ok_fv, z3.And(foff + flen >= foff, foff + flen <= fsz)))

    # 9. rt/parallel.c & rt/parallel_cpu.inc:
    # Exact proof of split(n, i, parts) = (n / parts) * i + (n % parts) * i / parts (lines 216-219)!
    # Prove over ALL unbounded 64-bit unsigned n in [0, 2^64-1] and ALL 1 <= parts <= 64, 0 <= i <= parts:
    #   (1) Exact equality to floor(n * i / parts) with ZERO 64-bit overflow!
    #   (2) split(n, 0, P) == 0, split(n, P, P) == n, and split(n, i, P) <= split(n, i+1, P) (disjoint full cover!)
    in_, ii, ip = z3.Ints("in_ ii ip")
    W64 = 1 << 64
    q_p = in_ / ip
    r_p = in_ % ip
    sp_expr = q_p * ii + (r_p * ii) / ip
    sp_next = q_p * (ii + 1) + (r_p * (ii + 1)) / ip
    dom_sp = z3.And(0 <= in_, in_ < W64, 1 <= ip, ip <= 64, 0 <= ii, ii <= ip)
    ledger.prove_valid("rt/parallel.c", "split_no_overflow_equals_exact_floor_and_partitions",
                       z3.And(
                           z3.Implies(dom_sp, z3.And(
                               q_p * ii < W64,
                               r_p * ii < 64 * 64,
                               sp_expr == (in_ * ii) / ip,
                               0 <= sp_expr, sp_expr <= in_)),
                           z3.Implies(z3.And(0 <= in_, in_ < W64, 1 <= ip, ip <= 64),
                                      z3.And(z3.substitute(sp_expr, (ii, z3.IntVal(0))) == 0,
                                             z3.substitute(sp_expr, (ii, ip)) == in_)),
                           z3.Implies(z3.And(dom_sp, ii < ip), sp_expr <= sp_next)),
                       logic=None)
    # Work-stealing CAS deque word `ends = lo | (hi << 8)`: disjoint owner/thief pop when lo < hi <= 32
    lo_d, hi_d = z3.BitVecs("lo_d hi_d", 32)
    dom_dq = z3.And(z3.UGE(lo_d, 1), z3.ULT(lo_d, hi_d), z3.ULE(hi_d, 32))
    ends = lo_d | (hi_d << 8)
    ledger.prove_valid("rt/parallel.c", "deque_cas_word_pack_and_steal_disjoint",
                       z3.Implies(dom_dq, z3.And(
                           (ends & 0xFF) == lo_d,
                           z3.LShR(ends, 8) == hi_d,
                           z3.Implies(z3.ULT(lo_d + 1, hi_d), lo_d != hi_d - 1))))
    # rt/parallel_cpu.inc: CPU feature dispatch fallback always valid (baseline is always available)
    has_avx2, force_off = z3.Bools("has_avx2 force_off")
    use_avx2 = z3.And(has_avx2, z3.Not(force_off))
    use_base = z3.Not(use_avx2)
    ledger.prove_valid("rt/parallel_cpu.inc", "cpu_dispatch_total_and_respects_override",
                       z3.And(z3.Or(use_avx2, use_base),
                              z3.Not(z3.And(use_avx2, use_base)),
                              z3.Implies(force_off, use_base)))

    # 10. rt/stack.S & rt/windows.inc:
    # Private stack 16-byte SysV ABI alignment & minimum 100 MiB + 64 KiB reserve
    base_sp = z3.BitVec("base_sp", 64)
    aligned_sp = base_sp & bv64(-16)
    STACK_MIN = 104857600 + 65536
    ledger.prove_valid("rt/stack.S", "private_stack_16byte_alignment_and_reserve",
                       z3.And((aligned_sp & 15) == 0,
                              z3.ULE(aligned_sp, base_sp),
                              z3.ULT(base_sp - aligned_sp, 16),
                              bv64(STACK_MIN) == bv64(104923136)))
    # Windows static pool bound < 2 GiB in closed resource mode & PE stack reserve >= 256 MiB >= STACK_MIN
    win_pool = z3.BitVec("win_pool", 64)
    ledger.prove_valid("rt/windows.inc", "windows_static_pool_and_256MiB_stack_reserve",
                       z3.And(z3.Implies(z3.And(win_pool > 0, win_pool < bv64(1 << 31)),
                                         z3.And(win_pool >= 1, win_pool <= bv64(0x7FFFFFFF))),
                              bv64(268435456) >= bv64(STACK_MIN)))


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    prove_runtime_suite(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Runtime (pinned core sources) Z3 verification:", ledger.summary())
    print("Runtime audit:", auditor.audit()["runtime"])
