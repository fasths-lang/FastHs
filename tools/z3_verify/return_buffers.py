"""Private list result storage. Check symbolic invariants and emitted LLVM witnesses."""
import os
from pathlib import Path
import re
import subprocess

import z3

from compiler_bridge import compile_ir
from coverage_audit import llvm_verify
from ir_safety import verify_ir_safety
from proof import require

ROOT = Path(__file__).resolve().parents[2]


def _harness(ir):
    """One fixed, sufficiently large region for each scalar probe.

    The only C growth case in the control is an empty list of two-word
    products. Fail closed on any other request. Preserve the emitted LLVM
    allocator, list operations and generated application on both sides.
    """
    pool = """@proof.pool = internal global [4096 x i8] zeroinitializer, align 8
@fast_rt_cur_ptr = internal global ptr @proof.pool"""
    callee = """define internal ptr @fast_rt_list_grow(ptr %out, ptr %xs, i64 %stride, i64 %hint) alwaysinline {
  %input = load %fast.list, ptr %xs
  %p = extractvalue %fast.list %input, 0
  %s = extractvalue %fast.list %input, 1
  %a = icmp eq ptr %p, null
  %b = icmp eq i64 %s, 0
  %c = icmp eq i64 %hint, 0
  %d = icmp eq i64 %stride, 16
  %e = and i1 %a, %b
  %f = and i1 %c, %d
  %ok = and i1 %e, %f
  br i1 %ok, label %grow, label %other
other:
  call void @fast_rt_panic(ptr null)
  unreachable
grow:
  %raw = call ptr @fh_alloc(i64 40)
  store i64 1, ptr %raw
  %cap = getelementptr i8, ptr %raw, i64 8
  store i64 1, ptr %cap
  %depth = getelementptr i8, ptr %raw, i64 16
  store i64 1, ptr %depth
  %head = getelementptr i8, ptr %raw, i64 24
  %tmp = insertvalue %fast.list zeroinitializer, ptr %head, 0
  %r = insertvalue %fast.list %tmp, i64 3, 1
  store %fast.list %r, ptr %out
  ret ptr %head
}"""
    enter = """define internal void @fast_rt_region_enter(i64 %n) alwaysinline {
  %ok = icmp eq i64 %n, 4096
  br i1 %ok, label %ready, label %error
error:
  call void @fast_rt_panic(ptr null)
  unreachable
ready:
  store ptr @proof.pool, ptr @fast_rt_cur_ptr
  ret void
}"""
    parts = [
        ("@fast_rt_cur_ptr = external global ptr", pool),
        ("@fast_rt_cur_end = external global ptr",
         "@fast_rt_cur_end = internal constant ptr getelementptr (i8, ptr @proof.pool, i64 4096)"),
        ("@fast_rt_region_depth = external global i64", "@fast_rt_region_depth = internal constant i64 1"),
        ("declare void @fast_rt_region_enter(i64)", enter),
        ("declare void @fast_rt_region_exit()",
         "define internal void @fast_rt_region_exit() alwaysinline { ret void }"),
        ("declare ptr @fast_rt_list_grow(ptr, ptr, i64, i64) cold nounwind", callee),
    ]
    for old, new in parts:
        require(ir.count(old) == 1, "missing unique runtime declaration " + old)
        ir = ir.replace(old, new)
    for name in ("linked", "packed"):
        matches = re.findall(r"define internal fastcc i64 @(\w+_BufferTV_" + name + r")\(", ir)
        require(len(matches) == 1, "missing unique producer " + name)
        fn = matches[0]
        ir += f"""
define i64 @probe_{name}(i64 %x) {{
  %v = call fastcc i64 @{fn}(i64 %x, i8 0)
  ret i64 %v
}}
"""
    return ir.replace("define i32 @fast_main(", "define internal i32 @fast_main(")


def _scalar(body, x):
    """Accept only a single total block with scalar arithmetic.

    Clang may leave dead writes to the private pool. No reads, branches,
    variable addresses, unmodelled calls or overflow flags are accepted.
    """
    values = {"%x": x}

    def operand(token):
        return values[token] if token.startswith("%") else z3.BitVecVal(int(token), 64)

    for line in body.splitlines():
        line = line.strip()
        if not line or line.endswith(":"):
            continue
        if line.startswith(("store i64 ", "store ptr ", "tail call void @llvm.memset.")):
            require("@proof.pool" in line and line.count("@") == line.count("@proof.pool") +
                    int("memset" in line) and not re.search(r"ptr %|i64 %[^,]*\)", line),
                    "non-private memory access " + line)
            offsets = re.findall(r"(?:i8, ptr @proof\.pool,|\[4096 x i8\], ptr @proof\.pool, i64 0,)"
                                 r" i64 (\d+)\)", line)
            require(len(offsets) == line.count("getelementptr") and all(int(n) <= 4080 for n in offsets),
                    "unexpected pool address " + line)
            if "memset" in line:
                require(line.endswith(", i8 0, i64 16, i1 false)"), "unexpected pool initialization")
            continue
        op = re.fullmatch(r"(%[.\w]+) = (mul|shl|add|sub) i64 ([^,]+), (\S+)", line)
        if op:
            dst, code, a, b = op.groups()
            if code == "shl":
                require(b.isdigit() and 0 <= int(b) < 64, "unsupported shift")
            left, right = operand(a), operand(b)
            values[dst] = {"add": left+right, "sub": left-right, "mul": left*right,
                           "shl": left << right}[code]
        elif line.startswith("ret i64 "):
            return operand(line[8:])
        else:
            raise AssertionError("unsupported buffer probe instruction " + line)
    raise AssertionError("no scalar result")


def _translate(ir, x):
    wrapped = _harness(ir)
    llvm_verify(wrapped)
    args = [os.environ.get("CLANG", "clang"), "-Wno-override-module", "-O3", "-fno-vectorize",
            "-fno-slp-vectorize", "-S", "-emit-llvm", "-x", "ir", "-", "-o", "-"]
    proc = subprocess.run(args, input=wrapped, capture_output=True, text=True, timeout=60)
    require(proc.returncode == 0, "cannot lower list probes: " + proc.stderr[:500])
    result = {}
    for name in ("linked", "packed"):
        bodies = re.findall(r"^define [^\n]*@probe_" + name + r"\([^\n]*\{\n(.*?)^\}",
                            proc.stdout, re.S | re.M)
        require(len(bodies) == 1, "missing buffer probe " + name)
        result[name] = _scalar(bodies[0], x)
    return result


def verify_return_buffers(ledger, auditor):
    memory, emit = "Fhs.MirMemory", "Fhs.LLVM"
    prefix, left, right, suffix = z3.Ints("prefix left right suffix")
    cap, frame, limit, need = z3.Ints("cap frame limit need")
    count = prefix + z3.If(left >= right, left, right) + suffix
    size = z3.If(need <= cap, need, cap)
    ledger.prove_valid(memory, "buffer_path_bound",
                       z3.Implies(z3.And(prefix >= 0, left >= 0, right >= 0, suffix >= 0,
                                         need >= 0, cap >= 0, cap <= 4096, frame+cap <= limit),
                                  z3.And(count >= prefix+left+suffix, count >= prefix+right+suffix,
                                         size <= 4096, frame+size <= limit)), logic=None)
    # A successful fast path accumulates exactly the aligned cost of the
    # old allocation. Charging that debt before detachment leaves the
    # original remainder, including a short, unaligned last reservation.
    debt, space, payload, charge = z3.Ints("debt space payload charge")
    rounded = ((payload+7)/8)*8
    ledger.prove_valid(memory, "buffer_debt_step",
                       z3.Implies(z3.And(debt >= 0, space >= debt, payload > 0,
                                         charge == rounded, debt+charge <= space),
                                  z3.And(charge >= payload, charge < payload+8, charge % 8 == 0,
                                         space-(debt+charge) == (space-debt)-charge,
                                         space-(debt+charge) >= 0)), logic=None, kind="inductive")
    ledger.prove_sat(memory, "buffer_discard_debt",
                     z3.And(space >= debt, debt > 0, charge <= space, charge > space-debt), logic=None)
    stride, used, old, index = z3.Ints("stride used old index")
    newcap = z3.If(used == 0, 1, 2*used)
    step = z3.If(used == cap, newcap, cap)
    valid = z3.And(used >= 0, cap >= used, stride > 0, 40+step*stride <= frame, frame <= 4096)
    ledger.prove_valid(emit, "buffer_append_slot", z3.Implies(valid,
                       z3.And(used < step, 40+(used+1)*stride <= frame,
                              (2*(used+1)+1)/2 == used+1, step <= 4056)), logic=None)
    ledger.prove_valid(emit, "buffer_cons_slot",
                       z3.Implies(z3.And(debt >= 0, debt % 8 == 0, payload > 0,
                                         16+debt+rounded <= frame),
                                  z3.And((16+debt) % 8 == 0, 16+debt+payload <= frame)), logic=None)
    cells = z3.Array("returned_list", z3.IntSort(), z3.IntSort())
    changed = z3.Store(cells, used, payload)
    ledger.prove_valid(memory, "borrowed_prefix_unchanged",
                       z3.Implies(z3.And(index >= 0, index < old, old <= used),
                                  z3.And(changed[index] == cells[index], changed[used] == payload)),
                       kind="inductive", logic=None)
    ledger.prove_sat(memory, "overwrite_stale_prefix",
                     z3.And(old >= 0, old < used, z3.Store(cells, old, payload)[old] != cells[old]),
                     logic=None)
    source = (ROOT / "tests/demand/BufferTV.hs").read_text()
    x = z3.BitVec("buffer_input", 64)
    values = {}
    for mode in ("none", "demand"):
        ir, _ = compile_ir(source, flags=("-O2", "--mir-passes="+mode), name="BufferTV")
        auditor.record_ir("BufferTV_" + mode, ir, verify_ir_safety(ir, require_main=True))
        active = mode == "demand"
        require(ir.count("; caller list buffer") == 2*int(active)
                and ir.count("; direct list element") == int(active)
                and ("call ptr @fh_cons_into(ptr %list.dst," in ir) == active
                and ("call ptr @fh_list_into(ptr %list.dst," in ir) == active, "missing lowering change")
        values[mode] = _translate(ir, x)
    for key, expected in (("linked", 11*x+17), ("packed", 8*x+26)):
        ledger.prove_valid(emit, "TV_return_"+key,
                           z3.And(values["none"][key] == expected, values["demand"][key] == expected),
                           kind="translation_validation", detail="All i64 inputs to BufferTV, 4096 bytes")
    # Mutate the actual producer. Reusing one slot for every node creates a cycle.
    slot = "%slot = getelementptr inbounds i8, ptr %dst, i64 %offset"
    require(ir.count(slot) == 1, "missing linked slot")
    broken = _translate(ir.replace(slot, slot.replace("%offset", "16")), x)
    ledger.prove_sat(emit, "reused_linked_slot", broken["linked"] != values["none"]["linked"])
