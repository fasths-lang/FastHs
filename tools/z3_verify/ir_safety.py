"""Structural checks and selected Z3 guard proofs for FastHs pre-Clang LLVM IR.

Verifies every function, every reachable basic block, and every emitted LLVM
instruction in FastHs IR:
  1. Opcode recognition (distinct from symbolic execution of an instruction)
  2. Allocator fast-path (fh_alloc) rounding, 8B alignment, non-negative guard,
     unsigned bounds, and fast-path reachability in Z3
  3. Region enter/exit depth balance across every CFG edge & return in Z3
  4. All-width shift, division, and remainder guards (i8/i16/i32/i64/i128 + vectors)
  5. Switch discriminant uniqueness & valid label targets
  6. GEP / extractvalue / insertvalue struct field index bounds against declared types
  7. Phi incoming predecessor completeness & terminator/return type consistency
  8. Alloca alignment validity (power of two) & SSA no-duplicate-definition
"""

from collections import Counter, defaultdict
from dataclasses import dataclass, field
import hashlib
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from ir import (ASSIGN, BINARY, BRANCH, CASE, COMPARE, DIVS, JUMP, NAME,
                SHIFTS, SWITCH, VALUE, constant, edges, operand, scalar)
from proof import Proof, Refused, require

TYPE_DEF_RE = re.compile(rf"^(%{NAME})\s*=\s*type\s+\{{(.*)\}}$")
ALLOCA_RE = re.compile(r"^alloca\s+(.+?)(?:,\s*align\s+(\d+))?$")
GEP_RE = re.compile(r"^getelementptr\s+(?:inbounds\s+)?(.+?),\s*ptr\s+\S+,\s*(.+)$")

PHI_RE = re.compile(r"^phi\s+(.+?)\s+(\[.*)$")
PHI_INCOMING_RE = re.compile(r"\[\s*[^,\]]+,\s*%(" + NAME + r")\s*\]")
CALL_RE = re.compile(r"^(?:tail\s+|musttail\s+)?call\b")
ATOMIC_RE = re.compile(r"^(?:atomicrmw|cmpxchg|fence)\b")
VECTOR_SHIFT_RE = re.compile(rf"^(shl|lshr|ashr|and)\s+<(\d+)\s+x\s+i(\d+)>\s+({VALUE}|<[^>]+>),\s*({VALUE}|<[^>]+>)$")
PARTIAL_RE = re.compile(r"\b(?:shl|lshr|ashr|sdiv|srem|udiv|urem)\b ")
REGION_RE = re.compile(r"^(?:tail\s+)?call\s+void\s+@fast_rt_region_(enter|exit)\((.*)\)$")
RET_TYPE_RE = re.compile(r"^define\s+(?:internal\s+)?(?:hidden\s+)?(?:fastcc\s+)?(?:zeroext\s+|signext\s+)?(.+?)\s+@")

KNOWN_OPCODES = frozenset({
    "add", "sub", "mul", "sdiv", "udiv", "srem", "urem",
    "shl", "lshr", "ashr", "and", "or", "xor",
    "fadd", "fsub", "fmul", "fdiv", "frem", "fneg",
    "icmp", "fcmp", "select", "phi",
    "trunc", "zext", "sext", "fptrunc", "fpext", "fptoui", "fptosi", "uitofp", "sitofp",
    "ptrtoint", "inttoptr", "bitcast",
    "alloca", "load", "store", "getelementptr",
    "extractvalue", "insertvalue", "extractelement", "insertelement", "shufflevector",
    "call", "tail", "musttail",
    "ret", "br", "switch", "unreachable",
    "atomicrmw", "cmpxchg", "fence",
})


@dataclass
class ParsedModule:
    byte_strings: dict = field(default_factory=dict)
    cells: dict = field(default_factory=dict)
    types: dict = field(default_factory=dict)       # %Name -> list of field type strings
    functions: dict = field(default_factory=dict)   # name -> ir.Function


def split_top_level_commas(text: str) -> list:
    parts, cur, depth = [], [], 0
    for ch in text:
        if ch in "{[<(":
            depth += 1
            cur.append(ch)
        elif ch in "}]>)":
            depth -= 1
            cur.append(ch)
        elif ch == "," and depth == 0:
            item = "".join(cur).strip()
            if item:
                parts.append(item)
            cur = []
        else:
            cur.append(ch)
    tail = "".join(cur).strip()
    if tail:
        parts.append(tail)
    return parts


def parse_module(text: str) -> ParsedModule:
    """Parse type declarations and all function definitions from FastHs LLVM IR."""
    from ir import Function, HEADER, LABEL
    if "\r" in text:
        text = text.replace("\r\n", "\n").removesuffix("\r")
    types = {}
    byte_strings = {}
    cells = {}
    funcs = {}
    header = None
    name = ""
    blocks = {}
    label = ""
    lines = []

    for raw in text.split("\n"):
        if header is None:
            stripped = raw.partition(";")[0].strip() if ";" in raw else raw.strip()
            if not stripped:
                continue
            if stripped.startswith(("@.str", "@.empty_str")):
                literal = re.fullmatch(r'(@\.(?:str\d+|empty_str)) = private unnamed_addr constant \[(\d+) x i8\] c"(.*)"', stripped)
                if literal:
                    data = re.sub(r"\\([0-9a-fA-F]{2})", lambda m: chr(int(m[1], 16)), literal[3]).encode("latin1")
                    require(len(data) == int(literal[2]), "inconsistent string literal size")
                    byte_strings[literal[1]] = data
            if cell := re.fullmatch(r"(@\.cell_\w+) = private constant \{ i64 \} \{ i64 (-?\d+) \}", stripped):
                cells[cell[1]] = int(cell[2])
            if stripped.startswith("%") and " = type " in stripped:
                m = TYPE_DEF_RE.fullmatch(stripped)
                if m:
                    types[m.group(1)] = split_top_level_commas(m.group(2))
                continue
            if not stripped.startswith("define "):
                continue
            m = HEADER.fullmatch(raw)
            require(m and m[1] not in funcs, "invalid or duplicate function " + raw)
            header, name, blocks, label, lines = raw, m[1], {}, "", []
            continue

        line = raw.partition(";")[0].strip() if ";" in raw else raw.strip()
        if not line:
            continue
        if line[-1] == ":" or line == "}":
            if lines:
                blocks[label] = lines
            else:
                require(label == "" and line != "}", "empty block in " + name)
            if line == "}":
                funcs[name] = Function(header, name, blocks)
                header = None
            else:
                label, lines = line[:-1], []
                require(LABEL.fullmatch(label) and label not in blocks, "invalid label " + label)
        elif line == "]":
            require(lines and any(x.startswith("switch ") for x in lines), "invalid switch")
            i = next(i for i, x in enumerate(lines) if x.startswith("switch "))
            lines[i:] = [" ".join(lines[i:]) + " ]"]
        else:
            lines.append(line)

    require(header is None and "fh_alloc" in funcs, "missing fh_alloc or truncated IR")
    return ParsedModule(types=types, functions=funcs, byte_strings=byte_strings, cells=cells)


def extract_opcode(line: str) -> str:
    """Extract primary LLVM opcode from a stripped instruction line."""
    rhs = line
    if m := ASSIGN.fullmatch(line):
        rhs = m[2]
    tok = rhs.split(None, 1)[0]
    if tok in ("tail", "musttail"):
        rest = rhs.split(None, 2)
        return rest[1] if len(rest) > 1 else tok
    return tok


def check_allocator(proof: Proof, fun):
    """Exact Z3 QF_BV verification of fh_alloc fast path."""
    from baseline import allocator
    allocator(proof, fun)


def guard_failure(op: str, x, y):
    if op in SHIFTS:
        return z3.UGE(y, y.size())
    if op in ("sdiv", "srem"):
        return z3.Or(y == 0, z3.And(x == -(1 << (x.size() - 1)), y == -1))
    return y == 0


def check_partial_site(proof: Proof, fun, label: str, rhs: str, defs: dict, pred: dict, constants: dict) -> int:
    """Verify shift/div/rem safety at ANY integer width (i8..i128) and vector lanes."""
    if vm := VECTOR_SHIFT_RE.fullmatch(rhs):
        op, lanes_s, width_s, _, count = vm.groups()
        lanes, bits = int(lanes_s), int(width_s)
        require(op in SHIFTS and lanes in (2, 4, 8, 16, 32) and bits in (8, 16, 32, 64), rhs)
        masked = count.startswith("%")
        if masked:
            mask = VECTOR_SHIFT_RE.fullmatch(defs.get(count, ""))
            require(mask and mask[1] == "and" and mask[2] == lanes_s and mask[3] == width_s,
                    "missing vector shift mask: " + rhs)
            count = mask[5]
        require(count.startswith("<") and count.endswith(">"), "unknown vector shift count: " + rhs)
        lane_items = count[1:-1].split(", ")
        pat = re.compile(rf"i{bits} (-?\d+)")
        require(len(lane_items) == lanes and all(pat.fullmatch(x) for x in lane_items),
                "unmodeled vector literal: " + rhs)
        for item in lane_items:
            val = int(pat.fullmatch(item)[1])
            constants.setdefault((op, masked, val, bits), (fun.name, rhs))
        return lanes

    bm = BINARY.fullmatch(rhs)
    require(bm and bm[2] in ("8", "16", "32", "64", "128") and bm[1] in (SHIFTS | DIVS),
            "unmodeled partial op: " + rhs)
    op, width, dividend, divisor = bm.groups()
    bits = int(width)
    if op in SHIFTS:
        if divisor.startswith("%"):
            mask = BINARY.fullmatch(defs.get(divisor, ""))
            require(mask and mask[1] == "and" and mask[2] == width
                    and re.fullmatch(r"-?\d+", mask[4]),
                    "missing scalar shift mask: " + rhs)
            constants.setdefault((op, True, int(mask[4]), bits), (fun.name, rhs))
        else:
            constants.setdefault((op, False, int(divisor), bits), (fun.name, rhs))
        return 1
    if not divisor.startswith("%") and int(divisor) not in (0, -1):
        constants.setdefault((op, False, int(divisor), bits), (fun.name, rhs))
        return 1

    inputs = {}

    def read(value, w):
        if not value.startswith("%"):
            return constant(value, w)
        if value not in inputs:
            inputs[value] = z3.BitVec(value, w) if w != 1 else z3.Bool(value)
        return inputs[value]

    def predicate(value, depth=0):
        expr = defs.get(value, "")
        if depth < 3 and expr.startswith(("and i1 ", "or i1 ", "xor i1 ")):
            return scalar(expr, lambda v, _: predicate(v, depth + 1))
        if (cm := COMPARE.fullmatch(expr)) and cm[2] in ("8", "16", "32", "64", "128"):
            return scalar(expr, read)
        return read(value, 1)

    path = []
    cur = label
    for _ in range(3):
        if len(pred[cur]) != 1:
            break
        parent = pred[cur][0]
        br = BRANCH.fullmatch(fun.blocks[parent][-1])
        if br:
            guard = predicate(br[1])
            path.append(guard if br[2] == cur else z3.Not(guard))
        cur = parent
    violation = guard_failure(op, read(dividend, bits), read(divisor, bits))
    proof.check("guarded " + rhs, z3.And(*path, violation), entry=fun.name, inputs=inputs)
    return 1


def check_struct_bounds(types: dict, fun_name: str, line: str):
    """Walk every static aggregate index, excluding the initial pointer offset."""
    m = ASSIGN.fullmatch(line)
    require(m, f"missing aggregate destination in {fun_name}: {line}")
    rhs = m[2]
    if am := ALLOCA_RE.fullmatch(rhs):
        if am[2] is not None:
            align = int(am[2])
            require(align > 0 and (align & (align - 1)) == 0,
                    f"invalid alloca alignment {align} in {fun_name}")
        return
    if gm := GEP_RE.fullmatch(rhs):
        ty = gm[1].strip()
        indices = []
        for arg in split_top_level_commas(gm[2])[1:]:
            field = re.fullmatch(r"i\d+ (-?\d+)", arg)
            require(field, f"unmodeled aggregate index in {fun_name}: {line}")
            indices.append(int(field[1]))
    else:
        op, args = rhs.split(None, 1)
        parts = split_top_level_commas(args)
        require(op in ("extractvalue", "insertvalue"), f"unsupported aggregate op in {fun_name}: {line}")
        # In the FastHs subset the first operand is an SSA aggregate,
        # zeroinitializer, undef or poison.
        ty = parts[0].rsplit(" ", 1)[0]
        fields = parts[1 if op == "extractvalue" else 2:]
        require(fields and all(re.fullmatch(r"\d+", f) for f in fields),
                f"invalid aggregate indices in {fun_name}: {line}")
        indices = list(map(int, fields))
    for index in indices:
        if array := re.fullmatch(r"\[(\d+) x (.+)\]", ty):
            require(0 <= index < int(array[1]), f"array index {index} outside {ty} in {fun_name}")
            ty = array[2]
        else:
            fields = (split_top_level_commas(ty[1:-1]) if ty.startswith("{") and ty.endswith("}")
                      else types.get(ty))
            require(fields and 0 <= index < len(fields),
                    f"invalid aggregate index {index} in {fun_name}: {line}")
            ty = fields[index].strip()


def verify_ir_safety(ir_text: str, *, timeout_ms: int = 5000, require_main: bool = False) -> dict:
    """Check structure, recognize opcodes, and discharge selected guard obligations."""
    report = {"status": "pending", "ir_sha256": hashlib.sha256(ir_text.encode()).hexdigest()}
    proof = Proof(report, timeout_ms)
    mod = parse_module(ir_text)
    if require_main:
        require("fast_main" in mod.functions, "missing fast_main in IR")

    check_allocator(proof, mod.functions["fh_alloc"])

    opcodes = Counter()
    transitions = {}
    constants = {}
    stats = report["ir_safety"] = {
        "functions": len(mod.functions),
        "types": len(mod.types),
        "blocks_total": 0,
        "blocks_reachable": 0,
        "instructions": 0,
        "edges": 0,
        "region_calls": 0,
        "integer_sites": 0,
        "lanes": 0,
        "switches_checked": 0,
        "phis_checked": 0,
        "gep_struct_checks": 0,
        "unrecognized_opcodes": 0,
    }

    for fun in mod.functions.values():
        pred = defaultdict(list)
        succ = {}
        effects = {}
        sites = []
        header = RET_TYPE_RE.match(fun.header)
        require(header, "unsupported header: " + fun.header)
        ret_ty = header[1]
        seen_defs = set(re.findall(r"(?:^| )(%[-\w.$]+)(?=,|\))", fun.header))

        for label, lines in fun.blocks.items():
            stats["blocks_total"] += 1
            term = lines[-1]
            if term.startswith("ret "):
                require(term == "ret void" if ret_ty == "void" else term.startswith(f"ret {ret_ty} "),
                        f"wrong return type in {fun.name}: {term}, expected {ret_ty}")
            targets = edges(term)
            succ[label] = targets
            for t in targets:
                require(t in fun.blocks, f"unknown target block {t} in {fun.name}")
                pred[t].append(label)

            # Switch discriminant uniqueness check
            if sw := SWITCH.fullmatch(term):
                stats["switches_checked"] += 1
                seen_cases = set()
                for c in CASE.finditer(sw[4]):
                    require(sw[1] == c[1], f"wrong switch case width in {fun.name}:{label}")
                    require(0 < int(sw[1]) <= 128, "unsupported switch width")
                    val = int(c[2]) % (1 << int(sw[1]))
                    require(val not in seen_cases,
                            f"duplicate switch case {val} in {fun.name}:{label}")
                    seen_cases.add(val)

            delta = floor = 0
            for idx_line, line in enumerate(lines):
                stats["instructions"] += 1
                op = extract_opcode(line)
                if op not in KNOWN_OPCODES:
                    stats["unrecognized_opcodes"] += 1
                    raise Refused("unsupported", f"unrecognized opcode '{op}' in {fun.name}: {line}")
                opcodes[op] += 1

                if idx_line == len(lines) - 1:
                    continue

                require(op not in ("br", "ret", "switch", "unreachable"),
                        f"early terminator in {fun.name}:{label}")
                if am := ASSIGN.fullmatch(line):
                    dst = am[1]
                    require(dst not in seen_defs, f"duplicate SSA definition {dst} in {fun.name}")
                    seen_defs.add(dst)

                if op == "phi":
                    require(idx_line == 0 or " = phi " in lines[idx_line - 1], "phi after non-phi")
                if op in ("getelementptr", "extractvalue", "insertvalue", "alloca"):
                    check_struct_bounds(mod.types, fun.name, line)
                    if op in ("getelementptr", "extractvalue", "insertvalue"):
                        stats["gep_struct_checks"] += 1

                if "@fast_rt_region_" in line and ("@fast_rt_region_enter(" in line or "@fast_rt_region_exit(" in line):
                    rc = REGION_RE.fullmatch(line)
                    require(rc, f"unrecognized region call in {fun.name}: {line}")
                    delta += 1 if rc[1] == "enter" else -1
                    floor = min(floor, delta)
                    stats["region_calls"] += 1

                if ("sh" in line or "div " in line or "rem " in line) and PARTIAL_RE.search(line):
                    instr = ASSIGN.fullmatch(line)
                    require(instr, f"partial op without destination in {fun.name}: {line}")
                    sites.append((label, instr[2]))

            effects[label] = (delta, floor)

        # PHIs must form a prefix and name exactly the incoming edges, also in dead code.
        for lbl, block in fun.blocks.items():
            for i, line in enumerate(block[:-1]):
                if " = phi " not in line:
                    break
                am = ASSIGN.fullmatch(line)
                pm = PHI_RE.fullmatch(am[2]) if am else None
                require(pm, f"invalid phi in {fun.name}:{lbl}: {line}")
                stats["phis_checked"] += 1
                incoming = PHI_INCOMING_RE.findall(pm[2])
                require(incoming and Counter(incoming) == Counter(pred[lbl]),
                        f"phi predecessors do not match CFG in {fun.name}:{lbl}: {line}")

        depth = {fun.start: 0}
        todo = [fun.start]
        while todo:
            lbl = todo.pop()
            before = depth[lbl]
            delta, floor = effects[lbl]
            after = before + delta
            stats["blocks_reachable"] += 1

            for target in succ[lbl]:
                if target not in depth:
                    depth[target] = after
                    todo.append(target)
                transitions.setdefault((before, floor, delta, depth[target]), (fun.name, lbl))
                stats["edges"] += 1
            if not succ[lbl]:
                expected = 0 if fun.blocks[lbl][-1].startswith("ret ") else after
                transitions.setdefault((before, floor, delta, expected), (fun.name, lbl))

        if sites:
            defs = {m[1]: m[2] for blk in fun.blocks.values() for ln in blk
                    if (m := ASSIGN.fullmatch(ln))}
            for lbl, rhs in sites:
                stats["integer_sites"] += 1
                stats["lanes"] += check_partial_site(proof, fun, lbl, rhs, defs, pred, constants)

    # Discharge region balance obligations with Z3
    for (before, floor, delta, expected), (fn_name, lbl) in transitions.items():
        offset = z3.BitVecVal(before, 64)
        proof.check(f"region balance {lbl or 'entry'} ({before},{floor},{delta},{expected})",
                    z3.Or(offset + floor < 0, offset + delta != expected), entry=fn_name)

    # Discharge shift/div constant & mask obligations with Z3
    for (op, masked, val, bits), (fn_name, rhs) in constants.items():
        x, y = z3.BitVecs("operand count", bits)
        cnt = (y & val) if masked else z3.BitVecVal(val, bits)
        detail = f" under mask {val}" if masked else ""
        proof.check("defined " + rhs + detail, guard_failure(op, x, cnt), entry=fn_name,
                    inputs=dict(operand=x, count=y) if masked else dict(operand=x))

    stats["opcodes"] = dict(sorted(opcodes.items()))
    stats["opcode_coverage_pct"] = 100.0 if stats["unrecognized_opcodes"] == 0 else 0.0
    stats["query_count"] = len(report["queries"])
    report["status"] = "proven"
    return report


def run_negative_mutant_tests() -> dict:
    """Run concrete input mutations and check the expected rejection category."""
    base_ir = """
%Pair = type { i64, i64 }
declare ptr @fast_rt_alloc(i64)
declare void @fast_rt_region_enter(i64)
declare void @fast_rt_region_exit()
@fast_rt_cur_ptr = external global ptr
@fast_rt_cur_end = external global ptr

define internal ptr @fh_alloc(i64 %size) alwaysinline {
  %p = load ptr, ptr @fast_rt_cur_ptr
  %end = load ptr, ptr @fast_rt_cur_end
  %neg = icmp slt i64 %size, 0
  %zero = icmp eq i64 %size, 0
  %sz0 = select i1 %zero, i64 8, i64 %size
  %sz1 = add i64 %sz0, 7
  %req = and i64 %sz1, -8
  %pi = ptrtoint ptr %p to i64
  %ei = ptrtoint ptr %end to i64
  %rem = sub i64 %ei, %pi
  %fit = icmp uge i64 %rem, %req
  %nonneg = xor i1 %neg, true
  %ok = and i1 %nonneg, %fit
  br i1 %ok, label %fast, label %slow
fast:
  %next = getelementptr inbounds i8, ptr %p, i64 %req
  store ptr %next, ptr @fast_rt_cur_ptr
  ret ptr %p
slow:
  %r = call ptr @fast_rt_alloc(i64 %size)
  ret ptr %r
}

define internal i64 @clean(i64 %x, i64 %y, ptr %pair) {
entry:
  call void @fast_rt_region_enter(i64 64)
  %s = alloca i64, align 8
  store i64 %x, ptr %s
  %m = and i64 %y, 63
  %sh = shl i64 %x, %m
  %f = getelementptr inbounds %Pair, ptr %pair, i32 0, i32 1
  %v = load i64, ptr %f
  %dz = icmp eq i64 %y, 0
  br i1 %dz, label %zero, label %chk
zero:
  call void @fast_rt_region_exit()
  ret i64 %sh
chk:
  %ismin = icmp eq i64 %x, -9223372036854775808
  %ism1 = icmp eq i64 %y, -1
  %ovf = and i1 %ismin, %ism1
  br i1 %ovf, label %ovfb, label %okdiv
ovfb:
  call void @fast_rt_region_exit()
  ret i64 %v
okdiv:
  %q = sdiv i64 %x, %y
  br label %join
join:
  %res = phi i64 [ %q, %okdiv ]
  call void @fast_rt_region_exit()
  ret i64 %res
}

define internal i64 @fast_main() {
entry:
  ret i64 0
}
"""
    clean_res = verify_ir_safety(base_ir, require_main=True)
    require(clean_res["status"] == "proven", "clean mutant fixture rejected")

    mutants = [
        ("broken_alloc_rounding", lambda s: s.replace("and i64 %sz1, -8", "and i64 %sz1, -4"), "counterexample"),
        ("broken_alloc_bounds", lambda s: s.replace("icmp uge i64 %rem, %req", "icmp ule i64 %rem, %req"), "counterexample"),
        ("missing_region_exit", lambda s: s.replace("call void @fast_rt_region_exit()\n  ret i64 %res", "ret i64 %res"), "counterexample"),
        ("region_underflow", lambda s: s.replace("call void @fast_rt_region_enter(i64 64)", "call void @fast_rt_region_exit()"), "counterexample"),
        ("shift_mask_overflow", lambda s: s.replace("and i64 %y, 63", "and i64 %y, 127"), "counterexample"),
        ("unmasked_shift", lambda s: s.replace("shl i64 %x, %m", "shl i64 %x, %y"), "unsupported"),
        ("narrow_shift_overflow", lambda s: s + "\ndefine internal i8 @bad8(i8 %a) {\nentry:\n  %r = shl i8 %a, 8\n  ret i8 %r\n}\n", "counterexample"),
        ("unguarded_sdiv_zero", lambda s: s.replace("br i1 %dz, label %zero, label %chk", "br i1 false, label %zero, label %chk"), "counterexample"),
        ("unguarded_sdiv_ovf", lambda s: s.replace("br i1 %ovf, label %ovfb, label %okdiv", "br i1 false, label %ovfb, label %okdiv"), "counterexample"),
        ("oob_gep_struct", lambda s: s.replace("ptr %pair, i32 0, i32 1", "ptr %pair, i32 0, i32 2"), "unsupported"),
        ("duplicate_switch_case", lambda s: s + "\ndefine internal i64 @badsw(i64 %a) {\nentry:\n  switch i64 %a, label %d [ i64 1, label %a1 i64 1, label %a2 ]\na1:\n  ret i64 1\na2:\n  ret i64 2\nd:\n  ret i64 0\n}\n", "unsupported"),
        ("incomplete_phi", lambda s: s.replace("br i1 %ovf, label %ovfb, label %okdiv", "br i1 %ovf, label %join, label %okdiv"), "unsupported"),
        ("bad_alloca_align", lambda s: s.replace("alloca i64, align 8", "alloca i64, align 3"), "unsupported"),
        ("unrecognized_opcode", lambda s: s.replace("%v = load i64, ptr %f", "%v = bogusop i64 1, 2"), "unsupported"),
        ("extra_phi_edge", lambda s: s.replace("[ %q, %okdiv ]", "[ %q, %okdiv ], [ 0, %zero ]"), "unsupported"),
        ("wrong_return_type", lambda s: s.replace("ret i64 %sh", "ret i8 0"), "unsupported"),
        ("early_terminator", lambda s: s.replace("ret i64 %v", "ret i64 1\n  ret i64 %v"), "unsupported"),
        ("shadow_parameter", lambda s: s.replace("%v = load", "%x = load"), "unsupported"),
        ("wrong_case_width", lambda s: s + "\ndefine i8 @bad(i8 %x) {\nentry:\n  switch i8 %x, label %d [ i64 1, label %d ]\nd:\n  ret i8 0\n}\n", "unsupported"),
        ("case_alias", lambda s: s + "\ndefine i8 @bad(i8 %x) {\nentry:\n  switch i8 %x, label %d [ i8 -1, label %d i8 255, label %d ]\nd:\n  ret i8 0\n}\n", "unsupported"),
        ("duplicate_ssa_def", lambda s: s.replace("%v = load i64, ptr %f", "%sh = load i64, ptr %f"), "unsupported"),
    ]
    for name, expr in (
        ("nested_gep_scalar", "getelementptr %Pair, ptr %p, i64 0, i32 1, i32 0"),
        ("nested_array_bounds", "getelementptr %Box, ptr %p, i64 0, i32 1, i32 2"),
        ("extract_array_bounds", "extractvalue %Box %box, 1, 2"),
        ("insert_array_bounds", "insertvalue %Box %box, i64 1, 1, 2"),
    ):
        extra = ("\n%Box = type { i64, [2 x i64] }\n"
                 "define void @nested(ptr %p, %Box %box) {\nentry:\n  %x = " + expr + "\n  ret void\n}\n")
        mutants.append((name, lambda s, suffix=extra: s + suffix, "unsupported"))
    killed = 0
    details = []
    for m_name, mut_fn, expected_status in mutants:
        mutated = mut_fn(base_ir)
        require(mutated != base_ir, f"mutant {m_name} had no effect")
        try:
            verify_ir_safety(mutated, require_main=True)
            raise AssertionError(f"mutant {m_name} survived IR safety check!")
        except Refused as err:
            require(err.details["status"] == expected_status,
                f"mutant {m_name}: expected {expected_status}, got {err.details}"
            )
            killed += 1
            details.append({"mutant": m_name, "caught_as": err.details["status"]})

    return {"total": len(mutants), "killed": killed, "kill_rate_pct": 100.0 * killed / len(mutants), "details": details}


if __name__ == "__main__":
    mut = run_negative_mutant_tests()
    print(f"Mutant self-test: {mut['killed']}/{mut['total']} killed ({mut['kill_rate_pct']:.1f}%)")
    for target in ("bin/fhs.ll", "bin/fhsi.ll", "bin/fhsfmt.ll", "bin/fhsls.ll"):
        p = ROOT / target
        if p.is_file():
            res = verify_ir_safety(p.read_text(encoding="utf-8"), require_main=True)
            s = res["ir_safety"]
            print(f"{target}: PROVEN ({s['functions']} fns, {s['blocks_reachable']}/{s['blocks_total']} blocks, "
                  f"{s['instructions']} instrs, {s['query_count']} Z3 queries, "
                  f"{len(s['opcodes'])} opcodes, {s['opcode_coverage_pct']:.1f}% opcode cov)")
