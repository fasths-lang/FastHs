"""Extended Z3 symbolic execution engine for FastHs LLVM IR and proof ledger.

Supports:
  - All integer bit-widths: i1, i8, i16, i32, i64, i128
  - IEEE-754 float (binary32) and double (binary64) via Z3 FP theory
  - Aggregate structs (%L*, %fast.list, { ... }): insertvalue, extractvalue
  - Stack slots & region bump pointers: alloca, GEP (struct & array), load, store, fh_alloc
  - Full control flow: br, switch, phi, select, direct calls, traps, bounded loops,
    and single-iteration loop step extraction for unbounded induction proofs
  - LLVM bit-counting & math intrinsics (ctpop, ctlz, cttz, bswap, fshl, fshr, smax/smin/umax/umin, fabs)
"""

from dataclasses import dataclass, field
import hashlib
import os
from pathlib import Path
import re
import struct
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from ir import (ASSIGN, BINARY, BRANCH, CASE, CMP, COMPARE, JUMP, NAME, OPS,
                SELECT, SWITCH, VALUE, bit_count)
from proof import Refused, require
from ir_safety import ParsedModule, parse_module, split_top_level_commas

F32 = z3.FPSort(8, 24)
F64 = z3.FPSort(11, 53)
RNE = z3.RNE()
RTZ = z3.RTZ()

HEADER_RE = re.compile(
    rf"^define\s+(?:internal\s+)?(?:hidden\s+)?(?:fastcc\s+)?(?:zeroext\s+|signext\s+)?(.+?)\s+@({NAME})\(([^)]*)\)"
)
CALL_RE = re.compile(
    rf"^(?:tail\s+|musttail\s+)?call\s+(?:fastcc\s+)?(?:zeroext\s+|signext\s+)?(.+?)\s+@({NAME})\((.*)\)$"
)
RET_RE = re.compile(r"^ret\s+(.+)$")
ALLOCA_RE = re.compile(r"^alloca\s+(.+?)(?:,\s*align\s+\d+)?$")
STORE_RE = re.compile(rf"^store\s+(.+?)\s+({VALUE}|@\.cell_\w+|null|poison|undef|zeroinitializer|bitcast \(i(?:32|64) -?\d+ to (?:float|double)\)|0x[0-9a-fA-F]+|-?\d+\.\d+(?:e[+-]?\d+)?|\{{[^}}]*\}}),\s*ptr\s+(%{NAME})(?:,\s*align\s+\d+)?$")
LOAD_RE = re.compile(rf"^load\s+(.+?),\s*ptr\s+(%{NAME})(?:,\s*align\s+\d+)?$")
GEP_RE = re.compile(rf"^getelementptr\s+(?:inbounds\s+)?([^,]+),\s*ptr\s+(%{NAME}|@\.str\d+|null),\s*(.+)$")
EV_RE = re.compile(rf"^extractvalue\s+([^,\s]+|\{{[^}}]+\}})\s+(%{NAME}),\s*(\d+(?:,\s*\d+)*)$")
IV_RE = re.compile(rf"^insertvalue\s+([^,\s]+|\{{[^}}]+\}})\s+(%{NAME}|poison|undef|zeroinitializer),\s*(.+?)\s+([^,]+),\s*(\d+(?:,\s*\d+)*)$")
PHI_RE = re.compile(r"^phi\s+(.+?)\s+(\[.*)$")
PHI_ENTRY_RE = re.compile(rf"\[\s*([^,\]]+?),\s*%({NAME})\s*\]")
CAST_RE = re.compile(rf"^(zext|sext|trunc|fpext|fptrunc|sitofp|uitofp|fptosi|fptoui|bitcast|ptrtoint|inttoptr)\s+(.+?)\s+({VALUE}|0x[0-9a-fA-F]+|-?\d+\.\d+(?:e[+-]?\d+)?|null)\s+to\s+(.+)$")
FP_BIN_RE = re.compile(rf"^(fadd|fsub|fmul|fdiv)\s+(float|double)\s+([^,]+),\s*(.+)$")
FP_NEG_RE = re.compile(r"^fneg\s+(float|double)\s+(.+)$")
FCMP_RE = re.compile(r"^fcmp\s+(\w+)\s+(float|double)\s+([^,]+),\s*(.+)$")
TRAP_RE = re.compile(r"^(?:tail\s+)?call\s+void\s+@fast_rt_(?:panic|panic_str|exit)\(.*\)$")
MEM_OP_RE = re.compile(r"^(?:tail\s+)?call\s+void\s+@fast_rt_region_(?:enter|exit|check)\(.*\)$")


@dataclass
class ProofRecord:
    module: str
    property: str
    kind: str           # unbounded | inductive | translation_validation | bounded | ir_safety | negative_mutant
    status: str         # proven | failed
    result: str         # unsat | sat
    smt_sha256: str
    elapsed_ms: float
    detail: str = ""
    related_modules: tuple = ()


class ProofLedger:
    """Collects and verifies Z3 proof obligations with fail-closed semantics."""

    def __init__(self, timeout_ms: int = 10000, archive: Path | None = None):
        self.timeout_ms = timeout_ms
        self.archive = archive
        if archive is not None:
            archive.mkdir(parents=True, exist_ok=True)
        self.records: list[ProofRecord] = []

    def _solve(self, formula, logic=None):
        # A fresh solver alone still shares AST numbering and caches with
        # earlier suites. Keep the logic, timeout and full obligation intact.
        ctx = z3.Context()
        solver = z3.SolverFor(logic, ctx=ctx) if logic else z3.Solver(ctx=ctx)
        solver.set(timeout=self.timeout_ms)
        solver.add(formula.translate(ctx) if z3.is_expr(formula) else formula)
        # Capture the submitted query. After check(), sexpr() can include
        # solver-generated fresh symbols and model reconstruction commands.
        smt = solver.sexpr().encode("utf-8")
        sha = hashlib.sha256(smt).hexdigest()
        if self.archive is not None:
            # Parallel audit and tracing processes may share the archive.
            with tempfile.NamedTemporaryFile(dir=self.archive, delete=False) as output:
                output.write(smt)
            os.replace(output.name, self.archive / (sha + ".smt2"))
        t0 = time.perf_counter()
        res = solver.check()
        ms = (time.perf_counter() - t0) * 1000.0
        return solver, res, ms, sha

    def prove_unsat(self, module: str, prop: str, violation, *,
                    kind: str = "unbounded", logic: str = "QF_BV", detail: str = ""):
        solver, res, ms, sha = self._solve(violation, logic=logic)
        if res != z3.unsat:
            model_info = ""
            if res == z3.sat:
                model_info = f" counterexample={solver.model()}"
            else:
                model_info = f" reason={solver.reason_unknown()}"
            self.records.append(ProofRecord(module, prop, kind, "failed", str(res), sha, ms, detail + model_info))
            raise AssertionError(f"Z3 proof FAILED [{module}] {prop}: got {res}{model_info}")
        self.records.append(ProofRecord(module, prop, kind, "proven", "unsat", sha, ms, detail))

    def prove_valid(self, module: str, prop: str, theorem, *,
                    kind: str = "unbounded", logic: str = "QF_BV", detail: str = "", som: bool = False):
        cond = z3.simplify(theorem, som=True) if som else theorem
        self.prove_unsat(module, prop, z3.Not(cond), kind=kind, logic=logic, detail=detail)

    def prove_sat(self, module: str, prop: str, formula, *,
                  kind: str = "negative_mutant", logic: str = "QF_BV", detail: str = ""):
        solver, res, ms, sha = self._solve(formula, logic=logic)
        if res != z3.sat:
            self.records.append(ProofRecord(module, prop, kind, "failed", str(res), sha, ms, detail))
            raise AssertionError(f"Z3 expected SAT (mutant/witness) [{module}] {prop}: got {res}")
        self.records.append(ProofRecord(module, prop, kind, "proven", "sat", sha, ms,
                                        detail + " witness=" + str(solver.model())))
        # Allow callers to evaluate the witness on the original expressions.
        return solver.model().translate(formula.ctx if z3.is_expr(formula) else z3.main_ctx())

    def summary(self) -> dict:
        by_kind = {}
        by_module = {}
        for r in self.records:
            by_kind[r.kind] = by_kind.get(r.kind, 0) + 1
            by_module[r.module] = by_module.get(r.module, 0) + 1
        return {
            "total_queries": len(self.records),
            "proven": sum(1 for r in self.records if r.status == "proven"),
            "failed": sum(1 for r in self.records if r.status != "proven"),
            "unsat_obligations": sum(r.result == "unsat" and r.status == "proven" for r in self.records),
            "sat_controls": sum(r.result == "sat" and r.status == "proven" for r in self.records),
            "total_ms": round(sum(r.elapsed_ms for r in self.records), 2),
            "by_kind": dict(sorted(by_kind.items())),
            "modules_covered": len(by_module),
            "by_module": dict(sorted(by_module.items())),
        }


def fp_from_llvm_const(ty: str, tok: str):
    """Convert an LLVM float/double constant (decimal or 0x hex bitpattern) to Z3 FPVal."""
    tok = tok.strip()
    if cast := re.fullmatch(r"bitcast \(i(32|64) (-?\d+) to (float|double)\)", tok):
        width = int(cast[1])
        require(cast[3] == ty and width == (32 if ty == "float" else 64),
                "inconsistent floating constant width")
        return z3.fpBVToFP(z3.BitVecVal(int(cast[2]), width), F32 if width == 32 else F64)
    if tok.startswith("0x"):
        bits = int(tok, 16)
        if ty == "double":
            return z3.fpBVToFP(z3.BitVecVal(bits, 64), F64)
        # LLVM writes float hex literals as IEEE-754 double bit patterns representing exact binary32
        fval = struct.unpack(">d", struct.pack(">Q", bits))[0]
        f32_bits = struct.unpack(">I", struct.pack(">f", fval))[0]
        return z3.fpBVToFP(z3.BitVecVal(f32_bits, 32), F32)
    val = float(tok)
    if ty == "double":
        bits = struct.unpack(">Q", struct.pack(">d", val))[0]
        return z3.fpBVToFP(z3.BitVecVal(bits, 64), F64)
    bits = struct.unpack(">I", struct.pack(">f", val))[0]
    return z3.fpBVToFP(z3.BitVecVal(bits, 32), F32)


def default_value(ty: str, types: dict):
    """Zero-initialized symbolic value for any LLVM type."""
    ty = ty.strip()
    if ty == "i1":
        return z3.BoolVal(False)
    if ty.startswith("i") and ty[1:].isdigit():
        return z3.BitVecVal(0, int(ty[1:]))
    if ty == "float":
        return z3.fpBVToFP(z3.BitVecVal(0, 32), F32)
    if ty == "double":
        return z3.fpBVToFP(z3.BitVecVal(0, 64), F64)
    if ty == "ptr":
        return ("ptr", 0, ())
    if ty in types:
        return tuple(default_value(ft, types) for ft in types[ty])
    if ty.startswith("{") and ty.endswith("}"):
        return tuple(default_value(ft, types) for ft in split_top_level_commas(ty[1:-1]))
    if ty.startswith("[") and " x " in ty and ty.endswith("]"):
        n_s, elem_ty = ty[1:-1].split(" x ", 1)
        return tuple(default_value(elem_ty.strip(), types) for _ in range(int(n_s.strip())))
    raise Refused("unsupported", f"cannot zero-initialize type {ty}")


PTR_CMP_RE = re.compile(rf"^icmp\s+(eq|ne)\s+ptr\s+(%{NAME}|null),\s*(%{NAME}|null)$")
SIZEOF_RE = re.compile(rf"^ptrtoint\s+\(ptr\s+getelementptr\s+\(([^,]+),\s*ptr\s+null,\s*i64\s+1\)\s+to\s+i64\)$")
OFFSETOF_RE = re.compile(rf"^ptrtoint\s+\(ptr\s+getelementptr\s+\(([^,]+),\s*ptr\s+null,\s*i32\s+0,\s*i32\s+(\d+)\)\s+to\s+i64\)$")


def parse_typed_arg_list(text: str) -> list:
    """Parse comma-separated LLVM typed args including nested ptrtoint/getelementptr constants."""
    if not text.strip():
        return []
    out = []
    for item in split_top_level_commas(text):
        item = item.strip()
        item = re.sub(r"\b(?:zeroext|signext|noundef|nonnull|readonly|nocapture|noalias|sret\([^)]*\))\s+", "", item)
        # Split into leading type token (may be `{ ... }` or `<...>` or simple name) and value expression
        if item.startswith("{"):
            depth, idx = 0, 0
            for idx, ch in enumerate(item):
                if ch == "{":
                    depth += 1
                elif ch == "}":
                    depth -= 1
                    if depth == 0:
                        break
            out.append((item[:idx + 1].strip(), item[idx + 1:].strip()))
        else:
            m = re.match(r"^(\S+)\s+(.+)$", item)
            require(m is not None, f"cannot parse typed argument: {item}")
            out.append((m.group(1).strip(), m.group(2).strip()))
    return out


def is_ptr(x):
    return isinstance(x, tuple) and len(x) >= 2 and isinstance(x[0], str) and x[0] in ("ptr", "ptr_ite")


def z3_ite(cond, a, b):
    """Structural if-then-else supporting scalars, tuples (structs), and pointers."""
    if is_ptr(a) and is_ptr(b):
        cond = z3.simplify(cond)
        if z3.is_true(cond):
            return a
        if z3.is_false(cond):
            return b
        if a == b:
            return a
        return ("ptr_ite", cond, a, b)
    if isinstance(a, tuple) and isinstance(b, tuple):
        require(len(a) == len(b), "incompatible struct lengths in ite")
        return tuple(z3_ite(cond, x, y) for x, y in zip(a, b))
    if z3.is_expr(a) and z3.is_expr(b):
        if a.eq(b):
            return a
        return z3.If(cond, a, b)
    if type(a) is type(b) and a == b:
        return a
    raise Refused("unsupported", f"cannot merge values of shapes {type(a)} and {type(b)}")


def eval_fcmp(pred: str, a, b):
    """Exact IEEE-754 fcmp semantics in Z3."""
    ordered = z3.And(z3.Not(z3.fpIsNaN(a)), z3.Not(z3.fpIsNaN(b)))
    unordered = z3.Or(z3.fpIsNaN(a), z3.fpIsNaN(b))
    table = {
        "false": z3.BoolVal(False),
        "true": z3.BoolVal(True),
        "ord": ordered,
        "uno": unordered,
        "oeq": z3.fpEQ(a, b),
        "ogt": z3.fpGT(a, b),
        "oge": z3.fpGEQ(a, b),
        "olt": z3.fpLT(a, b),
        "ole": z3.fpLEQ(a, b),
        "one": z3.And(ordered, z3.Not(z3.fpEQ(a, b))),
        "ueq": z3.Or(unordered, z3.fpEQ(a, b)),
        "ugt": z3.Or(unordered, z3.fpGT(a, b)),
        "uge": z3.Or(unordered, z3.fpGEQ(a, b)),
        "ult": z3.Or(unordered, z3.fpLT(a, b)),
        "ule": z3.Or(unordered, z3.fpLEQ(a, b)),
        "une": z3.Or(unordered, z3.Not(z3.fpEQ(a, b))),
    }
    require(pred in table, f"unsupported fcmp predicate {pred}")
    return table[pred]


def bit_reverse(x):
    w = x.size()
    return z3.Concat(*[z3.Extract(i, i, x) for i in range(w)])


def byte_swap(x):
    w = x.size()
    require(w % 8 == 0, "bswap requires byte-aligned width")
    nbytes = w // 8
    return z3.Concat(*[z3.Extract(8 * i + 7, 8 * i, x) for i in range(nbytes)])


class SymbolicExecutor:
    """Extended symbolic executor for FastHs LLVM IR modules."""

    def __init__(self, module: ParsedModule, *, max_steps: int = 50000,
                 max_loop_iters: int = 0, max_call_depth: int = 64,
                 external_models: dict = None, traps: list | None = None):
        self.mod = module
        self.functions = module.functions
        self.types = module.types
        self.max_steps = max_steps
        self.max_loop_iters = max_loop_iters
        self.max_call_depth = max_call_depth
        self.external_models = external_models or {}
        self.traps = traps
        self._next_alloc_id = 1
        self.visited = set()

    def parse_sig(self, fun):
        m = HEADER_RE.match(fun.header)
        require(m is not None, f"unsupported function header: {fun.header}")
        ret_ty = m.group(1).strip()
        params = parse_typed_arg_list(m.group(3))
        return ret_ty, params

    def find_function(self, suffix: str):
        matches = [name for name in self.functions
                   if (name == suffix or name.endswith("_" + suffix)) and not name.startswith("mutual_")]
        require(len(matches) == 1, f"expected unique function matching '{suffix}', found {matches}")
        return matches[0]

    def _fresh_ptr(self):
        aid = self._next_alloc_id
        self._next_alloc_id += 1
        return ("ptr", aid, ())

    def _read_val(self, env: dict, ty: str, tok: str):
        ty, tok = ty.strip(), tok.strip()
        if tok.startswith("%"):
            require(tok in env, f"undefined SSA value {tok}")
            return env[tok]
        if ty == "{ ptr, i64 }" and (literal := re.fullmatch(r"\{ ptr (@\.(?:str\d+|empty_str)), i64 (\d+) \}", tok)):
            data = self.mod.byte_strings.get(literal[1])
            require(data is not None and int(literal[2]) <= len(data), "invalid literal slice")
            return (("ptr", literal[1], ()), z3.BitVecVal(int(literal[2]), 64))
        if ty == "ptr" and (tok in self.mod.cells or tok in self.mod.byte_strings):
            return ("ptr", tok, ())
        require(tok not in ("undef", "poison"), f"indeterminate operand {ty} {tok}")
        if tok == "zeroinitializer":
            return default_value(ty, self.types)
        if tok == "null":
            return ("ptr", 0, ())
        if tok in ("true", "false"):
            return z3.BoolVal(tok == "true")
        if sm := SIZEOF_RE.fullmatch(tok):
            if ty == "i64" and sm.group(1).strip() == "double":
                return z3.BitVecVal(8, 64)
            return ("sizeof", sm.group(1).strip())
        if om := OFFSETOF_RE.fullmatch(tok):
            return ("offsetof", om.group(1).strip(), int(om.group(2)))
        if ty in ("float", "double"):
            return fp_from_llvm_const(ty, tok)
        if ty == "i1":
            return z3.BoolVal(bool(int(tok) & 1))
        if ty.startswith("i") and ty[1:].isdigit():
            return z3.BitVecVal(int(tok), int(ty[1:]))
        raise Refused("unsupported", f"unsupported constant {ty} {tok}")

    def _ptr_eq(self, p1, p2):
        if p1[0] == "ptr_ite":
            return z3.If(p1[1], self._ptr_eq(p1[2], p2), self._ptr_eq(p1[3], p2))
        if p2[0] == "ptr_ite":
            return z3.If(p2[1], self._ptr_eq(p1, p2[2]), self._ptr_eq(p1, p2[3]))
        def offset(path):
            # A pointer to field zero aliases the enclosing struct.
            while path and path[-1] == 0:
                path = path[:-1]
            return path
        return z3.BoolVal(p1[1] == p2[1] and offset(p1[2]) == offset(p2[2]))

    def _val_matches_ty(self, val, ty: str) -> bool:
        ty = ty.strip()
        if ty == "ptr":
            return is_ptr(val)
        if ty == "i1":
            return z3.is_bool(val)
        if ty.startswith("i") and ty[1:].isdigit():
            return z3.is_bv(val) and val.size() == int(ty[1:])
        if ty in ("float", "double"):
            return z3.is_fp(val)
        if ty in self.types:
            fields = self.types[ty]
            return (isinstance(val, tuple) and not is_ptr(val) and len(val) == len(fields)
                    and all(self._val_matches_ty(v, ft) for v, ft in zip(val, fields)))
        if ty.startswith("{") and ty.endswith("}"):
            fields = split_top_level_commas(ty[1:-1])
            return (isinstance(val, tuple) and not is_ptr(val) and len(val) == len(fields)
                    and all(self._val_matches_ty(v, ft) for v, ft in zip(val, fields)))
        if ty.startswith("[") and " x " in ty and ty.endswith("]"):
            n_s, elem_ty = ty[1:-1].split(" x ", 1)
            n = int(n_s.strip())
            return (isinstance(val, tuple) and not is_ptr(val) and len(val) == n
                    and all(self._val_matches_ty(v, elem_ty.strip()) for v in val))
        return False

    def _uninitialized(self, ty):
        # Keep the aggregate shape for field writes. Never supply a zero for
        # an unwritten numeric field. Scalar slots must be stored before use.
        shape = default_value(ty, self.types)
        def fresh(value):
            if is_ptr(value):
                return self._fresh_ptr()
            if isinstance(value, tuple):
                return tuple(map(fresh, value))
            return z3.FreshConst(value.sort(), "unwritten")
        return fresh(shape) if isinstance(shape, tuple) and not is_ptr(shape) else None

    def _mem_read(self, mem: dict, ptr, ty: str):
        if ptr[0] == "ptr_ite":
            _, cond, p1, p2 = ptr
            return z3_ite(cond, self._mem_read(mem, p1, ty), self._mem_read(mem, p2, ty))
        _, aid, path = ptr
        if aid in self.mod.cells:
            require(ty == "i64" and path in ((), (0,)), "invalid constant cell access")
            return z3.BitVecVal(self.mod.cells[aid], 64)
        require(aid in mem, f"load from unallocated/null pointer {ptr}")
        val = mem[aid]
        for idx in path:
            require(isinstance(val, tuple) and 0 <= idx < len(val), f"invalid GEP load path {path}")
            val = val[idx]
        # FastHs loads first field (or tag, or [1 x T] union payload) directly from struct/array base ptr without GEP 0,0
        while not self._val_matches_ty(val, ty) and isinstance(val, tuple) and not is_ptr(val) and len(val) > 0:
            # All supported targets are little-endian. FastHs lays out an
            # i128 union payload as two adjacent 64-bit storage words.
            if ty == "i128" and self._val_matches_ty(val, "[2 x i64]"):
                return z3.Concat(val[1], val[0])
            val = val[0]
        require(self._val_matches_ty(val, ty), f"uninitialized or mistyped load {ty} at {ptr}")
        return val

    def _same_shape(self, a, b) -> bool:
        if is_ptr(a) and is_ptr(b):
            return True
        if isinstance(a, tuple) and isinstance(b, tuple) and not is_ptr(a) and not is_ptr(b):
            return len(a) == len(b) and all(self._same_shape(x, y) for x, y in zip(a, b))
        if z3.is_expr(a) and z3.is_expr(b):
            return a.sort() == b.sort()
        return False

    def _mem_write(self, mem: dict, ptr, value, cond=None):
        if ptr[0] == "ptr_ite":
            _, pcond, p1, p2 = ptr
            c1 = pcond if cond is None else z3.And(cond, pcond)
            c2 = z3.Not(pcond) if cond is None else z3.And(cond, z3.Not(pcond))
            self._mem_write(mem, p1, value, c1)
            self._mem_write(mem, p2, value, c2)
            return
        _, aid, path = ptr
        require(aid in mem, f"store to unallocated/null pointer {ptr}")
        if not path:
            cur = mem[aid]
            # FastHs stores field 0 (e.g. tag i64 or head element %L0) directly to struct base ptr
            if (isinstance(cur, tuple) and not is_ptr(cur) and len(cur) > 0 and
                    not self._same_shape(value, cur) and self._same_shape(value, cur[0])):
                lst = list(cur)
                lst[0] = z3_ite(cond, value, lst[0]) if cond is not None else value
                mem[aid] = tuple(lst)
                return
            if cond is not None and cur is not None:
                mem[aid] = z3_ite(cond, value, cur)
            else:
                mem[aid] = value
            return

        def update_nested(obj, idxs, new_val):
            idx = idxs[0]
            require(isinstance(obj, tuple) and not is_ptr(obj) and 0 <= idx < len(obj),
                    f"invalid GEP store path {path}")
            lst = list(obj)
            if len(idxs) == 1:
                cur_slot = lst[idx]
                if self._val_matches_ty(cur_slot, "[2 x i64]") and self._val_matches_ty(new_val, "i128"):
                    new_val = (z3.Extract(63, 0, new_val), z3.Extract(127, 64, new_val))
                if (isinstance(cur_slot, tuple) and not is_ptr(cur_slot) and len(cur_slot) > 0 and
                        not self._same_shape(new_val, cur_slot) and self._same_shape(new_val, cur_slot[0])):
                    inner = list(cur_slot)
                    inner[0] = z3_ite(cond, new_val, inner[0]) if cond is not None else new_val
                    lst[idx] = tuple(inner)
                else:
                    lst[idx] = z3_ite(cond, new_val, cur_slot) if cond is not None else new_val
            else:
                lst[idx] = update_nested(lst[idx], idxs[1:], new_val)
            return tuple(lst)

        mem[aid] = update_nested(mem[aid], path, value)

    def _eval_intrinsic(self, name: str, typed_args: list, env: dict):
        if m := re.fullmatch(r"llvm\.(ctpop|ctlz|cttz)\.i(\d+)", name):
            op, bits = m.group(1), int(m.group(2))
            arg = self._read_val(env, f"i{bits}", typed_args[0][1])
            if op != "ctpop":
                require(len(typed_args) == 2 and typed_args[1][1] == "false", f"unsafe {name} with poison-at-zero")
            return bit_count(op, arg)
        if m := re.fullmatch(r"llvm\.bswap\.i(\d+)", name):
            bits = int(m.group(1))
            return byte_swap(self._read_val(env, f"i{bits}", typed_args[0][1]))
        if m := re.fullmatch(r"llvm\.bitreverse\.i(\d+)", name):
            bits = int(m.group(1))
            return bit_reverse(self._read_val(env, f"i{bits}", typed_args[0][1]))
        if m := re.fullmatch(r"llvm\.(fshl|fshr)\.i(\d+)", name):
            op, bits = m.group(1), int(m.group(2))
            a = self._read_val(env, f"i{bits}", typed_args[0][1])
            b = self._read_val(env, f"i{bits}", typed_args[1][1])
            amt = self._read_val(env, f"i{bits}", typed_args[2][1]) & (bits - 1)
            wide = z3.Concat(a, b)
            amt_w = z3.ZeroExt(bits, amt)
            if op == "fshl":
                return z3.Extract(2 * bits - 1, bits, wide << amt_w)
            return z3.Extract(bits - 1, 0, z3.LShR(wide, amt_w))
        if m := re.fullmatch(r"llvm\.(smax|smin|umax|umin)\.i(\d+)", name):
            op, bits = m.group(1), int(m.group(2))
            a = self._read_val(env, f"i{bits}", typed_args[0][1])
            b = self._read_val(env, f"i{bits}", typed_args[1][1])
            cmp_map = {"smax": a > b, "smin": a < b, "umax": z3.UGT(a, b), "umin": z3.ULT(a, b)}
            return z3.If(cmp_map[op], a, b)
        if m := re.fullmatch(r"llvm\.abs\.i(\d+)", name):
            bits = int(m.group(1))
            a = self._read_val(env, f"i{bits}", typed_args[0][1])
            return z3.If(a < 0, -a, a)
        if m := re.fullmatch(r"llvm\.fabs\.(f32|f64)", name):
            ty = "float" if m.group(1) == "f32" else "double"
            return z3.fpAbs(self._read_val(env, ty, typed_args[0][1]))
        if m := re.fullmatch(r"llvm\.sqrt\.(f32|f64)", name):
            ty = "float" if m.group(1) == "f32" else "double"
            return z3.fpSqrt(RNE, self._read_val(env, ty, typed_args[0][1]))
        raise Refused("unsupported", f"unmodeled intrinsic {name}")

    def _eval_cast(self, op: str, src_ty: str, tok: str, dst_ty: str, env: dict):
        val = self._read_val(env, src_ty, tok)
        if op == "ptrtoint" and src_ty == "ptr" and dst_ty == "i64":
            # Only explicit, concrete base addresses of packed test fixtures.
            # An allocation number in the generic model is not an address.
            require(is_ptr(val) and val[0] == "ptr" and isinstance(val[1], tuple)
                    and len(val[1]) == 2 and val[1][0] == "packed_f64"
                    and type(val[1][1]) is int and len(val[2]) == 1,
                    "unmodeled pointer address")
            address = val[1][1] + val[2][0]*8
            require(0 < address < 2**64 and address % 8 == 0, "invalid packed address")
            return z3.BitVecVal(address, 64)
        if op == "trunc":
            dst_bits = int(dst_ty[1:])
            low = z3.Extract(dst_bits - 1, 0, val)
            return (low == 1) if dst_bits == 1 else low
        if op in ("zext", "sext"):
            src_bits, dst_bits = int(src_ty[1:]), int(dst_ty[1:])
            if src_bits == 1:
                val = z3.If(val, z3.BitVecVal(1, 1), z3.BitVecVal(0, 1))
            return (z3.ZeroExt if op == "zext" else z3.SignExt)(dst_bits - src_bits, val)
        if op == "fpext":
            return z3.fpToFP(RNE, val, F64)
        if op == "fptrunc":
            return z3.fpToFP(RNE, val, F32)
        if op == "sitofp":
            sort = F32 if dst_ty == "float" else F64
            return z3.fpSignedToFP(RNE, val, sort)
        if op == "uitofp":
            sort = F32 if dst_ty == "float" else F64
            return z3.fpUnsignedToFP(RNE, val, sort)
        if op == "fptosi":
            return z3.fpToSBV(RTZ, val, z3.BitVecSort(int(dst_ty[1:])))
        if op == "fptoui":
            return z3.fpToUBV(RTZ, val, z3.BitVecSort(int(dst_ty[1:])))
        if op == "bitcast":
            if src_ty == "float" and dst_ty == "i32":
                return z3.fpToIEEEBV(val)
            if src_ty == "double" and dst_ty == "i64":
                return z3.fpToIEEEBV(val)
            if src_ty == "i32" and dst_ty == "float":
                return z3.fpBVToFP(val, F32)
            if src_ty == "i64" and dst_ty == "double":
                return z3.fpBVToFP(val, F64)
            if src_ty == dst_ty:
                return val
        raise Refused("unsupported", f"unmodeled cast {op} {src_ty} to {dst_ty}")

    def call_checked(self, name, args):
        """For unrestricted probes, require syntactically complete exploration.

        Probes with a restricted domain use call and prove non-truncation
        on that domain explicitly.
        """
        ok, value, truncated, _ = self.call(name, args)
        require(z3.is_false(z3.simplify(truncated)), f"possible truncation in {name}")
        return ok, value

    def call(self, name: str, args: list, *, mem: dict = None, stack: tuple = (), caller_path=True):
        """Symbolically execute function `name` on symbolic `args`.

        Returns (returned_cond, result_val, truncated_cond, out_mem).
        """
        require(name in self.functions, f"external call to {name}")
        require(len(stack) < self.max_call_depth, f"call depth exceeded at {name}")
        self.visited.add(name)
        fun = self.functions[name]
        ret_ty, params = self.parse_sig(fun)
        if name in stack:
            if self.max_loop_iters == 0:
                raise Refused("unsupported", f"recursive call to {name}")
            if stack.count(name) > self.max_loop_iters:
                dflt = default_value(ret_ty, self.types) if ret_ty != "void" else None
                return z3.BoolVal(False), dflt, z3.BoolVal(True), (dict(mem) if mem is not None else {})
        require(len(params) == len(args), f"arity mismatch for {name}: expected {len(params)}, got {len(args)}")

        # Only reinterpret the exact word-sized record layout emitted for promoted boxes.
        boxes = {}
        for block in fun.blocks.values():
            for line in block:
                if "%box_" in line and (m := re.search(r"getelementptr inbounds (%\w+), ptr (%box_\w+),", line)):
                    require(boxes.setdefault(m[2], m[1]) == m[1], "inconsistent promoted box type")
        env0 = {pname: arg for (_, pname), arg in zip(params, args)}
        # Preserve symbolic stride tags for external models. When executing
        # the actual LLVM accessor, its integer multiplication needs bytes.
        stride = {"fh_packed_known": 2, "fh_list_slice": 3, "fh_list_reverse": 1}.get(name)
        if stride is not None and len(args) == stride+1 and isinstance(args[stride], tuple):
            require(args[stride] == ("sizeof", "i64"), "unsupported packed stride")
            env0[params[stride][1]] = z3.BitVecVal(8, 64)
        mem0 = dict(mem) if mem is not None else {}

        steps = [self.max_steps]
        # Worklist item: (label, prev_label, visit_counts, env, mem, path_cond)
        todo = [(fun.start, None, {}, env0, mem0, z3.BoolVal(True))]
        returned = z3.BoolVal(False)
        truncated = z3.BoolVal(False)
        result = default_value(ret_ty, self.types) if ret_ty != "void" else None
        out_mem = dict(mem0)

        while todo:
            label, prev_label, visits, env, cur_mem, path = todo.pop()
            count = visits.get(label, 0)
            if count > self.max_loop_iters:
                if self.max_loop_iters == 0:
                    raise Refused("unsupported", f"loop detected at {name}:{label}")
                truncated = z3.Or(truncated, path)
                continue
            next_visits = dict(visits)
            next_visits[label] = count + 1

            lines = fun.blocks[label]
            steps[0] -= len(lines)
            require(steps[0] >= 0, f"symbolic execution step budget exceeded in {name}")

            def push(target, cond):
                next_path = z3.simplify(z3.And(path, cond))
                if z3.is_false(next_path):
                    return
                todo.append((target, label, next_visits, dict(env), dict(cur_mem), next_path))

            trapped = False
            # All PHIs read the predecessor environment simultaneously (including backedges).
            incoming_env = dict(env) if " = phi " in lines[0] else None
            for line in lines[:-1]:
                if TRAP_RE.fullmatch(line):
                    if self.traps is not None:
                        self.traps.append((z3.simplify(z3.And(caller_path, path)), line))
                    trapped = True
                    break
                if MEM_OP_RE.fullmatch(line):
                    continue
                if st := STORE_RE.fullmatch(line):
                    sty, sval_tok, sptr_tok = st.groups()
                    self._mem_write(cur_mem, env[sptr_tok], self._read_val(env, sty, sval_tok))
                    continue
                # Void call without assignment
                if cm := CALL_RE.fullmatch(line):
                    c_ret, callee, c_args_s = cm.groups()
                    require(c_ret == "void", f"discarded non-void call: {line}")
                    typed = parse_typed_arg_list(c_args_s)
                    actuals = [self._read_val(env, t, v) for t, v in typed]
                    if callee in self.external_models:
                        ok, _, cur_mem = self.external_models[callee](actuals, cur_mem, z3.And(caller_path, path))
                        path = z3.And(path, ok)
                    else:
                        ok, _, trunc, cur_mem = self.call(callee, actuals, mem=cur_mem, stack=stack + (name,),
                                                        caller_path=z3.And(caller_path, path)
                                                        if self.external_models or self.traps is not None else True)
                        truncated = z3.Or(truncated, z3.And(path, trunc))
                        path = z3.And(path, ok)
                    if z3.is_false(z3.simplify(path)):
                        trapped = True
                        break
                    continue

                am = ASSIGN.fullmatch(line)
                require(am is not None, f"unsupported statement in {name}: {line}")
                dst, rhs = am.groups()

                if al := ALLOCA_RE.fullmatch(rhs):
                    ptr = self._fresh_ptr()
                    ty = al[1].strip()
                    if dst.startswith("%packed_"):
                        shape = re.fullmatch(r"\[(\d+) x i64\]", ty)
                        require(shape and 1 <= int(shape[1]) <= 512 and rhs.endswith(", align 8"),
                                "invalid private array slot")
                        ptr = ("ptr", ("packed_i64", ptr[1]), (0,))
                    if dst in boxes:
                        layout = self.types[boxes[dst]]
                        require(all(ft in ("i64", "ptr") for ft in layout)
                                and ty == f"[{len(layout) * 8} x i8]", "unexpected promoted box size")
                        ty = boxes[dst]
                    cur_mem[ptr[1]] = self._uninitialized(ty)
                    env[dst] = ptr
                elif ld := LOAD_RE.fullmatch(rhs):
                    lty, lptr = ld.groups()
                    ptr = env[lptr]
                    if ptr[0] == "ptr" and ptr[1] in self.mod.byte_strings:
                        offset = ptr[2][0] if ptr[2] else 0
                        data = self.mod.byte_strings[ptr[1]]
                        require(lty == "i8" and len(ptr[2]) <= 1 and 0 <= offset < len(data),
                                "invalid byte slice load")
                        env[dst] = z3.BitVecVal(data[offset], 8)
                    elif isinstance(ptr, tuple) and ptr[0] == "literal_byte":
                        require(lty == "i8", "non-byte string load")
                        _, data, index = ptr
                        # An out-of-object load must fail TV even when both versions do it.
                        truncated = z3.Or(truncated, z3.And(path, z3.UGE(index, len(data))))
                        byte = z3.BitVecVal(data[0], 8)
                        for i, v in enumerate(data[1:], 1):
                            byte = z3.If(index == i, z3.BitVecVal(v, 8), byte)
                        env[dst] = byte
                    else:
                        env[dst] = self._mem_read(cur_mem, ptr, lty.strip())
                elif gp := GEP_RE.fullmatch(rhs):
                    base_ty, base_ptr_tok, idx_s = gp.groups()
                    if base_ptr_tok.startswith("@"):
                        require(base_ty == "i8" and base_ptr_tok in self.mod.byte_strings
                                and re.fullmatch(rf"i64 {VALUE}", idx_s), "unsupported literal GEP")
                        index = self._read_val(env, "i64", idx_s[4:])
                        env[dst] = ("literal_byte", self.mod.byte_strings[base_ptr_tok], index)
                        continue
                    base_ptr = env[base_ptr_tok] if base_ptr_tok.startswith("%") else ("ptr", 0, ())
                    idxs = split_top_level_commas(idx_s)
                    # Support struct field GEPs: getelementptr %T, ptr %p, i32 0, i32 k
                    def packed(p):
                        return (p[0] == "ptr" and isinstance(p[1], tuple)
                                and p[1][:1] in (("packed_f64",), ("packed_i64",)))
                    if packed(base_ptr) or (base_ptr[0] == "ptr_ite" and base_ty == "i8"):
                        # Only explicitly tagged, concrete-length fixture buffers.
                        # The low-level checked list accessor uses byte offsets.
                        require(len(idxs) == 1 and idxs[0].startswith("i64 "),
                                "unsupported packed offset")
                        off = z3.simplify(self._read_val(env, "i64", idxs[0].split()[1]))
                        def address(p, guard, delta):
                            if p[0] == "ptr_ite":
                                _, test, a, b = p
                                yes = z3.simplify(z3.And(guard, test))
                                no = z3.simplify(z3.And(guard, z3.Not(test)))
                                def refine(value):
                                    atom = test.arg(0) if z3.is_not(test) else test
                                    truth = z3.BoolVal(value != z3.is_not(test))
                                    return z3.simplify(z3.substitute(delta, (atom, truth)))
                                if z3.is_false(yes):
                                    return address(b, no, refine(False))
                                if z3.is_false(no):
                                    return address(a, yes, refine(True))
                                return z3_ite(test, address(a, yes, refine(True)), address(b, no, refine(False)))
                            require(packed(p) and len(p[2]) == 1, "unsupported packed pointer")
                            element = "double" if p[1][0] == "packed_f64" else "i64"
                            require(base_ty in ("i8", element), "packed element mismatch")
                            require(z3.is_bv_value(delta), "symbolic packed offset")
                            offset = delta.as_signed_long()
                            if base_ty == "i8":
                                require(offset % 8 == 0, "misaligned packed offset")
                                offset //= 8
                            index = p[2][0] + offset
                            require(0 <= index < len(cur_mem[p[1]]), "packed GEP outside fixture")
                            return ("ptr", p[1], (index,))
                        env[dst] = address(base_ptr, z3.BoolVal(True), off)
                    elif base_ptr[0] == "ptr" and base_ptr[1] in self.mod.byte_strings:
                        require(not base_ptr[2] and base_ty == "i8" and len(idxs) == 1
                                and idxs[0].startswith("i64 "), "unsupported literal offset")
                        index = z3.simplify(self._read_val(env, "i64", idxs[0].split()[1]))
                        data = self.mod.byte_strings[base_ptr[1]]
                        if z3.is_bv_value(index):
                            require(index.as_long() <= len(data), "invalid literal offset")
                            env[dst] = ("ptr", base_ptr[1], (index.as_long(),))
                        else:
                            # The same checked byte load as a direct @.strN
                            # GEP, after extracting the pointer from a Str.
                            env[dst] = ("literal_byte", data, index)
                    elif len(idxs) >= 2 and idxs[0].split()[1] == "0":
                        field_path = tuple(int(x.split()[1]) for x in idxs[1:])
                        require(base_ptr[0] == "ptr" and min(field_path) >= 0, "unsupported GEP base or index")
                        env[dst] = (base_ptr[0], base_ptr[1], base_ptr[2] + field_path)
                    elif len(idxs) == 1 and idxs[0].split()[1] == "0":
                        env[dst] = base_ptr
                    else:
                        raise Refused("unsupported", f"unsupported pointer arithmetic GEP in {name}: {rhs}")
                elif ev := EV_RE.fullmatch(rhs):
                    agg = env[ev.group(2)]
                    for idx in (int(x.strip()) for x in ev.group(3).split(",")):
                        agg = agg[idx]
                    env[dst] = agg
                elif iv := IV_RE.fullmatch(rhs):
                    agg_ty, agg_tok, elem_ty, elem_tok, idxs_s = iv.groups()
                    agg = (self._uninitialized(agg_ty) if agg_tok in ("undef", "poison")
                           else self._read_val(env, agg_ty, agg_tok))
                    elem = self._read_val(env, elem_ty, elem_tok)
                    idxs = [int(x.strip()) for x in idxs_s.split(",")]
                    def set_idx(obj, path_idxs, val):
                        lst = list(obj)
                        if len(path_idxs) == 1:
                            lst[path_idxs[0]] = val
                        else:
                            lst[path_idxs[0]] = set_idx(lst[path_idxs[0]], path_idxs[1:], val)
                        return tuple(lst)
                    env[dst] = set_idx(agg, idxs, elem)
                elif ph := PHI_RE.fullmatch(rhs):
                    pty, entries_s = ph.groups()
                    chosen = [v.strip() for v, lbl in PHI_ENTRY_RE.findall(entries_s) if lbl == prev_label]
                    require(len(chosen) == 1, f"incomplete phi in {name}:{label} from {prev_label}: {rhs}")
                    require(incoming_env is not None, "phi outside block prefix")
                    env[dst] = self._read_val(incoming_env, pty.strip(), chosen[0])
                elif fb := FP_BIN_RE.fullmatch(rhs):
                    fop, fty, fa, fb_arg = fb.groups()
                    va, vb = self._read_val(env, fty, fa), self._read_val(env, fty, fb_arg)
                    fmap = {"fadd": z3.fpAdd, "fsub": z3.fpSub, "fmul": z3.fpMul, "fdiv": z3.fpDiv}
                    env[dst] = fmap[fop](RNE, va, vb)
                elif fn := FP_NEG_RE.fullmatch(rhs):
                    env[dst] = z3.fpNeg(self._read_val(env, fn.group(1), fn.group(2)))
                elif fc := FCMP_RE.fullmatch(rhs):
                    fpred, fty, fa, fb_arg = fc.groups()
                    env[dst] = eval_fcmp(fpred, self._read_val(env, fty, fa), self._read_val(env, fty, fb_arg))
                elif ca := CAST_RE.fullmatch(rhs):
                    env[dst] = self._eval_cast(ca.group(1), ca.group(2), ca.group(3), ca.group(4), env)
                elif cm := CALL_RE.fullmatch(rhs):
                    c_ret, callee, c_args_s = cm.groups()
                    typed = parse_typed_arg_list(c_args_s)
                    if callee.startswith("llvm."):
                        env[dst] = self._eval_intrinsic(callee, typed, env)
                    elif callee == "fh_alloc":
                        ptr = self._fresh_ptr()
                        # If size is `ptrtoint (ptr getelementptr (%T, ptr null, i64 1) to i64)`, initialize %T struct!
                        if typed and (sm := SIZEOF_RE.fullmatch(typed[0][1].strip())):
                            cur_mem[ptr[1]] = self._uninitialized(sm.group(1).strip())
                        else:
                            cur_mem[ptr[1]] = None
                        env[dst] = ptr
                    elif callee == "fh_list_tail":
                        # Linked-list tail: xs = (head_ptr, span); when span == 0 load field 1 of cons cell
                        xs_val = self._read_val(env, typed[0][0], typed[0][1])
                        head_ptr, span_bv = xs_val[0], xs_val[1]
                        tail_off = self._read_val(env, typed[2][0], typed[2][1])
                        require(isinstance(tail_off, tuple) and tail_off[0] == "offsetof",
                                f"unsupported fh_list_tail offset {tail_off}")
                        require(z3.is_true(z3.simplify(span_bv == 0)), "packed list tail not modeled")
                        field_idx = tail_off[2]
                        def append_field(p):
                            if p[0] == "ptr_ite":
                                return ("ptr_ite", p[1], append_field(p[2]), append_field(p[3]))
                            return (p[0], p[1], p[2] + (field_idx,))
                        env[dst] = self._mem_read(cur_mem, append_field(head_ptr), "%fast.list")
                    elif callee in self.external_models:
                        actuals = [self._read_val(env, t, v) for t, v in typed]
                        ok, val, cur_mem = self.external_models[callee](actuals, cur_mem, z3.And(caller_path, path))
                        path = z3.And(path, ok)
                        env[dst] = val
                    else:
                        actuals = [self._read_val(env, t, v) for t, v in typed]
                        ok, val, trunc, cur_mem = self.call(callee, actuals, mem=cur_mem, stack=stack + (name,),
                                                        caller_path=z3.And(caller_path, path)
                                                        if self.external_models or self.traps is not None else True)
                        truncated = z3.Or(truncated, z3.And(path, trunc))
                        path = z3.And(path, ok)
                        env[dst] = val
                    # A non-returning checked access has no pointer to
                    # dereference. Keep any truncation recorded above.
                    if z3.is_false(z3.simplify(path)):
                        trapped = True
                        break
                elif sl := SELECT.fullmatch(rhs):
                    bits = int(sl[2])
                    c = self._read_val(env, "i1", sl[1])
                    a = self._read_val(env, f"i{bits}", sl[3])
                    b = self._read_val(env, f"i{bits}", sl[4])
                    env[dst] = z3.If(c, a, b)
                elif rhs.startswith("select "):
                    # Generalized select for float/double/struct/ptr
                    sm = re.fullmatch(r"select\s+i1\s+([^,]+),\s*(.+?)\s+([^,]+),\s*(.+?)\s+(.+)", rhs)
                    require(sm is not None, f"unsupported select: {rhs}")
                    c = self._read_val(env, "i1", sm[1])
                    a = self._read_val(env, sm[2], sm[3])
                    b = self._read_val(env, sm[4], sm[5])
                    env[dst] = z3_ite(c, a, b)
                elif bm := BINARY.fullmatch(rhs):
                    op, bits = bm[1], int(bm[2])
                    require(op in OPS, f"unsupported binary op: {rhs}")
                    va = self._read_val(env, f"i{bits}", bm[3])
                    vb = self._read_val(env, f"i{bits}", bm[4])
                    env[dst] = OPS[op](va, vb)
                elif pc := PTR_CMP_RE.fullmatch(rhs):
                    op_p, pa, pb = pc.groups()
                    va = env[pa] if pa.startswith("%") else ("ptr", 0, ())
                    vb = env[pb] if pb.startswith("%") else ("ptr", 0, ())
                    eq_p = self._ptr_eq(va, vb)
                    env[dst] = eq_p if op_p == "eq" else z3.Not(eq_p)
                elif ic := COMPARE.fullmatch(rhs):
                    op, bits = ic[1], int(ic[2])
                    require(op in CMP, f"unsupported icmp op: {rhs}")
                    va = self._read_val(env, f"i{bits}", ic[3])
                    vb = self._read_val(env, f"i{bits}", ic[4])
                    env[dst] = CMP[op](va, vb)
                else:
                    raise Refused("unsupported", f"unmodeled instruction in {name}: {line}")

            if trapped:
                continue

            term = lines[-1]
            if term == "unreachable":
                raise Refused("unsupported", f"unreachable without modeled trap in {name}")
            if rm := RET_RE.fullmatch(term):
                rest = rm.group(1).strip()
                if rest == "void":
                    returned = z3.Or(returned, path)
                else:
                    rt_pair = parse_typed_arg_list(rest)
                    require(len(rt_pair) == 1, f"invalid ret: {term}")
                    val = self._read_val(env, rt_pair[0][0], rt_pair[0][1])
                    # Outside 'returned' the result is unspecified. Keep the
                    # first actual return as the default for pointer values
                    # so a symbolic branch does not fabricate a null base.
                    first_view = z3.is_false(returned) and (is_ptr(val) or rt_pair[0][0] == "%fast.list")
                    result = val if first_view else z3_ite(path, val, result)
                    returned = z3.Or(returned, path)
                for k, v in cur_mem.items():
                    if k in out_mem and out_mem[k] is not None and v is not None:
                        out_mem[k] = z3_ite(path, v, out_mem[k])
                    elif v is not None:
                        out_mem[k] = v
            elif jm := JUMP.fullmatch(term):
                push(jm[1], z3.BoolVal(True))
            elif br := BRANCH.fullmatch(term):
                cond = self._read_val(env, "i1", br[1])
                push(br[2], cond)
                push(br[3], z3.Not(cond))
            elif sw := SWITCH.fullmatch(term):
                bits = int(sw[1])
                key = self._read_val(env, f"i{bits}", sw[2])
                other = z3.BoolVal(True)
                for c in CASE.finditer(sw[4]):
                    t = (key == z3.BitVecVal(int(c[2]), bits))
                    push(c[3], t)
                    other = z3.And(other, z3.Not(t))
                push(sw[3], other)
            else:
                raise Refused("unsupported", f"unsupported terminator in {name}: {term}")

        return returned, result, truncated, out_mem


def self_test(ledger: ProofLedger | None = None) -> dict:
    """Self-test the extended symbolic executor (BV, i128, FP32/FP64, structs, slots, loops, mutants)."""
    ir = """
%Pair = type { i64, i64 }
declare ptr @fast_rt_alloc(i64)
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

define internal %Pair @make_swap(i64 %a, i64 %b) {
entry:
  %slot = alloca %Pair, align 8
  %p0 = getelementptr inbounds %Pair, ptr %slot, i32 0, i32 0
  store i64 %b, ptr %p0
  %p1 = getelementptr inbounds %Pair, ptr %slot, i32 0, i32 1
  store i64 %a, ptr %p1
  %v = load %Pair, ptr %slot
  ret %Pair %v
}

define internal double @fp_double_neg(double %x) {
entry:
  %n1 = fneg double %x
  %n2 = fneg double %n1
  ret double %n2
}

define internal i128 @wide_mul_add(i64 %a, i64 %b) {
entry:
  %xa = zext i64 %a to i128
  %xb = zext i64 %b to i128
  %p = mul i128 %xa, %xb
  ret i128 %p
}

define internal i64 @countdown_sum(i64 %n) {
entry:
  %si = alloca i64, align 8
  %sa = alloca i64, align 8
  store i64 %n, ptr %si
  store i64 0, ptr %sa
  br label %head
head:
  %i = load i64, ptr %si
  %done = icmp sle i64 %i, 0
  br i1 %done, label %exit, label %body
body:
  %a = load i64, ptr %sa
  %na = add i64 %a, %i
  %ni = sub i64 %i, 1
  store i64 %na, ptr %sa
  store i64 %ni, ptr %si
  br label %head
exit:
  %res = load i64, ptr %sa
  ret i64 %res
}
"""
    mod = parse_module(ir)
    ex = SymbolicExecutor(mod)
    if ledger is None:
        ledger = ProofLedger()

    # 1. Struct + GEP + load/store test
    a, b = z3.BitVecs("a b", 64)
    ret_ok, pair, trunc, _ = ex.call("make_swap", [a, b])
    ledger.prove_valid("symexec", "struct_swap_exact",
                       z3.And(ret_ok, z3.Not(trunc), pair[0] == b, pair[1] == a))

    # 2. FP double negation in the SMT floating-point model (no NaN payload claim)
    x = z3.FP("x", F64)
    ret_ok, res = ex.call_checked("fp_double_neg", [x])
    ledger.prove_valid("symexec", "fp64_double_neg_bitexact",
                       z3.And(ret_ok, z3.fpToIEEEBV(res) == z3.fpToIEEEBV(x)), logic="QF_FPBV")

    # 3. 128-bit widening multiplication commutativity
    ret1, r1 = ex.call_checked("wide_mul_add", [a, b])
    ret2, r2 = ex.call_checked("wide_mul_add", [b, a])
    ledger.prove_valid("symexec", "i128_mul_commutative", z3.And(ret1, ret2, r1 == r2))

    # 4. Bounded loop unrolling (n <= 6) matches n*(n+1)/2
    ex_loop = SymbolicExecutor(mod, max_loop_iters=8)
    n = z3.BitVec("n", 64)
    ret_ok, s, trunc, _ = ex_loop.call("countdown_sum", [n])
    dom = z3.And(n >= 0, n <= 6)
    ledger.prove_valid("symexec", "bounded_loop_sum_exact",
                       z3.Implies(dom, z3.And(ret_ok, z3.Not(trunc), s == (n * (n + 1)) / 2)),
                       kind="bounded")

    # 5. Negative mutant control: false theorem must produce SAT counterexample
    ledger.prove_sat("symexec", "mutant_swap_wrong_order",
                     z3.Not(pair[0] == a))
    return ledger.summary()


if __name__ == "__main__":
    print("symexec self-test:", self_test())
