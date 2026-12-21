"""Fail-closed resource analysis of verified, pre-LLVM-optimization FastHs IR.

Each summary describes the caller's region, not total bytes allocated over time.
Only a small closed subset of instructions and foreign contracts is admitted.
"""
from dataclasses import dataclass
from functools import lru_cache
import hashlib
import json
import re


class Inconclusive(ValueError):
    """The profile has no model that would establish the requested property."""


class Violation(ValueError):
    """A requested budget or invariant is exceeded by the conservative analysis."""


class MayBlock(Inconclusive):
    def __init__(self, path):
        self.path = path
        super().__init__("potentially blocking operation: " + " -> ".join(path))


# These are the runtime constants for the target compiled by verify.py.
# ABI/effect contracts and inline allocator must be re-reviewed on change.
# Canonical JSON and the emitted LF-delimited definition are hashed, respectively.
CONTRACT_SHA256 = "de776dcaf0ffefb6a873ef2f6d0ffed5495708765ef1fde05838b7e50b2bf071"
ALLOCATOR_SHA256 = "ebe679075e0f1938d7c440055942a923b71c7435c1089cd84ae910a1675ecabd"
POOL = 1 << 30
DEPTH = 256
ENTER = "fast_rt_region_enter"
CHECK = "fast_rt_region_check"
EXIT = "fast_rt_region_exit"
ALLOC = "fast_rt_alloc"
INIT = "fast_rt_init"
FLUSH = "fast_rt_flush"
RUNTIME = {
    ENTER: ("void", ["i64"], "reserve", False),
    CHECK: ("void", ["i64"], "none", False),
    EXIT: ("void", [], "none", False),
    ALLOC: ("ptr", ["i64"], "region", False),
    INIT: ("void", ["i32", "ptr"], "platform", False),
    FLUSH: ("void", [], "none", True),
}
# Only used for diagnostics. Any other unmodelled call also fails closed.
BLOCKING = re.compile(r"fast_rt_(?:print_int|read_int|put_\w+|h_get_(?:char|line|contents)|"
                      r"h_flush|open_\w+|read_file|write_file|channel_(?:send|receive|batch)|"
                      r"system|sleep|panic|close)")
PURE = set(("add sub mul shl lshr ashr and or xor icmp select phi fcmp fneg fadd fsub "
            "fmul fdiv sext zext trunc fpext fptrunc sitofp uitofp bitcast "
            "insertvalue extractvalue load store getelementptr").split())
SCALAR = {"i1": 1, "i8": 1, "i16": 2, "i32": 4, "i64": 8, "float": 4, "double": 8, "ptr": 8}
NAME = r"[a-zA-Z_.$][\w.$]*"
CALL = re.compile(rf"(?:tail )?call (?:fastcc )?(.+?) @({NAME})\((.*)\)")
DEF = re.compile(rf"define (internal )?.*?@({NAME})\(.*\).*\{{")


def size(arg):
    m = re.fullmatch(r"i64 (-?[0-9]+)", arg)
    if m:
        n = int(m[1])
        if n < 0 or n >= 2 ** 63:
            raise Violation("invalid allocation size or region capacity")
        return n
    # llvmStride emits a target-dependent constant GEP. Only scalar strides
    # shared by the four 64-bit targets have a model here.
    m = re.fullmatch(r"i64 ptrtoint \(ptr getelementptr \((\w+), ptr null, i64 1\) to i64\)", arg)
    if m and m[1] in SCALAR:
        return SCALAR[m[1]]
    raise Inconclusive("input-dependent size or unmodelled ABI stride: " + arg)


def functions(ir):
    defs = {}
    public = set()
    lines = iter(ir.splitlines())
    for line in lines:
        if not line.startswith("define "):
            continue
        match = DEF.fullmatch(line)
        if not match or match[2] in defs:
            raise Inconclusive("unsupported/duplicate definition: " + line)
        name = match[2]
        if not match[1]:
            public.add(name)
        blocks = defs[name] = {}
        label = None
        constants = {}
        for raw in lines:
            ins = raw.strip()
            if ins == "}":
                break
            if not ins or ins.startswith(";"):
                continue
            if ins.endswith(":"):
                label = ins[:-1]
                if label in blocks:
                    raise Inconclusive("duplicate basic block")
                blocks[label] = []
                continue
            if label is None:
                label = "entry"
                blocks[label] = []
            # Match only the assignment prefix, never arbitrary embedded text.
            op = re.sub(r"^%[\w.]+ = ", "", ins)
            # FastHs emits static region capacities as arithmetic on
            # literals. Propagate only unflagged i64 SSA operations, with
            # the same modular semantics as the emitted instructions.
            expr = re.fullmatch(r"(%\w+) = (mul|add|sub) i64 ([%\w-]+), ([%\w-]+)", ins)
            if expr:
                var, opcode, a, b = expr.groups()
                a, b = constants.get(a, a), constants.get(b, b)
                if re.fullmatch(r"-?\d+", a) and re.fullmatch(r"-?\d+", b):
                    x, y = int(a), int(b)
                    n = {"mul": x * y, "add": x + y, "sub": x - y}[opcode]
                    constants[var] = str((n + 2**63) % 2**64 - 2**63)
            if op.startswith(("call ", "tail call ")):
                op = re.sub(r"(?<=i64 )%\w+(?=\)$)", lambda m: constants.get(m[0], m[0]), op)
            if op.startswith("switch "):
                for row in lines:
                    op += " " + row.strip()
                    if row.strip() == "]":
                        break
            blocks[label].append(op)
        else:
            raise Inconclusive("unterminated definition: " + name)
    return defs, public


@dataclass
class Summary:
    consumed: int = 0   # max permanent bump on return to caller
    span: int = 0       # max extent needed, including nested reservations
    depth: int = 0      # additional live regions
    requires_region: bool = False
    allocates: bool = False  # also includes region reservations


def analyze(ir, entry, contracts, *, pool=POOL, bounds=None, parsed=None):
    canonical = json.dumps(contracts, sort_keys=True, separators=(",", ":")).encode()
    if hashlib.sha256(canonical).hexdigest() != CONTRACT_SHA256:
        raise Inconclusive("missing or unreviewed runtime contracts")
    defs, public = parsed if parsed is not None else functions(ir)
    if not 0 < pool < 2 ** 63:
        raise Violation("invalid runtime pool size")
    if entry not in public or entry in RUNTIME or entry == "fh_alloc":
        raise Inconclusive("entry must be fast_main or a public scalar export")
    runtime = set()
    graph = {}
    loops = set()
    visiting = []
    visits = 0

    def interval(name, arg):
        if bounds is not None and re.fullmatch(r"i64 %[\w.]+", arg):
            return bounds(name, arg[4:])
        n = size(arg)
        return n, n

    def require_contract(name):
        ret, args, allocation, blocking = RUNTIME[name]
        item = contracts.get("symbols", {}).get(name, {})
        abi = {"return": ret, "args": args, "calling_convention": "c"}
        if (contracts.get("schema") != 1 or item.get("abi") != abi or
                item.get("allocation") != allocation or item.get("blocking") is not blocking or
                item.get("threading") != "single_owner" or not item.get("ownership") or
                not item.get("lifetime") or not isinstance(item.get("buffer_lengths"), dict) or
                not isinstance(item.get("preconditions"), list) or name in defs):
            raise Inconclusive("missing or incompatible runtime contract: " + name)
        runtime.add(name)

    def allocator():
        # Model either fast or slow path as one bump, once the complete
        # definition (including alignment and branch conditions) matches.
        m = re.search(r"^define internal ptr @fh_alloc\(.*?^}", ir, re.S | re.M)
        if not m or hashlib.sha256(m[0].encode()).hexdigest() != ALLOCATOR_SHA256:
            raise Inconclusive("unknown inline allocator")
        require_contract(ALLOC)
        graph["fh_alloc"] = [ALLOC]

    @lru_cache(None)
    def function(name):
        nonlocal visits
        if name in visiting:
            raise Inconclusive("recursive call without a static depth bound: " + name)
        if name not in defs:
            raise Inconclusive("unknown or potentially blocking external: " + name)
        visiting.append(name)
        blocks = defs[name]
        calls = set()
        result = Summary()
        seen = set()
        returned = False

        def walk(label, stack, path):
            nonlocal visits, returned
            if label in path:
                if path[label] != stack:
                    raise Inconclusive("loop changes the live region or grows its cursor in " + name)
                loops.add(name)
                return
            if (label, stack) in seen:
                return
            visits += 1
            if visits > 100000:
                raise Inconclusive("analysis state limit reached")
            seen.add((label, stack))
            path = {**path, label: stack}
            code = blocks.get(label, [])
            if not code:
                raise Inconclusive("missing block: " + label)
            for op in code[:-1]:
                tag = op.split()[0]
                if tag in PURE:
                    if re.search(r"\b(atomic|volatile)\b", op):
                        raise Inconclusive("unmodelled memory ordering: " + op)
                    # Writes to allocator globals are never invisible effects.
                    if "@" in op and op != "load i8, ptr @fast_rt_io_err_flag":
                        raise Inconclusive("unmodelled global access: " + op)
                    continue
                if tag == "alloca" and label == "entry" and "," not in op:
                    continue
                # Periodic reductions use a positive constant divisor. The
                # mandatory integer guard proof also covers each such site.
                if tag in ("sdiv", "srem"):
                    division = re.fullmatch(r"s(?:div|rem) i64 (?:%[\w.]+|-?\d+), (\d+)", op)
                    if division and 0 < int(division[1]) < 1 << 63:
                        continue
                m = CALL.fullmatch(op)
                if not m:
                    raise Inconclusive(name + ": unsupported instruction or indirect call: " + op)
                ret, callee, arg = m.groups()
                calls.add(callee)
                if callee in ("llvm.ctlz.i64", "llvm.cttz.i64", "llvm.ctpop.i64"):
                    # The zero case must be defined. A backend libcall would
                    # still have to pass the closed native call-graph check.
                    suffix = "" if callee == "llvm.ctpop.i64" else ", i1 false"
                    if (ret != "i64" or callee in defs or
                            not re.fullmatch(r"i64 (?:%[\w.]+|-?\d+)" + suffix, arg)):
                        raise Inconclusive("unsupported bit count: " + op)
                    continue
                used, cap = stack[-1]
                if BLOCKING.fullmatch(callee) and callee not in defs:
                    raise MayBlock([*visiting, callee])
                if callee in RUNTIME:
                    require_contract(callee)
                    if ret != RUNTIME[callee][0] or "fastcc " in op:
                        raise Inconclusive("runtime ABI mismatch: " + callee)
                if callee in (INIT, FLUSH):
                    # Linux init touches fixed globals. Only a closed non-I/O
                    # main can call flush, with no pending bytes on any path.
                    expected = "i32 %argc, ptr %argv" if callee == INIT else ""
                    if name != "fast_main" or arg != expected or len(stack) != 1:
                        raise Inconclusive("invalid runtime startup/shutdown")
                    continue
                if callee == EXIT:
                    if arg or len(stack) == 1:
                        raise Violation("unmatched region exit")
                    stack = stack[:-1]
                    continue
                if callee in (ENTER, CHECK):
                    # A check-only guard has the same capacity and depth
                    # preconditions as enter, but leaves no allocation.
                    minimum, maximum = interval(name, arg)
                    effect = Summary(span=maximum, depth=1, allocates=callee == ENTER)
                elif callee in ("fh_alloc", ALLOC):
                    if callee == "fh_alloc":
                        allocator()
                    _, maximum = interval(name, arg)
                    n = (max(maximum, 1) + 7) & ~7
                    effect = Summary(n, n, 0, True, True)
                elif callee.startswith("fh_list_"):
                    raise Inconclusive("list allocation or buffer growth lacks a static bound")
                else:
                    effect = function(callee)
                if used + effect.span > cap:
                    raise Violation(f"{name}: required {used + effect.span} bytes exceeds guaranteed capacity {cap}")
                if len(stack) == 1:
                    result.span = max(result.span, used + effect.span)
                    result.requires_region |= effect.requires_region
                result.depth = max(result.depth, len(stack) - 1 + effect.depth)
                if result.depth > DEPTH:
                    raise Violation("runtime region nesting limit exceeded")
                result.allocates |= effect.allocates
                if callee == ENTER:
                    stack += ((0, minimum),)
                else:
                    stack = stack[:-1] + ((used + effect.consumed, cap),)
            term = re.sub(r", !llvm\.loop !\d+$", "", code[-1])
            if term.startswith("ret "):
                if len(stack) != 1:
                    raise Violation("region left open at return")
                returned = True
                result.consumed = max(result.consumed, stack[0][0])
                return
            branch = r"br (?:label %[\w.]+|i1 [^,]+, label %[\w.]+, label %[\w.]+)"
            switch = r"switch i64 [\w%.-]+, label %[\w.]+ \[(?: i64 -?\d+, label %[\w.]+)* \]"
            if not re.fullmatch(branch, term) and not re.fullmatch(switch, term):
                raise Inconclusive(name + ": unsupported terminator: " + term)
            for target in re.findall(r"label %([\w.]+)", term):
                walk(target, stack, path)

        walk("entry", ((0, pool),), {})
        if not returned:
            raise Inconclusive("no path to a return: " + name)
        visiting.pop()
        graph[name] = sorted(calls)
        return result

    summary = function(entry)
    if summary.requires_region:
        raise Violation("entry allocates without an active region")
    return summary, graph, sorted(runtime), sorted(loops)
