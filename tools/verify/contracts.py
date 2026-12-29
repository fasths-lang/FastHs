"""Independent, non-executable specifications for exported FastHs functions."""

import ast
import hashlib
import json
import keyword
import operator
from pathlib import Path
import re

import z3

from executor import Executor, export_signature
from ir import bit_count
from proof import require, Refused


ARITH = {ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul,
         ast.BitAnd: operator.and_, ast.BitOr: operator.or_, ast.BitXor: operator.xor,
         ast.LShift: lambda a, b: a << (b & 63), ast.RShift: lambda a, b: a >> (b & 63)}
COMPARE = {ast.Eq: operator.eq, ast.NotEq: operator.ne, ast.Gt: operator.gt,
           ast.Lt: operator.lt, ast.GtE: operator.ge, ast.LtE: operator.le}


# Cover the export wrapper and two return paths. A deeper decision tree
# keeps ordinary equality at the leaves, bounding expansion to eight checks.
RESULT_SPLIT_DEPTH = 3


def result_equals(value, expected, depth=RESULT_SPLIT_DEPTH):
    """Expose matching arithmetic on return paths before bit-vector lowering."""
    if depth == 0 or not z3.is_app_of(value, z3.Z3_OP_ITE):
        return value == expected
    guard, yes, no = value.children()
    return z3.And(z3.Implies(guard, result_equals(yes, expected, depth - 1)),
                  z3.Implies(z3.Not(guard), result_equals(no, expected, depth - 1)))


def rotate_right(x, count):
    # For 64-bit words, -count mod 64 is the complementary distance.
    # At distance zero both halves are x. Mask before shifting so even
    # negative counts use only six bits in the solver's shift network.
    return z3.LShR(x, count & 63) | (x << (-count & 63))


FUNCTIONS = {
    "min": lambda x, y: z3.If(x < y, x, y), "max": lambda x, y: z3.If(x > y, x, y),
    "ult": z3.ULT, "ule": z3.ULE, "ugt": z3.UGT, "uge": z3.UGE,
    "lshr": lambda x, y: z3.LShR(x, y & 63),
    "rol": lambda x, y: rotate_right(x, -y), "ror": rotate_right,
    "umulHigh": lambda x, y: z3.Extract(127, 64, z3.ZeroExt(64, x) * z3.ZeroExt(64, y)),
    "quot": operator.truediv, "rem": z3.SRem, "uquot": z3.UDiv, "urem": z3.URem,
}
COUNTS = {"ctpop", "cttz", "ctlz"}


def expression(text, env, obligations):
    """Parse a small typed expression language. Never execute specification text."""
    require(isinstance(text, str) and 0 < len(text) <= 4096, "expected a short predicate")
    tree = ast.parse(text, mode="eval")
    require(sum(1 for _ in ast.walk(tree)) <= 512, "predicate is too large")
    guards = []

    def boolean(term):
        require(z3.is_bool(term), "expected Bool in " + text)
        return term

    def integer(node):
        value = translate(node)
        require(z3.is_bv(value), "expected Int in " + text)
        return value

    def translate(node):
        if isinstance(node, ast.Name) and node.id in env:
            return env[node.id]
        if isinstance(node, ast.Constant):
            if type(node.value) is bool:
                return z3.BoolVal(node.value)
            if type(node.value) is int and 0 <= node.value < 2**64:
                return z3.BitVecVal(node.value, 64)
        if isinstance(node, ast.UnaryOp):
            if isinstance(node.op, ast.Not):
                return z3.Not(boolean(translate(node.operand)))
            if isinstance(node.op, ast.USub):
                return -integer(node.operand)
            if isinstance(node.op, ast.Invert):
                return ~integer(node.operand)
        if isinstance(node, ast.BinOp) and type(node.op) in ARITH:
            return ARITH[type(node.op)](integer(node.left), integer(node.right))
        if isinstance(node, ast.BoolOp):
            op = z3.And if isinstance(node.op, ast.And) else z3.Or
            terms = []
            for v in node.values:
                term = boolean(translate(v))
                terms.append(term)
                guards.append(term if op is z3.And else z3.Not(term))
            del guards[-len(terms):]
            return op(*terms)
        if isinstance(node, ast.Compare):
            left, checks = translate(node.left), []
            for op, other in zip(node.ops, node.comparators):
                right = translate(other)
                require(type(op) in COMPARE and left.sort() == right.sort() and
                        (z3.is_bv(left) or isinstance(op, (ast.Eq, ast.NotEq))), text)
                if isinstance(op, ast.Eq) and left is env.get("result"):
                    checks.append(result_equals(left, right))
                elif isinstance(op, ast.Eq) and right is env.get("result"):
                    checks.append(result_equals(right, left))
                else:
                    checks.append(COMPARE[type(op)](left, right))
                guards.append(checks[-1])
                left = right
            del guards[-len(checks):]
            return z3.And(*checks)
        if isinstance(node, ast.IfExp):
            test = boolean(translate(node.test))
            guards.append(test)
            yes = translate(node.body)
            guards[-1] = z3.Not(test)
            no = translate(node.orelse)
            guards.pop()
            require(yes.sort() == no.sort(), "incompatible branches in " + text)
            return z3.If(test, yes, no)
        if isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and not node.keywords:
            name = node.func.id
            if name in COUNTS and len(node.args) == 1:
                return bit_count(name, integer(node.args[0]))
            if name in FUNCTIONS and len(node.args) == 2:
                x, y = (integer(v) for v in node.args)
                # SMT division is total. A specification must independently
                # establish that each evaluated FastHs operation is defined.
                if name in ("quot", "rem", "uquot", "urem"):
                    bad = y == 0
                    if name == "quot":
                        bad = z3.Or(bad, z3.And(x == -(1 << 63), y == -1))
                    obligations.append(z3.And(*guards, bad))
                return FUNCTIONS[name](x, y)
        raise Refused("unsupported", "unsupported expression or unbound name in " + text)

    return boolean(translate(tree.body))


def unique_object(pairs):
    require(len(dict(pairs)) == len(pairs), "duplicate JSON field")
    return dict(pairs)


def documents(source, files, report, suffix):
    # Explicit files add obligations. They cannot replace the automatic file.
    automatic = [Path(str(p) + suffix)
                 for p in dict.fromkeys([Path(source).absolute(), Path(source).resolve(strict=True)])]
    paths = [*automatic, *(Path(p) for p in files)]
    seen = set()
    for i, path in enumerate(paths):
        try:
            data = path.read_bytes()
        except FileNotFoundError:
            if i < len(automatic) and not path.is_symlink():
                continue
            raise
        if path.resolve() in seen:
            continue
        seen.add(path.resolve())
        report["specifications"].append(dict(path=str(path), sha256=hashlib.sha256(data).hexdigest()))
        yield json.loads(data, object_pairs_hook=unique_object)


LIMITS = ("max_memory", "max_static", "max_region", "max_stack", "max_region_depth", "max_call_depth")


def resource_policies(args, report, program):
    result = {}

    def merge(entry, limits):
        require(isinstance(entry, str) and entry in program and
                not program[entry].header.startswith("define internal "),
                "unknown public resource entry " + str(entry))
        policy = result.setdefault(entry, dict(no_blocking=True, no_alloc=False))
        for key, value in limits.items():
            if key in LIMITS:
                require(type(value) is int and 0 <= value < 1 << 63,
                        "expected a nonnegative i64 resource limit for " + key)
                policy[key] = min(value, policy.get(key, value))
            elif key == "no_alloc" and type(value) is bool:
                policy[key] |= value
            elif key != "no_blocking" or value is not True:
                raise Refused("unsupported", "unsupported resource requirement " + key)

    for doc in documents(args.source, args.resource_contract, report, ".resources.json"):
        require(isinstance(doc, dict) and set(doc) == {"version", "entries"} and
                type(doc["version"]) is int and doc["version"] == 1 and
                isinstance(doc["entries"], list) and doc["entries"],
                "expected a version 1 resource file with at least one entry")
        for item in doc["entries"]:
            require(isinstance(item, dict) and "entry" in item, "missing resource entry")
            merge(item["entry"], {k: v for k, v in item.items() if k != "entry"})

    cli = {}
    for key in LIMITS:
        for raw in getattr(args, key):
            require(re.fullmatch(r"[0-9]{1,19}", raw) and int(raw) < 1 << 63,
                    "invalid --" + key.replace("_", "-") + " budget")
            cli[key] = min(int(raw), cli.get(key, int(raw)))
    # Stack-only options also apply to ordinary programs with I/O.
    if not (result or args.resources or args.resource_entry or args.bounded or
            args.no_alloc or args.no_blocking or cli.keys() - {"max_stack", "max_call_depth"}):
        return {}, cli
    if args.no_alloc:
        cli["no_alloc"] = True
    if args.resources or args.bounded or args.no_blocking or args.resource_entry or cli:
        selected = args.resource_entry or [name for name, fn in program.items()
                                           if not fn.header.startswith("define internal ")]
        for name in selected:
            merge(name, cli)
            if args.bounded:
                require({"max_stack", "max_region"} <= result[name].keys(),
                        "--bounded requires --max-stack and --max-region for " + name)
    if result:
        require(args.safe_mir, "resource contracts require --safe MIR, restart with --safe")
    return result, {}


def load(source, files, report):
    specs = []
    for document in documents(source, files, report, ".contracts.json"):
        require(isinstance(document, dict) and set(document) == {"version", "contracts"}
                and type(document["version"]) is int and document["version"] == 1
                and isinstance(document["contracts"], list) and document["contracts"],
                "expected a version 1 file with at least one contract")
        specs.extend(document["contracts"])
    return specs


def annotations(source, report):
    """Reserved, standalone line comments in the raw main compilation unit."""
    data = Path(source).read_bytes()
    require(hashlib.sha256(data).hexdigest() == report["source_sha256"],
            "source changed during contract verification")
    for line, raw in enumerate(data.splitlines(), 1):
        match = re.match(rb"([ \t]*)--[ \t]+fhs-contract\b(.*)", raw)
        if not match:
            continue
        location = dict(file=str(source), line=line, column=len(match[1])+1)
        try:
            spec = json.loads(match[2].decode("utf-8"), object_pairs_hook=unique_object)
            require(isinstance(spec, dict), "expected a contract object")
        except (ValueError, Refused, RecursionError) as error:
            raise Refused("unsupported", str(error), location=location) from error
        yield spec, location


def verify_step(proof, functions, spec, inputs, raw, domain, width):
    """Partial correctness of while guard(s): s = export(s, fixed...).

    The step is the compiled scalar export. The guard and surrounding
    iteration are specified, not inferred from arbitrary caller code.
    """
    state, entry = spec["state"], spec["entry"]
    require(isinstance(state, str) and state in inputs and width == 64 and
            z3.is_bv(inputs[state]), "loop state and step result must both be Int")

    def check(name, bad, **details):
        proof.check(name, bad, entry=entry, inputs=inputs, **details)

    def predicate(key, env, under):
        failures = []
        value = expression(spec[key], env, failures)
        if failures:
            check("defined " + key, z3.And(under, z3.Or(*failures)))
        return value

    # Establish well-definedness at entry and at every successor. Model
    # invariant states only where evaluating the predicate itself is safe.
    failures = []
    inv = expression(spec["invariant"], inputs, failures)
    if failures:
        inv = z3.And(z3.Not(z3.Or(*failures)), inv)
    check("invariant initialization", z3.And(domain, z3.Not(inv)))
    guard = predicate("guard", inputs, inv)
    active, done = z3.And(inv, guard), z3.And(inv, z3.Not(guard))
    returns, result = Executor(functions).call(entry, raw)
    check("loop step returns without a trap", z3.And(active, z3.Not(returns)))
    after = predicate("invariant", {**inputs, state: result}, active)
    check("invariant preservation", z3.And(active, z3.Not(after)), actual=result)
    post = predicate("ensures", inputs, done)
    check("loop exit postcondition", z3.And(done, z3.Not(post)))


def verify_one(proof, functions, spec, law=False):
    fields = {"entry", "inputs", "ensures"}
    step = fields | {"requires", "state", "guard", "invariant"}
    require(isinstance(spec, dict) and set(spec) in (fields, fields | {"requires"}, step),
            "invalid contract fields")
    entry, names = spec["entry"], spec["inputs"]
    require(isinstance(entry, str) and entry in functions, "unknown export " + str(entry))
    fun = functions[entry]
    width, params = export_signature(fun)
    require(not law or width == 8, "fhs_assert_ exports must return Bool")
    require(isinstance(names, list) and len(names) == len(params)
            and all(isinstance(n, str) and re.fullmatch(r"[A-Za-z_][A-Za-z_0-9]*", n)
                    and n not in ("min", "max", "result") and not keyword.iskeyword(n)
                    for n in names) and len(set(names)) == len(names), "invalid input names or arity")
    inputs, raw = {}, []
    for i, (name, (bits, _)) in enumerate(zip(names, params)):
        if bits == 8:
            arg = z3.Bool(f"arg{i}")
            raw.append(z3.If(arg, z3.BitVecVal(1, 8), z3.BitVecVal(0, 8)))
        else:
            arg = z3.BitVec(f"arg{i}", 64)
            raw.append(arg)
        inputs[name] = arg
    pre = spec.get("requires", "True")
    failures = []
    domain = expression(pre, inputs, failures)
    if failures:
        proof.check("defined precondition", z3.Or(*failures), entry=entry, inputs=inputs)
    proof.check(pre, domain, entry=entry, witness=True)
    if set(spec) == step:
        return verify_step(proof, functions, spec, inputs, raw, domain, width)
    returns, result = Executor(functions).call(entry, raw)
    if width == 8:
        returns = z3.And(returns, z3.Or(result == 0, result == 1))
        result = result == 1
    proof.check("returns without a trap", z3.And(domain, z3.Not(returns)),
                entry=entry, inputs=inputs)
    post = spec["ensures"]
    failures = []
    holds = expression(post, dict(inputs, result=result), failures)
    if failures:
        proof.check("defined postcondition", z3.And(domain, returns, z3.Or(*failures)),
                    entry=entry, inputs=inputs)
    proof.check(post, z3.And(domain, returns, z3.Not(holds)), entry=entry, inputs=inputs, actual=result)


def verify_contracts(proof, functions, args, report):
    specs = load(args.source, args.contract, report)
    inline = list(annotations(args.source, report))
    if inline:
        report["annotations"] = [dict(location, entry=spec.get("entry")) for spec, location in inline]
    ordinary = [(spec, None) for spec in specs] + inline
    if any(isinstance(spec, dict) and "invariant" in spec for spec, _ in ordinary):
        report["scope"].append("partial correctness of specified loops over compiled scalar steps")
        report["excluded"].append("correspondence of a caller loop to the specified iteration")
    laws = []
    for entry, fun in functions.items():
        if entry.startswith("fhs_assert_"):
            _, params = export_signature(fun)
            laws.append(dict(entry=entry, inputs=[f"x{i}" for i in range(len(params))],
                             ensures="result"))
    report["contracts"] = len(ordinary) + len(laws)
    require(not args.require_contracts or ordinary or laws, "no contracts found")
    for required in args.entry:
        require(any(isinstance(spec, dict) and spec.get("entry") == required
                    for spec in laws + [item for item, _ in ordinary]),
                "missing contract for " + required)
    for group, is_law in (([(law, None) for law in laws], True), (ordinary, False)):
        for spec, location in group:
            try:
                verify_one(proof, functions, spec, is_law)
            except Refused as error:
                if isinstance(spec, dict):
                    error.details.setdefault("entry", spec.get("entry"))
                if location:
                    error.details["location"] = location
                raise
            except (SyntaxError, ValueError, RecursionError) as error:
                if not location:
                    raise
                raise Refused("unsupported", str(error), location=location) from error
