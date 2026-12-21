"""Check inductive safety and replay for a small, total FastHs transition language."""
import argparse
import ast
import hashlib
import json
import operator
from pathlib import Path
import re
import z3

LOW, HIGH = -(2**63), 2**63 - 1
OPS = {ast.Add: ("+", operator.add), ast.Sub: ("-", operator.sub),
       ast.Lt: ("<", operator.lt), ast.LtE: ("<=", operator.le),
       ast.Gt: (">", operator.gt), ast.GtE: (">=", operator.ge),
       ast.Eq: ("==", operator.eq), ast.NotEq: ("/=", operator.ne)}


def domain(x, lo=LOW, hi=HIGH):
    return z3.And(x >= lo, x <= hi)


def expression(text, state, boolean, arithmetic):
    # Each node returns both its SMT meaning and fully parenthesized FastHs.
    def visit(node):
        if isinstance(node, ast.Name) and node.id in state:
            return state[node.id], "v_" + node.id
        if isinstance(node, ast.Constant):
            x = node.value
            if type(x) is bool:
                return z3.BoolVal(x), str(x)
            if type(x) is int and 0 <= x <= HIGH:
                return z3.IntVal(x), str(x)
        if isinstance(node, ast.BoolOp):
            parts = [visit(n) for n in node.values]
            if not all(z3.is_bool(term) for term, _ in parts):
                raise ValueError("boolean operands required")
            op, fn = (" && ", z3.And) if isinstance(node.op, ast.And) else (" || ", z3.Or)
            return fn(*[term for term, _ in parts]), "(" + op.join(hs for _, hs in parts) + ")"
        if isinstance(node, ast.Compare) and len(node.ops) == 1:
            left, op, right = node.left, node.ops[0], node.comparators[0]
        elif isinstance(node, ast.BinOp):
            left, op, right = node.left, node.op, node.right
        else:
            raise ValueError(f"unsupported expression {text!r}")
        if type(op) not in OPS:
            raise ValueError(f"unsupported operation {type(op).__name__}")
        a, x = visit(left)
        b, y = visit(right)
        if not z3.is_int(a) or not z3.is_int(b):
            raise ValueError("expected integer operands")
        symbol, fn = OPS[type(op)]
        term = fn(a, b)
        if z3.is_int(term):
            arithmetic.append(domain(term))
        return term, f"({x} {symbol} {y})"

    if not isinstance(text, str) or len(text) > 2048:
        raise ValueError("expression length")
    result = visit(ast.parse(text, mode="eval").body)
    if z3.is_bool(result[0]) != boolean:
        raise ValueError("expression type mismatch")
    return result


def validate(spec):
    if set(spec) != {"module", "fields", "events", "invariants", "assumptions"}:
        raise ValueError("machine descriptor keys")
    if not re.fullmatch("[A-Z][A-Za-z0-9]*", spec["module"]):
        raise ValueError("module name")
    if not isinstance(spec["assumptions"], list) or not all(
            isinstance(item, str) and item for item in spec["assumptions"]):
        raise ValueError("external assumptions")
    for kind in ("events", "fields", "invariants"):
        section = spec[kind]
        if not isinstance(section, dict) or not 1 <= len(section) <= 64:
            raise ValueError(kind)
        if not all(re.fullmatch("[a-zA-Z][a-zA-Z_0-9]*", name) for name in section):
            raise ValueError(f"invalid identifier in {kind}")
    if {"int64", "replay"} & set(spec["invariants"]):
        raise ValueError("reserved invariant name")
    for lo, hi, initial in spec["fields"].values():
        if not all(type(x) is int and LOW <= x <= HIGH for x in (lo, hi, initial)) or lo > hi:
            raise ValueError("invalid signed Int domain")
    for event in spec["events"].values():
        if set(event) != {"requires", "when", "set"} or not isinstance(event["set"], dict):
            raise ValueError("event descriptor")
        if set(event["set"]) - set(spec["fields"]):
            raise ValueError("unknown assignment")


def transition(event, state):
    guard_checks, value_checks = [], []
    admitted, pre = expression(event["requires"], state, True, guard_checks)
    if guard_checks:
        raise ValueError("requires may compare fields and literals only")
    enabled, guard = expression(event["when"], state, True, guard_checks)
    after, outputs = {}, []
    for name, before in state.items():
        term, source = expression(event["set"].get(name, name), state, False, value_checks)
        after[name] = z3.If(enabled, term, before)
        outputs.append(source)
    valid = z3.And(z3.And(*guard_checks), z3.Implies(enabled, z3.And(*value_checks)))
    return admitted, valid, after, (pre, guard, " ".join(outputs))


def generate(spec):
    validate(spec)
    fields = spec["fields"]
    state = {k: z3.Int(k) for k in fields}
    digest = hashlib.sha256(json.dumps(spec).encode()).hexdigest()
    lines = ["-- Specification SHA-256 " + digest, 'module ' + spec['module'] + ' (State, Event(..), initial, step, values) where',
             "data State = S" + " Int"*len(fields) + " deriving (Eq)",
             "data Event = " + " | ".join("E_" + k for k in spec["events"]) + " deriving (Eq)",
             "initial :: State", "initial = S " + " ".join(f"({v[2]})" for v in fields.values()),
             "values :: State -> [Int]"]
    names = ["v_" + name for name in fields]
    pattern = "(S " + " ".join(names) + ")"
    lines.extend(["values " + pattern + " = [" + ", ".join(names) + "]",
                  "step :: State -> Event -> Maybe State"])
    for name, event in spec["events"].items():
        pre, guard, args = transition(event, state)[3]
        lines += [f"step s@{pattern} E_{name} =",
                  f"  if {pre} then Just (if {guard} then S {args} else s) else Nothing"]
    return "\n".join(lines) + "\n"


def invariants(spec, state):
    checks = {"domain/" + k: domain(x, *spec["fields"][k][:2]) for k, x in state.items()}
    for name, predicate in spec["invariants"].items():
        checks[name] = expression(predicate, state, True, [])[0]  # specification uses math integers
    return checks


def obligations(spec, before, event):
    allowed, safe, after, _ = transition(event, before)
    again, replay_safe, second, _ = transition(event, after)
    checks = {"int64": safe, **invariants(spec, after),
              "replay": z3.And(again, replay_safe, *[second[k] == v for k, v in after.items()])}
    return allowed, checks, after


class Inconclusive(Exception):
    pass


def solve(ms, *constraints):
    solver = z3.Solver()
    solver.set(timeout=ms)
    solver.add(*constraints)
    status = solver.check()
    if status == z3.unknown:
        raise Inconclusive(solver.reason_unknown())
    return solver.model() if status == z3.sat else None


def concrete(model, state):
    return {k: model.eval(x, model_completion=True).as_long() for k, x in state.items()}


def reachable(spec, initial, depth, ms):
    # Only extend prefixes satisfying all obligations. Report the first bad step.
    prefix, path = [], []
    before = initial
    names = list(spec["events"])
    for i in range(depth):
        choice = z3.Int(f"choice!{i}")
        path.append(choice)
        after = {k: z3.Int(f"{k}!{i}") for k in initial}
        good = []
        for index, name in enumerate(names):
            allowed, checks, result = obligations(spec, before, spec["events"][name])
            ok = z3.And(*checks.values())
            model = solve(ms, *prefix, choice == index, allowed, z3.Not(ok))
            if model is not None:
                events = [names[model.eval(c).as_long()] for c in path]
                failed = next(k for k, v in checks.items() if z3.is_false(model.eval(v)))
                if failed == "replay":
                    events.append(name)
                return {"events": events, "failed": failed, "before": concrete(model, before),
                        "first_result": concrete(model, result)}
            good.append(z3.And(choice == index, allowed, ok, *[after[k] == result[k] for k in after]))
        prefix.append(z3.Or(*good))
        before = after
    return None


def verify(spec, ms=2000, depth=8):
    if ms < 1 or not 1 <= depth <= 32:
        raise ValueError("invalid timeout or search depth")
    validate(spec)
    initial = {k: z3.IntVal(v[2]) for k, v in spec["fields"].items()}
    before = {k: z3.Int(k) for k in initial}
    for k, ok in invariants(spec, initial).items():
        if solve(ms, z3.Not(ok)) is not None:
            return dict(status="initial_violation", failed=k, events=[])
    hypotheses = list(invariants(spec, before).values())
    for name, event in spec["events"].items():
        allowed, checks, result = obligations(spec, before, event)
        if solve(ms, *hypotheses, allowed) is None:
            return dict(status="unsatisfiable_assumption", event=name)
        model = solve(ms, *hypotheses, allowed, z3.Not(z3.And(*checks.values())))
        if model is not None:
            trace = reachable(spec, initial, depth, ms)
            return dict(status="induction_failed", event=name, before=concrete(model, before),
                        failed=[k for k, v in checks.items() if z3.is_false(model.eval(v))],
                        reachable_trace=trace, search_depth=depth)
    return dict(status="inductive", replay=True)


def unique(items):
    out = {}
    for k, v in items:
        if k in out:
            raise ValueError("duplicate key " + k)
        out[k] = v
    return out


def run(path, module, check=False, ms=2000, depth=8):
    try:
        raw = path.read_bytes()
        spec = json.loads(raw, object_pairs_hook=unique)
        source = generate(spec).encode()
        digest = lambda b: hashlib.sha256(b).hexdigest()
        report = dict(spec=digest(raw), implementation=digest(source),
                      verifier=digest(Path(__file__).read_bytes()), solver=z3.get_version_string())
        if check and (not module.is_file() or module.read_bytes() != source):
            return dict(report, status="stale_implementation")
        result = verify(spec, ms, depth)
        if result["status"] == "inductive" and not check:
            module.write_bytes(source)
        return dict(report, **result)
    except Inconclusive as error:
        return dict(status="unknown", reason=str(error))
    except (KeyError, TypeError, ValueError, SyntaxError, RecursionError, z3.Z3Exception) as error:
        return dict(status="unsupported", reason=str(error))


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("spec", type=Path)
    p.add_argument("output", type=Path)
    p.add_argument("--check", action="store_true")
    p.add_argument("--timeout-ms", type=int, default=2000)
    p.add_argument("--depth", type=int, default=8)
    args = p.parse_args()
    result = run(args.spec, args.output, args.check, args.timeout_ms, args.depth)
    print(json.dumps(result, sort_keys=True))
    raise SystemExit(0 if result["status"] == "inductive" else 1)
