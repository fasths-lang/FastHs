"""Translation validation for two real FastHs arithmetic functions.

The restricted interpreter refuses flags, calls, poison, extra blocks, exotic
integer widths and attributes on arguments. LLVM verifies the input first.
"""
import hashlib
import operator
import os
from pathlib import Path
import re
import shutil
import subprocess

HERE = Path(__file__).resolve().parent
# (input file, specialized leaf suffix, independent multiplier, FastHs options)
KERNELS = (
    (HERE / "Arithmetic.hs", "Arithmetic_mix", 5, ["-O0"]),
    (HERE.parent / "profile/zero.hs", "Zero_step", 33, ["--safe", "-O2"]),
)
SSA = r"%[-A-Za-z0-9_.$]+"
INT = rf"(?:{SSA}|-?[0-9]+)"
BINOPS = {"add": operator.add, "mul": operator.mul, "sub": operator.sub, "xor": operator.xor}
SUMMARY = re.compile(
    r"^Summary:\s+(\d+) correct transformations\s+(\d+) incorrect transformations\s+"
    r"(\d+) failed-to-prove transformations\s+(\d+) Alive2 errors\s*\Z", re.M)


def instruction_stream(ir, leaf):
    definitions = re.findall(r"^define .*?^}", ir, re.S | re.M)
    if len(definitions) != 1:
        raise ValueError("expected exactly one extracted function")
    lines = definitions[0].splitlines()
    header = re.fullmatch(
        rf"define (?:hidden )?fastcc i64 @fh\d+_{re.escape(leaf)}\(i64 ({SSA}), i64 ({SSA})\)"
        r"(?: local_unnamed_addr)?(?: #\d+)? \{", lines[0])
    if not header or lines[1] != "entry:":
        raise ValueError("unsupported scalar signature or entry")
    result = re.fullmatch(rf"\s*ret i64 ({INT})", lines[-2])
    if not result:
        raise ValueError("unsupported scalar return")
    instructions = []
    for line in lines[2:-2]:
        op = re.fullmatch(rf"\s*({SSA}) = (\w+) i64 ({INT}), ({INT})", line)
        if not op or op[2] not in BINOPS:
            raise ValueError("unsupported instruction: " + line)
        instructions.append(op.groups())
    return header.groups(), instructions, result[1]


def expression(z3, ir, leaf, x, y):
    names, instructions, ret = instruction_stream(ir, leaf)
    values = dict(zip(names, (x, y)))

    def arg(name):
        if name.startswith("%"):
            if name not in values:
                raise ValueError("unbound SSA input")
            return values[name]
        return z3.BitVecVal(int(name), 64)

    for dst, op, left, right in instructions:
        if dst in values:
            raise ValueError("duplicate SSA definition")
        values[dst] = BINOPS[op](arg(left), arg(right))
    return arg(ret)


def check_z3(inputs, leaf, factor):
    try:
        import z3
    except ImportError:
        return {"status": "pending", "reason": "z3-solver unavailable"}
    x, y = z3.BitVecs("x y", 64)
    # Independent algebraic specification, for all pairs of 64-bit values.
    reference = factor * x + y
    checks = {}
    try:
        for name, ir in inputs.items():
            solver = z3.SolverFor("QF_BV")
            solver.set(timeout=10000)
            solver.add(expression(z3, ir, leaf, x, y) != reference)
            result = solver.check()
            checks[name] = str(result)
            if result == z3.unknown:
                return {"status": "pending", "queries": checks, "reason": solver.reason_unknown()}
            if result != (z3.sat if name == "wrong" else z3.unsat):
                return {"status": "failed", "queries": checks,
                        "reason": "counterexample" if result == z3.sat else "missed control",
                        "model": str(solver.model()) if result == z3.sat else None}
    except ValueError as exc:
        return {"status": "unsupported", "queries": checks, "reason": str(exc)}
    if checks != {"before": "unsat", "after": "unsat", "wrong": "sat"}:
        return {"status": "failed", "queries": checks, "reason": "missing validation query"}
    return {"status": "formally_proven", "version": z3.get_version_string(), "queries": checks,
            "property": f"extracted and optimized scalar i64 results equal {factor}*x+y modulo 2^64"}


def check_alive(work, execute):
    tv = shutil.which(os.environ.get("ALIVE_TV", "alive-tv"))
    if not tv:
        return {"status": "pending", "reason": "alive-tv unavailable"}
    checks = {}
    for kind, expected in (("after", (1, 0, 0, 0)), ("wrong", (0, 1, 0, 0))):
        proc = execute(work, [tv, "--always-verify", "before.ll", kind + ".ll"], timeout=60)
        result = SUMMARY.findall(proc.stdout)
        checks[kind] = {"exit_code": proc.returncode, "summary": result,
                        "detail": (proc.stdout + proc.stderr)[-2000:]}
        if proc.returncode or len(result) != 1 or tuple(map(int, result[0])) != expected:
            return {"status": "failed", "checks": checks}
    return {"status": "formally_proven", "checks": checks,
            "property": "LLVM O2 refines the extracted arithmetic leaf",
            "verifier_sha256": hashlib.sha256(Path(tv).read_bytes()).hexdigest()}


def undef_control(work, execute):
    """Only undef distinguishes the two directions. Concrete i4 doubles coincide."""
    tv = shutil.which(os.environ.get("ALIVE_TV", "alive-tv"))
    if not tv:
        return {"status": "pending", "reason": "alive-tv unavailable"}
    result = {"status": "failed", "checks": {}, "options": ["--always-verify"],
              "verifier_sha256": hashlib.sha256(Path(tv).read_bytes()).hexdigest()}
    for op, rhs in (("add", "%x"), ("mul", "2")):
        (work / (op + ".ll")).write_text(
            f"define i4 @double(i4 %x) {{\n  %d = {op} i4 %x, {rhs}\n  ret i4 %d\n}}\n", encoding="utf-8")
    for src, tgt, expected in (("add", "mul", (1, 0, 0, 0)), ("mul", "add", (0, 1, 0, 0))):
        proc = execute(work, [tv, *result["options"], src + ".ll", tgt + ".ll"], timeout=60)
        rows = SUMMARY.findall(proc.stdout)
        result["checks"][src] = dict(exit_code=proc.returncode, summary=rows, detail=proc.stdout[-2000:],
                                      stderr=proc.stderr[-2000:])
        if (proc.returncode or proc.stderr or len(rows) != 1 or tuple(map(int, rows[0])) != expected
                or (src == "mul" and "i4 %x = undef" not in proc.stdout)):
            return result
    result["status"] = "dynamically_tested"
    return result


def llvm_tool(name):
    config = os.environ.get(name.upper().replace("-", "_"))
    if config:
        return shutil.which(config)
    candidates = [name] + [f"{name}-{v}" for v in range(24, 17, -1)]
    return next((shutil.which(c) for c in candidates if shutil.which(c)), None)


def verify_leaf(work, fhs, execute, fixture, leaf, factor, options):
    def both(status, detail):
        return {t: {"status": status, "reason": detail} for t in ("alive2", "z3")}

    def checked(cmd):
        proc = execute(work, cmd)
        if proc.returncode:
            raise ValueError(f"{cmd[0]} failed ({proc.returncode}): {(proc.stderr + proc.stdout)[-2000:]}")
        return proc.stdout

    opt = llvm_tool("opt")
    extract = llvm_tool("llvm-extract")
    if not opt or not extract:
        return both("pending", "opt and llvm-extract required")
    try:
        checked([fhs, "-S", *options, fixture, "-o", "input.ll"])
        checked([opt, "-passes=verify", "-disable-output", "input.ll"])
        ir = (work / "input.ll").read_text(encoding="utf-8")
        roots = re.findall(rf"^define internal fastcc i64 @(fh\d+_{re.escape(leaf)})\(", ir, re.M)
        if len(roots) != 1:
            return both("unsupported", f"no unique {leaf} body")
        checked([extract, "--func=" + roots[0], "-S", "input.ll", "-o", "before.ll"])
        checked([opt, "-S", "-passes=default<O2>,verify", "before.ll", "-o", "after.ll"])
        before = (work / "before.ll").read_text(encoding="utf-8")
        # A known, non-equivalent one-bit output change tests both checkers.
        bad, sites = re.subn(rf"^  ret i64 ({INT})$", r"  %wrong = xor i64 \1, 1\n  ret i64 %wrong",
                             before, flags=re.M)
        if sites != 1:
            return both("unsupported", "no unique scalar return")
        (work / "wrong.ll").write_text(bad, encoding="utf-8")
        checked([opt, "-passes=verify", "-disable-output", "wrong.ll"])
        inputs = {name: (work / (name + ".ll")).read_text(encoding="utf-8")
                  for name in ("before", "after", "wrong")}
        return {"translation": {"function": roots[0], "options": options, "passes": "default<O2>,verify",
                                "llvm": checked([opt, "--version"]).splitlines()[0],
                                "source_sha256": hashlib.sha256(fixture.read_bytes()).hexdigest(),
                                "ir_sha256": {k: hashlib.sha256(v.encode()).hexdigest()
                                              for k, v in inputs.items()}},
                "alive2": check_alive(work, execute), "z3": check_z3(inputs, leaf, factor)}
    except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
        return both("failed", str(exc))


def verify(work, fhs, execute):
    results = {}
    for fixture, leaf, factor, options in KERNELS:
        directory = work / leaf
        directory.mkdir()
        results[leaf] = verify_leaf(directory, fhs, execute, fixture, leaf, factor, options)
    summary = {"translation": {k: v.get("translation") for k, v in results.items()}}
    for checker in ("z3", "alive2"):
        checks = {k: report[checker] for k, report in results.items()}
        statuses = {item["status"] for item in checks.values()}
        if statuses == {"formally_proven"} and len(checks) == len(KERNELS):
            status = "formally_proven"
        elif "failed" in statuses:
            status = "failed"
        elif "unsupported" in statuses:
            status = "unsupported"
        else:
            status = "pending"
        summary[checker] = {"status": status, "kernels": checks}
    control = undef_control(work, execute)
    summary["alive2"]["undef_control"] = control
    if control["status"] != "dynamically_tested" and summary["alive2"]["status"] == "formally_proven":
        summary["alive2"]["status"] = "failed"
    return summary
