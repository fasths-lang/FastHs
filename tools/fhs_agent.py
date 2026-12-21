#!/usr/bin/env python3
"""Machine-readable FastHs diagnostics and opt-level comparison for trusted local programs."""
import argparse
import json
import os
from pathlib import Path
import re
from statistics import median
import subprocess
import sys
import tempfile
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT/"bench"))
from verified_pair import certificate, sha

EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT/"bin"/("fhs"+EXT))).resolve()
LEVELS = ("-O0", "-O1", "-O2")
LOCATION = re.compile(r"^(.+?):(\d+):(\d+): (error|warning): (.*)$", re.M)
HINTS = {
    "undefined variable": ("unknown_name", "Check spelling, imports and the variable's lexical scope."),
    "type inference failed": ("type_mismatch", "Check the argument type and the declared result at this location."),
    "expected expression": ("missing_expression", "Supply the missing expression and check layout indentation."),
    "foreign import requires": ("foreign_effect", "Use IO or declare the Foreign effect and bind the result."),
    "dependent index mismatch": ("index_mismatch", "Prove the indices equal or handle the different lengths."),
}


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def diagnostics(text):
    results = []
    for filename, line, column, severity, message in LOCATION.findall(text):
        code, hint = next((pair for key, pair in HINTS.items() if key in message),
                          ("compiler", "Read the compiler message at this location and recheck."))
        results.append(dict(file=filename, line=int(line), column=int(column), severity=severity,
                            message=message, code=code, suggestion=hint))
    return results


def compile_one(source, opt, contract, executable, timeout_ms):
    cmd = [FHS, "--json", opt, "--z3-timeout-ms="+str(timeout_ms)]
    if contract:
        cmd += ["--contract="+str(contract), "--require-contracts"]
    p = subprocess.run([*cmd, source, "-o", executable], cwd=source.parent,
                       env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=120)
    text = p.stderr.decode(errors="replace").strip()
    if p.returncode:
        parsed = json.loads(p.stdout) if p.stdout.strip().startswith(b"{") else {}
        details = {key: parsed[key] for key in ("entry", "inputs", "property", "actual", "location")
                   if key in parsed}
        status = parsed.get("status", "compiler_error")
        reason = parsed.get("reason", text or "compiler failed")
        items = diagnostics(text)
        hints = {
            "counterexample": "Reproduce the reported inputs and check the violated property.",
            "timeout": "Simplify the predicate or increase --z3-timeout-ms and verify again.",
            "unsupported": "Check the contract fields and the supported scalar expression subset.",
            "invalid_precondition": "Give a satisfiable precondition for this export.",
            "unknown": "Separate the proof into smaller properties and recheck.",
        }
        if status in hints:
            details["suggestion"] = hints[status]
            if "location" in details:
                items.append(dict(**details["location"], severity="error", message=reason,
                                  code=status, suggestion=hints[status]))
        return dict(status=status, level=opt, diagnostics=items, reason=reason,
                    exit_code=p.returncode, **details)
    report = json.loads(p.stdout)
    evidence = certificate(report, source, executable)
    require(not contract or report["contracts"] > 0, "contract missing from proof")
    return dict(status="verified", level=opt, evidence=evidence, diagnostics=diagnostics(text),
                solver=report["z3"], annotations=report.get("annotations", []),
                specifications=[s["sha256"] for s in report["specifications"]],
                scope=report["scope"], excluded=report["excluded"], contracts=report["contracts"])


def examples(path):
    items = json.loads(path.read_bytes())
    require(isinstance(items, list) and items, "provide at least one independent test case")
    for it in items:
        require(isinstance(it, dict) and set(it) <= {"stdin", "args", "stdout"}
                and isinstance(it.get("stdout"), str) and isinstance(it.get("stdin", ""), str)
                and isinstance(it.get("args", []), list)
                and all(isinstance(a, str) for a in it.get("args", [])), "bad test case")
    return items


def sample(exe, case, index, opt):
    start = perf_counter_ns()
    p = subprocess.run([exe, *case.get("args", [])], input=case.get("stdin", "").encode(),
                       cwd=exe.parent, timeout=15, capture_output=True)
    duration = perf_counter_ns()-start
    if p.returncode or p.stderr or p.stdout != case["stdout"].encode():
        raise ValueError(f"{opt} case {index} failed, exit {p.returncode}, "
                         f"expected {case['stdout'][:150]!r}, got {p.stdout[:150]!r}, "
                         f"stderr {p.stderr[:150]!r}")
    return duration


def choose(samples, runs):
    require(3 <= runs <= 50 and set(samples) == set(LEVELS), "invalid candidate set")
    for values in samples.values():
        require(len(values) == runs and all(type(t) is int and t > 0 for t in values),
                "incomplete or invalid samples")
    return min(LEVELS, key=lambda opt: median(samples[opt]))


def identity(args):
    automatic = [Path(str(args.source)+suffix) for suffix in (".contracts.json", ".resources.json")]
    deps = [*args.dependency, *(path for path in automatic if path.exists() or path.is_symlink())]
    return dict(compiler=sha(FHS), source=sha(args.source), cases=sha(args.cases) if args.cases else None,
                dependencies={str(p.resolve()): sha(p) for p in deps}, timeout_ms=args.z3_timeout_ms,
                verifier={p.name: sha(p) for p in sorted((ROOT/"tools/verify").glob("*.py"))},
                contract=sha(args.contract) if args.contract else None, driver=sha(Path(__file__)))


def evaluate(args, tmp):
    inputs = identity(args)
    cases = examples(args.cases) if args.cases else []
    prior = None
    if args.recheck:
        require(cases, "--recheck needs the original cases")
        prior = json.loads(args.recheck.read_bytes())
        require(prior["inputs"] == inputs and prior["status"] == "measured", "stale decision")
        best = choose(prior["samples_ns"], prior["runs"])
        require(prior["selected"] == best, "choice disagrees with samples")
        levels = (best,)
    else:
        levels = LEVELS if cases else ("-O2",)
    builds, exe = {}, {}
    for level in levels:
        exe[level] = tmp/("program"+level+EXT)
        compiled = compile_one(args.source, level, args.contract, exe[level], args.z3_timeout_ms)
        if compiled["status"] != "verified":
            return compiled
        builds[level] = compiled
        if prior:
            old = prior["builds"][level]
            require(old["status"] == "verified" and old["level"] == level and
                    all(old[k] == compiled[k] for k in ("solver", "specifications", "contracts")),
                    "selected proof inputs changed")
            require(compiled["evidence"]["ir"] == prior["builds"][level]["evidence"]["ir"],
                    "selected IR changed")
    result = dict(inputs=inputs, builds=builds, status="verified")
    if cases:
        # No timings are ranked until all variants pass every supplied example.
        for opt in levels:
            for i, case in enumerate(cases):
                sample(exe[opt], case, i, opt)
        if prior:
            result.update(status="rechecked", selected=best, cases=len(cases))
        else:
            samples = {level: [] for level in levels}
            for trial in range(args.runs):
                k = trial % len(levels)
                for opt in levels[k:] + levels[:k]:
                    samples[opt].append(sum(sample(exe[opt], case, i, opt) for i, case in enumerate(cases)))
            result.update(status="measured", selected=choose(samples, args.runs), runs=args.runs,
                          samples_ns=samples, cases=len(cases))
    require(inputs == identity(args), "inputs changed during verification")
    for opt in levels:
        require(sha(exe[opt]) == builds[opt]["evidence"]["sha256"], "program changed during evaluation")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("--contract", type=Path)
    parser.add_argument("--dependency", type=Path, action="append", default=[],
                        help="Pin an imported module, header or lockfile for --recheck. Repeat as needed.")
    parser.add_argument("--z3-timeout-ms", type=int, default=5000)
    parser.add_argument("--cases", type=Path, help="Run a trusted program with these JSON test cases")
    parser.add_argument("--recheck", type=Path, help="Rebuild and retest the previous selection")
    parser.add_argument("--runs", type=int, choices=range(3, 51), default=9)
    args = parser.parse_args()
    args.source = args.source.resolve()
    if args.contract:
        args.contract = args.contract.resolve()
    try:
        with tempfile.TemporaryDirectory(prefix="fhs-agent-") as directory:
            result = evaluate(args, Path(directory))
        print(json.dumps(result, sort_keys=True))
        return 0 if result["status"] in ("verified", "measured", "rechecked") else 1
    except (OSError, ValueError, LookupError, TypeError, subprocess.TimeoutExpired) as exc:
        print(json.dumps(dict(status="rejected", reason=str(exc))))
        return 2


if __name__ == "__main__":
    sys.exit(main())
