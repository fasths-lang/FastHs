#!/usr/bin/env python3
"""Check FastHs scalar return values and panic behavior per input domain."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys

from verify_compiler_passes import changed_functions, INT64_MIN, INT64_MAX
from compiler_bridge import compile_file_ir, FHS
from coverage_audit import llvm_verify
from inventory import MIR_PASSES
from ir_safety import verify_ir_safety
from proof import Refused, require, concrete
from translation import observe, equivalent, mutate_result
import z3


def arguments(domains):
    args, conditions = [], []
    for i, interval in enumerate(domains):
        fp = re.fullmatch(r"f(32|64):(\*|finite|0x[0-9a-fA-F]+)", interval)
        if fp:
            width = int(fp[1])
            bits = z3.BitVec("arg"+str(i), width)
            x = z3.fpBVToFP(bits, z3.Float32() if width == 32 else z3.Float64())
            if fp[2] == "finite":
                conditions.extend([z3.Not(z3.fpIsNaN(x)), z3.Not(z3.fpIsInf(x))])
            elif fp[2] != "*":
                require(len(fp[2]) == 2+width//4, "expected exact IEEE bit width")
                conditions.append(bits == int(fp[2],16))
            args.append(x)
            continue
        if interval == "*":
            lo, hi = INT64_MIN, INT64_MAX
        else:
            match = re.fullmatch(r"(-?\d+)(?:\.\.(-?\d+))?", interval)
            require(match is not None, "expected integer, signed interval or *")
            lo, hi = int(match[1]), int(match[2] or match[1])
            require(INT64_MIN <= lo <= hi <= INT64_MAX, "empty or out-of-range Int interval")
        x = z3.BitVec("arg"+str(i), 64)
        args.append(x)
        conditions.extend([x >= lo, x <= hi])
    return args, z3.And(*conditions)


def modules(opts, report):
    if opts.source:
        require(opts.optimization and not opts.before and not opts.after, "choose source + pass or two IR files")
        baseline = {"escape": ["stack"], "stack": ["escape"], "reuse": ["escape", "stack"],
                    "update": ["escape", "stack", "reuse"]}.get(opts.optimization, [])
        report["modes"] = [",".join(baseline) or "none", ",".join([*baseline, opts.optimization])]
        report["compiler_sha256"] = hashlib.sha256(FHS.read_bytes()).hexdigest()
        source = opts.source.resolve()
        snapshot = source.read_bytes()
        (opts.out / "source.hs").write_bytes(snapshot)
        result = []
        for mode in report["modes"]:
            ir, _ = compile_file_ir(source, flags=("-O2", "--mir-passes="+mode), extra_include=[source.parent])
            result.append(ir)
        require(source.read_bytes() == snapshot, "source changed between builds")
        return result
    require(opts.before and opts.after and not opts.optimization, "expected --before and --after")
    return [p.read_bytes().decode("utf-8") for p in (opts.before, opts.after)]


def check_fragment(ex, fn):
    """Permit only private scalar slots, with ABI alignment or weaker.

    The executor starts each slot uninitialized and checks each load on
    every path. No pointer may be returned, stored or passed to a callee.
    """
    ret, params = ex.parse_sig(fn)
    sizes = {"i1":1, "i8":1, "i64":8, "float":4, "double":8}
    require(all(t in sizes for t in [ret, *(t for t, _ in params)]), "non-scalar function signature")
    slots = {}
    for stmt in fn.blocks[fn.start]:
        if m := re.fullmatch(r"(%[\w.]+) = alloca (\w+)(?:, align (\d+))?", stmt):
            require(m[2] in sizes, "non-scalar allocation")
            slots[m[1]] = (m[2], int(m[3] or sizes[m[2]]))
    for label, block in fn.blocks.items():
        for stmt in block:
            if re.fullmatch(r"(?:tail )?call void @fast_rt_panic\(ptr @[\w.]+\)", stmt):
                continue
            require(not re.search(r"\b(undef|poison|nsw|nuw|exact|fast|nnan|ninf|nsz|arcp|contract|"
                                  r"afn|reassoc|fptosi|fptoui)\b|bitcast (float|double) ", stmt)
                    and "@fast_rt_" not in stmt, "outside pure integer/FP fragment: "+stmt)
            if m := re.fullmatch(r"(%[\w.]+) = alloca \w+(?:, align \d+)?", stmt):
                require(label == fn.start and m[1] in slots, "non-private allocation")
                continue
            if m := re.fullmatch(r"(?:%[\w.]+ = load |store )(\w+)(?: [^,]+)?, ptr (%[\w.]+)(?:, align (\d+))?", stmt):
                ty, slot, align = m.groups()
                require(slot in slots and slots[slot][0] == ty and
                        int(align or sizes[ty]) <= slots[slot][1], "invalid private slot access")
                continue
            require(not re.search(r"\b(ptr|alloca|store|load)\b", stmt), "pointer escape or external memory")
    return len(slots)


def scalar(ir, role, opts, args, report):
    (opts.out / (role+".ll")).write_bytes(ir.encode())
    report["llvm"] = str(llvm_verify(ir))
    try:
        verify_ir_safety(ir, timeout_ms=opts.timeout_ms)
    except Refused as e:
        if e.details["status"] == "counterexample":
            raise Refused("invalid_ir", str(e), role=role, safety=e.details) from e
        raise
    value = observe(ir, opts.entry, args, opts.unroll)
    ex = value.executor
    require("fast_rt_panic" not in ex.functions, "panic must be the runtime declaration")
    ty = ex.parse_sig(ex.functions[ex.find_function(opts.entry)])[0]
    require(ty in ("i64", "float", "double"), "expected Int, Float or Double result")
    require(report.setdefault("result_type", ty) == ty, "incompatible result type")
    report.setdefault("private_slots", {})[role] = sum(check_fragment(ex, ex.functions[n]) for n in ex.visited)
    report.setdefault("panic_labels", {})[role] = sorted(value.panics)
    return value


def concrete_value(model, value):
    if not z3.is_fp(value):
        return concrete(model, value)
    # For arguments retain the exact witness bits even for a NaN.
    if value.decl().kind() == z3.Z3_OP_FPA_TO_FP and value.num_args() == 1 and z3.is_bv(value.arg(0)):
        raw = value.arg(0)
    elif concrete(model, z3.fpIsNaN(value)):
        return "NaN"
    else:
        raw = z3.fpToIEEEBV(value)
    return "0x"+format(model.eval(raw, model_completion=True).as_long(), f"0{raw.size()//4}x")


def observation(model, result):
    if concrete(model, result.returned):
        return {"return": concrete_value(model, result.value)}
    return {"panic": next(name for name, cond in result.panics.items() if concrete(model, cond))}


def validate(opts, report):
    require(opts.unroll > 0 and opts.timeout_ms > 0, "positive unroll and timeout required")
    args, domain = arguments(opts.arg)
    before, after = modules(opts, report)
    left = scalar(before, "before", opts, args, report)
    right = scalar(after, "after", opts, args, report)

    def check(name, mismatch):
        s = z3.Solver()
        s.set(timeout=opts.timeout_ms)
        s.add(domain, mismatch)
        (opts.out / (name+".smt2")).write_text(s.to_smt2(), encoding="utf-8")
        status = s.check()
        record = report["queries"][name] = dict(result=str(status))
        if status == z3.unknown:
            reason = s.reason_unknown()
            raise Refused("timeout" if "timeout" in reason else "unknown", reason)
        if status == z3.sat:
            model = s.model()
            record["inputs"] = [concrete_value(model, arg) for arg in args]
            return model
        return None

    if check("cut", z3.Or(left.cut, right.cut)) is not None:
        raise Refused("incomplete", "reachable loop bound exhausted")
    require(check("missing", z3.Not(z3.And(left.complete(), right.complete()))) is None,
            "not exactly one observation on the domain")
    model = check("difference", z3.Not(equivalent(left, right)))
    if model is not None:
        raise Refused("counterexample", "different scalar observations",
                      before=observation(model, left), after=observation(model, right))
    report["changed_functions"] = changed_functions(left.executor, right.executor)
    # Require a separate witness for each reachable outcome. Preserve the
    # first control's filenames for consumers of the original CLI.
    controls = report["controls"] = []
    def control(mutant, path):
        suffix = str(len(controls)) if controls else ""
        bad = scalar(mutant, "mutant"+suffix, opts, args, report)
        model = check("control"+suffix, z3.And(path, bad.complete(), z3.Not(equivalent(left, bad))))
        require(model is not None, "no concrete negative control")
        controls.append(dict(before=observation(model, left), mutant=observation(model, bad)))

    if check("returns", right.returned) is not None:
        control(mutate_result(after, opts.entry), right.returned)
    report["exceptions"] = {}
    for i, label in enumerate(sorted(right.panics)):
        query = "panic"+str(i)
        report["exceptions"][label] = query
        if check(query, right.panic(label)) is None:
            continue
        require(label and label[0].isalpha(), "cannot build a panic control")
        mutant = after.replace('c"'+label+r'\00"', 'c"'+("X" if label[0] != "X" else "Y")+label[1:]+r'\00"')
        control(mutant, right.panic(label))
    require(controls, "empty domain")
    report.update(status="proven", witness=controls[0])


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, nargs="?")
    parser.add_argument("--pass", dest="optimization", choices=MIR_PASSES)
    parser.add_argument("--entry", required=True)
    parser.add_argument("--arg", action="append", default=[],
                        help="Int *, lo..hi or constant. Float/Double f32:* or f64:finite or f64:0x...")
    parser.add_argument("--before", type=Path)
    parser.add_argument("--after", type=Path)
    parser.add_argument("--out", type=Path, required=True, help="fresh evidence directory")
    parser.add_argument("--unroll", type=int, default=12)
    parser.add_argument("--timeout-ms", type=int, default=30000)
    opts = parser.parse_args(argv)
    try:
        opts.out.mkdir(parents=True, exist_ok=False)
    except OSError as e:
        parser.error(str(e))
    report = dict(entry=opts.entry, domain=opts.arg, optimization=opts.optimization,
                  z3=z3.get_version_string(), unroll=opts.unroll, timeout_ms=opts.timeout_ms, queries={})
    try:
        validate(opts, report)
    except Refused as e:
        report.update(e.details)
    except subprocess.TimeoutExpired as e:
        report.update(status="timeout", reason=str(e))
    except (KeyError, ValueError, OSError, RuntimeError, z3.Z3Exception) as e:
        report.update(status="unsupported", reason=str(e))
    report["sha256"] = {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in sorted(opts.out.iterdir())}
    (opts.out / "report.json").write_text(json.dumps(report, indent=2)+"\n", encoding="utf-8")
    print(json.dumps(report))
    return 0 if report["status"] == "proven" else 1


if __name__ == "__main__":
    sys.exit(main())
