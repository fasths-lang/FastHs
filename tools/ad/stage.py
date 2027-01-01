#!/usr/bin/env python3
"""Stage a small derivative, verify the linked image and publish one new bundle."""
import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile

from derivative_ir import load_ir
from emit import compiler, scratch, source, COMPILER
from graph import stage, require, MAX_NODES
from typed import differentiate

MAX_INPUT_BYTES = 65536


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_program(path, name=None, mode="grad", limit=MAX_NODES):
    require(path.stat().st_size <= MAX_INPUT_BYTES, "oversize staging input")
    if name:
        return differentiate(path, name, mode, limit)
    text = path.read_text()
    if text.startswith("fasths-deriv-ir"):
        return load_ir(text)
    return stage(json.loads(text), mode)


def checked_build(work, program, level, limits):
    """Use the compiler's closed application profile for the exact evaluation entry."""
    src, image = work / "Kernel.hs", work / "kernel"
    src.write_text(source(program))
    entry = "fast_main" if scratch(program) else "ad_eval"
    flags = [f"-O{level}", "--resources", "--json", f"--resource-entry={entry}", *limits]
    result = compiler(*flags, src.name, "-o", image.name, cwd=work)
    require(result.returncode == 0, result.stderr or result.stdout[-1800:])
    proof = json.loads(result.stdout)
    profile = proof["resources"]
    row = profile["entries"][entry]
    require(proof["status"] == profile["status"] == row["status"] == "proven" and
            proof["binary_written"] and proof["binary_sha256"] == digest(image) and
            proof["source_sha256"] == digest(src) and
            proof["ir_sha256"] == digest(work / "kernel.ll"), "incomplete candidate evidence")
    require(row["no_blocking"] and row["no_heap"] and row["stack"]["call_depth"] > 0 and
            row["region_bytes"] >= 0 and row["stack"]["bytes"] > 0, "unknown workspace or call graph")
    mir = compiler(f"-O{level}", "--dump-mir", src.name, cwd=work)
    require(mir.returncode == 0 and mir.stdout.strip(), "missing MIR")
    (work / "kernel.mir").write_text(mir.stdout)
    (work / "verification.json").write_text(json.dumps(proof, indent=2) + "\n")
    return dict(entry=entry, target=profile["target"], flags=flags, sha256=digest(image),
                compiler_sha256=digest(COMPILER), source_sha256=digest(src),
                llvm_sha256=proof["ir_sha256"], mir_sha256=digest(work / "kernel.mir"),
                stack_bytes=row["stack"]["bytes"],
                call_depth=row["stack"]["call_depth"], region_bytes=row["region_bytes"],
                region_depth=row["region_depth"], no_alloc=row["no_alloc"])


def build(path, out, *, name=None, mode="grad", reference=False, level="2", limits=(),
          limit=MAX_NODES, require_host_bound=False):
    require(not require_host_bound, "host construction memory bound is unknown")
    require(not out.exists(), "output directory already exists")
    require(path.is_file() and path.stat().st_size <= MAX_INPUT_BYTES, "invalid staging input")
    original = digest(path)
    program = read_program(path, name, mode, limit)
    optimized = program.optimize()
    selected = program if reference else optimized
    out.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=out.parent) as tmp:
        work = Path(tmp)
        evaluation = checked_build(work, selected, level, limits)
        require(digest(path) == original and not out.exists(), "input or destination changed")
        plan = dict(input_sha256=original, function=name, reference=reference,
                    construction=dict(phase="host", runtime_graph_bytes=0,
                                      host_bound="unknown", checked_nodes=len(program.nodes)),
                    before=program.plan(), after=optimized.plan(), evaluation=evaluation,
                    arguments=len(selected.inputs), selectors=len(selected.outputs),
                    assumptions="One non-reentrant call with initialized runtime and no active Region")
        (work / "plan.json").write_text(json.dumps(plan, indent=2) + "\n")
        work.rename(out)
    return plan


def main():
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    parser.add_argument("source", type=Path)
    parser.add_argument("--differentiate", metavar="FUNCTION")
    parser.add_argument("--mode", choices=("grad", "jvp"), default="grad")
    parser.add_argument("--reference", action="store_true")
    parser.add_argument("--no-alloc", action="store_true")
    parser.add_argument("--require-host-bound", action="store_true",
                        help="also require a static construction bound (currently refuses)")
    for budget in ("stack", "region", "call-depth", "region-depth"):
        parser.add_argument("--max-" + budget, type=int)
    parser.add_argument("-O", choices="012", default="2")
    parser.add_argument("-o", required=True, type=Path, help="new bundle directory")
    args = parser.parse_args()
    limits = ["--no-alloc"] if args.no_alloc else []
    limits += ["--" + k.replace("_", "-") + "=" + str(v)
               for k, v in vars(args).items() if k.startswith("max_") and v is not None]
    try:
        plan = build(args.source, args.o, name=args.differentiate, mode=args.mode, level=args.O,
                     limits=limits, reference=args.reference, require_host_bound=args.require_host_bound)
    except (ValueError, OSError, KeyError, OverflowError, RecursionError, subprocess.TimeoutExpired) as exc:
        parser.exit(1, f"staging rejected: {exc}\n")
    print(json.dumps(plan["evaluation"], sort_keys=True))


if __name__ == "__main__":
    main()
