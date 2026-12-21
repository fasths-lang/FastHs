#!/usr/bin/env python3
"""Build and check a single FastHs entry under the closed resource profile."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools/verify"))
import effects
from effects import Inconclusive, Violation
import native

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / "bin/fhs"
CONTRACTS = ROOT / "qa/ffi/contracts.json"
STATIC = "statically_established"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def sources(source):
    # Loader searches the source directory, then lib. Include a conservative
    # superset of candidate modules, including untracked local dependencies.
    files = {}

    def collect(directory, prefix):
        for path in directory.iterdir():
            key = prefix + "/" + path.name
            if path.name[0].isupper() and path.is_dir():
                if path.is_symlink():
                    raise Inconclusive("untracked linked module directory: " + key)
                collect(path, key)
            elif path == source or path.suffix in (".hs", ".lhs"):
                data = path.read_bytes()
                if re.search(rb"#include[ \t]", data):
                    raise Inconclusive("CPP includes have no source manifest: " + key)
                files[key] = hashlib.sha256(data).hexdigest()

    collect(source.parent, "input")
    collect(ROOT / "lib", "lib")
    return hashlib.sha256(json.dumps(files, sort_keys=True).encode()).hexdigest()


def run(cmd, cwd=ROOT):
    proc = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=120,
                          env=dict(os.environ, LC_ALL="C", FASTHS_DIR=str(ROOT)))
    if proc.returncode:
        message = (proc.stderr or proc.stdout)[-2048:].decode(errors="replace")
        raise Violation(f"{cmd[0]} exited {proc.returncode}: {message}")
    return proc.stdout.decode(errors="replace").strip()


def analyze(args, work, report):
    props = report["properties"]
    clang = os.environ.get("CLANG", "clang")
    opt = os.environ.get("OPT", "opt")
    objdump = os.environ.get("OBJDUMP", "objdump")
    if platform.system() != "Linux" or platform.machine() != "x86_64":
        raise NotImplementedError("native stack host is Linux x86-64")
    report["source_commit"] = run(["git", "rev-parse", "HEAD"])
    report["source_dirty"] = bool(run(["git", "status", "--porcelain", "--untracked-files=all",
                                       "--", "src", "lib", "rt", "tools/verify", "qa/profile", "qa/ffi",
                                       ":(glob)**/*.hs", ":(glob)**/*.lhs"]))
    report["module_search_tree_sha256"] = sources(args.source)
    report["source_sha256"] = sha(args.source)
    report["compiler_sha256"] = sha(COMPILER)
    report["target"] = run([clang, "-dumpmachine"])
    report["llvm_version"] = run([clang, "--version"]).partition("\n")[0]
    if not re.fullmatch(r"x86_64-.*linux-gnu", report["target"]):
        raise NotImplementedError("native stack target is Linux x86-64 SysV GNU")
    report["tools"] = {tool: run([tool, "--version"]).partition("\n")[0] for tool in [opt, objdump]}
    if not report["tools"][objdump].startswith("GNU objdump"):
        raise NotImplementedError("requires GNU objdump")
    rt = ROOT / "rt/fastrt.c"
    if not re.search(rf"^#define MAX_REGION_DEPTH\s+{effects.DEPTH}$", rt.read_text(), re.M):
        raise Inconclusive("runtime nesting bound changed")
    report["trusted_components"] = {
        "status": "trusted_assumption", "contracts_sha256": sha(CONTRACTS),
        "runtime_sha256": {name: sha(ROOT / "rt" / name)
                           for name in ("fastrt.c", "float.inc", "io.inc", "list.inc", "sha2.inc", "binary.inc", "wide.inc", "list.ll",
                                      "stack.S", "windows.inc", "fileview.inc", "parallel.c", "parallel_cpu.inc")},
        "assumptions": [
            "FastHs MIR verification, safe primitive whitelist and lowering",
            "LLVM, Clang, ELF linker, GNU objdump and this verifier",
            "SysV ABI, reviewed runtime contracts and single-owner C runtime",
            "Linux init uses fixed globals. Closed non-I/O main leaves output buffers empty.",
            "Runtime panic edges are unreachable when region invariants hold.",
        ]
    }
    opts = report["options"]
    if args.bounded and (args.max_stack is None or args.max_region is None):
        raise Violation("--bounded requires --max-stack and --max-region")
    if any(n is not None and n < 0 for n in (args.max_stack, args.max_region)):
        raise Violation("negative budget")
    if not re.fullmatch(r"[A-Za-z_]\w*", args.entry):
        raise Violation("invalid entry symbol")
    level = "-O" + args.O
    opts["compiler"] = ["--safe", level, "-S", "--dump-mir"]
    report["stage"] = "safe"
    ir_path = work / "app.ll"
    mir = run([COMPILER, *opts["compiler"], args.source, "-o", ir_path])
    ir = ir_path.read_text()
    version = re.match(r"; Generated by FastHs (\S+)", ir)
    if not version:
        raise Inconclusive("missing compiler version in IR")
    report["compiler_version"] = version[1]
    report["llvm_ir_sha256"] = sha(ir_path)
    # Human-readable MIR is unescaped. It is advisory only, never evidence
    # for effects, native stack, or allocations.
    report["mir_frame_estimates_bytes"] = {
        n: int(size) for n, size in re.findall(r"^fn (\w+).*\[frame=(\d+) bytes\]", mir, re.M)
    }
    props["safe"] = {"status": STATIC, "scope": "FastHs --safe MIR and source restrictions"}
    report["stage"] = "llvm_verification"
    native.verify_ir(opt, work, run)
    props["llvm_verification"] = {"status": STATIC, "scope": "well-formed LLVM IR"}
    # Use the compiler's regular resource gate for the private candidate.
    # The independent -S invocation above must have produced the same IR.
    report["stage"] = "z3"
    image = work / "image"
    flags = opts["verified_build"] = ["--safe", level, "--json", "--resource-entry=" + args.entry]
    if args.no_alloc:
        flags.append("--no-alloc")
    if args.bounded:
        flags.append("--bounded")
    for key, value in (("stack", args.max_stack), ("region", args.max_region)):
        if value is not None:
            flags.append(f"--max-{key}={value}")
    proc = subprocess.run([COMPILER, *flags, args.source, "-o", image], cwd=ROOT,
                          capture_output=True, timeout=120,
                          env=dict(os.environ, LC_ALL="C", FASTHS_DIR=str(ROOT)))
    if not proc.stdout:
        raise Violation(proc.stderr[-2048:].decode(errors="replace") or "missing verification report")
    proof = props["z3"] = json.loads(proc.stdout)
    if proc.returncode or proof.get("status") != "proven":
        reason = proof.get("reason", "unproved build")
        if proof.get("status") in ("unsupported", "may_block", "unknown", "timeout"):
            report["stage"] = "effects"
            raise Inconclusive(reason)
        if proof.get("status") == "resource_limit":
            report["stage"] = {"no_alloc": "zero_allocation", "max_stack": "native_stack",
                               "max_region": "region", "region": "region"}.get(proof.get("property"), "effects")
        raise Violation(reason)
    if (not proof.get("queries") or proof.get("ir_sha256") != report["llvm_ir_sha256"] or
            sha(work / "image.ll") != report["llvm_ir_sha256"] or
            proof.get("source_sha256") != report["source_sha256"]):
        raise Violation("unproved or mismatched Z3 input")
    report["stage"] = "effects"
    profile = proof.get("resources", {})
    entry = profile.get("entries", {}).get(args.entry, {})
    if (profile.get("status") != "proven" or entry.get("status") != "proven" or
            entry.get("no_blocking") is not True or entry.get("no_heap") is not True or
            profile.get("runtime_pool_bytes") != effects.POOL or profile.get("target") != report["target"]):
        raise Inconclusive("incomplete or mismatched resource evidence")
    props["effects"].update(status=STATIC, calls=entry["calls"], loops=entry["loops"],
                            runtime_contracts=entry["runtime_contracts"], may_block=False, unknown=[])
    props["zero_allocation"].update(status=STATIC if entry["no_alloc"] else "failed",
                                    value=entry["no_alloc"], required=args.no_alloc)
    props["region"] = {"status": STATIC, "bytes": entry["region_bytes"], "depth": entry["region_depth"],
                       "budget": args.max_region, "runtime_pool_bytes": effects.POOL}
    report["stage"] = "zero_allocation"
    if args.no_alloc and not entry["no_alloc"]:
        raise Violation("reachable dynamic allocation or region reservation")
    report["stage"] = "region"
    if args.max_region is not None and entry["region_bytes"] > args.max_region:
        raise Violation("region budget exceeded")
    report["stage"] = "native_stack"
    opts.update(profile["options"])
    report["artifact_sha256"] = sha(image)
    certificate = proof.get("native_stack", {})
    if (certificate.get("status") != "proven" or
            certificate.get("candidate_sha256") != report["artifact_sha256"] or
            any(certificate.get("entries", {}).get(name, {}).get("status") != "proven"
                for name in ("fast_main", args.entry)) or
            proof.get("binary_written") is not True or proof.get("binary_sha256") != report["artifact_sha256"] or
            profile.get("candidate_sha256") != report["artifact_sha256"]):
        raise Violation("verified artifact mismatch")
    props["load_segments"] = native.segments(image.read_bytes())
    if props["load_segments"] != profile.get("load_segments"):
        raise Violation("load segment evidence mismatch")
    stack = entry["stack"]
    props["native_stack"] = dict(stack, budget=args.max_stack, status=STATIC)
    if args.max_stack is not None and stack["bytes"] > args.max_stack:
        raise Violation("native stack budget exceeded")
    report["stage"] = "artifact"
    tcb = report["trusted_components"]
    if (report["source_sha256"] != sha(args.source) or report["compiler_sha256"] != sha(COMPILER) or
            report["llvm_ir_sha256"] != sha(ir_path) or
            any(sha(Path(s["path"])) != s["sha256"] for s in proof["specifications"]) or
            report["module_search_tree_sha256"] != sources(args.source) or
            tcb["contracts_sha256"] != sha(CONTRACTS) or
            any(sha(ROOT / "rt" / k) != v for k, v in tcb["runtime_sha256"].items())):
        raise Inconclusive("inputs changed during analysis")
    image.replace(args.o)
    props["artifact"] = {"status": STATIC, "path": str(args.o)}
    report["status"] = STATIC


def main():
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    parser.add_argument("source", type=Path)
    parser.add_argument("-o", type=Path, required=True)
    parser.add_argument("-O", choices="012", default="2")
    parser.add_argument("--entry", default="fast_main", help="fast_main or public scalar C export")
    parser.add_argument("--safe", action="store_true", help="always implied by this driver")
    parser.add_argument("--bounded", action="store_true", help="require both byte budgets")
    parser.add_argument("--no-alloc", action="store_true")
    parser.add_argument("--max-stack", type=int)
    parser.add_argument("--max-region", type=int)
    parser.add_argument("--emit-verification-report", type=Path, required=True, dest="report")
    args = parser.parse_args()
    args.source = args.source.resolve()
    if len({args.source, args.o.resolve(), args.report.resolve(), COMPILER.resolve()}) != 4:
        parser.error("source, compiler, binary and report must be distinct")
    args.report.parent.mkdir(parents=True, exist_ok=True)
    args.o.parent.mkdir(parents=True, exist_ok=True)
    report = {
        "schema": 1, "kind": "application-verification", "status": "pending",
        "source": str(args.source), "entry": args.entry, "stage": "environment",
        "options": {"bounded": args.bounded, "no_alloc": args.no_alloc, "safe": True,
                    "max_stack": args.max_stack, "max_region": args.max_region},
        "input_preconditions": [
            "Single, non-reentrant SysV entry call. Excludes host, CRT and asynchronous signal stacks.",
            "Adequate stack available on entry, no external modification of runtime globals.",
            ("Process argv as supplied by the CRT, first invocation of fast_main."
             if args.entry == "fast_main" else
             "C-compatible i64 arguments, runtime initialized with no active regions."),
        ],
        "properties": {k: {"status": "pending"} for k in
                       ("safe", "llvm_verification", "z3", "effects", "zero_allocation", "region",
                        "native_stack", "artifact")},
    }
    report["properties"]["execution_time"] = {
        "status": "unknown", "required": False, "scope": "No WCET or termination claim"
    }
    # Invalidate a previous run's report before any operation that could hang.
    args.report.write_text(json.dumps(report) + "\n")
    try:
        with tempfile.TemporaryDirectory(dir=args.o.parent.resolve()) as d:
            analyze(args, Path(d), report)
    except (OSError, ValueError, RecursionError, NotImplementedError, subprocess.TimeoutExpired) as exc:
        status = ("unsupported" if isinstance(exc, NotImplementedError) else
                  "pending" if isinstance(exc, FileNotFoundError) else
                  "unknown" if isinstance(exc, (Inconclusive, RecursionError)) else "failed")
        report["status"] = status
        report["properties"].setdefault(report["stage"], {}).update(status=status, reason=str(exc))
        print(report["stage"], status, str(exc), file=sys.stderr)
    args.report.write_text(json.dumps(report, sort_keys=True, indent=2) + "\n")
    return 0 if report["status"] == STATIC else 1


if __name__ == "__main__":
    sys.exit(main())
