"""Private verification and link step invoked by bin/fhs with python -I."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import sys
import tempfile

HERE = Path(__file__).resolve().parent
sys.path[:0] = [str(HERE), str(HERE.parents[1] / "build" / "verify-python")]


def digest(data):
    return hashlib.sha256(data).hexdigest()


def verify(args, command, data, report):
    try:
        from proof import Proof, Refused
        from ir import functions
        from baseline import mandatory
        from contracts import verify_contracts, resource_policies
        import recursion
    except (ImportError, OSError) as error:
        raise RuntimeError(f"cannot load Z3 verifier ({error}). Install z3-solver using make verify-deps")
    try:
        if not 1 <= args.z3_timeout_ms <= 600000:
            raise Refused("unsupported", "expected --z3-timeout-ms between 1 and 600000")
        proof = Proof(report, args.z3_timeout_ms)
        program = functions(data.decode("utf-8"))
        limit = recursion.parse_limit(args.recursion_limit)
        guarded = recursion.inspect_ir(proof, program, data.decode("utf-8"), limit)
        mandatory(proof, program, report)
        verify_contracts(proof, program, args, report)
        policies, limits = resource_policies(args, report, program)
        if args.ir_only:
            if command or policies or limits:
                raise Refused("unsupported", "IR-only checking cannot link or prove resources")
            report["scope"].append("IR only, no native certificate")
        else:
            import resources
            from effects import Violation
            output = destination(args, command)
            with tempfile.TemporaryDirectory(prefix=".fhs-", dir=output.parent) as tmp:
                try:
                    image = resources.check(args, command, data, program, proof, report, policies,
                                            limits, Path(tmp), guarded, limit)
                except Violation as error:
                    raise Refused("tool_error", str(error)) from error
                if not args.verify_only:
                    publish(image, output, report)
    except Refused as error:
        report.update(error.details)
        return False
    except (ValueError, SyntaxError, RecursionError) as error:
        report.update(status="unsupported", reason=str(error))
        return False
    report["status"] = "proven"
    return True


def destination(args, command):
    if len(command) < 4 or command[-2] != "-o" or command.count(args.ir) != 1:
        raise ValueError("invalid clang arguments")
    return Path(command[-1]).absolute()


def publish(candidate, output, report):
    if not candidate.is_file() or not candidate.stat().st_size:
        raise RuntimeError("clang did not produce an executable")
    sha = digest(candidate.read_bytes())
    if (report["native_stack"]["status"] != "proven" or
            report["native_stack"]["candidate_sha256"] != sha):
        raise RuntimeError("missing or mismatched native stack certificate")
    if "resources" in report and report["resources"]["candidate_sha256"] != sha:
        raise RuntimeError("resource-checked image changed before publication")
    os.replace(candidate, output)
    report.update(binary_written=True, output=str(output), binary_sha256=sha)


def main(argv):
    split = argv.index("--")
    parser = argparse.ArgumentParser(allow_abbrev=False)
    parser.add_argument("--source", required=True)
    parser.add_argument("--ir", required=True)
    parser.add_argument("--contract", action="append", default=[])
    parser.add_argument("--entry", action="append", default=[])
    parser.add_argument("--ir-only", action="store_true")
    parser.add_argument("--verify-only", action="store_true")
    parser.add_argument("--require-contracts", action="store_true")
    parser.add_argument("--safe-mir", action="store_true")
    parser.add_argument("--resource-entry", action="append", default=[])
    parser.add_argument("--resource-contract", action="append", default=[])
    for key in ("--resources", "--bounded", "--no-blocking", "--no-alloc"):
        parser.add_argument(key, action="store_true")
    for key in ("memory", "static", "region", "stack", "region-depth", "call-depth"):
        parser.add_argument("--max-" + key, action="append", default=[])
    parser.add_argument("--z3-timeout-ms", type=int, default=5000)
    parser.add_argument("--recursion-limit", action="append", default=[])
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args(argv[:split])
    report = dict(ir=args.ir, source=args.source, specifications=[], binary_written=False,
                  scope=["LLVM allocator fast path", "local region balance", "integer guards",
                         "declared scalar contracts"],
                  excluded=["general termination", "runtime and FFI", "post-Clang machine code"])
    rc = 2
    try:
        data = Path(args.ir).read_bytes()
        report["ir_sha256"] = digest(data)
        report["source_sha256"] = digest(Path(args.source).read_bytes())
        command = argv[split+1:]
        if verify(args, command, data, report):
            rc = 0
    except Exception as error:
        report.update(status="tool_error", reason=str(error))
    if rc and "native_stack" in report:
        report["native_stack"]["status"] = report["status"]
    if rc and "resources" in report:
        profile = report["resources"]
        profile["status"] = report["status"]
        for name, item in profile["entries"].items():
            if item["status"] == "pending":
                item["status"] = report["status"] if name == report.get("entry") else "incomplete"
    if args.json:
        print(json.dumps(report, sort_keys=True))
    elif rc:
        where = " in " + str(report["entry"]) if "entry" in report else ""
        print(f"FastHs {report['status']}{where}: {report['reason']}", file=sys.stderr)
        if "inputs" in report:
            print("inputs:", json.dumps(report["inputs"]), file=sys.stderr)
        print(f"IR compiled to {args.ir}. No executable written.", file=sys.stderr)
    else:
        if args.verify_only or args.ir_only:
            print(f"Z3 {report['z3']} proven: allocator, region balance, integer guards, "
                  f"{report['contracts']} contract(s). No executable published.")
        for entry, item in report.get("resource_summary", {}).items():
            if item.get("basis") == "closed":
                continue
            region = (f"region <= {item['region_bytes']} bytes, zero allocation {item['no_alloc']}"
                      if item["status"] == "proven" else f"region unknown ({item['reason']})")
            print(f"{entry} proven stack {item['native_stack_bytes']} bytes, "
                  f"live depth {item['call_depth']}, {region}.",
                  file=sys.stdout if args.verify_only else sys.stderr)
        for entry, item in report.get("resources", {}).get("entries", {}).items():
            print(f"{entry} proven nonblocking, memory {item['memory_bytes']} bytes, "
                  f"stack {item['stack']['bytes']} bytes, region {item['region_bytes']} bytes, "
                  f"zero allocation {item['no_alloc']}.",
                  file=sys.stdout if args.verify_only else sys.stderr)
    return rc


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
