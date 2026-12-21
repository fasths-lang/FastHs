"""Pair two built FastHs trees on identical sources, checking proofs and outputs.

Run on Linux with the same toolchain and verification dependencies in both
trees. Each timed build writes a fresh output, including the native proof.
Compiler and executable timings exclude output and certificate comparisons.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]

# Fixed outputs also catch errors shared by both builds. The first three
# cases have C counterparts in bench/c. systems.py provides both integer
# oracles. The line corpus has 2,000,000 records worth 16 + ord('7') each.
CASES = {
    "loop": [("loop", "100000000", 14999999950000000)],
    "adt": [("collatz", "800000", 508)],
    "lists": [("lists", "120000", 432007200000)],
    "mir": [("mir", "30000000", 256950033718782365)],
    "layouts": [("bytes", "3 200000 2400", 61185254400),
                ("records", "6 200000 600", 71999640000000)],
    "handle_lines": [("str", "", 142000000), ("string", "", 142000000)],
    "systems": [("binary", "1 4000000", -5123869909691897728),
                ("wide", "4 1000000", 867510038005370879)],
    "serial": [("sum", "0 1000000 240", 120028800000000),
               ("filter", "7 200000 80", 23969880)],
    # Sum 2*i+12 for private boxes and i+1 for the empty scope.
    "memory": [("private", "0 10000000", 10000000 * 10000013),
               ("empty", "1 10000000", 10000000 * 10000003 // 2)],
    "bounds": [("bounds", "30000000", 32853862896)],
    "builder": [("builder", "2 50000 10", b"0123456789abcdef" * 500000)],
}


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(root, command, stdin=b""):
    env = dict(os.environ, FASTHS_DIR=".", LC_ALL="C")
    start = time.perf_counter_ns()
    proc = subprocess.run(command, cwd=root, env=env, input=stdin, capture_output=True, timeout=180)
    elapsed = (time.perf_counter_ns() - start) / 1e6
    if proc.returncode:
        raise RuntimeError((command, proc.returncode, proc.stderr[-1024:], proc.stdout[-1024:]))
    return elapsed, proc.stdout


def certificate(report, source, binary):
    stack = report["native_stack"]
    actual = sha(binary)
    proofs = {(q["property"], q.get("entry")) for q in report["queries"] if q["result"] == "unsat"}
    if (report["status"] != "proven" or not report["binary_written"] or stack["status"] != "proven"
            or actual != report["binary_sha256"] or actual != stack["candidate_sha256"]
            or report["source_sha256"] != sha(source) or report["ir_sha256"] != sha(binary.with_suffix(".ll"))
            or "fast_main" not in stack["entries"]):
        raise ValueError(f"missing or inconsistent proof for {binary}")
    for entry in stack["entries"]:
        for metric in ("bytes", "call_depth"):
            if ("native stack " + metric, entry) not in proofs:
                raise ValueError(f"missing stack proof for {entry} ({metric})")
    main = stack["entries"]["fast_main"]
    return dict(sha256=actual, ir=report["ir_sha256"], size=binary.stat().st_size,
                stack_bytes=main["bytes"], depth=main["call_depth"], queries=len(report["queries"]))


def paired(name, repetitions, action):
    samples = [[], []]
    for trial in range(repetitions + 1):
        for index in (trial % 2, 1 - trial % 2):
            elapsed = action(index)
            if trial:
                samples[index].append(round(elapsed, 4))
    before, after = map(statistics.median, samples)
    print(f"{name:24s} {before:10.3f} {after:10.3f} ms {before/after:7.3f}x", flush=True)
    return dict(samples_ms=samples, medians_ms=[before, after], speedup=before/after)


def measure(trees, args, work):
    results = dict(compiler_sha256=[sha(t / "bin/fhs") for t in trees], host=platform.platform(),
                   affinity=sorted(os.sched_getaffinity(0)), artifacts={}, builds={}, runs={})
    lines = work / "lines"
    lines.write_bytes(b"abcdefgh01234567\n" * 2000000)
    for name in args.programs or CASES:
        source = Path("bench/fasths") / (name + ".hs")
        if sha(trees[0] / source) != sha(trees[1] / source):
            raise ValueError(f"different benchmark sources for {name}")
        outputs = [work / ("before-" + name), work / ("after-" + name)]

        def build(i):
            out = outputs[i]
            out.unlink(missing_ok=True)
            out.with_suffix(".ll").unlink(missing_ok=True)
            elapsed, raw = run(trees[i], ["bin/fhs", "-O2", "--json", source, "-o", out])
            results["artifacts"][out.name] = certificate(json.loads(raw), trees[i] / source, out)
            return elapsed

        results["builds"][name] = paired("build " + name, args.builds, build)
        for mode, inp, expected in CASES[name]:
            want = expected if isinstance(expected, bytes) else f"{expected}\n".encode()

            def execute(i):
                argv = [lines, mode] if name == "handle_lines" else []
                elapsed, raw = run(trees[i], [outputs[i], *argv], (inp + "\n").encode())
                if raw != want:
                    raise ValueError((name, mode, outputs[i], len(raw), raw[:128], len(want), want[:128]))
                return elapsed

            results["runs"][mode] = paired("run " + mode, args.runs, execute)

    if args.self_runs:
        # Compile the exact same source and library checkout, even when
        # the compiler itself has changed. Keep path strings identical.
        results["self_sha256"] = [None, None]

        def self_compile(i):
            out = work / "self.ll"
            out.unlink(missing_ok=True)
            elapsed, _ = run(trees[0], [trees[i] / "bin/fhs", "-O1", "-S", "--pool=4294967296",
                                        "-isrc", "src/Main.hs", "-o", out])
            results["self_sha256"][i] = sha(out)
            return elapsed

        results["frontend"] = paired("self IR (fixed source)", args.self_runs, self_compile)
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("--candidate", type=Path, default=ROOT)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--builds", type=int, default=5)
    parser.add_argument("--runs", type=int, default=9)
    parser.add_argument("--self-runs", type=int, default=3)
    parser.add_argument("--programs", nargs="+", choices=CASES)
    args = parser.parse_args()
    if min(args.builds, args.runs) < 1 or args.self_runs < 0:
        parser.error("builds and runs must be positive, self-runs must be nonnegative")
    import resource
    _, hard = resource.getrlimit(resource.RLIMIT_STACK)
    resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
    with tempfile.TemporaryDirectory() as tmp:
        result = measure([args.baseline.resolve(), args.candidate.resolve()], args, Path(tmp))
    args.out.write_text(json.dumps(result, indent=2) + "\n")
