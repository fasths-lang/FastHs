"""Paired wall-clock measurements of the FastHs link gate on Linux."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
SOURCES = ("tests/ok/arith.hs", "qa/profile/zero.hs", "tests/ok/parallel_simd.hs")


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def measure(before, after, source, target, count):
    samples = [[], []]
    reference = None
    for trial in range(count + 1):
        for index in (trial % 2, 1 - trial % 2):
            compiler = (before, after)[index]
            start = time.perf_counter_ns()
            subprocess.run([compiler, "-O2", source, "-o", target], cwd=ROOT,
                           env=dict(os.environ, FASTHS_DIR="."), check=True)
            elapsed = (time.perf_counter_ns() - start) / 1e6
            # Exclude running and comparing the products from compiler time.
            result = subprocess.check_output([target], cwd=ROOT, timeout=30)
            hashes = dict(ir=digest(target.with_suffix(".ll")), executable=digest(target),
                          output=hashlib.sha256(result).hexdigest())
            if reference is not None and hashes != reference:
                raise RuntimeError(f"changed artifact or output on {source}: {hashes} vs {reference}")
            reference = hashes
            if trial:
                samples[index].append(round(elapsed, 3))
    return dict(sha256=reference, samples_ms=samples,
                medians_ms=[statistics.median(times) for times in samples])


def verification_only(before, after, source, ir, count):
    """Run both verifier versions on identical bytes and compare complete JSON."""
    samples = [[], []]
    reference = None
    for trial in range(count+1):
        for index in (trial % 2, 1 - trial % 2):
            driver = (before, after)[index].parent.parent / "tools/verify/driver.py"
            start = time.perf_counter_ns()
            result = subprocess.check_output([sys.executable, "-I", "-B", driver,
                                              "--source", source, "--ir", ir,
                                              "--verify-only", "--json", "--"], cwd=ROOT)
            elapsed = (time.perf_counter_ns() - start) / 1e6
            if reference is None:
                reference = result
                report = json.loads(result)
                if (report["status"] != "proven" or not report["queries"] or
                        report["ir_sha256"] != digest(ir) or report["binary_written"]):
                    raise RuntimeError("incomplete proof for " + source)
            if reference != result:
                raise RuntimeError("verification evidence differs for " + source)
            if trial:
                samples[index].append(round(elapsed, 3))
    return dict(ir_sha256=report["ir_sha256"], queries=len(report["queries"]),
                samples_ms=samples, medians_ms=[statistics.median(times) for times in samples])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--baseline", type=Path, required=True)
    parser.add_argument("--runs", type=int, default=9)
    parser.add_argument("--proofs", action="store_true",
                        help="isolate the two verification drivers including Python startup")
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("--runs must be positive")
    old, new = args.baseline.resolve(), ROOT / "bin/fhs"
    if digest(old) == digest(new):
        parser.error("supply a separately built baseline compiler")
    with tempfile.TemporaryDirectory() as work:
        target = Path(work) / "paired"
        measurements = {}
        if args.proofs:
            for source in (*SOURCES, "src/Main.hs"):
                ir = ROOT / "bin/fhs.ll" if source == "src/Main.hs" else target.with_suffix(".ll")
                if source != "src/Main.hs":
                    subprocess.run([new, "-O2", "-S", source, "-o", ir], cwd=ROOT, check=True)
                measurements[source] = verification_only(old, new, source, ir, args.runs)
        else:
            for src in SOURCES:
                measurements[src] = measure(old, new, src, target, args.runs)
        print(json.dumps(dict(compilers=[digest(old), digest(new)], workloads=measurements), indent=2))
