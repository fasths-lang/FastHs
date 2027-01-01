#!/usr/bin/env python3
"""Compare the two emitted schedules, including any required Region entry and exit."""
import hashlib
import json
from pathlib import Path
import statistics
import subprocess
import sys
from time import perf_counter_ns
import tempfile

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "tools/ad"))

from emit import COMPILER, compiler, source, scratch
from stage import build, read_program


REPETITIONS = 200000
SAMPLES = 15


def driver(program):
    # Vary the selector and input on every call. The corresponding totals must
    # agree across schedules. The batch timer includes startup and one output.
    action = "return (evaluateBits (andI i 3) (4611686018427387904 + i) 4616189618054758400 4613937818241073152)"
    if scratch(program):
        action = f"withRegion {scratch(program)} ({action})"
    return f"""
loop :: Int -> Int -> Effect [] Int
loop i total = if i <= 0 then return total else do
  value <- {action}
  loop (i-1) (total + value)

main :: Effect [Console] ()
main = do
  warm <- loop 2000 0
  result <- loop {REPETITIONS} warm
  printInt result
"""


def measure(work):
    kernels = {}
    results = {}
    for label in ("reference", "fused"):
        ref = label == "reference"
        plan = build(HERE / "Loss.json", work / label, reference=ref)
        program = read_program(HERE / "Loss.json")
        if not ref:
            program = program.optimize()
        code = source(program, driver(program))
        src = work / label / "Measure.hs"
        src.write_text(code)
        image = work / label / "measure"
        result = compiler("-O2", src, "-o", image, cwd=work)
        if result.returncode:
            raise RuntimeError(result.stderr)
        kernels[label] = image
        results[label] = dict(kernel=plan["evaluation"],
                              harness_sha256=hashlib.sha256(code.encode()).hexdigest(),
                              executable_sha256=hashlib.sha256(image.read_bytes()).hexdigest(),
                              tensor_stores=program.plan()["tensor_stores"], elapsed_ns=[])
    checksums = set()
    for index in range(SAMPLES):
        order = list(kernels)
        for label in (order if index % 2 == 0 else reversed(order)):
            start = perf_counter_ns()
            checksum = int(subprocess.check_output([kernels[label]], text=True, timeout=20))
            elapsed = perf_counter_ns() - start
            if elapsed <= 0:
                raise RuntimeError("clock did not advance")
            checksums.add(checksum)
            results[label]["elapsed_ns"].append(elapsed)
    if len(checksums) != 1:
        raise RuntimeError("mismatched outputs")
    for row in results.values():
        row["median_ns_per_selector"] = statistics.median(row["elapsed_ns"]) / REPETITIONS
    return dict(scope="Process start, 2000 priming calls, timed workload, one output and exit",
                compiler_sha256=hashlib.sha256(COMPILER.read_bytes()).hexdigest(),
                calls_per_sample=REPETITIONS, checksum=checksums.pop(), schedules=results)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as folder:
        print(json.dumps(measure(Path(folder)), indent=2))
