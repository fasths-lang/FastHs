"""Whole-process medians. Use two physical cores for the scoped queue."""
import argparse
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/systems"
EXE = WORK / ("app.exe" if os.name == "nt" else "app")
MASK = (1 << 64) - 1
CASES = [("bytes", 2000000), ("records", 2000000),
         ("channel", 1000000), ("spsc", 1000000), ("wide", 1000000)]


def reference(k, n):
    total = n * (n-1) // 2
    if k < 2:
        return (total * 1181783497276652981 + 31*n) & MASK
    if k < 4:
        return total
    acc = 0
    for i in range(n, 0, -1):
        a = ((i * 1000000007) << 64) | (acc ^ i)
        b = ((i & 65535) << 64) | (i+2)
        q, r = divmod(a, b)
        acc = (acc + (q >> 64) + q + (r >> 64) + r) & MASK
    return acc


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--rounds", type=int, default=9)
    args = parser.parse_args()
    if args.rounds < 1:
        parser.error("rounds must be positive")
    WORK.mkdir(parents=True, exist_ok=True)
    subprocess.run([ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"), "-O2",
                    ROOT / "bench/fasths/systems.hs", "-o", EXE],
                   check=True, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
    expected = [reference(k, n) for k, (_, n) in enumerate(CASES)]
    samples = {tag: [] for tag, _ in CASES}
    rng = random.Random(7479)
    for i in range(args.rounds + 1):
        order = list(range(len(CASES)))
        rng.shuffle(order)
        for k in order:
            tag, n = CASES[k]
            data = f"{k} {n}\n".encode()
            start = time.perf_counter_ns()
            out = subprocess.check_output([EXE], input=data, timeout=60)
            elapsed = time.perf_counter_ns() - start
            if int(out) & MASK != expected[k]:
                raise ValueError((tag, out, expected[k]))
            if i:
                samples[tag].append(elapsed / n)
    for tag, series in samples.items():
        print(f"{tag:10} {statistics.median(series):.3f} ns/item")
    (WORK / "samples.json").write_text(json.dumps(samples, indent=2) + "\n")


if __name__ == "__main__":
    main()
