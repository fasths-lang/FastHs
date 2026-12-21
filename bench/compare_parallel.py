"""Compare two built FastHs checkouts on identical inputs, including launch/join."""
import argparse
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
BUILD = ROOT / "bench" / "build" / "compare"
MASK = 2**64 - 1


def signed(n):
    return ((n + 2**63) & MASK) - 2**63


def squares(n):
    return n * (n + 1) * (2 * n + 1) // 6


def expected(n, repeats, progression):
    return signed(sum(squares(n + k - 1) - squares(k-1) + n*k if progression
                      else squares(n) + n*k for k in range(1, repeats + 1)))


def build(root, tag, env):
    apps = {}
    for src in ("parallel", "fused", "channel"):
        exe = BUILD / (tag + "-" + src + EXT)
        cmd = [root / "bin" / ("fhs" + EXT), "-O2", ROOT / "bench" / "fasths" / (src + ".hs"), "-o", exe]
        subprocess.run(cmd, cwd=root, env=dict(env, FASTHS_DIR=str(root)), check=True)
        apps[src] = exe
    return apps


def main():
    arg = argparse.ArgumentParser(description=__doc__)
    arg.add_argument("baseline", type=Path, help="built checkout of 6be1fca")
    arg.add_argument("--runs", type=int, default=9)
    arg.add_argument("--workers", type=int, default=8)
    arg.add_argument("--count", type=int, default=4_000_000)
    arg.add_argument("--repeat", type=int, default=8)
    a = arg.parse_args()
    if not (1 <= a.workers <= 64 and 1 <= a.count <= 16_000_000 and a.repeat >= 1 and a.runs >= 1):
        arg.error("workers 1..64, count 1..16000000, repeat and runs positive")
    if os.name != "nt":
        import resource
        _, hard = resource.getrlimit(resource.RLIMIT_STACK)
        resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
    env = os.environ.copy()
    options = ("FASTHS_HW", "FASTHS_SIMD", "FASTHS_AFFINITY", "FASTHS_STEAL", "FASTHS_WAIT")
    overrides = [f"{key}={env[key]}" for key in options if key in env]
    print("Runtime options", " ".join(overrides) or "default")
    BUILD.mkdir(exist_ok=True, parents=True)
    old = build(a.baseline.resolve(), "old", env)
    new = build(ROOT, "new", env)
    w, n, k = a.workers, a.count, a.repeat
    cases = [
        ("hash", "parallel", f"{w} 100000000", -6675705937983193021),
        ("packed", "fused", f"0 {w} {n} {k}", expected(n, k, False)),
        ("range quadratic", "fused", f"1 {w} {n} {k}", expected(n, k, True)),
        ("range xor", "fused", f"2 {w} {n} {k}", None),
        ("channel", "channel", "1000000", 499999500000),
    ]
    rng = random.Random(0xF457)
    samples = {label: [[], []] for label, *_ in cases}
    checks = {label: check for label, _, _, check in cases}
    for trial in range(a.runs + 1):
        order = cases[:]
        rng.shuffle(order)
        for label, src, data, _ in order:
            for version in (trial % 2, 1 - trial % 2):
                exe = (old, new)[version][src]
                start = time.perf_counter_ns()
                out = subprocess.check_output([exe], input=(data + "\n").encode(), env=env, timeout=180)
                elapsed = (time.perf_counter_ns() - start) / 1e6
                if checks[label] is None:
                    checks[label] = int(out)
                if int(out) != checks[label]:
                    raise ValueError((label, version, int(out), checks[label]))
                if trial:
                    samples[label][version].append(elapsed)
    print(f"{a.runs} samples, {w} participants, fused {k} x {n:,}, full process median")
    print("| Workload | Prior ms | Current ms | Speedup | Checksum |")
    print("|---|---:|---:|---:|---:|")
    for label, pair in samples.items():
        before, after = map(statistics.median, pair)
        print(f"| {label} | {before:.3f} | {after:.3f} | {before/after:.2f}x | {checks[label]} |")


if __name__ == "__main__":
    main()
