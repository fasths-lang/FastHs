"""Ablate polynomial certification with a bitwise identity optimized away by LLVM."""
import json
import math
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/series"


def expected(n, k):
    if n <= 0:
        return 0
    # Monomial sums for 0 .. n-1, evaluated without wrapping.
    a = math.comb(n, 2)
    fourth = (n-1)*n*(2*n-1)*(3*n*n-3*n-1)//30
    out = k*(fourth-3*a+n) + k*(k+1)//2 * a*a
    return (out+(1 << 63)) % (1 << 64) - (1 << 63)


def run(exe, n, k):
    start = time.perf_counter_ns()
    result = int(subprocess.check_output([exe], input=f"{n} {k}\n".encode(), timeout=30))
    elapsed = (time.perf_counter_ns()-start)/1e6
    if result != expected(n, k):
        raise ValueError((exe, n, result))
    return elapsed


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    paths = {}
    for name, flags in [("vector", ["-DCONTROL"]), ("quartic", [])]:
        exe = paths[name] = WORK/name
        subprocess.run([ROOT/"bin/fhs", "-O2", *flags, ROOT/"bench/fasths/series.hs", "-o", exe],
                       env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
        ir = exe.with_suffix(".ll").read_text()
        if ("call i64 @fast_rt_quartic(" in ir) != (name == "quartic"):
            raise ValueError("invalid ablation")
        for n in (-1, 0, 1, 2, 3, 4, 5, 101, 1023, 2049):
            run(exe, n, 7)
    for n in (2**62+1, 2**63-1):
        run(paths["quartic"], n, 9)
    rng = random.Random(419)
    samples = {name: [] for name in paths}
    for i in range(10):
        order = list(paths)
        rng.shuffle(order)
        for name in order:
            ms = run(paths[name], 10000000, 20)
            if i:
                samples[name].append(ms)
    print({k: statistics.median(v) for k, v in samples.items()})
    (WORK/"samples.json").write_text(json.dumps(samples, indent=2)+"\n")


if __name__ == "__main__":
    main()
