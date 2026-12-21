"""Explicit policies with the same generated kernels. Run on several allowed CPUs."""
import argparse
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/scheduling"
EXE = WORK/"client"


def launch(data, settings):
    env = dict(os.environ, FASTHS_SCHED="auto", FASTHS_NUMA="default", FASTHS_AFFINITY="off")
    env.update(settings)
    t = time.perf_counter_ns()
    out = subprocess.check_output([EXE], input=data.encode(), env=env, timeout=30)
    return int(out), (time.perf_counter_ns()-t)/1e6


def cases():
    fixed = dict(FASTHS_SCHED="fixed")
    for n, k in [(32, 2048), (4096, 1024), (32768, 128), (524288, 8)]:
        answer = sum((i*i)^m for i in range(n) for m in range(1, k+1))
        yield f"arithmetic-{n}", n, k, answer, {"fixed": (0, fixed), "auto": (0, {}), "serial": (0, {})}
    n, k = 1048576, 6
    # The first 1/64 of the input costs 256 rounds per item. Compose the
    # recurrence modulo 2^16 and use the full-period sum on the light tail.
    a, b = 1, 0
    for _ in range(256):
        a, b = a*1664525 % 65536, (b*1664525+1013904223) % 65536
    total = k*n*65535//2
    for m in range(1, k+1):
        for v in range(m, m+n//64):
            total += (a*v+b) % 65536 - (1664525*v+1013904223) % 65536
    yield "skew", n, k, total, {"fixed": (1, fixed), "auto": (1, {})}
    n, k = 8388608, 4
    total = sum((i*i)^m for m in range(1, k+1) for i in [0, n-1, n//2])
    yield "output", n, k, total, {"fixed": (2, fixed), "auto": (2, {}),
                                 "local": (2, dict(FASTHS_NUMA="local"))}
    n = 1048576
    yield "channel", n, 1, n*(n-1)//2, {"one": (3, {}), "four": (4, {})}


def measure(args):
    WORK.mkdir(parents=True, exist_ok=True)
    subprocess.run([ROOT/"bin/fhs", "-O2", ROOT/"bench/fasths/schedule.hs", "-o", EXE],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    results = {}
    rng = random.Random(419)
    for key, n, k, expected, modes in cases():
        samples = {m: [] for m in modes}
        for i in range(args.runs+1):
            order = list(modes)
            rng.shuffle(order)
            for m in order:
                mode, env = modes[m]
                w = 1 if m == "serial" else args.workers
                answer, ms = launch(f"{mode} {n} {k} {w}\n", env)
                if answer != expected:
                    raise ValueError((key, m, answer, expected))
                if i:
                    samples[m].append(ms)
        results[key] = dict(n=n, k=k, workers=args.workers, samples=samples)
        print(key, {m: statistics.median(v) for m, v in samples.items()}, flush=True)
        (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workers", default=4, type=int)
    parser.add_argument("--runs", default=9, type=int)
    measure(parser.parse_args())
