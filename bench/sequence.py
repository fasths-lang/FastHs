"""Compare three immutable sequence representations with identical input traces."""
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/sequence"
KINDS = ["Seq", "chunks", "finger"]
MODES = ["read", "update", "concat"]


def reference(n, mode, rounds):
    xs = list(range(n))
    total = 0
    for i in range(rounds, 0, -1):
        j = 7919 * i % n
        if mode == 0:
            total += xs[j]
        elif mode == 1:
            xs[j] = i
            total += xs[(j+1) % n]
        else:
            total += (1193 * i) % n
    return total + xs[0]


def measure():
    WORK.mkdir(parents=True, exist_ok=True)
    exe = WORK / "sequence"
    subprocess.run([ROOT / "bin/fhs", "-O2", ROOT / "bench/fasths/sequence.hs", "-o", exe],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    results = {}
    rng = random.Random(419)
    for n in (1, 2, 3, 4, 5, 8, 17, 63, 64, 65, 257, 4096, 4097):
        for mode, name in enumerate(MODES):
            timed = n >= 4096
            k = [500000, 1024, 1024][mode] if timed else 2*n+1
            expected = reference(n, mode, k)
            samples = {kind: [] for kind in KINDS}
            for rep in range(8 if timed else 1):
                order = list(KINDS)
                rng.shuffle(order)
                for kind in order:
                    data = f"{KINDS.index(kind)} {mode} {n} {k}\n".encode()
                    start = time.perf_counter_ns()
                    output = subprocess.check_output([exe], input=data, timeout=60)
                    ms = (time.perf_counter_ns() - start)/1e6
                    if int(output) != expected:
                        raise ValueError((n, kind, mode, expected, output))
                    if rep:
                        samples[kind].append(ms)
            if timed:
                results[f"{name}-{n}"] = dict(rounds=k, ms=samples, expected=expected)
                print(name, n, " ".join(f"{kind} {statistics.median(v):.3f}ms"
                                        for kind, v in samples.items()), flush=True)
    (WORK / "samples.json").write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    measure()
