"""End-to-end collection clients, independent result checks and separate allocation metrics."""
import argparse
import json
import os
from pathlib import Path
import random
import runpy
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/collections"
BASE = "1bade48b49e2d17deae2e37a4949c5ac53f60c23"


def build(root, name, flags, *, work=WORK, source="containers.hs", compiler=ROOT / "bin/fhs"):
    exe = work / name
    subprocess.run([compiler, "-O2", *flags, ROOT / "bench/fasths" / source, "-o", exe],
                   env=dict(os.environ, FASTHS_DIR=str(root)), check=True)
    instrument = runpy.run_path(str(ROOT / "qa/runtime/instrument.py"))["instrument"]
    ir = exe.with_suffix(".tracked.ll")
    ir.write_text(instrument(exe.with_suffix(".ll").read_text()))
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-fno-builtin", "-Wno-override-module",
                    "-DFAST_RT_TRACK", ir, root / "rt/fastrt.c", "-o", exe.with_suffix(".tracked")],
                   check=True)
    return exe


def cases():
    n, k = 65536, 8000000
    yield ("reads", n, k, 0, sum((i*7919+13) % n for i in range(1, k+1)),
           {"packed": ("new", 0), "vector": ("new", 5)})
    for n, k in [(128, 8192), (65536, 128)]:
        a, total = [0]*n, 0
        for i in range(k, 0, -1):
            a[i*97 % n] = i
            total += a[(i+1)*97 % n]
        yield (f"update-{n}", n, k, 0, total + a[0],
               {"base": ("base", 1), "persist": ("new", 1), "mutable": ("new", 6)})
    for label, mode in [("map", 2), ("set", 3)]:
        n, k = 8192, 12
        yield (label, n, k, 0, (2*n + n//2)*k, {"base": ("base", mode), "split": ("new", mode)})
    n, k = 64, 4096
    yield ("fifo", n, k, 0, n*(n+1)//2*k,
           {"sequence": ("new", 4), "ring": ("new", 7), "batch": ("new", 8)})
    for n in [8192, 14336]:
        k = 250000
        for miss in (0, 75):
            count = sum(-1 if i % 100 < miss else i*2099 % n for i in range(1, k+1))
            yield (f"lookup-{n}-{miss}", n, k, miss, count,
                   {"AVL": ("base", 10), "Patricia": ("new", 11),
                    "linear": ("new", 12), "group": ("new", 13)})


def measure(runs, binaries):
    results = {}
    rng = random.Random(419)
    for key, n, k, miss, expected, modes in cases():
        samples = {m: [] for m in modes}
        metrics = {}
        for i in range(runs+2):
            order = list(modes)
            rng.shuffle(order)
            for m in order:
                version, mode = modes[m]
                exe = binaries[version]
                if i == 0:
                    exe = exe.with_suffix(".tracked")
                start = time.perf_counter_ns()
                proc = subprocess.run([exe], input=f"{mode} {n} {k} {miss}\n".encode(),
                                      capture_output=True, timeout=60)
                ms = (time.perf_counter_ns()-start) / 1e6
                if proc.returncode or int(proc.stdout) != expected:
                    raise ValueError((key, m, expected, proc.stdout, proc.stderr))
                if i == 0:
                    metrics[m] = json.loads(proc.stderr.split(b"FASTHS_METRICS ")[1])
                elif i > 1:
                    samples[m].append(ms)
        results[key] = dict(n=n, repetitions=k, expected=expected, ms=samples, metrics=metrics)
        print(key, " ".join(f"{m} {statistics.median(times):.3f}ms "
                            f"{metrics[m]['region_peak_bytes']}B" for m, times in samples.items()), flush=True)
        (WORK / "samples.json").write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    args = parser.parse_args()
    WORK.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=WORK) as temp:
        archive = subprocess.check_output(["git", "archive", BASE, "lib", "rt"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", temp], input=archive, check=True)
        measure(args.runs, {"base": build(Path(temp), "base", ["-DLEGACY"]),
                            "new": build(ROOT, "new", [])})
