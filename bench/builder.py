"""Time identical output streams and count peak bytes in separate diagnostic builds."""
import json
import os
from pathlib import Path
import random
import runpy
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/builder-run"
MODES = ["append", "concat", "builder", "buffered"]


def run():
    WORK.mkdir(parents=True, exist_ok=True)
    exe = WORK / "client"
    subprocess.run([ROOT / "bin/fhs", "-O2", ROOT / "bench/fasths/builder.hs", "-o", exe],
                   check=True, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
    instrument = runpy.run_path(str(ROOT / "qa/runtime/instrument.py"))["instrument"]
    ir = WORK / "tracked.ll"
    ir.write_text(instrument(exe.with_suffix(".ll").read_text()))
    tracked = WORK / "tracked"
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-Wno-override-module", "-fno-builtin",
                    "-DFAST_RT_TRACK", ir, ROOT / "rt/fastrt.c", "-o", tracked], check=True)
    rng = random.Random(419)
    samples = {m: [] for m in MODES}
    metrics = {}
    n, k = 2048, 16
    expected = b"0123456789abcdef" * (n*k)
    for i in range(9):
        order = MODES.copy()
        rng.shuffle(order)
        for mode in order:
            start = time.perf_counter_ns()
            result = subprocess.run([tracked if i == 0 else exe],
                                    input=f"{MODES.index(mode)} {n} {k}\n".encode(),
                                    check=True, capture_output=True)
            ms = (time.perf_counter_ns() - start) / 1e6
            if result.stdout != expected:
                raise ValueError((mode, len(result.stdout)))
            if i == 0:
                metrics[mode] = json.loads(result.stderr.split(b"FASTHS_METRICS ")[1])
            elif i > 1:
                samples[mode].append(ms)
    for mode in MODES:
        print(mode, round(statistics.median(samples[mode]), 4), "ms", metrics[mode]["region_peak_bytes"], "B")
    (WORK / "samples.json").write_text(json.dumps(dict(ms=samples, metrics=metrics), indent=2) + "\n")


if __name__ == "__main__":
    run()
