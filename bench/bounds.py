"""Same input, with and without range inference and bounds-check elimination."""
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/bounds"


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    results = {}
    for mode in ("none", "range", "bounds", "range,bounds"):
        path = WORK/mode
        dump = subprocess.check_output([ROOT/"bin/fhs", "-O2", "--mir-passes="+mode, "--dump-mir",
                                        ROOT/"bench/fasths/bounds.hs", "-o", path],
                                       env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        results[mode] = dict(known=dump.count(b"AtKnown]"), ir=path.with_suffix(".ll").stat().st_size, ms=[])
    assert results["range,bounds"]["known"] == 2 and results["bounds"]["known"] == 1
    n = 30000001
    digits = b"0123456789abcdef"
    period = [digits[i % 16] + 2*(1024-i % 1024) for i in range(1, 1025)]
    expected = sum(period)*(n//1024) + sum(period[:n % 1024])
    rng = random.Random(419)
    for i in range(10):
        order = list(results)
        rng.shuffle(order)
        for mode in order:
            start = time.perf_counter_ns()
            out = subprocess.check_output([WORK/mode], input=f"{n}\n".encode(), timeout=30)
            elapsed = (time.perf_counter_ns()-start)/1e6
            if int(out) != expected:
                raise ValueError((mode, out, expected))
            if i:
                results[mode]["ms"].append(elapsed)
    for name, s in results.items():
        print(name, s["known"], s["ir"], statistics.median(s["ms"]))
    (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    main()
