"""Compare copies, mapped slices and pipelined reads using one line-count kernel."""
import argparse
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/windows"
EXE = WORK / "window_io"


def measure(args):
    WORK.mkdir(parents=True, exist_ok=True)
    subprocess.run([ROOT/"bin/fhs", "-O2", ROOT/"bench/fasths/window_io.hs", "-o", EXE],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    results = {}
    rng = random.Random(419)
    with tempfile.TemporaryDirectory(dir=WORK) as temp:
        record = b"x"*73 + b"\r\n"
        data = record*(64*1024*1024//len(record)) + b"\nend"
        one = Path(temp)/"one"
        one.write_bytes(data)
        paths = [Path(temp)/str(i) for i in range(256)]
        total = 0
        for i, path in enumerate(paths):
            block = data[:65536+i]
            path.write_bytes(block)
            total += block.count(b"\n")
        for key, inputs, expected, modes in [
                ("single", [one], data.count(b"\n"),
                 {"copy": (0, 0), "mmap": (1, 0), "serial-56": (2, 56),
                  "1-worker-56": (4, 56), "4-workers-56": (3, 56),
                  "4-workers-8": (3, 8), "4-workers-mapped": (3, 256)}),
                ("many", paths, total, {"copy": (5, 0), "batch": (6, 0)})]:
            results[key] = {name: [] for name in modes}
            for i in range(args.runs+1):
                order = list(modes)
                rng.shuffle(order)
                for name in order:
                    mode, width = modes[name]
                    start = time.perf_counter_ns()
                    out = subprocess.check_output([EXE, *inputs], timeout=30,
                                                  input=f"{mode} {width*1024}\n".encode())
                    ms = (time.perf_counter_ns()-start)/1e6
                    if int(out) != expected:
                        raise ValueError((name, out, expected))
                    if i:
                        results[key][name].append(ms)
            print(key, {k: statistics.median(v) for k, v in results[key].items()}, flush=True)
            (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    measure(parser.parse_args())
