"""Check the real LLVM and runtime region allocation counters at two workloads."""
import json
from pathlib import Path
import os
import runpy
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
instrument = runpy.run_path(str(ROOT/"qa/runtime/instrument.py"))["instrument"]


def measure(binary, mode, size, want):
    r = subprocess.run([binary], input=f"{mode} {size}\n", capture_output=True, text=True,
                       timeout=30, check=True)
    assert abs(float(r.stdout) - want) < 1.e-9, r.stdout
    record = json.loads(r.stderr.split("FASTHS_METRICS ")[1])
    assert not record["errors"]
    return record["allocations"], record["region_peak_bytes"]


def check(directory, opt):
    binary = directory/"storage"
    src = binary.with_suffix(".ll")
    subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=1024", ROOT/"tests/flow_storage.hs",
                    "-o", binary], cwd=ROOT, check=True, timeout=90)
    tracked = directory/"count.ll"
    tracked.write_text(instrument(src.read_text()))
    subprocess.run([os.getenv("CLANG", "clang"), opt, "-Wno-override-module", "-fno-builtin",
                    "-DFAST_RT_TRACK", "-DFAST_POOL_SIZE=8388608", tracked,
                    ROOT/"rt/fastrt.c", "-lm", "-o", directory/"count"], check=True)
    for mode, name, small, large in [(0, "PCM", 1, 64), (1, "CG", 1, 1/32), (2, "Schur", 48, 48)]:
        x = measure(directory/"count", mode, 1, small)
        y = measure(directory/"count", mode, 64, large)
        print(opt, name, "allocations and peak bytes", x, y, flush=True)
        assert x == y and x[0] > 0, (name, x, y)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as d:
        for level in ("-O0", "-O2"):
            check(Path(d), level)
