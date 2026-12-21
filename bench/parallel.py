"""Compare serial and scoped parallel FastHs. Include startup and join."""
import os
import platform
from pathlib import Path
from statistics import median
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))
EXE = ROOT / "bench" / "build" / ("parallel" + EXT)
RUNS = int(os.environ.get("RUNS", "5"))
COUNT = int(os.environ.get("COUNT", "100000000"))
if RUNS < 1 or not 1 <= COUNT <= 2**34:
    raise SystemExit("RUNS must be positive and COUNT must be in 1..2^34")
if platform.system() == "Linux":
    import resource
    _, hard = resource.getrlimit(resource.RLIMIT_STACK)
    resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))

EXE.parent.mkdir(exist_ok=True)
subprocess.run([FHS, "-O2", ROOT / "bench/fasths/parallel.hs", "-o", EXE],
               env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
samples = {workers: [] for workers in (0, 1, 2, 4, 8)}
expected = None
for trial in range(RUNS + 1):
    for workers in (samples if trial % 2 == 0 else reversed(samples)):
        start = time.perf_counter_ns()
        result = subprocess.check_output([EXE], input=f"{workers} {COUNT}\n".encode(), timeout=90)
        elapsed = (time.perf_counter_ns() - start) / 1e6
        if expected is None:
            expected = int(result)
        if int(result) != expected:
            raise ValueError(f"{workers} workers returned {result!r}, expected {expected}")
        if trial:
            samples[workers].append(elapsed)

print(f"{COUNT:,} inputs, {RUNS} samples, checksum {expected}")
print("| Participants | Median ms | Speedup vs serial |")
print("|---|---:|---:|")
baseline = median(samples[0])
for workers, times in samples.items():
    ms = median(times)
    print(f"| {workers or 'serial'} | {ms:.2f} | {baseline / ms:.2f}x |")

channel = EXE.with_name("channel" + EXT)
subprocess.run([FHS, "-O2", ROOT / "bench/fasths/channel.hs", "-o", channel],
               env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
messages = 1_000_000
times = []
for trial in range(RUNS + 1):
    start = time.perf_counter_ns()
    result = subprocess.check_output([channel], input=f"{messages}\n".encode(), timeout=90)
    elapsed = (time.perf_counter_ns() - start) / 1e9
    if int(result) != messages * (messages - 1) // 2:
        raise ValueError(f"channel checksum mismatch: {result!r}")
    if trial:
        times.append(elapsed)
print(f"\n{messages:,} Int messages, {median(times) * 1000:.2f} ms, "
      f"{messages / median(times) / 1e6:.2f} million messages/s")
