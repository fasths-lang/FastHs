"""Compare the same FastHs LLVM IR and runtime built with Clang, Linux + gold."""
import argparse
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "build/perf-goal/modes"
CLANG = os.getenv("CLANG", "clang")
PROFDATA = os.getenv("LLVM_PROFDATA", "llvm-profdata")
FLAGS = ["-O2", "-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
         "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections", "-fuse-ld=gold"]
# The training runs and held-out timings never share an input.
CASES = {"fib": ([25, 31], 38), "loop": ([1000001, 6789000], 100000000),
         "adt": ([17411, 51338], 500000), "lists": ([8192, 231777], 5000000)}


def timed(cmd, **kw):
    start = time.perf_counter_ns()
    proc = subprocess.run(cmd, check=True, stdout=subprocess.PIPE, **kw)
    return (time.perf_counter_ns() - start) / 1e6, proc.stdout


def compile_fhs(ir, exe, flags):
    return timed([CLANG, *FLAGS, *flags, ir, ROOT / "rt/fastrt.c", "-o", exe])[0]


def run(exe, n, **kw):
    return timed([exe], input=f"{n}\n".encode(), timeout=60, **kw)


def benchmark(name, runs, builds, rng):
    train, test = CASES[name]
    assert test not in train
    path = OUT / name
    path.mkdir(exist_ok=True)
    ir = path / f"{name}.ll"
    frontend_ms = []
    for _ in range(builds):
        ms, _ = timed([ROOT / "bin/fhs", "-S", "-O2", ROOT / f"bench/fasths/{name}.hs",
                       "-o", ir], env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        frontend_ms.append(ms)

    c_src = "lists_fused" if name == "lists" else name
    c_src = ROOT / f"bench/c/{c_src}.c"
    c_ms, _ = timed([CLANG, *FLAGS, c_src, "-o", path / "c"])
    c_full_ms, _ = timed([CLANG, *FLAGS, "-flto=full", c_src, "-o", path / "c-full"])
    ref = {n: run(path / "c", n)[1] for n in [*train, test]}

    instrument_ms = compile_fhs(ir, path / "training", ["-fprofile-generate"])
    train_ms = []
    profiles = []
    for n in train:
        raw = path / f"{n}.profraw"
        raw.unlink(missing_ok=True)
        ms, out = run(path / "training", n, env=dict(os.environ, LLVM_PROFILE_FILE=str(raw)))
        if out != ref[n]:
            raise ValueError(("training", n, out, ref[n]))
        train_ms.append(ms)
        profiles.append(raw)
    merged = path / "train.profdata"
    merge_ms, _ = timed([PROFDATA, "merge", *profiles, "-o", merged])
    _, info = timed([PROFDATA, "show", "--all-functions", "--counts", merged])
    if b"fast_main:" not in info or b"fast_rt_read_int:" not in info:
        raise ValueError("missing program or runtime profile counters")
    (path / "profile.txt").write_bytes(info)
    modes = {"plain": [], "cached": [], "full": ["-flto=full"], "thin": ["-flto=thin"],
             "pgo": [f"-fprofile-use={merged}", "-Werror=profile-instr-out-of-date",
                     "-Werror=profile-instr-unprofiled"]}
    compile_ms = {v: [] for v in modes}
    for _ in range(builds):
        order = list(modes)
        rng.shuffle(order)
        for v in order:
            if v == "cached":
                ms, _ = timed([CLANG, *FLAGS, ir, ROOT / "rt/fastrt.o", "-o", path / v])
            else:
                ms = compile_fhs(ir, path / v, modes[v])
            compile_ms[v].append(ms)

    samples = {v: [] for v in [*modes, "c", "c-full"]}
    for i in range(runs + 1):
        order = list(samples)
        rng.shuffle(order)
        for v in order:
            ms, out = run(path / v, test)
            if out != ref[test]:
                raise ValueError((v, test, out, ref[test]))
            if i:
                samples[v].append(ms)
    print(name, "output", ref[test].strip().decode(), "frontend", round(statistics.median(frontend_ms), 2),
          "training overhead", round(instrument_ms + sum(train_ms) + merge_ms, 2), flush=True)
    for v, times in samples.items():
        print(f"{v:5s} {statistics.median(times):7.3f}ms  "
              f"build {statistics.median(compile_ms.get(v, [c_ms if v == 'c' else c_full_ms])):7.2f}ms  "
              f"{(path / v).stat().st_size} bytes", flush=True)
    return dict(training=train, test=test, expected=ref[test].decode(), frontend_ms=frontend_ms,
                compile_ms=compile_ms, instrument_ms=instrument_ms, train_ms=train_ms,
                merge_ms=merge_ms, c_ms=c_ms, c_full_ms=c_full_ms, samples_ms=samples, flags=modes,
                executable_bytes={v: (path / v).stat().st_size for v in samples})


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=9)
    parser.add_argument("--builds", type=int, default=3)
    args = parser.parse_args()
    OUT.mkdir(parents=True, exist_ok=True)
    config = dict(clang=timed([CLANG, "--version"])[1].decode(), flags=FLAGS,
                  cpus=sorted(os.sched_getaffinity(0)))
    rng = random.Random(419)
    for case in CASES:
        config[case] = benchmark(case, args.runs, args.builds, rng)
        (OUT / "results.json").write_text(json.dumps(config, indent=2) + "\n")
