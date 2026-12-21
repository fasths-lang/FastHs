"""Compare the original compiler with the serial, reduction and fusion changes."""
import argparse
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time
from containers import ROOT, BASE, build

WORK = ROOT/"build/perf-goal/serial"
BASELINE = ROOT/"build/perf-goal"/BASE[:7]


def prepare():
    if not (BASELINE/"bin/fhs").exists():
        BASELINE.mkdir(parents=True, exist_ok=True)
        data = subprocess.check_output(["git", "archive", BASE], cwd=ROOT)
        subprocess.run(["tar", "-xf", "-", "-C", BASELINE], input=data, check=True)
        subprocess.run(["make", "-j3", "bin/fhs", "rt/fastrt.o"], cwd=BASELINE, check=True)


def wrap(x):
    return (x+(1 << 63)) % (1 << 64) - (1 << 63)


def reference(mode, n, k):
    if mode == 8:
        return wrap(n*(n-1)*(2*n-1)//6 + n*k*5 + (5+k)*(n//2))
    total = 0
    for i in range(1, k+1):
        s = (2*i+n-1)*n//2
        if mode == 0:
            total += s
        elif mode == 1:
            total += i
        elif mode == 2:
            total += i+n-1
        elif mode == 3:
            total += 0
        elif mode == 4:
            total += 3*(n+1) + sum((n-j)*(i+j) for j in range(n))
        elif mode == 5:
            total += (n-i)*(n-1+i)//2
        elif mode == 6:
            total += sum(x*x+4 for x in range(i, i+n))
        else:
            xs = [x for x in range(i, i+n) if not (x*x*6364136223846793005 & 65536)]
            total += len(xs) + xs[-1]
    return wrap(total)


def main(args):
    WORK.mkdir(parents=True, exist_ok=True)
    prepare()
    src = "serial.hs"
    paths = {"base": build(BASELINE, "base", [], work=WORK, source=src, compiler=BASELINE/"bin/fhs")}
    for k, passes in [("new", "none"), ("hints", "licm,mask,loops")]:
        paths[k] = build(ROOT, k, ["--mir-passes="+passes], work=WORK, source=src)
        ir = paths[k].with_suffix(".ll").read_text()
        for marker in ("foldlZipWith", "foldlScanl", "foldlTakeWhile", "sumLengthMap",
                       "call i64 @fast_rt_reduce_int", "filterIntPacked"):
            if marker not in ir:
                raise ValueError((k, marker))
        subprocess.run(["opt", "-passes=verify", "-disable-output", paths[k].with_suffix(".ll")], check=True)
    paths["baseline-isa"] = paths["new"]
    for factor in (1, 2, 4, 8):
        exe = WORK/f"factor{factor}"
        paths[exe.name] = exe
        subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-Wno-override-module", "-fno-builtin",
                        "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections",
                        f"-DFASTHS_SUM_INTERLEAVE={factor}", f"-DFASTHS_EXTREMA_INTERLEAVE={factor}",
                        WORK/"new.ll", ROOT/"rt/fastrt.c", "-o", exe], check=True)
    rng = random.Random(419)
    results = {}
    for mode, key in enumerate(("sum", "min", "max", "zip", "scan", "prefix", "shared", "filter", "loop")):
        n, k = (20000000, 37) if mode == 8 else (131072, 64 if mode < 3 else 20)
        expected = reference(mode, n, k)
        data = f"{mode} {n} {k}\n".encode()
        modes = list(paths) if mode < 3 else ["base", "new", "hints"]
        samples, peaks = {m: [] for m in modes}, {}
        for i in range(args.runs+2):
            rng.shuffle(modes)
            for m in modes:
                path = paths[m]
                if i == 0:
                    if m.startswith("factor"):
                        continue
                    path = path.with_suffix(".tracked")
                start = time.perf_counter_ns()
                env = dict(os.environ, FASTHS_SIMD="baseline") if m == "baseline-isa" else os.environ
                p = subprocess.run([path], input=data, capture_output=True, timeout=45, check=True, env=env)
                ms = (time.perf_counter_ns()-start)/1e6
                if int(p.stdout) != expected:
                    raise ValueError((key, m, p.stdout, expected))
                if not i:
                    peaks[m] = json.loads(p.stderr.split(b"FASTHS_METRICS ")[1])["region_peak_bytes"]
                elif i > 1:
                    samples[m].append(ms)
        results[key] = dict(n=n, k=k, expected=expected, ms=samples, peak=peaks)
        print(key, {m: round(statistics.median(v), 3) for m, v in samples.items()}, peaks, flush=True)
        (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=9)
    main(parser.parse_args())
