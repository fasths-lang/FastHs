"""End-to-end public API timings. Inputs and result verification outside the timer."""
import argparse
import ctypes
import hashlib
import json
import math
import os
from pathlib import Path
import platform
from statistics import median
import subprocess
import tempfile
import time
import xml.etree.ElementTree as ET

for var in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[var] = "1"

import numpy as np
import scipy
from scipy import special, stats

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
NAMES = ["mean+var", "cor", "lm", "dnorm", "pnorm", "hist", "median", "scatter SVG"]
NUMERIC = {"FastHs", "FastHs lists", "Clang/Eigen", "Rust", "R", "NumPy/SciPy/Matplotlib"}
PLOTS = {"FastHs", "R", "NumPy/SciPy/Matplotlib"}


def inputs(n):
    i = np.arange(n, dtype=np.int64)
    x = (i*7919+73) % 65521 / 8192 - 4
    y = .375*x + (i*24593+53) % 131071 / 16384 - 4
    return x, y


def expected(x, y):
    n = len(x)
    a, b = math.fsum(x)/n, math.fsum(y)/n
    dx, dy = x-a, y-b
    xx, yy, xy = map(math.fsum, (dx*dx, dy*dy, dx*dy))
    hist = np.bincount(np.maximum(1, np.ceil((x+4)*8).astype(int)), minlength=65)
    return [a+xx/(n-1), xy/math.sqrt(xx*yy), b+(1-a)*xy/xx,
            math.fsum(stats.norm.pdf(x)), math.fsum(special.ndtr(x)),
            int(hist @ np.arange(65)), float(np.median(x)), None]


def python_runs(tmp, rounds, x, y):
    import matplotlib
    from matplotlib.figure import Figure

    def fit():
        a = x.mean()
        dx = x-a
        b = y.mean()
        slope = dx @ (y-b) / (dx @ dx)
        return (b-a*slope, slope)

    def corr():
        dx, dy = x-x.mean(), y-y.mean()
        return dx @ dy / math.sqrt((dx @ dx)*(dy @ dy))

    def scatter():
        fig = Figure(figsize=(840/72, 480/72))
        ax = fig.subplots()
        ax.scatter(x[:4096], y[:4096], color="#137d83", s=18)
        ax.set(xlabel="x", ylabel="y", title="Sample")
        fig.savefig(tmp/"mpl.svg")

    jobs = [lambda: (x.mean(), x.var(ddof=1)), corr, fit,
            lambda: np.exp(-.5*x*x)*.39894228040143268,
            lambda: special.ndtr(x), lambda: np.histogram(-x, bins=64, range=(-4, 4))[0][::-1],
            lambda: np.median(x), scatter]
    for k, fn in enumerate(jobs):
        for _ in range(rounds):
            start = time.perf_counter_ns()
            z = fn()
            ns = time.perf_counter_ns()-start
            if k == 7:
                value = (tmp/"mpl.svg").stat().st_size
            elif k == 5:
                value = z @ np.arange(1, 65)
            else:
                value = np.sum(z)
            yield k, ns, float(value)


def run(cmd, tmp, data=None):
    return subprocess.check_output(cmd, cwd=tmp, text=True, input=data, timeout=120).splitlines()


def check(k, ns, value, reference):
    if not math.isfinite(ns) or ns <= 0 or not math.isfinite(value):
        raise ValueError((k, ns, value))
    if k == 7:
        if value < 500:
            raise ValueError("empty plot")
    elif not math.isclose(value, reference[k], rel_tol=3e-10, abs_tol=1e-11):
        raise ValueError((NAMES[k], value, reference[k]))


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def sources():
    paths = [HERE/f for f in ("Bench.hs", "peer.cpp", "peer.rs", "peer.R", "run.py")]
    paths += [ROOT/"native/statistics/kernels.c", ROOT/"lib/Graphics/Statistics.hs"]
    paths += [ROOT/"lib/Numeric/Analysis.hs"]
    paths += sorted((ROOT/"lib/Statistics").glob("*.hs"))
    return {p.relative_to(ROOT).as_posix(): digest(p) for p in paths}


def summarize(record):
    samples = record["samples_ns_value"]
    warm, rounds = record["warmup"], record["rounds"]
    if set(samples) != set(NAMES) or min(warm, rounds) < 1 or not 4096 <= record["n"] <= 1048576:
        raise ValueError("invalid suite")
    reference = expected(*inputs(record["n"]))
    summary = {}
    for k, name in enumerate(NAMES):
        peers = samples[name]
        if set(peers) != (PLOTS if k == 7 else NUMERIC):
            raise ValueError(("incomplete peer list", name))
        times = {}
        for peer, rows in peers.items():
            if len(rows) != warm+rounds:
                raise ValueError(("missing samples", name, peer))
            for ns, value in rows:
                check(k, ns, value, reference)
            times[peer] = median(ns for ns, _ in rows[warm:])
        best = min((p for p in times if not p.startswith("FastHs")), key=times.get)
        summary[name] = dict(median_ns=times, fastest_peer=best, ratio=times[best]/times["FastHs"])
        if "FastHs lists" in times:
            summary[name]["list_ratio"] = times[best]/times["FastHs lists"]
    return summary


def display(summary):
    for name, data in summary.items():
        times, best = data["median_ns"], data["fastest_peer"]
        lists = f"   lists {times['FastHs lists']/1e3:9.1f} us {data['list_ratio']:.3f}x" if "list_ratio" in data else ""
        print(f"{name:14} {times['FastHs']/1e3:9.1f} us   {best:23} {times[best]/1e3:9.1f} us"
              f"  {data['ratio']:.3f}x{lists}")


def experiment(args, tmp):
    import matplotlib
    n, count = args.n, args.rounds+args.warmup
    x, y = inputs(n)
    reference = expected(x, y)
    exe, cpp, rust = args.fhs.resolve(), args.peer.resolve(), args.rust.resolve()
    cert = json.loads(exe.with_suffix(".json").read_text(encoding="utf-8-sig"))
    if cert["status"] != "proven" or cert["binary_sha256"] != digest(exe):
        raise ValueError("unverified FastHs driver")
    samples = {name: {} for name in NAMES}

    def collect(peer, entries, tasks):
        groups = {k: [] for k in tasks}
        for k, ns, v in entries:
            check(k, ns, v, reference)
            groups[k].append([ns, v])
        for k, rows in groups.items():
            if len(rows) != count:
                raise ValueError((k, len(rows)))
            samples[NAMES[k]][peer] = rows

    def fast(tasks):
        for k, task in enumerate(tasks):
            size = min(n, 4096) if k == 7 else n
            numbers = list(map(float, " ".join(run([exe], tmp, f"{task}\n{size}\n{count}\n")).split()))
            if len(numbers) != 2*count:
                raise ValueError(k)
            for ns, v in zip(numbers[::2], numbers[1::2]):
                yield k, ns, v

    def external(cmd):
        for line in run(cmd, tmp):
            k, ns, v = line.split()
            yield int(k), float(ns), float(v)

    r = str(Path(args.rscript).resolve()) if Path(args.rscript).is_file() else args.rscript
    collect("FastHs", fast(range(8)), range(8))
    collect("FastHs lists", fast([9, 11, 12, 10, 8, 14, 13]), range(7))
    collect("Clang/Eigen", external([cpp, str(n), str(count)]), range(7))
    collect("Rust", external([rust, str(n), str(count)]), range(7))
    collect("R", external([r, "--vanilla", HERE/"peer.R", str(n), str(count)]), range(8))
    collect("NumPy/SciPy/Matplotlib", python_runs(tmp, count, x, y), range(8))
    for file in ["fast.svg", "r.svg", "mpl.svg"]:
        svg = ET.parse(tmp/file).getroot()
        assert svg.tag.endswith("}svg")
        points = sum(len(svg.findall(".//{*}"+tag)) for tag in ("circle", "use", "path"))
        if points < min(4096, n):
            raise ValueError((file, points))
    return dict(n=n, core=args.core, warmup=args.warmup, rounds=args.rounds, platform=platform.platform(),
                source_sha256=sources(),
                versions=dict(numpy=np.__version__, scipy=scipy.__version__, matplotlib=matplotlib.__version__,
                              R=run([r, "--version"], tmp)[0]),
                binary_sha256=dict(fast=digest(exe), cpp=digest(cpp), rust=digest(rust)), reference=reference,
                samples_ns_value=samples)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--fhs", type=Path)
    ap.add_argument("--peer", type=Path)
    ap.add_argument("--rust", type=Path)
    ap.add_argument("--rscript", default="Rscript")
    ap.add_argument("--n", type=int, default=262147)
    ap.add_argument("--core", type=int, default=2)
    ap.add_argument("--rounds", type=int, default=11)
    ap.add_argument("--warmup", type=int, default=3)
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--replay", action="store_true")
    args = ap.parse_args()
    if args.replay:
        record = json.loads(args.out.read_text(encoding="utf-8"))
        summary = summarize(record)
        if summary != record["summary"]:
            raise ValueError("summary differs from raw measurements")
        display(summary)
        return
    if not (args.fhs and args.peer and args.rust):
        ap.error("measurement requires --fhs, --peer and --rust")
    if not 4096 <= args.n <= 1048576 or args.rounds < 1 or args.warmup < 1 or args.core < 0:
        ap.error("require 4096..1048576 observations, positive counts and a valid core")
    if os.name == "nt":
        if args.core >= 64 or not ctypes.windll.kernel32.SetProcessAffinityMask(
                ctypes.c_void_p(-1), ctypes.c_size_t(1 << args.core)):
            raise RuntimeError("could not set processor affinity")
    else:
        os.sched_setaffinity(0, {args.core})
    with tempfile.TemporaryDirectory() as folder:
        results = experiment(args, Path(folder))
    results["summary"] = summarize(results)
    display(results["summary"])
    args.out.write_text(json.dumps(results, indent=2, allow_nan=False)+"\n", encoding="utf-8")


if __name__ == "__main__":
    main()
