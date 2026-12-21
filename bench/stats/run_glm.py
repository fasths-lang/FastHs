"""Single-core GLM fits, including standard errors, with a replayable R oracle."""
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
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
NAMES = ["gaussian", "binomial", "poisson"]
SIZES = [8193, 65537]


def rows(cmd, count, data=None):
    values = list(map(float, subprocess.check_output(cmd, input=data, text=True, timeout=180).split()))
    if len(values) != count*9:
        raise ValueError("incomplete GLM results")
    return [values[i:i+9] for i in range(0, len(values), 9)]


def summarize(record):
    warm, count = record["warmup"], record["warmup"]+record["rounds"]
    if not 0 < warm < count:
        raise ValueError("invalid sample counts")
    result = {}
    for size in SIZES:
        for name in NAMES:
            job = f"{name}-{size}"
            fits = record["samples"][job]
            if set(fits) != {"FastHs", "R", "statsmodels"}:
                raise ValueError(job)
            ref = fits["R"][0][2:]
            times = {}
            for peer, samples in fits.items():
                if len(samples) != count:
                    raise ValueError("wrong sample count")
                for row in samples:
                    if len(row) != 9 or not all(map(math.isfinite, row)) or row[0] <= 0 or row[1] < 1:
                        raise ValueError((job, peer, row))
                    if not all(math.isclose(x, y, rel_tol=1e-9, abs_tol=1e-12)
                               for x, y in zip(row[2:], ref)):
                        raise ValueError((job, peer, row[2:], ref))
                times[peer] = median(row[0] for row in samples[warm:])
            best = min(("R", "statsmodels"), key=times.get)
            result[job] = dict(median_ns=times, fastest_peer=best, ratio=times[best]/times["FastHs"])
    return result


def digest(file):
    return hashlib.sha256(file.read_bytes()).hexdigest()


def python_fits(sm, n, count):
    import numpy as np
    i = np.arange(n, dtype=np.int64)
    a = ((7919*i+53) % 65521)/32768-1
    b = ((24593*i+73) % 131071)/65536-1
    u = ((10711*i+99) % 32749)/16384-1
    t = .3*a-.2*b
    x = np.column_stack((np.ones(n), a, b))
    families = [sm.families.Gaussian(), sm.families.Binomial(), sm.families.Poisson()]
    for family, y in zip(families, (1+t+u, (u<t).astype(float), np.floor(3+2*u+t))):
        trials = []
        for _ in range(count):
            start = time.perf_counter_ns()
            fit = sm.GLM(y, x, family=family).fit(maxiter=25, atol=1e-15, rtol=1e-14)
            dev, params, se = fit.deviance, fit.params, fit.bse
            elapsed = time.perf_counter_ns()-start
            if not fit.converged:
                raise ValueError("statsmodels did not converge")
            trials.append([elapsed, fit.fit_history["iteration"], dev, *params, *se])
        yield trials


def measure(args):
    if os.name == "nt":
        if not 0 <= args.core < 64 or not ctypes.windll.kernel32.SetProcessAffinityMask(
                ctypes.c_void_p(-1), ctypes.c_size_t(1 << args.core)):
            raise RuntimeError("could not set processor affinity")
    else:
        os.sched_setaffinity(0, {args.core})
    for key in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
        os.environ[key] = "1"
    import statsmodels.api as sm
    samples = {}
    count = args.warmup+args.rounds
    for n in SIZES:
        oracle = rows([args.rscript, "--vanilla", HERE/"glm.R", str(n), str(count)], 3*count)
        for task, py in enumerate(python_fits(sm, n, count)):
            values = rows([args.fhs.resolve()], count, f"{task}\n{n}\n{count}\n")
            samples[f"{NAMES[task]}-{n}"] = {"R": oracle[task*count:(task+1)*count],
                                            "FastHs": values, "statsmodels": py}
    files = [HERE/"GLM.hs", HERE/"glm.R", HERE/"run_glm.py",
             ROOT/"lib/Statistics/GLM.hs", ROOT/"lib/Numeric/Analysis.hs"]
    return dict(core=args.core, platform=platform.platform(), warmup=args.warmup, rounds=args.rounds,
                statsmodels=sm.__version__,
                r_version=subprocess.check_output([args.rscript, "--version"], text=True).strip(),
                source_sha256={p.relative_to(ROOT).as_posix(): digest(p) for p in files},
                binary_sha256=digest(args.fhs), samples=samples)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--fhs", type=Path)
    parser.add_argument("--rscript", default="Rscript")
    parser.add_argument("--core", default=2, type=int)
    parser.add_argument("--warmup", default=7, type=int)
    parser.add_argument("--rounds", default=15, type=int)
    parser.add_argument("--replay", action="store_true")
    args = parser.parse_args()
    if args.replay:
        record = json.loads(args.out.read_text(encoding="utf-8"))
        if summarize(record) != record["summary"]:
            raise ValueError("summary differs from raw measurements")
    else:
        if not args.fhs or min(args.warmup, args.rounds) < 1:
            parser.error("provide --fhs and positive warmup and rounds")
        record = measure(args)
        record["summary"] = summarize(record)
        args.out.write_text(json.dumps(record, indent=2, allow_nan=False)+"\n", encoding="utf-8")
    for name, data in record["summary"].items():
        t = data["median_ns"]
        print(f"{name:16} FastHs {t['FastHs']/1e6:.3f} ms   R {t['R']/1e6:.3f} ms"
              f"   statsmodels {t['statsmodels']/1e6:.3f} ms   {data['ratio']:.2f}x")


if __name__ == "__main__":
    main()
