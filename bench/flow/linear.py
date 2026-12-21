"""Single-core Linux runs. Require a correct residual from every timed sample."""
import argparse
from functools import lru_cache
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import random
from statistics import median
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
OUT = ROOT/"build/flow"
SOURCES = [HERE/"Linear.hs", HERE/"linear.cpp", HERE/"linear.py",
           ROOT/"lib/Numeric/Schur.hs", ROOT/"lib/Numeric/Sparse.hs", ROOT/"lib/Data/Matrix.hs",
           ROOT/"bootstrap/fhs.ll.gz", ROOT/"tools/verify/native.py",
           ROOT/"rt/linear.inc", ROOT/"rt/fastrt.c", ROOT/"rt/list.inc", ROOT/"rt/simd.inc",
           ROOT/"src/Fhs/LLVM.hs", ROOT/"src/Fhs/MirCheck.hs", ROOT/"src/Fhs/Spec.hs"]
BINS = {"FastHs": OUT/"linear", "Eigen-Clang": OUT/"clang++", "Eigen-GCC": OUT/"g++"}
CASES = ((0, 32), (0, 96), (1, 8192), (1, 65536), (2, 8192), (3, 8192), (4, 1024), (4, 4096))
NAMES = ("Schur", "LDL", "CG", "BiCGSTAB", "LDL-grid")
HEADER = ["round", "method", "n", "name", "trial", "ns", "solve_ns", "residual", "checksum"]


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def hashes(paths):
    return {str(p.relative_to(ROOT)): digest(p) for p in paths}


def build():
    OUT.mkdir(parents=True, exist_ok=True)
    result = subprocess.check_output([ROOT/"bin/fhs", "-O2", "-march=native",
                                      "--recursion-limit=2048", "--json", HERE/"Linear.hs",
                                      "-o", BINS["FastHs"]], cwd=ROOT, text=True)
    manifest = json.loads(result)
    require(manifest["status"] == "proven" and
            manifest["binary_sha256"] == digest(BINS["FastHs"]), "unverified driver")
    (OUT/"linear.json").write_text(result)
    for compiler in ("clang++", "g++"):
        subprocess.run([compiler, "-std=c++17", "-O3", "-ffp-contract=off", "-march=native",
                        "-DNDEBUG", "-I"+str(ROOT/"build/numerics/prefix/usr/include/eigen3"),
                        HERE/"linear.cpp", "-o", OUT/compiler], cwd=ROOT, check=True, timeout=180)


@lru_cache(maxsize=None)
def reference(method, n):
    if method == "Schur":
        return sum((30*i*i+1494*i) % 4093/2048-1 for i in range(n))
    import numpy as np
    from scipy import sparse
    from scipy.sparse.linalg import spsolve
    i = np.arange(n)
    if method == "LDL-grid":
        w = math.isqrt(n)
        row = sparse.diags((-1., 2.5, -1.), (-1, 0, 1), shape=(w, w))
        a = sparse.kronsum(row, row, format="csr")
    else:
        a = sparse.diags((-1., 4., -0.5 if method == "BiCGSTAB" else -1.),
                         (-1, 0, 1), shape=(n, n), format="csr")
    return float(spsolve(a, 1+i%19/32) @ (1+i%37))


def summarize(rows, rounds, cases=CASES):
    samples = {}
    for r, method, n, name, trial, elapsed, solve, error, checksum in rows:
        key = (int(r), method, int(n), name, int(trial))
        elapsed, solve, error = int(elapsed), int(solve), float(error)
        require(key not in samples and elapsed > 0 and (solve > 0 if method in ("LDL", "LDL-grid") else solve == 0),
                "time or trial")
        require(math.isfinite(error) and 0 <= error <= 1.01e-8, "residual")
        require(math.isclose(float(checksum), reference(method, int(n)),
                             rel_tol=1.e-10, abs_tol=1.e-9), "reference result")
        samples[key] = (elapsed, solve, error)
    require(rounds > 0, "rounds")
    output = []
    for task, n in cases:
        stats = {}
        for name in BINS:
            data = [[samples.pop((r, NAMES[task], n, name, i)) for i in range(6)]
                    for r in range(rounds)]
            stats[name] = dict(first_ns=median(v[0][0] for v in data),
                               first_solve_ns=median(v[0][1] for v in data),
                               ns=median(median(x[0] for x in v[1:]) for v in data),
                               solve_ns=median(median(x[1] for x in v[1:]) for v in data),
                               max_residual=max(x[2] for v in data for x in v))
        output.append(dict(method=NAMES[task], n=n, stats=stats))
    require(not samples, "unexpected case")
    return output


def require_lead(cases, rounds):
    """All original cases must beat both Eigen builds, including reused solves."""
    require(rounds >= 15, "a release comparison requires at least 15 rounds")
    require([(c["method"], c["n"]) for c in cases] == [(NAMES[t], n) for t, n in CASES],
            "incomplete release comparison")
    losses = []
    for case in cases:
        stats = case["stats"]
        require(set(stats) == set(BINS), "missing competitor")
        keys = ("ns", "solve_ns") if case["method"] in ("LDL", "LDL-grid") else ("ns",)
        for key in keys:
            local = stats["FastHs"][key]
            peer, name = min((s[key], k) for k, s in stats.items() if k != "FastHs")
            require(local > 0 and peer > 0, "invalid time")
            print(case["method"], case["n"], key, name, f"{peer/local:.3f}x")
            if local >= peer:
                losses.append((case["method"], case["n"], key))
    require(not losses, f"no strict lead for {losses}")


def trials(fields):
    require(len(fields) == 24, "expected six trials of four fields")
    return [fields[i:i+4] for i in range(0, len(fields), 4)]


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--core", type=int, default=2)
    p.add_argument("--rounds", type=int, default=15)
    p.add_argument("--out", type=Path, default=HERE/"results")
    p.add_argument("--replay", action="store_true")
    p.add_argument("--binaries", action="store_true")
    p.add_argument("--require-lead", action="store_true")
    args = p.parse_args()
    raw, summary = args.out/"linear.csv", args.out/"linear.json"
    before = hashes(SOURCES)
    if args.replay:
        meta = json.loads(summary.read_text())
        require(meta["sources"] == before and meta["raw_sha256"] == digest(raw), "source or data")
        if args.binaries:
            require(meta["binaries"] == hashes(BINS.values()), "binary mismatch")
        with raw.open(newline="") as f:
            reader = csv.reader(f)
            require(next(reader) == HEADER, "schema")
            require(summarize(list(reader), meta["rounds"]) == meta["cases"], "results")
        print("Linear replay OK")
        if args.require_lead:
            require_lead(meta["cases"], meta["rounds"])
        return
    build()
    os.sched_setaffinity(0, {args.core})
    rng = random.Random(1102)
    rows = []
    jobs = [(task, n, name, path) for task, n in CASES for name, path in BINS.items()]
    for r in range(args.rounds):
        rng.shuffle(jobs)
        for task, n, name, path in jobs:
            fields = subprocess.check_output([path], input=f"{task}\n{n}\n", text=True,
                                             timeout=60, cwd=ROOT).split()
            for i, sample in enumerate(trials(fields)):
                rows.append([r, NAMES[task], n, name, i, *sample])
    cases = summarize(rows, args.rounds)
    require(before == hashes(SOURCES), "source changed")
    args.out.mkdir(parents=True, exist_ok=True)
    with raw.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(HEADER)
        writer.writerows(rows)
    summary.write_text(json.dumps(dict(cases=cases, rounds=args.rounds, core=args.core,
                                       sources=before, raw_sha256=digest(raw),
                                       binaries=hashes(BINS.values())), indent=2)+"\n")
    for c in cases:
        print(c["method"], c["n"], [(k, v["ns"], v["solve_ns"]) for k, v in c["stats"].items()])
    if args.require_lead:
        require_lead(cases, args.rounds)


if __name__ == "__main__":
    main()
