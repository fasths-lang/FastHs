"""Compare repeated scalar-output tape sweeps on the Rosenbrock chain."""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import random
from statistics import median
import subprocess
import tempfile

import numpy as np

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BIN = ROOT/"build/studio"
TOOLS = {"FastHs": "reverse", "FastHs/Expr": "reverse",
         "CppAD/Clang": "clang++-cppad", "CppAD/GCC": "g++-cppad",
         "ADOL-C/Clang": "clang++-adolc", "ADOL-C/GCC": "g++-adolc"}
SIZES = (256, 2048, 8192)


def analytic(n, hv):
    i = np.arange(n)
    x, v = (17*i % 127-63)/64, (11*i % 61-30)/32
    a, b = x[:-1], x[1:]
    out = np.zeros(n)
    if hv == 0:
        out[:-1] += -400*a*(b-a*a)+2*(a-1)
        out[1:] += 200*(b-a*a)
    else:
        out[:-1] += (1200*a*a-400*b+2)*v[:-1] - 400*a*v[1:]
        out[1:] += 200*v[1:] - 400*a*v[:-1]
    return out


def check(text, want):
    fields = text.splitlines()
    n = len(want)
    if len(fields) != 2*(1+n):
        raise ValueError(("output arity", len(fields)))
    times = []
    for offset in (0, n+1):
        elapsed = int(fields[offset])
        if elapsed <= 0:
            raise ValueError(("invalid timer", elapsed))
        times.append(elapsed)
        values = np.array(fields[offset+1:offset+1+n], dtype=np.float64)
        # All operands are binary fractions. Allow decimal formatting error.
        np.testing.assert_allclose(values, want, rtol=1.e-14, atol=1.e-13)
    return times


def summarize(rows, rounds):
    cases = []
    for hv in (0, 1):
        for n in SIZES:
            times = {}
            for name in TOOLS:
                parts = sorted(row for row in rows if row[1:4] == [hv, n, name])
                if [row[0] for row in parts] != list(range(rounds)):
                    raise ValueError((name, n, hv, "missing or duplicate round"))
                times[name] = [row[5] for row in parts]
            med = {k: median(v) for k, v in times.items()}
            peer, label = min((v, k) for k, v in med.items() if not k.startswith("FastHs"))
            cases.append(dict(task="H*v" if hv else "gradient", size=n, fasths_ns=med["FastHs"],
                              peer=label, peer_ns=peer, speedup=peer/med["FastHs"], median_ns=med,
                              traced_speedup=peer/med["FastHs/Expr"],
                              traced_wins=sum(a < b for a, b in zip(times["FastHs/Expr"], times[label])),
                              wins=sum(a < b for a, b in zip(times["FastHs"], times[label])),
                              mad_ns={k: median(abs(t-med[k]) for t in v) for k, v in times.items()}))
    return cases


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--rounds", type=int, default=15)
    p.add_argument("--core", type=int, default=2)
    p.add_argument("--out", type=Path, default=HERE/"results")
    args = p.parse_args()
    if args.rounds < 1:
        p.error("nonpositive round count")
    os.sched_setaffinity(0, {args.core})
    jobs = [(hv, n, label) for hv in (0, 1) for n in SIZES for label in TOOLS]
    rows = []
    rng = random.Random(90317)
    with tempfile.TemporaryDirectory() as work:
        for k in range(args.rounds):
            rng.shuffle(jobs)
            for hv, n, label in jobs:
                method = hv + (2 if label == "FastHs/Expr" else 0)
                run = subprocess.run([BIN/TOOLS[label]], input=f"{n}\n{method}\n", text=True,
                                     capture_output=True, check=True, cwd=work, timeout=45)
                t = check(run.stdout, analytic(n, hv))
                rows.append([k, hv, n, label, *t])
    cases = summarize(rows, args.rounds)
    args.out.mkdir(parents=True, exist_ok=True)
    raw = args.out/"reverse.csv"
    with raw.open("w") as dst:
        writer = csv.writer(dst, lineterminator="\n")
        writer.writerow(["round", "hvp", "size", "name", "warm_ns", "ns"])
        writer.writerows(rows)
    src = [HERE/f for f in ("reverse.py", "Reverse.hs", "reverse.cpp", "ad.sha256", "build_reverse.sh")]
    src += [ROOT/"lib/Numeric/Reverse.hs", ROOT/"lib/Numeric/AutoDiff.hs"]
    binaries = [BIN/name for name in TOOLS.values()]
    data = dict(rounds=args.rounds, core=args.core, raw_sha256=sha(raw),
                sources={str(p.relative_to(ROOT)): sha(p) for p in src},
                binaries={str(p.relative_to(ROOT)): sha(p) for p in binaries}, cases=cases)
    (args.out/"reverse.json").write_text(json.dumps(data, indent=2)+"\n")
    for c in cases:
        print("{task:10} {size:8} {fasths_ns:8} {peer_ns:8} {speedup:.3f}x {peer}".format(**c))


if __name__ == "__main__":
    main()
