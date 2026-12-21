"""Single-core Linux comparison. Validate both executions in every process."""
import argparse
import csv
from datetime import datetime, timezone
from hashlib import sha256
import json
import math
import os
from pathlib import Path
import platform
import random
from statistics import median
import subprocess

THREADS = dict(OPENBLAS_NUM_THREADS="1", OMP_NUM_THREADS="1", MKL_NUM_THREADS="1",
               MKL_THREADING_LAYER="SEQUENTIAL", MKL_DYNAMIC="FALSE")
os.environ.update(THREADS)
import numpy as np

SOURCE = Path(__file__).resolve().parent
ROOT = SOURCE.parents[1]
BIN = ROOT / "build/numerics"
COMPILERS = ("g++", "clang++")
CASES = [(0, 4_000_000), (1, 1_200_000), (2, 100_000),
         *((3, n) for n in (128, 256, 384, 512, 768, 1024, 1500, 1536, 2000)),
         (5, 100_000), (6, 200_000), (7, 32), (7, 64), (7, 128)]
PEERS = {0: ("boost", "boost-pair", "gsl"), 1: ("boost", "gsl"), 2: ("boost", "gsl"),
         3: ("eigen", "blas", "mkl"), 5: ("quantlib",), 6: ("eigen",),
         7: ("eigen", "blas", "mkl")}
HEADER = ("round", "task", "size", "name", "warm_ns", "warm_sum", "ns", "sum")


def names(task, n):
    yield "fhs"
    if task == 3 and n >= 896:
        yield "fhs-fast"
    if task == 0:
        yield "fhs-direct"
        yield "rust-autodiff"
        yield "rust-autodiff-pair"
    if task == 3:
        yield "rust-matrixmultiply"
    for impl in PEERS[task]:
        for compiler in COMPILERS:
            yield f"{compiler}-{impl}"


def reference(task, n):
    if task in (3, 7):
        i, j = np.ogrid[:n*(2 if task == 7 else 1), :n]
        a = ((31*i + 7*j + i*j) % 257 - 128)/128.
        if task == 7:
            return 2*n + math.fsum(np.linalg.svd(a, compute_uv=False))
        b = ((13*i + 19*j + i*j) % 251 - 125)/128.
        c = a @ b
        return np.sum(c*c).item()
    if task == 6:
        i, j = np.ogrid[:n, :5]
        w = (((5*i+j)*7) % 61 - 30)/32.
        y = np.sum(w * (((i+j)*13) % 97)/128., axis=1)
        return np.dot(y, y).item()

    def value(i):
        x = 0.25+i/2048.
        if task == 0:
            return (1-x*x)/(1+x*x)**2
        if task in (1, 2):
            return math.atan(x)
        if task == 5:
            mu = math.log(100)+(.05-.015-.25**2/2)/2
            v = .25/math.sqrt(3.)
            k = 80+40*x
            d = (mu-math.log(k))/v
            return .5*math.exp(-.05)*(math.exp(mu+v*v/2)*math.erfc(-(d+v)/math.sqrt(2.))
                                     -k*math.erfc(-d/math.sqrt(2.)))
        raise ValueError(task)

    return math.fsum((n//1024 + (i < n % 1024))*value(i) for i in range(1024))


def checked(fields, want):
    if len(fields) != 4:
        raise ValueError(f"malformed output {fields}")
    warm, x, elapsed, y = int(fields[0]), float(fields[1]), int(fields[2]), float(fields[3])
    if min(warm, elapsed) <= 0:
        raise ValueError(f"non-positive duration {fields}")
    for sample in (x, y):
        if not math.isfinite(sample) or not math.isclose(sample, want, rel_tol=2e-10, abs_tol=1e-12):
            raise ValueError(f"checksum {sample}, expected {want}")
    return warm, x, elapsed, y


def measure(task, n, name, want):
    if name.startswith("fhs"):
        command = [BIN/"fhs"]
        if name == "fhs-fast":
            task = 4
        elif name == "fhs-direct":
            task = 8
    elif name.startswith("rust-"):
        command = [BIN/"rust-numerics", name.removeprefix("rust-")]
    else:
        compiler, impl = name.split("-", 1)
        vendor = "mkl" if impl == "mkl" else "blas"
        command = [BIN/f"{compiler}-{vendor}", impl]
    output = subprocess.check_output(command, input=f"{task}\n{n}\n", text=True, timeout=60)
    return checked(output.split(), want)


def summarize(rows, rounds, cases=CASES):
    # Recompute the independent checksums, even when replaying a saved run.
    samples = {(t, n, name): {} for t, n in cases for name in names(t, n)}
    refs = {(t, n): reference(t, n) for t, n in cases}
    for r, t, n, name, *values in rows:
        key = int(t), int(n), name
        if key not in samples or int(r) in samples[key]:
            raise ValueError(f"unexpected or repeated observation {key} {r}")
        samples[key][int(r)] = checked(values, refs[key[:2]])[2]
    if rounds < 1 or any(set(s) != set(range(rounds)) for s in samples.values()):
        raise ValueError("incomplete benchmark")
    results = []
    for t, n in cases:
        medians = {p: median(samples[t, n, p].values()) for p in names(t, n)}
        deviations = {p: median(abs(x - medians[p]) for x in samples[t, n, p].values())
                      for p in medians}
        def best(local):
            return min((v, k) for k, v in medians.items() if k.startswith("fhs") == local)
        hs, local = best(True)
        peer, other = best(False)
        wins = sum(samples[t, n, local][r] < samples[t, n, other][r] for r in range(rounds))
        results.append(dict(task=t, size=n, local=local, peer=other, ratio=peer/hs,
                            paired_wins=wins, median_ns=medians, mad_ns=deviations, reference=refs[t, n]))
        print(f"{t} {n:8} {local:9} {hs/1e6:9.4f} {other:18} {peer/1e6:9.4f}"
              f"  {peer/hs:.3f}x  {wins}/{rounds}")
    return results


def digest(path):
    with path.open("rb") as stream:
        return sha256(stream.read()).hexdigest()


def metadata():
    binaries = ["fhs", "rust-numerics", *(f"{c}-{v}" for c in COMPILERS for v in ("blas", "mkl"))]
    hashes = {b: digest(BIN/b) for b in binaries}
    if hashes["fhs"] != json.loads((BIN/"fhs.json").read_text())["binary_sha256"]:
        raise ValueError("FastHs verification report and measured executable differ")
    versions = {c: subprocess.check_output([c, "--version"], text=True).splitlines()[0]
                for c in (*COMPILERS, "rustc")}
    sources = [SOURCE/f for f in ("Bench.hs", "peers.cpp", "linalg.cpp", "sha256.txt", "build.sh", "run.py")]
    sources += [SOURCE/"rust"/f for f in ("Cargo.toml", "Cargo.lock", "src/main.rs")]
    sources += [ROOT/"rt/simd.inc", ROOT/"lib/Data/Matrix.hs", ROOT/"lib/FastPrelude.hs",
                ROOT/"lib/Finance/Exotic.hs", *sorted((ROOT/"lib/Numeric").glob("*.hs"))]
    return dict(linux=platform.release(), numpy=np.__version__, cpu=next(
                line.split(":")[1].strip() for line in Path("/proc/cpuinfo").read_text().splitlines()
                if line.startswith("model name")), threads=THREADS, versions=versions,
                binaries=hashes, sources={str(p.relative_to(ROOT)): digest(p) for p in sources})


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--rounds", type=int, default=11)
    parser.add_argument("--cpu", type=int, default=2)
    parser.add_argument("--seed", type=int, default=419)
    parser.add_argument("--out", type=Path, default=BIN/"results")
    parser.add_argument("--replay", action="store_true")
    args = parser.parse_args()
    csvfile, report = args.out/"raw.csv", args.out/"report.json"
    if args.replay:
        data = json.loads(report.read_text())
        with csvfile.open() as stream:
            reader = csv.reader(stream)
            if tuple(next(reader)) != HEADER:
                raise ValueError("invalid CSV header")
            results = summarize(reader, data["rounds"])
        # Reference BLAS builds may differ by a few low bits. Both
        # reference sets must agree, and timing statistics must be exact.
        for saved, computed in zip(data["results"], results):
            if not math.isclose(saved.pop("reference"), computed.pop("reference"), rel_tol=2e-12):
                raise ValueError("reference mismatch")
        if data["raw_sha256"] != digest(csvfile) or data["results"] != results:
            raise ValueError("raw results disagree with report")
        return
    if args.rounds < 1:
        parser.error("rounds must be positive")
    os.sched_setaffinity(0, {args.cpu})
    args.out.mkdir(parents=True, exist_ok=False)
    rng = random.Random(args.seed)
    data = metadata()
    refs = {(t, n): reference(t, n) for t, n in CASES}
    started = datetime.now(timezone.utc).isoformat()
    rows = []
    with csvfile.open("x") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(HEADER)
        for r in range(args.rounds):
            cases = CASES.copy()
            rng.shuffle(cases)
            for task, size in cases:
                methods = list(names(task, size))
                rng.shuffle(methods)
                for name in methods:
                    try:
                        row = (r, task, size, name, *measure(task, size, name, refs[task, size]))
                    except Exception as error:
                        raise RuntimeError((r, task, size, name)) from error
                    writer.writerow(row)
                    rows.append(row)
            stream.flush()
            print(f"round {r+1}/{args.rounds} verified", flush=True)
    if data != metadata():
        raise ValueError("sources or binaries changed during run")
    data.update(started=started, cpu_id=args.cpu, rounds=args.rounds, seed=args.seed,
                raw_sha256=digest(csvfile), results=summarize(rows, args.rounds))
    report.write_text(json.dumps(data, indent=2)+"\n")


if __name__ == "__main__":
    main()
