"""Extended synchronized CUDA sweep, small submissions and FP64 oracles.

Run from the repository root after make build/kuda-bench build/kuda-launch
build/tiny. The optional previous directory contains the earlier FastHs
binaries compiled with the same size list and without the packed API.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
from statistics import median
import struct
import subprocess
import time

import numpy as np

from kuda import cublas_rows, ROOT, SIZES

LARGE = (*SIZES, 1536, 2048, 3072, 4096)
SMALL = (8, 16, 32, 64)
BUILD = ROOT / "build"


def uniform(n, seed):
    # Double the LCG prefix by applying the jump of exactly its length.
    x = np.empty(n*n, dtype=np.uint32)
    a, b = 1664525, 1013904223
    x[0] = (a*seed+b) & 0xffffffff
    p = 1
    while p < x.size:
        x[p:2*p] = x[:min(p, x.size-p)]*np.uint32(a)+np.uint32(b)
        a, b = (a*a) & 0xffffffff, (b*(a+1)) & 0xffffffff
        p *= 2
    return (x.reshape(n, n) >> 8).astype(np.float64) * 2.**-23 - 1.


def matrices(path, shapes):
    with path.open("rb") as f:
        if f.read(8) != struct.pack("<4sI", b"FHK1", len(shapes)):
            raise ValueError(f"invalid checkpoint {path}")
        for m, n in shapes:
            if f.read(8) != struct.pack("<II", m, n):
                raise ValueError(f"invalid shape {path}")
            yield np.fromfile(f, dtype="<f4", count=m*n).reshape(m, n)
        if f.read(1):
            raise ValueError(f"trailing bytes {path}")


def check(actual, reference, k):
    if actual.shape != reference.shape or not np.isfinite(reference).all():
        raise ValueError("invalid reference or shape")
    diff = np.abs(actual - reference)
    # The original 1e-4 floor applies through 1024. Longer FP32 sums
    # use a proportional floor. Also retain actual max and RMS errors.
    limit = np.maximum(1.e-4*max(1, k/1024), 1.e-5*np.abs(reference))
    if not np.all(diff <= limit):
        raise ValueError(f"FP64 mismatch for k={k}, max error {np.max(diff)}")
    return {"max": float(diff.max()), "rms": float(np.sqrt(np.mean(diff*diff)))}


def validate_small(n, previous):
    (x, y, z, *jobs) = matrices(BUILD/f"launch-{n}.fhk", [(64*n, n)]*3+[(n, n)]*64)
    individual = np.stack(jobs)
    if not previous and not np.array_equal(z.reshape(64, n, n), individual):
        raise ValueError(f"packed and individual outputs differ for n={n}")
    return check(individual, x.reshape(64, n, n).astype(float) @ y.reshape(64, n, n).astype(float), n)


def validate_large(n, peer):
    (a,) = matrices(BUILD/f"gemm-{n}.fhk", [(n,n)])
    ref = uniform(n, 123) @ uniform(n, 456)
    result = {"KUDA": check(a, ref, n)}
    if peer:
        other = np.fromfile(BUILD/f"blas-{n}.bin", dtype="<f4").reshape(n, n)
        result["cuBLAS"] = check(other, ref, n)
    return result


def parse(lines, runs, launch=False, previous=False):
    modes = ["single", "serial", "queued"] + ([] if previous else ["packed"])
    rows = {(n, mode): [] for n in SMALL for mode in modes} if launch else {(n, "gemm"): [] for n in LARGE}
    for line in lines:
        n, *mode, a, b = line.split()
        if len(mode) != int(launch):
            raise ValueError("bad sample width")
        key = (int(n), mode[0] if launch else "gemm")
        pair = int(a), int(b)
        if key not in rows or min(pair) < 0 or sum(pair) == 0 or (not launch and min(pair) == 0):
            raise ValueError(f"invalid timing {line}")
        rows[key].append(pair)
    if runs < 1 or any(len(v) != runs for v in rows.values()):
        raise ValueError("missing or repeated sample")
    return {f"{n}-{mode}": v for (n, mode), v in rows.items()}


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def order(keys, trial, peer):
    # cuBLAS consumes a checked KUDA checkpoint. In later rounds this
    # can also be the output of the preceding round.
    jobs = list(keys)
    if trial % 2:
        jobs.reverse()
    if peer:
        jobs.insert(len(jobs) - trial % (len(jobs)+1), "cuBLAS")
    return jobs


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--cublas", type=Path)
    p.add_argument("--previous", type=Path, help="directory with large, launch and tiny executables")
    p.add_argument("--runs", type=int, default=11)
    p.add_argument("--rounds", type=int, default=3)
    p.add_argument("--out", type=Path, default=BUILD/"kuda-scale.json")
    args = p.parse_args()
    if not (1 <= args.runs <= 100 and 1 <= args.rounds <= 100):
        p.error("runs and rounds must be in 1..100")
    programs = {"KUDA": [BUILD/name for name in ("kuda-bench", "kuda-launch", "tiny")]}
    if args.previous:
        programs["previous"] = [args.previous.resolve()/name for name in ("large", "launch", "tiny")]
    paths = {f"{key}/{exe.name}": exe for key, group in programs.items() for exe in group}
    if args.cublas:
        paths["cuBLAS"] = args.cublas.resolve()
    hashes = {name: digest(path) for name, path in paths.items()}
    env = dict(os.environ, FASTHS_KUDA="cuda", NVIDIA_TF32_OVERRIDE="0")
    data = {"binaries": hashes, "rounds": [], "runs": args.runs}
    for r in range(args.rounds):
        record = {}
        products = {}
        record["order"] = order(programs, r, bool(args.cublas))

        def run(exe, *flags):
            return subprocess.check_output([exe, *flags], env=env, cwd=ROOT, text=True,
                                           timeout=240, input=f"{args.runs}\n").splitlines()

        for key in record["order"]:
            if key == "cuBLAS":
                lines = run(paths[key], str(args.runs), "--large")
                record["cublas_ms_error"] = cublas_rows("\n".join(lines), args.runs, LARGE)
                calls = run(paths[key], str(args.runs), "--launch")
                record["cublas_launch_ns"] = parse(calls, args.runs, launch=True)
                print(r, key, [median(x for x, y, e in rows)
                               for rows in record["cublas_ms_error"].values()], flush=True)
                continue
            large, launch, tiny = programs[key]
            large_lines = run(large, "--large")
            samples = parse(large_lines[1:], args.runs)
            products[key] = [digest(BUILD/f"gemm-{n}.fhk") for n in LARGE]
            small_lines = run(launch)
            samples.update(parse(small_lines[1:], args.runs, True, key == "previous"))
            errors = {n: validate_small(n, key == "previous") for n in SMALL}
            start = time.perf_counter_ns()
            trace = "\n".join(run(tiny))
            wall = time.perf_counter_ns()-start
            if "model reload OK" not in trace:
                raise ValueError("TinyGPT reload failed")
            train = float(trace.split("train_ms=")[1].split()[0])
            if not train > 0 or not np.isfinite(train):
                raise ValueError("invalid training time")
            record[key] = dict(device=large_lines[0], samples_ns=samples, train_ms=train,
                               wall_ns=wall, weights=digest(BUILD/"tiny.fhk"), small_fp64=errors)
            print(r, key, [median(x for x, y in samples[f"{n}-gemm"]) for n in LARGE], train, flush=True)
        if args.previous and (products["KUDA"] != products["previous"] or
                              record["KUDA"]["weights"] != record["previous"]["weights"]):
            raise ValueError("different products or trained weights")
        record["products_sha256"] = products["KUDA"]
        if r and products["KUDA"] != data["rounds"][0]["products_sha256"]:
            raise ValueError("matrix output changed across processes")
        record["large_fp64"] = {n: validate_large(n, args.cublas) for n in LARGE}
        data["rounds"].append(record)
        args.out.write_text(json.dumps(data, allow_nan=False, separators=(",", ":"))+"\n")
    if hashes != {name: digest(path) for name, path in paths.items()}:
        raise ValueError("a program changed during timing")


if __name__ == "__main__":
    main()
