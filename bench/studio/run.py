"""Linux single-core timings. Reject missing, invalid or incorrect executions."""
import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import random
from statistics import median
import subprocess

import numpy as np

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BIN = ROOT / "build/studio"
BINS = {"FastHs": BIN/"fhs", "Rust": BIN/"cargo/release/rust-studio",
        "Clang": BIN/"clang++", "GCC": BIN/"g++"}
TASKS = ("AD-cyclic", "AD-linear", "RGBA", "over", "PCM16", "XYZ")
CASES = [(0, 4000000), (1, 4000000), (2, 65536), (2, 1920*1080),
         (3, 65536), (3, 1920*1080), (4, 96000), (4, 1920000), (5, 16384), (5, 262144)]
HEAD = ("round", "task", "size", "name", "warm_ns", "warm_sum", "ns", "sum")


def methods(task):
    if task < 2:
        for lang in BINS:
            labels = ("ordered", "eight", "reciprocal", "direct", "direct-eight") if lang == "FastHs" else (
                "ordered", "eight", "reciprocal", "four", "pair")
            for i, label in enumerate(labels):
                yield f"{lang}-{label}", lang, i
    else:
        yield "FastHs-packed", "FastHs", 0
        yield "Rust-auto", "Rust", 0
        for lang in ("Clang", "GCC"):
            yield f"{lang}-auto", lang, 0
            yield f"{lang}-avx2", lang, 1
            if task in (2, 3):
                yield f"{lang}-wide", lang, 3
            if task == 5:
                yield f"{lang}-eigen", lang, 2


def reference(task, n):
    if task < 2:
        # Symbolic derivative, independent of either dual implementation.
        total = 0.
        for start in range(0, n, 65536):
            i = np.arange(start, min(n, start+65536), dtype=np.int64)
            x = .25 + ((i % 1024)/2048 if task == 0 else i/8388608)
            total += np.sum((1-x*x)/(1+x*x)**2)
        return total
    if task == 5:
        i = np.arange(n, dtype=np.int64)
        x, y, z = (7*i)&255, (3*i)&511, (11*i)&127
        data = np.array([.75*x+.25*y+.5*z+2, -.5*x+y+.125*z+4, .25*x+.125*y+1.25*z-1],
                        dtype="<f8").view(np.uint8).ravel()
    else:
        i = np.arange(n*(2 if task == 4 else 4), dtype=np.int32)
        base = (i*37+i//16).astype(np.uint8)
        a, b = base+np.uint8(29), base+np.uint8(171)
        if task == 4:
            pcm = a.view("<i2").astype(np.int32) + b.view("<i2")
            data = np.clip(pcm, -32768, 32767).astype("<i2").view(np.uint8)
        else:
            def premultiply(src):
                pix = src.reshape(-1, 4).astype(np.uint32)
                pix[:, :3] = (pix[:, :3]*pix[:, 3:]+127)//255
                return pix
            out = premultiply(a)
            if task == 3:
                out += (premultiply(b)*(255-out[:, 3:])+127)//255
            data = out.astype(np.uint8).ravel()
    return int(np.sum(data.astype(np.uint32)*(1+np.arange(len(data), dtype=np.uint32)%256),
                      dtype=np.uint64))


def measure(task, n, lang, method, want):
    proc = subprocess.run([BINS[lang]], cwd=ROOT, input=f"{task}\n{n}\n{method}\n",
                          timeout=30, capture_output=True, text=True, check=True)
    fields = proc.stdout.split()
    if len(fields) != 4:
        raise ValueError((lang, task, fields))
    for ns, val in (fields[:2], fields[2:]):
        ok = (math.isclose(float(val), want, abs_tol=1.e-12, rel_tol=2.e-11)
              if task < 2 else int(val) == want)
        if not ok or int(ns) <= 0:
            raise ValueError((lang, method, task, n, ns, val, want))
    return fields


def summarize(rows, rounds, cases=CASES):
    result = []
    for task, n in cases:
        stats = {}
        times = {}
        for name, _, _ in methods(task):
            vals = [row for row in rows if row[1:4] == [TASKS[task], n, name]]
            if sorted(row[0] for row in vals) != list(range(rounds)):
                raise ValueError(("missing or duplicate measurement", task, n, name))
            times[name] = [int(row[6]) for row in sorted(vals)]
            stats[name] = median(times[name])
        best = lambda local: min((v, k) for k, v in stats.items() if k.startswith("FastHs-") == local)
        fhs, fm = best(True)
        peer, pm = best(False)
        result.append(dict(task=TASKS[task], size=n, fasths=fm, fasths_ns=fhs,
                           peer=pm, peer_ns=peer, speedup=peer/fhs, median_ns=stats,
                           mad_ns={k: median(abs(t-stats[k]) for t in v) for k,v in times.items()},
                           wins=sum(x < y for x,y in zip(times[fm], times[pm]))))
    return result


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run():
    parser = argparse.ArgumentParser()
    parser.add_argument("--rounds", type=int, default=15)
    parser.add_argument("--core", type=int, default=2)
    parser.add_argument("--out", type=Path, default=HERE/"results")
    args = parser.parse_args()
    if args.rounds < 1:
        parser.error("nonpositive round count")
    os.sched_setaffinity(0, {args.core})
    # Check non-vector tails outside timing runs for every variant.
    for task in range(6):
        for n in (1, 7, 8, 17, 259):
            want = reference(task, n)
            for _, lang, method in methods(task):
                measure(task, n, lang, method, want)
    refs = {case: reference(*case) for case in CASES}
    jobs = [(task, n, *op) for task, n in CASES for op in methods(task)]
    rng = random.Random(3841)
    rows = []
    for i in range(args.rounds):
        rng.shuffle(jobs)
        for task, n, name, lang, method in jobs:
            fields = measure(task, n, lang, method, refs[task, n])
            rows.append([i, TASKS[task], n, name, *fields])
    result = summarize(rows, args.rounds)
    args.out.mkdir(parents=True, exist_ok=True)
    with (args.out/"raw.csv").open("w") as dst:
        writer = csv.writer(dst, lineterminator="\n")
        writer.writerow(HEAD)
        writer.writerows(rows)
    files = [HERE/f for f in ("run.py", "build.sh", "Studio.hs", "peer.cpp", "rust/src/main.rs",
                              "rust/Cargo.toml", "rust/Cargo.lock")]
    files += [ROOT/f for f in ("rt/media.inc", "lib/Numeric/AutoDiff.hs", "lib/Data/Media.hs",
                               "lib/Graphics/ThreeD.hs", "bootstrap/fhs.ll.gz")]
    sources = {str(p.relative_to(ROOT)): digest(p) for p in files}
    binaries = {str(p.relative_to(ROOT)): digest(p) for p in [*BINS.values(), ROOT/"bin/fhs"]}
    tools = {c: subprocess.check_output([c, "--version"], text=True).splitlines()[0]
             for c in ("clang++", "g++", "rustc")}
    cpu = next(x.split(":",1)[1].strip() for x in Path("/proc/cpuinfo").read_text().splitlines()
               if x.startswith("model name"))
    report = dict(rounds=args.rounds, core=args.core, cpu=cpu, kernel=os.uname().release,
                  versions=tools, sources=sources, binaries=binaries, raw_sha256=digest(args.out/"raw.csv"),
                  cases=result)
    (args.out/"report.json").write_text(json.dumps(report, indent=2)+"\n")
    for case in result:
        print("{task:10} {size:8} {fasths_ns:8} {peer_ns:8} {speedup:.3f}x {peer}".format(**case))


if __name__ == "__main__":
    run()
