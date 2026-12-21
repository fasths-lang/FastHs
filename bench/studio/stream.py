"""Supplementary same-buffer test. Retain cold, early and steady samples."""
import argparse
import csv
import json
import os
from pathlib import Path
import random
import shutil
from statistics import median
import subprocess

import run

D = run.BIN/"stream"
MEDIA = run.CASES[2:]
COUNT = 13
SKIP = 4
HEAD = ["round", "task", "size", "name", "checksum"]+[f"ns{i+1}" for i in range(COUNT)]
PROGRAMS = {"FastHs": D/"fhs", "Clang": D/"clang++", "GCC": D/"g++",
            "Rust": D/"cargo/release/rust-studio"}
SOURCES = [run.HERE/name for name in ("run.py", "stream.py", "Studio.hs", "peer.cpp",
                                      "rust/Cargo.toml", "rust/Cargo.lock", "rust/src/main.rs")]
SOURCES += [run.ROOT/p for p in ("lib/Data/Media.hs", "lib/Graphics/ThreeD.hs", "rt/media.inc",
                                 "bootstrap/fhs.ll.gz")]


def require(condition, message):
    if not condition:
        raise ValueError(message)


def hashes(paths):
    return {str(p.relative_to(run.ROOT)): run.digest(p) for p in paths}


def expanded(source, pattern, replacement, occurrences):
    # Bind the generated drivers to the original benchmark, without
    # touching its published code, compiler flags, checksums or inputs.
    text = (run.HERE/source).read_text()
    require(text.count(pattern) == occurrences, f"loop changed in {source}")
    target = D/source
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(text.replace(pattern, replacement))


def build():
    D.mkdir(parents=True, exist_ok=True)
    expanded("Studio.hs", "      onceMedia task a b\n"*2,
             f"      mapM_ (\\_ -> onceMedia task a b) [1..{COUNT}]\n", 1)
    expanded("peer.cpp", "for(int t=0;t<2;++t)", f"for(int t=0;t<{COUNT};++t)", 3)
    expanded("rust/src/main.rs", "for _ in 0..2 {", f"for _ in 0..{COUNT} {{", 3)
    for f in ("Cargo.toml", "Cargo.lock"):
        shutil.copyfile(run.HERE/"rust"/f, D/"rust"/f)
    with (D/"fhs.json").open("w") as output:
        subprocess.run([run.ROOT/"bin/fhs", "-O2", "-march=native", "--recursion-limit=1024",
                        "--json", D/"Studio.hs", "-o", PROGRAMS["FastHs"]],
                       cwd=run.ROOT, stdout=output, check=True)
    manifest = json.loads((D/"fhs.json").read_text())
    require(manifest["status"] == "proven" and
            manifest["binary_sha256"] == run.digest(PROGRAMS["FastHs"]), "unverified driver")
    prefix = run.ROOT/"build/numerics/prefix/usr/include"
    for compiler in ("clang++", "g++"):
        subprocess.run([compiler, "-std=c++17", "-O3", "-march=native", "-ffp-contract=off",
                        "-DNDEBUG", "-I"+str(prefix), "-I"+str(prefix/"eigen3"), D/"peer.cpp",
                        "-o", D/compiler], cwd=run.ROOT, check=True)
    subprocess.run(["cargo", "build", "--release", "--locked", "--offline", "--manifest-path",
                    D/"rust/Cargo.toml", "--target-dir", D/"cargo"], cwd=run.ROOT,
                   env={**os.environ, "RUSTFLAGS": "-C target-cpu=native"}, check=True)


def decode(text, want):
    fields = text.split()
    require(len(fields) == COUNT*2, "incomplete sample sequence")
    times = list(map(int, fields[::2]))
    require(min(times) > 0, "nonpositive sample")
    require(all(int(x) == want for x in fields[1::2]), "wrong frame output")
    return times


def summarize(rows, rounds, cases=MEDIA):
    require(rounds > 0 and len(rows) == rounds*sum(1 for t, n in cases for _ in run.methods(t)),
            "missing or extra sequence")
    groups = {"first": [], "steady": [], "total": []}
    refs = {(run.TASKS[t], n): run.reference(t, n) for t, n in cases}
    for r, task, n, name, value, *samples in rows:
        ns = list(map(int, samples))
        require(len(ns) == COUNT and min(ns) > 0, "invalid samples")
        require(int(value) == refs[task, int(n)], "invalid checksum")
        for key, measurement in (("first", ns[0]), ("steady", median(ns[SKIP:])), ("total", sum(ns))):
            groups[key].append([int(r), task, int(n), name, 0, 0, measurement, value])
    return {key: run.summarize(data, rounds, cases) for key, data in groups.items()}


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--core", type=int, default=2)
    p.add_argument("--rounds", type=int, default=15)
    p.add_argument("--out", type=Path, default=run.HERE/"results")
    p.add_argument("--replay", action="store_true")
    p.add_argument("--binaries", action="store_true")
    args = p.parse_args()
    raw, report = args.out/"stream.csv", args.out/"stream.json"
    bins = list(PROGRAMS.values())+[run.ROOT/"bin/fhs"]
    if args.replay:
        data = json.loads(report.read_text())
        require(data["sources"] == hashes(SOURCES) and data["raw_sha256"] == run.digest(raw),
                "changed source or measurements")
        require(data["count"] == COUNT and data["skip"] == SKIP, "protocol mismatch")
        if args.binaries:
            require(data["binaries"] == hashes(bins), "changed executable")
        with raw.open(newline="") as f:
            it = csv.reader(f)
            require(next(it) == HEAD, "wrong header")
            require(summarize(list(it), data["rounds"]) == data["cases"], "summary mismatch")
        print("stream.csv  all three summaries verified")
        return
    if args.rounds < 1:
        p.error("invalid rounds")
    before = hashes(SOURCES)
    build()
    os.sched_setaffinity(0, {args.core})
    refs = {case: run.reference(*case) for case in MEDIA}
    jobs = [(task, n, *method) for task, n in MEDIA for method in run.methods(task)]
    rng = random.Random(4417)
    rows = []
    for r in range(args.rounds):
        rng.shuffle(jobs)
        for task, n, name, lang, method in jobs:
            result = subprocess.check_output([PROGRAMS[lang]], cwd=run.ROOT, timeout=45,
                                             text=True, input=f"{task}\n{n}\n{method}\n")
            value = refs[task, n]
            rows.append([r, run.TASKS[task], n, name, value, *decode(result, value)])
    cases = summarize(rows, args.rounds)
    require(before == hashes(SOURCES), "changed sources")
    args.out.mkdir(parents=True, exist_ok=True)
    with raw.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(HEAD)
        writer.writerows(rows)
    meta = dict(cases=cases, count=COUNT, skip=SKIP, core=args.core, rounds=args.rounds,
                raw_sha256=run.digest(raw), binaries=hashes(bins), sources=before)
    report.write_text(json.dumps(meta, indent=2)+"\n")
    for key, cases in cases.items():
        print(key, [round(c["speedup"], 3) for c in cases])


if __name__ == "__main__":
    main()
