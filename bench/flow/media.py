"""Compare the new writer to fresh region output and all Studio peers on one CPU."""
import argparse
import csv
import json
import os
from pathlib import Path
import random
from statistics import median
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent/"studio"))
import stream
from stream import COUNT, SKIP, MEDIA, hashes, require, run

BUFFER = run.ROOT/"build/flow/buffer"
SOURCES = stream.SOURCES + [HERE/"Buffer.hs", HERE/"media.py", run.ROOT/"lib/Data/Media/Buffer.hs"]
PROGRAMS = dict(stream.PROGRAMS, Buffer=BUFFER)
HEADER = stream.HEAD[:5] + ["setup_ns"] + stream.HEAD[5:]


def build():
    stream.build()
    BUFFER.parent.mkdir(parents=True, exist_ok=True)
    manifest = subprocess.check_output([run.ROOT/"bin/fhs", "-O2", "-march=native",
                                        "--recursion-limit=1024", "--json", HERE/"Buffer.hs",
                                        "-o", BUFFER], cwd=run.ROOT, text=True)
    report = json.loads(manifest)
    require(report["status"] == "proven" and report["binary_sha256"] == run.digest(BUFFER),
            "driver verification failed")
    BUFFER.with_suffix(".json").write_text(manifest)


def methods(task):
    yield "reuse", "Buffer", 0
    yield from run.methods(task)


def summarize(rows, rounds, cases=MEDIA):
    require(rounds >= 1, "round count")
    by_key = {}
    for r, t, n, method, value, setup, *ns in rows:
        key = (int(r), t, int(n), method)
        setup, ns = int(setup), list(map(int, ns))
        require(key not in by_key and len(ns) == COUNT and min(ns) > 0, "sample sequence")
        require(setup > 0 if method == "reuse" else setup == 0, "setup measurement")
        by_key[key] = (int(value), setup, ns)
    results = []
    for task, n in cases:
        t = run.TASKS[task]
        want = run.reference(task, n)
        stats = {}
        for name, _, _ in methods(task):
            samples = [by_key.pop((r, t, n, name)) for r in range(rounds)]
            require(all(v == want for v, _, _ in samples), "checksum")
            stats[name] = dict(setup=median(s for _, s, _ in samples),
                               first=median(x[0] for _, _, x in samples),
                               steady=median(median(x[SKIP:]) for _, _, x in samples),
                               total=median(sum(x) for _, _, x in samples),
                               including_setup=median(sum(x)+s for _, s, x in samples))
        best = {metric: min((metrics[metric], key) for key, metrics in stats.items()
                            if key not in ("reuse", "FastHs-packed"))[1]
                for metric in ("first", "steady", "total")}
        results.append(dict(task=t, size=n, ns=stats, best=best))
    require(not by_key, "unexpected samples")
    return results


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--core", type=int, default=2)
    p.add_argument("--rounds", type=int, default=15)
    p.add_argument("--out", type=Path, default=HERE/"results")
    p.add_argument("--replay", action="store_true")
    p.add_argument("--binaries", action="store_true")
    args = p.parse_args()
    raw, report = args.out/"media.csv", args.out/"media.json"
    bins = [*PROGRAMS.values(), run.ROOT/"bin/fhs"]
    before = hashes(SOURCES)
    if args.replay:
        data = json.loads(report.read_text())
        require(data["sources"] == before and data["raw_sha256"] == run.digest(raw), "source or data")
        if args.binaries:
            require(data["binaries"] == hashes(bins), "binary mismatch")
        with raw.open(newline="") as f:
            reader = csv.reader(f)
            require(next(reader) == HEADER, "schema")
            require(summarize(list(reader), data["rounds"]) == data["cases"], "results")
        print("Media replay OK")
        return
    build()
    os.sched_setaffinity(0, {args.core})
    rng = random.Random(99173)
    refs = {case: run.reference(*case) for case in MEDIA}
    jobs = [(task, n, *method) for task, n in MEDIA for method in methods(task)]
    rows = []
    for r in range(args.rounds):
        rng.shuffle(jobs)
        for task, n, name, lang, method in jobs:
            out = subprocess.check_output([PROGRAMS[lang]], cwd=run.ROOT,
                                          input=f"{task}\n{n}\n{method}\n", text=True, timeout=45)
            setup = 0
            if lang == "Buffer":
                setup, out = out.split("\n", 1)
            value = refs[task, n]
            rows.append([r, run.TASKS[task], n, name, value, setup, *stream.decode(out, value)])
    cases = summarize(rows, args.rounds)
    require(before == hashes(SOURCES), "source changed")
    args.out.mkdir(parents=True, exist_ok=True)
    with raw.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(HEADER)
        writer.writerows(rows)
    report.write_text(json.dumps(dict(cases=cases, core=args.core, rounds=args.rounds,
                                      sources=before, binaries=hashes(bins),
                                      raw_sha256=run.digest(raw)), indent=2)+"\n")
    for c in cases:
        stats = c["ns"]
        print(c["task"], c["size"], "steady ns", stats["reuse"]["steady"],
              "peer/reuse", *(round(stats[c["best"][k]][k]/stats["reuse"][k], 3)
                              for k in ("first", "steady", "total")),
              "13 frames old/new incl setup",
              round(stats["FastHs-packed"]["total"]/stats["reuse"]["including_setup"], 3))


if __name__ == "__main__":
    main()
