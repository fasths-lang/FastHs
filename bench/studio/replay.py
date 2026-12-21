"""Recompute all reported medians from both CSV files without running the binaries."""
import argparse
import csv
import json
import math
from pathlib import Path

import reverse
import run


def require(ok, message):
    if not ok:
        raise ValueError(message)


def rows(path, header, report, check_binaries):
    require(run.digest(path) == report["raw_sha256"], f"raw digest changed: {path}")
    for key in ("sources", "binaries") if check_binaries else ("sources",):
        for name, digest in report[key].items():
            source = (run.ROOT/name).resolve()
            require(source.is_relative_to(run.ROOT) and run.digest(source) == digest,
                    f"{key} digest changed: {name}")
    require(type(report["rounds"]) is int and report["rounds"] > 0, "invalid rounds")
    with path.open(newline="") as f:
        it = csv.reader(f)
        require(next(it, None) == list(header), f"invalid header: {path}")
        for row in it:
            require(len(row) == len(header), f"invalid row: {row}")
            yield row


def forward(records, rounds, cases=run.CASES):
    refs = {(run.TASKS[task], n): (task, run.reference(task, n)) for task, n in cases}
    expected = sum(1 for t, _ in cases for _ in run.methods(t))*rounds
    data = []
    for r, task, size, name, warm_ns, warm, ns, value in records:
        n = int(size)
        idx, want = refs[task, n]
        require(int(warm_ns) > 0 and int(ns) > 0, "nonpositive timing")
        for observed in warm, value:
            ok = (math.isclose(float(observed), want, abs_tol=1.e-12, rel_tol=2.e-11)
                  if idx < 2 else int(observed) == want)
            require(ok, f"wrong value: {name} {task} {n} {observed}")
        data.append([int(r), task, n, name, warm_ns, warm, ns, value])
    require(len(data) == expected, "incorrect number of rows")
    return run.summarize(data, rounds, cases)


def sweeps(records, rounds):
    data = []
    for r, hv, n, name, warm_ns, ns in records:
        require(int(warm_ns) > 0 and int(ns) > 0, "nonpositive timing")
        data.append([int(r), int(hv), int(n), name, int(warm_ns), int(ns)])
    require(len(data) == 2*len(reverse.SIZES)*len(reverse.TOOLS)*rounds,
            "incorrect number of rows")
    return reverse.summarize(data, rounds)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", type=Path, default=run.HERE/"results")
    parser.add_argument("--binaries", action="store_true")
    args = parser.parse_args()
    rev_header = ["round", "hvp", "size", "name", "warm_ns", "ns"]
    for report, raw, header, compute in (("report.json", "raw.csv", run.HEAD, forward),
                                         ("reverse.json", "reverse.csv", rev_header, sweeps)):
        meta = json.loads((args.out/report).read_text())
        data = rows(args.out/raw, header, meta, args.binaries)
        result = compute(data, meta["rounds"])
        require(result == meta["cases"], f"incorrect summary: {report}")
        print(f"{raw}  {len(result)} cases × {meta['rounds']} rounds OK")


if __name__ == "__main__":
    main()
