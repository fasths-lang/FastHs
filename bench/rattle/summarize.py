#!/usr/bin/env python3
"""Validate and summarize all raw rounds without running any compiler or binary."""
import argparse
import json
from pathlib import Path
from statistics import median, geometric_mean, quantiles

from run import CASES, EDGE, NAMES, ENC, DEC, commands, reference


def check(condition, message):
    if not condition:
        raise ValueError(message)


def combined(groups, runs):
    names = groups[0].keys()
    check(all(g.keys() == names for g in groups), "inconsistent implementations")
    result = {}
    for name in names:
        values = []
        for group in groups:
            s = group[name]
            check(len(s["ns"]) == runs and all(type(n) is int and n > 0 for n in s["ns"]),
                  "missing or invalid sample")
            check(median(s["ns"]) == s["median_ns"], "median mismatch")
            check(quantiles(s["ns"], method="inclusive") == s["quartiles_ns"], "IQR mismatch")
            values.extend(s["ns"])
        result[name] = median(values) / 1e6
    return result


def report(data):
    rounds = data["rounds"]
    check(len(rounds) == len({r["seed"] for r in rounds}) == 3, "expected three seeds")
    meta = rounds[0]
    for r in rounds:
        for key in ("sha256", "system", "cpu", "pin", "runs", "warmup", "edge_sizes"):
            check(meta[key] == r[key], "changed "+key)
        check(r["edge_sizes"] == list(EDGE) and
              r["edge_checks"] == sum(len(commands(j, n)) for j in range(len(CASES))
                                      for n in EDGE), "missing edge checks")
        check(r["rejections"] == 3*len(DEC), "missing malformed input checks")
        check(len(r["compute"]) == 2*len(CASES) and len(r["zlib"]) == 10, "incomplete suite")
    for exe, evidence in data["local"]["outputs"].items():
        check(evidence["binary_sha256"] == meta["sha256"][exe], "different binary "+exe)
    runs = meta["runs"]
    minimal = combined([r["minimal_process"] for r in rounds], runs)
    check(minimal.keys() == NAMES.keys(), "missing minimal workload")
    print("Minimum workload (ms)", minimal)
    for offset in [0, 1]:
        rows = []
        print("name n FastHs Rattle Rust RustChecked FastHs/Rattle extra (ms)")
        for j, (name, *sizes) in enumerate(CASES):
            n = sizes[offset]
            expected = reference(j, n)
            tests = [r["compute"][2*j+offset] for r in rounds]
            check(all((t["name"], t["n"], t["answer"]) == (name, n, expected) for t in tests),
                  "oracle mismatch "+name)
            times = combined([t["samples"] for t in tests], runs)
            check(times.keys() == commands(j, n).keys(), "missing implementation "+name)
            rows.append(times)
            print(name, n, *(round(times[k], 3) for k in ("FastHs","Rattle","Rust","RustChecked")),
                  round(times["FastHs"]/times["Rattle"], 3),
                  {k: v for k, v in times.items() if k not in NAMES})
        for key in ("Rattle", "Rust", "RustChecked"):
            ratios = [t["FastHs"]/t[key] for t in rows]
            print(key, "geomean", round(geometric_mean(ratios), 4),
                  "median", round(median(ratios), 4), "wins", sum(x < 1 for x in ratios))
        diagnostic = [t.get("MatrixStrict", t.get("FusedLoop", t["FastHs"])) / t["Rattle"]
                      for t in rows]
        print("Separate diagnostic with MatrixStrict and FusedLoop", round(geometric_mean(diagnostic), 4))
    print("zlib times (ms) and compressed bytes")
    for cases in zip(*(r["zlib"] for r in rounds)):
        case = cases[0]
        for key in ("kind", "bytes", "sha256", "reference_bytes", "streams", "failures"):
            check(all(t[key] == case[key] for t in cases), "inconsistent zlib "+key)
        enc = combined([t["compress"] for t in cases], runs)
        dec = combined([t["decompress"] for t in cases], runs)
        check(enc.keys() == ENC.keys() == case["streams"].keys(), "missing encoder")
        check(dec.keys() == {k for k in DEC if "zlib->"+k not in case["failures"]},
              "missing decoder")
        print(case["kind"], case["bytes"], {k: (round(v, 3), round(dec.get(k, 0), 3) or "DNF",
              case["streams"][k]["bytes"]) for k, v in enc.items()})
    builds = data["rattle"]
    for exe in ("kernels", "compress", "decompress"):
        check(any(t["step"] == "verdict" and t["crate"] == exe for t in builds), "no verdict")
    app = [t for t in builds if t["crate"] == "kernels"]
    check([t["step"] for t in app] == ["theorem", "verdict"]*6, "rebuild count")
    warm = [a["ns"] + b["ns"] for a, b in zip(app[::2], app[1::2])]
    print("Rattle library steps (s)", sum(t["ns"] for t in builds[:builds.index(app[0])])/1e9)
    for name, samples in ({"Rattle": warm} | data["local"]["timings_ns"]).items():
        if len(samples) > 1:
            print(name, "warm build (s)", median(samples[1:])/1e9)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("path", type=Path, help="measure.sh output directory or archived JSON")
    parser.add_argument("--archive", type=Path)
    args = parser.parse_args()
    if args.path.is_dir():
        data = {"rounds": [json.loads(f.read_text()) for f in sorted((args.path/"samples").glob("*.json"))],
                "local": json.loads((args.path/"local-build.json").read_text()),
                "rattle": json.loads((args.path/"rattle-build.json").read_text())}
    else:
        data = json.loads(args.path.read_text())
    report(data)
    if args.archive:
        args.archive.write_text(json.dumps(data, separators=(",", ":"))+"\n")


if __name__ == "__main__":
    main()
