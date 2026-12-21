#!/usr/bin/env python3
"""Check the FastHs goal from raw measurements. Exit 0 met, 1 open, 2 invalid."""
import argparse
import contextlib
from hashlib import sha256
import io
import json
from math import isclose
from pathlib import Path
import re
from statistics import geometric_mean, median
import sys

from run import CASES, ENC, NAMES, commands
from summarize import check, report

HERE = Path(__file__).resolve().parent
TARGET = .90
SOURCES = {"fhs": "Kernels.hs", "variants": "Variants.hs", "fzlib": "Zlib.hs",
           "fzlib1": "Zlib.hs", "rust": "src/main.rs", "rust-release": "src/main.rs"}


def validate_inputs(data, baseline):
    rounds = data["rounds"]
    check(sorted(r["seed"] for r in rounds) == [20261219, 20261220, 20261221], "seed set")
    check([(t["crate"], t["step"]) for t in data["rattle"]] ==
          [(t["crate"], t["step"]) for t in baseline["rattle"]] and
          all(type(t["ns"]) is int and t["ns"] > 0 for t in data["rattle"]), "Rattle build schedule")
    for key in ("compiler", "compiler_ir"):
        check(re.fullmatch(r"[0-9a-f]{64}", data["local"][key]), "missing "+key)
    for key in ("clang", "rustc"):
        check(data["local"][key].strip(), "missing "+key)
    outputs = data["local"]["outputs"]
    check(outputs.keys() == SOURCES.keys(), "missing local build")
    timings = data["local"]["timings_ns"]
    check(timings.keys() == outputs.keys(), "missing build times")
    for exe, filename in SOURCES.items():
        count = 6 if exe in ("fhs", "rust", "rust-release") else 1
        check(len(timings[exe]) == count and all(type(n) is int and n > 0 for n in timings[exe]),
              "build times "+exe)
        check(re.fullmatch(r"[0-9a-f]{64}", outputs[exe]["binary_sha256"]), "binary hash "+exe)
        source = sha256((HERE/filename).read_bytes()).hexdigest()
        check(outputs[exe]["source_sha256"] == source ==
              baseline["local"]["outputs"][exe]["source_sha256"], "source mismatch "+exe)
        if exe.startswith("rust"):
            flags = ["--edition=2024", "-C", "target-cpu=x86-64-v3", "-C", "opt-level=3", "-C", "panic=abort"]
            if exe == "rust":
                flags.extend(["-C", "overflow-checks=yes"])
            check(outputs[exe]["flags"] == flags, "build flags "+exe)
            continue
        check(outputs[exe]["status"] == "proven", "missing FastHs verdict "+exe)
        opt = "-O1" if exe == "fzlib1" else "-O2"
        check(outputs[exe]["flags"] == [opt, "-march=x86-64-v3", "--recursion-limit=4096"],
              "build flags "+exe)
    runner = sha256((HERE/"run.py").read_bytes()).hexdigest()
    base = baseline["rounds"][0]
    for r in rounds:
        check(r["runner_sha256"] == runner, "runner changed")
        check(r["runs"] == 15 and r["warmup"] == 3, "sample schedule")
        for key in ("pin", "cpu", "system", "python", "zlib_runtime"):
            check(r[key] == base[key], "different baseline environment "+key)
        for name in ("kernels.proved", "compress.proved", "decompress.proved"):
            check(r["sha256"][name] == base["sha256"][name], "different Rattle binary "+name)
        check(len(r["zlib"]) == len(base["zlib"]) == 10, "incomplete zlib inputs")
        for a, b in zip(r["zlib"], base["zlib"]):
            check(not a["failures"], "decoder did not finish")
            for k in ("kind", "bytes", "sha256", "reference_bytes"):
                check(a[k] == b[k], "changed compression input "+k)
            check(a["streams"]["Rattle"] == b["streams"]["Rattle"], "different Rattle stream")
            check(a["streams"].keys() == ENC.keys() and all(
                type(v["bytes"]) is int and v["bytes"] > 0 and re.fullmatch("[a-f0-9]{64}", v["sha256"])
                for v in a["streams"].values()), "invalid compressed stream record")
        for j, (name, _, n) in enumerate(CASES):
            rss = r["large_rss_kib"][name]
            check(rss.keys() == commands(j, n).keys() and
                  all(type(v) is int and v >= 0 for v in rss.values()), "RSS "+name)


def scores(rounds, offset):
    ratios, times = {}, {}
    for i, (name, *_) in enumerate(CASES):
        samples = [r["compute"][2*i+offset]["samples"] for r in rounds]
        t = {key: median(v for s in samples for v in s[key]["ns"]) for key in NAMES}
        ratios[name] = t["FastHs"]/t["Rattle"]
        times[name] = t
    ratio = geometric_mean(ratios.values())
    # Sensitivity diagnostics never change the eleven equal weights used for acceptance.
    omitted = {name: geometric_mean(t for case, t in ratios.items() if name != case)
               for name in ratios}
    return {"ratio": ratio, "time_saved_pct": 100*(1-ratio), "speedup": 1/ratio,
            "wins": sum(v < 1 for v in ratios.values()),
            "ratio_without_case": omitted,
            "by_case": ratios, "median_ns": times}


def evaluate(data, baseline):
    validate_inputs(data, baseline)
    # Recompute all scalar oracles and check raw counts, medians, quartiles,
    # binary hashes, implementations, malformed streams and build verdicts.
    with contextlib.redirect_stdout(io.StringIO()):
        report(data)
    for r in data["rounds"]:
        for offset, size in enumerate(("small", "large")):
            for peer in NAMES.keys() - {"FastHs"}:
                raw = geometric_mean(row["samples"]["FastHs"]["median_ns"] /
                                     row["samples"][peer]["median_ns"] for row in r["compute"][offset::2])
                check(isclose(r[size][peer], raw, rel_tol=1e-12), "round summary mismatch "+peer)
    small, large = (scores(data["rounds"], i) for i in (0, 1))
    return dict(status="met" if large["ratio"] <= TARGET else "open",
                target=TARGET, small=small, large=large, samples_per_case=45)


def sample_groups(data):
    """One fingerprint per timed implementation, insensitive to sample order."""
    for r in data["rounds"]:
        groups = [r["minimal_process"]] + [row["samples"] for row in r["compute"]]
        groups.extend(row[k] for row in r["zlib"] for k in ("compress", "decompress"))
        for group in groups:
            for record in group.values():
                yield tuple(sorted(record["ns"]))


def check_pair(first, second, history):
    for key in ("compiler", "compiler_ir", "outputs", "clang", "rustc"):
        check(first["local"][key] == second["local"][key], "different builds "+key)
    a, b = first["rounds"][0], second["rounds"][0]
    check(a["sha256"] == b["sha256"], "different measurement binaries")
    check([row["streams"] for row in a["zlib"]] == [row["streams"] for row in b["zlib"]],
          "changed compressed output across measurements")
    # This detects copied batches, including single cases from earlier archives.
    # It cannot attest to the origin of arbitrary new timing values.
    seen = {sample for data in history for sample in sample_groups(data)}
    for data in (first, second):
        for sample in sample_groups(data):
            check(sample not in seen, "reused timing samples")
            seen.add(sample)


def competition_met(result):
    large = result["large"]
    return (large["ratio"] <= TARGET and large["ratio_without_case"]["dot"] <= .95
            and large["wins"] >= 7 and result["small"]["ratio"] <= 1)


def evaluate_pair(first, second, baseline):
    results = [evaluate(data, baseline) for data in (first, second)]
    history = [baseline] + [json.loads((HERE/name).read_bytes())
                            for name in ("goal-results.json", "verified-results.json")]
    check_pair(first, second, history)
    for result in results:
        result["competition_met"] = competition_met(result)
    return dict(status="met" if all(r["competition_met"] for r in results) else "open",
                compiler_ir=first["local"]["compiler_ir"], measurements=results)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", nargs="?", type=Path, default=HERE/"verified-results.json")
    parser.add_argument("--pair", type=Path, metavar="SECOND",
                        help="check both fresh archives against all four competition thresholds")
    args = parser.parse_args()
    try:
        data = json.loads(args.archive.read_bytes())
        baseline = json.loads((HERE/"results.json").read_bytes())
        result = (evaluate_pair(data, json.loads(args.pair.read_bytes()), baseline)
                  if args.pair else evaluate(data, baseline))
        print(json.dumps(result, allow_nan=False))
        return int(result["status"] != "met")
    except (OSError, LookupError, TypeError, ValueError, ArithmeticError) as exc:
        print(json.dumps(dict(status="invalid", reason=str(exc))))
        return 2


if __name__ == "__main__":
    sys.exit(main())
