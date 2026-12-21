#!/usr/bin/env python3
"""Validate a complete run and write one CSV row per workload/implementation."""
import argparse
import csv
import json
from pathlib import Path
from statistics import median
import sys

from run import CASES, GCC_CASES, SIMD_CASES, INPUT, PIN, require, validate

RESULTS = Path(__file__).resolve().parent / "results"
NAMES = {
    "bf-gcc": "C · GCC", "matmul-gcc": "C · GCC", "base64-aklomp-gcc": "C · GCC aklomp",
    "json-yyjson-gcc": "C · GCC yyjson", "json-yajl-gcc": "C · GCC YAJL",
    "bf-c": "C · Clang", "bf-cpp": "C++ · GCC", "bf-rs": "Rust", "bf-hs": "FastHs",
    "base64-c": "C · Clang nolib", "base64-gcc": "C · GCC nolib",
    "base64-aklomp": "C · Clang aklomp", "base64-cpp": "C++ · OpenSSL",
    "base64-rs": "Rust · base64", "base64-hs": "FastHs · Data.Base64",
    "json-yajl": "C · Clang YAJL", "json-yyjson": "C · Clang yyjson", "json-dom": "C++ · simdjson DOM",
    "json-ondemand": "C++ · simdjson On-Demand", "json-value-rs": "Rust · Serde Value",
    "json-struct-rs": "Rust · Serde Typed", "json-pull-rs": "Rust · Serde Custom",
    "json-hs": "FastHs · Aeson per record", "matmul-c": "C · Clang",
    "matmul-cpp": "C++ · Eigen", "matmul-rs": "Rust", "ndarray-rs": "Rust · ndarray",
    "matmul-hs": "FastHs · Data.Vector", "primes-cpp": "C++ · GCC", "primes-rs": "Rust",
    "primes-hs": "FastHs · Data.Trie",
    "primes-dense-hs": "FastHs · dense trie", "bf-runs-hs": "FastHs · instruction runs",
    "matmul-native-hs": "FastHs · Data.Matrix.multiplyNative",
    "base64-bytes-hs": "FastHs · Data.Base64 bytes", "json-columns-hs": "FastHs · sumObjectColumns",
}


def read_samples(lines, cases):
    it = iter(lines)
    meta = json.loads(next(it))
    rounds = meta["rounds"]
    require(meta["upstream"] == PIN and meta["input_sha256"] == INPUT and rounds > 0, "run metadata")
    groups = {(case, name): {} for case, names in cases.items() for name in names}
    require(set(meta["binary_sha256"]) == {name for _, name in groups}, "incomplete binary manifest")
    for line in it:
        sample = json.loads(line)
        key, turn = (sample["case"], sample["name"]), sample["turn"]
        require(key in groups and turn not in groups[key], f"unknown or duplicate sample {key} {turn}")
        validate(key[0], sample["output"])
        require(0 < sample["ns"] <= sample["wall_ns"] and 0 < sample["base_bytes"] <= sample["peak_bytes"]
                and sample["rss_samples"] > 0, f"bad measurement {key} {turn}")
        groups[key][turn] = sample
    return meta, groups


def summarize(lines, gcc_lines=None, *, simd=False):
    require(not (simd and gcc_lines), "SIMD runs already include GCC")
    meta, groups = read_samples(lines, SIMD_CASES if simd else CASES)
    rounds = meta["rounds"]
    if gcc_lines is not None:
        gcc_meta, supplement = read_samples(gcc_lines, GCC_CASES)
        for key in ("rounds", "processor", "kernel", "cpu", "tools", "fasths_commit"):
            require(gcc_meta[key] == meta[key], f"inconsistent {key}")
        groups.update(supplement)
    rows = []
    for (case, name), by_round in groups.items():
        require(by_round.keys() == set(range(rounds + 1)), f"incomplete run {case} {name}")
        samples = [by_round[i] for i in range(1, rounds + 1)]
        times = [r["ns"] / 1e9 for r in samples]
        t = median(times)
        # A correct length is insufficient when Clang eliminates the encoder.
        suspect = case == "base64" and any(float(r["output"].splitlines()[0].split(",")[-1]) == 0
                                            for r in samples)
        rows.append(dict(case=case, name=name, variant=NAMES[name], rounds=rounds,
                         status="excluded_zero_encode" if suspect else "ok",
                         median_s=t, mad_s=round(median(abs(x-t) for x in times), 9),
                         min_s=min(times), max_s=max(times),
                         wall_s=median(r["wall_ns"] for r in samples)/1e9,
                         rss_start_mib=round(median(r["base_bytes"] for r in samples)/2**20, 4),
                         rss_peak_mib=round(median(r["peak_bytes"] for r in samples)/2**20, 4)))
    for row in rows:
        fhs = next(r for r in rows if r["case"] == row["case"] and r["name"].endswith("-hs"))
        row["fasths_time_over_variant"] = (round(fhs["median_s"]/row["median_s"], 5)
                                           if row["status"] == fhs["status"] == "ok" else "")
    rows.sort(key=lambda r: (list(CASES).index(r["case"]), r["median_s"]))
    return meta, rows


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("samples", type=Path, nargs="?")
    parser.add_argument("--simd", action="store_true", help="combined optimized run")
    parser.add_argument("--gcc", type=Path, help="optional supplemental results")
    args = parser.parse_args()
    if args.simd and args.samples is None:
        args.samples = RESULTS / "simd.jsonl"
    if args.samples is None:
        args.samples = RESULTS / "samples.jsonl"
        args.gcc = args.gcc or RESULTS / "gcc.jsonl"
    with args.samples.open() as source:
        _, rows = summarize(source, args.gcc.read_text().splitlines() if args.gcc else None, simd=args.simd)
    writer = csv.DictWriter(sys.stdout, fieldnames=rows[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)


if __name__ == "__main__":
    main()
