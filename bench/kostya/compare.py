#!/usr/bin/env python3
"""Paired before/after runs for the six pinned workloads. Use identical measurement code."""
import argparse
import json
import os
from pathlib import Path
import random
import socket
from statistics import median
import subprocess

from baseline import OLD, REBUILT, archived, check_release_ir
from run import BUILD, EXE, INPUT, PIN, ROOT, UPSTREAM, execute, input_link, require, sha, validate, version

# Keep changed algorithms and the effect of changing only the library separate.
PAIRS = {
    "bench.b": ("bf", "bf-runs"),
    "mandel.b": ("bf", "bf-runs"),
    "base64": ("base64", "base64-bytes"),
    "json": ("json", "json-fold"),
    "matmul": ("matmul", "matmul-blocked"),
    "primes": ("primes", "primes-dense"),
}


def variants(case, baseline=OLD):
    old, new = PAIRS[case]
    items = {"before": baseline / (old+"-hs"), "after": EXE / (new+"-hs")}
    if case in ("base64", "json"):
        items["same_source"] = EXE / (old+"-hs")
    if case == "json":
        items["dom"] = EXE / "json-dom-hs"
    return items


def check_binary(path, pinned):
    proof = json.loads(path.with_suffix(".json").read_text())
    digest = sha(path)
    require(proof["binary_written"] and proof["status"] == proof["native_stack"]["status"] == "proven"
            and proof["binary_sha256"] == proof["native_stack"]["candidate_sha256"] == digest,
            f"missing or mismatched native certificate for {path.name}")
    require(sha(ROOT / proof["source"]) == proof["source_sha256"], "stale build " + path.name)
    if path.parent == OLD:
        require(digest == pinned[path.name], "release ELF differs from previous measurement")
    elif path.parent == REBUILT:
        check_release_ir(path)
    return dict(sha256=digest, source=proof["source"], source_sha256=proof["source_sha256"],
                runtime_sha256=proof["native_stack"]["runtime_sources_sha256"],
                flags=proof["native_stack"]["options"]["app"])


def summarize(data):
    meta, samples = data["metadata"], data["samples"]
    require(meta["rounds"] == 5 and meta["input"] == INPUT and meta["upstream"] == PIN, "wrong run")
    groups = {(case, variant): {} for case in PAIRS for variant in variants(case)}
    for row in samples:
        key = row["case"], row["variant"]
        require(key in groups and row["turn"] not in groups[key], "unknown or duplicate run")
        validate(row["case"], row["output"])
        require(0 < row["ns"] <= row["wall_ns"] and 0 < row["base_bytes"] <= row["peak_bytes"], "metrics")
        groups[key][row["turn"]] = row
    results = {}
    for (case, variant), rows in groups.items():
        require(set(rows) == set(range(6)), f"missing sample {case} {variant}")
        ref = groups[case, "before"][0]["output"]
        if case != "base64":
            require(all(r["output"] == ref for r in rows.values()), f"result changed {case} {variant}")
        else:
            for r in rows.values():
                require(all(float(line.split(",")[-1]) > 0 for line in r["output"].splitlines()),
                        "empty Base64 timing section")
        timed = [rows[t] for t in range(1, 6)]
        values = [r["ns"] for r in timed]
        t = median(values)
        stats = dict(median_ns=t, mad_ns=median(abs(v-t) for v in values),
                     min_ns=min(values), max_ns=max(values),
                     wall_ns=median(r["wall_ns"] for r in timed),
                     peak_bytes=median(r["peak_bytes"] for r in timed))
        report = results.setdefault(case, {})
        report[variant] = stats
        stats["speedup"] = report["before"]["median_ns"]/t
        stats["wall_speedup"] = report["before"]["wall_ns"]/stats["wall_ns"]
    return results


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--rebuilt", action="store_true",
                        help="use IR-checked out-of-tree release binaries instead of exact archived ELFs")
    parser.add_argument("--out", type=Path, default=BUILD / "paired.json")
    args = parser.parse_args()
    baseline = REBUILT if args.rebuilt else OLD
    old = archived()
    require("microsoft" in os.uname().release.lower() and {0, 2} <= os.sched_getaffinity(0), "use WSL")
    require(version("git", "-C", UPSTREAM, "rev-parse", "HEAD") == PIN, "upstream revision")
    subprocess.run(["git", "-C", UPSTREAM, "diff", "--exit-code", "HEAD"], check=True)
    binaries = {str(p.relative_to(BUILD)): check_binary(p, old["binary_sha256"])
                for case in PAIRS for p in variants(case, baseline).values()}
    data = dict(metadata=dict(rounds=5, cpu=2, kernel=os.uname().release, upstream=PIN, input=INPUT,
                              release=old["fasths_commit"], binaries=binaries,
                              tools={tool: version(tool, "--version") for tool in ("clang", "opt", "objdump")},
                              inputs={f: sha(UPSTREAM / "brainfuck" / f) for f in ("bench.b", "mandel.b")}),
                samples=[])
    require(not args.out.exists(), "choose a fresh --out file")
    rng = random.Random(419)
    os.sched_setaffinity(0, {0})
    with input_link(BUILD / "input.json"), socket.socket() as server:
        server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        server.bind(("127.0.0.1", 9001))
        server.listen(8)
        for turn in range(6):
            for case in PAIRS:
                order = list(variants(case, baseline).items())
                rng.shuffle(order)
                for variant, path in order:
                    sample = execute(server, 2, case, path.name, path)
                    sample.update(turn=turn, case=case, variant=variant)
                    data["samples"].append(sample)
                    print(turn, case, variant, sample["ns"]/1e9, sample["output"].splitlines()[0], flush=True)
    data["results"] = summarize(data)
    with args.out.open("x") as sink:
        json.dump(data, sink, indent=2)
        sink.write("\n")


if __name__ == "__main__":
    main()
