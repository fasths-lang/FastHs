"""Whole-process samples of public application fixtures and fresh JSON columns."""
import argparse
import json
import math
import os
from pathlib import Path
from statistics import median
import subprocess as sp
import sys
import tempfile
from time import perf_counter_ns

from measure import ROOT, BENCH, check, digest

sys.path.insert(0, str(BENCH/"kostya"))
import prepare
from run import validate

BUILD = ROOT/"build/kostya"
PROGRAMS = ("json-columns", "base64-bytes", "bf-runs")
INPUTS = {"bench.b": "d3b0eace3fae44dd49f877c0e2ae7a67a3bdb1936d002e181084126a80139f95",
          "mandel.b": "f0f048e90855450fb06f2bea21f914f0d24e6b6c15fd050c68176ff794c6229e"}


def datafile(file, count, swapped):
    # Dyadic columns, so every decimal and every partial sum is exact in FP64.
    sums = [0, 0, 0]
    keys = [2, 0, 1] if swapped else [0, 1, 2]
    with file.open("wb") as out:
        out.write(b'{"coordinates":[')
        for i in range(count):
            row = [(i*31 % 257)-128, i*11 % 251, (i*i+1) % 101]
            for j in range(3):
                sums[j] += row[j]
            if i:
                out.write(b",")
            out.write(json.dumps({"xyz"[j]: row[j]/64 for j in keys}, separators=(",", ":")).encode())
        out.write(b"]}")
    return [s/(64*count) for s in sums]


def collect(d, name, command, count):
    times = []
    internal = []
    is_json = name.startswith("json")
    want = None
    if is_json:
        inp = d/"columns.json"
        want = datafile(inp, 524288, name.endswith("zxy"))
        command.append(inp)
    elif name in INPUTS:
        inp = BUILD/name
        check(digest(inp) == INPUTS[name], "unexpected program bytes")
        command.append(inp)
    result = dict(binary=digest(command[0]), ns=times)
    if len(command) == 2:
        result.update(input_sha256=digest(inp), size=inp.stat().st_size)
    for i in range(-1, count):
        start = perf_counter_ns()
        p = sp.run(command, capture_output=True, check=True)
        ns = perf_counter_ns()-start
        check(not p.stderr, p.stderr)
        out = p.stdout.decode().strip()
        if is_json:
            values = [float(x) for x in out.split()]
            check(len(values) == 3 and all(math.isfinite(x) and abs(x-y) <= 1e-12+2e-10*abs(y)
                                           for x, y in zip(values, want)), (want, out))
            result.update(actual=values, expected=want)
        else:
            validate(name, out)
            if name == "base64" and i >= 0:
                internal.append([float(s.split(", ")[-1]) for s in out.splitlines()])
            if name in INPUTS:
                result["checksum"] = out
        if i >= 0:
            times.append(ns)
    if internal:
        result["encode_decode_s"] = internal
    print(name, median(times)/1e6, flush=True)
    return result


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    os.sched_setaffinity(0, {2})
    os.environ.pop("KOSTYA_TIMING", None)
    prepare.build_fasths(programs={t: prepare.PROGRAMS[t] for t in PROGRAMS})
    rows = {}
    with tempfile.TemporaryDirectory(dir=BUILD) as tmp:
        for name, key, n in (("json-xyz", "json-columns", 15), ("json-zxy", "json-columns", 15),
                             ("base64", "base64-bytes", 15), ("bench.b", "bf-runs", 5),
                             ("mandel.b", "bf-runs", 5)):
            exe = BUILD/"bin"/(key+"-hs")
            cert = json.loads(exe.with_suffix(".json").read_bytes())
            check(cert["status"] == "proven" and cert["binary_sha256"] == digest(exe), name)
            rows[name] = collect(Path(tmp), name, [exe], n)
            args.out.write_text(json.dumps(rows, indent=2, allow_nan=False)+"\n")


if __name__ == "__main__":
    main()
