"""Recompute the release CSV. The time ratio is always reference divided by tool."""
import argparse
import csv
from functools import lru_cache
import io
import json
from pathlib import Path
from statistics import median

import numpy as np

HERE = Path(__file__).resolve().parent
COLUMNS = ("suite", "case", "input", "tool", "samples", "median_ms", "mad_ms",
           "min_ms", "max_ms", "peak_rss_KiB", "executable_bytes", "reference",
           "reference_over_tool", "ci_low", "ci_high", "verdict")
SEED = 20261221


def load(name):
    return json.loads((HERE/(name+".json")).read_bytes())


@lru_cache(None)
def draws(n, blocks):
    # Draw within each independent seed and apply identical indices to peers.
    if n % blocks:
        raise ValueError("unbalanced seeds")
    rng = np.random.default_rng(SEED)
    k = n//blocks
    return np.concatenate([i*k+rng.integers(k, size=(10000, k))
                           for i in range(blocks)], axis=1)


def ratio(a, b, blocks):
    if len(a) != len(b) or not a or min(a) <= 0 or min(b) <= 0:
        raise ValueError("unmatched records")
    idx = draws(len(a), blocks)
    x = np.median(np.asarray(a)[idx], axis=1)
    y = np.median(np.asarray(b)[idx], axis=1)
    lo, hi = np.quantile(x/y, [.025, .975])
    r = median(a)/median(b)
    label = ("inconclusive" if .95 < r < 1.05 or lo <= 1 <= hi
             else "reference faster" if r < 1 else "reference slower")
    return round(r, 6), round(lo, 6), round(hi, 6), label


def table():
    lines = io.StringIO()
    out = csv.writer(lines, lineterminator="\n")
    out.writerow(COLUMNS)

    def add(suite, case, n, data, ref=None, blocks=1, rss=None, sizes=None, units=1e6):
        for name, t in data.items():
            if not t or min(t) <= 0 or not np.isfinite(t).all():
                raise ValueError((suite, case, n, name))
            mid = median(t)
            stats = [mid, median([abs(x-mid) for x in t]), min(t), max(t)]
            comp = (ratio(data[ref], t, blocks) if ref and ref != name else ("",)*4)
            out.writerow([suite, case, n, name, len(t), *[round(x/units, 9) for x in stats],
                          (rss or {}).get(name, ""), (sizes or {}).get(name, ""), ref or "", *comp])

    for suite in ["core", "ports"]:
        for key, row in load(suite).items():
            case, n = key.split("-")
            add(suite, case, n, row["ns"], "FastHs", 2,
                {k:max(a) for k,a in row["peak_kib"].items()},
                {k:m.get("size", "") for k,m in row.get("artifact", {}).items()})
    for suite in ["build", "verify"]:
        for key, r in load(suite).items():
            add(suite, key, "clean output", r["ns"], "FastHs", 2,
                {k:v["peak_kib"] for k,v in r["product"].items()},
                {k:v["size"] for k,v in r["product"].items()})
    for name, r in load("parallel")["rows"].items():
        count = dict(hash="100M", channel="1M").get(name, "4M x 25")
        add("parallel", name, count, r["ns"], "FastHs-0" if name == "hash" else "FastHs", 2,
            {k:max(a) for k,a in r["peak_kib"].items()})
    add("incremental", "emit IR", "11 modules", load("incremental"), units=1)
    add("batch", "dependent", 3000000, load("batch")["samples_ms"], "fasths", units=1)
    for batch in "ab":
        rounds = load(batch)["rounds"]

        def combined(groups):
            return {k:[t for g in groups for t in g[k]["ns"]] for k in groups[0]}

        add("race-"+batch, "startup", "minimal", combined([r["minimal_process"] for r in rounds]),
            "FastHs", 3)
        for i, item in enumerate(rounds[0]["compute"]):
            name = item["name"]
            rss = {k:max(r["large_rss_kib"][name][k] for r in rounds)
                   for k in item["samples"]} if i % 2 else {}
            add("race-"+batch, name, item["n"], combined([r["compute"][i]["samples"] for r in rounds]),
                "FastHs", 3, rss)
        for i, row in enumerate(rounds[0]["zlib"]):
            for key in ["compress", "decompress"]:
                add("zlib-"+batch, key+" "+row["kind"], row["bytes"],
                    combined([r["zlib"][i][key] for r in rounds]), "FastHs", 3)
    for r in load("windows")["cases"]:
        ref = "FastHs" if "FastHs" in r["ns"] else None
        for key in ("ns", "solve_ns", "warm_ns"):
            data = {k:[v[key] for v in rows] for k,rows in r["data"].items()
                    if all(v.get(key, 0) > 0 for v in rows)}
            if data:
                add("win-"+r["group"]+"-"+key, r["name"], r["n"], data,
                    ref if ref in data else None)
    gpu = load("kuda")
    for n in gpu["cpu"]["times_ms"]:
        for i, phase in enumerate(("compute", "copies")):
            add("kuda", phase, n, {t:gpu[t]["times_ms"][n][i] for t in ["cpu","cuda"]}, units=1)
    for phase, data in gpu["tiny"].items():
        add("TinyGPT", phase, 600, data, units=1)
    sweep = load("scale")["rounds"]
    for case in sweep[0]["KUDA"]["samples_ns"]:
        n, key = case.split("-")
        pairs = [p for r in sweep for p in r["KUDA"]["samples_ns"][case]]
        if key == "gemm":
            add("GPU-sweep", key, n, {"compute":[a for a,b in pairs], "copies":[b for a,b in pairs]})
        else:
            add("GPU-launch", key, n, {"submit+wait":[a+b for a,b in pairs]})
    studio = load("studio")
    for key, row in studio["physics"]["cases"].items():
        add("physics", key, row["bodies"], {t:row[t]["ns"] for t in ("FastHs","Bullet","ODE")}, "FastHs")
    r = studio["raster"]
    add("raster", "viewport", "960x540", {"viewport":r["viewport_ns"], "reference":r["reference_ns"]})
    add("design", "demo", "per command", load("design")["ns"])
    channel = load("channel")["rows"]
    for on in (True, False):
        for key in (["ns", "p50", "p99", "p999"] if on else ["ns"]):
            data = {t: [r[key] for r in channel if r["tool"] == t and (r["offset"] >= 0) == on]
                    for t in ("FastHs", "C11")}
            add("runtime-channel", key if on else "no stamps", "1M", data, "FastHs", 2)
    for name, row in load("applications").items():
        add("applications", name, row.get("size", "1 GiB"), {"FastHs":row["ns"]})
        if name == "base64":
            for i, method in enumerate(["encode","decode"]):
                add("applications", method, "1 GiB raw",
                    {"FastHs":[t[i] for t in row["encode_decode_s"]]}, units=.001)
    for n in ("64", "512"):
        for row in load("search")[n]["rows"]:
            add("search-"+n, f'{row["source"]} -j{row["jobs"]} -{row["flags"]}', row["pattern"],
                row["ns"], "FastHs")
    return lines.getvalue()


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--check", action="store_true")
    args = ap.parse_args()
    dest = HERE/"summary.csv"
    output = table()
    if args.check:
        if output != dest.read_text():
            raise SystemExit("Summary has changed")
    else:
        dest.write_bytes(output.encode())
    print(len(output.splitlines())-1, "rows")
