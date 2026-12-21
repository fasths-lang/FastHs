#!/usr/bin/env python3
"""Correctness-gated process benchmarks. Run inside the directory of Linux binaries."""
import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import random
import statistics
import subprocess
import time
import zlib

CASES = [
    ("collatz", 80000, 400000), ("gcd", 100003, 800003),
    ("sieve", 250003, 2000003), ("dot", 333337, 2000003),
    ("histogram", 2000003, 16000003), ("levenshtein", 1501, 5003),
    ("matrix", 128, 384), ("sort", 100003, 800003),
    ("integral", 2000003, 16000003), ("pipeline", 500003, 3000003),
    ("lower_bound", 65537, 500003),
]
NAMES = {"FastHs": "fhs", "Rattle": "kernels.proved",
         "RustChecked": "rust", "Rust": "rust-release"}
ENC = {"FastHs": ["./fzlib", "compress"], "Rattle": ["./compress.proved"],
       "FastHsAVX2": ["./fzlib1", "compress"]}
DEC = {"FastHs": ["./fzlib", "decompress"], "Rattle": ["./decompress.proved"],
       "FastHsAVX2": ["./fzlib1", "decompress"]}
EDGE = (1, 2, 17, 64, 255, 257)


def x(i):
    return (7919*i + 73) % 65521


def y(i):
    return (24593*i + 53) % 131071


def periodic(n, f):
    q, r = divmod(n, 65521)
    return (q * sum(f(v) for v in range(65521))
            + sum(f(x(i)) for i in range(r)))


def edit_distance(n):
    # Myers bit-vector algorithm, independent of the row-by-row implementations.
    masks = [0]*16
    for i in range(n):
        masks[x(i) & 15] |= 1 << i
    positive, negative, distance = -1, 0, n
    last = 1 << (n-1)
    for j in range(n):
        eq = masks[y(j) & 15]
        v = eq | negative
        h = (((eq & positive) + positive) ^ positive) | eq
        add = negative | ~(h | positive)
        sub = positive & h
        distance += bool(add & last) - bool(sub & last)
        add = (add << 1) | 1
        positive = (sub << 1) | ~(v | add)
        negative = add & v
    return distance


def reference(job, n):
    if job == 0:
        lengths = [0, 0]
        for i in range(2, n+1):
            j, count = i, 0
            while j >= i:
                j = 3*j+1 if j % 2 else j//2
                count += 1
            lengths.append(count + lengths[j])
        return max(lengths)
    if job == 1:
        return sum(math.gcd(x(i)+1, y(i)+1) for i in range(n))
    if job == 2:
        prime = bytearray([1]) * (n+1)
        for j in range(2, math.isqrt(n)+1):
            if prime[j]:
                prime[j*j::j] = bytes(1 + (n-j*j)//j)
        return sum(prime[2:])
    if job == 3:
        return sum(x(i)*y(i) for i in range(n))
    if job == 4:
        return periodic(n, lambda v: 1 + (v & 255))
    if job == 5:
        return edit_distance(n)
    if job == 6:
        # 1^T AB 1 = (1^T A)(B 1). Every product and partial sum is exact.
        return sum(sum(x(i*n+k) & 31 for i in range(n))
                   * sum(y(k*n+j) & 31 for j in range(n)) for k in range(n))
    if job == 7:
        return sum(i*v for i, v in enumerate(sorted(map(x, range(n))), 1))
    if job == 8:
        if n >= 2_000_000:
            # Midpoint error <= 8/(24*n^2), safely inside the truncation bin.
            return int(math.pi*1e9)
        return int(1e9*(math.fsum(4/(1+((i+0.5)/n)**2) for i in range(n))/n))
    if job == 9:
        return periodic(n, lambda v: v*v+3 if v & 3 else 0)
    if job == 10:
        return sum(((7919*i+73) % (3*n) + 1)//3 for i in range(n))
    raise ValueError(job)


def commands(job, n):
    tasks = {name: ["./"+exe, str(job), str(n)] for name, exe in NAMES.items()}
    if job == 6:
        tasks["MatrixStrict"] = ["./variants", "6", str(n)]
        tasks["MatrixNative"] = ["./variants", "16", str(n)]
    if job == 9:
        tasks["FusedLoop"] = ["./variants", "9", str(n)]
    return tasks


def digest(data):
    return hashlib.sha256(data).hexdigest()


def execute(command, payload=None):
    start = time.perf_counter_ns()
    # A per-process timeout makes Python poll waitpid and adds ~1 ms on WSL.
    # The outer runner limits the duration of the complete suite instead.
    p = subprocess.run(command, input=payload, capture_output=True)
    return p, time.perf_counter_ns() - start


def check(p, expected):
    if p.returncode or p.stdout != expected:
        raise RuntimeError((p.args, p.returncode, p.stderr[:140], p.stdout[:40], expected[:40]))


def number(job, n):
    expected = reference(job, n)
    if not 0 <= expected < 2**63:
        raise ArithmeticError(expected)
    return (str(expected)+"\n").encode()


def time_group(tasks, payload, answers, rng, opts):
    samples = {k: [] for k in tasks}
    order = list(tasks)
    for r in range(-opts.warmup, opts.runs):
        rng.shuffle(order)
        for k in order:
            p, dt = execute(tasks[k], payload)
            check(p, answers[k])
            if r >= 0:
                samples[k].append(dt)
    return {k: {"ns": times, "median_ns": statistics.median(times),
                "quartiles_ns": statistics.quantiles(times, method="inclusive")}
            for k, times in samples.items()}


def workloads(result, rng, opts):
    checked = 0
    for job, (label, *sizes) in enumerate(CASES):
        for n in EDGE:
            expected = number(job, n)
            for cmd in commands(job, n).values():
                check(execute(cmd)[0], expected)
                checked += 1
        for n in sizes:
            expected = number(job, n)
            tasks = commands(job, n)
            samples = time_group(tasks, None, dict.fromkeys(tasks, expected), rng, opts)
            result["compute"].append({"name": label, "n": n, "answer": int(expected),
                                      "samples": samples})
            print(label, n, {k: round(v["median_ns"]/1e6, 3) for k, v in samples.items()},
                  flush=True)
    result["edge_checks"] = checked
    for key in [0, 1]:
        row = result["compute"][key::2]
        result[("small", "large")[key]] = {
            name: statistics.geometric_mean(item["samples"]["FastHs"]["median_ns"]
                                             / item["samples"][name]["median_ns"] for item in row)
            for name in NAMES if name != "FastHs"}
    tasks = commands(0, 1)
    result["minimal_process"] = time_group(tasks, None, dict.fromkeys(tasks, b"0\n"), rng, opts)


def zlib_cases(result, rng, opts):
    # Check unsuccessful exit AND no decoded bytes for bad trailers.
    stream = zlib.compress(b"sample")
    invalid = (b"", stream[:-1], stream[:-1] + bytes([stream[-1] ^ 1]))
    for cmd in DEC.values():
        for data in invalid:
            p, _ = execute(cmd, data)
            if p.returncode <= 0 or p.stdout:
                raise RuntimeError((cmd, "bad stream accepted or signal", p.returncode))
    result["rejections"] = len(invalid)*len(DEC)
    for n in [0, 1024, 65536, 1048576]:
        random_bytes = random.Random(231).randbytes(n)
        payloads = {"repeat": b"ABCD"*(n//4)}
        if n:
            payloads.update(random=random_bytes,
                            four_symbols=random_bytes.translate(bytes(i % 4 for i in range(256))))
        for kind, raw in payloads.items():
            reference_stream = zlib.compress(raw, level=6)
            row = {"kind": kind, "bytes": n, "sha256": digest(raw),
                   "reference_bytes": len(reference_stream), "streams": {}, "failures": {}}
            successful = {}
            encoded = {}
            for name, cmd in ENC.items():
                p, _ = execute(cmd, raw)
                dec = zlib.decompressobj()
                if (p.returncode or dec.decompress(p.stdout) + dec.flush() != raw
                        or not dec.eof or dec.unused_data):
                    raise RuntimeError((name, n, kind, "bad encoder", p.stderr[:140]))
                encoded[name] = p.stdout
                row["streams"][name] = {"bytes": len(p.stdout), "sha256": digest(p.stdout)}
            for encoder, buf in {"zlib": reference_stream, **encoded}.items():
                for name, cmd in DEC.items():
                    p, _ = execute(cmd, buf)
                    check(p, raw)
                    if encoder == "zlib":
                        successful[name] = cmd
            row["compress"] = time_group(ENC, raw, encoded, rng, opts)
            row["decompress"] = time_group(successful, reference_stream,
                                             dict.fromkeys(successful, raw), rng, opts)
            print(kind, n, "failure count", len(row["failures"]), flush=True)
            result["zlib"].append(row)


def peak_memory(result):
    # A separate child per case. Keep GNU time and the extra output checks
    # outside the wall-clock trials and retain Linux's reported KiB verbatim.
    for j, (label, _, n) in enumerate(CASES):
        expected = number(j, n)
        usage = {}
        for key, cmd in commands(j, n).items():
            p = subprocess.run(["/usr/bin/time", "-f", "%M", "--", *cmd], capture_output=True)
            check(p, expected)
            usage[key] = int(p.stderr.strip())
            if usage[key] < 0:
                raise ValueError("invalid RSS")
        result["large_rss_kib"][label] = usage


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--cpu", type=int, default=2)
    parser.add_argument("--runs", type=int, default=15)
    parser.add_argument("--warmup", type=int, default=3)
    parser.add_argument("--seed", type=int, default=20261219)
    opts = parser.parse_args()
    if opts.runs < 3 or opts.warmup < 1:
        parser.error("at least 3 runs and 1 warm-up required")
    os.sched_setaffinity(0, {opts.cpu})
    binaries = [*NAMES.values(), "variants", "fzlib", "fzlib1", "compress.proved", "decompress.proved"]
    result = {"cpu": next(s.split(":", 1)[1].strip()
                          for s in Path("/proc/cpuinfo").read_text().splitlines()
                          if s.startswith("model name")),
              "system": platform.release(), "python": platform.python_version(),
              "zlib_runtime": zlib.ZLIB_RUNTIME_VERSION, "pin": opts.cpu,
              "warmup": opts.warmup, "runs": opts.runs, "seed": opts.seed, "edge_sizes": EDGE,
              "sha256": {exe: digest(Path(exe).read_bytes()) for exe in binaries},
              "compute": [], "zlib": [], "large_rss_kib": {},
              "runner_sha256": digest(Path(__file__).read_bytes())}
    rng = random.Random(opts.seed)
    workloads(result, rng, opts)
    zlib_cases(result, rng, opts)
    peak_memory(result)
    opts.out.write_text(json.dumps(result, indent=2)+"\n")
    print("FastHs time / other time", result["small"], result["large"])


if __name__ == "__main__":
    main()
