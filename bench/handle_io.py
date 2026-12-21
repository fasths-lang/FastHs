"""Linux handle I/O, same input and external C client against two runtimes."""
import argparse
from itertools import chain
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "build/perf-goal/handles"
BASE = "1bade48b49e2d17deae2e37a4949c5ac53f60c23"


def reference(data, mode):
    if mode == "char":
        values = [ord(c) for c in data.decode()]
        count, peak = len(values), 0
    else:
        if mode == "line":
            rows = data.split(b"\n")
            if not rows[-1]:
                rows.pop()
            rows = [r.removesuffix(b"\r") for r in rows]
        else:
            rows = [data]
        values = (x for row in rows for x in chain((len(row),), row))
        count, peak = len(rows), sum((len(row) + 7) & ~7 for row in rows)
    h = 0
    for x in values:
        h = ((h ^ x) * 1099511628211) % (1 << 64)
    return count, h, peak


def build(path, name, sanitize):
    exe = OUT / name
    flags = ["-fsanitize=address,undefined", "-fno-sanitize-recover=all",
             "-DFAST_RT_TRACK", "-DFAST_RT_ASAN"] if sanitize else []
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-fno-builtin", "-fno-stack-protector",
                    "-DFAST_POOL_SIZE=67108864", *flags, ROOT / "bench/c/handle_io.c",
                    path / "rt/fastrt.c", "-Wl,--wrap=read", "-o", exe], check=True)
    return exe


def program(runs, baseline, rng):
    """Include startup, open/close, public API and region scopes."""
    ir = OUT / "handle_lines.ll"
    subprocess.run([ROOT / "bin/fhs", "-O2", "-S", ROOT / "bench/fasths/handle_lines.hs",
                    "-o", ir], env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    for name, path in [("new", ROOT), ("base", baseline)]:
        subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-fno-builtin", "-fno-stack-protector",
                        "-Wno-override-module", "-ffunction-sections", "-fdata-sections",
                        "-Wl,--gc-sections", ir, path / "rt/fastrt.c", "-o", OUT / (name + "-lines")],
                       check=True)
    row = b"a" * 250 + "中λ".encode()
    data = OUT / "lines.utf8"
    data.write_bytes((row + b"\n") * 8192)
    expected = (len(row) + row[-1]) * 8192
    samples = {"base/string": [], "new/string": [], "new/str": []}
    for i in range(runs + 1):
        order = list(samples)
        rng.shuffle(order)
        for case in order:
            name, mode = case.split("/")
            start = time.perf_counter_ns()
            output = subprocess.check_output([OUT / (name + "-lines"), data, mode])
            elapsed = time.perf_counter_ns() - start
            if int(output) != expected:
                raise ValueError((case, output, expected))
            if i:
                samples[case].append(elapsed)
    for case, times in samples.items():
        print(f"program {case} {statistics.median(times) / 1e6:.4f}ms")
    (OUT / "program-ns.json").write_text(json.dumps(samples, indent=2) + "\n")


def run(args, baseline):
    rng = random.Random(419)
    versions = {"new": build(ROOT, "new", args.sanitize)}
    if not args.sanitize:
        versions["base"] = build(baseline, "base", False)
    cases = [
        ("short", "line", b"abcde\n" * 65536),
        ("wide", "line", (b"a" * 255 + b"\n") * 2048),
        ("long", "line", b"X" * 262147 + b"\r\n" + b"z" * 65536),
        ("unicode", "char", "ab中λ😀\n".encode() * 32768),
        ("whole", "whole", b"01234567" * 524288),
    ]
    if args.sanitize:
        edge = b"\n\r\n1234567\r\n" + b"12\x00abcd\n" * 40 + b"a" * 65537 + b"\r"
        cases += [("edge", "line", edge), ("empty", "line", b""), ("empty-all", "whole", b"")]
    results = {}
    for name, mode, data in cases:
        path = OUT / "input"
        path.write_bytes(data)
        n, h, peak = reference(data, mode)
        blocks = [-1]
        if args.sanitize and name in ("edge", "unicode"):
            blocks += [0, 1, 3, 7, 8, 9, 31, 4095, 65535]
        for block in blocks:
            key = f"{name}/{block}"
            stats = results[key] = {v: {"ns": []} for v in versions}
            for i in range(1 if args.sanitize else args.runs + 1):
                order = list(versions)
                rng.shuffle(order)
                for v in order:
                    proc = subprocess.run([versions[v], path, mode, str(block)], check=True,
                                          stdout=subprocess.PIPE)
                    count, digest, used, calls, elapsed = map(int, proc.stdout.split())
                    if (count, digest) != (n, h) or (v == "new" and used != peak):
                        raise ValueError((key, v, count, digest, used, (n, h, peak)))
                    if v == "new" and block == -1 and calls > (len(data) + 65535) // 65536 + 2:
                        raise ValueError((key, calls))
                    stats[v].update(region_bytes=used, reads=calls, count=count, digest=digest)
                    if i or args.sanitize:
                        stats[v]["ns"].append(elapsed)
            for entry in stats.values():
                entry["median_ms"] = statistics.median(entry["ns"]) / 1e6
            print(key, " ".join(f"{v} {r['median_ms']:.4f}ms {r['region_bytes']}B {r['reads']} reads"
                                for v, r in stats.items()), flush=True)
    (OUT / ("sanitized.json" if args.sanitize else "samples.json")).write_text(
        json.dumps(results, indent=2) + "\n")
    if not args.sanitize:
        program(args.runs, baseline, rng)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    parser.add_argument("--sanitize", action="store_true")
    args = parser.parse_args()
    OUT.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=OUT) as temp:
        if not args.sanitize:
            archive = subprocess.check_output(["git", "archive", BASE, "rt"], cwd=ROOT)
            subprocess.run(["tar", "-x", "-C", temp], input=archive, check=True)
        run(args, Path(temp))
