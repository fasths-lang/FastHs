"""Run stable sort/search and Integer clients with exact Python result checks."""
import argparse
import ast
import json
from pathlib import Path
import random
import statistics
import subprocess
import sys
import tempfile
import time
from containers import ROOT, BASE, build

WORK = ROOT / "build/perf-goal/numbers"
if hasattr(sys, "set_int_max_str_digits"):
    sys.set_int_max_str_digits(0)


def signed(x):
    return ((x + (1 << 63)) % (1 << 64)) - (1 << 63)


def digest(values):
    h = 0
    for v in values:
        h = signed(h*33+v)
    return h


def digits(n, seed):
    base = 10**9
    a = 0
    for i in reversed(range(n)):
        x = (i*871956511 + seed*710141) % base
        a = a*base + (base-1 if seed == 0 else max(1, x) if i == n-1 else x)
    return -a if seed % 2 else a


def big(n, m, seed):
    a, b = digits(n, seed), digits(m, seed+13)
    q = (abs(a)//abs(b)) * (-1 if a*b < 0 else 1)
    return a*a, a*b, (q, a-q*b)


def differential(exe):
    rng = random.Random(722)
    cases = [(n, m, seed) for n in (1, 2, 3, 47, 48, 49, 96, 101, 262)
             for m in (1, max(1, n-1), n, n+1) for seed in (0, 1, 2)]
    cases.extend((rng.randint(2, 120), rng.randint(1, 90), rng.randrange(10**6))
                 for _ in range(512))
    data = str(len(cases)) + "\n" + "".join(f"23 {n} {m} {s}\n" for n, m, s in cases)
    lines = subprocess.check_output([exe], input=data.encode(), timeout=60).splitlines()
    if len(lines) != len(cases):
        raise ValueError("missing results")
    for case, line in zip(cases, lines):
        if ast.literal_eval(line.decode()) != big(*case):
            raise ValueError((case, line[:200]))
    print(exe.name, len(lines), "exact Integer triples OK", flush=True)


def cases():
    n = 131072
    for seed in [0, 1]:
        keys = range(1, n+1)
        if not seed:
            keys = sorted(signed((i*6364136223846793005+1442695040888963407)
                                 ^ (i*i*2862933555777941757)) for i in keys)
        yield ("ordered" if seed else "random", (n, 0, seed), digest(keys),
               {"base": ("base", 0), "merge": ("new", 0), "radix": ("new", 3)})
    n = 65536
    pairs = [(i*7919 % (n//2), i) for i in range(1, n+1)]
    yield ("stable", (n, 0, 0), digest(x[1] for x in sorted(pairs, key=lambda x: x[0])),
           {"base": ("base", 1), "merge": ("new", 1), "radix": ("new", 4)})
    n, m = 8192, 4096
    table = {i*7919 % (n//2): i for i in reversed(range(1, n+1))}
    yield ("lookup", (n, m, 0), digest(table.get(i*511 % n, -1) for i in range(1, m+1)),
           {"base": ("base", 2), "batch": ("new", 5)})
    for index, name in enumerate(["square", "karatsuba", "divide"]):
        for n in (64, 512, 1536):
            m = n//2 if index == 2 else n-1
            args = n, m, 901
            yield (f"{name}-{n}", args, big(*args)[index],
                   {"base": ("base", 10+index), "candidate": ("new", 20+index)})


def measure(runs, binaries):
    results = {}
    rng = random.Random(419)
    for name, (n, m, seed), expected, modes in cases():
        samples, peak = {k: [] for k in modes}, {}
        for i in range(runs+2):
            order = list(modes)
            rng.shuffle(order)
            for k in order:
                exe, mode = modes[k]
                path = binaries[exe] if i else binaries[exe].with_suffix(".tracked")
                data = f"1 {mode} {n} {m} {seed}\n".encode()
                start = time.perf_counter_ns()
                proc = subprocess.run([path], input=data, capture_output=True, timeout=30, check=True)
                ms = (time.perf_counter_ns()-start)/1e6
                if ast.literal_eval(proc.stdout.decode()) != expected:
                    raise ValueError((name, k))
                if not i:
                    peak[k] = json.loads(proc.stderr.split(b"FASTHS_METRICS ")[1])["region_peak_bytes"]
                elif i > 1:
                    samples[k].append(ms)
        results[name] = dict(n=n, m=m, seed=seed, peak=peak, ms=samples)
        print(name, " ".join(f"{k} {statistics.median(times):.3f}ms {peak[k]}B"
                             for k, times in samples.items()), flush=True)
        (WORK / "samples.json").write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", default=7, type=int)
    args = parser.parse_args()
    WORK.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=WORK) as temp:
        archive = subprocess.check_output(["git", "archive", BASE, "lib", "rt"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", temp], input=archive, check=True)
        builds = {name: build(root, name, flags, work=WORK, source="numbers.hs")
                  for name, root, flags in [("base", Path(temp), ["-DLEGACY"]), ("new", ROOT, []),
                                            ("all", ROOT, ["--mir-passes=all"])]}
        for version in ("new", "all"):
            differential(builds[version])
        measure(args.runs, builds)
