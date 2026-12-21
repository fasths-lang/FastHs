"""Small, matched, single-core end-to-end comparison, not a language ranking."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import random
import statistics
import subprocess
import time
from serial import BASELINE, prepare
from containers import ROOT, BASE

WORK = ROOT/"build/perf-goal/comparison"
SRC = ROOT/"bench/comparison"
CASES = {"fib": 38, "loop": 100000000, "adt": 500000, "lists": 5000000, "lines": 8192}
TOOLS = ("base", "default", "all", "clang", "rustc", "ghc")
CC = os.getenv("CLANG", "clang")
EXT = ".exe" if os.name == "nt" else ""


def affinity():
    if os.name == "nt":
        import ctypes
        mask, system = ctypes.c_size_t(), ctypes.c_size_t()
        kernel = ctypes.WinDLL("kernel32", use_last_error=True)
        if not kernel.GetProcessAffinityMask(ctypes.c_void_p(-1), ctypes.byref(mask), ctypes.byref(system)):
            raise ctypes.WinError(ctypes.get_last_error())
        return [i for i in range(mask.value.bit_length()) if mask.value & (1 << i)]
    return sorted(os.sched_getaffinity(0))


def oracle(name, n):
    if name == "fib":
        a, b = 0, 1
        for _ in range(n):
            a, b = b, a+b
        return a
    if name == "loop":
        total = 0
        for i in range(1, 7):
            k = (n-i)//7+1
            total += i*(k*i + 7*k*(k-1)//2)
        return total
    if name == "adt":
        steps = [0]*(n+1)
        for i in range(2, n+1):
            t, count = i, 0
            while t >= i:
                t, count = (t//2 if t%2 == 0 else 3*t+1), count+1
            steps[i] = count+steps[t]
        return max(steps)
    if name == "lists":
        return sum(3*k*(k+1) for k in [(n-i)//2 for i in range(40)])
    if name == "lines":
        rows = [bytes([65+(i % 26)])*255 for i in range(n)]
        (WORK/"ascii.txt").write_bytes(b"\n".join(rows)+b"\n")
        return sum(len(row)+row[-1] for row in rows)
    raise ValueError(name)


def build(baseline):
    if baseline == BASELINE:
        prepare()
    subprocess.run(["rustc", "-C", "opt-level=2", SRC/"kernels.rs", "-o", WORK/("rustc"+EXT)], check=True)
    for case in CASES:
        d = WORK/case
        d.mkdir(exist_ok=True)
        src = ROOT/"bench/fasths"/(case+".hs")
        if case == "lists":
            # Vary every trip count to rule out invariant one-round results.
            modified = src.read_text().replace("s <- oneRound n", "s <- oneRound (n-40+k)")
            assert modified != src.read_text()
            src = d/"distinct.hs"
            src.write_text(modified)
        elif case == "lines":
            src = SRC/"fhs_lines.hs"
        for mode in TOOLS[:3]:
            root = baseline if mode == "base" else ROOT
            flags = ["--mir-passes=all"] if mode == "all" else []
            if case == "fib" and mode != "base":
                flags.append("--recursion-limit=64")
            subprocess.run([root/("bin/fhs"+EXT), "-O2", *flags, src, "-o", d/(mode+EXT)],
                           env=dict(os.environ, FASTHS_DIR=str(root)), check=True)
        cdir, hsdir = (SRC, SRC) if case in ("lines", "lists") else (ROOT/"bench/c", ROOT/"bench/haskell")
        subprocess.run([CC, "-O2", cdir/(case+".c"), "-o", d/("clang"+EXT)], check=True)
        subprocess.run(["ghc", "-v0", "-O2", "-fforce-recomp", "-outputdir", d, hsdir/(case+".hs"),
                        "-o", d/("ghc"+EXT)], check=True)


# A second implementation of the same companion basis. Read bits from
# the bottom, accumulating a separate result vector as in the matrix pass.
LOW_BITS = """term n = step n 0 1 0 1
  where
    step k u v x y = if k == 0 then x else
      let odd = andI k 1 == 1
          first = u*x+v*y
          second = v*x+(u+v)*y
      in step (shrI k 1) (u*u+v*v) (v*(2*u+v)) (if odd then first else x) (if odd then second else y)

"""


def batch(runs):
    """Compare with hand-reduced C, amortizing process startup across dependent inputs."""
    WORK.mkdir(parents=True, exist_ok=True)
    src = SRC/"batch.hs"
    text = src.read_text()
    low = WORK/"low.hs"
    low.write_text(text[:text.index("term 0")] + LOW_BITS + text[text.index("weighted ::"):])
    apps = []
    for name, path, flags in (("fasths", src, []),
                              ("matrix", src, ["--mir-passes=recurrence,periodic,affine"]),
                              ("low", low, ["--mir-passes=periodic,affine,mask"])):
        apps.append(WORK/(name+EXT))
        subprocess.run([ROOT/("bin/fhs"+EXT), "-O2", *flags, path, "-o", apps[-1]], check=True,
                       env=dict(os.environ, FASTHS_DIR=str(ROOT)))
    for name, flags in (("hand-c", []), ("hand-c-leading", ["-DSKIP_LEADING"])):
        apps.append(WORK/(name+EXT))
        subprocess.run([CC, "-O2", *flags, SRC/"batch.c", "-o", apps[-1]], check=True)
    # Direct, independent small cases cover each kernel and its boundaries.
    for n in (0, 1, 2, 6, 7, 8, 17, 63, 80, 211, 1024):
        value = (33*n + oracle("fib", n) + oracle("loop", n)
                 + sum(6*i+2 for i in range(1, n+1) if (6*i+2) % 8 == 0))
        expected = (value + (1 << 63)) % (1 << 64) - (1 << 63)
        for app in apps:
            if int(subprocess.check_output([app], input=f"1 {n}\n".encode(), timeout=5)) != expected:
                raise ValueError((app.name, n, expected))
    count = 3000000
    samples = {app.name: [] for app in apps}
    results = []
    rng = random.Random(419)
    for trial in range(runs+1):
        seed = 419 + trial
        data = f"{count} {seed}\n".encode()
        answers = []
        rng.shuffle(apps)
        for app in apps:
            start = time.perf_counter_ns()
            out = subprocess.check_output([app], input=data, timeout=30)
            elapsed = (time.perf_counter_ns()-start)/1e6
            answers.append(int(out))
            if trial:
                samples[app.name].append(elapsed)
        if len(set(answers)) != 1:
            raise ValueError((seed, answers))
        if trial:
            results.append(dict(seed=seed, result=answers[0]))
    medians = {name: statistics.median(values) for name, values in samples.items()}
    print("matched batch", count, medians)
    record = dict(count=count, results=results, samples_ms=samples, median_ms=medians,
                  cpus=affinity())
    (WORK/"samples.json").write_text(json.dumps(record, indent=2)+"\n")


def main(runs, baseline=BASELINE):
    WORK.mkdir(parents=True, exist_ok=True)
    build(baseline)
    rng = random.Random(419)
    values = {}
    print("case", *TOOLS, flush=True)
    for case, n in CASES.items():
        expected = oracle(case, n)
        samples = {k: [] for k in TOOLS}
        data = b"" if case == "lines" else f"{n}\n".encode()
        for i in range(runs+1):
            order = list(TOOLS)
            rng.shuffle(order)
            for mode in order:
                cmd = [WORK/("rustc"+EXT), case] if mode == "rustc" else [WORK/case/(mode+EXT)]
                if case == "lines":
                    cmd.append(WORK/"ascii.txt")
                start = time.perf_counter_ns()
                out = subprocess.check_output(cmd, input=data, timeout=45)
                ms = (time.perf_counter_ns()-start)/1e6
                if int(out) != expected:
                    raise ValueError((case, mode, expected, out))
                if i:
                    samples[mode].append(ms)
        med = {k: statistics.median(v) for k, v in samples.items()}
        print(case, *(round(med[k], 3) for k in TOOLS), flush=True)
        values[case] = dict(n=n, expected=expected, samples_ms=samples, median_ms=med)
    for names in (list(CASES)[:-1], list(CASES)):
        for mode in TOOLS[1:]:
            def speed(case):
                m = values[case]["median_ms"]
                return m["base"]/m[mode]
            print(len(names), mode, round(statistics.geometric_mean(map(speed, names)), 4))
    versions = {k: subprocess.check_output([k, "--version"], text=True).splitlines()[0]
                for k in (CC, "rustc", "ghc")}
    compilers = [hashlib.sha256((d/("bin/fhs"+EXT)).read_bytes()).hexdigest() for d in (baseline, ROOT)]
    record = dict(baseline=BASE if baseline == BASELINE else compilers[0],
                  compiler_sha256=compilers, host=platform.platform(), versions=versions,
                  cpus=affinity(), results=values)
    (WORK/"samples.json").write_text(json.dumps(record, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--runs", type=int, default=11)
    parser.add_argument("--large", action="store_true",
                        help="10x the original inputs, plus five levels for the exponential recurrence")
    parser.add_argument("--batch", action="store_true", help="compare with hand-reduced C")
    parser.add_argument("--baseline-root", type=Path, default=BASELINE)
    parser.add_argument("--output-dir", type=Path, default=WORK)
    args = parser.parse_args()
    if args.runs < 1:
        parser.error("expected a positive number of runs")
    if args.large:
        CASES = {k: n+5 if k == "fib" else n*10 for k, n in CASES.items()}
    WORK = args.output_dir.resolve()
    if args.batch:
        batch(args.runs)
    else:
        main(args.runs, args.baseline_root.resolve())
