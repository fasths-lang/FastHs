"""Pass ablation on the same MIR input. Run after make bin/fhs rt/fastrt.o."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/mir-runs"
FLAGS = ["const", "sccp", "sroa", "cse", "gvn", "inline", "dce", "ssa", "licm", "mask", "loops", "merge", "mutual", "range", "bounds"]


def reference(n):
    acc = 0
    for i in range(n, 0, -1):
        x, y = i + 3, (acc & 255) * 5
        acc = (acc + x * y * (3 if x < y else 1) + (x ^ 17)) & ((1 << 64) - 1)
    return acc - (1 << 64) if acc >= (1 << 63) else acc


def timed(cmd, **kwargs):
    start = time.perf_counter_ns()
    out = subprocess.check_output(cmd, timeout=120, **kwargs)
    return (time.perf_counter_ns() - start) / 1e6, out


def measure(n, runs, level):
    modes = ["none", *FLAGS, "sroa,dce", "all", "default"]
    rng = random.Random(419)
    work = WORK / level
    work.mkdir(exist_ok=True, parents=True)
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    result = {}
    expected = reference(n)
    for m in modes:
        exe = work / m
        flag = [] if m == "default" else [f"--mir-passes={m}"]
        cmd = [ROOT / "bin/fhs", "-" + level, *flag, ROOT / "bench/fasths/mir.hs", "-o", exe]
        _, mir = timed([*cmd, "--dump-mir"], env=env)
        text = exe.with_suffix(".text")
        subprocess.run(["objcopy", "--only-section=.text", "-O", "binary", exe, text], check=True)
        ir = exe.with_suffix(".ll").read_bytes()
        subprocess.run(["opt", "-passes=verify", "-disable-output", exe.with_suffix(".ll")], check=True)
        result[m] = dict(code=hashlib.sha256(text.read_bytes()).hexdigest(), text=text.stat().st_size,
                         ir=len(ir), slots=ir.count(b" = alloca "), phi=ir.count(b" = phi "),
                         mul=mir.count(b"prim[*]"), fields=mir.count(b"field("), runs=[], compile=[])
        for sample in (0, 1, 58, 257, 1023):
            if int(timed([exe], input=f"{sample}\n".encode())[1]) != reference(sample):
                raise ValueError((m, sample))
    for i in range(runs + 1):
        rng.shuffle(modes)
        for m in modes:
            exe = work / m
            ms, out = timed([exe], input=f"{n}\n".encode())
            if int(out) != expected:
                raise ValueError((m, out, expected))
            if i:
                result[m]["runs"].append(ms)
            if 0 < i <= 3:
                flag = [] if m == "default" else [f"--mir-passes={m}"]
                ms, _ = timed([ROOT / "bin/fhs", "-" + level, "-S", *flag, ROOT / "bench/fasths/mir.hs",
                               "-o", work / "compile.ll"], env=env)
                result[m]["compile"].append(ms)
    for name, item in result.items():
        print(f"{level} {name:<10s} {item['ir']:6} {item['slots']:2} {item['phi']:2} "
              f"{item['mul']:2} {item['fields']:2} {item['text']:5} {item['code'][:8]} "
              f"{statistics.median(item['compile']):6.2f} {statistics.median(item['runs']):7.3f}",
              flush=True)
    (work / "samples.json").write_text(json.dumps(dict(n=n, expected=expected, result=result), indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=9)
    parser.add_argument("--n", type=int, default=10000000)
    parser.add_argument("--level", choices=["O0", "O2"], default="O2")
    args = parser.parse_args()
    print("opt pass       IR(B) slots phi mul field .text hash frontend(ms) run(ms)")
    measure(args.n, args.runs, args.level)
