"""Linux CPU benchmark for goals 71-73. All programs pass the normal Z3 gate."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
BASE = "a7e19894d6e625da350b46b9fdad158a34d00b37"
WORK = ROOT / "build/perf-goal/binary"
SRC = ROOT / "bench/fasths/binary_ops.hs"
CASES = [("old-bytes", 0, 30000), ("bytes", 1, 30000), ("raw", 2, 30000),
         ("chunks", 3, 30000), ("scalar", 3, 30000), ("poke", 4, 200000),
         ("copy", 5, 200000), ("limbs", 6, 8000000), ("wide", 7, 8000000)]
MASK = 2**64 - 1


def build():
    WORK.mkdir(parents=True, exist_ok=True)
    old = subprocess.check_output(["git", "show", f"{BASE}:lib/Crypto/Hash/SHA256.hs"], cwd=ROOT)
    (WORK / "OldSHA.hs").write_bytes(old.replace(b"module Crypto.Hash.SHA256", b"module OldSHA", 1))
    timer = WORK / "timer.c"
    timer.write_text("""
#include <stdint.h>
#include <time.h>
int64_t sample_ns(void) {
    struct timespec now;
    clock_gettime(CLOCK_MONOTONIC, &now);
    return now.tv_sec * INT64_C(1000000000) + now.tv_nsec;
}
int64_t observe_buffer(int64_t base, int64_t i) {
    const unsigned char *p = (const unsigned char *)(uintptr_t)base;
    return p[i] + p[191-i];
}
""")
    subprocess.run([ROOT / "bin/fhs", "-O2", "-i" + str(WORK), SRC, timer, "-o", WORK / "app"],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    ir = WORK / "app.ll"
    subprocess.run([sys.executable, "-I", "-B", ROOT / "tools/verify/driver.py",
                    "--source", SRC, "--ir", ir, "--", os.environ.get("CLANG", "clang"),
                    "-O2", "-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
                    "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections",
                    "-DFASTHS_SHA2_SCALAR", ir, ROOT / "rt/fastrt.c", timer, "-o", WORK / "scalar"],
                   check=True)


def oracle(op, n):
    if op >= 6:
        acc = 7919
        for j in range(n, 0, -1):
            prod = acc * (6364136223846793005 + j)
            acc = (prod & MASK) ^ (prod >> 64)
        return acc
    raw = bytes((i*137+19) & 255 for i in range(208))
    acc = 0
    for j in range(n):
        i = j % 16
        block = raw[i:i+192]
        value = hashlib.sha256(block).digest()[0] if op < 4 else block[i] + block[191-i]
        acc = (33*acc + value) & MASK
    return acc


def main(runs):
    build()
    samples = {key: [] for key, _, _ in CASES}
    rng = random.Random(73)
    checksums = {}
    for trial in range(runs+1):
        order = CASES.copy()
        rng.shuffle(order)
        for key, op, n in order:
            exe = WORK / ("scalar" if key == "scalar" else "app")
            elapsed, out = map(int, subprocess.check_output(
                [exe], input=f"{op} {n}\n".encode(), timeout=30).split())
            group = ("sha" if op < 4 else "copy" if op < 6 else "mul") + str(n)
            if group not in checksums:
                checksums[group] = oracle(op, n)
            if out & MASK != checksums[group] or elapsed <= 0:
                raise ValueError((key, out, checksums[group], elapsed))
            if trial:
                samples[key].append(elapsed/n)
    medians = {key: statistics.median(times) for key, times in samples.items()}
    print(medians)
    result = dict(baseline=BASE, cpus=sorted(os.sched_getaffinity(0)), cases=CASES,
                  checksums=checksums, ns_per_operation=samples, medians=medians)
    (WORK / "samples.json").write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    main(parser.parse_args().runs)
