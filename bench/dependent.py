"""Isolate bounds proofs in the checked dot product or at control-flow joins."""
import argparse
import json
import os
from pathlib import Path
import re

from verified_pair import ROOT, certificate, paired, run, sha

SOURCE = Path("bench/fasths/dependent.hs")
WORK = ROOT / "build/perf-goal/dependent"
WIDTH, ROUNDS = 32768, 1000
# The explicit list retains all other ordinary -O2 passes. Check below
# that future changes to the pipeline do not affect the comparison.
BASELINE = "--mir-passes=sink,escape,stack,regions,recurrence,periodic,affine,doubling"


def reference(width, rounds):
    a = [i % 97 for i in range(width + rounds)]
    b = [i % 113 for i in range(width + rounds)]
    return sum(sum(x * y for x, y in zip(a[i:i+width], b[rounds-i:rounds-i+width]))
               for i in range(rounds))


def check_rewrites(baseline, optimized):
    """Account for the worker and exactly two calls using a common Fin."""
    known = b"prim[fast.packedAtKnown]("
    expected, count = re.subn(rb"call fh[0-9]+_Data_Vector__\(", known, baseline)
    sites = re.findall(rb"call (fh\d+_Data_Sized_index)\((\w+), (\w+)\)", expected)
    if count != 1 or len(sites) != 2:
        raise ValueError("expected one worker and two indexed loop loads")
    (worker, left, i), (other, right, j) = sites
    if worker != other or i != j or left == right:
        raise ValueError("expected distinct dot views and one shared Fin")
    expected = expected.replace(b"call " + worker + b"(", known)
    if expected != optimized:
        raise ValueError("unexpected changes outside the indexed worker and its loop calls")


def join_reference(seed, count):
    # Both addresses repeat every 32 inputs, including for negative seeds.
    def value(i):
        a = b"0123456789abcdef"[i % 8 + 8 * (i % 32 >= 16)]
        b = b"adgh"[i % 4]
        return a + b
    period = [value(seed+i) for i in range(32)]
    return sum(period)*(count//32) + sum(period[:count%32])


def check_joins(before, after):
    body = re.search(rb"^fn fh\d+_Main_letters(?: \[region\])?\(.*?^}", before, re.M | re.S)
    if not body or b"if " not in body[0] or b"switch " not in body[0]:
        raise ValueError("missing if or switch in join benchmark")
    load = b"prim[fast.strAt]("
    if body[0].count(load) != 2 or before.replace(
            body[0], body[0].replace(load, b"prim[fast.strAtKnown](")) != after:
        raise ValueError("expected only the two post-join reads to change")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--join", action="store_true", help="measure if and switch joins")
    join = parser.parse_args().join
    work = WORK.with_name("dependent_join") if join else WORK
    source = SOURCE.with_name("dependent_join.hs") if join else SOURCE
    work.mkdir(parents=True, exist_ok=True)
    images = [work / "baseline", work / "default"]
    certs, dumps = {}, []
    for image, flags in zip(images, [[BASELINE], []]):
        cmd = ["bin/fhs", "-O2", *flags]
        _, raw = run(ROOT, [*cmd, "--json", source, "-o", image])
        certs[image.name] = certificate(json.loads(raw), ROOT / source, image)
        ll = image.with_suffix(".dump.ll")
        _, mir = run(ROOT, [*cmd, "-S", "--dump-mir", source, "-o", ll])
        if sha(ll) != certs[image.name]["ir"]:
            raise ValueError(f"MIR dump and certified LLVM differ for {image}")
        dumps.append(mir)
    if join:
        check_joins(*dumps)
        name, oracle = "Post-join reads", join_reference
        first, rounds = -9, 30000001
        cases = [(0, 0), (0, 1), (-33, 31), (31, 32), (5, 113)]
    else:
        check_rewrites(*dumps)
        name, oracle = "Data.Sized.dot", reference
        first, rounds = WIDTH, ROUNDS
        cases = [(0, 4), (1, 0), (1, 3), (97, 113)]

    def sample(index, arg, n, expected):
        _, out = run(ROOT, [images[index]], f"{arg}\n{n}\n".encode())
        value, ns = map(int, out.split())
        if value != expected or ns < 0:
            raise ValueError((images[index].name, arg, n, value, expected, ns))
        return ns / 1e6

    for arg, n in cases:
        for index in range(2):
            sample(index, arg, n, oracle(arg, n))
    expected = oracle(first, rounds)
    print("                           baseline    default")
    result = paired(name, 21, lambda i: sample(i, first, rounds, expected))
    result["seed" if join else "width"] = first
    result.update(rounds=rounds, checksum=expected, artifacts=certs, baseline=BASELINE,
                  compiler_sha256=sha(ROOT / "bin/fhs"), affinity=sorted(os.sched_getaffinity(0)))
    (work / "samples.json").write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()
