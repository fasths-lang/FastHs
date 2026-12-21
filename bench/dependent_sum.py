"""Compare checked reductions with and without index-driven MIR rewrites."""
import argparse
from itertools import accumulate
import json
import os
from operator import xor
from pathlib import Path
import re

from dependent import BASELINE
from verified_pair import ROOT, certificate, paired, run, sha

SOURCE = Path("bench/fasths/dependent_sum.hs")
WORK = ROOT / "build/perf-goal/dependent_sum"
WIDTH, ROUNDS = 32768, 1000


def reference(rounds, interleaved=False):
    prefix = list(accumulate((i % 97 - 48 for i in range(WIDTH + rounds)), initial=0))
    if interleaved:
        bits = list(accumulate((i*7879 % 65537 - 32768 for i in range(WIDTH + rounds)), xor, initial=0))
        return sum((bits[i+WIDTH] ^ bits[i]) + (prefix[rounds-i+WIDTH] - prefix[rounds-i])
                   for i in range(rounds))
    return sum(prefix[i+WIDTH] - prefix[i] for i in range(rounds))


def check_rewrites(before, after, interleaved=False):
    def workers(mir):
        return dict(re.findall(rb"^fn (fh\d+_\w+)( .*?^})", mir, re.M | re.S))

    left, right = workers(before), workers(after)
    changed = {re.sub(rb"^fh\d+_", b"", name) for name in left if left[name] != right.get(name)}
    expected = {b"Data_Sized_slice", b"Data_Sized_index", b"Data_Sized_sumInt"}
    expected.update({b"Data_Sized_xorInt", b"Main_interleaved"} if interleaved else {b"Main_adjacent"})
    if left.keys() != right.keys() or changed != expected | {key for key in changed if key.startswith(b"go_")}:
        raise ValueError("changes outside indexed operations")
    loops = [name for name in left if re.match(rb"fh\d+_go_", name) and left[name] != right[name]]
    if len(loops) != (2 if interleaved else 1) or any(b"fast.packedAtKnown" not in right[f] for f in loops):
        raise ValueError("expected checked scalar loops")
    if interleaved:
        worker, = [name for name in left if name.endswith(b"_Main_interleaved")]
        if any(left[worker].count(b"_Data_Sized_"+op+b"(") != 2 for op in (b"xorInt", b"sumInt")):
            raise ValueError("expected four original reductions")
        transformed = right[worker]
        views = re.findall(rb"prim\[fast.listSlice\]\((\w+), 0, 32768\)", transformed)
        modes = re.findall(rb"prim\[fast.reduceInt\]\(\w+, (\d+)\)", transformed)
        if len(views) != 2 or len(set(views)) != 2 or modes != [b"3", b"0"]:
            raise ValueError("expected one XOR and one sum on distinct whole windows")
        return
    adjacent, = [name for name in left if name.endswith(b"_Main_adjacent")]
    if left[adjacent].count(b"_Data_Sized_sumInt(") != 2 or right[adjacent].count(b"fast.reduceInt") != 1:
        raise ValueError("expected two scalar sums to become one reduction")
    if not re.search(rb"prim\[fast.listSlice\]\(\w+, 0, 32768\)", right[adjacent]):
        raise ValueError("incorrect fused range")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--interleaved", action="store_true", help="measure two interleaved sums and XORs")
    interleaved = parser.parse_args().interleaved
    source = SOURCE.with_name("dependent_bits.hs") if interleaved else SOURCE
    work = WORK.with_name("dependent_bits") if interleaved else WORK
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
            raise ValueError(f"non-reproducible LLVM output for {image}")
        dumps.append(mir)
    check_rewrites(*dumps, interleaved=interleaved)

    def sample(index, rounds, expected):
        _, out = run(ROOT, [images[index]], f"{rounds}\n".encode())
        value, ns = map(int, out.split())
        if value != expected or ns < 0:
            raise ValueError((images[index], rounds, expected, value, ns))
        return ns / 1e6

    for rounds in (0, 1, 2, 97):
        for i in range(2):
            sample(i, rounds, reference(rounds, interleaved))
    expected = reference(ROUNDS, interleaved)
    print("                           baseline    default")
    result = paired("Interleaved XOR and sum" if interleaved else "Adjacent sumInt", 21, lambda i: sample(i, ROUNDS, expected))
    result.update(width=WIDTH, rounds=ROUNDS, checksum=expected, artifacts=certs, baseline=BASELINE,
                  compiler_sha256=sha(ROOT / "bin/fhs"), affinity=sorted(os.sched_getaffinity(0)))
    (work / "samples.json").write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()
