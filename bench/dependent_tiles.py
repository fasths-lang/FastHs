"""Measure rectangular reductions with only the affine MIR pass toggled."""
import json
import os
from pathlib import Path
import re

from verified_pair import ROOT, certificate, paired, run, sha

SOURCE = Path("bench/fasths/dependent_tiles.hs")
WORK = ROOT / "build/perf-goal/dependent_tiles"
BASELINE = "--mir-passes=bounds,sink,escape,stack,regions,recurrence,periodic,doubling"


def reference(mode, rows, cols, salt=7, seed=41):
    value = seed
    if mode == 0:
        for i in range(rows):
            x = i*salt
            for j in range(cols):
                value += x ^ (j+7)
    else:
        for i in range(rows, 0, -1):
            for j in range(cols, 0, -1):
                value ^= ((i*j+salt) | (i+j*3))+j
    return (value+(1 << 63)) % (1 << 64) - (1 << 63)


def check_tiles(before, after):
    def functions(mir):
        return dict(re.findall(rb"^fn (\w+)([ (].*?^})", mir, re.M | re.S))

    left, right = functions(before), functions(after)
    added = right.keys()-left.keys()
    changed = {key for key in left if left[key] != right.get(key)}
    if sorted(name[-6:] for name in added) != [b"_tile2", b"_tile4"]:
        raise ValueError("expected two generated workers")
    if not left.keys() <= right.keys() or changed != {name[:-6] for name in added}:
        raise ValueError("unexpected edits outside the two outer loops")
    for name in added:
        parent = name[:-6]
        if (not re.fullmatch(rb"fh\d+_outer_\d+", parent)
                or right[parent].count(b"call "+name+b"(") != 1
                or b"loop {" not in right[name]):
            raise ValueError("missing tiled loop or call")


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    images = [WORK / "baseline", WORK / "default"]
    certs, dumps = {}, []
    for image, flags in zip(images, [[BASELINE], []]):
        cmd = ["bin/fhs", "-O2", *flags]
        _, report = run(ROOT, [*cmd, "--json", SOURCE, "-o", image])
        certs[image.name] = certificate(json.loads(report), ROOT / SOURCE, image)
        ll = image.with_suffix(".dump.ll")
        _, dump = run(ROOT, [*cmd, "-S", "--dump-mir", SOURCE, "-o", ll])
        if sha(ll) != certs[image.name]["ir"]:
            raise ValueError(f"uncertified MIR dump for {image}")
        dumps.append(dump)
    check_tiles(*dumps)

    def measure(mode, rows, cols, timed):
        expected = reference(mode, rows, cols)
        data = f"{mode}\n{rows}\n{cols}\n7\n41\n".encode()

        def sample(index):
            _, out = run(ROOT, [images[index]], data)
            value, ns = map(int, out.split())
            if expected != value or ns < 0:
                raise ValueError((images[index], mode, rows, cols, expected, value, ns))
            return ns/1e6

        if not timed:
            sample(0)
            sample(1)
            return
        label = "ascending" if mode == 0 else "descending"
        result = paired(f"{label} {rows}x{cols}", 21, sample)
        return dict(direction=label, rows=rows, cols=cols, checksum=expected, **result)

    for mode in (0, 1):
        for rows, cols in ((0, 9), (11, 0), (3, 7), (4, 8), (9, 9)):
            measure(mode, rows, cols, False)
    print("                           baseline    default")
    cases = [(0, 8193, 2048), (1, 8193, 2048), (0, 2621441, 3),
             (1, 2621441, 3), (1, 1048577, 7), (1, 1048577, 8)]
    summary = dict(baseline=BASELINE, artifacts=certs, compiler_sha256=sha(ROOT / "bin/fhs"),
                   affinity=sorted(os.sched_getaffinity(0)), results=[measure(*args, True) for args in cases])
    (WORK / "samples.json").write_text(json.dumps(summary, indent=2)+"\n")


if __name__ == "__main__":
    main()
