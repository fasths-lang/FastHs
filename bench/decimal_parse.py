"""Check IEEE rounding bits and the modulo-2^64 stdin reader. Time the same C ABI."""
import argparse
from decimal import Decimal, localcontext
import json
import os
from pathlib import Path
import random
import statistics
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/decimal"
BASE = "1bade48b49e2d17deae2e37a4949c5ac53f60c23"


def build(root, name, flags=()):
    exe = WORK/name
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-fno-builtin", *flags,
                    ROOT/"bench/c/decimal_parse.c", root/"rt/fastrt.c", "-o", exe], check=True)
    return exe


def decimals():
    rng = random.Random(181)
    yield from ["-0", "+0.000", "1", "-1e-99999999999999999999", "1e99999999999999999999",
                "-Infinity", "+Infinity", "NaN", "16777217", "-9007199254740993",
                "1.7976931348623157e308", "1.17549435e-38", "5e-324", "2.2250738585072014e-308"]
    with localcontext() as ctx:
        ctx.prec = 1200
        for precision, lo, hi in [(24, -126, 127), (53, -1022, 1023)]:
            for e in (lo, lo+1, -2, 0, 32, hi):
                for m in [0, 1, (1 << (precision-1))-1, (1 << (precision-1)), (1 << precision)-1]:
                    mid = (2*m+1) * Decimal(2)**(e-precision)
                    for delta in [-1, 0, 1]:
                        yield str(mid + delta*Decimal("1e-1080"))
    # Cover all normalized decimal cache entries, including the cutoff
    # to the exact path on both sides. Compare both widths to strtof/strtod.
    for power in range(-353, 321):
        for digits in (1, 8, 9, 16, 17, 18, 19, 20):
            yield f"{rng.randrange(10**(digits-1), 10**digits)}e{power:+}"
    for n in (7, 8, 9, 15, 16, 17, 18, 19):
        for at in range(n):
            digits = "0"*at + "9" + "0"*(n-at-1)
            yield f"-0.{digits}E+30"
            yield f"1.{digits}e-30"
    # Exact integer ties, both parities and a significand carry.
    for bits in (24, 53):
        for shift in range(6):
            for significand in (2**(bits-1), 2**(bits-1)+1, 2**bits-1):
                midpoint = (2*significand+1) << shift
                for delta in (-1, 0, 1):
                    yield str(midpoint+delta)
    for length in range(1, 20):
        for shift in range(-20, 20):
            for _ in range(4):
                yield f"-{rng.randrange(10**(length-1), 10**length)}e{shift}"
    for _ in range(20000):
        yield f"{rng.randrange(10**rng.randint(1, 17))}.{rng.randint(1, 999)}e{rng.randint(-13, 5)}"


def integers(long):
    rng = random.Random(711)
    xs = ["-9223372036854775808", "+9223372036854775807", "18446744073709551616",
          "-18446744073709551617", "0", "-0", "+" + "9"*256]
    # Every starting offset of a word at a refill boundary is exercised.
    xs += ["-" + "7"*i for i in range(8171, 8205)]
    xs += [str(rng.randrange(-(10**long), 10**long)) for _ in range(400000)]
    h = 0
    for x in xs:
        for i in range(0, len(x.lstrip("+-")), 18):
            part = x.lstrip("+-")[i:i+18]
            if not i:
                a = 0
            a = (a*10**len(part)+int(part)) & ((1 << 64)-1)
        h = (h*33 + (-a if x.startswith("-") else a)) & ((1 << 64)-1)
    return len(xs), "\t".join(xs).encode(), h


def run(exe, mode, n, data):
    out = subprocess.check_output([exe, mode, str(n)], input=data, timeout=90)
    h, ns = map(int, out.split())
    return h, ns/1e6


def main(args):
    WORK.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=WORK) as temp:
        archive = subprocess.check_output(["git", "archive", BASE, "rt"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", temp], input=archive, check=True)
        builds = {"base": build(Path(temp), "base"), "new": build(ROOT, "new")}
    check = list(builds.values())
    if args.sanitize:
        check.append(build(ROOT, "asan", ["-fsanitize=address,undefined", "-fno-sanitize-recover=all"]))
    valid = list(decimals())
    invalid = ["", "-.", "0.", "1e", "--5", "3e+", "1,2", "Na", "Infinity!", " 2", "2 ",
               ".", "1.e5", ".5", "1e-", "1e2e3", "1.12345678.9", "1.1234567891234567E+", "1.2E-4!"]
    for i in range(16):
        for char in "/:a":
            invalid.append("1." + "0"*i + char + "0"*(15-i))
    for mode, xs in (("valid", valid), ("errors", invalid)):
        data = ("\n".join(xs)+"\n").encode()
        hashes = [run(exe, mode, len(xs), data)[0] for exe in check]
        if len(set(hashes)) != 1:
            raise ValueError((mode, hashes))
        print(len(xs), mode, "OK", flush=True)
    results = {}
    rng = random.Random(419)
    for name in ("float", "int4", "int18"):
        if name == "float":
            n = 40000
            data = "".join(f"{i*111}.{i*17 % 1000:03}\n" for i in range(n)).encode()
            expected = run(builds["new"], "valid", n, data)[0]
        else:
            n, data, expected = integers(int(name[3:]))
        samples = {k: [] for k in builds}
        for i in range(args.runs+1):
            order = list(builds)
            rng.shuffle(order)
            for k in order:
                h, ms = run(builds[k], name, n, data)
                if h != expected:
                    raise ValueError((name, k, h, expected))
                if i:
                    samples[k].append(ms)
        if args.sanitize and run(check[-1], name, n, data)[0] != expected:
            raise ValueError("sanitizer mismatch")
        results[name] = dict(ms=samples, n=n, checksum=expected)
        print(name, {k: statistics.median(v) for k, v in samples.items()}, flush=True)
        (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=7)
    parser.add_argument("--sanitize", action="store_true")
    main(parser.parse_args())
