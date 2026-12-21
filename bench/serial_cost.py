"""Measure the crossover between scalar, four-element and eight-element reductions."""
import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import platform
from statistics import median
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT/"bin"/("fhs"+EXT))).resolve()
DRIVER = r"""
repeatWork :: [Int] -> [Int] -> Int -> Int -> Int -> Int
repeatWork xs ys n k seed =
  if k == 0 then seed
  else repeatWork xs ys n (k-1) (weighted xs ys (andI seed 3) n (seed+k))

main :: IO ()
main = withRegion 67108864 $ do
  n <- readInt
  k <- readInt
  let xs = map (\i -> 13*i-7) [0..n]
      ys = primListSlice xs 1 n
  printInt (repeatWork xs ys n k 17)
"""


def expected(n, k):
    seed = 17
    for j in range(k, 0, -1):
        lo = seed & 3
        seed += j + (n-lo)*(26*(n-1+lo)-15)
    return (seed+2**63) % 2**64-2**63


def run(folder, samples, work, march):
    src = folder/"Main.hs"
    prefix = (ROOT/"tests/ok/stream_reduce.hs").read_text(encoding="utf8").split("main :: IO ()")[0]
    src.write_text(prefix+DRIVER, encoding="utf8")
    builds = {}
    for mode in ("none", "bounds"):
        exe = folder/(mode+EXT)
        flags = ["-O2", "--mir-passes="+mode, "-march="+march]
        r = subprocess.run([FHS, *flags, "--json", src, "-o", exe],
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=90)
        if r.returncode:
            raise RuntimeError((r.stdout[-700:], r.stderr[:500]))
        report = json.loads(r.stdout)
        if report["status"] != "proven" or report["binary_sha256"] != sha256(exe.read_bytes()).hexdigest():
            raise AssertionError("binary evidence mismatch")
        ir = exe.with_suffix(".ll").read_text()
        if ("%slot_lanes_sum0" in ir) != (mode == "bounds"):
            raise AssertionError("unmatched stream")
        builds[mode] = dict(flags=flags, binary_sha256=report["binary_sha256"],
                            bytes=exe.stat().st_size, ir_sha256=sha256(exe.with_suffix(".ll").read_bytes()).hexdigest())
    rows = []
    for n in (8, 15, 16, 19, 63, 255, 2047, 2048, 2052, 2055, 32771, 1048579):
        repeats = max(4, work//n)
        want = expected(n, repeats)
        raw = {mode: [] for mode in builds}
        for rep in range(samples+1):
            for mode in list(builds)[::1 if rep % 2 else -1]:
                begin = time.perf_counter_ns()
                result = subprocess.check_output([folder/(mode+EXT)], input=f"{n}\n{repeats}\n".encode(), timeout=30)
                elapsed = time.perf_counter_ns()-begin
                if int(result) != want:
                    raise AssertionError((mode, n, repeats, want, result))
                if rep:
                    raw[mode].append(elapsed)
        ratio = median(raw["bounds"])/median(raw["none"])
        print(n, repeats, round(ratio, 4))
        rows.append(dict(n=n, repeats=repeats, expected=want, ns=raw, ratio=ratio))
    return dict(compiler=sha256(FHS.read_bytes()).hexdigest(), source=sha256(src.read_bytes()).hexdigest(),
                platform=platform.platform(), builds=builds, samples=samples, work=work, rows=rows,
                scope="Whole process including initialization, overlapping read-only inputs, start in 0..3")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--work", type=int, default=16*1024*1024)
    parser.add_argument("--samples", type=int, default=9)
    parser.add_argument("--march", default="native")
    args = parser.parse_args()
    if args.work < 1 or args.samples < 1:
        parser.error("work and sample counts must be positive")
    with tempfile.TemporaryDirectory() as d:
        data = run(Path(d), args.samples, args.work, args.march)
    with args.out.open("x", encoding="utf8") as output:
        json.dump(data, output, indent=2)
        output.write("\n")
