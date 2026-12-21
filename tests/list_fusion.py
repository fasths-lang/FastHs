"""Compare strict list execution with fusion, observable errors, and an independent oracle."""
from hashlib import sha256
import json
import os
from pathlib import Path
import random
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
FIXTURES = ROOT / "tests"
DRIVER = r"""
total :: [Int] -> Int
total xs = sum (map plusOne (filter positive (map (\x -> x-1) xs)))

main :: IO ()
main = withRegion 16777216 $ do
  k <- readInt
  n <- readInt
  shape <- readInt
  let base = take n (drop 3 (map (\i -> rem (k+31*i) 43-19) [0..n+7]))
      xs = if shape == 0 then base else if shape == 1 then reverse base
           else if shape == 2 then 9:2:base else reverse (9:2:base)
  printInt (linear xs k)
  print (both xs)
  printInt (run plusOne xs)
  print (pair xs)
  print (back xs)
  print (mixed xs)
  printInt (total xs)
  print (escape xs == (map plusOne (filter positive xs),sum (map plusOne (filter positive xs))))
"""


def oracle(k, n, shape):
    def signed(x):
        return (x+2**63) % 2**64 - 2**63

    def rem(x):
        return x % 43 if x >= 0 else -((-x) % 43)

    xs = [rem(signed(k+31*i))-19 for i in range(3, n+3)]
    if shape >= 2:
        xs = [9, 2] + xs
    if shape & 1:
        xs.reverse()
    linear, diff, product, run, left, right = k, 10, 2, 7, 0, 0
    for x in xs:
        linear = signed(linear*7-(3*x+1))
        if x > 0:
            diff -= x+1
            product = signed(product*(x+1))
        if 0 < x+1 < 6:
            run = signed(5*run-(2*(x+1)+1))
        if x > 2:
            left = signed(10*left+x-1)
    for x in reversed(xs):
        if x > 1:
            right = signed(10*right+x-1)
    ys = [x+1 for x in xs if x >= 0]
    return [str(linear), f"({diff},{product})", str(run),
            f"({left},{sum(x-1 for x in xs if x > 2)})", f"({right},{sum(x-1 for x in xs if x > 1)})",
            f"({all(x < 7 for x in ys)},{len(ys)})", str(sum(x for x in xs if x > 1)), "True"]


def compile_source(path, exe, flags):
    result = subprocess.run([FHS, *flags, "--json", path, "-o", exe], cwd=exe.parent,
                            env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=90)
    if result.returncode:
        raise AssertionError((path, flags, result.stdout[:700], result.stderr[:700]))
    report = json.loads(result.stdout)
    if report["status"] != "proven" or report["binary_sha256"] != sha256(exe.read_bytes()).hexdigest():
        raise AssertionError(("missing executable evidence", path, flags))
    return exe.with_suffix(".ll").read_text(encoding="utf-8")


def check_ir(ir, fused):
    for name in ("linear", "both", "run", "pair", "back", "mixed", "total", "escape"):
        match = re.search(r"^define [^\n]*_Main_"+name+r"\(.*?^}", ir, re.M | re.S)
        if not match:
            raise AssertionError(("missing function", name))
        body = match[0]
        materializes = re.search(r"_FastPrelude_(map|filter)|@fh_list_alloc\(", body)
        if bool(materializes) != (not fused or name == "escape"):
            raise AssertionError(("unexpected allocation choice", name, body))
        if fused and name not in ("escape", "total"):
            folds = re.findall(r"_FastPrelude_listFold([lr])\(", body)
            if folds != ["r" if name == "back" else "l"]:
                raise AssertionError(("unexpected fold count or direction", name, folds))


def main():
    rng = random.Random(8131)
    cases = [(k, n, shape) for k in (-2**63, -21, 7, 2**63-1)
             for n in (0, 1, 2, 7, 16, 65) for shape in range(4)]
    cases += [(rng.randrange(-2**63, 2**63), rng.randrange(300), rng.randrange(4)) for _ in range(32)]
    traps = sorted((FIXTURES/"rt").glob("fusion_*.hs")) + [FIXTURES/"rt/list_pipeline_order.hs"]
    with tempfile.TemporaryDirectory() as d:
        tmp = Path(d)
        exe = tmp / ("lists"+EXT)
        source = tmp / "Main.hs"
        defs = (FIXTURES/"ok/list_pipeline.hs").read_text(encoding="utf-8").split("main :: IO ()")[0]
        source.write_text(defs + DRIVER, encoding="utf-8")
        for flags in (["-O0", "--mir-passes=none", "--no-list-fusion"], ["-O2", "--no-list-fusion"], ["-O2"]):
            ir = compile_source(source, exe, flags)
            check_ir(ir, "--no-list-fusion" not in flags)
            for case in cases:
                inputs = "".join(f"{x}\n" for x in case)
                got = subprocess.check_output([exe], input=inputs, text=True, timeout=5).splitlines()
                if got != oracle(*case):
                    raise AssertionError((flags, case, got, oracle(*case)))
            for name in ("list_snapshots", "list_pipeline"):
                src = FIXTURES / "ok" / (name+".hs")
                compile_source(src, exe, flags)
                got = subprocess.check_output([exe], text=True, timeout=5)
                if got != src.with_suffix(".out").read_text(encoding="utf-8"):
                    raise AssertionError((name, flags, got))
            for src in traps:
                compile_source(src, exe, flags)
                p = subprocess.run([exe], capture_output=True, text=True, timeout=5)
                error = src.with_suffix(".err").read_text(encoding="utf-8").strip()
                if not p.returncode or error not in p.stderr or p.stdout:
                    raise AssertionError((src.name, flags, error, p.returncode, p.stdout, p.stderr))
            print(*flags, len(cases), "list differentials, 2 output fixtures,", len(traps), "ordered traps passed")


if __name__ == "__main__":
    main()
