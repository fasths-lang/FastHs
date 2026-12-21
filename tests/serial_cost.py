"""Differential checks of guarded integer reductions and their scalar fallbacks."""
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

from list_fusion import EXT, FIXTURES, compile_source
from split_float import supports_v3

DRIVER = r"""
update :: [Int] -> [Int] -> Int -> Int -> [Int]
update dst src i end =
  if i == end then dst
  else update (primListPoke dst i (primPackedAt src i+3)) src (i+1) end

main :: IO ()
main = withRegion 8388608 $ do
  n <- readInt
  mode <- readInt
  let base = map (\i -> 1000000000000000003*i-77) [0..n+5]
      xs = if mode == 2 then reverse base else base
      ys = if mode == 0 then base else primListSlice base 1 (n+4)
      end = n+2
  printInt (single xs 2 end maxBound)
  printInt (combined xs ys 2 end minBound)
  printInt (weighted xs ys 2 end 19)
  printInt (serial xs 2 end 23)
  let shifted = primListSlice base 1 (n+1)
      changed = update shifted base 0 (n+1)
  printInt (primPackedAt changed n)
"""


def signed(x):
    return (x+2**63) % 2**64-2**63


def oracle(n, mode):
    def item(i):
        return signed(1000000000000000003*i-77)
    a, b, c, d = 2**63-1, -2**63, 19, 23
    for i in range(2, n+2):
        x = item(n+5-i if mode == 2 else i)
        y = item(i+(mode != 0))
        a -= x
        b += x ^ y
        c += 3*x+y
        d = signed(d*7+x)
    return [signed(a), signed(b), signed(c), d, -77+3*(n+1)]


def main():
    v3 = supports_v3()
    cases = [(n, m) for m in range(3)
             for n in (*range(25), 31, 32, 33, 2047, 2048, 2049, 2055, 4095, 4096, 4097, 32771)]
    expected = {case: oracle(*case) for case in cases}
    with tempfile.TemporaryDirectory() as folder:
        src = Path(folder)/"Main.hs"
        src.write_text((FIXTURES/"ok/stream_reduce.hs").read_text().split("main :: IO ()")[0]+DRIVER)
        exe = Path(folder)/("stream"+EXT)
        for mode in ("none", "bounds", "all"):
            flags = ["-O2", "--mir-passes="+mode] + (["-march=x86-64-v3"] if v3 else [])
            ir = compile_source(src, exe, flags)
            for name in ("single", "combined", "weighted", "serial", "update"):
                body = re.search(r"^define [^\n]*_Main_"+name+r"\(.*?^}", ir, re.M | re.S)[0]
                choose = mode != "none" and name not in ("serial", "update")
                if ("%slot_lanes_sum0" in body) != choose:
                    raise AssertionError(("incorrect guard", mode, name))
                if choose:
                    threshold = 4096 if name == "single" else 2048
                    if f"icmp ult i64 {threshold}," not in body or "getelementptr inbounds i64" not in body:
                        raise AssertionError(("missing stream selection", name))
            for (n, layout), want in expected.items():
                out = subprocess.check_output([exe], input=f"{n}\n{layout}\n".encode(), timeout=6)
                if list(map(int, out.split())) != want:
                    raise AssertionError((mode, n, layout, out, want))
            print(mode, len(cases), "stream, alias and dependent-loop cases passed")
            dump = shutil.which("llvm-objdump") or shutil.which("objdump")
            if dump and v3 and mode == "bounds":
                asm = subprocess.check_output([dump, "-d", exe], text=True, timeout=30)
                if not re.search(r"\bvp(?:add|sub)q\b[^\n]*ymm", asm):
                    raise AssertionError("no packed integer add/sub")
                print("native packed integer arithmetic confirmed")
            bad = FIXTURES/"rt/stream_reduce_short.hs"
            compile_source(bad, exe, flags)
            p = subprocess.run([exe], capture_output=True, text=True, timeout=6)
            if not p.returncode or p.stdout or bad.with_suffix(".err").read_text().strip() not in p.stderr:
                raise AssertionError((mode, p.returncode, p.stdout, p.stderr))


if __name__ == "__main__":
    main()
