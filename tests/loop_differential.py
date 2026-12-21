"""Exercise integer and binary32 loops on inputs independent of the timing suite."""
from hashlib import sha256
import json
import os
from pathlib import Path
from random import Random
import re
import struct
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT/"bin"/("fhs"+EXT))).resolve()
SOURCE = r"""module Main where
import qualified Data.Vector as V

residue :: Int -> Int
residue x = rem (13*x+7) 17

reduce :: Int -> Int -> Int -> Int
reduce lo hi seed = foldl (-) seed (map (\x -> x*x-2) (filter (\x -> x < 13) (map residue [lo..hi])))

upper :: [Int] -> Int -> Int -> Int -> Int
upper xs k lo hi =
  if lo == hi then lo
  else let m = lo + quot (hi-lo) 2
       in if primPackedAt xs m <= k then upper xs k (m+1) hi else upper xs k lo m

total :: Int -> Int -> Float -> Float
total i n s = if i == n then s else total (i+1) n (s+fromIntegral i)

main :: IO ()
main = withRegion 4194304 $ do
  args <- getArgs
  let lo = read (strToChars (head args)) :: Int
      n = read (strToChars (args !! 1)) :: Int
      key = read (strToChars (args !! 2)) :: Int
      xs = V.toList (V.generate (n+5) (\i -> rem (i*i+7*i+3) 31))
  print (reduce lo (lo+n-1) (minBound+3))
  print (upper xs key 2 (n+2))
  print (upper (reverse xs) key 2 (n+2))
  print (f32ToBits (total lo (lo+n) 0.25))
"""


def signed(n):
    return (n+2**63) % 2**64 - 2**63


def f32(n):
    return struct.unpack("<f", struct.pack("<f", n))[0]


def oracle(lo, n, key):
    seed, value = 3-2**63, .25
    for i in range(lo, lo+n):
        a = signed(13*i+7)
        r = a % 17 if a >= 0 else -((-a) % 17)
        if r < 13:
            seed = signed(seed-(r*r-2))
        value = f32(value+f32(i))
    xs = [(i*i+7*i+3) % 31 for i in range(n+5)]

    # No sortedness assumption. Even the exact probes are observable.
    def probe(a):
        left, right = 2, n+2
        while left < right:
            mid = (left+right)//2
            if a[mid] <= key:
                left = mid+1
            else:
                right = mid
        return left

    return [seed, probe(xs), probe(xs[::-1]), struct.unpack("<I", struct.pack("<f", value))[0]]


def main():
    rng = Random(831)
    cases = [(lo, n, rng.randrange(-1, 32))
             for lo in (-103, 0, 2**24-4, 2**31-34, 2**31, 2**32+9, (2**63-8)//13-30)
             for n in (0, 1, 16, 33, 34, 35, 51, 67, 1025)]
    cases += [(rng.randrange(-100, 1000000), rng.randrange(300), rng.randrange(-1, 32))
              for _ in range(64)]
    expected = [oracle(*args) for args in cases]
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)/"Loops.hs"
        src.write_text(SOURCE, encoding="utf-8")
        exe = Path(tmp)/("loops"+EXT)
        for opt in ("-O0", "-O2"):
            flags = [opt, "--recursion-limit=4096"] + (["--mir-passes=none"] if opt == "-O0" else [])
            p = subprocess.run([FHS, *flags, "--json", src, "-o", exe], cwd=tmp, timeout=60,
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), stdout=subprocess.PIPE)
            report = json.loads(p.stdout)
            if (p.returncode or report["status"] != "proven"
                    or report["binary_sha256"] != sha256(exe.read_bytes()).hexdigest()):
                raise AssertionError(("missing executable evidence", report.get("reason")))
            ir = exe.with_suffix(".ll").read_text(encoding="utf-8")
            for marker in ("%slot_alg_total", r"call i64 @fh_try_partition\(", "icmp ule i64 .*, 2147483647"):
                if bool(re.search(marker, ir)) != (opt == "-O2"):
                    raise AssertionError(("unexpected loop selection", opt, marker))
            for args, want in zip(cases, expected):
                raw = subprocess.check_output([exe, *map(str, args)], timeout=5)
                got = list(map(int, raw.split()))
                got[-1] &= 0xffffffff
                if got != want:
                    raise AssertionError((opt, args, got, want))
            print(opt, len(cases), "loop differential cases passed")


if __name__ == "__main__":
    main()
