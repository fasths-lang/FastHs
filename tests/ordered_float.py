"""Check ordered floating reductions against independent scalar binary64 results."""
import json
import os
from pathlib import Path
import platform
import struct
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT/"bin"/("fhs"+EXT))).resolve()
SOURCE = """module Main where
integrate :: Int -> Double
integrate n =
  let step = 1/fromIntegral n :: Double
      go i total = if i == n then total
                   else let t = (fromIntegral i+0.5)*step in go (i+1) (total+4/(1+t*t))
  in go 0 0.0

cycleSum :: Int -> Double
cycleSum n =
  let go i total =
        if i == n then total
        else let j = andI i 3
                 x = if j == 0 then 1.0e20 else if j == 2 then -1.0e20 else 1.0
             in go (i+1) (total+x)
  in go 0 0.0

repeatSum :: Int -> Double -> Double
repeatSum n x =
  let go i s = if i == n then s else go (i+1) (s+x)
  in go 0 0.0

main :: IO ()
main = withRegion 4096 $ do
  n <- readInt
  printInt (f64ToBits (integrate n))
  printInt (f64ToBits (cycleSum n))
  printInt (f64ToBits (repeatSum n (f64FromBits 1)))
  printInt (f64ToBits (repeatSum n (f64FromBits 9218868437227405311)))
  printInt (f64ToBits (repeatSum n (f64FromBits 9218868437227405312)))
  printInt (if isNaN (repeatSum n (f64FromBits 9221120237041090561)) then 1 else 0)
  printInt (f64ToBits (repeatSum n (f64FromBits 1 * 0.5)))
"""


def bits(x):
    return struct.unpack("=q", struct.pack("=d", x))[0]


def oracle(n):
    step = 1.0/n
    integral, cycle = 0.0, 0.0
    for i in range(n):
        t = (i+0.5)*step
        integral += 4.0/(1.0+t*t)
        cycle += (1e20, 1.0, -1e20, 1.0)[i & 3]
    # n copies of the smallest subnormal sum exactly here. Adding the
    # largest finite number twice overflows. NaN payloads are unspecified.
    infinity = bits(float("inf"))
    return [bits(integral), bits(cycle), n, infinity-1 if n == 1 else infinity, infinity, 1, 0]


def main():
    if platform.machine().lower() not in ("x86_64", "amd64"):
        print("ordered AVX2 target requires x86-64")
        return
    # Only execute the v3 program when the host can run it.
    if os.name == "nt":
        import ctypes
        avx2 = bool(ctypes.windll.kernel32.IsProcessorFeaturePresent(40))
    elif Path("/proc/cpuinfo").exists():
        flags = set(Path("/proc/cpuinfo").read_text().split())
        avx2 = {"avx2","bmi1","bmi2","fma","f16c","movbe"} <= flags
    else:
        avx2 = False
    with tempfile.TemporaryDirectory() as name:
        tmp = Path(name)
        src = tmp/"Ordered.hs"
        src.write_text(SOURCE, encoding="utf-8")
        for opt, arch in [("-O0", "x86-64"), ("-O2", "x86-64-v3")]:
            exe = tmp/("ordered"+EXT)
            report = json.loads(subprocess.check_output(
                [FHS, opt, "-march="+arch, "--json", src, "-o", exe],
                cwd=tmp, env=dict(os.environ, FASTHS_DIR=str(ROOT))))
            flags = report["native_stack"]["options"]["app"]
            if (("-force-ordered-reductions" in flags) != (opt == "-O2")
                    or any(f in flags for f in ("-ffast-math", "-fassociative-math"))):
                raise AssertionError(flags)
            if opt == "-O2" and not avx2:
                print("compiled only, v3 execution unavailable")
                continue
            for n in (1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 255, 256, 257, 65537):
                found = subprocess.check_output([exe], input=f"{n}\n".encode(), timeout=8)
                if list(map(int, found.split())) != oracle(n):
                    raise AssertionError((opt, n, found, oracle(n)))
            print(opt, arch, "17 ordered FP64 cases passed")


if __name__ == "__main__":
    main()
