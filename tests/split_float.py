"""Check the exact strict and four-accumulator trees, including the native SIMD path."""
from hashlib import sha256
import json
import os
from pathlib import Path
import platform
import re
import shutil
import struct
import subprocess
import tempfile

from ordered_float import EXT, FHS, ROOT, SOURCE, bits, oracle


EXTRA = """
single :: Int -> Int -> Float -> Float
single i n s = if i == n then s else single (i+1) n (s+fromIntegral i)

series :: Int -> Int -> Double -> Double
series i n s = if i == n then s else series (i+1) n (s+fromIntegral i)

negZero :: Int -> Int -> Double -> Double -> Double
negZero i n s x = if i == n then s else negZero (i+1) n (s+x) x

dependent :: Int -> Int -> Double -> Double
dependent i n s = if i == n then s else dependent (i+1) n (s+(s+fromIntegral i))

"""

INPUT = SOURCE.replace("main :: IO ()", EXTRA+"main :: IO ()") + """
  printInt (f32ToBits (single 0 n 16777216.0))
  printInt (f64ToBits (series 0 n 9007199254740992.0))
  let nz = f64FromBits minBound
  printInt (f64ToBits (negZero 0 n nz nz))
  printInt (f64ToBits (dependent 0 n 1.0))
  printInt (f64ToBits (series (maxBound-n) maxBound 0.0))
  printInt (f64ToBits (series minBound (minBound+n) 0.0))
"""


def f32(x):
    return struct.unpack("=f", struct.pack("=f", x))[0]


def reduce_terms(n, term, seed, split, rounded=float):
    start = 0
    if split and n >= 8:
        acc = [seed, -0.0, -0.0, -0.0]
        start = n-n % 4
        for i in range(start):
            acc[i % 4] = rounded(acc[i % 4] + term(i))
        seed = rounded(rounded(acc[0]+acc[1])+rounded(acc[2]+acc[3]))
    for i in range(start, n):
        seed = rounded(seed+term(i))
    return seed


def expected(n, split):
    result = oracle(n) if n else [0]*7
    if split and n:
        step = 1.0/n
        def midpoint(j):
            t = (float(j)+0.5)*step
            return 4.0/(1.0+t*t)
        result[0] = bits(reduce_terms(n, midpoint, 0.0, split))
    s = 1.0
    for i in range(n):
        s = s+(s+float(i))
    small = reduce_terms(n, f32, float(2**24), split, f32)
    return result + [struct.unpack("=I", struct.pack("=f", small))[0],
                     bits(reduce_terms(n, float, float(2**53), split)), -2**63, bits(s),
                     bits(reduce_terms(n, lambda j: float(2**63-1-n+j), 0.0, split)),
                     bits(reduce_terms(n, lambda j: float(-2**63+j), 0.0, split))]


def supports_v3():
    if platform.machine().lower() not in ("x86_64", "amd64"):
        return False
    if os.name == "nt":
        import ctypes
        return bool(ctypes.windll.kernel32.IsProcessorFeaturePresent(40))
    if Path("/proc/cpuinfo").exists():
        return {"avx2", "bmi1", "bmi2", "fma", "f16c", "movbe"} <= set(Path("/proc/cpuinfo").read_text().split())
    return False


def main():
    v3 = supports_v3()
    lengths = list(range(20))+[31, 32, 33, 63, 64, 65, 255, 256, 257, 1025, 65537]
    if expected(16, True) == expected(16, False):
        raise AssertionError("rounding witness lost")
    with tempfile.TemporaryDirectory() as folder:
        src = Path(folder)/"Float.hs"
        src.write_text(INPUT, encoding="utf-8")
        exe = src.with_name("float"+EXT)
        for flags, split in ((["-O0", "--reassociate-fp"], False),
                             (["-O2", "--mir-passes=none", "--reassociate-fp"], False),
                             (["-O2", "--mir-passes=all"], False),
                             (["-O2"], False), (["-O2", "--reassociate-fp"], True)):
            arch = ["-march=x86-64-v3"] if v3 else []
            p = subprocess.run([FHS, *flags, *arch, "--json", src, "-o", exe], cwd=folder,
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=90)
            if p.returncode:
                raise AssertionError((flags, p.stdout[-700:], p.stderr[:500]))
            report = json.loads(p.stdout)
            if report["status"] != "proven" or report["binary_sha256"] != sha256(exe.read_bytes()).hexdigest():
                raise AssertionError("executable evidence mismatch")
            ir = exe.with_suffix(".ll").read_text(encoding="utf-8")
            if re.search(r"\bf(?:add|sub|mul|div) (?:fast|reassoc|contract)\b", ir):
                raise AssertionError("unrestricted floating flags")
            if ir.count("%slot_splitfp_sum3 = alloca") != (5 if split else 0):
                raise AssertionError(("split selection", flags, ir.count("%slot_splitfp_sum3 = alloca")))
            for n in lengths:
                got = list(map(int, subprocess.check_output([exe], input=f"{n}\n".encode(), timeout=8).split()))
                if got != expected(n, split):
                    raise AssertionError((flags, n, got, expected(n, split)))
            print(*flags, *arch, len(lengths), "floating cases passed")
            if split:
                dump = shutil.which("llvm-objdump") or shutil.which("objdump")
                if dump and v3:
                    asm = subprocess.check_output([dump, "-d", exe], text=True, timeout=30)
                    if not all(re.search(r"\b"+op+r"\b", asm) for op in ("vaddpd", "vmulpd", "vdivpd")):
                        raise AssertionError("missing packed midpoint arithmetic")
                    print("native midpoint SIMD confirmed in", report["binary_sha256"])
                else:
                    print("v3 disassembly unavailable on this host")


if __name__ == "__main__":
    main()
