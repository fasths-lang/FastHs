"""Native statistical kernels versus independent Python formulas on binary64 data."""
import ctypes as ct
import hashlib
import json
import math
import os
from pathlib import Path
import random
import struct
import subprocess
import tempfile
from bisect import bisect_left

ROOT = Path(__file__).resolve().parents[1]
SRC = ROOT/"native/statistics/kernels.c"
I = ct.c_int64
D = ct.c_double
SYMBOLS = {"reduce": 4, "normal": 6, "hist": 6, "median": 4}


def bits(x):
    return struct.unpack("q", struct.pack("d", x))[0]


def build(tmp, flags):
    path = tmp/("stats.dll" if os.name == "nt" else "stats.so")
    args = ["-shared", "-fPIC"] if os.name != "nt" else [
        "-shared", *["-Wl,/export:fhs_stats_"+k for k in SYMBOLS]]
    subprocess.run([os.environ.get("CLANG", "clang"), "-O2", "-Wall", "-Wextra", "-Werror",
                    "-fno-builtin", *flags, *args, SRC, "-o", path], cwd=tmp, check=True)
    lib = ct.CDLL(str(path))
    for name, arity in SYMBOLS.items():
        f = getattr(lib, "fhs_stats_"+name)
        f.argtypes = [I]*arity
        f.restype = I
        setattr(lib, name, f)
    return lib


def check_hist(lib, rng):
    for lo, hi, n in [(-4, 4, 64), (0, 1, 8), (1, 9, 4), (-1.9, 2.45, 63),
                      (0, 1, 7), (2, 3, 1), (-1e-14, 1e-13, 19), (2**40, 2**40+1, 32)]:
        step = (hi-lo)/n
        edges = [lo+i*step for i in range(n)] + [hi]
        values = [lo, hi, lo, hi]
        for z in edges[1:-1]:
            values += [math.nextafter(z, lo), z, math.nextafter(z, hi)]
        values += [rng.uniform(lo, hi) for _ in range(4096)]
        for tail in range(4):
            xs = values + [lo]*tail
            expected = [0]*n
            for z in xs:
                expected[max(0, bisect_left(edges, z)-1)] += 1
            x = (D*len(xs))(*xs)
            out = (I*(n+3))()
            out[0], out[-1] = 735, 991
            def hist():
                return lib.hist(ct.addressof(x), len(xs), bits(lo), bits(hi), n, ct.addressof(out)+8)
            assert hist() and out[2:-1] == expected, (lo, hi, n, tail, out[2:-1], expected)
            for bad in [math.nan, -math.inf, math.nextafter(hi, math.inf), math.nextafter(lo, -math.inf)]:
                x[1] = bad
                assert not hist()
            assert (out[0], out[-1]) == (735, 991)


def check_normal(lib, rng):
    total = 0
    for m, s in [(0, 1), (-3.7, 0.31), (127, 6.25), (0, 1e-30), (1e17, 1e18)]:
        xs = [m, m, m, m]+[m+s*rng.uniform(-7.9999, 7.9999) for _ in range(20000)]
        if m == 0 and s == 1:
            xs += [-8, 8, -1e-20, 1e-20]
        x = (D*len(xs))(*xs)
        for mode in range(3):
            out = (D*(len(xs)+2))()
            out[0], out[-1] = 95, 107
            done = lib.normal(ct.addressof(x), len(xs), bits(m), bits(s), mode, ct.addressof(out)+8)
            assert done in (0, len(xs))
            total += done
            for raw, y in zip(xs[:done], out[1:-1]):
                z = (raw-m)/s
                ref = (math.exp(-.5*z*z)/math.sqrt(2*math.pi)/s if mode == 0
                       else .5*math.erfc((-z if mode == 1 else z)/math.sqrt(2)))
                assert math.isclose(y, ref, rel_tol=6e-14), (raw, m, s, mode, y, ref)
                if mode and not z:
                    assert y == 0.5
            assert (out[0], out[-1]) == (95, 107)
        for bad in (math.nan, math.inf, m+20*s):
            x[5] = bad
            assert lib.normal(ct.addressof(x), len(xs), bits(m), bits(s), 0, ct.addressof(out)+8) <= 4
    print(total, "vector normal values checked (0 on scalar builds)")


def check_data(lib, rng):
    for n in [2, 3, 15, 16, 17, 255, 256, 257, 511, 512, 513, 4095, 4096, 4097, 8194, 65537]:
        for shift in [0, 1e12]:
            xs = [shift+rng.gauss(-2, 6) for _ in range(n)]
            ys = [.5*x+rng.gauss(0, 3) for x in xs]
            x, y = (D*n)(*xs), (D*n)(*ys)
            out = (D*5)()
            a, b = math.fsum(xs)/n, math.fsum(ys)/n
            dx, dy = [[v-u for v in col] for u, col in [(a, xs), (b, ys)]]
            def cov(p, q):
                return (math.fsum(i*j for i, j in zip(p, q))-math.fsum(p)*math.fsum(q)/n)/(n-1)
            ref = [a, b, cov(dx, dx), cov(dy, dy), cov(dx, dy)]
            assert lib.reduce(ct.addressof(x), ct.addressof(y), n, ct.addressof(out))
            for got, want in zip(out, ref):
                assert math.isclose(got, want, rel_tol=5e-13, abs_tol=1e-13), (n, got, want)
            assert list(x) == xs and list(y) == ys
        for vals in [xs, [rng.randrange(5) for _ in range(n)],
                     [int(i % max(1, n//1024) == 0) for i in range(n)], list(range(n, 0, -1))]:
            x = (D*n)(*vals)
            buf = (D*(n+2))()
            buf[0], buf[-1] = 11, 17
            rc = lib.median(ct.addressof(x), n, ct.addressof(buf)+8, ct.addressof(out))
            sorted_values = sorted(vals)
            expected = (sorted_values[(n-1)//2]+sorted_values[n//2])/2
            assert rc and out[0] == expected and list(x) == vals, (n, out[0], expected)
            assert (buf[0], buf[-1]) == (11, 17)
        x[-1] = math.nan
        assert not lib.reduce(ct.addressof(x), 0, n, ct.addressof(out))
        assert not lib.median(ct.addressof(x), n, ct.addressof(buf)+8, ct.addressof(out))


def main():
    with tempfile.TemporaryDirectory() as folder:
        tmp = Path(folder)
        for index, flags in enumerate([[], ["-march=native"]]):
            work = tmp/str(index)
            work.mkdir()
            lib = build(work, flags)
            rng = random.Random(394)
            check_hist(lib, rng)
            check_normal(lib, rng)
            check_data(lib, rng)
            if os.name == "nt":
                import _ctypes
                _ctypes.FreeLibrary(lib._handle)
            exe = work/("test.exe" if os.name == "nt" else "test")
            level = "-O2" if flags else "-O0"
            cmd = [ROOT/"bin/fhs", level, *flags, "--recursion-limit=4096", "--json",
                   ROOT/"tests/stats_batch.hs", SRC, "-o", exe]
            run = subprocess.run(cmd, cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                                 text=True, capture_output=True, timeout=120)
            if run.returncode:
                raise RuntimeError(run.stderr or run.stdout)
            report = json.loads(run.stdout)
            assert report["status"] == "proven"
            assert report["binary_sha256"] == hashlib.sha256(exe.read_bytes()).hexdigest()
            assert subprocess.check_output([exe], timeout=60).split() == [b"1"]
            print(level, flags, "native statistics OK")


if __name__ == "__main__":
    main()
