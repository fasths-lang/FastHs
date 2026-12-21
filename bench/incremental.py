"""Measure an open session, including input validation and LLVM emission.

Linux only for the changing Clang wrapper. No shared cache or installed
toolchain is modified.
"""
from hashlib import sha256
import json
import os
from pathlib import Path
import random
import re
import shutil
import statistics
import struct
import subprocess
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/incremental"
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
FHS = ROOT/"bin/fhs"


class Session:
    def __init__(self, args, env=ENV):
        self.p = subprocess.Popen([FHS, "--incremental", *args], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE, env=env)
        self.deadline = threading.Timer(90, self.p.kill)

    def __enter__(self):
        self.deadline.start()
        return self

    def build(self):
        self.p.stdin.write(b"build\n")
        self.p.stdin.flush()
        msg = self.p.stdout.readline().decode().strip()
        if not msg.startswith("built "):
            raise RuntimeError(msg)
        return msg

    def __exit__(self, *exc):
        try:
            self.p.stdin.close()
            if self.p.wait(timeout=10) and not exc[0]:
                raise RuntimeError(self.p.returncode)
        finally:
            self.deadline.cancel()
            self.p.stdout.close()


def relink(d):
    src, foreign, driver, exe = d/"ffi.hs", d/"extra.c", d/"driver", d/"program"
    src.write_text('module Main where\nforeign import ccall "extra" extra :: Int -> IO Int\n'
                   'main :: IO ()\nmain = extra 2 >>= printInt\n')
    cc = str(Path(shutil.which(os.getenv("CLANG", "clang"))).resolve())
    args = ["-O2", src, foreign, "-o", exe]
    for target in (["-march=x86-64"], ["-march=x86-64-v3"]) if os.uname().machine == "x86_64" else ([],):
        # Intercept -march to test forwarding without requiring AVX2 on the host.
        with Session([*target, *args], dict(ENV, CLANG=str(driver))) as s:
            for i, (version, add) in enumerate(((2, 1), (3, 1), (3, 5))):
                foreign.write_text(f"long long extra(long long n){{return VERSION*n+{add};}}\n")
                log = d/"compiled.txt"
                log.write_text("")
                driver.write_text("#!/usr/bin/env python3\nimport os, sys\n"
                                  f"target={target!r}\n"
                                  # Only the app and foreign modules use the requested target.
                                  "if '-c' in sys.argv:\n"
                                  "    obj = sys.argv[sys.argv.index('-o')+1]\n"
                                  "    if obj in ('app.o', 'extra0.o'):\n"
                                  "        assert all(a in sys.argv for a in target)\n"
                                  f"        with open({str(log)!r}, 'a') as f: print(obj, file=f)\n"
                                  f"os.execv({cc!r}, [{cc!r}, '-DVERSION={version}']+"
                                  "[x for x in sys.argv[1:] if x not in target])\n")
                driver.chmod(0o755)
                msg = s.build()
                assert sorted(log.read_text().splitlines()) == ["app.o", "extra0.o"]
                assert msg.endswith("mir=hit" if i else "mir=miss"), msg
                assert int(subprocess.check_output([exe])) == 2*version+add


def measure(d):
    leaf, root, ir, fresh = d/"amount.h", d/"Main.hs", d/"session.ll", d/"fresh.ll"
    for i in range(9):
        previous = ("import Part"+str(i-1)+"\n") if i else '#include "amount.h"\n'
        value = f"f{i-1} (x+{i})" if i else "x+AMOUNT"
        (d/f"Part{i}.hs").write_text(f"module Part{i} where\n{previous}f{i} :: Int -> Int\nf{i} x = {value}\n")
    root.write_text("{-# LANGUAGE CPP #-}\nmodule Main where\nimport Part8\nmain :: IO ()\nmain = printInt (f8 OFFSET)\n")
    rng = random.Random(419)
    result = {"cold": [], "leaf": [], "hot": []}
    for offset in (30, 33):
        args = ["-O2", f"-DOFFSET={offset}", root]
        with Session(["-S", *args, "-o", ir]) as s:
            for i in range(11 if offset == 30 else 1):
                leaf.write_text(f"#define AMOUNT {10+i}\n")
                order = ["cold", "leaf"]
                rng.shuffle(order)
                for mode in [*order, "hot"]:
                    start = time.perf_counter_ns()
                    if mode == "cold":
                        subprocess.run([FHS, "-S", *args, "-o", fresh], env=ENV, check=True)
                    else:
                        msg = s.build()
                        expected = "11 mir=hit" if mode == "hot" else ("10 mir=miss" if i else "0 mir=miss")
                        assert msg == "built modules=11 reused="+expected, msg
                    ms = (time.perf_counter_ns()-start)/1e6
                    if i > 1:
                        result[mode].append(ms)
                    if mode == "hot" or mode == order[-1]:
                        assert ir.read_bytes() == fresh.read_bytes()
            if offset == 30:
                for i in range(11, 35):
                    leaf.write_text(f"#define AMOUNT {10+i}\n")
                    msg = s.build()
                    expected = 0 if i % 16 == 0 else 10
                    assert msg == f"built modules=11 reused={expected} mir=miss", msg
            subprocess.run([FHS, *args, "-o", d/"normal"], check=True, env=ENV)
            assert int(subprocess.check_output([d/"normal"])) == offset + 36 + 10 + i
    return result


def specialization(d):
    """Exercise a higher-order import at two concrete types across an edit."""
    module, source = d/"Across.hs", d/"Client.hs"
    ir, fresh, app = d/"client-session.ll", d/"client-clean.ll", d/"client"
    source.write_text("""module Main where
import Across
bump :: Int -> Int
bump x = x + 3
scale :: Double -> Double
scale x = x * 0.5
main :: IO ()
main = do
  n <- readInt
  printInt (applyN bump n)
  printInt (f64ToBits (applyN scale (fromIntegral n)))
""")
    records = []
    with Session(["-S", "-O2", source, "-o", ir]) as session:
        for count in (2, 3, 2):
            expr = "x"
            for _ in range(count):
                expr = "f (" + expr + ")"
            module.write_text("module Across where\napplyN :: (a -> a) -> a -> a\napplyN f x = "+expr+"\n")
            msg = session.build()
            if not msg.endswith("mir=miss"):
                raise ValueError("edited import reused stale MIR")
            subprocess.run([FHS, "-O2", "-S", source, "-o", fresh], env=ENV, check=True, timeout=60)
            if ir.read_bytes() != fresh.read_bytes() or not session.build().endswith("mir=hit") or \
                    ir.read_bytes() != fresh.read_bytes():
                raise ValueError("cross-module cached IR differs from clean output")
            mir = subprocess.check_output([FHS, "-O2", "--dump-mir", source], env=ENV, text=True, timeout=60)
            for name, ty in (("bump", "i64"), ("scale", "f64")):
                if not re.search(rf"fn \w+_Main_{name}\(\w+:{ty}@param_val\) -> {ty} ", mir) or \
                        len(re.findall(rf"call \w+_Main_{name}\(", mir)) != count:
                    raise ValueError("missing specialized direct calls for "+name)
            evidence = json.loads(subprocess.check_output(
                [FHS, "-O2", "--json", source, "-o", app], env=ENV, timeout=60))
            digest = sha256(fresh.read_bytes()).hexdigest()
            if evidence["status"] != "proven" or evidence["ir_sha256"] != digest or \
                    evidence["binary_sha256"] != sha256(app.read_bytes()).hexdigest():
                raise ValueError("cross-module build evidence mismatch")
            values = [-(1 << 63), -31, 0, 7, (1 << 63)-1]
            for value in values:
                inc = (value + 3*count + (1 << 63)) % (1 << 64) - (1 << 63)
                bits, = struct.unpack("=q", struct.pack("=d", float(value)*(0.5**count)))
                actual = subprocess.check_output([app], input=f"{value}\n".encode(), timeout=5)
                if actual != f"{inc}\n{bits}\n".encode():
                    raise ValueError((value, actual))
            records.append(dict(calls_per_type=count, ir_sha256=digest, values=values))
    if records[0] != records[2] or records[0]["ir_sha256"] == records[1]["ir_sha256"]:
        raise ValueError("restoring an imported function did not restore the original IR")
    return records


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=WORK) as name:
        relink(Path(name))
        result = measure(Path(name))
        cross = specialization(Path(name))
    for mode, values in result.items():
        print(mode, statistics.median(values))
    (WORK/"samples.json").write_text(json.dumps(result, indent=2)+"\n")
    (WORK/"specialization.json").write_text(json.dumps(cross, indent=2)+"\n")


if __name__ == "__main__":
    main()
