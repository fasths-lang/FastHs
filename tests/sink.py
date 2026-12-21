"""Control-flow regressions and an opt-in branch benchmark."""
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import time
import unittest

from binary_ops import ENV, EXT, FHS

PROGRAM = """module Main where
step :: Int -> Int
step x = xorI (x * 1297998271 + 47) (shrI x 13)
mix :: Int -> Int
mix x = step (step (step (step (step (step (step (step x)))))))
choose :: Int -> Int -> Int
choose mask n =
  let x = mix n
      y = x + 19
  in if andI n mask == 0 then y + x else n

both :: Int -> Int
both n = let x = mix n in if n == 2 then x else x+3
cond :: Int -> Int
cond n = let x = mix n in if x == 0 then 7 else x
partial :: Int -> Int
partial n = let x = quot 100 n in if n == 0 then 9 else x
recur :: Int -> Int
recur n = if n == 0 then 1 else recur (n-1)
guarded :: Int -> Int
guarded n = let x = recur n in if n == 0 then 7 else x
main :: IO ()
main = do
  count <- readInt
  mask <- readInt
  let loop n a = if n == 0 then a else loop (n-1) (a + choose mask n)
  if count < 0 then printInt (partial mask)
    else if count == 0 then printInt (both mask + cond mask + guarded mask)
    else printInt (loop count 0)
"""


def build(folder, mode):
    src = Path(folder) / "Main.hs"
    src.write_text(PROGRAM)
    exe = src.with_name(mode + EXT)
    flags = [] if mode == "default" else ["--mir-passes=" + mode]
    mir = subprocess.check_output([FHS, "-O2", *flags, "--dump-mir", src, "-o", exe],
                                  env=ENV, text=True, timeout=60)
    return exe, mir


def run(exe, n, mask):
    return subprocess.check_output([exe], input=f"{n} {mask}\n".encode(), timeout=20)


class Sink(unittest.TestCase):
    def test_switch_and_barriers(self):
        source = """module Main where
data Key = A | B | C
choose :: Key -> Int -> Int
choose key x = let a = xorI x 42 in case key of
  A -> a
  B -> 2
  C -> 3
stop :: Int -> Int
stop x = if x == 0 then panic "strict failure" else x
main :: IO ()
main = do
  n <- readInt
  let a = stop n
  printInt n
  if n == 0 then printInt 9 else printInt (choose (if a > 0 then A else C) a)
"""
        with tempfile.TemporaryDirectory() as folder:
            src = Path(folder) / "Main.hs"
            src.write_text(source)
            for mode in ("none", "sink", "all"):
                exe = src.with_name(mode + EXT)
                mir = subprocess.check_output([FHS, "-O2", "--mir-passes=" + mode,
                                               "--dump-mir", src, "-o", exe], env=ENV, text=True)
                body = mir.split("_Main_choose(", 1)[1].split("\n}", 1)[0]
                self.assertEqual(body.index("switch ") < body.index("prim[fast.xorI]"), mode != "none")
                for n, expected in [(7, 45), (-2, 3)]:
                    self.assertEqual(run(exe, n, 0).split(), [str(n).encode(), str(expected).encode()])
                failure = subprocess.run([exe], input=b"0\n", capture_output=True, timeout=5)
                self.assertNotEqual(failure.returncode, 0)
                self.assertIn(b"strict failure", failure.stderr)
                self.assertEqual(failure.stdout, b"")

    def test_position_and_strictness(self):
        with tempfile.TemporaryDirectory() as tmp:
            base, before = build(tmp, "none")
            for mode in ("sink", "default"):
                exe, after = build(tmp, mode)

                def moved(mir, name, call):
                    body = mir.split("_Main_" + name + "(", 1)[1].split("\n}", 1)[0]
                    return body.index("if ") < body.index(call)

                self.assertFalse(moved(before, "choose", "_Main_mix"))
                self.assertTrue(moved(after, "choose", "_Main_mix"))
                for name in ("both", "cond"):
                    self.assertFalse(moved(after, name, "_Main_mix"))
                self.assertFalse(moved(after, "partial", "prim[quot]"))
                self.assertFalse(moved(after, "guarded", "_Main_recur"))
                for n in (0, 10000):
                    for mask in (0, 2, 63):
                        self.assertEqual(run(base, n, mask), run(exe, n, mask))
                failure = subprocess.run([exe], input=b"-1 0\n", capture_output=True, timeout=5)
                self.assertNotEqual(failure.returncode, 0)
                self.assertIn(b"zero", failure.stderr)


def bench():
    with tempfile.TemporaryDirectory() as tmp:
        apps = [build(tmp, m)[0] for m in ("none", "sink")]
        for mask in (255, 0):
            times = [[], []]
            expected = run(apps[0], 12000000, mask)
            for i in range(10):
                for j in (i % 2, 1 - i % 2):
                    start = time.perf_counter_ns()
                    result = run(apps[j], 12000000, mask)
                    times[j].append((time.perf_counter_ns() - start) / 1e6)
                    if result != expected:
                        raise ValueError("mismatch")
            print(mask, expected.strip(), "none, sink median ms", *map(statistics.median, times))


if __name__ == "__main__":
    if sys.argv[1:] == ["--bench"]:
        bench()
    else:
        unittest.main()
