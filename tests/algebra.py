"""Algebraic MIR controls, with symbolic checks on emitted arithmetic."""
from pathlib import Path
import os
import random
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]
import z3
from executor import Executor, LOAD, STORE, signature
from ir import ASSIGN, functions, operand, scalar

REC = """module Rec where

sequenceAt :: Int -> Int
sequenceAt 0 = -1
sequenceAt 1 = 4
sequenceAt n = 2 * sequenceAt (n-1) + 3 * sequenceAt (n-2) + 5

"""
PROGRAM = REC + r"""
weighted :: Int -> Int -> Int
weighted i acc =
  if i <= 0 then acc else weighted (i-1) (acc + (i `rem` 7) * (3*i+2) - 4*i)

constant :: Int -> Int -> Int
constant 0 acc = acc
constant i acc = constant (i-1) (acc - i + 9)

forward :: Int -> Int -> Int
forward lo hi = sum (filter (\x -> rem x 4 /= 0) (map (\i -> 5*i+2) [lo..hi]))

backward :: Int -> Int -> Int
backward lo hi = sum (reverse (filter (\x -> rem x 8 == 0) (map (\i -> 6*i+2) [lo..hi])))

none :: Int -> Int -> Int
none lo hi = sum (filter (\x -> rem x 4 == 0) (map (\i -> 6*i+1) [lo..hi]))

whole :: Int -> Int -> Int
whole lo hi = sum (map (\i -> 7*i+1) [lo..hi])

loop :: Int -> IO ()
loop 0 = return ()
loop count = do
  n <- readInt
  i <- readInt
  seed <- readInt
  lo <- readInt
  hi <- readInt
  printInt (sequenceAt n)
  printInt (weighted i seed)
  printInt (constant i seed)
  printInt (forward lo hi)
  printInt (backward lo hi)
  printInt (none lo hi)
  printInt (whole lo hi)
  loop (count-1)

main :: IO ()
main = withRegion 1048576 $ do
  count <- readInt
  loop count
"""
MIN = -(1 << 63)
MAX = (1 << 63) - 1


def wrap(n):
    return (n - MIN) % (1 << 64) + MIN


def progression(lo, hi, m, f):
    """Independent exact-integer sum by first and last values of each class."""
    total = 0
    for r in range(m):
        first, last = lo + (r-lo) % m, hi - (hi-r) % m
        if first <= last:
            total += (f(first) + f(last)) * ((last-first)//m+1) // 2
    return total


def answers(n, i, seed, lo, hi):
    x, y = -1, 4
    for _ in range(n):
        x, y = y, wrap(2*y+3*x+5)
    return list(map(wrap, (
        x, seed + progression(1, i, 7, lambda v: v % 7 * (3*v+2) - 4*v),
        seed + i*9 - i*(i+1)//2,
        progression(lo, hi, 4, lambda v: 5*v+2 if (5*v+2) % 4 else 0),
        progression(lo, hi, 8, lambda v: 0 if (6*v+2) % 8 else 6*v+2),
        0, progression(lo, hi, 1, lambda v: 7*v+1))))


class Algebra(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="FastHs algebra ")
        self.addCleanup(tmp.cleanup)
        self.path = Path(tmp.name) / "Input.hs"
        self.output = self.path.with_suffix(".exe" if os.name == "nt" else ".bin")

    def build(self, source, *flags, recursive=False):
        self.path.write_text(source)
        self.output.unlink(missing_ok=True)
        limits = ["--recursion-limit=4096"] if recursive else []
        proc = subprocess.run([FHS, *flags, *limits, "--dump-mir", self.path, "-o", self.output],
                              env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.command = [self.output]
        ir = (self.path.with_suffix(".ll") if os.name == "nt"
              else Path(str(self.output) + ".ll")).read_text()
        return proc.stdout.decode(), functions(ir)

    def check_cases(self, cases):
        data = str(len(cases)) + "\n" + "".join(" ".join(map(str, xs)) + "\n" for xs in cases)
        actual = subprocess.check_output(self.command, input=data.encode(), timeout=10)
        numbers = list(map(int, actual.split()))
        self.assertEqual(len(numbers), len(cases)*7)
        for j, xs in enumerate(cases):
            self.assertEqual(numbers[7*j:7*j+7], answers(*xs), xs)

    def test_differential(self):
        rng = random.Random(419)
        small = []
        for i in range(147):
            lo = rng.randint(-400, 400)
            small.append((i % 15, i, rng.randint(MIN, MAX), lo, lo + rng.randint(-9, 300)))
        large = [(n, i, seed, lo, hi)
                 for n, i, seed in [(60, MAX, MIN), (1024, MAX-1, MAX), (3001, 0, -5)]
                 for lo, hi in [(1, 0), (MIN, MAX), (MIN, MAX-1), (MIN, MIN), (MAX, MAX),
                                (MIN, MIN+63), (MAX-50, MAX), (-8, 0), (-98, MAX)]]
        for flags in (("-O2", "--mir-passes=none"), ("-O2",), ("-O2", "--mir-passes=all"),
                      ("-O0", "--mir-passes=recurrence,periodic,affine")):
            with self.subTest(flags=flags):
                dump, _ = self.build(PROGRAM, *flags, recursive=(
                    "--mir-passes=none" in flags or "-O0" in flags))
                self.check_cases(small)
                if "--mir-passes=none" in flags:
                    self.assertNotIn("alg_", dump)
                else:
                    for name in ("alg_n:", "alg_q:", "alg_dist:", "alg_hits:"):
                        self.assertIn(name, dump)
                    self.check_cases(large)

    def test_homogeneous(self):
        main = "main :: IO ()\nmain = do\n  n <- readInt\n  printInt (sequenceAt n)\n"
        source = REC.replace(" + 5", "") + main
        for flags in (("-O2",), ("-O2", "--mir-passes=all"), ("-O1", "--mir-passes=doubling"),
                      ("-O2", "--mir-passes=recurrence")):
            dump, _ = self.build(source, *flags)
            self.assertIn("alg_n:" if "--mir-passes=recurrence" in flags else "alg_zeros:", dump)
            for n in (0, 1, 2, 7, 63, 101, 3001):
                x, y = -1, 4
                for _ in range(n):
                    x, y = y, wrap(2*y+3*x)
                actual = subprocess.check_output([self.output], input=f"{n}\n".encode(), timeout=5)
                self.assertEqual(int(actual), x, (flags, n))
            # With exact base cases 0 and 1 the decrement traverses
            # unsigned bit patterns. The two roots are 3 and -1. Retain
            # two extra bits until after the exact division by four.
            for n in (MAX, MIN, -1):
                k = n % (1 << 64)
                expected = wrap((3*pow(3, k, 1 << 66) - 7*(-1)**k)//4)
                actual = subprocess.check_output([self.output], input=f"{n}\n".encode(), timeout=5)
                self.assertEqual(int(actual), expected, (flags, n))

    def test_signed_guards(self):
        source = """module Guard where
term :: Int -> Int
term n = if n <= 1 then n else term (n-1) - 4 * term (n-2)
down :: Int -> Int -> Int
down i s = if i <= 0 then s else down (i-1) (s + rem i 64 * i)
main :: IO ()
main = do
  n <- readInt
  printInt (term n)
  printInt (down n 91)
"""
        dump, _ = self.build(source, "-O2")
        self.assertIn("alg_zeros:", dump)
        self.assertIn("alg_q:", dump)
        for n in (MIN, -3, 0, 1, 63, 64, 65, 777):
            x, y = 0, 1
            for _ in range(n):
                x, y = y, wrap(y-4*x)
            output = subprocess.check_output([self.output], input=f"{n}\n".encode(), timeout=5)
            self.assertEqual(list(map(int, output.split())),
                             [n if n < 0 else x, 91+sum(i % 64 * i for i in range(1, n+1))])

    def test_near_misses_and_frame_limit(self):
        main = "main :: IO ()\nmain = do\n  n <- readInt\n  printInt (sequenceAt n)\n"
        for change in ("sequenceAt (n-3)", "sequenceAt (n-2) `quot` (n-2)", "n"):
            dump, _ = self.build(REC.replace("sequenceAt (n-2)", change) + main, "-O2", "-S")
            self.assertNotIn("alg_", dump)
        dump, _ = self.build(REC + main, "-O2", "--max-frame=96", "-S")
        self.assertNotIn("alg_", dump)
        trap = """module Trap where
go :: Int -> Int -> Int
go i acc = if i <= 0 then acc else go (i-1) (acc + 1 `quot` (i-3))
main :: IO ()
main = do
  n <- readInt
  printInt (go n 91)
"""
        dump, _ = self.build(trap, "-O2")
        self.assertNotIn("alg_", dump)
        self.assertEqual(subprocess.check_output([self.output], input=b"-1\n", timeout=3).strip(), b"91")
        self.assertNotEqual(subprocess.run([self.output], input=b"4\n", capture_output=True, timeout=3).returncode, 0)
        odd = PROGRAM.replace("rem x 8", "rem x 3").replace("rem x 4", "rem x 3")
        dump, _ = self.build(odd, "-O2", "--mir-passes=affine", "-S")
        self.assertNotIn("alg_hits", dump)

    def prove(self, *conditions):
        solver = z3.SolverFor("QF_BV")
        solver.set(timeout=5000)
        solver.add(z3.Not(z3.simplify(z3.And(*conditions), som=True)))
        self.assertEqual(solver.check(), z3.unsat, solver.sexpr()[:600])

    def test_characteristic_polynomial(self):
        a, b, x, y, u, v = z3.BitVecs("a b x y u v", 64)

        def project(first, second):
            return u*first + v*second, u*second + v*(a*first+b*second)

        # The two rows of the square are the first rows for the next
        # even and odd exponents, respectively.
        ex, ey = project(*project(x, y))
        even_u, even_v = u*u+a*v*v, v*(2*u+b*v)
        self.prove(ex == even_u*x+even_v*y, ey == a*even_v*x+(even_u+b*even_v)*y)

        source = REC.replace(" + 5", "") + "main :: IO ()\nmain = printInt (sequenceAt 15)\n"
        _, program = self.build(source, "-O2")
        n, bit = z3.BitVecs("n bit", 64)
        current = self.loop_step(program, dict(u=u, v=v, bit=bit), n)
        first, second = u*u+3*v*v, 2*v*(u+v)
        odd = z3.LShR(n, bit & 63) & 1 == 1
        self.prove(current["bit"] == bit-1,
                   current["u"] == z3.If(odd, 3*second, first),
                   current["v"] == z3.If(odd, first+2*second, second))

    def loop_step(self, program, symbols, exponent=None):
        # Read the actual emitted SSA/slots from the generated loop body.
        fn, = [f for name, f in program.items() if name.endswith("_sequenceAt")]
        body, = [block for block in fn.blocks.values() if any(" = lshr i64 " in s for s in block)]
        self.assertTrue(body[-1].startswith("br label %loop_head"))
        slots = {"%slot_alg_" + k: v for k, v in symbols.items()}
        env = {}
        if exponent is not None:
            _, [(_, param)] = signature(fn)
            env[param] = exponent
        for line in body[:-1]:
            if store := STORE.fullmatch(line):
                slots[store[3]] = operand(env, store[2], int(store[1]))
            else:
                dst, rhs = ASSIGN.fullmatch(line).groups()
                load = LOAD.fullmatch(rhs)
                env[dst] = slots[load[2]] if load else scalar(rhs, lambda x, b: operand(env, x, b))
        return {k: slots["%slot_alg_" + k] for k in symbols}

    def test_square_translation(self):
        _, program = self.build(REC + "main :: IO ()\nmain = printInt (sequenceAt 15)\n", "-O2")
        symbols = {k: z3.BitVec(k, 64) for k in "abcdefxyn"}
        current = self.loop_step(program, symbols)
        a, b, c, d, e, f, x, y, n = symbols.values()
        tx, ty = a*x+b*y+c, d*x+e*y+f
        self.prove(current["n"] == z3.LShR(n, 1),
                   current["x"] == z3.If(n & 1 == 1, tx, x),
                   current["y"] == z3.If(n & 1 == 1, ty, y),
                   current["a"]*x + current["b"]*y + current["c"] == a*tx+b*ty+c,
                   current["d"]*x + current["e"]*y + current["f"] == d*tx+e*ty+f)

    def test_progression_translation(self):
        _, program = self.build(PROGRAM, "-O2")
        workers = [f for f in program.values() if "_go_" in f.name and len(f.blocks) == 1]
        seed, lo, hi = z3.BitVecs("seed lo hi", 64)
        # 6*i+2 is divisible by eight exactly at i == 1 modulo four.
        # Identify the descending helper by its constants, independently
        # derive its prefix count and sum and check all input bit patterns.
        fn, = [f for f in workers if any("mul i64" in s and s.endswith(", 6")
                                       for s in f.blocks[f.start])]
        returns, value = Executor(program).call(fn.name, [lo, hi, seed])
        offset = (1-lo) & 3
        distance = hi-lo
        k = z3.LShR(distance, 2) + z3.If(distance & 3 >= offset, z3.BitVecVal(1,64), z3.BitVecVal(0,64))
        expected = seed + k*(6*(lo+offset)+2) + 12*k*(k-1)
        self.prove(returns, value == expected)
        self.prove(((6*lo+2) & 7 == 0) == (lo & 3 == 1))

    def test_period_induction(self):
        # Base case P(0) = 0. Even and odd induction steps give
        # P(q+1) = P(q) + total + slope*q for arbitrary coefficients.
        h, total, slope = z3.BitVecs("half total slope", 64)
        even = 2*h*total + slope*h*(2*h-1)
        odd = (2*h+1)*total + slope*h*(2*h+1)
        following = (2*h+2)*total + slope*(h+1)*(2*h+1)
        self.prove(odd-even == total + slope*(2*h), following-odd == total + slope*(2*h+1))
        q = z3.BitVec("q", 64)
        self.prove((z3.LShR(q, 1)*2 + (q & 1)) == q)

        # Check that the actual prefix in the compiler output uses the
        # right group size, intercept and difference for this expression.
        _, program = self.build(PROGRAM, "-O2")
        fn, = [f for name, f in program.items() if name.endswith("_weighted")]
        args = [x.split()[-1] for x in fn.header.split("(")[1].split(")")[0].split(", ")]
        n, seed = z3.BitVecs("n seed", 64)
        env, stores = dict(zip(args, (n, seed))), []
        for line in fn.blocks[fn.start][:-1]:
            if store := STORE.fullmatch(line):
                stores.append(operand(env, store[2], int(store[1])))
            else:
                dst, rhs = ASSIGN.fullmatch(line).groups()
                if not rhs.startswith("alloca "):
                    env[dst] = scalar(rhs, lambda x, b: operand(env, x, b))
        count = z3.If(n > 0, n, 0) / 7
        tri = z3.LShR(count, 1) * (count-1 + (count & 1))
        def group(k):
            return sum((j % 7)*(3*j+2)-4*j for j in range(7*k+1, 7*k+8))
        self.prove(stores[0] == n,
                   stores[1] == seed + group(0)*count + (group(1)-group(0))*tri)


if __name__ == "__main__":
    unittest.main()
