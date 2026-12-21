"""Cross-check dependent type decisions against finite, independent reference models."""
from itertools import permutations, product
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()
TOKEN = "newtype T (n :: Nat) = T Int\n"


class DependentDecisions(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.cwd = Path(work.name)

    def compile_case(self, text, flag="--repl-check"):
        source = self.cwd / "Main.hs"
        source.write_text("module Main where\n" + text + "\nmain :: IO ()\nmain = return ()\n")
        return subprocess.run([FHS, flag, source.name], cwd=self.cwd, capture_output=True,
                              env=dict(os.environ, FASTHS_DIR=str(ROOT)), text=True, timeout=20)

    def decide(self, text, expected, reason):
        result = self.compile_case(text)
        self.assertEqual(result.returncode, 0 if expected else 1, text + result.stderr)
        if not expected:
            self.assertIn(reason, result.stderr, text)

    def test_all_two_predicate_functions(self):
        # The only observations available to the program are x>0 and
        # y>0. Lengths zero and one therefore cover the full partition.
        inputs = list(product(range(2), repeat=2))
        for mask in range(16):
            truth = {pair: bool(mask & (1 << i)) for i,pair in enumerate(inputs)}

            def branch(x):
                return f"(if ltSize 0 (sizeOf y) then {truth[x,1]} else {truth[x,0]})"

            condition = f"(if ltSize 0 (sizeOf x) then {branch(1)} else {branch(0)})"
            for target in ("x", "y", "(append x y)"):
                allowed = all({"x": x, "y": y, "(append x y)": x+y}[target] > 0
                              for x,y in inputs if truth[x,y])
                with self.subTest(mask=mask, target=target):
                    self.decide(f"""import Data.Sized
f :: Vec n Int -> Vec m Int -> Int
f x y = if {condition} then first {target} else 0
""", allowed, "cannot prove index constraint")

    def test_three_function_cycles(self):
        for order in permutations(range(3)):
            # Walk abstract argument positions until the permutation
            # repeats. Any leaf may be reached by an ordinary Int input.
            seen, needed = set(), set()
            state = (0,1,2)
            while state not in seen:
                seen.add(state)
                needed.add(state[2])
                state = tuple(state[i] for i in order)
                needed.add(state[1])
            arguments = " ".join("abc"[i] for i in order)
            for mask in range(1,8):
                premises = {i for i in range(3) if mask & (1 << i)}
                needs = ",".join("0<" + "nmk"[i] for i in sorted(premises))
                with self.subTest(arguments=arguments, needs=needs):
                    self.decide(f"""import Data.Sized
run :: ({needs}) => Int -> Vec n Int -> Vec m Int -> Vec k Int -> Int
run steps x y z =
  let f i a b c = if i>0 then g (i-1) {arguments} else first c
      g i a b c = h i a b c
      h i a b c = if i>0 then f (i-1) a b c else first b
  in f steps x y z
""", needed <= premises, "cannot prove index constraint")

    def test_modular_orbits(self):
        # A repeated state in this first-order deterministic update
        # determines both transient length and minimal cycle length.
        for modulus, initial in ((4,0), (5,0), (7,0), (9,0), (11,1), (11,2), (13,0), (17,2)):
            values = []
            x = initial
            while x not in values:
                values.append(x)
                x = (x*x+1) % modulus
            prefix = values.index(x)
            period = len(values)-prefix
            src = f"""type family F (n :: Nat) :: Nat where
  F 0 = {initial}
  F (k+1) = (F k * F k + 1)%{modulus}
"""
            for shift in sorted({1, period, period+1, 2*period}):
                with self.subTest(modulus=modulus, initial=initial, shift=shift):
                    self.decide(TOKEN + src + f"f :: T (F (n+{shift})) -> T (F n)\nf t = t\n",
                                prefix == 0 and shift % period == 0, "dependent index mismatch")
            if prefix:
                for start in (prefix-1, prefix, prefix+1):
                    with self.subTest(modulus=modulus, start=start, period=period):
                        self.decide(TOKEN + src + f"f :: T (F (n+{start+period})) -> T (F (n+{start}))\nf t = t\n",
                                    start >= prefix, "dependent index mismatch")
            for n in (10**26+3, 10**26+41):
                query = f"F {n}"
                result = self.compile_case(src, "--repl-kind="+query)
                self.assertEqual(result.returncode, 0, result.stderr)
                expected = values[prefix + (n-prefix)%period]
                self.assertEqual(result.stdout.strip(), f"{query} :: Nat = {expected}")


if __name__ == "__main__":
    unittest.main()
