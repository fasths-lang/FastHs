"""Native regressions for fixed-shape loop differentiation."""
import json
import math
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools/ad"))
from emit import compiler, word
from graph import bits, stage
from loop_emit import definition, module_source
from loops import Plan

def neighbour(count):
    return [["input",[count]],["slice",0,0,count-1],["slice",0,1,count-1],
            ["const",[],[100]],["const",[],[1]],["mul",1,1],["sub",2,5],
            ["mul",6,6],["mul",3,7],["sub",4,1],["mul",9,9],
            ["add",8,10],["sum",11]]


def fit(rows, depth, width):
    return [["parameter",[rows,depth]],["input",[depth,width]],["input",[width]],
            ["parameter",[rows,width]],["const",[],[1/(2*rows*width)]],
            ["matmul",0,1],["add",5,2],["sub",6,3],["mul",7,7],["sum",8],["mul",9,4]]


def execute(plan, inputs, level=2, reject=False):
    arguments = []
    for values in inputs:
        literals = ",".join("f64FromBits " + word(bits(value)) for value in values)
        arguments.append(f"(V.fromList [{literals}])")
    output = "printInt (f64ToBits loss)" if reject else "\n  ".join(
        ["printInt (f64ToBits loss)"] +
        [f"printInt (f64ToBits (primPackedAt partials {i}))" for i in range(plan.words)])
    code = module_source(plan).replace("module Gradient (gradient)", "module Main")
    code += f"""
main :: Effect [Console] ()
main = withRegion 16777216 $ do
  let (loss, partials) = gradient {' '.join(arguments)}
  {output}
"""
    with tempfile.TemporaryDirectory() as work:
        path = Path(work) / "Kernel.hs"
        image = Path(work) / "image"
        path.write_text(code)
        build = compiler("--legacy-regions", f"-O{level}", path, "-o", image, cwd=work)
        if build.returncode:
            raise AssertionError(build.stderr + build.stdout)
        child = subprocess.run([image], text=True, capture_output=True, timeout=10)
        if reject:
            if not child.returncode or "gradient:" not in child.stderr + child.stdout:
                raise AssertionError((child.returncode, child.stderr))
            return
        if child.returncode:
            raise AssertionError(child.stderr + child.stdout)
        return list(map(int, child.stdout.splitlines()))


class LoopPlan(unittest.TestCase):
    def test_fail_closed(self):
        for graph in (
                [], [["input", [0]], ["sum", 0]], [["input", [True]], ["sum", 0]],
                [["input", [2]], ["slice", 0, 1, 2], ["sum", 1]],
                [["input", [2]], ["slice", 0, -1, 1], ["sum", 1]],
                [["input", [1]], ["bad", 0], ["sum", 1]],
                [["input", [2]], ["sum", True]], [["parameter", [1]], ["sum", 0]],
                [["input", [2]], ["input", [1]], ["sum", 0]],
                [["input", [4]], ["neg", 1], ["sum", 1]],
                [["input", [2, 3]], ["input", [2, 3]], ["matmul", 0, 1], ["sum", 2]],
                [["input", [2]], ["const", [], [math.nan]], ["add", 0, 1], ["sum", 2]],
                fit(1000, 128, 1000), fit(2**50, 2, 3), neighbour(1)):
            with self.subTest(graph=graph), self.assertRaises(ValueError):
                Plan(graph)
        with self.assertRaises(ValueError):
            Plan(fit(1, 1, 1), "unknown")
        with self.assertRaises(ValueError):
            Plan(fit(640, 2, 640), "store")
        self.assertFalse(Plan(fit(640, 2, 640)).store)
        with self.assertRaises(ValueError):
            stage([["input", [8192]], ["sum", 0]])

    def test_scalar_activity_preserves_primal_nodes(self):
        program = stage([["input", []], ["const", [], [3]], ["mul", 0, 1]])
        self.assertEqual(sum(n.op == "mul" for n in program.nodes), 2)
        self.assertEqual(program.outputs[0], 2)
        self.assertEqual(program.nodes[program.outputs[1]].args, (3, 1))

    def test_storage_and_activity(self):
        short, long = Plan(neighbour(3)), Plan(neighbour(8192))
        self.assertEqual(len(short.nodes), len(long.nodes))
        self.assertEqual(long.words, 8192)
        self.assertEqual(definition(long).count("primListAlloc"), 1)
        for policy in ("store", "recompute"):
            plan = Plan(fit(64, 32, 16), policy)
            self.assertEqual(plan.bases, {1: 0, 2: 512})
            self.assertEqual(plan.words, 528)
            source = definition(plan)
            self.assertEqual(source.count("M.multiply"), 2 if policy == "store" else 0)
            self.assertEqual(plan.manifest()["saved_matrix_words"] > 0, policy == "store")
            self.assertNotIn("pull0 =", source)

    def test_packed_literal_and_square(self):
        code = """module Main where
import Numeric.Reverse

main :: Effect [Console] ()
main = withRegion 16777216 $ do
  let ops = [Input 0, Literal 3, Mul 1 0, Mul 2 2, Mul 3 1, Add 3 4]
  case compile 1 ops of
    Nothing -> panic "bad tape"
    Just tape -> do
      case tapeNodes tape of
        [Input 0, Literal _, Mul 1 0, Mul 2 2, Mul 3 1, Add 3 4] -> printInt 1
        _ -> panic "decode"
      case valueGradient tape [2] of
        Just (v,[g]) -> do
          printInt (f64ToBits v)
          printInt (f64ToBits g)
        _ -> panic "bad gradient"
      case hessianVector tape [2] [5] of
        Just (_,_,[h]) -> printInt (f64ToBits h)
        _ -> panic "bad product"
"""
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / "Packed.hs"
            image = Path(work) / "image"
            path.write_text(code)
            result = compiler("-O2", "--recursion-limit=1024", path, "-o", image, cwd=work)
            self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
            self.assertEqual(list(map(int, subprocess.check_output([image], timeout=10).split())),
                             [1, bits(144), bits(144), bits(360)])

    def test_large_generated_modules(self):
        adjacent = """  let (v, g) = gradient (V.replicate 8192 2.0)
      matches i = i == 8192 || (primPackedAt g i ==
        (if i == 0 then 1602.0 else if i == 8191 then -400.0 else 1202.0) && matches (i+1))
  printInt (if v == 3284591.0 && length g == 8192 && matches 0 then 1 else 0)
"""
        dense = """  let x = V.generate 2048 (\\i -> if rem (quot i 32) 32 == rem i 32 then 1.0 else 0.0)
      (v, g) = gradient x (V.replicate 512 1.0) (V.replicate 16 1.0) (V.replicate 1024 0.0)
      matches i = i == 528 || (primPackedAt g i ==
        (if i < 512 then 0.00390625 else 0.125) && matches (i+1))
  printInt (if v == 2.0 && length g == 528 && matches 0 then 1 else 0)
"""
        for graph, body in ((neighbour(8192), adjacent), (fit(64, 32, 16), dense)):
            with tempfile.TemporaryDirectory() as work:
                source = Path(work) / "Gradient.hs"
                spec = Path(work) / "plan.json"
                spec.write_text(json.dumps(graph))
                command = [sys.executable, "-B", str(Path(__file__).resolve().parents[2] /
                                                     "tools/ad/loops.py"), spec, source]
                metadata = json.loads(subprocess.check_output(command, timeout=15))
                self.assertEqual(metadata["gradient_words"], Plan(graph).words)
                self.assertNotEqual(subprocess.run(command, capture_output=True, timeout=15).returncode, 0)
                driver = Path(work) / "Main.hs"
                driver.write_text("module Main where\nimport Gradient\nimport qualified Data.Vector as V\n"
                                  "main :: Effect [Console] ()\nmain = withRegion 16777216 $ do\n" + body)
                image = Path(work) / "probe"
                result = compiler("--legacy-regions", "-O2", driver, "-o", image, cwd=work)
                self.assertEqual(result.returncode, 0, result.stderr + result.stdout)
                self.assertEqual(subprocess.check_output([image], timeout=10), b"1\n")

    def test_overlap_and_fanout(self):
        for values in [[-2, 1], [3, -4, 1, 0, 5]]:
            expected = [0] * (len(values)+1)
            for i, (left, right) in enumerate(zip(values, values[1:])):
                delta = right-left*left
                expected[0] += 100*delta*delta + (1-left)**2
                expected[1+i] += -400*left*delta - 2*(1-left)
                expected[2+i] += 200*delta
            for level in (0, 2):
                self.assertEqual(execute(Plan(neighbour(len(values))), [values], level),
                                 list(map(bits, expected)))
        partial = [["input", [6]], ["slice", 0, 1, 3], ["neg", 1], ["sum", 2]]
        self.assertEqual(execute(Plan(partial), [list(range(6))]),
                         list(map(bits, [-6, 0, -1, -1, -1, 0, 0])))

    def test_scaled_dense(self):
        inputs = [[1, 2, 3, 4, 5, 6], [1, -1, 2, -2, 1, 2], [1, 2], [0, 2, 4, 6]]
        for policy in ("store", "recompute"):
            # Form the scalar objective and both gradients independently.
            a, w, bias, target = inputs
            residual = [sum(a[i*3+k]*w[k*2+j] for k in range(3)) + bias[j] - target[i*2+j]
                        for i in range(2) for j in range(2)]
            expected = [sum(r*r for r in residual)/8]
            for k in range(4):
                for j in range(2):
                    expected.append(sum((a[i*3+k] if k < 3 else 1)*residual[i*2+j]
                                        for i in range(2))/4)
            self.assertEqual(execute(Plan(fit(2, 3, 2), policy), inputs), list(map(bits, expected)))

    def test_square_alias_and_two_active_arguments(self):
        for policy in ("store", "recompute"):
            square = [["input", [2, 2]], ["matmul", 0, 0], ["sum", 1]]
            self.assertEqual(execute(Plan(square, policy), [[1, 2, 3, 4]]),
                             list(map(bits, [54, 7, 11, 9, 13])))
            product = [["input", [2, 1]], ["input", [1, 3]], ["matmul", 0, 1], ["sum", 2]]
            self.assertEqual(execute(Plan(product, policy), [[1, 2], [3, 4, 5]]),
                             list(map(bits, [36, 12, 12, 3, 3, 3])))

    def test_broadcast_and_invalid_runtime_values(self):
        add = [["input", [2, 1]], ["input", [1, 3]], ["add", 0, 1], ["sum", 2]]
        self.assertEqual(execute(Plan(add), [[1, 2], [3, 4, 5]]),
                         list(map(bits, [33, 3, 3, 2, 2, 2])))
        square = Plan([["input", [2]], ["mul", 0, 0], ["sum", 1]])
        overflow = [["input", [1]], ["const", [], [1e308]], ["mul", 0, 1],
                    ["add", 2, 2], ["sum", 3]]
        execute(Plan(overflow), [[0]], reject=True)
        for row in [[1], [1, math.inf], [math.nan, 0], [1e300, 0]]:
            execute(square, [row], reject=True)


if __name__ == "__main__":
    unittest.main()
