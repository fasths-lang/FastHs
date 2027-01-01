"""Native Linux end-to-end staging, numerical and resource regressions."""
import hashlib
import json
import math
import platform
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "tools/ad"))

from derivative_ir import load_ir
from emit import compiler, scratch, source, word
from graph import stage, bits, volume
from stage import build, read_program
from typed import differentiate, prepare

LOSS = HERE / "Loss.json"
IR = HERE / "Loss.ir"
POLYNOMIAL = HERE / "Polynomial.hs"
LINUX = sys.platform == "linux" and platform.machine() == "x86_64"


def run(program, arguments, level):
    """Use the public scalar worker for every slot and require a new, normally linked program."""
    actions = []
    for row in arguments:
        assert len(row) == len(program.inputs)
        inputs = " ".join(word(bits(x)) for x in row)
        for j in range(len(program.outputs)):
            action = f"printInt (evaluateBits {j} {inputs})"
            if scratch(program):
                action = f"withRegion {scratch(program)} ({action})"
            actions.append("  " + action)
    driver = "main :: Effect [Console] ()\nmain = do\n" + "\n".join(actions)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp) / "Kernel.hs"
        image = Path(tmp) / "test"
        src.write_text(source(program, driver))
        result = compiler(f"-O{level}", src, "-o", image, cwd=tmp)
        if result.returncode:
            raise AssertionError(result.stderr + result.stdout)
        output = subprocess.check_output([image], timeout=12, text=True)
        return list(map(int, output.splitlines()))


class Validation(unittest.TestCase):
    def test_dead_errors_and_size_limits(self):
        for invalid in ([["input", [-1]]], [["input", [None]]], [["input", [2**61]]],
                        [["input", [2**40, 2**24]]], [["input", [0]], ["reshape", 0, [1]]],
                        [["add", 0, 0]], [["input", []], ["div", 0, 0]],
                        [["input", [2]], ["input", [3]], ["add", 0, 1]]):
            with self.assertRaises(ValueError):
                stage(invalid + [["input", []]])
        with self.assertRaisesRegex(ValueError, "stage count"):
            stage([["input", []]] * 1000)
        near_limit = stage([["input", []]] + [["mul", i, i] for i in range(127)])
        self.assertEqual(len(near_limit.nodes), 511)
        with self.assertRaisesRegex(ValueError, "expansion limit"):
            stage([["input", [2]]] + [["mul", i, i] for i in range(126)] + [["sum", 126]])
        self.assertEqual(volume([]), 1)
        self.assertEqual(volume([0, 3]), 0)

    def test_host_bound_is_independent_of_the_worker(self):
        with tempfile.TemporaryDirectory() as tmp:
            candidate = Path(tmp) / "unproven"
            with self.assertRaisesRegex(ValueError, "construction memory bound"):
                build(LOSS, candidate, require_host_bound=True)
            self.assertFalse(candidate.exists())
        with self.assertRaisesRegex(ValueError, "Bad.hs:3:1: unsupported source character"):
            prepare("module Bad where\nf :: Double -> Double\nf x = x\u2028", "f", "Bad.hs")

    def test_import_checks_all_edges_and_shapes(self):
        fixture = IR.read_text()
        for a, b in [("sub %0 %1", "sub %1 %11"), ("mul %2 %2", "div %2 %2"),
                     ("f64[2] = add", "f64[] = add"), ("sum_axis 0", "sum_axis 1"),
                     ("elems=2", "elems=1"), ("[%8, %10]", "[%8, %9, %10]"),
                     ("end\n", "end\ntrailing"), ("0x3ff", "0x7ff")]:
            with self.subTest(b=b), self.assertRaises(ValueError):
                load_ir(fixture.replace(a, b))

    def test_source_rejects_unreviewed_operations_even_in_dead_code(self):
        for bad in ("if x == x then x else x", "newRef x", "sin x", "x / x",
                    "f x", "let a = f x in x", "let z = unknown x in x"):
            with self.subTest(bad=bad), self.assertRaisesRegex(ValueError, "Bad.hs:3:1"):
                prepare("module Bad where\nf :: Double -> Double\nf x = " + bad, "f", "Bad.hs")
        for sig in ('foreign import ccall "opaque" f :: Double -> Double',
                    "f :: Double -> IO Double", "f :: Double -> Effect [] Double"):
            with self.assertRaisesRegex(ValueError, "Bad.hs:2:1"):
                prepare("module Bad where\n" + sig, "f", "Bad.hs")
        with self.assertRaisesRegex(ValueError, "Polynomial.hs:4:1: .*expansion limit"):
            differentiate(POLYNOMIAL, "f", limit=5)

    def test_single_use_fusion_and_shared_value_barrier(self):
        reference = read_program(LOSS)
        candidate = reference.optimize()
        self.assertEqual(reference.plan()["tensor_stores"], 2)
        self.assertEqual(reference.stages[2]["decision"], "retain shared scalars")
        self.assertEqual(reference.stages[3]["decision"], "fuse single use")
        self.assertEqual(candidate.plan()["tensor_stores"], 0)
        self.assertEqual(scratch(reference), 48)
        self.assertEqual(scratch(candidate), 0)
        self.assertEqual(candidate.optimize().nodes, candidate.nodes)
        self.assertLess(len(candidate.nodes), len(reference.nodes))
        self.assertEqual(candidate.plan()["operations"]["sub"], 2)
        self.assertNotIn("Full2", source(candidate))
        self.assertNotIn("trace", source(candidate))
        dead = stage([["input", []], ["neg", 0], ["add", 0, 0]])
        self.assertNotIn("neg", dead.optimize().plan()["operations"])


def library(level):
    """Execute the recursive reference via the repository's LLVM test interpreter."""
    sys.path.insert(0, str(HERE.parents[1] / "tests"))
    try:
        from reference import interpreter
    finally:
        sys.path.pop(0)
    with tempfile.TemporaryDirectory() as tmp:
        ir = Path(tmp) / "oracle.ll"
        result = compiler("--legacy-regions", "-S", f"-O{level}", HERE / "Library.hs",
                          "-o", ir, cwd=tmp)
        if result.returncode:
            raise AssertionError(result.stderr)
        data = subprocess.check_output(interpreter(ir, f"-O{level}"), text=True, timeout=90)
    numbers, mark, program = data.partition("fasths-deriv-ir v1")
    if mark + program != IR.read_text():
        raise AssertionError("interpreter and frozen IR differ")
    return list(map(int, numbers.splitlines()))


class Numerics(unittest.TestCase):
    @unittest.skipUnless(LINUX, "Linux LLVM interpreter")
    def test_direct_derivative_agrees_with_library(self):
        cases = [(2, 3), (1, 4), (-2, 3), (0, -1)]
        for level in "012":
            reference = library(level)
            emitted = []
            for name in ("f", "shared"):
                emitted.extend(run(differentiate(POLYNOMIAL, name).optimize(), cases, level))
            zero = lambda word: 0 if word == bits(-0.0) else word
            self.assertEqual(list(map(zero, emitted)), list(map(zero, reference)))

    def test_rejects_dead_numeric_errors(self):
        # A declared argument that is never read still belongs to the domain.
        unused = """fasths-deriv-ir v1
kind primal
primal_inputs 2
  in 0 : f64[] (elems=1)
  in 1 : f64[] (elems=1)
seed_inputs 0
nodes 1
  %0 : f64[] = primal_in 0
primal_outputs [%0]
deriv_outputs []
end
"""
        overflow = unused.replace("nodes 1", "nodes 2").replace(
            "primal_outputs", "  %1 : f64[] = mul %0 %0\nprimal_outputs")
        for text, values in ((unused, (3.0, math.inf)), (overflow, (1e300, 3.0))):
            program = load_ir(text)
            for version in (program, program.optimize()):
                self.assertEqual(run(version, [values], "2"), [0x7ff8000000000000])

    def test_native_bitwise_differential(self):
        cases = [(2, 3), (1, 4), (-2, 3), (0, -1)]
        expected = [bits(x) for a, b in cases for x in (a*a*b+a, 2*a*b+1, a*a)]
        helper = [bits(x) for a, b in cases for v in [a*a-2+b] for x in (v*v+a, 4*a*v+1, 2*v)]
        points = [(2, 4, 3), (1, -2, 4), (2, 4, 3)]
        loss = [bits(x) for a, b, c in points for x in
                ((a-c)**2+(b-c)**2, 2*(a-c), 2*(b-c), -2*(a+b-2*c))]
        fixtures = [
            (differentiate(POLYNOMIAL, "f"), cases, expected),
            (differentiate(POLYNOMIAL, "shared"), cases, helper),
            (differentiate(POLYNOMIAL, "f", mode="jvp"), [(2, 3, 1, -2)], [bits(14), bits(5)]),
            (read_program(LOSS), points, loss),
            (read_program(IR), points, loss),
            (stage([["input", [0]], ["sum", 0]]), [()], [bits(0)]),
            (stage([["input", [1]], ["reshape", 0, []]]), [(-0.0,)], [bits(-0.0), bits(1)]),
        ]
        for level in "012":
            for i, (program, inputs, oracle) in enumerate(fixtures):
                with self.subTest(level=level, fixture=i):
                    a = run(program, inputs, level)
                    b = run(program.optimize(), inputs, level)
                    self.assertEqual(a, b)
                    # Analytic zeros have no sign convention. The differential above is bit-exact.
                    self.assertEqual([0 if x == bits(-0.0) else x for x in a],
                                     [0 if x == bits(-0.0) else x for x in oracle])
                    if i == len(fixtures) - 1:
                        self.assertEqual(a, oracle)
        for program in (read_program(IR), read_program(IR).optimize()):
            result = run(program, [(math.inf, 1, 2), (1e300, 2, 3), (math.nan, 2, 3)], 2)
            self.assertEqual(result, [0x7ff8000000000000] * 12)


@unittest.skipUnless(LINUX, "closed x86-64 application profile")
class Budgets(unittest.TestCase):
    def test_region_escape_and_zero_budgets(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            program = root / "Escape.hs"
            program.write_text("""module Escape where
main :: Effect [Console,State] ()
main = do
  word <- readInt
  saved <- withRegion 64 (newRef (f64FromBits word))
  result <- readRef saved
  printInt (f64ToBits result)
""")
            exe = root / "escape"
            result = compiler("-O0", "--json", program, "-o", exe, cwd=tmp)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("escapes region", result.stdout + result.stderr)
            self.assertFalse(exe.exists())
            for option in ("--max-stack=0", "--max-call-depth=0"):
                with self.assertRaises(ValueError):
                    build(LOSS, root / "denied", limits=[option])
                self.assertFalse((root / "denied").exists())

    def test_closed_profile(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            verifier = HERE.parents[1] / "qa/profile/verify.py"
            for path, name in ((POLYNOMIAL, "f"), (IR, None)):
                bundle = root / path.stem
                row = build(path, bundle, name=name, limits=["--no-alloc"])["evaluation"]
                exe, evidence = bundle / "application", bundle / "closed.json"
                cmd = [sys.executable, "-B", verifier, bundle / "Kernel.hs", "-o", exe,
                       "--entry", "ad_eval", "--safe", "--no-alloc", "--bounded",
                       "--max-stack", str(row["stack_bytes"]), "--max-region", "0",
                       "--emit-verification-report", evidence]
                subprocess.run(cmd, check=True, timeout=90)
                report = json.loads(evidence.read_text())
                self.assertEqual(report["entry"], "ad_eval")
                self.assertEqual(report["status"], "statically_established")
                self.assertEqual(report["artifact_sha256"], hashlib.sha256(exe.read_bytes()).hexdigest())
                self.assertEqual(report["source_sha256"], row["source_sha256"])

    def test_entry_bounds_and_atomic_publish(self):
        with tempfile.TemporaryDirectory() as tmp:
            for path, name, ref in [(POLYNOMIAL, "f", False), (IR, None, False), (LOSS, None, True)]:
                root = Path(tmp) / path.name
                opts = dict(name=name, reference=ref)
                report = build(path, root / "proven", **opts)["evaluation"]
                image = root / "proven/kernel"
                self.assertEqual(report["sha256"], hashlib.sha256(image.read_bytes()).hexdigest())
                for field, file in (("mir", "kernel.mir"), ("llvm", "kernel.ll"), ("source", "Kernel.hs")):
                    contents = (root / "proven" / file).read_bytes()
                    self.assertEqual(report[field + "_sha256"], hashlib.sha256(contents).hexdigest())
                caps = dict(stack=report["stack_bytes"], region=report["region_bytes"],
                            call_depth=report["call_depth"], region_depth=report["region_depth"])
                self.assertEqual(report["no_alloc"], not ref)
                self.assertEqual(caps["region"], 48 if ref else 0)

                def limits(values):
                    return [f"--max-{key.replace('_', '-')}={value}" for key, value in values.items()]

                exact = limits(caps) + ([] if ref else ["--no-alloc"])
                build(path, root / "exact", limits=exact, **opts)
                for k, value in caps.items():
                    if value:
                        with self.assertRaises(ValueError):
                            build(path, root / k, limits=limits(dict(caps, **{k: value - 1})), **opts)
                        self.assertFalse((root / k).exists())
                if ref:
                    with self.assertRaises(ValueError):
                        build(path, root / "denied", limits=["--no-alloc"], **opts)
                    self.assertFalse((root / "denied").exists())
                with self.assertRaisesRegex(ValueError, "already exists"):
                    build(path, root / "proven", limits=["--max-stack=0"], **opts)
                self.assertEqual(report["sha256"], hashlib.sha256(image.read_bytes()).hexdigest())
                if name:
                    llvm = (root / "proven/kernel.ll").read_text()
                    mir = (root / "proven/kernel.mir").read_text()
                    self.assertIn("Kernel_derivative", mir)
                    self.assertNotRegex(mir, r"(Reverse|TensorAD|DerivativeIR|alloc|trace)")
                    self.assertIn("ad_eval", llvm)
                    self.assertNotRegex(llvm, r"(?:Reverse|TensorAD|DerivativeIR|fast_rt_list_alloc)")
                print(path.name, json.dumps(caps, sort_keys=True), flush=True)


if __name__ == "__main__":
    unittest.main()
