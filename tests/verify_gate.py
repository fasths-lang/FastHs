"""End-to-end controls for the mandatory Z3 step. Also runs from tests/run.py."""

import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]
import z3
from contracts import expression
from executor import Executor
from ir import functions

DRIVER = ROOT / "tools/verify/driver.py"
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))

PROGRAM = """module Ops where
ratio :: Int -> Int -> Int
ratio x y = (x `quot` y) + (x `rem` y)
foreign export ccall "ratio" ratio :: Int -> Int -> Int
negateBool :: Bool -> Bool
negateBool x = not x
foreign export ccall "invert" negateBool :: Bool -> Bool
shift :: Int -> Int -> Int
shift x y = shlI x y
foreign export ccall "shift" shift :: Int -> Int -> Int
loop :: Int -> Int
loop x = if x == 0 then 0 else loop (x-1)
foreign export ccall "loop" loop :: Int -> Int
main :: IO ()
main = withRegion 1024 (printInt (ratio 50 4))
"""
LAWS = [
    dict(entry="ratio", inputs=["x", "y"], requires="y == 1", ensures="result == x"),
    dict(entry="invert", inputs=["b"], ensures="result == (not b)"),
    dict(entry="shift", inputs=["x", "y"], ensures="result == x << y"),
]


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Verification(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory(prefix="FastHs proof ")
        self.addCleanup(directory.cleanup)
        self.tmp = Path(directory.name)
        self.src = self.tmp / "Ops.hs"
        self.src.write_text(PROGRAM)
        self.spec = self.tmp / "Ops.hs.contracts.json"
        self.app = self.tmp / ("proof app" + EXT)
        self.ir = self.tmp / "proof app.ll"
        self.no_link = dict(ENV, CLANG=str(self.tmp / "must-not-invoke-clang"))

    def write(self, *contracts):
        self.spec.write_text(json.dumps(dict(version=1, contracts=contracts)))

    def run_json(self, command, expected, env=ENV):
        proc = subprocess.run(command, env=env, cwd=self.tmp, capture_output=True, timeout=45)
        self.assertEqual(proc.returncode, 0 if expected == "proven" else 2,
                         (proc.stderr, proc.stdout))
        report = json.loads(proc.stdout)
        self.assertEqual(report["status"], expected, report)
        self.assertEqual(report["ir_sha256"], digest(self.ir))
        if expected != "proven":
            self.assertFalse(report["binary_written"])
        return report

    def compile(self, expected, *args, env=ENV):
        return self.run_json([FHS, *args, "--json", self.src, "-o", self.app], expected, env)

    @unittest.skipUnless(sys.platform == "linux", "Linux native link inputs")
    def test_verified_source_and_rejected_link_inputs(self):
        self.src.write_text('''module Main where
foreign import ccall "answer" answer :: IO Int
main :: IO ()
main = answer >>= printInt
''')
        source = self.tmp / "answer.c"
        source.write_text("#include <stdint.h>\nint64_t answer(void) { return 42; }\n")
        self.compile("proven", "-O2", source)
        self.assertEqual(subprocess.check_output([self.app]).strip(), b"42")
        self.app.unlink()
        (self.tmp / "lib").mkdir()
        for extra in ("-Llib", "-lstdc++", "-Wl,--as-needed", "vendor.o", "vendor.a",
                      "vendor.so", "vendor.dylib"):
            with self.subTest(extra=extra):
                report = self.compile("unsupported", "-O2", source, extra)
                self.assertIn("no native stack evidence for link input " + extra, report["reason"])
                self.assertIn("separate process", report["reason"])
                self.assertFalse(self.app.exists())

    @unittest.skipUnless(sys.platform == "linux", "Linux effective file owner")
    def test_effective_uid_for_private_file(self):
        self.src.write_text('''module Main where
foreign import ccall "process_uid" processUid :: IO Int
foreign import ccall "owner_matches" ownerMatches :: Int -> IO Int
main :: IO ()
main = do
  uid <- processUid
  mine <- ownerMatches uid
  other <- ownerMatches (uid + 1)
  if mine == 1 && other == 0 then printInt uid else exitWith 1
''')
        adapter = self.tmp / "uid.c"
        adapter.write_text("""#include <fcntl.h>
#include <stdint.h>
#include <sys/stat.h>
#include <unistd.h>
int64_t process_uid(void) { return (int64_t)geteuid(); }
int64_t owner_matches(int64_t uid) {
    int fd = open("private", O_RDONLY | O_NOFOLLOW);
    if (fd < 0) return -1;
    struct stat st;
    int ok = fstat(fd, &st) == 0;
    close(fd);
    return ok ? (int64_t)st.st_uid == uid : -1;
}
""")
        (self.tmp / "private").touch(mode=0o600)
        report = self.compile("proven", "-O2", "-Wall", adapter)
        self.assertIn("geteuid@plt", report["native_stack"]["entries"]["fast_main"]["external_calls"])
        self.assertEqual(int(subprocess.check_output([self.app], cwd=self.tmp)), os.geteuid())
        self.app.unlink()
        adapter.write_text(adapter.read_text().replace("geteuid()", "getegid()"))
        denied = self.compile("unsupported", "-O2", adapter)
        self.assertIn("getegid@plt", denied["reason"])
        self.assertFalse(self.app.exists())

    def test_remaining_region_bytes(self):
        self.src.write_bytes((ROOT / "tests/region_bytes.hs").read_bytes())
        restricted = subprocess.run([FHS, "--safe", "-S", self.src, "-o", self.ir],
                                    env=ENV, cwd=self.tmp, capture_output=True)
        self.assertEqual(restricted.returncode, 1)
        self.assertIn(b"unverified foreign imports", restricted.stderr)
        for level in ("-O0", "-O2"):
            with self.subTest(level=level):
                report = self.compile("proven", level, "-Wall")
                self.assertEqual(report["native_stack"]["entries"]["fast_main"]["status"], "proven")
                ir = self.ir.read_text()
                for call in ("call ptr @fh_alloc(", "call void @fast_rt_str_alloc(",
                             "call i64 @fhs_remaining_region_bytes("):
                    self.assertIn(call, ir)
                for size in (1, 7, 8, 9, 17, 2048):
                    result = subprocess.check_output([self.app], input=f"{size}\n".encode())
                    self.assertEqual(result.strip(), b"1")
                self.assertEqual(subprocess.run([self.app], input=b"0\n").returncode, 6)
                overflow = subprocess.run([self.app], input=b"2049\n", capture_output=True)
                self.assertEqual(overflow.returncode, 1)
                self.assertIn(b"region capacity exceeded", overflow.stderr)

    def test_inline_step_induction_and_counterexamples(self):
        program = PROGRAM + ('step :: Int -> Int\nstep x = x + 1\n'
                             'foreign export ccall "step" step :: Int -> Int\n')
        law = dict(entry="step", inputs=["x"], state="x", requires="x == 0",
                   invariant="0 <= x and x <= 10", guard="x < 10", ensures="x == 10")
        self.write(LAWS[1])

        def check(status, **change):
            self.src.write_text("-- fhs-contract " + json.dumps(dict(law, **change)) + "\n" + program)
            return self.compile(status, "--require-contracts", "--entry=step")

        report = check("proven")
        self.assertEqual(report["contracts"], 2)
        self.assertEqual(report["annotations"][0]["line"], 1)
        self.assertTrue({"invariant initialization", "invariant preservation",
                         "loop step returns without a trap", "loop exit postcondition"} <=
                        {q["property"] for q in report["queries"] if q["result"] == "unsat"})
        for name, change, witness in [
                ("invariant initialization", dict(requires="x == -1"), -1),
                ("invariant preservation", dict(guard="x <= 10"), 10),
                ("loop exit postcondition", dict(ensures="x == 9"), 10),
                ("defined guard", dict(guard="quot(1,x) == 0"), 0),
                ("defined invariant", dict(invariant="quot(1,10-x) >= 0 and x >= 0 and x <= 10"), 9)]:
            with self.subTest(name=name):
                err = check("counterexample", **change)
                self.assertEqual((err["property"], err["inputs"]["x"]), (name, witness))
                self.assertEqual(err["location"]["line"], 1)
        check("invalid_precondition", requires="False")
        check("unsupported", state="absent")
        check("unsupported", invariant="result < 11")
        check("unsupported", invariant="x ==")

    def test_bad_inline_contracts_are_not_skipped(self):
        for annotation in ('{"entry":"ratio","entry":"shift"}', '[]', '', '{"entry":'):
            self.src.write_text(PROGRAM + "  -- fhs-contract " + annotation + "\n")
            err = self.compile("unsupported", env=self.no_link)
            self.assertEqual(err["location"]["column"], 3)
            self.assertEqual(err["location"]["line"], len(PROGRAM.splitlines())+1)

    def test_normal_output_and_no_link_modes(self):
        self.write(*LAWS)
        self.compile("tool_error", "verify", "--entry", "ratio", env=self.no_link)
        data = self.compile("proven", "verify", "--entry", "ratio")
        self.assertFalse(self.app.exists())
        self.assertFalse(data["binary_written"])
        self.assertEqual(data["contracts"], 3)
        self.assertEqual(data["specifications"][0]["sha256"], digest(self.spec))
        self.assertGreaterEqual(data["baseline"]["integer_sites"], 3)
        self.assertGreaterEqual(data["baseline"]["region_calls"], 2)
        laws = [q["result"] for q in data["queries"] if not q["property"].startswith("native stack")]
        self.assertEqual(laws[-9:], ["sat", "unsat", "unsat"] * 3)
        self.assertEqual(data["native_stack"]["status"], "proven")
        linked = self.compile("proven", "--require-contracts")
        self.assertEqual(linked["binary_sha256"], digest(self.app))
        self.assertEqual(subprocess.check_output([self.app]).strip(), b"14")
        self.write(dict(LAWS[0], ensures="result != x"))
        bad = self.compile("counterexample", env=self.no_link)
        self.assertEqual(bad["inputs"]["y"], 1)
        self.assertEqual(bad["actual"], bad["inputs"]["x"])
        self.assertEqual(linked["binary_sha256"], digest(self.app))
        self.spec.unlink()
        self.compile("tool_error", env=self.no_link)
        self.assertEqual(linked["binary_sha256"], digest(self.app))
        self.assertFalse(list(self.tmp.glob(".fhs-*")))

    def test_preconditions_effects_and_missing_specs(self):
        self.compile("unsupported", "--require-contracts")
        self.compile("tool_error", "--contract=missing.json")
        self.write(dict(LAWS[0], requires="x < x"))
        self.compile("invalid_precondition")
        self.write(dict(entry="loop", inputs=["x"], ensures="result == 0"))
        self.compile("unsupported")
        self.write(dict(LAWS[0], ensures="__import__('os').getpid() > 0"))
        self.compile("unsupported")
        self.write(dict(LAWS[0], entry="unknown"))
        self.compile("unsupported")
        self.spec.write_text('{"version":1,"contracts":[],"contracts":[]}')
        self.compile("unsupported")
        self.assertFalse(self.app.exists())

    def test_traps_and_multiple_files(self):
        extra = self.tmp / "extra spec.json"
        self.write(LAWS[1])
        self.spec.replace(extra)
        for x, y in [(1, 0), (-(1 << 63), -1)]:
            self.write(dict(LAWS[0], requires=f"x == {x} and y == {y}", ensures="True"))
            report = self.compile("counterexample", "--entry=invert", "--contract", extra)
            self.assertEqual(report["property"], "returns without a trap")
            self.assertEqual(report["inputs"], dict(x=x, y=y))
            self.assertEqual(len(report["specifications"]), 2)
        self.assertFalse(self.app.exists())

    def test_automatic_law_wraparound_and_ir_only(self):
        self.src.write_text('''module Ops where
law :: Int -> Bool
law x = x + 1 > x
foreign export ccall "fhs_assert_monotone" law :: Int -> Bool
main :: IO ()
main = return ()
''')
        result = self.compile("counterexample", env=self.no_link)
        self.assertEqual(result["inputs"], {"x0": (1 << 63) - 1})
        self.assertFalse(result["actual"])
        self.ir.unlink()
        subprocess.run([FHS, "-S", self.src, "-o", self.app], check=True, env=self.no_link)
        self.assertTrue(self.ir.exists())
        self.assertFalse(self.app.exists())
        self.src.write_text(self.src.read_text().replace("x + 1 > x", "x + 1 - 1 == x"))
        self.compile("proven", "--require-contracts")

    def test_counter_mutation(self):
        original = ROOT / "qa/profile/zero.hs"
        shutil.copy(str(original) + ".contracts.json", self.spec)
        self.src.write_bytes(original.read_bytes())
        self.compile("proven", "verify", "--safe", "--mir-passes=all")
        self.src.write_text(original.read_text().replace("min 1000000", "min 1000001"))
        bad = self.compile("counterexample", "--safe", env=self.no_link)
        self.assertEqual(bad["entry"], "qa_update")
        state, op, amount = (bad["inputs"][n] for n in ("state", "op", "amount"))
        self.assertEqual(op, 0)
        self.assertTrue(0 <= state <= 1000000 and 0 <= amount <= 65535)
        self.assertEqual(bad["actual"], min(1000001, state + amount))
        self.assertGreater(bad["actual"], 1000000)
        self.assertFalse(self.app.exists())

    def test_byte_abi_and_io_are_not_boolean_laws(self):
        self.src.write_text('''module Ops where
import Foreign
eight :: Word8 -> Word8
eight x = x
foreign export ccall "byte" eight :: Word8 -> Word8
identityIO :: Int -> IO Int
identityIO x = return x
foreign export ccall "identityIO" identityIO :: Int -> IO Int
main :: IO ()
main = return ()
''')
        for entry in ("byte", "identityIO"):
            self.write(dict(entry=entry, inputs=["x"], ensures="result == x"))
            self.compile("unsupported", env=self.no_link)
        self.assertFalse(self.app.exists())

    def test_every_partial_integer_opcode_reaches_the_solver(self):
        self.compile("proven", "verify")
        original = self.ir.read_text()
        for opcode in ("ashr", "lshr", "shl", "sdiv", "srem", "udiv", "urem"):
            with self.subTest(opcode=opcode):
                count = 64 if opcode.endswith("shr") or opcode == "shl" else 0
                fn = f"""define internal i64 @probe(i64 %x) {{
entry:
  %result = {opcode} i64 %x, {count} ; must be checked
  ret i64 %result
}}
"""
                self.ir.write_text(original + "\n" + fn)
                report = self.run_json([sys.executable, "-I", "-B", DRIVER, "--source", self.src,
                                        "--ir", self.ir, "--json", "--"], "counterexample")
                self.assertEqual(report["entry"], "probe")
        self.assertFalse(self.app.exists())

    def test_wide_shift_counts_are_checked_at_their_own_width(self):
        self.compile("proven", "verify")
        original = self.ir.read_text()
        for count, status in [("64", "proven"), ("127", "proven"), ("128", "counterexample"),
                              ("-1", "counterexample"), ("%x", "unsupported")]:
            with self.subTest(count=count):
                self.ir.write_text(original + f"""
define internal i128 @wide(i128 %x) {{
entry:
  %result = lshr i128 %x, {count}
  ret i128 %result
}}
""")
                self.run_json([sys.executable, "-I", "-B", DRIVER, "--source", self.src,
                               "--ir", self.ir, "--json", "--ir-only", "--"], status)
        self.assertFalse(self.app.exists())

    def test_rotation_contract_cost_and_semantics(self):
        x, n = z3.BitVecs("arg0 arg1", 64)
        result = z3.LShR(x, n & 63) | (x << ((0 - n) & 63))
        law = "result == ror(x,n) == rol(x,-n) == (lshr(x,n) | (x << -n))"
        # Use a deterministic work limit instead of timing the CI machine.
        solver = z3.SolverFor("QF_BV")
        solver.set(rlimit=100_000)
        solver.add(z3.Not(expression(law, dict(x=x, n=n, result=result), [])))
        self.assertEqual(solver.check(), z3.unsat)

        # Cross-check both operators against Z3's built-ins with a fixed
        # distance. The upper 58 bits stay symbolic, including the sign bit.
        high = z3.BitVec("high", 58)
        for count in range(64):
            distance = z3.Concat(high, z3.BitVecVal(count, 6))
            env = dict(x=x, n=distance, left=z3.RotateLeft(x, count), right=z3.RotateRight(x, count))
            oracle = z3.SolverFor("QF_BV")
            oracle.add(z3.Not(expression("rol(x,n) == left and ror(x,n) == right", env, [])))
            self.assertEqual(oracle.check(), z3.unsat, count)

    def test_signed_division_contract_work_budget(self):
        # Use the emitted control flow, including both the -1 and normal remainder paths.
        self.compile("proven", "verify")
        x, y = z3.BitVecs("arg0 arg1", 64)
        returns, result = Executor(functions(self.ir.read_text())).call("ratio", [x, y])
        inputs = dict(x=x, y=y, result=result)
        domain = expression("y != 0 and (x != -9223372036854775808 or y != -1)", inputs, [])
        for law in ("result == quot(x,y) + rem(x,y)", "quot(x,y) + rem(x,y) == result"):
            with self.subTest(law=law):
                solver = z3.SolverFor("QF_BV")
                solver.set(rlimit=100_000)
                solver.add(z3.And(domain, returns, z3.Not(expression(law, inputs, []))))
                self.assertEqual(solver.check(), z3.unsat)

        # Wrong results on each return path and the two traps must still fail.
        for x0, y0, post in [(37, -1, "result == -36"), (37, 4, "result == 9"),
                             (37, 0, "True"), (-(1 << 63), -1, "True")]:
            with self.subTest(x=x0, y=y0):
                self.write(dict(entry="ratio", inputs=["x", "y"],
                                requires=f"x == {x0} and y == {y0}", ensures=post))
                report = self.compile("counterexample", "verify")
                self.assertEqual(report["inputs"], {"x": x0, "y": y0})
                self.assertEqual(report["property"], "returns without a trap" if post == "True" else post)

    def test_guarded_equality_matches_word_equality(self):
        # Independent symbolic leaves cover both branches and the unsplit tail.
        a, b, c, d = z3.Bools("a b c d")
        x, y, z, u, v, expected = z3.BitVecs("x y z u v expected", 64)
        value = z3.If(a, z3.If(b, x, y), z3.If(c, z, z3.If(d, u, z3.If(b, v, x))))
        for law in ("result == expected", "expected == result"):
            modeled = expression(law, dict(result=value, expected=expected), [])
            oracle = z3.SolverFor("QF_BV")
            oracle.add(modeled != (value == expected))
            self.assertEqual(oracle.check(), z3.unsat, law)

    def test_integer_and_bit_contracts(self):
        self.src.write_text(PROGRAM + """
counts :: Int -> Int
counts x = primPopCount x + primLeadingZeros x + primTrailingZeros x
foreign export ccall "counts" counts :: Int -> Int
rotateBits :: Int -> Int -> Int
rotateBits x n = orI (shrI x n) (shlI x (negate n))
foreign export ccall "rotateBits" rotateBits :: Int -> Int -> Int
upper :: Int -> Int -> Int
upper a b = primUMulHigh a b
foreign export ccall "upper" upper :: Int -> Int -> Int
unsigned :: Int -> Int -> Int
unsigned a b = uquotI a b + uremI a b
foreign export ccall "unsigned" unsigned :: Int -> Int -> Int
""")
        count = dict(entry="counts", inputs=["x"])
        self.write(
            dict(**count, ensures="result == ctlz(x) + cttz(x) + ctpop(x)"),
            dict(**count, requires="x == 0", ensures="result == 128"),
            dict(**count, requires="x == -1", ensures="result == 64"),
            dict(entry="rotateBits", inputs=["x", "n"],
                 ensures="result == ror(x,n) == rol(x,-n) == (lshr(x,n) | (x << -n))"),
            dict(entry="upper", inputs=["x", "y"], ensures="result == umulHigh(x,y)"),
            dict(entry="unsigned", inputs=["x", "y"], requires="ugt(y,0) and ule(1,y)",
                 ensures="result == uquot(x,y) + urem(x,y) and ult(0,y) and uge(y,1)"),
            dict(entry="ratio", inputs=["x", "y"],
                 requires="y != 0 and (x != -9223372036854775808 or y != -1)",
                 ensures="result == quot(x,y) + rem(x,y)"),
            dict(**count, requires="x == 0 or uquot(x,x) == 1",
                 ensures="(rem(x,-1) if x != 0 else 0) == 0"))
        self.compile("proven", "verify")
        original = self.ir.read_text()
        self.assertIn("@llvm.cttz.i64", original)
        mutant = re.sub(r"(@llvm\.cttz\.i64\(i64 [^,]+, i1 )false", r"\1true", original)
        self.assertNotEqual(mutant, original)
        self.ir.write_text(mutant)
        self.run_json([sys.executable, "-I", "-B", DRIVER, "--source", self.src,
                       "--ir", self.ir, "--json", "--ir-only", "--"], "unsupported")
        for ensure in ["result == ctpop(x)", "uquot(0,x) == uquot(0,x)",
                       "quot(x,-1) == -x"]:
            self.write(dict(**count, ensures=ensure))
            self.compile("counterexample", env=self.no_link)
        self.write(dict(**count, requires="rem(1,x) == 0", ensures="True"))
        self.compile("counterexample", env=self.no_link)
        for expression in ["cttz(True) == 0", "rol(x) == x", "ult(x, result, 3)"]:
            self.write(dict(**count, ensures=expression))
            self.compile("unsupported", env=self.no_link)
        self.assertFalse(self.app.exists())

    def test_ir_mutations_and_missing_solver(self):
        self.compile("proven", "verify")
        original = self.ir.read_text()
        for before, after in [
            (r"icmp uge i64 %rem, %req", "icmp ule i64 %rem, %req"),
            (r"and i64 %sz1, -8", "and i64 %sz1, -4"),
            (r"call void @fast_rt_region_exit\(\)", ""),
            (r"and i64 (%\w+), 63", r"and i64 \1, 127"),
            (r"br i1 %\w+, label %quot_dz_", "br i1 false, label %quot_dz_"),
            (r"br i1 %\w+, label %quot_ovf_", "br i1 false, label %quot_ovf_"),
        ]:
            with self.subTest(before=before):
                mutant = re.sub(before, after, original, count=1)
                self.assertNotEqual(mutant, original)
                self.ir.write_bytes(mutant.replace("\n", "\r\n").encode("utf-8"))
                self.run_json([sys.executable, "-I", "-B", DRIVER, "--source", self.src,
                               "--ir", self.ir, "--json", "--"], "counterexample")
        self.ir.write_text(original)
        isolated = self.tmp / "isolated/tools/verify"
        shutil.copytree(DRIVER.parent, isolated)
        result = self.run_json([sys.executable, "-I", "-S", "-B", isolated / DRIVER.name,
                                "--source", self.src, "--ir", self.ir, "--json", "--"], "tool_error")
        self.assertIn("z3-solver", result["reason"])
        self.assertFalse(self.app.exists())

    def test_incremental_rechecks_specs(self):
        self.write(*LAWS)
        with subprocess.Popen([FHS, "--incremental", self.src, "-o", self.app], cwd=self.tmp,
                              env=ENV, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE) as proc:
            deadline = threading.Timer(60, proc.kill)
            deadline.start()
            try:
                for msg in (b"mir=miss", b"mir=hit"):
                    proc.stdin.write(b"build\n")
                    proc.stdin.flush()
                    self.assertIn(msg, proc.stdout.readline())
                self.app.unlink()
                self.write(dict(LAWS[0], ensures="result != x"))
                out, err = proc.communicate(b"build\n", timeout=30)
                self.assertEqual(proc.returncode, 2, (out, err))
                self.assertIn(b"counterexample", err)
                self.assertNotIn(b"built", out)
                self.assertFalse(self.app.exists())
            finally:
                deadline.cancel()
                if proc.poll() is None:
                    proc.kill()

    def test_inconclusive_solver_never_links(self):
        # Reproduce the unknown-result paths independently of CPU speed.
        self.compile("proven", "verify")
        control = """
import runpy, sys
from unittest.mock import patch
driver = runpy.run_path(sys.argv[1])
import z3
with patch.object(z3.Solver, "check", return_value=z3.unknown), \\
     patch.object(z3.Solver, "reason_unknown", return_value=sys.argv[2]), \\
     patch("subprocess.run", side_effect=AssertionError("unexpected link")):
    sys.exit(driver["main"](sys.argv[3:]))
"""
        for status, reason in (("timeout", "timeout"), ("unknown", "incomplete")):
            report = self.run_json([sys.executable, "-I", "-B", "-c", control, DRIVER,
                                    reason, "--source", self.src, "--ir", self.ir, "--json",
                                    "--", "clang", self.ir, "-o", self.app], status)
            self.assertEqual(report["queries"][-1]["result"], "unknown")
            self.assertFalse(self.app.exists())


if __name__ == "__main__":
    unittest.main()
