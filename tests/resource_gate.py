"""End-to-end static resource checks, also invoked by tests/run.py."""
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import subprocess
import tempfile
import threading
import unittest

ROOT = Path(__file__).resolve().parents[1]
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
LINUX = platform.system() == "Linux" and platform.machine() == "x86_64"
EXAMPLE = ROOT / "examples/resources/Meter.hs"
DYNAMIC = """module Sized where

run :: Int -> IO ()
run n = withRegion (8 + andI n 63) $ do
  x <- newRef n
  writeRef x 2

main :: IO ()
main = run 15
"""
LOOP = """module Loop where

go :: Int -> Int -> Int
go x y = if x <= 0 then y else go (x - 1) (y + x)
foreign export ccall "go" go :: Int -> Int -> Int

main :: IO ()
main = return ()
"""
OUTPUT = """say :: Int -> IO ()
say n = printInt n

main :: IO ()
main = say 4
"""


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Setup(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="FastHs resources ")
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.src = self.tmp / "Input.hs"
        self.src.write_text(DYNAMIC)
        self.sidecar = self.tmp / "Input.hs.resources.json"
        self.out = self.tmp / ("checked app.exe" if os.name == "nt" else "checked app")
        self.no_clang = dict(ENV, CLANG=str(self.tmp / "must-not-invoke-clang"))

    def build(self, *flags, status="proven", env=ENV):
        command = [FHS, *flags, "-O2", "--json", self.src, "-o", self.out]
        old = self.out.read_bytes() if self.out.exists() else None
        proc = subprocess.run(command, cwd=self.tmp, env=env, capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 0 if status == "proven" else 2, (proc.stderr, proc.stdout))
        report = json.loads(proc.stdout)
        self.assertEqual(report["status"], status, report)
        self.assertEqual(report["ir_sha256"], sha(self.tmp / "checked app.ll"))
        self.assertEqual(report["binary_written"], status == "proven" and "verify" not in flags)
        if report["binary_written"]:
            self.assertEqual(report["binary_sha256"], sha(self.out))
            if "resources" in report:
                self.assertEqual(report["resources"]["candidate_sha256"], sha(self.out))
        else:
            self.assertEqual(old, self.out.read_bytes() if self.out.exists() else None)
        self.assertFalse(list(self.tmp.glob(".fhs-*")))
        return report

    def policy(self, **limits):
        self.sidecar.write_text(json.dumps(dict(version=1, entries=[dict(entry="fast_main", **limits)])))


class Policy(Setup):
    def test_invalid_limits_do_not_invoke_clang(self):
        for flags in (("--bounded",), ("--max-stack=-1",), ("--max-memory", "oops"),
                      ("--max-region=9223372036854775808",), ("--resource-entry=absent",)):
            with self.subTest(flags=flags):
                self.build(*flags, status="unsupported", env=self.no_clang)
        for limits in (dict(max_stack=True), dict(max_regon=0), dict(no_blocking=False),
                       dict(max_region=3.5), dict(no_alloc="true")):
            with self.subTest(limits=limits):
                self.policy(**limits)
                self.build(status="unsupported", env=self.no_clang)
        self.sidecar.write_text('{"version":1,"entries":[],"entries":[{"entry":"fast_main"}]}')
        self.assertIn("duplicate", self.build(status="unsupported", env=self.no_clang)["reason"])

    def test_safe_mode_required(self):
        self.policy(no_blocking=True)
        for flag in ("-DIGNORE", "untrusted.o"):
            proc = subprocess.run([FHS, self.src, flag, "-o", self.out], env=ENV,
                                  capture_output=True, timeout=20)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(b"--safe", proc.stderr)
            self.assertFalse(self.out.exists())


class Resources(Setup):
    def example(self):
        for extension in ("", ".resources.json", ".contracts.json"):
            shutil.copy(str(EXAMPLE) + extension, str(self.src) + extension)

    def test_automatic_multi_entry_and_exact_image(self):
        self.example()
        report = self.build("--pool=4096")
        self.assertEqual(report["contracts"], 1)
        self.assertEqual(len(report["specifications"]), 2)
        subprocess.run([self.out], timeout=5, check=True)
        profile = report["resources"]
        self.assertEqual(profile["status"], "proven")
        self.assertEqual(profile["runtime_pool_bytes"], 4096)
        self.assertEqual(set(profile["entries"]), {"meter_step", "fast_main"})
        main, step = (profile["entries"][name] for name in ("fast_main", "meter_step"))
        self.assertTrue(step["no_alloc"] and step["no_blocking"] and step["no_heap"])
        self.assertFalse(main["no_alloc"])
        self.assertEqual((main["region_bytes"], main["region_depth"]), (32, 2))
        self.assertEqual(main["memory_bytes"], profile["load_segments"]["bytes"] + main["stack"]["bytes"])
        for item in (main, step):
            stack = item["stack"]
            self.assertEqual(stack["bytes"], sum(stack["frames"][f]["charged_bytes"]
                                                 for f in stack["critical_path"]))
            self.assertGreaterEqual(stack["call_depth"], len(stack["critical_path"]))
        again = self.build("verify", "--pool=4096")
        self.assertEqual(again["resources"]["entries"], profile["entries"])
        if LINUX:
            self.assertEqual(again["resources"]["candidate_sha256"], sha(self.out))

    def test_effect_erasure_preserves_native_resource_certificate(self):
        self.example()
        flags = ("verify", "--pool=4096")
        typed = self.build(*flags)
        source = self.src.read_text()
        self.assertEqual(source.count("Effect [State] ()"), 2)
        self.src.write_text(source.replace("Effect [State] ()", "IO ()"))
        legacy = self.build(*flags, "--allow-io")
        self.assertNotEqual(typed["source_sha256"], legacy["source_sha256"])
        self.assertEqual(typed["ir_sha256"], legacy["ir_sha256"])
        self.assertEqual(typed["resources"]["entries"], legacy["resources"]["entries"])
        main = typed["resources"]["entries"]["fast_main"]
        self.assertTrue(main["no_heap"])
        self.assertEqual((main["region_bytes"], main["region_depth"]), (32, 2))
        if LINUX:
            self.assertEqual(typed["resources"]["candidate_sha256"],
                             legacy["resources"]["candidate_sha256"])
        # A row annotation cannot grant additional capacity.
        refused = self.build(*flags, "--max-region=31", status="resource_limit")
        self.assertEqual((refused["bound"], refused["budget"]), (32, 31))

    def test_native_limits_at_and_below_bound(self):
        self.example()
        flags = ["--pool=4096", "--resource-entry", "fast_main"]
        profile = self.build("verify", *flags)["resources"]
        entry = profile["entries"]["fast_main"]
        limits = {"stack": entry["stack"]["bytes"], "call-depth": entry["stack"]["call_depth"],
                  "static": profile["load_segments"]["bytes"], "memory": entry["memory_bytes"],
                  "region-depth": 2, "region": 32}
        self.build("--bounded", *flags, *(f"--max-{k}={n}" for k, n in limits.items()))
        self.out.write_bytes(b"previous executable")
        for key, value in limits.items():
            with self.subTest(limit=key):
                result = self.build(*flags, f"--max-{key}={value-1}", status="resource_limit")
                self.assertEqual((result["bound"], result["budget"]), (value, value-1))
                self.assertEqual(result["property"], "max_" + key.replace("-", "_"))
        self.build(*flags, "--no-alloc", status="resource_limit", env=self.no_clang)

    def test_z3_size_interval_and_both_ends(self):
        result = self.build("verify", "--max-region=71", "--pool=71")
        size, = result["resources"]["size_intervals"]
        self.assertEqual((size["minimum"], size["maximum"]), (8, 71))
        self.assertEqual(result["queries"][-1]["result"], "unsat")
        self.assertTrue(any("resource bytes" in q["property"] and q["result"] == "unsat"
                            for q in result["queries"]))
        self.build("--resources", "--pool=70", status="resource_limit", env=self.no_clang)
        self.src.write_text(DYNAMIC.replace("8 + andI", "7 + andI"))
        self.build("--resources", status="resource_limit", env=self.no_clang)
        self.src.write_text(DYNAMIC.replace("8 + andI n 63", "n + 1"))
        self.build("--resources", status="unsupported", env=self.no_clang)

    def test_blocking_path_and_entry_scope(self):
        self.src.write_text(LOOP[:LOOP.index("main ::")] + OUTPUT)
        # All public roots include fast_main. Selecting an export covers only that call.
        blocked = self.build("--no-blocking", status="may_block", env=self.no_clang)
        self.assertEqual(blocked["call_path"][0], "fast_main")
        self.assertEqual(blocked["call_path"][-1], "fast_rt_print_int")
        selected = self.build("verify", "--resource-entry=go", "--no-alloc")
        self.assertEqual(list(selected["resources"]["entries"]), ["go"])
        self.policy(no_blocking=True)
        self.build("--resource-entry=go", status="may_block", env=self.no_clang)

    def test_tail_loop_and_unbounded_recursion(self):
        self.src.write_text(LOOP)
        result = self.build("verify", "--resources", "--mir-passes=all", "--no-alloc")
        self.assertTrue(result["resources"]["entries"]["go"]["loops"])
        self.src.write_text(LOOP.replace("else go (x - 1) (y + x)", "else x * go (x - 1) y"))
        result = self.build("--resources", status="unsupported", env=self.no_clang)
        self.assertIn("recursive", result["reason"])

    def test_bounded_algebra_kernels(self):
        self.src.write_text("""module Kernels where
series :: Int -> Int
series 0 = 2
series 1 = 3
series n = 2 * series (n-1) + 3 * series (n-2) + 5
foreign export ccall "series" series :: Int -> Int
pair :: Int -> Int
pair 0 = -1
pair 1 = 4
pair n = 2 * pair (n-1) + 3 * pair (n-2)
foreign export ccall "pair" pair :: Int -> Int
period :: Int -> Int -> Int
period i a = if i <= 0 then a else period (i-1) (a + rem i 6 * 3 + i)
foreign export ccall "period" period :: Int -> Int -> Int
main :: IO ()
main = return ()
""")
        self.build("verify", "--resource-entry=series", "--mir-passes=none",
                   status="unsupported", env=self.no_clang)
        checked = self.build("verify", "--no-alloc", "--max-region=0", "--max-stack=4096")
        for name in ("series", "period", "pair"):
            entry = checked["resources"]["entries"][name]
            self.assertTrue(entry["loops"] and entry["no_blocking"] and entry["no_alloc"])
            self.assertLessEqual(entry["stack"]["bytes"], 4096)

    def test_checked_empty_region_and_nesting(self):
        self.src.write_text("module Guard where\nmain :: IO ()\nmain = withRegion 25 (return ())\n")
        self.build("--no-alloc", status="resource_limit", env=self.no_clang)
        self.build("verify", "--mir-passes=regions", "--no-alloc", "--pool=25")
        self.build("--mir-passes=regions", "--no-alloc", "--pool=24",
                   status="resource_limit", env=self.no_clang)
        self.example()
        self.build("--pool=31", status="resource_limit", env=self.no_clang)
        self.src.write_text(self.src.read_text().replace("withRegion 24", "withRegion 25"))
        self.build("--pool=32", status="resource_limit", env=self.no_clang)

    def test_policies_are_additive_and_automatic_through_symlinks(self):
        self.policy(max_region=70)
        extra = self.tmp / "extra.json"
        extra.write_text('{"version":1,"entries":[{"entry":"fast_main","max_region":99}]}')
        self.build("--resource-contract", extra, "--max-region=100", status="resource_limit",
                   env=self.no_clang)
        self.policy(max_region=99)
        self.build("--max-region=70", "--max-region=99", status="resource_limit", env=self.no_clang)
        self.src = self.tmp / "Alias.hs"
        try:
            self.src.symlink_to("Input.hs")
        except OSError as exc:
            if getattr(exc, "winerror", 0) == 1314:
                self.skipTest("Windows symlink privilege unavailable")
            raise
        self.policy(max_region=70)
        self.build(status="unsupported", env=self.no_clang)
        self.build("--safe", status="resource_limit", env=self.no_clang)

    def test_hold_back_image_on_solver_and_tool_failures(self):
        self.example()
        self.out.write_bytes(b"previous executable")
        self.build("--resources", status="tool_error", env=dict(ENV, OPT=str(self.tmp / "absent")))
        self.build("--resources", status="tool_error", env=dict(ENV, OPT="/bin/true"))
        self.src.write_text(self.src.read_text().replace("state * 33", "state * 34"))
        self.build("--resources", status="counterexample", env=self.no_clang)

    def test_incremental_rereads_sidecar(self):
        self.policy(max_region=71)
        with subprocess.Popen([FHS, "--incremental", self.src, "-o", self.out], env=ENV,
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as proc:
            timer = threading.Timer(60, proc.kill)
            timer.start()
            try:
                for msg in (b"mir=miss", b"mir=hit"):
                    proc.stdin.write(b"build\n")
                    proc.stdin.flush()
                    self.assertIn(msg, proc.stdout.readline())
                before = sha(self.out)
                self.policy(max_region=70)
                out, err = proc.communicate(b"build\n", timeout=30)
                self.assertEqual(proc.returncode, 2, (out, err))
                self.assertIn(b"resource_limit", err)
                self.assertNotIn(b"built", out)
                self.assertEqual(sha(self.out), before)
            finally:
                timer.cancel()
                if proc.poll() is None:
                    proc.kill()


if __name__ == "__main__":
    unittest.main()
