"""Public compiler tests. Always exercise real defaults, even from legacy CI."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
WIN = os.name == "nt"
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if WIN else "fhs"))).resolve()
CELL = (ROOT / "tests/resources/cell.hs").read_text()
BOX = (ROOT / "tests/resources/box.hs").read_text()
PURE = "module Main where\nmain :: Effect [] ()\nmain = return ()\n"
LEGACY = PURE.replace("Effect []", "IO")


class ResourceDefaults(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.cwd = Path(tmp.name)
        self.env = dict(os.environ, FASTHS_DIR=str(ROOT))
        self.env.pop("FASTHS_COMPAT_FLAGS", None)
        self.exe = self.cwd / ("out.exe" if WIN else "out")

    def compile(self, source, *flags, fail=None, link=False, data=b""):
        (self.cwd / "Main.hs").write_text(source)
        output = self.exe if link else self.cwd / "test.ll"
        output.unlink(missing_ok=True)
        proc = subprocess.run([FHS, *flags, *([] if link else ["-S"]), "Main.hs", "-o", output],
                              cwd=self.cwd, env=self.env, input=data, capture_output=True, timeout=60)
        diagnostic = proc.stderr.decode(errors="replace")
        if fail is not None:
            self.assertNotEqual(proc.returncode, 0, diagnostic)
            self.assertIn(fail, diagnostic)
            self.assertFalse(output.exists())
        else:
            self.assertEqual(proc.returncode, 0, diagnostic)
            self.assertTrue(output.exists())
        return proc

    def test_deprecated_io_requires_explicit_grant(self):
        for flags in ((), ("--legacy-regions",), ("-O0",), ("--safe",)):
            self.compile(LEGACY, *flags, fail="IO is deprecated")
        opt = self.compile(LEGACY, "--allow-io")
        self.assertIn(b"deprecated", opt.stderr)
        self.compile(LEGACY.replace("IO ()", "FastPrelude.IO ()"), fail="deprecated")
        self.compile(PURE + "unused :: IO ()\nunused = return ()\n", fail="deprecated")
        self.compile(PURE + 's = "IO" -- IO\n{- IO {- IO -} -}\n')
        self.compile("module Main where\nmain = printInt 1\n")
        self.compile((ROOT / "tests/ok/effect_rows.hs").read_text())
        self.compile(LEGACY, "--incremental", data=b"build\n", fail="deprecated")
        self.compile(LEGACY, "--json", fail="deprecated", link=True)

    def test_import_and_preprocessor(self):
        (self.cwd / "Lib.hs").write_text("module Lib where\nrun :: IO ()\nrun = return ()\n")
        self.compile("module Main where\nimport Lib\nmain = run\n", fail="deprecated")
        self.compile(PURE + "#ifdef LOOSE\nx :: IO ()\nx = return ()\n#endif\n")
        self.compile(PURE + "#ifdef LOOSE\nx :: IO ()\nx = return ()\n#endif\n",
                     "-DLOOSE", fail="deprecated")

    def test_explicit_effects_and_transitive_pure_defaults(self):
        for flags in ((), ("--allow-io",), ("--mir-passes=all",), ("-O0",)):
            self.compile(BOX, *flags, fail="Main.make")
        self.compile(BOX, "--legacy-regions")
        self.compile(BOX.replace("make ::", "{-# NoAlloc #-}\nmake ::"),
                     "--legacy-regions", fail="MaxRegion 0")
        bounded = BOX.replace("make ::", "{-# MaxRegion 24 #-}\nmake ::")
        self.compile(bounded)
        self.compile(bounded.replace("24", "23"), fail="requires up to 24")
        transitive = bounded.replace("see (make n)", "wrapper n") + (
            "wrapper :: Int -> Int\nwrapper n = see (make n)\n")
        self.compile(transitive, fail="Main.wrapper")
        self.compile(transitive.replace("wrapper ::", "{-# MaxRegion 24 #-}\nwrapper ::"))
        self.compile(bounded.replace("24", "0"), "--incremental", data=b"build\n", fail="MaxRegion 0")
        self.compile(bounded, "--incremental", data=b"build\nbuild\nquit\n")
        self.compile(bounded.replace("Cell x End", "Cell x (make (x-1))"), fail="unknown bound")

    def test_budget_syntax_cannot_silently_opt_out(self):
        for text in ("MaxRegion", "MaxRegion -1", "MaxRegion 1 2", "NoAlloc 1",
                     "MaxRegion 1152921504606846977", "MaxRegion 18446744073709551640"):
            self.compile(BOX.replace("make ::", "{-# " + text + " #-}\nmake ::"), fail="expected")
        self.compile(BOX.replace("make ::", "{- nested {-# MaxRegion 24 #-} -}\nmake ::"),
                     fail="MaxRegion 0")
        self.compile(PURE + "{-# NoAlloc #-}\n", fail="top-level")
        self.compile(PURE + "{-# NoAlloc #-}\ndead :: Int\ndead = 1\n",
                     fail="no reachable specialization")
        self.compile(BOX.replace("make ::", "{-# NoAlloc #-}\nmake ::").replace(
            "make x =", "{-# MaxRegion 24 #-}\nmake x ="), fail="duplicate")

    def test_ref_placement_retains_capacity_and_updates(self):
        strict = CELL.replace("local ::", "{-# NoAlloc #-}\nlocal ::")
        self.compile(strict, "-O0", fail="MaxRegion 0")
        self.compile(strict, "-O2", "--mir-passes=none", fail="MaxRegion 0")
        self.compile(strict, "-O2")
        ir = (self.cwd / "test.ll").read_text()
        self.assertIn("%ref_local_cell_", ir)
        self.assertIn("call void @fast_rt_region_check(i64 8)", ir)
        for flags in (("-O0",), ("-O2",)):
            self.compile(CELL, *flags, link=True)
            for n in (0, -20, 37, 2**63-1):
                result = subprocess.run([self.exe], input=f"{n}\n".encode(), capture_output=True,
                                        timeout=5, check=True)
                self.assertEqual(int(result.stdout), (n+5+2**63) % 2**64 - 2**63)
        self.compile(CELL, "--pool=7", link=True)
        failed = subprocess.run([self.exe], input=b"3\n", capture_output=True, timeout=5)
        self.assertNotEqual(failed.returncode, 0)
        self.assertIn(b"region capacity", failed.stderr)
        self.compile(strict.replace("withRegion 8", "withRegion n"), fail="MaxRegion 0")
        self.compile(strict.replace("withRegion 8", "withRegion 7"), fail="MaxRegion 0")
        self.compile(strict.replace("readRef x\nmain", "if n > 0 then readRef x else return n\nmain"),
                     fail="MaxRegion 0")

    def test_entry_reports_and_explicit_gate(self):
        out = self.compile(PURE, "--json", link=True)
        report = json.loads(out.stdout)
        summary = report["resource_summary"]["fast_main"]
        self.assertTrue(summary["no_alloc"])
        self.assertEqual(summary["region_bytes"], 0)
        self.assertEqual(summary["native_stack_bytes"], report["native_stack"]["entries"]["fast_main"]["bytes"])
        self.assertNotIn("resources", report)
        closed = self.compile(PURE, "--json", "--no-alloc", "--max-region=0", link=True)
        self.assertEqual(json.loads(closed.stdout)["resource_summary"]["fast_main"]["basis"], "closed")
        unknown = self.compile(CELL, "--json", link=True)
        s = json.loads(unknown.stdout)["resource_summary"]["fast_main"]
        self.assertEqual(s["status"], "unknown")
        self.assertIsNone(s["no_alloc"])
        self.assertIsNone(s["region_bytes"])
        self.assertIn("reason", s)
        self.compile(CELL, "--no-alloc", link=True, fail="--safe rejects fast.readInt")


if __name__ == "__main__":
    unittest.main(verbosity=2)
