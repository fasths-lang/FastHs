"""Resolve and run local packages using the real FastHs compiler and no network."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest

ROOT = Path(__file__).resolve().parents[1]
CLI = ROOT/"tools/fhspkg.py"
sys.path.insert(0, str(CLI.parent))
import fhspkg


def write(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value), encoding="utf-8")


class Packages(unittest.TestCase):
    def setUp(self):
        tmp = TemporaryDirectory(prefix="FastHs packages ")
        self.addCleanup(tmp.cleanup)
        base = Path(tmp.name)
        self.project = base/"my project"
        self.registry = base/"local registry"
        self.lock = self.project/"fhs.lock"
        self.exe = self.project/("probe.exe" if os.name == "nt" else "probe")
        write(self.project/"fhs.json", {"dependencies": {"demo": ">=1.0.0,<2.0.0"}})
        (self.project/"Main.hs").write_text(
            "module Main where\nimport Demo\nmain :: IO ()\nmain = printInt answer\n")
        self.release("core", "1.0.0", {}, "Local/Core", "base :: Int\nbase = 41")
        self.release("demo", "1.0.0", {"core": "1.0.0"}, "Demo",
                     "import Local.Core\nanswer :: Int\nanswer = base+1")
        self.cli("index", self.registry)

    def release(self, name, ver, deps, module, body):
        root = self.registry/name/ver
        write(root/"fhs.json", {"name": name, "version": ver, "dependencies": deps})
        path = root/"src"/(module+".hs")
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("module "+module.replace("/", ".")+" where\n"+body+"\n", encoding="utf-8")
        return path

    def cli(self, *args, fail=False):
        p = subprocess.run([sys.executable, "-B", CLI, "--project", self.project, *args],
                           capture_output=True, text=True, timeout=90)
        self.assertEqual(p.returncode, 1 if fail else 0, (args, p.stdout[:300], p.stderr[-500:]))
        result = json.loads(p.stdout)
        if fail:
            self.assertEqual(result["status"], "error")
            return result["reason"]
        return result

    def check_app(self, value):
        report = self.cli("build", "Main.hs", "-o", self.exe)
        self.assertEqual(report["status"], "proven")
        self.assertTrue(report["binary_written"])
        self.assertEqual(subprocess.check_output([self.exe], timeout=5).strip(), str(value).encode())
        return report["binary_sha256"]

    def test_offline_restore_and_rollback(self):
        pinned = self.cli("lock", self.registry)
        first = self.lock.read_bytes()
        before = self.check_app(42)
        self.release("demo", "1.10.0", {}, "Demo", "answer :: Int\nanswer = 99")
        self.release("demo", "1.2.0", {}, "Demo", "answer :: Int\nanswer = 2")
        self.release("demo", "2.0.0", {}, "Demo", "answer :: Int\nanswer = 3")
        self.cli("index", self.registry)
        self.assertEqual(self.cli("check"), pinned)
        self.assertEqual(self.cli("update", self.registry)["packages"], {"demo": "1.10.0"})
        self.check_app(99)
        self.assertEqual(self.cli("rollback"), pinned)
        self.assertEqual(self.lock.read_bytes(), first)
        (self.project/".fhspkg").rename(self.project/"old-cache")
        self.cli("check", fail=True)
        self.assertEqual(self.cli("restore", self.registry), pinned)
        self.registry.rename(self.registry.with_name("unavailable"))
        self.assertEqual(self.cli("check"), pinned)
        after = self.check_app(42)
        if sys.platform.startswith("linux"):
            self.assertEqual(before, after)

    def test_backtrack_and_conflict(self):
        self.release("demo", "1.1.0", {"core": ">=2.0.0"}, "Demo", "answer = 0")
        self.cli("index", self.registry)
        self.assertEqual(self.cli("lock", self.registry)["packages"]["demo"], "1.0.0")
        original = self.lock.read_bytes()
        write(self.project/"fhs.json", {"dependencies": {"demo": "1.1.0", "core": "1.0.0"}})
        self.assertIn("conflict for core", self.cli("update", self.registry, fail=True))
        self.assertEqual(original, self.lock.read_bytes())
        self.assertIn("outdated", self.cli("check", fail=True))

    def test_modified_sources(self):
        src = self.registry/"demo/1.0.0/src/Demo.hs"
        src.write_text("module Demo where\nanswer = 7\n")
        self.assertIn("registry changed", self.cli("lock", self.registry, fail=True))
        self.assertFalse(self.lock.exists())
        self.cli("index", self.registry)
        self.cli("lock", self.registry)
        cached = next((self.project/".fhspkg").glob("*/Demo.hs"))
        cached.write_text("module Demo where\nanswer = 9\n")
        self.assertIn("cache mismatch", self.cli("build", "Main.hs", "-o", self.exe, fail=True))
        self.assertFalse(self.exe.exists())

    def test_cycle_and_ambiguous_exports(self):
        self.release("core", "1.0.0", {"demo": "*"}, "Local/Core", "base = 1")
        self.cli("index", self.registry)
        self.assertIn("cycle", self.cli("lock", self.registry, fail=True))
        self.release("core", "1.0.0", {}, "Demo", "answer = 0")
        self.cli("index", self.registry)
        self.assertIn("ambiguous", self.cli("lock", self.registry, fail=True))

    def test_invalid_data(self):
        for text in ("1", "1.0", "1.2.3,", "<1.2.3,>?", "01.0.0", "^1.2.3"):
            with self.assertRaises(ValueError):
                fhspkg.accepts("1.2.3", text)
        self.assertTrue(fhspkg.accepts("1.2.3", ">1.2.0, <=1.2.3"))
        self.assertTrue(fhspkg.accepts("1.2.3", "==1.2.3"))
        self.assertFalse(fhspkg.accepts("1.2.3", ">1.2.3"))
        for field, bad in [("name", "../demo"), ("files", {"../Demo.hs": "0"*64})]:
            pkg = fhspkg.read(self.registry/"index.json")["packages"][0]
            pkg[field] = bad
            with self.assertRaises(ValueError):
                fhspkg.validate_package(pkg)
        (self.project/"fhs.json").write_text('{"dependencies": {}, "dependencies": {}}')
        self.assertIn("duplicate key", self.cli("lock", self.registry, fail=True))


if __name__ == "__main__":
    unittest.main()
