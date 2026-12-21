import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import run


class Replay(unittest.TestCase):
    def test_exact_boundaries(self):
        run.validate(self.measure(), 1025, 1, 10**9)

    def measure(self):
        return dict(events=1025, kinds=[200, 400, 25, 400], samples=2, elapsed_ns=10**9,
                    allocations=0, region_peak_bytes=0, region_depth=0)

    def test_reject_incomplete_or_allocating(self):
        for delta in (dict(events=1024), dict(samples=1), dict(kinds=[1]), dict(elapsed_ns=10**9-1),
                      dict(elapsed_ns=10**9+1), dict(allocations=1), dict(region_depth=1)):
            with self.subTest(delta=delta), self.assertRaises(ValueError):
                run.validate(dict(self.measure(), **delta), 1025, 1, 10**9)

    def test_existing_artifact_preserved(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "image"
            report = Path(d) / "replay.json"
            path.write_bytes(b"previous")
            for dest, code in ((report, 1), (path, 2)):
                proc = subprocess.run([sys.executable, run.__file__, "--report", dest, "--keep-executable", path],
                                      capture_output=True, timeout=10)
                self.assertEqual(proc.returncode, code, proc.stderr)
                self.assertEqual(path.read_bytes(), b"previous")
            self.assertEqual(json.loads(report.read_text())["status"], "failed")
            # A file created after preflight, while the program ran, also wins.
            with self.assertRaises(FileExistsError):
                run.retain(report, path, run.digest(report))
            self.assertEqual(path.read_bytes(), b"previous")

    def test_reject_changed_bytes(self):
        with tempfile.TemporaryDirectory() as d:
            source = Path(d) / "image"
            source.write_bytes(b"original")
            expected = run.digest(source)
            source.write_bytes(b"changed")
            with self.assertRaisesRegex(ValueError, "digest mismatch"):
                run.retain(source, Path(d) / "retained", expected)
            self.assertFalse((Path(d) / "retained").exists())

    def test_reproducible_image_in_two_checkouts(self):
        def exercise(root, work):
            work.mkdir()
            report, exe = work / "replay.json", work / "kept" / "image"
            cmd = [sys.executable, root / "qa/replay/run.py", "--events", "1025", "--seed", "419",
                   "--report", report, "--keep-executable", exe]
            proc = subprocess.run(cmd, env=dict(os.environ, TMPDIR=str(work)), capture_output=True, timeout=180)
            self.assertEqual(proc.returncode, 0, (proc.stdout, proc.stderr))
            data = json.loads(report.read_text())
            self.assertEqual(data["status"], "dynamically_tested")
            self.assertEqual(data["artifact_sha256"], run.digest(exe))
            self.assertEqual(data["replay_c_sha256"], run.digest(root / "qa/replay/replay.c"))
            self.assertNotEqual(data["llvm_ir_sha256"], data["instrumented_ir_sha256"])
            repeated = json.loads(subprocess.check_output([exe, "1025", "0", "419"], timeout=10))
            for key in ("events", "kinds", "samples", "checksum", "allocations", "region_peak_bytes", "region_depth"):
                self.assertEqual(data[key], repeated[key])
            return data

        with tempfile.TemporaryDirectory() as d:
            root = Path(d) / "different checkout"
            for name in ("bin/fhs", "qa/replay/run.py", "qa/replay/replay.c", "qa/runtime/instrument.py",
                         "qa/profile/zero.hs", "rt/fastrt.c", "rt/list.ll"):
                (root / name).parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(run.ROOT / name, root / name)
            for path in (run.ROOT / "rt").glob("*.inc"):
                shutil.copy2(path, root / "rt" / path.name)
            shutil.copytree(run.ROOT / "lib", root / "lib")
            first = exercise(run.ROOT, Path(d) / "first")
            second = exercise(root, Path(d) / "new tmp directory")
            for key in ("artifact_sha256", "llvm_ir_sha256", "instrumented_ir_sha256",
                        "replay_c_sha256", "compiler_sha256", "flags"):
                self.assertEqual(first[key], second[key])
