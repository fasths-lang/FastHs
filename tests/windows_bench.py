"""Negative controls for the Windows benchmark and the optional CUDA peer."""
import json
import math
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import Mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "bench"))
from windows import digest, frames, linear_samples, verified
from kuda import SIZES, cublas_rows


class WindowsBench(unittest.TestCase):
    def test_derivative_modes_at_block_boundaries(self):
        root = Path(__file__).resolve().parents[1]
        suffix = ".exe" if os.name == "nt" else ""
        with tempfile.TemporaryDirectory() as directory:
            for name in ("studio/Studio", "numerics/Bench"):
                app = Path(directory)/(Path(name).name + suffix)
                subprocess.run([root/("bin/fhs"+suffix), "-O2", "-march=native", "--recursion-limit=1024",
                                root/"bench"/(name+".hs"), "-o", app], cwd=root, check=True, timeout=90)
                studio = name.startswith("studio")
                for n in (7, 8, 15, 16, 17, 24, 31, 1027):
                    for task in range(2 if studio else 1):
                        points = (.25+(i/8388608 if task else (i%1024)/2048) for i in range(n))
                        want = math.fsum((1-x*x)/(1+x*x)**2 for x in points)
                        for mode in (range(5) if studio else (0, 8)):
                            data = f"{task}\n{n}\n{mode}\n" if studio else f"{mode}\n{n}\n"
                            fields = subprocess.check_output([app], input=data, text=True, timeout=30).split()
                            self.assertEqual(len(fields), 4)
                            for value in fields[1::2]:
                                self.assertTrue(math.isclose(float(value), want, rel_tol=2.e-11, abs_tol=1.e-12),
                                                (name, task, n, mode, value, want))

    def test_maximum_rgba_extent(self):
        root = Path(__file__).resolve().parents[1]
        suffix = ".exe" if os.name == "nt" else ""
        with tempfile.TemporaryDirectory() as tmp:
            checksums = set()
            for name, tasks in (("studio/Studio", [3]), ("flow/Buffer", [3, 6, 7])):
                app = Path(tmp)/(Path(name).name + suffix)
                subprocess.run([root/("bin/fhs"+suffix), "-O2", "--recursion-limit=1024",
                                root/"bench"/(name+".hs"), "-o", app], cwd=root, check=True, timeout=90)
                for task in tasks:
                    output = subprocess.check_output([app], input=f"{task}\n8388608\n0\n",
                                                     text=True, timeout=30).split()
                    self.assertEqual(len(output), 4 if name.startswith("studio") else 27)
                    checksums.update(output[1::2] if len(output) == 4 else output[2::2])
            self.assertEqual(len(checksums), 1)
            self.assertGreater(int(checksums.pop()), 0)

    def test_hash_and_status_are_both_required(self):
        with tempfile.TemporaryDirectory() as tmp:
            app = Path(tmp)/"app.exe"
            app.write_bytes(b"abc")
            report = app.with_suffix(".json")
            def record(status):
                report.write_text(json.dumps(dict(status=status, binary_sha256=digest(app))))
            record("unsupported")
            with self.assertRaises(ValueError):
                verified(app)
            record("proven")
            self.assertEqual(verified(app), app)
            app.write_bytes(b"changed")
            with self.assertRaises(ValueError):
                verified(app)

    def test_all_frames_checked_even_if_not_in_median(self):
        good = "100 29 "*4 + "6 29 "*9
        self.assertEqual(frames(good, 29, False)["ns"], 6)
        self.assertEqual(frames("13 "+good, 29, True)["setup_ns"], 13)
        for text in (good.replace("29", "28", 1), good.replace("100", "0", 1),
                     good[7:], good+"7 29"):
            with self.assertRaises(ValueError):
                frames(text, 29, False)

    def test_reused_solve_times_and_residuals(self):
        linear = Mock()
        linear.reference.return_value = 1.0
        linear.trials.return_value = [(100, 20, 1.e-9, 1.0)] + [(5, 2, 1.e-9, 1.0)]*5
        self.assertEqual(linear_samples(linear, "LDL", 8, "")["solve_ns"], 2)
        for bad in [(5, 0, 0, 1), (5, 2, 1.e-5, 1), (5, 2, 0, float("nan"))]:
            linear.trials.return_value[0] = bad
            with self.assertRaises(ValueError):
                linear_samples(linear, "LDL", 8, "")

    def test_cublas_samples(self):
        rows = [f"{n} 1000 2000 0" for n in SIZES]
        text = "\n".join(rows)
        self.assertEqual(cublas_rows(text, 1)[32], [(0.001, 0.002, 0.)])
        for invalid in (text+"\n"+rows[0], "\n".join(rows[1:]), text.replace("1000", "0"),
                        text.replace(" 0", " nan"), text.replace("32 ", "30 ")):
            with self.assertRaises(ValueError):
                cublas_rows(invalid, 1)


if __name__ == "__main__":
    unittest.main()
