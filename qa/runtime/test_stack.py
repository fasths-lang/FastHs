"""Exercise the compiler's own Linux stack diagnostics in isolated children."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]


def compile_with_limit(limit, dest):
    import resource

    def constrain():
        resource.setrlimit(resource.RLIMIT_STACK, (limit, limit))
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))

    return subprocess.run([ROOT / "bin/fhs", "-S", "-O2", ROOT / "tests/ok/parallel_simd.hs",
                           "-o", dest], cwd=ROOT, preexec_fn=constrain,
                          env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, timeout=60)


class CompilerStack(unittest.TestCase):
    def test_controlled_exhaustion(self):
        with tempfile.TemporaryDirectory() as work:
            normal = Path(work) / "normal.ll"
            run = compile_with_limit(256 * 1024**2, normal)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn(b"define i32 @fast_main", normal.read_bytes())
            for mib in (1, 8):
                dest = Path(work) / "limited.ll"
                result = compile_with_limit(mib * 1024**2, dest)
                # A smaller future compiler may genuinely fit the 8 MiB case.
                # Require exact IR in that case, and a real exhaustion at 1 MiB.
                if mib == 8 and result.returncode == 0:
                    self.assertEqual(normal.read_bytes(), dest.read_bytes())
                else:
                    self.assertEqual(result.returncode, 1, result.stderr)
                    self.assertEqual(result.stderr, b"fhs: compiler stack exhausted\n")
                    self.assertFalse(dest.exists())


if __name__ == "__main__":
    unittest.main()
