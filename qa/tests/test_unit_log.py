"""Exercise the exact subprocess protocol used for the seven control suites."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import gate


class UnitLog(unittest.TestCase):
    def run_fixture(self, statement):
        with tempfile.TemporaryDirectory() as cwd:
            directory = Path(cwd, 'qa', 'example')
            directory.mkdir(parents=True)
            (directory / "test_example.py").write_text(
                "import unittest\nclass Example(unittest.TestCase):\n"
                "    def test_it(self):\n        print('failed 69 missing job artifacts')\n"
                f"        {statement}\n", encoding="utf-8")
            return subprocess.run(gate.unit_command("example"), cwd=cwd, text=True, timeout=30,
                                  stdout=subprocess.PIPE, stderr=subprocess.STDOUT)

    def test_expected_diagnostics_do_not_pollute_completed_summary(self):
        result = self.run_fixture('self.assertTrue(True)')
        self.assertEqual(result.returncode, 0)
        self.assertEqual(gate.Job.check_units(result.stdout), dict(passed=1, failed=0))

    def test_unexecuted_or_failed_check_never_passes(self):
        for statement, code in [("self.skipTest('missing tool')", 0), ("self.fail('wrong')", 1)]:
            with self.subTest(statement=statement):
                result = self.run_fixture(statement)
                self.assertEqual(result.returncode, code)
                if code:
                    self.assertIn('failed 69 missing job artifacts', result.stdout)
                with self.assertRaises(ValueError):
                    gate.Job.check_units(result.stdout)
