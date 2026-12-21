"""Cross-check the whole-program contracts against the frozen timing oracle."""
from pathlib import Path
import importlib.util
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0,str(ROOT/"qa"))
import rattle_spec as spec

path = ROOT/"bench/rattle/run.py"
loader = importlib.util.spec_from_file_location("timing_reference", path)
old = importlib.util.module_from_spec(loader)
loader.loader.exec_module(old)


class Workloads(unittest.TestCase):
    def test_numeric_contracts(self):
        for job in range(11):
            for n in (1,2,3,7,17,31,64,255,257):
                with self.subTest(job=job,n=n):
                    self.assertEqual(spec.answer(job,n),old.reference(job,n))
        self.assertEqual(spec.prime_count(10**6),78498)
        self.assertEqual(spec.sorted_checksum(2*65521+3),old.reference(7,2*65521+3))
        self.assertEqual(spec.signed(spec.MAX+1),spec.MIN)
        self.assertEqual(spec.signed(spec.MIN-1),spec.MAX)

    def test_domains(self):
        for inputs in [(6,1025),(0,0),(-1,0),(10,-1),(0,32000001)]:
            self.assertEqual(spec.case(inputs)["expected"],spec.observation(error="invalid size"))
        for inputs in [(11,1),(-1,3)]:
            self.assertEqual(spec.case(inputs)["expected"],spec.observation(error="invalid workload"))
        for bad in (["+2",1],["-0",1],[0,spec.MAX+1],[0," "]):
            with self.assertRaises(ValueError):
                spec.case(bad)
        self.assertEqual(spec.case((0,1,2))["expected"],spec.case((0,1))["expected"])
        self.assertEqual(spec.case((6,))["expected"],spec.observation(error="(!!): index too large"))
        self.assertEqual(len(spec.suite([1],True))-len(spec.suite([1],False)),37)

    def test_guarded_only_changes_entry(self):
        text = (ROOT/"bench/rattle/Kernels.hs").read_text(encoding="utf-8")
        guarded = spec.guarded_source(text)
        self.assertEqual(text.split("main ::")[0],guarded.split("main ::")[0])
        self.assertIn('else printInt (case job of',guarded)
        with self.assertRaises(ValueError):
            spec.guarded_source(guarded)


if __name__ == "__main__":
    unittest.main()
