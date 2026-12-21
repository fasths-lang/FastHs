"""Reject missing, duplicated or incorrect measurements in both protocols."""
import unittest
from contextlib import redirect_stdout
from io import StringIO

import linear
import media


class Records(unittest.TestCase):
    def test_frame_setup_and_rejection(self):
        want = media.run.reference(2, 64)
        rows = [[0, "RGBA", 64, name, want, 20 if name == "reuse" else 0, 30, *([10]*12)]
                for name, _, _ in media.methods(2)]
        case = media.summarize(rows, 1, [(2, 64)])[0]
        self.assertEqual(case["ns"]["reuse"],
                         dict(first=30, steady=10, setup=20, total=150, including_setup=170))
        self.assertNotIn(case["best"]["steady"], ("reuse", "FastHs-packed"))
        for invalid in (rows[1:], rows+rows[:1], [rows[0][:-1], *rows[1:]]):
            with self.assertRaises((KeyError, ValueError)):
                media.summarize(invalid, 1, [(2, 64)])
        rows[0][4] += 1
        with self.assertRaises(ValueError):
            media.summarize(rows, 1, [(2, 64)])

    def test_linear_fields(self):
        self.assertEqual(linear.trials(list(range(24)))[-1], [20, 21, 22, 23])
        with self.assertRaises(ValueError):
            linear.trials(list(range(18)))

    def test_release_needs_all_sizes_and_both_metrics(self):
        cases = [dict(method=linear.NAMES[t], n=n,
                      stats={k: dict(ns=j+1, solve_ns=j+1) for j, k in enumerate(linear.BINS)})
                 for t, n in linear.CASES]
        with redirect_stdout(StringIO()):
            linear.require_lead(cases, 15)
            for partial, rounds in ((cases[:-1], 15), (cases, 14)):
                with self.assertRaises(ValueError):
                    linear.require_lead(partial, rounds)
            for item, metric in [(cases[0], "ns"), (cases[-1], "solve_ns")]:
                item["stats"]["FastHs"][metric] = 2
                with self.assertRaises(ValueError):
                    linear.require_lead(cases, 15)
                item["stats"]["FastHs"][metric] = 1

    def test_sparse_factor_and_solve(self):
        rows = [[0, "LDL", 12, name, i, 100 if i == 0 else 5, 3, 1.e-12, linear.reference("LDL", 12)]
                for name in linear.BINS for i in range(6)]
        result = linear.summarize(rows, 1, [(1, 12)])[0]["stats"]["FastHs"]
        self.assertEqual((result["first_ns"], result["ns"], result["solve_ns"]), (100, 5, 3))
        for invalid in (rows[1:], rows+rows[:1]):
            with self.assertRaises((KeyError, ValueError)):
                linear.summarize(invalid, 1, [(1, 12)])
        for invalid in ("nan", "inf", -1, 2.e-8):
            rows[0][-2] = invalid
            with self.assertRaises(ValueError):
                linear.summarize(rows, 1, [(1, 12)])


if __name__ == "__main__":
    unittest.main()
