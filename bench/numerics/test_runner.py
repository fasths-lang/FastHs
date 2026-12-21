"""Test the benchmark's acceptance rules with tiny synthetic measurements."""
import unittest

import run


class Results(unittest.TestCase):
    def test_wrong_discount_and_missing_or_invalid_fields(self):
        want = run.reference(5, 100_000)
        self.assertAlmostEqual(want, 655818.9997943182, places=6)
        for values in ((9, want, 9, 689443.5589380132),
                       (9, float("inf"), 9, want), (9, want, 0, want),
                       (9, want, 9, float("nan")), (9, want, 9)):
            with self.assertRaises(ValueError):
                run.checked(values, want)

    def test_best_median_and_rounds(self):
        names = list(run.names(5, 10))
        want = run.reference(5, 10)
        rows = [(r, 5, 10, name, 1, want, t, want)
                for name, times in zip(names, [[6, 8, 5], [2, 20, 10], [9, 10, 8]])
                for r, t in enumerate(times)]
        result, = run.summarize(rows, 3, [(5, 10)])
        self.assertEqual(result["peer"], names[2])
        self.assertEqual(result["ratio"], 1.5)
        for bad in [rows[1:], rows + rows[-1:], rows + [(3, 5, 10, "unknown", 1, want, 1, want)]]:
            with self.assertRaises(ValueError):
                run.summarize(bad, 3, [(5, 10)])

    def test_sparse_and_dense_reference(self):
        # A=[-1], B=[-125/128]. First CSR row uses values (-30+7*j)/32.
        self.assertEqual(run.reference(3, 1), (125/128)**2)
        self.assertEqual(run.reference(6, 1), (sum((-30+7*j)*13*j for j in range(5))/4096)**2)


if __name__ == "__main__":
    unittest.main()
