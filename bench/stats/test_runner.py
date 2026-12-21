import unittest
import run
import run_glm


class Results(unittest.TestCase):
    def setUp(self):
        ref = run.expected(*run.inputs(4096))
        self.rows = {}
        for k, name in enumerate(run.NAMES):
            val = 5000 if k == 7 else ref[k]
            self.rows[name] = {p: [[500, val], [12 if p == "Rust" else 20, val]]
                               for p in (run.PLOTS if k == 7 else run.NUMERIC)}
        self.report = dict(n=4096, rounds=1, warmup=1, samples_ns_value=self.rows)

    def test_slowest_round_not_excluded(self):
        self.rows["cor"]["FastHs lists"][1][0] = 8
        result = run.summarize(self.report)
        self.assertEqual(result["cor"]["fastest_peer"], "Rust")
        self.assertEqual(result["cor"]["ratio"], 0.6)
        self.assertEqual(result["cor"]["list_ratio"], 1.5)
        self.assertNotIn("list_ratio", result["scatter SVG"])
        self.assertEqual(result["scatter SVG"]["ratio"], 1)

    def test_missing_reference(self):
        del self.rows["hist"]["R"]
        self.assertRaises(ValueError, run.summarize, self.report)

    def test_truncated(self):
        self.rows["lm"]["FastHs"].pop()
        self.assertRaises(ValueError, run.summarize, self.report)

    def test_invalid_time(self):
        self.rows["lm"]["Rust"][1][0] = 0
        self.assertRaises(ValueError, run.summarize, self.report)

    def test_wrong_warmup(self):
        self.rows["pnorm"]["FastHs"][0][1] = float("nan")
        self.assertRaises(ValueError, run.summarize, self.report)

    def test_wrong_result(self):
        self.rows["hist"]["FastHs"][1][1] += 1
        self.assertRaises(ValueError, run.summarize, self.report)

    def test_glm_checks_each_coefficient_and_standard_error(self):
        samples = {f"{name}-{n}": {p: [[12, 3, 10, 1, -2, 3, 0.1, 0.2, 0.3] for _ in range(2)]
                                   for p in ["FastHs", "R", "statsmodels"]}
                   for n in run_glm.SIZES for name in run_glm.NAMES}
        report = dict(samples=samples, rounds=1, warmup=1)
        self.assertEqual(run_glm.summarize(report)["poisson-8193"]["ratio"], 1)
        for col in range(2, 9):
            row = samples["poisson-8193"]["FastHs"][0]
            saved = row[col]
            row[col] = 999
            self.assertRaises(ValueError, run_glm.summarize, report)
            row[col] = saved


if __name__ == "__main__":
    unittest.main()
