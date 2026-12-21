"""Regression checks on the archived data and deliberately damaged copies."""
import copy
import json
from pathlib import Path
import unittest

import score
import gpu_score
import matrix_sweep
from summarize import combined


class Goal(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        here = Path(__file__).resolve().parent
        cls.data = json.loads((here/"verified-results.json").read_bytes())
        cls.previous = json.loads((here/"goal-results.json").read_bytes())
        cls.base = json.loads((here/"results.json").read_bytes())

    def test_complete(self):
        score.validate_inputs(self.previous, self.base)
        result = score.evaluate(self.data, self.base)
        self.assertEqual(len(result["large"]["by_case"]), 11)
        self.assertEqual(result["samples_per_case"], 45)
        self.assertEqual(result["status"], "met" if result["large"]["ratio"] <= .90 else "open")
        self.assertAlmostEqual(result["large"]["ratio"], .82666788, places=7)
        self.assertAlmostEqual(result["large"]["ratio_without_case"]["dot"], .96182145, places=7)
        self.assertFalse(score.competition_met(result))

    def test_competition_thresholds(self):
        boundary = {"large": {"ratio": .90, "ratio_without_case": {"dot": .95}, "wins": 7},
                    "small": {"ratio": 1.0}}
        self.assertTrue(score.competition_met(boundary))
        for path, worse in [(("large", "ratio"), .90001), (("large", "wins"), 6),
                            (("large", "ratio_without_case", "dot"), .95001),
                            (("small", "ratio"), 1.00001)]:
            result = copy.deepcopy(boundary)
            node = result
            for key in path[:-1]:
                node = node[key]
            node[path[-1]] = worse
            with self.subTest(path=path):
                self.assertFalse(score.competition_met(result))

    def test_independent_samples(self):
        # Exercise fingerprints independently of score.evaluate's timing and
        # oracle checks. Use distinct synthetic nanoseconds only in this test.
        second = copy.deepcopy(self.data)
        for r in second["rounds"]:
            groups = [r["minimal_process"]] + [row["samples"] for row in r["compute"]]
            groups.extend(row[k] for row in r["zlib"] for k in ("compress", "decompress"))
            for group in groups:
                for record in group.values():
                    record["ns"] = [n+10**10 for n in record["ns"]]
        score.check_pair(self.data, second, [self.base, self.previous])
        with self.assertRaisesRegex(ValueError, "reused timing"):
            score.check_pair(self.data, second, [self.data])
        with self.assertRaisesRegex(ValueError, "reused timing"):
            score.check_pair(self.data, self.data, [])
        changed = copy.deepcopy(second)
        changed["local"]["compiler_ir"] = "00"*32
        with self.assertRaisesRegex(ValueError, "different builds"):
            score.check_pair(self.data, changed, [])
        changed = copy.deepcopy(second)
        changed["rounds"][0]["zlib"][1]["streams"]["FastHs"]["bytes"] += 1
        with self.assertRaisesRegex(ValueError, "changed compressed output"):
            score.check_pair(self.data, changed, [])
        second["rounds"][1]["compute"][0]["samples"]["FastHs"]["ns"] = list(reversed(
            self.data["rounds"][2]["zlib"][0]["compress"]["Rattle"]["ns"]))
        with self.assertRaisesRegex(ValueError, "reused timing"):
            score.check_pair(self.data, second, [])

    def test_time_saved_is_not_speedup(self):
        data = copy.deepcopy(self.data)
        for r in data["rounds"]:
            for row in r["compute"]:
                row["samples"]["FastHs"]["ns"] = [80]*15
                row["samples"]["Rattle"]["ns"] = [100]*15
        result = score.scores(data["rounds"], 1)
        self.assertAlmostEqual(result["time_saved_pct"], 20)
        self.assertAlmostEqual(result["speedup"], 1.25)

    def test_competition_archives(self):
        evidence = score.HERE / "race-20261219"
        a, b, matrix, replay = [json.loads((evidence / name).read_bytes())
                                for name in ("a.json", "b.json", "matrix.json", "replay-app.json")]
        result = score.evaluate_pair(a, b, self.base)
        self.assertEqual(result["status"], "met")
        self.assertTrue(all(r["competition_met"] for r in result["measurements"]))
        expected = dict(previous=self.data["rounds"][0]["sha256"]["fhs"],
                        current=a["rounds"][0]["sha256"]["fhs"],
                        Rattle=self.base["rounds"][0]["sha256"]["kernels.proved"])
        self.assertEqual(tuple(matrix_sweep.verify(matrix, expected)), matrix_sweep.SIZES)
        self.assertEqual(replay["artifact"]["binary_sha256"], expected["current"])
        self.assertEqual(replay["status"], "replayed")
        self.assertEqual(replay["solver_calls"], replay["unique_smt"])

    def test_matrix_archive(self):
        data = json.loads((score.HERE/"matrix-sweep.json").read_bytes())
        hashes = dict(previous=self.previous["rounds"][0]["sha256"]["fhs"],
                      current=self.data["rounds"][0]["sha256"]["fhs"],
                      Rattle=self.base["rounds"][0]["sha256"]["kernels.proved"])
        times = matrix_sweep.verify(data, hashes)
        self.assertEqual(tuple(times), (128, 384, 512, 768, 1024))
        data["rows"][0]["answer"] += 1
        with self.assertRaisesRegex(ValueError, "matrix oracle"):
            matrix_sweep.verify(data, hashes)
        data["rows"].pop()
        with self.assertRaisesRegex(ValueError, "missing matrix size"):
            matrix_sweep.verify(data, hashes)

    def test_no_credit_for_diagnostic_only_speedups(self):
        data = copy.deepcopy(self.data)
        before = score.scores(data["rounds"], 1)
        for r in data["rounds"]:
            for row in r["compute"]:
                for name in ("MatrixStrict", "MatrixNative", "FusedLoop"):
                    if name in row["samples"]:
                        row["samples"][name]["ns"] = [1]*15
        self.assertEqual(score.scores(data["rounds"], 1), before)

    def test_invalid_inputs(self):
        for path, value in [
            (("rounds", 1, "zlib", 4, "failures"), {"zlib->FastHs": "recursion limit exceeded"}),
            (("rounds", 0, "zlib", 0, "streams", "FastHs", "bytes"), 0),
            (("rounds", 2, "zlib", 1, "streams", "FastHsAVX2", "sha256"), ""),
            (("rounds", 0, "sha256", "kernels.proved"), "00"*32),
            (("rounds", 2, "warmup"), 1),
            (("rounds", 0, "large_rss_kib", "matrix", "Rattle"), -1),
            (("local", "outputs", "fhs", "source_sha256"), "00"*32),
            (("local", "outputs", "fzlib", "status"), "unknown"),
            (("local", "outputs", "fhs", "flags"), ["-O0"]),
            (("local", "outputs", "rust", "flags"), []),
            (("local", "timings_ns", "fhs"), [1]*5),
            (("rattle", 0, "ns"), 0),
        ]:
            data = copy.deepcopy(self.data)
            node = data
            for part in path[:-1]:
                node = node[part]
            node[path[-1]] = value
            with self.subTest(path=path), self.assertRaises(ValueError):
                score.validate_inputs(data, self.base)

    def test_bad_answer(self):
        data = copy.deepcopy(self.data)
        data["rounds"][0]["compute"][0]["answer"] += 1
        with self.assertRaisesRegex(ValueError, "oracle mismatch"):
            score.evaluate(data, self.base)

    def test_derived_round_summary(self):
        data = copy.deepcopy(self.data)
        data["rounds"][1]["large"]["Rattle"] = 0.1
        with self.assertRaisesRegex(ValueError, "round summary mismatch"):
            score.evaluate(data, self.base)

    def test_separate_gpu_clocks(self):
        data = json.loads((score.HERE/"verified-kuda.json").read_bytes())
        result = gpu_score.evaluate(data)
        self.assertEqual((len(result["sizes"]), result["samples"]), (8, 90))
        for r in data["rounds"]:
            r["KUDA"]["samples_ns"]["32-gemm"] = [[200000, 1000000]]*15
            r["cublas_ms_error"]["32"] = [[0.4, 0.8, 0.0]]*15
        size = gpu_score.evaluate(data)["sizes"]["32"]
        self.assertAlmostEqual(size["synchronized"]["ratio"], .5)
        self.assertAlmostEqual(size["with_transfers"]["ratio"], 1.25)
        data["rounds"][0]["KUDA"]["samples_ns"]["32-gemm"].pop()
        with self.assertRaisesRegex(ValueError, "invalid KUDA sample"):
            gpu_score.evaluate(data)

    def test_non_durations(self):
        for value in (True, 0, -1, 0.5):
            with self.assertRaisesRegex(ValueError, "invalid sample"):
                combined([{"FastHs": {"ns": [value]*15}}], 15)


if __name__ == "__main__":
    unittest.main()
