"""Regression checks for timing, oracle, and competitor selection."""
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import run
import reverse
import replay
import stream


class Benchmarks(unittest.TestCase):
    def test_repeated_runs_keep_cold_and_steady_results_separate(self):
        want = run.reference(4, 17)
        sequence = [400, 300, 200, 100, 9, 8, 7, 6, 5, 4, 3, 2, 1]
        output = " ".join(f"{t} {want}" for t in sequence)
        self.assertEqual(stream.decode(output, want), sequence)
        for broken in (output+" 3 4", output.replace(str(want), "0", 1),
                       output.replace("300 ", "-2 ", 1), output[:output.rindex(" ")]):
            with self.assertRaises(ValueError):
                stream.decode(broken, want)
        data = [[0, "PCM16", 17, name, want, *sequence] for name, _, _ in run.methods(4)]
        result = stream.summarize(data, 1, [(4, 17)])
        self.assertEqual([result[k][0]["fasths_ns"] for k in ("first", "steady", "total")],
                         [400, 5, 1045])
        with self.assertRaises(ValueError):
            stream.summarize(data[1:]+data[-1:], 1, [(4, 17)])

    def test_replay_checks_all_values_and_rounds(self):
        value = str(run.reference(2, 17))
        data = [["0", "RGBA", "17", name, "1", value, "2", value]
                for name, _, _ in run.methods(2)]
        self.assertEqual(replay.forward(data, 1, [(2, 17)])[0]["wins"], 0)
        for idx, wrong in [(0, "1"), (3, "missing"), (4, "0"), (5, "1"), (7, "2")]:
            bad = [r[:] for r in data]
            bad[-1][idx] = wrong
            with self.assertRaises(ValueError):
                replay.forward(bad, 1, [(2, 17)])
        rev = [["0", str(h), str(n), name, "1", "2"]
               for h in (0, 1) for n in reverse.SIZES for name in reverse.TOOLS]
        self.assertEqual(len(replay.sweeps(rev, 1)), 6)
        for bad in [rev[:-1], rev+rev[:1], rev[:-1]+rev[:1]]:
            with self.assertRaises(ValueError):
                replay.sweeps(bad, 1)

    def test_traced_and_explicit_share_the_same_peer(self):
        for label in ("FastHs", "FastHs/Expr"):
            rows = [[0, h, n, name, 5, 1 if name == label else 5]
                    for h in (0, 1) for n in reverse.SIZES for name in reverse.TOOLS]
            for item in reverse.summarize(rows, 1):
                self.assertFalse(item["peer"].startswith("FastHs"))
                self.assertEqual(item["speedup"], 5 if label == "FastHs" else 1)
                self.assertEqual(item["traced_speedup"], 5 if label == "FastHs/Expr" else 1)

    def test_gradient_and_hessian_oracles(self):
        # Two variables, H*[1,0] and H*[0,1] from the analytic Hessian.
        x, y = -63/64, -46/64
        a, b = -30/32, -19/32
        g = [400*x**3-400*x*y+2*x-2, 200*y-200*x**2]
        hv = [(1200*x*x-400*y+2)*a-400*x*b, -400*x*a+200*b]
        for method, values in enumerate((g, hv)):
            want = reverse.analytic(2, method)
            text = "1\n" + "\n".join(map(str, values)) + "\n"
            self.assertEqual(reverse.check(text*2, want), [1, 1])
            with self.assertRaises(AssertionError):
                reverse.check("1\n0\n0\n" + text, want)

    def test_warm_and_recorded_checksums(self):
        for output in ("4 10 1 9", "1 9 4 10", "1 10 0 10", "2 10 1", "3 10 1 nan"):
            with patch("run.subprocess.run", return_value=SimpleNamespace(stdout=output)):
                with self.assertRaises(ValueError):
                    run.measure(0, 31, "FastHs", 0, 10)

    def test_oracles(self):
        self.assertEqual(run.reference(1, 1), .9375/1.0625**2)
        self.assertEqual([run.reference(t, 65536) for t in range(2, 6)],
                         [2614634496, 4159053568, 2177661184, 7513274880])

    def test_best_of_each_group_by_median(self):
        rows = []
        for name, _, _ in run.methods(0):
            times = {"FastHs-eight": [2, 3, 4], "Rust-pair": [5, 2, 6]}.get(name, [1, 12, 13])
            for index, ns in enumerate(times):
                rows.append([index, run.TASKS[0], 9, name, "1", "1", str(ns), "1"])
        case = run.summarize(rows[::-1], 3, [(0, 9)])[0]
        self.assertEqual((case["fasths"], case["peer"], case["speedup"], case["wins"]),
                         ("FastHs-eight", "Rust-pair", 5/3, 2))
        self.assertEqual(case["mad_ns"]["FastHs-eight"], 1)
        for invalid in (rows[1:], rows+[rows[0]]):
            with self.assertRaises(ValueError):
                run.summarize(invalid, 3, [(0, 9)])


if __name__ == "__main__":
    unittest.main()
