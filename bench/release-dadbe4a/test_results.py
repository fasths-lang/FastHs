"""Replay output, coverage and comparison invariants without building anything."""
import json
from pathlib import Path
import tempfile
import unittest

import report
import measure as m


def load(name):
    return json.loads((Path(__file__).resolve().parent/(name+".json")).read_bytes())


class ReleaseTests(unittest.TestCase):
    def test_edges(self):
        with tempfile.TemporaryDirectory() as tmp:
            for case, expected in (("fib", 1), ("loop", 1), ("adt", 0),
                                   ("lists", 0), ("sieve", 0), ("dot", 73*53)):
                self.assertEqual(m.fixture(Path(tmp), case, 1)[2], expected)
            self.assertEqual(m.fixture(Path(tmp), "lists", 40)[2],
                             sum(sum(range(6, 3*n+1, 6)) for n in range(1, 41)))
            a, files, expected, digest = m.fixture(Path(tmp), "lines", 2)
            self.assertEqual((a, expected, files[0].read_bytes()),
                             (b"", 641, b"A"*255+b"\n"+b"B"*255))
            self.assertEqual(m.fixture(Path(tmp), "sieve", 31)[2], 11)

    def timed(self, row):
        self.assertEqual(row["ns"].keys(), row["peak_kib"].keys())
        for key, values in row["ns"].items():
            self.assertEqual(len(values), 30)
            self.assertTrue(all(type(x) is int and x > 0 for x in values))
            self.assertEqual(len(row["peak_kib"][key]), 3)
            self.assertTrue(all(x >= 0 for x in row["peak_kib"][key]))

    def test_core(self):
        data = load("core")
        self.assertEqual(set(data), {f"{c}-{n}" for c, ns in m.SIZES.items() for n in ns})
        with tempfile.TemporaryDirectory() as tmp:
            for key, row in data.items():
                case, n = key.split("-")
                expected = m.fixture(Path(tmp), case, int(n))
                self.assertEqual((row["expected"], row["input_sha256"]), expected[2:])
                self.timed(row)
                self.assertEqual(set(row["ns"]), set(m.sources(Path(tmp), case)) |
                                 {"rc1"} | ({"Rattle"} if case in m.JOBS else set()))
                self.assertEqual(row["artifact"].keys(), row["ns"].keys())
                self.assertEqual(row["artifact"]["FastHs"]["source"], row["artifact"]["rc1"]["source"])
                if case in m.JOBS:
                    self.assertEqual(row["artifact"]["Rattle"]["binary"],
                                     load("a")["rounds"][0]["sha256"]["kernels.proved"])

    def test_proof(self):
        rows = load("proof")
        self.assertEqual([r["status"] for r in rows.values()], ["ok", "refused", "guard", "ok"])
        self.assertEqual(rows["-O2"]["stdout"], "6765")
        self.assertEqual(rows["-O0 --recursion-limit=64"]["stdout"], "6765")
        self.assertIn("recursion limit exceeded", rows["-O0 --recursion-limit=4"]["stderr"])
        self.assertGreater(rows["-O0 --recursion-limit=64"]["stack"], rows["-O2"]["stack"])

    def test_parallel(self):
        rows = load("parallel")["rows"]
        self.assertEqual(set(rows), {"hash", "channel", "packed", "xor", "quadratic"})
        for r in rows.values():
            self.timed(r)
        self.assertEqual(rows["channel"]["expected"], 1000000*999999//2)
        self.assertEqual(rows["hash"]["expected"], -6675705937983193021)
        self.assertEqual(len(rows["hash"]["ns"]), 10)
        for k in ("packed", "quadratic"):
            self.assertEqual(rows[k]["expected"], m.compare_parallel.expected(4000000, 25, k == "quadratic"))


    def test_build(self):
        data = load("build")
        self.assertEqual(set(data), {"fib", "loop", "adt", "lists"})
        for vals in data.values():
            self.assertEqual(set(vals["ns"]), {"FastHs", "Rust", "GHC", "Clang"})
            self.assertEqual(vals["ns"].keys(), vals["product"].keys())
            for tool, samples in vals["ns"].items():
                self.assertEqual(len(samples), 30)
                self.assertGreater(min(samples), 0)
                meta = vals["product"][tool]
                self.assertGreater(meta["size"], 0)
                self.assertGreater(meta["peak_kib"], 0)


    def test_windows(self):
        d = load("windows")
        self.assertEqual((d["core"], d["rounds"], len(d["binaries"])), (2, 9, 15))
        self.assertEqual(len({(c["group"], c["name"], c["n"]) for c in d["cases"]}), 57)
        for c in d["cases"]:
            self.assertEqual(c["ns"].keys(), c["data"].keys())
            for name, trials in c["data"].items():
                self.assertEqual(len(trials), d["rounds"])
                ns = [t["ns"] for t in trials]
                self.assertGreater(min(ns), 0)
                self.assertEqual(c["ns"][name], m.statistics.median(ns))


    def test_verify(self):
        rows = load("verify")
        self.assertEqual(rows.keys(), m.FILES.keys())
        for r in rows.values():
            self.assertEqual(set(r["ns"]), {"FastHs", "rc1", "parent"})
            for t, samples in r["ns"].items():
                self.assertEqual(len(samples), 30)
                self.assertGreater(min(samples), 0)
                self.assertGreater(r["product"][t]["queries"], 0)
            for key in ("source", "output"):
                self.assertEqual(len({x[key] for x in r["product"].values()}), 1)
            for key in ("ir", "binary", "stack", "frames"):
                self.assertEqual(r["product"]["FastHs"][key], r["product"]["parent"][key])

    def test_channel(self):
        rows = load("channel")["rows"]
        self.assertEqual(len(rows), 120)
        for seed in m.SEEDS:
            for block in range(15):
                tests = [r for r in rows if r["seed"] == seed and r["block"] == block]
                self.assertEqual({(r["tool"], r["offset"] >= 0) for r in tests},
                                 {(k, mode) for k in ("FastHs", "C11") for mode in (True, False)})
                self.assertEqual(len({r["offset"] for r in tests}), 2)
                for r in tests:
                    self.assertEqual(r["checksum"], 499999500000)
                    self.assertGreater(r["ns"], 0)
                    if r["offset"] >= 0:
                        self.assertEqual(r["messages"], 100000)
                        self.assertTrue(0 < r["p50"] <= r["p99"] <= r["p999"] <= r["peak"] <= r["ns"])

    def test_ports(self):
        core, ports = load("core"), load("ports")
        self.assertEqual(set(ports), {f"{c}-{n}" for c in ("fib","loop","adt","lists") for n in m.SIZES[c]})
        for k, row in ports.items():
            self.assertEqual(row["expected"], core[k]["expected"])
            self.assertEqual(row["input_sha256"], core[k]["input_sha256"])
            self.assertEqual(set(row["ns"]), {"FastHs", "OCaml", "Zig"} |
                             (set() if k.startswith("adt-") else {"formula"}))
            self.timed(row)

    def test_applications(self):
        import applications
        data = load("applications")
        self.assertEqual(len(data), 5)
        for name, row in data.items():
            self.assertEqual(len(row["ns"]), 5 if name in applications.INPUTS else 15)
            self.assertGreater(min(row["ns"]), 0)
            if name in applications.INPUTS:
                self.assertEqual(applications.INPUTS[name], row["input_sha256"])
                applications.validate(name, row["checksum"])
        self.assertEqual(data["json-xyz"]["actual"], data["json-zxy"]["actual"])
        self.assertEqual(data["json-xyz"]["expected"], data["json-zxy"]["actual"])
        self.assertNotEqual(data["json-xyz"]["input_sha256"], data["json-zxy"]["input_sha256"])
        self.assertEqual(len(data["base64"]["encode_decode_s"]), 15)
        for (a, b), wall in zip(data["base64"]["encode_decode_s"], data["base64"]["ns"]):
            self.assertTrue(a > 0 and b > 0 and a+b < wall/1e9)

    def test_design(self):
        d = load("design")
        self.assertEqual(d["compiler"], load("a")["local"]["compiler"])
        self.assertEqual(set(d["ns"]), {"interface", "test", "delivery", "task", "rewire", "prove", "exposure"})
        self.assertEqual(sum(k.endswith(".html") for k in d["final_bytes"]), 4)
        for v in d["ns"].values():
            self.assertEqual(len(v), 9)
            self.assertGreater(min(v), 0)

    def test_search(self):
        data = load("search")
        self.assertIn("-S", data["flags"])
        self.assertEqual(data["link"]["link"], "static musl")
        self.assertEqual(data["fixtures"], 201)
        for sz in ("64", "512"):
            self.assertEqual(data[sz]["input"]["large_mib"], int(sz))
            self.assertEqual(len(data[sz]["rows"]), 20)
            for r in data[sz]["rows"]:
                self.assertIn(r["status"], (0, 1))
                self.assertEqual(set(r["ns"]), {"FastHs", "rg"})
                for samples in r["ns"].values():
                    self.assertEqual(len(samples), 9)
                    self.assertGreater(min(samples), 0)
        decisions = load("search_build")
        self.assertEqual(len(decisions), 6)
        self.assertTrue(all(r["written"] == (r["status"] == "proven") for r in decisions))
        self.assertEqual(decisions[0]["reason"], decisions[-1]["reason"])
        self.assertIn("andn", decisions[0]["reason"])
        self.assertEqual(decisions[4]["fixtures"], 201)

    def test_summary(self):
        import csv
        with (m.HERE/"summary.csv").open(newline="") as file:
            rows = list(csv.DictReader(file))
        self.assertEqual(len(rows), 1110)
        self.assertEqual(len(rows), len({tuple(row[k] for k in ("suite", "case", "input", "tool"))
                                        for row in rows}))
        for row in rows:
            self.assertTrue(0 < float(row["min_ms"]) <= float(row["median_ms"]) <= float(row["max_ms"]))
            if row["verdict"]:
                self.assertLessEqual(float(row["ci_low"]), float(row["ci_high"]))
        self.assertEqual(report.ratio([100]*30, [200]*30, 2), (0.5, 0.5, 0.5, "reference faster"))
        self.assertEqual(report.ratio([99]*30, [100]*30, 2)[3], "inconclusive")
        self.assertEqual(report.ratio([80, 80, 130]*10, [100]*30, 2)[3], "inconclusive")
        with self.assertRaises(ValueError):
            report.ratio([1, 2], [1], 1)
        for name in "ab":
            group = [r for r in rows if r["suite"] == "race-"+name and r["tool"] == "Rattle"]
            large = group[2::2]
            self.assertEqual(len(large), 11)
            self.assertEqual(sum(float(r["reference_over_tool"]) < 1 for r in large), 10)
            self.assertEqual(sum(r["verdict"] == "reference faster" for r in large), 8)


if __name__ == "__main__":
    unittest.main()
