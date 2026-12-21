"""Recompute consistency checks for the 2026-12-20 evidence, without executing binaries."""
from collections import Counter
from hashlib import sha256
import json
from pathlib import Path
from statistics import median
import sys
import unittest

HERE = Path(__file__).resolve().parent
RATTLE = HERE.parent/"rattle"
RACE = RATTLE/"race-20261220"
sys.path.insert(0, str(RATTLE))
import score

IR = "4f7084d76cab9766fa6ce01b6b6921a859ee0233815b74c709d8a73cc0b1f404"
PIN = "cac8bf6296d8d890e16af3693cfe7d98950dc2f26f23332f1e349aab337fed11"
LEVELS = ["-O0", "-O1", "-O2"]


def load(path):
    return json.loads((HERE/path).read_bytes())


class Acceptance(unittest.TestCase):
    def test_breakpoint_and_sampling(self):
        log = (HERE/"editor/integration.log").read_text()
        mir = (HERE/"editor/hot.mir").read_bytes()
        data = load("editor/hot.json")
        self.assertIn("Cross-file definition and applied rename passed", log)
        self.assertIn("Breakpoint stopped at fh2_Main_spin line 14", log)
        self.assertIn(b"prim[+]", mir.splitlines()[13])
        self.assertEqual(sha256(mir).hexdigest(), data["mir_sha256"])
        self.assertEqual(data["result"]["stdout"], "800020000\n")
        self.assertEqual(data["result"]["exit_code"], 0)
        ticks, names, lines = zip(*data["samples"])
        self.assertEqual(sorted(set(ticks)), list(ticks))
        self.assertTrue(0 < ticks[0] <= ticks[-1] <= data["elapsed_ns"])
        self.assertTrue(all(0 < n <= len(mir.splitlines()) for n in lines))
        counts = Counter(names)
        self.assertEqual(dict(data["functions"]), counts)
        self.assertGreater(counts["fh2_Main_spin"], len(names)*.8)

    def test_native_and_qemu(self):
        qemu = load("platform/qemu-linux-library.json")
        original = load("platform/qemu-linux-arm64.json")
        for record in (qemu, original):
            self.assertEqual(record["status"], "passed")
            self.assertEqual(record["stage"], IR)
            self.assertEqual(record["compiler_ir"], IR)
            self.assertEqual([r["level"] for r in record["checks"]], LEVELS)
        self.assertEqual(qemu["compiler"], original["compiler"])
        self.assertEqual(qemu["signatures"]["abi_invert"], ["i8", "i8"])
        for row, prior in zip(qemu["checks"], original["checks"]):
            self.assertTrue(row["recursive_type_rejected"] and row["wrong_host_rejected"])
            self.assertEqual(len(set(row["marshal"])), 21)
            self.assertEqual(row["marshal"], prior["marshal"])
            self.assertEqual(row["artifacts"]["probe"], prior["artifacts"]["probe"])
        saved = {}
        for system in ("linux", "windows"):
            record = load(f"platform/{system}-x64.json")
            self.assertEqual(record["platform"].lower(), system)
            self.assertEqual((record["passed"], record["failed"]), (78, 0))
            self.assertEqual(record["status"], "dynamically_tested")
            self.assertEqual(record["levels"], LEVELS)
            attr = "i8 zeroext" if system == "linux" else "i8"
            self.assertEqual(record["c_signatures"]["abi_invert"], [attr, attr])
            expected = {}
            for level in LEVELS:
                for name, rc in (("compile", 0), ("recursive-newtype", 1), ("signatures", None), ("call-return", 0)):
                    expected[f"abi{level}/{name}"] = rc
                expected[f"marshal{level}/compile"] = 0
                for name in qemu["checks"][0]["marshal"]:
                    expected[f"marshal{level}/{name}"] = int(name not in ("grow-shrink-alignment", "header-exact"))
            self.assertEqual(len(record["checks"]), len(expected))
            self.assertEqual({r["name"]:r.get("exit") for r in record["checks"]}, expected)
            for row in record["checks"]:
                kind = "statically_established" if row["name"].endswith("signatures") else "dynamically_tested"
                self.assertEqual(row["status"], kind)
            lines = (HERE/f"platform/visit-{system}.txt").read_text().splitlines()
            self.assertEqual([s.split()[0] for s in lines], LEVELS)
            for line in lines:
                self.assertIn("callbacks OK", line)
                self.assertEqual("R not run" in line, system == "windows")
            saved[system] = [s.split()[-2] for s in lines]
        self.assertEqual(saved["linux"], saved["windows"])
        good = (HERE/"platform/target.txt").read_text().splitlines()
        bad = (HERE/"platform/x64-emit.txt").read_text().splitlines()
        self.assertEqual(good[4], "253")
        self.assertEqual(bad, good[:4]+["4294967293"]+good[5:])

    def test_emulated_exports(self):
        targets = {"arm64-apple-macos11", "x86_64-apple-macos11", "aarch64-pc-windows-msvc"}
        reference = {}
        for filename in ("unicorn-exports", "unicorn-retest"):
            evidence = load(f"platform/{filename}.json")
            self.assertEqual(evidence["compiler_ir"], IR)
            self.assertEqual(evidence["status"], "passed")
            self.assertEqual(evidence["scope"], "CPU emulation only, no OS or SDK")
            cases = evidence["cases"]
            self.assertCountEqual([(r["target"], r["level"]) for r in cases],
                                  [(t, l) for t in targets for l in LEVELS])
            for row in cases:
                key = row["target"], row["level"]
                for field in ("expected", "actual"):
                    self.assertEqual([r[field] for r in row["runs"]], list(range(5)))
                self.assertEqual(len({r["image"] for r in row["runs"]}), 5)
                pair = row["ir"], row["runs"]
                self.assertEqual(reference.setdefault(key, pair), pair)

    def test_library(self):
        baseline = load("library/linux.json")
        arm = load("platform/qemu-linux-library.json")["checks"]
        for host in ("linux", "windows"):
            data = load(f"library/{host}.json")
            self.assertEqual(data["files"], baseline["files"])
            self.assertEqual(data["files"]["bin/fhs.ll"], IR)
            self.assertEqual((data["numeric_rows"], data["trim_cases"], data["pcm_frames"]), (96, 63, 65536))
            self.assertEqual(set(data["runs"]), {"O0", "O1", "O2"})
            for i, level in enumerate(LEVELS):
                run = data["runs"][level[1:]]
                self.assertLessEqual(max(run["max_budget_fraction"]), 1)
                for name in ("numbers", "trim", "audio"):
                    native, other = run["timings"][name], arm[i]["library"][name]
                    self.assertEqual(len(native["ns"]), 7)
                    self.assertGreater(min(native["ns"]), 0)
                    self.assertEqual(native["median_ns"], median(native["ns"]))
                    self.assertLessEqual(max(other["max_budget_fraction"]), 1)
                    for field in ("input", "output"):
                        self.assertEqual(native[field], baseline["runs"]["O0"]["timings"][name][field])
                        self.assertEqual(native[field], other[field])

    def test_paired_samples_and_proof(self):
        a, b = (load(RACE/f"{name}.json") for name in "ab")
        score.check_pair(a, b, [load(RATTLE/f"race-20261219/{name}.json") for name in "ab"])
        result = score.evaluate_pair(a, b, load(RATTLE/"results.json"))
        self.assertEqual(result["status"], "met")
        self.assertEqual(result["compiler_ir"], IR)
        for r in result["measurements"]:
            self.assertEqual(r["samples_per_case"], 45)
            self.assertEqual(r["large"]["wins"], 10)
        linux, windows = (load(RACE/f"replay-{host}.json") for host in ("app", "windows"))
        self.assertEqual(linux["artifact"]["binary_sha256"], a["local"]["outputs"]["fhs"]["binary_sha256"])
        self.assertEqual(linux["report_sha256"], PIN)
        self.assertEqual(linux["mir_pairs"], 26)
        self.assertEqual((linux["queries"], linux["unique_ir"], linux["solver_calls"]), (1790, 404, 1519))
        foreign, local = (load(RACE/f"windows-{name}.json") for name in ("foreign", "local"))
        for r, status, calls in ((foreign, "replayed", 1519), (local, "reused", 0)):
            self.assertEqual((r["status"], r["solver_calls"]), (status, calls))
            self.assertEqual((r["report_sha256"], r["replay_key"]), (PIN, windows["replay_key"]))
        self.assertNotEqual(linux.pop("replay_key"), windows.pop("replay_key"))
        self.assertEqual(linux, windows)


if __name__ == "__main__":
    unittest.main()
