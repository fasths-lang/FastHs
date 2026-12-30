"""IR witnesses, public-compiler regressions and executable negative controls."""
from collections import Counter
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
import aggregate_stats
import pgo

FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs"))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
ENV.pop("FASTHS_COMPAT_FLAGS", None)


def section(mir, name):
    return re.search(r"^fn \w+_" + name + r"[( ].*?^\}", mir, re.M | re.S)[0]


def run(app, n):
    proc = subprocess.run([app], input=f"{n}\n", capture_output=True, text=True, timeout=15)
    return proc.returncode, proc.stdout, proc.stderr


class Demand(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(tmp.cleanup)
        cls.tmp = Path(tmp.name)
        cls.builds = {}

    @classmethod
    def build(cls, module, *flags):
        key = module, flags
        if key not in cls.builds:
            stem = cls.tmp / (module + str(len(cls.builds)))
            app = stem.with_suffix(".exe") if os.name == "nt" else stem
            cmd = [FHS, "-O2", "--dump-mir", *flags, ROOT / "tests/demand" / (module + ".hs"), "-o", app]
            proc = subprocess.run(cmd, capture_output=True, text=True, env=ENV, timeout=120)
            if proc.returncode:
                raise AssertionError(proc.stderr)
            ir = stem.with_suffix(".ll")
            cls.builds[key] = app, proc.stdout, ir
        return cls.builds[key]

    def test_scalarization_slots_destinations_and_loops(self):
        base, original, _ = self.build("Demand", "--mir-passes=none")
        opt, mir, path = self.build("Demand")
        ir = path.read_text()
        self.assertIn("param_ref", section(original, "field"))
        self.assertNotIn("param_ref", section(mir, "field"))
        self.assertIn("-> i64", section(mir, "pass").splitlines()[0])
        self.assertNotIn("con L", section(mir, "observe"))
        self.assertNotIn("field(", section(mir, "first"))
        self.assertIn("dem_left_", section(mir, "both"))
        self.assertIn("dem_l_", section(mir, "combined"))
        self.assertNotIn("call ", section(mir, "combined"))
        separate, unfused, _ = self.build("Demand", "--no-list-fusion")
        self.assertEqual(section(unfused, "combined").count("call "), 2)
        self.assertEqual(run(separate, 3), run(base, 3))
        self.assertIn("type { i64, i64, i1, i1 } ; Demand.Flags", ir)
        self.assertEqual(section(mir, "two").splitlines()[0].count("dem_param_"), 2)
        self.assertNotRegex(section(mir, "unwrap"), r"con L|switch|field\(")
        self.assertNotIn("call ", section(mir, "both"))
        self.assertIn(" = alloca [2 x i64]", ir)
        self.assertEqual(ir.count("; last use"), 1)
        self.assertEqual(ir.count("; direct result"), 1)
        for name in ("dispatch", "back"):
            self.assertIn("-> i64", section(mir, name).splitlines()[0])
        self.assertNotIn("; direct result", re.search(
            r"define internal [^\n]+_Demand_together\(.*?^\}", ir, re.M | re.S)[0])
        self.assertNotIn("; last use", re.search(r"define internal [^\n]+_Demand_shared\(.*?^\}", ir, re.M | re.S)[0])
        for mode in (opt, self.build("Demand", "--mir-passes=demand")[0],
                     self.build("Demand", "--mir-passes=all")[0]):
            for x in (-8, -1, 0, 1, 7, 257):
                value = run(mode, x)
                self.assertEqual(value, run(base, x))
                self.assertEqual(value[0], 0)
                self.assertEqual(list(map(int, value[1].split())), [
                    2*x + (5 if x < 0 else 4), x*7, 1+sum(i+i*i for i in range(x)),
                    x+6, (x+2)*(x-1)+(x+5)*(x+2)+6, 4*x+7, 8*x+13, 6*x+6,
                    5 if x <= 0 else 2*x+5 if x < 3 else -5,
                    2*x+2, x+1, 6+sum(i+i*i for i in range(x, x+3)),
                    x-1 if x < 0 else x+2, 9*x+12])

    def test_barriers(self):
        base, _, _ = self.build("Barriers", "--mir-passes=none")
        app, mir, ir = self.build("Barriers")
        branch = section(mir, "onlyWhen")
        self.assertLess(branch.index("if "), branch.index("con L"))
        self.assertIn("type { i64 } ; Barriers.Colour", ir.read_text())
        tagged, _, tags = self.build("Barriers", "--mir-passes=demand,tags")
        self.assertIn("type { i8 } ; Barriers.Colour", tags.read_text())
        self.assertEqual(run(tagged, 4), run(base, 4))
        self.assertIn("fast.listAlloc](4)", section(mir, "plain"))
        for fn in ("alias", "tiny"):
            self.assertIn("FastPrelude_snoc", section(mir, fn))
        self.assertEqual(section(mir, "different").count("call "), 2)
        self.assertEqual(section(mir, "separate").count("call "), 2)
        self.assertIn("con L", section(mir, "parts"))
        self.assertIn("type { i1, i64, i1, i64 } ; Barriers.Mixed", ir.read_text())
        for module, n in (("Barriers", 11), ("Demand", 97)):
            control, _, _ = self.build(module, "--mir-passes=none")
            result = run(control, n)
            self.assertNotEqual(result[0], 0)
            self.assertIn("record update", result[2])
            for flags in ((), ("--mir-passes=demand",)):
                self.assertEqual(result, run(self.build(module, *flags)[0], n))
        for x in (-7, 0, 2, 8, 9):
            actual = run(app, x)
            self.assertEqual(actual, run(base, x))
            if x in (0, 9):
                self.assertNotEqual(actual[0], 0)
                self.assertIn("divide by zero" if x == 0 else "region capacity exceeded", actual[2])
            else:
                self.assertEqual(actual[0], 0)

    def test_feedback_and_stale_input(self):
        base, raw, _ = self.build("Demand", "--mir-passes=none")
        name = re.search(r"^fn (\w+_Demand_cost)\(", raw, re.M)[1]
        report = f"fn=(3) {name}\ncfn=(3)\ncalls=2 4\ncfn={name}\ncalls=5 8\n"
        calls = pgo.call_counts(report)
        self.assertEqual(calls, Counter({name: 7}))
        with self.assertRaises(ValueError):
            pgo.encode(raw, calls, 8)
        profile = self.tmp / "profile"
        data = pgo.encode(raw, calls, 7)
        profile.write_bytes(data.encode())
        app, mir, _ = self.build("Demand", "--profile-use="+str(profile))
        self.assertNotIn("_Demand_cost(", section(mir, "hot"))
        self.assertIn("_Demand_cost(", section(self.build("Demand")[1], "hot"))
        for x in (-3, 0, 3, 8):
            self.assertEqual(run(app, x), run(base, x))
        for bad in ("", data.replace("FHS-PGO-1", "FHS-PGO-0"), data+"x",
                    data.replace(name, "unknown", 1), data.replace(name, name+"\n"+name, 1)):
            profile.write_bytes(bad.encode())
            proc = subprocess.run([FHS, "-S", "-O2", "--profile-use="+str(profile),
                                   ROOT / "tests/demand/Demand.hs", "-o", self.tmp / "stale.ll"],
                                  env=ENV, capture_output=True, timeout=30)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(b"invalid or stale", proc.stderr)

    @unittest.skipUnless(sys.platform.startswith("linux"), "offline Linux measurement")
    def test_traffic(self):
        runs = [aggregate_stats.measure(self.build("Demand", *flags)[2], b"4\n")
                for flags in (("--mir-passes=none",), ())]
        self.assertEqual(runs[0]["stdout_sha256"], runs[1]["stdout_sha256"])
        for key in ("aggregate_materializations", "bytes_copied"):
            self.assertGreater(runs[0][key], runs[1][key])
            self.assertGreater(runs[1][key], 0)


if __name__ == "__main__":
    unittest.main()
