"""IR witnesses, public-compiler regressions and executable negative controls."""
from collections import Counter
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
sys.path.insert(0, str(ROOT))
from qa.runtime.instrument import instrument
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

    def builders(self, *flags):
        return self.build("Builders", "--recursion-limit=12", *flags)

    def test_buffer_contracts_stay_conservative(self):
        source = (ROOT / "tests/demand/BufferTV.hs").read_text()
        path = self.tmp / "BufferTV.hs"
        for fn in ("values", "linked", "push", "packed"):
            path.write_text(source.replace(fn+" ::", "{-# NoAlloc #-}\n"+fn+" ::"))
            for mode in ("none", "demand"):
                result = subprocess.run([FHS, "-S", "-O2", "--mir-passes="+mode, path,
                                         "-o", self.tmp / "reject.ll"], env=ENV,
                                        text=True, capture_output=True, timeout=30)
                self.assertNotEqual(result.returncode, 0, (fn, mode))
                self.assertIn("BufferTV."+fn+" exceeds or cannot prove MaxRegion 0", result.stderr)

    def test_returned_lists(self):
        base, _, unoptimized = self.builders("--mir-passes=none")
        self.assertNotIn("; caller list buffer", unoptimized.read_text())
        variants = [self.builders(*flags) for flags in (
            (), ("--mir-passes=demand",), ("--mir-passes=all",), ("--max-frame=384",))]
        for app, _, path in variants:
            ir = path.read_text()
            self.assertEqual(ir.count("; caller list buffer"), 4)
            self.assertEqual(ir.count("; direct list element"), 2)
            self.assertIn("_Builders_series(ptr %list.dst,", ir)
            self.assertIn("_Builders_series(ptr null,", ir)
            self.assertNotIn("_Builders_chain(ptr %list.dst", ir)
            self.assertIn("call ptr @fh_cons_into(ptr %list.dst,", ir)
            self.assertIn("call ptr @fh_list_into(ptr %list.dst,", ir)
            sizes = [int(n) for n in re.findall(r"%list.dst = alloca \[(\d+) x i8\]", ir)]
            # The 9-item branch needs room for 16 elements. A smaller
            # frame detaches during the last growth, retaining all 8.
            if app == variants[-1][0]:
                self.assertLessEqual(max(sizes), 384)
            else:
                self.assertEqual(sorted(sizes), [56, 112, 232, 424])

        for x, n, bytes_used in [(-4, 3, 240), (0, 9, 864), (3, 5, 456)]:
            def weight(values):
                a, b, c, *rest = values
                return a + 3*(b+1) + 5*(c+2) + sum(values) + len(rest)

            normal = weight(list(range(x, x+n)))
            prefix = [x, x+1, x+2]
            forked = weight(prefix) + 3*weight(prefix + [x+4]) + 7*weight([x, x+3, x+5])
            for mode, (expected, threshold) in enumerate([
                    (normal, bytes_used), (11*x+11, 96), (forked, 432),
                    (normal+4096-bytes_used, 0), (9*x+41, 40), (11*x, 96)]):
                for cap in {0, 4096, threshold, max(0, threshold-1), threshold+1}:
                    query = f"{mode}\n{cap}\n{x}"
                    reference = run(base, query)
                    if cap < threshold:
                        self.assertEqual(reference[0], 1)
                        self.assertIn("region capacity exceeded", reference[2])
                    else:
                        self.assertEqual(reference, (0, f"{expected}\n", ""))
                    for app, _, _ in variants:
                        self.assertEqual(run(app, query), reference, (app, mode, cap, x))

    @unittest.skipUnless(sys.platform.startswith("linux"), "offline Linux measurement")
    def test_return_buffer_traffic(self):
        cc = os.environ.get("CLANG", "clang")
        obj = self.tmp / "tracked.o"
        subprocess.run([cc, "-O1", "-fno-builtin", "-DFAST_RT_TRACK", "-DFAST_POOL_SIZE=1048576ULL",
                        "-c", ROOT / "rt/fastrt.c", "-o", obj], check=True, timeout=60)
        for flags, counts in [
                (("--mir-passes=none",), [4, 4, 5, 4, 1, 4, 5]),
                ((), [0, 0, 3, 4, 0, 4, 0]),
                (("--max-frame=384",), [0, 0, 3, 4, 0, 4, 2])]:
            _, _, path = self.builders(*flags)
            ir = path.read_text()
            read = "  %cur = load ptr, ptr @fast_rt_cur_ptr"
            for invalid in (ir + read + "\n", ir.replace(read, "  store ptr null, ptr @fast_rt_cur_ptr"),
                            ir.replace(read, read + "\n" + read)):
                with self.assertRaisesRegex(ValueError, "cursor"):
                    instrument(invalid)
            tracked = path.with_suffix(".tracked.ll")
            tracked.write_text(instrument(ir))
            app = tracked.with_suffix("")
            subprocess.run([cc, "-O2", "-Wno-override-module", tracked, obj, "-o", app],
                           check=True, timeout=60)
            for i, count in enumerate(counts):
                query = f"{i if i < 6 else 0}\n4096\n{3 if i < 6 else 0}"
                status, stdout, stderr = run(app, query)
                self.assertEqual((status, stdout), (0, run(self.builders()[0], query)[1]))
                self.assertTrue(stderr.startswith("FASTHS_METRICS "))
                metrics = json.loads(stderr.split(" ", 1)[1])
                self.assertEqual(metrics["allocations"], count, (flags, query))
                self.assertEqual(metrics["errors"], 0)
                if i in (2, 3, 6) and count:
                    self.assertEqual(metrics["region_peak_bytes"], {2: 432, 3: 456, 6: 864}[i])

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
