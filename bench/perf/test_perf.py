"""Regression tests for the performance harness, independent of optional native tools."""
from contextlib import redirect_stdout
import io
import json
from pathlib import Path
from subprocess import CompletedProcess
import tempfile
import unittest
from unittest.mock import patch

from .measure import COMPILER_PHASES, ROLES, blocks, validate_queries
from .policy import evaluate, fixed, paired
from .probes import (CPUS, EVENTS, KERNELS, allocations, cachegrind, check_output, kernel,
                     model, parse_cachegrind)
from .report import hotspots, publish
from .workloads import cases, sample, serial


class Evidence(unittest.TestCase):
    def test_cachegrind_excludes_runner_variables_and_user_options(self):
        expected = {"FASTHS_HW": "off", "FASTHS_SIMD": "baseline", "LC_ALL": "C"}
        for lib in ({}, {"VALGRIND_LIB": "/custom/libexec/valgrind"}):
            host = dict(PATH="/tool/bin", VALGRIND_OPTS="--branch-sim=no", FASTHS_HW="on",
                        **lib, **{f"HOST_{i}": "x" for i in range(128)})
            with self.subTest(lib=lib), tempfile.TemporaryDirectory() as temp:
                binary = Path(temp) / "serial"

                def probe(command, data, cwd, env):
                    self.assertEqual(command[0], "/tool/bin/valgrind")
                    self.assertIn("--command-line-only=yes", command)
                    self.assertEqual(env, {**expected, **lib})
                    binary.with_suffix(".cg").write_text(
                        "events: Ir Dr Dw D1mr DLmr Bc Bcm\nfn=fast_main\n"
                        "0 1 0 0 0 0 0 0\nsummary: 1 0 0 0 0 0 0")
                    return CompletedProcess([], 0, b"1\n")

                with patch("shutil.which", return_value="/tool/bin/valgrind"), \
                        patch("bench.perf.probes.run", side_effect=probe):
                    cachegrind(binary, sample(1, 1), ["fast_main"], host)

    def test_matrix(self):
        for suite, size in (("smoke", 5), ("pr", 12), ("full", 50)):
            rows = cases(suite)
            self.assertEqual(len(rows), size)
            self.assertEqual(len({c.name for c in rows}), size)
            self.assertEqual(len({(c.program, c.probe.stdin) for c in rows}), size)
            self.assertTrue(set(KERNELS) <= {c.program for c in rows})
        self.assertTrue(set(cases("pr")) <= set(cases("full")))
        with self.assertRaises(ValueError):
            cases("empty")

    def test_wrong_answer_even_if_compilers_agree(self):
        with self.assertRaises(ValueError):
            check_output(CompletedProcess([], 0, b"999\n"), sample(10, 55))

    def test_filter_period_and_tail_against_direct_reference(self):
        for n in (65535, 65536, 131075):
            total = 0
            for i in range(1, 4):
                xs = [v for v in range(i, i + n) if v*v*6364136223846793005 & 65536 == 0]
                total += len(xs) + xs[-1]
            self.assertEqual(serial(7, n, 3).stdout, f"{total}\n".encode())

    def test_proof_requires_actual_reachability_and_safety(self):
        report = dict(status="proven", queries=[
            dict(entry="fh_alloc", property="allocator fast path reachable", result="sat"),
            dict(entry="fh_alloc", property="allocator bounds", result="unsat"),
            dict(entry="fh_alloc", property="allocator rounding", result="unsat")])
        validate_queries(report)
        for query in report["queries"]:
            with self.subTest(query=query["property"]), patch.dict(query, result="unknown"):
                with self.assertRaises(ValueError):
                    validate_queries(report)
        report["queries"].pop()
        with self.assertRaises(ValueError):
            validate_queries(report)

    def test_cachegrind_uses_event_names_and_verified_symbols(self):
        data = ("events: Dr Ir Dw D1mr DLmr Bc Bcm\nfn=loader\n0 2 8 1 0 0 1 0\n"
                "fn=fast_main\n0 1 4 1 0 0 1 0\n1 0 3 0 0 0 1 1\n"
                "summary: 3 15 2 0 0 3 1")
        result = parse_cachegrind(data, ["fast_main"])
        self.assertEqual(result["events"]["Ir"], 15)
        self.assertEqual(result["frame_ir"], {"fast_main": 7})
        for bad in (data.split("summary:")[0], data.replace("Bcm", "Bim"),
                    data.replace("fast_main", "unknown"), data.replace("3 15", "3 2"),
                    data.replace("3 15", "3"), data + "\nsummary: 3 15 2 0 0 3 1",
                    data.replace("0 3 0 0", "0 -3 0 0")):
            with self.assertRaises(ValueError):
                parse_cachegrind(bad, ["fast_main"])

    def test_ambiguous_or_inconsistent_allocation_data(self):
        counts = dict(errors=0, allocations=1, inline_allocations=1, region_peak_bytes=8,
                      region_max_depth=1)
        line = b"FASTHS_METRICS " + json.dumps(counts).encode() + b"\n"
        header = b"FHS_AGGREGATES 32 2\n"
        with patch("bench.perf.probes.run", return_value=CompletedProcess([], 0, b"1\n", line+header)):
            self.assertEqual(allocations("tracked", sample(1, 1), {})["bytes_copied"], 32)
            self.assertEqual(allocations("tracked", sample(1, 1), {})["aggregate_materializations"], 2)
            self.assertIsNone(allocations("tracked", sample(1, 1), {}, False)["aggregate_materializations"])
        line += header
        for stderr in (b"", line + line, line+header, line.replace(b'"errors": 0', b'"errors": 1'),
                       line.replace(b'"inline_allocations": 1', b'"inline_allocations": 2')):
            with patch("bench.perf.probes.run", return_value=CompletedProcess([], 0, b"1\n", stderr)):
                with self.assertRaises(ValueError):
                    allocations("tracked", sample(1, 1), {})

    def test_loop_boundary_and_arm_immediate(self):
        asm = ("_fast_main:\nLBB1_2:\n ; => This Inner Loop Header: Depth=1\n"
               "add x1, x1, #1 ; increment\nb.ne LBB1_2\n ; -- End function\n")
        self.assertEqual(kernel(asm, True), "LBB1_2:\nadd x1, x1, #1\nb.ne LBB1_2\n")
        x86 = "fast_main:\n.LBB1_2: # => This Inner Loop Header: Depth=1\ninc %rax\njne .LBB1_2\n"
        self.assertIn("jne .LBB1_2", kernel(x86, False))
        for bad in (asm + asm, asm.replace("add", "bl f\nadd"), asm.replace("b.ne", "b"),
                    asm.replace("b.ne LBB1_2", "b.ne LBB2_3"), asm.replace("fast_main", "cold")):
            with self.assertRaises(ValueError):
                kernel(bad, True)

    def test_mca_zero_exit_with_assembler_diagnostic(self):
        clang = CompletedProcess([], 0, b"_fast_main:\nLBB0_1: ; This Inner Loop Header:\n"
                                        b"add x1, x1, #1\nb.ne LBB0_1\n", b"")
        mca = CompletedProcess([], 0, b"{}", b"error: assembler local symbol not defined")
        with patch("bench.perf.probes.run", side_effect=[clang, mca]):
            with self.assertRaisesRegex(ValueError, "llvm-mca diagnostic"):
                model(Path("program"), "apple-m1")


def observation(role):
    return dict(wall_ns=200_000_000, rss_kib=1024)


def fixture():
    programs, inputs, runs = {}, {}, {}
    for case in cases("smoke"):
        builds, profiles = {}, {}
        for role in ROLES:
            models = {cpu: dict(summary=dict(TotalCycles=1234)) for cpu in CPUS}
            builds[role] = dict(text_bytes=500, certificate=dict(stack_bytes=128), models=models)
            profiles[role] = dict(cache=dict(events=dict.fromkeys(EVENTS, 100), verified_ir=80,
                                             frame_ir=dict(fast_main=80)),
                                  memory=dict(allocations=0, region_peak_bytes=0, bytes_copied=32,
                                              aggregate_materializations=1))
        programs[case.program] = dict(builds=builds)
        inputs[case.name] = dict(profiles=profiles)
        runs[case.name] = blocks("smoke", "native", observation)
    compilers = {name: blocks("smoke", name, observation) for name in COMPILER_PHASES}
    return dict(suite="smoke", programs=programs, inputs=inputs, runs=runs,
                compiler_runs=compilers, revisions=dict.fromkeys(ROLES, "a" * 40))


class PerformancePolicy(unittest.TestCase):
    def test_historical_ir_has_unknown_materialization_count(self):
        data = fixture()
        profiles = data["inputs"]["adt"]["profiles"]
        for role in ROLES:
            if role != "candidate":
                profiles[role]["memory"]["aggregate_materializations"] = None
        profiles["candidate"]["memory"]["aggregate_materializations"] = 10
        profiles["candidate"]["memory"]["bytes_copied"] = 64
        with tempfile.TemporaryDirectory() as directory:
            out = Path(directory)
            publish(data, out, False)
            text = (out / "summary.md").read_text()
            self.assertIn("adt | bytes_copied", text)
            self.assertNotIn("adt | aggregate_materializations", text)

    def test_hotspot_growth_visible_despite_flat_total(self):
        data = fixture()
        profiles = data["inputs"]["adt"]["profiles"]
        profiles["candidate"]["cache"]["frame_ir"] = {"fast_main": 70, "new": 10}
        self.assertIn("`new` +10", "\n".join(hotspots(data["inputs"])))

    def test_inclusive_limits_and_zero_to_some(self):
        for metric, limit in (("Ir", 5), ("model_cycles", 8), ("text_bytes", 15),
                              ("rss_kib", 15), ("wall_ns", 10), ("bytes_copied", 15),
                              ("aggregate_materializations", 15)):
            self.assertEqual(fixed(metric, 100, 100 + limit)["status"], "regression")
        self.assertEqual(fixed("verified_ir", 100, 102)["status"], "warning")
        self.assertEqual(fixed("allocations", 0, 1)["status"], "regression")
        self.assertEqual(fixed("allocations", 0, 0)["status"], "within")
        with self.assertRaises(ValueError):
            fixed("Ir", 1, -1)

    def test_pairing_preserves_outliers_and_excludes_warmups(self):
        rows = blocks("pr", "native", observation)
        self.assertEqual(rows, blocks("pr", "native", observation))
        self.assertEqual(len(rows), 34)
        for row in rows:
            row["values"]["candidate"]["wall_ns"] = 1 if row["block"] < 0 else 224_000_000
        rows[-1]["values"]["candidate"]["wall_ns"] *= 100
        score = paired("pr", "native", rows, "base", "wall_ns")
        self.assertEqual(score["status"], "regression")
        self.assertAlmostEqual(score["ratio"], 1.12)
        self.assertEqual(score["statistics"][1]["maximum"], 22_400_000_000)
        with self.assertRaises(ValueError):
            paired("pr", "native", rows[:-1], "base", "wall_ns")
        rows[0]["values"].pop("anchor")
        with self.assertRaises(ValueError):
            paired("pr", "native", rows, "base", "wall_ns")

    def test_inconsistent_seeds_and_short_runs_never_block(self):
        rows = blocks("pr", "native", observation)
        for row in rows:
            if row["seed"] == rows[0]["seed"]:
                row["values"]["candidate"]["wall_ns"] *= 2
        self.assertEqual(paired("pr", "native", rows, "base", "wall_ns")["status"], "inconclusive")
        rows = blocks("pr", "native", lambda role: dict(wall_ns=200 if role == "candidate" else 100))
        self.assertEqual(paired("pr", "native", rows, "base", "wall_ns")["status"], "short")

    def test_missing_model_or_missing_workload_is_fatal(self):
        data = fixture()
        del data["programs"]["adt"]["builds"]["anchor"]["models"]["apple-m1"]
        with self.assertRaises(KeyError):
            evaluate(data)
        data = fixture()
        del data["inputs"]["private"]
        with self.assertRaises(KeyError):
            evaluate(data)

    def test_only_anchor_detects_cumulative_loss_and_artifact_survives_enforcement(self):
        data = fixture()
        data["inputs"]["mir"]["profiles"]["anchor"]["cache"]["events"]["Ir"] = 50
        data["inputs"]["loop"]["profiles"]["candidate"]["cache"]["events"]["Ir"] = 10
        with tempfile.TemporaryDirectory() as temp, redirect_stdout(io.StringIO()):
            out = Path(temp)
            publish(data, out, False)
            self.assertEqual(data["policy"]["counts"]["regression"], 1)
            self.assertIn("anchor | mir | Ir", (out / "summary.md").read_text())
            with self.assertRaises(SystemExit):
                publish(data, out, True)
            result = json.loads((out / "report.json").read_text())
            self.assertEqual(result["mode"], "enforced")
            self.assertEqual(result["runs"], data["runs"])


if __name__ == "__main__":
    unittest.main()
