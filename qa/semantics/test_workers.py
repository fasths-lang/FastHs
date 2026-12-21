"""Check bounded workspaces and reproducible evidence without native dependencies."""
from argparse import Namespace
import hashlib
import io
import json
from pathlib import Path
import sys
import tempfile
from threading import Barrier, Event
import unittest
from unittest.mock import patch

from generate import program
from model import interpret
from render import render
from run import Campaign, Failure, main


class WorkerTests(unittest.TestCase):
    def campaign(self, workers, batch=0):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        path = Path(tmp.name)
        args = Namespace(valid=50, negative=21, parser=29, seed=419, shards=2, shard_index=1,
                         timeout=2, ghc_batch_size=batch, workers=workers, require_ghc=True,
                         out=path / "report.json")
        runner = Campaign(args, path)
        runner.fhs = Path(sys.executable)
        runner.ghc = "ghc"
        runner.report["compiler_sha256"] = hashlib.sha256(runner.fhs.read_bytes()).hexdigest()
        return runner

    def test_reordered_results_match_serial_evidence(self):
        for batch in (0, 5):
            reports = []
            for workers in (1, 3, 4):
                runner = self.campaign(workers, batch)
                first, second = program(419, 1), program(419, 3)
                ready, workspaces = Event(), set()

                def build(owner, cases):
                    app = owner.work / "Oracle"
                    app.write_text(json.dumps([i for i, _ in cases]))
                    owner.report["ghc"]["batches"] += 1
                    return app

                def execute(owner, kind, case, cmd=None):
                    workspaces.add(owner.work)
                    if kind == "valid":
                        if case == first and workers > 1:
                            self.assertTrue(ready.wait(timeout=5))
                        if case == second:
                            ready.set()
                        if batch and case.family != "strict-trap":
                            self.assertIn(int(cmd[1]), json.loads(cmd[0].read_text()))
                            self.assertEqual(program(419, int(cmd[1])), case)
                        return interpret(case)

                with patch.object(runner, "prepare"), patch.object(Campaign, "check", execute), \
                        patch.object(Campaign, "compile_batch", build):
                    self.assertEqual(runner.run(), 0)
                self.assertEqual(len(workspaces), workers)
                report = json.loads(runner.args.out.read_text())
                self.assertEqual(report.pop("workers"), workers)
                self.assertEqual((report["valid"], report["negative"], report["parser"]), (25, 10, 14))
                report.pop("seconds")
                reports.append(report)
            self.assertEqual(reports[0], reports[1])
            self.assertEqual(reports[0], reports[2])

    def test_failure_limits_inflight_work_and_reduces_original(self):
        runner = self.campaign(3)
        failing = program(419, 3)
        started = set()

        def execute(owner, kind, case):
            if owner is not runner:
                started.add(case)
            if case.family == failing.family:
                raise Failure("mismatches", "native-O2", "wrong output")
            return interpret(case)

        with patch.object(runner, "prepare"), patch.object(Campaign, "check", execute):
            self.assertEqual(runner.run(), 1)
        self.assertLessEqual(started, {program(419, i) for i in (1, 3, 5)})
        report = json.loads(runner.args.out.read_text())
        self.assertEqual(report["status"], "Failed")
        self.assertEqual((report["valid"], report["negative"], report["mismatches"]), (1, 0, 1))
        self.assertEqual(report["ghc"]["tested"], 1)
        failure, = report["failures"]
        self.assertEqual((failure["index"], failure["stage"]), (3, "native-O2"))
        folder = Path(failure["artifacts"])
        self.assertEqual((folder / "original.hs").read_text(), render(failing))
        self.assertLess(len((folder / "reduced.hs").read_text()), len(render(failing)))

    def test_inflight_failures_are_preserved_in_source_order(self):
        runner = self.campaign(3)
        ready = Barrier(3)
        families = {program(419, i).family for i in (3, 5)}

        def execute(owner, kind, case):
            if owner is not runner:
                ready.wait(timeout=5)
            if case.family in families:
                raise Failure("mismatches", "ghc", "wrong output")
            return interpret(case)

        with patch.object(runner, "prepare"), patch.object(Campaign, "check", execute):
            self.assertEqual(runner.run(), 1)
        report = json.loads(runner.args.out.read_text())
        self.assertEqual([failure["index"] for failure in report["failures"]], [3, 5])
        self.assertEqual((report["valid"], report["mismatches"]), (1, 2))
        for failure in report["failures"]:
            self.assertTrue((Path(failure["artifacts"]) / "reduced.hs").is_file())

    def test_unavailable_worker_tool_is_pending(self):
        runner = self.campaign(2)
        with patch.object(runner, "prepare"), patch.object(Campaign, "check", side_effect=OSError("tool")):
            self.assertEqual(runner.run(), 2)
        report = json.loads(runner.args.out.read_text())
        self.assertEqual((report["status"], report["valid"]), ("Pending", 0))

    def test_worker_count_bounds(self):
        for n in (0, 5):
            with patch.object(sys, "argv", ["run.py", "--workers", str(n)]), \
                    patch.object(sys, "stderr", io.StringIO()), self.assertRaises(SystemExit) as ctx:
                main()
            self.assertEqual(ctx.exception.code, 2)
