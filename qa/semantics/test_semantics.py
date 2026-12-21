import argparse
import hashlib
import json
import math
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

from generate import FAMILIES, emit, integer, lit, negative, program, syntax, var
from model import (Action, Expr, MAX, MIN, Observation, Program, Trap, division,
                   evaluate, fp_div, from_bits, interpret, signed, to_bits)
from render import render, render_batch
from run import mir_observation


class MIRComparison(unittest.TestCase):
    def test_stdout_before_trap_and_invalid_dead_arm(self):
        text = """=== MIR Entry: main ===
fn main(w:unit@param_val) -> unit  [frame=16 bytes] {
  n:i64@reg = prim[fast.readInt](w)
  p:unit@reg = prim[fast.printInt](n, w)
  if true {
    q:i64@reg = prim[quot](n, 0)
    return w
  } else {
    return p
  }
}
"""
        self.assertEqual(mir_observation(text, 3, "mir-O1"), Observation(1, "3\n", "divide by zero\n"))
        with self.assertRaises(Failure):
            mir_observation(text.replace("return p", "return n"), 3, "mir-O1")
        with self.assertRaises(Failure):
            mir_observation("", 0, "mir-O1")
from run import (EXE, Campaign, Failure, check_frontend, compare, minimize, observe,
                 shared_observations)


class ReferenceTests(unittest.TestCase):
    def test_signed_arithmetic(self):
        self.assertEqual((signed(MAX + 1), signed(MIN - 1)), (MIN, MAX))
        for a, b, q, r in ((-7, 2, -3, -1), (7, -2, -3, 1), (-7, -2, 3, -1),
                           (MAX, 2, 4611686018427387903, 1)):
            self.assertEqual((division("quot", a, b), division("rem", a, b)), (q, r))
        self.assertEqual(division("rem", MIN, -1), 0)
        with self.assertRaisesRegex(Trap, "overflow"):
            division("quot", MIN, -1)
        with self.assertRaisesRegex(Trap, "divide by zero"):
            division("rem", 1, 0)

    def test_ieee(self):
        for ty, sign in (("Float", 1 << 31), ("Double", MIN)):
            self.assertEqual(to_bits(ty, -0.0), sign)
            self.assertEqual(to_bits(ty, from_bits(ty, 1)), 1)
        self.assertEqual(to_bits("Float", 16777217.0), to_bits("Float", 16777216.0))
        self.assertEqual(to_bits("Float", 1e40), 0x7f800000)
        self.assertEqual(fp_div(2.0, -0.0), -math.inf)
        self.assertTrue(math.isnan(fp_div(0.0, 0.0)))

    def test_branches_and_strict_arguments(self):
        bad = integer("quot", lit(7), lit(0))
        test = integer("if", Expr("Bool", "literal", value=True), lit(2), bad)
        self.assertEqual(evaluate(test, {}), 2)
        with self.assertRaises(Trap):
            evaluate(integer("discard", bad), {})

    def test_effect_order(self):
        bad = integer("quot", lit(1), var("n"))
        bound = Program("strict-trap", 0, (emit(lit(42)), emit(bad)))
        eager = Program("strict-trap", 0, (Action("sequence", (lit(42), bad)),))
        self.assertEqual(interpret(bound), Observation(1, "42\n", "divide by zero\n"))
        self.assertEqual(interpret(eager), Observation(1, "", "divide by zero\n"))
        self.assertIn("_ <- printInt", render(bound))
        self.assertIn(" >> printInt", render(eager))

    def test_fold_evaluates_initial_accumulator_before_the_range(self):
        lo = integer("quot", lit(1), lit(0))
        start = integer("quot", lit(MIN), lit(-1))
        with self.assertRaisesRegex(Trap, "overflow"):
            evaluate(integer("fold", var("x"), lo, lit(4), start), {})

    def test_effect_scopes(self):
        nested = (Action("write", ("r", lit(4))), Action("raise"), emit(lit(999)))
        handler = (Action("get", ("v", "r")), emit(var("v")))
        body = (Action("new", ("r", lit(3))), Action("catch", (nested, handler)), emit(lit(7)))
        self.assertEqual(interpret(Program("exception", 0, body)), Observation(0, "4\n7\n", ""))

    def test_capture_dispatch_pattern_and_fold_order(self):
        f = integer("+", var("x"), var("n"))
        self.assertEqual(evaluate(integer("twice", f, lit(4)), {"n": 3}), 10)
        truth = Expr("Bool", "literal", value=True)
        pair = Expr("Box Int", "pair", (lit(4), truth, lit(5)))
        self.assertEqual(evaluate(integer("match", pair), {}), 9)
        self.assertEqual(evaluate(integer("score", truth), {}), 17)
        self.assertEqual(evaluate(integer("score", lit(1)), {}), 2)
        fold = integer("fold", var("x"), lit(1), lit(4), lit(0), value=True)
        self.assertEqual(evaluate(fold, {}), 3 * 131 + 1)

    def test_generated_diversity_and_replay(self):
        collection = [program(419, i) for i in range(240)]
        self.assertEqual({p.family for p in collection}, set(FAMILIES))
        self.assertEqual(len({render(p) for p in collection}), len(collection))
        for i, case in enumerate(collection):
            self.assertEqual(case, program(419, i))
            obs = interpret(case)
            self.assertEqual(obs.code, int(case.family == "strict-trap"))
            if case.body[-1].op == "mirror":
                a, b = obs.stdout.splitlines()
                self.assertEqual(a, b)
        self.assertEqual(len({negative(419, i).family for i in range(10)}), 10)
        self.assertEqual(len({syntax(419, i).diagnostic for i in range(1, 15, 2)}), 7)


class GateTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)
        args = argparse.Namespace(valid=1, negative=1, parser=1, seed=419,
                                  shards=1, shard_index=0, timeout=2,
                                  ghc_batch_size=0, workers=1, require_ghc=True, out=self.work / "report.json")
        self.runner = Campaign(args, self.work)

    def test_batch_preserves_each_ghc_body(self):
        cases = [(i, program(419, i)) for i in range(11)]
        text = render_batch(cases)
        for i, case in cases:
            rhs = render(case, ghc=True).split("\nmain = ", 1)[1]
            self.assertIn(f"run{i} = " + rhs, text)
            self.assertEqual(text.count(f'["{i}"] -> run{i}\n'), 1)
        for bad in ([], [cases[0], cases[0]], [(11, program(419, 11))]):
            with self.assertRaises(ValueError):
                render_batch(bad)

    def test_batch_requires_fresh_executable_and_selector_control(self):
        member = [(0, program(419, 0))]
        app = self.work / ("Oracle" + EXE)
        app.touch()
        with patch.object(self.runner, "call", return_value=Observation(0, "", "")):
            with self.assertRaises(Failure) as caught:
                self.runner.compile_batch(member)
        self.assertEqual(caught.exception.stage, "ghc-build")
        self.assertFalse(app.exists())

        def wrong_selector(stage, cmd):
            if stage == "ghc-build":
                app.touch()
            return Observation(0, "", "")

        with patch.object(self.runner, "call", side_effect=wrong_selector), self.assertRaises(Failure) as caught:
            self.runner.compile_batch(member)
        self.assertEqual(caught.exception.stage, "ghc-selector")
        self.assertEqual(self.runner.report["ghc"]["batches"], 0)

    def test_batch_preserves_shard_indices_and_individual_evidence(self):
        indices = range(2, 100, 3)
        args = self.runner.args
        args.ghc_batch_size, args.require_ghc = 8, False
        batched = Campaign(args, self.work)
        self.assertTrue(batched.report["ghc"]["required"])
        reports = []
        for runner in (self.runner, batched):
            runner.ghc = "ghc"
            with patch.object(runner, "compile_batch", return_value=Path("batch")) as compile_group:
                for i, case, app in runner.cases("valid", indices):
                    with patch.object(runner, "check", return_value=interpret(case)) as check:
                        runner.run_case("valid", i, case, app)
                        if runner.batch_size and case.family != "strict-trap":
                            check.assert_called_once_with("valid", case, [Path("batch"), str(i)])
                if runner.batch_size:
                    compiled = [i for call in compile_group.call_args_list for i, _ in call.args[0]]
                    self.assertEqual(compiled, [i for i in indices if program(419, i).family != "strict-trap"])
            runner.save()
            reports.append((runner.report["valid"], runner.report["digest"],
                            runner.report["ghc"]["observations_sha256"], runner.report["ghc"]["tested"]))
        self.assertEqual(reports[0], reports[1])
        self.assertEqual(reports[0][0], len(indices))

    def test_batch_build_failure_preserves_reproducer(self):
        self.runner.batch_size = 4
        with patch.object(self.runner, "compile_batch", side_effect=Failure("hangs", "ghc-build", "timeout")):
            with self.assertRaises(Failure):
                list(self.runner.cases("valid", range(2)))
        folder = self.work / "report.failures" / "batch-0"
        self.assertIn("run1 :: IO ()", (folder / "Oracle.hs").read_text())
        self.assertEqual(json.loads((folder / "inputs.json").read_text())["1"], program(419, 1).stdin)

    def test_rejection_is_specific(self):
        for kind, item in (("negative", negative(9, 0)), ("parser", syntax(9, 1))):
            check_frontend(kind, item, Observation(1, "", item.diagnostic))
            for result in (Observation(0, "", ""), Observation(1, "", "other"),
                           Observation(2, "", item.diagnostic)):
                with self.assertRaises(Failure):
                    check_frontend(kind, item, result)
        with self.assertRaises(Failure):
            check_frontend("parser", syntax(9, 0), Observation(0, "", ""))

    def test_negative_rejection_must_not_emit_ir(self):
        case = negative(419, 0)
        ll = self.work / "negative.ll"
        ll.write_text("stale")
        rejection = Observation(1, "", case.diagnostic)
        with patch.object(self.runner, "call", return_value=rejection):
            self.runner.check("negative", case)
            self.assertFalse(ll.exists())

        def emit_ir(*args):
            ll.write_text("unexpected")
            return rejection

        with patch.object(self.runner, "call", side_effect=emit_ir), self.assertRaises(Failure) as caught:
            self.runner.check("negative", case)
        self.assertEqual(caught.exception.kind, "unexpected_ir")

    def test_missing_required_ghc_stops_before_execution(self):
        self.runner.fhs = Path(sys.executable)
        self.runner.ghc = None
        with patch.object(self.runner, "call") as call:
            self.assertEqual(self.runner.run(), 2)
            call.assert_not_called()
        self.assertEqual(self.runner.report["status"], "Pending")

    def test_batch_cannot_pass_when_no_valid_programs_are_requested(self):
        args = self.runner.args
        args.ghc_batch_size, args.valid, args.require_ghc = 32, 0, False
        runner = Campaign(args, self.work)
        runner.fhs = Path(sys.executable)
        with patch.object(runner, "check"):
            self.assertEqual(runner.run(), 2)
            self.assertEqual(runner.report["status"], "Pending")

    def test_strict_only_shard_cannot_claim_ghc_coverage(self):
        args = self.runner.args
        args.shard_index, args.shards, args.valid = 11, 12, 12
        runner = Campaign(args, self.work)
        runner.fhs = Path(sys.executable)
        runner.ghc = "ghc"
        with patch.object(runner, "prepare"), patch.object(runner, "check"):
            runner.report.update(compiler_sha256=hashlib.sha256(runner.fhs.read_bytes()).hexdigest())
            self.assertEqual(runner.run(), 2)
            self.assertEqual(runner.report["ghc"]["incompatible"], 1)
            self.assertEqual(runner.report["status"], "Pending")

    def test_upstream_scope(self):
        data = Observation(0, "".join(f"{i}\n" for i in range(1, 37)), "")
        projected = shared_observations(data).stdout.splitlines()
        self.assertEqual(len(projected), 32)
        self.assertEqual(projected[26:28], ["27", "32"])
        with self.assertRaises(Failure):
            shared_observations(Observation(0, "", ""))

    def test_missing_compiler_is_pending(self):
        self.runner.fhs = self.work / "missing"
        self.assertEqual(self.runner.run(), 2)
        self.assertEqual(json.loads(self.runner.args.out.read_text())["status"], "Pending")

    def test_incomplete_ghc_cannot_certify(self):
        self.runner.ghc = None
        self.runner.fhs = Path(sys.executable)
        with patch.object(self.runner, "prepare") as prepare, patch.object(self.runner, "check"):
            prepare.side_effect = lambda: self.runner.report.update(
                compiler_sha256=hashlib.sha256(self.runner.fhs.read_bytes()).hexdigest())
            self.assertEqual(self.runner.run(), 2)
            self.assertEqual(self.runner.report["status"], "Pending")

    def test_mismatch_shrinks_and_preserves_original(self):
        case = program(419, 3)
        real = Observation(0, "1\n", "")
        wrong = Observation(0, "0\n", "")

        def defective(_, value):
            compare(real, wrong, "native-O1")

        with patch.object(self.runner, "check", side_effect=defective):
            with self.assertRaises(Failure):
                self.runner.run_case("valid", 3, case)
        report = json.loads(self.runner.args.out.read_text())
        self.assertEqual((report["status"], report["valid"], report["mismatches"]), ("Failed", 0, 1))
        folder = Path(report["failures"][0]["artifacts"])
        self.assertEqual((folder / "original.hs").read_text(), render(case))
        self.assertLess((folder / "reduced.hs").stat().st_size, len(render(case)))
        self.assertEqual(minimize(case, ("crashes", "native-O1"), lambda x: defective(None, x)), case)

    def test_changed_compiler_invalidates_evidence(self):
        self.runner.fhs = Path(sys.executable)
        with patch.object(self.runner, "prepare"), patch.object(self.runner, "check", return_value=Observation(0, "", "")):
            self.runner.report.update(compiler_sha256="changed")
            self.assertEqual(self.runner.run(), 1)
            self.assertEqual(self.runner.report["failures"][0]["reason"], "compiler_changed")

    def test_subprocess_timeout_is_failure(self):
        with self.assertRaises(Failure) as ctx:
            observe([sys.executable, "-c", "import time; time.sleep(2)"], self.work, "", 0.05, "test")
        self.assertEqual(ctx.exception.signature, ("hangs", "test"))


if __name__ == "__main__":
    unittest.main()
