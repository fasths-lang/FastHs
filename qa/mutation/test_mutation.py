import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from mutants import CRITICAL
from run import ROOT, classify, controls_passed, require_unchanged, status
from translation import check_alive, instruction_stream, undef_control

GOOD = ("mircheck selftest: 20/20 rejected as expected\n"
        "mutation controls passed\n")
IR = """define hidden fastcc i64 @fh2_Arithmetic_mix(i64 %x, i64 %y) #0 {
entry:
  %tmp = mul i64 %x, 5
  %sum = add i64 %tmp, %y
  ret i64 %sum
}
"""


def result(code=0, out="", err=""):
    return subprocess.CompletedProcess([], code, out, err)


class MutantTests(unittest.TestCase):
    def test_nonempty_unique_real_edits(self):
        self.assertTrue(CRITICAL)
        self.assertEqual(len(CRITICAL), len({m.name for m in CRITICAL}))
        for mutant in CRITICAL:
            source = (ROOT / "src/Fhs" / mutant.module).read_text(encoding="utf-8")
            with self.subTest(rule=mutant.name):
                self.assertNotEqual(source, mutant.apply(source))
                with self.assertRaises(ValueError):
                    mutant.apply(source + source)
                with self.assertRaises(ValueError):
                    mutant.apply("")

    def test_correct_witness_only(self):
        m = CRITICAL[0]
        witness = "error: " + m.witness
        self.assertEqual(classify(result(1, err=witness), m), "detected")
        self.assertEqual(classify(result(out=GOOD), m), "survived")
        for bad in (result(-11, err=witness), result(1, err="other failure"), result(0),
                    result(1, err=witness + "\nadditional error")):
            self.assertEqual(classify(bad, m), "invalid")

    def test_bad_baseline_fails_closed(self):
        self.assertTrue(controls_passed(result(out=GOOD)))
        self.assertFalse(controls_passed(result(out=GOOD.replace("20/20", "19/20"))))
        self.assertFalse(controls_passed(result(out=GOOD.replace("20/20", "19/19"))))
        self.assertFalse(controls_passed(result(out=GOOD, err="runtime error")))

    def test_mid_campaign_rebuild_fails_closed(self):
        report = {"compiler_sha256": "one", "mutants": [{"module": "Mir.hs", "original_sha256": "two"}]}
        with patch("run.digest", side_effect=["one", "two"]):
            require_unchanged(report)
        for changed in (["other"], ["one", "different"]):
            with patch("run.digest", side_effect=changed), self.assertRaises(ValueError):
                require_unchanged(report)

    def test_incomplete_checks(self):
        report = {"critical": 1, "detected": 1, "control": {"status": "dynamically_tested"},
                  "required_provers": ["alive2"], "alive2": {"status": "pending"},
                  "z3": {"status": "formally_proven"}}
        self.assertEqual(status(report), "pending")
        report["required_provers"] = ["z3"]
        self.assertEqual(status(report), "dynamically_tested")
        report["detected"] = 0
        self.assertEqual(status(report), "failed")
        report["critical"] = 0
        self.assertEqual(status(report), "failed")


class TranslationTests(unittest.TestCase):
    def test_only_supported_ir(self):
        self.assertEqual(instruction_stream(IR, "Arithmetic_mix")[2], "%sum")
        with self.assertRaises(ValueError):
            instruction_stream(IR, "Zero_step")
        for other in (IR + IR, IR.replace("mul", "mul nsw"), IR.replace("mul", "sdiv"),
                      IR.replace("mul", "mul nuw"), IR.replace("%x, 5", "undef, 5"),
                      IR.replace("i64 %x,", "i64 noundef %x,"), IR.replace("i64", "i32")):
            with self.assertRaises(ValueError):
                instruction_stream(other, "Arithmetic_mix")

    def test_undef_control_requires_a_real_undef_witness(self):
        good = "Summary:\n  1 correct transformations\n  0 incorrect transformations\n" \
               "  0 failed-to-prove transformations\n  0 Alive2 errors\n"
        wrong = good.replace("1 correct", "0 correct").replace("0 incorrect", "1 incorrect")
        with tempfile.TemporaryDirectory() as directory, patch.dict(os.environ, {"ALIVE_TV": sys.executable}):
            for verdict, expected in ((good, "failed"), (wrong, "failed"),
                                      ("i4 %x = undef\n" + wrong, "dynamically_tested")):
                calls = iter([result(out=good), result(out=verdict)])
                report = undef_control(Path(directory), lambda *a, **kw: next(calls))
                self.assertEqual(report["status"], expected)

    def test_alive2_uses_summary_and_control(self):
        def summary(ok, bad, unknown=0):
            return result(out=f"Summary:\n  {ok} correct transformations\n"
                          f"  {bad} incorrect transformations\n"
                          f"  {unknown} failed-to-prove transformations\n  0 Alive2 errors\n")

        with patch.dict(os.environ, {"ALIVE_TV": sys.executable}):
            cases = iter((summary(1, 0), summary(0, 1)))
            valid = check_alive(Path("."), lambda *a, **kw: next(cases))
            self.assertEqual(valid["status"], "formally_proven")
            for bad in (result(), summary(1, 0), summary(0, 0), summary(0, 0, 1),
                        summary(0, 1), summary(2, 0)):
                invalid = check_alive(Path("."), lambda *a, **kw: bad)
                self.assertEqual(invalid["status"], "failed")


if __name__ == "__main__":
    unittest.main()
