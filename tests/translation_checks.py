#!/usr/bin/env python3
"""Exercise arbitrary source and per-entry IR translation checks via the public CLI."""
import contextlib
import hashlib
import io
import json
from pathlib import Path
import re
import sys
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools/z3_verify"))
import validate_translation as tv
import z3

SOURCE = """module Main where
price :: Int -> Int -> Int
price x d = let a = x * 17 + 3
                b = x * 17 + 3
            in quot (a + b) d

main :: IO ()
main = printInt (price 3 2)
"""


class Translation(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.folder = Path(tmp.name)
        self.source = self.folder / "Prices.hs"
        self.source.write_text(SOURCE, encoding="utf-8")
        self.seq = 0
        self.compile = [str(self.source), "--pass=cse"]

    def run_tv(self, args, status="proven", x="*", y="*", more=()):
        self.seq += 1
        out = self.folder / str(self.seq)
        log = io.StringIO()
        with contextlib.redirect_stdout(log):
            code = tv.main([*args, "--entry=Main_price", "--arg="+x, "--arg="+y, "--out", str(out), *more])
        result = json.loads(log.getvalue())
        self.assertEqual(result["status"], status, result.get("reason"))
        self.assertEqual(code, int(status != "proven"))
        self.assertEqual(result, json.loads((out / "report.json").read_text(encoding="utf-8")))
        for name, sha in result["sha256"].items():
            self.assertEqual(hashlib.sha256((out / name).read_bytes()).hexdigest(), sha)
        return out, result

    def test_source_and_real_mutant(self):
        out, r = self.run_tv(self.compile)
        self.assertEqual(r["modes"], ["none", "cse"])
        self.assertTrue(r["changed_functions"])
        self.assertEqual(r["panic_labels"]["after"], ["arithmetic overflow", "divide by zero"])
        self.assertEqual({c["before"].get("panic") for c in r["controls"]},
                         {None, "divide by zero", "arithmetic overflow"})
        for i in (1, 2):
            self.assertIn(f"mutant{i}.ll", r["sha256"])
            self.assertEqual(r["queries"][f"control{i}"]["result"], "sat")
        for name, expected in (("cut", "unsat"), ("missing", "unsat"), ("difference", "unsat"),
                               ("returns", "sat"), ("control", "sat")):
            solver = z3.Solver()
            solver.from_file(str(out / (name+".smt2")))
            self.assertEqual(str(solver.check()), expected)
        args = ["--before", str(out / "before.ll"), "--after"]
        self.run_tv(args+[str(out / "after.ll")], x="-3..14", y="-1..1")
        _, bad = self.run_tv(args+[str(out / "mutant.ll")], "counterexample")
        self.assertEqual(bad["before"]["return"] ^ bad["after"]["return"], 1)
        self.run_tv(args+[str(out / "before.ll")], "unsupported")

    def test_exception_identity_and_division_guards(self):
        out, r = self.run_tv(self.compile, y="0")
        self.assertEqual(r["witness"]["before"], {"panic": "divide by zero"})
        args = ["--before", str(out / "before.ll"), "--after"]
        _, bad = self.run_tv(args+[str(out / "mutant.ll")], "counterexample")
        self.assertEqual(bad["queries"]["difference"]["inputs"][1], 0)
        self.assertNotEqual(bad["before"]["panic"], bad["after"]["panic"])
        broken = self.folder / "unguarded.ll"
        ir = (out / "after.ll").read_text(encoding="utf-8")
        broken.write_text(ir.replace("icmp eq i64 %p_arg_2, 0", "icmp eq i64 %p_arg_2, 42"), encoding="utf-8")
        self.run_tv(args+[str(broken)], "invalid_ir")

    def test_bounded_loop_requires_completeness(self):
        out, _ = self.run_tv(self.compile)
        text = (out / "before.ll").read_text(encoding="utf-8")
        args = []
        for role, expression in [("before", "add i64 %p_arg_2, 0"), ("after", "xor i64 %p_arg_2, 0")]:
            ir, edits = re.subn(r"(_Main_price\(.*?\{)\n.*?^}", r"""\1
entry:
  br label %loop
loop:
  %i = phi i64 [ %p_arg_1, %entry ], [ %next, %again ]
  %more = icmp sgt i64 %i, 0
  br i1 %more, label %again, label %exit
again:
  %next = sub i64 %i, 1
  br label %loop
exit:
  %v = """+expression+"""
  ret i64 %v
}""", text, count=1, flags=re.M | re.S)
            self.assertEqual(edits, 1)
            path = self.folder / (role+".ll")
            path.write_text(ir, encoding="utf-8")
            args.extend(["--"+role, str(path)])
        self.run_tv(args, "incomplete", more=["--unroll=3"])
        self.run_tv(args, x="-2..2", more=["--unroll=6"])

    def test_float_ssa_private_slots_and_signed_zero(self):
        for ty, prefix, width in (("Float", "f32:", 8), ("Double", "f64:", 16)):
            self.source.write_text(f"""module Main where
price :: {ty} -> {ty} -> {ty}
price x y = (if x > y then x else y) + x
main :: IO ()
main = print{ty} (price 1.0 2.0)
""", encoding="utf-8")
            source = [str(self.source), "--pass=ssa"]
            out, report = self.run_tv(source, x=prefix+"*", y=prefix+"*")
            self.assertEqual(report["private_slots"], {"before":1, "after":0, "mutant":0})
            self.assertNotEqual(report["witness"]["before"], report["witness"]["mutant"])
            for query in ("difference", "control"):
                solver = z3.Solver()
                solver.from_file(str(out/(query+".smt2")))
                self.assertEqual(str(solver.check()), report["queries"][query]["result"])
            bits = "0x8"+"0"*(width-1)
            args = ["--before", str(out/"before.ll"), "--after"]
            modified = out/"changed.ll"
            text = (out/"after.ll").read_text(encoding="utf-8")
            modified.write_text(text.replace(" = fadd ", " = fsub ", 1), encoding="utf-8")
            _, bad = self.run_tv(args+[str(modified)], "counterexample", prefix+bits, prefix+bits)
            self.assertEqual(bad["before"]["return"], bits)
            self.assertEqual(bad["after"]["return"], "0x"+"0"*width)
            self.run_tv(source, x=prefix+"finite", y=prefix+"0x"+"0"*width)
            self.run_tv(source, "unsupported", prefix+"0x0", prefix+"*")

    def test_slot_access_refused(self):
        self.source.write_text("""module Main where
price :: Int -> Int -> Int
price x y = (if x > y then x else y) + x
main :: IO ()
main = printInt (price 1 2)
""", encoding="utf-8")
        out, _ = self.run_tv([str(self.source), "--pass=ssa"])
        text = (out/"before.ll").read_text(encoding="utf-8")
        edited = out/"bad.ll"
        for bad in [re.sub(r"  store i64 %p_arg_1, ptr %slot_\w+\n", "", text, count=1),
                    text.replace(" = alloca i64", " = alloca i64, align 1", 1)]:
            self.assertNotEqual(text, bad)
            edited.write_text(bad, encoding="utf-8")
            self.run_tv(["--before",str(edited),"--after",str(out/"after.ll")],"unsupported")

    def test_bad_domains_effects_and_timeouts(self):
        for domain in ("4..2", "9223372036854775808", "NaN"):
            self.run_tv(self.compile, "unsupported", x=domain)
        out, _ = self.run_tv(self.compile)
        after = self.folder / "effect.ll"
        ir = (out / "after.ll").read_text(encoding="utf-8")
        effect = ir.replace("  %t0 = mul i64", "  call void @fast_rt_region_check(i64 16)\n  %t0 = mul i64")
        if "declare void @fast_rt_region_check(" not in effect:
            effect += "\ndeclare void @fast_rt_region_check(i64)\n"
        after.write_text(effect, encoding="utf-8")
        _, r = self.run_tv(["--before", str(out / "before.ll"), "--after", str(after)], "unsupported")
        self.assertIn("pure integer", r["reason"])
        with mock.patch.object(tv.z3, "Solver") as solver:
            solver.return_value.check.return_value = z3.unknown
            solver.return_value.reason_unknown.return_value = "timeout"
            solver.return_value.to_smt2.return_value = "(check-sat)\n"
            self.run_tv(self.compile, "timeout")


if __name__ == "__main__":
    unittest.main()
