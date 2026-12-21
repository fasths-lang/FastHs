"""Negative controls for whole-program semantic observations and artifact bindings."""
from argparse import Namespace
from copy import deepcopy
import json
import platform
from pathlib import Path
import shutil
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0,str(ROOT/"qa"))
import whole_program as wp
from rattle_spec import observation

PROGRAM = '''module Main where
main :: IO ()
main = do
  x <- readInt
  if x < 0 then panic "negative" else printInt (3*x+1)
'''


def contract(n, expected):
    return {"argv":[],"inputs":[n],"expected":expected}


class Observations(unittest.TestCase):
    def test_invalid_contracts(self):
        good = contract(0,observation("1\n"))
        wp.require_cases([good])
        for invalid in ([], [good,good], [dict(good,argv=["\0"])], [dict(good,inputs=[True])],
                        [dict(good,inputs=[1<<63])], [dict(good,extra=1)]):
            with self.assertRaises(ValueError):
                wp.require_cases(invalid)
        for update in (dict(status="incomplete"),dict(status="unknown"),dict(exit_code=True),
                       dict(exit_code=2),dict(stdout_hex="a"),dict(stderr_hex="zz")):
            with self.assertRaises(ValueError):
                wp.validate_case(contract(1,dict(good["expected"],**update)))

    def test_mismatches_at_every_layer(self):
        spec = dict(observation(),status="exit",exit_code=-1)
        native = dict(exit_code=255,stdout_hex="",stderr_hex="")
        row = dict(mir=dict(spec,steps=1,effects=[]),llvm=native.copy(),native=native.copy())
        self.assertEqual(wp.compare(spec,row),[])
        for layer in row:
            for change in (dict(stdout_hex="00"),dict(stderr_hex="01"),dict(exit_code=-11),
                           dict(exit_code=0),dict(exit_code=None)):
                bad = deepcopy(row)
                bad[layer].update(change)
                self.assertEqual(wp.compare(spec,bad),[layer])
        for change in (dict(status="unsupported"),dict(status="incomplete"),
                       dict(effects=[1]),dict(status="trap"),dict(steps=0)):
            self.assertEqual(wp.compare(spec,dict(row,mir=dict(row["mir"],**change))),["mir"])


@unittest.skipUnless(sys.platform.startswith("linux") and platform.machine()=="x86_64" and
                     shutil.which("lli") and shutil.which("opt") and
                     "avx2" in Path("/proc/cpuinfo").read_text(encoding="ascii"),
                     "Linux x86-64-v3 and LLVM tools required")
class EndToEnd(unittest.TestCase):
    def test_rebuild_execute_and_reject_replacements(self):
        with tempfile.TemporaryDirectory(prefix="FastHs-whole-") as tmp:
            p = Path(tmp)
            src, cases, folder = p/"Main.hs",p/"expected.json",p/"case"
            src.write_text(PROGRAM,encoding="utf-8")
            wp.save(cases,[contract(5,observation("16\n")),contract(-1,observation(error="negative")),
                           contract((1<<63)-1,observation("9223372036854775806\n"))])
            args = Namespace(out=folder,source=src,contract=cases,guarded=False,fuel=500000,jobs=2,timeout=15)
            verdict = wp.run(args)
            self.assertEqual(verdict["observations"],27)
            pin = verdict["receipt_sha256"]
            with self.assertRaises(FileExistsError):
                wp.run(args)
            with self.assertRaises(ValueError):
                wp.verify(folder,"0"*64)
            for filename in ("Main.hs","contract.json","O1/program","O1/program.ll",
                             "O2/application.mir","O2/independent/program","O0/artifact.json"):
                with self.subTest(filename=filename):
                    f = folder/filename
                    original = f.read_bytes()
                    f.write_bytes(original+b"x")
                    with self.assertRaises(ValueError):
                        wp.verify(folder,pin)
                    f.write_bytes(original)
            self.assertEqual(wp.verify(folder,pin),verdict)
            report = folder/"receipt.json"
            original = json.loads(report.read_bytes())
            for layer in ("mir","llvm","native"):
                bad = deepcopy(original)
                bad["runs"]["O0"]["observations"][1][layer]["stderr_hex"]="00"
                with self.assertRaisesRegex(ValueError,layer):
                    wp.verify(folder,wp.save(report,bad))
            bad = deepcopy(original)
            bad["runs"]["O1"]["observations"].pop()
            with self.assertRaisesRegex(ValueError,"incomplete suite"):
                wp.verify(folder,wp.save(report,bad))
            bad = deepcopy(original)
            del bad["runs"]["O2"]
            with self.assertRaisesRegex(ValueError,"optimization level"):
                wp.verify(folder,wp.save(report,bad))


if __name__ == "__main__":
    unittest.main()
