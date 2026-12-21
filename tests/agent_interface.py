"""The same JSON interface handles frontend failure, proofs and checked selection."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
CLI = ROOT/"tools/fhs_agent.py"
sys.path.insert(0, str(CLI.parent))
import fhs_agent as agent

SOURCE = """module Main where
square :: Int -> Int
square x = x*x
main :: IO ()
main = do
  x <- readInt
  printInt (square x)
"""


class Interface(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="FastHs assistant ")
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.src = self.root/"Main.hs"
        self.src.write_text(SOURCE, encoding="utf-8")
        self.cases = self.root/"cases.json"
        self.cases.write_text(json.dumps([{"stdin": f"{v}\n", "stdout": f"{v*v}\n"}
                                          for v in (-7, 0, 99)]))

    def cli(self, *args, code=0):
        proc = subprocess.run([sys.executable, "-B", CLI, self.src, *args], text=True,
                              capture_output=True, timeout=90)
        self.assertEqual(proc.returncode, code, (args, proc.stdout[:300], proc.stderr[-500:]))
        return json.loads(proc.stdout)

    def test_frontend_and_fix(self):
        self.src.write_text(SOURCE.replace("square x)", "missing x)"))
        err = self.cli(code=1)
        diagnostic = err["diagnostics"][0]
        self.assertEqual(diagnostic["code"], "unknown_name")
        self.assertEqual(diagnostic["line"], 7)
        self.assertTrue(diagnostic["column"] > 0 and diagnostic["suggestion"])
        self.src.write_text(SOURCE)
        self.assertEqual(self.cli()["status"], "verified")

    def test_contract_counterexample(self):
        self.src.write_text(SOURCE.replace("main ::", 'foreign export ccall "square" square :: Int -> Int\nmain ::'))
        contract = self.root/"contract.json"
        law = dict(entry="square", inputs=["x"], requires="x == 3", ensures="result == 8")
        contract.write_text(json.dumps(dict(version=1, contracts=[law])))
        bad = self.cli("--contract", contract, code=1)
        self.assertEqual(bad["status"], "counterexample")
        self.assertEqual(bad["inputs"], {"x": 3})
        law["ensures"] = "result == 9"
        contract.write_text(json.dumps(dict(version=1, contracts=[law])))
        self.assertEqual(self.cli("--contract", contract)["builds"]["-O2"]["contracts"], 1)

    def test_inline_diagnostics(self):
        source = SOURCE.replace("main ::", 'foreign export ccall "square" square :: Int -> Int\nmain ::')
        law = dict(entry="square", inputs=["x"], requires="x == 3", ensures="result == 8")
        self.src.write_text("-- fhs-contract "+json.dumps(law)+"\n"+source)
        bad = self.cli(code=1)
        self.assertEqual(bad["actual"], 9)
        item = bad["diagnostics"][0]
        self.assertEqual((item["code"], item["line"], item["column"]), ("counterexample", 1, 1))
        self.assertTrue(item["suggestion"])
        law["ensures"] = "result == 9"
        self.src.write_text("-- fhs-contract "+json.dumps(law)+"\n"+source)
        good = self.cli("--z3-timeout-ms", "7000")
        self.assertEqual(good["inputs"]["timeout_ms"], 7000)
        self.assertEqual(good["builds"]["-O2"]["annotations"][0]["entry"], "square")
        self.src.write_text("-- fhs-contract []\n"+source)
        self.assertEqual(self.cli(code=1)["diagnostics"][0]["code"], "unsupported")

    def test_checked_selection(self):
        dep = self.root/"header.h"
        dep.write_text("#define OFFSET 1\n")
        flags = ["--cases", self.cases, "--runs", "3", "--dependency", dep]
        result = self.cli(*flags)
        self.assertEqual(result["status"], "measured")
        self.assertEqual(result["selected"], agent.choose(result["samples_ns"], 3))
        previous = self.root/"prior.json"
        previous.write_text(json.dumps(result))
        self.assertEqual(self.cli(*flags, "--recheck", previous)["status"], "rechecked")
        dep.write_text("#define OFFSET 2\n")
        self.assertIn("stale", self.cli(*flags, "--recheck", previous, code=2)["reason"])
        dep.write_text("#define OFFSET 1\n")
        spec = Path(str(self.src)+".contracts.json")
        spec.write_text("{}")
        self.assertIn("stale", self.cli(*flags, "--recheck", previous, code=2)["reason"])
        spec.unlink()
        result["selected"] = next(x for x in agent.LEVELS if x != result["selected"])
        previous.write_text(json.dumps(result))
        self.assertIn("disagrees", self.cli(*flags, "--recheck", previous, code=2)["reason"])
        self.src.write_text(SOURCE+"\n")
        self.assertIn("stale", self.cli(*flags, "--recheck", previous, code=2)["reason"])

    def test_false_oracle_blocks_selection(self):
        self.cases.write_text('[{"stdin":"5","stdout":"26"}]')
        err = self.cli("--cases", self.cases, "--runs", "3", code=2)
        self.assertIn("case 0 failed", err["reason"])
        self.assertNotIn("selected", err)

    def test_selection_controls(self):
        for data in ({"-O2": [1]*3}, dict.fromkeys(agent.LEVELS, [0, 1, 2])):
            with self.assertRaises(ValueError):
                agent.choose(data, 3)
        diag = agent.diagnostics(r"C:\test\Main.hs:4:17: error: type inference failed: Int vs Bool")
        self.assertEqual(diag[0]["code"], "type_mismatch")
        self.assertEqual(diag[0]["file"], r"C:\test\Main.hs")


if __name__ == "__main__":
    unittest.main()
