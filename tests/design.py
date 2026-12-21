"""Black-box regressions against the installed FastHs compiler and design driver."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
FHS = ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs")
EXAMPLE = ROOT / "examples" / "design"


class DesignTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="fhs design ")
        self.addCleanup(temp.cleanup)
        self.work = Path(temp.name) / "demo"
        shutil.copytree(EXAMPLE, self.work)

    def write(self, name, text):
        (self.work / name).write_bytes(text.encode("utf-8"))

    def read(self, name):
        return (self.work / name).read_text(encoding="utf-8")

    def change(self, name, old, new):
        body = self.read(name)
        self.assertEqual(body.count(old), 1)
        self.write(name, body.replace(old, new))

    def cli(self, *args, rc=0, error=None):
        result = subprocess.run([FHS, "design", *args], cwd=self.work, timeout=90,
                                capture_output=True, encoding="utf-8", errors="replace",
                                env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        self.assertEqual(result.returncode, rc, (args, result.stdout[:1000], result.stderr))
        if error:
            self.assertIn(error, result.stderr)
        if result.stdout and result.stdout[0] in "[{":
            return json.loads(result.stdout)
        return result.stdout

    def flow(self, *args, **kwargs):
        return self.cli("graph", "Delivery.hs", "--entry", "final", *args, **kwargs)

    def test_signatures_only_and_curried_ports(self):
        self.write("Api.hs", """module Api where
f :: Int -> Int
g :: Int -> Bool
callback :: (Int -> Int) -> Bool
""")
        graph = self.cli("graph", "Api.hs", "--port=Api.g#1")
        self.assertEqual(graph["edges"], [])
        self.assertEqual(graph["candidates"], ["Api.f"])
        self.assertEqual(len(graph["missing"]), 3)
        self.assertEqual(graph["functions"][0]["inputs"], ["Int -> Int"])
        self.cli("check", "Api.hs", "--ready", rc=1, error="missing implementations")

    def test_named_graph_and_tasks(self):
        g = self.flow("--plan", "plan.json", "--port=Render.toneMap#1")
        self.assertEqual(g["candidates"], ["Render.denoise", "Render.trace"])
        self.assertEqual(len(g["missing"]), 7)
        self.assertEqual(len(g["edges"]), 7)
        self.assertEqual(g["unknown"], [])
        source_line = self.read("Delivery.hs").splitlines().index("  in toneMap clean") + 1
        self.assertEqual([e["location"]["line"] for e in g["edges"] if e["target"].endswith("/return")],
                         [source_line])
        self.write("plan graph.json", json.dumps(g))
        task = self.cli("task", "plan graph.json", "Render.denoise")
        self.assertEqual(task["owner"], "Imaging")
        self.assertEqual(task["implementation"], "Render.hs")
        self.assertEqual([x["port"] for x in task["calls"][0]["inputs"]], [1, 2])
        self.assertEqual(task["calls"][0]["consumers"][0]["target"], "Delivery.final/return")

    def test_wiring_diff_and_gate(self):
        self.flow("-o", "approved.json")
        before = self.read("approved.json")
        self.change("Delivery.hs", "let raw", "\n  let raw")
        self.assertEqual(self.flow("--against", "approved.json", "--gate")["review"]["changes"], [])
        self.change("Delivery.hs", "toneMap clean", "toneMap raw")
        changed = self.flow("--against", "approved.json", "--gate", rc=2)
        self.assertEqual(changed["review"]["changes"], [
            {"item": "input Delivery.final/return#1", "before": "Delivery.final/let:clean",
             "after": "Delivery.final/let:raw"}])
        self.write("candidate.json", json.dumps(changed))
        self.assertEqual(self.cli("diff", "approved.json", "candidate.json", "--gate", rc=2),
                         changed["review"])
        self.flow("--against", "approved.json", "-o", "approved.json", rc=1)
        self.change("Delivery.hs", "toneMap raw", "toneMap aux")
        self.flow("-o", "approved.json", rc=1, error="type inference failed")
        self.assertEqual(self.read("approved.json"), before)

    def test_nested_same_type_calls_and_parameter_swap(self):
        self.write("R.hs", """module R where
carry :: Int -> Int
mix :: Int -> Int -> Bool
result :: Int -> Int -> Bool
result x y = mix (carry x) (carry y)
""")
        g = self.cli("graph", "R.hs", "--entry=result")
        self.assertEqual(len({n["id"] for n in g["nodes"] if n.get("function") == "R.carry"}), 2)
        self.write("base.json", json.dumps(g))
        self.change("R.hs", "(carry x) (carry y)", "(carry y) (carry x)")
        d = self.cli("check", "R.hs", "--entry=result", "--against", "base.json", "--gate", rc=2)
        self.assertEqual(len(d["review"]["changes"]), 2)

    def test_unknown_provenance_is_not_accepted(self):
        for rhs in ("if x then y else z", "choice x y z"):
            self.write("X.hs", "module X where\nchoice :: Bool -> Int -> Int -> Int\n"
                       "choice x y z = "+rhs+"\n")
            g = self.cli("graph", "X.hs", "--gate", rc=2)
            self.assertTrue(g["unknown"])
        self.write("X.hs", "module X where\nf :: (Int -> Int) -> Int -> Int\nf g x = g x\n")
        self.assertEqual(self.cli("check", "X.hs", "--gate", rc=2)["unknown"][0]["reason"],
                         "dynamic function")

    def test_no_false_edges_from_sealed_implementation(self):
        self.flow("-o", "base.json")
        self.change("Render.hs", "toneMap (Linear", "extra :: Int -> Int\nextra x = x\n\ntoneMap (Linear")
        g = self.flow("--with-implementations", "--against", "base.json", "--gate")
        self.assertFalse(g["review"]["reviewRequired"])
        self.assertFalse(g["missing"])
        self.assertNotIn("Render.extra", [f["id"] for f in g["functions"]])

    def test_interface_rejections(self):
        for source in ["f :: a -> a", "data A = A Int", "f :: Int\nf = 1",
                       "f :: (Int -> Int) -> Bool"]:
            self.write("A.fhi", "module A where\n"+source+"\n")
            self.cli("check", "A.fhi", rc=1)
        self.write("A.fhi", "module A where\nimport B\nf :: Int\n")
        self.write("B.fhi", "module B where\nimport A\ng :: Int\n")
        self.cli("check", "A.fhi", rc=1, error="cycle")

    def test_pairing_opacity_and_missing_body(self):
        self.write("A.fhi", "module A where\ndata Token\nmake :: Int -> Token\n")
        self.cli("conform", "A.fhi", rc=1, error="missing implementation")
        self.write("A.hs", "module A where\ndata Token = Token Int\nmake x = Token x\n")
        self.assertTrue(self.cli("conform", "A.fhi", "A.hs")["conforms"])
        self.write("Client.hs", "module Client where\nimport A\nbad = Token 2\n")
        self.cli("check", "Client.hs", rc=1)
        self.change("A.hs", "module A where", "module A (Token(..), make) where")
        self.cli("conform", "A.fhi", rc=1, error="constructors mismatch")
        self.write("A.hs", "module A where\ndata Token = Token Int\nmake :: Int -> Token\n")
        self.cli("conform", "A.fhi", rc=1, error="missing implementation")
        self.write("A.hs", "module A where\ndata Token = Token Int\nmake :: Int -> Int\nmake x = x\n")
        self.cli("conform", "A.fhi", rc=1, error="signature mismatch")
        self.write("A.hs", "module A where\ndata Token\nmake x = make x\n")
        self.cli("conform", "A.fhi", rc=1, error="concrete hidden representation")

    def test_effect_budget(self):
        self.write("A.fhi", "module A where\nlogIt :: Int -> Effect [Console] ()\n")
        self.cli("graph", "A.fhi", "-o", "approved.json")
        self.write("A.hs", "module A where\nlogIt x = printInt x\n")
        self.cli("conform", "A.fhi")
        self.write("A.hs", "module A where\nlogIt x = putStrLn (show x)\n")
        self.change("A.fhi", "[Console]", "[FileSystem]")
        self.cli("conform", "A.fhi", rc=1, error="effect mismatch")
        d = self.cli("check", "A.fhi", "--against=approved.json", "--gate", rc=2)
        effects = next(c for c in d["review"]["changes"] if c["item"].startswith("effects "))
        self.assertEqual(effects["added"], ["FileSystem"])

    def test_compose_and_rewire_are_checked(self):
        self.cli("compose", "Render.fhi", "--draft=wiring.json", "-o", "Generated.hs")
        self.assertIn("image = Render.toneMap clean", self.read("Generated.hs"))
        self.cli("compose", "Render.fhi", "--draft=wiring.json", "-o", "Generated.hs", rc=1)
        self.change("wiring.json", '["clean"]', '["aux"]')
        self.cli("compose", "Render.fhi", "--draft=wiring.json", rc=1, error="incompatible input")
        before = self.read("Delivery.hs")
        args = ("rewire", "Delivery.hs", "--entry=final", "--to=Delivery.final/return#1")
        self.cli(*args, "--from=Delivery.final/let:aux", rc=1)
        patch = self.cli(*args, "--from=Delivery.final/let:raw", "--html=compare.html")
        self.assertIn("+  in toneMap raw", patch["patch"])
        self.assertIn("fasths.design/1", self.read("compare.html"))
        self.assertEqual(before, self.read("Delivery.hs"))

    def test_sealed_build_and_execution(self):
        self.cli("build", "Main.hs", "-o", "sample")
        exe = self.work / ("sample.exe" if os.name == "nt" else "sample")
        self.assertEqual(subprocess.check_output([exe], input=b"1 25 1\n", timeout=10), b"1\n")
        saved = exe.read_bytes()
        self.write("Main.hs.resources.json", "{}")
        self.cli("build", "Main.hs", "-o", "sample", rc=1, error="ordinary compilation")
        self.assertEqual(exe.read_bytes(), saved)

    def test_acceptance_freshness_and_noop_negative(self):
        args = ("test", "Main.hs", "--cases=pixels.json", "--target=Delivery.final")
        gate = ("--ready", "--plan=plan.json")
        self.flow(*gate, rc=2)
        run = self.cli(*args)
        self.assertEqual(len(run["cases"]), 4)
        self.write("evidence.json", json.dumps(run))
        self.assertEqual(self.flow(*gate, "--evidence=evidence.json")["outstanding"], [])
        self.change("Render.hs", "(if flat then a else b)", "b")
        stale = self.flow(*gate, "--evidence=evidence.json", rc=2)
        self.assertEqual(stale["outstanding"][0]["status"], "stale")
        result = self.cli(*args, rc=2)
        self.assertEqual([x["passed"] for x in result["cases"]], [False, True, True, False])

    def test_proof_is_for_exact_export_and_spec(self):
        args = ("prove", "Exposure.hs", "--target=Exposure.doubleSample", "--contract=double.json")
        proof = self.cli(*args)
        self.assertEqual(proof["status"], "proven")
        self.write("proof.json", json.dumps(proof))
        graph = self.cli("graph", "Exposure.hs", "--entry=doubleSample", "--ready", "--evidence=proof.json")
        self.assertFalse(graph["outstanding"])
        self.assertEqual(len([e for e in graph["edges"] if e["source"].endswith("/input:1")]), 2)
        self.change("double.json", "x * 2", "x * 3")
        state = self.cli("graph", "Exposure.hs", "--evidence=proof.json")["outstanding"]
        self.assertEqual(state[0]["status"], "stale")
        self.cli(*args, rc=1)
        self.change("double.json", "double_sample", "other")
        self.cli(*args, rc=1, error="target this exported function")

    def test_html_encoding_and_invalid_baselines(self):
        self.write("X.hs", 'module X where\nvalue :: Str\nvalue = "</script><b>bad</b>"\n')
        g = self.cli("graph", "X.hs", "--html", "review.html")
        self.assertNotIn("</script><b>", self.read("review.html"))
        self.write("base.json", json.dumps(g))
        g["edges"] *= 2
        self.write("invalid.json", json.dumps(g))
        self.cli("diff", "base.json", "invalid.json", rc=1, error="duplicate edge")

    def test_namespaces_aliases_and_real_string_literals(self):
        ns = self.work / "Image"
        ns.mkdir()
        self.write("Image/Paint.fhi", "module Image.Paint where\ncolor :: Str -> Int\n")
        self.write("Ui.hs", r'''module Ui where
import qualified Image.Paint as P
label :: Int
label = P.color "line\n\"two\""
''')
        graph = self.cli("graph", "Ui.hs", "--entry", "label")
        self.assertEqual(graph["missing"], ["Image.Paint.color"])
        self.assertIn('line\n"two"', [n.get("value") for n in graph["nodes"]])
        self.write("Image/Paint.hs", "module Image.Paint where\ncolor s = 17\n")
        self.cli("check", "Ui.hs", "--entry=label", "--ready")

    def test_changed_source_branch_is_not_an_approval(self):
        self.write("X.hs", "module X where\nf :: Bool -> Bool\nf x = x\n")
        self.cli("graph", "X.hs", "--entry=f", "-o", "before.json")
        self.write("X.hs", "module X where\nf :: Bool -> Bool\nf x = if x then x else x\n")
        verdict = self.cli("check", "X.hs", "--entry=f", "--against=before.json", "--gate", rc=2)
        self.assertTrue(verdict["review"]["unknown"])
        self.write("X.hs", "module X where\nf :: Bool -> Bool\n")
        removed = self.cli("check", "X.hs", "--entry=f", "--against=before.json", "--gate", rc=2)
        self.assertEqual(removed["review"]["lost"], ["X.f"])


if __name__ == "__main__":
    unittest.main(verbosity=2)
