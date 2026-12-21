"""Regression checks for the measurement harness and FastHs benchmark programs."""
import csv
import json
import os
import random
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import compare
from baseline import canonical_ir
from paired_report import export
from prepare import PROGRAMS
from run import CASES, EXE, ROOT, input_link, sha, validate
from report import render
from summarize import RESULTS, summarize


class Measurements(unittest.TestCase):
    def test_bad_outputs(self):
        for case, msg in [
            ("bench.b", "Output checksum: 11962"), ("mandel.b", "Output checksum: 0"),
            ("json", "0 5.005419352714923e30 0.4997693568578731"), ("json", "1e999 1e999 1e999"),
            ("matmul", "-286.99"), ("primes", "[323381]"),
            ("base64", "encode aaaa... to YWFh...: 1431666688, 1\ndecode YWFh... to aaaa...: 1073741823, 2")
        ]:
            with self.subTest(case=case), self.assertRaises(RuntimeError):
                validate(case, msg)

    def test_generated_file_safety(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "1.json"
            source = Path(tmp) / "input.json"
            source.write_bytes(b"{}")
            with self.assertRaises(RuntimeError), input_link(source, path):
                self.fail("accepted wrong input")
            with patch("run.INPUT", "44136fa355b3678a1146ad16f7e8649e94fb4fc21fe77e8310c060f61caaff8a"):
                with input_link(source, path):
                    self.assertTrue(path.samefile(source))
                self.assertFalse(path.is_symlink())
                path.write_text("unrelated")
                with self.assertRaises(FileExistsError), input_link(source, path):
                    self.fail("clobbered existing file")
                self.assertEqual(path.read_text(), "unrelated")

    def test_archive(self):
        lines = (RESULTS / "samples.jsonl").read_text().splitlines()
        meta, rows = summarize(lines)
        self.assertEqual((len(rows), meta["rounds"], len(lines)), (30, 5, 181))
        self.assertEqual([r["name"] for r in rows if r["status"] != "ok"], ["base64-c"])
        with self.assertRaisesRegex(RuntimeError, "duplicate"):
            summarize(lines + lines[1:2])
        with self.assertRaisesRegex(RuntimeError, "incomplete"):
            summarize(lines[:-1])
        for i in range(1, len(lines)):
            item = json.loads(lines[i])
            if item["case"] == "bench.b" and item["name"] == "bf-hs":
                item["ns"] = item["wall_ns"] = [1000, 4, 2, 3, 1, 5][item["turn"]] * 1000000000
                lines[i] = json.dumps(item)
        _, rows = summarize(lines)
        row = next(r for r in rows if r["name"] == "bf-hs" and r["case"] == "bench.b")
        self.assertEqual((row["median_s"], row["mad_s"]), (3, 1))

    def test_gcc_and_report(self):
        main = (RESULTS / "samples.jsonl").read_text().splitlines()
        gcc = (RESULTS / "gcc.jsonl").read_text().splitlines()
        _, rows = summarize(main, gcc)
        self.assertEqual((len(gcc), len(rows)), (37, 36))
        self.assertEqual(sum(row["status"] == "ok" for row in rows), 35)
        with (RESULTS / "summary.csv").open() as csv_file:
            self.assertEqual(list(csv.DictReader(csv_file)),
                             [{k: str(v) for k, v in row.items()} for row in rows])
        meta = json.loads(gcc[0])
        meta["cpu"] = 9
        with self.assertRaisesRegex(RuntimeError, "inconsistent cpu"):
            summarize(main, [json.dumps(meta)] + gcc[1:])
        html = "".join(render())
        self.assertEqual(html.count("<article>"), 3 * len(CASES))
        self.assertEqual(html.count('class="row f"'), 3 * len(CASES))
        self.assertNotIn("Clang nolib", html)
        self.assertIn("GCC nolib", html)

    def test_relocated_message_hash(self):
        def message(prefix):
            text = prefix + "/lib/Data/Aeson.hs:12:3: pattern match failure"
            return f'@.msg1 = private unnamed_addr constant [{len(text)+1} x i8] c"{text}\\00"'
        with tempfile.TemporaryDirectory() as tmp:
            ir = Path(tmp) / "test.ll"
            ir.write_text(message("/place/one"))
            first = canonical_ir(ir)
            ir.write_text(message("/place/much/longer"))
            self.assertEqual(first, canonical_ir(ir))
            ir.write_text(message("/place/one").replace("12:3", "14:3"))
            self.assertNotEqual(first, canonical_ir(ir))

    def test_diagnostics(self):
        diag = json.loads((RESULTS / "diagnostics.json").read_text())
        validate("json", json.dumps(diag["full_json_means"]))
        validate("primes", json.dumps(diag["primes"]))
        self.assertIn("recursion limit exceeded", diag["whole_document_stderr"])
        a, b = (diag["json_exponents"][k] for k in ["original", "zero_exponent"])
        self.assertEqual((a["size"], a["rows"]), (b["size"], b["rows"]))
        self.assertNotEqual(a["sha256"], b["sha256"])
        self.assertEqual(a["expected"][2], b["expected"][2])
        probe = diag["stack_probes"]
        for key in ["dom-4096", "dom-12793"]:
            self.assertEqual(probe[key]["status"], "proven")
            self.assertIn("recursion limit exceeded", probe[key]["stderr"])
        self.assertEqual(probe["dom-25599"]["status"], "resource_limit")
        self.assertIn("blsr", probe["json-native"]["reason"])
        self.assertTrue(any("encode" in line for line in diag["base64_encode_assembly"]["gcc"]))
        self.assertFalse(any("call" in line for line in diag["base64_encode_assembly"]["clang"]))


class Programs(unittest.TestCase):
    def run_program(self, name, arg, success=True):
        env = dict(os.environ)
        env.pop("KOSTYA_TIMING", None)
        result = subprocess.run([EXE / (name + "-hs"), arg], text=True, capture_output=True,
                                env=env, timeout=15)
        if success:
            self.assertEqual((result.returncode, result.stderr), (0, ""))
        else:
            self.assertEqual(result.returncode, 1, result)
        return result.stdout.strip() if success else result.stderr

    def fixture(self, name, data, success=True):
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "input"
            path.write_text(data)
            return self.run_program(name, path, success)

    def test_proof_binding(self):
        for program in PROGRAMS:
            path = EXE / (program + "-hs")
            proof = json.loads(path.with_suffix(".json").read_text())
            self.assertEqual(proof["status"], "proven")
            self.assertEqual(proof["native_stack"]["status"], "proven")
            self.assertEqual(proof["native_stack"]["candidate_sha256"], sha(path))
            self.assertEqual(proof["binary_sha256"], sha(path))
            self.assertEqual(proof["source_sha256"], sha(ROOT / proof["source"]))

    def test_primes_and_base64(self):
        for program in ["primes", "base64", "primes-dense", "base64-bytes"]:
            validate(program.split("-")[0], self.run_program(program, "unused"))

    def test_brain(self):
        self.assertEqual(self.fixture("bf", "++[>+++<-]>."), "Output checksum: 1542")
        self.assertIn("unclosed", self.fixture("bf", "[", False))
        self.assertIn("unmatched", self.fixture("bf", "]", False))

    def test_interpreter_runs(self):
        examples = ["", "+.", "-[-].", "++[+++>+++<----]>.", ">+++.[-].", "+++[>+++[>++<-]<-]>>."]
        rng = random.Random(419)
        for _ in range(30):
            parts = [rng.choice(["+"*rng.randint(1, 15), ">++.<", "-.", "[-]", "[->++<]", ">[-]<", "."])
                     for _ in range(50)]
            examples.append("".join(parts))
        for text in examples:
            self.assertEqual(self.fixture("bf-runs", text), self.fixture("bf", text))
        for text in ["[", "]", "[-]]", "[[-]"]:
            self.assertTrue(self.fixture("bf-runs", text, False))
        for text in ["<+", "<[-]", "<."]:
            self.assertTrue(self.fixture("bf-runs", text, False))

    def test_blocked_matrix(self):
        for n in [2, 3, 4, 5, 6, 7, 10, 14, 28, 64, 101, 218]:
            self.assertEqual(self.run_program("matmul-blocked", str(n)), self.run_program("matmul", str(n)))
        self.assertIn("size", self.run_program("matmul-blocked", "2001", False))

    def test_json_fold(self):
        rng = random.Random(881)
        points = []
        for i in range(400):
            pairs = [("x", rng.uniform(-1, 1) * 10**rng.randint(-280, 280)),
                     ("y", rng.random()), ("z", -i), ("name", '𝄞 中 }"\\{\n\t'),
                     ("misc", [None, [], {}, True, False, {"fake": [{"x": 23}]}])]
            rng.shuffle(pairs)
            points.append(dict(pairs))
        for ascii_only in (False, True):
            text = json.dumps({"before": {"coordinates": []}, "coordinates": points, "after": "tail"},
                              ensure_ascii=ascii_only, indent=None if ascii_only else 2)
            result = self.fixture("json-fold", text)
            self.assertEqual(self.fixture("json-dom", text), result)
            self.assertEqual(self.fixture("json", text), result)
            for name, actual in zip("xyz", map(float, result.split()), strict=True):
                total = 0.0
                for point in points:
                    total += point[name]
                self.assertEqual(actual, total / len(points))
        valid = r'{"coordina\u0074es":[{"x":null,"\u0078":5,"y":3,"z":2}]}'
        self.assertEqual(self.fixture("json-fold", valid), "5.0 3.0 2.0")
        for bad in ['{"coordinates":[]}', '{"coordinates":[{"x":1}]}',
                    '{"coordinates":[{"x":1,"y":2,"z":3,"x":false}]}',
                    '{"coordinates":[{"x":1,"y":2,"z":3,"opt":[true,]}]}',
                    '{"coordinates":[{"x":1,"y":2,"z":3}],"unused":1e+}',
                    '{"coordinates":[{"x":1,"y":2,"z":3}]} garbage']:
            self.assertTrue(self.fixture("json-fold", bad, False))

    def test_simd_measurements(self):
        lines = (RESULTS / "simd.jsonl").read_text().splitlines()
        meta, rows = summarize(lines, simd=True)
        self.assertEqual((meta["rounds"], len(lines), len(rows)), (5, 217, 36))
        with (RESULTS / "simd.csv").open() as stream:
            self.assertEqual(list(csv.DictReader(stream)), [{k: str(v) for k,v in row.items()} for row in rows])
        self.assertEqual([r["name"] for r in rows if r["status"] != "ok"], ["base64-c"])
        for source in ("samples.jsonl","gcc.jsonl"):
            original = json.loads((RESULTS / source).read_text().splitlines()[0])
            for name,digest in original["binary_sha256"].items():
                if not name.endswith("-hs"):
                    self.assertEqual(meta["binary_sha256"][name], digest)
        with self.assertRaisesRegex(RuntimeError, "incomplete"):
            summarize(lines[:-1], simd=True)

    def test_native_matrix(self):
        for n in (2, 3, 12, 13, 14, 73, 120, 300, 306, 504):
            x = float(self.run_program("matmul-native", str(n)))
            y = float(self.run_program("matmul-blocked", str(n)))
            self.assertAlmostEqual(x,y,delta=1e-10)
        self.assertIn("size", self.run_program("matmul-native", "2001", False))

    def test_json_columns(self):
        rng = random.Random(991)
        rows = [dict(x=rng.uniform(-1,1), y=rng.random()*10**rng.randint(-250,250),
                     z=rng.randrange(-100,100), name="test"*rng.randrange(30), obj=[1,{},True])
                for _ in range(1024)]
        def same(dataset):
            text = json.dumps(dataset, ensure_ascii=False)
            self.assertEqual(self.fixture("json-columns", text), self.fixture("json-fold", text))
        same(dict(coordinates=rows))
        rows[-1]["name"] = '嵌套{}"\\'
        rows[-4]["obj"] = ["new",None]
        same(dict(coordinates=rows, tail=[]))
        same(dict(lead=[1,2,3], coordinates=rows))
        def row(x):
            return '{"x":'+x+',"y":1,"z":2,"s":"a","q":[true]}'
        prefix = '{"coordinates":['+row('1')+','
        for x in ["01","-.1","3.","+1","1e","1e-","0x1","1.3e+9a","null","true"]:
            self.assertTrue(self.fixture("json-columns",prefix+row(x)+"]}",False))
        for x in ["-0","0.0000000000000000000001","9e-324","1.234567890123456789012345","-4.2E+37"]:
            text = prefix+row(x)+"]}"
            self.assertEqual(self.fixture("json-columns",text),self.fixture("json-fold",text))
        for mutation in ['"s":"\\q"', '"s":"a\n"', '"s":"unterminated']:
            self.assertTrue(self.fixture("json-columns",prefix+row("2").replace('"s":"a"',mutation)+"]}",False))
        self.assertTrue(self.fixture("json-columns",prefix+row("1").replace("[true]", "[true,]")+"]}",False))
        self.assertTrue(self.fixture("json-columns",prefix+row("1")+'],"coordinates":[]}',False))
        duplicate = prefix+'{"x":0,"x":5,"y":1,"z":2}]}'
        self.assertEqual(self.fixture("json-columns",duplicate),"3.0 1.0 2.0")

    def test_paired_measurements(self):
        data = json.loads((RESULTS / "paired.json").read_text())
        self.assertEqual(len(data["samples"]), 90)
        self.assertEqual(compare.summarize(data), data["results"])
        manifest = json.loads((RESULTS / "samples.jsonl").read_text().splitlines()[0])
        for name, proof in data["metadata"]["binaries"].items():
            if name.startswith("primary-bin/"):
                self.assertEqual(proof["sha256"], manifest["binary_sha256"][Path(name).name])
        with tempfile.TemporaryDirectory() as tmp:
            filename = Path(tmp) / "table"
            export(data, filename)
            self.assertEqual(len(filename.with_suffix(".csv").read_text().splitlines()), 16)
            self.assertEqual(filename.with_suffix(".html").read_text().count("<details>"), 6)
        broken = data["samples"].pop()
        with self.assertRaisesRegex(RuntimeError, "missing"):
            compare.summarize(data)
        data["samples"].extend([broken, broken])
        with self.assertRaisesRegex(RuntimeError, "duplicate"):
            compare.summarize(data)

    def test_matrix(self):
        self.assertEqual(float(self.run_program("matmul", "3")), -0.125)
        self.assertIn("size", self.run_program("matmul", "2001", False))

    def test_json(self):
        first = dict(y=2.0, name='} "quoted" {', z=-0.25, opts={"1": [1, True]}, x=1e-30)
        second = dict(z=0.75, y=8.0, x=3e-30)
        data = json.dumps(dict(extra={"coordinates": []}, coordinates=[first, second], info="tail"))
        for name in ("json", "json-dom"):
            values = list(map(float, self.fixture(name, data).split()))
            self.assertAlmostEqual(values[0] / 1e-30, 2)
            self.assertEqual(values[1:], [5.0, 0.25])
        self.assertIn("missing coordinate", self.fixture("json", '{"coordinates":[{"x":1}]}', False))
        self.assertIn("invalid record", self.fixture("json", '{"coordinates":[{"x":true,}]}', False))


if __name__ == "__main__":
    unittest.main()
