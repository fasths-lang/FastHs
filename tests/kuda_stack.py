"""Linux KUDA stack certificates. Run as part of make test-kuda[-gpu]."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]
import kuda
import native
import native_image as images
from effects import Inconclusive


class KudaStack(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(dir=ROOT / "build")
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)
        self.app = self.work / "probe"

    def build(self, *flags, root=ROOT, status="proven", limit=4096):
        args = [] if limit is None else [f"--recursion-limit={limit}"]
        proc = subprocess.run([root / "bin/fhs", "--json", *args, *flags,
                               ROOT / "tests/kuda.hs", "-o", self.app],
                              cwd=self.work, capture_output=True, timeout=180,
                              env=dict(os.environ, FASTHS_DIR=str(root)))
        if status == "unsafe_source":
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(b"--safe forbids raw pointer modules", proc.stderr)
            return
        self.assertTrue(proc.stdout, proc.stderr[:400])
        data = json.loads(proc.stdout)
        self.assertEqual(data["status"], status, data.get("reason"))
        self.assertEqual(proc.returncode == 0, status == "proven")
        self.assertEqual(data["binary_written"], status == "proven")
        if status == "proven":
            actual = hashlib.sha256(self.app.read_bytes()).hexdigest()
            self.assertEqual(data["binary_sha256"], actual)
            self.assertEqual(data["native_stack"]["candidate_sha256"], actual)
            self.assertEqual({(q["entry"], q["property"], q["result"]) for q in data["queries"]
                              if q["property"].startswith("native stack ")},
                             {(entry, "native stack " + metric, "unsat")
                              for entry in ("fast_main", "worker_main") for metric in ("bytes", "call_depth")})
        return data

    def test_masked_tile_indices(self):
        # Run the actual CUDA scalar fragment with signed overflow traps.
        # A valid skinny tensor can have inactive lanes with i*n >= 2^31.
        source = (ROOT/"rt/kuda/kernels.cu").read_text()
        start = source.index("\n", source.index("int j = blockIdx.x * 16 + ty;"))
        fragment = source[start:source.index("float w = ok ?", start)]
        src = self.work/"index.c"
        src.write_text("""
        static int probe(int flags, int j, int col, int k, int n, int t, int tx, int ty) {
        """ + fragment + """
            return ok ? ix : -1;
        }
        int main(void) {
            int big = 1 << 30;
            if (probe(0, 2, 0, 1, big, 0, 0, 2) != -1) return 1;
            if (probe(2, 2, 0, big, 1, 0, 0, 2) != -1) return 2;
            if (probe(0, 0, big-1, 1, big, 0, 15, 0) != big-1) return 3;
            if (probe(2, 0, 15, big, 1, big-16, 15, 0) != big-1) return 4;
            return 0;
        }
        """)
        subprocess.run([os.getenv("CLANG", "clang"), "-O0", "-ftrapv", src, "-o", self.app],
                       cwd=self.work, check=True, timeout=20)
        subprocess.run([self.app], cwd=self.work, check=True, timeout=5)

    def test_bound_entries_and_publication(self):
        for level in ("-O0", "-O2"):
            with self.subTest(level=level):
                profile = self.build(level)["native_stack"]
                ku = profile["kuda"]
                self.assertEqual(ku["sources_sha256"], kuda.DIGEST)
                self.assertEqual(ku["archive_sha256"], kuda.digest(kuda.ARCHIVE.read_bytes()))
                self.assertEqual(ku["matrix_workers"], ["rows"])
                self.assertEqual(set(profile["entries"]), {"fast_main", "worker_main"})
                main, worker = (profile["entries"][n] for n in ("fast_main", "worker_main"))
                self.assertIn("rows", worker["frames"])
                self.assertIn("rows", main["frames"])
                self.assertIn("fast_rt_parallel", main["frames"])
                self.assertIn("libcuda.so.1:cuLaunchKernel", main["external_calls"])
                self.assertLessEqual({"launch", "sim_launch"}, set(main["calls"]["kuLaunchKernel"]))
                launches = {n for n in main["calls"]["sim_launch"] if n.startswith("invoke_")}
                self.assertEqual(launches, set(ku["callbacks"]["sim_launch"]))
                self.assertEqual(len(launches), 23)
                self.assertLessEqual({"invoke_mm", "invoke_mm_bias_relu", "invoke_mm_micro"}, launches)
                self.assertTrue(any("fast_rt_parallel" in main["calls"].get(name, [])
                                    for name in ("invoke_mm", "invoke_mm_bias_relu", "matrix_product", "cpu_mm")))
                self.assertNotIn("fast_rt_parallel", main["calls"].get("invoke_mm_micro", []))
                for entry in (main, worker):
                    self.assertEqual(entry["status"], "proven")
                    self.assertEqual(entry["frames"].keys(), entry["calls"].keys())
                self.assertGreater(main["bytes"], worker["bytes"])
        cap = main["bytes"]
        self.build("-O2", f"--max-stack={cap}", f"--max-call-depth={main['call_depth']}")
        saved = self.app.read_bytes()
        for opt, value in (("stack", cap), ("call-depth", main["call_depth"])):
            bad = self.build("-O2", f"--max-{opt}={value - 1}", status="resource_limit")
            self.assertEqual((bad["bound"], bad["budget"]), (value, value - 1))
            self.assertEqual(saved, self.app.read_bytes())

    def test_rebuilt_archive_and_runtime_identity(self):
        # Tamper only with an isolated distribution. The real archive stays live.
        root = self.work / "distribution"
        (root / "bin").mkdir(parents=True)
        shutil.copy2(ROOT / "bin/fhs", root / "bin/fhs")
        for name in ("tools/verify", "rt"):
            shutil.copytree(ROOT / name, root / name)
        for name in ("lib", "build/verify-python"):
            (root / name).parent.mkdir(exist_ok=True)
            (root / name).symlink_to(ROOT / name)
        archive = root / "build/libkuda.a"
        original = kuda.ARCHIVE.read_bytes()
        archive.write_bytes(original[:-1] + bytes([original[-1] ^ 1]))
        self.assertIn("unverified KUDA archive", self.build("-O2", root=root, status="unsupported")["reason"])
        archive.unlink()
        archive.symlink_to(kuda.ARCHIVE)
        self.assertIn("unverified KUDA archive", self.build("-O2", root=root, status="unsupported")["reason"])
        archive.unlink()
        archive.write_bytes(original)
        with (root / "rt/kuda/sim.c").open("a") as f:
            f.write("\n// changed\n")
        self.assertIn("unreviewed KUDA runtime", self.build("-O2", root=root, status="unsupported")["reason"])
        self.assertFalse(self.app.exists())

    def test_no_fallback(self):
        archive = self.work / "libkuda.a"
        shutil.copyfile(kuda.ARCHIVE, archive)
        helper = self.work / "helper.c"
        helper.write_text("void helper(void) {}\n")
        self.build("-O2", "--resources", status="unsafe_source")
        for flags in ([archive], [helper]):
            self.build("-O2", *flags, status="unsupported")
        failure = self.build("-O2", status="unsupported", limit=None)
        self.assertIn("recursive native call", failure["reason"])
        self.assertFalse(self.app.exists())
        base = "declare void @fast_kuda_begin()\n"
        kuda.check_ir(base, {"fast_main"})
        for name in ("kuModuleLoadData(ptr, ptr)", "kh_name(i64)", "unrelated()"):
            with self.assertRaises(ValueError):
                kuda.check_ir(base + "declare void @" + name, {"fast_main"})
        with self.assertRaises(ValueError):
            kuda.check_ir(base, {"fast_main", "export"})

    def test_fail_closed_dispatch(self):
        profile = dict(callbacks={"site": ["a", "b"]}, driver_functions={})
        code = dict(site=[(0, "call rax"), (1, "ret")], a=[(2, "ret")], b=[(3, "ret")])
        sizes = dict(site=0, a=16, b=80)
        graph = native.trace(code, sizes, "site", kuda=profile)
        self.assertEqual(graph["calls"]["site"], ["a", "b"])
        bound = native.summarize(graph, "site")
        self.assertEqual(bound["bytes"], sum(graph["frames"][n]["charged_bytes"] for n in ("site", "b")))
        for kwargs in ({}, {"kind": images.WINDOWS, "kuda": profile},
                       {"allowed": set(code), "kuda": profile},
                       {"kuda": dict(callbacks={"site": []}, driver_functions={})}):
            with self.assertRaises(Inconclusive):
                native.trace(code, sizes, "site", **kwargs)
        for bad in (dict(site=0, a=16), dict(sizes, b=None)):
            with self.assertRaises(Inconclusive):
                native.trace(code, bad, "site", kuda=profile)
        for ins in ("jmp rax", "call 500", "call invalid", "lea rsp,[rsp+0x8]"):
            with self.assertRaises(Inconclusive):
                native.trace(dict(code, site=[(0, ins), (1, "ret")]), sizes, "site", kuda=profile)

    def test_sp_and_simd(self):
        for ins in ("cvtdq2ps", "cvttps2dq"):
            self.assertEqual(native.delta(ins, "xmm0,xmm1"), 0)
            with self.assertRaises(Inconclusive):
                native.delta(ins, "esp,xmm1")
        for sign, change in (("+", -8), ("-", 8)):
            self.assertEqual(native.delta("lea", f"rsp,[rsp{sign}0x8]"), change)
        for bad in ("rsp,[rax+0x8]", "rsp,[rsp+rbx]", "rsp,[rsp+0x80000000]", "rsp,[rsp-0x80000001]"):
            with self.assertRaises(Inconclusive):
                native.delta("lea", bad)


if __name__ == "__main__":
    unittest.main(verbosity=2)
