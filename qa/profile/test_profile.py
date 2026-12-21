import hashlib
import json
import os
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools/verify"))
import effects
from effects import Inconclusive, Violation
import native
import verify


HERE = Path(__file__).resolve().parent
CONTRACTS = json.loads(verify.CONTRACTS.read_text())
NESTED = """module Nested where

consume :: Int -> IO ()
consume v = withRegion (4 * 8) $ do
  outer <- newRef v
  withRegion 24 $ do
    inner <- newRef (v + 1)
    x <- readRef inner
    writeRef outer x

main :: IO ()
main = consume 42
"""
LOOP = """module Loop where

go :: Int -> Int -> Int
go x y = if x <= 0 then y else go (x - 1) (y + x)
foreign export ccall "go" go :: Int -> Int -> Int

main :: IO ()
main = return ()
"""


def function(body, name="check"):
    return f"define i64 @{name}(i64 %x) {{\nentry:\n{body}\nret i64 %x\n}}\n"


def check(body, others=""):
    return effects.analyze(function(body) + others, "check", CONTRACTS)


def enter(n):
    return f"call void @fast_rt_region_enter(i64 {n})\n"


def alloc(n):
    return f"call ptr @fast_rt_alloc(i64 {n})\n"


EXIT = "call void @fast_rt_region_exit()\n"


class EffectsTests(unittest.TestCase):
    def test_entry_specific(self):
        other = function("call i64 @unknown(i64 %x)", "unused")
        self.assertFalse(check("", other)[0].allocates)
        with self.assertRaisesRegex(Inconclusive, "unknown"):
            check("call i64 @unused(i64 %x)", other)

    def test_unmodelled_effects(self):
        for op in ("call void @fast_rt_print_int(i64 %x)", "call i64 %dynamic(i64 %x)",
                   "call void @fh_list_alloc(i64 %x)", "store ptr null, ptr @fast_rt_cur_ptr",
                   "%r = inttoptr i64 %x to ptr", "%a = alloca i8, i64 %x", "call void @fast_rt_flush()"):
            with self.subTest(op=op), self.assertRaises(Inconclusive):
                check(op)

    def test_recursion(self):
        with self.assertRaisesRegex(Inconclusive, "recursive"):
            check("call i64 @other(i64 %x)", function("call i64 @check(i64 %x)", "other"))

    def test_all_paths_including_switch(self):
        with self.assertRaisesRegex(Inconclusive, "unknown"):
            check("""switch i64 %x, label %ok [
 i64 1, label %bad
]
bad:
 call i64 @unknown(i64 %x)
 ret i64 1
ok:""")

    def test_alignment_child_lifetime_and_transitive_allocation(self):
        child = function(alloc(0) + alloc(9) + enter(8) + alloc(1) + EXIT, "child")
        body = "call i64 @child(i64 %x)\n" + alloc(8) + EXIT
        result = check(enter(32) + body, child)[0]
        self.assertEqual((result.span, result.depth, result.allocates), (32, 2, True))
        with self.assertRaisesRegex(Violation, "capacity"):
            check(enter(31) + body, child)

    def test_depth_and_pool_limits(self):
        self.assertEqual(check(enter(effects.POOL) + EXIT)[0].span, effects.POOL)
        self.assertEqual(check(enter(0) * 256 + EXIT * 256)[0].depth, 256)
        for code in (enter(effects.POOL + 1), enter(-1), enter(0) * 257, enter(1) + alloc(1),
                     EXIT, enter(8), alloc(1), enter(8) + alloc(-1) + EXIT):
            with self.subTest(code=code[:50]), self.assertRaises(Violation):
                check(code)

    def test_check_only_and_real_pool(self):
        guard = "call void @fast_rt_region_check(i64 24)\n"
        program = function(enter(32) + alloc(8) + guard + EXIT)
        summary, _, _, _ = effects.analyze(program, "check", CONTRACTS, pool=32)
        self.assertEqual((summary.span, summary.depth), (32, 2))
        self.assertFalse(check(guard)[0].allocates)
        with self.assertRaisesRegex(Violation, "capacity"):
            effects.analyze(program, "check", CONTRACTS, pool=31)
        with self.assertRaisesRegex(Violation, "nesting"):
            check(enter(32) * 256 + guard + EXIT * 256)
        with self.assertRaisesRegex(Inconclusive, "memory ordering"):
            check("%v = load volatile i64, ptr %p")

    def test_constant_wrapping_and_dynamic_size(self):
        self.assertFalse(check("%v = call i64 @llvm.ctlz.i64(i64 %x, i1 false)")[0].allocates)
        with self.assertRaises(Inconclusive):
            check("%v = call i64 @llvm.ctlz.i64(i64 %x, i1 true)")
        self.assertFalse(check("%q = sdiv i64 %x, 7\n%r = srem i64 %x, 7")[0].allocates)
        for divisor in ("0", "-1", "%x", "18446744073709551616"):
            with self.assertRaises(Inconclusive):
                check("%q = sdiv i64 %x, " + divisor)
        expr = "%v = mul i64 4611686018427387904, 4\n%n = add i64 %v, 8\n"
        self.assertEqual(check(expr + enter("%n") + alloc(8) + EXIT)[0].span, 8)
        for body in (enter("%x") + EXIT, enter(8) + alloc("%x") + EXIT):
            with self.assertRaises(Inconclusive):
                check(body)

    def test_loop_reclaims_nested_regions(self):
        def loop(body):
            return f"br label %head\nhead:\n{body}br i1 true, label %head, label %done\ndone:\n"

        stable = check(loop(enter(8) + alloc(8) + EXIT))
        self.assertEqual((stable[0].span, stable[3]), (8, ["check"]))
        with self.assertRaisesRegex(Inconclusive, "loop"):
            check(enter(8) + loop(alloc(8)) + EXIT)

    def test_contract_drift(self):
        changed = json.loads(json.dumps(CONTRACTS))
        changed["symbols"]["fast_rt_alloc"]["lifetime"] = "unknown"
        with self.assertRaisesRegex(Inconclusive, "contracts"):
            effects.analyze(function(enter(8) + alloc(1) + EXIT), "check", changed)


class NativeTests(unittest.TestCase):
    def machine(self, body, report="app.ll:f\t0\tstatic\n", extra=""):
        return native.bound("00000100 <f>:\n" + body + extra, [report], "f", {"f", "g"})

    def test_outgoing_arguments_and_transitive_stack(self):
        # Clang's .su file can omit pushes for stack-passed arguments.
        result = self.machine("100: push rdi\n101: call 200 <g>\n106: pop rax\n107: ret\n",
                              "app.ll:f\t0\tstatic\napp.ll:g\t32\tstatic\n",
                              "00000200 <g>:\n200: ret\n")
        self.assertEqual(result["bytes"], 8 + 32 + 2 * (128 + 8))
        self.assertEqual(result["critical_path"], ["f", "g"])
        self.assertEqual(result["call_depth"], 2)

    def test_largest_frame_path_can_differ_from_deepest_path(self):
        code = """00000100 <f>:
100: call 200 <big>
105: call 300 <small>
110: ret
00000200 <big>:
200: ret
00000300 <small>:
300: jmp 400 <leaf>
00000400 <leaf>:
400: ret
"""
        used = {"f": 8, "big": 1024, "small": 0, "leaf": 0}
        usage = "".join(f"a:{n}\t{s}\tstatic\n" for n, s in used.items())
        result = native.bound(code, [usage], "f", set(used))
        self.assertEqual(result["critical_path"], ["f", "big"])
        self.assertEqual(result["call_depth"], 3)

    def test_elf_segments_and_malformed_images(self):
        image = bytearray(64 + 3 * 56)
        image[:7] = b"\x7fELF\x02\x01\x01"
        struct.pack_into("<HH", image, 16, 3, 62)
        struct.pack_into("<Q", image, 32, 64)
        struct.pack_into("<HH", image, 54, 56, 3)
        struct.pack_into("<II6Q", image, 64, 1, 5, 0, 0, 0, 80, 80, 4096)
        struct.pack_into("<II6Q", image, 120, 1, 6, 80, 0, 0, 64, 4096, 4096)
        struct.pack_into("<II6Q", image, 176, 4, 4, 0, 0, 0, 32, 32, 8)
        self.assertEqual(native.segments(image), dict(bytes=4176, writable_bytes=4096, zero_fill_bytes=4032))
        for invalid in (image[:8], image[:-1], bytes(120)):
            with self.assertRaises(Inconclusive):
                native.segments(invalid)
        struct.pack_into("<Q", image, 120 + 40, 12)
        with self.assertRaisesRegex(Inconclusive, "segment"):
            native.segments(image)

    def test_missing_or_dynamic_usage(self):
        for usage in ("", "a:f\t32\tdynamic", "a:f\t8\tstatic\na:f\t8\tstatic"):
            with self.assertRaises(Inconclusive):
                self.machine("100: ret\n", usage)

    def test_machine_rejections(self):
        for body in ("100: call rdi", "100: jmp rax", "100: call 100 <f>\n105: ret",
                     "100: push rax\n101: jmp 100 <f>", "100: sub rsp,rax\n101: ret",
                     "100: mov esp,0x8\n101: ret", "100: unknown\n101: ret",
                     "100: call 200 <missing>\n105: ret", "100: push rcx\n101: ret"):
            with self.subTest(body=body), self.assertRaises(Inconclusive):
                self.machine(body)


class DriverTests(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.tmp = Path(directory.name)
        self.binary = self.tmp / "out"
        self.report = self.tmp / "out.json"

    def profile(self, source, *args, status=verify.STATIC, stack=4096, region=0, env=None):
        if isinstance(source, str):
            file = self.tmp / "Input.hs"
            file.write_text(source)
            source = file
        command = [sys.executable, str(HERE / "verify.py"), source, "-o", self.binary,
                   "--emit-verification-report", self.report, "--safe", "--bounded",
                   "--max-stack", str(stack), "--max-region", str(region), *args]
        proc = subprocess.run(command, capture_output=True, timeout=60, env=env)
        data = json.loads(self.report.read_text())
        self.assertEqual(data["status"], status, proc.stderr)
        self.assertEqual(proc.returncode, int(status != verify.STATIC), proc.stderr)
        if not proc.returncode:
            self.assertEqual(data["artifact_sha256"], hashlib.sha256(self.binary.read_bytes()).hexdigest())
            self.assertEqual(data["properties"]["execution_time"]["status"], "unknown")
            subprocess.run([self.binary], timeout=5, check=True)
        return data["properties"]

    def test_zero_and_stack_boundary(self):
        args = [HERE / "zero.hs", "--entry", "qa_step", "--no-alloc"]
        result = self.profile(*args)
        self.assertEqual(result["z3"]["status"], "proven")
        self.assertEqual(result["z3"]["contracts"], 2)
        size = result["native_stack"]["bytes"]
        self.assertGreaterEqual(size, 136)
        self.assertEqual(result["region"]["bytes"], 0)
        self.assertTrue(result["zero_allocation"]["value"])
        self.profile(*args, stack=size)
        bad = self.profile(*args, stack=size - 1, status="failed")
        self.assertEqual(bad["native_stack"]["status"], "failed")

    def test_z3_precedes_native_build(self):
        source = self.tmp / "Input.hs"
        source.write_text((HERE / "zero.hs").read_text().replace("min 1000000", "min 1000001"))
        Path(str(source) + ".contracts.json").write_bytes((HERE / "zero.hs.contracts.json").read_bytes())
        result = self.profile(source, "--entry", "qa_update", status="failed")
        self.assertEqual(result["z3"]["status"], "failed")
        self.assertFalse(self.binary.exists())

    def test_separate_reports_bind_the_same_image(self):
        hashes = set()
        for entry in ("qa_step", "qa_update"):
            props = self.profile(HERE / "zero.hs", "--entry", entry, "--no-alloc")
            self.assertIn(entry, props["native_stack"]["frames"])
            self.assertTrue(props["zero_allocation"]["value"])
            hashes.add(json.loads(self.report.read_text())["artifact_sha256"])
        self.assertEqual(len(hashes), 1)

    def test_automatic_resource_contract_on_same_image(self):
        sample = verify.ROOT / "examples/resources/Meter.hs"
        props = self.profile(sample, "--entry", "meter_step", "--no-alloc")
        profile = props["z3"]["resources"]
        self.assertEqual(profile["candidate_sha256"], verify.sha(self.binary))
        self.assertEqual(profile["entries"]["fast_main"]["region_bytes"], 32)
        self.assertEqual(profile["entries"]["meter_step"]["stack"]["bytes"],
                         props["native_stack"]["bytes"])

    def test_tail_loop(self):
        for level in ("-O0", "-O1", "-O2"):
            props = self.profile(LOOP, level, "--entry", "go", "--no-alloc")
            self.assertTrue(props["effects"]["loops"])

    def test_nested_region(self):
        props = self.profile(NESTED, region=32)
        self.assertEqual((props["region"]["bytes"], props["region"]["depth"]), (32, 2))
        self.assertFalse(props["zero_allocation"]["value"])
        bad = self.profile(NESTED, "--no-alloc", region=32, status="failed")
        self.assertEqual(bad["zero_allocation"]["status"], "failed")
        bad = self.profile(NESTED, region=31, status="failed")
        self.assertEqual(bad["region"]["status"], "failed")

    def test_no_unknown_effects_or_missing_entries(self):
        self.profile("module Output where\nmain :: IO ()\nmain = printInt 1\n", status="unknown")
        self.profile(HERE / "zero.hs", "--entry", "missing", status="unknown")
        self.assertFalse(self.binary.exists())

    def test_stale_pass_invalidated_on_missing_tool(self):
        self.report.write_text(json.dumps({"status": verify.STATIC}))
        result = self.profile(HERE / "zero.hs", status="pending", env=dict(os.environ, OPT=str(self.tmp / "missing")))
        self.assertEqual(result["artifact"]["status"], "pending")
        self.assertFalse(self.binary.exists())

    def test_noop_verifier_rejected(self):
        result = self.profile(HERE / "zero.hs", status="failed", env=dict(os.environ, OPT="true"))
        self.assertEqual(result["llvm_verification"]["status"], "failed")
        self.assertFalse(self.binary.exists())

    def test_allocator_drift(self):
        source, path = self.tmp / "Nested.hs", self.tmp / "app.ll"
        source.write_text(NESTED)
        verify.run([verify.COMPILER, "--safe", "-S", source, "-o", path])
        ir = path.read_text()
        effects.analyze(ir, "fast_main", CONTRACTS)
        for replacement in (("%sz1, -8", "%sz1, -16"), ("i64 %req\n  store", "i64 8\n  store")):
            with self.assertRaisesRegex(Inconclusive, "allocator"):
                effects.analyze(ir.replace(*replacement), "fast_main", CONTRACTS)

    def test_untracked_import_changes_input_digest(self):
        source, imported = self.tmp / "Root.hs", self.tmp / "Dependency.hs"
        source.write_text("module Root where")
        before = verify.sources(source)
        imported.write_text("module Dependency where")
        self.assertNotEqual(verify.sources(source), before)
        imported.write_text('#include "untracked.h"')
        with self.assertRaises(Inconclusive):
            verify.sources(source)
