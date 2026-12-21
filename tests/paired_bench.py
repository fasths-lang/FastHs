"""Checks for the paired benchmark's certificate and comparison rules."""
from contextlib import redirect_stdout
import hashlib
import io
import subprocess
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "bench"))
from verified_pair import CASES, certificate, paired, sha
from dependent import check_joins, check_rewrites, join_reference
from dependent_tiles import check_tiles, reference as tile_reference
import run as benchmark


class VerifiedPair(unittest.TestCase):
    def test_file_lines_loop_has_no_depth_limit(self):
        with tempfile.TemporaryDirectory() as directory, patch.object(benchmark, "BUILD", Path(directory)):
            image, _ = benchmark.compile_program("FastHs", "lines", "fhs_o2",
                source=benchmark.BENCH / "comparison/fhs_lines.hs")
            path = Path(directory) / "ascii.txt"
            for data, want in ((b"", 0), (b"a\nb", 197), ((b"X"*255 + b"\n")*8192, 343*8192)):
                path.write_bytes(data)
                self.assertEqual(int(subprocess.check_output([image, path], timeout=15)), want)

    def test_unoptimized_list_continuations(self):
        with tempfile.TemporaryDirectory() as directory, patch.object(benchmark, "BUILD", Path(directory)):
            image, _ = benchmark.compile_program("FastHs", "lists", "fhs_o0")
            # Forty calls with the same nonempty input, including the last even element.
            self.assertEqual(subprocess.check_output([image], input=b"100\n", timeout=15), b"306000\n")

    def test_fib_requires_a_real_verified_image_at_both_levels(self):
        with tempfile.TemporaryDirectory() as directory, patch.object(benchmark, "BUILD", Path(directory)):
            for label in ("fhs_o0", "fhs_o2"):
                image, _ = benchmark.compile_program("FastHs", "fib", label)
                ir = image.with_suffix(".ll").read_text()
                if label == "fhs_o0":
                    self.assertIn(".recur(i32 64,", ir)
                else:
                    self.assertNotIn(".recur(", ir)
                    self.assertIn("br label %loop_head", ir)
                self.assertEqual(subprocess.check_output([image], input=b"32\n", timeout=15), b"2178309\n")

    def test_every_entry_and_artifact_is_checked(self):
        with tempfile.TemporaryDirectory() as directory:
            image = Path(directory) / "candidate"
            ir = image.with_suffix(".ll")
            src = image.with_suffix(".hs")
            for path in (image, ir, src):
                path.write_bytes(path.name.encode())
            entries = {"fast_main": dict(bytes=64, call_depth=2), "export": dict(bytes=8, call_depth=1)}
            stack = dict(status="proven", entries=entries, candidate_sha256=sha(image))
            queries = [dict(property="native stack " + key, entry=name, result="unsat")
                       for key in ("bytes", "call_depth") for name in entries]
            report = dict(status="proven", binary_written=True, native_stack=stack, queries=queries,
                          source_sha256=sha(src), binary_sha256=sha(image), ir_sha256=sha(ir))
            self.assertEqual(certificate(report, src, image)["depth"], 2)
            for path in (image, ir, src):
                original = path.read_bytes()
                path.write_bytes(original + b"!")
                with self.assertRaises(ValueError):
                    certificate(report, src, image)
                path.write_bytes(original)
            for query in queries:
                query["result"] = "unknown"
                with self.assertRaises(ValueError):
                    certificate(report, src, image)
                query["result"] = "unsat"
            stack["candidate_sha256"] = hashlib.sha256(b"stale").hexdigest()
            with self.assertRaises(ValueError):
                certificate(report, src, image)

    def test_dot_comparison_requires_all_three_rewrites(self):
        baseline = (b"call fh2_Data_Vector__(xs, i)\ncall fh3_Data_Sized_index(a, j)\n"
                    b"call fh3_Data_Sized_index(b, j)\n")
        optimized = (b"prim[fast.packedAtKnown](xs, i)\nprim[fast.packedAtKnown](a, j)\n"
                     b"prim[fast.packedAtKnown](b, j)\n")
        check_rewrites(baseline, optimized)
        for wrong in (baseline, optimized.replace(b"a, j", b"b, j"), optimized + b"extra"):
            with self.assertRaises(ValueError):
                check_rewrites(baseline, wrong)
        for wrong in (baseline.replace(b"b, j", b"b, k"), baseline.replace(b"b, j", b"a, j")):
            with self.assertRaises(ValueError):
                check_rewrites(wrong, optimized)

    def test_post_join_benchmark(self):
        source = (b"fn fh1_Main_letters [region](x) {\n  if flag {}\n  switch tag {}\n"
                  b"  prim[fast.strAt](s, i)\n  prim[fast.strAt](t, j)\n}\n")
        after = source.replace(b"strAt", b"strAtKnown")
        check_joins(source, after)
        for wrong in (source, after.replace(b"t, j", b"t, i"), after+b"extra"):
            with self.assertRaises(ValueError):
                check_joins(source, wrong)
        with self.assertRaises(ValueError):
            check_joins(source.replace(b"switch", b"if"), after.replace(b"switch", b"if"))
        for seed, count in ((-33, 31), (7, 32), (-9, 113), (21, 0)):
            total = 0
            for x in range(seed, seed+count):
                i = (x & 7) + (8 if x & 16 else 0)
                j = (0, 3, 6, 7)[x & 3]
                total += ord("0123456789abcdef"[i]) + ord("abcdefgh"[j])
            self.assertEqual(join_reference(seed, count), total)

    def test_tile_workers_and_oracle(self):
        base = b"fn other() {\n  return 3\n}\n"
        before, after = base, base
        for width in (2, 4):
            parent = f"fh{width}_outer_10".encode()
            worker = parent+f"_tile{width}".encode()
            before += b"fn "+parent+b"() {\n  return 0\n}\n"
            after += b"fn "+parent+b"() {\n  call "+worker+b"()\n}\n"
            after += b"fn "+worker+b"() {\n  loop {\n  }\n}\n"
        check_tiles(before, after)
        for bad in (before, after.replace(b"return 3", b"return 4"),
                    after.replace(b"_tile4", b"_tile2"), after.replace(b"call ", b""),
                    after.replace(b"loop {", b"if {")):
            with self.assertRaises(ValueError):
                check_tiles(before, bad)
        for mode, expected in enumerate(([41, 71, 407, 621], [41, 54, 69, 9])):
            cases = [(0, 1), (2, 2), (4, 7), (5, 8)]
            self.assertEqual([tile_reference(mode, *dims) for dims in cases], expected)
        self.assertEqual(tile_reference(0, 1, 1, 0, (1 << 63)-1), -(1 << 63)+6)

    def test_extended_workload_oracles(self):
        _, args, expected = CASES["bounds"][0]
        blocks, rest = divmod(int(args), 1024)
        period = [b"0123456789abcdef"[i % 16] + 2 * (1024 - i % 1024) for i in range(1, 1025)]
        self.assertEqual(blocks * sum(period) + sum(period[:rest]), expected)
        _, args, data = CASES["builder"][0]
        _, pieces, batches = map(int, args.split())
        self.assertEqual(data, b"0123456789abcdef" * pieces * batches)
        for mode, args, expected in CASES["memory"]:
            n = int(args.split()[1])
            total = n * (n+1) // 2
            self.assertEqual(expected, total + n if mode == "empty" else 2 * total + 12 * n)

    def test_paired_medians_exclude_warmup(self):
        order = []
        times = iter([1, 900, 5, 20, 24, 6, 4, 16])

        def collect(which):
            order.append(which)
            return next(times)

        with redirect_stdout(io.StringIO()):
            row = paired("example", 3, collect)
        self.assertEqual(order, [0, 1, 1, 0, 0, 1, 1, 0])
        self.assertEqual(row["medians_ms"], [20, 5])
        self.assertEqual(row["speedup"], 4)


if __name__ == "__main__":
    unittest.main()
