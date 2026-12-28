import copy
from pathlib import Path
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import accept
import evidence as e
import gate


class Acceptance(unittest.TestCase):
    def test_empty_is_pending(self):
        with tempfile.TemporaryDirectory() as folder:
            data = accept.collect(Path(folder), "a")
            self.assertEqual(data["status"], "pending")
            self.assertFalse(data["release_certified"])
            expected = {"release", "soak", "native-Darwin-arm64", "native-Windows-amd64"}
            expected.update(f"shard-{i}" for i in range(e.SHARDS))
            self.assertEqual(data["missing"], sorted(expected))

    def test_malformed_and_stale(self):
        with tempfile.TemporaryDirectory() as folder:
            d = Path(folder)
            report = dict(kind="compiler-validation", source_commit="abc", source_dirty=False,
                          level="nightly", properties={"x": dict(status=e.DYNAMIC, exit=0)},
                          compiler_version="v", llvm_version="L", target="x",
                          host="Linux-x86_64", status=e.DYNAMIC, artifact_sha256="f"*64)
            e.write(d / "compiler-validation.json", report)
            (d / "x.log").write_text("OK")
            e.write(d / "manifest.json", e.manifest(d))
            self.assertEqual(e.verify_folder(d, "abc"), report)
            with self.assertRaises(ValueError):
                e.verify_folder(d, "def")
            self.assertEqual(accept.collect(d, "abc")["status"], "failed")
            (d / "x.log").write_text("edited")
            with self.assertRaises(ValueError):
                e.verify_folder(d, "abc")
            report["properties"]["x"]["status"] = "unknown"
            e.write(d / "compiler-validation.json", report)
            e.write(d / "manifest.json", e.manifest(d))
            with self.assertRaises(ValueError):
                e.verify_folder(d, "abc")

    def test_substituting_counts_and_missed_comparisons(self):
        totals = dict(valid=100, negative=150, parser=200)
        part = {k: n // 2 for k, n in totals.items()}
        data = dict(part, status="Dynamically tested", seed=42, shards=2, shard_index=0,
                    totals=totals, requested=part, compiler_sha256="A", failures=[], mismatches=0,
                    crashes=0, hangs=0, llvm_failures=0, coverage={k + ".one": n for k, n in part.items()},
                    digest="d"*64, llvm="LLVM test fixture", distinct_shapes=dict(valid=12, negative=10),
                    ghc=dict(status="Dynamically tested", required=True, tested=50, incompatible=0, version="9.6"),
                    checks=dict(llvm_verified=153, llvm_invalid_control=1, O0=51, O1=51, O2=51,
                                ghc_upstream_lines=32, upstream_derived=1))
        e.semantics(data, "A", totals, 2, 0, 42)
        for delta in (dict(valid=51), dict(negative=74), dict(parser=0), dict(seed=43),
                      dict(shard_index=1), dict(status="Pending"), dict(compiler_sha256="B"),
                      dict(ghc=dict(data["ghc"], tested=49)), dict(checks=dict(data["checks"], O2=0)),
                      dict(llvm_failures=1), dict(crashes=1), dict(hangs=1), dict(digest=""),
                      dict(distinct_shapes=dict(valid=0, negative=10)), dict(llvm="")):
            with self.subTest(delta=delta), self.assertRaises(ValueError):
                e.semantics(dict(data, **delta), "A", totals, 2, 0, 42)

    def test_soak_not_extrapolated(self):
        data = dict(kind="stream-replay", baseline=False, status=e.DYNAMIC, compiler_sha256="A", events=e.EVENTS,
                    required_events=e.EVENTS, samples=(e.EVENTS + 1023)//1024, flags=["-DFAST_RT_TRACK"],
                    seed=e.SEED, input_sha256=e.sha(e.STREAM), options=["--safe", "-O2", "-S"],
                    llvm_ir_sha256="a"*64, artifact_sha256="b"*64,
                    elapsed_ns=e.SOAK*10**9, required_seconds=e.SOAK, kinds=[e.EVENTS//4]*4,
                    allocations=0, region_peak_bytes=0, region_depth=0)
        executable = e.ROOT / "qa/replay/replay.c"
        data.update(artifact_sha256=e.sha(executable), replay_c_sha256=e.sha(executable),
                    instrumented_ir_sha256="c"*64)
        e.replay(data, "A", e.EVENTS, e.SOAK, executable)
        for delta in (dict(artifact_sha256="b"*64), dict(instrumented_ir_sha256="a"*64),
                      dict(replay_c_sha256="b"*64)):
            with self.assertRaisesRegex(ValueError, "artifact"):
                e.replay(dict(data, **delta), "A", e.EVENTS, e.SOAK, executable)
        for field in ("events", "required_seconds", "elapsed_ns", "allocations", "samples", "required_events"):
            trial = copy.deepcopy(data)
            trial[field] += 1 if field == "allocations" else -1
            with self.assertRaises(ValueError):
                e.replay(trial, "A", e.EVENTS, e.SOAK, executable)

    def test_no_unexecuted_tests(self):
        for log in ("", "Ran 0 tests in 0s\nOK", "Ran 5 tests in 1s\nOK (skipped=1)"):
            with self.assertRaises(ValueError):
                gate.Job.check_units(log)
        for log in ("Summary: 245 passed, 0 failed", "Summary: 1 passed, 0 failed", "FAIL"):
            with self.assertRaises(ValueError):
                gate.result_counts(log)

    def test_hosted_coverage_is_distinct_from_release(self):
        self.assertEqual(e.TARGETS, {"Linux-x86_64", "Windows-amd64", "Darwin-arm64"})
        hosts = sorted(e.TARGETS - {"Linux-x86_64"})
        names = ["native-" + host for host in hosts] + ["shard-" + str(i) for i in range(e.SHARDS)]
        proof = dict(kind="release-acceptance", release_certified=False, status="pending", errors=[],
                     pending={}, missing=["release", "soak"], hosts=hosts, totals=e.COUNTS,
                     distinct_sources=e.COUNTS, manifest_sha256=dict.fromkeys(names, "a"*64))
        accept.check_hosted_matrix(proof)
        for delta in (dict(status=e.DYNAMIC), dict(release_certified=True), dict(pending={"soak":"replay"}),
                      dict(errors=["bad shard"]), dict(missing=["soak"]), dict(hosts=hosts[1:]),
                      dict(hosts=hosts + ["Darwin-x86_64"]),
                      dict(manifest_sha256=dict.fromkeys(names[1:], "a"*64)),
                      dict(manifest_sha256=dict.fromkeys(names, "missing")),
                      dict(totals=dict(e.COUNTS, parser=999999)),
                      dict(distinct_sources=dict(e.COUNTS, valid=99999))):
            with self.subTest(delta=delta), self.assertRaises(ValueError):
                accept.check_hosted_matrix(dict(proof, **delta))
