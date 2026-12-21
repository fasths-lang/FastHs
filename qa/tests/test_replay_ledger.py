"""Stand-alone audit replay, including tampered report, evidence and artifact."""
import hashlib
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import replay_ledger as replay


def put(path, data):
    path.write_bytes(data)
    return hashlib.sha256(data).hexdigest()


class Ledger(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = root = Path(tmp.name)
        for name in ("src", "bootstrap", "smt", "ir"):
            (root/name).mkdir()
        sources = {name: put(root/name, name.encode()) for name in ["src/Main.hs", "bootstrap/fhs.ll.gz"]}
        self.path = root/"audit.json"
        proofs = []
        for result, kind, text in (("sat", "negative_mutant", b"(assert true)"),
                                   ("unsat", "translation_validation", b"(assert false)"),
                                   ("unsat", "unbounded", b"(assert false)")):
            digest = hashlib.sha256(text).hexdigest()
            put(root/"smt"/(digest+".smt2"), text)
            proofs.append(dict(module="Test", property="TV_sample_result" if kind == "translation_validation" else kind,
                               status="proven", kind=kind,
                               result=result, smt_sha256=digest))
        counts = dict(total_queries=3, failed=0, proven=3, unsat_obligations=2,
                      sat_controls=1, by_kind=dict(negative_mutant=1, translation_validation=1, unbounded=1),
                      by_module={"Test": 3}, modules_covered=1)
        units = {}
        for label in ("before", "after"):
            digest = hashlib.sha256(label.encode()).hexdigest()
            put(root/"ir"/(digest+".ll"), label.encode())
            units[label] = dict(sha256=digest)
        ir = dict(ir_units=2, unrecognized_opcodes=0, units=units)
        passes = dict(total=1, translation_validated=1, soundness_proven=1,
                      invariants=dict(sample=dict(module="Test", property="unbounded")),
                      translations=dict(sample=dict(module="Test", property="TV_sample_result",
                          changed_functions=["f"], before="before", after="after")))
        self.data = dict(status="complete", all_100_percent=True, filtered_suites=[],
                         audit=dict(all_100_percent=True, ir_verification=ir, mir_passes=passes), z3_version="test",
                         source_sha256=sources, proofs=proofs, proof_summary=counts)
        self.pin = self.write()

    def write(self):
        return put(self.path, json.dumps(self.data).encode())

    def check(self, pin):
        return replay.replay(self.path, pin, self.root, 1000)

    def test_full_and_stale_input(self):
        self.assertEqual(self.check(self.pin)["unique_smt"], 2)
        put(self.root/"src/Main.hs", b"changed")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            self.check(self.pin)

    def test_distinct_solver_contexts_and_unknown_rejection(self):
        with mock.patch.object(replay.z3, "parse_smt2_string", wraps=replay.z3.parse_smt2_string) as parse:
            self.assertEqual(self.check(self.pin)["solver_calls"], 2)
            first, second = [call.kwargs["ctx"] for call in parse.call_args_list]
            self.assertIsNot(first, second)
            self.assertIsNot(first, replay.z3.main_ctx())
        with mock.patch.object(replay, "solve_isolated", return_value="unknown"):
            with self.assertRaisesRegex(ValueError, "got unknown"):
                self.check(self.pin)
        with self.assertRaisesRegex(ValueError, "one solver assertion"):
            replay.solve_isolated("(assert false)(assert true)", 1000)

    def test_substitution(self):
        # Two legitimate SMT hashes, swapped under a fresh report digest.
        a, b = self.data["proofs"][:2]
        a["smt_sha256"], b["smt_sha256"] = b["smt_sha256"], a["smt_sha256"]
        new = self.write()
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            self.check(self.pin)
        with self.assertRaisesRegex(ValueError, "expected sat, got unsat"):
            self.check(new)

    def test_missing_or_corrupt(self):
        path = next((self.root/"smt").glob("*.smt2"))
        put(path, b"(assert true) ; corrupt")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            self.check(self.pin)
        path.unlink()
        with self.assertRaises(FileNotFoundError):
            self.check(self.pin)

    def test_invalid_reports(self):
        for field, value in (("filtered_suites", ["subset"]), ("all_100_percent", False),
                             ("proofs", self.data["proofs"]*2), ("proofs", [])):
            old = self.data[field]
            self.data[field] = value
            with self.assertRaises(ValueError):
                self.check(self.write())
            self.data[field] = old

    def test_pair_and_ir_substitution(self):
        invariant = self.data["audit"]["mir_passes"]["invariants"]["sample"]
        invariant["property"] = "negative_mutant"
        with self.assertRaisesRegex(ValueError, "invalid MIR evidence"):
            self.check(self.write())
        invariant["property"] = "unbounded"
        pair = self.data["audit"]["mir_passes"]["translations"]["sample"]
        for field, value in (("after", "before"), ("changed_functions", []), ("property", "unbounded")):
            old = pair[field]
            pair[field] = value
            with self.assertRaisesRegex(ValueError, "invalid MIR evidence"):
                self.check(self.write())
            pair[field] = old
        self.write()
        put(next((self.root/"ir").glob("*.ll")), b"wrong version")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            self.check(self.pin)

    def test_pass_specific_controls(self):
        audit = self.data["audit"]
        passes = audit["mir_passes"]
        pair = passes["translations"]["sample"]
        ir = audit["ir_verification"]
        proofs = self.data["proofs"]
        proofs[1]["detail"] = "all Int"
        with self.assertRaisesRegex(ValueError, "control schema"):
            replay.verify_translations(self.root/"ir", audit, proofs, True)
        passes["control_schema"] = 1
        pair.update(probe="observed", domain="all Int", exceptions="TV_sample_exceptions",
                    mutants={}, mutant_sha256={})
        proofs.append(dict(module="Fhs.LLVM", property=pair["exceptions"], kind="translation_validation",
                           detail="observed selector"))
        for kind in ("value", "trap"):
            name = "TV_mutant_sample_"+kind
            pair["mutants"][kind] = name
            digest = hashlib.sha256(name.encode()).hexdigest()
            put(self.root/"ir"/(digest+".ll"), name.encode())
            pair["mutant_sha256"][kind] = digest
            ir["units"][name] = {"sha256": digest}
            ir["ir_units"] += 1
            proofs.append(dict(module="Fhs.LLVM", property=name, kind="negative_mutant",
                               detail="observed witness=[selector = 0]"))
        def check():
            return replay.verify_translations(self.root/"ir", audit, proofs, True)
        self.assertEqual(check(), (4, 1))
        passes["control_schema"] = 2
        with self.assertRaisesRegex(ValueError, "MIR domain"):
            check()
        proofs[-3]["detail"] = "observed all i64 selectors over all Int. Direct entry returns."
        self.assertEqual(check(), (4, 1))
        for field, bad in (("probe", "other"), ("domain", "bounded"), ("exceptions", "wrong"),
                           ("mutants", {}), ("mutant_sha256", {})):
            old = pair[field]
            pair[field] = bad
            with self.assertRaisesRegex(ValueError, "MIR"):
                check()
            pair[field] = old
        ir["units"]["TV_mutant_sample_value"] = ir["units"]["TV_mutant_sample_trap"]
        with self.assertRaisesRegex(ValueError, "MIR control"):
            check()

    def test_pinned_receipt_and_cache_invalidation(self):
        receipt = self.root/"receipt"
        prior = self.check(self.pin)
        self.assertEqual(prior["solver_calls"], 2)
        pin = put(receipt, json.dumps(prior).encode())

        def run(timeout=1000, report_pin=self.pin):
            return replay.replay(self.path, report_pin, self.root, timeout, (receipt, pin))

        self.assertEqual(run()["solver_calls"], 0 if prior["replay_key"] else 2)
        self.assertEqual(run(1001)["solver_calls"], 2)
        with mock.patch.object(replay.z3, "get_full_version", return_value="different solver build"):
            self.assertEqual(run()["solver_calls"], 2)
        model = self.root/"src/Main.hs"
        original = model.read_bytes()
        put(model, b"different model")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            run()
        put(model, original)
        self.data["z3_version"] = "different"
        self.assertEqual(run(report_pin=self.write())["solver_calls"], 2)
        self.data["z3_version"] = "test"
        self.write()
        smt = next((self.root/"smt").glob("*.smt2"))
        old = smt.read_bytes()
        put(smt, b"(assert true) ; different")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            run()
        put(smt, old)
        put(receipt, b"{}")
        with self.assertRaisesRegex(ValueError, "content mismatch"):
            run()

    def test_program_files(self):
        (self.root/"app").mkdir()
        paths = [self.root/"app"/name for name in ("source", "ir", "binary")]
        fields = {p.name+"_sha256": put(p, p.name.encode()) for p in paths}
        report = self.root/"app.json"
        evidence = dict(status="proven", binary_written=True, scope=[], excluded=[], contracts=0, specifications=[],
                        native_stack=dict(status="proven", candidate_sha256=fields["binary_sha256"]), **fields)
        pin = put(report, json.dumps(evidence).encode())
        self.assertEqual(replay.verify_app(report, pin, *paths)["contracts"], 0)
        policy = self.root/"extra.json"
        spec = put(policy, b"predicate")
        evidence["specifications"] = [dict(path="original.json", sha256=spec)]
        pin = put(report, json.dumps(evidence).encode())
        with self.assertRaisesRegex(ValueError, "specification"):
            replay.verify_app(report, pin, *paths)
        replay.verify_app(report, pin, *paths, specs=[policy])
        put(policy, b"other")
        with self.assertRaisesRegex(ValueError, "specification"):
            replay.verify_app(report, pin, *paths, specs=[policy])
        evidence["specifications"] = []
        evidence["resources"] = dict(status="proven", candidate_sha256="b"*64)
        pin = put(report, json.dumps(evidence).encode())
        with self.assertRaisesRegex(ValueError, "resource evidence"):
            replay.verify_app(report, pin, *paths)
        del evidence["resources"]
        pin = put(report, json.dumps(evidence).encode())
        for path in paths:
            put(path, b"substituted")
            with self.assertRaisesRegex(ValueError, "content mismatch"):
                replay.verify_app(report, pin, *paths)
            put(path, path.name.encode())
        evidence["native_stack"]["candidate_sha256"] = "a"*64
        pin = put(report, json.dumps(evidence).encode())
        with self.assertRaisesRegex(ValueError, "native stack"):
            replay.verify_app(report, pin, *paths)


if __name__ == "__main__":
    unittest.main()
