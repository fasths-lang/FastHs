#!/usr/bin/env python3
"""Regression tests for evidence accounting and symbolic execution."""
import contextlib
import hashlib
import io
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools/z3_verify"))
import run_all
import compare_formulas
import z3
from compiler_bridge import EXT, compile_ir
from coverage_audit import CoverageAuditor, llvm_verify
from inventory import MIR_PASSES
from ir_safety import parse_module, verify_ir_safety
from proof import Refused
from source_evidence import parse_inventory
from symexec import ProofLedger, SymbolicExecutor
from verify_compiler_passes import changed_functions, compare_results, expand_guards
from verify_lib_edges import list_operation


def executor(body):
    return SymbolicExecutor(parse_module("""define internal ptr @fh_alloc(i64 %size) {
entry:
  ret ptr null
}
""" + body), max_loop_iters=1)


class SymbolicExecution(unittest.TestCase):
    def test_controls_must_be_distinct_and_bound_to_the_compiled_probe(self):
        ledger = ProofLedger()
        audit = CoverageAuditor(ledger)
        audit.ir_stats = {key: {"sha256": str(i)} for i, key in enumerate(
            ["left", "right", "TV_mutant_cse_value", "TV_mutant_cse_trap"])}
        ledger.prove_valid("Fhs.MirOpt", "TV_cse_entry", z3.BoolVal(True),
                           kind="translation_validation", detail="all Int")
        audit.record_translation("cse", ledger.records[-1], "left", "right", ["entry"])
        controls = {}
        for k in ("value", "trap"):
            ledger.prove_sat("Fhs.LLVM", "TV_mutant_cse_"+k, z3.Bool(k), detail="probe")
            controls[k] = ledger.records[-1]
        def bind(probe="probe"):
            audit.bind_translation_controls("cse", probe, "TV_cse_exceptions", controls)
        with self.assertRaises(Refused):
            bind()
        ledger.prove_valid("Fhs.LLVM", "TV_cse_exceptions", z3.BoolVal(True),
                           kind="translation_validation", detail="probe all selectors")
        with self.assertRaises(Refused):
            bind()
        ledger.records[-1].detail = "probe all i64 selectors over all Int. Direct entry returns."
        with self.assertRaises(Refused):
            bind("other")
        with mock.patch.dict(audit.ir_stats, TV_mutant_cse_trap={"sha256": "2"}):
            with self.assertRaises(Refused):
                bind()
        bind()
        with self.assertRaises(Refused):
            bind()
        self.assertEqual(audit.mutant_runs["TV_controls_cse"]["killed"], 2)

    def test_packed_view_join_checks_each_reachable_base(self):
        ex = executor("""define i64 @inspect(ptr %base) {
entry:
  %p = getelementptr inbounds i8, ptr %base, i64 8
  %v = load i64, ptr %p
  ret i64 %v
}
""")
        buf = ("packed_i64", 4096)
        data = {buf: tuple(z3.BitVecVal(n, 64) for n in (17, 20, 33))}
        test = z3.Bool("choose_base")
        def ptr(j):
            return ("ptr", buf, (j,))
        ok, result, cut, _ = ex.call("inspect", [("ptr_ite", test, ptr(0), ptr(1))], mem=data)
        solver = z3.Solver()
        solver.add(z3.Or(z3.Not(ok), cut, result != z3.If(test, z3.BitVecVal(20, 64), z3.BitVecVal(33, 64))))
        self.assertEqual(solver.check(), z3.unsat)
        for bad in (ptr(2), ("ptr", 0, ())):
            with self.assertRaises(Refused):
                ex.call("inspect", [("ptr_ite", test, ptr(0), bad)], mem=data)

    def test_packed_slot_contract(self):
        for count, width, align in ((513, 64, 8), (0, 64, 8), (3, 32, 8), (3, 64, 4)):
            ex = executor(f"""define i64 @slot() {{
entry:
  %packed_x = alloca [{count} x i{width}], align {align}
  ret i64 0
}}
""")
            with self.assertRaises(Refused):
                ex.call("slot", [])

    def test_packed_integer_offsets(self):
        buf = ("packed_i64", 4096)
        for ty, i, expected in (("i64", 1, 23), ("i8", 8, 23), ("i8", 1, None),
                                ("double", 1, None), ("i64", -1, None), ("i64", 2, None)):
            ex = executor(f"""define i64 @item(ptr %base) {{
entry:
  %p = getelementptr inbounds {ty}, ptr %base, i64 {i}
  %v = load i64, ptr %p
  ret i64 %v
}}
""")
            memory = {buf: tuple(z3.BitVecVal(x, 64) for x in (17, 23))}
            with self.subTest(ty=ty, i=i):
                if expected is None:
                    with self.assertRaises(Refused):
                        ex.call("item", [("ptr", buf, (0,))], mem=memory)
                else:
                    ok, result, cut, _ = ex.call("item", [("ptr", buf, (0,))], mem=memory)
                    self.assertTrue(z3.is_true(z3.simplify(z3.And(ok, z3.Not(cut), result == expected))))

    def test_ir_archive_exact_bytes_and_repair(self):
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "ir"
            ir, _ = compile_ir("module Main where\nmain :: IO ()\nmain = printInt 7\n", name="Main")
            auditor = CoverageAuditor(ir_archive=path)
            checked = verify_ir_safety(ir, require_main=True)
            auditor.record_ir("a", ir, checked)
            archive = path / (checked["ir_sha256"] + ".ll")
            self.assertEqual(archive.read_bytes(), ir.encode())
            archive.write_bytes(b"damaged")
            auditor.record_ir("b", ir, checked)
            self.assertEqual(archive.read_bytes(), ir.encode())
            with self.assertRaises(Refused):
                auditor.record_ir("c", ir+"\n", checked)
            self.assertEqual(list(path.iterdir()), [archive])

    def test_wide_union_store_and_high_word_overwrite(self):
        ex = executor("""%Pair = type { i64, [2 x i64] }
define i128 @patch(i128 %n, i64 %hi) {
entry:
  %u = alloca %Pair
  %field = getelementptr inbounds %Pair, ptr %u, i32 0, i32 1
  store i128 %n, ptr %field, align 8
  %p = getelementptr inbounds %Pair, ptr %u, i32 0, i32 1, i32 1
  store i64 %hi, ptr %p
  %out = load i128, ptr %field, align 8
  ret i128 %out
}
""")
        n, hi = z3.BitVec("n", 128), z3.BitVec("hi", 64)
        ok, result, truncated, _ = ex.call("patch", [n, hi])
        ProofLedger().prove_valid("test", "wide_union_words", z3.And(
            ok, z3.Not(truncated), result == z3.Concat(hi, z3.Extract(63, 0, n))))

    def test_symbolic_slice_offset_flags_out_of_object_reads(self):
        ex = executor("""@.str1 = private unnamed_addr constant [2 x i8] c"XY"
define i8 @read(ptr %base, i64 %i) {
entry:
  %p = getelementptr inbounds i8, ptr %base, i64 %i
  %b = load i8, ptr %p
  ret i8 %b
}
""")
        i = z3.BitVec("offset", 64)
        base = ("ptr", "@.str1", ())
        ok, value, trunc, _ = ex.call("read", [base, i])
        ProofLedger().prove_valid("test", "byte_bounds", z3.And(
            ok, trunc == z3.Or(i < 0, i >= 2),
            z3.Implies(i == 0, value == ord("X")), z3.Implies(i == 1, value == ord("Y"))))
        with self.assertRaisesRegex(Refused, "truncation"):
            ex.call_checked("read", [base, i])

    def test_backedge_phi_assignments_are_simultaneous(self):
        ex = executor("""define i64 @swap(i64 %x, i64 %y) {
entry:
  br label %loop
loop:
  %a = phi i64 [ %x, %entry ], [ %b, %back ]
  %b = phi i64 [ %y, %entry ], [ %a, %back ]
  %first = phi i1 [ true, %entry ], [ false, %back ]
  br i1 %first, label %back, label %done
back:
  br label %loop
done:
  ret i64 %b
}
""")
        ok, answer, trunc, _ = ex.call("swap", [z3.BitVecVal(k, 64) for k in (17, 33)])
        self.assertTrue(z3.is_true(z3.simplify(z3.And(ok, answer == 17, z3.Not(trunc)))))

    def test_nested_truncation_not_masked_by_failure_to_return(self):
        for ty, call, ret in (("void", "call void @rec()", "ret void"),
                              ("i64", "%n = call i64 @rec()", "ret i64 %n")):
            with self.subTest(ty=ty):
                ex = executor(f"""define {ty} @rec() {{
entry:
  {call}
  {ret}
}}
""")
                with self.assertRaisesRegex(Refused, "truncation"):
                    ex.call_checked("rec", [])
                ok, _, trunc, _ = ex.call("rec", [])
                self.assertTrue(z3.is_false(z3.simplify(ok)))
                self.assertTrue(z3.is_true(z3.simplify(trunc)))

    def test_undefined_scalars_are_not_zero(self):
        for source in ("ret i64 undef", "ret i64 poison", "unreachable",
                       "%ptr = alloca i64\n  %x = load i64, ptr %ptr\n  ret i64 %x"):
            with self.subTest(source=source), self.assertRaises(Refused):
                executor("define i64 @f() {\nentry:\n  " + source + "\n}\n").call("f", [])

    def test_unwritten_aggregate_field_not_proven_zero(self):
        ex = executor("""%Pair = type { i64, i64 }
define i64 @f() {
entry:
  %a = insertvalue %Pair undef, i64 5, 0
  %b = extractvalue %Pair %a, 1
  ret i64 %b
}
""")
        _, v, _, _ = ex.call("f", [])
        with self.assertRaises(AssertionError):
            ProofLedger().prove_valid("test", "false_zero", v == 0)

    def test_nested_external_observation_has_caller_guard(self):
        ex = executor("""define void @f(i1 %run) {
entry:
  br i1 %run, label %do, label %done
do:
  call void @g()
  br label %done
done:
  ret void
}
define void @g() {
entry:
  call void @effect()
  ret void
}
""")
        def observe(args, mem, path):
            paths.append(path)
            return z3.BoolVal(True), None, mem
        paths = []
        ex.external_models["effect"] = observe
        run = z3.Bool("run")
        ex.call("f", [run])
        self.assertEqual(len(paths), 1)
        self.assertTrue(z3.is_true(z3.simplify(paths[0] == run)))

    def test_list_model_rejects_packed_and_cyclic_inputs(self):
        ex = executor("")
        model = list_operation(ex)
        node = ex._fresh_ptr()
        zero = z3.BitVecVal(0, 64)
        with self.assertRaises(Refused):
            model([(node, zero + 2), ("sizeof", "i64")], {}, True)
        with self.assertRaisesRegex(AssertionError, "cycle"):
            model([(node, zero), ("sizeof", "i64")], {node[1]: (zero, (node, zero))}, True)

    def test_guard_expansion_keeps_every_arm_and_counterexample(self):
        x, y = z3.BitVecs("split_input split_mult", 64)
        guards = (x <= 0, y <= 0, x == 0, x == 1, x == 2, x >= 0)
        left = z3.If(x <= 0, x + y, x * y)
        right = z3.If(z3.And(x == 2, y > 0), x * y + 1, left)
        original = left == right
        expanded = expand_guards(original, guards)
        solver = z3.SolverFor("QF_BV")
        solver.add(z3.Xor(original, expanded))
        self.assertEqual(solver.check(), z3.unsat)
        solver.reset()
        solver.add(z3.Not(expanded))
        self.assertEqual(solver.check(), z3.sat)
        self.assertEqual(solver.model()[x].as_long(), 2)
        self.assertTrue(z3.is_true(solver.model().eval(y > 0)))

    def test_noop_or_unexecuted_changes_are_not_tv(self):
        ir = "define i64 @f() {\nentry:\n  ret i64 0\n}\n"
        before = executor(ir)
        after = executor(ir + ir.replace("@f", "@unused"))
        for ex in (before, after):
            ex.call("f", [])
        with self.assertRaises(Refused):
            changed_functions(before, after)
        for fails, trunc in [(True, False), (False, True)]:
            result = (z3.BoolVal(not fails), z3.BitVecVal(0, 64), z3.BoolVal(trunc), {})
            self.assertTrue(z3.is_false(z3.simplify(compare_results(result, result))))


class Evidence(unittest.TestCase):
    def test_solver_context_isolation_and_lane_partition(self):
        # This exact formula timed out in an audit after other large suites
        # but completed in milliseconds when submitted independently.
        i, n = z3.Ints("st_i st_n")
        partition = z3.Implies(z3.And(0 <= i, i < n, n < 2**63), z3.And(
            8*(n/8) == 16*(n/16)+z3.If(n%16 < 8, 0, 8),
            z3.If(i < 16*(n/16), z3.And(16*(i/16)+15 < n, i%16%8 == i%8), i-16*(n/16) < 16)))
        ledger = ProofLedger()
        left, a, _, h1 = ledger._solve(z3.Not(partition))
        right, b, _, h2 = ledger._solve(z3.Not(partition))
        self.assertIsNot(left.ctx, right.ctx)
        self.assertIsNot(left.ctx, partition.ctx)
        self.assertEqual((a, b, h1), (z3.unsat, z3.unsat, h2))
        self.assertEqual(left.sexpr().count("(assert "), 1)
        x = z3.BitVec("original_witness", 64)
        model = ledger.prove_sat("test", "mutated", x == 23)
        self.assertEqual(model.eval(x).as_long(), 23)
        with self.assertRaisesRegex(AssertionError, "counterexample"):
            ledger.prove_valid("test", "non_theorem", x == 24)

    def test_native_clock_still_needs_codegen_evidence(self):
        from coverage_audit import FRONTEND_ONLY
        inactive = "readClockNs" if sys.platform == "win32" else "readUnixTicks100Ns"
        self.assertEqual({name for name in FRONTEND_ONLY if name.startswith("System.Time.")},
                         {"System.Time." + inactive})

    def test_callback_address_is_distinct_from_invoking_a_foreign_call(self):
        from source_evidence import binding_contract
        job = ("System.Trace", "job", "&fhs_trace_send")
        self.assertEqual(binding_contract(*job, "function-address", 0, {}), (0, 0))
        self.assertEqual(binding_contract("Network.Socket", "send", "send", "IO", 4,
                                          {b"send": 4}), (516, 516))
        for mode in ("missing", "non-IO", "IO"):
            with self.assertRaises(Refused):
                binding_contract(*job, mode, 0, {})
        with self.assertRaises(Refused):
            binding_contract("System.Trace", "job", "fhs_trace_send", "function-address", 0, {})
        with self.assertRaises(Refused):
            binding_contract("System.Trace", "job", "&other", "function-address", 0, {})

    def test_large_inventory_link_flags(self):
        from source_evidence import inventory_flags
        cutoff = 1 << 31
        self.assertEqual(inventory_flags("linux", "x86_64", cutoff - 1), [])
        self.assertEqual(inventory_flags("linux", "x86_64", cutoff), ["-mcmodel=medium", "-no-pie"])
        self.assertEqual(inventory_flags("linux", "aarch64", cutoff), [])
        self.assertIn("/STACK:268435456", inventory_flags("windows", "AMD64", cutoff))
        self.assertIn("-Wl,-stack_size,0x10000000", inventory_flags("darwin", "arm64", cutoff))
        with self.assertRaisesRegex(Refused, "Apple Silicon"):
            inventory_flags("darwin", "x86_64", cutoff)

    def test_whole_library_probe_region(self):
        from source_evidence import inventory_pool
        self.assertEqual(inventory_pool(), 3 * 1024**3)
        with mock.patch.object(Path, "read_text", return_value="main = return ()"):
            with self.assertRaises(Refused):
                inventory_pool()

    def test_kernel_ir_reproducible_in_fresh_directories(self):
        from verify_kernels import kernel_ir

        def capture():
            auditor = mock.Mock()
            list(kernel_ir(auditor))
            return {call.args[0]: call.args[1] for call in auditor.record_ir.call_args_list}

        first, second = capture(), capture()
        self.assertEqual(set(first), {"KernelTV-none", "KernelTV-all"})
        self.assertEqual(first, second)


    def test_smt_archive_and_formula_comparison(self):
        with tempfile.TemporaryDirectory() as tmp:
            archive = Path(tmp)
            def report(number, reverse):
                ledger = ProofLedger(archive=archive)
                x, y = z3.Bools("unwritten!" + str(number) + " flag")
                premise = z3.And(y, x) if reverse else z3.And(x, y)
                ledger.prove_valid("test", "same", z3.Implies(premise, y))
                return dict(proofs=[vars(ledger.records[0])], proof_summary=ledger.summary(),
                            audit={}, status="complete", filtered_suites=[], all_100_percent=True,
                            source_sha256={"fixture": "same"}, z3_version=z3.get_version_string())
            a, b = report(7, False), report(19, True)
            result = compare_formulas.compare_reports(a, b, archive)
            self.assertTrue(result["passed"])
            self.assertEqual(result["differences"][0]["renamed"], 1)
            self.assertEqual(result["differences"][0]["reordered"], ["and"])
            self.assertEqual(compare_formulas.compare_reports(a, a, archive)["identical"], 1)
            digest = a["proofs"][0]["smt_sha256"]
            (archive / (digest + ".smt2")).write_bytes(b"(assert false)")
            with self.assertRaisesRegex(ValueError, "corrupt"):
                compare_formulas.compare_reports(a, b, archive)

    def test_xor_alone_cannot_certify_a_different_unsat_obligation(self):
        ans = compare_formulas.compare("(assert false)", "(assert (not true))")
        self.assertEqual(ans["xor"], "unsat")
        self.assertFalse(ans["same_structure"])
        ans = compare_formulas.compare("(assert (bvult #x01 #x02))", "(assert (bvult #x02 #x01))")
        self.assertEqual(ans["xor"], "sat")
        self.assertFalse(ans["same_structure"])
        with self.assertRaisesRegex(ValueError, "one submitted"):
            compare_formulas.compare("(assert false)", "(assert false)(assert true)")

    def test_version_is_consistent_across_host_tools_and_seed(self):
        import gzip
        source = (ROOT / "src/Fhs/Version.hs").read_text()
        version = re.search(r'^fastHsVersion = "([^"]+)"$', source, re.M)[1]
        for tool in ("fhs", "fhsi", "fhsfmt", "fhsls"):
            for flag in ("--version", "-V"):
                with self.subTest(tool=tool, flag=flag):
                    text = subprocess.check_output([ROOT / "bin" / (tool + EXT), flag],
                                                   text=True, timeout=10)
                    self.assertEqual(text.split()[:2], [tool, version])
        with gzip.open(ROOT / "bootstrap/fhs.ll.gz", "rt") as seed:
            self.assertTrue(seed.readline().startswith(f"; Generated by FastHs v{version} "))
        for level in ("-O0", "-O2"):
            with self.subTest(emitted_ir=level):
                ir, _ = compile_ir("main :: IO ()\nmain = printInt 0\n", flags=(level,))
                self.assertEqual(ir.partition("\n")[0].split(" (", 1)[0],
                                 f"; Generated by FastHs v{version}")
        hashes = run_all.source_hashes()
        self.assertIn("src/Fhs/Version.hs", hashes)
        self.assertFalse(any("\\" in name for name in hashes))
        self.assertEqual(hashes["bootstrap/fhs.ll.gz"],
                         hashlib.sha256((ROOT / "bootstrap/fhs.ll.gz").read_bytes()).hexdigest())

    def test_generated_probe_hash_excludes_random_directory(self):
        source = """module Probe where
pick :: Maybe Int -> Int
pick m = case m of
  Nothing -> 3
  Just i -> i
main :: IO ()
main = printInt (pick (Just 7))
"""
        left, _ = compile_ir(source, name="Probe")
        right, _ = compile_ir(source, name="Probe")
        self.assertIn("Probe.hs:", left)
        self.assertNotIn("fhs-z3-", left)
        self.assertEqual(left, right)

    def test_independent_llvm_verifier_rejects_unknown_values(self):
        with self.assertRaisesRegex(Refused, "LLVM verification failed"):
            llvm_verify("define i64 @f() { ret i64 %missing }")

    def test_stale_ir_and_duplicate_labels(self):
        ir, _ = compile_ir("module Test where\nmain :: IO ()\nmain = printInt 1\n", name="Test")
        evidence = verify_ir_safety(ir, require_main=True)
        a = CoverageAuditor()
        with self.assertRaises(Refused):
            a.record_ir("stale", ir + "\n", evidence)
        a.record_ir("clean", ir, evidence)
        with self.assertRaises(Refused):
            a.record_ir("clean", ir, evidence)

    def test_prefix_match_and_untyped_definition_do_not_count(self):
        a = CoverageAuditor()
        a.inventory["compiler"]["modules"] = [dict(module="Test", defs=["decl", "extra"], is_reexport_only=False)]
        a.symbols["Test_declInScope"] = "host"
        a.symbols["Test_extra"] = "host"
        a.typed_defs["Test", "decl"] = {"linux": "core"}
        result = a._group("compiler", {})
        self.assertEqual(result["missing_defs"], {"Test": ["decl", "extra"]})
        self.assertEqual(result["defs_covered"], 0)

    def test_ledger_hashes_the_submitted_formula_before_solving(self):
        row, a, b = z3.BitVecs("submitted_row cap_a cap_b", 9)
        theorem = ((row & (a & b)) == row) == z3.And((row & a) == row, (row & b) == row)
        reference = z3.SolverFor("QF_BV")
        reference.add(z3.Not(theorem))
        expected = hashlib.sha256(reference.sexpr().encode()).hexdigest()
        ledger = ProofLedger()
        for name in ("first", "second"):
            ledger.prove_valid("Fhs.Effects", name, theorem)
        self.assertEqual([r.smt_sha256 for r in ledger.records], [expected, expected])
        ledger.prove_sat("control", "different", z3.Not((row & a) == row))
        self.assertNotEqual(ledger.records[-1].smt_sha256, expected)

    def test_effect_queries_need_the_right_module_and_unsat(self):
        ledger = ProofLedger()
        name = "effect_compiled_no_io_narrowing"
        ledger.prove_valid("Wrong", name, z3.BoolVal(True))
        ledger.prove_sat("Fhs.Effects", name, z3.Bool("possible"))
        a = CoverageAuditor(ledger)
        before = a.audit()["effects"]
        self.assertIn(("Fhs.Effects", name), before["missing"])
        self.assertEqual(before["proven"], 0)
        ledger.prove_valid("Fhs.Effects", name, z3.BoolVal(True))
        after = a.audit()["effects"]
        self.assertEqual(after["proven"], 1)
        self.assertGreater(len(after["missing"]), 0)
        self.assertFalse(a.audit()["all_100_percent"])

    def test_index_gate_needs_both_erasure_checks_and_unsat(self):
        ledger = ProofLedger()
        name = "index_erased_llvm_all"
        ledger.prove_sat("Main", name, z3.Bool("possible"), kind="translation_validation")
        ledger.prove_valid("Main", name, z3.BoolVal(True), kind="unbounded")
        a = CoverageAuditor(ledger)
        self.assertEqual(a.audit()["dependent_types"]["proven"], 0)
        ledger.prove_valid("Main", name, z3.BoolVal(True), kind="translation_validation")
        after = a.audit()["dependent_types"]
        self.assertEqual(after["proven"], 1)
        self.assertIn(("Main", "index_erased_llvm_none", "translation_validation"), after["missing"])
        for level in ("O0", "O2"):
            self.assertIn(("Main", "index_bare_llvm_" + level, "translation_validation"), after["missing"])
        self.assertFalse(a.audit()["all_100_percent"])

    def test_data_index_gate_rejects_different_ir(self):
        from verify_dependent import same_index_ir
        ledger = ProofLedger()
        with self.assertRaisesRegex(Refused, "dependent erasure changed LLVM IR"):
            same_index_ir(ledger, CoverageAuditor(ledger), "Frames", "index_bare_llvm_O2",
                          "ret i64 1", "ret i64 0", "different constants")
        self.assertFalse(ledger.records)

    def test_static_io_trace_detects_a_reordered_sequence(self):
        from verify_static import sequence_trace
        src = ("module Main where\nmain :: IO ()\nmain = withRegion 65536 $ do\n"
               "  printInt 2\n  printInt 1\n")
        ir, _ = compile_ir(src, name="Main")
        self.assertTrue(z3.is_false(z3.simplify(sequence_trace(ir, 2))))
        with self.assertRaisesRegex(Refused, "wrong number of IO events"):
            sequence_trace(ir, 3)

    def test_static_gate_needs_recursion_and_each_translation(self):
        ledger = ProofLedger()
        audit = CoverageAuditor(ledger)
        for mod, prop, kind in (("Fhs.Static", "static_affine_step", "inductive"),
                                ("Fhs.Spec", "static_io_trace_O2", "translation_validation"),
                                ("Main", "static_erasure_O0", "translation_validation")):
            ledger.prove_valid(mod, prop, z3.BoolVal(True), kind="bounded")
            self.assertIn((mod, prop, kind), audit.audit()["dependent_types"]["missing"])
            ledger.prove_valid(mod, prop, z3.BoolVal(True), kind=kind)
            self.assertNotIn((mod, prop, kind), audit.audit()["dependent_types"]["missing"])

    def test_index_bounds_needs_soundness_and_each_llvm_configuration(self):
        ledger = ProofLedger()
        auditor = CoverageAuditor(ledger)
        ledger.prove_valid("Fhs.MirBounds", "index_packed_contract", z3.BoolVal(True))
        for name in ("bounds", "all", "default"):
            prop = "TV_bounds_index_" + name
            ledger.prove_valid("Fhs.MirBounds", prop, z3.BoolVal(True))
            obligation = ("Fhs.MirBounds", prop, "translation_validation")
            self.assertIn(obligation, auditor.audit()["dependent_types"]["missing"])
            ledger.prove_valid("Fhs.MirBounds", prop, z3.BoolVal(True), kind="translation_validation")
            self.assertNotIn(obligation, auditor.audit()["dependent_types"]["missing"])

    def test_views_require_every_mode_and_the_soundness_lemmas(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        for name in ("slice", "matrix", "fold", "sum", "adjacent", "matmul", "over", "mix", "spmv",
                     "minimum", "maximum", "chain", "prefix", "native", "fast",
                     "interleaved", "shared", "branch", "xor", "or", "and", "bit_segments",
                     "join_hull", "join_switch", "join_checked", "join_partial"):
            for mode in ("bounds", "all", "default"):
                self.assertIn(("Fhs.MirBounds", f"TV_bounds_{name}_{mode}", "translation_validation"),
                              DEPENDENT_PROPERTIES)
        for name in ("index_slice_guard", "index_matrix_guard", "index_fold_address"):
            self.assertIn(("Fhs.MirBounds", name, "unbounded"), DEPENDENT_PROPERTIES)
        self.assertIn(("Fhs.MirBounds", "index_fold_step", "inductive"), DEPENDENT_PROPERTIES)

    def test_affine_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_zip import zip_kernel

        src = (ROOT / "tests/ok/dependent_affine_views.hs").read_text()
        ir, _ = compile_ir(src, name="Main", flags=("-O0", "--mir-passes=affine"))
        for fn in ("blend", "wedge"):
            self.assertIn(("Fhs.MirAlgebra", f"TV_zip_{fn}_affine", "translation_validation"),
                          DEPENDENT_PROPERTIES)
        # Replace a subtraction with addition, preserving every address and guard.
        broken, count = re.subn(r"(@fast_rt_try_affine_int\([^\n]*, i64 )2\)", r"\g<1>1)", ir)
        self.assertEqual(count, 1)
        solver = z3.Solver()
        solver.set(timeout=5000)
        solver.add(z3.Not(zip_kernel(broken, True, True)["blend"]))
        self.assertEqual(solver.check(), z3.sat)

    def test_zip_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_zip import zip_kernel

        source = (ROOT / "tests/ok/dependent_zip.hs").read_text()
        ir, _ = compile_ir(source, name="Main", flags=("-O0", "--mir-passes=affine"))
        for name in ("plus", "combine", "copy", "triangle", "prefix"):
            self.assertIn(("Fhs.MirAlgebra", f"TV_zip_{name}_affine", "translation_validation"),
                          DEPENDENT_PROPERTIES)
        # Keep all addresses and dispatch guards intact, replace addition with XOR.
        broken, count = re.subn(r"(@fast_rt_try_zip_int\([^\n]*, i64 )1\)", r"\g<1>3)", ir)
        self.assertEqual(count, 1)
        solver = z3.Solver()
        solver.set(timeout=5000)
        solver.add(z3.Not(zip_kernel(broken, True)["plus"]))
        self.assertEqual(solver.check(), z3.sat)

    def test_memory_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_dependent_kernels import memory_kernel

        source = (ROOT / "tests/ok/dependent_memory.hs").read_text()
        ir, _ = compile_ir(source, name="Main", flags=("-O0", "--mir-passes=affine"))
        for name in ("sweep", "cube", "tensor", "transposeCopy", "overlap", "neighbor"):
            self.assertIn(("Fhs.MirAlgebra", f"TV_memory_{name}_affine", "translation_validation"),
                          DEPENDENT_PROPERTIES)
        # A valid pointer and the correct number of writes alone are
        # insufficient. Corrupt just the value of each optimized store.
        broken, count = re.subn(r"(@fh_packed_at\(%fast.list [^\n]*\n  store i64 )%t\d+(, ptr %t\d+\n  store %fast.list)",
                                r"\g<1>0\2", ir)
        self.assertEqual(count, 4)
        claims = memory_kernel(broken, True)
        for name in ("sweep", "cube", "tensor", "transposeCopy"):
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claims[name]))
            self.assertEqual(solver.check(), z3.sat)

    def test_rectangle_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_dependent_kernels import rectangle

        source = (ROOT / "tests/ok/dependent_tiles.hs").read_text()
        ir, _ = compile_ir(source, name="Main", flags=("-O0", "--mir-passes=affine"))
        for width, name, opcode in ((4, "grid", "add"), (2, "backwards", "sub")):
            self.assertIn(("Fhs.MirAlgebra", f"TV_rectangle_{name}_affine", "translation_validation"),
                          DEPENDENT_PROPERTIES)
            body = re.search(r"^define internal fastcc i64 @\w+_tile" + str(width) +
                             r"\(.*?^}", ir, re.M | re.S)[0]
            broken, count = re.subn(r"(" + opcode + r" i64 %p_arg_\d+, )1\b", r"\g<1>0", body, count=1)
            self.assertEqual(count, 1)
            claim = rectangle(ir.replace(body, broken), True)[name]
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_reduction_flow_mutations(self):
        from verify_dependent_kernels import extremum, flow, joined

        def fixture(name):
            source = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
            return compile_ir(source, name="Main", flags=("-O0", "--mir-passes=bounds"))[0]

        def corrupt(ir, name, pattern, new):
            body = re.search(r"^define internal fastcc [^\n]*_" + name + r"\(.*?^}", ir, re.M | re.S)[0]
            broken, count = re.subn(pattern, new, body, count=1)
            self.assertEqual(count, 1)
            self.assertNotEqual(body, broken)
            return ir.replace(body, broken)

        paths, bits, branches = fixture("flow"), fixture("bits"), fixture("join")
        claims = [
            joined(corrupt(branches, "Main_joined", "add i64 4,", "add i64 5,"), True)[0],
            joined(corrupt(branches, "Main_switched", "i64 1, label", "i64 2, label"), True)[1],
            joined(corrupt(branches, "Main_checked", r"sub i64 (%\w+), 4", r"sub i64 \1, 3"), True)[2],
            flow(corrupt(paths, "Main_mix", "i64 2, i64 7", "i64 2, i64 6"), True)[0],
            flow(corrupt(paths, "Main_shared", "mul i64", "add i64"), True)[1],
            flow(corrupt(paths, "Main_choose", r"ret i64 %t\d+", "ret i64 0"), True)[2],
            flow(corrupt(bits, "Main_segments", r"i64 3\)", "i64 4)"), True, bits=True)[0],
            extremum(corrupt(bits, "Data_Sized_andInt", r"i64 5\)", "i64 3)"), True, 5),
        ]
        for claim in claims:
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_series_and_kernel_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_dependent_kernels import extremum, matrix, reduction
        for name in ("series_successor", "series_square", "series_composition", "offset_descent"):
            self.assertIn(("Fhs.Static", name, "inductive"), DEPENDENT_PROPERTIES)

        def fixture(name, mode="bounds"):
            source = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
            return compile_ir(source, name="Main", flags=("-O0", "--mir-passes=" + mode))[0]

        def corrupt(ir, name, old, new):
            body = re.search(r"^define internal fastcc [^\n]*_" + name + r"\(.*?^}", ir, re.M | re.S)[0]
            self.assertEqual(body.count(old), 1)
            return ir.replace(body, body.replace(old, new))

        modes, chains = fixture("modes"), fixture("chains")
        minimum = corrupt(fixture("extrema"), "Data_Sized_minimumInt", ", i64 1)", ", i64 2)")
        scalar = fixture("extrema", "none")
        callbacks = [b for b in re.findall(r"^define internal fastcc i64 @fh\d+_lam\d+\(.*?^}",
                                          scalar, re.M | re.S) if "icmp sgt i64" in b]
        self.assertEqual(len(callbacks), 1)
        wrong_order = scalar.replace(callbacks[0], callbacks[0].replace("icmp sgt i64", "icmp slt i64"))
        short = corrupt(chains, "Main_left", "i64 1, i64 257", "i64 1, i64 256")
        subtract = corrupt(chains, "Main_prefix", "add i64", "sub i64")
        fused = corrupt(modes, "Data_Matrix_Sized_tryMulNative", ", i64 1,", ", i64 2,")
        exact = corrupt(modes, "Data_Matrix_Sized_tryMulFast", ", i64 2,", ", i64 0,")
        for claim in (extremum(minimum, True, 1), extremum(wrong_order, False, 2),
                      reduction(short, True, chains=True)[0], reduction(subtract, True, chains=True)[1],
                      matrix(fused, True, 1), matrix(exact, True, 2)):
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_shape_translations_detect_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_shape_evidence import media, projections, sparse

        for mode in ("none", "bounds", "all", "default"):
            self.assertIn(("Fhs.Dependent", f"shape_projections_{mode}", "translation_validation"),
                          DEPENDENT_PROPERTIES)

        def fixture(name):
            text = (ROOT / f"tests/ok/dependent_{name}.hs").read_text()
            return compile_ir(text, name="Main", flags=("-O0", "--mir-passes=bounds"))[0]

        def corrupt(ir, function, old, new):
            body = re.search(r"^define internal fastcc [^\n]*_" + function + r"\(.*?^}", ir, re.M | re.S)[0]
            self.assertEqual(body.count(old), 1)
            return ir.replace(body, body.replace(old, new))

        ir = fixture("shaped")
        over = corrupt(ir, "Data_Media_Sized_over", ", i64 3, ptr", ", i64 1, ptr")
        mix = corrupt(ir, "Data_Media_Sized_mix", ", i64 1, ptr", ", i64 3, ptr")
        raw = corrupt(ir, "Numeric_Sparse_multiplyVector", "icmp ne i64", "icmp eq i64")
        result = corrupt(ir, "Data_Sized_eqSize", "icmp eq i64", "icmp ne i64")
        shape = corrupt(fixture("dimensions"), "Data_Matrix_columns", "i32 0, i32 1", "i32 0, i32 0")
        for claim in (media(over, True, "over"), media(mix, True, "mix"), sparse(raw, True),
                      sparse(result, True), projections(shape, True)):
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_checked_kernel_translations_detect_mutations(self):
        from coverage_audit import DEPENDENT_PROPERTIES
        from verify_dependent_kernels import reduction, matrix
        for name, kind in (("checked_sum_lanes", "inductive"), ("checked_reverse_span", "inductive"),
                           ("checked_matrix_contract", "unbounded"), ("checked_adjacent_partition", "unbounded")):
            self.assertIn(("Fhs.MirBounds", name, kind), DEPENDENT_PROPERTIES)

        def corrupt(src, function, old, new):
            text = (ROOT / f"tests/ok/dependent_{src}.hs").read_text()
            ir, _ = compile_ir(text, name="Main", flags=("-O0", "--mir-passes=bounds"))
            body = re.search(r"^define internal fastcc [^\n]*_" + function + r"\(.*?^}", ir, re.M | re.S)[0]
            self.assertEqual(body.count(old), 1)
            return ir.replace(body, body.replace(old, new))

        op = corrupt("reductions", "Data_Sized_sumInt", ", i64 0)", ", i64 1)")
        gap = corrupt("reductions", "Main_adjacent", "i64 1, i64 257", "i64 1, i64 256")
        mode = corrupt("matmul", "Data_Matrix_Sized_tryMul", ", i64 0,", ", i64 2,")
        for claim in (reduction(op, True)[0], reduction(gap, True)[1], matrix(mode, True)):
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_view_translations_detect_wrong_slice_matrix_and_fold(self):
        from verify_indexed_views import views, fold
        source = (ROOT / "tests/ok/dependent_views.hs").read_text()
        ir, _ = compile_ir(source, name="Main", flags=("-O0", "--mir-passes=bounds"))

        def corrupt(pattern, old, new):
            body = re.search(pattern, ir, re.M | re.S)[0]
            changed, count = re.subn(old, new, body, count=1)
            self.assertEqual(count, 1)
            self.assertNotEqual(body, changed)
            return ir.replace(body, changed)

        sliced = corrupt(r"^define internal fastcc %fast.list @fh\d+_Data_Sized_slice\(.*?^}",
                         r"(@fh_list_slice\(%fast.list %\w+, i64 )(%\w+), i64 (%\w+)", r"\1\3, i64 \2")
        matrix = corrupt(r"^define internal fastcc double @fh\d+_Data_Matrix_Sized_at\(.*?^}",
                         r"(mul i64 %\w+, )8", r"\g<1>4")
        loop = corrupt(r"^define internal fastcc i64 @fh\d+_go_\d+\(%fast.list %\w+, %fast.list [^\n]*\n.*?^}",
                       r"(add i64 %\w+, )1\n", r"\g<1>2\n")
        for claim in (views(sliced, True)[0], views(matrix, True)[1], fold(loop, True)):
            solver = z3.Solver()
            solver.set(timeout=5000)
            solver.add(z3.Not(claim))
            self.assertEqual(solver.check(), z3.sat)

    def test_index_translation_rejects_changes_to_the_ordinary_read(self):
        from verify_dependent import projected_load
        ir, _ = compile_ir((ROOT / "tests/ok/dependent_linear.hs").read_text(),
                           name="Main", flags=("-O0", "--mir-passes=bounds"))
        span, i = z3.BitVecs("view index", 64)
        projected_load(ir, True, span, i)
        altered = ir.replace("call ptr @fh_packed_at(", "call ptr @fh_packed_known(")
        with self.assertRaisesRegex(Refused, "ordinary vector access lost its trap"):
            projected_load(altered, True, span, i)
        with self.assertRaisesRegex(Refused, "unknown guard"):
            projected_load(ir.replace("label %read, label %trap", "label %trap, label %read"),
                           True, span, i)

    def test_recursion_requires_actual_translation_obligations(self):
        ledger = ProofLedger()
        name = "recursion_ir_O0"
        ledger.prove_valid("Fhs.LLVM", name, z3.BoolVal(True), kind="unbounded")
        ledger.prove_sat("Fhs.LLVM", name, z3.Bool("possible"), kind="translation_validation")
        a = CoverageAuditor(ledger)
        self.assertEqual(a.audit()["native_recursion"]["proven"], 0)
        ledger.prove_valid("Fhs.LLVM", name, z3.BoolVal(True), kind="translation_validation")
        after = a.audit()["native_recursion"]
        self.assertEqual((after["required"], after["proven"]), (7, 1))
        self.assertIn(("Fhs.LLVM", "recursion_ir_O2", "translation_validation"), after["missing"])
        self.assertFalse(a.audit()["all_100_percent"])

    def test_kuda_requires_all_dispatch_and_budget_obligations(self):
        import verify_kuda
        ledger = ProofLedger()
        a = CoverageAuditor(ledger)
        ledger.prove_valid(verify_kuda.MODULE, "kuda_dispatch_edges", z3.BoolVal(True), kind="unbounded")
        self.assertEqual(a.audit()["kuda_native_stack"]["proven"], 0)
        verify_kuda.run_all(ledger)
        self.assertEqual(a.audit()["kuda_native_stack"], {"required": 22, "proven": 22, "missing": []})
        for control in ("kuda_removed_event_wait", "kuda_micro_missing_tail_guard",
                        "kuda_relative_only_counterexample", "kuda_old_signed_stride",
                        "kuda_reduction_wrong_shift", "kuda_reduction_missing_entry"):
            self.assertIn((control, "sat"), {(r.property, r.result) for r in ledger.records})
        self.assertIn(("kuda_short_stripe_collision", "sat"),
                      {(r.property, r.result) for r in ledger.records})
        dropped = {"kuda_shared_panel_unique_writer", "kuda_reduction_epochs", "kuda_edge_panel_slots"}
        ledger.records[:] = [r for r in ledger.records if r.property not in dropped]
        self.assertEqual(a.audit()["kuda_native_stack"]["missing"],
                         [(verify_kuda.MODULE, prop, "unbounded") for prop in sorted(dropped)])
        # Dropping only the simulator path must produce a witness.
        wrong = verify_kuda.relation({"site": {"gpu"}}, {"site": {"gpu", "cpu"}})
        s = z3.Solver()
        s.add(z3.Not(wrong))
        self.assertEqual(s.check(), z3.sat)

    def test_resource_contracts_require_correct_solver_polarity(self):
        from coverage_audit import RESOURCE_PROPERTIES
        ledger = ProofLedger()
        auditor = CoverageAuditor(ledger)
        self.assertEqual(auditor.audit()["resource_contracts"]["proven"], 0)
        for module, name, kind in sorted(RESOURCE_PROPERTIES):
            if kind == "negative_mutant":
                ledger.prove_sat(module, name, z3.BoolVal(True))
            else:
                ledger.prove_valid(module, name, z3.BoolVal(True), kind=kind)
        self.assertEqual(auditor.audit()["resource_contracts"], {"required": 7, "proven": 7, "missing": []})
        for record in ledger.records:
            record.result = "sat" if record.result == "unsat" else "unsat"
        self.assertEqual(set(auditor.audit()["resource_contracts"]["missing"]), RESOURCE_PROPERTIES)

    def test_optimization_controls_require_a_witness(self):
        from coverage_audit import LOOP_PROPERTIES
        ledger = ProofLedger()
        a = CoverageAuditor(ledger)
        for module, name, kind in sorted(LOOP_PROPERTIES):
            if kind == "negative_mutant":
                ledger.prove_sat(module, name, z3.BoolVal(True))
            else:
                ledger.prove_valid(module, name, z3.BoolVal(True), kind=kind)
        self.assertEqual(a.audit()["loop_optimizations"], {"required": 143, "proven": 143, "missing": []})
        damaged = {"stream_llvm_add_mutant", "panel_tv_exact", "cycle_tv_wrap", "cycle_llvm_mutant",
                   "partition_progress", "partition_tv_short", "strip_tv_overlap", "strip_llvm_mutant",
                   "fp_index_tv_wide", "fp_index_conversion_32", "pipeline_tv_alias_observe",
                   "paired_fold_right", "pipeline_tv_reverse", "pipeline_llvm_mutant", "splitfp_progress",
                   "splitfp_tv_single_tail3", "splitfp_tv_series_low", "splitfp_llvm_mutant",
                   "borrow_last_use", "borrow_tv_live", "borrow_forward", "borrow_initialized",
                   "borrow_live_slot_mutant", "lanes_tv_high", "lanes_tv_streaming",
                   "lanes_range_8", "lanes_forward_address", "lanes_llvm_mutant"}
        for record in ledger.records:
            if record.property in damaged:
                record.result = "sat" if record.result == "unsat" else "unsat"
        self.assertEqual({p[1] for p in a.audit()["loop_optimizations"]["missing"]}, damaged)

    def test_guarded_prefix_without_signature_enters_the_denominator(self):
        from inventory import parse_hs_module
        websocket = parse_hs_module(ROOT / "lib/Network/WebSocket.hs", "library")
        self.assertEqual(websocket.defs.count("validate"), 1)
        prelude = parse_hs_module(ROOT / "lib/FastPrelude.hs", "library")
        for op, left_operand in [("(^)", "x0"), ("(!!)", "xs")]:
            self.assertIn(op, prelude.defs)
            self.assertNotIn(left_operand, prelude.defs)

    def test_multiline_foreign_and_pass_inventory(self):
        a = CoverageAuditor()
        f = next(m for m in a.inventory["library"]["modules"] if m["module"] == "Foreign.ForeignPtr")
        self.assertTrue({"callFinalizer1", "callFinalizerEnv"} <= set(f["foreign_imports"]))
        with self.assertRaises(Refused):
            parse_inventory("\t".join(["passes", *MIR_PASSES[:-1]]), "Main", "linux", a)

    def test_unrelated_controls_and_unregistered_solver_record(self):
        ledger = ProofLedger()
        ledger.prove_sat("fake", "TV_bad_sat", z3.Bool("flag"))
        a = CoverageAuditor(ProofLedger())
        with self.assertRaises(Refused):
            a.record_solver_mutants("MirPass_TV_controls", ledger.records)
        with self.assertRaises(Refused):
            a.record_mutants("missing", 4, 4, ["one"])
        with self.assertRaises(Refused):
            a.record_mutants("inflated", 1, 2)
        self.assertFalse(a.audit()["all_100_percent"])

    def test_sources_changing_mid_run_invalidate_results(self):
        with mock.patch.object(run_all, "source_hashes", side_effect=[{"file": "old"}, {"file": "new"}]):
            with self.assertRaisesRegex(Refused, "changed during"):
                run_all.run_verification({"none"}, quiet=True)

    def test_incomplete_and_failed_runs_replace_previous_success(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "audit.json"
            args = ["--audit", "--quiet", "--report", str(out)]
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(run_all.main([*args, "--suite", "none"]), 1)
            self.assertFalse(json.loads(out.read_text())["all_100_percent"])
            out.write_text('{"all_100_percent":true}')
            with mock.patch.object(run_all, "run_verification", side_effect=RuntimeError("refused")):
                with self.assertRaises(RuntimeError):
                    run_all.main(args)
            report = json.loads(out.read_text())
            self.assertEqual(report["status"], "failed")
            self.assertFalse(report["all_100_percent"])


class PackedProductEvidence(unittest.TestCase):
    def test_rejects_tag_and_pullback_mutations(self):
        source = (ROOT / "lib/Numeric/Reverse.hs").read_text()
        check = run_all.verify_studio.check_packed_layout
        check(source)
        for original, mutant in (
            ("then emit 7 j k", "then emit 6 j k"),
            ("then emit 6 j k", "then emit 8 j k"),
            ("andI (primPackedAt ops j) 7 == 1", "andI (primPackedAt ops k) 7 == 1"),
            ("|| tag == 6 ", ""),
            ("6 -> at j*at k", "6 -> at k*at k"),
            ("((primPackedAt adj j+v)+v)", "(primPackedAt adj j+v)"),
            ("6 -> back buf prev (add adj k", "6 -> back buf prev (add adj j"),
        ):
            with self.subTest(original=original):
                self.assertEqual(source.count(original), 1)
                with self.assertRaises(Refused):
                    check(source.replace(original, mutant))


if __name__ == "__main__":
    unittest.main()
