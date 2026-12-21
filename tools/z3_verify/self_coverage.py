#!/usr/bin/env python3
"""Verifier self-coverage & unit-test auditor for `tools/z3_verify/` and `tools/verify/`.

Uses Python's standard `sys.settrace` + `ast` / `dis` executable-line detection
(no third-party `coverage` package needed) to measure observed parent-process line
coverage of the Z3 verification engine while executing:
  1. The full FastHs verification suite (`run_all.run_verification`)
  2. Targeted edge-case / fail-closed unit tests covering error, refusal, and
     boundary branches across `inventory`, `compiler_bridge`, `ir_safety`,
     `symexec`, `coverage_audit`, and `run_all`.

Writes a machine-readable JSON report to `build/z3-goal/self_coverage.json`.
"""

import ast
import contextlib
import dis
import io
import json
from pathlib import Path
import sys
import tempfile
import types

ROOT = Path(__file__).resolve().parents[2]
for p in (
    str(ROOT / "tools" / "z3_verify"),
    str(ROOT / "tools" / "verify"),
    str(ROOT / "build" / "verify-python"),
):
    if p not in sys.path:
        sys.path.insert(0, p)


def executable_lines(py_path: Path) -> set[int]:
    """Collect all executable bytecode line numbers in a Python module (excluding `if __name__ == '__main__'`)."""
    src = py_path.read_text(encoding="utf-8")
    tree = ast.parse(src, filename=str(py_path))
    main_guard_lines: set[int] = set()
    for node in tree.body:
        if isinstance(node, ast.If):
            test_src = ast.unparse(node.test)
            if "__name__" in test_src and "__main__" in test_src:
                for ln in range(node.lineno, (node.end_lineno or node.lineno) + 1):
                    main_guard_lines.add(ln)
    code = compile(tree, str(py_path), "exec")
    lines: set[int] = set()

    def walk_code(co: types.CodeType):
        for _, ln in dis.findlinestarts(co):
            if ln and ln not in main_guard_lines:
                lines.add(ln)
        for const in co.co_consts:
            if isinstance(const, types.CodeType):
                walk_code(const)

    walk_code(code)
    return lines


def _run_verifier_unit_tests():
    """Exercise fail-closed error, refusal, and edge-case paths in `tools/z3_verify/`."""
    import z3
    import compiler_bridge
    import coverage_audit
    import inventory
    import ir_safety
    import run_all
    from proof import Refused
    import symexec

    # 1. inventory edge cases & main helper
    inv = inventory.scan_workspace()
    assert inv["compiler"]["module_count"] == 40
    modules = {item["module"] for item in inv["compiler"]["modules"]}
    assert {"Fhs.Effects", "Fhs.EffectPrim", "Fhs.EffectLib", "Fhs.Dependent", "Fhs.Static"} <= modules
    assert inv["library"]["module_count"] == 242
    library = {item["module"] for item in inv["library"]["modules"]}
    assert {"Statistics.Batch", "Statistics.Sample", "Statistics.Distribution",
            "Statistics.Exact", "Statistics.Inference", "Graphics.Statistics",
            "Statistics.GLM", "Statistics.CRAN"} <= library
    assert {"Data.Sized", "Data.Matrix", "Math.Combinatorics", "Numeric.LinearAlgebra", "Finance.Options"} <= library
    assert {"Numeric.AutoDiff", "Numeric.Quadrature", "Numeric.Sparse", "Numeric.SVD",
            "Numeric.Precision", "Finance.Rebalance", "Finance.Exotic", "Finance.YieldCurve"} <= library
    assert {"Numeric.Reverse", "Graphics.ThreeD", "Graphics.Image", "Media.PNG",
            "Data.Media", "Audio.Signal", "Numeric.Factorization", "Data.Tensor"} <= library
    assert {"Data.Media.Buffer", "Numeric.Schur", "Data.Matrix.Sized", "Numeric.Sparse.Sized", "Data.Media.Sized"} <= library
    help_text = io.StringIO()
    with contextlib.redirect_stdout(help_text):
        try:
            run_all.main(["--help"])
        except SystemExit as exc:
            assert exc.code == 0
    assert "100.0% coverage" in help_text.getvalue()
    assert len(inv["runtime"]["core_files"]) == 16
    assert {"rt/linear.inc", "rt/simd.inc", "rt/media.inc", "rt/columns.inc"} <= set(inv["runtime"]["core_files"])

    # 2. compiler_bridge failure path & dump_mir path
    try:
        compiler_bridge.compile_ir("module Bad where\nmain = undefined_var_xyz", name="BadUnit")
        raise AssertionError("expected compile_ir to fail on undefined variable")
    except RuntimeError:
        pass
    ir_mir, mir_txt = compiler_bridge.compile_ir(
        "module MirDumpUnit where\nimport FastPrelude\nmain :: IO ()\nmain = printInt 1\n",
        name="MirDumpUnit",
        dump_mir=True,
    )
    assert "define" in ir_mir and len(mir_txt) > 0
    with tempfile.TemporaryDirectory(prefix="fhs-cov-") as td:
        p_ok = Path(td) / "OkFile.hs"
        p_ok.write_text("module OkFile where\nimport FastPrelude\nmain :: IO ()\nmain = printInt 7\n", encoding="utf-8")
        ir_f, _ = compiler_bridge.compile_file_ir(p_ok, flags=("-O0",))
        assert "define" in ir_f
        p_bad = Path(td) / "BadFile.hs"
        p_bad.write_text("module BadFile where\nmain = nope_xyz\n", encoding="utf-8")
        try:
            compiler_bridge.compile_file_ir(p_bad)
            raise AssertionError("expected compile_file_ir failure")
        except RuntimeError:
            pass

    # 3. symexec fail-closed / edge / full-opcode paths
    led = symexec.ProofLedger(timeout_ms=2000)
    x = z3.BitVec("ut_x", 64)
    try:
        led.prove_valid("ut", "false_thm", x == x + 1)
        raise AssertionError("prove_valid should have failed on false theorem")
    except AssertionError:
        pass
    try:
        led.prove_sat("ut", "unsat_mut", x != x)
        raise AssertionError("prove_sat should have failed on unsat formula")
    except AssertionError:
        pass
    assert led.summary()["failed"] == 2

    # Float constant parsing (decimal + 0x IEEE hex)
    f_dec = symexec.fp_from_llvm_const("double", "1.500000e+00")
    f_hex = symexec.fp_from_llvm_const("double", "0x3FF8000000000000")
    led2 = symexec.ProofLedger()
    led2.prove_valid("ut", "fp_const_hex_eq_dec", z3.fpToIEEEBV(f_dec) == z3.fpToIEEEBV(f_hex), logic="QF_FPBV")

    # Struct insertvalue/extractvalue + nested struct + switch + phi + select + casts + FP + shift/div/rem
    try:
        symexec.parse_module("define i64 @no_alloc() {\nentry:\n  ret i64 0\n}\n")
        raise AssertionError("expected missing fh_alloc refusal")
    except Refused:
        pass
    ir_ops = """
%Inner = type { i64, i32 }
%Outer = type { %Inner, i16 }
define internal ptr @fh_alloc(i64 %s) {
entry:
  ret ptr null
}
define internal i64 @nested_ops(i64 %a, i32 %b, i16 %c) {
entry:
  %o0 = insertvalue %Outer undef, i64 %a, 0, 0
  %o1 = insertvalue %Outer %o0, i32 %b, 0, 1
  %o2 = insertvalue %Outer %o1, i16 %c, 1
  %v0 = extractvalue %Outer %o2, 0, 0
  %v1 = extractvalue %Outer %o2, 0, 1
  %v2 = extractvalue %Outer %o2, 1
  %e1 = sext i32 %v1 to i64
  %e2 = zext i16 %v2 to i64
  %s = add i64 %v0, %e1
  %r = add i64 %s, %e2
  ret i64 %r
}
define internal i64 @switch_phi_arith(i64 %k, i64 %x) {
entry:
  switch i64 %k, label %def [ i64 0, label %c0 i64 1, label %c1 ]
c0:
  %a0 = shl i64 %x, 1
  %a1 = ashr i64 %a0, 1
  br label %join
c1:
  %b0 = lshr i64 %x, 1
  %b1 = or i64 %b0, 1
  %b2 = xor i64 %b1, 1
  %b3 = and i64 %b2, %x
  br label %join
def:
  %d0 = sdiv i64 %x, 2
  %d1 = srem i64 %x, 2
  %d2 = udiv i64 %x, 2
  %d3 = urem i64 %x, 2
  %pos = icmp sge i64 %x, 0
  %sel = select i1 %pos, i64 %d2, i64 %d0
  %t32 = trunc i64 %sel to i32
  %s64 = sext i32 %t32 to i64
  br label %join
join:
  %res = phi i64 [ %a1, %c0 ], [ %b3, %c1 ], [ %s64, %def ]
  ret i64 %res
}
define internal double @fp_ops(double %a, double %b) {
entry:
  %s = fadd double %a, %b
  %d = fsub double %s, %b
  %p = fmul double %d, 1.000000e+00
  %f32 = fptrunc double %p to float
  %f64 = fpext float %f32 to double
  %ord = fcmp oeq double %f64, %f64
  %res = select i1 %ord, double %f64, double 0.000000e+00
  ret double %res
}
"""
    mod = symexec.parse_module(ir_ops)
    ex = symexec.SymbolicExecutor(mod)
    a64 = z3.BitVec("ut_a", 64)
    b32 = z3.BitVec("ut_b", 32)
    c16 = z3.BitVec("ut_c", 16)
    ok, res, trunc, _ = ex.call("nested_ops", [a64, b32, c16])
    led2.prove_valid("ut", "nested_struct_iv_ev", z3.And(ok, z3.Not(trunc), res == a64 + z3.SignExt(32, b32) + z3.ZeroExt(48, c16)))
    ok2, r2, tr2, _ = ex.call("switch_phi_arith", [z3.BitVecVal(0, 64), a64])
    led2.prove_valid("ut", "switch_phi_c0", z3.And(ok2, z3.Not(tr2), r2 == (a64 << 1) >> 1))
    ok3, r3, tr3, _ = ex.call("switch_phi_arith", [z3.BitVecVal(1, 64), a64])
    led2.prove_valid("ut", "switch_phi_c1", z3.And(ok3, z3.Not(tr3)))
    ok4, r4, tr4, _ = ex.call("switch_phi_arith", [z3.BitVecVal(2, 64), a64])
    led2.prove_valid("ut", "switch_phi_def", z3.And(ok4, z3.Not(tr4)))
    fa = z3.FP("ut_fa", symexec.F64)
    ok5, rf, tr5, _ = ex.call("fp_ops", [fa, z3.FPVal(0.0, symexec.F64)])
    led2.prove_valid("ut", "fp_ops_exec", z3.And(ok5, z3.Not(tr5)), logic="QF_FPBV")

    # 4. ir_safety verify_ir_safety missing main failure path
    try:
        ir_safety.verify_ir_safety(ir_mir.replace("@fast_main(", "@no_main("), require_main=True)
        raise AssertionError("expected missing main failure")
    except Refused:
        pass

    # 5. coverage_audit empty auditor must report all_100_percent=False
    empty_aud = coverage_audit.CoverageAuditor()
    ea = empty_aud.audit()
    assert ea["all_100_percent"] is False
    assert ea["effects"]["required"] == 42 and ea["effects"]["proven"] == 0
    assert ea["effects"]["missing"] == sorted(coverage_audit.EFFECT_PROPERTIES)
    assert ea["compiler"]["defs_pct"] < 100.0
    assert ea["library"]["defs_pct"] < 100.0

    # 6. run_all filtered suite & CLI --audit failure path on partial run (capture stderr)
    buf_err = io.StringIO()
    with contextlib.redirect_stderr(buf_err):
        rc_fail = run_all.main(["--suite", "engine", "--audit", "--quiet", "--report", str(ROOT / "build" / "z3-goal" / "partial_report.json")])
    assert rc_fail == 1 and "AUDIT FAILED" in buf_err.getvalue()

    # 7. Exercise tools/verify/ driver pipeline in-process on compiled IR + contract
    import driver as verify_driver
    with tempfile.TemporaryDirectory(prefix="fhs-vdrv-") as td:
        td_p = Path(td)
        hs_p = td_p / "Ops.hs"
        hs_p.write_text(
            "module Ops where\nimport FastPrelude\n"
            "inc :: Int -> Int\ninc x = x + 1\n"
            "foreign export ccall \"inc\" inc :: Int -> Int\n"
            "main :: IO ()\nmain = withRegion 1024 (printInt (inc 1))\n",
            encoding="utf-8",
        )
        ir_ops2, _ = compiler_bridge.compile_file_ir(hs_p, flags=("-O0",))
        ll_p = td_p / "Ops.ll"
        ll_p.write_text(ir_ops2, encoding="utf-8")
        c_p = td_p / "Ops.hs.contracts.json"
        c_p.write_text(
            json.dumps({"version": 1, "contracts": [{"entry": "inc", "inputs": ["x"], "ensures": "result == x + 1"}]}),
            encoding="utf-8",
        )
        out_buf = io.StringIO()
        with contextlib.redirect_stdout(out_buf):
            rc_v = verify_driver.main(["--source", str(hs_p), "--ir", str(ll_p), "--contract", str(c_p), "--ir-only", "--json", "--"])
        assert rc_v == 0, f"verify driver failed: {out_buf.getvalue()}"


def measure_self_coverage(include_full_run: bool = True) -> dict:
    target_dirs = [
        (ROOT / "tools" / "z3_verify").resolve(),
        (ROOT / "tools" / "verify").resolve(),
    ]
    executed: dict[str, set[int]] = {}

    targets = {str(path.resolve()) for folder in target_dirs for path in folder.glob("*.py")}

    def tracer(frame, event, arg):
        fn = frame.f_code.co_filename
        if fn not in targets:
            return None
        if event == "line":
            executed.setdefault(fn, set()).add(frame.f_lineno)
        return tracer

    # Install before importing the engine. Only count observed events.
    sys.settrace(tracer)
    try:
        import run_all
        # Run in a fresh Z3 context before tests allocate FreshConst values.
        if include_full_run:
            buf_out = io.StringIO()
            with contextlib.redirect_stdout(buf_out):
                rc = run_all.main(["--audit", "--report", str(ROOT / "build/z3-goal/self_run.json")])
            assert rc == 0, "Full run_all --audit must succeed during self-coverage"
        import unittest
        sys.path.insert(0, str(ROOT / "tests"))
        try:
            import z3_verify_gate
        finally:
            sys.path.pop(0)
        tests = unittest.defaultTestLoader.loadTestsFromModule(z3_verify_gate)
        if not unittest.TextTestRunner().run(tests).wasSuccessful():
            raise AssertionError("verifier regression suite failed")
        _run_verifier_unit_tests()
    finally:
        sys.settrace(None)

    results = {}
    for tdir in target_dirs:
        rel_dir = tdir.relative_to(ROOT).as_posix()
        files_out = []
        tot_exec = 0
        tot_hit = 0
        for py_file in sorted(tdir.glob("*.py")):
            if py_file.name == "self_coverage.py":
                continue
            exec_lns = executable_lines(py_file)
            hit_lns = executed.get(str(py_file.resolve()), set()) & exec_lns
            pct = round(100.0 * len(hit_lns) / max(1, len(exec_lns)), 2)
            tot_exec += len(exec_lns)
            tot_hit += len(hit_lns)
            files_out.append({
                "file": py_file.relative_to(ROOT).as_posix(),
                "executable_lines": len(exec_lns),
                "covered_lines": len(hit_lns),
                "coverage_pct": pct,
                "missed_count": len(exec_lns - hit_lns),
                "missed_lines": sorted(exec_lns - hit_lns),
            })
        results[rel_dir] = {
            "files": files_out,
            "executable_lines": tot_exec,
            "covered_lines": tot_hit,
            "coverage_pct": round(100.0 * tot_hit / max(1, tot_exec), 2),
        }

    out_path = ROOT / "build" / "z3-goal" / "self_coverage.json"
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(results, indent=2), encoding="utf-8")
    return results


if __name__ == "__main__":
    res = measure_self_coverage(include_full_run=True)
    for d, info in res.items():
        print(f"=== {d}: {info['covered_lines']}/{info['executable_lines']} ({info['coverage_pct']}%) ===")
        for f in info["files"]:
            print(f"  {f['file']:<48s} {f['covered_lines']:4d}/{f['executable_lines']:4d} ({f['coverage_pct']:6.2f}%)")
