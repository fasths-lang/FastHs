#!/usr/bin/env python3
"""Run selected FastHs invariants, compiler probes and the coverage gate."""

import hashlib
import os
import tempfile
import argparse
import json
from pathlib import Path
import subprocess
import sys
import time

# Legacy probes use IO. The resource-default probes clear the compatibility
# flags and check that both independent restrictions apply without opt-in.
os.environ["FASTHS_COMPAT_FLAGS"] = "--allow-io --legacy-regions"
ROOT = Path(__file__).resolve().parents[2]
for p in (
    str(ROOT / "tools" / "z3_verify"),
    str(ROOT / "tools" / "verify"),
    str(ROOT / "build" / "verify-python"),
):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from proof import require

from coverage_audit import CoverageAuditor
import ir_safety
import symexec
import source_evidence
import verify_compiler_frontend
import verify_compiler_passes
import verify_compiler_tools
import verify_dependent
import verify_effect_syntax
import verify_effect_rows
import verify_effect_lib
import verify_effect_mir
import verify_recursion
import verify_kuda
import verify_lib_algebra
import verify_lib_all_defs
import verify_lib_containers
import verify_lib_crypto
import verify_lib_edges
import verify_infrastructure
import verify_lib_ffi_sys_ai
import verify_lib_prelude_numeric
import verify_lib_text
import verify_runtime
import verify_kernels
import verify_science
import verify_algorithm_contracts
import verify_studio
import verify_staging
import verify_linear


def _git_head() -> str:
    try:
        out = subprocess.check_output(
            ["git", "rev-parse", "--short", "HEAD"], cwd=ROOT, stderr=subprocess.DEVNULL
        )
        return out.decode("utf-8", errors="replace").strip()
    except Exception:
        return "unknown"


def source_hashes():
    patterns = ("bootstrap/fhs.ll.gz", "src/**/*.hs", "lib/**/*.hs", "tools/z3_verify/*.py",
                "tools/z3_verify/*.hs", "tools/verify/*.py", "tools/ad/*.py", "qa/ad/*.*", "tests/ok/*.hs", "tests/err/dependent_*", "tests/native/*.hs", "tests/backend/*.hs",
                "tests/dependent.py", "tests/dependent_differential.py", "tests/zip_runtime.c", "examples/dependent/*.hs", "tests/z3_verify_gate.py",
                "tests/effect*.py", "tests/resources/*.hs", "tests/demand/*.hs", "tests/demand_gate.py",
                "tools/pgo.py", "tools/aggregate_stats.py", "tests/resource_defaults.py", "tests/stack_gate.py", "tests/native_targets.py",
                "tests/err/effect*.hs", "examples/effects/*.hs",
                "rt/kuda/**/*.[chS]", "rt/kuda/**/*.cu", "rt/kuda/*.py", "rt/kuda/*.mk",
                "tests/kuda*.py", "tests/kuda*.c", "tests/kuda.hs", "examples/llm/*.hs", "bench/fasths/kuda*.hs",
                "native/*.c", "native/statistics/*.c", "tests/stats_*.hs", "tests/studio3d/*.hs",
                "rt/*.c", "rt/*.inc", "rt/*.S", "rt/*.ll")
    return {p.relative_to(ROOT).as_posix(): hashlib.sha256(p.read_bytes()).hexdigest()
            for pattern in patterns for p in sorted(ROOT.glob(pattern))}


def run_verification(suites: set[str] | None = None, quiet: bool = False, evidence_dir=None) -> dict:
    t_start = time.perf_counter()
    inputs = source_hashes()
    evidence_dir = evidence_dir or ROOT / "build/z3-goal"
    ledger = symexec.ProofLedger(archive=evidence_dir / "smt")
    auditor = CoverageAuditor(ledger, ir_archive=evidence_dir / "ir")
    timings: list[dict] = []

    def want(group: str, name: str) -> bool:
        if not suites:
            return True
        return group in suites or name in suites

    def step(group: str, name: str, fn):
        if not want(group, name):
            return
        n_before = len(ledger.records)
        t0 = time.perf_counter()
        fn()
        dt_ms = round((time.perf_counter() - t0) * 1000.0, 1)
        n_added = len(ledger.records) - n_before
        timings.append({"group": group, "suite": name, "proofs": n_added, "ms": dt_ms})
        if not quiet:
            print(f"  [PASS] {name:<32s} +{n_added:3d} checks  ({dt_ms:7.1f} ms)")

    if not quiet:
        print(f"FastHs Z3 verification (Z3 {z3.get_version_string()}, commit {_git_head()})")
        print("=" * 78)

    # 1. Verifier engine & negative mutant controls
    def _run_engine():
        m = ir_safety.run_negative_mutant_tests()
        auditor.record_mutants("ir_safety_negative_mutants", m["total"], m["killed"], m["details"])
        symexec.self_test(ledger)
        auditor.record_solver_mutants("symexec_negative_mutant", [ledger.records[-1]])

    step("engine", "engine_selftest_and_mutants", _run_engine)

    # 2. Compiler
    step("compiler", "compiler_frontend", lambda: verify_compiler_frontend.run_all(ledger, auditor))
    step("compiler", "compiler_passes", lambda: verify_compiler_passes.run_all(ledger, auditor))
    step("compiler", "compiler_tools_and_host_ir", lambda: verify_compiler_tools.run_all(ledger, auditor))

    step("compiler", "dependent_types", lambda: verify_dependent.run_all(ledger, auditor))
    step("compiler", "effect_syntax", lambda: verify_effect_syntax.run_all(ledger, auditor))
    step("compiler", "effect_rows", lambda: verify_effect_rows.run_all(ledger, auditor))
    step("compiler", "effect_mir", lambda: verify_effect_mir.run_all(ledger, auditor))
    step("compiler", "native_recursion", lambda: verify_recursion.run_all(ledger, auditor))
    step("compiler", "kernels", lambda: verify_kernels.run_all(ledger, auditor))

    # 3. Standard library
    step("library", "effect_library", lambda: verify_effect_lib.run_all(ledger, auditor))
    step("library", "lib_L1_L2_prelude_numeric", lambda: verify_lib_prelude_numeric.run_all(ledger, auditor))
    step("library", "lib_L3_algebra", lambda: verify_lib_algebra.run_all(ledger, auditor))
    step("library", "lib_L4_containers", lambda: verify_lib_containers.run_all(ledger, auditor))
    step("library", "lib_L5_text_time_parsers", lambda: verify_lib_text.run_all(ledger, auditor))
    step("library", "lib_L6_crypto_hash", lambda: verify_lib_crypto.run_all(ledger, auditor))
    step("library", "lib_L7_L8_L9_ffi_sys_ai", lambda: verify_lib_ffi_sys_ai.run_all(ledger, auditor))
    step("library", "lib_edges", lambda: verify_lib_edges.run_all(ledger, auditor))
    step("library", "infrastructure", lambda: verify_infrastructure.run_all(ledger, auditor))
    step("library", "ad_staging", lambda: verify_staging.run_all(ledger))
    step("library", "studio", lambda: verify_studio.run_all(ledger))
    step("runtime", "linear", lambda: verify_linear.run_all(ledger))
    step("library", "science_and_finance", lambda: verify_science.run_all(ledger))
    step("library", "algorithm_contracts", lambda: verify_algorithm_contracts.run_all(ledger))
    step("library", "lib_all_defs_completeness", lambda: verify_lib_all_defs.run_all(auditor, ledger))

    step("runtime", "kuda_native_stack", lambda: verify_kuda.run_all(ledger))

    # 4. Core runtime models
    step("runtime", "runtime_core_files", lambda: verify_runtime.run_all(ledger, auditor))

    if not suites:
        step("source", "frontend_and_specialization",
             lambda: source_evidence.check_sources(auditor, verify_lib_all_defs.HARNESSES))
    audit = auditor.audit()
    if suites:
        audit["all_100_percent"] = False
    require(inputs == source_hashes(), "verified sources changed during the run")
    proof_summary = ledger.summary()
    total_ms = round((time.perf_counter() - t_start) * 1000.0, 1)

    report = {
        "scope": "Inventory and selected obligations. No claim of whole-program functional correctness.",
        "filtered_suites": sorted(suites or ()),
        "z3_version": z3.get_version_string(),
        "git_commit": _git_head(),
        "source_sha256": inputs,
        "total_ms": total_ms,
        "all_100_percent": audit["all_100_percent"] and proof_summary["failed"] == 0,
        "proof_summary": proof_summary,
        "audit": audit,
        "timings": timings,
        "proofs": [r.__dict__ for r in ledger.records],
    }

    if not quiet:
        c = audit["compiler"]
        l = audit["library"]
        mp = audit["mir_passes"]
        rt = audit["runtime"]
        ir = audit["ir_verification"]
        mut = audit["mutants"]
        print("=" * 78)
        print("COVERAGE AUDIT SUMMARY")
        for name, sec in (("Compiler", c), ("Library", l)):
            print(f"  {name} front-end modules: {sec['modules_parsed']}/{sec['modules_total']}, "
                  f"modules with selected queries: {sec['modules_with_properties']}/{sec['modules_total']}")
            print(f"  {name} top-level inventory: {sec['defs_covered']}/{sec['defs_total']} "
                  f"({sec['defs_pct']}%) by_evidence={sec['by_evidence']}")
        effects = audit["effects"]
        dep = audit["dependent_types"]
        print(f"  Dependent types obligations: {dep['proven']}/{dep['required']}")
        print(f"  Effect system obligations: {effects['proven']}/{effects['required']}")
        ku = audit["kuda_native_stack"]
        print(f"  KUDA host and device obligations: {ku['proven']}/{ku['required']}")
        resources = audit["resource_contracts"]
        print(f"  Resource budgets, translation and control: {resources['proven']}/{resources['required']}")
        loops = audit["loop_optimizations"]
        print(f"  Loop proofs, translations and controls: {loops['proven']}/{loops['required']}")
        recursion = audit["native_recursion"]
        print(f"  Native recursion obligations: {recursion['proven']}/{recursion['required']}")
        print(f"  MIR selected invariants / TV: {mp['soundness_proven']}/{mp['total']} / "
              f"{mp['translation_validated']}/{mp['total']}")
        print(f"  Core C runtime files:               {rt['verified']}/{rt['total']} ({round(100.0 * rt['verified'] / max(1, rt['total']), 2)}%)")
        print(f"  LLVM IR structural checks:                   {ir['ir_units']} modules, {ir['total_functions']:,} fns, {ir['total_blocks']:,} blocks, {ir['total_instructions']:,} instrs ({ir['opcode_coverage_pct']}% opcode cov)")
        print(f"  Negative mutants killed:            {mut['killed']}/{mut['total']} ({mut['kill_rate_pct']}%)")
        print(f"  Solver ledger: {proof_summary['unsat_obligations']} UNSAT, "
              f"{proof_summary['sat_controls']} expected SAT, {proof_summary['failed']} failed "
              f"by_kind={proof_summary['by_kind']}")
        print(f"  Total wall time: {total_ms:.1f} ms")
        print(f"  ALL_100_PERCENT (scoped coverage gate): {report['all_100_percent']}")

    return report


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="FastHs Z3 verification and scoped coverage audit")
    parser.add_argument("--audit", action="store_true", help="Exit non-zero unless 100.0%% coverage and 0 failures")
    parser.add_argument("--report", type=Path, default=ROOT / "build" / "z3-goal" / "report.json", help="Output JSON report path")
    parser.add_argument("--suite", action="append", help="Optional suite or group filter (repeatable)")
    parser.add_argument("--quiet", action="store_true", help="Suppress verbose output")
    args = parser.parse_args(argv)

    suites = set(args.suite) if args.suite else None
    def publish(data):
        args.report.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.NamedTemporaryFile("w", dir=args.report.parent, encoding="utf-8", delete=False) as f:
            json.dump(data, f, indent=2)
        os.replace(f.name, args.report)

    # A crash, refusal or unknown result must not leave a stale green report.
    publish({"status": "running", "all_100_percent": False})
    try:
        report = run_verification(suites=suites, quiet=args.quiet, evidence_dir=args.report.parent)
    except Exception as exc:
        publish({"status": "failed", "all_100_percent": False, "error": str(exc)})
        raise
    report["status"] = "complete"
    publish(report)
    if not args.quiet:
        print(f"  Report written to: {args.report}")

    if args.audit and not report["all_100_percent"]:
        a = report["audit"]
        print("\nAUDIT FAILED — missing items:", file=sys.stderr)
        for group in ("aggregate_optimization", "resource_contracts", "loop_optimizations", "dependent_types", "effects", "native_recursion", "kuda_native_stack"):
            if a[group]["missing"]:
                print(f"  {group}.missing:", a[group]["missing"], file=sys.stderr)
        for sec in ("compiler", "library"):
            for k in ("missing_modules", "missing_defs", "extra_ast_defs", "missing_property_modules"):
                if a[sec][k]:
                    print(f"  {sec}.{k}: {a[sec][k]}", file=sys.stderr)
        for k in ("missing_soundness", "missing_tv"):
            if a["mir_passes"][k]:
                print(f"  mir_passes.{k}: {a['mir_passes'][k]}", file=sys.stderr)
        if a["compiler"]["missing_ir_modules"]:
            print("  compiler.missing_ir_modules:", a["compiler"]["missing_ir_modules"], file=sys.stderr)
        if a["mutants"]["missing_controls"]:
            print("  mutants.missing_controls:", a["mutants"]["missing_controls"], file=sys.stderr)
        if a["runtime"]["missing"]:
            print(f"  runtime.missing: {a['runtime']['missing']}", file=sys.stderr)
        return 1
    return int(not report["timings"] or report["proof_summary"]["failed"] > 0)


if __name__ == "__main__":
    raise SystemExit(main())
