#!/usr/bin/env python3
"""Replay a pinned FastHs audit without executing its compiler or proof generators.

The digest must come from a trusted copy of the report. The script trusts Z3
and the link between source semantics and the submitted SMT obligations.
"""
import argparse
from collections import Counter
from hashlib import sha256
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "build/verify-python"))
import z3


def require(condition, message):
    if not condition:
        raise ValueError(message)


def bound_file(path, digest):
    require(re.fullmatch("[a-f0-9]{64}", digest), "invalid SHA-256")
    data = path.read_bytes()
    require(sha256(data).hexdigest() == digest, "content mismatch for "+str(path))
    return data


def verify_app(report, pin, source, ir, binary, specs=()):
    evidence = json.loads(bound_file(report, pin))
    require(evidence["status"] == "proven" and evidence["binary_written"] is True,
            "no verified executable")
    stack = evidence["native_stack"]
    require(stack["status"] == "proven" and stack["candidate_sha256"] == evidence["binary_sha256"],
            "native stack evidence does not match executable")
    for field, path in (("source", source), ("ir", ir), ("binary", binary)):
        bound_file(path, evidence[field+"_sha256"])
    # Never open arbitrary paths embedded in a portable receipt. Supply
    # sidecars separately and match their contents, counting duplicates.
    recorded = Counter(item["sha256"] for item in evidence["specifications"])
    supplied = {Path(p).resolve(strict=True) for p in specs}
    for suffix in (".contracts.json", ".resources.json"):
        path = Path(str(source)+suffix)
        if path.exists() or path.is_symlink():
            supplied.add(path.resolve(strict=True))
    require(Counter(sha256(p.read_bytes()).hexdigest() for p in supplied) == recorded,
            "missing or changed specification")
    if "resources" in evidence:
        resources = evidence["resources"]
        require(resources["status"] == "proven" and
                resources["candidate_sha256"] == evidence["binary_sha256"],
                "resource evidence does not match executable")
    return {"binary_sha256": evidence["binary_sha256"], "scope": evidence["scope"],
            "excluded": evidence["excluded"], "contracts": evidence["contracts"]}


def archive_bytes(folder, digest, suffix):
    require(re.fullmatch("[a-f0-9]{64}", digest), "invalid archive digest")
    path = (folder / (digest+suffix)).resolve()
    require(path.is_relative_to(folder), "file outside archive")
    return bound_file(path, digest)


def verify_controls(name, pair, units, records, schema):
    def checked(module, prop, kind):
        record = records.get((module, prop))
        require(record and record["kind"] == kind and record.get("detail"), "missing MIR record for "+name)
        return record["detail"]

    probe = pair.get("probe")
    domain = checked(pair["module"], pair["property"], "translation_validation")
    label = "TV_"+name+"_exceptions"
    prefix = " all i64 selectors over "+domain+". " if schema == 2 else " "
    require(probe and pair.get("domain") == domain and pair.get("exceptions") == label and
            checked("Fhs.LLVM", label, "translation_validation").startswith(probe+prefix),
            "invalid MIR domain or exceptions for "+name)
    labels = pair.get("mutants", {})
    saved = pair.get("mutant_sha256", {})
    require(labels.keys() == saved.keys() == {"trap", "value"}, "missing MIR controls for "+name)
    hashes = {units[pair[k]]["sha256"] for k in ("before", "after")}
    for k, key in labels.items():
        require(key == "TV_mutant_"+name+"_"+k and units.get(key, {}).get("sha256") == saved[k] and
                checked("Fhs.LLVM", key, "negative_mutant").startswith(probe+" witness="),
                "invalid MIR control for "+name)
        hashes.add(saved[k])
    require(len(hashes) == 4, "duplicate MIR control for "+name)


def verify_translations(folder, audit, proofs, require_controls=False):
    ir = audit["ir_verification"]
    units = ir["units"]
    require(len(units) == ir["ir_units"] > 0 and ir["unrecognized_opcodes"] == 0,
            "inconsistent IR inventory")
    hashes = {item["sha256"] for item in units.values()}
    for digest in hashes:
        archive_bytes(folder, digest, ".ll")
    passes = audit["mir_passes"]
    pairs = passes["translations"]
    require(len(pairs) == passes["total"] == passes["translation_validated"]
            == passes["soundness_proven"] > 0 and pairs.keys() == passes["invariants"].keys(),
            "incomplete MIR pairs")
    obligations = {(p["module"], p["property"]): p["kind"] for p in proofs}
    records = {(p["module"], p["property"]): p for p in proofs}
    modern = require_controls or "control_schema" in passes or any("probe" in p for p in pairs.values())
    require(not modern or passes.get("control_schema") in (1, 2), "invalid MIR control schema")
    for name, pair in pairs.items():
        invariant = passes["invariants"][name]
        require(obligations.get((invariant["module"], invariant["property"])) in ("inductive", "unbounded") and
                obligations.get((pair["module"], pair["property"])) == "translation_validation"
                and pair["property"].startswith("TV_"+name+"_") and pair["changed_functions"]
                and units[pair["before"]]["sha256"] != units[pair["after"]]["sha256"],
                "invalid MIR evidence for "+name)
        if modern:
            verify_controls(name, pair, units, records, passes["control_schema"])
    return len(hashes), len(pairs)


def replay_key(pin, timeout_ms):
    # Exact report identity includes source closure, generated IR, queries,
    # assumptions and all recorded verdicts. Never reuse across checker changes.
    package = Path(z3.__file__).resolve().parent
    libs = sorted(p for p in (package/"lib").glob("*z3*") if p.is_file())
    if not libs:
        return None
    files = [Path(__file__), *sorted(package.glob("*.py")), *libs]
    inputs = [pin, timeout_ms, sys.version, z3.get_full_version(),
              [(p.name, sha256(p.read_bytes()).hexdigest()) for p in files]]
    return sha256(json.dumps(inputs).encode()).hexdigest()


def solve_isolated(smt, timeout_ms):
    # Z3 assigns identifiers in the context, even across fresh solvers.
    # Unrelated preceding formulas must not influence the replay search.
    context = z3.Context()
    assertions = z3.parse_smt2_string(smt, ctx=context)
    require(len(assertions) == 1, "expected one solver assertion")
    solver = z3.Solver(ctx=context)
    solver.set(timeout=timeout_ms)
    solver.add(assertions[0])
    return str(solver.check())


def replay(report, pin, root, timeout_ms, reuse=None):
    root = root.resolve()
    data = json.loads(bound_file(report, pin))
    require(data["status"] == "complete" and data["filtered_suites"] == []
            and data["all_100_percent"] is True and data["audit"]["all_100_percent"] is True,
            "not a complete audit")
    sources = data["source_sha256"]
    require("bootstrap/fhs.ll.gz" in sources and "src/Main.hs" in sources, "missing audit inputs")
    for name, sha in sources.items():
        path = (root / name).resolve()
        require(path.is_relative_to(root), "input outside source tree")
        bound_file(path, sha)
    proofs = data["proofs"]
    kinds = Counter(p["kind"] for p in proofs)
    modules = Counter(p["module"] for p in proofs)
    require(len(proofs) == len({(p["module"], p["property"]) for p in proofs}),
            "duplicate obligation")
    controls = kinds["negative_mutant"]
    require(0 < controls < len(proofs) and kinds["translation_validation"] > 0, "incomplete suite")
    counts = dict(total_queries=len(proofs), failed=0, proven=len(proofs),
                  unsat_obligations=len(proofs)-controls, sat_controls=controls,
                  by_kind=dict(kinds), by_module=dict(modules), modules_covered=len(modules))
    for name, count in counts.items():
        require(data["proof_summary"][name] == count, "inconsistent summary "+name)
    ir_count, pair_count = verify_translations((report.parent/"ir").resolve(), data["audit"], proofs,
                                              "tools/z3_verify/translation.py" in sources)
    key = replay_key(pin, timeout_ms)
    hit = False
    if reuse:
        receipt = json.loads(bound_file(Path(reuse[0]), reuse[1]))
        hit = bool(key and receipt.get("status") == "replayed" and
                   receipt.get("replay_key") == key and receipt.get("report_sha256") == pin
                   and receipt.get("queries") == len(proofs) and receipt.get("sat_controls") == controls)
    archive = (report.parent / "smt").resolve()
    seen = {}
    for p in proofs:
        sha = p["smt_sha256"]
        expected = "sat" if p["kind"] == "negative_mutant" else "unsat"
        require(p["status"] == "proven" and p["result"] == expected, "invalid recorded result")
        if sha not in seen:
            smt = archive_bytes(archive, sha, ".smt2").decode()
            if hit:
                seen[sha] = expected
            else:
                seen[sha] = solve_isolated(smt, timeout_ms)
        require(seen[sha] == expected,
                f"{p['module']}.{p['property']} expected {expected}, got {seen[sha]}")
    return dict(status="reused" if hit else "replayed", queries=len(proofs), unique_smt=len(seen),
                replay_key=key, solver_calls=0 if hit else len(seen), unique_ir=ir_count, mir_pairs=pair_count,
                sat_controls=controls, sources=len(sources), report_sha256=pin,
                original_z3=data["z3_version"], replay_z3=z3.get_version_string())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("report", type=Path)
    parser.add_argument("--sha256", required=True, help="independently retained audit digest")
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--timeout-ms", type=int, default=30000)
    parser.add_argument("--reuse", nargs=2, metavar=("RECEIPT", "SHA256"),
                        help="Optional independently pinned prior full replay. Recheck all file digests.")
    parser.add_argument("--app", nargs=5, metavar=("REPORT", "SHA256", "SOURCE", "IR", "BINARY"))
    parser.add_argument("--spec", type=Path, action="append", default=[],
                        help="Explicit contract or resource file recorded by --app. Repeat as needed.")
    args = parser.parse_args()
    try:
        require(0 < args.timeout_ms <= 3600000, "invalid timeout")
        require(not args.spec or args.app, "--spec requires --app")
        if args.app:
            evidence, pin, *paths = args.app
            app = verify_app(Path(evidence), pin, *map(Path, paths), specs=args.spec)
        result = replay(args.report, args.sha256, args.root, args.timeout_ms, args.reuse)
        if args.app:
            result["artifact"] = app
        print(json.dumps(result))
    except (KeyError, TypeError, ValueError, OSError, z3.Z3Exception) as exc:
        print(json.dumps(dict(status="rejected", reason=str(exc))))
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
