"""Content-bound evidence for the FastHs acceptance jobs, no external dependencies."""
import gzip
import hashlib
import json
from pathlib import Path
import re

if __package__:
    from .abi.check import CASES, LEVELS
    from .mutation.mutants import CRITICAL
    from .mutation.translation import KERNELS
else:
    from abi.check import CASES, LEVELS
    from mutation.mutants import CRITICAL
    from mutation.translation import KERNELS

ROOT = Path(__file__).resolve().parents[1]
STREAM = ROOT / "qa/profile/zero.hs"
OBJECTS = ("rt/fastrt.o", "rt/parallel.o")
RUNTIME = ("fastrt.c", "list.ll", "list.inc", "sha2.inc", "binary.inc", "wide.inc", "io.inc", "float.inc",
           "stack.S", "windows.inc", "fileview.inc", "parallel.c", "parallel_cpu.inc")
INPUTS = ("bootstrap/fhs.ll.gz", "bootstrap/host.py", "qa/ffi/contracts.json", "qa/profile/zero.hs.contracts.json",
          *("tools/verify/" + name for name in ("driver.py", "proof.py", "ir.py", "baseline.py",
                                                "contracts.py", "executor.py", "effects.py", "native.py", "native_image.py", "arm64.py",
                                                "resources.py", "stack.py", "recursion.py", "kuda.py", "ranges.py", "requirements.txt")),
          *("rt/" + name for name in (*RUNTIME, "fhs_winenv.c")))

DYNAMIC = "dynamically_tested"
STATIC = "statically_established"
PROVEN = "formally_proven"
PASS = {STATIC, DYNAMIC, PROVEN}
COUNTS = {"valid": 100000, "negative": 100000, "parser": 1000000}
EVENTS = 100000000
SOAK = 168 * 3600
SHARDS = 64
TARGETS = {"Linux-x86_64", "Darwin-arm64", "Darwin-x86_64", "Windows-amd64"}
ENTRIES = ("qa_step", "qa_update")
SEED = 419


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def digest(value):
    return isinstance(value, str) and bool(re.fullmatch("[0-9a-f]{64}", value))


def roster(rows, names):
    by_name = {row["name"]: row for row in rows}
    require(len(by_name) == len(rows) and set(by_name) == set(names),
            "missing, duplicate or unexpected check")
    return by_name


def write(path, data):
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    tmp.replace(path)


def read(path):
    return json.loads(path.read_text(encoding="utf-8"))


def manifest(folder):
    return {p.relative_to(folder).as_posix(): sha(p) for p in sorted(folder.rglob("*"))
            if p.is_file() and p != folder / "manifest.json"}


class PendingJob(ValueError):
    """A sealed partial job never contributes to acceptance."""


def verify_folder(folder, commit):
    seal = read(folder / "manifest.json")
    require(seal == manifest(folder), f"manifest mismatch in {folder}")
    report = read(folder / "compiler-validation.json")
    require(report["kind"] == "compiler-validation" and report["source_commit"] == commit
            and report["source_dirty"] is False, "wrong or dirty source revision")
    if report["status"] == "pending":
        steps = report["properties"]
        require(report["release_certified"] is False and isinstance(steps, dict)
                and all(item["status"] in PASS | {"pending"} for item in steps.values()),
                "invalid pending job")
        missing = [name for name, item in steps.items() if item["status"] == "pending"]
        raise PendingJob(", ".join(missing) or "incomplete job")
    require(report["status"] == DYNAMIC and report["properties"], "unverified job")
    for name, item in report["properties"].items():
        require(item["status"] in PASS and item["exit"] == 0 and name + ".log" in seal,
                f"missing, pending or failed job step {name}")
    require(digest(report["artifact_sha256"]), "missing compiler hash")
    require(report["llvm_version"] and report["target"] and report["compiler_version"],
            "missing toolchain")
    if report["level"] in {"release", "native", "soak", "shard"}:
        bootstrap = report["properties"].get("bootstrap", {})
        objects = bootstrap.get("runtime_objects", {})
        require(set(objects) == set(OBJECTS) and all(map(digest, objects.values())),
                "missing runtime object identity")
        build = (["pwsh", "-NoProfile", "-File", "bootstrap/build.ps1", "-Check"]
                 if report["host"] == "Windows-amd64" else ["make", "-B", "bootstrap-check", "all"])
        require(bootstrap.get("command") == build, "no clean bootstrap build")
        tcb = report["trusted_components"]
        require(tcb["status"] == "trusted_assumption" and report["input_preconditions"]
                and all(tcb["files"].get(path) == sha(ROOT / path) for path in INPUTS),
                "trusted inputs differ from current revision")
        seed = gzip.decompress((ROOT / "bootstrap/fhs.ll.gz").read_bytes())
        require(bootstrap.get("status") == DYNAMIC and bootstrap.get("ir_sha256") ==
                report["seed_ir_sha256"] == hashlib.sha256(seed).hexdigest()
                and seed.startswith(f"; Generated by FastHs {report['compiler_version']} ".encode()),
                "missing or inconsistent bootstrap")
    return report


def abi(data, compiler):
    probe = ROOT / "qa/abi/probes.json"
    contract = read(probe)
    require(data["status"] == DYNAMIC and data["compiler_sha256"] == compiler
            and data["levels"] == list(LEVELS) and data["probe_contract_sha256"] == sha(probe)
            and set(data["c_signatures"]) == set(contract["imports"] + contract["exports"]),
            "ABI identity or signature coverage")
    # The signature comparison is static. The remaining cases execute the
    # compiler or a generated program and must have their expected process exit.
    expected = {}
    for level in LEVELS:
        expected.update({"abi" + level + "/" + name: code for name, code in
                         (("recursive-newtype", 1), ("compile", 0), ("signatures", None), ("call-return", 0))})
        expected["marshal" + level + "/compile"] = 0
        for name, _, trap in CASES:
            expected["marshal" + level + "/" + name] = int(bool(trap))
    rows = roster(data["checks"], expected)
    require(len(rows) == data["passed"] >= 78 and data["failed"] == 0, "incomplete ABI tests")
    for name, code in expected.items():
        row = rows[name]
        require(row["status"] == (STATIC if code is None else DYNAMIC) and row.get("exit") == code
                and (not name.endswith("/compile") or digest(row.get("artifact_sha256"))),
                "missing ABI observation for " + name)


def native_checks(folder, report):
    props = report["properties"]
    required = {"bootstrap", "regression", "abi"}
    require(required <= set(props), "missing native steps")
    reg = props["regression"]
    require(reg["passed"] >= 245 and reg["failed"] == 0, "incomplete regressions")
    data = read(folder / "abi.json")
    abi(data, report["artifact_sha256"])
    require(data["target"] == report["target"]
            and data["platform"] + "-" + data["machine"].lower() == report["host"]
            and props["abi"]["passed"] == data["passed"] and props["abi"]["failed"] == 0,
            "ABI platform or totals")
    require(report["seed_ir_sha256"] == props["bootstrap"]["ir_sha256"], "bootstrap mismatch")


def semantics(data, compiler, totals, shards, index, seed):
    require(data["status"] == "Dynamically tested" and data["compiler_sha256"] == compiler
            and data["totals"] == totals and data["shards"] == shards and data["shard_index"] == index
            and data["seed"] == seed and not data["failures"] and digest(data["digest"])
            and "LLVM" in data["llvm"] and all(type(n) is int and n > 0 for n in data["coverage"].values()),
            "wrong campaign or missing digest")
    for k, total in totals.items():
        expected = len(range(index, total, shards))
        require(data[k] == expected == data["requested"][k], f"incomplete {k}")
        require(sum(n for key, n in data["coverage"].items() if key.startswith(k + ".")) == expected,
                f"inconsistent {k} coverage")
        if k in ("valid", "negative"):
            shapes = data["distinct_shapes"][k]
            require(type(shapes) is int and int(expected > 0) <= shapes <= expected, "invalid shape count")
    require(all(data[k] == 0 for k in ("mismatches", "crashes", "hangs", "llvm_failures")),
            "nonzero differential failures")
    checks = data["checks"]
    programs = data["valid"] + int(index == 0)
    ghc = data["ghc"]
    require(checks.get("upstream_derived", 0) == int(index == 0)
            and checks["llvm_verified"] == 3 * programs and checks["llvm_invalid_control"] == 1
            and all(checks[level] == programs for level in ("O0", "O1", "O2")), "incomplete LLVM checks")
    require(ghc["required"] is True and ghc["status"] == "Dynamically tested"
            and re.fullmatch(r"\d+(?:\.\d+)+", ghc["version"])
            and 0 < ghc["tested"] <= data["valid"]
            and ghc["tested"] + ghc["incompatible"] == data["valid"]
            and ghc["incompatible"] == data["coverage"].get("valid.strict-trap", 0)
            and (index != 0 or checks["ghc_upstream_lines"] == 32), "incomplete GHC coverage")


def application(data, entry, compiler, artifact):
    require(data["kind"] == "application-verification" and data["status"] == STATIC
            and data["entry"] == entry and data["compiler_sha256"] == compiler
            and data["artifact_sha256"] == sha(artifact) and data["source_sha256"] == sha(STREAM)
            and data["source_dirty"] is False and data["source_commit"] and data["input_preconditions"]
            and digest(data["llvm_ir_sha256"]) and digest(data["module_search_tree_sha256"])
            and re.fullmatch(r"x86_64-.*linux-gnu", data["target"]), "application identity")
    trusted = data["trusted_components"]
    require(trusted["status"] == "trusted_assumption" and trusted["assumptions"]
            and trusted["contracts_sha256"] == sha(ROOT / "qa/ffi/contracts.json")
            and trusted["runtime_sha256"] == {name: sha(ROOT / "rt" / name) for name in RUNTIME},
            "different application runtime or contracts")
    options = data["options"]
    require(options["compiler"] == ["--safe", "-O2", "-S", "--dump-mir"]
            and all(options[k] is True for k in ("safe", "bounded", "no_alloc"))
            and options["max_region"] == 0 and options["max_stack"] == 4096,
            "application profile options")
    props = data["properties"]
    proof = props["z3"]
    require(proof["status"] == "proven" and proof["ir_sha256"] == data["llvm_ir_sha256"]
            and proof["source_sha256"] == data["source_sha256"] and proof["z3"]
            and [s["sha256"] for s in proof["specifications"]] == [sha(ROOT / "qa/profile/zero.hs.contracts.json")]
            and all([q["result"] for q in proof["queries"] if q.get("entry") == name
                     and not q["property"].startswith("native stack ")]
                    == ["sat", "unsat", "unsat"] for name in ENTRIES), "missing Z3 contract evidence")
    native = proof["native_stack"]
    require(native["status"] == "proven" and native["candidate_sha256"] == data["artifact_sha256"]
            and all(native["entries"][name]["status"] == "proven" and
                    [(q["property"], q["result"]) for q in proof["queries"] if q.get("entry") == name
                     and q["property"].startswith("native stack ")] ==
                    [("native stack " + metric + suffix, "unsat")
                     for suffix in (("", " (closed entry)") if name == entry else ("",))
                     for metric in ("bytes", "call_depth")]
                    for name in ("fast_main", *ENTRIES)), "missing native stack induction evidence")
    resources = proof["resources"]
    item = resources["entries"][entry]
    require(proof["binary_written"] is True
            and proof["binary_sha256"] == resources["candidate_sha256"] == data["artifact_sha256"]
            and resources["status"] == item["status"] == "proven"
            and resources["target"] == data["target"]
            and resources["runtime_sha256"] == trusted["runtime_sha256"]["fastrt.c"]
            and resources["load_segments"] == props["load_segments"]
            and item["policy"] == {"no_alloc": True, "no_blocking": True, "max_stack": 4096, "max_region": 0}
            and item["no_alloc"] is item["no_blocking"] is item["no_heap"] is True
            and item["region_bytes"] == props["region"]["bytes"]
            and item["stack"]["bytes"] == props["native_stack"]["bytes"]
            and item["memory_bytes"] == resources["load_segments"]["bytes"] + item["stack"]["bytes"],
            "missing or inconsistent static resource evidence")
    for k in ("artifact", "safe", "llvm_verification", "native_stack", "effects", "region", "zero_allocation"):
        require(props[k]["status"] == STATIC, "inconclusive " + k)
    require(props["zero_allocation"]["value"] is True and props["zero_allocation"]["required"] is True
            and entry in props["native_stack"]["frames"] and entry in props["effects"]["calls"]
            and props["native_stack"]["bytes"] >= 136 and props["effects"]["unknown"] == []
            and props["effects"]["may_block"] is False, "unknown resource effects")
    for k, bound in (("region", 0), ("native_stack", 4096)):
        require(0 <= props[k]["bytes"] <= props[k]["budget"] == bound, "wrong " + k + " budget")


def replay(data, compiler, events, seconds, executable):
    require(data["artifact_sha256"] == sha(executable)
            and data["replay_c_sha256"] == sha(ROOT / "qa/replay/replay.c")
            and digest(data["instrumented_ir_sha256"])
            and data["instrumented_ir_sha256"] != data["llvm_ir_sha256"],
            "replay artifact or instrumented IR mismatch")
    require(data["kind"] == "stream-replay" and data["status"] == DYNAMIC
            and data["compiler_sha256"] == compiler and data["input_sha256"] == sha(STREAM)
            and digest(data["llvm_ir_sha256"]) and digest(data["artifact_sha256"])
            and data["options"] == ["--safe", "-O2", "-S"] and "-DFAST_RT_TRACK" in data["flags"]
            and data["seed"] == SEED and data["baseline"] is False
            and data["events"] >= data["required_events"] >= events
            and data["elapsed_ns"] > 0 and data["elapsed_ns"] >= data["required_seconds"] * 10**9
            and data["required_seconds"] >= seconds and len(data["kinds"]) == 4
            and data["samples"] == (data["events"] + 1023) // 1024
            and sum(data["kinds"]) == data["events"] and min(data["kinds"]) > 0
            and data["allocations"] == data["region_peak_bytes"] == data["region_depth"] == 0,
            "incomplete or allocating stream")


TRAPS = set("""outside underflow negative_cap pool depth exhaust nested negative_size huge grow append
               str_eq str_cmp str_copy str_poke str_bounds list_zero_stride list_negative_stride
               list_multiply copy_null move_negative fill_wrap handles_fatal hook llvm_stride llvm_negative""".split())
GENERATED = {test + level for test in ("alloc", "odd", "regions", "zero") for level in LEVELS}
MEASURED = TRAPS | GENERATED | {"exact", "depth_max", "overlap", "lists", "handles", "buffer", "random"}
CONTROLS = {"address": {"control_asan_scope", "control_asan_padding", "control_ubsan"},
            "memory": {"control_msan"}}
REQUIRED = MEASURED | {"build_probe", "build_runtime", "compiler_identity", "control_llvm",
                       "instrumentation_rejects_drift", "invalid_pool_0", "invalid_pool_9223372036854775808"}


def runtime(data, sanitizer, operations, compiler=None):
    require(sanitizer in CONTROLS and data["status"] == DYNAMIC and data["sanitizer"] == sanitizer,
            "unverified sanitizer")
    flags = {"-DFAST_RT_TRACK", "-fno-sanitize-recover=all"}
    flags |= ({"-fsanitize=address,undefined", "-DFAST_RT_ASAN"} if sanitizer == "address"
              else {"-fsanitize=memory", "-DFAST_RT_MSAN"})
    names = {c["name"] for c in data["checks"]}
    require(flags <= set(data["flags"]) and data["application_opts"] == list(LEVELS)
            and len(names) == len(data["checks"]) == data["passed"] and data["failed"] == 0
            and REQUIRED | CONTROLS[sanitizer] <= names and all(c["status"] == DYNAMIC for c in data["checks"]),
            "runtime evidence incomplete")
    artifacts = data["artifacts_sha256"]
    require(all(digest(artifacts.get(name)) for name in
                GENERATED | {"control_llvm", "fhs", "fastrt.o", "probe", "llvm_stride", "llvm_negative"})
            and (compiler is None or artifacts["fhs"] == compiler), "missing or different test binary")
    stats = data["metrics"]
    require(all(stats[name]["errors"] == int(name in TRAPS) for name in MEASURED)
            and stats["depth_max"]["region_max_depth"] == 256, "resource boundary behavior")
    mix = data["operation_types"]
    require(set(mix) == {"enter", "exit", "inline", "plain", "string", "list"}
            and all(type(n) is int and n > 0 for n in mix.values())
            and data["operations"] == sum(mix.values()) >= operations
            and stats["random"]["allocations"] == data["operations"] - mix["enter"] - mix["exit"],
            "inconsistent randomized coverage")
    for level in LEVELS:
        zero, alloc, odd = (stats[prefix + level] for prefix in ("zero", "alloc", "odd"))
        require(zero["allocations"] == zero["region_peak_bytes"] == zero["region_max_depth"] == 0
                and (alloc["allocations"], alloc["inline_allocations"], alloc["region_peak_bytes"]) == (3, 2, 48)
                and (odd["allocations"], odd["inline_allocations"], odd["region_peak_bytes"]) == (1, 0, 3),
                "allocation counter mismatch " + level)


def mutation(data, compiler, alive):
    control = data["control"]
    require(data["kind"] == "critical-mutations" and data["compiler_sha256"] == compiler
            and data["status"] == DYNAMIC and data["probe_sha256"] == sha(ROOT / "qa/mutation/Probe.hs")
            and control["status"] == DYNAMIC and control["stage"] == "execute" and control["exit_code"] == 0
            and digest(control["artifact_sha256"])
            and data["critical"] == data["detected"] == len(CRITICAL) >= 18
            and data["invalid"] == data["survived"] == data["pending"] == 0,
            "incomplete critical mutation detection")
    rows = roster(data["mutants"], (m.name for m in CRITICAL))
    for mutant in CRITICAL:
        row = rows[mutant.name]
        path = ROOT / "src/Fhs" / mutant.module
        modified = mutant.apply(path.read_text(encoding="utf-8"))
        require(row["module"] == mutant.module and row["status"] == "detected"
                and row["stage"] == "execute" and row["exit_code"] == 1
                and row["detail"].splitlines()[0] == "error: " + mutant.witness
                and digest(row["artifact_sha256"]) and row["original_sha256"] == sha(path)
                and row["mutation_sha256"] == hashlib.sha256(modified.encode()).hexdigest(),
                "unconfirmed mutation " + mutant.name)
    names = {k[1] for k in KERNELS}
    require(set(data["translation"]) == names and len(names) == 2, "incomplete translations")
    for source, name, _, options in KERNELS:
        ir = data["translation"][name]
        hashes = ir["ir_sha256"]
        require(ir["source_sha256"] == sha(source) and ir["options"] == options
                and ir["passes"] == "default<O2>,verify" and "LLVM" in ir["llvm"]
                and re.fullmatch(r"fh\d+_" + re.escape(name), ir["function"])
                and set(hashes) == {"before", "after", "wrong"} and all(map(digest, hashes.values()))
                and hashes["wrong"] != hashes["before"], "unbound kernel " + name)
    if alive:
        control = data["alive2"].get("undef_control", {})
        checks = control.get("checks", {})
        require(control.get("status") == DYNAMIC and control.get("options") == ["--always-verify"]
                and set(checks) == {"add", "mul"}
                and all(v["exit_code"] == 0 and v["stderr"] == "" for v in checks.values())
                and checks["add"]["summary"] == [["1", "0", "0", "0"]]
                and checks["mul"]["summary"] == [["0", "1", "0", "0"]]
                and "i4 %x = undef" in checks["mul"]["detail"], "incomplete Alive2 undef control")
    for tool in (["z3", "alive2"] if alive else ["z3"]):
        kernels = data[tool]["kernels"]
        require(tool in data["required_provers"] and data[tool]["status"] == PROVEN and set(kernels) == names
                and all(k["status"] == PROVEN for k in kernels.values()),
                "missing translation evidence for " + tool)
        for kernel in kernels.values():
            if tool == "z3":
                require(kernel["version"] and kernel["queries"] ==
                        {"before": "unsat", "after": "unsat", "wrong": "sat"}, "missing solver control")
            else:
                checks = kernel["checks"]
                require(digest(kernel["verifier_sha256"]) and kernel["verifier_sha256"] == control["verifier_sha256"]
                        and checks["after"]["exit_code"] == checks["wrong"]["exit_code"] == 0
                        and checks["after"]["summary"] == [["1", "0", "0", "0"]]
                        and checks["wrong"]["summary"] == [["0", "1", "0", "0"]], "missing Alive2 control")


def parallel(data, compiler):
    """Validate the independent control separately from the four clean runs."""
    if __package__:
        from .runtime import parallel as probe
    else:
        from runtime import parallel as probe
    require(data["kind"] == "parallel-sanitizers" and data["status"] == DYNAMIC and
            data["compiler_sha256"] == compiler and digest(data["input_ir_sha256"]) and
            set(data["cases"]) == set(probe.CASES) and data["passed"] == 4 and data["failed"] == 0,
            "incomplete parallel evidence")
    opts = data["options"]
    require(opts["TSAN_OPTIONS"] in {"halt_on_error=1:exitcode=86", "halt_on_error=1:exitcode=86:symbolize=0"}
            and opts["ASAN_OPTIONS"] in {"halt_on_error=1", "halt_on_error=1:detect_leaks=0"}
            and opts["UBSAN_OPTIONS"] == "halt_on_error=1", "unexpected sanitizer options")
    controls = data["controls"]
    require(set(controls) == set(probe.CONTROLS), "missing TSan control")
    for name, arguments in probe.CONTROLS.items():
        control = controls[name]
        require(control["status"] == DYNAMIC and control["flags"] == probe.flags("thread")
                and control["arguments"] == arguments and len(control["runs"]) == probe.CONTROL_RUNS
                and control["source_sha256"] == sha(ROOT / "qa/runtime/race.c")
                and digest(control["artifact_sha256"])
                and control["artifact_sha256"] == controls["thread-race"]["artifact_sha256"],
                "unbound parallel control")
        for trial in control["runs"]:
            log = trial["diagnostic"].encode()
            require(trial["stdout_sha256"] == probe.digest(b"") and trial["log_sha256"] == probe.digest(log),
                    "inconsistent TSan output")
            if name == "thread-race":
                probe.check_control(trial["exit"], log)
            else:
                require(trial["exit"] == 0 and not log, "unclean ordered control")
    for name, row in data["cases"].items():
        tool, case = name.split("-")
        scopes = ["scheduler"] if case == "runtime" else ["range", "scheduler"]
        require(row["status"] == DYNAMIC and row["exit"] == 0 and row["flags"] == probe.flags(tool)
                and row["instrumented"] == scopes and digest(row["artifact_sha256"])
                and row["log_sha256"] == probe.digest(probe.OUTPUTS[case]),
                "inconclusive sanitizer result: " + name)
