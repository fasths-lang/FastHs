"""Synthetic evidence exercises the validators only. No fixture counts as a QA run."""
import copy
import gzip
import hashlib
from pathlib import Path
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import evidence as e

HASH = "a" * 64
OTHER = "b" * 64


class Rosters(unittest.TestCase):
    def test_admission_requires_bootstrap_and_current_trusted_inputs(self):
        seed = gzip.decompress((e.ROOT / "bootstrap/fhs.ll.gz").read_bytes())
        digest = hashlib.sha256(seed).hexdigest()
        files = {name: e.sha(e.ROOT / name) for name in e.INPUTS}
        report = dict(kind="compiler-validation", level="shard", host="Linux-x86_64", source_commit="fixture", source_dirty=False,
                      status=e.DYNAMIC, artifact_sha256=HASH, compiler_version=seed.split(None, 5)[4].decode(),
                      target="fixture", llvm_version="fixture", input_preconditions=["test"],
                      trusted_components=dict(status="trusted_assumption", files=files),
                      seed_ir_sha256=digest,
                      properties=dict(bootstrap=dict(status=e.DYNAMIC, exit=0, ir_sha256=digest,
                          runtime_objects={name: HASH for name in e.OBJECTS},
                          command=["make", "-B", "bootstrap-check", "all"])))
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            (root / "bootstrap.log").write_text("fixture")

            def verify():
                e.write(root / "compiler-validation.json", report)
                e.write(root / "manifest.json", e.manifest(root))
                e.verify_folder(root, "fixture")

            verify()
            bootstrap = report["properties"]["bootstrap"]
            bootstrap["command"].remove("-B")
            with self.assertRaisesRegex(ValueError, "clean bootstrap"):
                verify()
            bootstrap["command"].insert(1, "-B")
            bootstrap["runtime_objects"].pop("rt/fastrt.o")
            with self.assertRaisesRegex(ValueError, "missing runtime object"):
                verify()
            bootstrap["runtime_objects"]["rt/fastrt.o"] = HASH
            report["properties"]["bootstrap"]["ir_sha256"] = HASH
            with self.assertRaisesRegex(ValueError, "bootstrap"):
                verify()
            report["properties"]["bootstrap"]["ir_sha256"] = digest
            files["rt/fastrt.c"] = OTHER
            with self.assertRaisesRegex(ValueError, "trusted inputs"):
                verify()

    def test_abi_build_certificate_tracks_image_and_entry_resources(self):
        import json
        from abi.check import validate_compile_report

        frames = {name: dict(bytes=40, call_depth=1) for name in ("fast_main", "abi_test")}
        report = dict(status="proven", binary_written=True, binary_sha256=HASH,
                      native_stack=dict(status="proven", entries=frames),
                      resource_summary=dict(
                          fast_main=dict(native_stack_bytes=40, call_depth=1, status="unknown"),
                          abi_test=dict(native_stack_bytes=40, call_depth=1, status="proven",
                                        no_alloc=True, region_bytes=0)))
        validate_compile_report(json.dumps(report), HASH, ["abi_test"])
        for damage in (lambda r: r.update(binary_sha256=OTHER),
                       lambda r: r["resource_summary"].pop("fast_main"),
                       lambda r: r["resource_summary"]["abi_test"].update(no_alloc=False),
                       lambda r: r["resource_summary"]["abi_test"].update(native_stack_bytes=0)):
            invalid = copy.deepcopy(report)
            damage(invalid)
            with self.assertRaises(RuntimeError):
                validate_compile_report(json.dumps(invalid), HASH, ["abi_test"])
        with self.assertRaises(RuntimeError):
            validate_compile_report(json.dumps(report) + " unexpected output", HASH, ["abi_test"])

    def test_abi_roster_and_observation_status(self):
        contract = e.ROOT / "qa/abi/probes.json"
        symbols = e.read(contract)
        rows = []
        for level in ("-O0", "-O1", "-O2"):
            for prefix in ("abi", "marshal"):
                rows.append(dict(name=prefix + level + "/compile", status=e.DYNAMIC, exit=0, artifact_sha256=HASH))
            rows.extend([dict(name="abi" + level + "/signatures", status=e.STATIC),
                         dict(name="abi" + level + "/call-return", status=e.DYNAMIC, exit=0),
                         dict(name="abi" + level + "/recursive-newtype", status=e.DYNAMIC, exit=1)])
            rows.extend(dict(name="marshal" + level + "/" + name, status=e.DYNAMIC, exit=int(bool(error)))
                        for name, _, error in e.CASES)
        report = dict(checks=rows, passed=len(rows), failed=0, compiler_sha256=HASH, status=e.DYNAMIC,
                      levels=list(e.LEVELS), probe_contract_sha256=e.sha(contract),
                      c_signatures={s: ["i64"] for s in symbols["imports"] + symbols["exports"]})
        e.abi(report, HASH)
        for index, changes in ((2, {"status": e.DYNAMIC}), (3, {"exit": 1}), (4, {"name": rows[0]["name"]}),
                               (0, {"artifact_sha256": ""})):
            with self.subTest(changes=changes), self.assertRaises(ValueError):
                bad = copy.deepcopy(report)
                bad["checks"][index].update(changes)
                e.abi(bad, HASH)

    def test_controls_and_allocation_counters(self):
        for kind in ("address", "memory"):
            flags = (["-fsanitize=memory", "-DFAST_RT_MSAN"] if kind == "memory" else
                     ["-fsanitize=address,undefined", "-DFAST_RT_ASAN"])
            metrics = {name: dict(errors=int(name in e.TRAPS), allocations=0, inline_allocations=0,
                                  region_max_depth=0, region_peak_bytes=0) for name in e.MEASURED}
            metrics["depth_max"]["region_max_depth"] = 256
            metrics["random"]["allocations"] = 4
            for level in e.LEVELS:
                metrics["alloc" + level].update(allocations=3, inline_allocations=2, region_peak_bytes=48)
                metrics["odd" + level].update(allocations=1, region_peak_bytes=3)
            names = e.REQUIRED | e.CONTROLS[kind]
            binaries = e.GENERATED | {"fhs", "fastrt.o", "probe", "control_llvm", "llvm_stride", "llvm_negative"}
            report = dict(status=e.DYNAMIC, sanitizer=kind, metrics=metrics, application_opts=list(e.LEVELS),
                          flags=["-DFAST_RT_TRACK", "-fno-sanitize-recover=all", *flags],
                          passed=len(names), failed=0, checks=[dict(name=n, status=e.DYNAMIC) for n in names],
                          operations=6, operation_types=dict(enter=1, exit=1, list=1, plain=1, inline=1, string=1),
                          artifacts_sha256={name: HASH for name in binaries})
            e.runtime(report, kind, 6, HASH)
            with self.assertRaises(ValueError):
                e.runtime(report, kind, 6, OTHER)
            for missing in ("control_llvm", "alloc-O1", *e.CONTROLS[kind]):
                with self.subTest(missing=missing), self.assertRaises(ValueError):
                    fewer = [row for row in report["checks"] if row["name"] != missing]
                    e.runtime(dict(report, checks=fewer, passed=len(fewer)), kind, 6, HASH)
            metrics["zero-O2"]["allocations"] = 1
            with self.assertRaisesRegex(ValueError, "counter"):
                e.runtime(report, kind, 6, HASH)

    def test_mutant_sources_and_independent_controls(self):
        rows = []
        for m in e.CRITICAL:
            path = e.ROOT / "src/Fhs" / m.module
            changed = m.apply(path.read_text(encoding="utf-8")).encode()
            rows.append(dict(name=m.name, module=m.module, status="detected", stage="execute", exit_code=1,
                             original_sha256=e.sha(path), mutation_sha256=hashlib.sha256(changed).hexdigest(),
                             detail="error: " + m.witness, artifact_sha256=HASH))
        translation, z3, alive = {}, {}, {}
        for source, name, _, options in e.KERNELS:
            translation[name] = dict(function="fh0_" + name, llvm="LLVM fixture", options=options,
                                     passes="default<O2>,verify", source_sha256=e.sha(source),
                                     ir_sha256=dict(before=HASH, after=HASH, wrong=OTHER))
            z3[name] = dict(status=e.PROVEN, version="test", queries=dict(before="unsat", after="unsat", wrong="sat"))
            alive[name] = dict(status=e.PROVEN, verifier_sha256=HASH, checks={
                "after": dict(exit_code=0, summary=[["1", "0", "0", "0"]]),
                "wrong": dict(exit_code=0, summary=[["0", "1", "0", "0"]])})
        control = dict(status=e.DYNAMIC, stage="execute", exit_code=0, artifact_sha256=OTHER)
        report = dict(kind="critical-mutations", status=e.DYNAMIC, compiler_sha256=HASH, control=control,
                      probe_sha256=e.sha(e.ROOT / "qa/mutation/Probe.hs"), mutants=rows, translation=translation,
                      invalid=0, survived=0, pending=0, critical=len(rows), detected=len(rows),
                      required_provers=["z3", "alive2"], z3=dict(status=e.PROVEN, kernels=z3),
                      alive2=dict(status=e.PROVEN, kernels=alive))
        undef = dict(status=e.DYNAMIC, verifier_sha256=HASH, options=["--always-verify"], checks={
            "add": dict(exit_code=0, stderr="", summary=[["1", "0", "0", "0"]]),
            "mul": dict(exit_code=0, stderr="", summary=[["0", "1", "0", "0"]], detail="i4 %x = undef")})
        with self.assertRaisesRegex(ValueError, "undef"):
            e.mutation(report, HASH, True)
        report["alive2"]["undef_control"] = undef
        e.mutation(report, HASH, True)
        for field, value in (("options", ["--disable-undef-input"]), ("verifier_sha256", OTHER)):
            bad = copy.deepcopy(report)
            bad["alive2"]["undef_control"][field] = value
            with self.assertRaisesRegex(ValueError, "Alive2"):
                e.mutation(bad, HASH, True)
        for key, value in (("name", "other"), ("status", "survived"), ("mutation_sha256", HASH),
                           ("original_sha256", OTHER), ("exit_code", -9), ("detail", "crashed")):
            with self.subTest(field=key), self.assertRaises(ValueError):
                bad = copy.deepcopy(report)
                bad["mutants"][0][key] = value
                e.mutation(bad, HASH, True)
        alive["Zero_step"]["checks"]["wrong"]["summary"] = [["1", "0", "0", "0"]]
        with self.assertRaisesRegex(ValueError, "Alive2"):
            e.mutation(report, HASH, True)
        z3["Zero_step"]["queries"]["before"] = "unknown"
        with self.assertRaisesRegex(ValueError, "solver"):
            e.mutation(report, HASH, True)

    def test_parallel_instrumentation_and_race_witness(self):
        from runtime import parallel as probe
        message = ("WARNING: ThreadSanitizer: data race\nWrite of size 4 at 0x1010 by main thread:\n"
                   "Previous write of size 4 at 0x1010 by thread T1:\nSUMMARY: ThreadSanitizer: data race\n")
        def control(args, code, log):
            return dict(status=e.DYNAMIC, flags=probe.flags("thread"), artifact_sha256=OTHER,
                        arguments=args, source_sha256=e.sha(e.ROOT / "qa/runtime/race.c"),
                        runs=[dict(exit=code, diagnostic=log, log_sha256=probe.digest(log.encode()),
                                   stdout_sha256=probe.digest(b"")) for _ in range(probe.CONTROL_RUNS)])
        controls = {"thread-race": control([], 86, message), "thread-ordered": control(["ordered"], 0, "")}
        cases = {}
        for name in probe.CASES:
            tool, case = name.split("-")
            cases[name] = dict(status=e.DYNAMIC, flags=probe.flags(tool), exit=0, artifact_sha256=HASH,
                               log_sha256=probe.digest(probe.OUTPUTS[case]),
                               instrumented=["scheduler"] if case == "runtime" else ["range", "scheduler"])
        options = dict(TSAN_OPTIONS="halt_on_error=1:exitcode=86", ASAN_OPTIONS="halt_on_error=1",
                       UBSAN_OPTIONS="halt_on_error=1")
        data = dict(kind="parallel-sanitizers", compiler_sha256=HASH, input_ir_sha256=OTHER,
                    cases=cases, controls=controls, options=options,
                    status=e.DYNAMIC, passed=4, failed=0)
        e.parallel(data, HASH)
        for delta in [dict(instrumented=["scheduler"]), dict(exit=86), dict(log_sha256=HASH),
                      dict(flags=probe.flags("address"))]:
            altered = copy.deepcopy(data)
            altered["cases"]["thread-program"].update(delta)
            with self.assertRaises(ValueError):
                e.parallel(altered, HASH)
        for delta in [dict(diagnostic=""), dict(exit=0), dict(log_sha256=HASH)]:
            bad = copy.deepcopy(data)
            bad["controls"]["thread-race"]["runs"][-1].update(delta)
            with self.assertRaises(ValueError):
                e.parallel(bad, HASH)
        with self.assertRaises(ValueError):
            e.parallel(dict(data, controls={"thread-race": controls["thread-race"]}), HASH)
        for delta in (dict(artifact_sha256=HASH), dict(source_sha256=HASH), dict(arguments=[]),
                      dict(runs=controls["thread-ordered"]["runs"][:-1]),
                      dict(runs=controls["thread-race"]["runs"])):
            bad = copy.deepcopy(data)
            bad["controls"]["thread-ordered"].update(delta)
            with self.assertRaises(ValueError):
                e.parallel(bad, HASH)
