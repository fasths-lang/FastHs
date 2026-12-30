"""Collect raw, checked evidence for three revisions on one Linux host."""
import hashlib
import json
import os
from pathlib import Path
import platform
import random
import sys
import time

from bench.verified_pair import certificate, sha
from . import probes
from .workloads import cases

ROLES = ("base", "anchor", "candidate")
SEEDS = (58739, 85313)
FLAGS = ("-O2", "-march=x86-64", "--json")
COMPILER_PHASES = ("verified-build", "verify-ir", "self-ir")


def repetitions(suite, phase):
    if suite == "smoke":
        return 1, 2
    if phase in ("self-ir", "verified-build"):
        return 1, 3
    return 2, 15


def blocks(suite, phase, action):
    """A pair is always drawn from the same randomized three-way block."""
    warmups, trials = repetitions(suite, phase)
    rows = []
    for seed in SEEDS:
        rng = random.Random(seed)
        for index in range(-warmups, trials):
            order = list(ROLES)
            rng.shuffle(order)
            measurements = {role: action(role) for role in order}
            rows.append(dict(seed=seed, block=index, order=order, values=measurements))
    return rows


def timed(command, work, **kwargs):
    rss = work / "rss"
    rss.unlink(missing_ok=True)
    start = time.perf_counter_ns()
    proc = probes.run(["/usr/bin/time", "-f", "%M", "-o", rss, *command], **kwargs)
    elapsed = time.perf_counter_ns() - start
    peak = int(rss.read_text())
    if elapsed <= 0 or peak <= 0:
        raise ValueError("missing elapsed time or peak RSS")
    return proc, dict(wall_ns=elapsed, rss_kib=peak)


def validate_queries(report):
    # These fixtures include an intentional satisfiable reachability witness.
    expected = {"allocator rounding": "unsat", "allocator bounds": "unsat",
                "allocator fast path reachable": "sat"}
    if report["status"] != "proven" or not expected.keys() <= {
            q["property"] for q in report["queries"] if q["entry"] == "fh_alloc"}:
        raise ValueError("incomplete verification")
    for q in report["queries"]:
        wanted = expected.get(q["property"], "unsat") if q["entry"] == "fh_alloc" else "unsat"
        if q["result"] != wanted:
            raise ValueError("unexpected verification result for " + q["property"])


def build(root, source, binary, work, env):
    binary.unlink(missing_ok=True)
    binary.with_suffix(".ll").unlink(missing_ok=True)
    recursion = ["--recursion-limit=64"] if source.stem == "fib" else []
    proc, metrics = timed([root / "bin/fhs", *FLAGS, *recursion, source, "-o", binary],
                          work, cwd=root, env=dict(env, FASTHS_DIR=str(root)))
    report = json.loads(proc.stdout)
    validate_queries(report)
    verified = certificate(report, source, binary)
    return metrics, verified, list(report["native_stack"]["entries"]["fast_main"]["frames"])


def text_bytes(binary):
    sections = probes.run(["llvm-size", "-A", binary]).stdout.splitlines()
    size, = [int(s.split()[1]) for s in sections if s.split()[:1] == [b".text"]]
    if size <= 0:
        raise ValueError("empty executable section")
    return size


def compiler_costs(suite, roots, source, sample, work, env):
    # A fixed IR separates driver / proof cost from code generation and linking.
    ir = work / "anchor/loop.ll"
    source_hash, ir_hash = sha(source), sha(ir)
    fixed = roots["anchor"]
    hashes = {}

    def verify(role):
        driver = roots[role] / "tools/verify/driver.py"
        result, metrics = timed([sys.executable, "-I", "-B", driver, "--source", source,
                                 "--ir", ir, "--ir-only", "--json", "--"], work, env=env)
        report = json.loads(result.stdout)
        validate_queries(report)
        if (report["source_sha256"] != source_hash or report["ir_sha256"] != ir_hash
                or report["binary_written"]):
            raise ValueError("unexpected input or output in IR verification")
        return dict(metrics, queries=len(report["queries"]))

    def compile_verified(role):
        out = work / "fresh"
        metrics, proof, _ = build(roots[role], source, out, work, env)
        probes.check_output(probes.run([out], sample.stdin, env=probes.RUNTIME_ENV), sample)
        return dict(metrics, certificate=proof)

    def self_ir(role):
        # Pin the self-hosting corpus and libraries even across source changes.
        out = work / "self.ll"
        out.unlink(missing_ok=True)
        _, metrics = timed([roots[role] / "bin/fhs", "-O1", "-S", "--pool=4294967296",
                            "-isrc", "src/Main.hs", "-o", out], work, cwd=fixed,
                           env=dict(env, FASTHS_DIR=str(fixed)))
        probes.run(["opt", "-passes=verify", "-disable-output", out])
        with out.open("rb") as ir_file:
            if not any(line.startswith(b"define i32 @fast_main(") for line in ir_file):
                raise ValueError("self-hosting output has no fast_main definition")
        digest = sha(out)
        if digest != hashes.setdefault(role, digest):
            raise ValueError(f"unstable self-hosting IR for {role}")
        return dict(metrics, ir_sha256=digest, ir_bytes=out.stat().st_size)

    results = {}
    for phase, action in zip(COMPILER_PHASES, (compile_verified, verify, self_ir), strict=True):
        print("Compiler:", phase, flush=True)
        results[phase] = blocks(suite, phase, action)
    return results


def environment():
    tools = [probes.CLANG, "llvm-mca", "llvm-size", "opt", "valgrind"]
    versions = {tool: next(s for s in probes.run([tool, "--version"]).stdout.decode().splitlines()
                           if "version" in s or "valgrind-" in s) for tool in tools}
    if any("version 18.1.3" not in versions[t] for t in tools[:-1]) or (
            versions["valgrind"] != "valgrind-3.22.0"):
        raise ValueError(f"unexpected measurement tools: {versions}")
    cpu = next(line.split(":")[-1].strip() for line in Path("/proc/cpuinfo").read_text().splitlines()
               if line.startswith("model name"))
    return dict(host=platform.platform(), cpu=cpu, affinity=sorted(os.sched_getaffinity(0)),
                os=platform.freedesktop_os_release()["PRETTY_NAME"], libc=platform.libc_ver(),
                image=os.environ.get("ImageVersion"), simd="baseline", hw="off",
                runtime_env=probes.RUNTIME_ENV, relocated_valgrind="VALGRIND_LIB" in os.environ,
                versions=versions, python=platform.python_version(), flags=FLAGS, cache=probes.CACHE,
                model_flags=probes.MODEL_FLAGS, iterations=probes.ITERATIONS, seeds=SEEDS)


def sample_info(sample):
    return dict(input=sample.stdin.decode().strip(), input_sha256=hashlib.sha256(sample.stdin).hexdigest(),
                expected_sha256=hashlib.sha256(sample.stdout).hexdigest())


def measure(suite, roots, work, host):
    env = {**os.environ, **probes.RUNTIME_ENV}
    env.pop("FASTHS_DIR", None)
    programs, inputs, runs = {}, {}, {}
    data = dict(suite=suite, environment=host, programs=programs, inputs=inputs, runs=runs,
                compilers={k: sha(v / "bin/fhs") for k, v in roots.items()})
    sources = roots["candidate"] / "bench/fasths"
    for role in ROLES:
        (work / role).mkdir()
    matrix = cases(suite)
    for name in sorted({case.program for case in matrix}):
        print("Certify and probe:", name, flush=True)
        source = sources / (name + ".hs")
        program = programs[name] = dict(source_sha256=sha(source), builds={})
        for role in ROLES:
            root = roots[role]
            binary = work / role / name
            metrics, proof, frames = build(root, source, binary, work, env)
            program["builds"][role] = dict(certificate=proof, text_bytes=text_bytes(binary),
                                           build=metrics, models={})
            if name in probes.KERNELS:
                for cpu in probes.CPUS:
                    program["builds"][role]["models"][cpu] = probes.model(binary, cpu)
            tracked, marked = probes.tracked_build(root, binary)
            for case in (c for c in matrix if c.program == name):
                info = inputs.setdefault(case.name, dict(program=name, probe=sample_info(case.probe),
                                                         timed=sample_info(case.timed), profiles={}))
                cache = probes.cachegrind(binary, case.probe, frames, env)
                memory = probes.allocations(tracked, case.probe, probes.RUNTIME_ENV, marked)
                info["profiles"][role] = dict(cache=cache, memory=memory)
    for case in matrix:
        print("Paired executions:", case.name, flush=True)

        def execute(role):
            result, metrics = timed(["./" + case.program], work, cwd=work / role,
                                    env=probes.RUNTIME_ENV, data=case.timed.stdin)
            probes.check_output(result, case.timed)
            return metrics

        runs[case.name] = blocks(suite, "native", execute)
    sample = next(c.probe for c in matrix if c.name == "loop")
    data["compiler_runs"] = compiler_costs(suite, roots, sources / "loop.hs", sample, work, env)
    return data
