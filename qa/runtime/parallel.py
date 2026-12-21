"""Verify the four Linux parallel sanitizer executions from a fresh directory."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]
FHS = ROOT / "bin/fhs"
PASS = "dynamically_tested"
FLAGS = {"address": "-fsanitize=address,undefined", "thread": "-fsanitize=thread"}
OUTPUTS = {"runtime": b"parallel runtime OK\n", "program": b"parallel SIMD OK\n"}
CONTROL_RUNS = 8
CONTROLS = {"thread-race": [], "thread-ordered": ["ordered"]}
CASES = [f"{tool}-{case}" for tool in FLAGS for case in OUTPUTS]


def require(ok, detail):
    if not ok:
        raise ValueError(detail)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def flags(tool):
    return ["-O1", "-g", "-pthread", "-fno-omit-frame-pointer", FLAGS[tool], "-fno-sanitize-recover=all"]


def environment(folder):
    # Keep output on stderr and do not inherit suppressions or recovery settings.
    env = {k: v for k, v in os.environ.items() if not k.endswith(("SAN_OPTIONS", "SAN_SYMBOLIZER_PATH"))}
    env.update(LC_ALL="C", FASTHS_PARALLEL_DIR=str(folder), TSAN_OPTIONS="halt_on_error=1:exitcode=86",
               ASAN_OPTIONS="halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1")
    if "detect_leaks=0" in os.environ.get("ASAN_OPTIONS", "").split(":"):
        env["ASAN_OPTIONS"] += ":detect_leaks=0"
    symbolizer = shutil.which("llvm-symbolizer")
    if symbolizer:
        env["TSAN_SYMBOLIZER_PATH"] = symbolizer
    else:
        env["TSAN_OPTIONS"] += ":symbolize=0"
    return env


def check_control(code, log):
    finding = b"WARNING: ThreadSanitizer: data race"
    records = re.findall(rb"^[ \t]*(Write|Previous write) of size 4 at (0x[0-9a-f]+) by "
                         rb"(main thread|thread T1):[ \t]*$", log, re.M)
    require(code == 86 and log.count(finding) == log.count(b"WARNING:") == 1
            and log.count(b"SUMMARY: ThreadSanitizer: data race") == 1
            and len(records) == 2 and records[0][0] == b"Write" and records[1][0] == b"Previous write"
            and records[0][1] == records[1][1] and {r[2] for r in records} == {b"main thread", b"thread T1"}
            and b"ERROR:" not in log and b"FATAL:" not in log,
            f"missing or unexpected race diagnostic, exit {code}: {log[:1200]!r}")


def check_command(argv, cc, folder, tool, case):
    sources = (["tests/parallel_runtime.c"] if case == "runtime" else
               ["-Wno-override-module", "-DFAST_POOL_SIZE=8388608ULL",
                str(folder / (tool + ".ll")), "rt/fastrt.c", "rt/parallel.c"])
    expected = [cc, *flags(tool), *sources, "-o", str(folder / f"{tool}-{case}")]
    require(argv == expected, f"unexpected sanitizer compile command: {argv}")


def check_ir(ir, instrumented, tool):
    expected, n = re.subn(r"^(define .*)\{$", rf"\1sanitize_{tool} {{", ir, flags=re.M)
    require(expected == instrumented and n == len(re.findall(r"^\s*define\b", ir, re.M))
            and re.search(r"^define .*@range\.", ir, re.M), "missing SIMD sanitizer attributes")


def check_instrumentation(disassembly, tool, case):
    # Linking the sanitizer runtime alone gives no evidence of checked accesses.
    bodies = re.findall(rb"^[0-9a-f]+ <(execute|schedule|worker_main|range\.[^>]+)>:\n((?:[ \t]+[^\n]+\n)+)",
                        disassembly, re.M)
    pattern = (rb"<__tsan_(?:unaligned_)?(read|write)" if tool == "thread" else
               rb"<__asan_report_(load|store)")
    scopes = {"scheduler": set()}
    if case == "program":
        scopes["range"] = set()
    for symbol, body in bodies:
        key = "range" if symbol.startswith(b"range.") else "scheduler"
        if key in scopes:
            scopes[key].update(re.findall(pattern, body))
    if tool == "address":
        require(any(not sym.startswith(b"range.") and b"<__ubsan_handle_" in body for sym, body in bodies),
                "scheduler lacks UBSan checks")
    require(all(len(v) == 2 for v in scopes.values()), f"unchecked accesses: {scopes}")
    return sorted(scopes)


def check_case(code, log, case):
    require(code == 0 and log == OUTPUTS[case], f"exit {code}, unexpected output: {log[:1200]!r}")


def run(folder, report):
    env = environment(folder)
    cc = env.get("CLANG", "clang")

    def launch(cmd, timeout=60):
        return subprocess.run(cmd, cwd=ROOT, capture_output=True, env=env,
                              stdin=subprocess.DEVNULL, timeout=timeout)

    report.update(compiler_sha256=digest(FHS.read_bytes()),
                  options={k: v for k, v in env.items() if k.endswith("SAN_OPTIONS")})
    control = folder / "race"
    source = ROOT / "qa/runtime/race.c"
    source_hash = digest(source.read_bytes())
    build = launch([cc, *flags("thread"), "qa/runtime/race.c", "-o", control])
    require(build.returncode == 0 and not build.stderr, f"TSan control build: {build.stderr[:1200]!r}")
    image_hash = digest(control.read_bytes())
    for name, arguments in CONTROLS.items():
        row = report["controls"][name]
        row.update(artifact_sha256=image_hash, source_sha256=source_hash,
                   flags=flags("thread"), arguments=arguments, runs=[])
        for _ in range(CONTROL_RUNS):
            probe = launch([control, *arguments], timeout=15)
            row["runs"].append(dict(exit=probe.returncode, log_sha256=digest(probe.stderr),
                                    stdout_sha256=digest(probe.stdout), diagnostic=probe.stderr.decode()))
            require(not probe.stdout, "unexpected TSan control output")
            if name == "thread-race":
                check_control(probe.returncode, probe.stderr)
            else:
                require(probe.returncode == 0 and not probe.stderr, "ordered TSan control failed")
        require(digest(control.read_bytes()) == image_hash and digest(source.read_bytes()) == source_hash,
                "TSan control changed")
        row["status"] = PASS

    script = launch(["sh", "tests/sanitize_parallel.sh"], timeout=420)
    print((script.stdout + script.stderr).decode(errors="replace"), end="")
    require((folder / "input.ll").is_file(), f"no generated SIMD IR: {script.stderr[:1200]!r}")
    ir = (folder / "input.ll").read_bytes()
    report["input_ir_sha256"] = digest(ir)
    for name in CASES:
        tool, case = name.split("-")
        row = report["cases"][name]
        image = folder / name
        require(image.with_suffix(".exit").is_file(), f"missing {name} execution")
        try:
            log = image.with_suffix(".log").read_bytes()
            argv = image.with_suffix(".argv").read_text().split("\0")
            require(argv.pop() == "", "truncated compiler arguments")
            row.update(exit=int(image.with_suffix(".exit").read_text()), log_sha256=digest(log),
                       artifact_sha256=digest(image.read_bytes()), flags=argv[1:7])
            check_command(argv, cc, folder, tool, case)
            check_case(row["exit"], log, case)
            if case == "program":
                check_ir(ir.decode(), (folder / (tool + ".ll")).read_text(), tool)
            asm = launch([env.get("OBJDUMP", "objdump"), "-d", "--no-show-raw-insn", image])
            require(not asm.returncode and not asm.stderr, f"disassembly failed for {name}")
            row["instrumented"] = check_instrumentation(asm.stdout, tool, case)
            row["status"] = PASS
        except ValueError:
            row["status"] = "failed"
            raise
    require(script.returncode == 0 and not script.stderr and
            script.stdout == b"".join(OUTPUTS.values()) * len(FLAGS),
            f"unexpected parallel suite exit {script.returncode} or diagnostics: {script.stderr[:1200]!r}")
    require(report["compiler_sha256"] == digest(FHS.read_bytes()), "compiler changed during run")
    report["status"] = PASS


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", type=Path, required=True)
    path = parser.parse_args().report
    path.parent.mkdir(parents=True, exist_ok=True)
    report = {"kind": "parallel-sanitizers", "status": "pending",
              "controls": {name: {"status": "pending"} for name in CONTROLS},
              "cases": {name: {"status": "pending"} for name in CASES}}
    path.write_text(json.dumps(report))
    try:
        with tempfile.TemporaryDirectory() as folder:
            run(Path(folder), report)
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        report.update(status="pending" if isinstance(error, FileNotFoundError) else "failed", detail=str(error))
        for control in report["controls"].values():
            if control["status"] != PASS:
                control["status"] = report["status"]
                break
        print(error, file=sys.stderr)
    statuses = [row["status"] for row in report["cases"].values()]
    report.update(passed=statuses.count(PASS), failed=statuses.count("failed"))
    path.write_text(json.dumps(report, indent=2) + "\n")
    return {PASS: 0, "failed": 1, "pending": 2}[report["status"]]


if __name__ == "__main__":
    sys.exit(main())
