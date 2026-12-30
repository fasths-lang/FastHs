"""Compile and execute native C ABI probes. A missing target is never a pass."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
CLANG = os.environ.get("CLANG", "clang")
LEVELS = ("-O0", "-O1", "-O2")
OUTPUT = b"-128\n-32768\n255\n65535\n253\n-258\n-127\n-258\n1\n87\n0\n"


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(cmd, home=ROOT, data=b""):
    env = dict(os.environ, FASTHS_DIR=str(home))
    if cmd[0] == FHS:
        # The recursive-newtype control and instrumented Marshal use legacy IO.
        env["FASTHS_COMPAT_FLAGS"] = "--allow-io --legacy-regions"
    return subprocess.run(cmd, env=env, cwd=ROOT, input=data, capture_output=True, timeout=90)


def observe(report, name, proc, stdout=b"", stderr=b"", code=0, artifact=None):
    ok = (proc.returncode, proc.stdout, proc.stderr) == (code, stdout, stderr)
    row = {"name": name, "status": "dynamically_tested" if ok else "failed",
           "exit": proc.returncode}
    if artifact is not None and artifact.is_file():
        row["artifact_sha256"] = sha(artifact)
    if not ok:
        row["detail"] = f"expected {(code, stdout, stderr)!r}, got {(proc.returncode, proc.stdout, proc.stderr)!r}"[:3000]
    report["checks"].append(row)
    return ok


def validate_compile_report(data, digest, exports):
    """Require one JSON report for this binary and every expected public entry."""
    try:
        result = json.loads(data)
        stack, summary = result["native_stack"], result["resource_summary"]
        expected = {"fast_main", *exports}
        if (result["status"] != "proven" or result["binary_written"] is not True
                or result["binary_sha256"] != digest or stack["status"] != "proven"
                or set(stack["entries"]) != expected or set(summary) != expected):
            raise RuntimeError("ABI compiler certificate does not match the binary or public entries")
        for name in expected:
            entry, frame = summary[name], stack["entries"][name]
            if (entry["native_stack_bytes"] != frame["bytes"] or entry["call_depth"] != frame["call_depth"]
                    or (name in exports and (entry["status"] != "proven" or entry["no_alloc"] is not True
                                             or entry["region_bytes"] != 0))):
                raise RuntimeError(f"inconsistent ABI resource report for {name}")
    except (ValueError, KeyError, TypeError) as error:
        raise RuntimeError("invalid ABI compiler certificate") from error


def build(report, name, directory, level, sources, home=ROOT, exports=()):
    binary = directory / (name + level + EXT)
    proc = run([FHS, "--json", level, *sources, "-o", binary], home)
    if proc.returncode or proc.stderr:
        observe(report, name + level + "/compile", proc, artifact=binary)
        return None
    if not binary.is_file():
        raise RuntimeError(f"compiler returned success without {binary.name}")
    digest = sha(binary)
    validate_compile_report(proc.stdout, digest, exports)
    report["checks"].append({"name": name + level + "/compile", "status": "dynamically_tested",
                             "exit": proc.returncode, "artifact_sha256": digest})
    return binary


def signatures(ir, names, c_side):
    """Compare narrow argument and result attributes with Clang's C lowering."""
    def value(item):
        fields = item.split()
        types = [x for x in fields if x in {"i8", "i16", "i32", "i64", "float", "double", "ptr"}]
        attributes = [x for x in fields if x in ("signext", "zeroext")]
        if len(types) != 1 or len(attributes) > 1:
            raise RuntimeError(f"unsupported probe signature {item!r}")
        return " ".join(types + attributes)

    results = {}
    pattern = r"^(define|declare) (.+?) @(abi_\w+)\(([^)]*)\)"
    for kind, result, symbol, arguments in re.findall(pattern, ir, re.MULTILINE):
        if symbol in results or symbol not in names or (kind == "define") != (names[symbol] == c_side):
            raise RuntimeError(f"unexpected declaration {symbol}")
        results[symbol] = [value(result), *[value(a) for a in arguments.split(",") if a]]
    if set(results) != set(names):
        raise RuntimeError(f"missing ABI probes {set(names) - set(results)}")
    return results


def probe(report, directory):
    contract = json.loads((HERE / "probes.json").read_text(encoding="utf-8"))
    names = {name: True for name in contract["imports"]}
    names.update({name: False for name in contract["exports"]})
    clang = run([CLANG, "-ffreestanding", "-O0", "-S", "-emit-llvm", HERE / "probe.c", "-o", "-"])
    clang.check_returncode()
    expected = signatures(clang.stdout.decode(), names, True)
    report["c_signatures"] = expected
    report["probe_contract_sha256"] = sha(HERE / "probes.json")
    for level in LEVELS:
        invalid = directory / ("invalid" + level + ".ll")
        proc = run([FHS, level, "-S", HERE / "Recursive.hs", "-o", invalid])
        observe(report, "abi" + level + "/recursive-newtype", proc,
                stderr=b"error: recursive newtype: Main.Bad\n", code=1)
        if invalid.exists():
            raise RuntimeError("recursive FFI type emitted an artifact")
        binary = build(report, "abi", directory, level, [HERE / "Probe.hs", HERE / "probe.c"],
                       exports=contract["exports"])
        if binary:
            ir = (directory / ("abi" + level + ".ll")).read_text(encoding="utf-8")
            actual = signatures(ir, names, False)
            row = {"name": "abi" + level + "/signatures",
                   "status": "statically_established" if expected == actual else "failed"}
            if actual != expected:
                row["actual"] = actual
            report["checks"].append(row)
            observe(report, "abi" + level + "/call-return", run([binary]), OUTPUT)


# Each entry is (probe name, exact stdout for success, exact diagnostic for panic).
CASES = [
    ("grow-shrink-alignment", b"42\n42\n0\n1\n1\n0\n123\n0\n25\n4\n0\n0\n", b""),
    ("negative-malloc", b"", b"negative allocation size\n"),
    ("header-overflow", b"", b"allocation size overflow\n"),
    ("zero-alignment", b"", b"invalid allocation alignment\n"),
    ("odd-alignment", b"", b"invalid allocation alignment\n"),
    ("alignment-overflow", b"", b"allocation size overflow\n"),
    ("negative-count", b"", b"negative array length\n"),
    ("count-overflow", b"", b"array size overflow\n"),
    ("terminator-overflow", b"", b"array size overflow\n"),
    ("negative-realloc", b"", b"negative allocation size\n"),
    ("realloc-overflow", b"", b"array size overflow\n"),
    ("copy-overflow", b"", b"array size overflow\n"),
    ("offset-underflow", b"", b"array size overflow\n"),
    ("copy-control", b"", b"unexpected copy extent\n"),
    ("header-one-short", b"", b"region capacity exceeded\n"),
    ("header-exact", b"1\n", b""),
    ("move-overflow", b"", b"array size overflow\n"),
    ("alloca-terminator-overflow", b"", b"array size overflow\n"),
    ("negative-alignment", b"", b"invalid allocation alignment\n"),
    ("negative-calloc", b"", b"negative allocation size\n"),
    ("realloc-terminator-overflow", b"", b"array size overflow\n"),
]


def instrument_copy(directory):
    # Observe the actual copy arguments in a private source module. Keep
    # both the original allocator operations and the trusted runtime. The
    # normal publication checks cover the observer as a C link input too.
    module = Path("Foreign/Marshal/Buffer.hs")
    src = (ROOT / "lib" / module).read_text(encoding="utf-8")
    call = re.compile(r"IO \(\\w -> primCopyMem (.+) w\)")
    instrumented, count = call.subn(r"observedCopy \1", src)
    if count != 1 or src.count("primCopyMem") != 1:
        raise RuntimeError(f"expected a single copy site in {module}")
    instrumented += r"""
foreign import ccall "abi_check_copy" checkCopy :: Int -> Int -> Effect [Foreign] ()
observedCopy :: Int -> Int -> Int -> IO ()
observedCopy dst src n = do
  checkCopy src n
  IO (\w -> primCopyMem dst src n w)
"""
    (directory / module).parent.mkdir(parents=True)
    (directory / module).write_text(instrumented, encoding="utf-8")


def marshal(report, directory):
    instrument_copy(directory)
    for level in LEVELS:
        binary = build(report, "marshal", directory, level,
                       [f"-i{directory}", HERE / "Marshal.hs", HERE / "watch_copy.c"])
        if binary:
            for index, (name, stdout, stderr) in enumerate(CASES):
                proc = run([binary], directory, f"{index}\n".encode())
                observe(report, "marshal" + level + "/" + name, proc, stdout, stderr, int(bool(stderr)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", type=Path, required=True)
    args = parser.parse_args()
    args.report.parent.mkdir(parents=True, exist_ok=True)
    report = {"status": "pending", "platform": platform.system(), "machine": platform.machine(),
              "target": None, "levels": LEVELS, "checks": [], "passed": 0, "failed": 0}
    args.report.write_text(json.dumps(report), encoding="utf-8")
    try:
        if not FHS.is_file() or not shutil.which(CLANG):
            raise FileNotFoundError(f"requires {FHS} and {CLANG}")
        report["compiler_sha256"] = sha(FHS)
        target = run([CLANG, "-dumpmachine"])
        target.check_returncode()
        report["target"] = target.stdout.decode().strip()
        if (report["platform"], report["machine"].lower()) not in {
                ("Linux", "x86_64"), ("Darwin", "arm64"), ("Windows", "amd64")}:
            report["status"] = "unsupported"
        else:
            with tempfile.TemporaryDirectory(prefix="fasths-abi-") as tmp:
                probe(report, Path(tmp))
                marshal(report, Path(tmp))
            required = len(LEVELS) * (5 + len(CASES))
            report["status"] = "dynamically_tested" if len(report["checks"]) == required else "failed"
    except (OSError, RuntimeError, subprocess.SubprocessError) as error:
        report["detail"] = str(error)
        if not isinstance(error, FileNotFoundError) or report["checks"]:
            report["status"] = "failed"
    report["passed"] = sum(c["status"] in ("dynamically_tested", "statically_established") for c in report["checks"])
    report["failed"] = len(report["checks"]) - report["passed"]
    if report["failed"]:
        report["status"] = "failed"
    args.report.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"ABI {report['status']}, {report['passed']} passed, {report['failed']} failed ({args.report})")
    return 0 if report["status"] == "dynamically_tested" else 1


if __name__ == "__main__":
    raise SystemExit(main())
