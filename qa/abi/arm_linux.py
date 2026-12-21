"""Run the FastHs compiler and ABI probes under qemu-aarch64 on Linux x86-64.

Cross-linking the host's Probe.ll would preserve the wrong C ABI. Only the
compiler IR is shared. The emulated compiler must regenerate its own IR and
its probe signatures must agree with AArch64 Clang.
"""
import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import platform
import subprocess
import sys

import check as abi
sys.path.insert(0, str(abi.ROOT/"tests"))
import library_extensions as library


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def main(root, out, report):
    cmdlog = out/"commands.jsonl"

    def run(*argv, data=b"", rc=0, expected=None, err=None, cwd=abi.ROOT):
        with cmdlog.open("a") as log:
            print(json.dumps(list(map(str, argv))), file=log)
        # bootstrap-check uses relative names in embedded diagnostic strings.
        proc = subprocess.run(argv, cwd=cwd, env=dict(os.environ, FASTHS_DIR="."),
                              input=data, capture_output=True, timeout=360)
        require(proc.returncode == rc and (expected is None or proc.stdout == expected)
                and (err is None or proc.stderr == err),
                f"{argv}: exit {proc.returncode} stdout={proc.stdout[:500]!r} stderr={proc.stderr[:1200]!r}")
        return proc.stdout

    require(platform.system() == "Linux" and platform.machine() == "x86_64", "requires Linux x86-64")
    sysroot = root/"usr/aarch64-linux-gnu"
    gcc = root/"usr/lib/gcc-cross/aarch64-linux-gnu/13"
    qemu = [root/"usr/bin/qemu-aarch64-static", "-L", sysroot, "-s", "268435456"]
    triple = "aarch64-linux-gnu"
    cc = [abi.CLANG, "--target="+triple, "-Wno-override-module", "-ffunction-sections",
          "-fdata-sections", "-fno-stack-protector", "-fno-builtin"]
    flags = ["--sysroot="+str(root), "--gcc-toolchain="+str(root/"usr"),
             "-isystem", sysroot/"include", "-B"+str(gcc), "-B"+str(sysroot/"lib")]
    link = [*flags, "-L"+str(gcc), "-L"+str(sysroot/"lib"),
            "--ld-path="+str(root/"usr/bin/ld.lld-18"), "-Wl,--gc-sections"]
    report.update(target=triple, qemu=run(qemu[0], "--version").decode().splitlines()[0],
                  clang=run(abi.CLANG, "--version").decode().splitlines()[0],
                  compiler_ir=abi.sha(Path("bin/fhs.ll")), checks=[])
    fhs = out/"fhs"
    run(*cc, "-O1", "-c", "bin/fhs.ll", "-o", out/"compiler.o")
    # The static 4 GiB pool puts some globals beyond ADRP reach. Use
    # inline atomics so libgcc's outline LSE helper needs no relocation.
    run(*cc, *link, "-O1", "-mcmodel=large", "-fno-pic", "-no-pie", "-mno-outline-atomics",
        "-DFAST_POOL_SIZE=4294967296ULL", out/"compiler.o", "rt/fastrt.c", "rt/fhs_winenv.c", "-o", fhs)
    run(*qemu, fhs, "-O1", "-S", "--pool=4294967296", "-isrc", "src/Main.hs", "-o", out/"stage.ll")
    report.update(compiler=abi.sha(fhs), stage=abi.sha(out/"stage.ll"))
    require(report["stage"] == report["compiler_ir"], "ARM self-host IR differs")
    print("QEMU ARM compiler fixed point", report["stage"], flush=True)
    abi.instrument_copy(out)
    config = json.loads((abi.HERE/"probes.json").read_text())
    names = {**dict.fromkeys(config["imports"], True), **dict.fromkeys(config["exports"], False)}
    ref = run(*cc, "-O0", "-ffreestanding", "-S", "-emit-llvm", abi.HERE/"probe.c", "-o", "-")
    expected = abi.signatures(ref.decode(), names, True)
    report["signatures"] = expected
    (out/"c.ll").write_bytes(ref)
    nums, cases = library.fixtures()
    refs = [library.numeric(*pair) for pair in nums]
    workloads = {"numbers": (nums*3, refs*3, [], 0), "trim": ([], [], cases, 0),
                 "audio": ([], [], [], 65536)}
    run(*cc, *flags, "-O2", "-Dmain=fast_rt_unused_main", "-c", "rt/fastrt.c", "-o", out/"rt.o")
    for level in abi.LEVELS:
        d = out/level[1:]
        d.mkdir()
        # A signature mismatch must be detected even if the observed
        # byte happens to have zero high bits on this machine.
        run(abi.FHS, level, "-S", abi.HERE/"Probe.hs", "-o", d/"host.ll")
        host = abi.signatures((d/"host.ll").read_text(), names, False)
        require(host["abi_invert"] != expected["abi_invert"], "wrong-host control went undetected")
        run(*qemu, fhs, level, "-S", abi.HERE/"Recursive.hs", "-o", d/"invalid.ll",
            rc=1, expected=b"", err=b"error: recursive newtype: Main.Bad\n")
        require(not (d/"invalid.ll").exists(), "emitted invalid recursive type")
        results = {"level": level, "recursive_type_rejected": True, "wrong_host_rejected": True,
                   "artifacts": {}, "marshal": []}
        report["checks"].append(results)
        for label, source, extra, inputs in (
            ("probe", abi.HERE/"Probe.hs", [], [abi.HERE/"probe.c", "rt/fastrt.c"]),
            ("marshal", abi.HERE/"Marshal.hs", ["-i"+str(out)], [abi.HERE/"watch_copy.c", "rt/fastrt.c"]),
            ("visit", "examples/interop/Visit.hs", [], ["-Iexamples/interop", abi.HERE/"visit.c", out/"rt.o"]),
            ("library", library.SRC, ["--recursion-limit=4096"], ["rt/fastrt.c", "-lm"]),
        ):
            ir = d/(label+".ll")
            run(*qemu, fhs, level, "-S", *extra, source, "-o", ir)
            if label == "probe":
                require(abi.signatures(ir.read_text(), names, False) == expected, "wrong C ABI")
            run(*cc, *link, level, ir, *inputs, "-o", d/label)
            results["artifacts"][label] = dict(ir=abi.sha(ir), binary=abi.sha(d/label))
        run(*qemu, d/"probe", expected=abi.OUTPUT, err=b"")
        run(*qemu, d/"visit", expected=b"", err=b"")
        for i, (name, stdout, stderr) in enumerate(abi.CASES):
            run(*qemu, d/"marshal", data=f"{i}\n".encode(), rc=int(bool(stderr)), expected=stdout, err=stderr)
            results["marshal"].append(name)
        results["library"] = {}
        for name, (rows, expected_output, stats, frames) in workloads.items():
            folder = d/(name+"-run")
            folder.mkdir()
            stream = library.request(rows, stats, frames)
            raw = run(*qemu, d/"library", cwd=folder, data=stream, err=b"")
            (folder/"stdout").write_bytes(raw)
            pcm = (folder/"mono.pcm").read_bytes()
            errors = library.verify(raw, pcm, expected_output, stats, frames)
            results["library"][name] = dict(input=sha256(stream).hexdigest(),
                                            output=sha256(raw+pcm).hexdigest(),
                                            max_budget_fraction=errors)
        print(level, "signatures, recursive type, wrong-host control, ABI, visit and",
              len(abi.CASES), "marshal cases, numerical and PCM references passed", flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tools", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args()
    tools, folder = args.tools.resolve(), args.out.resolve()
    folder.mkdir(parents=True, exist_ok=False)
    os.chdir(abi.ROOT)
    record = {"scope": "Linux AArch64 user-mode emulation, no native stack certificate", "status": "failed"}
    try:
        main(tools, folder, record)
        record["status"] = "passed"
    finally:
        (folder/"report.json").write_text(json.dumps(record, indent=2)+"\n")
