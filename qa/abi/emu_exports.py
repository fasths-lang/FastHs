"""Cross-link and emulate four exported FastHs functions with a freestanding C caller.

Requires an arm_linux.py result, LLVM 18 and Unicorn. These images have no
OS startup, SDK, system calls or stack certificate. Only abi_exports runs.
"""
import argparse
import json
import os
from pathlib import Path
import struct
import subprocess
import sys

import unicorn as uc
from unicorn import arm64_const as arm, x86_const as x86
import check as abi
from arm_linux import require

sys.path.insert(0, str(abi.ROOT/"tools/verify"))
import native_image


def load_mach(blob, is_arm):
    kind = native_image.MAC_ARM if is_arm else native_image.MAC_X64
    _, _, (text, code) = native_image.mach(blob, kind)
    offset, segment = None, None
    pos = 32
    for _ in range(struct.unpack_from("<I", blob, 16)[0]):
        cmd, length = struct.unpack_from("<II", blob, pos)
        if cmd == 0x80000028:
            offset, = struct.unpack_from("<Q", blob, pos+8)
        if cmd == 0x19 and blob[pos+8:pos+24].rstrip(b"\0") == b"__TEXT":
            segment = struct.unpack_from("<4Q", blob, pos+24)
        pos += length
    require(segment and offset is not None, "missing __TEXT or LC_MAIN")
    base, size, start, length = segment
    require(start == 0 and length <= size <= 1 << 20 and text <= base+offset < text+len(code),
            "bad Mach-O entry")
    return base, blob[:length], base+offset


def load_pe(blob):
    pos, = struct.unpack_from("<I", blob, 60)
    require(blob[:2] == b"MZ" and blob[pos:pos+4] == b"PE\0\0", "not PE")
    cpu, sections, opt, magic = struct.unpack_from("<HH12xH2xH", blob, pos+4)
    require(cpu == 0xaa64 and magic == 0x20b and opt >= 112, "expected PE32+ ARM64")
    entry, base = struct.unpack_from("<I4xQ", blob, pos+24+16)
    for i in range(sections):
        name, size, addr, length, start = struct.unpack_from("<8s4I", blob, pos+24+opt+i*40)
        if name.rstrip(b"\0") == b".text":
            require(addr <= entry < addr+size and size <= length <= 1 << 20 and start+length <= len(blob),
                    "unexpected PE text")
            return base+addr, blob[start:start+length], base+entry
    raise RuntimeError("missing PE text")


def simulate(path, target):
    blob = path.read_bytes()
    is_arm = not target.startswith("x86_64")
    image = load_pe(blob) if "windows" in target else load_mach(blob, is_arm)
    base, data, entry = image
    top = 0x800000
    stop = 0x900000
    if is_arm:
        cpu = uc.Uc(uc.UC_ARCH_ARM64, uc.UC_MODE_ARM)
        sp, pc, result = arm.UC_ARM64_REG_SP, arm.UC_ARM64_REG_PC, arm.UC_ARM64_REG_X0
        cpu.reg_write(arm.UC_ARM64_REG_LR, stop)
    else:
        cpu = uc.Uc(uc.UC_ARCH_X86, uc.UC_MODE_64)
        sp, pc, result = x86.UC_X86_REG_RSP, x86.UC_X86_REG_RIP, x86.UC_X86_REG_RAX
    cpu.mem_map(base, (len(data)+4095) & -4096, uc.UC_PROT_READ | uc.UC_PROT_EXEC)
    cpu.mem_write(base, data)
    cpu.mem_map(top-65536, 65536, uc.UC_PROT_READ | uc.UC_PROT_WRITE)
    cpu.mem_map(stop, 4096, uc.UC_PROT_EXEC)
    cpu.reg_write(sp, top if is_arm else top-8)
    if not is_arm:
        cpu.mem_write(top-8, struct.pack("<Q", stop))
    cpu.emu_start(entry, stop, timeout=1_000_000, count=4096)
    require(cpu.reg_read(pc) == stop and cpu.reg_read(sp) == top, "caller did not return cleanly")
    return cpu.reg_read(result)


def test(tools, source, out, report):
    def run(*args):
        with (out/"commands.jsonl").open("a") as log:
            print(json.dumps(list(map(str, args))), file=log)
        return subprocess.check_output(args, timeout=60)

    evidence = json.loads((source/"report.json").read_text())
    require(evidence["status"] == "passed" and evidence["stage"] == abi.sha(Path("bin/fhs.ll")),
            "need the matching Linux ARM64 probe run")
    report.update(compiler_ir=evidence["stage"], unicorn=uc.__version__,
                  clang=run(abi.CLANG, "--version").decode().splitlines()[0], cases=[])
    probes = json.loads((abi.HERE/"probes.json").read_text())
    names = {**dict.fromkeys(probes["imports"], True), **dict.fromkeys(probes["exports"], False)}
    caller = (abi.HERE/"probe.c").read_text()
    controls = [("-384", "-383"), ("!= 247", "!= 246"), ("-2.75", "-2.25"), ("!= -257", "!= -256")]
    sources = [abi.HERE/"probe.c"]
    for i, (before, after) in enumerate(controls, 1):
        require(caller.count(before) == 1, "stale negative control")
        path = out/f"wrong-{i}.c"
        path.write_text(caller.replace(before, after))
        sources.append(path)

    for target in ("arm64-apple-macos11", "x86_64-apple-macos11", "aarch64-pc-windows-msvc"):
        folder = out/target
        folder.mkdir()
        windows = "windows" in target
        cc = [abi.CLANG, "-target", target, "-Wno-override-module", "-ffreestanding",
              "-ffunction-sections", "-fno-stack-protector"]
        ref = run(*cc, "-O0", "-S", "-emit-llvm", sources[0], "-o", "-")
        expected = abi.signatures(ref.decode(), names, True)
        (folder/"c.ll").write_bytes(ref)
        for i, path in enumerate(sources):
            run(*cc, "-O2", "-c", path, "-o", folder/f"c{i}.o")
        for level in abi.LEVELS:
            d = folder/level[1:]
            d.mkdir()
            # Select only after verifying all fixed-width import and export
            # signatures against Clang for this exact target triple.
            ir = source/level[1:]/("probe.ll" if windows else "host.ll")
            require(abi.signatures(ir.read_text(), names, False) == expected, "ABI mismatch "+target)
            run("opt", "-passes=internalize,globaldce", "-internalize-public-api-list="+",".join(probes["exports"]),
                "-S", ir, "-o", d/"exports.ll")
            run(*cc, level, "-c", d/"exports.ll", "-o", d/"exports.o")
            case = {"target": target, "level": level, "ir": abi.sha(ir), "exports": abi.sha(d/"exports.ll"),
                    "runs": []}
            report["cases"].append(case)
            for i in range(len(sources)):
                path = d/f"test-{i}.bin"
                objs = (d/"exports.o", folder/f"c{i}.o")
                if windows:
                    run(tools/"lld-link-18", "/entry:abi_exports", "/subsystem:console",
                        "/nodefaultlib", "/timestamp:0", "/opt:ref", *objs, "/out:"+str(path))
                else:
                    run(tools/"ld64.lld-18", "-arch", target.split("-")[0], "-platform_version",
                        "macos", "11.0", "11.0", "-e", "_abi_exports", "-dead_strip", *objs, "-o", path)
                actual = simulate(path, target)
                case["runs"].append(dict(image=abi.sha(path), expected=i, actual=actual))
                require(actual == i, f"{path}: expected {i} got {actual}")
            print(target, level, "four exports and four wrong-result controls passed", flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tools", type=Path, required=True)
    parser.add_argument("--arm", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    root, source, folder = args.tools.resolve(), args.arm.resolve(), args.out.resolve()
    folder.mkdir(parents=True, exist_ok=False)
    os.chdir(abi.ROOT)
    record = {"scope": "CPU emulation only, no OS or SDK", "status": "failed"}
    try:
        test(root/"usr/bin", source, folder, record)
        record["status"] = "passed"
    finally:
        (folder/"report.json").write_text(json.dumps(record, indent=2)+"\n")
