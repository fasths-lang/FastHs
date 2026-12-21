"""Opt-in AArch64 Linux dispatch test. Needs Clang, a cross sysroot and qemu-aarch64."""
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path

from binary_ops import BYTES, ENV, FHS, ROOT, hash_vectors


def check():
    payload, expected = hash_vectors()
    flags = shlex.split(ENV.get("AARCH64_CLANG_FLAGS", ""))
    qemu = ENV.get("QEMU_AARCH64", "qemu-aarch64")
    with tempfile.TemporaryDirectory() as folder:
        src = Path(folder) / "Main.hs"
        src.write_text(BYTES, encoding="utf-8")
        ir = src.with_suffix(".ll")
        subprocess.run([FHS, "-O2", "-S", src, "-o", ir], env=ENV, check=True)
        mask = src.with_name("mask.c")
        mask.write_text("""
#include <sys/auxv.h>
#include <asm/hwcap.h>
unsigned long __real_getauxval(unsigned long);
unsigned long __wrap_getauxval(unsigned long t) {
    unsigned long v = __real_getauxval(t);
    return t == AT_HWCAP ? v & ~HWCAP_SHA2 : v;
}
""")
        for mode, extra in [("sha2", []), ("masked", [mask, "-Wl,--wrap=getauxval"]),
                            ("portable", ["-DFASTHS_SHA2_SCALAR"])]:
            exe = src.with_name(mode)
            trace = exe.with_suffix(".log")
            subprocess.run([sys.executable, "-I", "-B", ROOT / "tools/verify/driver.py",
                            "--source", src, "--ir", ir, "--", ENV.get("CLANG", "clang"),
                            "--target=aarch64-linux-gnu", *flags, "-static", "-O2",
                            "-Wno-override-module", "-fno-builtin", "-ffunction-sections",
                            "-fdata-sections", "-Wl,--gc-sections", *extra,
                            ir, ROOT / "rt/fastrt.c", "-o", exe], check=True, timeout=90)
            output = subprocess.check_output([qemu, "-cpu", "max", "-d", "in_asm",
                                              "-D", trace, exe], input=payload, timeout=60)
            if output.decode().splitlines() != expected:
                raise AssertionError(mode + " digest mismatch")
            # Some QEMU builds print raw bytes, but still name translated functions.
            trace_text = trace.read_text()
            selected = "sha2_arm" if mode == "sha2" else "sha2_scalar"
            other = "sha2_scalar" if mode == "sha2" else "sha2_arm"
            if "IN: " + selected not in trace_text or "IN: " + other in trace_text:
                raise AssertionError(f"unexpected dispatch for {mode}")
            objdump = ENV.get("AARCH64_OBJDUMP", "aarch64-linux-gnu-objdump")
            instructions = subprocess.check_output([objdump, "-d", "--disassemble=sha2_arm",
                                                     exe], text=True).lower().replace("\t", " ")
            for opcode in ("sha256h ", "sha256h2", "sha256su0", "sha256su1"):
                if (opcode in instructions) != (mode != "portable"):
                    raise AssertionError(f"unexpected {opcode} code generation for {mode}")
            print(f"{mode} dispatch OK, {len(expected)} digest checks")


if __name__ == "__main__":
    check()
