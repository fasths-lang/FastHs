"""Build the five repository host tools, which have recursive parsers.

These trusted tools run outside the bounded application profile. Consume
only the seed or freshly emitted -S output. This is not a driver option.
"""
import gzip
import os
from pathlib import Path
import platform
import subprocess
import sys
import tempfile


TOOLS = {
    "fhs0": ("Main", "fhs_winenv"),
    "fhs": ("Main", "fhs_winenv"),
    "fhsi": ("Fhsi", "fhsi_term"),
    "fhsfmt": ("Fhsfmt", "fhsfmt_fs"),
    "fhsls": ("Fhsls", "fhsls_io", "fhsfmt_fs"),
}


def build(name, pool):
    if sys.platform == "darwin" and platform.machine().lower() != "arm64":
        raise SystemExit("FastHs requires native Apple Silicon (arm64) on macOS")
    module, *helpers = TOOLS[name]
    source = f"src/{module}.hs"
    suffix = ".exe" if os.name == "nt" else ""
    output = Path("bin") / (name + suffix)
    level = "-O1" if module == "Main" else "-O2"
    flags = [level, "-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
             "-ffunction-sections", "-fdata-sections"]
    if os.name == "nt":
        flags.extend(["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt", "-Xlinker", "/OPT:REF",
                      "-Xlinker", "/STACK:268435456"])
    elif sys.platform == "darwin":
        flags.extend(["-Wl,-dead_strip", "-Wl,-stack_size,0x10000000"])
    else:
        flags.append("-Wl,--gc-sections")
        if module == "Main" and platform.machine() == "x86_64" and pool >= 1 << 31:
            flags.extend(["-mcmodel=medium", "-no-pie"])
    if module == "Main":
        flags.append(f"-DFAST_POOL_SIZE={pool}ULL")
    print(f"Building host tool {name} (IR checks only, host stack required)", flush=True)
    with tempfile.TemporaryDirectory(dir="bin") as tmp:
        ir = Path(tmp) / (name + ".ll")
        if name == "fhs0":
            ir.write_bytes(gzip.decompress(Path("bootstrap/fhs.ll.gz").read_bytes()))
        else:
            compiler = "bin/fhs0" if name == "fhs" else "bin/fhs"
            subprocess.run([compiler + suffix, "--allow-io", "--legacy-regions", level, "-S", "-isrc", source, "-o", ir],
                           env=dict(os.environ, FASTHS_DIR="."), check=True)
        subprocess.run([sys.executable, "-I", "-B", "tools/verify/driver.py", "--source", source,
                        "--ir", ir, "--ir-only", "--"], check=True)
        image = Path(tmp) / ("host" + suffix)
        subprocess.run([os.environ.get("CLANG", "clang"), *flags, ir, "rt/fastrt.c",
                        *(f"rt/{helper}.c" for helper in helpers), "-o", image], check=True)
        os.replace(ir, "build/fhs0.ll" if name == "fhs0" else output.with_suffix(".ll"))
        os.replace(image, output)


if __name__ == "__main__":
    build(sys.argv[1], int(sys.argv[2]))
