"""Run the indirect C callback fixture in LLVM's test interpreter.

This fixture exercises semantics outside the native application profile.
The compiler must still reject an unsafe
image. Never relink the rejected program or reuse an earlier executable.
"""
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]


def interpreter(ir, opt, *, objects=()):
    if os.name == "nt":
        import windows_reference
        dll = windows_reference.runtime(ir.parent, objects)
        return [sys.executable, "-I", "-B", windows_reference.__file__, dll, ir]
    text = ir.read_text()
    views = "@fast_rt_file_view(" in text
    runtime = ir.parent / ("test-views.o" if views else "test-runtime.o")
    if not runtime.exists():
        subprocess.run([os.environ.get("CLANG", "clang"), "-O1", "-fno-builtin",
                        "-fno-stack-protector", "-DFAST_POOL_SIZE=134217728ULL", "-c",
                        *(["-DFAST_FILE_VIEWS"] if views else []),
                        ROOT / "rt/fastrt.c", "-o", runtime], check=True)
    args = [os.environ.get("LLI", "lli"), opt, "--extra-object=" + str(runtime)]
    if "declare void @fast_rt_parallel(" in text:
        # ORC cannot relocate local-exec TLS in a precompiled native object.
        parallel = ir.parent / "test-parallel.o"
        if not parallel.exists():
            subprocess.run([os.environ.get("CLANG", "clang"), "-O2", "-pthread", "-femulated-tls",
                            "-c", ROOT / "rt/parallel.c", "-o", parallel], check=True)
        args.append("--extra-object=" + str(parallel))
    return [*args, *("--extra-object=" + str(obj) for obj in objects), ir]


def fixture(proc, exe, opt, *, reasons, objects=()):
    if proc.returncode == 0:
        return [exe]
    if (proc.returncode != 2 or b"FastHs unsupported" not in proc.stderr or
            not any(reason in proc.stderr for reason in reasons) or exe.exists()):
        raise RuntimeError(proc.stderr.decode(errors="replace"))
    ir = exe.with_suffix(".ll") if os.name == "nt" else Path(str(exe) + ".ll")
    engine = "llvmlite" if os.name == "nt" else "lli"
    print(f"REFUSED {exe.name} ({opt}), checking semantics with {engine}", flush=True)
    return interpreter(ir, opt, objects=objects)
