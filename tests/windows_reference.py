"""Run refused test fixtures with LLVM in memory on Windows.

Only the C test runtime goes into the temporary DLL. Its normal wmain
provides UTF-16 argument handling, binary streams and native worker TLS.
The compiler never imports this test module.
"""
import ctypes
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]


def runtime(directory, objects):
    dll = directory / ("fixture-ffi.dll" if objects else "fixture.dll")
    if dll.exists():
        return dll
    cc = os.environ.get("CLANG", "clang")
    nm = Path(shutil.which(cc) or cc).with_name("llvm-nm.exe")
    flags = ["-O1", "-fms-runtime-lib=dll", "-fno-stack-protector", "-fno-builtin",
             "-DFAST_FILE_VIEWS", "-DFAST_POOL_SIZE=134217728ULL", "-D_CRT_SECURE_NO_WARNINGS"]
    linked = list(objects)
    for source in ("fastrt", "parallel"):
        obj = directory / (source + "-test.o")
        subprocess.run([cc, *flags, "-c", ROOT / "rt" / (source + ".c"), "-o", obj], check=True)
        linked.append(obj)
    table = subprocess.check_output([nm if nm.is_file() else "llvm-nm", "--defined-only", "-g",
                                     *linked], text=True)
    names = re.findall(r"\b(wmain|fast_rt_\w+|__u?(?:div|mod)ti3|c_\w+)$", table, re.M)
    exports = dll.with_suffix(".def")
    exports.write_text("EXPORTS\n" + "\n".join(names) + "\n")
    subprocess.run([cc, *flags, "-shared", "-fuse-ld=lld", "-Wl,/nodefaultlib:libcmt",
                    "-Xlinker", "/def:" + str(exports), *linked, ROOT / "tests/fixture_bridge.c",
                    "-o", dll], check=True)
    return dll


def run(dll, ir, args):
    sys.path.insert(0, str(ROOT / "build/verify-python"))
    import llvmlite.binding as llvm
    llvm.initialize_native_target()
    llvm.initialize_native_asmprinter()
    program = llvm.parse_assembly(ir.read_text(encoding="utf-8"))
    target = llvm.Target.from_default_triple().create_target_machine(codemodel="large", opt=2)
    program.data_layout = str(target.target_data)
    program.triple = llvm.get_default_triple()
    program.verify()
    fixture = ctypes.CDLL(str(dll.resolve()))
    libraries = [fixture, *(ctypes.WinDLL(name) for name in
                            ("ucrtbase", "kernel32", "ws2_32", "bcrypt", "vcruntime140"))]
    for symbol in (*program.functions, *program.global_variables):
        if symbol.is_declaration and not symbol.name.startswith("llvm."):
            for lib in libraries:
                if hasattr(lib, symbol.name):
                    llvm.add_symbol(symbol.name, ctypes.cast(getattr(lib, symbol.name), ctypes.c_void_p).value)
                    break
            else:
                raise RuntimeError("unresolved test symbol " + symbol.name)
    for name in ("__divti3", "__udivti3", "__modti3", "__umodti3"):
        llvm.add_symbol(name, ctypes.cast(getattr(fixture, name), ctypes.c_void_p).value)
    engine = llvm.create_mcjit_compiler(program, target)
    entry = engine.get_function_address("fast_main")
    if not entry:
        raise RuntimeError("missing test entry")
    ctypes.c_void_p.in_dll(fixture, "test_entry").value = entry
    if dll.name == "fixture-ffi.dll":
        callback = engine.get_function_address("hs_triple")
        if not callback:
            raise RuntimeError("missing FFI test callback")
        ctypes.c_void_p.in_dll(fixture, "test_triple").value = callback
    argv = [str(ir), *args]
    env = [key + "=" + value for key, value in os.environ.items()]
    wide = ctypes.c_wchar_p
    return fixture.wmain(len(argv), (wide*(len(argv)+1))(*argv), (wide*(len(env)+1))(*env))


if __name__ == "__main__":
    sys.exit(run(Path(sys.argv[1]), Path(sys.argv[2]), sys.argv[3:]))
