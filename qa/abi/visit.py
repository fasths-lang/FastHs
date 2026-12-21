"""Host to FastHs to host. Isolate DLL loading and callbacks in child processes."""
import ctypes as c
from hashlib import sha256
import os
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
API = ROOT/"examples/interop"
WIN = os.name == "nt"
EXE = ".exe" if WIN else ""


def check(ok, message):
    if not ok:
        raise RuntimeError(message)


def python_host(path):
    i64 = c.c_int64
    pointer = c.POINTER(i64)
    visitor = c.CFUNCTYPE(i64, i64, pointer)
    visit = c.CDLL(str(path)).fhs_visit64
    visit.argtypes, visit.restype = [pointer, i64, visitor, pointer], i64
    xs = [-(1<<63), -7, 0, (1<<63)-1]
    buf = (i64*4)(*xs)
    seen = []

    @visitor
    def callback(x, count):
        try:
            count[0] += 1
            if x == -20 and count[0] == 2:
                raise ValueError("stop here")
            seen.append(x)
            return 0
        except ValueError:
            return 1 << 40

    counter = i64(0)
    check(visit(buf, 4, callback, c.byref(counter)) == 1 << 40 and
          seen == [xs[0]+1] and counter.value == 2, "lost callback error")
    seen.clear()
    check(visit(buf, 4, callback, c.byref(counter)) == 0 and counter.value == 6 and
          seen == [i64(3*x+1).value for x in xs] and list(buf) == xs, "mutation or order")
    check(visit(buf, 4, visitor(), None) == -1, "null callback")
    check(visit(None, 0, callback, None) == 0, "empty input")


def level_test(level, folder):
    def run(*args):
        proc = subprocess.run(args, cwd=folder, timeout=90, stdout=subprocess.PIPE,
                              env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        if proc.returncode:
            sys.stderr.buffer.write(proc.stdout)
            proc.check_returncode()
        return proc.stdout

    clang = os.environ.get("CLANG", "clang")
    cxx = os.environ.get("CXX", "clang++")
    includes = ["-I", API]
    flags = ["-fms-runtime-lib=dll"] if WIN else ["-fPIC"]
    lib = folder/("visit.dll" if WIN else "libvisit.so")
    ir = folder/"visit.ll"
    run(ROOT/"bin"/("fhs"+EXE), level, "-S", API/"Visit.hs", "-o", ir)
    run(clang, *flags, level, "-Wno-override-module", "-c", ir, "-o", "visit.o")
    run(clang, *flags, "-O2", "-fno-builtin", "-ffunction-sections", "-fdata-sections",
        "-c", ROOT/"rt/fastrt.c", "-o", "rt.o")
    exports = (["-Wl,/nodefaultlib:libcmt", "-Wl,/export:fhs_visit64", "-Wl,/implib:visit.lib"]
               if WIN else ["-Wl,-z,defs", "-lm"])
    run(clang, *flags, "-shared", "visit.o", "rt.o", *exports, "-o", lib)
    for compiler, source, name in [(clang,"visit.c","c-client"), (cxx,"visit.cpp","cpp-client")]:
        binary = folder/(name+EXE)
        linkage = ["-Wl,/nodefaultlib:libcmt", "visit.lib"] if WIN else [lib]
        run(compiler, *flags, *includes, "-Wall", "-Wextra", "-Werror", HERE/source, *linkage, "-o", binary)
        run(binary)
    run(sys.executable, "-B", Path(__file__).resolve(), "--host", lib)
    if not WIN:
        paths = run("Rscript", "--vanilla", "-e",
                    'cat(R.home("include"), R.home("lib"), sep="\\n")').decode().splitlines()
        run(clang, "-fPIC", "-shared", *includes, "-I", paths[0], HERE/"visit_r.c",
            lib, "-L", paths[1], "-lR", "-Wl,-z,defs", "-o", "visitor.so")
        check(run("Rscript", "--vanilla", HERE/"visit.R", folder/"visitor.so") ==
              b"R synchronous callbacks OK\n", "R client")
    print(level, sys.platform, "C C++ Python", "(R not run)" if WIN else "R",
          "callbacks OK", sha256(ir.read_bytes()).hexdigest(), sha256(lib.read_bytes()).hexdigest(), flush=True)


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "--host":
        python_host(Path(sys.argv[2]))
    else:
        for level in ("-O0","-O1","-O2"):
            with tempfile.TemporaryDirectory(prefix="FastHs visit ") as path:
                level_test(level, Path(path))
