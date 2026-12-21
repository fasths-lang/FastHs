"""Linux integration test for external clients of a scalar FastHs export."""
import ctypes as c
from hashlib import sha256
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
I = c.c_int64
VISITOR = c.CFUNCTYPE(c.c_int, I)


def require(ok, reason):
    if not ok:
        raise ValueError(reason)


def python_client(lib):
    lib.fhs_affine.argtypes = [I]
    lib.fhs_affine.restype = I
    lib.fhs_visit.argtypes = [c.POINTER(I), c.c_int, VISITOR]
    lib.fhs_visit.restype = c.c_int
    values = [-(1 << 63), -7, 0, 99, (1 << 63)-1]
    source = (I*len(values))(*values)
    expected = [I(3*x+1).value for x in values]
    require([lib.fhs_affine(x) for x in values] == expected, "scalar result")
    seen = []

    @VISITOR
    def record(x):
        seen.append(x)
        return 0

    @VISITOR
    def stop(x):
        seen.append(x)
        return 29 if len(seen) == 2 else 0

    require(lib.fhs_visit(None, 0, record) == 0, "empty buffer")
    require(lib.fhs_visit(None, 1, record) == -1, "missing buffer")
    require(lib.fhs_visit(source, -1, record) == -1, "negative count")
    require(lib.fhs_visit(source, len(values), VISITOR()) == -1, "missing visitor")
    require(lib.fhs_visit(source, len(values), record) == 0 and seen == expected, "callback order")
    seen.clear()
    require(lib.fhs_visit(source, len(values), stop) == 29 and seen == expected[:2], "early exit")
    require(list(source) == values, "input was modified")


def run(command, tmp):
    return subprocess.check_output(command, cwd=tmp, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                                   timeout=120)


def main():
    require(sys.platform == "linux", "requires a Linux shared library toolchain")
    clang = os.environ.get("CLANG", "clang")
    for level in ("-O0", "-O1", "-O2"):
        with tempfile.TemporaryDirectory(prefix="FastHs ABI ") as folder:
            tmp = Path(folder)
            app, shared = tmp/"client", tmp/"libclient.so"
            evidence = json.loads(run([ROOT/"bin/fhs", level, "--json", "--require-contracts",
                                       "--entry=fhs_affine", HERE/"Client.hs", "-o", app], tmp))
            ir = app.with_suffix(".ll")
            require(evidence["status"] == "proven" and evidence["contracts"] == 1 and
                    evidence["binary_sha256"] == sha256(app.read_bytes()).hexdigest() and
                    evidence["ir_sha256"] == sha256(ir.read_bytes()).hexdigest() and
                    run([app], tmp) == b"43\n", "missing scalar contract or mismatched executable")
            # This separate PIC link is a dynamic ABI test. The executable's
            # native stack certificate does not cover the temporary library.
            run([clang, level, "-fPIC", "-c", "-Wno-override-module", ir, "-o", "client.o"], tmp)
            run([clang, "-O2", "-fPIC", "-fno-builtin", "-c", ROOT/"rt/fastrt.c", "-o", "rt.o"], tmp)
            run([os.environ.get("CXX", "clang++"), "-std=c++17", "-Wall", "-Wextra", "-Werror",
                 "-fPIC", "-shared", "-Wl,-z,defs", HERE/"clients.cpp", "client.o", "rt.o",
                 "-o", shared], tmp)
            python_client(c.CDLL(str(shared)))
            require(run(["Rscript", "--vanilla", HERE/"clients.R", shared], tmp) == b"R vectors OK\n",
                    "R client")
            print(level, "Python, R and C++ clients passed", evidence["ir_sha256"])


if __name__ == "__main__":
    main()
