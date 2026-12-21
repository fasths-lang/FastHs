"""Compare FastHs kernels with independent scalar math and numerical derivatives."""
import ast
from array import array
import math
from operator import mul
import os
from pathlib import Path
import struct
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
MODE = sys.argv[1]


def invoke(name, *args, mode=MODE, hidden=False, error=None):
    env = dict(os.environ, FASTHS_KUDA=mode)
    if hidden:
        env["CUDA_VISIBLE_DEVICES"] = "-1"
    proc = subprocess.run([ROOT / "build" / name, *args], cwd=ROOT, env=env,
                          text=True, capture_output=True, timeout=120)
    if error:
        if not proc.returncode or error not in proc.stderr:
            raise AssertionError((args, proc.returncode, proc.stdout, proc.stderr))
    elif proc.returncode:
        raise RuntimeError(proc.stderr + proc.stdout)
    return proc.stdout


def close(name, expected):
    actual = results[name]
    if len(actual) != len(expected) or any(
            not math.isclose(a, b, rel_tol=2e-5, abs_tol=2e-5) for a, b in zip(actual, expected)):
        raise AssertionError((name, actual, expected))


def matrix_file(label, m, n, k, batch=1):
    fused = label.startswith("bias-")
    # Use the actual FP32 inputs and independent FP64 dot products. Check
    # every lane, including the last panel of a non-square matrix.
    with (ROOT / "build" / f"kuda-{label}.fhk").open("rb") as f:
        if f.read(8) != struct.pack("<4sI", b"FHK1", 4 if fused else 3):
            raise AssertionError(label)

        def read(rows, cols):
            if f.read(8) != struct.pack("<II", rows, cols):
                raise AssertionError((label, rows, cols))
            values = array("f")
            values.fromfile(f, rows*cols)
            return values.tolist()

        a, b, c = read(batch*m, k), read(batch*k, n), read(batch*m, n)
        bias = read(1, n) if fused else None
        if f.read(1):
            raise AssertionError("unexpected checkpoint tail")
    for i in range(batch*m):
        if i % m == 0:
            start = (i//m)*k*n
            columns = [b[start+j:start+k*n:n] for j in range(n)]
        row = a[i*k:(i+1)*k]
        for j, col in enumerate(columns):
            want = math.fsum(map(mul, row, col))
            if fused:
                want = max(0.0, want + bias[j])
            if not math.isclose(c[i*n+j], want, abs_tol=2.e-5, rel_tol=2.e-5):
                raise AssertionError((label, i, j, want, c[i*n+j]))


def finite_difference(fn, values):
    delta = 1e-5
    grad = []
    for i, x in enumerate(values):
        values[i] = x + delta
        above = fn()
        values[i] = x - delta
        below = fn()
        values[i] = x
        grad.append((above - below) / (2 * delta))
    return grad


def rms():
    return [a * [1.1, 0.7][i % 2] / math.sqrt(
        sum(b*b for b in x[i//2*2:i//2*2+2]) / 2 + 1e-6) for i, a in enumerate(x)]


def silu():
    return [g * b / (1 + math.exp(-g)) for g, b in zip(x, u)]


def attention():
    out = []
    for i in range(2):
        weights = [math.exp(sum(x[2*i+h] * u[2*j+h] for h in range(2)) / math.sqrt(2))
                   for j in range(i+1)]
        out.extend(sum(w * v[2*j+h] for j, w in enumerate(weights)) / sum(weights)
                   for h in range(2))
    return out


def loss():
    return sum(math.log(math.exp(x[i]) + math.exp(x[i+1])) - x[target]
               for i, target in [(0, 1), (2, 2)]) / 2


def objective(fn):
    return sum(a * b for a, b in zip(fn(), dy))


print(invoke("kuda-driver").strip())
device, *lines = invoke("kuda-test").splitlines()
if device != MODE:
    raise AssertionError(device)
results = {name: ast.literal_eval(value) for name, value in (line.split(" ", 1) for line in lines)}
x, u, v = [0.7, -1.2, 0.5, 0.9], [1.3, -0.4, -0.1, 0.3], [-0.8, 0.5, 0.7, 1.1]
dy = [1.1, 0.4, -0.5, 0.3]
close("ab", [28, 34, 64, 79])
close("singleton", [28, 34, 64, 79])
close("aat", [14, 32, 32, 77])
close("ata", [17, 22, 27, 22, 29, 36, 27, 36, 45])
close("restore", list(range(1, 7)))
matrix_file("workers", 128, 128, 128)
matrix_file("wide", 256, 320, 80)
matrix_file("depth", 256, 320, 81)
matrix_file("edge", 257, 319, 64)
matrix_file("large", 1024, 1152, 64)
matrix_file("batch", 17, 31, 19, 7)
matrix_file("fifteen", 64, 64, 64, 15)
matrix_file("sixteen", 64, 64, 64, 16)
matrix_file("stacked", 320, 256, 64, 2)
matrix_file("last", 1, 1, 1, 65535)
matrix_file("micro", 3, 5, 31, 37)
matrix_file("bias-tail", 3, 5, 17, 3)
matrix_file("bias-limit", 8, 8, 128, 19)
matrix_file("bias-over", 8, 8, 129, 2)
matrix_file("bias-non", 5, 13, 19, 3)
matrix_file("bias-edge", 17, 31, 23, 2)
matrix_file("bias-panel", 64, 64, 64, 16)
matrix_file("bias-wide", 1024, 1024, 64)
print(MODE, "micro, masked and fused FP32 matrices agree with scalar FP64")
close("square", [i*i for i in range(1, 7)])
close("double", [i*2 for i in range(1, 7)])
close("sigmoid", [i / (1 + math.exp(-i)) for i in range(1, 7)])
close("rms", rms())
close("silu", silu())
close("attention", attention())
for key, op, param in [("drms", rms, x), ("dg", silu, x), ("du", silu, u),
                       ("dq", attention, x), ("dk", attention, u), ("dv", attention, v)]:
    close(key, finite_difference(lambda: objective(op), param))
close("grad", finite_difference(loss, x))
if not math.isclose(results["loss"], loss(), rel_tol=1e-5):
    raise AssertionError(results["loss"])
close("adam", [0.69, -1.19, 0.51, 0.89])
close("extreme", [2000, 0, math.log(2), 0])
for arg, message in [("shape", "inner dimension"), ("expired", "expired tensor"),
                     ("labels", "invalid target"), ("alias", "matmul output"),
                     ("bias-alias", "invalid bias vector"), ("bias-shape", "invalid bias vector"),
                     ("batch-zero", "batch size"), ("batch-limit", "batch size"),
                     ("batch-shape", "batch shape"), ("batch-rows", "batch shape"),
                     ("batch-alias", "matmul output"), ("batch-output", "matmul output"),
                     ("upload", "upload length"), ("checkpoint", "checkpoint header"),
                     ("overflow", "matrix dimensions")]:
    invoke("kuda-test", arg, error=message)
if MODE == "cpu":
    if not invoke("kuda-test", mode="auto", hidden=True).startswith("cpu\n"):
        raise AssertionError("no-device fallback failed")
    invoke("kuda-test", mode="cuda", hidden=True, error="CUDA requested")
    invoke("kuda-test", mode="invalid", error="FASTHS_KUDA must be")
elif not invoke("kuda-test", mode="auto").startswith("cuda\n"):
    raise AssertionError("GPU detection failed")
print(f"{MODE} tensor, gradient, lifetime, error and device checks OK")
