#!/usr/bin/env python3
"""Recheck real CPU-simulator and CUDA captures against the KUDA FP32 induction bound."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "bench"))
from kuda_scale import matrices

# Each tuple is (batch, m, n, k), including both sides of scheduling thresholds.
SHAPES = {
    "workers": (1,128,128,128), "wide": (1,256,320,80), "depth": (1,256,320,81),
    "edge": (1,257,319,64), "large": (1,1024,1152,64), "batch": (7,17,31,19),
    "fifteen": (15,64,64,64), "sixteen": (16,64,64,64), "stacked": (2,320,256,64),
    "last": (65535,1,1,1), "micro": (37,3,5,31), "bias-tail": (3,3,5,17),
    "bias-limit": (19,8,8,128), "bias-over": (2,8,8,129), "bias-non": (3,5,13,19),
    "bias-edge": (2,17,31,23), "bias-panel": (16,64,64,64), "bias-wide": (1,1024,1024,64),
}


def ptx_checks(ptx, archive):
    if ptx not in archive:
        raise ValueError("different PTX in library")
    text = ptx.decode()
    # Clang 18 emits two entry shims calling a common matrix_product body.
    matches = re.findall(r"^\.func (\w*matrix_product\w*)\([^;{}]*\n\{(.*?)^\}", text, re.S | re.M)
    if len(matches) != 1:
        raise ValueError("review shared matrix function")
    name, product = matches[0]
    for entry in ("mm", "mm_bias_relu", "mm_micro"):
        fn = re.search(r"^\.visible \.entry "+entry+r"\(.*?^\}", text, re.S | re.M)
        if not fn:
            raise ValueError("missing "+entry)
        if entry == "mm_micro":
            micro = fn[0]
        elif name+"," not in fn[0]:
            raise ValueError("matrix entry does not use inspected body")
    if product.count("bar.sync") != 6 or "bar.sync" in micro:
        raise ValueError("review barrier placement")
    for body in (micro, product):
        if "fma.rn.f32" not in body or "add.f32" not in body or any(
                token in body for token in (".ftz", ".rz.", ".rm.", ".rp.", ".approx", "mma.sync", "atom.")):
            raise ValueError("review FP32 lowering")
    return {"sha256": hashlib.sha256(ptx).hexdigest(), "barriers": 6,
            "fma_sites": [body.count("fma.rn.f32") for body in (micro, product)]}


def budget(mass64, steps):
    # FP64 multiply is exact on two finite FP32 inputs. Also allow one
    # FP64 addition and one multiply rounding per term (arbitrary reduction tree).
    if steps <= 0 or steps > 2**22 or not np.isfinite(mass64).all() or np.any(mass64 < 0):
        raise ValueError("outside finite error model")
    e64 = steps * 2.**-53
    gamma64 = e64 / (1-e64)
    # Inflate the rounded nonnegative mass and final allowance to cover
    # binary64 evaluations of these bounds. All nonzero terms are >= 2^-298.
    mass = mass64 * ((1+2.**-48)/(1-gamma64))
    if np.any(mass > 2.**125):
        raise ValueError("absolute mass too large")
    bound = steps * (mass * 2.**-24 + 2.**-150) / (1-steps*2.**-24)
    return (bound + gamma64*mass) * (1+2.**-48)


def check(cpu, gpu, ref, allowed):
    diff = np.abs(cpu.astype(np.float64)-gpu)
    errors = [np.abs(out-ref) for out in (cpu, gpu)]
    if not all(np.all(d <= allowed) for d in errors) or not np.all(diff <= 2*allowed):
        raise ValueError("observed error exceeds proved budget")
    return dict(lanes=cpu.size, maxima=[float(x.max()) for x in (*errors, diff)],
                max_fraction=float((np.maximum(*errors)/allowed).max()))


def capture(directory, archive):
    directory.mkdir(parents=True, exist_ok=False)
    app = ROOT / "build/kuda-test"
    def hashes():
        return {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in (app, archive)}
    evidence = hashes()
    subprocess.run([os.environ.get("CLANG", "clang"), "-O3", "-nocudainc", "-nocudalib",
                    "--cuda-device-only", "--cuda-gpu-arch=sm_70", "-S", "rt/kuda/kernels.cu",
                    "-o", directory.resolve()/"kernels.ptx"], check=True, cwd=ROOT, timeout=90)
    for mode in ("cpu", "cuda"):
        folder = directory / mode
        (folder / "build").mkdir(parents=True)
        stdout = subprocess.check_output([app], cwd=folder, text=True, timeout=180,
                                         env=dict(os.environ, FASTHS_KUDA=mode))
        (folder / "run.log").write_text(stdout, encoding="utf-8")
        if not stdout.startswith(mode+"\n"):
            raise ValueError("unexpected backend for "+mode)
        for name in SHAPES:
            file = "kuda-"+name+".fhk"
            shutil.copyfile(folder / "build" / file, folder / file)
    if hashes() != evidence:
        raise ValueError("binary changed during capture")
    return evidence


def compare(directory, label, shape):
    batch, m, n, k = shape
    fused = label.startswith("bias-")
    shapes = [(batch*m,k), (batch*k,n), (batch*m,n)] + ([(1,n)] if fused else [])
    values, hashes = [], []
    for mode in ("cpu", "cuda"):
        path = directory / mode / ("kuda-"+label+".fhk")
        hashes.append(hashlib.sha256(path.read_bytes()).hexdigest())
        values.append(list(matrices(path, shapes)))
    for i, (left, right) in enumerate(zip(*values)):
        if i != 2 and left.tobytes() != right.tobytes():
            raise ValueError(label+" mismatched inputs")
    a, b, *_ = values[0]
    a = a.reshape(batch,m,k).astype(np.float64)
    b = b.reshape(batch,k,n).astype(np.float64)
    ref = a @ b
    mass = np.abs(a) @ np.abs(b)
    if fused:
        bias = values[0][3].astype(np.float64)
        ref = np.maximum(0.0, ref+bias)
        mass += np.abs(bias)
    allowed = budget(mass, 2*k+int(fused))
    cpu, gpu = [v[2].reshape(batch,m,n) for v in values]
    if fused and (np.signbit(cpu).any() or np.signbit(gpu).any()):
        raise ValueError("negative result or negative zero after ReLU")
    return dict(shape=shape, sha256=hashes, **check(cpu, gpu, ref, allowed))


def regressions():
    zero = np.array([0.])
    for mass, steps in [(zero,2**22+1), (np.array([2.**126]),1), (np.array([np.nan]),1)]:
        try:
            budget(mass, steps)
        except ValueError:
            continue
        raise AssertionError("invalid numeric precondition accepted")
    tol = budget(np.array([2.**-150]), 2)
    check(zero, zero, np.array([2.**-150]), tol)
    for bad in (1., np.nan, np.inf):
        try:
            check(zero, np.array([bad]), zero, tol)
        except ValueError:
            continue
        raise AssertionError("corrupt device result accepted")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--capture", action="store_true", help="run both backends into a new folder")
    parser.add_argument("--archive", type=Path, default=ROOT / "build/libkuda.a")
    parser.add_argument("--out", required=True, type=Path)
    opts = parser.parse_args()
    regressions()
    inputs = capture(opts.directory, opts.archive) if opts.capture else None
    ptx = (opts.directory / "kernels.ptx").read_bytes()
    record = dict(ptx=ptx_checks(ptx, opts.archive.read_bytes()), capture=inputs)
    for old, new in ((b"fma.rn.f32", b"fma.rz.f32"), (b"bar.sync", b"// missing")):
        bad = ptx.replace(old, new)
        try:
            ptx_checks(bad, bad)
        except ValueError:
            continue
        raise AssertionError("altered PTX accepted")
    record["results"] = {name: compare(opts.directory, name, dims) for name, dims in SHAPES.items()}
    results = record["results"].values()
    record.update(lanes=sum(r["lanes"] for r in results),
                  max_fraction=max(r["max_fraction"] for r in results))
    with opts.out.open("x") as f:
        json.dump(record, f, indent=2, allow_nan=False)
    print(len(SHAPES), "matrices,", record["lanes"], "lanes, maximum fraction", record["max_fraction"])


if __name__ == "__main__":
    main()
