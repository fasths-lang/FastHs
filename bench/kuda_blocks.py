"""Compare two FastHs KUDA scheduling implementations in alternating order."""
import argparse
import hashlib
import json
import os
from pathlib import Path
from statistics import median
import subprocess
import tempfile

import numpy as np
from kuda_scale import matrices, check, digest

SHAPES = [(64,8,8,8), (1024,3,5,17), (16384,3,5,17), (8192,8,8,32),
          (1024,8,8,128), (1024,8,8,129), (65535,1,1,1)]


def measure(exe, shape, folder):
    count, m, n, k = shape
    data = " ".join(map(str, [15, *shape]))+"\n"
    output = folder/"build/capture.fhk"
    proc = subprocess.run([exe], input=data, env=dict(os.environ,FASTHS_KUDA="cuda",NVIDIA_TF32_OVERRIDE="0"),
                          cwd=folder, text=True, capture_output=True, timeout=120)
    if proc.returncode:
        raise ValueError(proc.stderr)
    times = [int(t) for t in proc.stdout.splitlines()]
    if len(times) != 15 or min(times) <= 0:
        raise ValueError("bad sample batch")
    a,b,c = matrices(output, [(count*m,k), (count*k,n), (count*m,n)])
    ref = a.reshape(count,m,k).astype(np.float64) @ b.reshape(count,k,n).astype(np.float64)
    err = check(c, ref.reshape(count*m,n), k)
    return dict(ns=times, error=err, inputs=hashlib.sha256(a.tobytes()+b.tobytes()).hexdigest(),
                checkpoint=digest(output))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("previous", type=Path)
    p.add_argument("candidate", type=Path)
    p.add_argument("--out", type=Path, required=True)
    args = p.parse_args()
    bins = [args.previous.resolve(), args.candidate.resolve()]
    data = dict(binaries=[digest(b) for b in bins], measurements=[])
    if data["binaries"][0] == data["binaries"][1]:
        raise ValueError("need two distinct builds")
    with args.out.open("x") as f:
        for shape in SHAPES:
            samples = []
            for r in range(6):
                for index in (r%2,1-r%2):
                    with tempfile.TemporaryDirectory() as folder:
                        (Path(folder)/"build").mkdir()
                        samples.append(dict(binary=index, **measure(bins[index], shape, Path(folder))))
            if len({s["inputs"] for s in samples}) != 1:
                raise ValueError("inputs differ")
            for j in (0,1):
                if len({s["checkpoint"] for s in samples if s["binary"] == j}) != 1:
                    raise ValueError("nondeterministic output")
            elapsed = [median(t for s in samples if s["binary"] == j for t in s["ns"]) for j in (0,1)]
            ratio = elapsed[1]/elapsed[0]
            print(shape, elapsed, round(ratio,4), flush=True)
            data["measurements"].append(dict(shape=shape, samples=samples, median_ns=elapsed, ratio=ratio))
        if data["binaries"] != [digest(b) for b in bins]:
            raise ValueError("binary changed")
        json.dump(data,f,allow_nan=False)


if __name__ == "__main__":
    main()
