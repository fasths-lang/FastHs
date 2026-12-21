"""Recompute the separate synchronized FP32 and transfer-inclusive KUDA comparisons."""
import argparse
import json
from math import isfinite
from pathlib import Path
import re
from statistics import median

from summarize import check

HERE = Path(__file__).resolve().parent
SIZES = (32, 128, 512, 1024, 1536, 2048, 3072, 4096)


def evaluate(data):
    rounds = data["rounds"]
    check(data["runs"] == 15 and len(rounds) == 6, "expected 6 rounds of 15")
    check(data["binaries"].keys() == {"KUDA/kuda-bench", "KUDA/kuda-launch", "KUDA/tiny", "cuBLAS"}
          and all(re.fullmatch("[a-f0-9]{64}", x) for x in data["binaries"].values()), "missing GPU build")
    device = rounds[0]["KUDA"]["device"]
    check(isinstance(device, str) and device.strip(), "missing device")
    for i, row in enumerate(rounds):
        check(row["order"] == (["cuBLAS", "KUDA"] if i%2 else ["KUDA", "cuBLAS"]), "run order")
        check(row["KUDA"]["device"] == device and len(row["products_sha256"]) == len(SIZES)
              and row["products_sha256"] == rounds[0]["products_sha256"]
              and all(re.fullmatch("[a-f0-9]{64}", x) for x in row["products_sha256"]), "matrix identity")
    result = {}
    for size in map(str, SIZES):
        ku, blas, errors = [], [], []
        for row in rounds:
            a, b = row["KUDA"]["samples_ns"][size+"-gemm"], row["cublas_ms_error"][size]
            check(len(a) == len(b) == 15 and
                  all(type(v) is int and v > 0 for values in a for v in values) and
                  all(len(values) == 2 for values in a), "invalid KUDA sample")
            check(all(type(v) in (float, int) and isfinite(v) and v > 0
                      for x, y, _ in b for v in (x, y)) and
                  all(isfinite(err) and err >= 0 for _, _, err in b), "invalid cuBLAS sample")
            ku.extend((x/1e6, y/1e6) for x, y in a)
            blas.extend((x, y) for x, y, _ in b)
            ref = row["large_fp64"][size]
            for name in ("KUDA", "cuBLAS"):
                check(isfinite(ref[name]["max"]) and 0 <= ref[name]["rms"] <= ref[name]["max"],
                      "invalid FP64 diagnostic")
            errors.append(ref["KUDA"]["max"])
        case = result[size] = dict(max_abs_error=max(errors))
        for j, label in enumerate(("synchronized", "with_transfers")):
            x = median(t[j] for t in ku)
            y = median(t[j] for t in blas)
            case[label] = dict(KUDA_ms=x, cuBLAS_ms=y, ratio=x/y)
    return dict(device=device, samples=90, sizes=result)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", type=Path, nargs="?", default=HERE/"verified-kuda.json")
    args = parser.parse_args()
    print(json.dumps(evaluate(json.loads(args.archive.read_bytes())), indent=2, allow_nan=False))
