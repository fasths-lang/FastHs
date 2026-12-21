"""Single-core Win64 kernel comparisons using the same oracles as the Linux suites.

Run after windows.ps1. Every process contributes one sample. Keep all repetitions
and the executable digests, including slower methods and both warm/cold results.
"""
import argparse
import ctypes
import hashlib
import importlib.util
import json
import math
import os
from pathlib import Path
import random
from statistics import median
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent


def suite(path):
    spec = importlib.util.spec_from_file_location(path, HERE/path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verified(path):
    record = json.loads(path.with_suffix(".json").read_text(encoding="utf-8-sig"))
    if record["status"] != "proven" or record["binary_sha256"] != digest(path):
        raise ValueError(f"unverified driver {path}")
    return path


def execute(path, inputs, *args):
    data = "".join(f"{v}\n" for v in inputs)
    return subprocess.check_output([path, *args], input=data, text=True, timeout=120, cwd=ROOT)


def frames(text, want, buffer):
    fields = list(map(int, text.split()))
    setup = fields.pop(0) if buffer else 0
    times = fields[::2]
    if len(fields) != 26 or min(times) <= 0 or setup < 0 or fields[1::2] != [want]*13:
        raise ValueError("invalid stream, time or checksum")
    return dict(ns=median(times[4:]), setup_ns=setup, samples=times, checksum=want)


def linear_samples(linear, name, n, text):
    reference = linear.reference(name, n)
    data = []
    for ns, solve, error, result in linear.trials(text.split()):
        if (int(ns) <= 0 or not (int(solve) > 0 if name.startswith("LDL") else int(solve) == 0)
                or not 0 <= float(error) <= 1.01e-8
                or not math.isclose(float(result), reference, rel_tol=1e-10, abs_tol=1e-9)):
            raise ValueError((name, n, ns, solve, error, result, reference))
        data.append((int(ns), int(solve), float(error), float(result)))
    return dict(ns=median(t[0] for t in data[1:]), solve_ns=median(t[1] for t in data[1:]),
                samples=data)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--dir", type=Path, default=ROOT/"build/win-check")
    p.add_argument("--previous", type=Path)
    p.add_argument("--core", type=int, required=True)
    p.add_argument("--rounds", type=int, default=7)
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--suites", nargs="+", default=["numeric", "linear", "studio", "stream", "reverse"])
    args = p.parse_args()
    if os.name != "nt" or args.rounds < 1 or not 0 <= args.core < 64:
        p.error("require Win64, positive rounds and a valid core")
    kernel = ctypes.WinDLL("kernel32", use_last_error=True)
    if not kernel.SetProcessAffinityMask(ctypes.c_void_p(-1), ctypes.c_size_t(1 << args.core)):
        raise ctypes.WinError(ctypes.get_last_error())
    # numerics sets the BLAS limits before importing NumPy.
    num, linear, media, reverse = map(suite, ("numerics/run.py", "flow/linear.py",
                                             "studio/run.py", "studio/reverse.py"))
    work = args.dir.resolve()
    rng = random.Random(2901)
    binaries = {}
    results = []

    def program(rel, fhs=False):
        path = (work/rel).with_suffix(".exe")
        if path not in binaries:
            binaries[path] = digest(verified(path) if fhs else path)
        return path

    def drivers(stem, previous=True):
        yield "FastHs", program("finalbins/"+stem, True)
        if args.previous and previous:
            yield "previous", program(args.previous.resolve()/stem, True)

    def run(group, name, n, jobs, measure):
        if not jobs:
            raise ValueError("no candidates")
        data = {label: [] for label in jobs}
        order = list(jobs)
        for _ in range(args.rounds):
            rng.shuffle(order)
            for label in order:
                data[label].append(measure(*jobs[label]))
        times = {k: median(row["ns"] for row in rows) for k, rows in data.items()}
        print(group, name, n, {k: round(v/1e3, 2) for k, v in times.items()}, flush=True)
        results.append(dict(group=group, name=name, n=n, ns=times, data=data))
        record = dict(core=args.core, rounds=args.rounds, cases=results,
                      binaries={os.path.relpath(path, work): sha for path, sha in binaries.items()})
        args.out.write_text(json.dumps(record, allow_nan=False)+"\n")

    if "numeric" in args.suites or "ad" in args.suites:
        labels = ["AD", "Gauss8", "Kronrod15", "GEMM", "", "Asian", "CSR", "SVD"]
        for task, n in num.CASES + [(3, n) for n in (895, 896, 897, 1336, 1337)]:
            if "numeric" not in args.suites and task != 0:
                continue
            want = num.reference(task, n)
            jobs = {k: (v, task) for k, v in drivers("Bench", task != 3 or n <= 384)}
            if task == 0:
                jobs["FastHs-direct"] = (program("finalbins/Bench", True), 8)
            if task == 3 and n >= 896:
                jobs["FastHs-fast"] = (program("finalbins/Bench", True), 4)
            for method in num.PEERS[task]:
                if method == "gsl":
                    continue
                method = "erfc" if method == "quantlib" else method
                jobs[method] = (program("mkl" if method == "mkl" else "open"), task, method)
            for label in num.names(task, n):
                if label.startswith("rust-"):
                    jobs[label] = (program("cargo/release/rust-numerics"), task, label[5:])

            def checked(path, mode, *options):
                fields = execute(path, (mode, n), *options).split()
                warm, x, elapsed, y = num.checked(fields, want)
                return dict(ns=elapsed, warm_ns=warm, checksum=y, warm_checksum=x)

            run("numeric", labels[task], n, jobs, checked)

    if "linear" in args.suites:
        for task, n in linear.CASES:
            name = linear.NAMES[task]
            jobs = {k: (v,) for k, v in drivers("Linear")}
            jobs["Eigen"] = (program("eigen"),)
            run("linear", name, n, jobs, lambda path: linear_samples(
                linear, name, n, execute(path, (task, n))))

    cases = media.CASES + ([(5, 262147), (5, 524288)] if "xyz" in args.suites else [])
    if set(args.suites) & {"studio", "ad", "xyz"}:
        media.BINS = dict(drivers("Studio"), Rust=program("cargo/release/rust-studio"),
                          Clang=program("peer"))
        for task, n in cases:
            if "studio" not in args.suites and not (
                    (task < 2 and "ad" in args.suites) or (task == 5 and "xyz" in args.suites)):
                continue
            want = media.reference(task, n)
            jobs = {label: (lang, method) for label, lang, method in media.methods(task)
                    if lang in media.BINS and lang != "previous"}
            if "previous" in media.BINS:
                jobs["previous"] = ("previous", 0)
                if task < 2 and "ad" in args.suites:
                    jobs["previous-eight"] = ("previous", 1)
                    jobs["previous-reciprocal"] = ("previous", 2)

            def measure(lang, method):
                a, x, b, y = media.measure(task, n, lang, method, want)
                return dict(ns=int(b), warm_ns=int(a), checksum=y, warm_checksum=x)

            run("studio", media.TASKS[task], n, jobs, measure)

    if "stream" in args.suites or "xyz" in args.suites:
        stream = {"FastHs": program("stream/Studio", True), "Clang": program("stream/peer"),
                  "Rust": program("stream/cargo/release/rust-studio")}
        for task, n in cases[2:]+[(6, 65536), (6, 1920*1080), (6, 3840*2160)]:
            if "stream" not in args.suites and task != 5:
                continue
            want = media.reference(3 if task == 6 else task, n)
            jobs = {k: (v, task, 0, True) for k, v in drivers("Buffer", task != 6)}
            if task == 6:
                jobs["two-pass"] = (program("finalbins/Buffer", True), 7, 0, True)
                jobs["Clang-wide"] = (stream["Clang"], 6, 3, False)
                jobs["Clang-auto"] = (stream["Clang"], 6, 0, False)
            else:
                jobs.update({label: (stream[lang], task, method, False)
                             for label, lang, method in media.methods(task) if lang in stream})
            run("stream", "straight" if task == 6 else media.TASKS[task], n, jobs,
                lambda path, t, m, buf: frames(execute(path, (t, n, m)), want, buf))

    if "reverse" in args.suites:
        for hv in (0, 1):
            for n in reverse.SIZES:
                want = reverse.analytic(n, hv)
                jobs = {k: (v, hv) for k, v in drivers("Reverse")}
                jobs["FastHs-Expr"] = (program("finalbins/Reverse", True), hv+2)
                jobs["CppAD"] = (program("reverse-peer"), hv)

                def check(path, mode):
                    a, b = reverse.check(execute(path, (n, mode)), want)
                    return dict(ns=b, warm_ns=a)

                run("reverse", "H*v" if hv else "gradient", n, jobs, check)
    if not results or any(digest(path) != sha for path, sha in binaries.items()):
        raise ValueError("empty run or changed binary")


if __name__ == "__main__":
    main()
