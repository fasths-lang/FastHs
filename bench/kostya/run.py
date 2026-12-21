#!/usr/bin/env python3
"""Run only native FastHs, C, C++ and Rust programs on Linux under WSL."""
import argparse
from contextlib import contextmanager
import hashlib
import json
import math
import os
from pathlib import Path
import random
import re
import select
import socket
import subprocess
import time

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / "build/kostya"
UPSTREAM = BUILD / "upstream"
EXE = BUILD / "bin"
PIN = "83852b246c4f6342ba676d3f2eabc21c3089ef18"
INPUT = "66edf592a421762684c3454b9686a0447bce879504cf4806a419db297732b010"
PAGE = os.sysconf("SC_PAGESIZE")
LIMIT = 180


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def binary(name):
    rust = {"bf-rs": "brainfuck/bf.rs/target/release/bf",
            "base64-rs": "base64/base64.rs/target/release/base64",
            "primes-rs": "primes/primes.rs/target/release/primes",
            "matmul-rs": "matmul/matmul.rs/target/release/matmul",
            "ndarray-rs": "matmul/rust-ndarray/target/release/rust-ndarray"}
    if name in rust:
        return UPSTREAM / rust[name]
    if name.startswith("json-") and name.endswith("-rs"):
        return UPSTREAM / "json/json.rs/target/release" / name
    return EXE / name


BF = ["bf-c", "bf-cpp", "bf-rs", "bf-hs"]
CASES = {
    "bench.b": BF,
    "mandel.b": BF,
    "base64": ["base64-c", "base64-gcc", "base64-aklomp", "base64-cpp", "base64-rs", "base64-hs"],
    "json": ["json-yajl", "json-yyjson", "json-dom", "json-ondemand", "json-value-rs",
             "json-struct-rs", "json-pull-rs", "json-hs"],
    "matmul": ["matmul-c", "matmul-cpp", "matmul-rs", "ndarray-rs", "matmul-hs"],
    "primes": ["primes-cpp", "primes-rs", "primes-hs"],
}


GCC_CASES = {
    "bench.b": ["bf-gcc"], "mandel.b": ["bf-gcc"],
    "base64": ["base64-aklomp-gcc"],
    "json": ["json-yajl-gcc", "json-yyjson-gcc"],
    "matmul": ["matmul-gcc"],
}


# The same upstream programs as the initial run, including the supplemental
# GCC builds, shuffled in one pass with the current FastHs programs.
OPTIMIZED = {"bench.b":"bf-runs", "mandel.b":"bf-runs", "base64":"base64-bytes",
             "json":"json-columns", "matmul":"matmul-native", "primes":"primes-dense"}
SIMD_CASES = {case: [name for name in names if not name.endswith("-hs")]
              + GCC_CASES.get(case, []) + [OPTIMIZED[case] + "-hs"] for case, names in CASES.items()}


def validate(case, stdout):
    if case in ("bench.b", "mandel.b"):
        expected = 23280 if case == "bench.b" else 11962
        require(stdout == f"Output checksum: {expected}", stdout)
    elif case == "base64":
        lines = stdout.splitlines()
        require(len(lines) == 2, stdout)
        for line, prefix in zip(lines, ["encode aaaa... to YWFh...: 1431666688,",
                                        "decode YWFh... to aaaa...: 1073741824,"]):
            require(line.startswith(prefix) and 0 <= float(line[len(prefix):]) < LIMIT, stdout)
    elif case == "json":
        values = [float(x) for x in re.findall(r"-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?", stdout)]
        expected = [-5.00336309316747e-30, 5.005419352714923e30, 0.4997693568578731]
        require(len(values) == 3 and all(math.isclose(x, y, rel_tol=1e-6)
                                         for x, y in zip(values, expected)), stdout)
    elif case == "matmul":
        # Eigen's reference prints six significant figures, rounding to -287.
        require(math.isclose(float(stdout), -287.0003333333136, abs_tol=0.0005), stdout)
    elif case == "primes":
        require(json.loads(stdout) == [323381, 323383, 3233803, 3233809, 3233851,
                                       3233863, 3233873, 3233887, 3233897], stdout)
    else:
        raise ValueError(case)


@contextmanager
def input_link(source, path=Path("/tmp/1.json")):
    # The unmodified upstream binaries have this path compiled in.
    require(sha(source) == INPUT, "unexpected data, check the seed and Ruby version")
    path.symlink_to(source)
    try:
        yield
    finally:
        if path.is_symlink() and path.readlink() == source:
            path.unlink()


def receive(server, child, deadline, interval, sample):
    while True:
        if select.select([server], [], [], interval)[0]:
            with server.accept()[0] as client:
                client.settimeout(2)
                with client.makefile("rb") as stream:
                    return stream.read(256).strip().decode()
        if child.poll() is not None:
            out, err = child.communicate()
            raise RuntimeError(f"missing notification, exit {child.returncode}: {out} {err}")
        require(time.monotonic() < deadline, "benchmark timed out")
        sample()


def execute(server, cpu, case, name, executable=None):
    argv = [str(executable or binary(name))]
    if case in ("bench.b", "mandel.b"):
        argv.append(str(UPSTREAM / "brainfuck" / case))
    if case == "matmul":
        argv.append("1500")
    env = dict(os.environ, QUIET="1", OMP_NUM_THREADS="1", OMP_DYNAMIC="FALSE",
               OPENBLAS_NUM_THREADS="1", MATMUL_NUM_THREADS="1", RAYON_NUM_THREADS="1",
               KOSTYA_TIMING="1", LD_LIBRARY_PATH=str(BUILD / "sysroot/usr/lib/x86_64-linux-gnu"))
    started = time.monotonic_ns()
    deadline = time.monotonic() + LIMIT
    with subprocess.Popen(argv, env=env, cwd=BUILD,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                          preexec_fn=lambda: os.sched_setaffinity(0, {cpu})) as child:
        try:
            rss = Path(f"/proc/{child.pid}/statm")
            samples = []

            def sample():
                samples.append(int(rss.read_text().split()[1]) * PAGE)

            msg = receive(server, child, deadline, 0.05, lambda: None)
            begin = time.monotonic_ns()
            sample()
            if name.endswith("-hs"):
                require(msg == "FastHs", msg)
            else:
                require(msg.endswith("\t" + str(child.pid)), msg)
            end = receive(server, child, deadline, 0.010, sample)
            elapsed = time.monotonic_ns() - begin
            require(end == "stop", end)
            out, err = child.communicate(timeout=10)
            wall = time.monotonic_ns() - started
            require(child.returncode == 0 and not err, f"{name}: {child.returncode}, {err}")
            validate(case, out.strip())
            return dict(ns=elapsed, wall_ns=wall, base_bytes=samples[0], peak_bytes=max(samples),
                        rss_samples=len(samples), label=msg.split("\t")[0], output=out.strip())
        finally:
            if child.poll() is None:
                child.kill()
                child.wait()


def version(*args):
    return subprocess.check_output(args, text=True).splitlines()[0]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--cpu", type=int, default=2)
    parser.add_argument("--rounds", type=int, default=5)
    subset = parser.add_mutually_exclusive_group()
    subset.add_argument("--simd", action="store_true", help="all competitors and optimized FastHs")
    subset.add_argument("--gcc", action="store_true", help="supplementary GCC builds of the same C code")
    parser.add_argument("--out", type=Path)
    args = parser.parse_args()
    cases = SIMD_CASES if args.simd else GCC_CASES if args.gcc else CASES
    if not args.out:
        args.out = BUILD / ("simd.jsonl" if args.simd else "gcc.jsonl" if args.gcc else "samples.jsonl")
    require("microsoft" in os.uname().release.lower(), "use WSL")
    require(args.cpu in os.sched_getaffinity(0) and args.rounds >= 1, "invalid CPU or rounds")
    require(version("git", "-C", UPSTREAM, "rev-parse", "HEAD") == PIN, "upstream version")
    subprocess.run(["git", "-C", UPSTREAM, "diff", "--exit-code", "HEAD"], check=True)
    versions = {tool: version(tool, "--version") for tool in ("gcc", "g++", "clang-20", "rustc", "clang")}
    versions["FastHs"] = version(ROOT / "bin/fhs", "--version")
    digests = {name: sha(binary(name)) for names in cases.values() for name in names}
    for name, digest in digests.items():
        if name.endswith("-hs"):
            proof = json.loads((EXE / (name + ".json")).read_text())
            require(proof["status"] == proof["native_stack"]["status"] == "proven"
                    and proof["native_stack"]["candidate_sha256"] == digest
                    and proof["binary_written"] and proof["binary_sha256"] == digest,
                    "missing native certificate for " + name)
    meta = dict(cpu=args.cpu, pool=sorted(os.sched_getaffinity(0)), kernel=os.uname().release,
                processor=re.search(r"model name\s+:\s+(.+)", Path("/proc/cpuinfo").read_text())[1],
                rounds=args.rounds, upstream=PIN, input_sha256=INPUT, tools=versions,
                fasths_commit=version("git", "-C", ROOT, "rev-parse", "HEAD"), binary_sha256=digests)
    rng = random.Random(419)
    if 0 in os.sched_getaffinity(0) and args.cpu != 0:
        os.sched_setaffinity(0, {0})
    with input_link(BUILD / "input.json"), socket.socket() as server:
        server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        server.bind(("127.0.0.1", 9001))
        server.listen(8)
        with args.out.open("x") as sink:
            print(json.dumps(meta), file=sink, flush=True)
            for turn in range(args.rounds + 1):
                # Round zero is a complete warm-up. Change the order on each pass.
                for case in cases:
                    order = cases[case].copy()
                    rng.shuffle(order)
                    for name in order:
                        row = execute(server, args.cpu, case, name)
                        row.update(case=case, name=name, turn=turn)
                        print(json.dumps(row), file=sink, flush=True)
                        print(turn, case, name, round(row["ns"] / 1e9, 4), flush=True)


if __name__ == "__main__":
    main()
