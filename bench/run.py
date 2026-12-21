"""Benchmark native executables, verifying every measured run against C."""
import ctypes
import os
import platform
from pathlib import Path
import re
import shutil
import subprocess
import sys
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
BENCH = ROOT / "bench"
BUILD = BENCH / "build"
WIN = os.name == "nt"
EXT = ".exe" if WIN else ""
RUNS = int(os.environ.get("RUNS", 3))
CLANG = os.environ.get("CLANG", "clang")
FHS = os.environ.get("FHS", str(ROOT / "bin" / ("fhs" + EXT)))
MHS_DIR = Path(os.environ.get("MHSDIR", ROOT / "MicroHs"))
MHS = shutil.which(os.environ.get("MHS", str(MHS_DIR / "bin" / ("mhs" + EXT))))
STAGE0 = shutil.which(os.environ.get("STAGE0_FHS", str(MHS_DIR / "bin" / ("fhs" + EXT))))
GHC = shutil.which(os.environ.get("GHC", "ghc"))
ENV = dict(os.environ, FASTHS_DIR=os.environ.get("FASTHS_DIR", str(ROOT)), MHSDIR=str(MHS_DIR))


def output(*cmd):
    return subprocess.check_output(cmd, text=True, encoding="utf-8", errors="replace").strip()


def cpu_name():
    if sys.platform == "darwin":
        return output("sysctl", "-n", "machdep.cpu.brand_string")
    if sys.platform.startswith("linux"):
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                return line.partition(":")[2].strip()
    return platform.processor() or platform.machine()


def windows_peak_rss(proc):
    from ctypes import wintypes

    class Counters(ctypes.Structure):
        _fields_ = [("cb", wintypes.DWORD), ("page_faults", wintypes.DWORD),
                    ("peak_working_set", ctypes.c_size_t), ("working_set", ctypes.c_size_t),
                    ("quota_and_pagefile", ctypes.c_size_t * 6)]

    # Popen owns an open process handle even after the child has exited.
    counters = Counters()
    counters.cb = ctypes.sizeof(counters)
    if not ctypes.windll.kernel32.K32GetProcessMemoryInfo(
            wintypes.HANDLE(int(proc._handle)), ctypes.byref(counters), counters.cb):
        raise ctypes.WinError()
    return (counters.peak_working_set + 1023) // 1024


def sample(binary, data):
    start = perf_counter_ns()
    if WIN:
        with subprocess.Popen([binary], stdin=subprocess.PIPE, stdout=subprocess.PIPE) as proc:
            actual, _ = proc.communicate(data)
            elapsed = perf_counter_ns() - start
            if proc.returncode:
                raise subprocess.CalledProcessError(proc.returncode, binary)
            rss = windows_peak_rss(proc)
        # The Windows C and GHC text streams write CRLF for these numeric lines.
        return elapsed / 1e6, rss, actual.replace(b"\r\n", b"\n")

    # An external timer isolates the child's peak RSS from Python's pre-exec
    # resident set, which can exceed the entire working set of a compiled program.
    mac = sys.platform == "darwin"
    flags = ["-l"] if mac else ["-f", "FastHs peak RSS %M"]
    proc = subprocess.run([os.environ.get("FASTHS_TIME", "/usr/bin/time"), *flags, binary], input=data, capture_output=True,
                          env=dict(os.environ, LC_ALL="C"), check=True)
    elapsed = perf_counter_ns() - start
    pattern = rb"^\s*(\d+)\s+maximum resident set size$" if mac else rb"^FastHs peak RSS (\d+)$"
    match = re.search(pattern, proc.stderr, re.M)
    if not match:
        raise ValueError("unrecognized time output: " + repr(proc.stderr))
    rss = int(match.group(1))
    return elapsed / 1e6, rss // 1024 if mac else rss, proc.stdout


def measure(binary, value, expected):
    times, peaks = [], []
    for _ in range(RUNS):
        ms, rss, actual = sample(binary, (value + "\n").encode())
        if expected is None:
            expected = actual
        elif actual != expected:
            raise ValueError(f"{binary.name}({value}): expected {expected!r}, got {actual!r}")
        times.append(ms)
        peaks.append(rss)
    return min(times), max(peaks), expected


def compile_program(tool, name, label, timing=False, source=None, llvm_only=False):
    prefix = ("ct_" if timing else "") + label + "_" + name
    opt = "-O0" if label.endswith("o0") else "-O2"
    executable = BUILD / (prefix + (".ll" if llvm_only else EXT))
    env = ENV
    if tool == "C":
        cmd = [CLANG, "-O2", BENCH / "c" / (name + ".c"), "-o", executable]
    elif tool == "GHC":
        work = BUILD / (prefix + "_dir")
        work.mkdir(exist_ok=True)
        flags = ["-fforce-recomp"] if timing else []
        cmd = [GHC, opt, *flags, "-outputdir", work, BENCH / "haskell" / (name + ".hs"), "-o", executable]
    elif tool == "MicroHs":
        cmd = [MHS, "-i" + str(BENCH / "haskell"), BENCH / "haskell" / (name + ".hs"), "-o", executable]
    else:
        compiler = STAGE0 if tool == "stage0" else FHS
        if tool == "stage0":
            env = dict(ENV, FASTHS_DIR=str(MHS_DIR))
        flags = ["-O1", "-S", "--pool=4294967296", "-i" + str(ROOT / "src")] if llvm_only else [opt]
        if tool == "FastHs" and name == "fib":
            flags.append("--recursion-limit=64")
        if WIN and tool == "FastHs" and name == "lists" and opt == "-O0":
            # Win64 keeps two continuation frames per round before inlining.
            flags.append("--recursion-limit=128")
        cmd = [compiler, *flags, source or BENCH / "fasths" / (name + ".hs"), "-o", executable]
    start = perf_counter_ns()
    subprocess.run(cmd, env=env, check=True, stdout=subprocess.DEVNULL)
    return executable, (perf_counter_ns() - start) / 1e6


def main():
    if RUNS < 1:
        sys.exit("RUNS must be positive")
    if sys.platform.startswith("linux"):
        import resource
        _, hard = resource.getrlimit(resource.RLIMIT_STACK)
        resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
    BUILD.mkdir(exist_ok=True)
    variants = [("FastHs", "fhs_o2"), ("FastHs", "fhs_o0")]
    if GHC:
        variants += [("GHC", "ghc_o2"), ("GHC", "ghc_o0")]
    if MHS:
        variants.append(("MicroHs", "mhs"))
    variants.append(("C", "c_o2"))
    comparisons = [label for tool, label in variants if label in ("ghc_o2", "mhs")]
    rev = "unversioned checkout"
    if shutil.which("git"):
        git = subprocess.run(["git", "-C", ROOT, "rev-parse", "--short", "HEAD"],
                             text=True, capture_output=True)
        if git.returncode == 0:
            rev = git.stdout.strip()
    lines = ["# Benchmark Results", "", f"- Host: {platform.system()} {platform.machine()}, {cpu_name()}",
             f"- Clang: {output(CLANG, '--version').splitlines()[0]}", f"- FastHs rev: {rev}"]
    if GHC:
        lines.append("- GHC: " + output(GHC, "--version"))
    if MHS:
        lines.append("- MicroHs: " + MHS)
    lines.extend(["- FastHs fib uses `--recursion-limit=64` at both optimization levels.",
                  f"- Repetitions: fastest whole-process wall time / largest peak RSS of {RUNS} runs",
                  "", "## Runtime performance", ""])
    if WIN:
        lines.insert(-3, "- Win64 FastHs lists uses `--recursion-limit=128` at -O0.")
    titles = {"fhs_o2": "FastHs -O2", "fhs_o0": "FastHs -O0", "ghc_o2": "GHC -O2",
              "ghc_o0": "GHC -O0", "mhs": "MicroHs", "c_o2": "C clang -O2"}
    columns = ["Benchmark", "Input"] + [titles[l] + " (ms / KiB)" for _, l in variants]
    columns += [titles[l] + " / FastHs -O2" for l in comparisons] + ["FastHs -O2 / C -O2"]
    lines += ["| " + " | ".join(columns) + " |", "|" + "---|" * len(columns)]
    cases = os.environ.get("BENCH_LIST", "fib:32 loop:5000000 adt:50000 lists:50000")
    for item in cases.split():
        name, value = item.split(":")
        times, cells = {}, {}
        expected = None
        # Warm and measure C first so each subsequent invocation can check stdout.
        for tool, label in [variants[-1], *variants[:-1]]:
            binary, _ = compile_program(tool, name, label)
            ms, rss, expected = measure(binary, value, expected)
            times[label] = ms
            cells[label] = f"{ms:.2f} / {rss}"
        row = [name, value] + [cells[l] for _, l in variants]
        row += [f"{times[l] / times['fhs_o2']:.2f}x" for l in comparisons]
        row += [f"{times['fhs_o2'] / times['c_o2']:.2f}x"]
        lines.append("| " + " | ".join(row) + " |")

    lines += ["", "## Compile time", "", "| Target | Compiler | Wall time (ms) |", "|---|---|---:|"]
    compilers = [v for v in variants if v[1] in ("fhs_o2", "ghc_o2", "ghc_o0", "mhs")]
    if STAGE0:
        compilers.append(("stage0", "stage0"))
    for tool, label in compilers:
        _, ms = compile_program(tool, "adt", label, timing=True)
        lines.append(f"| adt.hs | {titles.get(label, tool)} | {ms:.1f} |")
    for tool in (["FastHs", "stage0"] if STAGE0 else ["FastHs"]):
        _, ms = compile_program(tool, "self", tool, timing=True, source=ROOT / "src/Main.hs", llvm_only=True)
        lines.append(f"| src/Main.hs | {tool} -O1 -S | {ms:.1f} |")

    report = "\n".join(lines) + "\n"
    Path(os.environ.get("BENCH_OUT", BENCH / "results.md")).write_text(report, encoding="utf-8")
    print(report)


if __name__ == "__main__":
    main()
