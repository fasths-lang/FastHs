"""Verify the byte-oriented grep implementations before timing either one.

Run from a FastHs checkout. See bench/grep.md for the pinned bgrep build.
"""
import argparse
import hashlib
import io
import itertools
import json
import math
import os
from pathlib import Path
import platform
import random
import re
import shutil
import subprocess
import tarfile
import tempfile
from statistics import median
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
BUILD = ROOT / "bench/build/grep"
FH = BUILD / "fhgrep"
# Keep the comparison corpus identical when the compiler or libraries change.
CORPUS_REV = "HEAD"
# Explicit text, raw bytes and ASCII character classes, without user config.
BLOOD_MODE = ["--no-config", "-a", "-E", "none", "--no-unicode"]
MIB = 1024 * 1024
SMAPS_RUNS = 3


def digest(data):
    return hashlib.sha256(data).hexdigest()


def musl_prefix():
    # Use either an extracted Ubuntu/Debian musl-dev package or the
    # system installation, without replacing the host compiler or libc.
    for path in (BUILD / "sysroot/usr", Path("/usr")):
        if (path / "lib/x86_64-linux-musl/libc.a").is_file():
            return path
    return None


def link_musl(prefix, ir):
    clang = os.environ.get("CLANG", "clang")
    builtin = subprocess.check_output([clang, "-print-resource-dir"], text=True).strip()
    lib = prefix / "lib/x86_64-linux-musl"
    # Recompile both runtime sources against the same headers as libc.
    # In particular the system pthread object has a different ABI.
    subprocess.run([
        clang, "-O2", "-march=x86-64-v3", "-fno-stack-protector", "-fno-builtin",
        "-ffunction-sections", "-fdata-sections", "-Wl,--gc-sections", "-Wno-override-module",
        "-DFAST_FILE_VIEWS", "-static", "-nostdlib", "-nostdinc",
        "-isystem", Path(builtin) / "include", "-isystem", prefix / "include/x86_64-linux-musl",
        lib / "crt1.o", lib / "crti.o", ir, "rt/fastrt.c", "rt/parallel.c",
        lib / "libc.a", lib / "crtn.o", "-o", FH,
    ], cwd=ROOT, check=True)
    return dict(link="static musl", libc_sha256=digest((lib / "libc.a").read_bytes()))


def build(libc):
    compiler = os.environ.get("FHS", str(ROOT / "bin/fhs"))
    # Match the CPU target of the Linux x86-64-v3 Blood release.
    opts = ["-O2", "-march=x86-64-v3", "-ibench/fasths"]
    prefix = musl_prefix() if libc != "system" else None
    if libc == "musl" and not prefix:
        raise SystemExit("musl-dev is required for --libc musl (see bench/grep.md)")
    if prefix:
        opts.append("-S")
    target = FH.with_suffix(".ll") if prefix else FH
    if platform.system() == "Linux":
        import resource
        stack = resource.getrlimit(resource.RLIMIT_STACK)
        resource.setrlimit(resource.RLIMIT_STACK, (stack[1], stack[1]))
    try:
        subprocess.run([compiler, *opts, "bench/fasths/grep.hs", "-o", target],
                       cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    finally:
        if platform.system() == "Linux":
            resource.setrlimit(resource.RLIMIT_STACK, stack)
    link = link_musl(prefix, target) if prefix else dict(link="system")
    print(f"fhgrep runtime linkage: {link['link']}", flush=True)
    return opts, digest(Path(shutil.which(compiler) or compiler).read_bytes()), link


def corpus(work, rev, mib):
    # Extract just regular .hs files from a fixed commit. Local edits,
    # untracked files and the benchmark itself cannot change the sample.
    commit = subprocess.check_output(["git", "rev-parse", "--verify", rev + "^{commit}"],
                                     cwd=ROOT, text=True).strip()
    archive = subprocess.check_output(["git", "archive", commit, "lib", "src"], cwd=ROOT)
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        paths = sorted(m.name for m in tar if m.isfile() and m.name.endswith(".hs"))
        for name in paths:
            target = work / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(tar.extractfile(name).read())
    data = b"\n".join((work / name).read_bytes() for name in paths) + b"\n"
    size = mib * MIB
    with (work / "large.hs").open("wb") as f:
        for _ in range(size // len(data)):
            f.write(data)
        f.write(data[:size % len(data)])
    # Same bytes, same line order, different file sizes. Never split a line.
    parts = []
    checksum = hashlib.sha256()
    with (work / "large.hs").open("rb") as f:
        while block := f.read(256 * 1024):
            if not block.endswith(b"\n"):
                block += f.readline()
            name = f"part{len(parts):04d}.hs"
            (work / name).write_bytes(block)
            parts.append(name)
            checksum.update(block)
    return paths, parts, dict(commit=commit, files=len(paths), source_bytes=len(data) - len(paths),
                              source_joined_sha256=digest(data), large_mib=mib,
                              large_sha256=checksum.hexdigest(), parts=len(parts))


def reference(work, flags, pattern, paths, stdin=b"", zero=False):
    """Independent line selection. Only the shared regex syntax is used here."""
    expr = pattern.encode()
    if "F" in flags:
        expr = re.escape(expr)
    if "w" in flags:
        expr = rb"(?<!\w)(?:" + expr + rb")(?!\w)"
    rx = re.compile(expr, re.I if "i" in flags else 0)
    match = rx.fullmatch if "x" in flags else rx.search
    show_name = "H" in flags or (len(paths) > 1 and "I" not in flags)
    out = bytearray()
    status = 1
    for name in paths or ["-"]:
        label = b"<stdin>" if name == "-" else name.encode()
        prefix = label + b":" if show_name else b""
        count = 0
        with (io.BytesIO(stdin) if name == "-" else (work / name).open("rb")) as f:
            for number, raw in enumerate(f, 1):
                line = raw.removesuffix(b"\n")
                if bool(match(line)) == ("v" in flags):
                    continue
                status = 0
                count += 1
                if "q" in flags:
                    return 0, b""
                if "l" in flags:
                    out.extend(label + b"\n")
                    break
                if "c" not in flags:
                    out.extend(prefix)
                    if "n" in flags:
                        out.extend(str(number).encode() + b":")
                    out.extend(line + b"\n")
        if "c" in flags and (zero or count):
            out.extend(prefix + str(count).encode() + b"\n")
    return status, bytes(out)


def arguments(flags, pattern, paths, jobs=1, zero=False):
    opts = ["-j", str(jobs)]
    if flags:
        opts.append("-" + flags)
    if zero:
        opts.append("--include-zero")
    return [*opts, "--", pattern, *paths]


def checked(work, cmd, expected, stdin=b""):
    start = perf_counter_ns()
    proc = subprocess.run(cmd, cwd=work, input=stdin, capture_output=True, timeout=120)
    ms = (perf_counter_ns() - start) / 1e6
    verify(cmd, proc, expected)
    return ms


def verify(cmd, proc, expected):
    if proc.stderr or (proc.returncode, proc.stdout) != expected:
        rc, output = expected
        pos = next((i for i, (a, b) in enumerate(zip(output, proc.stdout)) if a != b),
                   min(len(output), len(proc.stdout)))
        raise RuntimeError(f"{cmd[:14]}: expected exit {rc}, got {proc.returncode}, "
                           f"stdout at byte {pos}: expected {output[pos:pos+80]!r}, "
                           f"got {proc.stdout[pos:pos+80]!r}, stderr {proc.stderr[:200]!r}")


def sampled_rss(work, cmd, expected):
    """Cross-check coarse ru_maxrss with Linux page-table snapshots.

    Separate launches, outside every timed run. Capture output to files
    so a full pipe cannot stall a process while its mappings are sampled.
    """
    samples = []
    for _ in range(SMAPS_RUNS):
        with tempfile.TemporaryFile(dir=work) as out, tempfile.TemporaryFile(dir=work) as err:
            with subprocess.Popen(cmd, cwd=work, stdin=subprocess.DEVNULL, stdout=out, stderr=err) as child:
                deadline = perf_counter_ns() + 120_000_000_000
                try:
                    with open(f"/proc/{child.pid}/smaps_rollup", "rb") as rollup:
                        while child.poll() is None:
                            if perf_counter_ns() > deadline:
                                child.kill()
                                raise subprocess.TimeoutExpired(cmd, 120)
                            rollup.seek(0)
                            value = re.search(rb"^Rss:\s+(\d+) kB", rollup.read(), re.M)
                            if value:
                                samples.append(int(value[1]))
                except (FileNotFoundError, ProcessLookupError):
                    pass  # A very short-lived process may have exited already.
            out.seek(0)
            err.seek(0)
            verify(cmd, subprocess.CompletedProcess(cmd, child.returncode, out.read(), err.read()), expected)
    if not samples:
        raise RuntimeError(f"no smaps_rollup readings for {cmd[:10]}")
    return dict(max_kib=max(samples), samples=len(samples))


def fixtures(work, programs):
    # Repeated occurrences, CRLF, NUL, invalid UTF-8, long lines, literal
    # metacharacters, word/case boundaries and no final LF.
    sample = (b"Alpha\r\nalpha alpha\n\nalpha_2\n[ab].*\nA\x00alpha\n\xff\n"
              + "中文 alpha\n".encode() + b"01 beta\n--alpha\n\talpha")
    (work / "a").write_bytes(sample)
    (work / "b").write_bytes(b"\nALPHA\nalpha\n")
    (work / "empty").write_bytes(b"")
    rng = random.Random(419)
    (work / "align").write_bytes(b"\n".join(
        b"x" * i + b"abc\v\vabc " + rng.randbytes(i + 1) for i in range(256)))
    (work / "boundary").write_bytes(
        b"x" * (262144 - 2) + b"alpha alpha\n" + b"y" * 800000 + b"alpha\n\nalpha")
    # Exercise both sides of a newline exactly on a worker boundary,
    # including a trailing unterminated line and a full chunk with no LF.
    (work / "blocks").write_bytes(
        b"skip\n" + b"z" * (262144 - 11) + b"alpha\n" + b"alpha\n" +
        b"y" * (2 * 262144) + b"\nalpha")
    # Variable alignment, long runs of nonmatching lines, false positives
    # for both regex filters and a match at the end of the scalar tail.
    (work / "filters").write_bytes(b"".join(
        b"." * i + b"\n" + b"noise\n" * 23 + b"data A\nnext ::\n!::\ntype 0\naBcD\n"
        for i in range(64)) + b"data Z ::")
    # Hits before, on and after the sequential and parallel cuts, including
    # an unfinished last record and a line longer than the worker overlap.
    windows = bytearray()
    for i, cut in enumerate(sorted({k * n for n in (57344, 131072) for k in range(1, 11)})):
        start = cut + (i % 9) - 4
        windows += b".\n" * ((start - len(windows)) // 2)
        windows += b" " * (start - len(windows)) + b"alpha\n\n"
    (work / "windows").write_bytes(windows + b"y" * 140000 + b"\nalpha")
    cases = 0

    def check(flags, pattern, paths, jobs=1, zero=False):
        nonlocal cases
        expected = reference(work, flags, pattern, paths, sample, zero)
        args = arguments(flags, pattern, paths, jobs, zero)
        for cmd in programs.values():
            checked(work, [*cmd, *args], expected, sample if "-" in paths else b"")
        cases += 1

    for flags in ("F", "Fn", "Fcn", "Fi", "Fiw", "Fx", "Fv", "Fcv", "Fl", "Fq"):
        for pattern in ("alpha", "", "[ab].*", "missing", "中文"):
            check(flags, pattern, ["a", "b", "empty"])
    for pattern in ("^$", r"^Alpha\r$", "a(lph|bc)a", r"\d+\s+\w+", "[a-z]+_?[0-9]*",
                    "[^a-z]+", "a.*a", r"\[ab\]", "alpha|beta", "^(alpha|01)", "a?b+c*",
                    "^(alpha|01)$", "^A|a$", "a(b|l)+p", "[a-z]+[0-9]?", "$^"):
        for flags in ("n", "ci", "x", "v"):
            check(flags, pattern, ["a"])
    for flags in ("Fn", "Fcv", "Fc", "Fic"):
        for pattern in ("abc", "x", "abc\v", "[", "xxabc", "abcdefghijk"):
            check(flags, pattern, ["align"])
    for jobs in (1, 4):
        for flags, pattern in (("Fc", "alpha"), ("Fvc", "alpha"), ("c", "a[l-p]+ha$"),
                               ("c", "^$"), ("Fic", "ALPHA")):
            check(flags, pattern, ["boundary"], jobs)
        for flags in ("Fc", "Fvc", "Fxc"):
            check(flags, "alpha", ["blocks", "boundary"], jobs)
        for flags in ("Fc", "Fvc", "Fxc", "Fwc", "Fic"):
            check(flags, "alpha", ["windows"], jobs)
        check("c", "^alpha$", ["windows"], jobs)
    for flags in ("Fn", "Fq", "Fl", "n"):
        check(flags, "alpha" if "F" in flags else "^alpha$", ["windows"])
    for pattern in ("^(data|type|newtype) [A-Z]", r"[a-zA-Z_][a-zA-Z_0-9]* ::",
                    "^(data|noise)?$", "(ab|next)?::", "x|next ::", "^$|^type", "^(a|A)b"):
        for flags in ("n", "ci", "cv"):
            check(flags, pattern, ["filters"])
    for flags in ("Fn", "Fic", "Fwc"):
        check(flags, "aBcD", ["filters"])
    check("Fn", "alpha", ["boundary"])
    check("nw", "alpha|beta", ["b"])
    check("FHn", "--alpha", ["-"])
    check("FI", "alpha", ["a", "b"])
    check("Fc", "none", ["empty", "a"], zero=True)
    # Diagnostics are program-specific. Check exit status and no stdout.
    for args in (["[", "a"], ["-F", "abc", "missing-file"]):
        for cmd in programs.values():
            p = subprocess.run([*cmd, *args], cwd=work, capture_output=True, timeout=10)
            if p.returncode != 2 or p.stdout or not p.stderr:
                raise RuntimeError(f"error handling failed for {cmd + args}: {p!r}")
        cases += 1
    return cases


def workloads(paths, parts):
    for flags, pattern in [("F", "import "), ("Fl", "withRegion"), ("Fc", "Int"),
                           ("n", "^import .* as [A-Z]+$")]:
        yield "src", flags, pattern, paths, 1
    for flags, pattern in [("Fc", "strSlice"), ("Fc", "Int"), ("Fc", "absent_0b329f19"),
                           ("Fic", "int"), ("Fwc", "let"), ("Fvc", "Int"), ("Fxc", "import FastPrelude"),
                           ("Fq", "module "),
                           ("Fn", "withRegion"), ("c", "^(data|type|newtype) [A-Z]"),
                           ("c", r"[a-zA-Z_][a-zA-Z_0-9]* ::")]:
        yield "large", flags, pattern, ["large.hs"], 1
    for flags, pattern in [("Fc", "strSlice"), ("Fc", "Int"), ("c", "^(data|type|newtype) [A-Z]")]:
        yield "large", flags, pattern, ["large.hs"], 4
    for pattern in ("strSlice", "Int"):
        yield "parts", "Fc", pattern, parts, 1


def measure(work, programs, paths, parts, runs, warmups, smaps):
    plans = []
    verified = set()
    for source, flags, pattern, files, jobs in workloads(paths, parts):
        # Identical counts alone could hide different selected lines. Emit
        # the full numbered records once per predicate outside the timer.
        key = source, flags, pattern
        if "c" in flags and key not in verified:
            numbered = flags.replace("c", "n")
            records = reference(work, numbered, pattern, files)
            for cmd in programs.values():
                checked(work, [*cmd, *arguments(numbered, pattern, files)], records)
            del records
            verified.add(key)
        args = arguments(flags, pattern, files, jobs)
        expected = reference(work, flags, pattern, files)
        commands = {key: [*cmd, *args] for key, cmd in programs.items()}
        for cmd in commands.values():
            checked(work, cmd, expected)
        plans.append((source, flags, pattern, jobs, commands, expected))
    print(f"Verified {len(plans)} workloads and {len(verified)} numbered outputs before timing.",
          flush=True)
    # Two programs alternate. With an optional previous build, cycle
    # through all six orders so each program runs in each slot equally.
    orders = list(itertools.permutations(programs))
    results = []
    for source, flags, pattern, jobs, commands, expected in plans:
        times = {key: [] for key in commands}
        for i in range(-warmups, runs):
            for key in orders[i % len(orders)]:
                ms = checked(work, commands[key], expected)
                if i >= 0:
                    times[key].append(ms)
        # GNU time's own process startup is excluded from wall time.
        rss = {}
        for key, cmd in commands.items():
            checked(work, ["/usr/bin/time", "-q", "-f", "%M", "-o", "rss", *cmd], expected)
            rss[key] = int((work / "rss").read_text().strip())
        pages = {key: sampled_rss(work, cmd, expected) for key, cmd in commands.items()} if smaps else {}
        fh, bg = median(times["fhgrep"]), median(times["bgrep"])
        rc, output = expected
        result = output.strip().decode() if source == "large" and "c" in flags and rc == 0 else None
        sampled = f"  smaps {pages['fhgrep']['max_kib']}/{pages['bgrep']['max_kib']} KiB" if pages else ""
        speedup = f"  vs baseline {median(times['baseline'])/fh:.2f}x" if "baseline" in times else ""
        print(f"{source:5} -j{jobs} -{flags:3} {pattern:27}  {fh:7.2f} / {bg:6.2f} ms"
              f"  {fh/bg:5.2f}x  {rss['fhgrep']:6}/{rss['bgrep']:5} KiB"
              f"  {result or str(len(output)) + ' B'}{sampled}{speedup}", flush=True)
        results.append(dict(source=source, flags=flags, pattern=pattern, jobs=jobs, exit=rc,
                            stdout_bytes=len(output), stdout_sha256=digest(output), count=result,
                            ms=times, peak_kib=rss, smaps=pages))
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bgrep", type=Path, default=shutil.which("bgrep") or BUILD / "bgrep")
    parser.add_argument("--baseline", type=Path, help="also verify and time an older fhgrep binary")
    parser.add_argument("--max-ratio", type=float, help="fail if any fhgrep/bgrep median exceeds this")
    parser.add_argument("--libc", choices=("auto", "musl", "system"), default="auto",
                        help="link with static musl when available, or require a specific runtime")
    parser.add_argument("--max-rss-kib", type=int,
                        help="check both GNU time and smaps_rollup against this limit for fhgrep")
    parser.add_argument("--smaps", action="store_true", help="also sample Linux RSS on three separate runs")
    parser.add_argument("--rev", default=CORPUS_REV, help="input source revision (default HEAD)")
    parser.add_argument("--mib", type=int, default=64)
    parser.add_argument("--runs", type=int, default=10)
    parser.add_argument("--warmups", type=int, default=2)
    parser.add_argument("--check-only", action="store_true", help="run only the correctness fixtures")
    parser.add_argument("--self-test", action="store_true", help="fixtures against Python, no bgrep needed")
    opts = parser.parse_args()
    if opts.runs < 1 or opts.warmups < 0 or not 1 <= opts.mib <= 768:
        parser.error("need positive runs, nonnegative warmups, and 1..768 MiB")
    if opts.max_ratio is not None and (not math.isfinite(opts.max_ratio) or opts.max_ratio <= 0
                                       or opts.self_test or opts.check_only):
        parser.error("--max-ratio requires a positive finite ratio and a timing run")
    if opts.max_rss_kib is not None:
        if opts.max_rss_kib < 1 or opts.self_test or opts.check_only:
            parser.error("--max-rss-kib requires a positive limit and a timing run")
        opts.smaps = True
    bgrep = opts.bgrep.resolve()
    if not opts.self_test and not bgrep.is_file():
        parser.error("pass --bgrep PATH or install the verified release as described in bench/grep.md")
    BUILD.mkdir(parents=True, exist_ok=True)
    if opts.baseline and (not opts.baseline.is_file() or opts.baseline.resolve() == FH):
        parser.error("--baseline must point to a separate existing fhgrep executable")
    build_args, compiler_sha256, link = build(opts.libc)
    programs = {"fhgrep": [FH]}
    if not opts.self_test:
        programs["bgrep"] = [bgrep, *BLOOD_MODE]
    if opts.baseline:
        programs["baseline"] = [opts.baseline.resolve()]
    with tempfile.TemporaryDirectory(dir=BUILD) as tmp:
        work = Path(tmp)
        checks = fixtures(work, programs)
        print(f"{checks} fixtures passed for {', '.join(programs)} vs Python.", flush=True)
        if opts.check_only or opts.self_test:
            return
        paths, parts, meta = corpus(work, opts.rev, opts.mib)
        meta.update(bgrep=subprocess.check_output([bgrep, "--version"], text=True).strip(),
                    bgrep_sha256=digest(bgrep.read_bytes()), bgrep_mode=BLOOD_MODE,
                    build_args=build_args, fhgrep_sha256=digest(FH.read_bytes()),
                    compiler_sha256=compiler_sha256, **link,
                    clang=subprocess.check_output([os.environ.get("CLANG", "clang"), "--version"],
                                                  text=True).splitlines()[0],
                    orders=list(itertools.permutations(programs)),
                    checkout_head=subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT,
                                                           text=True).strip(),
                    system=platform.platform(), runs=opts.runs, warmups=opts.warmups, fixtures=checks,
                    smaps_runs=SMAPS_RUNS if opts.smaps else 0,
                    max_ratio=opts.max_ratio, max_rss_kib=opts.max_rss_kib)
        if opts.baseline:
            meta["baseline_sha256"] = digest(opts.baseline.read_bytes())
        print(meta, flush=True)
        print("Times and peak RSS are fhgrep / bgrep. Lower times are better.")
        results = measure(work, programs, paths, parts, opts.runs, opts.warmups, opts.smaps)
        report = BUILD / "results.json"
        report.write_text(json.dumps(dict(metadata=meta, cases=results), indent=2) + "\n")
        print(f"Raw samples: {report}")
        ratios = [median(r["ms"]["fhgrep"]) / median(r["ms"]["bgrep"]) for r in results]
        print(f"Faster in {sum(r < 1 for r in ratios)}/{len(ratios)} cases. "
              f"Worst fhgrep/bgrep median ratio {max(ratios):.4f}.")
        peak = max(r["peak_kib"]["fhgrep"] for r in results)
        print(f"fhgrep highest GNU time peak: {peak} KiB")
        if opts.smaps:
            sampled = max(r["smaps"]["fhgrep"]["max_kib"] for r in results)
            print(f"fhgrep highest smaps_rollup sample: {sampled} KiB")
            peak = max(peak, sampled)
        errors = []
        if opts.max_ratio is not None and max(ratios) > opts.max_ratio:
            errors.append(f"Exceeded the requested ratio limit of {opts.max_ratio}.")
        if opts.max_rss_kib is not None and peak > opts.max_rss_kib:
            errors.append(f"Exceeded the requested RSS limit of {opts.max_rss_kib} KiB.")
        if errors:
            raise SystemExit("\n".join(errors))


if __name__ == "__main__":
    main()
