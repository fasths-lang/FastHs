#!/usr/bin/env python3
"""Train an opt-in FastHs inlining profile from a trusted offline workload."""
import argparse
from collections import Counter
from pathlib import Path
import os
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]


def call_counts(report):
    names = {}
    edges = Counter()
    target = None
    for line in report.splitlines():
        record = re.fullmatch(r"(c?fn)=(?:\((\d+)\) ?)?(.*)", line)
        if record:
            kind, number, name = record.groups()
            if name and number:
                names[number] = name
            target = (name or names.get(number)) if kind == "cfn" else None
        elif line.startswith("calls="):
            if target:
                edges[target] += int(line[6:].split()[0])
            target = None
    return edges


def encode(mir, counts, minimum):
    known = set(re.findall(r"^fn (\w+)", mir, re.M))
    hot = [name for name in known if counts[name] >= minimum]
    if not hot:
        raise ValueError("no matching hot MIR function in the training workload")
    hot = sorted(hot, key=lambda s: (-counts[s], s))[:256]
    return "FHS-PGO-1\n" + "\n".join(hot) + "\n\n" + mir


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("-o", "--output", required=True, type=Path)
    parser.add_argument("--input", type=Path)
    parser.add_argument("--min-calls", type=int, default=100)
    parser.add_argument("--compiler", default=os.environ.get("FHS", ROOT / "bin/fhs"))
    parser.add_argument("--include", action="append", default=[], type=Path)
    parser.add_argument("--legacy-regions", action="store_true")
    parser.add_argument("--allow-io", action="store_true")
    opts = parser.parse_args()
    if opts.min_calls < 1:
        parser.error("min-calls must be positive")
    if opts.output.exists():
        parser.error("choose an unused output path")
    with tempfile.TemporaryDirectory(prefix="fasths-train-") as d:
        app = Path(d) / "train"
        report = Path(d) / "calls"
        flags = ["-i" + str(p) for p in opts.include]
        if opts.allow_io:
            flags.append("--allow-io")
        if opts.legacy_regions:
            flags.append("--legacy-regions")
        cmd = [str(opts.compiler), "-O0", "--mir-passes=none", "--dump-mir",
               *flags, str(opts.source), "-o", str(app)]
        run = subprocess.run(cmd, check=True, stdout=subprocess.PIPE,
                             env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        mir = run.stdout.decode()
        if not mir.startswith("=== MIR Layouts"):
            raise ValueError("unexpected MIR dump")
        subprocess.run(["valgrind", "--tool=callgrind", "--collect-jumps=no", "--quiet",
                        "--callgrind-out-file=" + str(report), str(app)],
                       input=opts.input.read_bytes() if opts.input else b"", check=True,
                       stdout=subprocess.DEVNULL)
        counts = call_counts(report.read_text(errors="replace"))
        profile = encode(mir, counts, opts.min_calls)
        with opts.output.open("x", encoding="utf-8", newline="\n") as out:
            out.write(profile)


if __name__ == "__main__":
    main()
