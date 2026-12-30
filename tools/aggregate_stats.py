#!/usr/bin/env python3
"""Read dynamic pre-LLVM record traffic in a disposable offline build."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]

COUNTERS = r"""
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static _Thread_local uint64_t copies, records;
static void report(void) {
    fprintf(stderr, "FHS_AGGREGATES %" PRIu64 " %" PRIu64 "\n", copies, records);
}
void fhs_meter_begin(void) {
    if (atexit(report)) abort();
}
void fhs_meter_add(uint64_t bytes, uint64_t count) {
    if (bytes > UINT64_MAX - copies || count > UINT64_MAX - records) abort();
    copies += bytes;
    records += count;
}
"""


def instrument(ir):
    """Count full %L stores using LLVM's own target stride, never MIR estimates."""
    if "@fhs_meter_" in ir or re.search(r"call .*@fast_rt_parallel", ir):
        raise ValueError("expected a fresh single-threaded FastHs workload")
    lines = []
    entry = False
    inserted = False
    for line in ir.splitlines():
        if re.match(r"define .*@fast_main\(", line):
            entry = True
        elif entry and line.strip() and not line.strip().endswith(":"):
            lines.append("  call void @fhs_meter_begin()")
            entry, inserted = False, True
        match = re.match(r"\s*store (%L\d+) ", line)
        if match:
            width = f"ptrtoint (ptr getelementptr ({match[1]}, ptr null, i64 1) to i64)"
            lines.append(f"  call void @fhs_meter_add(i64 {width}, i64 0)")
        if line.strip() == "; fhs.materialize":
            lines.append("  call void @fhs_meter_add(i64 0, i64 1)")
        lines.append(line)
    if not inserted:
        raise ValueError("missing FastHs entry")
    lines.extend(["declare void @fhs_meter_add(i64, i64)", "declare void @fhs_meter_begin()", ""])
    return "\n".join(lines)


def measure(path, data=b"", helpers=()):
    ir = path.read_text(encoding="utf-8")
    with tempfile.TemporaryDirectory(prefix="fasths-meter-") as tmp:
        source = Path(tmp) / "probe.ll"
        runtime = Path(tmp) / "counters.c"
        image = Path(tmp) / "probe"
        source.write_text(instrument(ir), encoding="utf-8")
        runtime.write_text(COUNTERS, encoding="utf-8")
        subprocess.run([os.environ.get("CLANG", "clang"), "-O2", "-fno-builtin",
                        "-Wno-override-module", source, runtime, ROOT / "rt/fastrt.c",
                        *helpers, "-o", image], check=True)
        result = subprocess.run([image], input=data, capture_output=True, check=True)
    counts = re.findall(rb"^FHS_AGGREGATES (\d+) (\d+)$", result.stderr, re.M)
    if len(counts) != 1:
        raise ValueError("missing or ambiguous measurement")
    copied, records = map(int, counts[0])
    return dict(bytes_copied=copied,
                aggregate_materializations=records if "; fhs.materialize" in ir else None,
                stdout_sha256=hashlib.sha256(result.stdout).hexdigest(),
                scope="dynamic full %L stores and marked constructor writes before LLVM optimization")


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("ir", type=Path)
    p.add_argument("--input", type=Path)
    p.add_argument("--helper", type=Path, action="append", default=[])
    args = p.parse_args()
    print(json.dumps(measure(args.ir, args.input.read_bytes() if args.input else b"", args.helper)))
