"""Offline instruction, allocation and CPU-model probes. Never time these builds."""
from collections import Counter
import json
import math
import os
import re
import shutil
import subprocess

from qa.runtime.instrument import instrument
from tools import aggregate_stats

CACHE = ("--I1=32768,8,64", "--D1=32768,8,64", "--LL=8388608,16,64")
EVENTS = ("Ir", "Dr", "Dw", "Bc", "Bcm", "D1mr", "DLmr")
CPUS = ("skylake", "alderlake", "znver4", "apple-m1")
KERNELS = ("adt", "loop", "mir")
ITERATIONS = 1000
CLANG = os.environ.get("CLANG", "clang")
# Both the loader and the serial runtime scan the process environment.
# Keep measurements independent of runner secrets and job metadata.
RUNTIME_ENV = {"LC_ALL": "C", "FASTHS_HW": "off", "FASTHS_SIMD": "baseline"}
# Keep a single, comparable scalar iteration in each probe. Native execution
# and Cachegrind always use the fully optimized, verified application.
MODEL_FLAGS = ("-O2", "-fno-unroll-loops", "-fno-vectorize", "-fno-slp-vectorize",
               "-Wno-override-module", "-fno-stack-protector", "-fno-builtin",
               "-fno-jump-tables", "-mllvm", "-max-jump-table-size=1")


def run(command, data=b"", cwd=None, env=None, timeout=240):
    result = subprocess.run(command, input=data, capture_output=True, cwd=cwd, env=env, timeout=timeout)
    if result.returncode:
        raise RuntimeError(f"{command} exited {result.returncode}: "
                           f"{result.stderr[-2000:]!r} {result.stdout[-400:]!r}")
    return result


def check_output(result, sample):
    if result.stdout != sample.stdout:
        raise ValueError(f"{sample.stdin!r}: expected {sample.stdout[:80]!r}, got {result.stdout[:80]!r}")


def parse_cachegrind(data, frames):
    """Keep whole-process numbers and attribute costs to verified routines."""
    events = None
    totals = None
    name = None
    hot = Counter()
    for line in data.splitlines():
        if line.startswith("events:"):
            if events is not None:
                raise ValueError("duplicate Cachegrind header")
            events = line.split()[1:]
            if not set(EVENTS) <= set(events) or len(set(events)) != len(events):
                raise ValueError("missing or duplicate Cachegrind events")
        elif line.startswith("fn="):
            name = line[3:]
        elif line.startswith("summary:"):
            if totals is not None:
                raise ValueError("duplicate Cachegrind summary")
            totals = [int(x) for x in line.split()[1:]]
        elif name in frames and line and line[0].isdigit():
            counts = [int(x) for x in line.split()[1:]]
            if not events or len(counts) != len(events) or min(counts) < 0:
                raise ValueError("incomplete Cachegrind attribution")
            hot[name] += counts[events.index("Ir")]
    if not events or not totals or len(totals) != len(events) or min(totals) < 0:
        raise ValueError("incomplete Cachegrind summary")
    counts = dict(zip(events, totals))
    if hot["fast_main"] <= 0 or not 0 < sum(hot.values()) <= counts["Ir"]:
        raise ValueError("missing or inconsistent verified frame counts")
    return {"events": counts, "frame_ir": dict(hot.most_common()), "verified_ir": sum(hot.values())}


def cachegrind(binary, sample, frames, env):
    # Resolve the tool before dropping PATH. A relocated Valgrind also needs
    # its private tool directory. Never forward VALGRIND_OPTS or the home rc.
    tool = shutil.which("valgrind", path=env.get("PATH"))
    if not tool:
        raise FileNotFoundError("valgrind")
    runtime = RUNTIME_ENV.copy()
    if "VALGRIND_LIB" in env:
        runtime["VALGRIND_LIB"] = env["VALGRIND_LIB"]
    output = binary.with_suffix(".cg")
    output.unlink(missing_ok=True)
    result = run([tool, "--command-line-only=yes", "--tool=cachegrind",
                  "--cache-sim=yes", "--branch-sim=yes",
                  *CACHE, f"--cachegrind-out-file={output.name}", "./" + binary.name],
                 sample.stdin, env=runtime, cwd=binary.parent)
    check_output(result, sample)
    return parse_cachegrind(output.read_text(), frames)


def tracked_build(root, binary):
    """Instrument the exact IR of the certified application, in a separate file."""
    path = binary.with_suffix(".tracked.ll")
    ir = binary.with_suffix(".ll").read_text()
    path.write_text(aggregate_stats.instrument(instrument(ir)))
    counters = binary.with_suffix(".counts.c")
    counters.write_text(aggregate_stats.COUNTERS)
    tracked = binary.with_suffix(".tracked")
    run([CLANG, "-O2", "-march=x86-64", "-fno-builtin", "-Wno-override-module", "-DFAST_RT_TRACK",
         path, counters, root / "rt/fastrt.c", "-o", tracked])
    return tracked, "; fhs.materialize" in ir


def allocations(tracked, sample, env, marked=True):
    result = run([tracked], sample.stdin, env=env)
    check_output(result, sample)
    lines = result.stderr.splitlines()
    prefix = b"FASTHS_METRICS "
    metrics = [line for line in lines if line.startswith(prefix)]
    counters = re.findall(rb"^FHS_AGGREGATES (\d+) (\d+)$", result.stderr, re.M)
    if len(lines) != 2 or len(metrics) != 1 or len(counters) != 1:
        raise ValueError("missing or ambiguous allocator report")
    fields = json.loads(metrics[0][len(prefix):])
    fields["bytes_copied"] = int(counters[0][0])
    # Old compiler snapshots did not emit constructor markers. Absence
    # alone is insufficient evidence of zero materializations.
    fields["aggregate_materializations"] = int(counters[0][1]) if marked else None
    for key in ("errors", "allocations", "inline_allocations", "region_peak_bytes", "region_max_depth"):
        if type(fields[key]) is not int or fields[key] < 0:
            raise ValueError("invalid allocator metric " + key)
    if fields["errors"] or fields["inline_allocations"] > fields["allocations"]:
        raise ValueError("inconsistent allocator report")
    return fields


def kernel(assembly, arm):
    """Select exactly one straight-line inner loop in fast_main with a back edge."""
    comment = ";" if arm else "#"
    label = None
    headers = []
    owner = None
    lines = assembly.splitlines()
    for i, line in enumerate(lines):
        if line.startswith(("_fast_main:", "fast_main:")):
            owner = "fast_main"
        elif "End function" in line:
            owner = None
        if owner and (match := re.match(r"^(\.?LBB\d+_\d+):", line)):
            label = match[1]
        if owner and "This Inner Loop Header:" in line:
            headers.append((label, i))
    if len(headers) != 1 or not headers[0][0]:
        raise ValueError("expected one labeled inner loop in fast_main")
    label, start = headers[0]
    body = []
    for line in lines[start+1:]:
        ins = line.partition(comment)[0].strip()
        if not ins or ins.startswith(".cfi_"):
            continue
        if ins.startswith(".") or ":" in ins:
            break
        op = ins.split()[0]
        body.append(ins)
        if re.fullmatch(r"(?:j\w+|b\.\w+|cbn?z|tbn?z)", op) and ins.split()[-1] == label:
            if len(body) > 1 and not op.startswith("jmp") and op not in ("b.al", "b.nv"):
                return label + ":\n" + "\n".join(body) + "\n"
            break
        if op.startswith(("j", "call", "ret", "b.", "cb", "tb")) or op in ("bl", "blr", "b", "br"):
            break
    raise ValueError("unexpected control flow in hot loop")


def model(binary, cpu):
    arm = cpu == "apple-m1"
    target = "arm64-apple-macos15" if arm else "x86_64-unknown-linux-gnu"
    architecture = ("-mcpu=" if arm else "-march=") + cpu
    assembly = run([CLANG, "-target", target, architecture, *MODEL_FLAGS, "-S",
                    binary.with_suffix(".ll"), "-o", "-"])
    if assembly.stderr:
        raise ValueError(f"Clang diagnostic for {cpu}: {assembly.stderr[:500]!r}")
    body = kernel(assembly.stdout.decode(), arm)
    result = run(["llvm-mca", "-mtriple=" + target, "-mcpu=" + cpu,
                  f"-iterations={ITERATIONS}", "-json"], body.encode())
    if result.stderr:
        raise ValueError(f"llvm-mca diagnostic for {cpu}: {result.stderr[:500]!r}")
    report = json.loads(result.stdout)
    region, = report["CodeRegions"]
    summary = region["SummaryView"]
    if (report["SimulationParameters"]["-mcpu"] != cpu or summary["Iterations"] != ITERATIONS
            or summary["Instructions"] != (len(body.splitlines()) - 1) * ITERATIONS
            or any(not math.isfinite(summary[key]) or summary[key] <= 0
                   for key in ("TotalCycles", "IPC", "BlockRThroughput", "TotaluOps"))):
        raise ValueError(f"incomplete llvm-mca result for {cpu}")
    # LLVM 18 renders the index suffix of some ports as a control byte.
    resources = ["".join(c if c.isprintable() else str(ord(c)) for c in name)
                 for name in report["TargetInfo"]["Resources"]]
    pressure = {resources[item["ResourceIndex"]]: item["ResourceUsage"]
                for item in region["ResourcePressureView"]["ResourcePressureInfo"]
                if item["InstructionIndex"] == len(region["Instructions"])}
    if not pressure or any(not math.isfinite(x) or x < 0 for x in pressure.values()):
        raise ValueError(f"missing or invalid resource pressure for {cpu}")
    return {"summary": summary, "body": body, "pressure": pressure, "target": target}
