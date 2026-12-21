"""Run one uninterrupted, monotonic-time native stream, with independent C results."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "qa/runtime"))
from instrument import instrument


def digest(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()


def retain(source, output, expected):
    """Preserve the tested bytes, including when the output filesystem differs."""
    if digest(source) != expected:
        raise ValueError("source replay executable digest mismatch")
    # Exclusive creation also catches a file appearing during a long soak.
    fd = os.open(output, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o755)
    with os.fdopen(fd, "wb") as dst, source.open("rb") as src:
        shutil.copyfileobj(src, dst)
    if digest(output) != expected:
        raise ValueError("retained replay executable digest mismatch")


def validate(measure, events, seconds, elapsed_ns, baseline=False):
    if (measure["events"] < events or sum(measure["kinds"]) != measure["events"]
            or measure["samples"] != (measure["events"] + 1023) // 1024
            or not 0 < measure["elapsed_ns"] <= elapsed_ns
            or measure["elapsed_ns"] < seconds * 10**9):
        raise ValueError("incomplete stream or inconsistent timing")
    if not baseline and any(measure[k] != 0 for k in ("allocations", "region_peak_bytes", "region_depth")):
        raise ValueError("unexpected allocation or unbalanced region")


def run(args, folder, report):
    keep = args.keep_executable
    if keep is not None:
        if keep.exists() or keep.is_symlink():
            raise FileExistsError("replay executable already exists: " + str(keep))
        keep.parent.mkdir(parents=True, exist_ok=True)
    baseline = bool(args.baseline)
    target = args.baseline.resolve() if baseline else ROOT
    compiler, src = target / "bin/fhs", ROOT / "qa/profile/zero.hs"
    cc = os.environ.get("CLANG", "clang")
    if os.path.dirname(cc):
        cc = str(Path(cc).resolve())
    ll, exe = folder / "stream.ll", folder / "stream"
    options = ["-O2", "-S"] if baseline else ["--safe", "-O2", "-S"]
    inputs = {"compiler_sha256": compiler, "input_sha256": src, "replay_c_sha256": HERE / "replay.c"}
    report.update({key: digest(path) for key, path in inputs.items()})
    report.update(options=options,
                  seed=args.seed, baseline=baseline, required_events=args.events, required_seconds=args.seconds)
    subprocess.run([compiler, *options, src, "-o", ll], env=dict(os.environ, FASTHS_DIR=str(target)),
                   check=True, timeout=90)
    report["llvm_ir_sha256"] = digest(ll)
    if not baseline:
        ll.write_text(instrument(ll.read_text()))
        inputs["instrumented_ir_sha256"] = ll
        report["instrumented_ir_sha256"] = digest(ll)
    subprocess.run([os.environ.get("OPT", "opt"), "-passes=verify", "-disable-output", ll],
                   check=True, timeout=60)
    # Use stable compile input names even when the worker's checkout and
    # temporary paths differ. Include the real runtime in this private build.
    harness = folder / "replay.c"
    shutil.copyfile(inputs["replay_c_sha256"], harness)
    if digest(harness) != report["replay_c_sha256"]:
        raise ValueError("replay harness changed during preparation")
    (folder / "rt").mkdir()
    for path in (target / "rt/fastrt.c", *(target / "rt").glob("*.inc")):
        shutil.copyfile(path, folder / "rt" / path.name)
    flags = ["-O2", "-Wno-override-module", "-fno-builtin", "-ffunction-sections", "-fdata-sections",
             "-Wl,--gc-sections", "-Irt"]
    if not baseline:
        flags.append("-DFAST_RT_TRACK")
    subprocess.run([cc, *flags, ll.name, harness.name, "-o", exe.name], cwd=folder, check=True, timeout=120)
    report.update(artifact_sha256=digest(exe), flags=flags)
    start = time.monotonic_ns()
    proc = subprocess.run([exe, str(args.events), str(args.seconds), str(args.seed)], stdout=subprocess.PIPE,
                          check=True, timeout=args.seconds + max(120, args.events // 500000))
    elapsed = time.monotonic_ns() - start
    measure = json.loads(proc.stdout)
    if not isinstance(measure, dict) or measure.keys() & report.keys():
        raise ValueError("invalid replay measurement fields")
    validate(measure, args.events, args.seconds, elapsed, baseline)
    if digest(exe) != report["artifact_sha256"] or any(digest(path) != report[key] for key, path in inputs.items()):
        raise ValueError("replay inputs or executable changed during run")
    if keep is not None:
        retain(exe, keep, report["artifact_sha256"])
    report.update(measure)
    report["status"] = "dynamically_tested"


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--events", type=int, default=1000000)
    p.add_argument("--seconds", type=int, default=0)
    p.add_argument("--seed", type=int, default=419)
    p.add_argument("--report", required=True, type=Path)
    p.add_argument("--keep-executable", type=Path, help="save the tested replay executable to a new path")
    p.add_argument("--baseline", type=Path, help="untracked comparison only, excluded from acceptance")
    args = p.parse_args()
    keep = args.keep_executable
    if keep is not None:
        if (keep.resolve() == args.report.resolve() or
                (keep.exists() and args.report.exists() and keep.samefile(args.report))):
            p.error("report and replay executable must be distinct")
    if not (0 < args.events < 2**63 and 0 <= args.seconds <= 31536000 and 0 < args.seed < 2**64):
        p.error("expected positive event count, nonzero uint64 seed and duration in [0, 31536000]")
    args.report.parent.mkdir(parents=True, exist_ok=True)
    report = {"kind": "stream-replay", "status": "pending"}
    args.report.write_text(json.dumps(report))
    try:
        with tempfile.TemporaryDirectory() as d:
            run(args, Path(d), report)
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as exc:
        report.update(status="failed", detail=str(exc))
    args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps(report))
    return int(report["status"] != "dynamically_tested")


if __name__ == "__main__":
    raise SystemExit(main())
