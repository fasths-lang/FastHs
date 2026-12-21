"""Linux: isolate memory used by the nested MIR verifier region in bin/fhs.ll."""
import argparse
import hashlib
import os
from pathlib import Path
import random
import re
import statistics
import subprocess

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/mir-memory"


def compiler(scope, ir):
    # Build both from the same verified compiler IR. In the control remove
    # just the scratch scope, leaving every call to the verifier in place.
    if not scope:
        check = (rb"  %\w+ = call i64 @fhs_verifier_space\(\)\n"
                 rb"  call void @fast_rt_region_enter\(i64 %\w+\)\n"
                 rb"((?:  [^\n]*\n){0,5}  [^\n]*_Fhs_MirOpt_verifyInRegion\([^\n]*\n)"
                 rb"  call void @fast_rt_region_exit\(\)\n")
        ir, count = re.subn(check, rb"\1", ir)
        if count != 1:
            raise ValueError("expected a single verifier region in bin/fhs.ll")
    exe = WORK / ("scoped" if scope else "control")
    source = exe.with_suffix(".ll")
    source.write_bytes(ir)
    subprocess.run(["opt", "-passes=verify", "-disable-output", source], check=True)
    subprocess.run([os.getenv("CLANG", "clang"), "-O1", "-Wno-override-module",
                    "-fno-builtin", "-fno-stack-protector", "-ffunction-sections", "-fdata-sections",
                    "-DFAST_POOL_SIZE=4294967296ULL", "-Wl,--gc-sections", "-mcmodel=medium",
                    "-no-pie", source, ROOT / "rt/fastrt.c", ROOT / "rt/fhs_winenv.c", "-o", exe],
                   check=True)
    return exe


def measure(runs):
    WORK.mkdir(parents=True, exist_ok=True)
    ir = (ROOT / "bin/fhs.ll").read_bytes()
    versions = [compiler(scope, ir) for scope in (False, True)]
    rng = random.Random(419)
    for mode in ("none", "all"):
        samples = {v: [] for v in versions}
        digest = None
        for _ in range(runs):
            rng.shuffle(versions)
            for v in versions:
                output = WORK / "main.ll"
                subprocess.run(["/usr/bin/time", "-f", "%M", "-o", WORK / "rss", v,
                                "--mir-passes=" + mode, "-O2", "-S", "--pool=4294967296",
                                "-isrc", "src/Main.hs", "-o", output], cwd=ROOT,
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
                h = hashlib.sha256(output.read_bytes()).hexdigest()
                if digest and h != digest:
                    raise ValueError((mode, v, h, digest))
                digest = h
                samples[v].append(int((WORK / "rss").read_text()))
        for v, values in samples.items():
            print(mode, v.name, statistics.median(values), "KiB", values, digest, flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=int, default=3)
    measure(parser.parse_args().runs)
