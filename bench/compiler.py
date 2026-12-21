"""Isolate the specialization table against 1bade48's textual key on Linux.

Rebuild the control with the current compiler sources except for the memo
representation. Both binaries must emit identical IR for each test.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import random
import shutil
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT / "build/perf-goal/compiler"
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
FLAGS = ["-O1", "--pool=4294967296"]
BASE = "1bade48b49e2d17deae2e37a4949c5ac53f60c23"


def control():
    path = WORK/"control"
    path.mkdir(exist_ok=True)
    shutil.copytree(ROOT/"src", path/"src", dirs_exist_ok=True)
    spec = path/"src/Fhs/Spec.hs"
    now = spec.read_text()
    old = subprocess.check_output(["git", "show", BASE+":src/Fhs/Spec.hs"], cwd=ROOT, text=True)
    start = "       let hid = headIdentityKey h\n           key = SpecKey"
    end = "checkLimits ::"
    now = (now[:now.index(start)]+old[old.index("       let regPfx"):old.index(end)] +
           now[now.index(end):])
    now = (now[:now.index("-- Structural specialization table.")] +
           old[old.index("shapeVal ::"):old.index("valDepth ::")] + now[now.index("valDepth ::"):])
    now = now.replace("  Memo\n  (StrMap Int)", "  (StrMap Str)\n  (StrMap Int)")
    now = now.replace("spMemo :: SpecState -> Memo", "spMemo :: SpecState -> StrMap Str")
    now = now.replace("SpecState cprog [] smEmpty [] emptyMemo", "SpecState cprog [] smEmpty [] smEmpty")
    spec.write_text(now)
    exe = path/"fhs"
    subprocess.run([ROOT/"bin/fhs", *FLAGS, "-isrc", "src/Main.hs", ROOT/"rt/fhs_winenv.c", "-o", exe],
                   cwd=path, env=ENV, check=True)
    return exe


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--reference", type=Path, help="already built control")
    parser.add_argument("--current", type=Path, default=ROOT/"bin/fhs")
    parser.add_argument("--runs", type=int, default=7)
    args = parser.parse_args()
    WORK.mkdir(parents=True, exist_ok=True)
    sh = WORK/"shapes.hs"
    sh.write_text("module Main where\napply :: (Int -> Int) -> Int -> Int\n"
                  "apply f n = if n == 0 then 0 else f n + apply f (n-1)\n"
                  "work :: Int -> Int\nwork n =\n  let\n"+
                  "".join(f"    x{i} = apply (\\z -> z + {i}) n\n" for i in range(180))+
                  "  in "+"+".join(f"x{i}" for i in range(180))+"\n"
                  "main :: IO ()\nmain = readInt >>= (\\n -> printInt (work n))\n")
    compilers = {"text": args.reference or control(), "structured": args.current}
    results = {}
    rng = random.Random(419)
    for src in (sh, ROOT/"src/Main.hs", ROOT/"tests/ok/lambda.hs"):
        samples = results[src.name] = {k: dict(ms=[], kib=[]) for k in compilers}
        hashes = set()
        for i in range(args.runs+1):
            order = list(compilers)
            rng.shuffle(order)
            for mode in order:
                output = WORK/(mode+".ll")
                rss = WORK/"rss.txt"
                start = time.perf_counter_ns()
                subprocess.run(["/usr/bin/time", "-f", "%M", "-o", rss, compilers[mode], "-S",
                                *FLAGS, "-isrc", src, "-o", output], cwd=ROOT, env=ENV, check=True)
                ms = (time.perf_counter_ns()-start)/1e6
                hashes.add(hashlib.sha256(output.read_bytes()).hexdigest())
                if i:
                    samples[mode]["ms"].append(ms)
                    samples[mode]["kib"].append(int(rss.read_text()))
        if len(hashes) != 1:
            raise ValueError((src, hashes))
        for mode in compilers:
            print(src.name, mode, *[statistics.median(samples[mode][k]) for k in ("ms", "kib")], flush=True)
        samples["sha256"] = hashes.pop()
    (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    main()
