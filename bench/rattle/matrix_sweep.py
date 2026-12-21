"""Secondary matrix-size sweep, isolated on the leaderboard CPU. No extra votes."""
import argparse
import json
import os
from pathlib import Path
import random
import subprocess
import sys
from types import SimpleNamespace

from run import digest, number, time_group
from summarize import check, combined

SIZES = (128, 384, 512, 768, 1024)
NAMES = ("previous", "current", "Rattle")
HERE = Path(__file__).resolve().parent


def run():
    os.sched_setaffinity(0, {2})
    schedule = SimpleNamespace(runs=15, warmup=3)
    result = dict(pin=2, runs=schedule.runs, warmup=schedule.warmup, seed=419,
                  binaries={k: digest(Path(k).read_bytes()) for k in NAMES}, rows=[])
    rng = random.Random(result["seed"])
    for n in SIZES:
        expected = number(6, n)
        tasks = {k: ["./"+k, "6", str(n)] for k in NAMES}
        samples = time_group(tasks, None, dict.fromkeys(tasks, expected), rng, schedule)
        result["rows"].append(dict(n=n, answer=int(expected), samples=samples))
    print(json.dumps(result))


def verify(data, expected):
    check(data["binaries"] == expected, "wrong matrix binary")
    check([row["n"] for row in data["rows"]] == list(SIZES), "missing matrix size")
    check((data["runs"], data["warmup"], data["seed"], data["pin"]) == (15, 3, 419, 2),
          "matrix schedule")
    times = {}
    for row in data["rows"]:
        n = row["n"]
        check(row["answer"] == int(number(6, n)), "matrix oracle")
        check(set(row["samples"]) == set(NAMES), "matrix implementations")
        times[n] = combined([row["samples"]], data["runs"])
    return times


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("previous", type=Path, help="previous FastHs executable")
    parser.add_argument("current", type=Path, help="current FastHs executable")
    parser.add_argument("rattle", type=Path, help="verified kernels.proved")
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args()
    files = dict(zip(NAMES, [args.previous, args.current, args.rattle]))
    hashes = {k: digest(path.read_bytes()) for k, path in files.items()}
    cmd = ["bwrap", "--die-with-parent", "--unshare-all", "--new-session", "--cap-drop", "ALL",
           "--clearenv", "--setenv", "PATH", "/usr/bin:/bin", "--ro-bind", "/usr", "/usr",
           "--symlink", "usr/lib", "/lib", "--symlink", "usr/lib64", "/lib64",
           "--dev", "/dev", "--proc", "/proc", "--tmpfs", "/tmp"]
    for name in ("run.py", "summarize.py", "matrix_sweep.py"):
        files[name] = HERE/name
    for name, path in files.items():
        cmd += ["--ro-bind", str(path.resolve()), "/w/"+name]
    raw = subprocess.check_output(cmd+["--chdir", "/w", "python3", "-B", "matrix_sweep.py", "--inner"],
                                  timeout=180)
    times = verify(json.loads(raw), hashes)
    with args.out.open("xb") as f:
        f.write(raw)
    print(json.dumps(times))


if __name__ == "__main__":
    if sys.argv[1:] == ["--inner"]:
        run()
    else:
        main()
