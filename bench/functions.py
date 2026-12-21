"""Count MIR calls independently of wall-clock tests. Linux/ELF."""
import json
import os
from pathlib import Path
import random
import re
import resource
import statistics
import subprocess
import time

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/functions"
SOURCE = ROOT/"tests/ok/recursion_group.hs"


def expected(n):
    cycles, extra = divmod(n, 3)
    return [3+11*cycles+sum([1, 3][:extra]), 7+11*cycles+sum([3, 7][:extra]),
            2*n*n+(n+1)**2+(n ^ 19)+((n+1) ^ 19)+(n ^ 21), -2*n-1]


def count_calls(exe, ir):
    # Count logical entries before inlining. Only this single-threaded test
    # uses the non-atomic counters. Keep them out of the timed executable.
    names = []
    pattern = r"^define internal fastcc [^@\n]+@(\w+)\([^\n]+{\nentry:\n"

    def prefix(match):
        index = len(names)
        names.append(match.group(1))
        return match.group(0) + (f"  %calls.before = load i64, ptr @hits{index}\n"
                                "  %calls.next = add i64 %calls.before, 1\n"
                                f"  store i64 %calls.next, ptr @hits{index}\n")

    body = re.sub(pattern, prefix, ir, flags=re.M)
    header = "".join(f"@hits{i} = internal global i64 0\n" for i in range(len(names)))
    report = "".join(f"  %count{i} = load i64, ptr @hits{i}\n"
                     f"  call void @fast_rt_print_int(i64 %count{i})\n" for i in range(len(names)))
    traced = exe.with_suffix(".count.ll")
    traced.write_text(header + body.replace("  call void @fast_rt_flush()", report+"  call void @fast_rt_flush()"))
    path = exe.with_suffix(".count")
    subprocess.run([os.getenv("CLANG", "clang"), "-O2", "-Wno-override-module", traced, ROOT/"rt/fastrt.o",
                    "-o", path], check=True)
    n = 30001
    numbers = list(map(int, subprocess.check_output([path], input=f"{n}\n".encode()).split()))
    if numbers[:4] != expected(n) or len(numbers) != len(names)+4:
        raise ValueError(numbers[:8])
    return dict(zip(names, numbers[4:]))


def compile_program(mode, level):
    path = WORK/(mode+level)
    subprocess.run([ROOT/"bin/fhs", "-"+level, "--mir-passes="+mode, SOURCE, "-o", path],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    return path


def small_stack():
    resource.setrlimit(resource.RLIMIT_STACK, (256*1024, 256*1024))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    binaries, metrics = {}, {}
    for mode in ("none", "merge", "mutual", "merge,mutual"):
        path = binaries[mode] = compile_program(mode, "O2")
        ir = path.with_suffix(".ll").read_text()
        calls = count_calls(path, ir)
        text = path.with_suffix(".text")
        subprocess.run(["objcopy", "--only-section=.text", "-O", "binary", path, text], check=True)
        metrics[mode] = dict(ir=len(ir), text=text.stat().st_size, entries=calls,
                             hot=sum(x >= 1000 for x in calls.values()), ms=[])
        if sum(name.endswith("_project") for name in calls) != (1 if "merge" in mode else 2):
            raise ValueError("specialization mismatch")
    n = 10000000
    data = f"{n}\n".encode()
    out = subprocess.check_output([compile_program("mutual", "O0")], input=data, timeout=20, preexec_fn=small_stack)
    if list(map(int, out.split())) != expected(n):
        raise ValueError(out)
    rng = random.Random(419)
    for i in range(10):
        order = list(binaries)
        rng.shuffle(order)
        for m in order:
            start = time.perf_counter_ns()
            out = subprocess.check_output([binaries[m]], input=data, timeout=20)
            elapsed = (time.perf_counter_ns()-start)/1e6
            if list(map(int, out.split())) != expected(n):
                raise ValueError((m, out))
            if i:
                metrics[m]["ms"].append(elapsed)
    for name, s in metrics.items():
        print(name, len(s["entries"]), s["hot"], s["ir"], s["text"], statistics.median(s["ms"]))
    (WORK/"samples.json").write_text(json.dumps(metrics, indent=2)+"\n")


if __name__ == "__main__":
    main()
