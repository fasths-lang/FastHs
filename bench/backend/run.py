"""Local Linux one-owner TCP comparison. No deployed endpoints or credentials."""
import argparse
from contextlib import ExitStack
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "tests/backend"))
from reactor import clients, launch
from support import build

BIN = ROOT / "build/backend-bench"


def prepare():
    BIN.mkdir(parents=True, exist_ok=True)
    build(ROOT / "examples/backend/Echo.hs", BIN / "FastHs", ["reactor.c", "linux.c"])
    build(HERE / "Dispatch.hs", BIN / "dispatch")
    build(HERE / "TraceBench.hs", BIN / "trace", ["worker.c"], ["-lpthread"])
    for name, file, flags in [("serial", "echo", ["-DSERIAL"]), ("epoll", "echo", []),
                              ("load", "load", [])]:
        subprocess.run(["g++", "-std=c++23", "-O3", "-Wall", "-Wextra", "-Werror", *flags,
                        HERE / (file + ".cpp"), "-o", BIN / name], check=True)
    subprocess.run(["cargo", "build", "--offline", "--locked", "--release", "--manifest-path",
                    HERE / "Cargo.toml", "--target-dir", BIN / "rust"], check=True)


def ticks(pid):
    return sum(map(int, Path(f"/proc/{pid}/stat").read_text().split()[13:15]))


def measure(exe, n, total, cpus):
    with ExitStack() as stack:
        endpoints, peers = clients(stack, n)
        for sock in endpoints:
            sock.setblocking(True)
        fds = [s.fileno() for s in endpoints]
        with launch(exe, peers) as child:
            try:
                os.sched_setaffinity(child.pid, {cpus[0]})
                time.sleep(0.05)
                before = ticks(child.pid)
                time.sleep(0.25)
                idle = ticks(child.pid) - before
                start = ticks(child.pid)
                cmd = ["taskset", "-c", str(cpus[1]), BIN / "load", str(total // n), *map(str, fds)]
                row = json.loads(subprocess.check_output(cmd, pass_fds=fds, timeout=30))
                assert row["responses"] == total
                row["idle_ticks"] = idle
                row["cpu_ticks"] = ticks(child.pid) - start
                info = Path(f"/proc/{child.pid}/status").read_text()
                row["rss_kib"] = int(info.split("VmHWM:")[1].split()[0])
                for sock in endpoints:
                    sock.close()
                assert child.wait(timeout=5) == 0
                return row
            finally:
                if child.poll() is None:
                    child.kill()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--rounds", type=int, default=8)
    p.add_argument("--total", type=int, default=32768)
    args = p.parse_args()
    if args.rounds < 1 or not 32 <= args.total <= 10_000_000 or args.total % 32:
        p.error("use a positive round count and a multiple of 32 requests")
    if not __debug__:
        sys.exit("Python assertions are required")
    prepare()
    available = sorted(os.sched_getaffinity(0))
    if len(available) < 2:
        p.error("two cores required")
    cpus = [available[0], available[len(available)//2]]
    print("server and client CPU", cpus, "ticks/s", os.sysconf("SC_CLK_TCK"), flush=True)
    output = []
    targets = {"serial": BIN / "serial", "epoll": BIN / "epoll",
               "tokio": BIN / "rust/release/echo-tokio", "FastHs": BIN / "FastHs"}
    order = list(targets)
    for clients_count in [1, 32]:
        for r in range(args.rounds):
            for key in order:
                row = measure(targets[key], clients_count, args.total, cpus)
                row.update(server=key, clients=clients_count, round=r)
                output.append(row)
                print(json.dumps(row), flush=True)
            order = order[1:] + order[:1]
    dispatch = []
    trace = {"on": [], "off": []}
    for _ in range(args.rounds):
        lookup = subprocess.check_output(["taskset", "-c", str(cpus[0]), BIN / "dispatch"],
                                         text=True, timeout=10)
        dispatch.append(int(lookup) / 20000)
        for mode in trace:
            value = subprocess.check_output(["taskset", "-c", str(cpus[0]), BIN / "trace", mode],
                                            text=True, timeout=10)
            trace[mode].append(int(value) / 100000)
    result = {"measurements": output, "span_ns": trace, "dispatch_ns": dispatch,
              "cpus": cpus, "clock_ticks": os.sysconf("SC_CLK_TCK")}
    (BIN / "results.json").write_text(json.dumps(result, indent=2) + "\n")
    for count in [1, 32]:
        for key in targets:
            rows = [r for r in output if r["server"] == key and r["clients"] == count]
            print(count, key, {metric: (max if metric in ("max_us", "idle_ticks") else statistics.median)(
                r[metric] for r in rows) for metric in
                ("rps", "p50_us", "p99_us", "max_us", "cpu_ticks", "idle_ticks", "rss_kib")})
    print("median ns per lookup", statistics.median(dispatch))
    print("median ns per sample", {k: statistics.median(v) for k, v in trace.items()})


if __name__ == "__main__":
    main()
