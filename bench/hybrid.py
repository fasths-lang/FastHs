"""On Windows, compare OS scheduling with the highest reported efficiency class.
Only worker threads of this benchmark have their affinity changed.
"""
import argparse
import concurrent.futures
import ctypes as ct
import json
from pathlib import Path
import random
import statistics
import struct
import threading
import time


def topology():
    kernel = ct.WinDLL("kernel32", use_last_error=True)
    kernel.GetCurrentProcess.restype = ct.c_void_p
    kernel.GetCurrentThread.restype = ct.c_void_p
    kernel.SetThreadAffinityMask.argtypes = [ct.c_void_p, ct.c_size_t]
    kernel.SetThreadAffinityMask.restype = ct.c_size_t
    kernel.GetProcessAffinityMask.argtypes = [ct.c_void_p, ct.c_void_p, ct.c_void_p]
    query = kernel.GetSystemCpuSetInformation
    query.argtypes = [ct.c_void_p, ct.c_uint32, ct.c_void_p, ct.c_void_p, ct.c_uint32]
    size, allowed, system = ct.c_uint32(), ct.c_size_t(), ct.c_size_t()
    if not kernel.GetProcessAffinityMask(kernel.GetCurrentProcess(), ct.byref(allowed), ct.byref(system)):
        raise ct.WinError(ct.get_last_error())
    query(None, 0, ct.byref(size), None, 0)
    data = ct.create_string_buffer(size.value)
    if not query(data, size, ct.byref(size), None, 0):
        raise ct.WinError(ct.get_last_error())
    offset, classes = 0, {}
    while offset < size.value:
        n, kind = struct.unpack_from("<II", data, offset)
        if n < 20 or offset+n > size.value:
            raise ValueError("bad SYSTEM_CPU_SET_INFORMATION")
        if kind == 0:
            group, cpu, core, cache, node, efficiency = struct.unpack_from("<HBBBBB", data, offset+12)
            if group:
                raise ValueError("requires a single Windows processor group")
            if allowed.value & (1 << cpu):
                classes.setdefault(efficiency, []).append(cpu)
        offset += n
    if len(classes) < 2:
        raise RuntimeError("No distinct efficiency classes visible")
    return kernel, classes


def main(args):
    win, classes = topology()
    print("EfficiencyClass -> logical CPUs", classes, flush=True)
    pcores = sum(1 << c for c in classes[max(classes)])
    dll = ct.CDLL(str(args.dll.resolve()))
    compute = dll.hs_benchmark
    compute.argtypes = [ct.c_int64, ct.c_uint64]
    compute.restype = ct.c_uint64
    for seed in [0, 9, 13, 1 << 63]:
        v = seed
        for i in reversed(range(1, 4097)):
            v = ((v*6364136223846793005+i) ^ (v >> 17)) % (1 << 64)
        if compute(4096, seed) != v:
            raise ValueError("kernel mismatch")

    def init(mask):
        if mask and not win.SetThreadAffinityMask(win.GetCurrentThread(), mask):
            raise ct.WinError(ct.get_last_error())

    expected = [compute(args.count, i) for i in range(16)]
    rng = random.Random(419)
    results = {}
    for workers in (1, 4, 8, 16):
        barrier = threading.Barrier(workers+1, timeout=30)

        def run(i):
            barrier.wait()
            return compute(args.count, i)

        samples = {"os": [], "performance": []}
        with concurrent.futures.ThreadPoolExecutor(workers) as os_pool, \
             concurrent.futures.ThreadPoolExecutor(workers, initializer=init, initargs=(pcores,)) as pinned:
            for i in range(args.runs+2):
                order = [("os", os_pool), ("performance", pinned)]
                rng.shuffle(order)
                for name, pool in order:
                    tasks = [pool.submit(run, j) for j in range(workers)]
                    start = time.perf_counter_ns()
                    barrier.wait()
                    values = [t.result() for t in tasks]
                    ms = (time.perf_counter_ns()-start)/1e6
                    if values != expected[:workers]:
                        raise ValueError("worker result mismatch")
                    if i > 1:
                        samples[name].append(ms)
        results[workers] = samples
        print(workers, {k: statistics.median(v) for k, v in samples.items()}, flush=True)
    args.dll.with_suffix(".json").write_text(json.dumps(dict(classes=classes, count=args.count,
                                                           samples=results), indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("dll", type=Path)
    parser.add_argument("--count", type=int, default=10000000)
    parser.add_argument("--runs", type=int, default=11)
    main(parser.parse_args())
