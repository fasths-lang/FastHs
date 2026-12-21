"""One tracked run followed by a warm-up and nine interleaved samples."""
from containers import ROOT, build
import json
import random
import statistics
import subprocess
import time

WORK = ROOT/"build/perf-goal/memory"


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    kernels = {mode: build(ROOT, "mem-"+mode, ["--mir-passes="+mode], work=WORK, source="memory.hs")
               for mode in ("none", "stack", "escape,stack", "escape,stack,reuse", "escape,stack,update", "regions")}
    normal, tagged = [build(ROOT, "layout-"+mode, ["--mir-passes="+mode], work=WORK, source="layouts.hs")
                      for mode in ("none", "tags")]
    n = 2000000
    cases = {"boxes-"+k: (exe, f"0 {n}", n*(n+1)+12*n) for k, exe in kernels.items() if k != "regions"}
    for mode in ("none", "regions"):
        cases["empty-"+mode] = (kernels[mode], f"1 {n}", n*(n+1)//2+n)
    n, rounds = 1048576, 16
    tri = n*(n-1)//2
    for i, (name, expected) in enumerate([("enum", n*3//2), ("bool", n//2), ("int-bool", n//2),
                                          ("byte", n*255//2), ("int-byte", n*255//2), ("AoS-x", tri),
                                          ("AoS-xyz", tri*6), ("SoA-x", tri), ("SoA-xyz", tri*6)]):
        cases[name] = normal, f"{i} {n} {rounds}", expected*rounds
    cases["enum-narrow"] = (tagged, *cases["enum"][1:])
    rng = random.Random(419)
    results = {}
    for r in range(11):
        order = list(cases)
        rng.shuffle(order)
        for name in order:
            path, data, expected = cases[name]
            if not r:
                path = path.with_suffix(".tracked")
            t0 = time.perf_counter_ns()
            proc = subprocess.run([path], input=(data+"\n").encode(), capture_output=True, timeout=30)
            ms = (time.perf_counter_ns()-t0)/1e6
            if proc.returncode != 0 or int(proc.stdout) != expected:
                raise ValueError((name, expected, proc.stdout, proc.stderr))
            if not r:
                results[name] = dict(metrics=json.loads(proc.stderr.split(b"FASTHS_METRICS ")[1]), ms=[])
            elif r > 1:
                results[name]["ms"].append(ms)
    for name in cases:
        s = results[name]
        print(name, s["metrics"]["allocations"], s["metrics"]["region_peak_bytes"],
              round(statistics.median(s["ms"]), 3))
    (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    main()
