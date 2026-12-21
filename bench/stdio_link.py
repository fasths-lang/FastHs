"""Linux ELF. Link identical IR to either a direct seek dependency or a
per-file position callback. No instruction alignment is forced.
"""
import json
import os
import random
import re
import statistics
import subprocess
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WORK = ROOT/"build/perf-goal/stdio-link"
CC = os.getenv("CLANG", "clang")


def build():
    runtime = (ROOT/"rt/fastrt.c").read_text()
    direct = runtime.replace("!s->restore_position(s)", "!rewind_input(s)")
    assert direct != runtime
    ir = WORK/"fib.ll"
    subprocess.run([ROOT/"bin/fhs", "-S", "-O2", ROOT/"bench/fasths/fib.hs", "-o", ir],
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
    results = {}
    objects = []
    for mode, source in (("direct", direct), ("scoped", runtime)):
        exe = WORK/mode
        path = exe.with_suffix(".c")
        path.write_text(source)
        subprocess.run([CC, "-Wno-override-module", "-ffunction-sections", "-fdata-sections", "-O2",
                        "-fno-stack-protector", "-fno-builtin", "-Wl,--gc-sections", "-I", ROOT/"rt",
                        ir, path, "-o", exe], check=True)
        imports = subprocess.check_output(["nm", "-D", "--undefined-only", exe], text=True)
        seek = bool(re.search(r"\blseek(64)?(@|\s)", imports))
        if seek != (mode == "direct"):
            raise ValueError(imports)
        symbols = subprocess.check_output(["nm", "-S", exe], text=True)
        fn = re.search(r"^([a-f0-9]+) ([a-f0-9]+) t (\w+_Fib_fib)$", symbols, flags=re.M)
        addr, size, name = fn.groups()
        listing = subprocess.check_output(["objdump", "--disassemble="+name, exe], text=True)
        objects.append(re.findall(r"^\s*[a-f0-9]+:\s*((?:[0-9a-f]{2} )+)", listing, flags=re.M))
        sections = subprocess.check_output(["size", "-A", exe], text=True)
        text = int(re.search(r"^\.text\s+(\d+)", sections, flags=re.M).group(1))
        results[mode] = dict(start=addr, size=int(size, 16), text=text, seek=seek, ms=[])
    if not objects[0] or objects[0] != objects[1]:
        raise ValueError("different fib instructions")
    return results


def main():
    WORK.mkdir(parents=True, exist_ok=True)
    results = build()
    rng = random.Random(419)
    for i in range(22):
        order = list(results)
        rng.shuffle(order)
        for mode in order:
            start = time.perf_counter_ns()
            out = subprocess.check_output([WORK/mode], input=b"38\n", timeout=10)
            ms = (time.perf_counter_ns()-start)/1e6
            if int(out) != 39088169:
                raise ValueError(out)
            if i:
                results[mode]["ms"].append(ms)
    for mode, value in results.items():
        print(mode, value["start"], value["size"], value["text"], statistics.median(value["ms"]))
    (WORK/"samples.json").write_text(json.dumps(results, indent=2)+"\n")


if __name__ == "__main__":
    main()
