#!/usr/bin/env python3
"""Build Linux FastHs and Rust controls and check the evidence for each FastHs ELF."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import time


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fasths", type=Path, help="FastHs tree after make")
    parser.add_argument("out", type=Path, help="New Linux staging directory")
    parser.add_argument("--rebuilds", type=int, choices=range(0, 21), default=0)
    options = parser.parse_args()
    base, out = options.fasths.resolve(), options.out.resolve()
    here = Path(__file__).resolve().parent
    out.mkdir()
    os.chdir(out)
    env = dict(os.environ, FASTHS_DIR=str(base), PYTHONPATH=str(base/"build/verify-python"),
               LC_ALL="C")
    hard = resource.getrlimit(resource.RLIMIT_STACK)[1]
    resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
    compiler = base/"bin/fhs"
    builds = {"compiler": sha256(compiler), "compiler_ir": sha256(base/"bin/fhs.ll"),
              "outputs": {}, "timings_ns": {},
              "clang": subprocess.check_output(["clang", "--version"], text=True).splitlines()[0],
              "rustc": subprocess.check_output(["rustc", "+1.100.1", "-V"], text=True).strip()}

    def timed(key, command, count=1):
        times = builds["timings_ns"][key] = []
        for _ in range(count):
            start = time.perf_counter_ns()
            p = subprocess.run(command, env=env, check=True, stdout=subprocess.PIPE)
            times.append(time.perf_counter_ns()-start)
        print(key, times, flush=True)
        return p.stdout

    for name, source, opt, machine in [
        ("fhs", "Kernels.hs", "-O2", "x86-64-v3"),
        ("variants", "Variants.hs", "-O2", "x86-64-v3"),
        ("fzlib", "Zlib.hs", "-O2", "x86-64-v3"),
        ("fzlib1", "Zlib.hs", "-O1", "x86-64-v3"),
    ]:
        shutil.copyfile(here/source, source)
        data = timed(name, [compiler, opt, "-march="+machine, "--recursion-limit=4096",
                            "--json", source, "-o", name], 1+options.rebuilds if name == "fhs" else 1)
        report = json.loads(data)
        if report["status"] != "proven" or report["binary_sha256"] != sha256(Path(name)):
            raise RuntimeError("Unexpected FastHs evidence for "+source)
        Path(name+".json").write_bytes(data)
        builds["outputs"][name] = {k: report[k] for k in (
            "source_sha256", "binary_sha256", "status", "scope", "excluded", "contracts")}
        builds["outputs"][name]["flags"] = [opt, "-march="+machine, "--recursion-limit=4096"]

    shutil.copyfile(here/"src/main.rs", "main.rs")
    for name in ["rust", "rust-release"]:
        args = ["rustc", "+1.100.1", "--edition=2024", "-C", "target-cpu=x86-64-v3",
                "-C", "opt-level=3", "-C", "panic=abort"]
        if name == "rust":
            args += ["-C", "overflow-checks=yes"]
        timed(name, args+["main.rs", "-o", name], 1+options.rebuilds)
        builds["outputs"][name] = {"source_sha256": sha256(Path("main.rs")),
                                   "binary_sha256": sha256(Path(name)), "flags": args[2:]}
    Path("local-build.json").write_text(json.dumps(builds, indent=2)+"\n")


if __name__ == "__main__":
    main()
