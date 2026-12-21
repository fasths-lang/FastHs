#!/usr/bin/env python3
"""Reproduce the proved Rattle builds at 3237c1496, without a Bazel download."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import time

SHA256 = "f33002fbf311d44a0c1d4df229dbcbed5bdb06e401a992fb12f615fdc35747e0"
# The dependency graph is pinned to the selected upstream BUILD.bazel files.
STD = {
    "core": "", "os": "core", "access": "core os", "heap": "core access os",
    "global": "core", "alloc": "core global", "std": "core access alloc global heap os",
}
ZLIB = {
    "cli": "core std", "format": "core std", "lemmas": "core format std",
    "bytes": "core format lemmas std", "common": "core bytes format lemmas std",
    "blocks": "core bytes common format lemmas std",
    "deflate": "core blocks bytes common lemmas std",
    "inflate": "core bytes common format lemmas std",
    "codec": "core common deflate inflate std", "checksum": "core format lemmas std",
    "zip": "core codec bytes common format lemmas std checksum",
    "compress": "core cli format zip std", "decompress": "core cli format lemmas zip std",
}
CRATES = {**STD, "kernels": "core std", **ZLIB}
PROGRAMS = ("kernels", "compress", "decompress")


def flags(option, values):
    return [item for value in values for item in (option, value)]


def dependencies(crate):
    needed = set()
    for name in CRATES[crate].split():
        needed.add(name)
        needed.update(dependencies(name))
    return [name for name in CRATES if name in needed]


def crate_path(name):
    if name in STD:
        return "library/"+name
    if name == "checksum":
        return "third_party/adler2/checksum"
    return "examples/zlib/" + ("variants/faster" if name == "codec" else name)


def logic_files(base, out):
    # Use upstream's own model.lock checks and library hash algorithm.
    subprocess.run(["bash", "-ec", 'source bootstrap/steps.sh; write_call_table "$1/src"',
                    "bash", str(out/"call-table")], cwd=base, check=True)
    build = (base/"bazel/BUILD.bazel").read_text()
    paths = {"antt:std": "antt/lib", "antt:native": "antt/lib/native",
             "antt:reals": "antt/lib/reals", "antt:text": "antt/lib/native-text"}
    args, hashes = [], ""
    for label, name in re.findall(r'"//(antt:[^"]+|logic/[^"]+)": "([^"]+)"', build):
        path = paths.get(label, label.replace("antt:", "antt/port/")) + "/src"
        folder, mounted = base/path, "/rattle/"+path
        if name == "RattleCallTable":
            folder, mounted = out/"call-table/src", "/w/call-table/src"
        files = sorted(p.relative_to(folder).as_posix() for p in folder.rglob("*.antt"))
        if not files:
            raise ValueError(path)
        line = subprocess.check_output(["bash", "bazel/hash_library.sh", name, str(folder),
                                        *files], cwd=base, text=True)
        if name == "RattleLinuxHost":
            (out/"logic.hashes").write_text(hashes)
            yield "logic", list(args)
        hashes += line
        args += ["--logic", name+"="+mounted]
    (out/"linux.hashes").write_text(hashes)
    yield "linux", args


def proof_inputs(folder, path):
    specs, proofs = [], []
    for group in ("specs", "proofs", "lemmas"):
        for f in sorted((folder/group).rglob("*.antt")):
            mod = f.relative_to(folder/group).as_posix()
            arg = mod+"=/rattle/"+path+"/"+group+"/"+mod
            if group == "proofs":
                proofs.append(arg)
                if mod == "Impls.antt" or mod.startswith("Impls/"):
                    specs.append("../proofs/"+arg)
            else:
                specs.append(("Lemmas/" if group == "lemmas" else "")+arg)
    return specs, proofs


def build(options):
    base, out = options.source.resolve()/"rattle", options.out.resolve()
    compiler = options.compiler.resolve()
    if hashlib.sha256(compiler.read_bytes()).hexdigest() != SHA256:
        raise ValueError("Expected the stage-5 compiler for 3237c1496")
    out.mkdir()
    shutil.copyfile(Path(__file__).with_name("src")/"main.rs", out/"main.rs")
    sandbox = ["bwrap", "--die-with-parent", "--unshare-all", "--new-session", "--cap-drop",
               "ALL", "--clearenv", "--setenv", "HOME", "/tmp", "--setenv", "LC_ALL", "C",
               "--tmpfs", "/tmp", "--proc", "/proc", "--dev", "/dev", "--ro-bind", str(base),
               "/rattle", "--ro-bind", str(base.parent/"antt"), "/antt", "--ro-bind",
               str(compiler), "/compiler", "--bind", str(out), "/w", "--chdir", "/w", "/compiler"]
    timings = []
    logic = {}

    def call(step, name, file, params, libraries=()):
        args = [step, "--crate-name", name, "--output", "/w/"+file, "--threads", "12"]
        if libraries:
            args += ["--library-crates", ",".join(libraries)]
        if step in ("contracts", "theorem", "typing", "verdict"):
            args += logic["linux" if step == "verdict" else "logic"]
        start = time.perf_counter_ns()
        subprocess.run(sandbox+args+params, check=True)
        elapsed = time.perf_counter_ns()-start
        print(name, step, round(elapsed/1e9, 3), flush=True)
        timings.append({"crate": name, "step": step, "ns": elapsed})

    for key, inputs in logic_files(base, out):
        params = ["--logic-hashes", "/w/"+key+".hashes"] + inputs
        call("logic", "checked_"+key, key+".checked", params)
        logic[key] = params + ["--checked-logic", "/w/"+key+".checked"]

    for name, dep_string in CRATES.items():
        binary = name in PROGRAMS
        if name == "kernels":
            src, config, specs, proofs = "/w/main.rs", "", [], []
        else:
            path = crate_path(name)
            src = "/rattle/"+path+("/src/main.rt" if binary else "/src/lib.rt")
            config = (base/path/"BUILD.bazel").read_text()
            specs, proofs = proof_inputs(base/path, path)
        direct = dep_string.split()
        below = dependencies(name)
        libs = [n for n in below if n in STD]
        own = [name] if name in STD else []
        interfaces = flags("--interface", ["/w/"+n+".rti" for n in direct])
        interfaces += flags("--codegen-interface", ["/w/"+n+".rtc" for n in direct])
        contracts = flags("--contracts",
                          ["/w/"+n+".contracts" for n in dict.fromkeys(libs+direct)])
        if not binary:
            call("interface", name, name+".rti",
                 interfaces+["--codegen-output", "/w/"+name+".rtc", src], own)
            call("contracts", name, name+".contracts",
                 interfaces+contracts+flags("--antt", specs)+[src], libs+own)
        # Same optional modules as in the upstream standard library. If any
        # omitted definition is actually needed, verdict will fail.
        omitted = re.findall(r'"([a-zA-Z0-9_-]+-unproved)"', config)
        sliced = ["--sliced"] if "sliced = True" in config else []
        params = interfaces+contracts+flags("--unproved-module", omitted)+flags("--antt", proofs)
        params += flags("--spec", specs) if binary else ["--contracts", "/w/"+name+".contracts"]
        for _ in range(options.rebuilds+1 if name == "kernels" else 1):
            call("theorem", name, name+".theorem", params+sliced+[src], own)
            if binary:
                deps = ["/w/"+n+(".theorem" if n in STD else ".typing") for n in below]
                call("verdict", name, name+".proved",
                     ["-O3", "--whole-program"]+deps+["/w/"+name+".theorem"])
            else:
                call("typing", name, name+".typing",
                     flags("--contracts", ["/w/"+n+".contracts" for n in below])
                     + ["/w/"+name+".theorem"] + sliced, own)
    (out/"rattle-build.json").write_text(json.dumps(timings, indent=2)+"\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, help="Root of the official 3237c1496 source tree")
    parser.add_argument("compiler", type=Path, help="Matching static Rattle binary")
    parser.add_argument("out", type=Path, help="New staging directory on Linux")
    parser.add_argument("--rebuilds", type=int, choices=range(0, 21), default=0)
    build(parser.parse_args())
