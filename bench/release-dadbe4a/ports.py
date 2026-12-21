"""Complementary paired timings for native OCaml, Zig and reduced C."""
from pathlib import Path
import argparse
import json
import os
import shutil
import subprocess as sp
import tempfile

from measure import ROOT, HERE, SIZES, sources, build, group, fixture, sample, digest


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", type=Path, required=True)
    args = ap.parse_args()
    rows = {}
    with tempfile.TemporaryDirectory(dir=ROOT/"build") as tmp:
        d = Path(tmp)
        for src in ("ports.ml", "ports.zig", "formula.c"):
            shutil.copy(HERE/src, d/src)
        sp.run(["ocamlopt", "ports.ml", "-o", "ocaml"], cwd=d, check=True)
        sp.run(["zig", "build-exe", "ports.zig", "-O", "ReleaseFast", "-target", "x86_64-linux",
                "-mcpu", "baseline", "-femit-bin=zig-bin"], cwd=d, check=True)
        sp.run(["clang", "-O2", "-Wall", "-Werror", "formula.c", "-o", "formula"], cwd=d, check=True)
        os.sched_setaffinity(0, {2})
        for case in ("fib", "loop", "adt", "lists"):
            fd = d/case
            fd.mkdir()
            src = sources(d, case)["FastHs"]
            app, meta = build("FastHs", src, fd, ROOT)
            tools = {"FastHs": [app], "OCaml": [d/"ocaml", case], "Zig": [d/"zig-bin", case]}
            if case != "adt":
                tools["formula"] = [d/"formula", case]
            for n in [0, 1, 7, 11, 17, *SIZES[case]]:
                data, _, want, key = fixture(d, case, n)
                cmds = {tool: (cmd, data) for tool, cmd in tools.items()}
                if n in SIZES[case]:
                    rows[f"{case}-{n}"] = dict(
                        group(cmds, want), input_sha256=key,
                        binaries={t: digest(cmd[0]) for t, cmd in tools.items()})
                else:
                    for cmd in cmds.values():
                        sample(*cmd, want)
    args.out.write_text(json.dumps(rows, indent=2)+"\n")


if __name__ == "__main__":
    main()
