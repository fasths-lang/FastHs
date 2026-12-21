"""Integration tests for FastHs's headless scene API and shared simulation."""
import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
HERE = ROOT/"tests/studio3d"
sys.path[:0] = [str(HERE), str(ROOT/"tools")]

WIN = os.name == "nt"
CLANG = os.environ.get("CLANG", "clang")
FHS = Path(os.environ.get("FHS", ROOT/("bin/fhs.exe" if WIN else "bin/fhs"))).resolve()


def native(tmp, name, exports, reference=False):
    output = tmp/(name+("_reference" if reference else "")+(".dll" if WIN else ".so"))
    flags = ["-Wl,/export:hs3_"+n for n in exports] if WIN else ["-fPIC"]
    if reference:
        flags.append("-DHS3_REFERENCE_CONTACTS")
    subprocess.run([CLANG, "-shared", "-Wall", "-Wextra", "-Werror", "-O3",
                    "-ffp-contract=off", *flags, ROOT/("native/"+name+".c"), "-o", output],
                   cwd=tmp, check=True)
    return output


def run(wasm):
    with tempfile.TemporaryDirectory(prefix="studio3d-") as path:
        tmp = Path(path)
        # Unload both DLLs before the temporary directory is reclaimed on Windows.
        exports = ["size", "init", "put", "read", "step", "candidates", "impulse", "contact",
                   "joint", "clear_joints", "ccd", "impacts", "proxy"]
        rigid = native(tmp, "rigid", exports)
        reference = native(tmp, "rigid", exports, reference=True)
        viewport = native(tmp, "viewport", ["raster"])
        deform = native(tmp, "deform", ["soft", "skin", "subdiv", "ik", "couple", "surface", "mesh_step"])
        subprocess.run([sys.executable, "-B", HERE/"deform.py", deform], check=True)
        tracer = native(tmp, "pathtrace", ["trace", "graph", "prepare", "filter", "frame", "tone"])
        subprocess.run([sys.executable, "-B", HERE/"trace.py", tracer], check=True)
        fixture = tmp/"reference.json"
        subprocess.run([sys.executable, "-B", "-c",
                        "import json,physics,raster,sys,pathlib; "
                        "data=physics.check(sys.argv[1],sys.argv[4]); raster.check(sys.argv[2]); "
                        "pathlib.Path(sys.argv[3]).write_text(json.dumps(data),encoding='ascii')",
                        rigid, viewport, fixture, reference], cwd=HERE, check=True)
        cases = [(HERE/"Rigid.hs", ["rigid"]), (HERE/"Scene.hs", ["viewport"]),
                 (HERE/"Deform.hs", ["deform"]),
                 (HERE/"Trace.hs", ["pathtrace"]),
                 (ROOT/"examples/studio3d/Demo.hs", ["rigid", "viewport"])]
        for src, kernels in cases:
            for opt in ["-O0", "-O2"]:
                exe = tmp/(src.stem+opt+(".exe" if WIN else ""))
                cmd = [FHS, opt, "--json", "--recursion-limit=4096", src,
                       *[ROOT/("native/"+k+".c") for k in kernels], "-o", exe]
                report = json.loads(subprocess.check_output(cmd, cwd=ROOT,
                                    env=dict(os.environ, FASTHS_DIR=str(ROOT))))
                assert report["status"] == "proven" and report["binary_written"]
                output = subprocess.check_output([exe], cwd=tmp)
                if src.stem == "Demo":
                    image = (tmp/"impact.png").read_bytes()
                    assert image[:8] == b"\x89PNG\r\n\x1a\n"
                    assert image[16:24] == b"\x00\x00\x03\xc0\x00\x00\x02\x1c"
                    obj = (tmp/"impact.obj").read_text(encoding="utf-8")
                    assert obj.count("\nf ") == 49*12+48*46
                else:
                    assert output.strip() == b"42"
                print("PASS", src.name, opt)
        if wasm:
            from studio3d import compile_wasm
            compile_wasm(tmp/"rigid.wasm")
            subprocess.run([shutil.which("node") or "node", HERE/"wasm.cjs",
                            tmp/"rigid.wasm", fixture], check=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--wasm", action="store_true", help="also require wasm-ld and Node.js")
    run(parser.parse_args().wasm)
