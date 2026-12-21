"""Build the offline WebGL studio. Only clang and wasm-ld are needed."""
import argparse
import base64
import os
import shutil
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
APP = ROOT / "examples/studio3d"


def compile_wasm(dest):
    dest.parent.mkdir(parents=True, exist_ok=True)
    linker = os.environ.get("WASM_LD") or shutil.which("wasm-ld")
    flags = ["--target=wasm32", "-nostdlib", "-fno-builtin", "-ffp-contract=off", "-O3",
             "-Wl,--no-entry", "-Wl,--export=__heap_base", "-Wl,--export-memory"]
    if linker:
        # Keep the wasm-ld symlink name so LLD selects the WebAssembly driver.
        flags.append("-fuse-ld="+str(Path(linker).absolute()))
    flags.extend("-Wl,--export=hs3_"+name for name in
                 ("init", "put", "size", "read", "step", "candidates", "impulse", "contact",
                  "joint", "clear_joints", "ccd", "impacts", "skin", "soft", "subdiv", "proxy", "ik", "couple",
                  "surface", "mesh_step", "trace", "graph", "prepare", "filter", "tone"))
    subprocess.run([os.environ.get("CLANG", "clang"), *flags, ROOT/"native/rigid.c", ROOT/"native/deform.c",
                    ROOT/"native/pathtrace.c", "-o", dest],
                   check=True)


def build(dest):
    wasm = dest.with_suffix(".wasm")
    compile_wasm(wasm)
    template = (APP/"index.html").read_text(encoding="utf-8")
    for token, name in (("STYLE", "studio.css"), ("RENDERER", "renderer.js"),
                        ("WORLD", "physics.js"), ("MESH", "mesh.js"), ("MODELING", "modeling.js"),
                        ("MOTION", "motion.js"), ("TOPOLOGY", "topology.js"),
                        ("ATELIER", "atelier.js"), ("UV", "uv.js"),
                        ("COMPUTE", "compute.js"), ("WGSL", "trace.wgsl"),
                        ("MATERIAL", "material.js"), ("TRACER", "tracer.js"), ("EDITOR", "editor.js")):
        assert "{{"+token+"}}" in template
        template = template.replace("{{"+token+"}}", (APP/name).read_text(encoding="utf-8"))
    template = template.replace("{{WASM}}", base64.b64encode(wasm.read_bytes()).decode("ascii"))
    dest.write_text(template, encoding="utf-8")
    print(dest, dest.stat().st_size, "bytes")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=ROOT/"build/studio3d/FastHs-Studio.html")
    build(parser.parse_args().out)
