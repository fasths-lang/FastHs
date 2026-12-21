"""Rebuild the offline demo and acceptance records using the local compiler."""
import json
import os
from pathlib import Path
import subprocess
import zipfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
FHS = ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs")
OUT = ROOT / "build" / "spec-design"


def run(*args):
    subprocess.run([FHS, "design", *args], cwd=HERE, check=True,
                   env=dict(os.environ, FASTHS_DIR=str(ROOT)))


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    run("graph", "Render.fhi", "--entry=toneMap", "--html", OUT/"Interface.html",
        "--out", OUT/"Render.json")
    run("test", "Main.hs", "--target=Delivery.final", "--cases=pixels.json", "-o", OUT/"pixels.json")
    run("graph", "Delivery.hs", "--entry=final", "--ready", "--plan=plan.json",
        "--evidence", OUT/"pixels.json", "--out", OUT/"delivery.json", "--html", OUT/"Delivery.html")
    run("task", OUT/"delivery.json", "Render.denoise", "-o", OUT/"denoise.task.json")
    run("rewire", "Delivery.hs", "--entry=final", "--to=Delivery.final/return#1",
        "--from=Delivery.final/let:raw", "--out", OUT/"patch.json", "--html", OUT/"Compare.html")
    run("prove", "Exposure.hs", "--target=Exposure.doubleSample", "--contract=double.json",
        "-o", OUT/"double.json")
    run("graph", "Exposure.hs", "--entry=doubleSample", "--ready", "--evidence", OUT/"double.json",
        "--out", OUT/"exposure.json", "--html", OUT/"Exposure.html")
    def read(name):
        return json.loads((OUT/name).read_text(encoding="utf-8"))
    if (len(read("delivery.json")["edges"]) != 7 or read("delivery.json")["outstanding"] or
            len(read("patch.json")["review"]["changes"]) != 1 or read("double.json")["status"] != "proven"):
        raise RuntimeError("Unexpected review output")
    archive = OUT/"FastHs-Design-review.zip"
    with zipfile.ZipFile(archive, "w", zipfile.ZIP_DEFLATED) as bundle:
        for name in ("Interface.html", "Delivery.html", "Compare.html", "Exposure.html",
                     "denoise.task.json", "patch.json", "pixels.json", "double.json"):
            bundle.write(OUT/name, name)
    print(archive)


if __name__ == "__main__":
    main()
