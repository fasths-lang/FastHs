"""Compile the public example and inspect its real SVG output without a GUI."""
import os
from pathlib import Path
import re
import subprocess
import tempfile
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]


def main():
    with tempfile.TemporaryDirectory() as folder:
        tmp = Path(folder)
        exe = tmp / ("example.exe" if os.name == "nt" else "example")
        subprocess.run([ROOT/"bin/fhs", "-O2", "--recursion-limit=2048",
                        ROOT/"examples/numeric/Statistics.hs", "-o", exe],
                       check=True, cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
        subprocess.run([exe], check=True, cwd=tmp, timeout=30)
        for stem, layers in [("histogram", 3), ("ecdf", 2), ("qq", 2), ("fit", 2), ("boxplot", 2)]:
            doc = ET.parse(tmp/(stem+".svg")).getroot()
            assert doc.tag == "{http://www.w3.org/2000/svg}svg"
            assert doc.get("viewBox") == "0 0 840 480"
            assert len(doc.findall(".//{*}title")) == 1+layers
            for node in doc.iter():
                assert node.tag.split("}")[-1] in {"svg", "title", "text", "g", "path", "circle", "rect"}
                assert not any("NaN" in a or "Infinity" in a for a in node.attrib.values())
            paths = [p.get("d") for p in doc.findall(".//{*}path") if p.get("fill") == "none"]
            if stem == "histogram":
                assert doc.find("{*}title").text == "Normal sample & density estimates"
                bars = doc.findall(".//{*}rect")[1:]
                assert len(bars) == 24 and all(int(b.get("width")) > 0 for b in bars)
                assert len(paths) == 2 and all(p.count("L") == 160 for p in paths)
            elif stem == "ecdf":
                assert len(paths) == 2 and paths[0].count("H") == 256
                heights = list(map(int, re.findall("V([0-9]+)", paths[0])))
                assert heights == sorted(heights, reverse=True)
            elif stem == "boxplot":
                assert len(doc.findall(".//{*}rect")) == 3
            else:
                assert len(doc.findall(".//{*}circle")) == 258 and len(paths) == 1
            print(stem, "SVG OK")


if __name__ == "__main__":
    main()
