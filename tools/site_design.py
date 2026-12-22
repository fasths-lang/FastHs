"""Prepare the compiler's one-edge review for the public website."""
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[1]


def render(page):
    data = json.loads(re.search(r'id="design">(.*?)</script>', page)[1])
    graph, before = data["graph"], data["approved"]
    if not all(g["entry"] == "Delivery.final" and g["checked"] and
               len(g["edges"]) == 7 for g in (graph, before)):
        raise ValueError("Expected the checked Delivery.final review")
    if graph["review"]["changes"] != [dict(item="input Delivery.final/return#1",
                                            before="Delivery.final/let:clean",
                                            after="Delivery.final/let:raw")]:
        raise ValueError("Expected a single denoising bypass")
    # The portable review contains excerpts. Publish only the two demo files.
    if set(data["snippets"]) != {"Delivery.hs", "Render.fhi"}:
        raise ValueError("Unexpected source files")
    if re.search(r"/(?:home|Users|mnt|tmp)/|\b[a-zA-Z]:[\\/]", page):
        raise ValueError("Check the review for local paths")
    page = page.replace("<title>FastHs · Design</title>", "<title>Review a changed input · FastHs</title>")
    page = page.replace('<div class="brand">', '<a class="brand" href="index.html#features">', 1)
    page = page.replace('FastHs<span>DESIGN</span></div>', 'FastHs<span>DESIGN</span></a>', 1)
    return page.replace(".brand{font-size:", ".brand{color:inherit;text-decoration:none;font-size:", 1)


if __name__ == "__main__":
    source = ROOT / "build/spec-design/Compare.html"
    (ROOT / "site/design.html").write_bytes(render(source.read_text(encoding="utf-8")).encode())
