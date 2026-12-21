"""One portable review page. No remote dependencies, uploaded source or code evaluation."""
import json
from pathlib import Path


def render(graph, approved, project):
    base = Path(__file__).resolve().parent
    template = (base / "review.html").read_text(encoding="utf-8")
    script = (base / "review.js").read_text(encoding="utf-8")
    locations = [n.get("location") for n in graph["nodes"]+graph["edges"]+graph["functions"]]
    locations.extend(f.get("definition") for f in graph["functions"])
    snippets = {}
    sources = {s.path: s.text.splitlines() for s in project.cache.values()}
    sources[project.entry.path] = project.entry.text.splitlines()
    for loc in locations:
        if not loc:
            continue
        name, line = loc["file"], loc["line"]
        lines = sources.get((project.base / name).resolve(), [])
        if name not in snippets:
            snippets[name] = {}
        if 1 <= line <= len(lines):
            snippets[name][line] = lines[line-1][:400]
    payload = json.dumps(dict(graph=graph, approved=approved, snippets=snippets),
                         ensure_ascii=True, separators=(",", ":")).replace("<", "\\u003c")
    return template.replace("/*__CODE__*/", script).replace("/*__DATA__*/", payload)
