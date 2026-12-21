"""A one-edge change is accepted for preview only after a fresh compiler pass."""
from dataclasses import replace
from difflib import unified_diff
import re

from .frontend import digest, require, write
from .graph import snapshot
from .review import diff, index


def preview(project, entry, target, port, producer, html=None):
    old = snapshot(project, entry)
    require(not old["unknown"], "cannot rewire incomplete provenance")
    nodes = index(old["nodes"], "id")
    edge = next((e for e in old["edges"] if (e["target"], e["port"]) == (target, port)), None)
    require(edge and nodes[target]["kind"] == "call", "choose an existing call input")
    current = nodes[edge["source"]]
    new = nodes.get(producer)
    require(new and producer != current["id"], "choose a different producer")
    for node in (current, new):
        require(node["kind"] == "input" or "/let:" in node["id"] and node["id"].endswith(":"+node["label"]),
                "source must be a named local binding or an argument")
    require(new["output"] == edge["type"], "incompatible source type")
    site = edge["location"]
    source = project.entry
    require(site["file"] == source.path.name and source.path.suffix == ".hs", "edit the composition module")
    rows = source.text.splitlines(keepends=True)
    i, j = site["line"]-1, site["column"]-1
    match = re.match(r"[a-z_][\w']*", rows[i][j:])
    require(match and match[0] == current["label"], "only direct variable references are editable")
    rows[i] = rows[i][:j] + new["label"] + rows[i][j+len(match[0]):]
    updated = "".join(rows)
    project.entry = replace(source, text=updated, sha=digest(updated.encode("utf-8")))
    try:
        candidate = snapshot(project, entry)
        change = diff(old, candidate)
        require(not candidate["unknown"] and change["changes"] == [
            dict(item=f"input {target}#{port}", before=current["id"], after=producer)],
                "the proposed change affects more than the requested input")
        if html:
            from .viewer import render
            candidate["review"] = change
            write(html, render(candidate, old, project))
    finally:
        project.entry = source
    patch = unified_diff(source.text.splitlines(keepends=True), rows,
                         "a/"+site["file"], "b/"+site["file"])
    return dict(review=change, patch="".join(patch), sourceWritten=False)
