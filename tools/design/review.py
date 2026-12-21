"""Structural review of a selected entry. Never update a baseline implicitly."""
from .frontend import require
from .graph import SCHEMA


def index(items, key):
    result = {x[key]: x for x in items}
    require(len(result) == len(items), f"duplicate {key} in graph")
    return result


def validate(g):
    require(isinstance(g, dict) and g.get("schema") == SCHEMA and g.get("checked") is True,
            "expected checked fasths.design/1 graph")
    mods = index(g["modules"], "name")
    fns = index(g["functions"], "id")
    nodes = index(g["nodes"], "id")
    require(g["module"] in mods and (g["entry"] is None or g["entry"] in fns),
            "invalid graph scope")
    for name, fn in fns.items():
        require(fn["module"] in mods and (name in mods[fn["module"]]["exports"]) == fn["public"],
                f"inconsistent function visibility for {name}")
    ports = set()
    for e in g["edges"]:
        key = e["target"], e["port"]
        require(e["source"] in nodes and e["target"] in nodes and key not in ports,
                "dangling or duplicate edge")
        ports.add(key)
    needed = set()
    for n, x in nodes.items():
        if x["kind"] == "call":
            fn = fns[x["function"]]
            require(x["inputs"] == fn["inputs"], f"inconsistent input type for {n}")
            needed.update((n, i+1) for i in range(len(x["inputs"])))
        elif x["kind"] == "result":
            needed.add((n, 1))
    require(ports == needed, "incomplete input wiring")
    require({u["node"] for u in g["unknown"]} == {n for n in nodes if nodes[n]["kind"] == "unknown"},
            "inconsistent unknown sources")
    require(set(g["missing"]) == {k for k, f in fns.items() if f["state"] == "missing"},
            "inconsistent implementation status")
    return g


def facts(g):
    public = {}
    for mod in g["modules"]:
        public["module "+mod["name"]] = [mod[x] for x in ("types", "constructors", "exports")]
    used = {x.get("function") for x in g["nodes"]} | {g["entry"]}
    for f in g["functions"]:
        if f["public"] or f["id"] in used:
            public["signature "+f["id"]] = [f["type"], f["signature"]]
            public["effects "+f["id"]] = f["effects"]
    for n in g["nodes"]:
        public["node "+n["id"]] = [n["kind"], n.get("function"), n.get("value"), n["output"]]
    for e in g["edges"]:
        public[f"input {e['target']}#{e['port']}"] = e["source"]
    return public


def diff(before, after):
    a, b = facts(validate(before)), facts(validate(after))
    require((before["module"], before["entry"]) == (after["module"], after["entry"]),
            "compare the same module and entry")
    changes = [{"item": key, "before": a.get(key), "after": b.get(key)}
               for key in sorted(a.keys() | b.keys()) if a.get(key) != b.get(key)]
    for c in changes:
        if c["item"].startswith("effects "):
            old, new = set(c["before"] or []), set(c["after"] or [])
            c["added"] = sorted(new-old)
            c["removed"] = sorted(old-new)
    lost = sorted(set(after["missing"]) - set(before["missing"]))
    unknown = after["unknown"]
    return dict(entry=after["entry"], changes=changes, unknown=unknown, lost=lost,
                reviewRequired=bool(changes or unknown or lost))


def task(graph, function):
    fns = index(validate(graph)["functions"], "id")
    require(function in fns, f"unknown task {function}")
    f = fns[function]
    nodes = index(graph["nodes"], "id")
    calls = []
    for key, node in nodes.items():
        if node.get("function") != function:
            continue
        incoming = [dict(port=e["port"], type=e["type"], source=e["source"])
                    for e in graph["edges"] if e["target"] == key]
        outgoing = [dict(port=e["port"], target=e["target"]) for e in graph["edges"]
                    if e["source"] == key]
        calls.append(dict(id=key, location=node["location"], inputs=incoming, consumers=outgoing))
    module = index(graph["modules"], "name")[f["module"]]
    return dict(function=function, signature=f["signature"], effectBudget=f["effects"],
                owner=f.get("owner"), state=f["state"], revision=module["revision"],
                implementation=module.get("implementation", module["path"].removesuffix(".fhi")+".hs"
                                          if module["interface"] else module["path"]),
                calls=calls, acceptance=f.get("acceptance", []), evidence=f.get("evidence", []),
                scope="Implement this definition. Propose changes to the interface or protected wiring separately.")
