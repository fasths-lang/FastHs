"""Extract value dependencies from the renamed, checked FastHs source tree."""
from .frontend import digest, require

SCHEMA = "fasths.design/1"


def snapshot(project, entry=None, implementations=False):
    rows = project.inspect()
    root = project.entry.name
    if implementations:
        actual = project.inspect(implement=True)
        for name, (mod, fns, _, _) in rows.items():
            if mod["interface"]:
                impl, defs, _, _ = actual[name]
                for n, fn in fns.items():
                    fn.update(state=defs[n]["state"], definition=defs[n]["definition"])
                mod.update(implementation=impl["path"], implementation_sha256=impl["sha256"])
    modules = [mod for mod, _, _, _ in rows.values()]
    functions = {n: f for _, fns, _, _ in rows.values() for n, f in fns.items()}
    bodies = {n: b for _, _, bs, _ in rows.values() for n, b in bs.items()}
    # Evidence for a function depends on its complete module closure, including
    # private helpers and actual files behind a sealed interface.
    for name, (mod, _, _, _) in rows.items():
        seen, pending = set(), [name]
        while pending:
            dep = pending.pop()
            if dep in seen:
                continue
            seen.add(dep)
            if dep in rows:
                pending.extend(rows[dep][0]["imports"])
            if implementations and dep in actual:
                pending.extend(actual[dep][0]["imports"])
        material = [project.compiler_hash]
        for dep in sorted(seen):
            if dep in rows:
                material.append(rows[dep][0]["sha256"])
            if implementations and dep in actual and (dep not in rows or rows[dep][0]["interface"]):
                material.append(actual[dep][0]["sha256"])
        mod["revision"] = digest("".join(material).encode())
    if entry:
        entry = entry if "." in entry else root + "." + entry
        require(entry in functions, f"unknown entry {entry}")
    elif root + ".main" in functions:
        entry = root + ".main"
    elif len(rows[root][0]["exports"]) == 1:
        candidate = rows[root][0]["exports"][0]
        if candidate in bodies:
            entry = candidate
    graph = dict(schema=SCHEMA, module=root, entry=entry, checked=True,
                 modules=sorted(modules, key=lambda m: m["name"]),
                 functions=[functions[n] for n in sorted(functions)],
                 nodes=[], edges=[], unknown=[], outstanding=[], missing=sorted(
                     n for n, f in functions.items() if f["state"] == "missing"))
    if entry and entry in bodies:
        Flow(graph, functions).build(bodies[entry])
    return graph


class Flow:
    """Only resolve values within the selected composition, never inline callees."""

    def __init__(self, graph, functions):
        self.graph = graph
        self.entry = graph["entry"]
        self.functions = functions
        self.fn = functions[self.entry]
        self.file = self.fn["definition"]["file"]
        self.nodes = {}
        self.edges = []
        self.issues = []

    def location(self, expr):
        return dict(file=self.file, line=expr[1], column=expr[2])

    def node(self, path, kind, label, result, location, **meta):
        ident = self.entry + "/" + path
        require(ident not in self.nodes, f"ambiguous binding {ident}")
        self.nodes[ident] = dict(id=ident, kind=kind, label=label, output=result,
                                 location=location, **meta)
        return ident

    def unknown(self, path, reason, where, ty):
        ident = self.node(path, "unknown", reason, ty, where)
        self.issues.append(dict(node=ident, reason=reason, location=where))
        return ident

    def connect(self, src, dst, index, expected, loc):
        self.edges.append(dict(source=src, target=dst, port=index, type=expected, location=loc))

    def build(self, equations):
        where = self.fn["definition"]
        ty = self.fn["output"]
        params, body = equations[0]
        env = {}
        if len(equations) != 1 or None in params:
            output = self.unknown("return", "multiple equations or patterns", where, ty)
        elif len(params) != len(self.fn["inputs"]):
            output = self.unknown("return", "partial application", where, ty)
        else:
            for index, (name, arg) in enumerate(zip(params, self.fn["inputs"]), 1):
                ident = self.node(f"input:{index}", "input", name, arg, where, position=index)
                env[name] = lambda n=ident: n
            output = self.walk(body, "return", env, ty)
        result = self.node("result", "result", "result", ty, where)
        self.connect(output, result, 1, ty, self.location(body))
        self.graph.update(nodes=[self.nodes[k] for k in sorted(self.nodes)],
                          edges=sorted(self.edges, key=lambda x: (x["target"], x["port"])),
                          unknown=sorted(self.issues, key=lambda x: x["node"]))

    def bindings(self, expr, path, outer, ty):
        if None in expr[3]:
            return self.unknown(path, "unsupported let binding", self.location(expr), ty)
        env, resolved, active = outer.copy(), {}, set()
        scope = "" if path == "return" else path + "/"
        def resolve(binding):
            _, _, _, name, value = binding
            if name in active:
                return self.unknown(scope+"cycle:"+name, "recursive let", self.location(value), "?")
            if name not in resolved:
                active.add(name)
                resolved[name] = self.walk(value, scope+"let:"+name, env, None, name)
                active.remove(name)
            return resolved[name]
        for binding in expr[3]:
            env[binding[3]] = lambda b=binding: resolve(b)
        for binding in expr[3]:
            resolve(binding)
        return self.walk(expr[4], scope+"body" if scope else "return", env, ty)

    def walk(self, expr, path, env, ty, label=None):
        kind, value = expr[0], expr[3]
        loc = self.location(expr)
        if kind == "let":
            return self.bindings(expr, path, env, ty)
        if kind == "var" and value in env:
            return env[value]()
        if kind == "literal":
            return self.node(path, "literal", label or value, ty or value, loc,
                             literal=value, value=expr[4])
        if kind == "constructor":
            return self.node(path, "constructor", label or value, ty or "?", loc, function=value)
        if kind == "unknown":
            return self.unknown(path, value, loc, ty)
        callee, args = (expr[3], expr[4]) if kind == "call" else (expr, [])
        if callee[0] != "var" or callee[3] in env:
            return self.unknown(path, "dynamic function", loc, ty)
        ident = callee[3]
        fn = self.functions.get(ident)
        if not fn or ident == self.entry or not fn["simple"] or len(fn["inputs"]) != len(args):
            reason = ("external" if not fn else "recursive" if ident == self.entry else
                      "higher-order or polymorphic" if not fn["simple"] else "partial application")
            return self.unknown(path, reason+" "+ident, self.location(callee), ty)
        node = self.node(path, "call", label or ident.split(".")[-1], fn["output"],
                         self.location(callee), function=ident, inputs=fn["inputs"])
        for i, (arg, expected) in enumerate(zip(args, fn["inputs"]), 1):
            src = self.walk(arg, f"{path}/arg:{i}", env, expected)
            self.connect(src, node, i, expected, self.location(arg))
        return node


def candidates(graph, ident, port):
    """Suggestions only, scoped to one module to respect import lists."""
    fns = {f["id"]: f for f in graph["functions"]}
    require(ident in fns and 1 <= port <= len(fns[ident]["inputs"]), "unknown input port")
    fn = fns[ident]
    ty = fn["inputs"][port-1]
    return [k for k, x in fns.items() if x["module"] == fn["module"] and k != ident and
            fn["simple"] and x["simple"] and x["output"] == ty]
