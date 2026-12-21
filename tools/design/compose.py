"""Turn a transient, typed wiring sketch into an ordinary checked .hs module."""
from pathlib import Path
import re
import tempfile

from .frontend import Project, require
from .graph import snapshot
from .review import index


def local(s):
    require(isinstance(s, str) and re.fullmatch(r"[a-z][a-zA-Z0-9_']*", s), f"invalid variable {s!r}")
    return s


def compose(project, draft):
    module = draft["module"]
    entry = local(draft["entry"])
    api = project.entry.name
    require(project.entry.path.suffix == ".fhi" and draft["interface"] == api, "wrong interface")
    require(draft["version"] == 1 and re.fullmatch(r"[A-Z][A-Za-z0-9_']*", module)
            and module != api, "expected a fresh simple module name")
    graph = snapshot(project)
    functions = index(graph["functions"], "id")
    inputs = [local(n) for n in draft["inputs"]]
    step_names = [local(step["name"]) for step in draft["calls"]]
    names = inputs + step_names + [entry]
    require(step_names and len(set(names)) == len(names), "need at least one step and distinct binding names")
    types = dict.fromkeys(inputs)
    lines = []
    for step, name in zip(draft["calls"], step_names):
        fn = functions.get(step["function"])
        require(fn and fn["module"] == api and fn["public"] and fn["simple"], "unknown interface function")
        args = step["arguments"]
        require(isinstance(args, list) and len(args) == len(fn["inputs"]), f"{name}: wrong arity")
        for arg, ty in zip(args, fn["inputs"]):
            require(local(arg) in types, f"{name}: missing or forward reference {arg}")
            require(types[arg] is None or types[arg] == ty, f"{name}: incompatible input {arg}, need {ty}")
            types[arg] = ty
        types[name] = fn["output"]
        lines.append(name+" = "+" ".join([fn["id"], *args]))
    result = local(draft["result"])
    require(result in step_names and all(types.values()), "select a result and use all inputs")
    signature = " -> ".join([*(types[n] for n in inputs), types[result]])
    body = "\n      ".join(lines)
    code = (f"module {module} ({entry}) where\nimport qualified {api}\n\n"
            f"{entry} :: {signature}\n{' '.join([entry, *inputs])} =\n"
            f"  let {body}\n  in {result}\n")
    # The same loader and compiler must be able to read the emitted source.
    with tempfile.TemporaryDirectory(prefix="fhs-compose-") as tmp:
        path = Path(tmp) / (module + ".hs")
        path.write_bytes(code.encode("utf-8"))
        compiled = snapshot(Project(project.compiler, path, project.dirs), entry)
        require(not compiled["unknown"], "unresolved wiring in generated source")
    return code
