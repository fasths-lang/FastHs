"""Opt-in AD for a deliberately small source language using FastHs's typed First dump."""
from pathlib import Path
import re
import tempfile

from graph import Program, MAX_NODES, MAX_ARITY, require
from emit import compiler

NAME = r"[a-z][A-Za-z0-9]*"
SIGNATURE = re.compile(rf"({NAME})\s*::\s*(Double(?:\s*->\s*Double)+)")
EQUATION = re.compile(rf"({NAME})\s+({NAME}(?:\s+{NAME})*)\s*=\s*(.+)")
TOKEN = re.compile(r"prim\[fast\.f64\.[A-Za-z]+\]|[A-Za-z_]\w*|-?[0-9]+|[:=(),]")
HEADER = re.compile(r"^fun (fh\d+_\w+)\((.*?)\) -> f64 =\n", re.M)
MAX_FUNCTIONS = 32
MAX_CALLS = 256


def prepare(text, name, filename):
    """Reject unsupported source even when specialization would drop it as dead."""
    errors = ("foreign", "import", "IO", "Effect", "case", "of", "if", "then", "else",
              "where", "do", "unsafe", "primitive", "newRef", "readRef", "writeRef")
    locations, types, bodies = {}, {}, {}
    module = None
    require(len(text) <= 16384, f"{filename}:1:1: source size limit exceeded")
    for number, raw in enumerate(text.split("\n"), 1):
        require(raw.isascii() and all(ch == "\t" or ch.isprintable() for ch in raw),
                f"{filename}:{number}:1: unsupported source character")
        line = raw.split("--", 1)[0].strip()
        if not line:
            continue
        here = f"{filename}:{number}:1: "
        if module is None:
            match = re.fullmatch(r"module ([A-Z][A-Za-z0-9]*) where", line)
            require(match and match[1] != "FastPrelude", here + "expected ordinary module header")
            module = match[1]
            continue
        for word in errors:
            require(not re.search(r"\b" + word + r"\b", line),
                    here + f"unsupported source construct {word}")
        match = SIGNATURE.fullmatch(line)
        if match:
            function, ty = match.groups()
            require(function not in types and function != "main", here + "duplicate or reserved name")
            require(ty.count("->") <= MAX_ARITY, here + "arity limit exceeded")
            types[function] = ty
            continue
        match = EQUATION.fullmatch(line)
        require(match, here + "expected a single equation with an explicit Double signature")
        function, arguments, rhs = match.groups()
        require(function in types and function not in bodies, here + "missing type or duplicate equation")
        require(len(arguments.split()) == types[function].count("->"), here + "arity mismatch")
        require(re.fullmatch(r"[a-zA-Z0-9.+*()=\s-]+", rhs), here + "unsupported primitive or branch")
        require(not re.search(r"\.\.|==|=>|<=|>=|<-", rhs), here + "unsupported operator")
        require(len(rhs) <= 1024, here + "expression limit exceeded")
        locations[function] = here
        bodies[function] = (arguments.split(), rhs)
    require(name in bodies and types.keys() == bodies.keys(), f"{filename}:1:1: missing definition")
    require(len(bodies) <= MAX_FUNCTIONS, f"{filename}:1:1: helper count limit exceeded")
    edges = {}
    for f, (args, rhs) in bodies.items():
        # Every helper is first order. No redefinition of operators or shadowing of functions.
        variables = args + re.findall(rf"\blet\s+({NAME})\s*=", rhs)
        require(len(set(variables)) == len(variables) and not set(variables) & bodies.keys(),
                locations[f] + "shadowing is unsupported")
        uses = set(re.findall(r"\b[A-Za-z][A-Za-z0-9]*\b", rhs))
        free = uses - set(variables) - {"let", "in"}
        require(free <= bodies.keys(), locations[f] + "unsupported helper or unbound name")
        edges[f] = free
    seen = set()

    def visit(f, active):
        require(f not in active, locations[f] + "recursive helper is unsupported")
        if f not in seen:
            for callee in sorted(edges[f]):
                visit(callee, active | {f})
            seen.add(f)

    for f in bodies:
        visit(f, set())
    # All functions remain reachable for the type and effect checks, including unused helpers.
    exports = [f'foreign export ccall "ad_probe_{i}" {f} :: {ty}' for i, (f, ty) in enumerate(types.items())]
    harness = text + "\n" + "\n".join(exports) + "\nmain :: Effect [] ()\nmain = return ()\n"
    return harness, module, locations, types[name].count("->")


class Specialized:
    """Decode only the reviewed typed f64 fragment before any MIR simplification."""

    def __init__(self, dump, module, locations, program):
        self.program = program
        self.calls = 0
        self.functions = {}
        self.entries = {}
        for header in HEADER.finditer(dump):
            generated, parameters = header.groups()
            match = re.fullmatch(rf"fh\d+_{module}_({NAME})", generated)
            if not match or match[1] not in locations:
                continue
            here = locations[match[1]]
            args = parameters.split(", ")
            require(all(re.fullmatch(r"arg_\d+:f64", arg) for arg in args), here + "unsupported parameter")
            body = dump[header.end():].split("\n\n", 1)[0]
            tokens = TOKEN.findall(body)
            require("".join(tokens) == "".join(body.split()), here + "unsupported typed expression")
            require(match[1] not in self.entries, here + "ambiguous specialization")
            self.functions[generated] = ([x.split(":")[0] for x in args], tokens, here)
            self.entries[match[1]] = generated
        for f in locations:
            require(f in self.entries, locations[f] + "missing scalar specialization")

    def call(self, function, values):
        parameters, tokens, here = self.functions[function]
        self.calls += 1
        require(self.calls <= MAX_CALLS, here + "helper expansion limit exceeded")
        require(len(values) == len(parameters), here + "helper arity mismatch")
        bindings = dict(zip(parameters, values))
        position = 0

        def take(expected=None):
            nonlocal position
            require(position < len(tokens), here + "incomplete typed expression")
            token = tokens[position]
            require(expected is None or token == expected, here + f"expected {expected}, got {token}")
            position += 1
            return token

        def expr():
            token = take()
            if token == "let":
                variable = take()
                take(":")
                take("f64")
                take("=")
                require(variable not in bindings, here + "unexpected binding reuse")
                bindings[variable] = expr()
                take("in")
                return expr()
            if token in bindings:
                return bindings[token]
            if token == "f64":
                take("bits")
                take("(")
                value = int(take())
                take(")")
                require(-(1 << 63) <= value < (1 << 64), here + "invalid literal")
                return self.program.emit("literal", payload=(value + 2**63) % 2**64 - 2**63)
            primitive = re.fullmatch(r"prim\[fast\.f64\.(add|sub|mul|neg)\]", token)
            require(primitive or token in self.functions, here + "unsupported typed call " + token)
            take("(")
            args = [expr()]
            while position < len(tokens) and tokens[position] == ",":
                take(",")
                args.append(expr())
            take(")")
            if primitive:
                require(len(args) == (1 if primitive[1] == "neg" else 2), here + "bad primitive arity")
                return self.program.emit(primitive[1], *args)
            return self.call(token, args)

        result = expr()
        require(position == len(tokens), here + "unsupported trailing typed operations")
        return result


def differentiate(path, name, mode="grad", limit=MAX_NODES):
    text = path.read_text()
    harness, module, locations, arity = prepare(text, name, path)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp) / f"{module}.hs"
        src.write_text(harness)
        result = compiler("-S", "-O0", "--dump-first", src, "-o", Path(tmp) / "probe.ll", cwd=tmp)
        require(result.returncode == 0, result.stderr.replace(str(src), str(path)))
    try:
        program = Program(limit)
        specialized = Specialized(result.stdout, module, locations, program)
        loss = specialized.call(specialized.entries[name], [program.input() for _ in range(arity)])
        require(mode in ("grad", "jvp"), "unknown derivative mode")
        (program.gradient if mode == "grad" else program.jvp)(loss)
        return program
    except (ValueError, RecursionError) as exc:
        raise ValueError(locations[name] + str(exc)) from exc
