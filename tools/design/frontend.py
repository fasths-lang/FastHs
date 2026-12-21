"""Isolated source snapshots for the FastHs design and implementation views."""
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[2]
MODULE = r"[A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*"


class DesignError(ValueError):
    pass


def require(condition, message):
    if not condition:
        raise DesignError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def load(path):
    def unique(items):
        obj = {}
        for k, v in items:
            require(k not in obj, f"{path}: duplicate field {k}")
            obj[k] = v
        return obj
    return json.loads(Path(path).read_text(encoding="utf-8"), object_pairs_hook=unique)


def write(path, data):
    """Publish only a finished artifact, preserving the previous one on error."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as f:
        tmp = Path(f.name)
        f.write(data.encode("utf-8"))
    try:
        os.replace(tmp, path)
    finally:
        tmp.unlink(missing_ok=True)


@dataclass
class Source:
    path: Path
    text: str
    name: str
    imports: list
    summary: list
    sha: str


def module_file(name):
    require(re.fullmatch(MODULE, name), f"unsupported module name {name!r}")
    return Path(*name.split(".")).with_suffix(".hs")


def unpack(row, source, base):
    name, _, imports, values, types, constructors, decls = row
    path = Path(os.path.relpath(source.path, base)).as_posix()
    mod = dict(name=name, path=path, imports=sorted(imports), sha256=source.sha,
               interface=source.path.suffix == ".fhi", exports=sorted(values),
               types=sorted(types), constructors=sorted(constructors))
    fns, bodies, data = {}, {}, {}
    for d in decls:
        if d[0] in ("data", "newtype"):
            data[d[3]] = (d[0], d[4], d[5])
            continue
        if d[0] not in ("sig", "def", "foreign"):
            continue
        tag, line, col, ident, schema = d[:5]
        if not schema:
            continue
        ty, args, ret, simple, surface = schema
        where = dict(file=path, line=line, column=col)
        fn = fns.setdefault(ident, dict(id=ident, module=name, public=ident in values,
                                        signature=surface, type=ty, inputs=args, output=ret,
                                        simple=simple, declared=False, state="missing",
                                        effects=effects(ret), location=where))
        if tag == "sig":
            fn.update(declared=True, location=where)
        else:
            fn.update(state="foreign" if tag == "foreign" else "implemented", definition=where)
            if tag == "def":
                bodies.setdefault(ident, []).append(d[5:])
    if mod["interface"]:
        require(all(d[0] in ("sig", "data") for d in decls),
                f"{path}: interfaces allow signatures and abstract data declarations only")
        require(all(arity == count == 0 for _, arity, count in data.values()),
                f"{path}: declare abstract types without parameters or constructors")
        require(not constructors and set(values) == fns.keys() and set(types) == data.keys(),
                f"{path}: interface must export exactly its own declarations")
        for fn in fns.values():
            require(fn["simple"] and re.fullmatch(r"[a-z_][\w']*", fn["id"].split(".")[-1]),
                    f"{path}: unsupported interface signature {fn['id']} (monomorphic first-order only)")
    return mod, fns, bodies, data


def effects(ty):
    if ty.startswith("IO "):
        return ["*"]
    if ty.startswith("Effect "):
        row = re.match(r"Effect \[([^]]*)\]", ty)
        return sorted(x.strip() for x in row[1].split(",") if x.strip()) if row else ["?"]
    return []


class Project:
    def __init__(self, compiler, source, includes=()):
        self.compiler = Path(compiler).resolve(strict=True)
        self.cache = {}
        self.interfaces = {}
        path = Path(source).resolve(strict=True)
        if path.suffix == ".hs" and path.with_suffix(".fhi").is_file():
            path = path.with_suffix(".fhi")
        self.entry = self.source(path)
        self.base = self.entry.path.parent
        folder = self.base
        for component in reversed(self.entry.name.split(".")[:-1]):
            if folder.name != component:
                break
            folder = folder.parent
        self.dirs = list(dict.fromkeys([Path(i).resolve() for i in includes] + [folder, self.base]))
        self.compiler_hash = digest(self.compiler.read_bytes())

    def run(self, *args, cwd=None):
        proc = subprocess.run([self.compiler, *args], cwd=cwd,
                              env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        if proc.returncode:
            error = (proc.stderr or proc.stdout).decode("utf-8", "replace").strip()
            raise DesignError(error or f"FastHs exited with {proc.returncode}")
        return proc.stdout.decode("utf-8")

    def source(self, path):
        if path in self.cache:
            return self.cache[path]
        require(path.suffix in (".hs", ".fhi"), f"{path}: expected .hs or .fhi")
        raw = path.read_bytes()
        text = raw.decode("utf-8-sig")
        # Includes would introduce untracked evidence dependencies.
        require(not re.search(r"(?m)^\s*#\s*(include|define|if|else|endif|undef|line)", text),
                f"{path}: preprocessed projects are not supported in design snapshots")
        summary = self.run("--dump-ast", path).splitlines()
        header = re.fullmatch(r"module ("+MODULE+r") \((\d+) imports, \d+ decls\)", summary[0])
        require(header, f"{path}: unsupported module header")
        imports = []
        for line in summary[1:1+int(header[2])]:
            match = re.match(r"  import (?:qualified )?("+MODULE+r")(?=\s|$)", line)
            require(match, f"{path}: unsupported import {line}")
            imports.append(match[1])
        require(raw == path.read_bytes(), f"{path}: changed during inspection")
        src = Source(path, text, header[1], imports, summary[1+len(imports):], digest(raw))
        self.cache[path] = src
        return src

    def find(self, name):
        rel = module_file(name)
        for directory in self.dirs:
            hs = directory / rel
            for file in (hs.with_suffix(".fhi"), hs):
                if file.is_file():
                    s = self.source(file.resolve())
                    require(s.name == name, f"{file}: expected module {name}, got {s.name}")
                    return s
        return None  # The compiler resolves installed libraries or diagnoses a missing import.

    def collect(self, source, implement=False, override=None):
        files, interfaces, stack = {}, {}, []
        def visit(s):
            name = s.name
            if name in files:
                if name in stack and any(k in interfaces for k in stack[stack.index(name):]):
                    raise DesignError(f"interface import cycle: {' -> '.join(stack + [name])}")
                return
            stack.append(name)
            if s.path.suffix == ".fhi":
                interfaces[name] = s
                if implement:
                    actual = override if override and name == source.name else s.path.with_suffix(".hs")
                    require(actual.is_file(), f"{name}: missing implementation {actual}")
                    s = self.source(actual.resolve())
                    require(s.path.suffix == ".hs" and s.name == name,
                            f"{s.path}: expected implementation module {name}")
            files[name] = s
            for dep in s.imports:
                item = self.find(dep)
                if item:
                    visit(item)
            stack.pop()
        visit(source)
        return files, interfaces

    def interface(self, s):
        if s.name not in self.interfaces:
            self.inspect(s)
        return self.interfaces[s.name]

    def seal(self, api, impl):
        """Attach absent signatures, preserving any explicit implementation claims."""
        public, expected, _, _ = api
        tokens = self.run("--dump-tokens", impl.path).splitlines()
        require(tokens and tokens[0].endswith(" Kw(module)"), f"{impl.path}: explicit module required")
        stop = next((i for i, x in enumerate(tokens) if x.endswith(" Kw(where)")), None)
        require(stop is not None, f"{impl.path}: missing module header")
        text = impl.text
        if not any(t.endswith(" (") for t in tokens[:stop]):
            # Seal an implicit export list. Explicit lists are checked below,
            # so a public constructor or an extra visible name cannot slip by.
            line, col = map(int, tokens[stop].split()[0].split(":"))
            lines = text.splitlines(keepends=True)
            row = lines[line-1]
            require(row[col-1:col+4] == "where", f"{impl.path}: unsupported header layout")
            names = [n.rsplit(".", 1)[-1] for n in public["types"] + public["exports"]]
            lines[line-1] = row[:col-1] + "(" + ", ".join(names) + ") " + row[col-1:]
            text = "".join(lines)
        existing = set()
        for line in impl.summary:
            if " :: " in line:
                existing.update(x.strip() for x in line.split(" :: ", 1)[0].split(","))
        missing = []
        for ident, fn in expected.items():
            local = ident.rsplit(".", 1)[-1]
            if local not in existing:
                ty = re.sub(r"(?<![\w.])" + re.escape(impl.name) + r"\.", "", fn["type"])
                missing.append(f"{local} :: {ty}")
        if missing:
            require(stop+1 < len(tokens), f"{impl.path}: missing implementation")
            _, column = tokens[stop+1].split()[0].split(":")
            text += "\n" + "".join(" "*(int(column)-1) + x + "\n" for x in missing)
        return text

    def inspect(self, source=None, *, implement=False, override=None, output=None, proof=None):
        source = source or self.entry
        files, interfaces = self.collect(source, implement, override)
        with tempfile.TemporaryDirectory(prefix="fhs-design-") as tmp:
            stage = Path(tmp)
            for name, s in files.items():
                path = stage / module_file(name)
                path.parent.mkdir(parents=True, exist_ok=True)
                text = s.text
                if implement and name in interfaces:
                    text = self.seal(self.interface(interfaces[name]), s)
                path.write_bytes(text.encode("utf-8"))
            target = str(module_file(source.name))
            lines = self.run("--design-ast", "-i.", target, cwd=stage).splitlines()
            header = json.loads(lines[0])
            require(header[:2] == ["fhs-design/1", source.name], "incompatible design compiler")
            rows = {}
            for line in lines[1:]:
                row = json.loads(line)
                name = row[0]
                require(name in files and name not in rows, f"unexpected compiler module {name}")
                rows[name] = unpack(row, files[name], self.base)
            require(rows.keys() == files.keys(), "incomplete compiler module snapshot")
            for name in interfaces:
                if implement:
                    self.conform(self.interfaces[name], rows[name])
                else:
                    self.interfaces[name] = rows[name]
            if implement:
                gaps = [n for _, fns, _, _ in rows.values() for n, f in fns.items()
                        if f["state"] == "missing"]
                require(not gaps, f"missing implementations: {', '.join(gaps)}")
            for s in self.cache.values():
                require(digest(s.path.read_bytes()) == s.sha, f"{s.path}: changed during inspection")
            if output is not None or proof is not None:
                require(implement, "compilation requires implementations")
                for s in files.values():
                    for suffix in (".resources.json", ".contracts.json"):
                        require(not Path(str(s.path)+suffix).exists(),
                                f"{s.path}: sidecar {suffix} needs ordinary compilation")
                if proof is not None:
                    contract, symbol = proof
                    return json.loads(self.run("verify", "--json", "--require-contracts",
                                      "--contract="+str(contract), "--entry="+symbol, "-i.", target,
                                      "-o", str(stage/"checked"), cwd=stage))
                self.run("-i.", target, "-o", str(output.resolve()), cwd=stage)
            return rows

    @staticmethod
    def conform(api, actual):
        public, expected, _, abstract = api
        module, functions, _, representations = actual
        for key in ("exports", "types", "constructors"):
            require(public[key] == module[key],
                    f"{module['path']}: {key} mismatch {module[key]} vs {public[key]}")
        for ident in abstract:
            form, arity, count = representations.get(ident, ("", -1, 0))
            require(form in ("data", "newtype") and arity == 0 and count > 0,
                    f"{ident}: implementation must provide a concrete hidden representation")
        for ident, spec in expected.items():
            fn = functions.get(ident)
            require(fn and fn["state"] == "implemented", f"{ident}: missing implementation")
            require(fn["simple"] and fn["type"] == spec["type"],
                    f"{ident}: signature mismatch, expected {spec['type']}, got {fn['type']}")
