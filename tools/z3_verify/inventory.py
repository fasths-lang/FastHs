"""Source inventory cross-checked against the FastHs AST in source_evidence.py."""

import ast

from dataclasses import dataclass, field, asdict
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]

def compiler_passes():
    def names(path, binding, prefix=""):
        source = (ROOT / "src/Fhs" / path).read_text(encoding="utf-8")
        match = re.search(rf"^{binding}\s*=\s*{prefix}(\[[^\]]+\])\s*$", source, re.M)
        if not match:
            raise ValueError(f"cannot enumerate {binding} in {path}")
        return tuple(ast.literal_eval(match[1]))
    return names("MirAlgebra.hs", "algebraNames") + names("MirOpt.hs", "mirPassNames", r"algebraNames\s*\+\+\s*")


def runtime_sources():
    tree = ast.parse((ROOT / "tools/verify/stack.py").read_text(encoding="utf-8"))
    sources = next(node.value for node in tree.body if isinstance(node, ast.Assign)
                   and getattr(node.targets[0], "id", None) == "SOURCES")
    return tuple("rt/" + name for name in ast.literal_eval(sources))


MIR_PASSES = compiler_passes()
CORE_RUNTIME_FILES = runtime_sources()

HOST_RUNTIME_FILES = (
    "rt/fhs_winenv.c", "rt/fhsfmt_fs.c", "rt/fhsi_term.c", "rt/fhsls_io.c",
)

SKIP_KW = {
    "module", "import", "infix", "infixl", "infixr", "default",
    "data", "newtype", "type", "class", "instance", "deriving", "where",
}

OP_BIND_RE = re.compile(r"^\(([^)\s]+)\)\s*(?:::|[^=\n]*?=)")
INFIX_BIND_RE = re.compile(r"^(?:[a-z_][A-Za-z0-9_']*|_[A-Za-z0-9_']*|\([^)]*\))\s+([!#$%&*+./<=>?@\\^|~:-]+)\s+[^=\n]*?=(?![>=])")
ID_SIG_RE = re.compile(r"^([a-z_][A-Za-z0-9_']*(?:\s*,\s*[a-z_][A-Za-z0-9_']*)*)\s*::")
ID_BIND_RE = re.compile(r"^([a-z_][A-Za-z0-9_']*)\b(?:\s+[^=\n]*?)?(?:\s*\|[^=\n]*?)?\s*=(?![>=])")
FOREIGN_IMPORT_RE = re.compile(r'^foreign\s+import\s+\S+(?:\s+(?:safe|unsafe))?(?:\s+"[^"]*")?\s+([a-z_][A-Za-z0-9_\']*)\s*::')
FOREIGN_EXPORT_RE = re.compile(r'^foreign\s+export\s+\S+\s+"([^"]*)"\s+([a-z_][A-Za-z0-9_\']*)\s*::')
PRIMITIVE_DEF_RE = re.compile(r'^([a-z_][A-Za-z0-9_\']*)\s*=\s*_primitive\s+"([^"]+)"')
DATA_RE = re.compile(r"^(?:data|newtype|type)\s+([A-Z][A-Za-z0-9_']*)")
CLASS_RE = re.compile(r"^class\b.*?\b([A-Z][A-Za-z0-9_']*)")
INSTANCE_RE = re.compile(r"^instance\b(.+)")
MODULE_RE = re.compile(r"^module\s+([A-Z][A-Za-z0-9_.]*)")


@dataclass
class ModuleInventory:
    path: str
    module: str
    category: str
    lines: int
    defs: list = field(default_factory=list)
    foreign_imports: list = field(default_factory=list)
    primitives: list = field(default_factory=list)
    foreign_exports: list = field(default_factory=list)
    types: list = field(default_factory=list)
    classes: list = field(default_factory=list)
    instances: int = 0
    is_reexport_only: bool = False


def strip_block_comments(text: str) -> str:
    """Strip Haskell nested {- ... -} block comments while preserving line count."""
    out = []
    i = 0
    n = len(text)
    depth = 0
    in_str = False
    while i < n:
        ch = text[i]
        if depth == 0 and ch == '"':
            in_str = not in_str
            out.append(ch)
            i += 1
        elif depth == 0 and in_str:
            if ch == "\\" and i + 1 < n:
                out.append(text[i:i + 2])
                i += 2
            else:
                if ch == "\n":
                    in_str = False
                out.append(ch)
                i += 1
        elif text[i:i + 2] == "{-":
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and text[i:i + 2] == "-}":
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if ch == "\n" else " ")
            i += 1
        else:
            out.append(ch)
            i += 1
    return "".join(out)


def parse_hs_module(path: Path, category: str) -> ModuleInventory:
    raw = path.read_text(encoding="utf-8", errors="replace")
    clean = strip_block_comments(raw)
    lines = clean.splitlines()
    # FFI names can be introduced on a continuation line (e.g. dynamic finalizers).
    declarations = re.sub(r'\n[ \t]+', ' ', clean)
    foreign_names = {m[1] for m in map(FOREIGN_IMPORT_RE.match, declarations.splitlines()) if m}
    rel = path.relative_to(ROOT).as_posix()
    path_mod = rel.removesuffix(".hs").split("/", 1)[1].replace("/", ".")
    mod_name = path_mod
    defs = []
    seen_defs = set()
    f_imports = []
    prims = []
    f_exports = []
    types = []
    classes = []
    instances = 0

    def add_def(name: str):
        if name and name not in SKIP_KW and name not in seen_defs:
            seen_defs.add(name)
            defs.append(name)

    for index, line in enumerate(lines):
        if not line or line[0].isspace():
            continue
        stripped = line.split("--", 1)[0].rstrip()
        if not stripped or stripped.startswith("#"):
            continue
        if m := MODULE_RE.match(stripped):
            # Keep distinct names for host executables (Fhsi, Fhsfmt, Fhsls) whose header says `module Main`
            if m.group(1) != "Main" or path_mod == "Main":
                mod_name = m.group(1)
            continue
        if m := FOREIGN_IMPORT_RE.match(stripped):
            f_imports.append(m.group(1))
            add_def(m.group(1))
            continue
        if m := PRIMITIVE_DEF_RE.match(stripped):
            prims.append(m.group(1))
            add_def(m.group(1))
            continue
        if m := FOREIGN_EXPORT_RE.match(stripped):
            f_exports.append(m.group(1))
            continue
        if m := DATA_RE.match(stripped):
            types.append(m.group(1))
            continue
        if m := CLASS_RE.match(stripped):
            classes.append(m.group(1))
            continue
        if INSTANCE_RE.match(stripped):
            instances += 1
            continue
        tok = stripped.split(None, 1)[0]
        if tok in SKIP_KW or tok.startswith("foreign"):
            continue
        # A guarded equation can put its first guard on a continuation
        # line. Classify the header with the usual prefix/infix rules so
        # the left operand of "xs !! i" never becomes a definition.
        if ("=" not in stripped and index + 1 < len(lines)
                and re.match(r"^[ \t]+\|[ \t]", lines[index + 1])):
            stripped += " ="
        if m := OP_BIND_RE.match(stripped):
            add_def("(" + m.group(1) + ")")
            continue
        if m := ID_SIG_RE.match(stripped):
            for name in m.group(1).split(","):
                add_def(name.strip())
            continue
        if m := INFIX_BIND_RE.match(stripped):
            op = m.group(1)
            if op not in ("=", "|", "->", "<-", "::", "@"):
                add_def("(" + op + ")")
                continue
        if m := ID_BIND_RE.match(stripped):
            add_def(m.group(1))
            continue

    for nm in sorted(foreign_names - set(f_imports)):
        f_imports.append(nm)
        add_def(nm)

    is_reexport = (not defs and not types and not classes and instances == 0)
    return ModuleInventory(
        path=rel,
        module=mod_name,
        category=category,
        lines=len(lines),
        defs=defs,
        foreign_imports=f_imports,
        primitives=prims,
        foreign_exports=f_exports,
        types=types,
        classes=classes,
        instances=instances,
        is_reexport_only=is_reexport,
    )


def scan_workspace() -> dict:
    src_files = sorted((ROOT / "src").rglob("*.hs"))
    lib_files = sorted((ROOT / "lib").rglob("*.hs"))
    verify_files = sorted((ROOT / "tools" / "verify").glob("*.py"))

    src_mods = [parse_hs_module(p, "compiler") for p in src_files]
    lib_mods = [parse_hs_module(p, "library") for p in lib_files]

    return {
        "compiler": {
            "module_count": len(src_mods),
            "total_lines": sum(m.lines for m in src_mods),
            "total_defs": sum(len(m.defs) for m in src_mods),
            "total_instances": sum(m.instances for m in src_mods),
            "mir_passes": list(MIR_PASSES),
            "modules": [asdict(m) for m in src_mods],
        },
        "library": {
            "module_count": len(lib_mods),
            "total_lines": sum(m.lines for m in lib_mods),
            "total_defs": sum(len(m.defs) for m in lib_mods),
            "total_instances": sum(m.instances for m in lib_mods),
            "reexport_only_modules": [m.module for m in lib_mods if m.is_reexport_only],
            "modules": [asdict(m) for m in lib_mods],
        },
        "runtime": {
            "core_files": list(CORE_RUNTIME_FILES),
            "host_files": list(HOST_RUNTIME_FILES),
        },
        "verifier": {
            "files": [p.relative_to(ROOT).as_posix() for p in verify_files],
        },
    }


def main():
    inv = scan_workspace()
    if "--json" in sys.argv:
        print(json.dumps(inv, indent=2))
        return
    c = inv["compiler"]
    l = inv["library"]
    print(f"Compiler (src/): {c['module_count']} modules, {c['total_lines']} lines, "
          f"{c['total_defs']} top-level defs, {c['total_instances']} instances, "
          f"{len(c['mir_passes'])} MIR passes")
    print(f"Library  (lib/): {l['module_count']} modules, {l['total_lines']} lines, "
          f"{l['total_defs']} top-level defs, {l['total_instances']} instances, "
          f"{len(l['reexport_only_modules'])} re-export-only modules")
    print(f"Runtime   (rt/): {len(inv['runtime']['core_files'])} core + "
          f"{len(inv['runtime']['host_files'])} host helper files")
    print(f"Verifier (tools/verify/): {len(inv['verifier']['files'])} Python files")
    if l["reexport_only_modules"]:
        print("Re-export-only lib modules:", ", ".join(l["reexport_only_modules"]))


if __name__ == "__main__":
    main()
