#!/usr/bin/env python3
"""FastHs local source packages. Resolve, pin and build without downloads or installation hooks."""
import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
VERSION = r"(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)"
NAME = r"[a-z][a-z0-9]*(?:-[a-z0-9]+)*"


def require(condition, message):
    if not condition:
        raise ValueError(message)


def unique(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, "duplicate key "+key)
        result[key] = value
    return result


def read(path):
    value = json.loads(path.read_bytes(), object_pairs_hook=unique)
    require(isinstance(value, dict), f"expected object in {path}")
    return value


def encoded(obj):
    return (json.dumps(obj, sort_keys=True, separators=(",", ":"))+"\n").encode()


def publish(path, obj):
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as out:
        name = Path(out.name)
        out.write(encoded(obj))
    try:
        os.replace(name, path)
    finally:
        name.unlink(missing_ok=True)


def version(text):
    require(re.fullmatch(VERSION, text), "expected numeric x.y.z version")
    return tuple(map(int, text.split(".")))


def accepts(ver, spec):
    if spec == "*":
        return True
    v = version(ver)
    valid = True
    for item in spec.split(","):
        m = re.fullmatch(r"(>=|<=|==|>|<)?\s*("+VERSION+r")", item.strip())
        require(m, f"invalid version constraint {spec!r}")
        w = version(m[2])
        valid &= {">=": v >= w, "<=": v <= w, ">": v > w, "<": v < w, "==": v == w}[m[1] or "=="]
    return valid


def dependencies(obj):
    deps = obj["dependencies"]
    require(isinstance(deps, dict), "dependencies must be an object")
    for name, spec in deps.items():
        require(re.fullmatch(NAME, name), f"invalid package name {name}")
        accepts("0.0.0", spec)  # validate every term, including unused candidates
    return deps


def source_tree(directory):
    require(directory.is_dir() and not directory.is_symlink(), f"missing source tree or link {directory}")
    result = {}

    def visit(folder):
        for path in sorted(folder.iterdir()):
            require(not path.is_symlink() and not getattr(path, "is_junction", lambda: False)(),
                    f"source link {path}")
            if path.is_dir():
                require(re.fullmatch(r"[A-Z][a-zA-Z0-9_]*", path.name), f"bad module folder {path}")
                visit(path)
            else:
                require(path.is_file() and re.fullmatch(r"[A-Z][a-zA-Z0-9_]*\.l?hs", path.name),
                        f"unexpected module file {path}")
                result[path.relative_to(directory).as_posix()] = path.read_bytes()
    visit(directory)
    require(result, f"empty source tree {directory}")
    return result


def hashes(files):
    return {k: sha256(v).hexdigest() for k, v in files.items()}


def validate_package(pkg):
    name = pkg["name"]
    require(re.fullmatch(NAME, name), f"invalid package name {name}")
    version(pkg["version"])
    dependencies(pkg)
    require(set(pkg) == {"name", "version", "dependencies", "files"} and
            isinstance(pkg["files"], dict) and pkg["files"], "invalid package entry")
    for filename, digest in pkg["files"].items():
        require(re.fullmatch(r"(?:[A-Z][a-zA-Z0-9_]*/)*[A-Z][a-zA-Z0-9_]*\.l?hs", filename)
                and re.fullmatch("[a-f0-9]{64}", digest), f"invalid module entry {filename}")


def package_at(registry, name, ver):
    package = registry/name/ver
    require(not any(p.is_symlink() or getattr(p, "is_junction", lambda: False)()
                    for p in (package.parent, package, package/"src", package/"fhs.json")),
            "linked package directory or manifest")
    manifest = read(package/"fhs.json")
    require(manifest.get("name") == name and manifest.get("version") == ver and
            set(manifest) == {"name", "version", "dependencies"}, f"manifest mismatch for {name} {ver}")
    files = source_tree(package/"src")
    entry = dict(manifest, files=hashes(files))
    validate_package(entry)
    return entry, files


def index(registry):
    entries = [package_at(registry, path.parent.parent.name, path.parent.name)[0]
               for path in sorted(registry.glob("*/*/fhs.json"))]
    require(entries, "no NAME/VERSION/fhs.json in registry")
    publish(registry/"index.json", dict(format=1, packages=entries))
    return {"indexed": len(entries)}


def validate_solution(deps, entries):
    seen, owners = set(), {}
    by_name = {p["name"]: p for p in entries}
    require(len(entries) == len(by_name), "duplicate locked package")
    for p in entries:
        validate_package(p)
        for file in p["files"]:
            module = file.rsplit(".", 1)[0].casefold()
            require(module not in owners, f"ambiguous module {file} from {owners.get(module)} and {p['name']}")
            owners[module] = p["name"]

    def visit(current, chain):
        for name, spec in current.items():
            require(name not in chain, "dependency cycle "+" -> ".join((*chain, name)))
            require(name in by_name and accepts(by_name[name]["version"], spec),
                    f"unsatisfied {name} {spec} from {' -> '.join(chain) or 'project'}")
            if name not in seen:
                visit(by_name[name]["dependencies"], (*chain, name))
                seen.add(name)
    visit(deps, ())
    require(seen == set(by_name), "unreachable packages in lock")


def solve(deps, registry):
    catalog = read(registry/"index.json")
    require(catalog["format"] == 1, "unsupported index")
    candidates, visited = {}, set()
    for p in catalog["packages"]:
        validate_package(p)
        key = p["name"], p["version"]
        require(key not in visited, f"duplicate release {key}")
        visited.add(key)
        candidates.setdefault(p["name"], []).append(p)
    for choices in candidates.values():
        choices.sort(key=lambda p: version(p["version"]), reverse=True)

    def search(chosen):
        constraints = {}
        for owner, requirements in [("project", deps), *((n, p["dependencies"]) for n, p in chosen.items())]:
            for name, spec in requirements.items():
                constraints.setdefault(name, []).append((owner, spec))
        pending = {}
        for name, required in constraints.items():
            options = [chosen[name]] if name in chosen else candidates.get(name, [])
            available = [p for p in options if all(accepts(p["version"], s) for _, s in required)]
            if not available:
                refs = ", ".join(f"{owner} requires {s}" for owner, s in required)
                raise ValueError(f"version conflict for {name} ({refs})")
            if name not in chosen:
                pending[name] = available
        if not pending:
            entries = [chosen[n] for n in sorted(chosen)]
            validate_solution(deps, entries)
            return entries
        name = min(pending, key=lambda n: (len(pending[n]), n))
        reasons = []
        for candidate in pending[name]:
            try:
                return search({**chosen, name: candidate})
            except ValueError as exc:
                reasons.append(str(exc))
        raise ValueError(reasons[0])
    return search({})


def materialize(project, entries, registry=None):
    includes = []
    store = project/".fhspkg"
    require(not store.is_symlink() and not getattr(store, "is_junction", lambda: False)(), "linked store")
    for pkg in entries:
        target = store/sha256(encoded(pkg)).hexdigest()
        if registry is not None and not target.exists():
            actual, files = package_at(registry, pkg["name"], pkg["version"])
            require(actual == pkg, f"registry changed for {pkg['name']} {pkg['version']}")
            store.mkdir(exist_ok=True)
            with tempfile.TemporaryDirectory(dir=store) as tmp:
                tree = Path(tmp)/"src"
                for file, contents in files.items():
                    path = tree/file
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_bytes(contents)
                require(hashes(source_tree(tree)) == pkg["files"], "copy mismatch")
                tree.rename(target)
        require(hashes(source_tree(target)) == pkg["files"], f"cache mismatch for {pkg['name']}")
        includes.append("-i"+target.as_posix())
    return includes


def operate(args):
    if args.command == "index":
        return index(args.registry.resolve())
    project = args.project.resolve()
    spec = read(project/"fhs.json")
    require(set(spec) == {"dependencies"}, "project fhs.json expects only dependencies")
    deps = dependencies(spec)
    current, previous = project/"fhs.lock", project/"fhs.lock.prev"

    def locked(path):
        lock = read(path)
        require(lock.get("format") == 1 and lock["dependencies"] == deps, "outdated lock for project")
        validate_solution(deps, lock["packages"])
        return lock

    command = args.command
    if command in ("lock", "update"):
        require(command == "update" or not current.exists(), "lock exists, use update")
        packages = solve(deps, args.registry)
        result = dict(format=1, dependencies=deps, packages=packages)
        materialize(project, packages, args.registry)
        if current.exists():
            old = read(current)
            if result != old:
                publish(previous, old)
        publish(current, result)
    else:
        result = locked(previous if command == "rollback" else current)
        packages = result["packages"]
        includes = materialize(project, packages, args.registry if command == "restore" else None)
        if command == "rollback":
            publish(current, result)
        if command == "build":
            source = (project / args.source).resolve()
            output = (project / args.output).resolve()
            require(source.is_file() and source.suffix in (".hs", ".lhs"), "expected a FastHs source")
            require(output != source and output not in (current, previous, project/"fhs.json")
                    and not output.is_relative_to(project/".fhspkg"), "invalid output destination")
            exe = ROOT/"bin"/("fhs.exe" if os.name == "nt" else "fhs")
            compiler = os.environ.get("FHS", str(exe))
            return subprocess.run([compiler, "-O2", "--json", *includes, source, "-o", output],
                                  cwd=project, env=dict(os.environ, FASTHS_DIR=str(ROOT))).returncode
    return dict(packages={p["name"]: p["version"] for p in packages},
                lock_sha256=sha256(encoded(result)).hexdigest())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--project", type=Path, default=Path.cwd())
    sub = parser.add_subparsers(dest="command", required=True)
    for name in ("index", "lock", "update", "restore"):
        sub.add_parser(name).add_argument("registry", type=Path)
    for name in ("check", "rollback"):
        sub.add_parser(name)
    build = sub.add_parser("build")
    build.add_argument("source", type=Path)
    build.add_argument("-o", "--output", type=Path, required=True)
    args = parser.parse_args()
    try:
        result = operate(args)
        if isinstance(result, int):
            return result
        print(json.dumps(dict(status="ok", **result), sort_keys=True))
        return 0
    except (OSError, ValueError, LookupError, TypeError, RecursionError) as exc:
        print(json.dumps(dict(status="error", operation=args.command, reason=str(exc))))
        return 1


if __name__ == "__main__":
    sys.exit(main())
