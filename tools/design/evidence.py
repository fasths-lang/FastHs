"""Record actual test executions or scalar verification runs; never run commands from a graph."""
import json
from pathlib import Path
import re
import subprocess
import tempfile

from .frontend import digest, load, require
from .graph import snapshot
from .review import index


FORMAT = "fasths.design.evidence/1"


def artifact(base, rel):
    file = (base / rel).resolve()
    require(not Path(rel).is_absolute() and file.is_relative_to(base), "evidence outside project")
    return file


def key(fn, kind, path):
    return (fn, kind, path)


def record(project, kind, fn, spec):
    """A test exercises a program containing fn. Only prove links a scalar export."""
    graph = snapshot(project, fn, implementations=True)
    module = index(graph["functions"], "id")[fn]["module"]
    base = project.base
    path = spec.resolve().relative_to(base).as_posix()
    doc = load(spec)
    require(doc.get("version") == 1, "expected v1 specification")
    rev = index(graph["modules"], "name")[module]["revision"]
    result = dict(schema=FORMAT, function=fn, kind=kind, file=path,
                  spec=digest(spec.read_bytes()), revision=rev, status="failed",
                  sources={s.path.relative_to(base).as_posix(): s.sha for s in project.cache.values()})
    with tempfile.TemporaryDirectory(prefix="fhs-accept-") as tmp:
        if kind == "test":
            cases = doc["cases"]
            require(isinstance(cases, list) and cases, "at least one acceptance case is required")
            exe = Path(tmp) / "run"
            project.inspect(implement=True, output=exe)
            if not exe.exists():
                exe = exe.with_suffix(".exe")
            runs = []
            for case in cases:
                require(all(isinstance(case[x], str) for x in ("name", "stdin", "stdout")),
                        "each case requires name, stdin and stdout strings")
                output = subprocess.run([exe], cwd=tmp, input=case["stdin"].encode("utf-8"),
                                        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=15)
                actual = output.stdout.decode("utf-8", "replace").replace("\r\n", "\n")
                passed = output.returncode == 0 and actual == case["stdout"]
                runs.append(dict(name=case["name"], passed=passed, code=output.returncode,
                                 expected=case["stdout"][:256], actual=actual[:256]))
            result.update(cases=runs, status="passed" if all(r["passed"] for r in runs) else "failed")
        else:
            require(module == project.entry.name, "prove requires the exporting module")
            local = re.escape(fn.rsplit(".", 1)[-1])
            symbols = {m[1] for line in project.entry.summary if
                       (m := re.fullmatch(r'  foreign export ccall "(\w+)" '+local+r' :: .+', line))}
            contracts = doc["contracts"]
            require(contracts and len(symbols) == 1 and
                    all(c["entry"] in symbols for c in contracts), "contract must target this exported function")
            symbol = symbols.pop()
            report = project.inspect(implement=True, proof=(spec.resolve(), symbol))
            require(report.get("status") == "proven" and report["contracts"] >= len(contracts) and
                    result["spec"] in [item["sha256"] for item in report["specifications"]],
                    "contract is not proven for this input")
            result.update(status="proven", symbol=symbol, contracts=contracts, ir=report["ir_sha256"])
    require(result["spec"] == digest(spec.read_bytes()), "acceptance specification changed")
    return result


def annotate(graph, base, plan, evidence):
    """Status is scoped to the named property and exact source/tool revisions."""
    functions = index(graph["functions"], "id")
    modules = index(graph["modules"], "name")
    expected = {}
    if plan:
        doc = load(plan)
        require(doc["version"] == 1, "expected v1 plan")
        for ident, obj in doc["functions"].items():
            require(ident in functions, f"unknown function in plan: {ident}")
            fn = functions[ident]
            fn.update(owner=obj.get("owner"), acceptance=obj.get("acceptance", []))
            for item in fn["acceptance"]:
                job = key(ident, item["kind"], item["file"])
                require(job not in expected and item["kind"] in ("test", "proof"), "invalid or duplicate job")
                artifact(base, item["file"])
                expected[job] = "pending"
    seen = set()
    for path in evidence:
        item = load(path)
        require(item["schema"] == FORMAT, "invalid design evidence")
        ident, kind, file = job = key(item["function"], item["kind"], item["file"])
        require(job not in seen and ident in functions, "duplicate or unknown evidence")
        seen.add(job)
        fn = functions[ident]
        current = modules[fn["module"]]["revision"]
        require(kind in ("test", "proof"), "invalid evidence kind")
        want = "passed" if kind == "test" else "proven"
        require(item["status"] in ("failed", want) and item["sources"], "invalid evidence status")
        if kind == "test":
            require(item["cases"] and all(r["passed"] is True for r in item["cases"]) ==
                    (item["status"] == want), "inconsistent test evidence")
        else:
            require(item["contracts"] and item["ir"], "missing contract evidence")
        fresh = fn["state"] == "implemented" and current == item["revision"]
        for name, sha in [*item["sources"].items(), (file, item["spec"])]:
            source = artifact(base, name)
            fresh = fresh and source.is_file() and digest(source.read_bytes()) == sha
        status = item["status"] if fresh else "stale"
        summary = dict(kind=kind, file=file, status=status,
                       details=item["cases" if kind == "test" else "contracts"])
        fn.setdefault("evidence", []).append(summary)
        if job in expected or status != want:
            expected[job] = status
    graph["outstanding"] = [dict(function=k[0], kind=k[1], file=k[2], status=v)
                            for k, v in expected.items() if v not in ("passed", "proven")]
