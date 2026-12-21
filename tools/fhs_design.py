"""FastHs design client. Invoked by bin/fhs design using the trusted tool directory."""
import argparse
import json
import os
from pathlib import Path
import shutil
import sys
import subprocess

sys.path.insert(0, str(Path(__file__).resolve().parent))
from design import evidence, review
from design.frontend import Project, load, require, write
from design.graph import snapshot, candidates


def parser():
    cli = argparse.ArgumentParser(prog="fhs design", description="Check interfaces and review typed data flow")
    sub = cli.add_subparsers(dest="cmd", required=True)
    for name, help_text in (
        ("check", "check a design, allowing missing definitions"),
        ("graph", "export a versioned graph and optionally a standalone review"),
        ("conform", "check a .fhi against its implementation"),
        ("compose", "compile a wiring sketch to ordinary FastHs source"),
        ("build", "check and build a sealed program"),
        ("test", "run a trusted program against acceptance cases"),
        ("prove", "check scalar contracts on one foreign export"),
        ("diff", "compare two saved graphs"),
        ("task", "export a function's implementation task"),
        ("rewire", "preview a checked patch for one local argument"),
    ):
        p = sub.add_parser(name, help=help_text)
        p.add_argument("-o", "--out", type=Path, required=name == "build")
        p.add_argument("--json", action="store_true", help="emit machine-readable output (default)")
        if name == "diff":
            p.add_argument("approved", type=Path)
            p.add_argument("candidate", type=Path)
            p.add_argument("--gate", action="store_true")
            continue
        if name == "task":
            p.add_argument("graph", type=Path)
            p.add_argument("function")
            continue
        p.add_argument("source", type=Path)
        p.add_argument("-i", "--include", action="append", default=[])
        if name in ("graph", "check", "rewire"):
            p.add_argument("--entry", required=name == "rewire")
        if name in ("graph", "check"):
            p.add_argument("--against", type=Path, help="approved graph for this module and entry")
            p.add_argument("--gate", action="store_true", help="exit 2 for drift, lost definitions or unknown sources")
            p.add_argument("--ready", action="store_true", help="require complete implementations and planned evidence")
            p.add_argument("--with-implementations", action="store_true")
            p.add_argument("--plan", type=Path)
            p.add_argument("--evidence", type=Path, action="append", default=[])
            p.add_argument("--port", help="list candidate producers for Module.function#1")
            p.add_argument("--html", type=Path)
        elif name == "conform":
            p.add_argument("implementation", nargs="?", type=Path)
        elif name == "compose":
            p.add_argument("--draft", type=Path, required=True)
        elif name in ("test", "prove"):
            p.add_argument("--target", required=True)
            p.add_argument("--cases" if name == "test" else "--contract", required=True,
                           type=Path, dest="spec")
        elif name == "rewire":
            p.add_argument("--to", required=True, help="call-site ID and #port")
            p.add_argument("--from", dest="producer", required=True, help="source node ID")
            p.add_argument("--html", type=Path)
    return cli


def port(text):
    fn, sep, pos = text.rpartition("#")
    require(sep and pos.isdecimal() and int(pos) > 0, "expected a name followed by #port")
    return fn, int(pos)


def run(compiler, args):
    blocked = False
    if args.cmd == "diff":
        result = review.diff(load(args.approved), load(args.candidate))
        blocked = args.gate and result["reviewRequired"]
    elif args.cmd == "task":
        result = review.task(load(args.graph), args.function)
    else:
        project = Project(compiler, args.source, args.include)
        if args.cmd == "compose":
            from design.compose import compose
            code = compose(project, load(args.draft))
            if args.out:
                require(args.out.suffix == ".hs", "composition must be saved as .hs")
                with args.out.open("xb") as stream:
                    stream.write(code.encode("utf-8"))
            else:
                sys.stdout.buffer.write(code.encode("utf-8"))
            return 0
        if args.cmd == "conform":
            require(project.entry.path.suffix == ".fhi", "conform expects .fhi then .hs")
            rows = project.inspect(implement=True, override=args.implementation)
            result = dict(module=project.entry.name, conforms=True,
                          exports=rows[project.entry.name][0]["exports"])
        elif args.cmd == "build":
            project.inspect()
            project.inspect(implement=True, output=args.out)
            return 0
        elif args.cmd in ("test", "prove"):
            result = evidence.record(project, "test" if args.cmd == "test" else "proof",
                                     args.target, args.spec)
            blocked = result["status"] == "failed"
        elif args.cmd == "rewire":
            from design.rewire import preview
            result = preview(project, args.entry, *port(args.to), args.producer, args.html)
        else:
            graph = snapshot(project, args.entry, args.with_implementations or args.ready)
            review.validate(graph)
            evidence.annotate(graph, project.base, args.plan, args.evidence)
            approved = load(args.against) if args.against else None
            if approved is not None:
                graph["review"] = review.diff(approved, graph)
            if args.port:
                graph["candidates"] = candidates(graph, *port(args.port))
            if args.html:
                from design.viewer import render
                write(args.html, render(graph, approved, project))
            blocked = bool((args.gate and (graph["unknown"] or graph.get("review", {}).get("reviewRequired"))) or
                           (args.ready and (graph["missing"] or graph["outstanding"] or graph["unknown"]
                                            or graph.get("review", {}).get("reviewRequired"))))
            result = {k: v for k, v in graph.items() if args.cmd == "graph" or
                      k not in ("functions", "nodes", "edges", "modules")}
    text = json.dumps(result, ensure_ascii=False, indent=2, sort_keys=True) + "\n"
    if args.out:
        write(args.out, text)
    else:
        sys.stdout.buffer.write(text.encode("utf-8"))
    if blocked:
        print("design: review or acceptance required", file=sys.stderr)
    return 2 if blocked else 0


def main():
    args = parser().parse_args(sys.argv[2:])
    exe = sys.argv[1]
    compiler = Path(shutil.which(exe) or exe) if os.path.dirname(exe) == "" else Path(exe)
    outputs = [x.resolve() for x in (args.out, getattr(args, "html", None)) if x]
    inputs = {v.resolve() for k, v in vars(args).items() if k not in ("out", "html") and isinstance(v, Path)}
    inputs.update(f.resolve() for f in getattr(args, "evidence", []))
    require(len(outputs) == len(set(outputs)) and not set(outputs).intersection(inputs),
            "inputs, baseline and outputs must be distinct")
    require(args.cmd == "compose" or all(f.suffix.lower() not in (".hs", ".fhi", ".lhs") for f in outputs),
            "design output cannot overwrite source files")
    return run(compiler, args)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, KeyError, IndexError, TypeError, RecursionError,
            subprocess.TimeoutExpired) as error:
        print(f"design: {error}", file=sys.stderr)
        sys.exit(1)
