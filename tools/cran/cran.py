"""Run FastHs with a persistent local R session and a project package library."""
import argparse
import os
from pathlib import Path
import subprocess
import sys

HERE = Path(__file__).resolve().parent
PREFIX = b"@FastHsCRAN/1 "


def stop(child):
    if child.stdin:
        child.stdin.close()
    try:
        child.wait(timeout=5)
    except subprocess.TimeoutExpired:
        child.kill()
        child.wait()
    child.stdout.close()


def run(r, env, program):
    # No shell. Program stdout belongs to the user except for complete request
    # lines. Its stdin is reserved for one reply per request, in order.
    session = subprocess.Popen([*r, HERE/"session.R"], stdin=subprocess.PIPE,
                               stdout=subprocess.PIPE, env=env)
    try:
        if session.stdout.readline().rstrip() != PREFIX+b"ready":
            raise RuntimeError("R failed to start. Run the init command to install jsonlite.")
        child = subprocess.Popen(program, stdin=subprocess.PIPE, stdout=subprocess.PIPE, env=env)
        try:
            for line in child.stdout:
                if not line.startswith(PREFIX):
                    sys.stdout.buffer.write(line)
                    sys.stdout.buffer.flush()
                    continue
                session.stdin.write(line[len(PREFIX):])
                session.stdin.flush()
                for answer in session.stdout:
                    if answer.startswith(PREFIX):
                        child.stdin.write(answer[len(PREFIX):])
                        child.stdin.flush()
                        break
                    sys.stderr.buffer.write(answer)
                else:
                    raise RuntimeError("R exited during a call")
            return child.wait()
        finally:
            stop(child)
    finally:
        stop(session)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--rscript", default=os.environ.get("RSCRIPT", "Rscript"))
    parser.add_argument("--lib", type=Path, default=Path("build/cran-library"))
    parser.add_argument("--repo", default="https://cran.r-project.org")
    parser.add_argument("--type", choices=["default", "source", "binary"], default="default")
    actions = parser.add_subparsers(dest="command", required=True)
    for name in ["init", "installed", "update"]:
        actions.add_parser(name)
    for name in ("install", "deps"):
        actions.add_parser(name).add_argument("args", nargs="+", metavar="PACKAGE")
    actions.add_parser("search").add_argument("args", nargs="?", default="", metavar="FILTER")
    actions.add_parser("snapshot").add_argument("args", metavar="DIRECTORY")
    for name in ["lock", "restore", "check"]:
        actions.add_parser(name).add_argument("args", metavar="FILE")
    for name in ["run", "script"]:
        actions.add_parser(name).add_argument("args", nargs=argparse.REMAINDER)
    cfg = parser.parse_args()
    lib = cfg.lib.resolve()
    lib.mkdir(exist_ok=True, parents=True)
    env = dict(os.environ, R_LIBS_USER=str(lib), R_LIBS_SITE="NULL", R_LIBS="",
               FASTHS_CRAN_LIB=str(lib))
    r = [cfg.rscript, "--vanilla"]
    op, args = cfg.command, getattr(cfg, "args", [])
    if isinstance(args, str):
        args = [args]
    if op in ("run", "script"):
        if args[:1] == ["--"]:
            args = args[1:]
        if not args:
            parser.error("missing program or script")
        if op == "run":
            return run(r, env, args)
        return subprocess.call([*r, *args], env=env)
    if op == "init":
        op, args = "install", ["jsonlite"]
    repo = Path(cfg.repo).resolve().as_uri() if Path(cfg.repo).is_dir() else cfg.repo
    return subprocess.call([*r, HERE/"library.R", lib, repo, cfg.type, op, *args], env=env)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (RuntimeError, OSError) as exc:
        sys.exit(str(exc))
