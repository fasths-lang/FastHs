"""Measure committed FastHs revisions using one copy of the performance harness."""
import argparse
from datetime import datetime, timezone
import os
from pathlib import Path
import platform
import tempfile

from .measure import ROLES, environment, measure, timed
from .probes import run
from .report import publish

ROOT = Path(__file__).resolve().parents[2]
ANCHOR = "dadbe4a12ef33b0098d1c3939a12079088f193d4"  # v0.5.0-rc.1


def commit(revision):
    return run(["git", "rev-parse", "--verify", "--end-of-options", revision + "^{commit}"],
               cwd=ROOT).stdout.decode().strip()


def prepare(parent, revisions):
    """Use fresh archives so no build products are reused across compiler versions."""
    deps = ROOT / "build/verify-python"
    if not (deps / "z3").is_dir():
        raise ValueError("install pinned dependencies with make verify-deps")
    roots, bootstrap = {}, {}
    archive = parent / "source.tar"
    for role in ROLES:
        rev = revisions[role]
        print(f"Bootstrapping {role} {rev}", flush=True)
        tree = roots[role] = parent / role
        tree.mkdir()
        run(["git", "archive", "--output", archive, rev], cwd=ROOT)
        run(["tar", "-xf", archive, "-C", tree])
        archive.unlink()
        spec = "tools/verify/requirements.txt"
        if (tree / spec).read_bytes() != (ROOT / spec).read_bytes():
            raise ValueError(f"{role} requires different verification dependencies")
        (tree / "build").mkdir(exist_ok=True)
        (tree / "build/verify-python").symlink_to(deps, target_is_directory=True)
        _, bootstrap[role] = timed(["make", "bootstrap-check"], parent, cwd=tree, timeout=600)
    return roots, bootstrap


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--base", default=os.environ.get("PERF_BASE") or "HEAD^")
    parser.add_argument("--suite", choices=("smoke", "pr", "full"), default="pr")
    parser.add_argument("--out", type=Path, default=ROOT / "build/performance")
    parser.add_argument("--enforce", action="store_true", help="also fail on regression findings")
    args = parser.parse_args()
    if args.suite == "smoke" and args.enforce:
        parser.error("smoke cannot enforce performance thresholds")
    if platform.system() != "Linux" or platform.machine() != "x86_64":
        parser.error("the measurement host must be Linux x86-64")
    args.out.mkdir(parents=True, exist_ok=True)
    for filename in ("report.json", "summary.md"):
        (args.out / filename).unlink(missing_ok=True)
    os.environ.pop("FASTHS_DIR", None)
    os.environ["LC_ALL"] = "C"
    revisions = dict(candidate=commit("HEAD"), base=commit(args.base), anchor=commit(ANCHOR))
    os.sched_setaffinity(0, {min(os.sched_getaffinity(0))})
    host = environment()
    started = datetime.now(timezone.utc).isoformat()
    with tempfile.TemporaryDirectory(prefix="fasths-perf-") as d:
        parent = Path(d)
        roots, bootstrap = prepare(parent, revisions)
        work = parent / "measurements"
        work.mkdir()
        data = measure(args.suite, roots, work, host)
    data.update(format_version=1, revisions=revisions, bootstrap=bootstrap, started=started,
                finished=datetime.now(timezone.utc).isoformat())
    publish(data, args.out, args.enforce)


if __name__ == "__main__":
    main()
