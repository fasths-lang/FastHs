"""Run the Ubuntu commit checks against the Git index, never the working tree."""
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def git(*args, cwd=None, env=None):
    return subprocess.check_output(["git", *args], cwd=cwd, env=env, text=True).strip()


def revision():
    return git("rev-parse", "--verify", "HEAD"), git("write-tree")


def environment():
    # Hooks can inherit a temporary index (e.g. git commit --only). Only the
    # parent repository should see it. A child Git command must never use it.
    return {k: v for k, v in os.environ.items()
            if not k.startswith(("GIT_", "FASTHS_", "PYTHON", "MAKE"))
            and k not in ("CLANG", "OPT", "FHS", "RT_C", "GHC", "CC", "OBJDUMP")}


def snapshot(root, dest, head, tree, env):
    # The synthetic parent link lets perf compare the staged tree with HEAD.
    # All refs, index entries, build products and new commits stay in dest.
    git("clone", "--quiet", "--shared", "--no-checkout", str(root), str(dest), env=env)
    commit = git("-c", "user.name=FastHs CI", "-c", "user.email=local@invalid",
                 "commit-tree", tree, "-p", head, "-m", "Staged validation",
                 cwd=dest, env=env)
    git("checkout", "--quiet", "--detach", commit, cwd=dest, env=env)
    if git("rev-parse", "HEAD^{tree}", cwd=dest, env=env) != tree:
        raise RuntimeError("staged tree mismatch")
    deps = Path("build/verify-python")
    shutil.copytree(root / deps, dest / deps)
    return commit


def check(root, output, head, tree, lane):
    env = environment()
    log = output / (lane + ".log")
    with tempfile.TemporaryDirectory(prefix="fasths-" + lane + "-") as tmp:
        checkout = Path(tmp) / "source"
        commit = snapshot(root, checkout, head, tree, env)
        env["PYTHONPATH"] = str(checkout / "build/verify-python")
        print(f"[{lane}] {commit} log {log}", flush=True)
        with log.open("w") as stream:
            result = subprocess.run(
                ["timeout", "--kill-after=30s", "90m", "bash", "tools/ubuntu_ci.sh", lane],
                env=env, cwd=checkout, stdout=stream, stderr=subprocess.STDOUT)
        for name in ("proof/compiler-validation.json", "performance/report.json", "performance/summary.md",
                     "z3-goal/report.json", "native-results.md"):
            path = checkout / "build" / name
            if path.is_file():
                shutil.copyfile(path, output / (lane + "-" + name.replace("/", "-")))
        if result.returncode:
            if (checkout / "build/proof").is_dir():
                for diagnostic in (checkout / "build/proof").glob("*.log"):
                    shutil.copyfile(diagnostic, output / ("proof-" + diagnostic.name))
            print(f"[{lane}] FAILED ({result.returncode})", flush=True)
            subprocess.run(["tail", "-n", "25", log])
            return False
        print(f"[{lane}] passed", flush=True)
        return True


def main():
    root = Path(git("rev-parse", "--show-toplevel"))
    os.chdir(root)
    head, tree = revision()
    if not (root / "build/verify-python/z3").is_dir():
        raise SystemExit("Missing verifier dependencies. Run make verify-deps first.")
    out = root / "build/local-ci"
    out.mkdir(parents=True, exist_ok=True)
    output = Path(tempfile.mkdtemp(dir=out, prefix=tree[:12] + "-"))
    print(f"Checking staged tree {tree} against {head}", flush=True)
    (output / "inputs").write_text(f"parent {head}\ntree {tree}\n")
    lanes = ("docs", "native", "proof", "performance")
    with ThreadPoolExecutor(max_workers=len(lanes)) as pool:
        jobs = [pool.submit(check, root, output, head, tree, lane) for lane in lanes]
        passed = [job.result() for job in jobs]
    if not all(passed):
        raise SystemExit(f"Local CI failed. Inspect {output}")
    if revision() != (head, tree):
        raise SystemExit("HEAD or index changed during validation. Retry the commit.")
    print(f"Local CI passed for {tree}", flush=True)


if __name__ == "__main__":
    sys.exit(main())
