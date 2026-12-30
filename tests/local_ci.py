"""Exercise a real Git hook using tiny stand-ins for the Ubuntu jobs."""
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


class Hooks(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.repo = Path(temporary.name) / "checkout with spaces"
        self.repo.mkdir()
        self.env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        self.env.update(GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
        self.run_cmd("git", "init", "-q")
        self.run_cmd("git", "config", "user.name", "CI test")
        self.run_cmd("git", "config", "user.email", "ci@invalid")
        self.file(".gitignore", "build/\n")
        self.file("build/verify-python/z3/__init__.py", "")
        self.file("input", "parent")
        self.file("tools/ubuntu_ci.sh", """set -eu
test "$(git show HEAD^:input)" = parent
test "$(cat input)" = staged
test -z "$(git status --porcelain)"
test -f build/verify-python/z3/__init__.py
if test "$1" = proof && test -f reject; then exit 17; fi
echo "$1" >> "$TEST_LANES"
""")
        for name in ("tools/install_hooks.sh", "tools/local_ci.py"):
            shutil.copyfile(ROOT / name, self.repo / name)
        self.run_cmd("git", "add", ".")
        self.run_cmd("git", "commit", "-qm", "original")
        self.env["TEST_LANES"] = str(self.repo.parent / "lanes")
        for name in ("pre-commit", "pre-push"):
            path = self.file("old hooks/" + name, '#!/bin/sh\necho ' + name + ' >> "$TEST_LANES"\n')
            path.chmod(0o755)
        self.run_cmd("git", "config", "core.hooksPath", "old hooks")
        self.run_cmd("bash", "tools/install_hooks.sh")
        self.run_cmd("bash", "tools/install_hooks.sh")
        self.file("input", "staged")
        self.run_cmd("git", "add", "input")
        self.file("input", "unstaged")

    def run_cmd(self, *args, success=True):
        result = subprocess.run(args, cwd=self.repo, env=self.env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        self.assertEqual(result.returncode == 0, success, result.stdout)
        return result.stdout.strip()

    def file(self, name, content):
        path = self.repo / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)
        return path

    def test_staged_tree_only_and_previous_hooks(self):
        self.file("tools/local_ci.py", "raise SystemExit('unstaged runner')\n")
        self.run_cmd("git", "commit", "-qm", "accepted")
        self.assertEqual(self.run_cmd("git", "show", "HEAD:input"), "staged")
        self.assertEqual((self.repo / "input").read_text(), "unstaged")
        self.run_cmd("git", "hook", "run", "pre-push")
        seen = Path(self.env["TEST_LANES"]).read_text().splitlines()
        self.assertEqual(seen[0], "pre-commit")
        self.assertCountEqual(seen[1:], ["docs", "native", "proof", "performance", "pre-push"])

    def test_one_failure_blocks_commit_without_changing_index_or_head(self):
        self.file("reject", "")
        self.run_cmd("git", "add", "reject")
        tree = self.run_cmd("git", "write-tree")
        head = self.run_cmd("git", "rev-parse", "HEAD")
        result = self.run_cmd("git", "commit", "-qm", "blocked", success=False)
        self.assertIn("[proof] FAILED (17)", result)
        self.assertEqual(tree, self.run_cmd("git", "write-tree"))
        self.assertEqual(head, self.run_cmd("git", "rev-parse", "HEAD"))
        self.assertEqual((self.repo / "input").read_text(), "unstaged")

    def test_prior_failure_still_blocks(self):
        self.file("old hooks/pre-commit", "#!/bin/sh\nexit 1\n")
        self.run_cmd("git", "commit", "-qm", "identity blocked", success=False)
        self.assertFalse(Path(self.env["TEST_LANES"]).exists())

    def test_commit_only_uses_git_temporary_index(self):
        self.file("input", "staged")
        self.file("reject", "")
        self.run_cmd("git", "add", "reject")
        self.run_cmd("git", "commit", "--only", "-qm", "selected input", "--", "input")
        self.assertEqual(self.run_cmd("git", "show", "HEAD:input"), "staged")
        self.assertEqual(self.run_cmd("git", "diff", "--cached", "--name-only"), "reject")


class Workflows(unittest.TestCase):
    def test_only_manual_release_dispatch(self):
        # Check all workflows, including future additions. No YAML dependency.
        directory = ROOT / ".github/workflows"
        triggers = {}
        for path in directory.glob("*.y*ml"):
            yml = path.read_text()
            event, = re.findall(r"^on:\n((?:[ \t].*\n|\n)*)", yml, re.M)
            triggers[path.name] = re.findall(r"^  ([\w-]+):", event, re.M)
        self.assertEqual(triggers, {"p0.yml": ["workflow_dispatch"],
                                    "native.yml": ["workflow_call"],
                                    "performance.yml": ["workflow_call"]})
        entry = (directory / "p0.yml").read_text()
        jobs = dict(re.findall(r"^  ([\w-]+):\n((?:    .*\n|\n)*)",
                               entry.split("jobs:\n", 1)[1], re.M))
        for job in ("native", "performance", "linux", "platforms", "plan", "acceptance"):
            self.assertIn("github.ref == 'refs/heads/main'", jobs[job])
        self.assertIn("default: preflight", entry)
        self.assertIn("inputs.level == 'release'", jobs["plan"])
        self.assertIn("needs: plan", jobs["corpus"])
        self.assertIn("needs: hosted-evidence", jobs["acceptance"])
        self.assertIn("qa/accept.py --parts", jobs["acceptance"])


if __name__ == "__main__":
    unittest.main()
