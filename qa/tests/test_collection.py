"""Prevent stale certification if a producer cannot start or exits early."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import accept
import evidence as e
import gate


@patch.object(gate, "dirty", return_value=False)
@patch.object(gate, "revision", return_value="test-commit")
class Collection(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.parts = Path(temp.name) / "parts"
        self.out = Path(temp.name) / "status.json"
        e.write(self.out, {"status": e.DYNAMIC, "release_certified": True})

    def check_blocked(self, code, state):
        self.assertEqual(accept.execute(self.parts, self.out, run_linux=True), code)
        result = e.read(self.out)
        self.assertEqual(result["status"], state)
        self.assertIs(result["release_certified"], False)
        return result

    def test_existing_release_folder_invalidates_old_result(self, *_):
        (self.parts / "release").mkdir(parents=True)
        with patch("accept.subprocess.run") as runner:
            self.check_blocked(1, "failed")
            runner.assert_not_called()

    def test_failed_or_interrupted_producer(self, *_):
        def failed(cmd):
            self.assertIs(e.read(self.out)["release_certified"], False)
            self.assertEqual(e.read(self.out)["status"], "pending")
            return subprocess.CompletedProcess(cmd, 1)
        with patch("accept.subprocess.run", side_effect=failed):
            self.check_blocked(1, "failed")
        with patch("accept.subprocess.run", side_effect=KeyboardInterrupt):
            with self.assertRaises(KeyboardInterrupt):
                accept.execute(self.parts, self.out, True)
        self.assertEqual(e.read(self.out)["status"], "pending")
        self.assertIs(e.read(self.out)["release_certified"], False)

    def test_pending_is_preserved_but_cannot_supply_a_job(self, *_):
        def pending(cmd):
            folder = self.parts / "release"
            folder.mkdir(parents=True)
            e.write(folder / "compiler-validation.json",
                    {"level": "release", "kind": "compiler-validation", "status": "pending",
                     "source_commit": "test-commit", "source_dirty": False, "release_certified": False,
                     "properties": {"mutation": {"status": "pending"}}})
            e.write(folder / "manifest.json", e.manifest(folder))
            return subprocess.CompletedProcess(cmd, 2)
        with patch("accept.subprocess.run", side_effect=pending):
            result = self.check_blocked(2, "pending")
        self.assertIn("release", result["missing"])
        self.assertIn("mutation", result["pending"].values())
        (self.parts / "release" / "stray").touch()
        self.assertEqual(accept.execute(self.parts, self.out), 1)
        self.assertEqual(e.read(self.out)["status"], "failed")

    def test_dirty_checkout_and_changed_revision(self, revision, dirty):
        dirty.return_value = True
        self.check_blocked(1, "failed")
        dirty.return_value = False
        revision.side_effect = ["first", "second"]
        self.assertEqual(accept.execute(self.parts, self.out), 1)
        self.assertEqual(e.read(self.out)["status"], "failed")
