"""Prove the model, compile it, inject a real duplicate bug and replay the witness."""
import copy
from unittest.mock import patch
from support import ROOT, HERE, Path, build, subprocess, sys, tempfile, json
sys.path.insert(0, str(ROOT / "tools/backend"))
import machine

BASE = ROOT / "examples/backend"


def test():
    path = BASE / "lifecycle.json"
    spec = json.loads(path.read_text())
    golden = BASE / "generated/Lifecycle.hs"
    assert machine.run(path, golden, check=True)["status"] == "inductive"

    with tempfile.TemporaryDirectory() as directory:
        tmp = Path(directory)
        src = tmp / "Lifecycle.hs"
        exe = tmp / "main"
        data = tmp / "input.json"

        def run(model, check=False):
            data.write_text(json.dumps(model))
            return machine.run(data, src, check, depth=4)

        def replay(events):
            output = subprocess.check_output([exe, *events], text=True, timeout=3)
            return list(map(int, output.splitlines()))

        def compile_hs(level):
            build(HERE / "MachineTest.hs", exe, level=level, options=["-i" + directory])

        mutant = copy.deepcopy(spec)
        mutant["events"]["FillA"]["when"] = "True"
        counter = run(mutant)
        assert counter["status"] == "induction_failed" and not src.exists(), counter
        witness = counter["reachable_trace"]
        assert witness["events"] == ["FillA", "FillA"] and witness["failed"] == "replay", witness
        for level in ("-O0", "-O2"):
            assert run(spec)["status"] == "inductive"
            compile_hs(level)
            assert replay(["FillA", "Cancel", "FillB", "FillA"]) == [2, 0, 1, 1, 1]
            assert replay(witness["events"]) == [1, 1, 0, 1, 0]
            # Only the negative test writes a failed candidate, never the CLI.
            src.write_text(machine.generate(mutant))
            compile_hs(level)
            assert replay(witness["events"]) == [2, 0, 0, 1, 0]
            print(level, "mutant witness replayed", witness["events"])
        assert run(spec, check=True)["status"] == "stale_implementation"
        src.write_bytes(golden.read_bytes())
        changed = copy.deepcopy(spec)
        changed["assumptions"].append("No late deliveries")
        assert run(changed, check=True)["status"] == "stale_implementation"

        invalid = copy.deepcopy(spec)
        invalid["invariants"]["int64"] = "True"
        assert run(invalid)["status"] == "unsupported"
        del invalid["invariants"]["int64"]
        invalid["fields"]["done"][2] = 1
        assert run(invalid)["status"] == "initial_violation"
        invalid = copy.deepcopy(spec)
        invalid["events"]["FillA"]["requires"] = "done > 2"
        assert run(invalid)["status"] == "unsatisfiable_assumption"
        invalid["events"]["FillA"]["requires"] = "done * done == 0"
        assert run(invalid)["status"] == "unsupported"
        invalid = copy.deepcopy(spec)
        invalid["events"]["FillA"]["set"]["done"] = "done + 9223372036854775807 - 9223372036854775806"
        assert "int64" in run(invalid)["failed"]
        unreachable = copy.deepcopy(spec)
        unreachable["fields"]["bad"] = [0, 1, 0]
        unreachable["events"]["FillA"]["when"] = "seenA == 0 or bad == 1"
        failed = run(unreachable)
        assert failed["status"] == "induction_failed" and failed["reachable_trace"] is None
        with patch.object(machine.z3.Solver, "check", return_value=machine.z3.unknown), \
             patch.object(machine.z3.Solver, "reason_unknown", return_value="timeout"):
            assert run(spec) == dict(status="unknown", reason="timeout")
        print("Induction, bounded search, range checks and stale proof guards OK")


if __name__ == "__main__":
    test()
