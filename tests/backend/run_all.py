"""Single local acceptance command with inherited region and stack verification."""
from support import ROOT, HERE, check, subprocess, sys, tempfile, Path


def check_adapters():
    sys.path.insert(0, str(ROOT / "tools/verify"))
    from run import SYSTEM_ADAPTERS, adapter_sources
    import adapters
    from proof import Refused
    from unittest.mock import patch

    # Exercise the verifier itself on a private copy. Keep the checkout intact.
    with tempfile.TemporaryDirectory() as directory:
        tmp = Path(directory)
        native = tmp / "native"
        native.mkdir()
        for name in SYSTEM_ADAPTERS:
            (native / name).write_bytes((ROOT / "native" / name).read_bytes())
        with patch.object(adapters, "ROOT", native):
            files = adapter_sources(native)
            assert set(adapters.prepare(files, ["-lpthread"], tmp).values()) == set(SYSTEM_ADAPTERS)
            (native / "worker.c").write_bytes(b"/* changed */")
            try:
                adapters.prepare(adapter_sources(native), ["-lpthread"], tmp)
            except Refused as error:
                assert "unreviewed Linux adapter worker.c" in str(error)
            else:
                raise AssertionError("changed adapter accepted")
    print("Changed native adapter rejected", flush=True)


if __name__ == "__main__":
    if not __debug__:
        sys.exit("Python assertions are required")
    check_adapters()
    check("BudgetTest", ["linux.c"])
    for suite in ("reactor", "scope", "pool", "websocket_test", "subscription", "routes",
                  "schema", "trace", "financial", "pg_types_test", "machine_test"):
        print("Running", suite, flush=True)
        subprocess.run([sys.executable, "-B", HERE / (suite + ".py")], cwd=ROOT, check=True,
                       timeout=600)
    print("All local backend checks passed")
