from support import HERE, ROOT, Path, check, os, subprocess, tempfile


def test():
    check("ScopeTest", ["reactor.c"])
    with tempfile.TemporaryDirectory() as tmp:
        p = subprocess.run([ROOT / "bin/fhs", "-S", HERE / "BadRegion.hs", "-o", Path(tmp) / "bad.ll"],
                           cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                           capture_output=True, text=True, timeout=30)
        assert p.returncode and "Scope.Task" in p.stderr and "escapes region" in p.stderr, p


if __name__ == "__main__":
    test()
