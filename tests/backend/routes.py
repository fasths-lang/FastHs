from support import HERE, ROOT, Path, build, os, subprocess, tempfile


def test():
    with tempfile.TemporaryDirectory() as d:
        exe = Path(d) / "routes"
        for level in ("-O0", "-O2"):
            options = ["--recursion-limit=512"] if level == "-O0" else []
            build(HERE / "RouteTest.hs", exe, level=level, options=options)
            subprocess.run([exe], check=True, timeout=5)
        p = subprocess.run([ROOT / "bin/fhs", "-S", HERE / "BadHandler.hs", "-o", Path(d) / "bad.ll"],
                           cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)),
                           capture_output=True, text=True, timeout=30)
        assert p.returncode and "Bool" in p.stderr and "Int" in p.stderr, p.stderr
        print("HTTP routes and compile-time mismatch OK")


if __name__ == "__main__":
    test()
