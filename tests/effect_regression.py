"""End-to-end row checking, native actions, and byte-for-byte zero-cost regression."""
import os
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))

CLOCK = """module Main where
import qualified System.Time as T

main :: Effect [Clock, Console] ()
main = withRegion 65536 $ do
  before <- T.getMonotonicNs
  now <- T.getTime
  after <- T.getMonotonicNs
  printInt (if before > 0 && after >= before && now > 0 then 1 else 0)
"""
WORKER = """module Worker (apply, announce) where
apply :: (a -> Effect e b) -> a -> Effect e b
apply f x = f x
announce task = printInt 10 >> task
"""
CALLER = """module Main where
import Worker

main :: Effect [Console, FileSystem] ()
main = withRegion 65536 $ do
  exists <- announce (apply fileExists ("Worker.hs" :: Str))
  if exists then printInt 20 else printInt 0
"""


def run(directory, *args, stdin=b"", error=None):
    p = subprocess.run(args, cwd=directory, capture_output=True, env=ENV, input=stdin, timeout=60)
    if error:
        if p.returncode != 1 or error not in p.stderr:
            raise AssertionError((args, p.returncode, p.stderr))
    elif p.returncode:
        raise AssertionError((args, p.returncode, p.stderr))
    return p.stdout.replace(b"\r\n", b"\n")


def main():
    with tempfile.TemporaryDirectory(prefix="fhs-row-native-") as d:
        folder = Path(d)
        src = folder / "Main.hs"
        exe = folder / ("probe" + EXT)
        ll = folder / "probe.ll"

        def native(source, flags, cases):
            src.write_text(source, encoding="utf-8")
            exe.unlink(missing_ok=True)
            run(folder, FHS, *flags, src.name, "-o", exe)
            for args, data, expected in cases:
                got = run(folder, exe, *args, stdin=data)
                if got != expected:
                    raise AssertionError((flags, args, data, got, expected))

        (folder / "Worker.hs").write_text(WORKER)
        (folder / "hello.txt").write_bytes(b"Hello, FastHs!")
        src.write_text(CALLER.replace("Console, FileSystem", "Console"))
        for flags in (("--repl-check",), ("-O2", "-S", "-o", ll)):
            run(folder, FHS, *flags, src.name, error=b"effect mismatch")
            if ll.exists():
                raise AssertionError("published IR despite an omitted cross-module effect")

        typed = (ROOT / "tools/z3_verify/EffectAudit.hs").read_text()
        legacy, count = re.subn(r"Effect (?:\[[^]]*\]|e)", "IO", typed)
        if count != 6 or "Effect " in legacy:
            raise AssertionError("invalid erasure fixture")
        example = (ROOT / "examples/effects/PrintFile.hs").read_text()
        traversal = (ROOT / "tools/z3_verify/EffectMap.hs").read_text()
        for opt in ("-O0", "-O1", "-O2"):
            observed = []
            for program in (typed, legacy):
                src.write_text(program)
                ll.unlink(missing_ok=True)
                mir = run(folder, FHS, opt, "-S", "--dump-mir", src.name, "-o", ll)
                if not mir.strip() or b"define i32 @fast_main" not in ll.read_bytes():
                    raise AssertionError("missing MIR or LLVM")
                observed.append((mir, ll.read_bytes()))
                native(program, [opt], [([], b"5\n", b"8\n9\n"), ([], b"-1\n", b"0\n1\n")])
            if observed[0] != observed[1]:
                raise AssertionError(f"Effect added code or changed optimization at {opt}")
            if opt != "-O1":
                # Large traversal, empty input and failure at the third
                # element. The fourth callback must not run.
                native(traversal, [opt], [([], b"", b"2\n50001\n50000\n0\n1\n2\n3\n42\n")])
                native(CALLER, [opt], [([], b"", b"10\n20\n")])
                native(CLOCK, [opt], [([], b"", b"1\n")])
                native(example, [opt], [([], b"", b"Usage: print-file FILE\n"),
                                        (["hello.txt"], b"", b"Reading file\nHello, FastHs!\n")])
    print("Native effects, module boundaries, and identical MIR/LLVM at -O0, -O1 and -O2 passed.")


if __name__ == "__main__":
    main()
