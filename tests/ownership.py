"""Array lifetime regression across calls, returned slices and parallel captures."""
from pathlib import Path
import re
import subprocess
import tempfile

from list_fusion import EXT, FIXTURES, compile_source


DRIVER = """
write :: [Int] -> [Int]
write xs = primListPoke xs 0 7

modified :: Int -> IO Int
modified n = withRegion 48 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 2) 2 3
      v = write (forward x)
  return (inspect x + inspect v)

partial :: Int -> IO Int
partial n = withRegion 48 $ do
  let x = primListPoke (primListAlloc 3) 0 n
  return (primPackedAt x 0)

main :: IO ()
main = do
  n <- readInt
  a <- dead n
  b <- live n
  c <- escaped n
  d <- modified n
  e <- partial n
  printInt a
  printInt b
  printInt c
  printInt d
  printInt e
"""


def function(ir, name):
    match = re.search(r"^define [^\n]*_Main_"+name+r"\(.*?^}", ir, re.M | re.S)
    if not match:
        raise AssertionError(("missing function", name))
    return match[0]


def expect_error(exe, reason):
    p = subprocess.run([exe], input="9\n", text=True, capture_output=True, timeout=10)
    if not p.returncode or p.stdout or reason not in p.stderr:
        raise AssertionError((reason, p.stdout, p.stderr, p.returncode))


def signed(n):
    return (n+2**63) % 2**64-2**63


def main():
    prefix = (FIXTURES/"ok/owned_views.hs").read_text(encoding="utf8").split("main :: IO ()")[0]
    with tempfile.TemporaryDirectory() as folder:
        exe = Path(folder)/("ownership"+EXT)
        src = Path(folder)/"Main.hs"
        src.write_text(prefix + DRIVER, encoding="utf8")
        for mode, counts in (("none", (0, 0, 0)), ("stack", (0, 0, 0)),
                             ("escape,stack", (2, 2, 1)), ("escape,stack,reuse", (1, 2, 1)),
                             ("all", (1, 2, 1))):
            flags = ["-O2", "--mir-passes="+mode]
            ir = compile_source(src, exe, flags)
            for name, count in zip(("dead", "live", "escaped", "modified", "partial"), (*counts, 0, 0)):
                body = function(ir, name)
                if body.count("alloca [3 x i64]") != count:
                    raise AssertionError(("wrong number of private arrays", mode, name, body))
            for n in (-2**63, -1000, -1, 0, 1, 2, 17, 2**63-1):
                got = subprocess.check_output([exe], input=f"{n}\n", text=True, timeout=8)
                expected = [11*n+94, 22*n+106, 11*n+(68 if n < 0 else 79), 10*n+80, n]
                if list(map(int, got.split())) != list(map(signed, expected)):
                    raise AssertionError((mode, n, expected, got))
            print(mode, "array lifetimes and returned views passed")
        flags = ["-O2", "--mir-passes=all"]
        compile_source(src, exe, [*flags, "--pool=95"])
        expect_error(exe, "region capacity exceeded")
        for case in ("owned_short", "owned_bounds"):
            fixture = FIXTURES/"rt"/(case+".hs")
            ir = compile_source(fixture, exe, flags)
            if (" = alloca [3 x i64]" in ir) != (case == "owned_bounds"):
                raise AssertionError(("incorrect allocation guard", case))
            expect_error(exe, fixture.with_suffix(".err").read_text().strip())
        fixture = FIXTURES/"ok/owned_parallel.hs"
        ir = compile_source(fixture, exe, flags)
        if "%packed_" in function(ir, "parallel"):
            raise AssertionError("promoted array across worker capture")
        for _ in range(12):
            result = subprocess.check_output([exe], text=True, timeout=8)
            if result != fixture.with_suffix(".out").read_text():
                raise AssertionError(("concurrent reader", result))
        print("pool, region, slice bounds and concurrent readers passed")


if __name__ == "__main__":
    main()
