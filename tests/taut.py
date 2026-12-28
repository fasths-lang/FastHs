"""Exercise Turner's instances with runtime inputs and a separate pure resource entry."""
import json
import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
EXAMPLE = ROOT / "tests/ok/taut.hs"
INSTANCES = EXAMPLE.read_text().split("excluded ::")[0]
TABLES = """
digit :: Bool -> Int
digit p = if p then 1 else 0

cell :: Int -> Int -> Bool
cell m i = andI m (shlI 1 i) /= 0

one :: Int -> Bool -> Bool
one m p = cell m (digit p)

two :: Int -> Bool -> Bool -> Bool
two m p q = cell m (2 * digit p + digit q)

three :: Int -> Bool -> Bool -> Bool -> Bool
three m p q r = cell m (4 * digit p + 2 * digit q + digit r)

check3 :: Int -> Int
check3 m = if taut (three m) then 1 else 0
"""
DRIVER = """
main :: IO ()
main = do
  n <- readInt
  m <- readInt
  let ok = case n of
             0 -> taut (cell m 0)
             1 -> taut (one m)
             2 -> taut (two m)
             _ -> check3 m == 1
  printInt (if ok then 1 else 0)
"""
KERNEL = """
foreign export ccall "check3" check3 :: Int -> Int
main :: IO ()
main = return ()
"""


def check_tables(binary):
    for n in range(4):
        full = (1 << (1 << n)) - 1
        for m in [*range(full + 1), full + 1, -1]:
            result = subprocess.check_output([binary], input=f"{n}\n{m}\n".encode(), timeout=5)
            expected = int((m & full) == full)
            if result.strip() != str(expected).encode():
                raise AssertionError((n, m, result, expected))


def test(tmp):
    binary = tmp / ("tables" + EXT)
    source = tmp / "Main.hs"
    source.write_text(INSTANCES + TABLES + DRIVER)
    subprocess.run([FHS, "-O2", source, "-o", binary], env=ENV, check=True)
    check_tables(binary)
    source.write_text(INSTANCES + TABLES + KERNEL)
    report = json.loads(subprocess.check_output([
        FHS, "-O2", "--safe", "--bounded", "--no-alloc", "--max-stack=4096",
        "--max-region=0", "--resource-entry=check3", "--json", source, "-o", binary
    ], env=ENV))
    entry = report["resources"]["entries"]["check3"]
    if not (report["status"] == report["native_stack"]["status"] == "proven"
            and entry["no_alloc"] and entry["region_bytes"] == 0 and entry["stack"]["bytes"] <= 4096):
        raise AssertionError(report)
    print("278 truth tables and high bits passed. check3 stack bytes", entry["stack"]["bytes"])


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        test(Path(directory))
