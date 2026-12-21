"""Exercise pre-erasure and transitive MIR restrictions at every codegen level."""
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
CC = os.environ.get("CLANG", "clang")
COMPILER = ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs")


class Safe(unittest.TestCase):
    def compile(self, body, error=None, extra=(), sibling=None):
        with tempfile.TemporaryDirectory() as d:
            src = Path(d) / "Main.hs"
            src.write_text("module Main where\n" + body)
            if sibling:
                (src.parent / "Helper.hs").write_text(sibling)
            for level in ("-O0", "-O1", "-O2"):
                out = src.with_suffix(".ll")
                out.unlink(missing_ok=True)
                cmd = [COMPILER, "--safe", level, "-S", *extra, src, "-o", out]
                run = subprocess.run(cmd, capture_output=True, timeout=30,
                                     env=dict(os.environ, FASTHS_DIR=str(ROOT)))
                if error is None:
                    self.assertEqual(run.returncode, 0, run.stderr)
                    self.assertIn("define i32 @fast_main", out.read_text())
                else:
                    self.assertEqual(run.returncode, 1, run.stderr)
                    self.assertIn(error.encode(), run.stderr)
                    self.assertFalse(out.exists())

    def test_scalar_newtype_ref(self):
        self.compile("""newtype Wrapped = Wrapped Int
main :: IO ()
main = withRegion 8 $ do
  r <- newRef (Wrapped 7)
  writeRef r (Wrapped 42)
  v <- readRef r
  case v of
    Wrapped n -> printInt n
""")

    def test_primitive_in_dependency(self):
        self.compile("import Helper\nmain = printInt (raw 1)\n", "--safe forbids primitive",
                     sibling='module Helper where\nraw :: Int -> Int\nraw = _primitive "fast.intIdentity"\n')

    def test_user_ffi(self):
        self.compile('foreign import ccall "unverified" f :: Int -> Int\nmain = printInt (f 7)\n',
                     "--safe forbids raw pointer")

    def test_transitive_unsafe(self):
        self.compile("""import Helper
main = withRegion 512 (helper 4 >>= printInt)
""", "--safe rejects fast.allocaBytes", sibling="""module Helper where
helper :: Int -> IO Int
helper n = IO (primAllocaBytes n)
""")

    def test_export_is_also_a_root(self):
        self.compile("""raw :: Int -> Int
raw _ = primZeroVal ()
foreign export ccall "qa_access" raw :: Int -> Int
main :: IO ()
main = return ()
""", "--safe rejects fast.zeroVal")

    def test_unsafe_read(self):
        self.compile("main = IO (primPeekI64 0) >>= printInt\n", "--safe rejects fast.peekI64")

    def test_world_escape(self):
        self.compile("main = printInt (primPeekI64 0 World)\n", "World")

    def test_pre_erasure(self):
        self.compile("""import Foreign.Ptr
main = printInt (ptrToAddr (nullPtr :: Ptr Int))
""", "--safe forbids raw pointer")

    def test_no_zero_fabrication(self):
        self.compile("main = printInt (primZeroVal ())\n", "--safe rejects fast.zeroVal")

    def test_driver_boundary(self):
        for arg in ("-lfoo", "x.o", "--dump-ast", "-DREDEFINE", "--repl-check", "--selftest-mircheck"):
            with self.subTest(arg=arg):
                self.compile("main = return ()\n", "--safe", [arg])

    def test_contracts_match_compiled_runtime(self):
        contracts = json.loads((ROOT / "qa/ffi/contracts.json").read_text())
        # Check both sides against Clang's lowering of the actual C definitions.
        runtime = subprocess.check_output([CC, "-O0", "-S", "-emit-llvm", ROOT / "rt/fastrt.c",
                                           "-o", "-"], text=True, timeout=40)
        with tempfile.TemporaryDirectory() as d:
            ll = Path(d) / "app.ll"
            subprocess.run([COMPILER, "--safe", "--mir-passes=regions", "-S", ROOT / "qa/profile/zero.hs", "-o", ll],
                           check=True, timeout=30, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            app = ll.read_text()
        for name, contract in contracts["symbols"].items():
            abi = contract["abi"]
            for ir, prefix in ((runtime, "define"), (app, "declare")):
                line = re.search(rf"^{prefix} [^@]*?([\w]+) @{name}\(([^)]*)\)", ir, re.M)
                self.assertIsNotNone(line, name)
                self.assertEqual(line[1], abi["return"])
                self.assertEqual([s.strip().split()[0] for s in line[2].split(",") if s], abi["args"])


if __name__ == "__main__":
    unittest.main()
