"""Compare raw byte APIs and wide words with independent Python implementations."""
from hashlib import sha224, sha256
import os
from pathlib import Path
import platform
import random
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]
import native_image
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))

BYTES = r'''module Main where
import Crypto.Hash.SHA256
import Data.Hex (encodeHex)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils
import Foreign.Ptr

asWords :: Str -> [Word8]
asWords s =
  let go i b = if i == strLen s then b
               else go (i+1) (primListPoke b i (fromIntegral (ord (strAt s i))))
  in go 0 (primListAlloc (strLen s))

emit :: Str -> IO ()
emit s = putStrLn (encodeHex (asWords s))

one :: Int -> Int -> IO ()
one n k = withRegion (512 * 1024) $ do
  let fill i b = if i == n then b
                 else fill (i+1) (primStrPoke b i (chr (andI (i*137 + n) 255)))
      raw = fill 0 (primStrAlloc n)
      front = strSlice raw 0 k
      back = strSlice raw k (n-k)
      chunks = primListPoke (primListPoke (primListAlloc 2) 0 back) 1 front
      ws = asWords raw
  emit (sha256Str raw)
  emit (sha224Str raw)
  emit (sha256Chunks [front, "", back])
  emit (sha224Chunks (reverse chunks))
  emit (sha256Chunks ("prefix" : reverse chunks))
  putStrLn (encodeHex (sha256Bytes ws))
  putStrLn (encodeHex (sha224Bytes (reverse ws)))
  putStrLn (encodeHex (sha256Bytes (255 : ws)))
  allocaBytes (n+2) $ \p -> do
    fillBytes p 170 (n+2)
    copyStrToPtr (plusPtr p 1) n raw
    snapshot <- copyPtrToStr p (n+2)
    fillBytes p 0 (n+2)
    emit (sha256Str snapshot)

main :: IO ()
main = withRegion 1048576 $ do
  args <- getArgs
  case args of
    ("overflow":_) -> allocaBytes 1 (\p -> copyStrToPtr p 1 "ab")
    ("negative":_) -> copyStrToPtr nullPtr (-1) ""
    ("null":_) -> copyStrToPtr nullPtr 3 "abc"
    ("length":_) -> do
      s <- copyPtrToStr nullPtr (-1)
      printInt (strLen s)
    ("invalid":_) -> do
      s <- copyPtrToStr nullPtr 1
      printInt (strLen s)
    _ -> do
      copyStrToPtr nullPtr 0 ""
      empty <- copyPtrToStr nullPtr 0
      emit (sha256Chunks [])
      emit (sha224Str empty)
      putStrLn (sha256Hex "你好🌍")
      -- Cumulative copies exceed the outer budget by several times.
      let stress i
            | i == 16384 = return ()
            | otherwise = do
                valid <- withRegion 256 $ allocaBytes 64 $ \buf -> do
                  let digest = sha256Str "bounded scratch"
                  copyStrToPtr buf 64 digest
                  saved <- copyPtrToStr buf 32
                  return (strEq digest saved)
                if valid then stress (i+1) else panic "copy mismatch"
      stress 0
      let loop = do
            n <- readInt
            if n < 0 then return ()
            else do
              k <- readInt
              one n k
              loop
      loop
'''

WORDS = r'''module Main where
import Data.Word.Wide
high :: Int -> Int -> Int
high x y = mulHigh64 x y
foreign export ccall "high" high :: Int -> Int -> Int
main :: IO ()
main = do
  n <- readInt
  let go i = if i == n then return () else do
        a <- readInt
        b <- readInt
        let (u, ul) = mul64 a b
            (s, sl) = mulSigned64 a b
        printInt u
        printInt ul
        printInt s
        printInt sl
        go (i+1)
  go 0
'''


def hash_vectors():
    expected = [sha256(b""), sha224(b""), sha256("你好🌍".encode())]
    data = []
    for n in [0, 1, 7, 8, 9, 55, 56, 57, 63, 64, 65, 119, 120, 127, 128, 129, 255, 256, 8193]:
        raw = bytes((i*137+n) & 255 for i in range(n))
        for k in sorted({0, n//2, n, min(n, 1), min(n, 63), min(n, 64)}):
            data.append(f"{n} {k}\n")
            expected.extend([sha256(raw), sha224(raw), sha256(raw), sha224(raw),
                             sha256(b"prefix"+raw), sha256(raw), sha224(raw[::-1]),
                             sha256(b"\xff"+raw), sha256(b"\xaa"+raw+b"\xaa")])
    expected = [digest.hexdigest() for digest in expected]
    payload = ("".join(data) + "-1\n").encode()
    return payload, expected


def scalar_command(ir, output):
    kind = native_image.host(platform.system(), platform.machine())
    return [ENV.get("CLANG", "clang"), "-O2", "-Wno-override-module",
            "-fno-stack-protector", "-fno-builtin", "-ffunction-sections",
            "-fdata-sections", *native_image.LINK[kind], "-DFASTHS_SHA2_SCALAR",
            ir, ROOT / "rt/fastrt.c", "-o", output]


class BinaryOps(unittest.TestCase):
    def test_scalar_command_matches_native_gate(self):
        from unittest.mock import patch
        import resources
        from proof import Refused

        for system, machine in (("Linux", "x86_64"), ("Darwin", "arm64"), ("Darwin", "x86_64")):
            with self.subTest(system=system, machine=machine), \
                    patch.object(platform, "system", return_value=system), \
                    patch.object(platform, "machine", return_value=machine):
                command = scalar_command("app.ll", "scalar")
                parsed = resources.settings(command, "app.ll", closed=False)
                self.assertEqual(parsed[6], ["-DFASTHS_SHA2_SCALAR"])
                if system == "Darwin":
                    self.assertIn("-Wl,-stack_size,0x10000000", command)
                    broken = command.copy()
                    broken[broken.index("-Wl,-dead_strip")] = "-Wl,--gc-sections"
                    with self.assertRaises(Refused):
                        resources.settings(broken, "app.ll", closed=False)

    def build(self, source, *flags):
        tmp = tempfile.TemporaryDirectory(prefix="FastHs binary ops ")
        self.addCleanup(tmp.cleanup)
        src = Path(tmp.name) / "Main.hs"
        src.write_text(source, encoding="utf-8")
        exe = src.with_name("app" + EXT)
        subprocess.run([FHS, *flags, src, "-o", exe], check=True, timeout=60, env=ENV)
        return src, exe

    def test_buffered_lines(self):
        _, exe = self.build("""module Main where
import qualified System.IO as H

consume :: H.Handle -> IO ()
consume h = do
  done <- H.hIsEOF h
  if done then return () else do
    _ <- H.hLookAhead h
    _ <- H.hIsEOF h
    line <- H.hGetLineStr h
    putStrLn line
    consume h

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [path] -> do
      h <- H.openFile (strToChars path) H.ReadMode
      consume h
      H.hClose h
    _ -> exitWith 2
""", "-O2")
        path = exe.with_name("input")
        # Split CRLF across the 64 KiB refill and include empty lines,
        # every short SIMD tail, embedded NUL and unterminated final data.
        rows = [b"a" * 65535, b"", *(b"b" * i for i in range(33)),
                b"c" * 65536, b"before\x00after", b"end"]
        path.write_bytes(b"\r\n".join(rows))
        out = subprocess.check_output([exe, path], timeout=20)
        self.assertEqual(out, b"\n".join(rows) + b"\n")

    def test_hash_and_copy(self):
        src, exe = self.build(BYTES, "-O2", "--mir-passes=all")
        payload, expected = hash_vectors()

        def compare(program):
            result = subprocess.check_output([program], input=payload, timeout=30)
            self.assertEqual(result.decode().splitlines(), expected)

        compare(exe)
        for option in ["overflow", "negative", "null", "invalid", "length"]:
            proc = subprocess.run([exe, option], capture_output=True, timeout=10)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn(b"insufficient capacity" if option in ("overflow", "negative")
                          else b"invalid FFI memory range", proc.stderr)
        if sys.platform.startswith("linux") or sys.platform == "darwin":
            # Reverify and link the same IR against the portable implementation.
            ir = exe.with_suffix(".ll")
            scalar = exe.with_name("scalar")
            subprocess.run([sys.executable, "-I", "-B", ROOT / "tools/verify/driver.py",
                            "--source", src, "--ir", ir, "--", *scalar_command(ir, scalar)],
                           check=True, timeout=60)
            compare(scalar)

    def test_region_and_list_type_checks(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Main.hs"
            for program, message in [
                ('import Crypto.Hash.SHA256\nmain = printInt (strLen (sha256Str "abc"))',
                 b"allocation outside"),
                ('import Crypto.Hash.SHA256\nmain = do\n  s <- withRegion 256 (return (sha224Chunks []))\n  putStrLn s',
                 b"escapes region"),
                ('import Foreign.Marshal.Utils\nimport Foreign.Ptr\nmain = do\n'
                 '  s <- withRegion 256 (copyPtrToStr nullPtr 0)\n  putStrLn s', b"escapes region"),
                ('bad :: Int -> [Int] -> Str\nbad = _primitive "fast.sha2Chunks"\n'
                 'main = withRegion 256 (putStrLn (bad 256 [42]))', b"fast.sha2Chunks"),
            ]:
                with self.subTest(program=program):
                    src.write_text("module Main where\n" + program + "\n")
                    proc = subprocess.run([FHS, "-O2", "-S", src, "-o", src.with_suffix(".ll")],
                                          capture_output=True, env=ENV, timeout=30)
                    self.assertNotEqual(proc.returncode, 0)
                    self.assertIn(message, proc.stderr)

    def test_wide(self):
        # The safe subset admits wide multiplication, but excludes stdin.
        safe = WORDS.split("main ::")[0] + "main = printInt (high (-1) (-1))\n"
        _, example = self.build(safe, "-O2", "--safe")
        self.assertEqual(subprocess.check_output([example]).strip(), b"-2")
        _, exe = self.build(WORDS, "-O2")
        mask = (1 << 64) - 1
        edges = [0, 1, -1, -(1 << 63), (1 << 63)-1, 1 << 32, (1 << 32)-1]
        rng = random.Random(73)
        cases = [(a, b) for a in edges for b in edges]
        cases.extend((rng.randrange(-2**63, 2**63), rng.randrange(-2**63, 2**63))
                     for _ in range(4096))
        data = str(len(cases)) + "\n" + "".join(f"{a} {b}\n" for a, b in cases)
        out = subprocess.check_output([exe], input=data.encode(), timeout=30)
        words = [int(x) & mask for x in out.split()]
        self.assertEqual(len(words), 4 * len(cases))
        for i, (a, b) in enumerate(cases):
            u = (a & mask) * (b & mask)
            s = a * b
            self.assertEqual(words[i*4:i*4+4], [u >> 64, u & mask, (s >> 64) & mask, s & mask],
                             (a, b))


if __name__ == "__main__":
    unittest.main()
