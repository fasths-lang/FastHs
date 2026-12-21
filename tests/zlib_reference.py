"""Cross-check both DEFLATE directions, block boundaries and bounded stack use."""
import gzip
import os
from pathlib import Path
import random
import subprocess
import tempfile
import zlib

ROOT = Path(__file__).resolve().parents[1]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT/"bin"/("fhs"+EXT))).resolve()
DRIVER = r'''module Main where
import qualified Codec.Compression.Zlib as Z
import qualified Data.Digest.CRC32 as C
import qualified System.IO as IO
import qualified Data.Vector as V

main :: IO ()
main = withRegion 536870912 $ do
  args <- getArgs
  s <- IO.hGetContentsStr IO.stdin
  let bs = V.toList (V.generate (strLen s) (\i -> fromIntegral (ord (strAt s i))))
      mode = head args
      result = if strEq mode "cz" then Right (Z.compressZlib bs)
               else if strEq mode "cl" then Right (Z.compressZlib (255:bs))
               else if strEq mode "cg" then Right (Z.compressGzip bs)
               else if strEq mode "cr" then Right (Z.deflate (reverse bs))
               else if strEq mode "z" then Z.decompressZlib bs
               else if strEq mode "g" then Z.decompressGzip bs else Z.inflate bs
  if strEq mode "adler" then print (fromIntegral (C.adler32Update 4293984240 (reverse bs)) :: Int)
  else case result of
    Left err -> panic (strFromChars err)
    Right raw -> do
      let v = V.fromList raw
          n = V.length v
          go i b = if i == n then b
                   else go (i+1) (primStrPoke b i (chr (fromIntegral (v V.! i))))
      if n == 0 then return () else putStr (go 0 (primStrAlloc n))
'''


def cases():
    yield "z", zlib.compress(b""), b""
    for n in (1024, 65536, 1048576):
        payload = random.Random(231).randbytes(n)
        for raw in (b"ABCD"*(n//4), payload, payload.translate(bytes(i % 4 for i in range(256)))):
            yield "z", zlib.compress(raw, 6), raw
    for n in (65534, 65535, 65536):
        raw = random.Random(n).randbytes(n)
        yield "z", zlib.compress(raw, 0), raw
    # More blocks than the call depth budget, including byte-aligned empty blocks.
    yield "raw", b"\x00\x00\x00\xff\xff"*5000 + b"\x01\x01\x00\xfe\xff!", b"!"
    repeat = b"A" * (1024*1024)
    encoder = zlib.compressobj(6, zlib.DEFLATED, -15, 8, zlib.Z_FIXED)
    yield "raw", encoder.compress(repeat)+encoder.flush(), repeat
    # The second block references bytes before a byte-aligned sync marker.
    # Its payload cannot shrink this far using literals alone.
    window = random.Random(449).randbytes(16384)
    encoder = zlib.compressobj(6, zlib.DEFLATED, -15)
    first = encoder.compress(window) + encoder.flush(zlib.Z_SYNC_FLUSH)
    second = encoder.compress(window) + encoder.flush()
    if len(second) >= 512 or zlib.decompress(first+second, -15) != window*2:
        raise AssertionError("missing cross-block back-reference in fixture")
    yield "raw", first+second, window*2
    yield "g", gzip.compress(repeat, mtime=0), repeat
    for mode, stream, offsets in (("z", zlib.compress(window), [-1]),
                                  ("g", gzip.compress(window, mtime=0), [-8, -1])):
        for off in offsets:
            damaged = bytearray(stream)
            damaged[off] ^= 1
            yield mode, bytes(damaged), None
    yield "raw", b"\x01\x02\x00\xfd\xff!", None
    yield "raw", b"\x01\x01\x00\xff\xff!", None
    yield "z", zlib.compress(b"truncated")[:-1], None
    yield "g", gzip.compress(b"truncated", mtime=0)[:-3], None


def compression_cases():
    rng = random.Random(7919)
    for n in (0, 1, 4095, 4096, 4097, 65534, 65535, 65536, 131070, 131071):
        yield rng.randbytes(n)
    # Cross length codes and the short residual that precedes full 258-byte matches.
    for period in (1, 2, 3, 4, 5, 7, 10, 32, 257, 511, 1024):
        prefix = rng.randbytes(period)
        for rem in (0, 1, 2, 3, 257):
            n = period + 35*258 + rem
            yield (prefix * (1+n//period))[:n]
    for k in (2, 3, 4, 7, 8, 9, 15, 16, 31, 32, 63, 64, 65):
        alphabet = rng.sample(range(256), k)
        yield bytes(rng.choices(alphabet, k=32769))
    # The candidate period matches the entire prefix, but not the final byte.
    yield b"\x00\xff"*8192 + b"\x80"
    yield b"abcd" * 32768
    yield rng.randbytes(65536).translate(bytes(i % 4 for i in range(256)))


def check_compression(exe):
    count = 0
    for raw in compression_cases():
        for mode, wbits in (("z", 15), ("g", 31), ("r", -15), ("l", 15)):
            expected = {"r": raw[::-1], "l": b"\xff"+raw}.get(mode, raw)
            p = subprocess.run([exe, "c"+mode], input=raw, capture_output=True, timeout=15)
            if p.returncode:
                raise AssertionError((mode, len(raw), p.returncode, p.stderr[:150]))
            dec = zlib.decompressobj(wbits)
            if dec.decompress(p.stdout)+dec.flush() != expected or not dec.eof or dec.unused_data:
                raise AssertionError(("external decode", mode, len(raw)))
            local = subprocess.run([exe, "z" if mode == "l" else mode],
                                   input=p.stdout, capture_output=True, timeout=15)
            if local.returncode or local.stdout != expected:
                raise AssertionError(("local decode", mode, len(raw), local.stderr[:150]))
            if mode == "r":
                n = len(raw)
                limit = n + 5*max(1, (n+65534)//65535)
                if raw == b"abcd"*32768:
                    limit = n//200
                elif n == 65536 and len(set(raw)) == 4:
                    limit = n*3//10
                if len(p.stdout) > limit:
                    raise AssertionError(("encoded size", n, len(p.stdout), limit))
            count += 1
    return count


def check_adler(exe):
    for n in (0, 1, 8191, 8192, 8193, 16383, 16384, 16385, 1048576):
        for bs in (b"\xff"*n, random.Random(n).randbytes(n)):
            data = subprocess.check_output([exe, "adler"], input=bs, timeout=15)
            if int(data) != zlib.adler32(bs[::-1], 0xfff0fff0):
                raise AssertionError(("adler chunk", n))


def main():
    with tempfile.TemporaryDirectory() as name:
        tmp = Path(name)
        src = tmp/"Inflate.hs"
        src.write_text(DRIVER, encoding="utf-8")
        exe = tmp/("inflate"+EXT)
        subprocess.run([FHS, "-O2", "--recursion-limit=4096", src, "-o", exe],
                       env=dict(os.environ, FASTHS_DIR=str(ROOT)), cwd=tmp, check=True)
        for i, (mode, data, expected) in enumerate(cases(), 1):
            p = subprocess.run([exe, mode], input=data, capture_output=True, timeout=15)
            if expected is None:
                ok = p.returncode == 1 and not p.stdout and (b"Zlib:" in p.stderr or b"Gzip:" in p.stderr)
            else:
                ok = p.returncode == 0 and p.stdout == expected
            if not ok:
                raise AssertionError((i, mode, len(data), p.returncode, len(p.stdout), p.stderr[:150]))
        print(f"inflate: {i} reference and boundary cases passed")
        print(f"deflate: {check_compression(exe)} local and external round trips passed")
        check_adler(exe)
        print("Adler-32: 18 chunk boundary and reversed input cases passed")


if __name__ == "__main__":
    main()
