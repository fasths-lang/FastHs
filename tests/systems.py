"""Native wide arithmetic, binary views and scoped atomic queues."""
import json
from pathlib import Path
import random
import re
import struct
import subprocess
import sys
import tempfile
import unittest

from binary_ops import ENV, EXT, FHS, ROOT

WIDE = r'''module Main where
import Data.Int
import Data.Word
import Data.Wide
import Data.Bits

data Mixed = Small Int | Pair Bool Int128 Word128 Int
out :: Word128 -> IO ()
out x = let (h,l) = word128Words x in do
  printInt h
  printInt l

signed :: Int128 -> IO ()
signed n = out (fromIntegral n)

one :: Int -> Int -> Int -> Int -> Int -> IO ()
one h l k m i = do
  let a = word128 h l
      b = word128 k m
      x = int128 h l
      y = int128 k m
  out (a+b)
  out (a-b)
  out (a*b)
  out (quot a b)
  out (rem a b)
  signed (rem x y)
  signed (quot x y)
  signed (div x y)
  signed (mod x y)
  signed (shiftR x i)
  out (shiftL a i)
  out (shiftR a i)
  out (rotateR a i)
  signed (rotateL x i)
  out (xor (a .&. b) (complement a .|. b))
  printInt (popCount x)
  printInt (if x < y then 1 else 0)
  printInt (if a < b then 1 else 0)
  printInt (fromIntegral x)

check :: Int -> IO ()
check n = withRegion 1048576 $ do
  let x = (0x80000000000000000000000000000000 :: Int128)
      y = (340282366920938463463374607431768211455 :: Word128)
      a = word128 n (-1)
      xs = primListPoke (primListPoke (primListAlloc 2) 0 a) 1 y
      mix = if n == 0 then Small 0 else Pair True x a n
  p <- newRef n
  q <- newRef a
  writeRef q (head xs + 1)
  v <- readRef q
  print x
  print y
  print (read "18446744073709551617" :: Word128)
  print (fromIntegral (maxBound :: Word64) :: Int128)
  print (rem (minBound :: Int128) (-1))
  print (fromIntegral (18446744073709551616 :: Int128) :: Word64)
  print v
  print (primPackedAt xs 1)
  case mix of
    Pair True s u k -> do
      signed s
      out u
      printInt k
    _ -> panic "layout"
  saved <- readRef p
  printInt saved

main :: IO ()
main = do
  n <- readInt
  let go j = if j == 0 then return () else do
        h <- readInt
        l <- readInt
        k <- readInt
        m <- readInt
        i <- readInt
        one h l k m i
        go (j-1)
  if n < 0 then check n else go n
'''

CODEC = r'''module Main where
import Data.Binary
import Data.Wide
import Data.Word

row :: Int -> Writer -> Writer
row i =
  let a = fromIntegral (i * 137)
      b = fromIntegral (i * 973)
      c = fromIntegral (i * 33559911)
      d = fromIntegral (i * (-8888888888888888))
      e = word128 (i-73) (negate i)
  in putBytes "XY" . putWord128BE e . putWord128LE e . putWord64LE d . putWord64BE d .
     putWord32BE c . putWord32LE c . putWord16LE b . putWord16BE b . putWord8 a

check :: Str -> Int -> Bool
check s i =
  let a = fromIntegral (i * 137)
      b = fromIntegral (i * 973)
      c = fromIntegral (i * 33559911)
      d = fromIntegral (i * (-8888888888888888))
      e = word128 (i-73) (negate i)
  in getWord8 s 0 == Just a &&
     getWord16BE s 1 == Just b && getWord16LE s 3 == Just b &&
     getWord32LE s 5 == Just c && getWord32BE s 9 == Just c &&
     getWord64BE s 13 == Just d && getWord64LE s 21 == Just d &&
     getWord128LE s 29 == Just e && getWord128BE s 45 == Just e &&
     getBytes s 61 2 == Just "XY" && getBytes s 63 0 == Just ""

main :: IO ()
main = withRegion 16384 $ do
  mode <- readInt
  case mode of
    1 -> printInt (strLen (encode 1 (putWord16BE 1)))
    2 -> printInt (strLen (encode 3 (putWord16LE 1)))
    3 -> printInt (strLen (encodeRecords maxBound 3 row))
    4 -> printInt (strLen (encodeRecords 0 3 row))
    5 -> printInt (strLen (encodeRecords 1 (-1) row))
    6 -> printInt (strLen (encode 1 (\w -> putBytes (encode 1 (\_ -> putWord8 1 w)) w)))
    _ -> do
      let s = encodeRecords 63 256 row
          loop j = if j == 4096 then return () else do
            let i = andI j 255
            case recordAt 63 i s of
              Just r -> if check r i then loop (j+1) else panic "decode"
              _ -> panic "record"
          emit i = if i == strLen s then return () else do
            printInt (ord (strAt s i))
            emit (i+1)
      if recordCount 63 s == Just 256 && recordCount 63 "a" == Nothing &&
         recordCount 0 "" == Nothing && recordAt 63 maxBound s == Nothing &&
         recordAt 63 (-1) s == Nothing && getBytes s 1 maxBound == Nothing &&
         getWord64LE s (-1) == Nothing && getWord16BE s maxBound == Nothing &&
         getWord128BE "too short" 0 == Nothing && strLen (encodeRecords 3 0 row) == 0
        then do
          loop 0
          emit 0
        else panic "bounds"
'''

QUEUE = r'''module Main where
import Control.Concurrent.Atomic
import Control.Concurrent.SPSC

parallel :: Int -> Int -> IO ()
parallel cap n = do
  count <- newAtomicInt 0
  let produce send =
        let go i = if i == n then return () else do
              ok <- send (xorI i minBound)
              if ok then do
                _ <- fetchAdd count 1
                go (i+1)
              else go i
        in go 0
      consume receive =
        let go i = if i == n then return i else do
              v <- receive
              case v of
                Nothing -> go i
                Just x -> if x /= xorI i minBound then panic "FIFO mismatch" else do
                  _ <- fetchAdd count 1
                  go (i+1)
        in go 0
  k <- withSPSC cap produce consume
  total <- loadAcquire count
  printInt k
  printInt total

main :: IO ()
main = withRegion 65536 $ do
  n <- readInt
  if n < 0 then do
    a <- newAtomicArray 3 0
    if n == -1 then storeReleaseAt a 3 0 else do
      z <- loadAcquireAt a n
      printInt z
  else do
    q <- newSPSC n
    a <- newAtomicInt maxBound
    old <- fetchAdd a 1
    fail <- compareExchange a 0 1
    ok <- compareExchange a minBound 7
    seven <- exchange a 9
    nine <- loadRelaxed a
    storeRelaxed a 3
    storeRelease a 4
    four <- loadAcquire a
    empty <- tryRead q
    let push i = if i == n then return () else do
          success <- tryWrite q i
          if success then push (i+1) else panic "premature full"
        pop i = if i == n then return () else do
          v <- tryRead q
          if v == Just i then pop (i+1) else panic "premature empty"
    push 0
    full <- tryWrite q (-1)
    pop 0
    drained <- tryRead q
    if capacity q == n && empty == Nothing && drained == Nothing && not full &&
       old == maxBound && fail == minBound && ok == minBound &&
       seven == 7 && nine == 9 && four == 4
      then parallel n 200000
      else panic "atomic operations"
'''


def signed(n, width=64):
    return (n + (1 << (width-1))) % (1 << width) - (1 << (width-1))


def words(n):
    return [signed(n >> 64), signed(n)]


def wide_vectors():
    rng = random.Random(7479)
    limit = 1 << 128
    boundary = [0, 1, 2, 2**63, 2**64-1, 2**64, 2**127-1, 2**127, 2**127+1, limit-1]
    pairs = [(a, b) for a in boundary for b in boundary[1:] if (a, b) != (2**127, limit-1)]
    pairs += [(rng.getrandbits(128), rng.getrandbits(128) or 1) for _ in range(512)]
    # Exercise the high-limb division guard on either side of high == d.
    # Random 128-bit divisors alone rarely exercise these paths.
    for d in [1, 2, 3, (1 << 32) + 7, (1 << 63) + 1, (1 << 64) - 1]:
        for high in [d-1, d, min(d+1, (1 << 64)-1)]:
            pairs.extend(((high << 64) | low, d) for low in [0, 1, (1 << 64)-1])
    # Check exact and rounded quotient estimates for each normalization
    # width. Immediately below a multiple, truncating d can overestimate.
    for k in range(1, 65):
        for d in [(1 << (63+k)) + 1, (1 << (64+k)) - 1]:
            last = ((limit-1) // d) * d
            pairs.extend((x, d) for x in [d-1, d, last-1, last, limit-1])
        for _ in range(8):
            d = rng.getrandbits(63+k) | (1 << (63+k))
            pairs.append((rng.getrandbits(128), d))
    payload, expected = [len(pairs)], []
    for j, (a, b) in enumerate(pairs):
        i = [0, 1, 63, 64, 65, 126, 127, 128, 129, 255][j % 10]
        payload.extend([*words(a), *words(b), i])
        x, y = signed(a, 128), signed(b, 128)
        q = (abs(x) // abs(y)) * (-1 if (x < 0) != (y < 0) else 1)
        r = i % 128
        for v in (a+b, a-b, a*b, a//b, a%b, x-q*y, q, x//y, x%y, x >> i, a << i, a >> i,
                  (a >> r) | (a << (128-r)), (a << r) | (a >> (128-r)), (a & b) ^ (~a | b)):
            expected.extend(words(v))
        expected.extend([a.bit_count(), int(x < y), int(a < b), signed(x)])
    return payload, expected


class Systems(unittest.TestCase):
    def build(self, code, *flags, laws=None):
        folder = tempfile.TemporaryDirectory(prefix="FastHs systems ")
        self.addCleanup(folder.cleanup)
        src = Path(folder.name) / "Main.hs"
        src.write_text(code)
        exe = src.with_name("app" + EXT)
        if laws:
            src.with_suffix(".hs.contracts.json").write_text(json.dumps(dict(version=1, contracts=laws)))
        # The -O0 loop retains 12 calls for each of 1,807 pairs.
        limits = ["--recursion-limit=22528"] if code == WIDE else []
        proc = subprocess.run([FHS, *flags, *limits, src, "-o", exe], env=ENV, capture_output=True, timeout=90)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return exe

    def run_ints(self, exe, values):
        payload = (" ".join(map(str, values)) + "\n").encode()
        output = subprocess.check_output(exe, input=payload, timeout=25)
        return list(map(int, output.split()))

    def trap(self, exe, payload, message):
        proc = subprocess.run(exe, input=(payload + "\n").encode(), capture_output=True, timeout=10)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(message, proc.stderr)

    def test_wide(self):
        payload, expected = wide_vectors()
        for flags in [("-O0",), ("-O2",), ("-O2", "--mir-passes=all")]:
            exe = self.build(WIDE, *flags)
            result = self.run_ints(exe, payload)
            self.assertEqual(len(result), len(expected))
            for i, (x,y) in enumerate(zip(result, expected)):
                self.assertEqual(x, y, f"pair {i//33}, output {i%33}")
            self.assertEqual(self.run_ints(exe, [-2]),
                             [-2**127, 2**128-1, 2**64+1, 2**64-1, 0, 0, 2**128-2**64, 2**128-1,
                              -2**63, 0, -2, -1, -2, -2])
            self.trap(exe, "1 0 1 0 0 0", b"divide by zero")
            self.trap(exe, "1 -9223372036854775808 0 -1 -1 0", b"arithmetic overflow")
            self.trap(exe, "1 1 0 0 4 -1", b"negative shift")
        # Exercise the certified native wide helpers separately from the
        # general Read parser. The gate links rt/wide.inc with frame records.
        for flags in [("-O2",), ("-O2", "--mir-passes=all")]:
            exe = self.build(WIDE.replace('read "18446744073709551617" :: Word128',
                                          'word128 1 1'), *flags)
            self.assertEqual(self.run_ints(exe, payload), expected)

    def test_codec(self):
        exe = self.build(CODEC, "-O2", "--mir-passes=all")
        rows = bytearray()
        for i in range(256):
            a, b, c = i * 137 & 255, i * 973 & 65535, i * 33559911 & 0xffffffff
            d, e = i * -8888888888888888, ((i-73) << 64) | (-i & (2**64-1))
            rows.extend(struct.pack(">BH", a, b) + struct.pack("<HI", b, c) +
                        struct.pack(">Iq", c, d) + struct.pack("<q", d) +
                        e.to_bytes(16, "little", signed=True) + e.to_bytes(16, "big", signed=True) + b"XY")
        self.assertEqual(bytes(self.run_ints(exe, [0])), rows)
        for i, msg in enumerate([b"overflow", b"incomplete", b"invalid", b"invalid", b"invalid",
                                 b"wrong binary writer"], 1):
            self.trap(exe, str(i), msg)

    def test_contract_with_wide_intermediates(self):
        code = """module Main where
import Data.Wide
import Data.Bits
productLow :: Int -> Int -> Int
productLow x y = fromIntegral (int128 3 x * int128 9 y)
foreign export ccall "productLow" productLow :: Int -> Int -> Int
upper :: Int -> Int -> Int
upper x n = fromIntegral (shiftR (word128 x 0) (64 + andI n 63))
foreign export ccall "upper" upper :: Int -> Int -> Int
main :: IO ()
main = printInt (upper (-1) 17)
"""
        laws = [dict(entry="productLow", inputs=["x","y"], ensures="result == x * y"),
                dict(entry="upper", inputs=["x","n"], ensures="result == lshr(x,n)")]
        exe = self.build(code, "-O2", "--safe", "--require-contracts", laws=laws)
        self.assertEqual(self.run_ints(exe, []), [2**47-1])
        ir = exe.with_suffix(".ll")
        source = exe.with_name("Main.hs")
        text = ir.read_text()
        self.assertIn("mul i128", text)
        mutant = re.sub(r"(and i128 %\w+, )127", r"\g<1>255", text)
        self.assertNotEqual(mutant, text)
        for broken in (mutant, text + """
define internal i128 @bad(i128 %x) {
entry:
  %result = sdiv i128 %x, -1
  ret i128 %result
}
"""):
            ir.write_text(broken)
            proc = subprocess.run([sys.executable, "-I", "-B", ROOT / "tools/verify/driver.py",
                                   "--source", source, "--ir", ir, "--json", "--ir-only", "--"],
                                  capture_output=True, timeout=30)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            report = json.loads(proc.stdout)
            self.assertEqual(report["status"], "counterexample", report)
            self.assertFalse(report["binary_written"])

    def test_scopes(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Main.hs"
            imports = """module Main where
import Control.Concurrent.Atomic
import Control.Concurrent.SPSC
import Control.Concurrent
import Data.Binary
"""
            for body, message in [
                ("newAtomicInt 0 >> return ()", b"allocation outside"),
                ("withRegion 128 (newAtomicInt 0) >> return ()", b"escapes region"),
                ("withRegion 512 (newSPSC 1) >> return ()", b"escapes region"),
                ('withRegion 256 (return (getBytes "abcd" 0 1)) >> return ()', b"escapes region"),
                ("withRegion 512 (withSPSC 1 (\\_ -> newAtomicInt 0 >> return ()) (\\_ -> return ()))",
                 b"allocation outside"),
                ("withRegion 512 $ do\n  ref <- newRef 0\n  withSPSC 1 (\\_ -> writeRef ref 1) (\\_ -> return ())",
                 b"Ref"),
            ]:
                with self.subTest(body=body):
                    src.write_text(imports + "main :: IO ()\nmain = " + body + "\n")
                    result = subprocess.run([FHS, "-O2", "-S", "--mir-passes=all", src,
                                             "-o", src.with_suffix(".ll")], env=ENV,
                                            capture_output=True, timeout=20)
                    self.assertNotEqual(result.returncode, 0)
                    self.assertIn(message, result.stderr + result.stdout)

    def test_queue(self):
        for flags in [("-O2",), ("-O2", "--mir-passes=all")]:
            exe = self.build(QUEUE, *flags)
            ir = exe.with_suffix(".ll").read_text()
            for instruction in ("load atomic", "store atomic", "atomicrmw add",
                                "atomicrmw xchg", "cmpxchg", "acq_rel acquire", "monotonic"):
                self.assertIn(instruction, ir)
            for n in [1, 7, 256]:
                self.assertEqual(self.run_ints(exe, [n]), [200000, 400000])
            for n in [0, 2**63-1]:
                self.trap(exe, str(n), b"capacity")
            for n in [-1,-2]:
                self.trap(exe, str(n), b"invalid atomic index")


if __name__ == "__main__":
    unittest.main()
