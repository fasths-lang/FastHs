-- Built by bench/binary_ops.py. OldSHA is the SHA256 library at the baseline.
module Main where

import FastPrelude
import Crypto.Hash.SHA256
import Data.Word (Word8)
import Data.Word.Wide
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils
import Foreign.Ptr
import qualified OldSHA

foreign import ccall "sample_ns" sampleNs :: IO Int
foreign import ccall "observe_buffer" observeBuffer :: Int -> Int -> IO Int

-- A portable schoolbook multiply using two unsigned 32-bit limbs.
limbs :: Int -> Int -> (Int, Int)
limbs x y =
  let x0 = andI x 4294967295
      y0 = andI y 4294967295
      x1 = shrI x 32
      y1 = shrI y 32
      a = x1 * y0 + shrI (x0 * y0) 32
      b = x0 * y1 + andI a 4294967295
  in (x1 * y1 + shrI a 32 + shrI b 32, x * y)

productLoop :: (Int -> Int -> (Int, Int)) -> Int -> Int -> Int
productLoop multiply n acc =
  if n == 0 then acc
  else let (hi, lo) = multiply acc (6364136223846793005 + n)
       in productLoop multiply (n - 1) (xorI hi lo)

pokeLoop :: Ptr Int -> Str -> IO ()
pokeLoop p s =
  let go i = if i == strLen s then return () else do
        IO (\w -> primPokeI8 (ptrToAddr p + i) (ord (strAt s i)) w)
        go (i + 1)
  in go 0

timeBytes :: Int -> (Int -> IO Int) -> IO Int
timeBytes n run =
  let go i acc =
        if i == n then return acc else do
          v <- withRegion 32768 (run (andI i 15))
          go (i + 1) (acc * 33 + v)
  in go 0 0

digestHead :: [Word8] -> Int
digestHead xs = fromIntegral (primPackedAt xs 0)

main :: IO ()
main = withRegion 65536 $ do
  choice <- readInt
  n <- readInt
  let fill i b = if i == 208 then b
                 else fill (i + 1) (primStrPoke b i (chr (andI (i * 137 + 19) 255)))
      raw = fill 0 (primStrAlloc 208)
      pack i b = if i == 208 then b
                 else pack (i + 1) (primListPoke b i (fromIntegral (ord (strAt raw i))))
      bytes = pack 0 (primListAlloc 208)
      chunks i = [strSlice raw i 17, strSlice raw (i + 17) 48, strSlice raw (i + 65) 127]
  allocaBytes 192 $ \p -> do
    before <- sampleNs
    checksum <- case choice of
      0 -> timeBytes n (\i -> return (digestHead (OldSHA.sha256Bytes (primListSlice bytes i 192))))
      1 -> timeBytes n (\i -> return (digestHead (sha256Bytes (primListSlice bytes i 192))))
      2 -> timeBytes n (\i -> return (ord (strAt (sha256Str (strSlice raw i 192)) 0)))
      3 -> timeBytes n (\i -> return (ord (strAt (sha256Chunks (chunks i)) 0)))
      4 -> timeBytes n (\i -> pokeLoop p (strSlice raw i 192) >> observeBuffer (ptrToAddr p) i)
      5 -> timeBytes n (\i -> copyStrToPtr p 192 (strSlice raw i 192) >> observeBuffer (ptrToAddr p) i)
      6 -> return (productLoop limbs n 7919)
      _ -> return (productLoop mul64 n 7919)
    after <- sampleNs
    printInt (after - before)
    printInt checksum
