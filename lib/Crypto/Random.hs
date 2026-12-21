{-# LANGUAGE CPP #-}
module Crypto.Random
  ( StdGen
  , mkStdGen
  , nextWord64
  , nextInt
  , randomBytes
  , randomRange
  , getRandomBytes
  , getRandomWord64
  ) where

import FastPrelude
import Data.Word
import Foreign.Ptr (Ptr, ptrToAddr, addrToPtr, nullPtr)
import Foreign.C.Types (CChar, CInt, CSize, CLong, CUInt)
import Foreign.C.String (withCString)
import Foreign.Marshal.Alloc (allocaBytes)

#ifdef mingw32_HOST_OS
-- Windows CNG CSPRNG (auto-linked with -lbcrypt by fhs)
foreign import ccall "BCryptGenRandom" cBCryptGenRandom :: Ptr CChar -> Ptr CChar -> CUInt -> CUInt -> IO CInt
#else
foreign import ccall "open"  cOpenUrand  :: Ptr CChar -> CInt -> IO CInt
foreign import ccall "read"  cReadUrand  :: CInt -> Ptr CChar -> CSize -> IO CLong
foreign import ccall "close" cCloseUrand :: CInt -> IO CInt
#endif

-- Fast SplitMix64 deterministic PRNG + OS CSPRNG (/dev/urandom on POSIX, BCryptGenRandom on Windows).

newtype StdGen = StdGen Int deriving (Eq, Show)

mkStdGen :: Int -> StdGen
mkStdGen = StdGen

w64 :: Int -> Int -> Int
w64 hi lo = orI (shlI hi 32) lo

nextWord64 :: StdGen -> (Word64, StdGen)
nextWord64 (StdGen s0) =
  let s1 = s0 + w64 0x9e3779b9 0x7f4a7c15
      z1 = xorI s1 (shrI s1 30) * w64 0xbf58476d 0x1ce4e5b9
      z2 = xorI z1 (shrI z1 27) * w64 0x94d049bb 0x133111eb
      z3 = xorI z2 (shrI z2 31)
  in (fromIntegral z3, StdGen s1)

nextInt :: StdGen -> (Int, StdGen)
nextInt g =
  let (w, g1) = nextWord64 g
  in (fromIntegral w, g1)

randomRange :: Int -> Int -> StdGen -> (Int, StdGen)
randomRange lo hi g
  | hi <= lo  = (lo, g)
  | otherwise =
      let (w, g1) = nextWord64 g
          spanN = hi - lo + 1
          off = uremI (fromIntegral w) spanN
      in (lo + off, g1)

randomBytes :: Int -> StdGen -> ([Word8], StdGen)
randomBytes n0 g0
  | n0 <= 0   = ([], g0)
  | otherwise = go n0 g0 []
  where
    go 0 g acc = (reverse acc, g)
    go k g acc =
      let (w, g1) = nextWord64 g
          v = fromIntegral w :: Int
          takeB 0 _ _ a = (a, 0)
          takeB r 0 _ a = (a, r)
          takeB r s x a = takeB (r - 1) (s - 1) (shrI x 8) (fromIntegral (andI x 255) : a)
          (acc1, remK) = takeB k 8 v acc
      in go remK g1 acc1

-- Read cryptographically secure raw binary bytes from OS CSPRNG.
getRandomBytes :: Int -> IO [Word8]
getRandomBytes n
  | n <= 0 = return []
  | otherwise =
#ifdef mingw32_HOST_OS
      allocaBytes n $ \buf -> do
        -- BCRYPT_USE_SYSTEM_PREFERRED_RNG = 0x00000002
        st <- cBCryptGenRandom nullPtr buf (fromIntegral n) 2
        if st /= 0 then panic "Crypto.Random.getRandomBytes: BCryptGenRandom failed"
        else do
          let base = ptrToAddr buf
              arr0 = primListAlloc n
              extract i arr =
                if i >= n then return arr
                else do
                  b <- IO (\w -> primPeekU8 (base + i) w)
                  extract (i + 1) (primListPoke arr i (fromIntegral b))
          extract 0 arr0
#else
      do
        fd <- withCString "/dev/urandom" (\p -> cOpenUrand p 0)
        if fd < 0 then panic "Crypto.Random.getRandomBytes: failed to open /dev/urandom"
        else allocaBytes n $ \buf -> do
          let base = ptrToAddr buf
              fillLoop off =
                if off >= n then return ()
                else do
                  r <- cReadUrand fd (addrToPtr (base + off)) (fromIntegral (n - off))
                  let got = fromIntegral r :: Int
                  if got <= 0 then panic "Crypto.Random.getRandomBytes: short read from /dev/urandom"
                  else fillLoop (off + got)
          fillLoop 0
          _ <- cCloseUrand fd
          let arr0 = primListAlloc n
              extract i arr =
                if i >= n then return arr
                else do
                  b <- IO (\w -> primPeekU8 (base + i) w)
                  extract (i + 1) (primListPoke arr i (fromIntegral b))
          extract 0 arr0
#endif

getRandomWord64 :: IO Word64
getRandomWord64 = do
  bs <- getRandomBytes 8
  let go [] _ acc = acc
      go (b:rs) sh acc = go rs (sh + 8) (orI acc (shlI (fromIntegral b) sh))
  return (fromIntegral (go bs 0 0))
