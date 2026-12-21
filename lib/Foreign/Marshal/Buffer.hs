-- Internal implementation shared by Foreign.Marshal.Alloc and .Array.
module Foreign.Marshal.Buffer
  ( allocAligned, zeroAligned, resizeAligned
  , byteCount, byteOffset, withTerminator
  ) where

import FastPrelude
import Foreign.Ptr

-- Check before multiplying. Negative offsets are valid for advancePtr.
byteOffset :: Int -> Int -> Int
byteOffset count stride
  | stride <= 0 = panic "invalid Storable size"
  | count > quot maxBound stride || count < quot minBound stride = panic "array size overflow"
  | otherwise = count * stride

byteCount :: Int -> Int -> Int
byteCount count stride =
  if count < 0 then panic "negative array length" else byteOffset count stride

withTerminator :: Int -> Int
withTerminator count
  | count < 0 = panic "negative array length"
  | count == maxBound = panic "array size overflow"
  | otherwise = count + 1

-- The region allocator returns an 8-aligned block. The aligned payload has
-- a one-word logical size immediately before it. Header plus padding cost
-- at most 'a' bytes. Reserve a distinct slot even for an empty buffer.
allocAligned :: Int -> Int -> IO (Ptr a)
allocAligned n alignment = do
  let a = max 8 alignment
      payload = if n == 0 then 8 else n
      total
        | n < 0 = panic "negative allocation size"
        | alignment <= 0 || andI alignment (alignment - 1) /= 0 = panic "invalid allocation alignment"
        | payload > maxBound - a = panic "allocation size overflow"
        | otherwise = payload + a
  raw <- IO (\w -> primAllocaBytes total w)
  let p = alignPtr (addrToPtr (raw + 8)) a
  IO (\w -> primPokeI64 (ptrToAddr p - 8) n w)
  return p

zeroAligned :: Int -> Int -> IO (Ptr a)
zeroAligned n alignment = do
  p <- allocAligned n alignment
  IO (\w -> primFillMem (ptrToAddr p) 0 n w)
  return p

-- As for C realloc, a non-null p must be a live allocation base from this
-- allocator. Raw external pointers, interior pointers and stale addresses
-- have no such header and are outside this API's contract.
resizeAligned :: Ptr a -> Int -> Int -> IO (Ptr b)
resizeAligned p n alignment =
  if n == 0 then return nullPtr
  else do
    np <- allocAligned n alignment
    if p == nullPtr then return ()
    else do
      old <- IO (\w -> primPeekI64 (ptrToAddr p - 8) w)
      IO (\w -> primCopyMem (ptrToAddr np) (ptrToAddr p) (min old n) w)
    return np
