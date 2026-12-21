-- Linux file-backed SPSC. Attach both endpoints with the same schema,
-- capacity and width. Each role has exactly one owner across processes.
module System.SharedMemory
  ( Ring, create, attach, send, receive, close, validLayout, sendPair, receivePair ) where

import qualified Foreign.Native as N
import Foreign.C.String (CString)
import Foreign.Ptr (ptrToAddr)
import Foreign.Marshal.Alloc (mallocBytes)

foreign import ccall "fhs_ring_open" cOpen :: CString -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ring_send" cSend :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ring_recv" cRecv :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ring_close" cClose :: Int -> IO Int

data Ring = Ring Int CString N.Cell

validLayout :: Int -> Int -> Bool
validLayout n width = n > 0 && n <= 16777216 && width > 0 && width <= 16777216

open :: Int -> String -> Int -> Int -> Int -> IO (Either Int Ring)
open fresh path schema n width =
  if not (validLayout n width) then return (Left (-22)) else do
    raw <- N.withText path (\p -> cOpen p schema n width fresh)
    scratch <- mallocBytes 16
    N.openCell (Ring width scratch) raw

create :: String -> Int -> Int -> Int -> IO (Either Int Ring)
create = open 1

attach :: String -> Int -> Int -> Int -> IO (Either Int Ring)
attach = open 0

send :: Ring -> Str -> IO Int
send (Ring width _ c) s =
  if strLen s /= width then return (-22) else do
    h <- N.handle c
    N.withBytes s (cSend h)

receive :: Ring -> IO (Either Int Str)
receive (Ring width _ c) = do
  h <- N.handle c
  N.receive width (cRecv h)

close :: Ring -> IO Int
close (Ring _ _ c) = N.closeCell c cClose

-- Two native Ints in little-endian order. Each endpoint borrows its own
-- scratch space, so retries on a full or empty ring allocate nothing.
sendPair :: Ring -> (Int,Int) -> IO Int
sendPair (Ring width scratch c) (a,b) =
  if width /= 16 then return (-90) else do
    let p = ptrToAddr scratch
    h <- N.handle c
    IO (primPokeI64 p a)
    IO (primPokeI64 (p+8) b)
    cSend h p 16

receivePair :: Ring -> IO (Either Int (Int,Int))
receivePair (Ring width scratch c) =
  if width /= 16 then return (Left (-90)) else do
    let p = ptrToAddr scratch
    h <- N.handle c
    n <- cRecv h p 16
    if n < 0 then return (Left n) else do
      a <- IO (primPeekI64 p)
      b <- IO (primPeekI64 (p+8))
      return (Right (a,b))
