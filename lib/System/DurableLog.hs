-- Single-writer append log. open validates the whole file. Repair removes
-- only a short final header/body, never a bad checksum or sequence gap.
module System.DurableLog
  ( Log, Recovery(..), open, append, next, rewind, count, close, validSize ) where

import qualified Foreign.Native as N
import Foreign.C.String (CString)

foreign import ccall "fhs_log_open" cOpen :: CString -> Int -> IO Int
foreign import ccall "fhs_log_append" cAppend :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_log_next" cNext :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_log_count" cCount :: Int -> IO Int
foreign import ccall "fhs_log_rewind" cRewind :: Int -> IO Int
foreign import ccall "fhs_log_close" cClose :: Int -> IO Int

data Recovery = Strict | RepairTornTail
newtype Log = Log N.Cell

open :: String -> Recovery -> IO (Either Int Log)
open path mode = do
  let repair = case mode of { Strict -> 0; RepairTornTail -> 1 }
  raw <- N.withText path (\p -> cOpen p repair)
  N.openCell Log raw

validSize :: Int -> Bool
validSize n = n > 0 && n <= 16777216

-- Returns a one-based sequence after fdatasync. On write failure the
-- handle is fenced, and a fresh open must establish the durable prefix.
append :: Log -> Str -> IO Int
append (Log c) s =
  if not (validSize (strLen s)) then return (-22) else do
    h <- N.handle c
    N.withBytes s (cAppend h)

-- Right empty denotes EOF. A short buffer leaves the cursor unchanged.
next :: Log -> Int -> IO (Either Int Str)
next (Log c) cap = do
  h <- N.handle c
  N.receive cap (cNext h)

rewind :: Log -> IO Int
rewind (Log c) = N.handle c >>= cRewind

count :: Log -> IO Int
count (Log c) = N.handle c >>= cCount

close :: Log -> IO Int
close (Log c) = N.closeCell c cClose
