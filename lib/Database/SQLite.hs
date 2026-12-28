-- File-backed WAL, synchronous FULL, foreign keys enabled. Each successful
-- execute resets the previous cursor. Positive means a row is available.
module Database.SQLite
  ( Connection, open, execute, executeNullable, Parameter(..), executeTyped
  , extendedErrcode, changes, next, column, batch, close, validBusyTimeout ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N
import qualified Database.SQL as SQL
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "fhs_sqlite_open" cOpen :: CString -> Int -> IO Int
foreign import ccall "fhs_sqlite_execute" cExecute :: Int -> CString -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_sqlite_extended_errcode" cError :: Int -> IO Int
foreign import ccall "fhs_sqlite_changes" cChanges :: Int -> IO Int
foreign import ccall "fhs_sqlite_next" cNext :: Int -> IO Int
foreign import ccall "fhs_sqlite_column" cColumn :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_sqlite_close" cClose :: Int -> IO Int

newtype Connection = DB N.Cell

validBusyTimeout :: Int -> Bool
validBusyTimeout ms = ms >= 0 && ms <= 2147483647

open :: String -> Int -> IO (Either Int Connection)
open path ms =
  if not (validBusyTimeout ms) then return (Left (-22)) else do
    raw <- N.withText path (\p -> cOpen p ms)
    N.openCell DB raw

execute :: Connection -> String -> [String] -> IO Int
execute (DB c) sql params = do
  h <- N.handle c
  N.withText sql (\s -> N.withArgs params (\n p -> cExecute h s n p 0))

executeNullable :: Connection -> String -> [Maybe String] -> IO Int
executeNullable (DB c) sql params = do
  h <- N.handle c
  N.withText sql (\s -> N.withNullableArgs params (\n p -> cExecute h s n p 0))

data Parameter = Null | Int64 Int | Text Str | Blob Str

executeTyped :: Connection -> String -> [Parameter] -> IO Int
executeTyped (DB c) sql params =
  let n = length params
  in if n > 65535 then return (-22) else do
    h <- N.handle c
    table <- mallocBytes (max 1 (24*n))
    let base = ptrToAddr table
        triple dst tag value size w =
          let _ = primPokeI64 dst tag w
              _ = primPokeI64 (dst+8) value w
          in primPokeI64 (dst+16) size w
        bytes dst tag s w =
          let addr = unIO (N.withBytes s (\p _ -> return p)) w
          in triple dst tag addr (strLen s) w
        put [] _ _ = ()
        put (x:xs) dst w =
          let _ = case x of
                Null -> triple dst 0 0 0 w
                Int64 v -> triple dst 1 v 0 w
                Text s -> bytes dst 2 s w
                Blob s -> bytes dst 3 s w
          in put xs (dst+24) w
    IO (put params base)
    N.withText sql (\s -> cExecute h s n base 1)

extendedErrcode :: Connection -> IO Int
extendedErrcode (DB c) = N.handle c >>= cError

changes :: Connection -> IO Int
changes (DB c) = N.handle c >>= cChanges

next :: Connection -> IO Int
next (DB c) = N.handle c >>= cNext

column :: Connection -> Int -> Int -> IO (Either Int Str)
column (DB c) i cap = do
  h <- N.handle c
  N.receive cap (cColumn h i)

batch :: Connection -> String -> [[String]] -> IO Int
batch db = SQL.batch (execute db) (execute db "COMMIT" [])

close :: Connection -> IO Int
close (DB c) = N.closeCell c cClose
