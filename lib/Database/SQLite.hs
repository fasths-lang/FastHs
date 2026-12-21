-- File-backed WAL, synchronous FULL, foreign keys enabled. Each successful
-- execute resets the previous cursor. Positive means a row is available.
module Database.SQLite
  ( Connection, open, execute, next, column, batch, close, validBusyTimeout ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N
import qualified Database.SQL as SQL

foreign import ccall "fhs_sqlite_open" cOpen :: CString -> Int -> IO Int
foreign import ccall "fhs_sqlite_execute" cExecute :: Int -> CString -> Int -> Int -> IO Int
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
  N.withText sql (\s -> N.withArgs params (cExecute h s))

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
