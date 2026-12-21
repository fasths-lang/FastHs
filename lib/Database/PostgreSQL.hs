-- libpq, one owner per connection. execute returns the result row count.
-- Supply connect_timeout and statement_timeout in the connection options.
module Database.PostgreSQL
  ( Connection, connect, reconnect, execute, executeNullable, batch, cell, lastError, close, validIndex ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N
import qualified Database.SQL as SQL

foreign import ccall "fhs_pg_connect" cConnect :: CString -> IO Int
foreign import ccall "fhs_pg_reset" cReset :: Int -> IO Int
foreign import ccall "fhs_pg_execute" cExecute :: Int -> CString -> Int -> Int -> IO Int
foreign import ccall "fhs_pg_commit" cCommit :: Int -> IO Int
foreign import ccall "fhs_pg_cell" cCell :: Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pg_error" cError :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pg_close" cClose :: Int -> IO Int

newtype Connection = DB N.Cell

connect :: String -> IO (Either Int Connection)
connect info = do
  raw <- N.withText info cConnect
  N.openCell DB raw

reconnect :: Connection -> IO Int
reconnect (DB c) = N.handle c >>= cReset

execute :: Connection -> String -> [String] -> IO Int
execute (DB c) sql params = do
  h <- N.handle c
  N.withText sql (\s -> N.withArgs params (cExecute h s))

executeNullable :: Connection -> String -> [Maybe String] -> IO Int
executeNullable (DB c) sql params = do
  h <- N.handle c
  N.withText sql (\s -> N.withNullableArgs params (cExecute h s))

batch :: Connection -> String -> [[String]] -> IO Int
batch db@(DB c) = SQL.batch (execute db) (N.handle c >>= cCommit)

validIndex :: Int -> Bool
validIndex i = i >= 0 && i < 2147483647

cell :: Connection -> Int -> Int -> Int -> IO (Either Int Str)
cell (DB c) row col cap =
  if not (validIndex row && validIndex col) then return (Left (-22)) else do
    h <- N.handle c
    N.receive cap (cCell h row col)

lastError :: Connection -> Int -> IO (Either Int Str)
lastError (DB c) cap = do
  h <- N.handle c
  N.receive cap (cError h)

close :: Connection -> IO Int
close (DB c) = N.closeCell c cClose
