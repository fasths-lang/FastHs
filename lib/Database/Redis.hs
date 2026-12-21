-- Text arguments, binary bulk replies. Port 0 selects a Unix socket.
-- Scalar RESP replies only. -61 denotes nil, -121 a server error.
module Database.Redis
  ( Connection, connect, command, acquire, renew, release, publish, close, validEndpoint ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N

foreign import ccall "fhs_redis_connect" cConnect :: CString -> Int -> Int -> IO Int
foreign import ccall "fhs_redis_command" cCommand :: Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_redis_close" cClose :: Int -> IO Int

newtype Connection = Redis N.Cell

validEndpoint :: Int -> Int -> Bool
validEndpoint port ms = port >= 0 && port <= 65535 && ms > 0 && ms <= 2147483647

connect :: String -> Int -> Int -> IO (Either Int Connection)
connect host port ms =
  if not (validEndpoint port ms) then return (Left (-22)) else do
    raw <- N.withText host (\addr -> cConnect addr port ms)
    N.openCell Redis raw

command :: Connection -> [String] -> Int -> IO (Either Int Str)
command (Redis c) args cap = do
  h <- N.handle c
  N.receive cap (\buf n -> N.withArgs args (\argc argv -> cCommand h argc argv buf n))

-- Use a fresh unique, nonempty token for each lease acquisition.
acquire :: Connection -> String -> String -> Int -> IO (Either Int Bool)
acquire c key token ms =
  if ms <= 0 || null token then return (Left (-22)) else do
    reply <- command c ["SET",key,token,"NX","PX",show ms] 16
    return (case reply of
      Left e -> if e == -61 then Right False else Left e
      Right s -> if s == "OK" then Right True else Left (-71))

owned :: Connection -> String -> String -> String -> [String] -> IO (Either Int Bool)
owned c key token op args =
  if null token then return (Left (-22)) else do
    let script = "if redis.call('GET',KEYS[1])==ARGV[1] then return " ++ op ++ " else return 0 end"
    reply <- command c (["EVAL",script,"1",key,token] ++ args) 16
    return (case reply of
      Left e -> Left e
      Right s -> if s == "1" then Right True else if s == "0" then Right False else Left (-71))

renew :: Connection -> String -> String -> Int -> IO (Either Int Bool)
renew c key token ms =
  if ms <= 0 then return (Left (-22))
  else owned c key token "redis.call('PEXPIRE',KEYS[1],ARGV[2])" [show ms]

release :: Connection -> String -> String -> IO (Either Int Bool)
release c key token = owned c key token "redis.call('DEL',KEYS[1])" []

publish :: Connection -> String -> String -> IO (Either Int Str)
publish c channel payload = command c ["PUBLISH",channel,payload] 32

close :: Connection -> IO Int
close (Redis c) = N.closeCell c cClose
