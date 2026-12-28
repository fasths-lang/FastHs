-- RESP2 commands. Port 0 selects a Unix socket.
module Database.Redis
  ( Connection, connect, command, commandBytes, Reply(..), acquire, renew, release, publish, close, validEndpoint ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N
import qualified Data.Binary as B
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "fhs_redis_connect" cConnect :: CString -> Int -> Int -> IO Int
foreign import ccall "fhs_redis_command" cCommand :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_redis_close" cClose :: Int -> IO Int

newtype Connection = Redis N.Cell

validEndpoint :: Int -> Int -> Bool
validEndpoint port ms = port >= 0 && port <= 65535 && ms > 0 && ms <= 2147483647

connect :: String -> Int -> Int -> IO (Either Int Connection)
connect host port ms =
  if not (validEndpoint port ms) then return (Left (-22)) else do
    raw <- N.withText host (\addr -> cConnect addr port ms)
    N.openCell Redis raw

-- Store argv and argvlen side by side. Empty arguments have a real address.
send :: Connection -> [Str] -> Int -> Int -> IO (Either Int Str)
send (Redis c) args cap framed =
  let n = length args
  in if n < 1 || n > 65535 || not (N.validBuffer cap) then return (Left (-22)) else do
    h <- N.handle c
    table <- mallocBytes (16*n)
    let base = ptrToAddr table
        put [] _ _ = ()
        put (s:ss) i w =
          let p = unIO (N.withBytes s (\addr _ -> return addr)) w
              _ = primPokeI64 (base+8*i) p w
              _ = primPokeI64 (base+8*(n+i)) (strLen s) w
          in put ss (i+1) w
    IO (put args 0)
    N.receive cap (\buf limit -> cCommand h n base buf limit framed)

-- Compatibility API for scalar results. Nil is -61, server error is -121.
command :: Connection -> [String] -> Int -> IO (Either Int Str)
command c args cap = send c (map strFromChars args) cap 0

data Reply = Bulk Str | Status Str | IntegerReply Int | Nil | ServerError Str | Array [Reply]
  deriving (Eq)

-- The cap includes nine bytes per node plus all string payloads.
commandBytes :: Connection -> [Str] -> Int -> IO (Either Int Reply)
commandBytes c args cap = do
  result <- send c args cap 1
  return (case result of
    Left e -> Left e
    Right bytes -> decodeReply bytes)

-- Each frame holds the remaining child count and completed children in
-- reverse order. Check bounds before slicing, including the final offset.
decodeReply :: Str -> Either Int Reply
decodeReply bytes =
  let size = strLen bytes
      go i stack (Just value) = case stack of
        [] -> if i == size then Right value else Left (-71)
        (1,items):rest -> go i rest (Just (Array (reverse (value:items))))
        (n,items):rest -> go i ((n-1,value:items):rest) Nothing
      go i stack Nothing = case B.getWord64LE bytes (i+1) of
        Nothing -> Left (-71)
        Just word ->
          let n = fromIntegral word :: Int
              next = i+9
          in case strAt bytes i of
            ':' -> go next stack (Just (IntegerReply n))
            '_' -> go next stack (Just Nil)
            '*' -> if n == 0 then go next stack (Just (Array []))
                   else if n < 0 || n > quot (size-next) 9 then Left (-71)
                   else go next ((n,[]):stack) Nothing
            tag -> case B.getBytes bytes next n of
              Nothing -> Left (-71)
              Just s -> case tag of
                '$' -> go (next+n) stack (Just (Bulk s))
                '+' -> go (next+n) stack (Just (Status s))
                '-' -> go (next+n) stack (Just (ServerError s))
                _ -> Left (-71)
  in go 0 [] Nothing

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
