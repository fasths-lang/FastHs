module Database.Redis.Subscription
  ( Stream, Event(..), connect, next, unsubscribe, reconnect, descriptor, close ) where
import qualified Network.Socket as S
import qualified Foreign.Native as N
import qualified Data.Binary as B

data Stream = Stream N.Cell S.Socket String Int Int Int [Str]
data Event = Subscribed Str Int | Unsubscribed Str Int | Message Str Str | Pending | Gap Int deriving (Eq)

foreign import ccall "fhs_sub_new" new :: Int -> Int -> IO Int
foreign import ccall "fhs_sub_next" receive :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_sub_free" free :: Int -> IO Int

send socket op names = do
  let bulk b = strConcat ["$",showInt (strLen b),"\r\n",b,"\r\n"]
      bytes = strConcat (["*",showInt (length names + 1),"\r\n",bulk op] ++ map bulk names)
  n <- S.trySend socket bytes
  return (if n == strLen bytes then 0 else if n < 0 then n else -5)

connect :: String -> Int -> Int -> Int -> [Str] -> IO (Either Int Stream)
connect host port ms cap names =
  if null names || length names > 1024 || cap < 64 || cap > 16777216 ||
     any (\s -> strLen s > 4096) names || sum (map strLen names) > cap
  then return (Left (-22)) else do
    result <- S.tcpConnectTimeout host port ms
    case result of
      Left e -> return (Left e)
      Right socket -> do
        sent <- send socket "SUBSCRIBE" names
        raw <- if sent /= 0 then return sent else new (S.socketFd socket) cap
        if raw <= 0 then S.sockClose socket >> return (Left raw)
        else N.openCell (\c -> Stream c socket host port ms cap names) raw

descriptor :: Stream -> IO Int
descriptor (Stream c socket _ _ _ _ _) = do
  h <- N.handle c
  return (if h <= 0 then -9 else S.socketFd socket)

next :: Stream -> IO Event
next stream@(Stream c _ _ _ _ cap _) = do
  h <- N.handle c
  result <- N.receive cap (receive h)
  case result of
    Left e -> if e == -11 then return Pending else close stream >> return (Gap e)
    Right bytes -> do
      let op = ord (strAt bytes 0)
          count = ord (strAt bytes 1)*256 + ord (strAt bytes 2)
          n = case B.getWord32LE bytes 3 of Just w -> fromIntegral w; _ -> 0
          channel = strSlice bytes 7 n
      return (case op of
        1 -> Message channel (strSlice bytes (7+n) (strLen bytes-7-n))
        2 -> Subscribed channel count
        _ -> Unsubscribed channel count)

unsubscribe :: Stream -> IO Int
unsubscribe stream@(Stream c socket _ _ _ _ _) = do
  h <- N.handle c
  if h <= 0 then return (-9) else do
    rc <- send socket "UNSUBSCRIBE" []
    if rc == 0 then return 0 else close stream >> return rc

reconnect :: Stream -> IO (Either Int Stream)
reconnect stream@(Stream _ _ host port ms cap names) = do
  _ <- close stream
  connect host port ms cap names

close :: Stream -> IO Int
close (Stream c socket _ _ _ _ _) =
  N.closeCell c (\h -> S.sockClose socket >> free h)
