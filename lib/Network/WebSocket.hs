-- RFC 6455 server, no negotiated extensions. Binary values are raw Str.
module Network.WebSocket
  ( Session, Message(..), upgrade, open, feed, receive, queue, flush, expired, close ) where

import Network.HTTP
import qualified Foreign.Native as N
import qualified System.Clock as C
import Data.Base64 (encodeBase64Bytes, decodeBase64Bytes)
import Data.ByteScan (validUTF8)
import qualified Data.Char as Char

data Session = WS N.Cell Int C.Clock Int Int (Ref Int) (Ref Int)
data Message = Text Str | Binary Str | Ping Str | Pong Str | Close Str deriving (Eq)
foreign import ccall "fhs_ws_digest" digest :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ws_new" new :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ws_free" free :: Int -> IO Int
foreign import ccall "fhs_ws_feed" push :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ws_read" pull :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ws_queue" enqueue :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_ws_flush" drain :: Int -> Int -> IO Int

isUpgrade s =
  let (token,rest) = break (== ',') s
      trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
  in map Char.toLower (trim token) == "upgrade" || (not (null rest) && isUpgrade (tail rest))

upgrade :: (HttpRequest -> IO Bool) -> HttpRequest -> IO (Either Int Str)
upgrade allow req = do
  let headers k = [v | (name,v) <- reqHeaders req, map Char.toLower name == k]
      single k = case headers k of [s] -> s; _ -> ""
      key = strFromChars (single "sec-websocket-key")
      valid = strLen key == 24 && (case decodeBase64Bytes key of
        Right raw -> strLen raw == 16 && encodeBase64Bytes raw == key
        _ -> False)
  if reqMethod req /= "GET" || reqVersion req /= "HTTP/1.1" || null (single "host") ||
     not (null (reqBody req)) || not (null (headers "transfer-encoding")) ||
     not (headers "content-length" == [] || headers "content-length" == ["0"]) ||
     map Char.toLower (single "upgrade") /= "websocket" || not (any isUpgrade (headers "connection")) ||
     single "sec-websocket-version" /= "13" || not valid then return (Left 400)
  else do
    accepted <- allow req
    if not accepted then return (Left 403) else do
      let input = strAppend key "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
      result <- N.receive 20 (\addr cap -> N.withBytes input (\p n -> digest p n addr cap))
      return (case result of
        Left _ -> Left 500
        Right bytes -> Right (strConcat ["HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n",
          "Connection: Upgrade\r\nSec-WebSocket-Accept: ",encodeBase64Bytes bytes,"\r\n\r\n"]))

open :: C.Clock -> Int -> Int -> Int -> Int -> Int -> IO (Either Int Session)
open clock frame msg tx idle grace = do
  (now,_) <- C.sample clock
  if idle <= 0 || grace <= 0 then return (Left (-22)) else do
    last <- newRef now
    closing <- newRef 0
    raw <- new frame msg tx
    N.openCell (\h -> WS h msg clock idle grace last closing) raw

expired :: Session -> IO Bool
expired (WS _ _ clock idle grace last closing) = do
  (now,_) <- C.sample clock
  time <- readRef last
  flag <- readRef closing
  return (now < time || now-time >= (if flag == 0 then idle else grace))

touch (WS _ _ clock _ _ last closing) op = do
  flag <- readRef closing
  if flag /= 0 then return () else do
    (now,_) <- C.sample clock
    writeRef last now
    if op == 8 then writeRef closing 1 else return ()

feed :: Session -> Str -> IO Int
feed (WS c _ _ _ _ _ _) bytes = do
  h <- N.handle c
  N.withBytes bytes (push h)

validate op s
  | op == 1 = validUTF8 s
  | op /= 8 = True
  | strLen s == 0 = True
  | strLen s < 2 = False
  | otherwise =
      let code = 256 * ord (strAt s 0) + ord (strAt s 1)
      in ((code >= 1000 && code <= 1014 && not (elem code [1004,1005,1006])) ||
          (code >= 3000 && code <= 4999)) && validUTF8 (strSlice s 2 (strLen s-2))

receive :: Session -> IO (Either Int Message)
receive ws@(WS c cap _ _ _ _ _) = do
  h <- N.handle c
  result <- N.receive (cap+1) (pull h)
  case result of
    Left err -> return (Left err)
    Right bytes -> do
      let op = ord (strAt bytes 0)
          s = strSlice bytes 1 (strLen bytes-1)
      if not (validate op s) then return (Left (-71)) else do
        touch ws op
        return (Right (case op of
          1 -> Text s
          2 -> Binary s
          8 -> Close s
          9 -> Ping s
          _ -> Pong s))

queue :: Session -> Message -> IO Int
queue ws@(WS c _ _ _ _ _ _) message = do
  h <- N.handle c
  let (op,bytes) = case message of
        Text s -> (1,s)
        Binary s -> (2,s)
        Close s -> (8,s)
        Ping s -> (9,s)
        Pong s -> (10,s)
  if not (validate op bytes) then return (-71) else do
    rc <- N.withBytes bytes (enqueue h op)
    if rc == 0 && op == 8 then touch ws op else return ()
    return rc

flush :: Session -> Int -> IO Int
flush (WS c _ _ _ _ _ _) fd = do
  h <- N.handle c
  drain h fd

close :: Session -> IO Int
close (WS c _ _ _ _ _ _) = N.closeCell c free
