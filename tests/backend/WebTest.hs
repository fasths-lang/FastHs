module WebTest where
import qualified Network.WebSocket as W
import qualified Network.HTTP as H
import qualified System.Clock as C
import qualified Foreign.Native as N

foreign import ccall "fhs_socket_io" transfer :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_socket_poll" poll :: Int -> Int -> Int -> IO Int

ok True = return ()
ok False = exitWith 1
must (Right a) = return a
must (Left e) = printInt e >> exitWith 2
readChunk fd n = do
  ready <- poll fd 0 2000
  if ready /= 1 then exitWith 3 else N.receive n (transfer fd 0) >>= must

header fd input = if strLen input > 8192 then exitWith 4 else do
  b <- readChunk fd 1
  let dataIn = strAppend input b
      n = strLen dataIn
  if strLen b == 0 then exitWith 5 else
    if n >= 4 && strSlice dataIn (n-4) 4 == "\r\n\r\n" then return dataIn else header fd dataIn

turn fd ws = do
  message <- W.receive ws
  case message of
    Left e -> if e == -115 then return False else if e /= -11 then printInt e >> exitWith 6 else do
      bytes <- readChunk fd 128
      rc <- W.feed ws bytes
      ok (rc == 0 && strLen bytes > 0)
      return False
    Right msg -> do
      q <- W.queue ws (case msg of W.Ping v -> W.Pong v; _ -> msg)
      n <- W.flush ws fd
      ok (q == 0 && n == 0)
      return (case msg of W.Close _ -> True; _ -> False)

foreign import ccall "close" closeFd :: Int -> IO Int
descriptor arg = foldl (\n c -> n*10+ord c-48) 0 (strToChars arg)

-- Saturate a subscriber with a closed receive window. Keep serving peers
-- on the owner thread while its remaining bytes stay queued.
mixed slow http = do
  raw <- header slow ""
  let request = case H.parseHttpRequest (strToChars raw) of
        Right r -> r
        _ -> error "bad upgrade"
  reply <- W.upgrade (\_ -> return True) request >>= must
  sent <- N.withBytes reply (transfer slow 1)
  ok (sent == strLen reply)
  ws <- W.open C.realClock 4096 4096 8200 9000000000 1000000000 >>= must
  let payload = W.Binary (strFromChars (replicate 4096 'x'))
      pump = do
        n <- W.flush ws slow
        ok (n >= 0 || n == -11)
        W.queue ws payload
  IO (\world ->
    let fill i w =
          if i == 0 then error "missing backpressure" else
          case unIO (withRegion 32768 pump) w of
            0 -> fill (i-1) w
            -105 -> ()
            _ -> error "unexpected write"
    in fill 512 world)
  req <- header http ""
  ok (case H.parseHttpRequest (strToChars req) of
    Right r -> H.reqPath r == "/health"
    _ -> False)
  let response = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"
  wrote <- N.withBytes response (transfer http 1)
  ok (wrote == strLen response)
  _ <- closeFd http
  return ws

main :: IO ()
main = withRegion 16777216 $ do
  args <- getArgs
  let fd = descriptor (head args)
  wire <- header fd ""
  let request = case H.parseHttpRequest (strToChars wire) of
        Right r -> r
        _ -> error "invalid request"
  invalid <- W.upgrade (\_ -> exitWith 9) (H.HttpRequest "GET" "/" "HTTP/1.1" [] "")
  ok (invalid == Left 400)
  ok (H.parseHttpResponse "HTTP/1.1 204 Empty\nX: first\nX: second\n\nbody" ==
      Right (H.HttpResponse 204 "Empty" [("X","first"),("X","second")] "body"))
  denied <- W.upgrade (\_ -> return False) request
  ok (denied == Left 403)
  reply <- W.upgrade (\_ -> return True) request >>= must
  sent <- N.withBytes reply (transfer fd 1)
  ok (sent == strLen reply)
  overloaded <- if length args /= 3 then return Nothing else
    fmap Just (mixed (descriptor (args !! 1)) (descriptor (args !! 2)))
  c <- C.virtualClock 0 0
  ws <- W.open c 4096 8192 8192 1000 50 >>= must
  IO (\w -> let go token = if unIO (withRegion 131072 (turn fd ws)) token then () else go token
             in go w)
  case overloaded of
    Just stuck -> do
      rc <- W.close stuck
      freed <- closeFd (descriptor (args !! 1))
      ok (rc == 0 && freed == 0)
    Nothing -> return ()
  _ <- C.advance c 50
  timeout <- W.expired ws
  ok timeout
  _ <- W.close ws
  small <- W.open c 125 125 127 10 10 >>= must
  a <- W.queue small (W.Text "abc")
  b <- W.queue small (W.Text (strFromChars (replicate 125 'b')))
  _ <- W.feed small "ab"
  bad <- W.receive small
  ok (a == 0 && b == -105 && bad == Left (-71))
  _ <- W.close small
  _ <- C.advance c 100
  tooBig <- W.open c 125 125 127 10 10 >>= must
  let raw = primStrPoke (primStrPoke (primStrPoke (primStrPoke (primStrAlloc 4) 0 (chr 130)) 1 (chr 254)) 2 (chr 0)) 3 (chr 126)
  _ <- W.feed tooBig raw
  large <- W.receive tooBig
  _ <- C.advance c 10
  idle <- W.expired tooBig
  ok (idle && large == Left (-90))
  _ <- W.close tooBig
  return ()
