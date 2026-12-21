{-# LANGUAGE CPP #-}
module Network.Socket
  ( Socket
  , socketFd
  , tcpConnect
  , tcpListen
  , tcpAccept
  , sockSend
  , sockSendAll
  , sockRecv
  , sockRecvAll
  , sockClose
  , sockShutdown
  , tcpConnectTimeout, setNonBlocking, pollRead, pollWrite, trySend, tryRecv, validTimeout
  ) where

import FastPrelude
import qualified Foreign.Native as Native
import Data.Word
import Foreign.Ptr (Ptr, ptrToAddr, addrToPtr, nullPtr)
import Foreign.C.Types (CChar, CInt, CSize, CLong, CUInt, CUShort)
import Foreign.C.String (withCString)
import Foreign.Marshal.Alloc (allocaBytes)

-- Native TCP IPv4 sockets via Haskell 2010 C FFI (zero malloc, zero changes to rt/fastrt.c):
--   - Linux / macOS: POSIX libc sockets
--   - Windows: native WinSock2 (auto-linked with -lws2_32 by fhs, zero MSYS2)

primHostPlatform :: World -> Int
primHostPlatform = _primitive "fast.hostPlatform"

#ifdef mingw32_HOST_OS
foreign import ccall "WSAStartup"   cWSAStartup   :: CUShort -> Ptr CChar -> IO CInt
foreign import ccall "socket"       cSocket       :: CInt -> CInt -> CInt -> IO CSize
foreign import ccall "connect"      cConnect      :: CSize -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "bind"         cBind         :: CSize -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "listen"       cListen       :: CSize -> CInt -> IO CInt
foreign import ccall "accept"       cAccept       :: CSize -> Ptr CChar -> Ptr CInt -> IO CSize
foreign import ccall "send"         cSend         :: CSize -> Ptr CChar -> CInt -> CInt -> IO CInt
foreign import ccall "recv"         cRecv         :: CSize -> Ptr CChar -> CInt -> CInt -> IO CInt
foreign import ccall "setsockopt"   cSetSockOpt   :: CSize -> CInt -> CInt -> Ptr CChar -> CInt -> IO CInt
foreign import ccall "shutdown"     cShutdown     :: CSize -> CInt -> IO CInt
foreign import ccall "closesocket"  cCloseSock    :: CSize -> IO CInt
foreign import ccall "getaddrinfo"  cGetAddrInfo  :: Ptr CChar -> Ptr CChar -> Ptr CChar -> Ptr (Ptr CChar) -> IO CInt
foreign import ccall "freeaddrinfo" cFreeAddrInfo :: Ptr CChar -> IO ()

ensureWinSock :: IO Bool
ensureWinSock =
  allocaBytes 512 $ \wsa -> do
    -- MAKEWORD(2, 2) = 0x0202 = 514; WSAStartup is reference-counted and idempotent
    rc <- cWSAStartup 514 wsa
    return (rc == 0)
#else
foreign import ccall "socket"       cSocket       :: CInt -> CInt -> CInt -> IO CInt
foreign import ccall "connect"      cConnect      :: CInt -> Ptr CChar -> CUInt -> IO CInt
foreign import ccall "bind"         cBind         :: CInt -> Ptr CChar -> CUInt -> IO CInt
foreign import ccall "listen"       cListen       :: CInt -> CInt -> IO CInt
foreign import ccall "accept"       cAccept       :: CInt -> Ptr CChar -> Ptr CUInt -> IO CInt
foreign import ccall "send"         cSend         :: CInt -> Ptr CChar -> CSize -> CInt -> IO CLong
foreign import ccall "recv"         cRecv         :: CInt -> Ptr CChar -> CSize -> CInt -> IO CLong
foreign import ccall "setsockopt"   cSetSockOpt   :: CInt -> CInt -> CInt -> Ptr CChar -> CUInt -> IO CInt
foreign import ccall "shutdown"     cShutdown     :: CInt -> CInt -> IO CInt
foreign import ccall "close"        cCloseSock    :: CInt -> IO CInt
foreign import ccall "getaddrinfo"  cGetAddrInfo  :: Ptr CChar -> Ptr CChar -> Ptr CChar -> Ptr (Ptr CChar) -> IO CInt
foreign import ccall "freeaddrinfo" cFreeAddrInfo :: Ptr CChar -> IO ()

ensureWinSock :: IO Bool
ensureWinSock = return True
#endif

newtype Socket = Socket Int deriving (Eq, Show)

socketFd :: Socket -> Int
socketFd (Socket fd) = fd

parseIPv4 :: String -> Maybe (Int, Int, Int, Int)
parseIPv4 s0 =
  let s = if s0 == "localhost" then "127.0.0.1" else s0
      splitDots [] acc cur = reverse (reverse cur : acc)
      splitDots ('.':rs) acc cur = splitDots rs (reverse cur : acc) []
      splitDots (c:rs) acc cur   = splitDots rs acc (c : cur)
      parseOctet str =
        if null str || length str > 3 || not (all isDigit str) then Nothing
        else
          let v = foldl (\a c -> a * 10 + (ord c - ord '0')) 0 str
          in if v >= 0 && v <= 255 then Just v else Nothing
  in case splitDots s [] [] of
       [a, b, c, d] ->
         case (parseOctet a, parseOctet b, parseOctet c, parseOctet d) of
           (Just o0, Just o1, Just o2, Just o3) -> Just (o0, o1, o2, o3)
           _ -> Nothing
       _ -> Nothing

fillSockAddrIn :: Int -> Ptr CChar -> Int -> (Int, Int, Int, Int) -> IO ()
fillSockAddrIn host ptr port (a, b, c, d) = do
  let base = ptrToAddr ptr
      pokeB off v = IO (\w -> primPokeI8 (base + off) v w)
  IO (\w -> primFillMem base 0 16 w)
  if host == 1 then do
    -- macOS: uint8 sin_len = 16, uint8 sin_family = AF_INET (2)
    pokeB 0 16
    pokeB 1 2
  else do
    -- Linux & Windows: uint16 sin_family = AF_INET (2) little-endian
    pokeB 0 2
    pokeB 1 0
  pokeB 2 (andI (shrI port 8) 255)
  pokeB 3 (andI port 255)
  pokeB 4 a
  pokeB 5 b
  pokeB 6 c
  pokeB 7 d

readSockAddrIn :: Ptr CChar -> IO (String, Int)
readSockAddrIn ptr = do
  let base = ptrToAddr ptr
      peekB off = IO (\w -> primPeekU8 (base + off) w)
  pHi <- peekB 2
  pLo <- peekB 3
  a   <- peekB 4
  b   <- peekB 5
  c   <- peekB 6
  d   <- peekB 7
  let port = orI (shlI pHi 8) pLo
      ip   = show a ++ "." ++ show b ++ "." ++ show c ++ "." ++ show d
  return (ip, port)

resolveHostIPv4 :: Int -> String -> IO (Either String (Int, Int, Int, Int))
resolveHostIPv4 host name =
  case parseIPv4 name of
    Just ip -> return (Right ip)
    Nothing ->
      allocaBytes 48 $ \hints ->
        allocaBytes 8 $ \resPtrPtr -> do
          let hBase = ptrToAddr hints
              rBase = ptrToAddr resPtrPtr
          IO (\w -> primFillMem hBase 0 48 w)
          -- hints.ai_family = AF_INET (2) at offset 4, ai_socktype = SOCK_STREAM (1) at offset 8
          IO (\w -> primPokeI32 (hBase + 4) 2 w)
          IO (\w -> primPokeI32 (hBase + 8) 1 w)
          IO (\w -> primPokeI64 rBase 0 w)
          rc <- withCString name (\hn -> cGetAddrInfo hn nullPtr hints (addrToPtr rBase))
          if rc /= 0 then return (Left ("Network.Socket: DNS resolution failed for " ++ name))
          else do
            aiAddrVal <- IO (\w -> primPeekI64 rBase w)
            if aiAddrVal == 0 then return (Left ("Network.Socket: no address found for " ++ name))
            else do
              -- struct addrinfo.ai_addr offset: 24 on Linux x86_64, 32 on macOS & Windows x64
              let saOff = if host == 1 || host == 2 then 32 else 24
              saPtrVal <- IO (\w -> primPeekI64 (aiAddrVal + saOff) w)
              a <- IO (\w -> primPeekU8 (saPtrVal + 4) w)
              b <- IO (\w -> primPeekU8 (saPtrVal + 5) w)
              c <- IO (\w -> primPeekU8 (saPtrVal + 6) w)
              d <- IO (\w -> primPeekU8 (saPtrVal + 7) w)
              cFreeAddrInfo (addrToPtr aiAddrVal)
              return (Right (a, b, c, d))

tcpConnect :: String -> Int -> IO (Either String Socket)
tcpConnect hostName port = do
  wsaOk <- ensureWinSock
  if not wsaOk then return (Left "Network.Socket.tcpConnect: WSAStartup failed")
  else do
    host <- IO primHostPlatform
    eip <- resolveHostIPv4 host hostName
    case eip of
      Left err -> return (Left err)
      Right ip -> do
        fd <- cSocket 2 1 0
        let fdInt = fromIntegral fd :: Int
        if fdInt == (-1) || (host /= 2 && fdInt < 0) then return (Left "Network.Socket.tcpConnect: socket() failed")
        else allocaBytes 16 $ \sa -> do
          fillSockAddrIn host sa port ip
          rc <- cConnect fd sa 16
          if rc /= 0 then do
            _ <- cCloseSock fd
            return (Left ("Network.Socket.tcpConnect: connect() failed to " ++ hostName ++ ":" ++ show port))
          else return (Right (Socket fdInt))

tcpListen :: String -> Int -> Int -> IO (Either String Socket)
tcpListen bindHost port backlog = do
  wsaOk <- ensureWinSock
  if not wsaOk then return (Left "Network.Socket.tcpListen: WSAStartup failed")
  else do
    host <- IO primHostPlatform
    let ipRes = if null bindHost || bindHost == "0.0.0.0" then Just (0, 0, 0, 0) else parseIPv4 bindHost
    case ipRes of
      Nothing -> return (Left ("Network.Socket.tcpListen: invalid bind address: " ++ bindHost))
      Just ip -> do
        fd <- cSocket 2 1 0
        let fdInt = fromIntegral fd :: Int
        if fdInt == (-1) || (host /= 2 && fdInt < 0) then return (Left "Network.Socket.tcpListen: socket() failed")
        else do
          allocaBytes 4 $ \optPtr -> do
            IO (\w -> primPokeI32 (ptrToAddr optPtr) 1 w)
            let solSock = if host == 1 || host == 2 then 65535 else 1
                soReuse = if host == 1 || host == 2 then 4 else 2
            _ <- cSetSockOpt fd (fromIntegral solSock) (fromIntegral soReuse) optPtr 4
            return ()
          allocaBytes 16 $ \sa -> do
            fillSockAddrIn host sa port ip
            rcB <- cBind fd sa 16
            if rcB /= 0 then do
              _ <- cCloseSock fd
              return (Left ("Network.Socket.tcpListen: bind() failed on port " ++ show port))
            else do
              rcL <- cListen fd (fromIntegral (if backlog <= 0 then 16 else backlog))
              if rcL /= 0 then do
                _ <- cCloseSock fd
                return (Left "Network.Socket.tcpListen: listen() failed")
              else return (Right (Socket fdInt))

tcpAccept :: Socket -> IO (Either String (Socket, String, Int))
tcpAccept (Socket fd) = do
  host <- IO primHostPlatform
  allocaBytes 16 $ \sa ->
    allocaBytes 4 $ \lenPtr -> do
      IO (\w -> primPokeI32 (ptrToAddr lenPtr) 16 w)
      cfd <- cAccept (fromIntegral fd) sa (addrToPtr (ptrToAddr lenPtr))
      let cfdInt = fromIntegral cfd :: Int
      if cfdInt == (-1) || (host /= 2 && cfdInt < 0) then return (Left "Network.Socket.tcpAccept: accept() failed")
      else do
        (peerIp, peerPort) <- readSockAddrIn sa
        return (Right (Socket cfdInt, peerIp, peerPort))

sockSend :: Socket -> String -> IO Int
sockSend (Socket fd) payload = do
  let bs = strFromChars payload
      n  = strLen bs
  if n <= 0 then return 0
  else allocaBytes n $ \buf -> do
    let base = ptrToAddr buf
        copy i = if i >= n then return ()
                 else do
                   IO (\w -> primPokeI8 (base + i) (ord (strAt bs i)) w)
                   copy (i + 1)
    copy 0
    r <- cSend (fromIntegral fd) buf (fromIntegral n) 0
    return (fromIntegral r)

sockSendAll :: Socket -> String -> IO (Either String ())
sockSendAll (Socket fd) payload = do
  let bs = strFromChars payload
      n  = strLen bs
  if n <= 0 then return (Right ())
  else allocaBytes n $ \buf -> do
    let base = ptrToAddr buf
        copy i = if i >= n then return ()
                 else do
                   IO (\w -> primPokeI8 (base + i) (ord (strAt bs i)) w)
                   copy (i + 1)
    copy 0
    let go off =
          if off >= n then return (Right ())
          else do
            r <- cSend (fromIntegral fd) (addrToPtr (base + off)) (fromIntegral (n - off)) 0
            let sent = fromIntegral r :: Int
            if sent <= 0 then return (Left "Network.Socket.sockSendAll: send() failed")
            else go (off + sent)
    go 0

sockRecv :: Socket -> Int -> IO String
sockRecv (Socket fd) maxBytes
  | maxBytes <= 0 = return ""
  | otherwise = allocaBytes maxBytes $ \buf -> do
      r <- cRecv (fromIntegral fd) buf (fromIntegral maxBytes) 0
      let got = fromIntegral r :: Int
      if got <= 0 then return ""
      else do
        let base = ptrToAddr buf
            fill i s = if i >= got then return (strToChars s)
                       else do
                         b <- IO (\w -> primPeekU8 (base + i) w)
                         fill (i + 1) (primStrPoke s i (chr b))
        fill 0 (primStrAlloc got)

sockRecvAll :: Socket -> IO String
sockRecvAll sock = go []
  where
    go acc = do
      chunk <- sockRecv sock 8192
      if null chunk then return (concat (reverse acc))
      else go (chunk : acc)

sockShutdown :: Socket -> Int -> IO ()
sockShutdown (Socket fd) how = do
  _ <- cShutdown (fromIntegral fd) (fromIntegral how)
  return ()

sockClose :: Socket -> IO ()
sockClose (Socket fd) = do
  _ <- cCloseSock (fromIntegral fd)
  return ()

-- Optional Linux extension, link native/linux.c. Nonblocking binary I/O
-- reports short transfers, EOF and negative errno without retrying.
foreign import ccall "fhs_socket_nonblock" cNonblock :: Int -> Int -> IO Int
foreign import ccall "fhs_socket_poll" cPoll :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_socket_io" cIO :: Int -> Int -> Int -> Int -> IO Int

setNonBlocking :: Socket -> Bool -> IO Int
setNonBlocking (Socket fd) on = cNonblock fd (if on then 1 else 0)

validTimeout :: Int -> Bool
validTimeout ms = ms >= 0 && ms <= 2147483647

pollRead :: Socket -> Int -> IO Int
pollRead (Socket fd) ms = if validTimeout ms then cPoll fd 0 ms else return (-22)

pollWrite :: Socket -> Int -> IO Int
pollWrite (Socket fd) ms = if validTimeout ms then cPoll fd 1 ms else return (-22)

trySend :: Socket -> Str -> IO Int
trySend (Socket fd) s = Native.withBytes s (cIO fd 1)

tryRecv :: Socket -> Int -> IO (Either Int Str)
tryRecv (Socket fd) n =
  if n <= 0 then return (Left (-22)) else Native.receive n (cIO fd 0)

-- Numeric IPv4 only so a blocking DNS lookup cannot consume the deadline.
-- Returns a nonblocking, close-on-exec socket or negative errno.
foreign import ccall "fhs_socket_connect" cConnectTimeout :: Ptr CChar -> Int -> Int -> IO Int

tcpConnectTimeout :: String -> Int -> Int -> IO (Either Int Socket)
tcpConnectTimeout ip port ms =
  if port < 1 || port > 65535 || not (validTimeout ms) then return (Left (-22))
  else do
    fd <- Native.withText ip (\addr -> cConnectTimeout addr port ms)
    return (if fd < 0 then Left fd else Right (Socket fd))
