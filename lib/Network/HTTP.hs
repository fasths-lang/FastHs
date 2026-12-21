module Network.HTTP
  ( Header
  , HttpRequest(..)
  , HttpResponse(..)
  , lookupHeader
  , renderHttpRequest
  , parseHttpRequest
  , renderHttpResponse
  , parseHttpResponse
  , okResponse
  , jsonResponse
  , notFoundResponse
  , httpRequest
  , httpGet
  , httpPost
  , httpGetUrl
  , httpServeOnce
  , httpServe
  ) where

import FastPrelude
import qualified Data.Char as C
import qualified Data.List as L
import Network.URI
import Network.Socket

-- Lightweight HTTP/1.1 client, server, and pure wire-format parser/serializer.

type Header = (String, String)

data HttpRequest = HttpRequest
  { reqMethod  :: String
  , reqPath    :: String
  , reqVersion :: String
  , reqHeaders :: [Header]
  , reqBody    :: String
  } deriving (Eq, Show)

data HttpResponse = HttpResponse
  { respStatus  :: Int
  , respReason  :: String
  , respHeaders :: [Header]
  , respBody    :: String
  } deriving (Eq, Show)

lowerStr :: String -> String
lowerStr = map C.toLower

trimStr :: String -> String
trimStr = reverse . dropWhile isSpace . reverse . dropWhile isSpace

lookupHeader :: String -> [Header] -> Maybe String
lookupHeader name hs =
  let target = lowerStr name
      go [] = Nothing
      go ((k, v) : rest) = if lowerStr k == target then Just v else go rest
  in go hs

okResponse :: String -> HttpResponse
okResponse body =
  HttpResponse 200 "OK" [("Content-Type", "text/plain; charset=utf-8")] body

jsonResponse :: String -> HttpResponse
jsonResponse body =
  HttpResponse 200 "OK" [("Content-Type", "application/json; charset=utf-8")] body

notFoundResponse :: String -> HttpResponse
notFoundResponse msg =
  HttpResponse 404 "Not Found" [("Content-Type", "text/plain; charset=utf-8")] msg

renderHeaders :: [Header] -> String
renderHeaders = concatMap (\(k, v) -> k ++ ": " ++ v ++ "\r\n")

renderHttpRequest :: String -> HttpRequest -> String
renderHttpRequest hostHdr (HttpRequest meth path ver hdrs body) =
  let hasHost = case lookupHeader "Host" hdrs of { Just _ -> True; Nothing -> False }
      hasLen  = case lookupHeader "Content-Length" hdrs of { Just _ -> True; Nothing -> False }
      hasConn = case lookupHeader "Connection" hdrs of { Just _ -> True; Nothing -> False }
      extraH  = (if hasHost then [] else [("Host", hostHdr)]) ++
                (if hasLen || null body then [] else [("Content-Length", show (length body))]) ++
                (if hasConn then [] else [("Connection", "close")])
      allH    = extraH ++ hdrs
      vStr    = if null ver then "HTTP/1.1" else ver
  in meth ++ " " ++ path ++ " " ++ vStr ++ "\r\n" ++ renderHeaders allH ++ "\r\n" ++ body

renderHttpResponse :: HttpResponse -> String
renderHttpResponse (HttpResponse code reason hdrs body) =
  let hasLen  = case lookupHeader "Content-Length" hdrs of { Just _ -> True; Nothing -> False }
      hasConn = case lookupHeader "Connection" hdrs of { Just _ -> True; Nothing -> False }
      extraH  = (if hasLen then [] else [("Content-Length", show (length body))]) ++
                (if hasConn then [] else [("Connection", "close")])
      allH    = hdrs ++ extraH
  in "HTTP/1.1 " ++ show code ++ " " ++ reason ++ "\r\n" ++ renderHeaders allH ++ "\r\n" ++ body

splitHeadBody :: String -> Either String (String, String)
splitHeadBody raw = go raw []
  where
    go ('\r':'\n':'\r':'\n':rest) acc = Right (reverse acc, rest)
    go ('\n':'\n':rest)           acc = Right (reverse acc, rest)
    go (c:cs)                     acc = go cs (c : acc)
    go []                         _   = Left "Network.HTTP: missing CRLFCRLF header terminator"

splitCRLF :: String -> [String]
splitCRLF [] = []
splitCRLF s  = go s [] []
  where
    go [] cur acc = reverse (reverse cur : acc)
    go (c:rs) cur acc =
      if c == '\r' && not (null rs) && head rs == '\n' then go (tail rs) [] (reverse cur : acc)
      else if c == '\n' then go rs [] (reverse cur : acc)
      else go rs (c:cur) acc

parseHeaderLine :: String -> Either String Header
parseHeaderLine line =
  case break (== ':') line of
    (k, ':':v) -> Right (trimStr k, trimStr v)
    _          -> Left ("Network.HTTP: malformed header: " ++ line)

parseHeaders :: [String] -> Either String [Header]
parseHeaders rows = go rows []
  where
    go [] acc = Right (reverse acc)
    go (r:rs) acc = if null r then go rs acc else
      case parseHeaderLine r of
        Left err -> Left err
        Right h -> go rs (h:acc)

parseDecimal :: String -> Maybe Int
parseDecimal s =
  let t = trimStr s
  in if null t || not (all C.isDigit t) then Nothing
     else Just (foldl (\a c -> a * 10 + (ord c - ord '0')) 0 t)

parseHttpRequest :: String -> Either String HttpRequest
parseHttpRequest raw = do
  (hdrBlock, body) <- splitHeadBody raw
  case splitCRLF hdrBlock of
    [] -> Left "Network.HTTP: empty HTTP request"
    (reqLine : hLines) ->
      case words (strFromChars reqLine) of
        [m, p, v] -> do
          hdrs <- parseHeaders hLines
          return (HttpRequest (strToChars m) (strToChars p) (strToChars v) hdrs body)
        _ -> Left ("Network.HTTP: invalid request line: " ++ reqLine)

parseHttpResponse :: String -> Either String HttpResponse
parseHttpResponse raw = do
  (hdrBlock, body) <- splitHeadBody raw
  case splitCRLF hdrBlock of
    [] -> Left "Network.HTTP: empty HTTP response"
    (statusLine : hLines) ->
      let (_, afterVer) = break isSpace statusLine
          afterVer1     = dropWhile isSpace afterVer
          (codeStr, reasonRaw) = break isSpace afterVer1
          reason        = dropWhile isSpace reasonRaw
      in case parseDecimal codeStr of
           Nothing -> Left ("Network.HTTP: invalid status code: " ++ statusLine)
           Just code -> do
             hdrs <- parseHeaders hLines
             return (HttpResponse code reason hdrs body)

-- Live TCP HTTP/1.1 Client

httpRequest :: String -> Int -> HttpRequest -> IO (Either String HttpResponse)
httpRequest host port req = do
  eSock <- tcpConnect host port
  case eSock of
    Left err -> return (Left err)
    Right sock -> do
      let hostHdr = if port == 80 then host else host ++ ":" ++ show port
          wire    = renderHttpRequest hostHdr req
      eSent <- sockSendAll sock wire
      case eSent of
        Left err -> do
          sockClose sock
          return (Left err)
        Right () -> do
          rawResp <- sockRecvAll sock
          sockClose sock
          return (parseHttpResponse rawResp)

httpGet :: String -> Int -> String -> IO (Either String HttpResponse)
httpGet host port path =
  httpRequest host port (HttpRequest "GET" path "HTTP/1.1" [] "")

httpPost :: String -> Int -> String -> String -> String -> IO (Either String HttpResponse)
httpPost host port path contentType body =
  httpRequest host port (HttpRequest "POST" path "HTTP/1.1" [("Content-Type", contentType)] body)

httpGetUrl :: String -> IO (Either String HttpResponse)
httpGetUrl url =
  case parseURI url of
    Left err -> return (Left err)
    Right (URI _ Nothing _ _ _) -> return (Left ("Network.HTTP.httpGetUrl: missing host in URL: " ++ url))
    Right (URI _ (Just (URIAuth _ host portStr)) path query _) ->
      let port = case portStr of
                   (':':ps) -> case parseDecimal ps of { Just p -> p; Nothing -> 80 }
                   _        -> 80
          fullPath = (if null path then "/" else path) ++ query
      in httpGet host port fullPath

-- Live TCP HTTP/1.1 Server

recvHttpMessage :: Socket -> IO String
recvHttpMessage sock = go ""
  where
    hasTerm ('\r':'\n':'\r':'\n':_) = True
    hasTerm ('\n':'\n':_)           = True
    hasTerm (_:cs)                  = hasTerm cs
    hasTerm []                      = False
    go acc =
      if hasTerm acc then
        case splitHeadBody acc of
          Right (hdrBlock, body) ->
            let clen = case parseHttpRequest acc of
                         Right req -> case lookupHeader "Content-Length" (reqHeaders req) of
                                        Just s  -> case parseDecimal s of { Just n -> n; Nothing -> 0 }
                                        Nothing -> 0
                         Left _ -> 0
            in if length body >= clen then return acc
               else do
                 more <- sockRecv sock (clen - length body)
                 if null more then return acc else go (acc ++ more)
          Left _ -> return acc
      else do
        chunk <- sockRecv sock 4096
        if null chunk then return acc else go (acc ++ chunk)

serveClient :: Socket -> (HttpRequest -> IO HttpResponse) -> IO ()
serveClient client handler = do
  raw <- recvHttpMessage client
  resp <- case parseHttpRequest raw of
            Left err  -> return (HttpResponse 400 "Bad Request" [("Content-Type", "text/plain")] err)
            Right req -> handler req
  _ <- sockSendAll client (renderHttpResponse resp)
  sockClose client

-- Handle exactly one HTTP request on a listening socket and return.
httpServeOnce :: Socket -> (HttpRequest -> IO HttpResponse) -> IO (Either String ())
httpServeOnce srv handler = do
  eAcc <- tcpAccept srv
  case eAcc of
    Left err -> return (Left err)
    Right (client, _, _) -> do
      serveClient client handler
      return (Right ())

-- Serve HTTP/1.1 requests in a loop on host:port.
httpServe :: String -> Int -> (HttpRequest -> IO HttpResponse) -> IO (Either String ())
httpServe host port handler = do
  eSrv <- tcpListen host port 64
  case eSrv of
    Left err -> return (Left err)
    Right srv ->
      let loop = do
            r <- httpServeOnce srv handler
            case r of
              Left err -> do { sockClose srv; return (Left err) }
              Right () -> loop
      in loop
