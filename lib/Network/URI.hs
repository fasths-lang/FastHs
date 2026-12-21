module Network.URI
  ( URI(..)
  , URIAuth(..)
  , parseURI
  , showURI
  , urlEncode
  , urlDecode
  , parseQuery
  , renderQuery
  ) where

import FastPrelude
import qualified Data.Char as C
import qualified Data.List as L

-- RFC 3986 URI / URL parser, builder, percent-encoding, and query strings.

data URIAuth = URIAuth
  { uriUserInfo :: String
  , uriRegName  :: String
  , uriPort     :: String
  } deriving (Eq, Show)

data URI = URI
  { uriScheme    :: String
  , uriAuthority :: Maybe URIAuth
  , uriPath      :: String
  , uriQuery     :: String
  , uriFragment  :: String
  } deriving (Eq, Show)

isUnreserved :: Char -> Bool
isUnreserved c =
  C.isAsciiLower c || C.isAsciiUpper c || C.isDigit c ||
  c == '-' || c == '.' || c == '_' || c == '~'

hexUpper :: Int -> Char
hexUpper n = if n < 10 then chr (ord '0' + n) else chr (ord 'A' + (n - 10))

fromHex :: Char -> Maybe Int
fromHex c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise            = Nothing

urlEncode :: String -> String
urlEncode input =
  let bs = strFromChars input
      n  = strLen bs
      go i acc =
        if i >= n then reverse acc
        else
          let c = strAt bs i
              b = ord c
          in if isUnreserved c then go (i + 1) (c : acc)
             else go (i + 1) (hexUpper (andI b 15) : hexUpper (andI (shrI b 4) 15) : '%' : acc)
  in go 0 []

urlDecode :: String -> Either String String
urlDecode input =
  let bs = strFromChars input
      n  = strLen bs
      go i acc =
        if i >= n then Right (strToChars (bytesToStrBuf (reverse acc)))
        else
          let c = strAt bs i
          in if c == '+' then go (i + 1) (ord ' ' : acc)
             else if c == '%' then
               if i + 2 >= n then Left "Network.URI.urlDecode: truncated percent escape"
               else case (fromHex (strAt bs (i + 1)), fromHex (strAt bs (i + 2))) of
                      (Just hi, Just lo) -> go (i + 3) (orI (shlI hi 4) lo : acc)
                      _ -> Left "Network.URI.urlDecode: invalid hex in percent escape"
             else go (i + 1) (ord c : acc)
      bytesToStrBuf ys =
        let m = length ys
            buf0 = primStrAlloc m
            fill _ [] b = b
            fill k (x:xs) b = fill (k + 1) xs (primStrPoke b k (chr x))
        in fill 0 ys buf0
  in go 0 []

parseAuthority :: String -> URIAuth
parseAuthority s =
  let (userInfo, hostPort) =
        case break (== '@') s of
          (u, '@':rest) -> (u ++ "@", rest)
          _             -> ("", s)
      (host, port) =
        case break (== ':') hostPort of
          (h, ':':p) -> (h, ':' : p)
          _          -> (hostPort, "")
  in URIAuth userInfo host port

parseURI :: String -> Either String URI
parseURI raw =
  let (beforeFrag, frag) =
        case break (== '#') raw of
          (a, '#':f) -> (a, '#' : f)
          _          -> (raw, "")
      (beforeQuery, query) =
        case break (== '?') beforeFrag of
          (a, '?':q) -> (a, '?' : q)
          _          -> (beforeFrag, "")
      (scheme, afterScheme) =
        case break (== ':') beforeQuery of
          (sc, ':':rest) | not (null sc) && C.isAlpha (head sc) -> (sc ++ ":", rest)
          _ -> ("", beforeQuery)
      (mAuth, path) =
        case afterScheme of
          ('/':'/':rest) ->
            let (authStr, p) = break (== '/') rest
            in (Just (parseAuthority authStr), p)
          _ -> (Nothing, afterScheme)
  in if null scheme && null path && mAuth == Nothing then
       Left "Network.URI.parseURI: empty URI"
     else Right (URI scheme mAuth path query frag)

showURI :: URI -> String
showURI (URI sc mAuth p q f) =
  let authStr = case mAuth of
                  Nothing -> ""
                  Just (URIAuth u h pt) -> "//" ++ u ++ h ++ pt
  in sc ++ authStr ++ p ++ q ++ f

splitOn :: Char -> String -> [String]
splitOn _ [] = []
splitOn d s  =
  let (a, b) = break (== d) s
  in case b of
       []     -> [a]
       (_:rs) -> a : splitOn d rs

parseQuery :: String -> Either String [(String, String)]
parseQuery raw =
  let q = case raw of { ('?':r) -> r; _ -> raw }
  in if null q then Right []
     else mapM parseOne (splitOn '&' q)
  where
    parseOne seg =
      case break (== '=') seg of
        (k, '=':v) -> do { dk <- urlDecode k; dv <- urlDecode v; return (dk, dv) }
        (k, "")    -> do { dk <- urlDecode k; return (dk, "") }
        _          -> Right (seg, "")

renderQuery :: [(String, String)] -> String
renderQuery [] = ""
renderQuery ps =
  '?' : L.intercalate "&" (map (\(k, v) -> urlEncode k ++ "=" ++ urlEncode v) ps)
