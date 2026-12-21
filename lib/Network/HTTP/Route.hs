-- Flat JSON endpoints. Bind decoder, handler and response encoder at one type.
module Network.HTTP.Route
  ( Spec(..), Field(..), Kind(..), Input(..), Record, Table, compile, select, serve, valid, compatible ) where
import Network.HTTP
import qualified Data.Vector as V
import Data.Time.Zoned (parseUtc)
import Network.URI (urlDecode)
import Data.Aeson (Scalar(..),decodeRecord,encodeRecord)
import qualified Data.Char as Char

type Record = [(String,Scalar)]
data Kind = Text | Boolean | Number | DecimalText | UtcNanos | Choice [String] deriving (Eq)
data Field = Field String Kind Bool Bool deriving (Eq)
-- Operation, method, pattern, body byte limit, required query names, required
-- header names, body alternatives, and allowed response shapes by status.
data Spec = Spec String String String Int [String] [String] [[Field]] [(Int,[Field])] deriving (Eq)
data Input = Input String [Header] [Header] [Header] Record

split ch s = go s [] []
  where
    go [] ys acc = reverse (reverse ys:acc)
    go (x:xs) ys acc = if x == ch then go xs [] (reverse ys:acc) else go xs (x:ys) acc

capture s = length s > 2 && head s == '{' && last s == '}'
parts s = split '/' s

-- Parse templates only once. Capture-only prefixes share a fallback bucket.
data Segment = Fixed String | Parameter String
data Endpoint = Endpoint Spec [Segment]
data Table = Table (V.Vector [Endpoint]) [Endpoint]

-- Hash only the first literal segment. Always check the full template,
-- including on a collision. Limit setup work to 256 * 256 comparisons.
bucket count = foldl (\v c -> rem (v*31 + ord c) count) 0
key count (Endpoint _ (Fixed "":Fixed first:_)) = bucket count first
key _ _ = -1

segment s = if capture s then Parameter (init (tail s)) else Fixed s
prepare spec@(Spec _ _ path _ _ _ _ _) = Endpoint spec (map segment (parts path))

match pattern actual =
  let go [] [] acc = Just acc
      go (Fixed p:ps) (v:vs) acc = if p == v then go ps vs acc else Nothing
      go (Parameter name:ps) (v:vs) acc =
        if null v then Nothing else go ps vs ((name,v):acc)
      go _ _ _ = Nothing
  in go pattern actual []

disjoint (Endpoint (Spec a m _ _ _ _ _ _) xs) (Endpoint (Spec b n _ _ _ _ _ _) ys) =
  let conflict [] [] = True
      conflict (Fixed x:ps) (Fixed y:qs) = if x == y then conflict ps qs else False
      conflict (_:ps) (_:qs) = conflict ps qs
      conflict _ _ = False
  in a /= b && (m /= n || not (conflict xs ys))

compatible a b = disjoint (prepare a) (prepare b)

compile :: [Spec] -> Maybe Table
compile routes = if length routes > 256 then Nothing else
  let validNames [] _ = True
      validNames (Fixed _:xs) seen = validNames xs seen
      validNames (Parameter k:xs) seen = if elem k seen then False else validNames xs (k:seen)
      distinct [] = True
      distinct (item@(Endpoint _ tokens):rest) =
        if validNames tokens [] && all (disjoint item) rest then distinct rest else False
      entries = map prepare routes
      size = max 1 (length routes)
      keys = [(key size item,item) | item <- entries]
      group k = [item | (i,item) <- keys, i == k]
  in if distinct entries
     then Just (Table (V.generate size group) (group (-1))) else Nothing

select :: Table -> HttpRequest -> Either Int (Spec,[Header])
select (Table index fallback) req =
  if length (reqPath req) > 2048 || length (reqHeaders req) > 128 then Left 400 else
  let actual = parts (takeWhile (/= '?') (reqPath req))
      candidates = case actual of
        ("":first:_) -> (index V.! bucket (V.length index) first) ++ fallback
        _ -> fallback
      go [] status = Left status
      go (Endpoint spec@(Spec _ method _ _ _ _ _ _) tokens:rest) status =
        case match tokens actual of
          Nothing -> go rest status
          Just values -> if reqMethod req == method then Right (spec,values) else go rest 405
  in go candidates 404

queries raw =
  let go [] acc = Right acc
      go (item:xs) acc =
        let (k,rest) = break (== '=') item
        in case (urlDecode k,urlDecode (drop 1 rest)) of
          (Right key,Right value) ->
            if null key || any (\(name,_) -> key == name) acc then Left 400
            else go xs ((key,value):acc)
          _ -> Left 400
  in if null raw then Right [] else go (split '&' raw) []

digits s = not (null s) && all (\c -> c >= '0' && c <= '9') s

decimal text =
  let raw = if take 1 text == "-" then drop 1 text else text
      (whole,fraction) = break (== '.') raw
  in digits whole && (length whole == 1 || head whole /= '0') &&
     (null fraction || digits (tail fraction))

instant text = parseUtc text /= Nothing

valid :: [Field] -> Record -> Bool
valid schema record =
  let fits Text (Literal _) = True
      fits Boolean (Flag _) = True
      fits Number (Numeric _) = True
      fits DecimalText (Literal value) = decimal value
      fits UtcNanos (Literal value) = instant value
      fits (Choice choices) (Literal v) = elem v choices
      fits _ _ = False
      accepts (Field key kind required nullable) =
        case lookup key record of
          Nothing -> not required
          Just Missing -> nullable
          Just field -> fits kind field
      declared (k,_) = any (\(Field key _ _ _) -> key == k) schema
  in all accepts schema && all declared record

respond code body =
  let reason = case code of
        200 -> "OK"
        201 -> "Created"
        400 -> "Bad Request"
        403 -> "Forbidden"
        404 -> "Not Found"
        405 -> "Method Not Allowed"
        413 -> "Payload Too Large"
        415 -> "Unsupported Media Type"
        422 -> "Unprocessable Content"
        _ -> "Response"
  in HttpResponse code reason [("Content-Type","application/json"),
       ("Content-Length",show (strLen (strFromChars body)))] body

bad code = respond code ("{\"error\":" ++ show code ++ "}")

serve :: Table -> (String -> HttpRequest -> IO Bool) -> (Input -> Maybe a)
      -> (a -> IO b) -> (b -> (Int,Record)) -> HttpRequest -> IO HttpResponse
serve routes allow decode handler encode req =
  case select routes req of
    Left code -> return (bad code)
    Right (Spec operation _ _ limit q h models replies,path) -> do
      let body = strFromChars (reqBody req)
          raw = drop 1 (dropWhile (/= '?') (reqPath req))
          headers = [(map Char.toLower k,v) | (k,v) <- reqHeaders req]
          single key = length (filter (\(name,_) -> key == name) headers) == 1
          mime = case lookup "content-type" headers of
            Nothing -> ""
            Just v -> map Char.toLower (takeWhile (/= ';') v)
      if limit < 0 || strLen body > limit then return (bad 413)
      else if not (single "content-type") || mime /= "application/json" then return (bad 415)
      else if not (all (\k -> single (map Char.toLower k)) h) then return (bad 400)
      else do
        admitted <- allow operation req
        if not admitted then return (bad 403) else
          case (queries raw,decodeRecord body) of
            (Right query,Right record) ->
              if not (all (\key -> any (\(k,_) -> k == key) query) q) ||
                 length (filter (\model -> valid model record) models) /= 1
              then return (bad 422) else case decode (Input operation path query headers record) of
                Nothing -> return (bad 422)
                Just input -> do
                  output <- handler input
                  let (code,fields) = encode output
                  return (case (lookup code replies,encodeRecord fields) of
                    (Just schema,Just text) -> if valid schema fields then respond code text else bad 500
                    _ -> bad 500)
            _ -> return (bad 400)
