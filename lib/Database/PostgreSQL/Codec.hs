module Database.PostgreSQL.Codec
  ( Uuid, Civil, uuid, uuidText, timestamp, civil, timeText, civilText, integer
  , date, numeric, field, optional, text, checkTime ) where
import qualified Data.Time.Calendar as K
import qualified Data.Decimal.Scaled as D
import qualified Data.Time.Zoned as T

newtype Uuid = UUID String deriving (Eq)
newtype Civil = Local T.Instant deriving (Eq)

uuid s =
  let good i c = if elem i [8,13,18,23] then c == '-'
                 else (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
  in if length s == 36 && and (zipWith good [0..35] s) then Just (UUID s) else Nothing

date s = case K.parseDate s of
  Just d@(K.Date y _ _) -> if y >= 1 && y <= 9999 && K.formatDate d == s then Just d else Nothing
  Nothing -> Nothing

uuidText (UUID s) = s
text s = if elem (chr 0) s then Nothing else Just s

integer :: Int -> Int -> String -> Maybe Int
integer lo hi s =
  case readMaybe s of
    Just n -> if n >= lo && n <= hi && show n == s then Just n else Nothing
    Nothing -> Nothing

numeric p s value =
  case D.format p s of
    Just f -> D.parse f value
    Nothing -> Nothing

-- PostgreSQL ISO text output. Sessions must use UTC. Civil values carry
-- calendar fields only and cannot be passed where an Instant is expected.
checkTime precision s =
  let base = take 19 s
      rest = drop 19 s
      frac = drop 1 rest
  in if length base /= 19 || base !! 10 /= ' ' ||
        (not (null rest) && (head rest /= '.' || null frac || length frac > precision)) then Nothing
     else T.parseUtc (take 10 base ++ "T" ++ drop 11 base ++ "." ++ frac ++ replicate (9-length frac) '0' ++ "Z")

timestamp precision s =
  let n = length s - 3
  in if n >= 19 && drop n s == "+00" then checkTime precision (take n s) else Nothing

civil precision s = fmap Local (checkTime precision s)

baseText time =
  let s = T.formatUtc time
      frac = reverse (dropWhile (== '0') (reverse (take 9 (drop 20 s))))
  in take 10 s ++ " " ++ take 8 (drop 11 s) ++ (if null frac then "" else "." ++ frac)

timeText time = baseText time ++ "+00"
civilText (Local time) = baseText time

field :: String -> (String -> Maybe a) -> Maybe String -> Either String a
field name decode Nothing = Left name
field name decode (Just s) =
  case decode s of Nothing -> Left name; Just a -> Right a

optional :: String -> (String -> Maybe a) -> Maybe String -> Either String (Maybe a)
optional _ _ Nothing = Right Nothing
optional name decode value = fmap Just (field name decode value)
