module Main where
import qualified Data.Aeson as J

check :: Bool -> IO ()
check ok = if ok then putStrLn "ok" else panic "JSON mismatch"

roundTrip :: Str -> Bool
roundTrip s = case J.decodeValueStr s of
  Right v -> strFromChars (J.encode v) == s
  Left _ -> False

main :: IO ()
main = withRegion 33554432 $ do
  case J.decode "{\"seq\":1,\"ts_ns\":1766899200123456789}" :: Maybe J.Value of
    Just v -> putStrLn (strFromChars (J.encode v))
    Nothing -> putStrLn "fail"
  check (roundTrip "{\"z\":-9223372036854775808,\"a\":[9223372036854775807,9007199254740993,-0,1.00000000000000000001,3.40E+90,1e99999],\"b\":{}}")
  check ((J.decode "9223372036854775807" :: Maybe Int) == Just maxBound &&
         (J.decode "-9223372036854775808" :: Maybe Int) == Just minBound &&
         (J.decode "9223372036854775808" :: Maybe Int) == Nothing &&
         (J.decode "1.5" :: Maybe Int) == Nothing)
  let big = "123456789012345678901234567890"
  check (case J.decode big :: Maybe Integer of
    Just n -> J.encode n == big
    Nothing -> False)
  check (J.encode (J.object [("z",J.toJSON (maxBound :: Int)),("a",J.Null)]) == "{\"z\":9223372036854775807,\"a\":null}")
  check (J.encode (J.ExactNumber "0,null") == "null")
  check (case J.decodeValueStr "{\"z\":0,\"x\":2,\"\\u007a\":1}" of
    Right v -> J.encode v == "{\"x\":2,\"z\":1}" && J.encodePretty v == "{\n  \"x\": 2,\n  \"z\": 1\n}"
    Left _ -> False)
  check (all (\s -> case J.decodeValueStr s of { Left _ -> True; _ -> False })
         ["", "[", "{", "[1,]", "{\"a\":1,}", "[]0", "{\"x\"0}", "[}", "01", "1e", "-.1", "\"\\uD800\""])
  let deep = strConcat [strConcat (replicate 2000 "[{\"z\":"),"true",strConcat (replicate 2000 "}]")]
  check (roundTrip deep && J.decodeValueStr deep == J.decodeValueStr deep)
