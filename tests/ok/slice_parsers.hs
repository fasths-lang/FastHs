module Main where

import qualified Data.Aeson as J
import qualified Data.CSV as CSV
import Data.ByteScan (validUTF8, decodeUTF8, population)
import Data.JSON.Scan

isBad :: Either a b -> Bool
isBad (Left _) = True
isBad _ = False

-- Split the same JSON at every possible byte position, including inside
-- a code point or after an escaping backslash.
countMarks :: Str -> Int -> ScanState -> Int -> Int
countMarks s i state acc =
  if i >= strLen s then
    case state of
      ScanState False False -> acc
      _ -> -1
  else
    let (m, next) = structuralMask s i state
    in countMarks s (i + 32) next (acc + population m)

checkSplit :: Str -> Int -> Bool
checkSplit s end =
  let left = strSlice s 0 end
      right = strSlice s end (strLen s - end)
      go i state acc =
        if i >= end then countMarks right 0 state acc
        else let (m, next) = structuralMask left i state
             in go (i + 32) next (acc + population m)
  in go 0 initialState 0 == 8

check :: Bool -> IO ()
check b = printInt (if b then 1 else 0)

main :: IO ()
main = withRegion (8 * 1024 * 1024) $ do
  let csv = "xxa,\"b,b\",\"中文\"\"λ\"\r\n\"row\nrow\",,tail\nlast,,zz"
      part = strSlice csv 2 (strLen csv - 4)
      js = "{\"x\":[\"abcdefghijklmnopqrstuvwxyz0123456789\\\"x,{}:\\\\\",true],\"k\":\"中文\"}"
      multi = strConcat (replicate 10 "aλ中😀")
      bad = primStrPoke (primStrAlloc 1) 0 (chr 255)
  check (CSV.parseCSVStr part == Right [["a","b,b","中文\"λ"],["row\nrow","","tail"],["last","",""]])
  check (CSV.parseCSV (strToChars part) == Right [["a","b,b","中文\"λ"],["row\nrow","","tail"],["last","",""]])
  check (CSV.parseCSVStrWith '，' "中，\"λ，文\"，" == Right [["中","λ，文",""]])
  check (CSV.parseCSVStr "" == Right [] && CSV.parseCSVStr "\r\n" == Right [[""]])
  check (isBad (CSV.parseCSVStr "\"broken") && isBad (CSV.parseCSVStr "\"ok\"x"))
  check (all (checkSplit js) [0..strLen js])
  check (case J.decodeValueStr js of { Right (J.Object _) -> True; _ -> False })
  check (J.decodeValueStr "\"中\\nλ\\uD83D\\uDE00\"" == Right (J.String "中\nλ😀"))
  check (J.decodeValue "\"中文\"" == Right (J.String "中文"))
  check (isBad (J.decodeValueStr "\"\\x\"") && isBad (J.decodeValueStr "\"a\nb\"") &&
         isBad (J.decodeValueStr (strConcat ["\"", bad, "\""])))
  check (validUTF8 multi && decodeUTF8 multi == Just (strToChars multi))
  check (not (validUTF8 bad) && not (validUTF8 (strSlice multi 0 (strLen multi - 1))))
  -- Flat collections must not consume stack proportional to their size.
  let items = strConcat (replicate 2048 "0,")
      many = strConcat ["[",items,"0]"]
      fields = strConcat (replicate 2048 "\"a\":0,")
      big = strConcat ["{",fields,"\"a\":1}"]
      value row k v = if strEq k "x" then fromDecimal v else row
      sumRows = J.foldObjectArray "rows" 0.0 value (0.0 :: Double) (+)
      countRows = J.foldObjectArray "rows" (0 :: Int) (\cnt _ _ -> cnt+1) (0 :: Int) (+)
      rowBytes = strConcat (replicate 2048 "{\"x\":1},")
      batch = strConcat ["{\"rows\":[",rowBytes,"{\"x\":2}]}"]
      nested = "{\"other\":{\"rows\":null},\"r\\u006fws\":[{\"\\u0078\":-2e1,\"opts\":[1,{\"y\":false}]},{\"x\":1,\"x\":3}],\"z\":true}"
  check (case J.decodeValueStr many of { Right (J.Array vs) -> length vs == 2049; _ -> False })
  check (J.decodeValueStr big == J.decodeValueStr "{\"a\":1}")
  check (sumRows batch == Right 2050.0 && sumRows nested == Right (-17.0))
  check (countRows "{\"rows\":[{},{\"a\":\"}\\\\\\\"\\n\",\"y\":[{},null,[],3.5]}]}" == Right 2 &&
         countRows "{\"rows\":[]}" == Right 0)
  check (all (\badJson -> isBad (countRows badJson))
           ["{}", "[]", "{\"rows\":null}", "{\"rows\":[],\"rows\":[]}",
            "{\"rows\":[1]}", "{\"rows\":[{},]}", "{\"rows\":[{\"x\":1,}]}",
            "{\"rows\":[]} []", "{\"rows\":[{\"x\":1}],\"other\":[false,]}",
            "{\"rows\":[{\"x\":tru}]}", "{\"rows\":[{\"x\":{\"a\" 1}}]}",
            "{\"rows\":[{\"x\":\"\\uZZZZ\"}]}", "{\"rows\":[{\"x\":\"\\q\"}]}",
            "{\"rows\":[{\"\\q\":1}]}", strConcat ["{\"rows\":[{\"x\":\"",bad,"\"}]}"]])
  let malformed text =
        let data1 = strConcat ["{\"rows\":[{\"ignored\":",text,"}]}"]
        in isBad (countRows data1) && isBad (J.decodeValueStr data1)
  check (all malformed ["", "-", "01", "-01", "+1", "1.", ".1", "2e+", "1E", "1..0", "1e2e3", "NaN", "Infinity"])
  check (case J.decodeValueStr "[-1.23e+27,4e-33,-0.0]" of
           Right (J.Array [J.Number a,J.Number b,J.Number c]) ->
             a == (-1.23e27) && b == 4e-33 && 1.0/c < 0.0
           _ -> False)
