module Financial where
import qualified Data.Decimal.Scaled as D
import Data.Decimal (Rounding(..))
import Data.Time.Zoned
import Data.Time.Calendar (DateTime(..))
import qualified Zones as TZ
import Data.Aeson (Scalar(..),decodeRecord,encodeRecord)

must (Just v) = v
must Nothing = error "value"
ok True = return ()
ok False = exitWith 2

data Unit = Cash

convert text =
  let f = must (D.format 76 18)
      target = must (D.format 38 2)
      input = D.parse f text :: Maybe (D.Value Unit)
  in case input of
    Nothing -> "invalid"
    Just v -> case D.convert target HalfEven v of Nothing -> "overflow"; Just x -> D.render x

main :: IO ()
main = withRegion 67108864 $ do
  args <- getArgs
  let ny = must TZ.ny
      sh = must TZ.sh
      x = must (parseUtc "1969-12-31T23:59:59.999999999Z")
      y = must (parseUtc "2025-01-02T23:00:00.000001000Z")
  ok (parts x == (-1,999999999) && exactMicros x == Nothing && formatUtc x == "1969-12-31T23:59:59.999999999Z")
  ok (exactMicros y == Just 1735858800000001 && local sh y == Just (DateTime 2025 1 3 7 0 0,1000))
  ok (resolve ny (DateTime 2025 3 9 2 15 0) 0 == Gap)
  ok (resolve ny (DateTime 2025 11 2 1 30 0) 5 ==
      Fold (must (instant 1762061400 5)) (must (instant 1762065000 5)))
  ok (local ny x == Nothing && parseUtc "2025-02-29T11:11:11.000000000Z" == Nothing)
  let value = must (D.parse (must (D.format 12 4)) "0.0050") :: D.Value Unit
      sum = D.productSum (D.accumulate D.zero value) value 2
      result = D.render (must (D.finish (must (D.format 5 2)) HalfEven sum))
      fields = [("time",Literal (formatUtc y)),("decimal",Literal result)]
  ok (result == "0.02" && decodeRecord (strFromChars (must (encodeRecord fields))) == Right fields)
  mapM_ (\s -> putStrLn (convert (strToChars s))) args
