module BackendTypesTV where
import qualified Data.Decimal.Scaled as D
import Data.Decimal (Rounding(..))
import qualified Data.Time.Zoned as T
import qualified Database.PostgreSQL.Codec as P
import qualified Database.PostgreSQL as DB

data Cash = Cash
must (Just x) = x
must Nothing = error "invalid probe input"

validFormat :: Int -> Int -> Bool
validFormat p s = case D.format p s of Nothing -> False; Just _ -> True

validInstant :: Int -> Int -> Bool
validInstant s n = case T.instant s n of Nothing -> False; Just _ -> True

uuidProjection :: P.Uuid -> String
uuidProjection v = P.uuidText v

main :: IO ()
main = withRegion 67108864 $ do
  a <- readInt
  b <- readInt
  args <- getArgs
  let s = strToChars (head args)
      v = must (P.numeric 12 4 s) :: D.Value Cash
      total = D.productSum (D.accumulate D.zero v) v a
      f = must (D.format 38 2)
      t = must (P.timestamp 6 s)
      z = must (T.zone s s 0 86400 [(0,0)])
      (civil,ns) = must (T.local z t)
  print (validFormat a b,validInstant a b)
  putStrLn (D.render (must (D.finish f HalfEven total)))
  putStrLn (D.render (must (D.convert f HalfEven v)))
  print (T.metadata z,T.parts t,T.exactMicros t,T.resolve z civil ns == T.Unique t)
  putStrLn (uuidProjection (must (P.uuid s)))
  putStrLn (P.timeText t)
  putStrLn (P.civilText (must (P.civil 6 s)))
  print (P.field s P.text (Just s),P.optional s (P.integer a b) (Just s))
  print (case P.date s of Just _ -> True; Nothing -> False)
  c <- DB.connect s
  case c of
    Right db -> do
      result <- DB.executeNullable db s [Just s,Nothing]
      printInt result
    Left status -> printInt status
