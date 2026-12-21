module Main where
import qualified Data.FixedPoint as F
import qualified Data.Decimal as D
data Cash = Cash
main :: IO ()
main =
  let n = F.fixed (D.fromInt64 1) :: F.Fixed Cash
      a = F.roundTo D.Up F.whole n
      b = F.roundTo D.Up F.hundredth n
  in case (a,b) of
    (Just x,Just y) -> printInt (case F.plus x y of { Just _ -> 1; Nothing -> 0 })
    _ -> printInt 0
