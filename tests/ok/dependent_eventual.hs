module Main where
newtype T (n :: Nat) = T Int

type family Track (n :: Nat) :: Nat where
  Track 0 = 0
  Track (k+1) = (Track k * Track k + 1)%9
-- 0,1 then 2,5,8 repeatedly.
period :: T (Track (n+5)) -> T (Track (n+2))
period t = t
huge :: T (Track 100000000000000000000000003) -> T 8
huge t = t
value :: T n -> Int
value (T v) = v

main :: IO ()
main = printInt (value (huge (T 8)))
