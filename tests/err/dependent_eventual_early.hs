module Main where
newtype T (n :: Nat) = T Int

type family Track (n :: Nat) :: Nat where
  Track 0 = 0
  Track (k+1) = (Track k * Track k + 1)%9
-- 0,1 then 2,5,8 repeatedly.
period :: T (Track (n+4)) -> T (Track (n+1))
period t = t
main :: IO ()
main = return ()
