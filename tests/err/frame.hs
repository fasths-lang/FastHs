-- FLAGS: --max-frame=16
module FrameErr where

data Quad = Quad Int Int Int Int

sumQuad :: Quad -> Int
sumQuad (Quad a b c d) = a + b + c + d

work :: Int -> Int
work n =
  let q1 = Quad n (n + 1) (n + 2) (n + 3)
      q2 = Quad (n + 4) (n + 5) (n + 6) (n + 7)
  in sumQuad q1 + sumQuad q2

main :: IO ()
main = printInt (work 1)
