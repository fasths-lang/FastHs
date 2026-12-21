module DataTest where

data Shape = Circle Int | Rect Int Int
data Pair a b = Pair a b
data Opt a = None | Some a

area :: Shape -> Int
area (Circle r) = r * r
area (Rect w h) = w * h

scaleShape :: Int -> Shape -> Shape
scaleShape k (Circle r) = Circle (r * k)
scaleShape k (Rect w h) = Rect (w * k) (h * k)

swapPair :: Pair a b -> Pair b a
swapPair (Pair x y) = Pair y x

extractOpt :: Opt (Pair Int Bool) -> Int
extractOpt None                  = -1
extractOpt (Some (Pair n True))  = n * 10
extractOpt (Some (Pair n False)) = n + 1

sumTriple :: (Int, Int, Int) -> Int
sumTriple (a, b, c) = a + b + c

mkPairTuple :: Int -> (Int, Bool)
mkPairTuple n = (n + 1, n > 0)

unitCase :: () -> Int
unitCase () = 777

main :: IO ()
main = do
  let s1 = Circle 4
      s2 = scaleShape 2 (Rect 3 5)
  printInt (area s1)
  printInt (area s2)
  let p1 = Pair 12 True
      p2 = Pair s1 9
  printInt (case swapPair p1 of Pair b n -> if b then n else 0)
  printInt (case swapPair p2 of Pair n sh -> n + area sh)
  printInt (extractOpt None)
  printInt (extractOpt (Some (Pair 4 True)))
  printInt (extractOpt (Some (Pair 4 False)))
  let t = mkPairTuple 8
  printInt (fst t)
  printInt (if snd t then 1 else 0)
  printInt (sumTriple (10, 20, 30))
  printInt (unitCase ())
