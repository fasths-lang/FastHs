module Main where

data Hue = Red | Green | Blue
data Paint = Plain | Pigment Hue Bool
data Shape = Circle Hue | Rect Int Hue

value :: Paint -> Int
value Plain = 0
value (Pigment Red _) = 1
value (Pigment Green True) = 2
value (Pigment _ _) = 3

color :: Shape -> Hue
color (Circle c) = c
color (Rect _ c) = c

main :: IO ()
main = withRegion 65536 $ do
  let xs = reverse [Pigment Red True, Plain, Pigment Green True, Pigment Blue False]
      ys = reverse (map color [Circle Blue, Rect 3 Green, Circle Red])
  printInt (sum (map value xs))
  printInt (value (primPackedAt xs 0))
  printInt (value (Pigment (primPackedAt ys 1) True))
  printInt (value (Pigment (primPackedAt ys 0) False))
