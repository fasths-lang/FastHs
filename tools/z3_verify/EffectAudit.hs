module EffectAudit where

step :: Int -> Effect [] Int
step x = return (if x < 0 then x + 1 else xorI x 13)

lift :: (a -> Effect e b) -> a -> Effect e b
lift f x = f x

record :: Effect e Int -> Effect [Console, e] Int
record f = do
  n <- f
  printInt n
  return n

main :: Effect [Console] ()
main = do
  x <- readInt
  y <- record (lift step x)
  printInt (y+1)
