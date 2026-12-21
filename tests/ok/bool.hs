module BoolTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

classify :: Int -> Int
classify n
  | n < 0     = -1
  | n == 0    = 0
  | otherwise = 1

safeCheckAnd :: Int -> Bool
safeCheckAnd x = x /= 0 && (10 `quot` x) > 1

safeCheckOr :: Int -> Bool
safeCheckOr x = x == 0 || (10 `quot` x) > 1

apply2 :: (a -> b -> c) -> a -> b -> c
apply2 f x y = f x y

main :: IO ()
main = do
  printInt (if True then 10 else 20)
  printInt (if False then 10 else 20)
  printInt (classify (-5))
  printInt (classify 0)
  printInt (classify 9)
  printInt (b2i (safeCheckAnd 0))
  printInt (b2i (safeCheckAnd 2))
  printInt (b2i (safeCheckAnd 10))
  printInt (b2i (safeCheckOr 0))
  printInt (b2i (safeCheckOr 2))
  printInt (b2i (safeCheckOr 10))
  printInt (b2i (not True))
  printInt (b2i (not False))
  printInt (b2i (apply2 (&&) True False))
  printInt (b2i (apply2 (||) False True))
