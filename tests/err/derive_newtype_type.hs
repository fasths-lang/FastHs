newtype Age = Age Int deriving Eq
main = printInt (if Age 1 == (1 :: Int) then 1 else 0)
