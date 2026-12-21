class Flag a where
  flag :: a -> Bool

instance Flag Int where
  flag n = n + 1

main = printInt 0
