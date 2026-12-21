class Value a where
  value :: a -> Int

inner x = value x
outer :: a -> Int
outer x = inner x

main = printInt 0
