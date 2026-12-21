class Measure a where
  measure :: a -> Int

instance Measure [a] where
  measure _ = 1

type Text = [Char]
instance Measure Text where
  measure _ = 2

main = printInt 0
