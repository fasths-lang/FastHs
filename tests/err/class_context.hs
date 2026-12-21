class Render a where
  render :: a -> Int

instance Render a => Render [a] where
  render _ = 0

main = printInt (render ([] :: [Bool]))
