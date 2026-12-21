module LocalSigConstraintErr where

main :: IO ()
main = do
  let f :: a -> a -> Bool
      f x y = x == y
  printInt (if f 1 1 then 1 else 0)
