module Main where
type family Pick (p :: (a,b)) :: a where
  Pick (x,y) = y

main :: IO ()
main = return ()
