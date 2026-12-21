module KindMismatch where

instance Functor Int where
  fmap _ x = x

main :: IO ()
main = return ()
