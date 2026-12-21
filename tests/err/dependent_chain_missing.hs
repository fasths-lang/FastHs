module Main where
data Spine (n :: Nat) where
  End :: Spine 0
  More :: Spine n -> Spine (n+1)
bad :: Spine n -> Int
bad (More _) = 1

main :: IO ()
main = return ()
