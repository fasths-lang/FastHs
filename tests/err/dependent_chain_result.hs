module Main where
data Spine (n :: Nat) where
  End :: Spine 0
  More :: Spine n -> Spine (n+1)
bad :: Spine n -> Spine (n+1)
bad End = End
bad (More x) = More (bad x)

main :: IO ()
main = return ()
