module Main where
data Zig a b = Last a b | More (Zig (Maybe b) (a,[b]))
newtype Tag (t :: Zig Nat Bool) = Z Int
bad :: Tag (More (Last (Just 3) (3,[False]))) -> Int
bad _ = 0

main :: IO ()
main = return ()
