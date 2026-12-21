module Main where
data Zig a b = Last a b | More (Zig (Maybe b) (a,[b]))
newtype Tag (t :: Zig Nat) = Z Int

main :: IO ()
main = return ()
