module Main where
import Data.Sized
bad :: forall (n :: Nat) a. foreach (i :: Size) -> foreach (k :: Size) ->
       (k <= n - i + 1) => Vec n a -> Vec k a
bad i k xs = slice i k xs

main :: IO ()
main = return ()
