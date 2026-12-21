module Main where
import Data.Sized

both :: Vec n Int -> Vec m Int -> (Vec n Int, Vec (m+n) Int)
both xs ys =
  let loop flag a b spare = case flag of
        Just i -> loop Nothing a b (append spare spare)
        Nothing -> (a, append b b)
  in loop (Just 1) xs ys ys

main :: IO ()
main = return ()
