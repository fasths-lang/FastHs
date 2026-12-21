module Main where

-- A map makes a snapshot before a later stage can write through a
-- captured alias. Eliminating that boundary used to produce 193.
smash :: [Int] -> Int -> Int -> Int
smash xs acc x =
  let b = primListPoke xs 1 9
  in 10*acc+x+primPackedAt b 1-9

observe :: [Int] -> Int
observe xs = foldl (smash xs) 0 (map id xs)

right :: [Int] -> Int
right xs = foldr (\x a -> smash xs a x) 0 (filter (\x -> x > 0) xs)

changed :: [Int] -> Int
changed xs = sum (map (smash xs 0) (map (\x -> x+1) xs))

main :: IO ()
main = withRegion 65536 $ do
  printInt (observe [1..3])
  printInt (right [1..3])
  printInt (changed [1..3])
