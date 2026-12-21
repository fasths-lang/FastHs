module Main where

residue :: Int -> Int
residue i = rem (5*i+2) 3

reduce :: Int -> Int -> Int -> Int
reduce lo hi seed =
  foldl (+) seed (map (\x -> x*x+1) (filter (\x -> x /= 1) (map residue [lo..hi])))

ordered :: Int -> Int
ordered hi =
  foldl (\s x -> s*7+x) 2 (map (\x -> x+1) (filter (\x -> x /= 1) (map residue [0..hi])))

trial :: Int -> Int -> Bool
trial lo hi =
  let go i s =
        let x = residue i
            t = if x /= 1 then s+(x*x+1) else s
        in if i == hi then t else go (i+1) t
      seed = maxBound-3 :: Int
  in reduce lo hi seed == (if lo > hi then seed else go lo seed)

main :: IO ()
main = withRegion 1048576 $ do
  print (all (\lo -> all (\len -> trial lo (lo+len-1)) [0..25]) [-9,-1,0,1,2,7,16])
  print (trial (maxBound-13) maxBound && trial minBound (minBound+11))
  print (trial (quot maxBound 5 - 6) (quot maxBound 5 + 7))
  print (trial 19 100021)
  print (ordered 8 == foldl (\s x -> s*7+x) 2 [3,1,3,1,3,1])
