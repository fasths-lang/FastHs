module Main where

grid :: Int -> Int -> Int -> Int -> Int -> Int -> Int
grid start end lo hi salt seed =
  let outer i s =
        if i >= end then s
        else let inner j a =
                   if j >= hi then a
                   else inner (j+1) (a + xorI (i*salt) (j+7))
             in outer (i+1) (inner lo s)
  in outer start seed

backwards :: Int -> Int -> Int -> Int -> Int -> Int -> Int
backwards start end lo hi salt seed =
  let outer i s =
        if i <= start then s
        else let inner j a =
                   if j <= lo then a
                   else inner (j-1) (xorI (orI (i*j+salt) (i+j*3) + j) a)
             in outer (i-1) (inner hi s)
  in outer end seed

carried :: Int -> Int -> Int -> Int
carried end hi seed =
  let outer i s =
        if i >= end then s
        else let inner j a =
                   if j >= hi then a
                   else inner (j+1) (a*3 + (i+j))
             in outer (i+1) (inner 0 s)
  in outer 0 seed

ragged :: Int -> Int -> Int
ragged end seed =
  let outer i s =
        if i >= end then s
        else let inner j a =
                   if j >= i then a
                   else inner (j+1) (a + i*j)
             in outer (i+1) (inner 0 s)
  in outer 0 seed

main :: IO ()
main = do
  start <- readInt
  end <- readInt
  lo <- readInt
  hi <- readInt
  salt <- readInt
  seed <- readInt
  printInt (grid start end lo hi salt seed)
  printInt (backwards start end lo hi salt seed)
  printInt (carried 5 3 seed)
  printInt (ragged 6 seed)
