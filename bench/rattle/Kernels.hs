-- All arrays are private 64-bit packed buffers. Keep the input generator
-- and loop order in sync with src/main.rs. No library-specific FFI kernels.
module Main where

import qualified Data.Vector as V
import Data.List (sort)

values :: Int -> (Int -> a) -> [a]
values n f = V.toList (V.generate n f)

xAt :: Int -> Int
xAt i = rem (7919*i+73) 65521

yAt :: Int -> Int
yAt i = rem (24593*i+53) 131071

collatz :: Int -> Int
collatz n =
  let steps x k =
        if x == 1 then k
        else if even x then steps (quot x 2) (k+1)
             else steps (3*x+1) (k+1)
      go i best = if i == 0 then best else go (i-1) (max best (steps i 0))
  in go n 0

euclid :: Int -> Int
euclid n =
  let g a b = if b == 0 then a else g b (rem a b)
      go i s = if i == n then s else go (i+1) (s+g (xAt i+1) (yAt i+1))
  in go 0 0

sieve :: Int -> Int
sieve n =
  let strike i j buf = if j > n then buf else strike i (j+i) (primListPoke buf j 1)
      loop i count buf =
        if i > n then count
        else if primPackedAt buf i /= 0 then loop (i+1) count buf
        else loop (i+1) (count+1) (strike i (i*i) buf)
  in loop 2 0 (values (n+1) (\_ -> 0))

dot :: Int -> Int
dot n =
  let a = values n xAt
      b = values n yAt
      go i s = if i == n then s else go (i+1) (s+primPackedAt a i*primPackedAt b i)
  in go 0 0

checksum :: Int -> [Int] -> Int
checksum n a =
  let go i s = if i == n then s else go (i+1) (s+(i+1)*primPackedAt a i)
  in go 0 0

hist :: Int -> Int
hist n =
  let go i b =
        if i == n then checksum 256 b
        else let j = andI (xAt i) 255
             in go (i+1) (primListPoke b j (primPackedAt b j+1))
  in go 0 (values 256 (\_ -> 0))

edit :: Int -> Int
edit n =
  let a = values n (\i -> andI (xAt i) 15)
      b = values n (\i -> andI (yAt i) 15)
      cols j x diag left row =
        if j > n then row
        else let top = primPackedAt row j
                 cost = if x == primPackedAt b (j-1) then 0 else 1
                 cell = min (diag+cost) (1+min left top)
             in cols (j+1) x top cell (primListPoke row j cell)
      rows i row =
        if i > n then primPackedAt row n
        else rows (i+1) (cols 1 (primPackedAt a (i-1)) (i-1) i (primListPoke row 0 i))
  in rows 1 (values (n+1) id)

-- Bounded integer inputs make every binary64 product and sum exact.
matrix :: Int -> Int
matrix n =
  let a = values (n*n) (\i -> fromIntegral (andI (xAt i) 31) :: Double)
      b = values (n*n) (\i -> fromIntegral (andI (yAt i) 31) :: Double)
      cols i k j x c =
        if j == n then c
        else let t = i*n+j
                 v = primPackedAt c t+x*primPackedAt b (k*n+j)
             in cols i k (j+1) x (primListPoke c t v)
      inner i k c =
        if k == n then c
        else inner i (k+1) (cols i k 0 (primPackedAt a (i*n+k)) c)
      rows i c = if i == n then c else rows (i+1) (inner i 0 c)
      out = rows 0 (values (n*n) (\_ -> 0.0))
      go i acc = if i == n*n then truncate acc else go (i+1) (acc+primPackedAt out i)
  in go 0 0

sorted :: Int -> Int
sorted n = checksum n (V.toList (V.fromList (sort (values n xAt))))

integral :: Int -> Int
integral n =
  let step = 1/fromIntegral n :: Double
      go i s =
        if i == n then truncate (1.0e9*(s*step))
        else let x = (fromIntegral i+0.5)*step in go (i+1) (s+4/(1+x*x))
  in go 0 0

pipeline :: Int -> Int
pipeline n = sum (map (\x -> x*x+3) (filter (\x -> andI x 3 /= 0) (map xAt [0..n-1])))

search :: Int -> Int
search n =
  let a = values n (\i -> 3*i+1)
      lower x lo hi =
        if lo == hi then lo
        else let mid = lo+quot (hi-lo) 2
             in if primPackedAt a mid < x then lower x (mid+1) hi else lower x lo mid
      go i s = if i == n then s else go (i+1) (s+lower (rem (i*7919+73) (3*n)) 0 n)
  in go 0 0

main :: IO ()
main = withRegion 536870912 $ do
  args <- getArgs
  let job = read (strToChars (head args)) :: Int
      n = read (strToChars (args !! 1)) :: Int
  if n < 1 || n > 32000000 || (job == 6 && n > 1024) then panic "invalid size" else return ()
  printInt (case job of
    0 -> collatz n
    1 -> euclid n
    2 -> sieve n
    3 -> dot n
    4 -> hist n
    5 -> edit n
    6 -> matrix n
    7 -> sorted n
    8 -> integral n
    9 -> pipeline n
    10 -> search n
    _ -> panic "invalid workload")
