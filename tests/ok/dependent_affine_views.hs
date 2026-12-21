module Main where

blend :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> [Int] -> [Int] -> [Int] -> [Int]
blend lo hi sx ox sy oy sz oz xs ys zs =
  let go i buf =
        if i >= hi then buf
        else let a = primPackedAt xs (i*sx+ox)
                 b = primPackedAt ys (oy+sy*i)
             in go (i+1) (primListPoke buf (i*sz+oz) (b-a))
  in go lo zs

-- A plane contains rows of different lengths. Overlap between planes
-- is observable, so only the innermost loop can be batched.
wedge :: Int -> [Int] -> [Int] -> [Int]
wedge n xs ys =
  let plane p out =
        if p >= n then out
        else let row r acc =
                   if r > p then acc
                   else let base = p*n+r
                            top = base+r
                            col i buf =
                              if i >= r then buf
                              else let a = primPackedAt xs (top-i)
                                   in col (i+1) (primListPoke buf (base+i) a)
                        in row (r+1) (col 0 acc)
             in plane (p+1) (row 0 out)
  in plane 0 ys
make :: Int -> [Int]
make n =
  let fill i a = if i >= n then a else fill (i+1) (primListPoke a i (2*i+3))
  in fill 0 (primListAlloc n)

checksum :: Int -> [Int] -> Int
checksum n xs =
  let go i s = if i >= n then s else go (i+1) (s+(i+1)*primPackedAt xs i)
  in go 0 0

main :: IO ()
main = withRegion 8388608 $ do
  n <- readInt
  let k = 2*n+3
      a = make k
      b = make k
      c = make k
      d = make (n*n+n)
  printInt (checksum k (blend 1 n 2 0 (-1) n 2 1 a a a))
  printInt (checksum k (blend 0 n 2 0 0 n 2 1 b (make k) b))
  printInt (checksum k (blend 0 n 1 0 1 1 1 2 (make k) (make k) (make k)))
  printInt (checksum k (blend 0 n (-1) n (-1) (n+1) (-1) (n+2) (make k) (make k) (make k)))
  printInt (checksum k (blend 0 n 1 0 2 0 1 1 c (make k) c))
  printInt (checksum (n*n+n) (wedge n d d))
  printInt (checksum (n*n+n) (wedge n (make (n*n+n)) (make (n*n+n))))
