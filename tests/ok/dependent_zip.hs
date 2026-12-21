module Main where
plus :: Int -> Int -> [Int] -> [Int] -> [Int]
plus lo hi xs ys =
  let go i buf = if i>=hi then buf else let a = primPackedAt xs i
                                            b = primPackedAt buf i
                                        in go (i+1) (primListPoke buf i (b+a))
  in go lo ys

triangle :: Int -> Int -> [Int] -> [Int] -> [Int]
triangle pitch n xs ys =
  let rows r arr =
        if r>=n then arr
        else let base = r*pitch
                 cols j buf =
                   if j>=r then buf
                   else let p = base+j
                            a = primPackedAt xs p
                            b = primPackedAt buf p
                        in cols (j+1) (primListPoke buf p (b-a))
             in rows (r+1) (cols 0 arr)
  in rows 0 ys
make :: Int -> [Int]
make n =
  let fill i a = if i >= n then a else fill (i+1) (primListPoke a i (2*i+3))
  in fill 0 (primListAlloc n)

checksum :: Int -> [Int] -> Int
checksum n xs =
  let go i s = if i >= n then s else go (i+1) (s+(i+1)*primPackedAt xs i)
  in go 0 0

combine :: Int -> Int -> [Int] -> [Int] -> [Int] -> [Int]
combine lo hi xs ys zs =
  let go i buf =
        if i >= hi then buf
        else let a = primPackedAt xs i
                 b = primPackedAt ys i
             in go (i+1) (primListPoke buf i (a*b))
  in go lo zs

copy :: Int -> [Int] -> [Int] -> [Int]
copy n xs ys =
  let go i buf =
        if i >= n then buf
        else go (i+1) (primListPoke buf i (primPackedAt xs i))
  in go 0 ys

-- A neighbor read may observe the preceding store.
prefix :: Int -> [Int] -> [Int] -> [Int]
prefix n xs ys =
  let go i buf =
        if i >= n then buf
        else let a = primPackedAt xs (i-1)
                 b = primPackedAt buf i
             in go (i+1) (primListPoke buf i (b+a))
  in go 1 ys

main :: IO ()
main = withRegion 8388608 $ do
  m <- readInt
  n <- readInt
  let k = m*n
      a = make (k+1)
      b = make (k+1)
      c = make (k+1)
      d = make k
      e = make k
  printInt (checksum k (plus m k (make k) (make k)))
  printInt (checksum k (triangle m n (make k) (make k)))
  printInt (checksum k (combine 1 k (make k) (make k) (make k)))
  printInt (checksum k (plus 0 k (primListSlice a 0 k) (primListSlice a 1 k)))
  printInt (checksum k (combine 0 k (make k) (primListSlice b 0 k) (primListSlice b 1 k)))
  printInt (checksum k (copy k (primListSlice c 0 k) (primListSlice c 1 k)))
  printInt (checksum k (plus 0 k d d))
  printInt (checksum k (prefix k e e))
