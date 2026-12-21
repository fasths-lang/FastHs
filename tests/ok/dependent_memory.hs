module Main where
sweep :: Int -> Int -> [Int] -> [Int]
sweep m n xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let p = j*m+i
                            v = primPackedAt buf p
                        in cols (j+1) (primListPoke buf p (v+i-j))
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

cube :: Int -> Int -> Int -> [Int] -> [Int]
cube m n h xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let layers k a =
                              if k >= h then a
                              else let p = (k*n+j)*m+i
                                       v = primPackedAt a p
                                   in layers (k+1) (primListPoke a p (v+i-j+3*k))
                        in cols (j+1) (layers 0 buf)
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

tensor :: Int -> Int -> Int -> Int -> [Int] -> [Int]
tensor m n h d xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let layers k a =
                              if k >= h then a
                              else let bands l b =
                                         if l >= d then b
                                         else let p = ((j*h+k)*m+i)*d+l
                                                  v = primPackedAt b p
                                              in bands (l+1) (primListPoke b p (v+i-j+k-l))
                                   in layers (k+1) (bands 0 a)
                        in cols (j+1) (layers 0 buf)
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

transposeCopy :: Int -> Int -> [Int] -> [Int]
transposeCopy m n xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let p = m*n+(j*m+i)
                            v = primPackedAt buf (i*n+j)
                        in cols (j+1) (primListPoke buf p v)
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

-- Each write can change the source for a later iteration.
overlap :: Int -> Int -> [Int] -> [Int]
overlap m n xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let p = j*m+i
                            v = primPackedAt buf (i*n+j)
                        in cols (j+1) (primListPoke buf p (v+1))
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

neighbor :: Int -> Int -> [Int] -> [Int]
neighbor m n xs =
  let rows i arr =
        if i >= m then arr
        else let cols j buf =
                   if j >= n then buf
                   else let p = j*m+i
                            v = primPackedAt buf (p+1)
                        in cols (j+1) (primListPoke buf p (v+1))
             in rows (i+1) (cols 0 arr)
  in rows 0 xs

make :: Int -> [Int]
make n =
  let fill i a = if i >= n then a else fill (i+1) (primListPoke a i (2*i+3))
  in fill 0 (primListAlloc n)

checksum :: Int -> [Int] -> Int
checksum n xs =
  let go i s = if i >= n then s else go (i+1) (s+(i+1)*primPackedAt xs i)
  in go 0 0

copyTest :: Int -> Int -> Int
copyTest m n = checksum (2*m*n) (transposeCopy m n (make (2*m*n)))

main :: IO ()
main = withRegion 8388608 $ do
  m <- readInt
  n <- readInt
  h <- readInt
  d <- readInt
  let p = m*n
  printInt (checksum p (sweep m n (make p)))
  printInt (checksum (p*h) (cube m n h (make (p*h))))
  printInt (checksum (p*h*d) (tensor m n h d (make (p*h*d))))
  printInt (checksum p (overlap m n (make p)))
  printInt (checksum (p+1) (neighbor m n (make (p+1))))
  printInt (copyTest 35 7)
  printInt (copyTest 19 128)
  printInt (copyTest 13 256)
  printInt (copyTest 11 512)
