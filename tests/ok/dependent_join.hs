module Main where
joined :: Int -> Int -> Int
joined x y =
  let i = if y < 0 then andI x 3 else 4 + andI x 3
  in ord (strAt "abcdefgh" i)
checked :: Str -> Int -> Bool -> Int
checked s i b =
  let a = if b then ord (strAt s i) + 3 else ord (strAt s i) - 4
  in a + ord (strAt s i)
partial :: Str -> Int -> Bool -> Int
partial s i b =
  let a = if b then ord (strAt s i) else 3
  in a + ord (strAt s i)
data Side = Zero | One | Other
side :: Int -> Side
side y = if y == 0 then Zero else if y == 1 then One else Other

switched :: Int -> Int -> Int
switched x y =
  let i = case side y of
        Zero -> andI x 1
        One -> 2 + andI x 1
        _ -> if x < 0 then 4 else 5
  in ord (strAt "abcdef" i)

changing :: Str -> Int -> Int -> Int
changing s i count =
  let loop j k = if k <= 0 then ord (strAt s j) else
                   let a = ord (strAt s j)
                   in if a > 0 then loop (j+1) (k-1) else a
  in loop i count

main :: IO ()
main = do
  x <- readInt
  y <- readInt
  printInt (joined x y)
  printInt (checked "abc" x (y > 0))
  printInt (partial "abc" x (y > 0))
  printInt (switched x y)
  printInt (changing "abcd" x y)
