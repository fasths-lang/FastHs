module PackedLists where

grow :: Int -> [Int]
grow n =
  let go i xs = if i > n then xs else go (i + 1) (snoc xs i)
  in go 1 []

digits :: [Int] -> Int
digits = foldl (\n x -> n * 10 + x) 0

main :: IO ()
main = do
  -- Capacities 1, 2, 4 and 8 fit exactly in this region.
  withRegion 216 (printInt (sum (grow 5)))
  -- One array per sized producer, geometric filter buffer, reverse view.
  withRegion 24576 $ do
    let xs = map (\x -> x * 3) [1..1000]
    printInt (sum (reverse (filter (\x -> x `rem` 2 == 0) xs)))
  withRegion 65536 $ do
    let prefix = grow 5
        left = snoc prefix 6
        right = snoc prefix 9
        suffix = tail prefix
    printInt (digits prefix)
    printInt (digits left)
    printInt (digits right)
    printInt (digits (snoc suffix 8))
    printInt (digits (snoc (tail (reverse suffix)) 7))
    let mixed = 0 : (1 : suffix)
    printInt (digits (reverse mixed))
    printInt (length mixed)
    printInt (digits (snoc mixed 9))
    let nested = map (\x -> (strAppend "v" (showInt x), [x..x+1])) [1..3]
    putStrLn (strConcat (map fst (reverse nested)))
    printInt (sum (map (\p -> sum (snd p)) nested))
    let fs = map (\x -> if x then (1.5 :: Float) else 2.5) (snoc [True, False] True)
    printFloat (sum (reverse fs))
    printInt (length (filter (\x -> x > 7) prefix))
    printInt (length (tail (snoc [] 3)))
    printInt (digits (reverse (reverse (tail (reverse [1..5])))))
    r <- withRegion 4096 (return (digits (snoc (tail left) 4)))
    printInt r
    printInt (digits left)
