module PreludeApiTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

main :: IO ()
main = withRegion (1024 * 1024) $ do
  let n1 = fromInteger 5 + negate (-3) + (10 - 2) * (9 `quot` 2) + (10 `rem` 3) + max 4 7 + min 4 7 + abs (-6)
      n2 = andI 15 6 + orI 8 4 + xorI 10 12 + shlI 1 4 + shrI 32 2
      n3 = b2i (1 == 1 && 1 /= 2 && 1 < 2 && 2 <= 2 && 3 > 2 && 3 >= 3 && (False || True) && not False && otherwise)
      n4 = id (const (flip (-) 3 10) 99) + ((+ 1) . (* 2) $ 5) + fst (3, 4) + snd (3, 4)
      mVal = case Just 1 of { Just x -> x; Nothing -> 0 }
      eVal = case (Left 2 :: Either Int Int) of { Left a -> a; Right b -> b }
      oVal = case strCmp "a" "b" of { LT -> 1; EQ -> 2; GT -> 3 }
      n5 = mVal + eVal + oVal
      n6 = ord (chr 65) + b2i (isDigit '5' && isUpper 'A' && isLower 'a' && isAlpha 'Z' && isAlphaNum '9' && isSpace ' ')
      s  = strConcat [fromString "hi", strAppend "_" (showInt 42)]
      n7 = strLen s + ord (strAt s 0) + b2i (strEq (strSlice s 3 2) "42" && strEq (strFromChars (strToChars s)) s && strNull "")
      n8 = sum (enumFromTo 1 4) + sum (enumFromThenTo 1 3 7)
      n9 = sum (reverse (map (+ 1) (filter (> 1) [1, 2, 3])))
      n10 = foldl (+) 0 [1, 2, 3] + foldr (\a b -> b * 10 + a) 0 [1, 2, 3]
      n11 = length ([1, 2] ++ [3]) + length (concat [[1], [2, 3]]) + length (concatMap (\x -> [x, x]) [1, 2])
      (xs, ys) = unzip (zip [1, 2] [3, 4])
      n12 = sum (zipWith (+) xs ys)
      n13 = b2i (null ([] :: [Int])) + head [10, 20] + length (tail [10, 20, 30]) + last [1, 2, 9] + length (init [1, 2, 9])
      (a, b) = splitAt 2 [1, 2, 3, 4]
      n14 = sum (take 2 [5, 6, 7]) + sum (drop 2 [5, 6, 7]) + sum a + sum b
      (c, d) = span (< 3) [1, 2, 3, 4]
      n15 = sum c + sum d + length (takeWhile (< 3) [1, 2, 3]) + length (dropWhile (< 3) [1, 2, 3])
      n16 = sum (replicate 4 3) + b2i (and [True, True] && or [False, True] && any (== 2) [1, 2] && all (> 0) [1, 2] && elemBy (==) 2 [1, 2])
      n17 = case lookupBy (==) 2 [(1, 10), (2, 20)] of { Just v -> v; Nothing -> 0 }
  printInt (n1 + n2 + n3 + n4 + n5 + n6 + n7)
  printInt (n8 + n9 + n10 + n11 + n12 + n13 + n14 + n15 + n16 + n17)
  r <- newRef 10
  writeRef r 25
  rv <- readRef r
  printInt rv
  mapM_ (\_ -> return ()) [1, 2]
  forM_ [1, 2] (\_ -> return ())
  when True (putStr "ok")
  unless False (putChar '\n')
  putInt 7
  putStrLn ""
  _ <- getArgs
  mTmp <- getEnv "TMPDIR"
  let dir = case mTmp of { Just td -> td; Nothing -> "/tmp" }
      fp  = strAppend dir "/fasths_prelude_api_test.txt"
  fd <- openOut fp
  hPutStr fd "ab"
  hPutStrLn fd "c"
  hPutInt fd 9
  hClose fd
  ex <- fileExists fp
  content <- readFile fp
  child <- getEnv "FASTHS_TEST_CHILD"
  rc <- system [case child of { Just p -> p; Nothing -> panic "missing test child" }]
  printInt (b2i ex + strLen content + rc)
  if False
    then do
      ePutStr ""
      ePutStrLn ""
      x <- readInt
      printInt x
      _ <- IO (unIO (return (0 :: Int)))
      exitWith (panic "never")
    else return ()
