module LayoutCases where

-- 1. do containing case
f1 :: Int -> IO Int
f1 x = do
  y <- case x of
    0 -> return 1
    _ -> return 2
  return (y + 1)

-- 2. single-line let ... in ...
f2 :: Int -> Int
f2 x = let a = x + 1 in let b = a * 2 in b

-- 3. if/then/else inside do (aligned and indented)
f3 :: Bool -> IO Int
f3 b = do
  x <- if b
  then do
    return 10
  else do
    return 20
  if b then return x else return 0

-- 4. nested where
f4 :: Int -> Int
f4 x = g x
  where
    g y = h (y + 1)
      where
        h z = z * 2

-- 5. parens closing an implicit block
f5 :: Int -> (Int, Int)
f5 x = (let a = x + 1 in a, case x of 0 -> 1; _ -> 2)

f6 :: IO Int
f6 = do
  a <- (do
    return 1)
  b <- (case a of
    1 -> return 2
    _ -> return 3)
  return b

-- 6. let with nested case/where closed by in
f7 :: Int -> Int
f7 x =
  let y = case x of
        0 -> z
        _ -> x
        where z = 42
  in y + 1

-- 7. do with trailing where at same column
f8 :: Int -> IO Int
f8 x = do
  let y = x + helper
  return y
  where
    helper = 99
