module Main where

-- 1. Nested MultiWayIf layout & guards (GHC ParserMultiWayIf)
mwiNested :: Int -> Str
mwiNested x =
  if | x < 10 -> if | True -> "yes"
                    | False -> "no"
     | otherwise -> "maybe"

mwiInline :: Int
mwiInline = if | True -> if | False -> 1 | True -> 2

mwiInEqGuard :: Int -> Str
mwiInEqGuard x
  | x < 0 = if | x < (-10) -> "very-neg"
               | otherwise -> "neg"
  | otherwise = "non-neg"

mwiParen :: Int
mwiParen = (if | True -> 0)

-- 3. Symbolic record field names in derived Show/Read (GHC drvrun004)
data Hash = Hash { (#) :: Int } deriving (Eq, Show, Read)
data PairOp = PairOp { (<+>) :: Int, label :: Str } deriving (Eq, Show, Read)

-- 7. DatatypeContexts constructor thinning & deriving (GHC tcrun029)
data Color = Red | Black deriving (Eq, Ord, Show)
data Ord k => Tree k d
  = None
  | Node { color :: Color, key :: k, item :: d, left :: Tree k d, right :: Tree k d }
  deriving (Eq, Ord, Show)

insertTree k i t = (insert2 t) { color = Black }
  where
    insert2 None = Node { color = Red, key = k, item = i, left = None, right = None }

main :: IO ()
main = withRegion (16 * 1024 * 1024) $ do
  -- 1. MultiWayIf
  putStrLn (mwiNested 10)
  putStrLn (mwiNested 3)
  print mwiInline
  putStrLn (mwiInEqGuard (-20))
  putStrLn (mwiInEqGuard (-2))
  putStrLn (mwiInEqGuard 5)
  print mwiParen

  -- 2. scaleFloat saturation / no Int overflow (GHC T4381)
  print (scaleFloat 30000 (1.0 :: Double))
  print (scaleFloat (maxBound :: Int) (1.0 :: Double))
  print (scaleFloat (maxBound :: Int) (-1.0 :: Double))
  print (scaleFloat (maxBound :: Int) (2.0 ** 60.0 :: Double))
  print (scaleFloat (minBound :: Int) (1.0 :: Double))
  print (scaleFloat (minBound :: Int) (-1.0 :: Double))
  print (isNegativeZero (scaleFloat (minBound :: Int) (-1.0 :: Double)))
  print (scaleFloat (maxBound :: Int) (1.0 :: Float))
  print (scaleFloat (minBound :: Int) (-1.0 :: Float))

  -- 3. Symbolic record fields Show/Read round-trip
  let s1 = show (Hash 3)
      s2 = show (PairOp 7 "hi")
  putStrLn (strFromChars s1)
  print ((read s1 :: Hash) == Hash 3)
  putStrLn (strFromChars s2)
  print ((read s2 :: PairOp) == PairOp 7 "hi")

  -- 4. Negative zero -0 literal preservation (GHC T9238 / NegativeZero)
  print [isNegativeZero (0 :: Double), isNegativeZero (-0 :: Double), isNegativeZero (-0.0 :: Double)]
  print [isNegativeZero (0 :: Float), isNegativeZero (-0 :: Float), isNegativeZero (-0.0 :: Float)]
  let ds = [-0, 0] :: [Double]
  print (map isNegativeZero ds)
  print ((-0 :: Int) == 0)

  -- 5. Read special floats + realToFrac through Rational (GHC T3676)
  let specialNames = ["NaN", "Infinity", "-Infinity", "-0"]
      rdD = map (read :: String -> Double) specialNames
      rdF = map (read :: String -> Float) specialNames
      rD  = map (realToFrac :: Double -> Rational) rdD
      rF  = map (realToFrac :: Float -> Rational) rdF
  print rdD
  print rdF
  print (read "Just (-Infinity)" :: Maybe Double)
  print rD
  print (map (realToFrac :: Rational -> Double) rD)
  print rF
  print (map (realToFrac :: Rational -> Float) rF)

  -- 6. Show Str / Read Str for \0 (GHC StringStartsWithNull)
  let nulStr = "\0a" :: Str
  print nulStr
  print ((read (show nulStr) :: Str) == nulStr)

  -- 7. DatatypeContexts thinning + deriving (Eq, Ord, Show)
  print (insertTree 1 2 None)
  print (insertTree (1 :: Int) (2 :: Int) None == insertTree 1 2 None)
  print (compare None (insertTree (1 :: Int) (2 :: Int) None))
