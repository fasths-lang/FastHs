module RecordsTest where

data Point = Point { px, py :: !Int } deriving (Eq, Ord, Show)

data Pair a b = Pair { fstP :: a, sndP :: b } deriving (Eq, Show)

data Shape
  = Empty
  | Circle { tag :: Int, radius :: Double }
  | Rect   { tag :: Int, width :: Double, height :: Double }
  deriving (Eq, Show)

data Node
  = Leaf
  | Node { nVal :: Int, nLeft :: Node, nRight :: Node }
  deriving (Eq, Show)

newtype Age = Age { unAge :: Int } deriving (Eq, Ord, Show)
newtype Wrap = Wrap { unWrap :: Int }

mkPoint :: Int -> Int -> Point
mkPoint a b = Point { py = b, px = a }

sumPoint :: Point -> Int
sumPoint Point { py = b, px = a } = a + b

onlyY :: Point -> Int
onlyY Point { py = y } = y

isPoint :: Point -> Bool
isPoint Point {} = True

isEmptyShape :: Shape -> Bool
isEmptyShape Empty {} = True
isEmptyShape _        = False

treeSum :: Node -> Int
treeSum Leaf = 0
treeSum Node { nVal = v, nLeft = l, nRight = r } = v + treeSum l + treeSum r

main :: IO ()
main = withRegion 65536 $ do
  let p0 = mkPoint 10 20
      px = 99
      p1 = Point { px = px, py = 1 }
      p2 = p0 { px = 42 }
      p3 = (mkPoint 3 4) { px = 5 } { py = 6 }
  putStrLn (show p0)
  putStrLn (show p1)
  putStrLn (show p2)
  putStrLn (show p3)
  printInt (px + RecordsTest.px p0 + py p0)
  printInt (sumPoint p2)
  printInt (onlyY p3)
  putStrLn (show (isPoint p0, map RecordsTest.px [p0, p1, p2]))

  -- Polymorphic type-changing record update
  let pr0 = Pair { fstP = (1 :: Int), sndP = "hi" }
      pr1 = pr0 { fstP = True }
  putStrLn (show pr0)
  putStrLn (show pr1)

  -- Multi-constructor records
  let c0 = Circle { tag = 1, radius = 2.5 }
      r0 = Rect { tag = 2, width = 3.0, height = 4.0 }
      e0 = Empty {}
      c1 = c0 { tag = 7, radius = 5.0 }
      r1 = r0 { tag = 8 }
  putStrLn (show (e0, isEmptyShape e0, isEmptyShape c0))
  putStrLn (show c1)
  putStrLn (show r1)
  printInt (tag c1 + tag r1)

  -- Recursive boxed record ADT
  let t = Node { nVal = 10, nLeft = Node { nVal = 3, nLeft = Leaf, nRight = Leaf }, nRight = Leaf }
      t2 = t { nVal = 20 }
  putStrLn (show t2)
  printInt (treeSum t2)

  -- Derived and un-derived newtype records
  let a0 = Age { unAge = 30 }
      a1 = a0 { unAge = 31 }
      w0 = Wrap { unWrap = 7 }
      w1 = w0 { unWrap = 8 }
  putStrLn (show (a0, a1, unAge a1))
  printInt (case a1 of { Age { unAge = n } -> n })
  printInt (unWrap w0 + unWrap w1)
