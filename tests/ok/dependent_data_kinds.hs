module Main where
data Format = Pixels | Samples deriving (Eq, Show)
data Pixels = Ordinary
data Frame (f :: Format) a where
  Image :: a -> Frame Pixels a
  Audio :: a -> Frame Samples a
image :: Frame Pixels Pixels -> Int
image (Image Ordinary) = 5

data Gate (b :: Bool) where
  Open :: Gate True
  Closed :: Gate False

gate :: foreach (b :: Bool) -> Gate b
gate b = if b then Open else Closed

invert :: foreach (b :: Bool) -> Gate b
invert b = if not b then Closed else Open

readOpen :: Gate True -> Int
readOpen Open = 3
readClosed :: Gate False -> Int
readClosed Closed = 2

data Direction (o :: Ordering) where
  Down :: Direction LT
  Hold :: Direction EQ
  Up :: Direction GT
direction :: foreach (o :: Ordering) -> Direction o
direction LT = Down
direction EQ = Hold
direction GT = Up
readUp :: Direction GT -> Int
readUp Up = 1

main :: IO ()
main = withRegion 65536 $ do
  printInt (image (Image Ordinary))
  printInt (readOpen (gate True))
  printInt (readClosed (invert False))
  printInt (readUp (direction GT))
