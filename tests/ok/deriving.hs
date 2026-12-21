module Deriving where
import DerivingSupport.Models
import qualified DerivingSupport.Models as M

data Pair a b = Pair a b deriving (Eq, Ord, Show, Bounded)
data Payload = Payload (Bool, Str, Double, [Maybe Int]) deriving (Eq, Ord, Show)
data Singleton = Only deriving (Bounded, Enum, Eq, Show)
newtype Legacy = Legacy Int deriving ()

data StopComparison = StopComparison
instance Eq StopComparison where
  _ == _ = panic "evaluated a later field"
data Fields = Fields Int StopComparison deriving Eq

class Key a where
  key :: a -> Bool
instance Key Int where
  key _ = True
data Ranked a = Ranked a deriving Ord
instance (Eq a, Key a) => Eq (Ranked a) where
  (==) (Ranked a) (Ranked b) = key a && a == b

sameTree :: Eq a => Tree a -> Tree a -> Bool
sameTree x y = x == y

sameNested :: Nested (Int -> Int) -> Bool
sameNested x = x == x

sameFirst :: Eq b => First a b -> First a b -> Bool
sameFirst x y = x == y

main = withRegion 65536 $ do
  let t = Branch (Leaf (Age (-1))) (Leaf (Age 3))
  putStrLn (show t)
  putStrLn (show (sameTree t t, t /= Leaf (Age (-1))))
  putStrLn (show (compare (Leaf (Age 100)) t, compare (Pair 1 5) (Pair 1 3)))
  putStrLn (show [M.Red..maxBound])
  putStrLn (show [Blue,Green..Red])
  putStrLn (show (fromEnum Green, toEnum 2 :: Color, succ Red, pred Blue))
  putStrLn (show (minBound :: Pair Color Bool, maxBound :: Age))
  putStrLn (show (sameNested (Nested Phantom), sameFirst (First (Stop True)) (First (More (First (Stop True))))))
  let payload = Payload (False, "a\n", 1.25, [Nothing, Just (-2)])
  putStrLn (show payload)
  putStrLn (show (payload == payload, payload <= payload))
  putStrLn (show (minBound == Only, fromEnum Only))
  putStrLn (show (Ranked (1 :: Int) < Ranked 2))
  putStrLn (show (Fields 1 StopComparison == Fields 2 StopComparison))
  printInt (case Legacy 4 of { Legacy n -> n })
  putStrLn (show (Just (Right (Age 4)) :: Maybe (Either Int Age)))
  putStrLn (show ([9223372036854775806,9223372036854775807..9223372036854775807] :: [Int]))
