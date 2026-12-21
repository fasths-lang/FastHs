module Data.List.NonEmpty
  ( NonEmpty(..)
  , map
  , intersperse
  , scanl
  , scanr
  , scanl1
  , scanr1
  , transpose
  , sortBy
  , sortWith
  , length
  , head
  , tail
  , last
  , init
  , (<|)
  , cons
  , unfoldr
  , sort
  , reverse
  , inits
  , tails
  , iterate
  , repeat
  , cycle
  , take
  , drop
  , splitAt
  , takeWhile
  , dropWhile
  , span
  , break
  , filter
  , partition
  , group
  , groupBy
  , groupWith
  , isPrefixOf
  , nub
  , nubBy
  , (!!)
  , zip
  , zipWith
  , unzip
  , fromList
  , toList
  , nonEmpty
  , xor
  ) where
import FastPrelude hiding (map, scanl, scanr, length, head, tail, last, init, reverse, take, drop, splitAt, takeWhile, dropWhile, span, break, filter, (!!), zip, zipWith, unzip, toList)
import qualified FastPrelude as FP
import qualified Data.List as L

infixr 5 <|

head :: NonEmpty a -> a
head (a :| _) = a

tail :: NonEmpty a -> [a]
tail (_ :| as) = as

last :: NonEmpty a -> a
last (a :| []) = a
last (_ :| as) = FP.last as

init :: NonEmpty a -> [a]
init (_ :| []) = []
init (a :| as) = a : FP.init as

(<|) :: a -> NonEmpty a -> NonEmpty a
a <| (b :| bs) = a :| (b : bs)

cons :: a -> NonEmpty a -> NonEmpty a
cons = (<|)

fromList :: [a] -> NonEmpty a
fromList (a:as) = a :| as
fromList []     = error "NonEmpty.fromList: empty list"

toList :: NonEmpty a -> [a]
toList (a :| as) = a : as

nonEmpty :: [a] -> Maybe (NonEmpty a)
nonEmpty []     = Nothing
nonEmpty (a:as) = Just (a :| as)

map :: (a -> b) -> NonEmpty a -> NonEmpty b
map f (a :| as) = f a :| FP.map f as

length :: NonEmpty a -> Int
length (_ :| as) = 1 + FP.length as

reverse :: NonEmpty a -> NonEmpty a
reverse = fromList . FP.reverse . toList

intersperse :: a -> NonEmpty a -> NonEmpty a
intersperse sep (a :| as) = a :| case as of { [] -> []; _ -> sep : L.intersperse sep as }

scanl :: (b -> a -> b) -> b -> NonEmpty a -> NonEmpty b
scanl f z (a :| as) = z :| FP.scanl f (f z a) as

scanr :: (a -> b -> b) -> b -> NonEmpty a -> NonEmpty b
scanr f z xs = fromList (FP.scanr f z (toList xs))

scanl1 :: (a -> a -> a) -> NonEmpty a -> NonEmpty a
scanl1 f (a :| as) = fromList (L.scanl1 f (a : as))

scanr1 :: (a -> a -> a) -> NonEmpty a -> NonEmpty a
scanr1 f (a :| as) = fromList (L.scanr1 f (a : as))

transpose :: NonEmpty (NonEmpty a) -> NonEmpty (NonEmpty a)
transpose xss = fromList (FP.map fromList (L.transpose (FP.map toList (toList xss))))

sortBy :: (a -> a -> Ordering) -> NonEmpty a -> NonEmpty a
sortBy cmp = fromList . L.sortBy cmp . toList

sort :: Ord a => NonEmpty a -> NonEmpty a
sort = sortBy compare

sortWith :: Ord o => (a -> o) -> NonEmpty a -> NonEmpty a
sortWith f = sortBy (\x y -> compare (f x) (f y))

unfoldr :: (a -> (b, Maybe a)) -> a -> NonEmpty b
unfoldr f a =
  let (b, ma) = f a
  in b :| case ma of
            Nothing -> []
            Just a' -> toList (unfoldr f a')

inits :: NonEmpty a -> NonEmpty [a]
inits = fromList . L.inits . toList

tails :: NonEmpty a -> NonEmpty [a]
tails = fromList . L.tails . toList

iterate :: (a -> a) -> a -> NonEmpty a
iterate _ _ = error "Data.List.NonEmpty.iterate: infinite list in strict dialect"

repeat :: a -> NonEmpty a
repeat _ = error "Data.List.NonEmpty.repeat: infinite list in strict dialect"

cycle :: NonEmpty a -> NonEmpty a
cycle _ = error "Data.List.NonEmpty.cycle: infinite list in strict dialect"

take :: Int -> NonEmpty a -> [a]
take n = FP.take n . toList

drop :: Int -> NonEmpty a -> [a]
drop n = FP.drop n . toList

splitAt :: Int -> NonEmpty a -> ([a], [a])
splitAt n = FP.splitAt n . toList

takeWhile :: (a -> Bool) -> NonEmpty a -> [a]
takeWhile p = FP.takeWhile p . toList

dropWhile :: (a -> Bool) -> NonEmpty a -> [a]
dropWhile p = FP.dropWhile p . toList

span :: (a -> Bool) -> NonEmpty a -> ([a], [a])
span p = FP.span p . toList

break :: (a -> Bool) -> NonEmpty a -> ([a], [a])
break p = FP.break p . toList

filter :: (a -> Bool) -> NonEmpty a -> [a]
filter p = FP.filter p . toList

partition :: (a -> Bool) -> NonEmpty a -> ([a], [a])
partition p = L.partition p . toList

group :: Eq a => [a] -> [NonEmpty a]
group = groupBy (==)

groupBy :: (a -> a -> Bool) -> [a] -> [NonEmpty a]
groupBy eq xs = FP.map fromList (L.groupBy eq xs)

groupWith :: Eq b => (a -> b) -> [a] -> [NonEmpty a]
groupWith f = groupBy (\x y -> f x == f y)

isPrefixOf :: Eq a => [a] -> NonEmpty a -> Bool
isPrefixOf xs = L.isPrefixOf xs . toList

nub :: Eq a => NonEmpty a -> NonEmpty a
nub = fromList . L.nub . toList

nubBy :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty a
nubBy eq = fromList . L.nubBy eq . toList

(!!) :: NonEmpty a -> Int -> a
xs !! i = toList xs FP.!! i

zip :: NonEmpty a -> NonEmpty b -> NonEmpty (a, b)
zip (a :| as) (b :| bs) = (a, b) :| FP.zip as bs

zipWith :: (a -> b -> c) -> NonEmpty a -> NonEmpty b -> NonEmpty c
zipWith f (a :| as) (b :| bs) = f a b :| FP.zipWith f as bs

unzip :: NonEmpty (a, b) -> (NonEmpty a, NonEmpty b)
unzip ((a, b) :| abs') =
  let (as, bs) = FP.unzip abs'
  in (a :| as, b :| bs)

xor :: NonEmpty Bool -> Bool
xor (a :| as) = FP.foldl (\x y -> x /= y) a as
