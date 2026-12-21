module Data.List
  ( (++)
  , head
  , last
  , tail
  , init
  , null
  , length
  , map
  , reverse
  , intersperse
  , intercalate
  , transpose
  , subsequences
  , permutations
  , foldl
  , foldl'
  , foldl1
  , foldr
  , foldr1
  , concat
  , concatMap
  , and
  , or
  , any
  , all
  , sum
  , product
  , maximum
  , minimum
  , scanl
  , scanl1
  , scanr
  , scanr1
  , mapAccumL
  , mapAccumR
  , replicate
  , unfoldr
  , take
  , drop
  , splitAt
  , takeWhile
  , dropWhile
  , dropWhileEnd
  , span
  , break
  , stripPrefix
  , group
  , groupBy
  , inits
  , tails
  , isPrefixOf
  , isSuffixOf
  , isInfixOf
  , elem
  , notElem
  , lookup
  , find
  , filter
  , partition
  , (!!)
  , elemIndex
  , elemIndices
  , findIndex
  , findIndices
  , zip
  , zip3
  , zipWith
  , zipWith3
  , unzip
  , unzip3
  , lines
  , words
  , unlines
  , unwords
  , nub
  , nubBy
  , delete
  , deleteBy
  , (\\)
  , deleteFirstsBy
  , union
  , unionBy
  , intersect
  , intersectBy
  , sort
  , sortBy
  , sortOn
  , insert
  , insertBy
  , maximumBy
  , minimumBy
  , genericLength
  , genericTake
  , genericDrop
  , genericSplitAt
  , genericIndex
  , genericReplicate
  ) where

infix 5 \\

intersperse :: a -> [a] -> [a]
intersperse sep xs =
  let n = abs (primListSpan xs)
  in if n >= 2 then
       let buf0 = primListPoke (primListAlloc (2 * n - 1)) 0 (primPackedAt xs 0)
           go i b =
             if i >= n then b
             else
               let b1 = primListPoke b (2 * i - 1) sep
               in go (i + 1) (primListPoke b1 (2 * i) (primPackedAt xs i))
       in go 1 buf0
     else case xs of
            []     -> []
            [x]    -> [x]
            (x:rs) ->
              let go []     acc = reverse acc
                  go (y:ys) acc = go ys (y : sep : acc)
              in go rs [x]

intercalate :: [a] -> [[a]] -> [a]
intercalate sep xss = concat (intersperse sep xss)

transpose :: [[a]] -> [[a]]
transpose [] = []
transpose ([] : xss) = transpose xss
transpose ((x:xs) : xss) =
  let nonEmpty = filter (\ys -> not (null ys)) xss
      hs = map head nonEmpty
      ts = map tail nonEmpty
  in (x : hs) : transpose (xs : ts)

subsequences :: [a] -> [[a]]
subsequences [] = [[]]
subsequences (x:xs) =
  let subs = subsequences xs
  in subs ++ map (\s -> x : s) subs

insertEverywhere :: a -> [a] -> [[a]]
insertEverywhere x []     = [[x]]
insertEverywhere x (y:ys) = (x : y : ys) : map (\zs -> y : zs) (insertEverywhere x ys)

permutations :: [a] -> [[a]]
permutations []     = [[]]
permutations (x:xs) = concatMap (insertEverywhere x) (permutations xs)

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 _ []     = []
scanl1 f (x:xs) = scanl f x xs

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ [] = []
scanr1 f xs =
  case reverse xs of
    []     -> []
    (l:rs) ->
      let go _   []     acc = acc
          go cur (a:as) acc = let nxt = f a cur in go nxt as (nxt : acc)
      in go l rs [l]

mapAccumL :: (acc -> x -> (acc, y)) -> acc -> [x] -> (acc, [y])
mapAccumL f s0 xs0 =
  let go s []     acc = (s, reverse acc)
      go s (x:xs) acc = let (s', y) = f s x in go s' xs (y : acc)
  in go s0 xs0 []

mapAccumR :: (acc -> x -> (acc, y)) -> acc -> [x] -> (acc, [y])
mapAccumR f s0 xs0 =
  let go s []     acc = (s, acc)
      go s (x:xs) acc = let (s', y) = f s x in go s' xs (y : acc)
  in go s0 (reverse xs0) []

unfoldr :: (b -> Maybe (a, b)) -> b -> [a]
unfoldr f b0 =
  let go b acc =
        case f b of
          Nothing     -> reverse acc
          Just (a, c) -> go c (a : acc)
  in go b0 []

dropWhileEnd :: (a -> Bool) -> [a] -> [a]
dropWhileEnd p xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let go i = if i < 0 then []
                  else if p (primPackedAt xs i) then go (i - 1)
                  else primListSlice xs 0 (i + 1)
       in go (n - 1)
     else reverse (dropWhile p (reverse xs))

stripPrefix :: Eq a => [a] -> [a] -> Maybe [a]
stripPrefix [] ys = Just ys
stripPrefix (x:xs) (y:ys)
  | x == y    = stripPrefix xs ys
  | otherwise = Nothing
stripPrefix _ [] = Nothing

groupBy :: (a -> a -> Bool) -> [a] -> [[a]]
groupBy eq xs0 =
  let go [] acc = reverse acc
      go (x:xs) acc =
        let (ys, zs) = span (eq x) xs
        in go zs ((x : ys) : acc)
  in go xs0 []

group :: Eq a => [a] -> [[a]]
group = groupBy (==)

inits :: [a] -> [[a]]
inits xs =
  let go []     cur acc = reverse (reverse cur : acc)
      go (a:as) cur acc = go as (a : cur) (reverse cur : acc)
  in go xs [] []

tails :: [a] -> [[a]]
tails []         = [[]]
tails xs@(_:as)  = xs : tails as

isPrefixOf :: Eq a => [a] -> [a] -> Bool
isPrefixOf []     _      = True
isPrefixOf _      []     = False
isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys

isSuffixOf :: Eq a => [a] -> [a] -> Bool
isSuffixOf xs ys = isPrefixOf (reverse xs) (reverse ys)

isInfixOf :: Eq a => [a] -> [a] -> Bool
isInfixOf needle haystack = any (isPrefixOf needle) (tails haystack)

find :: (a -> Bool) -> [a] -> Maybe a
find _ []     = Nothing
find p (x:xs) = if p x then Just x else find p xs

partition :: (a -> Bool) -> [a] -> ([a], [a])
partition p xs0 =
  let go []     ts fs = (reverse ts, reverse fs)
      go (x:xs) ts fs = if p x then go xs (x : ts) fs else go xs ts (x : fs)
  in go xs0 [] []

findIndex :: (a -> Bool) -> [a] -> Maybe Int
findIndex p xs0 =
  let go _ []     = Nothing
      go i (x:xs) = if p x then Just i else go (i + 1) xs
  in go 0 xs0

findIndices :: (a -> Bool) -> [a] -> [Int]
findIndices p xs0 =
  let go _ []     acc = reverse acc
      go i (x:xs) acc = go (i + 1) xs (if p x then i : acc else acc)
  in go 0 xs0 []

elemIndex :: Eq a => a -> [a] -> Maybe Int
elemIndex x = findIndex (== x)

elemIndices :: Eq a => a -> [a] -> [Int]
elemIndices x = findIndices (== x)

nubBy :: (a -> a -> Bool) -> [a] -> [a]
nubBy eq xs0 =
  let go []     seen = reverse seen
      go (x:xs) seen = if elemBy eq x seen then go xs seen else go xs (x : seen)
  in go xs0 []

nub :: Eq a => [a] -> [a]
nub = nubBy (==)

deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy eq x xs0 =
  let go []     acc = reverse acc
      go (y:ys) acc = if eq x y then reverse acc ++ ys else go ys (y : acc)
  in go xs0 []

delete :: Eq a => a -> [a] -> [a]
delete = deleteBy (==)

deleteFirstsBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
deleteFirstsBy eq = foldl (flip (deleteBy eq))

(\\) :: Eq a => [a] -> [a] -> [a]
(\\) = deleteFirstsBy (==)

unionBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
unionBy eq xs ys = xs ++ foldl (flip (deleteBy eq)) (nubBy eq ys) xs

union :: Eq a => [a] -> [a] -> [a]
union = unionBy (==)

intersectBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
intersectBy eq xs ys = filter (\x -> elemBy eq x ys) xs

intersect :: Eq a => [a] -> [a] -> [a]
intersect = intersectBy (==)

insertBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy cmp x xs0 =
  let go []     acc = reverse (x : acc)
      go (y:ys) acc =
        case cmp x y of
          GT -> go ys (y : acc)
          _  -> reverse acc ++ (x : y : ys)
  in go xs0 []

insert :: Ord a => a -> [a] -> [a]
insert = insertBy compare

sortBy :: (a -> a -> Ordering) -> [a] -> [a]
sortBy _ [] = []
sortBy _ xs@[_] = xs
sortBy cmp xs =
  let toPacked ys =
        let m = abs (primListSpan ys)
        in if m /= 0 then
             let b0 = primListAlloc m
                 cp i b = if i >= m then (m, b) else cp (i + 1) (primListPoke b i (primPackedAt ys i))
             in cp 0 b0
           else
             let m0 = length ys
                 b0 = primListAlloc m0
                 cp _ [] b = (m0, b)
                 cp i (a:as) b = cp (i + 1) as (primListPoke b i a)
             in cp 0 ys b0
      (n, bufA0) = toPacked xs
  in if n <= 1 then xs
     else
       let -- Stable in-place insertion sort on [lo .. hi)
           insSortRun lo hi b0 =
             let shift start j key b =
                   if j <= lo then primListPoke b lo key
                   else
                     let prev = primPackedAt b (j - 1)
                     in case cmp prev key of
                          GT -> shift start (j - 1) key (primListPoke b j prev)
                          _  -> if j == start then b else primListPoke b j key
                 go i b = if i >= hi then b else go (i + 1) (shift i i (primPackedAt b i) b)
             in go (lo + 1) b0
           initRuns lo b =
             if lo >= n then b
             else
               let hi = if lo + 16 < n then lo + 16 else n
               in initRuns hi (insSortRun lo hi b)
           copyTail src idx end k d =
             if idx >= end then d
             else copyTail src (idx + 1) end (k + 1) (primListPoke d k (primPackedAt src idx))
           mergeRun src dst lo mid hi =
             let goBoth i j k a b d =
                   case cmp a b of
                     GT ->
                       let d1 = primListPoke d k b
                           j1 = j + 1
                       in if j1 >= hi then copyTail src (i + 1) mid (k + 2) (primListPoke d1 (k + 1) a)
                          else goBoth i j1 (k + 1) a (primPackedAt src j1) d1
                     _ ->
                       let d1 = primListPoke d k a
                           i1 = i + 1
                       in if i1 >= mid then copyTail src (j + 1) hi (k + 2) (primListPoke d1 (k + 1) b)
                          else goBoth i1 j (k + 1) (primPackedAt src i1) b d1
             in goBoth lo mid lo (primPackedAt src lo) (primPackedAt src mid) dst
           -- Keep the original buffer until the first out-of-order run.
           -- Compare each boundary once, in precisely the original order.
           outer w src dst =
             -- Finish one sweep before advancing the width. A direct back
             -- edge keeps the comparison fallback stack-bounded even at O0.
             let go lo copying d =
                   if lo >= n then (copying, d)
                   else
                     let mid = min n (lo+w)
                         hi = min n (mid+w)
                     in if mid == hi || cmp (primPackedAt src (mid-1)) (primPackedAt src mid) /= GT
                        then go hi copying (if copying then copyTail src lo hi lo d else d)
                        else let start = if copying then d else copyTail src 0 lo 0 d
                             in go hi True (mergeRun src start lo mid hi)
             in if w >= n then src
                else let (copied, result) = go 0 False dst
                     in if copied then outer (w*2) result src else outer (w*2) src result
           bufInit = initRuns 0 bufA0
       in if n <= 16 then bufInit
          else outer 16 bufInit (primListAlloc n)

sort :: Ord a => [a] -> [a]
sort xs = ordSortWith (sortBy compare) xs

sortOn :: Ord b => (a -> b) -> [a] -> [a]
sortOn f xs = map fst (sortBy (\(_, b1) (_, b2) -> compare b1 b2) (map (\x -> (x, f x)) xs))

maximumBy :: (a -> a -> Ordering) -> [a] -> a
maximumBy _   []     = panic "Data.List.maximumBy: empty list"
maximumBy cmp (x:xs) = foldl (\best y -> case cmp best y of { LT -> y; _ -> best }) x xs

minimumBy :: (a -> a -> Ordering) -> [a] -> a
minimumBy _   []     = panic "Data.List.minimumBy: empty list"
minimumBy cmp (x:xs) = foldl (\best y -> case cmp best y of { GT -> y; _ -> best }) x xs

genericLength :: Num i => [a] -> i
genericLength xs = fromIntegral (length xs)

genericTake :: Integral i => i -> [a] -> [a]
genericTake n xs = take (toInt n) xs

genericDrop :: Integral i => i -> [a] -> [a]
genericDrop n xs = drop (toInt n) xs

genericSplitAt :: Integral i => i -> [a] -> ([a], [a])
genericSplitAt n xs = splitAt (toInt n) xs

genericIndex :: Integral i => [a] -> i -> a
genericIndex xs n = xs !! toInt n

genericReplicate :: Integral i => i -> a -> [a]
genericReplicate n x = replicate (toInt n) x
