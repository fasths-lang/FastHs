-- Benchmark-only Int prototypes. A finger digit holds one to four
-- subtrees of equal height. Its middle finger stores 2/3-nodes from the
-- next height, so recursion is monomorphic for the FastHs specializer.
module Main where

import qualified Data.Sequence as S
import qualified Data.Vector as V

data Tree = Leaf Int | Two Int Tree Tree | Three Int Tree Tree Tree
data Finger = Empty | One Tree | Deep Int [Tree] Finger [Tree]

weight :: Tree -> Int
weight (Leaf _) = 1
weight (Two n _ _) = n
weight (Three n _ _ _) = n

two :: Tree -> Tree -> Tree
two a b = Two (weight a + weight b) a b

three :: Tree -> Tree -> Tree -> Tree
three a b c = Three (weight a + weight b + weight c) a b c

digit :: [Tree] -> Int
digit = foldl (\n t -> n + weight t) 0

size :: Finger -> Int
size Empty = 0
size (One x) = weight x
size (Deep n _ _ _) = n

deep :: [Tree] -> Finger -> [Tree] -> Finger
deep l m r = Deep (digit l + size m + digit r) l m r

push :: Finger -> Tree -> Finger
push Empty x = One x
push (One y) x = deep [y] Empty [x]
push (Deep _ l m [a,b,c,d]) x = deep l (push m (three a b c)) [d,x]
push (Deep _ l m r) x = deep l m (r ++ [x])

cons :: Tree -> Finger -> Finger
cons x Empty = One x
cons x (One y) = deep [x] Empty [y]
cons x (Deep _ [a,b,c,d] m r) = deep [x,a] (cons (three b c d) m) r
cons x (Deep _ l m r) = deep (x:l) m r

nodes :: [Tree] -> [Tree]
nodes [a,b] = [two a b]
nodes [a,b,c] = [three a b c]
nodes [a,b,c,d] = [two a b, two c d]
nodes (a:b:c:xs) = three a b c : nodes xs
nodes _ = panic "invalid finger digits"

join :: Finger -> [Tree] -> Finger -> Finger
join Empty xs b = foldr cons b xs
join a xs Empty = foldl push a xs
join (One x) xs b = cons x (foldr cons b xs)
join a xs (One y) = push (foldl push a xs) y
join (Deep _ l a r) xs (Deep _ s b t) = deep l (join a (nodes (r ++ xs ++ s)) b) t

treeAt :: Tree -> Int -> Int
treeAt (Leaf x) _ = x
treeAt (Two _ a b) i = if i < weight a then treeAt a i else treeAt b (i - weight a)
treeAt (Three _ a b c) i =
  if i < weight a then treeAt a i
  else if i < weight a + weight b then treeAt b (i - weight a)
  else treeAt c (i - weight a - weight b)

digitAt :: [Tree] -> Int -> Int
digitAt [] _ = panic "invalid finger index"
digitAt (x:xs) i = if i < weight x then treeAt x i else digitAt xs (i-weight x)

at :: Finger -> Int -> Int
at Empty _ = panic "empty finger"
at (One t) i = treeAt t i
at (Deep _ l m r) i =
  let j = i - digit l
  in if j < 0 then digitAt l i else if j < size m then at m j else digitAt r (j - size m)

editTree :: Tree -> Int -> Int -> Tree
editTree (Leaf _) _ x = Leaf x
editTree (Two n a b) i x =
  if i < weight a then Two n (editTree a i x) b else Two n a (editTree b (i-weight a) x)
editTree (Three n a b c) i x =
  if i < weight a then Three n (editTree a i x) b c
  else if i < weight a + weight b then Three n a (editTree b (i-weight a) x) c
  else Three n a b (editTree c (i-weight a-weight b) x)

editDigit :: [Tree] -> Int -> Int -> [Tree]
editDigit [] _ _ = panic "invalid digit"
editDigit (t:ts) i x =
  if i < weight t then editTree t i x : ts else t : editDigit ts (i - weight t) x

edit :: Finger -> Int -> Int -> Finger
edit Empty _ _ = panic "empty finger"
edit (One t) i x = One (editTree t i x)
edit (Deep n l m r) i x =
  let j = i - digit l
  in if j < 0 then Deep n (editDigit l i x) m r
     else if j < size m then Deep n l (edit m j x) r
     else Deep n l m (editDigit r (j-size m) x)

-- Chunk directory with 64-element immutable leaves. Only the last leaf
-- may be short. Concatenation of an unaligned left side repacks it.
data Chunks = Chunks Int [[Int]]

tabulate :: Int -> (Int -> a) -> [a]
tabulate n f = V.toList (V.generate n f)

chunks :: [Int] -> Chunks
chunks xs =
  let n = length xs
      page i = primListSlice xs (64*i) (min 64 (n - 64*i))
  in Chunks n (tabulate (quot (n+63) 64) page)

get :: Chunks -> Int -> Int
get (Chunks _ ps) i = primPackedAt (primPackedAt ps (quot i 64)) (rem i 64)

set :: Chunks -> Int -> Int -> Chunks
set (Chunks n ps) i x =
  let page = quot i 64
      old = primPackedAt ps page
      copy = tabulate (length old) (\j -> if j == rem i 64 then x else primPackedAt old j)
  in Chunks n (tabulate (length ps) (\k -> if k == page then copy else primPackedAt ps k))

cat :: Chunks -> Chunks -> Chunks
cat a@(Chunks n p) b@(Chunks m q) =
  if rem n 64 == 0 then Chunks (n+m) (primListAppend p q)
  else chunks (tabulate (n+m) (\i -> if i < n then get a i else get b (i-n)))

exercise :: (a -> Int -> Int) -> (a -> Int -> Int -> a) -> (a -> a -> a) -> a -> Int -> Int -> Int -> Int
exercise readAt replace append initial n mode rounds =
  let go 0 v acc = acc + readAt v 0 + readAt initial 0
      go i v acc =
        let j = rem (i * 7919) n
        in if mode == 0 then go (i-1) v (acc + readAt v j)
           else if mode == 1 then
             let next = replace v j i
             in go (i-1) next (acc + readAt next (rem (j+1) n))
           else
             let both = append v initial
             in go (i-1) v (acc + readAt both (rem (i*1193) (2*n)))
  in go rounds initial 0

main :: IO ()
main = withRegion (512 * 1024 * 1024) $ do
  kind <- readInt
  mode <- readInt
  n <- readInt
  k <- readInt
  let xs = [0..n-1]
      total = if kind == 0 then exercise S.index (\s i x -> S.update i x s) (S.><) (S.fromList xs) n mode k
              else if kind == 1 then exercise get set cat (chunks xs) n mode k
              else exercise at edit (\a b -> join a [] b) (foldl (\f i -> push f (Leaf i)) Empty xs) n mode k
  printInt total
