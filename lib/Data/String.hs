module Data.String
  ( String
  , IsString(..)
  , lines
  , words
  , unlines
  , unwords
  ) where
import FastPrelude hiding (lines, words, unlines, unwords)

lines :: String -> [String]
lines s =
  let n = abs (primListSpan s)
  in if n /= 0 then
       let go i start acc =
             if i >= n then
               if start < n then snoc acc (primListSlice s start (n - start)) else acc
             else if primPackedAt s i == '\n' then
               go (i + 1) (i + 1) (snoc acc (primListSlice s start (i - start)))
             else go (i + 1) start acc
       in go 0 0 []
     else
       let go [] acc = acc
           go xs acc =
             let (l, s') = break (== '\n') xs
             in case s' of
                  []      -> snoc acc l
                  (_:s'') -> go s'' (snoc acc l)
       in go s []

copyChars :: [Char] -> Int -> String -> ([Char], Int)
copyChars buf off w =
  let nw = abs (primListSpan w)
  in if nw /= 0 then
       let go i b = if i >= nw then (b, off + nw) else go (i + 1) (primListPoke b (off + i) (primPackedAt w i))
       in go 0 buf
     else
       let go []     k b = (b, k)
           go (c:cs) k b = go cs (k + 1) (primListPoke b k c)
       in go w off buf

unlines :: [String] -> String
unlines [] = []
unlines ls =
  let tot = foldl (\acc s -> acc + length s + 1) 0 ls
      buf0 = primListAlloc tot
      n = abs (primListSpan ls)
  in if n /= 0 then
       let go i off b =
             if i >= n then b
             else
               let (b1, off1) = copyChars b off (primPackedAt ls i)
               in go (i + 1) (off1 + 1) (primListPoke b1 off1 '\n')
       in go 0 0 buf0
     else
       let go []     _   b = b
           go (x:xs) off b =
             let (b1, off1) = copyChars b off x
             in go xs (off1 + 1) (primListPoke b1 off1 '\n')
       in go ls 0 buf0

words :: String -> [String]
words s =
  let n = abs (primListSpan s)
  in if n /= 0 then
       let skipSp i = if i < n && isSpace (primPackedAt s i) then skipSp (i + 1) else i
           scanWd i = if i < n && not (isSpace (primPackedAt s i)) then scanWd (i + 1) else i
           go i acc =
             let a = skipSp i
             in if a >= n then acc
                else let b = scanWd a
                     in go b (snoc acc (primListSlice s a (b - a)))
       in go 0 []
     else
       let go xs acc =
             case dropWhile isSpace xs of
               [] -> acc
               s' -> let (w, s'') = break isSpace s' in go s'' (snoc acc w)
       in go s []

unwords :: [String] -> String
unwords []  = []
unwords [w] = w
unwords ws  =
  let n = abs (primListSpan ws)
  in if n /= 0 then
       let tot = foldl (\acc s -> acc + length s) (n - 1) ws
           buf0 = primListAlloc tot
           go i off b =
             if i >= n then b
             else
               let (b1, off1) = if i == 0 then (b, off) else (primListPoke b off ' ', off + 1)
                   (b2, off2) = copyChars b1 off1 (primPackedAt ws i)
               in go (i + 1) off2 b2
       in go 0 0 buf0
     else
       let cnt = length ws
           tot = foldl (\acc s -> acc + length s) (cnt - 1) ws
           buf0 = primListAlloc tot
           go _ []     _   b = b
           go first (x:xs) off b =
             let (b1, off1) = if first then (b, off) else (primListPoke b off ' ', off + 1)
                 (b2, off2) = copyChars b1 off1 x
             in go False xs off2 b2
       in go True ws 0 buf0
