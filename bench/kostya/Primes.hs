module Main where

import qualified Data.Trie as T
import qualified Data.Vector as V
import Data.List (sort)
import Signals

-- The sieve buffer is fresh and used linearly. All reads use the current
-- buffer, and no earlier version is retained across a write.
sieve :: Int -> [Bool]
sieve bound =
  let flipAt n buf = primListPoke buf n (not (primPackedAt buf n))
      atkin x y buf
        | x*x >= bound = omit 5 buf
        | y*y >= bound = atkin (x+1) 1 buf
        | otherwise =
            let a = 4*x*x + y*y
                b = 3*x*x + y*y
                c = 3*x*x - y*y
                s = if a <= bound && (a `rem` 12 == 1 || a `rem` 12 == 5)
                    then flipAt a buf else buf
                t = if b <= bound && b `rem` 12 == 7 then flipAt b s else s
                u = if x > y && c <= bound && c `rem` 12 == 11 then flipAt c t else t
            in atkin x (y+1) u
      clear k step buf = if k >= bound then buf
                         else clear (k+step) step (primListPoke buf k False)
      omit r buf
        | r*r >= bound = buf
        | primPackedAt buf r = omit (r+1) (clear (r*r) (r*r) buf)
        | otherwise = omit (r+1) buf
  in atkin 1 1 (V.toList (V.replicate (bound + 1) False))

find :: Int -> String -> [Int]
find bound prefix =
  let flags = sieve bound
      insert n trie = T.insert (show n) n trie
      build i trie =
        if i > bound then trie
        else if primPackedAt flags i then build (i+1) (insert i trie)
        else build (i+1) trie
      trie = build 5 (insert 2 (insert 3 T.empty))
  in sort (map snd (T.prefixMatches prefix trie))

main :: IO ()
main = withRegion (3500 * 1024 * 1024) $ do
  if find 100 "2" /= [2,23,29] then panic "primes self-test" else do
    start
    let answer = find 5000000 "32338"
    stop
    print answer
