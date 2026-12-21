module Main where

import qualified Data.Array as A
import qualified Data.IntMap as I
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Sequence as Seq
#ifndef LEGACY
import qualified Data.IntMap.Patricia as P
import qualified Data.IntMap.Hash as H
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Queue.Ring as Q
#endif

indicesSum :: (Int -> Int) -> Int -> Int -> Int
indicesSum at n k =
  let go 0 acc = acc
      go i acc = go (i - 1) (acc + at (andI (i * 7919 + 13) (n - 1)))
  in go k 0

arrayTest :: Int -> Int -> Int
arrayTest n k =
  let initial = A.accumArray (+) 0 (0, n-1) []
      go 0 a total = total + initial A.! 0 + a A.! 0
      go i a total =
        let j = andI (i * 97) (n - 1)
            next = a A.// [(j, i)]
        in go (i-1) next (total + next A.! (andI ((i+1) * 97) (n-1)))
  in go k initial 0

key :: Int -> Int
key i = i * 6364136223846793005 + 1442695040888963407

probes :: (Int -> Maybe Int) -> Int -> Int -> Int -> Int
probes at n k miss =
  let go 0 total = total
      go i total =
        let j = rem (i * 2099) n
            q = if rem i 100 < miss then n + j else j
            v = case at (key q) of { Nothing -> -1; Just x -> x }
        in go (i-1) (total+v)
  in go k 0

tables :: Int -> Int -> Int -> Int -> Int
tables mode n k miss =
  let pairs = [(key i, i) | i <- [0..n-1]]
  in if mode == 10 then
       let t = I.fromList pairs in probes (\x -> I.lookup x t) n k miss
#ifndef LEGACY
     else if mode == 11 then
       let t = P.fromList pairs in probes (\x -> P.lookup x t) n k miss
     else if mode == 12 then
       let t = H.fromList pairs in probes (\x -> H.lookup x t) n k miss
     else if mode == 13 then
       let t = H.fromList pairs in probes (\x -> H.lookupGroup x t) n k miss
#endif
     else -1

bulkMaps :: Int -> Int -> IO Int
bulkMaps n k = do
  let a = M.fromList [(i, i) | i <- [0..n-1]]
      b = M.fromList [(i*2, i) | i <- [0..n-1]]
      go 0 acc = return acc
      go i acc = do
        total <- withRegion (128 * 1024 * 1024) $ do
          let merged = M.union a b
              shared = M.intersection a b
              rest = M.difference a b
          return (M.size merged + M.size shared + M.size rest)
        go (i-1) (acc + total)
  go k 0

bulkSets :: Int -> Int -> IO Int
bulkSets n k = do
  let a = S.fromList [0..n-1]
      b = S.fromList [0,2..(2*n-2)]
      go 0 acc = return acc
      go i acc = do
        total <- withRegion (128 * 1024 * 1024)
          (return (S.size (S.union a b) + S.size (S.intersection a b) + S.size (S.difference a b)))
        go (i-1) (acc + total)
  go k 0

sequenceFIFO :: Int -> Int -> Int
sequenceFIFO n count =
  let push 0 q = q
      push i q = push (i-1) (q Seq.|> i)
      pop q acc = case Seq.viewl q of
                    Seq.EmptyL -> acc
                    x Seq.:< rest -> pop rest (acc+x)
      go 0 total = total
      go k total = go (k-1) (pop (push n Seq.empty) total)
  in go count 0

#ifndef LEGACY
ring :: Bool -> Int -> Int -> IO Int
ring batch n count = Q.withQueue (128 * 1024 * 1024) n 0 $ \q -> do
  let xs = reverse [1..n]
      push 0 = return ()
      push i = Q.tryPush q i >> push (i-1)
      pop 0 acc = return acc
      pop i acc = do
        v <- Q.tryPop q
        case v of
          Nothing -> panic "unexpected empty queue"
          Just x -> pop (i-1) (acc+x)
      go 0 total = return total
      go i total = do
        v <- if batch then do
               got <- Q.pushMany q xs
               out <- Q.popMany q got
               return (sum out)
             else push n >> pop n 0
        go (i-1) (total+v)
  go count 0

mutate :: Int -> Int -> IO Int
mutate n k = MV.withVector (8 * 1024 * 1024) n 0 $ \m -> do
  let go 0 total = do { a <- MV.read m 0; return (total+a) }
      go i total = do
        let j = andI (i * 97) (n-1)
        MV.write m j i
        x <- MV.read m (andI ((i+1) * 97) (n-1))
        go (i-1) (total+x)
  go k 0
#endif

run :: Int -> Int -> Int -> Int -> IO Int
run mode n k miss =
  if mode == 0 then
    let xs = [0..n-1] in return (indicesSum (primPackedAt xs) n k)
  else if mode == 1 then return (arrayTest n k)
  else if mode == 2 then bulkMaps n k
  else if mode == 3 then bulkSets n k
  else if mode == 4 then return (sequenceFIFO n k)
#ifndef LEGACY
  else if mode == 5 then
    let v = V.generate n id in return (indicesSum (v V.!) n k)
  else if mode == 6 then mutate n k
  else if mode == 7 then ring False n k
  else if mode == 8 then ring True n k
#endif
  else return (tables mode n k miss)

main :: IO ()
main = withRegion (512 * 1024 * 1024) $ do
  mode <- readInt
  n <- readInt
  k <- readInt
  misses <- readInt
  value <- run mode n k misses
  printInt value
