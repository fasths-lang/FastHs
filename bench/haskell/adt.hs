module Main where

data Step = Step !Int !Int

iterateUntil :: (a -> Bool) -> (a -> a) -> a -> a
iterateUntil done step st =
  if done st then st else iterateUntil done step (step st)

isDone :: Step -> Bool
isDone (Step x _) = x <= 1

collatzStep :: Step -> Step
collatzStep (Step x k) =
  if (x `rem` 2) == 0
    then Step (x `quot` 2) (k + 1)
    else Step (3 * x + 1) (k + 1)

collatzLen :: Int -> Int
collatzLen n =
  case iterateUntil isDone collatzStep (Step n 0) of
    Step _ k -> k

maxCollatz :: Int -> Int -> Int
maxCollatz 0 best = best
maxCollatz n best =
  let c = collatzLen n
      best' = if c > best then c else best
  in best' `seq` maxCollatz (n - 1) best'

main :: IO ()
main = do
  s <- getLine
  let m = read s :: Int
  print (maxCollatz m 0)
