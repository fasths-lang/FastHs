-- Batch only ordinary parameterized statements, never transaction control.
module Database.SQL (batch, runBatch, successful) where

successful :: Int -> Bool
successful rc = rc >= 0

-- Rollback failures indicate an indeterminate connection. The caller
-- should discard it. Never replay a failed commit.
batch :: (String -> [String] -> IO Int) -> IO Int -> String -> [[String]] -> IO Int
batch exec commit sql = runBatch (exec "BEGIN" []) (exec sql) commit (exec "ROLLBACK" [])

-- Provide separate operations to support prepared statements and typed rows.
runBatch :: IO Int -> (a -> IO Int) -> IO Int -> IO Int -> [a] -> IO Int
runBatch begin write commit abort rows = do
  started <- begin
  if started /= 0 then return started else do
    let go [] w = unIO commit w
        go (xs:rest) w =
          let rc = unIO (write xs) w
          in if successful rc then go rest w else rc
    result <- IO (go rows)
    if result == 0 then return 0 else do
      rollback <- abort
      return (if rollback == 0 then result else rollback)
