module BudgetTest where
import qualified System.RequestBudget as B
import qualified System.Clock as C
import qualified System.Process as P

ok True = return ()
ok False = exitWith 1
must (Just b) = return b
must Nothing = exitWith 2

one = B.Cost 1 1 1 1 1 1 1
empty = B.Cost 0 0 0 0 0 0 0

main :: IO ()
main = withRegion 4194304 $ do
  clock <- C.virtualClock 0 0
  budget <- B.begin clock 50 one >>= must
  let reject cost reason = do
        r <- B.admit budget cost (exitWith 3 >> return 0)
        ok (r == Left reason)
  reject (B.Cost (-1) 0 0 0 0 0 0) B.Invalid
  reject (B.Cost 2 0 0 0 0 0 0) B.Input
  reject (B.Cost 1 2 0 0 0 0 0) B.Scratch
  reject (B.Cost 1 1 2 0 0 0 0) B.Output
  reject (B.Cost 1 1 1 2 0 0 0) B.Buffers
  reject (B.Cost 1 1 1 1 2 0 0) B.Handles
  reject (B.Cost 1 1 1 1 1 2 0) B.Queue
  reject (B.Cost 1 1 1 1 1 1 maxBound) B.External
  r <- B.admit budget one (return 9)
  ok (r == Right 9)
  IO (\w ->
    let go n s = if n == 0 then ()
                 else let _ = unIO (withRegion 8192 (reject one B.Input)) s
                      in go (n-1) s
    in go 50000 w)
  _ <- C.advance clock 50
  reject empty B.Expired
  B.cancel budget
  reject empty B.Cancelled
  crashed <- B.isolated "/bin/false" [] 1000
  timed <- B.isolated "/bin/sleep" ["10"] 5
  second <- B.isolated "/bin/true" [] 1000
  ok (case crashed of B.Finished (P.Exited 1) -> True; _ -> False)
  ok (case timed of B.Interrupted (P.Signalled 9) -> True; _ -> False)
  ok (case second of B.Finished (P.Exited 0) -> True; _ -> False)
