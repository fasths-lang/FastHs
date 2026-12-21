module ScopeTest where
import qualified Control.Concurrent.Scope as T
import qualified System.Clock as C
import qualified Network.Reactor as R

ok True = return ()
ok False = exitWith 1
takeTask (Just t) = return t
takeTask Nothing = exitWith 2
unwrap (Right x) = return x
unwrap (Left _) = exitWith 3

main :: IO ()
main = withRegion 1048576 $ do
  c <- C.virtualClock 5 7
  releases <- newRef 0
  let release n = do
        v <- readRef releases
        writeRef releases (v + shlI 1 n)
  result <- T.withScope c 6 50 release (\scope -> do
    a <- T.spawn scope 50 >>= takeTask
    b <- T.spawn scope 30 >>= takeTask
    slow <- T.spawn scope 5 >>= takeTask
    bad <- T.spawn scope 20 >>= takeTask
    late <- T.spawn scope 100 >>= takeTask
    never <- T.spawn scope 50 >>= takeTask
    ok (T.index a == 0 && T.index b == 1 && T.index never == 5)
    extra <- T.spawn scope 1
    ok (case extra of Nothing -> True; _ -> False)
    x <- T.resume a True (do
      nested <- T.resume a True (exitWith 8)
      ok (nested == T.Pending)
      return (T.Wait True))
    ok (x == T.Pending)
    r <- T.race a b
    ok (r == Nothing)
    loop <- R.open 1 >>= unwrap
    _ <- R.wake loop
    event <- R.next loop 0 >>= unwrap
    _ <- R.close loop
    y <- T.resume b False (if event == R.Wake then return (T.Done 9) else exitWith 4)
    winner <- T.race a b
    loser <- T.join a
    ok (winner == Just (False,T.Completed 9) && loser == T.Cancelled True && y == T.Completed 9)
    _ <- T.cancel never
    n <- T.resume never True (exitWith 5)
    ok (n == T.Cancelled False)
    f <- T.resume bad False (return (T.Fail 42))
    ok (f == T.Failed 42)
    z <- T.resume slow True (C.advance c 5 >> return (T.Done 1))
    old <- T.cancel slow
    ok (z == T.TimedOut True && old == z)
    k <- T.withScope c 1 2 (\_ -> return ()) (\inner -> do
      child <- T.spawn inner 10 >>= takeTask
      _ <- C.setWall c 2000
      _ <- C.advance c 2
      T.join child)
    ok (k == Just (T.TimedOut False))
    _ <- C.advance c 43
    T.join late)
  flags <- readRef releases
  ok (result == Just (T.TimedOut False) && flags == 63)
