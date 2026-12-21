module Main where
import qualified Data.HashMap.Fixed as H
import qualified Data.Slab as S
import qualified System.Telemetry as T
import qualified System.Clock as C
import qualified System.Config as G
import qualified Control.Concurrent.SPSC as Q

check :: Bool -> IO ()
check ok = if ok then printInt 1 else panic "bounded invariant"

main :: IO ()
main = withRegion 4194304 $ do
  ok <- S.withSlab 32768 1 (0 :: Int) $ \s -> do
    k <- S.insert s 10
    case k of
      Nothing -> return False
      Just a -> do
        full <- S.insert s 11
        u <- S.update s a 12
        x <- S.get s a
        z <- S.remove s a
        _ <- S.insert s 99
        stale <- S.update s a 8
        double <- S.remove s a
        n <- S.size s
        return (full == Nothing && u && x == Just 12 && z && not stale && not double && n == 1)
  check ok
  hash <- H.withTable 32768 2 (0 :: Int) $ \t -> do
    _ <- H.insert 1 10 t
    _ <- H.insert 3 11 t
    f <- H.insert minBound 12 t
    _ <- H.delete 1 t
    _ <- H.insert 3 15 t
    a <- H.lookup 3 t
    n <- H.size t
    e <- H.insert minBound 16 t
    r <- H.lookup minBound t
    gone <- H.lookup 1 t
    return (not f && n == 1 && e && a == Just 15 && r == Just 16 && gone == Nothing)
  check hash
  t <- T.newMetrics
  _ <- T.record t 0
  _ <- T.record t 4
  _ <- T.record t maxBound
  bad <- T.record t (-1)
  T.reject t
  snap <- T.snapshot t
  hits <- T.bucketCount t 63
  p <- T.percentile t 5000
  check (not bad && p == Just 7 && hits == Just 1 && snap == (3,1,maxBound))
  check (C.deadline 0 (-1) == Nothing && C.deadline maxBound 1 == Nothing && C.deadline 10 15 == Just 25)
  check (G.parseSettings ["x"] "x=19\n" == Just [("x",19)] && G.parseSettings ["x"] "x=2\nx=1" == Nothing &&
         G.parseSettings ["x"] "x=9223372036854775808" == Nothing && G.parseSettings ["x"] "y=2" == Nothing)
  cfg <- G.create (> 0) 1 (42 :: Int)
  case cfg of
    Nothing -> check False
    Just state -> do
      u <- G.publish (> 0) state 2 5
      v <- G.publish (> 0) state 3 0
      s <- G.publish (> 0) state 2 8
      val <- G.current state
      check (u && not v && not s && val == (2,5))
  q <- Q.newPairQueue 1
  _ <- Q.tryWritePair q (1,2)
  full <- Q.tryWritePair q (3,4)
  first <- Q.tryReadPair q
  _ <- Q.tryWritePair q (5,6)
  second <- Q.tryReadPair q
  empty <- Q.tryReadPair q
  check (not full && first == Just (1,2) && second == Just (5,6) && empty == Nothing)
  versions <- G.prepare (> 0) [10 :: Int,20,30]
  case versions of
    Nothing -> check False
    Just table -> do
      yes <- G.activate table 0 2
      stale <- G.activate table 0 1
      beyond <- G.activate table 2 3
      selected <- G.active table
      check (yes && not stale && not beyond && selected == (2,30))
